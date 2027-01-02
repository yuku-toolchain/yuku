const std = @import("std");

/// Text in the AST, as offsets into the source or, past its end, into the pool's extra buffer.
pub const String = extern struct {
    start: u32 = 0,
    end: u32 = 0,

    pub const empty: String = .{};
};

pub const ASTStringPool = struct {
    source: []const u8 = "",
    extra: std.ArrayList(u8) = .empty,
    dedup: DedupMap = .empty,

    const DedupMap = std.HashMapUnmanaged(String, void, TextContext, 80);

    /// Returns the string content for a `String`.
    pub inline fn get(self: *const ASTStringPool, id: String) []const u8 {
        std.debug.assert(id.end >= id.start);
        if (id.start == id.end) return "";
        const src_len: u32 = @intCast(self.source.len);
        if (id.start < src_len) {
            std.debug.assert(id.end <= src_len);
            return self.source[id.start..id.end];
        }
        return self.extra.items[id.start - src_len .. id.end - src_len];
    }

    /// A `String` for a range of the source text.
    pub inline fn sourceSlice(self: *const ASTStringPool, start: u32, end: u32) String {
        std.debug.assert(start <= end);
        std.debug.assert(end <= self.source.len);
        return .{ .start = start, .end = end };
    }

    /// Interns `str`, returning the same `String` for equal text.
    pub fn addString(
        self: *ASTStringPool,
        alloc: std.mem.Allocator,
        str: []const u8,
    ) error{OutOfMemory}!String {
        if (str.len == 0) return .empty;
        std.debug.assert(self.source.len + self.extra.items.len + str.len <= std.math.maxInt(u32));

        const src_len: u32 = @intCast(self.source.len);
        const context: TextContext = .{ .extra = self.extra.items, .src_len = src_len };
        const gop = try self.dedup.getOrPutContextAdapted(alloc, str, context, context);
        if (gop.found_existing) return gop.key_ptr.*;

        const start = src_len + @as(u32, @intCast(self.extra.items.len));
        try self.extra.appendSlice(alloc, str);
        gop.key_ptr.* = .{ .start = start, .end = start + @as(u32, @intCast(str.len)) };
        return gop.key_ptr.*;
    }

    const TextContext = struct {
        extra: []const u8,
        src_len: u32,

        pub fn hash(ctx: TextContext, key: anytype) u64 {
            return std.hash.Wyhash.hash(0, ctx.text(key));
        }

        pub fn eql(ctx: TextContext, a: anytype, b: String) bool {
            return std.mem.eql(u8, ctx.text(a), ctx.text(b));
        }

        fn text(ctx: TextContext, key: anytype) []const u8 {
            if (@TypeOf(key) != String) return key;
            return ctx.extra[key.start - ctx.src_len .. key.end - ctx.src_len];
        }
    };
};

pub const TextId = enum(u32) { empty = 0, _ };

pub const Interner = struct {
    gpa: std.mem.Allocator,
    strings: *const ASTStringPool,
    texts: std.ArrayList(String) = .empty,
    keys: std.ArrayList(Key) = .empty,
    ids: []TextId = &.{},

    const Key = extern struct { words: [4]u64 = @splat(0), len: u32 = 0 };
    const inline_len = @sizeOf([4]u64);

    pub fn init(
        gpa: std.mem.Allocator,
        strings: *const ASTStringPool,
        expected: usize,
    ) error{OutOfMemory}!Interner {
        var self: Interner = .{ .gpa = gpa, .strings = strings };
        try self.grow(std.math.ceilPowerOfTwoAssert(usize, @max(64, expected)));
        self.texts.appendAssumeCapacity(.empty);
        self.keys.appendAssumeCapacity(.{});
        return self;
    }

    pub inline fn intern(self: *Interner, string: String) error{OutOfMemory}!TextId {
        const len = string.end - string.start;
        const source = self.strings.source;
        if (len -% 1 < inline_len and string.start + inline_len <= source.len) {
            const key = keyOf(source[string.start..][0..inline_len], len);
            const at = self.home(key);
            const id = self.ids[at];
            return if (self.keyIs(id, key)) id else self.internFrom(at, &key, string);
        }
        return self.internSlow(string);
    }

    noinline fn internSlow(self: *Interner, string: String) error{OutOfMemory}!TextId {
        if (string.start == string.end) return .empty;
        const key = slowKeyOf(self.strings.get(string));
        return self.internFrom(self.home(key), &key, string);
    }

    noinline fn internFrom(
        self: *Interner,
        home_at: usize,
        key: *const Key,
        string: String,
    ) error{OutOfMemory}!TextId {
        const found = self.slotFrom(home_at, key, string);
        if (found.* != .empty) return found.*;
        const id: TextId = @fromBackingInt(@intCast(self.texts.items.len));
        found.* = id;
        self.texts.appendAssumeCapacity(string);
        self.keys.appendAssumeCapacity(key.*);
        if (self.texts.items.len == self.texts.capacity) try self.grow(self.texts.capacity * 2);
        return id;
    }

    pub fn find(self: *const Interner, content: []const u8) ?TextId {
        const key = slowKeyOf(content);
        const id = self.slotFrom(self.home(key), &key, content).*;
        return if (id != .empty or content.len == 0) id else null;
    }

    pub fn text(self: *const Interner, id: TextId) []const u8 {
        return self.strings.get(self.texts.items[@backingInt(id)]);
    }

    fn grow(self: *Interner, capacity: usize) error{OutOfMemory}!void {
        try self.texts.ensureTotalCapacityPrecise(self.gpa, capacity);
        try self.keys.ensureTotalCapacityPrecise(self.gpa, capacity);
        self.gpa.free(self.ids);
        self.ids = try self.gpa.alloc(TextId, capacity * 4);
        @memset(self.ids, .empty);
        for (self.keys.items, self.texts.items, 0..) |*key, string, id| {
            self.slotFrom(self.home(key.*), key, string).* = @fromBackingInt(@intCast(id));
        }
    }

    inline fn home(self: *const Interner, key: Key) usize {
        const words = key.words;
        const product = std.math.mulWide(
            u64,
            words[0] ^ std.math.rotl(u64, words[2], 29) ^ 0xA0761D6478BD642F,
            words[1] ^ std.math.rotl(u64, words[3], 29) ^ 0xE7037ED1A0B428DB,
        );
        return @as(usize, @truncate(product ^ (product >> 64))) & (self.ids.len - 1);
    }

    inline fn slotFrom(self: *const Interner, home_at: usize, key: *const Key, string: anytype) *TextId {
        var at = home_at;
        while (true) : (at = (at + 1) & (self.ids.len - 1)) {
            const id = &self.ids[at];
            if (id.* == .empty or self.is(id.*, key, string)) return id;
        }
    }

    inline fn keyIs(self: *const Interner, id: TextId, key: Key) bool {
        const known = &self.keys.items[@backingInt(id)];
        const Words = @Vector(4, u64);
        return @reduce(.Or, @as(Words, known.words) ^ @as(Words, key.words)) == 0 and
            known.len == key.len;
    }

    fn is(self: *const Interner, id: TextId, key: *const Key, string: anytype) bool {
        if (!self.keyIs(id, key.*)) return false;
        if (key.len <= inline_len) return true;
        const content = if (@TypeOf(string) == String) self.strings.get(string) else string;
        return std.mem.eql(u8, self.text(id), content);
    }

    inline fn keyOf(content: *const [inline_len]u8, len: u32) Key {
        const chars: @Vector(inline_len, u8) = content.*;
        const kept: @Vector(inline_len, u8) = keeps[inline_len - len ..][0..inline_len].*;
        return .{ .words = @bitCast(chars & kept), .len = len };
    }

    fn slowKeyOf(content: []const u8) Key {
        var key: Key = .{ .len = @intCast(content.len) };
        if (content.len > inline_len) {
            key.words[0] = std.hash.Wyhash.hash(0, content);
        } else {
            @memcpy(std.mem.asBytes(&key.words)[0..content.len], content);
        }
        return key;
    }

    const keeps = @as([inline_len]u8, @splat(0xFF)) ++ @as([inline_len]u8, @splat(0));
};
