// AST transfer format, little endian with no version byte
// tools/estree generates the JavaScript decoder and encoder from these layouts
//
// the word each slice of Sections starts at and the length of `pool`, then the slices, then the
// details as JSON
//
// The sections are the arrays of the tree and its semantic model, except that offsets count
// UTF-16 units. `names` are the texts that the `TextId`s of the model index, and `pool` is the
// WTF-8 text that offsets continue into past the source.

const std = @import("std");
const builtin = @import("builtin");
const parser = @import("parser");

const ast = parser.ast;
const storage = ast.storage;
const semantic = parser.semantic;
const Allocator = std.mem.Allocator;

pub const schema = @import("schema.zig");
pub const utf16 = @import("utf16.zig");

pub const Sections = struct {
    extras: []const u32 = &.{},
    nodes: []const ast.Node = &.{},
    comments: []const ast.Comment = &.{},
    tokens: []const ast.Token = &.{},
    scopes: []const semantic.Scope = &.{},
    next_bodies: []const semantic.ScopeId = &.{},
    names: []const ast.String = &.{},
    symbols: []const semantic.Symbol = &.{},
    decl_ranges: []const semantic.Range = &.{},
    decl_nodes: []const ast.NodeIndex = &.{},
    references: []const semantic.Reference = &.{},
    node_scopes: []const semantic.ScopeId = &.{},
    pool: []const u8 = &.{},

    pub const field_names = std.meta.fieldNames(Sections);
};

pub const Details = struct {
    diagnostics: []const ast.Diagnostic,
    records: ?semantic.module_record.Records = null,
};

pub const Error = error{ InvalidTree, OutOfMemory };

pub fn serialize(
    tree: *ast.Tree,
    model: ?*const semantic.Semantic,
    with_nodes: bool,
    output: anytype,
) ![]u8 {
    std.debug.assert(@backingInt(tree.root) + 1 == tree.nodes.items.len);
    if (with_nodes and builtin.optimize.runtimeSafety()) assertPostOrder(tree);

    const records = if (model) |sem| try semantic.module_record.collect(tree, sem) else null;
    const details: Details = .{ .diagnostics = tree.diagnostics.items, .records = records };
    const local: Localizer = try .init(tree);
    var sections: Sections = .{};
    try local.all(tree.diagnostics.items);
    if (model) |sem| {
        try local.all(records.?.imports);
        try local.all(records.?.exports);
        try local.all(sem.texts.texts.items);
        sections.names = sem.texts.texts.items;
        sections.scopes = sem.scopes.list;
        sections.next_bodies = sem.next_bodies;
        sections.symbols = sem.symbols;
        sections.decl_ranges = sem.decl_ranges;
        sections.decl_nodes = sem.decl_nodes;
        sections.references = sem.references;
        sections.node_scopes = sem.node_scopes;
    }
    if (with_nodes) {
        try local.all(tree.comments);
        try local.all(tree.tokens);
        sections.comments = tree.comments;
        sections.tokens = tree.tokens;
        sections.nodes = tree.nodes.items;
        sections.extras = tree.extras.items;
    }
    sections.pool = tree.strings.extra.items;
    const json = try jsonOf(tree.allocator(), details);

    var header: [Sections.field_names.len + 1]u32 = undefined;
    header[Sections.field_names.len] = @intCast(sections.pool.len);
    var size: usize = @sizeOf(@TypeOf(header));
    inline for (Sections.field_names, header[0..Sections.field_names.len]) |name, *start| {
        start.* = @intCast(size / @sizeOf(u32));
        size += std.mem.sliceAsBytes(@field(sections, name)).len;
    }
    const out = try output.bytes(size + json.len);
    var rest = append(out, std.mem.asBytes(&header));
    const extras: []u32 = @ptrCast(@alignCast(rest[0 .. sections.extras.len * @sizeOf(u32)]));
    inline for (Sections.field_names) |name| {
        const bytes = std.mem.sliceAsBytes(@field(sections, name));
        if (comptime std.mem.eql(u8, name, "nodes")) {
            local.copyNodes(@ptrCast(@alignCast(rest[0..bytes.len])), extras);
            rest = rest[bytes.len..];
        } else {
            rest = append(rest, bytes);
        }
    }
    std.debug.assert(append(rest, json).len == 0);
    return out;
}

fn append(out: []u8, bytes: []const u8) []u8 {
    @memcpy(out[0..bytes.len], bytes);
    return out[bytes.len..];
}

pub fn serializePrinted(
    tree: *ast.Tree,
    result: *const parser.codegen.Result,
    output: anytype,
) ![]u8 {
    const local: Localizer = try .init(tree);
    const diagnostics = try tree.allocator().dupe(ast.Diagnostic, result.diagnostics);
    try local.all(diagnostics);
    const mappings = if (result.map) |map| map.mappings else "";
    const lengths = [2]u32{ @intCast(result.code.len), @intCast(mappings.len) };
    const json = try jsonOf(tree.allocator(), .{ .diagnostics = diagnostics });
    const parts = [_][]const u8{ std.mem.asBytes(&lengths), result.code, mappings, json };
    var size: usize = 0;
    for (parts) |part| size += part.len;
    const out = try output.bytes(size);
    var rest = out;
    for (parts) |part| rest = append(rest, part);
    return out;
}

fn jsonOf(gpa: Allocator, details: Details) error{OutOfMemory}![]const u8 {
    if (details.diagnostics.len == 0 and details.records == null) return "";
    return std.json.Stringify.valueAlloc(gpa, details, .{});
}

const Localizer = struct {
    tree: *ast.Tree,
    source: utf16.Offsets,

    fn init(tree: *ast.Tree) error{OutOfMemory}!Localizer {
        return .{ .tree = tree, .source = try .init(tree.allocator(), tree.source) };
    }

    fn all(self: *const Localizer, items: anytype) error{OutOfMemory}!void {
        if (self.source.isAscii()) return;
        for (items) |*item| try self.one(item);
    }

    fn copyNodes(self: *const Localizer, nodes: []ast.Node, extras: []u32) void {
        const stored = self.tree.nodes.items[0..nodes.len];
        if (self.source.isAscii()) return @memcpy(nodes, stored);
        var run = self.source.runAt(0);
        for (nodes, stored) |*out, *node| {
            const texts = &texts_of[node.head.tag];
            const words = lanesOf(@ptrCast(node));
            const offsets = lanesOf(&texts.offsets);
            if (!isWithin(run, words, offsets)) run = self.source.runAt(node.span.start);
            if (isWithin(run, words, offsets)) {
                const shifts = @as(Lanes, @splat(run.shift)) & offsets;
                setLanes(@ptrCast(out), words - shifts);
            } else {
                out.* = node.*;
                out.span = self.source.span(node.span);
                if (texts.slot) |slot| {
                    out.slots[slot..][0..2].* = self.slotsOf(node.slots[slot..][0..2].*);
                }
            }
            if (texts.spills) {
                const at = node.slots[storage.slot_count - 1];
                extras[at..][0..2].* = self.slotsOf(self.tree.extras.items[at..][0..2].*);
            }
        }
    }

    inline fn isWithin(run: utf16.Offsets.Run, words: Lanes, offsets: Lanes) bool {
        const past_start = (words -% @as(Lanes, @splat(run.start))) & offsets;
        return @reduce(.Max, past_start) <= run.end - run.start;
    }

    fn slotsOf(self: *const Localizer, slots: [2]u32) [2]u32 {
        const string = self.text(.{ .start = slots[0], .end = slots[1] });
        return .{ string.start, string.end };
    }

    fn one(self: *const Localizer, item: anytype) error{OutOfMemory}!void {
        const Item = @TypeOf(item.*);
        if (Item == ast.Span) {
            item.* = self.source.span(item.*);
        } else if (Item == ast.String) {
            item.* = self.text(item.*);
        } else if (Item == []const ast.Label) {
            const labels = try self.tree.allocator().dupe(ast.Label, item.*);
            try self.all(labels);
            item.* = labels;
        } else if (@typeInfo(Item) == .@"struct" and @typeInfo(Item).@"struct".layout != .@"packed") {
            inline for (comptime std.meta.fieldNames(Item)) |name| try self.one(&@field(item, name));
        }
    }

    fn text(self: *const Localizer, string: ast.String) ast.String {
        const source_len: u32 = @intCast(self.tree.source.len);
        if (string.start < source_len) {
            return .{ .start = self.source.at(string.start), .end = self.source.at(string.end) };
        }
        const shift = source_len - self.source.units_len;
        return .{ .start = string.start - shift, .end = string.end - shift };
    }
};

const Words = [@divExact(@sizeOf(ast.Node), @sizeOf(u32))]u32;
const Lanes = @Vector(8, u32);

inline fn lanesOf(words: *const Words) Lanes {
    return words[0..4].* ++ words[2..6].*;
}

inline fn setLanes(words: *Words, lanes: [8]u32) void {
    words[0..4].* = lanes[0..4].*;
    words[2..6].* = lanes[4..8].*;
}

const Texts = struct { offsets: Words, slot: ?u8 = null, spills: bool = false };

const texts_of: [256]Texts = table: {
    @setEvalBranchQuota(100_000);
    const span_word = @offsetOf(ast.Node, "span") / @sizeOf(u32);
    const slots_word = @offsetOf(ast.Node, "slots") / @sizeOf(u32);
    var offsets: Words = @splat(0);
    offsets[span_word] = std.math.maxInt(u32);
    offsets[span_word + 1] = std.math.maxInt(u32);
    var table: [256]Texts = @splat(.{ .offsets = offsets });
    for (@typeInfo(ast.NodeData).@"union".field_types, 0..) |T, tag| {
        for (@typeInfo(T).@"struct".field_types, 0..) |Field, i| {
            if (Field != ast.String and Field != ?ast.Hashbang) continue;
            const slot = storage.placeOf(T, i).slot;
            if (slot < storage.inlineSlotsOf(T)) {
                std.debug.assert(table[tag].slot == null);
                table[tag].slot = slot;
                table[tag].offsets[slots_word + slot] = std.math.maxInt(u32);
                table[tag].offsets[slots_word + slot + 1] = std.math.maxInt(u32);
            } else {
                std.debug.assert(slot == storage.inlineSlotsOf(T) and !table[tag].spills);
                table[tag].spills = true;
            }
        }
    }
    break :table table;
};

fn assertPostOrder(tree: *const ast.Tree) void {
    for (1..tree.nodes.items.len) |i| switch (tree.data(@fromBackingInt(@intCast(i)))) {
        inline else => |node| inline for (comptime std.meta.fieldNames(@TypeOf(node))) |name| {
            const field = @field(node, name);
            const children: []const ast.NodeIndex = switch (@TypeOf(field)) {
                ast.NodeIndex => &.{field},
                ast.NodeList => tree.extra(field),
                else => &.{},
            };
            for (children) |child| std.debug.assert(@backingInt(child) < i);
        },
    };
}

pub const Encoded = struct {
    nodes: []ast.Node,
    extras: []u32,
    comments: []ast.Comment,
    units: []const u16,
};

pub fn adopt(tree: *ast.Tree, encoded: Encoded) Error!void {
    const max = std.math.maxInt(u32);
    for ([_]usize{ encoded.nodes.len, encoded.extras.len, encoded.units.len }) |len| {
        if (len >= max / 3) return error.InvalidTree;
    }
    if (encoded.nodes.len < 2 or encoded.extras.len < ast.Tree.no_extras.len) {
        return error.InvalidTree;
    }
    encoded.nodes[0] = .{};
    encoded.extras[0..ast.Tree.no_extras.len].* = ast.Tree.no_extras;
    tree.nodes = adopted(ast.Node, encoded.nodes);
    tree.extras = adopted(u32, encoded.extras);
    tree.comments = encoded.comments;
    tree.root = @fromBackingInt(@intCast(encoded.nodes.len - 1));
    tree.strings = .{ .extra = try .initCapacity(tree.allocator(), encoded.units.len * 2) };
    const is_wide = narrow(tree.strings.extra.addManyAsSliceAssumeCapacity(encoded.units.len), encoded.units);

    const source: utf16.Bytes = try .init(tree.allocator(), tree.source);
    for (encoded.nodes[1..], 1..) |*node, index| {
        node.head.commented = false;
        switch (try enumOf(ast.NodeTag, node.head.tag)) {
            inline else => |tag| {
                try validate(tag, tree, node, encoded.units.len, @intCast(index));
                if (is_wide) try widenNode(tag, tree, encoded.units, @fromBackingInt(@intCast(index)));
            },
        }
        const span = node.span;
        if (span.start > span.end or (tree.source.len > 0 and span.end > source.units_len)) {
            node.span = .{ .start = 0, .end = 0 };
        } else if (tree.source.len > 0) {
            node.span = .{ .start = source.at(span.start), .end = source.at(span.end) };
        }
    }

    for (encoded.comments, 0..) |*comment, id| {
        if (comment.node == .null or @backingInt(comment.node) >= encoded.nodes.len) {
            return error.InvalidTree;
        }
        try checkText(comment.value.start, comment.value.end, encoded.units.len);
        if (is_wide) _ = try widen(tree, encoded.units, &comment.value);
        _ = try enumOf(ast.Comment.Type, std.mem.asBytes(&comment.type)[0]);
        _ = try enumOf(ast.Comment.Position, std.mem.asBytes(&comment.position)[0]);
        if (std.mem.asBytes(&comment.same_line)[0] > 1) return error.InvalidTree;
        try ast.CommentIndex.link(tree, comment.node, @intCast(id));
    }
}

fn narrow(bytes: []u8, units: []const u16) bool {
    var bits: u16 = 0;
    for (bytes, units) |*byte, unit| {
        byte.* = @truncate(unit);
        bits |= unit;
    }
    return bits >= 0x80;
}

inline fn mayBeWide(units: []const u16, text: ast.String) bool {
    var at: usize = text.start;
    while (at < text.end) : (at += 16) {
        if (units.len - at < 16) return true;
        if (@reduce(.Max, @as(@Vector(16, u16), units[at..][0..16].*)) >= 0x80) return true;
    }
    return false;
}

noinline fn widen(tree: *ast.Tree, units: []const u16, text: *ast.String) Error!bool {
    const own = units[text.start..text.end];
    for (own) |unit| {
        if (unit >= 0x80) break;
    } else return false;
    const pool = &tree.strings.extra;
    const start = pool.items.len;
    if (own.len * 3 > std.math.maxInt(u32) - start) return error.InvalidTree;
    const target = try pool.addManyAsSlice(tree.allocator(), own.len * 3);
    pool.items.len = start + utf16.encodeUtf8(own, target, .keep).len;
    text.* = .{ .start = @intCast(start), .end = @intCast(pool.items.len) };
    return true;
}

inline fn widenNode(
    comptime tag: ast.NodeTag,
    tree: *ast.Tree,
    units: []const u16,
    index: ast.NodeIndex,
) Error!void {
    @setEvalBranchQuota(100_000);
    var fields = tree.get(tag, index);
    var is_changed = false;
    inline for (comptime std.meta.fieldNames(@TypeOf(fields))) |name| {
        const field = &@field(fields, name);
        if (@TypeOf(field.*) == ast.String) {
            if (mayBeWide(units, field.*) and try widen(tree, units, field)) is_changed = true;
        } else if (@TypeOf(field.*) == ?ast.Hashbang) {
            if (field.*) |*hashbang| is_changed = try widen(tree, units, &hashbang.value);
        }
    }
    if (is_changed) try tree.setData(index, tag, fields);
}

fn adopted(comptime T: type, items: []T) std.ArrayList(T) {
    return .{ .items = items, .capacity = items.len, .pointer_stability = .{} };
}

inline fn validate(
    comptime tag: ast.NodeTag,
    tree: *const ast.Tree,
    node: *const ast.Node,
    units_len: usize,
    index: u32,
) Error!void {
    const T = ast.Fields(tag);
    const info = @typeInfo(T).@"struct";
    const extras = tree.extras.items;
    const spilled = comptime storage.slotsOf(T) - storage.inlineSlotsOf(T);
    if (spilled > 0 and node.slots[storage.slot_count - 1] > extras.len - spilled) {
        return error.InvalidTree;
    }
    inline for (info.field_names, info.field_types, 0..) |name, Field, i| {
        const at = comptime storage.placeOf(T, i);
        const rule = comptime schema.of(@tagName(tag), name);
        if (Field == ast.NodeIndex) {
            try checkChild(rule, tree, storage.slotAt(T, node, extras, at.slot), index);
        } else if (Field == ast.NodeList) {
            const start = storage.slotAt(T, node, extras, at.slot);
            if (start >= extras.len or extras[start] >= extras.len - start) {
                return error.InvalidTree;
            }
            for (extras[start + 1 ..][0..extras[start]]) |child| {
                try checkChild(rule, tree, child, index);
            }
        } else if (Field == ast.String or Field == ?ast.Hashbang) {
            const start = storage.slotAt(T, node, extras, at.slot);
            try checkText(start, storage.slotAt(T, node, extras, at.slot + 1), units_len);
        } else if (Field != bool) {
            const is_phase = Field == ?ast.ImportPhase;
            const width = comptime storage.sizeOf(Field).bit;
            const bits = storage.bitsAt(node.head.flags, at.bit, width) >> @intFromBool(is_phase);
            _ = try enumOf(if (is_phase) ast.ImportPhase else Field, bits);
        }
    }
}

inline fn checkChild(
    comptime rule: schema.Field,
    tree: *const ast.Tree,
    child: u32,
    index: u32,
) Error!void {
    if (child == 0) return if (!rule.nullable) error.InvalidTree;
    if (child >= index or !rule.allows(tree.nodes.items[child].head.tag)) return error.InvalidTree;
}

inline fn checkText(start: u32, end: u32, units_len: usize) Error!void {
    if (start > end or end > units_len) return error.InvalidTree;
}

pub fn enumOf(comptime E: type, bits: anytype) error{InvalidTree}!E {
    const values = comptime std.enums.values(E);
    comptime for (values, 0..) |value, i| std.debug.assert(@backingInt(value) == i);
    if (bits >= values.len) return error.InvalidTree;
    return @fromBackingInt(@intCast(bits));
}

test {
    _ = utf16;
}
