const std = @import("std");
const parser = @import("parser");
const transfer = @import("transfer/root.zig");

const Allocator = std.mem.Allocator;
const Tree = parser.ast.Tree;
const enumOf = transfer.enumOf;

// packed by npm/yuku/core/read.ts, npm/yuku/core/core.ts and npm/yuku/print/index.ts
const source_type_mask = 0b11;
const lang_shift = 2;
const preserve_parens = 1 << 5;
const semantic_errors = 1 << 6;
const attach_comments = 1 << 7;
const tokens = 1 << 8;
pub const utf16 = 1 << 9;
const dialect = 1 << 10;
const max_depth_shift = 11;

const print_minify = 1 << 1;
const print_compact = 1 << 2;
const print_source_map = 1 << 3;
const print_quotes_shift = 4;
const print_comments_shift = 6;
const print_indent_shift = 9;

pub fn parse(gpa: Allocator, source: []const u8, flags: u32, output: anytype) ![]u8 {
    var tree = try parseSource(gpa, source, flags);
    defer tree.deinit();
    if (flags & semantic_errors != 0) try parser.semantic.check(&tree);

    var offsets: transfer.utf16.Offsets = try .init(gpa, tree.source);
    defer offsets.deinit(gpa);

    const sections: transfer.Sections = .{ .nodes = true };
    const out = try output.bytes(transfer.bufferSize(&tree, sections));
    const written = transfer.serializeInto(&tree, &offsets, out, sections);
    std.debug.assert(written == out.len);
    return out;
}

pub fn analyze(gpa: Allocator, source: []const u8, flags: u32, output: anytype) ![]u8 {
    var tree = try parseSource(gpa, source, flags);
    defer tree.deinit();
    const sem = try parser.semantic.analyze(&tree, .{ .check = flags & semantic_errors != 0 });
    return serializeModel(gpa, &tree, &sem, .{ .nodes = true }, output);
}

pub fn printSource(
    gpa: Allocator,
    source: []const u8,
    flags: u32,
    options: u32,
    output: anytype,
) ![]u8 {
    var tree = try parseSource(gpa, source, flags);
    defer tree.deinit();
    return serializePrinted(gpa, &tree, options, output);
}

pub fn printTree(
    gpa: Allocator,
    encoded: transfer.Encoded,
    source: []const u8,
    flags: u32,
    options: u32,
    output: anytype,
) ![]u8 {
    var tree = try treeOf(gpa, encoded, source, flags);
    defer tree.deinit();
    return serializePrinted(gpa, &tree, options, output);
}

pub fn analyzeTree(gpa: Allocator, encoded: transfer.Encoded, flags: u32, output: anytype) ![]u8 {
    var tree = try treeOf(gpa, encoded, "", flags);
    defer tree.deinit();
    if (tree.data(tree.root) != .program) return error.InvalidTree;
    const sem = try parser.semantic.analyze(&tree, .{ .check = false });
    return serializeModel(gpa, &tree, &sem, .{ .nodes = false }, output);
}

fn treeOf(
    gpa: Allocator,
    encoded: transfer.Encoded,
    source: []const u8,
    flags: u32,
) transfer.Error!Tree {
    const options = try parseOptions(flags);
    var tree: Tree = .init(gpa, source);
    errdefer tree.deinit();
    tree.lang = options.lang;
    tree.source_type = options.source_type;
    try transfer.unpack(gpa, &tree, encoded);
    return tree;
}

fn serializePrinted(gpa: Allocator, tree: *Tree, options: u32, output: anytype) ![]u8 {
    const result = try parser.codegen.generate(gpa, tree, try printOptions(options));
    defer result.deinit(gpa);

    var offsets: transfer.utf16.Offsets = try .init(gpa, tree.source);
    defer offsets.deinit(gpa);

    const out = try output.bytes(transfer.printedSize(&result));
    const spans = if (tree.source.len == 0) null else &offsets;
    const written = transfer.serializePrinted(&result, spans, out);
    std.debug.assert(written == out.len);
    return out;
}

fn serializeModel(
    gpa: Allocator,
    tree: *Tree,
    sem: *const parser.semantic.Semantic,
    sections: transfer.Sections,
    output: anytype,
) ![]u8 {
    const records = try parser.semantic.module_record.collect(tree, sem);

    var offsets: transfer.utf16.Offsets = try .init(gpa, tree.source);
    defer offsets.deinit(gpa);

    const out = try output.bytes(transfer.semantic.bufferSize(tree, sem, records, sections));
    const written = transfer.semantic.serializeInto(tree, sem, records, &offsets, out, sections);
    std.debug.assert(written == out.len);
    return out;
}

fn parseSource(gpa: Allocator, source: []const u8, flags: u32) !Tree {
    const options = try parseOptions(flags);
    if (@import("builtin").cpu.arch.isWasm() or options.max_depth <= (parser.Options{}).max_depth)
        return parser.parse(gpa, source, options);

    var job: DeepParse = .{ .gpa = gpa, .source = source, .options = options };
    return job.parse();
}

// Never recurse past the default on the host thread. Only the parser runs on
// the worker. The caller owns the arena and makes all Node-API calls.
const DeepParse = struct {
    gpa: Allocator,
    source: []const u8,
    options: parser.Options,
    result: Allocator.Error!Tree = undefined,

    const stack_size = 32 * 1024 * 1024;

    fn parse(self: *DeepParse) Allocator.Error!Tree {
        if (@import("builtin").os.tag == .windows) {
            const thread = std.Thread.spawn(.{ .stack_size = stack_size }, run, .{self}) catch
                return error.OutOfMemory;
            thread.join();
        } else {
            var attr: std.c.pthread_attr_t = undefined;
            if (pthread_attr_init(&attr) != 0) return error.OutOfMemory;
            defer _ = pthread_attr_destroy(&attr);
            if (pthread_attr_setstacksize(&attr, stack_size) != 0) return error.OutOfMemory;
            var thread: std.c.pthread_t = undefined;
            if (pthread_create(&thread, &attr, start, self) != 0) return error.OutOfMemory;
            if (pthread_join(thread, null) != 0) unreachable;
        }
        return self.result;
    }

    fn run(self: *DeepParse) void {
        self.result = parser.parse(self.gpa, self.source, self.options);
    }

    fn start(self: *DeepParse) callconv(.c) ?*anyopaque {
        self.run();
        return null;
    }

    // Resolve pthreads from the host like Node-API. The same Linux addon
    // runs under glibc and musl and does not link a libc of its own.
    extern fn pthread_attr_init(*std.c.pthread_attr_t) c_int;
    extern fn pthread_attr_destroy(*std.c.pthread_attr_t) c_int;
    extern fn pthread_attr_setstacksize(*std.c.pthread_attr_t, usize) c_int;
    extern fn pthread_create(*std.c.pthread_t, *const std.c.pthread_attr_t, *const @TypeOf(start), *DeepParse) c_int;
    extern fn pthread_join(std.c.pthread_t, ?*?*anyopaque) c_int;
};

fn parseOptions(flags: u32) error{InvalidTree}!parser.Options {
    const depth: u16 = @truncate(flags >> max_depth_shift);
    return .{
        .max_depth = if (depth == 0) (parser.Options{}).max_depth else depth,
        .source_type = try enumOf(parser.ast.SourceType, flags & source_type_mask),
        .lang = try enumOf(parser.ast.Lang, (flags >> lang_shift) & 0b111),
        .preserve_parens = flags & preserve_parens != 0,
        .comments = if (flags & attach_comments != 0) .attach else .collect,
        .tokens = flags & tokens != 0,
        .dialect = flags & dialect != 0,
    };
}

fn printOptions(options: u32) error{InvalidTree}!parser.codegen.Options {
    return .{
        .minify = options & print_minify != 0,
        .format = if (options & print_compact != 0) .compact else .pretty,
        .indent = @truncate(options >> print_indent_shift),
        .quotes = try enumOf(parser.codegen.Quotes, (options >> print_quotes_shift) & 0b11),
        .comments = try enumOf(parser.codegen.Comments, (options >> print_comments_shift) & 0b111),
        .source_map = if (options & print_source_map != 0) .{} else null,
    };
}
