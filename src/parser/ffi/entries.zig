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

const print_minify = 1 << 1;
const print_compact = 1 << 2;
const print_source_map = 1 << 3;
const print_quotes_shift = 4;
const print_comments_shift = 6;
const print_indent_shift = 9;

pub fn parse(gpa: Allocator, source: []const u8, flags: u32, output: anytype) ![]u8 {
    var tree = try parser.parse(gpa, source, try parseOptions(flags));
    defer tree.deinit();
    if (flags & semantic_errors != 0) try parser.semantic.check(&tree);

    return transfer.serialize(&tree, null, true, output);
}

pub fn analyze(gpa: Allocator, source: []const u8, flags: u32, output: anytype) ![]u8 {
    var tree = try parser.parse(gpa, source, try parseOptions(flags));
    defer tree.deinit();
    const sem = try parser.semantic.analyze(&tree, .{ .check = flags & semantic_errors != 0 });
    return transfer.serialize(&tree, &sem, true, output);
}

pub fn printSource(
    gpa: Allocator,
    source: []const u8,
    flags: u32,
    options: u32,
    output: anytype,
) ![]u8 {
    var tree = try parser.parse(gpa, source, try parseOptions(flags));
    defer tree.deinit();
    return print(gpa, &tree, options, output);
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
    return print(gpa, &tree, options, output);
}

pub fn analyzeTree(gpa: Allocator, encoded: transfer.Encoded, flags: u32, output: anytype) ![]u8 {
    var tree = try treeOf(gpa, encoded, "", flags);
    defer tree.deinit();
    if (tree.tag(tree.root) != .program) return error.InvalidTree;
    const sem = try parser.semantic.analyze(&tree, .{ .check = false });
    return transfer.serialize(&tree, &sem, false, output);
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
    try transfer.adopt(&tree, encoded);
    return tree;
}

fn print(gpa: Allocator, tree: *Tree, options: u32, output: anytype) ![]u8 {
    const result = try parser.codegen.generate(gpa, tree, try printOptions(options));
    defer result.deinit(gpa);
    return transfer.serializePrinted(tree, &result, output);
}

fn parseOptions(flags: u32) error{InvalidTree}!parser.Options {
    return .{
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
