const std = @import("std");
const parser = @import("parser");

const helpers = @import("../helpers.zig");

const ast = parser.ast;
const testing = std.testing;

const source = "\"use client\";\n/a/g;\n<a b=\"&amp;\" c=\"&amp;\">&copy;&#10;<i>old</i></a>;";

fn parse() !ast.Tree {
    var tree = try parser.parse(testing.allocator, source, .{ .lang = .jsx });
    errdefer tree.deinit();
    try testing.expect(!tree.hasErrors());
    return tree;
}

fn expectPrinted(tree: *const ast.Tree, expected: []const u8) !void {
    const printed = try parser.codegen.generate(testing.allocator, tree, .{});
    defer printed.deinit(testing.allocator);
    try testing.expectEqualStrings(expected, printed.code);
}

test "an edited value wins over its stale raw lexeme" {
    var tree = try parse();
    defer tree.deinit();
    const body = tree.extra(tree.get(.program, tree.root).body);
    const server = try tree.addString("use server");
    const directive = tree.get(.directive, body[0]);
    var literal = tree.get(.string_literal, directive.expression);
    literal.value = server;
    try tree.setData(directive.expression, .string_literal, literal);
    try tree.setData(body[0], .directive, .{
        .expression = directive.expression,
        .value = server,
    });

    const element = tree.get(.jsx_element, tree.get(.expression_statement, body[2]).expression);
    const opening = tree.get(.jsx_opening_element, element.opening_element);
    const attribute = tree.get(.jsx_attribute, tree.extra(opening.attributes)[0]);
    var string = tree.get(.string_literal, attribute.value);
    string.value = try tree.addString("x \"y\"");
    try tree.setData(attribute.value, .string_literal, string);
    const inner = tree.get(.jsx_element, tree.extra(element.children)[1]);
    const text_index = tree.extra(inner.children)[0];
    var text = tree.get(.jsx_text, text_index);
    text.value = try tree.addString("a < b { c } & d");
    try tree.setData(text_index, .jsx_text, text);

    try expectPrinted(&tree, "\"use server\";\n/a/g;\n" ++
        "<a b=\"x &#34;y&#34;\" c=\"&amp;\">&copy;&#10;" ++
        "<i>a &#60; b &#123; c &#125; &#38; d</i></a>;");
}

test "a node without a raw lexeme prints from its value" {
    var tree = try parse();
    defer tree.deinit();
    for (1..tree.nodes.items.len) |i| {
        const index: ast.NodeIndex = @fromBackingInt(@intCast(i));
        switch (tree.tag(index)) {
            inline .string_literal, .jsx_text => |tag| {
                var text = tree.get(tag, index);
                text.raw = .empty;
                try tree.setData(index, tag, text);
            },
            else => {},
        }
    }

    try expectPrinted(&tree, "\"use client\";\n/a/g;\n" ++
        "<a b=\"&#38;\" c=\"&#38;\">©\n<i>old</i></a>;");
}

test "an empty regular expression pattern prints as an empty group" {
    var tree = try parse();
    defer tree.deinit();
    const body = tree.extra(tree.get(.program, tree.root).body);
    const regexp = tree.get(.expression_statement, body[1]).expression;
    var literal = tree.get(.regexp_literal, regexp);
    literal.pattern = .empty;
    try tree.setData(regexp, .regexp_literal, literal);

    try expectPrinted(&tree, "\"use client\";\n/(?:)/g;\n" ++
        "<a b=\"&amp;\" c=\"&amp;\">&copy;&#10;<i>old</i></a>;");
}

test "every allocation failure while printing returns an error" {
    const repeat = helpers.repeat;
    const text = repeat("a=[1,2,3];", 64) ++ "x" ++ repeat(".y", 8192) ++ ";<a b=\"&amp;\"/>;";
    var tree = try parser.parse(testing.allocator, text, .{ .lang = .jsx, .comments = .attach });
    defer tree.deinit();
    try testing.expect(!tree.hasErrors());

    const plans = [_]parser.codegen.Options{ .{ .source_map = .{} }, .{ .max_depth = 3 } };
    for (plans) |options| {
        var index: usize = 0;
        while (true) : (index += 1) {
            var failing: std.testing.FailingAllocator = .init(testing.allocator, .{
                .fail_index = index,
            });
            const printed = parser.codegen.generate(failing.allocator(), &tree, options) catch |err| {
                try testing.expectEqual(error.OutOfMemory, err);
                continue;
            };
            defer printed.deinit(failing.allocator());
            try testing.expect(!failing.has_induced_failure);
            const diagnosed = printed.diagnostics.len > 0;
            try testing.expectEqual(options.source_map == null, diagnosed);
            if (!diagnosed) try testing.expect(printed.code.len > text.len);
            break;
        }
    }
}
