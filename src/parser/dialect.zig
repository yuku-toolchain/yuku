//! The dialect compiled into the parser, which adds its own syntax to JavaScript, TypeScript, or
//! JSX. See https://yuku.fyi/parser/dialect/.

const std = @import("std");
const ast = @import("ast.zig");
const core = @import("parser.zig");
const grammar = @import("grammar.zig");
const statements = @import("syntax/statements.zig");
const expressions = @import("syntax/expressions.zig");
const patterns = @import("syntax/patterns.zig");
const ts = @import("syntax/ts/types.zig");
const jsx = @import("syntax/jsx/root.zig");

const Bound = @import("dialect");
const NodeIndex = ast.NodeIndex;
const Allocator = std.mem.Allocator;

pub const Error = core.Error;
pub const PatternContext = grammar.PatternContext;
pub const Printer = @import("codegen/printer.zig").DialectPrinter;

/// Collects children of unknown count, to `deinit` before an enclosing list continues.
pub const List = core.Parser.List;

/// Where the parser asks the dialect first, through its `pub fn` of the same name.
pub const Position = enum {
    statement,
    expression,
    operator,
    function_body,
    jsx_child,
    jsx_attribute,
    jsx_element_name,
    module_specifier,
};

pub const Claim = union(enum) {
    /// Not the dialect's syntax, with nothing consumed.
    decline,
    /// The parsed node, with the current token past it.
    node: NodeIndex,
    /// A diagnostic was reported.
    failed,
    /// At `operator`, the expression ends before the current token.
    end,
};

/// What a node kind is, to JavaScript and to semantic analysis.
pub const Shape = struct {
    /// The `type` the node has in JavaScript.
    type: []const u8,
    /// Its children in order, one ending in `[]` taking those left over as an array.
    fields: []const []const u8 = &.{},
    /// A JSON object of the properties every node of the kind has in JavaScript.
    properties: []const u8 = "{}",
    block_scope: bool = false,
    /// A binding identifier inside declares a `let`-like binding.
    lexical_bindings: bool = false,
    /// A binding identifier inside declares a catch parameter.
    catch_bindings: bool = false,
    /// A loop, which `break` and `continue` inside end or skip.
    iteration: bool = false,
    /// A switch, which `break` inside ends.
    @"switch": bool = false,
    /// Text, which prints and decodes in JavaScript as the source text of its span.
    text: bool = false,
};

/// A kind of file the dialect reads: an extension, and the standard language it extends there.
pub const File = struct { extension: []const u8, lang: ast.Lang };

pub const bound = @hasDecl(Bound, "files");
pub const files: []const File = if (bound) Bound.files else &.{};
pub const Kind = if (@hasDecl(Bound, "Node")) Bound.Node else enum(u16) { _ };

pub const description: []const u8 = if (bound) describe() else "";

pub inline fn has(comptime position: Position) bool {
    return bound and @hasDecl(Bound, @tagName(position));
}

pub fn shape(kind: Kind) Shape {
    if (comptime @hasDecl(Bound, "Node")) return kind.shape();
    unreachable;
}

pub inline fn at(
    comptime position: Position,
    inner: *core.Parser,
    args: anytype,
) Error!??NodeIndex {
    return switch (try claim(position, inner, args)) {
        .decline => null,
        .node => |node| node,
        .failed => @as(?NodeIndex, null),
        .end => unreachable,
    };
}

pub inline fn claim(comptime position: Position, inner: *core.Parser, args: anytype) Error!Claim {
    if (!inner.options.dialect) return .decline;
    const token_start = inner.current_token.span.start;
    const nodes_len = inner.tree.nodes.len;
    var parser: Parser = .{ .inner = inner };
    const result = try @call(.auto, @field(Bound, @tagName(position)), .{&parser} ++ args);
    switch (result) {
        .decline => std.debug.assert(inner.current_token.span.start == token_start and
            inner.tree.nodes.len == nodes_len),
        .node => |node| std.debug.assert(@backingInt(node) >= nodes_len),
        .failed => std.debug.assert(inner.diagnostics.items.len > 0),
        .end => std.debug.assert(position == .operator),
    }
    return result;
}

pub const prints = @hasDecl(Bound, "print");

pub inline fn print(printer: *Printer, kind: Kind, children: []const NodeIndex) void {
    Bound.print(printer, kind, children);
}

/// The parser as a dialect drives it, its positions applying inside every production.
pub const Parser = struct {
    inner: *core.Parser,

    pub inline fn tree(p: *const Parser) *ast.Tree {
        return &p.inner.tree;
    }

    pub inline fn token(p: *const Parser) ast.Token {
        return p.inner.current_token;
    }

    /// The token at or after `offset` in the current lexer mode, without moving or reporting.
    pub fn tokenAt(p: *const Parser, offset: u32) ast.Token {
        std.debug.assert(offset <= p.inner.source.len);
        var peek = p.inner.beginPeek();
        defer peek.end();
        p.inner.lexer.rewindTo(offset);
        return peek.next();
    }

    /// False after a lexical error was reported.
    pub inline fn advance(p: *const Parser) Error!bool {
        return try p.inner.advance() != null;
    }

    pub inline fn expect(
        p: *const Parser,
        comptime tag: ast.TokenTag,
        message: []const u8,
    ) Error!bool {
        return p.inner.expect(tag, message, null);
    }

    /// Makes the token at `offset` current, as a JSX child that starts with tokens needs.
    pub fn seek(p: *const Parser, offset: u32) Error!bool {
        std.debug.assert(offset >= p.inner.current_token.span.start);
        p.inner.lexer.rewindTo(offset);
        const empty: ast.Token = .{ .span = .{ .start = offset, .end = offset }, .tag = .jsx_text };
        return try p.inner.advanceWithRescannedToken(empty) != null;
    }

    /// Ends a statement at `end`, with a `;` or where one is inserted, returning where it ends.
    pub inline fn semicolon(p: *const Parser, end: u32) Error!?u32 {
        const written = p.inner.at(.semicolon);
        try p.inner.eatSemicolon() orelse return null;
        return if (written) p.inner.prev_token_end else end;
    }

    pub fn report(p: *const Parser, span: ast.Span, message: []const u8) Allocator.Error!void {
        try p.inner.diagnostics.append(p.inner.allocator(), .{ .message = message, .span = span });
    }

    pub inline fn parseStatement(p: *const Parser) Error!?NodeIndex {
        return statements.parseStatement(p.inner, .other);
    }

    /// An expression whose operators bind at `precedence` or tighter.
    pub inline fn parseExpression(p: *const Parser, precedence: u8) Error!?NodeIndex {
        return expressions.parseExpression(p.inner, precedence, .{});
    }

    /// An identifier, array, or object pattern, with its type annotation in TypeScript.
    pub fn parseBindingPattern(p: *const Parser) Error!?NodeIndex {
        const pattern = try patterns.parseBindingPattern(p.inner) orelse return null;
        return ts.parsePatternTypeAnnotation(p.inner, pattern);
    }

    /// Turns `expression` into the pattern it is written as, reporting what cannot be one.
    pub inline fn toPattern(
        p: *const Parser,
        expression: NodeIndex,
        comptime context: PatternContext,
    ) Error!void {
        return grammar.expressionToPattern(p.inner, expression, context);
    }

    /// Whether `await` is an operator here, in an async function or a module's top level.
    pub inline fn canAwait(p: *const Parser) bool {
        return p.inner.context.await;
    }

    /// Ends the directive prologue of a `function_body`, at its first part that is no statement.
    pub inline fn endDirectivePrologue(p: *const Parser) void {
        p.inner.context.directive_prologue = false;
    }

    /// The `{ expression }` at the current `{` in a tag.
    pub inline fn parseJsxExpressionContainer(p: *const Parser) Error!?NodeIndex {
        return jsx.parseJsxBraces(p.inner, .attribute_value);
    }

    /// The element or fragment at the current `<`, leaving its last `>` current.
    pub inline fn parseJsxElement(p: *const Parser) Error!?NodeIndex {
        std.debug.assert(p.inner.at(.less_than));
        return jsx.parseJsxElement(p.inner, .child);
    }

    /// One of the dialect's nodes, its children in `fields` order and `.null` for an absent one.
    pub fn addNode(
        p: *const Parser,
        kind: Kind,
        children: []const NodeIndex,
        span: ast.Span,
    ) Allocator.Error!NodeIndex {
        const node_shape = kind.shape();
        std.debug.assert(children.len == node_shape.fields.len or listField(node_shape) != null);
        for (children) |child| if (child != .null) {
            std.debug.assert(p.tree().span(child).start >= span.start);
            std.debug.assert(p.tree().span(child).end <= span.end);
        };
        return p.tree().addNode(.{ .dialect = .{
            .kind = kind,
            .children = try p.tree().addExtra(children),
            .text = if (node_shape.text) p.tree().sourceSlice(span.start, span.end) else .empty,
        } }, span);
    }

    /// The source text in a non-empty `span` as JSX text.
    pub fn addJsxText(p: *const Parser, span: ast.Span) Allocator.Error!NodeIndex {
        std.debug.assert(span.start < span.end);
        const value = p.inner.jsxValue(span.start, span.end) catch |err| return @errorCast(err);
        return p.tree().addNode(.{ .jsx_text = .{
            .value = value,
            .raw = p.tree().sourceSlice(span.start, span.end),
        } }, span);
    }

    /// Records a comment where the standard grammar reads none, as in text, in source order.
    pub fn recordComment(
        p: *const Parser,
        @"type": ast.Comment.Type,
        span: ast.Span,
    ) Allocator.Error!void {
        std.debug.assert(p.inner.source[span.start] == '/');
        return p.inner.lexer.recordComment(@"type", span.start, span.end, 2);
    }

    pub inline fn list(p: *const Parser) List {
        return p.inner.list();
    }
};

fn listField(node_shape: Shape) ?usize {
    for (node_shape.fields, 0..) |field, i| if (std.mem.endsWith(u8, field, "[]")) return i;
    return null;
}

fn describe() []const u8 {
    comptime {
        @setEvalBranchQuota(100_000);
        var json: []const u8 = "{\"files\":[";
        for (files, 0..) |file, i| json = json ++ (if (i == 0) "" else ",") ++ std.fmt.comptimePrint(
            "{{\"extension\":\"{s}\",\"lang\":\"{t}\"}}",
            .{ file.extension, file.lang },
        );
        json = json ++ "],\"shapes\":[";
        for (std.enums.values(Kind), 0..) |kind, i| {
            if (@backingInt(kind) != i) @compileError("a dialect's Node kinds count up from 0");
            const node = kind.shape();
            const list: i32 = if (listField(node)) |index| index else -1;
            var fields: []const u8 = "";
            for (node.fields, 0..) |field, j| {
                if (j > list and list >= 0 and std.mem.endsWith(u8, field, "[]")) {
                    @compileError("a dialect node takes one list field");
                }
                const name = std.mem.trimEnd(u8, field, "[]");
                fields = fields ++ (if (j == 0) "" else ",") ++ "\"" ++ name ++ "\"";
            }
            if (node.text and node.fields.len > 0) @compileError("a dialect text node has no fields");
            json = json ++ (if (i == 0) "" else ",") ++ std.fmt.comptimePrint(
                "{{\"type\":\"{s}\",\"fields\":[{s}],\"list\":{d},\"properties\":{s},\"text\":{}}}",
                .{ node.type, fields, list, node.properties, node.text },
            );
        }
        return json ++ "]}";
    }
}

comptime {
    if (!bound and @typeInfo(Bound).@"struct".decl_names.len > 0) {
        @compileError("a dialect lists the `files` it reads");
    }
    if (std.enums.values(Kind).len > std.math.maxInt(u16)) @compileError("too many dialect nodes");
}
