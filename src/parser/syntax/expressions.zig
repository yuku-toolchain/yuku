// pratt parser for JavaScript expressions
// https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Operators/Operator_precedence
// https://tdop.github.io/
const std = @import("std");
const ast = @import("../ast.zig");
const Parser = @import("../parser.zig").Parser;
const Error = @import("../parser.zig").Error;
const Token = @import("../token.zig").Token;
const Precedence = @import("../token.zig").Precedence;

const jsx = @import("jsx/root.zig");
const object = @import("object.zig");
const literals = @import("literals.zig");
const functions = @import("functions.zig");
const class = @import("class.zig");
const parenthesized = @import("parenthesized.zig");
const modules = @import("modules.zig");
const grammar = @import("../grammar.zig");
const static_semantics = @import("spec").static_semantics;
const ts = @import("ts/expressions.zig");
const ts_types = @import("ts/types.zig");
const dialect = @import("../dialect.zig");

pub const ParseExpressionOptions = packed struct {
    /// `[In]`
    allow_in: bool = true,
    allow_arrow_return_type: bool = true,
};

/// `Expression[+In]`
pub inline fn parseFull(parser: *Parser) Error!?ast.NodeIndex {
    return parseExpression(parser, Precedence.Lowest, .{});
}

/// `AssignmentExpression[+In]`
pub inline fn parseAssignment(parser: *Parser) Error!?ast.NodeIndex {
    return parseExpression(parser, Precedence.Assignment, .{});
}

pub inline fn parseSpreadOrAssignment(parser: *Parser) Error!?ast.NodeIndex {
    if (parser.at(.spread)) return parseSpreadElement(parser);
    return parseAssignment(parser);
}

pub inline fn parseExpression(
    parser: *Parser,
    min_precedence: u8,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    return parseExpressionFrom(parser, {}, min_precedence, options);
}

pub fn parseExpressionFrom(
    parser: *Parser,
    first: anytype,
    min_precedence: u8,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    try parser.descend();
    defer parser.ascend();
    if (@TypeOf(first) == void and parser.deep() and !parser.options.dialect and
        startsChain(parser))
        return parseDeepExpression(parser, null, min_precedence, options);
    const left = if (@TypeOf(first) == void)
        try parsePrefix(parser, min_precedence, options) orelse return null
    else
        first;
    return parseTail(parser, left, min_precedence, options, null);
}

// The iterative caller suspends at an assignment so it can parse the right
// operand in its own loop. Other operators follow the same precedence rules.
inline fn parseTail(
    parser: *Parser,
    initial: ast.NodeIndex,
    min_precedence: u8,
    options: ParseExpressionOptions,
    pending: ?*?Assignment,
) Error!?ast.NodeIndex {
    var left = initial;
    const is_ts = parser.tree.isTs();

    while (true) {
        if (comptime dialect.has(.operator)) {
            switch (try dialect.claim(.operator, parser, .{ left, min_precedence })) {
                .decline => {},
                .node => |node| {
                    left = node;
                    continue;
                },
                .failed => return null,
                .end => break,
            }
        }

        const current_token = parser.current_token;

        // `f<T>(x)` binds as a call before the precedence gate can read a relational `f < T`
        if (is_ts and ts_types.isAngleOpen(current_token.tag) and
            maxLeftPrecedence(parser.tree.data(left)) >= Precedence.Call)
        {
            if (try ts.parseTypeArgumentedCallOrInstantiation(parser, left)) |node| {
                left = node;
                continue;
            }
            if (parser.current_token.span.start != current_token.span.start) return null;
        }

        const infix_precedence = current_token.tag.precedence();
        if (infix_precedence < min_precedence or infix_precedence == 0) break;
        if (!isInfix(current_token, is_ts)) break;

        // `a++()` and `() => {}()` stop here and surface as a missing semicolon
        if (infix_precedence > maxLeftPrecedence(parser.tree.data(left))) break;

        if (current_token.tag == .in and !options.allow_in) break;

        const tag = current_token.tag;
        if (tag.isAssignmentOperator()) {
            if (pending == null and parser.deep() and !parser.options.dialect)
                return parseDeepExpression(parser, left, min_precedence, options);
            const assignment = try beginAssignment(parser, left) orelse return null;
            if (pending) |slot| {
                slot.* = assignment;
                return left;
            }
            const right = try parseExpression(parser, infix_precedence, options) orelse return null;
            left = try assignment.finish(parser, right);
            continue;
        }
        left = try (if (tag == .dot)
            parseStaticMemberExpression(parser, left)
        else if (tag == .left_paren)
            parseCallExpression(parser, left, false, .null)
        else if (tag == .left_bracket)
            parseComputedMemberExpression(parser, left, false)
        else if (tag.isBinaryOperator())
            parseBinaryExpression(parser, infix_precedence, left, options)
        else if (tag.isLogicalOperator())
            parseLogicalExpression(parser, infix_precedence, left, options)
        else
            parseInfix(parser, infix_precedence, left, options)) orelse return null;
    }

    return left;
}

inline fn startsChain(parser: *Parser) bool {
    const tag = parser.current_token.tag;
    return tag.isUnaryOperator() or (tag == .await and parser.context.await) or
        (tag == .left_brace and parser.peekAhead().tag == .spread);
}

// Each frame replaces a recursive parseExpression call. Resume the enclosing
// precedence and options after reducing the operand, even for mixed chains.
noinline fn parseDeepExpression(
    parser: *Parser,
    initial: ?ast.NodeIndex,
    min_precedence: u8,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    const Frame = struct {
        precedence: u8,
        options: ParseExpressionOptions,
        operation: union(enum) {
            prefix: Token,
            assignment: Assignment,
            spread: struct { object: u32, spread: u32 },
        },
    };
    const depth = parser.depth;
    defer parser.depth = depth;
    var frames: std.ArrayList(Frame) = .empty;
    defer frames.deinit(parser.allocator());
    var prec = min_precedence;
    var opts = options;
    var operand = initial;

    while (true) {
        if (operand == null and startsChain(parser)) {
            const token = parser.current_token;
            try parser.advance() orelse return null;
            if (token.tag == .left_brace) {
                const spread = try parser.take(.spread) orelse return null;
                try frames.append(parser.allocator(), .{
                    .precedence = prec,
                    .options = opts,
                    .operation = .{ .spread = .{ .object = token.span.start, .spread = spread } },
                });
                prec = Precedence.Assignment;
            } else {
                try frames.append(parser.allocator(), .{
                    .precedence = prec,
                    .options = opts,
                    .operation = .{ .prefix = token },
                });
                prec = Precedence.Unary;
            }
            opts = .{};
            try parser.descend();
            continue;
        }

        const first = operand orelse try parsePrefix(parser, prec, opts) orelse return null;
        var pending: ?Assignment = null;
        const left = try parseTail(parser, first, prec, opts, &pending) orelse return null;
        if (pending) |assignment| {
            try frames.append(parser.allocator(), .{
                .precedence = prec,
                .options = opts,
                .operation = .{ .assignment = assignment },
            });
            prec = Precedence.Assignment;
            operand = null;
            try parser.descend();
            continue;
        }

        const parent = frames.pop() orelse return left;
        parser.ascend();
        prec = parent.precedence;
        opts = parent.options;
        operand = switch (parent.operation) {
            .prefix => |op| if (op.tag == .await)
                try finishAwait(parser, op.span.start, left)
            else
                try finishUnary(parser, op, left),
            .assignment => |assignment| try assignment.finish(parser, left),
            .spread => |starts| blk: {
                const spread = try parser.finish(starts.spread, .{
                    .spread_element = .{ .argument = left },
                });
                const literal = try grammar.parseBracketedFrom(
                    parser,
                    .object,
                    starts.object,
                    spread,
                ) orelse return null;
                break :blk try parser.finish(literal.start, .{
                    .object_expression = .{ .properties = literal.elements },
                });
            },
        };
    }
}

inline fn isInfix(token: Token, is_ts: bool) bool {
    return switch (token.tag) {
        .increment, .decrement, .as, .satisfies => !token.hasLineTerminatorBefore(),
        .logical_not => is_ts and !token.hasLineTerminatorBefore(),
        else => true,
    };
}

inline fn parsePrefix(
    parser: *Parser,
    precedence: u8,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    if (comptime dialect.has(.expression)) {
        if (try dialect.at(.expression, parser, .{})) |expression| return expression;
    }

    const tag = parser.current_token.tag;

    if (tag == .identifier) {
        @branchHint(.likely);
        return literals.parseIdentifier(parser);
    }

    if (tag == .increment or tag == .decrement) return parseUpdateExpression(parser, true, .null);
    if (tag.isUnaryOperator()) return parseUnaryExpression(parser);
    if (tag == .left_paren) return parseParenthesizedOrArrowFunction(parser, precedence, options);
    if (tag == .await and parser.context.await) return parseAwaitExpression(parser);
    if (tag == .yield and parser.context.yield and precedence < Precedence.Additive) {
        return parseYieldExpression(parser, options);
    }
    if (tag == .new) return parseNewExpression(parser);
    if (tag == .import) return parseImportExpression(parser);
    if (tag == .async) return parseAsyncFunctionOrArrow(parser, precedence, options);

    if (tag == .less_than and parser.tree.isTs()) {
        const start = parser.current_token.span.start;
        if (precedence <= Precedence.Assignment) {
            if (try ts.tryParseGenericArrow(parser, false, start, options)) |arrow| {
                return arrow;
            }
        }
        if (!parser.tree.isJsx()) return ts.parseTypeAssertion(parser);
        return jsx.parseJsxExpression(parser);
    }

    return parsePrimaryExpression(parser, precedence);
}

fn parseInfix(
    parser: *Parser,
    precedence: u8,
    left: ast.NodeIndex,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    const token = parser.current_token;
    const tag = token.tag;
    const same_line = !token.hasLineTerminatorBefore();
    std.debug.assert(tag != .dot and tag != .left_paren and tag != .left_bracket);
    std.debug.assert(!tag.isBinaryOperator());
    std.debug.assert(!tag.isLogicalOperator());
    std.debug.assert(!tag.isAssignmentOperator());

    switch (tag) {
        .as, .satisfies => if (parser.tree.isTs()) {
            return ts.parseAsOrSatisfiesExpression(parser, left);
        },
        .logical_not => if (parser.tree.isTs() and same_line) {
            return ts.parseNonNullExpression(parser, left);
        },
        .arrow => {
            if (!same_line) {
                return parser.fail(token.span, "Line terminator not permitted before arrow", .{
                    .help = "Move '=>' to the line of the parameters",
                });
            }
            const start = parser.tree.span(left).start;
            if (parser.tree.data(left) != .identifier_reference) return parser.fail(
                parser.tree.span(left),
                "Unexpected token '=>'",
                .{ .help = "An arrow function takes an identifier or a parenthesized" ++
                    " parameter list" },
            );
            return parenthesized.identifierToArrowFunction(parser, left, false, start, options);
        },
        .increment, .decrement => return parseUpdateExpression(parser, false, left),
        .question => return parseConditionalExpression(parser, precedence, left, options),
        .comma => return parseSequenceExpression(parser, precedence, left, options),
        .template_head, .no_substitution_template => {
            return parseTaggedTemplateExpression(parser, left, .null);
        },
        .optional_chaining => return parseOptionalChain(parser, left),
        else => {},
    }

    return parser.fail(
        token.span,
        try parser.fmt("Unexpected token {s} after the expression", .{
            try parser.describeToken(token),
        }),
        .{ .help = "Add an operator, or end the expression with ';'" },
    );
}

inline fn parsePrimaryExpression(parser: *Parser, precedence: u8) Error!?ast.NodeIndex {
    if (parser.current_token.tag.isNumericLiteral()) {
        return literals.parseNumericLiteral(parser);
    }

    if (parser.at(.less_than) and parser.tree.isJsx()) {
        const expression = try jsx.parseJsxExpression(parser) orelse return null;
        if (parser.tree.isTs()) {
            try parser.report(
                parser.tree.span(expression),
                "JSX expressions must be parenthesized in this position in TypeScript",
                .{ .help = "Wrap the JSX expression in parentheses" },
            );
        }
        return expression;
    }

    return switch (parser.current_token.tag) {
        .private_identifier => blk: {
            const node = try literals.parsePrivateIdentifier(parser) orelse break :blk null;
            if (!parser.at(.in) or precedence > Precedence.Relational) {
                try reportStrayPrivateIdentifier(parser, node);
            }
            break :blk node;
        },
        .string_literal => literals.parseStringLiteral(parser),
        .true, .false => literals.parseBooleanLiteral(parser),
        .null_literal => parser.leaf(.{ .null_literal = .{} }),
        .this => parser.leaf(.{ .this_expression = .{} }),
        .super => parseSuperExpression(parser),
        .slash, .slash_assign => literals.parseRegExpLiteral(parser),
        .template_head => literals.parseTemplateLiteral(parser, false),
        .no_substitution_template => literals.parseNoSubstitutionTemplate(parser, false),
        .left_bracket => parseArrayExpression(parser),
        .left_brace => object.parseObjectExpression(parser),
        .async => blk: {
            const async_token = parser.current_token;
            const async_id = try literals.parseIdentifier(parser) orelse break :blk null;
            if (parser.at(.function) and !parser.current_token.hasLineTerminatorBefore()) {
                break :blk try parseAsyncFunctionExpression(parser, &async_token);
            }
            break :blk async_id;
        },
        .function => functions.parseFunction(parser, .{ .is_expression = true }, null),
        .class => class.parseClass(parser, .{ .is_expression = true }, null),
        .at => class.parseDecoratedClass(parser, .{ .is_expression = true }),
        else => {
            if (parser.current_token.tag.isIdentifierLike()) {
                return literals.parseIdentifier(parser);
            }
            return parser.failExpected("Expected an expression", .{});
        },
    };
}

fn reportStrayPrivateIdentifier(parser: *Parser, node: ast.NodeIndex) Error!void {
    try parser.report(
        parser.tree.span(node),
        "Private identifiers are only allowed in class bodies and may only be used as part of a" ++
            " class member declaration, property access, or on the left-hand-side of an 'in'" ++
            " expression",
        .{ .help = "Use it as 'this.#name' or '#name in obj'" },
    );
}

fn parseParenthesizedExpression(parser: *Parser) Error!?ast.NodeIndex {
    const cover = try grammar.parseBracketed(parser, .parenthesized) orelse return null;
    return parenthesized.coverToParenthesizedExpression(parser, cover);
}

fn parseParenthesizedOrArrowFunction(
    parser: *Parser,
    precedence: u8,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    const start = parser.current_token.span.start;

    if (parser.tree.isTs() and precedence <= Precedence.Assignment) {
        switch (ts.classifyArrowHead(parser)) {
            .yes => return ts.parseArrow(
                parser,
                false,
                start,
                .{ .allow_in = options.allow_in },
                false,
            ),
            .maybe => if (try ts.tryParseArrow(parser, false, start, options)) |arrow| {
                return arrow;
            },
            .no => {},
        }
    }

    const cover = try grammar.parseBracketed(parser, .parenthesized) orelse return null;

    // ts arrows all went through the tristate above, a stray `:` belongs to the outer context
    if (isArrowNext(parser, precedence)) {
        return parenthesized.coverToArrowFunction(parser, cover, start, options);
    }
    return parenthesized.coverToParenthesizedExpression(parser, cover);
}

fn parseAsyncFunctionExpression(parser: *Parser, async_token: *const Token) Error!?ast.NodeIndex {
    std.debug.assert(async_token.tag == .async);
    std.debug.assert(parser.at(.function) and !parser.current_token.hasLineTerminatorBefore());

    try parser.reportIfEscapedKeyword(async_token.*);
    return functions.parseFunction(
        parser,
        .{ .is_expression = true, .is_async = true },
        async_token.span.start,
    );
}

fn parseAsyncFunctionOrArrow(
    parser: *Parser,
    precedence: u8,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    const async_token = parser.current_token;
    const start = async_token.span.start;
    const async_id = try literals.parseIdentifier(parser) orelse return null;

    if (parser.current_token.hasLineTerminatorBefore()) return async_id;

    const next = parser.current_token;

    if (next.tag == .function) return parseAsyncFunctionExpression(parser, &async_token);

    if (next.tag == .left_paren) {
        // an async head can still be a call, so even a sure arrow is only tried
        const arrow_head = ts.classifyArrowHead(parser);
        if (precedence <= Precedence.Assignment and arrow_head != .no) {
            const arrow_options: ParseExpressionOptions = if (arrow_head == .yes)
                .{ .allow_in = options.allow_in }
            else
                options;
            if (try ts.tryParseArrow(parser, true, start, arrow_options)) |arrow| {
                try parser.reportIfEscapedKeyword(async_token);
                return arrow;
            }
        }

        const head = parser.checkpoint();
        const cover = try grammar.parseBracketed(parser, .parenthesized) orelse return null;

        // the lookahead turned it down, so it is reparsed as an arrow to report why
        if (isArrowNext(parser, precedence)) {
            parser.rewind(head);
            try parser.reportIfEscapedKeyword(async_token);
            return ts.parseArrow(parser, true, start, .{ .allow_in = options.allow_in }, false);
        }

        return try parser.finish(start, .{ .call_expression = .{
            .callee = async_id,
            .arguments = cover.elements,
            .optional = false,
        } });
    }

    if (parser.tree.isTs() and next.tag == .less_than and precedence <= Precedence.Assignment) {
        if (try ts.tryParseGenericArrow(parser, true, start, options)) |arrow| {
            try parser.reportIfEscapedKeyword(async_token);
            return arrow;
        }
    }

    if (next.tag.isIdentifierLike() and precedence <= Precedence.Assignment) {
        const after_id = parser.peekAhead();
        if (after_id.tag == .arrow and !after_id.hasLineTerminatorBefore()) {
            try parser.reportIfEscapedKeyword(async_token);
            // an async arrow's parameter is read where `await` is a keyword
            const outer_await = parser.context.await;
            parser.context.await = true;
            const id = try literals.parseIdentifier(parser) orelse return null;
            parser.context.await = outer_await;
            return parenthesized.identifierToArrowFunction(parser, id, true, start, options);
        }
    }

    return async_id;
}

inline fn isArrowNext(parser: *Parser, precedence: u8) bool {
    const token = parser.current_token;
    return token.tag == .arrow and !token.hasLineTerminatorBefore() and
        precedence <= Precedence.Assignment;
}

fn parseUnaryExpression(parser: *Parser) Error!?ast.NodeIndex {
    std.debug.assert(parser.current_token.tag.isUnaryOperator());
    const operator_token = parser.current_token;
    try parser.advance() orelse return null;

    const argument = try parseExpression(parser, Precedence.Unary, .{}) orelse return null;
    return try finishUnary(parser, operator_token, argument);
}

fn finishUnary(parser: *Parser, operator_token: Token, argument: ast.NodeIndex) Error!ast.NodeIndex {
    const span: ast.Span = .{
        .start = operator_token.span.start,
        .end = parser.tree.span(argument).end,
    };

    if (parser.at(.exponent)) {
        const operator = parser.spanText(operator_token.span);
        const space = if (std.ascii.isAlphabetic(operator[0])) " " else "";
        try parser.report(
            span,
            try parser.fmt(
                "A unary expression with the '{s}' operator is not allowed in the left-hand side" ++
                    " of an exponentiation expression",
                .{operator},
            ),
            .{ .help = try parser.fmt(
                "Add parentheses to make the precedence explicit, such as '({s}{s}x) ** y' or" ++
                    " '{s}{s}(x ** y)'",
                .{ operator, space, operator, space },
            ) },
        );
    }

    return try parser.tree.addNode(.{ .unary_expression = .{
        .argument = argument,
        .operator = ast.UnaryOperator.fromToken(operator_token.tag),
    } }, span);
}

fn parseAwaitExpression(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.await) orelse return null;
    const argument = try parseExpression(parser, Precedence.Unary, .{}) orelse return null;
    return try finishAwait(parser, start, argument);
}

fn finishAwait(parser: *Parser, start: u32, argument: ast.NodeIndex) Error!ast.NodeIndex {
    const span: ast.Span = .{ .start = start, .end = parser.tree.span(argument).end };

    if (parser.at(.exponent)) {
        try parser.report(
            span,
            "An 'await' expression is not allowed in the left-hand side of an exponentiation" ++
                " expression",
            .{ .help = "Add parentheses to make the precedence explicit, such as" ++
                " '(await x) ** y'" },
        );
    }

    return try parser.tree.addNode(.{ .await_expression = .{ .argument = argument } }, span);
}

fn parseYieldExpression(parser: *Parser, options: ParseExpressionOptions) Error!?ast.NodeIndex {
    const start = try parser.take(.yield) orelse return null;
    const delegate = !parser.current_token.hasLineTerminatorBefore() and
        (try parser.eat(.star) orelse return null);
    var end = parser.prev_token_end;

    var argument: ast.NodeIndex = .null;
    if (!parser.current_token.hasLineTerminatorBefore()) {
        switch (parser.current_token.tag) {
            .eof, .right_brace, .right_paren, .right_bracket, .colon, .comma, .semicolon => {},
            else => {
                // YieldExpression[?In]
                argument = try parseExpression(parser, Precedence.Assignment, options) orelse
                    return null;
                end = parser.tree.span(argument).end;
            },
        }
    }

    if (delegate and argument == .null) {
        return parser.failExpected("Expected an expression after 'yield*'", .{});
    }
    return try parser.tree.addNode(
        .{ .yield_expression = .{ .argument = argument, .delegate = delegate } },
        .{ .start = start, .end = end },
    );
}

fn parseSuperExpression(parser: *Parser) Error!?ast.NodeIndex {
    const span = parser.current_token.span;
    _ = try parser.take(.super) orelse return null;
    switch (parser.current_token.tag) {
        .left_paren, .dot, .left_bracket => {},
        else => return parser.fail(
            parser.current_token.span,
            "'super' must be followed by an argument list or member access",
            .{ .help = "Call it as 'super()', or access a member as 'super.name' or" ++
                " 'super[name]'" },
        ),
    }
    return try parser.tree.addNode(.{ .super = .{} }, span);
}

fn parseImportExpression(parser: *Parser) Error!?ast.NodeIndex {
    // `import` is a keyword here but stored as an IdentifierName, so reject escapes
    try parser.reportIfEscapedKeyword(parser.current_token);
    const name = try literals.parseIdentifierName(parser) orelse return null;

    switch (parser.current_token.tag) {
        .dot => try parser.advance() orelse return null,
        .left_paren => return modules.parseDynamicImport(parser, name, null),
        else => return parser.fail(
            parser.current_token.span,
            "This use of 'import' is invalid",
            .{ .help = "Use 'import.meta', or call 'import()' with parentheses" },
        ),
    }

    switch (parser.current_token.tag) {
        inline .source, .@"defer" => |tag| {
            try parser.advance() orelse return null;
            const phase = @field(ast.ImportPhase, @tagName(tag));
            return modules.parseDynamicImport(parser, name, phase);
        },
        else => return parseMetaProperty(
            parser,
            name,
            "import",
            "meta",
            "Use 'import.meta', 'import.source()', or 'import.defer()'",
        ),
    }
}

fn parseMetaProperty(
    parser: *Parser,
    meta: ast.NodeIndex,
    comptime keyword: []const u8,
    comptime property_name: []const u8,
    help: []const u8,
) Error!?ast.NodeIndex {
    if (!std.mem.eql(u8, parser.current_token.text(parser.source), property_name)) {
        return parser.fail(
            parser.current_token.span,
            try parser.fmt(
                "{s} is not a valid meta-property for keyword '" ++ keyword ++ "'",
                .{try parser.describeToken(parser.current_token)},
            ),
            .{ .help = help },
        );
    }

    const property = try literals.parseIdentifierName(parser) orelse return null;
    return try parser.finish(parser.tree.span(meta).start, .{
        .meta_property = .{ .meta = meta, .property = property },
    });
}

fn parseNewExpression(parser: *Parser) Error!?ast.NodeIndex {
    try parser.descend();
    defer parser.ascend();
    std.debug.assert(parser.at(.new));
    const start = parser.current_token.span.start;
    try parser.reportIfEscapedKeyword(parser.current_token);
    const new = try literals.parseIdentifierName(parser) orelse return null;

    if (try parser.eat(.dot) orelse return null) {
        return parseMetaProperty(parser, new, "new", "target", "Use 'new.target'");
    }

    var callee: ast.NodeIndex = switch (parser.current_token.tag) {
        .left_paren => try parseParenthesizedExpression(parser) orelse return null,
        .new => try parseNewExpression(parser) orelse return null,
        else => try parsePrimaryExpression(parser, Precedence.New) orelse return null,
    };

    var type_arguments: ast.NodeIndex = .null;

    while (true) {
        // committed type arguments end the callee, unless a tagged template takes them
        if (type_arguments != .null and
            !parser.at(.template_head) and !parser.at(.no_substitution_template))
        {
            break;
        }

        callee = switch (parser.current_token.tag) {
            .dot => try parseStaticMemberExpression(parser, callee) orelse return null,
            .left_bracket => try parseComputedMemberExpression(parser, callee, false) orelse
                return null,
            .template_head, .no_substitution_template => blk: {
                const tagged = try parseTaggedTemplateExpression(
                    parser,
                    callee,
                    type_arguments,
                ) orelse return null;
                type_arguments = .null;
                break :blk tagged;
            },
            // `new (a?.b)!()` is NewExpression(TSNonNull(a?.b), ()), the `!` binds to the callee
            .logical_not => if (parser.tree.isTs() and
                !parser.current_token.hasLineTerminatorBefore())
                try ts.parseNonNullExpression(parser, callee) orelse return null
            else
                break,
            .optional_chaining => return parser.fail(
                parser.current_token.span,
                "Optional chaining is not allowed in a 'new' expression",
                .{ .help = "Use '.' instead of '?.'" },
            ),
            .less_than, .left_shift => blk: {
                if (!parser.tree.isTs()) break;
                type_arguments = try ts.tryParseTypeArgumentsInExpression(parser, false);
                if (type_arguments == .null) break;
                break :blk callee;
            },
            else => break,
        };
    }

    if (parser.tree.data(callee) == .super) {
        return parser.fail(
            parser.tree.span(callee),
            "'super' cannot be the target of a 'new' expression",
            .{ .help = "Call 'super()' instead" },
        );
    }

    var end = parser.tree.span(if (type_arguments != .null) type_arguments else callee).end;
    var arguments: ast.IndexRange = .empty;
    if (parser.at(.left_paren)) {
        arguments = try parseArguments(
            parser,
            "Expected ')' to close the constructor arguments",
        ) orelse return null;
        end = parser.prev_token_end;
    }

    return try parser.tree.addNode(.{ .new_expression = .{
        .callee = callee,
        .arguments = arguments,
        .type_arguments = type_arguments,
    } }, .{ .start = start, .end = end });
}

fn parseUpdateExpression(parser: *Parser, prefix: bool, left: ast.NodeIndex) Error!?ast.NodeIndex {
    const operator_token = parser.current_token;
    try parser.advance() orelse return null;

    const argument = if (prefix)
        try parseExpression(parser, Precedence.Unary, .{}) orelse return null
    else
        left;
    const argument_span = parser.tree.span(argument);
    const unwrapped = static_semantics.unwrapParens(&parser.tree, argument);

    if (!isSimpleAssignmentTarget(parser, unwrapped)) {
        return parser.fail(
            argument_span,
            if (parser.tree.data(unwrapped) == .chain_expression)
                "The operand of an increment or decrement operator may not be an optional" ++
                    " property access"
            else
                "The operand of an increment or decrement operator must be a variable or a" ++
                    " property access",
            .{},
        );
    }

    const span: ast.Span = if (prefix)
        .{ .start = operator_token.span.start, .end = argument_span.end }
    else
        .{ .start = argument_span.start, .end = operator_token.span.end };

    return try parser.tree.addNode(.{ .update_expression = .{
        .argument = unwrapped,
        .operator = ast.UpdateOperator.fromToken(operator_token.tag),
        .prefix = prefix,
    } }, span);
}

fn parseBinaryExpression(
    parser: *Parser,
    precedence: u8,
    left: ast.NodeIndex,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    const operator = ast.BinaryOperator.fromToken(parser.current_token.tag);
    try parser.advance() orelse return null;

    // `**` is right associative
    const next_precedence = if (operator == .exponent) precedence else precedence + 1;

    const right = try parseExpression(parser, next_precedence, options) orelse return null;
    if (parser.tree.data(right) == .private_identifier) {
        try reportStrayPrivateIdentifier(parser, right);
    }

    return try parser.finish(parser.tree.span(left).start, .{
        .binary_expression = .{ .left = left, .right = right, .operator = operator },
    });
}

fn parseLogicalExpression(
    parser: *Parser,
    precedence: u8,
    left: ast.NodeIndex,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    const operator = ast.LogicalOperator.fromToken(parser.current_token.tag);
    try parser.advance() orelse return null;

    const right = try parseExpression(parser, precedence + 1, options) orelse return null;
    const span: ast.Span = .{
        .start = parser.tree.span(left).start,
        .end = parser.tree.span(right).end,
    };

    const left_data = parser.tree.data(left);
    const nested = if (left_data == .logical_expression) left_data else parser.tree.data(right);
    if (nested == .logical_expression) {
        const is_nullish = operator == .nullish_coalescing;
        const nested_operator = nested.logical_expression.operator;
        if (is_nullish != (nested_operator == .nullish_coalescing)) {
            const first, const second = if (left_data == .logical_expression)
                .{ nested_operator, operator }
            else
                .{ operator, nested_operator };
            return parser.fail(
                span,
                try parser.fmt(
                    "'{s}' and '{s}' operations cannot be mixed without parentheses",
                    .{ first.toString(), second.toString() },
                ),
                .{ .help = "Wrap one of the operations in parentheses" },
            );
        }
    }

    return try parser.tree.addNode(
        .{ .logical_expression = .{ .left = left, .right = right, .operator = operator } },
        span,
    );
}

fn parseSequenceExpression(
    parser: *Parser,
    precedence: u8,
    left: ast.NodeIndex,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    const expressions = parser.list();
    defer expressions.deinit();
    try expressions.append(left);
    var last = left;

    while (try parser.eat(.comma) orelse return null) {
        last = try parseExpression(parser, precedence + 1, options) orelse return null;
        try expressions.append(last);
    }

    return try parser.finish(parser.tree.span(left).start, .{
        .sequence_expression = .{ .expressions = try expressions.finish() },
    });
}

const Assignment = struct {
    start: u32,
    target: ast.NodeIndex,
    operator: ast.AssignmentOperator,
    stripped_paren: ?ast.NodeIndex,

    fn finish(self: Assignment, parser: *Parser, right: ast.NodeIndex) Error!ast.NodeIndex {
        // A paren stripped in the rhs must not displace the lhs record, `[(a) = ((b) = c)]`.
        parser.state.stripped_paren = self.stripped_paren;
        return parser.finish(self.start, .{
            .assignment_expression = .{ .left = self.target, .right = right, .operator = self.operator },
        });
    }
};

fn beginAssignment(parser: *Parser, left: ast.NodeIndex) Error!?Assignment {
    const operator = ast.AssignmentOperator.fromToken(parser.current_token.tag);
    const left_span = parser.tree.span(left);
    var target = left;

    if (operator == .assign) {
        try grammar.expressionToPattern(parser, left, .assignable);
    } else if (isSimpleAssignmentTarget(parser, left)) {
        // mirror the paren-stripping that pattern conversion does for `=`
        target = static_semantics.unwrapParens(&parser.tree, left);
    } else {
        @branchHint(.unlikely);

        try parser.report(
            left_span,
            if (parser.tree.data(static_semantics.unwrapParens(&parser.tree, left)) ==
                .chain_expression)
                "The left-hand side of an assignment expression may not be an optional" ++
                    " property access"
            else
                "The left-hand side of an assignment expression must be a variable or a" ++
                    " property access",
            .{},
        );
    }

    try parser.advance() orelse return null;

    return .{
        .start = left_span.start,
        .target = target,
        .operator = operator,
        .stripped_paren = parser.state.stripped_paren,
    };
}

fn parseConditionalExpression(
    parser: *Parser,
    precedence: u8,
    @"test": ast.NodeIndex,
    options: ParseExpressionOptions,
) Error!?ast.NodeIndex {
    const start = parser.tree.span(@"test").start;
    try parser.advance() orelse return null;

    // the consequent is AssignmentExpression[+In]
    const consequent = try parseExpression(
        parser,
        precedence,
        .{ .allow_arrow_return_type = false },
    ) orelse return null;

    if (!try parser.expect(
        .colon,
        "Expected ':' in the conditional expression",
        "Separate the two branches with ':'",
    )) return null;

    // the alternate is AssignmentExpression[?In] and right associative
    const alternate = try parseExpression(parser, precedence, options) orelse return null;

    return try parser.finish(start, .{ .conditional_expression = .{
        .@"test" = @"test",
        .consequent = consequent,
        .alternate = alternate,
    } });
}

pub fn isSimpleAssignmentTarget(parser: *Parser, index: ast.NodeIndex) bool {
    return switch (parser.tree.data(index)) {
        .identifier_reference, .binding_identifier => true,
        .member_expression => |member| !member.optional,
        inline .parenthesized_expression,
        .ts_non_null_expression,
        .ts_as_expression,
        .ts_satisfies_expression,
        .ts_type_assertion,
        => |wrapper| isSimpleAssignmentTarget(parser, wrapper.expression),
        else => false,
    };
}

pub fn parseArrayExpression(parser: *Parser) Error!?ast.NodeIndex {
    const array = try grammar.parseBracketed(parser, .array) orelse return null;
    return try parser.finish(array.start, .{ .array_expression = .{ .elements = array.elements } });
}

inline fn parseStaticMemberExpression(
    parser: *Parser,
    object_node: ast.NodeIndex,
) Error!?ast.NodeIndex {
    _ = try parser.take(.dot) orelse return null;
    return parseMemberProperty(parser, object_node, false);
}

inline fn parseMemberProperty(
    parser: *Parser,
    object_node: ast.NodeIndex,
    optional: bool,
) Error!?ast.NodeIndex {
    const token = parser.current_token;

    const property = if (token.tag.isIdentifierLike()) name: {
        try parser.advanceWithoutEscapeCheck() orelse return null;
        break :name try literals.addIdentifierName(parser, token);
    } else try parsePrivateMemberProperty(parser) orelse return null;

    return try parser.finish(parser.tree.span(object_node).start, .{
        .member_expression = .{
            .object = object_node,
            .property = property,
            .computed = false,
            .optional = optional,
        },
    });
}

fn parsePrivateMemberProperty(parser: *Parser) Error!?ast.NodeIndex {
    if (parser.at(.private_identifier)) return literals.parsePrivateIdentifier(parser);
    return parser.failExpected(
        "Expected a property name after '.'",
        .{ .help = "Use an identifier or a private name such as '#name'" },
    );
}

fn parseComputedMemberExpression(
    parser: *Parser,
    object_node: ast.NodeIndex,
    optional: bool,
) Error!?ast.NodeIndex {
    const open_bracket = parser.current_token.span;
    _ = try parser.take(.left_bracket) orelse return null;

    const property = try parseFull(parser) orelse return null;

    if (!parser.at(.right_bracket)) {
        return parser.failExpected("Expected ']' to close the element access", .{
            .label = .{ .span = open_bracket, .message = "opened here" },
        });
    }
    try parser.advance() orelse return null;

    return try parser.finish(parser.tree.span(object_node).start, .{ .member_expression = .{
        .object = object_node,
        .property = property,
        .computed = true,
        .optional = optional,
    } });
}

pub fn parseCallExpression(
    parser: *Parser,
    callee_node: ast.NodeIndex,
    optional: bool,
    type_arguments: ast.NodeIndex,
) Error!?ast.NodeIndex {
    const arguments = try parseArguments(parser, "Expected ')' to close the call arguments") orelse
        return null;

    return try parser.finish(parser.tree.span(callee_node).start, .{ .call_expression = .{
        .callee = callee_node,
        .arguments = arguments,
        .optional = optional,
        .type_arguments = type_arguments,
    } });
}

fn parseArguments(parser: *Parser, comptime message: []const u8) Error!?ast.IndexRange {
    const open_paren = parser.current_token.span;
    _ = try parser.take(.left_paren) orelse return null;

    const list = parser.list();
    defer list.deinit();
    while (!parser.at(.right_paren) and !parser.at(.eof)) {
        try list.append(try parseSpreadOrAssignment(parser) orelse return null);
        if (!(try parser.eat(.comma) orelse return null)) break;
    }
    const arguments = try list.finish();

    if (!parser.at(.right_paren)) {
        try parser.reportExpected(message, .{
            .help = "Separate the arguments with ','",
            .label = .{ .span = open_paren, .message = "opened here" },
        });
        return null;
    }
    try parser.advance() orelse return null;
    return arguments;
}

pub fn parseSpreadElement(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.spread) orelse return null;
    const argument = try parseAssignment(parser) orelse return null;
    return try parser.finish(start, .{ .spread_element = .{ .argument = argument } });
}

pub fn parseTaggedTemplateExpression(
    parser: *Parser,
    tag_node: ast.NodeIndex,
    type_arguments: ast.NodeIndex,
) Error!?ast.NodeIndex {
    const start = parser.tree.span(tag_node).start;

    const quasi = if (parser.at(.no_substitution_template))
        try literals.parseNoSubstitutionTemplate(parser, true) orelse return null
    else
        try literals.parseTemplateLiteral(parser, true) orelse return null;

    return try parser.finish(start, .{ .tagged_template_expression = .{
        .tag = tag_node,
        .quasi = quasi,
        .type_arguments = type_arguments,
    } });
}

fn parseOptionalChain(parser: *Parser, left: ast.NodeIndex) Error!?ast.NodeIndex {
    const is_ts = parser.tree.isTs();
    const chain_start = parser.tree.span(left).start;
    try parser.advance() orelse return null;

    var expr = try parseOptionalChainElement(parser, left) orelse return null;

    while (true) {
        switch (parser.current_token.tag) {
            .dot => expr = try parseStaticMemberExpression(parser, expr) orelse return null,
            .left_bracket => expr = try parseComputedMemberExpression(parser, expr, false) orelse
                return null,
            .left_paren => expr = try parseCallExpression(parser, expr, false, .null) orelse
                return null,
            .optional_chaining => {
                try parser.advance() orelse return null;
                expr = try parseOptionalChainElement(parser, expr) orelse return null;
            },
            // `m?.[0]!` is ChainExpression(TSNonNullExpression(m?.[0]))
            .logical_not => {
                if (!is_ts or parser.current_token.hasLineTerminatorBefore()) break;
                expr = try ts.parseNonNullExpression(parser, expr) orelse return null;
            },
            // a generic call stays in the chain, bare type arguments close it
            .less_than, .left_shift => {
                if (!is_ts) break;
                const type_arguments = try ts.tryParseTypeArgumentsInExpression(parser, true);
                if (type_arguments == .null) break;
                expr = try parseCallExpression(parser, expr, false, type_arguments) orelse
                    return null;
            },
            .template_head, .no_substitution_template => {
                try parser.report(
                    parser.current_token.span,
                    "Tagged template expressions are not permitted in an optional chain",
                    .{ .help = "Wrap the optional chain in parentheses" },
                );
                break;
            },
            else => break,
        }
    }

    return try parser.finish(chain_start, .{ .chain_expression = .{ .expression = expr } });
}

// caller already consumed the `?.`
fn parseOptionalChainElement(parser: *Parser, object_node: ast.NodeIndex) Error!?ast.NodeIndex {
    const tag = parser.current_token.tag;

    if (tag.isIdentifierLike() or tag == .private_identifier) {
        return parseMemberProperty(parser, object_node, true);
    }

    // only a generic call follows `?.` directly, `a?.<T>` alone or before a template rewinds
    if (parser.tree.isTs() and ts_types.isAngleOpen(tag)) {
        const type_arguments = try ts.tryParseTypeArgumentsInExpression(parser, true);
        if (type_arguments != .null) {
            return parseCallExpression(parser, object_node, true, type_arguments);
        }
    }

    return switch (tag) {
        .left_bracket => parseComputedMemberExpression(parser, object_node, true),
        .left_paren => parseCallExpression(parser, object_node, true, .null),
        .template_head, .no_substitution_template => parser.fail(
            parser.current_token.span,
            "Tagged template expressions are not permitted in an optional chain",
            .{ .help = "Remove the '?.' before the template" },
        ),
        else => parser.failExpected(
            "Expected a property name, '[', or '(' after '?.'",
            .{ .help = "Write 'a?.b', 'a?.[key]', or 'a?.()'" },
        ),
    };
}

pub const LeftHandSideContext = enum {
    extends_clause,
    decorator,
};

/// https://tc39.es/ecma262/#prod-LeftHandSideExpression
pub fn parseLeftHandSideExpression(
    parser: *Parser,
    context: LeftHandSideContext,
) Error!?ast.NodeIndex {
    try parser.descend();
    defer parser.ascend();
    var expr: ast.NodeIndex = switch (parser.current_token.tag) {
        .left_paren => try parseParenthesizedExpression(parser) orelse return null,
        .new => try parseNewExpression(parser) orelse return null,
        .import => try parseImportExpression(parser) orelse return null,
        else => try parsePrimaryExpression(parser, Precedence.Call) orelse return null,
    };

    const is_ts = parser.tree.isTs();

    while (true) {
        expr = switch (parser.current_token.tag) {
            .dot => try parseStaticMemberExpression(parser, expr) orelse return null,
            .left_bracket => switch (context) {
                .extends_clause => try parseComputedMemberExpression(parser, expr, false) orelse
                    return null,
                .decorator => break,
            },
            .left_paren => try parseCallExpression(parser, expr, false, .null) orelse return null,
            .template_head, .no_substitution_template => try parseTaggedTemplateExpression(
                parser,
                expr,
                .null,
            ) orelse return null,
            .optional_chaining => try parseOptionalChain(parser, expr) orelse return null,
            .logical_not => if (is_ts and !parser.current_token.hasLineTerminatorBefore())
                try ts.parseNonNullExpression(parser, expr) orelse return null
            else
                break,
            .less_than, .left_shift => if (is_ts)
                (try ts.parseTypeArgumentedCallOrInstantiation(parser, expr)) orelse break
            else
                break,
            else => break,
        };
    }

    return expr;
}

inline fn maxLeftPrecedence(data: ast.NodeData) u8 {
    return switch (data) {
        .arrow_function_expression,
        .yield_expression,
        .conditional_expression,
        .assignment_expression,
        .sequence_expression,
        => Precedence.Comma,
        .update_expression,
        .unary_expression,
        .await_expression,
        .binary_expression,
        .logical_expression,
        .ts_as_expression,
        .ts_satisfies_expression,
        => Precedence.Unary,
        else => std.math.maxInt(u8),
    };
}
