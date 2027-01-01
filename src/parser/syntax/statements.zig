const std = @import("std");
const ast = @import("../ast.zig");
const TokenTag = @import("../token.zig").TokenTag;
const Parser = @import("../parser.zig").Parser;
const Error = @import("../parser.zig").Error;

const expressions = @import("expressions.zig");
const variables = @import("variables.zig");
const literals = @import("literals.zig");
const patterns = @import("patterns.zig");
const functions = @import("functions.zig");
const class = @import("class.zig");
const for_loop = @import("for_loop.zig");
const modules = @import("modules.zig");
const ts_types = @import("ts/types.zig");
const ts_decl = @import("ts/statements.zig");
const dialect = @import("../dialect.zig");

pub fn parseStatement(parser: *Parser, body: Parser.BodyKind) Error!?ast.NodeIndex {
    try parser.descend();
    defer parser.ascend();

    parser.context.directive_prologue = parser.context.directive_prologue and
        parser.at(.string_literal);

    if (comptime dialect.has(.statement)) {
        if (try dialect.at(.statement, parser, .{})) |statement| return statement;
    }

    if (parser.at(.identifier)) return parseExpressionOrLabeledStatementOrDirective(parser);

    return switch (parser.current_token.tag) {
        .at => checkImportExportPosition(parser, try parseDecoratedStatement(parser), body),
        .await => parseAwaitUsingOrExpression(parser),
        .import => checkImportExportPosition(parser, switch (parser.peekAhead().tag) {
            .left_paren, .dot => try parseExpressionStatement(parser),
            else => try modules.parseImportDeclaration(parser, null),
        }, body),
        .async => parseAsyncFunctionOrExpression(parser),
        .@"var" => variables.parseVariableDeclaration(parser, .{}, null),
        .@"const" => if (parser.tree.isTs() and ts_decl.isConstEnumHead(parser.peekAhead()))
            ts_decl.parseTsDeclaration(parser)
        else
            variables.parseVariableDeclaration(parser, .{}, null),
        .let => if (variables.isLetIdentifier(parser))
            parseExpressionStatement(parser)
        else
            variables.parseVariableDeclaration(parser, .{}, null),
        .using => if (variables.isUsingIdentifier(parser))
            parseExpressionStatement(parser)
        else
            variables.parseVariableDeclaration(parser, .{}, null),
        .function => functions.parseFunction(parser, .{}, null),
        .class => class.parseClass(parser, .{}, null),
        .type, .interface, .@"enum", .namespace, .module, .global, .declare, .abstract => {
            if (ts_decl.isStartOfTsDeclaration(parser)) return ts_decl.parseTsDeclaration(parser);
            return parseExpressionOrLabeledStatementOrDirective(parser);
        },
        .@"export" => checkImportExportPosition(
            parser,
            try modules.parseExportDeclaration(parser),
            body,
        ),
        .@"if" => parseIfStatement(parser),
        .@"switch" => parseSwitchStatement(parser),
        .@"for" => for_loop.parseForStatement(parser),
        .@"while" => parseWhileStatement(parser),
        .do => parseDoWhileStatement(parser),
        .with => parseWithStatement(parser),
        .@"break" => parseBreakOrContinueStatement(parser, .@"break"),
        .@"continue" => parseBreakOrContinueStatement(parser, .@"continue"),
        .@"return" => parseReturnStatement(parser),
        .throw => parseThrowStatement(parser),
        .@"try" => parseTryStatement(parser),
        .left_brace => if (parser.deep() and !parser.options.dialect)
            parseDeepBlock(parser)
        else
            parseBlockStatement(parser),
        .debugger => parseDebuggerStatement(parser),
        .semicolon => parser.leaf(.{ .empty_statement = .{} }),
        else => parseExpressionOrLabeledStatementOrDirective(parser),
    };
}

pub fn parseSingleStatement(parser: *Parser) Error!?ast.NodeIndex {
    const statement = try parseStatement(parser, .other) orelse return null;
    const tree = &parser.tree;
    const span = tree.span(statement);

    const end: u32, const message: []const u8 = switch (tree.data(statement)) {
        .function => |function| .{
            tree.span(function.params).end,
            if (function.async and function.generator)
                "Async generators can only be declared at the top level or inside a block"
            else if (function.async)
                "Async functions can only be declared at the top level or inside a block"
            else if (function.generator)
                "Generators can only be declared at the top level or inside a block"
            else
                return statement,
        },
        .class => |declaration| .{
            if (declaration.id != .null) tree.span(declaration.id).end else span.end,
            "Classes can only be declared at the top level or inside a block",
        },
        .variable_declaration => |declaration| switch (declaration.kind) {
            .@"var" => return statement,
            else => |kind| .{
                span.end,
                try parser.fmt("'{s}' declarations can only be declared inside a block", .{
                    kind.toString(),
                }),
            },
        },
        else => return statement,
    };

    try parser.report(
        .{ .start = span.start, .end = end },
        message,
        .{ .help = "Wrap the declaration in a block" },
    );
    return statement;
}

fn parseParenthesizedHead(
    parser: *Parser,
    comptime open_message: []const u8,
    comptime close_message: []const u8,
) Error!?ast.NodeIndex {
    if (!try parser.expect(.left_paren, open_message, null)) return null;
    const expression = try expressions.parseFull(parser) orelse return null;
    if (!try parser.expect(.right_paren, close_message, null)) return null;
    return expression;
}

fn checkImportExportPosition(
    parser: *Parser,
    statement: ?ast.NodeIndex,
    body: Parser.BodyKind,
) Error!?ast.NodeIndex {
    const node = statement orelse return null;
    const outside_module: []const u8, const nested: []const u8 = switch (parser.tree.data(node)) {
        .import_declaration => .{
            "Cannot use an import declaration outside a module",
            "An import declaration can only be used at the top level of a module",
        },
        .export_named_declaration => .{
            "Cannot use an export declaration outside a module",
            "An export declaration can only be used at the top level of a module",
        },
        .export_default_declaration => .{
            "Cannot use 'export default' outside a module",
            "A default export must be at the top level of a file or module declaration",
        },
        .export_all_declaration => .{
            "Cannot use 'export *' outside a module",
            "An 'export *' declaration can only be used at the top level of a module",
        },
        else => return node,
    };
    const span = parser.tree.span(node);
    std.debug.assert(span.start < span.end);
    if (body == .module_block) std.debug.assert(parser.tree.isTs());

    switch (body) {
        .program => if (!parser.tree.isModule()) try parser.report(span, outside_module, .{}),
        .module_block => {},
        .function, .other => try parser.report(span, nested, .{}),
    }
    return node;
}

noinline fn parseDecoratedStatement(parser: *Parser) Error!?ast.NodeIndex {
    std.debug.assert(parser.at(.at));
    const start = parser.current_token.span.start;
    const decorators = try class.parseDecorators(parser, .empty) orelse return null;
    if (parser.at(.@"export")) return modules.parseExportDecorated(parser, decorators);
    return class.parseClass(parser, .{ .decorators = decorators }, start);
}

fn parseExpressionOrLabeledStatementOrDirective(parser: *Parser) Error!?ast.NodeIndex {
    const expression = try expressions.parseFull(parser) orelse return null;
    const data = parser.tree.data(expression);

    if (parser.context.directive_prologue and data == .string_literal) {
        const span = parser.tree.span(expression);
        return parser.finishStatement(span.start, .{
            .directive = .{
                .expression = expression,
                // "use strict" recognition matches exact code units, not the decoded value
                .value = parser.tree.sourceSlice(span.start + 1, span.end - 1),
            },
        });
    }
    if (data == .identifier_reference and parser.at(.colon)) {
        return parseLabeledStatement(parser, expression);
    }
    return finishExpressionStatement(parser, expression);
}

fn parseExpressionStatement(parser: *Parser) Error!?ast.NodeIndex {
    const expression = try expressions.parseFull(parser) orelse return null;
    return finishExpressionStatement(parser, expression);
}

inline fn finishExpressionStatement(
    parser: *Parser,
    expression: ast.NodeIndex,
) Error!?ast.NodeIndex {
    return parser.finishStatement(parser.tree.span(expression).start, .{
        .expression_statement = .{ .expression = expression },
    });
}

noinline fn parseAwaitUsingOrExpression(parser: *Parser) Error!?ast.NodeIndex {
    if (!variables.isAwaitUsingDeclarationAhead(parser)) {
        return parseExpressionOrLabeledStatementOrDirective(parser);
    }
    const start = try parser.take(.await) orelse return null;
    return variables.parseVariableDeclaration(parser, .{ .await_using = true }, start);
}

noinline fn parseAsyncFunctionOrExpression(parser: *Parser) Error!?ast.NodeIndex {
    const next = parser.peekAhead();
    if (next.tag != .function or next.hasLineTerminatorBefore()) {
        return parseExpressionOrLabeledStatementOrDirective(parser);
    }
    const start = try parser.take(.async) orelse return null;
    return functions.parseFunction(parser, .{ .is_async = true }, start);
}

// https://tc39.es/ecma262/#sec-labelled-statements
fn parseLabeledStatement(parser: *Parser, identifier: ast.NodeIndex) Error!?ast.NodeIndex {
    const span = parser.tree.span(identifier);
    const name = parser.tree.data(identifier).identifier_reference.name;
    const label = try parser.tree.addNode(.{ .label_identifier = .{ .name = name } }, span);

    _ = try parser.take(.colon) orelse return null;
    const body = try parseSingleStatement(parser) orelse return null;
    return try parser.finish(span.start, .{
        .labeled_statement = .{ .label = label, .body = body },
    });
}

// https://tc39.es/ecma262/#prod-BlockStatement
fn parseBlockStatement(parser: *Parser) Error!?ast.NodeIndex {
    const start = parser.current_token.span.start;
    if (!try parser.expect(.left_brace, "Expected '{' to start the block", null)) return null;

    const body = try @call(.always_inline, Parser.parseBody, .{ parser, .right_brace, .other });
    return finishBlock(parser, start, body);
}

inline fn finishBlock(parser: *Parser, start: u32, body: ast.IndexRange) Error!?ast.NodeIndex {
    if (!try parser.expect(
        .right_brace,
        "Expected '}' to close the block",
        "Check that every '{' in the block has a matching '}'",
    )) return null;
    return try parser.finish(start, .{ .block_statement = .{ .body = body } });
}

// Keep open blocks and braced if consequents on the heap beyond the default
// depth. A block still costs one statement level and an enclosing if another.
noinline fn parseDeepBlock(parser: *Parser) Error!?ast.NodeIndex {
    const Block = struct { start: u32, body: Parser.List, head: ?IfHead };
    const depth = parser.depth;
    defer parser.depth = depth;
    var parents: std.ArrayList(Block) = .empty;
    defer parents.deinit(parser.allocator());
    const body = parser.list();
    defer body.deinit();
    var block: Block = .{
        .start = try parser.take(.left_brace) orelse return null,
        .body = body,
        .head = null,
    };

    while (true) {
        const statement = stmt: {
            if (parser.at(.right_brace) or parser.at(.eof)) {
                const node = try finishBlock(parser, block.start, try block.body.finish());
                const parent = parents.pop() orelse return node;
                block.body.deinit();
                const head = block.head;
                block = parent;
                parser.ascend();
                if (head) |if_head| {
                    defer parser.ascend();
                    const consequent = node orelse break :stmt null;
                    break :stmt try finishIf(parser, if_head, consequent);
                }
                break :stmt node;
            }

            var head: ?IfHead = null;
            if (parser.at(.@"if")) {
                try parser.descend();
                head = try parseIfHead(parser);
                if (head == null or !parser.at(.left_brace)) {
                    defer parser.ascend();
                    const if_head = head orelse break :stmt null;
                    const consequent = try parseSingleStatement(parser) orelse break :stmt null;
                    break :stmt try finishIf(parser, if_head, consequent);
                }
            }
            if (!parser.at(.left_brace)) break :stmt try parseStatement(parser, .other);

            try parser.descend();
            const start = try parser.take(.left_brace) orelse {
                parser.ascend();
                if (head != null) parser.ascend();
                break :stmt null;
            };
            try parents.append(parser.allocator(), block);
            block = .{ .start = start, .body = parser.list(), .head = head };
            continue;
        };
        if (statement) |node| {
            try block.body.append(node);
        } else {
            try parser.recover(.right_brace);
        }
    }
}

// https://tc39.es/ecma262/#sec-switch-statement
noinline fn parseSwitchStatement(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.@"switch") orelse return null;
    const discriminant = try parseParenthesizedHead(
        parser,
        "Expected '(' after 'switch'",
        "Expected ')' after the 'switch' expression",
    ) orelse return null;
    if (!try parser.expect(.left_brace, "Expected '{' to start the 'switch' body", null)) {
        return null;
    }

    const cases = parser.list();
    defer cases.deinit();
    while (parser.at(.case) or parser.at(.default)) {
        if (try parseSwitchCase(parser)) |case| {
            try cases.append(case);
        } else {
            // a failed case parks the cursor on a lexical error, resync so the loop cannot spin
            try parser.recover(.right_brace);
        }
    }
    const case_nodes = try cases.finish();

    if (!try parser.expect(.right_brace, "Expected '}' to close the 'switch' body", null)) {
        return null;
    }
    return try parser.finish(start, .{
        .switch_statement = .{ .discriminant = discriminant, .cases = case_nodes },
    });
}

fn parseSwitchCase(parser: *Parser) Error!?ast.NodeIndex {
    const start = parser.current_token.span.start;
    const is_default = parser.at(.default);
    try parser.advance() orelse return null;
    const test_expr: ast.NodeIndex = if (is_default)
        .null
    else
        try expressions.parseFull(parser) orelse return null;

    const colon_message = if (is_default)
        "Expected ':' after 'default'"
    else
        "Expected ':' after the 'case' expression";
    if (!try parser.expect(.colon, colon_message, null)) return null;

    const consequent = parser.list();
    defer consequent.deinit();
    while (!parser.at(.case) and !parser.at(.default) and !parser.at(.right_brace) and
        !parser.at(.eof))
    {
        const statement = try parseStatement(parser, .other) orelse break;
        const data = parser.tree.data(statement);
        if (data == .variable_declaration) {
            const kind = data.variable_declaration.kind;
            if (kind == .using or kind == .await_using) try parser.report(
                parser.tree.span(statement),
                try parser.fmt(
                    "'{s}' declarations are not allowed in 'case' or 'default' clauses" ++
                        " unless contained within a block",
                    .{kind.toString()},
                ),
                .{ .help = "Wrap the clause body in a block" },
            );
        }
        try consequent.append(statement);
    }

    return try parser.finish(start, .{
        .switch_case = .{ .@"test" = test_expr, .consequent = try consequent.finish() },
    });
}

// https://tc39.es/ecma262/#sec-if-statement
fn parseIfStatement(parser: *Parser) Error!?ast.NodeIndex {
    const head = try parseIfHead(parser) orelse return null;
    const consequent = try parseSingleStatement(parser) orelse return null;
    return finishIf(parser, head, consequent);
}

const IfHead = struct { start: u32, condition: ast.NodeIndex };

fn parseIfHead(parser: *Parser) Error!?IfHead {
    const start = try parser.take(.@"if") orelse return null;
    const condition = try parseParenthesizedHead(
        parser,
        "Expected '(' after 'if'",
        "Expected ')' after the 'if' condition",
    ) orelse return null;
    return .{ .start = start, .condition = condition };
}

fn finishIf(parser: *Parser, head: IfHead, consequent: ast.NodeIndex) Error!?ast.NodeIndex {
    const alternate: ast.NodeIndex = if (try parser.eat(.@"else") orelse return null)
        try parseSingleStatement(parser) orelse return null
    else
        .null;

    return try parser.finish(head.start, .{
        .if_statement = .{ .@"test" = head.condition, .consequent = consequent, .alternate = alternate },
    });
}

// https://tc39.es/ecma262/#sec-while-statement
fn parseWhileStatement(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.@"while") orelse return null;
    const test_expr = try parseParenthesizedHead(
        parser,
        "Expected '(' after 'while'",
        "Expected ')' after the 'while' condition",
    ) orelse return null;
    const body = try parseSingleStatement(parser) orelse return null;
    return try parser.finish(start, .{
        .while_statement = .{ .@"test" = test_expr, .body = body },
    });
}

// https://tc39.es/ecma262/#sec-do-while-statement
noinline fn parseDoWhileStatement(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.do) orelse return null;
    const body = try parseSingleStatement(parser) orelse return null;
    if (!try parser.expect(.@"while", "Expected 'while' after the 'do' body", null)) return null;
    const test_expr = try parseParenthesizedHead(
        parser,
        "Expected '(' after 'while'",
        "Expected ')' after the 'while' condition",
    ) orelse return null;

    // ASI always inserts a semicolon after the `)` of do-while
    _ = try parser.eat(.semicolon) orelse return null;
    return try parser.finish(start, .{
        .do_while_statement = .{ .body = body, .@"test" = test_expr },
    });
}

// https://tc39.es/ecma262/#sec-with-statement
noinline fn parseWithStatement(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.with) orelse return null;
    const object = try parseParenthesizedHead(
        parser,
        "Expected '(' after 'with'",
        "Expected ')' after the 'with' object",
    ) orelse return null;
    const body = try parseSingleStatement(parser) orelse return null;
    return try parser.finish(start, .{
        .with_statement = .{ .object = object, .body = body },
    });
}

// https://tc39.es/ecma262/#sec-break-statement
// https://tc39.es/ecma262/#sec-continue-statement
fn parseBreakOrContinueStatement(
    parser: *Parser,
    comptime keyword: TokenTag,
) Error!?ast.NodeIndex {
    const start = try parser.take(keyword) orelse return null;
    // break [no LineTerminator here] LabelIdentifier
    const label: ast.NodeIndex = if (parser.canInsertSemicolon() or parser.at(.semicolon))
        .null
    else
        try literals.parseLabelIdentifier(parser) orelse return null;

    return parser.finishStatement(start, switch (keyword) {
        .@"break" => .{ .break_statement = .{ .label = label } },
        .@"continue" => .{ .continue_statement = .{ .label = label } },
        else => comptime unreachable,
    });
}

// https://tc39.es/ecma262/#sec-return-statement
fn parseReturnStatement(parser: *Parser) Error!?ast.NodeIndex {
    const keyword = parser.current_token.span;
    if (!parser.context.@"return") try parser.report(
        keyword,
        "A 'return' statement can only be used within a function body",
        .{ .help = "Remove the 'return', or move it into a function" },
    );
    try parser.advance() orelse return null;

    // return [no LineTerminator here] Expression?
    const argument: ast.NodeIndex = if (parser.canInsertSemicolon() or parser.at(.semicolon))
        .null
    else
        try expressions.parseFull(parser) orelse return null;
    return parser.finishStatement(keyword.start, .{
        .return_statement = .{ .argument = argument },
    });
}

// https://tc39.es/ecma262/#sec-throw-statement
fn parseThrowStatement(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.throw) orelse return null;
    // throw [no LineTerminator here] Expression
    if (parser.current_token.hasLineTerminatorBefore()) return parser.fail(
        parser.current_token.span,
        "Line break not permitted after 'throw'",
        .{ .help = "Put the thrown expression on the same line as 'throw'" },
    );

    const argument = try expressions.parseFull(parser) orelse return null;
    return parser.finishStatement(start, .{ .throw_statement = .{ .argument = argument } });
}

// https://tc39.es/ecma262/#sec-try-statement
noinline fn parseTryStatement(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.@"try") orelse return null;
    const block = try parseBlockStatement(parser) orelse return null;
    const handler: ast.NodeIndex = if (parser.at(.@"catch"))
        try parseCatchClause(parser) orelse return null
    else
        .null;
    const finalizer: ast.NodeIndex = if (try parser.eat(.finally) orelse return null)
        try parseBlockStatement(parser) orelse return null
    else
        .null;

    if (handler == .null and finalizer == .null) {
        return parser.failExpected("Expected 'catch' or 'finally' after the 'try' block", .{});
    }
    return try parser.finish(start, .{
        .try_statement = .{ .block = block, .handler = handler, .finalizer = finalizer },
    });
}

// https://tc39.es/ecma262/#prod-Catch
fn parseCatchClause(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.@"catch") orelse return null;

    var param: ast.NodeIndex = .null;
    if (try parser.eat(.left_paren) orelse return null) {
        param = try patterns.parseBindingPattern(parser) orelse return null;
        param = try ts_types.parsePatternTypeAnnotation(parser, param) orelse return null;
        if (!try parser.expect(.right_paren, "Expected ')' after the 'catch' parameter", null)) {
            return null;
        }
    }

    const body = try parseBlockStatement(parser) orelse return null;
    return try parser.finish(start, .{ .catch_clause = .{ .param = param, .body = body } });
}

// https://tc39.es/ecma262/#sec-debugger-statement
fn parseDebuggerStatement(parser: *Parser) Error!?ast.NodeIndex {
    const start = try parser.take(.debugger) orelse return null;
    return parser.finishStatement(start, .{ .debugger_statement = .{} });
}
