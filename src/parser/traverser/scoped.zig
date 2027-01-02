const std = @import("std");
const ast = @import("../ast.zig");
const wk = @import("walk.zig");
const sc = @import("../semantic/scope.zig");

const Allocator = std.mem.Allocator;

const ScopeTree = sc.ScopeTree;
const ScopeTracker = sc.ScopeTracker;

/// Traverser context that tracks the node path and lexical scopes.
pub const Ctx = struct {
    tree: *const ast.Tree,
    path: wk.NodePath = .{},
    scope: ScopeTracker,

    pub fn init(tree: *ast.Tree) Allocator.Error!Ctx {
        return .{ .tree = tree, .scope = try ScopeTracker.init(tree) };
    }

    pub inline fn enter(
        self: *Ctx,
        comptime tag: ast.NodeTag,
        index: ast.NodeIndex,
        fields: ast.Fields(tag),
    ) Allocator.Error!void {
        try self.scope.enter(tag, index, self.path.parent() orelse .null, fields);
    }

    pub inline fn exit(self: *Ctx, comptime tag: ast.NodeTag, index: ast.NodeIndex) void {
        self.scope.exit(tag, index);
    }
};

/// Walks the tree tracking the node path and scopes, and returns the `ScopeTree`.
pub fn traverse(comptime V: type, tree: *ast.Tree, visitor: *V) Allocator.Error!ScopeTree {
    var ctx = try Ctx.init(tree);
    try wk.walk(Ctx, V, visitor, &ctx, .{ .whole_tree = false });
    return ctx.scope.toScopeTree();
}
