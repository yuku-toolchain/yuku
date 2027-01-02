const std = @import("std");
const ast = @import("ast.zig");
const lineBreakLen = @import("lexical.zig").lineBreakLen;

const Error = error{OutOfMemory};
const none = std.math.maxInt(u32);

pub const Index = struct {
    chains: std.AutoHashMapUnmanaged(ast.NodeIndex, Chain) = .empty,
    links: std.ArrayList(u32) = .empty,
    added: std.ArrayList(ast.Comment) = .empty,

    const Chain = struct { first: u32, last: u32 };

    pub fn first(self: *const Index, node: ast.NodeIndex) u32 {
        return if (self.chains.get(node)) |chain| chain.first else none;
    }

    pub fn add(tree: *ast.Tree, node: ast.NodeIndex, comment: ast.Comment) Error!void {
        const self = &tree.comment_index;
        const id: u32 = @intCast(tree.comments.len + self.added.items.len);
        try self.added.append(tree.allocator(), comment);
        self.added.items[self.added.items.len - 1].span = .{ .start = 0, .end = 0 };
        try link(tree, node, id);
    }

    pub fn link(tree: *ast.Tree, node: ast.NodeIndex, id: u32) Error!void {
        std.debug.assert(node != .null);
        std.debug.assert(id != none);
        const self = &tree.comment_index;
        const gpa = tree.allocator();
        at(tree, id).node = node;
        if (self.links.items.len <= id) {
            try self.links.appendNTimes(gpa, none, id + 1 - self.links.items.len);
        }
        const entry = try self.chains.getOrPut(gpa, node);
        if (entry.found_existing) {
            std.debug.assert(entry.value_ptr.last < id);
            self.links.items[entry.value_ptr.last] = id;
            entry.value_ptr.last = id;
        } else {
            entry.value_ptr.* = .{ .first = id, .last = id };
            tree.node(node).head.commented = true;
        }
    }

    pub fn move(tree: *ast.Tree, from: ast.NodeIndex, to: ast.NodeIndex) Error!void {
        const self = &tree.comment_index;
        std.debug.assert(from != .null);
        std.debug.assert(from != to);
        const moved = (self.chains.fetchRemove(from) orelse return).value;
        tree.node(from).head.commented = false;
        var id = moved.first;
        while (id != none) : (id = self.links.items[id]) at(tree, id).node = to;
        if (to == .null) return;
        const entry = try self.chains.getOrPut(tree.allocator(), to);
        if (entry.found_existing) {
            entry.value_ptr.* = self.merge(entry.value_ptr.*, moved);
        } else {
            entry.value_ptr.* = moved;
            tree.node(to).head.commented = true;
        }
    }

    fn at(tree: *const ast.Tree, id: u32) *ast.Comment {
        if (id < tree.comments.len) return &tree.comments[id];
        return &tree.comment_index.added.items[id - tree.comments.len];
    }

    fn merge(self: *Index, a: Chain, b: Chain) Chain {
        const links = self.links.items;
        var left = a.first;
        var right = b.first;
        var tail: u32 = none;
        for (0..links.len + 1) |_| {
            if (left == none and right == none) break;
            const take_left = right == none or (left != none and left < right);
            const id = if (take_left) left else right;
            if (take_left) left = links[id] else right = links[id];
            if (tail != none) links[tail] = id;
            tail = id;
        } else unreachable;
        links[tail] = none;
        return .{ .first = @min(a.first, b.first), .last = @max(a.last, b.last) };
    }
};

/// Yields the comments of a node in order, from `Tree.commentsOf`.
pub const Iterator = struct {
    tree: *const ast.Tree,
    id: u32,

    pub inline fn next(self: *Iterator) ?ast.Comment {
        const id = self.id;
        if (id == none) return null;
        self.id = self.tree.comment_index.links.items[id];
        return Index.at(self.tree, id).*;
    }
};

pub fn attach(tree: *ast.Tree) Error!void {
    std.debug.assert(tree.root != .null);
    if (tree.comments.len == 0) return;
    const gpa = tree.allocator();
    var walk: Walk = .{
        .tree = tree,
        .gpa = gpa,
    };
    defer walk.children.deinit(gpa);
    defer walk.frames.deinit(gpa);
    try walk.children.ensureTotalCapacity(gpa, 256);
    try walk.frames.ensureTotalCapacity(gpa, 64);

    try walk.run(tree.root);
    while (walk.cursor < tree.comments.len) try walk.place(tree.root, .inside, false);
    std.debug.assert(walk.frames.items.len == 0);
}

const Child = struct { node: ast.NodeIndex, start: u32, end: u32 };

const Frame = struct { host: ast.NodeIndex, end: u32, children_start: u32, next_child: u32 };

const Walk = struct {
    tree: *ast.Tree,
    cursor: u32 = 0,
    gpa: std.mem.Allocator,
    children: std.ArrayList(Child) = .empty,
    frames: std.ArrayList(Frame) = .empty,

    fn run(self: *Walk, root: ast.NodeIndex) Error!void {
        try self.enter(root, self.tree.span(root).end, .null);
        while (self.frames.items.len > 0) {
            const frame = &self.frames.items[self.frames.items.len - 1];
            const prev: Child = if (frame.next_child > frame.children_start)
                self.children.items[frame.next_child - 1]
            else
                .{ .node = .null, .start = 0, .end = 0 };
            if (frame.next_child < self.children.items.len) {
                const child = self.children.items[frame.next_child];
                frame.next_child += 1;
                try self.between(frame.host, prev.node, prev.end, child.node, child.start);
                // invalidates `frame`
                try self.enter(child.node, child.end, frame.host);
            } else {
                try self.between(frame.host, prev.node, prev.end, .null, frame.end);
                self.children.shrinkRetainingCapacity(frame.children_start);
                _ = self.frames.pop();
            }
        }
    }

    fn enter(self: *Walk, node: ast.NodeIndex, end: u32, parent_host: ast.NodeIndex) Error!void {
        if (self.cursor >= self.tree.comments.len) return;
        if (self.tree.comments[self.cursor].span.start >= end) return;
        const host = if (self.hosts(node)) node else parent_host;
        std.debug.assert(self.hosts(host));

        const children_start: u32 = @intCast(self.children.items.len);
        try self.collectChildren(node);
        std.sort.insertion(Child, self.children.items[children_start..], {}, startsBefore);
        try self.frames.append(self.gpa, .{
            .host = host,
            .end = end,
            .children_start = children_start,
            .next_child = children_start,
        });
    }

    inline fn hosts(self: *const Walk, node: ast.NodeIndex) bool {
        return self.tree.tag(node) != .formal_parameters;
    }

    fn collectChildren(self: *Walk, node: ast.NodeIndex) Error!void {
        switch (self.tree.tag(node)) {
            inline else => |tag| {
                const fields = self.tree.get(tag, node);
                const info = @typeInfo(@TypeOf(fields)).@"struct";
                inline for (info.field_names, info.field_types) |name, Field| {
                    // quasis are literal text, never comment hosts
                    if (comptime std.mem.eql(u8, name, "quasis")) continue;
                    if (Field == ast.NodeIndex) {
                        const child = @field(fields, name);
                        if (child != .null) try self.pushChild(child);
                    } else if (Field == ast.NodeList) {
                        for (self.tree.extra(@field(fields, name))) |child| {
                            if (child != .null) try self.pushChild(child);
                        }
                    }
                }
            },
        }
    }

    inline fn pushChild(self: *Walk, child: ast.NodeIndex) Error!void {
        const node = if (self.tree.tag(child) == .formal_parameter)
            self.tree.get(.formal_parameter, child).pattern
        else
            child;
        const span = self.tree.span(node);
        std.debug.assert(std.meta.eql(span, self.tree.span(child)));
        try self.children.append(self.gpa, .{ .node = node, .start = span.start, .end = span.end });
    }

    fn between(
        self: *Walk,
        host: ast.NodeIndex,
        prev: ast.NodeIndex,
        prev_end: u32,
        next: ast.NodeIndex,
        next_start: u32,
    ) Error!void {
        const has_prev = prev != .null and self.hosts(prev);
        const has_next = next != .null and self.hosts(next);
        while (self.cursor < self.tree.comments.len) {
            const span = self.tree.comments[self.cursor].span;
            if (span.start >= next_start) return;
            const leads = has_next and self.sameLine(span.end, next_start);
            const trails = has_prev and !leads and self.sameLine(prev_end, span.start);
            if (has_next and !trails) {
                try self.place(next, .before, leads);
            } else if (has_prev) {
                try self.place(prev, .after, trails);
            } else {
                try self.place(host, .inside, false);
            }
        }
    }

    fn place(
        self: *Walk,
        node: ast.NodeIndex,
        position: ast.Comment.Position,
        same_line: bool,
    ) Error!void {
        const comment = &self.tree.comments[self.cursor];
        comment.position = position;
        comment.same_line = same_line;
        try Index.link(self.tree, node, self.cursor);
        self.cursor += 1;
    }

    fn sameLine(self: *const Walk, a: u32, b: u32) bool {
        const end = @max(a, b);
        var at: usize = @min(a, b);
        while (std.mem.findAnyPos(u8, self.tree.source[0..end], at, "\n\r\xe2")) |found| {
            if (lineBreakLen(self.tree.source, found) > 0) return false;
            at = found + 1;
        }
        return true;
    }

    fn startsBefore(_: void, a: Child, b: Child) bool {
        return a.start < b.start;
    }
};
