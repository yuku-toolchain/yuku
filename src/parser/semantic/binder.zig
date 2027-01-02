const std = @import("std");
const ast = @import("../ast.zig");
const static_semantics = @import("spec").static_semantics;
const sc = @import("scope.zig");
const lexical = @import("../lexical.zig");
const dialect = @import("../dialect.zig");

const Allocator = std.mem.Allocator;
const String = ast.String;
const TextId = ast.TextId;
const NodeIndex = ast.NodeIndex;
const ScopeId = sc.ScopeId;

/// Identifier for a `Symbol`. `.none` means absent.
pub const SymbolId = enum(u32) { none = std.math.maxInt(u32), _ };

/// Identifier for a `Reference`. `.none` means absent.
pub const ReferenceId = enum(u32) { none = std.math.maxInt(u32), _ };

const NodeLink = packed struct(u32) {
    id: u31,
    reference: bool,

    const none: NodeLink = .{ .id = std.math.maxInt(u31), .reference = true };
};

const Name = struct {
    symbol: SymbolId = .none,
    visible: SymbolId = .none,
    last_use: ReferenceId = .none,
    hoisted_from: ScopeId = .root,
};

pub const Range = extern struct {
    start: u32 = 0,
    len: u32 = 0,

    fn layout(ranges: []Range) u32 {
        var total: u32 = 0;
        for (ranges) |*range| {
            const len = range.len;
            range.* = .{ .start = total };
            total += len;
        }
        return total;
    }

    inline fn push(self: *Range) u32 {
        defer self.len += 1;
        return self.start + self.len;
    }
};

/// A declared binding, shared by every declaration that legally merges under its name.
pub const Symbol = extern struct {
    name: TextId,
    flags: Flags,
    /// The scope the symbol lands in, the hoist target for a hoisting `var`.
    scope: sc.ScopeId,
    sibling: SymbolId = .none,
    namesake: SymbolId = .none,
    first_use: ReferenceId = .none,

    pub const Flags = packed struct(u32) {
        function_scoped_var: bool = false,
        block_scoped_var: bool = false,
        function: bool = false,
        class: bool = false,
        regular_enum: bool = false,
        const_enum: bool = false,
        value_module: bool = false,
        interface: bool = false,
        type_alias: bool = false,
        type_parameter: bool = false,
        namespace_module: bool = false,
        import: bool = false,
        type_import: bool = false,
        const_var: bool = false,
        ambient: bool = false,
        parameter: bool = false,
        catch_var: bool = false,
        exported: bool = false,
        is_default: bool = false,
        enum_member: bool = false,
        _: u12 = 0,

        /// Whether `a` and `b` share a flag.
        pub inline fn intersects(a: Flags, b: Flags) bool {
            return @backingInt(a) & @backingInt(b) != 0;
        }

        /// The union of two flag sets.
        pub inline fn merge(a: Flags, b: Flags) Flags {
            return @fromBackingInt(@backingInt(a) | @backingInt(b));
        }

        fn without(a: Flags, b: Flags) Flags {
            return @fromBackingInt(@backingInt(a) & ~@backingInt(b));
        }

        /// Whether this is a `var` that hoists, not a parameter or catch variable.
        pub inline fn isHoistingVar(self: Flags) bool {
            return self.function_scoped_var and !self.parameter and !self.catch_var;
        }

        /// Whether the binding is visible in `space`, as an import always is.
        pub inline fn visibleIn(self: Flags, space: Reference.Space) bool {
            return self.intersects(any_import.merge(switch (space) {
                .value, .typeof => value_space,
                .type => type_space,
                .namespace => namespace_space,
                .any => return true,
            }));
        }

        /// Whether a hoisting `var` cannot pass through the binding.
        pub inline fn isBlockScopedLike(self: Flags) bool {
            return self.block_scoped_var or self.class or self.function;
        }

        /// The declaration kind as diagnostics name it.
        pub fn toString(self: Flags) []const u8 {
            if (self.function) return "function";
            if (self.class) return "class";
            if (self.regular_enum or self.const_enum) return "enum";
            if (self.value_module or self.namespace_module) return "namespace";
            if (self.interface) return "interface";
            if (self.type_alias) return "type alias";
            if (self.type_import) return "type import";
            if (self.import) return "import";
            if (self.parameter) return "parameter";
            if (self.catch_var) return "catch parameter";
            if (self.type_parameter) return "type parameter";
            if (self.enum_member) return "enum member";
            return "variable";
        }
    };

    // mirrored into the JS decoder's BindingFlags

    /// Any variable, parameter, or catch binding.
    pub const variable: Flags = .{ .function_scoped_var = true, .block_scoped_var = true };

    /// Any value or type-only import binding.
    pub const any_import: Flags = .{ .import = true, .type_import = true };

    /// Declarations that exist at runtime.
    pub const value_space: Flags = .{
        .function_scoped_var = true,
        .block_scoped_var = true,
        .function = true,
        .class = true,
        .regular_enum = true,
        .const_enum = true,
        .value_module = true,
        .enum_member = true,
    };

    /// Declarations that are TypeScript types.
    pub const type_space: Flags = .{
        .class = true,
        .regular_enum = true,
        .const_enum = true,
        .interface = true,
        .type_alias = true,
        .type_parameter = true,
        .enum_member = true,
    };

    /// Declarations a dotted type name can start from.
    pub const namespace_space: Flags = .{
        .value_module = true,
        .namespace_module = true,
        .regular_enum = true,
        .const_enum = true,
    };

    /// The flags of the symbols each kind of declaration cannot merge into.
    pub const Excludes = struct {
        pub const block_scoped_var: Flags = value_space;
        pub const function_scoped_var: Flags =
            value_space.without(.{ .function_scoped_var = true, .function = true });
        /// A TypeScript function.
        pub const function: Flags =
            value_space.without(.{ .function = true, .value_module = true });
        pub const class: Flags =
            value_space.merge(type_space).without(.{ .value_module = true, .interface = true });
        pub const interface: Flags = type_space.without(.{ .interface = true, .class = true });
        pub const type_alias: Flags = type_space;
        pub const regular_enum: Flags =
            value_space.merge(type_space).without(.{ .regular_enum = true, .value_module = true });
        pub const const_enum: Flags =
            value_space.merge(type_space).without(.{ .const_enum = true });
        pub const value_module: Flags = value_space.without(.{
            .function = true,
            .class = true,
            .regular_enum = true,
            .value_module = true,
        });
        pub const namespace_module: Flags = .{};
        pub const import_binding: Flags = any_import;
        pub const parameter: Flags = value_space.without(.{ .function_scoped_var = true });
        pub const catch_var: Flags = value_space;
        // multiple `infer T` in one conditional unify, `<T, T>` is caught structurally
        pub const type_parameter: Flags = type_space.without(.{ .type_parameter = true });
        pub const enum_member: Flags = value_space.merge(type_space);
    };
};

/// A use of a name by an identifier reference, a JSX tag, or a type predicate parameter.
pub const Reference = extern struct {
    name: TextId,
    /// The scope the reference appears in.
    scope: sc.ScopeId,
    /// The referencing node.
    node: ast.NodeIndex,
    /// The resolved symbol, or `.none`.
    symbol: SymbolId = .none,
    flags: Flags = .{},
    next_use: ReferenceId = .none,

    pub const Flags = packed struct(u32) {
        /// Whether the reference assigns its binding.
        write: bool = false,
        /// The declaration space this position resolves in.
        space: Space = .value,
        /// Whether the use is erased with the types.
        type_position: bool = false,
        _: u27 = 0,
    };

    /// The declaration space a reference resolves in, as in TypeScript.
    pub const Space = enum(u3) {
        /// A runtime use.
        value,
        /// A type use.
        type,
        /// The qualifier of a dotted name, `ns` in `ns.T`.
        namespace,
        /// A value use inside a type, as in `typeof v`.
        typeof,
        /// A position that accepts every space, as in `export { x }`.
        any,
    };
};

/// The semantic model of a tree, valid for the lifetime of its arena.
pub const Semantic = struct {
    /// Every scope, indexed by `ScopeId`.
    scopes: sc.ScopeTree,
    /// Every symbol in declaration order, indexed by `SymbolId`.
    symbols: []Symbol,
    /// Every reference in source order, indexed by `ReferenceId`.
    references: []Reference,

    texts: ast.Interner,
    names: []const Name,
    decl_nodes: []const NodeIndex,
    decl_ranges: []const Range,
    /// Per scope, the next body of the same namespace or enum in a cycle, or `.none`.
    next_bodies: []const ScopeId,
    /// Per namespace or enum symbol, a body on its `next_bodies` cycle.
    owner_bodies: std.AutoHashMapUnmanaged(SymbolId, ScopeId),
    node_scopes: []const ScopeId,
    node_parents: []const NodeIndex,
    node_links: []const NodeLink,

    /// Yields the symbols declared directly in a scope.
    pub const BindingIterator = struct {
        symbols: []const Symbol,
        current: SymbolId,

        /// The next symbol id, or `null` when done.
        pub fn next(self: *BindingIterator) ?SymbolId {
            const id = self.current;
            if (id == .none) return null;
            self.current = self.symbols[@backingInt(id)].sibling;
            return id;
        }
    };

    pub const UseIterator = struct {
        references: []const Reference,
        current: ReferenceId,

        pub fn next(self: *UseIterator) ?ReferenceId {
            const id = self.current;
            if (id == .none) return null;
            self.current = self.references[@backingInt(id)].next_use;
            return id;
        }
    };

    /// Yields node indices from a starting node up to the root.
    pub const AncestorIterator = struct {
        node_parents: []const NodeIndex,
        current: NodeIndex,

        /// The next node up the chain, or `null` past the root.
        pub fn next(self: *AncestorIterator) ?NodeIndex {
            const node = self.current;
            if (node == .null) return null;
            self.current = self.node_parents[@backingInt(node)];
            return node;
        }
    };

    /// The symbol with the given id.
    pub inline fn symbol(self: Semantic, id: SymbolId) Symbol {
        return self.symbols[@backingInt(id)];
    }

    /// The reference with the given id.
    pub inline fn reference(self: Semantic, id: ReferenceId) Reference {
        return self.references[@backingInt(id)];
    }

    /// The symbol declared at `node` or resolved by its reference, or `null`.
    pub fn symbolOf(self: Semantic, node: NodeIndex) ?SymbolId {
        const link = self.node_links[@backingInt(node)];
        if (link == NodeLink.none) return null;
        if (!link.reference) return @fromBackingInt(link.id);
        const resolved = self.references[link.id].symbol;
        return if (resolved != .none) resolved else null;
    }

    /// The reference at `node`, or `null`.
    pub fn referenceOf(self: Semantic, node: NodeIndex) ?ReferenceId {
        const link = self.node_links[@backingInt(node)];
        return if (link == NodeLink.none or !link.reference) null else @fromBackingInt(link.id);
    }

    /// The innermost scope of `node`, the one it creates if any.
    pub inline fn scopeOf(self: Semantic, node: NodeIndex) ScopeId {
        return self.node_scopes[@backingInt(node)];
    }

    /// The structural parent of `node`, or `null` at the root.
    pub fn parentOf(self: Semantic, node: NodeIndex) ?NodeIndex {
        const parent = self.node_parents[@backingInt(node)];
        return if (parent != .null) parent else null;
    }

    /// Iterates from `node` up to the root.
    pub fn ancestors(self: Semantic, node: NodeIndex) AncestorIterator {
        return .{ .node_parents = self.node_parents, .current = node };
    }

    /// The name node of every declaration of `id` in source order, conflicting ones included.
    pub fn decls(self: Semantic, id: SymbolId) []const NodeIndex {
        const range = self.decl_ranges[@backingInt(id)];
        return self.decl_nodes[range.start..][0..range.len];
    }

    /// Every reference to `id` in source order.
    pub fn uses(self: Semantic, id: SymbolId) UseIterator {
        return .{ .references = self.references, .current = self.symbol(id).first_use };
    }

    pub fn text(self: Semantic, name: TextId) []const u8 {
        return self.texts.text(name);
    }

    /// The binding of `name` that the scope declares.
    pub fn binding(self: Semantic, scope_id: ScopeId, name: []const u8) ?SymbolId {
        return self.bindingsOf().own(scope_id, self.texts.find(name) orelse return null);
    }

    /// Iterates the symbols declared directly in the scope.
    pub fn bindings(self: Semantic, scope_id: ScopeId) BindingIterator {
        return .{ .symbols = self.symbols, .current = self.scopes.get(scope_id).symbols };
    }

    /// The nearest binding of `name` visible in `space` from the scope.
    pub fn lookup(
        self: Semantic,
        scope_id: ScopeId,
        name: []const u8,
        space: Reference.Space,
    ) ?SymbolId {
        return self.resolve(scope_id, self.texts.find(name) orelse return null, space, null);
    }

    /// The member `name` of the namespace or enum `owner` visible in `space`, as `owner.name`
    /// resolves across every merged body.
    pub fn member(
        self: Semantic,
        owner: SymbolId,
        name: []const u8,
        space: Reference.Space,
    ) ?SymbolId {
        const first = self.owner_bodies.get(owner) orelse return null;
        const id = self.texts.find(name) orelse return null;
        const members = self.bindingsOf();
        var body = first;
        while (true) {
            if (members.shared(body, body, id, space)) |found| return found;
            body = self.next_bodies[@backingInt(body)];
            if (body == first) return null;
        }
    }

    fn bindingsOf(self: *const Semantic) Bindings {
        return .{
            .scopes = self.scopes.list,
            .symbols = self.symbols,
            .names = self.names,
            .next_bodies = self.next_bodies,
        };
    }

    fn resolve(
        self: *const Semantic,
        start: ScopeId,
        name: TextId,
        space: Reference.Space,
        position: ?Position,
    ) ?SymbolId {
        const members = self.bindingsOf();
        // an implicit arguments object hides outer bindings but not its own scope's (10.2.11)
        const arguments_barrier = position != null and
            (space == .value or space == .typeof) and lexical.isArguments(self.text(name));

        var it = self.scopes.ancestors(start);
        while (it.next()) |ancestor| {
            if (members.own(ancestor, name)) |id| {
                const sym = self.symbol(id);
                if (sym.flags.visibleIn(space)) {
                    if (position == null or position.?.sees(sym)) return id;
                }
            }
            if (members.sharedMember(ancestor, name, space)) |id| return id;
            if (arguments_barrier) {
                if (isArgumentsBarrier(position.?.tree, self.scopes.get(ancestor))) return null;
            }
        }
        return null;
    }

    fn resolvesPastBody(self: *const Semantic, ref: Reference) bool {
        const found: ScopeId = if (ref.symbol != .none) self.symbol(ref.symbol).scope else .none;
        var it = self.scopes.ancestors(ref.scope);
        while (it.next()) |ancestor| {
            if (ancestor == found) return false;
            const next = self.next_bodies[@backingInt(ancestor)];
            if (next != .none and next != ancestor) return true;
        }
        return false;
    }
};

const Position = struct {
    tree: *const ast.Tree,
    scopes: []const sc.Scope,
    node_parents: []const NodeIndex,
    node: NodeIndex,
    in_type: bool,

    // infer variables exist only in their conditional's true branch, class type
    // parameters are hidden in static members (TS2302) and computed keys (TS2467)
    fn sees(self: Position, sym: Symbol) bool {
        const tree = self.tree;
        const scope_node = self.scopes[@backingInt(sym.scope)].node;
        if (sym.flags.type_parameter) return switch (tree.data(scope_node)) {
            .ts_conditional_type => |cond| self.inBranch(scope_node, cond.true_type),
            .class, .ts_interface_declaration => !self.hidesTypeParameters(scope_node),
            else => true,
        };
        if (!self.in_type) return true;
        if (sym.flags.parameter) {
            const type_parameters = typeParametersOf(tree, scope_node);
            return type_parameters == .null or !self.isInside(type_parameters);
        }
        if (sym.flags.isHoistingVar()) {
            const body = switch (tree.data(scope_node)) {
                inline .function, .arrow_function_expression => |f| f.body,
                else => return true,
            };
            return self.isInside(body);
        }
        return true;
    }

    fn parentOf(self: Position, node: NodeIndex) NodeIndex {
        return self.node_parents[@backingInt(node)];
    }

    fn isInside(self: Position, ancestor: NodeIndex) bool {
        std.debug.assert(ancestor != .null);
        var current = self.parentOf(self.node);
        while (current != .null) : (current = self.parentOf(current)) {
            if (current == ancestor) return true;
        }
        return false;
    }

    fn inBranch(self: Position, root: NodeIndex, branch: NodeIndex) bool {
        var child = self.node;
        while (child != .null) : (child = self.parentOf(child)) {
            if (self.parentOf(child) == root) return child == branch;
        }
        return false;
    }

    fn hidesTypeParameters(self: Position, owner: NodeIndex) bool {
        const tree = self.tree;
        var child = self.node;
        while (true) {
            const parent = self.parentOf(child);
            if (parent == .null) return false;
            defer child = parent;
            switch (tree.data(parent)) {
                .class => |cls| if (parent == owner and child == cls.super_class) return true,
                inline .method_definition,
                .property_definition,
                .ts_property_signature,
                .ts_method_signature,
                => |member_node| {
                    const body = self.parentOf(parent);
                    if (member_node.computed and member_node.key == child and body != .null and
                        self.parentOf(body) == owner) return true;
                },
                .class_body => {
                    if (self.parentOf(parent) != owner) continue;
                    return switch (tree.data(child)) {
                        inline .method_definition,
                        .property_definition,
                        .ts_index_signature,
                        => |m| m.static,
                        .static_block => true,
                        else => false,
                    };
                },
                else => {},
            }
        }
    }
};

const Bindings = struct {
    scopes: []const sc.Scope,
    symbols: []const Symbol,
    names: []const Name,
    next_bodies: []const ScopeId,

    fn own(self: Bindings, scope: ScopeId, name: TextId) ?SymbolId {
        var id = self.names[@backingInt(name)].symbol;
        while (id != .none) {
            const sym = &self.symbols[@backingInt(id)];
            if (@backingInt(sym.scope) <= @backingInt(scope)) return if (sym.scope == scope) id else null;
            id = sym.namesake;
        }
        return null;
    }

    fn shared(
        self: Bindings,
        from: ScopeId,
        body: ScopeId,
        name: TextId,
        space: Reference.Space,
    ) ?SymbolId {
        const id = self.own(body, name) orelse return null;
        const flags = self.symbols[@backingInt(id)].flags;
        const in_enum = self.scopes[@backingInt(from)].kind != .ts_module;
        const is_shared = if (in_enum) flags.enum_member else flags.exported;
        return if (is_shared and flags.visibleIn(space)) id else null;
    }

    fn sharedMember(
        self: Bindings,
        scope_id: ScopeId,
        name: TextId,
        space: Reference.Space,
    ) ?SymbolId {
        // the tracker sizes `next_bodies` on demand, past its end no scope is a body
        if (@backingInt(scope_id) >= self.next_bodies.len) return null;
        var body = self.next_bodies[@backingInt(scope_id)];
        if (body == .none) return null;
        while (body != scope_id) : (body = self.next_bodies[@backingInt(body)]) {
            if (self.shared(scope_id, body, name, space)) |id| return id;
        }
        return null;
    }
};

/// What a semantic walk records.
pub const Mode = enum {
    /// Scopes and bindings, all the early-error checker reads.
    check,
    /// Also references and the scope and parent of every node, for the `Semantic` model.
    analyze,
};

/// Collects symbols and references during a walk and finalizes them into a `Semantic`.
pub const SymbolTracker = struct {
    tree: *const ast.Tree,
    allocator: Allocator,
    symbols: std.ArrayList(Symbol) = .empty,
    references: std.ArrayList(Reference) = .empty,
    decl_pairs: std.ArrayList(DeclPair) = .empty,
    // parallel to `symbols`
    origins: std.ArrayList(Origin) = .empty,
    texts: ast.Interner,
    names: std.ArrayList(Name) = .empty,
    shared_bindings: std.AutoHashMapUnmanaged(ScopedName, SymbolId) = .empty,
    next_bodies: std.ArrayList(ScopeId) = .empty,
    export_contexts: std.ArrayList(bool) = .empty,
    last_bodies: std.AutoHashMapUnmanaged(SymbolId, ScopeId) = .empty,
    last_module_bodies: std.StringHashMapUnmanaged(ScopeId) = .empty,
    shares_members: bool = false,
    body_owner: SymbolId = .none,
    global_body: ScopeId = .none,
    block_functions: std.ArrayList(BlockFunction) = .empty,
    merged_functions: std.ArrayList(MergedFunction) = .empty,
    deferred: std.ArrayList(ReferenceId) = .empty,
    // empty in a `check` walk
    node_scopes: []ScopeId = &.{},
    node_parents: []NodeIndex = &.{},
    node_links: []NodeLink = &.{},

    name: TextId = .empty,

    /// What the next `binding_identifier` declares.
    pending: PendingBinding = .{},
    /// How the next `binding_identifier` is exported.
    export_state: ExportState = .none,
    ambient: bool = false,
    excluded_imports: Symbol.Flags,

    saved_stack: std.ArrayList(SavedContext) = .empty,
    namespace_lists: std.ArrayList(StatementList) = .empty,
    namespace_path: []const NodeIndex = &.{},

    pub const ExportState = enum { none, named, default };

    /// The declaration context for the next `binding_identifier`.
    pub const PendingBinding = struct {
        flags: Symbol.Flags = .{},
        excludes: Symbol.Flags = .{},
        scope: ScopeId = .root,
        block_function: bool = false,

        fn of(
            comptime kind: std.meta.DeclEnum(Symbol.Excludes),
            ambient: bool,
            scope: ScopeId,
        ) PendingBinding {
            var flags: Symbol.Flags = .{
                .ambient = ambient,
                .function_scoped_var = kind == .parameter or kind == .catch_var,
                .namespace_module = kind == .value_module,
            };
            @field(flags, @tagName(kind)) = true;
            const excludes = @field(Symbol.Excludes, @tagName(kind));
            return .{ .flags = flags, .excludes = excludes, .scope = scope };
        }

        /// Whether the declaration cannot merge into a symbol with `flags`.
        pub fn conflicts(self: PendingBinding, flags: Symbol.Flags) bool {
            var excludes = self.excludes;
            // a class and a function merge only when the class is ambient
            if (self.flags.class and self.flags.ambient) excludes.function = false;
            if (self.flags.function and flags.class and flags.ambient) excludes.class = false;
            return flags.intersects(excludes);
        }
    };

    const DeclPair = struct { symbol: SymbolId, node: NodeIndex };

    const StatementList = struct { items: []const NodeIndex, outer: u32 };
    const no_list = std.math.maxInt(u32);
    const in_path: u32 = 1 << 31;

    const Origin = struct {
        declaration: NodeIndex,
        hoisted_from: ScopeId = .root,
        shadowed: SymbolId = .none,
    };

    const ScopedName = struct { scope: ScopeId, name: TextId };

    const BlockFunction = struct { symbol: SymbolId, block: ScopeId, hoists: bool = false };

    const MergedFunction = struct { symbol: SymbolId, into: SymbolId };

    const SavedContext = struct {
        pending: PendingBinding,
        export_state: ExportState,
        ambient: bool,
    };

    const saves_context = std.EnumSet(ast.NodeTag).initMany(&.{
        .variable_declaration,
        .function,
        .class,
        .formal_parameters,
        .import_declaration,
        .ts_import_equals_declaration,
        .import_specifier,
        .catch_clause,
        .ts_interface_declaration,
        .ts_type_alias_declaration,
        .ts_enum_declaration,
        .ts_module_declaration,
        .ts_global_declaration,
        .ts_namespace_export_declaration,
        .ts_type_parameter,
        .ts_mapped_type,
        .ts_index_signature,
        .dialect,
    });

    pub fn init(tree: *ast.Tree, mode: Mode) Allocator.Error!SymbolTracker {
        const alloc = tree.allocator();
        const nodes: u32 = @intCast(tree.nodes.items.len);
        var self = SymbolTracker{
            .tree = tree,
            .allocator = alloc,
            .ambient = tree.lang == .dts,
            .excluded_imports = if (tree.isTs()) .{} else Symbol.any_import,
            .texts = try .init(alloc, &tree.strings, nodes / 32),
        };

        try self.names.ensureTotalCapacity(alloc, self.texts.texts.capacity);
        self.names.appendAssumeCapacity(.{});
        try self.symbols.ensureTotalCapacity(alloc, @max(16, nodes / 12));
        try self.origins.ensureTotalCapacity(alloc, @max(16, nodes / 12));
        try self.decl_pairs.ensureTotalCapacity(alloc, @max(16, nodes / 12));
        if (mode == .analyze) {
            try self.references.ensureTotalCapacity(alloc, @max(16, nodes / 3));
            self.node_scopes = try alloc.alloc(ScopeId, nodes);
            @memset(self.node_scopes, .root);
            self.node_parents = try alloc.alloc(NodeIndex, nodes);
            @memset(self.node_parents, .null);
            self.node_links = try alloc.alloc(NodeLink, nodes);
            @memset(self.node_links, NodeLink.none);
        }
        try self.saved_stack.ensureTotalCapacity(alloc, 32);

        if (exportsImplicitly(tree)) try self.setExportContext(sc.module_scope, true);
        return self;
    }

    /// Records the binding context a node sets for its `binding_identifier`s.
    pub inline fn setBindingContext(
        self: *SymbolTracker,
        comptime tag: ast.NodeTag,
        fields: ast.Fields(tag),
        path: []const NodeIndex,
        scope: *sc.ScopeTracker,
    ) Allocator.Error!void {
        std.debug.assert(path.len > 0);
        const parent: NodeIndex = if (path.len > 1) path[path.len - 2] else .null;
        if (comptime saves_context.contains(tag)) try self.saved_stack.append(self.allocator, .{
            .pending = self.pending,
            .export_state = self.export_state,
            .ambient = self.ambient,
        });
        switch (tag) {
            .export_named_declaration => {
                // a type-only specifier list must not tag the value side
                if (fields.declaration != .null or fields.export_kind != .type) {
                    self.export_state = .named;
                }
            },
            .export_default_declaration => self.export_state = .default,

            .binding_identifier => self.name = try self.nameOf(fields.name),

            .variable_declaration => {
                const ambient = fields.declare or self.ambient;
                switch (fields.kind) {
                    .@"var" => {
                        const target = scope.get(scope.current).hoist_target;
                        self.pending = .of(.function_scoped_var, ambient, target);
                        // ts and module-level functions never merge with `var`
                        self.pending.excludes.function =
                            self.tree.isTs() or scope.get(target).kind == .module;
                    },
                    .let, .@"const", .using, .await_using => {
                        self.pending = .of(.block_scoped_var, ambient, scope.current);
                        self.pending.flags.const_var = fields.kind != .let;
                    },
                }
                self.pending.excludes = self.pending.excludes.merge(self.excluded_imports);
            },

            .function => {
                const is_decl = fields.type == .function_declaration or
                    fields.type == .ts_declare_function;
                const outer = scope.get(scope.current).parent;
                const target = if (is_decl and scope.get(outer).kind == .function_body)
                    scope.get(outer).hoist_target
                else
                    outer;
                const var_like = switch (scope.get(target).kind) {
                    .function, .function_body, .global, .static_block => true,
                    else => false,
                };
                self.pending = .{
                    .flags = .{
                        .function = true,
                        .ambient = fields.declare or fields.type == .ts_declare_function or
                            fields.type == .ts_empty_body_function_expression or self.ambient,
                    },
                    .excludes = (if (self.tree.isTs())
                        Symbol.Excludes.function
                    else if (var_like)
                        Symbol.Excludes.function_scoped_var
                    else
                        Symbol.Excludes.block_scoped_var).merge(self.excluded_imports),
                    .scope = target,
                    // annex B also binds a sloppy block-level function where a var would (B.3.2)
                    .block_function = fields.type == .function_declaration and !var_like and
                        !fields.async and !fields.generator and !self.tree.isTs() and
                        !scope.get(target).flags.strict and isInStatementList(self.tree, parent),
                };
                // expression names are local
                if (!is_decl) self.export_state = .none;
            },

            .class => {
                const target = scope.get(scope.current).parent;
                self.pending = .of(.class, fields.declare or self.ambient, target);
                self.pending.excludes = self.pending.excludes.merge(self.excluded_imports);
                // expression names are local
                if (fields.type != .class_declaration) self.export_state = .none;
            },

            .formal_parameters => {
                self.pending = .of(.parameter, self.pending.flags.ambient, scope.current);
                self.export_state = .none;
            },
            // its parameters are not `formal_parameters`
            .ts_index_signature => {
                const ambient = self.pending.flags.ambient or self.ambient;
                self.pending = .of(.parameter, ambient, scope.current);
                self.export_state = .none;
            },

            .class_body => self.export_state = .none,
            .ts_module_block, .ts_enum_body => try self.enterBody(tag, fields, parent, scope),

            .import_declaration, .ts_import_equals_declaration => {
                const type_only = fields.import_kind == .type;
                self.pending = .{
                    .flags = .{
                        .import = !type_only,
                        .type_import = type_only,
                        .ambient = self.ambient,
                    },
                    .excludes = if (self.tree.isTs())
                        Symbol.Excludes.import_binding
                    else
                        Symbol.Excludes.import_binding.merge(Symbol.value_space),
                    .scope = scope.current,
                };
            },

            .import_specifier => if (fields.import_kind == .type) {
                self.pending.flags = .{ .type_import = true, .ambient = self.ambient };
                self.pending.excludes = Symbol.Excludes.import_binding;
            },

            .catch_clause => self.pending = .of(.catch_var, self.ambient, scope.current),

            // the id binds outside the scope the tracker pushed for the body
            .ts_interface_declaration, .ts_type_alias_declaration => {
                const kind = if (tag == .ts_interface_declaration) .interface else .type_alias;
                const ambient = fields.declare or self.ambient;
                self.pending = .of(kind, ambient, scope.get(scope.current).parent);
            },

            .ts_enum_declaration => {
                const ambient = fields.declare or self.ambient;
                self.pending = if (fields.is_const)
                    .of(.const_enum, ambient, scope.current)
                else
                    .of(.regular_enum, ambient, scope.current);
                if (fields.declare) self.ambient = true;
            },

            .ts_module_declaration => {
                const ambient = fields.declare or self.ambient;
                self.body_owner = .none;
                self.pending = if (try self.isNamespaceInstantiated(fields.body, path))
                    .of(.value_module, ambient, scope.current)
                else
                    .of(.namespace_module, ambient, scope.current);
                if (fields.declare) self.ambient = true;
            },

            .ts_global_declaration => {
                self.body_owner = .none;
                self.ambient = true;
            },

            // `export as namespace N`
            .ts_namespace_export_declaration => {
                const id = fields.id;
                self.pending = .of(.namespace_module, true, .root);
                const name = try self.nameOf(self.tree.get(.identifier_name, id).name);
                _ = try self.declare(name, id, scope.scopes.items);
            },

            // the key of a mapped type `[K in T]` is a type parameter
            .ts_type_parameter, .ts_mapped_type => {
                // an infer declares in the enclosing conditional so its true branch sees it
                const target = if (parent != .null and self.tree.tag(parent) == .ts_infer_type)
                    inferScope(scope, path)
                else
                    scope.current;
                const ambient = self.pending.flags.ambient or self.ambient;
                self.pending = .of(.type_parameter, ambient, target);
                self.export_state = .none;
            },

            .dialect => {
                const shape = dialect.shape(fields.kind);
                if (shape.lexical_bindings) {
                    self.pending = .of(.block_scoped_var, self.ambient, scope.current);
                    self.pending.excludes = self.pending.excludes.merge(self.excluded_imports);
                } else if (shape.catch_bindings) {
                    self.pending = .of(.catch_var, self.ambient, scope.current);
                }
            },

            else => {},
        }
    }

    noinline fn enterBody(
        self: *SymbolTracker,
        comptime tag: ast.NodeTag,
        fields: ast.Fields(tag),
        parent: NodeIndex,
        scope: *const sc.ScopeTracker,
    ) Allocator.Error!void {
        self.export_state = .none;
        if (parent != .null and self.tree.tag(parent) == .ts_global_declaration) {
            self.global_body = scope.current;
        } else if (self.body_owner != .none) {
            try self.addBody(try self.lastBodyOf(self.body_owner), scope.current);
            self.body_owner = .none;
        } else if (try self.lastModuleBody(parent)) |last| {
            try self.addBody(last, scope.current);
        }
        if (tag == .ts_module_block and self.ambient) {
            const body = self.tree.extra(fields.body);
            try self.setExportContext(scope.current, !hasExportStatement(self.tree, body));
        }
    }

    /// Restores the binding context a node saved on enter.
    pub inline fn exit(self: *SymbolTracker, comptime tag: ast.NodeTag) void {
        if (comptime saves_context.contains(tag)) {
            const saved = self.saved_stack.pop() orelse return;
            self.pending = saved.pending;
            self.ambient = saved.ambient;
            // a parameter list leaves the export state cleared, so its body exports nothing
            if (tag != .formal_parameters) self.export_state = saved.export_state;
        } else switch (tag) {
            .export_named_declaration, .export_default_declaration => self.export_state = .none,
            else => {},
        }
    }

    /// Declares the names a node binds, after its enter hooks.
    pub inline fn declareBindings(
        self: *SymbolTracker,
        comptime tag: ast.NodeTag,
        index: NodeIndex,
        fields: ast.Fields(tag),
        scope: *sc.ScopeTracker,
        type_position: bool,
    ) Allocator.Error!void {
        const scopes = scope.scopes.items;
        switch (tag) {
            .binding_identifier => {
                const flags = self.pending.flags;
                // in a type, only type parameters and parameters declare
                if (type_position and !flags.type_parameter and !flags.parameter) return;

                const sym_id = try self.declare(self.name, index, scopes);
                if (flags.namespace_module or flags.regular_enum or flags.const_enum) {
                    self.body_owner = sym_id;
                }
                if (self.pending.block_function) {
                    try self.block_functions.append(self.allocator, .{
                        .symbol = sym_id,
                        .block = self.pendingTarget(),
                    });
                    const count = self.block_functions.items.len;
                    try self.merged_functions.ensureUnusedCapacity(self.allocator, count);
                }
                if (flags.isHoistingVar()) {
                    self.names.items[@backingInt(self.name)].hoisted_from = scope.current;
                    self.origins.items[@backingInt(sym_id)].hoisted_from = scope.current;
                }
            },
            .ts_module_declaration => {
                if (self.tree.tag(fields.id) == .ts_qualified_name) {
                    try self.declareQualifiedNamespace(fields, scope);
                }
            },
            // member names are not binding identifiers, and tsc resolves them lexically
            .ts_enum_member => {
                const name = switch (self.tree.data(fields.id)) {
                    .identifier_name => |id| id.name,
                    else => static_semantics.stringLiteralLike(self.tree, fields.id) orelse return,
                };
                const saved = self.pending;
                self.pending = .of(.enum_member, self.ambient, scope.current);
                _ = try self.declare(try self.nameOf(name), fields.id, scopes);
                self.pending = saved;
            },
            else => {},
        }
    }

    /// Records the names a node uses, with `identifier_flags` for an `identifier_reference`.
    pub inline fn addReferences(
        self: *SymbolTracker,
        comptime tag: ast.NodeTag,
        index: NodeIndex,
        fields: ast.Fields(tag),
        scope: *const sc.ScopeTracker,
        identifier_flags: Reference.Flags,
    ) Allocator.Error!void {
        switch (tag) {
            .identifier_reference => {
                try self.addReference(fields.name, scope, index, identifier_flags);
            },
            // the `v` of `v is T` is an identifier_name, but renamers need its parameter link
            .ts_type_predicate => {
                const node = fields.parameter_name;
                if (node == .null) return;
                const name = switch (self.tree.data(node)) {
                    .identifier_name => |id| id.name,
                    else => return,
                };
                const param = self.own(scope.current, try self.nameOf(name)) orelse return;
                if (!self.symbol(param).flags.parameter) return;
                const flags: Reference.Flags = .{ .space = .typeof, .type_position = true };
                try self.addReference(name, scope, node, flags);
            },
            // a lowercase or dashed tag is an intrinsic element, as the JSX transforms treat it
            .jsx_opening_element, .jsx_closing_element => {
                const tag_name = fields.name;
                const root = jsxTagRoot(self.tree, tag_name) orelse return;
                const id = self.tree.get(.jsx_identifier, root);
                const text = self.tree.string(id.name);
                const is_value = if (self.tree.tag(tag_name) == .jsx_member_expression)
                    !std.mem.eql(u8, text, "this")
                else
                    text.len > 0 and !std.ascii.isLower(text[0]);
                if (is_value and std.mem.findScalar(u8, text, '-') == null) {
                    try self.addReference(id.name, scope, root, .{});
                }
            },
            else => {},
        }
    }

    inline fn addReference(
        self: *SymbolTracker,
        string: String,
        scope: *const sc.ScopeTracker,
        node: NodeIndex,
        flags: Reference.Flags,
    ) Allocator.Error!void {
        const id: ReferenceId = @fromBackingInt(@intCast(self.references.items.len));
        const name = &self.names.items[@backingInt(try self.nameOf(string))];
        if (self.references.items.len == self.references.capacity) try self.growReferences();
        const ref = self.references.addOneAssumeCapacity();
        ref.* = .{
            .name = @fromBackingInt(@intCast(name - self.names.items.ptr)),
            .scope = scope.current,
            .node = node,
            .flags = flags,
            .next_use = name.last_use,
        };
        self.node_links[@backingInt(node)] = .{ .id = @intCast(@backingInt(id)), .reference = true };
        const in_decorator = scope.decorator_saved.items.len > 0;
        if (in_decorator or (string.end - string.start == "arguments".len and
            lexical.isArguments(self.tree.string(string))))
        {
            return self.deferred.append(self.allocator, id);
        }
        ref.symbol = self.visibleFrom(name.visible, ref, scope.scopes.items);
        name.last_use = id;
    }

    noinline fn growReferences(self: *SymbolTracker) Allocator.Error!void {
        @branchHint(.cold);
        try self.references.ensureUnusedCapacity(self.allocator, 1);
    }

    pub inline fn nameOf(self: *SymbolTracker, string: String) Allocator.Error!TextId {
        const name = try self.texts.intern(string);
        if (@backingInt(name) == self.names.items.len) try self.names.append(self.allocator, .{});
        return name;
    }

    inline fn visibleFrom(
        self: *const SymbolTracker,
        start: SymbolId,
        ref: *const Reference,
        scopes: []const sc.Scope,
    ) SymbolId {
        var id = start;
        while (id != .none) : (id = self.origins.items[@backingInt(id)].shadowed) {
            const sym = &self.symbols.items[@backingInt(id)];
            if (plainlyVisible(sym.flags, ref.flags)) break;
            if (sym.flags.visibleIn(ref.flags.space) and
                self.positionOf(scopes, ref).sees(sym.*)) break;
        }
        return id;
    }

    inline fn capture(self: *SymbolTracker, id: SymbolId, scopes: []const sc.Scope) void {
        const sym = &self.symbols.items[@backingInt(id)];
        const use = self.names.items[@backingInt(sym.name)].last_use;
        if (use == .none) return;
        const last = @backingInt(self.references.items[@backingInt(use)].scope);
        if (last >= @backingInt(sym.scope)) self.captureFrom(use, id, scopes);
    }

    noinline fn captureFrom(
        self: *SymbolTracker,
        last: ReferenceId,
        id: SymbolId,
        scopes: []const sc.Scope,
    ) void {
        const symbols = self.symbols.items;
        const scope = @backingInt(symbols[@backingInt(id)].scope);
        var use = last;
        while (use != .none) {
            const ref = &self.references.items[@backingInt(use)];
            if (@backingInt(ref.scope) < scope) return;
            use = ref.next_use;
            if (ref.symbol != .none) {
                if (@backingInt(symbols[@backingInt(ref.symbol)].scope) > scope) continue;
            }
            ref.symbol = self.visibleFrom(id, ref, scopes);
        }
    }

    pub inline fn close(
        self: *SymbolTracker,
        scopes: []sc.Scope,
        start: ScopeId,
        end: ScopeId,
    ) void {
        var scope = start;
        while (scope != end) : (scope = scopes[@backingInt(scope)].parent) {
            if (self.block_functions.items.len > 0) self.hoistBlockFunctions(scope, scopes);
            var id = scopes[@backingInt(scope)].symbols;
            while (id != .none) {
                const sym = &self.symbols.items[@backingInt(id)];
                const name = &self.names.items[@backingInt(sym.name)];
                std.debug.assert(name.visible == id);
                name.visible = self.origins.items[@backingInt(id)].shadowed;
                id = sym.sibling;
            }
        }
    }

    fn positionOf(
        self: *const SymbolTracker,
        scopes: []const sc.Scope,
        ref: *const Reference,
    ) Position {
        return .{
            .tree = self.tree,
            .scopes = scopes,
            .node_parents = self.node_parents,
            .node = ref.node,
            .in_type = ref.flags.type_position,
        };
    }

    // `namespace A.B {}` as `namespace A { export namespace B {} }`
    noinline fn declareQualifiedNamespace(
        self: *SymbolTracker,
        decl: ast.TSModuleDeclaration,
        scope: *sc.ScopeTracker,
    ) Allocator.Error!void {
        const export_state = self.export_state;
        defer self.export_state = export_state;
        var depth: u32 = 0;
        var head = decl.id;
        while (self.tree.tag(head) == .ts_qualified_name) : (depth += 1) {
            head = self.tree.get(.ts_qualified_name, head).left;
        }
        var owner: SymbolId = .none;
        var level: u32 = 0;
        while (level <= depth) : (level += 1) {
            var part = decl.id;
            var target = scope.current;
            var steps = depth - level;
            while (steps > 0) : (steps -= 1) {
                part = self.tree.get(.ts_qualified_name, part).left;
                target = scope.get(target).parent;
            }
            const name, const node = switch (self.tree.data(part)) {
                .ts_qualified_name => |q| switch (self.tree.data(q.right)) {
                    .identifier_name => |id| .{ id.name, q.right },
                    else => return,
                },
                .binding_identifier => |id| .{ id.name, part },
                else => return,
            };
            if (owner != .none) try self.addBody(try self.lastBodyOf(owner), target);
            self.export_state = if (owner == .none) export_state else .named;
            self.pending.scope = target;
            owner = try self.declare(try self.nameOf(name), node, scope.scopes.items);
        }
        self.body_owner = owner;
    }

    // a conflicting declaration keeps the existing flags but still records `node`
    fn declare(
        self: *SymbolTracker,
        name: TextId,
        node: NodeIndex,
        scopes: []sc.Scope,
    ) Allocator.Error!SymbolId {
        std.debug.assert(node != .null);
        const target = self.pendingTarget();
        const exported = self.pendingExported(target);
        const is_default = self.export_state == .default;
        const id = if (self.prior(name, scopes)) |existing| existing: {
            const sym = &self.symbols.items[@backingInt(existing)];
            if (sym.scope != target and self.shares_members) {
                try self.shared_bindings.put(self.allocator, .{ .scope = target, .name = name }, existing);
            }
            if (!self.pending.conflicts(sym.flags)) {
                var merged = sym.flags.merge(self.pending.flags);
                merged.exported = merged.exported or exported;
                merged.is_default = merged.is_default or is_default;
                // an overload implementation emits at runtime, so the merge is non-ambient
                merged.ambient = sym.flags.ambient and self.pending.flags.ambient;
                if (merged != sym.flags) {
                    sym.flags = merged;
                    self.capture(existing, scopes);
                }
            }
            break :existing existing;
        } else new: {
            const id: SymbolId = @fromBackingInt(@intCast(self.symbols.items.len));
            var sym: Symbol = .{ .name = name, .flags = self.pending.flags, .scope = target };
            sym.flags.exported = exported;
            sym.flags.is_default = is_default;
            try self.symbols.append(self.allocator, sym);
            try self.origins.append(self.allocator, .{ .declaration = node });
            self.link(id, scopes);
            break :new id;
        };
        try self.decl_pairs.append(self.allocator, .{ .symbol = id, .node = node });
        return id;
    }

    inline fn link(self: *SymbolTracker, id: SymbolId, scopes: []sc.Scope) void {
        const symbols = self.symbols.items;
        const sym = &symbols[@backingInt(id)];
        var sibling = &scopes[@backingInt(sym.scope)].symbols;
        while (sibling.* != .none and @backingInt(sibling.*) > @backingInt(id)) {
            sibling = &symbols[@backingInt(sibling.*)].sibling;
        }
        sym.sibling = sibling.*;
        sibling.* = id;
        var namesake = &self.names.items[@backingInt(sym.name)].symbol;
        while (namesake.* != .none) {
            const other = &symbols[@backingInt(namesake.*)];
            if (@backingInt(other.scope) < @backingInt(sym.scope)) break;
            namesake = &other.namesake;
        }
        sym.namesake = namesake.*;
        namesake.* = id;
        if (self.node_links.len == 0) return;

        var visible = &self.names.items[@backingInt(sym.name)].visible;
        while (visible.* != .none) {
            if (@backingInt(symbols[@backingInt(visible.*)].scope) < @backingInt(sym.scope)) break;
            visible = &self.origins.items[@backingInt(visible.*)].shadowed;
        }
        self.origins.items[@backingInt(id)].shadowed = visible.*;
        visible.* = id;
        self.capture(id, scopes);
    }

    fn unlink(self: *SymbolTracker, id: SymbolId, scopes: []sc.Scope) void {
        const symbols = self.symbols.items;
        const sym = &symbols[@backingInt(id)];
        var sibling = &scopes[@backingInt(sym.scope)].symbols;
        while (sibling.* != id) sibling = &symbols[@backingInt(sibling.*)].sibling;
        sibling.* = sym.sibling;
        var namesake = &self.names.items[@backingInt(sym.name)].symbol;
        while (namesake.* != id) namesake = &symbols[@backingInt(namesake.*)].namesake;
        namesake.* = sym.namesake;
    }

    /// The symbol the pending declaration of `name` merges into, the scope's own binding or an
    /// export another body of its namespace shares.
    pub inline fn prior(self: *const SymbolTracker, name: TextId, scopes: []const sc.Scope) ?SymbolId {
        const target = self.pendingTarget();
        if (self.binding(target, name, scopes)) |id| return id;
        if (!self.shares_members) return null;
        if (self.shared_bindings.get(.{ .scope = target, .name = name })) |id| return id;
        if (!self.pendingExported(target)) return null;
        return self.bindingsOf(scopes).sharedMember(target, name, .any);
    }

    inline fn pendingTarget(self: *const SymbolTracker) ScopeId {
        const scope = self.pending.scope;
        return if (scope == self.global_body and self.pendingExported(scope)) .root else scope;
    }

    inline fn pendingExported(self: *const SymbolTracker, target: ScopeId) bool {
        const index = @backingInt(target);
        const contexts = self.export_contexts.items;
        return self.export_state != .none or (index < contexts.len and contexts[index] and
            !self.pending.flags.intersects(Symbol.any_import));
    }

    inline fn bindingsOf(self: *const SymbolTracker, scopes: []const sc.Scope) Bindings {
        return .{
            .scopes = scopes,
            .symbols = self.symbols.items,
            .names = self.names.items,
            .next_bodies = self.next_bodies.items,
        };
    }

    /// The symbol with the given id.
    pub inline fn symbol(self: *const SymbolTracker, id: SymbolId) Symbol {
        return self.symbols.items[@backingInt(id)];
    }

    /// The name node of the first declaration of `id`.
    pub fn firstDeclOf(self: *const SymbolTracker, id: SymbolId) NodeIndex {
        return self.origins.items[@backingInt(id)].declaration;
    }

    /// The binding of `name` declared directly in `scope`.
    pub fn ownBinding(self: *const SymbolTracker, scope: ScopeId, name: []const u8) ?SymbolId {
        return self.own(scope, self.texts.find(name) orelse return null);
    }

    pub inline fn own(self: *const SymbolTracker, scope: ScopeId, name: TextId) ?SymbolId {
        return self.bindingsOf(&.{}).own(scope, name);
    }

    pub fn binding(
        self: *const SymbolTracker,
        scope: ScopeId,
        name: TextId,
        scopes: []const sc.Scope,
    ) ?SymbolId {
        if (self.own(scope, name)) |id| return id;
        const from = @backingInt(scope);
        if (@backingInt(self.names.items[@backingInt(name)].hoisted_from) < from) return null;
        const id = self.own(scopes[from].hoist_target, name) orelse return null;
        return if (@backingInt(self.origins.items[@backingInt(id)].hoisted_from) >= from) id else null;
    }

    fn setExportContext(self: *SymbolTracker, scope: ScopeId, value: bool) Allocator.Error!void {
        try padTo(bool, &self.export_contexts, self.allocator, @backingInt(scope) + 1, false);
        self.export_contexts.items[@backingInt(scope)] = value;
    }

    // body-less ambient modules are instantiated by spec
    fn isNamespaceInstantiated(
        self: *SymbolTracker,
        body: NodeIndex,
        path: []const NodeIndex,
    ) Allocator.Error!bool {
        self.namespace_path = path;
        self.namespace_lists.clearRetainingCapacity();
        const outer = in_path | @as(u32, @intCast(path.len));
        if (try self.addNamespaceBody(body, outer, false)) return true;
        var index: u32 = 0;
        while (index < self.namespace_lists.items.len) : (index += 1) {
            for (self.namespace_lists.items[index].items) |stmt| {
                if (try self.isInstantiatingStatement(stmt, index, false)) return true;
            }
        }
        return false;
    }

    fn addNamespaceBody(
        self: *SymbolTracker,
        body: NodeIndex,
        outer: u32,
        comptime found: bool,
    ) Allocator.Error!bool {
        if (body == .null) return true;
        const block = switch (self.tree.data(body)) {
            .ts_module_block => |b| b,
            else => return true,
        };
        const items = self.tree.extra(block.body);
        if (found) for (self.namespace_lists.items) |list| {
            if (list.items.ptr == items.ptr and list.items.len == items.len) return false;
        };
        try self.namespace_lists.append(self.allocator, .{ .items = items, .outer = outer });
        return false;
    }

    fn isInstantiatingStatement(
        self: *SymbolTracker,
        idx: NodeIndex,
        list: u32,
        comptime found: bool,
    ) Allocator.Error!bool {
        switch (self.tree.data(idx)) {
            .ts_interface_declaration,
            .ts_type_alias_declaration,
            .ts_import_equals_declaration,
            => {},
            .ts_module_declaration => |m| return self.addNamespaceBody(m.body, list, found),
            .ts_global_declaration => |g| return self.addNamespaceBody(g.body, list, found),
            .export_named_declaration => |e| {
                // `export declare` is a type-only export of a value
                if (e.declaration != .null) {
                    if (self.tree.tag(e.declaration) == .ts_import_equals_declaration) return true;
                    return self.isInstantiatingStatement(e.declaration, list, found);
                }
                if (e.export_kind == .type) return false;
                return e.source != .null or try self.exportsValue(e.specifiers, list);
            },
            // const enums included, as in tsc
            else => return true,
        }
        return false;
    }

    // `export { x }` exports a value unless x is declared only as types, in the nearest
    // statement list around it that declares x
    fn exportsValue(
        self: *SymbolTracker,
        specifiers: ast.NodeList,
        list: u32,
    ) Allocator.Error!bool {
        const tree = self.tree;
        for (tree.extra(specifiers)) |specifier| {
            const spec = tree.get(.export_specifier, specifier);
            if (spec.export_kind == .type) continue;
            const name = switch (tree.data(spec.local)) {
                .identifier_reference => |id| tree.string(id.name),
                else => return true,
            };
            var level = list;
            const found = while (level != no_list) {
                const statements, const outer = self.statementsAt(level);
                var declared = false;
                for (statements) |stmt| {
                    if (!declaresName(tree, stmt, name)) continue;
                    declared = true;
                    if (tree.tag(stmt) == .ts_import_equals_declaration) return true;
                    if (try self.isInstantiatingStatement(stmt, level, true)) return true;
                }
                if (declared) break true;
                level = outer;
            } else false;
            if (!found) return true;
        }
        return false;
    }

    fn statementsAt(self: *const SymbolTracker, level: u32) struct { []const NodeIndex, u32 } {
        if (level & in_path == 0) {
            const list = self.namespace_lists.items[level];
            return .{ list.items, list.outer };
        }
        var depth = level & ~in_path;
        while (depth > 0) {
            depth -= 1;
            const node = self.namespace_path[depth];
            if (statementsOf(self.tree, node)) |items| return .{ items, in_path | depth };
        }
        return .{ &.{}, no_list };
    }

    fn lastModuleBody(self: *SymbolTracker, declaration: NodeIndex) Allocator.Error!?*ScopeId {
        if (declaration == .null) return null;
        const id = switch (self.tree.data(declaration)) {
            .ts_module_declaration => |decl| decl.id,
            else => return null,
        };
        const name = switch (self.tree.data(id)) {
            .string_literal => |literal| self.tree.string(literal.value),
            else => return null,
        };
        return (try self.last_module_bodies.getOrPutValue(self.allocator, name, .none)).value_ptr;
    }

    fn lastBodyOf(self: *SymbolTracker, owner: SymbolId) Allocator.Error!*ScopeId {
        return (try self.last_bodies.getOrPutValue(self.allocator, owner, .none)).value_ptr;
    }

    fn addBody(self: *SymbolTracker, last: *ScopeId, body: ScopeId) Allocator.Error!void {
        std.debug.assert(last.* != body);
        try padTo(ScopeId, &self.next_bodies, self.allocator, @backingInt(body) + 1, .none);
        const next = self.next_bodies.items;
        std.debug.assert(next[@backingInt(body)] == .none);
        if (last.* == .none) {
            next[@backingInt(body)] = body;
        } else {
            next[@backingInt(body)] = next[@backingInt(last.*)];
            next[@backingInt(last.*)] = body;
            self.shares_members = true;
        }
        last.* = body;
    }

    // decided once the function is complete, as a later `let` of the name rules it out (B.3.2)
    // https://tc39.es/ecma262/#sec-functiondeclarationinstantiation
    // https://tc39.es/ecma262/#sec-globaldeclarationinstantiation
    noinline fn hoistBlockFunctions(
        self: *SymbolTracker,
        target: ScopeId,
        scopes: []sc.Scope,
    ) void {
        const all = self.block_functions.items;
        var start = all.len;
        while (start > 0) : (start -= 1) {
            if (scopes[@backingInt(all[start - 1].block)].hoist_target != target) break;
        }
        const functions = all[start..];
        for (functions) |*function| function.hoists = self.blockFunctionHoists(function.*, scopes);
        for (functions) |function| {
            if (function.hoists) self.hoistBlockFunction(function, target, scopes);
        }
        self.block_functions.shrinkRetainingCapacity(start);
    }

    // only where `var f` in its place is no early error and names no parameter, as 10.2.11 step 32
    // and 16.1.7 step 12 require, a simple catch parameter aside (B.3.4)
    fn blockFunctionHoists(
        self: *const SymbolTracker,
        function: BlockFunction,
        scopes: []const sc.Scope,
    ) bool {
        const name = self.symbol(function.symbol).name;
        const block = scopes[@backingInt(function.block)];
        const target = block.hoist_target;
        std.debug.assert(target != function.block);
        // a function's `arguments` stays its arguments object (10.2.11 step 32)
        if (scopes[@backingInt(target)].kind != .global and
            lexical.isArguments(self.texts.text(name))) return false;
        var scope_id = block.parent;
        while (true) {
            const scope = scopes[@backingInt(scope_id)];
            if (self.own(scope_id, name)) |existing_id| {
                const flags = self.symbol(existing_id).flags;
                if (scope_id == target) {
                    if (flags.parameter or flags.block_scoped_var or flags.class) return false;
                } else if (!flags.catch_var or !isSimpleCatch(self.tree, scope)) {
                    return false;
                }
            }
            if (scope.kind == .function or scope.kind == .global) return true;
            scope_id = scope.parent;
        }
    }

    // an existing var or function of the name is the binding the declaration writes when it runs
    fn hoistBlockFunction(
        self: *SymbolTracker,
        function: BlockFunction,
        target: ScopeId,
        scopes: []sc.Scope,
    ) void {
        const sym = &self.symbols.items[@backingInt(function.symbol)];
        if (sym.scope != function.block) return;
        self.unlink(function.symbol, scopes);
        sym.scope = target;
        if (self.own(target, sym.name)) |existing| {
            const merged = &self.symbols.items[@backingInt(existing)];
            merged.flags = merged.flags.merge(sym.flags);
            self.capture(existing, scopes);
            return self.merged_functions.appendAssumeCapacity(.{
                .symbol = function.symbol,
                .into = existing,
            });
        }
        self.link(function.symbol, scopes);
    }

    // bindings are listed by id, so a symbol merged away must leave no gap
    fn removeMergedSymbols(self: *SymbolTracker, scopes: []sc.Scope) Allocator.Error!void {
        std.debug.assert(self.last_bodies.count() == 0);
        const symbols = self.symbols.items;
        const ids = try self.allocator.alloc(SymbolId, symbols.len);
        @memset(ids, .none);
        for (self.merged_functions.items) |merged| ids[@backingInt(merged.symbol)] = merged.into;
        var kept: u32 = 0;
        for (ids, symbols) |*id, sym| {
            if (id.* != .none) continue;
            id.* = @fromBackingInt(kept);
            symbols[kept] = sym;
            kept += 1;
        }
        for (self.merged_functions.items) |merged| {
            ids[@backingInt(merged.symbol)] = ids[@backingInt(merged.into)];
        }
        self.symbols.shrinkRetainingCapacity(kept);

        for (self.symbols.items) |*sym| {
            renumber(ids, &sym.sibling);
            renumber(ids, &sym.namesake);
        }
        for (scopes) |*scope| renumber(ids, &scope.symbols);
        for (self.names.items) |*name| renumber(ids, &name.symbol);
        for (self.references.items) |*ref| renumber(ids, &ref.symbol);
        for (self.decl_pairs.items) |*pair| renumber(ids, &pair.symbol);
    }

    fn renumber(ids: []const SymbolId, id: *SymbolId) void {
        if (id.* != .none) id.* = ids[@backingInt(id.*)];
    }

    /// Finalizes the tracker into a `Semantic` that aliases its storage.
    pub noinline fn finalize(self: *SymbolTracker, scope: *sc.ScopeTracker) Allocator.Error!Semantic {
        std.debug.assert(self.saved_stack.items.len == 0);
        std.debug.assert(self.export_state == .none);
        const allocator = self.allocator;
        const scopes = scope.scopes.items;

        try padTo(ScopeId, &self.next_bodies, allocator, scopes.len, .none);
        self.close(scopes, scope.current, .none);
        if (self.merged_functions.items.len > 0) try self.removeMergedSymbols(scopes);
        const symbols = self.symbols.items;
        const references = self.references.items;
        const decls = self.decl_pairs.items;

        const decl_ranges = try allocator.alloc(Range, symbols.len);
        @memset(decl_ranges, .{});
        for (decls) |decl| decl_ranges[@backingInt(decl.symbol)].len += 1;
        const decl_nodes = try allocator.alloc(NodeIndex, Range.layout(decl_ranges));
        for (decls) |decl| {
            decl_nodes[decl_ranges[@backingInt(decl.symbol)].push()] = decl.node;
            const id: u31 = @intCast(@backingInt(decl.symbol));
            self.node_links[@backingInt(decl.node)] = .{ .id = id, .reference = false };
        }

        const sem: Semantic = .{
            .scopes = scope.toScopeTree(),
            .symbols = symbols,
            .references = references,
            .texts = self.texts,
            .names = self.names.items,
            .decl_nodes = decl_nodes,
            .decl_ranges = decl_ranges,
            .next_bodies = self.next_bodies.items,
            .owner_bodies = self.last_bodies,
            .node_scopes = self.node_scopes,
            .node_parents = self.node_parents,
            .node_links = self.node_links,
        };
        if (self.shares_members) for (references, 0..) |ref, i| {
            if (!sem.resolvesPastBody(ref)) continue;
            try self.deferred.append(allocator, @fromBackingInt(@intCast(i)));
        };
        for (self.deferred.items) |id| {
            const ref = &references[@backingInt(id)];
            const position = self.positionOf(scopes, ref);
            ref.symbol = sem.resolve(ref.scope, ref.name, ref.flags.space, position) orelse .none;
        }
        var i = references.len;
        while (i > 0) {
            i -= 1;
            const ref = &references[i];
            if (ref.symbol == .none) continue;
            const first = &symbols[@backingInt(ref.symbol)].first_use;
            ref.next_use = first.*;
            first.* = @fromBackingInt(@intCast(i));
        }
        return sem;
    }
};

inline fn plainlyVisible(flags: Symbol.Flags, reference: Reference.Flags) bool {
    const placed: Symbol.Flags = if (reference.type_position)
        .{ .type_parameter = true, .parameter = true, .function_scoped_var = true }
    else
        .{ .type_parameter = true };
    return flags.visibleIn(reference.space) and !flags.intersects(placed);
}

fn padTo(
    comptime T: type,
    list: *std.ArrayList(T),
    allocator: Allocator,
    count: usize,
    value: T,
) Allocator.Error!void {
    if (list.items.len < count) try list.appendNTimes(allocator, value, count - list.items.len);
}

fn typeParametersOf(tree: *const ast.Tree, node: NodeIndex) NodeIndex {
    return switch (tree.data(node)) {
        inline .function,
        .arrow_function_expression,
        .ts_function_type,
        .ts_constructor_type,
        .ts_method_signature,
        .ts_call_signature_declaration,
        .ts_construct_signature_declaration,
        => |signature| signature.type_parameters,
        else => .null,
    };
}

fn inferScope(scope: *const sc.ScopeTracker, path: []const NodeIndex) ScopeId {
    var it = scope.ancestors(scope.current);
    while (it.next()) |id| switch (scope.tree.data(scope.get(id).node)) {
        .ts_conditional_type => |cond| {
            if (std.mem.findScalar(NodeIndex, path, cond.extends_type) != null) return id;
        },
        else => {},
    };
    return scope.current;
}

// only non-arrow functions hold an arguments object, static blocks have none at all
fn isArgumentsBarrier(tree: *const ast.Tree, scope: sc.Scope) bool {
    return switch (scope.kind) {
        .function => tree.tag(scope.node) == .function,
        .static_block => true,
        else => false,
    };
}

fn jsxTagRoot(tree: *const ast.Tree, name: NodeIndex) ?NodeIndex {
    var current = name;
    while (true) switch (tree.data(current)) {
        .jsx_identifier => return current,
        .jsx_member_expression => |m| current = m.object,
        else => return null,
    };
}

// directly in a block or case, or alone in an if clause, where annex B applies (B.3.2, B.3.3)
// https://tc39.es/ecma262/#sec-block-level-function-declarations-web-legacy-compatibility-semantics
fn isInStatementList(tree: *const ast.Tree, parent: NodeIndex) bool {
    if (parent == .null) return false;
    return switch (tree.data(parent)) {
        .block_statement, .switch_case, .if_statement => true,
        else => false,
    };
}

/// Whether a catch scope's parameter is a plain identifier, whose name a var may share (B.3.4).
/// https://tc39.es/ecma262/#sec-variablestatements-in-catch-blocks
pub fn isSimpleCatch(tree: *const ast.Tree, scope: sc.Scope) bool {
    switch (tree.data(scope.node)) {
        .catch_clause => |clause| {
            return clause.param != .null and tree.tag(clause.param) == .binding_identifier;
        },
        .dialect => |node| for (tree.extra(node.children)) |child| {
            if (child == .null) continue;
            switch (tree.data(child)) {
                .array_pattern, .object_pattern, .assignment_pattern => return false,
                else => {},
            }
        } else return true,
        else => unreachable,
    }
}

/// Whether a declaration module without export statements exports all but its imports.
pub fn exportsImplicitly(tree: *const ast.Tree) bool {
    if (tree.lang != .dts or !tree.isModule()) return false;
    const body = tree.extra(tree.get(.program, tree.root).body);
    return hasModuleSyntax(tree, body) and !hasExportStatement(tree, body);
}

pub fn hasModuleSyntax(tree: *const ast.Tree, statements: []const NodeIndex) bool {
    for (statements) |stmt| switch (tree.data(stmt)) {
        .import_declaration,
        .export_named_declaration,
        .export_default_declaration,
        .export_all_declaration,
        .ts_export_assignment,
        => return true,
        .ts_import_equals_declaration => |decl| {
            if (tree.tag(decl.module_reference) == .ts_external_module_reference) return true;
        },
        else => {},
    };
    return false;
}

// `export default function` is a declaration
fn hasExportStatement(tree: *const ast.Tree, statements: []const NodeIndex) bool {
    for (statements) |stmt| switch (tree.data(stmt)) {
        .export_named_declaration => |e| if (e.declaration == .null) return true,
        .export_all_declaration, .ts_export_assignment => return true,
        .export_default_declaration => |e| switch (tree.data(e.declaration)) {
            .function => |func| if (func.type == .function_expression) return true,
            .class => |cls| if (cls.type == .class_expression) return true,
            .ts_interface_declaration => {},
            else => return true,
        },
        else => {},
    };
    return false;
}

fn declaresName(tree: *const ast.Tree, stmt: NodeIndex, name: []const u8) bool {
    const id = switch (tree.data(stmt)) {
        inline .function,
        .class,
        .ts_interface_declaration,
        .ts_type_alias_declaration,
        .ts_enum_declaration,
        .ts_module_declaration,
        .ts_import_equals_declaration,
        => |decl| decl.id,
        .variable_declaration => |decl| {
            for (tree.extra(decl.declarators)) |declarator| {
                const target = tree.get(.variable_declarator, declarator).id;
                if (namedIdentifier(tree, target, name)) return true;
            }
            return false;
        },
        .export_named_declaration => |e| {
            return e.declaration != .null and declaresName(tree, e.declaration, name);
        },
        else => return false,
    };
    return namedIdentifier(tree, id, name);
}

fn namedIdentifier(tree: *const ast.Tree, node: NodeIndex, name: []const u8) bool {
    if (node == .null) return false;
    return switch (tree.data(node)) {
        .binding_identifier => |id| std.mem.eql(u8, tree.string(id.name), name),
        else => false,
    };
}

fn statementsOf(tree: *const ast.Tree, node: NodeIndex) ?[]const NodeIndex {
    return switch (tree.data(node)) {
        inline .program,
        .function_body,
        .block_statement,
        .static_block,
        .ts_module_block,
        => |n| tree.extra(n.body),
        else => null,
    };
}
