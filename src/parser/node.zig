const std = @import("std");
const ast = @import("ast.zig");
const dialect = @import("dialect.zig");

/// A node as the tree stores it and as JavaScript reads it. Its fields are packed in declaration
/// order, and past `slots` they continue in `Tree.extras` from the index in the last slot.
///
///   bool            1 flag bit
///   enum            ceil(log2(n)) flag bits for n variants
///   NodeIndex       1 slot
///   NodeList        1 slot, the index in `Tree.extras` of its length, then its nodes
///   String          2 slots, start and end
///   ?ImportPhase    1 presence flag bit, then the enum bits
///   ?Hashbang       1 presence flag bit, then the slots of its text
pub const Node = extern struct {
    head: Head = .{},
    span: ast.Span = .{ .start = 0, .end = 0 },
    slots: [slot_count]u32 = @splat(0),

    pub const Head = packed struct(u32) { tag: u8 = 0, flags: u23 = 0, commented: bool = false };
};

pub const slot_count = 3;

pub const Place = struct { bit: u8 = 0, slot: u8 = 0 };

pub fn enumBits(comptime E: type) u8 {
    return std.math.log2_int_ceil(usize, @typeInfo(E).@"enum".field_names.len);
}

pub fn sizeOf(comptime Field: type) Place {
    if (Field == bool) return .{ .bit = 1 };
    if (Field == ?ast.ImportPhase) return .{ .bit = 1 + enumBits(ast.ImportPhase) };
    if (Field == ?ast.Hashbang) return .{ .bit = 1, .slot = 2 };
    if (Field == ast.NodeIndex or Field == ast.NodeList) return .{ .slot = 1 };
    if (Field == ast.String) return .{ .slot = 2 };
    if (Field == dialect.Kind) return .{ .bit = 16 };
    if (@typeInfo(Field) == .@"enum") return .{ .bit = enumBits(Field) };
    @compileError("a node field cannot be a '" ++ @typeName(Field) ++ "'");
}

pub fn placeOf(comptime T: type, comptime index: usize) Place {
    comptime {
        @setEvalBranchQuota(20_000);
        var at: Place = .{};
        for (@typeInfo(T).@"struct".field_types[0..index]) |Field| {
            const size = sizeOf(Field);
            at.bit += size.bit;
            at.slot += size.slot;
        }
        return at;
    }
}

pub fn slotsOf(comptime T: type) u8 {
    return placeOf(T, @typeInfo(T).@"struct".field_types.len).slot;
}

pub fn inlineSlotsOf(comptime T: type) u8 {
    return if (slotsOf(T) > slot_count) slot_count - 1 else slotsOf(T);
}

pub inline fn pack(payload: anytype, slots: *[slotsOf(@TypeOf(payload))]u32) u23 {
    const T = @TypeOf(payload);
    const info = @typeInfo(T).@"struct";
    var flags: u23 = 0;
    inline for (info.field_names, info.field_types, 0..) |name, Field, i| {
        const value = @field(payload, name);
        const at = comptime placeOf(T, i);
        if (Field == bool) {
            flags |= @as(u23, @intFromBool(value)) << at.bit;
        } else if (Field == ast.NodeIndex or Field == ast.NodeList) {
            slots[at.slot] = @backingInt(value);
        } else if (Field == ast.String) {
            slots[at.slot..][0..2].* = .{ value.start, value.end };
        } else if (Field == ?ast.ImportPhase) {
            if (value) |phase| flags |= (1 | @as(u23, @backingInt(phase)) << 1) << at.bit;
        } else if (Field == ?ast.Hashbang) {
            const text = if (value) |hashbang| hashbang.value else ast.String.empty;
            flags |= @as(u23, @intFromBool(value != null)) << at.bit;
            slots[at.slot..][0..2].* = .{ text.start, text.end };
        } else {
            flags |= @as(u23, @backingInt(value)) << at.bit;
        }
    }
    return flags;
}

pub inline fn unpack(comptime T: type, node: *const Node, extras: []const u32) T {
    const info = @typeInfo(T).@"struct";
    const flags = node.head.flags;
    var value: T = undefined;
    inline for (info.field_names, info.field_types, 0..) |name, Field, i| {
        const at = comptime placeOf(T, i);
        @field(value, name) = if (Field == bool)
            bitsAt(flags, at.bit, 1) != 0
        else if (Field == ast.NodeIndex or Field == ast.NodeList)
            @fromBackingInt(slotAt(T, node, extras, at.slot))
        else if (Field == ast.String)
            stringAt(T, node, extras, at.slot)
        else if (Field == ?ast.ImportPhase)
            (if (bitsAt(flags, at.bit, 1) == 0) null else @fromBackingInt(@intCast(
                bitsAt(flags, at.bit + 1, enumBits(ast.ImportPhase)),
            )))
        else if (Field == ?ast.Hashbang)
            (if (bitsAt(flags, at.bit, 1) == 0) null else .{
                .value = stringAt(T, node, extras, at.slot),
            })
        else
            @fromBackingInt(@intCast(bitsAt(flags, at.bit, sizeOf(Field).bit)));
    }
    return value;
}

pub inline fn bitsAt(flags: u23, comptime bit: u8, comptime width: u8) u23 {
    return (flags >> bit) & ((1 << width) - 1);
}

pub inline fn slotAt(
    comptime T: type,
    node: *const Node,
    extras: []const u32,
    comptime slot: u8,
) u32 {
    const kept = comptime inlineSlotsOf(T);
    return if (slot < kept) node.slots[slot] else extras[node.slots[slot_count - 1]..][slot - kept];
}

inline fn stringAt(
    comptime T: type,
    node: *const Node,
    extras: []const u32,
    comptime slot: u8,
) ast.String {
    return .{
        .start = slotAt(T, node, extras, slot),
        .end = slotAt(T, node, extras, slot + 1),
    };
}

comptime {
    std.debug.assert(@sizeOf(Node) == 24);
    @setEvalBranchQuota(20_000);
    for (@typeInfo(ast.NodeData).@"union".field_types) |T| {
        std.debug.assert(placeOf(T, @typeInfo(T).@"struct".field_types.len).bit <= 23);
        std.debug.assert(slotsOf(T) - inlineSlotsOf(T) < ast.Tree.no_extras.len);
    }
}
