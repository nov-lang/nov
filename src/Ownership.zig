//! Ownership facts for the approved move model, not an alias or lifetime proof.
//! Rebuild after publishing types/layouts. Callable values need capture-aware
//! value flow: identical function signatures can have different ownership.
const std = @import("std");
const Ir = @import("Ir.zig");
const TestAllocations = @import("TestAllocations.zig");
const Ownership = @This();

allocator: std.mem.Allocator,
types: []Facts,

pub const Transfer = enum { copy, move, value_dependent, unresolved };

pub const Facts = struct {
    owns_arrays: bool = false,
    callables: bool = false,
    clone_callables: bool = false,
    shared_borrows: bool = false,
    exclusive_borrows: bool = false,
    unresolved: bool = false,

    pub fn transfer(self: Facts) Transfer {
        if (self.unresolved) return .unresolved;
        if (self.owns_arrays or self.exclusive_borrows) return .move;
        if (self.callables) return .value_dependent;
        return .copy;
    }

    fn include(self: *Facts, child: Facts) void {
        self.owns_arrays = self.owns_arrays or child.owns_arrays;
        self.callables = self.callables or child.callables;
        self.clone_callables = self.clone_callables or child.clone_callables;
        self.shared_borrows = self.shared_borrows or child.shared_borrows;
        self.exclusive_borrows = self.exclusive_borrows or child.exclusive_borrows;
        self.unresolved = self.unresolved or child.unresolved;
    }
};

pub fn init(allocator: std.mem.Allocator, ir: *const Ir) !Ownership {
    const types = try allocator.alloc(Facts, ir.types.items.len);
    errdefer allocator.free(types);
    for (ir.types.items, types) |ty, *facts| {
        facts.* = .{ .unresolved = ty == .record };
    }
    var self: Ownership = .{ .allocator = allocator, .types = types };
    // Inline record dependencies converge without recursively expanding a DAG.
    // A forged inline cycle never becomes a proven-copyable record.
    var changed = true;
    while (changed) {
        changed = false;
        for (ir.types.items, types) |ty, *facts| {
            var next: Facts = .{};
            switch (ty) {
                .array => |array| {
                    next.owns_arrays = true;
                    next.clone_callables = self.get(array.child).clone_callables;
                    next.unresolved = ir.getType(array.child) == null;
                },
                .array_view => |child| {
                    next.shared_borrows = true;
                    next.clone_callables = self.get(child).clone_callables;
                    next.unresolved = ir.getType(child) == null;
                },
                .reference => |reference| {
                    next.shared_borrows = !reference.mutable;
                    next.exclusive_borrows = reference.mutable;
                    next.unresolved = ir.getType(reference.child) == null;
                },
                .function => |function| {
                    next.callables = true;
                    next.clone_callables = true;
                    next.unresolved = ir.getType(function.result) == null;
                    for (function.params) |param| {
                        next.unresolved = next.unresolved or ir.getType(param) == null;
                    }
                },
                .record => |record| {
                    next.unresolved = record.instance_state != .complete;
                    for (record.fields) |field| next.include(self.get(field.ty));
                },
                .range => |child| {
                    const element = ir.getType(child);
                    next.unresolved = element == null or element.? != .integer;
                },
                .void, .boolean, .integer, .float, .rune, .string, .enumeration => {},
            }
            if (!std.meta.eql(next, facts.*)) {
                facts.* = next;
                changed = true;
            }
        }
    }
    return self;
}

pub fn deinit(self: *Ownership) void {
    self.allocator.free(self.types);
    self.* = undefined;
}

pub fn get(self: *const Ownership, ty: Ir.TypeId) Facts {
    const index = @backingInt(ty);
    return if (index < self.types.len) self.types[index] else .{ .unresolved = true };
}

fn testOwnershipFacts(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const boolean = try ir.internType(.boolean);
    const integer = try ir.internType(.{ .integer = .{ .bits = 64, .signedness = .signed } });
    const float = try ir.internType(.{ .float = 64 });
    const rune = try ir.internType(.rune);
    const string = try ir.internType(.string);
    const range = try ir.internType(.{ .range = integer });
    const enumeration = try ir.internType(.{ .enumeration = .{ .identity = 1, .name = "Tag", .tags = &.{.{ .name = "one", .span = .{ .start = 0, .end = 0 } }} } });
    const array = try ir.internType(.{ .array = .{ .child = integer } });
    const writable = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const nested = try ir.internType(.{ .array = .{ .child = array } });
    const view = try ir.internType(.{ .array_view = array });
    const shared = try ir.internType(.{ .reference = .{ .child = array, .mutable = false } });
    const exclusive = try ir.internType(.{ .reference = .{ .child = array, .mutable = true } });
    const callback = try ir.internType(.{ .function = .{ .params = &.{array}, .result = array } });
    const callbacks = try ir.internType(.{ .array = .{ .child = callback } });
    const callback_view = try ir.internType(.{ .array_view = callback });
    const plain = try ir.internType(.{ .record = .{ .identity = 2, .fields = &.{} } });
    const owned = try ir.internType(.{ .record = .{ .identity = 3, .fields = &.{} } });
    const wrapper = try ir.internType(.{ .record = .{ .identity = 4, .fields = &.{} } });
    const tagged = try ir.internType(.{ .record = .{ .identity = 5, .tagged = true, .fields = &.{} } });
    const callable = try ir.internType(.{ .record = .{ .identity = 6, .fields = &.{} } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    try ir.setRecordFields(plain, &.{ .{ .name = "text", .ty = string, .span = span }, .{ .name = "n", .ty = integer, .span = span } });
    try ir.setRecordFields(owned, &.{.{ .name = "items", .ty = array, .span = span }});
    try ir.setRecordFields(wrapper, &.{.{ .name = "inner", .ty = owned, .span = span }});
    try ir.setRecordFields(tagged, &.{ .{ .name = "none", .ty = unit, .span = span }, .{ .name = "some", .ty = wrapper, .span = span } });
    try ir.setRecordFields(callable, &.{.{ .name = "run", .ty = callback, .span = span }});
    var ownership = try init(allocator, &ir);
    defer ownership.deinit();
    for ([_]Ir.TypeId{ unit, boolean, integer, float, rune, string, range, enumeration, plain }) |ty| {
        try std.testing.expectEqual(Transfer.copy, ownership.get(ty).transfer());
    }
    for ([_]Ir.TypeId{ array, writable, nested, owned, wrapper, tagged }) |ty| {
        try std.testing.expectEqual(Transfer.move, ownership.get(ty).transfer());
        try std.testing.expect(ownership.get(ty).owns_arrays);
    }
    for ([_]Ir.TypeId{ view, shared }) |ty| {
        const facts = ownership.get(ty);
        try std.testing.expectEqual(Transfer.copy, facts.transfer());
        try std.testing.expect(facts.shared_borrows and !facts.owns_arrays and !facts.callables);
    }
    try std.testing.expectEqual(Transfer.move, ownership.get(exclusive).transfer());
    try std.testing.expect(!ownership.get(exclusive).owns_arrays);
    try std.testing.expect(!ownership.get(nested).clone_callables);
    try std.testing.expectEqual(Transfer.move, ownership.get(callbacks).transfer());
    try std.testing.expectEqual(Transfer.copy, ownership.get(callback_view).transfer());
    for ([_]Ir.TypeId{ callback, callable, callbacks, callback_view }) |ty| try std.testing.expect(ownership.get(ty).clone_callables);
    for ([_]Ir.TypeId{ callback, callable }) |ty| {
        try std.testing.expectEqual(Transfer.value_dependent, ownership.get(ty).transfer());
        try std.testing.expect(!ownership.get(ty).owns_arrays);
    }
    try std.testing.expectEqual(Transfer.unresolved, ownership.get(@fromBackingInt(9999)).transfer());
    // Signatures do not own their parameter/result arrays, and stale snapshots
    // must not grant copy permission to types published after classification.
    const late = try ir.internType(.{ .array = .{ .child = string } });
    try std.testing.expectEqual(Transfer.unresolved, ownership.get(late).transfer());
}

test "ownership facts distinguish owners borrows callables and exact aggregates under OOM" {
    try testOwnershipFacts(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOwnershipFacts, .{});
}

test "ownership facts converge on reverse dependencies incomplete layouts and forged cycles" {
    var ir = Ir.init(std.testing.allocator);
    defer ir.deinit();
    const outer = try ir.internType(.{ .record = .{ .identity = 10, .fields = &.{} } });
    const inner = try ir.internType(.{ .record = .{ .identity = 11, .fields = &.{} } });
    const cycle = try ir.internType(.{ .record = .{ .identity = 12, .fields = &.{} } });
    const building = try ir.internType(.{ .record = .{ .identity = 13, .instance_state = .building, .fields = &.{} } });
    const invalid = try ir.internType(.{ .record = .{ .identity = 14, .fields = &.{} } });
    const integer = try ir.internType(.{ .integer = .{ .bits = 32, .signedness = .unsigned } });
    const array = try ir.internType(.{ .array = .{ .child = integer } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    try ir.setRecordFields(outer, &.{.{ .name = "inner", .ty = inner, .span = span }});
    try ir.setRecordFields(inner, &.{.{ .name = "array", .ty = array, .span = span }});
    try ir.setRecordFields(cycle, &.{.{ .name = "cycle", .ty = cycle, .span = span }});
    try ir.setRecordFields(invalid, &.{.{ .name = "field", .ty = integer, .span = span }});
    @constCast(ir.types.items[@backingInt(invalid)].record.fields)[0].ty = @fromBackingInt(9999);
    var ownership = try init(std.testing.allocator, &ir);
    defer ownership.deinit();
    try std.testing.expectEqual(Transfer.move, ownership.get(outer).transfer());
    for ([_]Ir.TypeId{ cycle, building, invalid }) |ty| {
        try std.testing.expectEqual(Transfer.unresolved, ownership.get(ty).transfer());
    }
}

test "ownership facts classify shared record DAGs without expanding their layout" {
    var ir = Ir.init(std.testing.allocator);
    defer ir.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    var child = try ir.internType(.string);
    for (0..128) |i| {
        const record = try ir.internType(.{ .record = .{ .identity = @intCast(i), .fields = &.{} } });
        try ir.setRecordFields(record, &.{ .{ .name = "left", .ty = child, .span = span }, .{ .name = "right", .ty = child, .span = span } });
        child = record;
    }
    var ownership = try init(std.testing.allocator, &ir);
    defer ownership.deinit();
    try std.testing.expectEqual(Transfer.copy, ownership.get(child).transfer());
}
