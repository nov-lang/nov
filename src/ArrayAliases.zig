//! Forward may-alias analysis for outer array objects. The caller supplies the
//! same instruction CFG used for reference lifetime analysis.
const std = @import("std");
const Ir = @import("Ir.zig");
const ArrayAliases = @This();

allocator: std.mem.Allocator,
body: Ir.Body,
ir: *const Ir,
width: usize,
slot_count: usize,
slot_ids: []usize,
array_reservations: []bool,
values: []u64,
slots: []u64,
reservations: []u64,

fn isArray(ir: *const Ir, ty: Ir.TypeId) bool {
    const t = ir.getType(ty) orelse return false;
    return t == .array or t == .array_view;
}

fn row(data: []u64, width: usize, index: usize) []u64 {
    return data[index * width ..][0..width];
}

fn merge(dst: []u64, src: []const u64) bool {
    var changed = false;
    for (dst, src) |*d, s| {
        const next = d.* | s;
        changed = changed or next != d.*;
        d.* = next;
    }
    return changed;
}

fn unknown(bits: []u64) bool {
    const old = bits[0];
    bits[0] |= 1;
    return old != bits[0];
}

// Bit zero is TOP (including recovery); bit one is an incoming handle.
// Incoming handles can alias each other, but not this activation's fresh sites.
fn external(bits: []u64) bool {
    const old = bits[0];
    bits[0] |= 2;
    return old != bits[0];
}

fn fresh(op: Ir.Operation) bool {
    return switch (op) {
        .array_literal, .array_clone, .value_clone, .array_slice, .array_append, .string_to_bytes => true,
        else => false,
    };
}

fn allocRows(allocator: std.mem.Allocator, rows: usize, width: usize) ![]u64 {
    const size = std.math.mul(usize, rows, width) catch return error.OutOfMemory;
    const result = try allocator.alloc(u64, size);
    @memset(result, 0);
    return result;
}

pub fn init(allocator: std.mem.Allocator, ir: *const Ir, body: Ir.Body, edges: []const [2]usize) !ArrayAliases {
    const n = body.instructions.len;
    std.debug.assert(edges.len == n);
    const slot_ids = try allocator.alloc(usize, n);
    errdefer allocator.free(slot_ids);
    @memset(slot_ids, n);
    const array_reservations = try allocator.alloc(bool, n);
    errdefer allocator.free(array_reservations);
    @memset(array_reservations, false);
    const escaping = try allocator.alloc(bool, n);
    defer allocator.free(escaping);
    @memset(escaping, false);
    var slot_count: usize = 0;
    var fresh_count: usize = 0;
    for (body.instructions, 0..) |instruction, i| {
        if (isArray(ir, instruction.ty)) {
            switch (instruction.op) {
                .local_slot, .global_slot, .capture_cell => {
                    slot_ids[i] = slot_count;
                    slot_count += 1;
                },
                else => {},
            }
            if (fresh(instruction.op)) fresh_count += 1;
        }
        escaping[i] = instruction.boxed or instruction.op == .global_slot or instruction.op == .capture_cell;
        if (instruction.op == .array_loan) {
            const source = @backingInt(instruction.op.array_loan.array);
            array_reservations[i] = source < n and isArray(ir, body.instructions[source].ty);
        }
        if (instruction.op == .array_view_slice or (instruction.op == .parameter and ir.getType(instruction.ty).? == .array_view)) array_reservations[i] = true;
    }
    for (body.instructions) |instruction| {
        switch (instruction.op) {
            .borrow_start => |start| {
                const reservation = @backingInt(start.reservation);
                if (reservation >= n or body.instructions[reservation].op != .borrow_reserve) continue;
                const owner = @backingInt(body.instructions[reservation].op.borrow_reserve);
                if (owner >= n) continue;
                if (start.index != null) {
                    if (isArray(ir, body.instructions[owner].ty)) array_reservations[reservation] = true;
                } else {
                    // A reference to the binding can rebind it, unlike an element loan.
                    escaping[owner] = true;
                }
            },
            .closure_init => |closure| for (closure.captures) |capture| {
                const owner = @backingInt(capture);
                if (owner < n and Ir.isSlot(body.instructions[owner])) escaping[owner] = true;
            },
            else => {},
        }
    }
    // After classification, keep escape flags indexed by compact slot number.
    // Slot instruction indices are increasing, so this compaction is in-place.
    for (slot_ids, 0..) |slot, owner| {
        if (slot != n) escaping[slot] = escaping[owner];
    }
    const bits = std.math.add(usize, fresh_count, 65) catch return error.OutOfMemory;
    const width = bits / 64;
    const values = try allocRows(allocator, n, width);
    errdefer allocator.free(values);
    const slot_rows = std.math.mul(usize, n, slot_count) catch return error.OutOfMemory;
    const slots = try allocRows(allocator, slot_rows, width);
    errdefer allocator.free(slots);
    const reservations = try allocRows(allocator, n, width);
    errdefer allocator.free(reservations);
    const reachable = try allocator.alloc(bool, n);
    defer allocator.free(reachable);
    @memset(reachable, false);
    if (n != 0) reachable[0] = true;

    var changed = true;
    while (changed) {
        changed = false;
        var site: usize = 2;
        for (body.instructions, 0..) |instruction, i| {
            const array = isArray(ir, instruction.ty);
            const site_here = array and fresh(instruction.op);
            const current_site = site;
            if (site_here) site += 1;
            if (!reachable[i]) continue;
            const value = row(values, width, i);
            if (array) {
                if (site_here) {
                    const mask = @as(u64, 1) << @intCast(current_site % 64);
                    const word = &value[current_site / 64];
                    if (word.* & mask == 0) {
                        word.* |= mask;
                        changed = true;
                    }
                } else switch (instruction.op) {
                    .local_slot, .global_slot, .capture_cell => {},
                    .parameter, .capture_value => changed = external(value) or changed,
                    .array_readonly => |v| changed = merge(value, row(values, width, @backingInt(v))) or changed,
                    .array_view_slice => |slice| changed = merge(value, row(values, width, @backingInt(slice.base))) or changed,
                    .local_load => |s| {
                        const owner = @backingInt(s);
                        if (owner >= n or slot_ids[owner] == n or body.instructions[owner].op != .local_slot)
                            changed = unknown(value) or changed
                        else
                            changed = merge(value, row(slots, width, i * slot_count + slot_ids[owner])) or changed;
                    },
                    .branch => |b| {
                        changed = merge(value, row(values, width, @backingInt(b.then_value))) or changed;
                        if (b.else_value) |v| changed = merge(value, row(values, width, @backingInt(v))) or changed;
                    },
                    .loop => |loop| {
                        if (loop.else_value) |v| changed = merge(value, row(values, width, @backingInt(v))) or changed;
                        for (body.instructions[0..i], 0..) |candidate, at| {
                            if (candidate.op != .loop_break or Ir.enclosingLoop(body, at) != i) continue;
                            if (candidate.op.loop_break) |v| changed = merge(value, row(values, width, @backingInt(v))) or changed;
                        }
                    },
                    // array_set may forward its input under the shared-object migration.
                    .array_set => |s| changed = merge(value, row(values, width, @backingInt(s.array))) or changed,
                    else => changed = unknown(value) or changed,
                }
            }
            if (array_reservations[i]) {
                const target = row(reservations, width, i);
                if (instruction.op == .array_loan) {
                    changed = merge(target, row(values, width, @backingInt(instruction.op.array_loan.array))) or changed;
                } else if (instruction.op == .array_view_slice or instruction.op == .parameter) {
                    changed = merge(target, value) or changed;
                } else {
                    const owner = @backingInt(instruction.op.borrow_reserve);
                    if (slot_ids[owner] == n or body.instructions[owner].op != .local_slot)
                        changed = unknown(target) or changed
                    else
                        changed = merge(target, row(slots, width, i * slot_count + slot_ids[owner])) or changed;
                }
            }
            for (edges[i]) |next| {
                if (next >= n) continue;
                if (!reachable[next]) {
                    reachable[next] = true;
                    changed = true;
                }
                for (0..slot_count) |slot| {
                    const dest = row(slots, width, next * slot_count + slot);
                    var definition: ?Ir.ValueId = null;
                    if (instruction.op == .local_slot and slot_ids[i] == slot) definition = instruction.op.local_slot;
                    if (instruction.op == .local_store) {
                        const target = @backingInt(instruction.op.local_store.slot);
                        if (target < n and slot_ids[target] == slot) definition = instruction.op.local_store.value;
                    }
                    if (definition) |v| {
                        changed = merge(dest, row(values, width, @backingInt(v))) or changed;
                    } else {
                        changed = merge(dest, row(slots, width, i * slot_count + slot)) or changed;
                        // Calls or stores through references can rebind a handle via an alias.
                        if (switch (instruction.op) {
                            .call, .borrow_store, .binary, .extremum, .array_contains, .to_string, .print => true,
                            else => false,
                        }) {
                            if (escaping[slot]) changed = unknown(dest) or changed;
                        }
                    }
                }
            }
        }
    }
    return .{ .allocator = allocator, .body = body, .ir = ir, .width = width, .slot_count = slot_count, .slot_ids = slot_ids, .array_reservations = array_reservations, .values = values, .slots = slots, .reservations = reservations };
}

pub fn deinit(self: *ArrayAliases) void {
    self.allocator.free(self.slot_ids);
    self.allocator.free(self.array_reservations);
    self.allocator.free(self.values);
    self.allocator.free(self.slots);
    self.allocator.free(self.reservations);
    self.* = undefined;
}

fn mayAlias(a: []const u64, b: []const u64) bool {
    // Empty sets are not a proof of independence (e.g. unreachable or malformed IR).
    var any_a = false;
    var any_b = false;
    if ((a[0] | b[0]) & 1 != 0) return true;
    for (a, b) |x, y| {
        if (x & y != 0) return true;
        any_a = any_a or x != 0;
        any_b = any_b or y != 0;
    }
    return !any_a or !any_b;
}

pub fn isArrayReservation(self: *const ArrayAliases, reservation: usize) bool {
    return reservation < self.array_reservations.len and self.array_reservations[reservation];
}

/// The outer capability is irrelevant to identity; nested element types are invariant.
pub fn reservationArrayType(self: *const ArrayAliases, reservation: usize) ?Ir.TypeId {
    if (!self.isArrayReservation(reservation)) return null;
    const op = self.body.instructions[reservation].op;
    const source: Ir.ValueId = switch (op) {
        .array_loan => |loan| loan.array,
        .array_view_slice, .parameter => @fromBackingInt(@intCast(reservation)),
        .borrow_reserve => |owner| owner,
        else => return null,
    };
    return self.body.instructions[@backingInt(source)].ty;
}

fn compatible(self: *const ArrayAliases, reservation: usize, access: Ir.TypeId) bool {
    const reserved = self.reservationArrayType(reservation) orelse return true;
    const a = self.ir.getType(reserved) orelse return true;
    const b = self.ir.getType(access) orelse return true;
    const child_a = switch (a) {
        .array => |array| array.child,
        .array_view => |child| child,
        else => return false,
    };
    const child_b = switch (b) {
        .array => |array| array.child,
        .array_view => |child| child,
        else => return false,
    };
    return child_a == child_b;
}

pub fn slotsMayAlias(self: *const ArrayAliases, reservation: usize, access_instruction: usize, slot: Ir.ValueId) bool {
    const index = @backingInt(slot);
    if (!self.isArrayReservation(reservation) or access_instruction >= self.body.instructions.len or index >= self.slot_ids.len) return true;
    if (!self.compatible(reservation, self.body.instructions[index].ty)) return false;
    if (self.slot_ids[index] == self.body.instructions.len or self.body.instructions[index].op != .local_slot) return true;
    return mayAlias(row(self.reservations, self.width, reservation), row(self.slots, self.width, access_instruction * self.slot_count + self.slot_ids[index]));
}

pub fn valueMayAlias(self: *const ArrayAliases, reservation: usize, value: Ir.ValueId) bool {
    const index = @backingInt(value);
    if (!self.isArrayReservation(reservation) or index >= self.body.instructions.len) return true;
    if (!self.compatible(reservation, self.body.instructions[index].ty)) return false;
    return mayAlias(row(self.reservations, self.width, reservation), row(self.values, self.width, index));
}

fn id(n: u32) Ir.ValueId {
    return @fromBackingInt(n);
}

fn testAnalysis(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const int = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = int } });
    const unit = try ir.internType(.void);
    const zero = try ir.internConstant(.{ .ty = int, .value = .{ .signed_integer = 0 } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const code = [_]Ir.Instruction{
        .{ .ty = array, .span = span, .op = .{ .array_literal = &.{} } }, // 0
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(0) } }, // 1
        .{ .ty = array, .span = span, .op = .{ .array_readonly = id(0) } }, // 2
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(2) } }, // 3
        .{ .ty = unit, .span = span, .op = .{ .borrow_reserve = id(1) } }, // 4
        .{ .ty = array, .span = span, .op = .{ .value_clone = id(0) } }, // 5
        .{ .ty = array, .span = span, .op = .{ .local_store = .{ .slot = id(3), .value = id(5) } } }, // 6
        .{ .ty = array, .span = span, .op = .{ .local_load = id(3) } }, // 7
        .{ .ty = array, .span = span, .op = .{ .parameter = 0 } }, // 8
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(8) } }, // 9
        .{ .ty = array, .span = span, .op = .{ .array_clone = id(0) } }, // 10
        .{ .ty = int, .span = span, .op = .{ .constant = zero } }, // 11
        .{ .ty = unit, .span = span, .op = .{ .borrow_start = .{ .reservation = id(4), .index = id(11) } } }, // 12
    };
    const body: Ir.Body = .{ .instructions = &code, .result = id(10) };
    var edges: [code.len][2]usize = undefined;
    for (&edges, 0..) |*edge, i| edge.* = .{ i + 1, code.len };
    var analysis = try init(allocator, &ir, body, &edges);
    defer analysis.deinit();
    try std.testing.expect(analysis.isArrayReservation(4));
    try std.testing.expect(!analysis.isArrayReservation(0));
    try std.testing.expect(analysis.valueMayAlias(4, id(2)));
    try std.testing.expect(analysis.slotsMayAlias(4, 6, id(3)));
    try std.testing.expect(!analysis.slotsMayAlias(4, 7, id(3)));
    try std.testing.expect(!analysis.valueMayAlias(4, id(5)));
    try std.testing.expect(!analysis.valueMayAlias(4, id(10)));
    try std.testing.expect(!analysis.slotsMayAlias(4, 10, id(9)));

    // Skip the store on one branch; then add a backedge to exercise convergence.
    edges[5] = .{ 6, 7 };
    edges[7] = .{ 8, 6 };
    var joined = try init(allocator, &ir, body, &edges);
    defer joined.deinit();
    try std.testing.expect(joined.slotsMayAlias(4, 7, id(3)));
}

test "distinct array parameters may alias and owner rebinding preserves snapshot" {
    const allocator = std.testing.allocator;
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const int = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = int } });
    const unit = try ir.internType(.void);
    const zero = try ir.internConstant(.{ .ty = int, .value = .{ .signed_integer = 0 } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const code = [_]Ir.Instruction{
        .{ .ty = array, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = array, .span = span, .op = .{ .parameter = 1 } },
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(0) } },
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(1) } },
        .{ .ty = unit, .span = span, .op = .{ .borrow_reserve = id(2) } },
        .{ .ty = array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = array, .span = span, .op = .{ .local_store = .{ .slot = id(2), .value = id(5) } } },
        .{ .ty = array, .span = span, .op = .{ .local_load = id(3) } },
        .{ .ty = int, .span = span, .op = .{ .constant = zero } },
        .{ .ty = unit, .span = span, .op = .{ .borrow_start = .{ .reservation = id(4), .index = id(8) } } },
    };
    var edges: [code.len][2]usize = undefined;
    for (&edges, 0..) |*edge, i| edge.* = .{ i + 1, code.len };
    var analysis = try init(allocator, &ir, .{ .instructions = &code, .result = id(7) }, &edges);
    defer analysis.deinit();
    try std.testing.expect(analysis.slotsMayAlias(4, 7, id(3)));
    try std.testing.expect(analysis.valueMayAlias(4, id(1)));
    // Incoming handles cannot denote an object allocated by this activation.
    try std.testing.expect(!analysis.valueMayAlias(4, id(5)));
}

test "array identity snapshots, rebinding, joins and unknowns" {
    try testAnalysis(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testAnalysis, .{});
}

fn ins(ty: Ir.TypeId, op: Ir.Operation) Ir.Instruction {
    return .{ .ty = ty, .span = .{ .start = 0, .end = 0 }, .op = op };
}

fn testLogicalSnapshots(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const int = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = int } });
    const readonly = try ir.internType(.{ .array = .{ .child = int, .mutable = false } });
    const zero = try ir.internConstant(.{ .ty = int, .value = .{ .signed_integer = 0 } });
    const code = [_]Ir.Instruction{
        ins(array, .{ .parameter = 0 }), // 0
        ins(array, .{ .capture_value = 0 }), // 1
        ins(array, .{ .local_slot = id(0) }), // 2
        ins(array, .{ .local_load = id(2) }), // 3
        ins(readonly, .{ .array_readonly = id(3) }), // 4
        ins(unit, .{ .array_loan = .{ .array = id(4), .mutable = false } }), // 5
        ins(array, .{ .array_literal = &.{} }), // 6
        ins(array, .{ .local_slot = id(6) }), // 7: private builder
        ins(unit, .{ .array_loan = .{ .array = id(6), .mutable = true } }), // 8
        ins(int, .{ .constant = zero }), // 9
        ins(int, .{ .binary = .{ .op = .add, .lhs = id(9), .rhs = id(9) } }), // 10
        ins(unit, .{ .print = .{ .args = &.{id(10)}, .newline = true } }), // 11
        ins(array, .{ .call = .{ .callee = id(9), .args = &.{} } }), // 12: TOP
        ins(array, .{ .local_load = id(7) }), // 13
        ins(unit, .{ .local_store = .{ .slot = id(2), .value = id(6) } }), // 14
        ins(array, .{ .local_load = id(2) }), // 15
        ins(unit, .{ .array_loan = .{ .array = id(15), .mutable = true } }), // 16
        ins(array, .{ .global_slot = @fromBackingInt(0) }), // 17
        ins(array, .{ .local_load = id(17) }), // 18
        ins(array, .{ .capture_cell = 0 }), // 19
        ins(array, .{ .local_load = id(19) }), // 20
        ins(array, .{ .field_read = .{ .base = id(0), .index = 0 } }), // 21
        ins(array, .{ .array_index = .{ .array = id(0), .index = id(9) } }), // 22
        ins(array, .{ .array_set = .{ .array = id(6), .index = id(9), .value = id(9) } }), // 23
        ins(array, .{ .local_slot = id(6) }), // 24: referenced binding
        ins(unit, .{ .borrow_reserve = id(24) }), // 25
        ins(unit, .{ .borrow_start = .{ .reservation = id(25), .index = null } }), // 26
        ins(unit, .{ .call = .{ .callee = id(9), .args = &.{} } }), // 27
        ins(array, .{ .local_load = id(24) }), // 28
        ins(unit, .{ .borrow_reserve = id(7) }), // 29
        ins(unit, .{ .borrow_start = .{ .reservation = id(29), .index = id(9) } }), // 30
        ins(array, .{ .array_clone = id(6) }), // 31
        ins(array, .{ .value_clone = id(6) }), // 32
        ins(array, .{ .array_slice = .{ .base = id(6), .start = null, .end = null } }), // 33
        ins(array, .{ .array_append = .{ .lhs = id(6), .rhs = id(6) } }), // 34
        ins(unit, .{ .loan_use = id(5) }), // 35
        ins(unit, .{ .loan_use = id(8) }), // 36
        ins(unit, .{ .array_loan = .{ .array = id(18), .mutable = true } }), // 37
        .{ .ty = array, .span = .{ .start = 0, .end = 0 }, .op = .{ .local_slot = id(6) }, .boxed = true }, // 38
        ins(unit, .{ .call = .{ .callee = id(9), .args = &.{} } }), // 39
        ins(array, .{ .local_load = id(38) }), // 40
        ins(unit, .{ .borrow_store = .{ .borrow = id(26), .value = id(6), .path = &.{} } }), // 41
        ins(array, .{ .local_load = id(24) }), // 42
        ins(array, .{ .local_load = id(7) }), // 43
    };
    var edges: [code.len][2]usize = undefined;
    for (&edges, 0..) |*edge, i| edge.* = .{ i + 1, code.len };
    const body: Ir.Body = .{ .instructions = &code, .result = id(43) };
    var analysis = try init(allocator, &ir, body, &edges);
    defer analysis.deinit();
    try std.testing.expect(analysis.isArrayReservation(5));
    try std.testing.expect(analysis.isArrayReservation(8));
    try std.testing.expect(analysis.isArrayReservation(29));
    try std.testing.expect(!analysis.isArrayReservation(25));
    try std.testing.expect(!analysis.isArrayReservation(26));
    try std.testing.expect(!analysis.isArrayReservation(35));
    try std.testing.expectEqual(readonly, analysis.reservationArrayType(5).?);
    try std.testing.expect(analysis.valueMayAlias(5, id(1)));
    for ([_]u32{ 6, 13, 15, 23, 31, 32, 33, 34, 43 }) |value|
        try std.testing.expect(!analysis.valueMayAlias(5, id(value)));
    try std.testing.expect(!analysis.slotsMayAlias(5, 13, id(7)));
    try std.testing.expect(analysis.slotsMayAlias(5, 14, id(2)));
    try std.testing.expect(!analysis.slotsMayAlias(5, 15, id(2)));
    for ([_]u32{ 12, 18, 20, 21, 22, 28, 40, 42 }) |value| {
        try std.testing.expect(analysis.valueMayAlias(5, id(value)));
        try std.testing.expect(analysis.valueMayAlias(8, id(value)));
    }
    for ([_]u32{ 6, 13, 15, 23, 43 }) |value| {
        try std.testing.expect(analysis.valueMayAlias(8, id(value)));
        try std.testing.expect(analysis.valueMayAlias(16, id(value)));
        try std.testing.expect(analysis.valueMayAlias(29, id(value)));
    }
    try std.testing.expect(!analysis.valueMayAlias(16, id(0)));
    try std.testing.expect(analysis.valueMayAlias(37, id(6)));
    try std.testing.expect(analysis.valueMayAlias(37, id(0)));
    for ([_]u32{ 31, 32, 33, 34 }) |value|
        try std.testing.expect(!analysis.valueMayAlias(8, id(value)));

    // A static join retains both incoming and fresh identities. Reexecuting a
    // fresh site is deliberately not a proof of different dynamic objects.
    edges[13] = .{ 14, 15 };
    edges[36] = .{ 37, 6 };
    var joined = try init(allocator, &ir, body, &edges);
    defer joined.deinit();
    try std.testing.expect(joined.slotsMayAlias(5, 15, id(2)));
    try std.testing.expect(joined.valueMayAlias(16, id(0)));
    try std.testing.expect(joined.valueMayAlias(16, id(6)));
    try std.testing.expect(joined.valueMayAlias(8, id(13)));
    // The original load and readonly view do not follow subsequent rebinding.
    try std.testing.expect(!joined.valueMayAlias(5, id(6)));
}

test "logical array loans snapshot readonly sources and preserve private builders" {
    try testLogicalSnapshots(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testLogicalSnapshots, .{});
}

fn testChildTypes(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const int = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const boolean = try ir.internType(.boolean);
    const array = try ir.internType(.{ .array = .{ .child = int } });
    const readonly = try ir.internType(.{ .array = .{ .child = int, .mutable = false } });
    const bool_array = try ir.internType(.{ .array = .{ .child = boolean } });
    const nested = try ir.internType(.{ .array = .{ .child = array } });
    const outer_readonly = try ir.internType(.{ .array = .{ .child = array, .mutable = false } });
    const inner_readonly = try ir.internType(.{ .array = .{ .child = readonly } });
    const types = [_]Ir.TypeId{ array, readonly, bool_array, nested, outer_readonly, inner_readonly };
    const zero = try ir.internConstant(.{ .ty = int, .value = .{ .signed_integer = 0 } });
    for (types) |reserved_type| {
        var code: [7 + types.len * 2]Ir.Instruction = undefined;
        code[0] = ins(reserved_type, .{ .global_slot = @fromBackingInt(0) });
        code[1] = ins(reserved_type, .{ .local_load = id(0) });
        code[2] = ins(unit, .{ .array_loan = .{ .array = id(1), .mutable = false } });
        code[3] = ins(unit, .{ .borrow_reserve = id(0) });
        code[4] = ins(int, .{ .constant = zero });
        code[5] = ins(unit, .{ .borrow_start = .{ .reservation = id(3), .index = id(4), .mutable = false } });
        for (types, 0..) |ty, i| {
            code[6 + i * 2] = ins(ty, .{ .call = .{ .callee = id(4), .args = &.{} } });
            code[7 + i * 2] = ins(ty, .{ .local_slot = id(@intCast(6 + i * 2)) });
        }
        code[code.len - 1] = ins(unit, .{ .loan_use = id(2) });
        var edges: [code.len][2]usize = undefined;
        for (&edges, 0..) |*edge, i| edge.* = .{ i + 1, code.len };
        var analysis = try init(allocator, &ir, .{ .instructions = &code, .result = id(code.len - 2) }, &edges);
        defer analysis.deinit();
        for ([_]usize{ 2, 3 }) |reservation| {
            try std.testing.expect(analysis.isArrayReservation(reservation));
            try std.testing.expect(!analysis.valueMayAlias(reservation, id(4)));
            for (types, 0..) |ty, i| {
                const expected = ir.getType(reserved_type).?.array.child == ir.getType(ty).?.array.child;
                const value: u32 = @intCast(6 + i * 2);
                try std.testing.expectEqual(expected, analysis.valueMayAlias(reservation, id(value)));
                // Query at the next instruction, after initialization of the slot.
                try std.testing.expectEqual(expected, analysis.slotsMayAlias(reservation, 8 + i * 2, id(value + 1)));
            }
        }
    }
}

test "array reservation child types exclude impossible aliases even for TOP" {
    try testChildTypes(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testChildTypes, .{});
}
