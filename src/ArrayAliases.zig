//! Forward may-alias analysis for outer array objects. The caller supplies the
//! same instruction CFG used for reference lifetime analysis.
const std = @import("std");
const Ir = @import("Ir.zig");
const ArrayAliases = @This();

allocator: std.mem.Allocator,
body: Ir.Body,
width: usize,
slot_count: usize,
slot_ids: []usize,
array_reservations: []bool,
values: []u64,
slots: []u64,
reservations: []u64,

fn isArray(ir: *const Ir, ty: Ir.TypeId) bool {
    const t = ir.getType(ty) orelse return false;
    return t == .array;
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

fn fresh(op: Ir.Operation) bool {
    return switch (op) {
        .array_literal, .array_clone, .value_clone, .array_slice, .array_append => true,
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
        if (instruction.op == .borrow_reserve) {
            const owner = @backingInt(instruction.op.borrow_reserve);
            if (owner < n and isArray(ir, body.instructions[owner].ty)) array_reservations[i] = true;
        }
    }
    const bits = std.math.add(usize, fresh_count, 64) catch return error.OutOfMemory;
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
        var site: usize = 1;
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
                    .array_readonly => |v| changed = merge(value, row(values, width, @backingInt(v))) or changed,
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
                    // array_set may forward its input under the shared-object migration.
                    .array_set => |s| changed = merge(value, row(values, width, @backingInt(s.array))) or changed,
                    else => changed = unknown(value) or changed,
                }
            }
            if (array_reservations[i]) {
                const owner = @backingInt(instruction.op.borrow_reserve);
                const target = row(reservations, width, i);
                if (slot_ids[owner] == n or body.instructions[owner].op != .local_slot)
                    changed = unknown(target) or changed
                else
                    changed = merge(target, row(slots, width, i * slot_count + slot_ids[owner])) or changed;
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
                        }) changed = unknown(dest) or changed;
                    }
                }
            }
        }
    }
    return .{ .allocator = allocator, .body = body, .width = width, .slot_count = slot_count, .slot_ids = slot_ids, .array_reservations = array_reservations, .values = values, .slots = slots, .reservations = reservations };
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

pub fn slotsMayAlias(self: *const ArrayAliases, reservation: usize, access_instruction: usize, slot: Ir.ValueId) bool {
    const index = @backingInt(slot);
    if (!self.isArrayReservation(reservation) or access_instruction >= self.body.instructions.len or index >= self.slot_ids.len) return true;
    if (self.slot_ids[index] == self.body.instructions.len or self.body.instructions[index].op != .local_slot) return true;
    return mayAlias(row(self.reservations, self.width, reservation), row(self.slots, self.width, access_instruction * self.slot_count + self.slot_ids[index]));
}

pub fn valueMayAlias(self: *const ArrayAliases, reservation: usize, value: Ir.ValueId) bool {
    const index = @backingInt(value);
    if (!self.isArrayReservation(reservation) or index >= self.body.instructions.len) return true;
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
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const code = [_]Ir.Instruction{
        .{ .ty = array, .span = span, .op = .{ .array_literal = &.{} } }, // 0
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(0) } }, // 1
        .{ .ty = array, .span = span, .op = .{ .array_readonly = id(0) } }, // 2
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(2) } }, // 3
        .{ .ty = int, .span = span, .op = .{ .borrow_reserve = id(1) } }, // 4
        .{ .ty = array, .span = span, .op = .{ .value_clone = id(0) } }, // 5
        .{ .ty = array, .span = span, .op = .{ .local_store = .{ .slot = id(3), .value = id(5) } } }, // 6
        .{ .ty = array, .span = span, .op = .{ .local_load = id(3) } }, // 7
        .{ .ty = array, .span = span, .op = .{ .parameter = 0 } }, // 8
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(8) } }, // 9
        .{ .ty = array, .span = span, .op = .{ .array_clone = id(0) } }, // 10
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
    try std.testing.expect(analysis.slotsMayAlias(4, 10, id(9)));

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
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const code = [_]Ir.Instruction{
        .{ .ty = array, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = array, .span = span, .op = .{ .parameter = 1 } },
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(0) } },
        .{ .ty = array, .span = span, .op = .{ .local_slot = id(1) } },
        .{ .ty = int, .span = span, .op = .{ .borrow_reserve = id(2) } },
        .{ .ty = array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = array, .span = span, .op = .{ .local_store = .{ .slot = id(2), .value = id(5) } } },
        .{ .ty = array, .span = span, .op = .{ .local_load = id(3) } },
    };
    var edges: [code.len][2]usize = undefined;
    for (&edges, 0..) |*edge, i| edge.* = .{ i + 1, code.len };
    var analysis = try init(allocator, &ir, .{ .instructions = &code, .result = id(7) }, &edges);
    defer analysis.deinit();
    try std.testing.expect(analysis.slotsMayAlias(4, 7, id(3)));
    try std.testing.expect(analysis.valueMayAlias(4, id(1)));
    // Unknown at reservation may alias even a fresh site's later value.
    try std.testing.expect(analysis.valueMayAlias(4, id(5)));
}

test "array identity snapshots, rebinding, joins and unknowns" {
    try testAnalysis(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testAnalysis, .{});
}
