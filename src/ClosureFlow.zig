//! Local callable-environment provenance through functions and inline records.
//! Slots have strong updates; loaded SSA values retain their earlier environment.
const std = @import("std");
const Ir = @import("Ir.zig");
const ViewFlow = @import("ViewFlow.zig");
const ControlFlow = @import("ControlFlow.zig");
const TestAllocations = @import("TestAllocations.zig");
const ClosureFlow = @This();

allocator: std.mem.Allocator,
n: usize,
width: usize,
slot_count: usize,
slot_ids: []usize,
origins: []u64,
reaching: []u64,
live: []u64,
reachable: []bool,

fn row(data: []u64, width: usize, i: usize) []u64 {
    return data[i * width ..][0..width];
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
fn set(bits: []u64, i: usize) void {
    bits[i / 64] |= @as(u64, 1) << @intCast(i % 64);
}
fn unset(bits: []u64, i: usize) void {
    bits[i / 64] &= ~(@as(u64, 1) << @intCast(i % 64));
}
fn has(bits: []const u64, i: usize) bool {
    return bits[i / 64] & (@as(u64, 1) << @intCast(i % 64)) != 0;
}
fn allocate(allocator: std.mem.Allocator, rows: usize, width: usize) ![]u64 {
    const data = try allocator.alloc(u64, std.math.mul(usize, rows, width) catch return error.OutOfMemory);
    @memset(data, 0);
    return data;
}
fn callable(ir: *const Ir, body: Ir.Body, value: Ir.ValueId) bool {
    const ty = ir.getType(body.instructions[@backingInt(value)].ty).?;
    return ty == .function or (ty == .record and !ty.record.tagged);
}

/// The body must be structurally verified. Inline records conservatively carry
/// all field origins; borrowed array/union storage and reference carriers remain
/// outside this proof. Member writes may not introduce new borrowed origins.
pub fn init(allocator: std.mem.Allocator, ir: *const Ir, body: Ir.Body, edges: []const [2]usize) !ClosureFlow {
    const n = body.instructions.len;
    const width = (std.math.add(usize, n, 63) catch return error.OutOfMemory) / 64;
    const slot_ids = try allocator.alloc(usize, n);
    errdefer allocator.free(slot_ids);
    @memset(slot_ids, n);
    var slot_count: usize = 0;
    for (body.instructions, 0..) |instruction, i| {
        if (instruction.op == .local_slot and callable(ir, body, @fromBackingInt(@intCast(i)))) {
            slot_ids[i] = slot_count;
            slot_count += 1;
        }
    }
    const origins = try allocate(allocator, n, width);
    errdefer allocator.free(origins);
    const reaching = try allocate(allocator, std.math.mul(usize, n, slot_count) catch return error.OutOfMemory, width);
    errdefer allocator.free(reaching);
    const live = try allocate(allocator, std.math.add(usize, n, 1) catch return error.OutOfMemory, width);
    errdefer allocator.free(live);
    const reachable = try allocator.alloc(bool, n);
    errdefer allocator.free(reachable);
    @memset(reachable, false);
    if (n != 0) reachable[0] = true;
    for (body.instructions, 0..) |instruction, i| {
        if (instruction.op == .closure_init) set(row(origins, width, i), i);
    }
    var changed = true;
    while (changed) {
        changed = false;
        for (body.instructions, 0..) |instruction, i| {
            if (!reachable[i]) continue;
            switch (instruction.op) {
                .closure_init => |closure| for (closure.captures) |value| {
                    if (callable(ir, body, value)) changed = merge(row(origins, width, i), row(origins, width, @backingInt(value))) or changed;
                },
                .record_init => |values| for (values) |value| {
                    if (callable(ir, body, value)) changed = merge(row(origins, width, i), row(origins, width, @backingInt(value))) or changed;
                },
                .field_read => |field| if (callable(ir, body, @fromBackingInt(@intCast(i))) and callable(ir, body, field.base)) {
                    changed = merge(row(origins, width, i), row(origins, width, @backingInt(field.base))) or changed;
                },
                .value_clone => |value| if (callable(ir, body, value)) {
                    changed = merge(row(origins, width, i), row(origins, width, @backingInt(value))) or changed;
                },
                .local_load => |slot| if (slot_ids[@backingInt(slot)] != n) {
                    changed = merge(row(origins, width, i), row(reaching, width, i * slot_count + slot_ids[@backingInt(slot)])) or changed;
                },
                else => {},
            }
            for (edges[i], 0..) |next, edge| {
                if (next >= n) continue;
                if (callable(ir, body, @fromBackingInt(@intCast(next)))) {
                    if (ViewFlow.mergeInput(body, i, next, edge)) |value| {
                        changed = merge(row(origins, width, next), row(origins, width, @backingInt(value))) or changed;
                    }
                }
                if (!reachable[next]) {
                    reachable[next] = true;
                    changed = true;
                }
                for (0..slot_count) |slot| {
                    const definition: ?Ir.ValueId = switch (instruction.op) {
                        .local_slot => |v| if (slot_ids[i] == slot) v else null,
                        .local_store => |store| if (slot_ids[@backingInt(store.slot)] == slot) store.value else null,
                        else => null,
                    };
                    const source = if (definition) |v| row(origins, width, @backingInt(v)) else row(reaching, width, i * slot_count + slot);
                    changed = merge(row(reaching, width, next * slot_count + slot), source) or changed;
                }
            }
        }
    }
    if (callable(ir, body, body.result)) set(row(live, width, n), @backingInt(body.result));
    const scratch = try allocate(allocator, 1, width);
    defer allocator.free(scratch);
    const edge_live = try allocate(allocator, 1, width);
    defer allocator.free(edge_live);
    changed = true;
    while (changed) {
        changed = false;
        var i = n;
        while (i > 0) {
            i -= 1;
            if (!reachable[i]) continue;
            @memset(scratch, 0);
            for (edges[i], 0..) |next, edge| {
                @memcpy(edge_live, row(live, width, next));
                if (next < n and callable(ir, body, @fromBackingInt(@intCast(next)))) {
                    if (ViewFlow.mergeInput(body, i, next, edge)) |value| {
                        unset(edge_live, next);
                        set(edge_live, @backingInt(value));
                    }
                }
                _ = merge(scratch, edge_live);
            }
            const op = body.instructions[i].op;
            if (op != .branch and op != .loop) unset(scratch, i);
            switch (op) {
                .local_slot => |v| if (callable(ir, body, v)) set(scratch, @backingInt(v)),
                .local_load => |slot| if (slot_ids[@backingInt(slot)] != n) set(scratch, @backingInt(slot)),
                .local_store => |store| if (slot_ids[@backingInt(store.slot)] != n) {
                    unset(scratch, @backingInt(store.slot));
                    set(scratch, @backingInt(store.value));
                },
                .closure_init => |closure| for (closure.captures) |value| {
                    if (callable(ir, body, value)) set(scratch, @backingInt(value));
                },
                .record_init => |values| for (values) |value| {
                    if (callable(ir, body, value)) set(scratch, @backingInt(value));
                },
                .field_read => |field| if (callable(ir, body, field.base)) set(scratch, @backingInt(field.base)),
                .value_clone, .to_string => |value| if (callable(ir, body, value)) set(scratch, @backingInt(value)),
                .print => |print| for (print.args) |value| {
                    if (callable(ir, body, value)) set(scratch, @backingInt(value));
                },
                .call => |call| {
                    set(scratch, @backingInt(call.callee));
                    for (call.args) |value| if (callable(ir, body, value)) set(scratch, @backingInt(value));
                },
                .return_value => |value| if (value) |v| if (callable(ir, body, v)) set(scratch, @backingInt(v)),
                else => {},
            }
            changed = merge(row(live, width, i), scratch) or changed;
        }
    }
    return .{ .allocator = allocator, .n = n, .width = width, .slot_count = slot_count, .slot_ids = slot_ids, .origins = origins, .reaching = reaching, .live = live, .reachable = reachable };
}

pub fn deinit(self: *ClosureFlow) void {
    self.allocator.free(self.slot_ids);
    self.allocator.free(self.origins);
    self.allocator.free(self.reaching);
    self.allocator.free(self.live);
    self.allocator.free(self.reachable);
    self.* = undefined;
}

pub fn liveAt(self: *const ClosureFlow, root: usize, instruction: usize) bool {
    if (!self.reachable[instruction]) return false;
    const carriers = row(self.live, self.width, instruction);
    for (0..self.n) |carrier| {
        if (!has(carriers, carrier)) continue;
        const slot = self.slot_ids[carrier];
        const origins = if (slot != self.n) row(self.reaching, self.width, instruction * self.slot_count + slot) else row(self.origins, self.width, carrier);
        if (has(origins, root)) return true;
    }
    return false;
}

pub fn carries(self: *const ClosureFlow, root: usize, value: Ir.ValueId) bool {
    // Raw slots are not ordinary returned values; never approve an ambiguous
    // escape if a caller supplies one in staged metadata.
    if (self.slot_ids[@backingInt(value)] != self.n) return true;
    return has(row(self.origins, self.width, @backingInt(value)), root);
}

fn testSnapshots(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const empty = try ir.internConstant(.{ .ty = unit, .value = .void });
    const signature = try ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const closure = try ir.addFunction("closure", signature, span);
    ir.functions.items[@backingInt(closure)].is_closure = true;
    try ir.publishFunctionBody(closure, &.{.{ .ty = unit, .span = span, .op = .{ .constant = empty } }}, @fromBackingInt(0));
    const main = try ir.addFunction("main", signature, span);
    const code = [_]Ir.Instruction{
        .{ .ty = signature, .span = span, .op = .{ .closure_init = .{ .function = closure, .captures = &.{} } } },
        .{ .ty = signature, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = signature, .span = span, .op = .{ .value_clone = @fromBackingInt(0) } },
        .{ .ty = signature, .span = span, .op = .{ .closure_init = .{ .function = closure, .captures = &.{} } } },
        .{ .ty = signature, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(1), .value = @fromBackingInt(3) } } },
        .{ .ty = signature, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } } },
        .{ .ty = unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(6), .args = &.{} } } },
        .{ .ty = unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(2), .args = &.{} } } },
        .{ .ty = unit, .span = span, .op = .{ .constant = empty } },
    };
    try ir.publishFunctionBody(main, &code, @fromBackingInt(10));
    try ir.verifyStructure();
    const body = ir.getFunction(main).?.body.?;
    const edges = try ControlFlow.build(allocator, body);
    defer allocator.free(edges);
    var flow = try init(allocator, &ir, body, edges);
    defer flow.deinit();
    try std.testing.expect(flow.carries(0, @fromBackingInt(4)));
    try std.testing.expect(!flow.carries(3, @fromBackingInt(4)));
    try std.testing.expect(flow.carries(3, @fromBackingInt(6)));
    try std.testing.expect(flow.liveAt(0, 6) and flow.liveAt(3, 6));
    try std.testing.expect(flow.liveAt(0, 8) and flow.liveAt(3, 8));
    try std.testing.expect(flow.liveAt(0, 9) and !flow.liveAt(3, 9));
    try std.testing.expect(!flow.liveAt(0, 10));
}

test "closure flow retains loaded snapshots and clone loans across rebinding under OOM" {
    try testSnapshots(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSnapshots, .{});
}
