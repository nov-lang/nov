//! IR-derived view provenance and carrier liveness. Slots have strong-update
//! reaching definitions; SSA loads retain snapshots. Formal roots start at entry,
//! independent of where (or how often) parameter instructions materialize them.
const std = @import("std");
const Ir = @import("Ir.zig");
const ViewFlow = @This();

allocator: std.mem.Allocator,
n: usize,
width: usize,
slot_count: usize,
slot_ids: []usize,
roots: []bool,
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
fn isView(ir: *const Ir, body: Ir.Body, value: Ir.ValueId) bool {
    return ir.getType(body.instructions[@backingInt(value)].ty).? == .array_view;
}
fn formal(body: Ir.Body, i: usize) usize {
    const index = body.instructions[i].op.parameter;
    for (body.instructions[0..i], 0..) |instruction, j| {
        if (instruction.op == .parameter and instruction.op.parameter == index) return j;
    }
    return i;
}

// Select the runtime merge input on this particular CFG edge. Empty then
// arms share their predecessor with the branch dispatch, so the edge ordinal
// (not just the predecessor index) is significant.
pub fn mergeInput(body: Ir.Body, from: usize, to: usize, edge: usize) ?Ir.ValueId {
    if (to >= body.instructions.len) return null;
    return switch (body.instructions[to].op) {
        .branch => |b| if (from < b.else_start and
            !(from == b.then_start - 1 and edge == 1)) b.then_value else b.else_value,
        .loop => |l| if (body.instructions[from].op == .loop_break and Ir.enclosingLoop(body, from) == to)
            body.instructions[from].op.loop_break
        else
            l.else_value,
        else => null,
    };
}

pub fn init(allocator: std.mem.Allocator, ir: *const Ir, body: Ir.Body, edges: []const [2]usize) !ViewFlow {
    const n = body.instructions.len;
    const width = (std.math.add(usize, n, 63) catch return error.OutOfMemory) / 64;
    const slot_ids = try allocator.alloc(usize, n);
    errdefer allocator.free(slot_ids);
    @memset(slot_ids, n);
    const roots = try allocator.alloc(bool, n);
    errdefer allocator.free(roots);
    @memset(roots, false);
    var slot_count: usize = 0;
    for (body.instructions, 0..) |instruction, i| {
        if (ir.getType(instruction.ty).? != .array_view) continue;
        switch (instruction.op) {
            .local_slot => {
                slot_ids[i] = slot_count;
                slot_count += 1;
            },
            .parameter => roots[formal(body, i)] = true,
            .array_view_slice => |slice| roots[i] = !isView(ir, body, slice.base),
            else => {},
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
    for (roots, 0..) |root, i| if (root) set(row(origins, width, i), i);
    var changed = true;
    while (changed) {
        changed = false;
        for (body.instructions, 0..) |instruction, i| {
            if (!reachable[i]) continue;
            if (ir.getType(instruction.ty).? == .array_view) switch (instruction.op) {
                .parameter => changed = merge(row(origins, width, i), row(origins, width, formal(body, i))) or changed,
                .array_view_slice => |slice| {
                    if (isView(ir, body, slice.base)) changed = merge(row(origins, width, i), row(origins, width, @backingInt(slice.base))) or changed;
                },
                .local_load => |slot| changed = merge(row(origins, width, i), row(reaching, width, i * slot_count + slot_ids[@backingInt(slot)])) or changed,
                else => {},
            };
            for (edges[i], 0..) |next, edge| {
                if (next >= n) continue;
                if (isView(ir, body, @fromBackingInt(@intCast(next)))) {
                    if (mergeInput(body, i, next, edge)) |value| {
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
                if (next < n and isView(ir, body, @fromBackingInt(@intCast(next)))) {
                    if (mergeInput(body, i, next, edge)) |value| {
                        unset(edge_live, next);
                        // The runtime exit copies this operand even when the
                        // result is ignored; intervening effects must not
                        // invalidate its descriptor before that copy.
                        set(edge_live, @backingInt(value));
                    }
                }
                _ = merge(scratch, edge_live);
            }
            const op = body.instructions[i].op;
            // Merge definitions occur on incoming edges, not at the merge
            // instruction. Ordinary definitions kill only their SSA carrier:
            // aliases in outer slots must survive constructor reexecution.
            if (op != .branch and op != .loop) unset(scratch, i);
            switch (op) {
                .parameter => if (ir.getType(body.instructions[i].ty).? == .array_view) {
                    // This is an entry value, not a new dynamic declaration.
                    set(scratch, formal(body, i));
                },
                .local_slot => |v| if (isView(ir, body, v)) {
                    set(scratch, @backingInt(v));
                },
                .local_store => |store| if (isView(ir, body, store.value)) {
                    unset(scratch, @backingInt(store.slot));
                    set(scratch, @backingInt(store.value));
                },
                .local_load => |slot| if (isView(ir, body, slot)) {
                    set(scratch, @backingInt(slot));
                },
                .array_view_slice => |slice| if (isView(ir, body, slice.base)) {
                    set(scratch, @backingInt(slice.base));
                },
                .array_index => |index| if (isView(ir, body, index.array)) {
                    set(scratch, @backingInt(index.array));
                },
                .array_len, .iteration_len, .value_clone, .to_string, .bytes_to_string => |v| if (isView(ir, body, v)) {
                    set(scratch, @backingInt(v));
                },
                .iteration_equal_length => |pair| {
                    if (isView(ir, body, pair.lhs)) set(scratch, @backingInt(pair.lhs));
                    if (isView(ir, body, pair.rhs)) set(scratch, @backingInt(pair.rhs));
                },
                .array_loan => |loan| if (isView(ir, body, loan.array)) {
                    set(scratch, @backingInt(loan.array));
                },
                .extremum => |extremum| for (extremum.args) |v| {
                    if (isView(ir, body, v)) set(scratch, @backingInt(v));
                },
                .print => |print| for (print.args) |v| {
                    if (isView(ir, body, v)) set(scratch, @backingInt(v));
                },
                .call => |call| for (call.args) |v| {
                    if (isView(ir, body, v)) set(scratch, @backingInt(v));
                },
                else => {},
            }
            changed = merge(row(live, width, i), scratch) or changed;
        }
    }
    return .{ .allocator = allocator, .n = n, .width = width, .slot_count = slot_count, .slot_ids = slot_ids, .roots = roots, .origins = origins, .reaching = reaching, .live = live, .reachable = reachable };
}

pub fn deinit(self: *ViewFlow) void {
    self.allocator.free(self.slot_ids);
    self.allocator.free(self.roots);
    self.allocator.free(self.origins);
    self.allocator.free(self.reaching);
    self.allocator.free(self.live);
    self.allocator.free(self.reachable);
    self.* = undefined;
}

pub fn liveAt(self: *const ViewFlow, root: usize, instruction: usize) bool {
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
