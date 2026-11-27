//! Object permissions for shared-array traversals. Logical loans have no runtime
//! capability: condition-entry uses keep them live across body and backedges.
const std = @import("std");
const Ir = @import("Ir.zig");
const ArrayAliases = @import("ArrayAliases.zig");
const CallEffects = @import("CallEffects.zig");

pub fn check(allocator: std.mem.Allocator, body: Ir.Body, edges: []const [2]usize, ir: *const Ir, aliases: *const ArrayAliases, effects: *const CallEffects) Ir.VerifyError!?Ir.BorrowConflict {
    var has_loans = false;
    for (body.instructions) |instruction| if (instruction.op == .array_loan) {
        has_loans = true;
        break;
    };
    if (!has_loans) return null;
    const n = body.instructions.len;
    const live = try allocator.alloc(bool, n + 1);
    defer allocator.free(live);
    const active = try allocator.alloc(bool, n + 1);
    defer allocator.free(active);
    for (body.instructions, 0..) |definition, origin| {
        if (definition.op != .array_loan) continue;
        @memset(live, false);
        @memset(active, false);
        var changed = true;
        while (changed) {
            changed = false;
            var i = n;
            while (i > 0) {
                i -= 1;
                // A loop-local declaration denotes a new dynamic loan.
                if (i == origin) continue;
                const op = body.instructions[i].op;
                const use = op == .loan_use and @backingInt(op.loan_use) == origin;
                if (!live[i] and (use or live[edges[i][0]] or live[edges[i][1]])) {
                    live[i] = true;
                    changed = true;
                }
            }
        }
        for (edges[origin]) |next| active[next] = true;
        changed = true;
        while (changed) {
            changed = false;
            for (edges, 0..) |edge, i| {
                if (!active[i] or i == origin) continue;
                for (edge) |next| if (!active[next]) {
                    active[next] = true;
                    changed = true;
                };
            }
        }
        for (body.instructions, 0..) |instruction, i| {
            if (i == origin or !active[i] or !live[i]) continue;
            if (try conflicts(body, origin, i, ir, aliases, effects))
                return .{ .access = instruction.span, .origin = definition.span };
        }
    }
    return null;
}

// Resolve only immutable capability forwarding, never an arbitrary current slot
// target. Dynamic/rebound references must not acquire compiler authorization.
fn forwarded(body: Ir.Body, borrow: Ir.ValueId) Ir.ValueId {
    var value = borrow;
    var remaining = body.instructions.len;
    while (remaining > 0) : (remaining -= 1) {
        const index = @backingInt(value);
        if (index >= body.instructions.len) return value;
        switch (body.instructions[index].op) {
            .reference_argument => |arg| value = arg.borrow,
            else => return value,
        }
    }
    return value;
}

fn authorized(body: Ir.Body, borrow: Ir.ValueId, before: usize, parent: usize) Ir.VerifyError!bool {
    const value = forwarded(body, borrow);
    const start = raw(body, value) orelse return false;
    if (body.instructions[@backingInt(start)].op.borrow_start.iteration == null) return false;
    const loan = try Ir.iterationLoan(body, value, before);
    return loan != null and @backingInt(loan.?) == parent;
}

fn raw(body: Ir.Body, borrow: Ir.ValueId) ?Ir.ValueId {
    var value = forwarded(body, borrow);
    var remaining = body.instructions.len;
    while (remaining > 0) : (remaining -= 1) {
        if (@backingInt(value) >= body.instructions.len) return null;
        switch (body.instructions[@backingInt(value)].op) {
            .borrow_start => return value,
            .reference_load => |slot| value = slot,
            .reference_slot => |initial| value = initial,
            else => return null,
        }
    }
    return null;
}

fn borrowTouches(body: Ir.Body, origin: usize, borrow: Ir.ValueId, ir: *const Ir, aliases: *const ArrayAliases, effects: *const CallEffects) bool {
    if (raw(body, borrow)) |start| {
        const reservation = body.instructions[@backingInt(start)].op.borrow_start.reservation;
        const owner = body.instructions[@backingInt(reservation)].op.borrow_reserve;
        const ty = body.instructions[@backingInt(owner)].ty;
        if (ir.getType(ty).? != .array) return effects.containsArray(ty);
        return aliases.slotsMayAlias(origin, @backingInt(reservation), owner);
    }
    const op = body.instructions[@backingInt(forwarded(body, borrow))].op;
    return op == .reference_parameter and effects.containsArray(op.reference_parameter.ty);
}

fn arrayValue(body: Ir.Body, origin: usize, value: Ir.ValueId, ir: *const Ir, aliases: *const ArrayAliases, effects: *const CallEffects) bool {
    const ty = body.instructions[@backingInt(value)].ty;
    const t = ir.getType(ty) orelse return true;
    if (t == .array) return aliases.valueMayAlias(origin, value);
    // Aggregate identity is not modeled by the outer-array analysis.
    return effects.containsArray(ty);
}

fn clearSlot(body: Ir.Body, origin: usize, access: usize, slot: Ir.ValueId, path: []const u32, ir: *const Ir, aliases: *const ArrayAliases, effects: *const CallEffects) bool {
    var ty = body.instructions[@backingInt(slot)].ty;
    if (path.len == 0 and ir.getType(ty).? == .array)
        return aliases.slotsMayAlias(origin, access, slot);
    for (path) |field| {
        const t = ir.getType(ty) orelse return true;
        if (t != .record or field >= t.record.fields.len) return effects.containsArray(ty);
        ty = t.record.fields[field].ty;
    }
    return effects.containsArray(ty);
}

// These operations are compiler-generated traversal setup, not user reads.
// Exact SSA identity ties permission to this parent, never to an alias.
fn metadataSource(op: Ir.Operation, source: Ir.ValueId) bool {
    return switch (op) {
        .iteration_len => |array| array == source,
        .iteration_equal_length => |pair| pair.lhs == source or pair.rhs == source,
        else => false,
    };
}

pub fn reservationSetup(body: Ir.Body, reservation: usize, access: usize, value: Ir.ValueId) bool {
    const op = body.instructions[access].op;
    if (op != .array_loan and !metadataSource(op, value)) return false;
    var found = false;
    for (body.instructions, 0..) |instruction, i| {
        if (instruction.op != .borrow_start or @backingInt(instruction.op.borrow_start.reservation) != reservation) continue;
        const parent = Ir.iterationLoan(body, @fromBackingInt(@intCast(i)), i + 1) catch return false;
        const loan = parent orelse return false;
        const source = body.instructions[@backingInt(loan)].op.array_loan.array;
        if (value != source) return false;
        // Zip setup may reserve the child before declaring its parent.
        if (access != @backingInt(loan) and !metadataSource(body.instructions[access].op, source)) return false;
        found = true;
    }
    return found;
}

fn conflicts(body: Ir.Body, origin: usize, access: usize, ir: *const Ir, aliases: *const ArrayAliases, effects: *const CallEffects) Ir.VerifyError!bool {
    const exclusive = body.instructions[origin].op.array_loan.mutable;
    const op = body.instructions[access].op;
    if (effects.mayInvokeUserCode(body, access))
        return !(if (exclusive) effects.arrayLoanSafeFor(body, access, body.instructions[origin].op.array_loan.array) else effects.arrayReadLoanSafeFor(body, access, body.instructions[origin].op.array_loan.array));
    switch (op) {
        .loan_use => return false,
        .array_loan => |loan| return (exclusive or loan.mutable) and aliases.valueMayAlias(origin, loan.array),
        .borrow_reserve => |owner| {
            const ty = body.instructions[@backingInt(owner)].ty;
            if (ir.getType(ty).? != .array) return effects.containsArray(ty);
            if (!aliases.slotsMayAlias(origin, access, owner)) return false;
            var found = false;
            for (body.instructions, 0..) |instruction, i| {
                if (instruction.op != .borrow_start or @backingInt(instruction.op.borrow_start.reservation) != access) continue;
                const start = instruction.op.borrow_start;
                found = true;
                // Whole-handle reservations don't access the element object.
                if (start.index == null) continue;
                if (try authorized(body, @fromBackingInt(@intCast(i)), i + 1, origin)) continue;
                if (exclusive or start.mutable) return true;
            }
            // Missing activation metadata is not a permission proof.
            return !found;
        },
        .borrow_start => |start| {
            if (try authorized(body, @fromBackingInt(@intCast(access)), access + 1, origin)) return false;
            return start.index != null and (exclusive or start.mutable) and borrowTouches(body, origin, @fromBackingInt(@intCast(access)), ir, aliases, effects);
        },
        .borrow_read => |borrow| {
            if (!exclusive or try authorized(body, borrow, access, origin)) return false;
            return borrowTouches(body, origin, borrow, ir, aliases, effects);
        },
        .borrow_store => |store| {
            if (try authorized(body, store.borrow, access, origin)) return false;
            // Whole-handle assignment replaces storage, not the object.
            if (raw(body, store.borrow)) |start| {
                if (body.instructions[@backingInt(start)].op.borrow_start.index == null) return false;
            }
            return borrowTouches(body, origin, store.borrow, ir, aliases, effects);
        },
        .reference_argument => |arg| {
            if (try authorized(body, arg.borrow, access, origin)) return false;
            if (raw(body, arg.borrow)) |start| {
                // Forwarding handle storage is not an element-object access;
                // the consuming call still needs the appropriate effect proof.
                if (body.instructions[@backingInt(start)].op.borrow_start.index == null) return false;
            }
            const t = ir.getType(arg.ty) orelse return true;
            return (exclusive or t.reference.mutable) and borrowTouches(body, origin, arg.borrow, ir, aliases, effects);
        },
        .array_clear => |clear| return switch (clear.target) {
            .slot => |slot| clearSlot(body, origin, access, slot, clear.path, ir, aliases, effects),
            .borrow => |borrow| if (try authorized(body, borrow, access, origin)) false else borrowTouches(body, origin, borrow, ir, aliases, effects),
        },
        .array_set => |set| return arrayValue(body, origin, set.array, ir, aliases, effects),
        .array_extend => |extend| return arrayValue(body, origin, extend.array, ir, aliases, effects) or
            (exclusive and arrayValue(body, origin, extend.rhs, ir, aliases, effects)),
        // Replacing scalar/handle storage is not an object mutation. The
        // frontend separately protects direct rebinding of a foreach source.
        .local_store, .field_store, .reference_rebind => return false,
        else => {},
    }
    if (!exclusive) return false;
    if (op == .local_load) {
        const slot = op.local_load;
        const ty = body.instructions[@backingInt(slot)].ty;
        if (ir.getType(ty).? == .array) return aliases.slotsMayAlias(origin, access, slot);
        return effects.containsArray(ty);
    }
    const operands: []const Ir.ValueId = switch (op) {
        .field_read, .union_payload => |*v| &.{v.base},
        .array_index => |*v| &.{v.array},
        .array_slice => |*v| &.{v.base},
        .array_len, .iteration_len, .array_clone, .value_clone, .array_readonly, .to_string, .bytes_to_string => |*v| v[0..1],
        .array_append => |*v| &.{ v.lhs, v.rhs },
        .array_contains => |*v| &.{ v.array, v.value },
        .iteration_equal_length => |*v| &.{ v.lhs, v.rhs },
        .binary => |*v| &.{ v.lhs, v.rhs },
        .extremum => |v| v.args,
        .print => |v| v.args,
        .closure_init => |v| v.captures,
        else => &.{},
    };
    for (operands) |value| {
        if (value == body.instructions[origin].op.array_loan.array and metadataSource(op, value)) continue;
        if (arrayValue(body, origin, value, ir, aliases, effects)) return true;
    }
    return false;
}
