//! Fixed-point, instruction-CFG borrow validity. No source/token ordering is
//! used: regions supply edges, and stores are uses through RHS evaluation.
const std = @import("std");
const Ir = @import("Ir.zig");
const MoveCheck = @import("MoveCheck.zig");
const Ownership = @import("Ownership.zig");
const ArrayAliases = @import("ArrayAliases.zig");
const CallEffects = @import("CallEffects.zig");
const ControlFlow = @import("ControlFlow.zig");
const TraversalLoans = @import("TraversalLoans.zig");
const Module = @import("Module.zig");
const Lowering = @import("Lowering.zig");
const TestAllocations = @import("TestAllocations.zig");

pub fn check(allocator: std.mem.Allocator, body: Ir.Body) Ir.VerifyError!?Ir.BorrowConflict {
    return checkWithIr(allocator, body, null);
}

fn mayCall(body: Ir.Body, instruction: Ir.Instruction, ir: ?*const Ir) bool {
    if (instruction.op == .call) return true;
    if (instruction.op == .extremum) return instruction.op.extremum.comparator != null;
    const metadata = ir orelse return false;
    const operand: Ir.ValueId = switch (instruction.op) {
        .binary => |binary| if (!binary.enum_tag and (binary.op == .eq or binary.op == .ne)) binary.lhs else return false,
        .array_contains => |contains| contains.value,
        else => return false,
    };
    if (@backingInt(operand) >= body.instructions.len) return false;
    return metadata.equalityMayCall(body.instructions[@backingInt(operand)].ty);
}

pub fn checkWithIr(allocator: std.mem.Allocator, body: Ir.Body, ir: ?*const Ir) Ir.VerifyError!?Ir.BorrowConflict {
    return checkInternal(allocator, body, ir, false, null);
}

/// Opt-in shared outer-array checking. Production still uses the copying mode.
/// Readonly loans permit reads and calls proven not to mutate shared arrays.
/// Logical traversal loans protect array objects independently of raw element
/// capabilities. Production permission checking remains unchanged.
pub fn checkSharedArrays(allocator: std.mem.Allocator, body: Ir.Body, ir: *const Ir) Ir.VerifyError!?Ir.BorrowConflict {
    return checkInternal(allocator, body, ir, true, null);
}

/// Reuse a completed whole-program effect snapshot across body checks. Publish
/// all bodies before constructing it; changing IR/types/hooks invalidates it.
pub fn checkSharedArraysWithEffects(allocator: std.mem.Allocator, body: Ir.Body, effects: *const CallEffects) Ir.VerifyError!?Ir.BorrowConflict {
    return checkInternal(allocator, body, effects.ir, true, effects);
}

pub const ProgramConflict = struct { function: Ir.FunctionId, conflict: Ir.BorrowConflict };

/// Check structurally verified IR only after every non-extern body is published.
/// Missing bodies are not evidence of harmless effects. One snapshot serves the
/// complete pass; the result retains source-qualified access/origin spans.
pub fn checkSharedProgram(allocator: std.mem.Allocator, ir: *const Ir) Ir.VerifyError!?ProgramConflict {
    for (ir.functions.items) |function| {
        if (function.body == null and function.extern_name == null) return error.MissingFunctionBody;
    }
    var effects = try CallEffects.init(allocator, ir);
    defer effects.deinit();
    for (ir.functions.items, 0..) |function, i| {
        const body = function.body orelse continue;
        if (try checkSharedArraysWithEffects(allocator, body, &effects)) |conflict|
            return .{ .function = @fromBackingInt(@intCast(i)), .conflict = conflict };
    }
    return null;
}

fn canonicalGlobals(allocator: std.mem.Allocator, body: Ir.Body) Ir.VerifyError!?[]Ir.Instruction {
    var global_borrow = false;
    for (body.instructions) |instruction| {
        if (instruction.op == .borrow_reserve and body.instructions[@backingInt(instruction.op.borrow_reserve)].op == .global_slot) global_borrow = true;
    }
    if (!global_borrow) return null;
    const instructions = try allocator.dupe(Ir.Instruction, body.instructions);
    for (instructions) |*instruction| {
        // Calls can touch hidden global storage just as they can captured cells.
        if (instruction.op == .global_slot) instruction.boxed = true;
        const slot: ?*Ir.ValueId = switch (instruction.op) {
            .local_load, .borrow_reserve => |*slot| slot,
            .local_store => |*store| &store.slot,
            .field_store => |*store| &store.slot,
            .array_clear => |*clear| switch (clear.target) {
                .slot => |*target| target,
                .borrow => null,
            },
            else => null,
        };
        if (slot) |operand| {
            const owner = body.instructions[@backingInt(operand.*)];
            if (owner.op != .global_slot) continue;
            for (body.instructions, 0..) |candidate, i| {
                if (candidate.op == .global_slot and candidate.op.global_slot == owner.op.global_slot) {
                    operand.* = @fromBackingInt(@intCast(i));
                    break;
                }
            }
        }
    }
    return instructions;
}

fn checkInternal(allocator: std.mem.Allocator, source_body: Ir.Body, ir: ?*const Ir, shared_arrays: bool, supplied_effects: ?*const CallEffects) Ir.VerifyError!?Ir.BorrowConflict {
    const globals = try canonicalGlobals(allocator, source_body);
    defer if (globals) |instructions| allocator.free(instructions);
    const body: Ir.Body = if (globals) |instructions| .{ .instructions = instructions, .result = source_body.result } else source_body;
    var effects: ?CallEffects = if (shared_arrays and supplied_effects == null) try CallEffects.init(allocator, ir.?) else null;
    defer if (effects) |*summary| summary.deinit();
    const call_effects: ?*const CallEffects = supplied_effects orelse (if (effects) |*summary| summary else null);
    if (call_effects) |summary| for (body.instructions, 0..) |instruction, i| {
        if (!summary.implicitTraversalSafe(body, i))
            return .{ .access = instruction.span, .origin = instruction.span };
    };
    var has_borrows = false;
    for (body.instructions) |instruction| if (instruction.op == .borrow_reserve or instruction.op == .reference_parameter or
        (shared_arrays and (instruction.op == .array_loan or instruction.op == .array_view_slice or
            (instruction.op == .parameter and ir.?.getType(instruction.ty).? == .array_view))))
    {
        has_borrows = true;
        break;
    };
    if (!has_borrows) return null;
    const n = body.instructions.len;
    const edges = try ControlFlow.build(allocator, body);
    defer allocator.free(edges);
    var aliases: ?ArrayAliases = if (shared_arrays) try ArrayAliases.init(allocator, ir.?, body, edges) else null;
    defer if (aliases) |*analysis| analysis.deinit();
    const analysis: ?*const ArrayAliases = if (aliases) |*a| a else null;
    if (shared_arrays) {
        if (try TraversalLoans.check(allocator, body, edges, ir.?, analysis.?, call_effects.?)) |conflict| return conflict;
    }
    for (body.instructions) |instruction| if (instruction.op == .reference_slot or instruction.op == .reference_parameter or instruction.op == .reference_argument)
        return checkReferences(allocator, body, edges, ir, analysis, call_effects);
    const live = try allocator.alloc(bool, n + 1);
    defer allocator.free(live);
    const active = try allocator.alloc(bool, n + 1);
    defer allocator.free(active);
    for (body.instructions, 0..) |reservation, origin| {
        if (reservation.op != .borrow_reserve) continue;
        @memset(live, false);
        @memset(active, false);
        // Backwards may-liveness, with a fresh declaration killing the previous
        // iteration's capability. Backedges converge without a lexical cutoff.
        var changed = true;
        while (changed) {
            changed = false;
            var i = n;
            while (i > 0) {
                i -= 1;
                if (i == origin) continue;
                const op = body.instructions[i].op;
                const use = switch (op) {
                    .borrow_start => |b| @backingInt(b.reservation) == origin,
                    .borrow_read => |b| @backingInt(body.instructions[@backingInt(b)].op.borrow_start.reservation) == origin,
                    .borrow_store => |b| @backingInt(body.instructions[@backingInt(b.borrow)].op.borrow_start.reservation) == origin,
                    .array_clear => |c| switch (c.target) {
                        .borrow => |b| @backingInt(body.instructions[@backingInt(b)].op.borrow_start.reservation) == origin,
                        .slot => false,
                    },
                    else => false,
                };
                if (!live[i] and (use or live[edges[i][0]] or live[edges[i][1]])) {
                    live[i] = true;
                    changed = true;
                }
            }
        }
        // Forward reachability from the reservation avoids treating accesses
        // before activation (or in mutually exclusive siblings) as conflicts.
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
            const owner = reservation.op.borrow_reserve;
            const mutable = analysis == null or reservationMutable(body, origin);
            if (analysis) |a| {
                if (sharedArrayAccess(a, body, origin, i, ir, call_effects, mutable))
                    return .{ .access = instruction.span, .origin = reservation.span };
            }
            // Environments hide cell accesses from the caller's ordinary operands.
            // Array-only effect summaries do not prove captured scalar cells safe.
            if (mayCall(body, instruction, ir) and body.instructions[@backingInt(owner)].boxed and
                !provenArrayCallSafe(analysis, call_effects, body, origin, i, mutable))
                return .{ .access = instruction.span, .origin = reservation.span };
            if (instruction.op == .closure_init) {
                for (instruction.op.closure_init.captures) |capture| if (capture == owner)
                    return .{ .access = instruction.span, .origin = reservation.span };
            }
            const slot: ?Ir.ValueId = switch (instruction.op) {
                .local_load, .borrow_reserve => |s| s,
                .local_store => |s| s.slot,
                .field_store => |s| s.slot,
                .array_clear => |c| switch (c.target) {
                    .slot => |s| s,
                    .borrow => null,
                },
                else => null,
            };
            if (slot != null and slot.? == reservation.op.borrow_reserve and
                (mutable or accessMutable(body, i, ir.?)))
                return .{ .access = instruction.span, .origin = reservation.span };
        }
    }
    return null;
}

// Compare the object captured at reservation, never the owner's current value.
// SSA operands deliberately use their definition snapshot rather than a slot's
// state at this access (the handle may have been evaluated before the loan).
fn provenArrayCallSafe(aliases: ?*const ArrayAliases, effects: ?*const CallEffects, body: Ir.Body, reservation: usize, access: usize, mutable: bool) bool {
    const analysis = aliases orelse return false;
    const summary = effects orelse return false;
    return analysis.isArrayReservation(reservation) and
        (if (mutable) summary.arrayLoanSafeFor(body, access, body.instructions[reservation].op.borrow_reserve) else summary.arrayReadLoanSafeFor(body, access, body.instructions[reservation].op.borrow_reserve));
}

fn sharedArrayAccess(aliases: *const ArrayAliases, body: Ir.Body, reservation: usize, access: usize, ir: ?*const Ir, effects: ?*const CallEffects, mutable: bool) bool {
    if (!aliases.isArrayReservation(reservation)) return false;
    const instruction = body.instructions[access];
    if (mayCall(body, instruction, ir) or (if (effects) |summary| summary.mayInvokeUserCode(body, access) else false))
        return !provenArrayCallSafe(aliases, effects, body, reservation, access, mutable);
    if (instruction.op == .array_loan) {
        const loan = instruction.op.array_loan;
        if (TraversalLoans.reservationSetup(body, reservation, access, loan.array)) return false;
        return (mutable or loan.mutable) and aliases.valueMayAlias(reservation, loan.array);
    }
    if (!mutable and !accessMutable(body, access, ir.?)) return false;
    const slot: ?Ir.ValueId = switch (instruction.op) {
        .local_load, .borrow_reserve => |s| s,
        .local_store => |s| s.slot,
        .field_store => |s| s.slot,
        .array_clear => |c| switch (c.target) {
            .slot => |s| s,
            .borrow => null,
        },
        else => null,
    };
    if (slot) |s| {
        const ty = ir.?.getType(body.instructions[@backingInt(s)].ty);
        // Rebinding another handle does not write the protected object. The
        // actual owner is checked separately, since its storage is borrowed.
        if (!mutable and instruction.op == .local_store) return false;
        if (ty != null and ty.? == .array and aliases.slotsMayAlias(reservation, access, s)) return true;
        if (ty != null and ty.? == .record and instruction.op == .array_clear and
            (if (effects) |summary| summary.containsArray(body.instructions[@backingInt(s)].ty) else true)) return true;
    }
    const operands: []const Ir.ValueId = switch (instruction.op) {
        .array_index => |*v| &.{v.array},
        .array_set => |*v| &.{v.array},
        .array_slice => |*v| &.{v.base},
        .array_view_slice => |*v| &.{v.base},
        .array_len, .iteration_len, .array_clone, .value_clone, .array_readonly, .to_string, .bytes_to_string => |*v| v[0..1],
        .array_append => |*v| &.{ v.lhs, v.rhs },
        .array_extend => |*v| if (mutable) &.{ v.array, v.rhs } else &.{v.array},
        .array_contains => |*v| &.{ v.array, v.value },
        .iteration_equal_length => |*v| &.{ v.lhs, v.rhs },
        .binary => |*v| &.{ v.lhs, v.rhs },
        .extremum => |v| v.args,
        .print => |v| v.args,
        .closure_init => |v| v.captures,
        else => &.{},
    };
    for (operands) |value| {
        if (TraversalLoans.reservationSetup(body, reservation, access, value)) continue;
        const ty = ir.?.getType(body.instructions[@backingInt(value)].ty);
        if (ty != null and (ty.? == .array or ty.? == .array_view) and aliases.valueMayAlias(reservation, value)) return true;
        if (ty != null and ty.? == .record and
            (if (effects) |summary| summary.containsArray(body.instructions[@backingInt(value)].ty) else true)) return true;
    }
    return false;
}

// Reservations have no permission payload until activation. Missing starts
// remain conservative (including partially constructed, source-free test IR).
fn reservationMutable(body: Ir.Body, reservation: usize) bool {
    var found = false;
    for (body.instructions) |instruction| {
        if (instruction.op != .borrow_start or @backingInt(instruction.op.borrow_start.reservation) != reservation) continue;
        found = true;
        if (instruction.op.borrow_start.mutable) return true;
    }
    return !found;
}

// Like Ir.borrowMutable, slot permission is fixed by its initial loan, not
// by reaching origins. Arguments instead use the (possibly readonly) descriptor.
// This is conflict checking, not validation: the IR verifier still rejects
// permission upgrades, incompatible rebinds, and stores through readonly loans.
fn capabilityMutable(body: Ir.Body, index: usize, ir: *const Ir) bool {
    return switch (body.instructions[index].op) {
        .borrow_reserve => reservationMutable(body, index),
        .borrow_start => |b| b.mutable,
        .reference_parameter => |p| ir.getType(p.ty).?.reference.mutable,
        .reference_argument => |a| ir.getType(a.ty).?.reference.mutable,
        .reference_slot => |b| capabilityMutable(body, @backingInt(b), ir),
        .reference_load => |s| capabilityMutable(body, @backingInt(s), ir),
        else => true,
    };
}

fn accessMutable(body: Ir.Body, index: usize, ir: *const Ir) bool {
    return switch (body.instructions[index].op) {
        .local_load, .borrow_read => false,
        .borrow_reserve, .reference_argument => capabilityMutable(body, index, ir),
        .array_loan => |loan| loan.mutable,
        .array_set, .array_extend, .array_clear, .borrow_store, .local_store, .field_store, .closure_init => true,
        else => false,
    };
}

fn sharedTestId(n: u32) Ir.ValueId {
    return @fromBackingInt(n);
}

fn readonlyInstruction(ty: Ir.TypeId, op: Ir.Operation) Ir.Instruction {
    return .{ .ty = ty, .span = .{ .start = 0, .end = 0 }, .op = op };
}

fn testReadonlyLoans(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const constant: Ir.Operation = .{ .constant = zero };
    for ([_]bool{ false, true }) |references| {
        var code = [_]Ir.Instruction{
            readonlyInstruction(integer, constant), // 0
            readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
            readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
            readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
            readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(2) }),
            readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(4), .index = sharedTestId(0), .mutable = false } }),
            readonlyInstruction(unit, if (references) .{ .reference_slot = sharedTestId(5) } else constant),
            readonlyInstruction(array, .{ .local_load = sharedTestId(3) }),
            readonlyInstruction(integer, .{ .array_len = sharedTestId(7) }), // 8
            readonlyInstruction(unit, if (references) .{ .reference_load = sharedTestId(6) } else constant),
            readonlyInstruction(integer, .{ .borrow_read = sharedTestId(if (references) 9 else 5) }),
        };
        code[4].span = .{ .start = 4, .end = 5 };
        code[8].span = .{ .start = 8, .end = 9 };
        const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(10) };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
        const reads = [_]Ir.Operation{
            .{ .local_load = sharedTestId(2) },
            .{ .array_index = .{ .array = sharedTestId(7), .index = sharedTestId(0) } },
            .{ .array_clone = sharedTestId(7) },
            .{ .array_slice = .{ .base = sharedTestId(7), .start = null, .end = null } },
            .{ .array_readonly = sharedTestId(7) },
        };
        for (reads) |op| {
            code[8].op = op;
            try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
        }
        const writes = [_]Ir.Operation{
            .{ .array_set = .{ .array = sharedTestId(7), .index = sharedTestId(0), .value = sharedTestId(0) } },
            .{ .array_extend = .{ .array = sharedTestId(7), .rhs = sharedTestId(1) } },
            .{ .array_clear = .{ .target = .{ .slot = sharedTestId(3) } } },
            .{ .local_store = .{ .slot = sharedTestId(2), .value = sharedTestId(1) } },
        };
        for (writes) |op| {
            code[8].op = op;
            try std.testing.expectEqual(code[8].span, (try checkSharedArrays(allocator, body, &ir)).?.access);
        }
        // Another handle may rebind without modifying the borrowed object.
        code[8].op = .{ .local_store = .{ .slot = sharedTestId(3), .value = sharedTestId(1) } };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
        // Scalar whole-owner readonly loans likewise allow ordinary reads.
        code[1].ty = integer;
        code[1].op = constant;
        code[2].ty = integer;
        code[3].ty = integer;
        code[5].op.borrow_start.index = null;
        code[7].ty = integer;
        code[8].op = .{ .local_load = sharedTestId(2) };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
        try std.testing.expect(try checkWithIr(allocator, body, &ir) != null);
        code[8].op = .{ .local_store = .{ .slot = sharedTestId(2), .value = sharedTestId(0) } };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    }
}

test "readonly shared loans permit reads but reject writes in both CFG paths" {
    try testReadonlyLoans(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyLoans, .{});
}

fn testReadonlyReborrows(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const constant: Ir.Operation = .{ .constant = zero };
    for ([_]bool{ false, true }) |references| {
        var code = [_]Ir.Instruction{
            readonlyInstruction(integer, constant),
            readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
            readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
            readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
            readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(2) }),
            readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(4), .index = sharedTestId(0), .mutable = false } }),
            readonlyInstruction(unit, if (references) .{ .reference_slot = sharedTestId(5) } else constant),
            readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(3) }),
            readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(7), .index = sharedTestId(0), .mutable = false } }),
            readonlyInstruction(unit, if (references) .{ .reference_load = sharedTestId(6) } else constant),
            readonlyInstruction(integer, .{ .borrow_read = sharedTestId(if (references) 9 else 5) }),
            readonlyInstruction(integer, .{ .borrow_read = sharedTestId(8) }),
        };
        const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(11) };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
        code[8].op.borrow_start.mutable = true;
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
        code[8].op.borrow_start.mutable = false;
        code[5].op.borrow_start.mutable = true;
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
        // The first loan's last use ends before the second reservation.
        code[6] = readonlyInstruction(integer, .{ .borrow_read = sharedTestId(5) });
        code[9].op = constant;
        code[10].op = constant;
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    }
}

test "readonly same-object reborrows share permissions and honor last use" {
    try testReadonlyReborrows(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyReborrows, .{});
}

fn testReadonlyArguments(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const unit = try ir.internType(.void);
    const ro = try ir.internType(.{ .reference = .{ .child = integer, .mutable = false } });
    const rw = try ir.internType(.{ .reference = .{ .child = integer, .mutable = true } });
    const signature = try ir.internType(.{ .function = .{ .params = &.{ ro, ro }, .result = integer } });
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const reader = try ir.addFunction("reader", signature, span);
    try ir.setFunctionBody(reader, &.{readonlyInstruction(integer, .{ .constant = zero })}, sharedTestId(0));
    var code = [_]Ir.Instruction{
        readonlyInstruction(unit, .{ .reference_parameter = .{ .index = 0, .ty = rw } }),
        readonlyInstruction(unit, .{ .reference_argument = .{ .borrow = sharedTestId(0), .ty = ro } }),
        readonlyInstruction(integer, .{ .borrow_read = sharedTestId(0) }),
        readonlyInstruction(unit, .{ .reference_argument = .{ .borrow = sharedTestId(0), .ty = ro } }),
        readonlyInstruction(signature, .{ .function_ref = reader }),
        readonlyInstruction(integer, .{ .call = .{ .callee = sharedTestId(4), .args = &.{ sharedTestId(1), sharedTestId(3) } } }),
    };
    const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(5) };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    try std.testing.expect(try checkWithIr(allocator, body, &ir) != null);
    code[2].op = .{ .borrow_store = .{ .borrow = sharedTestId(0), .value = sharedTestId(2), .path = &.{} } };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[2].op = .{ .borrow_read = sharedTestId(0) };
    code[1].op.reference_argument.ty = rw;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    // Isolate the call-pair check using one descriptor twice.
    code[2].op = .{ .constant = zero };
    code[3].op = .{ .constant = zero };
    code[5].op.call.args = &.{ sharedTestId(1), sharedTestId(1) };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[1].op.reference_argument.ty = ro;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);

    // Distinct local reservations may still denote the very same array object.
    // The pending first argument must permit the second readonly reservation.
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    var local = [_]Ir.Instruction{
        readonlyInstruction(integer, .{ .constant = zero }),
        readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
        readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(2) }),
        readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(4), .index = sharedTestId(0), .mutable = false } }),
        readonlyInstruction(unit, .{ .reference_argument = .{ .borrow = sharedTestId(5), .ty = ro } }),
        readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(3) }),
        readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(7), .index = sharedTestId(0), .mutable = false } }),
        readonlyInstruction(unit, .{ .reference_argument = .{ .borrow = sharedTestId(8), .ty = ro } }),
        readonlyInstruction(signature, .{ .function_ref = reader }),
        readonlyInstruction(integer, .{ .call = .{ .callee = sharedTestId(10), .args = &.{ sharedTestId(6), sharedTestId(9) } } }),
    };
    const local_body: Ir.Body = .{ .instructions = &local, .result = sharedTestId(11) };
    try std.testing.expect(try checkSharedArrays(allocator, local_body, &ir) == null);
    local[8].op.borrow_start.mutable = true;
    try std.testing.expect(try checkSharedArrays(allocator, local_body, &ir) != null);
    local[8].op.borrow_start.mutable = false;
    // A mutable raw loan can be passed readonly once its only remaining live
    // capability is the argument descriptor. Do not inherit exclusivity here.
    local[5].op.borrow_start.mutable = true;
    try std.testing.expect(try checkSharedArrays(allocator, local_body, &ir) == null);
}

test "readonly pending reference arguments and call pairs use descriptor permissions" {
    try testReadonlyArguments(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyArguments, .{});
}

test "readonly reference slots retain branch targets and kill old loans on rebind" {
    const allocator = std.testing.allocator;
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const boolean = try ir.internType(.boolean);
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const condition = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
    var code = [_]Ir.Instruction{
        readonlyInstruction(integer, .{ .constant = zero }), // 0
        readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
        readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(3) }),
        readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(2) }),
        readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(5), .index = sharedTestId(0), .mutable = false } }),
        readonlyInstruction(unit, .{ .reference_slot = sharedTestId(6) }),
        readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(4) }),
        readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(8), .index = sharedTestId(0), .mutable = false } }),
        readonlyInstruction(boolean, .{ .constant = condition }),
        readonlyInstruction(unit, .{ .reference_rebind = .{ .slot = sharedTestId(7), .borrow = sharedTestId(9) } }),
        readonlyInstruction(unit, .{ .reference_rebind = .{ .slot = sharedTestId(7), .borrow = sharedTestId(9) } }),
        readonlyInstruction(unit, .{ .branch = .{ .condition = sharedTestId(10), .then_start = 11, .else_start = 12, .then_value = sharedTestId(11), .else_value = sharedTestId(12) } }),
        readonlyInstruction(unit, .{ .array_clear = .{ .target = .{ .slot = sharedTestId(2) } } }),
        readonlyInstruction(unit, .{ .reference_load = sharedTestId(7) }),
        readonlyInstruction(integer, .{ .borrow_read = sharedTestId(15) }),
    };
    const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(16) };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    code[12].op.reference_rebind.borrow = sharedTestId(6);
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[14].op = .{ .local_load = sharedTestId(2) };
    code[14].ty = array;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    code[14].op = .{ .array_clear = .{ .target = .{ .slot = sharedTestId(4) } } };
    code[14].ty = unit;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    // No use after the join means neither branch extends the loan to clear.
    code[15] = readonlyInstruction(integer, .{ .constant = zero });
    code[16] = readonlyInstruction(integer, .{ .constant = zero });
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
}

fn expectVerifyBorrowConflict(ir: *const Ir) !void {
    ir.verify() catch |err| {
        if (err == error.OutOfMemory) return err;
        try std.testing.expectEqual(error.BorrowConflict, err);
        return;
    };
    return error.TestExpectedError;
}

fn testReadonlyCallEffects(allocator: std.mem.Allocator) !void {
    for ([_]bool{ false, true }) |references| {
        for ([_]bool{ false, true }) |writes| {
            var ir = Ir.init(allocator);
            defer ir.deinit();
            const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
            const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
            const unit = try ir.internType(.void);
            const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
            const callback_ty = try ir.internType(.{ .function = .{ .params = &.{array}, .result = integer } });
            const wrapper_ty = try ir.internType(.{ .function = .{ .params = &.{ array, callback_ty }, .result = integer } });
            const entry_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = integer } });
            const span: Ir.Span = .{ .start = 0, .end = 0 };
            const reader = try ir.addFunction("array_reader", callback_ty, span);
            try ir.setFunctionBody(reader, &.{
                readonlyInstruction(array, .{ .parameter = 0 }),
                readonlyInstruction(integer, .{ .constant = zero }),
                readonlyInstruction(integer, .{ .array_index = .{ .array = sharedTestId(0), .index = sharedTestId(1) } }),
            }, sharedTestId(2));
            const writer = try ir.addFunction("array_writer", callback_ty, span);
            try ir.setFunctionBody(writer, &.{
                readonlyInstruction(array, .{ .parameter = 0 }),
                readonlyInstruction(integer, .{ .constant = zero }),
                readonlyInstruction(array, .{ .array_set = .{ .array = sharedTestId(0), .index = sharedTestId(1), .value = sharedTestId(1) } }),
                readonlyInstruction(integer, .{ .constant = zero }),
            }, sharedTestId(3));
            const wrapper = try ir.addFunction("invoke_callback", wrapper_ty, span);
            try ir.setFunctionBody(wrapper, &.{
                readonlyInstruction(array, .{ .parameter = 0 }),
                readonlyInstruction(callback_ty, .{ .parameter = 1 }),
                readonlyInstruction(integer, .{ .call = .{ .callee = sharedTestId(1), .args = &.{sharedTestId(0)} } }),
            }, sharedTestId(2));
            const entry = try ir.addFunction("entry", entry_ty, span);
            var code = [_]Ir.Instruction{
                readonlyInstruction(integer, .{ .constant = zero }),
                readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
                readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
                readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(2) }),
                readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(3), .index = sharedTestId(0), .mutable = false } }),
                readonlyInstruction(unit, if (references) .{ .reference_slot = sharedTestId(4) } else .{ .constant = zero }),
                readonlyInstruction(callback_ty, .{ .function_ref = if (writes) writer else reader }),
                readonlyInstruction(wrapper_ty, .{ .function_ref = wrapper }),
                readonlyInstruction(integer, .{ .call = .{ .callee = sharedTestId(7), .args = &.{ sharedTestId(1), sharedTestId(6) } } }),
                readonlyInstruction(unit, if (references) .{ .reference_load = sharedTestId(5) } else .{ .constant = zero }),
                readonlyInstruction(integer, .{ .borrow_read = sharedTestId(if (references) 9 else 4) }),
            };
            // CallableFlow needs the complete entry body to resolve the callback
            // parameter of wrapper. Local temporary bodies alone cannot do so.
            if (!references) {
                code[5].ty = integer;
                code[9].ty = integer;
            }
            try ir.setFunctionBody(entry, &code, sharedTestId(10));
            if (writes) {
                try expectVerifyBorrowConflict(&ir);
            } else {
                try ir.verify();
            }
            const body = ir.getFunction(entry).?.body.?;
            try std.testing.expectEqual(writes, try checkSharedArrays(allocator, body, &ir) != null);
            // A detached body exercises the static callee fallback as well.
            const temporary: Ir.Body = .{ .instructions = &code, .result = sharedTestId(10) };
            try std.testing.expectEqual(writes, try checkSharedArrays(allocator, temporary, &ir) != null);
            // Direct array readers are safe too; exclusive loans reject either.
            code[8].op.call = .{ .callee = sharedTestId(6), .args = &.{sharedTestId(1)} };
            try std.testing.expectEqual(writes, try checkSharedArrays(allocator, temporary, &ir) != null);
            code[4].op.borrow_start.mutable = true;
            try std.testing.expect(try checkSharedArrays(allocator, temporary, &ir) != null);
            // Array effects never prove captured scalar cells safe.
            code[2].boxed = true;
            code[1].ty = integer;
            code[1].op = .{ .constant = zero };
            code[2].ty = integer;
            code[4].op.borrow_start.index = null;
            code[4].op.borrow_start.mutable = false;
            try std.testing.expect(try checkSharedArrays(allocator, temporary, &ir) != null);
        }
    }
}

test "readonly array loans allow reader and callback effects but not writers" {
    try testReadonlyCallEffects(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyCallEffects, .{});
}

fn testSharedArrayLoans(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const int = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = int } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const constant: Ir.Operation = .{ .constant = @fromBackingInt(0) };
    for ([_]bool{ false, true }) |references| {
        const code = try allocator.dupe(Ir.Instruction, &.{
            .{ .ty = array, .span = span, .op = .{ .array_literal = &.{} } }, // 0
            .{ .ty = array, .span = span, .op = .{ .local_slot = sharedTestId(0) } }, // 1
            .{ .ty = array, .span = span, .op = .{ .array_readonly = sharedTestId(0) } }, // 2
            .{ .ty = array, .span = span, .op = .{ .local_slot = sharedTestId(2) } }, // 3
            .{ .ty = array, .span = span, .op = .{ .local_load = sharedTestId(3) } }, // 4: pre-evaluated SSA
            .{ .ty = int, .span = .{ .start = 5, .end = 6 }, .op = .{ .borrow_reserve = sharedTestId(1) } },
            .{ .ty = int, .span = span, .op = .{ .borrow_start = .{ .reservation = sharedTestId(5), .index = sharedTestId(0) } } },
            .{ .ty = int, .span = span, .op = if (references) .{ .reference_slot = sharedTestId(6) } else constant },
            .{ .ty = array, .span = .{ .start = 8, .end = 9 }, .op = .{ .array_len = sharedTestId(4) } },
            .{ .ty = int, .span = span, .op = if (references) .{ .reference_load = sharedTestId(7) } else constant },
            .{ .ty = int, .span = span, .op = .{ .borrow_read = sharedTestId(if (references) 9 else 6) } },
        });
        defer allocator.free(code);
        const body: Ir.Body = .{ .instructions = code, .result = sharedTestId(10) };
        code[2].op = .{ .local_load = sharedTestId(1) };
        try std.testing.expectEqual(code[8].span, (try checkSharedArrays(allocator, body, &ir)).?.access);
        code[2].op = .{ .array_readonly = sharedTestId(0) };
        const accesses = [_]Ir.Operation{
            .{ .array_index = .{ .array = sharedTestId(4), .index = sharedTestId(0) } },
            .{ .array_set = .{ .array = sharedTestId(4), .index = sharedTestId(0), .value = sharedTestId(0) } },
            .{ .array_len = sharedTestId(4) },
            .{ .array_slice = .{ .base = sharedTestId(4), .start = null, .end = null } },
            .{ .array_append = .{ .lhs = sharedTestId(4), .rhs = sharedTestId(0) } },
            .{ .array_clone = sharedTestId(4) },
            .{ .value_clone = sharedTestId(4) },
            .{ .array_readonly = sharedTestId(4) },
            .{ .array_clear = .{ .target = .{ .slot = sharedTestId(3) } } },
            .{ .local_load = sharedTestId(3) },
            .{ .borrow_reserve = sharedTestId(3) },
            .{ .call = .{ .callee = sharedTestId(0), .args = &.{} } },
        };
        for (accesses) |op| {
            code[8].op = op;
            const conflict = (try checkSharedArrays(allocator, body, &ir)).?;
            try std.testing.expectEqual(code[8].span, conflict.access);
            try std.testing.expectEqual(code[5].span, conflict.origin);
            try std.testing.expect(try checkWithIr(allocator, body, &ir) == null);
        }
        code[8].op = .{ .array_len = sharedTestId(4) };
        // Cloning before reservation separates the outer identity. Cloning
        // during the loan above was itself a conflicting read of the original.
        code[2].op = .{ .value_clone = sharedTestId(0) };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
        code[2].op = .{ .array_clone = sharedTestId(0) };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
        // Distinct unknown array parameters are not independent identities.
        code[0].op = .{ .parameter = 0 };
        code[2].op = .{ .parameter = 1 };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
        // Ending the last use also ends the conflict, including for calls.
        code[9].op = constant;
        code[10].op = constant;
        code[8].op = .{ .call = .{ .callee = sharedTestId(0), .args = &.{} } };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    }
}

fn testSharedArrayCallEffects(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const signature = try ir.internType(.{ .function = .{ .params = &.{}, .result = integer } });
    const location: Ir.Span = .{ .start = 0, .end = 0 };
    const pure = try ir.addFunction("pure", signature, location);
    try ir.setFunctionBody(pure, &.{.{ .ty = integer, .span = location, .op = .{ .constant = zero } }}, sharedTestId(0));
    const arrays = try ir.addFunction("arrays", signature, location);
    try ir.setFunctionBody(arrays, &.{
        .{ .ty = array, .span = location, .op = .{ .array_literal = &.{} } },
        .{ .ty = integer, .span = location, .op = .{ .constant = zero } },
    }, sharedTestId(1));
    for ([_]bool{ false, true }) |references| {
        var code = [_]Ir.Instruction{
            .{ .ty = array, .span = location, .op = .{ .array_literal = &.{} } },
            .{ .ty = array, .span = location, .op = .{ .local_slot = sharedTestId(0) } },
            .{ .ty = integer, .span = location, .op = .{ .constant = zero } },
            .{ .ty = unit, .span = .{ .start = 3, .end = 4 }, .op = .{ .borrow_reserve = sharedTestId(1) } },
            .{ .ty = unit, .span = location, .op = .{ .borrow_start = .{ .reservation = sharedTestId(3), .index = sharedTestId(2) } } },
            .{ .ty = unit, .span = location, .op = if (references) .{ .reference_slot = sharedTestId(4) } else .{ .constant = zero } },
            .{ .ty = unit, .span = location, .op = if (references) .{ .reference_load = sharedTestId(5) } else .{ .constant = zero } },
            .{ .ty = signature, .span = location, .op = .{ .function_ref = pure } },
            .{ .ty = integer, .span = .{ .start = 8, .end = 9 }, .op = .{ .call = .{ .callee = sharedTestId(7), .args = &.{} } } },
            .{ .ty = integer, .span = location, .op = .{ .borrow_read = sharedTestId(if (references) 6 else 4) } },
        };
        const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(9) };
        for ([_]bool{ false, true }) |boxed| {
            code[1].boxed = boxed;
            try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
            code[7].op = .{ .function_ref = arrays };
            const conflict = (try checkSharedArrays(allocator, body, &ir)).?;
            try std.testing.expectEqual(code[8].span, conflict.access);
            code[7].op = .{ .function_ref = pure };
        }
    }
}

test "shared array loans allow proven scalar calls and reject array effects under OOM" {
    try testSharedArrayCallEffects(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSharedArrayCallEffects, .{});
}

test "shared arrays direct operands readonly aliases parameters clones and last uses in both paths" {
    try testSharedArrayLoans(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSharedArrayLoans, .{});
}

fn testSharedArrayRebinding(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const int = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = int } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const constant: Ir.Operation = .{ .constant = @fromBackingInt(0) };
    for ([_]bool{ false, true }) |references| {
        const code = try allocator.dupe(Ir.Instruction, &.{
            .{ .ty = array, .span = span, .op = .{ .array_literal = &.{} } }, // 0
            .{ .ty = array, .span = span, .op = .{ .local_slot = sharedTestId(0) } },
            .{ .ty = array, .span = span, .op = .{ .local_slot = sharedTestId(0) } },
            .{ .ty = array, .span = span, .op = .{ .local_load = sharedTestId(2) } }, // 3: old identity
            .{ .ty = int, .span = .{ .start = 4, .end = 5 }, .op = .{ .borrow_reserve = sharedTestId(1) } },
            .{ .ty = int, .span = span, .op = .{ .borrow_start = .{ .reservation = sharedTestId(4), .index = sharedTestId(0) } } },
            .{ .ty = int, .span = span, .op = if (references) .{ .reference_slot = sharedTestId(5) } else constant },
            .{ .ty = array, .span = span, .op = .{ .array_literal = &.{} } }, // 7: fresh
            .{ .ty = int, .span = span, .op = constant }, // 8: condition
            .{ .ty = array, .span = .{ .start = 9, .end = 10 }, .op = .{ .local_store = .{ .slot = sharedTestId(2), .value = sharedTestId(7) } } },
            .{ .ty = int, .span = span, .op = constant }, // 10: else
            .{ .ty = int, .span = span, .op = constant }, // 11: merge
            .{ .ty = array, .span = .{ .start = 12, .end = 13 }, .op = .{ .local_load = sharedTestId(2) } },
            .{ .ty = int, .span = span, .op = if (references) .{ .reference_load = sharedTestId(6) } else constant },
            .{ .ty = int, .span = span, .op = .{ .borrow_read = sharedTestId(if (references) 13 else 5) } },
        });
        defer allocator.free(code);
        const body: Ir.Body = .{ .instructions = code, .result = sharedTestId(14) };
        // Even a handle store is conservatively exclusive while it aliases.
        try std.testing.expectEqual(code[9].span, (try checkSharedArrays(allocator, body, &ir)).?.access);
        // Rebind before reservation; the old SSA handle still aliases the loan.
        code[4].op = code[9].op;
        code[9].op = .{ .borrow_reserve = sharedTestId(1) };
        code[5].op = constant;
        code[6].op = constant;
        code[10].op = .{ .borrow_start = .{ .reservation = sharedTestId(9), .index = sharedTestId(0) } };
        code[11].op = if (references) .{ .reference_slot = sharedTestId(10) } else constant;
        code[13].op = if (references) .{ .reference_load = sharedTestId(11) } else constant;
        code[14].op = .{ .borrow_read = sharedTestId(if (references) 13 else 10) };
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
        code[12].op = .{ .array_len = sharedTestId(3) };
        try std.testing.expectEqual(code[12].span, (try checkSharedArrays(allocator, body, &ir)).?.access);
        // A branch that skips rebinding must retain the old alias at its join.
        code[4].op = constant;
        code[5].op = constant;
        code[6].op = .{ .branch = .{ .condition = sharedTestId(0), .then_start = 4, .else_start = 5, .then_value = sharedTestId(0), .else_value = sharedTestId(0) } };
        // Then rebinds to fresh; else keeps the original object.
        code[4].op = .{ .local_store = .{ .slot = sharedTestId(2), .value = sharedTestId(7) } };
        // Move the fresh definition before the branch, preserving valid SSA.
        code[3].op = .{ .array_literal = &.{} };
        code[4].op.local_store.value = sharedTestId(3);
        code[12].op = .{ .local_load = sharedTestId(2) };
        try std.testing.expectEqual(code[12].span, (try checkSharedArrays(allocator, body, &ir)).?.access);
        code[5].op = code[4].op;
        try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    }
}

test "shared arrays rebinding SSA snapshots and branch joins in both paths" {
    try testSharedArrayRebinding(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSharedArrayRebinding, .{});
}

fn testArraySliceLoans(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    for ([_]bool{ false, true }) |references| {
        for ([_]bool{ false, true }) |global| {
            const constant: Ir.Operation = .{ .constant = @fromBackingInt(0) };
            var code = [_]Ir.Instruction{
                .{ .ty = array, .span = span, .op = .{ .array_literal = &.{} } },
                .{ .ty = array, .span = span, .op = if (global) .{ .global_slot = @fromBackingInt(0) } else .{ .local_slot = @fromBackingInt(0) }, .boxed = true },
                .{ .ty = integer, .span = .{ .start = 2, .end = 3 }, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
                .{ .ty = integer, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(2), .index = @fromBackingInt(0) } } },
                .{ .ty = integer, .span = span, .op = if (references) .{ .reference_slot = @fromBackingInt(3) } else constant },
                .{ .ty = array, .span = .{ .start = 5, .end = 6 }, .op = .{ .array_slice = .{ .base = @fromBackingInt(0), .start = null, .end = null } } },
                .{ .ty = integer, .span = span, .op = if (references) .{ .reference_load = @fromBackingInt(4) } else constant },
                .{ .ty = integer, .span = span, .op = .{ .borrow_read = @fromBackingInt(if (references) 6 else 3) } },
            };
            const body: Ir.Body = .{ .instructions = &code, .result = @fromBackingInt(7) };
            // Copying an already evaluated array cannot call a captured closure
            // or extend a loan.
            try std.testing.expect(!mayCall(body, code[5], &ir));
            try std.testing.expect(try check(allocator, body) == null);
            try std.testing.expect(try checkWithIr(allocator, body, &ir) == null);
            code[5].op = .{ .value_clone = @fromBackingInt(0) };
            try std.testing.expect(!mayCall(body, code[5], &ir));
            try std.testing.expect(try check(allocator, body) == null);
            try std.testing.expect(try checkWithIr(allocator, body, &ir) == null);
            code[5].op = .{ .array_readonly = @fromBackingInt(0) };
            try std.testing.expect(!mayCall(body, code[5], &ir));
            try std.testing.expect(try check(allocator, body) == null);
            try std.testing.expect(try checkWithIr(allocator, body, &ir) == null);
            code[5].op = .{ .local_load = @fromBackingInt(1) };
            const conflict = (try checkWithIr(allocator, body, &ir)).?;
            try std.testing.expectEqual(code[5].span, conflict.access);
            try std.testing.expectEqual(code[2].span, conflict.origin);
            code[6].op = constant;
            code[7].op = constant;
            try std.testing.expect(try checkWithIr(allocator, body, &ir) == null);
        }
    }
}

test "array slice and value_clone copies are not calls and owner reads respect both loan paths under OOM" {
    try testArraySliceLoans(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArraySliceLoans, .{});
}

fn testExtremumHookLoans(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = 32, .signedness = .signed } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    for ([_]bool{ false, true }) |references| {
        for ([_]bool{ false, true }) |global| {
            for ([_]bool{ false, true }) |hooked| {
                for ([_]bool{ false, true }) |array| {
                    const constant: Ir.Operation = .{ .constant = @fromBackingInt(0) };
                    var code = [_]Ir.Instruction{
                        .{ .ty = integer, .span = span, .op = constant },
                        .{ .ty = integer, .span = span, .op = if (global) .{ .global_slot = @fromBackingInt(0) } else .{ .local_slot = @fromBackingInt(0) }, .boxed = true },
                        .{ .ty = integer, .span = .{ .start = 2, .end = 3 }, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
                        .{ .ty = integer, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(2), .index = @fromBackingInt(0) } } },
                        .{ .ty = integer, .span = span, .op = if (references) .{ .reference_slot = @fromBackingInt(3) } else constant },
                        .{ .ty = integer, .span = .{ .start = 5, .end = 6 }, .op = .{ .extremum = .{ .maximum = false, .array = array, .args = if (array) &.{@fromBackingInt(0)} else &.{ @fromBackingInt(0), @fromBackingInt(0) }, .comparator = if (hooked) @fromBackingInt(0) else null } } },
                        .{ .ty = integer, .span = span, .op = if (references) .{ .reference_load = @fromBackingInt(4) } else constant },
                        .{ .ty = integer, .span = span, .op = .{ .borrow_read = @fromBackingInt(if (references) 6 else 3) } },
                    };
                    const body: Ir.Body = .{ .instructions = &code, .result = @fromBackingInt(7) };
                    try std.testing.expectEqual(hooked, try check(allocator, body) != null);
                    const conflict = try checkWithIr(allocator, body, &ir);
                    try std.testing.expectEqual(hooked, conflict != null);
                    if (conflict) |found| {
                        try std.testing.expectEqual(code[5].span, found.access);
                        try std.testing.expectEqual(code[2].span, found.origin);
                    }
                    code[1].boxed = false;
                    try std.testing.expectEqual(hooked and global, try checkWithIr(allocator, body, &ir) != null);
                    try std.testing.expectEqual(hooked and global, try ir.borrowConflict(body) != null);
                    code[1].boxed = true;
                    code[6].op = constant;
                    code[7].op = constant;
                    try std.testing.expect(try ir.borrowConflict(body) == null);
                }
            }
        }
    }
}

test "extremum hooks are calls in both loan paths including expired loans under OOM" {
    try testExtremumHookLoans(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testExtremumHookLoans, .{});
}

const EqualityHookLoanCase = struct {
    type_index: usize,
    hooked: bool = true,
    references: bool = false,
    global: bool = false,
    operation_index: usize = 0,
};

fn testEqualityHookLoans(allocator: std.mem.Allocator, selected: ?EqualityHookLoanCase) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const boolean = try ir.internType(.boolean);
    const integer = try ir.internType(.{ .integer = .{ .bits = 32, .signedness = .signed } });
    const record = try ir.internType(.{ .record = .{ .identity = 0, .fields = &.{} } });
    const array = try ir.internType(.{ .array = .{ .child = record } });
    const nested = try ir.internType(.{ .record = .{ .identity = 1, .tagged = true, .fields = &.{} } });
    try ir.setRecordFields(nested, &.{
        .{ .name = "items", .ty = array, .span = span },
        .{ .name = "other", .ty = integer, .span = span },
    });
    const plain = try ir.internType(.{ .record = .{ .identity = 2, .fields = &.{} } });
    const integers = try ir.internType(.{ .array = .{ .child = integer } });
    const enumeration = try ir.internType(.{ .enumeration = .{ .identity = 0, .name = "E", .tags = &.{.{ .name = "a", .span = span }} } });
    const enum_array = try ir.internType(.{ .array = .{ .child = enumeration } });
    const sig = try ir.internType(.{ .function = .{ .params = &.{ record, record }, .result = boolean } });
    const hook = try ir.addFunction("equal", sig, span);
    const enum_sig = try ir.internType(.{ .function = .{ .params = &.{ enumeration, enumeration }, .result = boolean } });
    const enum_hook = try ir.addFunction("equalenum", enum_sig, span);
    for ([_]bool{ false, true }) |hooked| {
        if (selected) |case| if (hooked != case.hooked) continue;
        try ir.setTypeEquality(record, if (hooked) hook else null);
        try ir.setTypeEquality(enumeration, if (hooked) enum_hook else null);
        for ([_]Ir.TypeId{ record, array, nested, plain, integer, integers, enumeration, enum_array }, 0..) |ty, type_index| {
            if (selected) |case| if (type_index != case.type_index) continue;
            const calls = hooked and ty != plain and ty != integer and ty != integers;
            try std.testing.expectEqual(calls, ir.equalityMayCall(ty));
            for ([_]bool{ false, true }) |references| {
                if (selected) |case| if (references != case.references) continue;
                for ([_]bool{ false, true }) |global| {
                    if (selected) |case| if (global != case.global) continue;
                    for ([_]Ir.Operation{
                        .{ .binary = .{ .op = .eq, .lhs = @fromBackingInt(0), .rhs = @fromBackingInt(0) } },
                        .{ .binary = .{ .op = .ne, .lhs = @fromBackingInt(0), .rhs = @fromBackingInt(0) } },
                        .{ .array_contains = .{ .value = @fromBackingInt(0), .array = @fromBackingInt(0) } },
                        .{ .binary = .{ .op = .eq, .lhs = @fromBackingInt(0), .rhs = @fromBackingInt(0), .enum_tag = true } },
                        .{ .binary = .{ .op = .ne, .lhs = @fromBackingInt(0), .rhs = @fromBackingInt(0), .enum_tag = true } },
                    }, 0..) |op, operation_index| {
                        if (selected) |case| if (operation_index != case.operation_index) continue;
                        const raw = op == .binary and op.binary.enum_tag;
                        if (raw and ty != enumeration) continue;
                        const call_effect = calls and !raw;
                        const constant: Ir.Operation = .{ .constant = @fromBackingInt(0) };
                        var code = [_]Ir.Instruction{
                            .{ .ty = ty, .span = span, .op = constant },
                            .{ .ty = ty, .span = span, .op = if (global) .{ .global_slot = @fromBackingInt(0) } else .{ .local_slot = @fromBackingInt(0) }, .boxed = true },
                            .{ .ty = ty, .span = .{ .start = 2, .end = 3 }, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
                            .{ .ty = ty, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(2), .index = @fromBackingInt(0) } } },
                            .{ .ty = ty, .span = span, .op = if (references) .{ .reference_slot = @fromBackingInt(3) } else constant },
                            .{ .ty = boolean, .span = .{ .start = 5, .end = 6 }, .op = op },
                            .{ .ty = ty, .span = span, .op = if (references) .{ .reference_load = @fromBackingInt(4) } else constant },
                            .{ .ty = ty, .span = span, .op = .{ .borrow_read = @fromBackingInt(if (references) 6 else 3) } },
                        };
                        const body: Ir.Body = .{ .instructions = &code, .result = @fromBackingInt(7) };
                        try std.testing.expect(try check(allocator, body) == null);
                        const conflict = try checkWithIr(allocator, body, &ir);
                        try std.testing.expectEqual(call_effect, conflict != null);
                        if (conflict) |found| {
                            try std.testing.expectEqual(code[5].span, found.access);
                            try std.testing.expectEqual(code[2].span, found.origin);
                        }
                        // Both entry points canonicalize global storage as boxed.
                        code[1].boxed = false;
                        try std.testing.expectEqual(call_effect and global, try checkWithIr(allocator, body, &ir) != null);
                        try std.testing.expectEqual(call_effect and global, try ir.borrowConflict(body) != null);
                        code[1].boxed = true;
                        code[7].op = constant;
                        code[6].op = constant;
                        try std.testing.expect(try ir.borrowConflict(body) == null);
                    }
                }
            }
        }
    }
    ir.clearFunctions();
    try std.testing.expect(!ir.equalityMayCall(nested));
    try std.testing.expect(!ir.equalityMayCall(@fromBackingInt(999)));
    // A forged cycle must terminate without hiding a reachable hook.
    const fields = @constCast(ir.types.items[@backingInt(nested)].record.fields);
    fields[0].ty = nested;
    try std.testing.expect(!ir.equalityMayCall(nested));
    fields[1].ty = array;
    const restored_hook = try ir.addFunction("restored", sig, span);
    try ir.setTypeEquality(record, restored_hook);
    try std.testing.expect(ir.equalityMayCall(nested));
}

test "equality hooks protect boxed owner loans in both CFG paths globals and representative OOM" {
    // Keep the full safety matrix, but do not quadratically replay all 208
    // cases for every allocation failure. Sweep each orthogonal case alone.
    try testEqualityHookLoans(std.testing.allocator, null);
    const oom_cases = [_]EqualityHookLoanCase{
        .{ .type_index = 0 }, // Hooked record equality, raw loan, boxed local.
        .{ .type_index = 1, .references = true, .global = true, .operation_index = 1 }, // Array inequality.
        .{ .type_index = 2, .references = true, .operation_index = 2 }, // Nested tagged record membership.
        .{ .type_index = 3, .global = true }, // Plain record, no call effect.
        .{ .type_index = 4, .hooked = false, .references = true, .operation_index = 1 }, // Integer inequality.
        .{ .type_index = 5, .hooked = false, .global = true, .operation_index = 2 }, // Integer array membership.
        .{ .type_index = 6, .references = true, .global = true }, // Hooked enum equality.
        .{ .type_index = 7, .operation_index = 2 }, // Hooked enum array membership.
        .{ .type_index = 6, .global = true, .operation_index = 3 }, // Raw enum tag equality bypasses hooks.
        .{ .type_index = 6, .references = true, .operation_index = 4 }, // Raw enum tag inequality.
        .{ .type_index = 0, .hooked = false, .references = true }, // Unregistered record hook.
    };
    for (oom_cases) |case| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testEqualityHookLoans, .{@as(?EqualityHookLoanCase, case)});
    }
}

test "equality hooks reject captured array reads and writes through explicit and iteration loans" {
    const declaration = "let S=struct{f:()->bool,\n@[operator(.equal)]\nlet eq:(a:S,b:S)->bool=a.f()\n}\n";
    for ([_][]const u8{ "xs[0]=9\ntrue", "xs[0]==1" }) |effect| for ([_][]const u8{
        "loop &x in xs {@assert(f())\n@println(x.*)}",
        "loop &x in xs {@assert(a==a)\n@println(x.*)}",
        "loop &x in xs {@assert(a!=a)\n@println(x.*)}",
        "loop &x in xs {@assert([a]==[a])\n@println(x.*)}",
        "let choices=[a]\nloop &x in xs {@assert(a in choices)\n@println(x.*)}",
        "let p=&xs[0]\n@assert(a==a)\n@println(p.*)",
        "let choices=[a]\nlet p=&xs[0]\n@assert(a in choices)\n@println(p.*)",
    }) |operation| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ declaration, "let main:()={let mut xs:[]mut int=[1,2]\nlet f=()->bool{", effect, "}\nlet a=S.[f=f]\n", operation, "}" });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "equality-loans.nov", source);
        defer module.deinit();
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(Module.Diagnostic.Tag.borrow_conflict, module.diagnostics.items[0].tag);
        try std.testing.expect(!result.lowering_complete);
    };
}

test "equality without hooks preserves boxed loans and hooks respect last uses" {
    for ([_][]const u8{
        "let S=struct{f:()->bool,\n@[operator(.equal)]\nlet eq:(a:S,b:S)->bool=a.f()\n}\n" ++
            "let main:()={let mut xs:[]mut int=[1,2]\nlet f=()->bool{xs=[9]\ntrue}\nlet a=S.[f=f]\n" ++
            "loop &x in xs {@assert(1==1)\n@assert(1!=2)\n@assert(1 in [1,2])\n@assert([1,2]==[1,2])\n@assert(.[n=1]==.[n=1])\n@assert([1] in [[1],[2]])\n@println(x.*)}\n" ++
            "let p=&xs[0]\n@println(p.*)\n@assert(a==a)}",
        "let S=struct{f:()->bool,\n@[operator(.equal)]\nlet eq:(a:S,b:S)->bool=a.f()\n}\n" ++
            "let main:()={let mut xs:[]mut int=[1,2]\nlet f=()->bool{true}\nlet a=S.[f=f]\n" ++
            "loop &x in xs {@assert(a==a)\n@println(x.*)}}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "equality-safe-loans.nov", source);
        defer module.deinit();
        var result = try Lowering.lower(&module);
        defer result.deinit();

        std.testing.expect(!module.hasErrors()) catch |err| {
            std.debug.print("safe equality fixture: {s}\n{any}\n", .{ source, module.diagnostics.items });
            return err;
        };
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
    }
}

fn testIterationContinuationLoans(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "continuation-loans.nov",
        \\let f:()={let mut items=[1,2]
        \\let mut other=0
        \\let p=&other
        \\loop &item in items : {item.* +=p.*
        \\    continue} {item.* +=1
        \\    continue}
        \\@println(p.*)
        \\items+=[3]}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var regions: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        try std.testing.expectEqual(@as(?Ir.BorrowConflict, null), try check(allocator, body));
        for (body.instructions, 0..) |instruction, i| {
            if (instruction.op != .loop) continue;
            const loop = instruction.op.loop;
            const continuation = loop.continuation_start.?;
            var body_loans: usize = 0;
            var continuation_loans: usize = 0;
            for (body.instructions[loop.body_start..i], loop.body_start..) |operation, index| {
                if (operation.op != .borrow_start) continue;
                if (index < continuation) body_loans += 1 else continuation_loans += 1;
            }
            try std.testing.expectEqual(@as(usize, 1), body_loans);
            try std.testing.expectEqual(@as(usize, 1), continuation_loans);
            regions += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 1), regions);
}

test "iteration continuation loans follow body and continuation continue edges under OOM" {
    try testIterationContinuationLoans(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIterationContinuationLoans, .{});
}

fn testClearLoans(allocator: std.mem.Allocator) !void {
    // Exercise both the raw-loan fast path and reference-slot dataflow. The
    // clear through the capability is its final use, not an owner access.
    for ([_]bool{ false, true }) |references| {
        const ty: Ir.TypeId = @fromBackingInt(0);
        const span: Ir.Span = .{ .source = @fromBackingInt(0), .start = 0, .end = 1 };
        const constant: Ir.Operation = .{ .constant = @fromBackingInt(0) };
        var instructions = [_]Ir.Instruction{
            .{ .ty = ty, .span = span, .op = constant },
            .{ .ty = ty, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
            .{ .ty = ty, .span = .{ .source = span.source, .start = 2, .end = 3 }, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
            .{ .ty = ty, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(2), .index = @fromBackingInt(0) } } },
            .{ .ty = ty, .span = span, .op = if (references) .{ .reference_slot = @fromBackingInt(3) } else constant },
            .{ .ty = ty, .span = .{ .source = span.source, .start = 5, .end = 6 }, .op = .{ .array_clear = .{ .target = .{ .slot = @fromBackingInt(1) } } } },
            .{ .ty = ty, .span = span, .op = if (references) .{ .reference_load = @fromBackingInt(4) } else constant },
            .{ .ty = ty, .span = span, .op = .{ .array_clear = .{ .target = .{ .borrow = @fromBackingInt(if (references) 6 else 3) } } } },
            .{ .ty = ty, .span = span, .op = .{ .array_clear = .{ .target = .{ .slot = @fromBackingInt(1) } } } },
        };
        const body: Ir.Body = .{ .instructions = &instructions, .result = @fromBackingInt(8) };
        const conflict = (try check(allocator, body)).?;
        try std.testing.expectEqual(instructions[5].span, conflict.access);
        try std.testing.expectEqual(instructions[2].span, conflict.origin);
        instructions[5].op = constant;
        try std.testing.expectEqual(@as(?Ir.BorrowConflict, null), try check(allocator, body));
    }
}

fn testClearArgument(allocator: std.mem.Allocator) !void {
    const ty: Ir.TypeId = @fromBackingInt(0);
    const span: Ir.Span = .{ .source = @fromBackingInt(0), .start = 0, .end = 1 };
    var instructions = [_]Ir.Instruction{
        .{ .ty = ty, .span = span, .op = .{ .reference_parameter = .{ .index = 0, .ty = ty } } },
        .{ .ty = ty, .span = .{ .source = span.source, .start = 1, .end = 2 }, .op = .{ .reference_argument = .{ .borrow = @fromBackingInt(0), .ty = ty } } },
        .{ .ty = ty, .span = .{ .source = span.source, .start = 2, .end = 3 }, .op = .{ .array_clear = .{ .target = .{ .borrow = @fromBackingInt(0) } } } },
        .{ .ty = ty, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{@fromBackingInt(1)} } } },
    };
    const body: Ir.Body = .{ .instructions = &instructions, .result = @fromBackingInt(3) };
    const conflict = (try check(allocator, body)).?;
    try std.testing.expectEqual(instructions[2].span, conflict.access);
    try std.testing.expectEqual(instructions[1].span, conflict.origin);
    instructions[2].op = .{ .constant = @fromBackingInt(0) };
    try std.testing.expectEqual(@as(?Ir.BorrowConflict, null), try check(allocator, body));
}

test "clear protects pending external reference argument snapshots under OOM" {
    try testClearArgument(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testClearArgument, .{});
}

test "clear keeps capabilities live and conflicts with live element loans in both paths under OOM" {
    try testClearLoans(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testClearLoans, .{});
}

test "clear rejects live element loans and pending reference argument snapshots" {
    for ([_][]const u8{
        "let f:()={let mut a=[1]\nlet p=&a[0]\n@clear(a)\n@println(p.*)}",
        "let consume:(p:&mut []mut int,n:int)={}\nlet f:(p:&mut []mut int)={consume(p,{@clear(p.*)\n0})}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "clear-conflict.nov", source);
        defer module.deinit();
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(Module.Diagnostic.Tag.borrow_conflict, module.diagnostics.items[0].tag);
        try std.testing.expect(!result.lowering_complete);
    }
}

fn testTraversalCfg(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const boolean = try ir.internType(.boolean);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const yes = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
    const no = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = false } });
    var code = [_]Ir.Instruction{
        readonlyInstruction(integer, .{ .constant = zero }), // 0
        readonlyInstruction(array, .{ .parameter = 0 }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
        readonlyInstruction(array, .{ .local_load = sharedTestId(2) }),
        readonlyInstruction(array, .{ .array_literal = &.{} }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(5) }),
        readonlyInstruction(unit, .{ .array_loan = .{ .array = sharedTestId(4), .mutable = false } }),
        readonlyInstruction(unit, .{ .loan_use = sharedTestId(7) }), // condition START
        readonlyInstruction(boolean, .{ .constant = yes }),
        readonlyInstruction(integer, .{ .array_len = sharedTestId(4) }), // body
        readonlyInstruction(integer, .{ .constant = zero }), // continuation
        readonlyInstruction(unit, .{ .array_clear = .{ .target = .{ .slot = sharedTestId(3) } } }), // exhaustion
        readonlyInstruction(unit, .{ .loop = .{ .condition_start = 8, .body_start = 10, .continuation_start = 11, .else_start = 12, .condition = sharedTestId(9), .body = sharedTestId(10), .continuation = sharedTestId(11), .else_value = sharedTestId(12) } }),
        readonlyInstruction(unit, .{ .array_clear = .{ .target = .{ .slot = sharedTestId(3) } } }),
    };
    for (&code, 0..) |*instruction, i| instruction.span = .{ .start = @intCast(i), .end = @intCast(i + 1) };
    const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(14) };
    // Both zero-trip and ordinary loops protect the condition, not exhaustion.
    for ([_]Ir.ConstId{ yes, no }) |condition| {
        code[9].op = .{ .constant = condition };
        const reads = [_]Ir.Operation{
            .{ .array_len = sharedTestId(4) },
            .{ .array_clone = sharedTestId(4) },
            .{ .value_clone = sharedTestId(4) },
            .{ .array_index = .{ .array = sharedTestId(4), .index = sharedTestId(0) } },
            .{ .array_clear = .{ .target = .{ .slot = sharedTestId(6) } } },
            .{ .local_store = .{ .slot = sharedTestId(3), .value = sharedTestId(5) } },
            .{ .array_extend = .{ .array = sharedTestId(5), .rhs = sharedTestId(4) } },
        };
        for (reads) |op| {
            code[10].op = op;
            try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
        }
        const writes = [_]Ir.Operation{
            .{ .array_set = .{ .array = sharedTestId(4), .index = sharedTestId(0), .value = sharedTestId(0) } },
            .{ .array_extend = .{ .array = sharedTestId(4), .rhs = sharedTestId(5) } },
            .{ .array_clear = .{ .target = .{ .slot = sharedTestId(3) } } },
        };
        for (writes) |op| {
            code[10].op = op;
            const conflict = (try checkSharedArrays(allocator, body, &ir)).?;
            try std.testing.expectEqual(code[7].span, conflict.origin);
            try std.testing.expectEqual(code[10].span, conflict.access);
        }
    }
    code[7].op.array_loan.mutable = true;
    code[10].op = .{ .array_extend = .{ .array = sharedTestId(5), .rhs = sharedTestId(4) } };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[7].op.array_loan.mutable = false;
    code[10].op = .loop_continue;
    code[11].op = .{ .array_clear = .{ .target = .{ .slot = sharedTestId(3) } } };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[10].op = .{ .loop_break = null };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    code[10].op = .{ .constant = zero };
    code[11].op = .loop_continue;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    // Every zip permission pair, with the exact same SSA source identity.
    for ([_]bool{ false, true }) |left| {
        for ([_]bool{ false, true }) |right| {
            code[7].op.array_loan.mutable = left;
            code[10].op = .{ .array_loan = .{ .array = sharedTestId(4), .mutable = right } };
            code[11].op = .{ .loan_use = sharedTestId(10) };
            try std.testing.expectEqual(left or right, try checkSharedArrays(allocator, body, &ir) != null);
        }
    }
    // Exclusive permissions prohibit even direct SSA metadata/data reads, but
    // not rebinding an alias or writing a fresh standalone builder.
    code[11].op = .{ .constant = zero };
    code[7].op.array_loan.mutable = true;
    code[10].op = .{ .array_len = sharedTestId(4) };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[10].op = .{ .array_clone = sharedTestId(4) };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[10].op = .{ .local_store = .{ .slot = sharedTestId(3), .value = sharedTestId(5) } };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    code[10].op = .{ .array_clear = .{ .target = .{ .slot = sharedTestId(6) } } };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    // The copying checker deliberately does not enforce logical object loans.
    code[10].op = .{ .array_clear = .{ .target = .{ .slot = sharedTestId(3) } } };
    try std.testing.expect(try checkWithIr(allocator, body, &ir) == null);
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const record = try ir.internType(.{ .record = .{ .identity = 0, .fields = &.{} } });
    try ir.setRecordFields(record, &.{
        .{ .name = "items", .ty = array, .span = span },
        .{ .name = "count", .ty = integer, .span = span },
    });
    code[5].ty = record;
    code[5].op = .{ .parameter = 1 };
    code[6].ty = record;
    code[10].op = .{ .array_clear = .{ .target = .{ .slot = sharedTestId(6) }, .path = &.{0} } };
    // Aggregate provenance is deliberately conservative, not mistaken for an
    // independent standalone builder merely because its outer type is record.
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[7].op.array_loan.mutable = false;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    // Classification follows the selected field type, not just its owner.
    code[10].op.array_clear.path = &.{1};
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
}

test "traversal foreach CFG permissions alias writes clones private builders zip and exits under OOM" {
    try testTraversalCfg(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTraversalCfg, .{});
}

fn expectInvalidTraversal(allocator: std.mem.Allocator, body: Ir.Body, ir: *const Ir) !void {
    _ = checkSharedArrays(allocator, body, ir) catch |err| {
        if (err == error.OutOfMemory) return err;
        try std.testing.expectEqual(error.InvalidOperation, err);
        return;
    };
    return error.TestExpectedError;
}

fn testTraversalChildren(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const reference = try ir.internType(.{ .reference = .{ .child = integer, .mutable = true } });
    const signature = try ir.internType(.{ .function = .{ .params = &.{reference}, .result = integer } });
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const callee = try ir.addFunction("scalar_child", signature, .{ .start = 0, .end = 0 });
    try ir.setFunctionBody(callee, &.{
        readonlyInstruction(unit, .{ .reference_parameter = .{ .index = 0, .ty = reference } }),
        readonlyInstruction(integer, .{ .borrow_read = sharedTestId(0) }),
    }, sharedTestId(1));
    var code = [_]Ir.Instruction{
        readonlyInstruction(integer, .{ .constant = zero }),
        readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
        readonlyInstruction(array, .{ .local_load = sharedTestId(2) }),
        readonlyInstruction(unit, .{ .array_loan = .{ .array = sharedTestId(3), .mutable = true } }),
        readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(2) }),
        readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(5), .index = sharedTestId(0), .iteration = sharedTestId(4) } }),
        readonlyInstruction(unit, .{ .reference_slot = sharedTestId(6) }),
        readonlyInstruction(unit, .{ .reference_load = sharedTestId(7) }),
        readonlyInstruction(integer, .{ .borrow_read = sharedTestId(8) }),
        readonlyInstruction(unit, .{ .borrow_store = .{ .borrow = sharedTestId(8), .value = sharedTestId(0), .path = &.{} } }),
        readonlyInstruction(unit, .{ .reference_argument = .{ .borrow = sharedTestId(8), .ty = reference } }),
        readonlyInstruction(signature, .{ .function_ref = callee }),
        readonlyInstruction(integer, .{ .call = .{ .callee = sharedTestId(12), .args = &.{sharedTestId(11)} } }),
        readonlyInstruction(unit, .{ .loan_use = sharedTestId(4) }),
    };
    const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(14) };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    // Compiler children may be raw or forwarded through immutable ref slots.
    code[9].op.borrow_read = sharedTestId(6);
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    code[6].op.borrow_start.iteration = null;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    // A readonly raw element reservation may coexist with a readonly traversal;
    // a mutable raw reservation may not, even before its activation.
    code[4].op.array_loan.mutable = false;
    code[6].op.borrow_start.mutable = false;
    code[10].op = .{ .constant = zero };
    code[11].op = .{ .constant = zero };
    code[13].op = .{ .constant = zero };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    code[6].op.borrow_start.iteration = sharedTestId(4);
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    code[6].op.borrow_start.iteration = null;
    code[6].op.borrow_start.mutable = true;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[4].op.array_loan.mutable = true;
    code[6].op.borrow_start.mutable = false;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    // Forged parent markers are validated, not trusted as an escape hatch.
    code[6].op.borrow_start.iteration = sharedTestId(4);
    code[6].op.borrow_start.index = null;
    try expectInvalidTraversal(allocator, body, &ir);
    code[6].op.borrow_start.index = sharedTestId(0);
    code[4].op.array_loan.array = sharedTestId(1); // not a source-slot snapshot
    try expectInvalidTraversal(allocator, body, &ir);
    // A prior element capability protects against creation of a logical loan,
    // including when the reference-slot analysis is selected.
    for ([_]bool{ false, true }) |references| {
        var prior = [_]Ir.Instruction{
            readonlyInstruction(integer, .{ .constant = zero }),
            readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
            readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
            readonlyInstruction(array, .{ .local_load = sharedTestId(2) }),
            readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(2) }),
            readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(4), .index = sharedTestId(0) } }),
            readonlyInstruction(unit, if (references) .{ .reference_slot = sharedTestId(5) } else .{ .loan_use = sharedTestId(8) }),
            readonlyInstruction(unit, .{ .array_loan = .{ .array = sharedTestId(3), .mutable = false } }),
            readonlyInstruction(unit, .{ .loan_use = sharedTestId(7) }),
            readonlyInstruction(unit, if (references) .{ .reference_load = sharedTestId(6) } else .{ .constant = zero }),
            readonlyInstruction(integer, .{ .borrow_read = sharedTestId(if (references) 9 else 5) }),
        };
        // Keep the non-reference path free of invalid metadata operands.
        if (!references) prior[6].op = .{ .constant = zero };
        const prior_body: Ir.Body = .{ .instructions = &prior, .result = sharedTestId(10) };
        try std.testing.expect(try checkSharedArrays(allocator, prior_body, &ir) != null);
        prior[5].op.borrow_start.mutable = false;
        try std.testing.expect(try checkSharedArrays(allocator, prior_body, &ir) == null);
        prior[7].op.array_loan.mutable = true;
        try std.testing.expect(try checkSharedArrays(allocator, prior_body, &ir) != null);
    }
}

test "traversal authorized children forwarding raw permissions forged markers and prior loans under OOM" {
    try testTraversalChildren(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTraversalChildren, .{});
}

fn testTraversalSetup(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    for ([_]bool{ false, true }) |references| {
        for ([_]bool{ false, true }) |reserve_first| {
            const reservation: u32 = if (reserve_first) 6 else 7;
            const parent: u32 = if (reserve_first) 7 else 6;
            var code = [_]Ir.Instruction{
                readonlyInstruction(integer, .{ .constant = zero }),
                readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
                readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
                readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
                readonlyInstruction(array, .{ .local_load = sharedTestId(2) }),
                readonlyInstruction(array, .{ .local_load = sharedTestId(3) }),
                readonlyInstruction(unit, if (reserve_first) .{ .borrow_reserve = sharedTestId(2) } else .{ .array_loan = .{ .array = sharedTestId(4), .mutable = true } }),
                readonlyInstruction(unit, if (reserve_first) .{ .array_loan = .{ .array = sharedTestId(4), .mutable = true } } else .{ .borrow_reserve = sharedTestId(2) }),
                readonlyInstruction(integer, .{ .iteration_len = sharedTestId(4) }),
                readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(reservation), .index = sharedTestId(0), .iteration = sharedTestId(parent) } }),
                readonlyInstruction(if (references) unit else integer, if (references) .{ .reference_slot = sharedTestId(9) } else .{ .constant = zero }),
                readonlyInstruction(if (references) unit else integer, if (references) .{ .reference_load = sharedTestId(10) } else .{ .constant = zero }),
                readonlyInstruction(integer, .{ .borrow_read = sharedTestId(if (references) 11 else 9) }),
                readonlyInstruction(unit, .{ .loan_use = sharedTestId(parent) }),
            };
            for (&code, 0..) |*instruction, i| instruction.span = .{ .start = @intCast(i), .end = @intCast(i + 1) };
            const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(13) };
            try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
            // Ordinary reads and even compiler metadata through another handle
            // do not inherit this parent's authorization.
            for ([_]Ir.Operation{
                .{ .array_len = sharedTestId(4) },
                .{ .iteration_len = sharedTestId(5) },
                .{ .iteration_equal_length = .{ .lhs = sharedTestId(4), .rhs = sharedTestId(5) } },
                .{ .array_loan = .{ .array = sharedTestId(4), .mutable = false } },
            }) |op| {
                code[8].op = op;
                const conflict = (try checkSharedArrays(allocator, body, &ir)).?;
                try std.testing.expectEqual(code[parent].span, conflict.origin);
                try std.testing.expectEqual(code[8].span, conflict.access);
            }
            code[8].op = .{ .iteration_len = sharedTestId(4) };
            code[9].op.borrow_start.iteration = null;
            try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
        }
    }
}

test "traversal setup authorizes only parent metadata in raw and reference paths under OOM" {
    try testTraversalSetup(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTraversalSetup, .{});
}

fn testTraversalCalls(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const callback_ty = try ir.internType(.{ .function = .{ .params = &.{array}, .result = integer } });
    const wrapper_ty = try ir.internType(.{ .function = .{ .params = &.{ array, callback_ty }, .result = integer } });
    const entry_ty = try ir.internType(.{ .function = .{ .params = &.{array}, .result = integer } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const reader = try ir.addFunction("traversal_reader", callback_ty, span);
    try ir.setFunctionBody(reader, &.{
        readonlyInstruction(array, .{ .parameter = 0 }),
        readonlyInstruction(integer, .{ .iteration_len = sharedTestId(0) }),
    }, sharedTestId(1));
    const writer = try ir.addFunction("traversal_writer", callback_ty, span);
    try ir.setFunctionBody(writer, &.{
        readonlyInstruction(array, .{ .parameter = 0 }),
        readonlyInstruction(integer, .{ .constant = zero }),
        readonlyInstruction(array, .{ .array_set = .{ .array = sharedTestId(0), .index = sharedTestId(1), .value = sharedTestId(1) } }),
        readonlyInstruction(integer, .{ .constant = zero }),
    }, sharedTestId(3));
    const builder = try ir.addFunction("traversal_private_builder", callback_ty, span);
    try ir.setFunctionBody(builder, &.{
        readonlyInstruction(array, .{ .parameter = 0 }),
        readonlyInstruction(integer, .{ .constant = zero }),
        readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(1)} }),
        readonlyInstruction(array, .{ .array_set = .{ .array = sharedTestId(2), .index = sharedTestId(1), .value = sharedTestId(1) } }),
        readonlyInstruction(integer, .{ .iteration_len = sharedTestId(0) }),
    }, sharedTestId(4));
    const unknown = try ir.addFunction("unknown_traversal_callback", callback_ty, span);
    const names = [_][]const u8{ "reader_entry", "writer_entry", "builder_entry", "unknown_entry" };
    const wrappers = [_][]const u8{ "reader_wrapper", "writer_wrapper", "builder_wrapper", "unknown_wrapper" };
    for ([_]Ir.FunctionId{ reader, writer, builder, unknown }, names, wrappers) |callback, name, wrapper_name| {
        const wrapper = try ir.addFunction(wrapper_name, wrapper_ty, span);
        try ir.setFunctionBody(wrapper, &.{
            readonlyInstruction(array, .{ .parameter = 0 }),
            readonlyInstruction(callback_ty, .{ .parameter = 1 }),
            readonlyInstruction(integer, .{ .call = .{ .callee = sharedTestId(1), .args = &.{sharedTestId(0)} } }),
        }, sharedTestId(2));
        const entry = try ir.addFunction(name, entry_ty, span);
        const code = [_]Ir.Instruction{
            readonlyInstruction(array, .{ .parameter = 0 }),
            readonlyInstruction(unit, .{ .array_loan = .{ .array = sharedTestId(0), .mutable = false } }),
            readonlyInstruction(callback_ty, .{ .function_ref = callback }),
            readonlyInstruction(wrapper_ty, .{ .function_ref = wrapper }),
            readonlyInstruction(integer, .{ .call = .{ .callee = sharedTestId(3), .args = &.{ sharedTestId(0), sharedTestId(2) } } }),
            readonlyInstruction(unit, .{ .loan_use = sharedTestId(1) }),
        };
        try ir.setFunctionBody(entry, &code, sharedTestId(4));
        const body = ir.getFunction(entry).?.body.?;
        try std.testing.expectEqual(callback == writer or callback == unknown, try checkSharedArrays(allocator, body, &ir) != null);
        var exclusive = code;
        exclusive[1].op.array_loan.mutable = true;
        // Exclusive permissions cannot forward the whole source to any reader.
        try std.testing.expect(try checkSharedArrays(allocator, .{ .instructions = &exclusive, .result = sharedTestId(5) }, &ir) != null);
    }
}

fn testTraversalSourceCalls(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const callback_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
    const wrapper_ty = try ir.internType(.{ .function = .{ .params = &.{callback_ty}, .result = unit } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const readonly = try ir.internType(.{ .array = .{ .child = integer } });
    const writer = try ir.addFunction("captured_writer", callback_ty, span);
    ir.functions.items[@backingInt(writer)].is_closure = true;
    ir.functions.items[@backingInt(writer)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = array, .mutable = false }});
    try ir.setFunctionBody(writer, &.{
        readonlyInstruction(array, .{ .capture_value = 0 }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(0) }),
        readonlyInstruction(unit, .{ .array_clear = .{ .target = .{ .slot = sharedTestId(1) } } }),
    }, sharedTestId(2));
    const wrapper = try ir.addFunction("writer_wrapper", wrapper_ty, span);
    try ir.setFunctionBody(wrapper, &.{
        readonlyInstruction(callback_ty, .{ .parameter = 0 }),
        readonlyInstruction(unit, .{ .call = .{ .callee = sharedTestId(0), .args = &.{} } }),
    }, sharedTestId(1));
    var entries: [6]Ir.FunctionId = undefined;
    for (0..3) |mode| {
        const entry = try ir.addFunction(([_][]const u8{ "same_source_entry", "cloned_source_entry", "fresh_source_entry" })[mode], callback_ty, span);
        entries[mode * 2] = entry;
        const code = [_]Ir.Instruction{
            readonlyInstruction(array, .{ .array_literal = &.{} }),
            readonlyInstruction(readonly, switch (mode) {
                0 => .{ .array_readonly = sharedTestId(0) },
                1 => .{ .value_clone = sharedTestId(0) },
                else => .{ .array_literal = &.{} },
            }),
            readonlyInstruction(callback_ty, .{ .closure_init = .{ .function = writer, .captures = &.{sharedTestId(0)} } }),
            readonlyInstruction(wrapper_ty, .{ .function_ref = wrapper }),
            readonlyInstruction(unit, .{ .array_loan = .{ .array = sharedTestId(1), .mutable = false } }),
            readonlyInstruction(unit, .{ .call = .{ .callee = sharedTestId(3), .args = &.{sharedTestId(2)} } }),
            readonlyInstruction(unit, .{ .loan_use = sharedTestId(4) }),
        };
        try ir.setFunctionBody(entry, &code, sharedTestId(5));
        const body = ir.getFunction(entry).?.body.?;
        try std.testing.expectEqual(mode == 0, try checkSharedArrays(allocator, body, &ir) != null);
        var exclusive = code;
        exclusive[4].op.array_loan = .{ .array = sharedTestId(0), .mutable = true };
        const exclusive_entry = try ir.addFunction(([_][]const u8{ "exclusive_same_entry", "exclusive_cloned_entry", "exclusive_fresh_entry" })[mode], callback_ty, span);
        entries[mode * 2 + 1] = exclusive_entry;
        try ir.setFunctionBody(exclusive_entry, &exclusive, sharedTestId(5));
        try std.testing.expect(try checkSharedArrays(allocator, ir.getFunction(exclusive_entry).?.body.?, &ir) != null);
    }
    // Reuse exactly one snapshot after every caller and capture is published.
    var effects = try CallEffects.init(allocator, &ir);
    defer effects.deinit();
    for (entries, 0..) |entry, i| {
        const body = ir.getFunction(entry).?.body.?;
        const expected = i == 0 or i % 2 == 1;
        try std.testing.expectEqual(expected, try checkSharedArraysWithEffects(allocator, body, &effects) != null);
    }
}

test "traversal source-specific callback writes through wrappers clones and independent arrays under OOM" {
    try testTraversalSourceCalls(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTraversalSourceCalls, .{});
}

test "traversal readonly callback readers private builders writers and unknown calls under OOM" {
    try testTraversalCalls(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTraversalCalls, .{});
}

fn testImplicitTraversalHooks(allocator: std.mem.Allocator, writes: bool) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const boolean = try ir.internType(.boolean);
    const string = try ir.internType(.string);
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const record = try ir.internType(.{ .record = .{ .identity = 5000, .fields = &.{} } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    try ir.setRecordFields(record, &.{.{ .name = "items", .ty = array, .span = span }});
    const records = try ir.internType(.{ .array = .{ .child = record } });
    const wrapper = try ir.internType(.{ .record = .{ .identity = 5001, .fields = &.{} } });
    try ir.setRecordFields(wrapper, &.{.{ .name = "items", .ty = records, .span = span }});
    const union_ty = try ir.internType(.{ .record = .{ .identity = 5002, .tagged = true, .fields = &.{} } });
    try ir.setRecordFields(union_ty, &.{.{ .name = "some", .ty = wrapper, .span = span }});
    const fmt_ty = try ir.internType(.{ .function = .{ .params = &.{record}, .result = string } });
    const eq_ty = try ir.internType(.{ .function = .{ .params = &.{ record, record }, .result = boolean } });
    const formatter = try ir.addFunction("array_hook_format", fmt_ty, span);
    const comparator = try ir.addFunction("array_hook_compare", eq_ty, span);
    const text = try ir.internConstant(.{ .ty = string, .value = .{ .string = "value" } });
    const yes = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
    for ([_]Ir.FunctionId{ formatter, comparator }, [_]Ir.TypeId{ string, boolean }, [_]Ir.ConstId{ text, yes }) |hook, result_ty, result| {
        try ir.setFunctionBody(hook, &.{
            readonlyInstruction(record, .{ .parameter = 0 }),
            readonlyInstruction(array, if (writes) .{ .field_read = .{ .base = sharedTestId(0), .index = 0 } } else .{ .array_literal = &.{} }),
            readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
            readonlyInstruction(unit, .{ .array_clear = .{ .target = .{ .slot = sharedTestId(2) } } }),
            readonlyInstruction(result_ty, .{ .constant = result }),
        }, sharedTestId(4));
    }
    try ir.setTypeFormatting(record, "Entry", formatter);
    try ir.setTypeEquality(record, comparator);
    var functions: [4]Ir.FunctionId = undefined;
    for ([_]Ir.TypeId{ record, records, wrapper, union_ty }, 0..) |ty, i| {
        const signature = try ir.internType(.{ .function = .{ .params = &.{ty}, .result = unit } });
        functions[i] = try ir.addFunction(([_][]const u8{ "root_hooks", "array_hooks", "struct_hooks", "union_hooks" })[i], signature, span);
        try ir.setFunctionBody(functions[i], &.{
            readonlyInstruction(ty, .{ .parameter = 0 }),
            readonlyInstruction(string, .{ .to_string = sharedTestId(0) }),
            readonlyInstruction(boolean, .{ .binary = .{ .op = .eq, .lhs = sharedTestId(0), .rhs = sharedTestId(0) } }),
            readonlyInstruction(unit, .{ .print = .{ .args = &.{sharedTestId(0)}, .newline = true } }),
        }, sharedTestId(3));
    }
    const member_ty = try ir.internType(.{ .function = .{ .params = &.{ records, record }, .result = boolean } });
    const member = try ir.addFunction("membership_hooks", member_ty, span);
    try ir.setFunctionBody(member, &.{
        readonlyInstruction(records, .{ .parameter = 0 }),
        readonlyInstruction(record, .{ .parameter = 1 }),
        readonlyInstruction(boolean, .{ .array_contains = .{ .array = sharedTestId(0), .value = sharedTestId(1) } }),
    }, sharedTestId(2));
    var effects = try CallEffects.init(allocator, &ir);
    defer effects.deinit();
    for (functions, 0..) |function, i| {
        const body = ir.getFunction(function).?.body.?;
        for (1..4) |op| try std.testing.expectEqual(!writes or i == 0, effects.implicitTraversalSafe(body, op));
        // No explicit loans occur here; generated traversals must still check.
        try std.testing.expectEqual(writes and i != 0, try checkSharedArraysWithEffects(allocator, body, &effects) != null);
    }
    const member_body = ir.getFunction(member).?.body.?;
    try std.testing.expectEqual(writes, try checkSharedArraysWithEffects(allocator, member_body, &effects) != null);
}

test "traversal implicit formatting equality membership nested structs unions and private hook builders under OOM" {
    inline for (.{ false, true }) |writes| {
        try testImplicitTraversalHooks(std.testing.allocator, writes);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testImplicitTraversalHooks, .{writes});
    }
}

fn testReadonlyOperatorCallbacks(allocator: std.mem.Allocator, writes: bool) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const boolean = try ir.internType(.boolean);
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const callback_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = boolean } });
    const record = try ir.internType(.{ .record = .{ .identity = 7300, .fields = &.{} } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    try ir.setRecordFields(record, &.{.{ .name = "run", .ty = callback_ty, .span = span }});
    const readonly = try ir.internType(.{ .reference = .{ .child = record, .mutable = false } });
    const records = try ir.internType(.{ .array = .{ .child = record } });
    const view = try ir.internType(.{ .array_view = record });
    const signature = try ir.internType(.{ .function = .{ .params = &.{ readonly, record }, .result = boolean } });
    const comparator = try ir.addFunction("readonly_callback_compare", signature, span);
    try ir.setFunctionBody(comparator, &.{
        readonlyInstruction(unit, .{ .reference_parameter = .{ .index = 0, .ty = readonly } }),
        readonlyInstruction(record, .{ .borrow_read = sharedTestId(0) }),
        readonlyInstruction(callback_ty, .{ .field_read = .{ .base = sharedTestId(1), .index = 0 } }),
        readonlyInstruction(boolean, .{ .call = .{ .callee = sharedTestId(2), .args = &.{} } }),
    }, sharedTestId(3));
    try ir.setTypeEquality(record, comparator);
    const callback = try ir.addFunction("readonly_hidden_callback", callback_ty, span);
    ir.functions.items[@backingInt(callback)].is_closure = true;
    ir.functions.items[@backingInt(callback)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = array, .mutable = false }});
    const yes = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
    const empty = try ir.internConstant(.{ .ty = unit, .value = .void });
    try ir.setFunctionBody(callback, &.{
        readonlyInstruction(array, .{ .capture_value = 0 }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(0) }),
        readonlyInstruction(unit, if (writes) .{ .array_clear = .{ .target = .{ .slot = sharedTestId(1) } } } else .{ .constant = empty }),
        readonlyInstruction(boolean, .{ .constant = yes }),
    }, sharedTestId(3));
    const entry_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
    var entries: [6]Ir.FunctionId = undefined;
    for (&entries, 0..) |*entry, mode| {
        const name = try std.fmt.allocPrint(allocator, "readonly_callback_entry_{d}", .{mode});
        defer allocator.free(name);
        entry.* = try ir.addFunction(name, entry_ty, span);
        try ir.setFunctionBody(entry.*, &.{
            readonlyInstruction(array, .{ .array_literal = &.{} }),
            readonlyInstruction(callback_ty, .{ .closure_init = .{ .function = callback, .captures = &.{sharedTestId(0)} } }),
            readonlyInstruction(record, .{ .record_init = &.{sharedTestId(1)} }),
            readonlyInstruction(records, .{ .array_literal = &.{sharedTestId(2)} }),
            readonlyInstruction(view, .{ .array_view_slice = .{ .base = sharedTestId(3), .start = null, .end = null } }),
            readonlyInstruction(unit, .{ .array_loan = .{ .array = sharedTestId(0), .mutable = false } }),
            readonlyInstruction(if (mode >= 3) record else boolean, switch (mode) {
                0 => .{ .binary = .{ .op = .eq, .lhs = sharedTestId(2), .rhs = sharedTestId(2) } },
                1 => .{ .binary = .{ .op = .eq, .lhs = sharedTestId(3), .rhs = sharedTestId(3) } },
                2 => .{ .array_contains = .{ .array = sharedTestId(3), .value = sharedTestId(2) } },
                else => .{ .extremum = .{ .maximum = false, .array = mode != 3, .args = if (mode == 3) &.{ sharedTestId(2), sharedTestId(2) } else if (mode == 4) &.{sharedTestId(3)} else &.{sharedTestId(4)}, .comparator = comparator } },
            }),
            readonlyInstruction(unit, .{ .loan_use = sharedTestId(5) }),
            readonlyInstruction(unit, .{ .constant = empty }),
        }, sharedTestId(8));
    }
    for (ir.functions.items, 0..) |function, i|
        try ir.verifyBodyStructure(@fromBackingInt(@intCast(i)), function.body.?);
    var effects = try CallEffects.init(allocator, &ir);
    defer effects.deinit();
    const hook_body = ir.getFunction(comparator).?.body.?;
    try std.testing.expect(effects.flow.possibleCallees(hook_body, sharedTestId(2)) != null);
    try std.testing.expectEqual(!writes, effects.arrayReadLoanSafe(hook_body, 3));
    for (entries) |entry| {
        const body = ir.getFunction(entry).?.body.?;
        try std.testing.expectEqual(writes, try checkSharedArraysWithEffects(allocator, body, &effects) != null);
    }
}

test "readonly operator source free hidden callbacks retain equality membership extrema view loan effects under OOM" {
    inline for (.{ false, true }) |writes| {
        try testReadonlyOperatorCallbacks(std.testing.allocator, writes);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyOperatorCallbacks, .{writes});
    }
}

fn testSharedProgram(allocator: std.mem.Allocator, writes: bool, helper_first: bool) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    try ir.source_lengths.appendSlice(allocator, &.{ 32, 32 });
    const unit = try ir.internType(.void);
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const entry_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
    const helper_ty = try ir.internType(.{ .function = .{ .params = &.{array}, .result = unit } });
    const helper_span: Ir.Span = .{ .start = 0, .end = 1 };
    const entry_span: Ir.Span = .{ .source = @fromBackingInt(1), .start = 0, .end = 1 };
    const first = try ir.addFunction(if (helper_first) "helper" else "entry", if (helper_first) helper_ty else entry_ty, if (helper_first) helper_span else entry_span);
    const second = try ir.addFunction(if (helper_first) "entry" else "helper", if (helper_first) entry_ty else helper_ty, if (helper_first) entry_span else helper_span);
    const entry = if (helper_first) second else first;
    const helper = if (helper_first) first else second;
    const empty = try ir.internConstant(.{ .ty = unit, .value = .void });
    var code = [_]Ir.Instruction{
        readonlyInstruction(array, .{ .array_literal = &.{} }),
        readonlyInstruction(unit, .{ .array_loan = .{ .array = sharedTestId(0), .mutable = false } }),
        readonlyInstruction(helper_ty, .{ .function_ref = helper }),
        readonlyInstruction(unit, .{ .call = .{ .callee = sharedTestId(2), .args = &.{sharedTestId(0)} } }),
        readonlyInstruction(unit, .{ .loan_use = sharedTestId(1) }),
        readonlyInstruction(unit, .{ .constant = empty }),
    };
    for (&code, 0..) |*instruction, i| instruction.span = .{ .source = entry_span.source, .start = @intCast(i + 1), .end = @intCast(i + 2) };
    try ir.setFunctionBody(entry, &code, sharedTestId(5));
    try std.testing.expectError(error.MissingFunctionBody, checkSharedProgram(allocator, &ir));
    try ir.setFunctionBody(helper, &.{
        readonlyInstruction(array, .{ .parameter = 0 }),
        readonlyInstruction(array, .{ .array_literal = &.{} }),
        readonlyInstruction(unit, if (writes) .{ .array_extend = .{ .array = sharedTestId(0), .rhs = sharedTestId(1) } } else .{ .constant = empty }),
    }, sharedTestId(2));
    if (writes) {
        try expectVerifyBorrowConflict(&ir);
    } else {
        try ir.verify();
    }
    const conflict = try checkSharedProgram(allocator, &ir);
    if (writes) {
        try std.testing.expectEqual(entry, conflict.?.function);
        try std.testing.expectEqual(code[1].span, conflict.?.conflict.origin);
        try std.testing.expectEqual(code[3].span, conflict.?.conflict.access);
    } else try std.testing.expect(conflict == null);
}

test "shared program proof waits for complete bodies preserves source spans and ignores declaration order under OOM" {
    inline for (.{ false, true }) |writes| inline for (.{ false, true }) |helper_first| {
        try testSharedProgram(std.testing.allocator, writes, helper_first);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSharedProgram, .{ writes, helper_first });
    };
}

fn testSharedGlobals(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const signature = try ir.internType(.{ .function = .{ .params = &.{}, .result = integer } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const initializer = try ir.addFunction("global_initializer", signature, span);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    try ir.setFunctionBody(initializer, &.{readonlyInstruction(integer, .{ .constant = zero })}, sharedTestId(0));
    const global = try ir.addGlobal("counter", integer, span, initializer);
    const entry = try ir.addFunction("global_borrow", signature, span);
    var code = [_]Ir.Instruction{
        readonlyInstruction(integer, .{ .global_slot = global }),
        readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(0) }),
        readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(1), .index = null, .mutable = true } }),
        readonlyInstruction(integer, .{ .global_slot = global }),
        readonlyInstruction(integer, .{ .local_load = sharedTestId(3) }),
        readonlyInstruction(integer, .{ .borrow_read = sharedTestId(2) }),
    };
    const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(5) };
    try ir.verifyBodyStructure(entry, body);
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[2].op.borrow_start.mutable = false;
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    code[2].op.borrow_start.mutable = true;
    code[3].ty = signature;
    code[3].op = .{ .function_ref = initializer };
    code[4].op = .{ .call = .{ .callee = sharedTestId(3), .args = &.{} } };
    try ir.verifyBodyStructure(entry, body);
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
}

test "shared global storage canonicalizes aliases and retains hidden scalar call protection under OOM" {
    try testSharedGlobals(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSharedGlobals, .{});
}

fn testTraversalBranches(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const unit = try ir.internType(.void);
    const boolean = try ir.internType(.boolean);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const yes = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
    var code = [_]Ir.Instruction{
        readonlyInstruction(integer, .{ .constant = zero }),
        readonlyInstruction(array, .{ .array_literal = &.{} }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
        readonlyInstruction(array, .{ .local_load = sharedTestId(2) }),
        readonlyInstruction(boolean, .{ .constant = yes }),
        readonlyInstruction(unit, .{ .array_loan = .{ .array = sharedTestId(3), .mutable = true } }), // then
        readonlyInstruction(unit, .{ .array_clear = .{ .target = .{ .slot = sharedTestId(2) } } }),
        readonlyInstruction(unit, .{ .loan_use = sharedTestId(5) }),
        readonlyInstruction(unit, .{ .array_clear = .{ .target = .{ .slot = sharedTestId(2) } } }), // else
        readonlyInstruction(unit, .{ .branch = .{ .condition = sharedTestId(4), .then_start = 5, .else_start = 8, .then_value = sharedTestId(7), .else_value = sharedTestId(8) } }),
        readonlyInstruction(unit, .{ .array_clear = .{ .target = .{ .slot = sharedTestId(2) } } }),
    };
    const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(10) };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) != null);
    code[6].op = .{ .constant = zero };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
    // Redefinition kills the previous dynamic traversal. The next iteration's
    // pre-declaration write is neither live under that loan nor preactivated.
    code[5].op = .{ .array_clear = .{ .target = .{ .slot = sharedTestId(2) } } };
    code[6].op = .{ .array_loan = .{ .array = sharedTestId(3), .mutable = true } };
    code[7].op = .{ .loan_use = sharedTestId(6) };
    code[8].op = .loop_continue;
    code[9].op = .{ .loop = .{ .condition_start = 4, .body_start = 5, .condition = sharedTestId(4), .body = sharedTestId(8) } };
    try std.testing.expect(try checkSharedArrays(allocator, body, &ir) == null);
}

test "traversal branch siblings last uses and loop-local definition kills under OOM" {
    try testTraversalBranches(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTraversalBranches, .{});
}

const Bits = struct {
    words: []u64,

    fn has(self: Bits, bit: usize) bool {
        return self.words[bit / 64] & (@as(u64, 1) << @intCast(bit % 64)) != 0;
    }

    fn set(self: Bits, bit: usize) void {
        self.words[bit / 64] |= @as(u64, 1) << @intCast(bit % 64);
    }

    fn unset(self: Bits, bit: usize) void {
        self.words[bit / 64] &= ~(@as(u64, 1) << @intCast(bit % 64));
    }

    fn merge(self: Bits, other: Bits) bool {
        var changed = false;
        for (self.words, other.words) |*word, source| {
            const next = word.* | source;
            changed = changed or next != word.*;
            word.* = next;
        }
        return changed;
    }
};

const BitRows = struct {
    data: []u64,
    width: usize,

    fn init(allocator: std.mem.Allocator, rows: usize, bits: usize) !BitRows {
        const width = (std.math.add(usize, bits, 63) catch return error.OutOfMemory) / 64;
        const size = std.math.mul(usize, rows, width) catch return error.OutOfMemory;
        const data = try allocator.alloc(u64, size);
        @memset(data, 0);
        return .{ .data = data, .width = width };
    }

    fn row(self: BitRows, index: usize) Bits {
        return .{ .words = self.data[index * self.width ..][0..self.width] };
    }
};

// Forward reaching targets and backward SSA/slot liveness are separate: pushing
// a snapshot's union of origins backwards through a rebind loses path precision.
const ReferenceFlow = struct {
    allocator: std.mem.Allocator,
    slot_ids: []usize,
    origin_ids: []usize,
    slot_count: usize,
    reaching: BitRows,
    origins: BitRows,
    reachable: []bool,
    live: BitRows,

    fn init(allocator: std.mem.Allocator, body: Ir.Body, edges: []const [2]usize) Ir.VerifyError!ReferenceFlow {
        const n = body.instructions.len;
        const slot_ids = try allocator.alloc(usize, n);
        errdefer allocator.free(slot_ids);
        const origin_ids = try allocator.alloc(usize, n);
        errdefer allocator.free(origin_ids);
        @memset(slot_ids, n);
        @memset(origin_ids, n);
        var slot_count: usize = 0;
        var origin_count: usize = 0;
        for (body.instructions, 0..) |instruction, i| switch (instruction.op) {
            .reference_slot => {
                slot_ids[i] = slot_count;
                slot_count += 1;
            },
            .borrow_reserve, .reference_parameter, .array_loan => {
                origin_ids[i] = origin_count;
                origin_count += 1;
            },
            else => {},
        };
        const reach_rows = std.math.mul(usize, n, slot_count) catch return error.OutOfMemory;
        const reaching = try BitRows.init(allocator, reach_rows, origin_count);
        errdefer allocator.free(reaching.data);
        const origins = try BitRows.init(allocator, n, origin_count);
        errdefer allocator.free(origins.data);
        for (body.instructions, 0..) |instruction, i| switch (instruction.op) {
            .borrow_reserve, .reference_parameter, .array_loan => origins.row(i).set(origin_ids[i]),
            .borrow_start => |b| origins.row(i).set(origin_ids[@backingInt(b.reservation)]),
            else => {},
        };
        const reachable = try allocator.alloc(bool, n);
        errdefer allocator.free(reachable);
        @memset(reachable, false);
        if (n != 0) reachable[0] = true;
        var changed = true;
        while (changed) {
            changed = false;
            for (body.instructions, 0..) |instruction, i| {
                if (!reachable[i]) continue;
                const definition: ?struct { slot: usize, borrow: Ir.ValueId } = switch (instruction.op) {
                    .reference_slot => |b| .{ .slot = slot_ids[i], .borrow = b },
                    .reference_rebind => |b| .{ .slot = slot_ids[@backingInt(b.slot)], .borrow = b.borrow },
                    else => null,
                };
                if (instruction.op == .reference_argument) {
                    changed = origins.row(i).merge(origins.row(@backingInt(instruction.op.reference_argument.borrow))) or changed;
                }
                if (instruction.op == .reference_load) {
                    const slot = slot_ids[@backingInt(instruction.op.reference_load)];
                    changed = origins.row(i).merge(reaching.row(i * slot_count + slot)) or changed;
                }
                for (edges[i]) |next| {
                    if (next == n) continue;
                    if (!reachable[next]) {
                        reachable[next] = true;
                        changed = true;
                    }
                    for (0..slot_count) |slot| {
                        const source = if (definition != null and definition.?.slot == slot)
                            origins.row(@backingInt(definition.?.borrow))
                        else
                            reaching.row(i * slot_count + slot);
                        changed = reaching.row(next * slot_count + slot).merge(source) or changed;
                    }
                }
            }
        }

        // Value IDs share a bitset: slots are mutable definitions, other capability
        // IDs are SSA definitions. Both kill at definition, including on backedges.
        const live = try BitRows.init(allocator, n + 1, n);
        errdefer allocator.free(live.data);
        const scratch = try BitRows.init(allocator, 1, n);
        defer allocator.free(scratch.data);
        changed = true;
        while (changed) {
            changed = false;
            var i = n;
            while (i > 0) {
                i -= 1;
                if (!reachable[i]) continue;
                const bits = scratch.row(0);
                @memset(bits.words, 0);
                for (edges[i]) |next| _ = bits.merge(live.row(next));
                bits.unset(i);
                switch (body.instructions[i].op) {
                    .borrow_start => |b| {
                        bits.set(@backingInt(b.reservation));
                        if (b.iteration) |loan| bits.set(@backingInt(loan));
                    },
                    .loan_use => |loan| bits.set(@backingInt(loan)),
                    .reference_slot => |b| bits.set(@backingInt(b)),
                    .reference_rebind => |b| {
                        bits.unset(@backingInt(b.slot));
                        bits.set(@backingInt(b.borrow));
                    },
                    .reference_load => |slot| bits.set(@backingInt(slot)),
                    .borrow_read => |b| bits.set(@backingInt(b)),
                    .borrow_store => |b| bits.set(@backingInt(b.borrow)),
                    .array_clear => |c| switch (c.target) {
                        .borrow => |b| bits.set(@backingInt(b)),
                        .slot => {},
                    },
                    .reference_argument => |b| bits.set(@backingInt(b.borrow)),
                    .call => |call| for (call.args) |arg| {
                        if (body.instructions[@backingInt(arg)].op == .reference_argument) bits.set(@backingInt(arg));
                    },
                    else => {},
                }
                changed = live.row(i).merge(bits) or changed;
            }
        }

        return .{
            .allocator = allocator,
            .slot_ids = slot_ids,
            .origin_ids = origin_ids,
            .slot_count = slot_count,
            .reaching = reaching,
            .origins = origins,
            .reachable = reachable,
            .live = live,
        };
    }

    fn deinit(self: *ReferenceFlow) void {
        self.allocator.free(self.slot_ids);
        self.allocator.free(self.origin_ids);
        self.allocator.free(self.reaching.data);
        self.allocator.free(self.origins.data);
        self.allocator.free(self.reachable);
        self.allocator.free(self.live.data);
        self.* = undefined;
    }

    fn uniqueStarts(self: *const ReferenceFlow, allocator: std.mem.Allocator, body: Ir.Body) std.mem.Allocator.Error![]?Ir.ValueId {
        const starts = try allocator.alloc(?Ir.ValueId, body.instructions.len);
        @memset(starts, null);
        for (body.instructions, 0..) |instruction, i| {
            if (instruction.op != .reference_load or !self.reachable[i]) continue;
            var origin: ?usize = null;
            var ambiguous = false;
            for (self.origin_ids, 0..) |id, candidate| {
                if (id == body.instructions.len or !self.origins.row(i).has(id)) continue;
                if (origin != null) {
                    ambiguous = true;
                    break;
                }
                origin = candidate;
            }
            if (ambiguous or origin == null) continue;
            var start: ?Ir.ValueId = null;
            for (body.instructions, 0..) |activation, candidate| {
                if (activation.op != .borrow_start or @backingInt(activation.op.borrow_start.reservation) != origin.?) continue;
                if (start != null) {
                    ambiguous = true;
                    break;
                }
                start = @fromBackingInt(@intCast(candidate));
            }
            if (!ambiguous) starts[i] = start;
        }
        return starts;
    }

    fn liveAt(self: *const ReferenceFlow, body: Ir.Body, reservation: usize, instruction: usize) bool {
        if (!self.reachable[instruction]) return false;
        const loan = self.origin_ids[reservation];
        for (body.instructions, 0..) |capability, cap| {
            if (!self.live.row(instruction).has(cap)) continue;
            const targets = if (capability.op == .reference_slot)
                self.reaching.row(instruction * self.slot_count + self.slot_ids[cap])
            else
                self.origins.row(cap);
            if (targets.has(loan)) return true;
        }
        return false;
    }
};

/// Resolves loaded local capabilities only when reaching provenance names one
/// reservation with one activation. The caller owns the instruction-indexed table.
pub fn uniqueReferenceStarts(allocator: std.mem.Allocator, body: Ir.Body, edges: []const [2]usize) Ir.VerifyError![]?Ir.ValueId {
    var flow = try ReferenceFlow.init(allocator, body, edges);
    defer flow.deinit();
    return flow.uniqueStarts(allocator, body);
}

fn testUniqueReferenceStarts(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = false } });
    const unit = try ir.internType(.void);
    const boolean = try ir.internType(.boolean);
    const yes = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
    const empty = try ir.internConstant(.{ .ty = unit, .value = .void });
    for ([_]bool{ false, true }) |loop| {
        var code = [_]Ir.Instruction{
            readonlyInstruction(array, .{ .array_literal = &.{} }),
            readonlyInstruction(array, .{ .local_slot = sharedTestId(0) }),
            readonlyInstruction(array, .{ .array_literal = &.{} }),
            readonlyInstruction(array, .{ .local_slot = sharedTestId(2) }),
            readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(1) }),
            readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(4), .index = null, .mutable = false } }),
            readonlyInstruction(unit, .{ .reference_slot = sharedTestId(5) }),
            readonlyInstruction(unit, .{ .reference_load = sharedTestId(6) }),
            readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(3) }),
            readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(8), .index = null, .mutable = false } }),
            readonlyInstruction(boolean, .{ .constant = yes }),
            readonlyInstruction(unit, .{ .reference_rebind = .{ .slot = sharedTestId(6), .borrow = sharedTestId(9) } }),
            readonlyInstruction(unit, .{ .reference_load = sharedTestId(6) }),
            readonlyInstruction(unit, .{ .constant = empty }),
            readonlyInstruction(unit, if (loop)
                .{ .loop = .{ .condition_start = 10, .body_start = 11, .condition = sharedTestId(10), .body = sharedTestId(12), .else_start = 13, .else_value = sharedTestId(13) } }
            else
                .{ .branch = .{ .condition = sharedTestId(10), .then_start = 11, .else_start = 13, .then_value = sharedTestId(12), .else_value = sharedTestId(13) } }),
            readonlyInstruction(unit, .{ .reference_load = sharedTestId(6) }),
            readonlyInstruction(unit, .{ .constant = empty }),
        };
        const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(16) };
        const edges = try ControlFlow.build(allocator, body);
        defer allocator.free(edges);
        const starts = try uniqueReferenceStarts(allocator, body, edges);
        defer allocator.free(starts);
        try std.testing.expectEqual(@as(?Ir.ValueId, sharedTestId(5)), starts[7]);
        try std.testing.expectEqual(@as(?Ir.ValueId, sharedTestId(9)), starts[12]);
        try std.testing.expect(starts[15] == null);
        code[15].op = .{ .reference_rebind = .{ .slot = sharedTestId(6), .borrow = sharedTestId(9) } };
        code[16].op = .{ .reference_load = sharedTestId(6) };
        const restored = try uniqueReferenceStarts(allocator, body, edges);
        defer allocator.free(restored);
        try std.testing.expectEqual(@as(?Ir.ValueId, sharedTestId(9)), restored[16]);
        code[13].op = .{ .borrow_start = .{ .reservation = sharedTestId(8), .index = null, .mutable = false } };
        const ambiguous = try uniqueReferenceStarts(allocator, body, edges);
        defer allocator.free(ambiguous);
        try std.testing.expect(ambiguous[12] == null and ambiguous[16] == null);
    }
}

test "reference reaching starts distinguish definite targets merges snapshots and activations under OOM" {
    try testUniqueReferenceStarts(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testUniqueReferenceStarts, .{});
}

fn referenceSelectedPlace(places: []const MoveCheck.Place, root: usize, path: []const u32) ?usize {
    var target = root;
    for (path) |field| {
        var child: ?usize = null;
        for (places, 0..) |place, i| {
            if (place.projection) |projection| {
                if (projection.parent == target and projection.field == field) {
                    child = i;
                    break;
                }
            }
        }
        target = child orelse return null;
    }
    return target;
}

fn referenceOwnerOverlaps(body: Ir.Body, places: []const MoveCheck.Place, loan: MoveCheck.ReferenceLoan, accessed: usize) bool {
    if (!MoveCheck.placesOverlap(places, loan.owner, accessed)) return false;
    var selected = false;
    for (body.instructions) |instruction| {
        if (instruction.op != .borrow_start) continue;
        const borrow = instruction.op.borrow_start;
        if (borrow.reservation != loan.origin) continue;
        // The published owner remains the reservation root. Narrow only the
        // overlap footprint, and only when every activation proves disjoint.
        if (borrow.index != null or borrow.array_snapshot != null) return true;
        const target = referenceSelectedPlace(places, loan.owner, borrow.path) orelse return true;
        if (MoveCheck.placesOverlap(places, target, accessed)) return true;
        selected = true;
    }
    return !selected;
}

/// Adds reference owner-transfer freezing after availability and metadata
/// validation; reference permissions, aliasing and effects remain separate checks.
pub fn checkOwnerTransfers(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, body: Ir.Body, places: []const MoveCheck.Place, accesses: []const MoveCheck.Access, loans: []const MoveCheck.ReferenceLoan) Ir.VerifyError!?MoveCheck.Conflict {
    if (loans.len == 0) return null;
    _ = ir;
    const n = body.instructions.len;
    for (loans) |loan| {
        const origin = @backingInt(loan.origin);
        if (origin >= n or loan.owner >= places.len) return error.InvalidOwnershipAccess;
        if (body.instructions[origin].op != .borrow_reserve and body.instructions[origin].op != .array_loan) return error.InvalidOwnershipAccess;
    }
    for (accesses) |access| {
        if (@backingInt(access.at) >= n or access.place >= places.len) return error.InvalidOwnershipAccess;
    }
    const edges = try ControlFlow.build(allocator, body);
    defer allocator.free(edges);
    var flow = try ReferenceFlow.init(allocator, body, edges);
    defer flow.deinit();
    var rebound = false;
    for (body.instructions) |instruction| if (instruction.op == .reference_rebind) {
        rebound = true;
    };
    const starts = if (rebound) try flow.uniqueStarts(allocator, body) else null;
    defer if (starts) |resolved| allocator.free(resolved);
    const active = try allocator.alloc(bool, n + 1);
    defer allocator.free(active);
    for (loans) |loan| {
        const origin = @backingInt(loan.origin);
        @memset(active, false);
        for (edges[origin]) |next| active[next] = true;
        var changed = true;
        while (changed) {
            changed = false;
            for (edges, 0..) |edge, i| {
                // Reexecuting the reservation starts a fresh loan, not the
                // prior iteration's capability.
                if (!active[i] or i == origin) continue;
                for (edge) |next| if (!active[next]) {
                    active[next] = true;
                    changed = true;
                };
            }
        }
        for (accesses) |access| {
            const at = @backingInt(access.at);
            if (at == origin or !active[at]) continue;
            // Mutable activation belongs to this loan, not an owner mutation
            // through an unrelated access. Other live loans still conflict.
            if (access.kind == .mutate and body.instructions[at].op == .borrow_start and
                @backingInt(body.instructions[at].op.borrow_start.reservation) == origin) continue;
            if (access.kind == .mutate and body.instructions[at].op == .borrow_start and
                body.instructions[at].op.borrow_start.iteration == loan.origin and access.place == loan.owner) continue;
            // Only the exact selected-pointee transfer is authorized through
            // this loan. Never exempt an ancestor, sibling, or extracted value.
            const through: ?Ir.ValueId = switch (body.instructions[at].op) {
                .borrow_read => |borrow| if (access.kind == .consume) borrow else null,
                .borrow_store => |store| if (access.kind == .initialize) store.borrow else null,
                else => null,
            };
            if (through) |borrow| {
                const target = if (body.instructions[at].op == .borrow_store)
                    MoveCheck.referenceWriteTarget(body, borrow, starts)
                else
                    MoveCheck.localMoveTarget(body, borrow);
                if (target) |selected| {
                    if (@backingInt(selected.reservation) == origin) {
                        const path = body.instructions[@backingInt(selected.start)].op.borrow_start.path;
                        if (referenceSelectedPlace(places, loan.owner, path)) |base| {
                            const member_path = if (body.instructions[at].op == .borrow_store) body.instructions[at].op.borrow_store.path else &.{};
                            if (referenceSelectedPlace(places, base, member_path) == access.place) continue;
                        }
                    }
                }
            }
            switch (access.kind) {
                .initialize, .mutate => {},
                .consume => if ((places[access.place].resolved orelse ownership.get(places[access.place].ty).transfer()) != .move) continue,
                .read, .address, .invalidate => continue,
            }
            if (!referenceOwnerOverlaps(body, places, loan, access.place)) continue;
            // Selected-edge events conservatively use instruction-entry liveness.
            if (!flow.liveAt(body, origin, at)) continue;
            return .{ .place = access.place, .kind = .borrowed, .access = body.instructions[at].span, .origin = body.instructions[origin].span };
        }
    }
    return null;
}

test "reference owner field footprints keep ancestors and unknown activations conflicting" {
    const ty: Ir.TypeId = @fromBackingInt(0);
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const places = [_]MoveCheck.Place{
        .{ .ty = ty, .span = span },
        .{ .ty = ty, .span = span, .projection = .{ .parent = 0, .field = 0 } },
        .{ .ty = ty, .span = span, .projection = .{ .parent = 1, .field = 0 } },
        .{ .ty = ty, .span = span, .projection = .{ .parent = 1, .field = 1 } },
        .{ .ty = ty, .span = span, .projection = .{ .parent = 0, .field = 1 } },
    };
    const loan: MoveCheck.ReferenceLoan = .{ .origin = @fromBackingInt(0), .owner = 0 };
    var code = [_]Ir.Instruction{
        .{ .ty = ty, .span = span, .op = .{ .borrow_start = .{ .reservation = loan.origin, .index = null, .mutable = false, .path = &.{ 0, 0 } } } },
        .{ .ty = ty, .span = span, .op = .{ .borrow_start = .{ .reservation = loan.origin, .index = null, .mutable = false, .path = &.{ 0, 0 } } } },
    };
    const body: Ir.Body = .{ .instructions = &code, .result = @fromBackingInt(0) };
    for (0..3) |accessed| try std.testing.expect(referenceOwnerOverlaps(body, &places, loan, accessed));
    for (3..5) |accessed| try std.testing.expect(!referenceOwnerOverlaps(body, &places, loan, accessed));
    code[1].op.borrow_start.path = &.{ 0, 1 };
    try std.testing.expect(referenceOwnerOverlaps(body, &places, loan, 3));
    code[1].op.borrow_start.path = &.{};
    try std.testing.expect(referenceOwnerOverlaps(body, &places, loan, 4));
    code[1].op.borrow_start.path = &.{99};
    try std.testing.expect(referenceOwnerOverlaps(body, &places, loan, 4));
    code[1].op.borrow_start.path = &.{ 0, 0 };
    code[1].op.borrow_start.index = @fromBackingInt(0);
    try std.testing.expect(referenceOwnerOverlaps(body, &places, loan, 4));
    code[1].op.borrow_start.index = null;
    code[1].op.borrow_start.array_snapshot = @fromBackingInt(0);
    try std.testing.expect(referenceOwnerOverlaps(body, &places, loan, 4));
    try std.testing.expect(referenceOwnerOverlaps(.{ .instructions = &.{}, .result = @fromBackingInt(0) }, &places, loan, 4));
}

fn testOwnerTransfers(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = false } });
    const unit = try ir.internType(.void);
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    var code = [_]Ir.Instruction{
        readonlyInstruction(integer, .{ .constant = zero }),
        readonlyInstruction(array, .{ .array_literal = &.{sharedTestId(0)} }),
        readonlyInstruction(array, .{ .local_slot = sharedTestId(1) }),
        readonlyInstruction(unit, .{ .borrow_reserve = sharedTestId(2) }),
        readonlyInstruction(unit, .{ .borrow_start = .{ .reservation = sharedTestId(3), .index = sharedTestId(0), .mutable = false } }),
        readonlyInstruction(unit, .{ .reference_slot = sharedTestId(4) }),
        readonlyInstruction(integer, .{ .constant = zero }),
        readonlyInstruction(unit, .{ .reference_load = sharedTestId(5) }),
        readonlyInstruction(integer, .{ .borrow_read = sharedTestId(7) }),
        readonlyInstruction(integer, .{ .constant = zero }),
    };
    code[3].span = .{ .start = 30, .end = 31 };
    code[6].span = .{ .start = 60, .end = 61 };
    const body: Ir.Body = .{ .instructions = &code, .result = sharedTestId(9) };
    var ownership = try Ownership.init(allocator, &ir);
    defer ownership.deinit();
    var places = [_]MoveCheck.Place{
        .{ .ty = array, .span = code[2].span, .initialized = true },
        .{ .ty = array, .span = code[2].span, .initialized = true },
    };
    const loans = [_]MoveCheck.ReferenceLoan{.{ .origin = sharedTestId(3), .owner = 0 }};
    var accesses = [_]MoveCheck.Access{.{ .at = sharedTestId(6), .place = 0, .kind = .read }};
    try std.testing.expect(try checkOwnerTransfers(allocator, &ir, &ownership, body, &places, &accesses, &.{}) == null);
    for (std.enums.values(MoveCheck.AccessKind)) |kind| {
        accesses[0].kind = kind;
        const result = try checkOwnerTransfers(allocator, &ir, &ownership, body, &places, &accesses, &loans);
        const frozen = kind == .initialize or kind == .mutate or kind == .consume;
        try std.testing.expectEqual(frozen, result != null);
        if (result) |conflict| {
            try std.testing.expectEqual(MoveCheck.ConflictKind.borrowed, conflict.kind);
            try std.testing.expectEqual(@as(usize, 0), conflict.place);
            try std.testing.expectEqual(code[6].span, conflict.access);
            try std.testing.expectEqual(code[3].span, conflict.origin);
        }
    }
    accesses[0].kind = .consume;
    places[0].resolved = .copy;
    try std.testing.expect(try checkOwnerTransfers(allocator, &ir, &ownership, body, &places, &accesses, &loans) == null);
    accesses[0].kind = .mutate;
    accesses[0].place = 1;
    try std.testing.expect(try checkOwnerTransfers(allocator, &ir, &ownership, body, &places, &accesses, &loans) == null);
    accesses[0].place = 0;
    accesses[0].at = sharedTestId(9);
    try std.testing.expect(try checkOwnerTransfers(allocator, &ir, &ownership, body, &places, &accesses, &loans) == null);
}

test "reference owner transfers freeze live readonly slots independently of synthetic tokens under OOM" {
    try testOwnerTransfers(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOwnerTransfers, .{});
}

fn checkReferences(allocator: std.mem.Allocator, body: Ir.Body, edges: []const [2]usize, ir: ?*const Ir, aliases: ?*const ArrayAliases, effects: ?*const CallEffects) Ir.VerifyError!?Ir.BorrowConflict {
    var flow = try ReferenceFlow.init(allocator, body, edges);
    defer flow.deinit();
    const n = body.instructions.len;
    const slot_ids = flow.slot_ids;
    const origin_ids = flow.origin_ids;
    const slot_count = flow.slot_count;
    const reaching = flow.reaching;
    const origins = flow.origins;
    const reachable = flow.reachable;
    const live = flow.live;
    var changed = false;

    // An evaluated reference argument retains its descriptor permission until its
    // call consumes it. This also protects external parameter origins, which
    // have no local owner slot for the owner-access pass below.
    for (body.instructions, 0..) |instruction, i| {
        if (!reachable[i]) continue;
        const accessed = switch (instruction.op) {
            .borrow_read => |borrow| borrow,
            .borrow_store => |store| store.borrow,
            .array_clear => |c| switch (c.target) {
                .borrow => |b| b,
                .slot => continue,
            },
            .reference_argument => |arg| arg.borrow,
            else => continue,
        };
        for (body.instructions, 0..) |pending, p| {
            if (pending.op != .reference_argument or !live.row(i).has(p)) continue;
            if (aliases != null and !capabilityMutable(body, p, ir.?) and
                !accessMutable(body, i, ir.?)) continue;
            const left = origins.row(@backingInt(accessed));
            const right = origins.row(p);
            for (left.words, right.words) |l, r| {
                if (l & r != 0) return .{ .access = instruction.span, .origin = pending.span };
            }
        }
    }

    // Formal parameters have distinct external origins. Forwarding the same
    // parameter or overlapping dynamic snapshots twice still aliases.
    for (body.instructions, 0..) |instruction, i| {
        if (!reachable[i] or instruction.op != .call) continue;
        const args = instruction.op.call.args;
        for (args, 0..) |arg, a| {
            if (body.instructions[@backingInt(arg)].op != .reference_argument) continue;
            const left = origins.row(@backingInt(arg));
            for (args[0..a]) |other| {
                if (body.instructions[@backingInt(other)].op != .reference_argument) continue;
                if (aliases != null and !capabilityMutable(body, @backingInt(arg), ir.?) and
                    !capabilityMutable(body, @backingInt(other), ir.?)) continue;
                const right = origins.row(@backingInt(other));
                for (left.words, right.words) |l, r| {
                    if (l & r != 0) return .{ .access = instruction.span, .origin = body.instructions[@backingInt(other)].span };
                }
            }
        }
    }

    const active = try allocator.alloc(bool, n + 1);
    defer allocator.free(active);
    for (body.instructions, 0..) |reservation, origin| {
        if (reservation.op != .borrow_reserve) continue;
        @memset(active, false);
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
        const loan = origin_ids[origin];
        const owner = reservation.op.borrow_reserve;
        for (body.instructions, 0..) |instruction, i| {
            if (i == origin or !reachable[i] or !active[i]) continue;
            const access: ?Ir.ValueId = switch (instruction.op) {
                .local_load, .borrow_reserve => |s| s,
                .local_store => |s| s.slot,
                .field_store => |s| s.slot,
                .array_clear => |c| switch (c.target) {
                    .slot => |s| s,
                    .borrow => null,
                },
                else => null,
            };
            for (body.instructions, 0..) |capability, cap| {
                if (!live.row(i).has(cap)) continue;
                const targets = if (capability.op == .reference_slot)
                    reaching.row(i * slot_count + slot_ids[cap])
                else
                    origins.row(cap);
                if (!targets.has(loan)) continue;
                const mutable = aliases == null or capabilityMutable(body, cap, ir.?);
                var touches = access != null and access.? == owner and
                    (mutable or accessMutable(body, i, ir.?));
                if (aliases) |a| touches = touches or sharedArrayAccess(a, body, origin, i, ir, effects, mutable);
                if (mayCall(body, instruction, ir) and body.instructions[@backingInt(owner)].boxed and
                    !provenArrayCallSafe(aliases, effects, body, origin, i, mutable)) touches = true;
                if (instruction.op == .closure_init) {
                    for (instruction.op.closure_init.captures) |capture| {
                        if (capture == owner) touches = true;
                    }
                }
                if (touches) return .{ .access = instruction.span, .origin = reservation.span };
            }
        }
    }
    return null;
}

const ViewTests = struct {
    ir: Ir,
    unit: Ir.TypeId,
    integer: Ir.TypeId,
    unsigned: Ir.TypeId,
    boolean: Ir.TypeId,
    array: Ir.TypeId,
    view: Ir.TypeId,
    zero: Ir.ConstId,
    void_value: Ir.ConstId,
    yes: Ir.ConstId,

    const id = sharedTestId;
    const ins = readonlyInstruction;
    fn init(allocator: std.mem.Allocator) !ViewTests {
        var ir = Ir.init(allocator);
        errdefer ir.deinit();
        const unit = try ir.internType(.void);
        const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
        const unsigned = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .unsigned } });
        const boolean = try ir.internType(.boolean);
        const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
        const view = try ir.internType(.{ .array_view = integer });
        const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
        const void_value = try ir.internConstant(.{ .ty = unit, .value = .void });
        const yes = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
        return .{ .ir = ir, .unit = unit, .integer = integer, .unsigned = unsigned, .boolean = boolean, .array = array, .view = view, .zero = zero, .void_value = void_value, .yes = yes };
    }
    fn function(self: *ViewTests, params: []const Ir.TypeId) !Ir.FunctionId {
        const signature = try self.ir.internType(.{ .function = .{ .params = params, .result = self.unit } });
        var buffer: [48]u8 = undefined;
        const name = try std.fmt.bufPrint(&buffer, "view_test_{d}", .{self.ir.functions.items.len});
        return self.ir.addFunction(name, signature, .{ .start = 0, .end = 0 });
    }
    fn publish(self: *ViewTests, function_id: Ir.FunctionId, code: []const Ir.Instruction) !void {
        try self.ir.publishFunctionBody(function_id, code, id(@intCast(code.len - 1)));
    }
    fn expect(self: *ViewTests, conflict: bool) !void {
        try self.ir.verifyStructure();
        self.ir.verify() catch |err| {
            if (err == error.OutOfMemory) return err;
            try std.testing.expectEqual(error.BorrowConflict, err);
            try std.testing.expect(conflict);
            return;
        };
        try std.testing.expect(!conflict);
    }
    fn slice(self: *const ViewTests, base: u32) Ir.Instruction {
        return ins(self.view, .{ .array_view_slice = .{ .base = id(base), .start = null, .end = null } });
    }
    fn unitValue(self: *const ViewTests) Ir.Instruction {
        return ins(self.unit, .{ .constant = self.void_value });
    }
};

const ViewLocalCase = enum { live, overwritten, snapshot, subview, expired, clone, rebind_owner, old_owner_alias, disjoint, clear, mutable_element, reference_path };
fn testViewLocals(allocator: std.mem.Allocator, case: ViewLocalCase) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{});
    var code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }), // 0
        ins(t.array, .{ .local_slot = id(0) }),
        ins(t.array, .{ .local_load = id(1) }),
        ins(t.array, .{ .array_literal = &.{} }), // 3
        ins(t.array, .{ .local_slot = id(3) }),
        ins(t.array, .{ .local_load = id(4) }),
        t.slice(2), // 6
        ins(t.view, .{ .local_slot = id(6) }),
        t.slice(5), // 8
        ins(t.view, .{ .local_load = id(7) }), // 9 immutable snapshot
        t.unitValue(),
        ins(t.view, .{ .local_load = id(7) }),
        t.slice(11), // 12
        ins(t.unit, .{ .array_extend = .{ .array = id(2), .rhs = id(5) } }),
        ins(t.unsigned, .{ .array_len = id(12) }),
        t.unitValue(),
    };
    switch (case) {
        .live, .subview => {},
        .overwritten => code[10] = ins(t.unit, .{ .local_store = .{ .slot = id(7), .value = id(8) } }),
        .snapshot => {
            code[10] = ins(t.unit, .{ .local_store = .{ .slot = id(7), .value = id(8) } });
            code[12] = t.slice(9);
        },
        .expired => code[14] = t.unitValue(),
        .clone => code[12] = ins(t.array, .{ .value_clone = id(11) }),
        .rebind_owner => code[13] = ins(t.unit, .{ .local_store = .{ .slot = id(1), .value = id(5) } }),
        .old_owner_alias => {
            code[10] = ins(t.unit, .{ .local_store = .{ .slot = id(1), .value = id(5) } });
        },
        .disjoint => code[13] = ins(t.unit, .{ .array_extend = .{ .array = id(5), .rhs = id(2) } }),
        .clear => code[13] = ins(t.unit, .{ .array_clear = .{ .target = .{ .slot = id(1) } } }),
        .reference_path => {
            code[10] = ins(t.unit, .{ .borrow_reserve = id(1) });
            code[11] = ins(t.unit, .{ .borrow_start = .{ .reservation = id(10), .index = null } });
            code[12] = ins(t.unit, .{ .reference_slot = id(11) });
            code[14] = ins(t.unsigned, .{ .array_len = id(9) });
        },
        .mutable_element => {
            code[10] = ins(t.integer, .{ .constant = t.zero });
            code[11] = ins(t.unit, .{ .borrow_reserve = id(1) });
            code[12] = ins(t.unit, .{ .borrow_start = .{ .reservation = id(11), .index = id(10) } });
            code[14] = ins(t.unsigned, .{ .array_len = id(9) });
        },
    }
    try t.publish(entry, &code);
    const conflict = switch (case) {
        .overwritten, .expired, .clone, .rebind_owner, .disjoint => false,
        else => true,
    };
    try t.expect(conflict);
}

test "IR-derived views local aliases snapshots overwrite subviews clone rebinding and OOM" {
    for (std.enums.values(ViewLocalCase)) |case| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewLocals, .{case});
}

fn testViewParameters(allocator: std.mem.Allocator, duplicate: bool, fresh: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{ t.array, t.view });
    var code = [_]Ir.Instruction{
        ins(t.array, .{ .parameter = 0 }),
        ins(t.array, .{ .array_literal = &.{} }),
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }),
        ins(t.view, .{ .parameter = 1 }), // Late materialization must not start the loan here.
        ins(t.unsigned, .{ .array_len = id(3) }),
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }),
        ins(t.view, .{ .parameter = 1 }),
        ins(t.unsigned, .{ .array_len = id(6) }),
        t.unitValue(),
    };
    if (duplicate) code[2] = t.unitValue() else {
        code[5] = t.unitValue();
        code[6] = t.unitValue();
        code[7] = t.unitValue();
    }
    if (fresh) {
        code[2] = ins(t.unit, .{ .array_extend = .{ .array = id(1), .rhs = id(0) } });
        code[5] = ins(t.unit, .{ .array_extend = .{ .array = id(1), .rhs = id(0) } });
    }
    try t.publish(entry, &code);
    try t.expect(!fresh);
}

test "IR-derived views incoming formals start at entry duplicate materialization and OOM" {
    for ([_]bool{ false, true }) |duplicate| for ([_]bool{ false, true }) |fresh| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewParameters, .{ duplicate, fresh });
    };
}

const ViewCallCase = enum { reader, writer, disjoint_writer, later_argument, callback, disjoint_callback, unknown };
fn testViewCalls(allocator: std.mem.Allocator, case: ViewCallCase) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const callback_ty = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const reader = try t.function(&.{t.view});
    try t.publish(reader, &.{ ins(t.view, .{ .parameter = 0 }), ins(t.unsigned, .{ .array_len = id(0) }), t.unitValue() });
    const writer = try t.function(&.{t.array});
    try t.publish(writer, &.{ ins(t.array, .{ .parameter = 0 }), ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(0) } }), t.unitValue() });
    const callback = try t.function(&.{});
    t.ir.functions.items[@backingInt(callback)].is_closure = true;
    const captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    t.ir.functions.items[@backingInt(callback)].captures = captures;
    try t.publish(callback, &.{ ins(t.array, .{ .capture_value = 0 }), ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(0) } }), t.unitValue() });
    const wrapper: ?Ir.FunctionId = if (case == .callback or case == .disjoint_callback) blk: {
        const function_id = try t.function(&.{ t.view, callback_ty });
        try t.publish(function_id, &.{ ins(t.view, .{ .parameter = 0 }), ins(callback_ty, .{ .parameter = 1 }), ins(t.unit, .{ .call = .{ .callee = id(1), .args = &.{} } }), ins(t.unsigned, .{ .array_len = id(0) }), t.unitValue() });
        break :blk function_id;
    } else null;
    const entry = try t.function(if (case == .unknown) &.{callback_ty} else &.{});
    var code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }),
        ins(t.array, .{ .array_literal = &.{} }),
        t.slice(0), // 2
        ins(t.ir.getFunction(reader).?.ty, .{ .function_ref = reader }),
        ins(t.unit, .{ .call = .{ .callee = id(3), .args = &.{id(2)} } }),
        ins(t.unsigned, .{ .array_len = id(2) }),
        t.unitValue(),
    };
    switch (case) {
        .reader => {},
        .writer, .disjoint_writer => {
            code[3] = ins(t.ir.getFunction(writer).?.ty, .{ .function_ref = writer });
            code[4] = ins(t.unit, .{ .call = .{ .callee = id(3), .args = if (case == .writer) &.{id(0)} else &.{id(1)} } });
        },
        .later_argument => {
            const pair = try t.function(&.{ t.view, t.array });
            try t.publish(pair, &.{t.unitValue()});
            code[1] = ins(t.integer, .{ .constant = t.zero });
            code[3] = ins(t.ir.getFunction(pair).?.ty, .{ .function_ref = pair });
            code[4] = ins(t.array, .{ .array_set = .{ .array = id(0), .index = id(1), .value = id(1) } });
            code[5] = ins(t.unit, .{ .call = .{ .callee = id(3), .args = &.{ id(2), id(4) } } });
        },
        .callback, .disjoint_callback => {
            code[3] = ins(callback_ty, .{ .closure_init = .{ .function = callback, .captures = if (case == .callback) &.{id(0)} else &.{id(1)} } });
            code[4] = ins(t.ir.getFunction(wrapper.?).?.ty, .{ .function_ref = wrapper.? });
            code[5] = ins(t.unit, .{ .call = .{ .callee = id(4), .args = &.{ id(2), id(3) } } });
        },
        .unknown => {
            code[3] = ins(callback_ty, .{ .parameter = 0 });
            code[4] = ins(t.unit, .{ .call = .{ .callee = id(3), .args = &.{} } });
        },
    }
    try t.publish(entry, &code);
    try t.expect(switch (case) {
        .reader, .disjoint_writer, .disjoint_callback => false,
        else => true,
    });
}

test "IR-derived views source-specific calls callback captures unknown effects and OOM" {
    for (std.enums.values(ViewCallCase)) |case| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewCalls, .{case});
    }
}

fn testViewBranches(allocator: std.mem.Allocator, joined_write: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{});
    const code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }), // 0
        ins(t.array, .{ .array_literal = &.{} }),
        t.slice(1),
        ins(t.view, .{ .local_slot = id(2) }),
        ins(t.boolean, .{ .constant = t.yes }),
        t.slice(0), // then 5
        ins(t.unit, .{ .local_store = .{ .slot = id(3), .value = id(5) } }),
        t.unitValue(),
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }), // else 8
        t.unitValue(),
        ins(t.unit, .{ .branch = .{ .condition = id(4), .then_start = 5, .else_start = 8, .then_value = id(7), .else_value = id(9) } }),
        if (joined_write) ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }) else t.unitValue(),
        ins(t.view, .{ .local_load = id(3) }),
        ins(t.unsigned, .{ .array_len = id(12) }),
        t.unitValue(),
    };
    try t.publish(entry, &code);
    try t.expect(joined_write);
}

fn testViewLoops(allocator: std.mem.Allocator, carried: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{});
    const code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }), // 0
        ins(t.array, .{ .local_slot = id(0) }),
        ins(t.array, .{ .local_load = id(1) }),
        ins(t.array, .{ .array_literal = &.{} }),
        t.slice(3),
        ins(t.view, .{ .local_slot = id(4) }), // Outer carrier.
        ins(t.boolean, .{ .constant = t.yes }), // condition 6
        ins(t.unit, .{ .array_extend = .{ .array = id(2), .rhs = id(3) } }), // body 7
        ins(t.view, .{ .local_load = id(5) }),
        ins(t.unsigned, .{ .array_len = id(8) }), // Uses previous iteration's descriptor.
        t.slice(2),
        if (carried) ins(t.unit, .{ .local_store = .{ .slot = id(5), .value = id(10) } }) else t.unitValue(),
        ins(t.unsigned, .{ .array_len = id(10) }),
        ins(t.unit, .loop_continue),
        ins(t.unit, .{ .loop = .{ .condition_start = 6, .body_start = 7, .condition = id(6), .body = id(13) } }),
        ins(t.view, .{ .local_load = id(5) }),
        ins(t.unsigned, .{ .array_len = id(15) }),
        t.unitValue(),
    };
    try t.publish(entry, &code);
    try t.expect(carried);
}

test "IR-derived views CFG sibling isolation joins loop carriers continue definition kills and OOM" {
    for ([_]bool{ false, true }) |variant| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewBranches, .{variant});
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewLoops, .{variant});
    }
}

fn testViewPriorLoans(allocator: std.mem.Allocator, reference: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{});
    const code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }),
        ins(t.array, .{ .local_slot = id(0) }),
        ins(t.integer, .{ .constant = t.zero }),
        if (reference) ins(t.unit, .{ .borrow_reserve = id(1) }) else ins(t.unit, .{ .array_loan = .{ .array = id(0), .mutable = true } }),
        if (reference) ins(t.unit, .{ .borrow_start = .{ .reservation = id(3), .index = id(2) } }) else t.unitValue(),
        t.slice(0),
        ins(t.unsigned, .{ .array_len = id(5) }),
        if (reference) ins(t.unit, .{ .borrow_store = .{ .borrow = id(4), .value = id(2), .path = &.{} } }) else ins(t.unit, .{ .loan_use = id(3) }),
        t.unitValue(),
    };
    try t.publish(entry, &code);
    try t.expect(true);
}

test "IR-derived views construction respects existing raw and traversal exclusive loans and OOM" {
    for ([_]bool{ false, true }) |reference| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewPriorLoans, .{reference});
}

const ViewChildCase = enum { child_write, projected_clear, parent_replace };
fn testViewChildren(allocator: std.mem.Allocator, case: ViewChildCase) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const outer = try t.ir.internType(.{ .array = .{ .child = t.array, .mutable = true } });
    const entry = try t.function(&.{});
    const code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }), // 0
        ins(outer, .{ .array_literal = &.{id(0)} }),
        ins(outer, .{ .local_slot = id(1) }),
        ins(t.integer, .{ .constant = t.zero }),
        ins(t.array, .{ .array_index = .{ .array = id(1), .index = id(3) } }),
        t.slice(4),
        if (case == .projected_clear) ins(t.unit, .{ .borrow_reserve = id(2) }) else t.unitValue(),
        if (case == .projected_clear) ins(t.unit, .{ .borrow_start = .{ .reservation = id(6), .index = id(3) } }) else t.unitValue(),
        switch (case) {
            .projected_clear => ins(t.unit, .{ .array_clear = .{ .target = .{ .borrow = id(7) } } }),
            .child_write => ins(t.array, .{ .array_set = .{ .array = id(0), .index = id(3), .value = id(3) } }),
            .parent_replace => ins(outer, .{ .array_set = .{ .array = id(1), .index = id(3), .value = id(0) } }),
        },
        ins(t.unsigned, .{ .array_len = id(5) }),
        t.unitValue(),
    };
    try t.publish(entry, &code);
    try t.expect(case != .parent_replace);
}

test "IR-derived views child owner projections clear and parent handle replacement under OOM" {
    for (std.enums.values(ViewChildCase)) |case| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewChildren, .{case});
}

fn testViewCallableElements(allocator: std.mem.Allocator, same: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const callback = try t.function(&.{});
    const callback_ty = t.ir.getFunction(callback).?.ty;
    t.ir.functions.items[@backingInt(callback)].is_closure = true;
    t.ir.functions.items[@backingInt(callback)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.publish(callback, &.{ ins(t.array, .{ .capture_value = 0 }), ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(0) } }), t.unitValue() });
    const callback_array = try t.ir.internType(.{ .array = .{ .child = callback_ty } });
    const callback_view = try t.ir.internType(.{ .array_view = callback_ty });
    const entry = try t.function(&.{});
    const code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }), // 0
        ins(t.array, .{ .array_literal = &.{} }),
        t.slice(0),
        ins(callback_ty, .{ .closure_init = .{ .function = callback, .captures = if (same) &.{id(0)} else &.{id(1)} } }),
        ins(callback_array, .{ .array_literal = &.{id(3)} }),
        ins(callback_view, .{ .array_view_slice = .{ .base = id(4), .start = null, .end = null } }),
        ins(t.integer, .{ .constant = t.zero }),
        ins(callback_ty, .{ .array_index = .{ .array = id(5), .index = id(6) } }),
        ins(t.unit, .{ .call = .{ .callee = id(7), .args = &.{} } }),
        ins(t.unsigned, .{ .array_len = id(2) }),
        t.unitValue(),
    };
    try t.publish(entry, &code);
    try t.expect(same);
}

test "IR-derived views retain indexed callable targets and captured owner provenance under OOM" {
    for ([_]bool{ false, true }) |same| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewCallableElements, .{same});
}

fn testViewFormatting(allocator: std.mem.Allocator, writes: bool, print: bool, reference: bool, traversal: bool, root_hook: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 7000, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{.{ .name = "items", .ty = t.array, .span = span }});
    const array = try t.ir.internType(.{ .array = .{ .child = record } });
    const view = try t.ir.internType(.{ .array_view = record });
    const text = try t.ir.internType(.string);
    const text_value = try t.ir.internConstant(.{ .ty = text, .value = .{ .string = "entry" } });
    const receiver = if (reference) try t.ir.internType(.{ .reference = .{ .child = record, .mutable = false } }) else record;
    const format_ty = try t.ir.internType(.{ .function = .{ .params = &.{receiver}, .result = text } });
    const formatter = try t.ir.addFunction("view_formatter", format_ty, span);
    try t.publish(formatter, &.{
        if (reference) ins(t.unit, .{ .reference_parameter = .{ .index = 0, .ty = receiver } }) else ins(record, .{ .parameter = 0 }),
        if (reference) ins(record, .{ .borrow_read = id(0) }) else ins(record, .{ .parameter = 0 }),
        if (writes) ins(t.array, .{ .field_read = .{ .base = id(1), .index = 0 } }) else ins(t.array, .{ .array_literal = &.{} }),
        ins(t.unit, .{ .array_extend = .{ .array = id(2), .rhs = id(2) } }),
        ins(text, .{ .constant = text_value }),
    });
    try t.ir.setTypeFormatting(record, "ViewEntry", formatter);
    const entry = try t.function(&.{});
    const code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }),
        if (traversal) ins(t.unit, .{ .array_loan = .{ .array = id(0), .mutable = false } }) else t.slice(0),
        ins(record, .{ .record_init = &.{id(0)} }),
        ins(array, .{ .array_literal = &.{id(2)} }),
        ins(view, .{ .array_view_slice = .{ .base = id(3), .start = null, .end = null } }),
        if (print) ins(t.unit, .{ .print = .{ .args = &.{id(if (root_hook) 2 else 4)}, .newline = false } }) else ins(text, .{ .to_string = id(if (root_hook) 2 else 4) }),
        if (traversal) ins(t.unit, .{ .loan_use = id(1) }) else ins(t.unsigned, .{ .array_len = id(1) }),
        t.unitValue(),
    };
    try t.publish(entry, &code);
    try t.expect(writes);
}

test "IR-derived views formatting hooks are checked for printing and conversion under OOM" {
    for ([_]bool{ false, true }) |writes| for ([_]bool{ false, true }) |print| {
        for ([_]bool{ false, true }) |reference| for ([_]bool{ false, true }) |traversal| {
            for ([_]bool{ false, true }) |root_hook| {
                try testViewFormatting(std.testing.allocator, writes, print, reference, traversal, root_hook);
            }
        };
    };
    // Exercise every behavior above once; allocation cleanup only needs a small
    // representative set rather than another sweep for each consumer/loan pair.
    for ([_]bool{ false, true }) |writes| {
        for ([_]bool{ false, true }) |print| {
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewFormatting, .{ writes, print, false, false, false });
        }
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewFormatting, .{ writes, false, true, false, false });
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewFormatting, .{ writes, true, true, true, true });
    }
}

fn testReadonlyOperatorArrayAliases(allocator: std.mem.Allocator, writes: bool, traversal: bool, mode: usize) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const boolean = try t.ir.internType(.boolean);
    const yes = try t.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
    const record = try t.ir.internType(.{ .record = .{ .identity = 7301, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{.{ .name = "items", .ty = t.array, .span = span }});
    const receiver = try t.ir.internType(.{ .reference = .{ .child = record, .mutable = false } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{ receiver, receiver }, .result = boolean } });
    const comparator = try t.ir.addFunction("readonly_array_compare", signature, span);
    try t.publish(comparator, &.{
        ins(t.unit, .{ .reference_parameter = .{ .index = 0, .ty = receiver } }),
        ins(record, .{ .borrow_read = id(0) }),
        if (writes) ins(t.array, .{ .field_read = .{ .base = id(1), .index = 0 } }) else ins(t.array, .{ .array_literal = &.{} }),
        ins(t.unit, .{ .array_extend = .{ .array = id(2), .rhs = id(2) } }),
        ins(boolean, .{ .constant = yes }),
    });
    try t.ir.setTypeEquality(record, comparator);
    const array = try t.ir.internType(.{ .array = .{ .child = record } });
    const view = try t.ir.internType(.{ .array_view = record });
    const entry = try t.function(&.{});
    try t.publish(entry, &.{
        ins(t.array, .{ .array_literal = &.{} }),
        if (traversal) ins(t.unit, .{ .array_loan = .{ .array = id(0), .mutable = false } }) else t.slice(0),
        ins(record, .{ .record_init = &.{id(0)} }),
        ins(array, .{ .array_literal = &.{id(2)} }),
        ins(view, .{ .array_view_slice = .{ .base = id(3), .start = null, .end = null } }),
        ins(if (mode >= 3) record else boolean, switch (mode) {
            0 => .{ .binary = .{ .op = .eq, .lhs = id(2), .rhs = id(2) } },
            1 => .{ .binary = .{ .op = .eq, .lhs = id(3), .rhs = id(3) } },
            2 => .{ .array_contains = .{ .array = id(3), .value = id(2) } },
            else => .{ .extremum = .{ .maximum = false, .array = mode != 3, .args = if (mode == 3) &.{ id(2), id(2) } else if (mode == 4) &.{id(3)} else &.{id(4)}, .comparator = comparator } },
        }),
        if (traversal) ins(t.unit, .{ .loan_use = id(1) }) else ins(t.unsigned, .{ .array_len = id(1) }),
        t.unitValue(),
    });
    try t.expect(writes);
}

test "readonly operator source free array aliases preserve safe unsafe view and traversal effects under OOM" {
    for ([_]bool{ false, true }) |writes| for ([_]bool{ false, true }) |traversal| {
        for (0..6) |mode| try testReadonlyOperatorArrayAliases(std.testing.allocator, writes, traversal, mode);
    };
    for ([_]bool{ false, true }) |writes| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyOperatorArrayAliases, .{ writes, false, 1 });
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyOperatorArrayAliases, .{ writes, true, 5 });
    }
}

fn testReferenceFormattingCallback(allocator: std.mem.Allocator, writes: bool, traversal: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callback_ty = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const callback = try t.ir.addFunction("format_callback", callback_ty, span);
    t.ir.functions.items[@backingInt(callback)].is_closure = true;
    t.ir.functions.items[@backingInt(callback)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.publish(callback, &.{
        if (writes) ins(t.array, .{ .capture_value = 0 }) else ins(t.array, .{ .array_literal = &.{} }),
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(0) } }),
        t.unitValue(),
    });
    const record = try t.ir.internType(.{ .record = .{ .identity = 7001, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{.{ .name = "callback", .ty = callback_ty, .span = span }});
    const reference = try t.ir.internType(.{ .reference = .{ .child = record, .mutable = false } });
    const text = try t.ir.internType(.string);
    const literal = try t.ir.internConstant(.{ .ty = text, .value = .{ .string = "callback" } });
    const formatter_ty = try t.ir.internType(.{ .function = .{ .params = &.{reference}, .result = text } });
    const formatter = try t.ir.addFunction("reference_callback_formatter", formatter_ty, span);
    try t.publish(formatter, &.{
        ins(t.unit, .{ .reference_parameter = .{ .index = 0, .ty = reference } }),
        ins(record, .{ .borrow_read = id(0) }),
        ins(callback_ty, .{ .field_read = .{ .base = id(1), .index = 0 } }),
        ins(t.unit, .{ .call = .{ .callee = id(2), .args = &.{} } }),
        ins(text, .{ .constant = literal }),
    });
    try t.ir.setTypeFormatting(record, "CallbackEntry", formatter);
    const entry = try t.function(&.{});
    try t.publish(entry, &.{
        ins(t.array, .{ .array_literal = &.{} }),
        if (traversal) ins(t.unit, .{ .array_loan = .{ .array = id(0), .mutable = false } }) else t.slice(0),
        ins(callback_ty, .{ .closure_init = .{ .function = callback, .captures = &.{id(0)} } }),
        ins(record, .{ .record_init = &.{id(2)} }),
        ins(text, .{ .to_string = id(3) }),
        if (traversal) ins(t.unit, .{ .loan_use = id(1) }) else ins(t.unsigned, .{ .array_len = id(1) }),
        t.unitValue(),
    });
    var effects = try CallEffects.init(allocator, &t.ir);
    defer effects.deinit();
    const targets = effects.flow.possibleCallees(t.ir.getFunction(formatter).?.body.?, id(2)) orelse return error.TestExpectedEqual;
    try std.testing.expect(targets[@backingInt(callback)]);
    try t.expect(writes);
}

test "readonly reference formatting preserves hidden callback aliases across live views and traversal under OOM" {
    for ([_]bool{ false, true }) |writes| for ([_]bool{ false, true }) |traversal| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceFormattingCallback, .{ writes, traversal });
    };
}

const ViewUseCase = enum { length, index, iteration_length, equal_length, print, text, clone, extremum };
fn testViewConsumers(allocator: std.mem.Allocator, case: ViewUseCase) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const text = try t.ir.internType(.string);
    const entry = try t.function(&.{});
    const code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }),
        t.slice(0),
        ins(t.integer, .{ .constant = t.zero }),
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(0) } }),
        switch (case) {
            .length => ins(t.unsigned, .{ .array_len = id(1) }),
            .index => ins(t.integer, .{ .array_index = .{ .array = id(1), .index = id(2) } }),
            .iteration_length => ins(t.integer, .{ .iteration_len = id(1) }),
            .equal_length => ins(t.boolean, .{ .iteration_equal_length = .{ .lhs = id(1), .rhs = id(0) } }),
            .print => ins(t.unit, .{ .print = .{ .args = &.{id(1)}, .newline = false } }),
            .text => ins(text, .{ .to_string = id(1) }),
            .clone => ins(t.array, .{ .value_clone = id(1) }),
            .extremum => ins(t.integer, .{ .extremum = .{ .maximum = false, .array = true, .args = &.{id(1)} } }),
        },
        t.unitValue(),
    };
    try t.publish(entry, &code);
    try t.expect(true);
}

test "IR-derived views every runtime consumer retains its loan without markers under OOM" {
    for (std.enums.values(ViewUseCase)) |case| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewConsumers, .{case});
}

fn testViewByteConsumer(allocator: std.mem.Allocator, expired: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const byte = try t.ir.internType(.{ .integer = .{ .bits = 8, .signedness = .unsigned } });
    const array = try t.ir.internType(.{ .array = .{ .child = byte, .mutable = true } });
    const view = try t.ir.internType(.{ .array_view = byte });
    const text = try t.ir.internType(.string);
    const entry = try t.function(&.{});
    var code = [_]Ir.Instruction{
        ins(array, .{ .array_literal = &.{} }),
        ins(view, .{ .array_view_slice = .{ .base = id(0), .start = null, .end = null } }),
        ins(view, .{ .array_view_slice = .{ .base = id(1), .start = null, .end = null } }),
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(0) } }),
        ins(text, .{ .bytes_to_string = id(2) }),
        t.unitValue(),
    };
    if (expired) std.mem.swap(Ir.Instruction, &code[3], &code[4]);
    try t.publish(entry, &code);
    try t.expect(!expired);
}

test "IR-derived views byte copy read consumer retains loans and honors last use under OOM" {
    for ([_]bool{ false, true }) |expired| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewByteConsumer, .{expired});
}

fn testViewReferenceParameters(allocator: std.mem.Allocator, expired: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const reference = try t.ir.internType(.{ .reference = .{ .child = t.integer, .mutable = true } });
    const entry = try t.function(&.{ t.view, reference });
    var code = [_]Ir.Instruction{
        ins(t.unit, .{ .reference_parameter = .{ .index = 1, .ty = reference } }),
        ins(t.integer, .{ .constant = t.zero }),
        ins(t.unit, .{ .borrow_store = .{ .borrow = id(0), .value = id(1), .path = &.{} } }),
        ins(t.view, .{ .parameter = 0 }),
        ins(t.unsigned, .{ .array_len = id(3) }),
        t.unitValue(),
    };
    if (expired) {
        code[2] = ins(t.view, .{ .parameter = 0 });
        code[3] = ins(t.unsigned, .{ .array_len = id(2) });
        code[4] = ins(t.unit, .{ .borrow_store = .{ .borrow = id(0), .value = id(1), .path = &.{} } });
    }
    try t.publish(entry, &code);
    try t.expect(!expired);
}

test "IR-derived views incoming scalar references may designate elements and respect last use under OOM" {
    for ([_]bool{ false, true }) |expired| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewReferenceParameters, .{expired});
}

const ViewMergeCase = enum { sibling, left, right, ignored, arm_tail, effect_tail, later_argument, preexisting, empty, terminal, nested };
fn testViewMerge(allocator: std.mem.Allocator, case: ViewMergeCase) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{});
    var code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }), // 0
        ins(t.array, .{ .array_literal = &.{} }),
        t.slice(0), // preexisting inputs, normally unused
        t.slice(1),
        ins(t.boolean, .{ .constant = t.yes }),
        ins(t.unit, .{ .array_extend = .{ .array = id(1), .rhs = id(0) } }), // then 5
        t.slice(0),
        t.unitValue(), // tail after the selected value
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }), // else 8
        t.slice(1),
        t.unitValue(),
        ins(t.view, .{ .branch = .{ .condition = id(4), .then_start = 5, .else_start = 8, .then_value = id(6), .else_value = id(9) } }),
        t.unitValue(), // 12 joined mutation
        ins(t.unsigned, .{ .array_len = id(11) }),
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }), // after last use
        t.unitValue(),
    };
    switch (case) {
        .sibling => {},
        .left, .right => code[12] = ins(t.unit, .{ .array_extend = .{ .array = id(if (case == .left) 0 else 1), .rhs = id(1) } }),
        .ignored => code[13] = t.unitValue(),
        .arm_tail => {
            code[7] = ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } });
            code[13] = t.unitValue(); // Even an unused result must reach the exit intact.
        },
        .effect_tail => {
            const writer = try t.function(&.{t.array});
            try t.publish(writer, &.{ ins(t.array, .{ .parameter = 0 }), ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(0) } }), t.unitValue() });
            code[2] = ins(t.ir.getFunction(writer).?.ty, .{ .function_ref = writer });
            code[7] = ins(t.unit, .{ .call = .{ .callee = id(2), .args = &.{id(0)} } });
            code[13] = t.unitValue();
        },
        .later_argument => {
            const pair = try t.function(&.{ t.view, t.array });
            try t.publish(pair, &.{t.unitValue()});
            code[2] = ins(t.ir.getFunction(pair).?.ty, .{ .function_ref = pair });
            code[3] = ins(t.integer, .{ .constant = t.zero });
            code[12] = ins(t.array, .{ .array_set = .{ .array = id(0), .index = id(3), .value = id(3) } });
            code[13] = ins(t.unit, .{ .call = .{ .callee = id(2), .args = &.{ id(11), id(12) } } });
        },
        .preexisting => {
            code[11].op.branch.then_value = id(2);
            code[11].op.branch.else_value = id(3);
        },
        .empty => {
            // No then instructions: the dispatch-to-merge edge selects input 2.
            code[11].op.branch.then_start = 8;
            code[11].op.branch.then_value = id(2);
        },
        .terminal => {
            code[7] = ins(t.unit, .{ .return_value = null });
            code[11].op.branch.then_value = id(7);
        },
        .nested => {
            code[5] = ins(t.boolean, .{ .constant = t.yes });
            // Empty nested arms select already-existing values.
            code[6] = ins(t.view, .{ .branch = .{ .condition = id(5), .then_start = 6, .else_start = 6, .then_value = id(2), .else_value = id(3) } });
            code[12] = ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } });
        },
    }
    try t.publish(entry, &code);
    try t.expect(switch (case) {
        .left, .right, .arm_tail, .effect_tail, .later_argument, .nested => true,
        else => false,
    });
}

test "view-valued merges edge-specific siblings preexisting empty terminal nested ignored and OOM" {
    for (std.enums.values(ViewMergeCase)) |case| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewMerge, .{case});
}

fn testViewLoopMerge(allocator: std.mem.Allocator, source: u32, expired: bool, tail: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{});
    var code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }), // 0
        ins(t.array, .{ .array_literal = &.{} }),
        ins(t.boolean, .{ .constant = t.yes }), // condition 2
        t.slice(0), // body 3
        t.unitValue(),
        ins(t.unit, .{ .loop_break = id(3) }),
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }), // else 6: sibling of break
        t.slice(1),
        t.unitValue(),
        ins(t.view, .{ .loop = .{ .condition_start = 2, .body_start = 3, .condition = id(2), .body = id(5), .else_start = 6, .else_value = id(7) } }),
        t.unitValue(),
        ins(t.unsigned, .{ .array_len = id(9) }),
        ins(t.unit, .{ .array_extend = .{ .array = id(source), .rhs = id(1) } }),
        t.unitValue(),
    };
    if (!expired) code[10] = ins(t.unit, .{ .array_extend = .{ .array = id(source), .rhs = id(1) } });
    if (tail) {
        code[if (source == 0) @as(usize, 4) else 8] = ins(t.unit, .{ .array_extend = .{ .array = id(source), .rhs = id(1) } });
        code[10] = t.unitValue();
        code[11] = t.unitValue(); // Ignored loop result still evaluates/copies its input.
    }
    try t.publish(entry, &code);
    try t.expect(tail or !expired);
}

test "view-valued merges loop break else sources last use ignored payload tails and OOM" {
    for ([_]u32{ 0, 1 }) |source| for ([_]bool{ false, true }) |expired| for ([_]bool{ false, true }) |tail| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewLoopMerge, .{ source, expired, tail });
    };
}

fn testViewMergeDelayedParameter(allocator: std.mem.Allocator, expired: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{ t.array, t.view });
    var code = [_]Ir.Instruction{
        ins(t.array, .{ .parameter = 0 }),
        ins(t.array, .{ .array_literal = &.{} }),
        t.unitValue(),
        ins(t.boolean, .{ .constant = t.yes }),
        ins(t.view, .{ .parameter = 1 }), // then: delayed formal
        t.slice(1), // else: independent fresh owner
        ins(t.view, .{ .branch = .{ .condition = id(3), .then_start = 4, .else_start = 5, .then_value = id(4), .else_value = id(5) } }),
        ins(t.unsigned, .{ .array_len = id(6) }),
        t.unitValue(),
    };
    code[if (expired) @as(usize, 8) else 2] = ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } });
    try t.publish(entry, &code);
    try t.expect(!expired);
}

test "view-valued merges retain delayed formal roots at entry and expire under OOM" {
    for ([_]bool{ false, true }) |expired| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewMergeDelayedParameter, .{expired});
}

fn testViewCarriedMerge(allocator: std.mem.Allocator, carried: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{});
    const code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }), // 0
        ins(t.array, .{ .array_literal = &.{} }),
        t.slice(1),
        ins(t.view, .{ .local_slot = id(2) }),
        ins(t.boolean, .{ .constant = t.yes }), // condition 4
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }), // body 5
        ins(t.view, .{ .local_load = id(3) }),
        ins(t.unsigned, .{ .array_len = id(6) }), // previous iteration's result
        ins(t.boolean, .{ .constant = t.yes }),
        t.slice(0), // then 9: reexecuted constructor must not kill slot aliases
        t.slice(1), // else 10
        ins(t.view, .{ .branch = .{ .condition = id(8), .then_start = 9, .else_start = 10, .then_value = id(9), .else_value = id(10) } }),
        if (carried) ins(t.unit, .{ .local_store = .{ .slot = id(3), .value = id(11) } }) else t.unitValue(),
        ins(t.unit, .loop_continue),
        ins(t.unit, .{ .loop = .{ .condition_start = 4, .body_start = 5, .condition = id(4), .body = id(13) } }),
        ins(t.view, .{ .local_load = id(3) }),
        ins(t.unsigned, .{ .array_len = id(15) }),
        t.unitValue(),
    };
    try t.publish(entry, &code);
    try t.expect(carried);
}

test "view-valued merges preserve loop-carried outer slot aliases across reexecution under OOM" {
    for ([_]bool{ false, true }) |carried| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewCarriedMerge, .{carried});
}

fn testViewNestedBreaks(allocator: std.mem.Allocator, source: u32, expired: bool, ignored_tail: bool) !void {
    var t = try ViewTests.init(allocator);
    defer t.ir.deinit();
    const id = ViewTests.id;
    const ins = ViewTests.ins;
    const entry = try t.function(&.{});
    var code = [_]Ir.Instruction{
        ins(t.array, .{ .array_literal = &.{} }), // 0
        ins(t.array, .{ .array_literal = &.{} }),
        ins(t.boolean, .{ .constant = t.yes }), // unconditional loop condition
        ins(t.boolean, .{ .constant = t.yes }), // body / nested branch condition
        t.slice(0), // then 4
        t.unitValue(),
        ins(t.unit, .{ .loop_break = id(4) }),
        ins(t.unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }), // else 7
        t.slice(1),
        t.unitValue(),
        ins(t.unit, .{ .loop_break = id(8) }),
        ins(t.unit, .{ .branch = .{ .condition = id(3), .then_start = 4, .else_start = 7, .then_value = id(6), .else_value = id(10), .returns = true } }),
        ins(t.view, .{ .loop = .{ .condition_start = 2, .body_start = 3, .condition = id(2), .body = id(11), .unconditional = true } }),
        t.unitValue(),
        ins(t.unsigned, .{ .array_len = id(12) }),
        ins(t.unit, .{ .array_extend = .{ .array = id(source), .rhs = id(1) } }),
        t.unitValue(),
    };
    if (!expired) code[13] = ins(t.unit, .{ .array_extend = .{ .array = id(source), .rhs = id(1) } });
    if (ignored_tail) {
        code[if (source == 0) @as(usize, 5) else 9] = ins(t.unit, .{ .array_extend = .{ .array = id(source), .rhs = id(1) } });
        code[13] = t.unitValue();
        code[14] = t.unitValue();
    }
    try t.publish(entry, &code);
    try t.expect(ignored_tail or !expired);
}

test "view-valued merges nested terminal arms route multiple breaks to unconditional loop under OOM" {
    for ([_]u32{ 0, 1 }) |source| for ([_]bool{ false, true }) |expired| for ([_]bool{ false, true }) |ignored_tail| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewNestedBreaks, .{ source, expired, ignored_tail });
    };
}
