//! Authorization for moving an element out of a private consuming cursor.
//! Structural/type verification must run first. This deliberately recognizes a
//! small canonical loop, rather than trusting frontend ownership annotations.
const std = @import("std");
const Ir = @import("Ir.zig");
const TestAllocations = @import("TestAllocations.zig");
const Module = @import("Module.zig");
const Lowering = @import("Lowering.zig");
const Ownership = @import("Ownership.zig");
const MoveCheck = @import("MoveCheck.zig");
const OwnedIteration = @This();

allocator: std.mem.Allocator,
sources: []Source,
elements: []?Element,

pub const Source = struct {
    loan: Ir.ValueId,
    value: Ir.ValueId,
    loop: Ir.ValueId,
    body_element: Ir.ValueId,
    continuation_element: ?Ir.ValueId,
};
pub const Element = struct { source: usize, initialize: bool };

pub fn init(allocator: std.mem.Allocator, ir: *const Ir, body: Ir.Body) Ir.VerifyError!OwnedIteration {
    var count: usize = 0;
    for (body.instructions) |instruction| {
        if (instruction.op == .array_loan and instruction.op.array_loan.consuming) count += 1;
    }
    const sources = try allocator.alloc(Source, count);
    errdefer allocator.free(sources);
    const elements = try allocator.alloc(?Element, body.instructions.len);
    errdefer allocator.free(elements);
    @memset(elements, null);
    var self: OwnedIteration = .{ .allocator = allocator, .sources = sources, .elements = elements };
    var next: usize = 0;
    for (body.instructions, 0..) |instruction, i| {
        if (instruction.op != .array_loan or !instruction.op.array_loan.consuming) continue;
        sources[next] = try self.validateSource(ir, body, i, next);
        for (sources[0..next]) |previous| {
            if (previous.value == sources[next].value) return error.InvalidOwnershipAccess;
        }
        next += 1;
    }
    for (body.instructions) |instruction| {
        if (!instruction.iteration_binding) continue;
        if (instruction.op != .local_slot or instruction.boxed or instruction.traversal_snapshot)
            return error.InvalidOwnershipAccess;
        const operand = @backingInt(instruction.op.local_slot);
        if (operand >= elements.len or elements[operand] == null) return error.InvalidOwnershipAccess;
    }
    return self;
}

pub fn deinit(self: *OwnedIteration) void {
    self.allocator.free(self.sources);
    self.allocator.free(self.elements);
    self.* = undefined;
}

fn id(index: usize) Ir.ValueId {
    return @fromBackingInt(@intCast(index));
}

fn opAt(body: Ir.Body, value: Ir.ValueId) Ir.Operation {
    return body.instructions[@backingInt(value)].op;
}

fn integerConstant(ir: *const Ir, body: Ir.Body, value: Ir.ValueId, expected: i128) bool {
    const op = opAt(body, value);
    if (op != .constant) return false;
    const constant = ir.getConstant(op.constant) orelse return false;
    return constant.value == .signed_integer and constant.value.signed_integer == expected;
}

fn validateSource(self: *OwnedIteration, ir: *const Ir, body: Ir.Body, loan_index: usize, source_index: usize) Ir.VerifyError!Source {
    const loan = body.instructions[loan_index].op.array_loan;
    if (loan.mutable) return error.InvalidOwnershipAccess;
    const source_type = ir.getType(body.instructions[@backingInt(loan.array)].ty) orelse return error.InvalidOwnershipAccess;
    if (source_type != .array or body.result == loan.array or body.result == id(loan_index)) return error.InvalidOwnershipAccess;
    var use: ?usize = null;
    for (body.instructions, 0..) |instruction, i| {
        const n = occurrences(instruction.op, id(loan_index));
        if (n == 0) continue;
        if (n != 1 or instruction.op != .loan_use or use != null) return error.InvalidOwnershipAccess;
        use = i;
    }
    const use_index = use orelse return error.InvalidOwnershipAccess;
    const owner = Ir.enclosingLoop(body, use_index) orelse return error.InvalidOwnershipAccess;
    const loop = body.instructions[owner].op.loop;
    const cont_start = loop.continuation_start orelse return error.InvalidOwnershipAccess;
    const end = loop.else_start orelse owner;
    if (loop.unconditional or loan_index >= loop.condition_start or use_index >= loop.body_start or
        loop.continuation == null)
        return error.InvalidOwnershipAccess;
    for (body.instructions[loop.condition_start..loop.body_start]) |instruction| switch (instruction.op) {
        .loan_use, .local_load, .binary, .constant => {},
        else => return error.InvalidOwnershipAccess,
    };
    const condition = opAt(body, loop.condition);
    if (condition != .binary or condition.binary.op != .lt or condition.binary.enum_tag) return error.InvalidOwnershipAccess;
    const left = opAt(body, condition.binary.lhs);
    const right = opAt(body, condition.binary.rhs);
    if (left != .local_load or right != .iteration_len or
        @backingInt(condition.binary.lhs) < loop.condition_start or @backingInt(condition.binary.rhs) >= loop.condition_start)
        return error.InvalidOwnershipAccess;
    const driver = right.iteration_len;
    const driver_type = ir.getType(body.instructions[@backingInt(driver)].ty) orelse return error.InvalidOwnershipAccess;
    if (driver_type != .array) return error.InvalidOwnershipAccess;
    const progress = try zipProgress(ir, body, owner, left.local_load);
    const driver_store = progress.driver_store;

    try privateCounter(body, owner, left.local_load, driver_store, driver, progress.guard);
    if (driver != loan.array and !assertedEqualLength(body, owner, driver, loan.array))
        return error.InvalidOwnershipAccess;

    // Discover the source's cursor from its body selector, not from metadata or
    // the driver's cursor: zip followers have independent counter storage.
    var counter: ?Ir.ValueId = null;
    for (body.instructions[loop.body_start..cont_start]) |instruction| {
        if (instruction.op != .array_index or instruction.op.array_index.array != loan.array) continue;
        const index = opAt(body, instruction.op.array_index.index);
        if (index != .local_load) return error.InvalidOwnershipAccess;
        counter = index.local_load;
        break;
    }
    const source_counter = counter orelse return error.InvalidOwnershipAccess;
    if ((driver == loan.array) != (source_counter == left.local_load)) return error.InvalidOwnershipAccess;
    const store_index = if (progress.guard) |guard| guarded: {
        if (source_counter == left.local_load) break :guarded driver_store;
        const store = try counterStore(ir, body, owner, source_counter, guard);
        if (store - 3 < body.instructions[guard].op.branch.then_start) return error.InvalidOwnershipAccess;
        break :guarded store;
    } else unconditional: {
        if (source_counter == left.local_load) break :unconditional driver_store;
        const store = try counterStore(ir, body, owner, source_counter, owner);
        if (store <= driver_store) return error.InvalidOwnershipAccess;
        // Legacy straight-line zip cursors must all advance before user code.
        for (body.instructions[driver_store - 3 .. store + 1]) |compiler| switch (compiler.op) {
            .local_load, .constant, .binary, .local_store, .string_next, .assertion => {},
            else => return error.InvalidOwnershipAccess,
        };
        break :unconditional store;
    };
    try privateCounter(body, owner, source_counter, store_index, loan.array, progress.guard);
    for (body.instructions[cont_start..end], cont_start..) |instruction, i| {
        if (instruction.op == .loop_continue and Ir.enclosingLoop(body, i) == owner and
            i <= (progress.guard orelse @max(driver_store, store_index))) return error.InvalidOwnershipAccess;
    }

    var body_element: ?Ir.ValueId = null;
    var continuation_element: ?Ir.ValueId = null;
    for (body.instructions, 0..) |instruction, i| {
        const uses = occurrences(instruction.op, loan.array);
        if (uses == 0) continue;
        switch (instruction.op) {
            .array_loan => if (i != loan_index or uses != 1) return error.InvalidOwnershipAccess,
            .iteration_len => if (i >= loop.condition_start) return error.InvalidOwnershipAccess,
            .iteration_equal_length => if (i >= loan_index) return error.InvalidOwnershipAccess,
            .array_index => |select| {
                if (uses != 1 or Ir.enclosingLoop(body, i) != owner or i < loop.body_start or i >= end or
                    instruction.boxed or instruction.traversal_snapshot) return error.InvalidOwnershipAccess;
                const start = if (i < cont_start) loop.body_start else cont_start;
                const index = opAt(body, select.index);
                if (index != .local_load or index.local_load != source_counter or @backingInt(select.index) < start or
                    !inertPrefix(body, start, i) or !plainRegion(body, start, i, owner)) return error.InvalidOwnershipAccess;
                const element = if (i < cont_start) &body_element else &continuation_element;
                if (element.* != null) return error.InvalidOwnershipAccess;
                element.* = id(i);
            },
            else => return error.InvalidOwnershipAccess,
        }
    }
    const selected = body_element orelse return error.InvalidOwnershipAccess;

    try self.registerElement(body, selected, source_index, true);
    if (continuation_element) |element| try self.registerElement(body, element, source_index, false);
    return .{ .loan = id(loan_index), .value = loan.array, .loop = id(owner), .body_element = selected, .continuation_element = continuation_element };
}

// Each array cursor advances in a four-instruction canonical increment. The
// caller proves that its prefix cannot bypass it, either unconditionally or in
// the exact zip guard's then arm. Private counters cannot be reset afterwards.
fn counterStore(ir: *const Ir, body: Ir.Body, owner: usize, counter: Ir.ValueId, region_end: usize) Ir.VerifyError!usize {
    const loop = body.instructions[owner].op.loop;
    const start = loop.continuation_start.?;
    const end = loop.else_start orelse owner;
    if (body.result == counter) return error.InvalidOwnershipAccess;
    const instruction = body.instructions[@backingInt(counter)];
    const ty = ir.getType(instruction.ty) orelse return error.InvalidOwnershipAccess;
    if (ty != .integer or ty.integer.signedness != .signed or ty.integer.bits != Ir.native_pointer_bits or
        instruction.op != .local_slot or instruction.boxed or instruction.traversal_snapshot or instruction.iteration_binding or
        @backingInt(counter) >= loop.condition_start or !integerConstant(ir, body, instruction.op.local_slot, 0))
        return error.InvalidOwnershipAccess;
    var found: ?usize = null;
    for (body.instructions, 0..) |candidate, i| {
        if (candidate.op != .local_store or candidate.op.local_store.slot != counter) continue;
        if (found != null or i < start + 3 or i >= end or i >= region_end or Ir.enclosingLoop(body, i) != owner or
            !plainRegion(body, start, i, region_end)) return error.InvalidOwnershipAccess;
        const store = candidate.op.local_store;
        if (store.value != id(i - 1)) return error.InvalidOwnershipAccess;
        const add = body.instructions[i - 1].op;
        const load = body.instructions[i - 3].op;
        if (add != .binary or add.binary.op != .add or add.binary.enum_tag or add.binary.lhs != id(i - 3) or
            add.binary.rhs != id(i - 2) or !integerConstant(ir, body, id(i - 2), 1) or
            load != .local_load or load.local_load != counter) return error.InvalidOwnershipAccess;
        found = i;
    }
    return found orelse error.InvalidOwnershipAccess;
}

fn validateCounter(ir: *const Ir, body: Ir.Body, owner: usize, counter: Ir.ValueId) Ir.VerifyError!usize {
    const store = try counterStore(ir, body, owner, counter, owner);
    const start = body.instructions[owner].op.loop.continuation_start.?;
    // Single-range lowering recreates the old element, advances the cursor,
    // then evaluates arbitrary user continuation code. The store is top-level
    // and nothing in its inert prefix can jump over it or invoke user code.
    if (!inertPrefix(body, start, store - 3)) return error.InvalidOwnershipAccess;
    return store;
}

const Progress = struct { driver_store: usize, guard: ?usize = null };

// BodyChecker's zip continuation reloads bindings, advances the driver, then
// tests its NEW cursor with the very same bound as the next loop condition.
// Followers advance only in the nonempty then arm; the empty else arm already
// implies exhaustion. User effects/continues after the merge cannot invalidate
// this implication because both cursor slots and their loaded SSA are private.
fn zipProgress(ir: *const Ir, body: Ir.Body, owner: usize, driver_counter: Ir.ValueId) Ir.VerifyError!Progress {
    const loop = body.instructions[owner].op.loop;
    const start = loop.continuation_start.?;
    const end = loop.else_start orelse owner;
    const store = try counterStore(ir, body, owner, driver_counter, owner);
    const condition = opAt(body, loop.condition).binary;
    if (store + 3 < end) {
        const load = body.instructions[store + 1].op;
        const more = body.instructions[store + 2].op;
        if (load == .local_load and load.local_load == driver_counter and more == .binary and
            more.binary.op == .lt and !more.binary.enum_tag and more.binary.lhs == id(store + 1) and more.binary.rhs == condition.rhs)
        {
            for (body.instructions[store + 3 .. end], store + 3..) |instruction, merge| {
                if (instruction.op != .branch) continue;
                const branch = instruction.op.branch;
                if (branch.condition != id(store + 2) or branch.then_start != store + 3 or
                    branch.else_start != merge or branch.else_value != null or branch.returns or merge == store + 3) continue;
                if (!plainRegion(body, start, merge, owner) or !inertPrefix(body, start, store - 3))
                    return error.InvalidOwnershipAccess;
                for (body.instructions[start .. merge + 1], start..) |control, i| {
                    if (control.op == .loop_continue and Ir.enclosingLoop(body, i) == owner) return error.InvalidOwnershipAccess;
                }
                return .{ .driver_store = store, .guard = merge };
            }
        }
    }
    return .{ .driver_store = try validateCounter(ir, body, owner, driver_counter) };
}

fn privateCounter(body: Ir.Body, owner: usize, counter: Ir.ValueId, store: usize, source: Ir.ValueId, guard: ?usize) Ir.VerifyError!void {
    const loop = body.instructions[owner].op.loop;
    for (body.instructions, 0..) |instruction, i| {
        const uses = occurrences(instruction.op, counter);
        if (uses == 0) continue;
        if (uses != 1) return error.InvalidOwnershipAccess;
        if (i == store) continue;
        if (instruction.op != .local_load or body.result == id(i)) return error.InvalidOwnershipAccess;
        for (body.instructions, 0..) |consumer, j| {
            const n = occurrences(consumer.op, id(i));
            if (n == 0) continue;
            const allowed = switch (consumer.op) {
                .binary => |b| (id(j) == loop.condition and b.lhs == id(i)) or (j == store - 1 and b.lhs == id(i)) or
                    (guard != null and id(j) == body.instructions[guard.?].op.branch.condition and b.lhs == id(i)),
                .array_index => |a| a.array == source and a.index == id(i),
                // Non-consuming array drivers may bind elements by reference.
                .borrow_start => |b| b.index == id(i),
                else => false,
            };
            if (!allowed or n != 1) return error.InvalidOwnershipAccess;
        }
    }
}

fn assertedEqualLength(body: Ir.Body, owner: usize, driver: Ir.ValueId, follower: Ir.ValueId) bool {
    const loop = body.instructions[owner].op.loop;
    var first_loan: usize = loop.condition_start;
    for (body.instructions[loop.condition_start..loop.body_start]) |instruction| {
        if (instruction.op == .loan_use) first_loan = @min(first_loan, @backingInt(instruction.op.loan_use));
    }
    for (body.instructions[0..first_loan], 0..) |instruction, i| {
        if (instruction.op != .assertion) continue;
        const comparison = instruction.op.assertion.condition;
        const op = opAt(body, comparison);
        if (op != .iteration_equal_length) continue;
        const pair = op.iteration_equal_length;
        if (!((pair.lhs == driver and pair.rhs == follower) or (pair.rhs == driver and pair.lhs == follower))) continue;
        // A comparison in an optional branch is not a guard. The assertion must
        // dominate every condition-entry loan, not merely precede it in SSA.
        var dominates = true;
        for (body.instructions[loop.condition_start..loop.body_start]) |use| {
            if (use.op == .loan_use and !sameOrOuterRegion(body, i, @backingInt(use.op.loan_use))) {
                dominates = false;
                break;
            }
        }
        if (dominates) return true;
    }
    return false;
}

fn sameOrOuterRegion(body: Ir.Body, before: usize, after: usize) bool {
    for (body.instructions, 0..) |instruction, end| switch (instruction.op) {
        .branch => |b| {
            if (before >= b.then_start and before < b.else_start and !(after >= b.then_start and after < b.else_start)) return false;
            if (before >= b.else_start and before < end and !(after >= b.else_start and after < end)) return false;
        },
        .short_circuit => |s| {
            if (before >= s.rhs_start and before < end and !(after >= s.rhs_start and after < end)) return false;
        },
        .loop => |l| {
            const boundaries = [_]usize{ l.condition_start, l.body_start, l.continuation_start orelse l.else_start orelse end, l.else_start orelse end, end };
            for (boundaries[0..4], boundaries[1..5]) |start, stop| {
                if (before >= start and before < stop and !(after >= start and after < stop)) return false;
            }
        },
        else => {},
    };
    return before < after;
}

fn registerElement(self: *OwnedIteration, body: Ir.Body, element: Ir.ValueId, source: usize, initialize: bool) Ir.VerifyError!void {
    if (body.result == element) return error.InvalidOwnershipAccess;
    var slots: usize = 0;
    for (body.instructions, 0..) |instruction, i| {
        const uses = occurrences(instruction.op, element);
        if (uses == 0) continue;
        if (uses != 1 or instruction.op != .local_slot or !instruction.iteration_binding or instruction.boxed or instruction.traversal_snapshot)
            return error.InvalidOwnershipAccess;
        slots += 1;
        if (slots > 1) return error.InvalidOwnershipAccess;
        try immutableBindingSlot(body, id(i));
    }
    self.elements[@backingInt(element)] = .{ .source = source, .initialize = initialize };
}

// Body and continuation slots are physical copies of one logical owner. A
// replacement in either slot would make that owner disagree with the original
// element reloaded in the other region. Only reads and shared loans may escape.
fn immutableBindingSlot(body: Ir.Body, slot: Ir.ValueId) Ir.VerifyError!void {
    if (body.result == slot) return error.InvalidOwnershipAccess;
    for (body.instructions, 0..) |instruction, i| {
        const uses = occurrences(instruction.op, slot);
        if (uses == 0) continue;
        if (uses != 1) return error.InvalidOwnershipAccess;
        switch (instruction.op) {
            .local_load => {},
            .borrow_reserve => {
                const reservation = id(i);
                if (body.result == reservation) return error.InvalidOwnershipAccess;
                for (body.instructions) |consumer| {
                    const reserved_uses = occurrences(consumer.op, reservation);
                    if (reserved_uses == 0) continue;
                    if (reserved_uses != 1 or consumer.op != .borrow_start or
                        consumer.op.borrow_start.reservation != reservation or consumer.op.borrow_start.mutable)
                        return error.InvalidOwnershipAccess;
                }
            },
            else => return error.InvalidOwnershipAccess,
        }
    }
}

fn inertPrefix(body: Ir.Body, start: usize, select: usize) bool {
    for (body.instructions[start..select]) |instruction| switch (instruction.op) {
        .local_load, .local_slot, .reference_slot, .array_index, .borrow_reserve, .borrow_start, .string_decode, .constant => {},
        else => return false,
    };
    return true;
}

// A later merge can hide an apparently straight-line instruction in a region.
fn plainRegion(body: Ir.Body, start: usize, index: usize, owner: usize) bool {
    for (body.instructions[index + 1 .. owner]) |instruction| switch (instruction.op) {
        .branch => |b| {
            if (index >= b.then_start) return false;
        },
        .short_circuit => |s| {
            if (index >= s.rhs_start) return false;
        },
        .loop => |l| {
            if (l.condition_start >= start and index >= l.condition_start) return false;
        },
        else => {},
    };
    return true;
}

// Walk typed ValueIds, not integer metadata (region boundaries, field numbers,
// type/function IDs). This also covers optional and variadic operands.
fn occurrences(value: anytype, needle: Ir.ValueId) usize {
    const T = @TypeOf(value);
    if (T == Ir.ValueId) return @intFromBool(value == needle);
    var count: usize = 0;
    switch (@typeInfo(T)) {
        .@"struct" => |s| inline for (s.field_names) |name| {
            count += occurrences(@field(value, name), needle);
        },
        .@"union" => switch (value) {
            inline else => |payload| {
                count += occurrences(payload, needle);
            },
        },
        .optional => if (value) |payload| {
            count += occurrences(payload, needle);
        },
        .pointer => |p| if (p.size == .slice and p.child == Ir.ValueId) {
            for (value) |operand| {
                count += occurrences(operand, needle);
            }
        },
        else => {},
    }
    return count;
}

const Fixture = struct {
    ir: Ir,
    code: [22]Ir.Instruction,
    unit: Ir.TypeId,
    empty: Ir.ConstId,

    fn init(allocator: std.mem.Allocator, nested: bool) !Fixture {
        var ir = Ir.init(allocator);
        errdefer ir.deinit();
        const unit = try ir.internType(.void);
        const boolean = try ir.internType(.boolean);
        const integer = try ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } });
        const bools = try ir.internType(.{ .array = .{ .child = boolean } });
        const element = if (nested) bools else boolean;
        const array = try ir.internType(.{ .array = .{ .child = element } });
        const empty = try ir.internConstant(.{ .ty = unit, .value = .void });
        const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
        const one = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 1 } });
        var code = [_]Ir.Instruction{
            ins(array, .{ .parameter = 0 }),
            ins(unit, .{ .array_loan = .{ .array = id(0), .mutable = false, .consuming = true } }),
            ins(integer, .{ .constant = zero }),
            ins(integer, .{ .iteration_len = id(0) }),
            ins(integer, .{ .local_slot = id(2) }),
            ins(unit, .{ .loan_use = id(1) }),
            ins(integer, .{ .local_load = id(4) }),
            ins(boolean, .{ .binary = .{ .op = .lt, .lhs = id(6), .rhs = id(3) } }),
            ins(integer, .{ .local_load = id(4) }),
            ins(element, .{ .array_index = .{ .array = id(0), .index = id(8) } }),
            ins(element, .{ .local_slot = id(9) }),
            ins(unit, .{ .constant = empty }),
            ins(integer, .{ .local_load = id(4) }),
            ins(element, .{ .array_index = .{ .array = id(0), .index = id(12) } }),
            ins(element, .{ .local_slot = id(13) }),
            ins(unit, .{ .constant = empty }),
            ins(integer, .{ .local_load = id(4) }),
            ins(integer, .{ .constant = one }),
            ins(integer, .{ .binary = .{ .op = .add, .lhs = id(16), .rhs = id(17) } }),
            ins(unit, .{ .local_store = .{ .slot = id(4), .value = id(18) } }),
            ins(unit, .{ .loop = .{ .condition_start = 5, .body_start = 8, .continuation_start = 12, .condition = id(7), .body = id(11), .continuation = id(19) } }),
            ins(unit, .{ .constant = empty }),
        };
        code[10].iteration_binding = true;
        code[14].iteration_binding = true;
        return .{ .ir = ir, .code = code, .unit = unit, .empty = empty };
    }

    fn body(self: *const Fixture) Ir.Body {
        return .{ .instructions = &self.code, .result = id(21) };
    }

    fn nop(self: *const Fixture) Ir.Instruction {
        return ins(self.unit, .{ .constant = self.empty });
    }
};

fn ins(ty: Ir.TypeId, op: Ir.Operation) Ir.Instruction {
    return .{ .ty = ty, .span = .{ .start = 0, .end = 0 }, .op = op };
}

test "owned iteration maps scalar and nested-array elements to one logical owner" {
    for ([_]bool{ false, true }) |nested| {
        var f = try Fixture.init(std.testing.allocator, nested);
        defer f.ir.deinit();
        var owned = try init(std.testing.allocator, &f.ir, f.body());
        defer owned.deinit();
        try std.testing.expectEqual(@as(usize, 1), owned.sources.len);
        try std.testing.expectEqual(id(0), owned.sources[0].value);
        try std.testing.expectEqual(id(20), owned.sources[0].loop);
        try std.testing.expectEqual(id(9), owned.sources[0].body_element);
        try std.testing.expectEqual(id(13), owned.sources[0].continuation_element.?);
        try std.testing.expect(owned.elements[9].?.initialize);
        try std.testing.expect(!owned.elements[13].?.initialize);
        try std.testing.expectEqual(owned.elements[9].?.source, owned.elements[13].?.source);
    }
}

test "owned iteration accepts ignored bindings and no continuation reread" {
    var f = try Fixture.init(std.testing.allocator, true);
    defer f.ir.deinit();
    f.code[10] = f.nop();
    f.code[13] = f.nop();
    f.code[14] = f.nop();
    var owned = try init(std.testing.allocator, &f.ir, f.body());
    defer owned.deinit();
    try std.testing.expectEqual(@as(?Ir.ValueId, null), owned.sources[0].continuation_element);
}

test "owned iteration rejects forged cursors source escapes and raw element uses" {
    var f = try Fixture.init(std.testing.allocator, true);
    defer f.ir.deinit();
    const good = f.code;
    const Case = struct { index: usize, instruction: Ir.Instruction };
    const cases = [_]Case{
        .{ .index = 1, .instruction = ins(f.unit, .{ .array_loan = .{ .array = id(0), .mutable = true, .consuming = true } }) },
        .{ .index = 5, .instruction = f.nop() },
        .{ .index = 11, .instruction = ins(f.unit, .{ .loan_use = id(1) }) },
        .{ .index = 2, .instruction = ins(good[2].ty, good[17].op) },
        .{ .index = 7, .instruction = ins(good[7].ty, .{ .binary = .{ .op = .le, .lhs = id(6), .rhs = id(3) } }) },
        .{ .index = 8, .instruction = ins(good[8].ty, .{ .constant = good[2].op.constant }) },
        .{ .index = 11, .instruction = ins(good[9].ty, good[9].op) },
        .{ .index = 11, .instruction = ins(good[0].ty, .{ .value_clone = id(0) }) },
        .{ .index = 21, .instruction = ins(f.unit, .{ .return_value = id(0) }) },
        .{ .index = 11, .instruction = ins(f.unit, .{ .print = .{ .args = comptime &.{id(0)}, .newline = false } }) },
        .{ .index = 11, .instruction = ins(f.unit, .{ .closure_init = .{ .function = @fromBackingInt(0), .captures = comptime &.{id(0)} } }) },
        .{ .index = 11, .instruction = ins(f.unit, .{ .return_value = id(9) }) },
        .{ .index = 11, .instruction = good[10] },
        .{ .index = 11, .instruction = ins(f.unit, .{ .borrow_reserve = id(4) }) },
        .{ .index = 11, .instruction = ins(f.unit, .{ .local_store = .{ .slot = id(4), .value = id(8) } }) },
        .{ .index = 15, .instruction = ins(f.unit, .loop_continue) },
        .{ .index = 18, .instruction = ins(good[18].ty, .{ .binary = .{ .op = .sub, .lhs = id(16), .rhs = id(17) } }) },
        .{ .index = 19, .instruction = f.nop() },
    };
    for (cases) |case| {
        f.code = good;
        f.code[case.index] = case.instruction;
        try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.ir, f.body()));
    }
    f.code = good;
    f.code[10].boxed = true;
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.ir, f.body()));
    f.code = good;
    f.code[10].traversal_snapshot = true;
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.ir, f.body()));
    f.code = good;
    f.code[10].iteration_binding = false;
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.ir, f.body()));
    f.code = good;
    f.code[11].iteration_binding = true;
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.ir, f.body()));
}

test "owned iteration rejects conditional selectors and late cursor increments" {
    var f = try Fixture.init(std.testing.allocator, true);
    defer f.ir.deinit();
    const good = f.code;
    // A later merge makes the selected element conditional, despite its
    // apparently inert preceding instructions.
    f.code[11] = ins(f.unit, .{ .branch = .{ .condition = id(7), .then_start = 8, .else_start = 11, .then_value = id(10), .else_value = null } });
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.ir, f.body()));
    f.code = good;
    f.code[20].op.loop.continuation = null;
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.ir, f.body()));
    f.code = good;
    f.code[1].op.array_loan.consuming = false;
    // A marker on a non-consuming element is not an ownership proof.
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.ir, f.body()));
    f.code[10].iteration_binding = false;
    f.code[14].iteration_binding = false;
    var ordinary = try init(std.testing.allocator, &f.ir, f.body());
    defer ordinary.deinit();
    try std.testing.expectEqual(@as(usize, 0), ordinary.sources.len);
    for (ordinary.elements) |element| try std.testing.expect(element == null);
}

test "owned iteration permits body continue but rejects effects before increment" {
    var f = try Fixture.init(std.testing.allocator, true);
    defer f.ir.deinit();
    f.code[11] = ins(f.unit, .loop_continue);
    var owned = try init(std.testing.allocator, &f.ir, f.body());
    defer owned.deinit();
    try std.testing.expectEqual(@as(usize, 1), owned.sources.len);
    f.code[15] = ins(f.unit, .{ .print = .{ .args = &.{}, .newline = true } });
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.ir, f.body()));
}

const ZipFixture = struct {
    base: Fixture,
    code: [38]Ir.Instruction,

    fn init(allocator: std.mem.Allocator, nested: bool) !ZipFixture {
        var base = try Fixture.init(allocator, nested);
        errdefer base.ir.deinit();
        const array = base.code[0].ty;
        const element = base.code[9].ty;
        const integer = base.code[2].ty;
        const boolean = base.code[7].ty;
        const unit = base.unit;
        var code = [_]Ir.Instruction{
            ins(array, .{ .parameter = 0 }), // 0
            ins(array, .{ .parameter = 1 }),
            ins(boolean, .{ .iteration_equal_length = .{ .lhs = id(0), .rhs = id(1) } }),
            ins(unit, .{ .assertion = .{ .condition = id(2), .message = null, .location = "zip" } }),
            ins(unit, .{ .array_loan = .{ .array = id(0), .mutable = false, .consuming = true } }),
            ins(unit, .{ .array_loan = .{ .array = id(1), .mutable = false, .consuming = true } }),
            base.code[2], // 6: zero
            ins(integer, .{ .iteration_len = id(0) }),
            ins(integer, .{ .local_slot = id(6) }),
            ins(integer, .{ .local_slot = id(6) }),
            ins(unit, .{ .loan_use = id(4) }), // 10
            ins(unit, .{ .loan_use = id(5) }),
            ins(integer, .{ .local_load = id(8) }),
            ins(boolean, .{ .binary = .{ .op = .lt, .lhs = id(12), .rhs = id(7) } }),
            ins(integer, .{ .local_load = id(8) }),
            ins(element, .{ .array_index = .{ .array = id(0), .index = id(14) } }),
            ins(element, .{ .local_slot = id(15) }),
            ins(integer, .{ .local_load = id(9) }),
            ins(element, .{ .array_index = .{ .array = id(1), .index = id(17) } }),
            ins(element, .{ .local_slot = id(18) }),
            base.nop(), // 20: body result
            ins(integer, .{ .local_load = id(8) }),
            ins(element, .{ .array_index = .{ .array = id(0), .index = id(21) } }),
            ins(element, .{ .local_slot = id(22) }),
            ins(integer, .{ .local_load = id(9) }),
            ins(element, .{ .array_index = .{ .array = id(1), .index = id(24) } }),
            ins(element, .{ .local_slot = id(25) }),
            base.nop(),
            ins(integer, .{ .local_load = id(8) }),
            base.code[17], // 29: one
            ins(integer, .{ .binary = .{ .op = .add, .lhs = id(28), .rhs = id(29) } }),
            ins(unit, .{ .local_store = .{ .slot = id(8), .value = id(30) } }),
            ins(integer, .{ .local_load = id(9) }),
            base.code[17],
            ins(integer, .{ .binary = .{ .op = .add, .lhs = id(32), .rhs = id(33) } }),
            ins(unit, .{ .local_store = .{ .slot = id(9), .value = id(34) } }),
            ins(unit, .{ .loop = .{ .condition_start = 10, .body_start = 14, .continuation_start = 21, .condition = id(13), .body = id(20), .continuation = id(35) } }),
            base.nop(),
        };
        for ([_]usize{ 16, 19, 23, 26 }) |i| code[i].iteration_binding = true;
        return .{ .base = base, .code = code };
    }

    fn body(self: *const ZipFixture) Ir.Body {
        return .{ .instructions = &self.code, .result = id(37) };
    }
};

test "owned iteration zip followers require asserted equal lengths and lockstep counters" {
    for ([_]bool{ false, true }) |nested| {
        var f = try ZipFixture.init(std.testing.allocator, nested);
        defer f.base.ir.deinit();
        var owned = try init(std.testing.allocator, &f.base.ir, f.body());
        defer owned.deinit();
        try std.testing.expectEqual(@as(usize, 2), owned.sources.len);
        try std.testing.expectEqual(owned.sources[0].loop, owned.sources[1].loop);
        try std.testing.expectEqual(@as(usize, 1), owned.elements[18].?.source);
        try std.testing.expect(owned.elements[18].?.initialize);
        try std.testing.expect(!owned.elements[25].?.initialize);
        // The guard is symmetric, and an array driver need not itself consume.
        f.code[2].op.iteration_equal_length = .{ .lhs = id(1), .rhs = id(0) };
        f.code[4].op.array_loan.consuming = false;
        f.code[16].iteration_binding = false;
        f.code[23].iteration_binding = false;
        var follower = try init(std.testing.allocator, &f.base.ir, f.body());
        defer follower.deinit();
        try std.testing.expectEqual(@as(usize, 1), follower.sources.len);
        try std.testing.expectEqual(id(1), follower.sources[0].value);
    }
}

test "owned iteration zip rejects bare wrong conditional or late guards and malformed increments" {
    var f = try ZipFixture.init(std.testing.allocator, true);
    defer f.base.ir.deinit();
    const good = f.code;
    const Case = struct { index: usize, op: Ir.Operation };
    const cases = [_]Case{
        .{ .index = 3, .op = f.base.nop().op },
        .{ .index = 2, .op = .{ .iteration_equal_length = .{ .lhs = id(0), .rhs = id(0) } } },
        .{ .index = 3, .op = .{ .assertion = .{ .condition = id(6), .message = null, .location = "wrong bool" } } },
        .{ .index = 31, .op = f.base.nop().op },
        .{ .index = 35, .op = f.base.nop().op },
        .{ .index = 33, .op = good[6].op },
        .{ .index = 34, .op = .{ .binary = .{ .op = .sub, .lhs = id(32), .rhs = id(33) } } },
        .{ .index = 27, .op = .loop_continue },
        .{ .index = 27, .op = .{ .local_store = .{ .slot = id(9), .value = id(24) } } },
        .{ .index = 9, .op = .{ .local_slot = id(33) } },
        .{ .index = 17, .op = .{ .local_load = id(8) } },
        .{ .index = 27, .op = .{ .borrow_reserve = id(9) } },
        .{ .index = 35, .op = .{ .branch = .{ .condition = id(2), .then_start = 32, .else_start = 35, .then_value = id(34), .else_value = null } } },
    };
    for (cases) |case| {
        f.code = good;
        f.code[case.index].op = case.op;
        try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.ir, f.body()));
    }
    f.code = good;
    // Put the assertion in an optional region that ends before both loans.
    f.code[3].op = .{ .branch = .{ .condition = id(2), .then_start = 3, .else_start = 3, .then_value = id(2), .else_value = null } };
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.ir, f.body()));
    // A real assertion hidden by a later branch merge also cannot authorize it.
    f.code = good;
    f.code[4].op = .{ .branch = .{ .condition = id(2), .then_start = 3, .else_start = 4, .then_value = id(3), .else_value = null } };
    f.code[10] = f.base.nop();
    f.code[16].iteration_binding = false;
    f.code[23].iteration_binding = false;
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.ir, f.body()));
    f.code = good;
    f.code[3] = f.base.nop();
    f.code[6] = good[3]; // Assertion after the loans is too late.
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.ir, f.body()));
}

test "owned iteration array driver permits extra range and string cursor suffixes" {
    for ([_]bool{ false, true }) |string_follower| {
        var f = try ZipFixture.init(std.testing.allocator, true);
        defer f.base.ir.deinit();
        const integer = f.code[6].ty;
        const follower_type = try f.base.ir.internType(if (string_follower) .string else .{ .range = integer });
        f.code[1].ty = follower_type;
        f.code[5] = f.base.nop();
        f.code[11] = f.base.nop();
        f.code[19].iteration_binding = false;
        f.code[26].iteration_binding = false;
        if (string_follower) {
            const rune = try f.base.ir.internType(.rune);
            f.code[18] = ins(rune, .{ .string_decode = .{ .array = id(1), .index = id(17) } });
            f.code[19].ty = rune;
            f.code[25] = ins(rune, .{ .string_decode = .{ .array = id(1), .index = id(24) } });
            f.code[26].ty = rune;
            f.code[33] = ins(f.base.unit, .{ .assertion = .{ .condition = id(2), .message = null, .location = "suffix guard" } });
            f.code[34] = ins(integer, .{ .string_next = .{ .array = id(1), .index = id(32) } });
        } else {
            // An open 0.. follower has no equality guard, and its visible
            // element is the integer counter rather than an array selector.
            f.code[2] = f.base.nop();
            f.code[3] = f.base.nop();
            f.code[18] = ins(integer, .{ .local_load = id(9) });
            f.code[19].ty = integer;
            f.code[25] = ins(integer, .{ .local_load = id(9) });
            f.code[26].ty = integer;
        }
        var owned = try init(std.testing.allocator, &f.base.ir, f.body());
        defer owned.deinit();
        try std.testing.expectEqual(@as(usize, 1), owned.sources.len);
        try std.testing.expectEqual(id(0), owned.sources[0].value);
    }
}

test "owned iteration rejects nonarray zip drivers and conditional increments" {
    var f = try ZipFixture.init(std.testing.allocator, true);
    defer f.base.ir.deinit();
    const good = f.code;
    f.code[0].ty = try f.base.ir.internType(.string);
    f.code[4] = f.base.nop();
    f.code[10] = f.base.nop();
    f.code[16].iteration_binding = false;
    f.code[23].iteration_binding = false;
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.ir, f.body()));
    f.code = good;
    // The driver's increment is hidden in a branch whose merge follows it.
    f.code[35] = ins(f.base.unit, .{ .branch = .{ .condition = id(2), .then_start = 28, .else_start = 32, .then_value = id(31), .else_value = id(34) } });
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.ir, f.body()));
}

test "owned iteration zip allocation failures clean up partial results" {
    var f = try ZipFixture.init(std.testing.allocator, true);
    defer f.base.ir.deinit();
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, struct {
        fn run(allocator: std.mem.Allocator, fixture: *const ZipFixture) !void {
            var owned = try init(allocator, &fixture.base.ir, fixture.body());
            defer owned.deinit();
        }
    }.run, .{&f});
}

test "owned iteration actual single postincrement continuations preserve availability" {
    const take = "let take: (row: []int) = {@println(row)}\n";
    const sources = [_][]const u8{
        take ++ "let main: () = {let rows = [[1], [2]]\nloop row in rows : @println(row) {take(row)}\n}",
        take ++ "let main: () = {let rows = [[1], [2]]\nloop row in rows : take(row) {@println(row)}\n}",
        "let main: () = {let rows = [[1], [2]]\nloop row in rows : {continue} {@println(row)}\n}",
    };
    for (sources, 0..) |source, variant| {
        var module = try Module.init(std.testing.allocator, "owned-single.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verifyStructure();
        var ownership = try Ownership.init(std.testing.allocator, &sema.ir);
        defer ownership.deinit();
        var found = false;
        for (sema.ir.functions.items, 0..) |function, i| {
            if (!std.mem.eql(u8, function.name, "main")) continue;
            found = true;
            const body = function.body.?;
            var owned = try init(std.testing.allocator, &sema.ir, body);
            defer owned.deinit();
            try std.testing.expectEqual(@as(usize, 1), owned.sources.len);
            try std.testing.expect(owned.sources[0].continuation_element != null);
            var produced = try MoveCheck.AccessProducer.initFunction(std.testing.allocator, &sema.ir, &ownership, @fromBackingInt(@intCast(i)));
            defer produced.deinit();
            const conflict = try MoveCheck.checkWithClosureLoans(std.testing.allocator, &sema.ir, &ownership, body, produced.places.items, produced.accesses.items, produced.view_loans.items, produced.reference_loans.items, produced.closure_loans.items);
            try std.testing.expectEqual(@as(?MoveCheck.ConflictKind, if (variant == 0) .use_after_move else null), if (conflict) |c| c.kind else null);
        }
        try std.testing.expect(found);
    }
}

test "owned iteration actual lowered zip guard and postincrement continuations" {
    const sources = [_][]const u8{
        "let main: () = {let a = [[1], [2]]\nlet b = [[3], [4]]\nloop left, right in a, b {@println(left, right)}\n}",
        "let main: () = {let a = [[1], [2]]\nlet b = [[3], [4]]\nloop left, right in a, b : @println(left, right) {@println(left, right)}\n}",
        "let main: () = {let a = [[1], [2]]\nlet b = [[3], [4]]\nloop left, right in a, b : {continue} {@println(left, right)}\n}",
        "let main: () = {let rows = [[1], [2]]\nloop row, index in rows, 0.. {@println(row, index)}\n}",
    };
    for (sources, 0..) |source, variant| {
        var module = try Module.init(std.testing.allocator, "owned-zip.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verifyStructure();
        var found = false;
        for (sema.ir.functions.items) |function| {
            if (!std.mem.eql(u8, function.name, "main")) continue;
            found = true;
            var owned = try init(std.testing.allocator, &sema.ir, function.body.?);
            defer owned.deinit();
            try std.testing.expectEqual(@as(usize, if (variant == 3) 1 else 2), owned.sources.len);
            for (owned.sources) |owned_source| {
                try std.testing.expectEqual(variant == 1 or variant == 2, owned_source.continuation_element != null);
            }
        }
        try std.testing.expect(found);
    }
}

const GuardedZipFixture = struct {
    base: ZipFixture,
    code: [42]Ir.Instruction,

    fn init(allocator: std.mem.Allocator) !GuardedZipFixture {
        var base = try ZipFixture.init(allocator, true);
        errdefer base.base.ir.deinit();
        var code: [42]Ir.Instruction = undefined;
        @memcpy(code[0..32], base.code[0..32]);
        code[27] = base.base.nop();
        const integer = code[6].ty;
        const boolean = code[13].ty;
        const unit = base.base.unit;
        code[32] = ins(integer, .{ .local_load = id(8) });
        code[33] = ins(boolean, .{ .binary = .{ .op = .lt, .lhs = id(32), .rhs = id(7) } });
        code[34] = ins(integer, .{ .local_load = id(9) });
        code[35] = base.code[33];
        code[36] = ins(integer, .{ .binary = .{ .op = .add, .lhs = id(34), .rhs = id(35) } });
        code[37] = ins(unit, .{ .local_store = .{ .slot = id(9), .value = id(36) } });
        code[38] = ins(unit, .{ .branch = .{ .condition = id(33), .then_start = 34, .else_start = 38, .then_value = id(37), .else_value = null } });
        code[39] = ins(unit, .{ .print = .{ .args = &.{}, .newline = true } });
        code[40] = base.code[36];
        code[40].op.loop.continuation = id(39);
        code[41] = base.base.nop();
        return .{ .base = base, .code = code };
    }

    fn body(self: *const GuardedZipFixture) Ir.Body {
        return .{ .instructions = &self.code, .result = id(41) };
    }
};

test "owned iteration guarded zip advances followers only before another element" {
    var f = try GuardedZipFixture.init(std.testing.allocator);
    defer f.base.base.ir.deinit();
    var owned = try init(std.testing.allocator, &f.base.base.ir, f.body());
    defer owned.deinit();
    try std.testing.expectEqual(@as(usize, 2), owned.sources.len);
    try std.testing.expect(!owned.elements[25].?.initialize);
    // The true arm has advanced both counters. The false arm leaves the driver
    // exhausted, so continuing from either arm cannot repeat the old element.
    f.code[39] = ins(f.base.base.unit, .loop_continue);
    var continued = try init(std.testing.allocator, &f.base.base.ir, f.body());
    defer continued.deinit();
    try std.testing.expectEqual(@as(usize, 2), continued.sources.len);
    // Without a custom continuation BodyChecker omits both element rereads.
    for ([_]usize{ 22, 23, 25, 26 }) |i| f.code[i] = f.base.base.nop();
    f.code[39] = f.base.base.nop();
    f.code[40].op.loop.continuation = id(38);
    var no_reread = try init(std.testing.allocator, &f.base.base.ir, f.body());
    defer no_reread.deinit();
    for (no_reread.sources) |source| try std.testing.expect(source.continuation_element == null);
}

test "owned iteration guarded zip rejects mismatched bounds skipped stores and early continues" {
    var f = try GuardedZipFixture.init(std.testing.allocator);
    defer f.base.base.ir.deinit();
    const good = f.code;
    const Case = struct { index: usize, op: Ir.Operation };
    const cases = [_]Case{
        .{ .index = 33, .op = .{ .binary = .{ .op = .le, .lhs = id(32), .rhs = id(7) } } },
        .{ .index = 33, .op = .{ .binary = .{ .op = .lt, .lhs = id(28), .rhs = id(7) } } },
        .{ .index = 33, .op = .{ .binary = .{ .op = .lt, .lhs = id(32), .rhs = id(6) } } },
        .{ .index = 32, .op = .{ .local_load = id(9) } },
        .{ .index = 38, .op = .{ .branch = .{ .condition = id(33), .then_start = 34, .else_start = 37, .then_value = id(36), .else_value = id(37) } } },
        .{ .index = 38, .op = .{ .branch = .{ .condition = id(13), .then_start = 34, .else_start = 38, .then_value = id(37), .else_value = null } } },
        .{ .index = 37, .op = f.base.base.nop().op },
        .{ .index = 31, .op = f.base.base.nop().op },
        .{ .index = 27, .op = .loop_continue },
        .{ .index = 35, .op = .loop_continue },
        .{ .index = 39, .op = .{ .local_store = .{ .slot = id(8), .value = id(6) } } },
        .{ .index = 39, .op = .{ .local_store = .{ .slot = id(9), .value = id(6) } } },
    };
    for (cases) |case| {
        f.code = good;
        f.code[case.index].op = case.op;
        try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.base.ir, f.body()));
    }
    f.code = good;
    f.code[39] = ins(f.base.base.unit, .{ .branch = .{ .condition = id(2), .then_start = 34, .else_start = 39, .then_value = id(38), .else_value = null } });
    try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.base.ir, f.body()));
}

const BindingFixture = struct {
    base: Fixture,
    code: [27]Ir.Instruction,

    fn init(allocator: std.mem.Allocator) !BindingFixture {
        var base = try Fixture.init(allocator, true);
        errdefer base.ir.deinit();
        var code: [27]Ir.Instruction = undefined;
        @memcpy(code[0..11], base.code[0..11]);
        const unit = base.unit;
        const element = base.code[9].ty;
        const integer = base.code[2].ty;
        code[11] = ins(unit, .{ .borrow_reserve = id(10) });
        code[12] = ins(unit, .{ .borrow_start = .{ .reservation = id(11), .index = null, .mutable = false } });
        code[13] = ins(element, .{ .local_load = id(10) });
        code[14] = ins(unit, .{ .closure_init = .{ .function = @fromBackingInt(0), .captures = comptime &.{id(13)} } });
        code[15] = base.nop();
        code[16] = ins(integer, .{ .local_load = id(4) });
        code[17] = ins(element, .{ .array_index = .{ .array = id(0), .index = id(16) } });
        code[18] = ins(element, .{ .local_slot = id(17) });
        code[18].iteration_binding = true;
        code[19] = ins(unit, .{ .borrow_reserve = id(18) });
        code[20] = ins(unit, .{ .borrow_start = .{ .reservation = id(19), .index = null, .mutable = false } });
        code[21] = ins(integer, .{ .local_load = id(4) });
        code[22] = base.code[17];
        code[23] = ins(integer, .{ .binary = .{ .op = .add, .lhs = id(21), .rhs = id(22) } });
        code[24] = ins(unit, .{ .local_store = .{ .slot = id(4), .value = id(23) } });
        code[25] = ins(unit, .{ .loop = .{ .condition_start = 5, .body_start = 8, .continuation_start = 16, .condition = id(7), .body = id(15), .continuation = id(24) } });
        code[26] = base.nop();
        return .{ .base = base, .code = code };
    }

    fn body(self: *const BindingFixture) Ir.Body {
        return .{ .instructions = &self.code, .result = id(26) };
    }
};

test "owned iteration binding slots allow reads captured loads and shared borrows" {
    var f = try BindingFixture.init(std.testing.allocator);
    defer f.base.ir.deinit();
    var owned = try init(std.testing.allocator, &f.base.ir, f.body());
    defer owned.deinit();
    try std.testing.expect(owned.elements[9].?.initialize);
    try std.testing.expect(!owned.elements[17].?.initialize);
}

test "owned iteration binding slots reject replacement projection writes and mutable borrows" {
    var f = try BindingFixture.init(std.testing.allocator);
    defer f.base.ir.deinit();
    const good = f.code;
    const Case = struct { index: usize, op: Ir.Operation };
    const cases = [_]Case{
        .{ .index = 15, .op = .{ .local_store = .{ .slot = id(10), .value = id(13) } } },
        .{ .index = 20, .op = .{ .local_store = .{ .slot = id(18), .value = id(17) } } },
        .{ .index = 15, .op = .{ .field_store = .{ .slot = id(10), .index = 0, .value = id(13) } } },
        .{ .index = 20, .op = .{ .field_store = .{ .slot = id(18), .index = 0, .value = id(17) } } },
        .{ .index = 12, .op = .{ .borrow_start = .{ .reservation = id(11), .index = null, .mutable = true } } },
        .{ .index = 20, .op = .{ .borrow_start = .{ .reservation = id(19), .index = null, .mutable = true } } },
        .{ .index = 12, .op = .{ .borrow_start = .{ .reservation = id(11), .index = null, .path = &.{0}, .mutable = true } } },
        .{ .index = 15, .op = .{ .array_clear = .{ .target = .{ .slot = id(10) } } } },
        .{ .index = 14, .op = .{ .closure_init = .{ .function = @fromBackingInt(0), .captures = comptime &.{id(10)} } } },
        .{ .index = 15, .op = .{ .local_slot = id(10) } },
        .{ .index = 15, .op = .{ .return_value = id(11) } },
        // A shared activation does not authorize another mutable activation of
        // the same reservation, including one hidden after the first use.
        .{ .index = 15, .op = .{ .borrow_start = .{ .reservation = id(11), .index = null, .mutable = true } } },
    };
    for (cases) |case| {
        f.code = good;
        f.code[case.index].op = case.op;
        try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.ir, f.body()));
    }
}

test "owned iteration private source element slot and reservation IDs cannot be body results" {
    var f = try BindingFixture.init(std.testing.allocator);
    defer f.base.ir.deinit();
    for ([_]usize{ 0, 1, 4, 9, 10, 11, 17, 18, 19 }) |result| {
        var body = f.body();
        body.result = id(result);
        try std.testing.expectError(error.InvalidOwnershipAccess, init(std.testing.allocator, &f.base.ir, body));
    }
}

test "owned iteration allocation failures clean up partial results" {
    var f = try Fixture.init(std.testing.allocator, true);
    defer f.ir.deinit();
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, struct {
        fn run(allocator: std.mem.Allocator, fixture: *const Fixture) !void {
            var owned = try init(allocator, &fixture.ir, fixture.body());
            defer owned.deinit();
        }
    }.run, .{&f});
}
