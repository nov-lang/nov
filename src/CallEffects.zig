//! Conservative exclusive and readonly array-loan effects for an owning IR
//! snapshot. Rebuild after publishing bodies or changing types/hooks. Readonly
//! summaries use whole-program callable flow and private outer-array origins.
//! Source-specific queries additionally compare whole-program array-object
//! origins; incomplete or unknown callees are unsafe in either mode.
const std = @import("std");
const Ir = @import("Ir.zig");
const CallableFlow = @import("CallableFlow.zig");
const ArrayFlow = @import("ArrayFlow.zig");
const TestAllocations = @import("TestAllocations.zig");
const CallEffects = @This();

allocator: std.mem.Allocator,
ir: *const Ir,
types: []TypeEffects,
unsafe_functions: []bool,
/// Functions which may mutate an array object reachable outside their frame.
writers: []bool,
flow: CallableFlow,
arrays: ArrayFlow,
traversals: []TraversalEffects,

const TraversalEffects = struct {
    formatting_writer: bool = false,
    equality_writer: bool = false,
    formatting_unsafe: bool = false,
    equality_unsafe: bool = false,
};

const TypeEffects = struct {
    array: bool = false,
    equality: bool = false,
    formatting: bool = false,
};

pub fn init(allocator: std.mem.Allocator, ir: *const Ir) !CallEffects {
    const types = try allocator.alloc(TypeEffects, ir.types.items.len);
    errdefer allocator.free(types);
    for (types, ir.types.items, 0..) |*effects, ty, i| {
        const type_id: Ir.TypeId = @fromBackingInt(@intCast(i));
        effects.* = .{
            .array = ty == .array or ty == .array_view or (ty == .record and ty.record.instance_state != .complete),
            .equality = if (ir.getTypeEquality(type_id)) |entry| entry.comparator != null else false,
            .formatting = if (ir.getTypeFormatting(type_id)) |entry| entry.formatter != null else false,
        };
    }
    const unsafe_functions = try allocator.alloc(bool, ir.functions.items.len);
    errdefer allocator.free(unsafe_functions);
    @memset(unsafe_functions, false);
    const writers = try allocator.alloc(bool, ir.functions.items.len);
    errdefer allocator.free(writers);
    // Preserve the allocator-only error contract, including flow table overflow.
    var flow = CallableFlow.init(allocator, ir) catch return error.OutOfMemory;
    errdefer flow.deinit();
    const traversals = try allocator.alloc(TraversalEffects, types.len);
    errdefer allocator.free(traversals);
    @memset(traversals, .{});
    var self: CallEffects = .{ .allocator = allocator, .ir = ir, .types = types, .unsafe_functions = unsafe_functions, .writers = writers, .flow = flow, .arrays = undefined, .traversals = traversals };

    // Propagate over the finite type graph without expanding shared record DAGs.
    var changed = true;
    while (changed) {
        changed = false;
        for (ir.types.items, types) |ty, *effects| {
            const before = effects.*;
            switch (ty) {
                .record => |record| for (record.fields) |field| merge(effects, self.typeEffects(field.ty)),
                .reference => |reference| merge(effects, self.typeEffects(reference.child)),
                .array => |array| merge(effects, self.typeEffects(array.child)),
                .array_view => |child| merge(effects, self.typeEffects(child)),
                .range => |child| merge(effects, self.typeEffects(child)),
                // A function handle does not execute its signature or environment.
                else => {},
            }
            changed = changed or !std.meta.eql(before, effects.*);
        }
    }

    // Start optimistic only for defined bodies, then monotonically propagate
    // hazards. In particular, a visiting DFS node is not evidence of safety.
    for (ir.functions.items, unsafe_functions) |function, *unsafe_| {
        unsafe_.* = function.extern_name != null or function.body == null or self.signatureUnsafe(function.ty);
        for (function.captures) |capture| unsafe_.* = unsafe_.* or self.typeEffects(capture.ty).array;
    }
    changed = true;
    while (changed) {
        changed = false;
        for (ir.functions.items, unsafe_functions) |function, *unsafe_| {
            if (unsafe_.*) continue;
            const body = function.body orelse continue;
            for (body.instructions, 0..) |_, i| {
                if (!self.instructionSafe(body, i)) {
                    unsafe_.* = true;
                    changed = true;
                    break;
                }
            }
        }
    }
    // Origins do not depend on callee summaries: call results deliberately have
    // unknown origin. Solve each body's storage graph once, then propagate writes
    // over the whole call graph, including recursive callback SCCs.
    const offsets = try allocator.alloc(usize, writers.len + 1);
    defer allocator.free(offsets);
    offsets[0] = 0;
    for (ir.functions.items, 0..) |function, i| {
        offsets[i + 1] = std.math.add(usize, offsets[i], if (function.body) |body| body.instructions.len else 0) catch return error.OutOfMemory;
        writers[i] = function.extern_name != null or function.body == null;
    }
    const external = try allocator.alloc(bool, offsets[writers.len]);
    defer allocator.free(external);
    @memset(external, false);
    for (ir.functions.items, 0..) |function, i| {
        if (function.body) |body| self.findExternalOrigins(body, external[offsets[i]..offsets[i + 1]]);
    }
    changed = true;
    while (changed) {
        changed = false;
        for (ir.functions.items, writers, 0..) |function, *writer, f| {
            if (writer.*) continue;
            const body = function.body orelse continue;
            for (body.instructions, 0..) |_, i| {
                if (!self.readInstructionSafe(body, i, external[offsets[f]..offsets[f + 1]])) {
                    writer.* = true;
                    changed = true;
                    break;
                }
            }
        }
    }
    self.solveTraversals();
    const hazards = try allocator.alloc(bool, writers.len);
    defer allocator.free(hazards);
    @memset(hazards, false);
    for (ir.functions.items, 0..) |function, f| {
        if (function.body) |body| for (body.instructions, 0..) |instruction, i| {
            // Extrema identify their comparator explicitly; ArrayFlow propagates
            // that function's reads/writes just like a direct call.
            if (instruction.op != .call and instruction.op != .extremum and self.mayInvokeUserCode(body, i)) hazards[f] = true;
        };
    }
    self.arrays = ArrayFlow.init(allocator, ir, &self.flow, hazards, external, offsets) catch return error.OutOfMemory;
    return self;
}

pub fn deinit(self: *CallEffects) void {
    self.allocator.free(self.types);
    self.allocator.free(self.unsafe_functions);
    self.allocator.free(self.writers);
    self.arrays.deinit();
    self.allocator.free(self.traversals);
    self.flow.deinit();
    self.* = undefined;
}

fn hookWrites(self: *const CallEffects, function: Ir.FunctionId) bool {
    const f = @backingInt(function);
    return f >= self.writers.len or self.writers[f];
}

fn traversalEffects(self: *const CallEffects, ty: Ir.TypeId) TraversalEffects {
    const t = @backingInt(ty);
    return if (t < self.traversals.len) self.traversals[t] else .{
        .formatting_writer = true,
        .equality_writer = true,
        .formatting_unsafe = true,
        .equality_unsafe = true,
    };
}

fn mergeTraversal(dst: *TraversalEffects, child: TraversalEffects) void {
    dst.formatting_writer = dst.formatting_writer or child.formatting_writer;
    dst.equality_writer = dst.equality_writer or child.equality_writer;
    dst.formatting_unsafe = dst.formatting_unsafe or child.formatting_unsafe;
    dst.equality_unsafe = dst.equality_unsafe or child.equality_unsafe;
}

fn solveTraversals(self: *CallEffects) void {
    var changed = true;
    while (changed) {
        changed = false;
        for (self.ir.types.items, self.traversals, 0..) |ty, *effects, i| {
            var next: TraversalEffects = .{};
            switch (ty) {
                .array => |array| {
                    next = self.traversalEffects(array.child);
                    next.formatting_unsafe = next.formatting_unsafe or next.formatting_writer;
                    next.equality_unsafe = next.equality_unsafe or next.equality_writer;
                },
                .array_view => |child| {
                    next = self.traversalEffects(child);
                    next.formatting_unsafe = next.formatting_unsafe or next.formatting_writer;
                    next.equality_unsafe = next.equality_unsafe or next.equality_writer;
                },
                .record => |record| for (record.fields) |field| mergeTraversal(&next, self.traversalEffects(field.ty)),
                .reference => |reference| next = self.traversalEffects(reference.child),
                else => {},
            }
            const id_: Ir.TypeId = @fromBackingInt(@intCast(i));
            // A root hook replaces structural traversal; its own explicit loops
            // are checked in its body. Nested hooks run under the outer loan.
            if (self.ir.getTypeFormatting(id_)) |entry| if (entry.formatter) |hook| {
                next.formatting_writer = self.hookWrites(hook);
                next.formatting_unsafe = false;
            };
            if (self.ir.getTypeEquality(id_)) |entry| if (entry.comparator) |hook| {
                next.equality_writer = self.hookWrites(hook);
                next.equality_unsafe = false;
            };
            if (!std.meta.eql(next, effects.*)) {
                effects.* = next;
                changed = true;
            }
        }
    }
}

/// Generated container traversals hold readonly object access even when no
/// explicit loop loan exists. Nested hooks must not write external arrays; root
/// custom hooks remain ordinary calls, whose own traversals are checked normally.
pub fn implicitTraversalSafe(self: *const CallEffects, body: Ir.Body, index: usize) bool {
    if (index >= body.instructions.len) return false;
    const op = body.instructions[index].op;
    switch (op) {
        .to_string => |value| return !self.valueTraversalEffects(body, value).formatting_unsafe or self.flatElementHookSafe(body, value, true),
        .print => |print| {
            for (print.args) |arg| if (self.valueTraversalEffects(body, arg).formatting_unsafe and !self.flatElementHookSafe(body, arg, true)) return false;
        },
        .binary => |binary| {
            if (!binary.enum_tag and (binary.op == .eq or binary.op == .ne))
                return !self.valueTraversalEffects(body, binary.lhs).equality_unsafe or
                    (self.flatElementHookSafe(body, binary.lhs, false) and self.flatElementHookSafe(body, binary.rhs, false));
        },
        .array_contains => |contains| {
            const effects = self.valueTraversalEffects(body, contains.value);
            return (!effects.equality_writer and !effects.equality_unsafe) or self.flatElementHookSafe(body, contains.array, false);
        },
        .extremum => |extremum| {
            if (extremum.array) if (extremum.comparator) |hook|
                return !self.hookWrites(hook) or self.arrays.functionReadSafeFor(body, extremum.args[0], hook);
        },
        else => {},
    }
    return true;
}

// A flat nominal element has no nested array traversal to protect. Its hook
// may write unrelated arrays, but not the actual outer source. Nested array
// layouts retain the conservative transitive-hook restriction above.
fn flatElementHookSafe(self: *const CallEffects, body: Ir.Body, source: Ir.ValueId, formatting: bool) bool {
    const s = @backingInt(source);
    if (s >= body.instructions.len) return false;
    const ty = self.ir.getType(body.instructions[s].ty) orelse return false;
    const child = switch (ty) {
        .array => |array| array.child,
        .array_view => |child| child,
        else => return false,
    };
    if (self.containsArray(child)) return false;
    const hook: Ir.FunctionId = if (formatting)
        (if (self.ir.getTypeFormatting(child)) |entry| entry.formatter orelse return false else return false)
    else
        (if (self.ir.getTypeEquality(child)) |entry| entry.comparator orelse return false else return false);
    return !self.hookWrites(hook) or self.arrays.functionReadSafeFor(body, source, hook);
}

fn valueTraversalEffects(self: *const CallEffects, body: Ir.Body, value: Ir.ValueId) TraversalEffects {
    const v = @backingInt(value);
    return self.traversalEffects(if (v < body.instructions.len) body.instructions[v].ty else @fromBackingInt(std.math.maxInt(u32)));
}

fn merge(dst: *TypeEffects, src: TypeEffects) void {
    dst.array = dst.array or src.array;
    dst.equality = dst.equality or src.equality;
    dst.formatting = dst.formatting or src.formatting;
}

fn typeEffects(self: *const CallEffects, type_id: Ir.TypeId) TypeEffects {
    const i = @backingInt(type_id);
    if (i >= self.types.len) return .{ .array = true, .equality = true, .formatting = true };
    return self.types[i];
}

fn signatureUnsafe(self: *const CallEffects, type_id: Ir.TypeId) bool {
    const ty = self.ir.getType(type_id) orelse return true;
    if (ty != .function) return true;
    if (self.typeEffects(ty.function.result).array) return true;
    for (ty.function.params) |param| if (self.typeEffects(param).array) return true;
    return false;
}

fn operandEffects(self: *const CallEffects, body: Ir.Body, value: Ir.ValueId) TypeEffects {
    const i = @backingInt(value);
    if (i >= body.instructions.len) return .{ .array = true, .equality = true, .formatting = true };
    return self.typeEffects(body.instructions[i].ty);
}

fn resolve(body: Ir.Body, value: Ir.ValueId) ?Ir.FunctionId {
    var current: usize = @backingInt(value);
    // Valid forwarding operands precede their uses. Requiring this also bounds
    // malformed cyclic chains without recursion or per-query allocations.
    while (current < body.instructions.len) {
        const next: Ir.ValueId = switch (body.instructions[current].op) {
            .function_ref => |function| return function,
            .closure_init => |closure| return closure.function,
            .closure_specialize => |closure| return closure.function,
            .value_clone => |source| source,
            .local_load => |slot| blk: {
                const index = @backingInt(slot);
                if (index >= current or body.instructions[index].op != .local_slot or body.instructions[index].boxed) return null;
                for (body.instructions) |instruction| {
                    if (instruction.op == .local_store and instruction.op.local_store.slot == slot) return null;
                    if (instruction.op == .borrow_reserve and instruction.op.borrow_reserve == slot) return null;
                }
                break :blk body.instructions[index].op.local_slot;
            },
            else => return null,
        };
        const index = @backingInt(next);
        if (index >= current) return null;
        current = index;
    }
    return null;
}

pub fn containsArray(self: *const CallEffects, ty: Ir.TypeId) bool {
    return self.typeEffects(ty).array;
}

pub fn mayInvokeUserCode(self: *const CallEffects, body: Ir.Body, index: usize) bool {
    if (index >= body.instructions.len) return true;
    return switch (body.instructions[index].op) {
        .call => true,
        .binary => |binary| !binary.enum_tag and (binary.op == .eq or binary.op == .ne) and
            self.operandEffects(body, binary.lhs).equality,
        .to_string => |value| self.operandEffects(body, value).formatting,
        .print => |print| blk: {
            for (print.args) |arg| if (self.operandEffects(body, arg).formatting) break :blk true;
            break :blk false;
        },
        .extremum => |extremum| extremum.comparator != null,
        .array_contains => |contains| self.operandEffects(body, contains.value).equality,
        else => false,
    };
}

/// True only for a statically resolved call whose body cannot access arrays or
/// invoke unknown user code. Non-call and out-of-bounds queries are not proofs.
pub fn arrayLoanSafe(self: *const CallEffects, body: Ir.Body, instruction: usize) bool {
    if (instruction >= body.instructions.len) return false;
    const call = body.instructions[instruction];
    if (call.op != .call or self.typeEffects(call.ty).array) return false;
    for (call.op.call.args) |arg| {
        if (self.operandEffects(body, arg).array) return false;
        const i = @backingInt(arg);
        if (i >= body.instructions.len) return false;
        if (body.instructions[i].op == .reference_argument and
            self.typeEffects(body.instructions[i].op.reference_argument.ty).array) return false;
    }
    const function = resolve(body, call.op.call.callee) orelse return false;
    const index = @backingInt(function);
    return index < self.unsafe_functions.len and !self.unsafe_functions[index];
}

/// Exclusive source access permits effects on proven-disjoint objects, but no
/// reads or writes of the borrowed object. Scalar-cell checks remain separate.
pub fn arrayLoanSafeFor(self: *const CallEffects, body: Ir.Body, instruction: usize, source: Ir.ValueId) bool {
    if (self.arrayLoanSafe(body, instruction)) return true;
    if (instruction < body.instructions.len) {
        const op = body.instructions[instruction].op;
        if (op == .binary and !op.binary.enum_tag and (op.binary.op == .eq or op.binary.op == .ne)) {
            const lhs = @backingInt(op.binary.lhs);
            const rhs = @backingInt(op.binary.rhs);
            if (lhs >= body.instructions.len or rhs >= body.instructions.len) return false;
            const ty = body.instructions[lhs].ty;
            if (body.instructions[rhs].ty != ty) return false;
            // A root hook replaces traversal. Array-bearing operands still need
            // protection for their own reads, not just the callback's effects.
            if (!self.containsArray(ty)) {
                if (self.ir.getTypeEquality(ty)) |entry| if (entry.comparator) |hook| {
                    return self.arrays.functionExclusiveSafeFor(body, source, hook);
                };
            }
        }
    }
    return self.arrays.exclusiveSafeFor(&self.flow, body, instruction, source);
}

/// True when a call cannot mutate possibly external/shared array objects.
/// Array reads and mutations of proven fresh private outer arrays are allowed.
/// Like arrayLoanSafe, this is a snapshot query, not reference permission checking.
pub fn arrayReadLoanSafe(self: *const CallEffects, body: Ir.Body, instruction: usize) bool {
    if (instruction >= body.instructions.len) return false;
    const op = body.instructions[instruction].op;
    return switch (op) {
        .call => |call| self.readCalleeSafe(body, call.callee),
        .binary => |binary| !binary.enum_tag and (binary.op == .eq or binary.op == .ne) and !self.valueTraversalEffects(body, binary.lhs).equality_writer,
        .array_contains => |contains| !self.valueTraversalEffects(body, contains.value).equality_writer,
        .to_string => |value| !self.valueTraversalEffects(body, value).formatting_writer,
        .print => |print| blk: {
            for (print.args) |arg| if (self.valueTraversalEffects(body, arg).formatting_writer) break :blk false;
            break :blk true;
        },
        .extremum => |extremum| if (extremum.comparator) |hook| !self.hookWrites(hook) else true,
        else => false,
    };
}

/// Source-specific readonly permission. The old summary remains a fast path:
/// private builder writes do not become external effects merely by being tracked.
/// Precise overrides require published bodies and known, nonempty source flow.
pub fn arrayReadLoanSafeFor(self: *const CallEffects, body: Ir.Body, instruction: usize, source: Ir.ValueId) bool {
    if (self.arrayReadLoanSafe(body, instruction)) return true;
    if (instruction < body.instructions.len) {
        const op = body.instructions[instruction].op;
        if (op == .extremum) if (op.extremum.comparator) |hook|
            return self.arrays.functionReadSafeFor(body, source, hook);
    }
    return self.arrays.readSafeFor(&self.flow, body, instruction, source);
}

fn readCalleeSafe(self: *const CallEffects, body: Ir.Body, callee: Ir.ValueId) bool {
    // Never fall back for stored bodies: an unknown flow node can still have a
    // locally visible function_ref, e.g. after escaping through foreign code.
    for (self.ir.functions.items) |function| {
        if (function.body) |stored| {
            if (stored.instructions.ptr == body.instructions.ptr and stored.instructions.len == body.instructions.len)
                return !self.flow.mayCallUnsafe(body, callee, self.writers);
        }
    }
    const function = resolve(body, callee) orelse return false;
    const f = @backingInt(function);
    return f < self.writers.len and !self.writers[f];
}

fn isExternal(external: []const bool, value: Ir.ValueId) bool {
    const i = @backingInt(value);
    return i >= external.len or external[i];
}

fn taint(external: []bool, value: Ir.ValueId, changed: *bool) void {
    const i = @backingInt(value);
    if (i < external.len and !external[i]) {
        external[i] = true;
        changed.* = true;
    }
}

fn aliasOrigin(external: []bool, dst: Ir.ValueId, src: Ir.ValueId, changed: *bool) void {
    if (isExternal(external, src)) taint(external, dst, changed);
    if (isExternal(external, dst)) taint(external, src, changed);
}

fn findExternalOrigins(self: *const CallEffects, body: Ir.Body, external: []bool) void {
    var changed = true;
    while (changed) {
        changed = false;
        for (body.instructions, 0..) |instruction, i| {
            const dst: Ir.ValueId = @fromBackingInt(@intCast(i));
            if (instruction.boxed) taint(external, dst, &changed);
            switch (instruction.op) {
                // These allocate a new outer object, even from external inputs.
                // Nested projections are still unknown, including from literals.
                .array_literal, .value_clone, .array_clone, .array_append, .array_slice, .string_to_bytes => {},
                .array_readonly, .local_slot, .local_load => |src| aliasOrigin(external, dst, src, &changed),
                .array_view_slice => |slice| aliasOrigin(external, dst, slice.base, &changed),
                .array_set => |set| aliasOrigin(external, dst, set.array, &changed),
                .local_store => |store| aliasOrigin(external, store.slot, store.value, &changed),
                .branch => |branch| {
                    aliasOrigin(external, dst, branch.then_value, &changed);
                    if (branch.else_value) |value| aliasOrigin(external, dst, value, &changed);
                },
                .loop => |loop| {
                    if (loop.else_value) |value| aliasOrigin(external, dst, value, &changed);
                    for (body.instructions, 0..) |candidate, j| {
                        if (candidate.op != .loop_break) continue;
                        if (Ir.enclosingLoop(body, j)) |owner| {
                            if (owner == i) {
                                if (candidate.op.loop_break) |value| {
                                    aliasOrigin(external, dst, value, &changed);
                                }
                            }
                        }
                    }
                },
                // A borrow can rebind a slot behind the ordinary store graph.
                .borrow_reserve => |slot| taint(external, slot, &changed),
                // Escaping aliases must not leave their original fresh producer
                // looking private. Clones intentionally stop backward propagation.
                .closure_init => |closure| for (closure.captures) |capture| {
                    if (self.operandEffects(body, capture).array) taint(external, capture, &changed);
                },
                .field_store => |store| {
                    if (self.operandEffects(body, store.value).array) taint(external, store.value, &changed);
                },
                .borrow_store => |store| {
                    if (self.operandEffects(body, store.value).array) taint(external, store.value, &changed);
                    // Without an alias graph, a reference store may change any
                    // local array handle. Do not confuse rebinding with a write
                    // to its old array object, however.
                    for (body.instructions, 0..) |slot, s| {
                        if (slot.op == .local_slot and self.typeEffects(slot.ty).array)
                            taint(external, @fromBackingInt(@intCast(s)), &changed);
                    }
                },
                else => taint(external, dst, &changed),
            }
        }
    }
}

fn borrowRebindSafe(body: Ir.Body, borrow: Ir.ValueId) bool {
    var current: usize = @backingInt(borrow);
    while (current < body.instructions.len) {
        const next = switch (body.instructions[current].op) {
            // The caller checks exclusive reference permission. Replacing the
            // referent (including an array handle) does not mutate its old object.
            .reference_parameter => return true,
            .borrow_start => |start| if (start.index == null) start.reservation else return false,
            .borrow_reserve => return true,
            else => return false,
        };
        const n = @backingInt(next);
        if (n >= current) return false;
        current = n;
    }
    return false;
}

fn readInstructionSafe(self: *const CallEffects, body: Ir.Body, index: usize, external: []const bool) bool {
    const op = body.instructions[index].op;
    return switch (op) {
        .call => self.arrayReadLoanSafe(body, index),
        .array_set => |set| !isExternal(external, set.array),
        .array_extend => |extend| !isExternal(external, extend.array),
        .array_clear => |clear| clear.path.len == 0 and switch (clear.target) {
            .slot => |slot| !isExternal(external, slot),
            .borrow => false,
        },
        .borrow_store => |store| store.path.len == 0 and borrowRebindSafe(body, store.borrow),
        // Implicit hooks need the same transitive readonly proof as explicit
        // calls; pure comparisons must not become writes merely by using a hook.
        else => !self.mayInvokeUserCode(body, index) or self.arrayReadLoanSafe(body, index),
    };
}

fn instructionSafe(self: *const CallEffects, body: Ir.Body, index: usize) bool {
    const instruction = body.instructions[index];
    if (self.typeEffects(instruction.ty).array) return false;
    return switch (instruction.op) {
        .call => self.arrayLoanSafe(body, index),
        .reference_parameter => |parameter| !self.typeEffects(parameter.ty).array,
        .reference_argument => |argument| !self.typeEffects(argument.ty).array,
        .array_literal, .array_clone, .array_readonly, .array_slice, .array_view_slice, .array_contains, .array_set, .array_append, .array_extend, .array_clear, .string_to_bytes, .bytes_to_string => false,
        .binary => |binary| binary.enum_tag or (binary.op != .eq and binary.op != .ne) or
            !self.operandEffects(body, binary.lhs).equality,
        .to_string => |value| !self.operandEffects(body, value).formatting,
        .print => |print| blk: {
            for (print.args) |arg| if (self.operandEffects(body, arg).formatting) break :blk false;
            break :blk true;
        },
        .extremum => |extremum| !extremum.array and extremum.comparator == null,
        else => true,
    };
}

fn id(n: u32) Ir.ValueId {
    return @fromBackingInt(n);
}

const span: Ir.Span = .{ .start = 0, .end = 0 };
fn ins(ty: Ir.TypeId, op: Ir.Operation) Ir.Instruction {
    return .{ .ty = ty, .span = span, .op = op };
}

fn expectCall(effects: *const CallEffects, signature: Ir.TypeId, result: Ir.TypeId, function: Ir.FunctionId, safe: bool) !void {
    const code = [_]Ir.Instruction{
        ins(signature, .{ .function_ref = function }),
        ins(result, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    };
    try std.testing.expectEqual(safe, effects.arrayLoanSafe(.{ .instructions = &code, .result = id(1) }, 1));
}

fn testEffects(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const unit = try ir.internType(.void);
    const signature = try ir.internType(.{ .function = .{ .params = &.{}, .result = integer } });
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const pure = try ir.addFunction("pure", signature, span);
    try ir.setFunctionBody(pure, &.{ins(integer, .{ .constant = zero })}, id(0));
    const direct = try ir.addFunction("direct", signature, span);
    try ir.setFunctionBody(direct, &.{
        ins(signature, .{ .function_ref = pure }),
        ins(integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, id(1));
    const a = try ir.addFunction("a", signature, span);
    const b = try ir.addFunction("b", signature, span);
    try ir.setFunctionBody(a, &.{
        ins(signature, .{ .function_ref = b }),
        ins(integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, id(1));
    try ir.setFunctionBody(b, &.{
        ins(signature, .{ .function_ref = a }),
        ins(integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, id(1));
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const array_user = try ir.addFunction("array_user", signature, span);
    try ir.setFunctionBody(array_user, &.{
        ins(array, .{ .array_literal = &.{} }),
        ins(integer, .{ .constant = zero }),
    }, id(1));
    const bad_a = try ir.addFunction("bad_a", signature, span);
    const bad_b = try ir.addFunction("bad_b", signature, span);
    try ir.setFunctionBody(bad_a, &.{
        ins(signature, .{ .function_ref = bad_b }),
        ins(integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, id(1));
    try ir.setFunctionBody(bad_b, &.{
        ins(signature, .{ .function_ref = bad_a }),
        ins(integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
        ins(signature, .{ .function_ref = array_user }),
        ins(integer, .{ .call = .{ .callee = id(2), .args = &.{} } }),
    }, id(3));
    const foreign = try ir.addFunction("foreign", signature, span);
    try ir.setExternName(foreign, "foreign");
    const incomplete = try ir.addFunction("incomplete", signature, span);

    const reference = try ir.internType(.{ .reference = .{ .child = integer, .mutable = true } });
    const mutator_ty = try ir.internType(.{ .function = .{ .params = &.{reference}, .result = unit } });
    const mutator = try ir.addFunction("mutator", mutator_ty, span);
    try ir.setFunctionBody(mutator, &.{
        ins(unit, .{ .reference_parameter = .{ .index = 0, .ty = reference } }),
        ins(integer, .{ .borrow_read = id(0) }),
        ins(unit, .{ .borrow_store = .{ .borrow = id(0), .value = id(1), .path = &.{} } }),
    }, id(2));

    const closure = try ir.addFunction("closure", signature, span);
    ir.functions.items[@backingInt(closure)].is_closure = true;
    ir.functions.items[@backingInt(closure)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = integer, .mutable = false }});
    try ir.setFunctionBody(closure, &.{ins(integer, .{ .capture_value = 0 })}, id(0));
    const closure_user = try ir.addFunction("closure_user", signature, span);
    try ir.setFunctionBody(closure_user, &.{
        ins(integer, .{ .constant = zero }),
        ins(signature, .{ .closure_init = .{ .function = closure, .captures = &.{id(0)} } }),
        ins(signature, .{ .value_clone = id(1) }),
        ins(signature, .{ .local_slot = id(2) }),
        ins(signature, .{ .local_load = id(3) }),
        ins(integer, .{ .call = .{ .callee = id(4), .args = &.{} } }),
    }, id(5));

    const callback_ty = try ir.internType(.{ .function = .{ .params = &.{signature}, .result = integer } });
    const callback = try ir.addFunction("callback", callback_ty, span);
    try ir.setFunctionBody(callback, &.{
        ins(signature, .{ .parameter = 0 }),
        ins(integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, id(1));
    const mutable_slot = try ir.addFunction("mutable_slot", signature, span);
    try ir.setFunctionBody(mutable_slot, &.{
        ins(signature, .{ .function_ref = pure }),
        ins(signature, .{ .local_slot = id(0) }),
        ins(signature, .{ .local_load = id(1) }),
        ins(integer, .{ .call = .{ .callee = id(2), .args = &.{} } }),
        // Even a later store of the same value invalidates the resolution.
        ins(unit, .{ .local_store = .{ .slot = id(1), .value = id(0) } }),
    }, id(3));

    const specialized = try ir.addFunction("specialized", signature, span);
    ir.functions.items[@backingInt(specialized)].is_closure = true;
    ir.functions.items[@backingInt(specialized)].environment_layout = closure;
    ir.functions.items[@backingInt(specialized)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = integer, .mutable = false }});
    try ir.setFunctionBody(specialized, &.{ins(integer, .{ .capture_value = 0 })}, id(0));
    const specialize_user = try ir.addFunction("specialize_user", signature, span);
    try ir.setFunctionBody(specialize_user, &.{
        ins(integer, .{ .constant = zero }),
        ins(signature, .{ .closure_init = .{ .function = closure, .captures = &.{id(0)} } }),
        ins(signature, .{ .closure_specialize = .{ .function = specialized, .environment = id(1) } }),
        ins(integer, .{ .call = .{ .callee = id(2), .args = &.{} } }),
    }, id(3));
    const captured_callback = try ir.addFunction("captured_callback", signature, span);
    ir.functions.items[@backingInt(captured_callback)].is_closure = true;
    ir.functions.items[@backingInt(captured_callback)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = signature, .mutable = false }});
    try ir.setFunctionBody(captured_callback, &.{
        ins(signature, .{ .capture_value = 0 }),
        ins(integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, id(1));
    const global_init_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = signature } });
    const global_init = try ir.addFunction("global_init", global_init_ty, span);
    try ir.setFunctionBody(global_init, &.{ins(signature, .{ .function_ref = pure })}, id(0));
    const global = try ir.addGlobal("callback", signature, span, global_init);
    const global_callback = try ir.addFunction("global_callback", signature, span);
    try ir.setFunctionBody(global_callback, &.{
        ins(signature, .{ .global_slot = global }),
        ins(signature, .{ .local_load = id(0) }),
        ins(integer, .{ .call = .{ .callee = id(1), .args = &.{} } }),
    }, id(2));

    var effects = try init(allocator, &ir);
    defer effects.deinit();
    for ([_]Ir.FunctionId{ pure, direct, a, b, closure_user, specialize_user, global_init }) |function| try expectCall(&effects, signature, integer, function, true);
    for ([_]Ir.FunctionId{ array_user, bad_a, bad_b, foreign, incomplete, mutable_slot }) |function| try expectCall(&effects, signature, integer, function, false);
    try std.testing.expect(!effects.unsafe_functions[@backingInt(mutator)]);
    const reference_call = [_]Ir.Instruction{
        ins(integer, .{ .constant = zero }),
        ins(integer, .{ .local_slot = id(0) }),
        ins(unit, .{ .borrow_reserve = id(1) }),
        ins(unit, .{ .borrow_start = .{ .reservation = id(2), .index = null } }),
        ins(unit, .{ .reference_argument = .{ .borrow = id(3), .ty = reference } }),
        ins(mutator_ty, .{ .function_ref = mutator }),
        ins(unit, .{ .call = .{ .callee = id(5), .args = &.{id(4)} } }),
    };
    try std.testing.expect(effects.arrayLoanSafe(.{ .instructions = &reference_call, .result = id(6) }, 6));
    try std.testing.expect(effects.arrayReadLoanSafe(.{ .instructions = &reference_call, .result = id(6) }, 6));
    try std.testing.expect(!effects.arrayLoanSafe(.{ .instructions = &reference_call, .result = id(6) }, 5));
    try std.testing.expect(effects.unsafe_functions[@backingInt(callback)]);
    try std.testing.expect(effects.unsafe_functions[@backingInt(captured_callback)]);
    try std.testing.expect(effects.unsafe_functions[@backingInt(global_callback)]);
    try std.testing.expect(!effects.arrayLoanSafe(.{ .instructions = &.{}, .result = id(0) }, 0));
    var slot_call = [_]Ir.Instruction{
        ins(signature, .{ .function_ref = pure }),
        ins(signature, .{ .local_slot = id(0) }),
        ins(unit, .{ .constant = try ir.internConstant(.{ .ty = unit, .value = .void }) }),
        ins(signature, .{ .local_load = id(1) }),
        ins(integer, .{ .call = .{ .callee = id(3), .args = &.{} } }),
    };
    const slot_body: Ir.Body = .{ .instructions = &slot_call, .result = id(4) };
    try std.testing.expect(effects.arrayLoanSafe(slot_body, 4));
    slot_call[1].boxed = true;
    try std.testing.expect(!effects.arrayLoanSafe(slot_body, 4));
    slot_call[1].boxed = false;
    slot_call[2].op = .{ .borrow_reserve = id(1) };
    try std.testing.expect(!effects.arrayLoanSafe(slot_body, 4));
}

test "owning sourcefree calls scalar references closures recursion unknowns and every OOM" {
    try testEffects(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testEffects, .{});
}

fn testTypesAndHooks(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const boolean = try ir.internType(.boolean);
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const unsigned = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .unsigned } });
    const string = try ir.internType(.string);
    const enumeration = try ir.internType(.{ .enumeration = .{ .identity = 0, .name = "E", .tags = &.{.{ .name = "tag", .span = span }} } });
    const range = try ir.internType(.{ .range = integer });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const record = try ir.internType(.{ .record = .{ .identity = 1, .fields = &.{} } });
    try ir.setRecordFields(record, &.{.{ .name = "items", .ty = array, .span = span }});
    const union_ty = try ir.internType(.{ .record = .{ .identity = 2, .tagged = true, .fields = &.{} } });
    try ir.setRecordFields(union_ty, &.{.{ .name = "some", .ty = record, .span = span }});
    const scalar_record = try ir.internType(.{ .record = .{ .identity = 3, .fields = &.{} } });
    try ir.setRecordFields(scalar_record, &.{.{ .name = "value", .ty = integer, .span = span }});
    const scalar_ref = try ir.internType(.{ .reference = .{ .child = scalar_record, .mutable = false } });
    const array_ref = try ir.internType(.{ .reference = .{ .child = union_ty, .mutable = false } });
    const array_fn = try ir.internType(.{ .function = .{ .params = &.{array}, .result = array } });
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const unit_value = try ir.internConstant(.{ .ty = unit, .value = .void });

    var safe: std.ArrayList(Ir.FunctionId) = .empty;
    defer safe.deinit(allocator);
    var unsafe_: std.ArrayList(Ir.FunctionId) = .empty;
    defer unsafe_.deinit(allocator);
    // Merely carrying a function whose signature contains arrays is harmless.
    const scalar_types = [_]Ir.TypeId{ boolean, integer, unsigned, string, enumeration, range, scalar_record, scalar_ref, array_fn, try ir.internType(.rune), try ir.internType(.{ .float = 64 }) };
    for (scalar_types, 0..) |ty, i| {
        const name = try std.fmt.allocPrint(allocator, "scalar_{d}", .{i});
        defer allocator.free(name);
        const signature = try ir.internType(.{ .function = .{ .params = &.{ty}, .result = unit } });
        const function = try ir.addFunction(name, signature, span);
        const op: Ir.Operation = if (ir.getType(ty).? == .reference)
            .{ .reference_parameter = .{ .index = 0, .ty = ty } }
        else
            .{ .parameter = 0 };
        try ir.setFunctionBody(function, &.{ ins(if (ir.getType(ty).? == .reference) unit else ty, op), ins(unit, .{ .constant = unit_value }) }, id(1));
        try safe.append(allocator, function);
    }
    for ([_]Ir.TypeId{ array, record, union_ty, array_ref }, 0..) |ty, i| {
        const name = try std.fmt.allocPrint(allocator, "aggregate_{d}", .{i});
        defer allocator.free(name);
        const signature = try ir.internType(.{ .function = .{ .params = &.{ty}, .result = unit } });
        const function = try ir.addFunction(name, signature, span);
        const op: Ir.Operation = if (ty == array_ref) .{ .reference_parameter = .{ .index = 0, .ty = ty } } else .{ .parameter = 0 };
        try ir.setFunctionBody(function, &.{ ins(if (ty == array_ref) unit else ty, op), ins(unit, .{ .constant = unit_value }) }, id(1));
        try unsafe_.append(allocator, function);
    }
    // Scalar-result array operations must still poison the entire body.
    const operations = [_]Ir.Instruction{
        ins(unsigned, .{ .array_len = id(0) }),
        ins(integer, .{ .iteration_len = id(0) }),
        ins(integer, .{ .array_index = .{ .array = id(0), .index = id(1) } }),
        ins(array, .{ .array_clone = id(0) }),
        ins(array, .{ .value_clone = id(0) }),
        ins(array, .{ .array_set = .{ .array = id(0), .index = id(1), .value = id(1) } }),
    };
    for (operations, 0..) |operation, i| {
        const name = try std.fmt.allocPrint(allocator, "array_op_{d}", .{i});
        defer allocator.free(name);
        const signature = try ir.internType(.{ .function = .{ .params = &.{array}, .result = operation.ty } });
        const function = try ir.addFunction(name, signature, span);
        try ir.setFunctionBody(function, &.{ ins(array, .{ .parameter = 0 }), ins(integer, .{ .constant = zero }), operation }, id(2));
        try unsafe_.append(allocator, function);
    }

    const eq_ty = try ir.internType(.{ .function = .{ .params = &.{ enumeration, enumeration }, .result = boolean } });
    const eq = try ir.addFunction("eq_hook", eq_ty, span);
    const yes = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
    try ir.setFunctionBody(eq, &.{ins(boolean, .{ .constant = yes })}, id(0));
    try ir.setTypeEquality(enumeration, eq);
    const fmt_ty = try ir.internType(.{ .function = .{ .params = &.{enumeration}, .result = string } });
    const fmt = try ir.addFunction("fmt_hook", fmt_ty, span);
    const text = try ir.internConstant(.{ .ty = string, .value = .{ .string = "tag" } });
    try ir.setFunctionBody(fmt, &.{ins(string, .{ .constant = text })}, id(0));
    try ir.setTypeFormatting(enumeration, "E", fmt);
    // Exclusive loans stay conservative; readonly loans can prove pure hooks safe.
    const wrapper = try ir.internType(.{ .record = .{ .identity = 4, .fields = &.{} } });
    try ir.setRecordFields(wrapper, &.{.{ .name = "e", .ty = enumeration, .span = span }});
    for ([_]Ir.TypeId{ enumeration, wrapper }, 0..) |ty, i| {
        const name = try std.fmt.allocPrint(allocator, "hooks_{d}", .{i});
        defer allocator.free(name);
        const signature = try ir.internType(.{ .function = .{ .params = &.{ty}, .result = unit } });
        const function = try ir.addFunction(name, signature, span);
        try ir.setFunctionBody(function, &.{
            ins(ty, .{ .parameter = 0 }),
            ins(boolean, .{ .binary = .{ .op = .eq, .lhs = id(0), .rhs = id(0) } }),
            ins(string, .{ .to_string = id(0) }),
            ins(unit, .{ .print = .{ .args = &.{id(0)}, .newline = true } }),
        }, id(3));
        try unsafe_.append(allocator, function);
    }
    const tag_test = try ir.addFunction("raw_tag", eq_ty, span);
    try ir.setFunctionBody(tag_test, &.{
        ins(enumeration, .{ .parameter = 0 }),
        ins(enumeration, .{ .parameter = 1 }),
        ins(boolean, .{ .binary = .{ .op = .eq, .lhs = id(0), .rhs = id(1), .enum_tag = true } }),
    }, id(2));
    try safe.append(allocator, tag_test);
    try ir.verify();
    var effects = try init(allocator, &ir);
    defer effects.deinit();
    for (safe.items) |function| try std.testing.expect(!effects.unsafe_functions[@backingInt(function)]);
    for (unsafe_.items) |function| try std.testing.expect(effects.unsafe_functions[@backingInt(function)]);

    // Each hook invokes user code, but these concrete hooks never write arrays.
    const hooked_body = ir.getFunction(unsafe_.items[unsafe_.items.len - 1]).?.body.?;
    for (1..4) |i| {
        try std.testing.expect(!effects.instructionSafe(hooked_body, i));
        try std.testing.expect(effects.readInstructionSafe(hooked_body, i, &.{}));
    }
}

test "sourcefree owning scalar types array aggregates operations and implicit hooks with OOM" {
    try testTypesAndHooks(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTypesAndHooks, .{});
}

const ReadCallback = enum { pure, scalar_capture, callback_capture, array_capture, clone_array_capture, recursive_safe, recursive_writer, unknown, foreign };

fn testReadCallbacks(allocator: std.mem.Allocator, mode: ReadCallback) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const unit = try ir.internType(.void);
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const readonly = try ir.internType(.{ .array = .{ .child = integer } });
    const callback_ty = try ir.internType(.{ .function = .{ .params = &.{integer}, .result = integer } });
    const apply_ty = try ir.internType(.{ .function = .{ .params = &.{ callback_ty, integer }, .result = integer } });
    const factory_ty = try ir.internType(.{ .function = .{ .params = &.{callback_ty}, .result = callback_ty } });
    const map_ty = try ir.internType(.{ .function = .{ .params = &.{ readonly, callback_ty }, .result = array } });
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const callback = try ir.addFunction("callback", callback_ty, span);
    const writer = mode == .array_capture or mode == .clone_array_capture or mode == .recursive_writer;
    switch (mode) {
        .scalar_capture, .array_capture, .clone_array_capture, .recursive_writer => {
            const function = &ir.functions.items[@backingInt(callback)];
            function.is_closure = true;
            function.captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = if (writer) array else integer, .mutable = false }});
            if (writer) {
                try ir.setFunctionBody(callback, &.{
                    ins(array, .{ .capture_value = 0 }),
                    ins(array, .{ .local_slot = id(0) }),
                    ins(unit, .{ .array_clear = .{ .target = .{ .slot = id(1) } } }),
                    ins(integer, .{ .parameter = 0 }),
                }, id(3));
            } else try ir.setFunctionBody(callback, &.{ins(integer, .{ .capture_value = 0 })}, id(0));
        },
        .foreign => try ir.setExternName(callback, "foreign_callback"),
        else => try ir.setFunctionBody(callback, &.{ins(integer, .{ .parameter = 0 })}, id(0)),
    }
    const apply = try ir.addFunction("invoke", apply_ty, span);
    const wrapper = try ir.addFunction("invoke_wrapper", apply_ty, span);
    try ir.setFunctionBody(apply, &.{
        ins(callback_ty, .{ .parameter = 0 }),
        ins(integer, .{ .parameter = 1 }),
        ins(integer, .{ .call = .{ .callee = id(0), .args = &.{id(1)} } }),
    }, id(2));
    if (mode == .recursive_safe or mode == .recursive_writer) {
        const recursive = try ir.addFunction("recursive", apply_ty, span);
        try ir.setFunctionBody(recursive, &.{
            ins(callback_ty, .{ .parameter = 0 }),
            ins(integer, .{ .parameter = 1 }),
            ins(apply_ty, .{ .function_ref = wrapper }),
            ins(integer, .{ .call = .{ .callee = id(2), .args = &.{ id(0), id(1) } } }),
            ins(apply_ty, .{ .function_ref = apply }),
            ins(integer, .{ .call = .{ .callee = id(4), .args = &.{ id(0), id(1) } } }),
        }, id(5));
        try ir.setFunctionBody(wrapper, &.{
            ins(callback_ty, .{ .parameter = 0 }),
            ins(integer, .{ .parameter = 1 }),
            ins(apply_ty, .{ .function_ref = recursive }),
            ins(integer, .{ .call = .{ .callee = id(2), .args = &.{ id(0), id(1) } } }),
        }, id(3));
    } else try ir.setFunctionBody(wrapper, &.{
        ins(callback_ty, .{ .parameter = 0 }),
        ins(integer, .{ .parameter = 1 }),
        ins(apply_ty, .{ .function_ref = apply }),
        ins(integer, .{ .call = .{ .callee = id(2), .args = &.{ id(0), id(1) } } }),
    }, id(3));
    const factory = try ir.addFunction("callback_factory", factory_ty, span);
    try ir.setFunctionBody(factory, &.{ins(callback_ty, .{ .parameter = 0 })}, id(0));
    const map = try ir.addFunction("map_like", map_ty, span);
    try ir.setFunctionBody(map, &.{
        ins(readonly, .{ .parameter = 0 }),
        ins(callback_ty, .{ .parameter = 1 }),
        ins(integer, .{ .constant = zero }),
        ins(integer, .{ .array_index = .{ .array = id(0), .index = id(2) } }),
        ins(apply_ty, .{ .function_ref = wrapper }),
        ins(integer, .{ .call = .{ .callee = id(4), .args = &.{ id(1), id(3) } } }),
        ins(array, .{ .array_literal = &.{id(5)} }),
        ins(array, .{ .local_slot = id(6) }),
        ins(array, .{ .local_load = id(7) }),
        ins(array, .{ .array_set = .{ .array = id(8), .index = id(2), .value = id(5) } }),
        ins(unit, .{ .local_store = .{ .slot = id(7), .value = id(9) } }),
        ins(unit, .{ .array_clear = .{ .target = .{ .slot = id(7) } } }),
        ins(array, .{ .local_load = id(7) }),
    }, id(12));
    const main_ty = try ir.internType(.{ .function = .{ .params = if (mode == .unknown) &.{callback_ty} else &.{}, .result = array } });
    const main = try ir.addFunction("entry", main_ty, span);
    const callback_op: Ir.Operation = switch (mode) {
        .scalar_capture => .{ .closure_init = .{ .function = callback, .captures = &.{id(0)} } },
        .array_capture, .clone_array_capture, .recursive_writer => .{ .closure_init = .{ .function = callback, .captures = &.{id(1)} } },
        .unknown => .{ .parameter = 0 },
        else => .{ .function_ref = callback },
    };
    var forwarded_callback: Ir.Operation = .{ .value_clone = id(5) };
    if (mode == .callback_capture) {
        const holder = try ir.addFunction("captured_callback", callback_ty, span);
        ir.functions.items[@backingInt(holder)].is_closure = true;
        ir.functions.items[@backingInt(holder)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = callback_ty, .mutable = false }});
        try ir.setFunctionBody(holder, &.{
            ins(callback_ty, .{ .capture_value = 0 }),
            ins(integer, .{ .parameter = 0 }),
            ins(integer, .{ .call = .{ .callee = id(0), .args = &.{id(1)} } }),
        }, id(2));
        forwarded_callback = .{ .closure_init = .{ .function = holder, .captures = &.{id(5)} } };
    }
    try ir.setFunctionBody(main, &.{
        ins(integer, .{ .constant = zero }),
        ins(array, .{ .array_literal = &.{id(0)} }),
        ins(readonly, .{ .array_readonly = id(1) }),
        ins(callback_ty, callback_op),
        ins(factory_ty, .{ .function_ref = factory }),
        ins(callback_ty, .{ .call = .{ .callee = id(4), .args = &.{id(3)} } }),
        ins(callback_ty, forwarded_callback),
        ins(map_ty, .{ .function_ref = map }),
        ins(array, if (mode == .clone_array_capture) .{ .value_clone = id(1) } else .{ .call = .{ .callee = id(7), .args = &.{ id(2), id(6) } } }),
        ins(array, .{ .value_clone = id(1) }),
        ins(readonly, .{ .array_readonly = id(9) }),
        ins(array, .{ .call = .{ .callee = id(7), .args = &.{ id(10), id(6) } } }),
        ins(array, .{ .array_literal = &.{id(0)} }),
        ins(readonly, .{ .array_readonly = id(12) }),
        ins(array, .{ .call = .{ .callee = id(7), .args = &.{ id(13), id(6) } } }),
    }, id(14));
    if (mode == .unknown) {
        // A mutable callable cell remains unknown even when its only visible
        // initial candidate happens to be pure.
        var cell = ins(callback_ty, .{ .local_slot = id(0) });
        cell.boxed = true;
        const caller_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = array } });
        const caller = try ir.addFunction("unknown_caller", caller_ty, span);
        try ir.setFunctionBody(caller, &.{
            ins(callback_ty, .{ .function_ref = callback }),
            cell,
            ins(callback_ty, .{ .local_load = id(1) }),
            ins(main_ty, .{ .function_ref = main }),
            ins(array, .{ .call = .{ .callee = id(3), .args = &.{id(2)} } }),
        }, id(4));
    }
    try ir.verify();
    var effects = try init(allocator, &ir);
    defer effects.deinit();
    const safe = !writer and mode != .unknown and mode != .foreign;
    if (mode == .unknown) try std.testing.expect(effects.flow.parameterUnknown(main, 0));
    const body = ir.getFunction(main).?.body.?;
    try std.testing.expectEqual(safe, effects.arrayReadLoanSafe(body, 8));
    try std.testing.expectEqual(safe, effects.arrayReadLoanSafeFor(body, 8, id(2)));
    const precise_safe = mode != .unknown and mode != .foreign;
    try std.testing.expectEqual(precise_safe, effects.arrayReadLoanSafeFor(body, 11, id(10)));
    try std.testing.expectEqual(precise_safe, effects.arrayReadLoanSafeFor(body, 14, id(13)));
    const map_body = ir.getFunction(map).?.body.?;
    // Query the real callback invocation against the map's formal source, not
    // just the outer call: only cloned/unrelated inputs reach this specialization.
    try std.testing.expectEqual(safe or mode == .clone_array_capture, effects.arrayReadLoanSafeFor(map_body, 5, id(0)));
    // Invalid/empty source sets are not disjointness proofs for a writer.
    if (writer) {
        try std.testing.expect(!effects.arrayReadLoanSafeFor(body, 11, id(1000)));
        try std.testing.expect(!effects.arrayReadLoanSafeFor(body, 11, id(0)));
    }
    try std.testing.expect(!effects.arrayLoanSafe(body, 8));
    try std.testing.expectEqual(!safe, effects.writers[@backingInt(map)]);
    try std.testing.expectEqual(!safe, effects.writers[@backingInt(wrapper)]);
    try std.testing.expect(!effects.arrayReadLoanSafe(body, 7));
    try std.testing.expect(!effects.arrayReadLoanSafe(body, 100));
    // Temporary test bodies retain the old static resolution fallback.
    const temporary = [_]Ir.Instruction{
        ins(map_ty, .{ .function_ref = map }),
        ins(array, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    };
    try std.testing.expectEqual(safe, effects.arrayReadLoanSafe(.{ .instructions = &temporary, .result = id(1) }, 1));
    try std.testing.expectEqual(safe, effects.arrayReadLoanSafeFor(.{ .instructions = &temporary, .result = id(1) }, 1, id(0)));
}

fn testReadOrigins(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const unit = try ir.internType(.void);
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const nested = try ir.internType(.{ .array = .{ .child = array, .mutable = true } });
    const readonly = try ir.internType(.{ .array = .{ .child = integer } });
    const signature = try ir.internType(.{ .function = .{ .params = &.{array}, .result = array } });
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const factory_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = array } });
    const factory = try ir.addFunction("fresh_factory", factory_ty, span);
    try ir.setFunctionBody(factory, &.{ins(array, .{ .array_literal = &.{} })}, id(0));
    // Each producer is followed by both array_set and array_clear through a
    // mutable slot. Calls returning fresh arrays intentionally lose precision.
    const cases = [_]struct { op: Ir.Operation, safe: bool, boxed: bool = false }{
        .{ .op = .{ .array_literal = &.{id(1)} }, .safe = true },
        .{ .op = .{ .value_clone = id(0) }, .safe = true },
        .{ .op = .{ .array_clone = id(0) }, .safe = true },
        .{ .op = .{ .array_append = .{ .lhs = id(0), .rhs = id(0) } }, .safe = true },
        .{ .op = .{ .array_slice = .{ .base = id(0), .start = null, .end = null } }, .safe = true },
        .{ .op = .{ .parameter = 0 }, .safe = false },
        .{ .op = .{ .array_index = .{ .array = id(2), .index = id(1) } }, .safe = false },
        .{ .op = .{ .call = .{ .callee = id(3), .args = &.{} } }, .safe = false },
        .{ .op = .{ .array_literal = &.{id(1)} }, .safe = false, .boxed = true },
    };
    var functions: [cases.len]Ir.FunctionId = undefined;
    for (cases, &functions, 0..) |case, *function, i| {
        const name = try std.fmt.allocPrint(allocator, "origin_{d}", .{i});
        defer allocator.free(name);
        function.* = try ir.addFunction(name, signature, span);
        var slot = ins(array, .{ .local_slot = id(4) });
        slot.boxed = case.boxed;
        try ir.setFunctionBody(function.*, &.{
            ins(array, .{ .parameter = 0 }),
            ins(integer, .{ .constant = zero }),
            ins(nested, .{ .array_literal = &.{id(0)} }),
            ins(factory_ty, .{ .function_ref = factory }),
            ins(array, case.op),
            slot,
            ins(array, .{ .local_load = id(5) }),
            ins(array, .{ .array_set = .{ .array = id(6), .index = id(1), .value = id(1) } }),
            ins(unit, .{ .local_store = .{ .slot = id(5), .value = id(7) } }),
            ins(unit, .{ .array_clear = .{ .target = .{ .slot = id(5) } } }),
            ins(array, .{ .local_load = id(5) }),
        }, id(10));
    }
    // Rebinding a whole reference changes a handle, not its backing object.
    const reference = try ir.internType(.{ .reference = .{ .child = array, .mutable = true } });
    const rebind_ty = try ir.internType(.{ .function = .{ .params = &.{reference}, .result = unit } });
    const rebind = try ir.addFunction("rebind_array_handle", rebind_ty, span);
    try ir.setFunctionBody(rebind, &.{
        ins(unit, .{ .reference_parameter = .{ .index = 0, .ty = reference } }),
        ins(array, .{ .array_literal = &.{} }),
        ins(unit, .{ .borrow_store = .{ .borrow = id(0), .value = id(1), .path = &.{} } }),
    }, id(2));
    const indexed_ty = try ir.internType(.{ .function = .{ .params = &.{array}, .result = unit } });
    const indexed = try ir.addFunction("indexed_borrow_write", indexed_ty, span);
    try ir.setFunctionBody(indexed, &.{
        ins(array, .{ .parameter = 0 }),
        ins(array, .{ .local_slot = id(0) }),
        ins(integer, .{ .constant = zero }),
        ins(unit, .{ .borrow_reserve = id(1) }),
        ins(unit, .{ .borrow_start = .{ .reservation = id(3), .index = id(2) } }),
        ins(unit, .{ .borrow_store = .{ .borrow = id(4), .value = id(2), .path = &.{} } }),
    }, id(5));
    try ir.verify();
    var effects = try init(allocator, &ir);
    defer effects.deinit();
    for (cases, functions) |case, function| {
        try std.testing.expectEqual(!case.safe, effects.writers[@backingInt(function)]);
        const body = ir.getFunction(function).?.body.?;
        var external: [11]bool = @splat(false);
        effects.findExternalOrigins(body, &external);
        try std.testing.expectEqual(!case.safe, external[6]);
    }
    try std.testing.expect(!effects.writers[@backingInt(rebind)]);
    try std.testing.expect(effects.writers[@backingInt(indexed)]);
    // Readonly conversions share storage rather than proving freshness.
    const aliases = [_]Ir.Instruction{
        ins(array, .{ .parameter = 0 }),
        ins(readonly, .{ .array_readonly = id(0) }),
        ins(array, .{ .array_clone = id(0) }),
        ins(readonly, .{ .array_readonly = id(2) }),
        ins(array, .{ .local_slot = id(2) }),
        ins(unit, .{ .local_store = .{ .slot = id(4), .value = id(0) } }),
        ins(array, .{ .local_load = id(4) }),
    };
    var external: [aliases.len]bool = @splat(false);
    effects.findExternalOrigins(.{ .instructions = &aliases, .result = id(6) }, &external);
    // A later store joins origins flow-insensitively, including the clone's
    // aliases; it must not leave an earlier load appearing private.
    try std.testing.expect(external[1] and external[3] and external[6]);
}

const SourceTarget = enum { same, different, hidden, escaped, escaped_record, set_same, set_different, extend_same, extend_different };

fn testSourceTargets(allocator: std.mem.Allocator, mode: SourceTarget) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const factory_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = array } });
    const identity_ty = try ir.internType(.{ .function = .{ .params = &.{array}, .result = array } });
    const writer_ty = try ir.internType(.{ .function = .{ .params = &.{array}, .result = unit } });
    const record = try ir.internType(.{ .record = .{ .identity = 102, .fields = &.{} } });
    try ir.setRecordFields(record, &.{.{ .name = "hidden", .ty = array, .span = span }});
    const factory = try ir.addFunction("fresh", factory_ty, span);
    try ir.setFunctionBody(factory, &.{ins(array, .{ .array_literal = &.{} })}, id(0));
    const identity = try ir.addFunction("identity", identity_ty, span);
    try ir.setFunctionBody(identity, &.{
        ins(array, .{ .parameter = 0 }),
        ins(unit, .{ .return_value = id(0) }),
    }, id(1));
    const writer = try ir.addFunction("writer", writer_ty, span);
    if (mode == .set_same or mode == .set_different) {
        const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
        const void_value = try ir.internConstant(.{ .ty = unit, .value = .void });
        try ir.setFunctionBody(writer, &.{
            ins(array, .{ .parameter = 0 }),
            ins(integer, .{ .constant = zero }),
            ins(array, .{ .array_set = .{ .array = id(0), .index = id(1), .value = id(1) } }),
            ins(unit, .{ .constant = void_value }),
        }, id(3));
    } else if (mode == .extend_same or mode == .extend_different) {
        try ir.setFunctionBody(writer, &.{
            ins(array, .{ .parameter = 0 }),
            ins(array, .{ .array_literal = &.{} }),
            ins(unit, .{ .array_extend = .{ .array = id(0), .rhs = id(1) } }),
        }, id(2));
    } else try ir.setFunctionBody(writer, &.{
        ins(array, .{ .parameter = 0 }),
        ins(array, .{ .local_slot = id(0) }),
        ins(unit, .{ .array_clear = .{ .target = .{ .slot = id(1) } } }),
    }, id(2));
    const carrier = try ir.internType(.{ .record = .{ .identity = 103, .fields = &.{} } });
    try ir.setRecordFields(carrier, &.{.{ .name = "callback", .ty = writer_ty, .span = span }});
    const escape_ty = try ir.internType(.{ .function = .{ .params = &.{if (mode == .escaped_record) carrier else writer_ty}, .result = unit } });
    const escape = try ir.addFunction("foreign_callback_consumer", escape_ty, span);
    // An unresolved body models incomplete/foreign code without requiring a
    // callback ABI, which Nov does not yet expose to C.
    const void_value = try ir.internConstant(.{ .ty = unit, .value = .void });
    const main = try ir.addFunction("entry", writer_ty, span);
    try ir.setFunctionBody(main, &.{
        ins(array, .{ .parameter = 0 }), // No incoming origins is not TOP or disjoint.
        ins(array, .{ .array_literal = &.{} }),
        ins(factory_ty, .{ .function_ref = factory }),
        ins(array, .{ .call = .{ .callee = id(2), .args = &.{} } }),
        ins(record, .{ .record_init = &.{id(1)} }),
        ins(array, .{ .field_read = .{ .base = id(4), .index = 0 } }),
        ins(identity_ty, .{ .function_ref = identity }),
        ins(array, .{ .call = .{ .callee = id(6), .args = &.{switch (mode) {
            .same, .set_same, .extend_same => id(1),
            .different, .escaped, .escaped_record, .set_different, .extend_different => id(3),
            .hidden => id(5),
        }} } }),
        ins(writer_ty, .{ .function_ref = writer }),
        ins(unit, .{ .call = .{ .callee = id(8), .args = &.{id(7)} } }),
        ins(escape_ty, .{ .function_ref = escape }),
        ins(unit, if (mode == .escaped) .{ .call = .{ .callee = id(10), .args = &.{id(8)} } } else .{ .constant = void_value }),
        ins(carrier, .{ .record_init = &.{id(8)} }),
        ins(unit, if (mode == .escaped_record) .{ .call = .{ .callee = id(10), .args = &.{id(12)} } } else .{ .constant = void_value }),
    }, id(13));
    // Bodies are structurally checked on publication. The intentionally missing
    // escape body exercises incomplete snapshots, so whole-IR verify must wait.
    var effects = try init(allocator, &ir);
    defer effects.deinit();
    const body = ir.getFunction(main).?.body.?;
    try std.testing.expect(!effects.arrayReadLoanSafe(body, 9));
    try std.testing.expectEqual(mode == .different or mode == .set_different or mode == .extend_different, effects.arrayReadLoanSafeFor(body, 9, id(1)));
    try std.testing.expect(!effects.arrayReadLoanSafeFor(body, 9, id(0)));
    try std.testing.expect(!effects.arrayReadLoanSafeFor(body, 9, id(5)));
}

test "readonly loans source-specific formal writes fresh factory explicit returns empty unknown and every OOM" {
    inline for (std.meta.tags(SourceTarget)) |mode| {
        try testSourceTargets(std.testing.allocator, mode);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSourceTargets, .{mode});
    }
}

const ParameterCallback = enum { pure, different, same };

fn testParameterCallbacks(allocator: std.mem.Allocator, mode: ParameterCallback) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const integer = try ir.internType(.{ .integer = .{ .bits = 32, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const callback_ty = try ir.internType(.{ .function = .{ .params = &.{integer}, .result = integer } });
    const wrapper_ty = try ir.internType(.{ .function = .{ .params = &.{ array, callback_ty }, .result = integer } });
    const entry_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
    var unknown_cell = ins(entry_ty, .{ .local_slot = id(6) });
    unknown_cell.boxed = true;
    const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const empty = try ir.internConstant(.{ .ty = unit, .value = .void });
    const callback = try ir.addFunction("captured_callback", callback_ty, span);
    const specialized = try ir.addFunction("specialized_callback", callback_ty, span);
    for ([_]Ir.FunctionId{ callback, specialized }) |function| {
        const f = &ir.functions.items[@backingInt(function)];
        f.is_closure = true;
        f.captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = array, .mutable = false }});
        if (function == specialized) f.environment_layout = callback;
        try ir.setFunctionBody(function, &.{
            ins(array, .{ .capture_value = 0 }),
            ins(array, .{ .local_slot = id(0) }),
            ins(unit, if (mode == .pure) .{ .constant = empty } else .{ .array_clear = .{ .target = .{ .slot = id(1) } } }),
            ins(integer, .{ .parameter = 0 }),
        }, id(3));
    }
    const wrapper = try ir.addFunction("traverse", wrapper_ty, span);
    try ir.setFunctionBody(wrapper, &.{
        ins(array, .{ .parameter = 0 }),
        ins(callback_ty, .{ .parameter = 1 }),
        ins(callback_ty, .{ .value_clone = id(1) }),
        ins(integer, .{ .constant = zero }),
        ins(integer, .{ .call = .{ .callee = id(2), .args = &.{id(3)} } }),
    }, id(4));
    const entry = try ir.addFunction("entry", entry_ty, span);
    try ir.setFunctionBody(entry, &.{
        ins(array, .{ .array_literal = &.{} }),
        ins(array, .{ .array_literal = &.{} }),
        ins(callback_ty, .{ .closure_init = .{ .function = callback, .captures = &.{if (mode == .same) id(0) else id(1)} } }),
        ins(callback_ty, .{ .closure_specialize = .{ .function = specialized, .environment = id(2) } }),
        ins(wrapper_ty, .{ .function_ref = wrapper }),
        ins(integer, .{ .call = .{ .callee = id(4), .args = &.{ id(0), id(3) } } }),
        ins(entry_ty, .{ .function_ref = entry }),
        unknown_cell,
        ins(entry_ty, .{ .local_load = id(7) }),
        // An unrelated unknown call must not make traverse's array formal TOP.
        ins(unit, .{ .call = .{ .callee = id(8), .args = &.{} } }),
    }, id(9));
    try ir.verify();
    var effects = try init(allocator, &ir);
    defer effects.deinit();
    const body = ir.getFunction(wrapper).?.body.?;
    try std.testing.expectEqual(mode == .pure, effects.arrayReadLoanSafe(body, 4));
    try std.testing.expectEqual(mode != .same, effects.arrayReadLoanSafeFor(body, 4, id(0)));
    try std.testing.expect(effects.flow.possibleCallees(body, id(1)) != null);
    const formal = effects.arrays.functions[@backingInt(wrapper)].parameters;
    try std.testing.expect(!effects.arrays.unknown[formal]);
    try std.testing.expect(!effects.arrays.unsafe_functions[@backingInt(specialized)]);
    try std.testing.expect(!effects.arrayReadLoanSafe(ir.getFunction(entry).?.body.?, 9));
}

test "readonly loans parameter specialization pure and disjoint captures survive unrelated unknown calls with OOM" {
    inline for (std.meta.tags(ParameterCallback)) |mode| {
        try testParameterCallbacks(std.testing.allocator, mode);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParameterCallbacks, .{mode});
    }
}

const SourceCapture = enum { immutable, mutable, rebind, aggregate };

fn testSourceCaptures(allocator: std.mem.Allocator, mode: SourceCapture) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const integer = try ir.internType(.{ .integer = .{ .bits = 32, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const record = try ir.internType(.{ .record = .{ .identity = 101, .fields = &.{} } });
    try ir.setRecordFields(record, &.{.{ .name = "hidden", .ty = array, .span = span }});
    const callback_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
    const wrapper_ty = try ir.internType(.{ .function = .{ .params = &.{callback_ty}, .result = unit } });
    const mutable = mode == .mutable or mode == .rebind;
    const callback = try ir.addFunction("writer", callback_ty, span);
    ir.functions.items[@backingInt(callback)].is_closure = true;
    ir.functions.items[@backingInt(callback)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = if (mode == .aggregate) record else array, .mutable = mutable }});
    if (mode == .aggregate) {
        try ir.setFunctionBody(callback, &.{
            ins(record, .{ .capture_value = 0 }),
            ins(array, .{ .field_read = .{ .base = id(0), .index = 0 } }),
            ins(array, .{ .local_slot = id(1) }),
            ins(unit, .{ .array_clear = .{ .target = .{ .slot = id(2) } } }),
        }, id(3));
    } else if (mutable) {
        var cell = ins(array, .{ .capture_cell = 0 });
        cell.boxed = true;
        if (mode == .rebind) try ir.setFunctionBody(callback, &.{
            cell,
            ins(array, .{ .array_literal = &.{} }),
            ins(unit, .{ .local_store = .{ .slot = id(0), .value = id(1) } }),
            ins(unit, .{ .array_clear = .{ .target = .{ .slot = id(0) } } }),
        }, id(3)) else try ir.setFunctionBody(callback, &.{
            cell,
            ins(unit, .{ .array_clear = .{ .target = .{ .slot = id(0) } } }),
        }, id(1));
    } else try ir.setFunctionBody(callback, &.{
        ins(array, .{ .capture_value = 0 }),
        ins(array, .{ .local_slot = id(0) }),
        ins(unit, .{ .array_clear = .{ .target = .{ .slot = id(1) } } }),
    }, id(2));
    const pure = try ir.addFunction("pure", callback_ty, span);
    const void_value = try ir.internConstant(.{ .ty = unit, .value = .void });
    try ir.setFunctionBody(pure, &.{ins(unit, .{ .constant = void_value })}, id(0));
    const wrapper = try ir.addFunction("wrapper", wrapper_ty, span);
    try ir.setFunctionBody(wrapper, &.{
        ins(callback_ty, .{ .parameter = 0 }),
        ins(unit, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, id(1));
    const main = try ir.addFunction("entry", callback_ty, span);
    var slot = ins(array, .{ .local_slot = id(0) });
    slot.boxed = mutable;
    const captured = if (mode == .aggregate) id(3) else if (mutable) id(1) else id(0);
    try ir.setFunctionBody(main, &.{
        ins(array, .{ .array_literal = &.{} }),
        slot,
        ins(array, .{ .array_literal = &.{} }),
        ins(record, .{ .record_init = &.{id(0)} }),
        ins(callback_ty, .{ .closure_init = .{ .function = callback, .captures = &.{captured} } }),
        ins(callback_ty, .{ .function_ref = pure }),
        ins(callback_ty, .{ .local_slot = id(5) }),
        ins(unit, .{ .local_store = .{ .slot = id(6), .value = id(4) } }),
        ins(callback_ty, .{ .local_load = id(6) }),
        ins(wrapper_ty, .{ .function_ref = wrapper }),
        ins(unit, .{ .call = .{ .callee = id(9), .args = &.{id(8)} } }),
        ins(array, .{ .value_clone = id(0) }),
        ins(unit, .{ .call = .{ .callee = id(9), .args = &.{id(8)} } }),
        ins(unit, .{ .local_store = .{ .slot = id(1), .value = id(2) } }),
        ins(unit, .{ .call = .{ .callee = id(9), .args = &.{id(8)} } }),
    }, id(14));
    try ir.verify();
    var effects = try init(allocator, &ir);
    defer effects.deinit();
    const body = ir.getFunction(main).?.body.?;
    try std.testing.expect(!effects.arrayReadLoanSafe(body, 10));
    try std.testing.expect(!effects.arrayReadLoanSafeFor(body, 10, id(0)));
    try std.testing.expectEqual(mode != .aggregate, effects.arrayReadLoanSafeFor(body, 12, id(11)));
    // A store through the caller's captured slot reaches the callee cell, and
    // the callee's rebind reaches that same caller slot in the opposite direction.
    try std.testing.expectEqual(mode == .immutable, effects.arrayReadLoanSafeFor(body, 14, id(2)));
    if (mode == .rebind) {
        const cell = effects.arrays.functions[@backingInt(callback)].captures;
        const caller_slot = effects.arrays.functions[@backingInt(main)].values + 1;
        const width = effects.arrays.width;
        try std.testing.expectEqualSlices(bool, effects.arrays.origins[cell * width ..][0..width], effects.arrays.origins[caller_slot * width ..][0..width]);
    }
}

test "readonly loans source-specific reassigned callback aliases mutable cells rebind hidden aggregates and every OOM" {
    inline for (std.meta.tags(SourceCapture)) |mode| {
        try testSourceCaptures(std.testing.allocator, mode);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSourceCaptures, .{mode});
    }
}

fn testUnknownArrayInputs(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const integer = try ir.internType(.{ .integer = .{ .bits = 32, .signedness = .signed } });
    const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const writer_ty = try ir.internType(.{ .function = .{ .params = &.{array}, .result = unit } });
    const dispatch_ty = try ir.internType(.{ .function = .{ .params = &.{ array, array }, .result = unit } });
    const entry_ty = try ir.internType(.{ .function = .{ .params = &.{dispatch_ty}, .result = unit } });
    const writer = try ir.addFunction("write", writer_ty, span);
    try ir.setFunctionBody(writer, &.{
        ins(array, .{ .parameter = 0 }),
        ins(array, .{ .local_slot = id(0) }),
        ins(unit, .{ .array_clear = .{ .target = .{ .slot = id(1) } } }),
    }, id(2));
    const dispatch = try ir.addFunction("dispatch", dispatch_ty, span);
    try ir.setFunctionBody(dispatch, &.{
        ins(array, .{ .parameter = 0 }),
        ins(array, .{ .parameter = 1 }),
        ins(writer_ty, .{ .function_ref = writer }),
        ins(unit, .{ .call = .{ .callee = id(2), .args = &.{id(0)} } }),
    }, id(3));
    const entry = try ir.addFunction("entry", entry_ty, span);
    try ir.setFunctionBody(entry, &.{
        ins(dispatch_ty, .{ .parameter = 0 }),
        ins(array, .{ .array_literal = &.{} }),
        ins(array, .{ .array_literal = &.{} }),
        ins(dispatch_ty, .{ .function_ref = dispatch }),
        ins(unit, .{ .call = .{ .callee = id(3), .args = &.{ id(1), id(2) } } }),
        ins(unit, .{ .call = .{ .callee = id(0), .args = &.{ id(2), id(2) } } }),
    }, id(5));
    const carrier = try ir.internType(.{ .record = .{ .identity = 4000, .fields = &.{} } });
    try ir.setRecordFields(carrier, &.{.{ .name = "callback", .ty = dispatch_ty, .span = span }});
    const caller_ty = try ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
    const caller = try ir.addFunction("unknown_dispatch_caller", caller_ty, span);
    try ir.setFunctionBody(caller, &.{
        ins(dispatch_ty, .{ .function_ref = dispatch }),
        ins(carrier, .{ .record_init = &.{id(0)} }),
        ins(dispatch_ty, .{ .field_read = .{ .base = id(1), .index = 0 } }),
        ins(entry_ty, .{ .function_ref = entry }),
        ins(unit, .{ .call = .{ .callee = id(3), .args = &.{id(2)} } }),
    }, id(4));
    try ir.verify();
    var effects = try init(allocator, &ir);
    defer effects.deinit();
    const body = ir.getFunction(dispatch).?.body.?;
    try std.testing.expect(!effects.arrayReadLoanSafeFor(body, 3, id(1)));
    // Rejection comes from actual incoming aliases, not blanket TOP taint.
    const formal = effects.arrays.functions[@backingInt(dispatch)].parameters;
    try std.testing.expect(!effects.arrays.unknown[formal]);
    try std.testing.expect(!effects.arrays.unknown[formal + 1]);
    try std.testing.expectEqual(@as(usize, 2), effects.arrays.width);
}

test "readonly loans unknown calls cannot hide incoming array aliases under OOM" {
    try testUnknownArrayInputs(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testUnknownArrayInputs, .{});
}

test "readonly loans scalar type DAGs do not expand recursively or allocate origin columns" {
    var ir = Ir.init(std.testing.allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    var child = try ir.internType(.{ .integer = .{ .bits = 32, .signedness = .signed } });
    for (0..40) |depth| {
        const record = try ir.internType(.{ .record = .{ .identity = @intCast(1000 + depth), .fields = &.{} } });
        try ir.setRecordFields(record, &.{
            .{ .name = "left", .ty = child, .span = span },
            .{ .name = "right", .ty = child, .span = span },
        });
        child = record;
    }
    const signature = try ir.internType(.{ .function = .{ .params = &.{child}, .result = unit } });
    const function = try ir.addFunction("scalar_dag", signature, span);
    const empty = try ir.internConstant(.{ .ty = unit, .value = .void });
    try ir.setFunctionBody(function, &.{ ins(child, .{ .parameter = 0 }), ins(unit, .{ .constant = empty }) }, id(1));
    var effects = try init(std.testing.allocator, &ir);
    defer effects.deinit();
    try std.testing.expectEqual(@as(usize, 0), effects.arrays.width);
    try std.testing.expectEqual(@as(usize, 0), effects.arrays.origins.len);
    for (effects.arrays.types) |flags| try std.testing.expect(!flags.arrays);
}

test "readonly loans fresh outer origins shared aliases nested projections refs and every OOM" {
    try testReadOrigins(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadOrigins, .{});
}

test "readonly loans owning map private builders callback returns captures wrappers recursive SCC unknowns and every OOM" {
    inline for (std.meta.tags(ReadCallback)) |mode| {
        try testReadCallbacks(std.testing.allocator, mode);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadCallbacks, .{mode});
    }
}
