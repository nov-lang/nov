//! Conservative array-loan effects for a snapshot of the owning IR. Rebuild
//! after publishing bodies or changing types/hooks; incomplete callees are unsafe.
const std = @import("std");
const Ir = @import("Ir.zig");
const TestAllocations = @import("TestAllocations.zig");
const CallEffects = @This();

allocator: std.mem.Allocator,
ir: *const Ir,
types: []TypeEffects,
unsafe_functions: []bool,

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
            .array = ty == .array or (ty == .record and ty.record.instance_state != .complete),
            .equality = if (ir.getTypeEquality(type_id)) |entry| entry.comparator != null else false,
            .formatting = if (ir.getTypeFormatting(type_id)) |entry| entry.formatter != null else false,
        };
    }
    const unsafe_functions = try allocator.alloc(bool, ir.functions.items.len);
    errdefer allocator.free(unsafe_functions);
    @memset(unsafe_functions, false);
    var self: CallEffects = .{ .allocator = allocator, .ir = ir, .types = types, .unsafe_functions = unsafe_functions };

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
    return self;
}

pub fn deinit(self: *CallEffects) void {
    self.allocator.free(self.types);
    self.allocator.free(self.unsafe_functions);
    self.* = undefined;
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

fn instructionSafe(self: *const CallEffects, body: Ir.Body, index: usize) bool {
    const instruction = body.instructions[index];
    if (self.typeEffects(instruction.ty).array) return false;
    return switch (instruction.op) {
        .call => self.arrayLoanSafe(body, index),
        .reference_parameter => |parameter| !self.typeEffects(parameter.ty).array,
        .reference_argument => |argument| !self.typeEffects(argument.ty).array,
        .array_literal, .array_clone, .array_readonly, .array_slice, .array_contains, .array_set, .array_append, .array_clear, .string_to_bytes, .bytes_to_string => false,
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
    // Hooks are deliberately conservative even when the concrete hook is pure.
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

    // Each hook-capable operation is independently hazardous, not just equality.
    const hooked_body = ir.getFunction(unsafe_.items[unsafe_.items.len - 1]).?.body.?;
    for (1..4) |i| try std.testing.expect(!effects.instructionSafe(hooked_body, i));
}

test "sourcefree owning scalar types array aggregates operations and implicit hooks with OOM" {
    try testTypesAndHooks(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTypesAndHooks, .{});
}
