//! Whole-compilation, context-insensitive may-target analysis of function handles.
//! Construct only after all bodies have been published, and rebuild after any IR
//! mutation. The IR (including its instruction slices) must outlive this snapshot.
//! Empty sets mean no known incoming flow, NOT a proof that a call is safe;
//! unknown means arbitrary code/environment and includes every exact-signature
//! FunctionId. Queries treat both empty and unknown sets conservatively.
const std = @import("std");
const Ir = @import("Ir.zig");
const TestAllocations = @import("TestAllocations.zig");
const CallableFlow = @This();

allocator: std.mem.Allocator,
ir: *const Ir,
functions: []Function,
nodes: []Node,
targets: []bool,
callable_types: []bool,
hook_reachable: []bool,
open_environments: bool = false,
changed: bool = false,

const Function = struct {
    values: usize,
    parameters: usize,
    captures: usize,
    result: usize,
    parameter_count: usize,
};
const Node = struct {
    ty: Ir.TypeId,
    unknown: bool = false,
    escaped: bool = false,
};

pub fn init(allocator: std.mem.Allocator, ir: *const Ir) !CallableFlow {
    const functions = try allocator.alloc(Function, ir.functions.items.len);
    errdefer allocator.free(functions);
    var count: usize = 0;
    for (ir.functions.items, functions) |function, *flow| {
        const signature = ir.getType(function.ty);
        const params = if (signature != null and signature.? == .function) signature.?.function.params.len else 0;
        const values = if (function.body) |body| body.instructions.len else 0;
        flow.* = .{ .values = count, .parameters = count + values, .captures = count + values + params, .result = count + values + params + function.captures.len, .parameter_count = params };
        count = flow.result + 1;
    }
    const nodes = try allocator.alloc(Node, count);
    errdefer allocator.free(nodes);
    const targets = try allocator.alloc(bool, try std.math.mul(usize, count, functions.len));
    errdefer allocator.free(targets);
    @memset(targets, false);
    for (ir.functions.items, functions) |function, flow| {
        if (function.body) |body| {
            for (body.instructions, 0..) |instruction, i| nodes[flow.values + i] = .{ .ty = switch (instruction.op) {
                .reference_parameter => |parameter| parameter.ty,
                else => instruction.ty,
            } };
        }
        const signature = ir.getType(function.ty);
        if (signature != null and signature.? == .function) {
            for (signature.?.function.params, 0..) |ty, i| nodes[flow.parameters + i] = .{ .ty = ty };
        }
        for (function.captures, 0..) |capture, i| nodes[flow.captures + i] = .{ .ty = capture.ty };
        nodes[flow.result] = .{ .ty = if (signature != null and signature.? == .function) signature.?.function.result else function.ty };
    }
    const callable_types = try allocator.alloc(bool, ir.types.items.len);
    errdefer allocator.free(callable_types);
    for (ir.types.items, callable_types) |ty, *has| has.* = ty == .function or (ty == .record and ty.record.instance_state != .complete);
    var changed = true;
    while (changed) {
        changed = false;
        for (ir.types.items, callable_types) |ty, *has| {
            if (has.*) continue;
            const found = switch (ty) {
                .array => |a| callable_types[@backingInt(a.child)],
                .array_view => |child| callable_types[@backingInt(child)],
                .reference => |r| callable_types[@backingInt(r.child)],
                .record => |r| blk: {
                    for (r.fields) |field| if (callable_types[@backingInt(field.ty)]) break :blk true;
                    break :blk false;
                },
                else => false,
            };
            if (found) {
                has.* = true;
                changed = true;
            }
        }
    }
    const hook_reachable = try allocator.alloc(bool, ir.types.items.len);
    errdefer allocator.free(hook_reachable);
    var self: CallableFlow = .{ .allocator = allocator, .ir = ir, .functions = functions, .nodes = nodes, .targets = targets, .callable_types = callable_types, .hook_reachable = hook_reachable };
    for (ir.functions.items, functions) |function, flow| {
        if (function.body == null or function.extern_name != null or function.export_name != null) {
            const signature = ir.getType(function.ty);
            if (signature != null and signature.? == .function) {
                self.open_environments = self.open_environments or self.containsCallable(signature.?.function.result);
                for (signature.?.function.params) |param| self.open_environments = self.open_environments or self.containsCallable(param);
            }
        }
        if (function.body == null or function.extern_name != null) self.makeUnknown(flow.result);
        // Nov-public functions still have a closed set of IR callers. Only ABI
        // exports can receive arguments without a corresponding IR callsite.
        if (function.export_name != null) {
            for (0..flow.parameter_count) |i| self.makeUnknown(flow.parameters + i);
        }
        for (function.captures, 0..) |capture, i| {
            if (capture.mutable and self.isFunction(capture.ty)) self.makeUnknown(flow.captures + i);
        }
    }
    self.changed = true;
    while (self.changed) {
        self.changed = false;
        for (ir.functions.items, functions, 0..) |function, flow, f| {
            if (function.body) |body| self.visitBody(f, flow, body);
        }
        // In a closed program every environment comes from closure_init, even
        // when a borrowed callable cell loses target precision. Only an open
        // callable interface can introduce unmodeled environments. Foreign code
        // can also invoke escaped callbacks with arbitrary arguments
        // and invoke function handles returned by those callbacks.
        for (nodes, 0..) |node, n| {
            if (!node.unknown and !node.escaped) continue;
            for (self.targetSlice(n), 0..) |present, f| {
                if (!present) continue;
                const flow = functions[f];
                if (node.unknown and self.open_environments) {
                    for (ir.functions.items[f].captures, 0..) |_, c| self.makeUnknown(flow.captures + c);
                }
                if (node.escaped) {
                    for (0..flow.parameter_count) |p| self.makeUnknown(flow.parameters + p);
                    self.escape(flow.result);
                }
            }
        }
    }
    return self;
}

pub fn deinit(self: *CallableFlow) void {
    self.allocator.free(self.callable_types);
    self.allocator.free(self.hook_reachable);
    self.allocator.free(self.targets);
    self.allocator.free(self.nodes);
    self.allocator.free(self.functions);
    self.* = undefined;
}

fn isFunction(self: *const CallableFlow, ty: Ir.TypeId) bool {
    const value = self.ir.getType(ty) orelse return false;
    return value == .function;
}

fn targetSlice(self: *const CallableFlow, node: usize) []bool {
    const width = self.functions.len;
    return self.targets[node * width ..][0..width];
}

fn containsCallable(self: *const CallableFlow, ty: Ir.TypeId) bool {
    const i = @backingInt(ty);
    return i >= self.callable_types.len or self.callable_types[i];
}

fn makeUnknown(self: *CallableFlow, node: usize) void {
    if (!self.containsCallable(self.nodes[node].ty)) return;
    if (!self.nodes[node].unknown) {
        self.nodes[node].unknown = true;
        self.changed = true;
    }
    for (self.ir.functions.items, self.targetSlice(node)) |function, *present| {
        if ((!self.isFunction(self.nodes[node].ty) or function.ty == self.nodes[node].ty) and !present.*) {
            present.* = true;
            self.changed = true;
        }
    }
}

fn escape(self: *CallableFlow, node: usize) void {
    if (self.containsCallable(self.nodes[node].ty) and !self.nodes[node].escaped) {
        self.nodes[node].escaped = true;
        self.changed = true;
    }
}

fn seed(self: *CallableFlow, node: usize, function: Ir.FunctionId) void {
    const f = @backingInt(function);
    if (f >= self.functions.len or self.ir.functions.items[f].ty != self.nodes[node].ty) {
        self.makeUnknown(node);
    } else if (!self.targetSlice(node)[f]) {
        self.targetSlice(node)[f] = true;
        self.changed = true;
    }
}

fn merge(self: *CallableFlow, dst: usize, src: usize) void {
    if (!self.containsCallable(self.nodes[dst].ty)) return;
    if (self.nodes[src].unknown) self.makeUnknown(dst);
    if (self.isFunction(self.nodes[dst].ty) and self.isFunction(self.nodes[src].ty) and self.nodes[dst].ty != self.nodes[src].ty) {
        self.makeUnknown(dst);
        return;
    }
    for (self.targetSlice(dst), self.targetSlice(src), self.ir.functions.items) |*to, from, function| {
        if (from and (!self.isFunction(self.nodes[dst].ty) or function.ty == self.nodes[dst].ty) and !to.*) {
            to.* = true;
            self.changed = true;
        }
    }
}

fn valueNode(flow: Function, body: Ir.Body, value: Ir.ValueId) ?usize {
    const i = @backingInt(value);
    return if (i < body.instructions.len) flow.values + i else null;
}

fn forward(self: *CallableFlow, dst: usize, flow: Function, body: Ir.Body, value: Ir.ValueId) void {
    if (valueNode(flow, body, value)) |src| {
        self.merge(dst, src);
        // Flatten aggregate contents conservatively. Reverse edges cover writes
        // through shared array aliases, projections and callee parameters.
        if (!self.isFunction(self.nodes[dst].ty) or !self.isFunction(self.nodes[src].ty)) self.merge(src, dst);
    } else self.makeUnknown(dst);
}

fn forwardHooks(self: *CallableFlow, flow: Function, body: Ir.Body, value: Ir.ValueId, formatting: bool) void {
    const v = @backingInt(value);
    if (v >= body.instructions.len) return;
    @memset(self.hook_reachable, false);
    self.hook_reachable[@backingInt(body.instructions[v].ty)] = true;
    var changed = true;
    while (changed) {
        changed = false;
        for (self.ir.types.items, self.hook_reachable, 0..) |ty, reachable, i| {
            if (!reachable) continue;
            const type_id: Ir.TypeId = @fromBackingInt(@intCast(i));
            const hook: ?Ir.FunctionId = if (formatting)
                (if (self.ir.getTypeFormatting(type_id)) |entry| entry.formatter else null)
            else
                (if (self.ir.getTypeEquality(type_id)) |entry| entry.comparator else null);
            if (hook) |function| {
                const h = @backingInt(function);
                if (h < self.functions.len) {
                    const target = self.functions[h];
                    for (0..target.parameter_count) |p| self.forward(target.parameters + p, flow, body, value);
                }
                continue;
            }
            switch (ty) {
                .array => |a| {
                    const child = @backingInt(a.child);
                    if (!self.hook_reachable[child]) {
                        self.hook_reachable[child] = true;
                        changed = true;
                    }
                },
                .array_view => |element| {
                    const child = @backingInt(element);
                    if (!self.hook_reachable[child]) {
                        self.hook_reachable[child] = true;
                        changed = true;
                    }
                },
                .record => |r| for (r.fields) |field| {
                    const child = @backingInt(field.ty);
                    if (!self.hook_reachable[child]) {
                        self.hook_reachable[child] = true;
                        changed = true;
                    }
                },
                else => {},
            }
        }
    }
}

fn visitBody(self: *CallableFlow, f: usize, flow: Function, body: Ir.Body) void {
    for (body.instructions, 0..) |instruction, i| {
        const dst = flow.values + i;
        switch (instruction.op) {
            .function_ref => |function| self.seed(dst, function),
            .closure_init => |closure| {
                self.seed(dst, closure.function);
                const c = @backingInt(closure.function);
                if (c < self.functions.len) {
                    const target = self.functions[c];
                    for (self.ir.functions.items[c].captures, 0..) |capture, j| {
                        if (j >= closure.captures.len or (capture.mutable and self.isFunction(capture.ty))) {
                            self.makeUnknown(target.captures + j);
                        } else self.forward(target.captures + j, flow, body, closure.captures[j]);
                    }
                }
            },
            .closure_specialize => |closure| {
                self.seed(dst, closure.function);
                const c = @backingInt(closure.function);
                if (c < self.functions.len) {
                    const environment = valueNode(flow, body, closure.environment);
                    for (self.ir.functions.items[c].captures, 0..) |_, j| {
                        const capture = self.functions[c].captures + j;
                        if (environment) |env| {
                            if (self.nodes[env].unknown) self.makeUnknown(capture);
                            for (self.targetSlice(env), 0..) |present, source| {
                                if (!present) continue;
                                if (j < self.ir.functions.items[source].captures.len) {
                                    self.merge(capture, self.functions[source].captures + j);
                                } else self.makeUnknown(capture);
                            }
                        } else self.makeUnknown(capture);
                    }
                }
            },
            .binary => |binary| {
                if (!binary.enum_tag and (binary.op == .eq or binary.op == .ne)) {
                    self.forwardHooks(flow, body, binary.lhs, false);
                    self.forwardHooks(flow, body, binary.rhs, false);
                }
            },
            .array_contains => |contains| {
                self.forwardHooks(flow, body, contains.value, false);
                self.forwardHooks(flow, body, contains.array, false);
            },
            .to_string => |value| self.forwardHooks(flow, body, value, true),
            .print => |print| for (print.args) |arg| self.forwardHooks(flow, body, arg, true),
            .extremum => |extremum| {
                for (extremum.args) |arg| self.forward(dst, flow, body, arg);
                if (extremum.comparator) |hook| {
                    const h = @backingInt(hook);
                    if (h < self.functions.len) {
                        const target = self.functions[h];
                        // Structural extrema invoke their hook without an IR
                        // call instruction. Flatten the candidate element values
                        // into both comparator arguments, including callbacks.
                        for (0..target.parameter_count) |p| for (extremum.args) |arg| {
                            self.forward(target.parameters + p, flow, body, arg);
                        };
                    }
                }
            },
            .parameter => |p| {
                if (p < flow.parameter_count) self.merge(dst, flow.parameters + p) else self.makeUnknown(dst);
            },
            .reference_parameter => |p| {
                if (p.index < flow.parameter_count) self.merge(dst, flow.parameters + p.index) else self.makeUnknown(dst);
            },
            .borrow_read => |borrow| {
                const b = @backingInt(borrow);
                // Immutable formal receivers carry the same flattened contents as
                // their conceptual implicit actual. Other reference targets can
                // be rebound or mutated and still require unknown-target safety.
                if (b < body.instructions.len and body.instructions[b].op == .reference_parameter and
                    !self.ir.getType(body.instructions[b].op.reference_parameter.ty).?.reference.mutable)
                {
                    self.forward(dst, flow, body, borrow);
                } else self.makeUnknown(dst);
            },
            .capture_value => |c| {
                if (c < self.ir.functions.items[f].captures.len) self.merge(dst, flow.captures + c) else self.makeUnknown(dst);
            },
            .capture_cell => |c| {
                if (self.isFunction(instruction.ty) or c >= self.ir.functions.items[f].captures.len) {
                    self.makeUnknown(dst);
                } else {
                    self.merge(dst, flow.captures + c);
                    self.merge(flow.captures + c, dst);
                }
            },
            .value_clone, .array_clone, .array_readonly, .local_slot, .local_load => |source| self.forward(dst, flow, body, source),
            .record_init, .array_literal => |values| for (values) |value| self.forward(dst, flow, body, value),
            .union_init => |u| if (u.payload) |value| {
                self.forward(dst, flow, body, value);
            },
            .field_read, .union_payload => |read| self.forward(dst, flow, body, read.base),
            .array_index => |read| self.forward(dst, flow, body, read.array),
            .array_slice => |slice| self.forward(dst, flow, body, slice.base),
            .array_view_slice => |slice| self.forward(dst, flow, body, slice.base),
            .array_append => |append| {
                self.forward(dst, flow, body, append.lhs);
                self.forward(dst, flow, body, append.rhs);
            },
            .array_extend => |extend| if (valueNode(flow, body, extend.array)) |array| {
                self.forward(array, flow, body, extend.rhs);
            },
            .array_set => |set| {
                self.forward(dst, flow, body, set.array);
                if (valueNode(flow, body, set.array)) |array| self.forward(array, flow, body, set.value);
            },
            .field_store => |store| if (valueNode(flow, body, store.slot)) |slot| {
                self.forward(slot, flow, body, store.value);
            },
            .local_store => |store| {
                if (valueNode(flow, body, store.slot)) |slot| {
                    const op = body.instructions[@backingInt(store.slot)].op;
                    if (op == .local_slot or (op == .capture_cell and !self.isFunction(self.nodes[slot].ty))) self.forward(slot, flow, body, store.value) else self.aliasStore(flow, body);
                } else self.aliasStore(flow, body);
            },
            .borrow_reserve => |slot| {
                if (valueNode(flow, body, slot)) |node| self.makeUnknown(node);
            },
            .borrow_store => self.aliasStore(flow, body),
            .branch => |branch| {
                self.yieldValue(dst, flow, body, branch.then_value);
                if (branch.else_value) |value| self.yieldValue(dst, flow, body, value);
            },
            .loop => |loop| {
                if (loop.else_value) |value| self.yieldValue(dst, flow, body, value);
                // enclosingLoop uses lexical regions, not recursive CFG traversal.
                for (body.instructions, 0..) |candidate, j| {
                    if (candidate.op != .loop_break) continue;
                    if (Ir.enclosingLoop(body, j)) |loop_owner| {
                        if (loop_owner == i) {
                            if (candidate.op.loop_break) |value| self.forward(dst, flow, body, value);
                        }
                    }
                }
            },
            .return_value => |value| {
                if (value) |source| self.forward(flow.result, flow, body, source);
            },
            .call => |call| self.visitCall(flow, body, dst, call.callee, call.args),
            // Aggregate projections, global storage, reference reads and any
            // future handle-producing operation deliberately lose precision.
            else => self.makeUnknown(dst),
        }
        if (instruction.boxed and self.isFunction(instruction.ty)) self.makeUnknown(dst);
    }
    self.yieldValue(flow.result, flow, body, body.result);
}

fn yieldValue(self: *CallableFlow, dst: usize, flow: Function, body: Ir.Body, value: Ir.ValueId) void {
    const i = @backingInt(value);
    if (i < body.instructions.len and Ir.terminates(body, value)) return;
    self.forward(dst, flow, body, value);
}

fn aliasStore(self: *CallableFlow, flow: Function, body: Ir.Body) void {
    // No alias graph is assumed here. In particular an unresolved borrow store
    // must not leave an initial local-slot handle looking immutable.
    for (body.instructions, 0..) |instruction, i| {
        if (instruction.op == .local_slot or instruction.op == .capture_cell or instruction.op == .global_slot)
            self.makeUnknown(flow.values + i);
    }
}

fn visitCall(self: *CallableFlow, flow: Function, body: Ir.Body, dst: usize, callee: Ir.ValueId, args: []const Ir.ValueId) void {
    const source = valueNode(flow, body, callee) orelse {
        self.makeUnknown(dst);
        for (args) |arg| if (valueNode(flow, body, arg)) |node| self.escape(node);
        return;
    };
    if (!self.isFunction(self.nodes[source].ty)) {
        self.makeUnknown(dst);
        return;
    }
    if (self.nodes[source].unknown) {
        self.makeUnknown(dst);
        // Unknown foreign handles need not have any matching IR definition.
        // They can still invoke callback arguments with external inputs.
        for (args) |arg| if (valueNode(flow, body, arg)) |node| self.escape(node);
    }
    for (self.targetSlice(source), 0..) |present, f| {
        if (!present) continue;
        const target = self.functions[f];
        const function = self.ir.functions.items[f];
        for (0..target.parameter_count) |p| {
            if (p < args.len) self.forward(target.parameters + p, flow, body, args[p]) else self.makeUnknown(target.parameters + p);
        }
        self.merge(dst, target.result);
        if (function.body == null or function.extern_name != null or self.nodes[source].unknown) {
            self.makeUnknown(dst);
            for (args) |arg| if (valueNode(flow, body, arg)) |node| self.escape(node);
        }
    }
}

fn owner(self: *const CallableFlow, body: Ir.Body) ?Function {
    for (self.ir.functions.items, self.functions) |function, flow| {
        if (function.body) |stored| {
            if (stored.instructions.ptr == body.instructions.ptr and stored.instructions.len == body.instructions.len) return flow;
        }
    }
    return null;
}

/// No allocations. An unpublished/temporary body, empty flow, unknown target,
/// invalid callee or missing unsafe-function entry is unsafe. CallEffects may
/// independently try its local static resolver for temporary bodies.
pub fn mayCallUnsafe(self: *const CallableFlow, body: Ir.Body, callee: Ir.ValueId, unsafe_functions: []const bool) bool {
    const flow = self.owner(body) orelse return true;
    const node = valueNode(flow, body, callee) orelse return true;
    if (self.nodes[node].unknown) return true;
    var any = false;
    for (self.targetSlice(node), 0..) |present, f| {
        if (!present) continue;
        any = true;
        if (f >= unsafe_functions.len or unsafe_functions[f]) return true;
    }
    return !any;
}

/// Whether a stored value has at least one concrete candidate (unknown values
/// may also have candidates). This is not by itself a safety proof.
pub fn hasTargets(self: *const CallableFlow, body: Ir.Body, value: Ir.ValueId) bool {
    const flow = self.owner(body) orelse return false;
    const node = valueNode(flow, body, value) orelse return false;
    for (self.targetSlice(node)) |present| if (present) return true;
    return false;
}

/// Concrete may-target set for a published handle. Null means unknown, empty,
/// invalid, or temporary; callers must not treat it as an empty effect set.
pub fn possibleCallees(self: *const CallableFlow, body: Ir.Body, value: Ir.ValueId) ?[]const bool {
    const flow = self.owner(body) orelse return null;
    const node = valueNode(flow, body, value) orelse return null;
    if (self.nodes[node].unknown) return null;
    const targets = self.targetSlice(node);
    for (targets) |present| if (present) return targets;
    return null;
}

/// Incoming argument edges, including exact-signature candidates of unknown
/// handles. Unlike possibleCallees this is NOT a safety proof: unknown calls
/// remain unsafe, but do not supply arbitrary inputs to unrelated signatures.
/// An empty set is bottom (no incoming edge), not an external call.
pub fn incomingCallees(self: *const CallableFlow, body: Ir.Body, value: Ir.ValueId) ?[]const bool {
    const flow = self.owner(body) orelse return null;
    const node = valueNode(flow, body, value) orelse return null;
    if (!self.isFunction(self.nodes[node].ty)) return null;
    return self.targetSlice(node);
}

/// Foreign callbacks may receive arguments without an IR callsite; unknown
/// closures may additionally carry environments not built by closure_init.
/// Unlike parameterUnknown, this query applies to non-callable inputs too.
pub fn externalInputs(self: *const CallableFlow, function: Ir.FunctionId) struct { parameters: bool, captures: bool } {
    const f = @backingInt(function);
    if (f >= self.functions.len) return .{ .parameters = true, .captures = true };
    var parameters = self.ir.functions.items[f].export_name != null;
    var captures = false;
    for (self.nodes, 0..) |node, n| {
        if (self.targetSlice(n)[f]) {
            parameters = parameters or node.escaped;
            captures = captures or (node.unknown and self.open_environments);
        }
    }
    return .{ .parameters = parameters, .captures = captures };
}

pub fn parameterUnknown(self: *const CallableFlow, function: Ir.FunctionId, parameter: usize) bool {
    const f = @backingInt(function);
    if (f >= self.functions.len or parameter >= self.functions[f].parameter_count) return true;
    return self.nodes[self.functions[f].parameters + parameter].unknown;
}

const span: Ir.Span = .{ .start = 0, .end = 0 };
fn id(n: u32) Ir.ValueId {
    return @fromBackingInt(n);
}
fn ins(ty: Ir.TypeId, op: Ir.Operation) Ir.Instruction {
    return .{ .ty = ty, .span = span, .op = op };
}

const Fixture = struct {
    ir: Ir,
    integer: Ir.TypeId,
    unit: Ir.TypeId,
    callback: Ir.TypeId,
    apply: Ir.TypeId,
    factory: Ir.TypeId,
    zero: Ir.ConstId,

    fn init(allocator: std.mem.Allocator) !Fixture {
        var ir = Ir.init(allocator);
        errdefer ir.deinit();
        const integer = try ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
        const unit = try ir.internType(.void);
        const callback = try ir.internType(.{ .function = .{ .params = &.{}, .result = integer } });
        const apply = try ir.internType(.{ .function = .{ .params = &.{callback}, .result = integer } });
        const factory = try ir.internType(.{ .function = .{ .params = &.{callback}, .result = callback } });
        const zero = try ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
        return .{ .ir = ir, .integer = integer, .unit = unit, .callback = callback, .apply = apply, .factory = factory, .zero = zero };
    }

    fn add(self: *Fixture, name: []const u8, ty: Ir.TypeId, code: []const Ir.Instruction, result: u32) !Ir.FunctionId {
        const function = try self.ir.addFunction(name, ty, span);
        try self.ir.setFunctionBody(function, code, id(result));
        return function;
    }

    fn body(self: *const Fixture, function: Ir.FunctionId) Ir.Body {
        return self.ir.functions.items[@backingInt(function)].body.?;
    }

    fn closure(self: *Fixture, name: []const u8, capture_ty: Ir.TypeId, mutable: bool) !Ir.FunctionId {
        const function = try self.ir.addFunction(name, self.callback, span);
        self.ir.functions.items[@backingInt(function)].is_closure = true;
        self.ir.functions.items[@backingInt(function)].captures = try self.ir.allocator.dupe(Ir.Capture, &.{.{ .ty = capture_ty, .mutable = mutable }});
        return function;
    }
};

fn testForwarding(allocator: std.mem.Allocator) !void {
    var t = try Fixture.init(allocator);
    defer t.ir.deinit();
    const good = try t.add("good", t.callback, &.{ins(t.integer, .{ .constant = t.zero })}, 0);
    const array = try t.ir.internType(.{ .array = .{ .child = t.integer, .mutable = true } });
    const readonly = try t.ir.internType(.{ .array = .{ .child = t.integer } });
    const bad = try t.add("mutates_array", t.callback, &.{
        ins(t.integer, .{ .constant = t.zero }),
        ins(array, .{ .array_literal = &.{id(0)} }),
        ins(array, .{ .array_set = .{ .array = id(1), .index = id(0), .value = id(0) } }),
    }, 0);
    const apply = try t.add("apply", t.apply, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, 1);
    const wrapper = try t.add("wrapper", t.apply, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.apply, .{ .function_ref = apply }),
        ins(t.integer, .{ .call = .{ .callee = id(1), .args = &.{id(0)} } }),
    }, 2);
    const separate = try t.add("separate", t.apply, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, 1);
    const unused = try t.add("unused", t.apply, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, 1);
    const map_ty = try t.ir.internType(.{ .function = .{ .params = &.{ readonly, t.callback }, .result = t.integer } });
    const map = try t.add("map_like", map_ty, &.{
        ins(readonly, .{ .parameter = 0 }),
        ins(t.callback, .{ .parameter = 1 }),
        ins(t.apply, .{ .function_ref = wrapper }),
        ins(t.integer, .{ .call = .{ .callee = id(2), .args = &.{id(1)} } }),
    }, 3);
    const closure = try t.closure("scalar_environment", t.integer, false);
    try t.ir.setFunctionBody(closure, &.{ins(t.integer, .{ .capture_value = 0 })}, id(0));
    const captured = try t.closure("captured_callback", t.callback, false);
    try t.ir.setFunctionBody(captured, &.{
        ins(t.callback, .{ .capture_value = 0 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, id(1));
    const specialized = try t.closure("specialized", t.callback, false);
    t.ir.functions.items[@backingInt(specialized)].environment_layout = captured;
    try t.ir.setFunctionBody(specialized, &.{
        ins(t.callback, .{ .capture_value = 0 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, id(1));
    const rec_a = try t.ir.addFunction("recursive_a", t.factory, span);
    const rec_b = try t.ir.addFunction("recursive_b", t.factory, span);
    try t.ir.setFunctionBody(rec_a, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.factory, .{ .function_ref = rec_b }),
        ins(t.callback, .{ .call = .{ .callee = id(1), .args = &.{id(0)} } }),
    }, id(2));
    try t.ir.setFunctionBody(rec_b, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.factory, .{ .function_ref = rec_a }),
        ins(t.callback, .{ .call = .{ .callee = id(1), .args = &.{id(0)} } }),
    }, id(0));
    const returned = try t.add("explicit_return", t.factory, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.unit, .{ .return_value = id(0) }),
    }, 1);
    const main = try t.add("main", t.callback, &.{
        ins(t.callback, .{ .function_ref = good }), // 0
        ins(t.callback, .{ .function_ref = bad }), // 1
        ins(t.integer, .{ .constant = t.zero }), // 2
        ins(t.callback, .{ .closure_init = .{ .function = closure, .captures = &.{id(2)} } }), // 3
        ins(t.callback, .{ .closure_init = .{ .function = captured, .captures = &.{id(0)} } }), // 4
        ins(t.callback, .{ .closure_specialize = .{ .function = specialized, .environment = id(4) } }), // 5
        ins(array, .{ .array_literal = &.{} }), // 6
        ins(readonly, .{ .array_readonly = id(6) }), // 7
        ins(map_ty, .{ .function_ref = map }), // 8
        ins(t.integer, .{ .call = .{ .callee = id(8), .args = &.{ id(7), id(3) } } }), // 9
        ins(t.apply, .{ .function_ref = wrapper }), // 10
        ins(t.integer, .{ .call = .{ .callee = id(10), .args = &.{id(0)} } }), // 11
        ins(t.apply, .{ .function_ref = separate }), // 12
        ins(t.integer, .{ .call = .{ .callee = id(12), .args = &.{id(1)} } }), // 13
        ins(t.factory, .{ .function_ref = rec_a }), // 14
        ins(t.callback, .{ .call = .{ .callee = id(14), .args = &.{id(0)} } }), // 15
        ins(t.factory, .{ .function_ref = returned }), // 16
        ins(t.callback, .{ .call = .{ .callee = id(16), .args = &.{id(15)} } }), // 17
        ins(t.callback, .{ .value_clone = id(17) }), // 18
        ins(t.integer, .{ .call = .{ .callee = id(18), .args = &.{} } }), // 19
        ins(t.integer, .{ .call = .{ .callee = id(5), .args = &.{} } }), // 20
    }, 20);
    try t.ir.verify();
    var flow = try init(allocator, &t.ir);
    defer flow.deinit();
    const unsafe_ = try allocator.alloc(bool, t.ir.functions.items.len);
    defer allocator.free(unsafe_);
    @memset(unsafe_, false);
    unsafe_[@backingInt(bad)] = true;
    for ([_]Ir.FunctionId{ apply, wrapper, captured, specialized }) |function| {
        try std.testing.expect(!flow.mayCallUnsafe(t.body(function), id(0), unsafe_));
    }
    try std.testing.expect(!flow.mayCallUnsafe(t.body(map), id(1), unsafe_));
    try std.testing.expect(!flow.mayCallUnsafe(t.body(main), id(18), unsafe_));
    try std.testing.expect(flow.mayCallUnsafe(t.body(separate), id(0), unsafe_));
    try std.testing.expect(!flow.parameterUnknown(apply, 0));
    try std.testing.expect(!flow.parameterUnknown(rec_b, 0));
    // Uncalled parameters remain bottom, but cannot justify safe calls.
    try std.testing.expect(!flow.hasTargets(t.body(unused), id(0)));
    try std.testing.expect(!flow.parameterUnknown(unused, 0));
    try std.testing.expect(flow.mayCallUnsafe(t.body(unused), id(0), unsafe_));
    try std.testing.expect(flow.mayCallUnsafe(t.body(main), id(999), unsafe_));
    try std.testing.expect(flow.mayCallUnsafe(t.body(main), id(0), &.{}));
    const temporary = [_]Ir.Instruction{ins(t.callback, .{ .function_ref = good })};
    try std.testing.expect(flow.mayCallUnsafe(.{ .instructions = &temporary, .result = id(0) }, id(0), unsafe_));
    // Union across all actual callers, not just the first callback seen.
    try std.testing.expect(flow.targetSlice(flow.functions[@backingInt(apply)].parameters)[@backingInt(good)]);
    try std.testing.expect(flow.targetSlice(flow.functions[@backingInt(apply)].parameters)[@backingInt(closure)]);
    try std.testing.expect(!flow.targetSlice(flow.functions[@backingInt(apply)].parameters)[@backingInt(bad)]);
}

fn testSlotsAndUnknowns(allocator: std.mem.Allocator) !void {
    var t = try Fixture.init(allocator);
    defer t.ir.deinit();
    const good = try t.add("good", t.callback, &.{ins(t.integer, .{ .constant = t.zero })}, 0);
    const bad = try t.add("bad", t.callback, &.{ins(t.integer, .{ .constant = t.zero })}, 0);
    const other = try t.add("different_signature", t.apply, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.integer, .{ .constant = t.zero }),
    }, 1);
    const pair_ty = try t.ir.internType(.{ .function = .{ .params = &.{ t.callback, t.callback }, .result = t.integer } });
    const pair = try t.add("pair", pair_ty, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.callback, .{ .parameter = 1 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
        ins(t.integer, .{ .call = .{ .callee = id(1), .args = &.{} } }),
    }, 3);
    const caller = try t.add("caller", t.callback, &.{
        ins(t.callback, .{ .function_ref = good }),
        ins(t.callback, .{ .function_ref = bad }),
        ins(pair_ty, .{ .function_ref = pair }),
        ins(t.integer, .{ .call = .{ .callee = id(2), .args = &.{ id(0), id(1) } } }),
    }, 3);
    _ = caller;
    const merged = try t.add("merged", t.apply, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, 1);
    _ = try t.add("both_callsites", t.callback, &.{
        ins(t.callback, .{ .function_ref = good }),
        ins(t.callback, .{ .function_ref = bad }),
        ins(t.apply, .{ .function_ref = merged }),
        ins(t.integer, .{ .call = .{ .callee = id(2), .args = &.{id(0)} } }),
        ins(t.integer, .{ .call = .{ .callee = id(2), .args = &.{id(1)} } }),
    }, 4);
    const slot = try t.add("mutable_slot", t.callback, &.{
        ins(t.callback, .{ .function_ref = good }), // 0
        ins(t.callback, .{ .local_slot = id(0) }), // 1
        ins(t.callback, .{ .local_load = id(1) }), // 2
        ins(t.callback, .{ .function_ref = bad }), // 3
        ins(t.unit, .{ .local_store = .{ .slot = id(1), .value = id(3) } }), // 4
        ins(t.callback, .{ .local_load = id(1) }), // 5
        ins(t.integer, .{ .call = .{ .callee = id(5), .args = &.{} } }),
    }, 6);
    const precise = try t.add("precise_slot", t.callback, &.{
        ins(t.callback, .{ .function_ref = good }),
        ins(t.callback, .{ .local_slot = id(0) }),
        ins(t.unit, .{ .local_store = .{ .slot = id(1), .value = id(0) } }),
        ins(t.callback, .{ .local_load = id(1) }),
        ins(t.integer, .{ .call = .{ .callee = id(3), .args = &.{} } }),
    }, 4);
    const boxed = try t.add("boxed", t.callback, &.{
        ins(t.callback, .{ .function_ref = good }),
        .{ .ty = t.callback, .span = span, .op = .{ .local_slot = id(0) }, .boxed = true },
        ins(t.callback, .{ .local_load = id(1) }),
        ins(t.integer, .{ .call = .{ .callee = id(2), .args = &.{} } }),
    }, 3);
    const borrowed = try t.add("borrowed", t.callback, &.{
        ins(t.callback, .{ .function_ref = good }),
        ins(t.callback, .{ .local_slot = id(0) }),
        ins(t.unit, .{ .borrow_reserve = id(1) }),
        ins(t.unit, .{ .borrow_start = .{ .reservation = id(2), .index = null } }),
        ins(t.unit, .{ .borrow_store = .{ .borrow = id(3), .value = id(0), .path = &.{} } }),
        ins(t.callback, .{ .local_load = id(1) }),
        ins(t.integer, .{ .call = .{ .callee = id(5), .args = &.{} } }),
    }, 6);
    const mutable = try t.closure("mutable_capture", t.callback, true);
    try t.ir.setFunctionBody(mutable, &.{
        .{ .ty = t.callback, .span = span, .op = .{ .capture_cell = 0 }, .boxed = true },
        ins(t.callback, .{ .local_load = id(0) }),
        ins(t.integer, .{ .call = .{ .callee = id(1), .args = &.{} } }),
    }, id(2));
    const array = try t.ir.internType(.{ .array = .{ .child = t.callback } });
    const projection = try t.add("projection", t.callback, &.{
        ins(t.callback, .{ .function_ref = good }),
        ins(array, .{ .array_literal = &.{id(0)} }),
        ins(t.integer, .{ .constant = t.zero }),
        ins(t.callback, .{ .array_index = .{ .array = id(1), .index = id(2) } }),
        ins(t.integer, .{ .call = .{ .callee = id(3), .args = &.{} } }),
    }, 4);
    const boolean = try t.ir.internType(.boolean);
    const yes = try t.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
    const first = try t.add("first_factory", t.factory, &.{ins(t.callback, .{ .parameter = 0 })}, 0);
    const second = try t.add("second_factory", t.factory, &.{ins(t.callback, .{ .parameter = 0 })}, 0);
    const indirect = try t.add("indirect", t.callback, &.{
        ins(t.factory, .{ .function_ref = first }), // 0
        ins(t.factory, .{ .function_ref = second }), // 1
        ins(boolean, .{ .constant = yes }), // 2
        ins(t.factory, .{ .branch = .{ .condition = id(2), .then_start = 3, .else_start = 3, .then_value = id(0), .else_value = id(1) } }), // 3
        ins(t.callback, .{ .function_ref = good }), // 4
        ins(t.callback, .{ .call = .{ .callee = id(3), .args = &.{id(4)} } }), // 5
        ins(t.integer, .{ .call = .{ .callee = id(5), .args = &.{} } }),
    }, 6);
    const loop = try t.add("loop_handle", t.callback, &.{
        ins(t.callback, .{ .function_ref = good }), // 0
        ins(boolean, .{ .constant = yes }), // 1
        ins(t.unit, .{ .loop_break = id(0) }), // 2
        ins(t.callback, .{ .loop = .{ .unconditional = true, .condition_start = 1, .body_start = 2, .condition = id(1), .body = id(2) } }), // 3
        ins(t.integer, .{ .call = .{ .callee = id(3), .args = &.{} } }),
    }, 4);
    try t.ir.verify();
    var flow = try init(allocator, &t.ir);
    defer flow.deinit();
    const unsafe_ = try allocator.alloc(bool, t.ir.functions.items.len);
    defer allocator.free(unsafe_);
    @memset(unsafe_, false);
    unsafe_[@backingInt(bad)] = true;
    try std.testing.expect(!flow.mayCallUnsafe(t.body(pair), id(0), unsafe_));
    try std.testing.expect(flow.mayCallUnsafe(t.body(pair), id(1), unsafe_));
    try std.testing.expect(flow.mayCallUnsafe(t.body(merged), id(0), unsafe_));
    try std.testing.expect(flow.mayCallUnsafe(t.body(slot), id(2), unsafe_));
    try std.testing.expect(flow.mayCallUnsafe(t.body(slot), id(5), unsafe_));
    try std.testing.expect(!flow.nodes[flow.functions[@backingInt(slot)].values + 5].unknown);
    try std.testing.expect(!flow.mayCallUnsafe(t.body(precise), id(3), unsafe_));
    try std.testing.expect(flow.mayCallUnsafe(t.body(boxed), id(2), unsafe_));
    try std.testing.expect(flow.mayCallUnsafe(t.body(borrowed), id(5), unsafe_));
    try std.testing.expect(flow.possibleCallees(t.body(borrowed), id(5)) == null);
    try std.testing.expect(flow.incomingCallees(t.body(borrowed), id(5)) != null);
    try std.testing.expect(flow.mayCallUnsafe(t.body(mutable), id(1), unsafe_));
    try std.testing.expect(!flow.mayCallUnsafe(t.body(projection), id(3), unsafe_));
    try std.testing.expect(!flow.mayCallUnsafe(t.body(indirect), id(5), unsafe_));
    try std.testing.expect(!flow.mayCallUnsafe(t.body(loop), id(3), unsafe_));
    for ([_]Ir.FunctionId{ first, second }) |function| {
        const parameter = flow.functions[@backingInt(function)].parameters;
        try std.testing.expect(flow.targetSlice(parameter)[@backingInt(good)]);
        try std.testing.expect(!flow.targetSlice(parameter)[@backingInt(bad)]);
    }
    const projected = flow.functions[@backingInt(projection)].values + 3;
    try std.testing.expect(!flow.nodes[projected].unknown);
    try std.testing.expect(flow.targetSlice(projected)[@backingInt(good)]);
    try std.testing.expect(!flow.targetSlice(projected)[@backingInt(bad)]);
    try std.testing.expect(!flow.targetSlice(projected)[@backingInt(other)]);
    // The unknown bit matters even if every enumerated candidate is safe.
    @memset(unsafe_, false);
    try std.testing.expect(flow.mayCallUnsafe(t.body(boxed), id(2), unsafe_));
}

fn testForeignAndMalformed(allocator: std.mem.Allocator) !void {
    var t = try Fixture.init(allocator);
    defer t.ir.deinit();
    const good = try t.add("good", t.callback, &.{ins(t.integer, .{ .constant = t.zero })}, 0);
    const factory_ty = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.callback } });
    const missing = try t.ir.addFunction("missing", factory_ty, span);
    const foreign = try t.ir.addFunction("foreign", factory_ty, span);
    const apply = try t.add("escaped_apply", t.apply, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, 1);
    const receive_ty = try t.ir.internType(.{ .function = .{ .params = &.{t.apply}, .result = t.integer } });
    const receive = try t.ir.addFunction("foreign_receive", receive_ty, span);
    const exported = try t.add("exported", t.apply, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, 1);
    const caller = try t.add("caller", t.callback, &.{
        ins(factory_ty, .{ .function_ref = missing }), // 0
        ins(t.callback, .{ .call = .{ .callee = id(0), .args = &.{} } }), // 1
        ins(factory_ty, .{ .function_ref = foreign }), // 2
        ins(t.callback, .{ .call = .{ .callee = id(2), .args = &.{} } }), // 3
        ins(t.apply, .{ .function_ref = apply }), // 4
        ins(receive_ty, .{ .function_ref = receive }), // 5
        ins(t.integer, .{ .call = .{ .callee = id(5), .args = &.{id(4)} } }), // 6
        ins(t.callback, .{ .function_ref = good }), // 7
        ins(t.callback, .{ .local_slot = id(7) }), // 8
        ins(t.callback, .{ .local_load = id(8) }), // 9
        ins(t.integer, .{ .call = .{ .callee = id(9), .args = &.{} } }), // 10
        ins(t.integer, .{ .constant = t.zero }), // 11
    }, 11);
    // Each published body was validated by setFunctionBody. Leave `missing`
    // incomplete. Normal ABI validation forbids these foreign signatures;
    // forge only metadata, retaining normal ownership on teardown.
    t.ir.functions.items[@backingInt(foreign)].extern_name = try allocator.dupe(u8, "foreign");
    t.ir.functions.items[@backingInt(receive)].extern_name = try allocator.dupe(u8, "foreign_receive");
    t.ir.functions.items[@backingInt(exported)].export_name = try allocator.dupe(u8, "exported");
    const instructions = @constCast(t.body(caller).instructions);
    // An unresolved alias store must invalidate local handles, even when no
    // direct local_store names their slots. Invalid IDs must not trap.
    instructions[11] = ins(t.unit, .{ .borrow_store = .{ .borrow = id(999), .value = id(7), .path = &.{} } });
    var flow = try init(allocator, &t.ir);
    defer flow.deinit();
    const safe = try allocator.alloc(bool, t.ir.functions.items.len);
    defer allocator.free(safe);
    @memset(safe, false);
    for ([_]u32{ 1, 3, 9 }) |value| try std.testing.expect(flow.mayCallUnsafe(t.body(caller), id(value), safe));
    try std.testing.expect(flow.parameterUnknown(apply, 0));
    try std.testing.expect(flow.parameterUnknown(exported, 0));
    try std.testing.expect(flow.parameterUnknown(apply, 999));
    try std.testing.expect(flow.parameterUnknown(@fromBackingInt(999), 0));
    try std.testing.expect(flow.mayCallUnsafe(t.body(exported), id(0), safe));
    try std.testing.expect(flow.mayCallUnsafe(.{ .instructions = &.{}, .result = id(0) }, id(0), safe));
    // Invalid function IDs and forwarding cycles are bounded by finite lattice
    // iteration rather than a recursive resolver or context recursion.
    instructions[7].op = .{ .function_ref = @fromBackingInt(999) };
    instructions[9].op = .{ .value_clone = id(9) };
    instructions[11].op = .{ .call = .{ .callee = id(999), .args = &.{} } };
    var malformed = try init(allocator, &t.ir);
    defer malformed.deinit();
    try std.testing.expect(malformed.mayCallUnsafe(t.body(caller), id(7), safe));
    try std.testing.expect(malformed.mayCallUnsafe(t.body(caller), id(9), safe));
}

fn testUnknownWithoutCandidates(allocator: std.mem.Allocator) !void {
    var t = try Fixture.init(allocator);
    defer t.ir.deinit();
    const apply = try t.add("escaped_apply", t.apply, &.{
        ins(t.callback, .{ .parameter = 0 }),
        ins(t.integer, .{ .call = .{ .callee = id(0), .args = &.{} } }),
    }, 1);
    // No IR function has this signature, but an external handle can consume
    // apply and later invoke it with an arbitrary callback argument.
    const receive_ty = try t.ir.internType(.{ .function = .{ .params = &.{t.apply}, .result = t.unit } });
    const entry_ty = try t.ir.internType(.{ .function = .{ .params = &.{receive_ty}, .result = t.integer } });
    const entry = try t.add("external_entry", entry_ty, &.{
        ins(receive_ty, .{ .parameter = 0 }),
        ins(t.apply, .{ .function_ref = apply }),
        ins(t.unit, .{ .call = .{ .callee = id(0), .args = &.{id(1)} } }),
        ins(t.integer, .{ .constant = t.zero }),
    }, 3);
    t.ir.functions.items[@backingInt(entry)].export_name = try allocator.dupe(u8, "external_entry");
    var flow = try init(allocator, &t.ir);
    defer flow.deinit();
    const candidates = flow.incomingCallees(t.body(entry), id(0)).?;
    for (candidates) |present| try std.testing.expect(!present);
    try std.testing.expect(flow.possibleCallees(t.body(entry), id(0)) == null);
    try std.testing.expect(flow.parameterUnknown(apply, 0));
    try std.testing.expect(flow.externalInputs(apply).parameters);
}

test "CallableFlow unknown handles without IR candidates still escape callbacks and every OOM" {
    try testUnknownWithoutCandidates(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testUnknownWithoutCandidates, .{});
}

test "CallableFlow owning incomplete foreign escaped exported malformed handles and every OOM" {
    try testForeignAndMalformed(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testForeignAndMalformed, .{});
}

test "CallableFlow owning slots alias stores unknowns exact types independent parameters indirect calls loops and every OOM" {
    try testSlotsAndUnknowns(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSlotsAndUnknowns, .{});
}

test "CallableFlow owning main direct closure readonly map wrappers returns recursive SCC and every OOM" {
    try testForwarding(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testForwarding, .{});
}
