//! Whole-compilation, flow/context-insensitive array-object may-origins.
//! Rebuild after IR changes. Fresh allocation sites distinguish outer objects;
//! aggregate projections, globals, unsupported boxed values and unresolved references lose
//! precision. Empty/unknown sets never prove disjointness. A site in a recursive
//! function represents all its dynamic allocations (intentionally conservative).
//! Borrow-target clears and nested clear paths have unknown effects; scalar
//! reference stores conservatively write their owner. Mutable callable captures
//! retain CallableFlow's unknown-target restriction. Escaping aggregate callbacks
//! conservatively make all formals external, since aggregate target sets are not
//! modeled. No query evaluates a call context or recursively visits callees.
const std = @import("std");
const Ir = @import("Ir.zig");
const CallableFlow = @import("CallableFlow.zig");
const ArrayFlow = @This();

allocator: std.mem.Allocator,
ir: *const Ir,
functions: []Function,
types: []TypeFlags,
origins: []bool,
unknown: []bool,
writes: []bool,
unsafe_functions: []bool,
width: usize,
changed: bool = false,

const Function = struct { values: usize, parameters: usize, captures: usize, result: usize, params: usize };
const TypeFlags = struct { arrays: bool = false, callable: bool = false };

fn typeFlags(types: []const TypeFlags, ty: Ir.TypeId) TypeFlags {
    const i = @backingInt(ty);
    return if (i < types.len) types[i] else .{ .arrays = true, .callable = true };
}

fn freshArraySite(types: []const TypeFlags, instruction: Ir.Instruction) bool {
    return switch (instruction.op) {
        .array_literal, .array_clone, .value_clone, .array_append, .array_slice, .string_to_bytes => typeFlags(types, instruction.ty).arrays,
        else => false,
    };
}

pub fn init(allocator: std.mem.Allocator, ir: *const Ir, callable: *const CallableFlow, hazards: []const bool) !ArrayFlow {
    const types = try allocator.alloc(TypeFlags, ir.types.items.len);
    errdefer allocator.free(types);
    for (ir.types.items, types) |ty, *flags| {
        const incomplete = ty == .record and ty.record.instance_state != .complete;
        flags.* = .{ .arrays = ty == .array or incomplete, .callable = ty == .function or incomplete };
    }
    // Solve the finite type graph once, without expanding shared record DAGs.
    var types_changed = true;
    while (types_changed) {
        types_changed = false;
        for (ir.types.items, types) |ty, *flags| {
            const before = flags.*;
            switch (ty) {
                .array => |a| flags.callable = flags.callable or typeFlags(types, a.child).callable,
                .reference => |r| {
                    const child = typeFlags(types, r.child);
                    flags.arrays = flags.arrays or child.arrays;
                    flags.callable = flags.callable or child.callable;
                },
                .record => |r| for (r.fields) |field| {
                    const child = typeFlags(types, field.ty);
                    flags.arrays = flags.arrays or child.arrays;
                    flags.callable = flags.callable or child.callable;
                },
                else => {},
            }
            types_changed = types_changed or !std.meta.eql(before, flags.*);
        }
    }
    const functions = try allocator.alloc(Function, ir.functions.items.len);
    errdefer allocator.free(functions);
    var count: usize = 0;
    var width: usize = 0;
    for (ir.functions.items, functions) |function, *f| {
        const ty = ir.getType(function.ty);
        const params = if (ty != null and ty.? == .function) ty.?.function.params.len else 0;
        const values = if (function.body) |body| body.instructions.len else 0;
        const parameters = try std.math.add(usize, count, values);
        const captures = try std.math.add(usize, parameters, params);
        const result = try std.math.add(usize, captures, function.captures.len);
        f.* = .{ .values = count, .parameters = parameters, .captures = captures, .result = result, .params = params };
        count = try std.math.add(usize, result, 1);
        if (function.body) |body| for (body.instructions) |instruction| {
            if (freshArraySite(types, instruction)) width = try std.math.add(usize, width, 1);
        };
    }
    const origins = try allocator.alloc(bool, try std.math.mul(usize, count, width));
    errdefer allocator.free(origins);
    @memset(origins, false);
    const unknown = try allocator.alloc(bool, count);
    errdefer allocator.free(unknown);
    @memset(unknown, false);
    const writes = try allocator.alloc(bool, try std.math.mul(usize, functions.len, width));
    errdefer allocator.free(writes);
    @memset(writes, false);
    const unsafe_functions = try allocator.dupe(bool, hazards);
    errdefer allocator.free(unsafe_functions);
    var self: ArrayFlow = .{ .allocator = allocator, .ir = ir, .functions = functions, .types = types, .origins = origins, .unknown = unknown, .writes = writes, .unsafe_functions = unsafe_functions, .width = width };
    // Rows cover every flow node; columns cover only fresh array-bearing sites.
    var origin: usize = 0;
    for (ir.functions.items, functions) |function, f| {
        if (function.body) |body| for (body.instructions, 0..) |instruction, i| {
            if (freshArraySite(types, instruction)) {
                self.set(f.values + i)[origin] = true;
                origin += 1;
            }
        };
    }
    for (ir.functions.items, functions, 0..) |function, f, index| {
        if (function.body == null or function.extern_name != null) {
            self.unknown[f.result] = true;
            unsafe_functions[index] = true;
        }
        const inputs = callable.externalInputs(@fromBackingInt(@intCast(index)));
        if (inputs.parameters) for (0..f.params) |p| {
            self.unknown[f.parameters + p] = true;
        };
        if (inputs.captures) for (function.captures, 0..) |_, c| {
            self.unknown[f.captures + c] = true;
        };
    }
    self.changed = true;
    while (self.changed) {
        self.changed = false;
        for (ir.functions.items, functions, 0..) |function, f, index| {
            if (function.body) |body| self.visit(callable, index, f, body);
        }
    }
    // Summaries are solved only after the origin graph closes. In particular an
    // initially empty formal must not permanently poison a reachable writer.
    self.changed = true;
    while (self.changed) {
        self.changed = false;
        for (ir.functions.items, functions, 0..) |function, f, index| {
            const body = function.body orelse continue;
            for (body.instructions) |instruction| switch (instruction.op) {
                // Future in-place extend operations must also contribute their
                // target here; array_append currently allocates a fresh object.
                .array_set => |s| self.write(index, node(f, body, s.array)),
                .array_clear => |clear| {
                    // An indexed reference can designate a nested array, not
                    // its owner object. Do not substitute the owner's origins
                    // for the cleared child without a field-sensitive graph.
                    if (clear.path.len != 0 or clear.target == .borrow) self.markUnsafe(index) else self.write(index, node(f, body, clear.target.slot));
                },
                // Capability nodes carry the array owner even for scalar
                // element references. Whole-handle rebinds are overapproximated
                // as writes here; the old readonly fast path still accepts them.
                .borrow_store => |s| self.write(index, node(f, body, s.borrow)),
                .call => |call| {
                    const targets = callable.possibleCallees(body, call.callee) orelse {
                        self.markUnsafe(index);
                        continue;
                    };
                    for (targets, 0..) |present, target| if (present) {
                        if (self.unsafe_functions[target]) self.markUnsafe(index);
                        self.unionBits(self.writeSet(index), self.writeSet(target));
                    };
                },
                else => {},
            };
        }
    }
    return self;
}

pub fn deinit(self: *ArrayFlow) void {
    self.allocator.free(self.functions);
    self.allocator.free(self.types);
    self.allocator.free(self.origins);
    self.allocator.free(self.unknown);
    self.allocator.free(self.writes);
    self.allocator.free(self.unsafe_functions);
    self.* = undefined;
}
fn set(self: *const ArrayFlow, n: usize) []bool {
    return self.origins[n * self.width ..][0..self.width];
}
fn writeSet(self: *const ArrayFlow, f: usize) []bool {
    return self.writes[f * self.width ..][0..self.width];
}
fn unionBits(self: *ArrayFlow, dst: []bool, src: []const bool) void {
    for (dst, src) |*to, from| if (from and !to.*) {
        to.* = true;
        self.changed = true;
    };
}
fn mark(self: *ArrayFlow, n: usize) void {
    if (!self.unknown[n]) {
        self.unknown[n] = true;
        self.changed = true;
    }
}
fn merge(self: *ArrayFlow, dst: usize, src: ?usize) void {
    const n = src orelse {
        self.mark(dst);
        return;
    };
    if (self.unknown[n]) self.mark(dst);
    self.unionBits(self.set(dst), self.set(n));
}
fn link(self: *ArrayFlow, dst: usize, src: ?usize) void {
    self.merge(dst, src);
    if (src) |n| self.merge(n, dst);
}
fn escapeReferences(self: *ArrayFlow, f: Function, body: Ir.Body, args: []const Ir.ValueId) void {
    for (args) |arg| {
        const i = @backingInt(arg);
        if (i >= body.instructions.len) continue;
        const instruction = body.instructions[i];
        const ty = self.ir.getType(instruction.ty);
        if (instruction.op == .reference_argument or (ty != null and ty.? == .reference)) self.mark(f.values + i);
        if (ty != null and ty.? != .function and self.hasCallable(instruction.ty)) {
            // CallableFlow deliberately does not flatten aggregate handles.
            // Foreign code can nevertheless extract and invoke those callbacks;
            // without aggregate target sets, any formal may receive foreign data.
            self.taintParameters();
        }
    }
}
fn node(f: Function, body: Ir.Body, value: Ir.ValueId) ?usize {
    const i = @backingInt(value);
    return if (i < body.instructions.len) f.values + i else null;
}
fn forward(self: *ArrayFlow, dst: usize, f: Function, body: Ir.Body, value: Ir.ValueId) void {
    self.merge(dst, node(f, body, value));
}
fn forwardArrays(self: *ArrayFlow, dst: usize, f: Function, body: Ir.Body, value: Ir.ValueId) void {
    const i = @backingInt(value);
    if (i >= body.instructions.len) {
        self.mark(dst);
        return;
    }
    // Flatten only children which can actually carry array handles. Unknown
    // scalars/function handles cannot alias an array merely by sharing a record.
    if (self.hasArrays(body.instructions[i].ty)) self.forward(dst, f, body, value);
}
fn hasCallable(self: *const ArrayFlow, ty: Ir.TypeId) bool {
    return typeFlags(self.types, ty).callable;
}
fn hasArrays(self: *const ArrayFlow, ty: Ir.TypeId) bool {
    return typeFlags(self.types, ty).arrays;
}
fn taintParameters(self: *ArrayFlow) void {
    for (self.functions) |target| for (0..target.params) |p| {
        self.mark(target.parameters + p);
    };
}
fn visit(self: *ArrayFlow, callable: *const CallableFlow, index: usize, f: Function, body: Ir.Body) void {
    for (body.instructions, 0..) |instruction, i| {
        const dst = f.values + i;
        switch (instruction.op) {
            .array_literal, .array_clone, .value_clone, .array_append, .array_slice, .string_to_bytes => {},
            .parameter => |p| if (p < f.params) {
                self.merge(dst, f.parameters + p);
            } else {
                self.mark(dst);
            },
            .capture_value, .capture_cell => |c| {
                if (c < self.ir.functions.items[index].captures.len) {
                    self.merge(dst, f.captures + c);
                    if (instruction.op == .capture_cell) self.merge(f.captures + c, dst);
                } else self.mark(dst);
            },
            .array_readonly, .local_slot, .local_load => |src| self.forward(dst, f, body, src),
            .borrow_reserve, .reference_slot, .reference_load => |src| self.link(dst, node(f, body, src)),
            .borrow_start => |b| self.link(dst, node(f, body, b.reservation)),
            .reference_argument => |a| self.link(dst, node(f, body, a.borrow)),
            .reference_parameter => |p| {
                if (p.index < f.params) self.link(dst, f.parameters + p.index) else self.mark(dst);
            },
            .reference_rebind => |r| if (node(f, body, r.slot)) |slot| {
                self.link(slot, node(f, body, r.borrow));
            },
            .borrow_store => |s| if (node(f, body, s.borrow)) |borrow| {
                self.forwardArrays(borrow, f, body, s.value);
            },
            .array_set => |s| self.forward(dst, f, body, s.array),
            .local_store => |s| if (node(f, body, s.slot)) |slot| {
                self.forward(slot, f, body, s.value);
            },
            .record_init => |fields| for (fields) |field| {
                self.forwardArrays(dst, f, body, field);
            },
            .union_init => |u| if (u.payload) |p| {
                self.forwardArrays(dst, f, body, p);
            },
            .field_store => |s| if (node(f, body, s.slot)) |slot| {
                self.forwardArrays(slot, f, body, s.value);
            },
            .closure_init => |c| {
                const target = @backingInt(c.function);
                if (target < self.functions.len) for (self.ir.functions.items[target].captures, 0..) |capture, j| {
                    const cell = self.functions[target].captures + j;
                    if (j >= c.captures.len) {
                        self.mark(cell);
                        continue;
                    }
                    self.forward(cell, f, body, c.captures[j]);
                    if (capture.mutable) if (node(f, body, c.captures[j])) |slot| {
                        self.merge(slot, cell);
                    };
                };
            },
            .closure_specialize => |c| {
                const target = @backingInt(c.function);
                if (target < self.functions.len) for (self.ir.functions.items[target].captures, 0..) |_, j| {
                    const capture = self.functions[target].captures + j;
                    const environments = callable.possibleCallees(body, c.environment) orelse {
                        self.mark(capture);
                        continue;
                    };
                    for (environments, 0..) |present, source| if (present) {
                        if (j < self.ir.functions.items[source].captures.len) {
                            // Specialization shares the environment, including
                            // mutable cells and stores through either layout.
                            self.link(capture, self.functions[source].captures + j);
                        } else self.mark(capture);
                    };
                };
            },
            .branch => |b| {
                self.yield(dst, f, body, b.then_value);
                if (b.else_value) |v| self.yield(dst, f, body, v);
            },
            .loop => |l| {
                if (l.else_value) |v| self.yield(dst, f, body, v);
                for (body.instructions, 0..) |candidate, j| {
                    if (candidate.op == .loop_break) if (Ir.enclosingLoop(body, j)) |owner| {
                        if (owner == i) if (candidate.op.loop_break) |v| {
                            self.forward(dst, f, body, v);
                        };
                    };
                }
            },
            .return_value => |v| if (v) |source| {
                self.forward(f.result, f, body, source);
            },
            .call => |call| {
                const targets = callable.possibleCallees(body, call.callee) orelse {
                    self.mark(dst);
                    // Unknown targets can invoke defined functions with inputs
                    // absent from the concrete call graph, including array values.
                    self.taintParameters();
                    self.escapeReferences(f, body, call.args);
                    continue;
                };
                for (targets, 0..) |present, target| if (present) {
                    const t = self.functions[target];
                    for (0..t.params) |p| {
                        if (p < call.args.len) {
                            self.forward(t.parameters + p, f, body, call.args[p]);
                            const signature = self.ir.getType(self.ir.functions.items[target].ty);
                            if (signature != null and signature.? == .function) {
                                const ty = self.ir.getType(signature.?.function.params[p]);
                                if (ty != null and ty.? == .reference) self.link(t.parameters + p, node(f, body, call.args[p]));
                            }
                        } else self.mark(t.parameters + p);
                    }
                    self.merge(dst, t.result);
                    const function = self.ir.functions.items[target];
                    if (function.body == null or function.extern_name != null) self.escapeReferences(f, body, call.args);
                };
            },
            // Child types without arrays cannot hide array handles. Array-valued
            // projections stay unknown rather than guessing aggregate layouts.
            else => if (self.hasArrays(instruction.ty)) {
                self.mark(dst);
            },
        }
        if (instruction.boxed and instruction.op != .local_slot and instruction.op != .capture_cell and self.hasArrays(instruction.ty)) self.mark(dst);
    }
    self.yield(f.result, f, body, body.result);
}
fn yield(self: *ArrayFlow, dst: usize, f: Function, body: Ir.Body, value: Ir.ValueId) void {
    if (@backingInt(value) < body.instructions.len and Ir.terminates(body, value)) return;
    self.forward(dst, f, body, value);
}
fn markUnsafe(self: *ArrayFlow, f: usize) void {
    if (!self.unsafe_functions[f]) {
        self.unsafe_functions[f] = true;
        self.changed = true;
    }
}
fn nonempty(bits: []const bool) bool {
    for (bits) |bit| if (bit) return true;
    return false;
}
fn write(self: *ArrayFlow, f: usize, source: ?usize) void {
    const n = source orelse {
        self.markUnsafe(f);
        return;
    };
    if (self.unknown[n] or !nonempty(self.set(n))) self.markUnsafe(f);
    self.unionBits(self.writeSet(f), self.set(n));
}

pub fn readSafeFor(self: *const ArrayFlow, callable: *const CallableFlow, body: Ir.Body, instruction: usize, source: Ir.ValueId) bool {
    if (instruction >= body.instructions.len or body.instructions[instruction].op != .call) return false;
    var owner: ?Function = null;
    for (self.ir.functions.items, self.functions) |function, f| if (function.body) |stored| {
        if (stored.instructions.ptr == body.instructions.ptr and stored.instructions.len == body.instructions.len) {
            owner = f;
            break;
        }
    };
    const n = node(owner orelse return false, body, source) orelse return false;
    const ty = self.ir.getType(body.instructions[@backingInt(source)].ty) orelse return false;
    if (ty != .array or self.unknown[n] or !nonempty(self.set(n))) return false;
    const targets = callable.possibleCallees(body, body.instructions[instruction].op.call.callee) orelse return false;
    for (targets, 0..) |present, target| if (present) {
        if (self.unsafe_functions[target]) return false;
        for (self.set(n), self.writeSet(target)) |origin, written| if (origin and written) return false;
    };
    return true;
}
