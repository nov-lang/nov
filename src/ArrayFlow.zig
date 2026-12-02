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
hook_reachable: []bool,
origins: []bool,
deep_origins: []bool,
contents: []bool,
contents_unknown: []bool,
unknown: []bool,
writes: []bool,
reads: []bool,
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

pub fn init(allocator: std.mem.Allocator, ir: *const Ir, callable: *const CallableFlow, hazards: []const bool, external: []const bool, offsets: []const usize) !ArrayFlow {
    const types = try allocator.alloc(TypeFlags, ir.types.items.len);
    errdefer allocator.free(types);
    for (ir.types.items, types) |ty, *flags| {
        const incomplete = ty == .record and ty.record.instance_state != .complete;
        flags.* = .{ .arrays = ty == .array or ty == .array_view or incomplete, .callable = ty == .function or incomplete };
    }
    // Solve the finite type graph once, without expanding shared record DAGs.
    var types_changed = true;
    while (types_changed) {
        types_changed = false;
        for (ir.types.items, types) |ty, *flags| {
            const before = flags.*;
            switch (ty) {
                .array => |a| flags.callable = flags.callable or typeFlags(types, a.child).callable,
                .array_view => |child| flags.callable = flags.callable or typeFlags(types, child).callable,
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
    const hook_reachable = try allocator.alloc(bool, ir.types.items.len);
    errdefer allocator.free(hook_reachable);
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
    const deep_origins = try allocator.alloc(bool, width);
    errdefer allocator.free(deep_origins);
    @memset(deep_origins, false);
    const contents = try allocator.alloc(bool, try std.math.mul(usize, width, width));
    errdefer allocator.free(contents);
    @memset(contents, false);
    const contents_unknown = try allocator.alloc(bool, width);
    errdefer allocator.free(contents_unknown);
    @memset(contents_unknown, false);
    const unknown = try allocator.alloc(bool, count);
    errdefer allocator.free(unknown);
    @memset(unknown, false);
    const writes = try allocator.alloc(bool, try std.math.mul(usize, functions.len, width));
    errdefer allocator.free(writes);
    @memset(writes, false);
    const reads = try allocator.alloc(bool, writes.len);
    errdefer allocator.free(reads);
    @memset(reads, false);
    const unsafe_functions = try allocator.dupe(bool, hazards);
    errdefer allocator.free(unsafe_functions);
    var self: ArrayFlow = .{ .allocator = allocator, .ir = ir, .functions = functions, .types = types, .hook_reachable = hook_reachable, .origins = origins, .deep_origins = deep_origins, .contents = contents, .contents_unknown = contents_unknown, .unknown = unknown, .writes = writes, .reads = reads, .unsafe_functions = unsafe_functions, .width = width };
    // Rows cover every flow node; columns cover only fresh array-bearing sites.
    var origin: usize = 0;
    for (ir.functions.items, functions) |function, f| {
        if (function.body) |body| for (body.instructions, 0..) |instruction, i| {
            if (freshArraySite(types, instruction)) {
                self.set(f.values + i)[origin] = true;
                deep_origins[origin] = instruction.op == .value_clone or instruction.op == .array_clone;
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
    // Private per-activation builders cannot alias an incoming object, even when
    // its origins include the same allocation site returned by an earlier call.
    self.changed = true;
    while (self.changed) {
        self.changed = false;
        for (ir.functions.items, functions, 0..) |function, f, index| {
            const body = function.body orelse continue;
            for (body.instructions) |instruction| switch (instruction.op) {
                .array_extend => |extend| {
                    if (external[offsets[index] + @backingInt(extend.array)]) self.write(index, node(f, body, extend.array));
                    self.read(index, node(f, body, extend.rhs));
                },
                .array_index => |read_| self.read(index, node(f, body, read_.array)),
                .array_len, .iteration_len, .array_clone, .value_clone, .bytes_to_string, .to_string => |value| {
                    if (self.hasArrays(body.instructions[@backingInt(value)].ty)) self.read(index, node(f, body, value));
                },
                .array_slice => |slice| self.read(index, node(f, body, slice.base)),
                .array_view_slice => |slice| self.read(index, node(f, body, slice.base)),
                .iteration_equal_length => |pair| {
                    if (self.hasArrays(body.instructions[@backingInt(pair.lhs)].ty)) self.read(index, node(f, body, pair.lhs));
                    if (self.hasArrays(body.instructions[@backingInt(pair.rhs)].ty)) self.read(index, node(f, body, pair.rhs));
                },
                .array_append => |append| {
                    self.read(index, node(f, body, append.lhs));
                    self.read(index, node(f, body, append.rhs));
                },
                .array_contains => |contains| self.read(index, node(f, body, contains.array)),
                .binary => |binary| {
                    if (self.hasArrays(body.instructions[@backingInt(binary.lhs)].ty)) self.read(index, node(f, body, binary.lhs));
                    if (self.hasArrays(body.instructions[@backingInt(binary.rhs)].ty)) self.read(index, node(f, body, binary.rhs));
                },
                .print => |print| for (print.args) |arg| {
                    if (self.hasArrays(body.instructions[@backingInt(arg)].ty)) self.read(index, node(f, body, arg));
                },
                .extremum => |extremum| {
                    for (extremum.args) |arg| {
                        if (self.hasArrays(body.instructions[@backingInt(arg)].ty)) self.read(index, node(f, body, arg));
                    }
                    if (extremum.comparator) |hook| {
                        const target = @backingInt(hook);
                        if (self.unsafe_functions[target]) self.markUnsafe(index);
                        self.unionBits(self.writeSet(index), self.writeSet(target));
                        self.unionBits(self.readSet(index), self.readSet(target));
                    }
                },
                .borrow_read => |borrow| {
                    if (node(f, body, borrow)) |n| {
                        if (self.unknown[n] or nonempty(self.set(n))) self.read(index, n);
                    }
                },
                .array_set => |s| if (external[offsets[index] + @backingInt(s.array)]) {
                    self.write(index, node(f, body, s.array));
                },
                .array_clear => |clear| {
                    // An indexed reference can designate a nested array, not
                    // its owner object. Do not substitute the owner's origins
                    // for the cleared child without a field-sensitive graph.
                    if (clear.path.len != 0 or clear.target == .borrow)
                        self.markUnsafe(index)
                    else if (external[offsets[index] + @backingInt(clear.target.slot)])
                        self.write(index, node(f, body, clear.target.slot));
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
                        self.unionBits(self.readSet(index), self.readSet(target));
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
    self.allocator.free(self.hook_reachable);
    self.allocator.free(self.origins);
    self.allocator.free(self.deep_origins);
    self.allocator.free(self.contents);
    self.allocator.free(self.contents_unknown);
    self.allocator.free(self.unknown);
    self.allocator.free(self.writes);
    self.allocator.free(self.reads);
    self.allocator.free(self.unsafe_functions);
    self.* = undefined;
}
fn set(self: *const ArrayFlow, n: usize) []bool {
    return self.origins[n * self.width ..][0..self.width];
}
fn writeSet(self: *const ArrayFlow, f: usize) []bool {
    return self.writes[f * self.width ..][0..self.width];
}
fn readSet(self: *const ArrayFlow, f: usize) []bool {
    return self.reads[f * self.width ..][0..self.width];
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
fn projectClone(self: *ArrayFlow, dst: usize, f: Function, body: Ir.Body, source: Ir.ValueId, ty: Ir.TypeId) void {
    if (!self.hasArrays(ty)) return;
    const src = node(f, body, source) orelse {
        self.mark(dst);
        return;
    };
    if (self.unknown[src]) self.mark(dst);
    // A recursive clone site represents every array it detached, not just the
    // outer object. Ordinary projections remain unknown: their child handles
    // may also be reachable through unrelated objects.
    for (self.set(src), self.deep_origins) |present, deep| if (present and !deep) {
        self.mark(dst);
    };
    self.merge(dst, src);
    for (self.set(src), 0..) |present, origin| if (present) {
        self.unionBits(self.set(dst), self.contents[origin * self.width ..][0..self.width]);
        if (self.contents_unknown[origin]) self.mark(dst);
    };
}

fn storeContents(self: *ArrayFlow, f: Function, body: Ir.Body, owner: Ir.ValueId, value: Ir.ValueId) void {
    if (@backingInt(value) >= body.instructions.len or !self.hasArrays(body.instructions[@backingInt(value)].ty)) return;
    const dst = node(f, body, owner) orelse return;
    const src = node(f, body, value) orelse return;
    for (self.set(dst), 0..) |present, origin| if (present) {
        self.unionBits(self.contents[origin * self.width ..][0..self.width], self.set(src));
        if (self.unknown[src] and !self.contents_unknown[origin]) {
            self.contents_unknown[origin] = true;
            self.changed = true;
        }
    };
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
// Implicit hooks have no call instruction, but their value/readonly-reference
// formals still receive the actual owner's array aliases. Nested structural
// receivers lack field-sensitive origins and must not gain disjointness proof.
fn forwardHooks(self: *ArrayFlow, f: Function, body: Ir.Body, value: Ir.ValueId, formatting: bool) void {
    const root = body.instructions[@backingInt(value)].ty;
    @memset(self.hook_reachable, false);
    self.hook_reachable[@backingInt(root)] = true;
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
                const target = self.functions[@backingInt(function)];
                for (0..target.params) |p| {
                    self.forwardArrays(target.parameters + p, f, body, value);
                    if (type_id != root and self.hasArrays(type_id)) self.mark(target.parameters + p);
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
            .to_string => |value| self.forwardHooks(f, body, value, true),
            .print => |print| for (print.args) |arg| self.forwardHooks(f, body, arg, true),
            .binary => |binary| {
                if (!binary.enum_tag and (binary.op == .eq or binary.op == .ne)) {
                    self.forwardHooks(f, body, binary.lhs, false);
                    self.forwardHooks(f, body, binary.rhs, false);
                }
            },
            .array_contains => |contains| {
                self.forwardHooks(f, body, contains.value, false);
                self.forwardHooks(f, body, contains.array, false);
            },
            .extremum => |extremum| {
                for (extremum.args) |arg| {
                    if (extremum.array) {
                        self.projectClone(dst, f, body, arg, instruction.ty);
                    } else self.forwardArrays(dst, f, body, arg);
                }
                if (extremum.comparator) |hook| {
                    const target = self.functions[@backingInt(hook)];
                    for (0..target.params) |p| for (extremum.args) |arg| {
                        self.forwardArrays(target.parameters + p, f, body, arg);
                        // Array candidates are projected elements, not the outer
                        // object's identity. Their nested arrays may alias freely.
                        if (extremum.array and self.hasArrays(instruction.ty)) self.mark(target.parameters + p);
                    };
                }
            },
            .borrow_read => |borrow| if (self.hasArrays(instruction.ty)) {
                // Capability instructions are unit-typed, but their flow nodes
                // carry the actual owner. Preserve those origins without using
                // them to prove a projected/rebound referent is disjoint.
                self.forward(dst, f, body, borrow);
                self.mark(dst);
            },
            .array_readonly, .local_slot, .local_load => |src| self.forward(dst, f, body, src),
            .array_view_slice => |slice| self.forward(dst, f, body, slice.base),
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
                self.storeContents(f, body, s.borrow, s.value);
                self.forwardArrays(borrow, f, body, s.value);
            },
            .field_read, .union_payload => |projection| self.projectClone(dst, f, body, projection.base, instruction.ty),
            .array_index => |projection| self.projectClone(dst, f, body, projection.array, instruction.ty),
            .array_set => |s| {
                self.forward(dst, f, body, s.array);
                self.storeContents(f, body, s.array, s.value);
            },
            .array_extend => |extend| {
                const ty = self.ir.getType(body.instructions[@backingInt(extend.rhs)].ty);
                if (ty != null and ty.? == .array and self.hasArrays(ty.?.array.child)) {
                    // The added children may themselves be shared outside the
                    // recursively cloned object. Do not retain private proof.
                    if (node(f, body, extend.array)) |owner| for (self.set(owner), 0..) |present, origin| {
                        if (present and !self.contents_unknown[origin]) {
                            self.contents_unknown[origin] = true;
                            self.changed = true;
                        }
                    };
                }
            },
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
                if (callable.possibleCallees(body, call.callee) == null) {
                    self.mark(dst);
                    self.escapeReferences(f, body, call.args);
                }
                // Unknown handles still have exact-signature incoming edges.
                // Forward actual arguments to those candidates, not TOP to every
                // formal in the compilation. Escaped callbacks and unknown
                // environments are separately covered by externalInputs.
                const targets = callable.incomingCallees(body, call.callee) orelse {
                    self.taintParameters();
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

fn sourceNode(self: *const ArrayFlow, body: Ir.Body, source: Ir.ValueId) ?usize {
    var owner: ?Function = null;
    for (self.ir.functions.items, self.functions) |function, f| if (function.body) |stored| {
        if (stored.instructions.ptr == body.instructions.ptr and stored.instructions.len == body.instructions.len) {
            owner = f;
            break;
        }
    };
    const n = node(owner orelse return null, body, source) orelse return null;
    const ty = self.ir.getType(body.instructions[@backingInt(source)].ty) orelse return null;
    if ((ty != .array and ty != .array_view) or self.unknown[n] or !nonempty(self.set(n))) return null;
    return n;
}

/// Supplemental proof for values obscured by captured-cell alias analysis.
/// Unknown or empty origin sets never establish disjointness.
pub fn valuesDisjoint(self: *const ArrayFlow, body: Ir.Body, left: Ir.ValueId, right: Ir.ValueId) bool {
    const lhs = self.sourceNode(body, left) orelse return false;
    const rhs = self.sourceNode(body, right) orelse return false;
    for (self.set(lhs), self.set(rhs)) |a, b| if (a and b) return false;
    return true;
}

fn read(self: *ArrayFlow, f: usize, source: ?usize) void {
    const n = source orelse {
        self.markUnsafe(f);
        return;
    };
    if (self.unknown[n] or !nonempty(self.set(n))) self.markUnsafe(f);
    self.unionBits(self.readSet(f), self.set(n));
}

pub fn exclusiveSafeFor(self: *const ArrayFlow, callable: *const CallableFlow, body: Ir.Body, instruction: usize, source: Ir.ValueId) bool {
    if (instruction >= body.instructions.len or body.instructions[instruction].op != .call) return false;
    const n = self.sourceNode(body, source) orelse return false;
    const targets = callable.possibleCallees(body, body.instructions[instruction].op.call.callee) orelse return false;
    for (targets, 0..) |present, target| if (present) {
        if (self.unsafe_functions[target]) return false;
        for (self.set(n), self.writeSet(target), self.readSet(target)) |origin, written, read_| if (origin and (written or read_)) return false;
    };
    return true;
}

pub fn functionExclusiveSafeFor(self: *const ArrayFlow, body: Ir.Body, source: Ir.ValueId, function: Ir.FunctionId) bool {
    const target = @backingInt(function);
    if (target >= self.functions.len or self.unsafe_functions[target]) return false;
    const n = self.sourceNode(body, source) orelse return false;
    for (self.set(n), self.writeSet(target), self.readSet(target)) |origin, written, read_| {
        if (origin and (written or read_)) return false;
    }
    return true;
}

pub fn functionReadSafeFor(self: *const ArrayFlow, body: Ir.Body, source: Ir.ValueId, function: Ir.FunctionId) bool {
    const target = @backingInt(function);
    if (target >= self.functions.len or self.unsafe_functions[target]) return false;
    const n = self.sourceNode(body, source) orelse return false;
    for (self.set(n), self.writeSet(target)) |origin, written| if (origin and written) return false;
    return true;
}

pub fn readSafeFor(self: *const ArrayFlow, callable: *const CallableFlow, body: Ir.Body, instruction: usize, source: Ir.ValueId) bool {
    if (instruction >= body.instructions.len or body.instructions[instruction].op != .call) return false;
    const n = self.sourceNode(body, source) orelse return false;
    const targets = callable.possibleCallees(body, body.instructions[instruction].op.call.callee) orelse return false;
    for (targets, 0..) |present, target| if (present) {
        if (self.unsafe_functions[target]) return false;
        for (self.set(n), self.writeSet(target)) |origin, written| if (origin and written) return false;
    };
    return true;
}
