//! Inferred callback contracts over a structurally verified compilation snapshot.
//! Rebuild after changing bodies. Unknown flows never grant callable capabilities.
const std = @import("std");
const Ir = @import("Ir.zig");
const ControlFlow = @import("ControlFlow.zig");
const CallableFlow = @import("CallableFlow.zig");
const TestAllocations = @import("TestAllocations.zig");
const Module = @import("Module.zig");
const Lowering = @import("Lowering.zig");
const CallbackRequirements = @This();

pub const Requirement = struct {
    /// Maximum invocations along a path, saturated at two (repeatable).
    calls: u2 = 0,
    cloneable: bool = false,
    unresolved: bool = false,

    pub fn repeatable(self: Requirement) bool {
        return self.calls == 2;
    }

    fn merge(self: *Requirement, other: Requirement) void {
        self.calls = @max(self.calls, other.calls);
        self.cloneable = self.cloneable or other.cloneable;
        self.unresolved = self.unresolved or other.unresolved;
    }
};

allocator: std.mem.Allocator,
offsets: []usize,
requirements: []Requirement,

pub fn init(allocator: std.mem.Allocator, ir: *const Ir) Ir.VerifyError!CallbackRequirements {
    const offsets = try allocator.alloc(usize, ir.functions.items.len + 1);
    errdefer allocator.free(offsets);
    offsets[0] = 0;
    for (ir.functions.items, 0..) |function, i| {
        const signature = ir.getType(function.ty).?.function;
        offsets[i + 1] = std.math.add(usize, offsets[i], signature.params.len) catch return error.OutOfMemory;
    }
    const requirements = try allocator.alloc(Requirement, offsets[offsets.len - 1]);
    errdefer allocator.free(requirements);
    @memset(requirements, .{});
    var self: CallbackRequirements = .{ .allocator = allocator, .offsets = offsets, .requirements = requirements };
    // CallableFlow construction only fails allocation or allocation-size checks.
    var targets = CallableFlow.init(allocator, ir) catch return error.OutOfMemory;
    defer targets.deinit();
    var changed = true;
    while (changed) {
        changed = false;
        for (ir.functions.items, 0..) |function, f| {
            const signature = ir.getType(function.ty).?.function;
            var has_callbacks = false;
            for (signature.params) |ty| {
                if (ir.getType(ty).? == .function) has_callbacks = true;
            }
            if (!has_callbacks) continue;
            if (function.body) |body| {
                const next = try self.analyze(ir, &targets, signature.params, body);
                defer allocator.free(next);
                for (self.requirements[offsets[f]..offsets[f + 1]], next) |*old, inferred| {
                    const before = old.*;
                    old.merge(inferred);
                    if (!std.meta.eql(before, old.*)) changed = true;
                }
            } else {
                for (signature.params, 0..) |ty, p| {
                    if (ir.getType(ty).? != .function) continue;
                    const req = &self.requirements[offsets[f] + p];
                    if (!req.unresolved) {
                        req.unresolved = true;
                        changed = true;
                    }
                }
            }
        }
    }
    return self;
}

pub fn deinit(self: *CallbackRequirements) void {
    self.allocator.free(self.offsets);
    self.allocator.free(self.requirements);
    self.* = undefined;
}

pub fn get(self: *const CallbackRequirements, function: Ir.FunctionId, parameter: usize) Requirement {
    const f = @backingInt(function);
    if (f + 1 >= self.offsets.len or parameter >= self.offsets[f + 1] - self.offsets[f]) return .{ .unresolved = true };
    return self.requirements[self.offsets[f] + parameter];
}

/// Whether either known target enforces the same callback capabilities. Invocation
/// counts zero and one both admit one-shot callbacks; repeated invocation does not.
pub fn compatible(self: *const CallbackRequirements, left: Ir.FunctionId, right: Ir.FunctionId) bool {
    const a = @backingInt(left);
    const b = @backingInt(right);
    if (a + 1 >= self.offsets.len or b + 1 >= self.offsets.len) return false;
    const x = self.requirements[self.offsets[a]..self.offsets[a + 1]];
    const y = self.requirements[self.offsets[b]..self.offsets[b + 1]];
    if (x.len != y.len) return false;
    for (x, y) |p, q| {
        if (p.repeatable() != q.repeatable() or p.cloneable != q.cloneable or p.unresolved != q.unresolved) return false;
    }
    return true;
}

fn markOperands(value: anytype, origins: []const ?usize, requirements: []Requirement) void {
    const T = @TypeOf(value);
    if (T == Ir.ValueId) {
        if (origins[@backingInt(value)]) |p| requirements[p].unresolved = true;
        return;
    }
    switch (@typeInfo(T)) {
        .@"struct" => |info| inline for (info.field_names) |name| markOperands(@field(value, name), origins, requirements),
        .@"union" => switch (value) {
            inline else => |payload| markOperands(payload, origins, requirements),
        },
        .optional => if (value) |payload| markOperands(payload, origins, requirements),
        .pointer => |info| {
            if (info.size == .slice and info.child != u8) for (value) |item| markOperands(item, origins, requirements);
        },
        else => {},
    }
}

fn analyze(self: *const CallbackRequirements, ir: *const Ir, targets: *const CallableFlow, params: []const Ir.TypeId, body: Ir.Body) Ir.VerifyError![]Requirement {
    const allocator = self.allocator;
    const result = try allocator.alloc(Requirement, params.len);
    errdefer allocator.free(result);
    @memset(result, .{});
    const origins = try allocator.alloc(?usize, body.instructions.len);
    defer allocator.free(origins);
    @memset(origins, null);
    const edges = try ControlFlow.build(allocator, body);
    defer allocator.free(edges);
    const reachable = try allocator.alloc(bool, body.instructions.len + 1);
    defer allocator.free(reachable);
    @memset(reachable, false);
    if (body.instructions.len != 0) reachable[0] = true;
    var changed = true;
    while (changed) {
        changed = false;
        for (edges, 0..) |successors, i| {
            if (!reachable[i]) continue;
            for (successors) |next| if (!reachable[next]) {
                reachable[next] = true;
                changed = true;
            };
        }
    }
    const weight_count = std.math.mul(usize, params.len, body.instructions.len) catch return error.OutOfMemory;
    const weights = try allocator.alloc(u2, weight_count);
    defer allocator.free(weights);
    @memset(weights, 0);
    const uses = try allocator.alloc(usize, params.len);
    defer allocator.free(uses);
    @memset(uses, 0);
    const forwarded = try allocator.alloc(bool, params.len);
    defer allocator.free(forwarded);
    @memset(forwarded, false);
    for (body.instructions, 0..) |instruction, i| {
        if (!reachable[i]) continue;
        switch (instruction.op) {
            .parameter => |p| if (ir.getType(instruction.ty).? == .function) {
                origins[i] = p;
            },
            .local_slot => |value| {
                origins[i] = origins[@backingInt(value)];
                // The first slot materializes the formal. Further source-level
                // transfers require separate copy/move contract inference.
                if (origins[i]) |p| {
                    if (body.instructions[@backingInt(value)].op != .parameter and body.instructions[@backingInt(value)].op != .value_clone) result[p].unresolved = true;
                }
            },
            .local_load => |slot| origins[i] = origins[@backingInt(slot)],
            .value_clone => |value| if (origins[@backingInt(value)]) |p| {
                origins[i] = p;
                result[p].cloneable = true;
                uses[p] += 1;
            },
            .call => |call| {
                if (origins[@backingInt(call.callee)]) |p| {
                    weights[p * body.instructions.len + i] = 1;
                    uses[p] += 1;
                }
                for (call.args, 0..) |arg, a| {
                    const p = origins[@backingInt(arg)] orelse continue;
                    forwarded[p] = true;
                    uses[p] += 1;
                    var req: Requirement = .{};
                    const callees = targets.possibleCallees(body, call.callee);
                    var found = false;
                    if (callees) |possible| for (possible, 0..) |present, f| {
                        if (!present) continue;
                        found = true;
                        req.merge(self.get(@fromBackingInt(@intCast(f)), a));
                    };
                    if (!found or origins[@backingInt(call.callee)] != null) req.unresolved = true;
                    result[p].cloneable = result[p].cloneable or req.cloneable;
                    result[p].unresolved = result[p].unresolved or req.unresolved;
                    const weight = &weights[p * body.instructions.len + i];
                    weight.* = @intCast(@min(@as(u3, weight.*) + req.calls, 2));
                }
            },
            else => markOperands(instruction.op, origins, result),
        }
    }
    if (origins[@backingInt(body.result)]) |p| result[p].unresolved = true;
    const counts = try allocator.alloc(u8, body.instructions.len + 1);
    defer allocator.free(counts);
    for (params, 0..) |ty, p| {
        if (ir.getType(ty).? != .function) continue;
        // Forwarding is an owning transfer, not a borrowed invocation. Until
        // copy requirements are inferred, do not approve reuse after forwarding.
        if (forwarded[p] and uses[p] > 1) result[p].unresolved = true;
        @memset(counts, 255);
        if (body.instructions.len != 0) counts[0] = 0;
        changed = true;
        while (changed) {
            changed = false;
            for (edges, 0..) |successors, i| {
                if (counts[i] == 255) continue;
                const count: u8 = @min(counts[i] + weights[p * body.instructions.len + i], 2);
                result[p].calls = @max(result[p].calls, @as(u2, @intCast(count)));
                for (successors) |next| {
                    if (counts[next] == 255 or counts[next] < count) {
                        counts[next] = count;
                        changed = true;
                    }
                }
            }
        }
    }
    return result;
}

fn expectSource(source: []const u8, name: []const u8, expected: Requirement) !void {
    var module = try Module.init(std.testing.allocator, "callback-contract.nov", source);
    defer module.deinit();
    var sema = Lowering.lower(&module) catch |err| {
        std.debug.print("callback contract source: {s}\ndiagnostics: {any}\n", .{ source, module.diagnostics.items });
        return err;
    };
    defer sema.deinit();
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verifyStructure();
    var inferred = try init(std.testing.allocator, &sema.ir);
    defer inferred.deinit();
    for (sema.ir.functions.items, 0..) |function, f| {
        if (!std.mem.eql(u8, function.name, name)) continue;
        try std.testing.expectEqualDeep(expected, inferred.get(@fromBackingInt(@intCast(f)), 0));
        return;
    }
    return error.MissingFunction;
}

test "callback requirements infer path counts cloning and conservative escapes" {
    try expectSource("let main: (f: () -> int) -> int = f()", "main", .{ .calls = 1 });
    try expectSource("let main: (f: () -> int) = {@println(f(), f())}", "main", .{ .calls = 2 });
    try expectSource("let main: (f: () -> int, flag: bool) = {if flag {@println(f())} else {@println(f())}}", "main", .{ .calls = 1 });
    try expectSource("let main: (f: () -> int, flag: bool) = {loop flag {@println(f())}}", "main", .{ .calls = 2 });
    try expectSource("let main: (f: () -> int) = {let copy = @clone(f)\n}", "main", .{ .cloneable = true });
    try expectSource("let main: (f: () -> int) -> () -> int = f", "main", .{ .unresolved = true });
    try expectSource("let main: (f: () -> int) -> () -> int = @clone(f)", "main", .{ .cloneable = true, .unresolved = true });
    try expectSource("let main: (f: () -> int, flag: bool) = {if flag {return}\n@println(f(), f())}", "main", .{ .calls = 2 });
    try expectSource("let main: (f: () -> int) = {return\n}", "main", .{});
    try expectSource("let main: (f: () -> int) = {let g = f\n@println(g())}", "main", .{ .calls = 1, .unresolved = true });
}

fn testContractsAllocation(allocator: std.mem.Allocator) !void {
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const unit = try ir.internType(.void);
    const empty = try ir.internConstant(.{ .ty = unit, .value = .void });
    const callback = try ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
    const signature = try ir.internType(.{ .function = .{ .params = &.{callback}, .result = unit } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const once = try ir.addFunction("once", signature, span);
    const twice = try ir.addFunction("twice", signature, span);
    const forward = try ir.addFunction("forward", signature, span);
    const recursive = try ir.addFunction("recursive", signature, span);
    const cloning = try ir.addFunction("cloning", signature, span);
    const initial = [_]Ir.Instruction{
        .{ .ty = callback, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{} } } },
        .{ .ty = unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{} } } },
    };
    try ir.publishFunctionBody(once, initial[0..2], @fromBackingInt(1));
    try ir.publishFunctionBody(twice, &initial, @fromBackingInt(2));
    const forwarded = [_]Ir.Instruction{
        .{ .ty = callback, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = signature, .span = span, .op = .{ .function_ref = twice } },
        .{ .ty = unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(1), .args = &.{@fromBackingInt(0)} } } },
    };
    try ir.publishFunctionBody(forward, &forwarded, @fromBackingInt(2));
    const rec = [_]Ir.Instruction{
        initial[0],
        initial[1],
        .{ .ty = signature, .span = span, .op = .{ .function_ref = recursive } },
        .{ .ty = unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(2), .args = &.{@fromBackingInt(0)} } } },
    };
    try ir.publishFunctionBody(recursive, &rec, @fromBackingInt(3));
    try ir.publishFunctionBody(cloning, &.{
        initial[0],
        .{ .ty = callback, .span = span, .op = .{ .value_clone = @fromBackingInt(0) } },
        .{ .ty = unit, .span = span, .op = .{ .constant = empty } },
    }, @fromBackingInt(2));
    try ir.verifyStructure();
    var inferred = try init(allocator, &ir);
    defer inferred.deinit();
    try std.testing.expectEqualDeep(Requirement{ .calls = 1 }, inferred.get(once, 0));
    try std.testing.expectEqualDeep(Requirement{ .calls = 2 }, inferred.get(twice, 0));
    try std.testing.expectEqualDeep(Requirement{ .calls = 2 }, inferred.get(forward, 0));
    try std.testing.expectEqualDeep(Requirement{ .calls = 2, .unresolved = true }, inferred.get(recursive, 0));
    try std.testing.expectEqualDeep(Requirement{ .cloneable = true }, inferred.get(cloning, 0));
    try std.testing.expect(inferred.get(once, 1).unresolved);
    try std.testing.expect(inferred.compatible(twice, forward));
    try std.testing.expect(!inferred.compatible(once, twice));
    try std.testing.expect(!inferred.compatible(once, cloning));
    // Snapshots are rebuilt after IR changes; older requirements are unchanged.
    const code = @constCast(ir.getFunction(twice).?.body.?.instructions);
    code[2].op = .{ .constant = empty };
    var rebuilt = try init(allocator, &ir);
    defer rebuilt.deinit();
    try std.testing.expectEqual(@as(u2, 1), rebuilt.get(twice, 0).calls);
    try std.testing.expectEqual(@as(u2, 1), rebuilt.get(forward, 0).calls);
    try std.testing.expectEqual(@as(u2, 2), inferred.get(forward, 0).calls);
}

test "callback requirements fixed point snapshots and exhaustive allocation failures" {
    try testContractsAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testContractsAllocation, .{});
}

test "callback requirements propagate through known helpers stored functions and recursion" {
    try expectSource("let twice: (f: () -> int) = {@println(f(), f())}\nlet main: (f: () -> int) = twice(f)", "main", .{ .calls = 2 });
    try expectSource("let twice: (f: () -> int) = {@println(f(), f())}\nlet main: (f: () -> int) = {let helper = twice\nhelper(f)}", "main", .{ .calls = 2 });
    try expectSource("let main: (f: () -> int, flag: bool) = {@println(f())\nif flag {main(f, false)}}", "main", .{ .calls = 2, .unresolved = true });
}
