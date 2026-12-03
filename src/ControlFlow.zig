//! Instruction successors for structurally verified IR. `body.instructions.len`
//! is the exit sentinel, not an instruction. Outer regions are refined by their
//! nested regions before terminal instructions override continuing edges.
const std = @import("std");
const Ir = @import("Ir.zig");

pub fn build(allocator: std.mem.Allocator, body: Ir.Body) Ir.VerifyError![][2]usize {
    const n = body.instructions.len;
    const edges = try allocator.alloc([2]usize, n);
    errdefer allocator.free(edges);
    for (edges, 0..) |*edge, i| edge.* = .{ i + 1, n };
    var end = n;
    while (end > 0) {
        end -= 1;
        switch (body.instructions[end].op) {
            .branch => |b| {
                edges[b.then_start - 1] = .{ if (b.then_start < b.else_start) b.then_start else end, b.else_start };
                if (b.then_start < b.else_start) edges[b.else_start - 1] = .{ end, n };
            },
            .short_circuit => |s| edges[s.rhs_start - 1] = .{ s.rhs_start, end },
            .loop => |l| {
                const control_end = l.else_start orelse end;
                edges[l.body_start - 1] = .{ l.body_start, if (l.unconditional) n else control_end };
                edges[(l.continuation_start orelse control_end) - 1] = .{ l.continuation_start orelse l.condition_start, n };
                if (l.continuation_start != null) edges[control_end - 1] = .{ l.condition_start, n };
            },
            else => {},
        }
    }
    for (body.instructions, 0..) |instruction, i| {
        switch (instruction.op) {
            .return_value, .panic => edges[i] = .{ n, n },
            .call => |call| if (call.noreturn) {
                edges[i] = .{ n, n };
            },
            .loop_break, .loop_continue => {
                const owner = Ir.enclosingLoop(body, i) orelse return error.InvalidRegion;
                const loop = body.instructions[owner].op.loop;
                edges[i] = .{ if (instruction.op == .loop_break) owner else if (i < loop.body_start or (loop.continuation_start != null and i >= loop.continuation_start.?)) loop.condition_start else loop.continuation_start orelse loop.condition_start, n };
            },
            .branch => |branch| if (branch.returns) {
                edges[i] = .{ n, n };
            },
            .loop => |loop| if (loop.returns) {
                edges[i] = .{ n, n };
            },
            // Assertion failure exits; success keeps region-specific successors.
            else => {},
        }
    }
    return edges;
}
