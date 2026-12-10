//! Place initialization and move proof over the shared instruction CFG.
//! Accesses are supplied in evaluation order by lowering; this pass does not
//! infer consumption from ordinary IR reads or prove borrow/capture lifetimes.
const std = @import("std");
const Ir = @import("Ir.zig");
const Ownership = @import("Ownership.zig");
const ControlFlow = @import("ControlFlow.zig");
const ViewFlow = @import("ViewFlow.zig");
const ClosureFlow = @import("ClosureFlow.zig");
const OwnedIteration = @import("OwnedIteration.zig");
const BorrowCheck = @import("BorrowCheck.zig");
const CallbackRequirements = @import("CallbackRequirements.zig");
const TestAllocations = @import("TestAllocations.zig");
const Module = @import("Module.zig");
const Lowering = @import("Lowering.zig");

pub const ProducerError = Ir.VerifyError || error{ UnsupportedOwnershipOperation, UnclonableClosure, InvalidClosureOwnership, IncompatibleCallback, EscapingBorrowedCapture };

pub const Projection = struct { parent: usize, field: u32 };

pub const Place = struct {
    ty: Ir.TypeId,
    span: Ir.Span,
    initialized: bool = false,
    /// Capture-aware value flow must resolve callable-dependent ownership.
    resolved: ?Ownership.Transfer = null,
    /// Canonical struct field; parents precede children and siblings are unique.
    projection: ?Projection = null,
    /// Program-owned storage can be read/replaced, but never moved out.
    global: ?Ir.GlobalId = null,
};
pub const AccessKind = enum {
    read,
    mutate,
    consume,
    initialize,
    /// Kill a retained snapshot even when an earlier replacement already killed it.
    invalidate,
    /// Navigate a live aggregate without reading its possibly moved fields.
    address,
};
pub const ConflictKind = enum { uninitialized, use_after_move, borrowed, move_from_global };
pub const ViewLoan = struct { origin: Ir.ValueId, owner: usize };
pub const ClosureLoan = struct { origin: Ir.ValueId, owner: usize, mutable: bool = false };
/// Local reference reservations and traversal capabilities share owner freezing.
pub const ReferenceLoan = struct { origin: Ir.ValueId, owner: usize };

pub fn traversalOwner(body: Ir.Body, source: Ir.ValueId) ?Ir.ValueId {
    var current = source;
    var remaining = body.instructions.len;
    while (remaining > 0) : (remaining -= 1) {
        switch (body.instructions[@backingInt(current)].op) {
            .array_readonly => |base| current = base,
            .local_load => |slot| return if (body.instructions[@backingInt(slot)].op == .local_slot) slot else null,
            else => return null,
        }
    }
    return null;
}
/// Resolve only stable local whole-pointee references, including struct fields.
/// Rebinding requires a program-point alias proof and is outside temporary moves.
pub fn localMoveTarget(body: Ir.Body, value: Ir.ValueId) ?LocalTarget {
    return localTarget(body, value, true, null);
}

const LocalTarget = struct { start: Ir.ValueId, reservation: Ir.ValueId, owner: Ir.ValueId };

/// Ordinary stores may use a proven local or global target after rebinding.
/// This does not authorize temporary move-out or indexed/snapshot targets.
pub fn referenceWriteTarget(body: Ir.Body, value: Ir.ValueId, starts: ?[]const ?Ir.ValueId) ?LocalTarget {
    const target = localTarget(body, value, false, starts) orelse return null;
    const selected = body.instructions[@backingInt(target.start)].op.borrow_start;
    if (!selected.mutable or selected.index != null or selected.array_snapshot != null or selected.iteration != null) return null;
    return target;
}

// Non-consuming clones may resolve straight-line reference loads at their exact
// definition point. Temporary moves still require a stable whole mutable pointee.
fn localTarget(body: Ir.Body, value: Ir.ValueId, moving: bool, starts: ?[]const ?Ir.ValueId) ?LocalTarget {
    var rebound = false;
    var regions = false;
    for (body.instructions) |instruction| switch (instruction.op) {
        .reference_rebind => rebound = true,
        .branch, .loop, .short_circuit, .loop_break, .loop_continue => regions = true,
        else => {},
    };
    if (rebound and (moving or (regions and starts == null))) return null;
    var current = value;
    var remaining = body.instructions.len;
    while (remaining > 0) : (remaining -= 1) {
        const index = @backingInt(current);
        if (index >= body.instructions.len) return null;
        switch (body.instructions[index].op) {
            .reference_load => |slot| {
                if (starts) |resolved| {
                    current = resolved[index] orelse return null;
                    continue;
                }
                const definition = body.instructions[@backingInt(slot)].op;
                if (definition != .reference_slot) return null;
                current = definition.reference_slot;
                // Loaded SSA capabilities retain their old target after a later
                // slot rebind; do not resolve using the eventual slot contents.
                for (body.instructions[0..index]) |instruction| {
                    if (instruction.op == .reference_rebind and instruction.op.reference_rebind.slot == slot)
                        current = instruction.op.reference_rebind.borrow;
                }
            },
            .reference_slot => |source| {
                // A raw slot has no load point at which to select its contents.
                for (body.instructions) |instruction| {
                    if (instruction.op == .reference_rebind and instruction.op.reference_rebind.slot == current) return null;
                }
                current = source;
            },
            .borrow_start => |borrow| {
                if (moving and (!borrow.mutable or borrow.index != null or borrow.array_snapshot != null)) return null;
                if (borrow.iteration != null and (moving or borrow.array_snapshot != null)) return null;
                const reservation = body.instructions[@backingInt(borrow.reservation)].op;
                if (reservation != .borrow_reserve) return null;
                const owner = reservation.borrow_reserve;
                if (body.instructions[@backingInt(owner)].op != .local_slot and (moving or body.instructions[@backingInt(owner)].op != .global_slot)) return null;
                return .{ .start = current, .reservation = borrow.reservation, .owner = owner };
            },
            else => return null,
        }
    }
    return null;
}

pub const Access = struct {
    at: Ir.ValueId,
    place: usize,
    kind: AccessKind,
    /// Execute after ordinary instruction events, only on this CFG successor.
    successor: ?usize = null,
};
pub const Conflict = struct {
    place: usize,
    kind: ConflictKind,
    access: Ir.Span,
    origin: Ir.Span,
};

/// Opt-in whole-place access producer. Owned merges transfer selected yields
/// on their incoming edges. Known compatible callable values carry capture-aware
/// ownership. Indexed/union transfers and unresolved borrows/callable flows reject.
/// The caller must structurally verify the body first. This does not enable the
/// new source semantics or replace the separate borrow proof.
pub const AccessProducer = struct {
    allocator: std.mem.Allocator,
    places: std.ArrayList(Place) = .empty,
    accesses: std.ArrayList(Access) = .empty,
    /// A load names its storage place, not a new independent owner.
    values: []?usize,
    /// Indexing may borrow non-copyable elements, but never move them out.
    projected: std.ArrayList(ValueProjection) = .empty,
    fields: std.AutoHashMapUnmanaged(Projection, usize) = .empty,
    globals: std.AutoHashMapUnmanaged(Ir.GlobalId, usize) = .empty,
    snapshots: std.ArrayList(?usize) = .empty,
    retained: std.ArrayList(struct { token: usize, root: usize }) = .empty,
    capture_places: std.ArrayList(?usize) = .empty,
    callables: std.AutoHashMapUnmanaged(usize, KnownCallable) = .empty,
    element_callables: std.AutoHashMapUnmanaged(usize, ElementCallable) = .empty,
    projected_callables: std.AutoHashMapUnmanaged(Ir.ValueId, KnownCallable) = .empty,
    clone_policies: std.AutoHashMapUnmanaged(usize, ClonePolicy) = .empty,
    view_loans: std.ArrayList(ViewLoan) = .empty,
    reference_loans: std.ArrayList(ReferenceLoan) = .empty,
    contracts: ?CallbackRequirements = null,
    returned_callables: bool = false,
    owned_iteration: bool = false,
    closure_loans: std.ArrayList(ClosureLoan) = .empty,

    const ValueProjection = enum { none, indexed, other };

    const ClonePolicy = enum {
        allowed,
        forbidden,
        unresolved,

        fn merge(a: ClonePolicy, b: ClonePolicy) ClonePolicy {
            if (a == .forbidden or b == .forbidden) return .forbidden;
            if (a == .unresolved or b == .unresolved) return .unresolved;
            return .allowed;
        }
    };

    const KnownCallable = struct {
        transfer: Ownership.Transfer,
        one_shot: bool = false,
        cloneable: bool = true,
        target: ?Ir.FunctionId = null,
        // Callable-bearing results cannot use an arbitrary representative factory.
        returns_callable: bool = false,
        borrowed: bool = false,
        exclusive: bool = false,
    };

    const ElementCallable = union(enum) { empty, known: KnownCallable, unknown };
    const ElementResult = struct { elements: ElementCallable, clone: ClonePolicy };
    const CaptureFact = union(enum) {
        callable: KnownCallable,
        elements: KnownCallable,
        // Only used synchronously while constructing the nested capture summary.
        record_values: struct { producer: *const AccessProducer, place: usize },
    };

    fn functionElement(ir: *const Ir, ty: Ir.TypeId) ?Ir.TypeId {
        const child = switch (ir.getType(ty).?) {
            .array => |array| array.child,
            .array_view => |child| child,
            else => return null,
        };
        return if (ir.getType(child).? == .function) child else null;
    }

    fn elementCallable(self: *const AccessProducer, ir: *const Ir, value: Ir.ValueId) ElementCallable {
        const place = self.values[@backingInt(value)] orelse return .unknown;
        if (functionElement(ir, self.places.items[place].ty) == null) return .unknown;
        return self.element_callables.get(place) orelse .unknown;
    }

    fn mergeElements(self: *const AccessProducer, a: ElementCallable, b: ElementCallable) ElementCallable {
        if (a == .unknown or b == .unknown) return .unknown;
        if (a == .empty) return b;
        if (b == .empty) return a;
        return .{ .known = self.commonCallablePolicy(a.known, b.known) orelse return .unknown };
    }

    fn commonCallablePolicy(self: *const AccessProducer, a: KnownCallable, b: KnownCallable) ?KnownCallable {
        if (!self.compatibleCallableTargets(a, b)) return null;
        if ((a.transfer != .copy and a.transfer != .move) or (b.transfer != .copy and b.transfer != .move)) return null;
        return .{
            .transfer = if (a.transfer == .move or b.transfer == .move) .move else .copy,
            .one_shot = a.one_shot or b.one_shot,
            .cloneable = a.cloneable and b.cloneable,
            .target = a.target,
            .returns_callable = a.returns_callable,
            .borrowed = a.borrowed or b.borrowed,
            .exclusive = a.exclusive or b.exclusive,
        };
    }

    fn validateElements(self: *const AccessProducer, target: usize, incoming: ElementCallable) !void {
        const before = self.element_callables.get(target) orelse return;
        if (before == .known and incoming != .empty) {
            if (incoming != .known) return error.UnresolvedOwnership;
            const combined = self.commonCallablePolicy(before.known, incoming.known) orelse return error.UnresolvedOwnership;
            // Writes may fit the established bound, never weaken an earlier
            // invocation/copy/clone promise through a branch or loop backedge.
            if (!self.sameCallablePolicy(before.known, combined)) return error.UnresolvedOwnership;
        }
    }

    fn invalidateEmptyElements(self: *AccessProducer, target: usize, incoming: ElementCallable) !void {
        if (incoming == .empty) return;
        // Never learn capabilities from a lexical last write. Whole-record
        // replacement must also invalidate empty facts in nested array fields.
        var entries = self.element_callables.iterator();
        while (entries.next()) |entry| {
            if (entry.value_ptr.* == .empty and placeContains(self.places.items, target, entry.key_ptr.*)) entry.value_ptr.* = .unknown;
        }
    }

    fn hasElementFacts(self: *const AccessProducer, owner: usize) bool {
        var entries = self.element_callables.iterator();
        while (entries.next()) |entry| {
            if (entry.value_ptr.* != .unknown and placeContains(self.places.items, owner, entry.key_ptr.*)) return true;
        }
        return false;
    }

    fn sameCallablePolicy(self: *const AccessProducer, a: KnownCallable, b: KnownCallable) bool {
        if (a.transfer != b.transfer or a.one_shot != b.one_shot or a.cloneable != b.cloneable or a.returns_callable != b.returns_callable or a.borrowed != b.borrowed or a.exclusive != b.exclusive) return false;
        return self.compatibleCallableTargets(a, b);
    }

    fn compatibleCallableTargets(self: *const AccessProducer, a: KnownCallable, b: KnownCallable) bool {
        if (a.returns_callable != b.returns_callable) return false;
        if (a.target == b.target) return true;
        // A representative target cannot stand in for factories whose returned
        // environments may have different ownership or callability policies.
        if (a.returns_callable) return false;
        if (self.contracts) |*contracts| {
            return contracts.compatible(a.target orelse return false, b.target orelse return false);
        }
        return true;
    }

    fn validateProjectedCall(body: Ir.Body, edges: []const [2]usize, value: Ir.ValueId, at: Ir.ValueId) !void {
        const start = @backingInt(value);
        const end = @backingInt(at);
        if (start >= end) return error.UnsupportedOwnershipOperation;
        // The indexed environment is borrowed, not detached from its element.
        // Until that loan has general value-flow tracking, only an inert interval
        // may separate selection from invocation.
        for (start..end) |i| {
            if (edges[i][0] != i + 1 or edges[i][1] != body.instructions.len) return error.UnsupportedOwnershipOperation;
            if (i == start) continue;
            switch (body.instructions[i].op) {
                .constant, .local_load, .field_read, .array_readonly, .binary, .unary => {},
                else => return error.UnsupportedOwnershipOperation,
            }
        }
        var uses: usize = @intFromBool(body.result == value);
        for (body.instructions) |instruction| uses += valueUses(instruction.op, value);
        if (uses != 1) return error.UnsupportedOwnershipOperation;
    }

    fn callable(self: *const AccessProducer, value: Ir.ValueId) !KnownCallable {
        if (self.projected_callables.get(value)) |facts| return facts;
        const place = self.values[@backingInt(value)] orelse return error.UnresolvedOwnership;
        return self.callables.get(place) orelse error.UnresolvedOwnership;
    }

    fn hasBorrowedCallable(self: *const AccessProducer, ir: *const Ir, place: usize, depth: usize) ProducerError!bool {
        if (depth > Ir.max_record_depth) return error.RecordNestingLimit;
        if (self.callables.get(place)) |facts| return facts.borrowed;
        const ty = ir.getType(self.places.items[place].ty).?;
        if (ty != .record or ty.record.tagged) return false;
        for (ty.record.fields, 0..) |_, index| {
            if (self.fields.get(.{ .parent = place, .field = @intCast(index) })) |field| {
                if (try self.hasBorrowedCallable(ir, field, depth + 1)) return true;
            }
        }
        return false;
    }

    fn requireOwnedCallableStorage(self: *const AccessProducer, ir: *const Ir, value: Ir.ValueId, body: Ir.Body) ProducerError!void {
        _ = body;
        const place = self.values[@backingInt(value)] orelse return error.UnsupportedOwnershipOperation;
        if (try self.hasBorrowedCallable(ir, place, 0)) return error.UnsupportedOwnershipOperation;
    }

    fn clonePolicy(self: *const AccessProducer, ownership: *const Ownership, value: Ir.ValueId) ClonePolicy {
        const place = self.values[@backingInt(value)] orelse return .unresolved;
        return self.clonePolicyForPlace(ownership, place);
    }

    fn clonePolicyForPlace(self: *const AccessProducer, ownership: *const Ownership, place: usize) ClonePolicy {
        if (!ownership.get(self.places.items[place].ty).clone_callables) return .allowed;
        if (self.callables.get(place)) |facts| return if (facts.cloneable) .allowed else .forbidden;
        if (self.clone_policies.get(place)) |policy| return policy;
        // A proven-safe whole value also proves its ordinary fields safe. A
        // forbidden whole value says nothing precise about one selected field.
        if (self.clone_policies.get(self.rootPlace(place))) |policy| {
            if (policy == .allowed) return .allowed;
        }
        return .unresolved;
    }

    fn validateCloneWrite(self: *const AccessProducer, ownership: *const Ownership, target: usize, value: Ir.ValueId) !void {
        const root = self.rootPlace(target);
        if ((self.clone_policies.get(root) == .allowed or self.clone_policies.get(target) == .allowed) and self.clonePolicy(ownership, value) != .allowed)
            return error.UnresolvedOwnership;
    }

    fn transferForPlace(self: *const AccessProducer, ownership: *const Ownership, place: usize) !Ownership.Transfer {
        const transfer = self.places.items[place].resolved orelse ownership.get(self.places.items[place].ty).transfer();
        if (transfer == .unresolved or transfer == .value_dependent) return error.UnresolvedOwnership;
        return transfer;
    }

    fn seedFacts(self: *AccessProducer, ir: *const Ir, ownership: *const Ownership, source: usize, target: usize, depth: usize) ProducerError!void {
        return self.seedFactsFrom(ir, ownership, self, source, target, depth);
    }

    fn seedFactsFrom(self: *AccessProducer, ir: *const Ir, ownership: *const Ownership, origin: *const AccessProducer, source: usize, target: usize, depth: usize) ProducerError!void {
        if (depth > Ir.max_record_depth) return error.RecordNestingLimit;
        // A projected array/union read can retain a broader owner identity.
        // Its cloning guarantee is usable, but its layout is not this value's.
        if (functionElement(ir, self.places.items[target].ty)) |child| {
            if (functionElement(ir, origin.places.items[source].ty) == child) {
                const facts = origin.element_callables.get(source) orelse .unknown;
                // Literal emptiness is not a storage invariant across CFG
                // backedges, replacement, or appending through another handle.
                try self.element_callables.put(self.allocator, target, if (facts == .empty) .unknown else facts);
            }
        }
        if (origin.places.items[source].ty != self.places.items[target].ty) return;
        self.places.items[target].resolved = origin.places.items[source].resolved;
        if (origin.callables.get(source)) |facts| try self.callables.put(self.allocator, target, facts);
        if (ownership.get(self.places.items[target].ty).clone_callables) {
            try self.clone_policies.put(self.allocator, target, origin.clonePolicyForPlace(ownership, source));
        }
        const ty = ir.getType(origin.places.items[source].ty).?;
        if (ty != .record or ty.record.tagged) return;
        for (ty.record.fields, 0..) |_, i| {
            const field: u32 = @intCast(i);
            const child = origin.fields.get(.{ .parent = source, .field = field }) orelse continue;
            const destination = try self.fieldPlace(ir, target, field, self.places.items[target].span);
            try self.seedFactsFrom(ir, ownership, origin, child, destination, depth + 1);
        }
    }

    fn validateFacts(self: *const AccessProducer, ir: *const Ir, ownership: *const Ownership, source: usize, target: usize, depth: usize) ProducerError!void {
        if (depth > Ir.max_record_depth) return error.RecordNestingLimit;
        const ty = ir.getType(self.places.items[target].ty).?;
        if (ty == .function) {
            const before = self.callables.get(target) orelse return error.UnresolvedOwnership;
            const after = self.callables.get(source) orelse return error.UnresolvedOwnership;
            const combined = self.commonCallablePolicy(before, after) orelse return error.UnresolvedOwnership;
            // Retain the destination's bound across replacement and backedges.
            if (!self.sameCallablePolicy(before, combined)) return error.UnresolvedOwnership;
            return;
        }
        const incoming = try self.transferForPlace(ownership, source);
        const established = try self.transferForPlace(ownership, target);
        if (incoming != established and !(ty == .record and !ty.record.tagged and incoming == .copy and established == .move)) return error.UnresolvedOwnership;
        if (self.clone_policies.get(target) == .allowed and self.clonePolicyForPlace(ownership, source) != .allowed) return error.UnresolvedOwnership;
        if (functionElement(ir, self.places.items[target].ty) != null) {
            try self.validateElements(target, self.element_callables.get(source) orelse .unknown);
        }
        if (ty == .record and !ty.record.tagged) {
            for (ty.record.fields, 0..) |field, i| {
                if (!ownership.get(field.ty).clone_callables) continue;
                const projected: Projection = .{ .parent = target, .field = @intCast(i) };
                const before = self.fields.get(projected) orelse continue;
                const after = self.fields.get(.{ .parent = source, .field = @intCast(i) }) orelse return error.UnresolvedOwnership;
                try self.validateFacts(ir, ownership, after, before, depth + 1);
            }
        }
    }

    fn mergeCallable(self: *const AccessProducer, current: ?KnownCallable, value: Ir.ValueId) !KnownCallable {
        const incoming = try self.callable(value);
        if (current) |previous| return self.commonCallablePolicy(previous, incoming) orelse error.UnresolvedOwnership;
        return incoming;
    }

    fn mergeResultFacts(self: *AccessProducer, ir: *const Ir, ownership: *const Ownership, source: usize, target: usize, depth: usize) ProducerError!void {
        if (depth > Ir.max_record_depth) return error.RecordNestingLimit;
        const ty = self.places.items[target].ty;
        if (self.places.items[source].ty != ty) return error.UnresolvedOwnership;
        const before = try self.transferForPlace(ownership, target);
        const incoming = try self.transferForPlace(ownership, source);
        const clone = ClonePolicy.merge(self.clonePolicyForPlace(ownership, target), self.clonePolicyForPlace(ownership, source));
        if (ir.getType(ty).? == .function) {
            const previous = self.callables.get(target) orelse return error.UnresolvedOwnership;
            const next = self.callables.get(source) orelse return error.UnresolvedOwnership;
            const joined = self.commonCallablePolicy(previous, next) orelse return error.UnresolvedOwnership;
            try self.callables.put(self.allocator, target, joined);
        }
        if (functionElement(ir, ty) != null) {
            const joined = self.mergeElements(self.element_callables.get(target) orelse .unknown, self.element_callables.get(source) orelse .unknown);
            try self.element_callables.put(self.allocator, target, joined);
        }
        const layout = ir.getType(ty).?;
        if (layout == .record and !layout.record.tagged) {
            for (layout.record.fields, 0..) |field, index| {
                if (!ownership.get(field.ty).clone_callables) continue;
                const target_field = try self.fieldPlace(ir, target, @intCast(index), self.places.items[target].span);
                const source_field = try self.fieldPlace(ir, source, @intCast(index), self.places.items[source].span);
                try self.mergeResultFacts(ir, ownership, source_field, target_field, depth + 1);
            }
        }
        self.places.items[target].resolved = if (before == .move or incoming == .move) .move else .copy;
        if (ownership.get(ty).clone_callables) try self.clone_policies.put(self.allocator, target, clone);
    }

    fn mergeRecordResult(self: *AccessProducer, ir: *const Ir, ownership: *const Ownership, current: ?usize, value: Ir.ValueId, span: Ir.Span) ProducerError!usize {
        try self.requireWholeValue(value);
        const source = self.values[@backingInt(value)] orelse return error.UnsupportedOwnershipOperation;
        if (try self.hasBorrowedCallable(ir, source, 0)) return error.UnsupportedOwnershipOperation;
        if (current) |target| {
            try self.mergeResultFacts(ir, ownership, source, target, 0);
            return target;
        }
        const place = self.places.items.len;
        try self.places.append(self.allocator, .{ .ty = self.places.items[source].ty, .span = span, .resolved = try self.transferForPlace(ownership, source) });
        try self.seedFacts(ir, ownership, source, place, 0);
        return place;
    }

    pub fn deinit(self: *AccessProducer) void {
        self.places.deinit(self.allocator);
        self.accesses.deinit(self.allocator);
        self.projected.deinit(self.allocator);
        self.fields.deinit(self.allocator);
        self.globals.deinit(self.allocator);
        self.snapshots.deinit(self.allocator);
        self.retained.deinit(self.allocator);
        self.capture_places.deinit(self.allocator);
        self.callables.deinit(self.allocator);
        self.element_callables.deinit(self.allocator);
        self.projected_callables.deinit(self.allocator);
        self.clone_policies.deinit(self.allocator);
        self.view_loans.deinit(self.allocator);
        self.reference_loans.deinit(self.allocator);
        self.closure_loans.deinit(self.allocator);
        if (self.contracts) |*contracts| contracts.deinit();
        self.allocator.free(self.values);
        self.* = undefined;
    }

    fn event(self: *AccessProducer, at: Ir.ValueId, place: usize, kind: AccessKind) !void {
        try self.accesses.append(self.allocator, .{ .at = at, .place = place, .kind = kind });
    }

    fn readSnapshot(self: *AccessProducer, at: Ir.ValueId, value: Ir.ValueId) !void {
        if (self.snapshots.items[@backingInt(value)]) |snapshot| try self.event(at, snapshot, .read);
    }

    fn rootPlace(self: *const AccessProducer, place: usize) usize {
        var root = place;
        while (self.places.items[root].projection) |projection| root = projection.parent;
        return root;
    }

    fn invalidateSnapshots(self: *AccessProducer, at: Ir.ValueId, place: usize) !void {
        const root = self.rootPlace(place);
        for (self.retained.items) |snapshot| {
            if (snapshot.root == root) try self.event(at, snapshot.token, .invalidate);
        }
    }

    fn read(self: *AccessProducer, at: Ir.ValueId, value: Ir.ValueId) !void {
        try self.readSnapshot(at, value);
        const place = self.values[@backingInt(value)] orelse return error.UnsupportedOwnershipOperation;
        try self.event(at, place, .read);
    }

    fn fieldPlace(self: *AccessProducer, ir: *const Ir, parent: usize, field: u32, span: Ir.Span) !usize {
        const projection: Projection = .{ .parent = parent, .field = field };
        if (self.fields.get(projection)) |place| return place;
        const ty = ir.getType(self.places.items[parent].ty) orelse return error.UnsupportedOwnershipOperation;
        if (ty != .record or ty.record.tagged or field >= ty.record.fields.len) return error.UnsupportedOwnershipOperation;
        const place = self.places.items.len;
        try self.places.append(self.allocator, .{ .ty = ty.record.fields[field].ty, .span = span, .projection = projection });
        try self.fields.put(self.allocator, projection, place);
        return place;
    }

    fn requireWholeValue(self: *const AccessProducer, value: Ir.ValueId) !void {
        switch (self.projected.items[@backingInt(value)]) {
            .none => {},
            .indexed => return error.MoveFromIndex,
            .other => return error.UnsupportedOwnershipOperation,
        }
    }

    fn project(self: *AccessProducer, ownership: *const Ownership, at: Ir.ValueId, ty: Ir.TypeId, base: Ir.ValueId, kind: ValueProjection) !bool {
        try self.read(at, base);
        switch (ownership.get(ty).transfer()) {
            .copy => return false,
            .move => {
                self.values[@backingInt(at)] = self.values[@backingInt(base)];
                self.projected.items[@backingInt(at)] = if (kind == .indexed or self.projected.items[@backingInt(base)] == .indexed) .indexed else .other;
                self.snapshots.items[@backingInt(at)] = self.snapshots.items[@backingInt(base)];
                return true;
            },
            .value_dependent, .unresolved => return error.UnresolvedOwnership,
        }
    }

    fn consume(self: *AccessProducer, value: Ir.ValueId) !void {
        try self.requireWholeValue(value);
        try self.readSnapshot(value, value);
        const place = self.values[@backingInt(value)] orelse return error.UnsupportedOwnershipOperation;
        // Charge the transfer when this operand was evaluated, not at the later
        // call/store/constructor, which may follow other side-effecting operands.
        try self.event(value, place, .consume);
    }

    fn yieldEdges(self: *AccessProducer, body: Ir.Body, edges: []const [2]usize, value: Ir.ValueId, start: usize, end: usize, merge: usize) !void {
        if (Ir.terminates(body, value)) return;
        try self.requireWholeValue(value);
        const place = self.values[@backingInt(value)] orelse return error.UnsupportedOwnershipOperation;
        // Empty arms/exhaustion transfer on the edge that skips their region.
        for ((if (start == end) start - 1 else start)..end) |i| {
            for (edges[i]) |successor| {
                if (successor != merge) continue;
                if (self.snapshots.items[@backingInt(value)]) |snapshot| {
                    try self.accesses.append(self.allocator, .{
                        .at = @fromBackingInt(@intCast(i)),
                        .place = snapshot,
                        .kind = .read,
                        .successor = merge,
                    });
                }
                try self.accesses.append(self.allocator, .{
                    .at = @fromBackingInt(@intCast(i)),
                    .place = place,
                    .kind = .consume,
                    .successor = merge,
                });
                break;
            }
        }
    }

    pub fn init(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, body: Ir.Body) !AccessProducer {
        return initInner(allocator, ir, ownership, body, null, false);
    }

    pub fn initFunction(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, id: Ir.FunctionId) !AccessProducer {
        const function = ir.getFunction(id) orelse return error.InvalidFunctionId;
        return initInner(allocator, ir, ownership, function.body orelse return error.MissingFunctionBody, id, false);
    }

    // Count exact descriptor occurrences, including nested operands and yields.
    // Ignoring an unfamiliar operation here could promote a borrowed alias into
    // an owner when that operation gains an operand.
    fn valueUses(value: anytype, target: Ir.ValueId) usize {
        const T = @TypeOf(value);
        if (T == Ir.ValueId) return @intFromBool(value == target);
        switch (@typeInfo(T)) {
            .@"struct" => |info| {
                var count: usize = 0;
                inline for (info.field_names) |name| count += valueUses(@field(value, name), target);
                return count;
            },
            .@"union" => return switch (value) {
                inline else => |payload| valueUses(payload, target),
            },
            .optional => return if (value) |payload| valueUses(payload, target) else 0,
            .pointer => |info| {
                if (info.size != .slice or info.child == u8) return 0;
                var count: usize = 0;
                for (value) |item| count += valueUses(item, target);
                return count;
            },
            else => return 0,
        }
    }

    fn projectedLoadPlace(self: *AccessProducer, ir: *const Ir, body: Ir.Body, value: Ir.ValueId, root: usize) ProducerError!usize {
        var current = value;
        var place = root;
        while (@backingInt(current) + 1 < body.instructions.len) {
            const next = @backingInt(current) + 1;
            const operation = body.instructions[next].op;
            if (operation != .field_read or operation.field_read.base != current) break;
            var uses: usize = @intFromBool(body.result == current);
            for (body.instructions) |instruction| uses += valueUses(instruction.op, current);
            if (uses != 1) break;
            place = try self.fieldPlace(ir, place, operation.field_read.index, body.instructions[next].span);
            current = @fromBackingInt(@intCast(next));
        }
        return place;
    }

    fn directBorrowRead(body: Ir.Body, index: usize) bool {
        if (index + 1 >= body.instructions.len) return false;
        return switch (body.instructions[index + 1].op) {
            .array_clone, .value_clone, .array_len => |value| @backingInt(value) == index,
            else => false,
        };
    }

    // A snapshot descriptor can outlive replacement of its reserved slot. Until
    // program-point alias facts exist, only inert transport/reads may separate
    // capture/reservation from an indexed borrowed read in one single-entry block.
    // borrowRoot structurally proves that a snapshot is the exact reserved
    // slot's local_load, immediately preceding reservation (not an alias).
    fn validateIndexedRead(body: Ir.Body, edges: []const [2]usize, local: LocalTarget, read_index: usize) ProducerError!void {
        const borrow = body.instructions[@backingInt(local.start)].op.borrow_start;
        if (borrow.index == null) return;
        if (borrow.iteration) |loan| {
            // Structural iteration provenance ties this element to the exact
            // traversal slot; its live capability freezes that owner's storage.
            if (try Ir.iterationLoan(body, local.start, read_index) != loan or
                traversalOwner(body, body.instructions[@backingInt(loan)].op.array_loan.array) != local.owner)
                return error.UnsupportedOwnershipOperation;
            return;
        }
        const begin = @backingInt(borrow.array_snapshot orelse local.reservation);
        // Every entry must refresh the snapshot/reservation. No path may skip
        // capture, cross a region edge, or reuse the descriptor on a backedge.
        for (begin..read_index) |i| {
            if (edges[i][0] != i + 1 or edges[i][1] != body.instructions.len) return error.UnsupportedOwnershipOperation;
        }
        for (edges, 0..) |successors, predecessor| {
            for (successors) |next| {
                if (next > begin and next <= read_index and predecessor != next - 1) return error.UnsupportedOwnershipOperation;
            }
        }
        for (body.instructions[begin..read_index]) |instruction| switch (instruction.op) {
            .constant,
            .local_load,
            .local_slot,
            .borrow_reserve,
            .borrow_start,
            .borrow_read,
            .reference_slot,
            .reference_load,
            .array_literal,
            .array_clone,
            .value_clone,
            .array_len,
            => {},
            // print can invoke backend formatting hooks without an IR call.
            // Even writes through another descriptor may alias the snapshot.
            else => return error.UnsupportedOwnershipOperation,
        };
    }

    const BorrowReadUses = struct { count: usize, observed: bool, length: bool = false };

    /// User classification alone never grants borrowed-read permission.
    pub fn borrowReadUses(body: Ir.Body, index: usize) BorrowReadUses {
        const value: Ir.ValueId = @fromBackingInt(@intCast(index));
        var result: BorrowReadUses = .{ .count = @intFromBool(body.result == value), .observed = false };
        for (body.instructions) |user| {
            result.count += valueUses(user.op, value);
            switch (user.op) {
                .array_clone, .value_clone => |operand| result.observed = result.observed or operand == value,
                .array_len => |operand| if (operand == value) {
                    result.observed = true;
                    result.length = true;
                },
                else => {},
            }
        }
        return result;
    }

    fn validateBorrowReads(body: Ir.Body, ownership: *const Ownership) ProducerError!void {
        for (body.instructions, 0..) |instruction, i| {
            if (instruction.op != .borrow_read or ownership.get(instruction.ty).transfer() == .copy) continue;
            const uses = borrowReadUses(body, i);
            if (uses.observed and (!directBorrowRead(body, i) or uses.count != 1)) return error.UnsupportedOwnershipOperation;
        }
    }

    // A hole may cross only inert transport within one single-entry linear
    // interval. Region layout alone is not execution order: incoming edges must
    // not bypass the move, and outgoing edges must not skip its restoration.
    fn validateTemporaryMoves(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, body: Ir.Body, edges: []const [2]usize, starts: ?[]const ?Ir.ValueId) ProducerError!void {
        var borrowed_owned_values = false;
        var temporary_moves = false;
        for (body.instructions, 0..) |instruction, i| {
            if (instruction.op == .borrow_read and ownership.get(instruction.ty).transfer() != .copy) {
                borrowed_owned_values = true;
                if (!directBorrowRead(body, i)) temporary_moves = true;
            }
        }
        if (!borrowed_owned_values and !temporary_moves) return;

        for (body.instructions) |instruction| switch (instruction.op) {
            // Captured/global storage may alias the incoming pointee while a
            // temporary move leaves a hole. Adjacent clones never leave a hole.
            .capture_value,
            .capture_cell,
            .closure_init,
            .global_slot,
            .reference_argument,
            => if (temporary_moves) return error.UnsupportedOwnershipOperation,

            else => {},
        };
        // checkReferences retains argument loans through calls and rejects
        // overlapping mutable targets. Distinct formal origins therefore name
        // disjoint pointees, provided the caller runs the separate borrow proof.
        // Structural verification permits only one materialization per formal.
        const holes = try allocator.alloc(bool, body.instructions.len);
        defer allocator.free(holes);
        @memset(holes, false);
        const linear_entries = if (temporary_moves) entries: {
            const entries = try allocator.alloc(bool, body.instructions.len);
            @memset(entries, true);
            for (edges, 0..) |successors, predecessor| {
                for (successors) |next| {
                    if (next < entries.len and (next != predecessor + 1 or successors[1] != entries.len)) entries[next] = false;
                }
            }
            break :entries entries;
        } else null;
        defer if (linear_entries) |entries| allocator.free(entries);
        var hole_count: usize = 0;
        for (body.instructions, 0..) |instruction, i| {
            if (hole_count != 0 and (i == 0 or !linear_entries.?[i] or edges[i - 1][0] != i or edges[i - 1][1] != body.instructions.len)) return error.UnsupportedOwnershipOperation;
            switch (instruction.op) {
                .borrow_read => |borrow| {
                    if (directBorrowRead(body, i) and ownership.get(instruction.ty).transfer() != .copy) {
                        if (hole_count != 0) return error.UnsupportedOwnershipOperation;
                        if (body.instructions[@backingInt(borrow)].op != .reference_parameter) {
                            const local = localTarget(body, borrow, false, starts) orelse return error.UnsupportedOwnershipOperation;
                            try validateIndexedRead(body, edges, local, i);
                            // The parent proves clone safety, not a selected
                            // callable's transfer policy or record layout.
                            if (body.instructions[@backingInt(local.start)].op.borrow_start.index != null and
                                ownership.get(instruction.ty).transfer() != .move) return error.UnresolvedOwnership;
                        }
                        continue;
                    }
                    const moving = ownership.get(instruction.ty).transfer() != .copy;
                    if (!moving and hole_count == 0) continue;
                    const local = localMoveTarget(body, borrow);
                    const target = @backingInt(if (local) |l| l.start else borrow);
                    const op = body.instructions[target].op;
                    if ((op != .reference_parameter and local == null) or holes[target]) return error.UnsupportedOwnershipOperation;
                    const child = instruction.ty;
                    if (local == null and !ir.getType(op.reference_parameter.ty).?.reference.mutable) return error.UnsupportedOwnershipOperation;
                    if (moving) {
                        if (ownership.get(child).transfer() != .move or ownership.get(child).clone_callables)
                            return error.UnsupportedOwnershipOperation;
                        holes[target] = true;
                        hole_count += 1;
                    }
                },
                .borrow_store => |store| {
                    if (hole_count == 0) continue;
                    const local = localMoveTarget(body, store.borrow);
                    const target = @backingInt(if (local) |l| l.start else store.borrow);
                    const op = body.instructions[target].op;
                    if ((op != .reference_parameter and local == null) or store.path.len != 0 or !holes[target])
                        return error.UnsupportedOwnershipOperation;
                    holes[target] = false;
                    hole_count -= 1;
                },
                .local_load, .local_store => {
                    const slot = if (instruction.op == .local_load) instruction.op.local_load else instruction.op.local_store.slot;
                    for (holes, 0..) |hole, target| {
                        if (!hole) continue;
                        if (localMoveTarget(body, @fromBackingInt(@intCast(target)))) |local| {
                            if (slot == local.owner) return error.UnsupportedOwnershipOperation;
                        }
                    }
                },
                .reference_load => {},
                .local_slot, .constant, .parameter, .reference_parameter => {},
                else => if (hole_count != 0) return error.UnsupportedOwnershipOperation,
            }
            if (hole_count != 0 and (i + 1 == body.instructions.len or edges[i][0] != i + 1 or edges[i][1] != body.instructions.len)) return error.UnsupportedOwnershipOperation;
        }
        if (hole_count != 0) return error.UnsupportedOwnershipOperation;
    }

    fn referencePlace(self: *AccessProducer, ir: *const Ir, body: Ir.Body, local: LocalTarget, span: Ir.Span) ProducerError!usize {
        var place = self.values[@backingInt(local.owner)] orelse return error.UnsupportedOwnershipOperation;
        for (body.instructions[@backingInt(local.start)].op.borrow_start.path) |field|
            place = try self.fieldPlace(ir, place, field, span);
        return place;
    }

    fn storageEscapes(body: Ir.Body, escaped: []const bool, value: Ir.ValueId) bool {
        var current = value;
        var remaining = body.instructions.len;
        while (remaining > 0) : (remaining -= 1) {
            if (escaped[@backingInt(current)]) return true;
            switch (body.instructions[@backingInt(current)].op) {
                .local_load, .local_slot, .array_readonly => |base| current = base,
                .field_read => |field| current = field.base,
                .array_index => |element| current = element.array,
                .array_set => |store| current = store.array,
                .global_slot, .reference_parameter, .borrow_read => return true,
                else => return false,
            }
        }
        return false;
    }

    fn escapingValues(allocator: std.mem.Allocator, ownership: *const Ownership, body: Ir.Body) ProducerError![]bool {
        const escaped = try allocator.alloc(bool, body.instructions.len);
        @memset(escaped, false);
        escaped[@backingInt(body.result)] = true;
        for (body.instructions) |instruction| if (instruction.op == .return_value) {
            if (instruction.op.return_value) |value| escaped[@backingInt(value)] = true;
        };
        var changed = true;
        while (changed) {
            changed = false;
            for (body.instructions, 0..) |instruction, i| {
                const marker = struct {
                    fn mark(values: []bool, value: Ir.ValueId, progress: *bool) void {
                        if (!values[@backingInt(value)]) {
                            values[@backingInt(value)] = true;
                            progress.* = true;
                        }
                    }
                }.mark;
                switch (instruction.op) {
                    .local_store => |store| if (escaped[@backingInt(store.slot)]) {
                        marker(escaped, store.value, &changed);
                    },
                    .field_store => |store| if (escaped[@backingInt(store.slot)]) {
                        marker(escaped, store.value, &changed);
                    },
                    .array_extend => |extend| if (storageEscapes(body, escaped, extend.array)) {
                        marker(escaped, extend.rhs, &changed);
                    },
                    else => {},
                }
                if (!escaped[i] or !ownership.get(instruction.ty).clone_callables) continue;
                switch (instruction.op) {
                    .local_slot, .local_load, .array_readonly, .value_clone, .array_clone => |value| marker(escaped, value, &changed),
                    .record_init, .array_literal => |values| for (values) |value| marker(escaped, value, &changed),
                    .array_append => |append| {
                        marker(escaped, append.lhs, &changed);
                        marker(escaped, append.rhs, &changed);
                    },
                    .closure_init => |closure| for (closure.captures) |value| marker(escaped, value, &changed),
                    .field_read, .union_payload, .union_tag => |field| marker(escaped, field.base, &changed),
                    .array_index => |element| marker(escaped, element.array, &changed),
                    .union_init => |variant| if (variant.payload) |value| marker(escaped, value, &changed),
                    .array_set => |store| {
                        marker(escaped, store.array, &changed);
                        marker(escaped, store.value, &changed);
                    },
                    .branch => |branch| {
                        marker(escaped, branch.then_value, &changed);
                        if (branch.else_value) |value| marker(escaped, value, &changed);
                    },
                    .loop => |loop| {
                        if (loop.else_value) |value| marker(escaped, value, &changed);
                        for (body.instructions[loop.condition_start..i], loop.condition_start..) |candidate, index| {
                            if (candidate.op != .loop_break or Ir.enclosingLoop(body, index) != i) continue;
                            if (candidate.op.loop_break) |value| marker(escaped, value, &changed);
                        }
                    },
                    else => {},
                }
            }
        }
        return escaped;
    }

    fn returnedProducer(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, target: Ir.FunctionId, path: []const Ir.FunctionId) ProducerError!AccessProducer {
        // This is bounded staged interprocedural inference, not recursive
        // polymorphic environment unification.
        if (path.len >= 32) return error.UnresolvedOwnership;
        for (path) |active| if (active == target) return error.UnresolvedOwnership;
        const function = ir.getFunction(target) orelse return error.InvalidFunctionId;
        const body = function.body orelse return error.UnresolvedOwnership;
        try ir.verifyBodyStructure(target, body);
        const nested_path = try allocator.alloc(Ir.FunctionId, path.len + 1);
        defer allocator.free(nested_path);
        @memcpy(nested_path[0..path.len], path);
        nested_path[path.len] = target;
        var producer = try initWithReturns(allocator, ir, ownership, body, target, false, nested_path, &.{});
        errdefer producer.deinit();
        if (try checkWithClosureLoans(allocator, ir, ownership, body, producer.places.items, producer.accesses.items, producer.view_loans.items, producer.reference_loans.items, producer.closure_loans.items) != null)
            return error.InvalidClosureOwnership;
        return producer;
    }

    fn returnedCallable(self: *const AccessProducer, allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, target: Ir.FunctionId, path: []const Ir.FunctionId) ProducerError!KnownCallable {
        var producer = try returnedProducer(allocator, ir, ownership, target, path);
        defer producer.deinit();
        const body = ir.getFunction(target).?.body.?;
        var result: ?KnownCallable = null;
        if (!Ir.terminates(body, body.result) and ir.getType(body.instructions[@backingInt(body.result)].ty).? == .function)
            result = try producer.callable(body.result);
        for (body.instructions) |instruction| {
            if (instruction.op != .return_value) continue;
            const value = instruction.op.return_value orelse continue;
            const incoming = try producer.callable(value);
            result = if (result) |previous| self.commonCallablePolicy(previous, incoming) orelse return error.UnresolvedOwnership else incoming;
        }
        return result orelse error.UnresolvedOwnership;
    }

    fn returnedElements(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, target: Ir.FunctionId, path: []const Ir.FunctionId) ProducerError!ElementResult {
        var producer = try returnedProducer(allocator, ir, ownership, target, path);
        defer producer.deinit();
        const body = ir.getFunction(target).?.body.?;
        var result: ?ElementResult = null;
        if (!Ir.terminates(body, body.result))
            result = .{ .elements = producer.elementCallable(ir, body.result), .clone = producer.clonePolicy(ownership, body.result) };
        for (body.instructions) |instruction| {
            if (instruction.op != .return_value) continue;
            const value = instruction.op.return_value orelse continue;
            const elements = producer.elementCallable(ir, value);
            const clone = producer.clonePolicy(ownership, value);
            result = if (result) |previous| .{ .elements = producer.mergeElements(previous.elements, elements), .clone = ClonePolicy.merge(previous.clone, clone) } else .{ .elements = elements, .clone = clone };
        }
        const summary = result orelse return error.UnresolvedOwnership;
        if (summary.elements == .known and summary.elements.known.borrowed) return error.UnsupportedOwnershipOperation;
        return summary;
    }

    fn returnedRecord(self: *AccessProducer, allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, target: Ir.FunctionId, path: []const Ir.FunctionId, span: Ir.Span) ProducerError!usize {
        var producer = try returnedProducer(allocator, ir, ownership, target, path);
        defer producer.deinit();
        const body = ir.getFunction(target).?.body.?;
        var result: ?usize = null;
        if (!Ir.terminates(body, body.result))
            result = try producer.mergeRecordResult(ir, ownership, result, body.result, span);
        for (body.instructions) |instruction| {
            if (instruction.op != .return_value) continue;
            const value = instruction.op.return_value orelse continue;
            result = try producer.mergeRecordResult(ir, ownership, result, value, span);
        }
        const source = result orelse return error.UnresolvedOwnership;
        const place = self.places.items.len;
        try self.places.append(allocator, .{ .ty = producer.places.items[source].ty, .span = span, .resolved = try producer.transferForPlace(ownership, source) });
        try self.seedFactsFrom(ir, ownership, &producer, source, place, 0);
        return place;
    }

    fn initInner(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, body: Ir.Body, id: ?Ir.FunctionId, summarizing: bool) ProducerError!AccessProducer {
        return initWithReturns(allocator, ir, ownership, body, id, summarizing, &.{}, &.{});
    }

    fn initWithReturns(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, body: Ir.Body, id: ?Ir.FunctionId, summarizing: bool, return_path: []const Ir.FunctionId, capture_facts: []const ?CaptureFact) ProducerError!AccessProducer {
        const edges = try ControlFlow.build(allocator, body);
        defer allocator.free(edges);
        var iteration = try OwnedIteration.init(allocator, ir, body);
        defer iteration.deinit();
        const cursors = try allocator.alloc(usize, iteration.sources.len);
        defer allocator.free(cursors);
        const elements = try allocator.alloc(usize, iteration.sources.len);
        defer allocator.free(elements);
        var rebound = false;
        for (body.instructions) |instruction| {
            if (instruction.op == .reference_rebind) rebound = true;
        }
        const starts = if (rebound) try BorrowCheck.uniqueReferenceStarts(allocator, body, edges) else null;
        defer if (starts) |resolved| allocator.free(resolved);
        try validateBorrowReads(body, ownership);
        try validateTemporaryMoves(allocator, ir, ownership, body, edges, starts);
        const escaping = try escapingValues(allocator, ownership, body);
        defer allocator.free(escaping);
        var self: AccessProducer = .{ .allocator = allocator, .values = try allocator.alloc(?usize, body.instructions.len) };
        errdefer self.deinit();
        @memset(self.values, null);
        self.owned_iteration = iteration.sources.len != 0;
        for (iteration.sources, cursors, elements) |source, *cursor, *element| {
            cursor.* = self.places.items.len;
            const descriptor = body.instructions[@backingInt(source.value)];
            try self.places.append(allocator, .{ .ty = descriptor.ty, .span = descriptor.span });
            element.* = self.places.items.len;
            const selected = body.instructions[@backingInt(source.body_element)];
            try self.places.append(allocator, .{ .ty = selected.ty, .span = selected.span });
        }
        var needs_contracts = false;
        for (ir.functions.items) |function| {
            for (ir.getType(function.ty).?.function.params) |param| {
                if (ir.getType(param).? == .function) needs_contracts = true;
            }
        }
        if (needs_contracts) self.contracts = try CallbackRequirements.init(allocator, ir);
        if (id) |function| {
            try self.capture_places.resize(allocator, ir.getFunction(function).?.captures.len);
            @memset(self.capture_places.items, null);
        }
        try self.projected.resize(allocator, body.instructions.len);
        @memset(self.projected.items, .none);
        try self.snapshots.resize(allocator, body.instructions.len);
        @memset(self.snapshots.items, null);
        // Lexical adjacency must also be execution adjacency: the descriptor
        // cannot survive an edge or be used by a clone that skips its read.
        for (body.instructions, 0..) |instruction, i| {
            if (instruction.op != .borrow_read or ownership.get(instruction.ty).transfer() == .copy or !directBorrowRead(body, i)) continue;
            if (edges[i][0] != i + 1 or edges[i][1] != body.instructions.len) return error.UnsupportedOwnershipOperation;
            for (edges, 0..) |successors, predecessor| {
                if (predecessor != i and (successors[0] == i + 1 or successors[1] == i + 1)) return error.UnsupportedOwnershipOperation;
            }
        }
        for (body.instructions, 0..) |instruction, i| {
            const at: Ir.ValueId = @fromBackingInt(@intCast(i));
            var known_callable: ?KnownCallable = null;
            var known_clone: ?ClonePolicy = null;
            var known_elements: ElementCallable = .unknown;
            var known_transfer: ?Ownership.Transfer = null;
            var known_record: ?usize = null;
            const result_type = ir.getType(instruction.ty).?;
            const record_result = result_type == .record and !result_type.record.tagged and ownership.get(instruction.ty).clone_callables;
            var facts_source: ?usize = null;
            switch (instruction.op) {
                .global_slot => |global| {
                    const storage = ir.getGlobal(global) orelse return error.InvalidGlobalId;
                    if (self.globals.get(global)) |place| {
                        self.values[i] = place;
                    } else {
                        const transfer = ownership.get(storage.ty).transfer();
                        if (transfer == .unresolved or transfer == .value_dependent) return error.UnresolvedOwnership;
                        const place = self.places.items.len;
                        try self.places.append(allocator, .{ .ty = storage.ty, .span = storage.span, .initialized = true, .global = global });
                        try self.globals.put(allocator, global, place);
                        self.values[i] = place;
                    }
                    continue;
                },
                .array_loan => |loan| {
                    if (loan.consuming) {
                        for (iteration.sources, 0..) |source, index| {
                            if (source.loan != at) continue;
                            const policy = self.clonePolicy(ownership, loan.array);
                            try self.clone_policies.put(allocator, cursors[index], policy);
                            try self.clone_policies.put(allocator, elements[index], policy);
                            const facts = self.elementCallable(ir, loan.array);
                            try self.element_callables.put(allocator, cursors[index], facts);
                            if (ir.getType(self.places.items[elements[index]].ty).? == .function) {
                                if (facts != .known) return error.UnresolvedOwnership;
                                self.places.items[elements[index]].resolved = facts.known.transfer;
                                try self.callables.put(allocator, elements[index], facts.known);
                            }
                            try self.consume(loan.array);
                            try self.event(loan.array, cursors[index], .initialize);
                        }
                        continue;
                    }
                    const owner = traversalOwner(body, loan.array) orelse return error.UnsupportedOwnershipOperation;
                    const place = self.values[@backingInt(owner)] orelse return error.UnsupportedOwnershipOperation;
                    try self.read(at, loan.array);
                    if (loan.mutable) try self.event(at, place, .mutate);
                    try self.reference_loans.append(allocator, .{ .origin = at, .owner = place });
                    continue;
                },
                .loan_use => |loan| {
                    var owned = false;
                    for (iteration.sources, 0..) |source, index| {
                        if (source.loan != loan) continue;
                        try self.event(at, cursors[index], .read);
                        owned = true;
                    }
                    if (owned) continue;
                    const owner = traversalOwner(body, body.instructions[@backingInt(loan)].op.array_loan.array) orelse return error.UnsupportedOwnershipOperation;
                    try self.event(at, self.values[@backingInt(owner)].?, .read);
                    continue;
                },
                .borrow_reserve => |owner| {
                    const place = self.values[@backingInt(owner)] orelse return error.UnsupportedOwnershipOperation;
                    if (try self.hasBorrowedCallable(ir, place, 0)) return error.UnsupportedOwnershipOperation;
                    try self.event(at, place, .address);
                    try self.reference_loans.append(allocator, .{ .origin = at, .owner = place });
                    continue;
                },
                .borrow_start => |borrow| {
                    const owner = body.instructions[@backingInt(borrow.reservation)].op.borrow_reserve;
                    var place = self.values[@backingInt(owner)] orelse return error.UnsupportedOwnershipOperation;
                    if (borrow.index) |index| {
                        try self.read(at, index);
                    } else for (borrow.path) |field| {
                        place = try self.fieldPlace(ir, place, field, instruction.span);
                    }
                    try self.event(at, place, if (borrow.mutable) .mutate else .read);
                    if (borrow.array_snapshot) |value| try self.read(at, value);
                    continue;
                },
                .reference_slot, .reference_load, .reference_rebind => continue,
                .reference_argument => |argument| {
                    const child = ir.getType(argument.ty).?.reference.child;
                    if (ownership.get(child).clone_callables and body.instructions[@backingInt(argument.borrow)].op != .reference_parameter) {
                        const target = localTarget(body, argument.borrow, false, starts) orelse return error.UnsupportedOwnershipOperation;
                        var place = self.values[@backingInt(target.owner)].?;
                        const selected = body.instructions[@backingInt(target.start)].op.borrow_start;
                        if (selected.index == null) for (selected.path) |field| {
                            place = try self.fieldPlace(ir, place, field, instruction.span);
                        };
                        // A callee could replace elements without preserving the
                        // policy used by an earlier loop or retained view.
                        if (self.hasElementFacts(place)) return error.UnsupportedOwnershipOperation;
                    }
                    continue;
                },
                .reference_parameter => |parameter| {
                    // The instruction itself is unit; the descriptor owns the
                    // pointee type and permission. Structural verification
                    // requires one materialization per formal.
                    const child = ir.getType(parameter.ty).?.reference.child;
                    const transfer = ownership.get(child).transfer();
                    if (transfer == .unresolved or transfer == .value_dependent) return error.UnresolvedOwnership;
                    const place = self.places.items.len;
                    try self.places.append(allocator, .{ .ty = child, .span = instruction.span, .initialized = true });
                    self.values[i] = place;
                    continue;
                },
                .borrow_read => |borrow| {
                    if (directBorrowRead(body, i) and ownership.get(instruction.ty).transfer() != .copy) {
                        const place = if (body.instructions[@backingInt(borrow)].op == .reference_parameter)
                            self.values[@backingInt(borrow)].?
                        else selected: {
                            const local = localTarget(body, borrow, false, starts).?;
                            const selection = body.instructions[@backingInt(local.start)].op.borrow_start;
                            self.projected.items[i] = if (selection.index != null) .indexed else .none;
                            var target = self.values[@backingInt(local.owner)].?;
                            // Indexed field paths project within an element, not
                            // within the parent array's canonical place tree.
                            if (selection.index == null) for (selection.path) |field| {
                                target = try self.fieldPlace(ir, target, field, instruction.span);
                            };
                            break :selected target;
                        };
                        // This descriptor is not an independent owner. Single-use
                        // adjacency leaves no point for loan expiry effects,
                        // owner replacement, calls, or region exits before use.
                        self.values[i] = place;
                        try self.event(at, place, .read);
                        continue;
                    }
                    if (body.instructions[@backingInt(borrow)].op == .reference_parameter) {
                        const place = self.values[@backingInt(borrow)].?;
                        const moving = ownership.get(instruction.ty).transfer() != .copy;
                        try self.event(at, place, if (moving) .consume else .read);
                    } else if (ownership.get(instruction.ty).transfer() != .copy) {
                        const local = localMoveTarget(body, borrow) orelse return error.UnsupportedOwnershipOperation;
                        const place = try self.referencePlace(ir, body, local, instruction.span);
                        try self.invalidateSnapshots(at, place);
                        try self.event(at, place, .consume);
                    }
                },
                .borrow_store => |store| {
                    const local = referenceWriteTarget(body, store.borrow, starts);
                    if (body.instructions[@backingInt(store.borrow)].op == .reference_parameter or local != null) {
                        var place = if (local) |l| try self.referencePlace(ir, body, l, instruction.span) else self.values[@backingInt(store.borrow)].?;
                        for (store.path) |field| place = try self.fieldPlace(ir, place, field, instruction.span);
                        try self.validateFacts(ir, ownership, self.values[@backingInt(store.value)].?, place, 0);
                        try self.validateCloneWrite(ownership, place, store.value);
                        try self.invalidateEmptyElements(place, self.elementCallable(ir, store.value));
                        try self.consume(store.value);
                        try self.invalidateSnapshots(at, place);
                        try self.event(at, place, .initialize);
                    } else {
                        if (ownership.get(body.instructions[@backingInt(store.value)].ty).transfer() != .copy) return error.UnsupportedOwnershipOperation;
                        try self.consume(store.value);
                    }
                },
                .capture_value, .capture_cell => |capture| {
                    if (ir.getType(instruction.ty).? == .array_view) return error.UnsupportedOwnershipOperation;
                    if (capture >= self.capture_places.items.len) return error.UnsupportedOwnershipOperation;
                    if (self.capture_places.items[capture]) |place| {
                        self.values[i] = place;
                        try self.event(at, place, .address);
                    } else {
                        const context = if (capture < capture_facts.len) capture_facts[capture] else null;
                        const callable_fact: ?KnownCallable = if (context != null and context.? == .callable) context.?.callable else null;
                        const element_fact: ?KnownCallable = if (context != null and context.? == .elements) context.?.elements else null;
                        if (callable_fact != null and ir.getType(instruction.ty).? != .function) return error.UnresolvedOwnership;
                        if (element_fact != null) {
                            const function = ir.getFunction(id orelse return error.UnsupportedOwnershipOperation) orelse return error.InvalidFunctionId;
                            if (functionElement(ir, instruction.ty) == null or function.captures[capture].mutable) return error.UnsupportedOwnershipOperation;
                        }
                        const transfer = if (callable_fact) |facts| facts.transfer else if (context != null and context.? == .record_values) try context.?.record_values.producer.transferForPlace(ownership, context.?.record_values.place) else ownership.get(instruction.ty).transfer();
                        if (transfer == .unresolved or transfer == .value_dependent) return error.UnresolvedOwnership;
                        const place = self.places.items.len;
                        try self.places.append(allocator, .{ .ty = instruction.ty, .span = instruction.span, .resolved = if (callable_fact != null) transfer else null });
                        if (callable_fact) |facts| try self.callables.put(allocator, place, facts);
                        if (element_fact) |facts| {
                            if (facts.borrowed) return error.UnsupportedOwnershipOperation;
                            try self.element_callables.put(allocator, place, .{ .known = facts });
                            try self.clone_policies.put(allocator, place, if (facts.cloneable) .allowed else .forbidden);
                        }
                        if (context != null and context.? == .record_values) {
                            const facts = context.?.record_values;
                            const function = ir.getFunction(id orelse return error.UnsupportedOwnershipOperation) orelse return error.InvalidFunctionId;
                            if (function.captures[capture].mutable or facts.producer.places.items[facts.place].ty != instruction.ty) return error.UnsupportedOwnershipOperation;
                            try self.seedFactsFrom(ir, ownership, facts.producer, facts.place, place, 0);
                        }
                        self.values[i] = place;
                        self.capture_places.items[capture] = place;
                        try self.event(at, place, .initialize);
                    }
                    continue;
                },
                .local_load, .array_readonly => |slot| {
                    if (body.instructions[@backingInt(slot)].traversal_snapshot) try self.readSnapshot(at, slot);
                    const place = self.values[@backingInt(slot)] orelse return error.UnsupportedOwnershipOperation;
                    const accessed = if (instruction.op == .local_load) try self.projectedLoadPlace(ir, body, at, place) else place;
                    if (instruction.op == .local_load and try self.transferForPlace(ownership, place) == .copy) {
                        try self.readSnapshot(at, slot);
                        try self.event(at, accessed, .read);
                        const snapshot = self.places.items.len;
                        try self.places.append(allocator, .{ .ty = instruction.ty, .span = instruction.span, .resolved = self.places.items[place].resolved });
                        try self.seedFacts(ir, ownership, place, snapshot, 0);
                        self.values[i] = snapshot;
                        self.projected.items[i] = self.projected.items[@backingInt(slot)];
                        try self.event(at, snapshot, .initialize);
                        continue;
                    }
                    self.values[i] = place;
                    self.projected.items[i] = self.projected.items[@backingInt(slot)];
                    if (instruction.op == .local_load and (self.places.items[place].resolved orelse ownership.get(instruction.ty).transfer()) == .move) {
                        // A version token, not another runtime owner. Replacing
                        // the source must not restore an already-retained value.
                        const token = self.places.items.len;
                        try self.places.append(allocator, .{ .ty = instruction.ty, .span = instruction.span, .resolved = self.places.items[place].resolved });
                        self.snapshots.items[i] = token;
                        try self.retained.append(allocator, .{ .token = token, .root = self.rootPlace(place) });
                        try self.event(at, token, .initialize);
                    } else {
                        try self.readSnapshot(at, slot);
                        self.snapshots.items[i] = self.snapshots.items[@backingInt(slot)];
                    }
                    try self.event(at, accessed, if (instruction.op == .local_load) .address else .read);
                    continue;
                },
                .local_store => |store| {
                    const place = self.values[@backingInt(store.slot)] orelse return error.UnsupportedOwnershipOperation;
                    try self.validateFacts(ir, ownership, self.values[@backingInt(store.value)].?, place, 0);
                    try self.validateCloneWrite(ownership, place, store.value);
                    try self.invalidateEmptyElements(place, self.elementCallable(ir, store.value));
                    const in_place = body.instructions[@backingInt(store.value)].op == .array_set and self.values[@backingInt(store.value)] == place;
                    if (!in_place) {
                        try self.consume(store.value);
                        try self.invalidateSnapshots(at, place);
                    }
                    try self.event(at, place, .initialize);
                },
                .field_read => |field| {
                    try self.readSnapshot(at, field.base);
                    if (self.projected.items[@backingInt(field.base)] != .none) {
                        if (try self.project(ownership, at, instruction.ty, field.base, .other)) continue;
                    } else {
                        const parent = self.values[@backingInt(field.base)] orelse return error.UnsupportedOwnershipOperation;
                        const place = try self.fieldPlace(ir, parent, field.index, instruction.span);
                        const transfer = try self.transferForPlace(ownership, place);
                        if (transfer == .move) {
                            self.values[i] = place;
                            self.snapshots.items[i] = self.snapshots.items[@backingInt(field.base)];
                            try self.event(at, place, .address);
                            continue;
                        }
                        try self.event(at, place, .read);
                        if (ir.getType(instruction.ty).? == .function) known_callable = self.callables.get(place) orelse return error.UnresolvedOwnership;
                        known_transfer = transfer;
                        known_clone = self.clonePolicyForPlace(ownership, place);
                        facts_source = place;
                    }
                },
                .array_view_slice => |slice| {
                    known_elements = self.elementCallable(ir, slice.base);
                    known_clone = self.clonePolicy(ownership, slice.base);
                    try self.read(at, slice.base);
                    if (slice.start) |value| try self.read(at, value);
                    if (slice.end) |value| try self.read(at, value);
                    if (ir.getType(body.instructions[@backingInt(slice.base)].ty).? == .array) {
                        try self.view_loans.append(allocator, .{ .origin = at, .owner = self.values[@backingInt(slice.base)].? });
                    }
                },
                .union_payload, .union_tag => |field| {
                    if (try self.project(ownership, at, instruction.ty, field.base, .other)) continue;
                },
                .array_index => |index| {
                    try self.read(at, index.index);
                    if (iteration.elements[i]) |selection| {
                        _ = try self.transferForPlace(ownership, elements[selection.source]);
                        try self.event(at, cursors[selection.source], .read);
                        self.values[i] = elements[selection.source];
                        if (selection.initialize) try self.event(at, elements[selection.source], .initialize);
                        continue;
                    }
                    if (ir.getType(instruction.ty).? == .function) {
                        const facts = self.elementCallable(ir, index.array);
                        if (facts != .known) return error.UnresolvedOwnership;
                        try self.read(at, index.array);
                        if (facts.known.transfer == .copy) {
                            known_callable = facts.known;
                        } else {
                            self.values[i] = self.values[@backingInt(index.array)];
                            self.snapshots.items[i] = self.snapshots.items[@backingInt(index.array)];
                            self.projected.items[i] = .indexed;
                            try self.projected_callables.put(allocator, at, facts.known);
                            continue;
                        }
                    } else if (try self.project(ownership, at, instruction.ty, index.array, .indexed)) continue;
                },
                .field_store => |store| {
                    try self.requireOwnedCallableStorage(ir, store.value, body);
                    var parent = self.values[@backingInt(store.slot)] orelse return error.UnsupportedOwnershipOperation;
                    for (store.path) |field| parent = try self.fieldPlace(ir, parent, field, instruction.span);
                    const place = try self.fieldPlace(ir, parent, store.index, instruction.span);
                    try self.validateFacts(ir, ownership, self.values[@backingInt(store.value)].?, place, 0);
                    try self.validateCloneWrite(ownership, place, store.value);
                    try self.invalidateEmptyElements(place, self.elementCallable(ir, store.value));
                    const in_place = body.instructions[@backingInt(store.value)].op == .array_set and self.values[@backingInt(store.value)] == place;
                    if (!in_place) {
                        try self.consume(store.value);
                        try self.invalidateSnapshots(at, place);
                    }
                    try self.event(at, place, .initialize);
                },
                .array_append => |append| {
                    try self.requireOwnedCallableStorage(ir, append.lhs, body);
                    try self.requireOwnedCallableStorage(ir, append.rhs, body);
                    known_clone = ClonePolicy.merge(self.clonePolicy(ownership, append.lhs), self.clonePolicy(ownership, append.rhs));
                    known_elements = self.mergeElements(self.elementCallable(ir, append.lhs), self.elementCallable(ir, append.rhs));
                    try self.consume(append.lhs);
                    try self.consume(append.rhs);
                },
                .array_extend => |extend| {
                    try self.requireOwnedCallableStorage(ir, extend.rhs, body);
                    try self.readSnapshot(at, extend.array);
                    const place = self.values[@backingInt(extend.array)] orelse return error.UnsupportedOwnershipOperation;
                    try self.validateCloneWrite(ownership, place, extend.rhs);
                    const incoming = self.elementCallable(ir, extend.rhs);
                    try self.validateElements(place, incoming);
                    try self.invalidateEmptyElements(place, incoming);
                    try self.consume(extend.rhs);
                    try self.event(at, place, .mutate);
                },
                .array_clear => |clear| {
                    var place = switch (clear.target) {
                        .slot => |slot| self.values[@backingInt(slot)] orelse return error.UnsupportedOwnershipOperation,
                        .borrow => |borrow| if (body.instructions[@backingInt(borrow)].op == .reference_parameter)
                            self.values[@backingInt(borrow)] orelse return error.UnsupportedOwnershipOperation
                        else
                            return error.UnsupportedOwnershipOperation,
                    };
                    for (clear.path) |field| place = try self.fieldPlace(ir, place, field, instruction.span);
                    try self.event(at, place, .mutate);
                },
                .array_set => |store| {
                    try self.requireOwnedCallableStorage(ir, store.value, body);
                    try self.readSnapshot(at, store.array);
                    const place = self.values[@backingInt(store.array)] orelse return error.UnsupportedOwnershipOperation;
                    try self.event(at, place, .mutate);
                    try self.validateCloneWrite(ownership, place, store.value);
                    if (functionElement(ir, self.places.items[place].ty) != null) {
                        const incoming: ElementCallable = if (ir.getType(body.instructions[@backingInt(store.value)].ty).? == .function)
                            .{ .known = try self.callable(store.value) }
                        else
                            .unknown;
                        try self.validateElements(place, incoming);
                        try self.invalidateEmptyElements(place, incoming);
                    }
                    try self.read(at, store.index);
                    try self.consume(store.value);
                    // Element replacement returns the same owner handle, not an
                    // independent array that could bypass transfer checking.
                    self.values[i] = place;
                    self.projected.items[i] = self.projected.items[@backingInt(store.array)];
                    self.snapshots.items[i] = self.snapshots.items[@backingInt(store.array)];
                    continue;
                },
                .local_slot => |value| {
                    if (instruction.iteration_binding) {
                        self.values[i] = self.values[@backingInt(value)] orelse return error.InvalidOwnershipAccess;
                        continue;
                    }
                    if (instruction.traversal_snapshot) {
                        try self.read(at, value);
                        self.values[i] = self.values[@backingInt(value)];
                        self.snapshots.items[i] = self.snapshots.items[@backingInt(value)];
                        self.projected.items[i] = .other;
                        continue;
                    }
                    // Lowering materializes an immutable capture in a local slot
                    // before emitting its uses. That transport is not a user move.
                    if (id != null and @backingInt(value) + 1 == i and body.instructions[@backingInt(value)].op == .capture_value) {
                        const place = self.values[@backingInt(value)] orelse return error.UnsupportedOwnershipOperation;
                        self.values[i] = place;
                        try self.event(at, place, .address);
                        continue;
                    }
                    if (ir.getType(instruction.ty).? == .function) known_callable = try self.callable(value);
                    known_clone = self.clonePolicy(ownership, value);
                    facts_source = self.values[@backingInt(value)];
                    known_transfer = try self.transferForPlace(ownership, facts_source.?);
                    try self.consume(value);
                },
                .array_literal, .record_init => |values| {
                    known_clone = .allowed;
                    if (instruction.op == .record_init) known_transfer = .copy;
                    if (instruction.op == .array_literal and functionElement(ir, instruction.ty) != null) known_elements = .empty;
                    for (values) |value| {
                        if (instruction.op == .array_literal) try self.requireOwnedCallableStorage(ir, value, body);
                        if (instruction.op == .array_literal and functionElement(ir, instruction.ty) != null)
                            known_elements = self.mergeElements(known_elements, .{ .known = try self.callable(value) });
                        if (instruction.op == .record_init and try self.transferForPlace(ownership, self.values[@backingInt(value)].?) == .move) known_transfer = .move;
                        known_clone = ClonePolicy.merge(known_clone.?, self.clonePolicy(ownership, value));
                        try self.consume(value);
                    }
                },
                .union_init => |value| {
                    known_clone = .allowed;
                    if (value.payload) |payload| {
                        try self.requireOwnedCallableStorage(ir, payload, body);
                        known_clone = self.clonePolicy(ownership, payload);
                        try self.consume(payload);
                    }
                },
                .closure_init => |closure| {
                    const target = ir.getFunction(closure.function).?;
                    const captured = try allocator.alloc(?CaptureFact, target.captures.len);
                    defer allocator.free(captured);
                    @memset(captured, null);
                    for (target.captures, closure.captures, 0..) |capture, value, index| {
                        if (ir.getType(capture.ty).? == .function) {
                            if (capture.mutable) return error.UnsupportedOwnershipOperation;
                            captured[index] = .{ .callable = try self.callable(value) };
                        } else if (!capture.mutable and functionElement(ir, capture.ty) != null) {
                            const facts = self.elementCallable(ir, value);
                            if (facts == .known) captured[index] = .{ .elements = facts.known };
                        } else if (!capture.mutable) {
                            const ty = ir.getType(capture.ty).?;
                            const place = self.values[@backingInt(value)] orelse return error.UnsupportedOwnershipOperation;
                            if (ty == .record and !ty.record.tagged and (self.hasElementFacts(place) or ownership.get(capture.ty).callables)) {
                                if (try self.hasBorrowedCallable(ir, place, 0)) return error.UnsupportedOwnershipOperation;
                                captured[index] = .{ .record_values = .{ .producer = &self, .place = place } };
                            }
                        }
                    }
                    var summary = try CaptureSummary.initModePath(allocator, ir, ownership, closure.function, escaping[i], captured, return_path);
                    defer summary.deinit();
                    var borrowed = false;
                    for (captured) |facts| if (facts) |known| {
                        if (known == .callable) borrowed = borrowed or known.callable.borrowed;
                    };
                    for (summary.parts.items) |part| {
                        const index = part.capture;
                        const value = closure.captures[index];
                        const capture = target.captures[index];
                        var owner = self.values[@backingInt(value)] orelse return error.UnsupportedOwnershipOperation;
                        try self.requireWholeValue(value);
                        for (part.path) |field| owner = try self.fieldPlace(ir, owner, field, instruction.span);
                        const element_context = if (captured[index]) |facts| facts == .record_values or (facts == .elements and part.path.len == 0) else false;
                        if ((part.mode == .shared or part.mode == .exclusive) and self.hasElementFacts(owner) and !element_context)
                            return error.UnsupportedOwnershipOperation;
                        try self.readSnapshot(if (part.mode == .owned) value else at, value);
                        switch (part.mode) {
                            .copied => try self.event(at, owner, .read),
                            .owned => {
                                // Current mutable captures share a cell with the
                                // source binding. Moving them needs backend migration.
                                if (capture.mutable) return error.UnsupportedOwnershipOperation;
                                try self.event(value, owner, .consume);
                            },
                            .shared => {
                                if (escaping[i]) return error.EscapingBorrowedCapture;
                                try self.event(at, owner, .read);
                                try self.closure_loans.append(allocator, .{ .origin = at, .owner = owner });
                                borrowed = true;
                            },
                            .exclusive => {
                                if (escaping[i]) return error.EscapingBorrowedCapture;
                                const callable_permission = if (captured[index]) |known| known == .callable and known.callable.exclusive else false;
                                if (!capture.mutable and !callable_permission) return error.UnsupportedOwnershipOperation;
                                try self.event(at, owner, .mutate);
                                try self.closure_loans.append(allocator, .{ .origin = at, .owner = owner, .mutable = true });
                                borrowed = true;
                            },
                        }
                    }
                    if (escaping[i] and borrowed) return error.EscapingBorrowedCapture;
                    known_callable = .{ .transfer = summary.transfer, .one_shot = summary.one_shot, .cloneable = summary.cloneable, .target = closure.function, .returns_callable = ownership.get(ir.getType(instruction.ty).?.function.result).clone_callables, .borrowed = borrowed, .exclusive = summary.exclusive };
                },
                .call => |call| {
                    const callee = try self.callable(call.callee);
                    if (!callee.one_shot and self.projected_callables.contains(call.callee))
                        try validateProjectedCall(body, edges, call.callee, at);
                    if (callee.one_shot) {
                        try self.consume(call.callee);
                    } else {
                        try self.read(at, call.callee);
                        if (callee.exclusive) try self.event(at, self.values[@backingInt(call.callee)].?, .mutate);
                    }
                    for (call.args, 0..) |arg, parameter| {
                        if (body.instructions[@backingInt(arg)].op == .reference_argument) continue;
                        const argument_type = ir.getType(body.instructions[@backingInt(arg)].ty).?;
                        if (argument_type == .record) try self.requireOwnedCallableStorage(ir, arg, body);
                        if (argument_type == .function) {
                            const actual = try self.callable(arg);
                            const contracts = if (self.contracts) |*inferred| inferred else return error.UnresolvedOwnership;
                            const required = contracts.get(callee.target orelse return error.UnresolvedOwnership, parameter);
                            if (required.unresolved) return error.UnresolvedOwnership;
                            if (required.repeatable() and actual.one_shot) return error.IncompatibleCallback;
                            if (required.cloneable and !actual.cloneable) return error.UnclonableClosure;
                        }
                        try self.consume(arg);
                    }
                    if (ir.getType(instruction.ty).? == .function) {
                        self.returned_callables = true;
                        if (summarizing) return error.UnsupportedOwnershipOperation;
                        known_callable = try self.returnedCallable(allocator, ir, ownership, callee.target orelse return error.UnresolvedOwnership, return_path);
                    } else if (record_result) {
                        self.returned_callables = true;
                        if (summarizing) return error.UnsupportedOwnershipOperation;
                        known_record = try self.returnedRecord(allocator, ir, ownership, callee.target orelse return error.UnresolvedOwnership, return_path, instruction.span);
                        known_transfer = try self.transferForPlace(ownership, known_record.?);
                        known_clone = self.clonePolicyForPlace(ownership, known_record.?);
                    } else if (result_type == .array and functionElement(ir, instruction.ty) != null) {
                        self.returned_callables = true;
                        if (summarizing) return error.UnsupportedOwnershipOperation;
                        const summary = try returnedElements(allocator, ir, ownership, callee.target orelse return error.UnresolvedOwnership, return_path);
                        known_elements = summary.elements;
                        known_clone = summary.clone;
                    }
                },
                .function_ref => |function| {
                    if (ir.getFunction(function).?.captures.len != 0) return error.UnresolvedOwnership;
                    known_callable = .{ .transfer = .copy, .target = function, .returns_callable = ownership.get(ir.getType(instruction.ty).?.function.result).clone_callables };
                },
                .value_clone, .array_clone => |value| {
                    try self.read(at, value);
                    facts_source = self.values[@backingInt(value)];
                    known_transfer = try self.transferForPlace(ownership, facts_source.?);
                    if (ir.getType(instruction.ty).? == .function) {
                        known_callable = try self.callable(value);
                        if (!known_callable.?.cloneable) return error.UnclonableClosure;
                    } else {
                        // A projected field may retain a broader array owner.
                        // Unrelated callable siblings cannot affect this layout.
                        known_clone = if (ownership.get(instruction.ty).clone_callables) self.clonePolicy(ownership, value) else .allowed;
                        switch (known_clone.?) {
                            .allowed => {},
                            .forbidden => return error.UnclonableClosure,
                            .unresolved => return error.UnresolvedOwnership,
                        }
                    }
                },
                .range_init => |range| {
                    try self.read(at, range.start);
                    try self.read(at, range.end);
                },
                .range_start, .range_end, .range_inclusive => |value| try self.read(at, value),
                .string_decode, .string_next => |cursor| {
                    try self.read(at, cursor.array);
                    try self.read(at, cursor.index);
                },
                .array_len => |value| try self.read(at, value),
                .iteration_len => |value| {
                    var owned = false;
                    for (iteration.sources, 0..) |source, index| {
                        if (source.value != value) continue;
                        try self.event(at, cursors[index], .read);
                        owned = true;
                    }
                    if (!owned) try self.read(at, value);
                },
                .to_string => |value| {
                    try self.requireOwnedCallableStorage(ir, value, body);
                    try self.read(at, value);
                },
                .iteration_equal_length => |lengths| {
                    for ([_]Ir.ValueId{ lengths.lhs, lengths.rhs }) |value| {
                        var owned = false;
                        for (iteration.sources, 0..) |source, index| {
                            if (source.value != value) continue;
                            try self.event(at, cursors[index], .read);
                            owned = true;
                        }
                        if (!owned) try self.read(at, value);
                    }
                },
                .print => |print| for (print.args) |arg| {
                    try self.requireOwnedCallableStorage(ir, arg, body);
                    try self.read(at, arg);
                },
                .unary => |unary| try self.read(at, unary.operand),
                .binary => |binary| {
                    try self.read(at, binary.lhs);
                    try self.read(at, binary.rhs);
                },
                .branch => |branch| {
                    if (!Ir.terminates(body, branch.then_value)) {
                        known_clone = self.clonePolicy(ownership, branch.then_value);
                        known_elements = self.elementCallable(ir, branch.then_value);
                        if (record_result) known_record = try self.mergeRecordResult(ir, ownership, known_record, branch.then_value, instruction.span);
                    }
                    if (branch.else_value) |value| {
                        if (!Ir.terminates(body, value)) {
                            known_clone = ClonePolicy.merge(known_clone orelse .allowed, self.clonePolicy(ownership, value));
                            const incoming = self.elementCallable(ir, value);
                            known_elements = if (Ir.terminates(body, branch.then_value)) incoming else self.mergeElements(known_elements, incoming);
                            if (record_result) known_record = try self.mergeRecordResult(ir, ownership, known_record, value, instruction.span);
                        }
                    }
                    if (ir.getType(instruction.ty).? == .function) {
                        if (!Ir.terminates(body, branch.then_value)) known_callable = try self.mergeCallable(known_callable, branch.then_value);
                        if (branch.else_value) |value| {
                            if (!Ir.terminates(body, value)) known_callable = try self.mergeCallable(known_callable, value);
                        }
                    }
                    if (known_record) |place| known_transfer = try self.transferForPlace(ownership, place);
                    const transfer = if (known_callable) |facts| facts.transfer else known_transfer orelse ownership.get(instruction.ty).transfer();
                    if (transfer == .move or known_callable != null) {
                        // Both empty arms share one indistinguishable edge. The
                        // CFG must distinguish those choices before owning yields
                        // can be attached without consuming both alternatives.
                        if (branch.then_start == i and transfer == .move) return error.UnsupportedOwnershipOperation;
                        try self.yieldEdges(body, edges, branch.then_value, branch.then_start, branch.else_start, i);
                        if (branch.else_value) |value|
                            try self.yieldEdges(body, edges, value, branch.else_start, i, i);
                    }
                },
                .loop => |loop| {
                    known_elements = .empty;
                    for (body.instructions[loop.condition_start..i], loop.condition_start..) |candidate, index| {
                        if (candidate.op != .loop_break or Ir.enclosingLoop(body, index) != i) continue;
                        if (candidate.op.loop_break) |value| {
                            known_clone = ClonePolicy.merge(known_clone orelse .allowed, self.clonePolicy(ownership, value));
                            known_elements = self.mergeElements(known_elements, self.elementCallable(ir, value));
                            if (ir.getType(instruction.ty).? == .function) known_callable = try self.mergeCallable(known_callable, value);
                            if (record_result) known_record = try self.mergeRecordResult(ir, ownership, known_record, value, instruction.span);
                        }
                    }
                    if (loop.else_value) |value| {
                        if (!Ir.terminates(body, value)) {
                            known_clone = ClonePolicy.merge(known_clone orelse .allowed, self.clonePolicy(ownership, value));
                            known_elements = self.mergeElements(known_elements, self.elementCallable(ir, value));
                            if (record_result) known_record = try self.mergeRecordResult(ir, ownership, known_record, value, instruction.span);
                        }
                    }
                    if (ir.getType(instruction.ty).? == .function) {
                        if (loop.else_value) |value| {
                            if (!Ir.terminates(body, value)) known_callable = try self.mergeCallable(known_callable, value);
                        }
                    }
                    if (known_record) |place| known_transfer = try self.transferForPlace(ownership, place);
                    if ((if (known_callable) |facts| facts.transfer else known_transfer orelse ownership.get(instruction.ty).transfer()) == .move or known_callable != null) {
                        if (loop.else_value) |value|
                            try self.yieldEdges(body, edges, value, loop.else_start.?, i, i);
                    }
                },
                .return_value => |value| if (value) |operand| {
                    if (try self.hasBorrowedCallable(ir, self.values[@backingInt(operand)] orelse return error.UnsupportedOwnershipOperation, 0)) return error.EscapingBorrowedCapture;
                    if (ir.getType(body.instructions[@backingInt(operand)].ty).? == .array_view) return error.UnsupportedOwnershipOperation;
                    try self.consume(operand);
                },
                .loop_break => |value| if (value) |operand| {
                    try self.requireWholeValue(operand);
                    try self.readSnapshot(at, operand);
                    const place = self.values[@backingInt(operand)] orelse return error.UnsupportedOwnershipOperation;
                    try self.event(at, place, .consume);
                },
                .panic => |value| try self.read(at, value),
                .assertion => |assertion| {
                    try self.read(at, assertion.condition);
                    if (assertion.message) |message| try self.read(at, message);
                },
                .parameter => |parameter| {
                    const ty = ir.getType(instruction.ty).?;
                    if (ty == .array_view) return error.UnsupportedOwnershipOperation;
                    if (ty == .function) {
                        const contracts = if (self.contracts) |*inferred| inferred else return error.UnresolvedOwnership;
                        const required = contracts.get(id orelse return error.UnresolvedOwnership, parameter);
                        if (required.unresolved) return error.UnresolvedOwnership;
                        // The formal owns an abstract environment. Reusability
                        // permits calls, never copying that environment.
                        known_callable = .{ .transfer = .move, .one_shot = !required.repeatable(), .cloneable = required.cloneable, .returns_callable = ownership.get(ty.function.result).clone_callables };
                    }
                },
                .constant, .loop_continue, .short_circuit => {},
                else => return error.UnsupportedOwnershipOperation,
            }
            const inferred = ownership.get(instruction.ty).transfer();
            const resolved: ?Ownership.Transfer = if (known_callable) |callable_| callable_.transfer else if (inferred == .value_dependent) known_transfer else null;
            const transfer = resolved orelse inferred;
            if (transfer == .unresolved or transfer == .value_dependent) return error.UnresolvedOwnership;
            const place = known_record orelse self.places.items.len;
            if (known_record == null) try self.places.append(allocator, .{ .ty = instruction.ty, .span = instruction.span, .resolved = resolved });
            if (known_callable) |callable_| try self.callables.put(allocator, place, callable_);
            if (functionElement(ir, instruction.ty) != null) try self.element_callables.put(allocator, place, known_elements);
            if (ownership.get(instruction.ty).clone_callables and known_callable == null)
                try self.clone_policies.put(allocator, place, known_clone orelse .unresolved);
            if (facts_source) |source| try self.seedFacts(ir, ownership, source, place, 0);
            if (instruction.op == .record_init) {
                for (instruction.op.record_init, 0..) |value, field| {
                    if (!ownership.get(body.instructions[@backingInt(value)].ty).clone_callables) continue;
                    const child = try self.fieldPlace(ir, place, @intCast(field), instruction.span);
                    try self.seedFacts(ir, ownership, self.values[@backingInt(value)].?, child, 0);
                }
            }
            self.values[i] = place;
            self.snapshots.items[i] = null;
            try self.event(at, place, .initialize);
        }
        // Borrowed return contracts are not part of this local proof yet.
        if (ir.getType(body.instructions[@backingInt(body.result)].ty).? == .array_view) return error.UnsupportedOwnershipOperation;
        // The implicit body result transfers ownership just like an owned argument.
        if (try self.hasBorrowedCallable(ir, self.values[@backingInt(body.result)] orelse return error.UnsupportedOwnershipOperation, 0)) return error.EscapingBorrowedCapture;
        try self.consume(body.result);
        // Stable ordering retains initialize-before-consume for fresh temporaries.
        // Loads already have read events before any consumption at that point.
        std.mem.sort(Access, self.accesses.items, {}, struct {
            fn lessThan(_: void, a: Access, b: Access) bool {
                return @backingInt(a.at) < @backingInt(b.at);
            }
        }.lessThan);
        return self;
    }
};

pub const CaptureMode = enum { copied, shared, exclusive, owned };

/// Capture effects inferred from supported, structurally verified closure IR.
/// Copy/clone eligibility here is conditional on a separate borrow/lifetime proof.
/// This does not classify closure values flowing through other environments.
pub const CaptureSummary = struct {
    allocator: std.mem.Allocator,
    modes: []CaptureMode,
    parts: std.ArrayList(Part) = .empty,
    transfer: Ownership.Transfer = .copy,
    one_shot: bool = false,
    cloneable: bool = true,
    exclusive: bool = false,

    pub const Part = struct { capture: usize, path: []const u32, ty: Ir.TypeId, mode: CaptureMode };

    pub fn deinit(self: *CaptureSummary) void {
        for (self.parts.items) |part| self.allocator.free(part.path);
        self.parts.deinit(self.allocator);
        self.allocator.free(self.modes);
        self.* = undefined;
    }

    fn addPart(self: *CaptureSummary, producer: *const AccessProducer, capture: usize, place: usize, mode: CaptureMode) !void {
        var depth: usize = 0;
        var current = place;
        while (producer.places.items[current].projection) |projection| {
            depth += 1;
            current = projection.parent;
        }
        const path = try self.allocator.alloc(u32, depth);
        errdefer self.allocator.free(path);
        current = place;
        var index = depth;
        while (producer.places.items[current].projection) |projection| {
            index -= 1;
            path[index] = projection.field;
            current = projection.parent;
        }
        var merged = mode;
        // A whole/ancestor use subsumes descendants, but disjoint fields remain
        // independent. Keep the strongest permission of overlapping accesses.
        for (self.parts.items) |*part| {
            if (part.capture != capture or !std.mem.startsWith(u32, path, part.path)) continue;
            part.mode = @fromBackingInt(@intCast(@max(@backingInt(part.mode), @backingInt(mode))));
            self.allocator.free(path);
            return;
        }
        var i: usize = 0;
        while (i < self.parts.items.len) {
            const part = self.parts.items[i];
            if (part.capture == capture and std.mem.startsWith(u32, part.path, path)) {
                merged = @fromBackingInt(@intCast(@max(@backingInt(merged), @backingInt(part.mode))));
                self.allocator.free(part.path);
                _ = self.parts.orderedRemove(i);
            } else i += 1;
        }
        try self.parts.append(self.allocator, .{ .capture = capture, .path = path, .ty = producer.places.items[place].ty, .mode = merged });
    }

    pub fn init(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, id: Ir.FunctionId) ProducerError!CaptureSummary {
        return initMode(allocator, ir, ownership, id, false, &.{});
    }

    pub fn initEscaping(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, id: Ir.FunctionId) ProducerError!CaptureSummary {
        return initMode(allocator, ir, ownership, id, true, &.{});
    }

    fn initMode(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, id: Ir.FunctionId, escaping: bool, capture_facts: []const ?AccessProducer.CaptureFact) ProducerError!CaptureSummary {
        return initModePath(allocator, ir, ownership, id, escaping, capture_facts, &.{});
    }

    fn initModePath(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, id: Ir.FunctionId, escaping: bool, capture_facts: []const ?AccessProducer.CaptureFact, path: []const Ir.FunctionId) ProducerError!CaptureSummary {
        if (path.len >= 32) return error.UnresolvedOwnership;
        for (path) |active| if (active == id) return error.UnresolvedOwnership;
        const nested_path = try allocator.alloc(Ir.FunctionId, path.len + 1);
        defer allocator.free(nested_path);
        @memcpy(nested_path[0..path.len], path);
        nested_path[path.len] = id;
        const function = ir.getFunction(id) orelse return error.InvalidFunctionId;
        const body = function.body orelse return error.MissingFunctionBody;
        try ir.verifyBodyStructure(id, body);
        var producer = try AccessProducer.initWithReturns(allocator, ir, ownership, body, id, true, nested_path, capture_facts);
        defer producer.deinit();
        if (try checkWithClosureLoans(allocator, ir, ownership, body, producer.places.items, producer.accesses.items, producer.view_loans.items, producer.reference_loans.items, producer.closure_loans.items) != null) return error.InvalidClosureOwnership;
        var self: CaptureSummary = .{ .allocator = allocator, .modes = try allocator.alloc(CaptureMode, function.captures.len) };
        errdefer self.deinit();
        for (function.captures, self.modes, 0..) |capture, *mode, index| {
            const facts = ownership.get(capture.ty);
            if (ir.getType(capture.ty).? == .function) {
                if (capture.mutable) return error.UnsupportedOwnershipOperation;
                const known = if (index < capture_facts.len) capture_facts[index] orelse return error.UnresolvedOwnership else return error.UnresolvedOwnership;
                if (known != .callable) return error.UnresolvedOwnership;
                mode.* = if (known.callable.transfer == .copy) .copied else .shared;
                continue;
            }
            if (facts.unresolved) return error.UnresolvedOwnership;
            const transfer = if (producer.capture_places.items[index]) |place| try producer.transferForPlace(ownership, place) else facts.transfer();
            if (transfer == .unresolved or transfer == .value_dependent) return error.UnresolvedOwnership;
            mode.* = if (facts.exclusive_borrows) .exclusive else if (transfer == .copy and !capture.mutable and !facts.shared_borrows) .copied else .shared;
        }
        for (producer.accesses.items) |access| {
            const root = producer.rootPlace(access.place);
            for (producer.capture_places.items, 0..) |place, capture| {
                if (place == null or place.? != root) continue;
                const instruction = body.instructions[@backingInt(access.at)];
                const defining_capture = switch (instruction.op) {
                    .capture_value, .capture_cell => |index| index == capture and access.place == root,
                    else => false,
                };
                if ((defining_capture and access.kind == .initialize) or access.kind == .address or access.kind == .invalidate) continue;
                const selected = producer.places.items[access.place].ty;
                const facts = ownership.get(selected);
                const mutable = function.captures[capture].mutable;
                const transfer = try producer.transferForPlace(ownership, access.place);
                var mode: CaptureMode = if (access.place == root) self.modes[capture] else if (facts.exclusive_borrows) .exclusive else if (transfer == .copy and !mutable and !facts.shared_borrows) .copied else .shared;
                if (access.kind == .consume and try producer.transferForPlace(ownership, access.place) == .move) {
                    mode = .owned;
                    self.one_shot = true;
                } else if (access.kind == .mutate or access.kind == .initialize) {
                    mode = .exclusive;
                }
                try self.addPart(&producer, capture, access.place, mode);
            }
        }
        for (function.captures, 0..) |_, capture| {
            var found = false;
            for (self.parts.items) |part| {
                if (part.capture == capture) found = true;
            }
            if (!found) {
                if (producer.capture_places.items[capture]) |root| {
                    try self.addPart(&producer, capture, root, self.modes[capture]);
                } else {
                    const whole_path = try allocator.alloc(u32, 0);
                    errdefer allocator.free(whole_path);
                    try self.parts.append(allocator, .{ .capture = capture, .path = whole_path, .ty = function.captures[capture].ty, .mode = self.modes[capture] });
                }
            }
        }
        @memset(self.modes, .copied);
        for (self.parts.items) |*part| {
            const capture = function.captures[part.capture];
            const facts = ownership.get(part.ty);
            var selected = producer.capture_places.items[part.capture];
            for (part.path) |field| selected = if (selected) |parent| producer.fields.get(.{ .parent = parent, .field = field }) else null;
            const transfer = if (selected) |place| try producer.transferForPlace(ownership, place) else facts.transfer();
            // Never turn a borrowed referent or shared mutable cell into an owner.
            if (escaping and part.mode == .shared and !capture.mutable and !facts.shared_borrows and !facts.exclusive_borrows and transfer == .move)
                part.mode = .owned;
            self.modes[part.capture] = @fromBackingInt(@intCast(@max(@backingInt(self.modes[part.capture]), @backingInt(part.mode))));
        }
        for (self.parts.items) |part| if (part.mode == .owned or part.mode == .exclusive) {
            self.transfer = .move;
            self.cloneable = false;
            if (part.mode == .exclusive) self.exclusive = true;
        };
        return self;
    }
};

const no_move = std.math.maxInt(usize);
const uninitialized: u2 = 1;
const moved: u2 = 2;
const State = struct {
    missing: u2 = 0,
    move: usize = no_move,

    fn merge(self: *State, incoming: State) bool {
        const next: State = .{ .missing = self.missing | incoming.missing, .move = @min(self.move, incoming.move) };
        if (std.meta.eql(self.*, next)) return false;
        self.* = next;
        return true;
    }
};

const PlaceTree = struct {
    allocator: std.mem.Allocator,
    places: []const Place,
    first: []usize,
    sibling: []usize,
    const none = std.math.maxInt(usize);

    fn init(allocator: std.mem.Allocator, places: []const Place) !PlaceTree {
        const first = try allocator.alloc(usize, places.len);
        errdefer allocator.free(first);
        const sibling = try allocator.alloc(usize, places.len);
        errdefer allocator.free(sibling);
        @memset(first, none);
        @memset(sibling, none);
        for (places, 0..) |place, i| if (place.projection) |projection| {
            if (projection.parent >= i or place.initialized) return error.InvalidOwnershipAccess;
            var child = first[projection.parent];
            while (child != none) : (child = sibling[child]) {
                if (places[child].projection.?.field == projection.field) return error.InvalidOwnershipAccess;
            }
            sibling[i] = first[projection.parent];
            first[projection.parent] = i;
        };
        return .{ .allocator = allocator, .places = places, .first = first, .sibling = sibling };
    }

    fn deinit(self: PlaceTree) void {
        self.allocator.free(self.first);
        self.allocator.free(self.sibling);
    }

    const Iterator = struct {
        tree: *const PlaceTree,
        root: usize,
        current: ?usize,

        fn next(self: *Iterator) ?usize {
            const value = self.current orelse return null;
            if (self.tree.first[value] != none) {
                self.current = self.tree.first[value];
            } else {
                var cursor = value;
                self.current = null;
                while (cursor != self.root) {
                    if (self.tree.sibling[cursor] != none) {
                        self.current = self.tree.sibling[cursor];
                        break;
                    }
                    cursor = self.tree.places[cursor].projection.?.parent;
                }
            }
            return value;
        }
    };

    fn subtree(self: *const PlaceTree, root: usize) Iterator {
        return .{ .tree = self, .root = root, .current = root };
    }

    fn rootIndex(self: PlaceTree, place: usize) usize {
        var cursor = place;
        while (self.places[cursor].projection) |projection| cursor = projection.parent;
        return cursor;
    }

    fn missing(self: *const PlaceTree, states: []const State, access: Access) ?usize {
        if (access.kind == .invalidate) return null;
        var ancestor = self.places[access.place].projection;
        while (ancestor) |projection| {
            if (states[projection.parent].missing != 0) return projection.parent;
            ancestor = self.places[projection.parent].projection;
        }
        if (access.kind == .initialize) return null;
        if (access.kind == .address) return if (states[access.place].missing != 0) access.place else null;
        var descendants = self.subtree(access.place);
        while (descendants.next()) |place| if (states[place].missing != 0) return place;
        return null;
    }
};

fn apply(states: []State, accesses: []const Access, offset: usize, moves: []const bool, successor: ?usize, tree: *const PlaceTree) void {
    for (accesses, offset..) |access, i| {
        if (access.successor != successor) continue;
        switch (access.kind) {
            .initialize => {
                var descendants = tree.subtree(access.place);
                while (descendants.next()) |place| states[place] = .{};
            },
            .consume, .invalidate => if (moves[access.place]) {
                var descendants = tree.subtree(access.place);
                while (descendants.next()) |place| states[place] = .{ .missing = moved, .move = i };
            },
            .read, .mutate, .address => {},
        }
    }
}

fn findConflict(states: []State, all_accesses: []const Access, start: usize, end: usize, moves: []const bool, successor: ?usize, body: Ir.Body, tree: *const PlaceTree) ?Conflict {
    const accesses = all_accesses[start..end];
    for (accesses, start..) |access, a| {
        if (access.successor != successor) continue;
        const root = tree.rootIndex(access.place);
        if (access.kind == .consume and moves[access.place] and tree.places[root].global != null) {
            return .{ .place = access.place, .kind = .move_from_global, .access = body.instructions[@backingInt(access.at)].span, .origin = tree.places[root].span };
        }
        if (tree.missing(states, access)) |missing_place| {
            const state = states[missing_place];
            const lacks_initialization = state.missing & uninitialized != 0;
            return .{
                .place = missing_place,
                .kind = if (lacks_initialization) .uninitialized else .use_after_move,
                .access = body.instructions[@backingInt(access.at)].span,
                .origin = if (lacks_initialization) tree.places[missing_place].span else body.instructions[@backingInt(all_accesses[state.move].at)].span,
            };
        }
        apply(states, all_accesses[a .. a + 1], a, moves, successor, tree);
    }
    return null;
}

/// The IR body must be structurally verified. Place identities are supplied by
/// lowering, not inferred aliases. A diagnostic may name a prior loop iteration.
pub fn check(allocator: std.mem.Allocator, ownership: *const Ownership, body: Ir.Body, places: []const Place, accesses: []const Access) !?Conflict {
    const n = body.instructions.len;
    const tree = try PlaceTree.init(allocator, places);
    defer tree.deinit();
    const moves = try allocator.alloc(bool, places.len);
    defer allocator.free(moves);
    for (places, moves) |place, *is_move| {
        const inferred = ownership.get(place.ty).transfer();
        const resolved = place.resolved orelse inferred;
        if (inferred == .unresolved or resolved == .unresolved or resolved == .value_dependent)
            return error.UnresolvedOwnership;
        if (inferred != .value_dependent and inferred != resolved) return error.InvalidOwnershipAccess;
        is_move.* = resolved == .move;
    }
    for (places, 0..) |place, i| {
        if (place.global != null and (place.projection != null or !place.initialized)) return error.InvalidOwnershipAccess;
        if (place.projection) |projection| {
            if (moves[i] and !moves[projection.parent]) return error.InvalidOwnershipAccess;
        }
    }
    var previous: usize = 0;
    for (accesses) |access| {
        const at = @backingInt(access.at);
        if (at >= n or access.place >= places.len or at < previous) return error.InvalidOwnershipAccess;
        previous = at;
    }
    if (n == 0) return null;
    const edges = try ControlFlow.build(allocator, body);
    defer allocator.free(edges);
    for (accesses) |access| if (access.successor) |successor| {
        const outgoing = edges[@backingInt(access.at)];
        if (successor >= n or (outgoing[0] != successor and outgoing[1] != successor))
            return error.InvalidOwnershipAccess;
    };
    const offsets = try allocator.alloc(usize, std.math.add(usize, n, 1) catch return error.OutOfMemory);
    defer allocator.free(offsets);
    @memset(offsets, 0);
    for (accesses) |access| offsets[@as(usize, @backingInt(access.at)) + 1] += 1;
    for (0..n) |i| offsets[i + 1] += offsets[i];
    const size = std.math.mul(usize, n, places.len) catch return error.OutOfMemory;
    const states = try allocator.alloc(State, size);
    defer allocator.free(states);
    @memset(states, .{});
    const scratch = try allocator.alloc(State, places.len);
    defer allocator.free(scratch);
    const reachable = try allocator.alloc(bool, n);
    defer allocator.free(reachable);
    @memset(reachable, false);
    reachable[0] = true;
    for (states[0..places.len], 0..) |*state, place| {
        state.* = .{ .missing = if (places[tree.rootIndex(place)].initialized) 0 else uninitialized };
    }
    // Missing-state union is a may analysis. Initialize kills incoming missing
    // states; moves generate them. Unreachable siblings never affect a join.
    var changed = true;
    while (changed) {
        changed = false;
        for (0..n) |i| {
            if (!reachable[i]) continue;
            const incoming = states[i * places.len ..][0..places.len];
            for (edges[i]) |successor| {
                if (successor == n) continue;
                @memcpy(scratch, incoming);
                apply(scratch, accesses[offsets[i]..offsets[i + 1]], offsets[i], moves, null, &tree);
                apply(scratch, accesses[offsets[i]..offsets[i + 1]], offsets[i], moves, successor, &tree);
                const target = states[successor * places.len ..][0..places.len];
                if (!reachable[successor]) {
                    reachable[successor] = true;
                    @memcpy(target, scratch);
                    changed = true;
                } else {
                    for (target, scratch) |*state, value| {
                        changed = state.merge(value) or changed;
                    }
                }
            }
        }
    }
    for (0..n) |i| {
        if (!reachable[i]) continue;
        const incoming = states[i * places.len ..][0..places.len];
        const events = accesses[offsets[i]..offsets[i + 1]];
        @memcpy(scratch, incoming);
        if (findConflict(scratch, accesses, offsets[i], offsets[i + 1], moves, null, body, &tree)) |conflict| return conflict;
        for (edges[i], 0..) |successor, edge| {
            if (successor == n or (edge == 1 and successor == edges[i][0])) continue;
            @memcpy(scratch, incoming);
            apply(scratch, events, offsets[i], moves, null, &tree);
            if (findConflict(scratch, accesses, offsets[i], offsets[i + 1], moves, successor, body, &tree)) |conflict| return conflict;
        }
    }
    return null;
}

test "callable ownership producer transfers captures aliases and one shot calls across CFG" {
    const prefix = "let main: (flag: bool) = {let items = [1]\nlet take = () -> []int {items}\n";
    const cases = [_]struct { body: []const u8, conflict: bool }{
        .{ .body = "@println(take())", .conflict = false },
        .{ .body = "@println(items)", .conflict = true },
        .{ .body = "let other = take\n@println(other())", .conflict = false },
        .{ .body = "let other = take\n@println(take())", .conflict = true },
        .{ .body = "@println(take(), take())", .conflict = true },
        .{ .body = "if flag {@println(take())} else {@println(take())}", .conflict = false },
        .{ .body = "if flag {@println(take())}\n@println(take())", .conflict = true },
        .{ .body = "loop flag {@println(take())}", .conflict = true },
        .{ .body = "if flag {@println(take())\nreturn}\n@println(take())", .conflict = false },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, case.conflict);
    }
    try testSource(std.testing.allocator, "let main: (flag: bool) = {loop flag {let items = [1]\nlet take = () -> []int {items}\n@println(take())}}", false);
    try testSource(std.testing.allocator, "let main: () = {let n = 1\nlet f = () -> int {n}\nlet g = @clone(f)\n@println(f(), f(), g())}", false);
    try testSource(std.testing.allocator, "let identity: (x: int) -> int = x\nlet main: () = {let f = identity\nlet g = @clone(f)\n@println(f(1), g(2))}", false);
    try testSource(std.testing.allocator, "let main: () = {let items = [1]\nlet f = (n: int) -> []int {items}\n@println(f({let g = f\n1}))}", true);
}

test "callable ownership producer compatible rebinding restores owners across branches and loops" {
    const prefix = "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet mut f = () -> []int {a}\n";
    const cases = [_]struct { body: []const u8, conflict: bool }{
        .{ .body = "@println(f())\nf = () -> []int {b}\n@println(f())", .conflict = false },
        .{ .body = "f = () -> []int {b}\n@println(f(), f())", .conflict = true },
        .{ .body = "if flag {f = () -> []int {b}}\n@println(f())", .conflict = false },
        .{ .body = "@println(f())\nif flag {f = () -> []int {b}}\n@println(f())", .conflict = true },
        .{ .body = "let g = f\nf = () -> []int {b}\n@println(g(), f())", .conflict = false },
        .{ .body = "loop flag {let c = [3]\nf = () -> []int {c}\n@println(f())}", .conflict = false },
        .{ .body = "loop flag {f = () -> []int {b}\n@println(f())}", .conflict = true },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, case.conflict);
    }
    try testSource(std.testing.allocator, "let main: () = {let n = 1\nlet mut f = () -> int {n}\nlet g = @clone(f)\nf = () -> int {2}\n@println(f(), f(), g())}", false);
}

test "callable ownership producer compatible branch and loop results transfer selected environments" {
    const prefix = "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet left = () -> []int {a}\nlet right = () -> []int {b}\n";
    const cases = [_]struct { body: []const u8, conflict: bool }{
        .{ .body = "let f = if flag {left} else {right}\n@println(f())", .conflict = false },
        .{ .body = "let f = if flag {left} else {right}\n@println(f(), f())", .conflict = true },
        .{ .body = "let f = if flag {return} else {left}\n@println(f())", .conflict = false },
        .{ .body = "let f = loop {break left}\n@println(f())", .conflict = false },
        .{ .body = "let f = loop flag {break left} else {right}\n@println(f())", .conflict = false },
        .{ .body = "let f = loop {break loop {break left}}\n@println(f())", .conflict = false },
        .{ .body = "let f = loop flag {break left} else {right}\n@println(f(), f())", .conflict = true },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, case.conflict);
    }
    try testSource(std.testing.allocator, "let main: (flag: bool) = {let n = 1\nlet f = if flag {() -> int {n}} else {() -> int {2}}\nlet g = @clone(f)\n@println(f(), f(), g())}", false);
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [1]\nlet f = if flag {() -> []int {items}} else {() -> []int {[2]}}\n@println(f())}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [1]\nlet f = loop flag {break () -> []int {items}} else {() -> []int {[2]}}\n@println(f())}", null);
    try testProducerError(std.testing.allocator, "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet f = if flag {() -> []int {a}} else {() -> []int {b}}\nlet g = @clone(f)\n}", error.UnclonableClosure);
}

test "record callable result producer joins fields independently through branches and loops" {
    const prefix = "let Job = struct {run: () -> []int, id: int,}\nlet main: (flag: bool) = {let data = [1]\nlet owned = Job.[run = () -> []int {data}, id = 1]\nlet copied = Job.[run = () -> []int {[2]}, id = 2]\n";
    for ([_][]const u8{ "if flag {owned} else {copied}", "if flag {copied} else {owned}", "loop flag {break owned} else {copied}", "loop flag {break copied} else {owned}" }) |expression| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "let job = ", expression, "\n" });
        defer std.testing.allocator.free(source);
        const ok = try std.mem.concat(std.testing.allocator, u8, &.{ source, "let id = job.id\nlet run = job.run\n@println(id, job.id, run(), copied.run())}" });
        defer std.testing.allocator.free(ok);
        try testOwnerBorrowSource(ok, null);
        const repeated = try std.mem.concat(std.testing.allocator, u8, &.{ source, "@println(job.run(), job.run())}" });
        defer std.testing.allocator.free(repeated);
        try testOwnerBorrowSource(repeated, .use_after_move);
        const cloned = try std.mem.concat(std.testing.allocator, u8, &.{ source, "let copy = @clone(job)\n}" });
        defer std.testing.allocator.free(cloned);
        try testProducerError(std.testing.allocator, cloned, error.UnclonableClosure);
        const moved_source = try std.mem.concat(std.testing.allocator, u8, &.{ source, "let moved = job\n@println(job.id)}" });
        defer std.testing.allocator.free(moved_source);
        try testOwnerBorrowSource(moved_source, .use_after_move);
    }
}

test "record callable result producer preserves nested Copy fields and owning environment bounds" {
    const types = "let Inner = struct {run: () -> []int,}\nlet Outer = struct {inner: Inner, copied: () -> int,}\n";
    const prefix = types ++ "let main: (flag: bool) = {let data = [1]\nlet job = if flag {Outer.[inner = Inner.[run = () -> []int {data}], copied = () -> int {1}]} else {Outer.[inner = Inner.[run = () -> []int {[2]}], copied = () -> int {2}]}\n";
    try testOwnerBorrowSource(prefix ++ "let copy = @clone(job.copied)\n@println(job.inner.run(), job.copied(), copy(), copy())}", null);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(job.inner)\n}", error.UnclonableClosure);
    const reusable = "let make: (items: []int) -> () -> uint = () -> uint {@len(items)}\nlet Job = struct {run: () -> uint, id: int,}\nlet main: (flag: bool) = {let job = if flag {Job.[run = make([1]), id = 1]} else {Job.[run = () -> uint {0}, id = 2]}\n";
    try testOwnerBorrowSource(reusable ++ "@println(job.run(), job.run(), job.id)}", null);
    try testProducerError(std.testing.allocator, reusable ++ "let copy = @clone(job.run)\n}", error.UnclonableClosure);
    const pair = "let Pair = struct {left: () -> []int, right: () -> []int,}\nlet main: (flag: bool) = {let data = [1]\nlet pair = if flag {Pair.[left = () -> []int {data}, right = () -> []int {[2]}]} else {Pair.[left = () -> []int {[2]}, right = () -> []int {data}]}\n";
    try testOwnerBorrowSource(pair ++ "@println(pair.left(), pair.right())}", null);
    try testProducerError(std.testing.allocator, pair ++ "let copy = @clone(pair.right)\n}", error.UnclonableClosure);
    const copied = "let Job = struct {run: () -> int, id: int,}\nlet main: (flag: bool) = {let job = if flag {Job.[run = () -> int {1}, id = 1]} else {Job.[run = () -> int {2}, id = 2]}\nlet alias = job\nlet copy = @clone(job)\n@println(job.run(), alias.run(), copy.run())}";
    try testOwnerBorrowSource(copied, null);
}

test "record callable result producer preserves callable array fields and write bounds" {
    const prefix = "let Job = struct {callbacks: []() -> []int, id: int,}\nlet main: (flag: bool) = {let data = [1]\nlet job = if flag {Job.[callbacks = [() -> []int {data}], id = 1]} else {Job.[callbacks = [() -> []int {[2]}], id = 2]}\n";
    try testOwnerBorrowSource(prefix ++ "loop callback in job.callbacks {@println(callback())}\n@println(job.id)}", null);
    try testOwnerBorrowSource(prefix ++ "loop callback in job.callbacks {@println(callback(), callback())}\n}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(job.callbacks)\n}", error.UnclonableClosure);
    const fields = "let Job = struct {run: () -> []int, id: int,}\nlet main: (flag: bool) = {let data = [1]\nlet mut job = if flag {Job.[run = () -> []int {data}, id = 1]} else {Job.[run = () -> []int {[2]}, id = 2]}\njob.run = () -> []int {[3]}\n";
    try testOwnerBorrowSource(fields ++ "@println(job.run(), job.id)}", null);
    try testOwnerBorrowSource(fields ++ "@println(job.run(), job.run())}", .use_after_move);
}

test "record callable result producer ignores terminal arms and nested loop breaks" {
    const types = "let Job = struct {run: () -> []int, id: int,}\n";
    try testOwnerBorrowSource(types ++ "let main: (flag: bool) = {let job = if flag {@panic(\"stop\")} else {Job.[run = () -> []int {[2]}, id = 2]}\nlet copy = @clone(job)\n@println(job.run(), copy.run())}", null);
    try testOwnerBorrowSource(types ++ "let main: (flag: bool) = {let data = [1]\nlet job = loop {let inner = loop {break Job.[run = () -> []int {data}, id = 1]}\nif flag {break Job.[run = () -> []int {[2]}, id = 2]}\nbreak Job.[run = () -> []int {[3]}, id = 3]}\nlet copy = @clone(job)\n@println(job.run(), copy.run())}", null);
}

test "record callable result producer rejects borrowed fields and incompatible callbacks" {
    const borrowed = "let Job = struct {run: () -> uint,}\nlet main: (flag: bool) = {let data = [1]\nlet job = if flag {Job.[run = () -> uint {@len(data)}]} else {Job.[run = () -> uint {0}]}\n@println(job.run())}";
    try testProducerError(std.testing.allocator, borrowed, error.UnsupportedOwnershipOperation);
    const helpers = "let once: (f: () -> []int) = {@println(f())}\nlet twice: (f: () -> []int) = {@println(f(), f())}\nlet Job = struct {run: (f: () -> []int),}\n";
    try testProducerError(std.testing.allocator, helpers ++ "let main: (flag: bool) = {let job = if flag {Job.[run = once]} else {Job.[run = twice]}\n}", error.UnresolvedOwnership);
}

fn testRecordCallableResultAllocation(allocator: std.mem.Allocator, looping: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 62, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{ .{ .name = "run", .ty = t.callback, .span = span }, .{ .name = "flag", .ty = t.boolean, .span = span } });
    const copied = try t.ir.addFunction("copied", t.callback, span);
    try t.ir.publishFunctionBody(copied, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{t.boolean}, .result = t.unit } });
    const function = try t.ir.addFunction("main", signature, span);
    var code: [19]Ir.Instruction = undefined;
    code[0] = .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 0 } };
    code[1] = .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } };
    code[2] = .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } };
    code[3] = .{ .ty = t.callback, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(1)} } } };
    const merge: usize = if (looping) 8 else 6;
    const right: usize = if (looping) 7 else 5;
    if (looping) {
        code[4] = .{ .ty = t.boolean, .span = span, .op = .{ .unary = .{ .op = .bool_not, .operand = @fromBackingInt(0) } } };
        code[5] = .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(2), @fromBackingInt(0) } } };
        code[6] = .{ .ty = t.unit, .span = span, .op = .{ .loop_break = @fromBackingInt(5) } };
        code[7] = .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(2), @fromBackingInt(0) } } };
        code[8] = .{ .ty = record, .span = span, .op = .{ .loop = .{ .condition_start = 4, .body_start = 5, .condition = @fromBackingInt(4), .body = @fromBackingInt(6), .else_start = 7, .else_value = @fromBackingInt(7) } } };
    } else {
        code[4] = .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(2), @fromBackingInt(0) } } };
        code[5] = .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(2), @fromBackingInt(0) } } };
        code[6] = .{ .ty = record, .span = span, .op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 4, .else_start = 5, .then_value = @fromBackingInt(4), .else_value = @fromBackingInt(5) } } };
    }
    code[merge + 1] = .{ .ty = record, .span = span, .op = .{ .local_slot = @fromBackingInt(@intCast(merge)) } };
    code[merge + 2] = .{ .ty = record, .span = span, .op = .{ .local_load = @fromBackingInt(@intCast(merge + 1)) } };
    code[merge + 3] = .{ .ty = t.callback, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(@intCast(merge + 2)), .index = 0 } } };
    code[merge + 4] = .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(@intCast(merge + 3)) } };
    code[merge + 5] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(@intCast(merge + 4)) } };
    code[merge + 6] = .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(@intCast(merge + 5)), .args = &.{} } } };
    const first = [_]Ir.ValueId{@fromBackingInt(@intCast(merge + 6))};
    code[merge + 7] = .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &first, .newline = true } } };
    code[merge + 8] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(@intCast(merge + 4)) } };
    code[merge + 9] = .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(@intCast(merge + 8)), .args = &.{} } } };
    const second = [_]Ir.ValueId{@fromBackingInt(@intCast(merge + 9))};
    code[merge + 10] = .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &second, .newline = true } } };
    try t.ir.publishFunctionBody(function, code[0 .. merge + 11], @fromBackingInt(@intCast(merge + 10)));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const values = @constCast(t.ir.getFunction(function).?.body.?.instructions[right].op.record_init);
    values[0] = @fromBackingInt(3);
    defer values[0] = @fromBackingInt(2);
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "record callable result producer publication reverification and OOM" {
    for ([_]bool{ false, true }) |looping| {
        try testRecordCallableResultAllocation(std.testing.allocator, looping);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testRecordCallableResultAllocation, .{looping});
    }
}

test "mixed callable result producer joins ownership and one shot bounds in either order" {
    const prefix = "let main: (flag: bool) = {let data = [1]\nlet owned = () -> []int {data}\nlet copied = () -> []int {[2]}\n";
    for ([_][]const u8{ "if flag {owned} else {copied}", "if flag {copied} else {owned}", "loop flag {break owned} else {copied}", "loop flag {break copied} else {owned}" }) |expression| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "let selected = ", expression, "\n" });
        defer std.testing.allocator.free(source);
        const ok = try std.mem.concat(std.testing.allocator, u8, &.{ source, "@println(selected(), copied())}" });
        defer std.testing.allocator.free(ok);
        try testOwnerBorrowSource(ok, null);
        const repeated = try std.mem.concat(std.testing.allocator, u8, &.{ source, "@println(selected(), selected())}" });
        defer std.testing.allocator.free(repeated);
        try testOwnerBorrowSource(repeated, .use_after_move);
        const cloned = try std.mem.concat(std.testing.allocator, u8, &.{ source, "let copy = @clone(selected)\n}" });
        defer std.testing.allocator.free(cloned);
        try testProducerError(std.testing.allocator, cloned, error.UnclonableClosure);
    }
    try testOwnerBorrowSource(prefix ++ "let selected = if flag {owned} else {copied}\nlet moved = selected\n@println(selected())}", .use_after_move);
    try testOwnerBorrowSource(prefix ++ "let selected = if flag {owned} else {copied}\n@println(owned())}", .use_after_move);
}

test "mixed callable result producer preserves reusable owning and terminal result policies" {
    const make = "let make: (items: []int) -> () -> uint = () -> uint {@len(items)}\n";
    const prefix = make ++ "let main: (flag: bool) = {let selected = if flag {make([1])} else {() -> uint {0}}\n";
    try testOwnerBorrowSource(prefix ++ "@println(selected(), selected())}", null);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(selected)\n}", error.UnclonableClosure);
    try testOwnerBorrowSource(prefix ++ "let moved = selected\n@println(selected())}", .use_after_move);
    try testOwnerBorrowSource("let main: (flag: bool) = {let selected = if flag {@panic(\"stop\")} else {() -> int {1}}\nlet copy = @clone(selected)\n@println(selected(), copy())}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let data = [1]\nlet selected = loop {let inner = loop {break () -> []int {data}}\nif flag {break () -> []int {[2]}}\nbreak () -> []int {[3]}}\nlet copy = @clone(selected)\n@println(selected(), copy())}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let data = [1]\nlet selected = loop {if flag {break () -> []int {data}}\nbreak () -> []int {[2]}}\n@println(selected(), selected())}", .use_after_move);
}

test "mixed callable result producer retains borrowed and exclusive provenance" {
    const prefix = "let main: (flag: bool) = {let data = [1]\nlet selected = if flag {() -> uint {@len(data)}} else {() -> uint {0}}\n";
    try testOwnerBorrowSource(prefix ++ "let copy = @clone(selected)\nlet moved = data\n@println(copy())}", .borrowed);
    try testOwnerBorrowSource(prefix ++ "@println(selected())\nlet moved = data\n@println(moved)}", null);
    const make = "let make: (items: []int) -> () -> uint = () -> uint {@len(items)}\n";
    try testOwnerBorrowSource(make ++ "let main: (flag: bool) = {let data = [1]\nlet selected = if flag {make([2])} else {() -> uint {@len(data)}}\n@println(selected(), selected())\nlet moved = data\n@println(moved)}", null);
    const exclusive = "let main: (flag: bool) = {let mut n = 0\nlet selected = if flag {() -> int {n += 1\nn}} else {() -> int {0}}\n";
    try testOwnerBorrowSource(exclusive ++ "@println(selected(), selected())}", null);
    try testOwnerBorrowSource(exclusive ++ "n = 2\n@println(selected())}", .borrowed);
    try testProducerError(std.testing.allocator, exclusive ++ "let copy = @clone(selected)\n}", error.UnclonableClosure);
}

test "mixed callable result producer retains callback and stable storage restrictions" {
    const helpers = "let once: (f: () -> []int) = {@println(f())}\nlet twice: (f: () -> []int) = {@println(f(), f())}\n";
    try testProducerError(std.testing.allocator, helpers ++ "let main: (flag: bool) = {let selected = if flag {once} else {twice}\n}", error.UnresolvedOwnership);
    const argument = helpers ++ "let main: (flag: bool) = {let data = [1]\nlet selected = if flag {() -> []int {data}} else {() -> []int {[2]}}\n";
    try testOwnerBorrowSource(argument ++ "once(selected)}", null);
    try testProducerError(std.testing.allocator, argument ++ "twice(selected)}", error.IncompatibleCallback);
    try testOwnerBorrowSource("let main: (flag: bool) = {let data = [1]\nlet mut selected = if flag {() -> []int {data}} else {() -> []int {[2]}}\nselected = () -> []int {[3]}\n@println(selected())}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let data = [1]\nlet selected = if flag {() -> []int {data}} else {() -> []int {[2]}}\nlet callbacks = [selected]\nloop callback in callbacks {@println(callback())}\n}", null);
}

test "narrow callable replacement producer retains destination move one shot and clone bounds" {
    const prefix = "let main: () = {let data = [1]\nlet mut callback = () -> []int {data}\ncallback = () -> []int {[2]}\n";
    try testOwnerBorrowSource(prefix ++ "@println(callback())}", null);
    try testOwnerBorrowSource(prefix ++ "@println(callback(), callback())}", .use_after_move);
    try testOwnerBorrowSource(prefix ++ "let moved = callback\n@println(callback())}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(callback)\n}", error.UnclonableClosure);
    try testOwnerBorrowSource("let main: () = {let data = [1]\nlet mut callback = () -> []int {data}\n@println(callback())\nlet replacement = () -> []int {[2]}\ncallback = replacement\n@println(callback(), replacement())}", null);
    const make = "let make: (items: []int) -> () -> []int = () -> []int {@clone(items)}\n";
    try testOwnerBorrowSource(make ++ "let main: () = {let data = [1]\nlet mut callback = () -> []int {data}\ncallback = make([2])\n@println(callback(), callback())}", .use_after_move);
}

test "narrow callable replacement producer preserves bounds across conditional and loop writes" {
    const prefix = "let main: (again: bool) = {let data = [1]\nlet mut callback = () -> []int {data}\n";
    try testOwnerBorrowSource(prefix ++ "if again {callback = () -> []int {[2]}}\n@println(callback())}", null);
    try testOwnerBorrowSource(prefix ++ "loop again {callback = () -> []int {[2]}\n@println(callback())}\n}", null);
    try testOwnerBorrowSource(prefix ++ "loop again {if again {callback = () -> []int {[2]}}\n@println(callback())}\n}", .use_after_move);
    try testOwnerBorrowSource(prefix ++ "let old = callback\ncallback = () -> []int {[2]}\n@println(old(), callback())}", null);
}

test "narrow callable replacement producer retains field and exclusive permissions" {
    const prefix = "let R = struct {callback: () -> []int, other: []int,}\nlet main: () = {let data = [1]\nlet mut record = R.[callback = () -> []int {data}, other = [2]]\nrecord.callback = () -> []int {[3]}\n";
    try testOwnerBorrowSource(prefix ++ "@println(record.callback(), record.other)}", null);
    try testOwnerBorrowSource(prefix ++ "@println(record.callback(), record.callback())}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(record.callback)\n}", error.UnclonableClosure);
    const exclusive = "let main: () = {let mut n = 0\nlet mut callback = () -> int {n += 1\nn}\ncallback = () -> int {2}\n";
    try testOwnerBorrowSource(exclusive ++ "@println(callback(), callback())}", null);
    try testProducerError(std.testing.allocator, exclusive ++ "let copy = @clone(callback)\n}", error.UnclonableClosure);
}

test "narrow callable replacement producer rejects weaker and incompatible capabilities" {
    try testProducerError(std.testing.allocator, "let main: () = {let data = [1]\nlet mut callback = () -> []int {[2]}\ncallback = () -> []int {data}\n}", error.UnresolvedOwnership);
    const make = "let make: (items: []int) -> () -> []int = () -> []int {@clone(items)}\n";
    try testProducerError(std.testing.allocator, make ++ "let main: () = {let data = [1]\nlet mut callback = make([2])\ncallback = () -> []int {data}\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let main: () = {let data = [1]\nlet mut callback = () -> uint {0}\ncallback = () -> uint {@len(data)}\n}", error.UnresolvedOwnership);
    const helpers = "let once: (f: () -> []int) = {@println(f())}\nlet twice: (f: () -> []int) = {@println(f(), f())}\n";
    try testProducerError(std.testing.allocator, helpers ++ "let main: () = {let mut callback = once\ncallback = twice\n}", error.UnresolvedOwnership);
}

test "narrow record replacement producer retains destination field and whole value bounds" {
    const prefix = "let Job = struct {run: () -> []int, id: int,}\nlet main: () = {let data = [1]\nlet mut job = Job.[run = () -> []int {data}, id = 1]\nlet replacement = Job.[run = () -> []int {[2]}, id = 2]\njob = replacement\n";
    try testOwnerBorrowSource(prefix ++ "@println(job.run(), replacement.run(), replacement.run(), job.id)}", null);
    try testOwnerBorrowSource(prefix ++ "@println(job.run(), job.run())}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(job)\n}", error.UnclonableClosure);
    try testOwnerBorrowSource(prefix ++ "let moved = job\n@println(job.id)}", .use_after_move);
    try testOwnerBorrowSource(prefix ++ "@println(job.run())\njob = replacement\n@println(job.run())}", null);
    try testOwnerBorrowSource("let Job = struct {run: () -> []int, id: int,}\nlet main: () = {let data = [1]\nlet mut job = Job.[run = () -> []int {data}, id = 1]\nlet old = job\njob = Job.[run = () -> []int {[2]}, id = 2]\n@println(old.run(), job.run())}", null);
}

test "narrow record replacement producer retains nested struct and field bounds" {
    const prefix = "let Inner = struct {run: () -> []int,}\nlet Outer = struct {inner: Inner, id: int,}\nlet main: () = {let data = [1]\nlet mut job = Outer.[inner = Inner.[run = () -> []int {data}], id = 1]\n";
    try testOwnerBorrowSource(prefix ++ "job = Outer.[inner = Inner.[run = () -> []int {[2]}], id = 2]\n@println(job.inner.run(), job.id)}", null);
    try testOwnerBorrowSource(prefix ++ "job.inner = Inner.[run = () -> []int {[2]}]\n@println(job.inner.run(), job.inner.run())}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "job.inner = Inner.[run = () -> []int {[2]}]\nlet copy = @clone(job.inner)\n}", error.UnclonableClosure);
}

test "narrow record replacement producer preserves stable bounds across control flow" {
    const prefix = "let Job = struct {run: () -> []int, id: int,}\nlet main: (again: bool) = {let data = [1]\nlet mut job = Job.[run = () -> []int {data}, id = 1]\n";
    try testOwnerBorrowSource(prefix ++ "if again {job = Job.[run = () -> []int {[2]}, id = 2]}\n@println(job.run(), job.id)}", null);
    try testOwnerBorrowSource(prefix ++ "loop again {job = Job.[run = () -> []int {[2]}, id = 2]\n@println(job.run())}\n}", null);
    try testOwnerBorrowSource(prefix ++ "loop again {if again {job = Job.[run = () -> []int {[2]}, id = 2]}\n@println(job.run())}\n}", .use_after_move);
}

test "narrow record replacement producer rejects weaker callable and borrowing policies" {
    const copied = "let Job = struct {run: () -> []int, id: int,}\nlet main: () = {let data = [1]\nlet mut job = Job.[run = () -> []int {[2]}, id = 2]\njob = Job.[run = () -> []int {data}, id = 1]\n}";
    try testProducerError(std.testing.allocator, copied, error.UnresolvedOwnership);
    const borrowed = "let make: (data: []int) -> () -> uint = () -> uint {@len(data)}\nlet Job = struct {run: () -> uint,}\nlet main: () = {let data = [1]\nlet mut job = Job.[run = make([2])]\njob = Job.[run = () -> uint {@len(data)}]\n}";
    try testProducerError(std.testing.allocator, borrowed, error.UnresolvedOwnership);
    const contracts = "let once: (f: () -> []int) = {@println(f())}\nlet twice: (f: () -> []int) = {@println(f(), f())}\nlet Job = struct {run: (f: () -> []int),}\nlet main: () = {let mut job = Job.[run = once]\njob = Job.[run = twice]\n}";
    try testProducerError(std.testing.allocator, contracts, error.UnresolvedOwnership);
}

fn testNarrowRecordReplacementAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 64, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{.{ .name = "run", .ty = t.callback, .span = span }});
    const plain = try t.ir.addFunction("plain", t.callback, span);
    try t.ir.publishFunctionBody(plain, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const borrowed = try t.ir.addFunction("borrowed", t.callback, span);
    t.ir.functions.items[@backingInt(borrowed)].is_closure = true;
    t.ir.functions.items[@backingInt(borrowed)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(borrowed, &.{
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(0)}, .newline = true } } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
    }, @fromBackingInt(2));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("main", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.callback, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(0)} } } },
        .{ .ty = record, .span = span, .op = .{ .record_init = &.{@fromBackingInt(1)} } },
        .{ .ty = record, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = plain } },
        .{ .ty = record, .span = span, .op = .{ .record_init = &.{@fromBackingInt(5)} } },
        .{ .ty = t.unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(3), .value = @fromBackingInt(6) } } },
        .{ .ty = record, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.callback, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(8), .index = 0 } } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(9) } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(10) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(11), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(12)}, .newline = true } } },
    }, @fromBackingInt(13));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const target = produced.values[3].?;
    try std.testing.expectEqual(Ownership.Transfer.move, try produced.transferForPlace(&ownership, target));
    const field = produced.fields.get(.{ .parent = target, .field = 0 }).?;
    const facts = produced.callables.get(field).?;
    try std.testing.expect(facts.one_shot and !facts.cloneable and facts.transfer == .move);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(t.ir.getFunction(function).?.body.?.instructions)[5];
    const saved = instruction.op;
    instruction.op = .{ .closure_init = .{ .function = borrowed, .captures = &.{@fromBackingInt(4)} } };
    defer instruction.op = saved;
    try expectOwnerAssertionError(error.UnresolvedOwnership, t.ir.verify());
    try expectOwnerAssertionError(error.UnresolvedOwnership, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "narrow record replacement producer publication reverification and OOM" {
    try testNarrowRecordReplacementAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNarrowRecordReplacementAllocation, .{});
}

fn testNarrowCallableReplacementAllocation(allocator: std.mem.Allocator, owning: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const plain = try t.ir.addFunction("plain", t.callback, span);
    try t.ir.publishFunctionBody(plain, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const borrowed = try t.ir.addFunction("borrowed", t.callback, span);
    t.ir.functions.items[@backingInt(borrowed)].is_closure = true;
    t.ir.functions.items[@backingInt(borrowed)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(borrowed, &.{
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(0)}, .newline = true } } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
    }, @fromBackingInt(2));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("main", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.callback, .span = span, .op = if (owning) .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(0)} } } else .{ .function_ref = plain } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = plain } },
        .{ .ty = t.unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(2), .value = @fromBackingInt(4) } } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(6), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(7)}, .newline = true } } },
    }, @fromBackingInt(8));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const facts = produced.callables.get(produced.values[2].?).?;
    try std.testing.expectEqual(if (owning) Ownership.Transfer.move else .copy, facts.transfer);
    try std.testing.expectEqual(owning, facts.one_shot);
    try std.testing.expectEqual(!owning, facts.cloneable);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(t.ir.getFunction(function).?.body.?.instructions)[4];
    const saved = instruction.op;
    instruction.op = .{ .closure_init = .{ .function = borrowed, .captures = &.{@fromBackingInt(3)} } };
    defer instruction.op = saved;
    try expectOwnerAssertionError(error.UnresolvedOwnership, t.ir.verify());
    try expectOwnerAssertionError(error.UnresolvedOwnership, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "narrow callable replacement producer publication reverification and OOM" {
    for ([_]bool{ false, true }) |owning| {
        try testNarrowCallableReplacementAllocation(std.testing.allocator, owning);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNarrowCallableReplacementAllocation, .{owning});
    }
}

fn testMixedCallableResultAllocation(allocator: std.mem.Allocator, looping: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const copied = try t.ir.addFunction("copied", t.callback, span);
    try t.ir.publishFunctionBody(copied, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{t.boolean}, .result = t.unit } });
    const function = try t.ir.addFunction("main", signature, span);
    var code: [18]Ir.Instruction = undefined;
    code[0] = .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 0 } };
    code[1] = .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } };
    code[2] = .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } };
    code[3] = .{ .ty = t.callback, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(1)} } } };
    code[4] = .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } };
    code[5] = .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } };
    const merge: usize = if (looping) 10 else 8;
    const right: usize = if (looping) 9 else 7;
    if (looping) {
        code[6] = .{ .ty = t.boolean, .span = span, .op = .{ .unary = .{ .op = .bool_not, .operand = @fromBackingInt(0) } } };
        code[7] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(4) } };
        code[8] = .{ .ty = t.unit, .span = span, .op = .{ .loop_break = @fromBackingInt(7) } };
        code[9] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(4) } };
        code[10] = .{ .ty = t.callback, .span = span, .op = .{ .loop = .{ .condition_start = 6, .body_start = 7, .condition = @fromBackingInt(6), .body = @fromBackingInt(8), .else_start = 9, .else_value = @fromBackingInt(9) } } };
    } else {
        code[6] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(4) } };
        code[7] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(4) } };
        code[8] = .{ .ty = t.callback, .span = span, .op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 6, .else_start = 7, .then_value = @fromBackingInt(6), .else_value = @fromBackingInt(7) } } };
    }
    code[merge + 1] = .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(@intCast(merge)) } };
    code[merge + 2] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(@intCast(merge + 1)) } };
    code[merge + 3] = .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(@intCast(merge + 2)), .args = &.{} } } };
    const first = [_]Ir.ValueId{@fromBackingInt(@intCast(merge + 3))};
    code[merge + 4] = .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &first, .newline = true } } };
    code[merge + 5] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(@intCast(merge + 1)) } };
    code[merge + 6] = .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(@intCast(merge + 5)), .args = &.{} } } };
    const second = [_]Ir.ValueId{@fromBackingInt(@intCast(merge + 6))};
    code[merge + 7] = .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &second, .newline = true } } };
    try t.ir.publishFunctionBody(function, code[0 .. merge + 8], @fromBackingInt(@intCast(merge + 7)));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(t.ir.getFunction(function).?.body.?.instructions)[right];
    instruction.op.local_load = @fromBackingInt(5);
    defer instruction.op.local_load = @fromBackingInt(4);
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "mixed callable result producer publication reverification and OOM" {
    for ([_]bool{ false, true }) |looping| {
        try testMixedCallableResultAllocation(std.testing.allocator, looping);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMixedCallableResultAllocation, .{looping});
    }
}

fn testProducerError(allocator: std.mem.Allocator, source: []const u8, expected: anyerror) !void {
    var module = try Module.init(allocator, "callable-rejection.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verifyStructure();
    var ownership = try Ownership.init(allocator, &sema.ir);
    defer ownership.deinit();
    for (sema.ir.functions.items) |function| {
        if (!std.mem.eql(u8, function.name, "main")) continue;
        var unexpected = AccessProducer.init(allocator, &sema.ir, &ownership, function.body.?) catch |err| {
            if (err == error.OutOfMemory) return err;
            try std.testing.expectEqual(expected, err);
            return;
        };
        unexpected.deinit();
        return error.ExpectedProducerError;
    }
    return error.MissingMain;
}

fn testCopySnapshotAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.boolean } });
    const no = try t.ir.internConstant(.{ .ty = t.boolean, .value = .{ .boolean = false } });
    const function = try t.ir.addFunction("copy_snapshots", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = t.boolean, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.boolean, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = no } },
        .{ .ty = t.unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(1), .value = @fromBackingInt(3) } } },
        .{ .ty = t.boolean, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.boolean, .span = span, .op = .{ .binary = .{ .op = .eq, .lhs = @fromBackingInt(2), .rhs = @fromBackingInt(5) } } },
    }, @fromBackingInt(6));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var producer = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer producer.deinit();
    try std.testing.expect(producer.values[1] != producer.values[2]);
    try std.testing.expect(producer.values[1] != producer.values[5]);
    try std.testing.expect(producer.values[2] != producer.values[5]);
    var reads = false;
    for (producer.accesses.items) |access| {
        if (@backingInt(access.at) == 2 and access.place == producer.values[1].? and access.kind == .read) reads = true;
        if (@backingInt(access.at) == 6) try std.testing.expect(access.place != producer.values[1].?);
    }
    try std.testing.expect(reads);
    try t.ir.setMoveAssertions(function, .{ .places = producer.places.items, .accesses = producer.accesses.items, .reference_loans = producer.reference_loans.items, .callback_contracts = true });
    try t.ir.verify();
}

test "copy load ownership producer snapshots read at evaluation time under OOM" {
    try testCopySnapshotAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCopySnapshotAllocation, .{});
    try testOwnerBorrowSource("let R = struct {n: int,}\nlet main: () = {let mut r = R.[n = 1]\nlet saved = r\nr = R.[n = 2]\n@println(saved.n, r.n)}", null);
}

test "borrowed struct callable loans follow copies clones and nested fields" {
    const prefix = "let H = struct {run: () -> uint, tag: int,}\nlet Outer = struct {inner: H,}\n";
    try testOwnerBorrowSource(prefix ++ "let main: () -> int = {let mut items = [1]\nlet get = () -> uint {@len(items)}\nlet h = H.[run = get, tag = 7]\nh.tag}", null);
    try testOwnerBorrowSource(prefix ++ "let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet h = H.[run = get, tag = 0]\nlet saved = h\nlet copy = @clone(h)\n@println(h.run(), saved.run(), copy.run())\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource(prefix ++ "let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet h = Outer.[inner = H.[run = get, tag = 0]]\nlet moved = items\n@println(h.inner.run(), moved)}", .borrowed);
    try testOwnerBorrowSource(prefix ++ "let main: () = {let a = [1]\nlet b = [2]\nlet fa = () -> uint {@len(a)}\nlet fb = () -> uint {@len(b)}\nlet mut h = H.[run = fa, tag = 0]\nh = H.[run = fb, tag = 1]\nlet moved = a\n@println(h.run(), moved)}", null);
    try testOwnerBorrowSource(prefix ++ "let main: () = {let a = [1]\nlet b = [2]\nlet fa = () -> uint {@len(a)}\nlet fb = () -> uint {@len(b)}\nlet mut h = H.[run = fa, tag = 0]\nlet saved = h\nh = H.[run = fb, tag = 1]\nlet moved = a\n@println(saved.run(), h.run(), moved)}", .borrowed);
    try testProducerError(std.testing.allocator, prefix ++ "let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet h = H.[run = get, tag = 0]\nlet values = [h]\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, prefix ++ "let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet h = H.[run = get, tag = 0]\nlet p = &h\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, prefix ++ "let inspect: (h: H) = {@println(h.run())}\nlet main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet h = H.[run = get, tag = 0]\ninspect(h)\n}", error.UnsupportedOwnershipOperation);
}

test "borrowed struct callable loans preserve exclusive environment ownership" {
    const prefix = "let H = struct {run: () -> int, tag: int,}\n";
    try testOwnerBorrowSource(prefix ++ "let main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\nlet h = H.[run = increment, tag = 0]\n@println(h.run(), h.run(), h.tag)\n@println(count)}", null);
    try testOwnerBorrowSource(prefix ++ "let main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\nlet h = H.[run = increment, tag = 0]\nlet moved = h\n@println(h.tag, moved.run())}", .use_after_move);
    try testOwnerBorrowSource(prefix ++ "let main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\nlet h = H.[run = increment, tag = 0]\n@println(count, h.run())}", .borrowed);
    try testProducerError(std.testing.allocator, prefix ++ "let main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\nlet h = H.[run = increment, tag = 0]\nlet copy = @clone(h)\n}", error.UnclonableClosure);
}

test "borrowed struct callable loans reject untracked updates calls and formatting" {
    const prefix = "let H = struct {run: () -> uint,}\n";
    try testProducerError(std.testing.allocator, prefix ++ "let main: () = {let a = [1]\nlet b = [2]\nlet fa = () -> uint {@len(a)}\nlet fb = () -> uint {@len(b)}\nlet mut h = H.[run = fa]\nh.run = fb\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let H = struct {run: () -> uint,\n@[stringify]\nlet format: (self: H) -> str = \"holder\"\n}\nlet main: () = {let items = [1]\nlet f = () -> uint {@len(items)}\nlet h = H.[run = f]\n@println(h)}", error.UnsupportedOwnershipOperation);
}

fn testBorrowedStructAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const inner_type = try t.ir.internType(.{ .record = .{ .identity = 80, .fields = &.{} } });
    try t.ir.setRecordFields(inner_type, &.{.{ .name = "run", .ty = signature, .span = span }});
    const outer_type = try t.ir.internType(.{ .record = .{ .identity = 81, .fields = &.{} } });
    try t.ir.setRecordFields(outer_type, &.{.{ .name = "inner", .ty = inner_type, .span = span }});
    for ([_]bool{ false, true }) |exclusive| {
        const closure = try t.ir.addFunction(if (exclusive) "exclusive_record_callback" else "shared_record_callback", signature, span);
        t.ir.functions.items[@backingInt(closure)].is_closure = true;
        t.ir.functions.items[@backingInt(closure)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.boolean, .mutable = true }});
        try t.ir.publishFunctionBody(closure, &.{
            .{ .ty = t.boolean, .span = span, .op = .{ .capture_cell = 0 }, .boxed = true },
            .{ .ty = t.boolean, .span = span, .op = if (exclusive) .{ .constant = t.yes } else .{ .local_load = @fromBackingInt(0) } },
            .{ .ty = t.unit, .span = span, .op = if (exclusive)
                .{ .local_store = .{ .slot = @fromBackingInt(0), .value = @fromBackingInt(1) } }
            else
                .{ .print = .{ .args = &.{@fromBackingInt(1)}, .newline = true } } },
        }, @fromBackingInt(2));
        const main = try t.ir.addFunction(if (exclusive) "exclusive_record_caller" else "shared_record_caller", signature, span);
        try t.ir.publishFunctionBody(main, &.{
            .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
            .{ .ty = t.boolean, .span = span, .op = .{ .local_slot = @fromBackingInt(0) }, .boxed = true },
            .{ .ty = signature, .span = span, .op = .{ .closure_init = .{ .function = closure, .captures = &.{@fromBackingInt(1)} } } },
            .{ .ty = inner_type, .span = span, .op = .{ .record_init = &.{@fromBackingInt(2)} } },
            .{ .ty = outer_type, .span = span, .op = .{ .record_init = &.{@fromBackingInt(3)} } },
            .{ .ty = outer_type, .span = span, .op = .{ .local_slot = @fromBackingInt(4) } },
            .{ .ty = outer_type, .span = span, .op = .{ .local_load = @fromBackingInt(5) } },
            .{ .ty = inner_type, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(6), .index = 0 } } },
            .{ .ty = signature, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(7), .index = 0 } } },
            .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(8), .args = &.{} } } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(8), .args = &.{} } } },
            .{ .ty = t.boolean, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(12)}, .newline = true } } },
        }, @fromBackingInt(13));
        var ownership = try Ownership.init(allocator, &t.ir);
        defer ownership.deinit();
        var producer = try AccessProducer.initFunction(allocator, &t.ir, &ownership, main);
        defer producer.deinit();
        try std.testing.expect(try producer.hasBorrowedCallable(&t.ir, producer.values[5].?, 0));
        const field = try producer.callable(@fromBackingInt(8));
        try std.testing.expect(field.borrowed);
        try std.testing.expectEqual(exclusive, field.exclusive);
        const assertions: Ir.MoveAssertions = .{ .places = producer.places.items, .accesses = producer.accesses.items, .reference_loans = producer.reference_loans.items, .closure_loans = producer.closure_loans.items, .callback_contracts = true };
        try t.ir.setMoveAssertions(main, assertions);
        try t.ir.verify();
        const retained = t.ir.getFunction(main).?.move_assertions.?;
        const code = @constCast(t.ir.getFunction(main).?.body.?.instructions);
        code[10].op = .{ .local_store = .{ .slot = @fromBackingInt(1), .value = @fromBackingInt(0) } };
        defer code[10].op = .{ .constant = t.unit_value };
        try expectOwnerAssertionError(error.BorrowConflict, t.ir.verify());
        try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(main, assertions));
        try std.testing.expectEqual(retained.closure_loans.ptr, t.ir.getFunction(main).?.move_assertions.?.closure_loans.ptr);
    }
}

test "borrowed struct callable loans publish and reverify nested environments under OOM" {
    try testBorrowedStructAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testBorrowedStructAllocation, .{});
}

test "shared mutable cell closure loans allow reads copies and coexistence" {
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet read = () -> int {count}\nlet other = () -> int {count}\nlet copy = @clone(read)\n@println(count, read(), other(), copy())\ncount = 2\n@println(count)}", null);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet read = () -> int {count}\ncount = 1\n@println(read())}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet read = () -> int {count}\nlet copy = @clone(read)\n@println(read())\ncount = 1\n@println(copy())}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet read = () -> int {count}\nlet increment = () {count += 1}\n@println(read())\nincrement()}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet read = () -> int {count}\n@println(read())\nlet increment = () {count += 1}\nincrement()\n@println(count)}", null);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () {count += 1}\nlet read = () -> int {count}\nincrement()\n@println(read())}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut values: []mut int = [1]\nlet read = () -> uint {@len(values)}\n@println(read())\nvalues = [2]\n@println(values)}", null);
    try testProducerError(std.testing.allocator, "let main: () -> () -> int = {let mut count: int = 0\n() -> int {count}}", error.EscapingBorrowedCapture);
}

test "escaping mutable capture ownership remains deferred without implicit detachment" {
    for ([_][]const u8{
        "let main: () -> () -> int = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\n@println(increment())\n@println(count)\nincrement}",
        "let main: () -> () -> int = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\nreturn increment}",
        "let Holder = struct {run: () -> int,}\nlet main: () -> Holder = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\nHolder.[run = increment]}",
        "let main: () -> () -> int = {let mut count: int = 0\nlet read = () -> int {count}\n@clone(read)}",
    }) |source| try testProducerError(std.testing.allocator, source, error.EscapingBorrowedCapture);
}

fn testSharedMutableCellAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.boolean } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const getter = try t.ir.addFunction("shared_cell_getter", callback, span);
    t.ir.functions.items[@backingInt(getter)].is_closure = true;
    t.ir.functions.items[@backingInt(getter)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.boolean, .mutable = true }});
    try t.ir.publishFunctionBody(getter, &.{
        .{ .ty = t.boolean, .span = span, .op = .{ .capture_cell = 0 }, .boxed = true },
        .{ .ty = t.boolean, .span = span, .op = .{ .local_load = @fromBackingInt(0) } },
    }, @fromBackingInt(1));
    const main = try t.ir.addFunction("shared_cell_caller", signature, span);
    try t.ir.publishFunctionBody(main, &.{
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = t.boolean, .span = span, .op = .{ .local_slot = @fromBackingInt(0) }, .boxed = true },
        .{ .ty = callback, .span = span, .op = .{ .closure_init = .{ .function = getter, .captures = &.{@fromBackingInt(1)} } } },
        .{ .ty = callback, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = callback, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.boolean, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.boolean, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{ @fromBackingInt(5), @fromBackingInt(7) }, .newline = true } } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    }, @fromBackingInt(9));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var producer = try AccessProducer.initFunction(allocator, &t.ir, &ownership, main);
    defer producer.deinit();
    const facts = producer.callables.get(producer.values[2].?).?;
    try std.testing.expect(!facts.exclusive and facts.borrowed and facts.cloneable);
    try std.testing.expectEqual(Ownership.Transfer.copy, facts.transfer);
    try std.testing.expectEqual(@as(usize, 1), producer.closure_loans.items.len);
    try std.testing.expect(!producer.closure_loans.items[0].mutable);
    const assertions: Ir.MoveAssertions = .{ .places = producer.places.items, .accesses = producer.accesses.items, .reference_loans = producer.reference_loans.items, .closure_loans = producer.closure_loans.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(main, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(main).?.move_assertions.?;
    const code = @constCast(t.ir.getFunction(main).?.body.?.instructions);
    code[6].op = .{ .local_store = .{ .slot = @fromBackingInt(1), .value = @fromBackingInt(0) } };
    defer code[6].op = .{ .constant = t.unit_value };
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.verify());
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(main, assertions));
    try std.testing.expectEqual(retained.closure_loans.ptr, t.ir.getFunction(main).?.move_assertions.?.closure_loans.ptr);
    try std.testing.expect(!t.ir.getFunction(main).?.move_assertions.?.closure_loans[0].mutable);
}

test "shared mutable cell closure loans persist readonly permission under OOM" {
    try testSharedMutableCellAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSharedMutableCellAllocation, .{});
}

test "exclusive closure loan producer invokes immutable bindings and freezes owners" {
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\n@println(increment(), increment())\n@println(count)}", null);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet saved = count\nlet increment = () {count += 1}\n@println(saved)\nincrement()\n@println(count)}", null);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () {count += 1}\n@println(count)\nincrement()}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\n@println(count, increment())}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\n@println(increment(), count)}", null);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () {count += 1}\ncount = 2\nincrement()}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () {count += 1}\nlet other = () {count += 1}\nincrement()\nother()}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () {count += 1}\nincrement()\nlet other = () {count += 1}\nother()\n@println(count)}", null);
}

test "exclusive closure loan producer preserves moves nesting and callback contracts" {
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () {count += 1}\nlet moved = increment\nmoved()\nmoved()\n@println(count)}", null);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () {count += 1}\nlet moved = increment\nincrement()\nmoved()}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: () = {let mut count: int = 0\nlet increment = () {count += 1}\nlet copy = @clone(increment)\n}", error.UnclonableClosure);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\nlet run = () -> int {increment()}\n@println(run(), run())\n@println(increment(), count)}", null);
    try testOwnerBorrowSource("let main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\nlet run = () -> int {increment()}\n@println(increment(), run())}", .borrowed);
    try testOwnerBorrowSource("let twice: (f: () -> int) = {@println(f(), f())}\nlet main: () = {let mut count: int = 0\nlet increment = () -> int {count += 1\ncount}\ntwice(increment)\n@println(count)}", null);
    try testOwnerBorrowSource("let main: () = {let mut items: []mut int = [1]\nlet increment = () {items[0] += 1}\nincrement()\nincrement()\n@println(items)}", null);
    try testProducerError(std.testing.allocator, "let main: () -> () -> int = {let mut count: int = 0\n() -> int {count += 1\ncount}}", error.EscapingBorrowedCapture);
}

fn testExclusiveClosureAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const setter = try t.ir.addFunction("exclusive_setter", signature, span);
    t.ir.functions.items[@backingInt(setter)].is_closure = true;
    t.ir.functions.items[@backingInt(setter)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.boolean, .mutable = true }});
    try t.ir.publishFunctionBody(setter, &.{
        .{ .ty = t.boolean, .span = span, .op = .{ .capture_cell = 0 }, .boxed = true },
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = t.unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(0), .value = @fromBackingInt(1) } } },
    }, @fromBackingInt(2));
    const main = try t.ir.addFunction("exclusive_caller", signature, span);
    try t.ir.publishFunctionBody(main, &.{
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = t.boolean, .span = span, .op = .{ .local_slot = @fromBackingInt(0) }, .boxed = true },
        .{ .ty = signature, .span = span, .op = .{ .closure_init = .{ .function = setter, .captures = &.{@fromBackingInt(1)} } } },
        .{ .ty = signature, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = signature, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } } },
        .{ .ty = t.boolean, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(6)}, .newline = true } } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    }, @fromBackingInt(9));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var summary = try CaptureSummary.init(allocator, &t.ir, &ownership, setter);
    defer summary.deinit();
    try std.testing.expect(summary.exclusive and !summary.one_shot and !summary.cloneable);
    var producer = try AccessProducer.initFunction(allocator, &t.ir, &ownership, main);
    defer producer.deinit();
    const facts = producer.callables.get(producer.values[2].?).?;
    try std.testing.expect(facts.exclusive and facts.borrowed and !facts.one_shot and !facts.cloneable);
    try std.testing.expectEqual(Ownership.Transfer.move, facts.transfer);
    try std.testing.expectEqual(@as(usize, 1), producer.closure_loans.items.len);
    try std.testing.expect(producer.closure_loans.items[0].mutable);
    const assertions: Ir.MoveAssertions = .{ .places = producer.places.items, .accesses = producer.accesses.items, .reference_loans = producer.reference_loans.items, .closure_loans = producer.closure_loans.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(main, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(main).?.move_assertions.?;
    try std.testing.expect(retained.closure_loans[0].mutable);
    const code = @constCast(t.ir.getFunction(main).?.body.?.instructions);
    code[8].op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } };
    defer code[8].op = .{ .constant = t.unit_value };
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.verify());
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(main, assertions));
    var table_only = assertions;
    table_only.callback_contracts = false;
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(main, table_only));
    try std.testing.expectEqual(retained.closure_loans.ptr, t.ir.getFunction(main).?.move_assertions.?.closure_loans.ptr);
    try std.testing.expect(t.ir.getFunction(main).?.move_assertions.?.closure_loans[0].mutable);
}

test "exclusive closure loan producer metadata persistence and rechecked lifetime under OOM" {
    try testExclusiveClosureAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testExclusiveClosureAllocation, .{});
}

test "local closure loan producer tracks reads copies clones and last use" {
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet alias = get\nlet copy = @clone(get)\n@println(get(), alias(), copy())\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet moved = items\n@println(get(), moved)}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet copy = @clone(get)\n@println(get())\nlet moved = items\n@println(copy(), moved)}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let items: []mut int = [1]\nlet get = () -> uint {@len(items)}\nitems[0] = 2\n@println(get())}", .borrowed);
    try testOwnerBorrowSource("let once: (f: () -> uint) = {@println(f())}\nlet main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nonce(get)\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource("let use: (f: () -> uint, items: []int) = {@println(f(), items)}\nlet main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nuse(get, items)}", .borrowed);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet callbacks = [get]\n}", error.UnsupportedOwnershipOperation);
}

test "local closure loan producer handles CFG and transitive captures" {
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [1]\nlet get = () -> uint {@len(items)}\nif flag {@println(get())} else {let moved = items\n@println(moved)}}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [1]\nlet get = () -> uint {@len(items)}\nloop flag {@println(get())}\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [1]\nlet get = () -> uint {@len(items)}\nif flag {let moved = items\n@println(moved)}\n@println(get())}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet outer = () -> uint {get()}\nlet moved = items\n@println(outer(), moved)}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet outer = () -> uint {get()}\n@println(outer())\nlet moved = items\n@println(moved)}", null);
    const factory = "let make: (items: []int) -> () -> uint = () { @len(items) }\n";
    try testOwnerBorrowSource(factory ++ "let main: () = {let get = make([1])\nlet outer = () -> uint {get()}\nlet moved = get\n@println(outer(), moved())}", .borrowed);
    try testOwnerBorrowSource(factory ++ "let main: () = {let get = make([1])\nlet outer = () -> uint {get()}\n@println(outer())\nlet moved = get\n@println(moved(), moved())}", null);
}

test "local closure loan producer rejects untracked function reference carriers" {
    try testProducerError(std.testing.allocator, "let inspect: (f: &() -> uint, n: int) = {@println(f.*(), n)}\nlet main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\ninspect(&get, {let moved = items\n@println(moved)\n0})}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet get = () -> uint {@len(items)}\nlet p = &get\n}", error.UnsupportedOwnershipOperation);
}

test "local closure loan producer follows rebinding and loaded argument snapshots" {
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet fa = () -> uint {@len(a)}\nlet fb = () -> uint {@len(b)}\nlet mut f = fa\nf = fb\nlet moved = a\n@println(f(), moved)}", null);
    try testOwnerBorrowSource("let use: (f: () -> uint, n: int) = {@println(f(), n)}\nlet main: () = {let a = [1]\nlet b = [2]\nlet fa = () -> uint {@len(a)}\nlet fb = () -> uint {@len(b)}\nlet mut f = fa\nuse(f, {f = fb\nlet moved = a\n1})}", .borrowed);
    try testOwnerBorrowSource("let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet fa = () -> uint {@len(a)}\nlet fb = () -> uint {@len(b)}\nlet mut f = fa\nloop flag {f = fb}\nlet moved = a\n@println(f(), moved)}", .borrowed);
    try testOwnerBorrowSource("let main: (flag: bool) = {loop flag {let items = [1]\nlet get = () -> uint {@len(items)}\n@println(get())\nlet moved = items\n@println(moved)}}", null);
}

fn testClosureLoanAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const count = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .unsigned } });
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = count } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const closure = try t.ir.addFunction("borrowed_length", callback, span);
    t.ir.functions.items[@backingInt(closure)].is_closure = true;
    t.ir.functions.items[@backingInt(closure)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(closure, &.{
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = count, .span = span, .op = .{ .array_len = @fromBackingInt(0) } },
    }, @fromBackingInt(1));
    const main = try t.ir.addFunction("local_borrow", signature, span);
    try t.ir.publishFunctionBody(main, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = callback, .span = span, .op = .{ .closure_init = .{ .function = closure, .captures = &.{@fromBackingInt(2)} } } },
        .{ .ty = callback, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } },
        .{ .ty = callback, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
        .{ .ty = count, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(5), .args = &.{} } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(7) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    }, @fromBackingInt(10));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, main);
    defer produced.deinit();
    try std.testing.expectEqual(@as(usize, 1), produced.closure_loans.items.len);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items, .closure_loans = produced.closure_loans.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(main, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(main).?.move_assertions.?;
    try std.testing.expect(retained.closure_loans.ptr != produced.closure_loans.items.ptr);
    var invalid = [_]ClosureLoan{produced.closure_loans.items[0]};
    invalid[0].owner = produced.places.items.len;
    var replacement = assertions;
    replacement.closure_loans = &invalid;
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(main, replacement));
    invalid[0] = produced.closure_loans.items[0];
    invalid[0].origin = @fromBackingInt(2);
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(main, replacement));
    const duplicate = [_]ClosureLoan{ produced.closure_loans.items[0], produced.closure_loans.items[0] };
    replacement.closure_loans = &duplicate;
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(main, replacement));
    try std.testing.expectEqual(retained.closure_loans.ptr, t.ir.getFunction(main).?.move_assertions.?.closure_loans.ptr);
    {
        errdefer std.debug.assert(retained.closure_loans.ptr == t.ir.getFunction(main).?.move_assertions.?.closure_loans.ptr);
        try t.ir.setMoveAssertions(main, assertions);
    }
    const newer = t.ir.getFunction(main).?.move_assertions.?;
    const code = @constCast(t.ir.getFunction(main).?.body.?.instructions);
    code[9] = .{ .ty = count, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(5), .args = &.{} } } };
    defer code[9] = .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } };
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.verify());
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(main, assertions));
    try std.testing.expectEqual(newer.closure_loans.ptr, t.ir.getFunction(main).?.move_assertions.?.closure_loans.ptr);
}

test "local closure loan producer publication metadata last use reverification and OOM" {
    try testClosureLoanAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testClosureLoanAllocation, .{});
}

test "global ownership producer permits reads clones and scoped borrows" {
    const values = "let values: []int = [1, 2, 3]\n";
    try testOwnerBorrowSource(values ++ "let main: () = {@println(values, @len(values), values[0])}", null);
    try testOwnerBorrowSource(values ++ "let main: () -> []int = @clone(values)", null);
    try testOwnerBorrowSource(values ++ "let main: () = {let copy = @clone(values)\nlet again = @clone(values)\n@println(copy, again, values)}", null);
    try testOwnerBorrowSource(values ++ "let main: () = {let view = values[1..]\nlet copy = @clone(view)\n@println(view, copy, values)}", null);

    try testOwnerBorrowSource("let mut counter = 1\nlet main: () -> int = {let saved = counter\ncounter += 1\nsaved}", null);
    try testOwnerBorrowSource("let mut values: []mut int = [1, 2]\nlet main: () = {values[0] = 3\nvalues = [4, 5]\n@println(values)}", null);
}

test "global ownership producer rejects all owned transfers from program storage" {
    const values = "let values: []int = [1, 2, 3]\n";
    for ([_][]const u8{
        "let main: () -> []int = values",
        "let main: () -> []int = {return values}",
        "let main: () = {let moved = values\n@println(moved)}",
        "let take: (items: []int) = {@println(items)}\nlet main: () = take(values)",
        "let main: () = {let nested = [values]\n@println(nested)}",
        "let main: (flag: bool) -> []int = if flag {values} else {[4]}",
        "let main: () -> []int = loop {break values}",
    }) |body| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ values, body });
        defer std.testing.allocator.free(source);
        try testOwnerBorrowSource(source, .move_from_global);
    }
    try testOwnerBorrowSource("let mut values: []int = [1, 2]\nlet main: () -> []int = {values = [3]\nvalues}", .move_from_global);
    const record = "let Record = struct {values: []int, n: int,}\nlet data = Record.[values = [1], n = 2]\n";
    try testOwnerBorrowSource(record ++ "let main: () -> Record = data", .move_from_global);
    try testOwnerBorrowSource(record ++ "let main: () -> []int = data.values", .move_from_global);
    try testOwnerBorrowSource(record ++ "let main: () -> int = data.n", null);
    try testOwnerBorrowSource(record ++ "let main: () -> []int = @clone(data.values)", null);
    try testOwnerBorrowSource("let Message = union {values: []int, none,}\nlet message: Message = .values[[1]]\nlet main: () -> Message = message", .move_from_global);
}

test "global ownership producer canonicalizes storage for live borrowed views" {
    const prefix = "let mut values: []mut int = [1, 2]\nlet main: () = {let view = values[..]\n";
    try testOwnerBorrowSource(prefix ++ "values = [3]\n@println(view)}", .borrowed);

    try testOwnerBorrowSource(prefix ++ "@println(view)\nvalues = [3]\n@println(values)}", null);
    try testOwnerBorrowSource(prefix ++ "@println(view)\nvalues[0] = 3\n@println(values)}", null);
}

fn testGlobalOwnershipAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const init = try t.ir.addFunction("global_init", t.callback, span);
    try t.ir.publishFunctionBody(init, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const global = try t.ir.addGlobal("values", t.array, span, init);
    const borrowed_clone = try t.ir.addFunction("borrowed_clone", t.callback, span);
    try t.ir.publishFunctionBody(borrowed_clone, &.{
        .{ .ty = t.array, .span = span, .op = .{ .global_slot = global } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(0) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(1), .index = null, .mutable = false } } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(2) } },
        .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(3) } },
    }, @fromBackingInt(4));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const main = try t.ir.addFunction("main", signature, span);
    try t.ir.publishFunctionBody(main, &.{
        .{ .ty = t.array, .span = span, .op = .{ .global_slot = global } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = t.array, .span = span, .op = .{ .global_slot = global } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(5)}, .newline = true } } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(4), .value = @fromBackingInt(7) } } },
    }, @fromBackingInt(8));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, main);
    defer produced.deinit();
    try std.testing.expectEqual(produced.values[0], produced.values[4]);
    const root = produced.values[0].?;
    try std.testing.expectEqual(global, produced.places.items[root].global.?);
    try std.testing.expect(produced.places.items[root].initialized);
    try std.testing.expect(produced.values[2] != produced.values[1]);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(main, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(main).?.move_assertions.?;
    const original = produced.places.items[root];
    defer produced.places.items[root] = original;
    produced.places.items[root].global = @fromBackingInt(99);
    try expectOwnerAssertionError(error.InvalidGlobalId, t.ir.setMoveAssertions(main, assertions));
    produced.places.items[root] = original;
    produced.places.items[root].initialized = false;
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(main, assertions));
    produced.places.items[root] = original;
    produced.places.items[root].ty = t.boolean;
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(main, assertions));
    produced.places.items[root] = original;
    const duplicate = try allocator.alloc(Place, produced.places.items.len + 1);
    defer allocator.free(duplicate);
    @memcpy(duplicate[0..produced.places.items.len], produced.places.items);
    duplicate[duplicate.len - 1] = original;
    var invalid = assertions;
    invalid.places = duplicate;
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(main, invalid));
    const code = @constCast(t.ir.getFunction(main).?.body.?.instructions);
    const saved = code[2];
    code[2].op = .{ .local_load = @fromBackingInt(0) };
    defer code[2] = saved;
    try expectOwnerAssertionError(error.MoveFromGlobal, t.ir.verify());
    try expectOwnerAssertionError(error.MoveFromGlobal, t.ir.setMoveAssertions(main, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(main).?.move_assertions.?.places.ptr);
    code[2] = saved;
    var cloned = try AccessProducer.initFunction(allocator, &t.ir, &ownership, borrowed_clone);
    defer cloned.deinit();
    try std.testing.expect(cloned.values[3] != cloned.values[4]);
    try t.ir.setMoveAssertions(borrowed_clone, .{ .places = cloned.places.items, .accesses = cloned.accesses.items, .reference_loans = cloned.reference_loans.items, .callback_contracts = true });
    try t.ir.verify();
}

test "global reference source boundary remains unsupported pending lifetime contracts" {
    for ([_][]const u8{
        "let mut values: []int = [1]\nlet main: () = {let p = &values\np.* = [2]\n}",
        "let R = struct {items: []int,}\nlet mut state = R.[items = [1]]\nlet main: () = {let p = &state\np.items = [2]\n}",
        "let mut a: []int = [1]\nlet mut b: []int = [2]\nlet main: () = {let mut p = &a\np = &b\np.* = [3]\n}",
        "let mut values: []int = [1]\nlet main: () = {let p = &values\nlet old = p.*\np.* = [2]\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "global-reference.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!sema.lowering_complete and module.hasErrors());
        var rejected = false;
        for (module.diagnostics.items) |diagnostic| if (diagnostic.tag == .unsupported_borrow) {
            rejected = true;
        };
        try std.testing.expect(rejected);
    }
}

const GlobalReferenceTarget = enum { whole, field, member };

fn testGlobalReferenceReplacement(allocator: std.mem.Allocator, mode: GlobalReferenceTarget) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 67, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{ .{ .name = "items", .ty = t.array, .span = span }, .{ .name = "other", .ty = t.array, .span = span } });
    const container = if (mode == .whole) t.array else record;
    const init_signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = container } });
    const initializer = try t.ir.addFunction("global_init", init_signature, span);
    try t.ir.publishFunctionBody(initializer, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = container, .span = span, .op = if (mode == .whole) .{ .array_literal = &.{} } else .{ .record_init = &.{ @fromBackingInt(0), @fromBackingInt(1) } } },
    }, @fromBackingInt(2));
    const global = try t.ir.addGlobal("state", container, span, initializer);
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("replace_global", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = container, .span = span, .op = .{ .global_slot = global } },
        .{ .ty = container, .span = span, .op = .{ .local_load = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(0) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(4), .index = null, .mutable = true, .path = if (mode == .field) &.{0} else &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(5) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(6) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(7), .value = @fromBackingInt(8), .path = if (mode == .member) &.{0} else &.{} } } },
        .{ .ty = container, .span = span, .op = .{ .global_slot = global } },
        .{ .ty = container, .span = span, .op = .{ .local_load = @fromBackingInt(10) } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(11)}, .newline = true } } },
    }, @fromBackingInt(12));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const root = produced.values[0].?;
    try std.testing.expectEqual(root, produced.values[10].?);
    try std.testing.expectEqual(global, produced.places.items[root].global.?);
    const target = if (mode == .whole) root else produced.fields.get(.{ .parent = root, .field = 0 }).?;
    var initialized = false;
    for (produced.accesses.items) |access| {
        if (access.kind == .consume) try std.testing.expect(produced.rootPlace(access.place) != root);
        if (@backingInt(access.at) == 9 and access.kind == .initialize and access.place == target) initialized = true;
    }
    try std.testing.expect(initialized);
    const body = t.ir.getFunction(function).?.body.?;
    if (mode != .whole) {
        const ancestor = try BorrowCheck.checkOwnerTransfers(allocator, &t.ir, &ownership, body, produced.places.items, &.{.{ .at = @fromBackingInt(9), .place = root, .kind = .initialize }}, produced.reference_loans.items);
        try std.testing.expectEqual(ConflictKind.borrowed, ancestor.?.kind);
    }
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const print = &@constCast(body.instructions)[12];
    const saved_args = print.op.print.args;
    defer print.op.print.args = saved_args;
    for ([_]Ir.ValueId{ @fromBackingInt(1), @fromBackingInt(8) }) |invalid| {
        print.op.print.args = &.{invalid};
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
    }
    print.op.print.args = saved_args;
    const rhs = &@constCast(body.instructions)[8];
    const saved_rhs = rhs.op;
    defer rhs.op = saved_rhs;
    rhs.op = if (mode == .whole) .{ .local_load = @fromBackingInt(0) } else .{ .field_read = .{ .base = @fromBackingInt(1), .index = 0 } };
    try expectOwnerAssertionError(error.MoveFromGlobal, t.ir.verify());
    try expectOwnerAssertionError(error.MoveFromGlobal, t.ir.setMoveAssertions(function, assertions));
    rhs.op = saved_rhs;
    const store = &@constCast(body.instructions)[9];
    const saved_store = store.*;
    store.* = .{ .ty = if (mode == .member) container else t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(7) } };
    defer store.* = saved_store;
    try t.ir.verifyBodyStructure(function, body);
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.verify());
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "global reference replacement IR publication ownership guards and OOM" {
    for ([_]GlobalReferenceTarget{ .whole, .field, .member }) |mode| {
        try testGlobalReferenceReplacement(std.testing.allocator, mode);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testGlobalReferenceReplacement, .{mode});
    }
}

test "global ownership producer metadata publication reverification and OOM" {
    try testGlobalOwnershipAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testGlobalOwnershipAllocation, .{});
}

test "concat ownership producer consumes both inputs and preserves explicit clones" {
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet joined = a + b\n@println(joined)}", null);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet joined = a + b\n@println(a, joined)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet joined = a + b\n@println(b, joined)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet joined = a + a\n@println(joined)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet joined = @clone(a) + a\n@println(joined)}", null);
    try testOwnerBorrowSource("let main: () = {let a = [[1]]\nlet b = [[2]]\nlet joined = @clone(a) + b\n@println(a, joined)}", null);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet joined = a + [2]\na = [3]\n@println(a, joined)}", null);
    try testOwnerBorrowSource("let values = [1]\nlet main: () -> []int = values + [2]", .move_from_global);
    try testOwnerBorrowSource("let values = [1]\nlet main: () -> []int = @clone(values) + [2]", null);
}

test "concat ownership producer respects fields loans and operand evaluation" {
    const record = "let R = struct {a: []int, b: []int,}\n";
    try testOwnerBorrowSource(record ++ "let main: () = {let r = R.[a = [1], b = [2]]\nlet joined = r.a + [3]\n@println(joined, r.b)}", null);
    try testOwnerBorrowSource(record ++ "let main: () = {let r = R.[a = [1], b = [2]]\nlet joined = r.a + r.b\n@println(joined, r)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet view = a[..]\nlet joined = a + [2]\n@println(view, joined)}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet view = a[..]\n@println(view)\nlet joined = a + [2]\n@println(joined)}", null);
    try testOwnerBorrowSource("let main: () = {let a: []uint = [1]\nlet joined = a + [@len(a)]\n@println(joined)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet joined = a + {a = [9]\n[2]}\n@println(a, joined)}", null);
}

test "concat ownership producer tracks callable cloning and escaping captures" {
    try testOwnerBorrowSource("let main: () = {let n = 1\nlet a = [() -> int {n}]\nlet joined = a + [() -> int {2}]\nlet copy = @clone(joined)\n@println(@len(joined), @len(copy))}", null);
    try testOwnerBorrowSource("let main: () -> []() -> uint = {let items = [1]\n[() -> uint {@len(items)}] + []}", null);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet a = [() -> []int {items}]\nlet joined = a + []\nlet copy = @clone(joined)\n}", error.UnclonableClosure);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet join = () -> []int {a + b}\n@println(join())}", null);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet join = () -> []int {a + b}\n@println(join(), join())}", .use_after_move);
}

fn testConcatOwnershipAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{ t.array, t.array }, .result = t.array } });
    const function = try t.ir.addFunction("concat", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = t.array, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .parameter = 1 } },
        .{ .ty = t.array, .span = span, .op = .{ .array_append = .{ .lhs = @fromBackingInt(0), .rhs = @fromBackingInt(1) } } },
    }, @fromBackingInt(2));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    try std.testing.expect(produced.values[2] != produced.values[0] and produced.values[2] != produced.values[1]);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const code = @constCast(t.ir.getFunction(function).?.body.?.instructions);
    code[2].op.array_append.rhs = @fromBackingInt(0);
    defer code[2].op.array_append.rhs = @fromBackingInt(1);
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "concat ownership producer publication reverification and OOM" {
    try testConcatOwnershipAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testConcatOwnershipAllocation, .{});
}

test "extend ownership producer preserves the target and consumes the source" {
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet b: []mut int = [2]\na += b\n@println(a)\na += [3]\n@println(a)}", null);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet b: []mut int = [2]\na += b\n@println(b)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\na += a\n@println(a)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let mut a = [[1]]\na += @clone(a)\n@println(a)}", null);
    try testOwnerBorrowSource("let main: () = {let mut a: []mut uint = [1]\na += [@len(a)]\n@println(a)}", null);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet mut b = [2]\na += b\nb = [3]\na += b\n@println(a)}", null);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet moved = a\na += [2]\n@println(moved)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\na += {a = [9]\n[2]}\n@println(a)}", .use_after_move);
}

test "extend ownership producer checks globals fields and live loans" {
    try testOwnerBorrowSource("let mut a: []mut int = [1]\nlet main: () = {let b: []mut int = [2]\na += b\n@println(a)}", null);
    try testOwnerBorrowSource("let b: []mut int = [2]\nlet main: () = {let mut a = [1]\na += b\n@println(a)}", .move_from_global);
    const record = "let R = struct {a: []mut int, b: []mut int,}\n";
    try testOwnerBorrowSource(record ++ "let main: () = {let mut r = R.[a = [1], b = [2]]\nr.a += r.b\n@println(r.a)}", null);

    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet view = a[..]\n@println(view)\na += [2]\n@println(a)}", null);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet b: []mut int = [2]\nlet view = b[..]\na += b\n@println(view, a)}", .borrowed);
}

test "extend ownership producer infers exclusive and one shot closure effects" {
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet extend = () {a += [2]}\nextend()\nextend()\n@println(a)}", null);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet extend = () {a += [2]}\n@println(a)\nextend()}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet b: []mut int = [2]\nlet extend = () {a += b}\nextend()\n@println(a)}", null);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet b: []mut int = [2]\nlet extend = () {a += b}\nextend()\nextend()}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: () = {let mut a = [1]\nlet b: []mut int = [2]\nlet extend = () {a += b}\nlet copy = @clone(extend)\n}", error.UnclonableClosure);
}

test "extend ownership producer propagates escaping callable storage" {
    try testOwnerBorrowSource("let mut callbacks: []mut () -> uint = []\nlet main: () = {let items = [1]\nlet other: []mut () -> uint = [() -> uint {@len(items)}]\ncallbacks += other\n@println(@len(callbacks))}", null);
    try testOwnerBorrowSource("let main: () -> []mut () -> uint = {let left = [1]\nlet right = [2]\nlet mut callbacks = [() -> uint {@len(left)}]\nlet other: []mut () -> uint = [() -> uint {@len(right)}]\ncallbacks += other\ncallbacks}", null);
    try testOwnerBorrowSource("let main: () = {let mut callbacks = [() -> int {1}]\ncallbacks += [() -> int {2}]\nlet copy = @clone(callbacks)\n@println(@len(callbacks), @len(copy))}", null);
    try testProducerError(std.testing.allocator, "let main: () -> []mut () -> uint = {let left = [1]\nlet mut right = [2]\nlet mut callbacks = [() -> uint {@len(left)}]\nlet other: []mut () -> uint = [() -> uint {@len(right)}]\ncallbacks += other\ncallbacks}", error.EscapingBorrowedCapture);
    try testProducerError(std.testing.allocator, "let main: () = {let a = [1]\nlet b = [2]\nlet mut callbacks = [() -> []int {a}]\nlet other: []mut () -> []int = [() -> []int {b}]\ncallbacks += other\nlet copy = @clone(callbacks)\n}", error.UnclonableClosure);
}

fn testExtendOwnershipAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const writable = try t.ir.internType(.{ .array = .{ .child = t.boolean, .mutable = true } });
    const view = try t.ir.internType(.{ .array_view = t.boolean });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{ writable, t.array }, .result = t.unit } });
    const function = try t.ir.addFunction("extend", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = writable, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = writable, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .parameter = 1 } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = writable, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .array_extend = .{ .array = @fromBackingInt(4), .rhs = @fromBackingInt(5) } } },
        .{ .ty = writable, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(7)}, .newline = true } } },
    }, @fromBackingInt(8));

    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const code = @constCast(t.ir.getFunction(function).?.body.?.instructions);
    code[7].ty = t.array;
    code[7].op.local_load = @fromBackingInt(3);
    defer {
        code[7].ty = writable;
        code[7].op.local_load = @fromBackingInt(1);
    }
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
    code[7].ty = writable;
    code[7].op.local_load = @fromBackingInt(1);
    const borrowed = try t.ir.addFunction("borrowed_extend", signature, span);
    try t.ir.publishFunctionBody(borrowed, &.{
        .{ .ty = writable, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = writable, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = writable, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = view, .span = span, .op = .{ .array_view_slice = .{ .base = @fromBackingInt(2), .start = null, .end = null } } },
        .{ .ty = t.array, .span = span, .op = .{ .parameter = 1 } },
        .{ .ty = t.unit, .span = span, .op = .{ .array_extend = .{ .array = @fromBackingInt(2), .rhs = @fromBackingInt(4) } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(3)}, .newline = true } } },
    }, @fromBackingInt(6));
    var loaned = try AccessProducer.initFunction(allocator, &t.ir, &ownership, borrowed);
    defer loaned.deinit();
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(borrowed, .{ .places = loaned.places.items, .accesses = loaned.accesses.items, .view_loans = loaned.view_loans.items, .callback_contracts = true }));
}

test "extend ownership producer publication live views reverification and OOM" {
    try testExtendOwnershipAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testExtendOwnershipAllocation, .{});
}

test "clear ownership producer mutates without consuming owned arrays" {
    try testOwnerBorrowSource("let main: () = {let mut items = [1, 2]\n@clear(items)\n@println(items)\n@clear(items)\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource("let main: () = {let mut items = [1, 2]\nlet moved = items\n@clear(items)\n@println(moved)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let mut items = [1, 2]\nlet moved = items\nitems = [3]\n@clear(items)\n@println(items, moved)}", null);
    try testOwnerBorrowSource("let mut values: []mut int = [1, 2]\nlet main: () = {@clear(values)\n@println(values)\nvalues = [3]\n@clear(values)}", null);
    const record = "let R = struct {left: []mut int, right: []int,}\n";
    try testOwnerBorrowSource(record ++ "let main: () = {let mut r = R.[left = [1], right = [2]]\nlet right = r.right\n@clear(r.left)\n@println(r.left, right)}", null);
    try testOwnerBorrowSource(record ++ "let main: () = {let mut r = R.[left = [1], right = [2]]\nlet clear = () {@clear(r.left)}\nlet right = r.right\nclear()\nclear()\n@println(right)}", null);
}

test "clear ownership producer checks views and infers exclusive capture effects" {
    try testOwnerBorrowSource("let main: () = {let mut items = [1]\nlet view = items[..]\n@println(view)\n@clear(items)\n@println(items)}", null);

    try testOwnerBorrowSource("let main: () = {let mut items = [1]\nlet clear = () {@clear(items)}\n@println(items)\nclear()}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let mut items = [1]\nlet clear = () {@clear(items)}\nclear()\n@println(items)}", null);
    try testOwnerBorrowSource("let main: (items: &mut []mut int) = {@clear(items.*)}", null);
    try testOwnerBorrowSource("let R = struct {values: []mut int,}\nlet main: (r: &mut R) = {@clear(r.values)}", null);
}

fn testClearOwnershipAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const array = try t.ir.internType(.{ .array = .{ .child = t.boolean, .mutable = true } });
    const view = try t.ir.internType(.{ .array_view = t.boolean });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{array}, .result = t.unit } });
    const function = try t.ir.addFunction("clear_view", signature, span);
    const clear: Ir.Instruction = .{ .ty = t.unit, .span = span, .op = .{ .array_clear = .{ .target = .{ .slot = @fromBackingInt(1) } } } };
    const print: Ir.Instruction = .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(3)}, .newline = true } } };
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = array, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = view, .span = span, .op = .{ .array_view_slice = .{ .base = @fromBackingInt(2), .start = null, .end = null } } },
        print,
        clear,
    }, @fromBackingInt(5));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .view_loans = produced.view_loans.items, .reference_loans = produced.reference_loans.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const code = @constCast(t.ir.getFunction(function).?.body.?.instructions);
    const saved_print = code[4];
    const saved_clear = code[5];
    code[4] = saved_clear;
    code[5] = saved_print;
    defer {
        code[4] = saved_print;
        code[5] = saved_clear;
    }
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.verify());
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "clear ownership producer publication reverification and OOM" {
    try testClearOwnershipAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testClearOwnershipAllocation, .{});
}

test "field capture ownership producer separates borrowed and moved sibling fields" {
    const pair = "let Pair = struct {left: []int, right: []int,}\n";
    try testOwnerBorrowSource(pair ++ "let main: () = {let pair = Pair.[left = [1], right = [2]]\nlet readLeft = () -> uint {@len(pair.left)}\nlet right = pair.right\n@println(readLeft(), right)}", null);
    try testOwnerBorrowSource(pair ++ "let main: () = {let pair = Pair.[left = [1], right = [2]]\nlet right = pair.right\nlet readLeft = () -> uint {@len(pair.left)}\n@println(readLeft(), right)}", null);
    const prefix = pair ++ "let main: () = {let pair = Pair.[left = [1], right = [2]]\nlet readLeft = () -> uint {@len(pair.left)}\n";
    try testOwnerBorrowSource(prefix ++ "let left = pair.left\n@println(readLeft(), left)}", .borrowed);
    try testOwnerBorrowSource(prefix ++ "let moved = pair\n@println(readLeft(), moved)}", .borrowed);
    try testOwnerBorrowSource(prefix ++ "@println(readLeft())\nlet left = pair.left\n@println(left)}", null);
    try testOwnerBorrowSource(pair ++ "let main: () = {let pair = Pair.[left = [1], right = [2]]\nlet take = () -> []int {pair.left}\nlet right = pair.right\n@println(take(), right)}", null);
    try testOwnerBorrowSource(pair ++ "let main: () = {let pair = Pair.[left = [1], right = [2]]\nlet take = () -> []int {pair.left}\n@println(take(), take())}", .use_after_move);
    try testOwnerBorrowSource(pair ++ "let main: () = {let pair = Pair.[left = [1], right = [2]]\nlet print = () {@println(pair)}\nlet right = pair.right\nprint()\n@println(right)}", .borrowed);
}

test "field capture ownership producer follows nested paths and copied fields" {
    const types = "let Pair = struct {left: []int, right: []int,}\nlet Outer = struct {pair: Pair, n: int,}\n";
    try testOwnerBorrowSource(types ++ "let main: () = {let outer = Outer.[pair = Pair.[left = [1], right = [2]], n = 3]\nlet get = () -> uint {@len(outer.pair.left)}\nlet right = outer.pair.right\n@println(get(), right)}", null);
    try testOwnerBorrowSource(types ++ "let main: () = {let outer = Outer.[pair = Pair.[left = [1], right = [2]], n = 3]\nlet get = () -> uint {@len(outer.pair.left)}\nlet moved = outer.pair\n@println(get(), moved)}", .borrowed);
    try testOwnerBorrowSource(types ++ "let main: () = {let outer = Outer.[pair = Pair.[left = [1], right = [2]], n = 3]\nlet get = () -> int {outer.n}\nlet moved = outer\n@println(get(), moved)}", null);
}

test "field capture ownership producer separates mutable field permissions" {
    const pair = "let Pair = struct {left: int, right: int,}\n";
    try testOwnerBorrowSource(pair ++ "let main: () = {let mut pair = Pair.[left = 1, right = 2]\nlet add = () {pair.left += 1}\npair.right += 1\n@println(pair.right)\nadd()}", null);
    try testOwnerBorrowSource(pair ++ "let main: () = {let mut pair = Pair.[left = 1, right = 2]\nlet add = () {pair.left += 1}\n@println(pair.left)\nadd()}", .borrowed);
    try testOwnerBorrowSource(pair ++ "let main: () = {let mut pair = Pair.[left = 1, right = 2]\nlet add = () {pair.left += 1}\nlet read = () -> int {pair.right}\nadd()\n@println(read())}", null);
    try testOwnerBorrowSource(pair ++ "let main: () = {let mut pair = Pair.[left = 1, right = 2]\nlet read = () -> int {pair.left}\npair.right += 1\n@println(read())}", null);
}

test "field capture ownership producer promotes only selected immutable escaping owners" {
    const pair = "let Pair = struct {left: []int, right: []int,}\n";
    try testOwnerBorrowSource(pair ++ "let main: () -> () -> uint = {let pair = Pair.[left = [1], right = [2]]\nlet get = () -> uint {@len(pair.left)}\nlet right = pair.right\n@println(right)\nget}", null);
    try testOwnerBorrowSource(pair ++ "let main: () -> () -> uint = {let pair = Pair.[left = [1], right = [2]]\nlet get = () -> uint {@len(pair.left)}\nlet left = pair.left\n@println(left)\nget}", .use_after_move);
    try testProducerError(std.testing.allocator, pair ++ "let main: () -> () -> uint = {let mut pair = Pair.[left = [1], right = [2]]\n() -> uint {@len(pair.left)}}", error.EscapingBorrowedCapture);
    try testProducerError(std.testing.allocator, pair ++ "let main: () = {let pair = Pair.[left = [1], right = [2]]\nlet take = () -> []int {pair.left}\nlet copy = @clone(take)\n}", error.UnclonableClosure);
}

fn testFieldCaptureAllocation(allocator: std.mem.Allocator) !void {
    return testFieldCaptureAllocationMode(allocator, false);
}

fn testNestedCaptureAllocation(allocator: std.mem.Allocator) !void {
    return testFieldCaptureAllocationMode(allocator, true);
}

fn testFieldCaptureAllocationMode(allocator: std.mem.Allocator, nested: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const count = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .unsigned } });
    const pair = try t.ir.internType(.{ .record = .{ .identity = 82, .fields = &.{} } });
    try t.ir.setRecordFields(pair, &.{ .{ .name = "left", .ty = t.array, .span = span }, .{ .name = "right", .ty = t.array, .span = span } });
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = count } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const closure = try t.ir.addFunction("read_left", callback, span);
    t.ir.functions.items[@backingInt(closure)].is_closure = true;
    t.ir.functions.items[@backingInt(closure)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = pair, .mutable = false }});
    try t.ir.publishFunctionBody(closure, &.{
        .{ .ty = pair, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(0), .index = 0 } } },
        .{ .ty = count, .span = span, .op = .{ .array_len = @fromBackingInt(1) } },
    }, @fromBackingInt(2));
    var target = closure;
    if (nested) {
        target = try t.ir.addFunction("outer", callback, span);
        t.ir.functions.items[@backingInt(target)].is_closure = true;
        t.ir.functions.items[@backingInt(target)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = pair, .mutable = false }});
        try t.ir.publishFunctionBody(target, &.{
            .{ .ty = pair, .span = span, .op = .{ .capture_value = 0 } },
            .{ .ty = callback, .span = span, .op = .{ .closure_init = .{ .function = closure, .captures = &.{@fromBackingInt(0)} } } },
            .{ .ty = count, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(1), .args = &.{} } } },
        }, @fromBackingInt(2));
    }
    const main = try t.ir.addFunction("main", signature, span);
    try t.ir.publishFunctionBody(main, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = pair, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(0), @fromBackingInt(1) } } },
        .{ .ty = pair, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = pair, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = callback, .span = span, .op = .{ .closure_init = .{ .function = target, .captures = &.{@fromBackingInt(4)} } } },
        .{ .ty = callback, .span = span, .op = .{ .local_slot = @fromBackingInt(5) } },
        .{ .ty = pair, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.array, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(7), .index = 1 } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(8) } },
        .{ .ty = callback, .span = span, .op = .{ .local_load = @fromBackingInt(6) } },
        .{ .ty = count, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(10), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(11)}, .newline = true } } },
    }, @fromBackingInt(12));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var summary = try CaptureSummary.init(allocator, &t.ir, &ownership, target);
    defer summary.deinit();
    try std.testing.expectEqual(@as(usize, 1), summary.parts.items.len);
    try std.testing.expectEqualSlices(u32, &.{0}, summary.parts.items[0].path);
    try std.testing.expectEqual(CaptureMode.shared, summary.parts.items[0].mode);
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, main);
    defer produced.deinit();
    try std.testing.expectEqual(@as(usize, 1), produced.closure_loans.items.len);
    const loan = produced.closure_loans.items[0];
    try std.testing.expectEqual(t.array, produced.places.items[loan.owner].ty);
    try std.testing.expectEqual(@as(u32, 0), produced.places.items[loan.owner].projection.?.field);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .closure_loans = produced.closure_loans.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(main, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(main).?.move_assertions.?;
    const original = produced.places.items[loan.owner];
    produced.places.items[loan.owner].projection.?.parent = loan.owner;
    defer produced.places.items[loan.owner] = original;
    if (checkClosureLoans(allocator, &t.ir, &ownership, t.ir.getFunction(main).?.body.?, produced.places.items, produced.accesses.items, produced.closure_loans.items)) |_| return error.ExpectedAssertionError else |err| {
        if (err == error.OutOfMemory) return err;
        try std.testing.expectEqual(error.InvalidOwnershipAccess, err);
    }
    produced.places.items[loan.owner] = original;
    const code = @constCast(t.ir.getFunction(closure).?.body.?.instructions);
    code[1].op.field_read.index = 1;
    defer code[1].op.field_read.index = 0;
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.verify());
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(main, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(main).?.move_assertions.?.places.ptr);
    code[1].op.field_read.index = 0;
    // Exercise path coalescing and cleanup, including allocation failures after
    // removing descendant entries in favor of their ancestor.
    const root = produced.places.items[loan.owner].projection.?.parent;
    const sibling = try produced.fieldPlace(&t.ir, root, 1, span);
    try summary.addPart(&produced, 0, sibling, .shared);
    try std.testing.expectEqual(@as(usize, 2), summary.parts.items.len);
    try summary.addPart(&produced, 0, root, .shared);
    try summary.addPart(&produced, 0, loan.owner, .shared);
    try std.testing.expectEqual(@as(usize, 1), summary.parts.items.len);
    try std.testing.expectEqual(@as(usize, 0), summary.parts.items[0].path.len);
}

test "field capture ownership producer metadata publication reverification and OOM" {
    try testFieldCaptureAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testFieldCaptureAllocation, .{});
}

test "nested capture ownership producer propagates shared exclusive and consuming effects" {
    try testOwnerBorrowSource("let main: () = {let n = 1\nlet outer = () -> int {let inner = () -> int {n}\ninner() + inner()}\n@println(outer(), outer())}", null);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet outer = () -> uint {let inner = () -> uint {@len(items)}\ninner() + inner()}\n@println(outer(), outer())}", null);
    try testOwnerBorrowSource("let main: () = {let mut n = 1\nlet outer = () {let inner = () {n += 1}\ninner()\ninner()}\nouter()\nouter()}", null);
    try testOwnerBorrowSource("let main: () = {let mut n = 1\nlet outer = () {let inner = () {n += 1}\ninner()}\n@println(n)\nouter()}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet outer = () -> []int {let inner = () -> []int {items}\ninner()}\n@println(outer())}", null);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet outer = () -> []int {let inner = () -> []int {items}\ninner()}\n@println(outer(), outer())}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet outer = () -> []int {let inner = () -> []int {items}\ninner()}\nlet copy = @clone(outer)\n}", error.UnclonableClosure);
}

test "nested capture ownership producer transfers returned environments" {
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet outer = () -> () -> []int {() -> []int {items}}\nlet inner = outer()\n@println(inner())}", null);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet outer = () -> () -> []int {() -> []int {items}}\nlet inner = outer()\n@println(inner(), inner())}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet outer = () -> () -> []int {() -> []int {items}}\nlet inner = outer()\nlet again = outer()\n@println(inner(), again())}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet outer = () -> () -> uint {() -> uint {@len(items)}}\nlet inner = outer()\n@println(inner(), inner())}", null);
}

test "nested capture ownership producer preserves selected fields and loan boundaries" {
    const pair = "let Pair = struct {left: []int, right: []int,}\n";
    try testOwnerBorrowSource(pair ++ "let main: () = {let pair = Pair.[left = [1], right = [2]]\nlet outer = () -> uint {let inner = () -> uint {@len(pair.left)}\ninner()}\nlet right = pair.right\n@println(outer(), right)}", null);
    try testOwnerBorrowSource(pair ++ "let main: () = {let pair = Pair.[left = [1], right = [2]]\nlet outer = () -> uint {let inner = () -> uint {@len(pair.left)}\ninner()}\nlet left = pair.left\n@println(outer(), left)}", .borrowed);
    try testProducerError(std.testing.allocator, "let main: () = {let mut n = 1\nlet outer = () {let inner = () -> int {n}\nn += 1\n@println(inner())}\nouter()}", error.InvalidClosureOwnership);
    try testProducerError(std.testing.allocator, "let main: () -> () -> () -> int = {let mut n = 1\n() -> () -> int {() -> int {n}}}", error.EscapingBorrowedCapture);
}

test "nested capture ownership producer publication reverification and OOM" {
    try testNestedCaptureAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNestedCaptureAllocation, .{});
}

test "nested capture ownership producer bounds recursive environment inference" {
    var t = try Tests.init(std.testing.allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const cycle = try t.ir.addFunction("cycle", signature, span);
    t.ir.functions.items[@backingInt(cycle)].is_closure = true;
    try t.ir.publishFunctionBody(cycle, &.{
        .{ .ty = signature, .span = span, .op = .{ .closure_init = .{ .function = cycle, .captures = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{} } } },
    }, @fromBackingInt(1));
    var ownership = try Ownership.init(std.testing.allocator, &t.ir);
    defer ownership.deinit();
    try std.testing.expectError(error.UnresolvedOwnership, CaptureSummary.init(std.testing.allocator, &t.ir, &ownership, cycle));
    var path: [32]Ir.FunctionId = undefined;
    @memset(&path, cycle);
    try std.testing.expectError(error.UnresolvedOwnership, CaptureSummary.initModePath(std.testing.allocator, &t.ir, &ownership, cycle, false, &.{}, &path));
}

test "callable capture ownership producer preserves copied and consuming environments" {
    try testOwnerBorrowSource("let main: () = {let n = 1\nlet f = () -> int {n}\nlet wrapped = () -> int {f()}\nlet copy = @clone(wrapped)\n@println(wrapped(), wrapped(), copy(), f())}", null);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet take = () -> []int {items}\nlet wrapped = () -> []int {take()}\n@println(wrapped())}", null);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet take = () -> []int {items}\nlet wrapped = () -> []int {take()}\n@println(wrapped(), wrapped())}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet take = () -> []int {items}\nlet wrapped = () -> []int {take()}\n@println(take(), wrapped())}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet take = () -> []int {items}\nlet wrapped = () -> []int {take()}\nlet copy = @clone(wrapped)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet take = () -> []int {items}\nlet wrapped = () -> []int {let copy = @clone(take)\ncopy()}\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let main: () = {let mut f = () -> int {1}\nlet wrapped = () -> int {f()}\n}", error.UnsupportedOwnershipOperation);
}

test "callable capture ownership producer promotes transitive escaping environments" {
    const factories = "let make: (items: []int) -> () -> uint = {let get = () -> uint {@len(items)}\n() -> uint {get()}}\n" ++
        "let take: (items: []int) -> () -> []int = {let get = () -> []int {items}\n() -> []int {get()}}\n";
    try testOwnerBorrowSource(factories ++ "let main: () = {let get = make([1])\n@println(get(), get())}", null);
    try testOwnerBorrowSource(factories ++ "let main: () = {let get = take([1])\n@println(get())}", null);
    try testOwnerBorrowSource(factories ++ "let main: () = {let get = take([1])\n@println(get(), get())}", .use_after_move);
    try testProducerError(std.testing.allocator, factories ++ "let main: () = {let get = make([1])\nlet copy = @clone(get)\n}", error.UnclonableClosure);
}

fn testCallableCaptureAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    for ([_]bool{ false, true }) |copied| {
        const inner = try t.ir.addFunction(if (copied) "copied_inner" else "owning_inner", callback, span);
        t.ir.functions.items[@backingInt(inner)].is_closure = true;
        if (!copied) t.ir.functions.items[@backingInt(inner)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
        try t.ir.publishFunctionBody(inner, &.{.{ .ty = t.array, .span = span, .op = if (copied) .{ .array_literal = &.{} } else .{ .capture_value = 0 } }}, @fromBackingInt(0));
        const outer = try t.ir.addFunction(if (copied) "copied_outer" else "owning_outer", callback, span);
        t.ir.functions.items[@backingInt(outer)].is_closure = true;
        t.ir.functions.items[@backingInt(outer)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = callback, .mutable = false }});
        try t.ir.publishFunctionBody(outer, &.{
            .{ .ty = callback, .span = span, .op = .{ .capture_value = 0 } },
            .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{} } } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        }, @fromBackingInt(1));
        const main = try t.ir.addFunction(if (copied) "copied_main" else "owning_main", signature, span);
        try t.ir.publishFunctionBody(main, &.{
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = callback, .span = span, .op = .{ .closure_init = .{ .function = inner, .captures = if (copied) &.{} else &.{@fromBackingInt(0)} } } },
            .{ .ty = callback, .span = span, .op = .{ .closure_init = .{ .function = outer, .captures = &.{@fromBackingInt(1)} } } },
            .{ .ty = callback, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
            .{ .ty = callback, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
            .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(5)}, .newline = true } } },
        }, @fromBackingInt(6));
        var ownership = try Ownership.init(allocator, &t.ir);
        defer ownership.deinit();
        var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, main);
        defer produced.deinit();
        const facts = produced.callables.get(produced.values[2].?).?;
        try std.testing.expectEqual(if (copied) Ownership.Transfer.copy else .move, facts.transfer);
        try std.testing.expectEqual(!copied, facts.one_shot);
        try std.testing.expectEqual(copied, facts.cloneable);
        const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items, .callback_contracts = true };
        try t.ir.setMoveAssertions(main, assertions);
        try t.ir.verify();
        const retained = t.ir.getFunction(main).?.move_assertions.?;
        const code = @constCast(t.ir.getFunction(outer).?.body.?.instructions);
        const old = code[2];
        code[2] = code[1];
        defer code[2] = old;
        if (copied) {
            try t.ir.verify();
        } else {
            try expectOwnerAssertionError(error.InvalidCall, t.ir.verify());
            try expectOwnerAssertionError(error.InvalidCall, t.ir.setMoveAssertions(main, assertions));
            try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(main).?.move_assertions.?.accesses.ptr);
        }
    }
}

test "callable capture ownership producer publication concrete policies reverification and OOM" {
    try testCallableCaptureAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCallableCaptureAllocation, .{});
}

test "returned callable ownership producer preserves owning reusable and one shot facts" {
    const factories = "let make: (items: []int) -> () -> uint = () { @len(items) }\n" ++
        "let take: (items: []int) -> () -> []int = () { items }\n" ++
        "let copied: (n: int) -> () -> int = () { n }\n";
    try testOwnerBorrowSource(factories ++ "let main: () = {let get = make([1, 2])\n@println(get(), get())}", null);
    try testOwnerBorrowSource(factories ++ "let main: () = {let get = copied(1)\nlet alias = get\nlet clone = @clone(get)\n@println(get(), alias(), clone())}", null);
    try testOwnerBorrowSource(factories ++ "let main: () = {let consume = take([1])\n@println(consume())}", null);
    try testOwnerBorrowSource(factories ++ "let main: () = {let get = make([1])\nlet moved = get\n@println(moved(), moved())}", null);
    try testOwnerBorrowSource(factories ++ "let again: (items: []int) -> () -> uint = make(items)\nlet main: () = {let get = again([1])\n@println(get(), get())}", null);
    try testOwnerBorrowSource(factories ++ "let main: () = {let get = make([1])\nlet moved = get\n@println(get(), moved())}", .use_after_move);
    try testOwnerBorrowSource(factories ++ "let main: () = {let consume = take([1])\n@println(consume(), consume())}", .use_after_move);
    try testOwnerBorrowSource(factories ++ "let main: () = {let items = [1]\nlet get = make(items)\n@println(items, get())}", .use_after_move);
    try testProducerError(std.testing.allocator, factories ++ "let main: () = {let get = make([1])\nlet copy = @clone(get)\n}", error.UnclonableClosure);
}

test "returned callable array producer preserves Copy elements through indexing cloning and views" {
    const factory = "let make: () -> []() -> int = [() -> int {1}, () -> int {2}]\n";
    try testOwnerBorrowSource(factory ++ "let main: () = {let callbacks = make()\nlet selected = callbacks[0]\nlet copy = @clone(callbacks)\nloop callback in copy {@println(callback(), callback())}\nloop callback in callbacks[..] {@println(callback())}\nlet moved = callbacks\n@println(selected(), @len(moved))}", null);
    try testOwnerBorrowSource(factory ++ "let main: () = {let callbacks = make()\nloop callback in callbacks {@println(callback())}\n@println(@len(callbacks))}", .use_after_move);
    try testOwnerBorrowSource(factory ++ "let main: () = {let callbacks = make()\nlet view = callbacks[..]\nlet moved = callbacks\n@println(@len(view))}", .borrowed);
}

test "returned callable array producer joins one shot elements across return paths" {
    const factories = [_][]const u8{
        "let make: (data: []int, flag: bool) -> []() -> []int = if flag {[() -> []int {data}]} else {[() -> []int {[2]}]}\n",
        "let make: (data: []int, flag: bool) -> []() -> []int = {if flag {return [() -> []int {data}]}\n[() -> []int {[2]}]}\n",
        "let make: (data: []int, flag: bool) -> []() -> []int = {if flag {return [() -> []int {[2]}]}\nreturn [() -> []int {data}]}\n",
        "let make: (data: []int, flag: bool) -> []() -> []int = loop flag {break [() -> []int {data}]} else {[() -> []int {[2]}]}\n",
    };
    for (factories) |factory| {
        const prefix = try std.mem.concat(std.testing.allocator, u8, &.{ factory, "let main: () = {let callbacks = make([1], true)\n" });
        defer std.testing.allocator.free(prefix);
        const ok = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "loop callback in callbacks {@println(callback())}\n}" });
        defer std.testing.allocator.free(ok);
        try testOwnerBorrowSource(ok, null);
        const repeated = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "loop callback in callbacks {@println(callback(), callback())}\n}" });
        defer std.testing.allocator.free(repeated);
        try testOwnerBorrowSource(repeated, .use_after_move);
        const cloned = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "let copy = @clone(callbacks)\n}" });
        defer std.testing.allocator.free(cloned);
        try testProducerError(std.testing.allocator, cloned, error.UnclonableClosure);
        const indexed = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "@println(callbacks[0]())}" });
        defer std.testing.allocator.free(indexed);
        try testProducerError(std.testing.allocator, indexed, error.MoveFromIndex);
    }
}

test "returned callable array producer keeps reusable owning elements repeatable and unclonable" {
    const factory = "let make: (data: []int) -> []() -> uint = [() -> uint {@len(data)}]\nlet forward: (data: []int) -> []() -> uint = make(data)\n";
    try testOwnerBorrowSource(factory ++ "let main: () = {let callbacks = forward([1])\n@println(callbacks[0](), callbacks[0]())\nloop callback in callbacks {@println(callback(), callback())}\n}", null);
    try testProducerError(std.testing.allocator, factory ++ "let main: () = {let callbacks = make([1])\nlet copy = @clone(callbacks[..])\n}", error.UnclonableClosure);
    try testOwnerBorrowSource(factory ++ "let main: () = {let callbacks = make([1])\nloop callback in callbacks {let moved = callback\n@println(callback())}\n}", .use_after_move);
    try testOwnerBorrowSource(factory ++ "let main: () = {let data = [1]\nlet callbacks = make(data)\n@println(data)}", .use_after_move);
}

test "returned callable array producer treats literal empty returns as neutral in either order" {
    const factories = [_][]const u8{
        "let make: (flag: bool) -> []() -> int = {if flag {return []}\n[() -> int {1}]}\n",
        "let make: (flag: bool) -> []() -> int = {if flag {return [() -> int {1}]}\n[]}\n",
    };
    for (factories) |factory| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ factory, "let main: () = {let callbacks = make(true)\nlet copy = @clone(callbacks)\nloop callback in copy {@println(callback(), callback())}\n}" });
        defer std.testing.allocator.free(source);
        try testOwnerBorrowSource(source, null);
    }
}

test "returned callable array producer keeps opaque recursive and competing factory results conservative" {
    const opaque_array = "let identity: (items: []() -> int) -> []() -> int = items\n";
    try testProducerError(std.testing.allocator, opaque_array ++ "let main: () = {let callbacks = identity([() -> int {1}])\nloop callback in callbacks {@println(callback())}\n}", error.UnresolvedOwnership);
    const recursive = "let make: () -> []() -> int = make()\n";
    try testProducerError(std.testing.allocator, recursive ++ "let main: () = {let callbacks = make()\n}", error.UnresolvedOwnership);
    const factories = "let first: () -> []() -> int = [() -> int {1}]\nlet second: () -> []() -> int = [() -> int {2}]\n";
    try testProducerError(std.testing.allocator, factories ++ "let main: (flag: bool) = {let make = if flag {first} else {second}\nlet callbacks = make()\n}", error.UnresolvedOwnership);
    const borrowed = "let make: () -> []() -> uint = {let mut data = [1]\n[() -> uint {@len(data)}]}\n";
    try testProducerError(std.testing.allocator, borrowed ++ "let main: () = {let callbacks = make()\n}", error.EscapingBorrowedCapture);
}

fn testReturnedCallableArrayAllocation(allocator: std.mem.Allocator, explicit_last: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callbacks = try t.ir.internType(.{ .array = .{ .child = t.callback } });
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const copied = try t.ir.addFunction("copied", t.callback, span);
    try t.ir.publishFunctionBody(copied, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const factory_signature = try t.ir.internType(.{ .function = .{ .params = &.{t.boolean}, .result = callbacks } });
    const factory = try t.ir.addFunction("factory", factory_signature, span);
    const code = [_]Ir.Instruction{
        .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } },
        .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(2)} } },
        .{ .ty = t.unit, .span = span, .op = .{ .return_value = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 2, .else_start = 5, .then_value = @fromBackingInt(4), .else_value = @fromBackingInt(5) } } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } },
        .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(7)} } },
        .{ .ty = t.unit, .span = span, .op = .{ .return_value = @fromBackingInt(8) } },
    };
    try t.ir.publishFunctionBody(factory, code[0..if (explicit_last) @as(usize, 10) else 9], @fromBackingInt(if (explicit_last) 9 else 8));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("main", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = factory_signature, .span = span, .op = .{ .function_ref = factory } },
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = callbacks, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{@fromBackingInt(1)} } } },
        .{ .ty = callbacks, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = callbacks, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
        .{ .ty = t.callback, .span = span, .op = .{ .array_index = .{ .array = @fromBackingInt(4), .index = @fromBackingInt(5) } } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(6) } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(7) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(8), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(9)}, .newline = true } } },
    }, @fromBackingInt(10));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(t.ir.getFunction(factory).?.body.?.instructions)[2];
    const saved = instruction.op;
    instruction.op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(1)} } };
    defer instruction.op = saved;
    try expectOwnerAssertionError(error.MoveFromIndex, t.ir.verify());
    try expectOwnerAssertionError(error.MoveFromIndex, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "returned callable array producer publication reverification and OOM" {
    for ([_]bool{ false, true }) |explicit_last| {
        try testReturnedCallableArrayAllocation(std.testing.allocator, explicit_last);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReturnedCallableArrayAllocation, .{explicit_last});
    }
}

test "returned record producer preserves fieldwise move one shot and clone bounds" {
    const types = "let Job = struct {run: () -> []int, id: int,}\n";
    const factories = [_][]const u8{
        "let make: (data: []int, flag: bool) -> Job = if flag {Job.[run = () -> []int {data}, id = 1]} else {Job.[run = () -> []int {[2]}, id = 2]}\n",
        "let make: (data: []int, flag: bool) -> Job = {if flag {return Job.[run = () -> []int {data}, id = 1]}\nJob.[run = () -> []int {[2]}, id = 2]}\n",
        "let make: (data: []int, flag: bool) -> Job = {if flag {return Job.[run = () -> []int {[2]}, id = 2]}\nreturn Job.[run = () -> []int {data}, id = 1]}\n",
        "let make: (data: []int, flag: bool) -> Job = loop flag {break Job.[run = () -> []int {data}, id = 1]} else {Job.[run = () -> []int {[2]}, id = 2]}\n",
    };
    for (factories) |factory| {
        const prefix = try std.mem.concat(std.testing.allocator, u8, &.{ types, factory, "let main: () = {let job = make([1], true)\n" });
        defer std.testing.allocator.free(prefix);
        const ok = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "let run = job.run\n@println(run(), job.id, job.id)}" });
        defer std.testing.allocator.free(ok);
        try testOwnerBorrowSource(ok, null);
        const repeated = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "@println(job.run(), job.run())}" });
        defer std.testing.allocator.free(repeated);
        try testOwnerBorrowSource(repeated, .use_after_move);
        const cloned = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "let copy = @clone(job)\n}" });
        defer std.testing.allocator.free(cloned);
        try testProducerError(std.testing.allocator, cloned, error.UnclonableClosure);
    }
}

test "returned record producer preserves nested Copy fields and reusable owning captures" {
    const factories = "let Inner = struct {run: () -> uint,}\nlet Job = struct {inner: Inner, copied: () -> int,}\nlet make: (data: []int) -> Job = Job.[inner = Inner.[run = () -> uint {@len(data)}], copied = () -> int {1}]\nlet forward: (data: []int) -> Job = make(data)\n";
    try testOwnerBorrowSource(factories ++ "let main: () = {let job = forward([1])\nlet copy = @clone(job.copied)\n@println(job.inner.run(), job.inner.run(), copy(), copy())}", null);
    try testOwnerBorrowSource(factories ++ "let main: () = {let job = make([1])\nlet moved = job\n@println(job.copied())}", .use_after_move);
    try testOwnerBorrowSource(factories ++ "let main: () = {let data = [1]\nlet job = make(data)\n@println(data)}", .use_after_move);
    try testProducerError(std.testing.allocator, factories ++ "let main: () = {let job = make([1])\nlet copy = @clone(job.inner)\n}", error.UnclonableClosure);
    const copied = "let Job = struct {run: () -> int, id: int,}\nlet make: (n: int) -> Job = Job.[run = () -> int {n}, id = n]\n";
    try testOwnerBorrowSource(copied ++ "let main: () = {let job = make(1)\nlet alias = job\nlet copy = @clone(job)\n@println(job.run(), alias.run(), copy.run())}", null);
}

test "returned record producer preserves callable array policies and independent results" {
    const factories = "let Job = struct {callbacks: []() -> []int, id: int,}\nlet make: (data: []int, flag: bool) -> Job = {if flag {return Job.[callbacks = [() -> []int {data}], id = 1]}\nJob.[callbacks = [() -> []int {[2]}], id = 2]}\n";
    const prefix = factories ++ "let main: () = {let first = make([1], true)\nlet second = make([2], false)\n";
    try testOwnerBorrowSource(prefix ++ "loop callback in first.callbacks {@println(callback())}\nloop callback in second.callbacks {@println(callback())}\n@println(first.id, second.id)}", null);
    try testOwnerBorrowSource(prefix ++ "loop callback in first.callbacks {@println(callback(), callback())}\n}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(second.callbacks)\n}", error.UnclonableClosure);
}

test "returned record producer rejects borrowed opaque recursive and competing factory results" {
    const borrowed = "let Job = struct {run: () -> uint,}\nlet make: () -> Job = {let mut data = [1]\nJob.[run = () -> uint {@len(data)}]}\n";
    try testProducerError(std.testing.allocator, borrowed ++ "let main: () = {let job = make()\n}", error.EscapingBorrowedCapture);
    const opaque_record = "let Job = struct {run: () -> int,}\nlet identity: (job: Job) -> Job = job\n";
    try testProducerError(std.testing.allocator, opaque_record ++ "let main: () = {let job = identity(Job.[run = () -> int {1}])\n}", error.UnresolvedOwnership);
    const recursive = "let Job = struct {run: () -> int,}\nlet make: () -> Job = make()\n";
    try testProducerError(std.testing.allocator, recursive ++ "let main: () = {let job = make()\n}", error.UnresolvedOwnership);
    const arrays = "let Job = struct {callbacks: []() -> []int,}\nlet first: () -> Job = Job.[callbacks = [() -> []int {[1]}]]\nlet second: () -> Job = {let data = [2]\nJob.[callbacks = [() -> []int {data}]]}\n";
    try testProducerError(std.testing.allocator, arrays ++ "let main: (flag: bool) = {let make = if flag {first} else {second}\nlet job = make()\n}", error.UnresolvedOwnership);
}

fn testReturnedRecordAllocation(allocator: std.mem.Allocator, explicit_last: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 63, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{ .{ .name = "run", .ty = t.callback, .span = span }, .{ .name = "flag", .ty = t.boolean, .span = span } });
    const copied = try t.ir.addFunction("copied", t.callback, span);
    try t.ir.publishFunctionBody(copied, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const factory_signature = try t.ir.internType(.{ .function = .{ .params = &.{t.boolean}, .result = record } });
    const factory = try t.ir.addFunction("factory", factory_signature, span);
    const code = [_]Ir.Instruction{
        .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } },
        .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(2), @fromBackingInt(0) } } },
        .{ .ty = t.unit, .span = span, .op = .{ .return_value = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 2, .else_start = 5, .then_value = @fromBackingInt(4), .else_value = @fromBackingInt(5) } } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } },
        .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(7), @fromBackingInt(0) } } },
        .{ .ty = t.unit, .span = span, .op = .{ .return_value = @fromBackingInt(8) } },
    };
    try t.ir.publishFunctionBody(factory, code[0..if (explicit_last) @as(usize, 10) else 9], @fromBackingInt(if (explicit_last) 9 else 8));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("main", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = factory_signature, .span = span, .op = .{ .function_ref = factory } },
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = record, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{@fromBackingInt(1)} } } },
        .{ .ty = record, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = record, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.callback, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(4), .index = 0 } } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(5) } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(6) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(7), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(8)}, .newline = true } } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(6) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(10), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(11)}, .newline = true } } },
    }, @fromBackingInt(12));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(t.ir.getFunction(factory).?.body.?.instructions)[2];
    const saved = instruction.op;
    instruction.op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(1)} } };
    defer instruction.op = saved;
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "returned record producer publication reverification and OOM" {
    for ([_]bool{ false, true }) |explicit_last| {
        try testReturnedRecordAllocation(std.testing.allocator, explicit_last);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReturnedRecordAllocation, .{explicit_last});
    }
}

test "returned callable result producer joins explicit and implicit ownership bounds" {
    const factories = [_][]const u8{
        "let choose: (flag: bool) -> () -> []int = {let data = [1]\nif flag {return () -> []int {data}}\n() -> []int {[2]}}\n",
        "let choose: (flag: bool) -> () -> []int = {let data = [1]\nif flag {return () -> []int {[2]}}\n() -> []int {data}}\n",
        "let choose: (flag: bool) -> () -> []int = {let data = [1]\nif flag {return () -> []int {data}}\nreturn () -> []int {[2]}}\n",
    };
    for (factories) |factory| {
        const prefix = try std.mem.concat(std.testing.allocator, u8, &.{ factory, "let main: () = {let callback = choose(true)\n" });
        defer std.testing.allocator.free(prefix);
        const ok = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "@println(callback())}" });
        defer std.testing.allocator.free(ok);
        try testOwnerBorrowSource(ok, null);
        const repeated = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "@println(callback(), callback())}" });
        defer std.testing.allocator.free(repeated);
        try testOwnerBorrowSource(repeated, .use_after_move);
        const cloned = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "let copy = @clone(callback)\n}" });
        defer std.testing.allocator.free(cloned);
        try testProducerError(std.testing.allocator, cloned, error.UnclonableClosure);
    }
}

test "returned callable result producer preserves reusable ownership and Copy clones" {
    const reusable = "let choose: (flag: bool) -> () -> []int = {let data = [1]\nif flag {return () -> []int {@clone(data)}}\n() -> []int {[2]}}\n";
    try testOwnerBorrowSource(reusable ++ "let main: () = {let callback = choose(true)\n@println(callback(), callback())}", null);
    try testOwnerBorrowSource(reusable ++ "let main: () = {let callback = choose(true)\nlet moved = callback\n@println(callback())}", .use_after_move);
    try testProducerError(std.testing.allocator, reusable ++ "let main: () = {let callback = choose(true)\nlet copy = @clone(callback)\n}", error.UnclonableClosure);
    const copied = "let choose: (flag: bool, n: int) -> () -> int = {if flag {return () -> int {n}}\n() -> int {0}}\n";
    try testOwnerBorrowSource(copied ++ "let main: () = {let callback = choose(true, 1)\nlet copy = @clone(callback)\n@println(callback(), callback(), copy())}", null);
}

test "returned callable result producer keeps callback contracts and escape restrictions" {
    const helpers = "let once: (f: () -> []int) = {@println(f())}\nlet twice: (f: () -> []int) = {@println(f(), f())}\nlet choose: (flag: bool) -> (f: () -> []int) = {if flag {return once}\ntwice}\n";
    try testProducerError(std.testing.allocator, helpers ++ "let main: () = {let callback = choose(true)\n}", error.UnresolvedOwnership);
    const borrowed = "let choose: (flag: bool) -> () -> uint = {let mut data = [1]\nif flag {return () -> uint {@len(data)}}\n() -> uint {0}}\n";
    try testProducerError(std.testing.allocator, borrowed ++ "let main: () = {let callback = choose(true)\n}", error.EscapingBorrowedCapture);
}

fn testReturnedCallableResultAllocation(allocator: std.mem.Allocator, explicit_last: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const copied = try t.ir.addFunction("copied", t.callback, span);
    try t.ir.publishFunctionBody(copied, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const factory_signature = try t.ir.internType(.{ .function = .{ .params = &.{t.boolean}, .result = t.callback } });
    const factory = try t.ir.addFunction("factory", factory_signature, span);
    const code = [_]Ir.Instruction{
        .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } },
        .{ .ty = t.unit, .span = span, .op = .{ .return_value = @fromBackingInt(2) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 2, .else_start = 4, .then_value = @fromBackingInt(3), .else_value = @fromBackingInt(4) } } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } },
        .{ .ty = t.unit, .span = span, .op = .{ .return_value = @fromBackingInt(6) } },
    };
    try t.ir.publishFunctionBody(factory, code[0..if (explicit_last) @as(usize, 8) else 7], @fromBackingInt(if (explicit_last) 7 else 6));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("main", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = factory_signature, .span = span, .op = .{ .function_ref = factory } },
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = t.callback, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{@fromBackingInt(1)} } } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(5)}, .newline = true } } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(7), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(8)}, .newline = true } } },
    }, @fromBackingInt(9));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(t.ir.getFunction(factory).?.body.?.instructions)[2];
    const saved = instruction.op;
    instruction.op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(1)} } };
    defer instruction.op = saved;
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "returned callable result producer publication reverification and OOM" {
    for ([_]bool{ false, true }) |explicit_last| {
        try testReturnedCallableResultAllocation(std.testing.allocator, explicit_last);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReturnedCallableResultAllocation, .{explicit_last});
    }
}

test "returned callable ownership producer rejects mixed factories and recursive inference" {
    const factories = "let make: (items: []int) -> () -> uint = () { @len(items) }\n" ++
        "let other: (items: []int) -> () -> uint = () { @len(items) }\n";
    try testProducerError(std.testing.allocator, factories ++ "let main: (flag: bool) = {let factory = if flag {make} else {other}\nlet get = factory([1])\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let recursive: () -> () -> int = recursive()\nlet main: () = {let f = recursive()\n}", error.UnresolvedOwnership);
}

test "escaping capture ownership producer moves readonly owners into reusable closures" {
    for ([_][]const u8{
        "let main: (items: []int) -> () -> uint = () { @len(items) }",
        "let main: (items: []int) -> () -> uint = {let get = () -> uint {@len(items)}\nget}",
        "let main: (items: []int) -> () -> uint = {let get = () -> uint {@len(items)}\n@println(get(), get())\nget}",
        "let main: (items: []int) -> () -> uint = {let get = () -> uint {@len(items)}\nreturn get}",
        "let main: (a: []int, b: []int, flag: bool) -> () -> uint = if flag {() -> uint {@len(a)}} else {() -> uint {@len(b)}}",
        "let main: (items: []int) -> () -> uint = loop {break () -> uint {@len(items)}}",
        "let Holder = struct {get: () -> uint,}\nlet main: (items: []int) -> Holder = Holder.[get = () -> uint {@len(items)}]",
        "let main: (items: []int) -> []() -> uint = [() -> uint {@len(items)}]",
    }) |source| try testOwnerBorrowSource(source, null);
    try testOwnerBorrowSource("let main: (items: []int) -> () -> uint = {let get = () -> uint {@len(items)}\n@println(items)\nget}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: (items: []int) -> () -> uint = {let get = () -> uint {@len(items)}\n@clone(get)}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let main: () -> () -> uint = {let mut items = [1]\n() -> uint {@len(items)}}", error.EscapingBorrowedCapture);
    var module = try Module.init(std.testing.allocator, "escaping-borrow.nov", "let main: (items: &[int]) -> () -> uint = () { @len(items) }");
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!sema.lowering_complete and module.hasErrors());
}

fn testEscapingCaptureAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const count = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .unsigned } });
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = count } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{t.array}, .result = callback } });
    const outer = try t.ir.internType(.{ .array = .{ .child = t.array } });
    const closure = try t.ir.addFunction("escaped_length", callback, span);
    t.ir.functions.items[@backingInt(closure)].is_closure = true;
    t.ir.functions.items[@backingInt(closure)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(closure, &.{
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(0) } },
        .{ .ty = outer, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(1)} } },
        .{ .ty = count, .span = span, .op = .{ .array_len = @fromBackingInt(2) } },
    }, @fromBackingInt(3));
    const factory = try t.ir.addFunction("factory", signature, span);
    try t.ir.publishFunctionBody(factory, &.{
        .{ .ty = t.array, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = callback, .span = span, .op = .{ .closure_init = .{ .function = closure, .captures = &.{@fromBackingInt(2)} } } },
        .{ .ty = callback, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } },
        .{ .ty = callback, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
        .{ .ty = t.unit, .span = span, .op = .{ .return_value = @fromBackingInt(5) } },
    }, @fromBackingInt(6));
    const main_signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const caller = try t.ir.addFunction("factory_caller", main_signature, span);
    try t.ir.publishFunctionBody(caller, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = signature, .span = span, .op = .{ .function_ref = factory } },
        .{ .ty = callback, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(1), .args = &.{@fromBackingInt(0)} } } },
        .{ .ty = callback, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = callback, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = count, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } } },
        .{ .ty = callback, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = count, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(6), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{ @fromBackingInt(5), @fromBackingInt(7) }, .newline = true } } },
    }, @fromBackingInt(8));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var borrowed = try CaptureSummary.init(allocator, &t.ir, &ownership, closure);
    defer borrowed.deinit();
    try std.testing.expectEqual(CaptureMode.shared, borrowed.modes[0]);
    var escaping = try CaptureSummary.initEscaping(allocator, &t.ir, &ownership, closure);
    defer escaping.deinit();
    try std.testing.expectEqual(CaptureMode.owned, escaping.modes[0]);
    try std.testing.expectEqual(Ownership.Transfer.move, escaping.transfer);
    try std.testing.expect(!escaping.one_shot and !escaping.cloneable);
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, factory);
    defer produced.deinit();
    const callable = produced.callables.get(produced.values[3].?).?;
    try std.testing.expectEqual(Ownership.Transfer.move, callable.transfer);
    try std.testing.expect(!callable.one_shot and !callable.cloneable);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(factory, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(factory).?.move_assertions.?;
    {
        errdefer std.debug.assert(retained.accesses.ptr == t.ir.getFunction(factory).?.move_assertions.?.accesses.ptr);
        try t.ir.setMoveAssertions(factory, assertions);
    }
    try t.ir.verify();
    var caller_proof = try AccessProducer.initFunction(allocator, &t.ir, &ownership, caller);
    defer caller_proof.deinit();
    try std.testing.expect(caller_proof.returned_callables);
    const caller_assertions: Ir.MoveAssertions = .{ .places = caller_proof.places.items, .accesses = caller_proof.accesses.items, .reference_loans = caller_proof.reference_loans.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(caller, caller_assertions);
    try t.ir.verify();
    const caller_retained = t.ir.getFunction(caller).?.move_assertions.?;
    // Consuming the original capture instead of a clone makes the returned
    // closure one-shot without changing its ordinary function signature.
    const closure_code = @constCast(t.ir.getFunction(closure).?.body.?.instructions);
    const saved_clone = closure_code[1];
    closure_code[1].op = .{ .array_literal = &.{} };
    defer closure_code[1] = saved_clone;
    const elements = @constCast(closure_code[2].op.array_literal);
    elements[0] = @fromBackingInt(0);
    defer elements[0] = @fromBackingInt(1);
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(caller, caller_assertions));
    try std.testing.expectEqual(caller_retained.accesses.ptr, t.ir.getFunction(caller).?.move_assertions.?.accesses.ptr);
}

test "escaping capture ownership producer publication reusable ownership and OOM" {
    try testEscapingCaptureAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testEscapingCaptureAllocation, .{});
}

test "callback parameter ownership producer uses inferred calls without copy permission" {
    try testOwnerBorrowSource("let main: (f: () -> []int) -> []int = f()", null);
    try testOwnerBorrowSource("let main: (f: () -> []int) = {@println(f(), f())}", null);
    try testOwnerBorrowSource("let main: (f: () -> []int, flag: bool) = {if flag {@println(f())} else {@println(f())}}", null);
    try testOwnerBorrowSource("let main: (f: () -> []int, flag: bool) = {loop flag {@println(f())}}", null);
    try testOwnerBorrowSource("let main: (f: () -> []int) = {let copy = @clone(f)\n@println(copy())}", null);
    try testOwnerBorrowSource("let once: (f: () -> []int) = {@println(f())}\nlet main: (f: () -> []int) = once(f)", null);
}

test "callback contract ownership producer admits one shot only to compatible helpers" {
    const helpers = "let once: (f: () -> []int) = {@println(f())}\n" ++
        "let twice: (f: () -> []int) = {@println(f(), f())}\n" ++
        "let cloning: (f: () -> []int) = {let copy = @clone(f)\n@println(copy())}\n";
    try testOwnerBorrowSource(helpers ++ "let main: () = {let items = [1]\nlet take = () -> []int {items}\nonce(take)\n}", null);
    try testOwnerBorrowSource(helpers ++ "let main: () = {let items = [1]\nlet take = () -> []int {items}\nlet helper = once\nhelper(take)\n}", null);
    try testOwnerBorrowSource(helpers ++ "let main: () = {let n = 1\nlet f = () -> []int {[n]}\ntwice(f)\ncloning(f)\n@println(f())}", null);
    try testProducerError(std.testing.allocator, helpers ++ "let main: () = {let items = [1]\nlet take = () -> []int {items}\ntwice(take)\n}", error.IncompatibleCallback);
    try testProducerError(std.testing.allocator, helpers ++ "let main: () = {let items = [1]\nlet take = () -> []int {items}\ncloning(take)\n}", error.UnclonableClosure);
    try testOwnerBorrowSource(helpers ++ "let main: () = {let items = [1]\nlet take = () -> []int {items}\nonce(take)\n@println(take())}", .use_after_move);
}

test "callback contract ownership producer retains requirements through fields and merges" {
    const helpers = "let once: (f: () -> []int) = {@println(f())}\n" ++
        "let alsoOnce: (f: () -> []int) = {@println(f())}\n" ++
        "let twice: (f: () -> []int) = {@println(f(), f())}\n";
    try testOwnerBorrowSource(helpers ++ "let R = struct {run: (f: () -> []int),}\nlet main: () = {let r = R.[run = once]\nlet items = [1]\nlet take = () -> []int {items}\nr.run(take)\n}", null);
    try testOwnerBorrowSource(helpers ++ "let main: (flag: bool) = {let helper = if flag {once} else {alsoOnce}\nlet items = [1]\nlet take = () -> []int {items}\nhelper(take)\n}", null);
    try testProducerError(std.testing.allocator, helpers ++ "let main: (flag: bool) = {let helper = if flag {once} else {twice}\nlet items = [1]\nlet take = () -> []int {items}\nhelper(take)\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, helpers ++ "let main: () = {let mut helper = once\nhelper = twice\nlet items = [1]\nlet take = () -> []int {items}\nhelper(take)\n}", error.UnresolvedOwnership);
}

fn testCallbackContractsAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const helper_signature = try t.ir.internType(.{ .function = .{ .params = &.{callback}, .result = t.array } });
    const main_signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const owned = try t.ir.addFunction("owned_callback", callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const helper = try t.ir.addFunction("helper", helper_signature, span);
    try t.ir.publishFunctionBody(helper, &.{
        .{ .ty = callback, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    }, @fromBackingInt(1));
    const main = try t.ir.addFunction("main", main_signature, span);
    try t.ir.publishFunctionBody(main, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = callback, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(0)} } } },
        .{ .ty = callback, .span = span, .op = .{ .local_slot = @fromBackingInt(1) } },
        .{ .ty = helper_signature, .span = span, .op = .{ .function_ref = helper } },
        .{ .ty = callback, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(3), .args = &.{@fromBackingInt(4)} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(5)}, .newline = true } } },
    }, @fromBackingInt(6));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var helper_proof = try AccessProducer.initFunction(allocator, &t.ir, &ownership, helper);
    defer helper_proof.deinit();
    try std.testing.expectEqual(Ownership.Transfer.move, helper_proof.places.items[helper_proof.values[0].?].resolved.?);
    try t.ir.setMoveAssertions(helper, .{ .places = helper_proof.places.items, .accesses = helper_proof.accesses.items, .reference_loans = helper_proof.reference_loans.items, .callback_contracts = true });
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, main);
    defer produced.deinit();
    try std.testing.expect(!produced.contracts.?.get(helper, 0).repeatable());
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(main, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(main).?.move_assertions.?;
    try std.testing.expect(retained.callback_contracts);
    const code = @constCast(t.ir.getFunction(helper).?.body.?.instructions);
    code[2] = code[1];
    defer code[2] = .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } };
    try expectOwnerAssertionError(error.InvalidCall, t.ir.verify());
    try expectOwnerAssertionError(error.InvalidCall, t.ir.setMoveAssertions(main, assertions));
    try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(main).?.move_assertions.?.accesses.ptr);
    try std.testing.expect(t.ir.getFunction(main).?.move_assertions.?.callback_contracts);
    var rejected = AccessProducer.initFunction(allocator, &t.ir, &ownership, main) catch |err| {
        if (err == error.OutOfMemory) return err;
        try std.testing.expectEqual(error.IncompatibleCallback, err);
        try std.testing.expect(!produced.contracts.?.get(helper, 0).repeatable());
        return;
    };
    rejected.deinit();
    return error.ExpectedProducerError;
}

test "callback contract ownership producer rebuilds snapshots and cleans up under OOM" {
    try testCallbackContractsAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCallbackContractsAllocation, .{});
}

test "callable ownership producer rejects owning clones mutable environments and unknown flows" {
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet f = () -> []int {items}\nlet g = @clone(f)\n}", error.UnclonableClosure);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet f = () -> uint {@len(items)}\n@println(f())}", null);
    try testProducerError(std.testing.allocator, "let main: () = {let mut items = [1]\nlet f = () -> []int {items}\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet f = () -> []int {items}\nlet callbacks = [f]\nlet other = @clone(callbacks)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let main: (f: () -> int) = {@println(f())}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet mut f = () -> []int {[2]}\nf = () -> []int {items}}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet f = () -> [][]int {[items, items]}\n}", error.InvalidClosureOwnership);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet f = () -> () -> []int {() -> []int {items}}\n}", null);
}

fn testKnownCallableAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const owned_sig = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const main_sig = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const owned = try t.ir.addFunction("owned", owned_sig, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.setFunctionBody(owned, &.{
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
    }, @fromBackingInt(2));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    for ([_][]const u8{ "once", "twice", "cloned" }, 0..) |name, variant| {
        const function = try t.ir.addFunction(name, main_sig, span);
        var code = [_]Ir.Instruction{
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
            .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
            .{ .ty = owned_sig, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(2)} } } },
            .{ .ty = owned_sig, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } },
            .{ .ty = owned_sig, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
            .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(5), .args = &.{} } } },
            .{ .ty = owned_sig, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
            .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(7), .args = &.{} } } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        };
        if (variant == 0) {
            code[7] = code[9];
            code[8] = code[9];
        } else if (variant == 2) {
            code[6] = code[9];
            code[8].ty = owned_sig;
            code[8].op = .{ .value_clone = @fromBackingInt(7) };
        }
        try t.ir.setFunctionBody(function, &code, @fromBackingInt(9));
        const body = t.ir.getFunction(function).?.body.?;
        var produced = AccessProducer.initFunction(allocator, &t.ir, &ownership, function) catch |err| {
            if (err == error.OutOfMemory) return err;
            try std.testing.expectEqual(@as(usize, 2), variant);
            try std.testing.expectEqual(error.UnclonableClosure, err);
            continue;
        };
        defer produced.deinit();
        try std.testing.expect(variant != 2);
        try std.testing.expectEqual(@as(?Ownership.Transfer, .move), produced.places.items[produced.values[4].?].resolved);
        const conflict = try check(allocator, &ownership, body, produced.places.items, produced.accesses.items);
        try std.testing.expectEqual(variant == 1, conflict != null);
        if (conflict) |found| {
            try std.testing.expectEqual(produced.values[4].?, found.place);
        } else try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items });
    }
    try t.ir.verify();
}

test "callable ownership producer verifies published moves and cleans up allocation failures" {
    try testKnownCallableAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testKnownCallableAllocation, .{});
}

fn testCompatibleCallableAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const owned_sig = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const main_sig = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const owned = try t.ir.addFunction("take", owned_sig, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.setFunctionBody(owned, &.{
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
    }, @fromBackingInt(2));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    for ([_][]const u8{ "rebind", "branch_store", "branch_result", "loop_result" }, 0..) |name, variant| {
        const function = try t.ir.addFunction(name, main_sig, span);
        var code = [_]Ir.Instruction{
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = owned_sig, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(0)} } } },
            .{ .ty = owned_sig, .span = span, .op = .{ .local_slot = @fromBackingInt(1) } },
            .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = owned_sig, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(4)} } } },
            .{ .ty = t.unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(2), .value = @fromBackingInt(5) } } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = owned_sig, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
            .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(9), .args = &.{} } } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        };
        if (variant == 1) {
            code[8].op = .{ .branch = .{ .condition = @fromBackingInt(3), .then_start = 4, .else_start = 7, .then_value = @fromBackingInt(6), .else_value = @fromBackingInt(7) } };
        } else if (variant == 2) {
            code[6].ty = owned_sig;
            code[6].op = .{ .local_load = @fromBackingInt(2) };
            code[8].ty = owned_sig;
            code[8].op = .{ .branch = .{ .condition = @fromBackingInt(3), .then_start = 4, .else_start = 6, .then_value = @fromBackingInt(5), .else_value = @fromBackingInt(6) } };
        } else if (variant == 3) {
            code[6].op = .{ .loop_break = @fromBackingInt(5) };
            code[7].ty = owned_sig;
            code[7].op = .{ .local_load = @fromBackingInt(2) };
            code[8].ty = owned_sig;
            code[8].op = .{ .loop = .{ .condition_start = 3, .body_start = 4, .condition = @fromBackingInt(3), .body = @fromBackingInt(6), .else_start = 7, .else_value = @fromBackingInt(7) } };
        }
        if (variant >= 2) {
            code[9].ty = owned_sig;
            code[9].op = .{ .local_slot = @fromBackingInt(8) };
            code[10].ty = owned_sig;
            code[10].op = .{ .local_load = @fromBackingInt(9) };
            code[11].ty = t.array;
            code[11].op = .{ .call = .{ .callee = @fromBackingInt(10), .args = &.{} } };
        }
        try t.ir.setFunctionBody(function, &code, @fromBackingInt(12));
        var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
        defer produced.deinit();
        try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items });
    }
    try t.ir.verify();
}

test "callable ownership producer compatible flow publication and allocation failures" {
    try testCompatibleCallableAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCompatibleCallableAllocation, .{});
}

test "aggregate clone ownership producer accepts known copyable callable contents" {
    const prefix = "let main: () = {let n = 1\nlet f = () -> int {n}\n";
    for ([_][]const u8{
        "let values = [f]\nlet copy = @clone(values)\n@println(@len(values), @len(copy))",
        "let values = [[f]]\nlet copy = @clone(values)\nlet row = @clone(values[0])\n@println(@len(copy), @len(row))",
        "let values: []() -> int = []\nlet copy = @clone(values)\n@println(@len(copy))",
        "let mut values: []mut () -> int = [f]\nvalues[0] = () -> int {2}\nlet copy = @clone(values)\n@println(@len(copy))",
    }) |body| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, false);
    }
    try testSource(std.testing.allocator, "let Box = struct {values: []() -> int,}\nlet main: () = {let f = () -> int {1}\nlet mut box = Box.[values = [f]]\nlet copy = @clone(box)\nlet values = @clone(box.values)\nbox.values = [() -> int {2}]\n@println(@len(copy.values), @len(values))}", false);
    try testSource(std.testing.allocator, "let Box = struct {callback: () -> int, values: []int,}\nlet main: () = {let box = Box.[callback = () -> int {1}, values = [2]]\nlet copy = @clone(box)\n@println(@len(copy.values))}", false);
    try testSource(std.testing.allocator, "let U = union {callbacks: []() -> int, none,}\nlet main: () = {let value = U.callbacks[[() -> int {1}]]\nlet copy = @clone(value)\nlet empty: U = .none[]\nlet other = @clone(empty)\n@println(\"ok\")}", false);
    try testSource(std.testing.allocator, "let main: (flag: bool) = {let values = if flag {[() -> int {1}]} else {[() -> int {2}]}\nlet copy = @clone(values)\nlet looped = loop flag {break [() -> int {3}]} else {[() -> int {4}]}\nlet other = @clone(looped)\n@println(@len(copy), @len(other))}", false);
}

test "aggregate clone ownership producer rejects nested owning unknown and changing policies" {
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet f = () -> []int {items}\nlet values = [[f]]\nlet copy = @clone(values)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let Box = struct {callback: () -> []int, values: []int,}\nlet main: () = {let items = [1]\nlet box = Box.[callback = () -> []int {items}, values = [2]]\nlet copy = @clone(box)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let U = union {callbacks: []() -> []int, none,}\nlet main: () = {let items = [1]\nlet value = U.callbacks[[() -> []int {items}]]\nlet copy = @clone(value)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let main: (flag: bool) = {let items = [1]\nlet values = if flag {[() -> []int {items}]} else {[() -> []int {[2]}]}\nlet copy = @clone(values)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let Box = struct {values: []() -> int,}\nlet main: (callbacks: []() -> int) = {let box = Box.[values = callbacks]\nlet copy = @clone(box)\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let main: () = {let mut values: []mut () -> []int = [() -> []int {[1]}]\nlet items = [2]\nvalues[0] = () -> []int {items}}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let Box = struct {values: []() -> []int,}\nlet main: () = {let mut box = Box.[values = [() -> []int {[1]}]]\nlet items = [2]\nbox.values = [() -> []int {items}]}", error.UnresolvedOwnership);
}

fn testAggregateCloneAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const callbacks = try t.ir.internType(.{ .array = .{ .child = callback } });
    const nested = try t.ir.internType(.{ .array = .{ .child = callbacks } });
    const main_sig = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const unknown_sig = try t.ir.internType(.{ .function = .{ .params = &.{callbacks}, .result = t.unit } });
    const plain = try t.ir.addFunction("plain", callback, span);
    try t.ir.setFunctionBody(plain, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.setFunctionBody(owned, &.{
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
    }, @fromBackingInt(2));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    for ([_][]const u8{ "safe", "owning", "unknown" }, 0..) |name, variant| {
        const function = try t.ir.addFunction(name, if (variant == 2) unknown_sig else main_sig, span);
        var code = [_]Ir.Instruction{
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = callback, .span = span, .op = .{ .function_ref = plain } },
            .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(1)} } },
            .{ .ty = callbacks, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
            .{ .ty = callbacks, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
            .{ .ty = callbacks, .span = span, .op = .{ .value_clone = @fromBackingInt(4) } },
            .{ .ty = nested, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(5)} } },
            .{ .ty = nested, .span = span, .op = .{ .local_slot = @fromBackingInt(6) } },
            .{ .ty = nested, .span = span, .op = .{ .local_load = @fromBackingInt(7) } },
            .{ .ty = nested, .span = span, .op = .{ .value_clone = @fromBackingInt(8) } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        };
        if (variant == 1) {
            code[1].op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(0)} } };
            code[5].op = .{ .local_load = @fromBackingInt(3) };
        } else if (variant == 2) code[2].op = .{ .parameter = 0 };
        try t.ir.setFunctionBody(function, &code, @fromBackingInt(10));
        var produced = AccessProducer.initFunction(allocator, &t.ir, &ownership, function) catch |err| {
            if (err == error.OutOfMemory) return err;
            try std.testing.expect(variant != 0);
            try std.testing.expectEqual(if (variant == 1) error.UnclonableClosure else error.UnresolvedOwnership, err);
            continue;
        };
        defer produced.deinit();
        try std.testing.expectEqual(@as(usize, 0), variant);
        try std.testing.expectEqual(AccessProducer.ClonePolicy.allowed, produced.clonePolicy(&ownership, @fromBackingInt(9)));
        try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items });
    }
    try t.ir.verify();
}

test "aggregate clone ownership producer verified policy propagation and allocation failures" {
    try testAggregateCloneAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAggregateCloneAllocation, .{});
}

test "callable field ownership producer copies clones and invokes known struct fields" {
    try testSource(std.testing.allocator, "let Holder = struct {callback: () -> int, n: int,}\nlet main: () = {let n = 1\nlet holder = Holder.[callback = () -> int {n}, n = 2]\nlet other = holder\nlet copy = @clone(holder)\nlet f = @clone(copy.callback)\n@println(holder.callback(), other.callback(), copy.callback(), f(), f())}", false);
    try testSource(std.testing.allocator, "let Inner = struct {callback: () -> int,}\nlet Outer = struct {inner: Inner, n: int,}\nlet main: () = {let outer = Outer.[inner = Inner.[callback = () -> int {1}], n = 2]\nlet inner = outer.inner\nlet other = @clone(outer)\n@println(outer.inner.callback(), inner.callback(), other.inner.callback())}", false);
    try testSource(std.testing.allocator, "let Holder = struct {callback: () -> int, values: []int,}\nlet main: () = {let holder = Holder.[callback = () -> int {1}, values = [2]]\nlet f = holder.callback\nlet moved = holder\n@println(f(), moved.callback(), @len(moved.values))}", false);
}

test "callable field ownership producer moves one shot fields and restores compatible storage" {
    const prefix = "let Holder = struct {callback: () -> []int, n: int,}\nlet main: () = {let a = [1]\nlet b = [2]\nlet mut holder = Holder.[callback = () -> []int {a}, n = 3]\n";
    const cases = [_]struct { body: []const u8, conflict: bool }{
        .{ .body = "@println(holder.callback(), holder.n)", .conflict = false },
        .{ .body = "@println(holder.callback(), holder.callback())", .conflict = true },
        .{ .body = "@println(holder.callback())\nholder.callback = holder.callback", .conflict = true },
        .{ .body = "@println(holder.callback())\nholder = holder", .conflict = true },
        .{ .body = "let f = holder.callback\n@println(f(), holder.n)", .conflict = false },
        .{ .body = "let f = holder.callback\n@println(holder.callback())", .conflict = true },
        .{ .body = "let f = holder.callback\nlet other = holder\n", .conflict = true },
        .{ .body = "let other = holder\n@println(holder.callback())", .conflict = true },
        .{ .body = "@println(holder.callback())\nholder.callback = () -> []int {b}\n@println(holder.callback())", .conflict = false },
        .{ .body = "let other = holder\nholder = Holder.[callback = () -> []int {b}, n = 4]\n@println(other.callback(), holder.callback())", .conflict = false },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, case.conflict);
    }
    try testSource(std.testing.allocator, "let Inner = struct {callback: () -> []int,}\nlet Outer = struct {inner: Inner, n: int,}\nlet main: () = {let a = [1]\nlet b = [2]\nlet mut outer = Outer.[inner = Inner.[callback = () -> []int {a}], n = 3]\nlet f = outer.inner.callback\nouter.inner = Inner.[callback = () -> []int {b}]\n@println(f(), outer.inner.callback(), outer.n)}", false);
}

test "callable field ownership producer rejects owning clones unknown fields and changing policies" {
    try testProducerError(std.testing.allocator, "let Holder = struct {callback: () -> []int,}\nlet main: () = {let a = [1]\nlet holder = Holder.[callback = () -> []int {a}]\nlet copy = @clone(holder)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let Holder = struct {callback: () -> []int,}\nlet main: () = {let a = [1]\nlet holder = Holder.[callback = () -> []int {a}]\nlet copy = @clone(holder.callback)\n}", error.UnclonableClosure);
    try testOwnerBorrowSource("let Holder = struct {callback: () -> []int,}\nlet main: () = {let a = [1]\nlet mut holder = Holder.[callback = () -> []int {a}]\nholder.callback = () -> []int {[2]}\n@println(holder.callback())}", null);
    try testProducerError(std.testing.allocator, "let Holder = struct {callback: () -> []int,}\nlet main: () = {let a = [1]\nlet mut holder = Holder.[callback = () -> []int {[2]}]\nholder = Holder.[callback = () -> []int {a}]}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let Holder = struct {callback: () -> int, values: []int,}\nlet main: (holder: Holder) = {@println(holder.callback())}", error.UnresolvedOwnership);
    try testOwnerBorrowSource("let Holder = struct {callback: () -> []int, values: []int,}\nlet main: () = {let a = [1]\nlet mut holder = Holder.[callback = () -> []int {a}, values = [2]]\nholder = Holder.[callback = () -> []int {[3]}, values = [4]]\n@println(holder.callback(), holder.values)}", null);
    try testProducerError(std.testing.allocator, "let Holder = struct {callback: () -> []int, callbacks: []() -> []int,}\nlet main: () = {let a = [1]\nlet b = [2]\nlet mut holder = Holder.[callback = () -> []int {a}, callbacks = [() -> []int {[3]}]]\nholder.callbacks = [() -> []int {b}]}", error.UnresolvedOwnership);
}

fn testCallableFieldsAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const leaf = try t.ir.internType(.{ .record = .{ .identity = 60, .fields = &.{} } });
    try t.ir.setRecordFields(leaf, &.{ .{ .name = "callback", .ty = callback, .span = span }, .{ .name = "n", .ty = t.boolean, .span = span } });
    const outer = try t.ir.internType(.{ .record = .{ .identity = 61, .fields = &.{} } });
    try t.ir.setRecordFields(outer, &.{ .{ .name = "inner", .ty = leaf, .span = span }, .{ .name = "n", .ty = t.boolean, .span = span } });
    const main_sig = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const plain = try t.ir.addFunction("plain", callback, span);
    try t.ir.setFunctionBody(plain, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.setFunctionBody(owned, &.{
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
    }, @fromBackingInt(2));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    for ([_][]const u8{ "copied", "moved", "twice", "cloned" }, 0..) |name, variant| {
        const function = try t.ir.addFunction(name, main_sig, span);
        var code = [_]Ir.Instruction{
            .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = callback, .span = span, .op = .{ .function_ref = plain } },
            .{ .ty = leaf, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(2), @fromBackingInt(0) } } },
            .{ .ty = outer, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(3), @fromBackingInt(0) } } },
            .{ .ty = outer, .span = span, .op = .{ .local_slot = @fromBackingInt(4) } },
            .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(5) } },
            .{ .ty = outer, .span = span, .op = .{ .local_slot = @fromBackingInt(6) } },
            .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(7) } },
            .{ .ty = leaf, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(8), .index = 0 } } },
            .{ .ty = callback, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(9), .index = 0 } } },
            .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(10), .args = &.{} } } },
            .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(7) } },
            .{ .ty = leaf, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(12), .index = 0 } } },
            .{ .ty = callback, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(13), .index = 0 } } },
            .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(14), .args = &.{} } } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        };
        if (variant != 0) code[2].op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(1)} } };
        if (variant == 0) {
            code[16].ty = outer;
            code[16].op = .{ .value_clone = @fromBackingInt(8) };
        } else if (variant == 1 or variant == 3) {
            for (12..16) |i| code[i] = code[17];
            if (variant == 3) {
                code[11].ty = outer;
                code[11].op = .{ .value_clone = @fromBackingInt(8) };
            }
        }
        try t.ir.setFunctionBody(function, &code, @fromBackingInt(17));
        var produced = AccessProducer.initFunction(allocator, &t.ir, &ownership, function) catch |err| {
            if (err == error.OutOfMemory) return err;
            try std.testing.expectEqual(@as(usize, 3), variant);
            try std.testing.expectEqual(error.UnclonableClosure, err);
            continue;
        };
        defer produced.deinit();
        try std.testing.expect(variant != 3);
        try std.testing.expectEqual(@as(?Ownership.Transfer, if (variant == 0) .copy else .move), produced.places.items[produced.values[7].?].resolved);
        const body = t.ir.getFunction(function).?.body.?;
        const conflict = try check(allocator, &ownership, body, produced.places.items, produced.accesses.items);
        try std.testing.expectEqual(variant == 2, conflict != null);
        if (conflict) |found| {
            try std.testing.expectEqual(produced.values[10].?, found.place);
        } else try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items });
    }
    try t.ir.verify();
}

test "callable field ownership producer verified nested facts and allocation failures" {
    try testCallableFieldsAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCallableFieldsAllocation, .{});
}

fn testOwnerBorrowSource(source: []const u8, expected: ?ConflictKind) !void {
    var module = try Module.init(std.testing.allocator, "view-owner.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (!sema.lowering_complete) std.debug.print("view owner source: {s}\ndiagnostics: {any}\n", .{ source, module.diagnostics.items });
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verifyStructure();
    var ownership = try Ownership.init(std.testing.allocator, &sema.ir);
    defer ownership.deinit();
    for (sema.ir.functions.items, 0..) |function, i| {
        if (!std.mem.eql(u8, function.name, "main")) continue;
        const body = function.body.?;
        var produced = try AccessProducer.initFunction(std.testing.allocator, &sema.ir, &ownership, @fromBackingInt(@intCast(i)));
        defer produced.deinit();
        const conflict = try checkWithClosureLoans(std.testing.allocator, &sema.ir, &ownership, body, produced.places.items, produced.accesses.items, produced.view_loans.items, produced.reference_loans.items, produced.closure_loans.items);

        try std.testing.expectEqual(expected, if (conflict) |found| found.kind else null);
        if (conflict) |found| {
            try std.testing.expectEqual(found.access.source, found.origin.source);
            try std.testing.expect(found.access.end <= source.len and found.origin.end <= source.len);
        } else {
            try sema.ir.setMoveAssertions(@fromBackingInt(@intCast(i)), .{ .places = produced.places.items, .accesses = produced.accesses.items, .view_loans = produced.view_loans.items, .reference_loans = produced.reference_loans.items, .callback_contracts = produced.contracts != null or produced.returned_callables or produced.closure_loans.items.len != 0 or produced.globals.count() != 0 or produced.owned_iteration, .closure_loans = produced.closure_loans.items });
            try sema.ir.verify();
        }
        return;
    }
    return error.MissingMain;
}

test "view ownership producer protects live views and releases owners at last use" {
    const prefix = "let main: () = {let mut items = [1, 2]\nlet view = items[..]\n";
    const cases = [_]struct { body: []const u8, expected: ?ConflictKind }{
        .{ .body = "let moved = items\n@println(view)", .expected = .borrowed },
        .{ .body = "items = [3]\n@println(view)", .expected = .borrowed },
        .{ .body = "@println(view)\nlet moved = items\n@println(moved)", .expected = null },
        .{ .body = "@println(view)\nitems = [3]\n@println(items)", .expected = null },
        .{ .body = "let alias = view\nlet moved = items\n@println(alias)", .expected = .borrowed },
        .{ .body = "let sub = view[1..]\nlet moved = items\n@println(sub)", .expected = .borrowed },
        .{ .body = "let copy = @clone(view)\n@println(view)\nlet moved = items\n@println(copy, moved)", .expected = null },
        .{ .body = "@println(items, view)", .expected = null },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testOwnerBorrowSource(source, case.expected);
    }
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet view = items[..]\nlet take = () -> []int {items}\n@println(view, take())}", .borrowed);
}

test "view ownership producer tracks rebinding snapshots field overlap and CFG lifetimes" {
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet mut view = a[..]\nview = b[..]\nlet moved = a\n@println(view, moved)}", null);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet mut view = a[..]\nlet saved = view\nview = b[..]\nlet moved = a\n@println(saved, view)}", .borrowed);
    try testOwnerBorrowSource("let R = struct {a: []int, b: []int,}\nlet main: () = {let r = R.[a = [1], b = [2]]\nlet view = r.a[..]\nlet moved = r.b\n@println(view, moved)}", null);
    try testOwnerBorrowSource("let R = struct {a: []int, b: []int,}\nlet main: () = {let r = R.[a = [1], b = [2]]\nlet view = r.a[..]\nlet moved = r\n@println(view)}", .borrowed);
    try testOwnerBorrowSource("let R = struct {a: []int, b: []int,}\nlet main: () = {let mut r = R.[a = [1], b = [2]]\nlet view = r.a[..]\nr.a = [3]\n@println(view)}", .borrowed);
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [1]\nlet view = items[..]\nif flag {@println(view)} else {let moved = items\n@println(moved)}}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [1]\nlet view = items[..]\nloop flag {@println(view)}\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [1]\nlet view = items[..]\nloop flag {let moved = items\n@println(view)\nbreak}}", .borrowed);
    try testOwnerBorrowSource("let main: (flag: bool) = {loop flag {let items = [1]\nlet view = items[..]\n@println(view)\nlet moved = items\n@println(moved)}}", null);
}

fn expectOwnerAssertionError(expected: anyerror, result: anyerror!void) !void {
    if (result) |_| return error.ExpectedAssertionError else |err| {
        if (err == error.OutOfMemory) return err;
        try std.testing.expectEqual(expected, err);
    }
}

fn testViewOwnerAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    try t.ir.source_lengths.appendSlice(allocator, &.{ 100, 200 });
    const view = try t.ir.internType(.{ .array_view = t.boolean });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const good = try t.ir.addFunction("expired", signature, span);
    const bad = try t.ir.addFunction("live", signature, span);
    var code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = view, .span = span, .op = .{ .array_view_slice = .{ .base = @fromBackingInt(2), .start = null, .end = null } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(3)}, .newline = true } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(5) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    };
    for (&code, 0..) |*instruction, i| instruction.span = .{ .start = @intCast(i * 2), .end = @intCast(i * 2 + 1) };
    code[3].span.source = @fromBackingInt(1);
    try t.ir.setFunctionBody(good, &code, @fromBackingInt(7));
    code[4].ty = t.array;
    code[4].op = .{ .local_load = @fromBackingInt(1) };
    code[5].op = .{ .local_slot = @fromBackingInt(4) };
    code[6].ty = t.unit;
    code[6].op = .{ .print = .{ .args = &.{@fromBackingInt(3)}, .newline = true } };
    try t.ir.setFunctionBody(bad, &code, @fromBackingInt(7));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, good);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .view_loans = produced.view_loans.items };
    try t.ir.setMoveAssertions(good, assertions);
    const retained = t.ir.getFunction(good).?.move_assertions.?;
    try std.testing.expect(retained.view_loans.ptr != produced.view_loans.items.ptr);
    var conflict_producer = try AccessProducer.initFunction(allocator, &t.ir, &ownership, bad);
    defer conflict_producer.deinit();
    const rejected: Ir.MoveAssertions = .{ .places = conflict_producer.places.items, .accesses = conflict_producer.accesses.items, .view_loans = conflict_producer.view_loans.items };
    const conflict = (try t.ir.checkMoveAssertions(bad, rejected)).?;
    try std.testing.expectEqual(ConflictKind.borrowed, conflict.kind);
    try std.testing.expectEqual(code[4].span, conflict.access);
    try std.testing.expectEqual(code[3].span, conflict.origin);
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(bad, rejected));
    try std.testing.expect(t.ir.getFunction(bad).?.move_assertions == null);
    for (0..4) |variant| {
        var invalid = [_]ViewLoan{produced.view_loans.items[0]};
        switch (variant) {
            0 => invalid[0].owner = produced.places.items.len,
            1 => invalid[0].origin = @fromBackingInt(7),
            2 => invalid[0].owner = produced.values[7].?,
            3 => invalid[0].origin = @fromBackingInt(999),
            else => unreachable,
        }
        try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(good, .{ .places = assertions.places, .accesses = assertions.accesses, .view_loans = &invalid }));
    }
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(good, .{ .places = assertions.places, .accesses = assertions.accesses }));
    const duplicate = [_]ViewLoan{ produced.view_loans.items[0], produced.view_loans.items[0] };
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(good, .{ .places = assertions.places, .accesses = assertions.accesses, .view_loans = &duplicate }));
    {
        errdefer {
            const previous = t.ir.getFunction(good).?.move_assertions.?;
            std.debug.assert(previous.places.ptr == retained.places.ptr and previous.accesses.ptr == retained.accesses.ptr and previous.view_loans.ptr == retained.view_loans.ptr);
        }
        try t.ir.setMoveAssertions(good, assertions);
    }
    // Reverification must derive current lifetimes, not trust cached publication.
    const instructions = @constCast(t.ir.getFunction(good).?.body.?.instructions);
    const original = instructions[4];
    instructions[4].op = .{ .constant = t.unit_value };
    instructions[7].op = original.op;
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.verify());
    instructions[4] = original;
    instructions[7].op = .{ .constant = t.unit_value };
    try t.ir.verify();
}

test "view ownership producer validates published loans lifetimes and allocation failures" {
    try testViewOwnerAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testViewOwnerAllocation, .{});
}

test "reference ownership producer freezes live shared owners and expires loans at last use" {
    const inspect = "let inspect: (p: &[]int) = {}\n";
    try testOwnerBorrowSource(inspect ++ "let main: () = {let items = [1]\nlet p = &items\nlet moved = items\ninspect(p)}", .borrowed);
    try testOwnerBorrowSource(inspect ++ "let main: () = {let items = [1]\nlet p = &items\ninspect(p)\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource("let consume: (items: []int, p: &[]int) = {}\nlet main: () = {let items = [1]\nlet p = &items\nconsume(items, p)}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let x = 1\nlet p = &x\nlet copy = x\n@println(p.*, copy)}", null);
    try testOwnerBorrowSource("let main: () = {let mut x: u8 = 1\nlet p = &x\np.* += 1\n@println(x)}", null);
    try testOwnerBorrowSource("let inspect: (p: &() -> []int) = {}\nlet main: () = {let items = [1]\nlet f = () -> []int {items}\nlet p = &f\nlet g = f\ninspect(p)}", .borrowed);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet p = &items\nlet copy = @clone(p.*)\n@println(items, copy)}", null);
}

test "reference ownership producer follows rebind snapshots branches and loop lifetimes" {
    const inspect = "let inspect: (p: &[]int) = {}\n";
    try testOwnerBorrowSource(inspect ++ "let main: () = {let a = [1]\nlet b = [2]\nlet mut p = &a\np = &b\nlet moved = a\ninspect(p)}", null);
    try testOwnerBorrowSource("let inspect: (p: &[]int, n: int) = {}\nlet main: () = {let a = [1]\nlet b = [2]\nlet mut p = &a\ninspect(p, {p = &b\nlet moved = a\n1})}", .borrowed);
    try testOwnerBorrowSource(inspect ++ "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet mut p = &a\nif flag {p = &b}\nlet moved = a\ninspect(p)}", .borrowed);
    try testOwnerBorrowSource(inspect ++ "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet c = [3]\nlet mut p = &a\nif flag {p = &b} else {p = &c}\nlet moved = a\ninspect(p)}", null);
    try testOwnerBorrowSource(inspect ++ "let main: (flag: bool) = {let items = [1]\nlet p = &items\nloop flag {let moved = items\ninspect(p)\nbreak}}", .borrowed);
    try testOwnerBorrowSource(inspect ++ "let main: (flag: bool) = {let items = [1]\nlet p = &items\nloop flag {inspect(p)}\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource(inspect ++ "let main: (flag: bool) = {loop flag {let items = [1]\nlet p = &items\ninspect(p)\nlet moved = items\n@println(moved)}}", null);
}

fn expectTemporaryMoveRejection(result: ProducerError!AccessProducer) !void {
    var unexpected = result catch |err| {
        if (err == error.OutOfMemory) return err;
        return std.testing.expectEqual(error.UnsupportedOwnershipOperation, err);
    };
    unexpected.deinit();
    return error.ExpectedProducerError;
}

test "borrowed length producer observes local and incoming arrays without moving them" {
    try testOwnerBorrowSource("let main: () = {let items = [1, 2]\nlet p = &items\n@println(@len(p.*), @len(p.*))\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource("let main: (p: &[]int) -> uint = @len(p.*)", null);
    try testOwnerBorrowSource("let main: (again: bool, p: &[]int) -> uint = {let mut result: uint = 0\nloop again {result += @len(p.*)}\nresult}", null);
    try testOwnerBorrowSource("let main: () = {let mut items: []int = [1]\nlet p = &items\n@println(@len(p.*))\np.* = [2, 3]\n@println(items)}", null);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet p = &items\nlet moved = items\n@println(@len(p.*))}", .use_after_move);
}

test "borrowed length producer supports fields indexed pointees and borrowed iteration" {
    const record = "let R = struct {items: []int, other: []int,}\n";
    try testOwnerBorrowSource(record ++ "let main: () = {let record = R.[items = [1, 2], other = [3]]\nlet p = &record.items\n@println(@len(p.*))\nlet moved = record\n@println(moved.items, moved.other)}", null);
    try testOwnerBorrowSource("let main: () = {let rows = [[1, 2], [3]]\nlet p = &rows[0]\n@println(@len(p.*))\n@println(rows)}", null);
    try testOwnerBorrowSource("let main: () = {let rows = [[1, 2], [3]]\nloop &row in rows {@println(@len(row.*))}\n@println(rows)}", null);
    try testOwnerBorrowSource("let main: (again: bool) = {let rows = [[1, 2], [3]]\nloop again {let p = &rows[0]\n@println(@len(p.*))}\n@println(rows)}", null);
}

test "borrowed length producer retains owner alias snapshot and open hole restrictions" {
    try testProducerError(std.testing.allocator, "let main: (p: &[]int) -> uint = {let alias = p.*\n@len(alias)}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: (again: bool) = {let rows = [[1]]\nlet p = &rows[0]\nloop again {@println(@len(p.*))}\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: (p: &mut []int, q: &[]int, replacement: []int) = {let old = p.*\nlet size = @len(q.*)\np.* = replacement\n}", error.UnsupportedOwnershipOperation);
}

fn testBorrowedLength(allocator: std.mem.Allocator, incoming: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const count = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .unsigned } });
    const reference = try t.ir.internType(.{ .reference = .{ .child = t.array, .mutable = false } });
    const signature = try t.ir.internType(.{ .function = .{ .params = if (incoming) &.{reference} else &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("borrowed_length", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = if (incoming) t.unit else t.array, .span = span, .op = if (incoming) .{ .reference_parameter = .{ .index = 0, .ty = reference } } else .{ .array_literal = &.{} } },
        .{ .ty = if (incoming) t.unit else t.array, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.unit, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .borrow_reserve = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .borrow_start = .{ .reservation = @fromBackingInt(2), .index = null, .mutable = false } } },
        .{ .ty = t.unit, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .reference_slot = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .reference_load = @fromBackingInt(4) } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(if (incoming) 0 else 5) } },
        .{ .ty = count, .span = span, .op = .{ .array_len = @fromBackingInt(6) } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(7)}, .newline = true } } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    }, @fromBackingInt(9));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const owner = produced.values[if (incoming) @as(usize, 0) else 1].?;
    try std.testing.expectEqual(owner, produced.values[6].?);
    for (produced.accesses.items) |access| try std.testing.expect(access.kind != .consume or access.place != owner);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const code = @constCast(t.ir.getFunction(function).?.body.?.instructions);
    const saved7 = code[7];
    const saved8 = code[8];
    const saved9 = code[9];
    defer {
        code[7] = saved7;
        code[8] = saved8;
        code[9] = saved9;
    }
    code[9].op = .{ .print = .{ .args = &.{@fromBackingInt(6)}, .newline = true } };
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.verify());
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(function, assertions));
    code[7] = .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } };
    code[8] = .{ .ty = count, .span = span, .op = .{ .array_len = @fromBackingInt(6) } };
    code[9].op = .{ .print = .{ .args = &.{@fromBackingInt(8)}, .newline = true } };
    try t.ir.verifyBodyStructure(function, t.ir.getFunction(function).?.body.?);
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.verify());
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "borrowed length producer publication single use adjacency and OOM" {
    for ([_]bool{ false, true }) |incoming| {
        try testBorrowedLength(std.testing.allocator, incoming);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testBorrowedLength, .{incoming});
    }
}

test "local reference replacement initializes owned targets and consumes incoming values" {
    try testOwnerBorrowSource("let main: () = {let mut items: []int = [1]\nlet replacement = [2]\nlet p = &items\np.* = replacement\n@println(items)}", null);
    try testOwnerBorrowSource("let main: () = {let mut items: []int = [1]\nlet replacement = [2]\nlet p = &items\np.* = replacement\n@println(replacement)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let mut items = [1]\nlet p = &items\np.* = @clone(p.*)\n@println(items)}", null);
}

test "local reference replacement preserves nested field owners and callable bounds" {
    const types = "let Inner = struct {items: []int, other: []int,}\nlet Outer = struct {inner: Inner, id: int,}\n";
    try testOwnerBorrowSource(types ++ "let main: () = {let mut record = Outer.[inner = Inner.[items = [1], other = [2]], id = 3]\nlet p = &record.inner.items\np.* = [4]\n@println(record.inner.items, record.inner.other, record.id)}", null);
    try testOwnerBorrowSource(types ++ "let main: () = {let mut record = Outer.[inner = Inner.[items = [1], other = [2]], id = 3]\nlet replacement = Inner.[items = [4], other = [5]]\nlet p = &record.inner\np.* = replacement\n@println(record.inner.items, record.id)}", null);
    const fields = "let Job = struct {run: () -> []int, id: int,}\nlet main: () = {let data = [1]\nlet mut job = Job.[run = () -> []int {data}, id = 1]\nlet replacement = Job.[run = () -> []int {[2]}, id = 2]\nlet p = &job\np.* = replacement\n";
    try testOwnerBorrowSource(fields ++ "@println(job.run(), replacement.run(), job.id)}", null);
    try testOwnerBorrowSource(fields ++ "@println(job.run(), job.run())}", .use_after_move);
}

test "local reference replacement supports normal control flow without an ownership hole" {
    const prefix = "let main: (again: bool) = {let mut items = [1]\nlet p = &items\n";
    try testOwnerBorrowSource(prefix ++ "if again {p.* = [2]}\n@println(items)}", null);
    try testOwnerBorrowSource(prefix ++ "loop again {p.* = [2]}\n@println(items)}", null);
    try testOwnerBorrowSource(prefix ++ "if again {p.* = @clone(p.*)}\n@println(items)}", null);
    const fields = "let R = struct {items: []int, other: []int,}\nlet main: (again: bool) = {let mut record = R.[items = [1], other = [2]]\nlet p = &record.items\n";
    try testOwnerBorrowSource(fields ++ "loop again {p.* = [3]}\n@println(record.items, record.other)}", null);
}

test "local reference replacement retains indexed and open hole restrictions" {
    try testProducerError(std.testing.allocator, "let main: () = {let mut rows = [[1]]\nlet p = &rows[0]\np.* = [2]\n@println(rows)}", error.UnsupportedOwnershipOperation);
    try testOwnerBorrowSource("let main: () = {let mut a = [1]\nlet mut b = [2]\nlet mut p = &a\np = &b\np.* = [3]\n@println(a, b)}", null);
    try testProducerError(std.testing.allocator, "let main: () = {let mut a: []int = [1]\nlet mut b: []int = [2]\nlet replacement = [3]\nlet p = &a\nlet q = &b\nlet old = p.*\nq.* = replacement\np.* = old\n}", error.UnsupportedOwnershipOperation);
}

test "rebound reference write producer resolves definite branch and loop targets" {
    const prefix = "let main: (again: bool) = {let mut a: []int = [1]\nlet mut b: []int = [2]\nlet mut p = &a\n";
    try testOwnerBorrowSource(prefix ++ "if again {p = &b\np.* = [3]} else {p.* = [4]}\n@println(a, b)}", null);
    try testOwnerBorrowSource(prefix ++ "loop again {p = &b\np.* = [3]}\n@println(a, b)}", null);
    try testOwnerBorrowSource(prefix ++ "if again {p = &b}\np = &a\np.* = [3]\n@println(a, b)}", null);
}

test "rebound reference write producer preserves evaluated capabilities and field paths" {
    try testOwnerBorrowSource("let main: () = {let mut a: []int = [1]\nlet mut b: []int = [2]\nlet mut p = &a\np.* = {p = &b\n[3]}\np.* = [4]\n@println(a, b)}", null);
    const types = "let Inner = struct {items: []int, other: []int,}\nlet Outer = struct {inner: Inner, id: int,}\n";
    try testOwnerBorrowSource(types ++ "let main: () = {let mut a = Outer.[inner = Inner.[items = [1], other = [2]], id = 3]\nlet mut b = Outer.[inner = Inner.[items = [4], other = [5]], id = 6]\nlet mut p = &a.inner\np = &b.inner\np.items = [7]\n@println(a.inner.items, b.inner.items, a.id, b.id)}", null);
    const policies = "let Job = struct {run: () -> []int,}\nlet main: () = {let first = [1]\nlet incoming = [3]\nlet mut a = Job.[run = () -> []int {first}]\nlet mut b = Job.[run = () -> []int {[2]}]\nlet mut p = &a\np = &b\np.run = () -> []int {incoming}\n}";
    try testProducerError(std.testing.allocator, policies, error.UnresolvedOwnership);
}

test "rebound reference write producer retains ambiguous and temporary move restrictions" {
    const prefix = "let main: (again: bool) = {let mut a: []int = [1]\nlet mut b: []int = [2]\nlet mut p = &a\n";
    try testProducerError(std.testing.allocator, prefix ++ "if again {p = &b}\np.* = [3]\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: () = {let mut a: []int = [1]\nlet mut b: []int = [2]\nlet replacement = [3]\nlet mut p = &a\np = &b\nlet old = p.*\np.* = replacement\n}", error.UnsupportedOwnershipOperation);
}

fn testReboundReferenceWrite(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("rebound_write", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(4) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(7), .index = null, .mutable = true } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(8) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(9) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(11), .index = null, .mutable = true } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_rebind = .{ .slot = @fromBackingInt(9), .borrow = @fromBackingInt(12) } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(9) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(5) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(10), .value = @fromBackingInt(15), .path = &.{} } } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(14), .value = @fromBackingInt(17), .path = &.{} } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{ @fromBackingInt(19), @fromBackingInt(20) }, .newline = true } } },
    }, @fromBackingInt(21));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const a = produced.values[1].?;
    const b = produced.values[3].?;
    var first = false;
    var second = false;
    for (produced.accesses.items) |access| {
        if (access.kind != .initialize) continue;
        if (@backingInt(access.at) == 16) {
            try std.testing.expect(access.place != b);
            if (access.place == a) first = true;
        }
        if (@backingInt(access.at) == 18) {
            try std.testing.expect(access.place != a);
            if (access.place == b) second = true;
        }
    }
    try std.testing.expect(first and second);
    const body = t.ir.getFunction(function).?.body.?;
    const wrong_owner = try BorrowCheck.checkOwnerTransfers(allocator, &t.ir, &ownership, body, produced.places.items, &.{.{ .at = @fromBackingInt(16), .place = b, .kind = .initialize }}, produced.reference_loans.items);
    try std.testing.expectEqual(ConflictKind.borrowed, wrong_owner.?.kind);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(body.instructions)[21];
    const saved = instruction.op.print.args;
    defer instruction.op.print.args = saved;
    for ([_]Ir.ValueId{ @fromBackingInt(6), @fromBackingInt(15) }) |invalid| {
        instruction.op.print.args = &.{invalid};
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
        try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
    }
}

test "rebound reference write producer publication target identity and OOM" {
    try testReboundReferenceWrite(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReboundReferenceWrite, .{});
}

const LocalReferenceTarget = enum { whole, field, member };

fn testLocalReferenceReplacement(allocator: std.mem.Allocator, mode: LocalReferenceTarget) !void {
    const field = mode != .whole;
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 66, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{ .{ .name = "items", .ty = t.array, .span = span }, .{ .name = "other", .ty = t.array, .span = span } });
    const container = if (field) record else t.array;
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("replace", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = container, .span = span, .op = if (field) .{ .record_init = &.{ @fromBackingInt(0), @fromBackingInt(1) } } else .{ .array_literal = &.{} } },
        .{ .ty = container, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(4) } },
        .{ .ty = container, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(7), .index = null, .mutable = true, .path = if (mode == .field) &.{0} else &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(8) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(9) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(5) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(10), .value = @fromBackingInt(11), .path = if (mode == .member) &.{0} else &.{} } } },
        .{ .ty = container, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(13)}, .newline = true } } },
    }, @fromBackingInt(14));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    if (mode == .member) {
        const body = t.ir.getFunction(function).?.body.?;
        const ancestor = try BorrowCheck.checkOwnerTransfers(allocator, &t.ir, &ownership, body, produced.places.items, &.{.{ .at = @fromBackingInt(12), .place = produced.values[3].?, .kind = .initialize }}, produced.reference_loans.items);
        try std.testing.expectEqual(ConflictKind.borrowed, ancestor.?.kind);
    }
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(t.ir.getFunction(function).?.body.?.instructions)[14];
    const saved = instruction.op.print.args;
    defer instruction.op.print.args = saved;
    for ([_]Ir.ValueId{ @fromBackingInt(6), @fromBackingInt(11) }) |invalid| {
        instruction.op.print.args = &.{invalid};
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
        try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
    }
}

test "local reference replacement publication stale snapshots and OOM" {
    for ([_]bool{ false, true }) |field| {
        const mode: LocalReferenceTarget = if (field) .field else .whole;
        try testLocalReferenceReplacement(std.testing.allocator, mode);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testLocalReferenceReplacement, .{mode});
    }
}

test "reference member replacement composes local selection paths and preserves siblings" {
    const types = "let Inner = struct {items: []int, other: []int,}\nlet Outer = struct {inner: Inner, id: int,}\n";
    try testOwnerBorrowSource(types ++ "let main: () = {let mut record = Outer.[inner = Inner.[items = [1], other = [2]], id = 3]\nlet p = &record\np.inner.items = [4]\np.id = 5\n@println(record.inner.items, record.inner.other, record.id)}", null);
    try testOwnerBorrowSource(types ++ "let main: () = {let mut record = Outer.[inner = Inner.[items = [1], other = [2]], id = 3]\nlet p = &record.inner\np.items = [4]\n@println(record.inner.items, record.inner.other, record.id)}", null);
    const fields = "let Job = struct {run: () -> []int, id: int,}\nlet main: () = {let data = [1]\nlet mut job = Job.[run = () -> []int {data}, id = 1]\nlet p = &job\np.run = () -> []int {[2]}\np.id = 2\n";
    try testOwnerBorrowSource(fields ++ "@println(job.run(), job.id)}", null);
    try testOwnerBorrowSource(fields ++ "@println(job.run(), job.run())}", .use_after_move);
}

test "reference member replacement handles incoming pointees and normal CFG writes" {
    const types = "let Inner = struct {items: []int, id: int,}\nlet Outer = struct {inner: Inner, other: []int,}\n";
    try testOwnerBorrowSource(types ++ "let main: (p: &mut Outer, value: []int) = {p.inner.items = value\np.inner.id = 2\n}", null);
    try testOwnerBorrowSource(types ++ "let main: (p: &mut Outer, value: []int) = {p.inner.items = value\n@println(value)}", .use_after_move);
    try testOwnerBorrowSource(types ++ "let main: (again: bool) = {let mut record = Outer.[inner = Inner.[items = [1], id = 2], other = [3]]\nlet p = &record\nloop again {p.inner.items = [4]\np.inner.id = 5}\n@println(record.inner.items, record.other)}", null);
}

test "reference member replacement preserves whole pointee hole and indexed restrictions" {
    const types = "let R = struct {items: []int, id: int,}\n";
    try testProducerError(std.testing.allocator, types ++ "let main: () = {let mut record = R.[items = [1], id = 2]\nlet replacement = [3]\nlet p = &record\nlet old = p.*\np.items = replacement\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, types ++ "let main: () = {let mut rows = [R.[items = [1], id = 2]]\nlet p = &rows[0]\np.items = [3]\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, types ++ "let main: () = {let mut items: []int = [1]\nlet mut record = R.[items = [2], id = 3]\nlet p = &items\nlet q = &record\nlet old = p.*\nq.id = 4\np.* = old\n}", error.UnsupportedOwnershipOperation);
}

test "reference member replacement publication ancestor protection and OOM" {
    try testLocalReferenceReplacement(std.testing.allocator, .member);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testLocalReferenceReplacement, .{LocalReferenceTarget.member});
}

test "block local temporary moves support branches and restored incoming returns" {
    try testOwnerBorrowSource("let main: (flag: bool) = {let mut items: []int = [1]\nlet replacement = [2]\nlet p = &items\nif flag {let old = p.*\np.* = replacement\n@println(old)}\n@println(items)}", null);
    try testOwnerBorrowSource("let main: (flag: bool, p: &mut []int, replacement: []int) -> []int = {if flag {let old = p.*\np.* = replacement\nreturn old}\nreplacement}", null);
    try testOwnerBorrowSource("let main: (flag: bool, p: &mut []int, replacement: []int) = {if flag {let old = p.*\np.* = replacement} else {let old = p.*\np.* = replacement}\n}", null);
}

test "block local temporary moves support fresh loop values and selected field intervals" {
    const types = "let Inner = struct {items: []int, other: []int,}\nlet Outer = struct {inner: Inner, id: int,}\n";
    try testOwnerBorrowSource(types ++ "let main: (again: bool) = {let mut record = Outer.[inner = Inner.[items = [1], other = [2]], id = 3]\nlet p = &record.inner.items\nloop again {let replacement = [4]\nlet old = p.*\np.* = replacement\n@println(old)}\n@println(record.inner.items, record.inner.other, record.id)}", null);
    try testOwnerBorrowSource("let main: (again: bool, p: &mut []int) = {loop again {let replacement = [1]\nlet old = p.*\np.* = replacement\n@println(old)}\n}", null);
    try testOwnerBorrowSource("let main: (again: bool, p: &mut []int, replacement: []int) = {loop again {let old = p.*\np.* = replacement}\n}", .use_after_move);
}

test "block local temporary moves reject holes across branches merges and backedges" {
    try testProducerError(std.testing.allocator, "let main: (flag: bool, p: &mut []int, left: []int, right: []int) -> []int = {let old = p.*\nif flag {p.* = left} else {p.* = right}\nold}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: (flag: bool, p: &mut []int, replacement: []int) = {if flag {let old = p.*\n}\np.* = replacement\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: (again: bool, p: &mut []int) = {loop again {let old = p.*\n}\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: (again: bool, p: &mut []int, replacement: []int) = {let old = p.*\nloop again {p.* = replacement}\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: (flag: bool, p: &mut []int, replacement: []int) = {if flag {let old = p.*\n} else {p.* = replacement}\n}", error.UnsupportedOwnershipOperation);
}

test "block local temporary moves retain observable effect and terminating path restrictions" {
    const prefix = "let observe: () = {}\nlet main: (flag: bool, p: &mut []int, replacement: []int) = {if flag {let old = p.*\n";
    try testProducerError(std.testing.allocator, prefix ++ "observe()\np.* = replacement}\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, prefix ++ "@println(old)\np.* = replacement}\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, prefix ++ "@panic(\"stop\")}\n}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, prefix ++ "return}\n}", error.UnsupportedOwnershipOperation);
}

fn testBlockLocalTemporaryMove(allocator: std.mem.Allocator, looping: bool, tail_restore: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const reference = try t.ir.internType(.{ .reference = .{ .child = t.array, .mutable = true } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{ reference, t.boolean, t.array }, .result = t.unit } });
    const function = try t.ir.addFunction("block_move", signature, span);
    const end: u32 = if (tail_restore) 10 else 11;
    const restored: Ir.ValueId = @fromBackingInt(if (tail_restore) 9 else 10);
    const code = [_]Ir.Instruction{
        .{ .ty = t.unit, .span = span, .op = .{ .reference_parameter = .{ .index = 0, .ty = reference } } },
        .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 1 } },
        .{ .ty = t.array, .span = span, .op = .{ .parameter = 2 } },
        .{ .ty = t.boolean, .span = span, .op = .{ .unary = .{ .op = .bool_not, .operand = @fromBackingInt(1) } } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(4) } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(6) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(5) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(0), .value = @fromBackingInt(8), .path = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = if (looping) .{ .loop = .{ .condition_start = 3, .body_start = 4, .condition = @fromBackingInt(3), .body = restored, .else_start = end, .else_value = @fromBackingInt(11) } } else .{ .branch = .{ .condition = @fromBackingInt(3), .then_start = 4, .else_start = end, .then_value = restored, .else_value = @fromBackingInt(11) } } },
    };
    try t.ir.publishFunctionBody(function, &code, @fromBackingInt(12));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const body = t.ir.getFunction(function).?.body.?;
    const edges = try ControlFlow.build(allocator, body);
    defer allocator.free(edges);
    const original_edge = edges[3];
    edges[3][1] = 9;
    defer edges[3] = original_edge;
    try expectOwnerAssertionError(error.UnsupportedOwnershipOperation, AccessProducer.validateTemporaryMoves(allocator, &t.ir, &ownership, body, edges, null));
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(body.instructions)[12];
    const saved = instruction.op;
    if (looping) instruction.op.loop.body_start = 9 else instruction.op.branch.then_start = 9;
    defer instruction.op = saved;
    const restoration = &@constCast(body.instructions)[9];
    const original_value = restoration.op.borrow_store.value;
    restoration.op.borrow_store.value = @fromBackingInt(2);
    defer restoration.op.borrow_store.value = original_value;
    try t.ir.verifyBodyStructure(function, body);
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.verify());
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "block local temporary moves publication CFG boundaries and OOM" {
    for ([_]bool{ false, true }) |looping| for ([_]bool{ false, true }) |tail_restore| {
        try testBlockLocalTemporaryMove(std.testing.allocator, looping, tail_restore);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testBlockLocalTemporaryMove, .{ looping, tail_restore });
    };
}

test "temporary reference move local source replacement returns extracted value and observes owner" {
    try testOwnerBorrowSource(
        \\let main: () -> []int = {
        \\    let mut items: []int = [1]
        \\    let replacement: []int = [2]
        \\    let p = &items
        \\    let extracted = p.*
        \\    p.* = replacement
        \\    @println(items)
        \\    extracted
        \\}
    , null);
    try testOwnerBorrowSource(
        \\let main: () -> []int = {
        \\    let mut items: []int = [1]
        \\    let replacement: []int = [2]
        \\    let p: &mut []int = &items
        \\    let extracted = p.*
        \\    p.* = replacement
        \\    let restored = p.*
        \\    p.* = restored
        \\    @println(items)
        \\    extracted
        \\}
    , null);
}

test "temporary field reference move restores selected nested pointee and preserves siblings" {
    const types = "let Inner = struct {items: []int, other: []int,}\nlet Outer = struct {inner: Inner, id: int,}\n";
    try testOwnerBorrowSource(types ++ "let main: () -> []int = {let mut record = Outer.[inner = Inner.[items = [1], other = [2]], id = 3]\nlet replacement = [4]\nlet p: &mut []int = &record.inner.items\nlet old = p.*\np.* = replacement\n@println(record.inner.items, record.inner.other, record.id)\nold}", null);
    try testOwnerBorrowSource(types ++ "let main: () -> []int = {let mut record = Outer.[inner = Inner.[items = [1], other = [2]], id = 3]\nlet replacement = [4]\nlet p = &record.inner.items\nlet old = p.*\np.* = replacement\nlet again = p.*\np.* = again\n@println(record.inner.items, record.inner.other)\nold}", null);
    try testOwnerBorrowSource("let plain: () -> int = 1\nlet R = struct {items: []int, callback: () -> int,}\nlet main: () -> []int = {let mut record = R.[items = [1], callback = plain]\nlet replacement = [2]\nlet p = &record.items\nlet old = p.*\np.* = replacement\n@println(record.callback())\nold}", null);
    try testOwnerBorrowSource(types ++ "let main: () -> Inner = {let mut record = Outer.[inner = Inner.[items = [1], other = [2]], id = 3]\nlet replacement = Inner.[items = [4], other = [5]]\nlet p = &record.inner\nlet old = p.*\np.* = replacement\n@println(record.inner.items, record.id)\nold}", null);
}

test "temporary field reference move transfers restored fields in separate intervals" {
    const types = "let R = struct {left: []int, right: []int,}\n";
    try testOwnerBorrowSource(types ++ "let main: () = {let mut record = R.[left = [1], right = [2]]\nlet first = [3]\nlet second = [4]\nlet p = &record.left\nlet left = p.*\np.* = first\nlet q = &record.right\nlet right = q.*\nq.* = second\n@println(record.left, record.right, left, right)}", null);
    try testOwnerBorrowSource(types ++ "let main: () = {let mut record = R.[left = [1], right = [2]]\nlet replacement = [3]\nlet p = &record.left\nlet old = p.*\np.* = replacement\n@println(replacement)}", .use_after_move);
}

test "temporary field reference move rejects missing wrong and observable restoration" {
    const prefix = "let R = struct {left: []int, right: []int,}\nlet main: () -> []int = {let mut record = R.[left = [1], right = [2]]\nlet replacement = [3]\nlet p = &record.left\nlet old = p.*\n";
    try testProducerError(std.testing.allocator, prefix ++ "old}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, prefix ++ "record.right = replacement\nold}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, prefix ++ "@println(1)\np.* = replacement\nold}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, prefix ++ "let sibling = record.right\nold}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let R = struct {items: []int,}\nlet main: () -> []int = {let mut record = R.[items = [1]]\nlet replacement = [2]\nlet p: &[]int = &record.items\nlet old = p.*\nold}", error.UnsupportedOwnershipOperation);
}

fn testTemporaryFieldMove(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 65, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{ .{ .name = "left", .ty = t.array, .span = span }, .{ .name = "right", .ty = t.array, .span = span } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const function = try t.ir.addFunction("replace_field", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(0), @fromBackingInt(1) } } },
        .{ .ty = record, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(4) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(6), .index = null, .mutable = true, .path = &.{0} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(7) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(8) } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(9) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(10) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(5) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(8) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(13), .value = @fromBackingInt(12), .path = &.{} } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(11) } },
    }, @fromBackingInt(15));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const root = produced.values[3].?;
    const selected = produced.fields.get(.{ .parent = root, .field = 0 }).?;
    var consumed = false;
    var restored = false;
    for (produced.accesses.items) |access| {
        if (@backingInt(access.at) == 10 and access.kind == .consume) {
            try std.testing.expect(access.place != root);
            if (access.place == selected) consumed = true;
        }
        if (@backingInt(access.at) == 14 and access.kind == .initialize) {
            try std.testing.expect(access.place != root);
            if (access.place == selected) restored = true;
        }
    }
    try std.testing.expect(consumed and restored);
    const body = t.ir.getFunction(function).?.body.?;
    const ancestor = try BorrowCheck.checkOwnerTransfers(allocator, &t.ir, &ownership, body, produced.places.items, &.{.{ .at = @fromBackingInt(10), .place = root, .kind = .consume }}, produced.reference_loans.items);
    try std.testing.expectEqual(ConflictKind.borrowed, ancestor.?.kind);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const instruction = &@constCast(body.instructions)[14];
    const saved = instruction.op;
    instruction.op = .{ .field_store = .{ .slot = @fromBackingInt(3), .index = 1, .value = @fromBackingInt(12) } };
    defer instruction.op = saved;
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.verify());
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "temporary field reference move publication reverification and OOM" {
    try testTemporaryFieldMove(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTemporaryFieldMove, .{});
}

test "temporary reference move local source rejects missing restore and owner read in gap" {
    try testProducerError(std.testing.allocator,
        \\let main: () -> []int = {
        \\    let mut items: []int = [1]
        \\    let p = &items
        \\    let extracted = p.*
        \\    extracted
        \\}
    , error.UnsupportedOwnershipOperation);
    // The reference is dead at the owner read, so ordinary borrow checking
    // accepts it; the producer must still reject the unfilled ownership hole.
    try testProducerError(std.testing.allocator,
        \\let main: () -> []int = {
        \\    let mut items: []int = [1]
        \\    let p = &items
        \\    let extracted = p.*
        \\    let observed = items
        \\    @println(observed)
        \\    extracted
        \\}
    , error.UnsupportedOwnershipOperation);
}

test "borrow clone source preserves local and incoming owners and nested clone policy" {
    for ([_][]const u8{
        "let main: () -> []int = {let items = [1]\nlet p = &items\nlet copy = @clone(p.*)\nlet again = @clone(p.*)\nlet moved = items\n@println(moved, again)\ncopy}",
        "let main: () -> []int = {let mut items: []int = [1]\nlet p: &mut []int = &items\nlet copy = @clone(p.*)\nlet again = @clone(p.*)\n@println(again)\nitems = [2]\n@println(items)\ncopy}",
        "let main: (p: &[]int) -> []int = {let copy = @clone(p.*)\nlet again = @clone(p.*)\n@println(again)\ncopy}",
        "let main: (p: &mut []int) -> []int = {let copy = @clone(p.*)\nlet again = @clone(p.*)\n@println(again)\ncopy}",
        "let Box = struct {values: []int,}\nlet main: () -> Box = {let box = Box.[values = [1]]\nlet p = &box\nlet copy = @clone(p.*)\n@println(box.values)\ncopy}",
        "let main: () = {let n = 1\nlet f = () -> int {n}\nlet items = [[f]]\nlet p = &items\nlet copy = @clone(p.*)\n@println(@len(items), @len(copy))}",
    }) |source| try testOwnerBorrowSource(source, null);
    try testSource(std.testing.allocator, "let main: () = {let items = [1]\nlet p = &items\nlet copy = @clone(p.*)\nlet moved = copy\n@println(copy, items)}", true);
    try testOwnerBorrowSource("let main: () = {let items = [1]\nlet p = &items\nlet copy = @clone(p.*)\nlet moved = items\nlet again = @clone(p.*)\n@println(copy, again, moved)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let items = [[1]]\nlet p = &items[0]\nlet copy = @clone(p.*)\n@println(items, copy)}", null);
    try testOwnerBorrowSource("let main: (flag: bool, p: &[]int) = {if flag {let copy = @clone(p.*)\n}}", null);
    try testProducerError(std.testing.allocator, "let main: () = {let a = [1]\nlet f = () -> []int {a}\nlet items = [[f]]\nlet p = &items\nlet copy = @clone(p.*)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let main: (p: &[]() -> int) = {let copy = @clone(p.*)\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let main: () = {let a = [1]\nlet f = () -> []int {a}\nlet p = &f\nlet copy = @clone(p.*)\n}", error.UnclonableClosure);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet mut p = &a\np = &b\nlet copy = @clone(p.*)\n@println(a, b, copy)}", null);
}

test "borrow clone rebound source resolves each loaded target without moving owners" {
    for ([_][]const u8{
        "let main: () = {let a = [1]\nlet b = [2]\nlet mut p = &a\nlet first = @clone(p.*)\np = &b\nlet moved = a\nlet second = @clone(p.*)\n@println(first, second, moved, b)}",
        "let main: () = {let a = [1]\nlet b = [2]\nlet mut p = &a\np = &b\np = &a\nlet moved = b\nlet copy = @clone(p.*)\n@println(copy, moved, a)}",
        "let R = struct {a: []int, b: []int,}\nlet main: () = {let r = R.[a = [1], b = [2]]\nlet mut p = &r.a\nlet first = @clone(p.*)\np = &r.b\nlet moved = r.a\nlet second = @clone(p.*)\n@println(first, second, moved)}",
        "let main: () = {let mut a: []int = [1]\nlet mut b: []int = [2]\nlet mut p: &mut []int = &a\nlet first = @clone(p.*)\np = &b\nlet second = @clone(p.*)\n@println(first, second, a, b)}",
        "let main: () = {let owned = [1]\nlet f = () -> []int {owned}\nlet n = 2\nlet g = () -> []int {[n]}\nlet a = [f]\nlet b = [g]\nlet mut p = &a\np = &b\nlet copy = @clone(p.*)\n@println(@len(copy))}",
    }) |source| try testOwnerBorrowSource(source, null);
    try testOwnerBorrowSource("let main: () = {let a = [1]\nlet b = [2]\nlet mut p = &a\np = &b\nlet moved = b\nlet copy = @clone(p.*)\n@println(copy, moved)}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: () = {let owned = [1]\nlet f = () -> []int {owned}\nlet n = 2\nlet g = () -> []int {[n]}\nlet a = [f]\nlet b = [g]\nlet mut p = &a\nlet copy = @clone(p.*)\np = &b\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet mut p = &a\nif flag {p = &b}\nlet copy = @clone(p.*)\n}", error.UnsupportedOwnershipOperation);
}

test "borrow clone rebound CFG uses definite reaching targets" {
    for ([_][]const u8{
        "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet mut p = &a\nif flag {p = &b\nlet copy = @clone(p.*)\n@println(copy)}\n@println(a, b)}",
        "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet mut p = &a\nif flag {p = &a}\np = &b\nlet moved = a\nlet copy = @clone(p.*)\n@println(copy, moved, b)}",
        "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet mut p = &a\nloop flag {p = &b\nlet copy = @clone(p.*)\n@println(copy)}\n@println(a, b)}",
        "let R = struct {a: []int, b: []int,}\nlet main: (flag: bool) = {let r = R.[a = [1], b = [2]]\nlet mut p = &r.a\nloop flag {p = &r.b\nlet copy = @clone(p.*)\n@println(copy)}\np = &r.b\nlet moved = r.a\nlet copy = @clone(p.*)\n@println(copy, moved)}",
        "let main: (flag: bool) = {let owned = [1]\nlet f = () -> []int {owned}\nlet n = 2\nlet g = () -> []int {[n]}\nlet a = [f]\nlet b = [g]\nlet mut p = &a\nloop flag {p = &b\nlet copy = @clone(p.*)\n@println(@len(copy))}}",
    }) |source| try testOwnerBorrowSource(source, null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet mut p = &a\nloop flag {p = &b\nlet copy = @clone(p.*)\nlet moved = b\n@println(copy, moved)}}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: (flag: bool) = {let a = [1]\nlet b = [2]\nlet mut p = &a\nloop flag {let copy = @clone(p.*)\np = &b\n@println(copy)}}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: (flag: bool) = {let owned = [1]\nlet f = () -> []int {owned}\nlet n = 2\nlet g = () -> []int {[n]}\nlet a = [f]\nlet b = [g]\nlet mut p = &b\nif flag {p = &a\nlet copy = @clone(p.*)\n}}", error.UnclonableClosure);
}

fn testReboundCloneAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    for ([_]bool{ false, true }) |saved| {
        const code = [_]Ir.Instruction{
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(4), .index = null, .mutable = false } } },
            .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(5) } },
            .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(6) } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(3) } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(8), .index = null, .mutable = false } } },
            .{ .ty = t.unit, .span = span, .op = .{ .reference_rebind = .{ .slot = @fromBackingInt(6), .borrow = @fromBackingInt(if (saved) 5 else 9) } } },
            .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(6) } },
            .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(11) } },
            .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(12) } },
            .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(7) } },
            .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(14) } },
            .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{ @fromBackingInt(15), @fromBackingInt(16) }, .newline = true } } },
        };
        const function = try t.ir.addFunction(if (saved) "rebind_saved_clone" else "rebind_clone", signature, span);
        try t.ir.publishFunctionBody(function, &code, @fromBackingInt(13));
        var ownership = try Ownership.init(allocator, &t.ir);
        defer ownership.deinit();
        var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
        defer produced.deinit();
        try std.testing.expectEqual(produced.values[if (saved) 1 else 3], produced.values[12]);
        try std.testing.expectEqual(produced.values[1], produced.values[14]);
        try std.testing.expect(produced.values[12] != produced.values[13]);
        try std.testing.expect(produced.values[14] != produced.values[15]);
        const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
        try t.ir.setMoveAssertions(function, assertions);
        try t.ir.verify();
        const retained = t.ir.getFunction(function).?.move_assertions.?;
        for (produced.accesses.items) |*access| {
            if (@backingInt(access.at) != 12) continue;
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
            try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
        }
        for (@constCast(retained.accesses)) |*access| {
            if (@backingInt(access.at) != 12) continue;
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
        }
        try t.ir.verify();
        // A raw mutable slot cannot stand in for a loaded SSA snapshot.
        var invalid = code;
        invalid[12].op.borrow_read = @fromBackingInt(6);
        const body: Ir.Body = .{ .instructions = &invalid, .result = @fromBackingInt(13) };
        try std.testing.expectError(error.InvalidOperation, t.ir.verifyBodyStructure(function, body));
    }
}

test "borrow clone rebound loaded snapshots publication reverification and OOM" {
    try testReboundCloneAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReboundCloneAllocation, .{});
}

test "borrow clone CFG source branches loops and zero trip preserve owners" {
    for ([_][]const u8{
        "let main: (flag: bool) = {let items = [1]\nlet p = &items\nif flag {let copy = @clone(p.*)\n@println(copy)} else {let copy = @clone(p.*)\n@println(copy)}\nlet moved = items\n@println(moved)}",
        "let main: (flag: bool) = {let mut items: []int = [1]\nlet p: &mut []int = &items\nloop flag {let copy = @clone(p.*)\n@println(copy)}\nitems = [2]\n@println(items)}",
        "let main: () = {let items = [1]\nloop false {let p = &items\nlet copy = @clone(p.*)\n@println(copy)}\nlet moved = items\n@println(moved)}",
        "let main: (flag: bool) = {loop flag {let items = [1]\nlet p = &items\nlet copy = @clone(p.*)\nlet moved = items\n@println(copy, moved)}}",
        "let main: (flag: bool, p: &[]int) = {loop flag {let copy = @clone(p.*)\n@println(copy)}\nlet again = @clone(p.*)\n@println(again)}",
        "let main: (flag: bool, p: &mut []int) = {if flag {let copy = @clone(p.*)\n@println(copy)} else {let copy = @clone(p.*)\n@println(copy)}}",
    }) |source| try testOwnerBorrowSource(source, null);
}

test "borrow clone CFG source detects path moves and backedge moves" {
    for ([_][]const u8{
        "let main: (flag: bool) = {let items = [1]\nlet p = &items\nif flag {let moved = items\n@println(moved)}\nlet copy = @clone(p.*)\n@println(copy)}",
        "let main: (flag: bool) = {let items = [1]\nlet p = &items\nloop flag {let copy = @clone(p.*)\nlet moved = items\n@println(copy, moved)}}",
        "let main: (flag: bool) = {let items = [1]\nlet p = &items\nloop flag {let moved = items\n@println(moved)}\nlet copy = @clone(p.*)\n@println(copy)}",
        "let main: (flag: bool) = {let items = [1]\nlet p = &items\nlet copy = @clone(p.*)\nif flag {let moved = copy\n@println(moved)}\n@println(copy, items)}",
    }) |source| try testOwnerBorrowSource(source, .use_after_move);
    // Mutation after the last straight-line clone is still forbidden when a
    // backedge or another arm keeps the reference live.
    for ([_][]const u8{
        "let main: (flag: bool) = {let mut items: []mut int = [1]\nlet p = &items\nloop flag {let copy = @clone(p.*)\nitems[0] = 2\n@println(copy)}}",
        "let main: (flag: bool) = {let mut items: []mut int = [1]\nlet p = &items\nif flag {items[0] = 2}\nlet copy = @clone(p.*)\n@println(copy)}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "cfg-borrow-conflict.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!sema.lowering_complete);
        var conflict = false;
        for (module.diagnostics.items) |diagnostic| {
            if (diagnostic.tag == .borrow_conflict) conflict = true;
        }
        try std.testing.expect(conflict);
    }
}

test "borrow clone CFG nested fields preserve sibling independence" {
    const prefix = "let Inner = struct {x: []int, y: []int,}\nlet Outer = struct {inner: Inner, other: []int,}\nlet main: (flag: bool) = {let r = Outer.[inner = Inner.[x = [1], y = [2]], other = [3]]\nlet p = &r.inner.x\n";
    try testOwnerBorrowSource(prefix ++ "if flag {let sibling = r.inner.y\n@println(sibling)}\nloop flag {let copy = @clone(p.*)\n@println(copy)}\nlet copy = @clone(p.*)\n@println(copy)}", null);
    try testOwnerBorrowSource(prefix ++ "if flag {let moved = r.inner\n@println(moved)}\nlet copy = @clone(p.*)\n@println(copy)}", .use_after_move);
    try testOwnerBorrowSource(prefix ++ "loop flag {let copy = @clone(p.*)\nlet moved = r.inner.x\n@println(copy, moved)}}", .use_after_move);
    try testOwnerBorrowSource("let Inner = struct {x: []int, y: []int,}\nlet main: (flag: bool) = {let r = Inner.[x = [1], y = [2]]\nlet p = &r\nif flag {let moved = r.y\n@println(moved)}\nlet copy = @clone(p.*)\n@println(copy.x)}", .use_after_move);
}

test "borrow clone CFG keeps callable facts fixed across conditional writes" {
    try testOwnerBorrowSource("let main: (flag: bool) = {let n = 1\nlet f = () -> int {n}\nlet items = [[f]]\nlet p = &items\nloop flag {let copy = @clone(p.*)\n@println(@len(copy))}}", null);
    // Empty replacement in an untaken arm must not turn forbidden or unknown
    // callable contents into a proven cloneable aggregate.
    try testProducerError(std.testing.allocator, "let main: (flag: bool) = {let a = [1]\nlet f = () -> []int {a}\nlet mut items: [][]() -> []int = [[f]]\nif flag {items = []}\nlet p = &items\nlet copy = @clone(p.*)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let main: (flag: bool, p: &mut [][]() -> int) = {if flag {p.* = []}\nlet copy = @clone(p.*)\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let main: (flag: bool) = {let n = 1\nlet f = () -> []int {[n]}\nlet mut items: []() -> []int = [f]\nif flag {let a = [2]\nitems = [() -> []int {a}]}\nlet p = &items\nlet copy = @clone(p.*)\n}", error.UnresolvedOwnership);
}

fn testCFGCloneAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const reference = try t.ir.internType(.{ .reference = .{ .child = t.array, .mutable = false } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{ reference, t.boolean }, .result = t.array } });
    for ([_]bool{ false, true }) |loop| {
        const code = [_]Ir.Instruction{
            .{ .ty = t.unit, .span = span, .op = .{ .reference_parameter = .{ .index = 0, .ty = reference } } },
            .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 1 } },
            .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(0) } },
            .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(3)}, .newline = true } } },
            .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(0) } },
            .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(5) } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(6)}, .newline = true } } },
            .{ .ty = t.unit, .span = span, .op = if (loop)
                .{ .loop = .{ .condition_start = 1, .body_start = 2, .condition = @fromBackingInt(1), .body = @fromBackingInt(4), .else_start = 5, .else_value = @fromBackingInt(7) } }
            else
                .{ .branch = .{ .condition = @fromBackingInt(1), .then_start = 2, .else_start = 5, .then_value = @fromBackingInt(4), .else_value = @fromBackingInt(7) } } },
            .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(0) } },
            .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(9) } },
        };
        const function = try t.ir.addFunction(if (loop) "loop_clone" else "branch_clone", signature, span);
        try t.ir.publishFunctionBody(function, &code, @fromBackingInt(10));
        var ownership = try Ownership.init(allocator, &t.ir);
        defer ownership.deinit();
        var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
        defer produced.deinit();
        const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
        try t.ir.setMoveAssertions(function, assertions);
        try t.ir.verify();
        const retained = t.ir.getFunction(function).?.move_assertions.?;
        for (produced.accesses.items) |*access| {
            if (@backingInt(access.at) != 2) continue;
            try std.testing.expectEqual(AccessKind.read, access.kind);
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
            try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
        }
        for (@constCast(retained.accesses)) |*access| {
            if (@backingInt(access.at) != 2) continue;
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
        }
        try t.ir.verify();
        {
            errdefer std.debug.assert(retained.accesses.ptr == t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
            try t.ir.setMoveAssertions(function, assertions);
        }
        try t.ir.verify();
    }
}

test "borrow clone CFG publication reverification and OOM" {
    try testCFGCloneAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCFGCloneAllocation, .{});
}

test "borrow clone indexed CFG refreshes snapshots inside branches and loops" {
    for ([_][]const u8{
        "let main: (flag: bool) = {let items = [[1]]\nif flag {let p = &items[0]\nlet copy = @clone(p.*)\n@println(copy)} else {let p = &items[0]\nlet copy = @clone(p.*)\n@println(copy)}\nlet moved = items\n@println(moved)}",
        "let main: (flag: bool) = {let items = [[1]]\nloop flag {let p = &items[0]\nlet copy = @clone(p.*)\n@println(copy)}\nlet moved = items\n@println(moved)}",
        "let main: () = {let items = [[1]]\nloop false {let p = &items[0]\nlet copy = @clone(p.*)\n@println(copy)}\nlet moved = items\n@println(moved)}",
        "let main: (flag: bool) = {loop flag {let items = [[1]]\nlet p = &items[0]\nlet copy = @clone(p.*)\nlet moved = items\n@println(copy, moved)}}",
        "let main: (flag: bool) = {let mut items: []mut []int = [[1]]\nloop flag {let p = &items[0]\nlet copy = @clone(p.*)\nitems[0] = [2]\n@println(copy)}\n@println(items)}",
    }) |source| try testOwnerBorrowSource(source, null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [[1]]\nloop flag {let p = &items[0]\nlet copy = @clone(p.*)\nlet moved = items\n@println(copy, moved)}}", .use_after_move);
    try testOwnerBorrowSource("let main: (flag: bool) = {let items = [[1]]\nloop flag {let p = &items[0]\nlet copy = @clone(p.*)\nlet moved = copy\n@println(copy, moved)}}", .use_after_move);
}

fn testIndexedCFGCloneAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const outer = try t.ir.internType(.{ .array = .{ .child = t.array, .mutable = false } });
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{t.boolean}, .result = t.unit } });
    for ([_]bool{ false, true }) |loop| {
        const code = [_]Ir.Instruction{
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = outer, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(0)} } },
            .{ .ty = outer, .span = span, .op = .{ .local_slot = @fromBackingInt(1) } },
            .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
            .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 0 } },
            .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(6), .index = @fromBackingInt(3), .array_snapshot = @fromBackingInt(5), .mutable = false } } },
            .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(7) } },
            .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(8) } },
            .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(9) } },
            .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(10) } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(11)}, .newline = true } } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = t.unit, .span = span, .op = if (loop)
                .{ .loop = .{ .condition_start = 4, .body_start = 5, .condition = @fromBackingInt(4), .body = @fromBackingInt(12), .else_start = 13, .else_value = @fromBackingInt(13) } }
            else
                .{ .branch = .{ .condition = @fromBackingInt(4), .then_start = 5, .else_start = 13, .then_value = @fromBackingInt(12), .else_value = @fromBackingInt(13) } } },
            .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(15)}, .newline = true } } },
        };
        const function = try t.ir.addFunction(if (loop) "indexed_loop_clone" else "indexed_branch_clone", signature, span);
        try t.ir.publishFunctionBody(function, &code, @fromBackingInt(16));
        var ownership = try Ownership.init(allocator, &t.ir);
        defer ownership.deinit();
        var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
        defer produced.deinit();
        try std.testing.expectEqual(produced.values[2], produced.values[10]);
        try std.testing.expect(produced.values[10] != produced.values[11]);
        const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
        try t.ir.setMoveAssertions(function, assertions);
        try t.ir.verify();
        const retained = t.ir.getFunction(function).?.move_assertions.?;
        for (produced.accesses.items) |*access| {
            if (@backingInt(access.at) != 10) continue;
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
            try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
        }
        for (@constCast(retained.accesses)) |*access| {
            if (@backingInt(access.at) != 10) continue;
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
        }
        try t.ir.verify();
    }
}

test "borrow clone indexed CFG publication reverification and OOM" {
    try testIndexedCFGCloneAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIndexedCFGCloneAllocation, .{});
}

test "borrow clone CFG preserves indexed capture boundaries and block local moves" {
    for ([_][]const u8{
        "let main: (flag: bool) = {let items = [[1]]\nlet p = &items[0]\nif flag {let copy = @clone(p.*)\n}}",
        "let main: (flag: bool) = {let items = [[1]]\nlet p = &items[0]\nloop flag {let copy = @clone(p.*)\n}}",
        "let main: (flag: bool) = {let items = [[1]]\nlet p = &items[0]\nif flag {}\nlet copy = @clone(p.*)\n}",
        "let main: (flag: bool) = {let items = [[1]]\nloop flag {let p = &items[0]\nif flag {}\nlet copy = @clone(p.*)\n}}",
    }) |source| try testProducerError(std.testing.allocator, source, error.UnsupportedOwnershipOperation);
    for ([_][]const u8{
        "let main: (flag: bool) = {let mut items: []int = [1]\nlet p: &mut []int = &items\nif flag {}\nlet extracted = p.*\np.* = extracted\n}",
        "let main: (flag: bool, p: &mut []int) = {loop flag {let extracted = p.*\np.* = extracted\n}}",
        "let main: (flag: bool, p: &mut []int) = {let extracted = p.*\np.* = extracted\nif flag {}\n}",
        "let main: (flag: bool, p: &mut []int) = {if flag {let copy = @clone(p.*)\n}\nlet extracted = p.*\np.* = extracted\n}",
    }) |source| try testOwnerBorrowSource(source, null);
}

test "borrow clone indexed source preserves parent and independent clones" {
    for ([_][]const u8{
        "let main: () = {let items = [[1], [2]]\nlet p = &items[0]\nlet copy = @clone(p.*)\nlet again = @clone(p.*)\nlet moved = items\n@println(copy, again, moved)}",
        "let main: () = {let mut items: []mut []int = [[1]]\nlet p: &mut []int = &items[0]\nlet copy = @clone(p.*)\nitems[0] = [2]\n@println(copy, items)}",
        "let main: () = {let items = [[[1]]]\nlet p = &items[0]\nlet copy = @clone(p.*)\n@println(copy, items)}",
        "let main: () = {let n = 1\nlet f = () -> int {n}\nlet items = [[f]]\nlet p = &items[0]\nlet copy = @clone(p.*)\n@println(@len(copy), @len(items))}",
        "let Box = struct {values: []int,}\nlet main: () = {let items = [Box.[values = [1]]]\nlet p = &items[0]\nlet copy = @clone(p.*)\n@println(copy.values, @len(items))}",
    }) |source| try testOwnerBorrowSource(source, null);
    try testOwnerBorrowSource("let main: () = {let items = [[1]]\nlet p = &items[0]\nlet copy = @clone(p.*)\nlet moved = copy\n@println(copy, items, moved)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let items = [[1]]\nlet p = &items[0]\nlet moved = items\nlet copy = @clone(p.*)\n@println(copy, moved)}", .use_after_move);
}

test "borrow clone iteration source keeps traversed elements borrowed" {
    for ([_][]const u8{
        "let main: () = {let rows = [[1], [2]]\nloop &row in rows {let copy = @clone(row.*)\n@println(copy)}\nlet moved = rows\n@println(moved)}",
        "let main: () = {let mut rows: []mut []int = [[1], [2]]\nloop &row in rows {let copy = @clone(row.*)\n@println(copy)}\nlet moved = rows\n@println(moved)}",
        "let main: () = {let rows: [][]int = []\nloop &row in rows {let copy = @clone(row.*)\n@println(copy)}\nlet moved = rows\n@println(moved)}",
        "let main: () = {let left = [[1]]\nlet right = [[2]]\nloop &a, &b in left, right {let ca = @clone(a.*)\nlet cb = @clone(b.*)\n@println(ca, cb)}\n@println(left, right)}",
        "let Box = struct {values: []int,}\nlet main: () = {let rows = [Box.[values = [1]]]\nloop &row in rows {let copy = @clone(row.*)\n@println(copy)}\n@println(rows)}",
        "let main: () = {let n = 1\nlet f = () -> int {n}\nlet rows = [[f]]\nloop &row in rows {let copy = @clone(row.*)\n@println(@len(copy))}\n@println(@len(rows))}",
    }) |source| try testOwnerBorrowSource(source, null);
    try testOwnerBorrowSource("let main: () = {let rows = [[1]]\nloop &row in rows {let copy = @clone(row.*)\nlet moved = copy\n@println(copy, moved)}}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: () = {let rows = [[1]]\nloop &row in rows {let moved = row.*\n@println(moved)}}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: () = {let owned = [1]\nlet f = () -> []int {owned}\nlet rows = [[f]]\nloop &row in rows {let copy = @clone(row.*)\n}}", error.UnclonableClosure);
}

fn testIterationBorrowCloneAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{t.boolean}, .result = t.unit } });
    for ([_]bool{ false, true }) |mutable| {
        const outer = try t.ir.internType(.{ .array = .{ .child = t.array, .mutable = mutable } });
        const code = [_]Ir.Instruction{
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = outer, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(0)} } },
            .{ .ty = outer, .span = span, .op = .{ .local_slot = @fromBackingInt(1) } },
            .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .array_loan = .{ .array = @fromBackingInt(3), .mutable = mutable } } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(2) } },
            .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
            .{ .ty = t.unit, .span = span, .op = .{ .loan_use = @fromBackingInt(4) } },
            .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 0 } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(5), .index = @fromBackingInt(6), .iteration = @fromBackingInt(4), .mutable = mutable } } },
            .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(9) } },
            .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(10) } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(11)}, .newline = true } } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = t.unit, .span = span, .op = .{ .loop = .{ .condition_start = 7, .body_start = 9, .condition = @fromBackingInt(8), .body = @fromBackingInt(12), .else_start = 13, .else_value = @fromBackingInt(13) } } },
            .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(15)}, .newline = true } } },
        };
        const function = try t.ir.addFunction(if (mutable) "mutable_iteration_clone" else "readonly_iteration_clone", signature, span);
        try t.ir.publishFunctionBody(function, &code, @fromBackingInt(16));
        var ownership = try Ownership.init(allocator, &t.ir);
        defer ownership.deinit();
        var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
        defer produced.deinit();
        try std.testing.expectEqual(produced.values[2], produced.values[10]);
        try std.testing.expect(produced.values[10] != produced.values[11]);
        const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
        try t.ir.setMoveAssertions(function, assertions);
        try t.ir.verify();
        const retained = t.ir.getFunction(function).?.move_assertions.?;
        for (produced.accesses.items) |*access| {
            if (@backingInt(access.at) != 10) continue;
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
            try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
        }
        for (@constCast(retained.accesses)) |*access| {
            if (@backingInt(access.at) != 10) continue;
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
        }
        try t.ir.verify();
    }
}

test "borrow clone iteration publication reverification and OOM" {
    try testIterationBorrowCloneAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIterationBorrowCloneAllocation, .{});
}

test "traversal ownership producer protects owners until traversal ends" {
    try testOwnerBorrowSource("let main: () = {let items = [1, 2]\nloop x in items {@println(x)}\nlet moved = items\n@println(moved)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let items = [1, 2]\nloop x in items {let moved = items\n@println(x, moved)}}", .use_after_move);

    try testOwnerBorrowSource("let main: () = {let items = [1, 2]\nloop &x in items {@println(x.*)}\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource("let main: () = {let mut items: []mut int = [1, 2]\nloop &x in items {x.* += 1}\nlet moved = items\n@println(moved)}", null);
    try testOwnerBorrowSource("let main: () = {let left = [1]\nlet right = [2]\nloop &a, &b in left, right {@println(a.*, b.*)}\nlet a = left\nlet b = right\n@println(a, b)}", null);
}

fn testTraversalOwnerAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .array_loan = .{ .array = @fromBackingInt(2), .mutable = false } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(2) }, .traversal_snapshot = true },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .loan_use = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    };
    const function = try t.ir.addFunction("traversal_owner", signature, span);
    try t.ir.publishFunctionBody(function, &code, @fromBackingInt(9));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    try std.testing.expectEqual(produced.values[1], produced.values[4]);
    try std.testing.expectEqual(AccessProducer.ValueProjection.other, produced.projected.items[4]);
    try std.testing.expectEqual(AccessProducer.ValueProjection.other, produced.projected.items[5]);
    {
        var escaping = code;
        escaping[6].op = .{ .local_slot = @fromBackingInt(5) };
        const body: Ir.Body = .{ .instructions = &escaping, .result = @fromBackingInt(9) };
        try t.ir.verifyBodyStructure(function, body);
        try expectTemporaryMoveRejection(AccessProducer.init(allocator, &t.ir, &ownership, body));
    }
    try std.testing.expectEqual(@as(usize, 1), assertions.reference_loans.?.len);
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(function, .{ .places = assertions.places, .accesses = assertions.accesses, .reference_loans = &.{} }));
    try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
    for ([_]bool{ false, true }) |move| {
        var invalid = code;
        if (move) {
            invalid[4] = .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } };
            invalid[5] = .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(4) } };
        }
        invalid[7].op = .{ .local_store = .{ .slot = @fromBackingInt(1), .value = @fromBackingInt(6) } };
        const body: Ir.Body = .{ .instructions = &invalid, .result = @fromBackingInt(9) };
        try t.ir.verifyBodyStructure(function, body);
        var rejected = try AccessProducer.init(allocator, &t.ir, &ownership, body);
        defer rejected.deinit();
        const conflict = (try checkWithLoans(allocator, &t.ir, &ownership, body, rejected.places.items, rejected.accesses.items, &.{}, rejected.reference_loans.items)).?;
        try std.testing.expectEqual(ConflictKind.borrowed, conflict.kind);
        try std.testing.expectEqual(rejected.values[1].?, conflict.place);
    }
}

test "traversal ownership producer protects replacement restored moves and metadata under OOM" {
    try testTraversalOwnerAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTraversalOwnerAllocation, .{});
}

test "borrow clone indexed field source preserves parent and independent clones" {
    const prefix = "let Inner = struct {values: []int, other: []int,}\nlet Outer = struct {inner: Inner,}\n";
    for ([_][]const u8{
        "let main: () = {let items = [Outer.[inner = Inner.[values = [1], other = [2]]]]\nlet p = &items[0].inner.values\nlet copy = @clone(p.*)\n@println(items, copy)}",
        "let main: (flag: bool) = {let items = [Outer.[inner = Inner.[values = [1], other = [2]]]]\nloop flag {let p = &items[0].inner.values\nlet copy = @clone(p.*)\n@println(copy)}\nlet moved = items\n@println(moved)}",
        "let main: () = {let mut items: []mut Outer = [Outer.[inner = Inner.[values = [1], other = [2]]]]\nlet p: &mut []int = &items[0].inner.values\nlet copy = @clone(p.*)\n@println(items, copy)}",
    }) |body| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, body });
        defer std.testing.allocator.free(source);
        try testOwnerBorrowSource(source, null);
    }
    try testOwnerBorrowSource(prefix ++ "let main: () = {let items = [Outer.[inner = Inner.[values = [1], other = [2]]]]\nlet p = &items[0].inner.values\nlet moved = items\nlet copy = @clone(p.*)\n@println(copy, moved)}", .use_after_move);
    try testOwnerBorrowSource(prefix ++ "let main: () = {let items = [Outer.[inner = Inner.[values = [1], other = [2]]]]\nlet p = &items[0].inner.values\nlet copy = @clone(p.*)\nlet moved = copy\n@println(copy, items, moved)}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "let main: () = {let items = [Outer.[inner = Inner.[values = [1], other = [2]]]]\nlet p = &items[0].inner.values\nlet extracted = p.*\n}", error.UnsupportedOwnershipOperation);
    const callbacks = "let Box = struct {values: []int, callbacks: []() -> []int,}\n";
    try testOwnerBorrowSource(callbacks ++ "let main: () = {let owned = [1]\nlet f = () -> []int {owned}\nlet items = [Box.[values = [2], callbacks = [f]]]\nlet p = &items[0].values\nlet copy = @clone(p.*)\n@println(copy)}", null);
    try testProducerError(std.testing.allocator, callbacks ++ "let main: () = {let owned = [1]\nlet f = () -> []int {owned}\nlet items = [Box.[values = [2], callbacks = [f]]]\nlet p = &items[0].callbacks\nlet copy = @clone(p.*)\n}", error.UnclonableClosure);
}

fn testIndexedFieldCloneAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 74, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{ .{ .name = "values", .ty = t.array, .span = span }, .{ .name = "other", .ty = t.array, .span = span } });
    const outer = try t.ir.internType(.{ .array = .{ .child = record, .mutable = false } });
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(0), @fromBackingInt(1) } } },
        .{ .ty = outer, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(2)} } },
        .{ .ty = outer, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } },
        .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
        .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(4) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(7), .index = @fromBackingInt(5), .array_snapshot = @fromBackingInt(6), .mutable = false, .path = &.{0} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(8) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(9) } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(10) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(11) } },
        .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(13)}, .newline = true } } },
    };
    const function = try t.ir.addFunction("indexed_field_clone", signature, span);
    try t.ir.publishFunctionBody(function, &code, @fromBackingInt(12));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    try std.testing.expectEqual(produced.values[4], produced.values[11]);
    try std.testing.expect(produced.values[11] != produced.values[12]);
    try std.testing.expectEqual(AccessProducer.ValueProjection.indexed, produced.projected.items[11]);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    for (produced.accesses.items) |*access| {
        if (@backingInt(access.at) != 11) continue;
        access.kind = .consume;
        defer access.kind = .read;
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
        try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
    }
    for (@constCast(retained.accesses)) |*access| {
        if (@backingInt(access.at) != 11) continue;
        access.kind = .consume;
        defer access.kind = .read;
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    }
    try t.ir.verify();
}

test "borrow clone indexed field publication reverification and OOM" {
    try testIndexedFieldCloneAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIndexedFieldCloneAllocation, .{});
}

test "borrow clone indexed source rejects extraction calls and callable uncertainty" {
    for ([_][]const u8{
        "let main: () = {let items = [[1]]\nlet p = &items[0]\nlet extracted = p.*\n}",
        "let noop: () = {}\nlet main: () = {let items = [[1]]\nlet p = &items[0]\nnoop()\nlet copy = @clone(p.*)\n}",
        "let main: () = {let items = [[1]]\nlet p = &items[0]\n@println(items)\nlet copy = @clone(p.*)\n}",
        "let main: () = {let items = [[1]]\nlet other = [[2]]\nlet mut p = &items[0]\np = &other[0]\nlet copy = @clone(p.*)\n}",
    }) |source| testProducerError(std.testing.allocator, source, error.UnsupportedOwnershipOperation) catch |err| {
        std.debug.print("indexed rejection source: {s}\n", .{source});
        return err;
    };
    try testProducerError(std.testing.allocator, "let main: () = {let a = [1]\nlet items = [[() -> []int {a}]]\nlet p = &items[0]\nlet copy = @clone(p.*)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, "let main: (items: [][]() -> int) = {let p = &items[0]\nlet copy = @clone(p.*)\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let Box = struct {callback: () -> []int, values: []int,}\nlet main: () = {let a = [1]\nlet items = [Box.[callback = () -> []int {a}, values = [2]]]\nlet p = &items[0]\nlet copy = @clone(p.*)\n}", error.UnclonableClosure);
}

test "borrow clone indexed source retains array-wide mutation conflicts" {
    for ([_][]const u8{
        "let main: () = {let mut items: []mut []int = [[1], [2]]\nlet p = &items[0]\nitems = [[3]]\nlet copy = @clone(p.*)\n}",
        "let main: () = {let mut items: []mut []int = [[1], [2]]\nlet p = &items[0]\nitems[1] = [3]\nlet copy = @clone(p.*)\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "indexed-conflict.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!sema.lowering_complete);
        var conflict = false;
        for (module.diagnostics.items) |diagnostic| {
            if (diagnostic.tag == .borrow_conflict) conflict = true;
        }
        try std.testing.expect(conflict);
    }
}

fn testIndexedBorrowClone(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const one = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 1 } });
    const outer = try t.ir.internType(.{ .array = .{ .child = t.array, .mutable = true } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    for ([_]bool{ false, true }) |snapshot| {
        const code = [_]Ir.Instruction{
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = outer, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(0)} } },
            .{ .ty = outer, .span = span, .op = .{ .local_slot = @fromBackingInt(1) } },
            .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
            .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(5), .index = @fromBackingInt(3), .array_snapshot = if (snapshot) @fromBackingInt(4) else null, .mutable = false } } },
            .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(7) } },
            .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(8) } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(9) } },
            .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(11) } },
            .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(13)}, .newline = true } } },
        };
        const function = try t.ir.addFunction(if (snapshot) "indexed_snapshot_clone" else "indexed_clone", signature, span);
        try t.ir.publishFunctionBody(function, &code, @fromBackingInt(12));
        var ownership = try Ownership.init(allocator, &t.ir);
        defer ownership.deinit();
        var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
        defer produced.deinit();
        const root = produced.values[2].?;
        try std.testing.expectEqual(root, produced.values[11].?);
        try std.testing.expectEqual(root, produced.reference_loans.items[0].owner);
        try std.testing.expect(root != produced.values[12].?);
        try std.testing.expectEqual(AccessProducer.ValueProjection.indexed, produced.projected.items[11]);
        try std.testing.expectEqual(AccessProducer.ValueProjection.none, produced.projected.items[12]);
        try std.testing.expect(localMoveTarget(.{ .instructions = &code, .result = @fromBackingInt(12) }, @fromBackingInt(9)) == null);
        const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
        try t.ir.setMoveAssertions(function, assertions);
        try t.ir.verify();
        const retained = t.ir.getFunction(function).?.move_assertions.?;
        for (produced.accesses.items) |*access| {
            if (@backingInt(access.at) != 11) continue;
            try std.testing.expectEqual(AccessKind.read, access.kind);
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
            try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
        }
        for (@constCast(retained.accesses)) |*access| {
            if (@backingInt(access.at) != 11) continue;
            access.kind = .consume;
            defer access.kind = .read;
            try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
        }
        try t.ir.verify();
        {
            errdefer std.debug.assert(retained.accesses.ptr == t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
            try t.ir.setMoveAssertions(function, assertions);
        }
        try t.ir.verify();
        for (0..6) |variant| {
            var invalid = code;
            switch (variant) {
                // Replacement both before activation and after descriptor storage.
                0, 1 => invalid[if (variant == 0) 6 else 10].op = .{ .local_store = .{ .slot = @fromBackingInt(2), .value = @fromBackingInt(1) } },
                2 => invalid[10] = .{ .ty = outer, .span = span, .op = .{ .array_set = .{ .array = @fromBackingInt(4), .index = @fromBackingInt(3), .value = @fromBackingInt(0) } } },
                3 => invalid[14].op.print.args = &.{ @fromBackingInt(11), @fromBackingInt(13) },
                4 => {
                    invalid[12] = .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } };
                    invalid[14] = .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(11) } };
                },
                5 => invalid[10].op = .{ .print = .{ .args = &.{@fromBackingInt(4)}, .newline = true } },
                else => unreachable,
            }
            const body: Ir.Body = .{ .instructions = &invalid, .result = @fromBackingInt(if (variant == 4) 14 else 12) };
            try t.ir.verifyBodyStructure(function, body);
            try expectTemporaryMoveRejection(AccessProducer.init(allocator, &t.ir, &ownership, body));
        }
        // A later reference load retains the loan across mutation of a different
        // element, even though the adjacent clone itself is already complete.
        var conflicting = code ++ [_]Ir.Instruction{.{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(8) } }};
        conflicting[6] = .{ .ty = integer, .span = span, .op = .{ .constant = one } };
        conflicting[10] = .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } };
        conflicting[14] = .{ .ty = outer, .span = span, .op = .{ .array_set = .{ .array = @fromBackingInt(13), .index = @fromBackingInt(6), .value = @fromBackingInt(10) } } };
        const body: Ir.Body = .{ .instructions = &conflicting, .result = @fromBackingInt(12) };
        try t.ir.verifyBodyStructure(function, body);
        var mutation = try AccessProducer.init(allocator, &t.ir, &ownership, body);
        defer mutation.deinit();
        const conflict = (try checkWithLoans(allocator, &t.ir, &ownership, body, mutation.places.items, mutation.accesses.items, mutation.view_loans.items, mutation.reference_loans.items)).?;
        try std.testing.expectEqual(ConflictKind.borrowed, conflict.kind);
        try std.testing.expectEqual(mutation.values[2].?, conflict.place);
    }
}

test "borrow clone indexed IR publication reverification and OOM" {
    try testIndexedBorrowClone(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIndexedBorrowClone, .{});
}

fn testIndexedCloneProvenance(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const outer = try t.ir.internType(.{ .array = .{ .child = t.array } });
    const holder = try t.ir.internType(.{ .record = .{ .identity = 72, .fields = &.{} } });
    try t.ir.setRecordFields(holder, &.{.{ .name = "values", .ty = outer, .span = span }});
    const string = try t.ir.internType(.string);
    const text = try t.ir.internConstant(.{ .ty = string, .value = .{ .string = "holder" } });
    const formatter_signature = try t.ir.internType(.{ .function = .{ .params = &.{holder}, .result = string } });
    const formatter = try t.ir.addFunction("indexed_print_hook", formatter_signature, span);
    try t.ir.publishFunctionBody(formatter, &.{.{ .ty = string, .span = span, .op = .{ .constant = text } }}, @fromBackingInt(0));
    try t.ir.setTypeFormatting(holder, "Holder", formatter);
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const code = [_]Ir.Instruction{
        .{ .ty = outer, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = outer, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = outer, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = outer, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
        .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(6), .index = @fromBackingInt(4), .array_snapshot = @fromBackingInt(5), .mutable = false } } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(7) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(8) } },
    };
    const function = try t.ir.addFunction("indexed_provenance", signature, span);
    try t.ir.publishFunctionBody(function, &code, @fromBackingInt(9));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items });
    try t.ir.verify();
    for (0..5) |variant| {
        var invalid = code;
        switch (variant) {
            0 => invalid[5].op.local_load = @fromBackingInt(3),
            1 => {
                // Even an alias of the right handle is not the reserved slot.
                invalid[2].op = .{ .local_load = @fromBackingInt(1) };
                invalid[5].op.local_load = @fromBackingInt(3);
            },
            2 => invalid[5].op = .{ .array_clone = @fromBackingInt(2) },
            3 => invalid[7].op.borrow_start.array_snapshot = @fromBackingInt(2),
            4 => {
                invalid[2] = .{ .ty = holder, .span = span, .op = .{ .record_init = &.{@fromBackingInt(0)} } };
                invalid[3].ty = holder;
                invalid[5].op = .{ .field_read = .{ .base = @fromBackingInt(2), .index = 0 } };
            },
            else => unreachable,
        }
        const body: Ir.Body = .{ .instructions = &invalid, .result = @fromBackingInt(9) };
        // These same-typed substitutions must fail before ownership production
        // can consult the reserved parent's availability or clone policy.
        try expectOwnerAssertionError(error.InvalidOperation, t.ir.verifyBodyStructure(function, body));
        const names = [_][]const u8{ "wrong_snapshot_owner", "aliased_snapshot_owner", "cloned_snapshot", "earlier_snapshot", "projected_snapshot" };
        const unpublished = try t.ir.addFunction(names[variant], signature, span);
        try expectOwnerAssertionError(error.InvalidOperation, t.ir.publishFunctionBody(unpublished, &invalid, body.result));
        try std.testing.expect(t.ir.getFunction(unpublished).?.body == null);
        try t.ir.publishFunctionBody(unpublished, &code, body.result);
        {
            const retained = t.ir.functions.items[@backingInt(function)].body.?;
            t.ir.functions.items[@backingInt(function)].body = body;
            defer t.ir.functions.items[@backingInt(function)].body = retained;
            try expectOwnerAssertionError(error.InvalidOperation, t.ir.verify());
        }
        try t.ir.verify();
    }
    // A verified print can dispatch to a formatter without an explicit .call.
    var printing = code ++ [_]Ir.Instruction{.{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(9) } }};
    printing[3] = .{ .ty = holder, .span = span, .op = .{ .record_init = &.{@fromBackingInt(2)} } };
    printing[8] = .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(3)}, .newline = true } } };
    printing[9] = .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(7) } };
    const print_body: Ir.Body = .{ .instructions = &printing, .result = @fromBackingInt(10) };
    try t.ir.verifyBodyStructure(function, print_body);
    try expectTemporaryMoveRejection(AccessProducer.init(allocator, &t.ir, &ownership, print_body));
}

test "borrow clone indexed exact snapshot provenance publication reverification and OOM" {
    try testIndexedCloneProvenance(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIndexedCloneProvenance, .{});
}

test "borrow clone struct field source preserves selected owners and sibling moves" {
    const prefix = "let Inner = struct {x: []int, y: []int,}\n" ++
        "let Outer = struct {inner: Inner, other: []int,}\n" ++
        "let main: () = {let r = Outer.[inner = Inner.[x = [1], y = [2]], other = [3]]\n";
    const cases = [_]struct { body: []const u8, conflict: ?ConflictKind }{
        .{ .body = "let p = &r.inner.x\nlet copy = @clone(p.*)\n@println(r.inner.x, copy)", .conflict = null },
        .{ .body = "let p = &r.inner.x\nlet sibling = r.inner.y\nlet copy = @clone(p.*)\n@println(sibling, copy)", .conflict = null },
        .{ .body = "let sibling = r.inner.y\nlet p = &r.inner.x\nlet copy = @clone(p.*)\n@println(sibling, copy)", .conflict = null },
        .{ .body = "let p = &r.inner.x\nlet copy = @clone(p.*)\nlet sibling = r.inner.y\nlet again = @clone(p.*)\n@println(sibling, copy, again)", .conflict = null },
        .{ .body = "let p = &r.inner\nlet sibling = r.other\nlet copy = @clone(p.*)\nlet moved = r.inner\n@println(sibling, copy, moved)", .conflict = null },
        .{ .body = "let p = &r.inner.x\nlet moved = r.inner.x\nlet copy = @clone(p.*)\n@println(copy, moved)", .conflict = .use_after_move },
        .{ .body = "let p = &r.inner.x\nlet moved = r.inner\nlet copy = @clone(p.*)\n@println(copy, moved)", .conflict = .use_after_move },
        .{ .body = "let p = &r.inner.x\nlet moved = r\nlet copy = @clone(p.*)\n@println(copy, moved)", .conflict = .use_after_move },
        .{ .body = "let moved = r.inner.x\nlet p = &r.inner.x\nlet copy = @clone(p.*)\n@println(copy, moved)", .conflict = .use_after_move },
        .{ .body = "let p = &r.inner\nlet moved = r.inner.x\nlet copy = @clone(p.*)\n@println(copy, moved)", .conflict = .use_after_move },
        .{ .body = "let p = &r.inner.x\nlet copy = @clone(p.*)\nlet moved = copy\n@println(copy)", .conflict = .use_after_move },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testOwnerBorrowSource(source, case.conflict);
    }
    try testOwnerBorrowSource("let Inner = struct {x: []int,}\nlet main: () = {let mut r = Inner.[x = [1]]\nlet p: &mut []int = &r.x\nlet copy = @clone(p.*)\nlet again = @clone(p.*)\n@println(copy, again, r.x)}", null);
    try testOwnerBorrowSource("let Inner = struct {callbacks: [][]() -> int,}\nlet Outer = struct {inner: Inner,}\nlet main: () = {let n = 1\nlet f = () -> int {n}\nlet r = Outer.[inner = Inner.[callbacks = [[f]]]]\nlet p = &r.inner\nlet copy = @clone(p.*)\n@println(@len(r.inner.callbacks), @len(copy.callbacks))}", null);
    const callbacks = "let Inner = struct {callbacks: [][]() -> []int,}\nlet Outer = struct {inner: Inner,}\n";
    try testProducerError(std.testing.allocator, callbacks ++ "let main: () = {let a = [1]\nlet f = () -> []int {a}\nlet r = Outer.[inner = Inner.[callbacks = [[f]]]]\nlet p = &r.inner\nlet copy = @clone(p.*)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, prefix ++ "let p = &r.inner.x\nlet extracted = p.*\n}", error.UnsupportedOwnershipOperation);
}

fn testFieldBorrowClone(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const inner = try t.ir.internType(.{ .record = .{ .identity = 70, .fields = &.{} } });
    try t.ir.setRecordFields(inner, &.{ .{ .name = "x", .ty = t.array, .span = span }, .{ .name = "y", .ty = t.array, .span = span } });
    const outer = try t.ir.internType(.{ .record = .{ .identity = 71, .fields = &.{} } });
    try t.ir.setRecordFields(outer, &.{.{ .name = "inner", .ty = inner, .span = span }});
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = inner, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(0), @fromBackingInt(1) } } },
        .{ .ty = outer, .span = span, .op = .{ .record_init = &.{@fromBackingInt(2)} } },
        .{ .ty = outer, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(4) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(5), .index = null, .mutable = false, .path = &.{ 0, 0 } } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(6) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(7) } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(8) } },
        .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(9) } },
        .{ .ty = outer, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
        .{ .ty = inner, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(11), .index = 0 } } },
        .{ .ty = t.array, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(12), .index = 1 } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(13) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(7) } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(15) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_clone = @fromBackingInt(16) } },
    };
    const function = try t.ir.addFunction("field_clone", signature, span);
    try t.ir.publishFunctionBody(function, &code, @fromBackingInt(10));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const root = produced.values[4].?;
    const field = produced.values[9].?;
    try std.testing.expectEqual(root, produced.reference_loans.items[0].owner);
    try std.testing.expect(root != field);
    try std.testing.expectEqual(field, produced.values[16].?);
    try std.testing.expect(field != produced.values[10].?);
    try std.testing.expect(produced.values[10] != produced.values[17]);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    for (produced.accesses.items) |*access| {
        if (@backingInt(access.at) != 9) continue;
        try std.testing.expectEqual(field, access.place);
        try std.testing.expectEqual(AccessKind.read, access.kind);
        access.kind = .consume;
        defer access.kind = .read;
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
        try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
    }
    for (@constCast(retained.accesses)) |*access| {
        if (@backingInt(access.at) != 9) continue;
        access.kind = .consume;
        defer access.kind = .read;
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    }
    try t.ir.verify();
    {
        errdefer std.debug.assert(retained.accesses.ptr == t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
        try t.ir.setMoveAssertions(function, assertions);
    }
    try t.ir.verify();
}

test "borrow clone struct field IR publication reverification and OOM" {
    try testFieldBorrowClone(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testFieldBorrowClone, .{});
}

fn testBorrowClone(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const callee = try t.ir.addFunction("clone_callback", callback, span);
    try t.ir.publishFunctionBody(callee, &.{.{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } }}, @fromBackingInt(0));
    for ([_]bool{ false, true }) |incoming| {
        for ([_]bool{ false, true }) |mutable| {
            const reference = try t.ir.internType(.{ .reference = .{ .child = t.array, .mutable = mutable } });
            const signature = try t.ir.internType(.{ .function = .{ .params = if (incoming) &.{reference} else &.{}, .result = t.array } });
            const code = [_]Ir.Instruction{
                .{ .ty = if (incoming) t.unit else t.array, .span = span, .op = if (incoming) .{ .reference_parameter = .{ .index = 0, .ty = reference } } else .{ .array_literal = &.{} } },
                .{ .ty = if (incoming) t.unit else t.array, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .local_slot = @fromBackingInt(0) } },
                .{ .ty = t.unit, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .borrow_reserve = @fromBackingInt(1) } },
                .{ .ty = t.unit, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .borrow_start = .{ .reservation = @fromBackingInt(2), .index = null, .mutable = mutable } } },
                .{ .ty = t.unit, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .reference_slot = @fromBackingInt(3) } },
                .{ .ty = t.unit, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .reference_load = @fromBackingInt(4) } },
                .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(if (incoming) 0 else 5) } },
                .{ .ty = t.array, .span = span, .op = if (mutable) .{ .array_clone = @fromBackingInt(6) } else .{ .value_clone = @fromBackingInt(6) } },
                .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(7) } },
                .{ .ty = t.unit, .span = span, .op = if (incoming) .{ .constant = t.unit_value } else .{ .reference_load = @fromBackingInt(4) } },
                .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(if (incoming) 0 else 9) } },
                .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(10) } },
                .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(11)}, .newline = false } } },
                .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(8) } },
            };
            const name = if (incoming) (if (mutable) "clone_in_mut" else "clone_in_shared") else (if (mutable) "clone_local_mut" else "clone_local_shared");
            const function = try t.ir.addFunction(name, signature, span);
            try t.ir.publishFunctionBody(function, &code, @fromBackingInt(13));
            var ownership = try Ownership.init(allocator, &t.ir);
            defer ownership.deinit();
            var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
            defer produced.deinit();
            const owner = produced.values[if (incoming) 0 else 1].?;
            try std.testing.expectEqual(owner, produced.values[6].?);
            try std.testing.expectEqual(owner, produced.values[10].?);
            try std.testing.expect(owner != produced.values[7].?);
            try std.testing.expect(produced.values[7] != produced.values[11]);
            for (produced.accesses.items) |access| {
                if (access.place == owner) try std.testing.expect(access.kind != .consume);
            }
            const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items };
            try t.ir.setMoveAssertions(function, assertions);
            try t.ir.verify();
            const retained = t.ir.getFunction(function).?.move_assertions.?;
            try std.testing.expect(retained.accesses.ptr != produced.accesses.items.ptr);
            for (produced.accesses.items) |*access| {
                if (@backingInt(access.at) != 6 or access.place != owner) continue;
                access.kind = .consume;
                defer access.kind = .read;
                try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
                try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
            }
            // Reverification must detect a moved original, not just validate the
            // producer's successful publication once.
            for (@constCast(retained.accesses)) |*access| {
                if (@backingInt(access.at) != 6 or access.place != owner) continue;
                access.kind = .consume;
                defer access.kind = .read;
                try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
            }
            try t.ir.verify();
            for (0..7) |variant| {
                var invalid = code;
                var result: Ir.ValueId = @fromBackingInt(13);
                switch (variant) {
                    0 => invalid[7].op = .{ .array_literal = &.{} }, // missing clone
                    1 => invalid[12].op = .{ .print = .{ .args = &.{@fromBackingInt(6)}, .newline = false } }, // mixed read
                    2 => invalid[8].op = .{ .local_slot = @fromBackingInt(6) }, // escaping owner
                    3 => result = @fromBackingInt(6), // implicit escape
                    4 => invalid[11].op = .{ .value_clone = @fromBackingInt(6) }, // duplicate clone
                    5 => invalid[7].op = .{ .value_clone = @fromBackingInt(0) },
                    6 => invalid[13] = .{ .ty = t.unit, .span = span, .op = .{ .return_value = @fromBackingInt(6) } },
                    else => unreachable,
                }
                // Variant 5 is only well typed for local arrays. It removes the
                // immediate use but leaves a later clone of the descriptor.
                if (variant == 5) {
                    if (incoming) continue;
                    invalid[11].op = .{ .value_clone = @fromBackingInt(6) };
                }
                const body: Ir.Body = .{ .instructions = &invalid, .result = result };
                try t.ir.verifyBodyStructure(function, body);
                try expectTemporaryMoveRejection(AccessProducer.init(allocator, &t.ir, &ownership, body));
                try std.testing.expectEqual(retained.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
            }
            // Even an inert gap rejects; move/write/call gaps must not allow the
            // evaluated descriptor to observe a different owner or an expired loan.
            for (0..4) |variant| {
                if (incoming and (variant == 1 or variant == 2)) continue;
                var delayed = code[0..7].* ++ [_]Ir.Instruction{
                    .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
                    .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(6) } },
                };
                switch (variant) {
                    0 => {},
                    1 => {
                        delayed[5] = .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } };
                        delayed[6].op.borrow_read = @fromBackingInt(3);
                        delayed[7] = .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(5) } };
                    },
                    2 => delayed[7].op = .{ .local_store = .{ .slot = @fromBackingInt(1), .value = @fromBackingInt(0) } },
                    3 => {
                        delayed[5] = .{ .ty = callback, .span = span, .op = .{ .function_ref = callee } };
                        delayed[6].op.borrow_read = @fromBackingInt(if (incoming) 0 else 3);
                        delayed[7].op = .{ .call = .{ .callee = @fromBackingInt(5), .args = &.{} } };
                    },
                    else => unreachable,
                }
                const body: Ir.Body = .{ .instructions = &delayed, .result = @fromBackingInt(8) };
                try t.ir.verifyBodyStructure(function, body);
                try expectTemporaryMoveRejection(AccessProducer.init(allocator, &t.ir, &ownership, body));
            }
            try t.ir.verify();
            {
                errdefer {
                    const previous = t.ir.getFunction(function).?.move_assertions.?;
                    std.debug.assert(previous.places.ptr == retained.places.ptr and previous.accesses.ptr == retained.accesses.ptr and previous.reference_loans.?.ptr == retained.reference_loans.?.ptr);
                }
                try t.ir.setMoveAssertions(function, assertions);
            }
            try t.ir.verify();
        }
    }
}

test "borrow clone direct descriptor publication reverification and OOM" {
    try testBorrowClone(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testBorrowClone, .{});
}

fn testTemporaryLocalMove(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{ t.array, t.array }, .result = t.array } });
    const view = try t.ir.internType(.{ .array_view = t.ir.getType(t.array).?.array.child });
    const code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .parameter = 1 } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(5), .index = null, .mutable = true } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(6) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(7) } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(8) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(9) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(7) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(12), .value = @fromBackingInt(2), .path = &.{} } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(14)}, .newline = false } } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(10) } },
    };
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const callee = try t.ir.addFunction("local_callback", callback, span);
    try t.ir.publishFunctionBody(callee, &.{.{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } }}, @fromBackingInt(0));
    const function = try t.ir.addFunction("local_replace", signature, span);
    try t.ir.publishFunctionBody(function, &code, @fromBackingInt(17));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    try std.testing.expect(produced.values[1] != produced.values[9]);
    try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items });
    try t.ir.verify();
    const published = t.ir.getFunction(function).?.move_assertions.?;
    for (@constCast(published.accesses)) |*access| {
        if (@backingInt(access.at) != 13 or access.kind != .initialize or access.place != produced.values[1].?) continue;
        access.kind = .address;
        defer access.kind = .initialize;
        try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    }
    try t.ir.verify();

    for (0..16) |variant| {
        var invalid = code;
        switch (variant) {
            0 => invalid[13].op = .{ .constant = t.unit_value },
            1 => invalid[11] = .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(8) } },
            2 => invalid[11] = .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
            3 => invalid[11].op = .{ .local_store = .{ .slot = @fromBackingInt(1), .value = @fromBackingInt(2) } },
            4 => invalid[11].op = .{ .print = .{ .args = &.{@fromBackingInt(9)}, .newline = false } },
            5 => {
                invalid[6].op.borrow_start.mutable = false;
                invalid[13].op = .{ .constant = t.unit_value };
            },
            6 => invalid[11].op = .{ .return_value = @fromBackingInt(9) },
            7 => invalid[11].op = .{ .reference_rebind = .{ .slot = @fromBackingInt(7), .borrow = @fromBackingInt(6) } },
            8 => invalid[13].op.borrow_store.path = &.{0},
            9 => invalid[13].op.borrow_store.value = @fromBackingInt(9),
            10 => {
                invalid[3].op = .{ .borrow_reserve = @fromBackingInt(1) };
                invalid[4].op = .{ .borrow_start = .{ .reservation = @fromBackingInt(3), .index = null, .mutable = false } };
                invalid[16].op = .{ .reference_slot = @fromBackingInt(4) };
            },
            11 => {
                invalid[3] = .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } };
                invalid[4] = .{ .ty = view, .span = span, .op = .{ .array_view_slice = .{ .base = @fromBackingInt(3), .start = null, .end = null } } };
                invalid[16].op = .{ .print = .{ .args = &.{@fromBackingInt(4)}, .newline = false } };
            },

            12 => {
                invalid[3] = .{ .ty = callback, .span = span, .op = .{ .function_ref = callee } };
                invalid[11].op = .{ .call = .{ .callee = @fromBackingInt(3), .args = &.{} } };
            },
            13 => {
                invalid[3].op = .{ .borrow_reserve = @fromBackingInt(1) };
                invalid[4].op = .{ .borrow_start = .{ .reservation = @fromBackingInt(3), .index = null, .mutable = true } };
                invalid[13].op.borrow_store.borrow = @fromBackingInt(4);
            },
            14, 15 => {
                // Introduce the competing loan after our activation so the
                // transfer itself, not just activation, must detect it.
                if (variant == 14) {
                    invalid[7].op = .{ .borrow_reserve = @fromBackingInt(1) };
                    invalid[8].op = .{ .borrow_start = .{ .reservation = @fromBackingInt(7), .index = null, .mutable = false } };
                    invalid[16].op = .{ .reference_slot = @fromBackingInt(8) };
                } else {
                    invalid[7] = .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } };
                    invalid[8] = .{ .ty = view, .span = span, .op = .{ .array_view_slice = .{ .base = @fromBackingInt(7), .start = null, .end = null } } };
                    invalid[16].op = .{ .print = .{ .args = &.{@fromBackingInt(8)}, .newline = false } };
                }
                invalid[9].op.borrow_read = @fromBackingInt(6);
                invalid[12].op = .{ .constant = t.unit_value };
                invalid[13].op.borrow_store.borrow = @fromBackingInt(6);
            },
            else => unreachable,
        }
        const body: Ir.Body = .{ .instructions = if (variant == 6) invalid[0..12] else &invalid, .result = @fromBackingInt(if (variant == 6) 11 else 17) };
        if (variant == 8) {
            // A projected restore is rejected even before structural field checks.
            try expectTemporaryMoveRejection(AccessProducer.init(allocator, &t.ir, &ownership, body));
            continue;
        }
        try t.ir.verifyBodyStructure(function, body);
        if (variant < 9 or variant == 12 or variant == 13) {
            try expectTemporaryMoveRejection(AccessProducer.init(allocator, &t.ir, &ownership, body));
        } else {
            var rejected = try AccessProducer.init(allocator, &t.ir, &ownership, body);
            defer rejected.deinit();
            const conflict = try checkWithLoans(allocator, &t.ir, &ownership, body, rejected.places.items, rejected.accesses.items, rejected.view_loans.items, rejected.reference_loans.items);
            try std.testing.expectEqual(if (variant == 9) ConflictKind.use_after_move else ConflictKind.borrowed, conflict.?.kind);
            if (variant == 9) {
                const bad = try t.ir.addFunction("local_reused", signature, span);
                try t.ir.publishFunctionBody(bad, body.instructions, body.result);
                try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(bad, .{ .places = rejected.places.items, .accesses = rejected.accesses.items, .reference_loans = rejected.reference_loans.items }));
                try std.testing.expect(t.ir.getFunction(bad).?.move_assertions == null);
                try std.testing.expectEqual(published.accesses.ptr, t.ir.getFunction(function).?.move_assertions.?.accesses.ptr);
                try t.ir.verify();
            }
        }
    }
}

test "temporary reference move local whole target restoration loans publication and OOM" {
    try testTemporaryLocalMove(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTemporaryLocalMove, .{});
}

fn testTemporaryReferenceMove(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const reference = try t.ir.internType(.{ .reference = .{ .child = t.array, .mutable = true } });
    const shared = try t.ir.internType(.{ .reference = .{ .child = t.array, .mutable = false } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{ reference, t.array }, .result = t.array } });
    const shared_signature = try t.ir.internType(.{ .function = .{ .params = &.{ shared, t.array }, .result = t.array } });
    const callback = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const callee = try t.ir.addFunction("callback", callback, span);
    try t.ir.publishFunctionBody(callee, &.{.{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } }}, @fromBackingInt(0));
    var code = [_]Ir.Instruction{
        .{ .ty = callback, .span = span, .op = .{ .function_ref = callee } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_parameter = .{ .index = 0, .ty = reference } } },
        .{ .ty = t.array, .span = span, .op = .{ .parameter = 1 } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(1), .value = @fromBackingInt(2), .path = &.{} } } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(1), .value = @fromBackingInt(8), .path = &.{} } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
    };
    // Two successive move/restore intervals; the second restores its own value.
    const function = try t.ir.addFunction("replace", signature, span);
    try t.ir.publishFunctionBody(function, &code, @fromBackingInt(10));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();

    try std.testing.expect(produced.values[1] != produced.values[3]);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .view_loans = produced.view_loans.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();

    for (0..8) |variant| {
        var invalid = code;
        var sig = signature;
        switch (variant) {
            0 => invalid[7].op = .{ .constant = t.unit_value }, // Missing restoration before the next read.
            1 => {
                sig = shared_signature;
                invalid[1].op.reference_parameter.ty = shared;

                invalid[7].op = .{ .constant = t.unit_value };
                invalid[9].op = .{ .constant = t.unit_value };
            },
            2 => invalid[5].op = .{ .print = .{ .args = &.{@fromBackingInt(3)}, .newline = false } },
            3 => invalid[5].op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{} } },
            4 => invalid[5].op = .{ .return_value = @fromBackingInt(3) },
            5 => invalid[5].op = .{ .reference_argument = .{ .borrow = @fromBackingInt(1), .ty = reference } },
            6 => {
                invalid[5].ty = t.array;
                invalid[5].op = .{ .borrow_read = @fromBackingInt(1) };
            },
            7 => invalid[9].op = .{ .constant = t.unit_value }, // Hole at implicit exit.
            else => unreachable,
        }
        const names = [_][]const u8{ "missing", "shared", "observation", "call", "return", "forward", "reread", "exit" };
        const rejected = try t.ir.addFunction(names[variant], sig, span);
        const body: Ir.Body = .{ .instructions = if (variant == 4) invalid[0..6] else &invalid, .result = @fromBackingInt(if (variant == 4) 5 else 10) };
        try t.ir.verifyBodyStructure(rejected, body);
        try expectTemporaryMoveRejection(AccessProducer.init(allocator, &t.ir, &ownership, body));
    }
    // Restoring the pointee must not resurrect the extracted value after it
    // was separately transferred back into that pointee.
    var reused = code;
    reused[8].op = .{ .local_load = @fromBackingInt(4) };
    const reused_body: Ir.Body = .{ .instructions = &reused, .result = @fromBackingInt(10) };
    try t.ir.verifyBodyStructure(function, reused_body);
    var reused_producer = try AccessProducer.init(allocator, &t.ir, &ownership, reused_body);
    defer reused_producer.deinit();
    const conflict = (try checkWithLoans(allocator, &t.ir, &ownership, reused_body, reused_producer.places.items, reused_producer.accesses.items, reused_producer.view_loans.items, reused_producer.reference_loans.items)).?;
    try std.testing.expectEqual(ConflictKind.use_after_move, conflict.kind);

    // Surrounding control flow is allowed after both holes have been restored.
    code[0] = .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } };
    code[10] = .{ .ty = t.unit, .span = span, .op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 10, .else_start = 10, .then_value = @fromBackingInt(7), .else_value = null } } };
    const branch_signature = try t.ir.internType(.{ .function = .{ .params = &.{ reference, t.array }, .result = t.unit } });
    const branch_function = try t.ir.addFunction("branch", branch_signature, span);
    try t.ir.verifyBodyStructure(branch_function, .{ .instructions = &code, .result = @fromBackingInt(10) });
    try t.ir.publishFunctionBody(branch_function, &code, @fromBackingInt(10));
    var branch_producer = try AccessProducer.initFunction(allocator, &t.ir, &ownership, branch_function);
    defer branch_producer.deinit();
    try t.ir.setMoveAssertions(branch_function, .{ .places = branch_producer.places.items, .accesses = branch_producer.accesses.items, .reference_loans = branch_producer.reference_loans.items });
    try std.testing.expect(try t.ir.checkMoveAssertions(branch_function, t.ir.getFunction(branch_function).?.move_assertions.?) == null);
}

test "temporary reference move straight line incoming replace restoration and OOM" {
    try testTemporaryReferenceMove(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTemporaryReferenceMove, .{});
}

test "temporary reference move source replace swap and conservative local rejection" {
    try testSource(std.testing.allocator, "let main: (dst: &mut []int, src: []int) -> []int = {let result = dst.*\ndst.* = src\nresult}", false);
    try testProducerError(std.testing.allocator, "let main: () = {let mut dst = [1]\nlet p = &dst\nlet result = p.*\np.* = [2]\n@println(result)}", error.UnsupportedOwnershipOperation);
    try testSource(std.testing.allocator, "let main: (a: &mut []int, b: &mut []int) = {let tmp = a.*\na.* = b.*\nb.* = tmp}", false);
}

fn testTemporaryReferenceSwap(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const reference = try t.ir.internType(.{ .reference = .{ .child = t.array, .mutable = true } });
    const shared = try t.ir.internType(.{ .reference = .{ .child = t.boolean, .mutable = false } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{ reference, reference, shared }, .result = t.unit } });
    const writable_scalar = try t.ir.internType(.{ .reference = .{ .child = t.boolean, .mutable = true } });
    const scalar_signature = try t.ir.internType(.{ .function = .{ .params = &.{ reference, reference, writable_scalar }, .result = t.unit } });
    const function = try t.ir.addFunction("swap", signature, span);
    const code = [_]Ir.Instruction{
        .{ .ty = t.unit, .span = span, .op = .{ .reference_parameter = .{ .index = 0, .ty = reference } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_parameter = .{ .index = 1, .ty = reference } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_parameter = .{ .index = 2, .ty = shared } } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = t.array, .span = span, .op = .{ .borrow_read = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(0), .value = @fromBackingInt(6), .path = &.{} } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_store = .{ .borrow = @fromBackingInt(1), .value = @fromBackingInt(8), .path = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    };
    try t.ir.publishFunctionBody(function, &code, @fromBackingInt(10));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    try std.testing.expect(produced.values[0] != produced.values[1]);
    try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items });
    try t.ir.verify();
    for (0..9) |variant| {
        var invalid = code;
        switch (variant) {
            0 => invalid[9].op = .{ .constant = t.unit_value },
            1 => invalid[9].op.borrow_store.borrow = @fromBackingInt(0),
            2 => invalid[6].op.borrow_read = @fromBackingInt(0),
            3 => invalid[9].op.borrow_store.value = @fromBackingInt(6),
            4 => invalid[10].op = .{ .print = .{ .args = &.{@fromBackingInt(8)}, .newline = false } },
            5 => invalid[5].op = .{ .print = .{ .args = &.{@fromBackingInt(3)}, .newline = false } },
            6 => invalid[5].op = .{ .reference_argument = .{ .borrow = @fromBackingInt(1), .ty = reference } },
            7 => invalid[5] = .{ .ty = t.boolean, .span = span, .op = .{ .borrow_read = @fromBackingInt(2) } },
            8 => invalid[7].op = .{ .constant = t.unit_value },
            else => unreachable,
        }
        const body: Ir.Body = .{ .instructions = &invalid, .result = @fromBackingInt(10) };
        try t.ir.verifyBodyStructure(function, body);
        if (variant == 3 or variant == 4) {
            var reused = try AccessProducer.init(allocator, &t.ir, &ownership, body);
            defer reused.deinit();
            const conflict = (try checkWithLoans(allocator, &t.ir, &ownership, body, reused.places.items, reused.accesses.items, reused.view_loans.items, reused.reference_loans.items)).?;
            try std.testing.expectEqual(ConflictKind.use_after_move, conflict.kind);
        } else try expectTemporaryMoveRejection(AccessProducer.init(allocator, &t.ir, &ownership, body));
    }

    var scalar_code = code;
    scalar_code[2].op.reference_parameter.ty = writable_scalar;
    scalar_code[5] = .{ .ty = t.boolean, .span = span, .op = .{ .borrow_read = @fromBackingInt(2) } };
    const scalar_function = try t.ir.addFunction("swap_with_distinct_scalar_read", scalar_signature, span);
    try t.ir.publishFunctionBody(scalar_function, &scalar_code, @fromBackingInt(10));
    var scalar_producer = try AccessProducer.initFunction(allocator, &t.ir, &ownership, scalar_function);
    defer scalar_producer.deinit();
    try t.ir.setMoveAssertions(scalar_function, .{ .places = scalar_producer.places.items, .accesses = scalar_producer.accesses.items, .reference_loans = scalar_producer.reference_loans.items });
    try t.ir.verify();

    // Exercise the caller guarantee rather than assuming different formals are
    // distinct: forwarding one mutable target twice must fail both borrow paths.
    const caller = try t.ir.addFunction("forward", signature, span);
    var forwarded = [_]Ir.Instruction{
        code[0],                                                                                                              code[1],                                                                                                                                                         code[2],
        .{ .ty = t.unit, .span = span, .op = .{ .reference_argument = .{ .borrow = @fromBackingInt(0), .ty = reference } } }, .{ .ty = t.unit, .span = span, .op = .{ .reference_argument = .{ .borrow = @fromBackingInt(1), .ty = reference } } },                                            .{ .ty = t.unit, .span = span, .op = .{ .reference_argument = .{ .borrow = @fromBackingInt(2), .ty = shared } } },
        .{ .ty = signature, .span = span, .op = .{ .function_ref = function } },                                              .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(6), .args = &.{ @fromBackingInt(3), @fromBackingInt(4), @fromBackingInt(5) } } } },
    };
    const caller_body: Ir.Body = .{ .instructions = &forwarded, .result = @fromBackingInt(7) };
    try t.ir.verifyBodyStructure(caller, caller_body);
    try std.testing.expect(try BorrowCheck.check(allocator, caller_body) == null);
    try std.testing.expect(try BorrowCheck.checkSharedArrays(allocator, caller_body, &t.ir) == null);
    forwarded[4].op.reference_argument.borrow = @fromBackingInt(0);
    try t.ir.verifyBodyStructure(caller, caller_body);
    try std.testing.expect(try BorrowCheck.check(allocator, caller_body) != null);
    try std.testing.expect(try BorrowCheck.checkSharedArrays(allocator, caller_body, &t.ir) != null);
    forwarded[4].op.reference_argument.borrow = @fromBackingInt(1);
    try t.ir.publishFunctionBody(caller, &forwarded, @fromBackingInt(7));
    try t.ir.verify();

    const local_signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const local = try t.ir.addFunction("local", local_signature, span);
    var local_code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(2), .index = null, .mutable = true } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_argument = .{ .borrow = @fromBackingInt(3), .ty = reference } } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(5) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(6) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(7), .index = null, .mutable = true } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_argument = .{ .borrow = @fromBackingInt(8), .ty = reference } } },
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = t.boolean, .span = span, .op = .{ .local_slot = @fromBackingInt(10) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(11) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(12), .index = null, .mutable = false } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_argument = .{ .borrow = @fromBackingInt(13), .ty = shared } } },
        .{ .ty = signature, .span = span, .op = .{ .function_ref = function } },
        .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(15), .args = &.{ @fromBackingInt(4), @fromBackingInt(9), @fromBackingInt(14) } } } },
    };
    const local_body: Ir.Body = .{ .instructions = &local_code, .result = @fromBackingInt(16) };
    try t.ir.verifyBodyStructure(local, local_body);
    try std.testing.expect(try BorrowCheck.check(allocator, local_body) == null);
    try std.testing.expect(try BorrowCheck.checkSharedArrays(allocator, local_body, &t.ir) == null);
    local_code[7].op.borrow_reserve = @fromBackingInt(1);
    try t.ir.verifyBodyStructure(local, local_body);
    try std.testing.expect(try BorrowCheck.check(allocator, local_body) != null);
    try std.testing.expect(try BorrowCheck.checkSharedArrays(allocator, local_body, &t.ir) != null);
    local_code[7].op.borrow_reserve = @fromBackingInt(6);
    try t.ir.publishFunctionBody(local, &local_code, @fromBackingInt(16));
    try t.ir.verify();
}

test "temporary reference move swap per pointee restoration caller distinctness and OOM" {
    try testTemporaryReferenceSwap(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTemporaryReferenceSwap, .{});
}

fn testReferenceOwnerAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    try t.ir.source_lengths.appendSlice(allocator, &.{ 100, 200 });
    const reference = try t.ir.internType(.{ .reference = .{ .child = t.array, .mutable = false } });
    const inspect_sig = try t.ir.internType(.{ .function = .{ .params = &.{reference}, .result = t.unit } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const inspect = try t.ir.addFunction("inspect", inspect_sig, span);
    try t.ir.publishFunctionBody(inspect, &.{.{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } }}, @fromBackingInt(0));
    const good = try t.ir.addFunction("expired", signature, span);
    const bad = try t.ir.addFunction("live", signature, span);
    var code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_reserve = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .borrow_start = .{ .reservation = @fromBackingInt(2), .index = null, .mutable = false } } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_slot = @fromBackingInt(3) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_load = @fromBackingInt(4) } },
        .{ .ty = t.unit, .span = span, .op = .{ .reference_argument = .{ .borrow = @fromBackingInt(5), .ty = reference } } },
        .{ .ty = inspect_sig, .span = span, .op = .{ .function_ref = inspect } },
        .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(7), .args = &.{@fromBackingInt(6)} } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(9) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    };
    for (&code, 0..) |*instruction, i| instruction.span = .{ .start = @intCast(i * 2), .end = @intCast(i * 2 + 1) };
    code[2].span.source = @fromBackingInt(1);
    try t.ir.publishFunctionBody(good, &code, @fromBackingInt(11));
    code[5].ty = t.array;
    code[5].op = .{ .local_load = @fromBackingInt(1) };
    code[6].ty = t.array;
    code[6].op = .{ .local_slot = @fromBackingInt(5) };
    code[7].ty = t.unit;
    code[7].op = .{ .reference_load = @fromBackingInt(4) };
    code[8].op = .{ .reference_argument = .{ .borrow = @fromBackingInt(7), .ty = reference } };
    code[9].ty = inspect_sig;
    code[9].op = .{ .function_ref = inspect };
    code[10].ty = t.unit;
    code[10].op = .{ .call = .{ .callee = @fromBackingInt(9), .args = &.{@fromBackingInt(8)} } };
    try t.ir.publishFunctionBody(bad, &code, @fromBackingInt(11));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, good);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .view_loans = produced.view_loans.items, .reference_loans = produced.reference_loans.items };
    try t.ir.setMoveAssertions(good, assertions);
    const retained = t.ir.getFunction(good).?.move_assertions.?;
    try std.testing.expect(retained.reference_loans.?.ptr != produced.reference_loans.items.ptr);
    var bad_producer = try AccessProducer.initFunction(allocator, &t.ir, &ownership, bad);
    defer bad_producer.deinit();
    const rejected: Ir.MoveAssertions = .{ .places = bad_producer.places.items, .accesses = bad_producer.accesses.items, .reference_loans = bad_producer.reference_loans.items };
    const conflict = (try t.ir.checkMoveAssertions(bad, rejected)).?;
    try std.testing.expectEqual(ConflictKind.borrowed, conflict.kind);
    try std.testing.expectEqual(code[5].span, conflict.access);
    try std.testing.expectEqual(code[2].span, conflict.origin);
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.setMoveAssertions(bad, rejected));
    try std.testing.expect(t.ir.getFunction(bad).?.move_assertions == null);
    for (0..3) |variant| {
        var invalid = [_]ReferenceLoan{produced.reference_loans.items[0]};
        switch (variant) {
            0 => invalid[0].owner = produced.places.items.len,
            1 => invalid[0].origin = @fromBackingInt(3),
            2 => invalid[0].owner = produced.values[11].?,
            else => unreachable,
        }
        try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(good, .{ .places = assertions.places, .accesses = assertions.accesses, .reference_loans = &invalid }));
    }
    const duplicate = [_]ReferenceLoan{ produced.reference_loans.items[0], produced.reference_loans.items[0] };
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(good, .{ .places = assertions.places, .accesses = assertions.accesses, .reference_loans = &duplicate }));
    try expectOwnerAssertionError(error.InvalidOwnershipAccess, t.ir.setMoveAssertions(good, .{ .places = assertions.places, .accesses = assertions.accesses, .reference_loans = &.{} }));
    {
        errdefer {
            const previous = t.ir.getFunction(good).?.move_assertions.?;
            std.debug.assert(previous.places.ptr == retained.places.ptr and previous.accesses.ptr == retained.accesses.ptr and previous.view_loans.ptr == retained.view_loans.ptr and previous.reference_loans.?.ptr == retained.reference_loans.?.ptr);
        }
        try t.ir.setMoveAssertions(good, assertions);
    }
    const instructions = @constCast(t.ir.getFunction(good).?.body.?.instructions);
    instructions[11].op = instructions[8].op;
    defer instructions[11].op = .{ .constant = t.unit_value };
    try expectOwnerAssertionError(error.BorrowConflict, t.ir.verify());
    instructions[11].op = .{ .constant = t.unit_value };
    try t.ir.verify();
}

test "reference ownership producer validates atomic owner loans and reverification under OOM" {
    try testReferenceOwnerAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceOwnerAllocation, .{});
}

fn testCaptureSource(source: []const u8, modes: []const CaptureMode, transfer: Ownership.Transfer, one_shot: bool, cloneable: bool) !void {
    var module = try Module.init(std.testing.allocator, "capture-ownership.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (!sema.lowering_complete) std.debug.print("incomplete capture source: {s}\n", .{source});
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verifyStructure();
    var ownership = try Ownership.init(std.testing.allocator, &sema.ir);
    defer ownership.deinit();
    var found = false;
    for (sema.ir.functions.items, 0..) |function, i| {
        if (!function.is_closure or function.captures.len == 0) continue;
        found = true;
        var summary = try CaptureSummary.init(std.testing.allocator, &sema.ir, &ownership, @fromBackingInt(@intCast(i)));
        defer summary.deinit();
        try std.testing.expectEqualSlices(CaptureMode, modes, summary.modes);
        try std.testing.expectEqual(transfer, summary.transfer);
        try std.testing.expectEqual(one_shot, summary.one_shot);
        try std.testing.expectEqual(cloneable, summary.cloneable);
    }
    try std.testing.expect(found);
}

test "capture ownership producer infers copied shared exclusive and owned source captures" {
    try testCaptureSource("let main: () = {let n = 1\nlet f = () -> int {n}\n}", &.{.copied}, .copy, false, true);
    try testCaptureSource("let main: () = {let items = [1]\nlet f = () -> uint {@len(items)}\n}", &.{.shared}, .copy, false, true);
    try testCaptureSource("let main: () = {let items = [1]\nlet f = () -> []int {@clone(items)}\n}", &.{.shared}, .copy, false, true);
    try testCaptureSource("let main: () = {let items = [1]\nlet f = () -> []int {items}\n}", &.{.owned}, .move, true, false);
    try testCaptureSource("let main: () = {let mut items = [1]\nlet f = () {items[0] = 2}\n}", &.{.exclusive}, .move, false, false);
    try testCaptureSource("let main: () = {let mut n = 1\nlet f = () {n += 1}\n}", &.{.exclusive}, .move, false, false);
    try testCaptureSource("let main: () = {let mut n = 1\nlet f = () {let p = &n\n@println(p.*)}\n}", &.{.exclusive}, .move, false, false);
    try testCaptureSource("let R = struct {a: []int, n: int,}\nlet main: () = {let r = R.[a = [1], n = 2]\nlet f = () -> []int {r.a}\n}", &.{.owned}, .move, true, false);
    try testCaptureSource("let R = struct {a: []int, n: int,}\nlet main: () = {let mut r = R.[a = [1], n = 2]\nlet f = () {r.n = 3}\n}", &.{.exclusive}, .move, false, false);
    try testCaptureSource("let main: () = {let a = [1]\nlet b = [2]\nlet f = () -> []int {@println(a)\nb}\n}", &.{ .shared, .owned }, .move, true, false);
}

fn testCaptureSummaryAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const uint = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .unsigned } });
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const writable = try t.ir.internType(.{ .array = .{ .child = t.boolean, .mutable = true } });
    const shared_sig = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = uint } });
    const owned_sig = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    const mutable_sig = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    for ([_][]const u8{ "shared", "owned", "cloned", "exclusive" }, 0..) |name, variant| {
        const signature = if (variant == 0) shared_sig else if (variant == 3) mutable_sig else owned_sig;
        const function = try t.ir.addFunction(name, signature, span);
        t.ir.functions.items[@backingInt(function)].is_closure = true;
        t.ir.functions.items[@backingInt(function)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = if (variant == 3) writable else t.array, .mutable = variant == 3 }});
        var code = [_]Ir.Instruction{
            .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
            .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
            .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
            .{ .ty = uint, .span = span, .op = .{ .array_len = @fromBackingInt(2) } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        };
        var count: usize = if (variant == 1) 3 else 4;
        if (variant == 2) {
            code[3].ty = t.array;
            code[3].op = .{ .value_clone = @fromBackingInt(2) };
        } else if (variant == 3) {
            code[0].ty = writable;
            code[1].ty = writable;
            code[0].op = .{ .capture_cell = 0 };
            code[0].boxed = true;
            code[1].op = .{ .local_load = @fromBackingInt(0) };
            code[2].ty = integer;
            code[2].op = .{ .constant = zero };
            code[3].ty = t.boolean;
            code[3].op = .{ .constant = t.yes };
            code[4].ty = writable;
            code[4].op = .{ .array_set = .{ .array = @fromBackingInt(1), .index = @fromBackingInt(2), .value = @fromBackingInt(3) } };
            count = 6;
        }
        try t.ir.setFunctionBody(function, code[0..count], @fromBackingInt(@intCast(count - 1)));
        var summary = try CaptureSummary.init(allocator, &t.ir, &ownership, function);
        defer summary.deinit();
        const expected: CaptureMode = if (variant == 1) .owned else if (variant == 3) .exclusive else .shared;
        try std.testing.expectEqual(expected, summary.modes[0]);
        try std.testing.expectEqual(variant == 1, summary.one_shot);
        try std.testing.expectEqual(variant == 0 or variant == 2, summary.cloneable);
        var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
        defer produced.deinit();
        try std.testing.expectEqual(@as(?Conflict, null), try check(allocator, &ownership, t.ir.getFunction(function).?.body.?, produced.places.items, produced.accesses.items));
        try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items });
    }
    try t.ir.verify();
}

test "capture ownership producer verified capture effects clone eligibility and allocation failures" {
    try testCaptureSummaryAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCaptureSummaryAllocation, .{});
}

test "capture ownership producer canonicalizes repeated capture instructions and rejects unknown callable captures" {
    var t = try Tests.init(std.testing.allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const nested = try t.ir.internType(.{ .array = .{ .child = t.array } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = nested } });
    const function = try t.ir.addFunction("twice", signature, span);
    t.ir.functions.items[@backingInt(function)].is_closure = true;
    t.ir.functions.items[@backingInt(function)].captures = try std.testing.allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    const code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = nested, .span = span, .op = .{ .array_literal = &.{ @fromBackingInt(4), @fromBackingInt(5) } } },
    };
    try t.ir.setFunctionBody(function, &code, @fromBackingInt(6));
    var ownership = try Ownership.init(std.testing.allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(std.testing.allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    try std.testing.expectEqual(produced.values[0], produced.values[2]);
    try std.testing.expectEqual(ConflictKind.use_after_move, (try check(std.testing.allocator, &ownership, t.ir.getFunction(function).?.body.?, produced.places.items, produced.accesses.items)).?.kind);
    var module = try Module.init(std.testing.allocator, "callable-capture.nov", "let main: () = {let first = () -> int {1}\nlet second = () -> int {first()}\n}");
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verifyStructure();
    var source_ownership = try Ownership.init(std.testing.allocator, &sema.ir);
    defer source_ownership.deinit();
    var found = false;
    for (sema.ir.functions.items, 0..) |candidate, i| {
        if (candidate.captures.len == 0) continue;
        found = true;
        try std.testing.expectError(error.UnresolvedOwnership, CaptureSummary.init(std.testing.allocator, &sema.ir, &source_ownership, @fromBackingInt(@intCast(i))));
    }
    try std.testing.expect(found);
}

fn placeContains(places: []const Place, ancestor: usize, place: usize) bool {
    var current = place;
    while (true) {
        if (current == ancestor) return true;
        current = if (places[current].projection) |projection| projection.parent else return false;
    }
}

/// Overlap in a previously validated, ordered projection forest.
pub fn placesOverlap(places: []const Place, a: usize, b: usize) bool {
    return placeContains(places, a, b) or placeContains(places, b, a);
}

/// Adds reference owner protection without replacing existing permission/effect
/// checks. Incoming-reference and borrowed-value contracts are still separate.
pub fn checkWithLoans(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, body: Ir.Body, places: []const Place, accesses: []const Access, views: []const ViewLoan, references: []const ReferenceLoan) Ir.VerifyError!?Conflict {
    for (references, 0..) |loan, i| {
        const origin = @backingInt(loan.origin);
        if (origin >= body.instructions.len or loan.owner >= places.len) return error.InvalidOwnershipAccess;
        const op = body.instructions[origin].op;
        const owner = switch (op) {
            .borrow_reserve => |slot| slot,
            .array_loan => |traversal| if (traversal.consuming) return error.InvalidOwnershipAccess else traversalOwner(body, traversal.array) orelse return error.InvalidOwnershipAccess,
            else => return error.InvalidOwnershipAccess,
        };
        if (body.instructions[@backingInt(owner)].ty != places[loan.owner].ty) return error.InvalidOwnershipAccess;
        for (references[0..i]) |previous| if (previous.origin == loan.origin) return error.InvalidOwnershipAccess;
    }
    for (body.instructions, 0..) |instruction, i| {
        if (instruction.op != .borrow_reserve and instruction.op != .array_loan) continue;
        if (instruction.op == .array_loan and instruction.op.array_loan.consuming) continue;
        var covered = false;
        for (references) |loan| if (@backingInt(loan.origin) == i) {
            covered = true;
            break;
        };
        if (!covered) return error.InvalidOwnershipAccess;
    }
    if (try checkWithViewLoans(allocator, ir, ownership, body, places, accesses, views)) |conflict| return conflict;
    return BorrowCheck.checkOwnerTransfers(allocator, ir, ownership, body, places, accesses, references);
}

pub fn checkClosureLoans(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, body: Ir.Body, places: []const Place, accesses: []const Access, loans: []const ClosureLoan) Ir.VerifyError!?Conflict {
    if (loans.len == 0) return null;
    for (loans, 0..) |loan, i| {
        const origin = @backingInt(loan.origin);
        if (origin >= body.instructions.len or loan.owner >= places.len or body.instructions[origin].op != .closure_init) return error.InvalidOwnershipAccess;
        var matching_type = false;
        var selected = loan.owner;
        while (true) {
            for (body.instructions[origin].op.closure_init.captures) |value| {
                if (@backingInt(value) >= body.instructions.len) return error.InvalidOwnershipAccess;
                if (body.instructions[@backingInt(value)].ty == places[selected].ty) matching_type = true;
            }
            const projection = places[selected].projection orelse break;
            if (projection.parent >= selected) return error.InvalidOwnershipAccess;
            const parent = ir.getType(places[projection.parent].ty) orelse return error.InvalidOwnershipAccess;
            if (parent != .record or parent.record.tagged or projection.field >= parent.record.fields.len or parent.record.fields[projection.field].ty != places[selected].ty) return error.InvalidOwnershipAccess;
            selected = projection.parent;
        }
        if (!matching_type) return error.InvalidOwnershipAccess;
        for (loans[0..i]) |previous| if (previous.origin == loan.origin and previous.owner == loan.owner) return error.InvalidOwnershipAccess;
    }
    const edges = try ControlFlow.build(allocator, body);
    defer allocator.free(edges);
    var flow = try ClosureFlow.init(allocator, ir, body, edges);
    defer flow.deinit();
    for (loans) |loan| {
        if (flow.carries(@backingInt(loan.origin), body.result)) return error.InvalidOwnershipAccess;
        for (body.instructions) |instruction| if (instruction.op == .return_value) {
            if (instruction.op.return_value) |value| {
                if (flow.carries(@backingInt(loan.origin), value)) return error.InvalidOwnershipAccess;
            }
        };
    }
    for (accesses) |access| {
        if (@backingInt(access.at) >= body.instructions.len or access.place >= places.len) return error.InvalidOwnershipAccess;
        const write = switch (access.kind) {
            .consume => (places[access.place].resolved orelse ownership.get(places[access.place].ty).transfer()) == .move,
            .initialize, .mutate => true,
            else => false,
        };
        const read = switch (access.kind) {
            .read, .consume => true,
            .address => body.instructions[@backingInt(access.at)].op == .local_load,
            else => false,
        };
        if (!write and !read) continue;
        for (loans) |loan| {
            if (!write and !loan.mutable) continue;
            if (!placesOverlap(places, loan.owner, access.place) or !flow.liveAt(@backingInt(loan.origin), @backingInt(access.at))) continue;
            return .{ .place = access.place, .kind = .borrowed, .access = body.instructions[@backingInt(access.at)].span, .origin = body.instructions[@backingInt(loan.origin)].span };
        }
    }
    return null;
}

pub fn checkWithClosureLoans(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, body: Ir.Body, places: []const Place, accesses: []const Access, views: []const ViewLoan, references: []const ReferenceLoan, closures: []const ClosureLoan) Ir.VerifyError!?Conflict {
    if (try checkWithLoans(allocator, ir, ownership, body, places, accesses, views, references)) |conflict| return conflict;
    return checkClosureLoans(allocator, ir, ownership, body, places, accesses, closures);
}

/// Adds local readonly-view loans to availability checking. Every owned-source
/// view root needs a loan, but owner/event correspondence and whole-program
/// effects still need separate proofs.
pub fn checkWithViewLoans(allocator: std.mem.Allocator, ir: *const Ir, ownership: *const Ownership, body: Ir.Body, places: []const Place, accesses: []const Access, loans: []const ViewLoan) !?Conflict {
    for (loans, 0..) |loan, i| {
        const origin = @backingInt(loan.origin);
        if (origin >= body.instructions.len or loan.owner >= places.len or !ownership.get(places[loan.owner].ty).owns_arrays)
            return error.InvalidOwnershipAccess;
        const op = body.instructions[origin].op;
        if (op != .array_view_slice or ir.getType(body.instructions[@backingInt(op.array_view_slice.base)].ty).? != .array)
            return error.InvalidOwnershipAccess;
        for (loans[0..i]) |prior| if (prior.origin == loan.origin) return error.InvalidOwnershipAccess;
    }
    for (body.instructions, 0..) |instruction, i| {
        if (instruction.op != .array_view_slice or ir.getType(body.instructions[@backingInt(instruction.op.array_view_slice.base)].ty).? != .array) continue;
        var covered = false;
        for (loans) |loan| if (@backingInt(loan.origin) == i) {
            covered = true;
            break;
        };
        if (!covered) return error.InvalidOwnershipAccess;
    }
    if (try check(allocator, ownership, body, places, accesses)) |conflict| return conflict;
    if (loans.len == 0) return null;
    const edges = try ControlFlow.build(allocator, body);
    defer allocator.free(edges);
    var views = try ViewFlow.init(allocator, ir, body, edges);
    defer views.deinit();
    for (accesses) |access| {
        switch (access.kind) {
            .consume => if ((places[access.place].resolved orelse ownership.get(places[access.place].ty).transfer()) != .move) continue,
            .initialize, .mutate => {},
            .read, .address, .invalidate => continue,
        }
        for (loans) |loan| {
            if (!placesOverlap(places, loan.owner, access.place)) continue;
            // Instruction-entry liveness is conservative for selected-edge
            // events: never discard a loan merely because another edge uses it.
            if (!views.liveAt(@backingInt(loan.origin), @backingInt(access.at))) continue;
            return .{ .place = access.place, .kind = .borrowed, .access = body.instructions[@backingInt(access.at)].span, .origin = body.instructions[@backingInt(loan.origin)].span };
        }
    }
    return null;
}

fn testSource(allocator: std.mem.Allocator, source: []const u8, conflict: bool) !void {
    var module = try Module.init(allocator, "owned-linear.nov", source);
    defer module.deinit();
    var sema = Lowering.lower(&module) catch |err| {
        std.debug.print("source lowering failed: {s}\nparse: {any}\ndiagnostics: {any}\n", .{ source, module.source.ast.errors, module.diagnostics.items });
        return err;
    };
    defer sema.deinit();
    if (!sema.lowering_complete) std.debug.print("incomplete source: {s}\n", .{source});
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verifyStructure();
    var ownership = try Ownership.init(allocator, &sema.ir);
    defer ownership.deinit();
    for (sema.ir.functions.items) |function| {
        if (!std.mem.eql(u8, function.name, "main")) continue;
        const body = function.body.?;
        var produced = try AccessProducer.init(allocator, &sema.ir, &ownership, body);
        defer produced.deinit();
        const result = try checkWithClosureLoans(allocator, &sema.ir, &ownership, body, produced.places.items, produced.accesses.items, produced.view_loans.items, produced.reference_loans.items, produced.closure_loans.items);
        try std.testing.expectEqual(conflict, result != null);
        if (result) |found| {
            try std.testing.expectEqual(ConflictKind.use_after_move, found.kind);
            try std.testing.expectEqual(found.origin.source, found.access.source);
            try std.testing.expect(found.origin.end <= source.len);
            try std.testing.expect(found.access.end <= source.len);
        }
        return;
    }
    return error.MissingMain;
}

test "linear ownership producer maps real source storage transfers clones and reinitialization" {
    const cases = [_]struct { source: []const u8, conflict: bool }{
        .{ .source = "let main: () = { let a = [1]\nlet b = a\n@println(a) }", .conflict = true },
        .{ .source = "let main: () = { let a = [1]\nlet b = a\n@println(b) }", .conflict = false },
        .{ .source = "let main: () = { let a = [1]\nlet b = @clone(a)\n@println(a, b) }", .conflict = false },
        .{ .source = "let main: () = { let mut a = [1]\nlet b = a\na = [2]\n@println(a, b) }", .conflict = false },
        .{ .source = "let main: () = { let a = [1]\n@println(@len(a))\n@println(a) }", .conflict = false },
        .{ .source = "let main: () = { let a = [1]\nlet b = a\n@println(@TypeOf(a))\n@println(b) }", .conflict = false },
        .{ .source = "let main: () = { let a = 1\nlet b = a\n@println(a, b) }", .conflict = false },
        .{ .source = "let main: () = { let a = [1]\nlet b = [a]\n@println(a) }", .conflict = true },

        .{ .source = "let main: () -> []int = { let a = [1]\nlet b = a\na }", .conflict = true },
        .{ .source = "let main: () -> []int = { let a = [1]\nlet b = a\nb }", .conflict = false },
    };
    for (cases) |case| try testSource(std.testing.allocator, case.source, case.conflict);
}

test "linear ownership producer moves arguments at evaluation before later operands" {
    const prefix = "let consume: (a: []int, n: uint) = {}\n";
    try testSource(std.testing.allocator, prefix ++ "let main: () = { let a = [1]\nconsume(a, @len(a)) }", true);
    try testSource(std.testing.allocator, prefix ++ "let main: () = { let a = [1]\nconsume(@clone(a), @len(a)) }", false);
}

test "CFG ownership producer branches loops short circuits and terminal paths" {
    const prefix = "let main: (flag: bool) = {let mut a = [1]\n";
    const cases = [_]struct { body: []const u8, conflict: bool }{
        .{ .body = "if flag {let b = a\n}\n@println(a)", .conflict = true },
        .{ .body = "if flag {let b = a\na = [2]}\n@println(a)", .conflict = false },
        .{ .body = "if flag {let b = a\n} else {let c = a\n}", .conflict = false },
        .{ .body = "if flag {let b = a\nreturn}\n@println(a)", .conflict = false },
        .{ .body = "if flag {let b = a\n@panic(\"stop\")}\n@println(a)", .conflict = false },
        .{ .body = "loop flag {let b = a\n}", .conflict = true },
        .{ .body = "loop flag {let b = a\na = [2]}", .conflict = false },
        .{ .body = "loop flag {let b = a\nbreak}\n@println(a)", .conflict = true },
        .{ .body = "loop flag {let b = a\na = [2]\ncontinue}", .conflict = false },
        .{ .body = "loop flag {let local = [2]\nlet b = local\n}", .conflict = false },
        .{ .body = "let b = a\nloop flag {a = [2]}\n@println(a)", .conflict = true },
        .{ .body = "loop flag : {a = [2]} {let b = a\n}", .conflict = false },
        .{ .body = "let found = flag and {let b = a\ntrue}\n@println(a)", .conflict = true },
        .{ .body = "let found = flag or {let b = @clone(a)\ntrue}\n@println(a)", .conflict = false },
        .{ .body = "let n = if flag {1} else {2}\n@println(n, a)", .conflict = false },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, case.conflict);
    }
}

test "CFG ownership producer owned returns noreturn calls and fresh owned merges" {
    try testSource(std.testing.allocator, "let main: (flag: bool) -> []int = {let a = [1]\nif flag {return a}\na}", false);
    try testSource(std.testing.allocator, "let main: (flag: bool) -> []int = {let a = [1]\nif flag {let b = a\nreturn a}\na}", true);
    try testSource(std.testing.allocator, "@[noreturn]\nlet stop: () = @panic(\"stop\")\n" ++
        "let main: (flag: bool) = {let a = [1]\nif flag {let b = a\nstop()}\n@println(a)}", false);
    for ([_][]const u8{
        "let main: (flag: bool) -> []int = if flag {[1]} else {[2]}",
        "let main: () -> []int = loop {break [1]}",
    }) |source| try testSource(std.testing.allocator, source, false);
}

test "CFG ownership producer transfers selected owned branch and loop yields" {
    const prefix = "let main: (flag: bool) = {let mut a = [1]\n";
    const cases = [_]struct { body: []const u8, conflict: bool }{
        .{ .body = "let b = if flag {a} else {a}\n@println(b)", .conflict = false },
        .{ .body = "let b = if flag {a} else {@clone(a)}\n@println(a)", .conflict = true },
        .{ .body = "let b = if flag {@clone(a)} else {@clone(a)}\n@println(a, b)", .conflict = false },
        .{ .body = "let b = if flag {a} else {a}\na = [2]\n@println(a, b)", .conflict = false },
        .{ .body = "let b = if flag {if flag {a} else {@clone(a)}} else {@clone(a)}\n@println(a)", .conflict = true },
        .{ .body = "let b = if flag {return} else {a}\n@println(b)", .conflict = false },
        .{ .body = "let b = loop {break a}\n@println(b)", .conflict = false },
        .{ .body = "let b = loop {break a}\n@println(a)", .conflict = true },
        .{ .body = "let b = loop flag {break a} else {@clone(a)}\n@println(a)", .conflict = true },
        .{ .body = "let b = loop flag {break @clone(a)} else {@clone(a)}\n@println(a, b)", .conflict = false },
        .{ .body = "let b = loop {break loop {break a}}\n@println(b)", .conflict = false },
        .{ .body = "let b = loop flag {break [2]} else {a}\n@println(a)", .conflict = true },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, case.conflict);
    }
}

test "projection ownership producer copies scalar fields and borrows owned fields" {
    const prefix = "let R = struct {values: []int, n: int,}\n" ++
        "let main: () = {let mut r = R.[values = [1], n = 2]\n";
    const cases = [_]struct { body: []const u8, conflict: bool }{
        .{ .body = "@println(r.n, @len(r.values), r.values)\n@println(r)", .conflict = false },
        .{ .body = "let n = r.n\nlet moved = r\n@println(n, moved)", .conflict = false },
        .{ .body = "let values = @clone(r.values)\nlet moved = r\n@println(values, moved)", .conflict = false },
        .{ .body = "let moved = r\n@println(r.n)", .conflict = true },
        .{ .body = "let moved = r\n@println(@len(r.values))", .conflict = true },
        .{ .body = "let moved = r\n@println(@TypeOf(r.values))", .conflict = false },
        .{ .body = "r.n = 3\nr.values = [2]\n@println(r)", .conflict = false },
        .{ .body = "let moved = r\nr.n = 3", .conflict = true },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, case.conflict);
    }
    try testSource(std.testing.allocator, "let Inner = struct {values: []int,}\nlet Outer = struct {inner: Inner,}\n" ++
        "let main: () = {let a = Outer.[inner = Inner.[values = [1]]]\n" ++
        "let b = @clone(a.inner.values)\n@println(a.inner.values, b)}", false);
}

test "projection ownership producer indexes and union payload reads retain their owner" {
    try testSource(std.testing.allocator, "let main: () = {let a = [[1]]\n@println(@len(a[0]), a[0][0])\n" ++
        "let b = @clone(a[0])\n@println(a, b)}", false);
    try testSource(std.testing.allocator, "let main: () = {let a = [1]\nlet n = a[0]\nlet b = a\n@println(n, b)}", false);
    try testSource(std.testing.allocator, "let main: () = {let a = [1]\nlet b = a\n@println(a[0])}", true);
    try testSource(std.testing.allocator, "let main: () = {let mut a = [1]\na[0] = 2\n@println(a)}", false);
    try testSource(std.testing.allocator, "let main: () = {let mut a = [1]\nlet b = a\na[0] = 2}", true);
    try testSource(std.testing.allocator, "let U = union {some: []int, none,}\nlet main: () = {let a: U = .some[[1]]\n" ++
        "match a {.some[items] => @println(@len(items))\n.none => {}}\n@println(a)}", false);
    try testSource(std.testing.allocator, "let U = union {some: []int, none,}\nlet main: () = {let a: U = .some[[1]]\n" ++
        "let b = a\nmatch a {.some[items] => @println(@len(items))\n.none => {}}}", true);
}

test "partial struct ownership producer moves and restores canonical fields through CFG" {
    const prefix = "let Inner = struct {x: []int, y: []int,}\n" ++
        "let R = struct {a: []int, b: []int, inner: Inner, n: int,}\n" ++
        "let main: (flag: bool) = {let mut r = R.[a = [1], b = [2], inner = Inner.[x = [3], y = [4]], n = 5]\n";
    const cases = [_]struct { body: []const u8, conflict: bool }{
        .{ .body = "let a = r.a\n@println(r.b, r.n, a)", .conflict = false },
        .{ .body = "let a = r.a\nlet b = r.a\n", .conflict = true },
        .{ .body = "let a = r.a\n@println(r)", .conflict = true },
        .{ .body = "let a = r.a\nlet b = @clone(r)\n", .conflict = true },
        .{ .body = "let a = r.a\nr.a = [6]\n@println(r)", .conflict = false },
        .{ .body = "let a = r.inner.x\n@println(r.inner.y, r.b)", .conflict = false },
        .{ .body = "let a = r.inner.x\nr.inner.x = [6]\n@println(r)", .conflict = false },
        .{ .body = "let a = r.inner.x\nr.inner = Inner.[x = [6], y = [7]]\n@println(r)", .conflict = false },
        .{ .body = "let a = r.inner\nr.inner.x = [6]", .conflict = true },
        .{ .body = "let a = r\nr.a = [6]", .conflict = true },
        .{ .body = "let a = r\nr = R.[a = [6], b = [7], inner = Inner.[x = [8], y = [9]], n = 10]\n@println(r.inner.x)", .conflict = false },
        .{ .body = "if flag {let a = r.a\n} else {let b = r.b\n}\nr.a = [6]\n@println(r)", .conflict = true },
        .{ .body = "if flag {let a = r.a\n} else {let b = r.b\n}\nr.a = [6]\nr.b = [7]\n@println(r)", .conflict = false },
        .{ .body = "if flag {let a = r.a\nreturn}\n@println(r)", .conflict = false },
        .{ .body = "loop flag {let a = r.a\nr.a = [6]}\n@println(r)", .conflict = false },
        .{ .body = "loop flag {let a = r.a\n}", .conflict = true },
        .{ .body = "loop flag : {r.a = [6]} {let a = r.a\nbreak}\n@println(r)", .conflict = true },
        .{ .body = "let a = if flag {r.a} else {r.b}\n@println(r.n, a)", .conflict = false },
        .{ .body = "let a = if flag {r.a} else {r.b}\n@println(r)", .conflict = true },
        .{ .body = "let a = loop {break r.a}\n@println(r.b, a)", .conflict = false },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, case.conflict);
    }
    const arguments = "let R = struct {a: []int, n: int,}\nlet take: (a: []int, n: int) = {}\n";
    try testSource(std.testing.allocator, arguments ++ "let main: () = {let r = R.[a = [1], n = 2]\ntake(r.a, r.n)}", false);
    try testSource(std.testing.allocator, arguments ++ "let main: () = {let r = R.[a = [1], n = 2]\ntake(r.a, {@println(r)\n2})}", true);
}

test "owned iteration producer consumes sources even for copyable elements and early exits" {
    try testOwnerBorrowSource("let main: () = {let values = [1, 2]\nloop value in values {@println(value)}\n}", null);
    try testOwnerBorrowSource("let main: () = {let values = [1, 2]\nloop value in values {@println(value)}\n@println(values)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let values = [1, 2]\nloop value in values {break}\n@println(values)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let values: []uint = []\nloop value in values {}\n@println(values)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let mut values = [1, 2]\nloop value in values {@println(value)}\nvalues = [3]\n@println(values)}", null);
    try testOwnerBorrowSource("let values = [1, 2]\nlet main: () = {loop value in values {@println(value)}\n}", .move_from_global);
    try testOwnerBorrowSource("let main: () = {let values = [1, 2]\nlet visit = () {loop value in values {@println(value)}\n}\nvisit()\nvisit()}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let values = [1, 2]\nlet view = values[..]\nloop value in values {@println(value)}\n@println(view)}", .borrowed);
}

test "owned iteration producer transfers each element once across iterations and continuations" {
    const take = "let take: (row: []int) = {@println(row)}\n";
    try testOwnerBorrowSource(take ++ "let main: () = {let rows = [[1], [2]]\nloop row in rows {@println(row)\ntake(row)}\n}", null);
    try testOwnerBorrowSource(take ++ "let main: () = {let rows = [[1], [2]]\nloop row in rows {take(row)\ntake(row)}\n}", .use_after_move);
    try testOwnerBorrowSource(take ++ "let main: () = {let rows = [[1], [2]]\nloop row in rows : @println(row) {take(row)}\n}", .use_after_move);
    try testOwnerBorrowSource(take ++ "let main: () = {let rows = [[1], [2]]\nloop row in rows : @println(\"next\") {take(row)}\n}", null);
    try testOwnerBorrowSource(take ++ "let main: () = {let rows = [[1], [2]]\nloop row in rows : take(row) {@println(row)}\n}", null);
    try testOwnerBorrowSource("let main: () -> []int = {let rows = [[1], [2]]\nloop row in rows {break row} else {[]}}", null);
    try testOwnerBorrowSource("let R = struct {a: []int, b: []int,}\nlet main: () = {let rows = [R.[a = [1], b = [2]], R.[a = [3], b = [4]]]\nloop row in rows {let a = row.a\nlet b = row.b\n@println(a, b)}\n}", null);
    try testOwnerBorrowSource("let U = union {some: []int, none,}\nlet take: (value: U) = {@println(value)}\nlet main: () = {let values = [U.some[[1]], U.none[]]\nloop value in values {take(value)}\n}", null);
}

test "owned iteration producer preserves explicitly borrowed or cloned sources" {
    try testOwnerBorrowSource("let main: () = {let values = [1, 2]\nloop value in values[..] {@println(value)}\n@println(values)}", null);
    try testOwnerBorrowSource("let main: () = {let values = [1, 2]\nloop value in @clone(values) {@println(value)}\n@println(values)}", null);
    try testOwnerBorrowSource("let main: () = {let values = [1, 2]\nloop &value in values {@println(value.*)}\n@println(values)}", null);
    try testOwnerBorrowSource("let take: (row: []int) = {}\nlet main: () = {let rows = [[1], [2]]\nloop row in @clone(rows) {take(row)}\n@println(rows)}", null);
    try testProducerError(std.testing.allocator, "let take: (row: []int) = {}\nlet main: () = {let rows = [[1], [2]]\nloop row in rows[..] {take(row)}\n}", error.MoveFromIndex);
    try testOwnerBorrowSource("let main: () = {let text = \"abc\"\nloop ch in text {@println(ch)}\nlet range = 0..3\nloop value in range {@println(value)}\n@println(text, range)}", null);
}

test "owned iteration producer consumes zipped arrays and preserves copied indices" {
    try testOwnerBorrowSource("let main: () = {let a = [1, 2]\nlet b = [3, 4]\nloop left, right in a, b {@println(left, right)}\n}", null);
    try testOwnerBorrowSource("let main: () = {let a = [1, 2]\nlet b = [3, 4]\nloop left, right in a, b {@println(left, right)}\n@println(a, b)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let rows = [[1], [2]]\nloop row, index in rows, 0.. {@println(index, row)}\n}", null);
    try testOwnerBorrowSource("let main: () = {let a = [1, 2]\nlet b = [3, 4]\nloop left, right in a[..], b[..] {@println(left, right)}\n@println(a, b)}", null);
}

test "callable element producer copies known functions through indexing views clones and iteration" {
    const functions = "let add: (x: int) -> int = x + 1\nlet double: (x: int) -> int = x * 2\n";
    try testOwnerBorrowSource(functions ++ "let main: () = {let callbacks = [add, double]\nloop callback in callbacks {@println(callback(2), callback(3))}\n}", null);
    try testOwnerBorrowSource(functions ++ "let main: () = {let callbacks = [add, double]\nloop callback in callbacks[..] {@println(callback(2), callback(3))}\n@println(@len(callbacks))}", null);
    try testOwnerBorrowSource(functions ++ "let main: () = {let callbacks = [add, double]\nlet copy = @clone(callbacks[..])\nloop callback in copy {@println(callback(2))}\n@println(@len(callbacks))}", null);
    try testOwnerBorrowSource(functions ++ "let main: () = {let callbacks = [add, double]\nlet selected = callbacks[0]\nlet moved = callbacks\n@println(selected(2), @len(moved))}", null);
    try testOwnerBorrowSource("let main: () = {let n = 1\nlet callbacks = [() -> int {n}, () -> int {2}]\nloop callback in callbacks {let copy = @clone(callback)\n@println(callback(), copy())}\n}", null);
    try testOwnerBorrowSource(functions ++ "let R = struct {callbacks: [](int) -> int,}\nlet main: () = {let r = R.[callbacks = [add, double]]\nloop callback in r.callbacks {@println(callback(2))}\n}", null);
}

test "callable element producer moves one shot environments exactly once" {
    const prefix = "let main: () = {let a = [1]\nlet b = [2]\nlet callbacks = [() -> []int {a}, () -> []int {b}]\n";
    try testOwnerBorrowSource(prefix ++ "loop callback in callbacks {@println(callback())}\n}", null);
    try testOwnerBorrowSource(prefix ++ "loop callback in callbacks {@println(callback(), callback())}\n}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "loop callback in callbacks {let copy = @clone(callback)\n}\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, prefix ++ "let selected = callbacks[0]\n}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, prefix ++ "@println(callbacks[0]())\n}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, prefix ++ "loop callback in callbacks[..] {@println(callback())}\n}", error.MoveFromIndex);
}

test "callable element producer borrows reusable owned environments without cloning them" {
    const make = "let make: (items: []int) -> () -> uint = () -> uint {@len(items)}\n";
    try testOwnerBorrowSource(make ++ "let main: () = {let callbacks = [make([1]), make([2])]\nloop callback in callbacks {@println(callback(), callback())}\n}", null);
    try testOwnerBorrowSource(make ++ "let main: () = {let callbacks = [make([1]), make([2])]\n@println(callbacks[0](), callbacks[0](), @len(callbacks))}", null);
    try testOwnerBorrowSource(make ++ "let main: () = {let callbacks = [make([1]), make([2])]\n@println(callbacks[..][0](), @len(callbacks))}", null);
    try testProducerError(std.testing.allocator, make ++ "let main: () = {let callbacks = [make([1]), make([2])]\nlet copy = @clone(callbacks[0])\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, make ++ "let main: () = {let callbacks = [make([1]), make([2])]\nlet copy = @clone(callbacks[..])\n}", error.UnclonableClosure);
}

test "callable element producer preserves compatible policies across writes and concatenation" {
    try testOwnerBorrowSource("let main: () = {let mut callbacks = [() -> int {1}]\ncallbacks[0] = () -> int {2}\ncallbacks += [() -> int {3}]\nloop callback in callbacks {@println(callback(), callback())}\n}", null);
    try testOwnerBorrowSource("let main: () = {let callbacks = [() -> int {1}] + [() -> int {2}]\nloop callback in callbacks {@println(callback())}\n}", null);
    const functions = "let once: (f: () -> []int) = {@println(f())}\nlet twice: (f: () -> []int) = {@println(f(), f())}\n";
    try testOwnerBorrowSource(functions ++ "let main: () = {let callbacks = [once, once]\nloop callback in callbacks {let items = [1]\ncallback(() -> []int {items})}\n}", null);
    try testProducerError(std.testing.allocator, functions ++ "let main: () = {let mut callbacks = [once]\ncallbacks[0] = twice\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, functions ++ "let main: (again: bool) = {let mut callbacks: []mut (f: () -> []int) = []\nloop again {let joined = callbacks + [once]\nloop callback in joined {let items = [1]\ncallback(() -> []int {items})}\ncallbacks = [twice]}\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, functions ++ "let R = struct {callbacks: []mut (f: () -> []int),}\nlet main: () = {let mut r = R.[callbacks = []]\nr = R.[callbacks = [twice]]\nlet callbacks = r.callbacks + [once]\nloop callback in callbacks {}\n}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let replace: (items: &mut []mut () -> []int, callback: () -> []int) = {items.*[0] = callback}\nlet main: () = {let mut callbacks = [() -> []int {[1]}]\nlet items = [2]\nreplace(&callbacks, () -> []int {items})\nlet selected = callbacks[0]\n@println(selected(), selected())}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let main: () = {let mut callbacks = [() -> []int {[1]}]\nlet write = () {let items = [2]\ncallbacks[0] = () -> []int {items}}\nwrite()\nlet selected = callbacks[0]\n@println(selected(), selected())}", error.UnsupportedOwnershipOperation);
}

test "mixed callable element producer infers move one shot and clone bounds independent of order" {
    const prefix = "let main: () = {let data = [1]\nlet callbacks = [() -> []int {[0]}, () -> []int {data}]\n";
    try testOwnerBorrowSource(prefix ++ "loop callback in callbacks {@println(callback())}\n}", null);
    try testOwnerBorrowSource(prefix ++ "loop callback in callbacks {@println(callback(), callback())}\n}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "loop callback in callbacks {let copy = @clone(callback)\n}\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(callbacks)\n}", error.UnclonableClosure);
    try testProducerError(std.testing.allocator, prefix ++ "let selected = callbacks[0]\n}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, prefix ++ "@println(callbacks[0]())\n}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, prefix ++ "loop callback in callbacks[..] {@println(callback())}\n}", error.MoveFromIndex);
    try testOwnerBorrowSource("let main: () = {let data = [1]\nlet callbacks = [() -> []int {data}, () -> []int {[0]}]\nloop callback in callbacks {@println(callback())}\n}", null);
    try testOwnerBorrowSource("let main: () = {let data = [1]\nlet a = [() -> []int {[0]}]\nlet b = [() -> []int {data}]\nlet callbacks = a + b\nloop callback in callbacks {@println(callback())}\n}", null);
}

test "mixed callable element producer keeps reusable owning environments repeatable but not copyable" {
    const make = "let make: (items: []int) -> () -> uint = () -> uint {@len(items)}\n";
    try testOwnerBorrowSource(make ++ "let main: () = {let callbacks = [() -> uint {0}, make([1])]\nloop callback in callbacks {@println(callback(), callback())}\n}", null);
    try testOwnerBorrowSource(make ++ "let main: () = {let callbacks = [make([1]), () -> uint {0}]\n@println(callbacks[0](), callbacks[0]())}", null);
    try testOwnerBorrowSource(make ++ "let main: () = {let callbacks = [() -> uint {0}, make([1])]\nloop callback in callbacks {let moved = callback\n@println(callback())}\n}", .use_after_move);
    try testProducerError(std.testing.allocator, make ++ "let main: () = {let callbacks = [() -> uint {0}, make([1])]\nloop callback in callbacks {let copy = @clone(callback)\n}\n}", error.UnclonableClosure);
}

test "mixed callable element producer permits narrower writes without upgrading earlier bounds" {
    try testOwnerBorrowSource("let main: () = {let data = [1]\nlet mut callbacks = [() -> []int {[0]}, () -> []int {data}]\ncallbacks[1] = () -> []int {[2]}\ncallbacks += [() -> []int {[3]}]\nloop callback in callbacks {@println(callback())}\n}", null);
    try testOwnerBorrowSource("let main: () = {let data = [1]\nlet mut callbacks = [() -> []int {[0]}, () -> []int {data}]\ncallbacks = [() -> []int {[2]}]\nloop callback in callbacks {@println(callback(), callback())}\n}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: () = {let data = [1]\nlet mut callbacks = [() -> []int {[0]}]\ncallbacks[0] = () -> []int {data}\n}", error.UnresolvedOwnership);
    const make = "let make: (items: []int) -> () -> uint = () -> uint {@len(items)}\n";
    try testOwnerBorrowSource(make ++ "let main: () = {let mut callbacks = [() -> uint {0}, make([1])]\ncallbacks[0] = () -> uint {2}\nloop callback in callbacks {@println(callback(), callback())}\n}", null);
    try testProducerError(std.testing.allocator, make ++ "let consume: (items: []int) -> uint = @len(items)\nlet main: () = {let data = [2]\nlet mut callbacks = [() -> uint {0}, make([1])]\ncallbacks[0] = () -> uint {consume(data)}\n}", error.UnresolvedOwnership);
}

test "mixed callable element producer preserves concrete callback and factory requirements" {
    const helpers = "let take: (items: []int) = {@println(items)}\nlet once: (f: () -> []int) = {@println(f())}\n";
    try testOwnerBorrowSource(helpers ++ "let main: () = {let data = [1]\nlet callbacks = [once, (f: () -> []int) {@println(f())\ntake(data)}]\nloop callback in callbacks {let items = [2]\ncallback(() -> []int {items})}\n}", null);
    const factories = "let first: () -> () -> []int = {let data = [1]\n() -> []int {data}}\nlet second: () -> () -> []int = () -> []int {[2]}\n";
    try testProducerError(std.testing.allocator, factories ++ "let main: () = {let callbacks = [first, second]\nloop callback in callbacks {let inner = callback()\n@println(inner())}\n}", error.UnresolvedOwnership);
}

test "mixed callable element producer joins capabilities conservatively and associatively" {
    var producer: AccessProducer = .{ .allocator = std.testing.allocator, .values = try std.testing.allocator.alloc(?usize, 0) };
    defer producer.deinit();
    const policies = [_]AccessProducer.KnownCallable{
        .{ .transfer = .copy, .target = @fromBackingInt(0) },
        .{ .transfer = .move, .cloneable = false, .target = @fromBackingInt(1) },
        .{ .transfer = .move, .one_shot = true, .cloneable = false, .target = @fromBackingInt(2) },
        .{ .transfer = .move, .cloneable = true, .target = @fromBackingInt(3) },
    };
    for (policies) |a| for (policies) |b| {
        const joined = producer.commonCallablePolicy(a, b).?;
        try std.testing.expectEqual(if (a.transfer == .move or b.transfer == .move) Ownership.Transfer.move else .copy, joined.transfer);
        try std.testing.expectEqual(a.one_shot or b.one_shot, joined.one_shot);
        try std.testing.expectEqual(a.cloneable and b.cloneable, joined.cloneable);
        try std.testing.expect(producer.sameCallablePolicy(joined, producer.commonCallablePolicy(b, a).?));
        for (policies) |c| {
            const left = producer.commonCallablePolicy(joined, c).?;
            const right = producer.commonCallablePolicy(a, producer.commonCallablePolicy(b, c).?).?;
            try std.testing.expect(producer.sameCallablePolicy(left, right));
        }
    };
}

test "callable array capture producer preserves readonly element policies and loans" {
    const prefix = "let main: () = {let callbacks = [() -> int {1}, () -> int {2}]\nlet run = () {loop callback in callbacks[..] {@println(callback())}\n}\n";
    try testOwnerBorrowSource(prefix ++ "run()\nrun()}", null);
    try testOwnerBorrowSource(prefix ++ "let copy = @clone(run)\nrun()\ncopy()}", null);
    try testOwnerBorrowSource(prefix ++ "let copy = @clone(run)\nlet moved = callbacks\ncopy()}", .borrowed);
    try testOwnerBorrowSource(prefix ++ "let copy = run\nlet moved = callbacks\ncopy()}", .borrowed);
    try testOwnerBorrowSource(prefix ++ "let copy = @clone(run)\ncopy()\nlet moved = callbacks\n@println(@len(moved))}", null);
    try testOwnerBorrowSource(prefix ++ "let moved = callbacks\nrun()}", .borrowed);
    try testOwnerBorrowSource(prefix ++ "run()\nlet moved = callbacks\n@println(@len(moved))}", null);
}

test "callable array capture producer consumes owned captures once" {
    const prefix = "let main: () = {let callbacks = [() -> int {1}]\nlet run = () {loop callback in callbacks {@println(callback())}\n}\n";
    try testOwnerBorrowSource(prefix ++ "run()}", null);
    try testOwnerBorrowSource(prefix ++ "run()\nrun()}", .use_after_move);
    try testOwnerBorrowSource(prefix ++ "@println(@len(callbacks))\nrun()}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(run)\n}", error.UnclonableClosure);
    const owning = "let main: () = {let data = [1]\nlet callbacks = [() -> []int {data}]\nlet run = () {loop callback in callbacks {@println(callback())}\n}\n";
    try testOwnerBorrowSource(owning ++ "run()}", null);
    try testOwnerBorrowSource(owning ++ "run()\nrun()}", .use_after_move);
    try testProducerError(std.testing.allocator, "let main: () = {let data = [1]\nlet callbacks = [() -> []int {data}]\nlet run = () {loop callback in callbacks {@println(callback(), callback())}\n}\nrun()}", error.InvalidClosureOwnership);
}

test "callable array capture producer preserves indexed environment restrictions" {
    const make = "let make: (items: []int) -> () -> uint = () -> uint {@len(items)}\n";
    try testOwnerBorrowSource(make ++ "let main: () = {let callbacks = [make([1]), make([2])]\nlet run = () {@println(callbacks[0](), callbacks[0]())}\nrun()\nrun()}", null);
    try testProducerError(std.testing.allocator, "let main: () = {let data = [1]\nlet callbacks = [() -> []int {data}]\nlet run = () {@println(callbacks[0]())}\nrun()}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, "let main: () = {let mut callbacks = [() -> int {1}]\nlet run = () {loop callback in callbacks[..] {@println(callback())}\n}\nrun()}", error.UnresolvedOwnership);
}

test "callable array capture producer keeps opaque forwarding and aggregate captures conservative" {
    try testProducerError(std.testing.allocator, "let inspect: (items: &[]() -> int) = {@println(@len(items.*))}\nlet main: () = {let callbacks = [() -> int {1}]\nlet run = () {inspect(&callbacks)}\nrun()}", error.UnsupportedOwnershipOperation);
    try testOwnerBorrowSource("let R = struct {callbacks: []() -> int,}\nlet main: () = {let record = R.[callbacks = [() -> int {1}]]\nlet run = () {@println(@len(record.callbacks))}\nrun()}", null);
}

test "record callable array capture producer preserves field policies and independent loans" {
    const types = "let Inner = struct {callbacks: []() -> int, other: []int,}\nlet Outer = struct {inner: Inner,}\n";
    const prefix = types ++ "let main: () = {let record = Outer.[inner = Inner.[callbacks = [() -> int {1}], other = [2]]]\nlet run = () {loop callback in record.inner.callbacks[..] {@println(callback())}\n}\n";
    try testOwnerBorrowSource(prefix ++ "run()\nrun()}", null);
    try testOwnerBorrowSource(prefix ++ "let copy = @clone(run)\nrun()\nlet other = record.inner.other\n@println(other)\ncopy()}", null);
    try testOwnerBorrowSource(prefix ++ "let callbacks = record.inner.callbacks\nrun()}", .borrowed);
    try testOwnerBorrowSource(prefix ++ "run()\nlet moved = record\n@println(@len(moved.inner.callbacks))}", null);
    try testOwnerBorrowSource(prefix ++ "let moved = record\nrun()}", .borrowed);
}

test "record callable array capture producer consumes selected fields and retains clone restrictions" {
    const types = "let R = struct {callbacks: []() -> []int, other: []int,}\n";
    const prefix = types ++ "let main: () = {let data = [1]\nlet record = R.[callbacks = [() -> []int {data}], other = [2]]\nlet run = () {loop callback in record.callbacks {@println(callback())}\n}\n";
    try testOwnerBorrowSource(prefix ++ "let other = record.other\nrun()\n@println(other)}", null);
    try testOwnerBorrowSource(prefix ++ "run()\nrun()}", .use_after_move);
    try testOwnerBorrowSource(prefix ++ "@println(@len(record.callbacks))\nrun()}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(run)\n}", error.UnclonableClosure);
    const make = "let make: (items: []int) -> () -> uint = () -> uint {@len(items)}\nlet R = struct {callbacks: []() -> uint,}\n";
    try testOwnerBorrowSource(make ++ "let main: () = {let record = R.[callbacks = [make([1])]]\nlet run = () {@println(record.callbacks[0]())}\nrun()\nrun()}", null);
    try testProducerError(std.testing.allocator, make ++ "let main: () = {let record = R.[callbacks = [make([1])]]\nlet run = () {let copy = @clone(record)\n}\nrun()}", error.UnclonableClosure);
}

test "record callable field capture producer copies known fields without borrowing siblings" {
    const types = "let Inner = struct {callback: () -> int, other: []int,}\nlet Outer = struct {inner: Inner,}\n";
    const prefix = types ++ "let main: () = {let record = Outer.[inner = Inner.[callback = () -> int {1}, other = [2]]]\nlet run = () -> int {record.inner.callback()}\n";
    try testOwnerBorrowSource(prefix ++ "let copy = @clone(run)\nlet moved = record\n@println(run(), copy(), @len(moved.inner.other))}", null);
    try testOwnerBorrowSource(types ++ "let main: () -> () -> int = {let record = Outer.[inner = Inner.[callback = () -> int {1}, other = [2]]]\n() -> int {record.inner.callback()}}", null);
}

test "record callable field capture producer tracks reusable and one shot owning environments" {
    const make = "let make: (items: []int) -> () -> uint = () -> uint {@len(items)}\nlet R = struct {callback: () -> uint, other: []int,}\n";
    const prefix = make ++ "let main: () = {let record = R.[callback = make([1]), other = [2]]\nlet run = () -> uint {record.callback()}\n";
    try testOwnerBorrowSource(prefix ++ "let copy = @clone(run)\nlet other = record.other\n@println(run(), copy(), @len(other))}", null);
    try testOwnerBorrowSource(prefix ++ "let moved = record.callback\n@println(run())}", .borrowed);
    try testOwnerBorrowSource(prefix ++ "@println(run())\nlet moved = record.callback\n@println(moved())}", null);
    const owned = "let R = struct {callback: () -> []int, other: []int,}\nlet main: () = {let data = [1]\nlet record = R.[callback = () -> []int {data}, other = [2]]\nlet run = () -> []int {record.callback()}\n";
    try testOwnerBorrowSource(owned ++ "let other = record.other\n@println(run(), other)}", null);
    try testOwnerBorrowSource(owned ++ "@println(run(), run())}", .use_after_move);
    try testProducerError(std.testing.allocator, owned ++ "let copy = @clone(run)\n}", error.UnclonableClosure);
}

test "record callable field capture producer rejects borrowed and opaque field environments" {
    try testProducerError(std.testing.allocator, "let R = struct {callback: () -> uint,}\nlet main: () = {let items = [1]\nlet record = R.[callback = () -> uint {@len(items)}]\nlet run = () -> uint {record.callback()}\n@println(run())}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let R = struct {callback: () -> int,}\nlet main: (record: R) = {let run = () -> int {record.callback()}\n@println(run())}", error.UnresolvedOwnership);
}

test "record callable array capture producer keeps mutable cells and opaque forwarding conservative" {
    try testProducerError(std.testing.allocator, "let R = struct {callbacks: []() -> int,}\nlet main: () = {let mut record = R.[callbacks = [() -> int {1}]]\nlet run = () {loop callback in record.callbacks[..] {@println(callback())}\n}\nrun()}", error.UnresolvedOwnership);
    try testProducerError(std.testing.allocator, "let R = struct {callbacks: []() -> int,}\nlet inspect: (record: &R) = {@println(@len(record.callbacks))}\nlet main: () = {let record = R.[callbacks = [() -> int {1}]]\nlet run = () {inspect(&record)}\nrun()}", error.UnsupportedOwnershipOperation);
    try testProducerError(std.testing.allocator, "let R = struct {callbacks: []() -> []int,}\nlet main: () = {let data = [1]\nlet record = R.[callbacks = [() -> []int {data}]]\nlet run = () {@println(record.callbacks[0]())}\nrun()}", error.MoveFromIndex);
}

test "callable array flow producer joins conditional results and ignores terminal arms" {
    try testOwnerBorrowSource("let main: (flag: bool) = {let callbacks = if flag {[() -> int {1}]} else {[() -> int {2}]}\nloop callback in callbacks {@println(callback(), callback())}\n}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let callbacks = if flag {@panic(\"stop\")} else {[() -> int {2}]}\nloop callback in callbacks {@println(callback(), callback())}\n}", null);
    try testOwnerBorrowSource("let main: (flag: bool) = {let callbacks = if flag {[]} else {[() -> int {2}]}\nloop callback in callbacks {@println(callback())}\n}", null);
    const prefix = "let main: (flag: bool) = {let data = [1]\nlet callbacks = if flag {[() -> []int {data}]} else {[() -> []int {[2]}]}\n";
    try testOwnerBorrowSource(prefix ++ "loop callback in callbacks {@println(callback())}\n}", null);
    try testOwnerBorrowSource(prefix ++ "loop callback in callbacks {@println(callback(), callback())}\n}", .use_after_move);
    try testProducerError(std.testing.allocator, prefix ++ "let copy = @clone(callbacks)\n}", error.UnclonableClosure);
}

test "callable array flow producer preserves borrowed view origins through conditional results" {
    try testOwnerBorrowSource("let main: (flag: bool) = {let a = [() -> int {1}]\nlet b = [() -> int {2}]\nlet view = if flag {a[..]} else {b[..]}\nloop callback in view {@println(callback(), callback())}\nlet movedA = a\nlet movedB = b\n@println(@len(movedA), @len(movedB))}", null);
    const prefix = "let main: (flag: bool) = {let data = [1]\nlet a = [() -> []int {data}]\nlet b = [() -> []int {[2]}]\nlet view = if flag {a[..]} else {b[..]}\n";
    try testProducerError(std.testing.allocator, prefix ++ "loop callback in view {@println(callback())}\n}", error.MoveFromIndex);
    try testOwnerBorrowSource(prefix ++ "let moved = a\n@println(@len(view), @len(moved))}", .borrowed);
}

test "callable array flow producer joins loop breaks and exhaustion without nested break pollution" {
    const prefix = "let main: (flag: bool) = {let data = [1]\nlet callbacks = loop flag {break [() -> []int {data}]} else {[() -> []int {[2]}]}\n";
    try testOwnerBorrowSource(prefix ++ "loop callback in callbacks {@println(callback())}\n}", null);
    try testOwnerBorrowSource(prefix ++ "loop callback in callbacks {@println(callback(), callback())}\n}", .use_after_move);
    try testOwnerBorrowSource("let main: (flag: bool) = {let data = [1]\nlet callbacks = loop {if flag {break [() -> []int {[2]}]}\nbreak [() -> []int {data}]}\nloop callback in callbacks {@println(callback())}\n}", null);
    try testOwnerBorrowSource("let main: () = {let data = [1]\nlet callbacks = loop {let inner = loop {break [() -> []int {data}]}\nbreak [() -> []int {[2]}]}\nloop callback in callbacks {@println(callback(), callback())}\n}", null);
}

test "callable array flow producer does not resolve opaque or incompatible yielding paths" {
    try testProducerError(std.testing.allocator, "let main: (flag: bool, input: []() -> int) = {let callbacks = if flag {input} else {[() -> int {1}]}\nloop callback in callbacks {}\n}", error.UnresolvedOwnership);
    const helpers = "let once: (f: () -> []int) = {@println(f())}\nlet twice: (f: () -> []int) = {@println(f(), f())}\n";
    try testProducerError(std.testing.allocator, helpers ++ "let main: (flag: bool) = {let callbacks = if flag {[once]} else {[twice]}\nloop callback in callbacks {}\n}", error.UnresolvedOwnership);
}

fn testCallableArrayCaptureAllocation(allocator: std.mem.Allocator, owning: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callbacks = try t.ir.internType(.{ .array = .{ .child = t.callback } });
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const copied = try t.ir.addFunction("copied", t.callback, span);
    try t.ir.publishFunctionBody(copied, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const run = try t.ir.addFunction("run", signature, span);
    t.ir.functions.items[@backingInt(run)].is_closure = true;
    t.ir.functions.items[@backingInt(run)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = callbacks, .mutable = false }});
    if (owning) {
        try t.ir.publishFunctionBody(run, &.{
            .{ .ty = callbacks, .span = span, .op = .{ .capture_value = 0 } },
            .{ .ty = callbacks, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
            .{ .ty = callbacks, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
            .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
            .{ .ty = t.callback, .span = span, .op = .{ .array_index = .{ .array = @fromBackingInt(2), .index = @fromBackingInt(3) } } },
            .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(4) } },
            .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(5) } },
            .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(6), .args = &.{} } } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(7)}, .newline = true } } },
        }, @fromBackingInt(8));
    } else try t.ir.publishFunctionBody(run, &.{
        .{ .ty = callbacks, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
        .{ .ty = t.callback, .span = span, .op = .{ .array_index = .{ .array = @fromBackingInt(0), .index = @fromBackingInt(1) } } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(5)}, .newline = true } } },
    }, @fromBackingInt(6));
    const function = try t.ir.addFunction("main", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } },
        .{ .ty = t.callback, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(0)} } } },
        .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(1)} } },
        .{ .ty = signature, .span = span, .op = .{ .closure_init = .{ .function = run, .captures = &.{@fromBackingInt(3)} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(4), .args = &.{} } } },
    }, @fromBackingInt(5));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items, .closure_loans = produced.closure_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const values = @constCast(t.ir.getFunction(function).?.body.?.instructions[3].op.array_literal);
    values[0] = @fromBackingInt(2);
    defer values[0] = @fromBackingInt(1);
    try expectOwnerAssertionError(error.MoveFromIndex, t.ir.verify());
    try expectOwnerAssertionError(error.MoveFromIndex, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "callable array capture producer publication reverification and OOM" {
    for ([_]bool{ false, true }) |owning| {
        try testCallableArrayCaptureAllocation(std.testing.allocator, owning);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCallableArrayCaptureAllocation, .{owning});
    }
}

fn testRecordCallableArrayCaptureAllocation(allocator: std.mem.Allocator, direct: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callbacks = try t.ir.internType(.{ .array = .{ .child = t.callback } });
    const record = try t.ir.internType(.{ .record = .{ .identity = 60, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{.{ .name = "items", .ty = if (direct) t.callback else callbacks, .span = span }});
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const copied = try t.ir.addFunction("copied", t.callback, span);
    try t.ir.publishFunctionBody(copied, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const run = try t.ir.addFunction("run", signature, span);
    t.ir.functions.items[@backingInt(run)].is_closure = true;
    t.ir.functions.items[@backingInt(run)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = record, .mutable = false }});
    if (direct) {
        try t.ir.publishFunctionBody(run, &.{
            .{ .ty = record, .span = span, .op = .{ .capture_value = 0 } },
            .{ .ty = t.callback, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(0), .index = 0 } } },
            .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(1) } },
            .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(2) } },
            .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(3), .args = &.{} } } },
            .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(4)}, .newline = true } } },
        }, @fromBackingInt(5));
    } else try t.ir.publishFunctionBody(run, &.{
        .{ .ty = record, .span = span, .op = .{ .capture_value = 0 } },
        .{ .ty = callbacks, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(0), .index = 0 } } },
        .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
        .{ .ty = t.callback, .span = span, .op = .{ .array_index = .{ .array = @fromBackingInt(1), .index = @fromBackingInt(2) } } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } },
        .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(4) } },
        .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(5), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(6)}, .newline = true } } },
    }, @fromBackingInt(7));
    const function = try t.ir.addFunction("main", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } },
        .{ .ty = t.callback, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(0)} } } },
        .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(1)} } },
        .{ .ty = record, .span = span, .op = .{ .record_init = &.{@fromBackingInt(if (direct) 1 else 3)} } },
        .{ .ty = signature, .span = span, .op = .{ .closure_init = .{ .function = run, .captures = &.{@fromBackingInt(4)} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(5), .args = &.{} } } },
        .{ .ty = t.unit, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(5), .args = &.{} } } },
    }, @fromBackingInt(7));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = produced.reference_loans.items, .closure_loans = produced.closure_loans.items };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const body = t.ir.getFunction(function).?.body.?;
    const values = @constCast(if (direct) body.instructions[4].op.record_init else body.instructions[3].op.array_literal);
    values[0] = @fromBackingInt(2);
    defer values[0] = @fromBackingInt(1);
    const expected = if (direct) error.UseAfterMove else error.MoveFromIndex;
    try expectOwnerAssertionError(expected, t.ir.verify());
    try expectOwnerAssertionError(expected, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "record callable array capture producer publication reverification and OOM" {
    try testRecordCallableArrayCaptureAllocation(std.testing.allocator, false);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testRecordCallableArrayCaptureAllocation, .{false});
}

test "record callable field capture producer publication reverification and OOM" {
    try testRecordCallableArrayCaptureAllocation(std.testing.allocator, true);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testRecordCallableArrayCaptureAllocation, .{true});
}

fn testCallableArrayFlowAllocation(allocator: std.mem.Allocator, looping: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callbacks = try t.ir.internType(.{ .array = .{ .child = t.callback } });
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const copied = try t.ir.addFunction("copied", t.callback, span);
    try t.ir.publishFunctionBody(copied, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{t.boolean}, .result = t.unit } });
    const function = try t.ir.addFunction("main", signature, span);
    var code: [17]Ir.Instruction = undefined;
    code[0] = .{ .ty = t.boolean, .span = span, .op = .{ .parameter = 0 } };
    code[1] = .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } };
    code[2] = .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } };
    code[3] = .{ .ty = t.callback, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(1)} } } };
    const merge: usize = if (looping) 8 else 6;
    const right: usize = if (looping) 7 else 5;
    if (looping) {
        code[4] = .{ .ty = t.boolean, .span = span, .op = .{ .unary = .{ .op = .bool_not, .operand = @fromBackingInt(0) } } };
        code[5] = .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(2)} } };
        code[6] = .{ .ty = t.unit, .span = span, .op = .{ .loop_break = @fromBackingInt(5) } };
        code[7] = .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(2)} } };
        code[8] = .{ .ty = callbacks, .span = span, .op = .{ .loop = .{ .condition_start = 4, .body_start = 5, .condition = @fromBackingInt(4), .body = @fromBackingInt(6), .else_start = 7, .else_value = @fromBackingInt(7) } } };
    } else {
        code[4] = .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(2)} } };
        code[5] = .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(2)} } };
        code[6] = .{ .ty = callbacks, .span = span, .op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 4, .else_start = 5, .then_value = @fromBackingInt(4), .else_value = @fromBackingInt(5) } } };
    }
    code[merge + 1] = .{ .ty = callbacks, .span = span, .op = .{ .local_slot = @fromBackingInt(@intCast(merge)) } };
    code[merge + 2] = .{ .ty = callbacks, .span = span, .op = .{ .local_load = @fromBackingInt(@intCast(merge + 1)) } };
    code[merge + 3] = .{ .ty = integer, .span = span, .op = .{ .constant = zero } };
    code[merge + 4] = .{ .ty = t.callback, .span = span, .op = .{ .array_index = .{ .array = @fromBackingInt(@intCast(merge + 2)), .index = @fromBackingInt(@intCast(merge + 3)) } } };
    code[merge + 5] = .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(@intCast(merge + 4)) } };
    code[merge + 6] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(@intCast(merge + 5)) } };
    code[merge + 7] = .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(@intCast(merge + 6)), .args = &.{} } } };
    const result = [_]Ir.ValueId{@fromBackingInt(@intCast(merge + 7))};
    code[merge + 8] = .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &result, .newline = true } } };
    try t.ir.publishFunctionBody(function, code[0 .. merge + 9], @fromBackingInt(@intCast(merge + 8)));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const facts = produced.element_callables.get(produced.values[merge].?).?;
    try std.testing.expectEqual(Ownership.Transfer.copy, facts.known.transfer);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = &.{} };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const values = @constCast(t.ir.getFunction(function).?.body.?.instructions[right].op.array_literal);
    values[0] = @fromBackingInt(3);
    defer values[0] = @fromBackingInt(2);
    try expectOwnerAssertionError(error.MoveFromIndex, t.ir.verify());
    try expectOwnerAssertionError(error.MoveFromIndex, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "callable array flow producer publication reverification and OOM" {
    for ([_]bool{ false, true }) |looping| {
        try testCallableArrayFlowAllocation(std.testing.allocator, looping);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCallableArrayFlowAllocation, .{looping});
    }
}

fn testCallableElementAllocation(allocator: std.mem.Allocator, iterating: bool) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const callbacks = try t.ir.internType(.{ .array = .{ .child = t.callback } });
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const one = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 1 } });
    const copied = try t.ir.addFunction("copied", t.callback, span);
    try t.ir.publishFunctionBody(copied, &.{.{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } }}, @fromBackingInt(0));
    const owned = try t.ir.addFunction("owned", t.callback, span);
    t.ir.functions.items[@backingInt(owned)].is_closure = true;
    t.ir.functions.items[@backingInt(owned)].captures = try allocator.dupe(Ir.Capture, &.{.{ .ty = t.array, .mutable = false }});
    try t.ir.publishFunctionBody(owned, &.{.{ .ty = t.array, .span = span, .op = .{ .capture_value = 0 } }}, @fromBackingInt(0));
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("main", signature, span);
    var code: [26]Ir.Instruction = undefined;
    code[0] = .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } };
    code[1] = .{ .ty = t.callback, .span = span, .op = .{ .function_ref = copied } };
    code[2] = .{ .ty = t.callback, .span = span, .op = .{ .closure_init = .{ .function = owned, .captures = &.{@fromBackingInt(0)} } } };
    code[3] = .{ .ty = callbacks, .span = span, .op = .{ .array_literal = &.{@fromBackingInt(1)} } };
    code[4] = .{ .ty = callbacks, .span = span, .op = .{ .local_slot = @fromBackingInt(3) } };
    code[5] = .{ .ty = callbacks, .span = span, .op = .{ .local_load = @fromBackingInt(4) } };
    code[6] = .{ .ty = integer, .span = span, .op = .{ .constant = zero } };
    if (iterating) {
        code[7] = .{ .ty = t.unit, .span = span, .op = .{ .array_loan = .{ .array = @fromBackingInt(5), .mutable = false, .consuming = true } } };
        code[8] = .{ .ty = integer, .span = span, .op = .{ .iteration_len = @fromBackingInt(5) } };
        code[9] = .{ .ty = integer, .span = span, .op = .{ .local_slot = @fromBackingInt(6) } };
        code[10] = .{ .ty = t.unit, .span = span, .op = .{ .loan_use = @fromBackingInt(7) } };
        code[11] = .{ .ty = integer, .span = span, .op = .{ .local_load = @fromBackingInt(9) } };
        code[12] = .{ .ty = t.boolean, .span = span, .op = .{ .binary = .{ .op = .lt, .lhs = @fromBackingInt(11), .rhs = @fromBackingInt(8) } } };
        code[13] = .{ .ty = integer, .span = span, .op = .{ .local_load = @fromBackingInt(9) } };
        code[14] = .{ .ty = t.callback, .span = span, .op = .{ .array_index = .{ .array = @fromBackingInt(5), .index = @fromBackingInt(13) } } };
        code[15] = .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(14) }, .iteration_binding = true };
        code[16] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(15) } };
        code[17] = .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(16), .args = &.{} } } };
        code[18] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(15) } };
        code[19] = .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(18), .args = &.{} } } };
        code[20] = .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{ @fromBackingInt(17), @fromBackingInt(19) }, .newline = true } } };
        code[21] = .{ .ty = integer, .span = span, .op = .{ .local_load = @fromBackingInt(9) } };
        code[22] = .{ .ty = integer, .span = span, .op = .{ .constant = one } };
        code[23] = .{ .ty = integer, .span = span, .op = .{ .binary = .{ .op = .add, .lhs = @fromBackingInt(21), .rhs = @fromBackingInt(22) } } };
        code[24] = .{ .ty = t.unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(9), .value = @fromBackingInt(23) } } };
        code[25] = .{ .ty = t.unit, .span = span, .op = .{ .loop = .{ .condition_start = 10, .body_start = 13, .continuation_start = 21, .condition = @fromBackingInt(12), .body = @fromBackingInt(20), .continuation = @fromBackingInt(24) } } };
    } else {
        code[7] = .{ .ty = t.callback, .span = span, .op = .{ .array_index = .{ .array = @fromBackingInt(5), .index = @fromBackingInt(6) } } };
        code[8] = .{ .ty = t.callback, .span = span, .op = .{ .local_slot = @fromBackingInt(7) } };
        code[9] = .{ .ty = t.callback, .span = span, .op = .{ .local_load = @fromBackingInt(8) } };
        code[10] = .{ .ty = t.array, .span = span, .op = .{ .call = .{ .callee = @fromBackingInt(9), .args = &.{} } } };
        code[11] = .{ .ty = t.unit, .span = span, .op = .{ .print = .{ .args = &.{@fromBackingInt(10)}, .newline = true } } };
    }
    try t.ir.publishFunctionBody(function, code[0..if (iterating) 26 else 12], @fromBackingInt(if (iterating) 25 else 11));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    const selected = produced.values[if (iterating) 14 else 7].?;
    try std.testing.expectEqual(Ownership.Transfer.copy, produced.callables.get(selected).?.transfer);
    // Indexed callable facts force reverification even without caller flags.
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = &.{} };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const values = @constCast(t.ir.getFunction(function).?.body.?.instructions[3].op.array_literal);
    values[0] = @fromBackingInt(2);
    defer values[0] = @fromBackingInt(1);
    const expected = if (iterating) error.UseAfterMove else error.MoveFromIndex;
    try expectOwnerAssertionError(expected, t.ir.verify());
    try expectOwnerAssertionError(expected, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "callable element producer publication reverification and OOM" {
    for ([_]bool{ false, true }) |iterating| {
        try testCallableElementAllocation(std.testing.allocator, iterating);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCallableElementAllocation, .{iterating});
    }
}

test "owned iteration producer handles leading strings ranges and views in zips" {
    const take = "let take: (row: []int) = {@println(row)}\n";
    try testOwnerBorrowSource(take ++ "let main: () = {let rows = [[1], [2]]\nloop ch, row in \"é😀\", rows {@println(ch)\ntake(row)}\n}", null);
    try testOwnerBorrowSource(take ++ "let main: () = {let range = 4..=5\nlet rows = [[1], [2]]\nloop n, row in range, rows {@println(n)\ntake(row)}\n@println(range)}", null);
    try testOwnerBorrowSource("let main: () = {let rows = [[1], [2]]\nloop ch, row in \"é😀\", rows {@println(ch, row)}\n@println(rows)}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let labels = [1, 2]\nlet rows = [[3], [4]]\nloop label, row in labels[..], rows {@println(label, row)}\n@println(labels)}", null);
    try testOwnerBorrowSource("let main: () = {let rows = [[1], [2]]\nloop ch, n, row, i in \"é😀\", 4..6, rows, 0.. {@println(ch, n, row, i)}\n}", null);
    try testOwnerBorrowSource(take ++ "let main: () = {let rows = [[1], [2]]\nloop ch, row in \"é😀\", rows : take(row) {@println(ch, row)}\n}", null);
    try testOwnerBorrowSource(take ++ "let main: () = {let rows = [[1], [2]]\nloop ch, row in \"é😀\", rows : @println(row) {take(row)}\n}", .use_after_move);
    try testOwnerBorrowSource("let main: () = {let rows = [[1]]\nloop n, row in @as(u8, 255)..=255, rows {@println(n, row)}\n}", null);
    try testOwnerBorrowSource("let main: () = {let rows = [[1]]\nloop n, row in @as(i8, 127)..=127, rows {@println(n, row)}\n}", null);
    try testOwnerBorrowSource("let main: () = {let rows: [][]int = []\nloop n, row in 0..0, rows {@println(n, row)}\n@println(rows)}", .use_after_move);
}

fn testOwnedIterationAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const rows = try t.ir.internType(.{ .array = .{ .child = t.array } });
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const one = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 1 } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{rows}, .result = t.unit } });
    const function = try t.ir.addFunction("consume_rows", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = rows, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = rows, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = rows, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.unit, .span = span, .op = .{ .array_loan = .{ .array = @fromBackingInt(2), .mutable = false, .consuming = true } } },
        .{ .ty = integer, .span = span, .op = .{ .iteration_len = @fromBackingInt(2) } },
        .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
        .{ .ty = integer, .span = span, .op = .{ .local_slot = @fromBackingInt(5) } },
        .{ .ty = t.unit, .span = span, .op = .{ .loan_use = @fromBackingInt(3) } },
        .{ .ty = integer, .span = span, .op = .{ .local_load = @fromBackingInt(6) } },
        .{ .ty = t.boolean, .span = span, .op = .{ .binary = .{ .op = .lt, .lhs = @fromBackingInt(8), .rhs = @fromBackingInt(4) } } },
        .{ .ty = integer, .span = span, .op = .{ .local_load = @fromBackingInt(6) } },
        .{ .ty = t.array, .span = span, .op = .{ .array_index = .{ .array = @fromBackingInt(2), .index = @fromBackingInt(10) } } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(11) }, .iteration_binding = true },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(12) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(13) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        .{ .ty = integer, .span = span, .op = .{ .local_load = @fromBackingInt(6) } },
        .{ .ty = integer, .span = span, .op = .{ .constant = one } },
        .{ .ty = integer, .span = span, .op = .{ .binary = .{ .op = .add, .lhs = @fromBackingInt(16), .rhs = @fromBackingInt(17) } } },
        .{ .ty = t.unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(6), .value = @fromBackingInt(18) } } },
        .{ .ty = t.unit, .span = span, .op = .{ .loop = .{ .condition_start = 7, .body_start = 10, .continuation_start = 16, .condition = @fromBackingInt(9), .body = @fromBackingInt(15), .continuation = @fromBackingInt(19) } } },
    }, @fromBackingInt(20));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    try std.testing.expect(produced.owned_iteration);
    try std.testing.expectEqual(produced.values[11], produced.values[12]);
    try std.testing.expect(produced.values[14] != produced.values[12]);
    // Consuming metadata forces fresh coverage even without callback contracts.
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .reference_loans = &.{} };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const code = @constCast(t.ir.getFunction(function).?.body.?.instructions);
    const saved = code[15];
    const args = try allocator.dupe(Ir.ValueId, &.{@fromBackingInt(13)});
    defer allocator.free(args);
    code[15].op = .{ .print = .{ .args = args, .newline = true } };
    defer code[15] = saved;
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.verify());
    try expectOwnerAssertionError(error.UseAfterMove, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "owned iteration producer publication reverification and OOM" {
    try testOwnedIterationAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOwnedIterationAllocation, .{});
}

test "indexed ownership producer rejects transfers without leaving element holes" {
    const rows = "let main: () = {let rows = [[1], [2]]\n";
    for ([_][]const u8{
        "let row = rows[0]\n}",
        "let nested = [rows[0]]\n}",
        "let joined = rows[0] + [3]\n}",
        "let view = rows[..]\nlet row = view[0]\n}",
        "let row = rows[-1]\n}",
    }) |body| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ rows, body });
        defer std.testing.allocator.free(source);
        try testProducerError(std.testing.allocator, source, error.MoveFromIndex);
    }
    try testProducerError(std.testing.allocator, "let take: (row: []int) = {}\nlet main: () = {let rows = [[1]]\ntake(rows[0])}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, "let main: () = {let row = [[1]][0]\n}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, "let main: () = {let rows: [][]mut int = [[1]]\nlet mut target = [2]\ntarget += rows[0]}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, "let main: () = {let rows = [[1]]\nlet take = () -> []int {rows[0]}\n}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, "let main: () -> []int = {let rows = [[1]]\nreturn rows[0]}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, "let main: () -> []int = {let rows = [[1]]\nrows[0]}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, "let main: (flag: bool) -> []int = {let rows = [[1]]\nif flag {rows[0]} else {[2]}}", error.MoveFromIndex);
    try testProducerError(std.testing.allocator, "let main: () = {let rows: [][]mut int = [[1]]\nlet row: []int = rows[0]\n}", error.MoveFromIndex);
}

test "indexed ownership producer permits borrowed reads explicit clones and copyable elements" {
    try testOwnerBorrowSource("let main: () = {let rows = [[1], [2]]\n@println(rows[0], @len(rows[0]), @TypeOf(rows[0]))\nlet row = @clone(rows[0])\n@println(rows, row)}", null);
    try testOwnerBorrowSource("let main: () = {let rows = [[1], [2]]\nlet view = rows[..]\nlet row = @clone(view[0])\n@println(rows, view, row)}", null);
    try testOwnerBorrowSource("let main: () = {let rows = [[1]]\nlet p = &rows[0]\nlet row = @clone(p.*)\n@println(rows, row)}", null);
    try testOwnerBorrowSource("let take: (row: []int) = {@println(row)}\nlet main: () = {let rows = [[1]]\ntake(@clone(rows[0]))\n@println(rows)}", null);
    try testOwnerBorrowSource("let main: () = {let numbers = [1, 2]\nlet number = numbers[0]\nlet strings = [\"hi\"]\nlet text = strings[0]\n@println(numbers, number, strings, text)}", null);
    try testProducerError(std.testing.allocator, "let main: () = {let items = [1]\nlet rows = [[() -> []int {items}]]\nlet copy = @clone(rows[0])\n}", error.UnclonableClosure);
    const record = "let R = struct {values: []int, n: int,}\n";
    try testOwnerBorrowSource(record ++ "let main: () = {let rows = [R.[values = [1], n = 2]]\nlet number = rows[0].n\nlet values = @clone(rows[0].values)\n@println(rows, number, values)}", null);
    try testProducerError(std.testing.allocator, record ++ "let main: () = {let rows = [R.[values = [1], n = 2]]\nlet row = rows[0]\n}", error.MoveFromIndex);
}

fn testIndexedMoveAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .start = 0, .end = 0 };
    const rows = try t.ir.internType(.{ .array = .{ .child = t.array } });
    const integer = try t.ir.internType(.{ .integer = .{ .bits = Ir.native_pointer_bits, .signedness = .signed } });
    const zero = try t.ir.internConstant(.{ .ty = integer, .value = .{ .signed_integer = 0 } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{rows}, .result = t.array } });
    const function = try t.ir.addFunction("clone_index", signature, span);
    try t.ir.publishFunctionBody(function, &.{
        .{ .ty = rows, .span = span, .op = .{ .parameter = 0 } },
        .{ .ty = rows, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = rows, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = integer, .span = span, .op = .{ .constant = zero } },
        .{ .ty = t.array, .span = span, .op = .{ .array_index = .{ .array = @fromBackingInt(2), .index = @fromBackingInt(3) } } },
        .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(4) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(5) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(6) } },
    }, @fromBackingInt(7));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.initFunction(allocator, &t.ir, &ownership, function);
    defer produced.deinit();
    try std.testing.expectEqual(AccessProducer.ValueProjection.indexed, produced.projected.items[4]);
    try std.testing.expectEqual(AccessProducer.ValueProjection.none, produced.projected.items[5]);
    try std.testing.expect(produced.values[4] != produced.values[5]);
    const assertions: Ir.MoveAssertions = .{ .places = produced.places.items, .accesses = produced.accesses.items, .callback_contracts = true };
    try t.ir.setMoveAssertions(function, assertions);
    try t.ir.verify();
    const retained = t.ir.getFunction(function).?.move_assertions.?;
    const code = @constCast(t.ir.getFunction(function).?.body.?.instructions);
    code[6].op.local_slot = @fromBackingInt(4);
    defer code[6].op.local_slot = @fromBackingInt(5);
    try expectOwnerAssertionError(error.MoveFromIndex, t.ir.verify());
    try expectOwnerAssertionError(error.MoveFromIndex, t.ir.setMoveAssertions(function, assertions));
    try std.testing.expectEqual(retained.places.ptr, t.ir.getFunction(function).?.move_assertions.?.places.ptr);
}

test "indexed ownership producer publication reverification and OOM" {
    try testIndexedMoveAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIndexedMoveAllocation, .{});
}

test "projection ownership producer rejects indexed and union ownership transfers" {
    for ([_][]const u8{
        "let main: () = {let a = [[1]]\nlet b = a[0]\n}",
        "let R = struct {values: []int,}\nlet main: () = {let a = [R.[values = [1]]]\nlet b = a[0].values\n}",
        "let main: () -> []int = {let a = [[1]]\nloop {break a[0]}}",
    }) |source| try testProducerError(std.testing.allocator, source, error.MoveFromIndex);
    try testProducerError(std.testing.allocator, "let U = union {some: []int, none,}\nlet main: () = {let a: U = .some[[1]]\nmatch a {.some[items] => {let b = items\n}\n.none => {}}}", error.UnsupportedOwnershipOperation);
}

test "snapshot ownership producer rejects stale retained owners without poisoning fresh reads" {
    const prefix = "let R = struct {a: []int, n: int,}\nlet main: () = {let mut r = R.[a = [1], n = 2]\n";
    const cases = [_]struct { body: []const u8, conflict: bool }{
        .{ .body = "@println(r.a, {r = R.[a = [3], n = 4]\n\"end\"})", .conflict = true },
        .{ .body = "@println(r.n, {r = R.[a = [3], n = 4]\n\"end\"})", .conflict = false },
        .{ .body = "let a = @clone(r.a)\nr = R.[a = [3], n = 4]\n@println(a)", .conflict = false },
        .{ .body = "r = R.[a = [3], n = 4]\nr = R.[a = [5], n = 6]\n@println(r)", .conflict = false },
        .{ .body = "let mut other = R.[a = [3], n = 4]\n@println(r.a, {other.a = [5]\n\"end\"})", .conflict = false },
    };
    for (cases) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.body, "\n}" });
        defer std.testing.allocator.free(source);
        try testSource(std.testing.allocator, source, case.conflict);
    }
}

fn testSnapshotProducerAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    t.ir.source_len = 100;
    const span: Ir.Span = .{ .start = 0, .end = 10 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 40, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{ .{ .name = "a", .ty = t.array, .span = span }, .{ .name = "n", .ty = t.boolean, .span = span } });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    for ([_][]const u8{ "old", "fresh", "field", "scalar" }, 0..) |name, variant| {
        const function = try t.ir.addFunction(name, signature, span);
        var code = [_]Ir.Instruction{
            .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
            .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
            .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(1), @fromBackingInt(0) } } },
            .{ .ty = record, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
            .{ .ty = record, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
            .{ .ty = record, .span = span, .op = .{ .value_clone = @fromBackingInt(4) } },
            .{ .ty = t.unit, .span = span, .op = .{ .local_store = .{ .slot = @fromBackingInt(3), .value = @fromBackingInt(5) } } },
            .{ .ty = t.array, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(4), .index = 0 } } },
            .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(7) } },
            .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
        };
        if (variant == 1) {
            code[7].ty = record;
            code[7].op = .{ .local_load = @fromBackingInt(3) };
            code[8].op = .{ .field_read = .{ .base = @fromBackingInt(7), .index = 0 } };
        } else if (variant == 2) {
            code[6].op = .{ .field_store = .{ .slot = @fromBackingInt(3), .index = 1, .value = @fromBackingInt(0) } };
        } else if (variant == 3) {
            code[5].ty = t.boolean;
            code[5].op = .{ .field_read = .{ .base = @fromBackingInt(4), .index = 1 } };
            code[6].ty = record;
            code[6].op = .{ .value_clone = @fromBackingInt(4) };
            code[7].ty = t.unit;
            code[7].op = .{ .local_store = .{ .slot = @fromBackingInt(3), .value = @fromBackingInt(6) } };
            code[8].ty = t.unit;
            code[8].op = .{ .print = .{ .args = &.{@fromBackingInt(5)}, .newline = true } };
        }
        try t.ir.setFunctionBody(function, &code, @fromBackingInt(9));
        const body = t.ir.getFunction(function).?.body.?;
        var produced = try AccessProducer.init(allocator, &t.ir, &ownership, body);
        defer produced.deinit();
        const conflict = try check(allocator, &ownership, body, produced.places.items, produced.accesses.items);
        try std.testing.expectEqual(variant == 0 or variant == 2, conflict != null);
        if (conflict) |found| {
            try std.testing.expectEqual(produced.snapshots.items[4].?, found.place);
        } else try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items });
    }
    try t.ir.verify();
}

test "snapshot ownership producer verified retained loads replacement and allocation failures" {
    try testSnapshotProducerAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSnapshotProducerAllocation, .{});
}

fn testProjectionProducerAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    t.ir.source_len = 100;
    const span: Ir.Span = .{ .source = @fromBackingInt(0), .start = 0, .end = 10 };
    const record = try t.ir.internType(.{ .record = .{ .identity = 10, .fields = &.{} } });
    try t.ir.setRecordFields(record, &.{
        .{ .name = "values", .ty = t.array, .span = span },
        .{ .name = "flag", .ty = t.boolean, .span = span },
    });
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    const function = try t.ir.addFunction("read_fields", signature, span);
    const code = [_]Ir.Instruction{
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = record, .span = span, .op = .{ .record_init = &.{ @fromBackingInt(1), @fromBackingInt(0) } } },
        .{ .ty = record, .span = span, .op = .{ .local_slot = @fromBackingInt(2) } },
        .{ .ty = record, .span = span, .op = .{ .local_load = @fromBackingInt(3) } },
        .{ .ty = t.array, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(4), .index = 0 } } },
        .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(5) } },
        .{ .ty = t.boolean, .span = span, .op = .{ .field_read = .{ .base = @fromBackingInt(4), .index = 1 } } },
        .{ .ty = t.boolean, .span = span, .op = .{ .local_slot = @fromBackingInt(7) } },
        .{ .ty = t.unit, .span = span, .op = .{ .constant = t.unit_value } },
    };
    try t.ir.setFunctionBody(function, &code, @fromBackingInt(9));
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    var produced = try AccessProducer.init(allocator, &t.ir, &ownership, t.ir.getFunction(function).?.body.?);
    defer produced.deinit();
    try std.testing.expectEqual(produced.values[3].?, produced.places.items[produced.values[5].?].projection.?.parent);
    try std.testing.expectEqual(AccessProducer.ValueProjection.none, produced.projected.items[5]);
    try std.testing.expectEqual(AccessProducer.ValueProjection.none, produced.projected.items[6]);
    try std.testing.expectEqual(AccessProducer.ValueProjection.none, produced.projected.items[7]);
    try std.testing.expect(produced.values[3].? != produced.values[6].?);
    try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items });
    try t.ir.verify();
    const partial = try t.ir.addFunction("partial", signature, span);
    var moved_field = code;
    moved_field[6].op = .{ .local_slot = @fromBackingInt(5) };
    try t.ir.setFunctionBody(partial, &moved_field, @fromBackingInt(9));
    var transferred = try AccessProducer.init(allocator, &t.ir, &ownership, t.ir.getFunction(partial).?.body.?);
    defer transferred.deinit();
    try t.ir.setMoveAssertions(partial, .{ .places = transferred.places.items, .accesses = transferred.accesses.items });
    try t.ir.verify();
    // One retained record load can navigate siblings, but cannot later read the
    // whole snapshot after a field has transferred through that same SSA value.
    const whole = try t.ir.addFunction("whole_use", signature, span);
    moved_field[9].op = .{ .print = .{ .args = &.{@fromBackingInt(4)}, .newline = true } };
    try t.ir.setFunctionBody(whole, &moved_field, @fromBackingInt(9));
    const whole_body = t.ir.getFunction(whole).?.body.?;
    var whole_accesses = try AccessProducer.init(allocator, &t.ir, &ownership, whole_body);
    defer whole_accesses.deinit();
    const conflict = (try check(allocator, &ownership, whole_body, whole_accesses.places.items, whole_accesses.accesses.items)).?;
    try std.testing.expectEqual(whole_accesses.values[5].?, conflict.place);
}

test "projection ownership producer verified provenance clone and allocation failures" {
    try testProjectionProducerAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testProjectionProducerAllocation, .{});
}

fn testOwnedYieldAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.array } });
    t.ir.source_len = 100;
    const span: Ir.Span = .{ .source = @fromBackingInt(0), .start = 0, .end = 10 };
    const function = try t.ir.addFunction("empty_then", signature, span);
    const code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.boolean, .span = span, .op = .{ .constant = t.yes } },
        .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .branch = .{
            .condition = @fromBackingInt(2),
            .then_start = 3,
            .else_start = 3,
            .then_value = @fromBackingInt(0),
            .else_value = @fromBackingInt(3),
        } } },
    };
    try t.ir.setFunctionBody(function, &code, @fromBackingInt(4));
    const body = t.ir.getFunction(function).?.body.?;
    var produced = try AccessProducer.init(allocator, &t.ir, &t.ownership, body);
    defer produced.deinit();
    var selected = false;
    for (produced.accesses.items) |access| {
        if (access.place != produced.values[0].? or access.kind != .consume) continue;
        selected = true;
        try std.testing.expectEqual(@as(u32, 2), @backingInt(access.at));
        try std.testing.expectEqual(@as(?usize, 4), access.successor);
    }
    try std.testing.expect(selected);
    try std.testing.expectEqual(@as(?Conflict, null), try check(allocator, &t.ownership, body, produced.places.items, produced.accesses.items));
    try t.ir.setMoveAssertions(function, .{ .places = produced.places.items, .accesses = produced.accesses.items });
    try t.ir.verify();
    const ambiguous = try t.ir.addFunction("empty_both", signature, span);
    var empty = code[0..4].*;
    empty[3] = code[4];
    empty[3].op.branch.else_value = @fromBackingInt(1);
    try t.ir.setFunctionBody(ambiguous, &empty, @fromBackingInt(3));
    var unexpected = AccessProducer.init(allocator, &t.ir, &t.ownership, t.ir.getFunction(ambiguous).?.body.?) catch |err| switch (err) {
        error.UnsupportedOwnershipOperation => return,
        else => return err,
    };
    unexpected.deinit();
    return error.ExpectedUnsupportedOwnershipOperation;
}

test "CFG ownership producer outer yields empty arms and allocation failures" {
    try testOwnedYieldAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOwnedYieldAllocation, .{});
}

fn testCfgProducerAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const signature = try t.ir.internType(.{ .function = .{ .params = &.{}, .result = t.unit } });
    t.ir.source_len = 100;
    for ([_][]const u8{ "branch", "terminal", "loop", "restore" }, 0..) |name, variant| {
        const function = try t.ir.addFunction(name, signature, .{ .source = @fromBackingInt(0), .start = 0, .end = 10 });
        var code: [10]Ir.Instruction = undefined;
        for (&code, 0..) |*instruction, i| instruction.* = .{
            .ty = t.unit,
            .span = .{ .source = @fromBackingInt(0), .start = @intCast(i), .end = @intCast(i + 1) },
            .op = .{ .constant = t.unit_value },
        };
        code[0].ty = t.array;
        code[0].op = .{ .array_literal = &.{} };
        code[1].ty = t.array;
        code[1].op = .{ .local_slot = @fromBackingInt(0) };
        t.condition(&code[2]);
        code[3].ty = t.array;
        code[3].op = .{ .local_load = @fromBackingInt(1) };
        code[4].ty = t.array;
        code[4].op = .{ .local_slot = @fromBackingInt(3) };
        if (variant < 2) {
            code[7].op = .{ .branch = .{ .condition = @fromBackingInt(2), .then_start = 3, .else_start = 6, .then_value = @fromBackingInt(5), .else_value = @fromBackingInt(6) } };
            if (variant == 1) code[5].op = .{ .return_value = null };
        } else {
            code[7].op = .{ .loop = .{ .condition_start = 2, .body_start = 3, .condition = @fromBackingInt(2), .body = @fromBackingInt(6) } };
            if (variant == 3) {
                code[5].ty = t.array;
                code[5].op = .{ .array_literal = &.{} };
                code[6].op = .{ .local_store = .{ .slot = @fromBackingInt(1), .value = @fromBackingInt(5) } };
            }
        }
        code[8].ty = t.array;
        code[8].op = .{ .local_load = @fromBackingInt(1) };
        try t.ir.setFunctionBody(function, &code, @fromBackingInt(9));
        const body = t.ir.getFunction(function).?.body.?;
        var produced = try AccessProducer.init(allocator, &t.ir, &t.ownership, body);
        defer produced.deinit();
        const conflict = try check(allocator, &t.ownership, body, produced.places.items, produced.accesses.items);
        try std.testing.expectEqual(variant == 0 or variant == 2, conflict != null);
    }
}

test "CFG ownership producer verified IR and allocation failures" {
    try testCfgProducerAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCfgProducerAllocation, .{});
}

fn testLinearProducerAllocation(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span = t.place(false).span;
    const code = [_]Ir.Instruction{
        .{ .ty = t.array, .span = span, .op = .{ .array_literal = &.{} } },
        .{ .ty = t.array, .span = span, .op = .{ .local_slot = @fromBackingInt(0) } },
        .{ .ty = t.array, .span = span, .op = .{ .local_load = @fromBackingInt(1) } },
        .{ .ty = t.array, .span = span, .op = .{ .value_clone = @fromBackingInt(2) } },
    };
    const body: Ir.Body = .{ .instructions = &code, .result = @fromBackingInt(3) };
    var produced = try AccessProducer.init(allocator, &t.ir, &t.ownership, body);
    defer produced.deinit();
    try std.testing.expectEqual(produced.values[1], produced.values[2]);
    try std.testing.expect(produced.values[2].? != produced.values[3].?);
    try std.testing.expectEqual(@as(?Conflict, null), try check(allocator, &t.ownership, body, produced.places.items, produced.accesses.items));
    var unsupported = code;
    for ([_]Ir.Operation{
        .{ .capture_value = 0 },

        .{ .borrow_reserve = @fromBackingInt(1) },
    }) |operation| {
        unsupported[3].op = operation;
        var unexpected = AccessProducer.init(allocator, &t.ir, &t.ownership, .{ .instructions = &unsupported, .result = @fromBackingInt(3) }) catch |err| switch (err) {
            error.UnsupportedOwnershipOperation => continue,
            else => return err,
        };
        unexpected.deinit();
        return error.ExpectedUnsupportedOwnershipOperation;
    }
}

test "linear ownership producer allocation failures and unsupported coverage" {
    try testLinearProducerAllocation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testLinearProducerAllocation, .{});
}

const Tests = struct {
    ir: Ir,
    ownership: Ownership,
    unit: Ir.TypeId,
    boolean: Ir.TypeId,
    array: Ir.TypeId,
    callback: Ir.TypeId,
    unit_value: Ir.ConstId,
    yes: Ir.ConstId,

    fn init(allocator: std.mem.Allocator) !Tests {
        var ir = Ir.init(allocator);
        errdefer ir.deinit();
        const unit = try ir.internType(.void);
        const boolean = try ir.internType(.boolean);
        const array = try ir.internType(.{ .array = .{ .child = boolean } });
        const callback = try ir.internType(.{ .function = .{ .params = &.{}, .result = array } });
        const unit_value = try ir.internConstant(.{ .ty = unit, .value = .void });
        const yes = try ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } });
        return .{ .ir = ir, .ownership = try Ownership.init(allocator, &ir), .unit = unit, .boolean = boolean, .array = array, .callback = callback, .unit_value = unit_value, .yes = yes };
    }

    fn deinit(self: *Tests) void {
        self.ownership.deinit();
        self.ir.deinit();
    }

    fn instructions(self: Tests) [8]Ir.Instruction {
        var code: [8]Ir.Instruction = undefined;
        for (&code, 0..) |*instruction, i| instruction.* = .{
            .ty = self.unit,
            .span = .{ .source = @fromBackingInt(@intCast(i % 2)), .start = @intCast(i), .end = @intCast(i + 1) },
            .op = .{ .constant = self.unit_value },
        };
        return code;
    }

    fn condition(self: Tests, instruction: *Ir.Instruction) void {
        instruction.ty = self.boolean;
        instruction.op = .{ .constant = self.yes };
    }

    fn place(self: Tests, initialized: bool) Place {
        return .{ .ty = self.array, .initialized = initialized, .span = .{ .source = @fromBackingInt(3), .start = 100, .end = 101 } };
    }

    fn access(at: u32, kind: @FieldType(Access, "kind")) Access {
        return .{ .at = @fromBackingInt(at), .place = 0, .kind = kind };
    }

    fn expect(self: Tests, allocator: std.mem.Allocator, code: []const Ir.Instruction, place_: Place, accesses: []const Access, expected: ?struct { kind: @FieldType(Conflict, "kind"), at: usize, origin: ?usize = null }) !void {
        const conflict = try check(allocator, &self.ownership, .{ .instructions = code, .result = @fromBackingInt(@intCast(code.len - 1)) }, &.{place_}, accesses);
        if (expected) |want| {
            try std.testing.expect(conflict != null);
            try std.testing.expectEqual(want.kind, conflict.?.kind);
            try std.testing.expectEqual(code[want.at].span, conflict.?.access);
            try std.testing.expectEqual(if (want.origin) |o| code[o].span else place_.span, conflict.?.origin);
            try std.testing.expectEqual(@as(usize, 0), conflict.?.place);
        } else try std.testing.expectEqual(@as(?Conflict, null), conflict);
    }
};

fn testLinear(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const code = t.instructions();
    const access = Tests.access;
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(2, .read) }, .{ .kind = .use_after_move, .at = 2, .origin = 1 });
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(2, .consume) }, .{ .kind = .use_after_move, .at = 2, .origin = 1 });
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(2, .initialize), access(3, .read) }, null);
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .invalidate), access(2, .invalidate), access(3, .read) }, .{ .kind = .use_after_move, .at = 3, .origin = 2 });
    try t.expect(allocator, &code, t.place(false), &.{access(1, .read)}, .{ .kind = .uninitialized, .at = 1 });
    try t.expect(allocator, &code, t.place(false), &.{ access(1, .initialize), access(2, .consume) }, null);
    // Events at one instruction still retain source evaluation order.
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(1, .read) }, .{ .kind = .use_after_move, .at = 1, .origin = 1 });
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(1, .initialize), access(1, .read) }, null);
    var scalar = t.place(true);
    scalar.ty = t.boolean;
    try t.expect(allocator, &code, scalar, &.{ access(1, .consume), access(2, .consume), access(3, .read) }, null);
}

test "move flow reads transfers reinitialization copy values and evaluation order under OOM" {
    try testLinear(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testLinear, .{});
}

fn testPartialPlaces(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    const span: Ir.Span = .{ .source = @fromBackingInt(0), .start = 0, .end = 0 };
    const inner = try t.ir.internType(.{ .record = .{ .identity = 20, .fields = &.{} } });
    try t.ir.setRecordFields(inner, &.{ .{ .name = "a", .ty = t.array, .span = span }, .{ .name = "b", .ty = t.array, .span = span } });
    const outer = try t.ir.internType(.{ .record = .{ .identity = 21, .fields = &.{} } });
    try t.ir.setRecordFields(outer, &.{ .{ .name = "inner", .ty = inner, .span = span }, .{ .name = "other", .ty = t.array, .span = span } });
    var ownership = try Ownership.init(allocator, &t.ir);
    defer ownership.deinit();
    // Deliberately interleave an unrelated root and the nested descendants.
    const places = [_]Place{
        .{ .ty = outer, .span = span, .initialized = true },
        t.place(true),
        .{ .ty = inner, .span = span, .projection = .{ .parent = 0, .field = 0 } },
        .{ .ty = t.array, .span = span, .projection = .{ .parent = 0, .field = 1 } },
        .{ .ty = t.array, .span = span, .projection = .{ .parent = 2, .field = 0 } },
        .{ .ty = t.array, .span = span, .projection = .{ .parent = 2, .field = 1 } },
    };
    var code = t.instructions();
    const body: Ir.Body = .{ .instructions = &code, .result = @fromBackingInt(7) };
    const E = struct {
        fn event(at: u32, place: usize, kind: AccessKind) Access {
            return .{ .at = @fromBackingInt(at), .place = place, .kind = kind };
        }
    }.event;
    const cases = [_]struct { events: []const Access, missing: ?usize = null }{
        .{ .events = &.{ E(0, 4, .consume), E(1, 5, .read), E(2, 3, .read), E(3, 0, .address), E(4, 1, .read) } },
        .{ .events = &.{ E(0, 4, .consume), E(1, 0, .read) }, .missing = 4 },
        .{ .events = &.{ E(0, 4, .consume), E(1, 4, .consume) }, .missing = 4 },
        .{ .events = &.{ E(0, 4, .consume), E(1, 4, .initialize), E(2, 0, .read) } },
        .{ .events = &.{ E(0, 2, .consume), E(1, 4, .initialize) }, .missing = 2 },
        .{ .events = &.{ E(0, 4, .consume), E(1, 2, .initialize), E(2, 0, .read) } },
        .{ .events = &.{ E(0, 0, .consume), E(1, 3, .initialize) }, .missing = 0 },
        .{ .events = &.{ E(0, 0, .consume), E(1, 0, .initialize), E(2, 4, .read), E(3, 5, .read) } },
    };
    for (cases) |case| {
        const conflict = try check(allocator, &ownership, body, &places, case.events);
        if (case.missing) |missing| {
            try std.testing.expectEqual(missing, conflict.?.place);
            try std.testing.expectEqual(ConflictKind.use_after_move, conflict.?.kind);
            try std.testing.expectEqual(code[0].span, conflict.?.origin);
        } else try std.testing.expectEqual(@as(?Conflict, null), conflict);
    }
    t.condition(&code[0]);
    code[5].op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 1, .else_start = 3, .then_value = @fromBackingInt(2), .else_value = @fromBackingInt(4) } };
    const branches = [_]Access{ E(1, 4, .consume), E(3, 3, .consume), E(6, 4, .initialize), E(7, 0, .read) };
    try std.testing.expectEqual(@as(usize, 3), (try check(allocator, &ownership, body, &places, &branches)).?.place);
    var restored = branches;
    restored[3] = E(7, 3, .initialize);
    try std.testing.expectEqual(@as(?Conflict, null), try check(allocator, &ownership, body, &places, &restored));
    code = t.instructions();
    t.condition(&code[1]);
    code[6].op = .{ .loop = .{ .condition_start = 1, .body_start = 2, .continuation_start = 4, .condition = @fromBackingInt(1), .body = @fromBackingInt(3), .continuation = @fromBackingInt(4), .else_start = 5, .else_value = @fromBackingInt(5) } };
    const loop = [_]Access{ E(2, 4, .consume), E(4, 4, .initialize), E(7, 0, .read) };
    try std.testing.expectEqual(@as(?Conflict, null), try check(allocator, &ownership, body, &places, &loop));
    code[3].op = .{ .loop_break = null };
    try std.testing.expectEqual(@as(usize, 4), (try check(allocator, &ownership, body, &places, &loop)).?.place);
}

test "move flow partial places preserve siblings restore subtrees and follow CFG under OOM" {
    try testPartialPlaces(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testPartialPlaces, .{});
}

test "move flow rejects noncanonical projection forests" {
    var t = try Tests.init(std.testing.allocator);
    defer t.deinit();
    const code = t.instructions();
    var places = [_]Place{ t.place(true), t.place(false), t.place(false) };
    places[1].projection = .{ .parent = 0, .field = 0 };
    places[2].projection = .{ .parent = 0, .field = 0 };
    const body: Ir.Body = .{ .instructions = &code, .result = @fromBackingInt(7) };
    try std.testing.expectError(error.InvalidOwnershipAccess, check(std.testing.allocator, &t.ownership, body, &places, &.{}));
    places[2].projection.?.parent = 2;
    try std.testing.expectError(error.InvalidOwnershipAccess, check(std.testing.allocator, &t.ownership, body, &places, &.{}));
    places[2].projection = .{ .parent = 1, .field = 0 };
    places[1].projection.?.parent = 2;
    try std.testing.expectError(error.InvalidOwnershipAccess, check(std.testing.allocator, &t.ownership, body, &places, &.{}));
    places[1].projection.?.parent = 0;
    places[1].initialized = true;
    try std.testing.expectError(error.InvalidOwnershipAccess, check(std.testing.allocator, &t.ownership, body, &places, &.{}));
}

fn testEdgeAccesses(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    var code = t.instructions();
    t.condition(&code[0]);
    code[5].op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 1, .else_start = 3, .then_value = @fromBackingInt(2), .else_value = @fromBackingInt(4) } };
    const moved_then: Access = .{ .at = @fromBackingInt(0), .place = 0, .kind = .consume, .successor = 1 };
    try t.expect(allocator, &code, t.place(true), &.{ moved_then, Tests.access(3, .read) }, null);
    try t.expect(allocator, &code, t.place(true), &.{ moved_then, Tests.access(6, .read) }, .{ .kind = .use_after_move, .at = 6, .origin = 0 });
    var initialized_then = moved_then;
    initialized_then.kind = .initialize;
    var initialized_else = initialized_then;
    initialized_else.successor = 3;
    try t.expect(allocator, &code, t.place(false), &.{ initialized_then, Tests.access(6, .read) }, .{ .kind = .uninitialized, .at = 6 });
    try t.expect(allocator, &code, t.place(false), &.{ initialized_then, initialized_else, Tests.access(6, .read) }, null);
    // Edge phases execute after all ordinary events, irrespective of table order.
    var read_then = moved_then;
    read_then.kind = .read;
    try t.expect(allocator, &code, t.place(true), &.{ read_then, Tests.access(0, .consume) }, .{ .kind = .use_after_move, .at = 0, .origin = 0 });
}

test "move flow edge events preserve path selection phase order and initialization under OOM" {
    try testEdgeAccesses(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testEdgeAccesses, .{});
}

test "move flow rejects nonexistent exit and out of range edge events" {
    var t = try Tests.init(std.testing.allocator);
    defer t.deinit();
    const code = t.instructions();
    for ([_]usize{ 3, code.len, code.len + 1 }) |successor| {
        const events = [_]Access{.{ .at = @fromBackingInt(0), .place = 0, .kind = .consume, .successor = successor }};
        try std.testing.expectError(error.InvalidOwnershipAccess, check(std.testing.allocator, &t.ownership, .{ .instructions = &code, .result = @fromBackingInt(7) }, &.{t.place(true)}, &events));
    }
}

fn testBranches(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    var code = t.instructions();
    t.condition(&code[0]);
    code[5].op = .{ .branch = .{ .condition = @fromBackingInt(0), .then_start = 1, .else_start = 3, .then_value = @fromBackingInt(2), .else_value = @fromBackingInt(4) } };
    const access = Tests.access;
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(3, .read) }, null);
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(3, .read), access(6, .read) }, .{ .kind = .use_after_move, .at = 6, .origin = 1 });
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(2, .initialize), access(6, .read) }, null);
    try t.expect(allocator, &code, t.place(false), &.{ access(1, .initialize), access(6, .read) }, .{ .kind = .uninitialized, .at = 6 });
    try t.expect(allocator, &code, t.place(false), &.{ access(1, .initialize), access(3, .initialize), access(6, .read) }, null);
    // The moved value on a terminal sibling does not poison continuing flow.
    code[2].op = .{ .return_value = null };
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(6, .read) }, null);
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(3, .consume), access(6, .read) }, .{ .kind = .use_after_move, .at = 6, .origin = 3 });
    // Short-circuit RHS execution is conditional as well.
    code = t.instructions();
    t.condition(&code[0]);
    code[3].op = .{ .short_circuit = .{ .kind = .@"and", .lhs = @fromBackingInt(0), .rhs_start = 1, .rhs = @fromBackingInt(2) } };
    try t.expect(allocator, &code, t.place(true), &.{ access(1, .consume), access(4, .read) }, .{ .kind = .use_after_move, .at = 4, .origin = 1 });
}

test "move flow branches short circuits terminal siblings and definite initialization under OOM" {
    try testBranches(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testBranches, .{});
}

fn testLoops(allocator: std.mem.Allocator) !void {
    var t = try Tests.init(allocator);
    defer t.deinit();
    var code = t.instructions();
    t.condition(&code[1]);
    code[6].op = .{ .loop = .{ .condition_start = 1, .body_start = 2, .continuation_start = 4, .condition = @fromBackingInt(1), .body = @fromBackingInt(3), .continuation = @fromBackingInt(4), .else_start = 5, .else_value = @fromBackingInt(5) } };
    const access = Tests.access;
    try t.expect(allocator, &code, t.place(true), &.{access(2, .consume)}, .{ .kind = .use_after_move, .at = 2, .origin = 2 });
    try t.expect(allocator, &code, t.place(true), &.{ access(2, .consume), access(4, .initialize), access(7, .read) }, null);
    try t.expect(allocator, &code, t.place(false), &.{ access(2, .initialize), access(3, .consume) }, null);
    // Zero iterations do not initialize an owner declared only in the body.
    try t.expect(allocator, &code, t.place(false), &.{ access(2, .initialize), access(7, .read) }, .{ .kind = .uninitialized, .at = 7 });
    code[3].op = .loop_continue;
    try t.expect(allocator, &code, t.place(true), &.{ access(2, .consume), access(4, .initialize), access(7, .read) }, null);
    // Break skips the restoring continuation, unlike continue.
    code[3].op = .{ .loop_break = null };
    try t.expect(allocator, &code, t.place(true), &.{ access(2, .consume), access(4, .initialize), access(7, .read) }, .{ .kind = .use_after_move, .at = 7, .origin = 2 });
}

test "move flow loop backedges fresh declarations zero trips break and continue under OOM" {
    try testLoops(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testLoops, .{});
}

test "move flow tracks independent owners and transfer destination initialization" {
    var t = try Tests.init(std.testing.allocator);
    defer t.deinit();
    const code = t.instructions();
    const body: Ir.Body = .{ .instructions = &code, .result = @fromBackingInt(7) };
    var destination = t.place(false);
    destination.span = .{ .source = @fromBackingInt(4), .start = 200, .end = 201 };
    const places = [_]Place{ t.place(true), destination };
    const transferred = [_]Access{
        .{ .at = @fromBackingInt(1), .place = 0, .kind = .consume },
        .{ .at = @fromBackingInt(1), .place = 1, .kind = .initialize },
        .{ .at = @fromBackingInt(2), .place = 1, .kind = .read },
        .{ .at = @fromBackingInt(3), .place = 0, .kind = .read },
    };
    try std.testing.expectEqual(@as(?Conflict, null), try check(std.testing.allocator, &t.ownership, body, &places, transferred[0..3]));
    const conflict = (try check(std.testing.allocator, &t.ownership, body, &places, &transferred)).?;
    try std.testing.expectEqual(@as(usize, 0), conflict.place);
    try std.testing.expectEqual(code[1].span, conflict.origin);
    try std.testing.expectEqual(code[3].span, conflict.access);
    const cloned = [_]Access{
        .{ .at = @fromBackingInt(1), .place = 0, .kind = .read },
        .{ .at = @fromBackingInt(1), .place = 1, .kind = .initialize },
        .{ .at = @fromBackingInt(2), .place = 1, .kind = .consume },
        .{ .at = @fromBackingInt(3), .place = 0, .kind = .read },
    };
    try std.testing.expectEqual(@as(?Conflict, null), try check(std.testing.allocator, &t.ownership, body, &places, &cloned));
}

test "move flow ignores dead uses after panic and noreturn calls" {
    var t = try Tests.init(std.testing.allocator);
    defer t.deinit();
    var code = t.instructions();
    const access = Tests.access;
    code[2].op = .{ .panic = @fromBackingInt(0) };
    try t.expect(std.testing.allocator, &code, t.place(true), &.{ access(1, .consume), access(3, .read) }, null);
    code[2].op = .{ .call = .{ .callee = @fromBackingInt(0), .args = &.{}, .noreturn = true } };
    try t.expect(std.testing.allocator, &code, t.place(true), &.{ access(1, .consume), access(3, .read) }, null);
}

test "move flow requires resolved callable ownership and rejects invalid access metadata" {
    var t = try Tests.init(std.testing.allocator);
    defer t.deinit();
    const code = t.instructions();
    const body: Ir.Body = .{ .instructions = &code, .result = @fromBackingInt(7) };
    const access = Tests.access;
    var callable = t.place(true);
    callable.ty = t.callback;
    try std.testing.expectError(error.UnresolvedOwnership, check(std.testing.allocator, &t.ownership, body, &.{callable}, &.{access(1, .consume)}));
    callable.resolved = .move;
    try t.expect(std.testing.allocator, &code, callable, &.{ access(1, .consume), access(2, .consume) }, .{ .kind = .use_after_move, .at = 2, .origin = 1 });
    callable.resolved = .copy;
    try t.expect(std.testing.allocator, &code, callable, &.{ access(1, .consume), access(2, .consume) }, null);
    var forged = t.place(true);
    forged.resolved = .copy;
    try std.testing.expectError(error.InvalidOwnershipAccess, check(std.testing.allocator, &t.ownership, body, &.{forged}, &.{}));
    forged = t.place(true);
    forged.ty = @fromBackingInt(9999);
    try std.testing.expectError(error.UnresolvedOwnership, check(std.testing.allocator, &t.ownership, body, &.{forged}, &.{}));
    const place = t.place(true);
    try std.testing.expectError(error.InvalidOwnershipAccess, check(std.testing.allocator, &t.ownership, body, &.{place}, &.{access(8, .read)}));
    try std.testing.expectError(error.InvalidOwnershipAccess, check(std.testing.allocator, &t.ownership, body, &.{place}, &.{ access(2, .read), access(1, .read) }));
    var wrong = access(1, .read);
    wrong.place = 1;
    try std.testing.expectError(error.InvalidOwnershipAccess, check(std.testing.allocator, &t.ownership, body, &.{place}, &.{wrong}));
}
