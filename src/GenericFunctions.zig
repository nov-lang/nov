const std = @import("std");
const Ast = @import("Ast.zig");
const Module = @import("Module.zig");
const Ir = @import("Ir.zig");
const Compilation = @import("Compilation.zig");
const TypeResolver = @import("TypeResolver.zig");
const Lowering = @import("Lowering.zig");
const Sema = @import("Sema.zig");
const TestAllocations = @import("TestAllocations.zig");
const BodyChecker = @import("BodyChecker.zig");
const primitives = @import("primitives.zig");

pub const max_terms = 8192;
pub const max_depth = 128;
pub const max_specialization_depth = 64;
pub const max_specializations = 1024;
/// Frozen globals carry declaration identity; a null identity always denotes a lexical value.
pub const ValueBinding = struct { name: []const u8, ty: Ir.TypeId, global: ?Module.DeclId = null, mutable: bool = false, template: ?Ref = null };
pub const Capture = struct { name: []const u8, ty: Ir.TypeId, template: ?Ref = null, mutable: bool = false };
pub const LocalTemplate = struct {
    proto: Ast.Node.Index,
    body: Ast.Node.Index,
    outer_bindings: []const Module.TypeBinding = &.{},
    captures: []const Capture = &.{},
    outer_variables: []const Variable = &.{},
    lexical_locals: []const Local = &.{},
    container: ?Module.DeclId = null,
    concrete_type: ?u32 = null,
};
pub const Ref = struct {
    module: *Module,
    id: Module.DeclId = @fromBackingInt(0),
    container_type: ?Ir.TypeId = null,
    local: ?*const LocalTemplate = null,
    // Borrowed semantic entries for exact established globals. Solver queries
    // only read them; they never request types or demand declarations.
    analysis: ?*const Sema = null,
    types: []const ?Ir.TypeId = &.{},

    pub fn function(self: Ref) struct { proto_node: Ast.Node.Index, body: Ast.Node.Index } {
        if (self.local) |local| return .{ .proto_node = local.proto, .body = local.body };
        const f = self.module.source.ast.declFunction(self.module.getDeclaration(self.id).?.node).?;
        return .{ .proto_node = f.proto_node, .body = f.body };
    }

    pub fn span(self: Ref) Module.Span {
        if (self.local) |local| return self.module.tokenSpan(self.module.source.ast.firstToken(local.proto));
        return self.module.getDeclaration(self.id).?.name_span;
    }

    fn isNoreturn(self: Ref) bool {
        return self.local == null and self.module.getDeclaration(self.id).?.noreturn;
    }
};

fn staticReference(module: *Module, node: Ast.Node.Index) ?Ref {
    const ast = &module.source.ast;
    if (ast.nodes.items(.tag)[node] != .field_access) return null;
    const data = ast.nodes.items(.data)[node];
    const name = ast.tokenSlice(data.rhs);
    var base: Ref = if (module.compilation) |comp| blk: {
        const ref = comp.reference(module, data.lhs) orelse return null;
        break :blk .{ .module = comp.getModule(ref.source).?, .id = ref.local };
    } else blk: {
        if (ast.nodes.items(.tag)[data.lhs] != .identifier) return null;
        break :blk .{ .module = module, .id = module.lookup(ast.tokenSlice(ast.firstToken(data.lhs))) orelse return null };
    };
    for (0..max_depth) |_| {
        const decl = base.module.getDeclaration(base.id).?;
        if (decl.is_record) {
            if (decl.is_generic) return null;
            const id = base.module.lookupMethod(base.id, name) orelse return null;
            const method = base.module.getDeclaration(id).?;
            if (base.module != module and !method.public) return null;
            return .{ .module = base.module, .id = id };
        }
        const full = base.module.source.ast.decl(decl.node).ast;
        if (full.is_mutable or full.type_node != 0 or full.init_node == 0) return null;
        if (module.compilation) |comp| {
            const ref = comp.reference(base.module, full.init_node) orelse return null;
            base = .{ .module = comp.getModule(ref.source).?, .id = ref.local };
        } else {
            const owner_ast = &base.module.source.ast;
            if (owner_ast.nodes.items(.tag)[full.init_node] != .identifier) return null;
            base.id = base.module.lookup(owner_ast.tokenSlice(owner_ast.firstToken(full.init_node))) orelse return null;
        }
    }
    return null;
}

/// Follow immutable aliases in their defining scopes, not the caller's scope.
pub fn target(module: *Module, node: Ast.Node.Index) ?Ref {
    return targetWith(module, node, true);
}

fn targetWith(module: *Module, node: Ast.Node.Index, generic_only: bool) ?Ref {
    var owner = module;
    var current = node;
    for (0..max_depth) |_| {
        const ast = &owner.source.ast;
        const ref: Ref = if (owner.compilation) |comp| blk: {
            const r = comp.reference(owner, current) orelse break :blk (staticReference(owner, current) orelse return null);
            break :blk .{ .module = comp.getModule(r.source).?, .id = r.local };
        } else blk: {
            if (ast.nodes.items(.tag)[current] == .field_access) break :blk staticReference(owner, current) orelse return null;
            if (ast.nodes.items(.tag)[current] != .identifier) return null;
            break :blk .{ .module = owner, .id = owner.lookup(ast.tokenSlice(ast.firstToken(current))) orelse return null };
        };
        const declaration = ref.module.getDeclaration(ref.id).?;
        if (ref.module.source.ast.decl(declaration.node).ast.is_mutable) return null;
        if ((declaration.is_generic_function or (!generic_only and !declaration.is_generic and !declaration.is_type_alias)) and ref.module.source.ast.declFunction(declaration.node) != null) return ref;
        const full = ref.module.source.ast.decl(declaration.node).ast;
        if (full.is_mutable or full.type_node != 0 or full.init_node == 0) return null;
        owner = ref.module;
        current = full.init_node;
    }
    return null;
}

pub const Argument = struct {
    ty: ?Ir.TypeId,
    span: Module.Span,
    template: ?Ref = null,
    terminal: bool = false,
    // A fallback candidate, not an exact constraint. Structural defaults fill
    // only unresolved leaves after other arguments, expected result, and body.
    default_type: ?Ir.TypeId = null,
};
const Term = struct {
    span: Module.Span,
    exact: bool = false,
    value: union(enum) {
        unknown,
        never,
        link: *Term,
        known: Ir.TypeId,
        array: struct { child: *Term, mutable: bool = false },
        array_view: *Term,
        range: *Term,
        reference: struct { child: *Term, mutable: bool },
        function: Function,
        nominal: Nominal,
        structural: Structural,
    },
};
const Structural = struct { names: []const []const u8, fields: []const *Term, positional: bool };
const Nominal = struct { module: *Module, id: Module.DeclId, args: []const *Term };
const Function = struct { params: []const *Term, result: *Term };
const Variable = struct { name: []const u8, term: *Term };
const Local = struct { name: []const u8, term: *Term, template: ?Ref = null, mutable: bool = false, global: ?Module.DeclId = null };
const Loop = struct { result: *Term, has_break: bool = false, has_continue: bool = false, allows_value: bool, contextual: bool = false };
const Frame = struct {
    ref: Ref,
    variables: []const Variable,
    locals: std.ArrayList(Local) = .empty,

    result: *Term,
    container: ?Nominal = null,
    loop: ?*Loop = null,
    returns_value: bool = false,
};

/// Generates only type constraints. It never evaluates arguments, checks a body
/// speculatively, captures a value, or emits IR instructions.
pub fn infer(caller: *Module, ir: *Ir, ref: Ref, arguments: []const Argument, expected: ?Argument, call_span: Module.Span) Ir.BuildError!?[]const Module.TypeBinding {
    return inferInner(caller, ir, ref, arguments, expected, call_span) catch |err| switch (err) {
        error.TooManyEntries => null,
        else => return err,
    };
}

fn inferInner(caller: *Module, ir: *Ir, ref: Ref, arguments: []const Argument, expected: ?Argument, call_span: Module.Span) Ir.BuildError!?[]const Module.TypeBinding {
    var arena = std.heap.ArenaAllocator.init(caller.allocator);
    defer arena.deinit();
    var solver: Solver = .{ .allocator = arena.allocator(), .caller = caller, .ir = ir, .call_span = call_span, .analysis = ref.analysis, .types = ref.types };
    const frame = (try solver.constrain(ref, arguments, expected)) orelse return null;
    try solver.applyDefaults();
    if (solver.failed) return null;
    for (frame.variables) |variable| {
        if (!Solver.resolved(variable.term, 0)) {
            try solver.fail(if (solver.unsupported != null) .generic_function_inference_unsupported else .generic_function_ambiguous, solver.unsupported orelse call_span, variable.term.span);
            return null;
        }
    }
    const bindings = try caller.allocator.alloc(Module.TypeBinding, frame.variables.len);
    var transferred = false;
    defer if (!transferred) caller.allocator.free(bindings);
    for (frame.variables, bindings) |variable, *binding| {
        const ty = (try solver.materialize(variable.term, 0)) orelse {
            if (!solver.failed) try caller.diagnostics.append(caller.allocator, .{ .tag = .generic_function_ambiguous, .span = call_span, .related = variable.term.span });
            return null;
        };
        binding.* = .{ .name = variable.name, .ty = ty };
    }
    transferred = true;
    return bindings;
}

/// Infer a closure's entire concrete function type without emitting code or
/// capturing values. The descriptor borrows the caller's lexical captures and
/// bindings; the returned canonical type remains valid after this query.
pub fn inferClosure(caller: *Module, ir: *Ir, ref: Ref, expected: ?Ir.TypeId, span: Module.Span) Ir.BuildError!?Ir.TypeId {
    return inferClosureInner(caller, ir, ref, expected, span, false) catch |err| switch (err) {
        error.TooManyEntries => null,
        else => return err,
    };
}

pub fn queryFunction(caller: *Module, ir: *Ir, ref: Ref, span: Module.Span) Ir.BuildError!?Ir.TypeId {
    return inferClosureInner(caller, ir, ref, null, span, true) catch |err| switch (err) {
        error.TooManyEntries => null,
        else => return err,
    };
}

fn inferClosureInner(caller: *Module, ir: *Ir, ref: Ref, expected: ?Ir.TypeId, span: Module.Span, querying: bool) Ir.BuildError!?Ir.TypeId {
    var arena = std.heap.ArenaAllocator.init(caller.allocator);
    defer arena.deinit();
    var solver: Solver = .{ .allocator = arena.allocator(), .caller = caller, .ir = ir, .call_span = span, .analysis = ref.analysis, .types = ref.types };
    solver.readonly_layouts = true;
    solver.querying = querying;
    const container = try solver.referenceContainer(ref);
    const instance = (try solver.signature(ref, container, 0)) orelse return null;
    const signature = try solver.term(.{ .function = instance.function }, ref.span());
    if (expected) |ty| try solver.unify(signature, try solver.fromType(ty, span, 0), span, 0);
    var frame = instance.frame;
    try solver.body(&frame, 0);
    try solver.finishBodies();
    if (solver.failed) return null;
    try solver.applyDefaults();
    if (solver.failed) return null;
    if (!Solver.resolved(signature, 0)) {
        try solver.fail(if (solver.unsupported != null) .generic_function_inference_unsupported else .generic_function_ambiguous, solver.unsupported orelse span, ref.span());
        return null;
    }
    const ty = try solver.materialize(signature, 0);
    if (ty == null and !solver.failed) try solver.fail(.generic_function_ambiguous, span, ref.span());
    return ty;
}

/// Infer a concrete closure callee from all arguments and its expected result
/// together, without publishing a runtime generic specialization.
pub fn inferClosureCall(caller: *Module, ir: *Ir, ref: Ref, arguments: []const Argument, expected: ?Argument, span: Module.Span) Ir.BuildError!?Ir.TypeId {
    return inferClosureCallInner(caller, ir, ref, arguments, expected, span) catch |err| switch (err) {
        error.TooManyEntries => null,
        else => return err,
    };
}

fn inferClosureCallInner(caller: *Module, ir: *Ir, ref: Ref, arguments: []const Argument, expected: ?Argument, span: Module.Span) Ir.BuildError!?Ir.TypeId {
    var arena = std.heap.ArenaAllocator.init(caller.allocator);
    defer arena.deinit();
    var solver: Solver = .{ .allocator = arena.allocator(), .caller = caller, .ir = ir, .call_span = span, .analysis = ref.analysis, .types = ref.types, .readonly_layouts = true };
    const frame = (try solver.constrain(ref, arguments, expected)) orelse return null;
    try solver.applyDefaults();
    if (solver.failed) return null;
    const signature = try solver.term(.{ .function = .{ .params = solver.parameters, .result = frame.result } }, ref.span());
    if (!Solver.resolved(signature, 0)) {
        try solver.fail(if (solver.unsupported != null) .generic_function_inference_unsupported else .generic_function_ambiguous, solver.unsupported orelse span, ref.span());
        return null;
    }
    const ty = try solver.materialize(signature, 0);
    if (ty == null and !solver.failed) try solver.fail(.generic_function_ambiguous, span, ref.span());
    return ty;
}

/// A call with a terminal operand never demands its callee. Resolve only the
/// reachable parameter contexts; unbound variables need no specialization.
/// The caller owns the returned slice, which retains the full signature arity.
pub fn terminalParameters(caller: *Module, ir: *Ir, ref: Ref, arguments: []const Argument, call_span: Module.Span) Ir.BuildError!?[]?Ir.TypeId {
    var arena = std.heap.ArenaAllocator.init(caller.allocator);
    defer arena.deinit();
    var solver: Solver = .{ .allocator = arena.allocator(), .caller = caller, .ir = ir, .call_span = call_span, .analysis = ref.analysis, .types = ref.types };
    _ = (solver.constrain(ref, arguments, null) catch |err| switch (err) {
        error.TooManyEntries => return null,
        else => return err,
    }) orelse return null;
    const params = try caller.allocator.alloc(?Ir.TypeId, solver.parameters.len);
    errdefer caller.allocator.free(params);
    solver.read_only = true;
    var terminal = false;
    for (arguments, solver.parameters, params) |arg, param, *ty| {
        ty.* = if (!terminal and Solver.resolved(param, 0)) try solver.materialize(param, 0) else null;
        terminal = terminal or arg.terminal;
    }
    return params;
}

/// A speculative result query may intern canonical structural and nominal
/// layouts, but never publishes methods, function specializations, declaration
/// IDs, or worklist requests.
pub fn probeResult(caller: *Module, ir: *Ir, ref: Ref, arguments: []const Argument, call_span: Module.Span) Ir.BuildError!?Ir.TypeId {
    return probeResultWithDefaults(caller, ir, ref, arguments, call_span, false);
}

/// Readonly fallback query, used only after nondefaulting sibling probes fail.
/// Like probeResult, it never publishes or demands specializations.
pub fn probeDefaultResult(caller: *Module, ir: *Ir, ref: Ref, arguments: []const Argument, call_span: Module.Span) Ir.BuildError!?Ir.TypeId {
    return probeResultWithDefaults(caller, ir, ref, arguments, call_span, true);
}

fn probeResultWithDefaults(caller: *Module, ir: *Ir, ref: Ref, arguments: []const Argument, call_span: Module.Span, defaults: bool) Ir.BuildError!?Ir.TypeId {
    const caller_start = caller.diagnostics.items.len;
    defer caller.diagnostics.shrinkRetainingCapacity(caller_start);
    const owner_start = ref.module.diagnostics.items.len;
    defer ref.module.diagnostics.shrinkRetainingCapacity(owner_start);
    const starts: []usize = if (caller.compilation) |comp| try caller.allocator.alloc(usize, comp.modules.items.len) else &.{};
    defer if (starts.len != 0) caller.allocator.free(starts);
    if (caller.compilation) |comp| for (comp.modules.items, starts) |module, *start| {
        start.* = module.diagnostics.items.len;
    };
    defer if (caller.compilation) |comp| {
        for (comp.modules.items, starts) |module, start| module.diagnostics.shrinkRetainingCapacity(start);
    };
    return probeResultInner(caller, ir, ref, arguments, call_span, defaults) catch |err| switch (err) {
        error.TooManyEntries => null,
        else => return err,
    };
}

fn probeResultInner(caller: *Module, ir: *Ir, ref: Ref, arguments: []const Argument, call_span: Module.Span, defaults: bool) Ir.BuildError!?Ir.TypeId {
    for (arguments) |arg| if (arg.terminal) return null;
    var arena = std.heap.ArenaAllocator.init(caller.allocator);
    defer arena.deinit();
    var solver: Solver = .{ .allocator = arena.allocator(), .caller = caller, .ir = ir, .call_span = call_span, .read_only = true, .analysis = ref.analysis, .types = ref.types };
    const frame = (try solver.constrain(ref, arguments, null)) orelse return null;
    if (defaults) try solver.applyDefaults();
    if (solver.failed) return null;
    for (frame.variables) |variable| if (!Solver.resolved(variable.term, 0)) return null;
    return solver.materialize(frame.result, 0);
}

/// Probe sibling expressions in one constraint graph. Materializing each sibling
/// separately loses exact/default provenance inside nominal and function types.
/// The scope is a descriptor only; no signature or body is demanded for it.
pub fn probeExpressions(caller: *Module, ir: *Ir, scope: Ref, nodes: []const Ast.Node.Index, result_type: Ir.TypeId, defaults: bool) Ir.BuildError!?Ir.TypeId {
    const caller_start = caller.diagnostics.items.len;
    defer caller.diagnostics.shrinkRetainingCapacity(caller_start);
    const starts: []usize = if (caller.compilation) |comp| try caller.allocator.alloc(usize, comp.modules.items.len) else &.{};
    defer if (starts.len != 0) caller.allocator.free(starts);
    if (caller.compilation) |comp| for (comp.modules.items, starts) |module, *start| {
        start.* = module.diagnostics.items.len;
    };
    defer if (caller.compilation) |comp| {
        for (comp.modules.items, starts) |module, start| module.diagnostics.shrinkRetainingCapacity(start);
    };
    return probeExpressionsInner(caller, ir, scope, nodes, result_type, defaults) catch |err| switch (err) {
        error.TooManyEntries => null,
        else => return err,
    };
}

fn probeExpressionsInner(caller: *Module, ir: *Ir, scope: Ref, nodes: []const Ast.Node.Index, result_type: Ir.TypeId, defaults: bool) Ir.BuildError!?Ir.TypeId {
    var arena = std.heap.ArenaAllocator.init(caller.allocator);
    defer arena.deinit();
    var solver: Solver = .{ .allocator = arena.allocator(), .caller = caller, .ir = ir, .call_span = scope.span(), .read_only = true, .analysis = scope.analysis, .types = scope.types };
    const local = scope.local.?;
    const variables = try solver.allocator.alloc(Variable, local.outer_bindings.len);
    for (local.outer_bindings, variables) |binding, *variable| variable.* = .{ .name = binding.name, .term = try solver.fromType(binding.ty, solver.call_span, 0) };
    var frame: Frame = .{ .ref = scope, .variables = variables, .result = try solver.fromType(result_type, solver.call_span, 0) };
    if (local.concrete_type) |ty| {
        const concrete = Solver.root(try solver.fromType(@fromBackingInt(ty), solver.call_span, 0));
        if (concrete.value == .nominal) frame.container = concrete.value.nominal;
    }
    for (local.captures) |capture| try frame.locals.append(solver.allocator, .{ .name = capture.name, .term = try solver.fromType(capture.ty, solver.call_span, 0), .template = capture.template, .mutable = capture.mutable });
    const result = try solver.term(.unknown, solver.call_span);
    for (nodes) |node| try solver.unify(result, try solver.expression(&frame, node, 0), caller.tokenSpan(caller.source.ast.firstToken(node)), 0);
    try solver.finishBodies();
    if (solver.failed) return null;
    if (defaults) try solver.applyDefaults();
    if (solver.failed) return null;
    return solver.materialize(result, 0);
}

fn testSpecialization(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "generic-functions.nov",
        \\let first: (items: []`T) -> `T = items[0]
        \\let add: (x: `a, y: `b) -> `c = x + y
        \\let alias = add
        \\let unused: (x: `T) -> `T = missing
        \\let main: () = {
        \\let xs: []uint = [1, 2]
        \\let a = first(xs)
        \\let b = add(@as(uint, 1), 2)
        \\let c: uint = alias(1, 2)
        \\let s = add("a", "b")
        \\@print(a, b, c, s)
        \\}
    );
    defer module.deinit();
    const original_count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(original_count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("backtick diagnostics: {any}, syntax: {any}\n", .{ module.diagnostics.items, module.source.ast.errors });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    var specializations: usize = 0;
    for (module.declarations.items) |decl| if (decl.function_template != null) {
        specializations += 1;
    };
    try std.testing.expectEqual(@as(usize, 3), specializations);
    try sema.ir.verify();
    var repeated = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(original_count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer repeated.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expectEqual(original_count + 3, module.declarations.items.len);
    try std.testing.expectEqual(sema.ir.functions.items.len, repeated.ir.functions.items.len);
    try sema.ir.verify();
    try repeated.ir.verify();
}

fn testNestedIntegerDefaults(allocator: std.mem.Allocator, depth: usize) !void {
    const nested = try allocator.alloc(u8, depth * 4 + 1);
    defer allocator.free(nested);
    for (0..depth) |i| @memcpy(nested[i * 3 ..][0..3], "id(");
    nested[depth * 3] = '1';
    @memset(nested[depth * 3 + 1 ..], ')');
    const source = try std.fmt.allocPrint(allocator, "let id:(x:`T)->`T=x\nlet main:()={{let n={s}\nlet exact:int=n\nlet x:u8=2\nlet narrow:u8={s}\nlet items=[{s},x]\nlet exact_items:[]u8=items\nlet branch=if true {{{s}}} else {{x}}\nlet exact_branch:u8=branch\n}}", .{ nested, nested, nested, nested });
    defer allocator.free(source);
    var module = try Module.init(allocator, "nested-integer-defaults.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("nested integer defaults: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

fn testGenericLocalReferences(allocator: std.mem.Allocator) !void {
    const source =
        \\let read:(x:`T)->`T={let p=&x
        \\p.*}
        \\let annotated:(x:`T)->`T={let p:&`T=&x
        \\p.*}
        \\let downgrade:(x:`T)->`T={let mut local=x
        \\let p:&`T=&local
        \\p.*}
        \\let change:(x:`T,y:`T)->`T={let mut first=x
        \\let mut second=y
        \\let mut p=&first
        \\p.* =x
        \\if true {p=&second} else {p=&first}
        \\loop _ in 0..1 {p=&second}
        \\p.*}
        \\let choose:(x:`T,y:`T,flag:bool)->`T={let mut first=x
        \\let mut second=y
        \\let mut p:&`T=&first
        \\let selected=flag and {p=&second
        \\true}
        \\@println(selected,@TypeOf(p))
        \\p.*}
        \\let main:()={
        \\let a:u8=read(1)
        \\let b:u8=annotated(a)
        \\let c:u8=downgrade(b)
        \\let d:u8=change(a,c)
        \\let chosen:u8=choose(a,d,true)
        \\let closure=(v:`T)->`T{let p=&v
        \\p.*}
        \\let e:u8=closure(d)
        \\@println(e)
        \\}
    ;
    var module = try Module.init(allocator, "generic-local-references.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer if (module.hasErrors()) std.debug.print("generic local references: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "generic explicit local references retain child constraints under OOM" {
    try testGenericLocalReferences(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testGenericLocalReferences, .{});
}

test "integer defaults bound nested identity probe work and preserve late siblings" {
    try testNestedIntegerDefaults(std.testing.allocator, 20);
}

test "integer defaults nested query modes roll back under OOM" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNestedIntegerDefaults, .{3});
}

fn testNominalIntegerDefaults(allocator: std.mem.Allocator) !void {
    const source =
        \\let Box:(T:type)->type=struct{value:T,}
        \\let make:(x:`T)->Box(`T)=Box(`T).[value=x]
        \\let get:(x:Box(`T))->`T=x.value
        \\let getArray:(xs:[]Box(`T))->`T=xs[0].value
        \\let getNested:(xs:[][]Box(`T))->`T=xs[0][0].value
        \\let choose:(box:Box(`T),other:`T)->`T=box.value
        \\let main:()={
        \\let n=get(make(1))
        \\let exact:int=n
        \\let a=getArray([make(1)])
        \\let exact_a:int=a
        \\let b=getNested([[make(1)]])
        \\let exact_b:int=b
        \\let narrow:u8=get(make(1))
        \\let narrow_a:u8=getArray([make(1)])
        \\let narrow_b:u8=getNested([[make(1)]])
        \\let sibling=choose(make(1),narrow)
        \\let exact_sibling:u8=sibling
        \\}
    ;
    var module = try Module.init(allocator, "nominal-integer-defaults.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("nominal integer defaults: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "integer defaults descend matching nominal arguments and nested arrays under OOM" {
    try testNominalIntegerDefaults(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalIntegerDefaults, .{});
}

fn testMutableGlobalConstraints(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "mutable-global-constraints.nov",
        \\let R=struct{value:int,}
        \\let mut count=1
        \\let mut values=[1]
        \\let mut record=R.[value=1]
        \\let named:()->int=1
        \\let mut callback:()->int=named
        \\let get:()->`T=count
        \\let element:()->`T=values[0]
        \\let field:()->`T=record.value
        \\let invoke:()->`T=callback()
        \\let update:(value:`T)->`T={count=value
        \\count}
        \\let main:()={
        \\let a:int=get()
        \\let b:int=element()
        \\let c:int=field()
        \\let d:int=invoke()
        \\let e:int=update(2)
        \\let read=()->`T{count+callback()}
        \\let f:int=read()
        \\let inferred=(){count}
        \\let g:int=inferred()
        \\let query:@TypeOf({count=3
        \\values[0]=4
        \\record.value=5})={}
        \\}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("mutable global inference: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var stores: usize = 0;
    for (result.ir.functions.items) |function| {
        for ((function.body orelse continue).instructions) |instruction| switch (instruction.op) {
            .capture_cell, .capture_value => return error.UnexpectedGlobalCapture,
            .local_store, .field_store => stores += 1,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 1), stores);
}

test "global storage constrains generic results mutable callbacks and inferred closures under OOM" {
    try testMutableGlobalConstraints(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMutableGlobalConstraints, .{});
}

fn testGlobalIntegerDefaults(allocator: std.mem.Allocator) !void {
    const source =
        \\let g=1
        \\let negative=-1
        \\let Record=struct{g:int,}
        \\let globalRecord:()->Record=Record.[g]
        \\let small=@as(u8,1)
        \\let make:()->`T=g
        \\let getNegative:()->`T=negative
        \\let getSmall:()->`T=small
        \\let same:(x:`T)->`T=g
        \\let main:()={
        \\let n=make()
        \\let exact:int=n
        \\let neg=getNegative()
        \\let exact_neg:int=neg
        \\let narrowed=getSmall()
        \\let exact_narrowed:u8=narrowed
        \\let constrained=same(1)
        \\let exact_constrained:int=constrained
        \\let local=()->`T{g}
        \\let closed=local()
        \\let exact_closed:int=closed
        \\}
    ;
    var module = try Module.init(allocator, "global-integer-defaults.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("global integer defaults: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "integer defaults consume established global types as exact generic constraints under OOM" {
    try testGlobalIntegerDefaults(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testGlobalIntegerDefaults, .{});
    for ([_][]const u8{
        "let g=1\nlet make:()->`T=g\nlet main:()={let n:u8=make()\n}",
        "let g=1\nlet make:(x:`T)->`T=g\nlet main:()={let n=make(@as(u8,1))\n}",
        "let g=@as(u8,1)\nlet make:()->`T=g\nlet main:()={let n:int=make()\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "global-exact-conflict.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_conflict, module.diagnostics.items[0].tag);
        try std.testing.expectEqualStrings("g", module.sourceSlice(module.diagnostics.items[0].span).?);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferenceFailureAllocations, .{ source, Module.Diagnostic.Tag.generic_function_conflict });
    }
}

test "float generic defaults shared independent contextual callbacks and nested containers" {
    const source =
        \\let id:(x:`T)->`T=x
        \\let same:(x:`T,y:`T)->`T=x
        \\let add:(x:`A,y:`B)->`C=x+y
        \\let first:(x:`A,y:`B)->`A=x
        \\let make:()->`T=2.5
        \\let apply:(f:(`T)->`U,x:`T)->`U=f(x)
        \\let body:(x:`T)->`T={let y:f32=x
        \\y}
        \\let Box:(T:type)->type=struct{value:T,let get:(self:Box(T))->T=self.value
        \\}
        \\let main:()={
        \\let n:f32=1
        \\let a=id(2.5)
        \\let exact_a:float=a
        \\let b:f32=id(2.5)
        \\let c=same(1,2.5)
        \\let exact_c:float=c
        \\let d=same(2.5,1)
        \\let exact_d:float=d
        \\let e=add(1,2.5)
        \\let exact_e:float=e
        \\let f=add(2.5,1)
        \\let exact_f:float=f
        \\let g=first(1,2.5)
        \\let exact_g:int=g
        \\let h=first(2.5,1)
        \\let exact_h:float=h
        \\let i=same(2.5,n)
        \\let exact_i:f32=i
        \\let j:f32=add(1,2.5)
        \\let k=make()
        \\let exact_k:float=k
        \\let l:f32=make()
        \\let m=apply(id,2.5)
        \\let exact_m:float=m
        \\let callback:f32=apply(id,2.5)
        \\let constrained=body(2.5)
        \\let exact_constrained:f32=constrained
        \\let nested=same([[1]],[[2.5]])
        \\let exact_nested:[][]float=nested
        \\let context_nested:[][]f32=id([[1,2.5]])
        \\let closure=(x:`T)->`T{x+0.5}
        \\let closed=closure(1)
        \\let exact_closed:float=closed
        \\let contextual_closed:f32=closure(1)
        \\let piped:f32=2.5 |> id
        \\let correlated=same(id(1),2.5)
        \\let exact_correlated:float=correlated
        \\let ordinary=id(1)+2.5
        \\let exact_ordinary:float=ordinary
        \\let array=[id(1),2.5]
        \\let exact_array:[]float=array
        \\let wrapped=id(Box(f32).[value=1])
        \\let field:f32=wrapped.get()
        \\@println(a,b,nested,closed,wrapped)
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "float-generics.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    for (module.diagnostics.items) |diagnostic| std.debug.print("float generic: {any} at {d}: {s}\n", .{ diagnostic.tag, diagnostic.span.start, module.sourceSlice(diagnostic.span).? });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

fn testFloatDefaultsAllocationFailures(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "float-oom.nov",
        \\let add:(x:`A,y:`B)->`C=x+y
        \\let id:(x:`T)->`T=x
        \\let main:()={let a=add(1,2.5)
        \\let b:f32=add(1,2.5)
        \\let c=id([[1,2.5]])
        \\@println(a,b,c)}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "float generic defaults roll back every allocation failure" {
    try testFloatDefaultsAllocationFailures(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testFloatDefaultsAllocationFailures, .{});
}

test "float generic defaults never override exact variables or API constraints" {
    const prelude = "let same:(x:`T,y:`T)->`T=x\nlet add:(x:`A,y:`B)->`C=x+y\nlet id:(x:`T)->`T=x\n";
    for ([_][]const u8{
        "let f:(x:int)->int=same(x,2.5)",
        "let f:(x:int)->int=add(x,2.5)",
        "let f:(x:f32,y:f64)->f32=same(x,y)",
        "let f:(x:f32,y:f64)->f32=add(x,y)",
        "let f:()->int=id(2.5)",
        "let f:()->f32=id(true)",
        "let f:(x:int)->f32=id(x)",
        "let f:(x:[]int)->[]int=same(x,[2.5])",
        "let f:()->bool=@assert(id(2.5))",
        "let f:(a:[]int)->int=a[id(1.5)]",
        "let f:()->f32={let a:f64=id(2.5)\na}",
    }) |tail| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prelude, tail });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "float-generic-errors.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("float generic negative: {s}\n", .{tail});
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "integer defaults defer generic variables until arguments results and bodies constrain them" {
    const source =
        \\let id: (x: `T) -> `T = x
        \\let same: (x: `T, y: `T) -> `T = x
        \\let add: (x: `A, y: `B) -> `C = x + y
        \\let first: (x: `A, y: `B) -> `A = x
        \\let make: () -> `T = 1
        \\let apply: (f: (`T) -> `U, x: `T) -> `U = f(x)
        \\let main: () = {
        \\let x: u8 = 7
        \\let a = id(1)
        \\let exact_a: int = a
        \\let b: u8 = id(1)
        \\let c = same(1, x)
        \\let exact_c: u8 = c
        \\let d = same(x, 1)
        \\let exact_d: u8 = d
        \\let e = add(1, x)
        \\let exact_e: u8 = e
        \\let f: u8 = add(1, 2)
        \\let g = add(1, 2)
        \\let exact_g: int = g
        \\let h = first(1, x)
        \\let exact_h: int = h
        \\let i: u8 = first(1, 2)
        \\let j = id([1, 2])
        \\let exact_j: []int = j
        \\let k = same([[1]], [[x]])
        \\let exact_k: [][]u8 = k
        \\let l: [][]u8 = id([[1]])
        \\let m = [id(1), x]
        \\let exact_m: []u8 = m
        \\let n = if true {id(1)} else {x}
        \\let exact_n: u8 = n
        \\let o = same(id(1), x)
        \\let exact_o: u8 = o
        \\let p: u8 = id(id(1))
        \\let q = make()
        \\let exact_q: int = q
        \\let r: u8 = make()
        \\let callback = apply(id, 1)
        \\let exact_callback: int = callback
        \\let narrow_callback: u8 = apply(id, 1)
        \\let closure = (v: `T) -> `T {v}
        \\let closed = closure(1)
        \\let exact_closed: int = closed
        \\let narrow_closed: u8 = closure(1)
        \\let piped = 1 |> id
        \\let exact_piped: int = piped
        \\let narrow_pipe: u8 = 1 |> id
        \\let piped_array = [1 |> id, x]
        \\let exact_piped_array: []u8 = piped_array
        \\let compared = id(1) == x
        \\@println(id(1), id(-1), id(1 + 2), id(if true {1} else {2}), id(loop {break 1}))
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "generic-integer-defaults.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("generic integer defaults: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "integer defaults check generic native bounds only after contextual inference" {
    const min: i128 = -(@as(i128, 1) << (Ir.native_pointer_bits - 1));
    const max = -min - 1;
    for ([_]i128{ min, min + 1, max, max + 1, min - 1, -min }) |value| {
        const literal = try std.fmt.allocPrint(std.testing.allocator, "{d}", .{value});
        defer std.testing.allocator.free(literal);
        const source = try std.fmt.allocPrint(std.testing.allocator, "let id:(x:`T)->`T=x\nlet main:()={{let n=id({s})\nlet exact:int=n\n}}", .{literal});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "generic-default-bounds.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (value >= min and value <= max) {
            try std.testing.expect(sema.lowering_complete);
            try std.testing.expect(!module.hasErrors());
            try sema.ir.verify();
        } else {
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.literal_out_of_range, module.diagnostics.items[0].tag);
            try std.testing.expectEqualStrings(literal, module.sourceSlice(module.diagnostics.items[0].span).?);
        }
    }
    const source = try std.fmt.allocPrint(std.testing.allocator, "let id:(x:`T)->`T=x\nlet same:(x:`T,y:`T)->`T=x\nlet main:()={{let wide:u128=id({d})\nlet sibling=same({d},wide)\nlet exact:u128=sibling\n}}", .{ max + 1, max + 1 });
    defer std.testing.allocator.free(source);
    var module = try Module.init(std.testing.allocator, "generic-context-bounds.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

fn testIntegerDefaultProbe(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "generic-default-probe.nov", "let id:(x:`T)->`T=x");
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const ref: Ref = .{ .module = &module, .id = module.lookup("id").? };
    const span = ref.span();
    const integer = try BodyChecker.defaultIntegerType(&ir);
    const arguments = [_]Argument{.{ .ty = null, .span = span, .default_type = integer }};
    const count = module.declarations.items.len;
    try std.testing.expectEqual(@as(?Ir.TypeId, null), try probeResult(&module, &ir, ref, &arguments, span));
    try std.testing.expectEqual(@as(?Ir.TypeId, integer), try probeDefaultResult(&module, &ir, ref, &arguments, span));
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
}

test "integer defaults remain separate from readonly generic result probes under OOM" {
    try testIntegerDefaultProbe(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIntegerDefaultProbe, .{});
}

fn testIntegerDefaultInference(allocator: std.mem.Allocator) !void {
    const source =
        \\let id:(x:`T)->`T=x
        \\let first:(x:`A,y:`B)->`A=x
        \\let main:()={
        \\let a=first(id(1),[2])
        \\let exact:int=a
        \\let b:u8=first(1,[2])
        \\@println(b,1 |> id)
        \\}
    ;
    var module = try Module.init(allocator, "generic-default-oom.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "integer defaults generic argument fallback and pipes roll back under OOM" {
    try testIntegerDefaultInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIntegerDefaultInference, .{});
}

fn testArrayConcatenationInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "array-concatenation-inference.nov",
        \\let concat:(a:[]`T,b:[]`T)->[]`T=a+b
        \\let inferred:(a:`T,b:`T)->`U=a+b
        \\let apply:(f:([]`T,[]`T)->[]`T,a:[]`T,b:[]`T)->[]`T=f(a,b)
        \\let main:()={let a:[]u8=concat([],[1])
        \\let b=inferred([true],[])
        \\let c=apply((x,y){x+y},["a"],["b"])
        \\let join:([]int,[]int)->[]int=concat
        \\let d=join([1],[2])
        \\let e:@TypeOf(a+{a})=[]
        \\let f:@TypeOf([]+[1])=[]
        \\let g:[]u16=[]+[1]+[2]
        \\@println(a,b,c,d,e,f,g)}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

test "array concatenation generic callback inference and queries under OOM" {
    try testArrayConcatenationInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayConcatenationInference, .{});
}

fn testLenBuiltinInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "len-inference.nov",
        \\let length:(xs:[]`T)->uint=@len(xs)
        \\let inferred:(xs:[]`T)->`U=@len(xs)
        \\let text:(s:str)->uint=@len(s)
        \\let main:()={let f=(xs:[]int){@len(xs)}
        \\@println(length([1]),inferred([true]),text("é\0😀"),f([1]))}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer if (module.hasErrors()) std.debug.print("len inference: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "len builtin does not infer string for an unconstrained generic operand" {
    for ([_][]const u8{
        "let length:(x:`T)->uint=@len(x)\nlet main:()=@println(length(true))",
        "let f=(){let length=(x){@len(x)}\n}",
        "let length:(xs:[]`T)->uint=@len(xs[0])\nlet main:()=@println(length([1]))",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "ambiguous-len.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "len builtin generic array string overloads infer under OOM" {
    try testLenBuiltinInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testLenBuiltinInference, .{});
}

fn testStringByteBuiltinInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "string-byte-generic.nov",
        \\let id:(x:`T)->`T=x
        \\let encode:(x:`T)->`U=@stringToBytes(x)
        \\let decode:(x:`T)->`U=@stringFromBytes(x)
        \\let apply:(x:`T,f:(`T)->`U)->`U=f(x)
        \\let quoted:(x:`T)->@TypeOf(@stringToBytes(x))=@stringToBytes(x)
        \\let main:()={let a:[]u8=id(@stringToBytes(id("a")))
        \\let b:str=id(@stringFromBytes(id([97])))
        \\let c:[]u8=encode("c")
        \\let d:str=decode([100])
        \\let e=apply("e",(s)->[]u8 {@stringToBytes(s)})
        \\let f=apply(a,(bytes)->str {@stringFromBytes(bytes)})
        \\let local=(s){@stringToBytes(s)}
        \\let g:[]u8=local("g")
        \\let view:&[u8]=a
        \\let h:str=decode(view)
        \\let i:str=decode(view[0..1])
        \\let j:str=decode(if true {view} else {a[..]})
        \\let query:@TypeOf(decode(view))=""
        \\@println(a,b,c,d,e,f,g,h,i,j,query,quoted("q"))}
    );
    defer module.deinit();
    errdefer if (module.hasErrors()) {
        std.debug.print("string byte inference: {any} AST: {any}\n", .{ module.diagnostics.items, module.source.ast.errors });
    };
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "string byte conversion generic and expected function inference under OOM" {
    try testStringByteBuiltinInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStringByteBuiltinInference, .{});
}

test "string byte conversion generic constraints reject inexact types" {
    for ([_][]const u8{
        "let encode:(x:`T)->[]u8=@stringToBytes(x)\nlet main:()={@println(encode([1]))}",
        "let decode:(x:`T)->str=@stringFromBytes(x)\nlet main:()={@println(decode(@as([]u16,[1])))}",
        "let decode:(x:`T)->str=@stringFromBytes(x)\nlet main:()={@println(decode(@as([]u16,[1])[..]))}",
        "let decode:(x:`T)->@TypeOf(@stringFromBytes(x))=\"\"\nlet main:()={@println(decode(@as([]i8,[1])[..]))}",
        "let id:(x:`T)->`T=x\nlet main:()={let b:[]u16=id(@stringToBytes(\"a\"))\n}",
        "let id:(x:`T)->`T=x\nlet main:()={let b:[]u8=id(@stringFromBytes([97]))\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "invalid-string-byte-generic.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("invalid string byte generic source: {s}\n", .{source});
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

fn testTypeOfSignatures(allocator: std.mem.Allocator) !void {
    const source =
        \\let id:(x:`T)->@TypeOf(x)={let copy:@TypeOf(x)=x
        \\copy}
        \\let expression:(x:`T,y:@TypeOf(x+1))->@TypeOf(y+1)=y
        \\let same:(x:`T,y:@TypeOf(x))->@TypeOf(y)=y
        \\let apply:(x:`T,f:(v:`T)->@TypeOf(v))->@TypeOf(x)=f(x)
        \\let make:(x:`T)->()->@TypeOf(x)=()->`T {let copy:@TypeOf(x)=x
        \\copy}
        \\let main:()={
        \\let n=id(1)
        \\let exact:int=n
        \\let narrow:u8=id(2)
        \\let expression_result:u8=expression(1,narrow)
        \\let callback:(u16)->u16=id
        \\let a:u8=same(narrow,3)
        \\let b:u16=apply(4,id)
        \\let closure=make(narrow)
        \\let c:u8=closure()
        \\let local:(x:`U)->@TypeOf(x)={let y:@TypeOf(x)=x
        \\y}
        \\let d:bool=local(true)
        \\@println(exact,a,b,c,d,callback(5))
        \\}
    ;
    var module = try Module.init(allocator, "typeof-generics.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("typeof generics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "generic range type printing recognizes type syntax during ordinary inference" {
    var module = try Module.init(std.testing.allocator, "generic-range-print.nov",
        \\let show:(r:..`T)={@print(..`T)
        \\@println(..`T,[]..`T,r)
        \\}
        \\let main:()={show(@as(..u8,0..1))
        \\let local:(r:..`T)={@println(..`T)}
        \\local(@as(..i16,-1..2))
        \\}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("generic range print: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    for ([_][]const u8{ "..u8", "[]..u8", "..i16" }) |expected| {
        var found = false;
        for (result.ir.constants.items) |constant| {
            if (constant.value == .string and std.mem.eql(u8, constant.value.string, expected)) found = true;
        }
        try std.testing.expect(found);
    }
}

fn testGenericRangePrintQuery(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "generic-range-print-query.nov",
        \\let show:(r:..`T)={@print(..`T)
        \\@println(..`T,[]..`T,r)
        \\}
        \\let query:@TypeOf(show(@as(..u8,0..1)))
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const declarations = module.declarations.items.len;
    const query = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast.type_node;
    const ty = try TypeResolver.resolve(&module, &ir, query);
    try std.testing.expectEqual(@as(?Ir.TypeId, try ir.internType(.void)), ty);
    try std.testing.expect(!module.hasErrors());
    try std.testing.expectEqual(declarations, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.formatting.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.expression_query_depth);
}

test "generic range type printing queries remain readonly under OOM" {
    try testGenericRangePrintQuery(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testGenericRangePrintQuery, .{});
}

fn testReadonlyStringifyQueries(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "readonly-stringify-query.nov",
        \\let Box:(T:type)->type=struct{value:T,
        \\@[stringify]
        \\let format:(b:&@This())->str=missing
        \\}
        \\let Alias=Box(bool)
        \\let Outer=struct{items:[][]Alias,}
        \\let show:(x:`T)->@TypeOf("{x}")="{x}"
        \\let print:(x:`T)->@TypeOf(@println(x))=@println(x)
        \\let query:@TypeOf(show(Outer.[items=[[Alias.[value=true]]]]))
        \\let printed:@TypeOf(print(Alias.[value=true]))
        \\let ordered:@TypeOf(@println(Alias.[value=true],{@assert(true)
        \\"later"}))
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const declarations = module.declarations.items.len;
    for ([_][]const u8{ "query", "printed", "ordered" }) |name| {
        const node = module.source.ast.decl(module.getDeclaration(module.lookup(name).?).?.node).ast.type_node;
        const ty = TypeResolver.resolve(&module, &ir, node) catch |err| {
            try std.testing.expectEqual(declarations, module.declarations.items.len);
            try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
            try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
            try std.testing.expectEqual(@as(usize, 0), ir.formatting.items.len);
            try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
            try std.testing.expectEqual(@as(usize, 0), module.expression_query_depth);
            return err;
        };
        try std.testing.expectEqual(@as(?Ir.TypeId, try ir.internType(if (std.mem.eql(u8, name, "query")) .string else .void)), ty);
        try std.testing.expect(!module.hasErrors());
        try std.testing.expectEqual(declarations, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.formatting.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.expression_query_depth);
    }
}

test "readonly stringify generic queries stay effect free under OOM" {
    try testReadonlyStringifyQueries(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyStringifyQueries, .{});
}

test "readonly stringify query rejects mutable and wrong concrete owner" {
    for ([_][]const u8{ "&mut @This()", "&Box(int)" }) |parameter| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{
            "let Box:(T:type)->type=struct{value:T,@[stringify]\nlet format:(b:", parameter,
            ")->str=\"bad\"\n}\nlet query:@TypeOf(\"{Box(bool).[value=true]}\")",
        });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "invalid-readonly-stringify-query.nov", source);
        defer module.deinit();
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        ir.source_len = @intCast(module.source.ast.source.len);
        const declarations = module.declarations.items.len;
        const node = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast.type_node;
        try std.testing.expectEqual(@as(?Ir.TypeId, null), try TypeResolver.resolve(&module, &ir, node));
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_to_string, module.diagnostics.items[0].tag);
        try std.testing.expectEqual(declarations, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.formatting.items.len);
    }
}

test "readonly stringify imported generic queries respect private hooks" {
    for ([_]bool{ false, true }) |public| {
        var comp = Compilation.init(std.testing.allocator);
        defer comp.deinit();
        const root = try comp.addSource("main.nov",
            \\let lib=@import("lib.nov")
            \\let Outer=struct{items:[][]lib.Box(bool),}
            \\let query:@TypeOf("{Outer.[items=[[lib.Box(bool).[value=true]]]]}")
        );
        const source = try std.mem.concat(std.testing.allocator, u8, &.{
            "@[public]\nlet Box:(T:type)->type=struct{value:T,\n",
            if (public) "@[public]\n" else "",
            "@[stringify]\nlet format:(b:&@This())->str=missing\n}",
        });
        defer std.testing.allocator.free(source);
        const library = try comp.addSource("lib.nov", source);
        const module = comp.getModule(root).?;
        const local = module.lookup("lib").?;
        try comp.imports.append(std.testing.allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        try ir.source_lengths.appendSlice(std.testing.allocator, &.{ @intCast(module.source.ast.source.len), @intCast(source.len) });
        try comp.prepareSemantics();
        const declarations = comp.getModule(library).?.declarations.items.len;
        const node = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast.type_node;
        const ty = try TypeResolver.resolve(module, &ir, node);
        if (public) {
            try std.testing.expectEqual(@as(?Ir.TypeId, try ir.internType(.string)), ty);
            try std.testing.expect(!comp.hasErrors());
        } else {
            try std.testing.expectEqual(@as(?Ir.TypeId, null), ty);
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_to_string, module.diagnostics.items[0].tag);
        }
        try std.testing.expectEqual(declarations, comp.getModule(library).?.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.formatting.items.len);
    }
}

fn testArrayCapabilityQueries(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "array-capabilities.nov",
        \\let id:(x:`T)->@TypeOf(x)=x
        \\let mutableArray:(x:[]mut `T)->[]mut `T=x
        \\let readonlyArray:(x:[]`T)->[]`T=x
        \\let nested:(x:[]mut []`T)->@TypeOf(x)=x
        \\let same:(x:`T,y:`T)->`T=x
        \\let first:(x:[]mut `T)->`T=x[0]
        \\let sliced:(x:[]mut `T)->@TypeOf(x)=x[..]
        \\let slicedLocal:(x:[]mut `T)->`T={let view=x[..]
        \\view[0]}
        \\let view:@TypeOf(@as([]mut int,[])[..])
        \\let contains:(x:[]mut `T,y:`T)->bool=y in x
        \\let minimum:(x:[]mut `T)->`T=@min(x)
        \\let literal:(x:`T)->[]`T=[x]
        \\let mutableLiteral:(x:`T)->[]mut `T=[x]
        \\let signature:(x:[]mut int,y:[]int)->@TypeOf(x)=x
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const integer = try BodyChecker.defaultIntegerType(&ir);
    const boolean = try ir.internType(.boolean);
    const readonly = try ir.internType(.{ .array = .{ .child = integer } });
    const mutable = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
    const nested = try ir.internType(.{ .array = .{ .child = readonly, .mutable = true } });
    const readonly_function = try ir.internType(.{ .function = .{ .params = &.{readonly}, .result = readonly } });
    const mutable_function = try ir.internType(.{ .function = .{ .params = &.{mutable}, .result = mutable } });
    try std.testing.expect(readonly != mutable);
    const count = module.declarations.items.len;
    for ([_]struct { name: []const u8, argument: Ir.TypeId, second: ?Ir.TypeId = null, result: ?Ir.TypeId }{
        .{ .name = "id", .argument = readonly, .result = readonly },
        .{ .name = "id", .argument = mutable, .result = mutable },
        .{ .name = "id", .argument = nested, .result = nested },
        .{ .name = "id", .argument = mutable_function, .result = mutable_function },
        .{ .name = "mutableArray", .argument = mutable, .result = mutable },
        .{ .name = "mutableArray", .argument = readonly, .result = null },
        .{ .name = "readonlyArray", .argument = readonly, .result = readonly },
        .{ .name = "readonlyArray", .argument = mutable, .result = readonly },
        .{ .name = "nested", .argument = nested, .result = nested },
        .{ .name = "same", .argument = mutable, .second = mutable, .result = mutable },
        .{ .name = "same", .argument = mutable, .second = readonly, .result = null },
        .{ .name = "same", .argument = readonly_function, .second = mutable_function, .result = null },
        .{ .name = "first", .argument = mutable, .result = integer },
        .{ .name = "sliced", .argument = mutable, .result = null },
        .{ .name = "slicedLocal", .argument = mutable, .result = integer },
        .{ .name = "contains", .argument = mutable, .second = integer, .result = boolean },
        .{ .name = "minimum", .argument = mutable, .result = integer },
        .{ .name = "literal", .argument = integer, .result = readonly },
        .{ .name = "mutableLiteral", .argument = integer, .result = mutable },
    }) |case| {
        const ref: Ref = .{ .module = &module, .id = module.lookup(case.name).? };
        const arguments = [_]Argument{
            .{ .ty = case.argument, .span = ref.span() },
            .{ .ty = case.second, .span = ref.span() },
        };
        const args = arguments[0..if (case.second != null) @as(usize, 2) else 1];
        const result = try probeResult(&module, &ir, ref, args, ref.span());
        std.testing.expectEqual(case.result, result) catch |err| {
            std.debug.print("array capability probe {s}: argument {any}, second {any}\n", .{ case.name, case.argument, case.second });
            return err;
        };
        try std.testing.expectEqual(case.result, try probeDefaultResult(&module, &ir, ref, args, ref.span()));
    }
    const view_node = module.source.ast.decl(module.getDeclaration(module.lookup("view").?).?.node).ast.type_node;
    const view = try ir.internType(.{ .array_view = integer });
    try std.testing.expectEqual(@as(?Ir.TypeId, view), try TypeResolver.resolve(&module, &ir, view_node));
    const signature_ref: Ref = .{ .module = &module, .id = module.lookup("signature").? };
    const signature = (try queryFunction(&module, &ir, signature_ref, signature_ref.span())).?;
    const function = ir.getType(signature).?.function;
    try std.testing.expectEqualSlices(Ir.TypeId, &.{ mutable, readonly }, function.params);
    try std.testing.expectEqual(mutable, function.result);
    const id_ref: Ref = .{ .module = &module, .id = module.lookup("id").? };
    for ([_]Ir.TypeId{ readonly, mutable }) |ty| {
        const exact_arguments = [_]Argument{.{ .ty = ty, .span = id_ref.span() }};
        const bindings = (try infer(&module, &ir, id_ref, &exact_arguments, null, id_ref.span())).?;
        defer allocator.free(bindings);
        try std.testing.expectEqual(@as(usize, 1), bindings.len);
        try std.testing.expectEqual(ty, bindings[0].ty);
        const converted = (try infer(&module, &ir, id_ref, &exact_arguments, .{ .ty = readonly, .span = id_ref.span() }, id_ref.span())).?;
        defer allocator.free(converted);
        try std.testing.expectEqual(ty, converted[0].ty);
        const expected = try ir.internType(.{ .function = .{ .params = &.{ty}, .result = ty } });
        try std.testing.expectEqual(@as(?Ir.TypeId, expected), try inferClosure(&module, &ir, id_ref, expected, id_ref.span()));
        const arguments = [_]Argument{.{ .ty = null, .span = id_ref.span(), .default_type = ty }};
        try std.testing.expectEqual(@as(?Ir.TypeId, null), try probeResult(&module, &ir, id_ref, &arguments, id_ref.span()));
        try std.testing.expectEqual(@as(?Ir.TypeId, ty), try probeDefaultResult(&module, &ir, id_ref, &arguments, id_ref.span()));
    }
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
}

test "array capabilities generic signatures and readonly TypeOf probes under OOM" {
    try testArrayCapabilityQueries(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayCapabilityQueries, .{});
}

fn testTypeOfProbe(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "typeof-probe.nov", "let id:(x:`T)->@TypeOf(x)=x");
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const ref: Ref = .{ .module = &module, .id = module.lookup("id").? };
    const span = ref.span();
    const integer = try BodyChecker.defaultIntegerType(&ir);
    const arguments = [_]Argument{.{ .ty = null, .span = span, .default_type = integer }};
    const count = module.declarations.items.len;
    try std.testing.expectEqual(@as(?Ir.TypeId, null), try probeResult(&module, &ir, ref, &arguments, span));
    try std.testing.expectEqual(@as(?Ir.TypeId, integer), try probeDefaultResult(&module, &ir, ref, &arguments, span));
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
}

fn testStorableFieldProbe(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "field-probe.nov",
        \\let R=struct{callback:(int)->int,}
        \\let query:(r:R)->@TypeOf(r.callback(1))=missing
        \\let invoke:(r:`T)->int=r.callback(1)+1
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const count = module.declarations.items.len;
    const query = module.getDeclaration(module.lookup("query").?).?;
    const signature = (try TypeResolver.resolveInScopeReadOnly(&module, &ir, module.source.ast.declFunction(query.node).?.proto_node, null, null, &.{})).?;
    const function = ir.getType(signature).?.function;
    const integer = try BodyChecker.defaultIntegerType(&ir);
    try std.testing.expectEqual(integer, function.result);
    const ref: Ref = .{ .module = &module, .id = module.lookup("invoke").? };
    const result = try probeResult(&module, &ir, ref, &.{.{ .ty = function.params[0], .span = ref.span() }}, ref.span());
    try std.testing.expectEqual(@as(?Ir.TypeId, integer), result);
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    try std.testing.expect(!ir.getType(function.params[0]).?.record.methods_published);
}

test "storable fields strict readonly signatures and generic probes publish no code under OOM" {
    try testStorableFieldProbe(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStorableFieldProbe, .{});
}

test "TypeOf readonly default queries preserve scopes and publication under OOM" {
    try testTypeOfProbe(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTypeOfProbe, .{});
}

test "TypeOf generic signatures share parameter constraints and preserve closure types under OOM" {
    try testTypeOfSignatures(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTypeOfSignatures, .{});
}

test "backtick generic function exact constraints demand and canonical aliases" {
    try testSpecialization(std.testing.allocator);
}

test "backtick generic function specialization allocation failures" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSpecialization, .{});
}

/// Check an expression using only a snapshot of lexical type metadata. No
/// semantic demands, runtime captures, loans, stores, or specializations occur.
pub fn queryExpression(module: *Module, ir: *Ir, node: Ast.Node.Index, bindings: []const Module.TypeBinding, values: []const ValueBinding, captures: []const Capture) Ir.BuildError!?Ir.TypeId {
    return queryExpressionInScope(module, ir, node, bindings, values, captures, null);
}

pub fn queryExpressionInScope(module: *Module, ir: *Ir, node: Ast.Node.Index, bindings: []const Module.TypeBinding, values: []const ValueBinding, captures: []const Capture, scope: ?Ref) Ir.BuildError!?Ir.TypeId {
    const span = module.tokenSpan(module.source.ast.firstToken(node));
    if (module.expression_query_depth == max_depth) {
        try module.diagnostics.append(module.allocator, .{ .tag = .type_query_limit, .span = span });
        return null;
    }
    for (module.expression_query_stack[0..module.expression_query_depth]) |active| if (active == node) {
        try module.diagnostics.append(module.allocator, .{ .tag = .type_query_limit, .span = span });
        return null;
    };
    module.expression_query_stack[module.expression_query_depth] = node;
    module.expression_query_depth += 1;
    defer module.expression_query_depth -= 1;
    var arena = std.heap.ArenaAllocator.init(module.allocator);
    defer arena.deinit();
    var solver: Solver = .{ .allocator = arena.allocator(), .caller = module, .ir = ir, .call_span = span, .readonly_layouts = true, .querying = true, .analysis = if (scope) |ref| ref.analysis else null, .types = if (scope) |ref| ref.types else &.{} };
    const descriptor: LocalTemplate = .{ .proto = 0, .body = node, .outer_bindings = bindings };
    var frame: Frame = .{ .ref = scope orelse .{ .module = module, .local = &descriptor }, .variables = &.{}, .result = try solver.term(.unknown, span) };
    frame.container = try solver.referenceContainer(frame.ref);
    for (bindings) |binding| {
        const variable = try solver.fromType(binding.ty, span, 0);
        const variables = try solver.allocator.alloc(Variable, frame.variables.len + 1);
        @memcpy(variables[0..frame.variables.len], frame.variables);
        variables[frame.variables.len] = .{ .name = binding.name, .term = variable };
        frame.variables = variables;
    }
    for (values) |value| {
        const declaration = if (value.global) |id| module.getDeclaration(id) else null;
        // A published specialization is not the type of its generic template.
        // Keep resolving that name through callTarget with fresh variables.
        if (declaration) |decl| if (decl.is_generic_function or decl.function_template != null) continue;
        try frame.locals.append(solver.allocator, .{ .name = value.name, .term = try solver.fromType(value.ty, span, 0), .global = value.global, .template = value.template, .mutable = if (declaration) |decl| module.source.ast.decl(decl.node).ast.is_mutable else value.mutable });
    }
    for (captures) |capture| try frame.locals.append(solver.allocator, .{ .name = capture.name, .term = try solver.fromType(capture.ty, span, 0), .template = capture.template, .mutable = capture.mutable });
    const result = try solver.expression(&frame, node, 0);
    try solver.finishBodies();
    try solver.applyDefaults();
    if (solver.failed) return null;
    if (!Solver.resolved(result, 0) or solver.unsupported != null) {
        try solver.fail(.unresolved_value_type, solver.unsupported orelse span, null);
        return null;
    }
    return solver.materialize(result, 0);
}

fn testQueryShadowingIdentity(allocator: std.mem.Allocator) !void {
    const cases = [_]struct { expression: []const u8, global: bool = false, mutable: bool = false, expected: ?Module.Diagnostic.Tag = null, boolean: bool = false }{
        .{ .expression = "id", .boolean = true },
        .{ .expression = "id(true)", .expected = .not_callable },
        .{ .expression = "id(true)", .global = true, .boolean = true },
        .{ .expression = "{g=2}", .expected = .immutable_assignment },
        .{ .expression = "{g=2}", .mutable = true },
        .{ .expression = "{g=2}", .global = true },
        .{ .expression = "{let g=true\ng}", .global = true, .boolean = true },
        .{ .expression = "{let g=1\nlet g=2\ng}", .expected = .duplicate_name },
        .{ .expression = "{let int=1\nint}", .expected = .unsupported_shadowing },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(allocator, "let mut g:int=1\nlet id:(x:`T)->`T=x\nlet query={s}", .{case.expression});
        defer allocator.free(source);
        var module = try Module.init(allocator, "query-identity.nov", source);
        defer module.deinit();
        try std.testing.expect(!module.hasErrors());
        var ir = Ir.init(allocator);
        defer ir.deinit();
        ir.source_len = @intCast(source.len);
        const integer = try BodyChecker.defaultIntegerType(&ir);
        const boolean = try ir.internType(.boolean);
        const id = module.lookup("id").?;
        const g = module.lookup("g").?;
        const values = [_]ValueBinding{
            .{ .name = "g", .ty = integer, .global = if (case.global) g else null, .mutable = case.mutable },
            .{ .name = "id", .ty = boolean, .global = if (case.global) id else null },
        };
        const node = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast.init_node;
        const result = try queryExpression(&module, &ir, node, &.{}, &values, &.{});
        errdefer std.debug.print("query identity {s}: {any}\n", .{ case.expression, module.diagnostics.items });
        if (case.expected) |tag| {
            try std.testing.expectEqual(@as(?Ir.TypeId, null), result);
            try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
        } else {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expectEqual(if (case.boolean) boolean else try ir.internType(.void), result.?);
        }
    }
}

test "query shadowing uses explicit global identity and lexical capabilities under OOM" {
    try testQueryShadowingIdentity(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testQueryShadowingIdentity, .{});
}

fn testQueryNamespaceShadowing(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root_source = try comp.addSource("/query-shadow/main.nov", "let api=@import(\"api.nov\")\nlet query={let api=.[nested=.[id=(x:bool)->bool{!x}]]\napi.nested.id(true)}");
    const middle = try comp.addSource("/query-shadow/api.nov", "@[public]\nlet nested=@import(\"leaf.nov\")");
    const leaf = try comp.addSource("/query-shadow/leaf.nov", "@[public]\nlet id:(x:bool)->int=1");
    const module = comp.getModule(root_source).?;
    for ([_]struct { source: @import("Source.zig").Id, name: []const u8, target: @import("Source.zig").Id }{
        .{ .source = root_source, .name = "api", .target = middle },
        .{ .source = middle, .name = "nested", .target = leaf },
    }) |edge| {
        const owner = comp.getModule(edge.source).?;
        const id = owner.lookup(edge.name).?;
        try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = edge.source, .local = id }).?, .target = edge.target, .named = false, .span = owner.getDeclaration(id).?.name_span });
    }
    for (comp.modules.items) |owner| try owner.classifyAliases();
    const node = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast.init_node;
    var buffer: [2]Ast.Node.Index = undefined;
    const statements = module.source.ast.fullBlock(&buffer, node).?.ast.statements;
    const callee = module.source.ast.fullCall(statements[statements.len - 1]).?.ast.fn_expr;
    try std.testing.expect(comp.reference(module, callee) != null);
    const result = try queryExpression(module, &comp.ir, node, &.{}, &.{}, &.{});
    if (result == null) std.debug.print("namespace shadowing: {any}\n", .{module.diagnostics.items});
    try std.testing.expectEqual(@as(?Ir.TypeId, try comp.ir.internType(.boolean)), result);
    try std.testing.expect(!comp.hasErrors());
}

test "query shadowing resolves nested lexical fields instead of imported functions under OOM" {
    try testQueryNamespaceShadowing(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testQueryNamespaceShadowing, .{});
}

fn testReferenceFieldQueries(allocator: std.mem.Allocator) !void {
    const cases = [_]struct { expression: []const u8, mutable: bool = true, integer: bool = false, diagnostic: ?Module.Diagnostic.Tag = null }{
        .{ .expression = "p.inner.n", .integer = true },
        .{ .expression = "p.inner.n", .mutable = false, .integer = true },
        .{ .expression = "p.*.inner.n", .integer = true },
        .{ .expression = "read(p)", .integer = true },
        .{ .expression = "read(p)", .mutable = false, .integer = true },
        .{ .expression = "p.inner.n=2" },
        .{ .expression = "p.inner.n+=2" },
        .{ .expression = "@clear(p.items)" },
        .{ .expression = "@clear(p.*.items)" },
        .{ .expression = "p.inner.n=2", .mutable = false, .diagnostic = .immutable_assignment },
        .{ .expression = "p.inner.n+=2", .mutable = false, .diagnostic = .immutable_assignment },
        .{ .expression = "@clear(p.items)", .mutable = false },
        .{ .expression = "@clear(p.rows[0])" },
        .{ .expression = "@clear(p.*.rows[0])", .mutable = false },
        .{ .expression = "@clear(p.inner.rows[0])", .mutable = false },
        .{ .expression = "@clear(p.*.inner.rows[0])" },
        .{ .expression = "p.items[0]=4" },
        .{ .expression = "p.items[0]+=4", .mutable = false },
        .{ .expression = "p.*.items[0]=4", .mutable = false },
        .{ .expression = "p.*.items[0]+=4" },
        .{ .expression = "p.inner.items[0]=4", .mutable = false },
        .{ .expression = "p.*.inner.items[0]+=4", .mutable = false },
        .{ .expression = "p.fixed[0]=4", .diagnostic = .immutable_assignment },
        .{ .expression = "p.*.fixed[0]+=4", .mutable = false, .diagnostic = .immutable_assignment },
        .{ .expression = "@clear(p.fixed)", .diagnostic = .immutable_assignment },
        .{ .expression = "@clear(p.readonlyRows[0])", .mutable = false },
        .{ .expression = "p.readonlyRows[0]=[4]", .diagnostic = .immutable_assignment },
        .{ .expression = "@clear(p.fixedRows[0])", .diagnostic = .immutable_assignment },
        .{ .expression = "{let mut a=[1]\nlet q=&a\nq[0]=4}", .diagnostic = .generic_function_conflict },
        .{ .expression = "{let mut a=[1]\nlet q=&a\nq[0]+=4}", .diagnostic = .generic_function_conflict },
        .{ .expression = "@clear(make().rows[0])", .diagnostic = .unsupported_assignment_target },
        .{ .expression = "make().items[0]=4", .diagnostic = .unsupported_assignment_target },
        .{ .expression = "get(p).*.items[0]=4", .diagnostic = .unsupported_assignment_target },
        .{ .expression = "@clear(get(p).*.rows[0])", .diagnostic = .unsupported_assignment_target },
        .{ .expression = "{let q=&p.items[0]\n}", .diagnostic = .unsupported_borrow },
        .{ .expression = "@clear(p)", .diagnostic = .immutable_assignment },
        .{ .expression = "@len(p)", .diagnostic = .expression_type_mismatch },
        .{ .expression = "p[0]", .diagnostic = .generic_function_conflict },
        .{ .expression = "{let mut a=[1]\nlet q=&a\nq[0]}", .diagnostic = .generic_function_conflict },
        .{ .expression = "{let mut a=[1]\nlet q=&a\n@len(q)}", .diagnostic = .expression_type_mismatch },
        .{ .expression = "{let q=&p.inner.n\n}", .diagnostic = .unsupported_borrow },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(
            allocator,
            "let Inner=struct{{n:int,items:[]mut int,rows:[]mut []mut int,}}\n" ++
                "let R=struct{{inner:Inner,items:[]mut int,rows:[]mut []mut int,fixed:[]int,readonlyRows:[][]mut int,fixedRows:[]mut []int,}}\n" ++
                "let make:()->R=unknown\nlet get:(p:&R)->&R=p\nlet read:(p:&`T)->int=p.inner.n\n" ++
                "let query=@TypeOf({{let {s}r=R.[inner=Inner.[n=1,items=[1],rows=[[1]]],items=[1],rows=[[1]],fixed=[1],readonlyRows=[[1]],fixedRows=[[1]]]\nlet p=&r\n{s}}})",
            .{ if (case.mutable) "mut " else "", case.expression },
        );
        defer allocator.free(source);
        var module = try Module.init(allocator, "reference-field-query.nov", source);
        defer module.deinit();

        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var ir = Ir.init(allocator);
        defer ir.deinit();
        ir.source_len = @intCast(module.source.ast.source.len);
        const count = module.declarations.items.len;
        const declaration = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast;
        const call = module.source.ast.fullCall(declaration.init_node).?;
        const ty = try queryExpression(&module, &ir, call.ast.args[0], &.{}, &.{}, &.{});
        errdefer std.debug.print("reference field query {s}: {any}\n", .{ case.expression, module.diagnostics.items });
        if (case.diagnostic) |diagnostic| {
            try std.testing.expectEqual(@as(?Ir.TypeId, null), ty);
            try std.testing.expect(module.diagnostics.items.len != 0);
            try std.testing.expectEqual(diagnostic, module.diagnostics.items[0].tag);
        } else {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expectEqual(if (case.integer) try BodyChecker.defaultIntegerType(&ir) else try ir.internType(.void), ty.?);
        }
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    }
}

test "reference field queries autoderef readonly and mutable places without effects under OOM" {
    try testReferenceFieldQueries(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceFieldQueries, .{});
}

fn testUnionPayloadFieldQuery(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "union-payload-field-query.nov",
        \\let U=union{n:int,}
        \\let query=@TypeOf(U.n[1])
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const count = module.declarations.items.len;
    const declaration = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast;
    const call = module.source.ast.fullCall(declaration.init_node).?;
    const ty = (try queryExpression(&module, &ir, call.ast.args[0], &.{}, &.{}, &.{})).?;
    try std.testing.expect(!module.hasErrors());
    const record = ir.getType(ty).?.record;
    try std.testing.expect(record.tagged);
    try std.testing.expectEqual(try BodyChecker.defaultIntegerType(&ir), record.fields[0].ty);
    try std.testing.expect(!record.methods_published);
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
}

test "reference field guard preserves union payload TypeOf queries under OOM" {
    try testUnionPayloadFieldQuery(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testUnionPayloadFieldQuery, .{});
}

test "reference field indexed assignment storage shapes match executable access" {
    const cases = [_]struct { params: []const u8 = "", setup: []const u8 = "", place: []const u8, supported: bool, diagnostic: Module.Diagnostic.Tag = .unsupported_assignment_target, query_diagnostic: ?Module.Diagnostic.Tag = null }{
        .{ .params = "p:&mut R", .place = "p.items[0]", .supported = true },
        .{ .params = "p:&mut R", .place = "p.*.items[0]", .supported = true },
        .{ .params = "p:&mut R", .place = "p.inner.items[0]", .supported = true },
        .{ .params = "p:&mut R", .place = "p.*.inner.items[0]", .supported = true },
        .{ .params = "p:&R", .place = "p.items[0]", .supported = true },
        .{ .params = "p:&R", .place = "p.*.items[0]", .supported = true },
        .{ .params = "p:&R", .place = "p.inner.items[0]", .supported = true },
        .{ .params = "p:&R", .place = "p.*.inner.items[0]", .supported = true },
        .{ .params = "p:&mut []mut int", .place = "p[0]", .supported = false, .query_diagnostic = .generic_function_conflict },
        .{ .params = "p:&mut R", .place = "p.fixed[0]", .supported = false, .diagnostic = .immutable_assignment },
        .{ .params = "p:&R", .place = "p.*.fixed[0]", .supported = false, .diagnostic = .immutable_assignment },
        .{ .params = "p:&mut []mut int", .place = "p.*[0]", .supported = true },
        .{ .setup = "let mut r=R.[items=[1],inner=Inner.[items=[1]],fixed=[1]]\n", .place = "r.items[0]", .supported = true },
        .{ .setup = "let mut r=R.[items=[1],inner=Inner.[items=[1]],fixed=[1]]\n", .place = "r.inner.items[0]", .supported = true },
    };
    for (cases) |case| for ([_][]const u8{ "=", "+=", "-=", "*=", "/=", "%=" }) |op| for ([_]bool{ false, true }) |query| {
        const source = try std.fmt.allocPrint(
            std.testing.allocator,
            "let Inner=struct{{items:[]mut int,}}\nlet R=struct{{items:[]mut int,inner:Inner,fixed:[]int,}}\n" ++
                "let f:({s})={{\n{s}{s}{{{s}{s}4}}{s}\n}}\n",
            .{ case.params, case.setup, if (query) "let q:@TypeOf(" else "", case.place, op, if (query) ")={}" else "" },
        );
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "reference-indexed-assignment-parity.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var result = try Lowering.lower(&module);
        defer result.deinit();
        if (!case.supported) {
            try std.testing.expect(!result.lowering_complete);
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            const diagnostic = module.diagnostics.items[0].tag;
            if (query) {
                try std.testing.expectEqual(case.query_diagnostic orelse case.diagnostic, diagnostic);
            } else try std.testing.expect(diagnostic == case.diagnostic or diagnostic == .unsupported_borrow);
        } else {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expect(result.lowering_complete);
            try result.ir.verify();
            if (query) for (result.ir.functions.items) |function| {
                const body = function.body orelse continue;
                for (body.instructions) |instruction| switch (instruction.op) {
                    .array_set, .borrow_store, .field_store, .capture_cell, .capture_value => return error.UnexpectedQueryEffect,
                    else => {},
                };
            };
        }
    };
}

fn testReferenceFieldClearParity(allocator: std.mem.Allocator, case_index: usize) !void {
    const cases = [_]struct { place: []const u8, supported: bool = true }{
        .{ .place = "p.rows[0]" },
        .{ .place = "p.*.rows[0]" },
        .{ .place = "p.inner.rows[0]" },
        .{ .place = "p.*.inner.rows[0]" },
        .{ .place = "p.readonlyRows[0]" },
        .{ .place = "p.*.readonlyRows[0]" },
        .{ .place = "p.fixedRows[0]", .supported = false },
        .{ .place = "p.*.fixedRows[0]", .supported = false },
        .{ .place = "p.readonlyRows", .supported = false },
    };
    const case = cases[case_index / 4];
    const reference = if ((case_index / 2) % 2 == 0) "&R" else "&mut R";
    const query = case_index % 2 != 0;
    const source = try std.fmt.allocPrint(allocator, "let Inner=struct{{rows:[]mut []mut int,}}\n" ++
        "let R=struct{{inner:Inner,rows:[]mut []mut int,readonlyRows:[][]mut int,fixedRows:[]mut []int,}}\n" ++
        "let f:(p:{s})={{\n{s}@clear({s}){s}\n}}\n", .{ reference, if (query) "let q:@TypeOf(" else "", case.place, if (query) ")={}" else "" });
    defer allocator.free(source);
    var module = try Module.init(allocator, "reference-field-clear-parity.nov", source);
    defer module.deinit();

    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (!case.supported) {
        try std.testing.expect(!result.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.immutable_assignment, module.diagnostics.items[0].tag);
    } else {
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
        var clears: usize = 0;
        for (result.ir.functions.items) |function| {
            const body = function.body orelse continue;
            for (body.instructions) |instruction| switch (instruction.op) {
                .array_clear => clears += 1,
                .array_set, .borrow_store, .field_store, .capture_cell, .capture_value => if (query) return error.UnexpectedQueryEffect,
                else => {},
            };
        }
        try std.testing.expectEqual(@as(usize, if (query) 0 else 1), clears);
    }
}

test "reference field child clear capabilities match executable access under OOM" {
    for (0..9 * 2 * 2) |case_index| {
        try testReferenceFieldClearParity(std.testing.allocator, case_index);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceFieldClearParity, .{case_index});
    }
}

fn testReferenceFieldInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "reference-field-inference.nov",
        \\let Inner:(T:type)->type=struct{items:[]mut T,rows:[]mut []mut T,}
        \\let Box:(T:type)->type=struct{n:T,items:[]mut T,rows:[]mut []mut T,inner:Inner(T),}
        \\let read:(p:&`R)->@TypeOf(p.n)=p.n
        \\let put:(p:&mut `R,v:@TypeOf(p.n))={p.n=v
        \\p.n+=v}
        \\let clear:(p:&mut `R)=@clear(p.items)
        \\let indexed:(p:&`R,v:@TypeOf(p.n))={p.items[0]=v
        \\p.*.items[0]+=v
        \\p.inner.items[0]=v
        \\p.*.inner.items[0]+=v
        \\@clear(p.rows[0])
        \\@clear(p.*.inner.rows[0])}
        \\let main:()={let mut r=Box(int).[n=1,items=[1],rows=[[1]],inner=Inner(int).[items=[1],rows=[[1]]]]
        \\let p=&r
        \\let n:int=read(p)
        \\put(p,n)
        \\clear(p)
        \\let fixed=Box(int).[n=2,items=[2],rows=[[2]],inner=Inner(int).[items=[2],rows=[[2]]]]
        \\let q=&fixed
        \\let m:int=read(q)
        \\indexed(q,m)
        \\let query:@TypeOf({q.items[0]=m
        \\q.*.items[0]+=m
        \\@clear(q.rows[0])
        \\@clear(q.*.rows[0])
        \\q.inner.items[0]=m
        \\q.*.inner.items[0]+=m
        \\@clear(q.inner.rows[0])
        \\@clear(q.*.inner.rows[0])
        \\p.n=3
        \\p.n+=m
        \\@clear(p.items)})={}
        \\}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();

    errdefer if (module.hasErrors()) std.debug.print("reference field inference: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var clears: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .array_clear => clears += 1,
            .capture_cell, .capture_value => return error.UnexpectedQueryEffect,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 3), clears);
}

test "reference field inference matches TypeOf and executable access under OOM" {
    try testReferenceFieldInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceFieldInference, .{});
}

fn testReferenceFieldInferenceCapabilities(allocator: std.mem.Allocator) !void {
    for ([_][]const u8{
        "p.items[0]=1",
        "p.*.items[0]+=1",
        "@clear(p.rows[0])",
        "@clear(p.*.inner.rows[0])",
        "p.inner.items[0]=1",
    }) |expression| for ([_][]const u8{ "&`R", "&mut `R" }) |reference| {
        const source = try std.fmt.allocPrint(allocator, "let Inner=struct{{items:[]int,rows:[]mut []int,}}\n" ++
            "let R=struct{{items:[]int,rows:[]mut []int,inner:Inner,}}\n" ++
            "let mutate:(p:{s})={{{s}}}\n" ++
            "let main:()={{let mut r=R.[items=[1],rows=[[1]],inner=Inner.[items=[1],rows=[[1]]]]\nmutate(&r)}}", .{ reference, expression });
        defer allocator.free(source);
        var module = try Module.init(allocator, "reference-field-inference-capability.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(!result.lowering_complete);
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(Module.Diagnostic.Tag.immutable_assignment, module.diagnostics.items[0].tag);
    };
}

test "reference field inference preserves readonly array capabilities under OOM" {
    try testReferenceFieldInferenceCapabilities(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceFieldInferenceCapabilities, .{});
}

fn testOrdinaryFieldBorrowQueries(allocator: std.mem.Allocator) !void {
    const cases = [_]struct { expression: []const u8, integer: bool = true, diagnostic: ?Module.Diagnostic.Tag = null }{
        .{ .expression = "{let box=make()\nbox.inner.read()}" },
        .{ .expression = "{let mut box=make()\nbox.inner.add(99)}", .integer = false },
        .{ .expression = "{let boxes:[]mut Outer=[make()]\nboxes[0].inner.add(99)}", .integer = false },
        .{ .expression = "{let mut boxes:[]Outer=[make()]\nboxes[0].inner.read()}" },
        .{ .expression = "{let box=make()\nlet p=&box.inner.n\np.*}" },
        .{ .expression = "{let mut box=make()\nlet p:&int=&box.inner.n\np.*}" },
        .{ .expression = "{let mut box=make()\nlet p:&mut int=&box.inner.n\np.*+=1}", .integer = false },
        .{ .expression = "{let boxes:[]mut Outer=[make()]\nlet p:&mut int=&boxes[0].inner.n\np.*+=1}", .integer = false },
        .{ .expression = "{let boxes:[]Outer=[make()]\nlet p:&int=&boxes[0].inner.n\np.*}" },
        .{ .expression = "{let box=make()\nbox.inner.add(99)}", .diagnostic = .immutable_assignment },
        .{ .expression = "{let mut boxes:[]Outer=[make()]\nboxes[0].inner.add(99)}", .diagnostic = .immutable_assignment },
        .{ .expression = "{let mut box=make()\nlet p=&box\np.inner.read()}", .diagnostic = .unsupported_borrow },
        .{ .expression = "{let mut box=make()\nlet p=&box\nlet q=&p.inner.n\n}", .diagnostic = .unsupported_borrow },
        .{ .expression = "make().inner.read()", .diagnostic = .unsupported_borrow },
        .{ .expression = "{let p=&global.inner.n\n}", .diagnostic = .unsupported_borrow },
        .{ .expression = "{let u=U.some[make()]\nlet p=&u.some.inner.n\n}", .diagnostic = .unsupported_borrow },
        .{ .expression = "{let box=make()\nlet p=&box.missing\n}", .diagnostic = .unknown_field },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(allocator, "let Inner=struct{{n:int,let read:(self:&Inner)->int=unknown\nlet add:(self:&mut Inner,n:int)=unknown\n}}\n" ++
            "let Outer=struct{{inner:Inner,}}\nlet U=union{{some:Outer,none,}}\n" ++
            "let make:()->Outer=unknown\nlet global:Outer=unknown\nlet query=@TypeOf({s})", .{case.expression});
        defer allocator.free(source);
        var module = try Module.init(allocator, "ordinary-field-borrow-query.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var ir = Ir.init(allocator);
        defer ir.deinit();
        ir.source_len = @intCast(source.len);
        const count = module.declarations.items.len;
        const declaration = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast;
        const call = module.source.ast.fullCall(declaration.init_node).?;
        const ty = try queryExpression(&module, &ir, call.ast.args[0], &.{}, &.{}, &.{});
        errdefer std.debug.print("ordinary field borrow {s}: {any}\n", .{ case.expression, module.diagnostics.items });
        if (case.diagnostic) |diagnostic| {
            try std.testing.expectEqual(@as(?Ir.TypeId, null), ty);
            try std.testing.expectEqual(diagnostic, module.diagnostics.items[0].tag);
        } else {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expectEqual(if (case.integer) try BodyChecker.defaultIntegerType(&ir) else try ir.internType(.void), ty.?);
        }
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    }
}

test "ordinary field borrow readonly mutable nested receivers and local named references under OOM" {
    try testOrdinaryFieldBorrowQueries(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOrdinaryFieldBorrowQueries, .{});
}

fn testOrdinaryFieldBorrowInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "ordinary-field-borrow-inference.nov",
        \\let Inner=struct{n:int,
        \\let read:(self:&Inner)->int=self.n
        \\let add:(self:&mut Inner,n:int)={self.n+=n}
        \\let cold:(self:&mut Inner,n:int)={self.n+=n}
        \\}
        \\let Outer=struct{inner:Inner,}
        \\let make:()->Outer=Outer.[inner=Inner.[n=1]]
        \\let read:(box:`T)->int=box.inner.read()
        \\let named:(box:`T)->int={let p:&int=&box.inner.n
        \\p.*}
        \\let indexed:(boxes:[]mut `T)->int={let p:&mut int=&boxes[0].inner.n
        \\p.*+=1
        \\boxes[0].inner.read()}
        \\let main:()={let mut box=make()
        \\let n:int=read(box)+named(box)
        \\let boxes:[]mut Outer=[make()]
        \\let m:int=indexed(boxes)
        \\let query=()->int{let ignored:@TypeOf(box.inner.cold(99))={}
        \\let ignored2:@TypeOf(boxes[0].inner.add(99))={}
        \\let ignored3:@TypeOf({let p:&int=&box.inner.n
        \\p.*})=1
        \\ignored3}
        \\@println(n,m,query())}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    errdefer if (module.hasErrors()) std.debug.print("ordinary field inference: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var closures: usize = 0;
    for (result.ir.functions.items) |function| {
        if (!function.is_closure) continue;
        closures += 1;
        try std.testing.expectEqual(@as(usize, 0), function.captures.len);
        for (function.body.?.instructions) |instruction| switch (instruction.op) {
            .borrow_reserve, .borrow_start, .reference_argument, .call, .field_store, .borrow_store => return error.UnexpectedQueryEffect,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 1), closures);
}

test "ordinary field borrow generic inference and capture free queries under OOM" {
    try testOrdinaryFieldBorrowInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOrdinaryFieldBorrowInference, .{});
}

fn testStructuralEqualityQuery(allocator: std.mem.Allocator, source: [:0]const u8, valid: bool) !void {
    var module = try Module.init(allocator, "structural-equality-query.nov", source);
    defer module.deinit();

    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    if (module.source.ast.errors.len != 0) std.debug.print("invalid equality query source: {s}\n", .{source});
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    const declaration_count = module.declarations.items.len;
    const decl = module.getDeclaration(module.lookup("query").?).?;
    const node = module.source.ast.decl(decl.node).ast.init_node;
    const result = try queryExpression(&module, &ir, node, &.{}, &.{}, &.{});
    if (valid) {
        if (module.hasErrors()) std.debug.print("equality query diagnostics: {any}\nsource: {s}\n", .{ module.diagnostics.items, source });
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result != null);
        try std.testing.expect(ir.getType(result.?).? == .boolean);
    } else {
        if (result != null) std.debug.print("unexpected valid equality query: {s}\n", .{source});
        try std.testing.expect(result == null);
        try std.testing.expect(module.hasErrors());
    }
    try std.testing.expectEqual(declaration_count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.equality.items.len);
}

test "structural equality solver readonly aggregate inference and hooks under OOM" {
    for ([_][:0]const u8{
        "let S=struct{x:int,\n@[operator(.equal)]\nlet eq:(a:&S,b:&S)->bool=true\n}\nlet query=[] == @as([]S,[])",
        "let query=[[1.0]] == [[1.0]]",
        "let query=[] != [[1]]",
        "let query=[] == @as([][]int,[])",
        "let query=[] in @as([][][]int,[])",
        "let query=@as([]int,[]) in [[]]",
        "let query={let mut a:[]int=[1]\nlet p=&a\np.* == []}",
        "let query=.[items=[1], flag=true] == .[items=[1], flag=false]",
        "let S=struct{items:[]int,}\nlet query=.[items=[]] == S.[items=[1]]",
        "let S=struct{items:[]int,}\nlet query=S.[items=[1]] != .[items=[]]",
        "let E=enum{one,two,}\nlet query=.one == E.one",
        "let E=enum{one,two,}\nlet query=[.one] == [E.one]",
        "let U=union{none,some:[]int,}\nlet query=.some[[]] == U.some[[1]]",
        "let query=[1] in [[],[1]]",
        "let S=struct{items:[]int,}\nlet query=.[items=[]] in [S.[items=[1]]]",
        "let E=enum{one,two,}\nlet query=.one in [E.one]",
        "let id:(x:`T)->`T=x\nlet query=id([]) == [[1]]",
        "let Box:(T:type)->type=struct{value:T,}\nlet query=.[value=[]] == Box([]int).[value=[1]]",
        "let Box:(T:type)->type=struct{value:T,\n@[operator(.equal)]\nlet eq:(a:@This(),b:@This())->bool=unresolved_body\n}\nlet query=[] == @as([]Box(()->int),[])",
        "let Box:(T:type)->type=struct{value:T,\n@[operator(.equal)]\nlet eq:(a:@This(),b:@This())->bool=unresolved_body\n}\nlet query=@as([]Box(()->int),[]) in [[]]",
        "let S=struct{callback:()->int,\n@[operator(.equal)]\nlet eq:(a:S,b:S)->bool=unresolved_body\n}\nlet query=[] == @as([]S,[])",
        "let U=union{none,some:()->int,\n@[operator(.equal)]\nlet eq:(a:U,b:U)->bool=unresolved_body\n}\nlet query=.none == @as(U,.none)",
        "let E=enum{one,two,\n@[operator(.equal)]\nlet eq:(a:E,b:E)->bool=unresolved_body\n}\nlet query=.one in [E.two]",
        "let S=struct{callback:()->int,\n@[operator(.equal)]\nlet eq:(a:S,b:S)->bool=true\n}\nlet f:()->int=1\nlet query=[S.[callback=f]] == [S.[callback=f]]",
        "let S=struct{callback:()->int,\n@[operator(.equal)]\nlet eq:(a:S,b:S)->bool=true\n}\nlet f:()->int=1\nlet query=S.[callback=f] in [S.[callback=f]]",
    }) |source| {
        try testStructuralEqualityQuery(std.testing.allocator, source, true);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStructuralEqualityQuery, .{ source, true });
    }
}

test "structural equality solver rejects invalid nested equality and ordering under OOM" {
    for ([_][:0]const u8{
        "let query=[] == []",
        "let query=[] in []",
        "let query=[] == @as([][]()->int,[])",
        "let S=struct{callback:()->int,}\nlet query=[] == @as([]S,[])",
        "let U=union{none,some:()->int,}\nlet query=.none == @as(U,.none)",
        "let S=struct{x:int,\n@[operator(.equal)]\nlet eq:(a:&mut S,b:&S)->bool=true\n}\nlet query=[] == @as([]S,[])",
        "let Other=enum{equal,}\nlet S=struct{x:int,\n@[operator(Other.equal)]\nlet eq:(a:S,b:S)->bool=true\n}\nlet query=[] == @as([]S,[])",
        "let f:()->int=1\nlet query=[f] == [f]",
        "let f:()->int=1\nlet query=f in [f]",
        "let S=struct{callback:()->int,}\nlet f:()->int=1\nlet query=S.[callback=f] == S.[callback=f]",
        "let query={let x=1\nlet p=&x\np == p}",
        "let query=[1] < [2]",
        "let query={let r=1..3\nr == r}",
        "let query=[1] in [2]",
        "let E=enum{one,two,}\nlet query=.missing == E.one",
        "let query=.[x=1] >= .[x=1]",
        "let A=struct{x:int,}\nlet B=struct{x:int,}\nlet query=A.[x=1] == B.[x=1]",
        "let A=struct{x:int,}\nlet B=struct{x:int,}\nlet query=A.[x=1] in [B.[x=1]]",
        "let S=struct{x:int,\n@[operator(.equal)]\nlet eq:(a:S,b:S)->int=1\n}\nlet query=S.[x=1] == S.[x=1]",
        "let S=struct{x:int,\n@[operator(.equal)]\nlet eq:(a:S)->bool=true\n}\nlet query=S.[x=1] in [S.[x=1]]",
    }) |source| {
        try testStructuralEqualityQuery(std.testing.allocator, source, false);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStructuralEqualityQuery, .{ source, false });
    }
}

fn testColdNestedEqualityQuery(allocator: std.mem.Allocator, outer: []const u8, expression: []const u8, hooked: bool) !void {
    const source = try std.fmt.allocPrintSentinel(allocator, "let Inner=struct{{f:()->int,\n{s}}}\n{s}\nlet query:(a:Outer)->@TypeOf({s})=true", .{
        if (hooked) "@[operator(.equal)]\nlet equal:(a:Inner,b:Inner)->bool=unresolved_body\n" else "",
        outer,
        expression,
    }, 0);
    defer allocator.free(source);
    var module = try Module.init(allocator, "cold-nested-equality-query.nov", source);
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const declaration_count = module.declarations.items.len;
    const id = module.lookup("query").?;
    // Query the signature directly: constructing values first would warm Inner's
    // layout and hide incomplete nested-record traversal in the query validator.
    const ty = try queryFunction(&module, &ir, .{ .module = &module, .id = id }, module.getDeclaration(id).?.name_span);
    if (hooked) {
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(ty != null);
        const signature = ir.getType(ty.?).?.function;
        try std.testing.expect(ir.getType(signature.result).? == .boolean);
    } else {
        try std.testing.expect(ty == null);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.operator_not_supported, module.diagnostics.items[0].tag);
    }
    try std.testing.expectEqual(declaration_count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.equality.items.len);
}

test "structural equality signature queries complete cold nested layouts unless hooked under OOM" {
    for ([_]struct { outer: []const u8, expression: []const u8 }{
        .{ .outer = "let Outer=struct{x:Inner,}", .expression = "a == a" },
        .{ .outer = "let Outer=struct{items:[]Inner,}", .expression = "a in [a]" },
        .{ .outer = "let Outer=union{none,some:Inner,}", .expression = "a == a" },
    }) |case| {
        for ([_]bool{ false, true }) |hooked| {
            try testColdNestedEqualityQuery(std.testing.allocator, case.outer, case.expression, hooked);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testColdNestedEqualityQuery, .{ case.outer, case.expression, hooked });
        }
    }
}

fn testStructuralEqualityInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "structural-equality-inference.nov",
        \\let Box:(T:type)->type=struct{value:T,}
        \\let same:(a:`T,b:`T)->bool=a == b
        \\let different:(a:`T,b:`T)->bool=a != b
        \\let member:(a:`T,items:[]`T)->bool=a in items
        \\let identity:(x:`T)->`T=x
        \\let f:()->bool={let a=Box([]int).[value=[1]]
        \\let x=same(identity([]),[[1]])
        \\let y=different(a,Box([]int).[value=[]])
        \\let z=member(a,[a])
        \\let t:@TypeOf(same(a,a))=true
        \\x and y and z and t}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("equality inference diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

test "structural equality solver generic equality and membership inference under OOM" {
    try testStructuralEqualityInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStructuralEqualityInference, .{});
}

fn testClearInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "clear-inference.nov",
        \\let R=struct{items:[]mut int,}
        \\let index:()->int=0
        \\let clear:(p:&mut `T)=@clear(p.*)
        \\let f:()={let mut r=R.[items=[1]]
        \\let mut nested:[]mut []mut int=[[1]]
        \\let q:@TypeOf(@clear(r.items))={}
        \\let n:@TypeOf(@clear(nested[index()]))={}
        \\let read=(){let t:@TypeOf(@clear(r.items))={}
        \\}
        \\read()
        \\let mut a=[1]
        \\let p=&a
        \\let ref_query:@TypeOf(@clear(p.*))={}
        \\clear(&a)}
    );
    defer module.deinit();

    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var clears: usize = 0;
    var calls: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .array_clear => clears += 1,
            .call => calls += 1,
            .capture_cell, .capture_value, .array_set => return error.UnexpectedQueryEffect,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 1), clears);
    try std.testing.expectEqual(@as(usize, 2), calls);
}

test "clear generic inference and field TypeOf are metadata only under OOM" {
    try testClearInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testClearInference, .{});
}

test "clear query validates mutable array places without executable effects" {
    var module = try Module.init(std.testing.allocator, "clear-query-engine.nov",
        \\let mut items:[]mut int=[1]
        \\let query=@TypeOf(@clear(items))
    );
    defer module.deinit();
    errdefer std.debug.print("clear query diagnostics: {any}\n", .{module.diagnostics.items});
    var ir = Ir.init(std.testing.allocator);
    defer ir.deinit();
    const declaration = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast;
    const call = module.source.ast.fullCall(declaration.init_node).?;
    const ty = (try queryExpression(&module, &ir, call.ast.args[0], &.{}, &.{}, &.{})).?;
    try std.testing.expect(ir.getType(ty).? == .void);
    try std.testing.expect(!module.hasErrors());
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
}

test "clear query and executable storage shapes agree" {
    const cases = [_]struct { params: []const u8 = "", setup: []const u8 = "", place: []const u8, supported: bool }{
        .{ .params = "p:&mut R", .place = "p.*.a[0]", .supported = false },
        .{ .params = "p:&mut R", .place = "p.a[0]", .supported = false },
        .{ .params = "p:&mut R", .place = "p.a", .supported = true },
        .{ .setup = "let mut r=R.[a=[[1]]]\n", .place = "r.a[0]", .supported = true },
        .{ .setup = "let mut rows=[R.[a=[[1]]]]\n", .place = "rows[0].a", .supported = false },
        .{ .setup = "let mut rows=[R.[a=[[1]]]]\n", .place = "rows[0].a[0]", .supported = false },
        .{ .params = "p:&mut R", .place = "p.*.a", .supported = true },
        .{ .params = "p:&mut []mut []mut int", .place = "p.*[0]", .supported = true },
    };
    for (cases) |case| for ([_]bool{ false, true }) |query| {
        const expression = try std.fmt.allocPrint(std.testing.allocator, "{s}@clear({s}){s}\n", .{ if (query) "let q:@TypeOf(" else "", case.place, if (query) ")={}" else "" });
        defer std.testing.allocator.free(expression);
        const source = try std.fmt.allocPrint(std.testing.allocator, "let R=struct{{a:[]mut []mut int,}}\nlet f:({s})={{\n{s}{s}}}\n", .{ case.params, case.setup, expression });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "clear-shape-parity.nov", source);
        defer module.deinit();
        try std.testing.expect(!module.hasErrors());
        var result = try Lowering.lower(&module);
        defer result.deinit();
        if (!case.supported) {
            try std.testing.expect(!result.lowering_complete);
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_assignment_target, module.diagnostics.items[0].tag);
            continue;
        }
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
        var clears: usize = 0;
        for (result.ir.functions.items) |function| {
            const body = function.body orelse continue;
            for (body.instructions) |instruction| switch (instruction.op) {
                .array_clear => clears += 1,
                .array_set, .borrow_store, .field_store, .capture_cell, .capture_value => if (query) return error.UnexpectedQueryEffect,
                else => {},
            };
        }
        try std.testing.expectEqual(@as(usize, if (query) 0 else 1), clears);
    };
}

test "clear query rejects invalid places types and arity" {
    const cases = [_]struct { operand: []const u8, diagnostic: Module.Diagnostic.Tag }{
        .{ .operand = "{let a=[1]\n@clear(a)}", .diagnostic = .immutable_assignment },
        .{ .operand = "{let mut n=1\n@clear(n)}", .diagnostic = .expression_type_mismatch },
        .{ .operand = "@clear([1])", .diagnostic = .unsupported_assignment_target },
        .{ .operand = "{let mut a=[1]\nlet p=&a\n@clear(p)}", .diagnostic = .immutable_assignment },
        .{ .operand = "{let mut a=[1]\nlet mut p=&a\n@clear(p)}", .diagnostic = .expression_type_mismatch },
        .{ .operand = "{let a=[1]\nlet p=&a\n@clear(p.*)}", .diagnostic = .immutable_assignment },
        .{ .operand = "@clear()", .diagnostic = .argument_count_mismatch },
        .{ .operand = "@clear([1],[2])", .diagnostic = .argument_count_mismatch },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let query=@TypeOf({s})", .{case.operand});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "clear-query-invalid.nov", source);
        defer module.deinit();
        try std.testing.expect(!module.hasErrors());
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        const declaration = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast;
        const call = module.source.ast.fullCall(declaration.init_node).?;
        try std.testing.expectEqual(@as(?Ir.TypeId, null), try queryExpression(&module, &ir, call.ast.args[0], &.{}, &.{}, &.{}));
        try std.testing.expect(module.diagnostics.items.len != 0);
        try std.testing.expectEqual(case.diagnostic, module.diagnostics.items[0].tag);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    }
}

const OperatorQueryResult = enum { nominal, boolean, unit, integer, float, string, function, invalid };

fn testNominalOperatorQuery(allocator: std.mem.Allocator, source: [:0]const u8, expected: OperatorQueryResult) !void {
    var module = try Module.init(allocator, "nominal-operator-query.nov", source);
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(source.len);
    if (module.source.ast.errors.len != 0) std.debug.print("invalid operator query source: {s}\n", .{source});
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    const declarations = module.declarations.items.len;
    defer std.debug.assert(module.declarations.items.len == declarations);
    defer std.debug.assert(ir.functions.items.len == 0);
    defer std.debug.assert(ir.local_generic_instances.items.len == 0);
    const decl = module.getDeclaration(module.lookup("query").?).?;
    const node = module.source.ast.decl(decl.node).ast.init_node;
    const result = try queryExpression(&module, &ir, node, &.{}, &.{}, &.{});
    if (expected == .invalid) {
        try std.testing.expect(result == null);
        try std.testing.expect(module.hasErrors());
        return;
    }
    if (module.hasErrors()) std.debug.print("operator query diagnostics: {any}\nsource: {s}\n", .{ module.diagnostics.items, source });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result != null);
    const ty = ir.getType(result.?).?;
    try std.testing.expect(switch (expected) {
        .nominal => ty == .record or ty == .enumeration,
        .boolean => ty == .boolean,
        .unit => ty == .void,
        .integer => ty == .integer,
        .float => ty == .float,
        .string => ty == .string,
        .function => ty == .function,
        .invalid => unreachable,
    });
}

test "nominal operator solver readonly hooks and compound assignments under OOM" {
    for ([_]struct { hook: []const u8, expression: []const u8, result: OperatorQueryResult = .nominal }{
        .{ .hook = "add", .expression = "x+x" },
        .{ .hook = "sub", .expression = "x-x" },
        .{ .hook = "mul", .expression = "x*x" },
        .{ .hook = "div", .expression = "x/x" },
        .{ .hook = "rem", .expression = "x%x" },
        .{ .hook = "bit_and", .expression = "x & x" },
        .{ .hook = "bit_or", .expression = "x | x" },
        .{ .hook = "bit_xor", .expression = "x ^ x" },
        .{ .hook = "neg", .expression = "let result=-x\nresult" },
        .{ .hook = "less_than", .expression = "x<x", .result = .boolean },
        .{ .hook = "less_than", .expression = "x>x", .result = .boolean },
        .{ .hook = "less_than", .expression = "x<=x", .result = .boolean },
        .{ .hook = "less_than", .expression = "x>=x", .result = .boolean },
        .{ .hook = "add", .expression = "x+=x", .result = .unit },
        .{ .hook = "sub", .expression = "x-=x", .result = .unit },
        .{ .hook = "mul", .expression = "x*=x", .result = .unit },
        .{ .hook = "div", .expression = "x/=x", .result = .unit },
        .{ .hook = "rem", .expression = "x%=x", .result = .unit },
    }) |case| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let Box:(T:type)->type=struct{{value:T,\n@[operator(.{s})]\nlet hook:(a:&@This(){s})->{s}=unresolved_body\n}}\nlet query={{let mut x=Box(int).[value=1]\n{s}}}", .{ case.hook, if (std.mem.eql(u8, case.hook, "neg")) "" else ",b:&@This()", if (case.result == .boolean) "bool" else "@This()", case.expression }, 0);
        defer std.testing.allocator.free(source);
        try testNominalOperatorQuery(std.testing.allocator, source, case.result);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, case.result });
    }
}

test "readonly ref operator solver normalized signatures and contextual operands" {
    for ([_]struct { source: [:0]const u8, result: OperatorQueryResult }{
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:&S,b:&u8)->str=unresolved\n}\nlet query=S.[x=1]+2", .result = .string },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:&u8,b:&S)->str=unresolved\n}\nlet query=2+S.[x=1]", .result = .string },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:S,b:&bool)->int=unresolved\n}\nlet query=S.[x=1]+true", .result = .integer },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:&S,b:int)->S=unresolved\n}\nlet query={let mut s=S.[x=1]\ns+=2}", .result = .unit },
        .{ .source = "let E=enum{one,two,@[operator(.add)]\nlet hook:(a:&E,b:&E)->E=unresolved\n}\nlet query=.one+E.two", .result = .nominal },
        .{ .source = "let E=enum{one,two,@[operator(.less_than)]\nlet hook:(a:&u8,b:&E)->bool=unresolved\n}\nlet query=E.one<=2", .result = .boolean },
        .{ .source = "let S=struct{x:int,@[operator(.equal)]\nlet hook:(a:&S,b:&u8)->bool=unresolved\n}\nlet query=S.[x=1]!=2", .result = .boolean },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:&S,b:&u8)->str=unresolved\n}\nlet combine:(a:`T,b:`U)->`R=a+b\nlet query=combine(S.[x=1],@as(u8,2))", .result = .string },
        .{ .source = "let Box:(T:type)->type=struct{x:T,@[operator(.add)]\nlet hook:(a:&@This(),b:&@This())->@This()=unresolved\n}\nlet query=Box(int).[x=1]+Box(bool).[x=true]", .result = .invalid },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:&mut S,b:S)->S=unresolved\n}\nlet query=S.[x=1]+S.[x=2]", .result = .invalid },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:S,b:&mut int)->S=unresolved\n}\nlet query=S.[x=1]+2", .result = .invalid },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:&S,b:S)->&S=unresolved\n}\nlet query=S.[x=1]+S.[x=2]", .result = .invalid },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet value:(a:S,b:int)->str=unresolved\n@[operator(.add)]\nlet ref:(a:&S,b:&int)->str=unresolved\n}\nlet query=S.[x=1]+2", .result = .invalid },
    }) |case| try testNominalOperatorQuery(std.testing.allocator, case.source, case.result);
}

test "readonly ref operator frontend TypeOf snapshots stay effect free under OOM" {
    const source =
        "let Box:(T:type)->type=struct{x:T,@[operator(.add)]\nlet hook:(a:&@This(),b:&u8)->str=unresolved_body\n}\n" ++
        "let touch:()->Box(int)=@panic(\"TypeOf must not demand this body\")\n" ++
        "let query=@as(@TypeOf(touch()+2),\"ok\")\n" ++
        "let main:()->str=@as(@TypeOf(touch()+2),\"ok\")";
    try testNominalOperatorQuery(std.testing.allocator, source, .string);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.string });
    try testOperatorReviewLowering(std.testing.allocator, source);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOperatorReviewLowering, .{source});
}

test "readonly ref operator frontend rejects normalized duplicates and reference source operands under OOM" {
    for ([_][:0]const u8{
        "let S=struct{@[operator(.add)]\nlet first:(a:S,b:int)->str=unresolved\n@[operator(.add)]\nlet second:(a:&S,b:&int)->bool=unresolved\n}\nlet query=@as(@TypeOf(S.[]+2),\"bad\")",
        "let Box:(T:type)->type=struct{x:T,@[operator(.add)]\nlet first:(a:&@This(),b:T)->str=unresolved\n@[operator(.add)]\nlet second:(a:@This(),b:&T)->bool=unresolved\n}\nlet query=Box(int).[x=1]+2",
        "let S=struct{@[operator(.add)]\nlet hook:(a:&S,b:&S)->S=unresolved\n}\nlet query={let s=S.[]\nlet r=&s\nr+r}",
        "let S=struct{@[operator(.add)]\nlet hook:(a:&S,b:&int)->S=unresolved\n}\nlet query={let n=1\nS.[]+(&n)}",
        "let S=struct{@[operator(.add)]\nlet hook:(a:&int,b:&S)->S=unresolved\n}\nlet query={let n=1\n(&n)+S.[]}",
        "let S=struct{@[operator(.add)]\nlet hook:(a:&S,b:&S)->S=unresolved\n}\nlet query={let s=S.[]\ns+(&s)}",
    }) |source| {
        try testNominalOperatorQuery(std.testing.allocator, source, .invalid);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.invalid });
    }
}

test "readonly ref operator solver contextual callbacks and literal inference under OOM" {
    const source = "let Box:(T:type)->type=struct{x:T,@[operator(.add)]\nlet hook:(a:&@This(),b:&u8)->str=unresolved\n}\nlet apply:(f:(`T)->`U,x:`T)->`U=unresolved\nlet query=apply((a){a+2},Box(int).[x=1])";
    try testNominalOperatorQuery(std.testing.allocator, source, .string);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.string });
}

test "readonly ref operator solver nested membership and extrema queries under OOM" {
    const membership = "let Box:(T:type)->type=struct{callback:T,@[operator(.equal)]\nlet eq:(a:&@This(),b:&@This())->bool=unresolved\n}\nlet query=@as([]Box(()->int),[]) in [[]]";
    try testStructuralEqualityQuery(std.testing.allocator, membership, true);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStructuralEqualityQuery, .{ membership, true });
    const extrema = "let Box:(T:type)->type=struct{x:T,@[operator(.less_than)]\nlet less:(a:&@This(),b:@This())->bool=unresolved\n}\nlet expected:Box(u8)\nlet query=@max([.[x=1],Box(u8).[x=2]])";
    try testMinMaxQuery(std.testing.allocator, extrema, true);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMinMaxQuery, .{ extrema, true });
}

test "nominal operator solver exact signatures unsupported protocols and scalar constraints under OOM" {
    for ([_]struct { source: [:0]const u8, result: OperatorQueryResult = .invalid }{
        .{ .source = "let S=struct{x:int,}\nlet query=S.[x=1]+S.[x=2]" },
        .{ .source = "let S=struct{x:int,\n@[operator(.add)]\nlet hook:(a:&S,b:&S)->S=unresolved\n}\nlet query=S.[x=1]+S.[x=2]", .result = .nominal },
        .{ .source = "let S=struct{x:int,\n@[operator(.add)]\nlet hook:(a:S,b:S)->int=unresolved\n}\nlet query=S.[x=1]+S.[x=2]", .result = .integer },
        .{ .source = "let S=struct{x:int,\n@[operator(.less_than)]\nlet hook:(a:S,b:S)->S=unresolved\n}\nlet query=S.[x=1]<S.[x=2]" },
        .{ .source = "let S=struct{x:int,\n@[operator(.neg)]\nlet hook:(a:S,b:S)->S=unresolved\n}\nlet query=-S.[x=1]" },
        .{ .source = "let Other=enum{add,}\nlet S=struct{x:int,\n@[operator(Other.add)]\nlet hook:(a:S,b:S)->S=unresolved\n}\nlet query=S.[x=1]+S.[x=2]" },
        .{ .source = "let S=struct{x:int,\n@[operator(.bit_xor)]\nlet hook:(a:S,b:S)->S=unresolved\n}\nlet query=~S.[x=1]" },
        .{ .source = "let A=struct{x:int,}\nlet B=struct{x:int,}\nlet query=A.[x=1]+B.[x=2]" },
        .{ .source = "let query=true+false" },
        .{ .source = "let query=1.0%2.0" },
        .{ .source = "let query=1.0 & 2.0" },
        .{ .source = "let query=\"a\" < \"b\"" },
        .{ .source = "let query=1+2", .result = .integer },
        .{ .source = "let query=1.0/2.0", .result = .float },
        .{ .source = "let query=\"a\"+\"b\"", .result = .string },
    }) |case| {
        try testNominalOperatorQuery(std.testing.allocator, case.source, case.result);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ case.source, case.result });
    }
}

test "nominal operator solver readonly TypeOf contextual operands and closure queries under OOM" {
    for ([_]struct { source: [:0]const u8, result: OperatorQueryResult }{
        .{ .source = "let E=enum{one,two,\n@[operator(.add)]\nlet hook:(a:E,b:E)->E=unresolved\n}\nlet query=.one+E.two", .result = .nominal },
        .{ .source = "let E=enum{one,two,\n@[operator(.less_than)]\nlet hook:(a:E,b:E)->bool=unresolved\n}\nlet query=E.one>=.two", .result = .boolean },
        .{ .source = "let U=union{none,some:int,\n@[operator(.add)]\nlet hook:(a:U,b:U)->U=unresolved\n}\nlet query=U.some[1]+.none", .result = .nominal },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.add)]\nlet hook:(a:@This(),b:@This())->@This()=unresolved\n}\nlet query={let x=Box(int).[value=1]\nlet f=(a:Box(int)){a+a}\nf(x)}", .result = .nominal },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.add)]\nlet hook:(a:@This(),b:@This())->@This()=unresolved\n}\nlet apply:(f:(`T)->`U,x:`T)->`U=unresolved\nlet query=apply((a){a+a},Box(int).[value=1])", .result = .nominal },
        .{ .source = "let S=struct{x:int,\n@[operator(.add)]\nlet hook:(a:S,b:S)->S=unresolved\n}\nlet query=@as(@TypeOf(S.[x=1]+S.[x=2]),S.[x=3])", .result = .nominal },
        .{ .source = "let S=struct{x:int,\n@[operator(.add)]\nlet hook:(a:S,b:S)->int=unresolved\n}\nlet query={let x=S.[x=1]\nlet f=(a:S){a+a}\nf(x)}", .result = .integer },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.add)]\nlet hook:(a:@This(),b:@This())->@This()=unresolved\n}\nlet query=Box(int).[value=1]+Box(bool).[value=true]", .result = .invalid },
    }) |case| {
        try testNominalOperatorQuery(std.testing.allocator, case.source, case.result);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ case.source, case.result });
    }
}

test "nominal operator solver expected results contextualize shorthand operands under OOM" {
    const payload_source = "let U=union{none,some:int,\n@[operator(.add)]\nlet hook:(a:U,b:U)->U=unresolved\n}\nlet query=@as(@TypeOf(@as(U,.some[1]+.none)),.some[2])";
    try testNominalOperatorQuery(std.testing.allocator, payload_source, .nominal);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ payload_source, OperatorQueryResult.nominal });
    for ([_]struct { hook: []const u8, expression: []const u8 }{
        .{ .hook = "add", .expression = ".one+.two" },
        .{ .hook = "sub", .expression = ".one-.two" },
        .{ .hook = "mul", .expression = ".one*.two" },
        .{ .hook = "div", .expression = ".one/.two" },
        .{ .hook = "rem", .expression = ".one%.two" },
        .{ .hook = "bit_and", .expression = ".one & .two" },
        .{ .hook = "bit_or", .expression = ".one | .two" },
        .{ .hook = "bit_xor", .expression = ".one ^ .two" },
        .{ .hook = "neg", .expression = "-.one" },
        .{ .hook = "add", .expression = ".one+.two+.one" },
    }) |case| {
        for ([_][]const u8{ "enum{one,two,", "union{one,two," }) |container| {
            const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let E={s}\n@[operator(.{s})]\nlet hook:(a:E{s})->E=unresolved\n}}\nlet query=@as(@TypeOf(@as(E,{s})),.one)", .{ container, case.hook, if (std.mem.eql(u8, case.hook, "neg")) "" else ",b:E", case.expression }, 0);
            defer std.testing.allocator.free(source);
            try testNominalOperatorQuery(std.testing.allocator, source, .nominal);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.nominal });
        }
    }
    for ([_][:0]const u8{
        "let E=enum{one,two,\n@[operator(.add)]\nlet hook:(a:E,b:E)->E=unresolved\n}\nlet Other=enum{one,two,\n@[operator(.add)]\nlet hook:(a:Other,b:Other)->Other=unresolved\n}\nlet query=@as(E,Other.one+.two)",
        "let E=enum{one,two,\n@[operator(.neg)]\nlet hook:(a:E)->E=unresolved\n}\nlet Other=enum{one,two,\n@[operator(.neg)]\nlet hook:(a:Other)->Other=unresolved\n}\nlet query=@as(E,-Other.one)",
        "let E=enum{one,two,\n@[operator(.add)]\nlet hook:(a:E,b:E)->E=unresolved\n}\nlet query=@as(E,.one+.missing)",
        "let E=enum{one,two,\n@[operator(.less_than)]\nlet hook:(a:E,b:E)->bool=unresolved\n}\nlet query=@as(E,.one<.two)",
        "let E=enum{one,two,}\nlet query=@as(E,~.one)",
    }) |source| {
        try testNominalOperatorQuery(std.testing.allocator, source, .invalid);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.invalid });
    }
}

fn testNominalOperatorInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "nominal-operator-inference.nov",
        \\let Box:(T:type)->type=struct{value:T,
        \\@[operator(.add)]
        \\let add:(a:@This(),b:@This())->@This()=a
        \\@[operator(.neg)]
        \\let neg:(a:@This())->@This()=a
        \\@[operator(.less_than)]
        \\let less:(a:@This(),b:@This())->bool=false
        \\}
        \\let sum:(a:`T,b:`T)->`T=a+b
        \\let negative:(a:`T)->`T= -a
        \\let ordered:(a:`T,b:`T)->bool=a>=b
        \\let apply:(f:(`T)->`U,x:`T)->`U=f(x)
        \\let main:()->bool={let mut x=Box(int).[value=1]
        \\let y=sum(x,x)
        \\let z=negative(y)
        \\let inferred=(a:Box(int)){a+a}
        \\let contextual:(Box(int))->Box(int)=(a){-a}
        \\let q=apply((a){a+a},x)
        \\let t:@TypeOf(apply((a){a>=a},x))=true
        \\let n:@TypeOf(sum(x,x))=x
        \\x+=inferred(contextual(q))
        \\ordered(z,n) and t}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("nominal operator inference diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

test "nominal operator solver generic contextual inferred closures and TypeOf under OOM" {
    try testNominalOperatorInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorInference, .{});
}

test "mixed operator solver ordered signatures arbitrary results and readonly OOM" {
    for ([_]struct { source: [:0]const u8, result: OperatorQueryResult }{
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:S,b:int)->str=unresolved\n}\nlet query=S.[x=1]+2", .result = .string },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:int,b:S)->str=unresolved\n}\nlet query=2+S.[x=1]", .result = .string },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:S,b:u8)->str=unresolved\n}\nlet query=S.[x=1]+2", .result = .string },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet integer:(a:S,b:int)->str=unresolved\n@[operator(.add)]\nlet boolean:(a:S,b:bool)->int=unresolved\n}\nlet query=S.[x=1]+true", .result = .integer },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet integer:(a:S,b:int)->str=unresolved\n@[operator(.add)]\nlet byte:(a:S,b:u8)->bool=unresolved\n}\nlet query=S.[x=1]+2", .result = .string },
        .{ .source = "let S=struct{x:int,@[operator(.neg)]\nlet hook:(a:S)->[]int=unresolved\n}\nlet query=@len(-S.[x=1])", .result = .integer },
        .{ .source = "let R=struct{value:bool,}\nlet S=struct{x:int,@[operator(.add)]\nlet hook:(a:S,b:int)->R=unresolved\n}\nlet query={let value=S.[x=1]+2\nvalue.value}", .result = .boolean },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet integer:(a:S,b:int)->str=unresolved\n@[operator(.add)]\nlet byte:(a:S,b:u8)->bool=unresolved\n}\nlet query=@as(bool,S.[x=1]+2)", .result = .invalid },
        .{ .source = "let E=enum{one,two,}\nlet S=struct{x:int,@[operator(.add)]\nlet first:(a:S,b:E)->str=unresolved\n@[operator(.add)]\nlet second:(a:S,b:S)->int=unresolved\n}\nlet query=S.[x=1]+.one", .result = .invalid },
        .{ .source = "let S=struct{x:int,@[operator(.less_than)]\nlet hook:(a:int,b:S)->bool=unresolved\n}\nlet query=S.[x=1]>2", .result = .boolean },
        .{ .source = "let S=struct{x:int,@[operator(.less_than)]\nlet hook:(a:int,b:S)->bool=unresolved\n}\nlet query=S.[x=1]<=2", .result = .boolean },
        .{ .source = "let S=struct{x:int,@[operator(.less_than)]\nlet hook:(a:S,b:int)->bool=unresolved\n}\nlet query=S.[x=1]>=2", .result = .boolean },
        .{ .source = "let S=struct{x:int,@[operator(.equal)]\nlet hook:(a:S,b:int)->bool=unresolved\n}\nlet query=S.[x=1]!=2", .result = .boolean },
        .{ .source = "let S=struct{x:int,@[operator(.equal)]\nlet hook:(a:int,b:S)->bool=unresolved\n}\nlet query=2==S.[x=1]", .result = .boolean },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:S,b:int)->S=unresolved\n}\nlet query={let mut s=S.[x=1]\ns+=2}", .result = .unit },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:S,b:int)->str=unresolved\n}\nlet query={let mut s=S.[x=1]\ns+=2}", .result = .invalid },
        .{ .source = "let S=struct{x:int,@[operator(.equal)]\nlet hook:(a:S,b:int)->bool=unresolved\n}\nlet query=S.[x=1] in [2]", .result = .invalid },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:S,b:int)->str=unresolved\n}\nlet query=@as(int,S.[x=1]+2)", .result = .invalid },
        .{ .source = "let S=struct{x:int,@[operator(.add)]\nlet hook:(a:S,b:int)->str=unresolved\n}\nlet query=2+S.[x=1]", .result = .invalid },
    }) |case| {
        try testNominalOperatorQuery(std.testing.allocator, case.source, case.result);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ case.source, case.result });
    }
}

fn testMixedOperatorInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "mixed-operator-inference.nov",
        \\let S=struct{x:int,
        \\@[operator(.add)]
        \\let add:(a:S,b:int)->str="mixed"
        \\@[operator(.neg)]
        \\let neg:(a:S)->int=a.x
        \\}
        \\let combine:(a:`T,b:`U)->`R=a+b
        \\let apply:(f:(`T)->`U,x:`T)->`U=f(x)
        \\let main:()->str={let x=S.[x=1]
        \\let direct=combine(x,2)
        \\let inferred=(a:S){a+2}
        \\let callback=apply((a){a+2},x)
        \\let negative=apply((a){-a},x)
        \\let q:@TypeOf(combine(x,2))=direct
        \\inferred(x)+callback+q}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("mixed inference diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

test "mixed operator solver generic independent operands results callbacks and OOM" {
    try testMixedOperatorInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMixedOperatorInference, .{});
}

fn testOperatorReviewLowering(allocator: std.mem.Allocator, source: [:0]const u8) !void {
    var module = try Module.init(allocator, "operator-review.nov", source);
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("operator review diagnostics: {any}\nsource: {s}\n", .{ module.diagnostics.items, source });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

test "mixed operator review contextual self equality paired readonly and lowering OOM" {
    for ([_][]const u8{
        "",
        "@[operator(.equal)]\nlet mixed:(a:S,b:int)->bool=true\n",
        "@[operator(.equal)]\nlet mixed:(a:S,b:int)->bool=true\n@[operator(.equal)]\nlet same:(a:S,b:S)->bool=true\n",
    }) |hooks| {
        for ([_][]const u8{ "S.[x=1]==.[x=1]", ".[x=1]!=S.[x=1]" }) |expression| {
            const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let S=struct{{x:int,\n{s}}}\nlet query=@as(@TypeOf({s}),true)\nlet main:()->bool={{let ordinary={s}\nlet queried:@TypeOf({s})=ordinary\nqueried}}", .{ hooks, expression, expression, expression }, 0);
            defer std.testing.allocator.free(source);
            try testNominalOperatorQuery(std.testing.allocator, source, .boolean);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.boolean });
            try testOperatorReviewLowering(std.testing.allocator, source);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOperatorReviewLowering, .{source});
        }
    }
}

test "mixed operator review enum union equality shorthand paired readonly and lowering OOM" {
    for ([_][]const u8{
        "",
        "@[operator(.equal)]\nlet mixed:(a:S,b:int)->bool=true\n",
        "@[operator(.equal)]\nlet mixed:(a:S,b:int)->bool=true\n@[operator(.equal)]\nlet same:(a:S,b:S)->bool=true\n",
    }) |hooks| {
        for ([_]struct { kind: []const u8, fields: []const u8, known: []const u8, shorthand: []const u8 }{
            .{ .kind = "enum", .fields = "one,two,", .known = "S.one", .shorthand = ".one" },
            .{ .kind = "union", .fields = "none,some:int,", .known = "S.some[1]", .shorthand = ".some[1]" },
            .{ .kind = "union", .fields = "none,some:int,", .known = "S.none[]", .shorthand = ".none[]" },
        }) |case| {
            for ([_][]const u8{ "==", "!=" }) |op| {
                for ([_]bool{ false, true }) |reverse| {
                    const lhs = if (reverse) case.shorthand else case.known;
                    const rhs = if (reverse) case.known else case.shorthand;
                    const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let S={s}{{{s}\n{s}}}\nlet query=@as(@TypeOf({s}{s}{s}),true)\nlet main:()->bool={{let ordinary={s}{s}{s}\nlet queried:@TypeOf({s}{s}{s})=ordinary\nqueried}}", .{ case.kind, case.fields, hooks, lhs, op, rhs, lhs, op, rhs, lhs, op, rhs }, 0);
                    defer std.testing.allocator.free(source);
                    try testNominalOperatorQuery(std.testing.allocator, source, .boolean);
                    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.boolean });
                    try testOperatorReviewLowering(std.testing.allocator, source);
                    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOperatorReviewLowering, .{source});
                }
            }
        }
    }
}

test "mixed operator review grouped equality shorthand readonly effects and OOM" {
    for ([_][]const u8{ "", "@[operator(.equal)]\nlet mixed:(a:S,b:int)->bool=true\n" }) |hooks| {
        for ([_]struct { kind: []const u8, fields: []const u8, known: []const u8, shorthand: []const u8 }{
            .{ .kind = "struct", .fields = "x:int,", .known = "S.[x=1]", .shorthand = ".[x=1]" },
            .{ .kind = "enum", .fields = "one,two,", .known = "S.one", .shorthand = ".one" },
            .{ .kind = "union", .fields = "none,some:int,", .known = "S.some[1]", .shorthand = ".some[1]" },
            .{ .kind = "union", .fields = "none,some:int,", .known = "S.none[]", .shorthand = ".none[]" },
        }) |case| {
            for (0..5) |wrapper| {
                const grouped = switch (wrapper) {
                    0 => try std.fmt.allocPrint(std.testing.allocator, "{{{s}}}", .{case.shorthand}),
                    1 => try std.fmt.allocPrint(std.testing.allocator, "{{{{{s}}}}}", .{case.shorthand}),
                    2 => try std.fmt.allocPrint(std.testing.allocator, "{{touch()\n{s}}}", .{case.shorthand}),
                    3 => try std.fmt.allocPrint(std.testing.allocator, "if true {{touch()\n{s}}} else {{{s}}}", .{ case.shorthand, case.known }),
                    4 => try std.fmt.allocPrint(std.testing.allocator, "match true{{true=>{{touch()\n{s}}}\nfalse=>{s}}}", .{ case.shorthand, case.known }),
                    else => unreachable,
                };
                defer std.testing.allocator.free(grouped);
                for ([_][]const u8{ "==", "!=" }) |op| {
                    for ([_]bool{ false, true }) |reverse| {
                        const lhs = if (reverse) grouped else case.known;
                        const rhs = if (reverse) case.known else grouped;
                        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let S={s}{{{s}\n{s}}}\nlet touch:()=@panic(\"TypeOf must not execute effects\")\nlet query=@as(@TypeOf({s}{s}{s}),true)\nlet main:()->bool=@as(@TypeOf({s}{s}{s}),true)", .{ case.kind, case.fields, hooks, lhs, op, rhs, lhs, op, rhs }, 0);
                        defer std.testing.allocator.free(source);
                        // QueryValidation may inspect touch's signature, but the
                        // query helper asserts that no executable IR is published.
                        try testNominalOperatorQuery(std.testing.allocator, source, .boolean);
                        try testOperatorReviewLowering(std.testing.allocator, source);
                        if (wrapper == 2 and hooks.len != 0) try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.boolean });
                    }
                }
            }
        }
    }
}

fn testEmptyArrayCallbackAmbiguity(allocator: std.mem.Allocator, source: [:0]const u8, call: []const u8) !void {
    var module = try Module.init(allocator, "empty-array-callback.nov", source);
    defer module.deinit();
    const declarations = module.declarations.items.len;
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!result.lowering_complete);
    try std.testing.expectEqual(declarations, module.declarations.items.len);
    if (module.diagnostics.items.len != 1 or module.diagnostics.items[0].tag != .generic_function_ambiguous) std.debug.print("empty callback diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    const diagnostic = module.diagnostics.items[0];
    try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_ambiguous, diagnostic.tag);
    try std.testing.expectEqualStrings(call, module.sourceSlice(diagnostic.span).?);
}

test "mixed operator review empty array callback inputs diagnose callsite ambiguity under OOM" {
    const helpers =
        \\let identity:(x:`T)->`T=x
        \\let map:(items:[]`T,convert:(`T)->`U)->[]`U={
        \\let mut result:[]mut `U=[]
        \\loop item in items{result += [convert(item)]}
        \\result}
        \\let filter:(items:[]`T,predicate:(`T)->bool)->[]`T={
        \\let mut result:[]mut `T=[]
        \\loop item in items{if predicate(item){result += [item]}}
        \\result}
        \\
    ;
    for ([_][]const u8{ "map([],identity)", "filter([],(x:`T)->bool{true})", "map([],(x){true})" }) |call| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "{s}let main:()={{let value={s}\n}}", .{ helpers, call }, 0);
        defer std.testing.allocator.free(source);
        try testEmptyArrayCallbackAmbiguity(std.testing.allocator, source, call);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testEmptyArrayCallbackAmbiguity, .{ source, call });
    }
    const valid = helpers ++
        \\let known:(x:int)->int=x
        \\let knownPredicate:(x:int)->bool=true
        \\let main:()={
        \\let a:[]int=map([],known)
        \\let b=filter([],knownPredicate)
        \\let c=map([],(x:int){x})
        \\let d=filter([],(x:int){true})
        \\let e=map([],(x){let exact:int=x
        \\exact})
        \\let f=map(@as([]int,[]),identity)
        \\@print(a,b,c,d,e,f)}
    ;
    try testOperatorReviewLowering(std.testing.allocator, valid);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOperatorReviewLowering, .{valid});
}

fn testImportedEmptyArrayAmbiguity(allocator: std.mem.Allocator, path: []const u8, lib: []const u8, call: []const u8) !void {
    var comp = try Compilation.load(allocator, std.testing.io, path, .{ .lib_dir = lib });
    defer comp.deinit();
    try std.testing.expect(!comp.hasErrors());
    const declarations = comp.declarations.items.len;
    var result = try Lowering.lowerCompilation(&comp);
    defer result.deinit();
    try std.testing.expect(!result.lowering_complete);
    try expectNoImportSpecializations(&comp, declarations);
    var diagnostics: usize = 0;
    for (comp.modules.items) |module| for (module.diagnostics.items) |diagnostic| {
        diagnostics += 1;
        if (diagnostic.tag != .generic_function_ambiguous) std.debug.print("imported empty callback diagnostic: {any}\n", .{diagnostic});
        try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_ambiguous, diagnostic.tag);
        try std.testing.expectEqual(comp.root.?, diagnostic.span.source);
        try std.testing.expectEqualStrings(call, comp.getModule(diagnostic.span.source).?.sourceSlice(diagnostic.span).?);
    };
    try std.testing.expectEqual(@as(usize, 1), diagnostics);
}

test "mixed operator review real std empty array callbacks retain callsite ambiguity" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const lib = try std.Io.Dir.cwd().realPathFileAlloc(io, "lib", allocator);
    defer allocator.free(lib);
    for ([_][]const u8{
        "std.array.map([],identity)",
        "std.array.filter([],(x:`T)->bool{true})",
        "std.array.fold([],@as(int,0),(a:int,x:`T)->int{a})",
    }) |call| {
        const source = try std.fmt.allocPrint(allocator, "let std=@import(\"std\")\nlet identity:(x:`T)->`T=x\nlet main:()={{let value={s}\n}}", .{call});
        defer allocator.free(source);
        try tmp.dir.writeFile(io, .{ .sub_path = "main.nov", .data = source });
        const path = try tmp.dir.realPathFileAlloc(io, "main.nov", allocator);
        defer allocator.free(path);
        try testImportedEmptyArrayAmbiguity(allocator, path, lib, call);
    }
    try tmp.dir.writeFile(io, .{ .sub_path = "main.nov", .data =
        \\let std=@import("std")
        \\let identity:(x:`T)->`T=x
        \\let known:(x:int)->int=x
        \\let knownPredicate:(x:int)->bool=true
        \\let main:()={
        \\let a=std.array.map([],known)
        \\let b=std.array.filter([],knownPredicate)
        \\let c=std.array.map([],(x:int){x})
        \\let d=std.array.filter([],(x:int){true})
        \\let e=std.array.map([],(x){let exact:int=x
        \\exact})
        \\let f=std.array.map(@as([]int,[]),identity)
        \\@print(a,b,c,d,e,f)}
    });
    const path = try tmp.dir.realPathFileAlloc(io, "main.nov", allocator);
    defer allocator.free(path);
    try testNonStorableImport(allocator, path, lib, null);
}

test "mixed operator review arithmetic keeps unique mixed enum shorthand under OOM" {
    for ([_]bool{ false, true }) |reverse| {
        const lhs = if (reverse) ".one" else "S.[x=1]";
        const rhs = if (reverse) "S.[x=1]" else ".one";
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let E=enum{{one,two,}}\nlet S=struct{{x:int,\n@[operator(.add)]\nlet mixed:(a:{s},b:{s})->str=\"mixed\"\n}}\nlet query=@as(@TypeOf({s}+{s}),\"mixed\")\nlet main:()->str={{let ordinary={s}+{s}\nlet queried:@TypeOf({s}+{s})=ordinary\nqueried}}", .{ if (reverse) "E" else "S", if (reverse) "S" else "E", lhs, rhs, lhs, rhs, lhs, rhs }, 0);
        defer std.testing.allocator.free(source);
        try testNominalOperatorQuery(std.testing.allocator, source, .string);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.string });
        try testOperatorReviewLowering(std.testing.allocator, source);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOperatorReviewLowering, .{source});
    }
}

test "mixed operator review return only function variables paired readonly and lowering OOM" {
    for ([_]struct { function: []const u8, result: []const u8, body: []const u8, call: []const u8 }{
        .{ .function = "()->int", .result = "()->`R", .body = "let value:()->int=1", .call = "queried()" },
        .{ .function = "(int)->bool", .result = "(`R)->bool", .body = "let value:(x:int)->bool=true", .call = "queried(1)" },
    }) |case| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "{s}\nlet S=struct{{x:int,\n@[operator(.add)]\nlet hook:(a:S,b:int)->{s}=value\n}}\nlet add:(a:`T,b:`U)->{s}=a+b\nlet query=@as(@TypeOf(add(S.[x=1],2)),value)\nlet main:()={{let ordinary=add(S.[x=1],2)\nlet queried:@TypeOf(add(S.[x=1],2))=ordinary\n@print({s})}}", .{ case.body, case.function, case.result, case.call }, 0);
        defer std.testing.allocator.free(source);
        try testNominalOperatorQuery(std.testing.allocator, source, .function);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperatorQuery, .{ source, OperatorQueryResult.function });
        try testOperatorReviewLowering(std.testing.allocator, source);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOperatorReviewLowering, .{source});
    }
}

fn testMixedMultiplyDefaults(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "mixed-multiply-defaults.nov",
        \\let Vector=struct{x:f64,y:f64,
        \\@[operator(.mul)]
        \\let scale:(vector:Vector,factor:f64)->Vector=unresolved
        \\@[operator(.mul)]
        \\let scaleLeft:(factor:f64,vector:Vector)->Vector=unresolved
        \\@[operator(.mul)]
        \\let dot:(left:Vector,right:Vector)->f64=unresolved
        \\@[operator(.equal)]
        \\let scalarEquals:(scalar:f64,vector:Vector)->bool=unresolved
        \\}
        \\let multiply:(left:`A,right:`B)->`C=left*right
        \\let vector=Vector.[x=1.0,y=2.0]
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const declarations = module.declarations.items.len;
    defer std.debug.assert(module.declarations.items.len == declarations);
    defer std.debug.assert(ir.functions.items.len == 0);
    defer std.debug.assert(ir.local_generic_instances.items.len == 0);
    const vector_decl = module.getDeclaration(module.lookup("vector").?).?;
    const vector_node = module.source.ast.decl(vector_decl.node).ast.init_node;
    const vector = (try queryExpression(&module, &ir, vector_node, &.{}, &.{}, &.{})).?;
    const float = try ir.internType(.{ .float = 64 });
    const ref: Ref = .{ .module = &module, .id = module.lookup("multiply").? };
    const span = ref.span();
    const args = [_]Argument{ .{ .ty = null, .default_type = float, .span = span }, .{ .ty = vector, .span = span } };
    // The unknown operand matches both f64 and Vector hook parameters. Its
    // soft default resolves that ambiguity, not the surrounding equality hook.
    try std.testing.expect(try probeResult(&module, &ir, ref, &args, span) == null);
    try std.testing.expectEqual(vector, (try probeDefaultResult(&module, &ir, ref, &args, span)).?);
    const dot_args = [_]Argument{ .{ .ty = vector, .span = span }, .{ .ty = vector, .span = span } };
    try std.testing.expectEqual(float, (try probeResult(&module, &ir, ref, &dot_args, span)).?);
    const bindings = (try infer(&module, &ir, ref, &args, null, span)).?;
    defer allocator.free(bindings);
    try std.testing.expectEqual(vector, bindings[2].ty);
    try std.testing.expect(!module.hasErrors());
    const invalid = try infer(&module, &ir, ref, &args, .{ .ty = float, .span = span }, span);
    defer if (invalid) |unexpected| allocator.free(unexpected);
    try std.testing.expect(invalid == null);
    try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_conflict, module.diagnostics.items[0].tag);
}

test "mixed operator review multiply soft defaults select result independently under OOM" {
    try testMixedMultiplyDefaults(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMixedMultiplyDefaults, .{});
}

fn testDefaultTypeQuery(allocator: std.mem.Allocator, source: [:0]const u8, valid: bool) !void {
    var module = try Module.init(allocator, "default-type-query.nov", source);
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const count = module.declarations.items.len;
    const query = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast.init_node;
    const ty = try queryExpression(&module, &ir, query, &.{}, &.{}, &.{});
    if (valid) {
        try std.testing.expect(!module.hasErrors());
        const expected = module.source.ast.decl(module.getDeclaration(module.lookup("expected").?).?.node).ast.type_node;
        try std.testing.expectEqual((try TypeResolver.resolveInScopeReadOnly(&module, &ir, expected, null, null, &.{})).?, ty.?);
    } else {
        try std.testing.expectEqual(@as(?Ir.TypeId, null), ty);
        try std.testing.expect(module.hasErrors());
    }
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.expression_query_depth);
    for (ir.types.items) |entry| if (entry == .record) {
        try std.testing.expect(!entry.record.methods_published);
    };
    // Readonly layouts retain declared field defaults as type metadata, but
    // querying @default must not publish any other runtime constants.
    for (ir.constants.items, 0..) |_, index| {
        var field_default = false;
        for (ir.types.items) |entry| if (entry == .record) {
            for (entry.record.fields) |field| if (field.default) |constant| {
                if (@backingInt(constant) == index) field_default = true;
            };
        };
        try std.testing.expect(field_default);
    }
}

test "default builtin readonly exact scalar aliases generic types and TypeOf" {
    for ([_][:0]const u8{
        "let expected:u8\nlet query=@default(u8)",
        "let expected:i16\nlet query=@default(i16)",
        "let expected:f32\nlet query=@default(f32)",
        "let expected:bool\nlet query=@default(bool)",
        "let expected:rune\nlet query=@default(rune)",
        "let expected:str\nlet query=@default(str)",
        "let expected:[]()->int\nlet query=@default([]()->int)",
        "let expected:..u8\nlet query=@default(..u8)",
        "let Alias=uint\nlet expected:Alias\nlet query=@default(Alias)",
        "let Box:(T:type)->type=struct{items:[]T=[],}\nlet expected:Box(u8)\nlet query=@default(Box(u8))",
        "let touch:()->u8=unresolved_body\nlet expected:u8\nlet query=@default(@TypeOf(touch()))",
        "let S=struct{n:int=7,}\nlet expected:S\nlet query=@default(S)",
        "let S=struct{n:int=7,\n@[default]\nlet make:()->S=unresolved_body\n}\nlet expected:S\nlet query=@default(S)",
        "let S=struct{n:int,\n@[default]\nlet make:()->S=unresolved_body\n}\nlet expected:S\nlet query=@default(S)",
        "let E=enum{one,two,\n@[default]\nlet make:()->E=unresolved_body\n}\nlet expected:E\nlet query=@default(E)",
        "let U=union{none,some:int,\n@[default]\nlet make:()->U=unresolved_body\n}\nlet expected:U\nlet query=@default(U)",
        "let f:(x:`T)->`T=@default(`T)\nlet expected:u8\nlet query=@as(@TypeOf(f(@as(u8,1))),0)",
    }) |source| try testDefaultTypeQuery(std.testing.allocator, source, true);
}

test "default builtin readonly rejects unavailable defaults and invalid arity" {
    for ([_][:0]const u8{
        "let query=@default()",
        "let query=@default(int,int)",
        "let query=@default(()->int)",
        "let query=@default(&int)",
        "let query=@default(void)",
        "let query=@default(type)",
        "let query=@default(`T)",
        "let make:()->`T=@default(`T)\nlet query=make()",
        "let query=@default(1)",
        "let S=struct{n:int,}\nlet query=@default(S)",
        "let E=enum{one,two,}\nlet query=@default(E)",
        "let U=union{none,some:int,}\nlet query=@default(U)",
        "let f:(x:`T)->@TypeOf(@default(`T))=unresolved_body\nlet E=enum{one,two,}\nlet query=f(E.one)",
    }) |source| try testDefaultTypeQuery(std.testing.allocator, source, false);
}

fn testDefaultGenericChecking(allocator: std.mem.Allocator, valid: bool) !void {
    var module = try Module.init(allocator, "default-generic-checking.nov", "let make:(x:`T)->`T=@default(`T)");
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const ref: Ref = .{ .module = &module, .id = module.lookup("make").? };
    const ty = if (valid) try ir.internType(.{ .integer = .{ .signedness = .unsigned, .bits = 8 } }) else try ir.internType(.{ .function = .{ .params = &.{}, .result = try ir.internType(.void) } });
    const bindings = try infer(&module, &ir, ref, &.{.{ .ty = ty, .span = ref.span() }}, null, ref.span());
    defer if (bindings) |items| allocator.free(items);
    if (valid) {
        try std.testing.expect(!module.hasErrors());
        try std.testing.expectEqual(ty, bindings.?[0].ty);
    } else {
        try std.testing.expect(bindings == null);
        try std.testing.expect(module.hasErrors());
    }
    try std.testing.expectEqual(@as(usize, 1), module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
}

test "default builtin ordinary generic checking validates availability under OOM" {
    for ([_]bool{ false, true }) |valid| {
        try testDefaultGenericChecking(std.testing.allocator, valid);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testDefaultGenericChecking, .{valid});
    }
}

test "default builtin readonly custom metadata and deferred constraints roll back under OOM" {
    for ([_][:0]const u8{
        "let S=struct{n:int,\n@[default]\nlet make:()->S=unresolved_body\n}\nlet expected:S\nlet query=@default(S)",
        "let make:(x:`T)->`T=@default(`T)\nlet apply:(f:(u8)->u8,x:u8)->u8=f(x)\nlet expected:u8\nlet query=apply(make,@as(u8,1))",
    }) |source| {
        try testDefaultTypeQuery(std.testing.allocator, source, true);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testDefaultTypeQuery, .{ source, true });
    }
}

fn testCloneLowering(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "clone-inference.nov",
        \\let copy:(x:`T)->`T=@clone(x)
        \\let inferred:(x:`T)->`U=@clone(x)
        \\let fresh:(xs:[]`T)->[]mut `T=@clone(xs)
        \\let frozen:(xs:[]mut `T)->[]`T=@clone(xs)
        \\let apply:(f:(`T)->`U,x:`T)->`U=f(x)
        \\let S=struct{items:[][]int,}
        \\let U=union{none,some:S,}
        \\let main:()={let a=copy([[1]])
        \\let b:[]mut int=fresh([1])
        \\let c=frozen(b)
        \\let d=inferred(S.[items=a])
        \\let e=copy(U.some[d])
        \\let f:(int)->int=copy((x){x})
        \\let g=apply((x){@clone(x)},true)
        \\let h:(int)->int=copy
        \\let mut counter=0
        \\let closure=(){counter+=1}
        \\let shared=copy(closure)
        \\shared()
        \\@clone({})
        \\let p=&a
        \\let detached=copy(@clone(p.*))
        \\let q:@TypeOf(@clone(detached))=[]
        \\@println(a,b,c,d,e,f(1),g,h(1),counter,q,copy("text"))}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    errdefer if (module.hasErrors()) std.debug.print("clone inference: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

fn testCloneLocalCallQuery(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/app/clone-local-call-query.nov",
        \\let cloneValue:(value:`T)->`T=@clone(value)
        \\let f:(p:&`T)->`T=@clone(p)
        \\let Record=struct{items:[]int,}
        \\let warmup:()={let r=cloneValue(Record.[items=[1]])
        \\@println(r)}
        \\@[test]
        \\let query:()={let mut calls=0
        \\let produce=()->[]int{calls+=1
        \\[calls]}
        \\let value:@TypeOf(@clone(produce()))=[7]
        \\let generic:@TypeOf(cloneValue(produce()))=[8]
        \\let mut n=0
        \\let signature_only:@TypeOf(f(&n))=1
        \\@assert(calls==0)
        \\@println(generic,signature_only)}
    );
    comp.root = root;
    const module = comp.getModule(root).?;
    module.tests_enabled = true;
    try comp.prepareSemantics();
    var result = try Lowering.lowerCompilation(&comp);
    defer result.deinit();
    errdefer if (module.hasErrors()) std.debug.print("clone local call query: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.ir.functions.items.len != 0);
    try std.testing.expect(result.lowering_complete);
    var copies: usize = 0;
    for (module.declarations.items) |decl| if (decl.function_template) |template| {
        try std.testing.expect(template != module.lookup("f").?);
        if (template == module.lookup("cloneValue").?) copies += 1;
    };
    try std.testing.expectEqual(@as(usize, 1), copies);
    try result.ir.verify();
}

test "clone builtin owning local call TypeOf signature purity and OOM" {
    try testCloneLocalCallQuery(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCloneLocalCallQuery, .{});
}

test "clone builtin owning frontend generic results callbacks and OOM" {
    try testCloneLowering(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCloneLowering, .{});
}

test "clone builtin readonly exact values fresh capabilities and OOM" {
    for ([_][:0]const u8{
        "let expected:void\nlet query=@clone({})",
        "let expected:u8\nlet query=@clone(@as(u8,1))",
        "let expected:bool\nlet query=@clone(true)",
        "let expected:str\nlet query=@clone(\"text\")",
        "let expected:[][]int\nlet query=@clone([[1]])",
        "let S=struct{items:[][]int,}\nlet expected:S\nlet query=@clone(S.[items=[[1]]])",
        "let U=union{none,some:[]int,}\nlet expected:U\nlet query=@clone(U.some[[1]])",
        "let f:(int)->int=unresolved_body\nlet expected:(int)->int\nlet query=@clone(f)",
        "let expected:(int)->int\nlet query=@as((int)->int,@clone((x){x}))",
        "let copy:(x:`T)->`U=@clone(x)\nlet expected:[]int\nlet query=copy([1])",
        "let fresh:(x:[]`T)->[]mut `T=@clone(x)\nlet expected:[]mut int\nlet query=fresh([1])",
        "let freeze:(x:[]mut `T)->[]`T=@clone(x)\nlet input:[]mut int\nlet expected:[]int\nlet query=freeze(input)",
        "let input:[]int\nlet expected:[]mut int\nlet query=@as([]mut int,@clone(input))",
        "let input:[]mut int\nlet expected:[]int\nlet query=@as([]int,@clone(input))",
        "let expected:[]mut u8\nlet query=@as([]mut u8,@clone([]))",
        "let expected:[]int\nlet query={let input=[1]\nlet p=&input\n@clone(p.*)}",
        "let touch:()->[]int=unresolved_body\nlet expected:[]int\nlet query=@as(@TypeOf(@clone(touch())),[])",
        "let expected:(int)->int\nlet query={let mut n=0\n@clone((x:int){n+=x\nn})}",
        "let apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet expected:[]int\nlet query=apply((x){@clone(x)},[1])",
        "let copy:(x:`T)->`U=@clone(x)\nlet expected:u8\nlet query=@as(u8,copy(1))",
        "let make:(x:`T)->[]`T=[x]\nlet expected:[]mut u8\nlet query=@as([]mut u8,@clone(make(1)))",
    }) |source| {
        testDefaultTypeQuery(std.testing.allocator, source, true) catch |err| {
            std.debug.print("clone query: {s}\n", .{source});
            return err;
        };
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testDefaultTypeQuery, .{ source, true });
    }
}

fn testCloneQueryError(allocator: std.mem.Allocator, source: [:0]const u8, diagnostic: Module.Diagnostic.Tag) !void {
    var module = try Module.init(allocator, "clone-query-error.nov", source);
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const count = module.declarations.items.len;
    const query = module.source.ast.decl(module.getDeclaration(module.lookup("query").?).?.node).ast.init_node;
    try std.testing.expectEqual(@as(?Ir.TypeId, null), try queryExpression(&module, &ir, query, &.{}, &.{}, &.{}));
    try std.testing.expect(module.hasErrors());
    try std.testing.expectEqual(diagnostic, module.diagnostics.items[0].tag);
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.expression_query_depth);
}

test "clone builtin readonly reference rejection exact children arity and OOM" {
    for ([_]struct { source: [:0]const u8, diagnostic: Module.Diagnostic.Tag }{
        .{ .source = "let query=@clone()", .diagnostic = .argument_count_mismatch },
        .{ .source = "let query=@clone(missing,missing)", .diagnostic = .argument_count_mismatch },
        .{ .source = "let query=@as(@TypeOf(@clone()),0)", .diagnostic = .argument_count_mismatch },
        .{ .source = "let x=1\nlet query={let p=&x\n@clone(p)}", .diagnostic = .unsupported_borrow },
        .{ .source = "let copy:(x:`T)->`T=@clone(x)\nlet x=1\nlet query=copy(&x)", .diagnostic = .unsupported_borrow },
        .{ .source = "let apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet query={let mut n=1\napply((x){@clone(x)},&n)}", .diagnostic = .unsupported_borrow },
        .{ .source = "let input:[][]int\nlet query=@as([]mut []mut int,@clone(input))", .diagnostic = .generic_function_conflict },
    }) |case| {
        try testCloneQueryError(std.testing.allocator, case.source, case.diagnostic);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCloneQueryError, .{ case.source, case.diagnostic });
    }
}

fn testMinMaxQuery(allocator: std.mem.Allocator, source: [:0]const u8, valid: bool) !void {
    try testDefaultTypeQuery(allocator, source, valid);
}

test "min max solver exact owning result types and readonly availability" {
    for ([_][:0]const u8{
        "let expected:int\nlet query=@min(3,1,2)",
        "let expected:f64\nlet query=@max(1,2.5)",
        "let expected:f64\nlet query=@min([1,2.5])",

        "let expected:u8\nlet query=@min(1,@as(u8,2),3)",
        "let expected:f32\nlet query=@max(1.5,@as(f32,2.5))",
        "let expected:u8\nlet query=@as(u8,@min([]))",
        "let expected:u8\nlet query=@as(@TypeOf(@min(@as([]u8,[]))),0)",
        "let expected:u8\nlet query=@max(@as([]u8,[]))",
        "let expected:u8\nlet query=@as(u8,@max([1,2]))",
        "let expected:f32\nlet query=@as(f32,@min(1,2))",
        "let Alias=u16\nlet expected:Alias\nlet query=@min(@as(Alias,1),2)",
        "let touch:()->[]u8=unresolved_body\nlet expected:u8\nlet query=@min(touch())",
        "let pick:(a:`T,b:`T)->`T=@max(a,b)\nlet alias=pick\nlet expected:u8\nlet query=alias(1,@as(u8,2))",
        "let expected:u8\nlet query={let pick=(a:u8,b:u8)->u8{@min(a,b)}\npick(1,2)}",
        "let S=struct{items:[]u8,}\nlet expected:u8\nlet query=@max(S.[items=[]].items)",
        "let E=enum{low,high,\n@[operator(.less_than)]\nlet less:(a:E,b:E)->bool=a==.low and b==.high\n}\nlet expected:E\nlet query=@min([.high,E.low])",
        "let S=struct{n:int,\n@[operator(.less_than)]\nlet less:(a:S,b:S)->bool=a.n<b.n\n}\nlet expected:S\nlet query=@max([.[n=1],S.[n=2]])",
        "let Box:(T:type)->type=struct{value:T,\n@[operator(.less_than)]\nlet less:(a:@This(),b:@This())->bool=unresolved_body\n}\nlet Alias=Box(u8)\nlet expected:Alias\nlet query=@min(.[value=1],Alias.[value=2])",
        "let S=struct{n:int,\n@[operator(.less_than)]\nlet less:(a:S,b:S)->bool=@panic(\"must not run\")\n}\nlet expected:S\nlet query=@max(@as([]S,[]))",
        "let S=struct{n:int,\n@[operator(.less_than)]\nlet less:(a:S,b:S)->bool=unresolved_body\n@[operator(.less_than)]\nlet mixed:(a:S,b:int)->bool=unresolved_body\n}\nlet expected:S\nlet query=@min(S.[n=1],.[n=2])",
    }) |source| try testMinMaxQuery(std.testing.allocator, source, true);
}

test "min max solver rejects mixed types nonordering hooks and invalid arity" {
    for ([_][:0]const u8{
        "let query=@min()",
        "let query=@max(1)",
        "let query=@min([])",
        "let query=@max(@as(u8,1),@as(u16,2))",
        "let query=@min(@as(f32,1),@as(f64,2))",
        "let query=@max(@as(int,1),@as(f64,2))",
        "let query=@min(true,false)",
        "let query=@max('a','b')",
        "let query=@max(\"a\",\"b\")",
        "let query=@min([[1],[2]])",
        "let query=@max(@as([]bool,[]))",
        "let S=struct{n:int,}\nlet query=@min(S.[n=1],S.[n=2])",
        "let S=struct{n:int,\n@[operator(.less_than)]\nlet mixed:(a:S,b:int)->bool=unresolved_body\n}\nlet query=@min(S.[n=1],2)",
        "let S=struct{n:int,\n@[operator(.less_than)]\nlet mixed:(a:S,b:int)->bool=unresolved_body\n}\nlet query=@max(S.[n=1],S.[n=2])",
        "let S=struct{n:int,\n@[operator(.less_than)]\nlet mixed:(a:int,b:S)->bool=unresolved_body\n}\nlet query=@min(@as([]S,[]))",
    }) |source| try testMinMaxQuery(std.testing.allocator, source, false);
}

test "min max solver readonly query purity and OOM" {
    for ([_]struct { source: [:0]const u8, valid: bool = true }{
        .{ .source = "let expected:u8\nlet query=@as(u8,@min([]))" },
        .{ .source = "let pick:(a:`T,b:`T)->`T=@min(a,b)\nlet expected:u8\nlet query={let f:(u8,u8)->u8=pick\nf(1,2)}" },
        .{ .source = "let S=struct{n:int,\n@[operator(.less_than)]\nlet less:(a:S,b:S)->bool=unresolved_body\n}\nlet expected:S\nlet query=@max(@as([]S,[]))" },
        .{ .source = "let query=@min(@as(u8,1),@as(u16,2))", .valid = false },
        .{ .source = "let query=@max(@as([]bool,[]))", .valid = false },
    }) |case| {
        try testMinMaxQuery(std.testing.allocator, case.source, case.valid);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMinMaxQuery, .{ case.source, case.valid });
    }
}

fn testMinMaxDemand(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "min-max-demand.nov",
        \\let smallest:(items:[]`T)->`T=@min(items)
        \\let greatest:(a:`T,b:`T)->`T=@max(a,b)
        \\let alias=greatest
        \\let unused:(x:`T)->`T=@min(true,false)
        \\let S=struct{n:int,
        \\@[operator(.less_than)]
        \\let less:(a:S,b:S)->bool=a.n<b.n
        \\}
        \\let main:()={let a:u8=smallest([3,1,2])
        \\let b:u8=alias(1,2)
        \\let f=(x:u8)->u8{@max(x,2)}
        \\let s=@min(S.[n=1],.[n=2])
        \\@print(a,b,f(1),s.n)}
    );
    defer module.deinit();
    const declarations = module.declarations.items.len;
    var result = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(declarations, module.declarations.items.len);
        return err;
    };
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("min max demand diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    var instances: usize = 0;
    for (module.declarations.items) |decl| if (decl.function_template != null) {
        instances += 1;
        try std.testing.expect(decl.function_template.? != module.lookup("unused").?);
    };
    try std.testing.expectEqual(@as(usize, 2), instances);
    try result.ir.verify();
}

test "min max solver executable generic closure and nominal demands under OOM" {
    try testMinMaxDemand(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMinMaxDemand, .{});
}

fn testMinMaxGenericChecking(allocator: std.mem.Allocator, valid: bool) !void {
    var module = try Module.init(allocator, "min-max-generic.nov", "let pick:(x:`T)->`T=@min(@max(x,x),x)");
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const ref: Ref = .{ .module = &module, .id = module.lookup("pick").? };
    const ty = try ir.internType(if (valid) .{ .integer = .{ .signedness = .unsigned, .bits = 8 } } else .boolean);
    const bindings = try infer(&module, &ir, ref, &.{.{ .ty = ty, .span = ref.span() }}, null, ref.span());
    defer if (bindings) |items| allocator.free(items);
    try std.testing.expectEqual(valid, bindings != null);
    try std.testing.expectEqual(!valid, module.hasErrors());
    if (bindings) |items| try std.testing.expectEqual(ty, items[0].ty);
    try std.testing.expectEqual(@as(usize, 1), module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
}

test "min max solver ordinary generic calls validate ordering under OOM" {
    for ([_]bool{ false, true }) |valid| {
        try testMinMaxGenericChecking(std.testing.allocator, valid);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMinMaxGenericChecking, .{valid});
    }
}

test "constructor trailing comma readonly queries and generic inference" {
    for ([_][:0]const u8{
        "let U=union{ok:int,}\nlet expected:U\nlet query=U.ok[1,]",
        "let E=enum{red,}\nlet U=union{color:E,}\nlet expected:U\nlet query=U.color[.red,]",
        "let U=union{ok:int,}\nlet expected:U\nlet query=@as(U,.ok[1,])",
        "let U=union{range:..int,}\nlet expected:U\nlet query=U.range[1..2,]",
        "let wrap:(n:`T)->U=U.ok[n,]\nlet U=union{ok:uint,}\nlet expected:U\nlet query=wrap(@as(uint,1))",
    }) |source| {
        errdefer std.debug.print("constructor query source: {s}\n", .{source});
        try testDefaultTypeQuery(std.testing.allocator, source, true);
    }
    for ([_][:0]const u8{
        "let query=@as([]int,[1])[0,]",
        "let query=@as([]int,[1])[0..1,]",
        "let query=@as(str,\"abc\")[0,]",
        "let query=@as(str,\"abc\")[0..1,]",
        "let query={let at=(x){x[0,]}\nat([1])}",
        "let query={let cut=(x){x[0..1,]}\ncut(\"abc\")}",
        "let query={let mut items=[1]\nitems[0,]=2\nitems}",
    }) |source| {
        errdefer std.debug.print("invalid constructor query source: {s}\n", .{source});
        try testDefaultTypeQuery(std.testing.allocator, source, false);
    }
}

test "array slicing readonly exact types generic callbacks and query purity" {
    for ([_][:0]const u8{
        "let expected:&[u8]\nlet query=@as([]u8,[])[..]",
        "let expected:&[[]u8]\nlet query=@as([][]u8,[[1],[2]])[-2..=-1]",
        "let expected:u8\nlet query=@as([]u8,[1,2])[1..][0]",
        "let expected:str\nlet query=\"abc\"[1..]",
        "let expected:[]u8\nlet query={let cut=(x){@clone(x[1..])}\ncut(@as([]u8,[1,2]))}",
        "let expected:str\nlet query={let cut=(x){x[1..]}\ncut(\"abc\")}",
        "let apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet expected:[]u8\nlet query=apply((x){@clone(x[..])},@as([]u8,[1]))",
        "let apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet expected:str\nlet query=apply((x){x[..]},\"abc\")",
        "let apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet expected:u8\nlet query=apply((x){x[1..][0]},@as([]u8,[1,2]))",
        "let cut:(x:`T)->`T=x[..]\nlet expected:str\nlet query=cut(\"abc\")",
        "let both:(f:(`T)->`U,g:()->`T)->`U=f(g())\nlet expected:str\nlet query=both((x){x[1..]},(){\"abc\"})",
        "let both:(f:(`T)->`U,g:()->`T)->`U=f(g())\nlet expected:rune\nlet query=both((x){x[1..][0]},(){\"abc\"})",
        "let both:(f:(`T)->`U,g:()->`T)->`U=f(g())\nlet expected:[]u8\nlet query=both((x){@clone(x[1..])},(){@as([]u8,[1,2])})",
        "let cut:(x:&[`T])->[]`T=@clone(x[..])\nlet expected:[]u8\nlet query=cut(@as([]u8,[1]))",
        "let expected:[]u8\nlet query={let cut=(x:[]u8)->[]u8{@clone(x[..])}\ncut([])}",
        "let expected:str\nlet query={let cut=(x)->str{x[..]}\ncut(\"abc\")}",
    }) |source| {
        errdefer std.debug.print("slice query source: {s}\n", .{source});
        try testDefaultTypeQuery(std.testing.allocator, source, true);
    }
    for ([_][:0]const u8{
        "let query=@as([]u8,[1])[true..]",
        "let query=@as([]u8,[1])[..@as(uint,1)]",
        "let query=@as([]u8,[1])[@as(i8,0)..]",
        "let query=@as(int,1)[..]",
        "let query=@as(str,@as([]u8,[])[..])",
        "let query={let cut=(x){x[..]}\ncut(true)}",
        "let both:(f:(`T)->`U,g:()->`T)->`U=f(g())\nlet query=both((x){x[..]},(){true})",
        "let query={let mut a=[1]\nlet r=&a\nr[..]}",
        "let query={let mut a=[1]\na[..]=[2]}",
        "let query={let mut a=[1]\nlet r=&a[..]\nr}",
    }) |source| {
        errdefer std.debug.print("invalid slice query source: {s}\n", .{source});
        try testDefaultTypeQuery(std.testing.allocator, source, false);
    }
}

test "array slicing readonly query purity under OOM" {
    for ([_]struct { source: [:0]const u8, valid: bool }{
        .{ .source = "let expected:&[[]u8]\nlet query=@as([][]u8,[[1],[2]])[-2..=-1]", .valid = true },
        .{ .source = "let both:(f:(`T)->`U,g:()->`T)->`U=f(g())\nlet expected:rune\nlet query=both((x){x[1..][0]},(){\"abc\"})", .valid = true },
        .{ .source = "let apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet expected:u8\nlet query=apply((x){x[1..][0]},@as([]u8,[1,2]))", .valid = true },
        .{ .source = "let query={let cut=(x){x[..]}\ncut(true)}", .valid = false },
    }) |case| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testDefaultTypeQuery, .{ case.source, case.valid });
}

fn testArrayWeakening(allocator: std.mem.Allocator) !void {
    for ([_]struct { body: [:0]const u8, writable_result: bool = false, valid: bool = true }{
        .{ .body = "let query:(xs:[]mut `T)->[]`T=xs" },
        .{ .body = "let query:(xs:[]mut `T)->[]`T={return xs}" },
        .{ .body = "let query:(xs:[]mut `T)->[]`T=@as([]`T,xs)" },
        .{ .body = "let query:(xs:[]mut `T)->[]`T=if true {xs} else {@as([]`T,xs)}" },
        .{ .body = "let query:(xs:[]mut `T)->[]`T=if true {@as([]`T,xs)} else {xs}" },
        .{ .body = "let query:(xs:[]mut `T)->[]`T={let mut ys:[]`T=xs\nys=xs\nys}" },
        .{ .body = "let query:(xs:[]mut `T)->[]mut `T={let ys:[]`T=xs\nxs}", .writable_result = true },
        .{ .body = "let read:(xs:[]`T)->[]`T=xs\nlet query:(xs:[]mut `T)->[]mut `T={let ys=read(xs)\nxs}", .writable_result = true },
        .{ .body = "let id:(x:`T)->`T=x\nlet query:(xs:[]mut `T)->@TypeOf(id(xs))=id(xs)", .writable_result = true },
        .{ .body = "let query:(xs:[]mut `T)->@TypeOf(@as([]`T,xs))=@as([]`T,xs)" },
        .{ .body = "let query:(xs:[]mut `T)->[]mut `T=@as([]mut `T,@as([]`T,xs))", .valid = false },
        .{ .body = "let query:(xs:[]mut `T)->[]mut `T={let ys:[]`T=xs\nys}", .valid = false },
        .{ .body = "let query:(xs:[]mut `T)->[][]`T=@as([][]`T,[xs])", .valid = false },
        .{ .body = "let query:(xs:[]mut `T)->[]`T={let f:([]`T)->[]`T=(ys:[]mut `T)->[]mut `T{ys}\nf(xs)}", .valid = false },
        .{ .body = "let query:(xs:[]mut `T)->[]`T={let f:()->[]`T=()->[]mut `T{xs}\nf()}", .valid = false },
        .{ .body = "let write:(xs:[]mut `T)->[]mut `T=xs\nlet query:(xs:[]mut `T)->[]mut `T=write(@as([]`T,xs))", .valid = false },
        .{ .body = "let query:(xs:[]mut `T)->[]mut `T={xs=@as([]`T,xs)\nxs}", .valid = false },
        .{ .body = "let query:(xs:[]mut `T)->[]mut `T=if true {xs} else {@as([]`T,xs)}", .valid = false },
        .{ .body = "let same:(x:`T,y:`T)->`T=x\nlet query:(xs:[]mut `T)->[]`T=same(@as([]`T,xs),xs)", .valid = false },
    }) |case| {
        var module = try Module.init(allocator, "array-weakening.nov", case.body);
        defer module.deinit();
        var ir = Ir.init(allocator);
        defer ir.deinit();
        const integer = try BodyChecker.defaultIntegerType(&ir);
        const writable = try ir.internType(.{ .array = .{ .child = integer, .mutable = true } });
        const readonly = try ir.internType(.{ .array = .{ .child = integer } });
        const ref: Ref = .{ .module = &module, .id = module.lookup("query") orelse {
            std.debug.print("invalid weakening test syntax: {s}\n", .{case.body});
            return error.TestUnexpectedResult;
        } };
        const args = [_]Argument{.{ .ty = writable, .span = ref.span() }};
        const expected: ?Ir.TypeId = if (!case.valid) null else if (case.writable_result) writable else readonly;
        try std.testing.expectEqual(expected, try probeResult(&module, &ir, ref, &args, ref.span()));
        try std.testing.expectEqual(expected, try probeDefaultResult(&module, &ir, ref, &args, ref.span()));
        const bindings = try infer(&module, &ir, ref, &args, null, ref.span());
        if (bindings) |values| {
            defer allocator.free(values);
            try std.testing.expect(case.valid);
            try std.testing.expectEqual(@as(usize, 1), values.len);
            try std.testing.expectEqual(integer, values[0].ty);
        } else try std.testing.expect(!case.valid);
        try std.testing.expectEqual(@as(usize, if (case.valid) 0 else 1), module.diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    }
}

test "array weakening top-level values preserve source and invariant substitutions under OOM" {
    try testArrayWeakening(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayWeakening, .{});
}

fn testArrayMutationCapabilities(allocator: std.mem.Allocator) !void {
    for ([_]struct { body: []const u8, writable: bool = false, valid: bool = true }{
        .{ .body = "xs[0]=1", .valid = false },
        .{ .body = "xs += [1]", .valid = false },
        .{ .body = "@clear(xs)", .valid = false },
        .{ .body = "xs[0]=1", .writable = true },
        .{ .body = "xs += [1]", .writable = true },
        .{ .body = "@clear(xs)", .writable = true },
        .{ .body = "xs=[1]", .writable = true, .valid = false },
        .{ .body = "let a=[1]\na[0]=1", .valid = false },
        .{ .body = "let mut a=[1]\na[0]=1\na += [1]\n@clear(a)" },
        .{ .body = "let mut a:[]int=[1]\na[0]=1", .valid = false },
        .{ .body = "let mut a:[]int=xs\na=[1]" },
        .{ .body = "let a:[]mut int=[1]\na[0]=1\na += [1]\n@clear(a)" },
        .{ .body = "let a:[]mut int=[1]\na=[1]", .valid = false },
        .{ .body = "let mut a=xs\na[0]=1", .valid = false },
        .{ .body = "let a=xs\na[0]=1", .writable = true, .valid = false },
        .{ .body = "let mut a=@clone(xs)\na[0]=1" },
        .{ .body = "let a:[]mut int=@clone(xs)\na[0]=1" },
        .{ .body = "let mut a=xs+[1]\na[0]=1" },
        .{ .body = "let a:[]mut int=xs+[1]\na[0]=1" },
        .{ .body = "let a:[]mut int=xs\na[0]=1", .valid = false },
        .{ .body = "let a:[]mut int=[1]\nlet p:&mut int=&a[0]\np.*=1" },
        .{ .body = "let a:[]mut int=[1]\nlet p=&a\n@clear(p.*)" },
        .{ .body = "let mut a:[]int=[1]\nlet p:&mut int=&a[0]\np.*=1", .valid = false },
        .{ .body = "let a:[]mut int=[1]\nlet p:&mut []mut int=&a\n@clear(p.*)", .valid = false },
        .{ .body = "let a:[]mut int=[1]\nloop &p in a {p.*=1}" },
        .{ .body = "let mut a:[]int=[1]\nloop &p in a {p.*=1}", .valid = false },
        .{ .body = "let r=.[a=@as([]mut int,[1])]\nr.a[0]=1\nr.a += [1]\n@clear(r.a)" },
        .{ .body = "let r=.[a=@as([]mut int,[1])]\nr.a=[1]", .valid = false },
    }) |case| {
        const source = try std.fmt.allocPrint(allocator, "let R=struct{{a:[]mut int,}}\nlet f=(xs:[]{s}int){{{s}\n}}", .{ if (case.writable) "mut " else "", case.body });
        defer allocator.free(source);
        for ([_]bool{ false, true }) |query| {
            var module = try Module.init(allocator, "array-mutation-capabilities.nov", source);
            defer module.deinit();
            var ir = Ir.init(allocator);
            defer ir.deinit();
            ir.source_len = @intCast(source.len);
            const ref: Ref = .{ .module = &module, .id = module.lookup("f").? };
            const result = if (query) try queryExpression(&module, &ir, ref.function().body, &.{}, &.{.{ .name = "xs", .ty = try ir.internType(.{ .array = .{ .child = try BodyChecker.defaultIntegerType(&ir), .mutable = case.writable } }) }}, &.{}) else try inferClosure(&module, &ir, ref, null, ref.span());
            errdefer std.debug.print("array capability case (query={}): {s}\n{any}\n", .{ query, source, module.diagnostics.items });
            try std.testing.expectEqual(case.valid, result != null);
            if (result) |ty| try std.testing.expectEqual(try ir.internType(.void), if (query) ty else ir.getType(ty).?.function.result);
            try std.testing.expectEqual(@as(usize, if (case.valid) 0 else 1), module.diagnostics.items.len);
            try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
            try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
        }
    }
}

fn testArrayMutationProbes(allocator: std.mem.Allocator) !void {
    for ([_]bool{ false, true }) |mutable| for ([_][]const u8{ "xs[0]=x", "xs += [x]", "@clear(xs)" }) |body| {
        const source = try std.fmt.allocPrint(allocator, "let f:(xs:[]{s}`T,x:`T)={{{s}}}", .{ if (mutable) "mut " else "", body });
        defer allocator.free(source);
        var module = try Module.init(allocator, "array-mutation-probes.nov", source);
        defer module.deinit();
        var ir = Ir.init(allocator);
        defer ir.deinit();
        const integer = try BodyChecker.defaultIntegerType(&ir);
        const array = try ir.internType(.{ .array = .{ .child = integer, .mutable = mutable } });
        const ref: Ref = .{ .module = &module, .id = module.lookup("f").? };
        const args = [_]Argument{ .{ .ty = array, .span = ref.span() }, .{ .ty = integer, .span = ref.span() } };
        const expected: ?Ir.TypeId = if (mutable) try ir.internType(.void) else null;
        try std.testing.expectEqual(expected, try probeResult(&module, &ir, ref, &args, ref.span()));
        try std.testing.expectEqual(expected, try probeDefaultResult(&module, &ir, ref, &args, ref.span()));
        const bindings = try infer(&module, &ir, ref, &args, null, ref.span());
        if (bindings) |values| allocator.free(values);
        try std.testing.expectEqual(mutable, bindings != null);
        try std.testing.expectEqual(@as(usize, if (mutable) 0 else 1), module.diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    };
}

test "array mutation probes validate capabilities without publishing under OOM" {
    try testArrayMutationProbes(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayMutationProbes, .{});
}

test "array mutation capabilities separate referents bindings and fresh inference under OOM" {
    try testArrayMutationCapabilities(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayMutationCapabilities, .{});
}

fn testArrayViewQueries(allocator: std.mem.Allocator) !void {
    for ([_][:0]const u8{
        "let expected:&[int]\nlet query=[1,2][..][1..]",
        "let expected:uint\nlet query=@len([1,2][..])",
        "let first:(xs:&[`T])->`T=xs[0]\nlet expected:u8\nlet query=first(@as([]u8,[1,2]))",
        "let first:(xs:&[`T])->`T=xs[0]\nlet expected:u8\nlet query=first(@as([]u8,[1,2])[..])",
        "let first:(xs:&[`T])->`U={loop x in xs {return x}\nxs[0]}\nlet expected:u8\nlet query=first(@as([]u8,[1,2])[..])",
        "let first:(xs:&[`T])->`T=xs[0]\nlet expected:u8\nlet query=first(@as([]mut u8,[1,2]))",
        "let same:(a:&[`T],b:&[`T])->`T=a[0]\nlet expected:u8\nlet query=same(@as([]u8,[1]),@as([]u8,[2])[..])",
        "let copy:(xs:&[`T])->[]`T=@clone(xs)\nlet expected:[]u8\nlet query=copy(@as([]u8,[1,2]))",
        "let apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet expected:u8\nlet query=apply((xs){xs[0]},@as([]u8,[1,2])[..])",
        "let expected:[]mut []u8\nlet query=@as([]mut []u8,@clone(@as([][]u8,[[1]])[..]))",
        "let expected:void\nlet query=@println(&[int],@TypeOf([1][..]))",
        "let map:(xs:&[`T],f:(`T)->`U)->[]`U=[f(xs[0])]\nlet first:(xs:&[`T])->`T=xs[0]\nlet expected:[]int\nlet query=map([[1,2]],(xs){first(xs)})",
        "let expected:u8\nlet query=@min(@as([]u8,[3,1])[..])",
    }) |source| {
        try testDefaultTypeQuery(allocator, source, true);
    }
    for ([_][:0]const u8{
        "let take:(xs:&[[]int])->uint=@len(xs)\nlet query=take(@as([][]mut int,[[1]]))",
        "let same:(a:`T,b:`T)->uint=@len(a)\nlet query=same(@as([]int,[1]),@as([]int,[2])[..])",
        "let apply:(f:(&[`T])->uint,x:&[`T])->uint=f(x)\nlet owned:(xs:[]int)->uint=@len(xs)\nlet query=apply(owned,@as([]int,[1]))",
        "let apply:(f:([]`T)->uint,x:[]`T)->uint=f(x)\nlet view:(xs:&[int])->uint=@len(xs)\nlet query=apply(view,@as([]int,[1]))",
        "let cut:(xs:&[`T])->&[`T]=xs[..]\nlet query=cut(@as([]int,[1]))",
        "let cut:(xs:&[`T])->`U=xs[..]\nlet query=cut(@as([]int,[1]))",
        "let query={let cut=(xs:[]int){xs[..]}\ncut([1])}",
    }) |source| {
        try testDefaultTypeQuery(allocator, source, false);
    }
}

test "array view generic readonly queries conversions and invariant callbacks under OOM" {
    try testArrayViewQueries(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayViewQueries, .{});
}

const array_view_merges = [_][]const u8{
    "if flag() {left()[..]} else {right()[..]}",
    "match flag(){true=>left()[..]\nfalse=>right()[..]}",
    "loop {if flag() {break left()[..]}\nbreak right()[..]}",
    "loop flag() {break left()[..]} else {right()[..]}",
    "loop i in 0..2 {break left()[..]} else {right()[..]}",
    "loop x,i in left(),0.. {break left()[..]} else {right()[..]}",
};

fn testArrayViewMergeQueries(allocator: std.mem.Allocator) !void {
    for (array_view_merges) |expression| {
        const source = try std.fmt.allocPrintSentinel(allocator, "let flag:()->bool=unresolved_body\nlet left:()->[]u8=unresolved_body\nlet right:()->[]mut u8=unresolved_body\nlet expected:&[u8]\nlet query=@as(@TypeOf({s}),@as([]u8,[])[..])", .{expression}, 0);
        defer allocator.free(source);
        try testDefaultTypeQuery(allocator, source, true);
    }
}

test "array view merges readonly TypeOf if match and loop values under OOM" {
    try testArrayViewMergeQueries(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayViewMergeQueries, .{});
}

fn testArrayViewMergeInference(allocator: std.mem.Allocator) !void {
    for (array_view_merges) |expression| {
        const source = try std.fmt.allocPrintSentinel(allocator, "let flag:()->bool=unresolved_body\nlet a:()->[]u8=unresolved_body\nlet b:()->[]mut u8=unresolved_body\nlet expected:u8\nlet query={{let first:(left:()->[]`T,right:()->[]mut `T)->`U={{let merged={s}\nmerged[0]}}\nfirst(a,b)}}", .{expression}, 0);
        defer allocator.free(source);
        try testDefaultTypeQuery(allocator, source, true);
    }
}

test "array view merges readonly local generic scalar inference under OOM" {
    try testArrayViewMergeInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayViewMergeInference, .{});
}

fn testArrayViewMergeConstraints(allocator: std.mem.Allocator) !void {
    for ([_]struct { expression: []const u8, valid: bool }{
        .{ .expression = "@as(&[u8],if flag() {left()} else {left()[..]})", .valid = true },
        .{ .expression = "@as(&[u8],if flag() {left()[..]} else {left()})", .valid = true },
        .{ .expression = "@as(&[u8],match flag(){true=>left()\nfalse=>left()[..]})", .valid = true },
        .{ .expression = "@as(&[u8],match flag(){true=>left()[..]\nfalse=>left()})", .valid = true },
        .{ .expression = "@as(&[u8],loop {break left()})", .valid = true },
        .{ .expression = "@as(&[u8],loop flag() {break left()} else {left()[..]})", .valid = true },
        .{ .expression = "@as(&[u8],loop i in 0..2 {break left()} else {left()[..]})", .valid = true },
        .{ .expression = "@as(&[u8],loop x,i in left(),0.. {break left()} else {left()[..]})", .valid = true },
        .{ .expression = "if flag() {left()} else {left()[..]}", .valid = false },
        .{ .expression = "if flag() {left()[..]} else {left()}", .valid = false },
        .{ .expression = "match flag(){true=>left()\nfalse=>left()[..]}", .valid = false },
        .{ .expression = "match flag(){true=>left()[..]\nfalse=>left()}", .valid = false },
        .{ .expression = "loop {if flag() {break left()}\nbreak left()[..]}", .valid = false },
        .{ .expression = "loop {if flag() {break left()[..]}\nbreak left()}", .valid = false },
        .{ .expression = "loop flag() {break left()} else {left()[..]}", .valid = false },
        .{ .expression = "loop flag() {break left()[..]} else {left()}", .valid = false },
        .{ .expression = "loop x,i in left(),0.. {break left()} else {left()[..]}", .valid = false },
        .{ .expression = "loop x,i in left(),0.. {break left()[..]} else {left()}", .valid = false },
        .{ .expression = "loop i in 0..2 {break left()[..]} else {left()}", .valid = false },
        .{ .expression = "if flag() {@as([][]u8,[])[..]} else {@as([][]mut u8,[])[..]}", .valid = false },
        .{ .expression = "@as(&[[]u8],if flag() {@as([][]u8,[])[..]} else {@as([][]mut u8,[])[..]})", .valid = false },
        .{ .expression = "{let apply:(f:(bool)->`T)->uint=0\napply((b){if b {left()[..]} else {left()[..]}})}", .valid = false },
        .{ .expression = "{let cut:(b:bool)->&[u8]=if b {left()[..]} else {left()[..]}\ncut(true)}", .valid = false },
        .{ .expression = "{let cut:(b:bool)->`T=if b {left()[..]} else {left()[..]}\ncut(true)}", .valid = false },

        .{ .expression = "[if flag() {left()[..]} else {left()[..]}]", .valid = false },
        .{ .expression = "{let same:(a:`T,b:`T)->uint=0\nsame(left(),if flag() {left()[..]} else {left()[..]})}", .valid = false },
        .{ .expression = "{let apply:(f:(&[u8])->uint)->uint=0\nlet owned:(xs:[]u8)->uint=0\napply(owned)}", .valid = false },
    }) |case| {
        const source = try std.fmt.allocPrintSentinel(allocator, "let flag:()->bool=unresolved_body\nlet left:()->[]u8=unresolved_body\nlet expected:&[u8]\nlet query={s}", .{case.expression}, 0);
        defer allocator.free(source);
        testDefaultTypeQuery(allocator, source, case.valid) catch |err| {
            if (err != error.OutOfMemory) std.debug.print("array view merge constraint: {s}\n", .{case.expression});
            return err;
        };
    }
}

test "array view merges readonly explicit contexts and invariant constraints under OOM" {
    try testArrayViewMergeConstraints(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayViewMergeConstraints, .{});
}

fn testMatchArrayWeakeningQueries(allocator: std.mem.Allocator) !void {
    for ([_]struct { source: [:0]const u8, valid: bool = true }{
        .{ .source = "let expected:[]u8\nlet query=match true{true=>@as([]u8,[])\nfalse=>@as([]mut u8,[])}" },
        .{ .source = "let expected:[]mut u8\nlet query=match true{true=>@as([]mut u8,[])\nfalse=>@as([]mut u8,[])}" },
        .{ .source = "let expected:[]u8\nlet query=@as([]u8,match true{true=>@as([]mut u8,[])\nfalse=>@as([]u8,[])})" },
        .{ .source = "let query=match true{true=>@as([]mut u8,[])\nfalse=>@as([]u8,[])}", .valid = false },
        .{ .source = "let query=match true{true=>@as([][]u8,[])\nfalse=>@as([][]mut u8,[])}", .valid = false },
        .{ .source = "let query=match true{true=>@as([][]u8,[])\nfalse=>@as([]mut []mut u8,[])}", .valid = false },
        .{ .source = "let read:(xs:[]u8)->uint=0\nlet write:(xs:[]mut u8)->uint=0\nlet query=match true{true=>read\nfalse=>write}", .valid = false },
        .{ .source = "let read:()->[]u8=unresolved_body\nlet write:()->[]mut u8=unresolved_body\nlet query=match true{true=>read\nfalse=>write}", .valid = false },
    }) |case| {
        try testDefaultTypeQuery(allocator, case.source, case.valid);
    }
}

test "match ordinary array weakening readonly compatibility under OOM" {
    try testMatchArrayWeakeningQueries(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMatchArrayWeakeningQueries, .{});
}

fn testContextualViewLoopParity(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "contextual-view-loop-parity.nov",
        \\let main:()={let xs:[]u8=[1]
        \\let ys:[]mut u8=[2]
        \\let a=@as(&[u8],loop {break xs})
        \\let b=@as(&[u8],loop false {break xs} else {ys[..]})
        \\let c=@as(&[u8],loop i in 0..2 {break xs} else {ys[..]})
        \\let d=@as(&[u8],loop x,i in xs,0.. {break xs} else {ys[..]})
        \\let qa:@TypeOf(@as(&[u8],loop {break xs}))=a
        \\let qb:@TypeOf(@as(&[u8],loop false {break xs} else {ys[..]}))=b
        \\let qc:@TypeOf(@as(&[u8],loop i in 0..2 {break xs} else {ys[..]}))=c
        \\let qd:@TypeOf(@as(&[u8],loop x,i in xs,0.. {break xs} else {ys[..]}))=d
        \\@println(qa[0],qb[0],qc[0],qd[0])}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("contextual view loop parity: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "array view merges contextual loop break runtime query parity under OOM" {
    try testContextualViewLoopParity(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testContextualViewLoopParity, .{});
}

fn testArrayViewInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "array-view-inference.nov",
        \\let first:(xs:&[`T])->`T=xs[0]
        \\let count:(xs:&[`T])->uint={let mut n:uint=0
        \\loop _ in xs {n+=1}
        \\n}
        \\let copy:(xs:&[`T])->[]mut `T=@clone(xs)
        \\let main:()={let xs:[]u8=[1,2]
        \\let mut calls=0
        \\let produce=()->[]u8{calls+=1
        \\[9]}
        \\let queried:@TypeOf(produce()[..][0])=7
        \\@assert(calls==0)
        \\let mut ys=copy(xs[..])
        \\ys[0]=3
        \\@println(first(xs),first(xs[..]),count(xs[..]),ys,queried)}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("array view inference: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "array view generic owned and sliced inputs clone ownership under OOM" {
    try testArrayViewInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayViewInference, .{});
}

test "array view generic returns diagnose before function type interning" {
    for ([_][]const u8{
        "let cut:(xs:&[`T])->&[`T]=xs[..]",
        "let cut:(xs:&[`T])->`U=xs[..]",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "array-view-return.nov", source);
        defer module.deinit();
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        const ref: Ref = .{ .module = &module, .id = module.lookup("cut").? };
        const array = try ir.internType(.{ .array = .{ .child = try BodyChecker.defaultIntegerType(&ir) } });
        try std.testing.expectEqual(@as(?[]const Module.TypeBinding, null), try infer(&module, &ir, ref, &.{.{ .ty = array, .span = ref.span() }}, null, ref.span()));
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_borrow, module.diagnostics.items[0].tag);
        for (ir.types.items) |ty| try std.testing.expect(ty != .function);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
    }
}

const Solver = struct {
    allocator: std.mem.Allocator,
    caller: *Module,
    ir: *Ir,
    call_span: Module.Span,
    count: usize = 0,
    failed: bool = false,
    active: std.ArrayList(Ref) = .empty,
    read_only: bool = false,
    readonly_layouts: bool = false,
    querying: bool = false,
    query_operations: std.ArrayList(struct { tag: Ast.Node.Tag, operand: *Term, span: Module.Span, module: *Module, node: Ast.Node.Index }) = .empty,

    operations: std.ArrayList(Operation) = .empty,
    query_literals: std.ArrayList(struct { operand: *Term, module: *Module, node: Ast.Node.Index }) = .empty,
    query_strings: std.ArrayList(struct { module: *Module, node: Ast.Node.Index }) = .empty,
    query_printables: std.ArrayList(struct { operand: *Term, module: *Module, node: Ast.Node.Index, interpolation: bool = true }) = .empty,
    query_types: std.ArrayList(*Term) = .empty,
    default_types: std.ArrayList(struct { operand: *Term, module: *Module, node: Ast.Node.Index }) = .empty,
    ordered_types: std.ArrayList(struct { operand: *Term, module: *Module, node: Ast.Node.Index }) = .empty,
    query_locals: std.ArrayList(struct { operand: *Term, module: *Module, node: Ast.Node.Index }) = .empty,
    query_assignments: std.ArrayList(struct { operand: *Term, module: *Module, node: Ast.Node.Index }) = .empty,
    query_unions: std.ArrayList(struct { payload_type: *Term, module: *Module, node: Ast.Node.Index, payload: Ast.Node.Index, enum_payload: bool }) = .empty,
    query_matches: std.ArrayList(struct { module: *Module, node: Ast.Node.Index, subjects: []const *Term }) = .empty,
    length_operands: std.ArrayList(*Term) = .empty,
    slices: std.ArrayList(struct { base: *Term, result: *Term, span: Module.Span }) = .empty,
    function_results: std.ArrayList(*Term) = .empty,
    clones: std.ArrayList(struct { operand: *Term, result: *Term, span: Module.Span }) = .empty,
    query_statements: std.ArrayList(struct { operand: *Term, span: Module.Span }) = .empty,
    query_places: std.ArrayList(struct { operand: *Term, kind: enum { array, record, mutable_reference, borrow_array, borrow_owner, borrow_record, clear_array, writable_array }, span: Module.Span }) = .empty,
    array_bindings: std.ArrayList(struct { source: *Term, result: *Term, mutable: bool, fresh: bool, span: Module.Span }) = .empty,
    view_arguments: std.ArrayList(struct { expected: *Term, actual: *Term, span: Module.Span }) = .empty,
    analysis: ?*const Sema = null,
    types: []const ?Ir.TypeId = &.{},
    unsupported: ?Module.Span = null,
    pending_bodies: std.ArrayList(struct { frame: Frame, depth: usize, querying: bool }) = .empty,
    projections: std.ArrayList(struct { base: *Term, result: *Term, name: ?[]const u8, span: Module.Span, iteration: bool = false, indexing: bool = false, reference: bool = false, borrow_field: bool = false }) = .empty,
    parameters: []const *Term = &.{},
    defaults: std.ArrayList(struct { term: *Term, ty: Ir.TypeId }) = .empty,
    float_defaults_only: bool = false,

    const Operation = struct { tag: Ast.Node.Tag, lhs: *Term, rhs: ?*Term, result: *Term, span: Module.Span, module: *Module, node: Ast.Node.Index };

    fn freshArray(ast: *const Ast, node: Ast.Node.Index) bool {
        return switch (ast.nodes.items(.tag)[node]) {
            .array_init, .array_init_comma, .array_init_two, .array_init_two_comma, .add => true,
            .call, .call_one => blk: {
                const call = ast.fullCall(node).?;
                break :blk std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@clone");
            },
            .block, .block_two, .block_newline, .block_two_newline => blk: {
                var buffer: [2]Ast.Node.Index = undefined;
                const block = ast.fullBlock(&buffer, node).?;
                break :blk ast.firstToken(node) == block.ast.lbrace and block.ast.statements.len == 1 and freshArray(ast, block.ast.statements[0]);
            },
            else => false,
        };
    }

    fn arrayBinding(self: *Solver, source: *Term, mutable: bool, fresh: bool, span: Module.Span) Ir.BuildError!*Term {
        const value = root(source);
        if (value.value == .unknown) {
            const result = try self.term(.unknown, span);
            try self.array_bindings.append(self.allocator, .{ .source = source, .result = result, .mutable = mutable, .fresh = fresh, .span = span });
            return result;
        }
        if (value.value != .array) return source;
        const result = try self.term(.{ .array = .{ .child = value.value.array.child, .mutable = mutable } }, span);
        if (!fresh) try self.unifyValue(result, source, span);
        return result;
    }

    fn writableArray(self: *Solver, source: *Term, span: Module.Span) Ir.BuildError!void {
        const value = root(source);
        if (value.value == .array and !value.value.array.mutable) return self.fail(.immutable_assignment, span, null);
        try self.query_places.append(self.allocator, .{ .operand = source, .kind = .writable_array, .span = span });
    }

    fn arrayReference(self: *Solver, source: *Term, span: Module.Span) Ir.BuildError!*Term {
        const value = root(source);
        if (value.value == .array) return self.term(.{ .reference = .{ .child = value.value.array.child, .mutable = value.value.array.mutable } }, span);
        const result = try self.term(.unknown, span);
        if (value.value == .unknown) {
            try self.projections.append(self.allocator, .{ .base = source, .result = result, .name = null, .span = span, .reference = true });
        } else try self.fail(.unsupported_borrow, span, null);
        return result;
    }

    fn constrainClone(self: *Solver, input: *Term, output: *Term, span: Module.Span) Ir.BuildError!bool {
        const operand = root(input);
        const result = root(output);
        if (operand.value == .unknown and result.value == .unknown) return false;
        // An owned clone result cannot turn a still-unresolved slice into an
        // owned operand. Wait until its base determines string versus view.
        if (operand.value == .unknown) for (self.slices.items) |slice| {
            if (root(slice.result) == operand) return false;
        };
        if (operand.value == .reference or (operand.value == .unknown and result.value == .reference)) {
            try self.fail(.unsupported_borrow, span, null);
        } else if (operand.value == .array_view) {
            const owned = try self.term(.{ .array = .{ .child = operand.value.array_view } }, span);
            if (result.value == .array)
                try self.unify(operand.value.array_view, result.value.array.child, span, 0)
            else
                try self.unify(output, owned, span, 0);
        } else if (operand.value == .array and result.value == .array) {
            // Only the fresh outer array may change capability. Nested element
            // types, including their capabilities, stay exact.
            try self.unify(operand.value.array.child, result.value.array.child, span, 0);
        } else {
            try self.unify(input, output, span, 0);
        }
        return true;
    }

    // Connect signatures before inspecting operations that need concrete operand
    // types. In particular, callback-first arguments must see later siblings.
    fn deferBody(self: *Solver, frame: Frame, depth: usize) Ir.BuildError!void {
        try self.pending_bodies.append(self.allocator, .{ .frame = frame, .depth = depth, .querying = self.querying });
    }

    fn finishBodies(self: *Solver) Ir.BuildError!void {
        var index: usize = 0;
        while (index < self.pending_bodies.items.len and !self.failed) : (index += 1) {
            // body() can append more work and relocate pending_bodies.
            var pending = self.pending_bodies.items[index];
            const was_querying = self.querying;
            self.querying = pending.querying;
            defer self.querying = was_querying;
            try self.body(&pending.frame, pending.depth);
        }
        self.pending_bodies.clearRetainingCapacity();
        // Projections may depend on another callback's result or on another
        // projection. Revisit only these operations, not bodies or defaults.
        var progress = true;
        while (progress and !self.failed) {
            progress = try self.resolveOperations();
            var view_index: usize = 0;
            while (view_index < self.view_arguments.items.len and !self.failed) {
                const argument = self.view_arguments.items[view_index];
                if (root(argument.actual).value == .unknown) {
                    view_index += 1;
                    continue;
                }
                try self.unifyArgument(argument.expected, argument.actual, argument.span);
                _ = self.view_arguments.swapRemove(view_index);
                progress = true;
            }
            var binding_index: usize = 0;
            while (binding_index < self.array_bindings.items.len and !self.failed) {
                const binding = self.array_bindings.items[binding_index];
                if (root(binding.source).value == .unknown) {
                    const result = root(binding.result);
                    if (result.value == .unknown) {
                        binding_index += 1;
                        continue;
                    }
                    try self.unify(binding.source, binding.result, binding.span, 0);
                }
                try self.unify(binding.result, try self.arrayBinding(binding.source, binding.mutable, binding.fresh, binding.span), binding.span, 0);
                _ = self.array_bindings.swapRemove(binding_index);
                progress = true;
            }
            var clone_index: usize = 0;
            while (clone_index < self.clones.items.len and !self.failed) {
                const clone = self.clones.items[clone_index];
                if (!try self.constrainClone(clone.operand, clone.result, clone.span)) {
                    clone_index += 1;
                    continue;
                }
                _ = self.clones.swapRemove(clone_index);
                progress = true;
            }
            var slice_index: usize = 0;
            while (slice_index < self.slices.items.len and !self.failed) {
                const slice = self.slices.items[slice_index];
                const base = root(slice.base);
                if (base.value == .unknown) {
                    slice_index += 1;
                    continue;
                }
                const value = switch (base.value) {
                    .array => |array| try self.term(.{ .array_view = array.child }, slice.span),
                    .array_view => base,
                    .known => |ty| if (self.ir.getType(ty).? == .string) base else null,
                    else => null,
                };
                if (value) |result|
                    try self.unify(slice.result, result, slice.span, 0)
                else
                    try self.fail(.string_slice_requires_string, slice.span, null);
                _ = self.slices.swapRemove(slice_index);
                progress = true;
            }
            var i: usize = 0;
            while (i < self.projections.items.len) {
                const projection = self.projections.items[i];
                if (root(projection.base).value == .unknown) {
                    i += 1;
                    continue;
                }
                const value = if (projection.borrow_field)
                    try self.borrowField(projection.base, projection.name.?, projection.span, 0)
                else if (projection.reference) blk: {
                    const base = root(projection.base).value;
                    if (base != .array) {
                        try self.fail(.unsupported_borrow, projection.span, null);
                        break :blk try self.term(.unknown, projection.span);
                    }
                    break :blk try self.term(.{ .reference = .{ .child = base.array.child, .mutable = base.array.mutable } }, projection.span);
                } else if (projection.indexing) blk: {
                    const base = root(projection.base).value;
                    if (base == .array) break :blk base.array.child;
                    if (base == .array_view) break :blk base.array_view;
                    if (base == .known and self.ir.getType(base.known).? == .string)
                        break :blk try self.fromType(try self.ir.internType(.rune), projection.span, 0);
                    try self.fail(.expression_type_mismatch, projection.span, null);
                    break :blk try self.term(.unknown, projection.span);
                } else if (projection.iteration)
                    try self.iterationElement(projection.base, projection.span)
                else if (projection.name) |name|
                    try self.fieldType(projection.base, name, projection.span, 0)
                else if (root(projection.base).value == .reference)
                    root(projection.base).value.reference.child
                else
                    try self.term(.unknown, projection.span);
                try self.unify(projection.result, value, projection.span, 0);
                _ = self.projections.swapRemove(i);
                progress = true;
            }
        }
    }

    fn globalReference(frame: *Frame, node: Ast.Node.Index) ?Ref {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        var base = node;
        while (ast.nodes.items(.tag)[base] == .field_access) base = ast.nodes.items(.data)[base].lhs;
        if (ast.nodes.items(.tag)[base] != .identifier) return null;
        const name = ast.tokenSlice(ast.firstToken(base));
        var i = frame.locals.items.len;
        while (i != 0) {
            i -= 1;
            const local = frame.locals.items[i];
            if (!std.mem.eql(u8, local.name, name)) continue;
            const id = local.global orelse return null;
            if (base == node) return .{ .module = module, .id = id };
            break;
        }
        if (module.compilation) |comp| {
            const ref = comp.reference(module, node) orelse return null;
            return .{ .module = comp.getModule(ref.source).?, .id = ref.local };
        }
        if (base != node) return null;
        return .{ .module = module, .id = module.lookup(name) orelse return null };
    }

    fn establishedType(self: *Solver, ref: Ref) ?Ir.TypeId {
        if (ref.local != null) return null;

        if (self.analysis) |analysis| {
            const index = analysis.entryIndex(ref.module, ref.id);
            if (index < analysis.entries.len) if (analysis.entries[index].type_id) |ty| return ty;
        }
        const index = if (ref.module.compilation) |comp|
            @backingInt(comp.declaration_ids.get(.{ .source = ref.module.source.id, .local = ref.id }) orelse return null)
        else
            @backingInt(ref.id);
        return if (index < self.types.len) self.types[index] else null;
    }

    fn referenceContainer(self: *Solver, ref: Ref) Ir.BuildError!?Nominal {
        const ty = ref.container_type orelse if (ref.local) |local| blk: {
            break :blk if (local.concrete_type) |concrete| @as(Ir.TypeId, @fromBackingInt(concrete)) else return null;
        } else return null;
        const nominal = root(try self.fromType(ty, ref.span(), 0));
        return if (nominal.value == .nominal) nominal.value.nominal else null;
    }

    fn operatorHook(tag: Ast.Node.Tag) ?Module.Operator {
        return switch (tag) {
            .equal_equal, .bang_equal => .equal,
            .less_than, .greater_than, .less_or_equal, .greater_or_equal => .less_than,
            .add, .assign_add => .add,
            .sub, .assign_sub => .sub,
            .mul, .assign_mul => .mul,
            .div, .assign_div => .div,
            .mod, .assign_mod => .rem,
            .bit_and => .bit_and,
            .bit_or => .bit_or,
            .bit_xor => .bit_xor,
            .negation => .neg,
            else => null,
        };
    }

    fn nominalOperand(self: *Solver, operand: *Term) bool {
        return switch (root(operand).value) {
            .nominal => true,
            .known => |ty| switch (self.ir.getType(ty).?) {
                .record, .enumeration => true,
                else => false,
            },
            else => false,
        };
    }

    fn nominalOperatorContext(self: *Solver, tag: Ast.Node.Tag, expected: ?*Term) ?*Term {
        const op = operatorHook(tag) orelse return null;
        if (op.returnsBool()) return null;
        const context = expected orelse return null;
        return if (self.nominalOperand(context)) context else null;
    }

    // Resolve candidate signatures in the solver pool before QueryValidation
    // copies it: selected result IDs must outlive that disposable validator.
    fn operatorSignatures(self: *Solver, module: *Module, tag: Ast.Node.Tag, known: *Term, known_left: bool, warm_only: bool) Ir.BuildError!?*Term {
        const op = operatorHook(tag) orelse return null;
        if (!self.nominalOperand(known)) return null;
        const was_readonly = self.readonly_layouts;
        self.readonly_layouts = true;
        defer self.readonly_layouts = was_readonly;
        const ty = (try self.materialize(known, 0)) orelse return null;
        const nominal = self.ir.getType(ty).?;
        if (nominal == .record and nominal.record.anonymous != .none) return null;
        const source = if (nominal == .record) nominal.record.source else nominal.enumeration.source;
        const identity = if (nominal == .record) nominal.record.identity else nominal.enumeration.identity;
        const owner = if (module.compilation) |comp| comp.getModule(source).? else module;
        const concrete: ?u32 = if (nominal == .record and nominal.record.type_args.len != 0) @backingInt(ty) else null;
        const reverse = tag == .greater_than or tag == .less_or_equal;
        const index: usize = if (known_left != reverse) 0 else 1;
        var candidate: ?Ir.TypeId = null;
        for (owner.declarations.items) |decl| {
            if (decl.container != @as(Module.DeclId, @fromBackingInt(identity)) or decl.operator != op or
                (decl.concrete_type != null and decl.concrete_type != concrete) or decl.is_generic_function or decl.noreturn or
                (owner != module and !decl.public)) continue;
            const function = owner.source.ast.declFunction(decl.node) orelse continue;
            const signature_id = (try TypeResolver.resolveInScopeReadOnly(owner, self.ir, function.proto_node, decl.container, concrete orelse decl.concrete_type, decl.function_bindings)) orelse continue;
            const hook_type = self.ir.getType(signature_id).?;
            if (warm_only) continue;
            if (hook_type != .function or hook_type.function.params.len != 2) continue;
            const hook = hook_type.function;
            if (self.ir.getType(hook.result).? == .reference) continue;
            if (op.returnsBool() and self.ir.getType(hook.result).? != .boolean) continue;
            const owner_param = self.ir.operatorOperandType(hook.params[index]) orelse continue;
            if (owner_param != ty) continue;
            const param = self.ir.operatorOperandType(hook.params[1 - index]) orelse continue;
            if (candidate) |previous| {
                if (previous != param) return null;
            } else candidate = param;
        }
        return if (candidate) |param| try self.fromType(param, known.span, 0) else if (op == .equal) known else null;
    }

    fn operatorParameter(self: *Solver, module: *Module, tag: Ast.Node.Tag, known: *Term, known_left: bool) Ir.BuildError!?*Term {
        return self.operatorSignatures(module, tag, known, known_left, false);
    }

    fn returnOnlyVariable(value: *Term, params: []const *Term, depth: usize) bool {
        if (depth >= max_depth) return false;
        const result = root(value);
        return switch (result.value) {
            .unknown => blk: {
                for (params) |param| if (occurs(result, param, 0)) break :blk false;
                break :blk true;
            },
            .array => |array| returnOnlyVariable(array.child, params, depth + 1),
            .array_view => |child| returnOnlyVariable(child, params, depth + 1),
            .range => |child| returnOnlyVariable(child, params, depth + 1),
            .reference => |reference| returnOnlyVariable(reference.child, params, depth + 1),
            .function => |function| blk: {
                for (function.params) |param| if (returnOnlyVariable(param, params, depth + 1)) break :blk true;
                break :blk returnOnlyVariable(function.result, params, depth + 1);
            },
            .nominal => |nominal| blk: {
                for (nominal.args) |arg| if (returnOnlyVariable(arg, params, depth + 1)) break :blk true;
                break :blk false;
            },
            else => false,
        };
    }

    fn scalarOperand(self: *Solver, value: *Term) bool {
        const operand = root(value);
        if (self.nominalOperand(operand)) return false;
        if (operand.value != .unknown) return true;
        for (self.defaults.items) |candidate| if (root(candidate.term) == operand) return true;
        return false;
    }

    fn resolveOperations(self: *Solver) Ir.BuildError!bool {
        const was_readonly = self.readonly_layouts;
        self.readonly_layouts = true;
        defer self.readonly_layouts = was_readonly;
        var progress = false;
        var i: usize = 0;
        while (i < self.operations.items.len and !self.failed) {
            const operation = self.operations.items[i];
            const left = root(operation.lhs);
            if ((operation.tag == .add or operation.tag == .assign_add) and left.value == .array and operation.rhs != null and root(operation.rhs.?).value == .array) {
                try self.unify(left.value.array.child, root(operation.rhs.?).value.array.child, operation.span, 0);
                const result = root(operation.result);
                if (result.value == .array) {
                    try self.unify(result.value.array.child, left.value.array.child, operation.span, 0);
                } else try self.unify(operation.result, try self.term(.{ .array = .{ .child = left.value.array.child } }, operation.span), operation.span, 0);
                try self.query_operations.append(self.allocator, .{ .tag = operation.tag, .operand = operation.lhs, .span = operation.span, .module = operation.module, .node = operation.node });
                _ = self.operations.swapRemove(i);
                progress = true;
                continue;
            }
            if (operation.rhs) |rhs| {
                if (root(rhs).value == .unknown) {
                    if (try self.operatorParameter(operation.module, operation.tag, operation.lhs, true)) |param| try self.unify(rhs, param, operation.span, 0);
                }
                if (root(operation.lhs).value == .unknown) {
                    if (try self.operatorParameter(operation.module, operation.tag, rhs, false)) |param| try self.unify(operation.lhs, param, operation.span, 0);
                }
            }
            if (operation.rhs) |rhs| {
                const x = root(operation.lhs).value;
                const y = root(rhs).value;
                if ((x == .known and !self.nominalOperand(operation.lhs) and y == .unknown) or
                    (y == .known and !self.nominalOperand(rhs) and x == .unknown))
                    try self.unify(operation.lhs, rhs, operation.span, 0);
            }
            if (self.scalarOperand(operation.lhs) and (if (operation.rhs) |rhs| self.scalarOperand(rhs) else true)) {
                if (operation.rhs) |rhs| try self.unify(operation.lhs, rhs, operation.span, 0);
                if (operatorHook(operation.tag) == null or !operatorHook(operation.tag).?.returnsBool()) try self.unify(operation.result, operation.lhs, operation.span, 0);
            }
            const lhs = (try self.materialize(operation.lhs, 0)) orelse {
                i += 1;
                continue;
            };
            const rhs: ?Ir.TypeId = if (operation.rhs) |right| (try self.materialize(right, 0)) orelse {
                i += 1;
                continue;
            } else null;
            const nominal = self.nominalOperand(operation.lhs) or (if (operation.rhs) |right| self.nominalOperand(right) else false);
            const op = operatorHook(operation.tag);
            var result: *Term = operation.lhs;
            const structural_equality = (operation.tag == .equal_equal or operation.tag == .bang_equal) and rhs != null and lhs == rhs.?;
            if (nominal and op != null and !structural_equality) {
                _ = try self.operatorSignatures(operation.module, operation.tag, operation.lhs, true, true);
                if (operation.rhs) |right| _ = try self.operatorSignatures(operation.module, operation.tag, right, false, true);
                // Materialize before the disposable validator copies the type pool.
                var validation = try BodyChecker.QueryValidation.init(self.ir);
                defer validation.deinit();
                var params = [_]Ir.TypeId{ lhs, rhs orelse lhs };
                if (operation.tag == .greater_than or operation.tag == .less_or_equal) std.mem.swap(Ir.TypeId, &params[0], &params[1]);
                const selected = try validation.operatorOperands(operation.module, operation.node, params[0..if (rhs != null) @as(usize, 2) else 1], op.?);
                if (selected) |ty| {
                    result = try self.fromType(ty, operation.span, 0);
                } else {
                    self.failed = true;
                    return progress;
                }
            } else {
                if (operation.rhs) |right| try self.unify(operation.lhs, right, operation.span, 0);
                if (op) |hook| if (hook.returnsBool()) {
                    result = try self.fromType(try self.ir.internType(.boolean), operation.span, 0);
                };
                try self.query_operations.append(self.allocator, .{ .tag = operation.tag, .operand = operation.lhs, .span = operation.span, .module = operation.module, .node = operation.node });
            }
            try self.unify(operation.result, result, operation.span, 0);
            _ = self.operations.swapRemove(i);
            progress = true;
        }
        return progress;
    }

    // Defaults fill only unresolved leaves after all exact constraints. A
    // candidate must never conflict with a contextual type that already won.
    fn applyDefaults(self: *Solver) Ir.BuildError!void {
        try self.finishBodies();
        // Apply floating leaves first, including inside containers. Shared soft
        // integer candidates then yield without ever changing an exact type.
        self.float_defaults_only = true;
        for (self.defaults.items) |candidate| try self.defaultTerm(candidate.term, candidate.ty, 0);
        self.float_defaults_only = false;
        for (self.defaults.items) |candidate| try self.defaultTerm(candidate.term, candidate.ty, 0);
        // Prefer supplied owned-array constraints/defaults before inferring a
        // view from an otherwise unconstrained argument to a borrowing call.
        for (self.view_arguments.items) |argument| if (root(argument.actual).value == .unknown) {
            try self.unify(argument.actual, argument.expected, argument.span, 0);
        };
        try self.finishBodies();
        if (self.failed) return;
        for (self.function_results.items) |result| if (root(result).value == .array_view) {
            try self.fail(.unsupported_borrow, self.call_span, result.span);
            return;
        };
        if (self.operations.items.len != 0) {
            // Deferred operators cannot validate an unbound generic input.
            // Diagnose the missing call constraint, not a dependent body local,
            // only after callbacks, projections, and defaults reach a fixed point.
            for (self.parameters) |param| if (!resolved(param, 0)) {
                try self.fail(if (self.unsupported != null) .generic_function_inference_unsupported else .generic_function_ambiguous, self.unsupported orelse self.call_span, param.span);
                return;
            };
            try self.fail(.unresolved_value_type, self.operations.items[0].span, null);
            return;
        }
        const was_readonly_layouts = self.readonly_layouts;
        self.readonly_layouts = true;
        defer self.readonly_layouts = was_readonly_layouts;
        for (self.default_types.items) |default| {
            // Generic type arguments may only become concrete after later
            // arguments and callback bodies have supplied their constraints.
            const ty = (try self.materialize(default.operand, 0)) orelse {
                if (!self.failed) try self.fail(.generic_function_ambiguous, self.call_span, default.operand.span);
                return;
            };
            // Copy the pool only after materializing this requested type. The
            // validator owns all temporary values and never demands a body.
            var validation = try BodyChecker.QueryValidation.init(self.ir);
            defer validation.deinit();
            if (!try validation.defaultType(default.module, default.node, ty)) {
                self.failed = true;
                return;
            }
        }
        for (self.ordered_types.items) |ordered| {
            const ty = (try self.materialize(ordered.operand, 0)) orelse {
                if (!self.failed) try self.fail(.generic_function_ambiguous, self.call_span, ordered.operand.span);
                return;
            };
            var validation = try BodyChecker.QueryValidation.init(self.ir);
            defer validation.deinit();
            if (!try validation.ordered(ordered.module, ordered.node, ty)) {
                self.failed = true;
                return;
            }
        }
        {
            const was_querying = self.querying;
            self.querying = true;
            defer self.querying = was_querying;
            for (self.query_types.items) |intermediate| {
                if (try self.materialize(intermediate, 0) == null) {
                    if (!self.failed) try self.fail(switch (root(intermediate).value) {
                        .array => .array_literal_needs_type,
                        .function => .generic_function_ambiguous,
                        else => .unresolved_value_type,
                    }, intermediate.span, null);
                    return;
                }
            }
        }
        for (self.query_locals.items) |local| {
            const ty = (try self.materialize(local.operand, 0)) orelse {
                try self.fail(.unresolved_value_type, local.operand.span, null);
                return;
            };
            if (!try BodyChecker.validateLocalType(local.module, self.ir, local.node, ty)) {
                self.failed = true;
                return;
            }
        }
        for (self.query_assignments.items) |assignment| {
            if (root(assignment.operand).value == .reference and !BodyChecker.isReferenceRebind(&assignment.module.source.ast, assignment.node)) {
                try self.fail(.unsupported_borrow, assignment.module.tokenSpan(assignment.module.source.ast.firstToken(assignment.node)), null);
                return;
            }
        }
        for (self.query_unions.items) |constructor| {
            const ty = (try self.materialize(constructor.payload_type, 0)) orelse {
                try self.fail(.unresolved_value_type, constructor.payload_type.span, null);
                return;
            };
            if ((constructor.payload == 0) != (self.ir.getType(ty).? == .void)) {
                try self.fail(.invalid_union_constructor, constructor.module.tokenSpan(constructor.module.source.ast.firstToken(constructor.node)), null);
                return;
            }
        }
        for (self.length_operands.items) |operand| {
            const value = root(operand).value;
            if (value == .array or value == .array_view or value == .range or value == .never or (value == .known and self.ir.getType(value.known).? == .string)) continue;
            try self.fail(if (value == .unknown) .generic_function_ambiguous else .expression_type_mismatch, operand.span, null);
        }
        for (self.query_places.items) |place| {
            const operand = root(place.operand);
            const valid = switch (place.kind) {
                .array, .borrow_array, .clear_array => operand.value == .array,
                .borrow_owner => operand.value != .reference and operand.value != .array_view and operand.value != .unknown and (operand.value != .known or Ir.isArrayElement(self.ir.getType(operand.value.known).?)),
                .record, .borrow_record => operand.value == .structural or (operand.value == .nominal and !self.tagged(operand)) or (operand.value == .known and self.ir.getType(operand.value.known).? == .record and !self.ir.getType(operand.value.known).?.record.tagged),
                .mutable_reference => operand.value == .reference and operand.value.reference.mutable,
                .writable_array => operand.value == .array and operand.value.array.mutable,
            };
            if (!valid) try self.fail(switch (place.kind) {
                .borrow_array, .borrow_owner, .borrow_record => .unsupported_borrow,
                .clear_array => .expression_type_mismatch,
                .mutable_reference, .writable_array => .immutable_assignment,
                .array => .unsupported_assignment_target,
                .record => .unsupported_assignment_target,
            }, place.span, null);
        }
        for (self.query_statements.items) |statement| {
            const operand = root(statement.operand);
            if (operand.value != .never and (operand.value != .known or self.ir.getType(operand.value.known).? != .void)) try self.fail(.unused_block_value, statement.span, null);
        }
        if (self.failed) return;
        if (self.query_literals.items.len != 0 or self.query_strings.items.len != 0 or self.query_matches.items.len != 0 or self.query_printables.items.len != 0 or self.query_unions.items.len != 0 or self.query_operations.items.len != 0) {
            // Resolve all type metadata before copying the pool. Literal decoding
            // and shared pattern validation then own only disposable constants.
            for (self.query_matches.items) |match| for (match.subjects) |subject| {
                _ = try self.materialize(subject, 0);
            };
            for (self.query_printables.items) |printable| {
                _ = try self.materialize(printable.operand, 0);
            }
            for (self.query_operations.items) |operation| {
                const comparable = operation.tag == .equal_equal or operation.tag == .bang_equal or operation.tag == .in;
                if (comparable or (operatorHook(operation.tag) != null and self.nominalOperand(operation.operand))) {
                    if (try self.materialize(operation.operand, 0) == null) {
                        if (!self.failed) try self.fail(.unresolved_value_type, operation.span, null);
                        return;
                    }
                }
            }
            var validation = try BodyChecker.QueryValidation.init(self.ir);
            defer validation.deinit();
            for (self.query_unions.items) |constructor| if (constructor.enum_payload) {
                const ty = (try self.materialize(constructor.payload_type, 0)) orelse return;
                if (!try validation.enumOperand(constructor.module, constructor.payload, ty)) self.failed = true;
            };
            for (self.query_literals.items) |literal| {
                const operand = root(literal.operand);
                if (operand.value != .known) {
                    if (operand.value != .unknown) try self.fail(.literal_type_mismatch, literal.module.tokenSpan(literal.module.source.ast.firstToken(literal.node)), null);
                    continue;
                }
                if (!try validation.literal(literal.module, literal.node, operand.value.known)) self.failed = true;
            }
            for (self.query_strings.items) |string| if (!try validation.stringSyntax(string.module, string.node)) {
                self.failed = true;
            };
            for (self.query_matches.items) |match| {
                const types = try self.allocator.alloc(Ir.TypeId, match.subjects.len);
                for (match.subjects, types) |subject, *ty| ty.* = (try self.materialize(subject, 0)) orelse {
                    try self.fail(.unresolved_value_type, subject.span, null);
                    return;
                };
                if (!try validation.matchPatterns(match.module, match.node, types)) self.failed = true;
            }
            for (self.query_printables.items) |printable| {
                const ty = (try self.materialize(printable.operand, 0)) orelse {
                    try self.fail(.unresolved_value_type, printable.operand.span, null);
                    return;
                };
                const valid = if (printable.interpolation) try validation.printable(printable.module, printable.node, ty) else try validation.printArgument(printable.module, printable.node, ty);
                if (!valid) self.failed = true;
            }
            for (self.query_operations.items) |operation| switch (operation.tag) {
                .equal_equal, .bang_equal, .in => {
                    const ty = (try self.materialize(operation.operand, 0)).?;
                    if (!try validation.comparable(operation.module, operation.node, ty)) self.failed = true;
                },
                else => if (operatorHook(operation.tag)) |op| {
                    if (self.nominalOperand(operation.operand)) {
                        const ty = (try self.materialize(operation.operand, 0)).?;
                        if (!try validation.operator(operation.module, operation.node, ty, op)) self.failed = true;
                    }
                },
            };
        }
        for (self.query_operations.items) |operation| {
            if (operation.tag == .equal_equal or operation.tag == .bang_equal or operation.tag == .in) continue;
            if (operatorHook(operation.tag) != null and self.nominalOperand(operation.operand)) continue;
            const operand = root(operation.operand);
            if (operand.value == .array and (operation.tag == .add or operation.tag == .assign_add)) continue;
            if (operand.value != .known) {
                try self.fail(.operator_not_supported, operation.span, null);
                continue;
            }
            const ty = self.ir.getType(operand.value.known).?;
            if (operation.tag == .negation or operation.tag == .bit_not) {
                if (BodyChecker.unaryTypeIssue(ty, operation.tag)) |issue| try self.fail(issue, operation.span, null);
                continue;
            }
            const valid = switch (operation.tag) {
                .less_than, .greater_than, .less_or_equal, .greater_or_equal => ty == .integer or ty == .float,
                .bit_not, .bit_and, .bit_or, .bit_xor, .mod, .assign_mod => ty == .integer,
                .add, .assign_add => ty == .integer or ty == .float or ty == .string,
                else => ty == .integer or ty == .float,
            };
            if (!valid) try self.fail(.operator_not_supported, operation.span, null);
        }
    }

    fn retainFloatDefaults(self: *Solver, value: *Term, depth: usize) void {
        if (depth >= max_depth) return;
        switch (value.value) {
            .known => |ty| if (self.ir.getType(ty).? != .float) {
                value.value = .unknown;
            },
            .array => |array| self.retainFloatDefaults(array.child, depth + 1),
            .array_view => |child| self.retainFloatDefaults(child, depth + 1),
            .range => |element| self.retainFloatDefaults(element, depth + 1),
            .reference => |reference| self.retainFloatDefaults(reference.child, depth + 1),
            .structural => |s| for (s.fields) |member| {
                self.retainFloatDefaults(member, depth + 1);
            },
            .nominal => |n| for (n.args) |arg| {
                self.retainFloatDefaults(arg, depth + 1);
            },
            .function => |f| {
                for (f.params) |param| self.retainFloatDefaults(param, depth + 1);
                self.retainFloatDefaults(f.result, depth + 1);
            },
            else => {},
        }
    }

    fn defaultTerm(self: *Solver, value: *Term, ty: Ir.TypeId, depth: usize) Ir.BuildError!void {
        if (depth >= max_depth) return;
        const t = root(value);
        switch (t.value) {
            .unknown => {
                const fallback = try self.fromType(ty, t.span, depth + 1);
                if (self.float_defaults_only) self.retainFloatDefaults(fallback, depth + 1);
                t.value = .{ .link = fallback };
            },
            .array => |array| switch (self.ir.getType(ty).?) {
                .array => |fallback| if (array.mutable == fallback.mutable) {
                    try self.defaultTerm(array.child, fallback.child, depth + 1);
                },
                else => {},
            },
            .array_view => |child| switch (self.ir.getType(ty).?) {
                .array_view => |fallback| try self.defaultTerm(child, fallback, depth + 1),
                .array => |fallback| try self.defaultTerm(child, fallback.child, depth + 1),
                else => {},
            },
            .range => |element| switch (self.ir.getType(ty).?) {
                .range => |fallback| try self.defaultTerm(element, fallback, depth + 1),
                else => {},
            },
            .reference => |reference| switch (self.ir.getType(ty).?) {
                .reference => |fallback| if (reference.mutable == fallback.mutable or !reference.mutable) {
                    try self.defaultTerm(reference.child, fallback.child, depth + 1);
                },
                else => {},
            },
            .function => |function| switch (self.ir.getType(ty).?) {
                .function => |fallback| {
                    if (function.params.len != fallback.params.len) return;
                    for (function.params, fallback.params) |param, candidate| try self.defaultTerm(param, candidate, depth + 1);
                    try self.defaultTerm(function.result, fallback.result, depth + 1);
                },
                else => {},
            },
            .structural => |s| switch (self.ir.getType(ty).?) {
                .record => |r| {
                    if (r.anonymous == .none or (r.anonymous == .positional) != s.positional or r.fields.len != s.fields.len) return;
                    for (s.names, s.fields, r.fields) |name, member, fallback| {
                        if (!s.positional and !std.mem.eql(u8, name, fallback.name)) return;
                        try self.defaultTerm(member, fallback.ty, depth + 1);
                    }
                },
                else => {},
            },
            .nominal => |nominal| switch (self.ir.getType(ty).?) {
                .record => |record| {
                    if (record.anonymous != .none or record.source != nominal.module.source.id or record.identity != @backingInt(nominal.id) or record.type_args.len != nominal.args.len) return;
                    for (nominal.args, record.type_args) |arg, fallback| try self.defaultTerm(arg, fallback, depth + 1);
                },
                else => {},
            },
            else => {},
        }
    }

    fn constrain(self: *Solver, ref: Ref, arguments: []const Argument, expected: ?Argument) Ir.BuildError!?Frame {
        const container = try self.referenceContainer(ref);
        const instance = (try self.signature(ref, container, 0)) orelse return null;
        var frame = instance.frame;
        const signature_type = instance.function;
        self.parameters = signature_type.params;
        if (signature_type.params.len != arguments.len) {
            try self.fail(.argument_count_mismatch, self.call_span, ref.span());
            return null;
        }
        for (arguments, signature_type.params) |arg, param| {
            if (arg.terminal) return if (self.failed) null else frame;
            if (arg.ty) |ty| try self.unifyArgument(param, try self.fromType(ty, arg.span, 0), arg.span);
            if (arg.default_type) |ty| try self.defaults.append(self.allocator, .{ .term = param, .ty = ty });
            if (arg.template) |callback| {
                const callback_container = try self.referenceContainer(callback);
                const candidate = (try self.signature(callback, callback_container, 0)) orelse return null;
                try self.unify(param, try self.term(.{ .function = candidate.function }, arg.span), arg.span, 0);
                const proto = callback.module.source.ast.fullFnProto(callback.function().proto_node).?;
                var iterator = proto.iterate(&callback.module.source.ast);
                var inferred = proto.ast.infer_result;
                while (iterator.next()) |p| inferred = inferred or p.inferred;
                if (inferred or !resolved(param, 0)) try self.deferBody(candidate.frame, 0);
            }
        }
        if (!ref.isNoreturn()) {
            if (expected) |arg| if (arg.ty) |ty| try self.unifyValue(try self.fromType(ty, arg.span, 0), signature_type.result, arg.span);
        }
        try self.body(&frame, 0);
        try self.finishBodies();
        return if (self.failed) null else frame;
    }

    fn resolved(term_value: *Term, depth: usize) bool {
        if (depth >= max_depth) return false;
        return switch (root(term_value).value) {
            .unknown, .never => false,
            .link => unreachable,
            .known => true,
            .array => |array| resolved(array.child, depth + 1),
            .array_view => |child| resolved(child, depth + 1),
            .range => |element| resolved(element, depth + 1),
            .reference => |reference| resolved(reference.child, depth + 1),
            .function => |f| blk: {
                for (f.params) |param| if (!resolved(param, depth + 1)) break :blk false;
                break :blk resolved(f.result, depth + 1);
            },
            .structural => |s| blk: {
                for (s.fields) |member| if (!resolved(member, depth + 1)) break :blk false;
                break :blk true;
            },
            .nominal => |n| blk: {
                for (n.args) |arg| if (!resolved(arg, depth + 1)) break :blk false;
                break :blk true;
            },
        };
    }

    fn fail(self: *Solver, tag: Module.Diagnostic.Tag, span: Module.Span, related: ?Module.Span) Ir.BuildError!void {
        if (self.failed) return;
        self.failed = true;
        if (self.read_only) return;
        try self.caller.diagnostics.append(self.caller.allocator, .{ .tag = tag, .span = span, .related = related });
    }

    fn term(self: *Solver, value: @FieldType(Term, "value"), span: Module.Span) Ir.BuildError!*Term {
        if (self.count >= max_terms) {
            try self.fail(.generic_function_limit, self.call_span, span);
            // Keep traversals finite even after a limit has been diagnosed.
            return error.TooManyEntries;
        }
        self.count += 1;
        const result = try self.allocator.create(Term);
        result.* = .{ .value = value, .span = span };
        if (self.querying) switch (value) {
            .array, .array_view, .range, .reference, .function, .nominal, .structural => try self.query_types.append(self.allocator, result),
            else => {},
        };
        return result;
    }

    fn root(t: *Term) *Term {
        var current = t;
        while (current.value == .link) current = current.value.link;
        return current;
    }

    fn fromType(self: *Solver, ty: Ir.TypeId, span: Module.Span, depth: usize) Ir.BuildError!*Term {
        if (self.querying and self.ir.getType(ty).? == .record and !try TypeResolver.completeRecordReadOnly(self.caller, self.ir, ty)) {
            self.failed = true;
            return self.term(.unknown, span);
        }
        if (depth >= max_depth) {
            try self.fail(.generic_function_limit, self.call_span, span);
            return self.term(.unknown, span);
        }
        return switch (self.ir.getType(ty).?) {
            .array => |array| self.term(.{ .array = .{ .child = try self.fromType(array.child, span, depth + 1), .mutable = array.mutable } }, span),
            .array_view => |child| self.term(.{ .array_view = try self.fromType(child, span, depth + 1) }, span),
            .range => |element| self.term(.{ .range = try self.fromType(element, span, depth + 1) }, span),
            .reference => |reference| self.term(.{ .reference = .{ .child = try self.fromType(reference.child, span, depth + 1), .mutable = reference.mutable } }, span),
            .function => |f| blk: {
                const params = try self.allocator.alloc(*Term, f.params.len);
                for (f.params, params) |param, *out| out.* = try self.fromType(param, span, depth + 1);
                break :blk self.term(.{ .function = .{ .params = params, .result = try self.fromType(f.result, span, depth + 1) } }, span);
            },
            .record => |r| blk: {
                if (r.anonymous != .none) {
                    const names = try self.allocator.alloc([]const u8, r.fields.len);
                    const fields = try self.allocator.alloc(*Term, r.fields.len);
                    for (r.fields, names, fields) |member, *name, *out| {
                        name.* = member.name;
                        out.* = try self.fromType(member.ty, span, depth + 1);
                    }
                    break :blk self.term(.{ .structural = .{ .names = names, .fields = fields, .positional = r.anonymous == .positional } }, span);
                }
                if (r.type_args.len == 0) break :blk self.term(.{ .known = ty }, span);
                const owner = if (self.caller.compilation) |comp| comp.getModule(r.source).? else self.caller;
                const args = try self.allocator.alloc(*Term, r.type_args.len);
                for (r.type_args, args) |arg, *out| out.* = try self.fromType(arg, span, depth + 1);
                break :blk self.term(.{ .nominal = .{ .module = owner, .id = @fromBackingInt(r.identity), .args = args } }, span);
            },
            else => self.term(.{ .known = ty }, span),
        };
    }

    fn occurs(t: *Term, in: *Term, depth: usize) bool {
        const r = root(in);
        if (t == r or depth >= max_depth) return true;
        return switch (r.value) {
            .array => |array| occurs(t, array.child, depth + 1),
            .array_view => |child| occurs(t, child, depth + 1),
            .range => |element| occurs(t, element, depth + 1),
            .reference => |reference| occurs(t, reference.child, depth + 1),
            .function => |f| blk: {
                for (f.params) |p| if (occurs(t, p, depth + 1)) break :blk true;
                break :blk occurs(t, f.result, depth + 1);
            },
            .structural => |s| blk: {
                for (s.fields) |member| if (occurs(t, member, depth + 1)) break :blk true;
                break :blk false;
            },
            .nominal => |n| blk: {
                for (n.args) |arg| if (occurs(t, arg, depth + 1)) break :blk true;
                break :blk false;
            },
            else => false,
        };
    }

    // Value conversion never recurses covariantly: children and callback
    // signatures still use exact unification, and the source keeps its capability.
    fn unifyValue(self: *Solver, expected: *Term, actual: *Term, span: Module.Span) Ir.BuildError!void {
        const formal = root(expected);
        const source = root(actual);
        if (formal.value == .array and source.value == .array and !formal.value.array.mutable and source.value.array.mutable)
            return self.unify(formal.value.array.child, source.value.array.child, span, 0);
        if (formal.value == .array_view and source.value == .array)
            return self.unify(formal.value.array_view, source.value.array.child, span, 0);
        return self.unify(expected, actual, span, 0);
    }

    // Bare generic substitutions capture the full type, even after being bound.
    // Reference weakening remains restricted to its existing argument sites.
    fn unifyArgument(self: *Solver, param: *Term, argument: *Term, span: Module.Span) Ir.BuildError!void {
        const formal = root(param);
        const actual = root(argument);
        if (formal.value == .reference and actual.value == .reference and !formal.value.reference.mutable and actual.value.reference.mutable)
            return self.unify(formal.value.reference.child, actual.value.reference.child, span, 0);
        if (param.exact) return self.unify(param, argument, span, 0);
        // Whole-array borrowing is a value argument conversion only. The child
        // and all callback signatures remain invariant.
        if (formal.value == .array_view) {
            if (actual.value == .array)
                return self.unify(formal.value.array_view, actual.value.array.child, span, 0);
            if (actual.value == .unknown) {
                try self.view_arguments.append(self.allocator, .{ .expected = param, .actual = argument, .span = span });
                return;
            }
        }
        return self.unifyValue(param, argument, span);
    }

    fn unifyField(self: *Solver, expected: *Term, actual: *Term, span: Module.Span) Ir.BuildError!void {
        if (self.failed) return;
        const start = self.caller.diagnostics.items.len;
        try self.unifyArgument(expected, actual, span);
        // Shared terms may originate at a declaration, but this conflict belongs
        // to the initializer operand currently being checked.
        if (self.caller.diagnostics.items.len > start and self.caller.diagnostics.items[start].tag == .generic_function_conflict)
            self.caller.diagnostics.items[start].span = span;
    }

    fn unify(self: *Solver, a: *Term, b: *Term, span: Module.Span, depth: usize) Ir.BuildError!void {
        if (self.failed) return;
        if (depth >= max_depth) return self.fail(.generic_function_limit, self.call_span, span);
        const x = root(a);
        const y = root(b);
        if (x == y or x.value == .never or y.value == .never) return;
        if (x.value == .unknown or y.value == .unknown) {
            const variable = if (x.value == .unknown) x else y;
            const value = if (x.value == .unknown) y else x;
            if (occurs(variable, value, 0)) return self.fail(.generic_function_conflict, span, variable.span);
            variable.value = .{ .link = value };
            return;
        }
        if (std.meta.activeTag(x.value) == std.meta.activeTag(y.value)) switch (x.value) {
            .known => |ty| if (ty == y.value.known) return,
            .array => |array| {
                if (array.mutable == y.value.array.mutable) return self.unify(array.child, y.value.array.child, span, depth + 1);
            },
            .array_view => |child| return self.unify(child, y.value.array_view, span, depth + 1),
            .range => |element| return self.unify(element, y.value.range, span, depth + 1),
            .reference => |reference| {
                if (reference.mutable == y.value.reference.mutable) return self.unify(reference.child, y.value.reference.child, span, depth + 1);
            },
            .function => |f| {
                const g = y.value.function;
                if (f.params.len == g.params.len) {
                    for (f.params, g.params) |p, q| try self.unify(p, q, span, depth + 1);
                    return self.unify(f.result, g.result, span, depth + 1);
                }
            },
            .structural => |s| {
                const other = y.value.structural;
                if (s.positional == other.positional and s.fields.len == other.fields.len) {
                    for (s.names, other.names) |p, q| if (!s.positional and !std.mem.eql(u8, p, q)) return self.fail(.generic_function_conflict, y.span, x.span);
                    for (s.fields, other.fields) |p, q| try self.unify(p, q, span, depth + 1);
                    return;
                }
            },
            .nominal => |n| {
                const m = y.value.nominal;
                if (n.module == m.module and n.id == m.id and n.args.len == m.args.len) {
                    for (n.args, m.args) |p, q| try self.unify(p, q, span, depth + 1);
                    return;
                }
            },
            else => unreachable,
        };

        try self.fail(.generic_function_conflict, y.span, x.span);
    }

    fn signatureVariablesBound(frame: *Frame, node: Ast.Node.Index) bool {
        const ast = &frame.ref.module.source.ast;
        for (ast.tokens.items(.tag)[ast.firstToken(node) .. ast.lastToken(node) + 1], ast.firstToken(node)..) |tag, token| {
            if (tag != .type_variable) continue;
            const name = ast.tokenSlice(@intCast(token));
            for (frame.variables) |variable| {
                if (std.mem.eql(u8, variable.name, name)) break;
            } else return false;
        }
        return true;
    }

    fn lexicalRoot(frame: *Frame, node: Ast.Node.Index) bool {
        const ast = &frame.ref.module.source.ast;
        var base = node;
        while (ast.nodes.items(.tag)[base] == .field_access) base = ast.nodes.items(.data)[base].lhs;
        if (ast.nodes.items(.tag)[base] != .identifier) return false;
        const name = ast.tokenSlice(ast.firstToken(base));
        if (primitives.isPrimitive(name)) return false;
        var i = frame.locals.items.len;
        while (i != 0) {
            i -= 1;
            const local = frame.locals.items[i];
            if (std.mem.eql(u8, local.name, name)) return local.global == null;
        }
        return false;
    }

    fn containerTypeRoot(frame: *Frame, node: Ast.Node.Index) bool {
        const container = frame.container orelse return false;
        const ast = &frame.ref.module.source.ast;
        var base = node;
        while (ast.nodes.items(.tag)[base] == .field_access) base = ast.nodes.items(.data)[base].lhs;
        if (ast.nodes.items(.tag)[base] != .identifier) return false;
        const name = ast.tokenSlice(ast.firstToken(base));
        const owner_ast = &container.module.source.ast;
        const declaration = container.module.getDeclaration(container.id).?;
        const full = owner_ast.decl(declaration.node).ast;
        if (declaration.is_generic) {
            var params = owner_ast.fullFnProto(full.type_node).?.iterate(owner_ast);
            while (params.next()) |param| if (std.mem.eql(u8, owner_ast.tokenSlice(param.name_token.?), name)) return true;
        }
        for (owner_ast.fullStruct(full.init_node).?) |member| {
            if (TypeResolver.isThisAlias(owner_ast, member) and std.mem.eql(u8, owner_ast.tokenSlice(owner_ast.decl(member).ast.let_token + 1), name)) return true;
        }
        return false;
    }

    fn validateBindingName(self: *Solver, frame: *Frame, token: Ast.TokenIndex, scope: usize) Ir.BuildError!void {
        const module = frame.ref.module;
        const name = module.source.ast.tokenSlice(token);
        const span = module.tokenSpan(token);
        if (primitives.isPrimitive(name)) return self.fail(.unsupported_shadowing, span, null);
        if (std.mem.startsWith(u8, name, "@\"")) return self.fail(.unsupported_name, span, null);
        for (frame.locals.items[scope..]) |local| if (std.mem.eql(u8, local.name, name)) return self.fail(.duplicate_name, span, local.term.span);
    }

    fn typeNode(self: *Solver, frame: *Frame, node: Ast.Node.Index, depth: usize) Ir.BuildError!*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const span = module.tokenSpan(ast.firstToken(node));
        if (depth >= max_depth) {
            try self.fail(.generic_function_limit, self.call_span, span);
            return self.term(.unknown, span);
        }
        if (((ast.nodes.items(.tag)[node] == .identifier or ast.nodes.items(.tag)[node] == .field_access) and lexicalRoot(frame, node)) or
            (ast.nodes.items(.tag)[node] == .field_access and containerTypeRoot(frame, node)))
        {
            try self.fail(.not_a_type, span, null);
            return self.term(.unknown, span);
        }
        switch (ast.nodes.items(.tag)[node]) {
            .inferred_type => return self.term(.unknown, span),
            .identifier => if (frame.container) |container| {
                const name = ast.tokenSlice(ast.firstToken(node));
                const owner_ast = &container.module.source.ast;
                const owner_decl = container.module.getDeclaration(container.id).?;
                const full = owner_ast.decl(owner_decl.node).ast;
                for (owner_ast.fullStruct(full.init_node).?) |member| {
                    if (!TypeResolver.isThisAlias(owner_ast, member)) continue;
                    if (std.mem.eql(u8, owner_ast.tokenSlice(owner_ast.decl(member).ast.let_token + 1), name)) return self.term(.{ .nominal = container }, span);
                }
                if (owner_decl.is_generic) {
                    var iterator = owner_ast.fullFnProto(full.type_node).?.iterate(owner_ast);
                    for (container.args) |arg| {
                        const param = iterator.next().?;
                        if (std.mem.eql(u8, owner_ast.tokenSlice(param.name_token.?), name)) return arg;
                    }
                }
            },
            .type_variable => {
                const name = ast.tokenSlice(ast.firstToken(node));
                for (frame.variables) |v| if (std.mem.eql(u8, v.name, name)) {
                    v.term.exact = true;
                    return v.term;
                };
                try self.fail(.unbound_type_variable, span, null);
                return self.term(.unknown, span);
            },
            .range => if (ast.nodes.items(.data)[node].lhs == 0 and ast.tokens.items(.tag)[ast.nodes.items(.main_token)[node]] == .period_period)
                return self.term(.{ .range = try self.typeNode(frame, ast.nodes.items(.data)[node].rhs, depth + 1) }, span),
            .array_type => {
                const data = ast.nodes.items(.data)[node];
                return self.term(.{ .array = .{ .child = try self.typeNode(frame, data.rhs, depth + 1), .mutable = data.lhs != 0 } }, span);
            },
            .array_view_type => return self.term(.{ .array_view = try self.typeNode(frame, ast.nodes.items(.data)[node].rhs, depth + 1) }, span),
            .ref_type => {
                const data = ast.nodes.items(.data)[node];
                return self.term(.{ .reference = .{ .child = try self.typeNode(frame, data.rhs, depth + 1), .mutable = data.lhs != 0 } }, span);
            },
            .fn_proto, .fn_proto_one => {
                const proto = ast.fullFnProto(node).?;
                const params = try self.allocator.alloc(*Term, proto.ast.params.len);
                const base = frame.locals.items.len;
                defer frame.locals.shrinkRetainingCapacity(base);
                var iterator = proto.iterate(ast);
                for (params) |*param| {
                    const syntax = iterator.next().?;
                    param.* = try self.typeNode(frame, syntax.type_expr, depth + 1);
                    if (syntax.name_token) |token| try frame.locals.append(self.allocator, .{ .name = ast.tokenSlice(token), .term = param.* });
                }
                const result = if (proto.ast.return_type) |r| try self.typeNode(frame, r, depth + 1) else if (proto.ast.infer_result) try self.term(.unknown, span) else try self.fromType(try self.ir.internType(.void), span, depth + 1);
                return self.term(.{ .function = .{ .params = params, .result = result } }, span);
            },
            .call, .call_one => {
                const call = ast.fullCall(node).?;
                if (std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@TypeOf")) {
                    if (call.ast.args.len != 1) {
                        try self.fail(.argument_count_mismatch, span, null);
                        return self.term(.unknown, span);
                    }
                    const operand = call.ast.args[0];
                    if (ast.nodes.items(.tag)[operand] == .identifier) {
                        const name = ast.tokenSlice(ast.firstToken(operand));
                        var i = frame.locals.items.len;
                        while (i != 0) {
                            i -= 1;
                            const local = frame.locals.items[i];
                            if (!std.mem.eql(u8, local.name, name)) continue;
                            if (local.template != null) {
                                try self.fail(.not_a_value, module.tokenSpan(ast.firstToken(operand)), null);
                                return self.term(.unknown, span);
                            }
                            return local.term;
                        }
                        if (module.lookup(name)) |id| {
                            const declaration = module.getDeclaration(id).?;
                            if (!declaration.is_type_alias and !declaration.is_namespace and !declaration.is_generic and !declaration.is_generic_function) {
                                if (self.analysis) |analysis| {
                                    const index = analysis.entryIndex(module, id);
                                    if (index < analysis.entries.len) if (analysis.entries[index].type_id) |ty| return self.fromType(ty, span, depth + 1);
                                }
                                const index = if (module.compilation) |comp|
                                    @backingInt(comp.declaration_ids.get(.{ .source = module.source.id, .local = id }) orelse return self.term(.unknown, span))
                                else
                                    @backingInt(id);
                                if (index < self.types.len) if (self.types[index]) |ty| return self.fromType(ty, span, depth + 1);
                            }
                        }
                    }
                    const was_querying = self.querying;
                    self.querying = true;
                    defer self.querying = was_querying;
                    return self.expression(frame, operand, depth + 1);
                }
                if (frame.container != null and call.ast.args.len == 0 and std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@This")) return self.term(.{ .nominal = frame.container.? }, span);
                if (lexicalRoot(frame, call.ast.fn_expr) or containerTypeRoot(frame, call.ast.fn_expr)) {
                    try self.fail(.not_a_generic, span, null);
                    return self.term(.unknown, span);
                }
                if (TypeResolver.genericReference(module, call.ast.fn_expr)) |ref| {
                    const owner = if (module.compilation) |comp| comp.getModule(ref.source).? else module;
                    const declaration = owner.getDeclaration(ref.local).?;
                    const proto = owner.source.ast.fullFnProto(owner.source.ast.decl(declaration.node).ast.type_node).?;
                    if (call.ast.args.len != proto.ast.params.len) {
                        try self.fail(.generic_argument_count, span, declaration.name_span);
                        return self.term(.unknown, span);
                    }
                    const args = try self.allocator.alloc(*Term, call.ast.args.len);
                    for (call.ast.args, args) |arg, *out| out.* = try self.typeNode(frame, arg, depth + 1);
                    return self.term(.{ .nominal = .{ .module = owner, .id = ref.local, .args = args } }, span);
                }
            },
            else => {},
        }
        const decl = if (frame.ref.local == null) module.getDeclaration(frame.ref.id) else null;
        const start = module.diagnostics.items.len;
        defer if (self.read_only) module.diagnostics.shrinkRetainingCapacity(start);
        const ty = if (frame.container != null)
            try TypeResolver.resolveInScopeReadOnly(module, self.ir, node, null, null, &.{})
        else
            try TypeResolver.resolveInScopeReadOnly(module, self.ir, node, if (frame.ref.local) |local| local.container else decl.?.container, if (frame.ref.local) |local| local.concrete_type else decl.?.concrete_type, if (frame.ref.local) |local| local.outer_bindings else decl.?.function_bindings);
        if (ty) |known| return self.fromType(known, span, depth + 1);
        self.failed = true;
        return self.term(.unknown, span);
    }

    fn signature(self: *Solver, ref: Ref, container: ?Nominal, depth: usize) Ir.BuildError!?struct { frame: Frame, function: Function } {
        if (depth >= max_depth or self.failed) return null;
        const module = ref.module;
        const ast = &module.source.ast;
        const function = ref.function();
        var variables: std.ArrayList(Variable) = .empty;
        for (ast.tokens.items(.tag)[ast.firstToken(function.proto_node) .. ast.lastToken(function.proto_node) + 1], ast.firstToken(function.proto_node)..) |tag, token| {
            if (tag != .type_variable) continue;
            const name = ast.tokenSlice(@intCast(token));
            var found = false;
            for (variables.items) |v| if (std.mem.eql(u8, v.name, name)) {
                found = true;
                break;
            };
            if (!found) {
                var variable_term = try self.term(.unknown, module.tokenSpan(@intCast(token)));
                if (ref.local) |local| {
                    for (local.outer_variables) |variable| {
                        if (std.mem.eql(u8, variable.name, name)) {
                            variable_term = variable.term;
                            break;
                        }
                    }
                    for (local.outer_bindings) |binding| {
                        if (std.mem.eql(u8, binding.name, name)) {
                            variable_term = try self.fromType(binding.ty, module.tokenSpan(@intCast(token)), 0);
                            break;
                        }
                    }
                }
                try variables.append(self.allocator, .{ .name = name, .term = variable_term });
            }
        }
        if (ref.local) |local| for (local.outer_bindings) |binding| {
            var found = false;
            for (variables.items) |v| if (std.mem.eql(u8, v.name, binding.name)) {
                found = true;
                break;
            };
            if (!found) try variables.append(self.allocator, .{ .name = binding.name, .term = try self.fromType(binding.ty, ref.span(), 0) });
        };
        if (ref.local) |local| for (local.outer_variables) |variable| {
            var found = false;
            for (variables.items) |v| if (std.mem.eql(u8, v.name, variable.name)) {
                found = true;
                break;
            };
            if (!found) try variables.append(self.allocator, variable);
        };
        var frame: Frame = .{ .ref = ref, .variables = variables.items, .result = undefined, .container = container };
        if (ref.local) |local| try frame.locals.appendSlice(self.allocator, local.lexical_locals);
        if (ref.local) |local| for (local.captures) |capture| {
            try frame.locals.append(self.allocator, .{ .name = capture.name, .term = try self.fromType(capture.ty, ref.span(), 0), .template = capture.template, .mutable = capture.mutable });
        };
        const established = self.establishedType(ref);

        const signature_term = if (established) |ty| try self.fromType(ty, ref.span(), depth + 1) else try self.typeNode(&frame, function.proto_node, depth + 1);
        if (self.failed or signature_term.value != .function) return null;
        const f = signature_term.value.function;
        if (root(f.result).value == .array_view) {
            try self.fail(.unsupported_borrow, self.call_span, f.result.span);
            return null;
        }
        try self.function_results.append(self.allocator, f.result);
        frame.result = f.result;
        var iterator = ast.fullFnProto(function.proto_node).?.iterate(ast);
        for (f.params) |param| {
            const p = iterator.next().?;
            if (p.name_token) |token| try frame.locals.append(self.allocator, .{ .name = ast.tokenSlice(token), .term = param });
        }
        return .{ .frame = frame, .function = f };
    }

    fn body(self: *Solver, frame: *Frame, depth: usize) Ir.BuildError!void {
        if (self.failed) return;
        for (self.active.items) |ref| if (ref.module == frame.ref.module and ref.id == frame.ref.id and ref.local == frame.ref.local) return;
        if (depth >= max_specialization_depth) return self.fail(.generic_function_limit, self.call_span, null);
        try self.active.append(self.allocator, frame.ref);
        defer _ = self.active.pop();
        const ast = &frame.ref.module.source.ast;
        const function = frame.ref.function();
        if (function.body != 0) {
            const value = try self.expressionExpected(frame, function.body, frame.result, depth + 1);
            try self.unifyValue(frame.result, value, frame.ref.module.tokenSpan(ast.firstToken(function.body)));
            const proto = ast.fullFnProto(function.proto_node).?;
            if (proto.ast.infer_result and root(value).value == .never and !frame.returns_value and root(frame.result).value == .unknown)
                try self.unify(frame.result, try self.fromType(try self.ir.internType(.void), frame.ref.span(), 0), frame.ref.span(), 0);
        }
    }

    const CallTarget = struct { ref: Ref, container: ?Nominal = null, receiver: ?*Term = null, receiver_reference: ?*Term = null };

    fn callTarget(self: *Solver, frame: *Frame, node: Ast.Node.Index, depth: usize) Ir.BuildError!?CallTarget {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        if (ast.nodes.items(.tag)[node] == .identifier) {
            const name = ast.tokenSlice(ast.firstToken(node));
            var i = frame.locals.items.len;
            while (i != 0) {
                i -= 1;
                const local = frame.locals.items[i];
                if (std.mem.eql(u8, local.name, name)) return if (local.template) |ref| .{ .ref = ref, .container = frame.container } else null;
            }
            const decl = if (frame.ref.local == null) module.getDeclaration(frame.ref.id) else null;
            const scope = if (frame.ref.local) |local| local.container else decl.?.container;
            const concrete = if (frame.ref.local) |local| local.concrete_type else decl.?.concrete_type;
            if (scope) |container| if (module.lookupConcreteMethod(container, concrete, name)) |id| {
                if (ast.declFunction(module.getDeclaration(id).?.node) == null) return null;
                return .{ .ref = .{ .module = module, .id = id }, .container = frame.container };
            };
        }
        if (ast.nodes.items(.tag)[node] == .field_access and (lexicalRoot(frame, node) or containerTypeRoot(frame, node))) return null;
        if (targetWith(module, node, false)) |ref| return .{ .ref = ref };
        if (ast.nodes.items(.tag)[node] == .field_access) {
            const data = ast.nodes.items(.data)[node];
            if (ast.fullCall(data.lhs)) |base_call| {
                if (TypeResolver.genericReference(module, base_call.ast.fn_expr) == null and !std.mem.eql(u8, ast.tokenSlice(ast.firstToken(base_call.ast.fn_expr)), "@This")) return null;
                const base = root(try self.typeNode(frame, data.lhs, depth + 1));
                if (base.value == .nominal) {
                    const nominal = base.value.nominal;
                    const id = nominal.module.lookupMethod(nominal.id, ast.tokenSlice(data.rhs)) orelse return null;
                    const method = nominal.module.getDeclaration(id).?;
                    if (nominal.module.source.ast.declFunction(method.node) == null or (nominal.module != module and !method.public)) return null;
                    return .{ .ref = .{ .module = nominal.module, .id = id }, .container = nominal };
                }
            }
        }
        return null;
    }

    fn instanceCallTarget(self: *Solver, frame: *Frame, node: Ast.Node.Index, depth: usize) Ir.BuildError!?CallTarget {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        if (ast.nodes.items(.tag)[node] != .field_access) return null;
        const data = ast.nodes.items(.data)[node];
        const name = ast.tokenSlice(data.rhs);
        if (Module.numericField(name)) return null;
        const source_receiver = root(try self.expression(frame, data.lhs, depth + 1));
        const implicit = source_receiver.value == .reference;
        const receiver = if (implicit) root(source_receiver.value.reference.child) else source_receiver;
        var container: ?Nominal = null;
        var owner: *Module = undefined;
        var identity: Module.DeclId = undefined;
        switch (receiver.value) {
            .nominal => |n| {
                container = n;
                owner = n.module;
                identity = n.id;
                const owner_ast = &owner.source.ast;
                for (owner_ast.fullStruct(owner_ast.decl(owner.getDeclaration(identity).?.node).ast.init_node).?) |member| {
                    if (owner_ast.nodes.items(.tag)[member] == .container_field and std.mem.eql(u8, owner_ast.tokenSlice(owner_ast.firstToken(member)), name)) return null;
                }
            },
            .known => |ty| {
                const nominal = self.ir.getType(ty).?;
                const source = switch (nominal) {
                    .record => |r| blk: {
                        if (r.anonymous != .none) return null;
                        for (r.fields) |field_value| if (std.mem.eql(u8, field_value.name, name)) return null;
                        break :blk r.source;
                    },
                    .enumeration => |e| e.source,
                    else => return null,
                };
                owner = if (module.compilation) |comp| comp.getModule(source).? else module;
                identity = @fromBackingInt(@intCast(if (nominal == .record) nominal.record.identity else nominal.enumeration.identity));
            },
            else => return null,
        }
        const id = owner.lookupMethod(identity, name) orelse return null;
        const decl = owner.getDeclaration(id).?;
        if (owner.source.ast.declFunction(decl.node) == null or (owner != module and !decl.public)) return null;
        if (implicit and (ast.nodes.items(.tag)[data.lhs] != .identifier or globalReference(frame, data.lhs) != null)) {
            try self.fail(.unsupported_borrow, module.tokenSpan(ast.firstToken(data.lhs)), null);
            return null;
        }
        return .{ .ref = .{ .module = owner, .id = id }, .container = container, .receiver = receiver, .receiver_reference = if (implicit) source_receiver else null };
    }

    fn closureReference(self: *Solver, frame: *Frame, proto: Ast.Node.Index, body_node: Ast.Node.Index) Ir.BuildError!Ref {
        if (self.querying) {
            const names = try self.allocator.alloc(BodyChecker.LexicalName, frame.locals.items.len);
            for (frame.locals.items, names) |binding, *name| name.* = .{ .name = binding.name, .span = binding.term.span };
            if (!try BodyChecker.validateClosureParameterNames(frame.ref.module, proto, names)) self.failed = true;
        }
        const local = try self.allocator.create(LocalTemplate);
        const declaration = if (frame.ref.local == null) frame.ref.module.getDeclaration(frame.ref.id) else null;
        local.* = .{
            .proto = proto,
            .body = body_node,
            .outer_variables = frame.variables,
            .lexical_locals = try self.allocator.dupe(Local, frame.locals.items),
            .container = if (frame.ref.local) |outer| outer.container else declaration.?.container,
            .concrete_type = if (frame.ref.local) |outer| outer.concrete_type else declaration.?.concrete_type,
        };
        return .{ .module = frame.ref.module, .local = local };
    }

    fn closure(self: *Solver, frame: *Frame, proto_node: Ast.Node.Index, body_node: Ast.Node.Index, depth: usize) Ir.BuildError!*Term {
        const span = frame.ref.module.tokenSpan(frame.ref.module.source.ast.firstToken(proto_node));
        const ref = try self.closureReference(frame, proto_node, body_node);
        const instance = (try self.signature(ref, frame.container, depth + 1)) orelse return self.term(.unknown, span);
        try self.deferBody(instance.frame, depth + 1);
        return self.term(.{ .function = instance.function }, span);
    }

    fn enumTag(self: *Solver, value: *Term, name: []const u8, span: Module.Span) Ir.BuildError!bool {
        const base = root(value);
        if (base.value != .known or self.ir.getType(base.value.known).? != .enumeration) return false;
        for (self.ir.getType(base.value.known).?.enumeration.tags) |tag| if (std.mem.eql(u8, tag.name, name)) return true;
        try self.fail(.unknown_field, span, null);
        return true;
    }

    fn field(self: *Solver, frame: *Frame, node: Ast.Node.Index, depth: usize) Ir.BuildError!*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const data = ast.nodes.items(.data)[node];
        const name = ast.tokenSlice(data.rhs);
        const span = module.tokenSpan(if (Module.numericField(name)) data.rhs else ast.firstToken(node));
        if (self.querying) {
            var type_qualifier = false;
            if (ast.nodes.items(.tag)[data.lhs] == .identifier) {
                const qualifier_name = ast.tokenSlice(ast.firstToken(data.lhs));
                if (module.lookup(qualifier_name)) |id| type_qualifier = module.getDeclaration(id).?.is_type_alias;
                for (frame.locals.items) |local| if (std.mem.eql(u8, local.name, qualifier_name)) {
                    type_qualifier = false;
                };
            } else if (module.compilation) |comp| {
                if (!lexicalRoot(frame, data.lhs) and !containerTypeRoot(frame, data.lhs)) {
                    if (comp.reference(module, data.lhs)) |ref| type_qualifier = comp.getModule(ref.source).?.getDeclaration(ref.local).?.is_type_alias;
                }
            }
            if (type_qualifier) {
                const qualifier = try self.typeNode(frame, data.lhs, depth + 1);
                if (try self.enumTag(qualifier, name, span)) return qualifier;
            }
        }
        if (self.querying and module.compilation != null) {
            var lexical = false;
            var base_node = data.lhs;
            while (ast.nodes.items(.tag)[base_node] == .field_access) base_node = ast.nodes.items(.data)[base_node].lhs;
            if (ast.nodes.items(.tag)[base_node] == .identifier) {
                const base_name = ast.tokenSlice(ast.firstToken(base_node));
                for (frame.locals.items) |local| if (std.mem.eql(u8, local.name, base_name)) {
                    lexical = true;
                };
            }
            if (!lexical and module.compilation.?.reference(module, node) != null) {
                if (try TypeResolver.queryValue(module, self.ir, node)) |ty| return self.fromType(ty, span, depth);
                self.failed = true;
                return self.term(.unknown, span);
            }
        }
        const base = root(try self.expression(frame, data.lhs, depth + 1));
        if (self.tagged(base)) {
            if (self.querying) try self.fail(.unsupported_body_expression, span, null);
            self.unsupported = self.unsupported orelse span;
            return self.term(.unknown, span);
        }
        return self.fieldType(base, name, span, depth);
    }

    fn fieldType(self: *Solver, base_value: *Term, name: []const u8, span: Module.Span, depth: usize) Ir.BuildError!*Term {
        const source = root(base_value);
        const base = if (source.value == .reference) root(source.value.reference.child) else source;
        if (source.value == .reference and self.tagged(base)) {
            if (self.querying) try self.fail(.unsupported_body_expression, span, null);
            self.unsupported = self.unsupported orelse span;
            return self.term(.unknown, span);
        }
        if (base.value == .unknown) {
            const result = try self.term(.unknown, span);
            try self.projections.append(self.allocator, .{ .base = base, .result = result, .name = name, .span = span });
            return result;
        }
        if (base.value == .never) return base;
        const numeric = Module.numericField(name);
        if (base.value == .structural) {
            const s = base.value.structural;
            if (numeric and s.positional) {
                if (Module.positionalIndex(name, s.fields.len)) |index| return s.fields[index];
            } else if (!numeric and !s.positional) {
                for (s.names, s.fields) |field_name, member| if (std.mem.eql(u8, field_name, name)) return member;
            }
        }
        if (base.value == .nominal and !numeric) {
            const nominal = base.value.nominal;
            const owner_ast = &nominal.module.source.ast;
            const decl = nominal.module.getDeclaration(nominal.id).?;
            for (owner_ast.fullStruct(owner_ast.decl(decl.node).ast.init_node).?) |member| {
                if (owner_ast.nodes.items(.tag)[member] != .container_field or !std.mem.eql(u8, owner_ast.tokenSlice(owner_ast.firstToken(member)), name)) continue;
                const type_node = owner_ast.nodes.items(.data)[member].lhs;
                if (type_node == 0) return self.fromType(try self.ir.internType(.void), span, 0);
                var field_frame: Frame = .{ .ref = .{ .module = nominal.module, .id = nominal.id }, .variables = &.{}, .container = nominal, .result = undefined };
                return self.typeNode(&field_frame, type_node, depth + 1);
            }
        }
        if (base.value == .known) {
            const ty = self.ir.getType(base.value.known).?;
            if (ty == .record) {
                if (Module.recordFieldIndex(ty.record, name)) |index| return self.fromType(ty.record.fields[index].ty, span, 0);
            }
        }

        if (self.querying or numeric) try self.fail(.unknown_field, span, null);
        self.unsupported = self.unsupported orelse span;
        return self.term(.unknown, span);
    }

    fn rangeSource(self: *Solver, frame: *Frame, node: Ast.Node.Index, depth: usize) Ir.BuildError!*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const data = ast.nodes.items(.data)[node];
        const span = module.tokenSpan(ast.firstToken(node));
        const element = try self.term(.unknown, span);
        // Share executable literal decoding, including grouped bounds. This
        // fallback precedes endpoint defaults but yields to exact constraints.
        if (try BodyChecker.rangeLiteralDefault(module, self.ir, node)) |ty|
            try self.defaults.append(self.allocator, .{ .term = element, .ty = ty });
        const start = try self.expression(frame, data.lhs, depth + 1);
        if (root(start).value == .never) return start;
        try self.unify(element, start, span, 0);
        if (data.rhs != 0) {
            const end = try self.expression(frame, data.rhs, depth + 1);
            if (root(end).value == .never) return end;
            try self.unify(element, end, span, 0);
        }
        return self.term(.{ .range = element }, span);
    }

    fn iterationElement(self: *Solver, value: *Term, span: Module.Span) Ir.BuildError!*Term {
        return switch (root(value).value) {
            .array => |array| array.child,
            .array_view => |child| child,
            .range => |element| element,
            .known => |ty| if (self.ir.getType(ty).? == .string)
                self.fromType(try self.ir.internType(.rune), span, 0)
            else
                self.term(.unknown, span),
            .unknown => element: {
                const element = try self.term(.unknown, span);
                try self.projections.append(self.allocator, .{ .base = value, .result = element, .name = null, .span = span, .iteration = true });
                break :element element;
            },
            else => self.term(.unknown, span),
        };
    }

    fn iterationExpression(self: *Solver, frame: *Frame, node: Ast.Node.Index, expected: ?*Term, depth: usize) Ir.BuildError!*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const span = module.tokenSpan(ast.firstToken(node));
        const loop = ast.fullRange(node).?;
        const sources = ast.iterationSources(node);
        const bindings = ast.iterationBindings(node);
        const values = try self.allocator.alloc(*Term, sources.len);
        // Sources execute in the enclosing lexical and control scopes. In
        // particular, a terminal prefix must not constrain later sources.
        for (sources, values) |source, *value| {
            value.* = if (ast.nodes.items(.tag)[source] == .range)
                try self.rangeSource(frame, source, depth + 1)
            else
                try self.expression(frame, source, depth + 1);
            if (root(value.*).value == .never) return value.*;
        }
        const scope = frame.locals.items.len;
        defer frame.locals.shrinkRetainingCapacity(scope);
        const unit = try self.fromType(try self.ir.internType(.void), span, 0);
        var context: Loop = .{ .result = expected orelse try self.term(.unknown, span), .allows_value = loop.else_expr != 0, .contextual = expected != null };
        if (!context.allows_value) try self.unify(context.result, unit, span, 0);
        const parent = frame.loop;
        frame.loop = &context;
        defer frame.loop = parent;
        for (bindings, values) |binding, value| {
            const by_ref = ast.nodes.items(.tag)[binding] == .ref_of;
            const capture = if (by_ref) ast.nodes.items(.data)[binding].rhs else binding;
            const element = try self.iterationElement(value, span);

            const token = ast.firstToken(capture);
            const name = ast.tokenSlice(token);
            if (!std.mem.eql(u8, name, "_")) try self.validateBindingName(frame, token, scope);
            const term_value = if (by_ref)
                try self.arrayReference(value, span)
            else
                element;
            if (!std.mem.eql(u8, name, "_")) try frame.locals.append(self.allocator, .{ .name = name, .term = term_value });
        }
        try self.unify(try self.expression(frame, loop.body, depth + 1), unit, span, 0);
        if (loop.continuation != 0)
            try self.unify(try self.expression(frame, loop.continuation, depth + 1), unit, span, 0);
        frame.locals.shrinkRetainingCapacity(scope);
        frame.loop = parent;
        if (loop.else_expr != 0) {
            const exhaustion = try self.expressionExpected(frame, loop.else_expr, expected, depth + 1);
            if (context.contextual) try self.unifyValue(context.result, exhaustion, span) else try self.unify(context.result, exhaustion, span, 0);
            if (root(exhaustion).value == .never and !context.has_break) return exhaustion;
        }
        return context.result;
    }

    fn loopExpression(self: *Solver, frame: *Frame, node: Ast.Node.Index, expected: ?*Term, depth: usize) Ir.BuildError!*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const span = module.tokenSpan(ast.firstToken(node));
        const loop = ast.fullLoop(node).?;
        const unit = try self.fromType(try self.ir.internType(.void), span, 0);
        var context: Loop = .{ .result = expected orelse try self.term(.unknown, span), .allows_value = loop.condition == 0 or loop.else_expr != 0, .contextual = expected != null };
        if (!context.allows_value) try self.unify(context.result, unit, span, 0);
        const parent = frame.loop;
        frame.loop = &context;
        defer frame.loop = parent;
        if (loop.condition != 0) {
            const condition = try self.expression(frame, loop.condition, depth + 1);
            if (root(condition).value == .never) return if (context.has_break) context.result else condition;
            try self.unify(condition, try self.fromType(try self.ir.internType(.boolean), span, 0), span, 0);
        }
        const body_value = try self.expression(frame, loop.body, depth + 1);
        try self.unify(body_value, unit, span, 0);
        if (loop.continuation != 0 and (root(body_value).value != .never or context.has_continue)) {
            try self.unify(try self.expression(frame, loop.continuation, depth + 1), unit, span, 0);
        }
        // Exhaustion belongs to the parent loop's control scope.
        frame.loop = parent;
        if (loop.else_expr != 0) {
            const exhaustion = try self.expressionExpected(frame, loop.else_expr, expected, depth + 1);
            if (context.contextual) try self.unifyValue(context.result, exhaustion, span) else try self.unify(context.result, exhaustion, span, 0);
            if (root(exhaustion).value == .never and !context.has_break) return exhaustion;
        } else if (loop.condition == 0 and !context.has_break) {
            return self.term(.never, span);
        } else if (!context.has_break) {
            try self.unify(context.result, unit, span, 0);
        }
        return context.result;
    }

    fn tagged(self: *Solver, value: *Term) bool {
        return switch (root(value).value) {
            .nominal => |n| n.module.source.ast.isUnion(n.module.source.ast.decl(n.module.getDeclaration(n.id).?.node).ast.init_node),
            .known => |ty| self.ir.getType(ty).? == .record and self.ir.getType(ty).?.record.tagged,
            else => false,
        };
    }

    fn constructorType(self: *Solver, frame: *Frame, base: Ast.Node.Index, expected: ?*Term, depth: usize) Ir.BuildError!?*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        if (ast.nodes.items(.tag)[base] == .enum_literal) return expected;
        if (ast.nodes.items(.tag)[base] != .field_access) return null;
        const qualifier = ast.nodes.items(.data)[base].lhs;
        if (lexicalRoot(frame, qualifier)) return null;
        if (ast.fullCall(qualifier)) |call| {
            if (lexicalRoot(frame, call.ast.fn_expr)) return null;
            if (TypeResolver.genericReference(module, call.ast.fn_expr) == null and !std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@This")) return null;
        } else {
            if (ast.nodes.items(.tag)[qualifier] == .identifier) {
                const name = ast.tokenSlice(ast.firstToken(qualifier));
                for (frame.locals.items) |local| if (std.mem.eql(u8, local.name, name)) return null;
            }
            if (module.compilation) |comp| {
                const ref = comp.reference(module, qualifier) orelse return null;
                if (!comp.getModule(ref.source).?.getDeclaration(ref.local).?.is_type_alias) return null;
            } else {
                if (ast.nodes.items(.tag)[qualifier] != .identifier) return null;
                const id = module.lookup(ast.tokenSlice(ast.firstToken(qualifier))) orelse return null;
                if (!module.getDeclaration(id).?.is_type_alias and !TypeResolver.isThisAlias(ast, module.getDeclaration(id).?.node)) return null;
            }
        }
        const ty = try self.typeNode(frame, qualifier, depth + 1);
        return if (self.tagged(ty)) ty else null;
    }

    fn unionConstructor(self: *Solver, frame: *Frame, node: Ast.Node.Index, ty: *Term, depth: usize) Ir.BuildError!*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const data = ast.nodes.items(.data)[node];
        const span = module.tokenSpan(ast.firstToken(node));
        if (!self.tagged(ty)) {
            self.unsupported = self.unsupported orelse span;
            return self.term(.unknown, span);
        }
        const base = data.lhs;
        const name = ast.tokenSlice(if (ast.nodes.items(.tag)[base] == .enum_literal) ast.nodes.items(.main_token)[base] else ast.nodes.items(.data)[base].rhs);
        const payload_type = try self.fieldType(ty, name, span, depth + 1);
        if (self.querying) {
            const payload = (try BodyChecker.unionOperand(module, node)) orelse {
                self.failed = true;
                return ty;
            };
            const enum_payload = ast.nodes.items(.tag)[node] == .container_decl_arg and payload != 0;
            try self.query_unions.append(self.allocator, .{ .payload_type = payload_type, .module = module, .node = node, .payload = payload, .enum_payload = enum_payload });
            if (payload != 0 and !enum_payload) {
                const value = try self.expressionExpected(frame, payload, payload_type, depth + 1);
                try self.unify(payload_type, value, span, 0);
            }
            return ty;
        }
        if (ast.nodes.items(.tag)[node] == .array_access or ast.nodes.items(.tag)[node] == .slice) {
            const operand = (try BodyChecker.unionOperand(module, node)) orelse {
                self.failed = true;
                return ty;
            };
            const payload = try self.expressionExpected(frame, operand, payload_type, depth + 1);
            if (root(payload).value == .never) return payload;
            try self.unify(payload_type, payload, span, 0);
        }
        // Container syntax has no executable payload: its lone `.tag` is an
        // enum literal. BodyChecker validates that literal and constructor arity.
        return ty;
    }

    fn borrowField(self: *Solver, source: *Term, name: []const u8, span: Module.Span, depth: usize) Ir.BuildError!*Term {
        const reference = root(source);
        if (reference.value == .unknown) {
            const result = try self.term(.unknown, span);
            try self.projections.append(self.allocator, .{ .base = source, .result = result, .name = name, .span = span, .borrow_field = true });
            return result;
        }
        if (reference.value != .reference) {
            try self.fail(.unsupported_borrow, span, null);
            return self.term(.unknown, span);
        }
        const child = root(reference.value.reference.child);
        // Unlike value projection, a borrow path never autodereferences or
        // selects a tagged payload. Its capability belongs to the whole owner.
        try self.query_places.append(self.allocator, .{ .operand = child, .kind = .borrow_record, .span = span });
        if (child.value == .reference or self.tagged(child)) {
            try self.fail(.unsupported_borrow, span, null);
            return self.term(.unknown, span);
        }
        return self.term(.{ .reference = .{ .child = try self.fieldType(child, name, span, depth + 1), .mutable = reference.value.reference.mutable } }, span);
    }

    fn borrowPlace(self: *Solver, frame: *Frame, node: Ast.Node.Index, depth: usize) Ir.BuildError!*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const span = module.tokenSpan(ast.firstToken(node));
        var fields: [Ir.max_record_depth]Ast.Node.Index = undefined;
        var len: usize = 0;
        var place = node;
        while (ast.nodes.items(.tag)[place] == .field_access) {
            if (len == fields.len) {
                try self.fail(.record_layout_limit, span, null);
                return self.term(.unknown, span);
            }
            fields[len] = place;
            len += 1;
            place = ast.nodes.items(.data)[place].lhs;
        }
        const indexed = ast.nodes.items(.tag)[place] == .array_access;
        const owner = if (indexed) ast.nodes.items(.data)[place].lhs else place;
        if (ast.nodes.items(.tag)[owner] != .identifier) {
            try self.fail(.unsupported_borrow, span, null);
            return self.term(.unknown, span);
        }
        const name = ast.tokenSlice(ast.firstToken(owner));
        var binding: ?Local = null;
        var i = frame.locals.items.len;
        while (i != 0) {
            i -= 1;
            if (std.mem.eql(u8, frame.locals.items[i].name, name)) {
                binding = frame.locals.items[i];
                break;
            }
        }
        if (binding == null or binding.?.global != null or binding.?.template != null) {
            try self.fail(.unsupported_borrow, span, null);
            return self.term(.unknown, span);
        }
        const source = binding.?.term;
        try self.query_places.append(self.allocator, .{ .operand = source, .kind = if (indexed) .borrow_array else .borrow_owner, .span = span });
        if (root(source).value == .reference) {
            try self.fail(.unsupported_borrow, span, null);
            return self.term(.unknown, span);
        }
        var reference = if (indexed) blk: {
            if (ast.hasTrailingComma(place)) {
                try self.fail(.unsupported_body_expression, span, null);
                return self.term(.unknown, span);
            }
            const value = try self.expression(frame, place, depth + 1);
            if (root(value).value == .never) return value;
            break :blk try self.arrayReference(source, span);
        } else try self.term(.{ .reference = .{ .child = source, .mutable = binding.?.mutable } }, span);
        while (len != 0) {
            len -= 1;
            reference = try self.borrowField(reference, ast.tokenSlice(ast.nodes.items(.data)[fields[len]].rhs), span, depth + 1);
        }
        return reference;
    }

    fn clearPlace(self: *Solver, frame: *Frame, node: Ast.Node.Index, depth: usize) Ir.BuildError!void {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const span = module.tokenSpan(ast.firstToken(node));
        const indexed = ast.nodes.items(.tag)[node] == .array_access;
        var base = if (indexed) ast.nodes.items(.data)[node].lhs else node;
        var fields: usize = 0;
        while (ast.nodes.items(.tag)[base] == .field_access) {
            if (fields == Ir.max_record_depth) return self.fail(.record_layout_limit, span, null);
            fields += 1;
            base = ast.nodes.items(.data)[base].lhs;
        }

        if (ast.nodes.items(.tag)[base] != .identifier and ast.nodes.items(.tag)[base] != .deref)
            return self.fail(.unsupported_assignment_target, span, null);
        try self.writablePlace(frame, node, true, depth + 1);
    }

    fn writablePlace(self: *Solver, frame: *Frame, node: Ast.Node.Index, content: bool, depth: usize) Ir.BuildError!void {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const span = module.tokenSpan(ast.firstToken(node));
        if (depth >= max_depth) return self.fail(.generic_function_limit, span, null);
        const data = ast.nodes.items(.data)[node];
        const referent = content and root(try self.expression(frame, node, depth + 1)).value == .array;
        if (referent) try self.writableArray(try self.expression(frame, node, depth + 1), span);
        if (globalReference(frame, node)) |ref| {
            const decl = ref.module.getDeclaration(ref.id).?;
            if (!referent and !ref.module.source.ast.decl(decl.node).ast.is_mutable) try self.fail(.immutable_assignment, span, decl.name_span);
            return;
        }
        switch (ast.nodes.items(.tag)[node]) {
            .identifier => {
                const name = ast.tokenSlice(ast.firstToken(node));
                var i = frame.locals.items.len;
                while (i != 0) {
                    i -= 1;
                    const local = frame.locals.items[i];
                    if (!std.mem.eql(u8, local.name, name)) continue;
                    if (!referent and !local.mutable) try self.fail(.immutable_assignment, span, null);
                    return;
                }
                try self.fail(.immutable_assignment, span, null);
            },
            .deref => {
                if (ast.nodes.items(.tag)[data.lhs] != .identifier) return self.fail(.unsupported_assignment_target, span, null);
                const reference = root(try self.expression(frame, data.lhs, depth + 1));
                if (!referent) {
                    if (reference.value == .reference and !reference.value.reference.mutable) return self.fail(.immutable_assignment, span, null);
                    try self.query_places.append(self.allocator, .{ .operand = reference, .kind = .mutable_reference, .span = span });
                }
            },
            .field_access, .array_access => {
                if (ast.nodes.items(.tag)[node] == .array_access and ast.hasTrailingComma(node))
                    return self.fail(.unsupported_body_expression, span, null);
                const base_tag = ast.nodes.items(.tag)[data.lhs];
                if (base_tag != .identifier and base_tag != .field_access and base_tag != .deref) return self.fail(.unsupported_assignment_target, span, null);
                if (ast.nodes.items(.tag)[node] == .array_access and base_tag == .field_access) {
                    var owner = data.lhs;
                    var fields: usize = 0;
                    while (ast.nodes.items(.tag)[owner] == .field_access) {
                        if (fields == Ir.max_record_depth) return self.fail(.record_layout_limit, span, null);
                        fields += 1;
                        const parent = ast.nodes.items(.data)[owner].lhs;
                        const source = root(try self.expression(frame, parent, depth + 1));
                        const implicit = source.value == .reference;
                        if (implicit and ast.nodes.items(.tag)[parent] != .identifier)
                            return self.fail(.unsupported_assignment_target, span, null);
                        const record = if (implicit) root(source.value.reference.child) else source;
                        try self.query_places.append(self.allocator, .{ .operand = record, .kind = .record, .span = span });
                        owner = parent;
                    }
                    // Object mutation uses the array capability; supported
                    // field places still require a named owner, not a temporary.
                    if (ast.nodes.items(.tag)[owner] == .deref) {
                        if (ast.nodes.items(.tag)[ast.nodes.items(.data)[owner].lhs] != .identifier)
                            return self.fail(.unsupported_assignment_target, span, null);
                    } else if (ast.nodes.items(.tag)[owner] != .identifier)
                        return self.fail(.unsupported_assignment_target, span, null);
                }
                const source = root(try self.expression(frame, data.lhs, depth + 1));
                const implicit = ast.nodes.items(.tag)[node] == .field_access and source.value == .reference;
                if (implicit and base_tag != .identifier) return self.fail(.unsupported_assignment_target, span, null);
                const base = if (implicit) root(source.value.reference.child) else source;
                if (base.value != .unknown) {
                    if (ast.nodes.items(.tag)[node] == .array_access and base.value != .array) return self.fail(.unsupported_assignment_target, span, null);
                    if (ast.nodes.items(.tag)[node] == .field_access and base.value != .structural and base.value != .nominal and !(base.value == .known and self.ir.getType(base.value.known).? == .record)) {
                        return self.fail(.unsupported_assignment_target, span, null);
                    }
                }
                try self.query_places.append(self.allocator, .{ .operand = base, .kind = if (ast.nodes.items(.tag)[node] == .field_access) .record else .array, .span = span });
                if (!referent and ast.nodes.items(.tag)[node] == .array_access) {
                    try self.writableArray(base, span);
                } else if (!referent) {
                    if (implicit) {
                        if (!source.value.reference.mutable) return self.fail(.immutable_assignment, span, null);
                        try self.query_places.append(self.allocator, .{ .operand = source, .kind = .mutable_reference, .span = span });
                    } else try self.writablePlace(frame, data.lhs, false, depth + 1);
                }
            },
            else => try self.fail(.unsupported_assignment_target, span, null),
        }
    }

    fn printExpression(self: *Solver, frame: *Frame, node: Ast.Node.Index, depth: usize) Ir.BuildError!*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const tag = ast.nodes.items(.tag)[node];
        var type_syntax = (tag == .range and ast.nodes.items(.data)[node].lhs == 0) or tag == .array_type or tag == .array_view_type or tag == .fn_proto or tag == .fn_proto_one or tag == .type_variable;
        if (tag == .identifier) {
            const name = ast.tokenSlice(ast.firstToken(node));
            type_syntax = primitives.isPrimitive(name);
            if (module.lookup(name)) |id| type_syntax = module.getDeclaration(id).?.is_type_alias;
            for (frame.locals.items) |local| if (std.mem.eql(u8, local.name, name)) {
                type_syntax = false;
            };
        } else if (tag == .field_access) {
            if (module.compilation) |comp| if (comp.reference(module, node)) |ref| {
                type_syntax = comp.getModule(ref.source).?.getDeclaration(ref.local).?.is_type_alias;
            };
        } else if (ast.fullCall(node)) |call| {
            const name = ast.tokenSlice(ast.firstToken(call.ast.fn_expr));
            type_syntax = std.mem.eql(u8, name, "@TypeOf") or std.mem.eql(u8, name, "@This") or TypeResolver.genericReference(module, call.ast.fn_expr) != null;
        }
        if (type_syntax) {
            _ = try self.typeNode(frame, node, depth + 1);
            return self.fromType(try self.ir.internType(.string), module.tokenSpan(ast.firstToken(node)), 0);
        }
        return self.expression(frame, node, depth);
    }

    fn equalityShorthand(ast: *const Ast, node: Ast.Node.Index) bool {
        return equalityShorthandResult(ast, node, 0);
    }

    fn equalityShorthandResult(ast: *const Ast, node: Ast.Node.Index, depth: usize) bool {
        if (node == 0 or depth >= max_depth) return false;
        const data = ast.nodes.items(.data)[node];
        return switch (ast.nodes.items(.tag)[node]) {
            .struct_init => ast.fullStructInit(node).?.type_node == 0,
            .enum_literal => true,
            .container_decl_arg, .array_access => ast.nodes.items(.tag)[data.lhs] == .enum_literal,
            .block, .block_two, .block_newline, .block_two_newline => blk: {
                var buffer: [2]Ast.Node.Index = undefined;
                const statements = ast.fullBlock(&buffer, node).?.ast.statements;
                break :blk statements.len != 0 and equalityShorthandResult(ast, statements[statements.len - 1], depth + 1);
            },
            .@"if", .if_else => blk: {
                const branch = ast.fullIf(node).?.ast;
                break :blk equalityShorthandResult(ast, branch.then_expr, depth + 1) or equalityShorthandResult(ast, branch.else_expr, depth + 1);
            },
            .match => blk: {
                for (ast.fullMatch(node).?.ast.cases) |case| {
                    if (equalityShorthandResult(ast, ast.fullMatchCase(case).?.ast.target_expr, depth + 1)) break :blk true;
                }
                break :blk false;
            },
            else => false,
        };
    }

    fn needsOperandContext(ast: *const Ast, node: Ast.Node.Index) bool {
        return switch (ast.nodes.items(.tag)[node]) {
            .enum_literal => true,
            .struct_init => ast.fullStructInit(node).?.type_node == 0,
            .array_access, .slice, .container_decl_arg => needsOperandContext(ast, ast.nodes.items(.data)[node].lhs),
            .array_init, .array_init_comma => blk: {
                const data = ast.nodes.items(.data)[node];
                for (ast.extra_data[data.lhs..data.rhs]) |item| if (needsOperandContext(ast, item)) break :blk true;
                break :blk false;
            },
            .array_init_two, .array_init_two_comma => blk: {
                const data = ast.nodes.items(.data)[node];
                break :blk (data.lhs != 0 and needsOperandContext(ast, data.lhs)) or (data.rhs != 0 and needsOperandContext(ast, data.rhs));
            },
            else => false,
        };
    }

    fn expression(self: *Solver, frame: *Frame, node: Ast.Node.Index, depth: usize) Ir.BuildError!*Term {
        return self.expressionExpected(frame, node, null, depth);
    }

    fn expressionExpected(self: *Solver, frame: *Frame, node: Ast.Node.Index, expected: ?*Term, depth: usize) Ir.BuildError!*Term {
        const module = frame.ref.module;
        const ast = &module.source.ast;
        const span = module.tokenSpan(ast.firstToken(node));
        if (depth >= max_depth) try self.fail(.generic_function_limit, self.call_span, span);
        if (self.failed) return self.term(.unknown, span);
        const data = ast.nodes.items(.data)[node];
        if (globalReference(frame, node)) |ref| {
            const decl = ref.module.getDeclaration(ref.id).?;
            const data_value = ref.module.source.ast.decl(decl.node).ast.is_mutable or ref.module.source.ast.declFunction(decl.node) == null;
            if (data_value and !decl.is_type_alias and !decl.is_generic and !decl.is_namespace and !decl.is_generic_function and !decl.is_test) {
                if (self.establishedType(ref)) |ty| return self.fromType(ty, span, depth + 1);
            }
        }
        if (self.querying and ast.nodes.items(.tag)[node] == .identifier) {
            const name = ast.tokenSlice(ast.firstToken(node));
            var i = frame.locals.items.len;
            while (i != 0) {
                i -= 1;
                const local = frame.locals.items[i];
                if (!std.mem.eql(u8, local.name, name)) continue;
                if (local.template != null) {
                    if (expected) |context| if (root(context).value == .function) break;
                    try self.fail(.not_a_value, span, null);
                    return self.term(.unknown, span);
                }
                return local.term;
            }
            if (module.lookup(name)) |id| {
                const declaration = module.getDeclaration(id).?;
                const callback_context = if (expected) |context| root(context).value == .function else false;
                if ((declaration.is_generic_function and !callback_context) or declaration.is_type_alias or declaration.is_namespace or declaration.is_generic) {
                    try self.fail(.not_a_value, span, null);
                    return self.term(.unknown, span);
                }
            }
        }
        if (try self.callTarget(frame, node, depth + 1)) |candidate| {
            if (candidate.ref.local != null or candidate.ref.module.getDeclaration(candidate.ref.id).?.is_generic_function or
                candidate.ref.module.source.ast.fullFnProto(candidate.ref.function().proto_node).?.ast.infer_result)
            {
                const instance = (try self.signature(candidate.ref, candidate.container, depth + 1)) orelse return self.term(.unknown, span);
                const signature_term = try self.term(.{ .function = instance.function }, span);
                if (self.querying and expected != null) try self.unify(signature_term, expected.?, span, 0);
                if (!self.querying or TypeResolver.hasInferredSignature(&candidate.ref.module.source.ast, candidate.ref.function().proto_node)) try self.deferBody(instance.frame, depth + 1);
                return signature_term;
            }
        }
        switch (ast.nodes.items(.tag)[node]) {
            .identifier, .container_field => {
                const name = ast.tokenSlice(ast.nodes.items(.main_token)[node]);
                var i = frame.locals.items.len;
                while (i != 0) {
                    i -= 1;
                    if (std.mem.eql(u8, frame.locals.items[i].name, name)) return frame.locals.items[i].term;
                }
                if (std.mem.eql(u8, name, "true") or std.mem.eql(u8, name, "false")) return self.fromType(try self.ir.internType(.boolean), span, 0);
                if (self.querying) {
                    if (try TypeResolver.queryValue(module, self.ir, node)) |ty| return self.fromType(ty, span, 0);
                    self.failed = true;
                    return self.term(.unknown, span);
                }
                if (module.lookup(name)) |id| {
                    const decl = module.getDeclaration(id).?;
                    if (!decl.is_generic_function and !decl.is_type_alias) {
                        const full = ast.decl(decl.node).ast;
                        if (full.type_node != 0) {
                            var global_frame = frame.*;
                            global_frame.ref = .{ .module = module, .id = id };
                            return self.typeNode(&global_frame, full.type_node, depth + 1);
                        }
                        if (self.analysis) |analysis| {
                            const index = analysis.entryIndex(module, id);
                            if (index < analysis.entries.len) {
                                const entry = analysis.entries[index];
                                if (entry.status == .constant_checked or entry.status == .global_checked) if (entry.type_id) |ty| return self.fromType(ty, span, 0);
                            }
                        }
                        const index = if (module.compilation) |comp|
                            @backingInt(comp.declaration_ids.get(.{ .source = module.source.id, .local = id }) orelse return self.term(.unknown, span))
                        else
                            @backingInt(id);
                        if (index < self.types.len) if (self.types[index]) |ty| return self.fromType(ty, span, 0);
                    }
                }
            },
            .enum_literal => {
                if (expected) |context| {
                    const name = ast.tokenSlice(ast.nodes.items(.main_token)[node]);
                    if (try self.enumTag(context, name, span)) return context;
                    if (self.tagged(context)) {
                        const payload = root(try self.fieldType(context, name, span, depth + 1));
                        if (payload.value != .known or self.ir.getType(payload.value.known).? != .void) try self.fail(.invalid_union_constructor, span, null);
                        return context;
                    }
                }
                try self.fail(.enum_needs_type, span, null);
                return self.term(.unknown, span);
            },
            .string_literal => {
                if (self.querying) {
                    try self.query_strings.append(self.allocator, .{ .module = module, .node = node });
                    for (ast.extra_data[data.lhs..data.rhs]) |embedded| {
                        if (embedded == 0) continue; // The shared syntax validator diagnoses malformed placeholders.
                        const value = try self.printExpression(frame, embedded, depth + 1);
                        try self.query_printables.append(self.allocator, .{ .operand = value, .module = module, .node = embedded });
                    }
                }
                return self.fromType(try self.ir.internType(.string), span, 0);
            },
            .char_literal => {
                const value = try self.fromType(try self.ir.internType(.rune), span, 0);
                if (self.querying) try self.query_literals.append(self.allocator, .{ .operand = value, .module = module, .node = node });
                return value;
            },
            .number_literal => {
                const value = try self.term(.unknown, span);
                if (self.querying) try self.query_literals.append(self.allocator, .{ .operand = value, .module = module, .node = node });
                switch (std.zig.parseNumberLiteral(ast.tokenSlice(ast.firstToken(node)))) {
                    .int, .big_int => try self.defaults.append(self.allocator, .{ .term = value, .ty = try BodyChecker.defaultIntegerType(self.ir) }),
                    .float => try self.defaults.append(self.allocator, .{ .term = value, .ty = try BodyChecker.defaultFloatType(self.ir) }),
                    else => {},
                }
                return value;
            },
            .ref_of => {
                return self.borrowPlace(frame, data.rhs, depth + 1);
            },
            .deref => {
                const operand = root(try self.expression(frame, data.lhs, depth + 1));
                if (operand.value == .reference) return operand.value.reference.child;
                if (self.querying and operand.value != .unknown) try self.fail(.unsupported_borrow, span, null);
                const result = try self.term(.unknown, span);
                if (operand.value == .unknown) try self.projections.append(self.allocator, .{ .base = operand, .result = result, .name = null, .span = span });
                return result;
            },
            .field_access => return self.field(frame, node, depth + 1),
            .bool_not, .bool_and, .bool_or => {
                const boolean = try self.fromType(try self.ir.internType(.boolean), span, 0);
                const unary = ast.nodes.items(.tag)[node] == .bool_not;
                if (!unary) {
                    const lhs = try self.expression(frame, data.lhs, depth + 1);
                    if (root(lhs).value == .never) return lhs;
                    try self.unify(boolean, lhs, span, 0);
                }
                const rhs = try self.expression(frame, data.rhs, depth + 1);
                if (unary and root(rhs).value == .never) return rhs;
                try self.unify(boolean, rhs, span, 0);
                // A short-circuit's other path remains live even if its RHS exits.
                return boolean;
            },
            .assign, .assign_add, .assign_sub, .assign_mul, .assign_div, .assign_mod => {
                const lhs = try self.expression(frame, data.lhs, depth + 1);
                if (root(lhs).value == .never) return lhs;
                if (self.querying or root(lhs).value == .array or ast.nodes.items(.tag)[data.lhs] == .array_access or ast.nodes.items(.tag)[data.lhs] == .deref) {
                    try self.writablePlace(frame, data.lhs, ast.nodes.items(.tag)[node] == .assign_add, depth + 1);
                }
                if (self.querying) try self.query_assignments.append(self.allocator, .{ .operand = lhs, .module = module, .node = node });
                const rhs = try self.expressionExpected(frame, data.rhs, if (ast.nodes.items(.tag)[node] == .assign and root(lhs).value == .array) lhs else null, depth + 1);
                if (root(rhs).value == .never) return rhs;
                if (ast.nodes.items(.tag)[node] == .assign) {
                    if (root(lhs).value == .array)
                        try self.unifyValue(lhs, rhs, span)
                    else
                        try self.unifyArgument(lhs, rhs, span);
                } else {
                    try self.operations.append(self.allocator, .{ .tag = ast.nodes.items(.tag)[node], .lhs = lhs, .rhs = rhs, .result = lhs, .span = span, .module = module, .node = node });
                }
                return self.fromType(try self.ir.internType(.void), span, 0);
            },
            .negation, .bit_not => {
                const numbers = self.query_literals.items.len;
                const context = self.nominalOperatorContext(ast.nodes.items(.tag)[node], expected);
                const operand = try self.expressionExpected(frame, data.rhs, context, depth + 1);
                var literal_node = data.rhs;
                var buffer: [2]Ast.Node.Index = undefined;
                while (ast.fullBlock(&buffer, literal_node)) |block| {
                    if (ast.firstToken(literal_node) != block.ast.lbrace or block.ast.statements.len != 1) break;
                    literal_node = block.ast.statements[0];
                }
                if (self.querying and ast.nodes.items(.tag)[node] == .negation and ast.nodes.items(.tag)[literal_node] == .number_literal and self.query_literals.items.len == numbers + 1) self.query_literals.items[numbers].node = node;
                if (root(operand).value == .never) return operand;
                const result = try self.term(.unknown, span);
                try self.operations.append(self.allocator, .{ .tag = ast.nodes.items(.tag)[node], .lhs = operand, .rhs = null, .result = result, .span = span, .module = module, .node = node });
                return result;
            },
            .add, .sub, .mul, .div, .mod, .bit_and, .bit_or, .bit_xor, .equal_equal, .bang_equal, .less_than, .greater_than, .less_or_equal, .greater_or_equal => {
                const equality = operatorHook(ast.nodes.items(.tag)[node]) == .equal;
                const lhs_context = needsOperandContext(ast, data.lhs) or (equality and equalityShorthand(ast, data.lhs));
                const rhs_context = needsOperandContext(ast, data.rhs) or (equality and equalityShorthand(ast, data.rhs));
                const reverse = lhs_context and !rhs_context;
                const context = self.nominalOperatorContext(ast.nodes.items(.tag)[node], expected);
                const first = try self.expressionExpected(frame, if (reverse) data.rhs else data.lhs, context, depth + 1);
                if (root(first).value == .never) return first;
                _ = try self.resolveOperations();
                const second_node = if (reverse) data.lhs else data.rhs;
                // Equality shorthand retains the known operand's structural
                // context, independently of unrelated mixed hooks.
                const equality_context = operatorHook(ast.nodes.items(.tag)[node]) == .equal and equalityShorthand(ast, second_node);
                const param_context = if (equality_context) first else try self.operatorParameter(module, ast.nodes.items(.tag)[node], first, !reverse);
                const second = try self.expressionExpected(frame, second_node, param_context orelse if (needsOperandContext(ast, second_node) and !self.nominalOperand(first)) first else null, depth + 1);
                if (root(second).value == .never) return second;
                if (param_context) |param| if (root(second).value == .unknown) try self.unify(second, param, span, 0);
                const lhs = if (reverse) second else first;
                const rhs = if (reverse) first else second;
                const result = if (operatorHook(ast.nodes.items(.tag)[node]).?.returnsBool())
                    try self.fromType(try self.ir.internType(.boolean), span, 0)
                else if (ast.nodes.items(.tag)[node] == .add and (root(lhs).value == .array or root(rhs).value == .array))
                    try self.term(.{ .array = .{ .child = if (root(lhs).value == .array) root(lhs).value.array.child else root(rhs).value.array.child, .mutable = expected != null and root(expected.?).value == .array and root(expected.?).value.array.mutable } }, span)
                else
                    try self.term(.unknown, span);
                try self.operations.append(self.allocator, .{ .tag = ast.nodes.items(.tag)[node], .lhs = lhs, .rhs = rhs, .result = result, .span = span, .module = module, .node = node });
                return result;
            },
            .in => {
                const reverse = needsOperandContext(ast, data.lhs);
                const element = try self.term(.unknown, span);
                const array = try self.term(.{ .array = .{ .child = element } }, span);
                if (reverse) {
                    const rhs = try self.expressionExpected(frame, data.rhs, array, depth + 1);
                    if (root(rhs).value == .never) return rhs;
                    if (root(rhs).value == .array) {
                        try self.unify(element, root(rhs).value.array.child, span, 0);
                    } else try self.unify(array, rhs, span, 0);
                }
                const lhs = try self.expressionExpected(frame, data.lhs, element, depth + 1);
                if (root(lhs).value == .never) return lhs;
                try self.unify(element, lhs, span, 0);
                if (!reverse) {
                    const rhs = try self.expressionExpected(frame, data.rhs, array, depth + 1);
                    if (root(rhs).value == .never) return rhs;
                    if (root(rhs).value == .array) {
                        try self.unify(element, root(rhs).value.array.child, span, 0);
                    } else try self.unify(array, rhs, span, 0);
                }
                if (self.querying) try self.query_operations.append(self.allocator, .{ .tag = .in, .operand = element, .span = span, .module = module, .node = node });
                return self.fromType(try self.ir.internType(.boolean), span, 0);
            },
            .array_access => {
                if (try self.constructorType(frame, data.lhs, expected, depth + 1)) |ty|
                    return self.unionConstructor(frame, node, ty, depth + 1);
                if (ast.hasTrailingComma(node)) {
                    try self.fail(.unsupported_body_expression, span, null);
                    return self.term(.unknown, span);
                }
                // Context-free union syntax is still not ordinary indexing.
                if (ast.nodes.items(.tag)[data.lhs] == .enum_literal) {
                    self.unsupported = self.unsupported orelse span;
                    return self.term(.unknown, span);
                }
                const base = try self.expression(frame, data.lhs, depth + 1);
                const known = root(base);
                if (known.value == .never) return base;
                const index = try self.expression(frame, data.rhs, depth + 1);
                if (root(index).value == .never) return index;
                try self.unify(index, try self.fromType(try self.ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } }), span, 0), span, 0);
                if (known.value == .known and self.ir.getType(known.value.known).? == .string) return self.fromType(try self.ir.internType(.rune), span, 0);
                if (known.value == .array_view) return known.value.array_view;
                const element = try self.term(.unknown, span);
                // Indexing an unresolved slice cannot choose array over string.
                // Keep ordinary indexing's array inference for other operands.
                if (known.value == .unknown) for (self.slices.items) |slice| {
                    if (root(slice.result) == known) {
                        try self.projections.append(self.allocator, .{ .base = base, .result = element, .name = null, .span = span, .indexing = true });
                        return element;
                    }
                };
                try self.unify(base, try self.term(.{ .array = .{ .child = element, .mutable = known.value == .array and known.value.array.mutable } }, span), span, 0);
                return element;
            },
            .slice => {
                if (try self.constructorType(frame, data.lhs, expected, depth + 1)) |ty|
                    return self.unionConstructor(frame, node, ty, depth + 1);
                if (ast.hasTrailingComma(node)) {
                    try self.fail(.unsupported_body_expression, span, null);
                    return self.term(.unknown, span);
                }
                if (ast.nodes.items(.tag)[data.lhs] == .enum_literal) {
                    self.unsupported = self.unsupported orelse span;
                    return self.term(.unknown, span);
                }
                const slice = ast.slice(node).ast;
                const context = if (expected) |want| blk: {
                    const value = root(want).value;
                    break :blk if (value == .known and self.ir.getType(value.known).? == .string) want else null;
                } else null;
                const base = try self.expressionExpected(frame, slice.sliced, context, depth + 1);
                if (root(base).value == .never) return base;
                if (context) |want| if (root(base).value == .unknown) try self.unify(base, want, span, 0);
                const base_span = module.tokenSpan(ast.firstToken(slice.sliced));
                const kind = root(base).value;
                if (kind != .unknown and kind != .array and kind != .array_view and !(kind == .known and self.ir.getType(kind.known).? == .string)) {
                    try self.fail(.string_slice_requires_string, base_span, null);
                    return base;
                }
                // An unresolved slice cannot choose array over string, and an
                // array slice has a distinct nonowning result type.
                const result = switch (kind) {
                    .array => |array| try self.term(.{ .array_view = array.child }, span),
                    .unknown => try self.term(.unknown, span),
                    else => base,
                };
                if (kind == .unknown) try self.slices.append(self.allocator, .{ .base = base, .result = result, .span = base_span });
                const index = try self.fromType(try BodyChecker.defaultIntegerType(self.ir), span, 0);
                for ([_]Ast.Node.Index{ slice.start, slice.end }) |bound| if (bound != 0) {
                    const value = try self.expressionExpected(frame, bound, index, depth + 1);
                    if (root(value).value == .never) return value;
                    try self.unify(index, value, span, 0);
                };
                return result;
            },
            .container_decl_arg => {
                if (try self.constructorType(frame, data.lhs, expected, depth + 1)) |ty|
                    return self.unionConstructor(frame, node, ty, depth + 1);
                try self.fail(.unsupported_body_expression, span, null);
                return self.term(.unknown, span);
            },
            .struct_init => {
                const init = ast.fullStructInit(node).?;
                const context = if (init.type_node != 0) try self.typeNode(frame, init.type_node, depth + 1) else expected;
                const shape = if (context) |value| if (root(value).value == .structural) root(value).value.structural else null else null;
                var named = if (shape) |s| !s.positional else if (context) |value| switch (root(value).value) {
                    .nominal => true,
                    .known => |ty| self.ir.getType(ty).? == .record and self.ir.getType(ty).?.record.anonymous != .positional,
                    else => false,
                } else false;
                for (init.fields) |member| if (ast.nodes.items(.tag)[member] == .container_field) {
                    named = true;
                };
                const positional = !named;
                if (context == null or root(context.?).value == .unknown or root(context.?).value == .structural) {
                    const count = if (shape) |s| s.fields.len else init.fields.len;
                    const names = if (shape) |s| try self.allocator.dupe([]const u8, s.names) else try self.allocator.alloc([]const u8, count);
                    const fields = try self.allocator.alloc(*Term, count);
                    const seen = try self.allocator.alloc(bool, count);
                    @memset(seen, false);
                    if (shape) |s| {
                        if (s.positional != positional) {
                            try self.fail(.expression_type_mismatch, span, null);
                            return context.?;
                        }
                    }
                    for (init.fields, 0..) |member, i| {
                        const tag = ast.nodes.items(.tag)[member];
                        if (named and tag != .container_field and tag != .identifier) {
                            try self.fail(.expression_type_mismatch, module.tokenSpan(ast.nodes.items(.main_token)[member]), null);
                            return self.term(.unknown, span);
                        }
                        const name = if (positional) "" else ast.tokenSlice(ast.nodes.items(.main_token)[member]);
                        const index = if (shape) |s| blk: {
                            if (positional) {
                                if (i < count) break :blk i;
                            } else for (s.names, 0..) |candidate, index| {
                                if (std.mem.eql(u8, name, candidate)) break :blk index;
                            }
                            try self.fail(if (positional) .expression_type_mismatch else .unknown_field, module.tokenSpan(ast.nodes.items(.main_token)[member]), null);
                            return context.?;
                        } else i;
                        if (seen[index]) {
                            try self.fail(.duplicate_field, module.tokenSpan(ast.nodes.items(.main_token)[member]), null);
                            return self.term(.unknown, span);
                        }
                        if (shape == null) {
                            names[index] = name;
                            if (named) for (names[0..i]) |previous| {
                                if (std.mem.eql(u8, previous, name)) {
                                    try self.fail(.duplicate_field, module.tokenSpan(ast.nodes.items(.main_token)[member]), null);
                                    return self.term(.unknown, span);
                                }
                            };
                        }
                        seen[index] = true;
                        const rhs = if (tag == .container_field) ast.nodes.items(.data)[member].rhs else 0;
                        const value_node = if (rhs == 0) member else rhs;
                        const want = if (shape) |s| s.fields[index] else null;
                        fields[index] = try self.expressionExpected(frame, value_node, want, depth + 1);
                        if (want) |field_term| try self.unifyField(field_term, fields[index], module.tokenSpan(ast.firstToken(value_node)));
                    }
                    for (seen) |supplied| if (!supplied) {
                        try self.fail(.missing_field, span, null);
                        return context.?;
                    };
                    const record = try self.term(.{ .structural = .{ .names = names, .fields = fields, .positional = positional } }, span);
                    if (context) |want| try self.unify(record, want, span, 0);
                    return record;
                }
                const record = context.?;
                const concrete = (try self.materialize(record, 0)) orelse return self.term(.unknown, span);
                const ty = self.ir.getType(concrete).?;
                if (ty != .record or ty.record.tagged or positional) {
                    try self.fail(.expression_type_mismatch, span, null);
                    return record;
                }
                const seen = try self.allocator.alloc(bool, ty.record.fields.len);
                @memset(seen, false);
                for (init.fields) |field_node| {
                    const tag = ast.nodes.items(.tag)[field_node];
                    if (tag != .container_field and tag != .identifier) {
                        try self.fail(.expression_type_mismatch, module.tokenSpan(ast.nodes.items(.main_token)[field_node]), null);
                        return record;
                    }
                    const name = ast.tokenSlice(ast.nodes.items(.main_token)[field_node]);
                    for (ty.record.fields, 0..) |field_value, i| {
                        if (!std.mem.eql(u8, field_value.name, name)) continue;
                        if (seen[i]) try self.fail(.duplicate_field, span, null);
                        seen[i] = true;
                        const rhs = if (tag == .container_field) ast.nodes.items(.data)[field_node].rhs else 0;
                        const field_term = try self.fromType(field_value.ty, span, 0);
                        const value_node = if (rhs == 0) field_node else rhs;
                        try self.unifyField(field_term, try self.expressionExpected(frame, value_node, field_term, depth + 1), module.tokenSpan(ast.firstToken(value_node)));
                        break;
                    } else try self.fail(.unknown_field, span, null);
                }
                for (seen, ty.record.fields) |supplied, field_value| if (!supplied and field_value.default == null) {
                    try self.fail(.missing_field, span, field_value.span);
                };
                return record;
            },
            .match => {
                if (!self.querying) {
                    self.unsupported = self.unsupported orelse span;
                    return self.term(.unknown, span);
                }
                const match = ast.fullMatch(node).?.ast;
                const subjects = try self.allocator.alloc(*Term, match.subjects.len);
                for (subjects, match.subjects) |*subject, syntax| subject.* = try self.expression(frame, syntax, depth + 1);
                const result = expected orelse try self.term(.unknown, span);
                try self.query_matches.append(self.allocator, .{ .module = module, .node = node, .subjects = subjects });
                for (match.cases) |case| {
                    const prong = ast.fullMatchCase(case).?.ast;
                    const scope = frame.locals.items.len;
                    defer frame.locals.shrinkRetainingCapacity(scope);
                    if (prong.capture_token) |token| {
                        const name = ast.tokenSlice(token);
                        if (subjects.len != 1 or prong.values.len != 1 or ast.nodes.items(.tag)[prong.values[0]] != .enum_literal or std.mem.eql(u8, name, "_") or std.mem.startsWith(u8, name, "@\"")) {
                            try self.fail(.invalid_match_capture, module.tokenSpan(token), null);
                            return result;
                        }
                        try self.validateBindingName(frame, token, scope);
                        const payload = try self.fieldType(subjects[0], ast.tokenSlice(ast.nodes.items(.main_token)[prong.values[0]]), span, depth + 1);
                        try frame.locals.append(self.allocator, .{ .name = name, .term = payload });
                    }
                    const value = try self.expressionExpected(frame, prong.target_expr, expected, depth + 1);
                    // Inferred arms retain ordinary top-level array weakening,
                    // but borrowing an owned array requires an explicit view context.
                    if (expected != null or (root(result).value == .array and root(value).value == .array))
                        try self.unifyValue(result, value, span)
                    else
                        try self.unify(result, value, span, 0);
                }
                return result;
            },
            .array_init, .array_init_comma, .array_init_two, .array_init_two_comma => {
                const context = if (expected) |want| root(want) else null;
                const element = if (context) |want| switch (want.value) {
                    .array => |array| array.child,
                    .array_view => |child| child,
                    else => try self.term(.unknown, span),
                } else try self.term(.unknown, span);
                const buf = [_]Ast.Node.Index{ data.lhs, data.rhs };
                const elements = switch (ast.nodes.items(.tag)[node]) {
                    .array_init, .array_init_comma => ast.extra_data[data.lhs..data.rhs],
                    else => buf[0 .. @as(usize, @intFromBool(data.lhs != 0)) + @as(usize, @intFromBool(data.rhs != 0))],
                };
                // Infer shorthand from a typed sibling without revisiting any
                // expression. This changes inference order, not runtime order.
                var first: usize = 0;
                if (elements.len != 0 and root(element).value == .unknown and needsOperandContext(ast, elements[0])) {
                    for (elements, 0..) |item, index| {
                        if (!needsOperandContext(ast, item)) {
                            first = index;
                            break;
                        }
                    }
                }
                if (elements.len != 0) {
                    const value = try self.expressionExpected(frame, elements[first], element, depth + 1);
                    if (root(value).value == .never) return value;
                    try self.unify(element, value, span, 0);
                }
                for (elements, 0..) |item, index| {
                    if (index == first) continue;
                    const value = try self.expressionExpected(frame, item, element, depth + 1);
                    if (root(value).value == .never) return value;
                    try self.unify(element, value, span, 0);
                }
                return self.term(.{ .array = .{ .child = element, .mutable = context != null and context.?.value == .array and context.?.value.array.mutable } }, span);
            },
            .block, .block_two, .block_newline, .block_two_newline => {
                const scope = frame.locals.items.len;
                defer frame.locals.shrinkRetainingCapacity(scope);
                var buffer: [2]Ast.Node.Index = undefined;
                var result = try self.fromType(try self.ir.internType(.void), span, 0);
                const statements = ast.fullBlock(&buffer, node).?.ast.statements;
                for (statements, 0..) |statement, statement_index| {
                    if (ast.fullDecl(statement)) |decl| {
                        try self.validateBindingName(frame, decl.ast.let_token + 1 + @intFromBool(decl.ast.is_mutable), scope);
                        if (self.failed) return self.term(.unknown, span);
                        if (self.querying) {
                            if (!try BodyChecker.validateLocalSyntax(module, statement, null)) {
                                self.failed = true;
                                return self.term(.unknown, span);
                            }
                        }
                        var named_function = false;
                        if (ast.fullFnProto(decl.ast.type_node)) |proto| {
                            var iterator = proto.iterate(ast);
                            while (iterator.next()) |param| if (param.name_token != null) {
                                named_function = true;
                            };
                        }
                        const closure_proto = if (named_function) decl.ast.type_node else if (decl.ast.init_node != 0 and ast.nodes.items(.tag)[decl.ast.init_node] == .function_expr) ast.nodes.items(.data)[decl.ast.init_node].lhs else 0;
                        if (closure_proto != 0 and !signatureVariablesBound(frame, closure_proto)) {
                            if (self.querying and decl.ast.is_mutable) {
                                try self.fail(.generic_function_context, module.tokenSpan(ast.firstToken(statement)), null);
                                return self.term(.unknown, span);
                            }
                            const closure_body = if (named_function) decl.ast.init_node else ast.nodes.items(.data)[decl.ast.init_node].rhs;
                            const ref = try self.closureReference(frame, closure_proto, closure_body);
                            try frame.locals.append(self.allocator, .{ .name = ast.tokenSlice(decl.ast.let_token + 1 + @intFromBool(decl.ast.is_mutable)), .term = try self.term(.unknown, span), .template = ref });
                            result = try self.fromType(try self.ir.internType(.void), span, 0);
                            continue;
                        }
                        const context = if (decl.ast.type_node != 0 and signatureVariablesBound(frame, decl.ast.type_node)) try self.typeNode(frame, decl.ast.type_node, depth + 1) else null;
                        var value = if (decl.ast.init_node == 0)
                            try self.term(.unknown, span)
                        else if (named_function)
                            try self.closure(frame, decl.ast.type_node, decl.ast.init_node, depth + 1)
                        else
                            try self.expressionExpected(frame, decl.ast.init_node, context, depth + 1);
                        if (root(value).value == .never) {
                            if (self.querying and statement_index + 1 < statements.len) try self.fail(.unreachable_code, module.tokenSpan(ast.firstToken(statements[statement_index + 1])), null);
                            return value;
                        }
                        if (decl.ast.type_node != 0) {
                            if (ast.fullFnProto(decl.ast.type_node) != null and !signatureVariablesBound(frame, decl.ast.type_node)) {
                                try self.fail(.generic_function_context, module.tokenSpan(ast.firstToken(decl.ast.type_node)), null);
                            } else {
                                const annotation = context orelse try self.typeNode(frame, decl.ast.type_node, depth + 1);
                                const inferred = root(value);
                                const annotated = root(annotation);
                                if (ast.nodes.items(.tag)[decl.ast.init_node] == .ref_of and inferred.value == .reference and annotated.value == .reference and inferred.value.reference.mutable and !annotated.value.reference.mutable) {
                                    try self.unify(inferred.value.reference.child, annotated.value.reference.child, span, 0);
                                    inferred.value = annotated.value;
                                } else {
                                    try self.unifyValue(annotation, value, module.tokenSpan(ast.firstToken(statement)));
                                    value = annotation;
                                }
                            }
                        }
                        if (decl.ast.type_node == 0) value = try self.arrayBinding(value, decl.ast.is_mutable, freshArray(ast, decl.ast.init_node), module.tokenSpan(ast.firstToken(statement)));
                        if (self.querying) try self.query_locals.append(self.allocator, .{ .operand = value, .module = module, .node = statement });
                        try frame.locals.append(self.allocator, .{ .name = ast.tokenSlice(decl.ast.let_token + 1 + @intFromBool(decl.ast.is_mutable)), .term = value, .mutable = decl.ast.is_mutable });
                        result = try self.fromType(try self.ir.internType(.void), span, 0);
                    } else {
                        result = try self.expressionExpected(frame, statement, if (statement_index + 1 == statements.len) expected else null, depth + 1);
                        if (self.querying and statement_index + 1 < statements.len) try self.query_statements.append(self.allocator, .{ .operand = result, .span = module.tokenSpan(ast.firstToken(statement)) });
                    }
                    if (root(result).value == .never) {
                        if (self.querying and statement_index + 1 < statements.len) try self.fail(.unreachable_code, module.tokenSpan(ast.firstToken(statements[statement_index + 1])), null);
                        return result;
                    }
                }
                return result;
            },
            .@"if", .if_else => {
                const branch = ast.fullIf(node).?.ast;
                const condition = try self.expression(frame, branch.cond_expr, depth + 1);
                if (root(condition).value == .never) return condition;
                try self.unify(condition, try self.fromType(try self.ir.internType(.boolean), span, 0), span, 0);
                const then = try self.expressionExpected(frame, branch.then_expr, expected, depth + 1);
                const otherwise = if (branch.else_expr == 0) try self.fromType(try self.ir.internType(.void), span, 0) else try self.expressionExpected(frame, branch.else_expr, expected, depth + 1);
                if (expected) |context| {
                    try self.unifyValue(context, then, span);
                    try self.unifyValue(context, otherwise, span);
                    if (root(then).value != .never or root(otherwise).value != .never) return context;
                } else try self.unify(then, otherwise, span, 0);
                return if (root(then).value == .never) otherwise else then;
            },
            .@"return" => {
                const value = if (data.rhs == 0) try self.fromType(try self.ir.internType(.void), span, 0) else try self.expressionExpected(frame, data.rhs, frame.result, depth + 1);
                if (data.rhs != 0 and root(value).value != .never) frame.returns_value = true;
                try self.unifyValue(frame.result, value, span);
                return self.term(.never, span);
            },
            .@"break", .@"continue" => {
                const loop = frame.loop orelse {
                    try self.fail(.loop_control_outside_loop, span, null);
                    return self.term(.never, span);
                };
                if (data.lhs != 0) try self.fail(.unsupported_loop_control, span, null);
                if (ast.nodes.items(.tag)[node] == .@"break") {
                    const value = if (data.rhs == 0) try self.fromType(try self.ir.internType(.void), span, 0) else try self.expressionExpected(frame, data.rhs, if (loop.contextual) loop.result else null, depth + 1);
                    if (root(value).value != .never) {
                        if (data.rhs != 0 and !loop.allows_value) try self.fail(.conditional_value_break, span, null);
                        if (loop.contextual) try self.unifyValue(loop.result, value, span) else try self.unify(loop.result, value, span, 0);
                        loop.has_break = true;
                    }
                } else loop.has_continue = true;
                return self.term(.never, span);
            },
            .loop_condition, .loop_cont, .loop_else => return self.loopExpression(frame, node, expected, depth + 1),
            .loop_range => return self.iterationExpression(frame, node, expected, depth + 1),
            .range => {
                if (data.lhs == 0) {
                    try self.fail(.not_a_value, span, null);
                    return self.term(.unknown, span);
                }
                if (data.rhs == 0) {
                    self.unsupported = self.unsupported orelse span;
                    return self.term(.unknown, span);
                }
                return self.rangeSource(frame, node, depth + 1);
            },
            .function_expr => return self.closure(frame, data.lhs, data.rhs, depth + 1),
            .call, .call_one, .function_pipe => {
                const pipe_args = [_]Ast.Node.Index{data.lhs};
                const call: Ast.full.Call = if (ast.nodes.items(.tag)[node] == .function_pipe)
                    .{ .ast = .{ .fn_expr = data.rhs, .args = &pipe_args, .lparen = ast.nodes.items(.main_token)[node] } }
                else
                    ast.fullCall(node).?;
                if (std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@as") and call.ast.args.len == 2) {
                    const ty = try self.typeNode(frame, call.ast.args[0], depth + 1);
                    const value = try self.expressionExpected(frame, call.ast.args[1], ty, depth + 1);
                    if (root(value).value == .never) return value;
                    try self.unifyValue(ty, value, span);
                    return ty;
                }
                const callee_name = ast.tokenSlice(ast.firstToken(call.ast.fn_expr));
                if (ast.nodes.items(.tag)[call.ast.fn_expr] == .builtin_literal and
                    (std.mem.eql(u8, callee_name, "@min") or std.mem.eql(u8, callee_name, "@max")))
                {
                    if (call.ast.args.len == 0) {
                        try self.fail(.argument_count_mismatch, span, null);
                        return self.term(.unknown, span);
                    }
                    const element = expected orelse try self.term(.unknown, span);
                    if (call.ast.args.len == 1) {
                        const array = try self.term(.{ .array = .{ .child = element } }, span);
                        const operand = try self.expressionExpected(frame, call.ast.args[0], array, depth + 1);
                        if (root(operand).value == .never) return operand;
                        if (root(operand).value == .array) {
                            try self.unify(element, root(operand).value.array.child, span, 0);
                        } else if (root(operand).value == .array_view) {
                            try self.unify(element, root(operand).value.array_view, span, 0);
                        } else try self.unify(array, operand, span, 0);
                    } else {
                        // A typed sibling supplies shorthand context, but every
                        // operand still unifies with the same exact result T.
                        var first: usize = 0;
                        if (root(element).value == .unknown and needsOperandContext(ast, call.ast.args[0])) {
                            for (call.ast.args, 0..) |arg, index| {
                                if (!needsOperandContext(ast, arg)) {
                                    first = index;
                                    break;
                                }
                            }
                        }
                        const operand = try self.expressionExpected(frame, call.ast.args[first], element, depth + 1);
                        if (root(operand).value == .never) return operand;
                        try self.unify(element, operand, span, 0);
                        for (call.ast.args, 0..) |arg, index| {
                            if (index == first) continue;
                            const value = try self.expressionExpected(frame, arg, element, depth + 1);
                            if (root(value).value == .never) return value;
                            try self.unify(element, value, span, 0);
                        }
                    }
                    // Availability is required during ordinary generic checking
                    // too, not only during readonly TypeOf queries.
                    try self.ordered_types.append(self.allocator, .{ .operand = element, .module = module, .node = node });
                    return element;
                }
                if (ast.nodes.items(.tag)[call.ast.fn_expr] == .builtin_literal and std.mem.eql(u8, callee_name, "@clone")) {
                    if (call.ast.args.len != 1) {
                        try self.fail(.argument_count_mismatch, span, null);
                        return self.term(.unknown, span);
                    }
                    const argument = call.ast.args[0];
                    // Contextualize literals and callbacks, but do not constrain
                    // an existing array's capability to the fresh result's.
                    const literal_array = switch (ast.nodes.items(.tag)[argument]) {
                        .array_init, .array_init_comma, .array_init_two, .array_init_two_comma => true,
                        else => false,
                    };
                    const context = if (literal_array or needsOperandContext(ast, argument) or
                        (expected != null and root(expected.?).value != .array)) expected else null;
                    const operand = try self.expressionExpected(frame, argument, context, depth + 1);
                    if (root(operand).value == .never) return operand;
                    const result = expected orelse try self.term(.unknown, span);
                    const operand_span = module.tokenSpan(ast.firstToken(argument));
                    if (!try self.constrainClone(operand, result, operand_span))
                        try self.clones.append(self.allocator, .{ .operand = operand, .result = result, .span = operand_span });
                    return result;
                }
                if (ast.nodes.items(.tag)[call.ast.fn_expr] == .builtin_literal and std.mem.eql(u8, callee_name, "@default")) {
                    if (call.ast.args.len != 1) {
                        try self.fail(.argument_count_mismatch, span, null);
                        return self.term(.unknown, span);
                    }
                    const ty = try self.typeNode(frame, call.ast.args[0], depth + 1);
                    try self.default_types.append(self.allocator, .{ .operand = ty, .module = module, .node = node });
                    return ty;
                }
                if (ast.nodes.items(.tag)[call.ast.fn_expr] == .builtin_literal and std.mem.eql(u8, callee_name, "@clear")) {
                    if (call.ast.args.len != 1) {
                        try self.fail(.argument_count_mismatch, span, null);
                        return self.term(.unknown, span);
                    }
                    const place = call.ast.args[0];
                    const operand = try self.expression(frame, place, depth + 1);
                    if (root(operand).value == .never) return operand;
                    try self.clearPlace(frame, place, depth + 1);
                    try self.query_places.append(self.allocator, .{ .operand = operand, .kind = .clear_array, .span = module.tokenSpan(ast.firstToken(place)) });
                    return self.fromType(try self.ir.internType(.void), span, 0);
                }
                if (ast.nodes.items(.tag)[call.ast.fn_expr] == .builtin_literal and std.mem.eql(u8, callee_name, "@len")) {
                    if (call.ast.args.len != 1) {
                        try self.fail(.argument_count_mismatch, span, null);
                        return self.term(.unknown, span);
                    }
                    const operand = try self.expression(frame, call.ast.args[0], depth + 1);
                    if (root(operand).value == .never) return operand;
                    try self.length_operands.append(self.allocator, operand);
                    return self.fromType(try self.ir.internType(.{ .integer = .{ .signedness = .unsigned, .bits = Ir.native_pointer_bits } }), span, 0);
                }
                if (ast.nodes.items(.tag)[call.ast.fn_expr] == .builtin_literal and
                    (std.mem.eql(u8, callee_name, "@stringToBytes") or std.mem.eql(u8, callee_name, "@stringFromBytes")))
                {
                    if (call.ast.args.len != 1) {
                        try self.fail(.argument_count_mismatch, span, null);
                        return self.term(.unknown, span);
                    }
                    const string = try self.ir.internType(.string);
                    const bytes = try self.ir.internType(.{ .array = .{ .child = try self.ir.internType(.{ .integer = .{ .bits = 8, .signedness = .unsigned } }) } });
                    const to_bytes = std.mem.eql(u8, callee_name, "@stringToBytes");
                    const operand = try self.fromType(if (to_bytes) string else bytes, span, 0);
                    // Do not impose an owned-array context on view-valued merges.
                    // Unifying the child below still contextually types byte literals.
                    const value = if (to_bytes)
                        try self.expressionExpected(frame, call.ast.args[0], operand, depth + 1)
                    else
                        try self.expression(frame, call.ast.args[0], depth + 1);
                    if (root(value).value == .never) return value;
                    if (!to_bytes and root(value).value == .array_view) {
                        try self.unify(root(operand).value.array.child, root(value).value.array_view, span, 0);
                    } else try self.unifyValue(operand, value, span);
                    return self.fromType(if (to_bytes) bytes else string, span, 0);
                }
                if (self.querying and ((std.mem.eql(u8, callee_name, "@panic") and call.ast.args.len != 1) or (std.mem.eql(u8, callee_name, "@assert") and (call.ast.args.len == 0 or call.ast.args.len > 2)))) {
                    try self.fail(.argument_count_mismatch, span, null);
                    return self.term(.unknown, span);
                }
                if (ast.nodes.items(.tag)[call.ast.fn_expr] == .builtin_literal and
                    (std.mem.eql(u8, callee_name, "@panic") or std.mem.eql(u8, callee_name, "@print") or std.mem.eql(u8, callee_name, "@println") or std.mem.eql(u8, callee_name, "@assert")))
                {
                    for (call.ast.args, 0..) |arg, index| {
                        const printing = std.mem.eql(u8, callee_name, "@print") or std.mem.eql(u8, callee_name, "@println");
                        const value = if (printing) try self.printExpression(frame, arg, depth + 1) else try self.expression(frame, arg, depth + 1);
                        if (printing and self.querying) try self.query_printables.append(self.allocator, .{ .operand = value, .module = module, .node = arg, .interpolation = false });
                        if (root(value).value == .never) return value;
                        if (std.mem.eql(u8, callee_name, "@panic") or std.mem.eql(u8, callee_name, "@assert")) {
                            const ty = try self.ir.internType(if (std.mem.eql(u8, callee_name, "@assert") and index == 0) .boolean else .string);
                            try self.unify(value, try self.fromType(ty, span, 0), span, 0);
                        }
                    }
                    return if (!self.querying and std.mem.eql(u8, callee_name, "@panic")) self.term(.never, span) else self.fromType(try self.ir.internType(.void), span, 0);
                }
                if ((try self.callTarget(frame, call.ast.fn_expr, depth)) orelse (try self.instanceCallTarget(frame, call.ast.fn_expr, depth))) |callee_target| {
                    if (try self.signature(callee_target.ref, callee_target.container, depth + 1)) |instance| {
                        var child = instance.frame;
                        const f = instance.function;
                        const offset: usize = @intFromBool(callee_target.receiver != null);
                        if (f.params.len == call.ast.args.len + offset) {
                            if (callee_target.receiver) |receiver| {
                                const formal = root(f.params[0]);
                                if (formal.value == .reference) {
                                    const place = ast.nodes.items(.data)[call.ast.fn_expr].lhs;
                                    const tag = ast.nodes.items(.tag)[place];
                                    const place_data = ast.nodes.items(.data)[place];
                                    if (callee_target.receiver_reference) |reference| {
                                        if (tag != .identifier) try self.fail(.unsupported_borrow, span, null);
                                        if (formal.value.reference.mutable) {
                                            if (!reference.value.reference.mutable) try self.fail(.immutable_assignment, span, null);
                                            if (self.querying) try self.query_places.append(self.allocator, .{ .operand = reference, .kind = .mutable_reference, .span = span });
                                        }
                                    } else if (tag == .deref) {
                                        if (ast.nodes.items(.tag)[place_data.lhs] != .identifier or globalReference(frame, place_data.lhs) != null) try self.fail(.unsupported_borrow, span, null);
                                        if (formal.value.reference.mutable) try self.writablePlace(frame, place, false, depth + 1);
                                    } else {
                                        const reference = root(try self.borrowPlace(frame, place, depth + 1));
                                        if (formal.value.reference.mutable and reference.value == .reference and !reference.value.reference.mutable)
                                            try self.fail(.immutable_assignment, span, null);
                                        if (formal.value.reference.mutable) try self.query_places.append(self.allocator, .{ .operand = reference, .kind = .mutable_reference, .span = span });
                                    }
                                    try self.unify(formal.value.reference.child, receiver, span, 0);
                                } else try self.unifyArgument(f.params[0], receiver, span);
                            }
                            for (f.params[offset..], call.ast.args) |param, arg| {
                                const value = try self.expressionExpected(frame, arg, param, depth + 1);
                                if (root(value).value == .never) return value;
                                try self.unifyArgument(param, value, module.tokenSpan(ast.firstToken(arg)));
                            }
                            if (!self.querying and callee_target.ref.isNoreturn()) return self.term(.never, span);
                            const needs_body = if (self.querying)
                                TypeResolver.hasInferredSignature(&callee_target.ref.module.source.ast, callee_target.ref.function().proto_node) or
                                    ((callee_target.ref.local != null or callee_target.ref.module.getDeclaration(callee_target.ref.id).?.is_generic_function) and returnOnlyVariable(f.result, f.params, 0))
                            else
                                callee_target.ref.local != null or callee_target.ref.module.getDeclaration(callee_target.ref.id).?.is_generic_function or
                                    (self.establishedType(callee_target.ref) == null and callee_target.ref.module.source.ast.fullFnProto(callee_target.ref.function().proto_node).?.ast.infer_result);
                            if (needs_body) try self.body(&child, depth + 1);
                            return f.result;
                        }
                        if (self.querying) {
                            try self.fail(.argument_count_mismatch, span, null);
                            return self.term(.unknown, span);
                        }
                    }
                }
                const callee = root(try self.expression(frame, call.ast.fn_expr, depth + 1));
                if (callee.value == .never) return callee;
                if (callee.value == .function and callee.value.function.params.len == call.ast.args.len) {
                    const f = callee.value.function;
                    for (f.params, call.ast.args) |param, arg| {
                        const value = try self.expressionExpected(frame, arg, param, depth + 1);
                        if (root(value).value == .never) return value;
                        try self.unifyArgument(param, value, span);
                    }
                    return f.result;
                }
                if (self.querying) try self.fail(if (callee.value == .function) .argument_count_mismatch else .not_callable, span, null);
            },
            else => {},
        }
        if (self.querying) try self.fail(.unsupported_body_expression, span, null);
        self.unsupported = self.unsupported orelse span;
        return self.term(.unknown, span);
    }

    fn materialize(self: *Solver, term_value: *Term, depth: usize) Ir.BuildError!?Ir.TypeId {
        if (depth >= max_depth) {
            try self.fail(.generic_function_limit, self.call_span, term_value.span);
            return null;
        }
        const t = root(term_value);
        return switch (t.value) {
            .unknown, .never => null,
            .link => unreachable,
            .known => |ty| ty,
            .reference => |reference| blk: {
                const child = (try self.materialize(reference.child, depth + 1)) orelse break :blk null;
                if (!Ir.isArrayElement(self.ir.getType(child).?)) {
                    if (self.querying) try self.fail(.unsupported_borrow, t.span, null);
                    break :blk null;
                }
                break :blk try self.ir.internType(.{ .reference = .{ .child = child, .mutable = reference.mutable } });
            },
            .array => |array| blk: {
                const ty = (try self.materialize(array.child, depth + 1)) orelse break :blk null;
                if (!Ir.isArrayElement(self.ir.getType(ty).?)) {
                    try self.fail(.unsupported_type, self.call_span, t.span);
                    break :blk null;
                }
                break :blk try self.ir.internType(.{ .array = .{ .child = ty, .mutable = array.mutable } });
            },
            .array_view => |child| blk: {
                const ty = (try self.materialize(child, depth + 1)) orelse break :blk null;
                if (!Ir.isArrayElement(self.ir.getType(ty).?)) {
                    try self.fail(.unsupported_borrow, self.call_span, t.span);
                    break :blk null;
                }
                break :blk try self.ir.internType(.{ .array_view = ty });
            },
            .range => |element| blk: {
                const ty = (try self.materialize(element, depth + 1)) orelse break :blk null;
                if (self.ir.getType(ty).? != .integer) break :blk null;
                break :blk try self.ir.internType(.{ .range = ty });
            },
            .function => |f| blk: {
                if (root(f.result).value == .array_view) {
                    try self.fail(.unsupported_borrow, self.call_span, f.result.span);
                    break :blk null;
                }
                const params = try self.allocator.alloc(Ir.TypeId, f.params.len);
                for (f.params, params) |param, *out| {
                    out.* = (try self.materialize(param, depth + 1)) orelse break :blk null;
                    if (self.ir.getType(out.*).? == .void) {
                        try self.fail(.invalid_parameter_type, self.call_span, param.span);
                        break :blk null;
                    }
                }
                const result = (try self.materialize(f.result, depth + 1)) orelse break :blk null;
                if (self.ir.getType(result).? == .reference) {
                    try self.fail(.borrow_escape, self.call_span, f.result.span);
                    break :blk null;
                }
                break :blk try self.ir.internType(.{ .function = .{ .params = params, .result = result } });
            },
            .structural => |s| blk: {
                const fields = try self.allocator.alloc(Ir.Field, s.fields.len);
                for (s.fields, s.names, fields) |member, name, *out| {
                    const ty = (try self.materialize(member, depth + 1)) orelse break :blk null;
                    if (!Ir.isRecordField(self.ir.getType(ty).?)) {
                        try self.fail(.unsupported_type, member.span, null);
                        break :blk null;
                    }
                    out.* = .{ .name = name, .ty = ty, .span = .{ .start = 0, .end = 0 } };
                }
                break :blk try self.ir.internAnonymousRecord(fields, s.positional);
            },
            .nominal => |n| blk: {
                const args = try self.allocator.alloc(Ir.TypeId, n.args.len);
                for (n.args, args) |arg, *out| out.* = (try self.materialize(arg, depth + 1)) orelse break :blk null;
                if (self.read_only or self.readonly_layouts) break :blk try TypeResolver.instantiateArgumentsReadOnly(n.module, self.ir, n.id, args, 0);
                break :blk try TypeResolver.instantiateArguments(n.module, self.ir, n.id, args, 0);
            },
        };
    }
};

fn testReferenceParameterInference(allocator: std.mem.Allocator) !void {
    const source =
        \\let set:(p:&mut`T,v:`T)={p.* =v}
        \\let gets:(p:&`T)->`T=p.*
        \\let forward:(p:&mut`T,v:`T)={set(p,v)}
        \\let via:(p:&`T)->`T=gets(p)
        \\let R=struct{n:int=0,let put:(p:&mut`T,v:`T)={set(p,v)}
        \\let get:(self:R,p:&`T)->`T=gets(p)
        \\}
        \\let main:()={
        \\let mut n:u8=1
        \\let p=&n
        \\set(p,2)
        \\forward(p,3)
        \\let a:u8=gets(p)
        \\let fixed:u8=9
        \\let b:u8=via(&fixed)
        \\let c:u8=p |> gets
        \\let d:u8=&fixed |> gets
        \\let setter:(&mut u8,u8)->void=set
        \\setter(p,4)
        \\let read:(&u8)->u8=gets
        \\let local=(q:&mut`T,v:`T){set(q,v)}
        \\local(p,5)
        \\R.put(p,6)
        \\let receiver=R.[]
        \\let e:u8=receiver.get(p)
        \\let mut items:[]mut u8=[0]
        \\set(&items[0],7)
        \\@println(a,b,c,d,e,read(p),gets(&items[0]))
        \\}
    ;
    var module = try Module.init(allocator, "generic-reference-parameters.nov", source);
    defer module.deinit();
    errdefer if (module.hasErrors()) std.debug.print("generic reference source: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    errdefer if (module.hasErrors()) std.debug.print("generic reference parameters: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(analysis.lowering_complete);
    try analysis.ir.verify();
}

test "reference parameters generic structural inference methods pipes and substitutions under OOM" {
    try testReferenceParameterInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceParameterInference, .{});
}

fn testReferenceParameterInferenceError(allocator: std.mem.Allocator, source: []const u8) !void {
    var module = try Module.init(allocator, "generic-reference-parameter-errors.nov", source);
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    try std.testing.expect(module.hasErrors());
    try std.testing.expect(!analysis.lowering_complete);
}

test "reference parameters generic qualifiers invariant callbacks and escapes under OOM" {
    for ([_][]const u8{
        "let set:(p:&mut`T,v:`T)={p.* =v}\nlet f:(p:&int)={set(p,1)}",
        "let set:(p:&mut`T,v:`T)={p.* =v}\nlet f:()={let n:int=0\nset(&n,1)}",
        "let take:(f:(&`T)->`T)->`T={loop {}}\nlet write:(p:&mut int)->int=p.*\nlet f:()->int=take(write)",
        "let escape:(p:&`T)->&`T=p\nlet f:()={let n:int=1\nlet result=escape(&n)\n}",
        "let copy:(p:&`T)->`T={let q=p\nq.*}\nlet f:()={let n:int=1\nlet result=copy(&n)\n}",
        "let capture:(p:&`T)->()->`T=()->`T{p.*}\nlet f:()={let n:int=1\nlet result=capture(&n)\n}",
    }) |source| {
        try testReferenceParameterInferenceError(std.testing.allocator, source);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceParameterInferenceError, .{source});
    }
}

fn testNonStorableInference(allocator: std.mem.Allocator, source: []const u8, tag: Module.Diagnostic.Tag) !void {
    var module = try Module.init(allocator, "non-storable.nov", source);
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(error.OutOfMemory, err);
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try std.testing.expect(!sema.lowering_complete);
    try std.testing.expectEqual(count, module.declarations.items.len);
    var found = false;
    for (module.diagnostics.items) |diagnostic| if (diagnostic.tag == tag) {
        try std.testing.expect(diagnostic.span.end > diagnostic.span.start);
        try std.testing.expect(module.sourceSlice(diagnostic.span) != null);
        found = true;
    };
    if (!found) std.debug.print("non-storable {s}: {any}\n", .{ source, module.diagnostics.items });
    try std.testing.expect(found);
    try sema.ir.verify();
}

test "non-storable array inference diagnoses before publication and rolls back OOM" {
    const map = "let map:(items:[]`T,convert:(`T)->`U)->[]`U=[]\n";
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = map ++ "let main:()={let result=map(@as([]int,[1]),(value:int)->void{})\n}", .tag = .unsupported_type },
        .{ .source = "let make:(f:()->`T)->[]`T=[]\nlet main:()={let result=make(()->void{})\n}", .tag = .unsupported_type },
        .{ .source = "let make:(f:()->`T)->[][]`T=[]\nlet main:()={let result=make(()->void{})\n}", .tag = .unsupported_type },
        .{ .source = "let make:(f:()->`T)->`U=[f()]\nlet main:()={let result=make(()->void{})\n}", .tag = .unsupported_type },
        .{ .source = "let make:(f:()->`T)->`U=[[f()]]\nlet main:()={let result=make(()->void{})\n}", .tag = .unsupported_type },
        .{ .source = "let make:(f:()->`T)->`U=(value:`T)->void{}\nlet main:()={let result=make(()->void{})\n}", .tag = .invalid_parameter_type },
        .{ .source = map ++ "let main:()={let result=map(@as([]int,[1]),(value:int)->type{int})\n}", .tag = .unsupported_type },
        .{ .source = "let main:()={let result:[]void=[]\n}", .tag = .unsupported_type },
    }) |case| {
        try testNonStorableInference(std.testing.allocator, case.source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNonStorableInference, .{ case.source, case.tag });
    }
}

fn testNonStorableProbe(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "probe-array.nov",
        \\let make:(f:()->`T)->[][]`T=[]
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const unit = try ir.internType(.void);
    const callback = try ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
    const id = module.lookup("make").?;
    const ref: Ref = .{ .module = &module, .id = id };
    const count = module.declarations.items.len;
    for (0..2) |_| {
        try std.testing.expectEqual(@as(?Ir.TypeId, null), try probeResult(&module, &ir, ref, &.{.{ .ty = callback, .span = ref.span() }}, ref.span()));
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
        const proto = module.source.ast.declFunction(module.getDeclaration(id).?.node).?.proto_node;
        try std.testing.expectEqual(@as(?Ir.TypeId, null), try TypeResolver.resolveInScopeReadOnly(&module, &ir, proto, null, null, &.{.{ .name = "`T", .ty = unit }}));
        try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_type, module.diagnostics.items[0].tag);
        module.diagnostics.clearRetainingCapacity();
        try ir.verify();
    }
}

test "non-storable array readonly probes do not publish under OOM" {
    try testNonStorableProbe(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNonStorableProbe, .{});
}

fn testUnionIndexInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "union-index.nov",
        \\let Option:(T:type)->type=union{some:T,none,}
        \\let Color=enum{red,blue,}
        \\let Box=struct{value:uint,}
        \\let findIndex:(items:[]`T,predicate:(`T)->bool)->Option(uint)={
        \\let mut index:uint=0
        \\loop item in items{if predicate(item){return .some[index]}
        \\index+=1}
        \\.none[]}
        \\let find:(items:[]`T)->Option(`T)={loop item in items{return .some[item]}
        \\.none[]}
        \\let qualified:(x:`T)->Option(`T)=Option(`T).some[x]
        \\let color:(x:`T)->Option(Color)=.some[.red]
        \\let boxed:(x:`T)->Option(Box)=.some[Box.[value=7]]
        \\let first:(items:[]`T,index:int)->`T=items[index]
        \\let main:()={
        \\let found:Option(uint)=findIndex(@as([]int,[1,2]),(x:int)->bool{x==2})
        \\let value:Option(uint)=find(@as([]uint,[7]))
        \\let q:Option(uint)=qualified(@as(uint,7))
        \\let c:Option(Color)=color(true)
        \\let b:Option(Box)=boxed(true)
        \\let n:uint=first(@as([]uint,[7]),0)
        \\}
    );
    defer module.deinit();
    const count = module.declarations.items.len;
    if (module.hasErrors()) std.debug.print("union index parse: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("union index: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "union constructors preserve uint payloads independently of ordinary int indexing under OOM" {
    try testUnionIndexInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testUnionIndexInference, .{});
    const source = "let at:(items:[]`T,index:uint)->`T=items[index]\nlet main:()->bool=at([true],0)";
    try testInferenceFailureAllocations(std.testing.allocator, source, .generic_function_conflict);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferenceFailureAllocations, .{ source, Module.Diagnostic.Tag.generic_function_conflict });
}

test "real std array findIndex preserves uint constructor payloads under OOM" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "main.nov", .data =
        \\let std=@import("std")
        \\let main:()={
        \\let found:std.Option(uint)=std.array.findIndex(@as([]int,[1,2]),(x:int)->bool{x==2})
        \\let missing:std.Option(uint)=std.array.findIndex(@as([]uint,[]),(x:uint)->bool{true})
        \\let value:std.Option(uint)=std.array.find(@as([]uint,[7]),(x:uint)->bool{true})
        \\@println(found,missing,value)
        \\}
    });
    const path = try tmp.dir.realPathFileAlloc(io, "main.nov", allocator);
    defer allocator.free(path);
    const lib = try std.Io.Dir.cwd().realPathFileAlloc(io, "lib", allocator);
    defer allocator.free(lib);
    try testNonStorableImport(allocator, path, lib, null);
    try TestAllocations.checkAllAllocationFailures(allocator, testNonStorableImport, .{ path, lib, @as(?Module.Diagnostic.Tag, null) });
}

fn expectNoImportSpecializations(comp: *const Compilation, count: usize) !void {
    try std.testing.expectEqual(count, comp.declarations.items.len);
    try std.testing.expectEqual(count, comp.declaration_ids.count());
    for (comp.declarations.items, 0..) |ref, i| {
        try std.testing.expectEqual(@as(Compilation.DeclId, @fromBackingInt(@intCast(i))), comp.declaration_ids.get(ref).?);
    }
    for (comp.modules.items) |module| {
        for (module.declarations.items) |decl| try std.testing.expect(decl.function_template == null and decl.concrete_type == null);
    }
}

fn testNonStorableImport(allocator: std.mem.Allocator, path: []const u8, lib: []const u8, tag: ?Module.Diagnostic.Tag) !void {
    var comp = try Compilation.load(allocator, std.testing.io, path, .{ .lib_dir = lib });
    defer comp.deinit();
    try std.testing.expect(!comp.hasErrors());
    const count = comp.declarations.items.len;
    var sema = Lowering.lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(error.OutOfMemory, err);
        try expectNoImportSpecializations(&comp, count);
        for (comp.modules.items) |module| try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (tag) |expected| {
        try std.testing.expect(!sema.lowering_complete);
        try expectNoImportSpecializations(&comp, count);
        var found = false;
        for (comp.modules.items) |module| for (module.diagnostics.items) |diagnostic| {
            if (diagnostic.tag != expected) continue;
            const owner = comp.getModule(diagnostic.span.source).?;
            try std.testing.expect(diagnostic.span.end > diagnostic.span.start);
            try std.testing.expect(owner.sourceSlice(diagnostic.span) != null);
            found = true;
        };
        if (!found) for (comp.modules.items) |module| std.debug.print("array import {s}: {any}\n", .{ module.source.path, module.diagnostics.items });
        try std.testing.expect(found);
    } else {
        if (comp.hasErrors()) for (comp.modules.items) |module| std.debug.print("array import {s}: {any}\n", .{ module.source.path, module.diagnostics.items });
        try std.testing.expect(!comp.hasErrors());
        try std.testing.expect(sema.lowering_complete);
    }
    try sema.ir.verify();
}

test "union array payloads real std map andThen find and readonly calls under OOM" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "main.nov", .data =
        \\let std=@import("std")
        \\let O=std.Option
        \\let R=std.Result
        \\let expand:(x:int)->[]int=[x,x+1]
        \\let next:(x:int)->O([]int)=.some[[x]]
        \\let nextResult:(x:int)->R([]int,[]str)=.ok[[x]]
        \\let original:()->O(int)=.some[1]
        \\let inferred:(x:@TypeOf(original().map(expand)))->O([]int)=x
        \\let main:()={
        \\let option=original().map(expand)
        \\let chained=original().andThen(next)
        \\let result:R(int,[]str)=.ok[1]
        \\let mapped=result.map(expand)
        \\let bound=result.andThen(nextResult)
        \\let remapped=R(int,str).err["bad"].mapErr((s:str)->[]str{[s]})
        \\let found=std.array.find(@as([][]int,[[1],[2]]),(xs:[]int)->bool{xs[0]==2})
        \\@println(option,chained,mapped,bound,remapped,found,inferred(option))
        \\}
    });
    const path = try tmp.dir.realPathFileAlloc(io, "main.nov", allocator);
    defer allocator.free(path);
    const lib = try std.Io.Dir.cwd().realPathFileAlloc(io, "lib", allocator);
    defer allocator.free(lib);
    try testNonStorableImport(allocator, path, lib, null);
    try TestAllocations.checkAllAllocationFailures(allocator, testNonStorableImport, .{ path, lib, @as(?Module.Diagnostic.Tag, null) });
}

test "value payloads std map andThen find function elements and readonly under OOM" {
    try testNestedUnionImport(
        \\let std=@import("std")
        \\let O=std.Option
        \\let F=(int)->int
        \\let id:(x:`T)->`T=x
        \\let make:(seed:int)->F=(n){seed+n}
        \\let next:(seed:int)->O(F)=.some[make(seed)]
        \\let original:()->O(int)=.some[1]
        \\let quoted:(x:@TypeOf(original().map(make)))->O(F)=x
        \\let use:(o:O(F))->O(int)={let f=o.!
        \\.some[f(2)]}
        \\let main:()={let a=original().map(make)
        \\let b=original().andThen(next)
        \\let fs:[]F=[id,make(3)]
        \\let found=std.array.find(fs,(f:F)->bool{f(0)==3})
        \\@println(use(quoted(a)),use(b),use(found))}
    );
}

test "value payloads std range map andThen find and readonly under OOM" {
    try testNestedUnionImport(
        \\let std=@import("std")
        \\let O=std.Option
        \\let Range=@TypeOf(0..1)
        \\let make:(n:uint)->Range=0..=n
        \\let next:(n:uint)->O(Range)=.some[0..=n]
        \\let inferred:(n:`T)->O(@TypeOf(0..1))=.some[0..=n]
        \\let original:()->O(uint)=.some[3]
        \\let quoted:(x:@TypeOf(original().andThen(next)))->O(Range)=x
        \\let use:(o:O(Range))->O(uint)={let r=o.!
        \\let mut n:uint=0
        \\loop v in r {n+=v}
        \\.some[n]}
        \\let main:()={let a=original().map(make)
        \\let b=original().andThen(next)
        \\let c=original().andThen(inferred)
        \\let mapped=original().map((n){O(Range).some[0..=n]})
        \\let rs:[]Range=[0..1,0..=2]
        \\let found=std.array.find(rs,(r:Range)->bool{loop _ in r {return true}
        \\false})
        \\@println(use(a),use(quoted(b)),use(c),use(found))}
    );
}

test "nested unions std Option map union outputs and readonly under OOM" {
    try testNestedUnionImport(
        \\let std=@import("std")
        \\let O=std.Option
        \\let R=std.Result
        \\let convert:(x:int)->R(int,str)=.ok[x]
        \\let make:()->O(int)=.some[1]
        \\let quoted:(x:@TypeOf(make().map(convert)))->O(R(int,str))=x
        \\let main:()={@println(quoted(make().map(convert)))}
    );
}

test "nested unions std Result map union outputs under OOM" {
    try testNestedUnionImport(
        \\let std=@import("std")
        \\let O=std.Option
        \\let R=std.Result
        \\let convert:(x:int)->O(int)=.some[x]
        \\let main:()={let x:R(int,str)=.ok[1]
        \\let nested:R(O(int),str)=x.map(convert)
        \\@println(nested)}
    );
}

test "nested unions std Option andThen union outputs under OOM" {
    try testNestedUnionImport(
        \\let std=@import("std")
        \\let O=std.Option
        \\let R=std.Result
        \\let next:(x:int)->O(R(int,str))=.some[.ok[x]]
        \\let make:()->O(int)=.some[1]
        \\let quoted:(x:@TypeOf(make().andThen(next)))->O(R(int,str))=x
        \\let main:()={let nested:O(R(int,str))=make().andThen(next)
        \\@println(quoted(nested))}
    );
}

test "nested unions std Result andThen union outputs under OOM" {
    try testNestedUnionImport(
        \\let std=@import("std")
        \\let O=std.Option
        \\let R=std.Result
        \\let next:(x:int)->R(O(int),str)=.ok[.some[x]]
        \\let make:()->R(int,str)=.ok[1]
        \\let quoted:(x:@TypeOf(make().andThen(next)))->R(O(int),str)=x
        \\let main:()={let nested:R(O(int),str)=make().andThen(next)
        \\@println(quoted(nested))}
    );
}

test "nested unions std Result mapErr union outputs and readonly under OOM" {
    try testNestedUnionImport(
        \\let std=@import("std")
        \\let O=std.Option
        \\let R=std.Result
        \\let convert:(s:str)->O(str)=.some[s]
        \\let make:()->R(int,str)=.err["bad"]
        \\let quoted:(x:@TypeOf(make().mapErr(convert)))->R(int,O(str))=x
        \\let main:()={@println(quoted(make().mapErr(convert)))}
    );
}

fn testNestedUnionImport(source: []const u8) !void {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "main.nov", .data = source });
    const path = try tmp.dir.realPathFileAlloc(io, "main.nov", allocator);
    defer allocator.free(path);
    const lib = try std.Io.Dir.cwd().realPathFileAlloc(io, "lib", allocator);
    defer allocator.free(lib);
    try testNonStorableImport(allocator, path, lib, null);
    try TestAllocations.checkAllAllocationFailures(allocator, testNonStorableImport, .{ path, lib, @as(?Module.Diagnostic.Tag, null) });
}

test "failed lowering rolls back imported signature methods and earlier generic demands under OOM" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "producer.nov", .data =
        \\@[public]
        \\let Box:(T:type)->type=struct{
        \\ value:T,
        \\ let get:(self:Self)->T=self.value
        \\}
        \\@[public]
        \\let ordinary:(value:Box(int))->int=value.get()
        \\@[public]
        \\let id:(value:`T)->`T=value
        \\@[public]
        \\let make:(f:()->`T)->[]`T=[]
    });
    const lib = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(lib);
    for ([_][]const u8{
        // Annotation failure after an ordinary imported signature publishes Box methods.
        "let p=@import(\"producer.nov\")\nlet invalid:(x:[]void)={}\nlet main:()={}\n",
        // Body failure after both signature publication and a successful generic call.
        "let p=@import(\"producer.nov\")\nlet main:()={let good=p.id(1)\nlet bad=p.make(()->void{})\n}\n",
    }) |source| {
        try tmp.dir.writeFile(io, .{ .sub_path = "main.nov", .data = source });
        const path = try tmp.dir.realPathFileAlloc(io, "main.nov", allocator);
        defer allocator.free(path);
        try testNonStorableImport(allocator, path, lib, .unsupported_type);
        try TestAllocations.checkAllAllocationFailures(allocator, testNonStorableImport, .{ path, lib, @as(?Module.Diagnostic.Tag, .unsupported_type) });
    }
}

test "non-storable array real imports diagnose and preserve void returning function elements" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "producer.nov", .data =
        \\@[public]
        \\let make:(f:()->`T)->[]`T=[]
        \\@[public]
        \\let nested:(f:()->`T)->[][]`T=[]
        \\@[public]
        \\let inferred:(f:()->`T)->`U=[f()]
        \\@[public]
        \\let callback:(f:()->`T)->`U=(value:`T)->void{}
    });
    const lib = try std.Io.Dir.cwd().realPathFileAlloc(io, "lib", allocator);
    defer allocator.free(lib);
    for ([_]struct { source: []const u8, tag: ?Module.Diagnostic.Tag }{
        .{ .source = "let std=@import(\"std\")\nlet main:()={let result=std.array.map(@as([]int,[1]),(value:int)->void{})\n}", .tag = .unsupported_type },
        .{ .source = "let p=@import(\"producer.nov\")\nlet main:()={let result=p.make(()->void{})\n}", .tag = .unsupported_type },
        .{ .source = "let p=@import(\"producer.nov\")\nlet main:()={let result=p.nested(()->void{})\n}", .tag = .unsupported_type },
        .{ .source = "let p=@import(\"producer.nov\")\nlet main:()={let result=p.inferred(()->void{})\n}", .tag = .unsupported_type },
        .{ .source = "let p=@import(\"producer.nov\")\nlet main:()={let result=p.callback(()->void{})\n}", .tag = .invalid_parameter_type },
        .{ .source = "let std=@import(\"std\")\nlet main:()={let result=std.array.map(@as([]int,[1]),(value:int)->type{int})\n}", .tag = .unsupported_type },
        .{ .source =
        \\let std=@import("std")
        \\let main:()={
        \\let numbers=std.array.map(@as([]int,[1]),(value:int)->int{value+1})
        \\let callbacks=std.array.map(numbers,(value:int)->()->void{()->void{}})
        \\let recovered=std.array.map(callbacks,(f:()->void)->int{f()
        \\1})
        \\@println(recovered[0])
        \\}
        , .tag = null },
    }) |case| {
        try tmp.dir.writeFile(io, .{ .sub_path = "main.nov", .data = case.source });
        const path = try tmp.dir.realPathFileAlloc(io, "main.nov", allocator);
        defer allocator.free(path);
        try testNonStorableImport(allocator, path, lib, case.tag);
        if (case.tag != null) try TestAllocations.checkAllAllocationFailures(allocator, testNonStorableImport, .{ path, lib, case.tag });
    }
}

test "backtick generic function rejects ambiguous conflicting unbound and unsupported uses" {
    const prefix = "let add:(x:`a,y:`b)->`c=x+y\nlet id:(x:`T)->`T=x\n";
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let main:()={let x=add([],[])\n}", .tag = .generic_function_ambiguous },
        .{ .source = "let main:()={let x=add(@as(uint,1),@as(int,2))\n}", .tag = .generic_function_conflict },
        .{ .source = "let main:()={let x=add(\"s\",@as(uint,2))\n}", .tag = .generic_function_conflict },
        .{ .source = "let main:()={let f=id\n}", .tag = .generic_function_ambiguous },
        .{ .source = "let main:()={let f:(uint)->int=id\n}", .tag = .generic_function_conflict },
        .{ .source = "let main:()={let f:(uint,uint)->uint=id\n}", .tag = .argument_count_mismatch },
        .{ .source = "let main:()={let f:uint=id\n}", .tag = .generic_function_context },
        .{ .source = "let main:()={let f=[id,id]\n}", .tag = .array_literal_needs_type },
        .{ .source = "let main:()={let f=if true {id} else {id}\n}", .tag = .generic_function_ambiguous },
        .{ .source = "let apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet main:()={let x=apply(id,[])\n}", .tag = .generic_function_ambiguous },
        .{ .source = "let apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet main:()={let x:int=apply(id,@as(uint,42))\n}", .tag = .generic_function_conflict },
        .{ .source = "let main:()={@println(id)}", .tag = .generic_function_ambiguous },
        .{ .source = "let main:()={id}", .tag = .generic_function_context },
        .{ .source = "let main:()={let mut f:(x:`T)->`T=x\n}", .tag = .generic_function_context },
        .{ .source = "let main:()={let mut f=(x:`T)->`T{x}\n}", .tag = .generic_function_context },
        .{ .source = "let x:`T=true\nlet main:()={}", .tag = .unbound_type_variable },
        .{ .source = "let bad:(x:`T)->`T={let y:`U=x\ny}\nlet main:()={let x=bad(true)\n}", .tag = .unbound_type_variable },
        .{ .source = "let wrong:(x:`T)->`T=missing\nlet main:()={let x=wrong(true)\n}", .tag = .unknown_name },
        .{ .source = "let wrong:(x:`T)->`T=x+x\nlet main:()={let x=wrong(true)\n}", .tag = .operator_not_supported },
    }) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.source });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "negative.nov", source);
        defer module.deinit();
        errdefer std.debug.print("backtick negative {s}: {any}, {any}\n", .{ case.source, module.source.ast.errors, module.diagnostics.items });
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        var found = false;
        for (module.diagnostics.items) |diagnostic| {
            if (diagnostic.tag == case.tag) found = true;
        }
        try std.testing.expect(found);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "backtick generic function nested arrays functions nominal containers recursion and sibling calls" {
    const source =
        \\let Box:(T:type)->type=struct{value:T,}
        \\let unwrap:(box:Box(`T))->`T=box.value
        \\let apply:(f:(`T)->`U,x:`T)->`U=f(x)
        \\let twice:(x:`T)->`U=add(x,x)
        \\let add:(x:`a,y:`b)->`c=x+y
        \\let first:(items:[]`T)->`T=items[0]
        \\let identity:(x:`T)->`T=x
        \\let even:(n:uint,x:`T)->`T=if n==0 {x} else {odd(n-1,x)}
        \\let odd:(n:uint,x:`T)->`T=if n==0 {x} else {even(n-1,x)}
        \\let inc:(x:uint)->uint=x+1
        \\let NS=struct{let id:(x:`T)->`T=x
        \\}
        \\let alias=NS.id
        \\let G:(T:type)->type=struct{
        \\let sibling:(x:`U,y:T)->`U=x
        \\let call:(x:`U,y:T)->`V=sibling(x,y)
        \\}
        \\let main:()={
        \\let nested:[][]uint=[[1],[2]]
        \\let a:uint=first(first(nested))
        \\let b:uint=twice(2)
        \\let c=apply(inc,3)
        \\let d=unwrap(Box(uint).[value=4])
        \\let e=even(3,"ok")
        \\let f=alias(true)
        \\@print(a,b,c,d,e,f,NS.id(false),G(uint).call("container",1))
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "nested.nov", source);
    defer module.deinit();
    errdefer std.debug.print("backtick nested: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

fn imported(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/app/root.nov",
        \\let lib=@import("lib.nov")
        \\let alias=lib.alias
        \\let method=lib.NS.id
        \\let main:()={let a:uint=alias(1,2)
        \\let b=lib.add(@as(uint,3),4)
        \\let cb:(uint,uint)->uint=alias
        \\let other:(bool)->bool=method
        \\let direct:(bool)->bool=lib.NS.id
        \\let pubref:(str)->str=lib.id
        \\@print(a,b,cb(1,2),other(true),direct(false),pubref("ok"),lib.id("ok"),method(true),lib.NS.id(false))}
    );
    const library = try comp.addSource("/app/lib.nov",
        \\@[public]
        \\let add:(x:`a,y:`b)->`c=x+y
        \\@[public]
        \\let alias=add
        \\@[public]
        \\let id:(x:`T)->`T=x
        \\@[public]
        \\let NS=struct{
        \\@[public]
        \\let id:(x:`T)->`T=x
        \\}
    );
    const module = comp.getModule(root).?;
    const local = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    const original_count = comp.declarations.items.len;
    var sema = Lowering.lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(original_count, comp.declarations.items.len);
        for (comp.modules.items) |owner| {
            try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
            for (owner.declarations.items) |decl| try std.testing.expect(decl.function_template == null and decl.concrete_type == null);
        }
        return err;
    };
    defer sema.deinit();
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    var count: usize = 0;
    for (comp.getModule(library).?.declarations.items) |decl| {
        if (decl.function_template != null) count += 1;
    }
    try std.testing.expectEqual(@as(usize, 3), count);
    try sema.ir.verify();
    var repeated = Lowering.lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(original_count, comp.declarations.items.len);
        for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
        return err;
    };
    defer repeated.deinit();
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expectEqual(original_count + 3, comp.declarations.items.len);
    try std.testing.expectEqual(sema.ir.functions.items.len, repeated.ir.functions.items.len);
    try sema.ir.verify();
    try repeated.ir.verify();
}

fn testInferenceFailureAllocations(allocator: std.mem.Allocator, source: []const u8, expected: Module.Diagnostic.Tag) !void {
    var module = try Module.init(allocator, "failure.nov", source);
    defer module.deinit();
    if (module.source.ast.errors.len != 0) std.debug.print("inference failure parse {s}: {any}\n", .{ source, module.source.ast.errors });
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try std.testing.expect(!sema.lowering_complete);
    var found = false;
    for (module.diagnostics.items) |diagnostic| if (diagnostic.tag == expected) {
        found = true;
    };
    if (!found) std.debug.print("expected {any}: {any}\n", .{ expected, module.diagnostics.items });
    try std.testing.expect(found);
}

test "backtick unresolved conflict and unbound diagnostics roll back under OOM" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f:(x:`T)->`U=[]\nlet main:()={let a=f(true)\n}", .tag = .generic_function_ambiguous },
        .{ .source = "let f:(x:`T,y:`T)->`T=x\nlet main:()={let a=f(true,\"s\")\n}", .tag = .generic_function_conflict },
        .{ .source = "let f:(x:`T)->`T={let a:`U=x\na}\nlet main:()={let a=f(true)\n}", .tag = .unbound_type_variable },
        .{ .source = "let f:(x:`T)->`T={let mut a=(v:`U)->`U{v}\nx}\nlet main:()={let a=f(true)\n}", .tag = .generic_function_context },
    }) |case| {
        try testInferenceFailureAllocations(std.testing.allocator, case.source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferenceFailureAllocations, .{ case.source, case.tag });
    }
}

test "backtick expansion term and type depth limits diagnose without publishing IR" {
    try testInferenceFailureAllocations(std.testing.allocator, "let grow:(x:`T)->uint=grow([x])\nlet main:()={let a=grow(true)\n}", .generic_function_limit);
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    try source.writer.writeAll("let f:(x:`T)->[]`T=[");
    for (0..max_terms) |i| try source.writer.writeAll(if (i == 0) "true" else ",true");
    try source.writer.writeAll("]\nlet main:()={let a=f(true)\n}");
    try testInferenceFailureAllocations(std.testing.allocator, source.written(), .generic_function_limit);
    source.clearRetainingCapacity();
    try source.writer.writeAll("let f:(x:");
    for (0..max_depth) |_| try source.writer.writeAll("[]");
    try source.writer.writeAll("`T)->`T=x\nlet main:()={let a=f(true)\n}");
    try testInferenceFailureAllocations(std.testing.allocator, source.written(), .generic_function_limit);
}

test "backtick specialization count is bounded per defining module" {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    try source.writer.writeAll("let id:(x:`T)->`T=x\n");
    for (0..max_specializations + 1) |i| try source.writer.print("let R{d}=struct{{}}\n", .{i});
    try source.writer.writeAll("let main:()={\n");
    for (0..max_specializations + 1) |i| try source.writer.print("let a{d}=id(R{d}.[])\n", .{ i, i });
    try source.writer.writeAll("}");
    try testInferenceFailureAllocations(std.testing.allocator, source.written(), .generic_function_limit);
}

fn testLocalClosureProbe(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "closure-probe.nov", "let main:()={let f=(x:`T)->`T{let ordinary=(v:`T)->`T{v}\nif saved {ordinary(x)} else {x}}\n}");
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const ast = &module.source.ast;
    var buffer: [2]Ast.Node.Index = undefined;
    const statement = ast.fullBlock(&buffer, ast.declFunction(ast.rootDecls()[0]).?.body).?.ast.statements[0];
    const function = ast.functionExpr(ast.decl(statement).ast.init_node).?;
    const boolean = try ir.internType(.boolean);
    const local: LocalTemplate = .{ .proto = function.proto.ast.proto_node, .body = function.body, .captures = &.{.{ .name = "saved", .ty = boolean }} };
    const ref: Ref = .{ .module = &module, .local = &local };
    const declarations = module.declarations.items.len;
    for (0..3) |_| {
        try std.testing.expectEqual(boolean, (try probeResult(&module, &ir, ref, &.{.{ .ty = boolean, .span = ref.span() }}, ref.span())).?);
        try std.testing.expectEqual(declarations, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    }
}

test "generic closures readonly probes never demand code IDs instances or environments under OOM" {
    try testLocalClosureProbe(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testLocalClosureProbe, .{});
}

fn testMutableReceiverImports(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/receivers/main.nov",
        \\let api=@import("api.nov")
        \\let forward:(p:&mut api.Box(u8),x:`T)->`T={p.set(2)
        \\p.echo(x)}
        \\let inspect:(p:&api.Box(u8))->u8=p.read()
        \\let main:()={let mut b=api.Box(u8).[value=1]
        \\b.set(2)
        \\let p=&b
        \\p.set(3)
        \\let result:u8=forward(p,@as(u8,3))
        \\let query:@TypeOf(p.echo(result))=result
        \\let only_types=()->u8{let q:@TypeOf(p.query_only(result))=4
        \\let r:@TypeOf(p.cold())=5
        \\q+r}
        \\let fixed=api.Box(u8).[value=7]
        \\let r=&fixed
        \\@println(b.value,query,only_types(),r.read(),r.take(),inspect(r))}
    );
    const library = try comp.addSource("/receivers/api.nov",
        \\@[public]
        \\let Box:(Element:type)->type=struct{
        \\let Self=@This()
        \\value:Element,
        \\@[public]
        \\let set:(self:&mut Self,value:Element)={self.*.value=value}
        \\@[public]
        \\let echo:(self:&mut Self,input:`T)->`T=input
        \\@[public]
        \\let read:(self:&Self)->Element=self.*.value
        \\@[public]
        \\let take:(self:Self)->Element=self.value
        \\@[public]
        \\let query_only:(self:&mut Self,input:`T)->`T=unknown
        \\@[public]
        \\let cold:(self:Self)->Element=unknown
        \\}
    );
    const module = comp.getModule(root).?;
    const local = module.lookup("api").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    var lowered = try Lowering.lowerCompilation(&comp);
    defer lowered.deinit();
    errdefer if (comp.hasErrors()) for (comp.modules.items) |owner| {
        std.debug.print("mutable receiver imports: {any} {any}\n", .{ owner.source.ast.errors, owner.diagnostics.items });
    };
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expect(lowered.lowering_complete);
    try lowered.ir.verify();
    var closures: usize = 0;
    for (lowered.ir.functions.items) |function| {
        if (!function.is_closure) continue;
        closures += 1;
        try std.testing.expectEqual(@as(usize, 0), function.captures.len);
        for (function.body.?.instructions) |instruction| switch (instruction.op) {
            .borrow_reserve, .borrow_start, .reference_argument, .call => return error.UnexpectedQueryEffect,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 1), closures);
}

test "automatic method dereference mutable method receivers imported public Self generic queries remain capture free under OOM" {
    try testMutableReceiverImports(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMutableReceiverImports, .{});
}

fn testAutomaticReceiverVisibility(allocator: std.mem.Allocator, public: bool, query: bool) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const source = try std.mem.concat(allocator, u8, &.{
        "let api=@import(\"api.nov\")\nlet f:(p:&api.Box(int))->int=",
        if (query) "{let q:@TypeOf(p.method(1))=2\nq}" else "p.method(1)",
    });
    defer allocator.free(source);
    const root_source = try comp.addSource("/reference-visibility/main.nov", source);
    const library_text = try std.mem.concat(allocator, u8, &.{
        "@[public]\nlet Box:(T:type)->type=struct{let Self=@This()\n",
        if (public) "@[public]\n" else "",
        "let method:(self:&Self,x:`U)->`U=x\n}",
    });
    defer allocator.free(library_text);
    const library = try comp.addSource("/reference-visibility/api.nov", library_text);
    const module = comp.getModule(root_source).?;
    const local = module.lookup("api").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root_source, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    var lowered = try Lowering.lowerCompilation(&comp);
    defer lowered.deinit();
    try std.testing.expectEqual(!public, comp.hasErrors());
    if (public) {
        try std.testing.expect(lowered.lowering_complete);
        try lowered.ir.verify();
    }
}

test "automatic method dereference imported generic visibility during calls and TypeOf under OOM" {
    inline for (.{ false, true }) |public| {
        inline for (.{ false, true }) |query| {
            try testAutomaticReceiverVisibility(std.testing.allocator, public, query);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAutomaticReceiverVisibility, .{ public, query });
        }
    }
}

fn testClosureMethodScopeImports(allocator: std.mem.Allocator) !void {
    var lowered = blk: {
        var comp = Compilation.init(allocator);
        defer comp.deinit();
        const root = try comp.addSource("/review/main.nov",
            \\let api=@import("api.nov")
            \\let main:()={@println(api.Alias.[].method(true),api.Alias.static(false),api.Generic(bool).[].method(true))}
        );
        const library = try comp.addSource("/review/api.nov",
            \\let R=struct{
            \\ let helper:(input:bool)->int=1
            \\ @[public]
            \\ let method:(self:R,input:`A)->`U={let f=(x:`B)->`C{helper(x)}
            \\  f(input)}
            \\ @[public]
            \\ let static:(input:`A)->`U={let f=(x:`B)->`C{let nested=(other:`D)->`E{helper(other)}
            \\  nested(x)}
            \\  f(input)}
            \\}
            \\let Box:(Element:type)->type=struct{
            \\ let Self=@This()
            \\ let helper:(input:Element)->int=2
            \\ @[public]
            \\ let method:(self:Self,input:`A)->`U={let f=(x:`B)->`C{helper(x)}
            \\  f(input)}
            \\}
            \\@[public]
            \\let Alias=R
            \\@[public]
            \\let Generic=Box
        );
        const module = comp.getModule(root).?;
        const local = module.lookup("api").?;
        try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
        const count = comp.declarations.items.len;
        var result = Lowering.lowerCompilation(&comp) catch |err| {
            try std.testing.expectEqual(count, comp.declarations.items.len);
            for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
            return err;
        };
        errdefer result.deinit();
        if (comp.hasErrors()) for (comp.modules.items) |owner| std.debug.print("closure method scope: {any} {any}\n", .{ owner.source.ast.errors, owner.diagnostics.items });
        try std.testing.expect(!comp.hasErrors());
        try std.testing.expect(result.lowering_complete);
        break :blk result;
    };
    defer lowered.deinit();
    try lowered.ir.verify();
}

test "generic closures review imported aliases retain transitive static generic method scope under OOM" {
    try testClosureMethodScopeImports(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testClosureMethodScopeImports, .{});
}

test "generic closures block probes restore names and retain lexical errors under OOM" {
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = "let id:(x:`A)->`A=x\nlet main:()={@print(id({let f=(x:`T)->`T{x}\nf(true)}))\n@print(f)}", .tag = .unknown_name },

        .{ .source = "let id:(x:`A)->`A=x\nlet main:()=@print(id({let f=(x:`T)->`T{f(x)}\nf(true)}))", .tag = .unknown_name },
    }) |case| {
        try testInferenceFailureAllocations(std.testing.allocator, case.source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferenceFailureAllocations, .{ case.source, case.tag });
    }
}

fn testShadowingInference(allocator: std.mem.Allocator, source: []const u8) !void {
    var module = try Module.init(allocator, "shadowing.nov", source);
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("shadowing inference {s}: {any}\n", .{ source, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

test "generic closures shadow outer names independently of captures and demand order under OOM" {
    for ([_][]const u8{
        "let id:(x:`A)->`A=x\nlet main:()={let a:int=7\n@print(id({let f=(x:`T)->`T{let a:int=9\nx}\nf(true)}))}",
        "let id:(x:`A)->`A=x\nlet main:()={let a:int=7\n@print(id({let f=(a:`T)->`T{a}\nf(true)}))}",
        "let main:()={let x:int=1\nlet f=(x:`T)->`T{x}\n@print(f(true))}",
        "let main:()={let a:int=7\nlet f=(x:`T)->`T{let a:int=9\nx}\n@print(f(true))}",
        "let main:()={let a:int=7\nlet f=(x:`T)->`T{@print(a)\nlet a:int=9\nx}\n@print(f(true))}",
        "let main:()={let a:int=7\nlet f=(x:`T)->`T{let a:int=9\nx}\n@print(f(@as(int,1)),f(true))}",
        "let main:()={let a:int=7\nlet f=(x:`T)->`T{let g=(a:bool)->bool{a}\nx}\n@print(f(true))}",
        "let main:()={let a:int=7\nlet f=(x:`T)->`T{let g=(a:`U)->`U{a}\nx}\n@print(f(true))}",
        "let main:()={let a:int=7\nlet f=(x:`T)->`T{let g=(v:`U)->`U{let a:int=9\nv}\ng(x)}\n@print(f(true))}",
        "let a:int=7\nlet main:()={let f=(x:`T)->`T{let a:int=9\nx}\n@print(f(true))}",
        "let outer:(input:`A)->`A={let f=(x:`B)->`B{let input:int=9\nx}\nf(input)}\nlet main:()=@print(outer(true))",
        "let Box:(Element:type)->type=struct{let Self=@This()\nlet method:(self:Self,input:`A)->`A={let f=(x:`B)->`B{let Element:int=9\nx}\nf(input)}\n}\nlet main:()=@print(Box(bool).[].method(true))",
        "let Box:(Element:type)->type=struct{let Self=@This()\nlet method:(self:Self,input:`A)->`A={let f=(x:`B)->`B{let Self:int=9\nx}\nf(input)}\n}\nlet main:()=@print(Box(bool).[].method(true))",
    }) |source| {
        try testShadowingInference(std.testing.allocator, source);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testShadowingInference, .{source});
    }
}

test "generic closures diagnose exact constraints ambiguity locals and capture scopes under OOM" {
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = "let main:()={let f=(x:`T,y:`T)->`T{x}\nf(true,@as(int,1))}", .tag = .generic_function_conflict },
        .{ .source = "let main:()={let f=(x:`T)->`T{x}\nlet g=f\n}", .tag = .generic_function_ambiguous },
        .{ .source = "let main:()={let f:(x:`T)->`T=x\nf([])\n@print()}", .tag = .generic_function_ambiguous },
        .{ .source = "let main:()={let f:(x:`T)->`T=unknown\n@print(f(true))}", .tag = .unknown_name },
        .{ .source = "let main:()={let f:(x:`T)->`T=f(x)\n@print(f(true))}", .tag = .unknown_name },
        .{ .source = "let main:()={let f=(x:`T)->`T{let a=1\nlet a=2\nx}\n@print(f(true))}", .tag = .duplicate_name },
        .{ .source = "let main:()={let f=(x:`T)->`T{{let hidden:int=1\n}\nx}\n@print(f(true))\n@print(hidden)}", .tag = .unknown_name },
        .{ .source = "let main:()={let mut n:int=1\nlet loan=&n\nlet f=(x:`T)->`T{@print(loan.*)\nx}\nf(true)}", .tag = .unsupported_borrow },
    }) |case| {
        try testInferenceFailureAllocations(std.testing.allocator, case.source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferenceFailureAllocations, .{ case.source, case.tag });
    }
}

test "backtick inferred generic closures are rejected at module scope" {
    var module = try Module.init(std.testing.allocator, "closure.nov", "let f=(value:`T)->`T{value}");
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_context, module.diagnostics.items[0].tag);
}

test "backtick exact conflicts retain both runtime argument source spans" {
    const source = "let f:(x:`T,y:`T)->`T=x\nlet main:()={let a=f(@as(uint,1),@as(int,2))\n}";
    var module = try Module.init(std.testing.allocator, "conflict.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!sema.lowering_complete);
    const diagnostic = module.diagnostics.items[0];
    try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_conflict, diagnostic.tag);
    try std.testing.expectEqualStrings("@as(int,2)", module.sourceSlice(diagnostic.span).?);
    try std.testing.expectEqualStrings("@as(uint,1)", module.sourceSlice(diagnostic.related.?).?);
}

fn testReviewConstraints(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "review.nov",
        \\let Box:(T:type)->type=struct{value:T,}
        \\let unwrap:(x:Box(`T))->`U=x.value
        \\let invert:(x:`T)->`U=!x
        \\let size:(x:`T)->`U=@len(x)
        \\let make:(value:`T)->()->`U=()->`U{value}
        \\let makeNamed:(value:`T)->(bool)->`U={let captured:(ignored:bool)->`U=value
        \\captured}
        \\let G:(T:type)->type=struct{let id:(x:`U)->`U=x
        \\let plain:(x:T)->T=x
        \\}
        \\let wrap:(x:`T)->`U=G(uint).id(x)
        \\let passthrough:(x:`T)->`T=x
        \\let wrapPlain:(x:`T)->`U=G(uint).plain(1)
        \\let main:()={let box=Box(str).[value="field"]
        \\let closure=make("captured")
        \\let named=makeNamed("named")
        \\@println(unwrap(box),invert(true),size("abc"),size([true,false]),closure(),wrap("ok"),passthrough(G(uint).plain(7)),wrapPlain("s"),named(false))}
    );
    defer module.deinit();
    const original_count = module.declarations.items.len;
    for (0..2) |_| {
        var sema = Lowering.lower(&module) catch |err| {
            try std.testing.expectEqual(original_count, module.declarations.items.len);
            try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
            return err;
        };
        defer sema.deinit();
        if (module.hasErrors()) std.debug.print("review constraints: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        var count: usize = 0;
        for (module.declarations.items) |decl| if (decl.function_template != null) {
            count += 1;
        };
        try std.testing.expectEqual(@as(usize, 10), count);
        try sema.ir.verify();
    }
}

test "backtick review boolean fields lengths closure capture and concrete container call constraints" {
    try testReviewConstraints(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReviewConstraints, .{});
}

fn testSpeculativeFailure(allocator: std.mem.Allocator, source: []const u8) !void {
    var module = try Module.init(allocator, "probe.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try std.testing.expect(!sema.lowering_complete);
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_ambiguous, module.diagnostics.items[0].tag);
    if (module.lookup("bad")) |id| try std.testing.expectEqual(Sema.Status.generic, sema.getEntry(id).?.status);
}

test "backtick speculative nested calls do not publish or demand specializations under OOM" {
    for ([_][]const u8{
        "let bad:(x:`T)->`T=missing\nlet first:(x:`A,y:`B)->`A=x\nlet main:()={let a=first(bad(true),[])\n}",
        "let bad:(x:`T)->`T=missing\nlet first:(x:(bool)->bool,y:`B)->bool=x(true)\nlet main:()={let a=first(bad,[])\n}",
        "let id:(x:`T)->`T=x\nlet apply:(f:(`T)->`U,x:`T)->`U=f(x)\nlet first:(x:`A,y:`B)->`A=x\nlet main:()={let a=first(apply(id,true),[])\n}",
        "let id:(x:`T)->`T=x\nlet first:(x:`A,y:`B)->`A=x\nlet main:()={let a=first(@as((bool)->bool,id),[])\n}",
        "let G:(T:type)->type=struct{let id:(x:`U,y:T)->`U=x\n}\nlet first:(x:(bool,uint)->bool,y:`B)->bool=x(true,1)\nlet main:()={let a=first(G(uint).id,[])\n}",
        "let G:(T:type)->type=struct{let id:(x:`U)->`U=x\n}\nlet wrap:(x:`T)->`U=G(uint).id(x)\nlet first:(x:`A,y:`B)->`A=x\nlet main:()={let a=first(wrap(\"s\"),[])\n}",
        "let G:(T:type)->type=struct{let id:(x:`U)->`U=x\n}\nlet first:(x:`A,y:`B)->`A=x\nlet main:()={let a=first(G(uint).id(\"s\"),[])\n}",
        "let Box:(T:type)->type=struct{value:T,let id:(x:`U)->`U=x\n}\nlet id:(x:`T)->`T=x\nlet first:(x:`A,y:`B)->`A=x\nlet main:()={let a=first(id(Box(uint).[value=1]),[])\n}",
        "let Box:(T:type)->type=struct{value:T,let id:(x:`U)->`U=x\n}\nlet make:(x:`T)->Box(`T)=Box(`T).[value=x]\nlet get:(x:Box(`T))->`T=x.value\nlet first:(x:`A,y:`B)->`A=x\nlet main:()={let a=first(get(make(true)),[])\n}",
    }) |source| {
        try testSpeculativeFailure(std.testing.allocator, source);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSpeculativeFailure, .{source});
    }
}

test "backtick noreturn generic results are rejected before specialization publication" {
    const source = "@[noreturn]\nlet forever:(x:`T)->`T=loop {}\nlet main:()={forever(true)}";
    try testInferenceFailureAllocations(std.testing.allocator, source, .noreturn_result);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferenceFailureAllocations, .{ source, Module.Diagnostic.Tag.noreturn_result });
    var module = try Module.init(std.testing.allocator, "noreturn.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
}

test "backtick unsupported body constraint inference has an explicit diagnostic" {
    try testInferenceFailureAllocations(std.testing.allocator, "let f:(x:`T)->`U=match x{true=>\"yes\"\nfalse=>\"no\"}\nlet main:()={let a=f(true)\n}", .generic_function_inference_unsupported);
}

test "backtick abandoned probes do not consume the specialization count limit" {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    try source.writer.writeAll("let id:(x:`T)->`T=x\n");
    for (0..max_specializations + 1) |i| try source.writer.print("let R{d}=struct{{}}\n", .{i});
    try source.writer.writeAll("let first:(");
    for (0..max_specializations + 1) |i| try source.writer.print("x{d}:`A{d},", .{ i, i });
    try source.writer.writeAll("last:`B)->`A0=x0\nlet main:()={let a=first(");
    for (0..max_specializations + 1) |i| try source.writer.print("id(R{d}.[]),", .{i});
    try source.writer.writeAll("[])\n}");
    try testSpeculativeFailure(std.testing.allocator, source.written());
}

fn testImportedSpeculativeFailure(allocator: std.mem.Allocator, invalid_layout: bool) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/app/probe.nov", "let lib=@import(\"lib.nov\")\nlet first:(x:`A,y:`B)->`A=x\nlet main:()={let a=first(lib.bad(true),[])\n}");
    const library = try comp.addSource("/app/lib.nov", if (invalid_layout)
        "let Box:(T:type)->type=struct{value:Missing,}\n@[public]\nlet bad:(x:`T)->Box(`T)=Box(`T).[value=x]"
    else
        "@[public]\nlet bad:(x:`T)->`T=missing");
    const module = comp.getModule(root).?;
    const local = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    const count = comp.declarations.items.len;
    var sema = Lowering.lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(count, comp.declarations.items.len);
        for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try std.testing.expect(!sema.lowering_complete);
    try std.testing.expectEqual(count, comp.declarations.items.len);
    try std.testing.expectEqual(count, comp.declaration_ids.count());
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_ambiguous, module.diagnostics.items[0].tag);
    try std.testing.expectEqual(@as(usize, 0), comp.getModule(library).?.diagnostics.items.len);
    for (comp.modules.items) |owner| for (owner.declarations.items) |decl| try std.testing.expect(decl.function_template == null and decl.concrete_type == null);
}

test "backtick imported speculative calls retain source IDs and do not demand bodies under OOM" {
    for ([_]bool{ false, true }) |invalid_layout| {
        try testImportedSpeculativeFailure(std.testing.allocator, invalid_layout);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testImportedSpeculativeFailure, .{invalid_layout});
    }
}

fn testDeferredContainerMethods(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "layouts.nov",
        \\let Child:(T:type)->type=struct{value:T,let plain:(x:T)->T=x
        \\}
        \\let Parent:(T:type)->type=struct{child:Child(T),let id:(x:`U)->`U=x
        \\}
        \\let P=Parent(uint)
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const node = module.source.ast.decl(module.getDeclaration(module.lookup("P").?).?.node).ast.init_node;
    const count = module.declarations.items.len;
    const probed = (try TypeResolver.resolveInScopeReadOnly(&module, &ir, node, null, null, &.{})).?;
    try std.testing.expectEqual(count, module.declarations.items.len);
    const resolved_type = (try TypeResolver.resolve(&module, &ir, node)).?;
    try std.testing.expectEqual(probed, resolved_type);
    try std.testing.expectEqual(count + 2, module.declarations.items.len);
    try std.testing.expect(ir.getType(resolved_type).?.record.methods_published);
    const child = ir.getType(resolved_type).?.record.fields[0].ty;
    try std.testing.expect(ir.getType(child).?.record.methods_published);
    try std.testing.expectEqual(resolved_type, (try TypeResolver.resolve(&module, &ir, node)).?);
    try std.testing.expectEqual(count + 2, module.declarations.items.len);
    try std.testing.expect(!module.hasErrors());
}

test "backtick probe layouts defer nested container methods and publish canonical siblings once under OOM" {
    try testDeferredContainerMethods(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testDeferredContainerMethods, .{});
}

fn testFreshNominal(allocator: std.mem.Allocator, warm: bool) !void {
    const source = try std.mem.concat(allocator, u8, &.{
        "let Box:(T:type)->type=struct{value:T,}\nlet make:(x:`T)->Box(`T)=Box(`T).[value=x]\nlet get:(x:Box(`T))->`T=x.value\n",
        if (warm) "let Seed=Box(bool)\n" else "",
        "let main:()={let result=get(make(true))\n@println(result)}",
    });
    defer allocator.free(source);
    var module = try Module.init(allocator, "nominal.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    for (0..2) |_| {
        var sema = Lowering.lower(&module) catch |err| {
            try std.testing.expectEqual(count, module.declarations.items.len);
            try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
            return err;
        };
        defer sema.deinit();
        if (module.hasErrors()) std.debug.print("fresh nominal: {any}\n", .{module.diagnostics.items});
        try std.testing.expect(sema.lowering_complete);
        try std.testing.expect(!module.hasErrors());
        try std.testing.expectEqual(count + 2, module.declarations.items.len);
        try sema.ir.verify();
    }
}

test "backtick fresh nominal nested call inference is order independent canonical and OOM safe" {
    for ([_]bool{ false, true }) |warm| {
        try testFreshNominal(std.testing.allocator, warm);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testFreshNominal, .{warm});
    }
}

const terminal_source =
    \\@[noreturn]
    \\let stop:()=@panic("stop")
    \\let NS=struct{@[noreturn]
    \\let stop:()=@panic("static")
    \\}
    \\let sink:(a:bool,b:bool)->bool=a
    \\@[noreturn]
    \\let genericStop:(x:`T)=@panic("generic")
    \\let stopAlias=genericStop
    \\let aliasForward:(x:`T)->`T=stopAlias(x)+x
    \\let forward:(x:`T)->`T=stop()
    \\let staticForward:(x:`T)->`T=NS.stop()
    \\let panicForward:(x:`T)->`T=@panic("panic")
    \\let leftExit:(x:`T)->`T=stop()+x
    \\let rightExit:(x:`T)->`T=x+stop()
    \\let skipArgs:(x:`T)->`T=sink(stop(),x)
    \\let choose:(flag:bool,x:`T)->`U=if flag {stop()} else {x}
    \\let boolRhs:(x:`T)->`U=x and stop()
    \\let finish:()->`T=return
    \\let returnOperand:(x:`T)->`T=return stop()
    \\let loopValue:(x:`T)->`U=loop {break x}
    \\let spin:(x:`T)->`T=loop {continue}
    \\let breakReturn:(x:`T)->`T=loop {break {return x}}
    \\let conditionReturn:(x:`T)->`T=loop {return x} {}
    \\let makeVoid:(x:`T)->()->`U=()->`U{return}
    \\let makeReturning:(value:`T)->(bool)->`U=(flag:bool)->`U{if flag {return value} else {stop()}}
    \\let localScope:(x:`T)->`U=loop {let closure=()->void{return}
    \\closure()
    \\break x}
    \\let main:()={
    \\let a=if false {forward(true)} else {true}
    \\let b=if false {staticForward("s")} else {"s"}
    \\let c=if false {panicForward(true)} else {true}
    \\let d=if false {leftExit("s")} else {"s"}
    \\let e=if false {rightExit("s")} else {"s"}
    \\let f=if false {skipArgs("s")} else {"s"}
    \\let g=if false {returnOperand(true)} else {true}
    \\let h=if false {spin(true)} else {true}
    \\let alias=if false {aliasForward("alias")} else {"alias"}
    \\let empty=makeVoid(true)
    \\empty()
    \\let captured=makeReturning("captured")
    \\@println(a,b,c,d,e,f,g,h,choose(false,"live"),boolRhs(false),loopValue("break"),breakReturn("return"),conditionReturn("condition"),captured(true),localScope("scope"),alias)
    \\finish()}
;

fn testTerminalConstraints(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "terminal.nov", terminal_source);
    defer module.deinit();
    for (module.source.ast.errors) |err| std.debug.print("terminal parse: {any} at {s}\n", .{ err, module.source.ast.tokenSlice(err.token) });
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("terminal constraints: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "backtick bottom constraints preserve live branches return and loop scopes under OOM" {
    try testTerminalConstraints(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTerminalConstraints, .{});
}

test "backtick void remains distinct from bottom and bare returns constrain void" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let finish:()->`T=return\nlet main:()={let value:bool=finish()\n}", .tag = .generic_function_conflict },
        .{ .source = "let noop:()={}\nlet f:(x:`T)->`T=noop()\nlet main:()={let value=f(true)\n}", .tag = .generic_function_conflict },
        .{ .source = "let f:(x:`T)->`T=@print()\nlet main:()={let value=f(true)\n}", .tag = .generic_function_conflict },
        .{ .source = "@[noreturn]\nlet stop:()=@panic(\"stop\")\nlet f:(x:`T)->`T={let alias=stop\nalias()}\nlet main:()={let value=f(true)\n}", .tag = .generic_function_conflict },
        .{ .source = "let f:(x:`T)->`T=if x {return} else {true}\nlet main:()={let value=f(true)\n}", .tag = .generic_function_conflict },
        .{ .source = "let f:(x:`T)->`T=loop {break}\nlet main:()={let value=f(true)\n}", .tag = .generic_function_conflict },
        .{ .source = "let f:(x:`T)->`T=loop {let closure=()->void{break}\nbreak x}\nlet main:()={let value=f(true)\n}", .tag = .loop_control_outside_loop },
        .{ .source = "let f:(x:`T)->`T=loop {let closure=()->void{continue}\nbreak x}\nlet main:()={let value=f(true)\n}", .tag = .loop_control_outside_loop },
    }) |case| {
        try testInferenceFailureAllocations(std.testing.allocator, case.source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferenceFailureAllocations, .{ case.source, case.tag });
    }
}

fn testImportedTerminalConstraints(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/app/terminal.nov",
        \\let lib=@import("lib.nov")
        \\let forward:(x:`T)->`T=lib.stop()
        \\let staticForward:(x:`T)->`T=lib.NS.stop()
        \\let main:()={let a=if false {forward(true)} else {true}
        \\let b=if false {staticForward("s")} else {"s"}
        \\@println(a,b)}
    );
    const library = try comp.addSource("/app/lib.nov",
        \\@[public]
        \\@[noreturn]
        \\let stop:()=@panic("stop")
        \\@[public]
        \\let NS=struct{@[public]
        \\@[noreturn]
        \\let stop:()=@panic("static")
        \\}
    );
    const module = comp.getModule(root).?;
    const local = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    const count = comp.declarations.items.len;
    for (0..2) |_| {
        var sema = Lowering.lowerCompilation(&comp) catch |err| {
            try std.testing.expectEqual(count, comp.declarations.items.len);
            for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
            return err;
        };
        defer sema.deinit();
        if (comp.hasErrors()) for (comp.modules.items) |owner| std.debug.print("imported terminal: {any} {any}\n", .{ owner.source.ast.errors, owner.diagnostics.items });
        try std.testing.expect(!comp.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try std.testing.expectEqual(count + 2, comp.declarations.items.len);
        try sema.ir.verify();
    }
}

test "backtick named static imported noreturn constraints preserve canonical demand and OOM rollback" {
    try testImportedTerminalConstraints(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testImportedTerminalConstraints, .{});
}

test "backtick imported public aliases share canonical function specializations under OOM" {
    try imported(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, imported, .{});
}

fn testContextualValues(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "contextual.nov",
        \\let identity:(x:`T)->`T=x
        \\let alias=identity
        \\let Callback=(uint)->uint
        \\let apply:(f:(`T)->`U,x:`T)->`U=f(x)
        \\let reverse:(x:`T,f:(`T)->`U)->`U=f(x)
        \\let chain:(f:(`T)->`U,g:(`U)->`V,x:`T)->`V=g(f(x))
        \\let fixed:(f:(uint)->uint)->uint=f(42)
        \\let result:()->(uint)->uint=identity
        \\let inside:(x:`T)->`T={let cb:(`T)->`T=identity
        \\cb(x)}
        \\let NS=struct{let id:(x:`T)->`T=x
        \\}
        \\let G:(T:type)->type=struct{let pick:(x:`U,y:T)->`U=x
        \\}
        \\let main:()={
        \\let cb:Callback=alias
        \\let cast=@as((uint)->uint,identity)
        \\let mut slot:Callback=identity
        \\slot=alias
        \\let branch:Callback=if true {identity} else {alias}
        \\let funcs:[]Callback=[identity,alias]
        \\let ns:Callback=NS.id
        \\let method:(uint,bool)->uint=G(bool).pick
        \\let a=apply(identity,@as(uint,42))
        \\let b:uint=apply(alias,42)
        \\let c:uint=reverse(42,identity)
        \\let d:uint=chain(identity,alias,42)
        \\@println(cb(a),cast(b),slot(c),branch(d),funcs[0](1),fixed(identity),result()(2),inside(a),ns(3),method(4,true))}
    );
    defer module.deinit();
    const original = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(original, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("contextual values: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var identities: usize = 0;
    for (module.declarations.items) |decl| if (decl.function_template == module.lookup("identity")) {
        identities += 1;
    };
    try std.testing.expectEqual(@as(usize, 1), identities);
}

test "backtick contextual values exact signatures bidirectional callbacks and canonical demand under OOM" {
    try testContextualValues(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testContextualValues, .{});
}

test "backtick contextual values consume canonical specialization budget" {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    try source.writer.writeAll("let id:(x:`T)->`T=x\nlet alias=id\n");
    for (0..max_specializations + 1) |i| try source.writer.print("let R{d}=struct{{}}\n", .{i});
    try source.writer.writeAll("let main:()={\n");
    for (0..max_specializations + 1) |i| {
        try source.writer.print("let callback{d}:(R{d})->R{d}=id\nlet other{d}:(R{d})->R{d}=alias\n", .{ i, i, i, i, i, i });
    }
    try source.writer.writeAll("}");
    try testInferenceFailureAllocations(std.testing.allocator, source.written(), .generic_function_limit);
}

test "backtick contextual abandoned callback probes do not consume generic budget" {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    try source.writer.writeAll("let id:(x:`T)->`T=x\n");
    for (0..max_specializations + 1) |i| try source.writer.print("let R{d}=struct{{}}\n", .{i});
    try source.writer.writeAll("let first:(");
    for (0..max_specializations + 1) |i| try source.writer.print("f{d}:(R{d})->R{d},", .{ i, i, i });
    try source.writer.writeAll("last:`B)->bool=true\nlet main:()={let a=first(");
    for (0..max_specializations + 1) |_| try source.writer.writeAll("id,");
    try source.writer.writeAll("[])\n}");
    try testSpeculativeFailure(std.testing.allocator, source.written());
}

fn testContextualVisibility(allocator: std.mem.Allocator, expression: []const u8, public: bool) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const text = try std.mem.concat(allocator, u8, &.{ "let lib=@import(\"lib.nov\")\nlet main:()={let cb:(bool)->bool=", expression, "\n@println(cb(true))}" });
    defer allocator.free(text);
    const root = try comp.addSource("/app/main.nov", text);
    const library = try comp.addSource("/app/lib.nov",
        \\let hidden:(x:`T)->`T=x
        \\@[public]
        \\let alias=hidden
        \\@[public]
        \\let NS=struct{let hidden:(x:`T)->`T=x
        \\@[public]
        \\let alias=hidden
        \\}
        \\@[public]
        \\let G:(T:type)->type=struct{let hidden:(x:`U)->`U=x
        \\@[public]
        \\let exposed:(x:`U)->`U=x
        \\}
    );
    const module = comp.getModule(root).?;
    const local = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    const count = comp.declarations.items.len;
    var sema = Lowering.lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(count, comp.declarations.items.len);
        for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();

    if (comp.hasErrors() == public) for (comp.modules.items) |owner| std.debug.print("visibility owner: {any} {any}\n", .{ owner.source.ast.errors, owner.diagnostics.items });
    try std.testing.expectEqual(!public, comp.hasErrors());
    try std.testing.expectEqual(public, sema.lowering_complete);
    var specializations: usize = 0;
    for (comp.getModule(library).?.declarations.items) |decl| if (decl.function_template != null) {
        specializations += 1;
    };
    try std.testing.expectEqual(@as(usize, @intFromBool(public)), specializations);
    if (public) try sema.ir.verify();
}

fn testInstanceProbe(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "instance-probe.nov",
        \\let Box:(T:type)->type=struct{value:T,
        \\let map:(object:Box(T),f:(T)->`U)->Box(`U)=Box(`U).[value=f(object.value)]
        \\let get:(object:Box(T))->T=object.value
        \\}
        \\let id:(x:`U)->`U=x
        \\let wrap:(x:Box(`T))->Box(`T)=x.map(id)
        \\let get:(x:Box(`T))->`T=x.get()
        \\let B=Box(bool)
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const count = module.declarations.items.len;
    const alias = module.source.ast.decl(module.getDeclaration(module.lookup("B").?).?.node).ast.init_node;
    const box = (try TypeResolver.resolveInScopeReadOnly(&module, &ir, alias, null, null, &.{})).?;
    for ([_][]const u8{ "wrap", "get" }, [_]Ir.TypeId{ box, try ir.internType(.boolean) }) |name, expected| {
        const result = (try probeResult(&module, &ir, .{ .module = &module, .id = module.lookup(name).? }, &.{.{ .ty = box, .span = module.getDeclaration(module.lookup(name).?).?.name_span }}, module.getDeclaration(module.lookup(name).?).?.name_span)).?;
        try std.testing.expectEqual(expected, result);
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        try std.testing.expect(!ir.getType(box).?.record.methods_published);
    }
}

test "backtick instance cold readonly probes return nominal and ordinary method types without publication under OOM" {
    try testInstanceProbe(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInstanceProbe, .{});
}

fn testInstanceImports(allocator: std.mem.Allocator, public: bool) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const source = if (public)
        "let lib=@import(\"lib.nov\")\nlet A=lib.Alias\nlet main:()={let b=lib.make()\nlet x=b.map(lib.callback)\nlet y=A(bool).map(b,lib.callback)\nlet z=lib.plain().apply(true)\n@println(x.value,y.value,z)}"
    else
        "let lib=@import(\"lib.nov\")\nlet main:()={let x=lib.make().hidden(true)\n}";
    const root = try comp.addSource("/app/main.nov", source);
    const library = try comp.addSource("/app/lib.nov",
        \\let Hidden:(T:type)->type=struct{value:T,
        \\@[public]
        \\let map:(object:Hidden(T),f:(T)->`U)->Hidden(`U)=Hidden(`U).[value=f(object.value)]
        \\let hidden:(object:Hidden(T),x:`U)->`U=x
        \\}
        \\let Plain=struct{@[public]
        \\let apply:(object:Plain,x:`T)->`T=x
        \\}
        \\let identity:(x:`T)->`T=x
        \\@[public]
        \\let callback=identity
        \\@[public]
        \\let Alias=Hidden
        \\@[public]
        \\let make:()->Hidden(bool)=Hidden(bool).[value=true]
        \\@[public]
        \\let plain:()->Plain=Plain.[]
    );
    const module = comp.getModule(root).?;
    const local = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    const count = comp.declarations.items.len;
    var sema = Lowering.lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(count, comp.declarations.items.len);
        for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (comp.hasErrors() == public) for (comp.modules.items) |owner| std.debug.print("instance imports: {any} {any}\n", .{ owner.source.ast.errors, owner.diagnostics.items });
    try std.testing.expectEqual(!public, comp.hasErrors());
    try std.testing.expectEqual(public, sema.lowering_complete);
    var maps: usize = 0;
    const owner = comp.getModule(library).?;
    for (owner.declarations.items) |decl| if (decl.function_template != null and std.mem.eql(u8, owner.sourceSlice(decl.name_span).?, "map")) {
        maps += 1;
    };
    try std.testing.expectEqual(@as(usize, @intFromBool(public)), maps);
    if (public) try sema.ir.verify();
}

test "backtick instance imported aliases private result wrappers public methods and canonical IDs under OOM" {
    for ([_]bool{ false, true }) |public| {
        try testInstanceImports(std.testing.allocator, public);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInstanceImports, .{public});
    }
}

fn testInstanceInference(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "instance-inference.nov",
        \\let Box:(T:type)->type=struct{value:T,
        \\let map:(object:Box(T),convert:(T)->`U)->Box(`U)=Box(`U).[value=convert(object.value)]
        \\let choose:(object:Box(T),convert:(T)->`U,other:`U)->`U=convert(object.value)
        \\}
        \\let Plain=struct{let apply:(object:Plain,x:`T)->`T=x
        \\}
        \\let identity:(x:`V)->`V=x
        \\let alias=identity
        \\let toBool:(x:uint)->bool=x==7
        \\let B=Box(bool)
        \\let forward:(x:`T)->`T={let box=Box(`T).[value=x]
        \\box.choose(identity,x)}
        \\let main:()={let b=B.[value=true]
        \\let x:Box(bool)=b.map(alias)
        \\let y:Box(bool)=B.map(b,identity)
        \\let z=b.choose(identity,true)
        \\let number=Box(uint).[value=7]
        \\let first=Box(uint).map(number,toBool)
        \\let second=number.map(toBool)
        \\let w=Plain.[].apply(true)
        \\let v=forward(true)
        \\@println(x.value,y.value,z,w,v,first.value,second.value)}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("instance errors: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var maps: usize = 0;
    for (module.declarations.items) |decl| {
        if (decl.function_template != null and std.mem.eql(u8, module.sourceSlice(decl.name_span).?, "map")) maps += 1;
    }
    try std.testing.expectEqual(@as(usize, 2), maps);
}

fn testTerminalOperands(allocator: std.mem.Allocator, source: []const u8, expected: ?Module.Diagnostic.Tag) !void {
    var module = try Module.init(allocator, "terminal-operands.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();

    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    if (expected) |tag| {
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
    } else {
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
    for (module.declarations.items) |decl| if (decl.function_template != null)
        try std.testing.expect(!std.mem.eql(u8, module.sourceSlice(decl.name_span).?, "f"));
}

fn testTerminalImports(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/app/main.nov",
        \\let lib=@import("lib.nov")
        \\let main:()->uint=lib.R.[].f(true,if true{return 1}else{return 2},lib.hidden)
    );
    const library = try comp.addSource("/app/lib.nov",
        \\let hidden:(x:`T)->`T=missing
        \\@[public]
        \\let R=struct{@[public]
        \\let f:(object:R,a:`T,b:`T,cb:(`T)->`T)->`T=missing
        \\}
    );
    const module = comp.getModule(root).?;
    const local = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    const count = comp.declarations.items.len;
    var sema = Lowering.lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(count, comp.declarations.items.len);
        for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try std.testing.expectEqual(count, comp.declarations.items.len);
    for (comp.modules.items) |owner| for (owner.declarations.items) |decl|
        try std.testing.expect(decl.function_template == null);
    try sema.ir.verify();
}

test "backtick instance terminal operands ignore private suffix callbacks and roll back imported OOM" {
    try testTerminalImports(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTerminalImports, .{});
}

fn testTerminalProbe(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "terminal-probe.nov",
        \\let Box:(T:type)->type=struct{value:T,
        \\let f:(object:Box(T),a:`U,b:`U,c:`U)->`U=missing
        \\}
        \\let B=Box(bool)
    );
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const count = module.declarations.items.len;
    const alias = module.source.ast.decl(module.getDeclaration(module.lookup("B").?).?.node).ast.init_node;
    const box = (try TypeResolver.resolveInScopeReadOnly(&module, &ir, alias, null, null, &.{})).?;
    const id = module.lookupMethod(module.lookup("Box").?, "f").?;
    const ref: Ref = .{ .module = &module, .id = id, .container_type = box };
    const span = module.getDeclaration(id).?.name_span;
    const boolean = try ir.internType(.boolean);
    const string = try ir.internType(.string);
    const args = [_]Argument{
        .{ .ty = box, .span = span },
        .{ .ty = boolean, .span = span },
        .{ .ty = null, .span = span, .terminal = true },
        .{ .ty = string, .span = span },
    };
    try std.testing.expectEqual(@as(?Ir.TypeId, null), try probeResult(&module, &ir, ref, &args, span));
    const params = (try terminalParameters(&module, &ir, ref, &args, span)).?;
    defer allocator.free(params);
    try std.testing.expectEqualSlices(?Ir.TypeId, &.{ box, boolean, boolean, null }, params);
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    try std.testing.expect(!ir.getType(box).?.record.methods_published);
}

test "backtick instance terminal operands readonly prefix constraints publish no methods signatures or IDs under OOM" {
    try testTerminalProbe(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTerminalProbe, .{});
}

test "backtick instance terminal operands stop constraints and demand at first exit including both branches under OOM" {
    const prelude = "let R=struct{let f:(object:R,a:`T,b:`T,c:`T)->`T=missing\n}\n";
    for ([_][]const u8{
        "let main:()=R.[].f(true,@panic(\"stop\"),\"unreachable\")",
        "let main:()=R.[].f(true,@panic(\"stop\"),unknown)",
        "let main:()=R.[].f(true,loop{},unknown)",
        "let main:()->bool=R.[].f(true,loop{},\"wrong\")",
        "let main:()->uint=R.[].f(loop{},unknown,unknown)",
        "let main:()->uint=R.f(R.[],true,loop{},\"wrong\")",
        "let main:()->uint=R.[].f(if true{return 1}else{return 2},true,unknown)",
        "let main:()->uint=R.[].f(true,if false{return 1}else{return 2},\"wrong\")",
        "let main:()->uint=R.f(R.[],if true{return 1}else{return 2},true,unknown)",
        "let main:()=R.f(R.[],true,@panic(\"stop\"),unknown)",
        "let main:()->uint=R.[].f({return 1},true,unknown)",
        "@[noreturn]\nlet main:()=R.[].f(if true{@panic(\"left\")}else{@panic(\"right\")},true,unknown)",
    }) |tail| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prelude, tail });
        defer std.testing.allocator.free(source);
        try testTerminalOperands(std.testing.allocator, source, null);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTerminalOperands, .{ source, @as(?Module.Diagnostic.Tag, null) });
    }
    for ([_]struct { tail: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .tail = "let main:()=R.[].f(true,@panic(\"stop\"))", .tag = .argument_count_mismatch },
        .{ .tail = "let main:()=R.[].f(true,@panic(\"stop\"),unknown,unknown)", .tag = .argument_count_mismatch },
        .{ .tail = "let main:()=R.[].f(@as(int,1.5),@panic(\"stop\"),true)", .tag = .literal_type_mismatch },
        .{ .tail = "let main:()=R.[].f(true,\"wrong\",@panic(\"stop\"))", .tag = .generic_function_conflict },
        .{ .tail = "@[noreturn]\nlet main:()=R.[].f(if true{return}else{return},true,unknown)", .tag = .noreturn_return },
    }) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prelude, case.tail });
        defer std.testing.allocator.free(source);
        try testTerminalOperands(std.testing.allocator, source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTerminalOperands, .{ source, @as(?Module.Diagnostic.Tag, case.tag) });
    }
    for ([_][]const u8{
        "let f:(a:`T,b:`T,c:`T)->`T=missing\nlet main:()=f(true,@panic(\"stop\"),\"wrong\")",
        "let f:(a:`T,b:`T)->`T=missing\nlet main:()->uint=f(if true{return 1}else{return 2},unknown)",
        "let id:(x:`T)->`T=x\nlet R=struct{let f:(object:R,cb:(bool)->bool,x:`T,y:`T)->`T=missing\n}\nlet main:()->uint=R.[].f(id,if true{return 1}else{return 2},unknown)",
        "let id:(x:`T)->`T=missing\nlet f:(x:`T,cb:(`T)->`T)->`T=missing\nlet main:()->uint=f(if true{return 1}else{return 2},id)",
        "let id:(x:`T)->`T=x\nlet R=struct{let f:(object:R,cb:(`T)->`T,a:`T,b:`T,c:`T)->`T=missing\n}\nlet main:()=R.[].f(id,true,@panic(\"stop\"),\"wrong\")",
        "let f:(x:uint,y:`T)->`T=missing\nlet main:()=f(1,@panic(\"stop\"))",
        "let Box:(T:type)->type=struct{value:T,let f:(object:Box(T),a:`U,b:`U,c:`U)->`U=missing\n}\nlet main:()=Box(bool).[value=true].f(true,@panic(\"stop\"),unknown)",
    }) |source| {
        try testTerminalOperands(std.testing.allocator, source, null);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTerminalOperands, .{ source, @as(?Module.Diagnostic.Tag, null) });
    }
}

test "backtick instance inference receiver callbacks nominal results static canonical IDs and OOM" {
    try testInstanceInference(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInstanceInference, .{});
}

test "backtick instance abandoned fresh nominal probes publish no methods signatures IDs or demand under OOM" {
    for ([_][]const u8{
        "let Box:(T:type)->type=struct{value:T,let map:(object:Box(T),f:(T)->`U)->Box(`U)=Box(`U).[value=f(object.value)]\n}\nlet make:(x:`T)->Box(`T)=Box(`T).[value=x]\nlet id:(x:`T)->`T=x\nlet first:(a:`A,b:`B)->`A=a\nlet main:()={let x=first(make(true).map(id),[])\n}",
        "let Box:(T:type)->type=struct{value:T,let get:(object:Box(T))->T=object.value\n}\nlet make:(x:`T)->Box(`T)=Box(`T).[value=x]\nlet first:(a:`A,b:`B)->`A=a\nlet main:()={let x=first(make(true).get(),[])\n}",
    }) |source| {
        try testSpeculativeFailure(std.testing.allocator, source);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testSpeculativeFailure, .{source});
    }
}

test "backtick instance conflicts unbound variables unsupported values arity and noreturn diagnose under OOM" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let R=struct{let f:(object:R,x:`T,y:`T)->`T=x\n}\nlet main:()={let x=R.[].f(true,\"s\")\n}", .tag = .generic_function_conflict },
        .{ .source = "let R=struct{let f:(object:R)->`T=[]\n}\nlet main:()={let x=R.[].f()\n}", .tag = .generic_function_ambiguous },
        .{ .source = "let R=struct{let f:(object:R,x:`T)->`T={let y:`U=x\ny}\n}\nlet main:()={let x=R.[].f(true)\n}", .tag = .unbound_type_variable },
        .{ .source = "let R=struct{let f:(object:R,x:`T)->`T=x\n}\nlet main:()={let x=R.[].f()\n}", .tag = .argument_count_mismatch },
        .{ .source = "let R=struct{let f:(object:R,x:`T)->`T=x\n}\nlet main:()={let f=R.[].f\n}", .tag = .unknown_field },
        .{ .source = "let R=struct{@[noreturn]\nlet stop:(object:R,x:`T)->`T=loop {}\n}\nlet main:()={R.[].stop(true)}", .tag = .noreturn_result },
        .{ .source = "let R=struct{@[noreturn]\nlet stop:(object:R,x:`T)=@panic(\"stop\")\n}\nlet main:()={R.[].stop(true)\n@print()}", .tag = .unreachable_code },
    }) |case| {
        try testInferenceFailureAllocations(std.testing.allocator, case.source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferenceFailureAllocations, .{ case.source, case.tag });
    }
}

fn testInferredClosureSignatures(allocator: std.mem.Allocator) !void {
    const source =
        \\let apply:(f:(`T)->`U,x:`T)->`U=f(x)
        \\let main:()={
        \\let identity=(x){x}
        \\let length=(x){@len(x)}
        \\let load=(x){x.*}
        \\let number=(){1}
        \\let captured=(){saved}
        \\let nested=(x){let read=(y){@len(y)}
        \\read(x)}
        \\let separate=(x,y){y}
        \\let unused=(x){true}
        \\let calculated=(x){x+1}
        \\let unit=(){@print(1)
        \\}
        \\}
        \\let get:(f:()->`T)->`T=f()
    ;
    var module = try Module.init(allocator, "inferred-closures.nov", source);
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(source.len);
    const ast = &module.source.ast;
    var buffer: [2]Ast.Node.Index = undefined;
    const statements = ast.fullBlock(&buffer, ast.declFunction(ast.rootDecls()[1]).?.body).?.ast.statements;
    const boolean = try ir.internType(.boolean);
    const string = try ir.internType(.string);
    const uint = try ir.internType(.{ .integer = .{ .signedness = .unsigned, .bits = Ir.native_pointer_bits } });
    const reference = try ir.internType(.{ .reference = .{ .child = boolean, .mutable = false } });
    const integer = try BodyChecker.defaultIntegerType(&ir);
    const float = try BodyChecker.defaultFloatType(&ir);
    for (statements, 0..) |statement, index| {
        const expression = ast.functionExpr(ast.decl(statement).ast.init_node).?;
        const local: LocalTemplate = .{ .proto = expression.proto.ast.proto_node, .body = expression.body, .captures = &.{.{ .name = "saved", .ty = boolean }} };
        const ref: Ref = .{ .module = &module, .local = &local };
        const params: []const Ir.TypeId = switch (index) {
            0, 7 => &.{boolean},
            1, 5 => &.{string},
            2 => &.{reference},
            6 => &.{ string, boolean },
            8 => &.{float},
            else => &.{},
        };
        const result = switch (index) {
            1, 5 => uint,
            3, 8 => float,
            9 => try ir.internType(.void),
            else => boolean,
        };
        const expected = try ir.internType(.{ .function = .{ .params = params, .result = result } });
        try std.testing.expectEqual(expected, (try inferClosure(&module, &ir, ref, expected, ref.span())).?);
        if (index == 3) {
            const inferred = (try inferClosure(&module, &ir, ref, null, ref.span())).?;
            try std.testing.expectEqual(integer, ir.getType(inferred).?.function.result);
        }
        if (index == 8) {
            const inferred = (try inferClosure(&module, &ir, ref, null, ref.span())).?;
            const function = ir.getType(inferred).?.function;
            try std.testing.expectEqual(integer, function.params[0]);
            try std.testing.expectEqual(integer, function.result);
        }
        if (index == 0 or index == 7) {
            try std.testing.expect(try inferClosure(&module, &ir, ref, null, ref.span()) == null);
            try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_ambiguous, module.diagnostics.items[0].tag);
            module.diagnostics.clearRetainingCapacity();
        }
        if (index == 0) {
            const wrong = try ir.internType(.{ .function = .{ .params = &.{boolean}, .result = string } });
            try std.testing.expect(try inferClosure(&module, &ir, ref, wrong, ref.span()) == null);
            try std.testing.expectEqual(Module.Diagnostic.Tag.generic_function_conflict, module.diagnostics.items[0].tag);
            module.diagnostics.clearRetainingCapacity();
        }
        if (index == 3) {
            const args = [_]Argument{.{ .ty = null, .span = ref.span(), .template = ref }};
            // No-argument callback results remain soft in readonly probes.
            const get: Ref = .{ .module = &module, .id = module.lookup("get").? };
            try std.testing.expect(try probeResult(&module, &ir, get, &args, ref.span()) == null);
            try std.testing.expectEqual(integer, (try probeDefaultResult(&module, &ir, get, &args, ref.span())).?);
            try std.testing.expect(try probeResult(&module, &ir, get, &args, ref.span()) == null);
        }
        if (index == 1 or index == 2) {
            const apply: Ref = .{ .module = &module, .id = module.lookup("apply").? };
            const args = [_]Argument{
                .{ .ty = null, .span = ref.span(), .template = ref },
                .{ .ty = params[0], .span = ref.span() },
            };
            // The readonly probe must constrain the callback from the later
            // argument, but must not apply numeric fallback candidates.
            try std.testing.expectEqual(result, (try probeResult(&module, &ir, apply, &args, apply.span())).?);
            const bindings = (try infer(&module, &ir, apply, &args, null, apply.span())).?;
            defer allocator.free(bindings);
            try std.testing.expectEqual(params[0], bindings[0].ty);
            try std.testing.expectEqual(result, bindings[1].ty);
        }
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    }
}

const InferredReviewResult = enum { integer, uint, unit, nominal, ambiguous, invalid_parameter, established };

fn testInferredClosureReview(allocator: std.mem.Allocator, source: []const u8, result: InferredReviewResult) !void {
    var module = try Module.init(allocator, "inferred-review.nov", source);
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(source.len);
    const declarations = module.declarations.items.len;
    // These invariants also hold when an injected allocation failure abandons
    // materialization after an earlier nominal layout was interned.
    defer std.debug.assert(module.declarations.items.len == declarations);
    defer std.debug.assert(ir.functions.items.len == 0);
    defer std.debug.assert(ir.local_generic_instances.items.len == 0);
    const types = try allocator.alloc(?Ir.TypeId, declarations);
    defer allocator.free(types);
    @memset(types, null);
    if (result == .established) types[@backingInt(module.lookup("g").?)] = try ir.internType(.{ .function = .{ .params = &.{}, .result = try BodyChecker.defaultIntegerType(&ir) } });
    const ref: Ref = .{ .module = &module, .id = module.lookup("f").?, .types = types };
    const inferred = try inferClosure(&module, &ir, ref, null, ref.span());
    if (result == .ambiguous or result == .invalid_parameter) {
        try std.testing.expect(inferred == null);
        try std.testing.expectEqual(if (result == .ambiguous) Module.Diagnostic.Tag.generic_function_ambiguous else Module.Diagnostic.Tag.invalid_parameter_type, module.diagnostics.items[0].tag);
        return;
    }
    try std.testing.expect(inferred != null);
    const function = ir.getType(inferred.?).?.function;
    switch (result) {
        .integer, .established => try std.testing.expectEqual(try BodyChecker.defaultIntegerType(&ir), function.result),
        .uint => try std.testing.expectEqual(try ir.internType(.{ .integer = .{ .signedness = .unsigned, .bits = Ir.native_pointer_bits } }), function.result),
        .unit => try std.testing.expectEqual(try ir.internType(.void), function.result),
        .nominal => {
            try std.testing.expectEqual(function.params[0], function.result);
            try std.testing.expect(ir.getType(function.result).? == .record);
        },
        .ambiguous, .invalid_parameter => unreachable,
    }
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
}

test "inferred closures review readonly layouts forward calls deferred projections and terminal void under OOM" {
    for ([_]struct { source: []const u8, result: InferredReviewResult }{
        .{ .source = "let Box:(T:type)->type=struct{value:T,let method:(x:T)->T=x\n}\nlet f=(x:Box(int)){x}", .result = .nominal },
        .{ .source = "let g=(x:int){x+1}\nlet f=(x:int){return g(x)}", .result = .integer },
        .{ .source = "let f=(x:int){return g(x)}\nlet g=(x:int){x+1}", .result = .integer },
        .{ .source = "let g=(){}\nlet f=(){return g()}", .result = .unit },
        .{ .source = "let f=(){return g()}\nlet g=(){}", .result = .unit },
        .{ .source = "let both:(f:(`T)->`U,g:()->`T)->`U=f(g())\nlet f=(){both((x){@len(x)},(){\"abc\"})}", .result = .uint },
        .{ .source = "let both:(g:()->`T,f:(`T)->`U)->`U=f(g())\nlet f=(){both((){\"abc\"},(x){@len(x)})}", .result = .uint },
        .{ .source = "@[noreturn]\nlet f=(){@panic(\"bad\")}", .result = .unit },
        .{ .source = "let f=(){loop{}}", .result = .unit },
        .{ .source = "let f=(){return f()}", .result = .ambiguous },
        .{ .source = "let f=(){return g()}\nlet g=(){return f()}", .result = .ambiguous },
        .{ .source = "let f=(x:void){x}", .result = .invalid_parameter },
        .{ .source = "let f=(){return g()}\nlet g=(){missing}", .result = .established },
    }) |case| {
        try testInferredClosureReview(std.testing.allocator, case.source, case.result);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferredClosureReview, .{ case.source, case.result });
    }
}

fn testInferredClosureMutation(allocator: std.mem.Allocator, source: []const u8, unit_result: bool) !void {
    var module = try Module.init(allocator, "inferred-mutation.nov", source);
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(source.len);
    const ast = &module.source.ast;
    var buffer: [2]Ast.Node.Index = undefined;
    const statements = ast.fullBlock(&buffer, ast.declFunction(ast.rootDecls()[0]).?.body).?.ast.statements;
    const expression = ast.functionExpr(ast.decl(statements[1]).ast.init_node).?;
    const integer = try BodyChecker.defaultIntegerType(&ir);
    const local: LocalTemplate = .{ .proto = expression.proto.ast.proto_node, .body = expression.body, .captures = &.{.{ .name = "n", .ty = integer, .mutable = true }} };
    const ref: Ref = .{ .module = &module, .local = &local };
    const ty = (try inferClosure(&module, &ir, ref, null, ref.span())).?;
    try std.testing.expectEqual(if (unit_result) try ir.internType(.void) else integer, ir.getType(ty).?.function.result);
    for (ir.getType(ty).?.function.params) |param| try std.testing.expectEqual(integer, param);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(sema.lowering_complete);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
}

test "inferred closures infer mutable capture assignments without callback context under OOM" {
    for ([_]struct { source: []const u8, unit_result: bool = false }{
        .{ .source = "let main:()={let mut n:int=0\nlet next=(){n+=1\nn}\n@println(next())\n}" },
        .{ .source = "let main:()={let mut n:int=0\nlet next=(x:int){n+=x\nn}\n@println(next(1))\n}" },
        .{ .source = "let main:()={let mut n:int=0\nlet next=(x){n+=x\nn}\n@println(next(1))\n}" },
        .{ .source = "let main:()={let mut n:int=0\nlet next=(){n+=1}\nnext()\n}", .unit_result = true },
        .{ .source = "let main:()={let mut n:int=0\nlet next=(x){n=x}\nnext(1)\n}", .unit_result = true },
    }) |case| {
        try testInferredClosureMutation(std.testing.allocator, case.source, case.unit_result);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferredClosureMutation, .{ case.source, case.unit_result });
    }
}

test "inferred closures concrete signatures callback-first references defaults captures and OOM" {
    try testInferredClosureSignatures(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferredClosureSignatures, .{});
}

fn testZipInference(allocator: std.mem.Allocator, source: []const u8, result_type: Ir.Type) !void {
    var module = try Module.init(allocator, "zip-inference.nov", source);
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(source.len);
    const declarations = module.declarations.items.len;
    defer std.debug.assert(module.declarations.items.len == declarations);
    defer std.debug.assert(ir.functions.items.len == 0);
    defer std.debug.assert(ir.local_generic_instances.items.len == 0);
    if (module.source.ast.errors.len != 0) std.debug.print("zip parse: {s}\n{any}\n", .{ source, module.source.ast.errors });
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    const ref: Ref = .{ .module = &module, .id = module.lookup("f").? };
    const inferred = (try inferClosure(&module, &ir, ref, null, ref.span())).?;
    try std.testing.expectEqual(try ir.internType(result_type), ir.getType(inferred).?.function.result);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    const apply: Ref = .{ .module = &module, .id = module.lookup("apply").? };
    const args = [_]Argument{.{ .ty = null, .span = ref.span(), .template = ref }};
    const diagnostics = module.diagnostics.items.len;
    _ = try probeResult(&module, &ir, apply, &args, apply.span());
    try std.testing.expectEqual(try ir.internType(result_type), (try probeDefaultResult(&module, &ir, apply, &args, apply.span())).?);
    try std.testing.expectEqual(diagnostics, module.diagnostics.items.len);
}

test "zip solver inferred closure returns sources references indices and readonly OOM" {
    const uint: Ir.Type = .{ .integer = .{ .signedness = .unsigned, .bits = Ir.native_pointer_bits } };
    const int: Ir.Type = .{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } };
    for ([_]struct { source: []const u8, result: Ir.Type }{
        .{ .source = "let f=(){loop a,b in [true],[false] {return b}\ntrue}", .result = .boolean },
        .{ .source = "let f=(){loop a,b,i in \"é\",\"😀\",0.. {break b} else {'x'}}", .result = .rune },
        .{ .source = "let f=(){loop a,i in [true],0.. {break i} else {0}}", .result = uint },
        .{ .source = "let f=(){loop i,a in -1..,[true] {break i} else {0}}", .result = int },
        .{ .source = "let f=(){let r=0..=2\nloop a,i in [true],r {break i} else {0}}", .result = uint },
        .{ .source = "let f=(){let mut a=[true]\nlet b=[false]\nloop &x,&y,i in a,b,0.. {let write:(p:&mut bool)={}\nwrite(x)\nlet read:(p:&bool)->bool=p.*\nbreak read(y)} else {true}}", .result = .boolean },
        .{ .source = "let f=(){loop {loop a,b in [true],[false] {} else {break true}}}", .result = .boolean },
        .{ .source = "let f=(){loop a,b in {return true\n[false]},missing {let bad:bool=1\n}\nfalse}", .result = .boolean },
        .{ .source = "let f=(){loop a,b in [true],[false] {return true} else {return false}\nmissing}", .result = .boolean },
        .{ .source = "let f=(){let a=true\nloop a,b in [false],[true] {} else {a}}", .result = .boolean },
        .{ .source = "let f=(){let source=(){\"é\"}\nloop a,b in source(),[true] {break a} else {'x'}}", .result = .rune },
        .{ .source = "let f=(){loop {loop a,b in {break true},missing {}}}", .result = .boolean },
        .{ .source = "let f=(){loop a in \"é\" {break a} else {'x'}}", .result = .rune },
        .{ .source = "let f=(){loop a,b in 0..2,0..=1 {break a} else {0}}", .result = uint },
        .{ .source = "let f=(){let start:u8=1\nloop a,i in [true],start.. {break i} else {0}}", .result = .{ .integer = .{ .signedness = .unsigned, .bits = 8 } } },
        .{ .source = "let both:(f:(`T)->`U,g:()->`T)->`U=f(g())\nlet f=(){both((s){loop r,b in s,[true] {break r} else {'x'}},(){\"é\"})}", .result = .rune },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let apply:(f:()->`T)->`T=f()\n{s}", .{case.source});
        defer std.testing.allocator.free(source);
        try testZipInference(std.testing.allocator, source, case.result);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testZipInference, .{ source, case.result });
    }
}

test "iteration continuation solver preserves bindings terminal exits and readonly OOM" {
    for ([_]struct { source: []const u8, result: Ir.Type }{
        .{ .source = "let f=(){loop x in [true] : {break x} {} else {false}}", .result = .boolean },
        .{ .source = "let f=(){loop r,i in \"é\",0.. : {break r} {continue} else {'x'}}", .result = .rune },
        .{ .source = "let f=(){loop x in [true] : {return x} {} else {return false}\nmissing}", .result = .boolean },
        .{ .source = "let f=(){let mut a=[true]\nloop &x,i in a,0.. : {break x.*} {} else {false}}", .result = .boolean },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let apply:(f:()->`T)->`T=f()\n{s}", .{case.source});
        defer std.testing.allocator.free(source);
        try testZipInference(std.testing.allocator, source, case.result);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testZipInference, .{ source, case.result });
    }
}

fn testZipGenericArrays(allocator: std.mem.Allocator) !void {
    const source =
        \\let first:(a:[]`T,b:[]`U,f:(`T,`U)->`V,fallback:`V)->`V=loop x,y,i in a,b,0.. {break f(x,y)} else {fallback}
        \\let main:()={let result=first([true],["é"],(x,y){loop r,i in y,0.. {return x}
        \\false},false)
        \\let exact:bool=result
        \\}
    ;
    var module = try Module.init(allocator, "zip-generic.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "zip solver generic arrays and callback body results under OOM" {
    try testZipGenericArrays(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testZipGenericArrays, .{});
}

test "backtick contextual imported public aliases retain private template provenance and visibility under OOM" {
    for ([_][]const u8{ "lib.hidden", "lib.NS.hidden", "lib.G(uint).hidden", "lib.alias", "lib.NS.alias", "lib.G(uint).exposed" }, 0..) |expression, i| {
        try testContextualVisibility(std.testing.allocator, expression, i >= 3);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testContextualVisibility, .{ expression, i >= 3 });
    }
}
