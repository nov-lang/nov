const std = @import("std");
const TestAllocations = @import("TestAllocations.zig");
const string_literal = @import("string_literal.zig");
const Interpolation = @import("Interpolation.zig");
const Lowering = @import("Lowering.zig");
const Sema = @import("Sema.zig");
const Ast = @import("Ast.zig");
const Compilation = @import("Compilation.zig");
const Module = @import("Module.zig");
const Ir = @import("Ir.zig");
const Literal = @import("Literal.zig");
const TypeResolver = @import("TypeResolver.zig");
const GenericFunctions = @import("GenericFunctions.zig");
const isPrimitive = @import("primitives.zig").isPrimitive;

pub const Error = Ir.BuildError;
pub fn validateOperatorArgument(module: *Module, ir: *Ir, declaration: Module.Declaration) Error!bool {
    const argument = declaration.operator_arg orelse return true;
    const base = module.source.ast.nodes.items(.data)[argument].lhs;
    const resolved = try TypeResolver.resolveInScopeReadOnly(module, ir, base, declaration.container, declaration.concrete_type, declaration.function_bindings);
    if (resolved) |id| {
        const ty = ir.getType(id).?;
        if (ty == .enumeration) if (module.compilation) |comp|
            if (comp.isBuiltinOperator(ty.enumeration.source, ty.enumeration.identity)) return true;
    }
    try module.diagnostics.append(module.allocator, .{ .tag = .invalid_operator_declaration, .span = module.tokenSpan(module.source.ast.firstToken(argument)) });
    return false;
}

const Known = struct { ty: Ir.TypeId, annotation: ?Module.Span = null };
const LocalSpecialization = struct { bindings: []const Module.TypeBinding, ty: Ir.TypeId, function: ?Ir.FunctionId };
const TemplateCapture = struct { name: []const u8, binding: Binding };
pub const LexicalName = struct { name: []const u8, span: Module.Span };
const Template = struct {
    info: GenericFunctions.LocalTemplate,
    captures: []const TemplateCapture,

    // Definition-site names are retained for signature validation.
    lexical_names: []const LexicalName = &.{},
    layout: ?Ir.FunctionId = null,
    specializations: std.ArrayList(LocalSpecialization) = .empty,
    environment: ?Ir.ValueId = null,
    created: bool = false,
    environment_type: Ir.TypeId,
    name: ?[]const u8 = null,
};
const LoanOwner = struct { owner: Module.Span, origin: Module.Span };
const Binding = struct {
    known: Known,
    template: ?*Template = null,
    index: u32 = 0,
    initializer: ?Ast.Node.Index = null,
    mutable: bool = false,
    global: bool = false,
    slot: ?Ir.ValueId = null,
    value: ?Ir.ValueId = null,
    name_span: Module.Span,
    region: Ast.Node.Index = 0,
    borrowed: bool = false,
    // Stable slot identity for normal references; a raw capability for iterators.
    borrow: ?Ir.ValueId = null,
    // Only raw iterator loans have one fixed owner. Reference slots may select
    // any of these candidates; the IR proof tracks their actual CFG targets.
    loan_owner: ?LoanOwner = null,
    loan_owners: []const LoanOwner = &.{},
    reference_slot: bool = false,
};
// Bounds recursive checking/probing, not the iterative literal-grouping walk.
const max_recursive_depth = 128;

/// Canonical fallback shared with module-level inference; never use it during
/// the nondefaulting search for contextual or sibling constraints.
pub fn defaultIntegerType(ir: *Ir) Error!Ir.TypeId {
    return ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } });
}

pub fn defaultFloatType(ir: *Ir) Error!Ir.TypeId {
    return ir.internType(.{ .float = Ir.native_float_bits });
}

/// A soft range default, using the same grouping and negation rules as literal
/// checking. Failed speculative decodes leave diagnostics to ordinary checking.
pub fn rangeLiteralDefault(module: *Module, ir: *Ir, node: Ast.Node.Index) Error!?Ir.TypeId {
    const data = module.source.ast.nodes.items(.data)[node];
    const diagnostics_start = module.diagnostics.items.len;
    defer module.diagnostics.shrinkRetainingCapacity(diagnostics_start);
    var scratch = Ir.init(module.allocator);
    defer scratch.deinit();
    const wide = try scratch.internType(.{ .integer = .{ .signedness = .signed, .bits = 128 } });
    var negative = false;
    for ([_]Ast.Node.Index{ data.lhs, data.rhs }) |bound| {
        if (bound == 0) continue;
        switch (try Literal.check(module, &scratch, bound, wide, null)) {
            .constant => |id| negative = negative or scratch.getConstant(id).?.value.signed_integer < 0,
            else => return null,
        }
    }
    return try ir.internType(.{ .integer = .{ .signedness = if (negative) .signed else .unsigned, .bits = Ir.native_pointer_bits } });
}

/// Checks one function against the complete annotation table. Does not evaluate
/// operations, choose overflow behavior, or claim other declarations are checked.
/// Requires the complete, valid annotation table produced by Sema/TypeResolver.
/// The caller owns rollback of diagnostics and IR allocations on failure.
pub fn check(module: *Module, ir: *Ir, types: []const ?Ir.TypeId, id: Module.DeclId) Error!bool {
    return checkInner(module, ir, types, id, null, null);
}

/// Checks against a resizable semantic table, requesting concrete signatures
/// as references are encountered. Requested bodies are handled by Sema's queue.
pub fn checkDemand(module: *Module, sema: *Sema, id: Module.DeclId) Error!bool {
    return checkInner(module, &sema.ir, &.{}, id, null, sema);
}

/// Reuses the checked walk to emit values in callee/argument and operand order.
/// Source length and all requested function identities must already exist in IR.
pub fn lower(module: *Module, ir: *Ir, types: []const ?Ir.TypeId, constants: []const ?Ir.ConstId, functions: []const ?Ir.FunctionId, id: Module.DeclId) Error!bool {
    if (constants.len != types.len or functions.len != types.len) return error.InvalidFunctionId;
    var arena = std.heap.ArenaAllocator.init(module.allocator);
    defer arena.deinit();
    var emitter: Emitter = .{ .allocator = arena.allocator(), .constants = constants, .functions = functions };
    if (!try checkInner(module, ir, types, id, &emitter, null)) return false;
    const body_node = module.source.ast.declFunction(module.getDeclaration(id).?.node).?.body;
    const result = emitter.values.get(body_node) orelse return error.InvalidValueId;
    const function = functions[tableIndex(module, id)] orelse return error.InvalidFunctionId;
    const body: Ir.Body = .{ .instructions = emitter.instructions.items, .result = result };
    // Publish structurally valid bodies; the completed program owns borrow proof.
    try ir.verifyBodyStructure(function, body);
    try ir.publishFunctionBody(function, emitter.instructions.items, result);
    return true;
}

pub fn checkGlobalInitializer(module: *Module, sema: *Sema, id: Module.DeclId) Error!?Ir.TypeId {
    return globalInitializer(module, &sema.ir, &.{}, id, null, sema);
}

pub fn lowerGlobalInitializer(module: *Module, ir: *Ir, types: []const ?Ir.TypeId, constants: []const ?Ir.ConstId, functions: []const ?Ir.FunctionId, id: Module.DeclId, initializer: Ir.FunctionId) Error!bool {
    if (constants.len != types.len or functions.len != types.len) return error.InvalidFunctionId;
    var arena = std.heap.ArenaAllocator.init(module.allocator);
    defer arena.deinit();
    var emitter: Emitter = .{ .allocator = arena.allocator(), .constants = constants, .functions = functions };
    if (try globalInitializer(module, ir, types, id, &emitter, null) == null) return false;
    const node = module.source.ast.decl(module.getDeclaration(id).?.node).ast.init_node;
    try ir.publishFunctionBody(initializer, emitter.instructions.items, try emitter.value(node));
    return true;
}

// GlobalInitializers validates and orders the data-only initializer graph before
// this walk. Reuse ordinary expression typing and shared-handle transfers here.
fn globalInitializer(module: *Module, ir: *Ir, types: []const ?Ir.TypeId, id: Module.DeclId, emitter: ?*Emitter, sema: ?*Sema) Error!?Ir.TypeId {
    const declaration = module.getDeclaration(id) orelse return error.InvalidGlobal;
    const full = module.source.ast.decl(declaration.node).ast;
    var arena = std.heap.ArenaAllocator.init(module.allocator);
    defer arena.deinit();
    var context: Context = .{ .module = module, .ir = ir, .types = types, .emitter = emitter, .sema = sema, .template_allocator = arena.allocator(), .return_type = .{ .ty = try ir.internType(.void) } };
    defer context.bindings.deinit(module.allocator);
    defer context.locals.deinit(module.allocator);
    if (full.init_node == 0) return context.fail(.missing_initializer, declaration.node, null);
    const expected: ?Known = if (emitter != null) .{ .ty = types[tableIndex(module, id)].? } else if (full.type_node != 0) .{
        .ty = (try context.resolveType(full.type_node)) orelse return null,
        .annotation = module.tokenSpan(module.source.ast.firstToken(full.type_node)),
    } else try context.inferredArrayContext(full.init_node, full.is_mutable, 0);
    const ty = (try context.expression(full.init_node, expected, 0)) orelse return null;
    if (!Ir.isArrayElement(ir.getType(ty).?)) return context.fail(.unsupported_global_initializer, full.init_node, null);
    return ty;
}

fn tableIndex(module: *const Module, id: Module.DeclId) usize {
    if (module.compilation) |comp| return @backingInt(comp.declaration_ids.get(.{ .source = module.source.id, .local = id }).?);
    return @backingInt(id);
}

/// Reuse concrete read-only result probes before asking the constraint solver
/// to inspect a body. The checked lowering walk still validates every operation.
pub fn inferClosureType(module: *Module, ir: *Ir, ref: GenericFunctions.Ref, expected: ?Ir.TypeId, span: Module.Span) Error!?Ir.TypeId {
    if (module.closure_inference_depth >= max_recursive_depth) {
        try module.diagnostics.append(module.allocator, .{ .tag = .generic_function_limit, .span = span });
        return null;
    }
    for (module.closure_inference_stack[0..module.closure_inference_depth]) |proto| if (proto == ref.local.?.proto) {
        try module.diagnostics.append(module.allocator, .{ .tag = .generic_function_ambiguous, .span = span });
        return null;
    };
    module.closure_inference_stack[module.closure_inference_depth] = ref.local.?.proto;
    module.closure_inference_depth += 1;
    defer module.closure_inference_depth -= 1;
    var descriptor = ref.local.?.*;
    var query_ref = ref;
    query_ref.local = &descriptor;
    var concrete = expected;
    if (concrete == null) probe_result: {
        const ast = &module.source.ast;
        const proto = ast.fullFnProto(descriptor.proto).?;
        if (!proto.ast.infer_result) break :probe_result;
        var iterator = proto.iterate(ast);
        while (iterator.next()) |param| if (param.inferred) break :probe_result;
        // Explicit returns contribute constraints independently of the final
        // expression, so leave those signatures to the solver.
        if (descriptor.body == 0) break :probe_result;
        for (ast.tokens.items(.tag)[ast.firstToken(descriptor.body) .. ast.lastToken(descriptor.body) + 1]) |tag| if (tag == .keyword_return) break :probe_result;
        var arena = std.heap.ArenaAllocator.init(module.allocator);
        defer arena.deinit();
        var context: Context = .{ .module = module, .ir = ir, .types = ref.types, .template_allocator = arena.allocator(), .container = descriptor.container, .concrete_type = descriptor.concrete_type, .function_bindings = descriptor.outer_bindings, .type_captures = descriptor.captures, .probing = true, .return_type = .{ .ty = try ir.internType(.void) } };
        defer context.bindings.deinit(module.allocator);
        defer context.locals.deinit(module.allocator);
        const start = module.diagnostics.items.len;
        defer module.diagnostics.shrinkRetainingCapacity(start);
        var params: std.ArrayList(Ir.TypeId) = .empty;
        defer params.deinit(module.allocator);
        iterator = proto.iterate(ast);
        while (iterator.next()) |param| {
            const ty = (try context.resolveType(param.type_expr)) orelse break :probe_result;
            if (ir.getType(ty).? == .void) break :probe_result;
            try params.append(module.allocator, ty);
            if (param.name_token) |token| try context.bindParameter(ast.tokenSlice(token), @intCast(params.items.len - 1), .{ .ty = ty }, module.tokenSpan(token));
        }
        var capture_index = descriptor.captures.len;
        while (capture_index != 0) {
            capture_index -= 1;
            const capture = descriptor.captures[capture_index];
            if (context.bindings.contains(capture.name)) continue;
            var template: ?*Template = null;
            if (capture.template) |captured| if (captured.local) |local| {
                const copy = try arena.allocator().create(Template);
                copy.* = .{ .info = local.*, .captures = &.{}, .environment_type = try ir.internType(.void) };
                template = copy;
            };
            try context.bindings.put(module.allocator, capture.name, .{ .known = .{ .ty = capture.ty }, .name_span = span, .mutable = capture.mutable, .template = template });
        }
        const result = (try context.probe(descriptor.body, 0)) orelse (try context.probeDefault(descriptor.body, 0)) orelse break :probe_result;
        if (ir.getType(result.ty).? == .reference or ir.getType(result.ty).? == .array_view) break :probe_result;
        concrete = try ir.internType(.{ .function = .{ .params = params.items, .result = result.ty } });
    }
    if (concrete != null) descriptor.body = 0;
    return GenericFunctions.inferClosure(module, ir, query_ref, concrete, span);
}

const Emitter = struct {
    allocator: std.mem.Allocator,
    constants: []const ?Ir.ConstId,
    functions: []const ?Ir.FunctionId,
    instructions: std.ArrayList(Ir.Instruction) = .empty,
    values: std.AutoHashMapUnmanaged(Ast.Node.Index, Ir.ValueId) = .empty,
    dereferences: std.AutoHashMapUnmanaged(Ast.Node.Index, Ir.ValueId) = .empty,
    fn append(self: *Emitter, ty: Ir.TypeId, span: Ir.Span, op: Ir.Operation) Error!Ir.ValueId {
        if (self.instructions.items.len == std.math.maxInt(u32)) return error.TooManyEntries;
        const id: Ir.ValueId = @fromBackingInt(@intCast(self.instructions.items.len));
        try self.instructions.append(self.allocator, .{ .ty = ty, .span = span, .op = op });
        return id;
    }

    fn record(self: *Emitter, node: Ast.Node.Index, ty: Ir.TypeId, span: Ir.Span, op: Ir.Operation) Error!void {
        if (self.values.contains(node)) return;
        const id = try self.append(ty, span, op);
        try self.values.put(self.allocator, node, id);
    }

    fn value(self: *Emitter, node: Ast.Node.Index) Error!Ir.ValueId {
        return self.values.get(node) orelse error.InvalidValueId;
    }
};

fn checkInner(module: *Module, ir: *Ir, types: []const ?Ir.TypeId, id: Module.DeclId, emitter: ?*Emitter, sema: ?*Sema) Error!bool {
    if (sema == null and module.compilation == null and types.len != module.declarations.items.len) return error.InvalidTypeId;
    const declaration = module.getDeclaration(id) orelse return error.InvalidTypeId;
    const type_id = (if (sema) |analysis| try analysis.requestType(module, id) else types[tableIndex(module, id)]) orelse return false;
    const ty = ir.getType(type_id) orelse return error.InvalidTypeId;
    if (ty != .function) return error.InvalidTypeId;
    if (ir.getType(ty.function.result).? == .array_view) {
        try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_borrow, .span = declaration.name_span });
        return false;
    }
    if (declaration.is_test and (ty.function.params.len != 0 or ir.getType(ty.function.result).? != .void or declaration.noreturn)) {
        try module.diagnostics.append(module.allocator, .{ .tag = .invalid_test_signature, .span = declaration.name_span });
        return false;
    }
    const function = module.source.ast.declFunction(declaration.node) orelse return error.InvalidTypeId;
    const proto = module.source.ast.fullFnProto(function.proto_node) orelse return error.InvalidTypeId;
    if (proto.ast.params.len != ty.function.params.len) return error.InvalidTypeId;
    var template_arena = std.heap.ArenaAllocator.init(module.allocator);
    defer template_arena.deinit();
    var context: Context = .{ .template_allocator = template_arena.allocator(), .module = module, .ir = ir, .types = types, .emitter = emitter, .container = declaration.container, .concrete_type = declaration.concrete_type, .sema = sema, .function_bindings = declaration.function_bindings, .specialization_depth = declaration.specialization_depth };
    defer context.bindings.deinit(module.allocator);
    defer context.locals.deinit(module.allocator);
    var iterator = proto.iterate(&module.source.ast);
    var i: usize = 0;
    var valid = true;
    while (iterator.next()) |param| : (i += 1) {
        if (param.name_token) |token| {
            const name = module.source.ast.tokenSlice(token);
            const span = module.tokenSpan(token);
            if (context.bindings.contains(name) or isPrimitive(name)) {
                const related = context.conflict(name);
                try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_shadowing, .span = span, .related = related });
                valid = false;
                continue;
            }
            try context.bindParameter(name, @intCast(i), .{
                .ty = ty.function.params[i],
                .annotation = module.tokenSpan(module.source.ast.firstToken(param.type_expr)),
            }, span);
        }
    }
    if (!valid) return false;
    if (function.body == 0) {
        try module.diagnostics.append(module.allocator, .{ .tag = .missing_initializer, .span = declaration.name_span });
        return false;
    }
    if (declaration.noreturn) {
        const first = module.source.ast.firstToken(function.body);
        const last = module.source.ast.lastToken(function.body);
        returns: for (module.source.ast.tokens.items(.tag)[first .. last + 1], first..) |tag, token| {
            if (tag == .keyword_return) {
                // A nested function's returns do not return from this declaration.
                const ast = &module.source.ast;
                for (ast.nodes.items(.tag), 0..) |node_tag, index| {
                    const node: Ast.Node.Index = @intCast(index);
                    if (node_tag != .function_expr and node_tag != .decl) continue;
                    const start = ast.firstToken(node);
                    if (start <= first or start > token or ast.lastToken(node) < token) continue;
                    if (node_tag == .function_expr) continue :returns;
                    const nested = ast.declFunction(node) orelse continue;
                    var params = ast.fullFnProto(nested.proto_node).?.iterate(ast);
                    while (params.next()) |param| if (param.name_token != null) continue :returns;
                }
                try module.diagnostics.append(module.allocator, .{ .tag = .noreturn_return, .span = module.tokenSpan(@intCast(token)) });
                return false;
            }
        }
    }
    const annotation = module.tokenSpan(if (proto.ast.return_type) |node| module.source.ast.firstToken(node) else proto.lparen);
    context.return_type = .{ .ty = ty.function.result, .annotation = annotation };
    const checked = (try context.expression(function.body, .{ .ty = ty.function.result, .annotation = annotation }, 0)) != null;
    if (checked and declaration.noreturn and !context.terminated) {
        _ = try context.fail(.noreturn_completion, function.body, declaration.name_span);
        return false;
    }
    return checked;
}

/// Declaration restrictions independent of runtime storage and inference.
pub fn validateLocalSyntax(module: *Module, node: Ast.Node.Index, related: ?Module.Span) Error!bool {
    const ast = &module.source.ast;
    const decl = ast.decl(node).ast;
    const token = decl.let_token + 1 + @as(u32, @intFromBool(decl.is_mutable));
    const name = ast.tokenSlice(token);
    const tag: ?Module.Diagnostic.Tag = if (std.mem.startsWith(u8, name, "@\"")) .unsupported_name else if (related != null) .duplicate_name else if (isPrimitive(name)) .unsupported_shadowing else if (std.mem.eql(u8, name, "_")) .unsupported_local_declaration else if (decl.init_node == 0) .missing_initializer else null;
    if (tag) |failure| {
        try module.diagnostics.append(module.allocator, .{ .tag = failure, .span = if (failure == .unsupported_shadowing or failure == .duplicate_name) module.tokenSpan(token) else module.tokenSpan(ast.nodes.items(.main_token)[node]), .related = related });
        return false;
    }
    return true;
}

pub fn validateLocalType(module: *Module, ir: *const Ir, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
    const ast = &module.source.ast;
    const decl = ast.decl(node).ast;
    if (ir.getType(ty).? == .reference and ast.nodes.items(.tag)[decl.init_node] != .ref_of) {
        try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_borrow, .span = module.tokenSpan(ast.firstToken(decl.init_node)) });
        return false;
    }
    if (ir.getType(ty).? == .void and (decl.is_mutable or decl.type_node == 0)) {
        try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_local_declaration, .span = module.tokenSpan(ast.nodes.items(.main_token)[node]) });
        return false;
    }
    return true;
}

pub fn isReferenceRebind(ast: *const Ast, node: Ast.Node.Index) bool {
    return ast.nodes.items(.tag)[node] == .assign and ast.nodes.items(.tag)[ast.nodes.items(.data)[node].rhs] == .ref_of;
}

/// Closure/template parameter names inhabit the definition's lexical scope.
/// This checks names only, without resolving types or inspecting the body.
pub fn validateClosureParameterNames(module: *Module, proto_node: Ast.Node.Index, _: []const LexicalName) Error!bool {
    const ast = &module.source.ast;
    var names: std.StringHashMapUnmanaged(Module.Span) = .empty;
    defer names.deinit(module.allocator);
    var params = ast.fullFnProto(proto_node).?.iterate(ast);
    while (params.next()) |param| {
        const token = param.name_token orelse {
            try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_local_declaration, .span = module.tokenSpan(ast.firstToken(proto_node)) });
            return false;
        };
        const name = ast.tokenSlice(token);
        const span = module.tokenSpan(token);
        const entry = try names.getOrPut(module.allocator, name);
        if (entry.found_existing) {
            try module.diagnostics.append(module.allocator, .{ .tag = .duplicate_parameter, .span = span, .related = entry.value_ptr.* });
            return false;
        }
        entry.value_ptr.* = span;
        const issue: ?Module.Diagnostic.Tag = if (std.mem.startsWith(u8, name, "@\"")) .unsupported_name else if (isPrimitive(name)) .unsupported_shadowing else null;
        if (issue) |tag| {
            try module.diagnostics.append(module.allocator, .{ .tag = tag, .span = span });
            return false;
        }
    }
    return true;
}

pub fn unaryTypeIssue(ty: Ir.Type, tag: Ast.Node.Tag) ?Module.Diagnostic.Tag {
    if (ty != .integer and !(ty == .float and tag == .negation)) return .operator_not_supported;
    if (tag == .negation and ty == .integer and ty.integer.signedness == .unsigned) return .unsupported_body_expression;
    return null;
}

/// Shared union operand grammar. A single `.tag` is an enum payload, not a
/// named initializer. Type/payload compatibility is checked after inference.
pub fn unionOperand(module: *Module, node: Ast.Node.Index) Error!?Ast.Node.Index {
    const ast = &module.source.ast;
    const data = ast.nodes.items(.data)[node];
    if (ast.nodes.items(.tag)[node] == .array_access) return data.rhs;
    if (ast.nodes.items(.tag)[node] == .slice) {
        // Brackets parse ranges as slices even when the base is a variant.
        // Reuse the range expression, but never admit open range payloads.
        const range = ast.nodes.items(.data)[data.rhs];
        if (range.lhs != 0 and range.rhs != 0) return data.rhs;
        try module.diagnostics.append(module.allocator, .{ .tag = .invalid_union_constructor, .span = module.tokenSpan(ast.nodes.items(.main_token)[node]) });
        return null;
    }
    const fields = ast.fullStructInit(node).?.fields;
    if (fields.len == 0) return 0;
    if (fields.len == 1 and ast.nodes.items(.data)[fields[0]].rhs == 0 and ast.tokens.items(.tag)[ast.lastToken(fields[0]) + 1] != .comma) return fields[0];
    try module.diagnostics.append(module.allocator, .{ .tag = .invalid_union_constructor, .span = module.tokenSpan(ast.nodes.items(.main_token)[node]) });
    return null;
}

/// Reuse literal decoding and match rules without interning validation constants
/// in the real IR. Canonical type IDs are preserved in this disposable pool.
/// No expression bodies, converters, captures, or borrow operations run here.
pub const QueryValidation = struct {
    ir: Ir,

    pub fn init(source: *const Ir) Error!QueryValidation {
        var scratch = Ir.init(source.allocator);
        errdefer scratch.deinit();
        scratch.source_len = source.source_len;
        try scratch.source_lengths.appendSlice(scratch.allocator, source.source_lengths.items);
        // Preserve IDs even when nominal fields point forward. Anonymous layouts
        // use private nominal placeholders until every referenced ID exists.
        for (source.types.items, 0..) |original, index| {
            var ty = original;
            if (ty == .record) {
                ty.record.fields = &.{};
                if (ty.record.anonymous != .none) {
                    ty.record.anonymous = .none;
                    ty.record.identity = @intCast(index);
                    ty.record.source = @fromBackingInt(std.math.maxInt(u32));
                }
            }
            const id = try scratch.internType(ty);
            std.debug.assert(@backingInt(id) == index);
        }
        for (source.constants.items, 0..) |constant, index| {
            const id = try scratch.internConstant(constant);
            std.debug.assert(@backingInt(id) == index);
        }
        for (source.types.items, 0..) |ty, index| {
            if (ty != .record) continue;
            const fields = try scratch.allocator.dupe(Ir.Field, ty.record.fields);
            defer scratch.allocator.free(fields);

            try scratch.setRecordFields(@fromBackingInt(@intCast(index)), fields);
            scratch.types.items[index].record.anonymous = ty.record.anonymous;
            scratch.types.items[index].record.identity = ty.record.identity;
            scratch.types.items[index].record.source = ty.record.source;
        }
        return .{ .ir = scratch };
    }

    pub fn deinit(self: *QueryValidation) void {
        self.ir.deinit();
    }

    pub fn literal(self: *QueryValidation, module: *Module, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        return switch (try Literal.check(module, &self.ir, node, ty, null)) {
            .constant => true,
            .failed => false,
            .not_literal => false,
        };
    }

    pub fn stringSyntax(self: *QueryValidation, module: *Module, node: Ast.Node.Index) Error!bool {
        var context: Context = .{ .module = module, .ir = &self.ir, .types = &.{}, .probing = true, .string_syntax_only = true };
        return try context.stringInterpolation(node, null, 0) != null;
    }

    pub fn printArgument(self: *QueryValidation, module: *Module, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        var context: Context = .{ .module = module, .ir = &self.ir, .types = &.{}, .probing = true };
        var visited: Context.PrintableTypes = .empty;
        defer visited.deinit(module.allocator);
        return context.registerPrintable(node, ty, &visited, true);
    }

    pub fn operator(self: *QueryValidation, module: *Module, node: Ast.Node.Index, ty: Ir.TypeId, op: Module.Operator) Error!bool {
        const params = [_]Ir.TypeId{ ty, ty };
        return try self.operatorOperands(module, node, params[0..if (op == .neg) 1 else 2], op) != null;
    }

    pub fn operatorOperands(self: *QueryValidation, module: *Module, node: Ast.Node.Index, params: []const Ir.TypeId, op: Module.Operator) Error!?Ir.TypeId {
        var context: Context = .{ .module = module, .ir = &self.ir, .types = &.{}, .probing = true };
        const hook = (try context.checkOperatorOperands(node, params, op)) orelse return null;
        return self.ir.getType(hook.signature).?.function.result;
    }

    pub fn defaultType(self: *QueryValidation, module: *Module, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        var context: Context = .{ .module = module, .ir = &self.ir, .types = &.{}, .probing = true };
        return try context.defaultPlan(node, ty) != null;
    }

    pub fn ordered(self: *QueryValidation, module: *Module, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        var context: Context = .{ .module = module, .ir = &self.ir, .types = &.{}, .probing = true };
        return context.ordered(node, ty);
    }

    pub fn comparable(self: *QueryValidation, module: *Module, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        var context: Context = .{ .module = module, .ir = &self.ir, .types = &.{}, .probing = true };
        var visited: Context.PrintableTypes = .empty;
        defer visited.deinit(module.allocator);
        return context.registerComparable(node, ty, &visited);
    }

    pub fn enumOperand(self: *QueryValidation, module: *Module, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        return switch (try Literal.checkEnumToken(module, &self.ir, module.source.ast.nodes.items(.main_token)[node], ty, module.tokenSpan(module.source.ast.firstToken(node)), null)) {
            .constant => true,
            .failed => false,
            .not_literal => unreachable,
        };
    }

    pub fn printable(self: *QueryValidation, module: *Module, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        const scalar = self.ir.getType(ty).?;
        var context: Context = .{ .module = module, .ir = &self.ir, .types = &.{}, .probing = true };
        if (scalar != .boolean and scalar != .integer and scalar != .float and scalar != .string and scalar != .rune and scalar != .array and scalar != .array_view and scalar != .range and scalar != .record and scalar != .enumeration) {
            _ = try context.fail(.unsupported_interpolation_type, node, null);
            return false;
        }
        return self.printArgument(module, node, ty);
    }

    pub fn matchPatterns(self: *QueryValidation, module: *Module, node: Ast.Node.Index, types: []const Ir.TypeId) Error!bool {
        var context: Context = .{ .module = module, .ir = &self.ir, .types = &.{}, .probing = true };
        defer context.bindings.deinit(module.allocator);
        defer context.locals.deinit(module.allocator);
        const subjects = try module.allocator.alloc(Context.MatchSubject, types.len);
        defer module.allocator.free(subjects);
        for (types, subjects) |ty, *subject| subject.* = .{ .ty = ty, .value = null };
        if (try context.validateMatchPatterns(node, subjects, 0) == null) return false;
        const ast = &module.source.ast;
        for (ast.fullMatch(node).?.ast.cases) |case| {
            const prong = ast.fullMatchCase(case).?.ast;
            const scope = context.locals.items.len;
            defer context.restoreScope(scope);
            if (!try context.bindMatchCapture(prong, subjects)) return false;
            if (prong.values.len == 1 and context.wildcard(prong.values[0])) continue;
            for (prong.values, subjects) |pattern, subject| {
                if (try context.matchPattern(pattern, subject, 0) == null) return false;
            }
        }
        return true;
    }
};

const Context = struct {
    const Reservation = struct { owner: Module.Span, origin: Module.Span, parent: ?*const Reservation, reads_allowed: bool = false, iteration: bool = false, snapshot: bool = false };
    const LoopContext = struct { allows_value: bool, result: ?Known, valued_break: bool = false, has_break: bool = false };

    module: *Module,
    ir: *Ir,
    types: []const ?Ir.TypeId,
    sema: ?*Sema = null,
    emitter: ?*Emitter = null,
    container: ?Module.DeclId = null,
    concrete_type: ?u32 = null,
    function_bindings: []const Module.TypeBinding = &.{},
    // Type-query metadata retains template identity without runtime captures.
    type_captures: []const GenericFunctions.Capture = &.{},
    specialization_depth: usize = 0,
    probing: bool = false,
    string_syntax_only: bool = false,
    defaulting: bool = false,
    float_defaults_only: bool = false,
    default_probe_active: bool = false,
    return_type: Known = undefined,
    // Termination is independent of the contextual value type. A terminal
    // expression has no merge value, and enclosing expressions alias its exit.
    terminated: bool = false,
    terminal: ?Ir.ValueId = null,
    loop_context: ?*LoopContext = null,
    bindings: std.StringHashMapUnmanaged(Binding) = .empty,
    locals: std.ArrayList(struct { name: []const u8, previous: ?Binding }) = .empty,
    scope_start: usize = 0,
    region: Ast.Node.Index = 0,
    borrow_base: ?Ast.Node.Index = null,
    projection_base: ?Ast.Node.Index = null,
    len_projection_tails: ?*const std.AutoHashMapUnmanaged(Ast.Node.Index, void) = null,
    reservation: ?*const Reservation = null,
    parent: ?*Context = null,
    template_allocator: ?std.mem.Allocator = null,
    specializing: ?*Template = null,
    lexical_names: []const LexicalName = &.{},
    captures: std.ArrayList(Ir.Capture) = .empty,
    capture_names: std.ArrayList([]const u8) = .empty,
    capture_values: std.ArrayList(Ir.ValueId) = .empty,
    captured_bindings: std.ArrayList(Binding) = .empty,

    fn appendTypeCaptures(self: *Context, captures: *std.ArrayList(GenericFunctions.Capture), allocator: std.mem.Allocator) Error!void {
        if (self.parent) |parent| try parent.appendTypeCaptures(captures, allocator);
        try captures.appendSlice(allocator, self.type_captures);
        for (self.capture_names.items, self.captured_bindings.items) |name, binding| try captures.append(allocator, .{
            .name = name,
            .ty = binding.known.ty,
            .mutable = binding.mutable,
            .template = if (binding.template) |template| .{ .module = self.module, .local = &template.info } else null,
        });
        var iterator = self.bindings.iterator();
        while (iterator.next()) |entry| try captures.append(allocator, .{
            .name = entry.key_ptr.*,
            .ty = entry.value_ptr.known.ty,
            .mutable = entry.value_ptr.mutable,
            .template = if (entry.value_ptr.template) |template| .{ .module = self.module, .local = &template.info } else null,
        });
    }

    fn appendGlobalTypes(self: *Context, values: *std.ArrayList(TypeResolver.ValueBinding)) Error!void {
        // Frozen semantic tables contain the actual defaulted global types.
        // Do not request values or run inference merely to answer a type query.
        for (self.module.declarations.items, 0..) |decl, index| {
            if (decl.is_type_alias or decl.is_generic or decl.is_namespace or decl.container != null) continue;
            const id: Module.DeclId = @fromBackingInt(@intCast(index));
            const ty = if (self.sema) |analysis| blk: {
                const entry_index = analysis.entryIndex(self.module, id);
                break :blk if (entry_index < analysis.entries.len) analysis.entries[entry_index].type_id else null;
            } else blk: {
                const entry_index = tableIndex(self.module, id);
                break :blk if (entry_index < self.types.len) self.types[entry_index] else null;
            };
            if (ty) |known| try values.append(self.module.allocator, .{ .name = decl.name, .ty = known, .global = id, .mutable = self.module.source.ast.decl(decl.node).ast.is_mutable });
        }
    }

    fn resolveType(self: *Context, node: Ast.Node.Index) Error!?Ir.TypeId {
        var values: std.ArrayList(TypeResolver.ValueBinding) = .empty;
        defer values.deinit(self.module.allocator);
        try self.appendGlobalTypes(&values);
        var captures: std.ArrayList(GenericFunctions.Capture) = .empty;
        defer captures.deinit(self.module.allocator);
        if (self.specializing) |template| {
            try captures.appendSlice(self.module.allocator, template.info.captures);
        } else try self.appendTypeCaptures(&captures, self.module.allocator);
        // A template's carrier signature is an implementation detail, not its
        // value type. Diagnose before filtering so lookup cannot fall through.
        const ast = &self.module.source.ast;
        for (ast.nodes.items(.tag), 0..) |tag, index| {
            if (tag != .call and tag != .call_one) continue;
            const query: Ast.Node.Index = @intCast(index);
            if (ast.firstToken(query) < ast.firstToken(node) or ast.lastToken(query) > ast.lastToken(node)) continue;
            const call = ast.fullCall(query).?;
            if (ast.nodes.items(.tag)[call.ast.fn_expr] != .builtin_literal or
                !std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@TypeOf") or call.ast.args.len != 1) continue;
            const operand = call.ast.args[0];
            if (ast.nodes.items(.tag)[operand] != .identifier) continue;
            const name = ast.tokenSlice(ast.firstToken(operand));
            var i = captures.items.len;
            while (i != 0) {
                i -= 1;
                const capture = captures.items[i];
                if (!std.mem.eql(u8, capture.name, name)) continue;
                if (capture.template != null) return self.fail(.not_a_value, operand, null);
                break;
            }
        }
        for (captures.items) |capture| {
            try values.append(self.module.allocator, .{ .name = capture.name, .ty = capture.ty, .mutable = capture.mutable, .template = capture.template });
        }
        return TypeResolver.resolveInScopeWithCaptures(self.module, self.ir, node, self.container, self.concrete_type, self.function_bindings, values.items, captures.items, !self.probing);
    }

    fn inTypeQuery(ast: *const Ast, token: Ast.TokenIndex) bool {
        for (ast.nodes.items(.tag), 0..) |tag, index| {
            if (tag != .call and tag != .call_one) continue;
            const call = ast.fullCall(@intCast(index)).?;
            if (!std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@TypeOf")) continue;
            for (call.ast.args) |arg| if (token >= ast.firstToken(arg) and token <= ast.lastToken(arg)) return true;
        }
        return false;
    }

    fn hasUnboundSignatureVariables(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        for (ast.tokens.items(.tag)[ast.firstToken(node) .. ast.lastToken(node) + 1], ast.firstToken(node)..) |tag, token| {
            if (tag != .type_variable) continue;
            const name = ast.tokenSlice(@intCast(token));
            for (self.function_bindings) |binding| {
                if (std.mem.eql(u8, binding.name, name)) break;
            } else return true;
        }
        return false;
    }

    fn ownBinding(self: *Context, name: []const u8) ?Binding {
        if (self.bindings.get(name)) |binding| return binding;
        for (self.capture_names.items, self.captured_bindings.items) |captured, binding| {
            if (std.mem.eql(u8, captured, name)) return binding;
        }
        return null;
    }

    fn lookupBinding(self: *Context, name: []const u8) ?Binding {
        return self.ownBinding(name) orelse if (self.parent) |parent| parent.lookupBinding(name) else null;
    }

    fn captureBinding(self: *Context, name: []const u8, node: Ast.Node.Index) Error!?Binding {
        if (self.ownBinding(name)) |binding| return binding;
        const parent = self.parent orelse return null;
        const outer = (try parent.captureBinding(name, node)) orelse return null;
        if (outer.borrowed or self.ir.getType(outer.known.ty).? == .array_view) {
            _ = try self.fail(.unsupported_borrow, node, outer.name_span);
            return null;
        }
        if (parent.reservedOrigin(outer.name_span)) |origin| {
            _ = try self.fail(.borrow_conflict, node, origin);
            return null;
        }
        const index: u32 = @intCast(self.captures.items.len);
        try self.captures.append(self.module.allocator, .{ .ty = outer.known.ty, .mutable = outer.mutable, .environment_layout = if (outer.template) |t| t.layout else null });
        try self.capture_names.append(self.module.allocator, name);
        var binding: Binding = .{ .known = outer.known, .name_span = outer.name_span, .mutable = outer.mutable, .template = outer.template };
        if (self.emitter) |emitter| {
            const source = parent.emitter.?;
            const value = if (outer.mutable) blk: {
                const slot = outer.slot orelse return error.InvalidValueId;
                source.instructions.items[@backingInt(slot)].boxed = true;
                break :blk slot;
            } else blk: {
                const value = if (outer.slot) |slot|
                    try source.append(outer.known.ty, outer.name_span, .{ .local_load = slot })
                else if (outer.value) |value| value else if (outer.initializer) |initializer| try source.value(initializer) else try source.append(outer.known.ty, outer.name_span, .{ .parameter = outer.index });
                break :blk value;
            };
            try self.capture_values.append(self.module.allocator, value);
            const captured = try emitter.append(outer.known.ty, self.irSpan(node), if (outer.mutable) .{ .capture_cell = index } else .{ .capture_value = index });
            if (outer.mutable) {
                emitter.instructions.items[@backingInt(captured)].boxed = true;
                binding.slot = captured;
            } else if (self.ir.getType(outer.known.ty).? == .void) {
                binding.value = captured;
            } else {
                binding.slot = try emitter.append(outer.known.ty, self.irSpan(node), .{ .local_slot = captured });
            }
        }
        try self.captured_bindings.append(self.module.allocator, binding);
        return binding;
    }

    fn templateDescriptor(self: *Context, proto: Ast.Node.Index, body: Ast.Node.Index) Error!*Template {
        const allocator = self.template_allocator orelse return error.InvalidOperation;
        var captures: std.ArrayList(GenericFunctions.Capture) = .empty;
        try self.appendTypeCaptures(&captures, allocator);
        const template = try allocator.create(Template);
        template.* = .{ .info = .{ .proto = proto, .body = body, .outer_bindings = self.function_bindings, .captures = captures.items, .container = self.container, .concrete_type = self.concrete_type }, .captures = &.{}, .environment_type = undefined };
        return template;
    }

    fn lexicalNames(self: *Context, allocator: std.mem.Allocator) Error![]const LexicalName {
        var names: std.ArrayList(LexicalName) = .empty;
        var scope: ?*Context = self;
        while (scope) |context| : (scope = context.parent) {
            var bindings = context.bindings.iterator();
            while (bindings.next()) |entry| {
                try names.append(allocator, .{ .name = entry.key_ptr.*, .span = entry.value_ptr.name_span });
            }
            try names.appendSlice(allocator, context.lexical_names);
        }
        return names.items;
    }

    fn lexicalConflict(self: *Context, name: []const u8) ?Module.Span {
        for (self.lexical_names) |binding| if (std.mem.eql(u8, binding.name, name)) return binding.span;
        return if (self.parent) |parent| parent.lexicalConflict(name) else null;
    }

    fn parameterNamed(ast: *const Ast, proto: Ast.Node.Index, name: []const u8) bool {
        var params = ast.fullFnProto(proto).?.iterate(ast);
        while (params.next()) |param| {
            if (param.name_token) |token| if (std.mem.eql(u8, ast.tokenSlice(token), name)) return true;
        }
        return false;
    }

    fn containsToken(ast: *const Ast, node: Ast.Node.Index, token: Ast.TokenIndex) bool {
        return node != 0 and ast.firstToken(node) <= token and token <= ast.lastToken(node);
    }

    fn templateBindsName(ast: *const Ast, proto: Ast.Node.Index, body: Ast.Node.Index, token: Ast.TokenIndex, name: []const u8) bool {
        if (parameterNamed(ast, proto, name)) return true;
        for (ast.nodes.items(.tag), 0..) |tag, index| {
            const node: Ast.Node.Index = @intCast(index);
            if (ast.firstToken(node) < ast.firstToken(body) or !containsToken(ast, node, token)) continue;
            switch (tag) {
                .block, .block_two, .block_newline, .block_two_newline => {
                    var buffer: [2]Ast.Node.Index = undefined;
                    for (ast.fullBlock(&buffer, node).?.ast.statements) |statement| {
                        if (ast.nodes.items(.tag)[statement] != .decl or ast.lastToken(statement) >= token) continue;
                        const decl = ast.decl(statement).ast;
                        const name_token = decl.let_token + 1 + @as(u32, @intFromBool(decl.is_mutable));
                        if (std.mem.eql(u8, ast.tokenSlice(name_token), name)) return true;
                    }
                },
                .function_expr => {
                    const data = ast.nodes.items(.data)[node];
                    if (containsToken(ast, data.rhs, token) and parameterNamed(ast, data.lhs, name)) return true;
                },
                .decl => if (ast.declFunction(node)) |function| {
                    if (containsToken(ast, function.body, token) and parameterNamed(ast, function.proto_node, name)) return true;
                },
                .loop_range => {
                    const loop = ast.fullLoop(node).?;
                    if (!containsToken(ast, loop.body, token) and !containsToken(ast, loop.continuation, token)) continue;
                    for (ast.iterationBindings(node)) |binding| {
                        const target = if (ast.nodes.items(.tag)[binding] == .ref_of) ast.nodes.items(.data)[binding].rhs else binding;
                        if (std.mem.eql(u8, ast.tokenSlice(ast.firstToken(target)), name)) return true;
                    }
                },
                .match_case, .match_case_one => {
                    const prong = ast.fullMatchCase(node).?.ast;
                    if (prong.capture_token) |capture| {
                        if (containsToken(ast, prong.target_expr, token) and std.mem.eql(u8, ast.tokenSlice(capture), name)) return true;
                    }
                },
                else => {},
            }
        }
        return false;
    }

    fn createTemplate(self: *Context, node: Ast.Node.Index, proto: Ast.Node.Index, body: Ast.Node.Index) Error!?*Template {
        const allocator = self.template_allocator orelse return error.InvalidOperation;
        const ast = &self.module.source.ast;
        var arena = std.heap.ArenaAllocator.init(self.module.allocator);
        defer arena.deinit();
        var emitter: Emitter = .{ .allocator = arena.allocator(), .constants = if (self.emitter) |e| e.constants else &.{}, .functions = if (self.emitter) |e| e.functions else &.{} };
        var child: Context = .{ .module = self.module, .ir = self.ir, .types = self.types, .parent = self, .emitter = if (self.emitter != null) &emitter else null };
        defer child.bindings.deinit(self.module.allocator);
        defer child.captures.deinit(self.module.allocator);
        defer child.capture_names.deinit(self.module.allocator);
        defer child.capture_values.deinit(self.module.allocator);
        defer child.captured_bindings.deinit(self.module.allocator);
        // Capture free uses only; declarations hide outer names after their
        // initializers, and nested function parameters hide them in their bodies.
        if (!try validateClosureParameterNames(self.module, proto, &.{})) return null;
        const first = ast.firstToken(body);
        const last = ast.lastToken(body);
        for (ast.nodes.items(.tag), 0..) |tag, index| {
            const candidate: Ast.Node.Index = @intCast(index);
            if (tag != .identifier) continue;
            const token = ast.firstToken(candidate);
            if (token < first or token > last or inTypeQuery(ast, token)) continue;
            const name = ast.tokenSlice(token);
            if (self.lookupBinding(name) == null or templateBindsName(ast, proto, body, token, name)) continue;
            if (try child.captureBinding(name, candidate) == null) return null;
        }
        const template = try allocator.create(Template);
        const captures = try allocator.alloc(TemplateCapture, child.capture_names.items.len);
        var inference_captures: std.ArrayList(GenericFunctions.Capture) = .empty;
        try self.appendTypeCaptures(&inference_captures, allocator);
        for (child.capture_names.items, captures) |name, *capture| {
            capture.* = .{ .name = name, .binding = self.lookupBinding(name).? };
        }
        const unit = try self.ir.internType(.void);
        const carrier_type = try self.ir.internType(.{ .function = .{ .params = &.{}, .result = unit } });
        template.* = .{ .created = true, .info = .{ .proto = proto, .body = body, .outer_bindings = try allocator.dupe(Module.TypeBinding, self.function_bindings), .captures = inference_captures.items, .container = self.container, .concrete_type = self.concrete_type }, .captures = captures, .lexical_names = try self.lexicalNames(allocator), .environment_type = carrier_type };
        if (self.emitter) |outer| {
            const name = try std.fmt.allocPrint(arena.allocator(), "$template{d}", .{self.ir.functions.items.len});
            const id = try self.ir.addFunction(name, carrier_type, self.irSpan(node));
            template.layout = id;
            self.ir.functions.items[@backingInt(id)].is_closure = true;
            self.ir.functions.items[@backingInt(id)].captures = try self.ir.allocator.dupe(Ir.Capture, child.captures.items);
            const value = try emitter.append(unit, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = unit, .value = .void }) });
            try self.ir.publishFunctionBody(id, emitter.instructions.items, value);
            try outer.record(node, carrier_type, self.irSpan(node), .{ .closure_init = .{ .function = id, .captures = try outer.allocator.dupe(Ir.ValueId, child.capture_values.items) } });
            template.environment = try outer.value(node);
        }
        return template;
    }

    fn templateEnvironment(self: *Context, template: *Template, node: Ast.Node.Index) Error!?Ir.ValueId {
        if (template.name) |name| {
            const binding = (try self.captureBinding(name, node)) orelse return null;
            const emitter = self.emitter orelse return null;
            if (binding.slot) |slot| return try emitter.append(binding.known.ty, self.irSpan(node), .{ .local_load = slot });
            if (binding.value) |value| return value;
            if (binding.initializer) |initializer| return try emitter.value(initializer);
            return null;
        }
        return template.environment;
    }

    fn registerLocalDemand(self: *Context, node: Ast.Node.Index, template: *Template, bindings: []const Module.TypeBinding) Error!bool {
        const origin = self.module.tokenSpan(self.module.source.ast.firstToken(template.info.proto));
        var count: usize = 0;
        for (self.ir.local_generic_instances.items) |instance| {
            if (instance.span.source != origin.source) continue;
            count += 1;
            if (instance.span.start != origin.start or instance.outer.len != template.info.outer_bindings.len or instance.arguments.len != bindings.len) continue;
            var equal = true;
            for (instance.outer, template.info.outer_bindings) |a, b| if (a != b.ty) {
                equal = false;
                break;
            };
            for (instance.arguments, bindings) |a, b| if (a != b.ty) {
                equal = false;
                break;
            };
            if (equal) return true;
        }
        for (self.module.declarations.items) |decl| if (decl.function_template != null) {
            count += 1;
        };
        if (count >= GenericFunctions.max_specializations) {
            _ = try self.fail(.generic_function_limit, node, origin);
            return false;
        }
        const outer = try self.ir.allocator.alloc(Ir.TypeId, template.info.outer_bindings.len);
        errdefer self.ir.allocator.free(outer);
        const arguments = try self.ir.allocator.alloc(Ir.TypeId, bindings.len);
        errdefer self.ir.allocator.free(arguments);
        for (outer, template.info.outer_bindings) |*out, binding| out.* = binding.ty;
        for (arguments, bindings) |*out, binding| out.* = binding.ty;
        try self.ir.local_generic_instances.append(self.ir.allocator, .{ .span = origin, .outer = outer, .arguments = arguments });
        return true;
    }

    fn specializeLocal(self: *Context, node: Ast.Node.Index, ref: GenericFunctions.Ref, bindings: []const Module.TypeBinding, expected: ?Known) Error!?Ir.TypeId {
        if (self.specialization_depth >= GenericFunctions.max_specialization_depth) return self.fail(.generic_function_limit, node, ref.span());
        const template: *Template = @constCast(@fieldParentPtr("info", ref.local.?));
        if (template.name) |name| {
            if (try self.captureBinding(name, node) == null) return null;
        }
        for (template.specializations.items) |entry| {
            if (entry.bindings.len != bindings.len) continue;
            var equal = true;
            for (entry.bindings, bindings) |a, b| if (a.ty != b.ty) {
                equal = false;
                break;
            };
            if (!equal) continue;
            if (try self.fit(entry.ty, expected, node) == null) return null;
            if (self.emitter) |emitter| {
                const env = (try self.templateEnvironment(template, node)) orelse return null;
                try emitter.record(node, entry.ty, self.irSpan(node), .{ .closure_specialize = .{ .function = entry.function orelse return error.InvalidFunctionId, .environment = env } });
            }
            return entry.ty;
        }
        if (!try self.registerLocalDemand(node, template, bindings)) return null;
        const old_bindings = self.function_bindings;
        const old_specializing = self.specializing;
        const old_container = self.container;
        const old_concrete_type = self.concrete_type;
        self.container = template.info.container;
        self.concrete_type = template.info.concrete_type;
        self.function_bindings = bindings;
        self.specializing = template;
        self.specialization_depth += 1;
        defer {
            self.function_bindings = old_bindings;
            self.specializing = old_specializing;
            self.container = old_container;
            self.concrete_type = old_concrete_type;
            self.specialization_depth -= 1;
        }
        const ty = (try self.functionBody(node, template.info.proto, template.info.body, expected, 0)) orelse return null;
        const function = if (self.emitter) |emitter| emitter.instructions.items[@backingInt(try emitter.value(node))].op.closure_specialize.function else null;
        if (self.emitter == null and template.environment != null) return ty;
        const allocator = self.template_allocator.?;
        try template.specializations.append(allocator, .{ .bindings = try allocator.dupe(Module.TypeBinding, bindings), .ty = ty, .function = function });
        return ty;
    }

    fn functionExpression(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const data = self.module.source.ast.nodes.items(.data)[node];
        return self.functionBody(node, data.lhs, data.rhs, expected, depth);
    }

    fn functionBody(self: *Context, node: Ast.Node.Index, proto_node: Ast.Node.Index, body_node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const function = .{ .proto = ast.fullFnProto(proto_node).?, .body = body_node };
        if (self.hasUnboundSignatureVariables(proto_node)) {
            const template = (try self.createTemplate(node, proto_node, body_node)) orelse return null;
            return self.genericValue(node, .{ .module = self.module, .local = &template.info }, expected);
        }
        const ty = (if (TypeResolver.hasInferredSignature(ast, proto_node)) blk: {
            const template = try self.templateDescriptor(proto_node, body_node);
            break :blk try inferClosureType(self.module, self.ir, self.inferenceReference(.{ .module = self.module, .local = &template.info }), if (expected) |want| want.ty else null, self.span(node));
        } else try self.resolveType(function.proto.ast.proto_node)) orelse return null;
        if (self.ir.getType(self.ir.getType(ty).?.function.result).? == .array_view) return self.fail(.unsupported_borrow, node, null);
        if (self.ir.getType(self.ir.getType(ty).?.function.result).? == .reference) return self.fail(.borrow_escape, node, null);
        if (try self.fit(ty, expected, node) == null) return null;
        // Pool growth while checking nested bodies must not invalidate signatures.
        const signature = self.ir.getType(ty).?.function;
        var arena = std.heap.ArenaAllocator.init(self.module.allocator);
        defer arena.deinit();
        var emitter: Emitter = .{ .allocator = arena.allocator(), .constants = if (self.emitter) |e| e.constants else &.{}, .functions = if (self.emitter) |e| e.functions else &.{} };
        var child: Context = .{ .template_allocator = self.template_allocator, .module = self.module, .ir = self.ir, .types = self.types, .sema = self.sema, .container = self.container, .concrete_type = self.concrete_type, .parent = if (self.specializing == null) self else null, .lexical_names = if (self.specializing) |template| template.lexical_names else &.{}, .emitter = null, .function_bindings = self.function_bindings, .specialization_depth = self.specialization_depth, .return_type = .{ .ty = signature.result } };
        defer child.bindings.deinit(self.module.allocator);
        defer child.locals.deinit(self.module.allocator);
        defer child.captures.deinit(self.module.allocator);
        defer child.capture_names.deinit(self.module.allocator);
        defer child.capture_values.deinit(self.module.allocator);
        defer child.captured_bindings.deinit(self.module.allocator);
        const parameter_scope = if (self.specializing) |template| template.lexical_names else try self.lexicalNames(arena.allocator());
        if (!try validateClosureParameterNames(self.module, proto_node, parameter_scope)) return null;
        var iterator = function.proto.iterate(ast);
        var index: u32 = 0;
        while (iterator.next()) |param| : (index += 1) {
            const token = param.name_token orelse {
                return self.fail(.unsupported_local_declaration, node, null);
            };
            const name = ast.tokenSlice(token);
            if (child.bindings.contains(name) or isPrimitive(name)) return self.fail(.unsupported_shadowing, node, child.conflict(name));
            const param_span = self.module.tokenSpan(token);
            child.emitter = if (self.specializing != null and self.emitter != null) &emitter else null;
            try child.bindParameter(name, index, .{ .ty = signature.params[index] }, param_span);
        }
        if (self.specializing) |template| {
            child.type_captures = template.info.captures;
            child.emitter = if (self.emitter != null) &emitter else null;
            for (template.captures, 0..) |capture, capture_index| {
                var binding = capture.binding;
                binding.initializer = null;
                binding.slot = null;
                binding.value = null;
                try child.captures.append(self.module.allocator, .{ .ty = binding.known.ty, .mutable = binding.mutable, .environment_layout = if (binding.template) |t| t.layout else null });
                if (child.emitter != null) {
                    const value = try emitter.append(binding.known.ty, binding.name_span, if (binding.mutable) .{ .capture_cell = @intCast(capture_index) } else .{ .capture_value = @intCast(capture_index) });
                    if (binding.mutable) {
                        emitter.instructions.items[@backingInt(value)].boxed = true;
                        binding.slot = value;
                    } else if (try self.ir.needsArrayCopy(binding.known.ty)) {
                        binding.slot = try emitter.append(binding.known.ty, binding.name_span, .{ .local_slot = value });
                    } else binding.value = value;
                }
                try child.capture_names.append(self.module.allocator, capture.name);
                try child.captured_bindings.append(self.module.allocator, binding);
            }
            // Only the captured lexical scope is available to a specialization.
            child.parent = null;
        } else if (self.emitter != null) {
            // Discover lexical free bindings without emitting private-region reads.
            // Entry captures then dominate the entire body, including nested closures.
            child.emitter = null;
            if (try child.expression(function.body, .{ .ty = signature.result }, depth + 1) == null) return null;
            const names = try arena.allocator().dupe([]const u8, child.capture_names.items);
            child.bindings.clearRetainingCapacity();
            child.locals.clearRetainingCapacity();
            child.captures.clearRetainingCapacity();
            child.capture_names.clearRetainingCapacity();
            child.captured_bindings.clearRetainingCapacity();
            child.terminated = false;
            child.terminal = null;
            child.emitter = &emitter;
            iterator = function.proto.iterate(ast);
            index = 0;
            while (iterator.next()) |param| : (index += 1) {
                const token = param.name_token.?;
                const name = ast.tokenSlice(token);
                const param_span = self.module.tokenSpan(token);
                try child.bindParameter(name, index, .{ .ty = signature.params[index] }, param_span);
            }
            for (names) |name| if (try child.captureBinding(name, node) == null) return null;
        }
        if (try child.expression(function.body, .{ .ty = signature.result }, depth + 1) == null) return null;
        if (self.emitter) |outer| {
            const name = try std.fmt.allocPrint(arena.allocator(), "$closure{d}", .{self.ir.functions.items.len});
            const id = try self.ir.addFunction(name, ty, self.irSpan(node));
            const captures = try self.ir.allocator.dupe(Ir.Capture, child.captures.items);
            self.ir.functions.items[@backingInt(id)].captures = captures;
            self.ir.functions.items[@backingInt(id)].is_closure = true;
            self.ir.functions.items[@backingInt(id)].environment_layout = if (self.specializing) |template| template.layout else null;
            try self.ir.verifyBodyStructure(id, .{ .instructions = emitter.instructions.items, .result = try emitter.value(function.body) });
            try self.ir.publishFunctionBody(id, emitter.instructions.items, try emitter.value(function.body));
            if (self.specializing) |template| {
                const env = (try self.templateEnvironment(template, node)) orelse return null;
                _ = outer.values.remove(node);
                try outer.record(node, ty, self.irSpan(node), .{ .closure_specialize = .{ .function = id, .environment = env } });
            } else try outer.record(node, ty, self.irSpan(node), .{ .closure_init = .{ .function = id, .captures = try outer.allocator.dupe(Ir.ValueId, child.capture_values.items) } });
        }
        return ty;
    }

    fn reservedOrigin(self: *const Context, owner: Module.Span) ?Module.Span {
        var cursor = self.reservation;
        while (cursor) |current| : (cursor = current.parent) {
            if (!current.reads_allowed and std.meta.eql(owner, current.owner)) return current.origin;
        }
        return null;
    }

    fn mutationOrigin(self: *const Context, binding: Binding) ?Module.Span {
        return self.accessOrigin(binding, false);
    }

    fn accessOrigin(self: *const Context, binding: Binding, borrowing: bool) ?Module.Span {
        for (binding.loan_owners) |loan| {
            var cursor = self.reservation;
            while (cursor) |current| : (cursor = current.parent) {
                if (borrowing and current.snapshot) continue;
                if (std.meta.eql(loan.owner, current.owner) and (!binding.borrowed or current.reads_allowed or current.iteration)) return current.origin;
            }
        }
        const owner = if (binding.loan_owner) |loan| loan.owner else binding.name_span;
        var cursor = self.reservation;
        while (cursor) |current| : (cursor = current.parent) {
            if (borrowing and current.snapshot) continue;
            // The iteration element itself may write through its exclusive loan.
            if (std.meta.eql(owner, current.owner) and (!binding.borrowed or current.reads_allowed)) return current.origin;
        }
        return null;
    }

    fn borrowReservations(self: *Context, binding: Binding, fallback: *const Reservation) Error!*const Reservation {
        var parent = fallback;
        for (binding.loan_owners) |loan| {
            const reservation = try self.template_allocator.?.create(Reservation);
            reservation.* = .{ .owner = loan.owner, .origin = loan.origin, .parent = parent, .snapshot = true };
            parent = reservation;
        }
        return parent;
    }

    // Regions are source subtrees, not a liveness approximation. A later owner
    // in the same block is safe, but inner storage cannot escape to an outer slot.
    fn ownerOutlivesReference(self: *const Context, owner: Binding, reference: Binding) bool {
        if (owner.region == 0 or owner.region == reference.region) return true;
        if (reference.region == 0) return false;
        const ast = &self.module.source.ast;
        return ast.firstToken(owner.region) <= ast.firstToken(reference.region) and
            ast.lastToken(owner.region) >= ast.lastToken(reference.region);
    }

    fn restoreScope(self: *Context, start: usize) void {
        var index = self.locals.items.len;
        while (index > start) {
            index -= 1;
            const local_binding = self.locals.items[index];
            if (local_binding.previous) |previous| {
                self.bindings.getPtr(local_binding.name).?.* = previous;
            } else _ = self.bindings.remove(local_binding.name);
        }
        self.locals.shrinkRetainingCapacity(start);
    }

    // Decide storage at declaration time so loans in a branch never create a
    // slot whose definition fails to dominate later identifier reads. Matching
    // by spelling may allocate extra slots for shadowed names, but is conservative.
    fn borrowedName(self: *const Context, name: []const u8) bool {
        const ast = &self.module.source.ast;
        for (ast.nodes.items(.tag), ast.nodes.items(.data), 0..) |tag, data, node| {
            if (tag == .loop_range) {
                for (ast.iterationBindings(@intCast(node)), ast.iterationSources(@intCast(node))) |binding, source| {
                    if (ast.nodes.items(.tag)[binding] == .ref_of and ast.nodes.items(.tag)[source] == .identifier and std.mem.eql(u8, name, ast.tokenSlice(ast.nodes.items(.main_token)[source]))) return true;
                }
            }
            if (tag != .ref_of) continue;
            var owner = data.rhs;
            while (ast.nodes.items(.tag)[owner] == .field_access) owner = ast.nodes.items(.data)[owner].lhs;
            if (ast.nodes.items(.tag)[owner] == .array_access) owner = ast.nodes.items(.data)[owner].lhs;
            if (ast.nodes.items(.tag)[owner] == .identifier and std.mem.eql(u8, name, ast.tokenSlice(ast.nodes.items(.main_token)[owner]))) return true;
        }
        return false;
    }

    fn bindParameter(self: *Context, name: []const u8, index: u32, known: Known, name_span: Module.Span) Error!void {
        const ty = self.ir.getType(known.ty).?;
        var binding: Binding = .{ .known = known, .index = index, .name_span = name_span, .borrowed = ty == .reference };
        if (self.emitter) |emitter| {
            if (binding.borrowed) {
                binding.borrow = try emitter.append(try self.ir.internType(.void), name_span, .{ .reference_parameter = .{ .index = index, .ty = known.ty } });
            } else if ((self.borrowedName(name) or try self.ir.needsOwnershipStorage(known.ty)) and ty != .void) {
                const value = try emitter.append(known.ty, name_span, .{ .parameter = index });
                binding.slot = try emitter.append(known.ty, name_span, .{ .local_slot = value });
            }
        }
        try self.bindings.put(self.module.allocator, name, binding);
    }

    fn bindLocal(self: *Context, name: []const u8, binding: Binding) Error!void {
        try self.locals.append(self.module.allocator, .{ .name = name, .previous = self.bindings.get(name) });
        var stored = binding;
        stored.region = self.region;
        if (self.borrowedName(name) and !stored.borrowed and stored.slot == null and stored.value != null and self.emitter != null and self.ir.getType(stored.known.ty).? != .void) {
            stored.slot = try self.emitter.?.append(stored.known.ty, stored.name_span, .{ .local_slot = stored.value.? });
            stored.value = null;
        }
        try self.bindings.put(self.module.allocator, name, stored);
    }

    // Context declaration IDs address the shared semantic table, whereas AST
    // container IDs remain local to the current defining module.
    fn qualify(self: *Context, module: *const Module, id: Module.DeclId) Module.DeclId {
        _ = self;
        return @fromBackingInt(@intCast(tableIndex(module, id)));
    }

    fn declarationModule(self: *Context, id: Module.DeclId) *Module {
        if (self.module.compilation) |comp| return comp.getModule(comp.declarations.items[@backingInt(id)].source).?;
        return self.module;
    }

    fn localId(self: *Context, id: Module.DeclId) Module.DeclId {
        if (self.module.compilation) |comp| return comp.declarations.items[@backingInt(id)].local;
        return id;
    }

    fn getDeclaration(self: *Context, id: Module.DeclId) Module.Declaration {
        return self.declarationModule(id).getDeclaration(self.localId(id)).?;
    }

    fn valueDeclaration(self: *Context, name: []const u8) ?Module.DeclId {
        if (self.container) |owner| if (self.module.lookupConcreteMethod(owner, self.concrete_type, name)) |id| return self.qualify(self.module, id);
        return self.qualify(self.module, self.module.lookup(name) orelse return null);
    }

    fn nominalMethod(self: *Context, ty: Ir.TypeId, name: []const u8) ?Module.DeclId {
        const method = self.nominalMethodIncludingPrivate(ty, name) orelse return null;
        if (self.declarationModule(method).source.id != self.module.source.id and !self.getDeclaration(method).public) return null;
        return method;
    }

    fn nominalMethodIncludingPrivate(self: *Context, ty: Ir.TypeId, name: []const u8) ?Module.DeclId {
        const nominal = self.ir.getType(ty).?;
        if (nominal == .record and nominal.record.anonymous != .none) return null;
        const source = switch (nominal) {
            .record => nominal.record.source,
            .enumeration => nominal.enumeration.source,
            else => return null,
        };
        const identity = if (nominal == .record) nominal.record.identity else nominal.enumeration.identity;
        const owner = if (self.module.compilation) |comp| comp.getModule(source).? else self.module;
        const method = owner.lookupConcreteMethod(@fromBackingInt(@intCast(identity)), if (nominal == .record and nominal.record.type_args.len != 0) @backingInt(ty) else null, name) orelse return null;
        return self.qualify(owner, method);
    }

    fn nominalStringifierIncludingPrivate(self: *Context, ty: Ir.TypeId) Error!?Module.DeclId {
        const nominal = self.ir.getType(ty).?;
        if (nominal == .record and nominal.record.anonymous != .none) return null;
        const source = switch (nominal) {
            .record => nominal.record.source,
            .enumeration => nominal.enumeration.source,
            else => return null,
        };
        const identity = if (nominal == .record) nominal.record.identity else nominal.enumeration.identity;
        const owner = if (self.module.compilation) |comp| comp.getModule(source).? else self.module;
        const concrete = if (nominal == .record and nominal.record.type_args.len != 0) @as(?u32, @backingInt(ty)) else null;
        if (!self.probing and concrete != null and !nominal.record.methods_published) {
            _ = (try TypeResolver.instantiateArguments(owner, self.ir, @fromBackingInt(identity), nominal.record.type_args, 0)) orelse return null;
        }
        const method = owner.lookupConcreteStringifier(@fromBackingInt(identity), concrete) orelse
            (if (self.probing and concrete != null) owner.lookupConcreteStringifier(@fromBackingInt(identity), null) else null) orelse return null;
        return self.qualify(owner, method);
    }

    fn operatorForTag(tag: Ast.Node.Tag) ?Module.Operator {
        return switch (tag) {
            .add, .assign_add => .add,
            .sub, .assign_sub => .sub,
            .mul, .assign_mul => .mul,
            .div, .assign_div => .div,
            .mod, .assign_mod => .rem,
            .bit_and => .bit_and,
            .bit_or => .bit_or,
            .bit_xor => .bit_xor,
            .negation => .neg,
            .less_than, .greater_than, .less_or_equal, .greater_or_equal => .less_than,
            else => null,
        };
    }

    fn findOperator(self: *Context, node: Ast.Node.Index, params: []const Ir.TypeId, op: Module.Operator) Error!?PrintableHook {
        // Only hook parameters normalize references; source operands stay values.
        for (params) |param| {
            if ((self.ir.operatorOperandType(param) orelse return null) != param) return null;
        }
        var selected: ?PrintableHook = null;
        for (params, 0..) |ty, operand_index| {
            if (std.mem.indexOfScalar(Ir.TypeId, params[0..operand_index], ty) != null) continue;
            const nominal = self.ir.getType(ty).?;
            if (nominal == .record and nominal.record.anonymous != .none) continue;
            const source = switch (nominal) {
                .record => nominal.record.source,
                .enumeration => nominal.enumeration.source,
                else => continue,
            };
            const identity = if (nominal == .record) nominal.record.identity else nominal.enumeration.identity;
            const owner = if (self.module.compilation) |comp| comp.getModule(source).? else self.module;
            const concrete = if (nominal == .record and nominal.record.type_args.len != 0) @as(?u32, @backingInt(ty)) else null;
            // Readonly inference can leave a complete instance with no methods.
            // Executable resolution must publish its concrete hooks before lookup.
            if (!self.probing and concrete != null and !nominal.record.methods_published) {
                _ = (try TypeResolver.instantiateArguments(owner, self.ir, @fromBackingInt(identity), nominal.record.type_args, 0)) orelse return null;
            }
            // Resolve candidates read-only before demanding the unique exact hook.
            for (owner.declarations.items, 0..) |declaration, index| {
                if (declaration.container != @as(Module.DeclId, @fromBackingInt(identity)) or declaration.operator != op) continue;
                if (declaration.concrete_type != concrete and !(self.probing and concrete != null and declaration.concrete_type == null)) continue;
                if (self.probing and concrete != null and declaration.concrete_type == null and owner.lookupConcreteOperator(@fromBackingInt(identity), concrete, op) != null) continue;
                // Queries bypass Sema's declaration pass. Malformed hooks must
                // not disappear as nonmatches and enable structural fallback.
                const function = owner.source.ast.declFunction(declaration.node);
                if (function == null or declaration.is_generic_function or declaration.noreturn) {
                    _ = try self.fail(.invalid_operator_signature, node, declaration.name_span);
                    return null;
                }
                if (!try validateOperatorArgument(owner, self.ir, declaration)) return null;
                const signature_id = (try TypeResolver.resolveInScopeReadOnly(owner, self.ir, function.?.proto_node, declaration.container, concrete, declaration.function_bindings)) orelse return null;
                const signature = self.ir.getType(signature_id).?;
                const valid_signature = signature == .function and signature.function.params.len == op.arity().? and blk: {
                    var has_owner = false;
                    for (signature.function.params) |param| {
                        const operand = self.ir.operatorOperandType(param) orelse break :blk false;
                        has_owner = has_owner or operand == ty;
                    }
                    break :blk has_owner and self.ir.getType(signature.function.result).? != .reference and
                        (!op.returnsBool() or self.ir.getType(signature.function.result).? == .boolean);
                };
                if (!valid_signature) {
                    _ = try self.fail(.invalid_operator_signature, node, declaration.name_span);
                    return null;
                }
                if (!self.ir.operatorParametersEqual(signature.function.params, params)) continue;
                const method = self.qualify(owner, @fromBackingInt(@intCast(index)));
                if (selected != null and selected.?.method == method) continue;
                if (selected) |previous| {
                    _ = try self.fail(.ambiguous_operator, node, self.getDeclaration(previous.method).name_span);
                    return null;
                }
                if (source != self.module.source.id and !declaration.public) {
                    _ = try self.fail(.invalid_operator_signature, node, declaration.name_span);
                    return null;
                }
                selected = .{ .method = method, .signature = signature_id };
            }
        }
        if (selected) |*hook| if (!self.probing) {
            hook.signature = if (try self.globalType(hook.method)) |known| known.ty else return null;
        };
        return selected;
    }

    fn checkOperatorOperands(self: *Context, node: Ast.Node.Index, params: []const Ir.TypeId, op: Module.Operator) Error!?PrintableHook {
        const before = self.module.diagnostics.items.len;
        const hook = try self.findOperator(node, params, op);
        if (hook == null and before == self.module.diagnostics.items.len) _ = try self.fail(.operator_not_supported, node, null);
        return hook;
    }

    fn checkOperator(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId, op: Module.Operator) Error!?PrintableHook {
        const params = [_]Ir.TypeId{ ty, ty };
        return self.checkOperatorOperands(node, params[0..if (op == .neg) 1 else 2], op);
    }

    fn probeOperatorOperand(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Known {
        const defaulting = self.defaulting;
        self.defaulting = false;
        defer self.defaulting = defaulting;
        return self.probe(node, depth + 1);
    }

    fn equalityShorthand(self: *Context, node: Ast.Node.Index) bool {
        return self.equalityShorthandResult(node, 0);
    }

    fn equalityShorthandResult(self: *Context, node: Ast.Node.Index, depth: usize) bool {
        if (node == 0 or depth >= max_recursive_depth) return false;
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        return switch (ast.nodes.items(.tag)[node]) {
            .struct_init => data.lhs == 0,
            .enum_literal => true,
            .container_decl_arg, .array_access => ast.nodes.items(.tag)[data.lhs] == .enum_literal,
            .block, .block_two, .block_newline, .block_two_newline => blk: {
                var buffer: [2]Ast.Node.Index = undefined;
                const statements = ast.fullBlock(&buffer, node).?.ast.statements;
                break :blk statements.len != 0 and self.equalityShorthandResult(statements[statements.len - 1], depth + 1);
            },
            .@"if", .if_else => blk: {
                const branch = ast.fullIf(node).?.ast;
                break :blk self.equalityShorthandResult(branch.then_expr, depth + 1) or self.equalityShorthandResult(branch.else_expr, depth + 1);
            },
            .match => blk: {
                for (ast.fullMatch(node).?.ast.cases) |case| {
                    if (self.equalityShorthandResult(ast.fullMatchCase(case).?.ast.target_expr, depth + 1)) break :blk true;
                }
                break :blk false;
            },
            else => false,
        };
    }

    fn operatorRight(self: *Context, node: Ast.Node.Index, lhs: Known, rhs: Ast.Node.Index, known_left: bool, depth: usize) Error!Known {
        const tag = self.module.source.ast.nodes.items(.tag)[node];
        const nominal = self.ir.getType(lhs.ty).?;
        // Equality shorthand describes the known operand's shape, not a new
        // mixed operand inferred from an unrelated hook or an anonymous probe.
        if ((tag == .equal_equal or tag == .bang_equal) and self.equalityShorthand(rhs) and
            (nominal == .record or nominal == .enumeration)) return lhs;
        if (try self.probeOperatorOperand(rhs, depth)) |known| return known;
        // A call's soft argument defaults determine its result independently.
        // Do not turn a neighboring hook's parameter into result-based dispatch.
        switch (self.module.source.ast.nodes.items(.tag)[rhs]) {
            .call, .call_one, .function_pipe => if (try self.probeDefault(rhs, depth + 1)) |known| return known,
            else => {},
        }
        if (nominal == .record or nominal == .enumeration) {
            if (!(nominal == .record and nominal.record.anonymous != .none)) {
                const op = if (operatorForTag(self.module.source.ast.nodes.items(.tag)[node])) |operator| operator else Module.Operator.equal;
                const source = if (nominal == .record) nominal.record.source else nominal.enumeration.source;
                const identity = if (nominal == .record) nominal.record.identity else nominal.enumeration.identity;
                const owner = if (self.module.compilation) |comp| comp.getModule(source).? else self.module;
                const concrete: ?u32 = if (nominal == .record and nominal.record.type_args.len != 0) @backingInt(lhs.ty) else null;
                const reverse = tag == .greater_than or tag == .less_or_equal;
                const index: usize = if (known_left != reverse) 0 else 1;
                var candidate: ?Ir.TypeId = null;
                var multiple = false;
                for (owner.declarations.items) |declaration| {
                    if (declaration.container != @as(Module.DeclId, @fromBackingInt(identity)) or declaration.operator != op or
                        (declaration.concrete_type != null and declaration.concrete_type != concrete) or declaration.is_generic_function or declaration.noreturn) continue;
                    const function = owner.source.ast.declFunction(declaration.node) orelse continue;
                    const signature_id = (try TypeResolver.resolveInScopeReadOnly(owner, self.ir, function.proto_node, declaration.container, concrete, declaration.function_bindings)) orelse continue;
                    const signature = self.ir.getType(signature_id).?;
                    if (signature != .function or signature.function.params.len != 2) continue;
                    const known_param = self.ir.operatorOperandType(signature.function.params[index]) orelse continue;
                    if (known_param != lhs.ty) continue;
                    const param = self.ir.operatorOperandType(signature.function.params[1 - index]) orelse continue;
                    if (candidate) |previous| {
                        if (previous != param) multiple = true;
                    } else candidate = param;
                }
                // Only a unique parameter context can constrain an untyped
                // operand. Otherwise retain ordinary literal defaulting.
                if (!multiple) if (candidate) |param| return .{ .ty = param };
            }
            if (try self.probeNumericPair(rhs, rhs, depth + 1)) |known| return known;
        }
        return lhs;
    }

    fn compoundOperator(self: *Context, node: Ast.Node.Index, lhs: Ir.TypeId, rhs: Ir.TypeId) Error!?PrintableHook {
        const hook = (try self.checkOperatorOperands(node, &.{ lhs, rhs }, operatorForTag(self.module.source.ast.nodes.items(.tag)[node]).?)) orelse return null;
        if (self.ir.getType(hook.signature).?.function.result != lhs) {
            _ = try self.fail(.expression_type_mismatch, node, null);
            return null;
        }
        return hook;
    }

    fn emitOperator(self: *Context, node: Ast.Node.Index, hook: PrintableHook, lhs: Ir.ValueId, rhs: ?Ir.ValueId) Error!?Ir.ValueId {
        const emitter = self.emitter.?;
        const callee = try emitter.append(hook.signature, self.irSpan(node), .{ .function_ref = emitter.functions[@backingInt(hook.method)] orelse return error.InvalidFunctionId });
        const args = try emitter.allocator.alloc(Ir.ValueId, if (rhs != null) 2 else 1);
        const tag = self.module.source.ast.nodes.items(.tag)[node];
        const reverse = tag == .greater_than or tag == .less_or_equal;
        args[0] = if (reverse) rhs.? else lhs;
        if (rhs) |right| args[1] = if (reverse) lhs else right;
        const signature = self.ir.getType(hook.signature).?.function;
        for (signature.params, args) |param, *arg| {
            const ty = self.ir.getType(param).?;
            if (ty != .reference) continue;
            // Borrow the already evaluated snapshot, never the operand's place.
            // All operands have executed before any temporary loan is created.
            const unit = try self.ir.internType(.void);
            const slot = try emitter.append(ty.reference.child, self.irSpan(node), .{ .local_slot = arg.* });
            const reservation = try emitter.append(unit, self.irSpan(node), .{ .borrow_reserve = slot });
            const borrow = try emitter.append(unit, self.irSpan(node), .{ .borrow_start = .{ .reservation = reservation, .index = null, .mutable = false } });
            arg.* = try emitter.append(unit, self.irSpan(node), .{ .reference_argument = .{ .borrow = borrow, .ty = param } });
        }
        const result = signature.result;
        var value = try emitter.append(result, self.irSpan(node), .{ .call = .{ .callee = callee, .args = args } });
        if (tag == .less_or_equal or tag == .greater_or_equal or tag == .bang_equal)
            value = try emitter.append(result, self.irSpan(node), .{ .unary = .{ .op = .bool_not, .operand = value } });
        return value;
    }

    fn conflict(self: *Context, name: []const u8) ?Module.Span {
        for (self.locals.items[self.scope_start..]) |local_binding| {
            if (std.mem.eql(u8, local_binding.name, name)) return self.bindings.get(name).?.name_span;
        }
        return null;
    }

    fn arrayCapability(self: *Context, known: Known, mutable: bool) Error!Known {
        const ty = self.ir.getType(known.ty).?;
        if (ty != .array) return known;
        return .{ .ty = try self.ir.internType(.{ .array = .{ .child = ty.array.child, .mutable = mutable } }), .annotation = known.annotation };
    }

    fn inferredArrayContext(self: *Context, node: Ast.Node.Index, mutable: bool, depth: usize) Error!?Known {
        const known = (try self.probe(node, depth)) orelse (try self.probeDefault(node, depth)) orelse return null;
        if (self.ir.getType(known.ty).? != .array) return null;
        return try self.arrayCapability(known, mutable);
    }

    // Legacy append IR requires identical outer types. A readonly operand may
    // supply a fresh writable copy, but never upgrade the original handle.
    fn arrayOperand(self: *Context, node: Ast.Node.Index, expected: Known, project: bool, depth: usize) Error!?Ir.TypeId {
        const known = try self.probe(node, depth);
        const target = self.ir.getType(expected.ty).?;
        const source = if (known) |k| self.ir.getType(k.ty).? else null;
        if (source != null and source.? == .array and target == .array and
            source.?.array.child == target.array.child and !source.?.array.mutable and target.array.mutable)
        {
            if (try self.expression(node, known, depth) == null) return null;
            if (!self.terminated) if (self.emitter) |emitter| {
                const copy = try emitter.append(expected.ty, self.irSpan(node), .{ .value_clone = try emitter.value(node) });
                try emitter.values.put(emitter.allocator, node, copy);
            };
            return expected.ty;
        }
        return if (project) self.projection(node, expected, depth) else self.expression(node, expected, depth);
    }

    fn local(self: *Context, node: Ast.Node.Index, depth: usize) Error!bool {
        const ast = &self.module.source.ast;
        const decl = ast.decl(node).ast;
        const token = decl.let_token + 1 + @as(u32, @intFromBool(decl.is_mutable));
        const name = ast.tokenSlice(token);
        const name_span = self.module.tokenSpan(token);
        if (!try validateLocalSyntax(self.module, node, self.conflict(name))) return false;
        // Named parameter annotations retain the declaration form. Initializers
        // are still checked before publication, so local recursion is rejected.
        var local_function = false;
        if (if (decl.type_node != 0) ast.fullFnProto(decl.type_node) else null) |proto| {
            var iterator = proto.iterate(ast);
            while (iterator.next()) |param| {
                if (param.name_token != null) local_function = true;
            }
        }
        const generic_proto = if (local_function and self.hasUnboundSignatureVariables(decl.type_node)) decl.type_node else if (decl.init_node != 0 and ast.nodes.items(.tag)[decl.init_node] == .function_expr and self.hasUnboundSignatureVariables(ast.nodes.items(.data)[decl.init_node].lhs)) ast.nodes.items(.data)[decl.init_node].lhs else 0;
        if (generic_proto != 0 and decl.type_node == (if (local_function) generic_proto else @as(Ast.Node.Index, 0))) {
            if (decl.is_mutable) {
                _ = try self.fail(.generic_function_context, node, null);
                return false;
            }
            const body = if (local_function) decl.init_node else ast.nodes.items(.data)[decl.init_node].rhs;
            const template = (try self.createTemplate(decl.init_node, generic_proto, body)) orelse return false;
            template.name = name;
            try self.bindLocal(name, .{ .known = .{ .ty = template.environment_type }, .initializer = decl.init_node, .name_span = name_span, .template = template });
            return true;
        }
        if (ast.nodes.items(.tag)[decl.init_node] == .ref_of)
            return self.borrowLocal(node, name, name_span, depth);
        const annotation: ?Known = if (decl.type_node != 0) .{
            .ty = (try self.resolveType(decl.type_node)) orelse return false,
            .annotation = self.module.tokenSpan(ast.firstToken(decl.type_node)),
        } else try self.inferredArrayContext(decl.init_node, decl.is_mutable, depth + 1);
        if (annotation) |known| if (!try validateLocalType(self.module, self.ir, node, known.ty)) return false;
        // Publish only after checking/evaluating the initializer: no self or
        // forward local references, and initialization happens exactly once.
        const ty = (if (local_function)
            try self.functionBody(decl.init_node, decl.type_node, decl.init_node, annotation, depth + 1)
        else
            try self.expression(decl.init_node, annotation, depth + 1)) orelse return false;
        if (self.terminated) return true;
        if (!try validateLocalType(self.module, self.ir, node, ty)) return false;
        const known = annotation orelse Known{ .ty = ty };
        const slot = if ((decl.is_mutable or try self.ir.needsOwnershipStorage(ty) or self.borrowedName(name)) and self.ir.getType(ty).? != .void and self.emitter != null)
            try self.emitter.?.append(ty, self.irSpan(node), .{ .local_slot = try self.emitter.?.value(decl.init_node) })
        else
            null;
        try self.bindLocal(name, .{ .known = known, .initializer = decl.init_node, .name_span = name_span, .mutable = decl.is_mutable, .slot = slot });
        return true;
    }

    fn probeReference(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Known {
        const ast = &self.module.source.ast;
        const operand = ast.nodes.items(.data)[node].rhs;
        var place = operand;
        var remaining: usize = Ir.max_record_depth;
        while (ast.nodes.items(.tag)[place] == .field_access) {
            if (remaining == 0) return null;
            remaining -= 1;
            place = ast.nodes.items(.data)[place].lhs;
        }
        const indexed = ast.nodes.items(.tag)[place] == .array_access;
        const root = if (indexed) ast.nodes.items(.data)[place].lhs else place;
        if (ast.nodes.items(.tag)[root] != .identifier) return null;
        const owner = self.lookupBinding(ast.tokenSlice(ast.firstToken(root))) orelse return null;
        if (owner.borrowed or owner.template != null) return null;
        const child = (try self.probe(operand, depth + 1)) orelse return null;
        if (!Ir.isArrayElement(self.ir.getType(child.ty).?)) return null;
        const owner_type = self.ir.getType(owner.known.ty).?;
        const mutable = if (indexed and owner_type == .array) owner_type.array.mutable else owner.mutable;
        return .{ .ty = try self.ir.internType(.{ .reference = .{ .child = child.ty, .mutable = mutable } }) };
    }

    // A dereference exposes the child capability only for this operation; the
    // lexical binding keeps its reference type and its independent rebind flag.
    fn dereferenceBinding(self: *Context, node: Ast.Node.Index) Error!?Binding {
        const ast = &self.module.source.ast;
        return self.dereferenceOperand(node, ast.nodes.items(.data)[node].lhs);
    }

    fn dereferenceOperand(self: *Context, node: Ast.Node.Index, operand: Ast.Node.Index) Error!?Binding {
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[operand] != .identifier) {
            _ = try self.fail(.unsupported_borrow, node, null);
            return null;
        }
        var binding = (try self.captureBinding(ast.tokenSlice(ast.firstToken(operand)), operand)) orelse {
            _ = try self.fail(.unknown_name, operand, null);
            return null;
        };
        const ty = self.ir.getType(binding.known.ty).?;
        if (!binding.borrowed or ty != .reference) {
            _ = try self.fail(.unsupported_borrow, node, binding.name_span);
            return null;
        }
        if (!self.probing and binding.reference_slot) if (self.emitter) |emitter| {
            const capability = emitter.dereferences.get(node) orelse blk: {
                const capability = try emitter.append(try self.ir.internType(.void), self.irSpan(node), .{ .reference_load = binding.borrow.? });
                try emitter.dereferences.put(emitter.allocator, node, capability);
                break :blk capability;
            };
            binding.borrow = capability;
        };
        binding.known.ty = ty.reference.child;
        binding.mutable = ty.reference.mutable;
        return binding;
    }

    fn publishBorrow(self: *Context, name: []const u8, binding: Binding) Error!void {
        const unit = try self.ir.internType(.void);
        const previous = self.bindings.getPtr(name);
        const rebind = if (previous) |existing| if (std.meta.eql(existing.name_span, binding.name_span)) existing else null else null;
        if (rebind) |existing| {
            if (self.emitter) |emitter| {
                _ = try emitter.append(unit, binding.loan_owner.?.origin, .{ .reference_rebind = .{ .slot = existing.borrow.?, .borrow = binding.borrow.? } });
            }
            for (existing.loan_owners) |candidate| {
                if (std.meta.eql(candidate.owner, binding.loan_owner.?.owner)) return;
            }
            const candidates = try self.template_allocator.?.alloc(LoanOwner, existing.loan_owners.len + 1);
            @memcpy(candidates[0..existing.loan_owners.len], existing.loan_owners);
            candidates[existing.loan_owners.len] = binding.loan_owner.?;
            existing.loan_owners = candidates;
        } else {
            var stored = binding;
            if (self.emitter) |emitter| stored.borrow = try emitter.append(unit, binding.loan_owner.?.origin, .{ .reference_slot = binding.borrow.? });
            stored.reference_slot = true;
            stored.loan_owners = try self.template_allocator.?.dupe(LoanOwner, &.{binding.loan_owner.?});
            stored.loan_owner = null;
            try self.bindLocal(name, stored);
        }
    }

    fn borrowLocal(self: *Context, node: Ast.Node.Index, name: []const u8, name_span: Module.Span, depth: usize) Error!bool {
        const decl = self.module.source.ast.decl(node).ast;
        const annotation = if (decl.type_node != 0) (try self.resolveType(decl.type_node)) orelse return false else null;
        return self.borrowNamed(decl.init_node, annotation, decl.is_mutable, name, name_span, depth);
    }

    fn borrowNamed(self: *Context, init_node: Ast.Node.Index, annotation: ?Ir.TypeId, mutable: bool, name: []const u8, name_span: Module.Span, depth: usize) Error!bool {
        const binding = (try self.createBorrow(init_node, annotation, mutable, name, name_span, depth)) orelse return self.terminated;
        try self.publishBorrow(name, binding);
        return true;
    }

    // Call temporaries never enter the lexical binding table or escape the call.
    fn createBorrow(self: *Context, init_node: Ast.Node.Index, annotation: ?Ir.TypeId, mutable: bool, name: ?[]const u8, name_span: Module.Span, depth: usize) Error!?Binding {
        return self.createBorrowPlace(self.module.source.ast.nodes.items(.data)[init_node].rhs, init_node, annotation, mutable, name, name_span, depth);
    }

    fn createBorrowPlace(self: *Context, operand: Ast.Node.Index, init_node: Ast.Node.Index, annotation: ?Ir.TypeId, mutable: bool, name: ?[]const u8, name_span: Module.Span, depth: usize) Error!?Binding {
        const ast = &self.module.source.ast;
        const decl = .{ .init_node = init_node, .is_mutable = mutable };
        var path_nodes: [Ir.max_record_depth]Ast.Node.Index = undefined;
        var path_len: usize = 0;
        var place = operand;
        while (ast.nodes.items(.tag)[place] == .field_access) {
            if (path_len == path_nodes.len) {
                _ = try self.fail(.record_layout_limit, operand, null);
                return null;
            }
            path_nodes[path_len] = place;
            path_len += 1;
            place = ast.nodes.items(.data)[place].lhs;
        }
        const scalar = ast.nodes.items(.tag)[place] == .identifier;
        if (!scalar and ast.nodes.items(.tag)[place] != .array_access) {
            _ = try self.fail(.unsupported_borrow, decl.init_node, null);
            return null;
        }
        if (!scalar and ast.hasTrailingComma(place)) {
            _ = try self.fail(.unsupported_body_expression, place, null);
            return null;
        }
        const access = ast.nodes.items(.data)[place];
        const owner_node = if (scalar) place else access.lhs;
        if (ast.nodes.items(.tag)[owner_node] != .identifier) {
            _ = try self.fail(.unsupported_borrow, operand, null);
            return null;
        }
        const owner = (try self.captureBinding(ast.tokenSlice(ast.nodes.items(.main_token)[owner_node]), owner_node)) orelse {
            _ = try self.fail(.unsupported_borrow, owner_node, null);
            return null;
        };
        // Taking another target does not invalidate an in-flight dereference
        // snapshot. Iteration and index reservations still protect their owners.
        if (self.accessOrigin(owner, true)) |origin| {
            _ = try self.fail(.borrow_conflict, owner_node, origin);
            return null;
        }
        if (name) |binding_name| if (self.bindings.get(binding_name)) |reference_binding| {
            if (std.meta.eql(reference_binding.name_span, name_span) and !self.ownerOutlivesReference(owner, reference_binding)) {
                _ = try self.fail(.unsupported_borrow, init_node, reference_binding.name_span);
                return null;
            }
        };
        const owner_type = self.ir.getType(owner.known.ty).?;
        const supported = if (scalar) Ir.isArrayElement(owner_type) else owner_type == .array;
        if (owner.global or owner.borrowed or owner.template != null or !supported) {
            _ = try self.fail(.unsupported_borrow, operand, owner.name_span);
            return null;
        }
        var child = if (scalar) owner.known.ty else owner_type.array.child;
        var path: [Ir.max_record_depth]u32 = undefined;
        for (0..path_len) |p| {
            const field_node = path_nodes[path_len - p - 1];
            const record = self.ir.getType(child).?;
            if (record != .record or record.record.tagged) {
                _ = try self.fail(.unsupported_borrow, field_node, owner.name_span);
                return null;
            }
            const field = self.fieldIndex(child, ast.tokenSlice(ast.nodes.items(.data)[field_node].rhs)) orelse {
                _ = try self.fail(.unknown_field, field_node, null);
                return null;
            };
            path[p] = field;
            child = record.record.fields[field].ty;
        }
        const writable = if (scalar) owner.mutable else owner_type.array.mutable;
        var reference = try self.ir.internType(.{ .reference = .{ .child = child, .mutable = writable } });
        if (annotation) |type_id| {
            const annotated = self.ir.getType(type_id).?;
            if (annotated != .reference or annotated.reference.child != child or (annotated.reference.mutable and !writable)) {
                _ = try self.fail(.expression_type_mismatch, decl.init_node, name_span);
                return null;
            }
            reference = type_id;
        }
        const unit = try self.ir.internType(.void);
        var array_snapshot: ?Ir.ValueId = null;
        const reservation = if (self.emitter) |emitter| blk: {
            const slot = owner.slot orelse try emitter.append(owner.known.ty, owner.name_span, .{ .local_slot = owner.value orelse try emitter.value(owner.initializer.?) });
            // Retain the evaluated array object, but keep its original owner's
            // scope when a reference is rebound from a branch or loop.
            if (!scalar) array_snapshot = try emitter.append(owner.known.ty, self.irSpan(operand), .{ .local_load = slot });
            break :blk try emitter.append(unit, self.irSpan(decl.init_node), .{ .borrow_reserve = slot });
        } else null;
        if (scalar) {
            const borrow = if (self.emitter) |emitter| try emitter.append(unit, self.irSpan(decl.init_node), .{ .borrow_start = .{ .reservation = reservation.?, .index = null, .path = try emitter.allocator.dupe(u32, path[0..path_len]), .mutable = self.ir.getType(reference).?.reference.mutable } }) else null;
            return .{ .known = .{ .ty = reference }, .name_span = name_span, .mutable = decl.is_mutable, .borrowed = true, .borrow = borrow, .loan_owner = .{ .owner = owner.name_span, .origin = self.irSpan(decl.init_node) } };
        }
        const index_ty = try self.ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } });
        // Reserve the source throughout index evaluation, including terminal
        // paths that never reach activation. Nested independent reservations
        // retain their parents rather than opening an invalidation window.
        const index_reservation: Reservation = .{ .owner = owner.name_span, .origin = self.span(decl.init_node), .parent = self.reservation };
        const parent_reservation = self.reservation;
        self.reservation = &index_reservation;
        defer self.reservation = parent_reservation;
        if (try self.expression(access.rhs, .{ .ty = index_ty }, depth + 1) == null) return null;
        if (self.terminated) return null;
        const borrow = if (self.emitter) |emitter| try emitter.append(unit, self.irSpan(decl.init_node), .{ .borrow_start = .{ .reservation = reservation.?, .index = try emitter.value(access.rhs), .array_snapshot = array_snapshot, .path = try emitter.allocator.dupe(u32, path[0..path_len]), .mutable = self.ir.getType(reference).?.reference.mutable } }) else null;
        return .{ .known = .{ .ty = reference }, .name_span = name_span, .mutable = decl.is_mutable, .borrowed = true, .borrow = borrow, .loan_owner = .{ .owner = owner.name_span, .origin = self.irSpan(decl.init_node) } };
    }

    fn blockExpression(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        var buffer: [2]Ast.Node.Index = undefined;
        const block = ast.fullBlock(&buffer, node).?;
        if (ast.firstToken(node) != block.ast.lbrace) return self.fail(.unsupported_body_expression, node, null);
        const start = self.locals.items.len;
        const parent_scope_start = self.scope_start;
        self.scope_start = start;
        defer self.scope_start = parent_scope_start;
        defer self.restoreScope(start);
        for (block.ast.statements, 0..) |statement, i| {
            if (self.terminated) return self.fail(.unreachable_code, statement, null);
            if (ast.nodes.items(.tag)[statement] == .decl) {
                if (!try self.local(statement, depth)) return null;
            } else if (i + 1 == block.ast.statements.len) {
                const ty = (try self.expression(statement, expected, depth + 1)) orelse return null;
                if (self.emitter) |emitter| try emitter.values.put(emitter.allocator, node, try emitter.value(statement));
                return ty;
            } else {
                const ty = (try self.expression(statement, null, depth + 1)) orelse return null;
                if (!self.terminated and self.ir.getType(ty).? != .void) return self.fail(.unused_block_value, statement, null);
            }
        }
        if (self.terminated) return if (expected) |want| want.ty else try self.ir.internType(.void);
        return self.fit(try self.ir.internType(.void), expected, node);
    }

    fn probeLocalBinding(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Binding {
        const ast = &self.module.source.ast;
        const decl = ast.decl(node).ast;
        if (decl.init_node == 0) return null;
        const token = decl.let_token + 1 + @as(u32, @intFromBool(decl.is_mutable));
        var local_function = false;
        if (if (decl.type_node != 0) ast.fullFnProto(decl.type_node) else null) |proto| {
            var params = proto.iterate(ast);
            while (params.next()) |param| if (param.name_token != null) {
                local_function = true;
            };
        }
        const generic_proto = if (local_function and self.hasUnboundSignatureVariables(decl.type_node)) decl.type_node else if (ast.nodes.items(.tag)[decl.init_node] == .function_expr and self.hasUnboundSignatureVariables(ast.nodes.items(.data)[decl.init_node].lhs)) ast.nodes.items(.data)[decl.init_node].lhs else 0;
        if (generic_proto != 0 and decl.type_node == (if (local_function) generic_proto else @as(Ast.Node.Index, 0))) {
            if (decl.is_mutable) return null;
            const body = if (local_function) decl.init_node else ast.nodes.items(.data)[decl.init_node].rhs;
            const template = try self.templateDescriptor(generic_proto, body);
            template.lexical_names = try self.lexicalNames(self.template_allocator.?);
            // Query templates have identity but no runtime value type or environment.
            // Identifier probes never expose this placeholder as a concrete type.
            return .{ .known = .{ .ty = try self.ir.internType(.void) }, .template = template, .name_span = self.module.tokenSpan(token) };
        }
        var known: Known = if (decl.type_node != 0)
            .{ .ty = (try self.resolveType(decl.type_node)) orelse return null }
        else
            (try self.probe(decl.init_node, depth + 1)) orelse (try self.probeDefault(decl.init_node, depth + 1)) orelse return null;
        if (decl.type_node == 0) known = (try self.arrayCapability(known, decl.is_mutable));
        return .{ .known = known, .initializer = decl.init_node, .name_span = self.module.tokenSpan(token), .mutable = decl.is_mutable, .borrowed = ast.nodes.items(.tag)[decl.init_node] == .ref_of };
    }

    fn probeBlockTemplate(self: *Context, node: Ast.Node.Index, depth: usize) Error!?GenericFunctions.Ref {
        if (depth >= max_recursive_depth) return null;
        const ast = &self.module.source.ast;
        var buffer: [2]Ast.Node.Index = undefined;
        const block = ast.fullBlock(&buffer, node) orelse return null;
        if (ast.firstToken(node) != block.ast.lbrace) return null;
        const start = self.locals.items.len;
        const parent_scope_start = self.scope_start;
        self.scope_start = start;
        defer self.scope_start = parent_scope_start;
        defer self.restoreScope(start);
        const diagnostics_start = self.module.diagnostics.items.len;
        defer self.module.diagnostics.shrinkRetainingCapacity(diagnostics_start);
        for (block.ast.statements, 0..) |statement, i| {
            if (ast.nodes.items(.tag)[statement] == .decl) {
                const decl = ast.decl(statement).ast;
                const token = decl.let_token + 1 + @as(u32, @intFromBool(decl.is_mutable));
                const name = ast.tokenSlice(token);
                if (self.conflict(name) != null or isPrimitive(name)) return null;
                const binding = (try self.probeLocalBinding(statement, depth)) orelse return null;
                try self.bindLocal(name, binding);
            } else if (i + 1 == block.ast.statements.len) {
                // Descriptors borrow the enclosing query arena, not this scope's
                // temporary binding table, so nested callback queries can use them.
                return (try self.genericTarget(statement)) orelse (try self.inferredClosureTarget(statement)) orelse try self.probeBlockTemplate(statement, depth + 1);
            }
        }
        return null;
    }

    fn probeBlock(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Known {
        var arena = std.heap.ArenaAllocator.init(self.module.allocator);
        defer arena.deinit();
        const old_allocator = self.template_allocator;
        self.template_allocator = arena.allocator();
        defer self.template_allocator = old_allocator;
        const ast = &self.module.source.ast;
        var buffer: [2]Ast.Node.Index = undefined;
        const block = ast.fullBlock(&buffer, node).?;
        if (ast.firstToken(node) != block.ast.lbrace) return null;
        const start = self.locals.items.len;
        const parent_scope_start = self.scope_start;
        self.scope_start = start;
        defer self.scope_start = parent_scope_start;
        defer self.restoreScope(start);
        // Probing only supplies context, never emits/evaluates initializers or
        // keeps diagnostics. The actual left-to-right walk validates everything.
        const diagnostics_start = self.module.diagnostics.items.len;
        defer self.module.diagnostics.shrinkRetainingCapacity(diagnostics_start);
        for (block.ast.statements, 0..) |statement, i| {
            if (ast.nodes.items(.tag)[statement] == .decl) {
                const decl = ast.decl(statement).ast;
                const token = decl.let_token + 1 + @as(u32, @intFromBool(decl.is_mutable));
                const name = ast.tokenSlice(token);
                if (self.conflict(name) != null or isPrimitive(name)) return null;
                const binding = (try self.probeLocalBinding(statement, depth)) orelse return null;
                try self.bindLocal(name, binding);
            } else if (i + 1 == block.ast.statements.len) {
                return self.probe(statement, depth + 1);
            }
        }
        return .{ .ty = try self.ir.internType(.void) };
    }

    // Search only this loop's break scope. Like probeBlock, temporary bindings
    // and type diagnostics are rolled back; no initializers are evaluated.
    fn probeBreaks(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Known {
        if (node == 0 or depth >= max_recursive_depth) return null;
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        switch (ast.nodes.items(.tag)[node]) {
            .loop_range => {
                const range = ast.fullRange(node).?;
                for (ast.iterationSources(node)) |source| if (try self.probeBreaks(source, depth + 1)) |known| return known;
                return self.probeBreaks(range.else_expr, depth + 1);
            },
            .loop_condition, .loop_cont, .loop_else => return self.probeBreaks(ast.fullLoop(node).?.else_expr, depth + 1),
            // The operand runs before this break. Its own controls may exit
            // this loop before the operand ever produces a value.
            .@"break" => return if (data.rhs != 0)
                (try self.probeBreaks(data.rhs, depth + 1)) orelse try self.probe(data.rhs, depth + 1)
            else
                null,
            .block, .block_two, .block_newline, .block_two_newline => {
                var arena = std.heap.ArenaAllocator.init(self.module.allocator);
                defer arena.deinit();
                const old_allocator = self.template_allocator;
                self.template_allocator = arena.allocator();
                defer self.template_allocator = old_allocator;
                const start = self.locals.items.len;
                const parent_scope_start = self.scope_start;
                self.scope_start = start;
                defer self.scope_start = parent_scope_start;
                defer self.restoreScope(start);
                const diagnostics_start = self.module.diagnostics.items.len;
                defer self.module.diagnostics.shrinkRetainingCapacity(diagnostics_start);
                var buffer: [2]Ast.Node.Index = undefined;
                for (ast.fullBlock(&buffer, node).?.ast.statements) |statement| {
                    const tag = ast.nodes.items(.tag)[statement];
                    if (tag == .decl) {
                        const decl = ast.decl(statement).ast;
                        if (try self.probeBreaks(decl.init_node, depth + 1)) |known| return known;
                        const token = decl.let_token + 1 + @as(u32, @intFromBool(decl.is_mutable));
                        const name = ast.tokenSlice(token);
                        if (self.conflict(name) != null or isPrimitive(name)) return null;
                        if (try self.probeLocalBinding(statement, depth)) |binding| try self.bindLocal(name, binding);
                    } else {
                        if (try self.probeBreaks(statement, depth + 1)) |known| return known;
                        if (tag == .@"return" or tag == .@"break" or tag == .@"continue") break;
                    }
                }
            },
            .@"if", .if_else => {
                const branch = ast.fullIf(node).?.ast;
                return (try self.probeBreaks(branch.cond_expr, depth + 1)) orelse
                    (try self.probeBreaks(branch.then_expr, depth + 1)) orelse
                    (try self.probeBreaks(branch.else_expr, depth + 1));
            },
            .match => {
                const match = ast.fullMatch(node).?.ast;
                for (match.subjects) |subject| if (try self.probeBreaks(subject, depth + 1)) |known| return known;
                for (match.cases) |case| if (try self.probeBreaks(ast.fullMatchCase(case).?.ast.target_expr, depth + 1)) |known| return known;
            },
            .function_pipe => return (try self.probeBreaks(data.rhs, depth + 1)) orelse try self.probeBreaks(data.lhs, depth + 1),
            .call, .call_one => {
                const call = ast.fullCall(node).?;
                if (std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@TypeOf")) return null;
                if (try self.probeBreaks(call.ast.fn_expr, depth + 1)) |known| return known;
                for (call.ast.args) |arg| if (try self.probeBreaks(arg, depth + 1)) |known| return known;
            },
            .array_init, .array_init_comma, .array_init_two, .array_init_two_comma => {
                var buffer: [2]Ast.Node.Index = undefined;
                for (self.arrayElements(node, &buffer)) |element| if (try self.probeBreaks(element, depth + 1)) |known| return known;
            },
            .negation, .bit_not, .bool_not, .@"return" => return self.probeBreaks(data.rhs, depth + 1),
            .field_access => return self.probeBreaks(data.lhs, depth + 1),
            .slice, .range, .add, .sub, .mul, .div, .mod, .bit_and, .bit_or, .bit_xor, .equal_equal, .bang_equal, .less_than, .greater_than, .less_or_equal, .greater_or_equal, .bool_and, .bool_or, .in, .array_access, .assign, .assign_add, .assign_sub, .assign_mul, .assign_div, .assign_mod => return (try self.probeBreaks(data.lhs, depth + 1)) orelse (try self.probeBreaks(data.rhs, depth + 1)),
            else => {},
        }
        return null;
    }

    fn iterationReference(self: *Context, source: Ast.Node.Index, child: Ir.TypeId) Error!Known {
        const ast = &self.module.source.ast;
        const owner = if (ast.nodes.items(.tag)[source] == .identifier) self.lookupBinding(ast.tokenSlice(ast.firstToken(source))) else null;
        return .{ .ty = try self.ir.internType(.{ .reference = .{ .child = child, .mutable = if (owner) |binding| switch (self.ir.getType(binding.known.ty).?) {
            .array => |array| array.mutable,
            else => false,
        } else false } }) };
    }

    fn probeRange(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Known {
        const ast = &self.module.source.ast;
        const range = ast.fullRange(node).?;
        if (range.else_expr == 0) return .{ .ty = try self.ir.internType(.void) };
        const diagnostics_start = self.module.diagnostics.items.len;
        defer self.module.diagnostics.shrinkRetainingCapacity(diagnostics_start);
        // Probe fallback in the parent scope, then make the index available only
        // while looking for owned break hints. Neither walk evaluates bounds.
        const fallback = try self.probe(range.else_expr, depth + 1);
        const sources = ast.iterationSources(node);
        const indices = try self.module.allocator.alloc(?Known, sources.len);
        defer self.module.allocator.free(indices);
        // All source queries run in the outer scope, before publishing bindings.
        for (sources, indices) |source, *index| index.* = try self.iterationElement(source, depth + 1);
        const scope = self.locals.items.len;
        const parent_scope_start = self.scope_start;
        self.scope_start = scope;
        defer self.scope_start = parent_scope_start;
        defer self.restoreScope(scope);
        for (ast.iterationBindings(node), sources, indices) |binding, source, index| {
            const by_ref = ast.nodes.items(.tag)[binding] == .ref_of;
            const capture = if (by_ref) ast.nodes.items(.data)[binding].rhs else binding;
            const token = ast.nodes.items(.main_token)[capture];
            const name = ast.tokenSlice(token);
            if (index) |known| {
                if (!std.mem.eql(u8, name, "_") and self.conflict(name) == null and !isPrimitive(name))
                    try self.bindLocal(name, .{ .known = if (by_ref) try self.iterationReference(source, known.ty) else known, .name_span = self.module.tokenSpan(token) });
            }
        }
        return (try self.probeBreaks(range.body, depth + 1)) orelse
            (try self.probeBreaks(range.continuation, depth + 1)) orelse fallback;
    }

    fn span(self: *Context, node: Ast.Node.Index) Module.Span {
        return self.module.tokenSpan(self.module.source.ast.nodes.items(.main_token)[node]);
    }

    fn fail(self: *Context, tag: Module.Diagnostic.Tag, node: Ast.Node.Index, related: ?Module.Span) Error!?Ir.TypeId {
        const location = if (tag == .unreachable_code) self.module.tokenSpan(self.module.source.ast.firstToken(node)) else if (tag == .unknown_field and self.module.source.ast.nodes.items(.tag)[node] == .field_access) self.module.tokenSpan(self.module.source.ast.nodes.items(.data)[node].rhs) else self.span(node);
        try self.module.diagnostics.append(self.module.allocator, .{ .tag = tag, .span = location, .related = related });
        return null;
    }

    fn fit(self: *Context, ty: Ir.TypeId, expected: ?Known, node: Ast.Node.Index) Error!?Ir.TypeId {
        if (self.terminated) return if (expected) |want| want.ty else ty;
        if (expected) |want| {
            if (ty != want.ty) return self.fail(.expression_type_mismatch, node, want.annotation);
        }
        return ty;
    }

    fn globalId(self: *Context, id: Module.DeclId) ?Ir.GlobalId {
        const name_span = self.getDeclaration(id).name_span;
        for (self.ir.globals.items, 0..) |global, index| {
            if (global.span.source == name_span.source and global.span.start == name_span.start) return @fromBackingInt(@intCast(index));
        }
        return null;
    }

    fn storageBinding(self: *Context, node: Ast.Node.Index) Error!?Binding {
        const ast = &self.module.source.ast;
        const tag = ast.nodes.items(.tag)[node];
        if (tag == .deref) return self.dereferenceBinding(node);
        const id = if (tag == .identifier) blk: {
            const name = ast.tokenSlice(ast.firstToken(node));
            if (try self.captureBinding(name, node)) |binding| return binding;
            break :blk self.valueDeclaration(name) orelse return null;
        } else if (tag == .field_access) (try self.staticMethod(node)) orelse return null else return null;
        const declaration = self.getDeclaration(id);
        const owner = self.declarationModule(id);
        const known = (try self.globalType(id)) orelse return null;
        var binding: Binding = .{ .known = known, .name_span = declaration.name_span, .mutable = owner.source.ast.decl(declaration.node).ast.is_mutable, .global = true };
        if (self.emitter) |emitter| {
            if (self.globalId(id)) |global| binding.slot = try emitter.append(known.ty, self.irSpan(node), .{ .global_slot = global });
        }
        return binding;
    }

    fn globalType(self: *Context, id: Module.DeclId) Error!?Known {
        const owner = self.declarationModule(id);
        if (self.getDeclaration(id).is_generic_function) return null;
        if (self.getDeclaration(id).is_test) {
            try self.module.diagnostics.append(self.module.allocator, .{ .tag = .test_not_callable, .span = self.getDeclaration(id).name_span });
            return null;
        }
        const ty = (if (self.probing) blk: {
            if (self.sema) |analysis| {
                const index = analysis.entryIndex(owner, self.localId(id));
                if (index < analysis.entries.len) if (analysis.entries[index].type_id) |known| break :blk known;
            } else if (@backingInt(id) < self.types.len) {
                if (self.types[@backingInt(id)]) |known| break :blk known;
            }
            // Isolated flow queries intentionally have no mutable Sema. A cold
            // ordinary factory still has a readable signature in its source.
            const declaration = self.getDeclaration(id);
            if (declaration.is_type_alias or declaration.is_generic or declaration.is_namespace) break :blk null;
            const function = owner.source.ast.declFunction(declaration.node) orelse break :blk null;
            if (TypeResolver.hasInferredSignature(&owner.source.ast, function.proto_node)) break :blk try TypeResolver.resolveFunction(owner, self.ir, self.inferenceReference(.{ .module = owner, .id = self.localId(id) }));
            break :blk try TypeResolver.resolveInScopeReadOnly(owner, self.ir, function.proto_node, declaration.container, declaration.concrete_type, declaration.function_bindings);
        } else if (self.sema) |analysis| try analysis.requestType(owner, self.localId(id)) else if (@backingInt(id) < self.types.len) self.types[@backingInt(id)] else null) orelse return null;
        const full = owner.source.ast.decl(self.getDeclaration(id).node);
        return .{ .ty = ty, .annotation = if (full.ast.type_node != 0) owner.tokenSpan(owner.source.ast.firstToken(full.ast.type_node)) else null };
    }

    fn hasLexicalRoot(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        var root = node;
        while (true) {
            if (ast.nodes.items(.tag)[root] == .field_access) {
                root = ast.nodes.items(.data)[root].lhs;
            } else if (ast.fullCall(root)) |call| {
                root = call.ast.fn_expr;
            } else break;
        }
        return ast.nodes.items(.tag)[root] == .identifier and self.lookupBinding(ast.tokenSlice(ast.firstToken(root))) != null;
    }

    fn genericTarget(self: *Context, node: Ast.Node.Index) Error!?GenericFunctions.Ref {
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[node] == .function_expr) {
            const data = ast.nodes.items(.data)[node];
            if (!self.hasUnboundSignatureVariables(data.lhs)) return null;
            const template = try self.templateDescriptor(data.lhs, data.rhs);
            return .{ .module = self.module, .local = &template.info };
        }
        if (ast.nodes.items(.tag)[node] == .field_access and self.hasLexicalRoot(node)) return null;
        if (ast.nodes.items(.tag)[node] == .identifier) {
            const name = ast.tokenSlice(ast.firstToken(node));
            if (self.lookupBinding(name)) |binding| return if (binding.template) |template| .{ .module = self.module, .local = &template.info } else null;
            if (self.container) |container| if (self.module.lookupConcreteMethod(container, self.concrete_type, name)) |id| {
                if (!self.module.getDeclaration(id).?.is_generic_function) return null;
                return .{ .module = self.module, .id = id };
            };
        }
        if (GenericFunctions.target(self.module, node)) |ref| return ref;
        if (self.probing) {
            if (ast.nodes.items(.tag)[node] != .field_access) return null;
            const data = ast.nodes.items(.data)[node];
            const call = ast.fullCall(data.lhs) orelse return null;
            if (TypeResolver.genericTarget(self.module, call.ast.fn_expr) == null and !std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@This")) return null;
            const ty = (try self.resolveType(data.lhs)) orelse return null;
            const nominal = self.ir.getType(ty).?;
            if (nominal != .record or nominal.record.anonymous != .none) return null;
            const owner = if (self.module.compilation) |comp| comp.getModule(nominal.record.source).? else self.module;
            const id = owner.lookupMethod(@fromBackingInt(nominal.record.identity), ast.tokenSlice(data.rhs)) orelse return null;
            const declaration = owner.getDeclaration(id).?;
            if (!declaration.is_generic_function or (owner != self.module and !declaration.public)) return null;
            return .{ .module = owner, .id = id, .container_type = ty };
        }
        const id = if (ast.nodes.items(.tag)[node] == .identifier)
            self.valueDeclaration(ast.tokenSlice(ast.firstToken(node))) orelse return null
        else
            (try self.staticMethod(node)) orelse return null;
        if (!self.getDeclaration(id).is_generic_function) return null;
        return .{ .module = self.declarationModule(id), .id = self.localId(id) };
    }

    fn probeStaticMethod(self: *Context, node: Ast.Node.Index) Error!?struct { ty: Ir.TypeId, noreturn: bool, span: Module.Span } {
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[node] != .field_access) return null;
        const data = ast.nodes.items(.data)[node];
        const call = ast.fullCall(data.lhs) orelse return null;
        if (TypeResolver.genericTarget(self.module, call.ast.fn_expr) == null and !std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@This")) return null;
        const ty = (try self.resolveType(data.lhs)) orelse return null;
        const nominal = self.ir.getType(ty).?;
        if (nominal != .record or nominal.record.anonymous != .none) return null;
        const owner = if (self.module.compilation) |comp| comp.getModule(nominal.record.source).? else self.module;
        const id = owner.lookupMethod(@fromBackingInt(nominal.record.identity), ast.tokenSlice(data.rhs)) orelse return null;
        const declaration = owner.getDeclaration(id).?;
        if (declaration.is_generic_function or (owner != self.module and !declaration.public)) return null;
        const function = owner.source.ast.declFunction(declaration.node) orelse return null;
        const start = owner.diagnostics.items.len;
        defer owner.diagnostics.shrinkRetainingCapacity(start);
        const signature = (try TypeResolver.resolveInScopeReadOnly(owner, self.ir, function.proto_node, declaration.container, @backingInt(ty), declaration.function_bindings)) orelse return null;
        return .{ .ty = signature, .noreturn = declaration.noreturn, .span = declaration.name_span };
    }

    // Abstract exits are relative to the nearest loop. Sequencing visits only
    // live paths; alternatives retain every possible exit. A loop consumes its
    // own controls, while its exhaustion expression remains in the parent scope.
    const Flow = struct {
        live: bool = true,
        breaks: bool = false,
        continues: bool = false,
        unknown: bool = false,

        fn then(a: Flow, b: Flow) Flow {
            if (!a.live) return a;
            return .{ .live = b.live, .breaks = a.breaks or b.breaks, .continues = a.continues or b.continues, .unknown = a.unknown or b.unknown };
        }

        fn either(a: Flow, b: Flow) Flow {
            return .{ .live = a.live or b.live, .breaks = a.breaks or b.breaks, .continues = a.continues or b.continues, .unknown = a.unknown or b.unknown };
        }
    };

    const FlowQuery = struct {
        context: Context,
        known: std.AutoHashMapUnmanaged(Ast.Node.Index, Known) = .empty,

        fn typeOf(q: *FlowQuery, node: Ast.Node.Index, depth: usize) Error!?Known {
            if (node == 0 or depth >= max_recursive_depth) return null;
            if (q.known.get(node)) |known| return known;
            const known = (try q.typeOfUncached(node, depth)) orelse return null;
            try q.known.put(q.context.module.allocator, node, known);
            return known;
        }

        fn typeOfUncached(q: *FlowQuery, node: Ast.Node.Index, depth: usize) Error!?Known {
            const c = &q.context;
            const ast = &c.module.source.ast;
            const data = ast.nodes.items(.data)[node];
            if (ast.nodes.items(.tag)[node] == .field_access) {
                if (try q.typeOf(data.lhs, depth + 1)) |base| {
                    if (try q.fieldType(base.ty, ast.tokenSlice(data.rhs))) |field| return field;
                }
            }
            switch (ast.nodes.items(.tag)[node]) {
                .call, .call_one => {
                    const call = ast.fullCall(node).?;
                    if (ast.nodes.items(.tag)[call.ast.fn_expr] == .field_access) {
                        const field = ast.nodes.items(.data)[call.ast.fn_expr];
                        if (try q.typeOf(field.lhs, depth + 1)) |receiver| {
                            if (try q.fieldType(receiver.ty, ast.tokenSlice(field.rhs))) |selected| {
                                const signature = c.ir.getType(selected.ty).?;
                                if (signature == .function) return .{ .ty = signature.function.result };
                                return null;
                            }
                            if (c.receiverGeneric(receiver.ty, ast.tokenSlice(field.rhs))) |ref| {
                                if (try c.genericProbe(node, call, ref, .{ .ty = try c.receiverArgumentType(receiver.ty, ast.tokenSlice(field.rhs)), .span = c.irSpan(field.lhs) }, depth + 1)) |result| return .{ .ty = result };
                            } else if (try c.probeReceiverSignature(receiver.ty, ast.tokenSlice(field.rhs))) |signature| {
                                return .{ .ty = c.ir.getType(signature.ty).?.function.result };
                            }
                        }
                    } else if (try q.typeOf(call.ast.fn_expr, depth + 1)) |callee| {
                        if (c.ir.getType(callee.ty).? == .function) return .{ .ty = c.ir.getType(callee.ty).?.function.result };
                    }
                },
                .array_access => if (try q.typeOf(data.lhs, depth + 1)) |base| {
                    if (c.ir.getType(base.ty).? == .array) return .{ .ty = c.ir.getType(base.ty).?.array.child };
                },
                .ref_of => return c.probeReference(node, depth),
                .deref => if (try q.typeOf(data.lhs, depth + 1)) |operand| {
                    const reference = c.ir.getType(operand.ty).?;
                    if (reference == .reference) return .{ .ty = reference.reference.child };
                },
                else => {},
            }
            return c.probe(node, depth);
        }

        fn fieldType(q: *FlowQuery, ty: Ir.TypeId, name: []const u8) Error!?Known {
            const c = &q.context;
            const base = c.fieldBaseType(ty);
            const nominal = c.ir.getType(base).?;
            if (nominal != .record) return null;
            if (c.fieldIndex(base, name)) |index| return .{ .ty = nominal.record.fields[index].ty };
            if (Module.numericField(name)) return null;
            if (nominal.record.anonymous != .none) return null;
            // Ordinary nominal layouts can still be cold. Read their field
            // annotations in the defining scope without completing a layout.
            const owner = if (c.module.compilation) |comp| comp.getModule(nominal.record.source).? else c.module;
            const id: Module.DeclId = @fromBackingInt(@intCast(nominal.record.identity));
            const ast = &owner.source.ast;
            const container = owner.getDeclaration(id).?;
            for (ast.fullStruct(ast.decl(container.node).ast.init_node).?) |member| {
                if (ast.nodes.items(.tag)[member] != .container_field or !std.mem.eql(u8, ast.tokenSlice(ast.firstToken(member)), name)) continue;
                const type_node = ast.nodes.items(.data)[member].lhs;
                const field_ty = if (type_node == 0) try c.ir.internType(.void) else (try TypeResolver.resolveInScopeReadOnly(owner, c.ir, type_node, id, if (nominal.record.type_args.len == 0) null else @backingInt(base), &.{})) orelse return null;
                return .{ .ty = field_ty };
            }
            return null;
        }

        fn sequence(q: *FlowQuery, nodes: []const Ast.Node.Index, depth: usize) Error!Flow {
            var result: Flow = .{};
            for (nodes) |node| {
                if (!result.live) break;
                result = result.then(try q.expression(node, depth + 1));
            }
            return result;
        }

        fn declaration(q: *FlowQuery, node: Ast.Node.Index, depth: usize) Error!Flow {
            const c = &q.context;
            const ast = &c.module.source.ast;
            const decl = ast.decl(node).ast;
            const function = ast.declFunction(node);
            const flow = if (function != null) Flow{} else try q.expression(decl.init_node, depth + 1);
            if (flow.live) {
                const token = decl.let_token + 1 + @as(u32, @intFromBool(decl.is_mutable));
                const name = ast.tokenSlice(token);
                if (c.conflict(name) == null and !isPrimitive(name)) {
                    if (try c.probeLocalBinding(node, depth)) |binding| {
                        try c.bindLocal(name, binding);
                    } else if (decl.type_node == 0) {
                        if (try q.typeOf(decl.init_node, depth + 1)) |known| try c.bindLocal(name, .{ .known = known, .name_span = c.module.tokenSpan(token), .initializer = decl.init_node, .mutable = decl.is_mutable });
                    }
                }
            }
            return flow;
        }

        fn loop(q: *FlowQuery, node: Ast.Node.Index, depth: usize) Error!Flow {
            const ast = &q.context.module.source.ast;
            const parts = ast.fullLoop(node).?;
            const condition = try q.expression(parts.condition, depth + 1);
            // These are independently checked regions in BodyChecker, even if
            // an earlier region exits. Their breaks all belong to this loop.
            const body = try q.expression(parts.body, depth + 1);
            const continuation = try q.expression(parts.continuation, depth + 1);
            const exhaustion = try q.expression(parts.else_expr, depth + 1);
            const has_break = condition.breaks or body.breaks or continuation.breaks;
            const unknown = condition.unknown or body.unknown or continuation.unknown or exhaustion.unknown;
            return .{
                .unknown = unknown,
                .live = unknown or !loopTerminates(!condition.live and !condition.breaks, parts.condition == 0, parts.else_expr != 0 and !exhaustion.live, has_break),
                .breaks = exhaustion.breaks,
                .continues = exhaustion.continues,
            };
        }

        fn rangeLoop(q: *FlowQuery, node: Ast.Node.Index, depth: usize) Error!Flow {
            const c = &q.context;
            const ast = &c.module.source.ast;
            const parts = ast.fullRange(node).?;
            var source: Flow = .{};
            const sources = ast.iterationSources(node);
            const elements = try c.module.allocator.alloc(?Known, sources.len);
            defer c.module.allocator.free(elements);
            for (sources, elements) |item, *element| {
                source = source.then(try q.expression(item, depth + 1));
                if (!source.live) return source;
                element.* = if (try q.typeOf(item, depth + 1)) |known| switch (c.ir.getType(known.ty).?) {
                    .array => |array| .{ .ty = array.child },
                    .array_view => |child| .{ .ty = child },
                    .range => |ty| .{ .ty = ty },
                    .string => .{ .ty = try c.ir.internType(.rune) },
                    else => null,
                } else null;
            }
            const scope = c.locals.items.len;
            const parent_scope_start = c.scope_start;
            c.scope_start = scope;
            defer c.scope_start = parent_scope_start;
            defer c.restoreScope(scope);
            for (ast.iterationBindings(node), sources, elements) |capture, item, element| {
                const by_ref = ast.nodes.items(.tag)[capture] == .ref_of;
                const binding = if (by_ref) ast.nodes.items(.data)[capture].rhs else capture;
                const token = ast.nodes.items(.main_token)[binding];
                const name = ast.tokenSlice(token);
                if (element) |known| if (!std.mem.eql(u8, name, "_") and c.conflict(name) == null and !isPrimitive(name)) {
                    try c.bindLocal(name, .{ .known = if (by_ref) try c.iterationReference(item, known.ty) else known, .name_span = c.module.tokenSpan(token) });
                };
            }
            const body = try q.expression(parts.body, depth + 1);
            const continuation = try q.expression(parts.continuation, depth + 1);
            c.restoreScope(scope);
            const exhaustion = try q.expression(parts.else_expr, depth + 1);
            const unknown = body.unknown or continuation.unknown or exhaustion.unknown;
            return source.then(.{ .live = unknown or !rangeLoopTerminates(parts.else_expr != 0 and !exhaustion.live, body.breaks or continuation.breaks), .breaks = exhaustion.breaks, .continues = exhaustion.continues, .unknown = unknown });
        }

        fn expression(q: *FlowQuery, node: Ast.Node.Index, depth: usize) Error!Flow {
            if (node == 0) return .{};
            // Query depth counts AST edges, not checker expression frames.
            // Exhausting it proves nothing about control flow or owned breaks.
            if (depth >= max_recursive_depth) return .{ .unknown = true };
            const c = &q.context;
            const ast = &c.module.source.ast;
            const data = ast.nodes.items(.data)[node];
            switch (ast.nodes.items(.tag)[node]) {
                .@"return", .@"break", .@"continue" => {
                    const is_continue = ast.nodes.items(.tag)[node] == .@"continue";
                    const value = if (is_continue) Flow{} else try q.expression(data.rhs, depth + 1);
                    return value.then(.{ .live = false, .breaks = ast.nodes.items(.tag)[node] == .@"break", .continues = is_continue });
                },
                .decl => return q.declaration(node, depth),
                .function_expr, .fn_proto, .fn_proto_one => return .{},
                .block, .block_two, .block_newline, .block_two_newline => {
                    const scope = c.locals.items.len;
                    const parent_scope_start = c.scope_start;
                    c.scope_start = scope;
                    defer c.scope_start = parent_scope_start;
                    defer c.restoreScope(scope);
                    var buffer: [2]Ast.Node.Index = undefined;
                    const statements = ast.fullBlock(&buffer, node).?.ast.statements;
                    const flow = try q.sequence(statements, depth);
                    if (flow.live and statements.len != 0) {
                        if (try q.typeOf(statements[statements.len - 1], depth + 1)) |known| try q.known.put(c.module.allocator, node, known);
                    }
                    return flow;
                },
                .@"if", .if_else => {
                    const branch = ast.fullIf(node).?.ast;
                    const condition = try q.expression(branch.cond_expr, depth + 1);
                    if (!condition.live) return condition;
                    return condition.then((try q.expression(branch.then_expr, depth + 1)).either(try q.expression(branch.else_expr, depth + 1)));
                },
                .match => {
                    const match = ast.fullMatch(node).?.ast;
                    const subjects = try q.sequence(match.subjects, depth);
                    if (!subjects.live) return subjects;
                    var prongs: Flow = .{ .live = false };
                    for (match.cases) |case| {
                        const scope = c.locals.items.len;
                        const parent_scope_start = c.scope_start;
                        c.scope_start = scope;
                        defer c.scope_start = parent_scope_start;
                        defer c.restoreScope(scope);
                        const prong = ast.fullMatchCase(case).?.ast;
                        if (prong.capture_token) |token| {
                            if (match.subjects.len == 1 and prong.values.len == 1 and ast.nodes.items(.tag)[prong.values[0]] == .enum_literal) {
                                if (try q.typeOf(match.subjects[0], depth + 1)) |known| {
                                    const name = ast.tokenSlice(ast.nodes.items(.main_token)[prong.values[0]]);
                                    if (try q.fieldType(known.ty, name)) |payload| try c.bindLocal(ast.tokenSlice(token), .{ .known = payload, .name_span = c.module.tokenSpan(token) });
                                }
                            }
                        }
                        prongs = prongs.either(try q.expression(prong.target_expr, depth + 1));
                    }
                    // Exhaustiveness and capture validity remain the ordinary
                    // checker's responsibility, not speculative flow inference.
                    return subjects.then(prongs);
                },
                .loop_condition, .loop_cont, .loop_else => return q.loop(node, depth),
                .loop_range => return q.rangeLoop(node, depth),
                .bool_and, .bool_or => {
                    const lhs = try q.expression(data.lhs, depth + 1);
                    if (!lhs.live) return lhs;
                    return lhs.then((Flow{}).either(try q.expression(data.rhs, depth + 1)));
                },
                .call, .call_one => {
                    const call = ast.fullCall(node).?;
                    if (std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@TypeOf")) return .{};
                    var flow = try q.expression(call.ast.fn_expr, depth + 1);
                    if (!flow.live) return flow;
                    flow = flow.then(try q.sequence(call.ast.args, depth));
                    if (!flow.live) return flow;
                    if (c.isPanic(call.ast.fn_expr) or try c.directNoreturn(call.ast.fn_expr)) return flow.then(.{ .live = false });
                    if (ast.nodes.items(.tag)[call.ast.fn_expr] == .field_access) {
                        const field = ast.nodes.items(.data)[call.ast.fn_expr];
                        if (try q.typeOf(field.lhs, depth + 1)) |receiver| {
                            if (c.receiverReference(receiver.ty, ast.tokenSlice(field.rhs))) |ref|
                                if (ref.module.getDeclaration(ref.id).?.noreturn) return flow.then(.{ .live = false });
                        }
                    }
                    return flow;
                },
                .struct_init, .container_decl_arg => {
                    var flow: Flow = .{};
                    for (ast.fullStructInit(node).?.fields) |field| {
                        if (!flow.live) break;
                        const rhs = if (ast.nodes.items(.tag)[field] == .container_field) ast.nodes.items(.data)[field].rhs else 0;
                        flow = flow.then(try q.expression(if (rhs == 0) field else rhs, depth + 1));
                    }
                    return flow;
                },
                .array_init, .array_init_comma, .string_literal => return q.sequence(ast.extra_data[data.lhs..data.rhs], depth),
                .array_init_two, .array_init_two_comma => return q.sequence(&.{ data.lhs, data.rhs }, depth),
                .slice => {
                    const slice = ast.slice(node).ast;
                    return q.sequence(&.{ slice.sliced, slice.start, slice.end }, depth);
                },
                .bool_not, .negation, .bit_not, .ref_of => return q.expression(data.rhs, depth + 1),
                .field_access, .unwrap, .deref => return q.expression(data.lhs, depth + 1),
                .add,
                .sub,
                .mul,
                .div,
                .mod,
                .bit_and,
                .bit_or,
                .bit_xor,
                .shl,
                .shr,
                .equal_equal,
                .bang_equal,
                .less_than,
                .greater_than,
                .less_or_equal,
                .greater_or_equal,
                .in,
                .array_access,
                .range,
                .assign,
                .assign_add,
                .assign_sub,
                .assign_mul,
                .assign_div,
                .assign_mod,
                => return q.sequence(&.{ data.lhs, data.rhs }, depth),
                .function_pipe => {
                    const flow = try q.sequence(&.{ data.rhs, data.lhs }, depth);
                    return if (flow.live and try c.directNoreturn(data.rhs)) flow.then(.{ .live = false }) else flow;
                },
                else => return .{},
            }
        }
    };

    fn loopTerminates(condition_terminal: bool, unconditional: bool, exhaustion_terminal: bool, has_break: bool) bool {
        return condition_terminal or ((unconditional or exhaustion_terminal) and !has_break);
    }

    fn rangeLoopTerminates(exhaustion_terminal: bool, has_break: bool) bool {
        return exhaustion_terminal and !has_break;
    }

    fn argumentTerminates(self: *Context, node: Ast.Node.Index, depth: usize) Error!bool {
        _ = depth;
        // Query-local descriptors must neither require nor extend a checking
        // context's template lifetime, and never create runtime environments.
        var query_arena = std.heap.ArenaAllocator.init(self.module.allocator);
        defer query_arena.deinit();
        var query: FlowQuery = .{ .context = .{
            .template_allocator = query_arena.allocator(),
            .module = self.module,
            .ir = self.ir,
            .types = self.types,
            .container = self.container,
            .concrete_type = self.concrete_type,
            .function_bindings = self.function_bindings,
            .return_type = self.return_type,
            .parent = self,
            .probing = true,
        } };
        defer query.context.bindings.deinit(self.module.allocator);
        defer query.context.locals.deinit(self.module.allocator);
        defer query.known.deinit(self.module.allocator);
        const start = self.module.diagnostics.items.len;
        defer self.module.diagnostics.shrinkRetainingCapacity(start);
        const starts: []usize = if (self.module.compilation) |comp| try self.module.allocator.alloc(usize, comp.modules.items.len) else &.{};
        defer if (starts.len != 0) self.module.allocator.free(starts);
        if (self.module.compilation) |comp| for (comp.modules.items, starts) |owner, *count| {
            count.* = owner.diagnostics.items.len;
        };
        defer if (self.module.compilation) |comp| {
            for (comp.modules.items, starts) |owner, count| owner.diagnostics.shrinkRetainingCapacity(count);
        };
        const flow = try query.expression(node, 0);
        return !flow.unknown and !flow.live;
    }

    fn inferredClosureTarget(self: *Context, node: Ast.Node.Index) Error!?GenericFunctions.Ref {
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[node] != .function_expr) return null;
        const data = ast.nodes.items(.data)[node];
        if (!TypeResolver.hasInferredSignature(ast, data.lhs)) return null;
        const descriptor = try self.templateDescriptor(data.lhs, data.rhs);
        return self.inferenceReference(.{ .module = self.module, .local = &descriptor.info });
    }

    fn genericArgument(self: *Context, node: Ast.Node.Index, defaults: bool, depth: usize) Error!GenericFunctions.Argument {
        const was_probing = self.probing;
        const was_defaulting = self.defaulting;
        self.probing = true;
        self.defaulting = false;
        defer self.probing = was_probing;
        defer self.defaulting = was_defaulting;
        const terminal = try self.argumentTerminates(node, depth + 1);
        const inferred = if (terminal) null else (try self.inferredClosureTarget(node)) orelse try self.probeBlockTemplate(node, depth + 1);
        const known = if (terminal or inferred != null) null else try self.probe(node, depth + 1);
        const template = inferred orelse if (terminal) null else try self.genericTarget(node);
        // Nondefaulting queries cannot use this candidate. Recursively building
        // it anyway makes nested generic calls repeat both query modes at every
        // level, turning an otherwise linear concrete probe into exponential work.
        const fallback = if (defaults and !terminal and known == null and template == null) try self.probeDefault(node, depth + 1) else null;
        return .{ .ty = if (known) |k| k.ty else null, .default_type = if (fallback) |k| k.ty else null, .span = self.irSpan(node), .template = template, .terminal = terminal };
    }

    fn genericArguments(self: *Context, call: Ast.full.Call, receiver: ?GenericFunctions.Argument, defaults: bool, depth: usize) Error![]GenericFunctions.Argument {
        const offset: usize = @intFromBool(receiver != null);
        const args = try self.module.allocator.alloc(GenericFunctions.Argument, call.ast.args.len + offset);
        errdefer self.module.allocator.free(args);
        if (receiver) |arg| args[0] = arg;
        var terminal = if (receiver) |arg| arg.terminal else false;
        for (call.ast.args, args[offset..]) |arg, *out| {
            out.* = if (terminal) .{ .ty = null, .span = self.irSpan(arg) } else try self.genericArgument(arg, defaults, depth);
            terminal = terminal or out.terminal;
        }
        return args;
    }

    fn inferenceReference(self: *Context, ref: GenericFunctions.Ref) GenericFunctions.Ref {
        var result = ref;
        result.analysis = self.sema;
        result.types = self.types;
        return result;
    }

    fn genericProbe(self: *Context, node: Ast.Node.Index, call: Ast.full.Call, ref: GenericFunctions.Ref, receiver: ?GenericFunctions.Argument, depth: usize) Error!?Ir.TypeId {
        const args = try self.genericArguments(call, receiver, self.defaulting, depth);
        defer self.module.allocator.free(args);
        const result = (if (self.defaulting)
            try GenericFunctions.probeDefaultResult(self.module, self.ir, self.inferenceReference(ref), args, self.irSpan(node))
        else
            try GenericFunctions.probeResult(self.module, self.ir, self.inferenceReference(ref), args, self.irSpan(node))) orelse return null;
        if (self.defaulting and self.float_defaults_only and !self.hasFloatDefault(result, 0)) return null;
        return result;
    }

    const GenericSelection = struct { id: Module.DeclId, ty: Ir.TypeId };

    fn genericSignature(self: *Context, node: Ast.Node.Index, call: Ast.full.Call, ref: GenericFunctions.Ref, receiver: ?GenericFunctions.Argument, expected: ?Known, depth: usize) Error!?GenericSelection {
        const args = try self.genericArguments(call, receiver, true, depth);
        defer self.module.allocator.free(args);
        const bindings = (try GenericFunctions.infer(self.module, self.ir, self.inferenceReference(ref), args, if (expected) |want| .{ .ty = want.ty, .span = want.annotation orelse self.irSpan(node) } else null, self.irSpan(node))) orelse return null;
        defer self.module.allocator.free(bindings);
        return self.demandGeneric(node, ref, bindings);
    }

    fn demandGeneric(self: *Context, node: Ast.Node.Index, ref: GenericFunctions.Ref, bindings: []const Module.TypeBinding) Error!?GenericSelection {
        const specialized_id = if (self.sema) |analysis|
            (try analysis.specializeFunction(self.module, ref, bindings, self.specialization_depth, self.irSpan(node))) orelse return null
        else blk: {
            const template = ref.module.getDeclaration(ref.id).?;
            const template_id = if (ref.container_type) |ty|
                ref.module.lookupConcreteMethod(template.container.?, @backingInt(ty), ref.module.sourceSlice(template.name_span).?) orelse return null
            else
                ref.id;
            for (ref.module.declarations.items, 0..) |decl, i| {
                if (decl.function_template != template_id or decl.function_bindings.len != bindings.len) continue;
                var equal = true;
                for (decl.function_bindings, bindings) |a, b| if (a.ty != b.ty) {
                    equal = false;
                    break;
                };
                if (equal) break :blk @as(Module.DeclId, @fromBackingInt(@intCast(i)));
            }
            return null;
        };
        const id = self.qualify(ref.module, specialized_id);
        const known = (try self.globalType(id)) orelse return null;
        return .{ .id = id, .ty = known.ty };
    }

    fn genericValue(self: *Context, node: Ast.Node.Index, ref: GenericFunctions.Ref, expected: ?Known) Error!?Ir.TypeId {
        const want = expected orelse return self.fail(.generic_function_ambiguous, node, ref.span());
        const ty = self.ir.getType(want.ty).?;
        if (ty != .function) return self.fail(.generic_function_context, node, want.annotation);
        const args = try self.module.allocator.alloc(GenericFunctions.Argument, ty.function.params.len);
        defer self.module.allocator.free(args);
        for (args, ty.function.params) |*arg, param| arg.* = .{ .ty = param, .span = want.annotation orelse self.irSpan(node) };
        const bindings = (try GenericFunctions.infer(self.module, self.ir, self.inferenceReference(ref), args, .{ .ty = ty.function.result, .span = want.annotation orelse self.irSpan(node) }, self.irSpan(node))) orelse return null;
        defer self.module.allocator.free(bindings);
        if (ref.local != null) return self.specializeLocal(node, ref, bindings, expected);
        const selected = (try self.demandGeneric(node, ref, bindings)) orelse return null;
        if (try self.fit(selected.ty, expected, node) == null) return null;
        if (self.emitter) |emitter| try emitter.record(node, selected.ty, self.irSpan(node), .{ .function_ref = emitter.functions[@backingInt(selected.id)].? });
        return selected.ty;
    }

    const TerminalCall = union(enum) { live, checked: ?Ir.TypeId };

    fn genericTerminalCall(self: *Context, node: Ast.Node.Index, call: Ast.full.Call, ref: GenericFunctions.Ref, receiver: ?GenericFunctions.Argument, expected: ?Known, depth: usize) Error!TerminalCall {
        const args = try self.genericArguments(call, receiver, false, depth);
        defer self.module.allocator.free(args);
        var terminal = false;
        for (args) |arg| terminal = terminal or arg.terminal;
        if (!terminal) return .live;
        const params = (try GenericFunctions.terminalParameters(self.module, self.ir, self.inferenceReference(ref), args, self.irSpan(node))) orelse return .{ .checked = null };
        defer self.module.allocator.free(params);
        const offset: usize = @intFromBool(receiver != null);
        if (receiver) |arg| {
            const field = self.module.source.ast.nodes.items(.data)[call.ast.fn_expr];
            if (self.ir.getType(arg.ty.?).? == .reference) {
                switch (try self.receiverArgument(field.lhs, arg.ty.?, depth + 1)) {
                    .ready => {},
                    .terminal => return .{ .checked = if (expected) |want| want.ty else try self.ir.internType(.void) },
                    .failed => return .{ .checked = null },
                }
            } else if (!try self.receiverValue(field.lhs, arg.ty.?, depth + 1)) return .{ .checked = null };
        }
        const related = ref.span();
        for (call.ast.args, params[offset..]) |arg, param| {
            _ = (try self.callArgument(arg, if (param) |p| .{ .ty = p, .annotation = related } else null, depth + 1)) orelse return .{ .checked = null };
            if (self.terminated) return .{ .checked = if (expected) |want| want.ty else try self.ir.internType(.void) };
        }
        // A speculative proof must never turn source input into a compiler
        // assertion if the query and checker disagree.
        return .{ .checked = try self.fail(.generic_function_inference_unsupported, node, related) };
    }

    fn callArgument(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const want = expected orelse return self.valueArgument(node, expected, depth);
        const formal = self.ir.getType(want.ty).?;
        if (formal != .reference) return self.valueArgument(node, expected, depth);
        const ast = &self.module.source.ast;
        const binding: Binding = switch (ast.nodes.items(.tag)[node]) {
            .ref_of => (try self.createBorrow(node, want.ty, false, null, self.span(node), depth)) orelse return if (self.terminated) want.ty else null,
            .identifier => blk: {
                const name = ast.tokenSlice(ast.firstToken(node));
                const binding = (try self.captureBinding(name, node)) orelse return self.fail(.unknown_name, node, null);
                if (!binding.borrowed) return self.fail(.expression_type_mismatch, node, want.annotation);
                const actual = self.ir.getType(binding.known.ty).?;
                if (actual != .reference or actual.reference.child != formal.reference.child or (formal.reference.mutable and !actual.reference.mutable))
                    return self.fail(.expression_type_mismatch, node, want.annotation);
                break :blk binding;
            },
            else => return self.valueArgument(node, expected, depth),
        };
        if (self.emitter) |emitter| {
            const unit = try self.ir.internType(.void);
            // Freeze a rebindable reference before any later argument executes.
            const borrow = if (binding.reference_slot) try emitter.append(unit, self.irSpan(node), .{ .reference_load = binding.borrow.? }) else binding.borrow.?;
            try emitter.record(node, unit, self.irSpan(node), .{ .reference_argument = .{ .borrow = borrow, .ty = want.ty } });
        }
        // Keep captured-owner call protection until the enclosing call has
        // emitted, including calls made while evaluating subsequent arguments.
        for (binding.loan_owners) |loan| try self.reserveCallOwner(loan);
        if (binding.loan_owner) |loan| try self.reserveCallOwner(loan);
        return want.ty;
    }

    fn reserveCallOwner(self: *Context, loan: LoanOwner) Error!void {
        const reservation = try self.template_allocator.?.create(Reservation);
        reservation.* = .{ .owner = loan.owner, .origin = loan.origin, .parent = self.reservation, .reads_allowed = true, .snapshot = true };
        self.reservation = reservation;
    }

    fn valueArgument(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ty = (try self.expression(node, expected, depth)) orelse return null;
        return ty;
    }

    fn inferredClosureCall(self: *Context, node: Ast.Node.Index, call: Ast.full.Call, ref: GenericFunctions.Ref, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const args = try self.genericArguments(call, null, true, depth);
        defer self.module.allocator.free(args);
        const ty = (try GenericFunctions.inferClosureCall(self.module, self.ir, self.inferenceReference(ref), args, if (expected) |want| .{ .ty = want.ty, .span = want.annotation orelse self.irSpan(node) } else null, self.irSpan(node))) orelse return null;
        // Inference is read-only; ordinary closure checking captures and emits
        // the callee before evaluating any runtime argument.
        if (try self.expression(call.ast.fn_expr, .{ .ty = ty }, depth + 1) == null) return null;
        const function = self.ir.getType(ty).?.function;
        for (call.ast.args, function.params) |arg, param| {
            if (try self.callArgument(arg, .{ .ty = param, .annotation = ref.span() }, depth + 1) == null) return null;
            if (self.terminated) return if (expected) |want| want.ty else function.result;
        }
        return self.finishCall(node, call.ast.fn_expr, function.result, expected);
    }

    fn genericCall(self: *Context, node: Ast.Node.Index, call: Ast.full.Call, reference: GenericFunctions.Ref, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        var ref = reference;
        if (ref.local) |info| {
            const template: *Template = @constCast(@fieldParentPtr("info", info));
            if (!template.created) {
                const created = (try self.createTemplate(call.ast.fn_expr, info.proto, info.body)) orelse return null;
                ref.local = &created.info;
            }
        }
        switch (try self.genericTerminalCall(node, call, ref, null, expected, depth)) {
            .live => {},
            .checked => |ty| return ty,
        }
        if (ref.local != null) {
            const args = try self.genericArguments(call, null, true, depth);
            defer self.module.allocator.free(args);
            const bindings = (try GenericFunctions.infer(self.module, self.ir, self.inferenceReference(ref), args, if (expected) |want| .{ .ty = want.ty, .span = want.annotation orelse self.irSpan(node) } else null, self.irSpan(node))) orelse return null;
            defer self.module.allocator.free(bindings);
            const ty = (try self.specializeLocal(call.ast.fn_expr, ref, bindings, null)) orelse return null;
            const function = self.ir.getType(ty).?.function;
            for (call.ast.args, function.params) |arg, param| {
                if (try self.callArgument(arg, .{ .ty = param, .annotation = ref.span() }, depth + 1) == null) return null;
                if (self.terminated) return if (expected) |want| want.ty else function.result;
            }
            return self.finishCall(node, call.ast.fn_expr, function.result, expected);
        }
        const selected = (try self.genericSignature(node, call, ref, null, expected, depth)) orelse return null;
        const function = self.ir.getType(selected.ty).?.function;
        if (self.emitter) |emitter| try emitter.record(call.ast.fn_expr, selected.ty, self.irSpan(call.ast.fn_expr), .{ .function_ref = emitter.functions[@backingInt(selected.id)].? });
        for (call.ast.args, function.params) |arg, param| {
            if (try self.callArgument(arg, .{ .ty = param, .annotation = ref.span() }, depth + 1) == null) return null;
            if (self.terminated) return if (expected) |want| want.ty else function.result;
        }
        return self.finishCall(node, call.ast.fn_expr, function.result, expected);
    }

    fn isAssertion(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        return ast.nodes.items(.tag)[node] == .builtin_literal and
            std.mem.eql(u8, ast.tokenSlice(ast.nodes.items(.main_token)[node]), "@assert");
    }

    fn isAscription(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        return ast.nodes.items(.tag)[node] == .builtin_literal and
            std.mem.eql(u8, ast.tokenSlice(ast.nodes.items(.main_token)[node]), "@as");
    }

    fn isDefault(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        return ast.nodes.items(.tag)[node] == .builtin_literal and
            std.mem.eql(u8, ast.tokenSlice(ast.nodes.items(.main_token)[node]), "@default");
    }

    const DefaultPlan = union(enum) { data, factory: PrintableHook };

    fn defaultPlan(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId) Error!?DefaultPlan {
        var nominal = self.ir.getType(ty).?;
        switch (nominal) {
            .boolean, .integer, .float, .rune, .string, .array, .range => return .data,
            .record, .enumeration => {},
            else => {
                _ = try self.fail(.no_default_value, node, null);
                return null;
            },
        }
        if (!(nominal == .record and nominal.record.anonymous != .none)) {
            const source = if (nominal == .record) nominal.record.source else nominal.enumeration.source;
            const identity = if (nominal == .record) nominal.record.identity else nominal.enumeration.identity;
            const owner = if (self.module.compilation) |comp| comp.getModule(source).? else self.module;
            const container: Module.DeclId = @fromBackingInt(identity);
            const concrete = if (nominal == .record and nominal.record.type_args.len != 0) @as(?u32, @backingInt(ty)) else null;
            if (!self.probing and concrete != null) {
                _ = (try TypeResolver.instantiateArguments(owner, self.ir, container, nominal.record.type_args, 0)) orelse return null;
                nominal = self.ir.getType(ty).?;
            }
            const method = owner.lookupConcreteDefault(container, concrete) orelse
                (if (self.probing and concrete != null) owner.lookupDefault(container) else null);
            if (method) |id| {
                const declaration = owner.getDeclaration(id).?;
                const function = owner.source.ast.declFunction(declaration.node);
                if ((source != self.module.source.id and !declaration.public) or declaration.is_generic_function or declaration.noreturn or function == null) {
                    _ = try self.fail(.invalid_default_signature, node, declaration.name_span);
                    return null;
                }
                const qualified = self.qualify(owner, id);
                const signature_id = if (self.probing)
                    (try TypeResolver.resolveInScopeReadOnly(owner, self.ir, function.?.proto_node, declaration.container, concrete, declaration.function_bindings)) orelse return null
                else if (try self.globalType(qualified)) |known| known.ty else return null;
                const signature = self.ir.getType(signature_id).?;
                if (signature != .function or signature.function.params.len != 0 or signature.function.result != ty) {
                    _ = try self.fail(.invalid_default_signature, node, declaration.name_span);
                    return null;
                }
                return .{ .factory = .{ .method = qualified, .signature = signature_id } };
            }
        }
        if (nominal == .record and !nominal.record.tagged) {
            if (self.probing and !try TypeResolver.completeRecordDefaultsReadOnly(self.module, self.ir, ty)) return null;
            for (self.ir.getType(ty).?.record.fields) |field| {
                if (field.default == null) {
                    _ = try self.fail(.no_default_value, node, field.span);
                    return null;
                }
            }
            return .data;
        }
        _ = try self.fail(.no_default_value, node, null);
        return null;
    }

    fn defaultExpression(self: *Context, node: Ast.Node.Index, call: Ast.full.Call, expected: ?Known) Error!?Ir.TypeId {
        if (call.ast.args.len != 1) return self.fail(.argument_count_mismatch, node, null);
        const ty = (try self.resolveType(call.ast.args[0])) orelse return null;
        const plan = (try self.defaultPlan(node, ty)) orelse return null;
        if (try self.fit(ty, expected, node) == null) return null;
        if (self.emitter) |emitter| {
            switch (plan) {
                .factory => |hook| {
                    const callee = try emitter.append(hook.signature, self.irSpan(node), .{ .function_ref = emitter.functions[@backingInt(hook.method)] orelse return error.InvalidFunctionId });
                    if (!try self.emitCall(node, ty, .{ .callee = callee, .args = &.{} })) return null;
                },
                .data => switch (self.ir.getType(ty).?) {
                    .array => try emitter.record(node, ty, self.irSpan(node), .{ .array_literal = &.{} }),
                    .range => |child| {
                        const integer = self.ir.getType(child).?.integer;
                        const zero = try emitter.append(child, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = child, .value = if (integer.signedness == .signed) .{ .signed_integer = 0 } else .{ .unsigned_integer = 0 } }) });
                        try emitter.record(node, ty, self.irSpan(node), .{ .range_init = .{ .start = zero, .end = zero, .inclusive = false } });
                    },
                    .record => |record| {
                        const fields = try emitter.allocator.alloc(Ir.ValueId, record.fields.len);
                        for (record.fields, fields) |field, *value| value.* = try self.materializeDefault(field.default.?, node);
                        try emitter.record(node, ty, self.irSpan(node), .{ .record_init = fields });
                    },
                    else => |scalar| {
                        const value: Ir.Constant.Value = switch (scalar) {
                            .boolean => .{ .boolean = false },
                            .integer => |integer| if (integer.signedness == .signed) .{ .signed_integer = 0 } else .{ .unsigned_integer = 0 },
                            .float => .{ .float_bits = 0 },
                            .rune => .{ .rune = 0 },
                            .string => .{ .string = "" },
                            else => unreachable,
                        };
                        try emitter.record(node, ty, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = ty, .value = value }) });
                    },
                },
            }
        }
        return ty;
    }

    fn ascribedType(self: *Context, call: Ast.full.Call) Error!?Known {
        if (call.ast.args.len != 2) return null;
        const node = call.ast.args[0];
        const ty = (try self.resolveType(node)) orelse return null;
        return .{ .ty = ty, .annotation = self.span(node) };
    }

    fn staticMethod(self: *Context, node: Ast.Node.Index) Error!?Module.DeclId {
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[node] != .field_access) return null;
        const data = ast.nodes.items(.data)[node];
        if (self.hasLexicalRoot(node)) return null;
        if (self.module.compilation) |comp| if (comp.reference(self.module, node)) |ref| {
            const owner = comp.getModule(ref.source).?;
            if (!self.probing) if (self.sema) |analysis| try analysis.syncEntries(owner);
            return self.qualify(owner, ref.local);
        };
        if (ast.nodes.items(.tag)[data.lhs] == .identifier) {
            const name = ast.tokenSlice(ast.firstToken(data.lhs));
            if (self.bindings.contains(name)) return null;
            const id = self.valueDeclaration(name) orelse return null;
            if (!self.getDeclaration(id).is_type_alias and !TypeResolver.isThisAlias(&self.declarationModule(id).source.ast, self.getDeclaration(id).node)) return null;
        } else if (ast.fullCall(data.lhs)) |call| {
            if (TypeResolver.genericTarget(self.module, call.ast.fn_expr) == null and !std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@This")) return null;
        } else {
            const comp = self.module.compilation orelse return null;
            const ref = comp.reference(self.module, data.lhs) orelse return null;
            if (!comp.getModule(ref.source).?.getDeclaration(ref.local).?.is_type_alias) return null;
        }
        const ty = (try self.resolveType(data.lhs)) orelse return null;
        if (!self.probing) if (self.sema) |analysis| try analysis.syncEntries(self.module);
        return self.nominalMethod(ty, ast.tokenSlice(data.rhs));
    }

    // Method lookup alone sees through a reference; field lookup keeps the
    // original type so callable fields still require an explicit dereference.
    fn receiverType(self: *Context, ty: Ir.TypeId) Ir.TypeId {
        const value = self.ir.getType(ty).?;
        return if (value == .reference) value.reference.child else ty;
    }

    fn receiverReference(self: *Context, source_ty: Ir.TypeId, name: []const u8) ?GenericFunctions.Ref {
        const ty = self.receiverType(source_ty);
        if (self.fieldIndex(ty, name) != null) return null;
        const nominal = self.ir.getType(ty).?;
        if (nominal == .record and nominal.record.anonymous != .none) return null;
        const source = switch (nominal) {
            .record => |r| r.source,
            .enumeration => |e| e.source,
            else => return null,
        };
        const identity = if (nominal == .record) nominal.record.identity else nominal.enumeration.identity;
        const owner = if (self.module.compilation) |comp| comp.getModule(source).? else self.module;
        const id = owner.lookupMethod(@fromBackingInt(@intCast(identity)), name) orelse return null;
        const decl = owner.getDeclaration(id).?;
        if (owner.source.ast.declFunction(decl.node) == null or (owner != self.module and !decl.public)) return null;
        return .{ .module = owner, .id = id, .container_type = if (nominal == .record and nominal.record.type_args.len != 0) ty else null };
    }

    fn receiverArgumentType(self: *Context, source_ty: Ir.TypeId, name: []const u8) Error!Ir.TypeId {
        const ref = self.receiverReference(source_ty, name) orelse return source_ty;
        const ty = self.receiverType(source_ty);
        const ast = &ref.module.source.ast;
        const function = ast.declFunction(ref.module.getDeclaration(ref.id).?.node).?;
        var params = ast.fullFnProto(function.proto_node).?.iterate(ast);
        const first = params.next() orelse return ty;
        if (ast.nodes.items(.tag)[first.type_expr] != .ref_type) return ty;
        return self.ir.internType(.{ .reference = .{ .child = ty, .mutable = ast.nodes.items(.data)[first.type_expr].lhs != 0 } });
    }

    const ReceiverArgument = enum { ready, terminal, failed };

    fn receiverArgument(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId, depth: usize) Error!ReceiverArgument {
        const reference = self.ir.getType(ty).?.reference;
        const ast = &self.module.source.ast;
        const implicit = if (try self.probe(node, depth + 1)) |known| self.ir.getType(known.ty).? == .reference else false;
        const binding = if (ast.nodes.items(.tag)[node] == .deref or implicit) blk: {
            const binding = (if (implicit) try self.dereferenceOperand(node, node) else try self.dereferenceBinding(node)) orelse return .failed;
            if (reference.mutable and !binding.mutable) {
                _ = try self.fail(.immutable_assignment, node, binding.name_span);
                return .failed;
            }
            if (self.mutationOrigin(binding)) |origin| {
                _ = try self.fail(.borrow_conflict, node, origin);
                return .failed;
            }
            break :blk binding;
        } else blk: {
            // Check writability before constructing the ordinary owner loan.
            var owner_node = node;
            while (ast.nodes.items(.tag)[owner_node] == .field_access) owner_node = ast.nodes.items(.data)[owner_node].lhs;
            const indexed = ast.nodes.items(.tag)[owner_node] == .array_access;
            if (indexed) owner_node = ast.nodes.items(.data)[owner_node].lhs;
            if (ast.nodes.items(.tag)[owner_node] == .identifier) {
                if (self.lookupBinding(ast.tokenSlice(ast.firstToken(owner_node)))) |owner| {
                    const owner_type = self.ir.getType(owner.known.ty).?;
                    const writable = if (indexed and owner_type == .array) owner_type.array.mutable else owner.mutable;
                    if (reference.mutable and !writable) {
                        _ = try self.fail(.immutable_assignment, node, owner.name_span);
                        return .failed;
                    }
                }
            }
            break :blk (try self.createBorrowPlace(node, node, ty, false, null, self.span(node), depth)) orelse return if (self.terminated) .terminal else .failed;
        };
        if (self.emitter) |emitter| {
            try emitter.record(node, try self.ir.internType(.void), self.irSpan(node), .{ .reference_argument = .{ .borrow = binding.borrow.?, .ty = ty } });
        }
        for (binding.loan_owners) |loan| try self.reserveReceiverOwner(loan);
        try self.reserveReceiverOwner(binding.loan_owner orelse .{ .owner = binding.name_span, .origin = self.irSpan(node) });
        return .ready;
    }

    fn reserveReceiverOwner(self: *Context, loan: LoanOwner) Error!void {
        // Keep deferred captured-call protection as well as exclusive source
        // access protection; no two-phase activation window is introduced.
        try self.reserveCallOwner(loan);
        const reservation = try self.template_allocator.?.create(Reservation);
        reservation.* = .{ .owner = loan.owner, .origin = loan.origin, .parent = self.reservation };
        self.reservation = reservation;
    }

    fn receiverGeneric(self: *Context, ty: Ir.TypeId, name: []const u8) ?GenericFunctions.Ref {
        const ref = self.receiverReference(ty, name) orelse return null;
        return if (ref.module.getDeclaration(ref.id).?.is_generic_function) ref else null;
    }

    fn probeReceiverSignature(self: *Context, ty: Ir.TypeId, name: []const u8) Error!?Known {
        const ref = self.receiverReference(ty, name) orelse return null;
        const decl = ref.module.getDeclaration(ref.id).?;
        if (decl.is_generic_function or decl.noreturn) return null;
        const start = ref.module.diagnostics.items.len;
        defer ref.module.diagnostics.shrinkRetainingCapacity(start);
        const function = ref.module.source.ast.declFunction(decl.node).?;
        const signature = (try TypeResolver.resolveInScopeReadOnly(ref.module, self.ir, function.proto_node, decl.container, if (ref.container_type) |concrete| @backingInt(concrete) else null, &.{})) orelse return null;
        return .{ .ty = signature, .annotation = decl.name_span };
    }

    fn receiverMethod(self: *Context, source_ty: Ir.TypeId, name: []const u8) ?Module.DeclId {
        const ty = self.receiverType(source_ty);
        if (self.fieldIndex(ty, name) != null) return null;
        return self.nominalMethod(ty, name);
    }

    fn receiverValue(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId, depth: usize) Error!bool {
        if (try self.probe(node, depth + 1)) |known| {
            if (self.ir.getType(known.ty).? == .reference) {
                // Snapshot the pointee, not its capability, before later args.
                const binding = (try self.dereferenceOperand(node, node)) orelse return false;
                if (self.emitter) |emitter| try emitter.record(node, ty, self.irSpan(node), .{ .borrow_read = binding.borrow.? });
            }
        }
        return true;
    }

    fn directNoreturn(self: *Context, node: Ast.Node.Index) Error!bool {
        const ast = &self.module.source.ast;
        const id = if (ast.nodes.items(.tag)[node] == .identifier) blk: {
            const name = self.module.sourceSlice(self.span(node)).?;
            if (self.bindings.contains(name)) return false;
            break :blk self.valueDeclaration(name) orelse return false;
        } else (try self.staticMethod(node)) orelse return false;
        if (self.getDeclaration(id).is_generic_function) {
            if (GenericFunctions.target(self.module, node)) |ref| return ref.module.getDeclaration(ref.id).?.noreturn;
        }
        return self.getDeclaration(id).noreturn;
    }

    fn finishCall(self: *Context, node: Ast.Node.Index, callee: Ast.Node.Index, result: Ir.TypeId, expected: ?Known) Error!?Ir.TypeId {
        if (!self.terminated and try self.directNoreturn(callee)) {
            if (self.emitter) |emitter| {
                if (!try self.emitNode(node, result)) return null;
                self.terminal = try emitter.value(node);
            }
            self.terminated = true;
        }
        return self.fit(result, expected, node);
    }

    // Field syntax alone may expose a named reference's record child. Keep
    // indexing and ordinary reference values on their explicit-deref paths.
    fn fieldBaseType(self: *Context, ty: Ir.TypeId) Ir.TypeId {
        const nominal = self.ir.getType(ty).?;
        if (nominal == .reference and self.ir.getType(nominal.reference.child).? == .record)
            return nominal.reference.child;
        return ty;
    }

    fn fieldStorageBinding(self: *Context, root: Ast.Node.Index, access: Ast.Node.Index) Error!?Binding {
        const binding = (try self.storageBinding(root)) orelse return null;
        if (self.ir.getType(binding.known.ty).? == .reference and self.fieldBaseType(binding.known.ty) != binding.known.ty)
            return self.dereferenceOperand(access, root);
        return binding;
    }

    fn fieldProjection(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Ir.TypeId {
        if (try self.probe(node, depth)) |known| {
            if (self.fieldBaseType(known.ty) != known.ty) {
                const binding = (try self.dereferenceOperand(node, node)) orelse return null;
                if (self.emitter) |emitter| try emitter.record(node, binding.known.ty, self.irSpan(node), .{ .borrow_read = binding.borrow.? });
                return binding.known.ty;
            }
        }
        return self.projection(node, null, depth);
    }

    fn fieldIndex(self: *Context, ty: Ir.TypeId, name: []const u8) ?u32 {
        const record = self.ir.getType(ty).?;
        if (record != .record) return null;
        return Module.recordFieldIndex(record.record, name);
    }

    fn emitCall(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId, call: @FieldType(Ir.Operation, "call")) Error!bool {
        const emitter = self.emitter.?;
        const value = try emitter.append(ty, self.irSpan(node), .{ .call = call });
        try emitter.values.put(emitter.allocator, node, value);
        return true;
    }

    const PrintableHook = struct { method: Module.DeclId, signature: Ir.TypeId };
    const PrintableTypes = std.AutoHashMapUnmanaged(Ir.TypeId, ?PrintableHook);

    fn registerComparable(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId, visited: *PrintableTypes) Error!bool {
        if (visited.contains(ty)) return true;
        try visited.put(self.module.allocator, ty, null);
        const nominal = self.ir.getType(ty).?;
        switch (nominal) {
            .boolean, .integer, .float, .rune, .string => return true,
            .array => |element| return self.registerComparable(node, element.child, visited),
            .record, .enumeration => {},
            else => {
                _ = try self.fail(.operator_not_supported, node, null);
                return false;
            },
        }
        const diagnostics_before = self.module.diagnostics.items.len;
        const hook = try self.findOperator(node, &.{ ty, ty }, .equal);
        if (self.module.diagnostics.items.len != diagnostics_before) return false;
        if (hook) |selected| {
            const method = selected.method;
            try visited.put(self.module.allocator, ty, selected);
            if (self.emitter) |emitter| {
                const function = emitter.functions[@backingInt(method)] orelse return error.InvalidFunctionId;
                try self.ir.setTypeEquality(ty, function);
            }
            return true;
        }
        if (self.emitter != null and !(nominal == .record and nominal.record.anonymous != .none)) try self.ir.setTypeEquality(ty, null);
        if (nominal == .record) {
            if (self.probing and !try TypeResolver.completeRecordReadOnly(self.module, self.ir, ty)) return false;
            const record = self.ir.getType(ty).?.record;
            for (record.fields) |field| {
                if (record.tagged and self.ir.getType(field.ty).? == .void) continue;
                if (!try self.registerComparable(node, field.ty, visited)) return false;
            }
        }
        return true;
    }

    fn registerPrintable(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId, visited: *PrintableTypes, _: bool) Error!bool {
        if (visited.contains(ty)) return true;
        try visited.put(self.module.allocator, ty, null);
        const nominal = self.ir.getType(ty).?;
        switch (nominal) {
            .boolean, .integer, .float, .rune, .string => return true,
            .array => |element| return self.registerPrintable(node, element.child, visited, false),
            .array_view => |child| return self.registerPrintable(node, child, visited, false),
            .range => |element| return self.ir.getType(element).? == .integer,
            .record, .enumeration => {},
            else => {
                _ = try self.fail(.unsupported_body_expression, node, null);
                return false;
            },
        }
        // Even a private hook opts out of structural printing. Never bypass an
        // owner's formatting policy, including for fields and union payloads.
        if (try self.nominalStringifierIncludingPrivate(ty)) |method| {
            const declaration = self.getDeclaration(method);
            if (self.declarationModule(method).source.id != self.module.source.id and !declaration.public) {
                _ = try self.fail(.invalid_to_string, node, null);
                return false;
            }
            if (declaration.is_generic_function or declaration.noreturn or self.declarationModule(method).source.ast.declFunction(declaration.node) == null) {
                _ = try self.fail(.invalid_to_string, node, declaration.name_span);
                return false;
            }
            // Demand signatures even for backend-only calls, so Sema's work
            // queue checks their bodies and Lowering allocates function IDs.
            const signature_id = if (self.probing) blk: {
                const owner = self.declarationModule(method);
                const concrete = if (nominal == .record and nominal.record.type_args.len != 0) @as(?u32, @backingInt(ty)) else declaration.concrete_type;
                break :blk (try TypeResolver.resolveInScopeReadOnly(owner, self.ir, owner.source.ast.declFunction(declaration.node).?.proto_node, declaration.container, concrete, declaration.function_bindings)) orelse return false;
            } else if (try self.globalType(method)) |known| known.ty else {
                _ = try self.fail(.invalid_to_string, node, null);
                return false;
            };
            const signature = self.ir.getType(signature_id).?;
            if (signature != .function or signature.function.params.len != 1 or !self.stringifierParameter(signature.function.params[0], ty) or self.ir.getType(signature.function.result).? != .string) {
                _ = try self.fail(.invalid_to_string, node, self.getDeclaration(method).name_span);
                return false;
            }
            try visited.put(self.module.allocator, ty, .{ .method = method, .signature = signature_id });
            if (self.emitter) |emitter| {
                // Backend-only nested hooks participate in the completed proof.
                const function = emitter.functions[@backingInt(method)] orelse return error.InvalidFunctionId;
                try self.ir.setTypeFormatting(ty, try self.printedTypeName(ty, max_recursive_depth), function);
            }
            return true;
        }
        if (self.emitter != null and !(nominal == .record and nominal.record.anonymous != .none)) try self.ir.setTypeFormatting(ty, try self.printedTypeName(ty, max_recursive_depth), null);
        if (nominal == .record) {
            // Signature demands may grow the type pool, so reacquire the layout.
            const record = self.ir.getType(ty).?.record;
            for (record.fields) |field| {
                if (record.tagged and self.ir.getType(field.ty).? == .void) continue;
                if (!try self.registerPrintable(node, field.ty, visited, false)) return false;
            }
        }
        return true;
    }

    // Classify syntax before resolving: speculative type resolution of ordinary
    // values would both diagnose valid values and publish unrelated methods.
    fn printableTypeSyntax(self: *Context, node: Ast.Node.Index, remaining: usize) bool {
        if (remaining == 0) return false;
        const ast = &self.module.source.ast;
        const tag = ast.nodes.items(.tag)[node];
        if ((tag == .range and ast.nodes.items(.data)[node].lhs == 0) or tag == .array_type or tag == .array_view_type or tag == .fn_proto or tag == .fn_proto_one) return true;
        var root = node;
        while (ast.nodes.items(.tag)[root] == .field_access) root = ast.nodes.items(.data)[root].lhs;
        if (ast.nodes.items(.tag)[root] == .identifier) {
            const name = ast.tokenSlice(ast.firstToken(root));
            if (self.lookupBinding(name) != null) return false;
        }
        if (ast.fullCall(node)) |call| {
            return std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@TypeOf") or
                (call.ast.args.len == 0 and self.container != null and std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@This")) or
                (self.printableTypeSyntax(call.ast.fn_expr, remaining - 1) and TypeResolver.genericTarget(self.module, call.ast.fn_expr) != null);
        }
        if (tag == .field_access) {
            const comp = self.module.compilation orelse return false;
            const ref = comp.reference(self.module, node) orelse return false;
            return comp.getModule(ref.source).?.getDeclaration(ref.local).?.is_type_alias;
        }
        if (tag != .identifier and tag != .type_variable) return false;
        const name = ast.tokenSlice(ast.firstToken(node));
        for (self.function_bindings) |binding| if (std.mem.eql(u8, name, binding.name)) return true;
        if (self.concrete_type != null) {
            const decl = ast.decl(self.module.getDeclaration(self.container.?).?.node).ast;
            var params = ast.fullFnProto(decl.type_node).?.iterate(ast);
            while (params.next()) |param| if (std.mem.eql(u8, name, ast.tokenSlice(param.name_token.?))) return true;
        }
        if (self.valueDeclaration(name)) |id| {
            const decl = self.getDeclaration(id);
            return decl.is_type_alias or TypeResolver.isThisAlias(&self.declarationModule(id).source.ast, decl.node);
        }
        return isPrimitive(name) and !std.mem.eql(u8, name, "true") and !std.mem.eql(u8, name, "false");
    }

    fn printedTypeName(self: *Context, ty: Ir.TypeId, remaining: usize) Error![]const u8 {
        const a = self.emitter.?.allocator;
        if (remaining == 0) return "...";
        return switch (self.ir.getType(ty).?) {
            .void => "void",
            .boolean => "bool",
            .rune => "rune",
            .string => "str",
            .integer => |integer| try std.fmt.allocPrint(a, "{s}{d}", .{ if (integer.signedness == .signed) "i" else "u", integer.bits }),
            .float => |bits| try std.fmt.allocPrint(a, "f{d}", .{bits}),
            .array => |array| try std.fmt.allocPrint(a, "[]{s}{s}", .{ if (array.mutable) "mut " else "", try self.printedTypeName(array.child, remaining - 1) }),
            .array_view => |child| try std.fmt.allocPrint(a, "&[{s}]", .{try self.printedTypeName(child, remaining - 1)}),
            .reference => |reference| try std.fmt.allocPrint(a, "&{s}{s}", .{ if (reference.mutable) "mut " else "", try self.printedTypeName(reference.child, remaining - 1) }),
            .range => |element| try std.fmt.allocPrint(a, "..{s}", .{try self.printedTypeName(element, remaining - 1)}),
            .function => |function| blk: {
                var text: []const u8 = "(";
                for (function.params, 0..) |param, i| text = try std.fmt.allocPrint(a, "{s}{s}{s}", .{ text, if (i == 0) "" else ", ", try self.printedTypeName(param, remaining - 1) });
                break :blk try std.fmt.allocPrint(a, "{s}) -> {s}", .{ text, try self.printedTypeName(function.result, remaining - 1) });
            },
            .enumeration => |enumeration| enumeration.name,
            .record => |record| blk: {
                if (record.anonymous != .none) {
                    var text: []const u8 = "struct{ ";
                    for (record.fields, 0..) |field, i| {
                        text = try std.fmt.allocPrint(a, "{s}{s}{s}{s}{s}", .{ text, if (i == 0) "" else ", ", if (record.anonymous == .named) field.name else "", if (record.anonymous == .named) ": " else "", try self.printedTypeName(field.ty, remaining - 1) });
                    }
                    break :blk try std.fmt.allocPrint(a, "{s} }}", .{text});
                }
                const owner = if (self.module.compilation) |comp| comp.getModule(record.source).? else self.module;
                const decl = owner.getDeclaration(@fromBackingInt(record.identity)).?;
                var text = owner.sourceSlice(decl.name_span).?;
                if (record.type_args.len == 0) break :blk text;
                text = try std.fmt.allocPrint(a, "{s}(", .{text});
                for (record.type_args, 0..) |arg, i| text = try std.fmt.allocPrint(a, "{s}{s}{s}", .{ text, if (i == 0) "" else ", ", try self.printedTypeName(arg, remaining - 1) });
                break :blk try std.fmt.allocPrint(a, "{s})", .{text});
            },
        };
    }

    fn printExpression(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Ir.TypeId {
        if (!self.printableTypeSyntax(node, max_recursive_depth)) return self.expression(node, null, depth);
        const ty = (try self.resolveType(node)) orelse return null;
        const string = try self.ir.internType(.string);
        if (self.emitter) |emitter| {
            const constant = try self.ir.internConstant(.{ .ty = string, .value = .{ .string = try self.printedTypeName(ty, max_recursive_depth) } });
            try emitter.record(node, string, self.irSpan(node), .{ .constant = constant });
        }
        return string;
    }

    fn stringifierParameter(self: *Context, parameter: Ir.TypeId, owner: Ir.TypeId) bool {
        if (parameter == owner) return true;
        const ty = self.ir.getType(parameter).?;
        return ty == .reference and !ty.reference.mutable and ty.reference.child == owner;
    }

    fn convertPrintable(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        var visited: PrintableTypes = .empty;
        defer visited.deinit(self.module.allocator);
        if (!try self.registerPrintable(node, ty, &visited, true)) return false;
        if (visited.get(ty).?) |hook| {
            // Convert this snapshot before evaluating later print arguments;
            // the formatter owns the implicit call without a frontend loan.
            if (self.ir.getType(self.ir.getType(hook.signature).?.function.params[0]).? == .reference) {
                if (self.emitter) |emitter| {
                    const value = try emitter.value(node);
                    const string = try self.ir.internType(.string);
                    _ = emitter.values.remove(node);
                    try emitter.record(node, string, self.irSpan(node), .{ .to_string = value });
                }
                return true;
            }
            if (self.emitter) |emitter| {
                const callee = try emitter.append(hook.signature, self.irSpan(node), .{ .function_ref = emitter.functions[@backingInt(hook.method)].? });
                const args = try emitter.allocator.alloc(Ir.ValueId, 1);
                args[0] = try emitter.value(node);
                if (!try self.emitCall(node, self.ir.getType(hook.signature).?.function.result, .{ .callee = callee, .args = args })) return false;
            }
        }
        return true;
    }

    fn tagged(self: *Context, ty: Ir.TypeId) bool {
        const t = self.ir.getType(ty).?;
        return t == .record and t.record.tagged;
    }

    fn qualifiedUnion(self: *Context, base: Ast.Node.Index) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[base] != .field_access or self.hasLexicalRoot(base)) return null;
        const qualifier = ast.nodes.items(.data)[base].lhs;
        if (ast.fullCall(qualifier)) |call| {
            if (TypeResolver.genericTarget(self.module, call.ast.fn_expr) == null and !std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@This")) return null;
        } else {
            if (self.module.compilation) |comp| if (comp.reference(self.module, qualifier)) |ref| {
                if (!comp.getModule(ref.source).?.getDeclaration(ref.local).?.is_type_alias) return null;
                return try self.resolveType(qualifier);
            };
            if (ast.nodes.items(.tag)[qualifier] != .identifier) return null;
            const name = ast.tokenSlice(ast.firstToken(qualifier));
            if (self.bindings.contains(name)) return null;
            const id = self.valueDeclaration(name) orelse return null;
            if (!self.getDeclaration(id).is_type_alias and !TypeResolver.isThisAlias(&self.declarationModule(id).source.ast, self.getDeclaration(id).node)) return null;
        }
        const ty = (try self.resolveType(qualifier)) orelse return null;
        return if (self.tagged(ty)) ty else null;
    }

    const PropagationShape = struct { family: enum { result, option }, ok: u32, err: u32 };

    fn propagationShape(self: *Context, ty: Ir.TypeId) ?PropagationShape {
        if (!self.tagged(ty) or self.ir.getType(ty).?.record.fields.len != 2) return null;
        if (self.fieldIndex(ty, "ok")) |ok| {
            return .{ .family = .result, .ok = ok, .err = self.fieldIndex(ty, "err") orelse return null };
        }
        const some = self.fieldIndex(ty, "some") orelse return null;
        const none = self.fieldIndex(ty, "none") orelse return null;
        if (self.ir.getType(self.ir.getType(ty).?.record.fields[none].ty).? != .void) return null;
        return .{ .family = .option, .ok = some, .err = none };
    }

    fn propagate(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const operand = self.module.source.ast.nodes.items(.data)[node].lhs;
        const input = (try self.expression(operand, null, depth + 1)) orelse return null;
        if (self.terminated) return if (expected) |want| want.ty else input;
        const shape = self.propagationShape(input) orelse return self.fail(.invalid_propagation_operand, node, null);
        const output = self.return_type.ty;
        const target = self.propagationShape(output) orelse return self.fail(.invalid_propagation_return, node, self.return_type.annotation);
        if (shape.family != target.family) return self.fail(.invalid_propagation_return, node, self.return_type.annotation);
        const ok = self.ir.getType(input).?.record.fields[shape.ok].ty;
        const err = self.ir.getType(input).?.record.fields[shape.err].ty;
        if (err != self.ir.getType(output).?.record.fields[target.err].ty) return self.fail(.propagation_error_mismatch, node, self.return_type.annotation);
        if (try self.fit(ok, expected, node) == null) return null;
        if (self.emitter) |emitter| {
            const unit = try self.ir.internType(.void);
            const boolean = try self.ir.internType(.boolean);
            const value = try emitter.value(operand);
            const condition = try emitter.append(boolean, self.irSpan(node), .{ .union_tag = .{ .base = value, .index = shape.err } });
            const then_start: u32 = @intCast(emitter.instructions.items.len);
            const payload = try emitter.append(err, self.irSpan(node), .{ .union_payload = .{ .base = value, .index = shape.err } });
            const failure = try emitter.append(output, self.irSpan(node), .{ .union_init = .{ .index = target.err, .payload = if (self.ir.getType(err).? == .void) null else payload } });
            const exit = try emitter.append(unit, self.irSpan(node), .{ .return_value = failure });
            const else_start: u32 = @intCast(emitter.instructions.items.len);
            const success = try emitter.append(ok, self.irSpan(node), .{ .union_payload = .{ .base = value, .index = shape.ok } });
            try emitter.record(node, ok, self.irSpan(node), .{ .branch = .{ .condition = condition, .then_start = then_start, .else_start = else_start, .then_value = exit, .else_value = success } });
        }
        return ok;
    }

    fn unionInit(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        const base = data.lhs;
        const contextual = ast.nodes.items(.tag)[base] == .enum_literal;
        const ty = if (contextual) (if (expected) |want| want.ty else return self.fail(.union_needs_type, node, null)) else (try self.qualifiedUnion(base)).?;
        if (!self.tagged(ty)) return self.fail(.invalid_union_constructor, node, null);
        if (try self.fit(ty, expected, node) == null) return null;
        const name = ast.tokenSlice(if (contextual) ast.nodes.items(.main_token)[base] else ast.nodes.items(.data)[base].rhs);
        const index = self.fieldIndex(ty, name) orelse return self.fail(.unknown_field, base, null);
        const payload_ty = self.ir.getType(ty).?.record.fields[index].ty;
        const payload = (try unionOperand(self.module, node)) orelse return null;
        const enum_payload = ast.nodes.items(.tag)[node] == .container_decl_arg and payload != 0;
        const unit = self.ir.getType(payload_ty).? == .void;
        if ((payload == 0) != unit) return self.fail(.invalid_union_constructor, node, null);
        if (enum_payload) {
            const token = ast.nodes.items(.main_token)[payload];
            switch (try Literal.checkEnumToken(self.module, self.ir, token, payload_ty, self.span(payload), null)) {
                .constant => |constant| if (self.emitter) |emitter| {
                    try emitter.record(payload, payload_ty, .{ .source = self.module.source.id, .start = self.module.tokenSpan(token - 1).start, .end = self.span(payload).end }, .{ .constant = constant });
                },
                .failed => return null,
                .not_literal => unreachable,
            }
        } else if (payload != 0 and try self.expression(payload, .{ .ty = payload_ty }, depth + 1) == null) return null;
        if (self.terminated) return ty;
        if (self.emitter) |emitter| try emitter.record(node, ty, self.irSpan(node), .{ .union_init = .{ .index = index, .payload = if (payload != 0) try emitter.value(payload) else null } });
        return ty;
    }

    fn recordInit(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const init = ast.fullStructInit(node).?;
        const ty = if (init.type_node != 0)
            (try self.resolveType(init.type_node)) orelse return null
        else if (expected) |want|
            want.ty
        else blk: {
            if (try self.probeDefault(node, depth + 1)) |known| break :blk known.ty;
            try self.diagnoseInitializer(node);
            return null;
        };
        const record = self.ir.getType(ty).?;
        if (record != .record) return self.fail(if (init.type_node != 0) .not_a_type else .expression_type_mismatch, if (init.type_node != 0) init.type_node else node, null);
        const positional = record.record.anonymous == .positional;
        if (positional and init.fields.len != record.record.fields.len) return self.fail(.missing_field, node, null);
        if (record.record.tagged) return self.fail(.invalid_union_constructor, node, null);
        if (try self.fit(ty, expected, node) == null) return null;
        const seen = try self.module.allocator.alloc(bool, record.record.fields.len);
        defer self.module.allocator.free(seen);
        @memset(seen, false);
        const values = if (self.emitter) |emitter| try emitter.allocator.alloc(Ir.ValueId, seen.len) else null;
        for (init.fields, 0..) |field_node, position| {
            const tag = ast.nodes.items(.tag)[field_node];
            if (if (positional) tag == .container_field else tag != .container_field and tag != .identifier) return self.fail(.expression_type_mismatch, field_node, null);
            const name = ast.tokenSlice(ast.nodes.items(.main_token)[field_node]);
            const index = if (positional) position else self.fieldIndex(ty, name) orelse return self.fail(.unknown_field, field_node, null);
            if (seen[index]) return self.fail(.duplicate_field, field_node, null);
            seen[index] = true;
            const rhs = if (tag == .container_field) ast.nodes.items(.data)[field_node].rhs else 0;
            const value_node = if (rhs == 0) field_node else rhs;
            if (try self.expression(value_node, .{ .ty = record.record.fields[index].ty }, depth + 1) == null) return null;
            if (self.terminated) return ty;
            if (self.emitter) |emitter| values.?[index] = try emitter.value(value_node);
        }
        for (record.record.fields, seen, 0..) |field, supplied, i| {
            if (supplied) continue;
            const default = field.default orelse return self.fail(.missing_field, node, field.span);
            if (self.emitter != null) values.?[i] = try self.materializeDefault(default, node);
        }
        if (self.emitter) |emitter| try emitter.record(node, ty, self.irSpan(node), .{ .record_init = values.? });
        return ty;
    }

    fn materializeDefault(self: *Context, id: Ir.ConstId, node: Ast.Node.Index) Error!Ir.ValueId {
        const emitter = self.emitter.?;
        const constant = self.ir.getConstant(id).?;
        if (constant.value == .array) {
            const values = try emitter.allocator.alloc(Ir.ValueId, constant.value.array.len);
            for (constant.value.array, values) |child, *value| value.* = try self.materializeDefault(child, node);
            return emitter.append(constant.ty, self.irSpan(node), .{ .array_literal = values });
        }
        return emitter.append(constant.ty, self.irSpan(node), .{ .constant = id });
    }

    fn diagnoseInitializer(self: *Context, node: Ast.Node.Index) Error!void {
        var values: std.ArrayList(TypeResolver.ValueBinding) = .empty;
        defer values.deinit(self.module.allocator);
        try self.appendGlobalTypes(&values);
        var captures: std.ArrayList(GenericFunctions.Capture) = .empty;
        defer captures.deinit(self.module.allocator);
        try self.appendTypeCaptures(&captures, self.module.allocator);
        const scope: GenericFunctions.LocalTemplate = .{
            .proto = node,
            .body = 0,
            .outer_bindings = self.function_bindings,
            .captures = captures.items,
            .container = self.container,
            .concrete_type = self.concrete_type,
        };
        var validation = try QueryValidation.init(self.ir);
        defer validation.deinit();
        const start = self.module.diagnostics.items.len;
        _ = try GenericFunctions.queryExpressionInScope(self.module, &validation.ir, node, self.function_bindings, values.items, captures.items, self.inferenceReference(.{ .module = self.module, .local = &scope }));
        if (self.module.diagnostics.items.len == start) _ = try self.fail(.unsupported_body_expression, node, null);
    }

    fn isClone(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        return ast.nodes.items(.tag)[node] == .builtin_literal and
            std.mem.eql(u8, ast.tokenSlice(ast.firstToken(node)), "@clone");
    }

    fn cloneExpression(self: *Context, node: Ast.Node.Index, call: Ast.full.Call, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        if (call.ast.args.len != 1) return self.fail(.argument_count_mismatch, node, null);
        const argument = call.ast.args[0];
        const hint = (try self.probe(argument, depth + 1)) orelse blk: {
            if (expected) |want| {
                const target = self.ir.getType(want.ty).?;
                if (target == .array) {
                    const shape = try self.probeDefault(argument, depth + 1);
                    const slicing = self.module.source.ast.nodes.items(.tag)[argument] == .slice or
                        (shape != null and self.ir.getType(shape.?.ty).? == .array_view);
                    const ty = if (slicing)
                        try self.ir.internType(.{ .array_view = target.array.child })
                    else
                        try self.ir.internType(.{ .array = .{ .child = target.array.child } });
                    break :blk Known{ .ty = ty, .annotation = want.annotation };
                }
            }
            break :blk expected;
        };
        if (hint) |known| if (self.ir.getType(known.ty).? == .reference) return self.fail(.unsupported_borrow, argument, null);
        const source = (try self.projection(argument, hint, depth + 1)) orelse return null;
        if (self.terminated) return if (expected) |want| want.ty else source;
        if (self.ir.getType(source).? == .reference) return self.fail(.unsupported_borrow, argument, null);
        const source_type = self.ir.getType(source).?;
        var result = if (source_type == .array_view) try self.ir.internType(.{ .array = .{ .child = source_type.array_view } }) else source;
        if (expected) |want| {
            const from = self.ir.getType(source).?;
            const to = self.ir.getType(want.ty).?;
            if (to == .array and ((from == .array and from.array.child == to.array.child) or
                (from == .array_view and from.array_view == to.array.child))) result = want.ty;
        }
        if (try self.fit(result, expected, node) == null) return null;
        if (self.emitter) |emitter| try emitter.record(node, result, self.irSpan(node), .{ .value_clone = try emitter.value(argument) });
        return result;
    }

    fn isClear(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        return ast.nodes.items(.tag)[node] == .builtin_literal and
            std.mem.eql(u8, ast.tokenSlice(ast.firstToken(node)), "@clear");
    }

    fn extremum(self: *Context, node: Ast.Node.Index) ?bool {
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[node] != .builtin_literal) return null;
        const name = ast.tokenSlice(ast.nodes.items(.main_token)[node]);
        if (std.mem.eql(u8, name, "@min")) return false;
        if (std.mem.eql(u8, name, "@max")) return true;
        return null;
    }

    fn ordered(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        switch (self.ir.getType(ty).?) {
            .integer, .float => return true,
            else => return try self.checkOperator(node, ty, .less_than) != null,
        }
    }

    fn probeExtremum(self: *Context, args: []const Ast.Node.Index, depth: usize) Error!?Known {
        if (args.len == 0) return null;
        if (args.len == 1) {
            const known = (try self.probe(args[0], depth + 1)) orelse return null;
            const ty = self.ir.getType(known.ty).?;
            return if (ty == .array) .{ .ty = ty.array.child } else if (ty == .array_view) .{ .ty = ty.array_view } else null;
        }
        // Search every exact sibling before allowing any soft numeric defaults.
        const defaulting = self.defaulting;
        self.defaulting = false;
        defer self.defaulting = defaulting;
        for (args) |arg| if (try self.probe(arg, depth + 1)) |known| return known;
        if (defaulting) {
            self.defaulting = true;
            var fallback: ?Known = null;
            for (args) |arg| if (try self.probe(arg, depth + 1)) |known| {
                if (self.hasFloatDefault(known.ty, depth + 1)) return known;
                if (fallback == null) fallback = known;
            };
            return fallback;
        }
        return null;
    }

    fn extremumExpression(self: *Context, node: Ast.Node.Index, call: Ast.full.Call, maximum: bool, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const args = call.ast.args;
        if (args.len == 0) return self.fail(.argument_count_mismatch, node, null);
        const candidate = (try self.probeExtremum(args, depth)) orelse expected orelse (try self.probeDefault(node, depth)) orelse return self.fail(.literal_needs_type, node, null);
        const array = args.len == 1;
        const argument: Known = if (array) blk: {
            const operand = try self.probe(args[0], depth + 1);
            if (operand) |known| if (self.ir.getType(known.ty).? == .array_view) break :blk known;
            break :blk .{ .ty = try self.ir.internType(.{ .array = .{ .child = candidate.ty } }) };
        } else candidate;
        const scalar = self.ir.getType(candidate.ty).?;
        const hook = switch (scalar) {
            .integer, .float => null,
            else => (try self.checkOperator(node, candidate.ty, .less_than)) orelse return null,
        };
        for (args) |arg| {
            if (try self.expression(arg, argument, depth + 1) == null) return null;
            if (self.terminated) return if (expected) |want| want.ty else candidate.ty;
        }
        if (self.emitter) |emitter| {
            const values = try emitter.allocator.alloc(Ir.ValueId, args.len);
            for (args, values) |arg, *value| value.* = try emitter.value(arg);
            try emitter.record(node, candidate.ty, self.irSpan(node), .{ .extremum = .{
                .maximum = maximum,
                .array = array,
                .args = values,
                .comparator = if (hook) |selected| emitter.functions[@backingInt(selected.method)] orelse return error.InvalidFunctionId else null,
            } });
        }
        return self.fit(candidate.ty, expected, node);
    }

    fn isLen(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        return ast.nodes.items(.tag)[node] == .builtin_literal and
            std.mem.eql(u8, ast.tokenSlice(ast.firstToken(node)), "@len");
    }

    fn stringBytes(self: *Context, node: Ast.Node.Index) ?bool {
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[node] != .builtin_literal) return null;
        const name = ast.tokenSlice(ast.firstToken(node));
        if (std.mem.eql(u8, name, "@stringToBytes")) return true;
        if (std.mem.eql(u8, name, "@stringFromBytes")) return false;
        return null;
    }

    fn byteArrayType(self: *Context) Error!Ir.TypeId {
        return self.ir.internType(.{ .array = .{ .child = try self.ir.internType(.{ .integer = .{ .bits = 8, .signedness = .unsigned } }) } });
    }

    fn isPanic(self: *Context, node: Ast.Node.Index) bool {
        return self.module.source.ast.nodes.items(.tag)[node] == .builtin_literal and
            std.mem.eql(u8, self.module.sourceSlice(self.span(node)).?, "@panic");
    }

    fn printing(self: *Context, node: Ast.Node.Index) ?bool {
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[node] != .builtin_literal) return null;
        const name = self.module.sourceSlice(self.span(node)).?;
        if (std.mem.eql(u8, name, "@print")) return false;
        if (std.mem.eql(u8, name, "@println")) return true;
        return null;
    }

    // Retry only after the entire sibling search found no concrete type.
    fn probeSiblings(self: *Context, nodes: []const Ast.Node.Index, depth: usize) Error!?Known {
        if (nodes.len == 0 or depth >= max_recursive_depth) return null;
        var arena = std.heap.ArenaAllocator.init(self.module.allocator);
        defer arena.deinit();
        var captures: std.ArrayList(GenericFunctions.Capture) = .empty;
        try self.appendTypeCaptures(&captures, arena.allocator());
        const scope: GenericFunctions.LocalTemplate = .{
            .proto = nodes[0],
            .body = 0,
            .outer_bindings = self.function_bindings,
            .captures = captures.items,
            .container = self.container,
            .concrete_type = self.concrete_type,
        };
        const result = (try GenericFunctions.probeExpressions(self.module, self.ir, self.inferenceReference(.{ .module = self.module, .local = &scope }), nodes, self.return_type.ty, self.defaulting)) orelse return null;
        if (self.defaulting and self.float_defaults_only and !self.hasFloatDefault(result, 0)) return null;
        return .{ .ty = result };
    }

    fn hasFloatDefault(self: *Context, ty: Ir.TypeId, depth: usize) bool {
        if (depth >= max_recursive_depth) return false;
        return switch (self.ir.getType(ty).?) {
            .float => true,
            .array => |element| self.hasFloatDefault(element.child, depth + 1),
            .record => |record| blk: {
                for (record.type_args) |arg| if (self.hasFloatDefault(arg, depth + 1)) break :blk true;
                if (record.anonymous != .none) for (record.fields) |field| {
                    if (self.hasFloatDefault(field.ty, depth + 1)) break :blk true;
                };
                break :blk false;
            },
            .function => |function| blk: {
                for (function.params) |param| if (self.hasFloatDefault(param, depth + 1)) break :blk true;
                break :blk self.hasFloatDefault(function.result, depth + 1);
            },
            else => false,
        };
    }

    fn probeNumericPair(self: *Context, lhs: Ast.Node.Index, rhs: Ast.Node.Index, depth: usize) Error!?Known {
        const active = self.default_probe_active;
        self.default_probe_active = true;
        defer self.default_probe_active = active;
        const previous = self.float_defaults_only;
        const defaulting = self.defaulting;
        defer self.float_defaults_only = previous;
        defer self.defaulting = defaulting;
        self.defaulting = true;
        self.float_defaults_only = true;
        if ((try self.probe(lhs, depth)) orelse (try self.probe(rhs, depth))) |known| return known;
        self.float_defaults_only = false;
        return (try self.probe(lhs, depth)) orelse try self.probe(rhs, depth);
    }

    fn probeDefault(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Known {
        const previous = self.defaulting;
        self.defaulting = true;
        defer self.defaulting = previous;
        // Nested generic argument probes share the enclosing pass. Restarting
        // both passes at every identity call makes integer-only chains exponential.
        if (self.default_probe_active) return self.probe(node, depth);
        self.default_probe_active = true;
        defer self.default_probe_active = false;
        const previous_float_only = self.float_defaults_only;
        defer self.float_defaults_only = previous_float_only;
        // Exact constraints are probed first. Among soft defaults, floats win
        // over integers across the entire expression, not just its first leaf.
        self.float_defaults_only = true;
        if (try self.probe(node, depth)) |known| return known;
        self.float_defaults_only = false;
        return self.probe(node, depth);
    }

    // Normal probes do not default literals or diagnose unbound names. Even in
    // fallback mode, search the whole expression for concrete constraints first.
    fn probe(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Known {
        if (depth >= max_recursive_depth) return null;
        if (self.defaulting) {
            self.defaulting = false;
            const known = self.probe(node, depth) catch |err| {
                self.defaulting = true;
                return err;
            };
            self.defaulting = true;
            if (known != null) return known;
        }
        const was_probing = self.probing;
        self.probing = true;
        defer self.probing = was_probing;
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        return switch (ast.nodes.items(.tag)[node]) {
            .function_expr => blk: {
                if (self.hasUnboundSignatureVariables(data.lhs)) break :blk null;
                const ty = (if (TypeResolver.hasInferredSignature(ast, data.lhs)) inner: {
                    const template = try self.templateDescriptor(data.lhs, data.rhs);
                    break :inner try inferClosureType(self.module, self.ir, self.inferenceReference(.{ .module = self.module, .local = &template.info }), null, self.span(node));
                } else try self.resolveType(data.lhs)) orelse break :blk null;
                break :blk .{ .ty = ty };
            },
            .identifier => blk: {
                const name = self.module.sourceSlice(self.span(node)).?;
                if (self.lookupBinding(name)) |binding| break :blk if (binding.template != null) null else binding.known;
                if (self.valueDeclaration(name)) |id| break :blk try self.globalType(id);
                if (std.mem.eql(u8, name, "true") or std.mem.eql(u8, name, "false")) break :blk .{ .ty = try self.ir.internType(.boolean) };
                break :blk null;
            },
            .ref_of => self.probeReference(node, depth),
            .deref => blk: {
                const operand = (try self.probe(data.lhs, depth + 1)) orelse break :blk null;
                const reference = self.ir.getType(operand.ty).?;
                break :blk if (reference == .reference) .{ .ty = reference.reference.child } else null;
            },
            .unwrap => blk: {
                const operand = (try self.probe(data.lhs, depth + 1)) orelse break :blk null;
                const shape = self.propagationShape(operand.ty) orelse break :blk null;
                break :blk .{ .ty = self.ir.getType(operand.ty).?.record.fields[shape.ok].ty };
            },
            .number_literal => if (self.defaulting) switch (std.zig.parseNumberLiteral(self.module.sourceSlice(self.span(node)).?)) {
                .int, .big_int => if (self.float_defaults_only) null else .{ .ty = try defaultIntegerType(self.ir) },
                .float => .{ .ty = try defaultFloatType(self.ir) },
                else => null,
            } else null,
            .string_literal => .{ .ty = try self.ir.internType(.string) },
            .slice => blk: {
                if (try self.qualifiedUnion(data.lhs)) |ty| break :blk .{ .ty = ty };
                if (ast.nodes.items(.tag)[data.lhs] == .enum_literal) break :blk null;
                const base = (try self.probe(data.lhs, depth + 1)) orelse break :blk null;
                break :blk switch (self.ir.getType(base.ty).?) {
                    .array => |array| .{ .ty = try self.ir.internType(.{ .array_view = array.child }) },
                    .array_view, .string => base,
                    else => null,
                };
            },
            .char_literal => .{ .ty = try self.ir.internType(.rune) },
            .array_init, .array_init_comma, .array_init_two, .array_init_two_comma => try self.probeArray(node, depth),
            .array_access => blk: {
                if (try self.qualifiedUnion(data.lhs)) |ty| break :blk .{ .ty = ty };
                const array = (try self.probe(data.lhs, depth + 1)) orelse break :blk null;
                const ty = self.ir.getType(array.ty).?;
                break :blk switch (ty) {
                    .array => .{ .ty = ty.array.child },
                    .array_view => |child| .{ .ty = child },
                    .string => .{ .ty = try self.ir.internType(.rune) },
                    else => null,
                };
            },
            .struct_init => blk: {
                if (data.lhs != 0) break :blk if (try self.resolveType(data.lhs)) |ty| .{ .ty = ty } else null;
                break :blk try self.probeSiblings(&.{node}, depth + 1);
            },
            .container_decl_arg => blk: {
                if (ast.nodes.items(.tag)[data.lhs] == .enum_literal) break :blk null;
                if (try self.qualifiedUnion(data.lhs)) |ty| break :blk .{ .ty = ty };
                const ty = (try self.resolveType(data.lhs)) orelse break :blk null;
                break :blk .{ .ty = ty };
            },
            .field_access => blk: {
                if (try self.probeStaticMethod(node)) |method| break :blk .{ .ty = method.ty, .annotation = method.span };
                if (try Literal.qualifiedEnum(self.module, self.ir, node)) |ty| break :blk .{ .ty = ty };
                if (try self.staticMethod(node)) |id| break :blk try self.globalType(id);
                const base = (try self.probe(data.lhs, depth + 1)) orelse break :blk null;
                const record = self.fieldBaseType(base.ty);
                if (self.fieldIndex(record, ast.tokenSlice(data.rhs))) |index| break :blk .{ .ty = self.ir.getType(record).?.record.fields[index].ty };
                break :blk null;
            },
            .block, .block_two, .block_newline, .block_two_newline => try self.probeBlock(node, depth),
            .loop_condition, .loop_cont, .loop_else => blk: {
                const loop = ast.fullLoop(node).?;
                if (try self.probeSiblings(&.{node}, depth)) |known| break :blk known;
                if (loop.condition != 0 and loop.else_expr == 0) break :blk .{ .ty = try self.ir.internType(.void) };
                break :blk (try self.probeBreaks(loop.condition, depth + 1)) orelse
                    (try self.probeBreaks(loop.body, depth + 1)) orelse
                    (try self.probeBreaks(loop.continuation, depth + 1)) orelse
                    (if (loop.else_expr != 0) try self.probe(loop.else_expr, depth + 1) else null);
            },
            .range => blk: {
                if (data.lhs == 0) break :blk null;
                // Endpoint defaults are soft: exact range/result context wins,
                // then range literal signedness, then ordinary expression defaults.
                const defaulting = self.defaulting;
                self.defaulting = false;
                defer self.defaulting = defaulting;
                var element = (try self.probe(data.lhs, depth + 1)) orelse try self.probe(data.rhs, depth + 1);
                if (element == null and defaulting and !self.float_defaults_only) {
                    if (try rangeLiteralDefault(self.module, self.ir, node)) |ty| element = .{ .ty = ty };
                }
                if (element == null and defaulting) {
                    self.defaulting = true;
                    element = (try self.probe(data.lhs, depth + 1)) orelse try self.probe(data.rhs, depth + 1);
                }
                const known = element orelse break :blk null;
                if (self.ir.getType(known.ty).? != .integer) break :blk null;
                break :blk .{ .ty = try self.ir.internType(.{ .range = known.ty }) };
            },
            .loop_range => try self.probeRange(node, depth),
            .@"if", .assign, .assign_add, .assign_sub, .assign_mul, .assign_div, .assign_mod => .{ .ty = try self.ir.internType(.void) },
            .if_else => blk: {
                const branch = ast.fullIf(node).?.ast;
                if (try self.probeSiblings(&.{ branch.then_expr, branch.else_expr }, depth)) |known| break :blk known;
                break :blk (try self.probe(branch.then_expr, depth + 1)) orelse try self.probe(branch.else_expr, depth + 1);
            },
            .negation, .bit_not, .add, .sub, .mul, .div, .mod, .bit_and, .bit_or, .bit_xor => blk: {
                const tag = ast.nodes.items(.tag)[node];
                const unary = tag == .negation or tag == .bit_not;
                const left_probe = try self.probeOperatorOperand(if (unary) data.rhs else data.lhs, depth);
                const right_probe = if (unary) left_probe else try self.probeOperatorOperand(data.rhs, depth);
                const left = left_probe orelse right_probe orelse break :blk (try self.probe(if (unary) data.rhs else data.lhs, depth + 1)) orelse (if (unary) null else try self.probe(data.rhs, depth + 1));
                if (tag == .add and self.ir.getType(left.ty).? == .array and
                    (right_probe == null or self.ir.getType(right_probe.?.ty).? == .array)) break :blk try self.arrayCapability(left, false);
                if (tag == .bit_not) break :blk left;
                const right = right_probe orelse try self.operatorRight(node, left, data.rhs, true, depth);
                const actual_left = left_probe orelse try self.operatorRight(node, right, data.lhs, false, depth);
                const params = [_]Ir.TypeId{ actual_left.ty, right.ty };
                if (try self.findOperator(node, params[0..if (unary) 1 else 2], operatorForTag(tag).?)) |hook|
                    break :blk .{ .ty = self.ir.getType(hook.signature).?.function.result };
                break :blk left;
            },
            .in, .bool_not, .bool_and, .bool_or, .equal_equal, .bang_equal, .less_than, .greater_than, .less_or_equal, .greater_or_equal => .{ .ty = try self.ir.internType(.boolean) },
            .match => blk: {
                const match = ast.fullMatch(node).?.ast;
                const saved_emitter = self.emitter;
                self.emitter = null;
                defer self.emitter = saved_emitter;
                const diagnostic_start = self.module.diagnostics.items.len;
                defer self.module.diagnostics.shrinkRetainingCapacity(diagnostic_start);
                const subject = if (match.subjects.len == 1) try self.probe(match.subjects[0], depth + 1) else null;
                for (match.cases) |case| {
                    const scope = self.locals.items.len;
                    const parent_scope_start = self.scope_start;
                    self.scope_start = scope;
                    defer self.scope_start = parent_scope_start;
                    defer self.restoreScope(scope);
                    const prong = ast.fullMatchCase(case).?.ast;
                    if (prong.capture_token != null) {
                        const known = subject orelse continue;
                        if (!try self.bindMatchCapture(prong, &.{.{ .ty = known.ty, .value = null }})) continue;
                    }
                    if (try self.probe(prong.target_expr, depth + 1)) |known| break :blk known;
                }
                break :blk null;
            },
            .function_pipe => blk: {
                if ((try self.genericTarget(data.rhs)) orelse (try self.inferredClosureTarget(data.rhs))) |ref| {
                    if (ref.local == null and ref.module.getDeclaration(ref.id).?.noreturn) break :blk null;
                    const args = [_]Ast.Node.Index{data.lhs};
                    const call: Ast.full.Call = .{ .ast = .{ .fn_expr = data.rhs, .args = &args, .lparen = ast.nodes.items(.main_token)[node] } };
                    const start = self.module.diagnostics.items.len;
                    defer self.module.diagnostics.shrinkRetainingCapacity(start);
                    const result = (try self.genericProbe(node, call, ref, null, depth + 1)) orelse break :blk null;
                    break :blk .{ .ty = result };
                }
                if (try self.directNoreturn(data.rhs)) break :blk null;
                if (self.printing(data.rhs) != null) break :blk .{ .ty = try self.ir.internType(.void) };
                const callee = (try self.probe(data.rhs, depth + 1)) orelse break :blk null;
                const ty = self.ir.getType(callee.ty).?;
                break :blk if (ty == .function) .{ .ty = ty.function.result } else null;
            },
            .call, .call_one => blk: {
                const call = ast.fullCall(node).?;
                if ((try self.genericTarget(call.ast.fn_expr)) orelse (try self.inferredClosureTarget(call.ast.fn_expr))) |ref| {
                    if (ref.local == null and ref.module.getDeclaration(ref.id).?.noreturn) break :blk null;
                    const start = self.module.diagnostics.items.len;
                    defer self.module.diagnostics.shrinkRetainingCapacity(start);
                    const result = (try self.genericProbe(node, call, ref, null, depth + 1)) orelse break :blk null;
                    break :blk .{ .ty = result };
                }
                if (try self.probeStaticMethod(call.ast.fn_expr)) |method| {
                    if (method.noreturn) break :blk null;
                    break :blk .{ .ty = self.ir.getType(method.ty).?.function.result, .annotation = method.span };
                }
                if (try self.directNoreturn(call.ast.fn_expr)) break :blk null;
                if (self.isAscription(call.ast.fn_expr)) {
                    const diagnostics_start = self.module.diagnostics.items.len;
                    defer self.module.diagnostics.shrinkRetainingCapacity(diagnostics_start);
                    break :blk try self.ascribedType(call);
                }
                if (self.isDefault(call.ast.fn_expr)) {
                    if (call.ast.args.len != 1) break :blk null;
                    const diagnostics_start = self.module.diagnostics.items.len;
                    defer self.module.diagnostics.shrinkRetainingCapacity(diagnostics_start);
                    break :blk if (try self.resolveType(call.ast.args[0])) |ty| .{ .ty = ty } else null;
                }
                if (self.extremum(call.ast.fn_expr) != null) break :blk try self.probeExtremum(call.ast.args, depth);
                if (self.isClone(call.ast.fn_expr)) {
                    if (call.ast.args.len != 1) break :blk null;
                    const known = (try self.probe(call.ast.args[0], depth + 1)) orelse break :blk null;
                    const source = self.ir.getType(known.ty).?;
                    if (source == .reference) break :blk null;
                    if (source == .array_view) break :blk .{ .ty = try self.ir.internType(.{ .array = .{ .child = source.array_view } }) };
                    break :blk known;
                }
                if (self.isClear(call.ast.fn_expr)) break :blk .{ .ty = try self.ir.internType(.void) };
                if (self.isLen(call.ast.fn_expr)) {
                    if (call.ast.args.len != 1) break :blk null;
                    break :blk .{ .ty = try self.ir.internType(.{ .integer = .{ .signedness = .unsigned, .bits = Ir.native_pointer_bits } }) };
                }
                if (self.stringBytes(call.ast.fn_expr)) |to_bytes| {
                    if (call.ast.args.len != 1) break :blk null;
                    break :blk .{ .ty = if (to_bytes) try self.byteArrayType() else try self.ir.internType(.string) };
                }
                if (self.isAssertion(call.ast.fn_expr) or self.printing(call.ast.fn_expr) != null) break :blk .{ .ty = try self.ir.internType(.void) };
                if (ast.nodes.items(.tag)[call.ast.fn_expr] == .field_access and try self.staticMethod(call.ast.fn_expr) == null) {
                    const field = ast.nodes.items(.data)[call.ast.fn_expr];
                    if (try self.probe(field.lhs, depth + 1)) |receiver| {
                        if (self.fieldIndex(receiver.ty, ast.tokenSlice(field.rhs))) |index| {
                            const record = self.ir.getType(receiver.ty).?.record;
                            if (record.tagged) break :blk null;
                            const signature = self.ir.getType(record.fields[index].ty).?;
                            break :blk if (signature == .function) .{ .ty = signature.function.result } else null;
                        }
                        if (self.receiverGeneric(receiver.ty, ast.tokenSlice(field.rhs))) |ref| {
                            if (ref.local == null and ref.module.getDeclaration(ref.id).?.noreturn) break :blk null;
                            const result = (try self.genericProbe(node, call, ref, .{ .ty = try self.receiverArgumentType(receiver.ty, ast.tokenSlice(field.rhs)), .span = self.irSpan(field.lhs) }, depth + 1)) orelse break :blk null;
                            break :blk .{ .ty = result };
                        }
                        if (try self.probeReceiverSignature(receiver.ty, ast.tokenSlice(field.rhs))) |signature| {
                            const function = self.ir.getType(signature.ty).?.function;
                            if (function.params.len == call.ast.args.len + 1 and function.params[0] == try self.receiverArgumentType(receiver.ty, ast.tokenSlice(field.rhs)))
                                break :blk .{ .ty = function.result };
                        }
                    }
                    // Re-probing this receiver as a callee cannot recover a
                    // missing field/method, and doubles failed deep chains.
                    break :blk null;
                }
                const callee = (try self.probe(call.ast.fn_expr, depth + 1)) orelse break :blk null;
                const ty = self.ir.getType(callee.ty).?;
                if (ty != .function) break :blk null;
                break :blk .{ .ty = ty.function.result, .annotation = callee.annotation };
            },
            else => null,
        };
    }

    // With no numeric context, validate names and supported shape before asking
    // for a type. Otherwise missing names can masquerade as defaulting problems.
    fn validateUnconstrained(self: *Context, node: Ast.Node.Index, depth: usize) Error!bool {
        if (depth >= max_recursive_depth) {
            _ = try self.fail(.body_nesting_limit, node, null);
            return false;
        }
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        switch (ast.nodes.items(.tag)[node]) {
            .number_literal => switch (std.zig.parseNumberLiteral(self.module.sourceSlice(self.span(node)).?)) {
                .int, .big_int, .float => return true,
                .failure => {
                    _ = try self.fail(.invalid_literal, node, null);
                    return false;
                },
            },
            .identifier, .call, .call_one => return (try self.expression(node, null, depth + 1)) != null,
            .negation, .bit_not, .bool_not => return self.validateUnconstrained(data.rhs, depth + 1),
            .add, .sub, .mul, .div, .mod, .bit_and, .bit_or, .bit_xor, .equal_equal, .bang_equal, .less_than, .greater_than, .less_or_equal, .greater_or_equal, .bool_and, .bool_or => {
                const lhs = try self.validateUnconstrained(data.lhs, depth + 1);
                const rhs = try self.validateUnconstrained(data.rhs, depth + 1);
                return lhs and rhs;
            },
            .@"if", .if_else, .block, .block_two, .block_newline, .block_two_newline => return (try self.expression(node, null, depth + 1)) != null,
            else => {},
        }
        _ = try self.fail(.unsupported_body_expression, node, null);
        return false;
    }

    fn missingOperandType(self: *Context, node: Ast.Node.Index, lhs: Ast.Node.Index, rhs: ?Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const left_valid = try self.validateUnconstrained(lhs, depth + 1);
        const right_valid = if (rhs) |right| try self.validateUnconstrained(right, depth + 1) else true;
        if (!left_valid or !right_valid) return null;
        if (self.terminated) return if (expected) |want| want.ty else try self.ir.internType(.void);
        if (expected) |want| {
            if (self.ir.getType(want.ty).? != .integer) return self.fail(.operator_not_supported, node, want.annotation);
        }
        return self.fail(.literal_needs_type, lhs, null);
    }

    // Only selected results are readonly; earlier effects retain ordinary checks.
    fn collectLenProjectionTails(self: *Context, tails: *std.AutoHashMapUnmanaged(Ast.Node.Index, void), node: Ast.Node.Index, depth: usize) Error!void {
        if (depth >= max_recursive_depth) return;
        try tails.put(self.module.allocator, node, {});
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        switch (ast.nodes.items(.tag)[node]) {
            .block, .block_two, .block_newline, .block_two_newline => {
                var buffer: [2]Ast.Node.Index = undefined;
                const statements = ast.fullBlock(&buffer, node).?.ast.statements;
                if (statements.len != 0 and ast.nodes.items(.tag)[statements[statements.len - 1]] != .decl)
                    try self.collectLenProjectionTails(tails, statements[statements.len - 1], depth + 1);
            },
            .call, .call_one => {
                const call = ast.fullCall(node).?.ast;
                if (self.isAscription(call.fn_expr) and call.args.len == 2)
                    try self.collectLenProjectionTails(tails, call.args[1], depth + 1);
            },
            .if_else => {
                const branch = ast.fullIf(node).?.ast;
                try self.collectLenProjectionTails(tails, branch.then_expr, depth + 1);
                try self.collectLenProjectionTails(tails, branch.else_expr, depth + 1);
            },
            .field_access => try self.collectLenProjectionTails(tails, data.lhs, depth + 1),
            .array_access => if (self.inertIndex(data.rhs)) {
                try self.collectLenProjectionTails(tails, data.lhs, depth + 1);
            },
            else => {},
        }
    }

    fn projection(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const previous = self.projection_base;
        self.projection_base = node;
        defer self.projection_base = previous;
        return self.expression(node, expected, depth);
    }

    // Evaluate an effectful index after snapshotting its base handle.
    fn inertIndex(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        return switch (ast.nodes.items(.tag)[node]) {
            .identifier, .number_literal => true,
            .negation => ast.nodes.items(.tag)[ast.nodes.items(.data)[node].rhs] == .number_literal,
            else => false,
        };
    }

    fn arrayElements(self: *Context, node: Ast.Node.Index, buffer: *[2]Ast.Node.Index) []const Ast.Node.Index {
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        return switch (ast.nodes.items(.tag)[node]) {
            .array_init, .array_init_comma => ast.extra_data[data.lhs..data.rhs],
            else => blk: {
                buffer.* = .{ data.lhs, data.rhs };
                break :blk buffer[0 .. @as(usize, @intFromBool(data.lhs != 0)) + @as(usize, @intFromBool(data.rhs != 0))];
            },
        };
    }

    fn probeArray(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Known {
        var buffer: [2]Ast.Node.Index = undefined;
        if (try self.probeSiblings(self.arrayElements(node, &buffer), depth)) |element| {
            if (Ir.isArrayElement(self.ir.getType(element.ty).?)) return .{ .ty = try self.ir.internType(.{ .array = .{ .child = element.ty } }) };
        }
        // A later known scalar can constrain earlier literals. Never check or
        // emit elements here: the real walk validates conflicts in source order.
        for (self.arrayElements(node, &buffer)) |element| {
            const known = (try self.probe(element, depth + 1)) orelse continue;
            if (Ir.isArrayElement(self.ir.getType(known.ty).?)) {
                return .{ .ty = try self.ir.internType(.{ .array = .{ .child = known.ty } }) };
            }
        }
        return null;
    }

    fn irSpan(self: *Context, node: Ast.Node.Index) Ir.Span {
        const ast = &self.module.source.ast;
        return .{
            .source = self.module.source.id,
            .start = self.module.tokenSpan(ast.firstToken(node)).start,
            .end = self.module.tokenSpan(ast.lastToken(node)).end,
        };
    }

    fn emitNode(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId) Error!bool {
        const emitter = self.emitter.?;
        if (emitter.values.contains(node)) return true;
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        const tag = ast.nodes.items(.tag)[node];
        const op: Ir.Operation = switch (tag) {
            .array_init, .array_init_comma, .array_init_two, .array_init_two_comma => blk: {
                var buffer: [2]Ast.Node.Index = undefined;
                const elements = self.arrayElements(node, &buffer);
                const values = try emitter.allocator.alloc(Ir.ValueId, elements.len);
                for (elements, values) |element, *value| value.* = try emitter.value(element);
                break :blk .{ .array_literal = values };
            },
            .slice => blk: {
                const bounds = ast.slice(node).ast;
                const base = try emitter.value(bounds.sliced);
                const start = if (bounds.start != 0) try emitter.value(bounds.start) else null;
                const end = if (bounds.end != 0) try emitter.value(bounds.end) else null;
                const inclusive = ast.tokens.items(.tag)[ast.nodes.items(.main_token)[data.rhs]] == .period_period_equal;
                break :blk if (self.ir.getType(ty).? == .array_view)
                    .{ .array_view_slice = .{ .base = base, .start = start, .end = end, .inclusive = inclusive } }
                else
                    .{ .string_slice = .{ .base = base, .start = start, .end = end, .inclusive = inclusive } };
            },
            .deref => .{ .borrow_read = (try self.dereferenceBinding(node)).?.borrow.? },
            .array_access => .{ .array_index = .{ .array = try emitter.value(data.lhs), .index = try emitter.value(data.rhs) } },
            .field_access => blk: {
                if (try self.staticMethod(node)) |id| {
                    if (self.globalId(id)) |global| break :blk .{ .local_load = try emitter.append(ty, self.irSpan(node), .{ .global_slot = global }) };
                    if (emitter.functions[@backingInt(id)]) |function| break :blk .{ .function_ref = function };
                    if (emitter.constants[@backingInt(id)]) |constant| break :blk .{ .constant = constant };
                    return error.InvalidFunctionId;
                }
                const base = try emitter.value(data.lhs);
                if (self.fieldIndex(emitter.instructions.items[@backingInt(base)].ty, ast.tokenSlice(data.rhs))) |index| break :blk .{ .field_read = .{ .base = base, .index = index } };
                return error.InvalidOperation;
            },
            .in => .{ .array_contains = .{ .value = try emitter.value(data.lhs), .array = try emitter.value(data.rhs) } },
            .identifier, .container_field => blk: {
                const name = self.module.sourceSlice(self.span(node)).?;
                if (self.ownBinding(name)) |binding| {
                    if (binding.borrowed) return error.InvalidOperation;
                    if (binding.value) |value| {
                        try emitter.values.put(emitter.allocator, node, value);
                        return true;
                    }
                    if (binding.slot) |slot| break :blk .{ .local_load = slot };
                    if (binding.initializer) |initializer| {
                        try emitter.values.put(emitter.allocator, node, try emitter.value(initializer));
                        return true;
                    }
                    break :blk .{ .parameter = binding.index };
                }
                const id = self.valueDeclaration(name) orelse return error.InvalidFunctionId;
                if (self.globalId(id)) |global| break :blk .{ .local_load = try emitter.append(ty, self.irSpan(node), .{ .global_slot = global }) };
                if (emitter.functions[@backingInt(id)]) |function| break :blk .{ .function_ref = function };
                if (emitter.constants[@backingInt(id)]) |constant| break :blk .{ .constant = constant };
                _ = try self.fail(.unsupported_lowering, node, null);
                return false;
            },
            .block, .block_two, .block_newline, .block_two_newline => blk: {
                // Value-result blocks were already aliased before leaving scope.
                // Empty/declaration-ended blocks produce unit after their effects.
                break :blk .{ .constant = try self.ir.internConstant(.{ .ty = ty, .value = .void }) };
            },
            .negation, .bit_not, .bool_not => .{ .unary = .{
                .op = switch (tag) {
                    .negation => .negate,
                    .bit_not => .bit_not,
                    .bool_not => .bool_not,
                    else => unreachable,
                },
                .operand = try emitter.value(data.rhs),
            } },
            .add, .sub, .mul, .div, .mod, .bit_and, .bit_or, .bit_xor, .equal_equal, .bang_equal, .less_than, .greater_than, .less_or_equal, .greater_or_equal => if (tag == .add and self.ir.getType(ty).? == .array) .{ .array_append = .{
                .lhs = try emitter.value(data.lhs),
                .rhs = try emitter.value(data.rhs),
            } } else .{ .binary = .{
                .op = switch (tag) {
                    .add => .add,
                    .sub => .sub,
                    .mul => .mul,
                    .div => .div,
                    .mod => .mod,
                    .bit_and => .bit_and,
                    .bit_or => .bit_or,
                    .bit_xor => .bit_xor,
                    .equal_equal => .eq,
                    .bang_equal => .ne,
                    .less_than => .lt,
                    .less_or_equal => .le,
                    .greater_than => .gt,
                    .greater_or_equal => .ge,
                    else => unreachable,
                },
                .lhs = try emitter.value(data.lhs),
                .rhs = try emitter.value(data.rhs),
            } },
            .function_pipe => blk: {
                const args = try emitter.allocator.alloc(Ir.ValueId, 1);
                args[0] = try emitter.value(data.lhs);
                if (self.printing(data.rhs)) |newline| break :blk .{ .print = .{ .args = args, .newline = newline } };
                break :blk .{ .call = .{ .callee = try emitter.value(data.rhs), .args = args, .noreturn = try self.directNoreturn(data.rhs) } };
            },
            .call, .call_one => blk: {
                const call = ast.fullCall(node).?;
                if (self.isAscription(call.ast.fn_expr)) {
                    try emitter.values.put(emitter.allocator, node, try emitter.value(call.ast.args[1]));
                    return true;
                }
                if (self.isLen(call.ast.fn_expr)) break :blk .{ .array_len = try emitter.value(call.ast.args[0]) };
                if (self.stringBytes(call.ast.fn_expr)) |to_bytes| {
                    const value = try emitter.value(call.ast.args[0]);
                    break :blk if (to_bytes) .{ .string_to_bytes = value } else .{ .bytes_to_string = value };
                }
                const args = try emitter.allocator.alloc(Ir.ValueId, call.ast.args.len);
                for (call.ast.args, args) |arg, *value| value.* = try emitter.value(arg);
                if (self.printing(call.ast.fn_expr)) |newline| break :blk .{ .print = .{ .args = args, .newline = newline } };
                break :blk .{ .call = .{ .callee = try emitter.value(call.ast.fn_expr), .args = args, .noreturn = try self.directNoreturn(call.ast.fn_expr) } };
            },
            else => {
                _ = try self.fail(.unsupported_lowering, node, null);
                return false;
            },
        };
        if (op == .call) {
            if (!try self.emitCall(node, ty, op.call)) return false;
        } else try emitter.record(node, ty, self.irSpan(node), op);
        return true;
    }

    const ClearPlace = struct {
        binding: Binding,
        ty: Ir.TypeId,
        path: [Ir.max_record_depth]u32 = undefined,
        len: usize = 0,
    };

    fn clearStorage(self: *Context, node: Ast.Node.Index) Error!?ClearPlace {
        const ast = &self.module.source.ast;
        var nodes: [Ir.max_record_depth]Ast.Node.Index = undefined;
        var len: usize = 0;
        var root = node;
        while (ast.nodes.items(.tag)[root] == .field_access and try self.staticMethod(root) == null) {
            if (len == nodes.len) {
                _ = try self.fail(.record_layout_limit, node, null);
                return null;
            }
            nodes[len] = root;
            len += 1;
            root = ast.nodes.items(.data)[root].lhs;
        }
        const binding = (if (len != 0) try self.fieldStorageBinding(root, nodes[len - 1]) else try self.storageBinding(root)) orelse {
            _ = try self.fail(.unsupported_assignment_target, node, null);
            return null;
        };
        if (binding.borrowed and self.ir.getType(binding.known.ty).? == .reference) {
            _ = try self.fail(.unsupported_borrow, node, binding.name_span);
            return null;
        }
        if (self.mutationOrigin(binding)) |origin| {
            _ = try self.fail(.borrow_conflict, node, origin);
            return null;
        }
        var place: ClearPlace = .{ .binding = binding, .ty = binding.known.ty, .len = len };
        for (0..len) |p| {
            const access = nodes[len - p - 1];
            const record = self.ir.getType(place.ty).?;
            if (record != .record or record.record.tagged) {
                _ = try self.fail(.unsupported_assignment_target, access, null);
                return null;
            }
            const field = self.fieldIndex(place.ty, ast.tokenSlice(ast.nodes.items(.data)[access].rhs)) orelse {
                _ = try self.fail(.unknown_field, access, null);
                return null;
            };
            place.path[p] = field;
            place.ty = record.record.fields[field].ty;
        }
        return place;
    }

    fn clearArray(self: *Context, node: Ast.Node.Index, operand: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const unit = try self.ir.internType(.void);
        // Element writes use the same pre-index handle snapshot as assignment.
        // No fresh loan is introduced: an effectful index may replace the owner.
        if (ast.nodes.items(.tag)[operand] == .array_access) {
            if (ast.hasTrailingComma(operand)) return self.fail(.unsupported_body_expression, operand, null);
            const access = ast.nodes.items(.data)[operand];
            const place = (try self.clearStorage(access.lhs)) orelse return null;
            const array = self.ir.getType(place.ty).?;
            if (array != .array or self.ir.getType(array.array.child).? != .array)
                return self.fail(.unsupported_assignment_target, operand, null);
            if (!self.ir.getType(array.array.child).?.array.mutable) return self.fail(.immutable_assignment, operand, place.binding.name_span);
            const reservation: Reservation = .{ .owner = if (place.binding.loan_owner) |loan| loan.owner else place.binding.name_span, .origin = self.irSpan(node), .parent = self.reservation };
            const parent = self.reservation;
            if (place.binding.borrowed) self.reservation = try self.borrowReservations(place.binding, &reservation);
            defer self.reservation = parent;
            if (try self.expression(access.lhs, .{ .ty = place.ty }, depth + 1) == null) return null;
            const index = try self.ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } });
            if (try self.expression(access.rhs, .{ .ty = index }, depth + 1) == null) return null;
            if (!self.terminated) if (self.emitter) |emitter| {
                const element = try emitter.append(array.array.child, self.irSpan(operand), .{ .array_index = .{ .array = try emitter.value(access.lhs), .index = try emitter.value(access.rhs) } });
                const slot = try emitter.append(array.array.child, self.irSpan(operand), .{ .local_slot = element });
                _ = try emitter.append(unit, self.irSpan(node), .{ .array_clear = .{ .target = .{ .slot = slot } } });
                try emitter.record(node, unit, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = unit, .value = .void }) });
            };
        } else {
            const place = (try self.clearStorage(operand)) orelse return null;
            if (self.ir.getType(place.ty).? != .array) return self.fail(.expression_type_mismatch, operand, null);
            if (!self.ir.getType(place.ty).?.array.mutable) return self.fail(.immutable_assignment, operand, place.binding.name_span);
            if (self.emitter) |emitter| try emitter.record(node, unit, self.irSpan(node), .{ .array_clear = .{
                .target = if (place.binding.borrowed) .{ .borrow = place.binding.borrow.? } else .{ .slot = place.binding.slot.? },
                .path = try emitter.allocator.dupe(u32, place.path[0..place.len]),
            } });
        }
        return self.fit(unit, expected, node);
    }

    fn fieldAssignment(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        const target = ast.nodes.items(.data)[data.lhs];
        const name = ast.tokenSlice(target.rhs);
        var path_nodes: [Ir.max_record_depth]Ast.Node.Index = undefined;
        var path_len: usize = 0;
        var root = target.lhs;
        while (ast.nodes.items(.tag)[root] == .field_access and try self.staticMethod(root) == null) {
            if (path_len == path_nodes.len) return self.fail(.record_layout_limit, data.lhs, null);
            path_nodes[path_len] = root;
            path_len += 1;
            root = ast.nodes.items(.data)[root].lhs;
        }
        const binding = (try self.fieldStorageBinding(root, root)) orelse return self.fail(if (ast.nodes.items(.tag)[root] == .identifier) .unknown_name else .unsupported_assignment_target, if (ast.nodes.items(.tag)[root] == .identifier) target.lhs else data.lhs, null);
        if (binding.borrowed and self.ir.getType(binding.known.ty).? == .reference) return self.fail(.unsupported_borrow, root, binding.name_span);
        if (self.mutationOrigin(binding)) |origin| return self.fail(.borrow_conflict, root, origin);
        var record_id = binding.known.ty;
        var path: [Ir.max_record_depth]u32 = undefined;
        for (0..path_len) |p| {
            const access = path_nodes[path_len - p - 1];
            const part = ast.tokenSlice(ast.nodes.items(.data)[access].rhs);
            const current = self.ir.getType(record_id).?;
            if (current != .record or current.record.tagged) return self.fail(.unsupported_assignment_target, access, null);
            const index = self.fieldIndex(record_id, part) orelse return self.fail(.unknown_field, access, null);
            path[p] = index;
            record_id = current.record.fields[index].ty;
        }
        const record = self.ir.getType(record_id).?;
        if (record != .record or record.record.tagged) return self.fail(.unsupported_assignment_target, data.lhs, null);
        const index = self.fieldIndex(record_id, name) orelse return self.fail(.unknown_field, data.lhs, null);
        const field = record.record.fields[index];
        const reservation: Reservation = .{ .owner = if (binding.loan_owner) |loan| loan.owner else binding.name_span, .origin = if (binding.loan_owner) |loan| loan.origin else self.irSpan(node), .parent = self.reservation };
        const parent = self.reservation;
        if (binding.borrowed) self.reservation = try self.borrowReservations(binding, &reservation);
        defer self.reservation = parent;
        const tag = ast.nodes.items(.tag)[node];
        const compound = tag != .assign;
        const ty = self.ir.getType(field.ty).?;
        if (tag == .assign_add and ty == .array) {
            if (!ty.array.mutable) return self.fail(.immutable_assignment, data.lhs, binding.name_span);
        } else if (!binding.mutable) return self.fail(.immutable_assignment, root, binding.name_span);
        const nominal_compound = compound and (ty == .record or ty == .enumeration);
        const right = if (compound) try self.operatorRight(node, .{ .ty = field.ty }, data.rhs, true, depth) else Known{ .ty = field.ty };
        const mixed_compound = compound and (nominal_compound or self.ir.getType(right.ty).? == .record or self.ir.getType(right.ty).? == .enumeration);
        const hook = if (mixed_compound) (try self.compoundOperator(node, field.ty, right.ty)) orelse return null else null;
        if (compound and !mixed_compound and ty != .integer and !(ty == .float and tag != .assign_mod) and !((ty == .string or ty == .array) and tag == .assign_add)) return self.fail(.operator_not_supported, node, null);
        if (compound and try self.expression(data.lhs, .{ .ty = field.ty }, depth + 1) == null) return null;
        // Append consumes the RHS last without language callbacks. Only its
        // final read may project storage; internal effectful bases still snapshot.
        const rhs = if (compound and ty == .array and hook == null)
            try self.arrayOperand(data.rhs, .{ .ty = field.ty }, true, depth + 1)
        else
            try self.expression(data.rhs, if (mixed_compound) right else Known{ .ty = field.ty }, depth + 1);
        if (rhs == null) return null;
        const unit = try self.ir.internType(.void);
        if (!self.terminated) {
            if (self.emitter) |emitter| {
                var value = try emitter.value(data.rhs);
                if (compound and ty == .array and hook == null) {
                    try emitter.record(node, unit, self.irSpan(node), .{ .array_extend = .{ .array = try emitter.value(data.lhs), .rhs = value } });
                    return self.fit(unit, expected, node);
                } else if (hook) |selected| {
                    value = (try self.emitOperator(node, selected, try emitter.value(data.lhs), value)) orelse return null;
                } else if (compound) value = try emitter.append(field.ty, self.irSpan(node), .{ .binary = .{
                    .op = switch (tag) {
                        .assign_add => .add,
                        .assign_sub => .sub,
                        .assign_mul => .mul,
                        .assign_div => .div,
                        .assign_mod => .mod,
                        else => unreachable,
                    },
                    .lhs = try emitter.value(data.lhs),
                    .rhs = value,
                } });
                if (binding.borrowed) {
                    if (path_len == path.len) return self.fail(.record_layout_limit, data.lhs, null);
                    path[path_len] = index;
                    try emitter.record(node, unit, self.irSpan(node), .{ .borrow_store = .{ .borrow = binding.borrow.?, .value = value, .path = try emitter.allocator.dupe(u32, path[0 .. path_len + 1]) } });
                } else try emitter.record(node, unit, self.irSpan(node), .{ .field_store = .{ .slot = binding.slot.?, .index = index, .value = value, .path = try emitter.allocator.dupe(u32, path[0..path_len]) } });
            }
        }
        return self.fit(unit, expected, node);
    }

    fn elementAssignment(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        if (ast.hasTrailingComma(data.lhs)) return self.fail(.unsupported_body_expression, data.lhs, null);
        const target = ast.nodes.items(.data)[data.lhs];
        const tag = ast.nodes.items(.tag)[node];
        const compound = tag != .assign;
        var root = target.lhs;
        var nodes: [Ir.max_record_depth]Ast.Node.Index = undefined;
        var path_len: usize = 0;
        while (ast.nodes.items(.tag)[root] == .field_access and try self.staticMethod(root) == null) {
            if (path_len == nodes.len) return self.fail(.record_layout_limit, data.lhs, null);
            nodes[path_len] = root;
            path_len += 1;
            root = ast.nodes.items(.data)[root].lhs;
        }
        const dereferenced = ast.nodes.items(.tag)[root] == .deref;
        const binding = (if (path_len != 0) try self.fieldStorageBinding(root, nodes[path_len - 1]) else try self.storageBinding(root)) orelse return self.fail(if (ast.nodes.items(.tag)[root] == .identifier) .unknown_name else .unsupported_assignment_target, if (ast.nodes.items(.tag)[root] == .identifier) target.lhs else data.lhs, null);
        if (binding.borrowed and !dereferenced and path_len == 0) return self.fail(.unsupported_borrow, root, binding.name_span);
        const reservation: Reservation = .{ .owner = if (binding.loan_owner) |loan| loan.owner else binding.name_span, .origin = if (binding.loan_owner) |loan| loan.origin else self.irSpan(node), .parent = self.reservation };
        const parent = self.reservation;
        if (binding.borrowed) self.reservation = try self.borrowReservations(binding, &reservation);
        defer self.reservation = parent;
        if (self.mutationOrigin(binding)) |origin| return self.fail(.borrow_conflict, target.lhs, origin);
        var array_id = binding.known.ty;
        var path: [Ir.max_record_depth]u32 = undefined;
        for (0..path_len) |p| {
            const access = nodes[path_len - p - 1];
            const record = self.ir.getType(array_id).?;
            if (record != .record or record.record.tagged) return self.fail(.unsupported_assignment_target, access, null);
            const field = self.fieldIndex(array_id, ast.tokenSlice(ast.nodes.items(.data)[access].rhs)) orelse return self.fail(.unknown_field, access, null);
            path[p] = field;
            array_id = record.record.fields[field].ty;
        }
        const array = self.ir.getType(array_id).?;
        if (array != .array) return self.fail(.unsupported_assignment_target, data.lhs, null);
        const element = self.ir.getType(array.array.child).?;
        const extend_array = tag == .assign_add and element == .array;
        if (extend_array) {
            if (!element.array.mutable) return self.fail(.immutable_assignment, data.lhs, binding.name_span);
        } else if (!array.array.mutable) return self.fail(.immutable_assignment, target.lhs, binding.name_span);
        const nominal_compound = compound and (element == .record or element == .enumeration);
        const right = if (compound) try self.operatorRight(node, .{ .ty = array.array.child }, data.rhs, true, depth) else Known{ .ty = array.array.child };
        const mixed_compound = compound and (nominal_compound or self.ir.getType(right.ty).? == .record or self.ir.getType(right.ty).? == .enumeration);
        const hook = if (mixed_compound) (try self.compoundOperator(node, array.array.child, right.ty)) orelse return null else null;
        if (compound and !mixed_compound and !extend_array and self.ir.getType(array.array.child).? != .integer and !(self.ir.getType(array.array.child).? == .float and tag != .assign_mod)) return self.fail(.operator_not_supported, node, binding.known.annotation);
        if (try self.expression(target.lhs, .{ .ty = array_id }, depth + 1) == null) return null;
        const index = try self.ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } });
        if (try self.expression(target.rhs, .{ .ty = index }, depth + 1) == null) return null;
        // Use the same pre-index snapshot for both the old element and final
        // replacement, even if index/RHS effects replace the local array.
        var old: ?Ir.ValueId = null;
        if (compound and !self.terminated) {
            if (self.emitter) |emitter| old = try emitter.append(array.array.child, self.irSpan(data.lhs), .{ .array_index = .{
                .array = try emitter.value(target.lhs),
                .index = try emitter.value(target.rhs),
            } });
        }
        const rhs = if (extend_array and hook == null)
            try self.arrayOperand(data.rhs, .{ .ty = array.array.child }, true, depth + 1)
        else
            try self.expression(data.rhs, if (mixed_compound) right else Known{ .ty = array.array.child }, depth + 1);
        if (rhs == null) return null;
        const unit = try self.ir.internType(.void);
        if (!self.terminated) {
            if (self.emitter) |emitter| {
                var value = try emitter.value(data.rhs);
                if (extend_array and hook == null) {
                    try emitter.record(node, unit, self.irSpan(node), .{ .array_extend = .{ .array = old.?, .rhs = value } });
                    return self.fit(unit, expected, node);
                }
                if (hook) |selected| {
                    value = (try self.emitOperator(node, selected, old.?, value)) orelse return null;
                } else if (compound) value = try emitter.append(array.array.child, self.irSpan(node), .{ .binary = .{
                    .op = switch (tag) {
                        .assign_add => .add,
                        .assign_sub => .sub,
                        .assign_mul => .mul,
                        .assign_div => .div,
                        .assign_mod => .mod,
                        else => unreachable,
                    },
                    .lhs = old.?,
                    .rhs = value,
                } });
                _ = try emitter.append(array_id, self.irSpan(node), .{ .array_set = .{ .array = try emitter.value(target.lhs), .index = try emitter.value(target.rhs), .value = value } });
                try emitter.record(node, unit, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = unit, .value = .void }) });
            }
        }
        return self.fit(unit, expected, node);
    }

    const MatchSubject = struct { ty: Ir.TypeId, value: ?Ir.ValueId };
    const MatchResult = struct { ty: Ir.TypeId, value: ?Ir.ValueId };

    fn wildcard(self: *Context, node: Ast.Node.Index) bool {
        const ast = &self.module.source.ast;
        return ast.nodes.items(.tag)[node] == .identifier and std.mem.eql(u8, ast.tokenSlice(ast.nodes.items(.main_token)[node]), "_");
    }

    fn catchall(self: *Context, patterns: []const Ast.Node.Index) bool {
        for (patterns) |pattern| if (!self.wildcard(pattern)) return false;
        return true;
    }

    fn patternShape(self: *Context, node: Ast.Node.Index, depth: usize) Error!bool {
        if (depth >= max_recursive_depth) {
            _ = try self.fail(.body_nesting_limit, node, null);
            return false;
        }
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        switch (ast.nodes.items(.tag)[node]) {
            .bit_or => return try self.patternShape(data.lhs, depth + 1) and try self.patternShape(data.rhs, depth + 1),
            .number_literal, .string_literal, .char_literal, .enum_literal => return true,
            .field_access => if (try Literal.qualifiedEnum(self.module, self.ir, node) != null) return true,
            .negation => if (ast.nodes.items(.tag)[data.rhs] == .number_literal) return true,
            .identifier => {
                const name = ast.tokenSlice(ast.nodes.items(.main_token)[node]);
                if (std.mem.eql(u8, name, "true") or std.mem.eql(u8, name, "false") or self.wildcard(node)) return true;
            },
            else => {},
        }
        _ = try self.fail(.unsupported_match_pattern, node, null);
        return false;
    }

    // Only a single canonical bool has finite coverage in this bounded slice.
    // Validate even the final pattern: lowering may omit its comparison only
    // after this proof, never merely because it is the last source prong.
    fn booleanPatternCoverage(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId, depth: usize) Error!?u2 {
        if (depth >= max_recursive_depth) {
            _ = try self.fail(.body_nesting_limit, node, null);
            return null;
        }
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[node] == .bit_or) {
            const data = ast.nodes.items(.data)[node];
            const left = (try self.booleanPatternCoverage(data.lhs, ty, depth + 1)) orelse return null;
            const right = (try self.booleanPatternCoverage(data.rhs, ty, depth + 1)) orelse return null;
            return left | right;
        }
        if (self.wildcard(node)) return 3;
        return switch (try Literal.check(self.module, self.ir, node, ty, null)) {
            .constant => |id| if (self.ir.getConstant(id).?.value.boolean) @as(u2, 2) else @as(u2, 1),
            .failed => null,
            .not_literal => blk: {
                _ = try self.fail(.unsupported_match_pattern, node, null);
                break :blk null;
            },
        };
    }

    const EnumCoverage = struct { fresh: bool, previous: ?Module.Span = null };

    fn enumPatternCoverage(self: *Context, node: Ast.Node.Index, ty: Ir.TypeId, covered: []?Module.Span, depth: usize) Error!?EnumCoverage {
        if (depth >= max_recursive_depth) {
            _ = try self.fail(.body_nesting_limit, node, null);
            return null;
        }
        const ast = &self.module.source.ast;
        if (ast.nodes.items(.tag)[node] == .bit_or) {
            const data = ast.nodes.items(.data)[node];
            const left = (try self.enumPatternCoverage(data.lhs, ty, covered, depth + 1)) orelse return null;
            const right = (try self.enumPatternCoverage(data.rhs, ty, covered, depth + 1)) orelse return null;
            return .{ .fresh = left.fresh or right.fresh, .previous = left.previous orelse right.previous };
        }
        const location = self.irSpan(node);
        const pattern_span: Module.Span = location;
        if (self.wildcard(node)) {
            var coverage: EnumCoverage = .{ .fresh = false };
            for (covered) |*entry| {
                if (entry.*) |previous| {
                    if (coverage.previous == null) coverage.previous = previous;
                } else {
                    entry.* = pattern_span;
                    coverage.fresh = true;
                }
            }
            return coverage;
        }
        switch (try Literal.check(self.module, self.ir, node, ty, null)) {
            .failed => return null,
            .not_literal => {
                _ = try self.fail(.unsupported_match_pattern, node, null);
                return null;
            },
            .constant => |constant| {
                const index = self.ir.getConstant(constant).?.value.enum_tag;
                const previous = covered[index];
                if (previous == null) covered[index] = pattern_span;
                return .{ .fresh = previous == null, .previous = previous };
            },
        }
    }

    // Patterns contain no effects. Comparisons use the subject snapshots, never
    // revisit subject ASTs, and reuse verified short-circuit boolean regions.
    fn matchPattern(self: *Context, node: Ast.Node.Index, subject: MatchSubject, depth: usize) Error!?MatchResult {
        if (depth >= max_recursive_depth) {
            _ = try self.fail(.body_nesting_limit, node, null);
            return null;
        }
        const boolean = try self.ir.internType(.boolean);
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        if (ast.nodes.items(.tag)[node] == .bit_or) {
            const left = (try self.matchPattern(data.lhs, subject, depth + 1)) orelse return null;
            const start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
            const right = (try self.matchPattern(data.rhs, subject, depth + 1)) orelse return null;
            return .{ .ty = boolean, .value = if (self.emitter) |emitter| try emitter.append(boolean, self.irSpan(node), .{ .short_circuit = .{
                .kind = .@"or",
                .lhs = left.value.?,
                .rhs_start = start,
                .rhs = right.value.?,
            } }) else null };
        }
        if (self.tagged(subject.ty) and ast.nodes.items(.tag)[node] == .enum_literal) {
            const index = self.fieldIndex(subject.ty, ast.tokenSlice(ast.nodes.items(.main_token)[node])) orelse {
                _ = try self.fail(.unknown_field, node, null);
                return null;
            };
            return .{ .ty = boolean, .value = if (self.emitter) |emitter| try emitter.append(boolean, self.irSpan(node), .{ .union_tag = .{ .base = subject.value.?, .index = index } }) else null };
        }
        if (ast.nodes.items(.tag)[node] == .enum_literal and self.ir.getType(subject.ty).? != .enumeration) {
            _ = try self.fail(.unsupported_match_pattern, node, null);
            return null;
        }
        const constant = if (self.wildcard(node))
            try self.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } })
        else switch (try Literal.check(self.module, self.ir, node, subject.ty, null)) {
            .constant => |constant| constant,
            .failed => return null,
            .not_literal => {
                _ = try self.fail(.unsupported_match_pattern, node, null);
                return null;
            },
        };
        var value: ?Ir.ValueId = null;
        if (self.emitter) |emitter| {
            value = try emitter.append(if (self.wildcard(node)) boolean else subject.ty, self.irSpan(node), .{ .constant = constant });
            if (!self.wildcard(node)) value = try emitter.append(boolean, self.irSpan(node), .{ .binary = .{ .op = .eq, .lhs = subject.value.?, .rhs = value.?, .enum_tag = self.ir.getType(subject.ty).? == .enumeration } });
        }
        return .{ .ty = boolean, .value = value };
    }

    fn bindMatchCapture(self: *Context, prong: Ast.full.MatchCase.Components, subjects: []const MatchSubject) Error!bool {
        const token = prong.capture_token orelse return true;
        const ast = &self.module.source.ast;
        if (subjects.len != 1 or !self.tagged(subjects[0].ty) or prong.values.len != 1 or ast.nodes.items(.tag)[prong.values[0]] != .enum_literal) {
            _ = try self.fail(.invalid_match_capture, prong.target_expr, null);
            return false;
        }
        const name = ast.tokenSlice(token);
        if (std.mem.startsWith(u8, name, "@\"") or std.mem.eql(u8, name, "_")) {
            _ = try self.fail(.invalid_match_capture, prong.target_expr, null);
            return false;
        }
        if (isPrimitive(name)) {
            try self.module.diagnostics.append(self.module.allocator, .{ .tag = .unsupported_shadowing, .span = self.module.tokenSpan(token) });
            return false;
        }
        const index = self.fieldIndex(subjects[0].ty, ast.tokenSlice(ast.nodes.items(.main_token)[prong.values[0]])) orelse return false;
        const ty = self.ir.getType(subjects[0].ty).?.record.fields[index].ty;
        const value = if (self.emitter) |emitter| try emitter.append(ty, self.irSpan(prong.target_expr), .{ .union_payload = .{ .base = subjects[0].value.?, .index = index } }) else null;
        try self.bindLocal(name, .{ .known = .{ .ty = ty }, .name_span = self.module.tokenSpan(token), .value = value });
        return true;
    }

    fn matchProngs(self: *Context, owner: Ast.Node.Index, cases: []const Ast.Node.Index, subjects: []const MatchSubject, hint: ?Known, depth: usize) Error!?MatchResult {
        if (depth >= max_recursive_depth) {
            _ = try self.fail(.body_nesting_limit, owner, null);
            return null;
        }
        const ast = &self.module.source.ast;
        const prong = ast.fullMatchCase(cases[0]).?.ast;
        if (cases.len == 1) {
            const start = self.locals.items.len;
            const parent_scope_start = self.scope_start;
            self.scope_start = start;
            defer self.scope_start = parent_scope_start;
            defer self.restoreScope(start);
            if (!try self.bindMatchCapture(prong, subjects)) return null;
            const ty = (try self.expression(prong.target_expr, hint, depth + 1)) orelse return null;
            return .{ .ty = ty, .value = if (self.emitter) |emitter| try emitter.value(prong.target_expr) else null };
        }
        var condition: ?Ir.ValueId = null;
        const boolean = try self.ir.internType(.boolean);
        for (prong.values, subjects, 0..) |pattern, subject, i| {
            const start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
            const part = (try self.matchPattern(pattern, subject, depth + 1)) orelse return null;
            if (self.emitter) |emitter| condition = if (i == 0) part.value.? else try emitter.append(boolean, self.irSpan(pattern), .{ .short_circuit = .{
                .kind = .@"and",
                .lhs = condition.?,
                .rhs_start = start,
                .rhs = part.value.?,
            } });
        }
        const then_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
        const scope = self.locals.items.len;
        const parent_scope_start = self.scope_start;
        self.scope_start = scope;
        defer self.scope_start = parent_scope_start;
        if (!try self.bindMatchCapture(prong, subjects)) return null;
        const then_ty = try self.expression(prong.target_expr, hint, depth + 1);
        self.restoreScope(scope);
        if (then_ty == null) return null;
        const then_terminal = self.terminated;
        const then_value = if (self.emitter) |emitter| try emitter.value(prong.target_expr) else null;
        self.terminated = false;
        const else_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
        const rest = (try self.matchProngs(owner, cases[1..], subjects, hint orelse if (!then_terminal) Known{ .ty = then_ty.? } else null, depth + 1)) orelse return null;
        const else_terminal = self.terminated;
        self.terminated = then_terminal and else_terminal;
        const merged = if (self.terminated) try self.ir.internType(.void) else if (then_terminal) rest.ty else then_ty.?;
        if (!then_terminal and !else_terminal and then_ty.? != rest.ty) {
            _ = try self.fail(.expression_type_mismatch, cases[1], self.span(prong.target_expr));
            return null;
        }
        const value = if (self.emitter) |emitter| try emitter.append(merged, self.irSpan(cases[0]), .{ .branch = .{
            .condition = condition.?,
            .then_start = then_start,
            .else_start = else_start,
            .then_value = then_value.?,
            .else_value = rest.value.?,
            .returns = self.terminated,
        } }) else null;
        if (self.terminated) self.terminal = value;
        return .{ .ty = merged, .value = value };
    }

    fn validateMatchPatterns(self: *Context, node: Ast.Node.Index, subjects: []const MatchSubject, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const match = ast.fullMatch(node).?.ast;
        for (match.cases) |case| {
            const patterns = ast.fullMatchCase(case).?.ast.values;
            const fallback = patterns.len == 1 and self.wildcard(patterns[0]);
            if (!fallback and patterns.len != match.subjects.len) return self.fail(.match_pattern_count, case, null);
            for (patterns) |pattern| if (!try self.patternShape(pattern, depth + 1)) return null;
        }
        for (match.subjects, subjects) |subject, snapshot| {
            const scalar = self.ir.getType(snapshot.ty).?;
            if (scalar != .boolean and scalar != .integer and scalar != .string and scalar != .rune and !(subjects.len == 1 and (self.tagged(snapshot.ty) or scalar == .enumeration))) return self.fail(.unsupported_match_subject, subject, null);
        }
        const union_match = subjects.len == 1 and self.tagged(subjects[0].ty);
        if (!union_match) for (match.cases) |case| {
            if (ast.fullMatchCase(case).?.ast.capture_token != null) return self.fail(.invalid_match_capture, case, null);
        };
        if (union_match) {
            const fields = self.ir.getType(subjects[0].ty).?.record.fields;
            const covered = try self.module.allocator.alloc(?Module.Span, fields.len);
            defer self.module.allocator.free(covered);
            @memset(covered, null);
            var fallback: ?Module.Span = null;
            for (match.cases) |case| {
                const prong = ast.fullMatchCase(case).?.ast;
                const pattern = prong.values[0];
                if (fallback) |previous| return self.fail(.match_covered_union_prong, pattern, previous);
                if (self.wildcard(pattern)) {
                    if (prong.capture_token != null) return self.fail(.invalid_match_capture, case, null);
                    var all = true;
                    for (covered) |entry| if (entry == null) {
                        all = false;
                    };
                    if (all) return self.fail(.match_covered_union_prong, pattern, covered[0]);
                    fallback = self.span(pattern);
                    continue;
                }
                if (ast.nodes.items(.tag)[pattern] != .enum_literal) return self.fail(.unsupported_match_pattern, pattern, null);
                const index = self.fieldIndex(subjects[0].ty, ast.tokenSlice(ast.nodes.items(.main_token)[pattern])) orelse return self.fail(.unknown_field, pattern, null);
                if (covered[index]) |previous| return self.fail(.match_covered_union_prong, pattern, previous);
                covered[index] = self.span(pattern);
            }
            if (fallback == null) for (covered) |entry| {
                if (entry == null) return self.fail(.match_missing_variants, node, null);
            };
        } else if (subjects.len == 1 and self.ir.getType(subjects[0].ty).? == .enumeration) {
            const tags = self.ir.getType(subjects[0].ty).?.enumeration.tags;
            const covered = try self.module.allocator.alloc(?Module.Span, tags.len);
            defer self.module.allocator.free(covered);
            @memset(covered, null);
            for (match.cases) |case| {
                const pattern = ast.fullMatchCase(case).?.ast.values[0];
                const coverage = (try self.enumPatternCoverage(pattern, subjects[0].ty, covered, depth + 1)) orelse return null;
                if (!coverage.fresh) return self.fail(.match_covered_enum_prong, pattern, coverage.previous);
            }
            for (covered) |entry| if (entry == null) return self.fail(.match_missing_variants, node, null);
        } else if (subjects.len == 1 and self.ir.getType(subjects[0].ty).? == .boolean) {
            var covered: u2 = 0;
            var first_true: ?Module.Span = null;
            var first_false: ?Module.Span = null;
            for (match.cases) |case| {
                const pattern = ast.fullMatchCase(case).?.ast.values[0];
                const coverage = (try self.booleanPatternCoverage(pattern, subjects[0].ty, depth + 1)) orelse return null;
                if (coverage & ~covered == 0) return self.fail(.match_covered_boolean_prong, pattern, if (coverage & 2 != 0) first_true else first_false);
                if (coverage & 2 != 0 and first_true == null) first_true = self.span(pattern);
                if (coverage & 1 != 0 and first_false == null) first_false = self.span(pattern);
                covered |= coverage;
            }
            if (covered != 3) return self.fail(switch (covered) {
                0 => .match_missing_boolean_values,
                1 => .match_missing_true,
                2 => .match_missing_false,
                3 => unreachable,
            }, node, null);
        } else {
            if (match.cases.len == 0) return self.fail(.match_missing_catchall, node, null);
            for (match.cases, 0..) |case, i| {
                const patterns = ast.fullMatchCase(case).?.ast.values;
                const all = self.catchall(patterns);
                if (all and i + 1 != match.cases.len) return self.fail(.match_catchall_not_last, case, null);
                if (!all and i + 1 == match.cases.len) return self.fail(.match_missing_catchall, case, null);
            }
        }
        return try self.ir.internType(.void);
    }

    fn matchExpression(self: *Context, node: Ast.Node.Index, expected: ?Known, hint: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const match = ast.fullMatch(node).?.ast;
        const subjects = try self.module.allocator.alloc(MatchSubject, match.subjects.len);
        defer self.module.allocator.free(subjects);
        for (match.subjects, subjects) |subject, *snapshot| {
            const ty = (try self.expression(subject, null, depth + 1)) orelse return null;
            if (self.terminated) return if (expected) |want| want.ty else ty;
            snapshot.* = .{ .ty = ty, .value = if (self.emitter) |emitter| try emitter.value(subject) else null };
        }
        if (try self.validateMatchPatterns(node, subjects, depth) == null) return null;
        const result = (try self.matchProngs(node, match.cases, subjects, hint, depth + 1)) orelse return null;
        if (self.emitter) |emitter| try emitter.values.put(emitter.allocator, node, result.value.?);
        return self.fit(result.ty, expected, node);
    }

    fn interpolationError(self: *Context, tag: Module.Diagnostic.Tag, location: Module.Span) Error!?Ir.TypeId {
        try self.module.diagnostics.append(self.module.allocator, .{ .tag = tag, .span = location });
        return null;
    }

    fn stringChunk(self: *Context, raw: []const u8, location: Module.Span, ty: Ir.TypeId) Error!?Ir.ConstId {
        const bytes = try std.mem.concat(self.module.allocator, u8, &.{ "\"", raw, "\"" });
        defer self.module.allocator.free(bytes);
        var decoded = std.Io.Writer.Allocating.init(self.module.allocator);
        defer decoded.deinit();
        const result = string_literal.parseWrite(&decoded.writer, bytes) catch return error.OutOfMemory;
        const issue: ?Literal.StringIssue = switch (result) {
            .success => Literal.stringIssue(bytes, decoded.written()),
            .failure => |failure| .{ .offset = switch (failure) {
                .empty_char_literal => unreachable,
                inline else => |offset| offset,
            }, .tag = Module.Diagnostic.Tag.invalid_literal },
        };
        if (issue) |bad| {
            const start = location.start + @as(u32, @intCast(bad.offset - 1));
            _ = try self.interpolationError(bad.tag, .{ .source = location.source, .start = start, .end = @min(location.end, start + 1) });
            return null;
        }
        return try self.ir.internConstant(.{ .ty = ty, .value = .{ .string = decoded.written() } });
    }

    fn stringInterpolation(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const location = self.span(node);
        const bytes = self.module.sourceSlice(location).?;
        const string = try self.ir.internType(.string);
        var result: ?Ir.ValueId = null;
        var offset: usize = 1;
        var chunk: usize = 1;
        const data = self.module.source.ast.nodes.items(.data)[node];
        const expressions = self.module.source.ast.extra_data[data.lhs..data.rhs];
        var placeholder: usize = 0;
        while (offset < bytes.len) {
            if (offset < bytes.len - 1 and bytes[offset] == '\\') {
                switch (string_literal.parseEscapeSequence(bytes, &offset)) {
                    .success => continue,
                    .failure => return self.interpolationError(.invalid_literal, location),
                }
            }
            if (offset == bytes.len - 1 or bytes[offset] == '{' or bytes[offset] == '}') {
                if (offset > chunk) {
                    const constant = (try self.stringChunk(bytes[chunk..offset], .{
                        .source = location.source,
                        .start = location.start + @as(u32, @intCast(chunk)),
                        .end = location.start + @as(u32, @intCast(offset)),
                    }, string)) orelse return null;
                    if (self.emitter) |emitter| {
                        const value = try emitter.append(string, self.irSpan(node), .{ .constant = constant });
                        result = if (result) |left| try emitter.append(string, self.irSpan(node), .{ .binary = .{ .op = .add, .lhs = left, .rhs = value } }) else value;
                    }
                }
                if (offset == bytes.len - 1) break;
                const brace = offset;
                offset += 1;
                const start = offset;
                offset = if (bytes[brace] == '{') Interpolation.placeholderEnd(bytes, start) orelse bytes.len - 1 else start;
                if (bytes[brace] != '{' or offset >= bytes.len - 1 or placeholder >= expressions.len or expressions[placeholder] == 0)
                    return self.interpolationError(.invalid_interpolation, .{ .source = location.source, .start = location.start + @as(u32, @intCast(brace)), .end = location.start + @as(u32, @intCast(@min(offset + 1, bytes.len - 1))) });
                const embedded = expressions[placeholder];
                placeholder += 1;
                if (self.string_syntax_only) {
                    offset += 1;
                    chunk = offset;
                    continue;
                }
                const ty = (try self.printExpression(embedded, depth + 1)) orelse return null;
                if (self.terminated) return self.fit(string, expected, node);
                const scalar = self.ir.getType(ty).?;
                if (scalar != .boolean and scalar != .integer and scalar != .float and scalar != .string and scalar != .rune and scalar != .array and scalar != .array_view and scalar != .range and scalar != .record and scalar != .enumeration) return self.interpolationError(.unsupported_interpolation_type, .{ .source = location.source, .start = location.start + @as(u32, @intCast(start)), .end = location.start + @as(u32, @intCast(offset)) });
                if (!try self.convertPrintable(embedded, ty)) return null;
                if (self.emitter) |emitter| {
                    const converted = try emitter.append(string, self.irSpan(node), .{ .to_string = try emitter.value(embedded) });
                    result = if (result) |left| try emitter.append(string, self.irSpan(node), .{ .binary = .{ .op = .add, .lhs = left, .rhs = converted } }) else converted;
                }
                offset += 1;
                chunk = offset;
            } else offset += 1;
        }
        if (self.emitter) |emitter| try emitter.values.put(emitter.allocator, node, result orelse return error.InvalidValueId);
        return self.fit(string, expected, node);
    }

    fn rangeValue(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        const unit = try self.ir.internType(.void);
        if (data.lhs == 0) return self.fail(.not_a_value, node, null);
        if (data.rhs == 0) return self.fail(.unsupported_iteration, node, null);
        var known = (try self.probe(data.lhs, depth + 1)) orelse try self.probe(data.rhs, depth + 1);
        if (known == null) if (expected) |context| {
            if (self.ir.getType(context.ty).? == .range) known = .{ .ty = self.ir.getType(context.ty).?.range, .annotation = context.annotation };
        };
        if (known == null) {
            if (try self.probeDefault(node, depth + 1)) |range| {
                if (self.ir.getType(range.ty).? == .range) known = .{ .ty = self.ir.getType(range.ty).?.range };
            }
        }
        if (known == null) {
            // Only literal decoding participates in this range-specific default;
            // arithmetic expressions are deliberately not constant-folded here.
            const wide = try self.ir.internType(.{ .integer = .{ .signedness = .signed, .bits = 128 } });
            var negative = false;
            for ([_]Ast.Node.Index{ data.lhs, data.rhs }) |bound| {
                switch (try Literal.check(self.module, self.ir, bound, wide, null)) {
                    .failed => return null,
                    .not_literal => {
                        // A terminal bound needs no iteration type: its control
                        // transfer belongs to the enclosing scope. Also diagnose
                        // unknown names before reporting missing numeric context.
                        if (try self.expression(bound, null, depth + 1) == null) return null;
                        if (self.terminated) return if (expected) |want| want.ty else unit;
                        return self.fail(.literal_needs_type, bound, null);
                    },
                    .constant => |id| negative = negative or self.ir.getConstant(id).?.value.signed_integer < 0,
                }
            }
            known = .{ .ty = try self.ir.internType(.{ .integer = .{ .signedness = if (negative) .signed else .unsigned, .bits = Ir.native_pointer_bits } }) };
        }
        const index_type = known.?.ty;
        if (self.ir.getType(index_type).? != .integer) return self.fail(.operator_not_supported, node, known.?.annotation);
        if (try self.expression(data.lhs, known, depth + 1) == null) return null;
        if (self.terminated) return if (expected) |want| want.ty else unit;
        if (try self.expression(data.rhs, known, depth + 1) == null) return null;
        if (self.terminated) return if (expected) |want| want.ty else unit;
        const ty = try self.ir.internType(.{ .range = index_type });
        if (self.emitter) |emitter| try emitter.record(node, ty, self.irSpan(node), .{ .range_init = .{
            .start = try emitter.value(data.lhs),
            .end = try emitter.value(data.rhs),
            .inclusive = ast.tokens.items(.tag)[ast.nodes.items(.main_token)[node]] == .period_period_equal,
        } });
        return self.fit(ty, expected, node);
    }

    fn iterationElement(self: *Context, node: Ast.Node.Index, depth: usize) Error!?Known {
        const ast = &self.module.source.ast;
        const known = (try self.probe(node, depth)) orelse
            (if (ast.nodes.items(.tag)[node] == .range) try self.probeDefault(node, depth) else null) orelse return null;
        return switch (self.ir.getType(known.ty).?) {
            .array => |array| .{ .ty = array.child },
            .array_view => |child| .{ .ty = child },
            .range => |ty| .{ .ty = ty },
            .string => .{ .ty = try self.ir.internType(.rune) },
            else => null,
        };
    }

    const ZipSource = struct {
        node: Ast.Node.Index,
        binding: Ast.Node.Index,
        ty: Ir.TypeId,
        element: Ir.TypeId,
        index_type: Ir.TypeId,
        open: bool,
        by_ref: bool,
        owner: ?Binding,
        counter: Ir.ValueId = undefined,
        end: Ir.ValueId = undefined,
        inclusive: Ir.ValueId = undefined,
        done: ?Ir.ValueId = null,
        pending_overflow: ?Ir.ValueId = null,
        loan: ?Ir.ValueId = null,
        traversal_loan: ?Ir.ValueId = null,
    };

    fn zipCondition(self: *Context, source: ZipSource, node: Ast.Node.Index) Error!Ir.ValueId {
        const emitter = self.emitter.?;
        const boolean = try self.ir.internType(.boolean);
        const location_span = self.irSpan(node);
        const active = if (source.done) |slot| active: {
            const loaded = try emitter.append(boolean, location_span, .{ .local_load = slot });
            break :active try emitter.append(boolean, location_span, .{ .unary = .{ .op = .bool_not, .operand = loaded } });
        } else null;
        const rhs_start: u32 = @intCast(emitter.instructions.items.len);
        const loaded = try emitter.append(source.index_type, location_span, .{ .local_load = source.counter });
        const less = try emitter.append(boolean, location_span, .{ .binary = .{ .op = .lt, .lhs = loaded, .rhs = source.end } });
        var condition = less;
        if (self.ir.getType(source.ty).? == .range) {
            const equal = try emitter.append(boolean, location_span, .{ .binary = .{ .op = .eq, .lhs = loaded, .rhs = source.end } });
            const equal_inclusive = try emitter.append(boolean, location_span, .{ .branch = .{ .condition = equal, .then_start = @intCast(emitter.instructions.items.len), .else_start = @intCast(emitter.instructions.items.len), .then_value = source.inclusive, .else_value = equal } });
            condition = try emitter.append(boolean, location_span, .{ .branch = .{ .condition = less, .then_start = @intCast(emitter.instructions.items.len), .else_start = @intCast(emitter.instructions.items.len), .then_value = less, .else_value = equal_inclusive } });
        }
        if (active) |lhs| condition = try emitter.append(boolean, location_span, .{ .short_circuit = .{ .kind = .@"and", .lhs = lhs, .rhs_start = rhs_start, .rhs = condition } });
        return condition;
    }

    fn iterationAssertion(self: *Context, node: Ast.Node.Index, condition: Ir.ValueId, text: []const u8) Error!void {
        const emitter = self.emitter.?;
        const unit = try self.ir.internType(.void);
        const string = try self.ir.internType(.string);
        const message = try emitter.append(string, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = string, .value = .{ .string = text } }) });
        const start = self.span(node).start;
        var line: usize = 1;
        var line_start: usize = 0;
        for (self.module.source.ast.source[0..start], 0..) |byte, index| {
            if (byte == '\n') {
                line += 1;
                line_start = index + 1;
            }
        }
        const location = try std.fmt.allocPrint(emitter.allocator, "{s}:{d}:{d}", .{ self.module.source.path, line, start - line_start + 1 });
        _ = try emitter.append(unit, self.irSpan(node), .{ .assertion = .{ .condition = condition, .message = message, .location = location } });
    }

    fn zipIncrement(self: *Context, source: ZipSource, node: Ast.Node.Index) Error!Ir.ValueId {
        const emitter = self.emitter.?;
        const location_span = self.irSpan(node);
        const unit = try self.ir.internType(.void);
        const old = try emitter.append(source.index_type, location_span, .{ .local_load = source.counter });
        var can_increment: ?Ir.ValueId = null;
        if (source.open) {
            const integer = self.ir.getType(source.index_type).?.integer;
            const signed = integer.signedness == .signed;
            const max = @as(u128, std.math.maxInt(u128)) >> @as(u7, @intCast(128 - integer.bits + @intFromBool(signed)));
            const limit = try emitter.append(source.index_type, location_span, .{ .constant = try self.ir.internConstant(.{ .ty = source.index_type, .value = if (signed) .{ .signed_integer = @intCast(max) } else .{ .unsigned_integer = max } }) });
            const safe = try emitter.append(try self.ir.internType(.boolean), location_span, .{ .binary = .{ .op = .lt, .lhs = old, .rhs = limit } });
            if (source.pending_overflow != null) can_increment = safe else try self.iterationAssertion(node, safe, "open range iteration overflow");
        }
        const increment_start: u32 = @intCast(emitter.instructions.items.len);
        const one = try emitter.append(source.index_type, location_span, .{ .constant = try self.ir.internConstant(.{ .ty = source.index_type, .value = if (self.ir.getType(source.index_type).?.integer.signedness == .signed) .{ .signed_integer = 1 } else .{ .unsigned_integer = 1 } }) });
        const next = if (self.ir.getType(source.ty).? == .string)
            try emitter.append(source.index_type, location_span, .{ .string_next = .{ .array = try emitter.value(source.node), .index = old } })
        else
            try emitter.append(source.index_type, location_span, .{ .binary = .{ .op = .add, .lhs = old, .rhs = one } });
        const increment = try emitter.append(unit, location_span, .{ .local_store = .{ .slot = source.counter, .value = next } });
        if (can_increment) |safe| {
            const overflow_start: u32 = @intCast(emitter.instructions.items.len);
            const boolean = try self.ir.internType(.boolean);
            const yes = try emitter.append(boolean, location_span, .{ .constant = try self.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } }) });
            const pending = try emitter.append(unit, location_span, .{ .local_store = .{ .slot = source.pending_overflow.?, .value = yes } });
            return emitter.append(unit, location_span, .{ .branch = .{ .condition = safe, .then_start = increment_start, .else_start = overflow_start, .then_value = increment, .else_value = pending } });
        }
        return increment;
    }

    // Body and continuation are private sibling regions. Recreate the current
    // element in the continuation before advancing any cursor, rather than
    // leaking a body-local SSA value (or element capability) into its sibling.
    fn continuationBinding(self: *Context, source: ZipSource, node: Ast.Node.Index) Error!void {
        const emitter = self.emitter orelse return;
        const ast = &self.module.source.ast;
        const capture = if (source.by_ref) ast.nodes.items(.data)[source.binding].rhs else source.binding;
        const name = ast.tokenSlice(ast.nodes.items(.main_token)[capture]);
        if (std.mem.eql(u8, name, "_")) return;
        const index = try emitter.append(source.index_type, self.irSpan(node), .{ .local_load = source.counter });
        const binding = self.bindings.getPtr(name).?;
        if (source.by_ref) {
            const unit = try self.ir.internType(.void);
            const reservation = try emitter.append(unit, self.irSpan(node), .{ .borrow_reserve = source.owner.?.slot.? });
            binding.borrow = try emitter.append(unit, self.irSpan(node), .{ .borrow_start = .{ .reservation = reservation, .index = index, .mutable = self.ir.getType(source.ty).?.array.mutable, .iteration = source.traversal_loan } });
        } else binding.value = switch (self.ir.getType(source.ty).?) {
            .array, .array_view => try emitter.append(source.element, self.irSpan(node), .{ .array_index = .{ .array = try emitter.value(source.node), .index = index } }),
            .string => try emitter.append(source.element, self.irSpan(node), .{ .string_decode = .{ .array = try emitter.value(source.node), .index = index } }),
            .range => index,
            else => unreachable,
        };
        if (!source.by_ref and binding.slot != null) {
            binding.slot = try emitter.append(source.element, self.irSpan(node), .{ .local_slot = binding.value.? });
            emitter.instructions.items[@backingInt(binding.slot.?)].iteration_binding = self.ir.getType(source.ty).? == .array;
            binding.value = null;
        }
    }

    fn rangeExpression(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const sources = ast.iterationSources(node);
        const bindings = ast.iterationBindings(node);
        const loop = ast.fullRange(node).?;
        if (sources.len == 1 and !(ast.nodes.items(.tag)[sources[0]] == .range and ast.nodes.items(.data)[sources[0]].rhs == 0))
            return self.singleRangeExpression(node, expected, depth);
        const unit = try self.ir.internType(.void);
        const boolean = try self.ir.internType(.boolean);
        const location_span = self.irSpan(node);
        const states = try self.module.allocator.alloc(ZipSource, sources.len);
        defer self.module.allocator.free(states);
        // Stable storage is required because reservations form a linked stack.
        const reservations = try self.module.allocator.alloc(Reservation, sources.len);
        defer self.module.allocator.free(reservations);
        const parent_reservation = self.reservation;
        defer self.reservation = parent_reservation;
        var driver: ?usize = null;
        for (sources, bindings, states, reservations, 0..) |source_node, binding_node, *state, *reservation, i| {
            const by_ref = ast.nodes.items(.tag)[binding_node] == .ref_of;
            const open = ast.nodes.items(.tag)[source_node] == .range and ast.nodes.items(.data)[source_node].rhs == 0;
            var owner: ?Binding = null;
            const ty = if (open) open_source: {
                if (by_ref) return self.fail(.unsupported_iteration, source_node, null);
                const start = ast.nodes.items(.data)[source_node].lhs;
                const element = (try self.iterationElement(source_node, depth + 1)) orelse {
                    if (try self.expression(start, null, depth + 1) == null) return null;
                    if (self.terminated) return if (expected) |want| want.ty else unit;
                    return self.fail(.literal_needs_type, start, null);
                };
                if (try self.expression(start, element, depth + 1) == null) return null;
                break :open_source try self.ir.internType(.{ .range = element.ty });
            } else bounded: {
                if (ast.nodes.items(.tag)[source_node] == .identifier) {
                    owner = try self.captureBinding(ast.tokenSlice(ast.nodes.items(.main_token)[source_node]), source_node);
                }
                if (by_ref) {
                    const binding = owner orelse return self.fail(.unsupported_iteration, source_node, null);
                    if (binding.borrowed or self.ir.getType(binding.known.ty).? != .array) return self.fail(.unsupported_iteration, source_node, null);
                    if (self.reservedOrigin(binding.name_span)) |origin| return self.fail(.borrow_conflict, source_node, origin);
                    if (self.mutationOrigin(binding)) |origin| return self.fail(.borrow_conflict, source_node, origin);
                    if (self.emitter) |emitter| try emitter.record(source_node, binding.known.ty, self.irSpan(source_node), .{ .local_load = binding.slot.? });
                    break :bounded binding.known.ty;
                }
                if (owner) |binding| {
                    if (!binding.borrowed and self.ir.getType(binding.known.ty).? == .array)
                        break :bounded (try self.projection(source_node, null, depth + 1)) orelse return null;
                }
                break :bounded (try self.expression(source_node, null, depth + 1)) orelse return null;
            };
            if (self.terminated) return if (expected) |want| want.ty else unit;
            if (by_ref) if (self.emitter) |emitter| {
                const snapshot = try emitter.append(ty, location_span, .{ .local_slot = try emitter.value(source_node) });
                emitter.instructions.items[@backingInt(snapshot)].traversal_snapshot = true;
                owner.?.slot = snapshot;
                try emitter.values.put(emitter.allocator, source_node, try emitter.append(ty, location_span, .{ .local_load = snapshot }));
            };
            const source = self.ir.getType(ty).?;
            const element = switch (source) {
                .array => |array| array.child,
                .array_view => |child| child,
                .range => |element| element,
                .string => try self.ir.internType(.rune),
                else => return self.fail(.unsupported_iteration, source_node, null),
            };
            state.* = .{ .node = source_node, .binding = binding_node, .ty = ty, .element = element, .index_type = if (source == .range) element else try self.ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } }), .open = open, .by_ref = by_ref, .owner = owner };
            // Equal cardinalities let an array provide a canonical monotone
            // driver without changing source evaluation or visible bindings.
            if (!open and (driver == null or (source == .array and self.ir.getType(states[driver.?].ty).? != .array))) driver = i;
            if (source == .array and owner != null) {
                const binding = owner.?;
                reservation.* = .{ .owner = if (binding.loan_owner) |loan| loan.owner else binding.name_span, .origin = location_span, .parent = self.reservation, .reads_allowed = !by_ref, .iteration = true };
                self.reservation = reservation;
                if (by_ref and loop.continuation == 0) if (self.emitter) |emitter| {
                    state.loan = try emitter.append(unit, location_span, .{ .borrow_reserve = binding.slot.? });
                };
            }
        }
        const driver_index = driver orelse return self.fail(.unsupported_iteration, node, null);
        if (self.emitter) |emitter| {
            for (states, 0..) |state, i| {
                if (state.open or i == driver_index) continue;
                const equal = try emitter.append(boolean, location_span, .{ .iteration_equal_length = .{ .lhs = try emitter.value(states[driver_index].node), .rhs = try emitter.value(state.node) } });
                try self.iterationAssertion(node, equal, "zip iteration length mismatch");
            }
            // Length checks precede every traversal loan, so all sources are
            // evaluated and validated before any whole-array capability exists.
            for (states) |*state| {
                const source = self.ir.getType(state.ty).?;
                if (source == .array) state.traversal_loan = try emitter.append(unit, location_span, .{ .array_loan = .{ .array = try emitter.value(state.node), .mutable = state.by_ref and source.array.mutable, .consuming = !state.by_ref } });
            }
            for (states, 0..) |*state, i| {
                const source = self.ir.getType(state.ty).?;
                const start = if (state.open)
                    try emitter.value(ast.nodes.items(.data)[state.node].lhs)
                else if (source == .range)
                    try emitter.append(state.index_type, location_span, .{ .range_start = try emitter.value(state.node) })
                else
                    try emitter.append(state.index_type, location_span, .{ .constant = try self.ir.internConstant(.{ .ty = state.index_type, .value = .{ .signed_integer = 0 } }) });
                state.counter = try emitter.append(state.index_type, location_span, .{ .local_slot = start });
                if (state.open and loop.continuation != 0) {
                    const no = try emitter.append(boolean, location_span, .{ .constant = try self.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = false } }) });
                    state.pending_overflow = try emitter.append(boolean, location_span, .{ .local_slot = no });
                }
                if (i == driver_index) {
                    state.end = try emitter.append(state.index_type, location_span, if (source == .range) .{ .range_end = try emitter.value(state.node) } else .{ .iteration_len = try emitter.value(state.node) });
                    if (source == .range) {
                        state.inclusive = try emitter.append(boolean, location_span, .{ .range_inclusive = try emitter.value(state.node) });
                        const no = try emitter.append(boolean, location_span, .{ .constant = try self.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = false } }) });
                        state.done = try emitter.append(boolean, location_span, .{ .local_slot = no });
                    }
                }
            }
        }
        const scope = self.locals.items.len;
        const parent_scope_start = self.scope_start;
        self.scope_start = scope;
        defer self.scope_start = parent_scope_start;
        defer self.restoreScope(scope);
        var context: LoopContext = .{
            .allows_value = loop.else_expr != 0,
            .result = if (loop.else_expr != 0) expected orelse (try self.probe(node, depth)) orelse try self.probeDefault(node, depth) else .{ .ty = unit },
        };
        const parent = self.loop_context;
        self.loop_context = &context;
        defer self.loop_context = parent;
        const condition_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
        // A condition use keeps each loan live across backedges, but not into
        // exhaustion or the merge (including zero-iteration traversals).
        if (self.emitter) |emitter| for (states) |state| {
            if (state.traversal_loan) |loan| _ = try emitter.append(unit, location_span, .{ .loan_use = loan });
        };
        // A terminal user continuation does not request another element. Keep
        // MAX intact and diagnose its pending successor only on the next test.
        if (self.emitter) |emitter| for (states) |state| {
            if (state.pending_overflow) |slot| {
                const pending = try emitter.append(boolean, location_span, .{ .local_load = slot });
                const safe = try emitter.append(boolean, location_span, .{ .unary = .{ .op = .bool_not, .operand = pending } });
                try self.iterationAssertion(node, safe, "open range iteration overflow");
            }
        };
        const condition: Ir.ValueId = if (self.emitter != null) try self.zipCondition(states[driver_index], node) else undefined;
        const body_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
        for (states) |state| {
            const capture = if (state.by_ref) ast.nodes.items(.data)[state.binding].rhs else state.binding;
            const token = ast.nodes.items(.main_token)[capture];
            const name = ast.tokenSlice(token);
            if (std.mem.startsWith(u8, name, "@\"")) return self.fail(.unsupported_name, capture, null);
            const discard = std.mem.eql(u8, name, "_");
            const related = self.conflict(name);
            if (!discard and (related != null or isPrimitive(name))) {
                try self.module.diagnostics.append(self.module.allocator, .{ .tag = if (related != null) .duplicate_name else .unsupported_shadowing, .span = self.module.tokenSpan(token), .related = related });
                return null;
            }
            var value: ?Ir.ValueId = null;
            var loan: ?Ir.ValueId = null;
            if (self.emitter) |emitter| {
                const index = try emitter.append(state.index_type, location_span, .{ .local_load = state.counter });
                if (state.by_ref) {
                    const reservation = if (loop.continuation != 0) try emitter.append(unit, location_span, .{ .borrow_reserve = state.owner.?.slot.? }) else state.loan.?;
                    loan = try emitter.append(unit, location_span, .{ .borrow_start = .{ .reservation = reservation, .index = index, .mutable = self.ir.getType(state.ty).?.array.mutable, .iteration = state.traversal_loan } });
                } else value = switch (self.ir.getType(state.ty).?) {
                    .array, .array_view => try emitter.append(state.element, location_span, .{ .array_index = .{ .array = try emitter.value(state.node), .index = index } }),
                    .string => try emitter.append(state.element, location_span, .{ .string_decode = .{ .array = try emitter.value(state.node), .index = index } }),
                    .range => index,
                    else => unreachable,
                };
            }
            var slot: ?Ir.ValueId = null;
            if (!discard and !state.by_ref and self.ir.getType(state.ty).? == .array) if (self.emitter) |emitter| {
                slot = try emitter.append(state.element, location_span, .{ .local_slot = value.? });
                emitter.instructions.items[@backingInt(slot.?)].iteration_binding = true;
                value = null;
            };
            if (!discard) try self.bindLocal(name, .{ .known = if (state.by_ref) try self.iterationReference(state.node, state.element) else .{ .ty = state.element }, .name_span = self.module.tokenSpan(token), .value = value, .slot = slot, .borrowed = state.by_ref, .borrow = loan, .loan_owner = if (state.by_ref) .{ .owner = state.owner.?.name_span, .origin = location_span } else null });
        }
        if (loop.else_expr != 0 and context.result == null) context.result = (try self.probeBreaks(loop.body, depth + 1)) orelse try self.probeBreaks(loop.continuation, depth + 1);
        if (try self.expression(loop.body, .{ .ty = unit }, depth + 1) == null) return null;
        self.terminated = false;
        var continuation_start: ?u32 = null;
        var continuation: ?Ir.ValueId = null;
        if (self.emitter) |emitter| {
            continuation_start = @intCast(emitter.instructions.items.len);
            if (loop.continuation != 0) for (states) |state| try self.continuationBinding(state, node);
            const primary = states[driver_index];
            if (primary.done) |slot| {
                const old = try emitter.append(primary.index_type, location_span, .{ .local_load = primary.counter });
                const at_end = try emitter.append(boolean, location_span, .{ .binary = .{ .op = .eq, .lhs = old, .rhs = primary.end } });
                const then_start: u32 = @intCast(emitter.instructions.items.len);
                const yes = try emitter.append(boolean, location_span, .{ .constant = try self.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } }) });
                const exhausted = try emitter.append(unit, location_span, .{ .local_store = .{ .slot = slot, .value = yes } });
                const else_start: u32 = @intCast(emitter.instructions.items.len);
                const increment = try self.zipIncrement(primary, node);
                continuation = try emitter.append(unit, location_span, .{ .branch = .{ .condition = at_end, .then_start = then_start, .else_start = else_start, .then_value = exhausted, .else_value = increment } });
            } else continuation = try self.zipIncrement(primary, node);
            // Advance followers only if another element will actually be used.
            // This also handles continue without overflowing an open MAX.. tail.
            const more = try self.zipCondition(primary, node);
            const then_start: u32 = @intCast(emitter.instructions.items.len);
            var increment: ?Ir.ValueId = null;
            for (states, 0..) |state, i| if (i != driver_index) {
                increment = try self.zipIncrement(state, node);
            };
            continuation = try emitter.append(unit, location_span, .{ .branch = .{ .condition = more, .then_start = then_start, .else_start = @intCast(emitter.instructions.items.len), .then_value = increment.?, .else_value = null } });
        }
        if (loop.continuation != 0) {
            if (try self.expression(loop.continuation, .{ .ty = unit }, depth + 1) == null) return null;
            if (self.emitter) |emitter| continuation = try emitter.value(loop.continuation);
            self.terminated = false;
        }
        self.restoreScope(scope);
        self.loop_context = parent;
        self.reservation = parent_reservation;
        const else_start: ?u32 = if (loop.else_expr != 0 and self.emitter != null) @intCast(self.emitter.?.instructions.items.len) else null;
        const exhaustion = if (loop.else_expr != 0) try self.expression(loop.else_expr, context.result, depth + 1) else unit;
        if (exhaustion == null) return null;
        const else_terminal = self.terminated;
        if (loop.else_expr != 0 and !else_terminal) {
            if (context.result == null) context.result = .{ .ty = exhaustion.? };
        }
        self.terminated = rangeLoopTerminates(loop.else_expr != 0 and else_terminal, context.has_break);
        const result = if (self.terminated) unit else if (context.result) |value| value.ty else unit;
        if (self.emitter) |emitter| {
            try emitter.record(node, result, location_span, .{ .loop = .{
                .condition_start = condition_start,
                .body_start = body_start,
                .continuation_start = continuation_start,
                .else_start = else_start,
                .else_value = if (loop.else_expr != 0) try emitter.value(loop.else_expr) else null,
                .returns = self.terminated,
                .condition = condition,
                .body = try emitter.value(loop.body),
                .continuation = continuation,
            } });
            if (self.terminated) self.terminal = try emitter.value(node);
        }
        return self.fit(result, expected, node);
    }

    fn singleRangeExpression(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const ast = &self.module.source.ast;
        const loop = ast.fullRange(node).?;
        const unit = try self.ir.internType(.void);
        const by_ref = ast.nodes.items(.tag)[loop.binding] == .ref_of;
        const source_type = if (by_ref) reference: {
            if (ast.nodes.items(.tag)[loop.source] != .identifier) return self.fail(.unsupported_iteration, loop.source, null);
            const binding = (try self.captureBinding(ast.tokenSlice(ast.nodes.items(.main_token)[loop.source]), loop.source)) orelse return self.fail(.unsupported_iteration, loop.source, null);
            if (binding.borrowed or self.ir.getType(binding.known.ty).? != .array) return self.fail(.unsupported_iteration, loop.source, null);
            if (self.reservedOrigin(binding.name_span)) |origin| return self.fail(.borrow_conflict, loop.source, origin);
            // A loan selects the live owner storage, never an ordinary array clone.
            if (self.emitter) |emitter| try emitter.record(loop.source, binding.known.ty, self.irSpan(loop.source), .{ .local_load = binding.slot.? });
            break :reference binding.known.ty;
        } else ordinary: {
            // The body reservation prevents mutation and conflicting loans of a
            // direct owner. Keep its rooted descriptor, not a recursive snapshot.
            // Computed sources and borrowed bindings retain ordinary evaluation.
            if (ast.nodes.items(.tag)[loop.source] == .identifier) {
                if (self.lookupBinding(ast.tokenSlice(ast.nodes.items(.main_token)[loop.source]))) |binding| {
                    if (!binding.borrowed and self.ir.getType(binding.known.ty).? == .array)
                        break :ordinary (try self.projection(loop.source, null, depth + 1)) orelse return null;
                }
            }
            break :ordinary (try self.expression(loop.source, null, depth + 1)) orelse return null;
        };
        if (self.terminated) return if (expected) |want| want.ty else unit;
        const source = self.ir.getType(source_type).?;
        if (source != .range and source != .array and source != .array_view and source != .string) return self.fail(.unsupported_iteration, loop.source, null);
        const sequence = source != .range;
        const index_type = if (sequence) try self.ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } }) else source.range;
        const element_type = switch (source) {
            .array => |ty| ty.child,
            .array_view => |child| child,
            .string => try self.ir.internType(.rune),
            .range => |ty| ty,
            else => unreachable,
        };
        const known: ?Known = .{ .ty = element_type };
        var owner: ?Binding = if (ast.nodes.items(.tag)[loop.source] == .identifier) self.ownBinding(ast.tokenSlice(ast.nodes.items(.main_token)[loop.source])) else null;
        if (by_ref and (source != .array or owner == null or owner.?.borrowed)) return self.fail(.unsupported_iteration, loop.source, null);
        if (by_ref) {
            if (self.mutationOrigin(owner.?)) |origin| return self.fail(.borrow_conflict, loop.source, origin);
            if (self.emitter) |emitter| {
                // Element borrows follow the evaluated object, not a captured
                // binding which a callback may safely rebind during traversal.
                const snapshot = try emitter.append(source_type, self.irSpan(node), .{ .local_slot = try emitter.value(loop.source) });
                emitter.instructions.items[@backingInt(snapshot)].traversal_snapshot = true;
                owner.?.slot = snapshot;
                try emitter.values.put(emitter.allocator, loop.source, try emitter.append(source_type, self.irSpan(node), .{ .local_load = snapshot }));
            }
        }
        var iteration_reservation: Reservation = .{ .owner = if (owner) |binding| if (binding.loan_owner) |loan| loan.owner else binding.name_span else self.irSpan(node), .origin = self.irSpan(node), .parent = self.reservation, .reads_allowed = !by_ref, .iteration = true };
        const parent_reservation = self.reservation;
        defer self.reservation = parent_reservation;
        var traversal_loan: ?Ir.ValueId = null;
        if (source == .array) if (self.emitter) |emitter| {
            traversal_loan = try emitter.append(unit, self.irSpan(node), .{ .array_loan = .{ .array = try emitter.value(loop.source), .mutable = by_ref and source.array.mutable, .consuming = !by_ref } });
        };
        var loan: ?Ir.ValueId = null;
        if (by_ref and loop.continuation == 0) if (self.emitter) |emitter| {
            loan = try emitter.append(unit, self.irSpan(node), .{ .borrow_reserve = owner.?.slot.? });
        };
        var start_value: Ir.ValueId = undefined;
        var end_value: Ir.ValueId = undefined;
        var inclusive: Ir.ValueId = undefined;
        if (self.emitter) |emitter| {
            const value = try emitter.value(loop.source);
            if (sequence) {
                start_value = try emitter.append(index_type, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = index_type, .value = .{ .signed_integer = 0 } }) });
                end_value = try emitter.append(index_type, self.irSpan(node), .{ .iteration_len = value });
                inclusive = try emitter.append(try self.ir.internType(.boolean), self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = try self.ir.internType(.boolean), .value = .{ .boolean = false } }) });
            } else {
                start_value = try emitter.append(index_type, self.irSpan(node), .{ .range_start = value });
                end_value = try emitter.append(index_type, self.irSpan(node), .{ .range_end = value });
                inclusive = try emitter.append(try self.ir.internType(.boolean), self.irSpan(node), .{ .range_inclusive = value });
            }
        }
        const capture = if (by_ref) ast.nodes.items(.data)[loop.binding].rhs else loop.binding;
        const binding_token = ast.nodes.items(.main_token)[capture];
        const name = ast.tokenSlice(binding_token);
        const discard = std.mem.eql(u8, name, "_");
        if (std.mem.startsWith(u8, name, "@\"")) return self.fail(.unsupported_name, node, null);
        const related: ?Module.Span = null;
        if (!discard and isPrimitive(name)) {
            try self.module.diagnostics.append(self.module.allocator, .{ .tag = .unsupported_shadowing, .span = self.module.tokenSpan(binding_token), .related = related });
            return null;
        }
        const scope = self.locals.items.len;
        const parent_scope_start = self.scope_start;
        self.scope_start = scope;
        defer self.scope_start = parent_scope_start;
        defer self.restoreScope(scope);
        var context: LoopContext = .{
            .allows_value = loop.else_expr != 0,
            .result = if (loop.else_expr != 0) expected orelse (try self.probe(node, depth)) orelse try self.probeDefault(node, depth) else .{ .ty = unit },
        };
        const parent = self.loop_context;
        self.loop_context = &context;
        defer self.loop_context = parent;
        var counter: Ir.ValueId = undefined;
        var condition: Ir.ValueId = undefined;
        var current: ?Ir.ValueId = null;
        var condition_start: u32 = 0;
        var done: ?Ir.ValueId = null;
        const boolean = try self.ir.internType(.boolean);
        if (self.emitter) |emitter| {
            counter = try emitter.append(index_type, self.irSpan(node), .{ .local_slot = start_value });
            if (!sequence) {
                const initial = try emitter.append(boolean, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = false } }) });
                done = try emitter.append(boolean, self.irSpan(node), .{ .local_slot = initial });
            }
            condition_start = @intCast(emitter.instructions.items.len);
            if (traversal_loan) |id| _ = try emitter.append(unit, self.irSpan(node), .{ .loan_use = id });
            const active = if (done) |slot| active: {
                const loaded = try emitter.append(boolean, self.irSpan(node), .{ .local_load = slot });
                break :active try emitter.append(boolean, self.irSpan(node), .{ .unary = .{ .op = .bool_not, .operand = loaded } });
            } else null;
            const rhs_start: u32 = @intCast(emitter.instructions.items.len);
            const loaded = try emitter.append(index_type, self.irSpan(node), .{ .local_load = counter });
            const less = try emitter.append(boolean, self.irSpan(node), .{ .binary = .{ .op = .lt, .lhs = loaded, .rhs = end_value } });
            condition = less;
            if (!sequence) {
                const equal = try emitter.append(boolean, self.irSpan(node), .{ .binary = .{ .op = .eq, .lhs = loaded, .rhs = end_value } });
                const equal_inclusive = try emitter.append(boolean, self.irSpan(node), .{ .branch = .{ .condition = equal, .then_start = @intCast(emitter.instructions.items.len), .else_start = @intCast(emitter.instructions.items.len), .then_value = inclusive, .else_value = equal } });
                condition = try emitter.append(boolean, self.irSpan(node), .{ .branch = .{ .condition = less, .then_start = @intCast(emitter.instructions.items.len), .else_start = @intCast(emitter.instructions.items.len), .then_value = less, .else_value = equal_inclusive } });
            }
            if (active) |lhs| condition = try emitter.append(boolean, self.irSpan(node), .{ .short_circuit = .{ .kind = .@"and", .lhs = lhs, .rhs_start = rhs_start, .rhs = condition } });
        }
        const body_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
        var element_loan: ?Ir.ValueId = null;
        if (self.emitter) |emitter| {
            const index = try emitter.append(index_type, self.irSpan(node), .{ .local_load = counter });
            if (by_ref) {
                const reservation = if (loop.continuation != 0) try emitter.append(unit, self.irSpan(node), .{ .borrow_reserve = owner.?.slot.? }) else loan.?;
                element_loan = try emitter.append(unit, self.irSpan(node), .{ .borrow_start = .{ .reservation = reservation, .index = index, .mutable = source.array.mutable, .iteration = traversal_loan } });
            } else current = if (source == .array or source == .array_view)
                try emitter.append(element_type, self.irSpan(node), .{ .array_index = .{ .array = try emitter.value(loop.source), .index = index } })
            else if (source == .string)
                try emitter.append(element_type, self.irSpan(node), .{ .string_decode = .{ .array = try emitter.value(loop.source), .index = index } })
            else
                index;
        }
        var element_slot: ?Ir.ValueId = null;
        if (!discard and !by_ref and source == .array) if (self.emitter) |emitter| {
            element_slot = try emitter.append(element_type, self.irSpan(node), .{ .local_slot = current.? });
            emitter.instructions.items[@backingInt(element_slot.?)].iteration_binding = true;
            current = null;
        };
        if (!discard) try self.bindLocal(name, .{ .known = if (by_ref) .{ .ty = try self.ir.internType(.{ .reference = .{ .child = element_type, .mutable = source.array.mutable } }) } else known.?, .name_span = self.module.tokenSpan(binding_token), .value = current, .slot = element_slot, .borrowed = by_ref, .borrow = element_loan, .loan_owner = if (by_ref) .{ .owner = owner.?.name_span, .origin = self.irSpan(node) } else null });
        if (source == .array and owner != null) self.reservation = &iteration_reservation;
        if (loop.else_expr != 0 and context.result == null) context.result = (try self.probeBreaks(loop.body, depth + 1)) orelse try self.probeBreaks(loop.continuation, depth + 1);
        if (try self.expression(loop.body, .{ .ty = unit }, depth + 1) == null) return null;
        self.terminated = false;
        var continuation_start: ?u32 = null;
        var continuation: ?Ir.ValueId = null;
        if (self.emitter) |emitter| {
            continuation_start = @intCast(emitter.instructions.items.len);
            if (loop.continuation != 0) try self.continuationBinding(.{ .node = loop.source, .binding = loop.binding, .ty = source_type, .element = element_type, .index_type = index_type, .open = false, .by_ref = by_ref, .owner = owner, .counter = counter, .loan = loan, .traversal_loan = traversal_loan }, node);
            const old = try emitter.append(index_type, self.irSpan(node), .{ .local_load = counter });
            var at_end: ?Ir.ValueId = null;
            var then_start: u32 = 0;
            var exhausted: ?Ir.ValueId = null;
            if (done) |slot| {
                at_end = try emitter.append(boolean, self.irSpan(node), .{ .binary = .{ .op = .eq, .lhs = old, .rhs = end_value } });
                then_start = @intCast(emitter.instructions.items.len);
                const yes = try emitter.append(boolean, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } }) });
                exhausted = try emitter.append(unit, self.irSpan(node), .{ .local_store = .{ .slot = slot, .value = yes } });
            }
            const increment_start: u32 = @intCast(emitter.instructions.items.len);
            const one = try emitter.append(index_type, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = index_type, .value = if (self.ir.getType(index_type).?.integer.signedness == .signed) .{ .signed_integer = 1 } else .{ .unsigned_integer = 1 } }) });
            // Only current < end <= MAX reaches the increment. Endpoint completion
            // sets done instead of a source break, preserving exhaustion routing.
            const next = if (source == .string)
                try emitter.append(index_type, self.irSpan(node), .{ .string_next = .{ .array = try emitter.value(loop.source), .index = old } })
            else
                try emitter.append(index_type, self.irSpan(node), .{ .binary = .{ .op = .add, .lhs = old, .rhs = one } });
            continuation = try emitter.append(unit, self.irSpan(node), .{ .local_store = .{ .slot = counter, .value = next } });
            if (at_end) |test_value| continuation = try emitter.append(unit, self.irSpan(node), .{ .branch = .{
                .condition = test_value,
                .then_start = then_start,
                .else_start = increment_start,
                .then_value = exhausted.?,
                .else_value = continuation,
            } });
        }
        if (loop.continuation != 0) {
            if (try self.expression(loop.continuation, .{ .ty = unit }, depth + 1) == null) return null;
            if (self.emitter) |emitter| continuation = try emitter.value(loop.continuation);
            self.terminated = false;
        }
        self.restoreScope(scope);
        self.loop_context = parent;
        self.reservation = parent_reservation;
        const else_start: ?u32 = if (loop.else_expr != 0 and self.emitter != null) @intCast(self.emitter.?.instructions.items.len) else null;
        const exhaustion = if (loop.else_expr != 0) try self.expression(loop.else_expr, context.result, depth + 1) else unit;
        if (exhaustion == null) return null;
        const else_terminal = self.terminated;
        if (loop.else_expr != 0 and !else_terminal) {
            if (context.result == null) context.result = .{ .ty = exhaustion.? };
        }
        self.terminated = rangeLoopTerminates(loop.else_expr != 0 and else_terminal, context.has_break);
        const result = if (self.terminated) unit else if (context.result) |value| value.ty else unit;
        if (self.emitter) |emitter| {
            try emitter.record(node, result, self.irSpan(node), .{ .loop = .{
                .condition_start = condition_start,
                .body_start = body_start,
                .continuation_start = continuation_start,
                .else_start = else_start,
                .else_value = if (loop.else_expr != 0) try emitter.value(loop.else_expr) else null,
                .returns = self.terminated,
                .condition = condition,
                .body = try emitter.value(loop.body),
                .continuation = continuation,
            } });
            if (self.terminated) self.terminal = try emitter.value(node);
        }
        return self.fit(result, expected, node);
    }

    fn expression(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        const parent_reservation = self.reservation;
        defer self.reservation = parent_reservation;
        const parent_region = self.region;
        switch (self.module.source.ast.nodes.items(.tag)[node]) {
            .block, .block_two, .block_newline, .block_two_newline, .@"if", .if_else, .match, .loop_range, .loop_condition, .loop_cont, .loop_else, .bool_and, .bool_or => self.region = node,
            else => {},
        }
        defer self.region = parent_region;
        var source_expected = expected;
        var readonly_result: ?Ir.TypeId = null;
        var view_result: ?Ir.TypeId = null;
        if (expected) |want| {
            const target = self.ir.getType(want.ty).?;
            const contextual = switch (self.module.source.ast.nodes.items(.tag)[node]) {
                .block, .block_two, .block_newline, .block_two_newline, .@"if", .if_else, .match, .loop_range, .loop_condition, .loop_cont, .loop_else => true,
                else => false,
            };
            const fresh = switch (self.module.source.ast.nodes.items(.tag)[node]) {
                .array_init, .array_init_comma, .array_init_two, .array_init_two_comma, .add => true,
                .call, .call_one => self.isClone(self.module.source.ast.fullCall(node).?.ast.fn_expr),
                else => false,
            };
            if (target == .array_view and !contextual) {
                if (try self.probe(node, depth + 1)) |known| {
                    const source = self.ir.getType(known.ty).?;
                    if (source == .array and source.array.child == target.array_view) {
                        source_expected = .{ .ty = known.ty, .annotation = want.annotation };
                        view_result = want.ty;
                    }
                } else if (fresh) {
                    source_expected = .{ .ty = try self.ir.internType(.{ .array = .{ .child = target.array_view } }), .annotation = want.annotation };
                    view_result = want.ty;
                }
            }
            if (target == .array and !target.array.mutable and !contextual and !fresh) {
                if (try self.probe(node, depth + 1)) |known| {
                    const source = self.ir.getType(known.ty).?;
                    if (source == .array and source.array.mutable and source.array.child == target.array.child) {
                        source_expected = .{ .ty = known.ty, .annotation = want.annotation };
                        readonly_result = want.ty;
                    }
                }
            }
        }
        const ty = if (self.terminated)
            (if (expected) |want| want.ty else try self.ir.internType(.void))
        else
            (try self.expressionInner(node, source_expected, depth)) orelse return null;
        if (self.emitter) |emitter| {
            if (self.terminated) {
                try emitter.values.put(emitter.allocator, node, self.terminal.?);
            } else {
                if (!try self.emitNode(node, ty)) return null;
                if (view_result) |result| {
                    const value = try emitter.append(result, self.irSpan(node), .{ .array_view_slice = .{ .base = try emitter.value(node), .start = null, .end = null } });
                    try emitter.values.put(emitter.allocator, node, value);
                }
                if (readonly_result) |result| {
                    const value = try emitter.append(result, self.irSpan(node), .{ .array_readonly = try emitter.value(node) });
                    try emitter.values.put(emitter.allocator, node, value);
                }
            }
        }
        return if (!self.terminated) view_result orelse readonly_result orelse ty else ty;
    }

    fn expressionInner(self: *Context, node: Ast.Node.Index, expected: ?Known, depth: usize) Error!?Ir.TypeId {
        if (depth >= max_recursive_depth) return self.fail(.body_nesting_limit, node, null);
        const ast_early = &self.module.source.ast;
        const tag_early = ast_early.nodes.items(.tag)[node];
        const base_early = ast_early.nodes.items(.data)[node].lhs;
        if ((tag_early == .array_access or tag_early == .slice or tag_early == .container_decl_arg) and
            (ast_early.nodes.items(.tag)[base_early] == .enum_literal or try self.qualifiedUnion(base_early) != null))
            return self.unionInit(node, expected, depth);
        if ((tag_early == .array_access or tag_early == .slice) and ast_early.hasTrailingComma(node))
            return self.fail(.unsupported_body_expression, node, null);
        // Explicit record constructors already carry their type. Resolve it once,
        // rather than probing and then retrying a failed concrete specialization.
        if (tag_early == .struct_init) return self.recordInit(node, expected, depth);
        if (tag_early == .container_decl_arg) return self.fail(.invalid_union_constructor, node, null);
        if (tag_early == .function_expr) return self.functionExpression(node, expected, depth);
        if (tag_early == .identifier or tag_early == .field_access) {
            if (try self.genericTarget(node)) |ref| return self.genericValue(node, ref, expected);
        }
        const hint = expected orelse (try self.probe(node, depth)) orelse try self.probeDefault(node, depth);
        if (hint) |known| {
            switch (try Literal.check(self.module, self.ir, node, known.ty, known.annotation)) {
                .constant => |constant| {
                    if (self.emitter) |emitter| try emitter.record(node, known.ty, self.irSpan(node), .{ .constant = constant });
                    return known.ty;
                },
                .failed => return null,
                .not_literal => {},
            }
        }
        const ast = &self.module.source.ast;
        const data = ast.nodes.items(.data)[node];
        switch (ast.nodes.items(.tag)[node]) {
            .ref_of => return self.fail(.unsupported_borrow, node, null),
            .deref => {
                const binding = (try self.dereferenceBinding(node)) orelse return null;
                return self.fit(binding.known.ty, expected, node);
            },
            .enum_literal => return self.fail(.enum_needs_type, node, null),
            .unwrap => return self.propagate(node, expected, depth),
            .match => return self.matchExpression(node, expected, hint, depth),
            .function_pipe => {
                if (try self.genericTarget(data.rhs)) |ref| {
                    const args = [_]Ast.Node.Index{data.lhs};
                    const call: Ast.full.Call = .{ .ast = .{ .fn_expr = data.rhs, .args = &args, .lparen = ast.nodes.items(.main_token)[node] } };
                    return self.genericCall(node, call, ref, expected, depth);
                }
                if (try self.inferredClosureTarget(data.rhs)) |ref| {
                    const args = [_]Ast.Node.Index{data.lhs};
                    const call: Ast.full.Call = .{ .ast = .{ .fn_expr = data.rhs, .args = &args, .lparen = ast.nodes.items(.main_token)[node] } };
                    return self.inferredClosureCall(node, call, ref, expected, depth);
                }
                const unit = try self.ir.internType(.void);
                if (self.printing(data.rhs) != null) {
                    const arg = (try self.printExpression(data.lhs, depth + 1)) orelse return null;
                    if (!self.terminated and !try self.convertPrintable(data.lhs, arg)) return null;
                    return self.fit(unit, expected, node);
                }
                // Exactly rhs(lhs): evaluate the callee before the sole argument.
                const callee = (try self.expression(data.rhs, null, depth + 1)) orelse return null;
                if (self.terminated) return if (expected) |want| want.ty else unit;
                const ty = self.ir.getType(callee).?;
                if (ty != .function) return self.fail(.not_callable, data.rhs, null);
                if (ty.function.params.len != 1) return self.fail(.argument_count_mismatch, node, null);
                if (try self.callArgument(data.lhs, .{ .ty = ty.function.params[0] }, depth + 1) == null) return null;
                return self.finishCall(node, data.rhs, ty.function.result, expected);
            },
            .array_init, .array_init_comma, .array_init_two, .array_init_two_comma => {
                const want = hint orelse {
                    var buffer: [2]Ast.Node.Index = undefined;
                    for (self.arrayElements(node, &buffer)) |element| {
                        if (ast.nodes.items(.tag)[element] == .ref_of) return self.fail(.unsupported_borrow, element, null);
                        if (try self.probe(element, depth + 1)) |known| {
                            if (self.ir.getType(known.ty).? == .reference or self.ir.getType(known.ty).? == .array_view) return self.fail(.unsupported_borrow, element, null);
                        }
                    }
                    return self.fail(.array_literal_needs_type, node, null);
                };
                const array = self.ir.getType(want.ty).?;
                if (array != .array) return self.fail(.expression_type_mismatch, node, want.annotation);
                var buffer: [2]Ast.Node.Index = undefined;
                for (self.arrayElements(node, &buffer)) |element| {
                    if (try self.expression(element, .{ .ty = array.array.child }, depth + 1) == null) return null;
                }
                return want.ty;
            },
            .array_access, .field_access => {
                if (try self.staticMethod(node)) |id| {
                    if (self.getDeclaration(id).is_generic_function) return self.fail(.generic_function_context, node, self.getDeclaration(id).name_span);
                    const known = (try self.globalType(id)) orelse return self.fail(.unresolved_value_type, node, null);
                    return self.fit(known.ty, expected, node);
                }
                const previous_base = self.borrow_base;
                self.borrow_base = if (ast.nodes.items(.tag)[node] == .field_access) data.lhs else null;
                const project = ast.nodes.items(.tag)[node] == .field_access or self.inertIndex(data.rhs);
                const base = (if (ast.nodes.items(.tag)[node] == .field_access) try self.fieldProjection(data.lhs, depth + 1) else if (project) try self.projection(data.lhs, null, depth + 1) else try self.expression(data.lhs, null, depth + 1)) orelse {
                    self.borrow_base = previous_base;
                    return null;
                };
                self.borrow_base = previous_base;
                if (self.terminated) return if (expected) |want| want.ty else base;
                const array = self.ir.getType(base).?;
                if (ast.nodes.items(.tag)[node] == .field_access and Module.numericField(ast.tokenSlice(data.rhs)) and self.fieldIndex(base, ast.tokenSlice(data.rhs)) == null)
                    return self.fail(.unknown_field, node, null);
                if (array == .record and ast.nodes.items(.tag)[node] == .field_access) {
                    if (array.record.tagged) return self.fail(.unsupported_body_expression, node, null);
                    const index = self.fieldIndex(base, ast.tokenSlice(data.rhs)) orelse return self.fail(.unknown_field, node, null);
                    return self.fit(array.record.fields[index].ty, expected, node);
                }
                if (array != .array and array != .array_view and array != .string) return self.fail(.unsupported_body_expression, node, null);
                if (ast.nodes.items(.tag)[node] == .field_access) return self.fail(.unknown_field, node, null);
                const index = try self.ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } });
                if (try self.expression(data.rhs, .{ .ty = index }, depth + 1) == null) return null;
                const element = if (array == .string) try self.ir.internType(.rune) else if (array == .array_view) array.array_view else array.array.child;
                if (self.terminated) return if (expected) |want| want.ty else element;
                return self.fit(element, expected, node);
            },
            .identifier, .container_field => {
                const name = self.module.sourceSlice(self.span(node)).?;
                if (try self.captureBinding(name, node)) |binding| {
                    if (binding.borrowed) return self.fail(.unsupported_borrow, node, binding.name_span);
                    if (self.reservedOrigin(binding.name_span)) |origin| return self.fail(.borrow_conflict, node, origin);

                    return self.fit(binding.known.ty, expected, node);
                }
                if (self.valueDeclaration(name)) |id| {
                    const declaration = self.getDeclaration(id);
                    if (isPrimitive(name)) return self.fail(.unsupported_shadowing, node, declaration.name_span);
                    if (declaration.is_generic_function) return self.fail(.generic_function_context, node, declaration.name_span);
                    if (declaration.is_type_alias) return self.fail(.not_a_value, node, declaration.name_span);
                    const known = (try self.globalType(id)) orelse return self.fail(.unresolved_value_type, node, declaration.name_span);
                    return self.fit(known.ty, expected, node);
                }
                if (std.mem.startsWith(u8, name, "@\"")) return self.fail(.unsupported_name, node, null);
                return self.fail(if (isPrimitive(name)) .unsupported_body_expression else .unknown_name, node, null);
            },
            .@"break", .@"continue" => {
                const is_break = ast.nodes.items(.tag)[node] == .@"break";
                if (data.lhs != 0) return self.fail(.unsupported_loop_control, node, null);
                const loop = self.loop_context orelse return self.fail(.loop_control_outside_loop, node, null);
                const unit = try self.ir.internType(.void);
                if (is_break) {
                    if (data.rhs != 0) {
                        if (!loop.allows_value) return self.fail(.conditional_value_break, node, null);
                        const ty = (try self.expression(data.rhs, loop.result, depth + 1)) orelse return null;
                        if (self.terminated) return if (expected) |want| want.ty else unit;
                        if (loop.result == null) loop.result = .{ .ty = ty };
                        loop.valued_break = self.ir.getType(ty).? != .void or loop.valued_break;
                    } else {
                        if (loop.result) |want| {
                            if (want.ty != unit) return self.fail(.expression_type_mismatch, node, want.annotation);
                        } else loop.result = .{ .ty = unit };
                    }
                    loop.has_break = true;
                }
                if (self.emitter) |emitter| {
                    try emitter.record(node, unit, self.irSpan(node), if (is_break) .{ .loop_break = if (data.rhs != 0) try emitter.value(data.rhs) else null } else .loop_continue);
                    self.terminal = try emitter.value(node);
                }
                self.terminated = true;
                return if (expected) |want| want.ty else unit;
            },
            .slice => {
                const bounds = ast.slice(node).ast;
                const base_hint: ?Known = if (expected) |want| switch (self.ir.getType(want.ty).?) {
                    .array, .string => expected,
                    .array_view => |child| .{ .ty = try self.ir.internType(.{ .array = .{ .child = child } }), .annotation = want.annotation },
                    else => null,
                } else null;
                const base = (try self.expression(bounds.sliced, if (try self.probe(bounds.sliced, depth + 1) == null) base_hint else null, depth + 1)) orelse return null;
                if (self.terminated) return if (expected) |want| want.ty else base;
                switch (self.ir.getType(base).?) {
                    .array, .array_view, .string => {},
                    else => return self.fail(.string_slice_requires_string, bounds.sliced, null),
                }
                const index = try self.ir.internType(.{ .integer = .{ .signedness = .signed, .bits = Ir.native_pointer_bits } });
                for ([_]Ast.Node.Index{ bounds.start, bounds.end }) |bound| {
                    if (bound == 0) continue;
                    if (try self.expression(bound, .{ .ty = index }, depth + 1) == null) return null;
                    if (self.terminated) return if (expected) |want| want.ty else base;
                }
                const source = self.ir.getType(base).?;
                const result = if (source == .array) try self.ir.internType(.{ .array_view = source.array.child }) else base;
                return self.fit(result, expected, node);
            },
            .range => return self.rangeValue(node, expected, depth),
            .loop_range => return self.rangeExpression(node, expected, depth),
            .loop_condition, .loop_cont, .loop_else => {
                const loop = ast.fullLoop(node).?;
                const unit = try self.ir.internType(.void);
                const boolean = try self.ir.internType(.boolean);
                var context: LoopContext = .{ .allows_value = loop.condition == 0 or loop.else_expr != 0, .result = if (loop.condition == 0 or loop.else_expr != 0) hint else .{ .ty = unit } };
                const parent = self.loop_context;
                self.loop_context = &context;
                defer self.loop_context = parent;
                const condition_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
                const condition = if (loop.condition != 0) try self.expression(loop.condition, .{ .ty = boolean }, depth + 1) else boolean;
                // A terminal condition never reaches the body or exhaustion.
                // Its owned breaks can still complete this loop; continues only
                // restart the condition. Snapshot before checking other regions.
                const condition_terminal = self.terminated and !context.has_break;
                const condition_value: ?Ir.ValueId = if (self.emitter) |emitter|
                    if (condition == null) null else if (loop.condition != 0) try emitter.value(loop.condition) else try emitter.append(boolean, self.irSpan(node), .{
                        .constant = try self.ir.internConstant(.{ .ty = boolean, .value = .{ .boolean = true } }),
                    })
                else
                    null;
                self.terminated = false;
                const body_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
                const body = try self.expression(loop.body, .{ .ty = unit }, depth + 1);
                self.terminated = false;
                const continuation_start: ?u32 = if (loop.continuation != 0 and self.emitter != null) @intCast(self.emitter.?.instructions.items.len) else null;
                const continuation = if (loop.continuation != 0) try self.expression(loop.continuation, .{ .ty = unit }, depth + 1) else unit;
                self.terminated = false;
                if (condition == null or body == null or continuation == null) return null;
                // Exhaustion is a sibling value region, but not part of this
                // loop's break/continue scope. Its controls belong to the parent.
                self.loop_context = parent;
                const else_start: ?u32 = if (loop.else_expr != 0 and self.emitter != null) @intCast(self.emitter.?.instructions.items.len) else null;
                const exhaustion = if (loop.else_expr != 0) try self.expression(loop.else_expr, context.result, depth + 1) else unit;
                if (exhaustion == null) return null;
                const else_terminal = self.terminated;
                if (loop.else_expr != 0 and !else_terminal) {
                    if (context.result == null) context.result = .{ .ty = exhaustion.? };
                }
                self.terminated = loopTerminates(condition_terminal, loop.condition == 0, loop.else_expr != 0 and else_terminal, context.has_break);
                const result = if (self.terminated) unit else if (context.result) |known| known.ty else unit;
                if (loop.else_expr == 0 and result != unit and !context.valued_break) return self.fail(.loop_missing_value_break, node, null);
                if (self.emitter) |emitter| try emitter.record(node, result, self.irSpan(node), .{ .loop = .{
                    .unconditional = loop.condition == 0,
                    .condition_start = condition_start,
                    .body_start = body_start,
                    .continuation_start = continuation_start,
                    .else_start = else_start,
                    .else_value = if (loop.else_expr != 0) try emitter.value(loop.else_expr) else null,
                    .returns = self.terminated,
                    .condition = condition_value.?,
                    .body = try emitter.value(loop.body),
                    .continuation = if (loop.continuation != 0) try emitter.value(loop.continuation) else null,
                } });
                if (self.terminated) if (self.emitter) |emitter| {
                    self.terminal = try emitter.value(node);
                };
                return self.fit(result, expected, node);
            },
            .@"return" => {
                if (data.rhs != 0) {
                    if (try self.expression(data.rhs, self.return_type, depth + 1) == null) return null;
                    if (self.terminated) return self.return_type.ty;
                } else if (self.ir.getType(self.return_type.ty).? != .void) {
                    return self.fail(.expression_type_mismatch, node, self.return_type.annotation);
                }
                const unit = try self.ir.internType(.void);
                if (self.emitter) |emitter| {
                    try emitter.record(node, unit, self.irSpan(node), .{ .return_value = if (data.rhs != 0) try emitter.value(data.rhs) else null });
                    self.terminal = try emitter.value(node);
                }
                self.terminated = true;
                return if (expected) |want| want.ty else unit;
            },
            .assign, .assign_add, .assign_sub, .assign_mul, .assign_div, .assign_mod => {
                if (ast.nodes.items(.tag)[data.lhs] == .field_access and try self.staticMethod(data.lhs) == null) return self.fieldAssignment(node, expected, depth);
                if (ast.nodes.items(.tag)[data.lhs] == .array_access) return self.elementAssignment(node, expected, depth);
                const dereferenced = ast.nodes.items(.tag)[data.lhs] == .deref;
                if (!dereferenced and ast.nodes.items(.tag)[data.lhs] != .identifier and ast.nodes.items(.tag)[data.lhs] != .field_access) return self.fail(.unsupported_assignment_target, data.lhs, null);
                const name = self.module.sourceSlice(self.span(data.lhs)).?;
                const binding = (try self.storageBinding(data.lhs)) orelse {
                    if (self.module.lookup(name)) |id| return self.fail(.immutable_assignment, data.lhs, self.module.getDeclaration(id).?.name_span);
                    return self.fail(.unknown_name, data.lhs, null);
                };
                if (binding.borrowed and !dereferenced) {
                    if (!binding.mutable) return self.fail(.immutable_assignment, data.lhs, binding.name_span);
                    if (!isReferenceRebind(ast, node)) return self.fail(.unsupported_borrow, node, binding.name_span);
                    if (!try self.borrowNamed(data.rhs, binding.known.ty, binding.mutable, name, binding.name_span, depth)) return null;
                    const unit = try self.ir.internType(.void);
                    if (!self.terminated) if (self.emitter) |emitter| try emitter.record(node, unit, self.irSpan(node), .{ .constant = try self.ir.internConstant(.{ .ty = unit, .value = .void }) });
                    return self.fit(unit, expected, node);
                }
                if (self.mutationOrigin(binding)) |origin| return self.fail(.borrow_conflict, data.lhs, origin);

                const reservation: Reservation = .{ .owner = if (binding.loan_owner) |loan| loan.owner else binding.name_span, .origin = if (binding.loan_owner) |loan| loan.origin else self.irSpan(node), .parent = self.reservation };
                const parent = self.reservation;
                if (binding.borrowed) self.reservation = try self.borrowReservations(binding, &reservation);
                defer self.reservation = parent;
                const tag = ast.nodes.items(.tag)[node];
                const compound = tag != .assign;
                const ty = self.ir.getType(binding.known.ty).?;
                const array_append = tag == .assign_add and ty == .array;
                if (array_append) {
                    if (!ty.array.mutable) return self.fail(.immutable_assignment, data.lhs, binding.name_span);
                } else if (!binding.mutable) return self.fail(.immutable_assignment, data.lhs, binding.name_span);
                const string_concat = tag == .assign_add and ty == .string;
                const nominal_compound = compound and (ty == .record or ty == .enumeration);
                const right = if (compound) try self.operatorRight(node, .{ .ty = binding.known.ty }, data.rhs, true, depth) else Known{ .ty = binding.known.ty };
                const mixed_compound = compound and (nominal_compound or self.ir.getType(right.ty).? == .record or self.ir.getType(right.ty).? == .enumeration);
                const hook = if (mixed_compound) (try self.compoundOperator(node, binding.known.ty, right.ty)) orelse return null else null;
                if (compound and !mixed_compound and !array_append and !string_concat and ty != .integer and !(ty == .float and tag != .assign_mod)) return self.fail(.operator_not_supported, node, binding.known.annotation);
                // Capture the old value before RHS effects, just as for binary
                // arithmetic. A returning RHS never performs the final store.
                if (compound and try self.expression(data.lhs, binding.known, depth + 1) == null) return null;
                const rhs = if (array_append and hook == null)
                    try self.arrayOperand(data.rhs, binding.known, true, depth + 1)
                else
                    try self.expression(data.rhs, if (mixed_compound) right else binding.known, depth + 1);
                if (rhs == null) return null;
                const unit = try self.ir.internType(.void);
                if (!self.terminated) {
                    if (self.emitter) |emitter| {
                        var value = try emitter.value(data.rhs);
                        if (array_append and hook == null) {
                            try emitter.record(node, unit, self.irSpan(node), .{ .array_extend = .{ .array = try emitter.value(data.lhs), .rhs = value } });
                            return self.fit(unit, expected, node);
                        } else if (hook) |selected| {
                            value = (try self.emitOperator(node, selected, try emitter.value(data.lhs), value)) orelse return null;
                        } else if (compound) value = try emitter.append(binding.known.ty, self.irSpan(node), .{ .binary = .{
                            .op = switch (tag) {
                                .assign_add => .add,
                                .assign_sub => .sub,
                                .assign_mul => .mul,
                                .assign_div => .div,
                                .assign_mod => .mod,
                                else => unreachable,
                            },
                            .lhs = try emitter.value(data.lhs),
                            .rhs = value,
                        } });
                        if (binding.borrowed) {
                            try emitter.record(node, unit, self.irSpan(node), .{ .borrow_store = .{ .borrow = binding.borrow.?, .value = value, .path = &.{} } });
                        } else try emitter.record(node, unit, self.irSpan(node), .{ .local_store = .{ .slot = binding.slot.?, .value = value } });
                    }
                }
                return self.fit(unit, expected, node);
            },
            .number_literal => {
                if (!try self.validateUnconstrained(node, depth)) return null;
                return self.fail(.literal_needs_type, node, null);
            },
            .string_literal => return self.stringInterpolation(node, expected, depth),
            .char_literal => unreachable, // Checked by Literal.check with its inferred rune type.
            .block, .block_two, .block_newline, .block_two_newline => return self.blockExpression(node, expected, depth),
            .@"if", .if_else => {
                const branch = ast.fullIf(node).?.ast;
                const boolean = try self.ir.internType(.boolean);
                const condition = try self.expression(branch.cond_expr, .{ .ty = boolean }, depth + 1);
                if (self.terminated) return if (expected) |want| want.ty else boolean;
                const result: ?Known = if (branch.else_expr == 0)
                    .{ .ty = try self.ir.internType(.void), .annotation = self.span(node) }
                else
                    hint;
                const then_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
                const then_ty = try self.expression(branch.then_expr, result, depth + 1);
                const then_returns = self.terminated;
                self.terminated = false;
                const else_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
                const else_ty = if (branch.else_expr != 0)
                    try self.expression(branch.else_expr, result, depth + 1)
                else
                    try self.ir.internType(.void);
                if (condition == null or then_ty == null or else_ty == null) return null;
                const else_returns = self.terminated;
                self.terminated = then_returns and else_returns;
                const merged = if (self.terminated) try self.ir.internType(.void) else if (then_returns) else_ty.? else then_ty.?;
                if (!then_returns and !else_returns and then_ty.? != else_ty.?) return self.fail(.expression_type_mismatch, branch.else_expr, self.span(branch.then_expr));
                if (try self.fit(merged, expected, node) == null) return null;
                if (self.emitter) |emitter| {
                    try emitter.record(node, merged, self.irSpan(node), .{ .branch = .{
                        .returns = self.terminated,
                        .condition = try emitter.value(branch.cond_expr),
                        .then_start = then_start,
                        .else_start = else_start,
                        .then_value = try emitter.value(branch.then_expr),
                        .else_value = if (branch.else_expr != 0) try emitter.value(branch.else_expr) else null,
                    } });
                    if (self.terminated) self.terminal = try emitter.value(node);
                }
                return if (self.terminated) (if (expected) |want| want.ty else merged) else merged;
            },
            .add, .sub, .mul, .div, .mod, .bit_and, .bit_or, .bit_xor => {
                const tag = ast.nodes.items(.tag)[node];
                const operand_context = if (hint) |want| (if (self.ir.getType(want.ty).? == .integer or self.ir.getType(want.ty).? == .float or
                    self.ir.getType(want.ty).? == .record or self.ir.getType(want.ty).? == .enumeration or
                    (tag == .add and self.ir.getType(want.ty).? == .array)) hint else null) else null;
                const operand = (try self.probe(data.lhs, depth + 1)) orelse (try self.probe(data.rhs, depth + 1)) orelse operand_context orelse return self.missingOperandType(node, data.lhs, data.rhs, expected, depth);
                const array_right = if (tag == .add and self.ir.getType(operand.ty).? == .array) try self.probeOperatorOperand(data.rhs, depth) else null;
                if (tag == .add and self.ir.getType(operand.ty).? == .array and
                    (array_right == null or self.ir.getType(array_right.?.ty).? == .array))
                {
                    const result = expected orelse try self.arrayCapability(operand, false);
                    if (self.ir.getType(result.ty).? != .array or self.ir.getType(result.ty).?.array.child != self.ir.getType(operand.ty).?.array.child)
                        return self.fail(.expression_type_mismatch, node, result.annotation);
                    if (try self.arrayOperand(data.lhs, result, false, depth + 1) == null) return null;
                    if (try self.arrayOperand(data.rhs, result, true, depth + 1) == null) return null;
                    return result.ty;
                }
                const right = try self.operatorRight(node, operand, data.rhs, true, depth);
                const left = if (try self.probeOperatorOperand(data.lhs, depth)) |known| known else try self.operatorRight(node, right, data.lhs, false, depth);
                const nominal = self.ir.getType(left.ty).? == .record or self.ir.getType(left.ty).? == .enumeration or self.ir.getType(right.ty).? == .record or self.ir.getType(right.ty).? == .enumeration;
                const hook = if (nominal) (try self.checkOperatorOperands(node, &.{ left.ty, right.ty }, operatorForTag(tag).?)) orelse return null else null;
                if (!nominal and self.ir.getType(operand.ty).? != .integer and !(self.ir.getType(operand.ty).? == .float and switch (ast.nodes.items(.tag)[node]) {
                    .add, .sub, .mul, .div => true,
                    else => false,
                }) and !((self.ir.getType(operand.ty).? == .string or self.ir.getType(operand.ty).? == .array) and tag == .add)) return self.fail(.operator_not_supported, node, operand.annotation);
                // Evaluate the left value before any RHS effects.
                const lhs = try self.expression(data.lhs, if (nominal) left else operand, depth + 1);
                const rhs = if (hook == null and tag == .add and self.ir.getType(operand.ty).? == .array)
                    try self.projection(data.rhs, operand, depth + 1)
                else
                    try self.expression(data.rhs, if (nominal) right else operand, depth + 1);
                if (lhs == null or rhs == null) return null;
                if (!self.terminated) if (hook) |selected| if (self.emitter) |emitter| {
                    const value = (try self.emitOperator(node, selected, try emitter.value(data.lhs), try emitter.value(data.rhs))) orelse return null;
                    try emitter.values.put(emitter.allocator, node, value);
                };
                return self.fit(if (hook) |selected| self.ir.getType(selected.signature).?.function.result else operand.ty, expected, node);
            },
            .in => {
                var right = try self.probe(data.rhs, depth + 1);
                var left = try self.probe(data.lhs, depth + 1);
                if (right == null and left == null) {
                    const left_default = try self.probeNumericPair(data.lhs, data.lhs, depth + 1);
                    const right_default = try self.probeNumericPair(data.rhs, data.rhs, depth + 1);
                    if (left_default != null and self.hasFloatDefault(left_default.?.ty, depth + 1)) {
                        left = left_default;
                    } else if (right_default != null and self.hasFloatDefault(right_default.?.ty, depth + 1)) {
                        right = right_default;
                    } else if (left_default != null) {
                        left = left_default;
                    } else right = right_default;
                }
                const element: Known = if (right) |known| blk: {
                    const array = self.ir.getType(known.ty).?;
                    if (array != .array) return self.fail(.operator_not_supported, node, known.annotation);
                    break :blk .{ .ty = array.array.child, .annotation = known.annotation };
                } else if (left) |known| blk: {
                    if (!Ir.isArrayElement(self.ir.getType(known.ty).?)) return self.fail(.operator_not_supported, node, known.annotation);
                    break :blk known;
                } else {
                    // Diagnose the operands without letting the boolean result
                    // supply an integer default or an array element type.
                    if (try self.expression(data.lhs, null, depth + 1) == null) return null;
                    if (try self.expression(data.rhs, null, depth + 1) == null) return null;
                    return self.fail(.operator_not_supported, node, null);
                };
                var comparable: PrintableTypes = .empty;
                defer comparable.deinit(self.module.allocator);
                if (!try self.registerComparable(node, element.ty, &comparable)) return null;
                var callbacks = comparable.valueIterator();
                var has_hook = false;
                while (callbacks.next()) |hook| has_hook = has_hook or hook.* != null;
                if (try self.expression(data.lhs, element, depth + 1) == null) return null;
                const array: Known = .{ .ty = try self.ir.internType(.{ .array = .{ .child = element.ty } }), .annotation = element.annotation };
                // Hooks can mutate captured owners; retain ordinary snapshots then.
                if ((if (has_hook) try self.expression(data.rhs, array, depth + 1) else try self.projection(data.rhs, array, depth + 1)) == null) return null;
                return self.fit(try self.ir.internType(.boolean), expected, node);
            },
            .equal_equal, .bang_equal, .less_than, .greater_than, .less_or_equal, .greater_or_equal => {
                const equality = ast.nodes.items(.tag)[node] == .equal_equal or ast.nodes.items(.tag)[node] == .bang_equal;
                const context = if (equality and self.equalityShorthand(data.lhs) and !self.equalityShorthand(data.rhs)) try self.probe(data.rhs, depth + 1) else null;
                const operand = context orelse (try self.probe(data.lhs, depth + 1)) orelse (try self.probe(data.rhs, depth + 1)) orelse (try self.probeNumericPair(data.lhs, data.rhs, depth + 1)) orelse return self.missingOperandType(node, data.lhs, data.rhs, null, depth);
                const ty = self.ir.getType(operand.ty).?;
                const right = try self.operatorRight(node, operand, data.rhs, true, depth);
                const left = try self.operatorRight(node, right, data.lhs, false, depth);
                const nominal = self.ir.getType(left.ty).? == .record or self.ir.getType(left.ty).? == .enumeration or self.ir.getType(right.ty).? == .record or self.ir.getType(right.ty).? == .enumeration;
                const direct = nominal and (!equality or left.ty != right.ty);
                const reverse = ast.nodes.items(.tag)[node] == .greater_than or ast.nodes.items(.tag)[node] == .less_or_equal;
                const params = if (reverse) [_]Ir.TypeId{ right.ty, left.ty } else [_]Ir.TypeId{ left.ty, right.ty };
                const hook = if (direct) (try self.checkOperatorOperands(node, &params, if (equality) .equal else .less_than)) orelse return null else null;
                if (!equality and !nominal and ty != .integer and ty != .float) return self.fail(.operator_not_supported, node, operand.annotation);
                const lhs = try self.expression(data.lhs, if (direct) left else operand, depth + 1);
                const rhs = try self.expression(data.rhs, if (direct) right else operand, depth + 1);
                if (lhs == null or rhs == null) return null;
                if (!self.terminated) if (hook) |selected| if (self.emitter) |emitter| {
                    const value = (try self.emitOperator(node, selected, try emitter.value(data.lhs), try emitter.value(data.rhs))) orelse return null;
                    try emitter.values.put(emitter.allocator, node, value);
                };
                if (equality and !direct and !self.terminated) {
                    var comparable: PrintableTypes = .empty;
                    defer comparable.deinit(self.module.allocator);
                    if (!try self.registerComparable(node, operand.ty, &comparable)) return null;
                }
                return self.fit(try self.ir.internType(.boolean), expected, node);
            },
            .bool_and, .bool_or, .bool_not => {
                const boolean = try self.ir.internType(.boolean);
                const operand: Known = .{ .ty = boolean, .annotation = if (expected) |want| want.annotation else null };
                const lhs = if (ast.nodes.items(.tag)[node] != .bool_not) try self.expression(data.lhs, operand, depth + 1) else boolean;
                if (self.terminated) return boolean;
                const rhs_start: u32 = if (self.emitter) |emitter| @intCast(emitter.instructions.items.len) else 0;
                const rhs = try self.expression(data.rhs, operand, depth + 1);
                if (lhs == null or rhs == null) return null;
                if (self.emitter) |emitter| {
                    const tag = ast.nodes.items(.tag)[node];
                    if (tag != .bool_not) try emitter.record(node, boolean, self.irSpan(node), .{ .short_circuit = .{
                        .kind = if (tag == .bool_and) .@"and" else .@"or",
                        .lhs = try emitter.value(data.lhs),
                        .rhs_start = rhs_start,
                        .rhs = try emitter.value(data.rhs),
                    } });
                }
                if (ast.nodes.items(.tag)[node] != .bool_not) self.terminated = false;
                return self.fit(boolean, expected, node);
            },
            .negation, .bit_not => {
                const operand_context = if (hint) |want| (if (self.ir.getType(want.ty).? == .integer or self.ir.getType(want.ty).? == .float or
                    (ast.nodes.items(.tag)[node] == .negation and (self.ir.getType(want.ty).? == .record or self.ir.getType(want.ty).? == .enumeration))) hint else null) else null;
                const operand = (try self.probe(data.rhs, depth + 1)) orelse operand_context orelse return self.missingOperandType(node, data.rhs, null, expected, depth);
                const ty = self.ir.getType(operand.ty).?;
                const nominal_neg = ast.nodes.items(.tag)[node] == .negation and (ty == .record or ty == .enumeration);
                const hook = if (nominal_neg) (try self.checkOperator(node, operand.ty, .neg)) orelse return null else null;
                if (!nominal_neg) if (unaryTypeIssue(ty, ast.nodes.items(.tag)[node])) |issue| return self.fail(issue, node, if (issue == .operator_not_supported) operand.annotation else null);
                if (try self.expression(data.rhs, operand, depth + 1) == null) return null;
                if (!self.terminated) if (hook) |selected| if (self.emitter) |emitter| {
                    const value = (try self.emitOperator(node, selected, try emitter.value(data.rhs), null)) orelse return null;
                    try emitter.values.put(emitter.allocator, node, value);
                };
                return self.fit(if (hook) |selected| self.ir.getType(selected.signature).?.function.result else operand.ty, expected, node);
            },
            .call, .call_one => {
                const call = ast.fullCall(node).?;
                if (std.mem.eql(u8, ast.tokenSlice(ast.firstToken(call.ast.fn_expr)), "@TypeOf")) {
                    _ = (try self.resolveType(node)) orelse return null;
                    return self.fail(.not_a_value, node, null);
                }
                if (try self.genericTarget(call.ast.fn_expr)) |ref| return self.genericCall(node, call, ref, expected, depth);
                if (try self.inferredClosureTarget(call.ast.fn_expr)) |ref| return self.inferredClosureCall(node, call, ref, expected, depth);
                if (self.isDefault(call.ast.fn_expr)) return self.defaultExpression(node, call, expected);
                if (self.isAscription(call.ast.fn_expr)) {
                    if (call.ast.args.len != 2) return self.fail(.argument_count_mismatch, node, null);
                    const ascribed = (try self.ascribedType(call)) orelse return null;
                    if (try self.expression(call.ast.args[1], ascribed, depth + 1) == null) return null;
                    return self.fit(ascribed.ty, expected, node);
                }
                if (self.isAssertion(call.ast.fn_expr)) {
                    if (call.ast.args.len < 1 or call.ast.args.len > 2) return self.fail(.argument_count_mismatch, node, null);
                    const unit = try self.ir.internType(.void);
                    for (call.ast.args, 0..) |arg, index| {
                        const argument_type = try self.ir.internType(if (index == 0) .boolean else .string);
                        if (try self.expression(arg, .{ .ty = argument_type }, depth + 1) == null) return null;
                        if (self.terminated) return if (expected) |want| want.ty else unit;
                    }
                    if (self.emitter) |emitter| {
                        const start = self.span(call.ast.fn_expr).start;
                        var line: usize = 1;
                        var line_start: usize = 0;
                        for (ast.source[0..start], 0..) |byte, index| {
                            if (byte == '\n') {
                                line += 1;
                                line_start = index + 1;
                            }
                        }
                        const location = try std.fmt.allocPrint(emitter.allocator, "{s}:{d}:{d}", .{ self.module.source.path, line, start - line_start + 1 });
                        try emitter.record(node, unit, self.irSpan(node), .{ .assertion = .{
                            .condition = try emitter.value(call.ast.args[0]),
                            .message = if (call.ast.args.len == 2) try emitter.value(call.ast.args[1]) else null,
                            .location = location,
                        } });
                    }
                    return self.fit(unit, expected, node);
                }
                if (self.isClone(call.ast.fn_expr)) return self.cloneExpression(node, call, expected, depth);
                if (self.extremum(call.ast.fn_expr)) |maximum| return self.extremumExpression(node, call, maximum, expected, depth);
                if (self.isClear(call.ast.fn_expr)) {
                    if (call.ast.args.len != 1) return self.fail(.argument_count_mismatch, node, null);
                    return self.clearArray(node, call.ast.args[0], expected, depth);
                }
                if (self.isLen(call.ast.fn_expr)) {
                    if (call.ast.args.len != 1) return self.fail(.argument_count_mismatch, node, null);
                    const result = try self.ir.internType(.{ .integer = .{ .signedness = .unsigned, .bits = Ir.native_pointer_bits } });
                    var tails: std.AutoHashMapUnmanaged(Ast.Node.Index, void) = .empty;
                    defer tails.deinit(self.module.allocator);
                    try self.collectLenProjectionTails(&tails, call.ast.args[0], depth + 1);
                    const previous_base = self.borrow_base;
                    const previous_tails = self.len_projection_tails;
                    self.borrow_base = call.ast.args[0];
                    self.len_projection_tails = &tails;
                    const operand = blk: {
                        defer self.borrow_base = previous_base;
                        defer self.len_projection_tails = previous_tails;
                        break :blk (try self.projection(call.ast.args[0], null, depth + 1)) orelse return null;
                    };
                    if (self.terminated) return if (expected) |want| want.ty else result;
                    const ty = self.ir.getType(operand).?;
                    if (ty != .array and ty != .array_view and ty != .string and ty != .range) return self.fail(.expression_type_mismatch, call.ast.args[0], null);
                    return self.fit(result, expected, node);
                }
                if (self.stringBytes(call.ast.fn_expr)) |to_bytes| {
                    if (call.ast.args.len != 1) return self.fail(.argument_count_mismatch, node, null);
                    const string = try self.ir.internType(.string);
                    const bytes = try self.byteArrayType();
                    const result = if (to_bytes) bytes else string;
                    const input = blk: {
                        if (to_bytes) break :blk string;
                        if (try self.probe(call.ast.args[0], depth + 1)) |known| {
                            if (self.ir.getType(known.ty).? == .array_view)
                                break :blk try self.ir.internType(.{ .array_view = self.ir.getType(bytes).?.array.child });
                        }
                        break :blk bytes;
                    };
                    if (try self.expression(call.ast.args[0], .{ .ty = input }, depth + 1) == null) return null;
                    if (self.terminated) return if (expected) |want| want.ty else result;
                    return self.fit(result, expected, node);
                }
                if (self.isPanic(call.ast.fn_expr)) {
                    if (call.ast.args.len != 1) return self.fail(.argument_count_mismatch, node, null);
                    const string = try self.ir.internType(.string);
                    if (try self.expression(call.ast.args[0], .{ .ty = string }, depth + 1) == null) return null;
                    if (!self.terminated) {
                        const unit = try self.ir.internType(.void);
                        if (self.emitter) |emitter| {
                            try emitter.record(node, unit, self.irSpan(node), .{ .panic = try emitter.value(call.ast.args[0]) });
                            self.terminal = try emitter.value(node);
                        }
                        self.terminated = true;
                    }
                    return if (expected) |want| want.ty else try self.ir.internType(.void);
                }
                if (self.printing(call.ast.fn_expr) != null) {
                    var valid = true;
                    for (call.ast.args) |arg| {
                        const arg_type = (try self.printExpression(arg, depth + 1)) orelse {
                            valid = false;
                            continue;
                        };
                        if (!self.terminated and !try self.convertPrintable(arg, arg_type)) valid = false;
                    }
                    if (!valid) return null;
                    return self.fit(try self.ir.internType(.void), expected, node);
                }
                if (ast.nodes.items(.tag)[call.ast.fn_expr] == .field_access and try self.staticMethod(call.ast.fn_expr) == null) {
                    const field = ast.nodes.items(.data)[call.ast.fn_expr];
                    const previous_base = self.borrow_base;
                    self.borrow_base = field.lhs;
                    const receiver = blk: {
                        defer self.borrow_base = previous_base;
                        if (try self.probe(field.lhs, depth + 1)) |known| {
                            // Function fields are ordinary callees, not methods:
                            // expose their record before receiver adaptation.
                            if (self.fieldIndex(self.fieldBaseType(known.ty), ast.tokenSlice(field.rhs)) != null)
                                break :blk (try self.fieldProjection(field.lhs, depth + 1)) orelse return null;
                            const argument = try self.receiverArgumentType(known.ty, ast.tokenSlice(field.rhs));
                            if (self.ir.getType(argument).? == .reference or
                                (self.ir.getType(known.ty).? == .reference and self.receiverReference(known.ty, ast.tokenSlice(field.rhs)) != null)) break :blk known.ty;
                        }
                        break :blk (try self.projection(field.lhs, null, depth + 1)) orelse return null;
                    };
                    if (self.terminated) return if (expected) |want| want.ty else try self.ir.internType(.void);
                    const container = self.ir.getType(receiver).?;
                    if (self.fieldIndex(receiver, ast.tokenSlice(field.rhs))) |index| {
                        if (container.record.tagged) return self.fail(.unsupported_body_expression, call.ast.fn_expr, null);
                        const field_type = container.record.fields[index].ty;
                        const signature = self.ir.getType(field_type).?;
                        if (signature != .function) return self.fail(.not_callable, node, null);
                        if (call.ast.args.len != signature.function.params.len) return self.fail(.argument_count_mismatch, node, null);
                        // Select the function value before argument effects. Reuse
                        // the evaluated receiver; closure copies share their cells.
                        if (self.emitter != null and !try self.emitNode(call.ast.fn_expr, field_type)) return null;
                        var valid = true;
                        for (call.ast.args, signature.function.params) |arg, param| {
                            if (try self.callArgument(arg, .{ .ty = param }, depth + 1) == null) valid = false;
                            if (self.terminated) break;
                        }
                        if (!valid) return null;
                        return self.finishCall(node, call.ast.fn_expr, signature.function.result, expected);
                    }
                    const receiver_argument = try self.receiverArgumentType(receiver, ast.tokenSlice(field.rhs));
                    const generic = self.receiverGeneric(receiver, ast.tokenSlice(field.rhs));
                    if (generic) |ref| switch (try self.genericTerminalCall(node, call, ref, .{ .ty = receiver_argument, .span = self.irSpan(field.lhs), .terminal = try self.argumentTerminates(field.lhs, depth + 1) }, expected, depth)) {
                        .live => {},
                        .checked => |ty| return ty,
                    };
                    const selected = if (generic) |ref| (try self.genericSignature(node, call, ref, .{ .ty = receiver_argument, .span = self.irSpan(field.lhs) }, expected, depth)) orelse return null else null;
                    if (if (selected) |s| s.id else self.receiverMethod(receiver, ast.tokenSlice(field.rhs))) |method| {
                        const signature: Known = if (selected) |s| .{ .ty = s.ty } else (try self.globalType(method)) orelse return self.fail(.unresolved_value_type, call.ast.fn_expr, null);
                        const function = self.ir.getType(signature.ty).?.function;
                        const related = self.getDeclaration(method).name_span;
                        if (function.params.len == 0 or function.params[0] != receiver_argument) return self.fail(.invalid_method_receiver, call.ast.fn_expr, related);
                        if (call.ast.args.len != function.params.len - 1) return self.fail(.argument_count_mismatch, node, related);
                        if (self.ir.getType(receiver_argument).? == .reference) {
                            switch (try self.receiverArgument(field.lhs, receiver_argument, depth + 1)) {
                                .ready => {},
                                .terminal => return if (expected) |want| want.ty else function.result,
                                .failed => return null,
                            }
                        } else if (!try self.receiverValue(field.lhs, receiver_argument, depth + 1)) return null;
                        var valid = true;
                        for (call.ast.args, function.params[1..]) |arg, param| {
                            if (try self.callArgument(arg, .{ .ty = param, .annotation = related }, depth + 1) == null) valid = false;
                            if (self.terminated) break;
                        }
                        if (!valid) return null;
                        if (!self.terminated) {
                            const is_noreturn = self.getDeclaration(method).noreturn;
                            if (self.emitter) |emitter| {
                                const callee = try emitter.append(signature.ty, self.irSpan(call.ast.fn_expr), .{ .function_ref = emitter.functions[@backingInt(method)].? });
                                const args = try emitter.allocator.alloc(Ir.ValueId, function.params.len);
                                args[0] = try emitter.value(field.lhs);
                                for (call.ast.args, args[1..]) |arg, *value| value.* = try emitter.value(arg);
                                if (!try self.emitCall(node, function.result, .{ .callee = callee, .args = args, .noreturn = is_noreturn })) return null;
                                if (is_noreturn) self.terminal = try emitter.value(node);
                            }
                            self.terminated = is_noreturn;
                        }
                        return self.fit(function.result, expected, node);
                    }
                    if (container == .record or container == .enumeration or Module.numericField(ast.tokenSlice(field.rhs))) return self.fail(.unknown_field, call.ast.fn_expr, null);
                    return self.fail(.unsupported_body_expression, call.ast.fn_expr, null);
                }
                const callee = (try self.expression(call.ast.fn_expr, null, depth + 1)) orelse return null;
                if (self.terminated) return if (expected) |want| want.ty else try self.ir.internType(.void);
                const origin = try self.probe(call.ast.fn_expr, depth + 1);
                const annotation = if (origin) |known| known.annotation else null;
                const ty = self.ir.getType(callee).?;
                if (ty != .function) return self.fail(.not_callable, node, annotation);
                if (call.ast.args.len != ty.function.params.len) return self.fail(.argument_count_mismatch, node, annotation);
                var valid = true;
                for (call.ast.args, ty.function.params) |arg, param| {
                    if (try self.callArgument(arg, .{ .ty = param, .annotation = annotation }, depth + 1) == null) valid = false;
                    if (self.terminated) break;
                }
                if (!valid) return null;
                return self.finishCall(node, call.ast.fn_expr, ty.function.result, expected);
            },
            else => return self.fail(.unsupported_body_expression, node, null),
        }
    }
};

fn testArrayCapabilityEnforcement(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "array-capability-enforcement.nov",
        \\let R=struct{a:[]mut int,}
        \\let mut global=[1]
        \\let fixed:[]mut int=[1]
        \\let change:(a:[]mut int,r:R)={a[0]=2
        \\a += [3]
        \\loop &item in a {item.*=1}
        \\let element=&a[0]
        \\element.*=2
        \\@clear(a)
        \\r.a[0]=4
        \\r.a += [5]
        \\@clear(r.a)}
        \\let f:()={let mut a=[1]
        \\let ro=a
        \\let writable:[]mut int=[2]
        \\let mut inferred=writable
        \\inferred[0]=3
        \\writable[0]=3
        \\let p=&writable[0]
        \\p.*=4
        \\let whole:&[]mut int=&writable
        \\let mut copy=@clone(ro)
        \\copy += ro
        \\let mut sum=ro+writable
        \\sum[0]=6
        \\let mut reverse=writable+ro
        \\@clear(reverse)
        \\let nested:[][]mut int=[[1]]
        \\@clear(nested[0])
        \\let mut annotated:[]mut int=[1]
        \\annotated[0]=2
        \\annotated=[3]
        \\let mut rebind:[]int=[1]
        \\rebind=ro
        \\let binding:&mut []int=&rebind
        \\binding.*=ro
        \\global[0]=7
        \\fixed += ro
        \\let r=R.[a=[1]]
        \\change(writable,r)
        \\loop &item in writable {item.*=8}
        \\loop &item in ro {let value=item.*
        \\}
        \\let query:@TypeOf({let mut local=@clone(ro)
        \\local})=[]
        \\}
    );
    defer module.deinit();

    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();

    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

fn testBorrowPermissionMetadata(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "borrow-permissions.nov",
        \\let scalar:()={let mut n=1
        \\let p:&int=&n
        \\@println(p.*)}
        \\let scalarMut:()={let mut n=1
        \\let p=&n
        \\p.*=2}
        \\let element:()={let a:[]mut int=[1]
        \\let p:&int=&a[0]
        \\@println(p.*)}
        \\let elementMut:()={let a:[]mut int=[1]
        \\let p=&a[0]
        \\p.*=2}
        \\let handle:()={let a:[]mut int=[1]
        \\let p:&[]mut int=&a
        \\@println(@len(p.*))}
        \\let iterate:()={let a=[1]
        \\loop &x in a {@println(x.*)}}
        \\let iterateMut:()={let a:[]mut int=[1]
        \\loop &x in a {x.*=2}}
        \\let continuation:()={let a=[1]
        \\loop &x in a : @println(x.*) {@println(x.*)}}
        \\let continuationMut:()={let a:[]mut int=[1]
        \\loop &x in a : x.*=2 {x.*=3}}
        \\let zip:()={let a=[1]
        \\let b=[2]
        \\loop &x,&y in a,b : @println(x.*,y.*) {@println(x.*,y.*)}}
        \\let zipMut:()={let a:[]mut int=[1]
        \\let b:[]mut int=[2]
        \\loop &x,&y in a,b : {x.*=2
        \\y.*=3} {x.*=4
        \\y.*=5}}
    );
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var loans: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        const mutable = std.mem.indexOf(u8, function.name, "Mut") != null;
        var count: usize = 0;
        for (body.instructions, 0..) |instruction, index| {
            if (instruction.op != .borrow_start) continue;
            count += 1;
            try std.testing.expectEqual(mutable, instruction.op.borrow_start.mutable);
            try std.testing.expectEqual(mutable, try result.ir.borrowMutable(body, @fromBackingInt(@intCast(index)), index + 1));
        }
        const expected: usize = if (std.mem.indexOf(u8, function.name, "zip") != null) 4 else if (std.mem.indexOf(u8, function.name, "continuation") != null) 2 else 1;
        try std.testing.expectEqual(expected, count);
        loans += count;
    }
    try std.testing.expectEqual(@as(usize, 19), loans);
}

const TraversalMetadataCase = struct {
    body: []const u8,
    permissions: []const bool,
    children: []const usize,
    assertions: usize = 0,
    calls: usize = 0,
};

fn testTraversalMetadata(allocator: std.mem.Allocator, case: TraversalMetadataCase) !void {
    const source = try std.fmt.allocPrint(allocator, "let make:()->[]mut int=[1]\nlet f:()={{\n{s}\n}}", .{case.body});
    defer allocator.free(source);
    var module = try Module.init(allocator, "traversal-metadata.nov", source);
    defer module.deinit();
    errdefer if (module.hasErrors() or module.source.ast.errors.len != 0) std.debug.print("traversal fixture: {s}\ndiagnostics: {any}\n", .{ case.body, module.diagnostics.items });
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var loops: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions, 0..) |instruction, merge| {
            if (instruction.op != .loop) continue;
            loops += 1;
            const loop = instruction.op.loop;
            var ids: [4]Ir.ValueId = undefined;
            var child_counts = [_]usize{ 0, 0, 0, 0 };
            var loans: usize = 0;
            var uses: usize = 0;
            var assertions: usize = 0;
            var calls: usize = 0;
            for (body.instructions, 0..) |operation, index| switch (operation.op) {
                .array_loan => |loan| {
                    try std.testing.expect(loans < case.permissions.len);
                    ids[loans] = @fromBackingInt(@intCast(index));
                    try std.testing.expectEqual(case.permissions[loans], loan.mutable);
                    try std.testing.expect(result.ir.getType(operation.ty).? == .void);
                    try std.testing.expect(@backingInt(loan.array) < index);
                    try std.testing.expect(result.ir.getType(body.instructions[@backingInt(loan.array)].ty).? == .array);
                    try std.testing.expect(index < loop.condition_start);
                    loans += 1;
                },
                .loan_use => |loan| {
                    try std.testing.expect(uses < loans);
                    try std.testing.expectEqual(ids[uses], loan);
                    try std.testing.expect(result.ir.getType(operation.ty).? == .void);
                    // All and only traversal uses form the condition prefix.
                    // None may extend the loan into exhaustion or the merge.
                    try std.testing.expectEqual(@as(usize, loop.condition_start) + uses, index);
                    try std.testing.expect(index < @backingInt(loop.condition));
                    try std.testing.expect(index < loop.body_start);
                    uses += 1;
                },
                .borrow_start => |borrow| {
                    const parent = borrow.iteration orelse return error.MissingTraversalParent;
                    const parent_index = for (ids[0..loans], 0..) |id, i| {
                        if (id == parent) break i;
                    } else return error.UnknownTraversalParent;
                    child_counts[parent_index] += 1;
                    try std.testing.expect(!borrow.mutable or case.permissions[parent_index]);
                    try std.testing.expectEqual(case.permissions[parent_index], borrow.mutable);
                    try std.testing.expect(borrow.index != null);
                    try std.testing.expect(index >= loop.body_start);
                    try std.testing.expect(index < (loop.else_start orelse merge));
                    // Element references still reserve the raw owner slot, not
                    // the logical capability or a copied descriptor.
                    const reserve = body.instructions[@backingInt(borrow.reservation)].op;
                    try std.testing.expect(reserve == .borrow_reserve);
                    const array = body.instructions[@backingInt(parent)].op.array_loan.array;
                    try std.testing.expectEqual(reserve.borrow_reserve, body.instructions[@backingInt(array)].op.local_load);
                },
                .assertion => |assertion| {
                    const message = body.instructions[@backingInt(assertion.message.?)].op.constant;
                    const text = result.ir.getConstant(message).?.value.string;
                    if (std.mem.eql(u8, text, "zip iteration length mismatch")) {
                        try std.testing.expectEqual(@as(usize, 0), loans);
                        try std.testing.expect(index < loop.condition_start);
                        assertions += 1;
                    } else {
                        try std.testing.expectEqualStrings("open range iteration overflow", text);
                        try std.testing.expect(index >= loop.condition_start);
                        try std.testing.expectEqual(loans, uses);
                    }
                },
                .call => {
                    try std.testing.expectEqual(@as(usize, 0), loans);
                    try std.testing.expect(index < loop.condition_start);
                    calls += 1;
                },
                else => {},
            };
            try std.testing.expectEqual(case.permissions.len, loans);
            try std.testing.expectEqual(loans, uses);
            try std.testing.expectEqualSlices(usize, case.children, child_counts[0..loans]);
            try std.testing.expectEqual(case.assertions, assertions);
            try std.testing.expectEqual(case.calls, calls);
        }
    }
    try std.testing.expectEqual(@as(usize, 1), loops);
}

test "iteration traversal metadata permissions parents and condition lifetime" {
    for ([_]TraversalMetadataCase{
        .{ .body = "let a:[]mut int=[1]\nloop x in a {}", .permissions = &.{false}, .children = &.{0} },
        .{ .body = "let a:[]int=[1]\nloop &x in a {}", .permissions = &.{false}, .children = &.{1} },
        .{ .body = "let a:[]mut int=[1]\nloop &x in a {x.*=2}", .permissions = &.{true}, .children = &.{1} },
        .{ .body = "let a:[]int=[1]\nloop &x in a : @println(x.*) {continue}", .permissions = &.{false}, .children = &.{2} },
        .{ .body = "let a:[]mut int=[1]\nloop &x in a : x.*=2 {continue}", .permissions = &.{true}, .children = &.{2} },
        .{ .body = "let a:[]mut int=[1]\nlet b:[]int=[2]\nloop &x,&y,z,r,i in a,b,@clone(make()),\"é\",0.. : {x.*=y.*\n@println(z,r,i)} {continue}", .permissions = &.{ true, false, false }, .children = &.{ 2, 2, 0 }, .assertions = 3, .calls = 1 },
        .{ .body = "let a=[1]\nloop x,y in a,a {}", .permissions = &.{ false, false }, .children = &.{ 0, 0 }, .assertions = 1 },
        .{ .body = "loop x in [1] {}", .permissions = &.{false}, .children = &.{0} },
        .{ .body = "loop x in make() {}", .permissions = &.{false}, .children = &.{0}, .calls = 1 },
        .{ .body = "loop x,y,z in make(),[2],make() {}", .permissions = &.{ false, false, false }, .children = &.{ 0, 0, 0 }, .assertions = 2, .calls = 2 },
        .{ .body = "loop r in \"é\" {}", .permissions = &.{}, .children = &.{} },
        .{ .body = "loop n in 0..1 {}", .permissions = &.{}, .children = &.{} },
        .{ .body = "loop r,n in \"é\",0..1 {}", .permissions = &.{}, .children = &.{}, .assertions = 1 },
    }) |case| try testTraversalMetadata(std.testing.allocator, case);
}

test "iteration traversal metadata zero iterations and terminal exits end before exhaustion" {
    for ([_][]const u8{ "", "break", "continue", "return" }) |control| {
        const body = try std.fmt.allocPrint(std.testing.allocator, "let mut a:[]mut int=[]\nloop &x in a {{{s}}} else {{a+=[2]}}\na+=[3]", .{control});
        defer std.testing.allocator.free(body);
        try testTraversalMetadata(std.testing.allocator, .{ .body = body, .permissions = &.{true}, .children = &.{1} });
    }
    for ([_][]const u8{ "break", "continue", "return" }) |control| {
        const body = try std.fmt.allocPrint(std.testing.allocator, "let mut a:[]mut int=[]\nlet mut b:[]mut int=[]\nloop &x,y in a,b : {{{s}}} {{}} else {{a+=[2]\nb+=[2]}}\na+=[3]", .{control});
        defer std.testing.allocator.free(body);
        try testTraversalMetadata(std.testing.allocator, .{ .body = body, .permissions = &.{ true, false }, .children = &.{ 2, 0 }, .assertions = 1 });
    }
}

test "iteration traversal metadata allocation failures preserve source roots and scopes" {
    for ([_]TraversalMetadataCase{
        .{ .body = "loop x in make() : @println(x) {}", .permissions = &.{false}, .children = &.{0}, .calls = 1 },
        .{ .body = "let mut a:[]mut int=[1]\nlet b:[]int=[2]\nloop &x,&y,z in a,b,@clone(make()) : x.*=y.* {continue}\na+=[3]", .permissions = &.{ true, false, false }, .children = &.{ 2, 2, 0 }, .assertions = 2, .calls = 1 },
    }) |case| {
        try testTraversalMetadata(std.testing.allocator, case);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTraversalMetadata, .{case});
    }
}

test "borrow permission metadata follows annotations array capability and continuation under OOM" {
    try testBorrowPermissionMetadata(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testBorrowPermissionMetadata, .{});
}

fn testExplicitCloneBoundaries(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "clone-boundaries.nov",
        \\let R=struct{first:[]mut int,second:[]mut int,}
        \\let freeze:(items:[]mut []mut int)->[][]mut int=@clone(items)
        \\let copyRecord:(value:R)->R=@clone(value)
        \\let locals:(items:[]mut []mut int)={let readonly:[][]mut int=@clone(items)
        \\let writable:[]mut []mut int=@clone(items)
        \\@println(@len(readonly),@len(writable))}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    var clones: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| {
            if (instruction.op == .value_clone) clones += 1;
            try std.testing.expect(instruction.op != .array_clone);
        }
    }
    try std.testing.expectEqual(@as(usize, 4), clones);
    try result.ir.verify();
}

test "shared ordinary arrays transfer handles and extend snapshotted objects without rebinding" {
    var module = try Module.init(std.testing.allocator, "shared-arrays.nov",
        \\let R=struct{n:int,items:[]mut int,}
        \\let U=union{some:[]mut int,none,}
        \\let identity:(a:[]mut int)->[]mut int=a
        \\let record:(r:R)->R=r
        \\let tagged:(u:U)->U=u
        \\let local:()={let mut a:[]mut int=[1]
        \\let alias:[]mut int=a
        \\a+={a=[2]
        \\[3]}
        \\alias+=[4]}
        \\let field:()={let mut r=R.[n=1,items=[1]]
        \\r.items+={r=R.[n=2,items=[2]]
        \\[3]}}
        \\let deref:(p:&mut []mut int)={p.*+={p.*=[2]
        \\[3]}}
        \\let readonly:(p:&[]mut int)={p.*+=[2]}
        \\let indexed:()={let a:[][]mut int=[[1]]
        \\a[0]+=[2]}
        \\let element:()={let mut a:[]mut int=[1]
        \\a[{a=[2]
        \\0}]=3}
        \\let immutable:()={let r=R.[n=1,items=[1]]
        \\r.items+=[2]
        \\let a:[]mut int=[1]
        \\let append=(){a+=[2]}
        \\append()}
        \\let transfers:()={let a:[]mut int=[1]
        \\let b:[]mut int=identity(a)
        \\let r=record(R.[n=1,items=b])
        \\let u=tagged(U.some[r.items])
        \\let nested:[][]mut int=[a,b]
        \\let chosen:[]mut int=if true {a} else {b}
        \\let looped:[]mut int=loop {break a}
        \\let read=()->[]mut int{a}
        \\let pure=a+b
        \\@print(u,nested,chosen,looped,read(),pure)}
    );
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();
    errdefer std.debug.print("shared arrays: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var extends: usize = 0;
    var appends: usize = 0;
    var immutable_captures: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        var last_store: ?usize = null;
        var function_extends: usize = 0;
        for (body.instructions, 0..) |instruction, index| switch (instruction.op) {
            .array_clone, .value_clone => return error.UnexpectedImplicitClone,
            .local_store, .field_store, .borrow_store => last_store = index,
            .array_set => |set| {
                try std.testing.expect(std.mem.eql(u8, function.name, "element"));
                try std.testing.expect(@backingInt(set.array) < last_store.?);
                try std.testing.expect(last_store.? < @backingInt(set.index));
                for (body.instructions[index + 1 ..]) |later| switch (later.op) {
                    .local_store, .field_store, .borrow_store => return error.UnexpectedHandleWriteback,
                    else => {},
                };
            },
            .array_extend => |extend| {
                extends += 1;
                function_extends += 1;
                try std.testing.expect(result.ir.getType(instruction.ty).? == .void);
                try std.testing.expect(@backingInt(extend.array) < @backingInt(extend.rhs));
                if ((std.mem.eql(u8, function.name, "local") and function_extends == 1) or std.mem.eql(u8, function.name, "field") or std.mem.eql(u8, function.name, "deref")) {
                    try std.testing.expect(last_store != null);
                    try std.testing.expect(@backingInt(extend.array) < last_store.?);
                    try std.testing.expect(last_store.? < index);
                    for (body.instructions[index + 1 ..]) |later| switch (later.op) {
                        .local_store, .field_store, .borrow_store => return error.UnexpectedHandleWriteback,
                        else => {},
                    };
                }
            },
            .array_append => appends += 1,
            .capture_value => immutable_captures += 1,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 8), extends);
    try std.testing.expectEqual(@as(usize, 1), appends);
    try std.testing.expect(immutable_captures >= 2);
}

test "array compound lowering retains pre-index handles without owner writeback" {
    for ([_][]const u8{ "+=", "-=", "*=", "/=", "%=" }) |operator| {
        const source = try std.fmt.allocPrint(std.testing.allocator,
            \\let update:()={{let mut a:[]mut int=[10,20]
            \\let alias:[]mut int=a
            \\a[{{a=[90]
            \\0 - 1}}]{s}{{a=[]
            \\3}}
            \\@print(alias)}}
            \\let terminal_index:()->int={{let mut a:[]mut int=[]
            \\a[{{return 7}}]{s}3}}
            \\let terminal_rhs:()->int={{let mut a:[]mut int=[10]
            \\a[0]{s}{{a=[]
            \\return 7}}}}
        , .{ operator, operator, operator });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "compound-handles.nov", source);
        defer module.deinit();
        errdefer std.debug.print("compound handles: {any}\n", .{module.diagnostics.items});
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
        var functions: usize = 0;
        for (result.ir.functions.items) |function| {
            const body = function.body orelse continue;
            functions += 1;
            var stores: [2]usize = undefined;
            var store_count: usize = 0;
            var read: ?usize = null;
            var sets: usize = 0;
            for (body.instructions, 0..) |instruction, i| switch (instruction.op) {
                .array_clone, .value_clone => return error.UnexpectedImplicitClone,
                .local_store => {
                    try std.testing.expect(store_count < stores.len);
                    stores[store_count] = i;
                    store_count += 1;
                },
                .array_index => {
                    try std.testing.expect(read == null);
                    read = i;
                },
                .array_set => |set| {
                    sets += 1;
                    try std.testing.expect(std.mem.eql(u8, function.name, "update"));
                    try std.testing.expectEqual(@as(usize, 2), store_count);
                    const load = body.instructions[read.?].op.array_index;
                    try std.testing.expectEqual(load.array, set.array);
                    try std.testing.expectEqual(load.index, set.index);
                    try std.testing.expect(body.instructions[@backingInt(set.array)].op == .local_load);
                    try std.testing.expect(@backingInt(set.array) < stores[0]);
                    try std.testing.expect(stores[0] < @backingInt(set.index));
                    try std.testing.expect(@backingInt(set.index) < read.?);
                    try std.testing.expect(read.? < stores[1]);
                    try std.testing.expect(stores[1] < @backingInt(set.value));
                    try std.testing.expect(@backingInt(set.value) < i);
                    try std.testing.expectEqual(read.?, @as(usize, @backingInt(body.instructions[@backingInt(set.value)].op.binary.lhs)));
                    for (body.instructions[i + 1 ..]) |later| switch (later.op) {
                        .local_store, .field_store, .borrow_store => return error.UnexpectedHandleWriteback,
                        else => {},
                    };
                },
                else => {},
            };
            if (std.mem.eql(u8, function.name, "update")) {
                try std.testing.expectEqual(@as(usize, 1), sets);
            } else {
                try std.testing.expectEqual(@as(usize, 0), sets);
                try std.testing.expectEqual(!std.mem.eql(u8, function.name, "terminal_index"), read != null);
            }
        }
        try std.testing.expectEqual(@as(usize, 3), functions);
    }
}

test "shared ordinary arrays allow inferred safe callbacks with captured owners" {
    var module = try Module.init(std.testing.allocator, "shared-safe-callback.nov",
        \\let invoke:(callback:()->uint)->uint=callback()
        \\let main:()={let mut a:[]mut int=[1]
        \\let read=(){@len(a)}
        \\loop x in a {@print(invoke(read),x)}
        \\let nested=(){loop x in a {@print(read(),x)}}
        \\nested()}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

test "shared ordinary arrays focused clone slice clear and concatenation regressions" {
    try testExplicitCloneBoundaries(std.testing.allocator);
    try testClearPlaces(std.testing.allocator);
    try testArrayConcatenation(std.testing.allocator);
    try testAutomaticMethodDereference(std.testing.allocator, false);
    try testAutomaticMethodDereference(std.testing.allocator, true);
    var module = try Module.init(std.testing.allocator, "shared-array-slice.nov", "let slice:(a:[][]int)->uint={let view=a[0..1]\n@len(view)}");
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var slices: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| {
            try std.testing.expect(instruction.op != .array_clone);
            try std.testing.expect(instruction.op != .array_slice);
            if (instruction.op == .array_view_slice) slices += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 1), slices);
}

test "explicit clone boundaries do not insert topology destroying implicit copies under OOM" {
    try testExplicitCloneBoundaries(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testExplicitCloneBoundaries, .{});
}

test "array capability enforcement lowering and explicit clone under OOM" {
    try testArrayCapabilityEnforcement(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayCapabilityEnforcement, .{});
}

test "array capability enforcement readonly and binding regression matrix" {
    const prefixes = [_][]const u8{
        "let a=[1]", "let mut a:[]int=[1]", "let a:[]int=[1]", "let writable:[]mut int=[1]\nlet a=writable",
    };
    const mutations = [_][]const u8{ "a[0]=2", "a += [2]", "@clear(a)", "let p=&a[0]\np.*=2", "loop &item in a {item.*=2}" };
    for (prefixes) |prefix| for (mutations) |mutation| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f:()={{\n{s}\n{s}\n}}", .{ prefix, mutation });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "readonly-array-matrix.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(Module.Diagnostic.Tag.immutable_assignment, module.diagnostics.items[0].tag);
        try std.testing.expect(!result.lowering_complete);
    };
    for ([_][]const u8{
        "let a=[1]\nlet f:()={a[0]=2}",
        "let mut a:[]int=[1]\nlet f:()={a += [2]}",
        "let f:()={let a=[1]\nlet mut b=a\n}",
        "let f:(a:[]int)={a[0]=2}",
        "let f:(a:[]int)={a += [2]}",
        "let f:(a:[]int)={@clear(a)}",
        "let f:()={let a:[]mut int=[1]\na=[2]}",
        "let f:()={let a:[]mut int=[1]\nlet p=&a\np.*=[2]}",
        "let R=struct{a:[]mut int,}\nlet f:(r:R)={r.a=[2]}",
        "let R=struct{a:[]int,}\nlet f:()={let mut r=R.[a=[1]]\nr.a[0]=2}",
        "let R=struct{a:[]int,}\nlet f:()={let mut r=R.[a=[1]]\nr.a += [2]}",
        "let R=struct{a:[]int,}\nlet f:()={let mut r=R.[a=[1]]\n@clear(r.a)}",
        "let source:()->[]int=[1]\nlet f:()={let mut a=source()\n}",
        "let f:(a:[][]int,b:[][]mut int)={let c=a+b\n}",
        "let f:(a:[][]int)={let b:[]mut []mut int=@clone(a)\n}",
        "let f:()={let a=[1]\nlet x:@TypeOf({let mut b=a\nb})=[]\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "bad-array-capability.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!result.lowering_complete);
    }
}

fn testExtremumFrontend(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "extremum.nov",
        \\let R=struct{n:int,@[operator(.less_than)]
        \\let before:(a:R,b:R)->bool=a.n<b.n
        \\}
        \\let value:(n:int)->R=R.[n=n]
        \\let small:()->i8=@min(1,2)
        \\let empty:()->int=@max([])
        \\let main:()={
        \\let a=@min(3,1,2)
        \\let b=@max(1,2.5)
        \\let c=@min([3,1])
        \\let d=@min(value(2),value(1),value(3))
        \\let e=@max([value(2),value(1)])
        \\let q:@TypeOf(@min(@as([]int,[])))=a
        \\let r:@TypeOf(@max(value(1),value(2)))=d
        \\@print(a,b,c,d,e,q,r,small())
        \\}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) for (module.diagnostics.items) |diagnostic| std.debug.print("extremum: {any} at {s}\n", .{ diagnostic.tag, module.sourceSlice(diagnostic.span).? });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var count: usize = 0;
    var custom: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions, 0..) |instruction, index| {
            if (instruction.op != .extremum) continue;
            const operation = instruction.op.extremum;
            count += 1;
            if (operation.comparator != null) custom += 1;
            try std.testing.expectEqual(operation.array, operation.args.len == 1);
            for (operation.args) |arg| try std.testing.expect(@backingInt(arg) < index);
            if (!operation.array) for (operation.args[1..], operation.args[0 .. operation.args.len - 1]) |later, earlier| {
                try std.testing.expect(@backingInt(earlier) < @backingInt(later));
            };
        }
    }
    try std.testing.expectEqual(@as(usize, 7), count);
    try std.testing.expectEqual(@as(usize, 2), custom);
}

test "extremum frontend exact inference snapshots queries and lowering under OOM" {
    try testExtremumFrontend(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testExtremumFrontend, .{});
}

test "extremum frontend rejects arity inexact operands and unavailable self order" {
    for ([_][]const u8{
        "@min()",                     "@max(1)",             "@min(true,false)",      "@max(\"a\",\"b\")",
        "@min(@as(i8,1),@as(i16,2))", "@max([1],[2])",       "@min(R.[n=1],R.[n=2])", "@min(M.[n=1],M.[n=2])",
        "@min(@as([]bool,[]))",       "@min(@as(i8,1),128)",
    }) |expression_source| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let R=struct{{n:int,let less_than:(a:R,b:R)->bool=true\n}}\n" ++
            "let M=struct{{n:int,@[operator(.less_than)]\nlet mixed:(a:M,b:int)->bool=true\n}}\n" ++
            "let main:()={{let x={s}\n}}", .{expression_source});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "extremum-invalid.nov", source);
        defer module.deinit();
        if (module.hasErrors()) std.debug.print("invalid extremum fixture {s}: parse={any}, diagnostics={any}\n", .{ source, module.source.ast.errors, module.diagnostics.items });
        try std.testing.expect(!module.hasErrors());
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
    }
}

test "default frontend emits approved primitive array range and declared field values" {
    var module = try Module.init(std.testing.allocator, "default-values.nov",
        \\let S=struct{n:int=7,items:[]int=[3],}
        \\let main:()={
        \\let a=@default(bool)
        \\let b=@default(i8)
        \\let c=@default(u64)
        \\let native=@default(int)
        \\let unsigned=@default(uint)
        \\let d=@default(f32)
        \\let e=@default(f64)
        \\let f=@default(rune)
        \\let g=@default(str)
        \\let h=@default([]()->int)
        \\let i=@default(..u8)
        \\let j=@default(S)
        \\}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var scalars: usize = 0;
    var arrays: usize = 0;
    var ranges: usize = 0;
    var records: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .constant => |id| {
                const constant = result.ir.constants.items[@backingInt(id)];
                switch (constant.value) {
                    .boolean => |v| {
                        try std.testing.expect(!v);
                        scalars += 1;
                    },
                    .signed_integer => |v| {
                        if (v == 0) scalars += 1;
                    },
                    .unsigned_integer => |v| {
                        try std.testing.expectEqual(@as(u64, 0), v);
                        scalars += 1;
                    },
                    .float_bits => |v| {
                        try std.testing.expectEqual(@as(u64, 0), v);
                        scalars += 1;
                    },
                    .rune => |v| {
                        try std.testing.expectEqual(@as(u21, 0), v);
                        scalars += 1;
                    },
                    .string => |v| {
                        try std.testing.expectEqualStrings("", v);
                        scalars += 1;
                    },
                    else => {},
                }
            },
            .array_literal => |values| {
                if (values.len == 0) arrays += 1;
            },
            .range_init => |range| {
                try std.testing.expect(!range.inclusive);
                try std.testing.expectEqual(range.start, range.end);
                const zero = body.instructions[@backingInt(range.start)].op.constant;
                try std.testing.expectEqual(@as(u64, 0), result.ir.constants.items[@backingInt(zero)].value.unsigned_integer);
                ranges += 1;
            },
            .record_init => |fields| {
                try std.testing.expectEqual(@as(usize, 2), fields.len);
                const n = body.instructions[@backingInt(fields[0])].op.constant;
                try std.testing.expectEqual(@as(i64, 7), result.ir.constants.items[@backingInt(n)].value.signed_integer);
                records += 1;
            },
            .call => return error.UnexpectedDefaultCall,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 10), scalars);
    try std.testing.expectEqual(@as(usize, 1), arrays);
    try std.testing.expectEqual(@as(usize, 1), ranges);
    try std.testing.expectEqual(@as(usize, 1), records);
}

test "default frontend factories override fields and demand bodies only for runtime use" {
    for ([_]bool{ false, true }) |runtime| {
        const prefix =
            \\let mut count=0
            \\let S=struct{n:int=7,
            \\@[default]
            \\let create:()->S={count+=1
            \\.[n=9]}
            \\}
            \\let E=enum{a,b,
            \\@[default]
            \\let create:()->E=.b
            \\}
            \\let U=union{value:int,empty,
            \\@[default]
            \\let create:()->U=.value[4]
            \\}
            \\let main:()={
        ;
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, if (runtime)
            "\nlet s=@default(S)\nlet e=@default(E)\nlet u=@default(U)\n}"
        else
            "\nlet s:@TypeOf(@default(S))=S.[]\nlet e:@TypeOf(@default(E))=E.a\nlet u:@TypeOf(@default(U))=.value[0]\n}" });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "default-demand.nov", source);
        defer module.deinit();
        errdefer for (module.diagnostics.items) |diagnostic| {
            std.debug.print("default demand runtime={any}: {s} at {d}\n", .{ runtime, @tagName(diagnostic.tag), diagnostic.span.start });
        };
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
        var calls: usize = 0;
        var factories: usize = 0;
        var stores: usize = 0;
        for (result.ir.functions.items) |function| {
            if (function.body) |body| {
                if (std.mem.indexOf(u8, function.name, "create") != null) factories += 1;
                for (body.instructions) |instruction| switch (instruction.op) {
                    .call => |call| {
                        try std.testing.expectEqual(@as(usize, 0), call.args.len);
                        const callee = body.instructions[@backingInt(call.callee)].op.function_ref;
                        try std.testing.expect(result.ir.functions.items[@backingInt(callee)].body != null);
                        calls += 1;
                    },
                    .local_store => |store| {
                        if (body.instructions[@backingInt(store.slot)].op == .global_slot) stores += 1;
                    },
                    else => {},
                };
            }
        }
        try std.testing.expectEqual(@as(usize, if (runtime) 3 else 0), calls);
        try std.testing.expectEqual(@as(usize, if (runtime) 3 else 0), factories);
        try std.testing.expectEqual(@as(usize, if (runtime) 1 else 0), stores);
    }
}

test "default frontend full source TypeOf completes field defaults in either declaration order" {
    for ([_][]const u8{
        "let S=struct{n:int=7,}\nlet Holder=struct{value:@TypeOf(@default(S)),}\n",
        "let Holder=struct{value:@TypeOf(@default(S)),}\nlet S=struct{n:int=7,}\n",
    }) |prefix| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, "let main:()={let holder=Holder.[value=@default(S)]\n}" });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "default-order.nov", source);
        defer module.deinit();
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
    }
}

test "default frontend rejects unavailable defaults and wrong arity in values and queries" {
    for ([_][]const u8{
        "@default()",        "@default(int,int)", "@default(void)", "@default(type)",
        "@default(()->int)", "@default(&int)",    "@default(S)",    "@default(E)",
        "@default(U)",
    }) |expression| {
        for ([_]bool{ false, true }) |query| {
            const source = try std.fmt.allocPrint(std.testing.allocator, "let S=struct{{n:int,}}\nlet E=enum{{a,}}\nlet U=union{{a:int,}}\nlet main:()={{let value:@TypeOf({s})=0\n}}", .{expression});
            defer std.testing.allocator.free(source);
            const direct = try std.mem.concat(std.testing.allocator, u8, &.{ "let S=struct{n:int,}\nlet E=enum{a,}\nlet U=union{a:int,}\nlet main:()={let value=", expression, "\n}" });
            defer std.testing.allocator.free(direct);
            var module = try Module.init(std.testing.allocator, "default-invalid.nov", if (query) source else direct);
            defer module.deinit();
            errdefer for (module.diagnostics.items) |diagnostic| {
                std.debug.print("default invalid {s} query={any}: {s}\n", .{ expression, query, @tagName(diagnostic.tag) });
            };
            try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
            var result = Lowering.lower(&module) catch |err| switch (err) {
                error.InvalidModule => {
                    try std.testing.expect(module.hasErrors());
                    continue;
                },
                else => return err,
            };
            defer result.deinit();
            try std.testing.expect(module.hasErrors());
            try std.testing.expect(!result.lowering_complete);
            var found = false;
            for (module.diagnostics.items) |diagnostic| {
                const expected: Module.Diagnostic.Tag = if (std.mem.eql(u8, expression, "@default(type)") or std.mem.eql(u8, expression, "@default(&int)")) .unsupported_type else if (std.mem.startsWith(u8, expression, "@default()") or std.mem.eql(u8, expression, "@default(int,int)")) .argument_count_mismatch else .no_default_value;
                if (diagnostic.tag == expected) found = true;
            }
            try std.testing.expect(found);
        }
    }
}

test "default frontend read only validation preserves original IR and declaration state" {
    var module = try Module.init(std.testing.allocator, "default-readonly.nov",
        \\let S=struct{n:int=7,}
        \\let R=struct{n:int,
        \\@[default]
        \\let create:()->R=missing
        \\}
        \\let main:()={let s:@TypeOf(@default(S))=S.[]
        \\let r:@TypeOf(@default(R))=R.[n=1]
        \\}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    const node = module.source.ast.declFunction(module.getDeclaration(module.lookup("main").?).?.node).?.body;
    const declarations = module.declarations.items.len;
    const types = result.ir.types.items.len;
    const constants = result.ir.constants.items.len;
    const functions = result.ir.functions.items.len;
    var checked: usize = 0;
    var validation = try QueryValidation.init(&result.ir);
    defer validation.deinit();
    for (result.ir.types.items, 0..) |ty, index| {
        if (ty != .record or ty.record.anonymous != .none) continue;
        const fields = ty.record.fields;
        try std.testing.expect(try validation.defaultType(&module, node, @fromBackingInt(@intCast(index))));
        try std.testing.expectEqualSlices(Ir.Field, fields, result.ir.types.items[index].record.fields);
        checked += 1;
    }
    try std.testing.expectEqual(@as(usize, 2), checked);
    try std.testing.expectEqual(declarations, module.declarations.items.len);
    try std.testing.expectEqual(types, result.ir.types.items.len);
    try std.testing.expectEqual(constants, result.ir.constants.items.len);
    try std.testing.expectEqual(functions, result.ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), validation.ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    for (result.ir.functions.items) |function| {
        if (std.mem.indexOf(u8, function.name, "create") != null) try std.testing.expect(function.body == null);
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .call, .capture_cell, .capture_value, .borrow_store => return error.UnexpectedDefaultQueryEffect,
            else => {},
        };
    }
}

test "default frontend imported factories require public visibility" {
    for ([_]bool{ false, true }) |public| {
        var comp = Compilation.init(std.testing.allocator);
        defer comp.deinit();
        const root = try comp.addSource("/app/main.nov", "let lib=@import(\"lib.nov\")\nlet main:()={let value=@default(lib.S)\n}");
        const source = try std.mem.concat(std.testing.allocator, u8, &.{
            "@[public]\nlet S=struct{n:int=7,\n", if (public) "@[public]\n" else "", "@[default]\nlet create:()->S=.[n=9]\n}",
        });
        defer std.testing.allocator.free(source);
        const library = try comp.addSource("/app/lib.nov", source);
        const module = comp.getModule(root).?;
        const local = module.lookup("lib").?;
        try comp.imports.append(std.testing.allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
        try comp.prepareSemantics();
        var result = try Lowering.lowerCompilation(&comp);
        defer result.deinit();
        try std.testing.expectEqual(!public, comp.hasErrors());
        try std.testing.expectEqual(public, result.lowering_complete);
        if (public) {
            try result.ir.verify();
            var calls: usize = 0;
            for (result.ir.functions.items) |function| {
                const body = function.body orelse continue;
                for (body.instructions) |instruction| if (instruction.op == .call) {
                    const callee = body.instructions[@backingInt(instruction.op.call.callee)].op.function_ref;
                    try std.testing.expect(result.ir.functions.items[@backingInt(callee)].body != null);
                    calls += 1;
                };
            }
            try std.testing.expectEqual(@as(usize, 1), calls);
        } else {
            try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_default_signature, module.diagnostics.items[0].tag);
        }
    }
}

test "default frontend rejects captured owner callbacks in direct defaults and generic take" {
    const prefix =
        \\let noop:()={}
        \\let mut callback:()=noop
        \\let S=struct{n:int=7,
        \\@[default]
        \\let create:()->S={callback()
        \\.[]}
        \\}
        \\let replace:(dst:&mut `T,src:`T)->`T={let old=dst.*
        \\dst.*=src
        \\old}
        \\let take:(dst:&mut `T)->`T=replace(dst,@default(`T))
        \\let main:()={let mut items=[S.[]]
        \\callback=(){@clear(items)}
    ;
    for ([_][]const u8{
        "\nlet loan=&items[0]\nlet value=@default(S)\n@println(loan.n)\n}",
        "\nlet value=take(&items[0])\n}",
    }) |suffix| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, suffix });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "default-captured-owner.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!result.lowering_complete);
        var conflict = false;
        for (module.diagnostics.items) |diagnostic| {
            if (diagnostic.tag == .borrow_conflict) conflict = true;
        }
        try std.testing.expect(conflict);
    }
}

fn testDefaultFrontendAllocations(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "default-oom.nov",
        \\let S=struct{n:int=7,}
        \\let Holder=struct{value:@TypeOf(@default(S)),}
        \\let R=struct{@[default]
        \\let create:()->R=.[]
        \\}
        \\let main:()={let h=Holder.[value=@default(S)]
        \\let r=@default(R)
        \\let a=@default([]int)
        \\}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

test "default frontend cleans up exhaustive focused allocation failures" {
    try testDefaultFrontendAllocations(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testDefaultFrontendAllocations, .{});
}

fn testIndexedRecordRefFields(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "indexed-record-ref-fields.nov",
        \\let Inner=struct{items:[]mut int,rows:[][]mut int,}
        \\let Holder=struct{inner:Inner,}
        \\let update:(p:&mut Holder)={p.inner.items[0]=2
        \\p.*.inner.items[0]+=3
        \\p.inner.items[0]-=1
        \\p.*.inner.items[0]*=2
        \\p.inner.items[0]/=2
        \\p.*.inner.items[0]%=3
        \\p.inner.rows[0]+=[4]
        \\@clear(p.*.inner.rows[0])}
        \\let readonly:(p:&Holder)={p.*.inner.items[0]=2
        \\p.inner.items[0]+=3
        \\p.*.inner.rows[0]+=[4]
        \\@clear(p.inner.rows[0])}
        \\let local:()={let h=Holder.[inner=Inner.[items=[1],rows=[[2]]]]
        \\let p=&h
        \\p.inner.items[0]=5
        \\@clear(p.inner.rows[0])}
    );
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("indexed record refs: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var sets: usize = 0;
    var extends: usize = 0;
    var clears: usize = 0;
    var loans: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .array_set => sets += 1,
            .array_extend => extends += 1,
            .array_clear => clears += 1,
            .borrow_start => loans += 1,
            .field_store, .borrow_store => return error.UnexpectedHandleWriteback,
            .array_clone, .value_clone => return error.UnexpectedImplicitClone,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 9), sets);
    try std.testing.expectEqual(@as(usize, 2), extends);
    try std.testing.expectEqual(@as(usize, 3), clears);
    // Only the source-level whole-record reference creates a loan.
    try std.testing.expectEqual(@as(usize, 1), loans);
}

test "indexed record ref fields frontend and allocation failures" {
    try testIndexedRecordRefFields(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIndexedRecordRefFields, .{});
}

test "indexed record ref fields preserve capability loan alias and callback rejections" {
    const prefix = "let Holder=struct{items:[]mut int,rows:[][]mut int,}\n";
    for ([_][]const u8{
        "let Holder=struct{items:[]int,}\nlet f:(p:&mut Holder)={p.items[0]=2}",
        "let Holder=struct{items:[]int,}\nlet f:(p:&Holder)={p.*.items[0]+=2}",
        "let Holder=struct{rows:[][]int,}\nlet f:(p:&mut Holder)={@clear(p.rows[0])}",
        "let f:(p:&[]mut int)={p[0]=2}",
        "let f:(p:&mut []mut int)={p[0]+=2}",
        prefix ++ "let f:(p:&Holder)={p.items=[2]}",
        prefix ++ "let f:(p:&mut Holder)={let q=&p.items[0]\nq.*=2}",
        prefix ++ "let f:(p:&mut Holder)={let q=&p.*.items\n}",
        prefix ++ "let f:(p:&Holder)={let escaped=p\n}",
        prefix ++ "let f:(p:&Holder)={let callback=(){p.items[0]=2}\ncallback()}",
        prefix ++ "let f:()={let mut h=Holder.[items=[1],rows=[[2]]]\nlet view=h.items[0..1]\nlet p=&h\np.items[0]=2\n@println(view)}",
        prefix ++ "let f:()={let mut h=Holder.[items=[1],rows=[[2]]]\nlet element=&h.items[0]\nlet p=&h\np.*.items[0]+=2\n@println(element.*)}",
        prefix ++ "let f:()={let mut h=Holder.[items=[1],rows=[[2]]]\nlet alias=h.items\nlet element=&alias[0]\nlet p=&h\np.items[0]=2\n@println(element.*)}",
        prefix ++ "let f:()={let mut h=Holder.[items=[1],rows=[[2]]]\nlet alias=h.rows[0]\nlet element=&alias[0]\nlet p=&h\n@clear(p.rows[0])\n@println(element.*)}",
        prefix ++ "let f:(p:&Holder)={let callback=(){@clear(p.rows[0])}\ncallback()}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "indexed-record-ref-invalid.nov", source);
        defer module.deinit();
        errdefer std.debug.print("indexed record ref invalid: {s}\n{any}\n", .{ source, module.diagnostics.items });
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var result = Lowering.lower(&module) catch |err| switch (err) {
            error.InvalidModule => {
                try std.testing.expect(module.hasErrors());
                continue;
            },
            else => return err,
        };
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!result.lowering_complete);
    }
}

test "indexed record ref fields snapshot handles before index and RHS effects" {
    for ([_][]const u8{ "p", "p.*" }) |base| {
        for ([_][]const u8{ "=", "+=", "-=", "*=", "/=", "%=", "extend", "clear" }) |operation| {
            const clear = std.mem.eql(u8, operation, "clear");
            const extend = std.mem.eql(u8, operation, "extend");
            const field = if (clear or extend) "rows" else "items";
            const source = try std.fmt.allocPrint(std.testing.allocator,
                \\let Inner=struct{{items:[]mut int,rows:[][]mut int,}}
                \\let Holder=struct{{inner:Inner,}}
                \\let update:(p:&mut Holder)={{{s}{s}.inner.{s}[{{{s}.inner.{s}=[]
                \\0}}]{s}{s}{s}}}
            , .{
                if (clear) "@clear(" else "",                        base,                    field,                                                                              base, field,
                if (clear) ")" else if (extend) "+=" else operation, if (clear) "" else "{ ", if (clear) "" else if (extend) "p.inner.rows=[]\n[3]}" else "p.inner.items=[]\n3}",
            });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "indexed-record-ref-snapshot.nov", source);
            defer module.deinit();
            errdefer std.debug.print("indexed record snapshot: {s}\n{any}\n", .{ source, module.diagnostics.items });
            try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
            var result = try Lowering.lower(&module);
            defer result.deinit();
            try std.testing.expect(!module.hasErrors());
            try std.testing.expect(result.lowering_complete);
            try result.ir.verify();
            var mutations: usize = 0;
            for (result.ir.functions.items) |function| {
                const body = function.body orelse continue;
                var stores: [2]usize = undefined;
                var store_count: usize = 0;
                var read: ?usize = null;
                for (body.instructions, 0..) |instruction, i| switch (instruction.op) {
                    .borrow_start, .array_loan => return error.UnexpectedNewLoan,
                    .array_clone, .value_clone => return error.UnexpectedImplicitClone,
                    .field_store => return error.UnexpectedHandleWriteback,
                    .borrow_store => {
                        try std.testing.expect(store_count < stores.len);
                        stores[store_count] = i;
                        store_count += 1;
                    },
                    .array_index => |index| {
                        read = i;
                        try std.testing.expect(@backingInt(index.array) < stores[0]);
                        try std.testing.expect(stores[0] < @backingInt(index.index));
                    },
                    .array_set, .array_extend, .array_clear => {
                        mutations += 1;
                        try std.testing.expectEqual(@as(usize, if (clear) 1 else 2), store_count);
                        if (instruction.op == .array_set) {
                            const set = instruction.op.array_set;
                            try std.testing.expect(body.instructions[@backingInt(set.array)].op == .field_read);
                            try std.testing.expect(@backingInt(set.array) < stores[0]);
                            try std.testing.expect(stores[0] < @backingInt(set.index));
                            try std.testing.expect(stores[1] < @backingInt(set.value));
                            if (!std.mem.eql(u8, operation, "=")) {
                                const old = body.instructions[read.?].op.array_index;
                                try std.testing.expectEqual(old.array, set.array);
                                try std.testing.expectEqual(old.index, set.index);
                                try std.testing.expect(read.? < stores[1]);
                            }
                        } else if (extend) {
                            try std.testing.expectEqual(read.?, @as(usize, @backingInt(instruction.op.array_extend.array)));
                            try std.testing.expect(read.? < stores[1]);
                        } else {
                            const target = instruction.op.array_clear.target;
                            try std.testing.expect(target == .slot);
                            try std.testing.expectEqual(read.?, @as(usize, @backingInt(body.instructions[@backingInt(target.slot)].op.local_slot)));
                            try std.testing.expectEqual(@as(usize, 0), instruction.op.array_clear.path.len);
                        }
                        for (body.instructions[i + 1 ..]) |later| switch (later.op) {
                            .borrow_store, .field_store => return error.UnexpectedHandleWriteback,
                            else => {},
                        };
                    },
                    else => {},
                };
            }
            try std.testing.expectEqual(@as(usize, 1), mutations);
        }
    }
}

test "field autoderef reads writes nested paths and snapshots" {
    var module = try Module.init(std.testing.allocator, "field-autoderef.nov",
        \\let Inner=struct{n:int,items:[]mut int,}
        \\let R=struct{inner:Inner,}
        \\let read:(p:&R)->int=p.inner.n
        \\let update:(p:&mut R)={p.inner.n=2
        \\p.inner.n+=3
        \\p.inner.items+=[4]
        \\@clear(p.inner.items)
        \\p.*.inner.n+=1}
        \\let f:()={let mut r=R.[inner=Inner.[n=1,items=[2]]]
        \\let p=&r
        \\let before=p.inner
        \\let items=p.inner.items
        \\p.inner.n+=2
        \\@clear(p.inner.items)
        \\@println(before.n,items,p.inner.n)}
        \\let readonly:()={let r=R.[inner=Inner.[n=1,items=[2]]]
        \\let p=&r
        \\@println(p.inner.n,p.inner.items[0],@len(p.inner.items))}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var stores: usize = 0;
    var clears: usize = 0;
    var snapshots: usize = 0;
    var extends: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .borrow_store => |store| {
                try std.testing.expectEqual(@as(usize, 2), store.path.len);
                stores += 1;
            },
            .array_clear => |clear| {
                try std.testing.expect(clear.target == .borrow);
                try std.testing.expectEqual(@as(usize, 2), clear.path.len);
                clears += 1;
            },
            .array_clone => snapshots += 1,
            .array_extend => extends += 1,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 4), stores);
    try std.testing.expectEqual(@as(usize, 2), clears);
    try std.testing.expectEqual(@as(usize, 0), snapshots);
    try std.testing.expectEqual(@as(usize, 1), extends);
}

test "field autoderef callable fields select before argument effects without receivers" {
    var module = try Module.init(std.testing.allocator, "field-autoderef-call.nov",
        \\let R=struct{callback:(int)->int,}
        \\let Z=struct{callback:()->int,}
        \\let second:(n:int)->int=n+1
        \\let readonly:(p:&R)->int=p.callback(3)
        \\let zero:(p:&Z)->int=p.callback()
        \\let implicit:(p:&mut R)->int=p.callback({p.callback=second
        \\4})
        \\let explicit:(p:&mut R)->int=p.*.callback({p.*.callback=second
        \\4})
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var calls: usize = 0;
    var snapshots: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        var store: ?usize = null;
        for (body.instructions, 0..) |instruction, i| switch (instruction.op) {
            .borrow_store => store = i,
            .call => |call| {
                calls += 1;
                const selection = body.instructions[@backingInt(call.callee)];
                try std.testing.expect(selection.op == .field_read);
                const base = body.instructions[@backingInt(selection.op.field_read.base)];
                try std.testing.expect(base.op == .borrow_read);
                const signature = result.ir.getType(selection.ty).?.function;
                try std.testing.expectEqual(signature.params.len, call.args.len);
                try std.testing.expectEqual(@as(usize, if (std.mem.eql(u8, function.name, "zero")) 0 else 1), call.args.len);
                if (store) |mutation| {
                    snapshots += 1;
                    try std.testing.expect(@backingInt(call.callee) < mutation);
                    try std.testing.expect(mutation < @backingInt(call.args[0]));
                    try std.testing.expect(@backingInt(call.args[0]) < i);
                }
            },
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 4), calls);
    try std.testing.expectEqual(@as(usize, 2), snapshots);
}

test "field autoderef TypeOf agrees without emitting effects" {
    var module = try Module.init(std.testing.allocator, "field-autoderef-query.nov",
        \\let R=struct{n:int,items:[]mut int,}
        \\let f:(p:&mut R)={let n:@TypeOf(p.n)=1
        \\let items:@TypeOf(p.items)=[2]
        \\let explicit:@TypeOf(p.*.n)=n
        \\let write:@TypeOf({p.n=2})={}
        \\let add:@TypeOf({p.n+=2})={}
        \\let clear:@TypeOf(@clear(p.items))={}
        \\@println(n,items,explicit)}
        \\let read:(p:&R)={let n:@TypeOf(p.n)=1
        \\@println(n)}
    );
    defer module.deinit();
    errdefer for (module.diagnostics.items) |diagnostic| {
        std.debug.print("field query: {s} at {d}\n", .{ @tagName(diagnostic.tag), diagnostic.span.start });
    };
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .borrow_read, .borrow_store, .reference_load, .array_clear => return error.UnexpectedQueryEffect,
            else => {},
        };
    }
}

test "field autoderef rejects readonly writes conflicts and reference expansion" {
    const prefix = "let R=struct{n:int,items:[]int,}\n";
    for ([_][]const u8{
        prefix ++ "let f:(p:&R)={p.n=2}",
        prefix ++ "let f:(p:&R)={p.n+=2}",
        prefix ++ "let f:(p:&R)={@clear(p.items)}",
        prefix ++ "let f:()={let mut r=R.[n=1,items=[2]]\nlet mut p:&R=&r\np.n=2}",
        prefix ++ "let f:(p:&R)={let q:@TypeOf({p.n=2})={}\n}",
        prefix ++ "let f:(p:&R)={let q:@TypeOf({p.n+=2})={}\n}",
        prefix ++ "let f:(p:&R)={let q:@TypeOf(@clear(p.items))={}\n}",
        prefix ++ "let f:(p:&R)->int=p.missing",
        prefix ++ "let f:(p:&R)={let q:@TypeOf(p.missing)=1\n}",
        prefix ++ "let f:()={let mut r=R.[n=1,items=[2]]\nlet p=&r\nr.n=3\n@println(p.n)}",
        prefix ++ "let f:()={let mut r=R.[n=1,items=[2]]\nlet p=&r\n@println(r.n,p.n)}",
        prefix ++ "let f:()={let mut r=R.[n=1,items=[2]]\nlet p=&r\nlet q=&p.items\n}",
        prefix ++ "let f:(p:&R)={let escaped=p\n}",
        "let f:(p:&mut []int)={p[0]=2}",
        "let f:(p:&[]int)->int=p[0]",
        "let f:(p:&[]int)->int=@len(p)",
        "let f:(p:&mut []int)={@clear(p)}",
        "let f:(p:&[]int)={let q:@TypeOf(p[0])=1\n}",
        "let f:(p:&[]int)={let q:@TypeOf(@len(p))=1\n}",
        "let f:(p:&mut []int)={let q:@TypeOf(@clear(p))={}\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "field-autoderef-invalid.nov", source);
        defer module.deinit();
        errdefer std.debug.print("field autoderef invalid source: {s}\n", .{source});
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var result = Lowering.lower(&module) catch |err| switch (err) {
            error.InvalidModule => {
                try std.testing.expect(module.hasErrors());
                continue;
            },
            else => return err,
        };
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!result.lowering_complete);
    }
}

fn testClearPlaces(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "clear-places.nov",
        \\let R=struct{bytes:[]mut u8,}
        \\let S=struct{inner:R,}
        \\let mut global=[1]
        \\let mutate:(self:&mut R)={@clear(self.*.bytes)}
        \\let whole:(self:&mut []mut int)={@clear(self.*)}
        \\let f:()={let mut a=[1,2]
        \\let mut r=S.[inner=R.[bytes=[1]]]
        \\let mut nested:[]mut []mut int=[[1],[2]]
        \\@clear(a)
        \\@clear(global)
        \\@clear(r.inner.bytes)
        \\@clear(nested[{nested=[[3]]
        \\    0}])}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();

    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var clears: usize = 0;
    var borrows: usize = 0;
    var nested_paths: usize = 0;
    var writebacks: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .array_clear => |clear| {
                clears += 1;
                if (clear.target == .borrow) borrows += 1;
                if (clear.path.len == 2) nested_paths += 1;
            },
            .array_set => writebacks += 1,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 6), clears);
    try std.testing.expectEqual(@as(usize, 2), borrows);
    try std.testing.expectEqual(@as(usize, 1), nested_paths);
    try std.testing.expectEqual(@as(usize, 0), writebacks);
}

test "clear writable places retain paths capabilities and index snapshots under OOM" {
    try testClearPlaces(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testClearPlaces, .{});
}

test "clear TypeOf validates places without mutations index evaluation loans or captures" {
    var module = try Module.init(std.testing.allocator, "clear-query.nov",
        \\let mut global=[1]
        \\let index:()->int=0
        \\let f:()={let mut a=[1]
        \\let mut nested:[]mut []mut int=[[1]]
        \\let p=&a[0]
        \\let query:@TypeOf(@clear(a))={}
        \\let other:@TypeOf(@clear(nested[index()]))={}
        \\let read=(){let q:@TypeOf(@clear(global))={}
        \\    let local:@TypeOf(@clear(nested[0]))={}
        \\}
        \\@println(p.*)
        \\read()}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var calls: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .array_clear, .capture_cell, .capture_value, .array_set => return error.UnexpectedQueryEffect,
            .call => calls += 1,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 1), calls);
}

test "clear rejects immutable nonarray temporary and bare reference operands" {
    for ([_][]const u8{
        "let f:()={let a=[1]\n@clear(a)}",
        "let a=[1]\nlet f:()={@clear(a)}",
        "let f:()={let mut n=1\n@clear(n)}",
        "let f:()={@clear([1])}",
        "let f:()={let mut a=[1]\nlet p=&a\n@clear(p)}",
        "let f:(p:&[]int)={@clear(p.*)}",
        "let f:()={@clear()}",
        "let f:()={let mut a=[1]\n@clear(a,a)}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "clear-invalid.nov", source);
        defer module.deinit();
        var result = try Lowering.lower(&module);
        defer result.deinit();
        errdefer std.debug.print("clear invalid source: {s}\n", .{source});
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!result.lowering_complete);
    }
    for ([_][]const u8{
        "let f:()={let a=[1]\nlet q:@TypeOf(@clear(a))={}}",
        "let f:()={let mut n=1\nlet q:@TypeOf(@clear(n))={}}",
        "let f:()={let q:@TypeOf(@clear([1]))={}}",
        "let f:(p:&mut []int)={let q:@TypeOf(@clear(p))={}}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "clear-query-invalid.nov", source);
        defer module.deinit();
        var result = Lowering.lower(&module) catch |err| switch (err) {
            error.InvalidModule => {
                try std.testing.expect(module.hasErrors());
                continue;
            },
            else => return err,
        };
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!result.lowering_complete);
    }
}

fn testGlobalStorage(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "global-storage.nov",
        \\let R=struct{items:[]mut int,n:int,}
        \\let mut count=1
        \\let mut items=[1,2]
        \\let mut record=R.[items=[3],n=4]
        \\let one:()->int=1
        \\let two:()->int=2
        \\let mut callback:()->int=one
        \\let mut text:str="a"+"b"
        \\let main:()->int={
        \\let read=()->int{count+callback()+items[0]+record.n}
        \\count+=1
        \\items[0]+=count
        \\items+=[3]
        \\record.n+=1
        \\record.items[0]=2
        \\callback=two
        \\text+="c"
        \\let query:@TypeOf({count=99
        \\items[0]=99
        \\record.n=99
        \\callback=one})={}
        \\read()}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("global storage: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var globals: usize = 0;
    var stores: usize = 0;
    var sets: usize = 0;
    var extensions: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .global_slot => globals += 1,
            .local_store, .field_store => stores += 1,
            .array_set => sets += 1,
            .array_extend => extensions += 1,
            .capture_value, .capture_cell => return error.UnexpectedGlobalCapture,
            else => {},
        };
    }
    try std.testing.expect(globals >= 6);
    try std.testing.expectEqual(@as(usize, 4), stores);
    try std.testing.expectEqual(@as(usize, 2), sets);
    try std.testing.expectEqual(@as(usize, 1), extensions);
}

test "global storage mutations callbacks live closures and readonly TypeOf under OOM" {
    try testGlobalStorage(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testGlobalStorage, .{});
}

fn testQualifiedGlobalStorage(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/globals/main.nov",
        \\let lib=@import("lib.nov")
        \\let main:()->int={
        \\lib.count+=1
        \\lib.items[0]=2
        \\lib.record.n+=1
        \\lib.record.items[0]+=1
        \\lib.callback=lib.two
        \\let query:@TypeOf({lib.count=99
        \\lib.record.n=99
        \\lib.items[0]=99})={}
        \\let read=()->int{lib.count+lib.callback()+lib.record.items[0]}
        \\read()}
    );
    const library = try comp.addSource("/globals/lib.nov",
        \\let R=struct{n:int,items:[]mut int,}
        \\@[public]
        \\let mut count=1
        \\@[public]
        \\let mut items=[1]
        \\@[public]
        \\let mut record=R.[n=1,items=[1]]
        \\@[public]
        \\let two:()->int=2
        \\@[public]
        \\let mut callback:()->int=two
    );
    const module = comp.getModule(root).?;
    const local = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });

    var result = try Lowering.lowerCompilation(&comp);
    defer result.deinit();
    if (comp.hasErrors()) for (comp.modules.items) |failed_module| std.debug.print("qualified globals: {any}\n", .{failed_module.diagnostics.items});
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var stores: usize = 0;
    for (result.ir.functions.items) |function| {
        for ((function.body orelse continue).instructions) |instruction| switch (instruction.op) {
            .local_store, .field_store => stores += 1,
            .capture_value, .capture_cell => return error.UnexpectedGlobalCapture,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 5), stores);
}

test "global storage qualified public mutations fields callbacks and TypeOf under OOM" {
    try testQualifiedGlobalStorage(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testQualifiedGlobalStorage, .{});
}

test "global storage cannot be borrowed or assigned through immutable declarations" {
    for ([_][]const u8{
        "let mut g=1\nlet f:()={let r=&g\n}",
        "let mut g=[1]\nlet f:()={let r=&g\n}",
        "let g=[1]\nlet f:()={g[0]=2}",
        "let g=1\nlet f:()={let v:@TypeOf({g=2})={}\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "global-storage-invalid.nov", source);
        defer module.deinit();

        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!result.lowering_complete);
    }
}

test "source range types lower aliases generics arrays closures fields and casts" {
    const source =
        \\let R=..u8
        \\let A=[]..u8
        \\let Holder=struct{value:R,}
        \\let Box:(T:type)->type=struct{value:T,}
        \\let identity:(r:..`T)->..`T=r
        \\let collect:(r:..`T)->[]..`T=[r]
        \\let take:(r:R)->R=r
        \\let main:()={
        \\let r:R=0..1
        \\let s=@as(..u8,0..=2)
        \\let a:A=collect(identity(take(r)))
        \\let h=Holder.[value=a[0]]
        \\let b=Box(..u8).[value=h.value]
        \\let closure:(..u8)->..u8=(x:..u8)->..u8 {let captured:R=b.value
        \\@println(captured)
        \\x}
        \\let result:R=closure(s)
        \\@println(@TypeOf(@as(u8,0)..1))
        \\@println(..u8)
        \\@println([]..u8)
        \\@println(result)
        \\@println(a)
        \\let text="ab"
        \\let end=1
        \\let sliced:str=text[..end]
        \\loop i in 0..1 {@println(i)}
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "source-range-types.nov", source);
    defer module.deinit();

    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("source range types: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    for ([_][]const u8{ "..u8", "[]..u8" }) |expected| {
        var found = false;
        for (result.ir.constants.items) |constant| {
            if (constant.value == .string and std.mem.eql(u8, constant.value.string, expected)) found = true;
        }
        try std.testing.expect(found);
    }
}

test "grouped range execution and TypeOf share soft defaults through std range toArray" {
    const allocator = std.testing.allocator;
    const range_source = try std.Io.Dir.cwd().readFileAlloc(std.testing.io, "lib/range.nov", allocator, .limited(1024 * 1024));
    defer allocator.free(range_source);
    for ([_]struct { expression: []const u8, child: []const u8 }{
        .{ .expression = "{0}..{2}", .child = "uint" },
        .{ .expression = "{{0}}..={{2}}", .child = "uint" },
        .{ .expression = "-{2}..{2}", .child = "int" },
        .{ .expression = "{-2}..={2}", .child = "int" },
        .{ .expression = "{9223372036854775808}..={9223372036854775809}", .child = "uint" },
        .{ .expression = "@as(u8,{0})..{2}", .child = "u8" },
        .{ .expression = "@as(..i16,{-2}..={3})", .child = "i16" },
    }) |case| {
        const source = try std.fmt.allocPrint(
            allocator,
            "let std=@import(\"std.nov\")\nlet main:()={{\n" ++
                "let r={s}\nlet same:@TypeOf({s})=r\nlet exact:..{s}=same\n" ++
                "let a=std.range.toArray({s})\nlet same_array:@TypeOf(std.range.toArray({s}))=a\nlet exact_array:[]{s}=same_array\n" ++
                "let context:[]i16=std.range.toArray({{0}}..{{2}})\n" ++
                "let query:@TypeOf(@as([]i16,std.range.toArray({{0}}..{{2}})))=context\n" ++
                "@println(same)\n@println(same_array)\n}}\n",
            .{ case.expression, case.expression, case.child, case.expression, case.expression, case.child },
        );
        defer allocator.free(source);
        var comp = Compilation.init(allocator);
        defer comp.deinit();
        const root_source = try comp.addSource("/grouped-range/main.nov", source);
        const std_source = try comp.addSource("/grouped-range/std.nov", "@[public]\nlet range=@import(\"range.nov\")\n");
        const range_module = try comp.addSource("/grouped-range/range.nov", range_source);
        comp.setRoot(root_source);
        for ([_]struct { owner: @TypeOf(root_source), name: []const u8, target: @TypeOf(root_source) }{
            .{ .owner = root_source, .name = "std", .target = std_source },
            .{ .owner = std_source, .name = "range", .target = range_module },
        }) |edge| {
            const owner = comp.getModule(edge.owner).?;
            const local = owner.lookup(edge.name).?;
            try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = edge.owner, .local = local }).?, .target = edge.target, .named = false, .span = owner.getDeclaration(local).?.name_span });
        }
        var result = try Lowering.lowerCompilation(&comp);
        defer result.deinit();
        for (comp.modules.items) |owner| for (owner.diagnostics.items) |diagnostic| {
            std.debug.print("grouped range {s}: {any} at {s}\n", .{ case.expression, diagnostic, owner.sourceSlice(diagnostic.span).? });
        };
        try std.testing.expect(!comp.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
    }
}

test "contextual range literals retain exact endpoints and generic result constraints" {
    const source =
        \\let SmallRange=..u8
        \\let Window=struct{bounds:SmallRange,}
        \\let toArray:(range:..`T)->[]`T={
        \\let mut result:[]mut `T=[]
        \\loop x in range {result += [x]}
        \\result}
        \\let negative:()->..i16=-2..=3
        \\let positive:()->..u8=0..=3
        \\let main:()={
        \\let bounds:SmallRange=0..=3
        \\let signed:..i16=-2..=3
        \\let cast=@as(..u8,1..3)
        \\let windows:[]Window=[Window.[bounds=1..5]]
        \\let results:[]i16=toArray(-2..=3)
        \\let empty:[]int=toArray(3..3)
        \\@assert(toArray(3..3)==@as([]int,[]))
        \\@assert(toArray(5..2)==@as([]int,[]))
        \\@assert(toArray(5..=2)==@as([]int,[]))
        \\let inferred=toArray(0..2)
        \\let exact:[]uint=inferred
        \\let typed=toArray(@as(i8,0)..2)
        \\let exact_typed:[]i8=typed
        \\loop _, index in "ab", 0.. {let exact_index:uint=index
        \\}
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "contextual-range.nov", source);
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();
    for (module.diagnostics.items) |diagnostic| std.debug.print("contextual range: {any} at {s}\n", .{ diagnostic, module.sourceSlice(diagnostic.span).? });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
}

test "source range types reject type values invalid children and runtime aliases" {
    for ([_][]const u8{
        "let main:()={let r=..u8\n}",
        "let main:()={let r:@TypeOf(..u8)=0..1\n}",
        "let R=0..1\nlet main:(r:R)={}",
        "let main:()={let r:..bool=false..true\n}",
        "let bad:(r:..`T)->..`T=r\nlet main:()={let r=bad(true)\n}",
        "let main:()={let r:..u8=@as(u16,0)..1\n}",
        "let main:()={let r:..u8=0..256\n}",
        "let main:()={let r:..u8=-1..2\n}",
        "let main:()={let r:..u8=0..@as(u16,1)\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "invalid-source-range.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!result.lowering_complete);
    }
}

test "float bodies defaults contextual literals control flow mutations and printing" {
    const source =
        \\let Box:(T:type)->type=struct{value:T,}
        \\let Record=struct{value:f32=1,}
        \\let take:(x:f32)->f32=x
        \\let main:()={
        \\let native=1.5
        \\let exact_native:float=native
        \\let mixed=1+2.5
        \\let exact_mixed:float=mixed
        \\let narrow:f32=0.1
        \\let round:f32=16777217
        \\let hex:f64=0x1.8p+2
        \\let integer:f32=0xff
        \\let grouped:f32=-{0.0}
        \\let arithmetic:f32=-{narrow+1}*2/3-4
        \\let array=[1,2.5]
        \\let exact_array:[]float=array
        \\let reverse=[2.5,1]
        \\let exact_reverse:[]float=reverse
        \\let nested=[[1],[2.5]]
        \\let exact_nested:[][]float=nested
        \\let contextual=[1,2.5,narrow]
        \\let exact_contextual:[]f32=contextual
        \\let later=if true {1} else {2.5}
        \\let exact_later:float=later
        \\let looped=loop {if false {break 1}
        \\break 2.5}
        \\let exact_looped:float=looped
        \\let exhausted=loop false {break 1} else {2.5}
        \\let exact_exhausted:float=exhausted
        \\let ranged=loop _ in 0..2 {break 1} else {2.5}
        \\let exact_ranged:float=ranged
        \\let returned:f32={if true {return}
        \\take(1)}
        \\let boxed=Box(f32).[value=1]
        \\let query:@TypeOf(narrow)=2
        \\let mut local:f32=1
        \\local+=2
        \\local-=0.5
        \\local*=2
        \\local/=3
        \\let loan=&local
        \\loan.* +=1
        \\let mut items:[]mut f32=[1,2]
        \\items[0]+=2
        \\items[0]-=1
        \\items[0]*=2
        \\items[0]/=3
        \\loop &item in items {item.* +=0.5}
        \\let mut record=Record.[]
        \\record.value+=2
        \\record.value-=1
        \\record.value*=2
        \\record.value/=3
        \\let r=&record
        \\r.*.value+=1
        \\@assert(narrow==1)
        \\@assert(narrow!=1)
        \\@assert(1<2.5)
        \\@assert(narrow<=1)
        \\@assert(narrow>1)
        \\@assert(narrow>=1)
        \\@assert(1.5 in [1,2])
        \\@assert(1 in [1.5,2])
        \\@assert(1.5 in [])
        \\@println(native,narrow,array,boxed,f32,f64,float,@TypeOf(narrow),"{narrow} {1 + 2.5}")
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "float-bodies.nov", source);
    defer module.deinit();
    for (module.source.ast.errors) |issue| std.debug.print("float parse: {any} at {s}\n", .{ issue, module.source.ast.tokenSlice(issue.token) });
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("float body diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var rounded = false;
    var negative_zero = false;
    for (sema.ir.constants.items) |constant| {
        if (constant.value != .float_bits or sema.ir.getType(constant.ty).?.float != 32) continue;
        rounded = rounded or constant.value.float_bits == @as(u32, @bitCast(@as(f32, 16777216)));
        negative_zero = negative_zero or constant.value.float_bits == 0x80000000;
    }
    try std.testing.expect(rounded and negative_zero);
}

test "inferred closure callees connect arguments and result before lowering" {
    const source =
        \\let main:()={
        \\let n:int=(x){x}(1)
        \\let narrow:u8=(x){x}(1)
        \\let inferred=(x){x}(1)
        \\let exact:int=inferred
        \\let sum:int=(left,right){left+right}(1,2)
        \\let piped:u8=1 |> (x){x}
        \\let mut source:int=4
        \\let read:int=(view){view.*}(&source)
        \\let offset:int=5
        \\let captured:int=(x){x+offset}(read)
        \\let piped_capture:int=read |> (x){x+offset}
        \\let piped_reference:int=&source |> (view){view.*}
        \\let nested=(x){x}((y){y}(read))
        \\let nested_exact:int=nested
        \\let callback:int=(value,f){f(value)}(read,(x){x+offset})
        \\let mut base:int=1
        \\let ordered:int=(x){base+x}({base=2
        \\1})
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "inferred-callees.nov", source);
    defer module.deinit();
    for (module.source.ast.errors) |issue| std.debug.print("inferred callee parse: {any} at {s}\n", .{ issue, module.source.ast.tokenSlice(issue.token) });
    if (module.hasErrors()) std.debug.print("inferred callee initial diagnostics: {any}\n", .{module.diagnostics.items});
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("inferred callee diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    try std.testing.expectEqual(@as(usize, 0), sema.ir.local_generic_instances.items.len);
    try std.testing.expectEqual(@as(usize, 1), module.declarations.items.len);
    for (sema.ir.functions.items) |function| {
        try std.testing.expect(function.environment_layout == null);
        for (function.body.?.instructions) |instruction| switch (instruction.op) {
            .closure_specialize => return error.TestUnexpectedResult,
            else => {},
        };
    }
    const main = sema.entries[@backingInt(module.lookup("main").?)].function.?;
    const instructions = sema.ir.getFunction(main).?.body.?.instructions;
    var closure_before_write = false;
    var saw_write = false;
    var saw_ordered_call = false;
    for (instructions) |instruction| switch (instruction.op) {
        .closure_init => closure_before_write = true,
        .local_store => if (closure_before_write) {
            saw_write = true;
        },
        .call => if (saw_write) {
            saw_ordered_call = true;
        },
        else => {},
    };
    try std.testing.expect(saw_ordered_call);
}

test "inferred closure callees preserve reference capture restrictions" {
    var module = try Module.init(std.testing.allocator, "inferred-callee-reference.nov", "let main:()={let mut source:int=1\nlet view=&source\nlet n:int=(x){view.*+x}(1)\n}");
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(module.hasErrors());
    try std.testing.expect(!sema.lowering_complete);
    try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_borrow, module.diagnostics.items[0].tag);
}

fn testCallableOwnershipStorage(allocator: std.mem.Allocator) !void {
    const source =
        "let apply: (callback: (int) -> int, x: int) -> int = callback(x)\n" ++
        "let main: () = {let offset: int = 1\nlet f = (x: int) -> int {x + offset}\n" ++
        "let g = f\nlet h = @clone(g)\n@println(apply(g, 1), f(2), h(3))}\n";
    var module = try Module.init(allocator, "callable-storage.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var parameter = false;
    var alias = false;
    var locals: usize = 0;
    for (sema.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions, 0..) |instruction, i| {
            if (instruction.op != .local_slot or sema.ir.getType(instruction.ty).? != .function) continue;
            const initializer = body.instructions[@backingInt(instruction.op.local_slot)];
            if (std.mem.eql(u8, function.name, "apply") and initializer.op == .parameter and initializer.op.parameter == 0) {
                parameter = true;
                var loaded = false;
                for (body.instructions) |use| {
                    if (use.op == .local_load and @backingInt(use.op.local_load) == i) loaded = true;
                }
                try std.testing.expect(loaded);
            }
            if (!std.mem.eql(u8, function.name, "main")) continue;
            locals += 1;
            if (initializer.op == .local_load) {
                const prior = body.instructions[@backingInt(initializer.op.local_load)];
                try std.testing.expect(prior.op == .local_slot);
                try std.testing.expectEqual(instruction.ty, prior.ty);
                alias = true;
            }
        }
    }
    try std.testing.expect(parameter);
    try std.testing.expect(alias);
    try std.testing.expectEqual(@as(usize, 3), locals);
}

test "callable ownership storage preserves parameter and immutable alias transfers under OOM" {
    try testCallableOwnershipStorage(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCallableOwnershipStorage, .{});
}

fn testAggregateOwnershipStorage(allocator: std.mem.Allocator, source: []const u8) !void {
    var module = try Module.init(allocator, "aggregate-callable-storage.nov", source);
    defer module.deinit();
    errdefer if (module.hasErrors()) std.debug.print("aggregate storage: {s}\ndiagnostics: {any}\n", .{ source, module.diagnostics.items });
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    const holder = sema.entries[@backingInt(module.lookup("Holder").?)].alias_type.?;
    try std.testing.expect(try sema.ir.needsOwnershipStorage(holder));
    try std.testing.expect(!try sema.ir.needsArrayCopy(holder));
    var parameter_slots: usize = 0;
    var parameter_aliases: usize = 0;
    var local_slots: usize = 0;
    var local_aliases: usize = 0;
    for (sema.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions, 0..) |instruction, i| {
            if (instruction.ty != holder or instruction.op != .local_slot) continue;
            const initializer = body.instructions[@backingInt(instruction.op.local_slot)];
            if (std.mem.eql(u8, function.name, "pass")) {
                parameter_slots += 1;
                if (initializer.op == .parameter) try std.testing.expectEqual(@as(u32, 0), initializer.op.parameter);
            } else if (std.mem.eql(u8, function.name, "make")) {
                local_slots += 1;
            } else return error.UnexpectedOwnershipSlot;
            if (initializer.op == .local_load) {
                const prior = body.instructions[@backingInt(initializer.op.local_load)];
                try std.testing.expect(prior.op == .local_slot);
                try std.testing.expectEqual(holder, prior.ty);
                if (std.mem.eql(u8, function.name, "pass")) {
                    const value = body.instructions[@backingInt(prior.op.local_slot)];
                    try std.testing.expect(value.op == .parameter);
                    parameter_aliases += 1;
                } else local_aliases += 1;
            }
            // Both the original binding and its alias remain visible to users.
            var loaded = false;
            for (body.instructions) |use| {
                if (use.op == .local_load and @backingInt(use.op.local_load) == i) loaded = true;
            }
            try std.testing.expect(loaded);
        }
    }
    try std.testing.expectEqual(@as(usize, 2), parameter_slots);
    try std.testing.expectEqual(@as(usize, 1), parameter_aliases);
    try std.testing.expectEqual(@as(usize, 2), local_slots);
    try std.testing.expectEqual(@as(usize, 1), local_aliases);
}

test "ownership storage lowers callable-only aggregate local aliases and parameters under OOM" {
    inline for (.{
        .{ "struct{callback:(int)->int}", "Holder.[callback=f]" },
        .{ "union{callback:(int)->int,none}", "Holder.callback[f]" },
        .{ "struct{inner:Inner}", "Holder.[inner=Inner.callback[f]]" },
        .{ "union{inner:Record,none}", "Holder.inner[Record.[callback=f]]" },
    }) |shape| {
        const source =
            "let Inner=union{callback:(int)->int,none}\n" ++
            "let Record=struct{callback:(int)->int}\n" ++
            "let Holder=" ++ shape[0] ++ "\n" ++
            "let pass:(a:Holder)->Holder={let b=a\nb}\n" ++
            "let make:()->Holder={let offset:int=1\nlet f=(x:int)->int{x+offset}\n" ++
            "let a=" ++ shape[1] ++ "\nlet b=a\npass(b)\n}\n";
        try testAggregateOwnershipStorage(std.testing.allocator, source);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAggregateOwnershipStorage, .{source});
    }
}

test "inferred closures lower concrete signatures captures and generic callbacks" {
    const source =
        \\let apply:(x:`T,f:(`T)->`U)->`U=f(x)
        \\let literal=(){42}
        \\let twice=(x:int){x*2}
        \\let outer:(seed:`T)->()->`T=(){seed}
        \\let Literal=@TypeOf(literal)
        \\let main:()={
        \\let base:int=4
        \\let captured=(){base+1}
        \\let a:int=captured()
        \\let identity:(int)->int=(x){x}
        \\let b:int=identity(a)
        \\let c:int=apply(b,(value){value*2})
        \\let d:int=apply(b,(value:int){value*2})
        \\let grouped:int=apply(b,{let amount:int=2
        \\(value){value*amount}})
        \\let e:int=literal()
        \\let f:int=twice(e)
        \\let nested=outer(f)
        \\let g:int=nested()
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "inferred-closures.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("inferred closures: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    const literal = sema.entries[@backingInt(module.lookup("literal").?)].type_id.?;
    try std.testing.expectEqual(literal, sema.entries[@backingInt(module.lookup("Literal").?)].alias_type.?);
    try std.testing.expectEqual(try defaultIntegerType(&sema.ir), sema.ir.getType(literal).?.function.result);
}

test "inferred closures query borrowed captures and outer bindings without publication" {
    var module = try Module.init(std.testing.allocator, "inferred-query.nov", "let sample:()={let f=(x:`T){x+offset}\n}");
    defer module.deinit();
    var ir = Ir.init(std.testing.allocator);
    defer ir.deinit();
    const integer = try defaultIntegerType(&ir);
    const ast = &module.source.ast;
    var expression: Ast.Node.Index = 0;
    for (ast.nodes.items(.tag), 0..) |tag, index| if (tag == .function_expr) {
        expression = @intCast(index);
        break;
    };
    try std.testing.expect(expression != 0);
    const data = ast.nodes.items(.data)[expression];
    const captures = [_]GenericFunctions.Capture{.{ .name = "offset", .ty = integer, .mutable = true }};
    const bindings = [_]Module.TypeBinding{.{ .name = "`T", .ty = integer }};
    const descriptor: GenericFunctions.LocalTemplate = .{ .proto = data.lhs, .body = data.rhs, .captures = &captures, .outer_bindings = &bindings };
    const declarations = module.declarations.items.len;
    const signature = (try inferClosureType(&module, &ir, .{ .module = &module, .local = &descriptor }, null, module.tokenSpan(ast.firstToken(expression)))).?;
    try std.testing.expectEqual(integer, ir.getType(signature).?.function.params[0]);
    try std.testing.expectEqual(integer, ir.getType(signature).?.function.result);
    try std.testing.expectEqual(data.rhs, descriptor.body);
    try std.testing.expect(captures[0].mutable);
    try std.testing.expectEqual(declarations, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.local_generic_instances.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.closure_inference_depth);
    try std.testing.expect(!module.hasErrors());
}

fn testInferredClosureAllocations(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "inferred-oom.nov", "let apply:(x:`T,f:(`T)->`U)->`U=f(x)\nlet main:()={let offset:int=2\nlet f=(x:int){x+offset}\nlet y:int=apply(f(1),(v){v*2})\nlet direct=(x){x+offset}(y)\nlet piped:int=direct |> (x){x+offset}\n}");
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try std.testing.expectEqual(@as(usize, 0), module.closure_inference_depth);
    try sema.ir.verify();
}

test "inferred closures clean up read only queries and lowering under OOM" {
    try testInferredClosureAllocations(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInferredClosureAllocations, .{});
}

test "inferred closures reject ambiguity recursion and reference escape" {
    for ([_][]const u8{
        "let main:()={let identity=(x){x}\n}",
        "let identity=(x){x}\nlet main:()={}",
        "let recursive=(){recursive()}\nlet main:()={}",
        "let main:()={let mut x:int=1\nlet f=(){&x}\n}",
        "let main:()={let mut x:int=1\nlet r=&x\nlet f=(){r.*}\n}",
        "let declared:()={42}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "inferred-errors.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("inferred negative: {s}\n", .{source});
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expect(module.diagnostics.items.len < 16);
    }
}

test "float bodies reject conversions integer only operations and deferred match subjects" {
    for ([_][]const u8{
        "let f:(x:f32)->f64=x",
        "let f:(x:f64)->f32=x",
        "let f:(x:int)->f32=x",
        "let f:(x:f32)->int=x",
        "let f:(x:f32,y:f64)->f32=x+y",
        "let f:(x:int)->bool=x<2.5",
        "let f:(x:f32)->f32=x%1",
        "let f:(x:f32)->f32=~x",
        "let f:(x:f32)->f32=x&1",
        "let f:()={let mut x:f32=1\nx%=2}",
        "let f:()={let mut x:[]f32=[1]\nx[0]%=2}",
        "let R=struct{x:f32,}\nlet f:()={let mut r=R.[x=1]\nr.x%=2}",
        "let f:(a:[]f32,x:f32)->f32=a[x]",
        "let f:(x:f32)={loop i in x..2 {}}",
        "let f:(x:f32)->int=match x {_=>1}",
        "let f:(x:f32,a:[]f64)->bool=x in a",
        "let f:()->f16=1.0",
        "let f:()->f128=1.0",
        "let f:()->bool=@as(f32,true)",
        "let f:()->f32=@as(f32,1e100)",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "float-errors.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("float negative: {s}\n", .{source});
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "float aggregate siblings merge exact and soft nominal leaves before defaults" {
    const source =
        \\let Pair:(A:type,B:type)->type=struct{a:A,b:B,}
        \\let pair:(a:`A,b:`B)->Pair(`A,`B)=Pair(`A,`B).[a=a,b=b]
        \\let f:(a:f32,b:f64)={
        \\let mixed=[pair(1.5,1),pair(1,1.5)]
        \\let exact_mixed:[]Pair(float,float)=mixed
        \\let typed=[pair(a,1),pair(1,b)]
        \\let exact_typed:[]Pair(f32,f64)=typed
        \\let reversed=[pair(1,b),pair(a,1)]
        \\let exact_reversed:[]Pair(f32,f64)=reversed
        \\let branch=if true {pair(a,1)} else {pair(1,b)}
        \\let exact_branch:Pair(f32,f64)=branch
        \\let nested=[[pair(a,1)],[pair(1,b)]]
        \\let exact_nested:[][]Pair(f32,f64)=nested
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "float-siblings.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("float siblings: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "integer defaults cover bodies and preserve forward sibling constraints" {
    const source =
        \\let take: (n: u8) -> u8 = n
        \\let main: () = {
        \\let x: u8 = 7
        \\let literal = 1
        \\let exact_literal: int = literal
        \\let arithmetic = -{1 + 2} * 3 / 2 % 4
        \\let exact_arithmetic: int = arithmetic
        \\let bits = ~1 & 2 | 3 ^ 4
        \\let exact_bits: int = bits
        \\let comparison = 1 < 2
        \\let equality = -1 == -2
        \\let array = [1, 2]
        \\let exact_array: []int = array
        \\let nested = [[1], [2]]
        \\let exact_nested: [][]int = nested
        \\let narrow = [[1], [x]]
        \\let exact_narrow: [][]u8 = narrow
        \\let branch = if true {1} else {x}
        \\let exact_branch: u8 = branch
        \\let branch_array = [if true {1} else {2}, x]
        \\let exact_branch_array: []u8 = branch_array
        \\let sum_array = [1 + 2, x]
        \\let exact_sum_array: []u8 = sum_array
        \\let nested_branch = if true {[[1]]} else {[[x]]}
        \\let exact_nested_branch: [][]u8 = nested_branch
        \\let selected = match 1 {0 => 2
        \\_ => 3}
        \\let exact_selected: int = selected
        \\let selected_narrow = match true {true => 1
        \\false => x}
        \\let exact_selected_narrow: u8 = selected_narrow
        \\let repeated = loop {break 1}
        \\let exact_repeated: int = repeated
        \\let exhausted = loop false {break 1} else {2}
        \\let exact_exhausted: int = exhausted
        \\let narrow_loop = loop {if false {break 1}
        \\break x}
        \\let exact_narrow_loop: u8 = narrow_loop
        \\let narrow_exhaustion = loop false {break 1} else {x}
        \\let exact_narrow_exhaustion: u8 = narrow_exhaustion
        \\let ranged = loop _ in 0..2 {break 1} else {2}
        \\let exact_ranged: int = ranged
        \\let narrow_range_result = loop _ in 0..2 {break 1} else {x}
        \\let exact_narrow_range_result: u8 = narrow_range_result
        \\loop index in 0..2 {let exact: uint = index
        \\}
        \\loop index in 1 + 1..3 {let exact: int = index
        \\}
        \\let piped = 1 |> take
        \\let exact_piped: u8 = piped
        \\let member = 1 in [1, 2]
        \\let empty_member = 1 in []
        \\@println(1, -1, 1 + 2, ~1, 1 < 2, [1, 2], "{1} {-1} {1 + 2}")
        \\1 |> @println
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "integer-defaults.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("integer default diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "integer default native bounds retain literal spans and exact nonliteral types" {
    const min: i128 = -(@as(i128, 1) << (Ir.native_pointer_bits - 1));
    const max: i128 = -min - 1;
    for ([_]i128{ min, min + 1, max, max + 1, min - 1, -min }) |value| {
        const literal = try std.fmt.allocPrint(std.testing.allocator, "{d}", .{value});
        defer std.testing.allocator.free(literal);
        const source = try std.fmt.allocPrint(std.testing.allocator, "let main:()={{let n={s}\nlet exact:int=n\n}}", .{literal});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "integer-default-bounds.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (value >= min and value <= max) {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expect(sema.lowering_complete);
            try sema.ir.verify();
        } else {
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.literal_out_of_range, module.diagnostics.items[0].tag);
            try std.testing.expectEqualStrings(literal, module.sourceSlice(module.diagnostics.items[0].span).?);
            try std.testing.expect(!sema.lowering_complete);
        }
    }
}

fn testGenericClosureBlockProbe(allocator: std.mem.Allocator, expression: []const u8) !void {
    const source = try std.mem.concat(allocator, u8, &.{
        "let apply:(callback:(`A)->`B,input:`A)->`B=callback(input)\nlet factory:()={let actual=(value:`V)->`V{if saved[0] {value} else {value}}\n}\nlet sample:()->bool=",
        expression,
    });
    defer allocator.free(source);
    var module = try Module.init(allocator, "closure-block-probe.nov", source);
    defer module.deinit();
    var analysis = try Sema.analyzeAnnotations(&module);
    defer analysis.deinit();
    const entries = try allocator.dupe(Sema.Entry, analysis.entries);
    defer allocator.free(entries);
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    var emitter: Emitter = .{ .allocator = arena.allocator(), .constants = &.{}, .functions = &.{} };
    const boolean = try analysis.ir.internType(.boolean);
    const array = try analysis.ir.internType(.{ .array = .{ .child = boolean } });
    const value = try emitter.append(array, .{ .start = 0, .end = 0 }, .{ .parameter = 0 });
    var context: Context = .{ .template_allocator = arena.allocator(), .module = &module, .ir = &analysis.ir, .types = &.{}, .sema = &analysis, .emitter = &emitter, .return_type = .{ .ty = boolean } };
    defer context.bindings.deinit(allocator);
    defer context.locals.deinit(allocator);
    try context.bindings.put(allocator, "saved", .{ .known = .{ .ty = array }, .value = value, .name_span = .{ .start = 0, .end = 0 } });
    const ast = &module.source.ast;
    var buffer: [2]Ast.Node.Index = undefined;
    const declaration = ast.fullBlock(&buffer, ast.declFunction(module.getDeclaration(module.lookup("factory").?).?.node).?.body).?.ast.statements[0];
    const initializer = ast.decl(declaration).ast.init_node;
    const function = ast.functionExpr(initializer).?;
    const actual = (try context.createTemplate(initializer, function.proto.ast.proto_node, function.body)).?;
    actual.name = "actual";
    try context.bindLocal("actual", .{ .known = .{ .ty = actual.environment_type }, .template = actual, .initializer = initializer, .name_span = module.tokenSpan(ast.firstToken(declaration)) });
    const environment = actual.environment;
    const layout = actual.layout;
    const instructions = emitter.instructions.items.len;
    const declarations = module.declarations.items.len;
    const node = ast.declFunction(module.getDeclaration(module.lookup("sample").?).?.node).?.body;
    for (0..3) |_| {
        const known = context.probe(node, 0) catch |err| {
            try std.testing.expectEqualDeep(entries, analysis.entries);
            try std.testing.expectEqual(declarations, module.declarations.items.len);
            try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
            try std.testing.expectEqual(instructions, emitter.instructions.items.len);
            try std.testing.expectEqual(@as(usize, 2), context.bindings.count());
            return err;
        };
        try std.testing.expectEqual(boolean, known.?.ty);
        try std.testing.expectEqualDeep(entries, analysis.entries);
        try std.testing.expectEqual(declarations, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        try std.testing.expectEqual(instructions, emitter.instructions.items.len);
        try std.testing.expectEqual(@as(usize, 2), context.bindings.count());
        try std.testing.expectEqual(@as(usize, 1), context.locals.items.len);
        try std.testing.expectEqual(@as(usize, 1), analysis.ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), analysis.ir.local_generic_instances.items.len);
        try std.testing.expect(actual.created);
        try std.testing.expectEqual(environment, actual.environment);
        try std.testing.expectEqual(layout, actual.layout);
        try std.testing.expectEqual(@as(usize, 0), actual.specializations.items.len);
    }
}

test "generic closures block probes preserve real template state and temporary scopes under OOM" {
    for ([_][]const u8{
        "{let f=(x:`T)->`T{actual(x)}\nf(true)}",
        "{let f:(x:`T)->`T=actual(x)\nf(true)}",
        "{apply({let f=(x:`T)->`T{actual(x)}\nf},true)}",
        "loop {let f=(x:`T)->`T{actual(x)}\nloop {break}\nbreak f(true)}",
    }) |expression| {
        try testGenericClosureBlockProbe(std.testing.allocator, expression);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testGenericClosureBlockProbe, .{expression});
    }
}

fn testGenericClosureQueryScope(allocator: std.mem.Allocator, callback: bool) !void {
    const expression = if (callback) "apply((x:`T)->`T{if saved {x} else {x}},true)" else "(x:`T)->`T{if saved {x} else {x}}(true)";
    const source = try std.mem.concat(allocator, u8, &.{ "let apply:(f:(`A)->`A,input:`A)->`A=f(input)\nlet sample:()->bool={let result=", expression, "\nresult}" });
    defer allocator.free(source);
    var module = try Module.init(allocator, "closure-query-scope.nov", source);
    defer module.deinit();
    var analysis = try Sema.analyzeAnnotations(&module);
    defer analysis.deinit();
    const entries = try allocator.dupe(Sema.Entry, analysis.entries);
    defer allocator.free(entries);
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    var emitter: Emitter = .{ .allocator = arena.allocator(), .constants = &.{}, .functions = &.{} };
    const boolean = try analysis.ir.internType(.boolean);
    const value = try emitter.append(boolean, .{ .start = 0, .end = 0 }, .{ .parameter = 0 });
    var context: Context = .{ .module = &module, .ir = &analysis.ir, .types = &.{}, .sema = &analysis, .emitter = &emitter, .return_type = .{ .ty = boolean } };
    defer context.bindings.deinit(allocator);
    try context.bindings.put(allocator, "saved", .{ .known = .{ .ty = boolean }, .value = value, .name_span = .{ .start = 0, .end = 0 } });
    const node = module.source.ast.declFunction(module.getDeclaration(module.lookup("sample").?).?.node).?.body;
    const declarations = module.declarations.items.len;
    for (0..3) |_| {
        const terminal = context.argumentTerminates(node, 0) catch |err| {
            try std.testing.expectEqualDeep(entries, analysis.entries);
            try std.testing.expectEqual(declarations, module.declarations.items.len);
            try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
            try std.testing.expectEqual(@as(usize, 1), emitter.instructions.items.len);
            return err;
        };
        try std.testing.expect(!terminal);
        try std.testing.expectEqualDeep(entries, analysis.entries);
        try std.testing.expectEqual(declarations, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 1), context.bindings.count());
        try std.testing.expectEqual(@as(usize, 0), context.captures.items.len);
        try std.testing.expectEqual(@as(usize, 1), emitter.instructions.items.len);
        try std.testing.expectEqual(@as(usize, 0), emitter.values.count());
        try std.testing.expectEqual(@as(usize, 0), analysis.ir.functions.items.len);
        try std.testing.expectEqual(@as(usize, 0), analysis.ir.local_generic_instances.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    }
}

test "generic closures review isolated flow descriptors do not publish mutate or snapshot under OOM" {
    for ([_]bool{ false, true }) |callback| {
        try testGenericClosureQueryScope(std.testing.allocator, callback);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testGenericClosureQueryScope, .{callback});
    }
}

const flow_query_prelude =
    \\let R=struct{@[noreturn]
    \\let stop:(object:R)=@panic("stop")
    \\}
    \\let Box:(T:type)->type=struct{value:T,@[noreturn]
    \\let stop:(object:Box(T))=@panic("box")
    \\}
    \\let S=struct{value:bool,other:bool,}
    \\let Holder=struct{len:R,}
    \\let make:()->R=R.[]
    \\let Factory=struct{let make:()->R=R.[]
    \\}
    \\let U=union{ok:R,err,}
    \\let take:(a:bool,b:bool)->bool=a
    \\@[noreturn]
    \\let stop:()=@panic("stop")
;

const flow_query_cases = [_]struct { expression: []const u8, terminal: bool, check_call: bool = true }{
    .{ .expression = "loop{}", .terminal = true },
    .{ .expression = "loop{loop{break}}", .terminal = true },
    .{ .expression = "loop{let cb=()->bool{loop{break true}}\n}", .terminal = true },
    .{ .expression = "loop{loop false{}else{continue}}", .terminal = true },
    .{ .expression = "loop @as(bool,{continue}) {}", .terminal = true },
    .{ .expression = "loop @as(bool,{return true}) {}", .terminal = true },
    .{ .expression = "loop false{}else{return true}", .terminal = true },
    .{ .expression = "match true{true=>{return true}\nfalse=>{return false}}", .terminal = true },
    .{ .expression = "{let u:U=.ok[R.[]]\nmatch u{.ok[r] => r.stop()\n.err=>@panic(\"err\")}}", .terminal = true },
    .{ .expression = "{let r=R.[]\nr.stop()}", .terminal = true },
    .{ .expression = "make().stop()", .terminal = true },
    .{ .expression = "{let r=make()\nr.stop()}", .terminal = true },
    .{ .expression = "Factory.make().stop()", .terminal = true },
    .{ .expression = "{let r=Factory.make()\nr.stop()}", .terminal = true },
    .{ .expression = "{let h=Holder.[len=R.[]]\nh.len.stop()}", .terminal = true },
    .{ .expression = "{let r={let made=R.[]\nmade}\nr.stop()}", .terminal = true },
    .{ .expression = "{let r=Box(bool).[value=true]\nr.stop()}", .terminal = true },
    .{ .expression = "!{return true}", .terminal = true },
    .{ .expression = "@as(int,1)+{return true}", .terminal = true },
    .{ .expression = "@as(R,{return true}).value", .terminal = true },
    .{ .expression = "@as([]bool,{return true})[unknown]", .terminal = true },
    .{ .expression = "@as([]bool,[true])[{return true}]", .terminal = true },
    .{ .expression = "@as(str,\"x\")[{return true}..unknown]", .terminal = true },
    .{ .expression = "@as([]bool,[{return true},unknown])", .terminal = true },
    .{ .expression = "@as(S,S.[value={return true},other=unknown])", .terminal = true },
    .{ .expression = "@as(U,U.ok[{return true}])", .terminal = true },
    .{ .expression = "take({return true},unknown)", .terminal = true },
    .{ .expression = "@as((bool)->bool,{return true})(unknown)", .terminal = true },
    .{ .expression = "!stop()", .terminal = true },
    .{ .expression = "@as(str,\"{stop()}\")", .terminal = true },
    .{ .expression = "loop item in @as([]R,[]) {item.stop()} else{return true}", .terminal = true },
    .{ .expression = "loop{loop{break}\nbreak true}", .terminal = false },
    .{ .expression = "loop{loop false{}else{break true}}", .terminal = false },
    .{ .expression = "loop true{break true}else{false}", .terminal = false },
    .{ .expression = "loop false{}else{true}", .terminal = false },
    .{ .expression = "loop @as(bool,{break true}) {}else{false}", .terminal = false },
    .{ .expression = "false and {return true}", .terminal = false },
    .{ .expression = "true or {return false}", .terminal = false },
    .{ .expression = "{let cb=()->bool{loop{}}\ntrue}", .terminal = false },
    .{ .expression = "{let halt=R.stop\nhalt(R.[])\ntrue}", .terminal = false },
    .{ .expression = "{let r=R.[]\nlet halt=R.stop\nhalt(r)\ntrue}", .terminal = false },
    .{ .expression = "match true{true=>{return true}\nfalse=>false}", .terminal = false },
    .{ .expression = "loop item in @as([]R,[]) {item.stop()}", .terminal = false, .check_call = false },
};

fn testArgumentFlow(allocator: std.mem.Allocator, expression: []const u8, terminal: bool) !void {
    const source = try std.mem.concat(allocator, u8, &.{ flow_query_prelude, "\nlet sample:()->bool=", expression });
    defer allocator.free(source);
    var module = try Module.init(allocator, "flow-query.nov", source);
    defer module.deinit();
    if (module.source.ast.errors.len != 0) std.debug.print("flow parse {s}: {any}\n", .{ expression, module.source.ast.errors });
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    var context: Context = .{ .module = &module, .ir = &ir, .types = &.{}, .return_type = .{ .ty = try ir.internType(.boolean) } };
    const count = module.declarations.items.len;
    const node = module.source.ast.declFunction(module.getDeclaration(module.lookup("sample").?).?.node).?.body;
    const result = context.argumentTerminates(node, 0) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    if (result != terminal) std.debug.print("flow query {s}: expected {any}, got {any}\n", .{ expression, terminal, result });
    try std.testing.expectEqual(terminal, result);
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), context.bindings.count());
    for (ir.types.items) |ty| if (ty == .record and ty.record.type_args.len != 0) try std.testing.expect(!ty.record.methods_published);
}

fn testFlowCall(allocator: std.mem.Allocator, expression: []const u8, terminal: bool, generic: bool) !void {
    const method = if (generic)
        if (terminal) "let W=struct{let f:(self:W,a:`T,b:`T,c:`T)->`T=missing\n}\n" else "let W=struct{let f:(self:W,a:`T,b:`T,c:`T)->`T=a\n}\n"
    else
        "let W=struct{let f:(self:W,a:bool,b:bool,c:bool)->bool=a\n}\n";
    const source = try std.mem.concat(allocator, u8, &.{ flow_query_prelude, "\n", method, "let main:()->bool=W.[].f(true,", expression, if (terminal) ",unknown)" else ",true)" });
    defer allocator.free(source);
    var module = try Module.init(allocator, "flow-call.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("flow call {s} generic {any}: {any} {any}\n", .{ expression, generic, module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var specializations: usize = 0;
    for (module.declarations.items) |decl| if (decl.function_template != null and std.mem.eql(u8, module.sourceSlice(decl.name_span).?, "f")) {
        specializations += 1;
    };
    try std.testing.expectEqual(@as(usize, @intFromBool(generic and !terminal)), specializations);
    for (sema.ir.functions.items) |function| if (generic and terminal) try std.testing.expect(!std.mem.eql(u8, function.name, "f"));
}

fn lowerFlowDepth(allocator: std.mem.Allocator, chain: []const u8, generic: bool) !?Module.Diagnostic.Tag {
    const method = if (generic) "let f:(object:R,a:`T,b:R,c:`T)->`T=a\n" else "let f:(object:R,a:bool,b:R,c:bool)->bool=a\n";
    const source = try std.mem.concat(allocator, u8, &.{ "let R=struct{let same:(object:R)->R=object\n", method, "}\nlet make:()->R=R.[]\nlet Factory=struct{let make:()->R=R.[]\n}\nlet main:()->bool=R.[].f(true,", chain, ",true)" });
    defer allocator.free(source);
    var module = try Module.init(allocator, "flow-depth.nov", source);
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) {
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.body_nesting_limit, module.diagnostics.items[0].tag);
        return module.diagnostics.items[0].tag;
    }
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    return null;
}

fn testFlowDepth(allocator: std.mem.Allocator, depth: usize, root: []const u8) !void {
    var chain: std.Io.Writer.Allocating = .init(allocator);
    defer chain.deinit();
    chain.writer.writeAll(root) catch return error.OutOfMemory;
    for (0..depth) |_| chain.writer.writeAll(".same()") catch return error.OutOfMemory;
    const source = try std.mem.concat(allocator, u8, &.{ "let R=struct{let same:(object:R)->R=object\n}\nlet make:()->R=R.[]\nlet Factory=struct{let make:()->R=R.[]\n}\nlet sample:()->R=", chain.written() });
    defer allocator.free(source);
    var module = try Module.init(allocator, "flow-depth-probe.nov", source);
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    var context: Context = .{ .module = &module, .ir = &ir, .types = &.{}, .return_type = .{ .ty = try ir.internType(.void) } };
    const count = module.declarations.items.len;
    const node = module.source.ast.declFunction(module.getDeclaration(module.lookup("sample").?).?.node).?.body;
    const terminal = context.argumentTerminates(node, 0) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    try std.testing.expect(!terminal);
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    const concrete = try lowerFlowDepth(allocator, chain.written(), false);
    const generic = try lowerFlowDepth(allocator, chain.written(), true);
    try std.testing.expectEqual(concrete, generic);
    if (depth <= 96) try std.testing.expectEqual(@as(?Module.Diagnostic.Tag, null), generic);
}

test "backtick instance flow depth unknown cannot prove the absence of owned loop breaks" {
    var module = try Module.init(std.testing.allocator, "loop-flow-limit.nov", "let sample:()=loop{break}");
    defer module.deinit();
    var ir = Ir.init(std.testing.allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    const node = module.source.ast.declFunction(module.getDeclaration(module.lookup("sample").?).?.node).?.body;
    for (max_recursive_depth - 3..max_recursive_depth + 1) |depth| {
        var query: Context.FlowQuery = .{ .context = .{ .module = &module, .ir = &ir, .types = &.{} } };
        defer query.context.bindings.deinit(std.testing.allocator);
        defer query.context.locals.deinit(std.testing.allocator);
        defer query.known.deinit(std.testing.allocator);
        const flow = try query.expression(node, depth);
        try std.testing.expect(flow.live);
        try std.testing.expectEqual(depth >= max_recursive_depth - 2, flow.unknown);
    }
}

test "backtick instance flow depth shallow factory every allocation failure" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testFlowDepth, .{ @as(usize, 4), @as([]const u8, "Factory.make()") });
}

fn testFlowDepthSampledOom(depth: usize) !void {
    for ([_]usize{ 0, 1, 2, 8, 32, 128, 512, 1024 }) |index| {
        var failing = std.testing.FailingAllocator.init(std.testing.allocator, .{ .fail_index = index, .resize_fail_index = 0 });
        testFlowDepth(failing.allocator(), depth, "R.[]") catch |err| {
            try std.testing.expectEqual(error.OutOfMemory, err);
        };
    }
}

test "backtick instance flow depth 63 sampled OOM never proves terminal" {
    try testFlowDepthSampledOom(63);
}

test "backtick instance flow depth 64 sampled OOM never proves terminal" {
    try testFlowDepthSampledOom(64);
}

test "backtick instance flow depth 65 sampled OOM never proves terminal" {
    try testFlowDepthSampledOom(65);
}

test "backtick instance flow depth 128 sampled OOM never proves terminal" {
    try testFlowDepthSampledOom(128);
}

test "backtick instance flow depth 129 sampled OOM never proves terminal" {
    try testFlowDepthSampledOom(129);
}

fn testFactorySignatureProbe(allocator: std.mem.Allocator, expression: []const u8, finalized: bool) !void {
    const source = try std.mem.concat(allocator, u8, &.{
        "let R=struct{@[noreturn]\nlet stop:(object:R)=@panic(\"stop\")\n}\nlet make:()->R=missing\nlet Factory=struct{let make:()->R=missing\n}\nlet G:(T:type)->type=struct{let make:()->R=missing\n}\nlet sample:()->bool=", expression,
    });
    defer allocator.free(source);
    var module = try Module.init(allocator, "factory-signature-probe.nov", source);
    defer module.deinit();
    var analysis = if (finalized) try Sema.analyzeAnnotations(&module) else Sema{ .allocator = allocator, .ir = Ir.init(allocator), .entries = &.{} };
    defer analysis.deinit();
    analysis.ir.source_len = @intCast(module.source.ast.source.len);
    const entries = try allocator.dupe(Sema.Entry, analysis.entries);
    defer allocator.free(entries);
    const count = module.declarations.items.len;
    var context: Context = .{ .module = &module, .ir = &analysis.ir, .types = &.{}, .sema = if (finalized) &analysis else null, .return_type = .{ .ty = try analysis.ir.internType(.boolean) } };
    const node = module.source.ast.declFunction(module.getDeclaration(module.lookup("sample").?).?.node).?.body;
    const terminal = context.argumentTerminates(node, 0) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        try std.testing.expectEqualDeep(entries, analysis.entries);
        return err;
    };
    try std.testing.expect(terminal);
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqualDeep(entries, analysis.entries);
    try std.testing.expectEqual(@as(usize, 0), analysis.ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    for (analysis.ir.types.items) |ty| if (ty == .record and ty.record.type_args.len != 0) try std.testing.expect(!ty.record.methods_published);
}

test "backtick instance factory signature flow queries are readonly with cold and finalized semantic entries under OOM" {
    for ([_][]const u8{ "make().stop()", "{let r=make()\nr.stop()}", "Factory.make().stop()", "{let r=Factory.make()\nr.stop()}", "G(bool).make().stop()" }) |expression| {
        for ([_]bool{ false, true }) |finalized| {
            try testFactorySignatureProbe(std.testing.allocator, expression, finalized);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testFactorySignatureProbe, .{ expression, finalized });
        }
    }
}

fn testFactoryImports(allocator: std.mem.Allocator, expression: []const u8, public: bool) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const text = try std.mem.concat(allocator, u8, &.{ "let lib=@import(\"lib.nov\")\nlet main:()=", expression });
    defer allocator.free(text);
    const root = try comp.addSource("/app/main.nov", text);
    const library = try comp.addSource("/app/lib.nov",
        \\let Hidden=struct{@[public]
        \\@[noreturn]
        \\let stop:(object:Hidden)=@panic("stop")
        \\}
        \\@[public]
        \\let R=struct{@[public]
        \\let f:(object:R,a:`T,b:`T,c:`T)->`T=missing
        \\}
        \\@[public]
        \\let make:()->Hidden=Hidden.[]
        \\let privateMake:()->Hidden=Hidden.[]
        \\@[public]
        \\let Factory=struct{@[public]
        \\let make:()->Hidden=Hidden.[]
        \\}
    );
    const module = comp.getModule(root).?;
    const local = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    try comp.prepareSemantics();
    const count = comp.declarations.items.len;
    var ir = Ir.init(allocator);
    defer ir.deinit();
    ir.source_len = @intCast(module.source.ast.source.len);
    var context: Context = .{ .module = module, .ir = &ir, .types = &.{}, .return_type = .{ .ty = try ir.internType(.void) } };
    const node = module.source.ast.declFunction(module.getDeclaration(module.lookup("main").?).?.node).?.body;
    const terminal = context.argumentTerminates(node, 0) catch |err| {
        try std.testing.expectEqual(count, comp.declarations.items.len);
        for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
        return err;
    };
    if (public != terminal) std.debug.print("factory import flow {s}: expected {any}, got {any}\n", .{ expression, public, terminal });
    try std.testing.expectEqual(public, terminal);
    try std.testing.expectEqual(count, comp.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
    var sema = Lowering.lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(count, comp.declarations.items.len);
        for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try std.testing.expectEqual(!public, comp.hasErrors());
    try std.testing.expectEqual(public, sema.lowering_complete);
    try std.testing.expectEqual(count, comp.declarations.items.len);
    for (comp.modules.items) |owner| for (owner.declarations.items) |decl| try std.testing.expect(decl.function_template == null);
    if (public) {
        try sema.ir.verify();
    } else {
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.unresolved_value_type, module.diagnostics.items[0].tag);
        try std.testing.expectEqual(root, module.diagnostics.items[0].span.source);
    }
}

test "backtick instance factory result imports preserve private diagnostics and demand only reachable bodies under OOM" {
    for ([_][]const u8{
        "lib.R.[].f(true,lib.make().stop(),unknown)",
        "lib.R.[].f(true,{let r=lib.make()\nr.stop()},unknown)",
        "lib.R.[].f(true,lib.Factory.make().stop(),unknown)",
        "lib.privateMake().stop()",
    }, 0..) |expression, i| {
        try testFactoryImports(std.testing.allocator, expression, i < 3);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testFactoryImports, .{ expression, i < 3 });
    }
}

fn testFlowDepthRoots(depth: usize) !void {
    for ([_][]const u8{ "R.[]", "make()", "Factory.make()" }) |root| try testFlowDepth(std.testing.allocator, depth, root);
}

test "backtick instance flow depth concrete generic parity depth 62" {
    try testFlowDepthRoots(62);
}

test "backtick instance flow depth concrete generic parity depth 63" {
    try testFlowDepthRoots(63);
}

test "backtick instance flow depth concrete generic parity depth 64" {
    try testFlowDepthRoots(64);
}

test "backtick instance flow depth concrete generic parity depth 65" {
    try testFlowDepthRoots(65);
}

test "backtick instance flow depth concrete generic parity depth 96" {
    try testFlowDepthRoots(96);
}

test "backtick instance flow depth concrete generic parity depth 124" {
    try testFlowDepthRoots(124);
}

test "backtick instance flow depth concrete generic parity depth 125" {
    try testFlowDepthRoots(125);
}

test "backtick instance flow depth concrete generic parity depth 126" {
    try testFlowDepthRoots(126);
}

test "backtick instance flow depth concrete generic parity depth 127" {
    try testFlowDepthRoots(127);
}

test "backtick instance flow depth concrete generic parity depth 128" {
    try testFlowDepthRoots(128);
}

test "backtick instance flow depth concrete generic parity depth 129" {
    try testFlowDepthRoots(129);
}

test "backtick instance abstract control flow matches concrete exits loops scopes matches and eager evaluation under OOM" {
    for (flow_query_cases) |case| {
        try testArgumentFlow(std.testing.allocator, case.expression, case.terminal);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArgumentFlow, .{ case.expression, case.terminal });
        if (case.check_call) for ([_]bool{ false, true }) |generic| {
            try testFlowCall(std.testing.allocator, case.expression, case.terminal, generic);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testFlowCall, .{ case.expression, case.terminal, generic });
        };
    }
}

test "instance calls diagnose signatures arity exact identity and preserve fields" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let R=struct{let f:()->bool=true\n}\nlet main:()={let r=R.[]\nr.f()}", .tag = .invalid_method_receiver },
        .{ .source = "let R=struct{let f:(n:int)->bool=true\n}\nlet main:()={let r=R.[]\nr.f()}", .tag = .invalid_method_receiver },
        .{ .source = "let S=struct{}\nlet R=struct{let f:(s:S)->bool=true\n}\nlet main:()={let r=R.[]\nr.f()}", .tag = .invalid_method_receiver },
        .{ .source = "let R=struct{let f:(r:R,n:int)->bool=true\n}\nlet main:()={let r=R.[]\nr.f()}", .tag = .argument_count_mismatch },
        .{ .source = "let R=struct{let f:(r:R,n:int)->bool=true\n}\nlet main:()={let r=R.[]\nr.f(true)}", .tag = .literal_type_mismatch },
        .{ .source = "let R=struct{}\nlet f:(r:R)->bool=true\nlet main:()={let r=R.[]\nr.f()}", .tag = .unknown_field },
        .{ .source = "let R=struct{f:bool=true,}\nlet main:()={let r=R.[]\nr.f()}", .tag = .not_callable },
        .{ .source = "let main:()={let s=\"hi\"\ns.len()}", .tag = .unsupported_body_expression },
        .{ .source = "let main:()={let a:[]int=[1]\na.len()}", .tag = .unsupported_body_expression },
        .{ .source = "let main:()={let s=\"hi\"\ns.close()}", .tag = .unsupported_body_expression },
        .{ .source = "let main:()={let a:[]int=[1]\na.close()}", .tag = .unsupported_body_expression },
        .{ .source = "let R=struct{let f:(r:R)->bool=true\n}\nlet main:()={let r=R.[]\nlet f=r.f\n}", .tag = .unknown_field },
        .{ .source = "let K=enum{x,let f:(k:K)->bool=true\n}\nlet main:()={let k=K.x\nlet f=k.f\n}", .tag = .unsupported_body_expression },
        .{ .source = "let K=enum{x,let eql:(a:K,b:K)->bool=a==b\n}\nlet S=enum{x,}\nlet main:()={let k=K.x\nk.eql(S.x)}", .tag = .literal_type_mismatch },
        .{ .source = "let R=struct{@[noreturn]\nlet stop:(r:R)=@panic(\"x\")\n}\nlet main:()={R.[].stop()\n@print()}", .tag = .unreachable_code },
        .{ .source = "let R=struct{@[noreturn]\nlet stop:(r:R)=@panic(\"x\")\n}\n@[noreturn]\nlet main:()={let f=R.stop\nf(R.[])}", .tag = .noreturn_completion },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "methods.nov", case.source);
        defer module.deinit();
        errdefer std.debug.print("instance parse {s}: {any} {any}\n", .{ case.source, module.source.ast.errors, module.diagnostics.items });
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("instance source {s}: {any}\n", .{ case.source, module.diagnostics.items });
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "noreturn declarations reject nonvoid results returns and normal completion" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "@[noreturn]\nlet f:()->int=@panic(\"x\")", .tag = .noreturn_result },
        .{ .source = "@[noreturn]\nlet f:()={}", .tag = .noreturn_completion },
        .{ .source = "@[noreturn]\nlet f:()=return", .tag = .noreturn_return },
        .{ .source = "@[noreturn]\nlet f:()=return @panic(\"x\")", .tag = .noreturn_return },
        .{ .source = "@[noreturn]\nlet f:()=if true {@panic(\"x\")}", .tag = .noreturn_completion },
        .{ .source = "@[noreturn]\nlet f:()=loop {break}", .tag = .noreturn_completion },
        .{ .source = "@[noreturn]\nlet f:()=loop true {}", .tag = .noreturn_completion },
        .{ .source = "@[noreturn]\nlet f:(g:()->void)=g()", .tag = .noreturn_completion },
        .{ .source = "@[noreturn]\nlet stop:()=@panic(\"x\")\n@[noreturn]\nlet f:()={let g=stop\ng()}", .tag = .noreturn_completion },
        .{ .source = "let f:()->noreturn=@panic(\"x\")", .tag = .unknown_type },
        .{ .source = "let f:()->int=@print()", .tag = .expression_type_mismatch },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "noreturn.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("noreturn source {s}: {any}\n", .{ case.source, module.diagnostics.items });
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "noreturn attributes require unique argumentless function placement" {
    for ([_][]const u8{
        "@[noreturn]\n@[noreturn]\nlet f:()=loop {}",
        "@[noreturn(1)]\nlet f:()=loop {}",

        "@[noreturn]\nlet n:int=1",
        "@[noreturn]\nlet A=struct{}",
        "@[noreturn]\nlet mut f:()=loop {}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "attributes.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_attribute, module.diagnostics.items[0].tag);
    }
}

test "terminal loop conditions preserve termination without swallowing owned controls" {
    const prelude = "@[noreturn]\nlet stop:()=@panic(\"stop\")\n";
    const Case = struct { body: []const u8, annotation: []const u8 = "@[noreturn]\n", tag: ?Module.Diagnostic.Tag = null };
    for ([_]Case{
        .{ .body = "loop @panic(\"stop\") {}" },
        .{ .body = "loop stop() {}" },
        .{ .body = "loop {if true {@panic(\"stop\")} else {stop()}} {}" },
        .{ .body = "loop stop() : @print(\"bad\") {break} else {@print(\"bad\")}" },
        .{ .body = "loop {loop stop() {}} {}" },
        .{ .body = "loop {loop {break} {}\nstop()} {}" },
        .{ .body = "loop {continue} {break}" },
        .{ .body = "loop {if true {continue} else {stop()}} {break}" },
        .{ .body = "loop {return} {}", .annotation = "" },
        .{ .body = "{loop @panic(\"stop\") {}\n@println(\"tail\")}", .annotation = "", .tag = .unreachable_code },
        .{ .body = "{loop stop() {}\n@println(\"tail\")}", .tag = .unreachable_code },
        .{ .body = "{loop {if true {stop()} else {stop()}} {}\n@println(\"tail\")}", .tag = .unreachable_code },
        .{ .body = "{loop {loop stop() {}} {}\n@println(\"tail\")}", .tag = .unreachable_code },
        .{ .body = "{loop {continue} {}\n@println(\"tail\")}", .annotation = "", .tag = .unreachable_code },
        .{ .body = "loop {break} {}", .tag = .noreturn_completion },
        .{ .body = "loop {if true {break} else {stop()}} {}", .tag = .noreturn_completion },
        .{ .body = "loop {if true {continue} else {break}} {}", .tag = .noreturn_completion },
        .{ .body = "{loop {break} {}\n@println(\"tail\")}", .annotation = "" },
    }) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prelude, case.annotation, "let main:()=", case.body });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "condition.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("condition source {s}: {any}\n", .{ source, module.diagnostics.items });
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        if (case.tag) |tag| {
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
            try std.testing.expect(!sema.lowering_complete);
        } else {
            try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
            try std.testing.expect(sema.lowering_complete);
        }
    }
}

test "empty noreturn attribute parentheses are rejected by parser" {
    var module = try Module.init(std.testing.allocator, "attribute.nov", "@[noreturn()]\nlet f:()=loop {}");
    defer module.deinit();
    try std.testing.expect(module.source.ast.errors.len != 0);
}

test "noreturn direct recursion methods loops and terminal operands lower" {
    const source =
        \\@[noreturn]
        \\let stop:()=@panic("stop")
        \\@[noreturn]
        \\let recurse:()=recurse()
        \\@[noreturn]
        \\let spin:()=loop {loop {break}
        \\    continue}
        \\let A=struct{
        \\    @[public]
        \\    @[noreturn]
        \\    let stop:()=stop()
        \\}
        \\@[noreturn]
        \\let method:()=A.stop()
        \\@[noreturn]
        \\let choose:(b:bool)=if b {stop()} else {spin()}
        \\let value:(b:bool)->int=match b {true=>stop()
        \\    false=>7}
        \\let indirect:()={let g:()->void=stop
        \\    g()
        \\    @print("still statically reachable")}
    ;
    var module = try Module.init(std.testing.allocator, "noreturn.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer std.debug.print("noreturn diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    try std.testing.expect(sema.lowering_complete);
    try std.testing.expect(sema.entries[0].noreturn);
    try std.testing.expect(sema.ir.functions.items[0].noreturn);
}

test "assert requires bool and optional exact string without conversion" {
    const cases = [_]struct { expression: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .expression = "@assert()", .tag = .argument_count_mismatch },
        .{ .expression = "@assert(true,\"a\",\"b\")", .tag = .argument_count_mismatch },
        .{ .expression = "@assert(1)", .tag = .literal_type_mismatch },
        .{ .expression = "@assert(\"true\")", .tag = .literal_type_mismatch },
        .{ .expression = "@assert(true,false)", .tag = .literal_type_mismatch },
        .{ .expression = "@assert(true,@as(int,1))", .tag = .expression_type_mismatch },
        .{ .expression = "@assert", .tag = .unsupported_body_expression },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f:()={s}", .{case.expression});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "assert.nov", source);
        defer module.deinit();
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
    }
}

test "test declarations cannot be called or extracted from any ordinary body" {
    for ([_][]const u8{
        "@[test]\nlet check:()={}\nlet main:()=check()",
        "@[test]\nlet check:()={}\nlet main:()={let callback=check\ncallback()}",
        "@[test]\nlet check:()=check()",
        "@[test]\nlet check:()={}\n@[test]\nlet other:()={let callback=check\ncallback()}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "test.nov", source);
        defer module.deinit();
        module.tests_enabled = true;
        var result = try Lowering.lower(&module);
        defer result.deinit();
        var rejected = false;
        for (module.diagnostics.items) |diagnostic| if (diagnostic.tag == .test_not_callable) {
            rejected = true;
        };
        try std.testing.expect(rejected);
    }
}

test "panic requires exactly one exact string argument" {
    const Case = struct { expression: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .expression = "@panic()", .tag = .argument_count_mismatch },
        .{ .expression = "@panic(\"a\", \"b\")", .tag = .argument_count_mismatch },
        .{ .expression = "@panic(true)", .tag = .literal_type_mismatch },
        .{ .expression = "@panic(1)", .tag = .literal_type_mismatch },
        .{ .expression = "@panic(@as(int, 1))", .tag = .expression_type_mismatch },
        .{ .expression = "@panic(@print())", .tag = .expression_type_mismatch },
        .{ .expression = "@panic([true])", .tag = .expression_type_mismatch },
        .{ .expression = "@panic", .tag = .unsupported_body_expression },
        .{ .expression = "{@panic(\"stop\")\n@print(\"unreachable\")}", .tag = .unreachable_code },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let main: () = {s}", .{case.expression});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "panic.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("panic case {s}: {any}\n", .{ source, module.diagnostics.items });
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "ascription diagnoses arity types exact mismatches and interpolation source spans" {
    const Case = struct { expression: []const u8, tag: Module.Diagnostic.Tag, token: []const u8 };
    for ([_]Case{
        .{ .expression = "@as()", .tag = .argument_count_mismatch, .token = "(" },
        .{ .expression = "@as(int)", .tag = .argument_count_mismatch, .token = "(" },
        .{ .expression = "@as(int, 1, 2)", .tag = .argument_count_mismatch, .token = "(" },
        .{ .expression = "@as(missing, 1)", .tag = .unknown_type, .token = "missing" },
        .{ .expression = "@as(true, 1)", .tag = .not_a_type, .token = "true" },
        .{ .expression = "@as(1, 1)", .tag = .unsupported_type, .token = "1" },
        .{ .expression = "@as(bool, 1)", .tag = .literal_type_mismatch, .token = "1" },
        .{ .expression = "@as(int, true)", .tag = .literal_type_mismatch, .token = "true" },
        .{ .expression = "@as(int, @as(uint, 1))", .tag = .expression_type_mismatch, .token = "(" },
        .{ .expression = "@as(i16, @as(i8, 1))", .tag = .expression_type_mismatch, .token = "(" },
        .{ .expression = "@as([]int, [true])", .tag = .literal_type_mismatch, .token = "true" },
        .{ .expression = "@as((int) -> int, true)", .tag = .literal_type_mismatch, .token = "true" },
        .{ .expression = "@as(void, true)", .tag = .literal_type_mismatch, .token = "true" },
        .{ .expression = "@as(int, @print())", .tag = .expression_type_mismatch, .token = "(" },
        .{ .expression = "@as(u128, 340282366920938463463374607431768211456)", .tag = .literal_out_of_range, .token = "340282366920938463463374607431768211456" },
        .{ .expression = "@as(int, -@as(uint, 1))", .tag = .unsupported_body_expression, .token = "-" },
        .{ .expression = "@as", .tag = .unsupported_body_expression, .token = "@as" },
        .{ .expression = "\"é{@as(u8, 256)}\"", .tag = .literal_out_of_range, .token = "256" },
        .{ .expression = "\"{@as(missing, 1)}\"", .tag = .unknown_type, .token = "missing" },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f: () -> void = @println({s})", .{case.expression});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "as-error.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(case.tag, diagnostic.tag);
        try std.testing.expectEqualStrings(case.token, module.sourceSlice(diagnostic.span).?);
    }
}

test "ascription contextual bounds cover every integer width without conversions" {
    for ([_][]const u8{ "i8", "u8", "i16", "u16", "i32", "u32", "i64", "u64", "i128", "u128", "int", "uint" }) |name| {
        const bits: u8 = if (std.mem.eql(u8, name, "int") or std.mem.eql(u8, name, "uint")) @intCast(Ir.native_pointer_bits) else try std.fmt.parseInt(u8, name[1..], 10);
        const signed = name[0] == 'i';
        const max: u128 = if (bits == 128 and !signed) std.math.maxInt(u128) else (@as(u128, 1) << @intCast(bits - @as(u8, @intFromBool(signed)))) - 1;
        for ([_]bool{ false, true }) |overflow| {
            if (overflow and max == std.math.maxInt(u128)) continue;
            const source = try std.fmt.allocPrint(std.testing.allocator, "let f: () -> {s} = @as({s}, {d})", .{ name, name, max + @intFromBool(overflow) });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "as-bounds.nov", source);
            defer module.deinit();
            var sema = try Sema.analyzeFunctions(&module);
            defer sema.deinit();
            try std.testing.expectEqual(overflow, module.hasErrors());
            if (overflow) try std.testing.expectEqual(Module.Diagnostic.Tag.literal_out_of_range, module.diagnostics.items[0].tag);
        }
        const minimum_magnitude: u128 = if (signed) @as(u128, 1) << @intCast(bits - 1) else 0;
        for ([_]bool{ false, true }) |overflow| {
            const source = try std.fmt.allocPrint(std.testing.allocator, "let f: () -> {s} = @as({s}, -{d})", .{ name, name, minimum_magnitude + @intFromBool(overflow) });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "as-minimum.nov", source);
            defer module.deinit();
            var sema = try Sema.analyzeFunctions(&module);
            defer sema.deinit();
            try std.testing.expectEqual(overflow, module.hasErrors());
            if (overflow) try std.testing.expectEqual(Module.Diagnostic.Tag.literal_out_of_range, module.diagnostics.items[0].tag);
        }
    }
}

test "interpolation diagnoses names grammar types scopes and exact source bytes" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag, token: []const u8 };
    for ([_]Case{
        .{ .source = "let f: (n: int) -> str = \"{missing}\"", .tag = .unknown_name, .token = "missing" },
        .{ .source = "let f: () -> str = {let text = \"{text}\"\ntext}", .tag = .unknown_name, .token = "text" },
        .{ .source = "let f: () -> str = {let text = \"{later}\"\nlet later = true\ntext}", .tag = .unknown_name, .token = "later" },
        .{ .source = "let f: () -> str = {if true {let hidden = true\n}\n\"{hidden}\"}", .tag = .unknown_name, .token = "hidden" },
        .{ .source = "let f: (n: int) -> str = \"{}\"", .tag = .invalid_interpolation, .token = "{}" },
        .{ .source = "let f: (n: int) -> str = \"{n\"", .tag = .invalid_interpolation, .token = "{n" },

        .{ .source = "let f: (n: int) -> str = \"}\"", .tag = .invalid_interpolation, .token = "}" },
        .{ .source = "let f: (n: int) -> str = \"{n:02}\"", .tag = .invalid_interpolation, .token = "{n:02}" },
        .{ .source = "let f: (n: int) -> str = \"{n()}\"", .tag = .not_callable, .token = "(" },
        .{ .source = "let f: (n: int) -> str = \"{{n}}\"", .tag = .invalid_interpolation, .token = "{{n}}" },
        .{ .source = "let f: (n: int) -> str = \"{n + 1.5}\"", .tag = .literal_type_mismatch, .token = "1.5" },
        .{ .source = "let f: (n: int) -> str = \"{if}\"", .tag = .invalid_interpolation, .token = "{if}" },

        .{ .source = "let f: (n: int) -> str = \"{f(n, n)}\"", .tag = .argument_count_mismatch, .token = "(" },
        .{ .source = "let f: (n: int) -> str = \"é{n + missing}\"", .tag = .unknown_name, .token = "missing" },
        .{ .source = "let f: (n: int) -> str = \"{f(true)}\"", .tag = .literal_type_mismatch, .token = "true" },
        .{ .source = "let f: (n: int) -> str = \"{f(\"text\")}\"", .tag = .literal_type_mismatch, .token = "\"text\"" },
        .{ .source = "let f: (n: int) -> str = \"{f(n); n}\"", .tag = .invalid_interpolation, .token = "{f(n); n}" },
        .{ .source = "let f: (n: int) -> str = \"{n + (1}\"", .tag = .invalid_interpolation, .token = "{n + (1}" },
        .{ .source = "let f: (n: int) -> str = \"{f(n) n}\"", .tag = .invalid_interpolation, .token = "{f(n) n}" },
        .{ .source = "let f: (n: int) -> str = \"{return n}\"", .tag = .invalid_interpolation, .token = "{return n}" },
        .{ .source = "let f: (n: int) -> str = \"{n}}\"", .tag = .invalid_interpolation, .token = "}" },
        .{ .source = "let unit: () = {}\nlet f: () -> str = \"{unit()}\"", .tag = .unsupported_interpolation_type, .token = "unit()" },
        .{ .source = "let f: () -> str = \"{f}\"", .tag = .unsupported_interpolation_type, .token = "f" },
        .{ .source = "let f: (n: () -> int) -> str = \"{n}\"", .tag = .unsupported_interpolation_type, .token = "n" },
        .{ .source = "let f: (n: int) -> int = \"{n}\"", .tag = .expression_type_mismatch, .token = "\"{n}\"" },
        .{ .source = "let f: (n: int) -> str = \"{n}a\\xFF\"", .tag = .invalid_literal, .token = "\\" },
        .{ .source = "let f: (n: int) -> str = \"a\\xFF{n}\"", .tag = .invalid_literal, .token = "\\" },
        .{ .source = "let f: (n: int) -> str = \"{n}\xff\"", .tag = .invalid_literal, .token = "\xff" },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "interpolation-error.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(case.tag, diagnostic.tag);
        try std.testing.expectEqualStrings(case.token, module.sourceSlice(diagnostic.span).?);
    }
}

test "printing ignores unannotated toString but ordinary calls still work" {
    const source =
        \\let R=struct{value:int,
        \\let toString:(r:R)->str="ordinary"
        \\}
        \\let E=enum{one,
        \\let toString:()->bool=true
        \\}
        \\let U=union{value:R,
        \\let toString:()->bool=true
        \\}
        \\let f:(r:R,u:U,e:E)={
        \\@println(r,[r],u,e)
        \\@println("{r} {[r]} {u} {e}")
        \\@println(r.toString())
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "ordinary-toString.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    try std.testing.expectEqual(@as(usize, 3), sema.ir.formatting.items.len);
    for (sema.ir.formatting.items) |entry| try std.testing.expect(entry.formatter == null);
    var calls: usize = 0;
    for (sema.ir.functions.items) |function| if (function.body) |body| {
        for (body.instructions) |instruction| if (instruction.op == .call) {
            calls += 1;
        };
    };
    try std.testing.expectEqual(@as(usize, 1), calls);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
}

test "printing does not use unannotated toString to hide unprintable fields" {
    for ([_][]const u8{ "@println(r)", "@println([r])", "@println(\"{r}\")" }) |expression| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ "let R=struct{callback:()->int,\nlet toString:(r:R)->str=\"ordinary\"\n}\nlet f:(r:R)=", expression });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "no-hidden-hook.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "stringify rejects local and field annotations" {
    for ([_][]const u8{
        "let f:()={@[stringify]\nlet format:(x:int)->str=\"bad\"\n}",
        "let S=struct{@[stringify]\nx:int,}",
        "@[stringify()]\nlet f:()->str=\"bad\"",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "misplaced-stringify.nov", source);
        defer module.deinit();
        if (module.hasErrors()) continue;
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "printing structural aggregates and explicit hooks lower" {
    const source =
        \\let E=enum{first,second,}
        \\let R=struct{items:[][]int,kind:E,}
        \\let U=union{none,some:R,}
        \\let Hook=struct{value:int,
        \\@[stringify]
        \\let format:(h:Hook)->str="custom"
        \\}
        \\let HookEnum=enum{one,
        \\@[stringify]
        \\let toString:(e:HookEnum)->str="enum hook"
        \\}
        \\let f:(r:R,u:U,h:Hook,a:[]Hook,e:HookEnum)={
        \\@println(r,u,h,a,e)
        \\@println("{r} {u} {h} {a} {e}")
        \\}
        \\let main:()={let a:[]int=[]
        \\@println(a,[true],E.first)
        \\[true] |> @println
        \\int |> @println
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "printing.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer std.debug.print("printing diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var hooks: usize = 0;
    for (sema.ir.functions.items) |function| if (function.body) |body| {
        for (body.instructions) |instruction| {
            if (instruction.op == .call) hooks += 1;
        }
    };
    try std.testing.expectEqual(@as(usize, 4), hooks);
}

fn testReadonlyStringifyFrontend(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "readonly-stringify.nov",
        \\let S=struct{value:int,
        \\@[stringify]
        \\let format:(s:&S)->str="S:{s.value}"
        \\}
        \\let U=union{some:S,none,
        \\@[stringify]
        \\let format:(u:&U)->str="U"
        \\}
        \\let E=enum{one,
        \\@[stringify]
        \\let format:(e:&E)->str="E"
        \\}
        \\let Box:(T:type)->type=struct{value:T,
        \\@[stringify]
        \\let format:(b:&@This())->str="box:{b.value}"
        \\}
        \\let Alias=Box(bool)
        \\let Outer=struct{items:[][]Alias,s:S,u:U,e:E,}
        \\let show:(outer:Outer,s:S,u:U,e:E,b:Alias)={@println(outer,s,u,e,b)
        \\@println("{outer}{s}{u}{e}{b}")}
        \\let snapshot:(p:&mut S)={@println(p.*)
        \\@println("{p.*}")}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer if (module.hasErrors()) std.debug.print("readonly stringify: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var hooks: usize = 0;
    for (sema.ir.formatting.items) |entry| {
        const formatter = entry.formatter orelse continue;
        hooks += 1;
        const hook = sema.ir.getFunction(formatter).?;
        try std.testing.expect(hook.body != null);
        const parameter = sema.ir.getType(sema.ir.getType(hook.ty).?.function.params[0]).?.reference;
        try std.testing.expect(!parameter.mutable);
        try std.testing.expectEqual(entry.ty, parameter.child);
    }
    try std.testing.expectEqual(@as(usize, 4), hooks);
    var reads: usize = 0;
    for (sema.ir.functions.items) |function| if (function.body) |body| {
        for (body.instructions) |instruction| switch (instruction.op) {
            .borrow_read => reads += 1,
            .borrow_start, .call => return error.UnexpectedFrontendStringifyLoanOrCall,
            else => {},
        };
    };
    try std.testing.expect(reads >= 2);
}

test "readonly stringify frontend preserves snapshots without loans under OOM" {
    try testReadonlyStringifyFrontend(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyStringifyFrontend, .{});
}

fn testReadonlyStringifyOrdering(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "readonly-stringify-order.nov",
        \\let S=struct{value:int,
        \\@[stringify]
        \\let format:(s:&S)->str="formatted"
        \\}
        \\let show:(s:S,p:&S)={@println(s,{@assert(true)
        \\"later"})
        \\@print(p.*,{@assert(true)
        \\"last"})}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    const function = sema.entries[@backingInt(module.lookup("show").?)].function.?;
    const instructions = sema.ir.getFunction(function).?.body.?.instructions;
    var assertion: ?usize = null;
    var prints: usize = 0;
    var conversions: usize = 0;
    for (instructions, 0..) |instruction, index| switch (instruction.op) {
        .to_string => |operand| {
            conversions += 1;
            try std.testing.expect(sema.ir.getType(instruction.ty).? == .string);
            try std.testing.expect(sema.ir.getType(instructions[@backingInt(operand)].ty).? == .record);
            try std.testing.expect(@backingInt(operand) < index);
            try std.testing.expect(if (conversions == 1) instructions[@backingInt(operand)].op == .parameter else instructions[@backingInt(operand)].op == .borrow_read);
        },
        .assertion => assertion = index,
        .print => |print| {
            prints += 1;
            try std.testing.expectEqual(@as(usize, 2), print.args.len);
            const first = @backingInt(print.args[0]);
            try std.testing.expect(instructions[first].op == .to_string);
            try std.testing.expect(first < assertion.?);
            try std.testing.expect(assertion.? < @backingInt(print.args[1]));
            try std.testing.expect(@backingInt(print.args[1]) < index);
            try std.testing.expectEqual(prints == 1, print.newline);
            assertion = null;
        },
        .borrow_start, .call => return error.UnexpectedFrontendStringifyLoanOrCall,
        else => {},
    };
    try std.testing.expectEqual(@as(usize, 2), prints);
    try std.testing.expectEqual(@as(usize, 2), conversions);
    try std.testing.expectEqual(@as(usize, 1), sema.ir.formatting.items.len);
    const formatter = sema.ir.formatting.items[0].formatter.?;
    try std.testing.expect(sema.ir.getFunction(formatter).?.body != null);
}

test "readonly stringify root conversion precedes later print arguments under OOM" {
    try testReadonlyStringifyOrdering(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyStringifyOrdering, .{});
}

test "readonly stringify rejects mutable wrong child and malformed signatures" {
    for ([_][]const u8{
        "(s:&mut S)->str=\"bad\"",
        "(s:&Other)->str=\"bad\"",
        "(s:&[]S)->str=\"bad\"",
        "(s:&S)->&S=s",
        "(s:&S,extra:int)->str=\"bad\"",
        "(s:&S)->bool=true",
        "(s:&S,x:`T)->str=\"bad\"",
    }) |signature| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{
            "let Other=struct{}\nlet S=struct{@[stringify]\nlet format:", signature,
            "\n}\nlet show:(s:S)=@println(s)",
        });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "invalid-readonly-stringify.nov", source);
        defer module.deinit();
        if (module.hasErrors()) {
            try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_stringify_declaration, module.diagnostics.items[0].tag);
            continue;
        }
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("readonly signature {s}: {any}\n", .{ signature, module.diagnostics.items });
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expect(module.hasErrors());
    }
}

fn testNestedFormatting(allocator: std.mem.Allocator) !void {
    const source =
        \\let Color=enum{red,blue,}
        \\let Skip=struct{callbacks:[]()->int,}
        \\let Box:(T:type)->type=struct{value:T,skip:Skip,
        \\@[stringify]
        \\let format:(b:@This())->str="box:{b.value}"
        \\}
        \\let Alias=Box(bool)
        \\let Entry=struct{name:str,boxes:[][]Alias,color:Color,}
        \\let Message=union{entry:Entry,boxed:Alias,none,}
        \\let show:(message:Message)={@println(message)
        \\@println("{message}")}
    ;
    var module = try Module.init(allocator, "nested-formatting.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("nested formatting diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    try std.testing.expectEqual(@as(usize, 4), sema.ir.formatting.items.len);
    for ([_][]const u8{ "Color", "Box(bool)", "Entry", "Message" }) |name| {
        var found = false;
        for (sema.ir.formatting.items) |entry| {
            if (!std.mem.eql(u8, name, entry.display_name)) continue;
            found = true;
            if (std.mem.eql(u8, name, "Box(bool)")) {
                const record = sema.ir.getType(entry.ty).?.record;
                const method = module.lookupConcreteStringifier(@fromBackingInt(@intCast(record.identity)), @backingInt(entry.ty)).?;
                try std.testing.expect(module.getDeclaration(method).?.stringify);
                try std.testing.expectEqualStrings("format", module.getDeclaration(method).?.name);
                const hook = sema.ir.getFunction(entry.formatter.?).?;
                try std.testing.expect(hook.body != null);
                try std.testing.expect(!hook.is_closure);
                try std.testing.expectEqual(entry.ty, sema.ir.getType(hook.ty).?.function.params[0]);
            } else try std.testing.expect(entry.formatter == null);
        }
        try std.testing.expect(found);
    }
    for (sema.ir.functions.items) |function| if (function.body) |body| {
        // The only calls are backend metadata references, never duplicate
        // frontend calls on nested values.
        for (body.instructions) |instruction| try std.testing.expect(instruction.op != .call);
    };
}

test "printing nested generic hooks owns metadata and lowers bodies under every allocation failure" {
    try testNestedFormatting(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNestedFormatting, .{});
}

test "printing nested malformed hooks and backend only hook bodies diagnose" {
    for ([_]struct { hook: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .hook = "@[stringify]\nlet toString:()->str=\"bad\"", .tag = .invalid_to_string },
        .{ .hook = "@[stringify]\nlet toString:(r:R)->bool=true", .tag = .invalid_to_string },
        .{ .hook = "@[stringify]\nlet toString:(r:R)->str=missing", .tag = .unknown_name },
    }) |case| {
        for ([_][]const u8{ "@println(value)", "@println(\"{value}\")" }) |expression| {
            const source = try std.mem.concat(std.testing.allocator, u8, &.{ "let R=struct{\n", case.hook, "\n}\nlet Outer=struct{items:[][]R,}\nlet f:(value:Outer)=", expression });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "nested-printing-error.nov", source);
            defer module.deinit();
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expect(!sema.lowering_complete);
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        }
    }
}

fn testTypeOfLexicalValues(allocator: std.mem.Allocator) !void {
    const source =
        \\let global=42
        \\let R=struct{n:int,}
        \\let Box:(T:type)->type=struct{value:T,}
        \\let main:(p:u8)={
        \\let n=1
        \\let mut m:u16=2
        \\let a:[]@TypeOf(p)=[p]
        \\let r:R=R.[n=n]
        \\let f:(u8)->u8=(v:u8)->u8 {v}
        \\let n2:@TypeOf(n)=n
        \\let g:@TypeOf(global)=n2
        \\let a2:@TypeOf(a)=a
        \\let r2:@TypeOf(r)=r
        \\let f2:@TypeOf(f)=f
        \\let b:Box(@TypeOf(p))=Box(@TypeOf(p)).[value=p]
        \\let borrowed=&m
        \\let inspect=(){let x:@TypeOf(m)=3
        \\@println(@TypeOf(m),"{@TypeOf(borrowed)}")}
        \\let generic:(v:`T)->`T={let x:@TypeOf(m)=3
        \\let same:@TypeOf(v)=v
        \\same}
        \\inspect()
        \\let exact:u8=generic(p)
        \\let cast=@as(@TypeOf(p),4)
        \\@println(@TypeOf(p),@TypeOf(n),@TypeOf(a2),@TypeOf(r2),@TypeOf(f2),g,b,exact,cast)
        \\}
    ;
    var module = try Module.init(allocator, "typeof-body.nov", source);
    defer module.deinit();
    if (module.hasErrors()) std.debug.print("typeof parse: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("typeof body: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    for ([_][]const u8{ "u8", "u16", "[]u8", "R" }) |expected| {
        var found = false;
        for (sema.ir.constants.items) |constant| {
            if (constant.value == .string and std.mem.eql(u8, constant.value.string, expected)) found = true;
        }
        try std.testing.expect(found);
    }
    for (sema.ir.functions.items) |function| {
        try std.testing.expectEqual(@as(usize, 0), function.captures.len);
        if (function.body) |body| for (body.instructions) |instruction| {
            try std.testing.expect(!instruction.boxed);
            try std.testing.expect(instruction.op != .capture_value and instruction.op != .capture_cell);
        };
    }
}

test "TypeOf lexical values lower without runtime captures under OOM" {
    try testTypeOfLexicalValues(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTypeOfLexicalValues, .{});
}

fn testTypeOfTemplateRejection(allocator: std.mem.Allocator, body: []const u8) !void {
    const source = try std.fmt.allocPrint(allocator, "let main:()={{let f:(v:`T)->`T=v\n{s}\n}}", .{body});
    defer allocator.free(source);
    var module = try Module.init(allocator, "typeof-template.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    errdefer std.debug.print("typeof template rejection: {s}: {any}\n", .{ body, module.diagnostics.items });
    try std.testing.expect(!sema.lowering_complete);
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    const diagnostic = module.diagnostics.items[0];
    try std.testing.expectEqual(Module.Diagnostic.Tag.not_a_value, diagnostic.tag);
    try std.testing.expectEqualStrings("f", module.sourceSlice(diagnostic.span).?);
}

test "TypeOf rejects local templates after specialization and across lexical scopes" {
    for ([_][]const u8{
        "let x:u8=f(1)\n@println(@TypeOf(f),x)",
        "@println(\"{@TypeOf(f)}\")",
        "let invalid:@TypeOf(f)=()->void {}",
        "let outer=(){@println(@TypeOf(f))}\nouter()",
        "let outer:(v:`U)->`U={@println(@TypeOf(f))\nv}\nlet x:u8=outer(1)",
        "let outer:(v:`U)->@TypeOf(f)=()->void {}\nlet x=outer(1)",
        "let outer:(v:`U)->`U={let inner=(){@println(@TypeOf(f))}\ninner()\nv}\nlet x:u8=outer(1)",
    }) |body| try testTypeOfTemplateRejection(std.testing.allocator, body);
}

test "TypeOf template rejection rolls back under OOM" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTypeOfTemplateRejection, .{"let outer:(v:`U)->@TypeOf(f)=()->void {}\nlet x=outer(1)"});
}

fn testTypeOfSpecializedValue(allocator: std.mem.Allocator) !void {
    const source =
        \\let main:()={let f:(v:`T)->`T=v
        \\let specialized:(u8)->u8=f
        \\let same:@TypeOf(specialized)=specialized
        \\let outer=(){@println(@TypeOf(specialized))}
        \\let generic:(v:`U)->`U={@println(@TypeOf(specialized))
        \\v}
        \\let signature:(v:`U)->@TypeOf(specialized)=specialized
        \\let callback:(u8)->u8=signature(true)
        \\let x:u8=generic(same(1))
        \\outer()
        \\@println(@TypeOf(specialized),"{@TypeOf(specialized)}",callback(x))}
    ;
    var module = try Module.init(allocator, "typeof-specialized.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("typeof specialized: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "TypeOf concrete specialized variables remain queryable under OOM" {
    try testTypeOfSpecializedValue(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTypeOfSpecializedValue, .{});
}

fn testTypeOfExpressionIsolation(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/typeof-isolation.nov",
        \\let lib=@import("lib.nov")
        \\let main:()={let mut x:u8=1
        \\let p=&x
        \\let inspect=(){@println(@TypeOf(&x),@TypeOf(p.*),@TypeOf({x+=1
        \\x}),@TypeOf(lib.generic(x)),@TypeOf(lib.effect()))}
        \\let y:@TypeOf(x+1)=2
        \\let result:@TypeOf(lib.generic(x))=y
        \\inspect()
        \\@println(result,p.*)}
    );
    const library = try comp.addSource("/lib.nov", "@[public]\nlet effect:()->int=1\n@[public]\nlet generic:(x:`T)->`T=missing");
    comp.setRoot(root);
    const module = comp.getModule(root).?;
    const import_id = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = import_id }).?, .target = library, .named = false, .span = module.getDeclaration(import_id).?.name_span });
    var sema = try Lowering.lowerCompilation(&comp);
    defer sema.deinit();
    errdefer if (comp.hasErrors()) {
        for (comp.modules.items) |owner| std.debug.print("TypeOf isolation: {any} {any}\n", .{ owner.source.ast.errors, owner.diagnostics.items });
    };
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    for (module.declarations.items) |decl| try std.testing.expect(decl.function_template == null);
    for (sema.ir.functions.items) |function| {
        try std.testing.expectEqual(@as(usize, 0), function.captures.len);
        if (function.body) |body| for (body.instructions) |instruction| {
            try std.testing.expect(!instruction.boxed);
            try std.testing.expect(instruction.op != .capture_value and instruction.op != .capture_cell);
        };
    }
}

test "TypeOf expressions snapshot borrowed lexical metadata without captures demands or specializations under OOM" {
    try testTypeOfExpressionIsolation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTypeOfExpressionIsolation, .{});
}

fn testTypeOfLexicalValidation(allocator: std.mem.Allocator, body: []const u8, expected: ?Module.Diagnostic.Tag) !void {
    const source = try std.fmt.allocPrint(allocator, "let g:int=1\nlet main:()={{let mut a:int=1\nlet p:&int=&a\nlet mut s=\"a\"\nlet mut items=[1]\n{s}\n}}", .{body});
    defer allocator.free(source);
    var module = try Module.init(allocator, "typeof-lexical-validation.nov", source);
    defer module.deinit();
    const count = module.declarations.items.len;
    var sema = Lowering.lower(&module) catch |err| {
        try std.testing.expectEqual(count, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    errdefer if (module.hasErrors()) {
        std.debug.print("TypeOf lexical validation: {s}: {any} {any}\n", .{ body, module.source.ast.errors, module.diagnostics.items });
    };
    if (expected) |tag| {
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
    } else {
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
        for (sema.ir.functions.items) |function| try std.testing.expectEqual(@as(usize, 0), function.captures.len);
    }
    try std.testing.expectEqual(count, module.declarations.items.len);
    try std.testing.expectEqual(@as(usize, 0), module.expression_query_depth);
}

test "TypeOf validation preserves readonly lexical capabilities and converter isolation under OOM" {
    for ([_]struct { body: []const u8, tag: ?Module.Diagnostic.Tag }{
        .{ .body = "@println(@TypeOf({p.*=2}))", .tag = .immutable_assignment },
        .{ .body = "@println(@TypeOf(&g))", .tag = .unsupported_borrow },
        .{ .body = "@println(@TypeOf(&s[0]))", .tag = .unsupported_borrow },
        .{ .body = "@println(@TypeOf({let q=p\nq.*}))", .tag = .unsupported_borrow },
        .{ .body = "@println(@TypeOf((a:int)->int{a}))", .tag = null },
        .{ .body = "let inspect=(){@println(@TypeOf({let q=&a\nq.*}))}\ninspect()\n@println(p.*)", .tag = null },
        .{ .body = "let inspect=(){@println(@TypeOf(\"{a} {p.*} {items[999]}\"))}\ninspect()\n@println(p.*,s,items)", .tag = null },
    }) |case| {
        try testTypeOfLexicalValidation(std.testing.allocator, case.body, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTypeOfLexicalValidation, .{ case.body, case.tag });
    }
}

test "TypeOf body rejects nonvalues expressions and invisible bindings" {
    for ([_]struct { body: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .body = "let y:@TypeOf()=1", .tag = .argument_count_mismatch },
        .{ .body = "let y:@TypeOf(x,x)=1", .tag = .argument_count_mismatch },
        .{ .body = "let y:@TypeOf(missing)=1", .tag = .unknown_name },
        .{ .body = "let y:@TypeOf(int)=1", .tag = .invalid_type_query_operand },
        .{ .body = "let y:@TypeOf(true+false)=1", .tag = .operator_not_supported },
        .{ .body = "let y:@TypeOf(@panic(\"no\"))=1", .tag = .literal_type_mismatch },
        .{ .body = "let y:@TypeOf({x=2\nx})=1", .tag = .immutable_assignment },
        .{ .body = "let y=@TypeOf(x)", .tag = .not_a_value },
        .{ .body = "if true {let hidden=1\n}\nlet y:@TypeOf(hidden)=1", .tag = .unknown_name },
        .{ .body = "let inspect=(){let y:@TypeOf(later)=1\n}\nlet later=1", .tag = .unknown_name },
        .{ .body = "let inspect:(v:`T)->`T={let y:@TypeOf(later)=1\nv}\nlet later=1\nlet result=inspect(true)", .tag = .unknown_name },
        .{ .body = "let y:x=1", .tag = .unknown_type },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let main:(x:int)={{\n{s}\n}}", .{case.body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "typeof-error.nov", source);
        defer module.deinit();
        errdefer std.debug.print("typeof source: {s} parse: {any}\n", .{ source, module.source.ast.errors });
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("typeof rejection: {s}: {any}\n", .{ case.body, module.diagnostics.items });
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
    }
}

test "TypeOf body imports require visible namespace values" {
    for ([_]struct { operand: []const u8, public: bool = true, valid: bool = false }{
        .{ .operand = "lib.value", .valid = true },
        .{ .operand = "lib.value", .public = false },
        .{ .operand = "lib" },
        .{ .operand = "lib.Alias" },
    }) |case| {
        var comp = Compilation.init(std.testing.allocator);
        defer comp.deinit();
        const source = try std.fmt.allocPrint(std.testing.allocator, "let lib=@import(\"lib.nov\")\nlet main:()={{let n:@TypeOf({s})=1\n@println(\"{{@TypeOf(n)}}\")}}", .{case.operand});
        defer std.testing.allocator.free(source);
        const root = try comp.addSource("main.nov", source);
        const library = try comp.addSource("lib.nov", if (case.public) "@[public]\nlet value:u8=1\n@[public]\nlet Alias=u8" else "let value:u8=1\nlet Alias=u8");
        const module = comp.getModule(root).?;
        const local = module.lookup("lib").?;
        try comp.imports.append(std.testing.allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
        var sema = try Lowering.lowerCompilation(&comp);
        defer sema.deinit();
        try std.testing.expectEqual(!case.valid, comp.hasErrors());
        try std.testing.expectEqual(case.valid, sema.lowering_complete);
        if (case.valid) try sema.ir.verify();
    }
}

test "printing compile time types produces canonical string constants" {
    const source =
        \\let S=struct{x:int,}
        \\let Alias=S
        \\let Ints=[]int
        \\let E=enum{one,}
        \\let Box:(T:type)->type=struct{value:T,
        \\let show:(b:@This())={@println(T,@This())}
        \\}
        \\let show:(x:`T)={@println(`T,"{`T}")}
        \\let B=Box(bool)
        \\let main:()={
        \\@println(int,uint,[]int,S,Alias,E,Box(bool),(int)->bool,void)
        \\@println("{int} {S} {Ints} {Alias}")
        \\show(true)
        \\let b:B=B.[value=true]
        \\b.show()
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "type-printing.nov", source);
    defer module.deinit();
    errdefer std.debug.print("type printing initial parse: {any}, diagnostics: {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer std.debug.print("type printing parse: {any}, diagnostics: {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    const integer = try std.fmt.allocPrint(std.testing.allocator, "i{d}", .{Ir.native_pointer_bits});
    defer std.testing.allocator.free(integer);
    const array = try std.fmt.allocPrint(std.testing.allocator, "[]{s}", .{integer});
    defer std.testing.allocator.free(array);
    for ([_][]const u8{ integer, array, "S", "E", "Box(bool)", "bool", "void" }) |expected| {
        var found = false;
        for (sema.ir.constants.items) |constant| {
            if (constant.value == .string and std.mem.eql(u8, constant.value.string, expected)) found = true;
        }
        try std.testing.expect(found);
    }
}

test "printing imported private hooks never falls back to structural fields" {
    const Hook = struct { declaration: []const u8, printable: bool };
    for ([_]bool{ false, true }) |generic| {
        for ([_]Hook{
            .{ .declaration = "", .printable = true },
            .{ .declaration = "let toString:()->bool=true\n", .printable = true },
            .{ .declaration = "@[stringify]\nlet format:(r:@This())->str=\"redacted\"\n", .printable = false },
            .{ .declaration = "@[stringify]\nlet format:(r:&@This())->str=\"redacted\"\n", .printable = false },
            .{ .declaration = "@[stringify]\nlet toString:()->str=\"malformed\"\n", .printable = false },
            .{ .declaration = "@[public]\n@[stringify]\nlet format:(r:@This())->str=\"redacted\"\n", .printable = true },
            .{ .declaration = "@[public]\n@[stringify]\nlet format:(r:&@This())->str=\"redacted\"\n", .printable = true },
            .{ .declaration = "@[public]\n@[stringify]\nlet toString:()->str=\"malformed\"\n", .printable = false },
        }) |hook| {
            const library_source = try std.mem.concat(std.testing.allocator, u8, &.{
                "@[public]\n",                  if (generic) "let R:(T:type)->type=struct{secret:T,\n" else "let R=struct{secret:str,\n",
                hook.declaration,               "}\n@[public]\nlet make:()->",
                if (generic) "R(str)" else "R", "=",
                if (generic) "R(str)" else "R", ".[secret=\"secret\"]\n",
            });
            defer std.testing.allocator.free(library_source);
            for ([_][]const u8{
                "@println(lib.make())",
                "@println(\"{lib.make()}\")",
                "@println([lib.make()])",
                "@println(\"{[lib.make()]}\")",
                "@println(Outer.[items=[[lib.make()]]])",
                "@println(@as(Message,.item[lib.make()]))",
            }) |expression| {
                const root_source = try std.mem.concat(std.testing.allocator, u8, &.{
                    "let lib=@import(\"lib.nov\")\nlet Alias=",                                                if (generic) "lib.R(str)" else "lib.R",
                    "\nlet Outer=struct{items:[][]Alias,}\nlet Message=union{item:Alias,none,}\nlet main:()=", expression,
                });
                defer std.testing.allocator.free(root_source);
                var comp = Compilation.init(std.testing.allocator);
                defer comp.deinit();
                const root = try comp.addSource("main.nov", root_source);
                const library = try comp.addSource("lib.nov", library_source);
                const module = comp.getModule(root).?;
                const local = module.lookup("lib").?;
                try comp.imports.append(std.testing.allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
                var sema = try Lowering.lowerCompilation(&comp);
                defer sema.deinit();
                errdefer std.debug.print("import printing generic={any}, hook={s}, expression={s}: {any}\n", .{ generic, hook.declaration, expression, module.diagnostics.items });
                try std.testing.expectEqual(!hook.printable, comp.hasErrors());
                try std.testing.expectEqual(hook.printable, sema.lowering_complete);
                if (hook.printable) {
                    try sema.ir.verify();
                    var found = false;
                    for (sema.ir.formatting.items) |entry| {
                        if (!std.mem.eql(u8, entry.display_name, if (generic) "R(str)" else "R")) continue;
                        found = true;
                        try std.testing.expectEqual(library, sema.ir.getType(entry.ty).?.record.source);
                        if (std.mem.indexOf(u8, hook.declaration, "@[stringify]") != null) {
                            try std.testing.expect(sema.ir.getFunction(entry.formatter.?).?.body != null);
                        } else try std.testing.expect(entry.formatter == null);
                    }
                    try std.testing.expect(found);
                } else {
                    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
                    try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_to_string, module.diagnostics.items[0].tag);
                }
            }
        }
    }
}

test "printing types respects imported namespace visibility" {
    for ([_]bool{ false, true }) |public| {
        var comp = Compilation.init(std.testing.allocator);
        defer comp.deinit();
        const root = try comp.addSource("main.nov", "let lib=@import(\"lib.nov\")\nlet main:()={@println(lib.S)\n@println(\"{lib.S}\")}\n");
        const library = try comp.addSource("lib.nov", if (public) "@[public]\nlet S=struct{x:int,}" else "let S=struct{x:int,}");
        const module = comp.getModule(root).?;
        const local = module.lookup("lib").?;
        try comp.imports.append(std.testing.allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
        var sema = try Lowering.lowerCompilation(&comp);
        defer sema.deinit();
        try std.testing.expectEqual(!public, comp.hasErrors());
        try std.testing.expectEqual(public, sema.lowering_complete);
        if (public) try sema.ir.verify();
    }
}

test "printing malformed explicit hooks never falls back" {
    for ([_][]const u8{
        "@[stringify]\nlet toString:()->str=\"bad\"",
        "@[stringify]\nlet toString:(r:R)->bool=true",
        "@[stringify]\nlet toString:(r:R,extra:str)->str=extra",
    }) |hook| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ "let R=struct{\n", hook, "\n}\nlet main:()=@println(R.[])" });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "bad-print-hook.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_to_string, module.diagnostics.items[0].tag);
    }
}

test "printing ordinary values is not speculative type resolution" {
    for ([_][]const u8{
        "let S=struct{x:int,}\nlet f:(value:S,items:[]int)={@println(value.x,@len(items),true)\n@println(\"{value.x} {@len(items)}\")}",
        "let value=true\nlet main:()=@println(value)",
        "let main:()=@println(@as(int,1)..@as(int,2))",
        "let main:()=@println(\"{@as(int,1)..@as(int,2)}\")",
        "let f:()={let r=0..1\nlet a=[r]\n@println(a[0])}",
        "let f:(x:bool)={let r=&x\n@println(x)\n@println(r.*)}",
        "let f:()={let x=true\nlet r=&x\n@println(x)\n@println(r.*)}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "value-printing.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("ordinary printing fixture: {s}\ndiagnostics: {any}\n", .{ source, module.diagnostics.items });
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
    for ([_][]const u8{
        "let main:()=@println(missing)",
        "let main:()={let x=int\n@println(x)}",
        "let f:(a:[]()->int)=@println(a)",
        "let f:(a:[]()->int)->str=\"{a}\"",
        "let main:()=@println(@print())",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "printing-error.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "record interpolation uses print signature diagnostics at the placeholder source" {
    for ([_]struct { declaration: []const u8, related: bool = false }{
        .{ .declaration = "let R=struct{s:str,\n@[stringify]\nlet toString:()->str=\"wrong\"\n}", .related = true },
        .{ .declaration = "let R=struct{s:str,\n@[stringify]\nlet toString:(r:R,extra:str)->str=r.s+extra\n}", .related = true },
        .{ .declaration = "let R=struct{s:str,\n@[stringify]\nlet toString:(r:R)->bool=true\n}", .related = true },
        .{ .declaration = "let Other=struct{s:str,}\nlet R=struct{s:str,\n@[stringify]\nlet toString:(r:Other)->str=r.s\n}", .related = true },
    }) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ case.declaration, "\nlet Alias=R\nlet f:(r:Alias)->str=\"prefix:{r}\"" });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "record-interpolation-error.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_to_string, diagnostic.tag);
        try std.testing.expectEqualStrings("r", module.sourceSlice(diagnostic.span).?);
        try std.testing.expectEqual(case.related, diagnostic.related != null);
        if (diagnostic.related) |related| try std.testing.expectEqualStrings("toString", module.sourceSlice(related).?);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
}

test "constructor trailing comma lowers scalar enum aggregate closure range globals and queries" {
    const source =
        \\let E=enum{red,blue}
        \\let S=struct{x:int}
        \\let U=union{number:int,color:E,record:S,callback:(int)->int,range:..int,none}
        \\let global:U=U.number[1,]
        \\let query=@TypeOf(U.number[2,])
        \\let identity:(x:`T)->`T=x
        \\let scalar:()->U=.number[
        \\  1,
        \\]
        \\let color:()->U=.color[.red,]
        \\let record:()->U=U.record[.[x=1],]
        \\let callback:()->U=.callback[(x:int)->int{x},]
        \\let range:()->U=U.range[1..2,]
        \\let generic:()->U=identity(U.number[3,])
        \\let empty:()->U=.none[]
    ;
    var module = try Module.init(std.testing.allocator, "constructor-comma.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("constructor comma: {any} parse={any}\n", .{ module.diagnostics.items, module.source.ast.errors });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "constructor trailing comma rejects ordinary indexes slices and writes" {
    for ([_][]const u8{
        "let f:(items:[]int)->int=items[0,]",
        "let at:(items:[]`T)->`T=items[0,]\nlet main:()->int=at([1])",
        "let cut:(items:`T)->`T=items[0..1,]\nlet main:()->str=cut(\"abc\")",
        "let f:(items:[]int)->[]int=items[0..1,]",
        "let f:(items:str)->rune=items[0,]",
        "let f:(items:str)->str=items[0..1,]",
        "let f:()={let mut items=[1]\nitems[0,]=2}",
        "let f:()={let mut items=[1]\nitems[0,]+=2}",
        "let f:()={let mut items=[1]\nlet p=&items[0,]\n}",
    }) |source| {
        errdefer std.debug.print("invalid index comma source: {s}\n", .{source});
        var module = try Module.init(std.testing.allocator, "invalid-index-comma.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "union constructors captures and coverage diagnose exact scalar boundaries" {
    const prefix = "let U=union{ok:int,err:str,none,flag:bool,}\n";
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f:()->U=.ok[true]", .tag = .literal_type_mismatch },
        .{ .source = "let f:()->U=1", .tag = .literal_type_mismatch },
        .{ .source = "let f:()->U=U.ok[]", .tag = .invalid_union_constructor },
        .{ .source = "let f:()->U=.none[true]", .tag = .invalid_union_constructor },
        .{ .source = "let f:()->U=U[]", .tag = .invalid_union_constructor },
        .{ .source = "let f:()->U=.missing[]", .tag = .unknown_field },
        .{ .source = "let f:()={let x=.ok[1]\n}", .tag = .union_needs_type },
        .{ .source = "let f:(u:U)->int=match u{.ok[v] => v}", .tag = .match_missing_variants },
        .{ .source = "let f:(u:U)->int=match u{.ok=>0\n.ok=>1\n_=>2}", .tag = .match_covered_union_prong },
        .{ .source = "let f:(u:U)->int=match u{_=>0\n.none=>1}", .tag = .match_covered_union_prong },
        .{ .source = "let f:(u:U)->int=match u{.ok=>0\n.err=>0\n.none=>0\n.flag=>0\n_=>0}", .tag = .match_covered_union_prong },
        .{ .source = "let f:(u:U)->int=match u{.ok[v] => v\n_=>v}", .tag = .unknown_name },
        .{ .source = "let f:(u:U)->void=match u{.ok[v] => {v=2}\n_=>{}}", .tag = .immutable_assignment },
        .{ .source = "let f:(u:U)->int=match u{.ok[_] => 0\n_=>0}", .tag = .invalid_match_capture },
        .{ .source = "let f:(u:U)->int=match u{.ok|.err[v] => 0\n_=>0}", .tag = .unsupported_match_pattern },
        .{ .source = "let f:(u:U)->int=match u{.bad=>0\n_=>0}", .tag = .unknown_field },
        .{ .source = "let f:(u:U)->int=match u,u{_,_=>0}", .tag = .unsupported_match_subject },
        .{ .source = "let f:(u:U)->int=u.ok", .tag = .unsupported_body_expression },
        .{ .source = "let V=union{ok:int,}\nlet f:()->V=U.ok[1]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(n:i8)->U=.ok[n]", .tag = .expression_type_mismatch },
        .{ .source = "let f:()->U=.ok[\"x\"]", .tag = .literal_type_mismatch },
    }) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ prefix, case.source });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "union-error.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (module.diagnostics.items.len != 1 or module.diagnostics.items[0].tag != case.tag) std.debug.print("union case {s}: {any} parse={any}\n", .{ case.source, module.diagnostics.items, module.source.ast.errors });
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 0), sema.ir.functions.items.len);
    }
}

test "union captures infer branch types without leaking and preserve contextual constructors" {
    for ([_][]const u8{
        "let f:(u:U)->int=match u{.ok[n] => n\n.err=>0\n.none=>0}",
        "let f:(u:U)={let n=match u{.ok[n] => n\n_=>0}\n@println(n)}",
        "let f:(u:U)->U=match u{.ok[n] => .ok[n]\n_=>.none[]}",
        "let f:(u:U)->int=match u{.ok[n] => {return n}\n_=>1}",
        "let f:(u:U)->int=match u{.ok[n] => match u{.ok[m] => n+m\n_=>n}\n_=>0}",
        "let f:(u:U)={let n=match u{.ok=>0\n.err=>0\n.none[v] => {let unit:void=v\n@as(int,1)}}\n@println(n)}",
    }) |body| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ "let U=union{ok:int,err:str,none,}\n", body });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "union.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (module.hasErrors()) std.debug.print("union body {s}: {any}\n", .{ body, module.diagnostics.items });
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
}

test "boolean match coverage diagnoses missing values covered prongs and invalid final patterns" {
    const Case = struct { patterns: []const u8, tag: Module.Diagnostic.Tag, token: []const u8, related: ?[]const u8 = null };
    for ([_]Case{
        .{ .patterns = "", .tag = .match_missing_boolean_values, .token = "match" },
        .{ .patterns = "true => 1", .tag = .match_missing_false, .token = "match" },
        .{ .patterns = "false | false => 1", .tag = .match_missing_true, .token = "match" },
        .{ .patterns = "true => 1\ntrue | true => 2\nfalse => 3", .tag = .match_covered_boolean_prong, .token = "|", .related = "true" },
        .{ .patterns = "false => 1\nfalse => 2\n_ => 3", .tag = .match_covered_boolean_prong, .token = "false", .related = "false" },
        .{ .patterns = "true => 1\nfalse => 2\n_ => 3", .tag = .match_covered_boolean_prong, .token = "_", .related = "true" },
        .{ .patterns = "_ | false => 1\ntrue => 2", .tag = .match_covered_boolean_prong, .token = "true", .related = "|" },
        .{ .patterns = "true | false => 1\nfalse => 2", .tag = .match_covered_boolean_prong, .token = "false", .related = "|" },
        .{ .patterns = "true => 1\n1 => 2", .tag = .literal_type_mismatch, .token = "1" },
        .{ .patterns = "_ | 1 => 1", .tag = .literal_type_mismatch, .token = "1" },
        .{ .patterns = "true, false => 1", .tag = .match_pattern_count, .token = "=>" },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let Flag = bool\nlet f: (b: Flag) -> int = match b {{{s}}}", .{case.patterns});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "bool-match-error.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(case.tag, diagnostic.tag);
        try std.testing.expectEqualStrings(case.token, module.sourceSlice(diagnostic.span).?);
        if (case.related) |related| {
            try std.testing.expectEqualStrings(related, module.sourceSlice(diagnostic.related.?).?);
            try std.testing.expect(diagnostic.related.?.start < diagnostic.span.start);
        }
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 0), sema.ir.functions.items.len);
    }
}

test "boolean match coverage retains exact bidirectional types scopes and nonboolean restrictions" {
    for ([_][]const u8{
        "let f: (b: bool) -> int = match b {true => 1\nfalse => 2}",
        "let f: (b: bool) -> int = match b {false | false => 1\ntrue => 2}",
        "let f: (b: bool) -> int = match b {true => 1\ntrue | false => 2}",
        "let f: (b: bool) -> int = match b {false => 1\nfalse | _ => 2}",
        "let f: () -> int = match true {true => 1\n_ => 2}",
        "let f: (b: bool, n: int) -> void = {let x = match b {true => 1\nfalse => n}\n@println(x)}",
        "let f: (b: bool, a: []int) -> void = {let x = match b {true => []\nfalse => a}\n@println(@len(x))}",
        "let f: (b: bool, n: int) -> void = {let x = match b {true => {return}\nfalse => match b {true => 1\nfalse => n}}\n@println(x)}",
        "let f: () -> int = match {return 7} {true => 1\nfalse => 2}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "bool-match.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f: () = {let x = match true {true => []\nfalse => []}\n@println(x)}", .tag = .array_literal_needs_type },
        .{ .source = "let f: (b: bool) -> i8 = match b {true => 1\nfalse => 128}", .tag = .literal_out_of_range },
        .{ .source = "let f: (b: bool) -> int = match b {true => 1\nfalse => false}", .tag = .literal_type_mismatch },
        .{ .source = "let f: (b: bool) -> int = match b {true => {let private: int = 1\nprivate}\nfalse => private}", .tag = .unknown_name },
        .{ .source = "let f: (b: bool) -> int = match b, b {true, true => 1\ntrue, false => 2\nfalse, true => 3\nfalse, false => 4}", .tag = .match_missing_catchall },
        .{ .source = "let f: (n: u8) -> int = match n {0 | 255 => 1}", .tag = .match_missing_catchall },
        .{ .source = "let f: (s: str) -> int = match s {\"\" => 1}", .tag = .match_missing_catchall },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "bool-match-error.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "full integer domain coverage still requires a final catchall" {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    try source.writer.writeAll("let f: (n: u8) -> int = match n {\n");
    for (0..256) |n| try source.writer.print("{d} => 1\n", .{n});
    try source.writer.writeAll("}");
    var module = try Module.init(std.testing.allocator, "integer-match.nov", source.written());
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    try std.testing.expectEqual(Module.Diagnostic.Tag.match_missing_catchall, module.diagnostics.items[0].tag);
    try std.testing.expect(!sema.lowering_complete);
}

test "match and pipes reject unsupported patterns arity defaults and inexact types" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f: (n: int) -> int = match n {}", .tag = .match_missing_catchall },
        .{ .source = "let f: (n: int) -> int = match n {0 => 1}", .tag = .match_missing_catchall },
        .{ .source = "let f: (n: int) -> int = match n {_ => 1\n0 => 2}", .tag = .match_catchall_not_last },
        .{ .source = "let f: (n: int) -> int = match n, n {0 => 1\n_ => 2}", .tag = .match_pattern_count },
        .{ .source = "let f: (n: int) -> int = match n {0, 1 => 1\n_ => 2}", .tag = .match_pattern_count },
        .{ .source = "let f: (n: int) -> int = match n {capture => 1\n_ => 2}", .tag = .unsupported_match_pattern },
        .{ .source = "let f: (n: int) -> int = match n {.value => 1\n_ => 2}", .tag = .unsupported_match_pattern },
        .{ .source = "let f: (n: int) -> int = match n {0..3 => 1\n_ => 2}", .tag = .unsupported_match_pattern },
        .{ .source = "let f: (n: int) -> int = match n {{0 | 1} => 1\n_ => 2}", .tag = .unsupported_match_pattern },
        .{ .source = "let f: (n: int) -> int = match n {n + 1 => 1\n_ => 2}", .tag = .unsupported_match_pattern },
        .{ .source = "let f: (n: []int) -> int = match n {_ => 2}", .tag = .unsupported_match_subject },
        .{ .source = "let f: () -> int = match 1.5 {_ => 2}", .tag = .unsupported_match_subject },
        .{ .source = "let f: (n: u8) -> int = match n {-1 => 1\n_ => 2}", .tag = .literal_out_of_range },
        .{ .source = "let f: (n: i8) -> int = match n {128 => 1\n_ => 2}", .tag = .literal_out_of_range },
        .{ .source = "let f: (n: bool) -> int = match n {1 => 1\n_ => 2}", .tag = .literal_type_mismatch },
        .{ .source = "let f: (n: int) -> int = match n {0 => true\n_ => 2}", .tag = .literal_type_mismatch },
        .{ .source = "let f: (n: int) -> int = match n {0 => {let private: int = 2\nprivate}\n_ => private}", .tag = .unknown_name },
        .{ .source = "let f: (n: int) -> int = n\nlet g: () -> int = true |> f", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> int = 1\nlet g: () -> int = 1 |> f", .tag = .argument_count_mismatch },
        .{ .source = "let f: (a: int, b: int) -> int = a\nlet g: () -> int = 1 |> f", .tag = .argument_count_mismatch },
        .{ .source = "let g: () -> int = true |> false", .tag = .not_callable },
        .{ .source = "let g: () -> void = @as(int, 1.5) |> @println", .tag = .literal_type_mismatch },
        .{ .source = "let f: (n: i8) -> i8 = n\nlet g: (n: i16) -> i8 = n |> f", .tag = .expression_type_mismatch },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "match-error.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (module.diagnostics.items.len != 1 or module.diagnostics.items[0].tag != case.tag) {
            std.debug.print("unexpected diagnostics for {s}: {any}\n", .{ case.source, module.diagnostics.items });
        }
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 0), sema.ir.functions.items.len);
    }
}

test "bitwise binaries infer exact integer operands through late result hints" {
    for ([_][]const u8{ "&", "|", "^" }) |op| {
        inline for ([_][]const u8{
            "let f: () -> i8 = 1 {s} 2",
            "let f: (n: u64) -> u64 = 1 {s} n",
            "let f: (n: int) -> int = n {s} 1",
            "let f: (n: i16) -> void = {{let x = {{1 {s} n}}\n@println(x)}}",
            "let f: (n: i16) -> void = {{let x = if true {{1 {s} 2}} else {{n}}\n@println(x)}}",
            "let f: (n: i16) -> void = {{let x = match true {{true => 1 {s} 2\n_ => n}}\n@println(x)}}",
            "let f: (n: i16) -> void = {{let x = loop {{if false {{break 1 {s} 2}}\nbreak n}}\n@println(x)}}",
            "let f: (n: i16) -> void = {{let x = loop {{let skipped = {{break 1 {s} n}} & n\n}}\n@println(x)}}",
            "let f: (n: i16) -> void = {{let x = loop {{let skipped = n {s} {{break n}}\n}}\n@println(x)}}",
        }) |template| {
            const source = try std.fmt.allocPrint(std.testing.allocator, template, .{op});
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "bitwise.nov", source);
            defer module.deinit();
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expect(!module.hasErrors());
            try std.testing.expect(sema.lowering_complete);
            try sema.ir.verify();
        }
    }
}

test "bitwise binaries reject floats nonintegers mismatches and literal bounds" {
    for ([_][]const u8{ "&", "|", "^" }) |op| {
        inline for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
            .{ .source = "let f: () -> void = {{let n = 1 {s} 2.5\n}}", .tag = .operator_not_supported },
            .{ .source = "let f: () -> int = 1 {s} missing", .tag = .unknown_name },
            .{ .source = "let f: () -> void = {{let n = 1 {s} missing\n}}", .tag = .unknown_name },
            .{ .source = "let f: () -> i8 = 128 {s} 0", .tag = .literal_out_of_range },
            .{ .source = "let f: () -> u8 = 0 {s} -1", .tag = .literal_out_of_range },
            .{ .source = "let f: (a: i8, b: i16) -> i8 = a {s} b", .tag = .expression_type_mismatch },
            .{ .source = "let f: (a: u8, b: i8) -> u8 = a {s} b", .tag = .expression_type_mismatch },
            .{ .source = "let f: (a: i8) -> i16 = a {s} 1", .tag = .expression_type_mismatch },
            .{ .source = "let f: () -> bool = true {s} false", .tag = .operator_not_supported },
            .{ .source = "let f: () -> str = \"a\" {s} \"b\"", .tag = .operator_not_supported },
            .{ .source = "let f: (a: []int) -> []int = a {s} a", .tag = .operator_not_supported },
            .{ .source = "let f: (a: () -> int) -> int = a {s} a", .tag = .operator_not_supported },
            .{ .source = "let f: (a: int) -> int = match a {{{{0 {s} 1}} => 2\n_ => 3}}", .tag = .unsupported_match_pattern },
        }) |case| {
            const source = try std.fmt.allocPrint(std.testing.allocator, case.source, .{op});
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "bitwise-error.nov", source);
            defer module.deinit();
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
            try std.testing.expect(module.sourceSlice(module.diagnostics.items[0].span).?.len != 0);
            try std.testing.expect(!sema.lowering_complete);
            try std.testing.expectEqual(@as(usize, 0), sema.ir.functions.items.len);
        }
    }
}

test "membership infers exact scalar operands before numeric defaults" {
    for ([_][]const u8{
        "let f: (a: []i8) -> bool = -128 in a",
        "let f: (n: u16) -> bool = n in [1, 2, n]",
        "let f: (n: int) -> bool = n in []",
        "let f: () -> bool = true in [true, false]",
        "let f: () -> bool = false in []",
        "let f: (a: []uint) -> void = {let found = 1 in a\n@println(found)}",
        "let f: (a: []i32, b: bool) -> bool = 1 in if b {a} else {[]}",
        "let f: (n: i64, b: bool) -> bool = if b {1} else {n} in [n]",
        "let f: () -> int = loop {let found = {break 7} in [true]\n}",
        "let f: () -> int = loop {let found = true in {break 7}\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "membership.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
}

test "membership infers exact recursive aggregate operands" {
    for ([_][]const u8{
        "let A=struct{s:str,}\nlet f: (a: A) -> bool = a in []",
        "let A=struct{s:str,}\nlet f:(a:A)->bool=a in [a]",
        "let f: (a: []int) -> bool = a in []",
        "let f:(a:[]str)->bool=a in [a]",
        "let U=union{s:str,none,}\nlet f:(a:U)->bool=a in [a]",
        "let U=union{none,}\nlet f:(a:U)->bool=a==a",
        "let A=struct{s:str,rows:[][]int,}\nlet f:(a:A,b:A)->bool=a!=b",
        "let f:(a:[][]int,b:[][]int)->bool=a==b",
        "let main: () -> void = {let a: []int = [1]\n@println(a == a)}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "aggregate-membership.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
}

test "membership rejects inexact types widening unsupported leaves and nonboolean results" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f: (a: []int) -> bool = 1.5 in a", .tag = .literal_type_mismatch },
        .{ .source = "let f: (x: f32, a: []f64) -> bool = x in a", .tag = .expression_type_mismatch },
        .{ .source = "let f: (a: []i8, n: i16) -> bool = n in a", .tag = .expression_type_mismatch },
        .{ .source = "let f: (a: []u8, n: i8) -> bool = n in a", .tag = .expression_type_mismatch },
        .{ .source = "let f: (a: []i8) -> bool = 128 in a", .tag = .literal_out_of_range },
        .{ .source = "let f: (a: []u8) -> bool = -1 in a", .tag = .literal_out_of_range },
        .{ .source = "let f: (a: []bool) -> bool = 1 in a", .tag = .literal_type_mismatch },
        .{ .source = "let f: (n: int) -> bool = n in [true]", .tag = .expression_type_mismatch },
        .{ .source = "let f: (a: []int) -> bool = true in a", .tag = .literal_type_mismatch },
        .{ .source = "let f: (a: []int) -> int = 1 in a", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> bool = true in false", .tag = .operator_not_supported },
        .{ .source = "let f: () -> bool = \"a\" in \"abc\"", .tag = .operator_not_supported },
        .{ .source = "let A=struct{f:()->bool,}\nlet f: (a: A) -> bool = a in []", .tag = .operator_not_supported },
        .{ .source = "let f: (a: []()->int) -> bool = a in []", .tag = .operator_not_supported },
        .{ .source = "let f: () -> bool = {} in []", .tag = .operator_not_supported },
        .{ .source = "let f: (a: []int) -> bool = missing in a", .tag = .unknown_name },
        .{ .source = "let f: (n: int) -> bool = n in missing", .tag = .unknown_name },
        .{ .source = "let f: () = {let mut a:[]mut int=[1]\nlet r=&a\n@println(1 in a)\nr.*[0]=2}", .tag = .borrow_conflict },
        .{ .source = "let f: () = {let mut a:[]mut int=[1]\nloop &x in a {@println(1 in a)\nx.* =2}}", .tag = .borrow_conflict },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "membership-error.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(module.sourceSlice(module.diagnostics.items[0].span).?.len != 0);
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 0), sema.ir.functions.items.len);
    }
}

test "string inference accepts late literals calls lengths and branch context" {
    var module = try Module.init(std.testing.allocator, "strings.nov",
        \\let id: (s: str) -> str = s
        \\let f: (s: str, b: bool) -> str = {
        \\    let mut x = {let y = "a"
        \\        y + s}
        \\    x = if b {id(x)} else {"b"}
        \\    let length: uint = @len(x)
        \\    @println(length, "", x)
        \\    if b {"prefix"} else {s} + x
        \\}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
}

test "string equality infers exact operands and a boolean result" {
    var module = try Module.init(std.testing.allocator, "equality.nov",
        \\let constant: str = "a"
        \\let id: (s: str) -> str = s
        \\let f: (s: str, b: bool) -> bool = {
        \\    let same = "a" == "a"
        \\    let different = constant != id(s)
        \\    let branch = if b {s} else {"b"} == "a"
        \\    same and different or branch
        \\}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "string comparisons reject ordered mixed and nonboolean result types" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f: () -> bool = \"a\" == true", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> bool = true != \"a\"", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> bool = \"a\" == 1", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> bool = 1 != \"a\"", .tag = .literal_type_mismatch },
        .{ .source = "let f: (s: str, n: int) -> bool = s == n", .tag = .expression_type_mismatch },
        .{ .source = "let f: (s: str, n: int) -> bool = n != s", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> str = \"a\" == \"b\"", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> bool = \"a\" < \"b\"", .tag = .operator_not_supported },
        .{ .source = "let f: () -> bool = \"a\" <= \"b\"", .tag = .operator_not_supported },
        .{ .source = "let f: () -> bool = \"a\" > \"b\"", .tag = .operator_not_supported },
        .{ .source = "let f: () -> bool = \"a\" >= \"b\"", .tag = .operator_not_supported },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "comparison.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "string compounds retain mutability operator and operand diagnostics" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f: () -> void = {let s = \"a\"\ns += \"b\"}", .tag = .immutable_assignment },
        .{ .source = "let f: (s: str) -> void = {s += \"b\"}", .tag = .immutable_assignment },
        .{ .source = "let s: str = \"a\"\nlet f: () -> void = {s += \"b\"}", .tag = .immutable_assignment },
        .{ .source = "let f: () -> void = {let mut s = \"a\"\ns += true}", .tag = .literal_type_mismatch },
        .{ .source = "let f: (n: int) -> void = {let mut s = \"a\"\ns += n}", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> void = {let mut s = true\ns += \"a\"}", .tag = .operator_not_supported },
        .{ .source = "let f: () -> void = {let mut s: int = 1\ns += \"a\"}", .tag = .literal_type_mismatch },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "compound.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        if (case.tag == .immutable_assignment) try std.testing.expect(module.diagnostics.items[0].related != null);
        try std.testing.expect(!sema.lowering_complete);
    }
    for ([_][]const u8{ "-=", "*=", "/=", "%=" }) |op| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f: () -> void = {{let mut s: str = \"a\"\ns {s} \"b\"}}", .{op});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "compound.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.operator_not_supported, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "string scalar indexing has exact rune inference through contexts constructors and generic methods" {
    const source =
        \\let G:(T:type)->type=struct{value:T,
        \\    let byte:(self:@This(),i:int)->rune=self.value[i]
        \\}
        \\let U=union{text:str,}
        \\let text:()->str="é\0z"
        \\let take:(b:rune)->rune=b
        \\let f:(s:str,a:[]str,i:int,b:bool)->bool={
        \\    let inferred=s[i]
        \\    let sum=s[0]
        \\    let bytes=['\0',s[-1],'ÿ']
        \\    let branch=if b {'\0'} else {s[0]}
        \\    let matched=match b {true=>s[0]
        \\        false=>'ÿ'}
        \\    let looped=loop {break s[0]}
        \\    let alias=&s
        \\    @assert(b and alias.*[0]=='\0' or s[-1]=='ÿ')
        \\    @assert(text()[0]=='é')
        \\    @assert(text()[1]=='\0')
        \\    @assert(text()[2]=='z')
        \\    @assert(text()[-1]=='z')
        \\    @println(sum,bytes[0],branch,matched,looped,a[0][1],@len(s))
        \\    let wrapped:U=U.text[s]
        \\    @println(match wrapped {.text[v] => v[0]})
        \\    take(inferred)==G(str).[value=s].byte(i)
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "string-byte.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer std.debug.print("string scalar diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var indexed: usize = 0;
    for (sema.ir.functions.items) |function| {
        for (function.body.?.instructions) |instruction| {
            if (instruction.op != .array_index) continue;
            const base = function.body.?.instructions[@backingInt(instruction.op.array_index.array)];
            if (sema.ir.getType(base.ty).? != .string) continue;
            indexed += 1;
            const ty = sema.ir.getType(instruction.ty).?;
            try std.testing.expect(ty == .rune);
            const index = function.body.?.instructions[@backingInt(instruction.op.array_index.index)];
            try std.testing.expectEqual(Ir.Type.Integer{ .signedness = .signed, .bits = Ir.native_pointer_bits }, sema.ir.getType(index.ty).?.integer);
        }
    }
    try std.testing.expect(indexed >= 15);
}

fn testInlineRangeEvaluation(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "inline-range-evaluation.nov",
        \\let U=union{range:@TypeOf(0..1),}
        \\let bound:(n:uint)->uint=n
        \\let main:()={let u=U.range[bound(0)..=bound(3)]
        \\let s="abc"[0..2]
        \\}
    );
    defer module.deinit();
    if (module.source.ast.errors.len != 0) std.debug.print("inline range parse: {any}\n", .{module.source.ast.errors});
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var calls: usize = 0;
    var ranges: usize = 0;
    var unions: usize = 0;
    var slices: usize = 0;
    for (sema.ir.functions.items) |function| {
        const instructions = function.body.?.instructions;
        for (instructions, 0..) |instruction, i| switch (instruction.op) {
            .call => calls += 1,
            .range_init => |range| {
                ranges += 1;
                try std.testing.expect(range.inclusive);
                try std.testing.expect(@backingInt(range.start) < @backingInt(range.end));
                try std.testing.expect(@backingInt(range.end) < i);
                try std.testing.expect(instructions[@backingInt(range.start)].op == .call);
                try std.testing.expect(instructions[@backingInt(range.end)].op == .call);
            },
            .union_init => |init| {
                unions += 1;
                try std.testing.expect(@backingInt(init.payload.?) < i);
                try std.testing.expect(instructions[@backingInt(init.payload.?)].op == .range_init);
            },
            .string_slice => slices += 1,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 2), calls);
    try std.testing.expectEqual(@as(usize, 1), ranges);
    try std.testing.expectEqual(@as(usize, 1), unions);
    try std.testing.expectEqual(@as(usize, 1), slices);
}

test "inline range payloads evaluate bounds once in order before construction under OOM" {
    try testInlineRangeEvaluation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testInlineRangeEvaluation, .{});
}

fn testReadonlyViewFrontend(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "readonly-views.nov",
        \\let first:(v:&[int])->int=v[0]
        \\let forward:(v:&[int])->int=first(v)
        \\let base:(a:[]mut int)->[]mut int=a
        \\let start:()->int=0
        \\let end:()->int=1
        \\let evaluation:(a:[]mut int)->uint={let cut=base(a)[start()..=end()]
        \\@len(cut)}
        \\let main:()={let mut a:[]mut int=[1,2]
        \\let v=a[..]
        \\let nested=v[..][0..1]
        \\let annotated:&[int]=a
        \\let fresh:&[u8]=[1,2]
        \\let empty:&[u8]=[]
        \\let inline:&[u8]=[1,2][..]
        \\@print(@len(fresh),@len(empty),@len(inline))
        \\let mut rebound:&[int]=nested
        \\rebound=annotated
        \\let query:@TypeOf(v)=rebound
        \\let copy:[]mut int=@clone(query)
        \\let inferred=@clone(v)
        \\copy[0]=3
        \\@print(first(a),forward(v),@len(nested),@len(inferred))
        \\loop item in v {@print(item)}
        \\loop x,y in v,annotated {@print(x,y)}
        \\a=[9]
        \\@print(v[0],@len(query))
        \\}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    errdefer if (module.hasErrors()) std.debug.print("view diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var slices: usize = 0;
    var clones: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        var bound_calls: usize = 0;
        for (body.instructions, 0..) |instruction, i| switch (instruction.op) {
            .array_clone, .array_slice => return error.UnexpectedImplicitCopy,
            .value_clone => {
                clones += 1;
                try std.testing.expect(result.ir.getType(instruction.ty).? == .array);
            },
            .call => bound_calls += 1,
            .array_view_slice => |slice| {
                slices += 1;
                try std.testing.expect(result.ir.getType(instruction.ty).? == .array_view);
                if (std.mem.eql(u8, function.name, "evaluation") and slice.start != null and slice.end != null) {
                    try std.testing.expectEqual(@as(usize, 3), bound_calls);
                    try std.testing.expect(@backingInt(slice.base) < @backingInt(slice.start.?));
                    try std.testing.expect(@backingInt(slice.start.?) < @backingInt(slice.end.?));
                    try std.testing.expect(@backingInt(slice.end.?) < i);
                }
            },
            else => {},
        };
    }
    try std.testing.expect(slices >= 5);
    try std.testing.expectEqual(@as(usize, 2), clones);
}

test "readonly view frontend local transport forwarding loops clone and OOM" {
    try testReadonlyViewFrontend(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyViewFrontend, .{});
}

fn testReadonlyViewMergeContext(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "view-merge-context.nov",
        \\let choose:(flag:bool)->uint={
        \\let selected:&[u8]=if flag {[1,2][..]}else{[3,4][..]}
        \\let copy:[]mut u8=@clone(if flag {[1,2][..]}else{[3,4][..]})
        \\copy[0]=9
        \\let tail:[]u8=@clone(loop {break [1,2][..]})
        \\@len(selected)+@len(copy)+@len(tail)}
        \\let main:()={@assert(choose(true)==6 and choose(false)==6)}
    );
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (module.hasErrors()) std.debug.print("view merge context: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var clones: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .value_clone => clones += 1,
            .array_view_slice => {
                const child = result.ir.getType(instruction.ty).?.array_view;
                try std.testing.expectEqual(Ir.Type.Integer{ .signedness = .unsigned, .bits = 8 }, result.ir.getType(child).?.integer);
            },
            .array_clone, .array_slice => return error.UnexpectedImplicitCopy,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 2), clones);
}

test "readonly view merges retain clone operand element context under OOM" {
    try testReadonlyViewMergeContext(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyViewMergeContext, .{});
}

fn testReadonlyViewDiagnostics(allocator: std.mem.Allocator) !void {
    for ([_][]const u8{
        "let f:(a:[]int)->[]int=a[..]",
        "let f:(a:[]int)->&[int]=a[..]",
        "let a:[]int=[1]\nlet v:&[int]=a",
        "let R=struct{v:&[int],}",
        "let cut:(a:[]`T)->&[`T]=a[..]\nlet f:(a:[]int)={let v=cut(a)\n}",
        "let f:(a:[]int)={let v=a[..]\nlet p=&v\n}",
        "let f:(a:[]u8)={let v=a[..]\nlet copy:[]u16=@clone(v)\n}",
        "let f:(a:[][]mut int)={let v:&[[]int]=a\n}",
        "let f:(a:[]int)={let v=a[..]\nlet capture=(){@len(v)}\n}",
        "let f:(a:[]int)={let v=a[..]\nlet storage=[v]\n}",
        "let f:(a:[]int)={let mut v=a[..]\nv[0]=2}",
        "let f:(a:[]int)={let mut v=a[..]\n@clear(v)}",
        "let f:(a:[]int)={let mut v=a[..]\nv+=[1]}",
        "let f:(a:[]int)->bool={let v=a[..]\nv==v}",

        "let f:(a:[]u8)={let v:&[u16]=a\n}",
        "let f:(a:[]mut int)={let v=a[..]\na[0]=2\n@print(v[0])}",
        "let take:(v:&[int])->int=v[0]\nlet f:(a:[]mut int)->int=take({let v=a[..]\na[0]=2\nv})",
        "let f:(a:[]int)={let bad:([]int)->int=(v:&[int])->int{v[0]}\n}",
    }) |source| {
        var module = try Module.init(allocator, "readonly-view-errors.nov", source);
        defer module.deinit();
        var result = try Lowering.lower(&module);
        defer result.deinit();
        errdefer std.debug.print("view diagnostic source: {s}\n", .{source});
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!result.lowering_complete);
        if (std.mem.startsWith(u8, source, "let cut:"))
            try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_borrow, module.diagnostics.items[0].tag);
        for (result.ir.types.items) |ty| {
            if (ty == .function) try std.testing.expect(result.ir.getType(ty.function.result).? != .array_view);
        }
    }
}

test "readonly view frontend rejects copies escapes writes and live owner mutations under OOM" {
    try testReadonlyViewDiagnostics(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyViewDiagnostics, .{});
}

fn testArraySlicingLowering(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "array-slices.nov",
        \\let reduce:(items:&[`T],combine:(`T,`T)->`T)->`T={let mut result=items[0]
        \\    loop item in items[1..] {result=combine(result,item)}
        \\    result}
        \\let apply:(f:(`T)->`U,x:`T)->`U=f(x)
        \\let bound:()->int=-1
        \\let snapshot:(items:[]mut []u8)->uint={let mut a=items
        \\    let cut=a[{a[0]=[9]
        \\        0}..=bound()]
        \\    @len(cut)}
        \\let sliceUse:(items:[]u8)->u8={let alias=&items
        \\    let cut=alias.*[-2..=-1]
        \\    let typed:&[u8]=@as([]u8,[])[..]
        \\    let inferred=apply((x){x[1..][0]},items)
        \\    let query:@TypeOf(items[..])=cut
        \\    reduce(query,(a,b){a+b})+inferred}
    );
    defer module.deinit();
    errdefer if (module.hasErrors()) std.debug.print("array slicing diagnostics: {any}; syntax: {any}\n", .{ module.diagnostics.items, module.source.ast.errors });
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var count: usize = 0;
    var snapshot_checked = false;
    for (sema.ir.functions.items) |function| {
        for (function.body.?.instructions, 0..) |instruction, at| {
            try std.testing.expect(instruction.op != .array_clone);
            try std.testing.expect(instruction.op != .array_slice);
            if (instruction.op != .array_view_slice) continue;
            count += 1;
            const slice = instruction.op.array_view_slice;
            const instructions = function.body.?.instructions;
            try std.testing.expect(sema.ir.getType(instruction.ty).? == .array_view);
            const base_type = sema.ir.getType(instructions[@backingInt(slice.base)].ty).?;
            try std.testing.expectEqual(sema.ir.getType(instruction.ty).?.array_view, if (base_type == .array) base_type.array.child else base_type.array_view);
            try std.testing.expect(@backingInt(slice.base) < at);
            for ([_]?Ir.ValueId{ slice.start, slice.end }) |bound| if (bound) |value| {
                try std.testing.expect(@backingInt(slice.base) < @backingInt(value));
                try std.testing.expect(@backingInt(value) < at);
                try std.testing.expectEqual(Ir.Type.Integer{ .signedness = .signed, .bits = Ir.native_pointer_bits }, sema.ir.getType(instructions[@backingInt(value)].ty).?.integer);
            };
            if (sema.ir.getType(sema.ir.getType(instruction.ty).?.array_view).? == .array) {
                try std.testing.expect(instructions[@backingInt(slice.base)].op != .array_clone);
                var mutated = false;
                for (instructions[@backingInt(slice.base) + 1 .. @backingInt(slice.start.?)]) |between| {
                    if (between.op == .array_set) mutated = true;
                }
                try std.testing.expect(mutated);
                snapshot_checked = true;
            }
        }
    }
    try std.testing.expect(count >= 4);
    try std.testing.expect(snapshot_checked);
}

test "array slicing lowering readonly views exact types reduce callbacks under OOM" {
    try testArraySlicingLowering(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArraySlicingLowering, .{});
}

test "array slicing rejects invalid bounds scalar bases and implicit copies" {
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = "let f:(a:[]u8)->[]u8=a[true..]", .tag = .literal_type_mismatch },
        .{ .source = "let f:(a:[]u8,n:uint)->[]u8=a[..=n]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(a:[]u8,n:i8)->[]u8=a[n..]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(a:bool)->bool=a[..]", .tag = .string_slice_requires_string },
        .{ .source = "let f:(a:[]u8)->[]u16=a[..]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(a:[]u8)->str=a[..]", .tag = .expression_type_mismatch },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "array-slice-errors.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
    }
}

test "array slicing terminal operands skip later effects" {
    for ([_][]const u8{
        "let f:()->[]u8=@panic(\"stop\")[missing..missing]",
        "let f:(a:[]u8)->[]u8=a[{return a}..missing]",
        "let f:(a:[]u8)->bool=a[0..@panic(\"stop\")]",
        "let f:(a:[]u8)->[]u8=loop {a[..{break a}]}",
        "let f:(a:[]u8)->[]u8=loop {a[{continue}..missing]}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "array-slice-terminal.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
        for (sema.ir.functions.items) |function| for (function.body.?.instructions) |instruction| {
            try std.testing.expect(instruction.op != .array_slice);
            try std.testing.expect(instruction.op != .array_view_slice);
        };
    }
}

test "string slicing semantic types inference and rejection" {
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = "let f:(s:str,n:uint)->str=s[..=n]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str)->str=s[true..=]", .tag = .literal_type_mismatch },
        .{ .source = "let f:(s:[]u8)->str=s[..]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:rune)->str=s[..]", .tag = .string_slice_requires_string },
        .{ .source = "let f:(s:str,n:uint)->str=s[n..]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str,n:u8)->str=s[..n]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str,n:i8)->str=s[n..]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str)->str=s[..true]", .tag = .literal_type_mismatch },
        .{ .source = "let f:(s:str)->str=s['a'..]", .tag = .literal_type_mismatch },
        .{ .source = "let f:(s:str)->rune=s[..]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str)->[]u8=s[..]", .tag = .expression_type_mismatch },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "slice-error.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
    var module = try Module.init(std.testing.allocator, "slice-types.nov",
        \\let G:(T:type)->type=struct{value:T,
        \\    let cut:(s:G(T))->str=s.value[..]
        \\}
        \\let U=union{text:str,}
        \\let f:(s:str,b:bool)->str={let alias=&s
        \\    let view=alias.*[..=-1]
        \\    let a=[view,s[1..]]
        \\    let u:U=.text[s[..1]]
        \\    let chosen=if b {s[..]}else{view}
        \\    let matched=match b {true=>s[..]
        \\        false=>view}
        \\    let looped=loop {break s[..]}
        \\    @println(a[0],chosen,matched,looped,match u {.text[v] => v[..]})
        \\    G(str).[value=s].cut()}
    );
    defer module.deinit();
    errdefer std.debug.print("slice parse: {any}\n", .{module.source.ast.errors});
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer std.debug.print("slice types: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var inclusive_count: usize = 0;
    for (sema.ir.functions.items) |function| {
        for (function.body.?.instructions, 0..) |instruction, at| {
            if (instruction.op != .string_slice) continue;
            if (instruction.op.string_slice.inclusive) inclusive_count += 1;
            const slice = instruction.op.string_slice;
            try std.testing.expect(sema.ir.getType(instruction.ty).? == .string);
            try std.testing.expect(@backingInt(slice.base) < at);
            for ([_]?Ir.ValueId{ slice.start, slice.end }) |bound| if (bound) |value| {
                try std.testing.expect(@backingInt(slice.base) < @backingInt(value));
                try std.testing.expect(@backingInt(value) < at);
                try std.testing.expectEqual(Ir.Type.Integer{ .signedness = .signed, .bits = Ir.native_pointer_bits }, sema.ir.getType(function.body.?.instructions[@backingInt(value)].ty).?.integer);
            };
        }
    }
    try std.testing.expectEqual(@as(usize, 1), inclusive_count);
}

test "string slicing terminal operands skip later bounds and slice IR" {
    for ([_][]const u8{
        "let f:()->str=@panic(\"stop\")[missing..=missing]",
        "let f:()->str=\"a\"[{return \"done\"}..=missing]",
        "let f:()->str=@panic(\"stop\")[missing..missing]",
        "let f:()->str=\"a\"[{return \"done\"}..missing]",
        "let f:()->bool=\"a\"[0..@panic(\"stop\")]",
        "let f:()->str=loop {\"a\"[..{break \"done\"}]}",
        "let f:()->str=loop {\"a\"[{continue}..missing]}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "slice-terminal.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
        for (sema.ir.functions.items) |function|
            for (function.body.?.instructions) |instruction| try std.testing.expect(instruction.op != .string_slice);
    }
}

test "string scalar indexing rejects nonnative indices and nonrune result contexts" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f:(s:str,i:uint)->rune=s[i]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str,i:u8)->rune=s[i]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str,i:i8)->rune=s[i]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str)->rune=s[true]", .tag = .literal_type_mismatch },
        .{ .source = "let f:(s:str)->rune=s[\"0\"]", .tag = .literal_type_mismatch },
        .{ .source = "let f:(s:str)->int=s[0]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str)->i8=s[0]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str)->uint=s[0]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str)->str=s[0]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str)->bool=s[0]", .tag = .expression_type_mismatch },
        .{ .source = "let f:(s:str)->u8=s[0]", .tag = .expression_type_mismatch },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "string-byte-error.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "string scalar indexing preserves once only left to right evaluation and pre index snapshots" {
    var module = try Module.init(std.testing.allocator, "string-byte-effects.nov",
        \\let base:()->str={@print("B")
        \\    "old"}
        \\let index:()->int={@print("I")
        \\    return -1}
        \\let f:()->rune=base()[index()]
        \\let snapshot:()->rune={let mut s="old"
        \\    s[{s="new"
        \\        index()}]}
    );
    defer module.deinit();
    errdefer std.debug.print("string scalar effects diagnostics: {any}\nparse errors: {any}\n", .{ module.diagnostics.items, module.source.ast.errors });
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var checked: usize = 0;
    for (sema.ir.functions.items) |function| {
        const is_snapshot = std.mem.eql(u8, function.name, "snapshot");
        if (!is_snapshot and !std.mem.eql(u8, function.name, "f")) continue;
        const body = function.body.?;
        var calls: usize = 0;
        var stores: usize = 0;
        var store_at: usize = 0;
        var indices: usize = 0;
        for (body.instructions, 0..) |instruction, at| {
            if (instruction.op == .call) calls += 1;
            if (instruction.op == .local_store) {
                stores += 1;
                store_at = at;
            }
            if (instruction.op != .array_index) continue;
            indices += 1;
            const access = instruction.op.array_index;
            try std.testing.expect(@backingInt(access.array) < @backingInt(access.index));
            try std.testing.expect(@backingInt(access.index) < at);
            try std.testing.expect(body.instructions[@backingInt(access.index)].op == .call);
            if (is_snapshot) {
                try std.testing.expect(body.instructions[@backingInt(access.array)].op == .local_load);
                try std.testing.expect(@backingInt(access.array) < store_at);
                try std.testing.expect(store_at < @backingInt(access.index));
            } else try std.testing.expect(body.instructions[@backingInt(access.array)].op == .call);
        }
        try std.testing.expectEqual(@as(usize, 1), indices);
        try std.testing.expectEqual(@as(usize, if (is_snapshot) 1 else 2), calls);
        try std.testing.expectEqual(@as(usize, if (is_snapshot) 1 else 0), stores);
        checked += 1;
    }
    try std.testing.expectEqual(@as(usize, 2), checked);
}

test "string scalar indexing terminal base and index operands skip unreachable operations" {
    for ([_][]const u8{
        "let f:()->rune=@panic(\"stop\")[missing]",
        "let f:()->str=\"a\"[{return \"done\"}]",
        "let f:()->bool=\"a\"[@panic(\"stop\")]",
        "let f:()->rune=loop {\"a\"[{break 'a'}]}",
        "let f:()->rune=loop {\"a\"[{continue}]}",
        "let f:(b:bool)->bool=b and \"a\"[{return false}]=='a'",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "string-byte-terminal.nov", source);
        defer module.deinit();
        errdefer std.debug.print("string scalar terminal source: {s}\ndiagnostics: {any}\n", .{ source, module.diagnostics.items });
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
        for (sema.ir.functions.items) |function| {
            for (function.body.?.instructions) |instruction| try std.testing.expect(instruction.op != .array_index);
        }
    }
}

fn testStringByteConversions(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "string-byte-conversions.nov",
        \\let encode:(s:str)->[]u8=@stringToBytes(s)
        \\let decode:(b:[]u8)->str=@stringFromBytes(b)
        \\let viewDecode:(b:&[u8])->str=@stringFromBytes(b)
        \\let main:()={let bytes=@stringToBytes("hé\0")
        \\let text=@stringFromBytes(bytes)
        \\let empty=@stringFromBytes([])
        \\let mut writable:[]mut u8=[97,98]
        \\let copied=@stringFromBytes(writable)
        \\let view:&[u8]=bytes
        \\let sub=@stringFromBytes(view[0..1])
        \\let merged=@stringFromBytes(if true {view} else {writable[..]})
        \\@println(text,empty,encode(text),decode(bytes),viewDecode(view),copied,sub,merged)}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer if (module.hasErrors()) {
        std.debug.print("string byte conversions: {any}\n", .{module.diagnostics.items});
    };
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var conversions: usize = 0;
    for (sema.ir.functions.items) |function| {
        for (function.body.?.instructions, 0..) |instruction, index| {
            try std.testing.expect(instruction.op != .value_clone and instruction.op != .array_clone);
            const operand = switch (instruction.op) {
                .string_to_bytes, .bytes_to_string => |value| value,
                else => continue,
            };
            try std.testing.expect(@backingInt(operand) < index);
            try std.testing.expect(instruction.span.end > instruction.span.start);
            conversions += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 9), conversions);
}

test "string byte conversion builtins lower exact typed copy operations under OOM" {
    try testStringByteConversions(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStringByteConversions, .{});
}

test "len builtin validates exact operands and removes only synthetic fields" {
    for ([_][]const u8{
        "@len()", "@len(\"a\",\"b\")", "@len(1)", "@len(true)", "@len(@as([]u8,[1])[0])", "@len('a')",
    }) |operand| {
        for ([_]bool{ false, true }) |query| {
            const source = try std.fmt.allocPrint(std.testing.allocator, "let f:()={{let n{s}{s}{s}{s}\n}}", .{ if (query) ":@TypeOf(" else "=", operand, if (query) ")" else "", if (query) "=0" else "" });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "invalid-len.nov", source);
            defer module.deinit();
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expect(module.hasErrors());
            try std.testing.expect(!sema.lowering_complete);
        }
    }
    for ([_][]const u8{
        "let f:(a:[]int)->uint=a.len",       "let f:(s:str)->uint=s.len",
        "let f:(a:[]int)->@TypeOf(a.len)=0", "let f:(s:str)->@TypeOf(s.len)=0",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "removed-len.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
    }
}
test "string byte conversion builtins reject arity and inexact operands including TypeOf" {
    for ([_][]const u8{
        "@stringToBytes()",                     "@stringToBytes(\"a\",\"b\")",         "@stringFromBytes()",            "@stringFromBytes([],[])",
        "@stringToBytes(1)",                    "@stringToBytes(['a'])",               "@stringFromBytes(\"a\")",       "@stringFromBytes(@as([]u16,[1]))",
        "@stringFromBytes(@as([]i8,[1]))",      "@stringFromBytes(['a'])",             "@stringToBytes(@as([]u8,[1]))", "@stringFromBytes(256)",
        "@stringFromBytes(@as([]u16,[1])[..])", "@stringFromBytes(@as([]i8,[1])[..])", "@stringFromBytes(['a'][..])",   "@stringFromBytes([@as([]u8,[1])[..]][..])",
    }, 0..) |expression_text, case_index| {
        for ([_]bool{ false, true }) |query| {
            const source = try std.fmt.allocPrint(std.testing.allocator, "let main:()={{@println({s}{s}{s})}}", .{ if (query) "@TypeOf(" else "", expression_text, if (query) ")" else "" });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "invalid-string-byte-conversion.nov", source);
            defer module.deinit();
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            errdefer std.debug.print("conversion should fail: {s}\n", .{source});
            try std.testing.expect(module.hasErrors());
            try std.testing.expect(!sema.lowering_complete);
            if (case_index < 4) {
                try std.testing.expectEqual(Module.Diagnostic.Tag.argument_count_mismatch, module.diagnostics.items[0].tag);
            }
        }
    }
}

fn testStringByteQueries(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "string-byte-typeof.nov",
        \\let effect:()->str="effect"
        \\let main:()={let mut text="a"
        \\let mut bytes:[]u8=[255]
        \\let inspect=(){let a:@TypeOf(@stringToBytes(text))=[]
        \\let b:@TypeOf(@stringFromBytes(bytes))=""
        \\let c:@TypeOf(@stringToBytes(effect()))=[]
        \\let invalid:@TypeOf(@stringFromBytes([255,192,128]))=""
        \\let v:@TypeOf(@stringFromBytes(bytes[..]))=""
        \\let s:@TypeOf(@stringFromBytes(bytes[0..1][..]))=""
        \\let m:@TypeOf(@stringFromBytes(if true {bytes[..]} else {bytes[..]}))=""
        \\let d:@TypeOf(@stringFromBytes({let p=&bytes
        \\p.*}))=""
        \\}
        \\let p=&bytes
        \\inspect()
        \\@println(p.*)}
    );
    defer module.deinit();
    errdefer if (module.hasErrors()) {
        std.debug.print("conversion TypeOf: {any} AST: {any}\n", .{ module.diagnostics.items, module.source.ast.errors });
    };
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var calls: usize = 0;
    for (sema.ir.functions.items) |function| {
        try std.testing.expectEqual(@as(usize, 0), function.captures.len);
        if (function.body) |body| for (body.instructions) |instruction| {
            try std.testing.expect(!instruction.boxed);
            try std.testing.expect(instruction.op != .string_to_bytes and instruction.op != .bytes_to_string);
            try std.testing.expect(instruction.op != .capture_value and instruction.op != .capture_cell);
            try std.testing.expect(instruction.op != .array_view_slice and instruction.op != .array_loan);
            if (instruction.op == .call) calls += 1;
        };
    }
    try std.testing.expectEqual(@as(usize, 1), calls);
}

test "string byte conversion TypeOf validates without conversions calls captures or loans under OOM" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStringByteQueries, .{});
}

fn testStringByteViewConflicts(allocator: std.mem.Allocator, expired: bool) !void {
    const source = if (expired)
        \\let main:()={let bytes:[]mut u8=[97]
        \\let view=bytes[..]
        \\let text=@stringFromBytes(view)
        \\bytes[0]=98
        \\@println(text)}
    else
        \\let main:()={let bytes:[]mut u8=[97]
        \\let view=bytes[..]
        \\bytes[0]=98
        \\@println(@stringFromBytes(view))}
    ;
    var module = try Module.init(allocator, "string-byte-view-conflict.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expectEqual(!expired, module.hasErrors());
    if (expired) {
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    } else try std.testing.expectEqual(Module.Diagnostic.Tag.borrow_conflict, module.diagnostics.items[0].tag);
}

test "string byte conversion views protect owners until conversion last use under OOM" {
    for ([_]bool{ false, true }) |expired| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStringByteViewConflicts, .{expired});
}

test "string byte conversion builtins remain forbidden in global initializers" {
    for ([_][]const u8{
        "let bytes=@stringToBytes(\"a\")",
        "let text=@stringFromBytes([97])",
        "let mut bytes:[]u8=@stringToBytes(\"a\")",
        "let mut text:str=@stringFromBytes([97])",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "global-string-byte-conversion.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
        for (sema.ir.functions.items) |function| if (function.body) |body| for (body.instructions) |instruction| {
            try std.testing.expect(instruction.op != .string_to_bytes and instruction.op != .bytes_to_string);
        };
    }
}

test "string byte conversion terminal operands emit no conversion" {
    for ([_][]const u8{
        "let f:()->bool=@stringToBytes(@panic(\"stop\"))",
        "let f:()->bool=@stringFromBytes(@panic(\"stop\"))",
        "let f:()->str=@stringFromBytes({return \"done\"})",
        "let f:()->[]u8=@stringToBytes({return []})",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "terminal-string-byte-conversion.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
        for (sema.ir.functions.items) |function| if (function.body) |body| for (body.instructions) |instruction| {
            try std.testing.expect(instruction.op != .string_to_bytes and instruction.op != .bytes_to_string);
        };
    }
}

fn testStringByteAllocationFailures(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "string-byte-oom.nov",
        \\let f:(s:str,a:[]str)->rune={let alias=&s
        \\    let values=['\0',alias.*[-1],a[0][1]]
        \\    values[0]}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "string scalar indexing cleans up every allocation failure" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStringByteAllocationFailures, .{});
}

test "string scalar elements remain immutable through mutable bindings and whole string borrows" {
    for ([_][]const u8{ "=", "+=", "-=", "*=", "/=", "%=" }) |op| {
        for ([_][]const u8{ "let s=\"a\"", "let mut s=\"a\"", "let mut owner=\"a\"\nlet s=&owner" }) |binding| {
            const source = try std.fmt.allocPrint(std.testing.allocator, "let f:()={{{s}\ns{s}[0]{s}1}}", .{ binding, if (std.mem.indexOf(u8, binding, "&owner") != null) ".*" else "", op });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "string-byte-mutation.nov", source);
            defer module.deinit();
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_assignment_target, module.diagnostics.items[0].tag);
            try std.testing.expect(!sema.lowering_complete);
        }
    }
    for ([_][]const u8{
        "let s=\"a\"\nlet byte=&s[0]",
        "let mut s=\"a\"\nlet byte=&s[0]",
        "let mut owner=\"a\"\nlet s=&owner\nlet byte=&s[0]",
    }) |binding| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f:()={{{s}\n}}", .{binding});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "string-byte-borrow.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_borrow, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "strings reject byte mutation ordering and inexact operands" {
    for ([_][]const u8{
        "let f: () -> void = {let mut x = [\"a\"]\nx[0] += \"b\"}",
        "let f: () -> void = {let mut x = \"a\"\nx[0] = \"b\"}",
        "let f: () -> void = {let mut x = \"a\"\nx.len = 1}",
        "let f: () -> void = {let mut x = \"a\"\nx -= \"b\"}",
        "let f: () -> bool = \"a\" < \"b\"",
        "let f: () -> str = \"a\" - \"b\"",
        "let f: () -> str = 1 + \"b\"",
        "let f: () -> str = \"a\" + 1",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "unsupported-string.nov", source);
        defer module.deinit();
        if (module.hasErrors()) continue;
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

fn testArrayConcatenation(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "array-concatenation.nov",
        \\let R=struct{items:[]int,}
        \\let U=union{some:[]int,none,}
        \\let left:()->[][]int=[[1]]
        \\let right:()->[][]int=[[2]]
        \\let calls:()->[][]int=left()+right()
        \\let fields:(r:R)->[]int=r.items+{r.items}
        \\let refs:(p:&mut [][]int)->[][]int=p.*+{p.*=[[9]]
        \\p.*}
        \\let query:(p:&mut [][]int)->int={let x:@TypeOf(p.*+{p.*=[[8]]
        \\p.*})=[]
        \\0}
        \\let main:()={let a:[]u8=[]+[]
        \\let b=[]+[1]+[]
        \\let c=[1]+[2.5]
        \\let d:[][]int=[[]]+[[1]]
        \\let e:[]R=[.[items=[1]]]+[]
        \\let f:[]U=[.some[[1]]]+[.none[]]
        \\let g:[]()->int=[()->int{1}]+[]
        \\let h:[]@TypeOf(0..1)=[0..1]+[]
        \\}
    );
    defer module.deinit();

    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var sema = try Lowering.lower(&module);
    defer sema.deinit();

    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var appends: usize = 0;
    for (sema.ir.functions.items) |function| {
        const instructions = function.body.?.instructions;
        for (instructions, 0..) |instruction, i| {
            if (instruction.op != .array_append) continue;
            appends += 1;
            const append = instruction.op.array_append;
            try std.testing.expect(@backingInt(append.lhs) < @backingInt(append.rhs));
            try std.testing.expect(@backingInt(append.rhs) < i);
            try std.testing.expectEqual(instruction.ty, instructions[@backingInt(append.lhs)].ty);
            try std.testing.expectEqual(instruction.ty, instructions[@backingInt(append.rhs)].ty);
        }
        if (std.mem.eql(u8, function.name, "calls")) {
            var calls: usize = 0;
            for (instructions) |instruction| {
                if (instruction.op == .call) calls += 1;
            }
            try std.testing.expectEqual(@as(usize, 2), calls);
        }
        if (std.mem.eql(u8, function.name, "refs")) {
            var snapshot: ?usize = null;
            var store: ?usize = null;
            for (instructions, 0..) |instruction, i| switch (instruction.op) {
                .borrow_read => if (snapshot == null) {
                    snapshot = i;
                },
                .borrow_store => store = i,
                .array_append => |append| {
                    try std.testing.expect(snapshot.? < store.?);
                    try std.testing.expectEqual(snapshot.?, @as(usize, @backingInt(append.lhs)));
                },
                else => {},
            };
        }
        if (std.mem.eql(u8, function.name, "query")) {
            for (instructions) |instruction| switch (instruction.op) {
                .array_append, .array_clone, .borrow_store, .borrow_read => return error.UnexpectedQueryEffect,
                else => {},
            };
        }
    }
    try std.testing.expectEqual(@as(usize, 12), appends);
}

test "array concatenation exact contexts snapshots queries and allocation failures" {
    try testArrayConcatenation(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testArrayConcatenation, .{});
}

test "array concatenation rejects unresolved inexact and unsupported operands" {
    for ([_][]const u8{
        "let f:()={let a=[]+[]\n}",
        "let f:(a:[]u8,b:[]u16)->[]u8=a+b",
        "let f:(a:[]int)->[]int=a+1",
        "let f:(a:[]int)->[]int=1+a",
        "let f:(a:[]int)->[]int=a+\"x\"",
        "let f:(a:[]int)->int=a+a",
        "let f:(a:[]int)->[]int=a-[1]",
        "let f:(a:[]int)->[]int=a*[1]",
        "let f:()->[]u8=[]+[256]",
        "let A=struct{n:int,}\nlet B=struct{n:int,}\nlet f:(a:[]A,b:[]B)->[]A=a+b",
        "let f:(p:&[]int)->[]int=p+[]",
        "let f:(a:[]int)->int={let x:@TypeOf(a+[true])=[]\n0}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "bad-array-concatenation.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "managed arrays reject unsupported payloads nominal mismatches and equality leaves" {
    for ([_][]const u8{
        "let A=struct{s:str,}\nlet B=struct{s:str,}\nlet f:(a:A,b:B)={let x=[a,b]\n}",
        "let A=struct{f:()->bool,}\nlet f:(a:A)->bool=a in [a]",
        "let A=struct{f:()->bool,}\nlet f:(a:A)->bool=a in []",
        "let A=struct{s:str,}\nlet f:(a:A)={let mut x=[a]\nx[0]+=a}",
        "let A=struct{s:str,}\nlet f:(a:A)={let mut x=[a]\nx[0].s=\"bad\"}",
        "let A=struct{s:str,}\nlet f:(a:A)={let x:[]A=[]\nlet y:[]str=x\n}",
        "let U=union{f:()->str,none,}\nlet f:(a:U)->bool=a in [a]",
        "let f:(a:()->str)->bool=a in [a]",
        "let f:(a:[]()->str)->bool=a in [a]",
        "let f:(a:()->int)->bool=a==a",
        "let U=union{f:()->int,none,}\nlet f:(a:U)->bool=a==a",
        "let f:(a:[][]int)={let mut b=a\nb[0][0]=1}",
        "let f:(a:[]()->int)=@println(a[0])",
        "let f:(a:[]type)={}",
        "let f:(a:[]&int)={}",
        "let f:(n:int)->bool={let a=n..n\na in [a]}",
        "let E=enum{a,b,}\nlet F=enum{a,b,}\nlet f:(a:E,b:F)->bool=a in [b]",
        "let E=enum{a,b,}\nlet F=enum{a,b,}\nlet f:(a:E,b:F)->bool=a==b",
        "let O:(T:type)->type=union{some:T,none,}\nlet f:(a:O(&str))={}",
        "let R:(T:type,E:type)->type=union{ok:T,err:E,}\nlet f:(a:R([]void,str))={}",
        "let f:()={let a:[]str=[]\nlet b:[]bool=[]\nlet c:[]str=b\n}",
        "let f:()={let a=[\"a\",true]\n}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "bad-managed-array.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "managed arrays in Option and Result payloads are ordinary runtime values" {
    for ([_][]const u8{
        "let O:(T:type)->type=union{some:T,none,}\nlet f:(a:O([]str))={}",
        "let R:(T:type,E:type)->type=union{ok:T,err:E,}\nlet f:(a:R([]str,str))={}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "managed-array-payload.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
}

test "scalar array deferred and ill typed forms fail closed" {
    for ([_][]const u8{
        "let main: () -> void = @println([])",
        "let main: () -> void = {let a: []int = [1]\na[0] = 2}",
        "let main: () -> void = {let mut a: []int = [1]\na.len = 2}",
        "let main: () -> void = {let mut a: []int = [1]\na.len += 2}",
        "let main: () -> void = {let a: []int = [1]\nlet index: uint = 0\n@println(a[index])}",
        "let main: () -> void = {let a: []int = [true]\n}",

        "let main: () -> void = {let a: []void = []\n}",
        "let main: () -> void = {let a: []int = [1]\n@println(a.cap)}",
        "let main: () -> void = {let a: []int = [1]\n@println(a < a)}",
        "let main: () -> void = {let a: []int = [1]\n@println(a[0..1]==a[0..1])}",
        "let main: () -> void = {let mut a: []int = [1]\na += 2}",
        "let main: () -> void = {let mut a: []int = [1]\na -= [2]}",
        "let main: () -> void = {let mut a: []bool = [true]\na[0] += false}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "arrays.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 0), sema.ir.functions.items.len);
    }
}

test "all indexed compound operators reject bool elements immutable parameters and nonnative indices" {
    for ([_][]const u8{ "+=", "-=", "*=", "/=", "%=" }) |op| {
        inline for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
            .{ .source = "let f: () -> void = {{let mut a: []mut bool = [true]\na[0] {s} false}}", .tag = .operator_not_supported },
            .{ .source = "let f: (a: []int) -> void = {{a[0] {s} 1}}", .tag = .immutable_assignment },
            .{ .source = "let f: () -> void = {{let mut a: []mut int = [1]\nlet i: i8 = 0\na[i] {s} 1}}", .tag = .expression_type_mismatch },
        }) |case| {
            const source = try std.fmt.allocPrint(std.testing.allocator, case.source, .{op});
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "compound.nov", source);
            defer module.deinit();
            try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
            try std.testing.expect(!sema.lowering_complete);
        }
    }
}

test "range bounds require exact integer types and immutable lexical bindings" {
    for ([_]struct { body: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .body = "loop i in 0..2 {i = 1}", .tag = .immutable_assignment },
        .{ .body = "loop i in 0..2 {i += 1}", .tag = .immutable_assignment },
        .{ .body = "{loop i in 0..2 {}\n@println(i)}", .tag = .unknown_name },
        .{ .body = "loop int in 0..2 {}", .tag = .unsupported_shadowing },
        .{ .body = "{let a: i8 = -1\nlet b: i16 = 2\nloop i in a..b {}}", .tag = .expression_type_mismatch },
        .{ .body = "{let a: i8 = 1\nlet b: u8 = 2\nloop i in a..b {}}", .tag = .expression_type_mismatch },
        .{ .body = "{let a: i8 = -1\nloop i in a..128 {}}", .tag = .literal_out_of_range },
        .{ .body = "{let a: u8 = 1\nloop i in -1..a {}}", .tag = .literal_out_of_range },
        .{ .body = "loop i in true..false {}", .tag = .operator_not_supported },
        .{ .body = "loop i in 1 + 1.5..3 {}", .tag = .literal_type_mismatch },
        .{ .body = "loop i in missing..3 {}", .tag = .unknown_name },
        .{ .body = "loop i in 0..2 {break 1}", .tag = .conditional_value_break },
        .{ .body = "{let value: uint = loop i in 0..2 {}\n}", .tag = .expression_type_mismatch },
        .{ .body = "loop i in 0..2 {true}", .tag = .literal_type_mismatch },
        .{ .body = "loop i in 0..2 {continue\n@println(i)}", .tag = .unreachable_code },
        .{ .body = "loop i in 0..2 {@println(_)}", .tag = .unknown_name },
    }) |case| {
        for ([_][]const u8{ "..", "..=" }) |operator| {
            const body = try std.mem.replaceOwned(u8, std.testing.allocator, case.body, "..", operator);
            defer std.testing.allocator.free(body);
            const source = try std.fmt.allocPrint(std.testing.allocator, "let f: () -> void = {s}", .{body});
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "range.nov", source);
            defer module.deinit();
            errdefer std.debug.print("range case: {s}\n", .{case.body});
            try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
            try std.testing.expect(!sema.lowering_complete);
        }
    }
}

test "range else rejects incompatible results missing context and escaped indices or controls" {
    for ([_]struct { body: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .body = "loop i in 0..2 {} else {@println(i)}", .tag = .unknown_name },
        .{ .body = "loop i in i..2 {} else {}", .tag = .unknown_name },
        .{ .body = "loop _ in 0..2 {} else {break}", .tag = .loop_control_outside_loop },
        .{ .body = "loop _ in 0..2 {} else {continue}", .tag = .loop_control_outside_loop },
        .{ .body = "{let a = loop _ in 0..2 {break} else {true}\n}", .tag = .expression_type_mismatch },
        .{ .body = "{let a: int = loop _ in 0..2 {break} else {1}\n}", .tag = .expression_type_mismatch },
        .{ .body = "{let a: int = loop _ in 0..2 {break 1.5} else {2}\n}", .tag = .literal_type_mismatch },
        .{ .body = "{let x: i8 = 1\nlet y: i16 = 2\nlet a = loop _ in 0..2 {break x} else {y}\n}", .tag = .expression_type_mismatch },
        .{ .body = "{let a = loop _ in 0..2 {break []} else {[]}\n}", .tag = .array_literal_needs_type },
        .{ .body = "loop _ in 0..2 {} else {return}\n@println(true)", .tag = .unreachable_code },
    }) |case| {
        for ([_][]const u8{ "..", "..=" }) |operator| {
            const body = try std.mem.replaceOwned(u8, std.testing.allocator, case.body, "..", operator);
            defer std.testing.allocator.free(body);
            const source = try std.fmt.allocPrint(std.testing.allocator, "let f: () -> void = {{{s}}}", .{body});
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "range-else.nov", source);
            defer module.deinit();
            errdefer std.debug.print("range else case: {s}\n", .{source});
            try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
            try std.testing.expect(!sema.lowering_complete);
        }
    }
}

test "range literal defaults are native checked and never widen typed bounds" {
    const max: u128 = (@as(u128, 1) << Ir.native_pointer_bits) - 1;
    const min: i128 = -(@as(i128, 1) << (Ir.native_pointer_bits - 1));
    for ([_][]const u8{
        try std.fmt.allocPrint(std.testing.allocator, "loop _ in 0..{d} {{}}", .{max + 1}),
        try std.fmt.allocPrint(std.testing.allocator, "loop _ in {d}..0 {{}}", .{min - 1}),
        try std.fmt.allocPrint(std.testing.allocator, "loop _ in -1..{d} {{}}", .{@as(u128, 1) << (Ir.native_pointer_bits - 1)}),
    }) |body| {
        defer std.testing.allocator.free(body);
        for ([_][]const u8{ "..", "..=" }) |operator| {
            const bounds = try std.mem.replaceOwned(u8, std.testing.allocator, body, "..", operator);
            defer std.testing.allocator.free(bounds);
            const source = try std.mem.concat(std.testing.allocator, u8, &.{ "let f: () = ", bounds });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "range.nov", source);
            defer module.deinit();
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.literal_out_of_range, module.diagnostics.items[0].tag);
            try std.testing.expect(!sema.lowering_complete);
        }
    }
}

test "condition loops diagnose controls types scope and unreachable tails" {
    for ([_]struct { body: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .body = "{break}", .tag = .loop_control_outside_loop },
        .{ .body = "{continue}", .tag = .loop_control_outside_loop },
        .{ .body = "loop true {break 1}", .tag = .conditional_value_break },
        .{ .body = "loop true {break :outer}", .tag = .unsupported_loop_control },
        .{ .body = "loop true {continue :outer}", .tag = .unsupported_loop_control },
        .{ .body = "loop 1 {}", .tag = .literal_type_mismatch },
        .{ .body = "loop {true}", .tag = .literal_type_mismatch },
        .{ .body = "{let n: int = loop {break}\n}", .tag = .expression_type_mismatch },
        .{ .body = "loop {break 1}", .tag = .literal_type_mismatch },
        .{ .body = "loop {continue :outer}", .tag = .unsupported_loop_control },
        .{ .body = "loop {continue\n@println(true)}", .tag = .unreachable_code },
        .{ .body = "{loop {break}\ncontinue}", .tag = .loop_control_outside_loop },
        .{ .body = "loop true {true}", .tag = .literal_type_mismatch },
        .{ .body = "{loop false {missing}}", .tag = .unknown_name },
        .{ .body = "{loop false {let hidden: int = 1\n}\n@println(hidden)}", .tag = .unknown_name },
        .{ .body = "{loop {let hidden: bool = true\nhidden} {@println(hidden)}}", .tag = .unknown_name },
        .{ .body = "loop true {{break}\n@println(true)}", .tag = .unreachable_code },
        .{ .body = "loop true {continue\n@println(true)}", .tag = .unreachable_code },
        .{ .body = "loop true {if true {break} else {continue}\n@println(true)}", .tag = .unreachable_code },
        .{ .body = "{let n: int = loop false {}\n}", .tag = .expression_type_mismatch },
        .{ .body = "{loop false {}\nbreak}", .tag = .loop_control_outside_loop },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f: () -> void = {s}", .{case.body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "loop.nov", source);
        defer module.deinit();
        errdefer std.debug.print("loop case: {s}\n", .{case.body});
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "terminal value loops need no break value or never type" {
    for ([_][]const u8{ "loop {}", "loop {continue}", "loop {return 1}" }) |body| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f: () -> int = {s}", .{body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "loop.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(sema.lowering_complete);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
    }
}

test "loop values infer from typed breaks with exact branch types and scopes" {
    const source =
        \\let id: (n: int) -> int = n
        \\let choose: (c: bool, n: int) -> int = loop {
        \\    if c {break 1}
        \\    let local = n
        \\    break local
        \\}
        \\let main: () -> void = {
        \\    let value = loop {let n: int = 0
        \\        break n}
        \\    let flag = loop {break true}
        \\    let text = loop {break "result" + "!"}
        \\    let array = loop {break [value, 1]}
        \\    let callback = loop {break id}
        \\    let nested = loop {let inner = loop {break callback(value)}
        \\        break inner}
        \\    let arithmetic = 1 + loop {break value}
        \\    let mut count: int = 0
        \\    loop count < 3 : {count += 1} {
        \\        if count == 1 {continue}
        \\        @println(count)
        \\    }
        \\    let from_update: int = loop : {break 7} {continue}
        \\    @println(value, flag, text, array[-1], nested, arithmetic, from_update, choose(false, 9))
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "loop-values.nov", source);
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "break operand probes do not borrow discarded nested loop result types" {
    for ([_][]const u8{
        "loop true {break n}",
        "loop {if false {break n}\nfalse} {} else {2}",
        "loop false : {break n} {} else {2}",
    }, 0..) |inner, index| {
        const source = try std.fmt.allocPrint(
            std.testing.allocator,
            "let f: () -> void = {{let n: i8 = 7\nlet x = loop true {{if false {{break 1}}\nbreak {{let unused = {s}\n2}}}} else {{3}}\nlet exact: int = x\n}}",
            .{inner},
        );
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "operand-scope.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (index == 0) {
            try std.testing.expect(!sema.lowering_complete);
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.conditional_value_break, module.diagnostics.items[0].tag);
        } else {
            try std.testing.expect(sema.lowering_complete);
            try std.testing.expect(!module.hasErrors());
            try sema.ir.verify();
        }
    }
}

test "conditional loop else results use exact bidirectional types and ignore terminal paths" {
    const source =
        \\let identity: (n: int) -> int = n
        \\let pick: (n: int) -> int = loop false {break 1} else {n}
        \\let out: () -> int = loop false {} else {return 7}
        \\let terminal: () -> int = loop true {break 4} else {return 8}
        \\let main: () -> void = {
        \\    let n: i16 = 3
        \\    let a = loop true {break 1} else {n}
        \\    let b = loop false {break n} else {2}
        \\    let c = loop {if false {break n}
        \\        true} {} else {1}
        \\    let d = loop false : if true {break n} {} else {2}
        \\    let e = loop true {break [1]} else {let seed: i8 = 2
        \\        [seed]}
        \\    let f = loop false {break identity} else {identity}
        \\    let g = loop false {break []} else {[true]}
        \\    let h = loop false {} else {loop true {break "x"} else {"y"}}
        \\    let i = loop {loop false {break} else {break 3}
        \\        break n}
        \\    @println(a, b, c, d, e[0], f(1), @len(g), h, i)
        \\}
    ;
    var module = try Module.init(std.testing.allocator, "else.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    for (module.diagnostics.items) |diagnostic| std.debug.print("else diagnostic {s}\n", .{@tagName(diagnostic.tag)});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "loop value and continuation diagnostics preserve exact types and lexical scopes" {
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = "let f: () -> void = loop false {} else {break}", .tag = .loop_control_outside_loop },
        .{ .source = "let f: () -> void = loop false {} else {continue}", .tag = .loop_control_outside_loop },
        .{ .source = "let f: () -> bool = loop true {break} else {false}", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> bool = loop true {break true} else {1}", .tag = .literal_type_mismatch },
        .{ .source = "let f: (a: i8, b: i16) -> i8 = loop true {break a} else {b}", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> void = {let x: int = loop false {break 1.5} else {2}\n}", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> void = {let x = loop false {break []} else {[]}\n}", .tag = .array_literal_needs_type },
        .{ .source = "let f: () -> void = loop false {let hidden = true\n} else {@println(hidden)}", .tag = .unknown_name },
        .{ .source = "let f: () -> void = loop {let hidden = true\nhidden} {} else {@println(hidden)}", .tag = .unknown_name },
        .{ .source = "let f: () -> void = loop false : {let hidden = true\n} {} else {@println(hidden)}", .tag = .unknown_name },
        .{ .source = "let f: () -> void = {loop false {} else {let hidden = true\n}\n@println(hidden)}", .tag = .unknown_name },
        .{ .source = "let f: () -> void = {loop false {} else {return}\n@println(true)}", .tag = .unreachable_code },
        .{ .source = "let f: () -> void = loop true {break} else {return {}\n@println(true)}", .tag = .unreachable_code },
        .{ .source = "let f: () -> void = loop true {loop false {} else {break true}}", .tag = .conditional_value_break },
        .{ .source = "let f: () -> void = {let x = loop {break []}\n}", .tag = .array_literal_needs_type },
        .{ .source = "let f: () -> int = loop {if true {break} else {break 1}}", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> int = loop {if true {break 1} else {break false}}", .tag = .literal_type_mismatch },
        .{ .source = "let f: (a: i8, b: i16) -> void = {let x = loop {if true {break a} else {break b}}\n}", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> int = loop {loop {break true}}", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> void = {loop true : {} {let hidden: int = 1\n}\n@println(hidden)}", .tag = .unknown_name },
        .{ .source = "let f: () -> void = loop true : @println(hidden) {let hidden: int = 1\n}", .tag = .unknown_name },
        .{ .source = "let f: () -> void = loop {let hidden = true\nhidden} : @println(hidden) {}", .tag = .unknown_name },
        .{ .source = "let f: () -> void = loop true : true {}", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> void = loop true : {break 1} {}", .tag = .conditional_value_break },
        .{ .source = "let f: () -> void = {loop false : {let hidden = true\n} {}\n@println(hidden)}", .tag = .unknown_name },
        .{ .source = "let f: () -> void = {loop {if true {break missing}}}", .tag = .unknown_name },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "bad-loop.nov", case.source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("loop diagnostic case: {s}\n", .{case.source});
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "assignment diagnostics identify targets mutability types and lexical scope" {
    const Case = struct { body: []const u8, tag: Module.Diagnostic.Tag, token: []const u8 };
    for ([_]Case{
        .{ .body = "{let n: int = 1\nn = 2}", .tag = .immutable_assignment, .token = "n" },
        .{ .body = "{p += 1}", .tag = .immutable_assignment, .token = "p" },
        .{ .body = "{g = 2}", .tag = .immutable_assignment, .token = "g" },
        .{ .body = "{missing = 1}", .tag = .unknown_name, .token = "missing" },
        .{ .body = "{missing[0] += 1}", .tag = .unknown_name, .token = "missing" },
        .{ .body = "{g[0] += 1}", .tag = .unsupported_assignment_target, .token = "[" },
        .{ .body = "{let a: []int = [1]\na[0] += 2}", .tag = .immutable_assignment, .token = "a" },
        .{ .body = "{let mut a: []mut bool = [true]\na[0] *= false}", .tag = .operator_not_supported, .token = "*=" },
        .{ .body = "{let mut a: []mut int = [1]\na[0] -= false}", .tag = .literal_type_mismatch, .token = "false" },
        .{ .body = "{let mut a: []mut int = [1]\nlet i: uint = 0\na[i] /= 2}", .tag = .expression_type_mismatch, .token = "i" },
        .{ .body = "{let mut a: []int = [1]\nf(p)[0] %= 2}", .tag = .unsupported_assignment_target, .token = "[" },
        .{ .body = "{let mut a: []int = [1]\na[0][0] += 2}", .tag = .unsupported_assignment_target, .token = "[" },
        .{ .body = "{let mut n: int = 1\nn = true}", .tag = .literal_type_mismatch, .token = "true" },
        .{ .body = "{let mut n: int = 1\nn = p}", .tag = .expression_type_mismatch, .token = "p" },
        .{ .body = "{let mut b: bool = true\nb += false}", .tag = .operator_not_supported, .token = "+=" },
        .{ .body = "{let mut n: int = 1\nn + n = 2}", .tag = .unsupported_assignment_target, .token = "+" },
        .{ .body = "{let mut n: int = 1\nn.x = 2}", .tag = .unsupported_assignment_target, .token = "." },
        .{ .body = "{let mut n: int = 1\nn[0] = 2}", .tag = .unsupported_assignment_target, .token = "[" },
        .{ .body = "{let mut n: int = n\n}", .tag = .unknown_name, .token = "n" },
        .{ .body = "{if true {let mut n: int = 1\n}\nn = 2}", .tag = .unknown_name, .token = "n" },
        .{ .body = "{let mut n: int = 1\nlet x: int = {n = 2}\n}", .tag = .expression_type_mismatch, .token = "=" },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let g: int = 0\nlet f: (p: bool) -> void = {s}", .{case.body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "assign.nov", source);
        defer module.deinit();
        errdefer std.debug.print("assignment case: {s}\n", .{case.body});
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expectEqualStrings(case.token, module.sourceSlice(module.diagnostics.items[0].span).?);
        try std.testing.expect(!sema.lowering_complete);
    }
}

test "returns use enclosing signatures and merge only continuing paths" {
    var module = try Module.init(std.testing.allocator, "return.nov",
        \\let direct: () -> int = return 42
        \\let unit: () -> void = {return}
        \\let effect: () -> void = return @println(true)
        \\let fallback: (c: bool) -> int = {if c {return 1}
        \\    2}
        \\let nested: (c: bool) -> int = {if c {{return 3}} else {return 4}}
        \\let mixed: (c: bool) -> int = if c {return 5} else {6}
        \\let reverse: (c: bool) -> int = if c {7} else {return 8}
        \\let typed: (c: bool, n: int) -> void = {
        \\    let x: bool = if c {return} else {true}
        \\    @println(if x {n} else {return})
        \\}
        \\let short: (c: bool) -> int = {let b: bool = c and {return 9}
        \\    if b {return 10}
        \\    11}
        \\let init: () -> int = {let x: bool = {return 12}
        \\}
        \\let nestedreturn: () -> int = return {return 13}
        \\let condition: () -> int = if {return 14} {} else {}
        \\let negate: () -> int = !{return 15}
    );
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    try std.testing.expect(!module.hasErrors());
}

test "return diagnostics retain value locations signature notes and reachability" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag, token: []const u8 };
    for ([_]Case{
        .{ .source = "let f: () -> int = return", .tag = .expression_type_mismatch, .token = "return" },
        .{ .source = "let f: () -> int = return false", .tag = .literal_type_mismatch, .token = "false" },
        .{ .source = "let f: () -> void = return 1", .tag = .literal_type_mismatch, .token = "1" },
        .{ .source = "let f: () -> int = return missing", .tag = .unknown_name, .token = "missing" },
        .{ .source = "let f: () -> int = {let b: bool = {return false}\n1}", .tag = .literal_type_mismatch, .token = "false" },
        .{ .source = "let f: () -> int = {return 1\n2}", .tag = .unreachable_code, .token = "2" },
        .{ .source = "let f: () -> int = {{return 1}\nlet n: int = 2\n}", .tag = .unreachable_code, .token = "let" },
        .{ .source = "let f: (c: bool) -> int = {if c {return 1} else {return 2}\n3}", .tag = .unreachable_code, .token = "3" },
        .{ .source = "let f: (c: bool) -> int = {if c {return 1}}", .tag = .expression_type_mismatch, .token = "if" },
        .{ .source = "let f: () -> int = if true {return 1} else {return false}", .tag = .literal_type_mismatch, .token = "false" },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "return.nov", case.source);
        defer module.deinit();

        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        try std.testing.expect(module.hasErrors());
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(case.tag, diagnostic.tag);
        try std.testing.expectEqualStrings(case.token, module.sourceSlice(diagnostic.span).?);
        if (case.tag == .literal_type_mismatch or case.tag == .expression_type_mismatch) try std.testing.expect(diagnostic.related != null);
    }
}

test "if branches infer bidirectionally and keep separate lexical scopes" {
    var module = try Module.init(std.testing.allocator, "if.nov",
        \\let id: (x: int) -> int = x
        \\let f: (c: bool, n: int) -> int = if c {1} else if !c {n} else {2}
        \\let out: (c: bool, n: int) -> void = {
        \\    @println(if c {1} else {n}, if c {n} else {2})
        \\    @println({if c {1} else {2}} == n)
        \\    let callback: (int) -> int = if c {id} else {id}
        \\    if c {let reused: int = callback(1)
        \\        @println(reused)} else {let reused: int = n
        \\        @println(reused)}
        \\    if c {@println(true)}
        \\}
    );
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    try std.testing.expect(!module.hasErrors());
}

test "constructor shorthand diagnoses ordinary names exact types and field spans" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag, token: []const u8 = "x" };
    for ([_]Case{
        .{ .source = "let R=struct{x:int=1,}\nlet f:()->R=R.[x]", .tag = .unknown_name },
        .{ .source = "let R=struct{x:int,}\nlet f:(x:bool)->R=R.[x]", .tag = .expression_type_mismatch },
        .{ .source = "let R=struct{x:i8,}\nlet f:(x:i16)->R=R.[x]", .tag = .expression_type_mismatch },
        .{ .source = "let R=struct{y:int,}\nlet f:(x:int)->R=R.[x]", .tag = .unknown_field },
        .{ .source = "let R=struct{x:int,}\nlet f:(x:int)->R=R.[x,x=2]", .tag = .duplicate_field },
        .{ .source = "let R=struct{x:int,}\nlet f:(x:int)->R=R.[x=2,x]", .tag = .duplicate_field },
        .{ .source = "let R=struct{x:int,}\nlet x=[]\nlet f:()->R=R.[x]", .tag = .array_literal_needs_type, .token = "[" },
        .{ .source = "let R=struct{x:int,}\nlet f:()->R={if true {let x:int=1\n}\nR.[x]}", .tag = .unknown_name },
        .{ .source = "let R=struct{x:int,let make:(self:@This())->R=R.[x]\n}\n", .tag = .unknown_name },
        .{ .source = "let R=struct{x:int,y:int,}\nlet f:(x:int)->R=R.[x]", .tag = .missing_field, .token = "[" },
        .{ .source = "let R=struct{x:int,}\nlet f:(a:int)->()->R={let x=&a\n()->R {R.[x]}}", .tag = .unsupported_borrow },
        .{ .source = "let A=struct{n:int,}\nlet B=struct{n:int,}\nlet R=struct{x:A,}\nlet f:(x:B)->R=R.[x]", .tag = .expression_type_mismatch },
        .{ .source = "let K=enum{x,}\nlet U=union{some:K,}\nlet f:()->U=U.some[.x,]", .tag = .invalid_union_constructor, .token = "[" },
        .{ .source = "let K=enum{x,}\nlet U=union{some:K,}\nlet f:()->U=.some[.x=1]", .tag = .invalid_union_constructor, .token = "[" },
        .{ .source = "let K=enum{x,}\nlet U=union{some:K,}\nlet f:()->U=U.some[.x,.x]", .tag = .invalid_union_constructor, .token = "[" },
        .{ .source = "let R=struct{x:int,}\nlet f:(x:int)->R=.x[]", .tag = .invalid_union_constructor, .token = "[" },
        .{ .source = "let K=enum{x,}\nlet f:()->K=K.[x]", .tag = .not_a_type, .token = "K" },
        .{ .source = "let R=struct{_:int,}\nlet f:()->R=R.[_]", .tag = .unknown_name, .token = "_" },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "shorthand.nov", case.source);
        defer module.deinit();
        errdefer std.debug.print("constructor shorthand diagnostic case: {s}\n", .{case.source});

        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        try std.testing.expect(module.hasErrors());
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(case.tag, diagnostic.tag);
        try std.testing.expectEqualStrings(case.token, module.sourceSlice(diagnostic.span).?);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{case.source});
    }
}

test "if diagnostics check conditions both branches results and lexical visibility" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag, token: []const u8 };
    for ([_]Case{
        .{ .source = "let f: (n: int) -> int = if n {1} else {2}", .tag = .expression_type_mismatch, .token = "n" },
        .{ .source = "let f: () -> int = if true {1} else {false}", .tag = .literal_type_mismatch, .token = "false" },
        .{ .source = "let f: () -> void = if false {missing} else {}", .tag = .unknown_name, .token = "missing" },
        .{ .source = "let f: () -> void = if true {} else {missing}", .tag = .unknown_name, .token = "missing" },
        .{ .source = "let f: (n: int) -> void = if true {n}", .tag = .expression_type_mismatch, .token = "n" },
        .{ .source = "let f: () -> int = if true {}", .tag = .expression_type_mismatch, .token = "if" },
        .{ .source = "let f: () -> void = @println(if true {1.5} else {true})", .tag = .literal_type_mismatch, .token = "1.5" },
        .{ .source = "let f: () -> void = if true {let hidden: bool = true\n} else {@println(hidden)}", .tag = .unknown_name, .token = "hidden" },
        .{ .source = "let f: () -> bool = {if true {let hidden: bool = true\n}\nhidden}", .tag = .unknown_name, .token = "hidden" },
        .{ .source = "let f: (n: int, u: uint) -> void = @println(if true {n} else {u})", .tag = .expression_type_mismatch, .token = "u" },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "if.nov", case.source);
        defer module.deinit();
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        try std.testing.expect(module.hasErrors());
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(case.tag, diagnostic.tag);
        try std.testing.expectEqualStrings(case.token, module.sourceSlice(diagnostic.span).?);
    }
}

test "typed locals and final expressions work across lexical blocks" {
    var module = try Module.init(std.testing.allocator, "locals.nov",
        \\let id: (x: i32) -> i32 = x
        \\let f: (p: i32) -> i32 = {
        \\    let x: i32 = p + 1
        \\    @println(x)
        \\    let y: i32 = {
        \\        let inner: i32 = id(x)
        \\        inner + 1
        \\    }
        \\    y
        \\}
        \\let out: () -> void = {
        \\    {let reused: bool = true
        \\    }
        \\    {let reused: bool = false
        \\    }
        \\    @println({let n: i32 = 2
        \\        n} == 2)
        \\}
    );
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
}

test "inferred locals reuse known expression types and nested probe scopes" {
    for ([_][]const u8{ "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "int", "uint" }) |name| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let global: {s} = 7\nlet id: (p: {s}) -> {s} = {{\n" ++
            "let yes = true\nlet mut no = !yes\nno = false\n" ++
            "let callback = id\nlet mut other = callback\nother = id\n" ++
            "let from_global = global\nlet from_param = p\nlet called = other(from_param)\n" ++
            "let sum = 1 + called\nlet mut result = if yes {{1}} else {{sum}}\nresult += 1\n" ++
            "let array: []{s} = [p]\nlet mut copy = @clone(array)\ncopy[0] = result\n" ++
            "let size = @len(copy)\nlet element = copy[0]\n@println(size, element, no, from_global)\n" ++
            "let nested = 1 + {{let first = p\nlet second = {{let inner = first\ninner}}\nsecond}}\n" ++
            "@println({{let reused = p\nreused}} == {{let reused = p\nreused}})\n" ++
            "nested\n}}", .{ name, name, name, name });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "inferred.nov", source);
        defer module.deinit();
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
    }
}

test "scalar array literals infer known elements bidirectionally across expression scopes" {
    for ([_][]const u8{ "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "int", "uint" }) |name| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let global: {s} = 7\nlet id: (x: {s}) -> {s} = x\nlet f: (p: {s}) -> void = {{\n" ++
            "let flags = [true, !false, p == 0]\nlet a = [-0, 1 + 2, global]\n" ++
            "let b = [0, id(p)]\nlet mut c = [0, p]\nc[0] += 1\nlet copy = c\n" ++
            "let indexed = c[-1]\nlet length = @len(flags)\n" ++
            "let nested = 1 + {{let a_local = [0, p]\nlet inner = {{let b_local = [0, a_local[0]]\nb_local[0]}}\ninner}}\n" ++
            "let late = [0, {{let reused = [0, p]\nreused[0]}}]\n" ++
            "let branch = if true {{[1, p]}} else {{[2, 3]}}\n" ++
            "@println(flags[0], a[0], b[0], copy[0], indexed, length, nested, late[0], branch[0])\n}}", .{ name, name, name, name });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "array-inference.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        try std.testing.expect(!module.hasErrors());
        try sema.ir.verify();
    }
}

test "array inference uses exact literal boundaries and expected context" {
    const Case = struct { ty: []const u8, literal: []const u8 };
    for ([_]Case{
        .{ .ty = "i8", .literal = "-{128}" },
        .{ .ty = "i8", .literal = "127" },
        .{ .ty = "u8", .literal = "255" },
        .{ .ty = "u8", .literal = "-{0}" },
        .{ .ty = "i64", .literal = "-9223372036854775808" },
        .{ .ty = "u64", .literal = "18446744073709551615" },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f: (p: {s}) -> []{s} = {{let a = [{s}, p]\na}}\n" ++
            "let take: (a: []{s}) -> void = {{}}\n" ++
            "let out: (p: {s}) -> void = {{let empty: []{s} = []\n" ++
            "let explicit: []{s} = [{s}]\ntake([{s}, p])\n" ++
            "let branch = if false {{[]}} else {{[p]}}\n@println(@len(empty), explicit[0], branch[0])\n}}", .{ case.ty, case.ty, case.literal, case.ty, case.ty, case.ty, case.ty, case.literal, case.literal });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "array-boundaries.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try sema.ir.verify();
    }
}

test "array inference rejects conflicts unresolved elements and scope leaks without probe diagnostics" {
    const Case = struct { body: []const u8, tag: Module.Diagnostic.Tag, token: []const u8 };
    for ([_]Case{
        .{ .body = "let a = [p, wide]", .tag = .expression_type_mismatch, .token = "wide" },
        .{ .body = "let a = [wide, p]", .tag = .expression_type_mismatch, .token = "p" },
        .{ .body = "let a = [p, unsigned]", .tag = .expression_type_mismatch, .token = "unsigned" },
        .{ .body = "let a = [p, true]", .tag = .literal_type_mismatch, .token = "true" },
        .{ .body = "let a = [true, p]", .tag = .expression_type_mismatch, .token = "p" },
        .{ .body = "let a = [1, true]", .tag = .literal_type_mismatch, .token = "1" },
        .{ .body = "let a = [128, p]", .tag = .literal_out_of_range, .token = "128" },
        .{ .body = "let a = [-129, p]", .tag = .literal_out_of_range, .token = "-129" },
        .{ .body = "let a = [-1, unsigned]", .tag = .literal_out_of_range, .token = "-1" },
        .{ .body = "let a: []i8 = [128, wide]", .tag = .literal_out_of_range, .token = "128" },
        .{ .body = "let a: []i8 = [0, wide]", .tag = .expression_type_mismatch, .token = "wide" },
        .{ .body = "let a = []", .tag = .array_literal_needs_type, .token = "[" },
        .{ .body = "let a: []int = [1, 2.5]", .tag = .literal_type_mismatch, .token = "2.5" },
        .{ .body = "let a: [][]int = [[1.5]]", .tag = .literal_type_mismatch, .token = "1.5" },
        .{ .body = "let a = [[]]", .tag = .array_literal_needs_type, .token = "[" },
        .{ .body = "let a = [missing, p]", .tag = .unknown_name, .token = "missing" },
        .{ .body = "let a = [0, {let hidden = p\nhidden}]\n@println(hidden)", .tag = .unknown_name, .token = "hidden" },
        .{ .body = "let a = [0, {let x: missing = p\nx}, p]", .tag = .unknown_type, .token = "missing" },
        .{ .body = "let a = [0, {let x = a\nx}, p]", .tag = .unknown_name, .token = "a" },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f: (p: i8, wide: i16, unsigned: u8) -> void = {{{s}\n}}", .{case.body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "array-inference-errors.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expectEqualStrings(case.token, module.sourceSlice(module.diagnostics.items[0].span).?);
    }
}

test "lexical shadowing supports blocks parameters captures and locals hiding globals" {
    for ([_][]const u8{
        "let f: (n: int) -> str = {let n = true\n\"{n}\"}",
        "let U=union{ok:int,err:str,none,flag:bool,}\nlet f:(u:U)->int=match u{.ok[u] => 0\n_=>0}",
        "let f: () -> void = {let i: int = 0\nloop i in 0..2 {}}",
        "let f: () -> void = loop i in 0..2 {let i: int = 1\n}",
        "let f: () -> void = {let i: int = 0\nloop i in 0..=2 {}}",
        "let f: () -> void = loop i in 0..=2 {let i: int = 1\n}",
        "let g: int = 0\nlet f: (p: bool) -> void = {let mut n: int = 1\n{let mut n: int = 2\n}}",
        "let R=struct{x:int,}\nlet f:(x:int)->R={let x:int=2\nR.[x]}",
        "let f: (p: i8) -> void = {let n = p\n{let n = true\n}\n}",
        "let f: (p: i8) -> void = {let p = true\n}",
        "let f: (p: i32) -> i32 = {let p: i32 = 1\np}",
        "let f: (p: i32) -> i32 = {let f: i32 = 1\nf}",
        "let f: (p: i32) -> i32 = {let n: i32 = 1\n{let n: i32 = 2\nn}}",
        "let first: () -> void = {let secret: i32 = 1\n{let secret: i32 = 2\n}\n}",
        "let name: i32 = 1\nlet f: (name: i32) -> i32 = name",
        "let f: (x: int) -> int = {let inner = (x: bool) -> bool {x}\n@println(inner(true))\nx}",
        "let f: (x: int) -> int = {let inner: (x: bool) -> bool = x\n@println(inner(true))\nx}",
        "let value: int = 1\nlet f: () -> bool = {let value = true\nvalue}",
        "let f: (p: int) -> int = {let n = p\n{let n = true\n@println(n)}\nn}",
        "let f: (i: bool) -> bool = {loop i in 0..2 {@println(i)}\ni}",
        "let U=union{ok:int,none,}\nlet f:(u:U)->U={@println(match u{.ok[u] => u\n_=>0})\nu}",
    }) |source| {
        errdefer std.debug.print("lexical shadowing case: {s}\n", .{source});
        var module = try Module.init(std.testing.allocator, "shadowing.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("shadowing diagnostics: {any}\n", .{module.diagnostics.items});
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
}

test "inferred local failures preserve typing and initializer scope" {
    const Case = struct { body: []const u8, tag: Module.Diagnostic.Tag, token: []const u8 };
    for ([_]Case{
        .{ .body = "let n: int = 1.5", .tag = .literal_type_mismatch, .token = "1.5" },
        .{ .body = "let mut n: int = 1 + 2.5", .tag = .literal_type_mismatch, .token = "2.5" },
        .{ .body = "let n = []", .tag = .array_literal_needs_type, .token = "[" },
        .{ .body = "let n: []int = [1, 2.5]", .tag = .literal_type_mismatch, .token = "2.5" },
        .{ .body = "let n = n", .tag = .unknown_name, .token = "n" },
        .{ .body = "let n = later\nlet later = p", .tag = .unknown_name, .token = "later" },
        .{ .body = "let n = missing + p", .tag = .unknown_name, .token = "missing" },
        .{ .body = "let int = true", .tag = .unsupported_shadowing, .token = "int" },
        .{ .body = "{let hidden = p\n}\nlet n = hidden", .tag = .unknown_name, .token = "hidden" },
        .{ .body = "let n = p\nn = 2", .tag = .immutable_assignment, .token = "n" },
        .{ .body = "let mut n = p\nlet wide: i64 = 1\nn = wide", .tag = .expression_type_mismatch, .token = "wide" },
        .{ .body = "let n = 128 + p", .tag = .literal_out_of_range, .token = "128" },
        .{ .body = "let n = {}", .tag = .unsupported_local_declaration, .token = "let" },
        .{ .body = "let mut n = {}", .tag = .unsupported_local_declaration, .token = "let" },
        .{ .body = "let _ = true", .tag = .unsupported_local_declaration, .token = "let" },
        .{ .body = "@println(1 + {let n = missing\nn})", .tag = .unknown_name, .token = "missing" },
        .{ .body = "@println(1 + {let n = p\nn})\nlet out = n", .tag = .unknown_name, .token = "n" },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f: (p: i8) -> void = {{{s}\n}}", .{case.body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "inferred-errors.nov", source);
        defer module.deinit();

        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expectEqualStrings(case.token, module.sourceSlice(module.diagnostics.items[0].span).?);
    }
}

test "local scope declaration and block result diagnostics" {
    const Case = struct { body: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .body = "{let n: i32 = n\nn}", .tag = .unknown_name },
        .{ .body = "{let n: i32 = later\nlet later: i32 = 1\nn}", .tag = .unknown_name },
        .{ .body = "{{let inner: i32 = 1\n}\ninner}", .tag = .unknown_name },
        .{ .body = "{let n: i32 = 1\nlet n: i32 = 2\nn}", .tag = .duplicate_name },
        .{ .body = "{let i32: i32 = 1\ni32}", .tag = .unsupported_shadowing },
        .{ .body = "{let mut n: void = {}\nn}", .tag = .unsupported_local_declaration },
        .{ .body = "{let n = 1\nn}", .tag = .expression_type_mismatch },
        .{ .body = "{let n: i32\nn}", .tag = .missing_initializer },
        .{ .body = "{let n: i8 = 128\nn}", .tag = .literal_out_of_range },
        .{ .body = "{let n: missing = 1\nn}", .tag = .unknown_type },
        .{ .body = "{let n: i32 = true\nn}", .tag = .literal_type_mismatch },
        .{ .body = "{let n: int = 1\nlet u: uint = n\np}", .tag = .expression_type_mismatch },
        .{ .body = "{let n: i32 = 1\nn = 2\nn}", .tag = .immutable_assignment },
        .{ .body = "{let n: i32 = 1\n{let hidden: i32 = n\n}\nhidden} + 1", .tag = .unknown_name },
        .{ .body = "{let n: i32 = 1\n}", .tag = .expression_type_mismatch },
        .{ .body = "{p\np}", .tag = .unused_block_value },
        .{ .body = "{let callback: (x: i32) -> i32 = callback(x)\n1}", .tag = .unknown_name },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f: (p: i32) -> i32 = {s}", .{case.body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "locals.nov", source);
        defer module.deinit();
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
    }
}

test "same block duplicates report both declarations and locals do not leak to other functions" {
    var module = try Module.init(std.testing.allocator, "scope.nov", "let first: () -> void = {let secret: i32 = 1\nlet secret: i32 = 2\n}\nlet second: () -> i32 = secret");
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expectEqual(@as(usize, 2), module.diagnostics.items.len);
    const diagnostic = module.diagnostics.items[0];
    try std.testing.expectEqual(Module.Diagnostic.Tag.duplicate_name, diagnostic.tag);
    try std.testing.expectEqualStrings("secret", module.sourceSlice(diagnostic.span).?);
    try std.testing.expectEqualStrings("secret", module.sourceSlice(diagnostic.related.?).?);
    try std.testing.expect(diagnostic.related.?.start < diagnostic.span.start);
    try std.testing.expectEqual(Module.Diagnostic.Tag.unknown_name, module.diagnostics.items[1].tag);
}

test "rune frontend supports scalar boundaries matches printing and borrows" {
    for ([_][]const u8{
        "let Rune = rune\nlet identity: (x: Rune) -> Rune = x\nlet f: () -> rune = {let callback: (rune) -> rune = identity\nlet value = 'é'\ncallback(@as(Rune, value))}",
        "let R = struct{value: rune = 'é',}\nlet U = union{value: rune,}\nlet f: () -> rune = {let r = R.[]\nlet u: U = .value[r.value]\nmatch u {.value[v] => v}}",
        "let f: (r: rune) -> rune = match r {'é' | '\\xE9' => '😀'\n_ => r}",
        "let f: () -> bool = {let mut r = 'a'\nr = 'é'\nlet b = &r\nb.* = '😀'\nb.* == '😀'}",
        "let f: () -> rune = {let mut xs: []mut rune = ['a', 'é']\nxs[0] = '😀'\nlet b = &xs[1]\nb.* = '\\0'\nb.*}",
        "let f: () -> rune = {let xs = ['é', '😀']\nxs[0]}",
        "let f: (r: rune) -> str = {let value = '😀'\n@println(r, value, '\\xE9')\n\"{r}:{value}\"}",
        "let f: () -> bool = 'é' != '😀'",
    }) |source| {
        errdefer std.debug.print("rune frontend fixture: {s}\n", .{source});
        var module = try Module.init(std.testing.allocator, "rune.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
}

test "rune frontend specializes standard Option Result and generic struct fields" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "rune.nov", .data =
        \\let standard = @import("std")
        \\let Option = standard.Option
        \\let Result = standard.Result
        \\let Box: (T: type) -> type = struct { value: T, }
        \\let fallback: () -> rune = '😀'
        \\let recover: (error: rune) -> rune = error
        \\let run: () -> rune = {
        \\    let box = Box(rune).[value = 'é']
        \\    let option: Option(rune) = .some[box.value]
        \\    let result: Result(rune, rune) = .ok[option.unwrapOr('a')]
        \\    let empty: Option(rune) = .none[]
        \\    let error: Result(rune, rune) = .err['é']
        \\    @println(empty.unwrapOrElse(fallback), error.unwrapOrElse(recover))
        \\    result.unwrapOr('\0')
        \\}
    });
    const path = try tmp.dir.realPathFileAlloc(io, "rune.nov", allocator);
    defer allocator.free(path);
    const lib = try std.Io.Dir.cwd().realPathFileAlloc(io, "lib", allocator);
    defer allocator.free(lib);
    var comp = try Compilation.load(allocator, io, path, .{ .lib_dir = lib });
    defer comp.deinit();
    var sema = try Lowering.lowerCompilation(&comp);
    defer sema.deinit();
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "rune frontend rejects conversions operators ranges and malformed literals" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f: () -> rune = 97", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> rune = @as(rune, 97)", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> rune = \"a\"", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> int = 'a'", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> str = 'a'", .tag = .literal_type_mismatch },
        .{ .source = "let f: (x: int) -> rune = @as(rune, x)", .tag = .expression_type_mismatch },
        .{ .source = "let f: (r: rune) -> int = @as(int, r)", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> bool = 'a' == 97", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> bool = 'a' == \"a\"", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> bool = 'a' < 'b'", .tag = .operator_not_supported },
        .{ .source = "let f: () -> rune = 'a' + 'b'", .tag = .operator_not_supported },
        .{ .source = "let f: () -> rune = ~'a'", .tag = .operator_not_supported },
        .{ .source = "let f: () = {let range = 'a'..'z'\n}", .tag = .operator_not_supported },
        .{ .source = "let f: () = loop r in 'a'..='z' {}", .tag = .operator_not_supported },
        .{ .source = "let f: (r: rune) = loop value in r {}", .tag = .unsupported_iteration },
        .{ .source = "let f: () -> rune = 'a' & 'b'", .tag = .operator_not_supported },
        .{ .source = "let f: () = {let mut r = 'a'\nr += 'b'}", .tag = .operator_not_supported },
        .{ .source = "let f: () = {let mut xs: []mut rune = ['a']\nxs[0] += 'b'}", .tag = .operator_not_supported },
        .{ .source = "let f: (r: rune) -> rune = match r {'a'..='z' => r\n_ => 'a'}", .tag = .unsupported_match_pattern },
        .{ .source = "let f: () -> rune = ''", .tag = .invalid_literal },
        .{ .source = "let f: () -> rune = 'ab'", .tag = .invalid_literal },
        .{ .source = "let f: () -> rune = 'é'", .tag = .invalid_literal },
        .{ .source = "let f: () -> rune = '\\u{D800}'", .tag = .invalid_literal },
        .{ .source = "let f: () -> rune = '\\u{110000}'", .tag = .invalid_literal },
        .{ .source = "let f: () -> rune = '\xff'", .tag = .invalid_literal },
    }) |case| {
        errdefer std.debug.print("rune negative fixture: {s}\n", .{case.source});
        var module = try Module.init(std.testing.allocator, "rune-error.nov", case.source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expect(module.sourceSlice(module.diagnostics.items[0].span) != null);
    }
}

test "rune frontend diagnostics and bodies clean up on every allocation failure" {
    for ([_][]const u8{
        "let f: (r: rune) -> str = {let value = '😀'\n\"{r}:{value}\"}",
        "let f: (r: rune) -> rune = match r {'é' => '😀'\n_ => r}",
        "let f: () -> rune = '\\u{D800}'",
    }) |source| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
}

test "printing accepts typed scalar arguments and returns void" {
    var module = try Module.init(std.testing.allocator, "print.nov", "let empty: () -> void = @print()\nlet line: () -> void = @println()\nlet out: (a: i8, b: u64, c: bool) -> void = @println(a, b, c, true, false, a + 1)");
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    for (sema.entries) |entry| try std.testing.expectEqual(Sema.Status.body_checked, entry.status);
}

test "printing rejects inexact literals non-scalars unsupported builtins and nonvoid results" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f: () -> void = @println(@as(int, 1.5))", .tag = .literal_type_mismatch },
        .{ .source = "let n: int = 1\nlet f: () -> void = @println(@as(int, 2.5))", .tag = .literal_type_mismatch },
        .{ .source = "let n: uint = 1\nlet f: () -> int = n", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> void = @println(@as(int, -1.5))", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> void = @println('ab')", .tag = .invalid_literal },
        .{ .source = "let f: () -> void = @println({})", .tag = .unsupported_body_expression },
        .{ .source = "let f: () -> void = @println(f)", .tag = .unsupported_body_expression },
        .{ .source = "let f: () -> void = @println(@print())", .tag = .unsupported_body_expression },
        .{ .source = "let f: () -> bool = @println(true)", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> void = @println(missing)", .tag = .unknown_name },
        .{ .source = "let f: () -> void = @max(true)", .tag = .unsupported_body_expression },
        .{ .source = "let f: () -> void = @print", .tag = .unsupported_body_expression },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "print.nov", case.source);
        defer module.deinit();
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
    }
}

test "function parameters literals arithmetic and forward calls type-check" {
    var module = try Module.init(std.testing.allocator, "functions.nov", "let caller: () -> i32 = add(1, 2)\nlet add: (a: i32, b: i32) -> i32 = {a + b}\nlet minimum: () -> i8 = -{128}\nlet empty: () = {}\nlet overflow_pending: () -> i8 = 127 + 1");
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    for (sema.entries) |entry| {
        try std.testing.expectEqual(Sema.Status.body_checked, entry.status);
        try std.testing.expect(entry.constant == null);
    }
    try sema.ir.verify();
}

test "mutual recursion and function-typed parameters use known signatures" {
    var module = try Module.init(std.testing.allocator, "recursive.nov", "let first: (x: i32) -> i32 = second(x)\nlet second: (x: i32) -> i32 = first(x)\nlet apply: (callback: (i32) -> i32, value: i32) -> i32 = callback(value)\nlet identity: (x: i32) -> i32 = x\nlet factory: () -> (i32) -> i32 = identity\nlet caller: () -> i32 = factory()(42)");
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    for (sema.entries) |entry| try std.testing.expectEqual(Sema.Status.body_checked, entry.status);
    try sema.ir.verify();
}

test "boolean expressions and comparisons infer operand literals from parameters" {
    var module = try Module.init(std.testing.allocator, "booleans.nov", "let less: (value: i32) -> bool = 0 < value\nlet both: (a: bool, b: bool) -> bool = a and !b\nlet equal: () -> bool = true == false\nlet bits: (value: u32) -> u32 = ~value\nlet negative: (value: i32) -> i32 = -value");
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    for (sema.entries) |entry| try std.testing.expectEqual(Sema.Status.body_checked, entry.status);
}

test "body errors identify mismatched returns operands names and calls" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag, status: Sema.Status = .failed };
    for ([_]Case{
        .{ .source = "let f: (value: bool) -> i32 = value", .tag = .expression_type_mismatch },
        .{ .source = "let f: () -> i32 = true", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> () -> i32 = true", .tag = .literal_type_mismatch },
        .{ .source = "let f: () -> bool = missing + 1 < 2", .tag = .unknown_name },
        .{ .source = "let f: () -> i8 = 128", .tag = .literal_out_of_range },
        .{ .source = "let f: () -> i32 = missing", .tag = .unknown_name },
        .{ .source = "let f: (a: i32, b: i64) -> i32 = a + b", .tag = .expression_type_mismatch },
        .{ .source = "let f: (a: bool) -> bool = a + true", .tag = .operator_not_supported },
        .{ .source = "let f: (value: i32) -> i32 = value()", .tag = .not_callable },
        .{ .source = "let target: (x: i32) -> i32 = x\nlet f: () -> i32 = target()", .tag = .argument_count_mismatch },
        .{ .source = "let target: (x: bool) -> bool = x\nlet f: () -> bool = target(1)", .tag = .literal_type_mismatch },
        .{ .source = "let target: (x: u8) -> u8 = x\nlet f: () -> u8 = target(256)", .tag = .literal_out_of_range },
        .{ .source = "let f: (n: int) -> bool = n < 2.5", .tag = .literal_type_mismatch },
        .{ .source = "let value = []\nlet f: () -> i32 = value", .tag = .array_literal_needs_type, .status = .signature_only },
        .{ .source = "let f: () -> i32 = {}", .tag = .expression_type_mismatch },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "invalid.nov", case.source);
        defer module.deinit();
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expectEqual(case.status, sema.entries[sema.entries.len - 1].status);
        if (case.status == .signature_only) {
            // Global checking fails before the function body is requested.
            try std.testing.expectEqual(Sema.Status.failed, sema.entries[0].status);
            try std.testing.expectEqualStrings("[", module.sourceSlice(module.diagnostics.items[0].span).?);
        }
        try sema.ir.verify();
    }
}

test "labeled control flow and primitive parameter shadowing stay unsupported" {
    for ([_][]const u8{
        "let f: () -> i32 = label: {42}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "unsupported.nov", source);
        defer module.deinit();
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_body_expression, module.diagnostics.items[0].tag);
    }
    for ([_][]const u8{
        "let f: (true: bool) -> bool = true",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "shadow.nov", source);
        defer module.deinit();
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_shadowing, module.diagnostics.items[0].tag);
    }
}

test "unconstrained operands still diagnose unknown names and unsupported shapes" {
    var module = try Module.init(std.testing.allocator, "names.nov", "let f: () -> bool = missing == other");
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expectEqual(@as(usize, 2), module.diagnostics.items.len);
    for (module.diagnostics.items) |diagnostic| try std.testing.expectEqual(Module.Diagnostic.Tag.unknown_name, diagnostic.tag);
    var unsupported = try Module.init(std.testing.allocator, "local.nov", "let f: () -> bool = {\nlet local = []\nlocal\n} == 2");
    defer unsupported.deinit();
    var unsupported_sema = try Sema.analyzeFunctions(&unsupported);
    defer unsupported_sema.deinit();
    try std.testing.expectEqual(@as(usize, 1), unsupported.diagnostics.items.len);
    try std.testing.expectEqual(Module.Diagnostic.Tag.array_literal_needs_type, unsupported.diagnostics.items[0].tag);
}

test "parameter bindings do not leak between functions and annotated globals remain readable" {
    var module = try Module.init(std.testing.allocator, "scope.nov", "let global: i32 = 42\nlet read: () -> i32 = global\nlet first: (secret: i32) -> i32 = secret\nlet second: () -> i32 = secret");
    defer module.deinit();
    var sema = try Sema.analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    try std.testing.expectEqual(Module.Diagnostic.Tag.unknown_name, module.diagnostics.items[0].tag);
    try std.testing.expectEqual(Sema.Status.constant_checked, sema.entries[0].status);
    try std.testing.expectEqual(Sema.Status.body_checked, sema.entries[1].status);
    try std.testing.expectEqual(Sema.Status.body_checked, sema.entries[2].status);
    try std.testing.expectEqual(Sema.Status.failed, sema.entries[3].status);
}

test "recursive depth is bounded while literal grouping uses iteration" {
    for ([_][]const u8{ "value", "1" }, 0..) |leaf, i| {
        var source = std.Io.Writer.Allocating.init(std.testing.allocator);
        defer source.deinit();
        try source.writer.writeAll("let f: (value: i32) -> i32 = ");
        try source.writer.splatByteAll('{', 132);
        try source.writer.writeAll(leaf);
        try source.writer.splatByteAll('}', 132);
        var module = try Module.init(std.testing.allocator, "deep.nov", source.written());
        defer module.deinit();
        var sema = try Sema.analyzeFunctions(&module);
        defer sema.deinit();
        if (i == 0) {
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.body_nesting_limit, module.diagnostics.items[0].tag);
        } else {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expectEqual(Sema.Status.body_checked, sema.entries[0].status);
        }
    }
}

fn testAllocationFailures(allocator: std.mem.Allocator, source: []const u8) !void {
    var module = try Module.init(allocator, "oom.nov", source);
    defer module.deinit();
    var sema = Sema.analyzeFunctions(&module) catch |err| {
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try sema.ir.verify();
}

test "nominal operators contextual enum union results queries and inference" {
    for ([_][]const u8{ "enum", "union" }) |kind| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let E={s}{{one,two,@[operator(.add)]\nlet add:(a:E,b:E)->E=a\n@[operator(.bit_and)]\nlet bits:(a:E,b:E)->E=a\n@[operator(.neg)]\nlet neg:(a:E)->E=a\n}}\n" ++
            "let f:()->E=.one+.two\nlet g:()->E= -.one\nlet h:()->E=.one & .two\n" ++
            "let main:()={{let a:E=.one+.two\nlet b:E= -.one\nlet c:E=.one & .two\n" ++
            "let q:@TypeOf(E.one+.two)=a\nlet n:@TypeOf(-E.one)=b\n" ++
            "let bits:@TypeOf(E.one & .two)=c\n" ++
            "let inferred=E.one+.two\nlet inferred_neg= -E.one\nlet x:E=inferred\nlet y:E=inferred_neg\n" ++
            "let explicit=E.one+.two\nlet unary= -E.one\n@print(f(),g(),h(),q,n,bits,x,y,explicit,unary)}}", .{kind});
        defer std.testing.allocator.free(source);
        const one = try std.mem.replaceOwned(u8, std.testing.allocator, source, ".one", if (std.mem.eql(u8, kind, "union")) ".one[]" else ".one");
        defer std.testing.allocator.free(one);
        const contextual_source = try std.mem.replaceOwned(u8, std.testing.allocator, one, ".two", if (std.mem.eql(u8, kind, "union")) ".two[]" else ".two");
        defer std.testing.allocator.free(contextual_source);
        var module = try Module.init(std.testing.allocator, "nominal-context.nov", contextual_source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (module.hasErrors()) for (module.diagnostics.items) |diagnostic| std.debug.print("nominal contextual {s}: {any} at {s}\n", .{ kind, diagnostic.tag, module.sourceSlice(diagnostic.span).? });
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
}

test "nominal operators exact generic arithmetic bit signatures and readonly queries" {
    for ([_]struct { op: Module.Operator, spelling: []const u8, compound: ?[]const u8 }{
        .{ .op = .add, .spelling = "+", .compound = "+=" },
        .{ .op = .sub, .spelling = "-", .compound = "-=" },
        .{ .op = .mul, .spelling = "*", .compound = "*=" },
        .{ .op = .div, .spelling = "/", .compound = "/=" },
        .{ .op = .rem, .spelling = "%", .compound = "%=" },
        .{ .op = .bit_and, .spelling = "&", .compound = null },
        .{ .op = .bit_or, .spelling = "|", .compound = null },
        .{ .op = .bit_xor, .spelling = "^", .compound = null },
    }) |case| {
        const statement = if (case.compound) |op| try std.fmt.allocPrint(std.testing.allocator, "a {s} a", .{op}) else try std.testing.allocator.dupe(u8, "");
        defer std.testing.allocator.free(statement);
        const source = try std.fmt.allocPrint(std.testing.allocator, "let Box:(T:type)->type=struct{{value:T,@[operator(.{s})]\nlet hook:(a:Box(T),b:Box(T))->Box(T)=a\n}}\nlet f:(a:Box(int),b:Box(int))->Box(int)=a {s} b\nlet main:()={{let mut a=Box(int).[value=1]\n{s}\n@print(f(a,a))}}", .{ @tagName(case.op), case.spelling, statement });
        defer std.testing.allocator.free(source);

        var module = try Module.init(std.testing.allocator, "nominal-generic-operator.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (module.hasErrors()) std.debug.print("generic operator diagnostics: {any}\n", .{module.diagnostics.items});
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
        const f = module.getDeclaration(module.lookup("f").?).?;
        const node = module.source.ast.declFunction(f.node).?.body;
        const ty = sema.entries[@backingInt(module.lookup("f").?)].type_id.?;
        const operand = sema.ir.getType(ty).?.function.params[0];
        const declarations = module.declarations.items.len;
        const types = sema.ir.types.items.len;
        const functions = sema.ir.functions.items.len;
        var validation = try QueryValidation.init(&sema.ir);
        defer validation.deinit();
        try std.testing.expect(try validation.operator(&module, node, operand, case.op));
        try std.testing.expectEqual(declarations, module.declarations.items.len);
        try std.testing.expectEqual(types, sema.ir.types.items.len);
        try std.testing.expectEqual(functions, sema.ir.functions.items.len);
    }
}

fn testNominalOperators(allocator: std.mem.Allocator) !void {
    const source =
        \\let N=struct{
        \\value:int,
        \\@[operator(.add)]
        \\let plus:(a:N,b:N)->N=N.[value=a.value+b.value]
        \\@[operator(.less_than)]
        \\let before:(a:N,b:N)->bool=a.value<b.value
        \\@[operator(.neg)]
        \\let negative:(a:N)->N=N.[value= -a.value]
        \\}
        \\let Holder=struct{n:N,}
        \\let f:(a:N,b:N)={
        \\let mut n=a
        \\n+=b
        \\let mut h=Holder.[n=a]
        \\h.n+=b
        \\let mut items=[a]
        \\items[0]+=b
        \\let r=&n
        \\r.*+=b
        \\@print(-a,a+b,a<b,a>b,a<=b,a>=b)
        \\}
    ;
    var module = try Module.init(allocator, "nominal-operators.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("nominal operator diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var calls: usize = 0;
    for (sema.ir.functions.items) |function| if (function.body) |body| {
        for (body.instructions) |instruction| if (instruction.op == .call) {
            calls += 1;
            const callee = body.instructions[@backingInt(instruction.op.call.callee)].op.function_ref;
            try std.testing.expect(sema.ir.getFunction(callee).?.body != null);
        };
    };
    try std.testing.expect(calls >= 10);
    const f = module.getDeclaration(module.lookup("f").?).?;
    const node = module.source.ast.declFunction(f.node).?.body;
    const function_ty = sema.entries[@backingInt(module.lookup("f").?)].type_id.?;
    const operand = sema.ir.getType(function_ty).?.function.params[0];
    var validation = try QueryValidation.init(&sema.ir);
    defer validation.deinit();
    for ([_]Module.Operator{ .add, .less_than, .neg }) |op|
        try std.testing.expect(try validation.operator(&module, node, operand, op));
}

test "nominal operators imported concrete owners enforce hook visibility" {
    for ([_]bool{ false, true }) |public| {
        const owner_source = try std.fmt.allocPrint(std.testing.allocator, "@[public]\nlet Box:(T:type)->type=struct{{value:T,@[operator(.add)]\n{s}let hook:(a:Box(T),b:Box(T))->Box(T)=a\n}}", .{if (public) "@[public]\n" else ""});
        defer std.testing.allocator.free(owner_source);
        var comp = Compilation.init(std.testing.allocator);
        defer comp.deinit();
        const root = try comp.addSource("/nominal/main.nov", "let model=@import(\"model.nov\")\nlet main:()={let a=model.Box(int).[value=1]\n@print(a+a)}");
        const owner = try comp.addSource("/nominal/model.nov", owner_source);
        comp.setRoot(root);
        const module = comp.getModule(root).?;
        const local = module.lookup("model").?;
        try comp.imports.append(std.testing.allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = owner, .named = false, .span = module.getDeclaration(local).?.name_span });
        var sema = try Lowering.lowerCompilation(&comp);
        defer sema.deinit();
        try std.testing.expectEqual(!public, comp.hasErrors());
        if (public) {
            try std.testing.expect(sema.lowering_complete);
            try sema.ir.verify();
        } else try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_operator_signature, module.diagnostics.items[0].tag);
    }
}

test "nominal operators reject inexact hooks mutable references and unsupported operators" {
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = "let N=struct{@[operator(.add)]\nlet hook:(a:N,b:N)->bool=true\n}\nlet f:(a:N,b:N)->N=a+b", .tag = .expression_type_mismatch },
        .{ .source = "let N=struct{@[operator(.less_than)]\nlet hook:(a:N,b:N)->N=a\n}\nlet f:(a:N,b:N)->bool=a<=b", .tag = .invalid_operator_signature },
        .{ .source = "let N=struct{@[operator(.neg)]\nlet hook:(a:N,b:N)->N=a\n}\nlet f:(a:N)->N= -a", .tag = .invalid_operator_signature },
        .{ .source = "let N=struct{@[operator(.add)]\nlet hook:(a:&mut N,b:&N)->N=N.[]\n}\nlet f:(a:N,b:N)->N=a+b", .tag = .invalid_operator_signature },
        .{ .source = "let N=struct{@[operator(.add)]\nlet hook:(a:N,b:N)->N=a\n}\nlet f:()={let n=N.[]\nlet r=&n\n@print(r+r)}", .tag = .operator_not_supported },
        .{ .source = "let N=struct{@[operator(.add)]\nlet hook:(a:&N,b:&int)->N=a.*\n}\nlet f:(a:N,b:&int)->N=a+b", .tag = .operator_not_supported },
        .{ .source = "let N=struct{@[operator(.add)]\nlet hook:(a:&int,b:&N)->N=b.*\n}\nlet f:(a:&int,b:N)->N=a+b", .tag = .operator_not_supported },
        .{ .source = "let N=struct{@[operator(.add)]\nlet hook:(a:&N,b:&N)->N=a.*\n}\nlet f:(a:N,b:&N)->N=a+b", .tag = .operator_not_supported },
        .{ .source = "let N=struct{}\nlet f:(a:N,b:N)->N=a+b", .tag = .operator_not_supported },
        .{ .source = "let N=struct{}\nlet f:(a:N)->N=~a", .tag = .operator_not_supported },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "nominal-operator-error.nov", case.source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
    }
}

test "nominal operators order calls preserve evaluation order before reversing snapshots" {
    for ([_][]const u8{ "<", ">", "<=", ">=" }) |op| {
        for ([_][]const u8{ "a:N,b:N", "a:&N,b:&N", "a:N,b:&N", "a:&N,b:N" }) |params| {
            const source = try std.fmt.allocPrint(std.testing.allocator, "let N=struct{{value:[]int,@[operator(.less_than)]\nlet before:({s})->bool=true\n}}\nlet left:()->N=N.[value=[1]]\nlet right:()->N=N.[value=[2]]\nlet f:()->bool=left() {s} right()", .{ params, op });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "nominal-order.nov", source);
            defer module.deinit();
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expect(!module.hasErrors());
            try std.testing.expect(sema.lowering_complete);
            try sema.ir.verify();
            var found = false;
            for (sema.ir.functions.items) |function| {
                if (!std.mem.eql(u8, function.name, "f")) continue;
                found = true;
                const body = function.body.?;
                var calls: [3]Ir.ValueId = undefined;
                var count: usize = 0;
                for (body.instructions, 0..) |instruction, index| {
                    if (instruction.op != .call) continue;
                    try std.testing.expect(count < calls.len);
                    calls[count] = @fromBackingInt(@intCast(index));
                    const call = instruction.op.call;
                    const callee = body.instructions[@backingInt(call.callee)].op.function_ref;
                    const target = sema.ir.getFunction(callee).?;
                    if (count < 2) {
                        try std.testing.expectEqualStrings(if (count == 0) "left" else "right", target.name);
                    } else {
                        const reversed = std.mem.eql(u8, op, ">") or std.mem.eql(u8, op, "<=");
                        var snapshots: [2]Ir.ValueId = undefined;
                        for (call.args, 0..) |arg, i| {
                            snapshots[i] = arg;
                            const argument = body.instructions[@backingInt(arg)];
                            if (argument.op == .reference_argument) {
                                const borrow = body.instructions[@backingInt(argument.op.reference_argument.borrow)].op.borrow_start;
                                try std.testing.expect(!borrow.mutable);
                                const reservation = body.instructions[@backingInt(borrow.reservation)].op.borrow_reserve;
                                try std.testing.expect(@backingInt(reservation) > @backingInt(calls[1]));
                                snapshots[i] = body.instructions[@backingInt(reservation)].op.local_slot;
                            }
                        }
                        try std.testing.expectEqual(reversed, @backingInt(snapshots[0]) > @backingInt(snapshots[1]));
                        try std.testing.expect(@backingInt(snapshots[0]) >= @backingInt(calls[0]));
                        try std.testing.expect(@backingInt(snapshots[1]) >= @backingInt(calls[0]));
                    }
                    count += 1;
                }
                try std.testing.expectEqual(@as(usize, 3), count);
                const result = body.instructions[@backingInt(body.result)].op;
                try std.testing.expectEqual(op.len == 2, result == .unary and result.unary.op == .bool_not);
            }
            try std.testing.expect(found);
        }
    }
}

test "nominal operators lower direct demanded calls and compound storage paths" {
    try testNominalOperators(std.testing.allocator);
}

fn testReadonlyOperators(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "readonly-operators.nov",
        \\let N=struct{value:int,
        \\@[operator(.add)]
        \\let add:(a:&N,b:&u8)->N=N.[value=a.*.value+if b.*==0 {0} else {1}]
        \\@[operator(.sub)]
        \\let sub:(a:N,b:&N)->N=a
        \\@[operator(.mul)]
        \\let mul:(a:&u8,b:N)->int=b.value+if a.*==0 {0} else {1}
        \\@[operator(.equal)]
        \\let equal:(a:&N,b:&N)->bool=a.*.value==b.*.value
        \\@[operator(.neg)]
        \\let neg:(a:&N)->int= -a.*.value
        \\}
        \\let Holder=struct{n:N,}
        \\let Box:(T:type)->type=struct{value:T,@[operator(.add)]
        \\let add:(a:&@This(),b:&T)->T=a.*.value+b.*
        \\}
        \\let f:(a:N,b:u8)={
        \\let sum:N=a+b
        \\let literal:N=a+2
        \\let mixed:N=a-a
        \\let reverse:int=2*a
        \\let negative:int= -a
        \\let equal:bool=a==a
        \\let queried:@TypeOf(a+2)=sum
        \\let generic:int=Box(int).[value=1]+2
        \\let mut n=a
        \\n+=2
        \\let mut h=Holder.[n=a]
        \\h.n+=2
        \\let mut xs=[a]
        \\xs[0]+=2
        \\let r=&n
        \\r.*+=2
        \\}
    );
    defer module.deinit();
    try std.testing.expect(!module.hasErrors());
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("readonly operator diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    const f = module.lookup("f").?;
    const params = sema.ir.getType(sema.entries[@backingInt(f)].type_id.?).?.function.params;
    const node = module.source.ast.declFunction(module.getDeclaration(f).?.node).?.body;
    const declarations = module.declarations.items.len;
    const types = sema.ir.types.items.len;
    const functions = sema.ir.functions.items.len;
    var query = try QueryValidation.init(&sema.ir);
    defer query.deinit();
    try std.testing.expectEqual(params[0], (try query.operatorOperands(&module, node, params, .add)).?);
    try std.testing.expectEqual(try defaultIntegerType(&query.ir), (try query.operatorOperands(&module, node, params[0..1], .neg)).?);
    try std.testing.expectEqual(declarations, module.declarations.items.len);
    try std.testing.expectEqual(types, sema.ir.types.items.len);
    try std.testing.expectEqual(functions, sema.ir.functions.items.len);
}

test "readonly operators lower snapshot loans mixed literals compounds and queries under OOM" {
    try testReadonlyOperators(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyOperators, .{});
}

fn testMixedOperators(allocator: std.mem.Allocator) !void {
    const source =
        \\let N=struct{value:int,
        \\@[operator(.add)]
        \\let scalar:(a:N,b:int)->int=a.value+b
        \\@[operator(.add)]
        \\let self:(a:N,b:N)->N=a
        \\@[operator(.add)]
        \\let array:(a:[]int,b:N)->[]int=a
        \\@[operator(.add)]
        \\let writableArray:(a:[]mut int,b:N)->[]mut int=a
        \\@[operator(.sub)]
        \\let subtract:(a:N,b:int)->N=a
        \\@[operator(.mul)]
        \\let right:(a:int,b:N)->str="mixed"
        \\@[operator(.equal)]
        \\let mixed:(a:N,b:int)->bool=a.value==b
        \\@[operator(.equal)]
        \\let same:(a:N,b:N)->bool=true
        \\@[operator(.less_than)]
        \\let before:(a:int,b:N)->bool=a<b.value
        \\@[operator(.neg)]
        \\let negative:(a:N)->int= -a.value
        \\}
        \\let Holder=struct{n:N,}
        \\let f:(a:N,b:int)={
        \\let sum:int=a+b
        \\let chain:int=a+b+b
        \\let reverse:str=b*a
        \\let array:[]int=[1]+a
        \\let mut values:[]mut int=[1]
        \\values+=a
        \\let negative:int= -a
        \\let inferred=a+1
        \\let exact:int=inferred
        \\let eq:bool=a==b
        \\let ne:bool=a!=b
        \\let same:bool=a==a
        \\let member:bool=a in [a]
        \\let gt:bool=a>b
        \\let le:bool=a<=b
        \\let lt:bool=b<a
        \\let ge:bool=b>=a
        \\let mut n=a
        \\n-=b
        \\let mut h=Holder.[n=a]
        \\h.n-=b
        \\let mut xs=[a]
        \\xs[0]-=b
        \\let r=&n
        \\r.*-=b
        \\let queried:@TypeOf(a+b)=sum
        \\}
    ;
    var module = try Module.init(allocator, "mixed-operators.nov", source);
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("mixed diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    const f = module.lookup("f").?;
    const params = sema.ir.getType(sema.entries[@backingInt(f)].type_id.?).?.function.params;
    const node = module.source.ast.declFunction(module.getDeclaration(f).?.node).?.body;
    const declarations = module.declarations.items.len;
    const types = sema.ir.types.items.len;
    const functions = sema.ir.functions.items.len;
    var query = try QueryValidation.init(&sema.ir);
    defer query.deinit();
    try std.testing.expectEqual(params[1], (try query.operatorOperands(&module, node, params, .add)).?);
    try std.testing.expectEqual(params[0], (try query.operatorOperands(&module, node, &.{ params[0], params[0] }, .add)).?);
    try std.testing.expectEqual(declarations, module.declarations.items.len);
    try std.testing.expectEqual(types, sema.ir.types.items.len);
    try std.testing.expectEqual(functions, sema.ir.functions.items.len);
}

test "mixed operators exact overloads lowering and readonly query under OOM" {
    try testMixedOperators(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMixedOperators, .{});
}

fn testMixedOperatorAmbiguity(allocator: std.mem.Allocator, readonly: bool) !void {
    var module = try Module.init(allocator, "mixed-operator-ambiguity.nov",
        \\let A=struct{@[operator(.add)]
        \\let first:(a:A,b:B)->int=1
        \\}
        \\let B=struct{@[operator(.add)]
        \\let second:(a:A,b:B)->bool=true
        \\}
        \\let f:(a:A,b:B)->int=a+b
    );
    defer module.deinit();
    if (readonly) {
        var ir = Ir.init(allocator);
        defer ir.deinit();
        const a = try ir.internType(.{ .record = .{ .identity = @backingInt(module.lookup("A").?), .fields = &.{} } });
        const b = try ir.internType(.{ .record = .{ .identity = @backingInt(module.lookup("B").?), .fields = &.{} } });
        const node = module.source.ast.declFunction(module.getDeclaration(module.lookup("f").?).?.node).?.body;
        const types = ir.types.items.len;
        const declarations = module.declarations.items.len;
        var query = try QueryValidation.init(&ir);
        defer query.deinit();
        try std.testing.expect(try query.operatorOperands(&module, node, &.{ a, b }, .add) == null);
        try std.testing.expectEqual(types, ir.types.items.len);
        try std.testing.expectEqual(declarations, module.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    } else {
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!sema.lowering_complete);
    }
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    const diagnostic = module.diagnostics.items[0];
    try std.testing.expectEqual(Module.Diagnostic.Tag.ambiguous_operator, diagnostic.tag);
    try std.testing.expectEqualStrings("first", module.sourceSlice(diagnostic.related.?).?);
}

test "mixed operators both owner ambiguity diagnoses selected hook in direct and readonly paths under OOM" {
    for ([_]bool{ false, true }) |readonly| {
        try testMixedOperatorAmbiguity(std.testing.allocator, readonly);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMixedOperatorAmbiguity, .{readonly});
    }
}

test "mixed operators reject ambiguity reversed signatures and compound result mismatch" {
    for ([_][]const u8{
        "let A=struct{@[operator(.add)]\nlet hook:(a:A,b:B)->int=1\n}\nlet B=struct{@[operator(.add)]\nlet hook:(a:A,b:B)->bool=true\n}\nlet f:(a:A,b:B)->int=a+b",
        "let A=struct{@[operator(.add)]\nlet hook:(a:A,b:int)->int=b\n}\nlet f:(a:A,b:int)={let mut n=a\nn+=b}",
        "let A=struct{@[operator(.less_than)]\nlet hook:(a:A,b:int)->bool=true\n}\nlet f:(a:A,b:int)->bool=a>b",
        "let A=struct{@[operator(.equal)]\nlet hook:(a:A,b:int)->bool=true\n}\nlet f:(a:A,b:int)->bool=b==a",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "mixed-invalid.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}

fn testMixedCallDefaults(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "mixed-call-defaults.nov",
        \\let Vector=struct{x:f64,@[operator(.mul)]
        \\let scale:(factor:f64,vector:Vector)->Vector=vector
        \\@[operator(.mul)]
        \\let dot:(left:Vector,right:Vector)->f64=left.x*right.x
        \\@[operator(.equal)]
        \\let scalarEquals:(scalar:f64,vector:Vector)->bool=scalar==vector.x
        \\}
        \\let multiply:(left:`A,right:`B)->`C=left*right
        \\let Box:(T:type)->type=struct{value:T,@[operator(.add)]
        \\let add:(box:@This(),value:T)->T=box.value+value
        \\@[operator(.add)]
        \\let addLeft:(value:T,box:@This())->T=value+box.value
        \\}
        \\let main:()={let vector=Vector.[x=2.0]
        \\@assert(multiply(2.0,vector)==Vector.[x=2.0])
        \\@assert(Vector.[x=2.0]==multiply(2.0,vector))
        \\@assert(multiply(vector,vector)==4.0)
        \\let queried:@TypeOf(multiply(2.0,vector))=vector
        \\@assert(queried==vector)
        \\@assert(Box(int).[value=3]+4==7)
        \\@assert(4+Box(int).[value=3]==7)
        \\}
    );
    defer module.deinit();
    try std.testing.expect(!module.hasErrors());
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("mixed call diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "mixed generic call defaults determine results before hook context under OOM" {
    try testMixedCallDefaults(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMixedCallDefaults, .{});
}

fn testMixedLiteralContexts(allocator: std.mem.Allocator) !void {
    const source =
        \\let E=enum{one,two,}
        \\let S=struct{x:int,@[operator(.add)]
        \\let add:(a:S,b:u8)->str="unsigned"
        \\@[operator(.sub)]
        \\let sub:(a:S,b:E)->str="enum"
        \\@[operator(.mul)]
        \\let mul:(a:u8,b:S)->str="right owner"
        \\@[operator(.less_than)]
        \\let lt:(a:u8,b:S)->bool=true
        \\}
        \\let EnumAdder=struct{x:int,@[operator(.add)]
        \\let add:(a:EnumAdder,b:E)->str="enum add"
        \\}
        \\let Vec=struct{x:int,@[operator(.add)]
        \\let add:(a:u8,b:Vec)->str="right add"
        \\}
        \\let C=struct{x:int,@[operator(.add)]
        \\let add:(a:C,b:u8)->C=a
        \\}
        \\let Holder=struct{c:C,}
        \\let unsigned:()->str=S.[x=1]+2
        \\let enumeration:()->str=S.[x=1]-.one
        \\let enum_add:()->str=EnumAdder.[x=1]+.one
        \\let scalar_add:()->str=2+Vec.[x=1]
        \\let reverse:()->str=2*S.[x=1]
        \\let order:()->bool=S.[x=1]>2
        \\let inferred:()={let text=S.[x=1]+2
        \\let exact:str=text
        \\}
        \\let query:()->str={let a:@TypeOf(S.[x=1]+2)="unsigned"
        \\let b:@TypeOf(S.[x=1]-.one)="enum"
        \\let c:@TypeOf(2*S.[x=1])="right owner"
        \\let d:@TypeOf(S.[x=1]>2)=true
        \\let e:@TypeOf(EnumAdder.[x=1]+.one)="enum add"
        \\let f:@TypeOf(2+Vec.[x=1])="right add"
        \\a+b+c+e+f
        \\}
        \\let compound:()->C={let mut c=C.[x=1]
        \\c+=2
        \\let mut h=Holder.[c=c]
        \\h.c+=2
        \\let mut items=[c]
        \\items[0]+=2
        \\let r=&c
        \\r.*+=2
        \\let q:@TypeOf(C.[x=1]+2)=c
        \\q
        \\}
        \\let main:()={@print(unsigned(),enumeration(),enum_add(),scalar_add(),reverse(),order(),query(),compound())
        \\inferred()}
    ;
    var module = try Module.init(allocator, "mixed-literal-contexts.nov", source);
    defer module.deinit();
    try std.testing.expect(!module.hasErrors());
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("mixed literal diagnostics: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "mixed operator literal execution and query contexts agree under OOM" {
    try testMixedLiteralContexts(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMixedLiteralContexts, .{});
}

test "mixed operator literal multiple contexts use defaults without coercing typed operands" {
    for ([_]bool{ false, true }) |query| {
        for ([_]struct { hooks: []const u8, operand: []const u8, valid: bool }{
            .{ .hooks = "@[operator(.add)]\nlet narrow:(a:S,b:u8)->str=\"narrow\"", .operand = "2", .valid = true },
            .{ .hooks = "@[operator(.add)]\nlet narrow:(a:S,b:u8)->str=\"narrow\"", .operand = "@as(int,2)", .valid = false },
            .{ .hooks = "@[operator(.add)]\nlet narrow:(a:S,b:u8)->str=\"narrow\"", .operand = "n", .valid = false },
            .{ .hooks = "@[operator(.add)]\nlet narrow:(a:S,b:u8)->str=\"narrow\"\n@[operator(.add)]\nlet native:(a:S,b:int)->str=\"native\"", .operand = "2", .valid = true },
            .{ .hooks = "@[operator(.add)]\nlet narrow:(a:S,b:u8)->str=\"narrow\"\n@[operator(.add)]\nlet wide:(a:S,b:u16)->str=\"wide\"", .operand = "2", .valid = false },
        }) |case| {
            const expression_source = try std.fmt.allocPrint(std.testing.allocator, "S.[x=1]+{s}", .{case.operand});
            defer std.testing.allocator.free(expression_source);
            const body = if (query) try std.fmt.allocPrint(std.testing.allocator, "{{let q:@TypeOf({s})=\"result\"\nq}}", .{expression_source}) else try std.testing.allocator.dupe(u8, expression_source);
            defer std.testing.allocator.free(body);
            const source = try std.fmt.allocPrint(std.testing.allocator, "let S=struct{{x:int,{s}\n}}\nlet f:(n:int)->str={s}", .{ case.hooks, body });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "mixed-literal-defaults.nov", source);
            defer module.deinit();
            var sema = try Lowering.lower(&module);
            defer sema.deinit();
            try std.testing.expectEqual(!case.valid, module.hasErrors());
            if (case.valid) {
                try std.testing.expect(sema.lowering_complete);
                try sema.ir.verify();
            }
        }
    }
}

fn testEqualityShorthand(allocator: std.mem.Allocator, kind: []const u8, fields: []const u8, hooks: []const u8, expression_source: []const u8) !void {
    const source = try std.fmt.allocPrint(allocator, "let S={s}{{{s}\n{s}\n}}\nlet touch:(x:int)->int=x\nlet main:()={{let ordinary:bool={s}\nlet queried:@TypeOf({s})=ordinary\n@assert(queried==ordinary)}}", .{ kind, fields, hooks, expression_source, expression_source });
    defer allocator.free(source);
    var module = try Module.init(allocator, "equality-shorthand.nov", source);
    defer module.deinit();
    try std.testing.expect(!module.hasErrors());
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    if (module.hasErrors()) std.debug.print("equality shorthand {s}: {any}\n", .{ expression_source, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    if (std.mem.indexOf(u8, expression_source, "touch(") != null) {
        var calls: usize = 0;
        for (sema.ir.functions.items) |function| {
            if (!std.mem.eql(u8, function.name, "main")) continue;
            const body = function.body.?;
            for (body.instructions) |instruction| {
                if (instruction.op != .call) continue;
                const call = instruction.op.call;
                const callee = body.instructions[@backingInt(call.callee)].op.function_ref;
                if (!std.mem.eql(u8, sema.ir.getFunction(callee).?.name, "touch")) continue;
                calls += 1;
                const argument = body.instructions[@backingInt(call.args[0])].op.constant;
                try std.testing.expectEqual(@as(i128, @intCast(calls)), sema.ir.getConstant(argument).?.value.signed_integer);
            }
        }
        // Context probing and the matching TypeOf expression emit no calls.
        try std.testing.expectEqual(@as(usize, 2), calls);
    }
}

test "grouped equality shorthand retains context without duplicated effects under OOM" {
    for ([_][]const u8{
        "",
        "@[operator(.equal)]\nlet mixed:(a:S,b:int)->bool=true",
        "@[operator(.equal)]\nlet mixed:(a:S,b:int)->bool=true\n@[operator(.equal)]\nlet self:(a:S,b:S)->bool=true",
    }) |hooks| {
        for ([_]struct { kind: []const u8, fields: []const u8, expressions: []const []const u8 }{
            .{ .kind = "struct", .fields = "x:int,", .expressions = &.{
                "S.[x=1]=={.[x=1]}",
                "{{.[x=1]}}!=S.[x=2]",
                "S.[x=1]=={let x=1\n.[x=x]}",
                "S.[x=1]==if true {.[x=1]} else {.[x=2]}",
                "match true {true=>{.[x=1]}\nfalse=>{.[x=2]}}!=S.[x=2]",
                "S.[x=touch(1)]=={let seen=touch(2)\n.[x=1]}",
                "{let seen=touch(1)\n{.[x=1]}}==S.[x=touch(2)]",
            } },
            .{ .kind = "union", .fields = "none,some:int,", .expressions = &.{
                "S.none[]=={.none[]}", "{{.some[1]}}!=S.some[2]", "S.none[]==if true {.none[]} else {.some[1]}",
            } },
            .{ .kind = "enum", .fields = "one,two,", .expressions = &.{
                "S.one=={.one}", "{{.one}}!=S.two", "match true {true=>{.one}\nfalse=>{.two}}==S.one",
            } },
        }) |case| {
            for (case.expressions) |expression_source| {
                try testEqualityShorthand(std.testing.allocator, case.kind, case.fields, hooks, expression_source);
                try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testEqualityShorthand, .{ case.kind, case.fields, hooks, expression_source });
            }
        }
    }
}

test "equality shorthand preserves self context in direct lowering and queries under OOM" {
    for ([_][]const u8{
        "",
        "@[operator(.equal)]\nlet mixed:(a:S,b:int)->bool=true",
        "@[operator(.equal)]\nlet mixed:(a:S,b:int)->bool=true\n@[operator(.equal)]\nlet self:(a:S,b:S)->bool=true",
    }) |hooks| {
        for ([_]struct { kind: []const u8, fields: []const u8, expressions: []const []const u8 }{
            .{ .kind = "struct", .fields = "x:int,", .expressions = &.{ "S.[x=1]==.[x=1]", ".[x=1]!=S.[x=1]", "S.[x=1]!=.[x=2]", ".[x=1]==S.[x=1]", ".[x=1]==.[x=1]" } },
            .{ .kind = "union", .fields = "none,some:int,", .expressions = &.{ "S.none[]==.none[]", ".none[]!=S.none[]", "S.some[1]==.some[1]", ".some[1]!=S.some[2]" } },
            .{ .kind = "enum", .fields = "one,two,", .expressions = &.{ "S.one==.one", ".one!=S.two" } },
        }) |case| {
            for (case.expressions) |expression_source| {
                try testEqualityShorthand(std.testing.allocator, case.kind, case.fields, hooks, expression_source);
                try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testEqualityShorthand, .{ case.kind, case.fields, hooks, expression_source });
            }
        }
    }
}

fn testReadonlyEqualityDeclaration(allocator: std.mem.Allocator, signature: []const u8, valid: bool) !void {
    const source = try std.fmt.allocPrint(allocator, "let N=struct{{@[operator(.equal)]\nlet equal:{s}=unresolved_body\n}}", .{signature});
    defer allocator.free(source);
    var module = try Module.init(allocator, "readonly-equality-declaration.nov", source);
    defer module.deinit();
    try std.testing.expect(!module.hasErrors());
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const owner = module.lookup("N").?;
    const nominal = try ir.internType(.{ .record = .{ .identity = @backingInt(owner), .fields = &.{} } });
    const declarations = module.declarations.items.len;
    const types = ir.types.items.len;
    var query = try QueryValidation.init(&ir);
    defer query.deinit();
    try std.testing.expectEqual(valid, try query.comparable(&module, module.getDeclaration(owner).?.node, nominal));
    try std.testing.expectEqual(declarations, module.declarations.items.len);
    try std.testing.expectEqual(types, ir.types.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.equality.items.len);
    try std.testing.expectEqual(@as(usize, 0), ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, if (valid) 0 else 1), module.diagnostics.items.len);
    if (!valid) try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_operator_signature, module.diagnostics.items[0].tag);
}

test "readonly equality validates declarations before exact matching under OOM" {
    for ([_]struct { signature: []const u8, valid: bool = false }{
        .{ .signature = "(a:&N,b:&N)->bool", .valid = true },
        .{ .signature = "(a:&N,b:N)->bool", .valid = true },
        .{ .signature = "(a:N,b:&N)->bool", .valid = true },
        .{ .signature = "(a:&N,b:&int)->bool", .valid = true },
        .{ .signature = "(a:&int,b:N)->bool", .valid = true },
        .{ .signature = "(a:&mut N,b:&N)->bool" },

        .{ .signature = "(a:N)->bool" },
        .{ .signature = "(a:N,b:int)->int" },
        .{ .signature = "(a:int,b:int)->bool" },
        .{ .signature = "(a:N,b:int)->bool", .valid = true },
        .{ .signature = "(a:int,b:N)->bool", .valid = true },
    }) |case| {
        try testReadonlyEqualityDeclaration(std.testing.allocator, case.signature, case.valid);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReadonlyEqualityDeclaration, .{ case.signature, case.valid });
    }
}

test "mixed equality does not block structural self equality and membership" {
    var module = try Module.init(std.testing.allocator, "mixed-structural.nov",
        \\let N=struct{value:int,@[operator(.equal)]
        \\let mixed:(a:N,b:int)->bool=true
        \\}
        \\let f:(a:N)->bool=a==a and a in [a] and [a]==[a]
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
}

test "mixed operators imported private exact hooks diagnose without blocking structural equality" {
    for ([_]bool{ false, true }) |public| {
        for ([_][]const u8{ "a+1", "a==1", "a==a", "a in [a]", "[a]==[a]" }, 0..) |expression_source, index| {
            const owner_source = try std.fmt.allocPrint(std.testing.allocator, "@[public]\nlet N=struct{{value:int,@[operator(.add)]\n{s}let add:(a:N,b:int)->int=b\n@[operator(.equal)]\n{s}let equal:(a:N,b:int)->bool=true\n}}", .{ if (public) "@[public]\n" else "", if (public) "@[public]\n" else "" });
            defer std.testing.allocator.free(owner_source);
            const source = try std.fmt.allocPrint(std.testing.allocator, "let model=@import(\"model.nov\")\nlet main:()={{let a=model.N.[value=1]\n@print({s})}}", .{expression_source});
            defer std.testing.allocator.free(source);
            var comp = Compilation.init(std.testing.allocator);
            defer comp.deinit();
            const root = try comp.addSource("/mixed/main.nov", source);
            const owner = try comp.addSource("/mixed/model.nov", owner_source);
            comp.setRoot(root);
            const module = comp.getModule(root).?;
            const local = module.lookup("model").?;
            try comp.imports.append(std.testing.allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = owner, .named = false, .span = module.getDeclaration(local).?.name_span });
            var sema = try Lowering.lowerCompilation(&comp);
            defer sema.deinit();
            if (!public and index < 2) {
                try std.testing.expect(comp.hasErrors());
                try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_operator_signature, module.diagnostics.items[0].tag);
            } else {
                try std.testing.expect(!comp.hasErrors());
                try std.testing.expect(sema.lowering_complete);
                try sema.ir.verify();
            }
        }
    }
}

test "mixed operators allow safe calls with deferred handle rebinding" {
    for ([_][]const u8{ "let result=n+1", "let result=1*n", "let result=n==1", "let result=n>1", "n-=1" }) |operation| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let N=struct{{@[operator(.add)]\nlet add:(a:N,b:int)->int=b\n@[operator(.mul)]\nlet mul:(a:int,b:N)->int=a\n@[operator(.equal)]\nlet eq:(a:N,b:int)->bool=true\n@[operator(.less_than)]\nlet lt:(a:int,b:N)->bool=true\n@[operator(.sub)]\nlet sub:(a:N,b:int)->N=a\n}}\nlet f:()={{let mut a=[1]\nlet mut n=N.[]\nlet mut capture:()=(){{}}\nloop x in a {{{s}\ncapture=(){{a=[2]}}\n@print(x)}}\n}}", .{operation});
        defer std.testing.allocator.free(source);
        try testIterationCallProtection(std.testing.allocator, source, false);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIterationCallProtection, .{ source, false });
    }
}

test "nominal operators lowering cleans up every allocation failure" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testNominalOperators, .{});
}

test "body checking rolls back diagnostics and owned storage on allocation failure" {
    for ([_][]const u8{
        "let add: (a: i32, b: i32) -> i32 = a + b\nlet f: () -> i32 = add(1, 2)",
        "let bad: (x: i32) -> bool = x\nlet good: (p: i32, q: i32) -> i32 = p + q",
        "let f: (x: i32) -> i32 = missing(x)",
        "let f: (true: bool) -> bool = true",
        "let f: () -> i32 = {let a: i32 = 1\nlet b: i32 = {let c: i32 = a + 2\nc}\nb}",
        "let f: () -> i32 = {let x: i32 = 1\n{let x: i32 = 2\nx}}",
        "let f: () -> i32 = {let x: (missing) -> i32 = f\n1}",
        "let f: (p: i32) -> i32 = {let n = 1 + {let first = p\nlet second = {let inner = first\ninner}\nsecond}\nn}",
        "let f: () -> bool = {let n = missing\nn}",
        "let f: (p: i8) -> void = {let a = [0, {let inner = [0, p]\ninner[0]}]\n@println(a[0])}",
        "let f: (p: i8) -> void = {let a = [0, {let inner: missing = p\ninner}, p]\n}",
        "let f: (p: i8) -> void = {let a = [128, p]\n}",
        "let f: () -> void = {let n = []\n}",
        "let f: () -> void = {let n = {}\n}",
        "let f: (p: int) -> void = {let value = loop {if true {break 1}\nlet local = p\nbreak local}\n@println(value)}",
        "let f: (p: int) -> void = {let value = loop {if true {break 1}\nlet local: missing = p\nbreak local}\n}",
        "let f: () -> void = loop false : {let hidden = true\n} {@println(hidden)}",
        "let f: () -> int = loop {if true {break 1} else {break false}}",
    }) |source| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
}

test "iteration record loans respect owner mutability and reject capability escapes" {
    for ([_]struct { body: []const u8, tag: ?Module.Diagnostic.Tag = null }{
        .{ .body = "let mut a=[R.[inner=Cell.[n=1,s=\"x\"]]]\nloop &r in a {r.*.inner.n+=2\nr.*.inner.s+=\"!\"\nr.*.inner=Cell.[n=3,s=\"new\"]\nr.* =R.[inner=Cell.[n=4,s=\"row\"]]}" },
        .{ .body = "let a=[R.[inner=Cell.[n=1,s=\"x\"]]]\nloop &r in a {r.*.inner.n+=2}", .tag = .immutable_assignment },
        .{ .body = "let mut a=[R.[inner=Cell.[n=1,s=\"x\"]]]\nloop r in a {r.inner.n=2}", .tag = .immutable_assignment },
        .{ .body = "let a=[R.[inner=Cell.[n=1,s=\"x\"]]]\nloop &r in a {let copy=r.*\n@println(copy.inner.n)}" },
        .{ .body = "let mut a=[R.[inner=Cell.[n=1,s=\"x\"]]]\nloop &r in a {return &r}", .tag = .unsupported_borrow },
        .{ .body = "let mut a=[R.[inner=Cell.[n=1,s=\"x\"]]]\nloop &r in a {let escaped=[&r]\n}", .tag = .unsupported_borrow },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let Cell=struct{{n:int,s:str,}}\nlet R=struct{{inner:Cell,}}\nlet f:()={{\n{s}\n}}", .{case.body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "iteration-record.nov", source);
        defer module.deinit();
        errdefer std.debug.print("iteration record fixture: {s}\n", .{case.body});
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (case.tag) |tag| {
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
        } else {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expect(sema.lowering_complete);
            try sema.ir.verify();
        }
    }
}

test "iteration validates copies scoped loans source protection and unsupported iterables" {
    const cases = [_]struct { body: []const u8, tag: ?Module.Diagnostic.Tag = null }{
        .{ .body = "let a:[]i8=[1,2]\nloop x in a {let n:i8=x\n@println(a[0])}" },
        .{ .body = "let a:[]int=[1,2]\nloop x in a {loop y in a {@println(x,y)}}" },
        .{ .body = "let mut a:[]int=[1]\nlet b=a\nloop x in a {let mut copy=x\ncopy+=1\n@println(copy,b[0])}" },
        .{ .body = "let mut s=\"é😀\"\nloop r in s {let n:rune=r\ns=\"other\"\n@println(n)}" },
        .{ .body = "let mut a:[]mut int=[1]\nloop &x in a {x.* +=1\nlet copy=x.*\n@println(copy)}\na+=[3]" },
        .{ .body = "let a:[]int=[1]\nloop &x in a {@println(x.*)}" },
        .{ .body = "let a:[]int=[]\nloop _ in a {} else {}\nloop &x in a {} else {@println(@len(a))}" },
        .{ .body = "let mut a:[]mut int=[1]\nloop &x in a {x.* =loop _ in 0..1 {break x.*+1} else {x.*}}" },
        .{ .body = "let mut a:[]int=[1]\nlet r=&a\nloop x in r.* {@println(x)}" },
        .{ .body = "let a:[]int=[1]\nloop x in a {x=2}", .tag = .immutable_assignment },
        .{ .body = "let a:[]int=[1]\nloop &x in a {x.* +=2}", .tag = .immutable_assignment },
        .{ .body = "let mut a:[]int=[1]\nloop x in a {a[0]=2}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop x in a {a[0]+=2}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop x in a {a=[2]}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop x in a {a+=[2]}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop x in a {let r=&a[0]\nr.* =2}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop x in a {loop &y in a {}}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop &x in a {@println(a[0])}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop &x in a {@println(@len(a))}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop &x in a {a=[2]}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop &x in a {a+=[2]}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop &x in a {let r=&a[0]\n}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop &x in a {loop y in a {}}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop &x in a {let r=&x\n}", .tag = .unsupported_borrow },
        .{ .body = "let mut a:[]int=[1]\nloop &x in a {}\n@println(x.*)", .tag = .unknown_name },
        .{ .body = "let mut a:[]int=[1]\nloop &x in a {} else {@println(x.*)}", .tag = .unknown_name },
        .{ .body = "loop &x in [true] {}", .tag = .unsupported_iteration },
        .{ .body = "loop &x in \"é\" {}", .tag = .unsupported_iteration },
        .{ .body = "loop &x in 0..2 {}", .tag = .unsupported_iteration },
        .{ .body = "let a:[]int=[1]\nlet r=&a\nloop &x in r.* {}", .tag = .unsupported_iteration },
        .{ .body = "loop x in true {}", .tag = .unsupported_iteration },
        .{ .body = "loop x in f {}", .tag = .unsupported_iteration },
        .{ .body = "let mut a:[]int=[1]\nlet r=&a[0]\nloop x in a {r.* +=1}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nlet r=&a\nloop &x in a {@println(r.*[0])}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nloop x in a {let r=&x\n@println(r.*)}" },
        .{ .body = "let mut a:[]mut int=[1]\nloop &x in a {let copy=x.*\n@println(copy)}\nlet r=&a[0]\nr.* =3" },
        .{ .body = "let mut a:[]mut int=[1]\nloop &x in a {x.* +=1\n@println(a)}", .tag = .borrow_conflict },
        .{ .body = "loop x in [true] {break true}", .tag = .conditional_value_break },
        .{ .body = "let mut a:[]int=[1]\nloop x in a {let r=&a\n@println(r.*)}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]mut int=[1]\nlet mutate=(){a[0]=2}\nloop x in a {mutate()}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]mut int=[1]\nloop x in a {let mutate=(){a[0]=2}\nmutate()}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]mut int=[1]\nlet mutate=(){a+=[2]}\nlet hidden=(){mutate()}\nloop x in a {hidden()}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]mut int=[1]\nlet r=&a[0]\nloop x in a {@println(x)}\nr.* =2", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]int=[1]\nlet b=a\nloop x in a {let mut copy=@clone(b)\ncopy[0]=2\n@println(a[0],x)}" },
        .{ .body = "let a:[]int=[1]\nloop x in a {let read=()->int {a[0]}\n@println(read(),x)}" },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f:()={{\n{s}\n}}", .{case.body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "iteration.nov", source);
        defer module.deinit();
        errdefer std.debug.print("iteration case: {s}\n", .{case.body});
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        if (case.tag) |tag| {
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
            try std.testing.expect(!sema.lowering_complete);
        } else {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expect(sema.lowering_complete);
            try sema.ir.verify();
        }
    }
}

const iteration_call_prelude =
    \\let R=struct{n:int=0,
    \\    let invoke:(self:R,cb:())=cb()
    \\    let nested:(self:R,cb:())={let run=(){cb()}
    \\        run()}
    \\@[stringify]
    \\    let toString:(self:R)->str="R"
    \\    @[noreturn]
    \\    let stop:(self:R,cb:())={cb()
    \\        @panic("stop")}
    \\}
    \\let G:(T:type)->type=struct{value:T,
    \\    let invoke:(self:@This(),cb:())={let run=(){cb()}
    \\        run()}
    \\}
    \\let Alias=R
    \\let invoke:(cb:())=cb()
    \\let main:()={let mut a:[]mut int=[1,2,3]
    \\    let mutate=(){let loan=&a[1]
    \\        loan.* =9}
    \\    let r=R.[]
    \\    let g=G(int).[value=0]
    \\
;

fn testIterationCallProtection(allocator: std.mem.Allocator, source: []const u8, conflict: bool) !void {
    var module = try Module.init(allocator, "iteration-call.nov", source);
    defer module.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer if (module.hasErrors()) {
        std.debug.print("iteration call fixture: {s}\ndiagnostics: {any}\n", .{ source, module.diagnostics.items });
    };
    if (conflict) {
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.borrow_conflict, module.diagnostics.items[0].tag);
        try std.testing.expect(module.diagnostics.items[0].related != null);
        try std.testing.expect(!sema.lowering_complete);
    } else {
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
    }
}

test "iteration call protection covers every call emission path and allocation failure" {
    for ([_][]const u8{
        "r.invoke(mutate)",
        "r.nested(mutate)",
        "g.invoke(mutate)",
        "R.invoke(r,mutate)",
        "Alias.invoke(r,mutate)",
        "G(int).invoke(g,mutate)",
        "mutate()",
        "mutate |> invoke",
        "@print(r)",
        "let text=\"{r}\"",
        "@print([r])",
        "let text=\"{[r]}\"",
        "r.stop(mutate)",
        "R.stop(r,mutate)",
        "let f=Alias.invoke\nf(r,mutate)",
        "let f=G(int).invoke\nf(g,mutate)",
        "loop y in [true] {r.invoke(mutate)}",
    }) |call| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "{s}loop x in a {{{s}\n}}\n}}", .{ iteration_call_prelude, call });
        defer std.testing.allocator.free(source);
        const conflict = !std.mem.startsWith(u8, call, "@print") and !std.mem.startsWith(u8, call, "let text=") and
            !std.mem.eql(u8, call, "r.stop(mutate)") and !std.mem.eql(u8, call, "R.stop(r,mutate)");
        try testIterationCallProtection(std.testing.allocator, source, conflict);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIterationCallProtection, .{ source, conflict });
    }
}

test "iteration call protection uses final boxing across backedges and child bodies" {
    const prelude =
        \\let R=struct{let invoke:(self:R,cb:())={let run=(){cb()}
        \\    run()}
        \\@[stringify]
        \\    let toString:(self:R)->str="R"
        \\}
        \\let G:(T:type)->type=struct{value:T,
        \\    let invoke:(self:@This(),cb:())=cb()
        \\}
        \\let invoke:(cb:())=cb()
        \\
    ;
    for ([_]struct { call: []const u8, capture: []const u8 }{
        .{ .call = "f()", .capture = "f=(){let loan=&a[2]\nloan.* =9}" },
        .{ .call = "r.invoke(f)", .capture = "f=(){let loan=&a[2]\nloan.* =9}" },
        .{ .call = "g.invoke(f)", .capture = "f=(){let loan=&a[2]\nloan.* =9}" },
        .{ .call = "f |> invoke", .capture = "f=(){let loan=&a[2]\nloan.* =9}" },
        .{ .call = "let call=R.invoke\ncall(r,f)", .capture = "f=(){let loan=&a[2]\nloan.* =9}" },
        .{ .call = "loop _ in 0..1 {r.invoke(f)}", .capture = "loop _ in 0..1 {f=(){let loan=&a[2]\nloan.* =9}}" },
        .{ .call = "f()", .capture = "f=(){let change=(){let loan=&a[2]\nloan.* =9}\nchange()}" },
        .{ .call = "@print(r)", .capture = "f=(){let loan=&a[2]\nloan.* =9}" },
        .{ .call = "let text=\"{r}\"", .capture = "f=(){let loan=&a[2]\nloan.* =9}" },
        .{ .call = "@print([r])", .capture = "f=(){let loan=&a[2]\nloan.* =9}" },
        .{ .call = "let text=\"{[r]}\"", .capture = "f=(){let loan=&a[2]\nloan.* =9}" },
    }) |case| {
        const body = try std.fmt.allocPrint(
            std.testing.allocator,
            "let mut a:[]mut int=[1,2,3]\nlet mut f:()=(){{}}\nlet r=R.[]\nlet g=G(int).[value=0]\nloop x in a {{{s}\n{s}\n@print(x)}}",
            .{ case.call, case.capture },
        );
        defer std.testing.allocator.free(body);
        for ([_]bool{ false, true }) |child| {
            const source = if (child)
                try std.fmt.allocPrint(std.testing.allocator, "{s}let main:()={{let run=(){{{s}\n}}\nrun()}}", .{ prelude, body })
            else
                try std.fmt.allocPrint(std.testing.allocator, "{s}let main:()={{{s}\n}}", .{ prelude, body });
            defer std.testing.allocator.free(source);
            const conflict = !std.mem.startsWith(u8, case.call, "@print") and !std.mem.startsWith(u8, case.call, "let text=");
            try testIterationCallProtection(std.testing.allocator, source, conflict);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIterationCallProtection, .{ source, conflict });
        }
    }
}

test "iteration call protection retains spans and slots after loop scope restoration" {
    const source =
        \\let main:()={let mut a:[]mut int=[1,2,3]
        \\    let mut f:()=(){}
        \\    loop _ in 0..2 {loop x in a {f()
        \\        @print(x)}
        \\        f=(){let loan=&a[2]
        \\            loan.* =9}}
        \\}
    ;
    try testIterationCallProtection(std.testing.allocator, source, true);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testIterationCallProtection, .{ source, true });
    var module = try Module.init(std.testing.allocator, "iteration-call-span.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    const diagnostic = module.diagnostics.items[0];
    try std.testing.expectEqualStrings("f()", module.sourceSlice(diagnostic.span).?);
    try std.testing.expect(std.mem.startsWith(u8, module.sourceSlice(diagnostic.related.?).?, "loop x in a"));
}

test "reusable range values preserve exact inference and reject unsupported value uses" {
    const cases = [_]struct { body: []const u8, accepted: bool }{
        .{ .body = "{let r=0..2\nlet copy=r\nloop i in copy {let n: uint=i\n}}", .accepted = true },
        .{ .body = "{let r=-1..2\nloop i in r {let n: int=i\n}}", .accepted = true },
        .{ .body = "{let a: i8=-1\nlet r=a..2\nloop i in r {let n: i8=i\n}}", .accepted = true },
        .{ .body = "{let r=if true {0..2} else {0..=3}\nloop i in r {}}", .accepted = true },
        .{ .body = "{let r=loop _ in 0..1 {break 0..2} else {1..=2}\nloop i in r {}}", .accepted = true },
        .{ .body = "{let r=0..2\nloop _ in r {}\nloop _ in r {}}", .accepted = true },
        .{ .body = "{let r=1..2\nloop i in r {let n: int=i\n}}", .accepted = false },
        .{ .body = "{let r=-1..2\nloop i in r {let n: uint=i\n}}", .accepted = false },
        .{ .body = "{let a: i8=1\nlet b: i16=2\nlet r=a..b\n}", .accepted = false },
        .{ .body = "{let mut r=0..2\nr=-1..2}", .accepted = false },
        .{ .body = "{let mut r=0..2\nr.start=1}", .accepted = false },
        .{ .body = "{let r=0..2\n@println(r.start)}", .accepted = false },
        .{ .body = "{let r=0..2\nlet items=[r]\n}", .accepted = true },
        .{ .body = "{let r=true..false\n}", .accepted = false },
        .{ .body = "{loop i in true {}}", .accepted = false },
        .{ .body = "{let r=0..2\nloop i in r {} else {@println(i)}}", .accepted = false },
        .{ .body = "{let r=0..2\nlet n=42\n}", .accepted = true },
        .{ .body = "{let r=if true {@as(i8, 0)..2} else {0..2}\n}", .accepted = true },
        .{ .body = "{let r=0..2\nlet s=r..r\n}", .accepted = false },
        .{ .body = "{let r=1 + 1..3\n}", .accepted = true },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f: () = {s}", .{case.body});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "range-value-types.nov", source);
        defer module.deinit();
        errdefer std.debug.print("range value case: {s}\n", .{case.body});
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expectEqual(case.accepted, sema.lowering_complete);
        try std.testing.expectEqual(!case.accepted, module.hasErrors());
        if (case.accepted) try sema.ir.verify();
        for (module.diagnostics.items) |diagnostic| {
            try std.testing.expect(diagnostic.span.start < diagnostic.span.end);
            try std.testing.expect(diagnostic.span.end <= source.len);
        }
    }
}

test "assert borrow CFG preserves branch loop continuation and fallback boundaries" {
    for ([_]struct { body: []const u8, conflict: bool = false }{
        .{ .body = "loop {@println(r.*)\nn=1\n@assert(true)}", .conflict = true },
        .{ .body = "loop {@println(r.*)\nn=1\n@assert(false)}", .conflict = true },
        .{ .body = "if flag {n=1\n@assert(true)} else {@println(r.*)}" },
        .{ .body = "if flag {@println(r.*)} else {n=1\n@assert(true)}" },
        .{ .body = "if flag {n=1\n@assert(false)} else {@println(r.*)}" },
        .{ .body = "if flag {n=1\n@assert(true)} else {@assert(true)}\n@println(r.*)", .conflict = true },
        .{ .body = "loop flag {@println(r.*)\nn=1\n@assert(true)}", .conflict = true },
        .{ .body = "loop flag : @assert(true) {@println(r.*)\nn=1}", .conflict = true },
        .{ .body = "loop flag : @println(r.*) {n=1\n@assert(true)}", .conflict = true },
        .{ .body = "loop {@println(r.*)\nif flag {n=1\n@assert(true)} else {continue}}", .conflict = true },
        .{ .body = "loop {if flag {loop {break}\n@println(r.*)\nn=1\n@assert(true)} else {continue}}", .conflict = true },
        .{ .body = "if flag {loop false {} else {n=1\n@assert(true)}} else {@println(r.*)}" },
        .{ .body = "loop false {} else {n=1\n@assert(true)}\n@println(r.*)", .conflict = true },
        .{ .body = "loop false {} else {@println(r.*)\n@assert(true)}\nn=1" },
        .{ .body = "@assert(r.* == 0,{n=1\n\"snapshot\"})" },
        .{ .body = "@assert(false,{n=1\n\"{r.*}\"})", .conflict = true },
        .{ .body = "@assert(true,{n=1\n\"{r.*}\"})", .conflict = true },
        .{ .body = "@assert(false,\"{r.*}\")\nn=1" },
        .{ .body = "@assert(true)\nn=1\n@println(r.*)", .conflict = true },
        .{ .body = "@assert(false)\nn=1\n@println(r.*)", .conflict = true },
        .{ .body = "if flag {n=1\n@assert(true,{return})} else {@println(r.*)}" },
    }) |case| try testAssertBorrowCfg(std.testing.allocator, case.body, case.conflict);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAssertBorrowCfg, .{ "loop {@println(r.*)\nn=1\n@assert(true)}", true });
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAssertBorrowCfg, .{ "if flag {n=1\n@assert(true)} else {@println(r.*)}", false });
}

fn testAssertBorrowCfg(allocator: std.mem.Allocator, body: []const u8, conflict: bool) !void {
    const source = try std.fmt.allocPrint(allocator, "let f:(flag:bool)={{let mut n:int=0\nlet r=&n\n{s}\n}}", .{body});
    defer allocator.free(source);
    var module = try Module.init(allocator, "assert-borrow.nov", source);
    defer module.deinit();

    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (conflict) {
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(Module.Diagnostic.Tag.borrow_conflict, module.diagnostics.items[0].tag);
        try std.testing.expectEqualStrings("&n", module.sourceSlice(module.diagnostics.items[0].related.?).?);
        try std.testing.expect(!result.lowering_complete);
    } else {
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
    }
}

test "static integer borrowing types CFG last use and bounded escapes" {
    const Case = struct { body: []const u8, diagnostic: ?Module.Diagnostic.Tag = null };
    for ([_]Case{
        .{ .body = "let y=&x; y.* +=1; y.* -=1; y.* *=2; y.* /=2; y.* %=2; @println(x)" },
        .{ .body = "let earlier=x; let y=&x; y.* +=1; @println(earlier,x); x=5" },
        .{ .body = "let y=&x; if flag {y.* +=1} else {@println(x)}; x=3" },
        .{ .body = "if flag {let y=&x; y.* +=1} else {let z=&x; z.* *=2}; @println(x)" },
        .{ .body = "let y=&x; loop flag {y.* +=1}; @println(x)" },
        .{ .body = "let y=&x; loop {y.* +=1; @println(x); break}; x=2" },
        .{ .body = "loop i in @as(int,0)..3 {let y=&x; y.* +=i; @println(x)}" },
        .{ .body = "let y=&x; loop {if flag {y.* +=1; break} else {@println(x); return}}; @println(x)" },
        .{ .body = "let y=&x; let b=flag and {y.* +=1; true}; @println(x,b)" },
        .{ .body = "let y=&x; let b=flag and {x=5; return}; y.* +=1; @println(b,x)" },
        .{ .body = "let y=&x; y.* +={return}" },
        .{ .body = "let y=&x; y.* +={@panic(\"stop\")}" },
        .{ .body = "let r=&a[0]; let y=&x; y.* +=1; r.*.n+=2; @println(x,a[0].n)" },
        .{ .body = "let y=&x; y.* +={let r=&a[0]; r.*.n+=1; 2}; @println(x,a[0].n)" },
        .{ .body = "let y=&x; @println(x); y.* +=1", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; x=5; y.* +=1", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; let z=&x; z.* +=1; y.* +=1", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; y.* +={x=5; 1}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; y.* +={x=5; return}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; loop {y.* +={x=5; break}}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; loop {y.* +={x=5; continue}}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; y.* +={@println(x); @panic(\"stop\")}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; loop {y.* +=1; @println(x); if flag {break}}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; loop {if flag {@println(x); continue} else {y.* +=1; break}}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; if flag {y.* +=1} else {@println(x)}; y.* +=1", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; let b=flag and {x=5; true}; y.* +=1; @println(b)", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; loop x==1 {y.* +=1}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; loop flag : @println(x) {y.* +=1}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; y.* +={let z=&x; z.* +=1; 1}", .diagnostic = .borrow_conflict },
        .{ .body = "let y=&x; y.* +=y.*" },
        .{ .body = "let y=&x; y.* =1" },
        .{ .body = "let y=&x; let z=y.*" },
        .{ .body = "let y=&x; @println(y.*)" },
        .{ .body = "let y=&x; return y.*", .diagnostic = .expression_type_mismatch },
        .{ .body = "let y=&x; let z=&y", .diagnostic = .unsupported_borrow },
        .{ .body = "let mut y=&x" },
        .{ .body = "let y:int=&x", .diagnostic = .expression_type_mismatch },
        .{ .body = "let fixed:int=1; let y=&fixed" },
        .{ .body = "let mut b=true; let y=&b" },
        .{ .body = "let y=&a" },
        .{ .body = "let y=&x; y.*.n+=1", .diagnostic = .unsupported_assignment_target },
        .{ .body = "let y=&x; y.* +=@as(i8,1)", .diagnostic = .expression_type_mismatch },
    }) |case| {
        const text = try std.testing.allocator.dupe(u8, case.body);
        defer std.testing.allocator.free(text);
        for (text) |*byte| if (byte.* == ';') {
            byte.* = '\n';
        };
        const source = try std.fmt.allocPrint(std.testing.allocator, "let R=struct{{n:int=0,}}\nlet f:(flag:bool)={{let mut x:int=1\nlet mut a=[R.[]]\n{s}\n}}", .{text});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "integer-borrow.nov", source);
        defer module.deinit();
        errdefer std.debug.print("integer borrow case: {s}; diagnostics: {any}\n", .{ case.body, module.diagnostics.items });
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var result = try Lowering.lower(&module);
        defer result.deinit();
        if (case.diagnostic) |tag| {
            try std.testing.expect(module.hasErrors());
            try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
            if (tag == .borrow_conflict) {
                const origin = module.diagnostics.items[0].related.?;
                try std.testing.expectEqualStrings("&x", module.sourceSlice(origin).?);
            }
        } else {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expect(result.lowering_complete);
            try result.ir.verify();
        }
    }
    for ([_][]const u8{ "u8", "u16", "u32", "u64", "u128", "i8", "i16", "i32", "i64", "i128", "uint", "int" }) |name| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f:()={{let mut x:{s}=1\nlet y=&x\ny.* +=1\ny.* -=1\ny.* *=2\ny.* /=2\ny.* %=2\n@println(x)}}", .{name});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "integer-width-borrow.nov", source);
        defer module.deinit();
        var result = try Lowering.lower(&module);
        defer result.deinit();
        errdefer std.debug.print("integer width {s}: {any}\n", .{ name, module.diagnostics.items });
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
    }
}

test "static borrowing structured last use conflicts and bounded escapes" {
    const Case = struct { body: []const u8, diagnostic: ?Module.Diagnostic.Tag = null };
    for ([_]Case{
        .{ .body = "let r=&a[0]; r.*.x+=1; @println(@len(a),a[0].x)" },
        .{ .body = "let r=&a[0]; if flag {r.*.x+=1} else {@println(@len(a))}; @println(@len(a))" },
        .{ .body = "if flag {let r=&a[0]; r.*.x=1} else {let s=&a[0]; s.*.x=2}; @println(@len(a))" },
        .{ .body = "loop i in 0..3 {let r=&a[0]; r.*.x+=1; @println(i,@len(a))}" },
        .{ .body = "let r=&a[0]; loop {r.*.x+=1; break}; @println(@len(a))" },
        .{ .body = "let r=&a[0]; loop {if flag {r.*.x+=1; break} else {@println(@len(a)); return}}; @println(@len(a))" },
        .{ .body = "let r=&a[0]; let independent=[R.[]]; let copy=independent; r.*.x=copy[0].x" },
        .{ .body = "let r=&a[0]; loop flag {r.*.x+=1; @println(@len(a)); break}; @println(@len(a))" },
        .{ .body = "let r=&a[0]; loop flag {if flag {r.*.x+=1; @println(@len(a)); break} else {return}}" },
        .{ .body = "let r=&a[0]; loop flag {r.*.x+=1}; @println(@len(a))" },
        .{ .body = "let r=&a[0]; let n:int={loop {r.*.x+=1; break}; @println(@len(a)); 1}; @println(n)" },
        .{ .body = "let r=&a[0]; loop {r.*.x+=1; loop {break}; @println(@len(a)); break}" },
        .{ .body = "let r=&a[0]; if flag {r.*.x+=1} else {@println(@len(a))}; r.*.x+=1", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; loop {r.*.x+=1; loop {@println(@len(a)); break}; if flag {break}}", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; loop {@len(a)==1} {r.*.x+=1}", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; loop flag : @println(@len(a)) {r.*.x+=1}", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; let b=flag and {a=[R.[]]; return}; r.*.x=1; @println(b)" },
        .{ .body = "let r=&a[0]; let b=flag and {r.*.x=1; true}; @println(@len(a),b)" },
        .{ .body = "let r=&a[0]; match flag {true=>r.*.x=1; false=>@println(@len(a))}; @println(@len(a))" },
        .{ .body = "let r=&a[0]; match flag {true=>r.*.x=1; false=>@println(@len(a))}; r.*.x=2", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; return r.*", .diagnostic = .expression_type_mismatch },
        .{ .body = "let r=&a[0]; @println(@len(a)); r.*.x=1", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; let b=a; r.*.x=1", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; a=[R.[]]; r.*.x=1", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; a+=[R.[]]; r.*.x=1", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; a[0]=R.[]; r.*.x=1", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; let s=&a[-1]; r.*.x=1; s.*.x=2", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; r.*.x+={a=[R.[]]; 1}", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; r.*.x={a=[R.[]]; 1}", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[{a=[R.[]]; 0}]; r.*.x=1", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[{a=[R.[]]; return}]; r.*.x=1", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[{@println(@len(a)); 0}]; r.*.x=1", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; loop {r.*.x+=1; @println(@len(a)); if flag {break}}", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; loop {r.*.x+=1; if flag {@println(@len(a)); continue} else {break}}", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; loop {if flag {@println(@len(a)); continue} else {r.*.x+=1; break}}", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; let b=flag and {a=[R.[]]; true}; r.*.x=1; @println(b)", .diagnostic = .borrow_conflict },
        .{ .body = "let r=&a[0]; let alias=r.*; alias.x=1", .diagnostic = .immutable_assignment },
        .{ .body = "let r=&a[0]; consume(r.*)" },
        .{ .body = "let r=&a[0]; let b:[]R=[r.*,r.*]" },
        .{ .body = "let r=&a[0]; let b={r.*}" },
        .{ .body = "let r=&a[0]; let s=&r.x", .diagnostic = .unsupported_borrow },
        .{ .body = "let r=&a[0]; r.* =R.[]" },
        .{ .body = "let immutable=[R.[]]; let r=&immutable[0]; @println(r.*.x)" },
        .{ .body = "let immutable=[R.[]]; let r=&immutable[0]; r.*.x=1", .diagnostic = .immutable_assignment },
    }) |case| {
        const body_text = try std.testing.allocator.dupe(u8, case.body);
        defer std.testing.allocator.free(body_text);
        for (body_text) |*byte| if (byte.* == 59) {
            byte.* = 10;
        };
        const source = try std.fmt.allocPrint(std.testing.allocator, "let R=struct{{x:int=0,}}\nlet consume:(r:R)={{}}\nlet f:(flag:bool)={{let mut a=[R.[]]\n{s}\n}}", .{body_text});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "borrow.nov", source);
        defer module.deinit();
        errdefer std.debug.print("borrow case: {s}; diagnostics: {any}\n", .{ case.body, module.diagnostics.items });
        errdefer std.debug.print("parse: {any} source: {s}", .{ module.source.ast.errors, source });
        var result = try Lowering.lower(&module);
        defer result.deinit();
        if (case.diagnostic) |tag| {
            try std.testing.expect(module.hasErrors());
            try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
            if (tag == .borrow_conflict or tag == .borrow_escape) try std.testing.expect(module.diagnostics.items[0].related != null);
        } else {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expect(result.lowering_complete);
            try result.ir.verify();
        }
    }
}

test "general borrowing readonly parameters exact types conflicts and unsupported capabilities" {
    const Case = struct { ty: []const u8, init: []const u8, replacement: []const u8 };
    for ([_]Case{
        .{ .ty = "bool", .init = "true", .replacement = "false" },
        .{ .ty = "int", .init = "@as(int,1)", .replacement = "2" },
        .{ .ty = "str", .init = "\"a\"+\"b\"", .replacement = "\"c\"" },
        .{ .ty = "E", .init = "E.a", .replacement = ".b" },
        .{ .ty = "R", .init = "R.[s=\"a\"]", .replacement = "R.[s=\"b\"]" },
        .{ .ty = "U", .init = "U.some[\"a\"]", .replacement = ".none[]" },
        .{ .ty = "G(str)", .init = "G(str).some[\"a\"]", .replacement = ".none[]" },
        .{ .ty = "[]int", .init = "[@as(int,1)]", .replacement = "[2]" },
        .{ .ty = "(int)->int", .init = "inc", .replacement = "inc" },
    }) |case| {
        inline for (0..7) |mode| {
            const body = try std.fmt.allocPrint(std.testing.allocator, switch (mode) {
                0 => "let r=&x\nlet copy=r.*\nconsume(r.*)\nreturn copy",
                1 => "let r=&x\nr.* ={s}\nreturn x",
                2 => "let r=&x\nlet copy=x\nconsume(r.*)\nreturn copy",
                3 => "let r=&x\nlet s=&x\nconsume(r.*)\nreturn s.*",
                4 => "let mut local:{s}=x\nlet r=&local\nr.* ={s}\nreturn local",
                5 => "let local=x\nlet r=&local\nr.* ={s}\nreturn local",
                else => "let local=x\nlet r=&local\nlet s=&r\nreturn s.*",
            }, if (mode == 4) .{ case.ty, case.replacement } else if (mode == 1 or mode == 5) .{case.replacement} else .{});
            defer std.testing.allocator.free(body);
            const source = try std.fmt.allocPrint(std.testing.allocator, "let E=enum{{a,b,}}\nlet R=struct{{s:str,}}\nlet U=union{{some:str,none,}}\nlet G:(T:type)->type=union{{some:T,none,}}\nlet inc:(x:int)->int=x+1\nlet consume:(v:{s})={{}}\nlet f:(x:{s})->{s}={{{s}\n}}\nlet entry:()={{let v:{s}={s}\nconsume(f(v))}}", .{ case.ty, case.ty, case.ty, body, case.ty, case.init });
            defer std.testing.allocator.free(source);
            var module = try Module.init(std.testing.allocator, "general-readonly.nov", source);
            defer module.deinit();
            var result = try Lowering.lower(&module);
            defer result.deinit();
            errdefer std.debug.print("case {s} mode {d}: {any}\n{s}\n", .{ case.ty, mode, module.diagnostics.items, source });
            if (mode == 0 or mode == 2 or mode == 3 or mode == 4) {
                try std.testing.expect(!module.hasErrors());
                try std.testing.expect(result.lowering_complete);
                try result.ir.verify();
            } else {
                const expected: Module.Diagnostic.Tag = switch (mode) {
                    1, 5 => .immutable_assignment,
                    else => .unsupported_borrow,
                };
                try std.testing.expect(module.hasErrors());
                try std.testing.expectEqual(expected, module.diagnostics.items[0].tag);
            }
        }
    }
}

test "general borrowing rejects void nonlocal capabilities wrong exact types and invalid operations" {
    const Case = struct { source: []const u8, diagnostic: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let f:()={let x:void={}\nlet r=&x\n}", .diagnostic = .unsupported_borrow },
        .{ .source = "let f:(x:void)={let r=&x\n}", .diagnostic = .invalid_parameter_type },
        .{ .source = "let x=true\nlet f:()={let r=&x\n}", .diagnostic = .unsupported_borrow },
        .{ .source = "let f:()={let mut x=true\nlet r=&x\nr.* =1}", .diagnostic = .literal_type_mismatch },
        .{ .source = "let f:()={let mut x:int=1\nlet r=&x\nr.* =@as(i8,2)}", .diagnostic = .expression_type_mismatch },
        .{ .source = "let R=struct{n:int,}\nlet S=struct{n:int,}\nlet f:()={let mut x=R.[n=1]\nlet r=&x\nr.* =S.[n=2]}", .diagnostic = .expression_type_mismatch },
        .{ .source = "let f:()={let mut x=true\nlet r=&x\nr.* +=true}", .diagnostic = .operator_not_supported },
        .{ .source = "let f:()={let mut x=\"a\"\nlet r=&x\nr.* -=\"b\"}", .diagnostic = .operator_not_supported },
        .{ .source = "let f:()={let x=[true]\nlet r=&x[0]\nr.* =false}", .diagnostic = .immutable_assignment },
        .{ .source = "let f:(x:[]str)={let r=&x[0]\nr.* +=\"b\"}", .diagnostic = .immutable_assignment },
        .{ .source = "let R=struct{n:int=0,}\nlet f:(x:R)={let r=&x\nr.*.n=1}", .diagnostic = .immutable_assignment },
        .{ .source = "let R=struct{n:int=0,}\nlet f:()={let mut x=R.[]\nlet r=&x\nx.n=1\n@println(r.*.n)}", .diagnostic = .borrow_conflict },

        .{ .source = "let f:()={let mut x=[true]\nlet r=&x\nr.*[0]={x=[false]\nreturn}}", .diagnostic = .borrow_conflict },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "general-negative.nov", case.source);
        defer module.deinit();
        errdefer std.debug.print("{s}: {any}\n", .{ case.source, module.diagnostics.items });
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(case.diagnostic, module.diagnostics.items[0].tag);
    }
}

fn testExplicitLocalReferences(allocator: std.mem.Allocator) !void {
    const source =
        \\let R=struct{n:u8=0,let get:(self:R)->u8=self.n
        \\}
        \\let f:()={
        \\let mut a:u8=0
        \\let mut b:u8=0
        \\let mut p:&mut u8=&a
        \\p.* =1
        \\p=&b
        \\a=3
        \\p.* =2
        \\let readonly:&u8=&a
        \\let typed:@TypeOf(p)=&b
        \\@println(readonly.*,typed.*,@TypeOf(p),@TypeOf(readonly))
        \\let mut record=R.[]
        \\let r=&record
        \\r.*.n=4
        \\@println(r.*.get())
        \\let mut items:[]mut u8=[1]
        \\let array=&items
        \\array.*[0]=2
        \\loop item in array.* {@println(item)}
        \\loop &item in items {item.* +=1}
        \\let callable=()->u8{1}
        \\let function=&callable
        \\@println(function.*())
        \\loop _ in 0..2 {let mut local=&a
        \\local.* =5
        \\local=&b
        \\local.* =6}
        \\}
    ;
    var module = try Module.init(allocator, "explicit-local-references.nov", source);
    defer module.deinit();
    errdefer if (module.hasErrors()) std.debug.print("explicit reference parse: {any}\n{any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer if (module.hasErrors()) std.debug.print("explicit references: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var reference_reads: usize = 0;
    for (sema.ir.functions.items) |function| if (function.body) |body| {
        for (body.instructions) |instruction| {
            try std.testing.expect(sema.ir.getType(instruction.ty).? != .reference);
            if (instruction.op == .borrow_read) reference_reads += 1;
        }
    };
    try std.testing.expect(reference_reads != 0);
}

test "explicit local references lower child values and rebind without pointer values under OOM" {
    try testExplicitLocalReferences(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testExplicitLocalReferences, .{});
}

test "CFG reference rebinding preserves slots across structured control flow" {
    for ([_][]const u8{
        "if flag {p=&b}",
        "if flag {p=&b} else {p=&a}",
        "match flag {true=>{p=&b}; false=>{p=&a}}",
        "let selected=flag and {p=&b; true}; @println(selected)",
        "let selected=flag or {p=&b; false}; @println(selected)",
        "{{p=&b}}",
        "loop flag {p=&b; break}",
        "loop _ in 0..0 {p=&b}",
        "loop _ in 0..2 {p=&b; continue}",
        "loop {p=&b; flag} {break}",
        "loop flag : {p=&b; break} {continue}",
        "loop false {} else {p=&b}",
        "let mut later:u8=0; p=&later",
        "if flag {let mut local=&b; local.* =1; local=&b; local.* =2}",
        "p.* ={p=&b; 3}",
        "p.* +={p=&b; 3}",
    }) |body| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f:(flag:bool)={{let mut a:u8=0; let mut b:u8=0; let mut p=&a; {s}; p.* =4; @println(p.*,@TypeOf(p))}}", .{body});
        defer std.testing.allocator.free(source);
        for (source) |*byte| if (byte.* == ';') {
            byte.* = '\n';
        };
        inline for (.{ false, true }) |emit| {
            var module = try Module.init(std.testing.allocator, "cfg-reference.nov", source);
            defer module.deinit();
            var analysis = if (emit) try Lowering.lower(&module) else try Sema.analyzeFunctions(&module);
            defer analysis.deinit();
            errdefer std.debug.print("CFG reference {s}: {any}\n{any}\n", .{ source, module.source.ast.errors, module.diagnostics.items });
            try std.testing.expect(!module.hasErrors());
            if (emit) {
                try std.testing.expect(analysis.lowering_complete);
                try analysis.ir.verify();
                var slots: usize = 0;
                var rebinds: usize = 0;
                var loads: usize = 0;
                for (analysis.ir.functions.items) |function| if (function.body) |ir_body| {
                    for (ir_body.instructions) |instruction| switch (instruction.op) {
                        .reference_slot => {
                            slots += 1;
                            try std.testing.expect(analysis.ir.getType(instruction.ty).? == .void);
                        },
                        .reference_rebind => |rebind| {
                            rebinds += 1;
                            try std.testing.expect(ir_body.instructions[@backingInt(rebind.slot)].op == .reference_slot);
                        },
                        .reference_load => {
                            loads += 1;
                        },
                        .borrow_read => |cap| try std.testing.expect(ir_body.instructions[@backingInt(cap)].op == .reference_load),
                        .borrow_store => |store| try std.testing.expect(ir_body.instructions[@backingInt(store.borrow)].op == .reference_load),
                        else => {},
                    };
                };
                try std.testing.expect(slots != 0 and rebinds != 0 and loads != 0);
            }
        }
    }
}

test "CFG reference parameter owners outlive branch local bindings" {
    const source = "let f:(x:u8,y:u8,flag:bool)->u8={let mut p=&x\nif flag {p=&y}\np.*}\nlet g:(x:u8,y:u8,flag:bool)={if flag {let mut local=&x\nlocal=&y\n@println(local.*)}}";
    inline for (.{ false, true }) |emit| {
        var module = try Module.init(std.testing.allocator, "reference-parameters.nov", source);
        defer module.deinit();
        var analysis = if (emit) try Lowering.lower(&module) else try Sema.analyzeFunctions(&module);
        defer analysis.deinit();
        errdefer std.debug.print("parameter references: {any}\n", .{module.diagnostics.items});
        try std.testing.expect(!module.hasErrors());
        if (emit) try analysis.ir.verify();
    }
}

test "CFG reference snapshots precede RHS and exclude type queries" {
    const source = "let f:()={let mut a:u8=1\nlet mut b:u8=2\nlet mut p=&a\np.* +={p=&b\n3}\nlet typed:@TypeOf(p)=&b\n@println(typed.*)}";
    var module = try Module.init(std.testing.allocator, "reference-snapshot.nov", source);
    defer module.deinit();
    errdefer std.debug.print("snapshot: {any}\n", .{module.diagnostics.items});
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    try std.testing.expect(!module.hasErrors());
    var loads: usize = 0;
    var snapshot: ?Ir.ValueId = null;
    var rebound = false;
    for (analysis.ir.functions.items) |function| if (function.body) |body| {
        for (body.instructions, 0..) |instruction, index| switch (instruction.op) {
            .reference_load => {
                loads += 1;
                if (snapshot == null) snapshot = @fromBackingInt(@intCast(index));
            },
            .reference_rebind => {
                try std.testing.expect(snapshot != null);
                rebound = true;
            },
            .borrow_store => |store| {
                try std.testing.expect(rebound);
                try std.testing.expectEqual(snapshot.?, store.borrow);
            },
            else => {},
        };
    };
    // One LHS snapshot despite the checking/read/store passes, and one final read.
    try std.testing.expectEqual(@as(usize, 2), loads);
}

test "CFG reference candidate owners retain active iteration protections" {
    for ([_][]const u8{
        "loop item in b {p=&b; @println(item)}",
        "if flag {p=&b}; loop item in b {p.* =[2]; @println(item)}",
        "if flag {p=&b} else {p=&a}; loop item in b {p.*[0]=2; @println(item)}",
        "loop &item in b {p=&b; item.* =2}",
    }) |body| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f:(flag:bool)={{let mut a:[]u8=[0]; let mut b:[]u8=[1]; let mut p=&a; {s}}}", .{body});
        defer std.testing.allocator.free(source);
        for (source) |*byte| if (byte.* == ';') {
            byte.* = '\n';
        };
        inline for (.{ false, true }) |emit| {
            var module = try Module.init(std.testing.allocator, "reference-iteration.nov", source);
            defer module.deinit();
            var analysis = if (emit) try Lowering.lower(&module) else try Sema.analyzeFunctions(&module);
            defer analysis.deinit();
            errdefer std.debug.print("{s}: {any}\n", .{ source, module.diagnostics.items });
            try std.testing.expect(module.hasErrors());
            try std.testing.expectEqual(Module.Diagnostic.Tag.borrow_conflict, module.diagnostics.items[0].tag);
        }
    }
}

test "CFG reference lifetimes reject inner storage even without later uses" {
    for ([_][]const u8{
        "{let mut inner:u8=0; p=&inner}",
        "if flag {let mut inner:u8=0; p=&inner}",
        "loop flag {let mut inner:u8=0; p=&inner; break}",
        "loop flag {let mut inner:u8=0; p=&inner; continue}",
        "let selected=flag and {let mut inner:u8=0; p=&inner; true}; @println(selected)",
    }) |body| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f:(flag:bool)={{let mut a:u8=0; let mut p=&a; {s}}}", .{body});
        defer std.testing.allocator.free(source);
        for (source) |*byte| if (byte.* == ';') {
            byte.* = '\n';
        };
        inline for (.{ false, true }) |emit| {
            var module = try Module.init(std.testing.allocator, "reference-lifetime.nov", source);
            defer module.deinit();
            var analysis = if (emit) try Lowering.lower(&module) else try Sema.analyzeFunctions(&module);
            defer analysis.deinit();
            try std.testing.expect(module.hasErrors());
            try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_borrow, module.diagnostics.items[0].tag);
        }
    }
}

test "explicit local references reject implicit reads and lifetime escapes" {
    for ([_]struct { body: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .body = "let p=&a; p=&b", .tag = .immutable_assignment },
        .{ .body = "let p:&u8=&a; p.* =1", .tag = .immutable_assignment },
        .{ .body = "let fixed:u8=0; let mut p=&fixed; p.* =1", .tag = .immutable_assignment },
        .{ .body = "let mut p=&a; if flag {let mut inner:u8=0; p=&inner}; p.* =1", .tag = .unsupported_borrow },
        .{ .body = "let mut p=&a; loop flag {let mut inner:u8=0; p=&inner}", .tag = .unsupported_borrow },
        .{ .body = "let mut p=&a; {let mut inner:u8=0; p=&inner}; p.* =1", .tag = .unsupported_borrow },
        .{ .body = "let p=&a; let q=p", .tag = .unsupported_borrow },
        .{ .body = "let p=&a; consume(p)", .tag = .unsupported_borrow },
        .{ .body = "let p=&a; return p", .tag = .unsupported_borrow },
        .{ .body = "let p=&a; let values=[p]", .tag = .unsupported_borrow },
        .{ .body = "let values:[]u8=[1]; let p=&values; @println(p[0])", .tag = .unsupported_borrow },
        .{ .body = "let values:[]u8=[1]; let p=&values; loop item in p {@println(item)}", .tag = .unsupported_borrow },
        .{ .body = "let mut p:&u8=&a; p=&b; p.* =1", .tag = .immutable_assignment },
        .{ .body = "let fixed:u8=0; let p:&mut u8=&fixed", .tag = .expression_type_mismatch },
        .{ .body = "let fixed:u8=0; let mut p=&a; if flag {p=&fixed}", .tag = .expression_type_mismatch },
        .{ .body = "let mut different:i8=0; let mut p=&a; if flag {p=&different}", .tag = .expression_type_mismatch },
        .{ .body = "let p=&a; @println(p)", .tag = .unsupported_borrow },
        .{ .body = "let p=&a; let q=&p", .tag = .unsupported_borrow },
        .{ .body = "let p=&a; let q=&p.*", .tag = .unsupported_borrow },
        .{ .body = "let p=&a; let q=(){@println(p.*)}", .tag = .unsupported_borrow },
        .{ .body = "let mut p=&a; p=&b; b=2; p.* =1", .tag = .borrow_conflict },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let consume:(v:u8)={{}}\nlet f:(flag:bool)={{let mut a:u8=0; let mut b:u8=0; {s}\n}}", .{case.body});
        defer std.testing.allocator.free(source);
        for (source) |*byte| if (byte.* == ';') {
            byte.* = '\n';
        };
        var module = try Module.init(std.testing.allocator, "explicit-local-references-errors.nov", source);
        defer module.deinit();
        errdefer std.debug.print("explicit reference case {s}: {any}\n{any}\n", .{ source, module.source.ast.errors, module.diagnostics.items });
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("{s}: {any}\n", .{ source, module.diagnostics.items });
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
    }
}

fn testReferenceParameters(allocator: std.mem.Allocator) !void {
    const source =
        \\let read:(p:&int)->int=p.*
        \\let pair:(p:&int,q:&int)->int=p.*+q.*
        \\let set:(p:&mut int,v:int)={p.* =v}
        \\let forward:(p:&mut int)={let n=read(p)
        \\set(p,n)}
        \\let recurse:(p:&mut int,n:int)={if n>0 {set(p,n)
        \\recurse(p,n-1)}}
        \\let indirect:(f:(&mut int,int)->void,p:&mut int)={f(p,3)}
        \\let query:(p:&int)->int={let n:int=p.*
        \\let only_types=()->int{let q:@TypeOf(p)=&n
        \\q.*}
        \\only_types()}
        \\let snapshot:(p:&int,n:int)->int=p.*+n
        \\let main:()={
        \\let mut a:int=1
        \\let mut b:int=2
        \\let mut p=&a
        \\set(p,4)
        \\forward(p)
        \\recurse(p,2)
        \\indirect(set,p)
        \\let closure=(q:&mut int){set(q,5)}
        \\closure(p)
        \\let f:(&int)->int=read
        \\@println(f(p),query(p),pair(p,p))
        \\let result=snapshot(p,{p=&b
        \\0})
        \\let mut values:[]mut int=[1,2]
        \\set(&values[0],result)
        \\@println(values[0],&b |> read)
        \\}
    ;
    var module = try Module.init(allocator, "reference-parameters.nov", source);
    defer module.deinit();
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    errdefer if (module.hasErrors()) std.debug.print("reference parameters: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(analysis.lowering_complete);
    try analysis.ir.verify();
    var parameters: usize = 0;
    var arguments: usize = 0;
    var snapshots: usize = 0;
    var ordered_snapshot_call = false;
    for (analysis.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions, 0..) |instruction, instruction_index| switch (instruction.op) {
            .call => |call| {
                const signature = analysis.ir.getType(body.instructions[@backingInt(call.callee)].ty).?.function;
                for (call.args, signature.params) |arg, param| {
                    if (analysis.ir.getType(param).? != .reference) continue;
                    const capability = body.instructions[@backingInt(arg)];
                    try std.testing.expect(capability.op == .reference_argument);
                    try std.testing.expectEqual(param, capability.op.reference_argument.ty);
                    try std.testing.expect(@backingInt(arg) < instruction_index);
                    for (body.instructions[@backingInt(arg) + 1 .. instruction_index]) |later| {
                        if (later.op == .reference_rebind) ordered_snapshot_call = true;
                    }
                }
            },
            .reference_parameter => |param| {
                parameters += 1;
                try std.testing.expect(analysis.ir.getType(instruction.ty).? == .void);
                try std.testing.expect(analysis.ir.getType(param.ty).? == .reference);
                try std.testing.expectEqual(analysis.ir.getType(function.ty).?.function.params[param.index], param.ty);
            },
            .reference_argument => |arg| {
                arguments += 1;
                try std.testing.expect(analysis.ir.getType(instruction.ty).? == .void);
                try std.testing.expect(analysis.ir.getType(arg.ty).? == .reference);
                const origin = body.instructions[@backingInt(arg.borrow)].op;
                try std.testing.expect(origin == .reference_load or origin == .reference_parameter or origin == .borrow_start);
                if (origin == .reference_load) snapshots += 1;
            },
            else => {},
        };
    }
    try std.testing.expect(parameters >= 7);
    try std.testing.expect(arguments >= 15);
    try std.testing.expect(snapshots >= 3);
    try std.testing.expect(ordered_snapshot_call);
}

test "reference parameters source capabilities snapshots forwarding and closures under OOM" {
    try testReferenceParameters(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceParameters, .{});
}

fn testMutableMethodReceivers(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "mutable-receivers.nov",
        \\let Counter=struct{value:int,let add:(self:&mut Counter,delta:int)={self.*.value+=delta}
        \\let get:(self:Counter)->int=self.value
        \\let echo:(self:&mut Counter,x:`T)->`T=x
        \\let read:(self:&Counter)->int=self.*.value
        \\}
        \\let E=enum{a,b,let flip:(self:&mut E)={self.* =.b}
        \\}
        \\let U=union{none,some:int,let set:(self:&mut U,n:int)={self.* =.some[n]}
        \\}
        \\let Holder=struct{c:Counter,}
        \\let Callable=struct{call:(int)->int,}
        \\let identity:(n:int)->int=n
        \\let forward:(p:&mut Counter)={p.*.add(3)}
        \\let main:()={let mut c=Counter.[value=0]
        \\c.add(2)
        \\let mut h=Holder.[c=Counter.[value=0]]
        \\h.c.add(1)
        \\Counter.add(&c,4)
        \\forward(&c)
        \\let exact:u8=c.echo(@as(u8,7))
        \\let query:@TypeOf(c.echo(@as(u8,8)))=exact
        \\let no_effect:@TypeOf(c.add({c.value=99
        \\1}))={}
        \\let fixed=Counter.[value=8]
        \\let readonly:int=fixed.read()
        \\let mut e=E.a
        \\e.flip()
        \\let mut u=U.none[]
        \\u.set(6)
        \\let callable=Callable.[call=identity]
        \\let field:int=callable.call(readonly)
        \\let mut items=[Counter.[value=1]]
        \\let mut index:int=0
        \\items[{index+=1
        \\0}].add({index=0
        \\5})
        \\let mut other=Counter.[value=10]
        \\let mut p=&c
        \\p.*.add({p=&other
        \\1})
        \\@println(c.get(),query,items[0].value,index)
        \\}
    );
    defer module.deinit();
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    errdefer if (module.hasErrors()) std.debug.print("mutable receiver: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(analysis.lowering_complete);
    try analysis.ir.verify();
    var arguments: usize = 0;
    for (analysis.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| {
            if (instruction.op != .call) continue;
            const call = instruction.op.call;
            const signature = analysis.ir.getType(body.instructions[@backingInt(call.callee)].ty).?.function;
            for (call.args, signature.params) |arg, param| {
                if (analysis.ir.getType(param).? != .reference) continue;
                const capability = body.instructions[@backingInt(arg)].op;
                try std.testing.expect(capability == .reference_argument);
                try std.testing.expectEqual(param, capability.reference_argument.ty);
                arguments += 1;
            }
        }
    }
    // The type-only echo call must not emit an argument or call.
    try std.testing.expectEqual(@as(usize, 11), arguments);
}

fn testAutomaticMethodDereference(allocator: std.mem.Allocator, explicit: bool) !void {
    const source = try std.mem.replaceOwned(u8, allocator,
        \\let C=struct{value:int,items:[]int,
        \\let add:(self:&mut C,n:int)={self.*.value+=n}
        \\let read:(self:&C)->int=self.*.value
        \\let take:(self:C,n:int)->int=self.items[0]+n
        \\let echo:(self:&mut C,x:`T)->`T=x
        \\let reflect:(self:&C,x:`T)->`T=x
        \\let map:(self:C,x:`T)->`T=x
        \\}
        \\let E=enum{a,b,let flip:(self:&mut E)={self.* =.b}
        \\let read:(self:E)->int=1
        \\}
        \\let U=union{none,some:int,let set:(self:&mut U)={self.* =.some[2]}
        \\let read:(self:&U)->int=2
        \\}
        \\let Callable=struct{callback:(int)->int,}
        \\let identity:(n:int)->int=n
        \\let forward:(p:&mut C,n:int)={RECEIVER.add(n)}
        \\let readonly:(p:&C)->int=RECEIVER.read()+RECEIVER.take(1)
        \\let generic:(p:&mut C,x:`T)->`T=RECEIVER.echo(x)
        \\let terminal:(p:&mut C)={RECEIVER.echo({return})}
        \\let terminal_readonly:(p:&C)={RECEIVER.reflect({return})}
        \\let terminal_value:(p:&C)={RECEIVER.map({return})}
        \\let main:()={let mut c=C.[value=0,items=[1]]
        \\let mut other=C.[value=10,items=[2]]
        \\let mut p=&c
        \\RECEIVER.add({p=&other
        \\1})
        \\let snapshot:int=RECEIVER.take({p.* =C.[value=9,items=[9]]
        \\p=&c
        \\2})
        \\let n:u8=generic(p,@as(u8,3))
        \\forward(p,4)
        \\let fixed=C.[value=5,items=[6]]
        \\let r=&fixed
        \\let read:int=r.read()
        \\let value:int=r.take(7)
        \\let reflected:u8=r.reflect(@as(u8,8))
        \\let mapped:u8=r.map(reflected)
        \\let mut e=E.a
        \\let pe=&e
        \\pe.flip()
        \\let ev:int=pe.read()
        \\let mut u=U.none[]
        \\let pu=&u
        \\pu.set()
        \\let uv:int=pu.read()
        \\let callable=Callable.[callback=identity]
        \\let pc=&callable
        \\let invoked:int=pc.*.callback(3)
        \\let callback=(){let query:@TypeOf(RECEIVER.echo(@as(u8,8)))=8
        \\let mutation:@TypeOf(RECEIVER.add(1))={}
        \\let copy:@TypeOf(RECEIVER.take(2))=2
        \\}
        \\@println(snapshot,read,value,readonly(&fixed))
        \\}
    , "RECEIVER", if (explicit) "p.*" else "p");
    defer allocator.free(source);
    var module = try Module.init(allocator, "automatic-method-dereference.nov", source);
    defer module.deinit();
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    errdefer if (module.hasErrors()) std.debug.print("automatic method dereference: {any} {any}\n", .{ module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(analysis.lowering_complete);
    try analysis.ir.verify();
    var snapshots: usize = 0;
    var closures: usize = 0;
    for (analysis.ir.functions.items) |function| {
        const body = function.body orelse continue;
        if (function.is_closure) {
            closures += 1;
            try std.testing.expectEqual(@as(usize, 0), function.captures.len);
            for (body.instructions) |instruction| switch (instruction.op) {
                .reference_load, .borrow_read, .borrow_reserve, .borrow_start, .reference_argument, .call, .array_clone, .capture_cell, .capture_value => return error.UnexpectedQueryEffect,
                else => {},
            };
        }
        for (body.instructions) |instruction| {
            if (instruction.op == .array_clone) return error.UnexpectedImplicitClone;
            if (instruction.op == .borrow_read and analysis.ir.getType(instruction.ty).? == .record) snapshots += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 1), closures);
    try std.testing.expect(snapshots >= 3);
}

test "automatic method dereference snapshots generic forwarding and queries under OOM" {
    inline for (.{ false, true }) |explicit| {
        try testAutomaticMethodDereference(std.testing.allocator, explicit);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAutomaticMethodDereference, .{explicit});
    }
}

test "automatic method dereference rejects readonly conflicts and escapes under OOM" {
    const prelude = "let C=struct{value:int,let add:(self:&mut C,n:int)={}\nlet read:(self:&C)->int=self.*.value\n}\n";
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = prelude ++ "let f:(p:&C)={p.add(1)}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let f:()={let c=C.[value=0]\nlet p=&c\np.add(1)}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let f:()={let c=C.[value=0]\nlet p=&c\nlet q:@TypeOf(p.add(1))={}\n}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let f:(p:&C)={let q:@TypeOf(p.add(1))={}\n}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let f:(p:&mut C)={p.add(p.*.value)}", .tag = .borrow_conflict },
        .{ .source = prelude ++ "let f:(p:&mut C)={p.add({p.*.value=2\n1})}", .tag = .borrow_conflict },
        .{ .source = "let C=struct{let add:(self:&mut C,n:`T)={}\n}\nlet f:(p:&C)={let q:@TypeOf(p.add(1))={}\n}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let f:(p:&C)={p.value=1}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let f:(p:&mut C)->()->int=()->int{p.read()}", .tag = .unsupported_borrow },

        .{ .source = "let C=struct{value:int,let add:(self:&mut int)={}\n}\nlet f:(p:&mut C)={p.add()}", .tag = .invalid_method_receiver },
    }) |case| {
        errdefer std.debug.print("automatic method rejection: {s}\n", .{case.source});
        try testReferenceParameterError(std.testing.allocator, case.source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceParameterError, .{ case.source, case.tag });
    }
}

test "mutable method receivers exact capabilities snapshots and queries under OOM" {
    try testMutableMethodReceivers(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testMutableMethodReceivers, .{});
}

fn testTerminalMutableReceiver(allocator: std.mem.Allocator, signature: []const u8, index: []const u8, prefix: []const u8, suffix: []const u8, generic: bool, explicit: bool) !void {
    const invocation = if (explicit)
        try std.fmt.allocPrint(allocator, "C.add(&cs[{{{s}}}],unknown)", .{index})
    else
        try std.fmt.allocPrint(allocator, "cs[{{{s}}}].add(unknown)", .{index});
    defer allocator.free(invocation);
    const source = try std.fmt.allocPrint(
        allocator,
        "let C=struct{{value:int,let add:(self:&mut C,n:{s})={{self.*.value+=1}}\n}}\nlet f:{s}={{let mut cs=[C.[value=0]]\n{s}{s}{s}\n}}",
        .{ if (generic) "`T" else "int", signature, prefix, invocation, suffix },
    );
    defer allocator.free(source);
    var module = try Module.init(allocator, "terminal-mutable-receiver.nov", source);
    defer module.deinit();
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    errdefer if (module.hasErrors()) std.debug.print("terminal receiver: {s}\n{any} {any}\n", .{ source, module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(analysis.lowering_complete);
    try analysis.ir.verify();
    var reservations: usize = 0;
    for (analysis.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .borrow_reserve => reservations += 1,
            .borrow_start, .reference_argument, .call => return error.UnexpectedTerminalReceiverEffect,
            else => {},
        };
    }
    try std.testing.expectEqual(@as(usize, 1), reservations);
}

test "mutable method receivers terminal indexes match explicit calls under OOM" {
    for ([_]struct { signature: []const u8 = "()", index: []const u8, prefix: []const u8 = "", suffix: []const u8 = "" }{
        .{ .index = "return" },
        .{ .signature = "()->int", .index = "return 7" },
        .{ .index = "break", .prefix = "loop {\n", .suffix = "\n}" },
        .{ .index = "continue", .prefix = "loop true {\n", .suffix = "\n}" },
        .{ .index = "@panic(\"index\")" },
    }) |case| {
        inline for (.{ false, true }) |generic| {
            inline for (.{ false, true }) |explicit| {
                try testTerminalMutableReceiver(std.testing.allocator, case.signature, case.index, case.prefix, case.suffix, generic, explicit);
                try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTerminalMutableReceiver, .{ case.signature, case.index, case.prefix, case.suffix, generic, explicit });
            }
        }
    }
}

fn testTerminalReceiverQuery(allocator: std.mem.Allocator, generic: bool, explicit: bool) !void {
    const invocation = if (explicit)
        "C.add(&cs[{@panic(\"query only\")\n0}],1)"
    else
        "cs[{@panic(\"query only\")\n0}].add(1)";
    const source = try std.fmt.allocPrint(
        allocator,
        "let C=struct{{value:int,let add:(self:&mut C,n:{s})={{self.*.value+=1}}\n}}\nlet f:()={{let q:@TypeOf({{let mut cs=[C.[value=0]]\n{s}}})={{}}\n}}",
        .{ if (generic) "`T" else "int", invocation },
    );
    defer allocator.free(source);
    var module = try Module.init(allocator, "terminal-receiver-query.nov", source);
    defer module.deinit();
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    errdefer if (module.hasErrors()) std.debug.print("terminal receiver query: {s}\n{any} {any}\n", .{ source, module.source.ast.errors, module.diagnostics.items });
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(analysis.lowering_complete);
    try analysis.ir.verify();
    for (analysis.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| switch (instruction.op) {
            .borrow_reserve, .borrow_start, .reference_argument, .call, .panic => return error.UnexpectedQueryEffect,
            else => {},
        };
    }
}

test "mutable method receivers TypeOf terminal index validation stays effect free under OOM" {
    inline for (.{ false, true }) |generic| {
        inline for (.{ false, true }) |explicit| {
            try testTerminalReceiverQuery(std.testing.allocator, generic, explicit);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testTerminalReceiverQuery, .{ generic, explicit });
        }
    }
    try testReferenceParameterError(
        std.testing.allocator,
        "let C=struct{value:int,let add:(self:&mut C,n:int)={self.*.value+=n}\n}\nlet f:()={let q:@TypeOf({let cs=[C.[value=0]]\ncs[{@panic(\"query only\")\n0}].add(1)})={}\n}",
        .immutable_assignment,
    );
    try testReferenceParameterError(
        std.testing.allocator,
        "let C=struct{value:int,let add:(self:&mut C,n:int)={self.*.value+=n}\n}\nlet f:()={let q:@TypeOf({let mut cs=[C.[value=0]]\ncs[{@panic(123)\n0}].add(1)})={}\n}",
        .literal_type_mismatch,
    );
}

test "mutable method receivers reject unsafe places and argument effects under OOM" {
    const prelude = "let C=struct{value:int,let add:(self:&mut C,n:int)={self.*.value+=n}\n}\n";
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = prelude ++ "let f:()={let c=C.[value=0]\nc.add(1)}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let f:()={C.[value=0].add(1)}", .tag = .unsupported_borrow },
        .{ .source = prelude ++ "let f:(p:&C)={p.*.add(1)}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let f:()={let mut c=C.[value=0]\nc.add(c.value)}", .tag = .borrow_conflict },
        .{ .source = prelude ++ "let f:()={let mut c=C.[value=0]\nc.add({c.value=4\n1})}", .tag = .borrow_conflict },
        .{ .source = prelude ++ "let f:(p:&mut C)={p.*.add(p.*.value)}", .tag = .borrow_conflict },
        .{ .source = prelude ++ "let f:(p:&mut C)={p.*.add({p.*.value=4\n1})}", .tag = .borrow_conflict },
        .{ .source = prelude ++ "let f:()={let mut cs=[C.[value=0]]\ncs[0].add({cs=[C.[value=2]]\n1})}", .tag = .borrow_conflict },
        .{ .source = prelude ++ "let f:()={let mut c=C.[value=0]\nlet run=()->int{c.value=3\n1}\nc.add(run())}", .tag = .borrow_conflict },
        .{ .source = prelude ++ "let f:()={let c=C.[value=0]\nlet q:@TypeOf(c.add(1))={}\n}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let f:()={let q:@TypeOf(C.[value=0].add(1))={}\n}", .tag = .unsupported_borrow },
        .{ .source = "let C=struct{value:int,let add:(self:&mut C,n:`T)={}\n}\nlet f:()={let c=C.[value=0]\nlet q:@TypeOf(c.add(1))={}\n}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let Holder=struct{c:C,}\nlet f:()={let h=Holder.[c=C.[value=0]]\nh.c.add(1)}", .tag = .immutable_assignment },
        .{ .source = prelude ++ "let mut c=C.[value=0]\nlet f:()={c.add(1)}", .tag = .unsupported_borrow },
        .{ .source = "let C=struct{value:int,let add:(self:&mut int)={}\n}\nlet f:()={let mut c=C.[value=0]\nc.add()}", .tag = .invalid_method_receiver },
    }) |case| {
        errdefer std.debug.print("mutable receiver rejection: {s}\n", .{case.source});
        try testReferenceParameterError(std.testing.allocator, case.source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceParameterError, .{ case.source, case.tag });
    }
}

fn testReferenceParameterError(allocator: std.mem.Allocator, source: []const u8, tag: Module.Diagnostic.Tag) !void {
    var module = try Module.init(allocator, "reference-parameter-errors.nov", source);
    defer module.deinit();
    if (module.source.ast.errors.len != 0) std.debug.print("reference parameter parse: {s}\n", .{source});
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    if (!module.hasErrors()) std.debug.print("reference parameter unexpectedly accepted: {s}\n", .{source});
    try std.testing.expect(module.hasErrors());
    try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
}

test "reference parameters reject aliasing replacement qualifiers and escapes under OOM" {
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = "let f:(p:&mut int)={p=&p}\n", .tag = .immutable_assignment },
        .{ .source = "let f:(p:&int)={p.* =1}\n", .tag = .immutable_assignment },
        .{ .source = "let f:(p:&int)={let q=p\n}\n", .tag = .unsupported_borrow },
        .{ .source = "let f:(p:&int)={let q=&p\n}\n", .tag = .unsupported_borrow },
        .{ .source = "let f:(p:&int)->int=p\n", .tag = .unsupported_borrow },
        .{ .source = "let f:(p:&int)={@println(p)}\n", .tag = .unsupported_borrow },
        .{ .source = "let f:(p:&int)->()->int=()->int{p.*}\n", .tag = .unsupported_borrow },
        .{ .source = "let f:(p:&int)={let xs=[p]\n}\n", .tag = .unsupported_borrow },
        .{ .source = "let set:(p:&mut int)={}\nlet f:(p:&int)={set(p)}", .tag = .expression_type_mismatch },
        .{ .source = "let set:(p:&mut int)={}\nlet f:()={let n:int=0\nset(&n)}", .tag = .expression_type_mismatch },
        .{ .source = "let set:(p:&mut int)={}\nlet f:()={let mut ns:[]int=[0]\nset(&ns[0])}", .tag = .expression_type_mismatch },
        .{ .source = "let use:(p:&mut int,q:&int)={p.* =q.*}\nlet f:()={let mut n:int=0\nlet p=&n\nuse(p,p)}", .tag = .borrow_conflict },
        .{ .source = "let use:(p:&int,n:int)={}\nlet f:()={let mut n:int=0\nlet p=&n\nuse(p,{n=2\n0})}", .tag = .borrow_conflict },
        .{ .source = "let use:(p:&int,n:int)={@println(p.*)}\nlet f:()={let ns:[]mut int=[0]\nuse(&ns[0],{ns[0]=2\n0})}", .tag = .borrow_conflict },
    }) |case| {
        try testReferenceParameterError(std.testing.allocator, case.source, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testReferenceParameterError, .{ case.source, case.tag });
    }
}

test "escaping borrowed closures stay unsupported until lifetime contracts exist" {
    for ([_][]const u8{
        "let make:(items:&[int])->()->uint=()->uint{@len(items)}",
        "let make:(items:&[]int)->()->uint=()->uint{@len(items.*)}",
        "let make:(value:&int)->()->int=()->int{value.*}",
        "let make:()->()->uint={let items=[1]\nlet view=items[..]\n()->uint{@len(view)}}",
        "let make:(items:&[int])->()->uint={let read=()->uint{@len(items)}\n()->uint{read()}}",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "escaping-borrowed-closure.nov", source);
        defer module.deinit();
        var analysis = try Lowering.lower(&module);
        defer analysis.deinit();
        try std.testing.expect(!analysis.lowering_complete and module.hasErrors());
        try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_borrow, module.diagnostics.items[0].tag);
        try std.testing.expect(module.diagnostics.items[0].related != null);
    }
    // Explicit detachment outside the closure produces an ordinary owned capture.
    var module = try Module.init(std.testing.allocator, "owned-closure.nov", "let make:(items:&[int])->()->uint={let owned=@clone(items)\n()->uint{@len(owned)}}");
    defer module.deinit();
    var analysis = try Lowering.lower(&module);
    defer analysis.deinit();
    try std.testing.expect(analysis.lowering_complete and !module.hasErrors());
}

fn testZipBody(allocator: std.mem.Allocator, body: []const u8, diagnostic: ?Module.Diagnostic.Tag) !void {
    const source = try std.fmt.allocPrint(allocator, "let f:()={{\n{s}\n}}", .{body});
    defer allocator.free(source);
    var module = try Module.init(allocator, "zip.nov", source);
    defer module.deinit();
    errdefer if (module.hasErrors()) {
        std.debug.print("zip fixture: {s}\n{any}\n", .{ body, module.diagnostics.items });
    };
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    var result = try Lowering.lower(&module);
    defer result.deinit();
    if (diagnostic) |tag| {
        std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len) catch |err| {
            std.debug.print("zip rejection fixture: {s}\n{any}\n", .{ body, module.diagnostics.items });
            return err;
        };
        try std.testing.expectEqual(tag, module.diagnostics.items[0].tag);
        try std.testing.expect(!result.lowering_complete);
    } else {
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
    }
}

test "zip iteration mixed bounded sources open indices and independent Unicode cursors" {
    for ([_][]const u8{
        "loop v,i in [1,2],0.. {@println(v,i)}",
        "loop i,v in -2..,[true,false] {@println(i,v)}",
        "loop a,b,c,d in [true,false],\"é😀\",0..2,4..=5 {@println(a,b,c,d)}",
        "loop a,b,i in \"éa\",\"a😀\",0.. {if i==0 {continue}\n@println(a,b,i)} else {}",
        "loop a,b in 0..=1,10..=11 {@println(a,b)}",
        "loop a,b in 0..0,\"\" {} else {}",
        "loop a,b in [1],[2,3] {break}",
        "loop a,i in [1],18446744073709551615.. {continue}",
        "loop a,i in [1],@as(i8,127).. {continue}",
        "loop i,a in @as(i8,127)..,[1] {continue}",
        "loop a,b in @as(u8,255)..=255,@as(i8,127)..=127 {continue}",
        "let mut a=[1]\nlet mut b=[2]\nloop &x,&y,i in a,b,0.. {x.* +=y.*\ny.* +=1\n@println(i)}\na+=[3]\nb+=[4]",
        "let a=[1]\nloop x,y in a,a {@println(x,y)}",
        "let s=loop x,y in [1],[2] {break y} else {0}\n@println(s)",
        "let sink:(value:int)={}\nsink(loop a,b in [true],[1] {break b} else {0})",
        "let s=loop x,y in [1],[2] {break y} else {@as(int,0)}\n@println(s)",
        "let mut a=[1]\nlet copy=@clone(a)\nloop x,y in copy,{a[0]=2\na} {@println(x,y)}",
        "let mut a:[]mut int=[1]\nlet mutate=()->[]int{a[0]=2\na}\nloop x,y in a,mutate() {}",
        "let mut s=\"é\"\nloop x,y in s,{s=\"😀\"\ns} {@println(x,y)}",
    }) |body| try testZipBody(std.testing.allocator, body, null);
}

test "zip iteration rejects unbounded only sources alias loans source effects and binding leaks" {
    const Case = struct { body: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .body = "loop x in 0.. {}", .tag = .unsupported_iteration },
        .{ .body = "loop x,y in 0..,1.. {}", .tag = .unsupported_iteration },

        .{ .body = "loop x,y in [1],x.. {}", .tag = .unknown_name },
        .{ .body = "loop x,y in [1],[2] {} else {@println(y)}", .tag = .unknown_name },
        .{ .body = "loop x,y in [1],[2] {}\n@println(y)", .tag = .unknown_name },
        .{ .body = "loop x,x in [1],[2] {}", .tag = .duplicate_name },
        .{ .body = "loop x,&y in [1],[2] {}", .tag = .unsupported_iteration },
        .{ .body = "let mut a=[1]\nloop &x,&y in a,a {}", .tag = .borrow_conflict },
        .{ .body = "let mut a=[1]\nloop x,&y in a,a {}", .tag = .borrow_conflict },
        .{ .body = "let mut a=[1]\nloop &x,y in a,a {}", .tag = .borrow_conflict },
        .{ .body = "let mut a=[1]\nloop x,y in a,{a[0]=2\n[3]} {}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]mut int=[1]\nlet mutate=()->[]int{a[0]=2\na}\nloop x,y in a,[3] {let changed=mutate()\n}", .tag = .borrow_conflict },
        .{ .body = "let mut a=[1]\nlet mut b=[2]\nloop &x,&y in a,b {b=[3]}", .tag = .borrow_conflict },
        .{ .body = "loop a,i in [1],true.. {}", .tag = .literal_needs_type },
    }) |case| try testZipBody(std.testing.allocator, case.body, case.tag);
}

test "zip iteration asserts cardinalities before the body and open overflow only in continuation" {
    var module = try Module.init(std.testing.allocator, "zip-order.nov", "let f:()={loop a,b,c,i in [1],\"é\",0..1,@as(i8,127).. {continue}}");
    defer module.deinit();
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    var comparisons: usize = 0;
    var overflow_guards: usize = 0;
    for (result.ir.functions.items) |function| {
        const body = function.body orelse continue;
        for (body.instructions) |instruction| {
            if (instruction.op != .loop) continue;
            const loop = instruction.op.loop;
            for (body.instructions, 0..) |operation, i| {
                if (operation.op == .iteration_equal_length) {
                    comparisons += 1;
                    try std.testing.expect(i < loop.condition_start);
                }
                if (operation.op != .assertion) continue;
                const message = operation.op.assertion.message.?;
                const constant = body.instructions[@backingInt(message)].op.constant;
                const text = result.ir.getConstant(constant).?.value.string;
                if (std.mem.eql(u8, text, "zip iteration length mismatch")) {
                    try std.testing.expect(i < loop.condition_start);
                } else {
                    try std.testing.expectEqualStrings("open range iteration overflow", text);
                    try std.testing.expect(i >= loop.continuation_start.?);
                    overflow_guards += 1;
                }
            }
        }
    }
    try std.testing.expectEqual(@as(usize, 2), comparisons);
    try std.testing.expectEqual(@as(usize, 1), overflow_guards);
}

test "zip iteration source reservations probes and lowering clean up under OOM" {
    for ([_][]const u8{
        "let mut a=[1]\nlet mut b=[2]\nloop &x,&y,r,i in a,b,\"é\",0.. {x.* +=y.*\n@println(r,i)} else {}",
        "loop ch,n,row in \"é😀\",@as(uint,4)..6,[[1],[2]] {@println(ch,n,row)}",
        "let n=loop a,b,i in [1],[2],-1.. {break b} else {0}",
        "let sink:(value:int)={}\nsink(loop a,b in [true],[1] {break b} else {0})",
    }) |body| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testZipBody, .{ body, @as(?Module.Diagnostic.Tag, null) });
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testZipBody, .{ "let mut a=[1]\nloop &x,&y in a,a {}", @as(?Module.Diagnostic.Tag, .borrow_conflict) });
}

test "iteration continuation bindings controls loans and generic inference" {
    for ([_][]const u8{
        "let mut n=0\nloop x in [1,2] : n+=x {continue}",
        "loop x in \"é😀\" : @println(x) {}",
        "loop x in @as(u8,255)..=255 : @println(x) {continue}",
        "loop x,i in [1],@as(i8,127).. : @println(x,i) {continue}",
        "loop x,y in \"é\",\"😀\" : {if x==y {continue}\n@println(x,y)} {}",
        "let mut a=[1]\nloop &x in a : x.* +=1 {x.* +=1}\na+=[2]",
        "let mut a=[1]\nlet mut b=[2]\nloop &x,&y,i in a,b,0.. : {x.* += y.*\n@println(i)} {continue}",
        "let n=loop x in [1] : {break x} {} else {0}\n@println(n)",
        "let n=loop x,y in [1],[2] : {break y} {continue} else {0}\n@println(n)",
        "loop x in [1] : {continue} {}",
        "loop x in [1] : {return} {}",
        "loop x in [1] : {let p=&x\n@println(p.*)} {let p=&x\n@println(p.*)}",
        "let generic:(a:`T)->`T={let mut n=a\nloop x in [1] : n+=x {}\nn}\nlet output:int=generic(0)",
        "let generic:(a:`T)->`T=loop x in [a] : {break x} {} else {a}\nlet n:int=generic(0)",
        "let value:@TypeOf(loop x in [1] : @println(x) {})={}",
    }) |body| try testZipBody(std.testing.allocator, body, null);
}

const iteration_continuation_runtime =
    \\let O:(T:type)->type=union{some:T,none,}
    \\let stop:()->O(int)=.none[]
    \\let propagate:()->O(int)={loop x,i in [1,2],@as(i8,127).. : {let ignored=stop().!
    \\    } {} else {return .some[2]}}
    \\let terminal:()->int={loop x,i in [1,2],@as(i8,127).. : {return x} {} else {return 2}}
    \\let main:()={let mut seen=0
    \\    let mut count=0
    \\    loop x in [1,2,3] : {seen+=x
    \\        count+=1
    \\        continue} {continue}
    \\    @assert(seen==6 and count==3)
    \\    loop x in @as(u8,255)..=255 : {count+=1
    \\        @assert(x==255)} {continue}
    \\    loop x,i in [1],@as(i8,127).. : {@assert(x==1 and i==127)
    \\        count+=1} {continue}
    \\    loop x in 0..0 : {count+=100} {}
    \\    loop x in [1] : {count+=100} {break}
    \\    @assert(count==5)
    \\    loop x,i in [1,2],@as(i8,127).. : {@assert(x==1 and i==127)
    \\        break} {} else {@panic("break exhausted")}
    \\    loop i,x in @as(i8,127)..,[1] : {count+=1} {} else {count+=1}
    \\    @assert(count==7)
    \\    let mut calls=0
    \\    let source=()->[]int{calls+=1
    \\        [1,2]}
    \\    loop x in source() : {seen+=x} {}
    \\    @assert(calls==1 and seen==9)
    \\    let mut text=""
    \\    loop r in "é😀" : {text+="{r}"} {continue}
    \\    @assert(text=="é😀")
    \\    let mut items=[1,2]
    \\    loop &x in items : {x.* +=1} {x.* +=1
    \\        continue}
    \\    @assert(items[0]==3 and items[1]==4)
    \\    let value=loop x in [7] : {break x} {} else {0}
    \\    @assert(value==7 and terminal()==1)
    \\    let result=propagate()
    \\    match result {.some=>{@panic("unexpected success")}
    \\        .none=>{}}
    \\    let query:@TypeOf(loop &x in items : {x.* +=1} {})={}
    \\    @assert(items[0]==3)
    \\}
;

test "iteration continuation runtime fixture verifies terminal flow and generated C" {
    var module = try Module.init(std.testing.allocator, "iteration-continuation.nov", iteration_continuation_runtime);
    defer module.deinit();
    errdefer std.debug.print("continuation runtime diagnostics: {any}\n", .{module.diagnostics.items});
    var result = try Lowering.lower(&module);
    defer result.deinit();
    try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(result.lowering_complete);
    try result.ir.verify();
    const c = try @import("CEmitter.zig").emitProgram(std.testing.allocator, &result.ir, null);
    defer std.testing.allocator.free(c);
}

test "iteration continuation open overflow is checked only in the next condition" {
    for ([_][]const u8{ "@println(i)", "{@println(i)\ncontinue}", "{break}", "{return}" }) |continuation| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let f:()={{loop x,i in [1,2],@as(i8,127).. : {s} {{}}}}", .{continuation});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "pending-overflow.nov", source);
        defer module.deinit();
        var result = try Lowering.lower(&module);
        defer result.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(result.lowering_complete);
        try result.ir.verify();
        var guards: usize = 0;
        for (result.ir.functions.items) |function| {
            const body = function.body orelse continue;
            for (body.instructions, 0..) |instruction, i| {
                if (instruction.op != .loop) continue;
                const loop = instruction.op.loop;
                for (body.instructions[loop.condition_start..i], loop.condition_start..) |operation, index| {
                    if (operation.op != .assertion) continue;
                    try std.testing.expect(index < loop.body_start);
                    guards += 1;
                }
            }
        }
        try std.testing.expectEqual(@as(usize, 1), guards);
    }
}

test "iteration continuation rejects nonunit body locals and owner effects" {
    for ([_]struct { body: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .body = "loop x in [1] : {x} {}", .tag = .expression_type_mismatch },
        .{ .body = "loop x in [1] : @println(y) {let y=2\n}", .tag = .unknown_name },
        .{ .body = "let mut a=[1]\nloop x in a : a+=[2] {}", .tag = .borrow_conflict },
        .{ .body = "let mut a=[1]\nloop &x in a : {a[0]=2} {}", .tag = .borrow_conflict },
        .{ .body = "let mut a:[]mut int=[1]\nlet mutate=(){a[0]=2}\nloop x in a : mutate() {}", .tag = .borrow_conflict },
    }) |case| try testZipBody(std.testing.allocator, case.body, case.tag);
}

test "iteration continuation allocation failures restore scopes and loans" {
    for ([_][]const u8{
        "let mut a=[1]\nloop &x in a : x.* +=1 {continue}",
        "let mut a=[1]\nloop &x,r,i in a,\"é\",0.. : {x.* +=1\n@println(r,i)} {continue}",
        "loop x,i in [1,2],@as(i8,127).. : {break} {}",
        "loop x,i in [1,2],@as(i8,127).. : {@println(i)\ncontinue} {}",
        "loop x,i in [1],@as(i8,127).. : {} {} else {}",
        "let n=loop x,y in [1],[2] : {break y} {} else {0}\n@println(n)",
        "let generic:(a:`T)->`T=loop x in [a] : {break x} {} else {a}\nlet n:int=generic(0)",
        "let value:@TypeOf(loop x in [1] : @println(x) {})={}",
    }) |body| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testZipBody, .{ body, @as(?Module.Diagnostic.Tag, null) });
}

test "general borrowing reserves record owners through terminal field assignment RHS" {
    for ([_][]const u8{ "n", "inner.n" }) |field| {
        for ([_][]const u8{ "=", "+=" }) |outer_op| {
            for ([_][]const u8{ "=", "+=" }) |inner_op| {
                for ([_][]const u8{ "return .none[]", "break", "continue", "@panic(\"stop\")", "stop().!" }) |exit| {
                    for ([_]bool{ true, false }) |conflicts| {
                        const owner = if (conflicts) "x" else "independent";
                        const source = try std.fmt.allocPrint(std.testing.allocator, "let I=struct{{n:int=0,}}\nlet R=struct{{n:int=0,inner:I,}}\nlet O:(T:type)->type=union{{some:T,none,}}\nlet stop:()->O(int)=.none[]\nlet f:(flag:bool)->O(int)={{let mut x=R.[inner=I.[]]\nlet mut independent=R.[inner=I.[]]\nlet r=&x\nloop {{if flag {{r.*.{s}{s}{{{s}.{s}{s}2\n{s}}}}} else {{break}}}}\n.some[0]}}", .{ field, outer_op, owner, field, inner_op, exit });
                        defer std.testing.allocator.free(source);
                        var module = try Module.init(std.testing.allocator, "terminal-field-reservation.nov", source);
                        defer module.deinit();
                        errdefer std.debug.print("{s}: {any}\n", .{ source, module.diagnostics.items });
                        var result = try Lowering.lower(&module);
                        defer result.deinit();
                        if (conflicts) {
                            try std.testing.expect(module.hasErrors());
                            const diagnostic = module.diagnostics.items[0];
                            try std.testing.expectEqual(Module.Diagnostic.Tag.borrow_conflict, diagnostic.tag);
                            try std.testing.expectEqualStrings("x", module.sourceSlice(diagnostic.span).?);
                            try std.testing.expectEqualStrings("&x", module.sourceSlice(diagnostic.related.?).?);
                        } else {
                            try std.testing.expect(!module.hasErrors());
                            try std.testing.expect(result.lowering_complete);
                            try result.ir.verify();
                        }
                    }
                }
            }
        }
    }
}

test "len builtin terminal operands emit no length operation" {
    for ([_][]const u8{
        "let f:()->bool=@len(@panic(\"stop\"))",
        "let f:()->str=@len({return \"done\"})",
        "let f:()->uint=@len(loop {})",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "terminal-len.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
        for (sema.ir.functions.items) |function| if (function.body) |body| for (body.instructions) |instruction| {
            try std.testing.expect(instruction.op != .array_len);
        };
    }
}

test "len builtin TypeOf executes no calls captures loans or allocating operands" {
    var module = try Module.init(std.testing.allocator, "len-typeof.nov",
        \\let effect:()->[]int=[1]
        \\let main:()={let mut a:[]int=[1]
        \\let inspect=(){let n:@TypeOf(@len(effect()))=0
        \\let m:@TypeOf(@len({let p=&a
        \\p.*}))=0
        \\let k:@TypeOf(@len([1,2,3]))=0
        \\let wrapped:@TypeOf(@len(if true {@as([]int,{effect()})} else {a}))=0
        \\}
        \\let p=&a
        \\inspect()
        \\@println(p.*)}
    );
    defer module.deinit();
    errdefer std.debug.print("len TypeOf: {any} AST {any}\n", .{ module.diagnostics.items, module.source.ast.errors });
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var calls: usize = 0;
    for (sema.ir.functions.items) |function| {
        try std.testing.expectEqual(@as(usize, 0), function.captures.len);
        if (function.body) |body| for (body.instructions) |instruction| {
            try std.testing.expect(instruction.op != .array_len);
            if (instruction.op == .call) calls += 1;
        };
    }
    try std.testing.expectEqual(@as(usize, 1), calls);
}

fn testLenTransparentProjections(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "len-transparent.nov",
        \\let block:(a:[][]int)->uint=@len({a})
        \\let ascribed:(a:[][]int)->uint=@len(@as([][]int,a))
        \\let selected:(a:[][]int,b:bool)->uint=@len(if b {a} else {a})
        \\let nested:(a:[][]int,b:bool)->uint=@len({@as([][]int,if b {{a}} else {{a}})})
        \\let indexed:(a:[][]int,b:bool)->uint=@len(@as([][]int,if b {{a}} else {{a}})[0])
        \\let R=struct{items:[][]int,}
        \\let field:(r:R)->uint=@len(@as(R,{r}).items[0])
    );
    defer module.deinit();
    errdefer if (module.source.ast.errors.len != 0) std.debug.print("len transparent parse: {any}\n", .{module.source.ast.errors});
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer if (module.hasErrors()) std.debug.print("len transparent: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var lengths: usize = 0;
    for (sema.ir.functions.items) |function| if (function.body) |body| for (body.instructions) |instruction| {
        try std.testing.expect(instruction.op != .array_clone);
        if (instruction.op == .array_len) lengths += 1;
    };
    try std.testing.expectEqual(@as(usize, 6), lengths);
}

test "len builtin transparent readonly tails avoid recursive copies under OOM" {
    try testLenTransparentProjections(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testLenTransparentProjections, .{});
}

test "len builtin readonly tails preserve earlier snapshots and preindex descriptors" {
    var module = try Module.init(std.testing.allocator, "len-snapshots.nov",
        \\let snapshot:(input:[]mut []int)->uint={let mut a=input
        \\@len({let saved=a
        \\a[0]=[9,10]
        \\saved})}
        \\let earlier:(a:[][]int)->uint=@len({@println(a)
        \\a})
        \\let effect:(input:[]mut []int)->uint={let mut a=input
        \\@len(@as([]mut []int,{a})[{a[0]=[9,10]
        \\0}])}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer std.debug.print("len snapshots: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    for (sema.ir.functions.items) |function| {
        const body = function.body orelse continue;
        var copies: usize = 0;
        var mutation: ?usize = null;
        for (body.instructions, 0..) |instruction, i| switch (instruction.op) {
            .array_clone => {
                copies += 1;
            },
            .array_set => mutation = i,
            .array_len => |operand| if (std.mem.eql(u8, function.name, "snapshot")) {
                const load = body.instructions[@backingInt(operand)].op.local_load;
                const stored = body.instructions[@backingInt(load)].op.local_slot;
                try std.testing.expect(body.instructions[@backingInt(stored)].op != .array_clone);
                try std.testing.expect(@backingInt(stored) < mutation.? and mutation.? < i);
            },
            .array_index => |access| {
                try std.testing.expect(std.mem.eql(u8, function.name, "effect"));
                try std.testing.expect(body.instructions[@backingInt(access.array)].op != .array_clone);
                try std.testing.expect(@backingInt(access.array) < mutation.? and mutation.? < i);
            },
            else => {},
        };
        try std.testing.expectEqual(@as(usize, 0), copies);
    }
}

test "len builtin projects inert reads and snapshots effectful indexes once" {
    var module = try Module.init(std.testing.allocator, "len-projection.nov",
        \\let inert:(a:[][]int)->uint=@len(a[0])
        \\let effect:(a:[][]int)->uint=@len(a[{@println("index")
        \\0}])
        \\let text:()->str="é\0😀"
        \\let called:()->uint=@len({@as(str,{text()})})
        \\let R=struct{len:uint,}
        \\let field:(r:R)->uint={let mut v=r
        \\v.len=2
        \\v.len}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer std.debug.print("len: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var lengths: usize = 0;
    var copies: usize = 0;
    var calls: usize = 0;
    var prints: usize = 0;
    for (sema.ir.functions.items) |function| if (function.body) |body| for (body.instructions) |instruction| {
        switch (instruction.op) {
            .array_len => {
                lengths += 1;
                try std.testing.expectEqual(Ir.native_pointer_bits, sema.ir.getType(instruction.ty).?.integer.bits);
                try std.testing.expect(sema.ir.getType(instruction.ty).?.integer.signedness == .unsigned);
            },
            .array_clone => copies += 1,
            .call => calls += 1,
            .print => prints += 1,
            else => {},
        }
    };
    try std.testing.expectEqual(@as(usize, 3), lengths);
    try std.testing.expectEqual(@as(usize, 0), copies);
    try std.testing.expectEqual(@as(usize, 1), calls);
    try std.testing.expectEqual(@as(usize, 1), prints);
}

fn expectRangeLengthUint(ir: *const Ir, id: Ir.TypeId) !void {
    const ty = ir.getType(id).?;
    try std.testing.expect(ty == .integer);
    try std.testing.expectEqual(.unsigned, ty.integer.signedness);
    try std.testing.expectEqual(Ir.native_pointer_bits, ty.integer.bits);
}

fn testRangeLengthValues(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "range-len-values.nov",
        \\let R=@TypeOf(0..1)
        \\let saved=2..=5
        \\let returned:()->R=1..4
        \\let length:(x:`T)->`U=@len(x)
        \\let forward:(x:`T)->uint=length(x)
        \\let main:()={let r=returned()
        \\let f=(x:R){@len(x)}
        \\let n:uint=length(r)
        \\let m:uint=f(saved)
        \\let ranges=[r,saved]
        \\let p=&r
        \\let dereferenced=@len(p.*)
        \\@println(n,m,forward(saved),@len(ranges[0]),@len({r}),@len(if true {r} else {saved}),dereferenced)}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer if (module.hasErrors()) std.debug.print("range len values: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var lengths: usize = 0;
    for (sema.ir.functions.items) |function| if (function.body) |body| for (body.instructions) |instruction| {
        if (instruction.op != .array_len) continue;
        lengths += 1;
        try expectRangeLengthUint(&sema.ir, instruction.ty);
        try std.testing.expect(sema.ir.getType(body.instructions[@backingInt(instruction.op.array_len)].ty).? == .range);
    };
    try std.testing.expect(lengths >= 5);
}

test "range len frontend generic stored and returned values under OOM" {
    @setEvalBranchQuota(400000);
    try testRangeLengthValues(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testRangeLengthValues, .{});
}

fn testRangeLengthImports(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/range-len/main.nov",
        \\let lib=@import("lib.nov")
        \\let count:uint=@len(lib.saved)
        \\let main:()={let n:uint=lib.length(lib.returned())
        \\@println(n,@len(lib.saved),count)}
    );
    const library = try comp.addSource("/range-len/lib.nov",
        \\@[public]
        \\let saved=@as(i8,-3)..=2
        \\@[public]
        \\let returned:()->@TypeOf(saved)=saved
        \\@[public]
        \\let length:(x:`T)->uint=@len(x)
    );
    const module = comp.getModule(root).?;
    const local = module.lookup("lib").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = library, .named = false, .span = module.getDeclaration(local).?.name_span });
    var sema = try Lowering.lowerCompilation(&comp);
    defer sema.deinit();
    errdefer if (comp.hasErrors()) for (comp.modules.items) |failed| std.debug.print("range len imports: {any}\n", .{failed.diagnostics.items});
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    for (sema.ir.globals.items) |global| {
        if (!std.mem.eql(u8, global.name, "count")) continue;
        const body = sema.ir.getFunction(global.initializer).?.body.?;
        const result = body.instructions[@backingInt(body.result)];
        try std.testing.expectEqual(@as(u128, 6), sema.ir.getConstant(result.op.constant).?.value.unsigned_integer);
    }
}

test "range len frontend imported ranges and global folds under OOM" {
    @setEvalBranchQuota(400000);
    try testRangeLengthImports(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testRangeLengthImports, .{});
}

test "range len frontend exact endpoint types and endpoint evaluation once" {
    for ([_][]const u8{ "i8", "u8", "i16", "u16", "i32", "u32", "i64", "u64", "int", "uint" }) |name| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let endpoint:(x:{s})->{s}=x\nlet f:()->uint=@len(endpoint(1)..=endpoint(3))", .{ name, name });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "range-len-exact.nov", source);
        defer module.deinit();
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
        var calls: usize = 0;
        var lengths: usize = 0;
        var ranges: usize = 0;
        for (sema.ir.functions.items) |function| if (function.body) |body| for (body.instructions, 0..) |instruction, index| switch (instruction.op) {
            .call => calls += 1,
            .range_init => |range| {
                ranges += 1;
                const endpoint = sema.ir.getType(instruction.ty).?.range;
                try std.testing.expectEqual(endpoint, body.instructions[@backingInt(range.start)].ty);
                try std.testing.expectEqual(endpoint, body.instructions[@backingInt(range.end)].ty);
                try std.testing.expect(body.instructions[@backingInt(range.start)].op == .call);
                try std.testing.expect(body.instructions[@backingInt(range.end)].op == .call);
                try std.testing.expect(@backingInt(range.start) < @backingInt(range.end));
                try std.testing.expect(@backingInt(range.end) < index);
            },
            .array_len => {
                lengths += 1;
                try expectRangeLengthUint(&sema.ir, instruction.ty);
            },
            else => {},
        };
        try std.testing.expectEqual(@as(usize, 2), calls);
        try std.testing.expectEqual(@as(usize, 1), lengths);
        try std.testing.expectEqual(@as(usize, 1), ranges);
    }
}

test "range len frontend TypeOf full cardinality and effects are unevaluated" {
    var module = try Module.init(std.testing.allocator, "range-len-typeof.nov",
        \\let global:@TypeOf(@len(@as(u64,0)..=18446744073709551615))=0
        \\let endpoint:()->u64={@println("effect")
        \\1}
        \\let main:()={let mut n:u64=0
        \\let q:@TypeOf(@len(@as(u64,0)..=18446744073709551615))=0
        \\let r:@TypeOf(@len(endpoint()..=endpoint()))=0
        \\let f=(){let s:@TypeOf(@len({n=1
        \\n}..=2))=0
        \\}
        \\@println(q,r)}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer std.debug.print("range len query: {any}\n", .{module.diagnostics.items});
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    for (sema.ir.functions.items) |function| {
        try std.testing.expectEqual(@as(usize, 0), function.captures.len);
        if (function.body) |body| for (body.instructions) |instruction| switch (instruction.op) {
            .array_len, .range_init, .call, .local_store, .capture_cell, .capture_value => return error.UnexpectedQueryEffect,
            else => {},
        };
    }
}

fn testRangeLengthFold(allocator: std.mem.Allocator, expression: []const u8, expected: ?u128) !void {
    const source = try std.mem.concat(allocator, u8, &.{ "let count:uint=", expression, "\nlet main:()={}" });
    defer allocator.free(source);
    var module = try Module.init(allocator, "range-len-fold.nov", source);
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    errdefer if (module.hasErrors()) std.debug.print("range len fold {s}: {any}\n", .{ expression, module.diagnostics.items });
    if (expected) |count| {
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(sema.lowering_complete);
        try sema.ir.verify();
        var found = false;
        for (sema.ir.globals.items) |global| {
            if (!std.mem.eql(u8, global.name, "count")) continue;
            found = true;
            const body = sema.ir.getFunction(global.initializer).?.body.?;
            for (body.instructions) |instruction| try std.testing.expect(instruction.op != .array_len);
            const result = body.instructions[@backingInt(body.result)];
            try expectRangeLengthUint(&sema.ir, result.ty);
            try std.testing.expectEqual(count, sema.ir.getConstant(result.op.constant).?.value.unsigned_integer);
        }
        try std.testing.expect(found);
    } else {
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
        try std.testing.expectEqual(Module.Diagnostic.Tag.unsupported_global_initializer, module.diagnostics.items[0].tag);
    }
}

test "range len frontend global exact cardinalities and legacy aggregate folds" {
    for ([_]struct { expression: []const u8, count: u128 }{
        .{ .expression = "@len(2..5)", .count = 3 },
        .{ .expression = "@len(2..=5)", .count = 4 },
        .{ .expression = "@len(5..2)", .count = 0 },
        .{ .expression = "@len(5..=2)", .count = 0 },
        .{ .expression = "@len(5..5)", .count = 0 },
        .{ .expression = "@len(5..=5)", .count = 1 },
        .{ .expression = "@len(-3..2)", .count = 5 },
        .{ .expression = "@len(-3..=2)", .count = 6 },
        .{ .expression = "@len(@as(i8,-128)..=127)", .count = 256 },
        .{ .expression = "@len(@as(u8,0)..=255)", .count = 256 },
        .{ .expression = "@len(@as(i16,-32768)..=32767)", .count = 65536 },
        .{ .expression = "@len(@as(u16,0)..=65535)", .count = 65536 },
        .{ .expression = "@len(@as(u64,18446744073709551615)..=18446744073709551615)", .count = 1 },
        .{ .expression = "@len(@as(u64,0)..18446744073709551615)", .count = 18446744073709551615 },
        .{ .expression = "@len(@as(i64,-9223372036854775808)..9223372036854775807)", .count = 18446744073709551615 },
        .{ .expression = "@len(@as(u64,18446744073709551615)..=0)", .count = 0 },
        .{ .expression = "@len(@as(i64,9223372036854775807)..=-9223372036854775808)", .count = 0 },

        .{ .expression = "@len([7,8,9])", .count = 3 },
        .{ .expression = "@len([0..1,0..1,0..1])", .count = 3 },
        .{ .expression = "@len(\"é\\0😀\")", .count = 3 },
    }) |case| try testRangeLengthFold(std.testing.allocator, case.expression, if (case.count > std.math.maxInt(usize)) null else case.count);
}

test "range len frontend global overflow rejects full signed and unsigned cardinality under OOM" {
    @setEvalBranchQuota(400000);
    for ([_][]const u8{
        "@len(@as(u64,0)..=18446744073709551615)",
        "@len(@as(i64,-9223372036854775808)..=9223372036854775807)",
    }) |expression| {
        try testRangeLengthFold(std.testing.allocator, expression, null);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testRangeLengthFold, .{ expression, @as(?u128, null) });
    }
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testRangeLengthFold, .{ "@len(@as(i8,-128)..=127)", @as(?u128, 256) });
}

test "range len frontend runtime full cardinality remains an operation even if unreachable" {
    var module = try Module.init(std.testing.allocator, "range-len-runtime-overflow.nov",
        \\let f:()->uint=@len(@as(u64,0)..=18446744073709551615)
        \\let g:()->uint=if false {@len(@as(i64,-9223372036854775808)..=9223372036854775807)} else {0}
    );
    defer module.deinit();
    var sema = try Lowering.lower(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try std.testing.expect(sema.lowering_complete);
    try sema.ir.verify();
    var lengths: usize = 0;
    for (sema.ir.functions.items) |function| if (function.body) |body| for (body.instructions) |instruction| {
        if (instruction.op == .array_len) lengths += 1;
    };
    try std.testing.expectEqual(@as(usize, 2), lengths);
}

test "range len frontend rejects unbounded mismatched and implicit reference operands including queries" {
    for ([_][]const u8{
        "let f:()->uint=@len(0..)",
        "let f:()={let r=0..\n}",
        "let f:()={let n:@TypeOf(@len(0..))=0\n}",
        "let f:()->uint=@len(@as(i8,0)..@as(i16,2))",
        "let f:()->uint=@len(@as(i8,0)..128)",
        "let f:()->uint=@len(true..false)",
        "let f:()->uint=@len('a'..'z')",
        "let f:()={let r=0..2\nlet p=&r\n@len(p)}",
        "let length:(x:`T)->uint=@len(x)\nlet f:()={let r=0..2\nlength(&r)}",
        "let f:()={let r=0..2\nlet p=&r\nlet q:@TypeOf(@len(p))=0\n}",
        "let f:()={let q:@TypeOf(@len(@as(i8,0)..@as(i16,2)))=0\n}",
        "let f:()->u8=@len(0..2)",
        "let f:()->int=@len(0..2)",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "range-len-invalid.nov", source);
        defer module.deinit();
        if (module.hasErrors()) continue;
        var sema = try Lowering.lower(&module);
        defer sema.deinit();
        errdefer std.debug.print("range len invalid: {s}\n{any}\n", .{ source, module.diagnostics.items });
        try std.testing.expect(module.hasErrors());
        try std.testing.expect(!sema.lowering_complete);
    }
}
