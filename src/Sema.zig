const std = @import("std");
const TestAllocations = @import("TestAllocations.zig");
const Diagnostics = @import("Diagnostics.zig");
const Ast = @import("Ast.zig");
const Module = @import("Module.zig");
const Ir = @import("Ir.zig");
const TypeResolver = @import("TypeResolver.zig");
const Literal = @import("Literal.zig");
const BodyChecker = @import("BodyChecker.zig");
const primitives = @import("primitives.zig");
const Sema = @This();
const Compilation = @import("Compilation.zig");
const Dependencies = @import("Dependencies.zig");
const GenericFunctions = @import("GenericFunctions.zig");
const GlobalInitializers = @import("GlobalInitializers.zig");

allocator: std.mem.Allocator,
ir: Ir,
entries: []Entry,
compilation: ?*Compilation = null,
/// True only after whole-module lowering and structural verification succeed.
/// Entry-point/backend/runtime configuration is still a separate obligation.
lowering_complete: bool = false,
/// Semantic entry indices in dependency-first global initialization order.
global_order: std.ArrayList(usize) = .empty,

pub const Status = enum { ignored, deferred, generic, unrequested, requested, namespace, type_alias, signature_only, external, constant_checked, global_checked, body_checked, lowered, failed };
pub const Entry = struct {
    type_id: ?Ir.TypeId = null,
    /// Represented type, never the runtime type of this declaration.
    alias_type: ?Ir.TypeId = null,
    constant: ?Ir.ConstId = null,
    function: ?Ir.FunctionId = null,
    status: Status = .deferred,
    noreturn: bool = false,
};
pub const Error = Ir.BuildError || error{InvalidModule};

/// A partial semantic pass: resolves explicit annotations and literal constants,
/// leaving concrete generic method signatures dormant until referenced, except
/// operator and default constructor signatures, which must be valid even when unused.
/// Deferred entries and signatures are not checked bodies or executable IR.
/// Owns all output storage; OOM rolls back diagnostics appended to the module.
pub fn analyzeAnnotations(module: *Module) Error!Sema {
    if (module.hasErrors()) return error.InvalidModule;
    const diagnostics_start = module.diagnostics.items.len;
    errdefer module.diagnostics.shrinkRetainingCapacity(diagnostics_start);
    module.clearSpecializations();
    errdefer module.clearSpecializations();
    module.resetAliases();
    try module.classifyAliases();
    var result: Sema = .{
        .allocator = module.allocator,
        .ir = Ir.init(module.allocator),
        .entries = &.{},
    };
    errdefer result.deinit();
    result.ir.source_len = @intCast(module.source.ast.source.len);
    try result.analyzeModuleAnnotations(module);
    try result.validateOperatorSignatures(module);
    try result.validateDefaultSignatures(module);
    try result.finalizeRecordLayouts(module);
    var exports: std.StringHashMapUnmanaged(ForeignSymbol) = .empty;
    defer exports.deinit(result.allocator);
    try result.validateExports(module, &exports);
    return result;
}

fn analyzeModuleAnnotations(result: *Sema, module: *Module) Error!void {
    try result.syncEntries(module);
    for (module.declarations.items, 0..) |decl, i| if (decl.concrete_type == null) {
        result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))] = .{};
    };
    for (module.declarations.items, 0..) |declaration, i| {
        if (declaration.is_test and !module.testSelected(declaration.name)) {
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .ignored;
            continue;
        }
        if (declaration.operator_arg != null and !try BodyChecker.validateOperatorArgument(module, &result.ir, declaration)) {
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .failed;
            continue;
        }
        if (declaration.is_generic or declaration.is_generic_function) {
            if (declaration.is_record) _ = try TypeResolver.validateGeneric(module, @fromBackingInt(@intCast(i)));
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .generic;
            continue;
        }
        if (!declaration.is_record) continue;
        const init_node = module.source.ast.decl(declaration.node).ast.init_node;
        result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].alias_type = if (module.source.ast.tokens.items(.tag)[module.source.ast.nodes.items(.main_token)[init_node]] == .keyword_enum)
            try TypeResolver.resolve(module, &result.ir, init_node)
        else
            try result.ir.internType(.{ .record = .{ .source = module.source.id, .identity = @intCast(i), .fields = &.{}, .public = declaration.public, .tagged = module.source.ast.isUnion(init_node) } });
        result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .type_alias;
    }
    var i: usize = 0;
    while (i < module.declarations.items.len) : (i += 1) {
        try result.syncEntries(module);
        const declaration = module.declarations.items[i];
        if (declaration.concrete_type != null or (declaration.is_test and !module.testSelected(declaration.name))) continue;
        const full = module.source.ast.decl(declaration.node);
        const function = if (!full.ast.is_mutable) module.source.ast.declFunction(declaration.node) else null;
        const type_node = if (function) |f| f.proto_node else full.ast.type_node;
        if (declaration.is_namespace) {
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .namespace;
            continue;
        }
        if (declaration.is_record or declaration.is_generic or declaration.is_generic_function) continue;
        if (declaration.container) |owner| if (module.getDeclaration(owner).?.is_generic and declaration.concrete_type == null) {
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .generic;
            continue;
        };
        if (TypeResolver.isThisAlias(&module.source.ast, declaration.node) and declaration.container != null) {
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].alias_type = try TypeResolver.resolveInContainer(module, &result.ir, full.ast.init_node, declaration.container, declaration.concrete_type);
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .type_alias;
            continue;
        }
        if (declaration.container != null and (full.ast.is_mutable or function == null)) {
            try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_declaration, .span = declaration.name_span });
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .failed;
            continue;
        }
        if (declaration.is_type_alias) {
            if (primitives.isPrimitive(declaration.name)) {
                try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_shadowing, .span = declaration.name_span });
                result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .failed;
                continue;
            }
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].alias_type = try TypeResolver.resolve(module, &result.ir, full.ast.init_node);
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = if (result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].alias_type != null) .type_alias else .failed;
            continue;
        }
        if (type_node == 0) {
            if (full.ast.init_node != 0) try result.checkScalarGlobal(module, i, full.ast.init_node, null);
            continue;
        }
        const type_id = (if (function != null) try TypeResolver.resolveFunction(module, &result.ir, .{ .module = module, .id = @fromBackingInt(@intCast(i)), .analysis = result }) else try TypeResolver.resolveInContainer(module, &result.ir, type_node, declaration.container, declaration.concrete_type)) orelse {
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .failed;
            continue;
        };
        result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].type_id = type_id;
        if (function != null) {
            if (declaration.is_test) {
                const signature = result.ir.getType(type_id).?.function;
                if (signature.params.len != 0 or result.ir.getType(signature.result).? != .void) {
                    try module.diagnostics.append(module.allocator, .{ .tag = .invalid_test_signature, .span = declaration.name_span });
                    result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .failed;
                    continue;
                }
            }
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].noreturn = declaration.noreturn;
            if (declaration.noreturn and result.ir.getType(result.ir.getType(type_id).?.function.result).? != .void) {
                try module.diagnostics.append(module.allocator, .{ .tag = .noreturn_result, .span = declaration.name_span });
                result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .failed;
                continue;
            }
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = if (declaration.extern_name != null) .external else if (declaration.default_constructor) .unrequested else .signature_only;
        } else if (full.ast.init_node != 0) {
            const annotation = module.tokenSpan(module.source.ast.firstToken(full.ast.type_node));
            if (module.source.ast.fullCall(full.ast.init_node) != null) {
                try result.checkScalarGlobal(module, i, full.ast.init_node, annotation);
            } else {
                try result.checkLiteral(module, i, full.ast.init_node, annotation);
            }
        }
    }
    i = 0;
    while (i < module.declarations.items.len) : (i += 1) {
        try result.syncEntries(module);
        const declaration = module.declarations.items[i];
        if (!declaration.is_record or declaration.is_generic) continue;
        const full = module.source.ast.decl(declaration.node);
        if (declaration.container != null or primitives.isPrimitive(declaration.name)) {
            try module.diagnostics.append(module.allocator, .{ .tag = if (declaration.container != null) .unsupported_declaration else .unsupported_shadowing, .span = declaration.name_span });
            result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].status = .failed;
            continue;
        }
        if (full.ast.is_mutable or full.ast.type_node != 0) {
            try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_type, .span = declaration.name_span });
            continue;
        }
        if (module.source.ast.tokens.items(.tag)[module.source.ast.nodes.items(.main_token)[full.ast.init_node]] == .keyword_enum) continue;
        const tagged = module.source.ast.isUnion(full.ast.init_node);
        var fields: std.ArrayList(Ir.Field) = .empty;
        defer fields.deinit(module.allocator);
        for (module.source.ast.fullStruct(full.ast.init_node).?) |member| {
            if (module.source.ast.nodes.items(.tag)[member] != .container_field) continue;
            const data = module.source.ast.nodes.items(.data)[member];
            const token = module.source.ast.nodes.items(.main_token)[member];
            const span = module.tokenSpan(token);
            const name = module.source.ast.tokenSlice(token);
            var duplicate = module.lookupMethod(@fromBackingInt(@intCast(i)), name) != null;
            for (fields.items) |field| {
                if (std.mem.eql(u8, field.name, name)) duplicate = true;
            }
            if (duplicate) {
                try module.diagnostics.append(module.allocator, .{ .tag = .duplicate_field, .span = span });
                continue;
            }
            const ty = if (tagged and data.lhs == 0) try result.ir.internType(.void) else (try TypeResolver.resolve(module, &result.ir, data.lhs)) orelse continue;
            const ft = result.ir.getType(ty).?;
            if (!(if (tagged) Ir.isUnionPayload(ft) else Ir.isRecordField(ft))) {
                try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_type, .span = module.tokenSpan(module.source.ast.firstToken(data.lhs)) });
                continue;
            }
            try fields.append(module.allocator, .{ .name = name, .ty = ty, .span = span });
        }
        if (tagged and fields.items.len == 0) try module.diagnostics.append(module.allocator, .{ .tag = .empty_union, .span = declaration.name_span });
        try result.ir.setRecordFields(result.entries[result.entryIndex(module, @fromBackingInt(@intCast(i)))].alias_type.?, fields.items);
    }
}

fn validateDefaultSignatures(self: *Sema, module: *Module) Error!void {
    var i: usize = 0;
    while (i < module.declarations.items.len) : (i += 1) {
        const declaration = module.declarations.items[i];
        if (!declaration.default_constructor) continue;
        const owner = declaration.container orelse continue;
        if (module.getDeclaration(owner).?.is_generic and declaration.concrete_type == null) continue;
        try self.syncEntries(module);
        const index = self.entryIndex(module, @fromBackingInt(@intCast(i)));
        if (self.entries[index].status == .failed) continue;
        const ty = self.entries[index].type_id orelse (try TypeResolver.resolveFunction(module, &self.ir, .{ .module = module, .id = @fromBackingInt(@intCast(i)), .analysis = self })) orelse {
            try self.syncEntries(module);
            self.entries[index].status = .failed;
            continue;
        };
        try self.syncEntries(module);
        const receiver: Ir.TypeId = if (declaration.concrete_type) |concrete|
            @fromBackingInt(concrete)
        else
            self.entries[self.entryIndex(module, owner)].alias_type orelse continue;
        const signature = self.ir.getType(ty).?;
        if (signature != .function or signature.function.params.len != 0 or signature.function.result != receiver) {
            try module.diagnostics.append(module.allocator, .{ .tag = .invalid_default_signature, .span = declaration.name_span });
            self.entries[index].status = .failed;
            continue;
        }
        // Signature validation must not demand an unused factory body.
        self.entries[index].type_id = ty;
    }
}

fn validateOperatorSignatures(self: *Sema, module: *Module) Error!void {
    var i: usize = 0;
    while (i < module.declarations.items.len) : (i += 1) {
        const declaration = module.declarations.items[i];
        const operator = declaration.operator orelse continue;
        const arity = operator.arity() orelse continue;
        const owner = declaration.container orelse continue;
        if (module.getDeclaration(owner).?.is_generic and declaration.concrete_type == null) continue;
        try self.syncEntries(module);
        const index = self.entryIndex(module, @fromBackingInt(@intCast(i)));
        if (self.entries[index].status == .failed) continue;
        const ty = self.entries[index].type_id orelse (try TypeResolver.resolveFunction(module, &self.ir, .{ .module = module, .id = @fromBackingInt(@intCast(i)), .analysis = self })) orelse {
            try self.syncEntries(module);
            self.entries[index].status = .failed;
            continue;
        };
        try self.syncEntries(module);
        const receiver: Ir.TypeId = if (declaration.concrete_type) |concrete|
            @fromBackingInt(concrete)
        else
            self.entries[self.entryIndex(module, owner)].alias_type orelse continue;
        const signature = self.ir.getType(ty).?;
        const valid_signature = signature == .function and signature.function.params.len == arity and blk: {
            var has_owner = false;
            for (signature.function.params) |param| {
                const operand = self.ir.operatorOperandType(param) orelse break :blk false;
                has_owner = has_owner or operand == receiver;
            }
            break :blk has_owner and self.ir.getType(signature.function.result).? != .reference and
                (!operator.returnsBool() or self.ir.getType(signature.function.result).? == .boolean);
        };
        if (declaration.is_generic_function or declaration.noreturn or !valid_signature) {
            try module.diagnostics.append(module.allocator, .{ .tag = .invalid_operator_signature, .span = declaration.name_span });
            self.entries[index].status = .failed;
            continue;
        }
        // Resolving an unused concrete hook must not demand its body.
        self.entries[index].type_id = ty;
    }
    // Resolve all signatures first: concrete hooks may append further declarations.
    // Interned parameter types canonicalize aliases and concrete generic instances;
    // result types deliberately do not participate in overload identity.
    for (module.declarations.items, 0..) |declaration, current| {
        const operator = declaration.operator orelse continue;
        const index = self.entryIndex(module, @fromBackingInt(@intCast(current)));
        if (self.entries[index].status == .failed) continue;
        const ty = self.entries[index].type_id orelse continue;
        const params = self.ir.getType(ty).?.function.params;
        for (module.declarations.items[0..current], 0..) |previous, prior| {
            if (previous.operator != operator or previous.container != declaration.container or previous.concrete_type != declaration.concrete_type) continue;
            const prior_index = self.entryIndex(module, @fromBackingInt(@intCast(prior)));
            if (self.entries[prior_index].status == .failed) continue;
            const prior_ty = self.entries[prior_index].type_id orelse continue;
            if (!self.ir.operatorParametersEqual(params, self.ir.getType(prior_ty).?.function.params)) continue;
            try module.diagnostics.append(module.allocator, .{ .tag = .duplicate_operator, .span = declaration.name_span, .related = previous.name_span });
            self.entries[index].status = .failed;
            break;
        }
    }
}

fn testUnusedDefaultSignature(allocator: std.mem.Allocator, source: []const u8, valid: bool) !void {
    var module = try Module.init(allocator, "unused-default.nov", source);
    defer module.deinit();
    try std.testing.expect(!module.hasErrors());
    var sema = try analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expectEqual(!valid, module.hasErrors());
    if (!valid) {
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_default_signature, module.diagnostics.items[0].tag);
    }
    for (module.declarations.items, 0..) |decl, i| {
        if (!decl.default_constructor) continue;
        try std.testing.expectEqual(null, sema.entries[sema.entryIndex(&module, @fromBackingInt(@intCast(i)))].function);
    }
}

test "default signatures validate exact unused owners and defer templates without bodies under OOM" {
    for ([_]struct { source: []const u8, valid: bool }{
        .{ .source = "let S=struct{\n@[default]\nlet make:()->S=unresolved_body\n}", .valid = true },
        .{ .source = "let S=struct{\n@[default]\nlet make:(x:int)->S=unresolved_body\n}", .valid = false },
        .{ .source = "let S=struct{\n@[default]\nlet make:()->int=unresolved_body\n}", .valid = false },
        .{ .source = "let S=struct{\n@[default]\nlet make:()=unresolved_body\n}", .valid = false },
        .{ .source = "let Alias=S\nlet S=struct{\n@[default]\nlet make:()->Alias=unresolved_body\n}", .valid = true },
        .{ .source = "let S=struct{}\nlet Other=struct{\n@[default]\nlet make:()->S=unresolved_body\n}", .valid = false },
        .{ .source = "let E=enum{one,\n@[default]\nlet make:()->E=unresolved_body\n}", .valid = true },
        .{ .source = "let U=union{none,\n@[default]\nlet make:()->U=unresolved_body\n}", .valid = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[default]\nlet make:()->T=unresolved_body\n}", .valid = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[default]\nlet make:()->@This()=unresolved_body\n}\nlet f:(b:Box(int))={}", .valid = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[default]\nlet make:()->T=unresolved_body\n}\nlet f:(b:Box(int))={}", .valid = false },
    }) |case| {
        try testUnusedDefaultSignature(std.testing.allocator, case.source, case.valid);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testUnusedDefaultSignature, .{ case.source, case.valid });
    }
}

fn testUnusedOperatorSignature(allocator: std.mem.Allocator, source: []const u8, valid: bool) !void {
    var module = try Module.init(allocator, "unused-operator.nov", source);
    defer module.deinit();
    try std.testing.expect(!module.hasErrors());
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expectEqual(!valid, module.hasErrors());
    if (!valid) {
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_operator_signature, module.diagnostics.items[0].tag);
        try std.testing.expectEqualStrings("equal", module.sourceSlice(module.diagnostics.items[0].span).?);
    }
    try std.testing.expectEqual(@as(usize, 0), sema.ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), sema.ir.equality.items.len);
}

test "unused operator signatures require an exact owner operand and ordinary results under OOM" {
    for (std.meta.tags(Module.Operator)) |operator| {
        if (!operator.isSupported()) continue;
        for ([_][]const u8{ "struct{n:int,", "union{none,", "enum{one," }) |container| {
            const unary = operator == .neg;
            const params = if (unary) "a:S" else "a:S,b:S";
            const result = if (operator.returnsBool()) "bool" else "S";
            for ([_]struct { params: []const u8, result: []const u8, valid: bool = false }{
                .{ .params = params, .result = result, .valid = true },
                .{ .params = if (unary) "a:Alias" else "a:Alias,b:Alias", .result = "Flag", .valid = true },
                .{ .params = if (unary) "a:@This()" else "a:@This(),b:@This()", .result = if (operator.returnsBool()) "bool" else "@This()", .valid = true },
                .{ .params = "", .result = result },
                .{ .params = if (unary) "a:S,b:S" else "a:S", .result = result },
                .{ .params = "a:S,b:S,c:S", .result = result },
                .{ .params = if (unary) "a:&S" else "a:&S,b:&S", .result = result, .valid = true },
                .{ .params = if (unary) "a:&Alias" else "a:S,b:&Alias", .result = result, .valid = true },
                .{ .params = if (unary) "a:&S" else "a:&S,b:S", .result = result, .valid = true },
                .{ .params = if (unary) "a:&mut S" else "a:S,b:&mut S", .result = result },
                .{ .params = if (unary) "a:&Other" else "a:&Other,b:&Other", .result = result },
                .{ .params = params, .result = "&S" },
                .{ .params = if (unary) "a:Other" else "a:Other,b:S", .result = result, .valid = !unary },
                .{ .params = if (unary) "a:Other" else "a:S,b:Other", .result = result, .valid = !unary },
                .{ .params = if (unary) "a:S" else "a:float,b:S", .result = result, .valid = true },
                .{ .params = if (unary) "a:Other" else "a:Other,b:Other", .result = result },
                .{ .params = if (unary) "a:&S" else "a:S,b:&Other", .result = result, .valid = true },
                .{ .params = params, .result = "int", .valid = !operator.returnsBool() },
                .{ .params = params, .result = "Other", .valid = !operator.returnsBool() },
                .{ .params = params, .result = "void", .valid = !operator.returnsBool() },
                .{ .params = params, .result = "[]int", .valid = !operator.returnsBool() },
                .{ .params = params, .result = "()->int", .valid = !operator.returnsBool() },
                .{ .params = params, .result = if (operator.returnsBool()) "S" else "bool", .valid = !operator.returnsBool() },
            }) |case| {
                const source = try std.fmt.allocPrint(std.testing.allocator, "let Other=struct{{}}\nlet Alias=S\nlet Flag={s}\nlet S={s}\n@[operator(.{s})]\nlet equal:({s})->{s}=unresolved_body\n}}", .{ result, container, @tagName(operator), case.params, case.result });
                defer std.testing.allocator.free(source);
                try testUnusedOperatorSignature(std.testing.allocator, source, case.valid);
                try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testUnusedOperatorSignature, .{ source, case.valid });
            }
        }
    }
}

test "readonly operator overload identity erases one top reference without demanding bodies under OOM" {
    for ([_]struct { source: []const u8, duplicate: bool }{
        .{ .source = "let S=struct{\n@[operator(.add)]\nlet first:(a:S,b:int)->S=unresolved_body\n@[operator(.add)]\nlet second:(a:&S,b:&int)->bool=unresolved_body\n}", .duplicate = true },
        .{ .source = "let Alias=S\nlet Number=int\nlet S=struct{\n@[operator(.add)]\nlet first:(a:&Alias,b:Number)->S=unresolved_body\n@[operator(.add)]\nlet second:(a:S,b:&int)->void=unresolved_body\n}", .duplicate = true },
        .{ .source = "let S=enum{one,\n@[operator(.neg)]\nlet first:(a:&S)->int=unresolved_body\n@[operator(.neg)]\nlet second:(a:@This())->bool=unresolved_body\n}", .duplicate = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.add)]\nlet first:(a:&@This(),b:T)->T=unresolved_body\n@[operator(.add)]\nlet second:(a:@This(),b:&int)->bool=unresolved_body\n}\nlet f:(b:Box(int))={}", .duplicate = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,}\nlet Alias=Box(int)\nlet S=struct{\n@[operator(.add)]\nlet first:(a:&S,b:Box(int))->int=unresolved_body\n@[operator(.add)]\nlet second:(a:S,b:&Alias)->bool=unresolved_body\n}", .duplicate = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,}\nlet S=struct{\n@[operator(.add)]\nlet first:(a:&S,b:&Box(int))->int=unresolved_body\n@[operator(.add)]\nlet second:(a:S,b:Box(bool))->bool=unresolved_body\n}", .duplicate = false },
        .{ .source = "let S=struct{\n@[operator(.add)]\nlet first:(a:&S,b:int)->S=unresolved_body\n@[operator(.add)]\nlet second:(a:&int,b:S)->void=unresolved_body\n}", .duplicate = false },
        .{ .source = "let S=struct{\n@[operator(.add)]\nlet first:(a:&S,b:&int)->S=unresolved_body\n@[operator(.sub)]\nlet second:(a:S,b:int)->void=unresolved_body\n}", .duplicate = false },
    }) |case| {
        try testOperatorOverloadSignatures(std.testing.allocator, case.source, case.duplicate);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOperatorOverloadSignatures, .{ case.source, case.duplicate });
    }
}

test "operator overload identity uses canonical ordered parameters without demanding bodies under OOM" {
    for ([_]struct { source: []const u8, duplicate: bool }{
        .{ .source = "let S=struct{\n@[operator(.equal)]\nlet first:(a:S,b:S)->bool=unresolved_body\n@[operator(.equal)]\nlet second:(a:S,b:float)->bool=unresolved_body\n@[operator(.equal)]\nlet reverse:(a:float,b:S)->bool=unresolved_body\n}", .duplicate = false },
        .{ .source = "let S=struct{\n@[operator(.add)]\nlet first:(a:S,b:int)->int=unresolved_body\n@[operator(.add)]\nlet second:(a:int,b:S)->S=unresolved_body\n}", .duplicate = false },
        .{ .source = "let Alias=S\nlet Number=int\nlet S=struct{\n@[operator(.add)]\nlet first:(a:S,b:int)->S=unresolved_body\n@[operator(.add)]\nlet second:(a:Alias,b:Number)->bool=unresolved_body\n}", .duplicate = true },
        .{ .source = "let S=struct{\n@[operator(.equal)]\nlet first:(a:S,b:float)->bool=unresolved_body\n@[operator(.equal)]\nlet second:(x:@This(),y:float)->bool=unresolved_body\n}", .duplicate = true },
        .{ .source = "let S=enum{one,\n@[operator(.neg)]\nlet first:(a:S)->int=unresolved_body\n@[operator(.neg)]\nlet second:(b:@This())->bool=unresolved_body\n}", .duplicate = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,}\nlet Alias=Box(int)\nlet S=struct{\n@[operator(.add)]\nlet first:(a:S,b:Box(int))->int=unresolved_body\n@[operator(.add)]\nlet second:(a:S,b:Alias)->bool=unresolved_body\n}", .duplicate = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,}\nlet S=struct{\n@[operator(.add)]\nlet first:(a:S,b:Box(int))->int=unresolved_body\n@[operator(.add)]\nlet second:(a:S,b:Box(float))->bool=unresolved_body\n}", .duplicate = false },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.add)]\nlet first:(a:@This(),b:T)->T=unresolved_body\n@[operator(.add)]\nlet second:(a:@This(),b:int)->bool=unresolved_body\n}\nlet f:(b:Box(int))={}", .duplicate = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.add)]\nlet first:(a:@This(),b:T)->T=unresolved_body\n@[operator(.add)]\nlet second:(a:T,b:@This())->void=unresolved_body\n}\nlet f:(a:Box(int),b:Box(float))={}", .duplicate = false },
    }) |case| {
        try testOperatorOverloadSignatures(std.testing.allocator, case.source, case.duplicate);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOperatorOverloadSignatures, .{ case.source, case.duplicate });
    }
}

fn testOperatorOverloadSignatures(allocator: std.mem.Allocator, source: []const u8, duplicate: bool) !void {
    var module = try Module.init(allocator, "operator-overloads.nov", source);
    defer module.deinit();

    try std.testing.expect(!module.hasErrors());
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expectEqual(@as(usize, if (duplicate) 1 else 0), module.diagnostics.items.len);
    if (duplicate) {
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(Module.Diagnostic.Tag.duplicate_operator, diagnostic.tag);
        try std.testing.expectEqualStrings("second", module.sourceSlice(diagnostic.span).?);
        try std.testing.expectEqualStrings("first", module.sourceSlice(diagnostic.related.?).?);
    }
    try std.testing.expectEqual(@as(usize, 0), sema.ir.functions.items.len);
    try std.testing.expectEqual(@as(usize, 0), sema.ir.equality.items.len);
}

fn testConcreteOperatorSignature(allocator: std.mem.Allocator, source: []const u8, valid: bool) !void {
    var module = try Module.init(allocator, "concrete-operator.nov", source);
    defer module.deinit();
    try std.testing.expect(!module.hasErrors());
    var sema = try analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expectEqual(!valid, module.hasErrors());
    if (!valid) {
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_operator_signature, module.diagnostics.items[0].tag);
    }
}

test "unused operator signatures defer templates but validate concrete hooks without bodies under OOM" {
    for ([_]struct { source: []const u8, valid: bool }{
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.equal)]\nlet equal:(a:@This())->T=unresolved_body\n}\nlet main:()={}", .valid = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.equal)]\nlet equal:(a:@This(),b:@This())->bool=unresolved_body\n}\nlet main:()={let b=Box(int).[value=1]\n}", .valid = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.equal)]\nlet equal:(a:@This())->bool=true\n}\nlet main:()={let b=Box(int).[value=1]\n}", .valid = false },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.equal)]\nlet equal:(a:@This(),b:@This())->T=1\n}\nlet main:()={let b=Box(int).[value=1]\n}", .valid = false },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.equal)]\nlet equal:(a:@This(),b:@This())->T=unresolved_body\n}\nlet main:()={let b=Box(bool).[value=true]\n}", .valid = true },
        .{ .source = "let Box:(T:type)->type=struct{value:T,\n@[operator(.equal)]\nlet equal:(a:@This(),b:@This())->bool=unresolved_body\n}\nlet f:(b:Box(int))={}\nlet main:()={}", .valid = true },
    }) |case| {
        try testConcreteOperatorSignature(std.testing.allocator, case.source, case.valid);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testConcreteOperatorSignature, .{ case.source, case.valid });
    }
}

test "unused nominal operator signatures defer templates and validate instantiated hooks under OOM" {
    for (std.meta.tags(Module.Operator)) |operator| {
        if (!operator.isSupported()) continue;
        for ([_]bool{ false, true }) |instantiate| {
            for ([_]bool{ false, true }) |valid| {
                const params = if (!valid) "" else if (operator == .neg) "a:@This()" else "a:@This(),b:@This()";
                const result = if (operator.returnsBool()) "bool" else "@This()";
                const source = try std.fmt.allocPrint(std.testing.allocator, "let Box:(T:type)->type=struct{{value:T,\n@[operator(.{s})]\nlet hook:({s})->{s}=unresolved_body\n}}\nlet main:()={{{s}}}", .{ @tagName(operator), params, result, if (instantiate) "let b=Box(int).[value=1]\n" else "" });
                defer std.testing.allocator.free(source);
                const expected_valid = !instantiate or valid;
                try testConcreteOperatorSignature(std.testing.allocator, source, expected_valid);
                try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testConcreteOperatorSignature, .{ source, expected_valid });
            }
        }
    }
}

test "unused operator signatures validate defining owners across compilation modules" {
    for (std.meta.tags(Module.Operator)) |operator| {
        if (!operator.isSupported()) continue;
        const source = try std.fmt.allocPrint(std.testing.allocator, "let S=enum{{one,\n@[operator(.{s})]\nlet equal:({s})->int=1\n}}", .{ @tagName(operator), if (operator == .neg) "a:bool" else "a:bool,b:bool" });
        defer std.testing.allocator.free(source);
        try testOperatorSignatureOwner(std.testing.allocator, source);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testOperatorSignatureOwner, .{source});
    }
}

fn testOperatorSignatureOwner(allocator: std.mem.Allocator, source: []const u8) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/operator-root.nov", "let Root=struct{}\nlet main:()={}");
    const owner = try comp.addSource("/operator-model.nov", source);
    comp.setRoot(root);
    var sema = try analyzeCompilation(&comp);
    defer sema.deinit();
    try std.testing.expect(comp.hasErrors());
    const module = comp.getModule(owner).?;
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_operator_signature, module.diagnostics.items[0].tag);
    try std.testing.expect(!comp.getModule(root).?.hasErrors());
}

fn foreignScalar(ty: Ir.Type, result: bool) bool {
    return switch (ty) {
        .void => result,
        .boolean => true,
        .float => |bits| bits == 32 or bits == 64,
        .integer => |integer| switch (integer.bits) {
            8, 16, 32, 64 => true,
            else => false,
        },
        else => false,
    };
}

const ForeignSymbol = struct {
    span: Module.Span,
    type_id: Ir.TypeId,
    noreturn: bool,
    export_span: ?Module.Span,
};

fn validateExports(self: *Sema, module: *Module, names: *std.StringHashMapUnmanaged(ForeignSymbol)) Error!void {
    for (module.declarations.items, 0..) |declaration, i| {
        const name = declaration.extern_name orelse declaration.export_name orelse continue;
        const entry = &self.entries[self.entryIndex(module, @fromBackingInt(@intCast(i)))];
        const ty = self.ir.getType(entry.type_id orelse continue).?;
        var valid = ty == .function;
        if (ty == .function) {
            valid = foreignScalar(self.ir.getType(ty.function.result).?, true);
            for (ty.function.params) |param| {
                if (!foreignScalar(self.ir.getType(param).?, false)) valid = false;
            }
        }
        if (!valid) {
            try module.diagnostics.append(module.allocator, .{ .tag = if (declaration.extern_name != null) .invalid_extern_signature else .invalid_export_signature, .span = declaration.name_span });
            entry.status = .failed;
            continue;
        }
        if (entry.status == .failed) continue;
        const binding = try names.getOrPut(self.allocator, name);
        if (binding.found_existing) {
            const previous = binding.value_ptr;
            if (declaration.export_name != null) {
                if (previous.export_span) |span| {
                    try module.diagnostics.append(module.allocator, .{ .tag = .duplicate_export_name, .span = declaration.name_span, .related = span });
                } else previous.export_span = declaration.name_span;
            }
            if (previous.type_id != entry.type_id.? or previous.noreturn != entry.noreturn) {
                try module.diagnostics.append(module.allocator, .{ .tag = .conflicting_foreign_signature, .span = declaration.name_span, .related = previous.span });
                entry.status = .failed;
            }
        } else binding.value_ptr.* = .{
            .span = declaration.name_span,
            .type_id = entry.type_id.?,
            .noreturn = entry.noreturn,
            .export_span = if (declaration.export_name != null) declaration.name_span else null,
        };
    }
}

fn validateRecordLayouts(self: *Sema, root: *Module) Error!bool {
    if (try self.ir.recordLayoutIssue()) |issue| {
        const owner = if (self.compilation) |comp| comp.getModule(issue.span.source).? else root;
        try owner.diagnostics.append(owner.allocator, .{ .tag = if (issue.cycle) .record_layout_cycle else .record_layout_limit, .span = issue.span, .related = issue.related });
        return false;
    }
    return true;
}

/// Finalize the entire placeholder graph before defaults or any body can use it.
fn finalizeRecordLayouts(self: *Sema, root: *Module) Error!void {
    if (!try self.validateRecordLayouts(root)) return;
    if (self.compilation) |comp| {
        for (comp.modules.items) |module| try self.finalizeFieldDefaults(module);
    } else try self.finalizeFieldDefaults(root);
}

fn finalizeFieldDefaults(self: *Sema, module: *Module) Error!void {
    const ast = &module.source.ast;
    for (module.declarations.items, 0..) |declaration, i| {
        if (!declaration.is_record or declaration.is_generic) continue;
        const id = self.entries[self.entryIndex(module, @fromBackingInt(@intCast(i)))].alias_type orelse continue;
        const ty = self.ir.getType(id).?;
        if (ty != .record) continue;
        for (ast.fullStruct(ast.decl(declaration.node).ast.init_node).?) |member| {
            if (ast.nodes.items(.tag)[member] != .container_field) continue;
            const data = ast.nodes.items(.data)[member];
            if (data.rhs == 0) continue;
            const span = module.tokenSpan(ast.firstToken(data.rhs));
            if (ty.record.tagged) {
                try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_union_default, .span = span });
                continue;
            }
            const name = ast.tokenSlice(ast.nodes.items(.main_token)[member]);
            for (ty.record.fields, 0..) |field, f| {
                if (!std.mem.eql(u8, name, field.name)) continue;
                if (self.ir.getType(field.ty).? == .record) {
                    try module.diagnostics.append(module.allocator, .{ .tag = .invalid_field_default, .span = span });
                    break;
                }
                const checked = try Literal.checkDefault(module, &self.ir, data.rhs, field.ty, field.span);
                switch (checked) {
                    .constant => |constant| @constCast(self.ir.types.items[@backingInt(id)].record.fields)[f].default = constant,
                    .failed => {},
                    .not_literal => try module.diagnostics.append(module.allocator, .{ .tag = .invalid_field_default, .span = span }),
                }
                break;
            }
        }
    }
}

/// Checks the bounded expression-body subset after collecting all annotations.
/// This does not resolve global initializers or produce executable operations.
pub fn analyzeFunctions(module: *Module) Error!Sema {
    errdefer module.clearSpecializations();
    const diagnostics_start = module.diagnostics.items.len;
    errdefer module.diagnostics.shrinkRetainingCapacity(diagnostics_start);
    var result = try analyzeAnnotations(module);
    errdefer result.deinit();
    if (module.hasErrors()) return result;
    try GlobalInitializers.analyze(module, &result);
    if (module.hasErrors()) return result;
    while (true) {
        try result.syncEntries(module);
        var next: ?usize = null;
        for (result.entries, 0..) |entry, index| {
            if (entry.status == .signature_only or entry.status == .requested) {
                next = index;
                break;
            }
        }
        const index = next orelse break;
        const id: Module.DeclId = @fromBackingInt(@intCast(index));
        if (result.entries[index].status == .requested and try result.requestType(module, id) == null) {
            result.entries[index].status = .failed;
            continue;
        }
        const checked = try BodyChecker.checkDemand(module, &result, id);
        // Checking can instantiate containers and resize the entry table.
        try result.syncEntries(module);
        result.entries[index].status = if (checked) .body_checked else .failed;
    }
    // Demand checking can add concrete operators and layouts after annotations.
    if (!module.hasErrors()) try result.validateOperatorSignatures(module);
    if (!module.hasErrors()) try result.validateDefaultSignatures(module);
    if (!module.hasErrors()) _ = try result.validateRecordLayouts(module);
    return result;
}

/// Owns one shared IR; entries are indexed by Compilation.DeclId.
pub fn analyzeCompilation(comp: *Compilation) Error!Sema {
    errdefer comp.clearSpecializations();
    if (comp.hasErrors()) return error.InvalidModule;
    const starts = try comp.allocator.alloc(usize, comp.modules.items.len);
    defer comp.allocator.free(starts);
    for (comp.modules.items, starts) |module, *start| start.* = module.diagnostics.items.len;
    errdefer for (comp.modules.items, starts) |module, start| module.diagnostics.shrinkRetainingCapacity(start);
    const graph_diagnostics_start = comp.diagnostics.items.len;
    errdefer comp.diagnostics.shrinkRetainingCapacity(graph_diagnostics_start);
    try comp.prepareSemantics();
    var result: Sema = .{ .allocator = comp.allocator, .ir = Ir.init(comp.allocator), .entries = &.{}, .compilation = comp };
    errdefer result.deinit();
    for (comp.modules.items) |module| try result.ir.source_lengths.append(comp.allocator, @intCast(module.source.ast.source.len));
    if (comp.hasErrors()) return result;
    for (comp.modules.items) |module| {
        var dependencies = try Dependencies.analyze(module);
        dependencies.deinit();
    }
    if (comp.hasErrors()) return result;
    for (comp.modules.items) |module| try result.analyzeModuleAnnotations(module);
    for (comp.modules.items) |module| try result.validateOperatorSignatures(module);
    for (comp.modules.items) |module| try result.validateDefaultSignatures(module);
    try result.finalizeRecordLayouts(comp.modules.items[0]);
    var exports: std.StringHashMapUnmanaged(ForeignSymbol) = .empty;
    defer exports.deinit(result.allocator);
    for (comp.modules.items) |module| try result.validateExports(module, &exports);
    if (comp.hasErrors()) return result;
    try GlobalInitializers.analyze(comp.modules.items[0], &result);
    if (comp.hasErrors()) return result;
    while (true) {
        try result.syncEntries(comp.modules.items[0]);
        var next: ?usize = null;
        for (result.entries, 0..) |entry, i| if (entry.status == .signature_only or entry.status == .requested) {
            next = i;
            break;
        };
        const index = next orelse break;
        const ref = comp.declarations.items[index];
        const module = comp.getModule(ref.source).?;
        if (result.entries[index].status == .requested and try result.requestType(module, ref.local) == null) {
            result.entries[index].status = .failed;
            continue;
        }
        const checked = try BodyChecker.checkDemand(module, &result, ref.local);
        try result.syncEntries(module);
        result.entries[index].status = if (checked) .body_checked else .failed;
    }
    if (!comp.hasErrors()) for (comp.modules.items) |module| try result.validateOperatorSignatures(module);
    if (!comp.hasErrors()) for (comp.modules.items) |module| try result.validateDefaultSignatures(module);
    if (!comp.hasErrors()) _ = try result.validateRecordLayouts(comp.modules.items[0]);
    return result;
}

pub fn getCompilationEntry(self: *const Sema, id: Compilation.DeclId) ?Entry {
    const index = @backingInt(id);
    return if (index < self.entries.len) self.entries[index] else null;
}

/// New concrete containers may be discovered while checking a requested body.
/// No caller may retain entry pointers across type resolution or body checking.
pub fn entryIndex(self: *const Sema, module: *const Module, id: Module.DeclId) usize {
    if (self.compilation) |comp| return @backingInt(comp.declaration_ids.get(.{ .source = module.source.id, .local = id }).?);
    return @backingInt(id);
}

pub fn syncEntries(self: *Sema, module: *Module) Ir.BuildError!void {
    const old_len = self.entries.len;
    const count = if (self.compilation) |comp| blk: {
        for (comp.modules.items) |owner| for (owner.declarations.items, 0..) |_, i| {
            _ = comp.internDeclaration(.{ .source = owner.source.id, .local = @fromBackingInt(@intCast(i)) }) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.TooManyDeclarations => return error.TooManyEntries,
            };
        };
        break :blk comp.declarations.items.len;
    } else module.declarations.items.len;
    if (old_len == count) return;
    self.entries = try self.allocator.realloc(self.entries, count);
    for (self.entries[old_len..]) |*entry| entry.* = .{ .status = .unrequested };
}

/// Resolves a referenced concrete method, but queues its body rather than
/// recursively checking it. Publishing the signature first permits recursion.
pub fn requestType(self: *Sema, module: *Module, id: Module.DeclId) Ir.BuildError!?Ir.TypeId {
    try self.syncEntries(module);
    const index = @backingInt(id);
    if (self.entryIndex(module, id) >= self.entries.len) return error.InvalidTypeId;
    const declaration = module.getDeclaration(id).?;
    if (declaration.is_test and !module.testSelected(declaration.name)) {
        try module.diagnostics.append(module.allocator, .{ .tag = .test_not_callable, .span = declaration.name_span });
        return null;
    }
    const entry = self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))];
    if (entry.status != .unrequested and entry.status != .requested) return entry.type_id;
    if (declaration.is_type_alias) return null;
    if (declaration.default_constructor and entry.type_id != null) {
        self.entries[self.entryIndex(module, id)].status = .signature_only;
        return entry.type_id;
    }
    if (declaration.concrete_type == null) return null;
    // Failed speculative requests must be retried: probes may discard their
    // diagnostics. The worklist performs a final, non-speculative request too.
    self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].status = .requested;
    if (module.source.ast.declFunction(declaration.node) == null) return null;
    const ty = (try TypeResolver.resolveFunction(module, &self.ir, .{ .module = module, .id = id, .analysis = self })) orelse return null;
    try self.syncEntries(module);
    if (declaration.noreturn and self.ir.getType(self.ir.getType(ty).?.function.result).? != .void) {
        try module.diagnostics.append(module.allocator, .{ .tag = .noreturn_result, .span = declaration.name_span });
        return null;
    }
    self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))] = .{ .type_id = ty, .status = .signature_only, .noreturn = declaration.noreturn };
    return ty;
}

/// Cache by defining declaration and canonical, ordered variable bindings.
/// Publish the signature before queuing the body, permitting mutual recursion.
pub fn specializeFunction(self: *Sema, caller: *Module, reference: GenericFunctions.Ref, bindings: []const Module.TypeBinding, depth: usize, span: Module.Span) Ir.BuildError!?Module.DeclId {
    var ref = reference;
    const module = ref.module;
    if (ref.container_type) |ty| {
        // Read-only receiver lookup retains the source template. Demand must
        // use the concrete sibling so static and instance calls share a key.
        const record = self.ir.getType(ty).?.record;
        _ = (try TypeResolver.instantiateArguments(module, &self.ir, @fromBackingInt(record.identity), record.type_args, 0)) orelse return null;
        const template = module.getDeclaration(ref.id).?;
        ref.id = module.lookupConcreteMethod(template.container.?, @backingInt(ty), module.sourceSlice(template.name_span).?).?;
    }
    var count: usize = 0;
    for (module.declarations.items, 0..) |decl, i| {
        if (decl.function_template == null) continue;
        count += 1;
        if (decl.function_template != ref.id or decl.function_bindings.len != bindings.len) continue;
        var equal = true;
        for (decl.function_bindings, bindings) |a, b| if (a.ty != b.ty) {
            equal = false;
            break;
        };
        if (equal) return @fromBackingInt(@intCast(i));
    }
    for (self.ir.local_generic_instances.items) |instance| if (instance.span.source == module.source.id) {
        count += 1;
    };
    if (depth >= GenericFunctions.max_specialization_depth or count >= GenericFunctions.max_specializations) {
        try caller.diagnostics.append(caller.allocator, .{ .tag = .generic_function_limit, .span = span, .related = module.getDeclaration(ref.id).?.name_span });
        return null;
    }
    var decl = module.getDeclaration(ref.id).?;
    const function = module.source.ast.declFunction(decl.node).?;
    const descriptor: GenericFunctions.LocalTemplate = .{ .proto = function.proto_node, .body = function.body, .outer_bindings = bindings, .container = decl.container, .concrete_type = decl.concrete_type };
    const ty = (if (TypeResolver.hasInferredSignature(&module.source.ast, function.proto_node)) try BodyChecker.inferClosureType(module, &self.ir, .{ .module = module, .local = &descriptor, .analysis = self }, null, decl.name_span) else try TypeResolver.resolveInScope(module, &self.ir, function.proto_node, decl.container, decl.concrete_type, bindings)) orelse return null;
    if (decl.noreturn and self.ir.getType(self.ir.getType(ty).?.function.result).? != .void) {
        try module.diagnostics.append(module.allocator, .{ .tag = .noreturn_result, .span = decl.name_span });
        return null;
    }
    decl.function_bindings = try module.allocator.dupe(Module.TypeBinding, bindings);
    decl.function_template = ref.id;
    decl.is_generic_function = false;
    decl.specialization_depth = depth + 1;
    decl.export_name = null;
    decl.extern_name = null;
    const id: Module.DeclId = @fromBackingInt(@intCast(module.declarations.items.len));
    module.declarations.append(module.allocator, decl) catch |err| {
        module.allocator.free(decl.function_bindings);
        return err;
    };
    // Ownership transfers to Module even if syncing the graph fails.
    try self.syncEntries(module);
    self.entries[self.entryIndex(module, id)] = .{ .type_id = ty, .status = .signature_only, .noreturn = decl.noreturn };
    return id;
}

pub fn deinit(self: *Sema) void {
    self.ir.deinit();
    self.allocator.free(self.entries);
    self.global_order.deinit(self.allocator);
    self.* = undefined;
}

/// Entries use the source module's declaration numbering, but borrow no AST data.
pub fn getEntry(self: *const Sema, id: Module.DeclId) ?Entry {
    const index = @backingInt(id);
    if (index >= self.entries.len) return null;
    return self.entries[index];
}

/// Checks/infers only syntax-known scalars, with the declared type (if any)
/// constraining every ascription. In particular, do not invoke
/// body checking: effects, value references, blocks and computation are not
/// compile-time evaluation, even beneath an explicit type ascription.
fn checkScalarGlobal(self: *Sema, module: *Module, index: usize, initializer: Ast.Node.Index, declared_annotation: ?Module.Span) Error!void {
    const ast = &module.source.ast;
    var node = initializer;

    var expected = self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].type_id;
    var annotation = declared_annotation;
    while (ast.fullCall(node)) |call| {
        if (ast.nodes.items(.tag)[call.ast.fn_expr] != .builtin_literal or
            !std.mem.eql(u8, ast.tokenSlice(ast.nodes.items(.main_token)[call.ast.fn_expr]), "@as")) return;
        if (call.ast.args.len != 2) {
            try module.diagnostics.append(module.allocator, .{ .tag = .argument_count_mismatch, .span = module.tokenSpan(ast.nodes.items(.main_token)[node]) });
            self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].status = .failed;
            return;
        }
        const ty = (try TypeResolver.resolve(module, &self.ir, call.ast.args[0])) orelse {
            self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].status = .failed;
            return;
        };
        if (expected != null and expected.? != ty) {
            try module.diagnostics.append(module.allocator, .{ .tag = .expression_type_mismatch, .span = module.tokenSpan(ast.firstToken(node)), .related = annotation });
            self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].status = .failed;
            return;
        }
        expected = ty;
        annotation = module.tokenSpan(ast.firstToken(call.ast.args[0]));
        node = call.ast.args[1];
    }
    switch (ast.nodes.items(.tag)[node]) {
        .field_access => {
            const ty = (try Literal.qualifiedEnum(module, &self.ir, node)) orelse return;
            if (expected == null) expected = ty;
        },
        .enum_literal => if (expected == null) return,
        .identifier => {
            const name = ast.tokenSlice(ast.firstToken(node));
            if (module.lookup(name) != null or (!std.mem.eql(u8, name, "true") and !std.mem.eql(u8, name, "false"))) return;
            if (expected == null) expected = try self.ir.internType(.boolean);
        },
        .string_literal => {
            if (expected == null) expected = try self.ir.internType(.string);
        },
        .char_literal => {
            if (expected == null) expected = try self.ir.internType(.rune);
        },
        .number_literal, .negation => {
            var operand = node;
            if (ast.nodes.items(.tag)[node] == .negation) {
                operand = ast.nodes.items(.data)[node].rhs;
                var buffer: [2]Ast.Node.Index = undefined;
                while (ast.fullBlock(&buffer, operand)) |block| {
                    if (ast.firstToken(operand) != block.ast.lbrace or block.ast.statements.len != 1) return;
                    operand = block.ast.statements[0];
                }
                if (ast.nodes.items(.tag)[operand] != .number_literal) return;
            }
            if (expected == null) {
                const parsed = std.zig.parseNumberLiteral(ast.tokenSlice(ast.nodes.items(.main_token)[operand]));
                switch (parsed) {
                    .int, .big_int => expected = try BodyChecker.defaultIntegerType(&self.ir),
                    .float => expected = try self.ir.internType(.{ .float = Ir.native_float_bits }),
                    .failure => {
                        try module.diagnostics.append(module.allocator, .{
                            .tag = .invalid_literal,
                            .span = module.tokenSpan(ast.nodes.items(.main_token)[operand]),
                        });
                        self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].status = .failed;
                        return;
                    },
                }
            }
        },
        else => return,
    }
    self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].type_id = expected;
    try self.checkLiteral(module, index, node, annotation orelse module.tokenSpan(ast.firstToken(node)));
}

fn checkLiteral(self: *Sema, module: *Module, index: usize, initializer: Ast.Node.Index, annotation: Module.Span) Error!void {
    switch (try Literal.check(module, &self.ir, initializer, self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].type_id.?, annotation)) {
        .not_literal => {
            var node = initializer;
            var buffer: [2]Ast.Node.Index = undefined;
            while (module.source.ast.fullBlock(&buffer, node)) |block| {
                if (module.source.ast.firstToken(node) != block.ast.lbrace or block.ast.statements.len != 1) break;
                node = block.ast.statements[0];
            }
            if (module.source.ast.nodes.items(.tag)[node] == .string_literal and Literal.hasInterpolation(module.source.ast.tokenSlice(module.source.ast.nodes.items(.main_token)[node]))) {
                try module.diagnostics.append(module.allocator, .{ .tag = .unsupported_global_interpolation, .span = module.tokenSpan(module.source.ast.nodes.items(.main_token)[node]) });
                self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].status = .failed;
            }
        },
        .failed => self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].status = .failed,
        .constant => |constant| {
            if (module.source.ast.decl(module.declarations.items[index].node).ast.is_mutable) return;
            self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].constant = constant;
            self.entries[self.entryIndex(module, @fromBackingInt(@intCast(index)))].status = .constant_checked;
        },
    }
}

test "float globals annotations ascriptions defaults and foreign signatures preserve exact types" {
    var module = try Module.init(std.testing.allocator, "float-core.nov",
        \\let Narrow = f32
        \\let a: Narrow = -{0.0}
        \\let b = @as(f32, 16777217)
        \\let c = 1.5
        \\let d: @TypeOf(c) = 2
        \\let e: f64 = @as(f64, 0x1.8p1)
        \\let Record = struct { value: f32 = -0.0, }
        \\@[extern]
        \\let imported: (f32) -> f64
        \\@[export]
        \\let exported: (x: f64) -> f32 = 1.0
        \\let pending: f64 = 1.0 + 2.0
    );
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    const narrow = try sema.ir.internType(.{ .float = 32 });
    const wide = try sema.ir.internType(.{ .float = 64 });
    const native = try sema.ir.internType(.{ .float = Ir.native_float_bits });
    const expected = [_]Ir.TypeId{ narrow, narrow, native, native, wide };
    for ([_][]const u8{ "a", "b", "c", "d", "e" }, expected) |name, ty| {
        const entry = sema.getEntry(module.lookup(name).?).?;
        try std.testing.expectEqual(Status.constant_checked, entry.status);
        try std.testing.expectEqual(ty, entry.type_id.?);
        try std.testing.expect(sema.ir.getConstant(entry.constant.?).?.value == .float_bits);
    }
    const zero = sema.getEntry(module.lookup("a").?).?.constant.?;
    try std.testing.expectEqual(@as(u64, 0x80000000), sema.ir.getConstant(zero).?.value.float_bits);
    const record = sema.getEntry(module.lookup("Record").?).?.alias_type.?;
    try std.testing.expectEqual(zero, sema.ir.getType(record).?.record.fields[0].default.?);
    try std.testing.expectEqual(Status.external, sema.getEntry(module.lookup("imported").?).?.status);
    try std.testing.expectEqual(Status.signature_only, sema.getEntry(module.lookup("exported").?).?.status);
    try std.testing.expect(sema.getEntry(module.lookup("pending").?).?.constant == null);
    try sema.ir.verify();
}

test "float globals defaults and diagnostics survive allocation failure" {
    for ([_][]const u8{
        "let x: f32 = 0b1_1000\nlet y = -0.0\nlet R = struct { value: f64 = 1.5, }",
        "let x: f32 = 3.5e38",
        "let x: f64 = 1e309",
        "let x: f32 = @as(f64, 1.5)",
    }) |source| try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
}

test "export ABI integer widths are a finite allowlist for parameters and results" {
    for ([_]std.builtin.Signedness{ .signed, .unsigned }) |signedness| {
        for (0..130) |bits| {
            const ty: Ir.Type = .{ .integer = .{ .signedness = signedness, .bits = @intCast(bits) } };
            const allowed = bits == 8 or bits == 16 or bits == 32 or bits == 64;
            try std.testing.expectEqual(allowed, foreignScalar(ty, false));
            try std.testing.expectEqual(allowed, foreignScalar(ty, true));
        }
    }
    for ([_]u16{ 16, 32, 64, 80, 128 }) |bits| {
        try std.testing.expectEqual(bits == 32 or bits == 64, foreignScalar(.{ .float = bits }, false));
        try std.testing.expectEqual(bits == 32 or bits == 64, foreignScalar(.{ .float = bits }, true));
    }
    try std.testing.expect(foreignScalar(.boolean, false));
    try std.testing.expect(foreignScalar(.boolean, true));
    try std.testing.expect(!foreignScalar(.void, false));
    try std.testing.expect(foreignScalar(.void, true));
    try std.testing.expect(!foreignScalar(.string, false));
    try std.testing.expect(!foreignScalar(.string, true));
    try std.testing.expect(!foreignScalar(.rune, false));
    try std.testing.expect(!foreignScalar(.rune, true));
}

test "rune annotations aliases and immutable globals preserve scalar constants" {
    const source = "let inferred = 'é'\nlet annotated: Rune = '😀'\nlet escaped = @as(rune, '\\xE9')\nlet nested = @as(Rune, @as(rune, '\\u{10FFFF}'))\nlet Rune = rune\nlet zero: rune = '\\0'";
    var module = try Module.init(std.testing.allocator, "rune-globals.nov", source);
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    const rune = try sema.ir.internType(.rune);
    for ([_]struct { name: []const u8, value: u32 }{
        .{ .name = "inferred", .value = 0xe9 },
        .{ .name = "annotated", .value = 0x1f600 },
        .{ .name = "escaped", .value = 0xe9 },
        .{ .name = "nested", .value = 0x10ffff },
        .{ .name = "zero", .value = 0 },
    }) |case| {
        const entry = sema.getEntry(module.lookup(case.name).?).?;
        try std.testing.expectEqual(Status.constant_checked, entry.status);
        try std.testing.expectEqual(rune, entry.type_id.?);
        try std.testing.expectEqual(case.value, sema.ir.getConstant(entry.constant.?).?.value.rune);
    }
    try sema.ir.verify();
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
}

test "rune globals reject conversions malformed scalars and foreign ABI use" {
    for ([_]struct { source: []const u8, tag: Module.Diagnostic.Tag }{
        .{ .source = "let value: rune = 97", .tag = .literal_type_mismatch },
        .{ .source = "let value = @as(rune, 97)", .tag = .literal_type_mismatch },
        .{ .source = "let value: rune = \"a\"", .tag = .literal_type_mismatch },
        .{ .source = "let value: u32 = 'a'", .tag = .literal_type_mismatch },
        .{ .source = "let value = 'ab'", .tag = .invalid_literal },
        .{ .source = "let value = '\\u{DFFF}'", .tag = .invalid_literal },
        .{ .source = "@[extern]\nlet external: (rune) -> rune", .tag = .invalid_extern_signature },
        .{ .source = "@[export]\nlet exported: (x: rune) -> rune = x", .tag = .invalid_export_signature },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "rune-global-error.nov", case.source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{case.source});
    }
}

test "export ABI validates resolved aliases native integers and unused signatures" {
    for ([_][]const u8{ "bool", "i8", "u8", "i16", "u16", "i32", "u32", "i64", "u64", "int", "uint" }) |ty| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let Alias = {s}\n@[export]\nlet identity: (x: Alias) -> Alias = x", .{ty});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "abi.nov", source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
    }
    for ([_][]const u8{ "i128", "u128", "str", "rune", "[]i32", "() -> i32", "R", "E" }) |ty| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let R = struct {{ x: i32, }}\nlet E = enum {{ a, }}\n@[export]\nlet unused: (x: {s}) -> {s} = x", .{ ty, ty });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "abi.nov", source);
        defer module.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.source.ast.errors.len);
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_export_signature, module.diagnostics.items[0].tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
    for ([_][]const u8{
        "@[export]\nlet bad: (x: void) = {}",
        "@[export]\nlet bad: () -> str = \"text\"",
        "@[export]\nlet bad: () -> i128 = 0",
        "@[export]\nlet bad: () -> () = {}",
    }) |bad| {
        var rejected = try Module.init(std.testing.allocator, "result-abi.nov", bad);
        defer rejected.deinit();
        var checked = try analyzeAnnotations(&rejected);
        defer checked.deinit();
        try std.testing.expect(rejected.hasErrors());
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{bad});
    }
    const source = "@[export]\nlet unit: () = {}\n@[export]\n@[noreturn]\nlet stop: () = loop {}";
    var module = try Module.init(std.testing.allocator, "abi.nov", source);
    defer module.deinit();
    var sema = try analyzeFunctions(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
}

fn testExportSpecializationOwnership(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "export-specializations.nov",
        \\@[export("owned_symbol")]
        \\let exported: () = {}
        \\let G: (T: type) -> type = struct {
        \\    value: T,
        \\    let method: () = {}
        \\}
        \\let Concrete = G(i32)
    );
    defer module.deinit();
    const original_count = module.declarations.items.len;
    for (0..2) |_| {
        var sema = analyzeAnnotations(&module) catch |err| {
            try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
            return err;
        };
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expect(module.declarations.items.len > original_count);
        for (module.declarations.items[original_count..]) |declaration| {
            try std.testing.expect(declaration.concrete_type != null);
            try std.testing.expect(declaration.export_name == null);
        }
        try std.testing.expectEqualStrings("owned_symbol", module.getDeclaration(module.lookup("exported").?).?.export_name.?);
    }
    module.clearSpecializations();
    try std.testing.expectEqual(original_count, module.declarations.items.len);
    try std.testing.expectEqualStrings("owned_symbol", module.getDeclaration(module.lookup("exported").?).?.export_name.?);
}

test "export ownership survives repeated generic specialization clearing and OOM" {
    try testExportSpecializationOwnership(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testExportSpecializationOwnership, .{});
}

fn testExportDuplicates(allocator: std.mem.Allocator) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/app/root.nov", "let imported = @import(\"lib.nov\")\n@[export(\"shared_symbol\")]\nlet first: () = {}");
    const imported = try comp.addSource("/app/lib.nov", "@[export(\"shared_symbol\")]\nlet second: () = {}");
    const module = comp.getModule(root).?;
    const local = module.lookup("imported").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = local }).?, .target = imported, .named = false, .span = module.getDeclaration(local).?.name_span });
    var sema = analyzeCompilation(&comp) catch |err| {
        for (comp.modules.items) |m| try std.testing.expectEqual(@as(usize, 0), m.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    const diagnostic = comp.getModule(imported).?.diagnostics.items[0];
    try std.testing.expectEqual(Module.Diagnostic.Tag.duplicate_export_name, diagnostic.tag);
    try std.testing.expectEqual(imported, diagnostic.span.source);
    try std.testing.expectEqual(root, diagnostic.related.?.source);
    var rendered = std.Io.Writer.Allocating.init(allocator);
    defer rendered.deinit();
    Diagnostics.renderCompilation(&comp, &rendered.writer) catch return error.OutOfMemory;
    try std.testing.expect(std.mem.indexOf(u8, rendered.written(), "/app/lib.nov:2:") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered.written(), "/app/root.nov:3:") != null);
}

test "export duplicates across imported sources render qualified related spans and roll back OOM" {
    try testExportDuplicates(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testExportDuplicates, .{});
    const source = "@[export(\"shared_symbol\")]\nlet first: () = {}\n@[export(\"shared_symbol\")]\nlet second: () = {}";
    var module = try Module.init(std.testing.allocator, "duplicate.nov", source);
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expectEqual(Module.Diagnostic.Tag.duplicate_export_name, module.diagnostics.items[0].tag);
    try std.testing.expect(module.diagnostics.items[0].related != null);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
}

test "annotated scalar ascriptions match inferred pairs and preserve plain literal groups" {
    const source =
        \\let inferred_bool = @as(Flag, @as(bool, true))
        \\let annotated_bool: Flag = @as(bool, @as(Flag, true))
        \\let inferred_int = @as(Count, @as(int, -42))
        \\let annotated_int: int = @as(Count, @as(int, -42))
        \\let inferred_string = @as(Text, @as(str, "hé\0"))
        \\let annotated_string: Text = @as(str, @as(Text, "hé\0"))
        \\let grouped_bool: bool = {{true}}
        \\let grouped_int: int = -{{42}}
        \\let grouped_string: str = {{"hé\0"}}
        \\let Flag = bool
        \\let Count = int
        \\let Text = str
    ;
    var module = try Module.init(std.testing.allocator, "annotated-as.nov", source);
    var sema = analyzeAnnotations(&module) catch |err| {
        module.deinit();
        return err;
    };
    const failed = module.hasErrors();
    module.deinit();
    defer sema.deinit();
    try std.testing.expect(!failed);
    for (sema.entries[0..9]) |entry| try std.testing.expectEqual(Status.constant_checked, entry.status);
    for (0..3) |i| {
        const inferred = sema.entries[2 * i];
        const annotated = sema.entries[2 * i + 1];
        try std.testing.expectEqual(inferred.type_id, annotated.type_id);
        try std.testing.expectEqual(inferred.constant, annotated.constant);
        try std.testing.expectEqual(inferred.constant, sema.entries[6 + i].constant);
    }
    try std.testing.expectEqualStrings("hé\x00", sema.ir.getConstant(sema.entries[5].constant.?).?.value.string);
    try sema.ir.verify();
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
}

test "annotated scalar ascriptions diagnose declared and nested mismatches bounds and interpolation" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .source = "let n: uint = @as(int, 1)", .tag = .expression_type_mismatch },
        .{ .source = "let n: uint = @as(int, @as(uint, 1))", .tag = .expression_type_mismatch },
        .{ .source = "let n: uint = @as(uint, @as(int, 1))", .tag = .expression_type_mismatch },
        .{ .source = "let s: str = @as(bool, true)", .tag = .expression_type_mismatch },
        .{ .source = "let n: i8 = @as(i8, 128)", .tag = .literal_out_of_range },
        .{ .source = "let n: u8 = @as(u8, @as(u8, -1))", .tag = .literal_out_of_range },
        .{ .source = "let n: int = @as(int, false)", .tag = .literal_type_mismatch },
        .{ .source = "let s: str = @as(str, @as(str, \"{true}\"))", .tag = .unsupported_global_interpolation },
        .{ .source = "let s: str = {{\"{true}\"}}", .tag = .unsupported_global_interpolation },
        .{ .source = "let n: int = @as(Missing, 1)", .tag = .unknown_type },
        .{ .source = "let n: int = @as(int)", .tag = .argument_count_mismatch },
    }) |case| {
        var module = try Module.init(std.testing.allocator, "annotated-as-error.nov", case.source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expectEqual(Status.failed, sema.entries[0].status);
        try std.testing.expect(sema.entries[0].constant == null);
        try sema.ir.verify();
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{case.source});
    }
}

test "annotated ascriptions keep general global initialization deferred" {
    for ([_][]const u8{
        "let n: int = @as(int, 1 + 2)",
        "let n: int = @as(int, {1})",
        "let n: int = @as(int, missing())",
        "let n: int = @as(int, {@println(true)\n1})",
        "let n: int = @as(int, other)\nlet other: int = 1",
        "let a: []int = @as([]int, [1])",
        "let u: void = @as(void, {})",
        "let f: Fn = @as(Fn, other)\nlet Fn = () -> int\nlet other: () -> int = 1",
        "let mut n: int = @as(int, 1)",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "annotated-as-deferred.nov", source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expectEqual(Status.deferred, sema.entries[0].status);
        try std.testing.expect(sema.entries[0].constant == null);
        try sema.ir.verify();
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
}

test "inferred globals own canonical scalar constants and keep aliases distinct" {
    var module = try Module.init(std.testing.allocator, "globals.nov", "let yes = true\nlet no = @as(bool, @as(bool, false))\nlet text = \"hé\\0\\{ok\\}\"\n" ++
        "let wrapped = @as(str, \"owned\")\nlet number = @as(Count, @as(int, -42))\nlet Count = int\nlet pending = 42\nlet chain = yes\nlet block = {true}\nlet mut mutable = true");
    var sema = analyzeAnnotations(&module) catch |err| {
        module.deinit();
        return err;
    };
    const errors = module.hasErrors();
    module.deinit();
    defer sema.deinit();
    try std.testing.expect(!errors);
    for (sema.entries[0..5]) |entry| {
        try std.testing.expectEqual(Status.constant_checked, entry.status);
        try std.testing.expectEqual(entry.type_id.?, sema.ir.getConstant(entry.constant.?).?.ty);
    }
    try std.testing.expectEqualStrings("hé\x00{ok}", sema.ir.getConstant(sema.entries[2].constant.?).?.value.string);
    try std.testing.expectEqualStrings("owned", sema.ir.getConstant(sema.entries[3].constant.?).?.value.string);
    try std.testing.expectEqual(@as(i128, -42), sema.ir.getConstant(sema.entries[4].constant.?).?.value.signed_integer);
    try std.testing.expectEqual(sema.entries[4].type_id, sema.entries[5].alias_type);
    try std.testing.expectEqual(Status.type_alias, sema.entries[5].status);
    try std.testing.expectEqual(Status.constant_checked, sema.entries[6].status);
    try std.testing.expectEqual(sema.entries[4].type_id, sema.entries[6].type_id);
    for (sema.entries[7..9]) |entry| {
        try std.testing.expectEqual(Status.deferred, entry.status);
        try std.testing.expect(entry.type_id == null and entry.constant == null);
    }
    const mutable = sema.entries[9];
    try std.testing.expectEqual(Status.deferred, mutable.status);
    try std.testing.expect(sema.ir.getType(mutable.type_id.?).? == .boolean);
    try std.testing.expect(mutable.constant == null);
    try sema.ir.verify();
}

test "inferred global ascriptions diagnose exact types bounds arity and interpolation" {
    const Case = struct { expression: []const u8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .expression = "@as(i8, 128)", .tag = .literal_out_of_range },
        .{ .expression = "@as(u8, -1)", .tag = .literal_out_of_range },
        .{ .expression = "@as(int, @as(uint, 1))", .tag = .expression_type_mismatch },
        .{ .expression = "@as(bool, @as(str, \"x\"))", .tag = .expression_type_mismatch },
        .{ .expression = "@as(int, true)", .tag = .literal_type_mismatch },
        .{ .expression = "@as(bool, 1)", .tag = .literal_type_mismatch },
        .{ .expression = "@as(str, false)", .tag = .literal_type_mismatch },
        .{ .expression = "@as(Unknown, 1)", .tag = .unknown_type },
        .{ .expression = "@as(true, 1)", .tag = .not_a_type },
        .{ .expression = "@as()", .tag = .argument_count_mismatch },
        .{ .expression = "@as(int)", .tag = .argument_count_mismatch },
        .{ .expression = "@as(int, 1, 2)", .tag = .argument_count_mismatch },
        .{ .expression = "\"{true}\"", .tag = .unsupported_global_interpolation },
        .{ .expression = "@as(str, \"{true}\")", .tag = .unsupported_global_interpolation },
        .{ .expression = "\"\\xff\"", .tag = .invalid_literal },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let value = {s}", .{case.expression});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "invalid-global.nov", source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expectEqual(Status.failed, sema.entries[0].status);
        try std.testing.expect(sema.entries[0].constant == null);
        try sema.ir.verify();
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
}

test "inferred global constants clean up on every allocation failure" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{"let yes = true\nlet text = @as(str, \"hé\\0\")\nlet n = @as(Count, @as(int, -42))\nlet Count = int"});
}

test "defaulted global integers check native bounds without overriding explicit contexts" {
    const minimum: i128 = -(@as(i128, 1) << (Ir.native_pointer_bits - 1));
    const maximum: i128 = -minimum - 1;
    for ([_]i128{ minimum, maximum, minimum - 1, maximum + 1 }) |value| {
        const valid = value >= minimum and value <= maximum;
        const source = try std.fmt.allocPrint(std.testing.allocator, "let value = {d}", .{value});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "default-global-bound.nov", source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expectEqual(if (valid) Status.constant_checked else Status.failed, sema.entries[0].status);
        try std.testing.expectEqual(Ir.Type.Integer{ .signedness = .signed, .bits = Ir.native_pointer_bits }, sema.ir.getType(sema.entries[0].type_id.?).?.integer);
        if (valid) {
            try std.testing.expect(!module.hasErrors());
            try std.testing.expectEqual(value, sema.ir.getConstant(sema.entries[0].constant.?).?.value.signed_integer);
        } else {
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.literal_out_of_range, module.diagnostics.items[0].tag);
            const spelling = try std.fmt.allocPrint(std.testing.allocator, "{d}", .{value});
            defer std.testing.allocator.free(spelling);
            try std.testing.expectEqualStrings(spelling, module.sourceSlice(module.diagnostics.items[0].span).?);
            try std.testing.expect(sema.entries[0].constant == null);
        }
        try sema.ir.verify();
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
    const source =
        "let zero = 0\nlet hex = 0xff\nlet negative = -{{42}}\nlet tiny: i8 = 127\n" ++
        "let byte = @as(u8, 255)\nlet huge: i128 = 170141183460469231731687303715884105727\n" ++
        "let wide = @as(u128, 340282366920938463463374607431768211455)\n" ++
        "let min = @as(i128, -{170141183460469231731687303715884105728})";
    var module = try Module.init(std.testing.allocator, "global-contexts.nov", source);
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    for (sema.entries) |entry| try std.testing.expectEqual(Status.constant_checked, entry.status);
    try std.testing.expectEqual(sema.entries[0].type_id, sema.entries[1].type_id);
    try std.testing.expectEqual(sema.entries[0].type_id, sema.entries[2].type_id);
    try std.testing.expectEqual(@as(i128, -42), sema.ir.getConstant(sema.entries[2].constant.?).?.value.signed_integer);
    try std.testing.expectEqual(@as(u16, 8), sema.ir.getType(sema.entries[3].type_id.?).?.integer.bits);
    try std.testing.expectEqual(std.builtin.Signedness.unsigned, sema.ir.getType(sema.entries[4].type_id.?).?.integer.signedness);
    try std.testing.expectEqual(@as(u16, 128), sema.ir.getType(sema.entries[5].type_id.?).?.integer.bits);
    try std.testing.expectEqual(std.math.maxInt(u128), sema.ir.getConstant(sema.entries[6].constant.?).?.value.unsigned_integer);
    try std.testing.expectEqual(std.math.minInt(i128), sema.ir.getConstant(sema.entries[7].constant.?).?.value.signed_integer);
    try sema.ir.verify();
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
}

test "unconstrained float globals never acquire the default integer type" {
    for ([_][]const u8{ "1.5", "-1.5", "-{1.5}", "1e3", "0x1p2" }) |expression| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let value = {s}", .{expression});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "float-global.nov", source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        try std.testing.expectEqual(Status.constant_checked, sema.entries[0].status);
        try std.testing.expectEqual(Ir.native_float_bits, sema.ir.getType(sema.entries[0].type_id.?).?.float);
        try std.testing.expect(sema.ir.getConstant(sema.entries[0].constant.?).?.value == .float_bits);
        try sema.ir.verify();
    }
}

test "native aliases check literal boundaries alongside defaulted globals" {
    const signed_min: i128 = std.math.minInt(isize);
    const signed_max: i128 = std.math.maxInt(isize);
    const unsigned_max: u128 = std.math.maxInt(usize);
    const Case = struct { name: []const u8, value: i128, valid: bool };
    for ([_]Case{
        .{ .name = "int", .value = signed_min, .valid = true },
        .{ .name = "int", .value = signed_max, .valid = true },
        .{ .name = "int", .value = signed_min - 1, .valid = false },
        .{ .name = "int", .value = signed_max + 1, .valid = false },
        .{ .name = "uint", .value = @intCast(unsigned_max), .valid = true },
        .{ .name = "uint", .value = @intCast(unsigned_max + 1), .valid = false },
        .{ .name = "uint", .value = -1, .valid = false },
        .{ .name = "uint", .value = 0, .valid = true },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let value: {s} = {d}\nlet pending = 42", .{ case.name, case.value });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "native.nov", source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expectEqual(if (case.valid) Status.constant_checked else Status.failed, sema.entries[0].status);
        try std.testing.expectEqual(Status.constant_checked, sema.entries[1].status);
        try std.testing.expectEqual(Ir.Type.Integer{ .signedness = .signed, .bits = Ir.native_pointer_bits }, sema.ir.getType(sema.entries[1].type_id.?).?.integer);
        if (case.valid) {
            const constant = sema.ir.getConstant(sema.entries[0].constant.?).?;
            try std.testing.expectEqual(Ir.native_pointer_bits, sema.ir.getType(constant.ty).?.integer.bits);
            if (case.name[0] == 'i') {
                try std.testing.expectEqual(case.value, constant.value.signed_integer);
            } else {
                try std.testing.expectEqual(@as(u128, @intCast(case.value)), constant.value.unsigned_integer);
            }
            try std.testing.expect(!module.hasErrors());
        } else {
            try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
            try std.testing.expectEqual(Module.Diagnostic.Tag.literal_out_of_range, module.diagnostics.items[0].tag);
            try std.testing.expectEqualStrings(case.name, module.sourceSlice(module.diagnostics.items[0].related.?).?);
        }
        try sema.ir.verify();
    }
}

test "explicit annotations check literals and preserve integer boundaries" {
    var module = try Module.init(std.testing.allocator, "literals.nov", "let small: i8 = -128\nlet byte: u8 = 0xff\nlet binary: i32 = 0b10\nlet octal: i32 = 0o10\nlet separated: i32 = 1_000\n" ++
        "let minimum: i128 = -170141183460469231731687303715884105728\nlet maximum: u128 = 340282366920938463463374607431768211455\n" ++
        "let yes: bool = {true}\nlet no: bool = false\nlet grouped: i32 = {{42}}");
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    for (sema.entries) |entry| try std.testing.expectEqual(Status.constant_checked, entry.status);
    const small = sema.ir.getConstant(sema.getEntry(module.lookup("small").?).?.constant.?).?;
    try std.testing.expectEqual(@as(i128, -128), small.value.signed_integer);
    try std.testing.expectEqual(@as(u128, 255), sema.ir.getConstant(sema.getEntry(module.lookup("byte").?).?.constant.?).?.value.unsigned_integer);
    try std.testing.expectEqual(@as(i128, 1000), sema.ir.getConstant(sema.getEntry(module.lookup("separated").?).?.constant.?).?.value.signed_integer);
    try std.testing.expectEqual(std.math.minInt(i128), sema.ir.getConstant(sema.getEntry(module.lookup("minimum").?).?.constant.?).?.value.signed_integer);
    try std.testing.expectEqual(std.math.maxInt(u128), sema.ir.getConstant(sema.getEntry(module.lookup("maximum").?).?.constant.?).?.value.unsigned_integer);
    try std.testing.expect(sema.ir.getConstant(sema.getEntry(module.lookup("yes").?).?.constant.?).?.value.boolean);
    try std.testing.expect(sema.getEntry(@fromBackingInt(@intCast(999))) == null);
    try sema.ir.verify();
}

test "range and type errors have literal and annotation locations" {
    const Case = struct { source: []const u8, tag: Module.Diagnostic.Tag, literal: []const u8 };
    const cases = [_]Case{
        .{ .source = "let x: i8 = 128", .tag = .literal_out_of_range, .literal = "128" },
        .{ .source = "let x: i8 = -129", .tag = .literal_out_of_range, .literal = "-129" },
        .{ .source = "let x: u8 = 256", .tag = .literal_out_of_range, .literal = "256" },
        .{ .source = "let x: u8 = -1", .tag = .literal_out_of_range, .literal = "-1" },
        .{ .source = "let x: u128 = 0x100000000000000000000000000000000", .tag = .literal_out_of_range, .literal = "0x100000000000000000000000000000000" },
        .{ .source = "let x: i128 = -0x80000000000000000000000000000001", .tag = .literal_out_of_range, .literal = "-0x80000000000000000000000000000001" },
        .{ .source = "let x: i128 = 170141183460469231731687303715884105728", .tag = .literal_out_of_range, .literal = "170141183460469231731687303715884105728" },
        .{ .source = "let x: i128 = -170141183460469231731687303715884105729", .tag = .literal_out_of_range, .literal = "-170141183460469231731687303715884105729" },
        .{ .source = "let x: u128 = 340282366920938463463374607431768211456", .tag = .literal_out_of_range, .literal = "340282366920938463463374607431768211456" },
        .{ .source = "let x: bool = 340282366920938463463374607431768211456", .tag = .literal_type_mismatch, .literal = "340282366920938463463374607431768211456" },
        .{ .source = "let x: void = 340282366920938463463374607431768211456", .tag = .literal_type_mismatch, .literal = "340282366920938463463374607431768211456" },
        .{ .source = "let x: bool = 1", .tag = .literal_type_mismatch, .literal = "1" },
        .{ .source = "let x: i32 = true", .tag = .literal_type_mismatch, .literal = "true" },
        .{ .source = "let x: void = 1", .tag = .literal_type_mismatch, .literal = "1" },
    };
    for (cases) |case| {
        var module = try Module.init(std.testing.allocator, "invalid.nov", case.source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(case.tag, diagnostic.tag);
        try std.testing.expectEqualStrings(case.literal, module.sourceSlice(diagnostic.span).?);
        try std.testing.expect(diagnostic.related != null);
        try std.testing.expectEqual(Status.failed, sema.entries[0].status);
        try std.testing.expect(sema.entries[0].constant == null);
        try sema.ir.verify();
    }
}

test "large integer spellings canonicalize across bases and separators" {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const maximum = std.math.maxInt(u128);
    try source.writer.print("let decimal: u128 = {d}\nlet hex: u128 = 0x{x}\nlet binary: u128 = 0b{b}\nlet octal: u128 = 0o{o}\n", .{ maximum, maximum, maximum, maximum });
    try source.writer.writeAll("let separated: u128 = 0xFFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF\nlet minimum: i128 = -0x8000_0000_0000_0000_0000_0000_0000_0000");
    var module = try Module.init(std.testing.allocator, "bases.nov", source.written());
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    for (sema.entries[0..5]) |entry| {
        try std.testing.expectEqual(Status.constant_checked, entry.status);
        try std.testing.expectEqual(sema.entries[0].constant, entry.constant);
    }
    try std.testing.expectEqual(std.math.minInt(i128), sema.ir.getConstant(sema.entries[5].constant.?).?.value.signed_integer);
    try sema.ir.verify();
}

test "signatures and literal globals resolve while bodies and computations stay deferred" {
    var module = try Module.init(std.testing.allocator, "deferred.nov", "let add: (a: i32, b: i32) -> i32 = missing(a, b)\nlet main: () = {}\nlet pending = 123\nlet expression: i32 = 1 + 2\nlet storage: i32");
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    const add = sema.getEntry(module.lookup("add").?).?;
    try std.testing.expectEqual(Status.signature_only, add.status);
    const signature = sema.ir.getType(add.type_id.?).?.function;
    try std.testing.expectEqual(@as(usize, 2), signature.params.len);
    try std.testing.expectEqual(signature.result, signature.params[0]);
    try std.testing.expectEqual(Status.signature_only, sema.getEntry(module.lookup("main").?).?.status);
    const pending = sema.getEntry(module.lookup("pending").?).?;
    try std.testing.expectEqual(Status.constant_checked, pending.status);
    try std.testing.expectEqual(@as(i128, 123), sema.ir.getConstant(pending.constant.?).?.value.signed_integer);
    try std.testing.expectEqual(Status.deferred, sema.getEntry(module.lookup("expression").?).?.status);
    try std.testing.expectEqual(Status.deferred, sema.getEntry(module.lookup("storage").?).?.status);
}

test "record 128 bit literal defaults preserve exact limits aliases and source free ownership" {
    const source = "let R=struct{lo:i128=-170141183460469231731687303715884105728,hi:Signed=170141183460469231731687303715884105727,top:Unsigned=340282366920938463463374607431768211455,}\nlet Signed=i128\nlet Unsigned=u128";
    var sema = blk: {
        var module = try Module.init(std.testing.allocator, "wide-defaults.nov", source);
        defer module.deinit();
        var result = try analyzeAnnotations(&module);
        errdefer result.deinit();
        try std.testing.expect(!module.hasErrors());
        break :blk result;
    };
    defer sema.deinit();
    const fields = sema.ir.getType(sema.entries[0].alias_type.?).?.record.fields;
    try std.testing.expectEqual(@as(usize, 3), fields.len);
    try std.testing.expectEqual(std.math.minInt(i128), sema.ir.getConstant(fields[0].default.?).?.value.signed_integer);
    try std.testing.expectEqual(std.math.maxInt(i128), sema.ir.getConstant(fields[1].default.?).?.value.signed_integer);
    try std.testing.expectEqual(std.math.maxInt(u128), sema.ir.getConstant(fields[2].default.?).?.value.unsigned_integer);
    try sema.ir.verify();
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
}

test "record 128 bit defaults retain literal bounds and arrays retain semantic widths" {
    for ([_]struct { ty: []const u8, literal: []const u8 }{
        .{ .ty = "i128", .literal = "170141183460469231731687303715884105728" },
        .{ .ty = "i128", .literal = "-170141183460469231731687303715884105729" },
        .{ .ty = "u128", .literal = "340282366920938463463374607431768211456" },
        .{ .ty = "u128", .literal = "-1" },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let Wide={s}\nlet R=struct{{x:Wide={s},}}", .{ case.ty, case.literal });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "wide-bounds.nov", source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(Module.Diagnostic.Tag.literal_out_of_range, diagnostic.tag);
        try std.testing.expectEqualStrings(case.literal, module.sourceSlice(diagnostic.span).?);
        try std.testing.expectEqualStrings("x", module.sourceSlice(diagnostic.related.?).?);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
    for ([_][]const u8{ "let f:(a:[]i128)={}", "let R=struct{x:[]u128,}" }) |source| {
        var module = try Module.init(std.testing.allocator, "wide-array.nov", source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
    }
}

test "invalid annotations and unsupported literals never become checked constants" {
    for ([_][]const u8{
        "let x: Unknown = 1",
        "let x: f16 = 1",
        "let f: (x: i32, x: i32) -> i32 = 1",
        "let x: i32 = 1e",
        "let x: i32 = 1.0",
        "let x: i32 = 'a'",
        "let x: bool = \"true\"",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "unsupported.nov", source);
        defer module.deinit();
        try std.testing.expect(!module.hasErrors());
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expect(module.hasErrors());
        try std.testing.expectEqual(Status.failed, sema.entries[0].status);
        try std.testing.expect(sema.entries[0].constant == null);
        try sema.ir.verify();
    }
}

test "empty labeled and multistatement blocks stay deferred" {
    var module = try Module.init(std.testing.allocator, "blocks.nov", "let empty: void = {}\nlet labeled: i32 = label: {42}\nlet many: i32 = {1\n2}");
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    try std.testing.expect(!module.hasErrors());
    for (sema.entries) |entry| {
        try std.testing.expectEqual(Status.deferred, entry.status);
        try std.testing.expect(entry.constant == null);
    }
}

test "typed results retain no borrowed module storage" {
    var module = try Module.init(std.testing.allocator, "owned.nov", "let x: i32 = 42\nlet f: (i32) -> bool = unknown");
    var sema = analyzeAnnotations(&module) catch |err| {
        module.deinit();
        return err;
    };
    module.deinit();
    defer sema.deinit();
    try std.testing.expectEqual(@as(i128, 42), sema.ir.getConstant(sema.entries[0].constant.?).?.value.signed_integer);
    try std.testing.expectEqual(@as(usize, 1), sema.ir.getType(sema.entries[1].type_id.?).?.function.params.len);
    try sema.ir.verify();
}

test "annotation analysis refuses modules with syntax or collection errors" {
    for ([_][]const u8{ "let broken =", "let a = 1\nlet a = 2" }) |source| {
        var module = try Module.init(std.testing.allocator, "invalid.nov", source);
        defer module.deinit();
        const count = module.diagnostics.items.len;
        try std.testing.expectError(error.InvalidModule, analyzeAnnotations(&module));
        try std.testing.expectEqual(count, module.diagnostics.items.len);
    }
}

test "literal diagnostics render the actual value and annotation" {
    var module = try Module.init(std.testing.allocator, "range.nov", "let value: i8 = -129");
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    var output = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer output.deinit();
    try Diagnostics.renderModule(&module, &output.writer);
    try std.testing.expectEqualStrings(
        "range.nov:1:17: error: integer literal does not fit the annotated type\nlet value: i8 = -129\n                ^~~~\n" ++
            "range.nov:1:12: note: type annotation here\nlet value: i8 = -129\n           ^~\n",
        output.written(),
    );
}

fn testAllocationFailures(allocator: std.mem.Allocator, source: []const u8) !void {
    var module = try Module.init(allocator, "oom.nov", source);
    defer module.deinit();
    var sema = analyzeAnnotations(&module) catch |err| {
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try sema.ir.verify();
}

test "annotation analysis owns its storage and rolls back diagnostics on allocation failure" {
    for ([_][]const u8{
        "",
        "let x: i32 = 42\nlet y: bool = false",
        "let f: (a: i32, callback: () -> bool) -> i32 = a",
        "let x: i8 = 128\nlet bad: Unknown = 1",
        "let f: (x: void, x: i32) -> bool = true",
    }) |source| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
}

test "extern ABI accepts scalar aliases and leaves bodyless signatures external" {
    for ([_][]const u8{ "bool", "i8", "u8", "i16", "u16", "i32", "u32", "i64", "u64", "int", "uint" }) |ty| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let Alias = {s}\n@[extern]\nlet foreign: (x: Alias) -> Alias\n@[noreturn]\n@[extern]\nlet stop: ()", .{ty});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "extern-abi.nov", source);
        defer module.deinit();
        var sema = try analyzeFunctions(&module);
        defer sema.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expectEqual(Status.external, sema.getEntry(module.lookup("foreign").?).?.status);
        try std.testing.expectEqual(Status.external, sema.getEntry(module.lookup("stop").?).?.status);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
    for ([_][]const u8{ "i128", "u128", "str", "rune", "[]i32", "() -> i32", "R", "E" }) |ty| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let R = struct {{ x: i32, }}\nlet E = enum {{ a, }}\n@[extern]\nlet foreign: (x: {s}) -> {s}", .{ ty, ty });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "extern-abi.nov", source);
        defer module.deinit();
        var sema = try analyzeAnnotations(&module);
        defer sema.deinit();
        try std.testing.expectEqual(Module.Diagnostic.Tag.invalid_extern_signature, module.diagnostics.items[0].tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{source});
    }
}

fn testForeignSymbols(allocator: std.mem.Allocator, first: []const u8, second: []const u8, expected: ?Module.Diagnostic.Tag, separate: bool) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const source = try std.fmt.allocPrint(allocator, "{s}\n{s}", .{ first, if (separate) "" else second });
    defer allocator.free(source);
    const root = try comp.addSource("/app/first.nov", source);
    const other = if (separate) try comp.addSource("/app/second.nov", second) else root;
    var sema = analyzeCompilation(&comp) catch |err| {
        for (comp.modules.items) |module| try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    if (expected) |tag| {
        const module = comp.getModule(other).?;
        try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(tag, diagnostic.tag);
        try std.testing.expectEqual(root, diagnostic.related.?.source);
        try std.testing.expectEqual(other, diagnostic.span.source);
        var rendered = std.Io.Writer.Allocating.init(allocator);
        defer rendered.deinit();
        Diagnostics.renderCompilation(&comp, &rendered.writer) catch return error.OutOfMemory;
        try std.testing.expect(std.mem.indexOf(u8, rendered.written(), "/app/first.nov:") != null);
        if (separate) try std.testing.expect(std.mem.indexOf(u8, rendered.written(), "/app/second.nov:") != null);
    } else try std.testing.expect(!comp.hasErrors());
}

fn testDisabledRequest(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "disabled-request.nov", "@[test]\nlet sample: () = {}");
    defer module.deinit();
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    const id = module.lookup("sample").?;
    try std.testing.expectEqual(Status.ignored, sema.getEntry(id).?.status);
    try std.testing.expectEqual(@as(?Ir.TypeId, null), try sema.requestType(&module, id));
    try std.testing.expectEqual(Module.Diagnostic.Tag.test_not_callable, module.diagnostics.items[0].tag);
    try std.testing.expectEqual(Status.ignored, sema.getEntry(id).?.status);
}

test "disabled test type requests fail without activating entries under OOM" {
    try testDisabledRequest(std.testing.allocator);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testDisabledRequest, .{});
}

test "enabled test signature remains available for its own body check" {
    var module = try Module.init(std.testing.allocator, "enabled-request.nov", "@[test]\nlet sample: () = {}");
    defer module.deinit();
    module.tests_enabled = true;
    var sema = try analyzeAnnotations(&module);
    defer sema.deinit();
    const id = module.lookup("sample").?;
    try std.testing.expectEqual(Status.signature_only, sema.getEntry(id).?.status);
    try std.testing.expect(try sema.requestType(&module, id) != null);
    try std.testing.expect(!module.hasErrors());
}

test "extern shared symbols compare canonical signatures and noreturn across both sources under OOM" {
    const external = "@[extern(\"shared_symbol\")]\nlet first: (x: i32) -> i32";
    const exported = "@[export(\"shared_symbol\")]\nlet first: (x: i32) -> i32 = x";
    for ([_]bool{ false, true }) |separate| {
        for ([_]struct { first: []const u8, second: []const u8, tag: ?Module.Diagnostic.Tag = null }{
            .{ .first = external, .second = "let Alias = i32\n@[extern(\"shared_symbol\")]\nlet second: (x: Alias) -> Alias" },
            .{ .first = exported, .second = "@[extern(\"shared_symbol\")]\nlet second: (x: i32) -> i32" },
            .{ .first = external, .second = "@[export(\"shared_symbol\")]\nlet second: (x: i32) -> i32 = x" },
            .{ .first = external, .second = "@[extern(\"shared_symbol\")]\nlet second: (x: u32) -> i32", .tag = .conflicting_foreign_signature },
            .{ .first = external, .second = "@[extern(\"shared_symbol\")]\nlet second: (x: i32) -> u32", .tag = .conflicting_foreign_signature },
            .{ .first = exported, .second = "@[extern(\"shared_symbol\")]\nlet second: ()", .tag = .conflicting_foreign_signature },
            .{ .first = "@[noreturn]\n@[extern(\"shared_symbol\")]\nlet first: ()", .second = "@[extern(\"shared_symbol\")]\nlet second: ()", .tag = .conflicting_foreign_signature },
            .{ .first = exported, .second = "@[export(\"shared_symbol\")]\nlet second: (x: i32) -> i32 = x", .tag = .duplicate_export_name },
        }) |case| {
            try testForeignSymbols(std.testing.allocator, case.first, case.second, case.tag, separate);
            try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testForeignSymbols, .{ case.first, case.second, case.tag, separate });
        }
    }
}

fn testCyclicDeclarations(allocator: std.mem.Allocator, first: []const u8, second: []const u8, expected: Module.Diagnostic.Tag) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const first_source = try std.mem.concat(allocator, u8, &.{ "let peer=@import(\"peer.nov\")\nlet self=@import(\"root.nov\")\n", first });
    defer allocator.free(first_source);
    const second_source = try std.mem.concat(allocator, u8, &.{ "let peer=@import(\"root.nov\")\n", second });
    defer allocator.free(second_source);
    const root = try comp.addSource("/cycles/root.nov", first_source);
    const peer = try comp.addSource("/cycles/peer.nov", second_source);
    comp.setRoot(root);
    if (comp.hasErrors()) {
        var diagnostics = std.Io.Writer.Allocating.init(allocator);
        defer diagnostics.deinit();
        try Diagnostics.renderCompilation(&comp, &diagnostics.writer);
        std.debug.print("{s}", .{diagnostics.written()});
    }
    try std.testing.expect(!comp.hasErrors());
    for ([_]struct { source: @import("Source.zig").Id, name: []const u8, target: @import("Source.zig").Id }{
        .{ .source = root, .name = "peer", .target = peer },
        .{ .source = root, .name = "self", .target = root },
        .{ .source = peer, .name = "peer", .target = root },
    }) |edge| {
        const owner = comp.getModule(edge.source).?;
        const local = owner.lookup(edge.name).?;
        try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = edge.source, .local = local }).?, .target = edge.target, .named = false, .span = owner.getDeclaration(local).?.name_span });
    }
    const count = comp.declarations.items.len;
    var sema = @import("Lowering.zig").lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(error.OutOfMemory, err);
        try std.testing.expectEqual(count, comp.declarations.items.len);
        for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try std.testing.expect(comp.hasErrors());
    try std.testing.expect(!sema.lowering_complete);
    var found = false;
    var diagnostics: usize = 0;
    for (comp.modules.items) |owner| for (owner.diagnostics.items) |diagnostic| {
        diagnostics += 1;
        try std.testing.expect(comp.sourceSlice(diagnostic.span) != null);
        if (diagnostic.related) |related| try std.testing.expect(comp.sourceSlice(related) != null);
        if (diagnostic.tag == expected) found = true;
    };
    if (!found) {
        std.debug.print("expected {t} for {s}\n", .{ expected, first });
        for (comp.modules.items) |owner| std.debug.print("{any}\n", .{owner.diagnostics.items});
    }
    try std.testing.expect(found);
    try std.testing.expect(diagnostics <= 16);
    if (expected == .record_layout_cycle) {
        sema.ir.verify() catch |err| {
            if (err == error.OutOfMemory) return err;
            try std.testing.expectEqual(error.CyclicRecordLayout, err);
            return;
        };
        return error.TestExpectedError;
    } else try sema.ir.verify();
}

test "cyclic imports reject self mutual branching type value and generic cycles with bounded diagnostics and OOM" {
    for ([_]struct { first: []const u8, second: []const u8 = "", tag: Module.Diagnostic.Tag }{
        .{ .first = "@[public]\nlet A=self.A", .tag = .value_cycle },
        .{ .first = "@[public]\nlet A=peer.A", .second = "@[public]\nlet A=peer.A", .tag = .value_cycle },
        .{ .first = "@[public]\nlet A=self.A\nlet use:(A)={}", .tag = .type_alias_cycle },
        .{ .first = "@[public]\nlet A=peer.A\nlet use:(A)={}", .second = "@[public]\nlet A=peer.A", .tag = .type_alias_cycle },
        .{ .first = "@[public]\nlet A=(self.A)->self.A", .tag = .type_alias_cycle },
        .{ .first = "@[public]\nlet A=(peer.A)->peer.A", .second = "@[public]\nlet A=(peer.A)->peer.A", .tag = .type_alias_cycle },
        .{ .first = "@[public]\nlet A:(T:type)->type=struct{next:self.A(T),}\nlet use:(A(int))={}", .tag = .generic_cycle },
        .{ .first = "@[public]\nlet A:(T:type)->type=struct{next:peer.A(T),}\nlet use:(A(int))={}", .second = "@[public]\nlet A:(T:type)->type=struct{next:peer.A(T),}", .tag = .generic_cycle },
        .{ .first = "@[public]\nlet A=self.A\nlet main:()={A(1)}", .tag = .value_cycle },
        .{ .first = "@[public]\nlet A=peer.A\nlet main:()={A(1)}", .second = "@[public]\nlet A=peer.A", .tag = .value_cycle },
        .{ .first = "@[public]\nlet A=self.A\nlet use:(A(int))={}", .tag = .value_cycle },
        .{ .first = "@[public]\nlet A=peer.A\nlet use:(A(int))={}", .second = "@[public]\nlet A=peer.A", .tag = .not_a_generic },
        .{ .first = "@[public]\nlet A=@TypeOf(self.f)\n@[public]\nlet f:(x:A)->A=x", .tag = .type_query_limit },
        .{ .first = "@[public]\nlet A=@TypeOf(peer.f)", .second = "@[public]\nlet f:(x:peer.A)->peer.A=x", .tag = .type_query_limit },
        .{ .first = "@[public]\nlet A=struct{next:self.A,}", .tag = .record_layout_cycle },
        .{ .first = "@[public]\nlet A=struct{next:peer.A,}", .second = "@[public]\nlet A=struct{next:peer.A,}", .tag = .record_layout_cycle },
        .{ .first = "let A=peer.Hidden\nlet use:(A)={}", .second = "let Hidden=int", .tag = .unknown_type },
        .{ .first = "let A=peer.hidden\nlet main:()={let x:int=A(1)\n}", .second = "let hidden:(x:`T)->`T=x", .tag = .unresolved_value_type },
    }) |case| {
        try testCyclicDeclarations(std.testing.allocator, case.first, case.second, case.tag);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testCyclicDeclarations, .{ case.first, case.second, case.tag });
    }
}

fn testBranchingTypeQueries(allocator: std.mem.Allocator, source: []const u8, count: usize, cyclic: bool) !void {
    var comp = Compilation.init(allocator);
    defer comp.deinit();
    const root = try comp.addSource("/queries/cycle.nov", source);
    comp.setRoot(root);
    const module = comp.getModule(root).?;
    const self = module.lookup("self").?;
    try comp.imports.append(allocator, .{ .declaration = comp.declaration_ids.get(.{ .source = root, .local = self }).?, .target = root, .named = false, .span = module.getDeclaration(self).?.name_span });
    const declarations = comp.declarations.items.len;
    var sema = analyzeCompilation(&comp) catch |err| {
        try std.testing.expectEqual(error.OutOfMemory, err);
        try std.testing.expectEqual(declarations, comp.declarations.items.len);
        try std.testing.expectEqual(@as(usize, 0), comp.diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), module.diagnostics.items.len);
        return err;
    };
    defer sema.deinit();
    try std.testing.expectEqual(declarations, comp.declarations.items.len);
    if (cyclic) {
        try std.testing.expect(comp.hasErrors());
        try std.testing.expect(module.diagnostics.items.len > 0);
        try std.testing.expect(module.diagnostics.items.len <= count * 2);
        for (module.diagnostics.items) |diagnostic| {
            try std.testing.expectEqual(Module.Diagnostic.Tag.type_query_limit, diagnostic.tag);
            try std.testing.expect(module.sourceSlice(diagnostic.span) != null);
        }
        var rendered = std.Io.Writer.Allocating.init(allocator);
        defer rendered.deinit();
        Diagnostics.renderCompilation(&comp, &rendered.writer) catch return error.OutOfMemory;
        try std.testing.expect(rendered.written().len < count * 1024);
        for (sema.entries) |entry| try std.testing.expect(entry.type_id == null);
    } else {
        try std.testing.expect(!comp.hasErrors());
        var repeated = try analyzeCompilation(&comp);
        defer repeated.deinit();
        try std.testing.expect(!comp.hasErrors());
        try std.testing.expectEqual(sema.ir.types.items.len, repeated.ir.types.items.len);
        for (module.declarations.items, 0..) |decl, i| {
            if (decl.is_namespace) continue;
            const index = sema.entryIndex(module, @fromBackingInt(@intCast(i)));
            const ty = sema.entries[index].type_id.?;
            try std.testing.expectEqual(ty, repeated.entries[index].type_id.?);
            const signature = sema.ir.getType(ty).?.function;
            try std.testing.expectEqual(signature.params[0], signature.result);
        }
        try repeated.ir.verify();
    }
    try sema.ir.verify();
}

test "cyclic imports branching TypeOf rings share failed sibling queries with bounded diagnostics and OOM" {
    const allocator = std.testing.allocator;
    for ([_]usize{ 16, 32 }) |count| {
        for ([_]bool{ true, false }) |cyclic| {
            var source = std.Io.Writer.Allocating.init(allocator);
            defer source.deinit();
            try source.writer.writeAll("let self=@import(\"cycle.nov\")\n");
            for (0..count) |i| {
                if (!cyclic and i + 1 == count) {
                    try source.writer.print("@[public]\nlet f{d}:(x:int)->int=x\n", .{i});
                } else {
                    const next = (i + 1) % count;
                    try source.writer.print("@[public]\nlet f{d}:(x:@TypeOf(self.f{d}))->@TypeOf(self.f{d})=x\n", .{ i, next, next });
                }
            }
            try testBranchingTypeQueries(allocator, source.written(), count, cyclic);
            try TestAllocations.checkAllAllocationFailures(allocator, testBranchingTypeQueries, .{ source.written(), count, cyclic });
        }
    }
}

fn lowerCyclicStandard(allocator: std.mem.Allocator, path: []const u8, lib: []const u8) !Sema {
    var comp = try Compilation.load(allocator, std.testing.io, path, .{ .lib_dir = lib });
    defer comp.deinit();
    try std.testing.expect(!comp.hasErrors());
    const count = comp.declarations.items.len;
    var result = @import("Lowering.zig").lowerCompilation(&comp) catch |err| {
        try std.testing.expectEqual(error.OutOfMemory, err);
        try std.testing.expectEqual(count, comp.declarations.items.len);
        for (comp.modules.items) |owner| try std.testing.expectEqual(@as(usize, 0), owner.diagnostics.items.len);
        return err;
    };
    errdefer result.deinit();
    if (comp.hasErrors()) {
        var diagnostics = std.Io.Writer.Allocating.init(allocator);
        defer diagnostics.deinit();
        try Diagnostics.renderCompilation(&comp, &diagnostics.writer);
        std.debug.print("{s}", .{diagnostics.written()});
    }
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expect(result.lowering_complete);
    const root = comp.getModule(comp.root.?).?;
    const alias = result.entries[result.entryIndex(root, root.lookup("Canonical").?)].alias_type.?;
    try std.testing.expectEqual(alias, result.entries[result.entryIndex(root, root.lookup("Relative").?)].alias_type.?);
    const option = result.ir.getType(alias).?.record;
    var instances: usize = 0;
    for (result.ir.types.items) |ty| {
        if (ty == .record and ty.record.source == option.source and ty.record.identity == option.identity and std.mem.eql(Ir.TypeId, ty.record.type_args, option.type_args)) instances += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), instances);
    const declarations = comp.declarations.items.len;
    var repeated = try @import("Lowering.zig").lowerCompilation(&comp);
    defer repeated.deinit();
    try std.testing.expect(!comp.hasErrors());
    try std.testing.expect(repeated.lowering_complete);
    try std.testing.expectEqual(declarations, comp.declarations.items.len);
    try std.testing.expectEqual(alias, repeated.entries[repeated.entryIndex(root, root.lookup("Canonical").?)].alias_type.?);
    try std.testing.expectEqual(result.ir.functions.items.len, repeated.ir.functions.items.len);
    try result.ir.verify();
    try repeated.ir.verify();
    return result;
}

fn testCyclicStandardAllocations(allocator: std.mem.Allocator, path: []const u8, lib: []const u8) !void {
    var sema = try lowerCyclicStandard(allocator, path, lib);
    defer sema.deinit();
}

test "cyclic imports real std array Option canonical identities repeated lowering OOM and source free execution" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const lib = try std.Io.Dir.cwd().realPathFileAlloc(io, "lib", allocator);
    defer allocator.free(lib);
    const standard_path = try std.fs.path.join(allocator, &.{ lib, "std.nov" });
    defer allocator.free(standard_path);
    const directory = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(directory);
    const standard = try std.fs.path.relativeAlloc(allocator, directory, null, directory, standard_path);
    defer allocator.free(standard);
    const source = try std.fmt.allocPrint(allocator,
        \\let std=@import("std")
        \\let relative=@import("{s}")
        \\let Canonical=std.Option(int)
        \\let Relative=relative.Option(int)
        \\let find=std.array.find
        \\let main:()={{
        \\let values=std.array.map(@as([]int,[1,2,3]),(x:int)->int{{x+1}})
        \\let found:Relative=find(values,(x:int)->bool{{x==3}})
        \\let absent:Canonical=relative.array.find(values,(x:int)->bool{{x==8}})
        \\@println(found.unwrapOr(0),absent.unwrapOr(9))
        \\}}
    , .{standard});
    defer allocator.free(source);
    try tmp.dir.writeFile(io, .{ .sub_path = "main.nov", .data = source });
    const path = try tmp.dir.realPathFileAlloc(io, "main.nov", allocator);
    defer allocator.free(path);
    var sema = try lowerCyclicStandard(allocator, path, lib);
    defer sema.deinit();
    // The Compilation and all ASTs are gone before verification and emission.
    try sema.ir.verify();
    const c = try @import("CEmitter.zig").emitProgram(allocator, &sema.ir, null);
    defer allocator.free(c);
    const exhausted = try std.mem.concat(allocator, u8, &.{ "#include <stdlib.h>\nstatic void *test_malloc(size_t n) { (void)n; return NULL; }\n#define NOV_GC_MALLOC test_malloc\n#define NOV_GC_FREE free\n", c });
    defer allocator.free(exhausted);
    const zig = std.testing.environ.getAlloc(allocator, "NOV_TEST_ZIG") catch null;
    defer if (zig) |exe| allocator.free(exe);
    const program = "cyclic" ++ (if (@import("builtin").os.tag == .windows) ".exe" else "");
    const executable = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(executable);
    const executable_path = try std.fs.path.join(allocator, &.{ executable, program });
    defer allocator.free(executable_path);
    for ([_]bool{ false, true }) |exhaust| {
        try tmp.dir.writeFile(io, .{ .sub_path = "generated.c", .data = if (exhaust) exhausted else c });
        for ([_][]const u8{ "-O0", "-O3" }) |mode| {
            const flags = &.{ "-std=c11", mode, "-fsanitize=undefined", "-fno-sanitize-recover=all", "generated.c", "-o", program };
            var argv: std.ArrayList([]const u8) = .empty;
            defer argv.deinit(allocator);
            try argv.appendSlice(allocator, if (zig) |exe| &.{ exe, "cc" } else &.{"cc"});
            try argv.appendSlice(allocator, flags);
            const compiled = try std.process.run(allocator, io, .{ .argv = argv.items, .cwd = .{ .dir = tmp.dir }, .timeout = .{ .duration = .{ .raw = .fromSeconds(60), .clock = .awake } } });
            defer allocator.free(compiled.stdout);
            defer allocator.free(compiled.stderr);
            if (compiled.term != .exited or compiled.term.exited != 0) std.debug.print("{s}", .{compiled.stderr});
            try std.testing.expectEqual(std.process.Child.Term{ .exited = 0 }, compiled.term);
            const ran = try std.process.run(allocator, io, .{ .argv = &.{executable_path}, .timeout = .{ .duration = .{ .raw = .fromSeconds(10), .clock = .awake } } });
            defer allocator.free(ran.stdout);
            defer allocator.free(ran.stderr);
            try std.testing.expectEqual(std.process.Child.Term{ .exited = if (exhaust) 1 else 0 }, ran.term);
            try std.testing.expectEqualStrings(if (exhaust) "" else "3 9\n", ran.stdout);
            try std.testing.expectEqualStrings(if (exhaust) "panic: GC allocation failed\n" else "", ran.stderr);
        }
    }
    try TestAllocations.checkAllAllocationFailures(allocator, testCyclicStandardAllocations, .{ path, lib });
}
