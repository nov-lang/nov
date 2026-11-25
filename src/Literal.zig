const std = @import("std");
const TestAllocations = @import("TestAllocations.zig");
const string_literal = @import("string_literal.zig");
const Ast = @import("Ast.zig");
const Module = @import("Module.zig");
const Ir = @import("Ir.zig");
const TypeResolver = @import("TypeResolver.zig");

pub const Result = union(enum) { not_literal, failed, constant: Ir.ConstId };
pub const Error = Ir.InternError;

/// Borrows a valid AST and caller-owned IR; performs no body checking or numeric
/// defaulting. Invalid literals append source diagnostics and return failed.
/// On allocation failure, interned constants and diagnostics may remain: the
/// caller owns rollback as well as the lifetime of both module and IR storage.
pub fn check(module: *Module, ir: *Ir, node: Ast.Node.Index, expected: Ir.TypeId, annotation: ?Module.Span) Error!Result {
    const ast = &module.source.ast;
    var current = node;
    while (true) {
        const span = module.tokenSpan(ast.nodes.items(.main_token)[current]);
        switch (ast.nodes.items(.tag)[current]) {
            .block, .block_two, .block_newline, .block_two_newline => {
                var buffer: [2]Ast.Node.Index = undefined;
                const block = ast.fullBlock(&buffer, current).?;
                // Only unlabeled, single-expression braces are grouping.
                if (ast.firstToken(current) != block.ast.lbrace or block.ast.statements.len != 1) return .not_literal;
                if (ast.nodes.items(.tag)[block.ast.statements[0]] == .decl) return .not_literal;
                current = block.ast.statements[0];
            },
            .enum_literal, .field_access => {
                const qualified = if (ast.nodes.items(.tag)[current] == .field_access) try qualifiedEnum(module, ir, current) else null;
                if (ast.nodes.items(.tag)[current] == .field_access and qualified == null) return .not_literal;
                if (qualified != null and qualified.? != expected) return failLiteral(module, .literal_type_mismatch, span, annotation);
                const token = if (qualified != null) ast.nodes.items(.data)[current].rhs else ast.nodes.items(.main_token)[current];
                return checkEnumToken(module, ir, token, expected, span, annotation);
            },
            .number_literal => return checkNumber(module, ir, current, expected, false, span, annotation),
            .negation => {
                const original_operand = ast.nodes.items(.data)[current].rhs;
                var operand = original_operand;

                while (true) {
                    var buffer: [2]Ast.Node.Index = undefined;
                    const block = ast.fullBlock(&buffer, operand) orelse break;
                    if (ast.firstToken(operand) != block.ast.lbrace or block.ast.statements.len != 1) return .not_literal;
                    if (ast.nodes.items(.tag)[block.ast.statements[0]] == .decl) return .not_literal;
                    operand = block.ast.statements[0];
                }
                if (ast.nodes.items(.tag)[operand] != .number_literal) return .not_literal;
                const end = module.tokenSpan(ast.lastToken(original_operand)).end;
                return checkNumber(module, ir, operand, expected, true, .{ .source = span.source, .start = span.start, .end = end }, annotation);
            },
            .identifier => {
                const name = module.sourceSlice(span).?;
                // Collected bindings take precedence over builtin booleans.
                if (module.lookup(name) != null) return .not_literal;
                if (std.mem.eql(u8, name, "true") or std.mem.eql(u8, name, "false")) {
                    return internLiteral(module, ir, expected, .{ .boolean = std.mem.eql(u8, name, "true") }, span, annotation);
                }
                return .not_literal;
            },
            .string_literal => {
                const bytes = module.sourceSlice(span).?;
                if (hasInterpolation(bytes)) return .not_literal;
                var decoded = std.Io.Writer.Allocating.init(module.allocator);
                defer decoded.deinit();
                const result = string_literal.parseWrite(&decoded.writer, bytes) catch return error.OutOfMemory;
                switch (result) {
                    .failure => |failure| {
                        const offset: u32 = @intCast(switch (failure) {
                            .empty_char_literal => unreachable,
                            inline else => |index| index,
                        });
                        return failLiteral(module, .invalid_literal, .{ .source = span.source, .start = span.start + offset, .end = @min(span.end, span.start + offset + 1) }, null);
                    },
                    .success => {},
                }
                if (stringIssue(bytes, decoded.written())) |issue| {
                    const start = span.start + @as(u32, @intCast(issue.offset));
                    return failLiteral(module, issue.tag, .{ .source = span.source, .start = start, .end = start + 1 }, null);
                }
                return internLiteral(module, ir, expected, .{ .string = decoded.written() }, span, annotation);
            },
            .char_literal => {
                const parsed = string_literal.parseCharLiteral(module.sourceSlice(span).?);
                return switch (parsed) {
                    .success => |value| internLiteral(module, ir, expected, .{ .rune = value }, span, annotation),
                    .failure => failLiteral(module, .invalid_literal, span, null),
                };
            },
            else => return .not_literal,
        }
    }
}

/// Field defaults admit literal arrays, but ordinary scalar constant checking
/// must not turn array-valued globals into body `.constant` operations.
pub fn checkDefault(module: *Module, ir: *Ir, node: Ast.Node.Index, expected: Ir.TypeId, annotation: ?Module.Span) Error!Result {
    return checkDefaultDepth(module, ir, node, expected, annotation, 0);
}

fn checkDefaultDepth(module: *Module, ir: *Ir, node: Ast.Node.Index, expected: Ir.TypeId, annotation: ?Module.Span, depth: usize) Error!Result {
    if (depth >= Ir.max_record_depth) return .not_literal;
    const ast = &module.source.ast;
    var current = node;
    while (true) {
        var buffer: [2]Ast.Node.Index = undefined;
        const block = ast.fullBlock(&buffer, current) orelse break;
        if (ast.firstToken(current) != block.ast.lbrace or block.ast.statements.len != 1) return .not_literal;
        if (ast.nodes.items(.tag)[block.ast.statements[0]] == .decl) return .not_literal;
        current = block.ast.statements[0];
    }
    const data = ast.nodes.items(.data)[current];
    switch (ast.nodes.items(.tag)[current]) {
        .array_init, .array_init_comma, .array_init_two, .array_init_two_comma => {
            const ty = ir.getType(expected).?;
            if (ty != .array) return failLiteral(module, .literal_type_mismatch, module.tokenSpan(ast.firstToken(node)), annotation);
            const buffer = [2]Ast.Node.Index{ data.lhs, data.rhs };
            const elements = switch (ast.nodes.items(.tag)[current]) {
                .array_init, .array_init_comma => ast.extra_data[data.lhs..data.rhs],
                else => buffer[0 .. @as(usize, @intFromBool(data.lhs != 0)) + @as(usize, @intFromBool(data.rhs != 0))],
            };
            const constants = try module.allocator.alloc(Ir.ConstId, elements.len);
            defer module.allocator.free(constants);
            for (elements, constants) |element, *constant| {
                switch (try checkDefaultDepth(module, ir, element, ty.array.child, annotation, depth + 1)) {
                    .constant => |value| constant.* = value,
                    .failed => return .failed,
                    .not_literal => return .not_literal,
                }
            }
            return internLiteral(module, ir, expected, .{ .array = constants }, module.tokenSpan(ast.firstToken(node)), annotation);
        },
        else => return check(module, ir, current, expected, annotation),
    }
}

/// Also handles the syntactically ambiguous `.tag` in `U.variant[.tag]`.
/// The union payload context, not lexical value lookup, determines this literal.
pub fn checkEnumToken(module: *Module, ir: *Ir, token: Ast.TokenIndex, expected: Ir.TypeId, span: Module.Span, annotation: ?Module.Span) Error!Result {
    const ty = ir.getType(expected).?;
    if (ty != .enumeration) return failLiteral(module, .literal_type_mismatch, span, annotation);
    const name = module.source.ast.tokenSlice(token);
    for (ty.enumeration.tags, 0..) |tag, i| if (std.mem.eql(u8, tag.name, name)) return internLiteral(module, ir, expected, .{ .enum_tag = @intCast(i) }, module.tokenSpan(token), annotation);
    return failLiteral(module, .unknown_field, module.tokenSpan(token), null);
}

pub fn qualifiedEnum(module: *Module, ir: *Ir, node: Ast.Node.Index) Error!?Ir.TypeId {
    const ast = &module.source.ast;
    if (ast.nodes.items(.tag)[node] != .field_access) return null;
    const base = ast.nodes.items(.data)[node].lhs;
    if (module.compilation) |comp| {
        const ref = comp.reference(module, base) orelse return null;
        const decl = comp.getModule(ref.source).?.getDeclaration(ref.local).?;
        if (!decl.is_type_alias or decl.is_generic or decl.is_namespace) return null;
    } else {
        if (ast.nodes.items(.tag)[base] != .identifier) return null;
        const id = module.lookup(ast.tokenSlice(ast.nodes.items(.main_token)[base])) orelse return null;
        if (!module.getDeclaration(id).?.is_type_alias or module.getDeclaration(id).?.is_generic) return null;
    }
    const ty = (try TypeResolver.resolve(module, ir, base)) orelse return null;
    const t = ir.getType(ty).?;
    if (t != .enumeration) return null;
    const owner = if (module.compilation) |comp| comp.getModule(t.enumeration.source).? else module;
    if (owner.lookupMethod(@fromBackingInt(@intCast(t.enumeration.identity)), ast.tokenSlice(ast.nodes.items(.data)[node].rhs)) != null) return null;
    return ty;
}

pub fn hasInterpolation(bytes: []const u8) bool {
    var offset: usize = 1;
    while (offset < bytes.len - 1) {
        if (bytes[offset] == '{') return true;
        if (bytes[offset] == '\\') {
            switch (string_literal.parseEscapeSequence(bytes, &offset)) {
                .success => {},
                .failure => return false,
            }
        } else offset += 1;
    }
    return false;
}

// Map decoded-byte failures back to the escape/raw source byte that produced
// them. Decoding itself stays in the shared parser, including hex byte escapes.
pub const StringIssue = struct { offset: usize, tag: Module.Diagnostic.Tag };
pub fn stringIssue(source: []const u8, decoded: []const u8) ?StringIssue {
    var invalid: usize = decoded.len;
    var i: usize = 0;
    while (i < decoded.len) {
        const n = std.unicode.utf8ByteSequenceLength(decoded[i]) catch {
            invalid = i;
            break;
        };
        if (n > decoded.len - i) {
            invalid = i;
            break;
        }
        _ = std.unicode.utf8Decode(decoded[i..][0..n]) catch {
            invalid = i;
            break;
        };
        i += n;
    }
    var offset: usize = 1;
    var output: usize = 0;
    while (offset < source.len - 1) {
        const start = offset;
        if (source[offset] == '{' or source[offset] == '}') return .{ .offset = offset, .tag = .invalid_interpolation };
        if (source[offset] == '\\') {
            const unicode = source[offset + 1] == 'u';
            const point = string_literal.parseEscapeSequence(source, &offset).success;
            const n = if (unicode) std.unicode.utf8CodepointSequenceLength(point) catch unreachable else 1;
            if (invalid >= output and invalid < output + n) return .{ .offset = start, .tag = .invalid_literal };
            output += n;
        } else {
            if (output == invalid) return .{ .offset = start, .tag = .invalid_literal };
            output += 1;
            offset += 1;
        }
    }
    return null;
}

fn failLiteral(module: *Module, tag: Module.Diagnostic.Tag, span: Module.Span, annotation: ?Module.Span) std.mem.Allocator.Error!Result {
    try module.diagnostics.append(module.allocator, .{
        .tag = tag,
        .span = span,
        .related = if (tag == .literal_out_of_range or tag == .literal_type_mismatch) annotation else null,
    });
    return .failed;
}

fn internLiteral(module: *Module, ir: *Ir, expected: Ir.TypeId, value: Ir.Constant.Value, span: Module.Span, annotation: ?Module.Span) Error!Result {
    const constant = ir.internConstant(.{ .ty = expected, .value = value }) catch |err| switch (err) {
        error.IntegerOutOfRange, error.FloatOutOfRange => return failLiteral(module, .literal_out_of_range, span, annotation),
        error.ConstantTypeMismatch, error.NonConstantType => return failLiteral(module, .literal_type_mismatch, span, annotation),
        else => return err,
    };
    return .{ .constant = constant };
}

fn checkNumber(module: *Module, ir: *Ir, node: Ast.Node.Index, expected: Ir.TypeId, negative: bool, span: Module.Span, annotation: ?Module.Span) Error!Result {
    const bytes = module.source.ast.tokenSlice(module.source.ast.nodes.items(.main_token)[node]);
    const parsed = std.zig.parseNumberLiteral(bytes);
    if (parsed == .failure) return failLiteral(module, .invalid_literal, span, annotation);
    const ty = ir.getType(expected) orelse return error.InvalidTypeId;
    if (ty == .float) return switch (ty.float) {
        32 => checkFloat(f32, module, ir, bytes, expected, negative, span, annotation),
        64 => checkFloat(f64, module, ir, bytes, expected, negative, span, annotation),
        else => error.InvalidFloatWidth,
    };
    if (ty != .integer or parsed == .float) return failLiteral(module, .literal_type_mismatch, span, annotation);
    const magnitude = std.fmt.parseInt(u128, bytes, 0) catch |err| switch (err) {
        error.Overflow => return failLiteral(module, .literal_out_of_range, span, annotation),
        error.InvalidCharacter => return failLiteral(module, .invalid_literal, span, annotation),
    };
    switch (ty.integer.signedness) {
        .signed => {
            const minimum_magnitude = @as(u128, 1) << 127;
            if (magnitude > (if (negative) minimum_magnitude else minimum_magnitude - 1)) {
                return failLiteral(module, .literal_out_of_range, span, annotation);
            }
            const value: i128 = if (negative)
                (if (magnitude == minimum_magnitude) std.math.minInt(i128) else -@as(i128, @intCast(magnitude)))
            else
                @intCast(magnitude);
            return internLiteral(module, ir, expected, .{ .signed_integer = value }, span, annotation);
        },
        .unsigned => {
            if (negative and magnitude != 0) return failLiteral(module, .literal_out_of_range, span, annotation);
            return internLiteral(module, ir, expected, .{ .unsigned_integer = magnitude }, span, annotation);
        },
    }
}

fn checkFloat(comptime F: type, module: *Module, ir: *Ir, bytes: []const u8, expected: Ir.TypeId, negative: bool, span: Module.Span, annotation: ?Module.Span) Error!Result {
    var converted: std.ArrayList(u8) = .empty;
    defer converted.deinit(module.allocator);
    var spelling = bytes;
    // parseFloat accepts decimal and hex. Repack binary/octal integers into
    // exact hex digits before the single target-width rounding step.
    if (bytes.len > 2 and bytes[0] == '0' and (bytes[1] == 'b' or bytes[1] == 'o')) {
        try converted.appendSlice(module.allocator, "0x");
        const digit_bits: u4 = if (bytes[1] == 'b') 1 else 3;
        var pending: u16 = 0;
        var count: u4 = 0;
        var i = bytes.len;
        while (i > 2) {
            i -= 1;
            if (bytes[i] == '_') continue;
            pending |= @as(u16, bytes[i] - '0') << count;
            count += digit_bits;
            if (count >= 4) {
                try converted.append(module.allocator, "0123456789abcdef"[pending & 15]);
                pending >>= 4;
                count -= 4;
            }
        }
        if (count != 0) try converted.append(module.allocator, "0123456789abcdef"[pending]);
        std.mem.reverse(u8, converted.items[2..]);
        spelling = converted.items;
    }
    const magnitude = std.fmt.parseFloat(F, spelling) catch return failLiteral(module, .invalid_literal, span, annotation);
    if (!std.math.isFinite(magnitude)) return failLiteral(module, .literal_out_of_range, span, annotation);
    const value = if (negative) -magnitude else magnitude;
    const bits: u64 = if (F == f32) @as(u32, @bitCast(value)) else @as(u64, @bitCast(value));
    return internLiteral(module, ir, expected, .{ .float_bits = bits }, span, annotation);
}

fn testNode(module: *const Module, index: usize) Ast.Node.Index {
    return module.source.ast.decl(module.declarations.items[index].node).ast.init_node;
}

const test_i8: Ir.Type = .{ .integer = .{ .signedness = .signed, .bits = 8 } };
const test_u8: Ir.Type = .{ .integer = .{ .signedness = .unsigned, .bits = 8 } };
const test_i128: Ir.Type = .{ .integer = .{ .signedness = .signed, .bits = 128 } };
const test_u128: Ir.Type = .{ .integer = .{ .signedness = .unsigned, .bits = 128 } };

test "float literals round once to target widths and preserve signed zero and underflow" {
    const Case = struct { expression: []const u8, width: u16, bits: u64 };
    for ([_]Case{
        .{ .expression = "1.5", .width = 32, .bits = 0x3fc00000 },
        .{ .expression = "{ -{0.0} }", .width = 32, .bits = 0x80000000 },
        .{ .expression = "-0", .width = 32, .bits = 0x80000000 },
        .{ .expression = "0x1.8p1", .width = 32, .bits = 0x40400000 },
        .{ .expression = "0x1p-149", .width = 32, .bits = 1 },
        .{ .expression = "1e-999", .width = 32, .bits = 0 },
        .{ .expression = "-1e-999", .width = 32, .bits = 0x80000000 },
        .{ .expression = "1.0000000596046447753906250000000001", .width = 32, .bits = 0x3f800001 },
        .{ .expression = "16777217", .width = 32, .bits = 0x4b800000 },
        .{ .expression = "0x1000001", .width = 32, .bits = 0x4b800000 },
        .{ .expression = "0b1_1000", .width = 32, .bits = 0x41c00000 },
        .{ .expression = "0o30", .width = 32, .bits = 0x41c00000 },
        .{ .expression = "1_2.5", .width = 64, .bits = 0x4029000000000000 },
        .{ .expression = "-0.0", .width = 64, .bits = 0x8000000000000000 },
        .{ .expression = "0x1p-1074", .width = 64, .bits = 1 },
        .{ .expression = "-1e-999", .width = 64, .bits = 0x8000000000000000 },
        .{ .expression = "9007199254740993", .width = 64, .bits = 0x4340000000000000 },
        .{ .expression = "340282366920938463463374607431768211456", .width = 64, .bits = 0x47f0000000000000 },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let value = {s}", .{case.expression});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "float.nov", source);
        defer module.deinit();
        try std.testing.expect(!module.hasErrors());
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        const ty = try ir.internType(.{ .float = case.width });
        const result = try check(&module, &ir, testNode(&module, 0), ty, null);
        try std.testing.expect(result == .constant);
        try std.testing.expectEqual(case.bits, ir.getConstant(result.constant).?.value.float_bits);
        try std.testing.expect(!module.hasErrors());
        try ir.verify();
    }
}

test "float literal overflow and integer coercions diagnose without constants" {
    const Case = struct { expression: []const u8, ty: Ir.Type, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .expression = "3.5e38", .ty = .{ .float = 32 }, .tag = .literal_out_of_range },
        .{ .expression = "-0x1p128", .ty = .{ .float = 32 }, .tag = .literal_out_of_range },
        .{ .expression = "1e309", .ty = .{ .float = 64 }, .tag = .literal_out_of_range },
        .{ .expression = "1.0", .ty = test_i8, .tag = .literal_type_mismatch },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let value = {s}", .{case.expression});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "float-error.nov", source);
        defer module.deinit();
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        const ty = try ir.internType(case.ty);
        try std.testing.expectEqual(Result.failed, try check(&module, &ir, testNode(&module, 0), ty, null));
        try std.testing.expectEqual(case.tag, module.diagnostics.items[0].tag);
        try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
    }
}

test "rune constants are scalar codepoints with exact literal typing" {
    for ([_][]const u8{ "'é'", "'\\xE9'", "'\\u{e9}'" }) |text| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let value = {s}", .{text});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "rune.nov", source);
        defer module.deinit();
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        const rune = try ir.internType(.rune);
        const result = try check(&module, &ir, testNode(&module, 0), rune, null);
        try std.testing.expectEqual(@as(u32, 0xe9), ir.getConstant(result.constant).?.value.rune);
        try std.testing.expectEqual(Result.failed, try check(&module, &ir, testNode(&module, 0), try ir.internType(test_u8), null));
        try std.testing.expectEqual(Module.Diagnostic.Tag.literal_type_mismatch, module.diagnostics.items[0].tag);
    }
}

test "string decoding owns canonical UTF8 bytes independently of source" {
    var ir = Ir.init(std.testing.allocator);
    defer ir.deinit();
    const ty = try ir.internType(.string);
    var id: Ir.ConstId = undefined;
    {
        var module = try Module.init(std.testing.allocator, "string.nov", "let a = \"é\\0\\u{1f600}\"\nlet b = \"\\xC3\\xA9\\x00😀\"");
        defer module.deinit();
        id = (try check(&module, &ir, testNode(&module, 0), ty, null)).constant;
        try std.testing.expectEqual(id, (try check(&module, &ir, testNode(&module, 1), ty, null)).constant);
    }
    try std.testing.expectEqualStrings("é\x00😀", ir.getConstant(id).?.value.string);
    try ir.verify();
}

test "strings diagnose invalid escapes and UTF8 at source bytes" {
    const Case = struct { source: []const u8, offset: usize, tag: Module.Diagnostic.Tag = .invalid_literal };
    for ([_]Case{
        .{ .source = "\"a\\q\"", .offset = 3 },
        .{ .source = "\"\\xGG\"", .offset = 3 },
        .{ .source = "\"a\\xFF\"", .offset = 2 },
        .{ .source = "\"a\\xC0\\x80\"", .offset = 2 },
        .{ .source = "\"a\xff\"", .offset = 2 },
        .{ .source = "\"a\\u{D800}\"", .offset = 4 },
    }) |case| {
        const source = try std.mem.concat(std.testing.allocator, u8, &.{ "let x = ", case.source });
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "bad-string.nov", source);
        defer module.deinit();
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        try std.testing.expect(!module.hasErrors());
        try std.testing.expectEqual(Result.failed, try check(&module, &ir, testNode(&module, 0), try ir.internType(.string), null));
        const diagnostic = module.diagnostics.items[0];
        try std.testing.expectEqual(case.tag, diagnostic.tag);
        try std.testing.expectEqual(8 + case.offset, diagnostic.span.start);
        try std.testing.expectEqual(diagnostic.span.start + 1, diagnostic.span.end);
    }
}

test "integer boundaries bases separators and grouping preserve typed constants" {
    const Case = struct { expression: []const u8, ty: Ir.Type, value: Ir.Constant.Value };
    for ([_]Case{
        .{ .expression = "-128", .ty = test_i8, .value = .{ .signed_integer = -128 } },
        .{ .expression = "-{{128}}", .ty = test_i8, .value = .{ .signed_integer = -128 } },
        .{ .expression = "127", .ty = test_i8, .value = .{ .signed_integer = 127 } },
        .{ .expression = "0xff", .ty = test_u8, .value = .{ .unsigned_integer = 255 } },
        .{ .expression = "0b10", .ty = test_i8, .value = .{ .signed_integer = 2 } },
        .{ .expression = "0o10", .ty = test_i8, .value = .{ .signed_integer = 8 } },
        .{ .expression = "1_000", .ty = test_i128, .value = .{ .signed_integer = 1000 } },
        .{ .expression = "-170141183460469231731687303715884105728", .ty = test_i128, .value = .{ .signed_integer = std.math.minInt(i128) } },
        .{ .expression = "170141183460469231731687303715884105727", .ty = test_i128, .value = .{ .signed_integer = std.math.maxInt(i128) } },
        .{ .expression = "340282366920938463463374607431768211455", .ty = test_u128, .value = .{ .unsigned_integer = std.math.maxInt(u128) } },
        .{ .expression = "-0", .ty = test_u8, .value = .{ .unsigned_integer = 0 } },
        .{ .expression = "{{42}}", .ty = test_i8, .value = .{ .signed_integer = 42 } },
        .{ .expression = "{\n42\n}", .ty = test_i8, .value = .{ .signed_integer = 42 } },
        .{ .expression = "{true}", .ty = .boolean, .value = .{ .boolean = true } },
        .{ .expression = "false", .ty = .boolean, .value = .{ .boolean = false } },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let x = {s}", .{case.expression});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "literal.nov", source);
        defer module.deinit();
        try std.testing.expect(!module.hasErrors());
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        const expected = try ir.internType(case.ty);
        const result = try check(&module, &ir, testNode(&module, 0), expected, null);
        try std.testing.expect(result == .constant);
        try std.testing.expectEqualDeep(Ir.Constant{ .ty = expected, .value = case.value }, ir.getConstant(result.constant).?);
        try std.testing.expectEqual(result.constant, (try check(&module, &ir, testNode(&module, 0), expected, null)).constant);
        try std.testing.expect(!module.hasErrors());
        try ir.verify();
    }
}

test "invalid literals fail with source spans and only optional type notes" {
    const Case = struct { expression: []const u8, ty: Ir.Type = test_i8, tag: Module.Diagnostic.Tag };
    for ([_]Case{
        .{ .expression = "128", .tag = .literal_out_of_range },
        .{ .expression = "-129", .tag = .literal_out_of_range },
        .{ .expression = "256", .ty = test_u8, .tag = .literal_out_of_range },
        .{ .expression = "-1", .ty = test_u8, .tag = .literal_out_of_range },
        .{ .expression = "170141183460469231731687303715884105728", .ty = test_i128, .tag = .literal_out_of_range },
        .{ .expression = "-170141183460469231731687303715884105729", .ty = test_i128, .tag = .literal_out_of_range },
        .{ .expression = "340282366920938463463374607431768211456", .ty = test_u128, .tag = .literal_out_of_range },
        .{ .expression = "0x100000000000000000000000000000000", .ty = test_u128, .tag = .literal_out_of_range },
        .{ .expression = "340282366920938463463374607431768211456", .ty = .boolean, .tag = .literal_type_mismatch },
        .{ .expression = "-340282366920938463463374607431768211456", .ty = .boolean, .tag = .literal_type_mismatch },
        .{ .expression = "340282366920938463463374607431768211456", .ty = .void, .tag = .literal_type_mismatch },
        .{ .expression = "true", .tag = .literal_type_mismatch },
        .{ .expression = "false", .ty = .void, .tag = .literal_type_mismatch },
        .{ .expression = "1e", .ty = .boolean, .tag = .invalid_literal },
        .{ .expression = "0b102", .tag = .invalid_literal },
        .{ .expression = "1.0", .tag = .literal_type_mismatch },
        .{ .expression = "-1.0", .tag = .literal_type_mismatch },
        .{ .expression = "'ab'", .tag = .invalid_literal },
        .{ .expression = "\"true\"", .tag = .literal_type_mismatch },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator, "let x: Expected = {s}", .{case.expression});
        defer std.testing.allocator.free(source);
        var module = try Module.init(std.testing.allocator, "invalid.nov", source);
        defer module.deinit();
        try std.testing.expect(!module.hasErrors());
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        const expected = try ir.internType(case.ty);
        const full = module.source.ast.decl(module.declarations.items[0].node);
        const annotation = module.tokenSpan(module.source.ast.firstToken(full.ast.type_node));
        for ([_]?Module.Span{ annotation, null }, 0..) |note, i| {
            try std.testing.expectEqual(Result.failed, try check(&module, &ir, full.ast.init_node, expected, note));
            try std.testing.expectEqual(i + 1, module.diagnostics.items.len);
            const diagnostic = module.diagnostics.items[i];
            try std.testing.expectEqual(case.tag, diagnostic.tag);
            try std.testing.expectEqualStrings(case.expression, module.sourceSlice(diagnostic.span).?);
            const has_type_note = case.tag == .literal_type_mismatch or case.tag == .literal_out_of_range;
            try std.testing.expectEqualDeep(if (has_type_note) note else null, diagnostic.related);
        }
        try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
        try ir.verify();
    }
}

test "nonliteral blocks expressions and shadowed booleans stay untouched" {
    for ([_][]const u8{
        "let x = {}",
        "let x = label: {42}",
        "let x = {1\n2}",
        "let x = {\nlet local = 1\n}",
        "let x = 1 + 2",
        "let x = missing",
        "let x = call()",
        "let x = -missing",
        "let x = -{missing}",
        "let x = true\nlet true = 1",
        "let x = false\nlet false = 1",
    }) |source| {
        var module = try Module.init(std.testing.allocator, "nonliteral.nov", source);
        defer module.deinit();

        try std.testing.expect(!module.hasErrors());
        var ir = Ir.init(std.testing.allocator);
        defer ir.deinit();
        const expected = try ir.internType(test_i8);
        try std.testing.expectEqual(Result.not_literal, try check(&module, &ir, testNode(&module, 0), expected, null));
        try std.testing.expect(!module.hasErrors());
        try std.testing.expectEqual(@as(usize, 0), ir.constants.items.len);
    }
}

test "large spellings canonicalize across bases and constants outlive the module" {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const maximum = std.math.maxInt(u128);
    try source.writer.print("let decimal = {d}\nlet hex = 0x{x}\nlet binary = 0b{b}\nlet octal = 0o{o}\n", .{ maximum, maximum, maximum, maximum });
    try source.writer.writeAll("let separated = 0xFFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF");
    var ir = Ir.init(std.testing.allocator);
    defer ir.deinit();
    const expected = try ir.internType(test_u128);
    const constant = blk: {
        var module = try Module.init(std.testing.allocator, "bases.nov", source.written());
        defer module.deinit();
        try std.testing.expect(!module.hasErrors());
        const first = (try check(&module, &ir, testNode(&module, 0), expected, null)).constant;
        for (1..module.declarations.items.len) |i| {
            try std.testing.expectEqual(first, (try check(&module, &ir, testNode(&module, i), expected, null)).constant);
        }
        break :blk first;
    };
    try std.testing.expectEqual(maximum, ir.getConstant(constant).?.value.unsigned_integer);
    try ir.verify();
}

fn testAllocationFailures(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "oom.nov", "let valid = 42\nlet invalid = 128\nlet mismatch = true\nlet unsupported = \"text\"");
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const expected = try ir.internType(test_i8);
    // The outer owner cleans up both pools even if earlier checks succeeded.
    for (0..module.declarations.items.len) |i| {
        _ = try check(&module, &ir, testNode(&module, i), expected, null);
    }
    try std.testing.expectEqual(@as(usize, 1), ir.constants.items.len);
    try std.testing.expectEqual(@as(usize, 3), module.diagnostics.items.len);
    try ir.verify();
}

fn testStringAllocationFailures(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "strings.nov", "let valid = \"é\\0😀\"\nlet invalid = \"a\\xFF\"\nlet escape = \"\\q\"\nlet interpolation = \"{deferred}\"");
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const string = try ir.internType(.string);
    for (0..module.declarations.items.len) |i| _ = try check(&module, &ir, testNode(&module, i), string, null);
    try std.testing.expectEqual(@as(usize, 1), ir.constants.items.len);
    try std.testing.expectEqual(@as(usize, 2), module.diagnostics.items.len);
    try ir.verify();
}

fn testFloatAllocationFailures(allocator: std.mem.Allocator) !void {
    var module = try Module.init(allocator, "float-oom.nov", "let a = 0b1_1000\nlet b = 0o30\nlet c = -{0.0}\nlet d = 1e999");
    defer module.deinit();
    var ir = Ir.init(allocator);
    defer ir.deinit();
    const ty = try ir.internType(.{ .float = 32 });
    for (0..module.declarations.items.len) |i| _ = try check(&module, &ir, testNode(&module, i), ty, null);
    try std.testing.expectEqual(@as(usize, 2), ir.constants.items.len);
    try std.testing.expectEqual(@as(usize, 1), module.diagnostics.items.len);
    try ir.verify();
}

test "float parsing and diagnostics clean up on every allocation failure" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testFloatAllocationFailures, .{});
}

test "string decoding and diagnostics clean up on every allocation failure" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testStringAllocationFailures, .{});
}

test "caller cleanup handles every allocation failure after constants or diagnostics" {
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testAllocationFailures, .{});
}
