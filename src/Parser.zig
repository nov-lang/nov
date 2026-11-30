// Originally based on https://github.com/ziglang/zig/blob/master/lib/std/zig/Parse.zig
// See https://github.com/ziglang/zig/blob/master/LICENSE for additional LICENSE details

// TODO: add eaten newlines to grammar?

// TODO
// let x = [ 1, 2, ] ; no error, terminator is ']\n'
// let x = [
//     1,
//     2,
// ] ; no error, we ignore newlines and the expr ends on ']\n'
// let x = MyStruct{ .a = 1, .b = 2, } ; no error, terminator is '}\n'
// let x = MyStruct{
//     .a = 1,
//     .b = 2,
// } ; no error, we ignore newlines and the expr ends on '}\n'
// ; note that it's fine to have a trailing comma in a struct literal

// TODO: add support for _newline, _trainling and _comma kind

// TODO: these parsing are incorrect:
// - array
// - array type
// - match
// - comptime
// - ...

const std = @import("std");
const TestAllocations = @import("TestAllocations.zig");
const string_literal = @import("string_literal.zig");
const Formatter = @import("Formatter.zig");
const Tokenizer = @import("Tokenizer.zig");
const Interpolation = @import("Interpolation.zig");
const Ast = @import("Ast.zig");
const Token = Tokenizer.Token;
const Node = Ast.Node;
const TokenIndex = Ast.TokenIndex;
const Allocator = std.mem.Allocator;
const null_node: Node.Index = 0;
const Error = error{ParseError} || Allocator.Error;

const Parser = @This();

source: [:0]const u8,
allocator: Allocator,
token_tags: []const Token.Tag,
token_starts: []const Tokenizer.ByteOffset,
tok_i: TokenIndex,
nodes: Ast.NodeList,
extra_data: std.ArrayListUnmanaged(Node.Index),
errors: std.ArrayListUnmanaged(Ast.Error),
scratch: std.ArrayListUnmanaged(Node.Index),

pub fn parse(allocator: Allocator, source: [:0]const u8) Allocator.Error!Ast {
    var tokens: Ast.TokenList = .{};
    defer tokens.deinit(allocator);

    // TODO: wrong ratio
    const estimated_token_count = source.len / 8;
    try tokens.ensureTotalCapacity(allocator, estimated_token_count);

    var tokenizer = Tokenizer.init(source);
    while (true) {
        const token = tokenizer.next();
        try tokens.append(allocator, .{
            .tag = token.tag,
            .start = token.start,
        });
        if (token.tag == .eof) {
            break;
        }
    }

    var parser: Parser = .{
        .source = source,
        .allocator = allocator,
        .token_tags = tokens.items(.tag),
        .token_starts = tokens.items(.start),
        .tok_i = 0,
        .nodes = .{},
        .extra_data = .empty,
        .errors = .empty,
        .scratch = .empty,
    };
    defer parser.nodes.deinit(allocator);
    defer parser.extra_data.deinit(allocator);
    defer parser.errors.deinit(allocator);
    defer parser.scratch.deinit(allocator);

    // TODO: wrong ratio
    const estimated_node_count = (tokens.len + 2) / 2;
    try parser.nodes.ensureTotalCapacity(allocator, estimated_node_count);

    try parser.parseRoot();
    try parser.parseInterpolations(&tokens);

    // Finish fallible transfers before releasing the token and node owners.
    const extra_data = try parser.extra_data.toOwnedSlice(allocator);
    errdefer allocator.free(extra_data);
    const errors = try parser.errors.toOwnedSlice(allocator);

    return .{
        .source = source,
        .tokens = tokens.toOwnedSlice(),
        .nodes = parser.nodes.toOwnedSlice(),
        .extra_data = extra_data,
        .errors = errors,
    };
}

/// Keep the outer literal token intact for rendering. Placeholder nodes share
/// this AST's identity space and borrow only original-source token offsets.
/// The literal's data indexes an extra_data slice (zero denotes invalid syntax).
fn parseInterpolations(self: *Parser, tokens: *Ast.TokenList) Allocator.Error!void {
    const original_tokens = tokens.len;
    // Fragment parsing can append strings with placeholders of their own.
    // Visit the growing node list iteratively rather than recursing.
    var index: usize = 0;
    while (index < self.nodes.len) : (index += 1) {
        if (self.nodes.items(.tag)[index] != .string_literal) continue;
        const token = self.nodes.items(.main_token)[index];
        var lexer = Tokenizer.init(self.source);
        lexer.index = self.token_starts[token];
        const literal = lexer.next();
        const bytes = self.source[literal.start..literal.end];
        const scratch_top = self.scratch.items.len;
        defer self.scratch.shrinkRetainingCapacity(scratch_top);
        var offset: usize = 1;
        while (offset < bytes.len - 1) {
            if (bytes[offset] == '\\') {
                switch (string_literal.parseEscapeSequence(bytes, &offset)) {
                    .success => continue,
                    .failure => break,
                }
            }
            if (bytes[offset] != '{') {
                offset += 1;
                continue;
            }
            const start = offset + 1;
            offset = Interpolation.placeholderEnd(bytes, start) orelse break;
            const expression = try self.interpolationExpression(tokens, literal.start + start, literal.start + offset);
            try self.scratch.append(self.allocator, expression);
            offset += 1;
        }
        const start = self.extra_data.items.len;
        try self.extra_data.appendSlice(self.allocator, self.scratch.items[scratch_top..]);
        self.nodes.items(.data)[index] = .{ .lhs = @intCast(start), .rhs = @intCast(self.extra_data.items.len) };
    }
    if (tokens.len != original_tokens) {
        // Root spans end at the final token. Retain the original EOF index for
        // parse diagnostics and the fragment EOFs that bound child expressions.
        try tokens.append(self.allocator, .{ .tag = .eof, .start = @intCast(self.source.len) });
        self.token_tags = tokens.items(.tag);
        self.token_starts = tokens.items(.start);
    }
}

fn interpolationExpression(self: *Parser, tokens: *Ast.TokenList, start: usize, end: usize) Allocator.Error!Node.Index {
    // Restrict syntax at token boundaries: quotes, braces and escapes inside
    // literal/identifier tokens do not belong to the placeholder grammar.
    const raw = self.source[start..end];
    const fragment = try self.allocator.dupeSentinel(u8, raw, 0);
    defer self.allocator.free(fragment);
    const first: TokenIndex = @intCast(tokens.len);
    var lexer = Tokenizer.init(fragment);
    var valid = true;
    var previous_end: usize = 0;
    while (true) {
        const token = lexer.next();
        // Ordinary comments are skipped by the tokenizer. Only whitespace may
        // occur between tokens; this also rejects skipped shebangs/comments.
        if (std.mem.trim(u8, raw[previous_end..token.start], " \t\r").len != 0) valid = false;
        previous_end = token.end;
        switch (token.tag) {
            .invalid,
            .doc_comment,
            .newline,
            .l_brace,
            .r_brace,
            .colon,
            .keyword_else,
            .keyword_struct,
            .keyword_enum,
            .keyword_union,
            .keyword_async,
            .keyword_await,
            .keyword_yield,
            .keyword_resume,
            .keyword_suspend,
            .keyword_nosuspend,
            .keyword_opaque,
            .keyword_unroll,
            .keyword_return,
            .keyword_break,
            .keyword_continue,
            .keyword_loop,
            .keyword_if,
            .keyword_match,
            .keyword_defer,
            .keyword_let,
            => valid = false,
            else => {},
        }
        try tokens.append(self.allocator, .{ .tag = token.tag, .start = @intCast(start + token.start) });
        if (token.tag == .eof) break;
    }
    self.token_tags = tokens.items(.tag);
    self.token_starts = tokens.items(.start);
    if (!valid) return 0;
    const saved_token = self.tok_i;
    defer self.tok_i = saved_token;
    const errors_start = self.errors.items.len;
    defer self.errors.shrinkRetainingCapacity(errors_start);
    const nodes_start = self.nodes.len;
    const extra_start = self.extra_data.items.len;
    var complete = false;
    defer if (!complete) {
        self.nodes.shrinkRetainingCapacity(nodes_start);
        self.extra_data.shrinkRetainingCapacity(extra_start);
    };
    self.tok_i = first;
    const expression = self.expectExpr() catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.ParseError => return 0,
    };
    if (self.token_tags[self.tok_i] != .eof or self.errors.items.len != errors_start) return 0;
    complete = true;
    return expression;
}

/// Root <- (doc_comment? Attr* Decl)*
fn parseRoot(self: *Parser) Allocator.Error!void {
    // root node must be index 0
    self.nodes.appendAssumeCapacity(.{
        .tag = .root,
        .main_token = 0,
        .data = undefined,
    });

    while (true) {
        const doc_comment = try self.eatDocComments();

        switch (self.token_tags[self.tok_i]) {
            .eof => {
                if (doc_comment) |tok| {
                    try self.warnMsg(.{
                        .tag = .unattached_doc_comment,
                        .token = tok,
                    });
                }
                break;
            },
            .newline => self.tok_i += 1,
            .at_sign_l_bracket => {
                const attr_decl = self.expectAttrDecl() catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.ParseError => {
                        self.findNextTopLevelDecl();
                        continue;
                    },
                };
                try self.scratch.append(self.allocator, attr_decl);
            },
            .keyword_let => {
                const decl = self.parseDecl() catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.ParseError => {
                        self.findNextTopLevelDecl();
                        continue;
                    },
                };
                try self.scratch.append(self.allocator, decl);
            },
            else => {
                const is_c_container = self.parseCStyleContainer() catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.ParseError => false,
                };

                if (!is_c_container) {
                    try self.warn(.expected_decl);
                    self.findNextTopLevelDecl();
                }
            },
        }
    }

    const root_span = try self.listToSpan(self.scratch.items[0..]);
    self.nodes.items(.data)[0] = .{
        .lhs = root_span.start,
        .rhs = root_span.end,
    };
}

/// AttrDecl <- Attr+ Decl
fn expectAttrDecl(self: *Parser) Error!Node.Index {
    const scratch_top = self.scratch.items.len;
    defer self.scratch.shrinkRetainingCapacity(scratch_top);
    while (true) {
        switch (self.token_tags[self.tok_i]) {
            .newline => self.tok_i += 1,
            .at_sign_l_bracket => {
                const attr = try self.expectAttr();
                try self.scratch.append(self.allocator, attr);
            },
            .keyword_let => break,
            else => return self.fail(.expected_decl),
        }
    }
    const decl = try self.parseDecl();
    const attrs = self.scratch.items[scratch_top..];
    return switch (attrs.len) {
        0 => unreachable,
        1 => self.addNode(.{
            .tag = .attr_decl_one,
            .main_token = undefined,
            .data = .{
                .lhs = attrs[0],
                .rhs = decl,
            },
        }),
        else => self.addNode(.{
            .tag = .attr_decl,
            .main_token = undefined,
            .data = .{
                .lhs = try self.addExtra(try self.listToSpan(attrs)),
                .rhs = decl,
            },
        }),
    };
}

/// Attr <- AT_SIGN_LBRACKET IDENTIFIER ExprList RBRACKET NEWLINE
fn expectAttr(self: *Parser) Error!Node.Index {
    const main_token = try self.expectToken(.at_sign_l_bracket);
    const name = try self.expectToken(.identifier);

    var is_multi = false;
    const args = if (self.eatToken(.l_paren) == null)
        null_node
    else switch (try self.parseExprList(.r_paren, .expected_comma_after_arg)) {
        .zero_or_one => |arg| blk: {
            if (arg == null_node) {
                const tok = self.tok_i - 2;
                std.debug.assert(self.token_tags[tok] == .l_paren);
                try self.warnMsg(.{ .tag = .attr_without_args, .token = tok });
            }
            break :blk arg;
        },
        .multi => |span| blk: {
            is_multi = true;
            break :blk try self.addExtra(span);
        },
    };

    _ = try self.expectToken(.r_bracket);
    try self.expectNewLine(.expected_newline_after_attr);

    return self.addNode(.{
        .tag = if (is_multi) .attr else .attr_one,
        .main_token = main_token,
        .data = .{
            .lhs = name,
            .rhs = args,
        },
    });
}

/// Decl <- DeclProto (EQUAL Expr)? NEWLINE
/// DeclProto <- KEYWORD_let KEYWORD_mut? IDENTIFIER (COLON TypeExpr)?
fn parseDecl(self: *Parser) Error!Node.Index {
    const let_token = self.assertToken(.keyword_let);
    const is_mut = self.eatToken(.keyword_mut) != null;

    _ = try self.expectToken(.identifier);
    const type_expr = if (self.eatToken(.colon) != null) try self.expectTypeExpr() else null_node;
    const initializer = if (self.eatToken(.equal) != null) blk: {
        // []T is unambiguous here; [] and [values] remain runtime literals.
        // Keep this restricted to declaration RHSs, not general expressions.
        if (type_expr == null_node and self.startsArrayType())
            break :blk try self.expectTypeExpr();
        break :blk try self.expectExpr();
    } else null_node;

    if (type_expr == null_node and initializer == null_node) {
        return self.failExpected(.equal);
    }

    if (self.token_tags[self.tok_i] != .eof) {
        try self.expectNewLine(.expected_newline_after_decl);
    }

    return self.addNode(.{
        .tag = .decl,
        .main_token = let_token,
        .data = .{
            .lhs = @bitCast(Node.Decl{
                .mutable = is_mut,
                .type_node = @intCast(type_expr),
            }),
            .rhs = initializer,
        },
    });
}

fn parseExpr(self: *Parser) Error!Node.Index {
    return self.parseExprPrecedence(.assignment, false, true);
}

fn parseControlValue(self: *Parser) Error!Node.Index {
    const start = self.tok_i;
    const value = try self.parseExpr();
    // Optional operands must not consume the declaration/statement separator
    // when looking across a newline finds no expression.
    if (value == null_node) self.tok_i = start;
    return value;
}

fn expectExpr(self: *Parser) Error!Node.Index {
    const node = try self.parseExpr();
    if (node == null_node) {
        return self.fail(.expected_expr);
    }
    return node;
}

fn parseExprStrict(self: *Parser) Error!Node.Index {
    return self.parseExprPrecedence(.assignment, true, true);
}

fn expectExprStrict(self: *Parser) Error!Node.Index {
    const node = try self.parseExprStrict();
    if (node == null_node) {
        return self.fail(.expected_expr);
    }
    return node;
}

const Precedence = enum(i8) {
    none = -1,
    assignment = 0, // = *= /= %= += -=
    range = 5, // .. ..= (bounded, non-associative)
    piped_call = 10, // |> >>=
    bool_or = 20, // or
    bool_and = 30, // and
    comparison = 40, // == != < > <= >=
    bitwise = 50, // & ^ | in
    shift = 60, // << >>
    term = 70, // + -
    factor = 80, // * / %

    unary, // !x -x ~x &x *T
    curly_suffix, // x{}
    call, // x() x[] x.y x.! x.*
    primary, // literals, identifiers, (expr)

    _,
};

const Assoc = enum {
    left,
    // right,
    none,
};

const Rule = struct {
    prec: Precedence,
    tag: Node.Tag,
    assoc: Assoc = .left,
};

const rules = std.enums.directEnumArrayDefault(Token.Tag, Rule, .{ .prec = .none, .tag = .root }, 0, .{
    .period_period = .{ .prec = .range, .tag = .range, .assoc = .none },
    .period_period_equal = .{ .prec = .range, .tag = .range, .assoc = .none },
    .pipe_arrow = .{ .prec = .piped_call, .tag = .function_pipe },
    .r_angle_bracket_angle_bracket_equal = .{ .prec = .piped_call, .tag = .bind },

    .keyword_or = .{ .prec = .bool_or, .tag = .bool_or },

    .keyword_and = .{ .prec = .bool_and, .tag = .bool_and },

    .equal_equal = .{ .prec = .comparison, .tag = .equal_equal, .assoc = .none },
    .bang_equal = .{ .prec = .comparison, .tag = .bang_equal, .assoc = .none },
    .l_angle_bracket = .{ .prec = .comparison, .tag = .less_than, .assoc = .none },
    .r_angle_bracket = .{ .prec = .comparison, .tag = .greater_than, .assoc = .none },
    .l_angle_bracket_equal = .{ .prec = .comparison, .tag = .less_or_equal, .assoc = .none },
    .r_angle_bracket_equal = .{ .prec = .comparison, .tag = .greater_or_equal, .assoc = .none },

    .ampersand = .{ .prec = .bitwise, .tag = .bit_and },
    .caret = .{ .prec = .bitwise, .tag = .bit_xor },
    .pipe = .{ .prec = .bitwise, .tag = .bit_or },
    .keyword_in = .{ .prec = .bitwise, .tag = .in },

    .l_angle_bracket_angle_bracket = .{ .prec = .shift, .tag = .shl },
    .r_angle_bracket_angle_bracket = .{ .prec = .shift, .tag = .shr },

    .plus = .{ .prec = .term, .tag = .add },
    .minus = .{ .prec = .term, .tag = .sub },

    .asterisk = .{ .prec = .factor, .tag = .mul },
    .slash = .{ .prec = .factor, .tag = .div },
    .percent = .{ .prec = .factor, .tag = .mod },
});

// TODO: handle chained method call e.g.
// let x = list
//     .map()
//     .filter()
//     .reduce()
// or do like Roc aka remove variables don't have methods only containers do so we use |> instead
fn parseExprPrecedence(self: *Parser, min_prec: Precedence, strict: bool, allow_block_label: bool) Error!Node.Index {
    return self.parseExprPrecedenceMode(min_prec, strict, allow_block_label, 0);
}

// remaining_sources is zero for ordinary expressions. Otherwise open ranges
// are permitted only at the top level of this iteration source.
fn parseExprPrecedenceMode(self: *Parser, min_prec: Precedence, strict: bool, allow_block_label: bool, remaining_sources: usize) Error!Node.Index {
    std.debug.assert(@backingInt(min_prec) >= 0);
    if (!strict) {
        // allow for `let x =\n1 +\n 2` but not `let x =\n\n1 + 2`
        _ = self.eatToken(.newline);
    }
    var node = try self.parsePrefixExpr(allow_block_label);
    if (node == null_node) {
        return null_node;
    }

    var banned_prec: Precedence = .none;

    while (true) {
        // allow for `let x = 1\n+ 2` but not `let x = 1\n\n+ 2`
        const ate_newline = !strict and self.eatToken(.newline) != null;
        const tok_tag = self.token_tags[self.tok_i];
        const rule = rules[@backingInt(tok_tag)];
        if (@backingInt(rule.prec) < @backingInt(min_prec)) {
            if (ate_newline) {
                self.tok_i -= 1;
            }
            return node;
        }
        if (@backingInt(rule.prec) == @backingInt(banned_prec)) {
            return self.fail(if (rule.tag == .range) .chained_range_operators else .chained_comparison_operators);
        }

        const op_token = self.nextToken();
        // since everything is an expression it's not possible to distinguish
        // let add_neg: `(a: int, b: int) -> int = {
        //     let sum = a + b
        //     -sum
        // }
        // from
        // let add_neg: `(a: int, b: int) -> int = {
        //     let sum = a + b - sum
        // }
        // so we ask the user to add or remove a newline
        if (ate_newline) switch (self.token_tags[op_token]) {
            .minus, // a - b or -a
            .ampersand, // a & b or &a
            .asterisk, // a * b or *T
            => try self.warnMsg(.{ .tag = .ambiguous_unary_operator, .token = op_token }),
            else => {},
        };
        if (remaining_sources != 0 and tok_tag == .period_period) {
            _ = self.eatToken(.newline);
            var open = self.token_tags[self.tok_i] == .comma or self.token_tags[self.tok_i] == .colon;
            if (self.token_tags[self.tok_i] == .l_brace) {
                // Preserve block-valued bounds when another body follows. A
                // comma is a source separator only while more pairs are due;
                // otherwise it may follow the entire loop in a call or array.
                var end = self.tok_i + 1;
                var depth: usize = 1;
                while (depth != 0 and self.token_tags[end] != .eof) : (end += 1) {
                    switch (self.token_tags[end]) {
                        .l_brace => depth += 1,
                        .r_brace => depth -= 1,
                        else => {},
                    }
                }
                const after = self.token_tags[end];
                open = after != .l_brace and after != .colon and !(after == .comma and remaining_sources > 1) and
                    @backingInt(rules[@backingInt(after)].prec) < @backingInt(Precedence.piped_call);
            }
            if (open) {
                return self.addNode(.{ .tag = .range, .main_token = op_token, .data = .{ .lhs = node, .rhs = 0 } });
            }
        }
        const rhs = try self.parseExprPrecedence(@fromBackingInt(@intCast(@backingInt(rule.prec) + 1)), strict, allow_block_label);
        if (rhs == null_node) {
            // return self.fail(.expected_expr);
            try self.warn(.expected_expr);
            return node;
        }

        {
            const tok_len = tok_tag.lexeme().?.len;
            const char_before = self.source[self.token_starts[op_token] - 1];
            const char_after = self.source[self.token_starts[op_token] + tok_len];
            if (tok_tag == .ampersand and char_after == '&') {
                // without types we don't know if '&&' was intended as 'bitwise_and ref_of', or a c-style logical_and
                // The best the parser can do is recommend changing it to 'and' or ' & &'
                try self.warnMsg(.{ .tag = .invalid_ampersand_ampersand, .token = op_token });
            } else if (rule.tag != .range and std.ascii.isWhitespace(char_before) != std.ascii.isWhitespace(char_after)) {
                try self.warnMsg(.{ .tag = .mismatched_binary_op_whitespace, .token = op_token });
            }
        }

        node = try self.addNode(.{
            .tag = rule.tag,
            .main_token = op_token,
            .data = .{
                .lhs = node,
                .rhs = rhs,
            },
        });

        if (rule.assoc == .none) {
            banned_prec = rule.prec;
        }
    }
}

/// PrefixExpr <- PrefixOp* PrimaryExpr
/// PrefixOp <- EXCLAMATIONMARK / MINUS / TILDE / AMPERSAND
fn parsePrefixExpr(self: *Parser, allow_block_label: bool) Error!Node.Index {
    if (self.startsArrayViewType()) return self.parseTypeExpr();
    const tag: Node.Tag = switch (self.token_tags[self.tok_i]) {
        .bang => .bool_not,
        .minus => .negation,
        .tilde => .bit_not,
        .ampersand => .ref_of,
        else => return self.parsePrimaryExpr(allow_block_label),
    };
    return self.addNode(.{
        .tag = tag,
        .main_token = self.nextToken(),
        .data = .{
            .lhs = undefined,
            .rhs = try self.expectPrefixExpr(allow_block_label),
        },
    });
}

fn expectPrefixExpr(self: *Parser, allow_block_label: bool) Error!Node.Index {
    const node = try self.parsePrefixExpr(allow_block_label);
    if (node == null_node) {
        return self.fail(.expected_prefix_expr);
    }
    return node;
}

/// PrimaryExpr
///     <- IfExpr
///      / OCTOTHORPE Expr
///      / KEYWORD_break BreakLabel? Expr?
///      / KEYWORD_continue BreakLabel?
///      / KEYWORD_return Expr?
///      / BlockLabel? LoopExpr
///      / Block
///      / CurlySuffixExpr
// TODO:
// KEYWORD_nosuspend Expr
// KEYWORD_resume Expr
fn parsePrimaryExpr(self: *Parser, allow_block_label: bool) Error!Node.Index {
    switch (self.token_tags[self.tok_i]) {
        .l_paren => {
            const proto = try self.parseFnProto();
            if (self.token_tags[self.tok_i] != .l_brace) return proto;
            // Only a body makes bare identifiers parameter names rather than types.
            const proto_data = self.nodes.items(.data)[proto];
            const one = [_]Node.Index{proto_data.lhs};
            const params = if (self.nodes.items(.tag)[proto] == .fn_proto_one)
                one[0..@intFromBool(proto_data.lhs != 0)]
            else blk: {
                const span = self.extra_data.items[proto_data.lhs..][0..2];
                break :blk self.extra_data.items[span[0]..span[1]];
            };
            for (params) |param| {
                const token = self.nodes.items(.main_token)[param];
                if (self.nodes.items(.tag)[param] == .identifier and
                    self.token_tags[token - 1] != .colon)
                {
                    self.nodes.items(.tag)[param] = .inferred_type;
                    self.nodes.items(.data)[param] = .{ .lhs = 0, .rhs = 0 };
                }
            }
            if (proto_data.rhs == 0) {
                const result = try self.addNode(.{
                    .tag = .inferred_type,
                    .main_token = self.tok_i - 1,
                    .data = .{ .lhs = 0, .rhs = 0 },
                });
                self.nodes.items(.data)[proto].rhs = result;
            }
            const body = try self.parseBlock();
            const function = try self.addNode(.{ .tag = .function_expr, .main_token = self.nodes.items(.main_token)[proto], .data = .{ .lhs = proto, .rhs = body } });
            return self.parseSuffixFrom(function);
        },
        .keyword_if => return self.parseIfExpr(),
        .octothorpe => return self.addNode(.{
            .tag = .@"comptime",
            .main_token = self.nextToken(),
            .data = .{
                .lhs = undefined,
                .rhs = try self.expectExpr(),
            },
        }),
        .keyword_break => return self.addNode(.{
            .tag = .@"break",
            .main_token = self.nextToken(),
            .data = .{
                .lhs = try self.parseBreakLabel(),
                .rhs = try self.parseControlValue(),
            },
        }),
        .keyword_continue => return self.addNode(.{
            .tag = .@"continue",
            .main_token = self.nextToken(),
            .data = .{
                .lhs = try self.parseBreakLabel(),
                .rhs = undefined,
            },
        }),
        .keyword_return => return self.addNode(.{
            .tag = .@"return",
            .main_token = self.nextToken(),
            .data = .{
                .lhs = undefined,
                .rhs = try self.parseControlValue(),
            },
        }),
        .keyword_defer => return self.addNode(.{
            .tag = .@"defer",
            .main_token = self.nextToken(),
            .data = .{
                .lhs = undefined,
                .rhs = try self.expectSingleAssignExprStrict(),
            },
        }),
        .identifier => {
            if (self.token_tags[self.tok_i + 1] == .colon) {
                switch (self.token_tags[self.tok_i + 2]) {
                    .keyword_loop => {
                        self.tok_i += 2;
                        return self.parseLoopExpr();
                    },
                    .l_brace => {
                        // In a loop condition, this colon starts the continuation.
                        if (!allow_block_label) return self.addNode(.{
                            .tag = .identifier,
                            .main_token = self.nextToken(),
                            .data = .{ .lhs = undefined, .rhs = undefined },
                        });
                        self.tok_i += 2;
                        return self.parseBlock();
                    },
                    else => return self.parseCurlySuffixExpr(),
                }
            } else {
                return self.parseCurlySuffixExpr();
            }
        },
        .keyword_loop => return self.parseLoopExpr(),
        .l_brace => return self.parseBlock(),
        .l_bracket => return self.parseSuffixFrom(try self.parseArrayLiteral()),
        // TODO: here?
        .keyword_match => return self.parseMatchExpr(),
        else => return self.parseCurlySuffixExpr(),
    }
}

/// BreakLabel <- COLON IDENTIFIER
fn parseBreakLabel(self: *Parser) Error!TokenIndex {
    _ = self.eatToken(.colon) orelse return null_node;
    return self.expectToken(.identifier);
}

/// IfExpr <- KEYWORD_if Expr Block ElseExpr?
fn parseIfExpr(self: *Parser) Error!Node.Index {
    const if_token = self.assertToken(.keyword_if);
    const condition = try self.expectExpr();
    const then_expr = try expectBlock(self);

    const else_expr = try self.parseElseExpr();
    if (else_expr == null_node) {
        return self.addNode(.{
            .tag = .@"if",
            .main_token = if_token,
            .data = .{
                .lhs = condition,
                .rhs = then_expr,
            },
        });
    }
    return self.addNode(.{
        .tag = .if_else,
        .main_token = if_token,
        .data = .{
            .lhs = condition,
            .rhs = try self.addExtra(Node.If{
                .then_expr = then_expr,
                .else_expr = else_expr,
            }),
        },
    });
}

/// ElseExpr <- KEYWORD_else (IfExpr / Block)
fn parseElseExpr(self: *Parser) Error!Node.Index {
    return if (self.eatToken(.keyword_else) == null)
        null_node
    else if (self.token_tags[self.tok_i] == .keyword_if)
        self.parseIfExpr()
    else
        self.expectBlock();
}

/// LoopExpr <- KEYWORD_loop LoopInput? Block ElseExpr?
/// LoopInput
///     <- (AMPERSAND? IDENTIFIER)+ KEYWORD_in (Expr (DOT2 Expr?)?)+ (COLON AssignExpr)?
///      / Expr (COLON AssignExpr)?
/// Condition-and-block and unconditional block forms, with optional continuations,
/// and conditional exhaustion branches are enabled. Iteration bindings and sources
/// pair positionally. Only direct sources may contain an open `start..` range.
fn parseLoopExpr(self: *Parser) Error!Node.Index {
    const loop_token = self.assertToken(.keyword_loop);
    if (loop_token >= 2 and self.token_tags[loop_token - 1] == .colon or self.token_tags[self.tok_i] == .eof)
        return self.failMsg(.{ .tag = .unsupported_loop, .token = loop_token });
    var capture_start = self.tok_i + @as(u32, @intFromBool(self.token_tags[self.tok_i] == .ampersand));
    if (self.token_tags[self.tok_i] == .ampersand) while (self.token_tags[capture_start] == .newline) {
        capture_start += 1;
    };
    if (self.token_tags[capture_start] == .identifier and
        (self.token_tags[capture_start + 1] == .keyword_in or self.token_tags[capture_start + 1] == .comma))
    {
        var bindings: std.ArrayList(Node.Index) = .empty;
        defer bindings.deinit(self.allocator);
        var sources: std.ArrayList(Node.Index) = .empty;
        defer sources.deinit(self.allocator);
        while (true) {
            const ref_token = self.eatToken(.ampersand);
            if (ref_token != null) self.eatNewLines();
            const identifier = try self.expectToken(.identifier);
            var binding = try self.addNode(.{ .tag = .identifier, .main_token = identifier, .data = .{ .lhs = 0, .rhs = 0 } });
            if (ref_token) |token| binding = try self.addNode(.{ .tag = .ref_of, .main_token = token, .data = .{ .lhs = 0, .rhs = binding } });
            try bindings.append(self.allocator, binding);
            if (self.eatToken(.comma) == null) break;
            self.eatNewLines();
        }
        _ = try self.expectToken(.keyword_in);
        while (true) {
            const source = try self.parseExprPrecedenceMode(.assignment, false, false, @max(1, bindings.items.len -| sources.items.len));
            if (source == 0) return self.failMsg(.{ .tag = .unsupported_range_loop, .token = loop_token });
            try sources.append(self.allocator, source);
            if (self.eatToken(.comma) == null) break;
            self.eatNewLines();
        }
        if (bindings.items.len != sources.items.len)
            return self.failMsg(.{ .tag = .unsupported_range_loop, .token = loop_token });
        const continuation = if (self.eatToken(.colon) != null) try self.expectSingleAssignExprStrict() else null_node;
        if (self.token_tags[self.tok_i] != .l_brace)
            return self.failMsg(.{ .tag = .unsupported_range_loop, .token = loop_token });
        const body = try self.expectBlock();
        if (self.token_tags[self.tok_i] == .colon)
            return self.failMsg(.{ .tag = .unsupported_range_loop, .token = loop_token });
        const else_expr = try self.parseElseExpr();
        const binding_span = try self.listToSpan(bindings.items);
        const source_span = try self.listToSpan(sources.items);
        return self.addNode(.{
            .tag = .loop_range,
            .main_token = loop_token,
            .data = .{ .lhs = try self.addExtra(Node.RangeLoop{
                .binding = bindings.items[0],
                .source = sources.items[0],
                .continuation = continuation,
                .body = body,
                .else_expr = else_expr,
                .bindings_start = binding_span.start,
                .bindings_end = binding_span.end,
                .sources_start = source_span.start,
                .sources_end = source_span.end,
            }), .rhs = if (else_expr != 0) else_expr else body },
        });
    }
    var condition = if (self.token_tags[self.tok_i] == .colon) null_node else condition: {
        const node = try self.parseExprPrecedence(.assignment, false, false);
        if (node == null_node) return self.fail(.expected_expr);
        break :condition node;
    };
    const continuation = if (self.eatToken(.colon) != null) try self.expectSingleAssignExprStrict() else null_node;
    const body = if (self.token_tags[self.tok_i] == .l_brace) body: {
        if (condition != 0 and (self.nodes.items(.tag)[condition] == .in or
            (self.nodes.items(.tag)[condition] == .range and self.nodes.items(.tag)[self.nodes.items(.data)[condition].lhs] == .in)))
            return self.failMsg(.{ .tag = .unsupported_loop, .token = loop_token });
        break :body try self.expectBlock();
    } else body: {
        if (condition == 0 or continuation != 0)
            return self.failMsg(.{ .tag = .unsupported_loop, .token = loop_token });
        switch (self.nodes.items(.tag)[condition]) {
            .block, .block_two, .block_newline, .block_two_newline => {},
            else => return self.failMsg(.{ .tag = .unsupported_loop, .token = loop_token }),
        }
        const block = condition;
        condition = null_node;
        break :body block;
    };
    if (self.token_tags[self.tok_i] == .keyword_else) {
        if (condition == 0) return self.failMsg(.{ .tag = .unsupported_loop, .token = loop_token });
        const else_expr = try self.parseElseExpr();
        return self.addNode(.{
            .tag = .loop_else,
            .main_token = loop_token,
            .data = .{ .lhs = condition, .rhs = try self.addExtra(Node.LoopElse{ .continuation = continuation, .body = body, .else_expr = else_expr }) },
        });
    }
    return self.addNode(.{
        .tag = if (continuation != 0) .loop_cont else .loop_condition,
        .main_token = loop_token,
        .data = .{ .lhs = condition, .rhs = if (continuation != 0) try self.addExtra(Node.LoopCont{ .continuation = continuation, .body = body }) else body },
    });
}

/// AssignExpr <- Expr (AssignOp Expr)?
/// AssignOp
///     <- ASTERISKEQUAL
///      / SLASHEQUAL
///      / PERCENTEQUAL
///      / PLUSEQUAL
///      / MINUSEQUAL
///      / LARROW2EQUAL
///      / EQUAL
fn parseAssignExpr(self: *Parser) Error!Node.Index {
    const lhs = try self.parseExpr();
    if (lhs == null_node) {
        return null_node;
    }
    // const tok = self.token_tags[self.tok_i];
    // if (tok == .comma) {
    //     // TODO: handle multi-assign
    // }
    const tag = assignOpNode(self.token_tags[self.tok_i]) orelse return lhs;
    return self.addNode(.{
        .tag = tag,
        .main_token = self.nextToken(),
        .data = .{
            .lhs = lhs,
            .rhs = try self.expectExpr(),
        },
    });
}

fn expectSingleAssignExprStrict(self: *Parser) Error!Node.Index {
    const lhs = try self.parseExprStrict();
    if (lhs == null_node) {
        return self.fail(.expected_expr_or_assignment);
    }
    const tag = assignOpNode(self.token_tags[self.tok_i]) orelse return lhs;
    return self.addNode(.{
        .tag = tag,
        .main_token = self.nextToken(),
        .data = .{
            .lhs = lhs,
            .rhs = try self.expectExpr(),
        },
    });
}

fn assignOpNode(tok: Token.Tag) ?Node.Tag {
    return switch (tok) {
        .asterisk_equal => .assign_mul,
        .slash_equal => .assign_div,
        .percent_equal => .assign_mod,
        .plus_equal => .assign_add,
        .minus_equal => .assign_sub,
        .equal => .assign,
        else => null,
    };
}

/// Block <- LBRACE (Decl / ExprStmt)* Expr? RBRACE
/// ExprStmt <- Expr NEWLINE
fn parseBlock(self: *Parser) Error!Node.Index {
    const lbrace = self.eatToken(.l_brace) orelse return null_node;
    const scratch_top = self.scratch.items.len;
    defer self.scratch.shrinkRetainingCapacity(scratch_top);
    while (true) {
        switch (self.token_tags[self.tok_i]) {
            .newline => self.tok_i += 1,
            .r_brace => {
                self.tok_i += 1;
                break;
            },
            .eof => return self.failExpected(.r_brace),
            .keyword_let => {
                const decl = self.parseDecl() catch |err| switch (err) {
                    error.OutOfMemory => return err,
                    error.ParseError => {
                        self.findNextStmt();
                        continue;
                    },
                };
                try self.scratch.append(self.allocator, decl);
            },
            else => {
                const expr = self.parseAssignExpr() catch |err| switch (err) {
                    error.OutOfMemory => return err,
                    error.ParseError => {
                        self.findNextStmt();
                        continue;
                    },
                };
                if (expr == null_node) {
                    try self.warn(.expected_expr_or_assignment);
                    self.findNextStmt();
                    continue;
                }

                try self.scratch.append(self.allocator, expr);
                if (self.token_tags[self.tok_i] != .r_brace) {
                    try self.expectNewLine(.expected_newline_after_stmt);
                }
            },
        }
    }
    const statements = self.scratch.items[scratch_top..];
    switch (statements.len) {
        0 => return self.addNode(.{
            .tag = .block_two,
            .main_token = lbrace,
            .data = .{
                .lhs = 0,
                .rhs = 0,
            },
        }),
        1 => return self.addNode(.{
            .tag = .block_two,
            .main_token = lbrace,
            .data = .{
                .lhs = statements[0],
                .rhs = 0,
            },
        }),
        2 => return self.addNode(.{
            .tag = .block_two,
            .main_token = lbrace,
            .data = .{
                .lhs = statements[0],
                .rhs = statements[1],
            },
        }),
        else => {
            const span = try self.listToSpan(statements);
            return self.addNode(.{
                .tag = .block,
                .main_token = lbrace,
                .data = .{
                    .lhs = span.start,
                    .rhs = span.end,
                },
            });
        },
    }
}

fn expectBlock(self: *Parser) Error!Node.Index {
    const block = try self.parseBlock();
    if (block == null_node) {
        return self.fail(.expected_block);
    }
    return block;
}

// TODO: improve error messages
/// MatchExpr <- KEYWORD_match Expr LBRACE MatchProngList RBRACE
/// MatchProngList <- (MatchProng NEWLINE)*
// MatchProngList <- (NEWLINE* MatchProng NEWLINE+)*
fn parseMatchExpr(self: *Parser) Error!Node.Index {
    const match_token = self.assertToken(.keyword_match);
    const scratch_top = self.scratch.items.len;
    defer self.scratch.shrinkRetainingCapacity(scratch_top);
    try self.scratch.append(self.allocator, try self.expectExpr());
    while (self.eatToken(.comma) != null) {
        try self.scratch.append(self.allocator, try self.expectExpr());
    }
    const subjects = try self.addExtra(try self.listToSpan(self.scratch.items[scratch_top..]));
    self.scratch.shrinkRetainingCapacity(scratch_top);
    _ = try self.expectToken(.l_brace);
    // eat newlines to allow for
    // match x {
    //     1 => 1
    //
    //     2 => 2
    // }
    var newline = true;
    sw: switch (self.token_tags[self.tok_i]) {
        .r_brace => {},
        .newline => {
            self.tok_i += 1;
            newline = true;
            continue :sw self.token_tags[self.tok_i];
        },
        else => {
            if (!newline) {
                try self.warn(.expected_newline_after_match_prong);
            }
            const item = try self.parseMatchProng();
            if (item != null_node) {
                try self.scratch.append(self.allocator, item);
                newline = false;
                continue :sw self.token_tags[self.tok_i];
            }
        },
    }
    _ = try self.expectToken(.r_brace);
    const cases = try self.listToSpan(self.scratch.items[scratch_top..]);

    return self.addNode(.{
        .tag = .match,
        .main_token = match_token,
        .data = .{
            .lhs = subjects,
            .rhs = try self.addExtra(cases),
        },
    });
}

/// MatchProng <- MatchCase EQUALARROW AssignExpr
/// MatchCase <- MatchItem (COMMA MatchItem)* COMMA?
/// MatchPayload <- DOT IDENTIFIER LBRACKET IDENTIFIER RBRACKET
fn parseMatchProng(self: *Parser) Error!Node.Index {
    const scratch_top = self.scratch.items.len;
    defer self.scratch.shrinkRetainingCapacity(scratch_top);

    while (true) {
        const item = try self.parseMatchItem();
        if (item == null_node) break;
        try self.scratch.append(self.allocator, item);
        while (self.eatToken(.newline) != null) {}
        if (self.eatToken(.comma) == null) break;
        while (self.eatToken(.newline) != null) {}
    }
    if (scratch_top == self.scratch.items.len) {
        return null_node;
    }
    const arrow_token = try self.expectToken(.equal_arrow);

    const items = self.scratch.items[scratch_top..];
    switch (items.len) {
        0 => unreachable,
        1 => return self.addNode(.{
            .tag = .match_case_one,
            .main_token = arrow_token,
            .data = .{
                .lhs = items[0],
                .rhs = try self.expectSingleAssignExprStrict(),
            },
        }),
        else => return self.addNode(.{
            .tag = .match_case,
            .main_token = arrow_token,
            .data = .{
                .lhs = try self.addExtra(try self.listToSpan(items)),
                .rhs = try self.expectSingleAssignExprStrict(),
            },
        }),
    }
}

/// MatchItem <- Expr ((DOTDOT / DOTDOTEQUAL) Expr)?
fn parseMatchItem(self: *Parser) Error!Node.Index {
    const bracket: ?TokenIndex = if (self.token_tags[self.tok_i] == .period and
        self.token_tags[self.tok_i + 1] == .identifier)
    blk: {
        var next = self.tok_i + 2;
        while (self.token_tags[next] == .newline) : (next += 1) {}
        break :blk if (self.token_tags[next] == .l_bracket) next else null;
    } else null;
    if (bracket) |open| {
        const period = self.nextToken();
        const tag = self.nextToken();
        self.tok_i = open + 1;
        self.eatNewLines();
        _ = try self.expectToken(.identifier);
        self.eatNewLines();
        _ = try self.expectToken(.r_bracket);
        // Keep the variant pattern separate from the binding. Match accessors
        // recover the binding from these validated tokens, without extra nodes.
        return self.addNode(.{ .tag = .enum_literal, .main_token = tag, .data = .{ .lhs = period, .rhs = undefined } });
    }
    const expr = try self.parseExprStrict();
    if (expr == null_node) {
        return null_node;
    }

    return switch (self.token_tags[self.tok_i]) {
        .period_period, .period_period_equal => return self.addNode(.{
            .tag = .range, // TODO rhs can't be null for match
            .main_token = self.nextToken(),
            .data = .{
                .lhs = expr,
                .rhs = try self.expectExprStrict(),
            },
        }),
        else => return expr,
    };
}

// TODO: use parseList or make it more like parseBlock, this is too long
/// ArrayLiteral <- LBRACKET (Expr COMMA)* Expr? RBRACKET
fn parseArrayLiteral(self: *Parser) Error!Node.Index {
    const lbracket = self.assertToken(.l_bracket);
    const scratch_top = self.scratch.items.len;
    defer self.scratch.shrinkRetainingCapacity(scratch_top);
    while (true) {
        self.eatNewLines();
        if (self.eatToken(.r_bracket) != null) break;
        const expr = try self.expectExpr();
        try self.scratch.append(self.allocator, expr);
        self.eatNewLines();
        switch (self.token_tags[self.tok_i]) {
            .comma => self.tok_i += 1,
            .r_bracket => {
                self.tok_i += 1;
                break;
            },
            .newline => unreachable,
            .colon, .r_brace, .r_paren, .eof => return self.failExpected(.r_bracket),
            // Likely just a missing comma; give error but continue parsing.
            else => try self.warn(.expected_comma_after_arg),
        }
    }
    const exprs = self.scratch.items[scratch_top..];
    switch (exprs.len) {
        0 => return self.addNode(.{
            .tag = .array_init_two,
            .main_token = lbracket,
            .data = .{
                .lhs = null_node,
                .rhs = null_node,
            },
        }),
        1 => return self.addNode(.{
            .tag = .array_init_two,
            .main_token = lbracket,
            .data = .{
                .lhs = exprs[0],
                .rhs = null_node,
            },
        }),
        2 => return self.addNode(.{
            .tag = .array_init_two,
            .main_token = lbracket,
            .data = .{
                .lhs = exprs[0],
                .rhs = exprs[1],
            },
        }),
        else => {
            const span = try self.listToSpan(exprs);
            return self.addNode(.{
                .tag = .array_init,
                .main_token = lbracket,
                .data = .{
                    .lhs = span.start,
                    .rhs = span.end,
                },
            });
        },
    }
}

// TODO: define InitList, for container only (and map?)
/// CurlySuffixExpr <- TypeExpr InitList?
///
/// InitList
///     <- LBRACE FieldInit (COMMA FieldInit)* COMMA? RBRACE
///      / LBRACE Expr (COMMA Expr)* COMMA? RBRACE
///      / LBRACE RBRACE
fn parseCurlySuffixExpr(self: *Parser) Error!Node.Index {
    const lhs = try self.parseTypeExpr();
    return lhs;
    // TODO
}

/// TypeExpr <- PrefixTypeOp* SuffixExpr
/// PrefixTypeOp <- AMPERSAND LBRACKET TypeExpr RBRACKET / AMPERSAND KEYWORD_mut? / ArrayTypeStart
/// ArrayTypeStart <- LBRACKET RBRACKET KEYWORD_mut?
fn parseTypeExpr(self: *Parser) Error!Node.Index {
    switch (self.token_tags[self.tok_i]) {
        .period_period => {
            const token = self.nextToken();
            switch (self.token_tags[self.tok_i]) {
                .identifier, .type_variable, .builtin, .l_bracket, .l_paren, .ampersand, .period_period, .keyword_struct, .keyword_union, .keyword_enum => {},
                else => return self.fail(.expected_type_expr),
            }
            return self.addNode(.{
                .tag = .range,
                .main_token = token,
                .data = .{ .lhs = 0, .rhs = try self.expectTypeExpr() },
            });
        },
        .ampersand => {
            const token = self.nextToken();
            self.eatNewLines();
            const mutable = self.eatToken(.keyword_mut) orelse 0;
            self.eatNewLines();
            if (self.token_tags[self.tok_i] == .l_bracket and self.token_tags[self.tok_i + 1] != .r_bracket) {
                if (mutable != 0) return self.fail(.expected_type_expr);
                _ = self.nextToken();
                self.eatNewLines();
                const child = try self.expectTypeExpr();
                self.eatNewLines();
                _ = try self.expectToken(.r_bracket);
                return self.addNode(.{
                    .tag = .array_view_type,
                    .main_token = token,
                    .data = .{ .lhs = 0, .rhs = child },
                });
            }
            return self.addNode(.{
                .tag = .ref_type,
                .main_token = token,
                .data = .{ .lhs = mutable, .rhs = try self.expectTypeExpr() },
            });
        },
        .l_bracket => {
            // TODO: probably try to have []T and if it's fail fallback to parseSuffixExpr
            const lbracket = self.nextToken();
            _ = try self.expectToken(.r_bracket);
            self.eatNewLines();
            const mutable = self.eatToken(.keyword_mut) orelse 0;
            self.eatNewLines();
            return self.addNode(.{
                .tag = .array_type,
                .main_token = lbracket,
                .data = .{
                    .lhs = mutable,
                    .rhs = try self.expectTypeExpr(),
                },
            });
        },
        else => return self.parseSuffixExpr(),
    }
}

fn expectTypeExpr(self: *Parser) Error!Node.Index {
    const node = try self.parseTypeExpr();
    if (node == null_node) {
        return self.fail(.expected_type_expr);
    }
    return node;
}

fn startsArrayViewType(self: *Parser) bool {
    if (self.token_tags[self.tok_i] != .ampersand) return false;
    var next = self.tok_i + 1;
    while (self.token_tags[next] == .newline) : (next += 1) {}
    return self.token_tags[next] == .l_bracket and self.token_tags[next + 1] != .r_bracket;
}

fn startsArrayType(self: *Parser) bool {
    if (self.token_tags[self.tok_i] != .l_bracket or self.token_tags[self.tok_i + 1] != .r_bracket) return false;
    var next = self.tok_i + 2;
    while (self.token_tags[next] == .newline) : (next += 1) {}
    return switch (self.token_tags[next]) {
        .keyword_mut, .identifier, .type_variable, .builtin, .l_bracket, .l_paren, .ampersand, .period_period => true,
        else => false,
    };
}

fn expectCallArg(self: *Parser) Error!Node.Index {
    // []T and []mut T are unambiguous; [] alone remains an array literal.
    // The semantic callee decides whether this argument is a type or a value.
    if (self.startsArrayType()) return self.expectTypeExpr();
    return self.expectExpr();
}

/// SuffixExpr <- PrimaryTypeExpr (SuffixOp / FnCallArguments)*
/// FnCallArguments <- LPAREN ExprList RPAREN
fn parseSuffixExpr(self: *Parser) Error!Node.Index {
    return self.parseSuffixFrom(try self.parsePrimaryTypeExpr());
}

fn parseSuffixFrom(self: *Parser, primary: Node.Index) Error!Node.Index {
    var res = primary;
    if (res == null_node) {
        return null_node;
    }

    while (true) {
        const suffix_op = try self.parseSuffixOp(res);
        if (suffix_op != null_node) {
            res = suffix_op;
            continue;
        }
        const lparen = self.eatToken(.l_paren) orelse return res;
        const is_ascription = blk: {
            if (self.nodes.items(.tag)[res] != .builtin_literal) break :blk false;
            const start = self.token_starts[self.nodes.items(.main_token)[res]];
            var lexer = Tokenizer.init(self.source[start..]);
            const token = lexer.next();
            break :blk std.mem.eql(u8, self.source[start..][0..token.end], "@as");
        };
        const params = try self.parseList(.r_paren, .expected_comma_after_arg, expectCallArg, is_ascription);
        res = try switch (params) {
            .zero_or_one => |param| self.addNode(.{
                .tag = .call_one,
                .main_token = lparen,
                .data = .{
                    .lhs = res,
                    .rhs = param,
                },
            }),
            .multi => |span| self.addNode(.{
                .tag = .call,
                .main_token = lparen,
                .data = .{
                    .lhs = res,
                    .rhs = try self.addExtra(span),
                },
            }),
        };
    }
}

// TODO: add doc comment
// TODO: complete all cases
fn parsePrimaryTypeExpr(self: *Parser) Error!Node.Index {
    switch (self.token_tags[self.tok_i]) {
        .type_variable => return self.addNode(.{
            .tag = .type_variable,
            .main_token = self.nextToken(),
            .data = .{ .lhs = 0, .rhs = 0 },
        }),
        .number_literal => return self.addNode(.{
            .tag = .number_literal,
            .main_token = self.nextToken(),
            .data = .{
                .lhs = undefined,
                .rhs = undefined,
            },
        }),
        .char_literal => return self.addNode(.{
            .tag = .char_literal,
            .main_token = self.nextToken(),
            .data = .{
                .lhs = undefined,
                .rhs = undefined,
            },
        }),
        .string_literal => return self.addNode(.{
            .tag = .string_literal,
            .main_token = self.nextToken(),
            .data = .{
                .lhs = undefined,
                .rhs = undefined,
            },
        }),
        .builtin => return self.addNode(.{
            .tag = .builtin_literal,
            .main_token = self.nextToken(),
            .data = .{
                .lhs = undefined,
                .rhs = undefined,
            },
        }),
        .l_paren => return self.parseFnProto(),
        // .keyword_if => return self.parseIf(expectTypeExpr), // do not add yet
        // .keyword_loop => return self.parseLoop(expectTypeExpr) // do not add yet
        // .keyword_match => return self.parseMatchExpr(), // do not add yet
        // TODO
        .keyword_struct, .keyword_union, .keyword_enum => return self.parseStruct(),
        // .keyword_struct,
        // .keyword_opaque,
        // .keyword_enum,
        // .keyword_union,
        // => return self.parseContainerDeclAuto(),
        .identifier => switch (self.token_tags[self.tok_i + 1]) {
            .colon => switch (self.token_tags[self.tok_i + 2]) {
                // TODO
                // .keyword_loop => {
                //     self.tok_i += 2;
                //     return self.parseLoop(expectTypeExpr);
                // },
                .l_brace => {
                    self.tok_i += 2;
                    return self.parseBlock();
                },
                else => return self.addNode(.{
                    .tag = .identifier,
                    .main_token = self.nextToken(),
                    .data = .{
                        .lhs = undefined,
                        .rhs = undefined,
                    },
                }),
            },
            else => return self.addNode(.{
                .tag = .identifier,
                .main_token = self.nextToken(),
                .data = .{
                    .lhs = undefined,
                    .rhs = undefined,
                },
            }),
        },
        // TODO: see README proposal
        .period => switch (self.token_tags[self.tok_i + 1]) {
            .l_bracket => return self.parseStructInit(0),
            .identifier => return self.addNode(.{
                .tag = .enum_literal,
                .data = .{
                    .lhs = self.nextToken(), // period
                    .rhs = undefined,
                },
                .main_token = self.nextToken(), // identifier
            }),
            else => return null_node,
        },
        else => return null_node,
    }
}

test "positional selectors reuse field access through chains calls annotations writes and OOM" {
    const source = "let pair=.[1,2]\nlet a=pair.0.1\nlet b=p.*.0\nlet c=make().0\nlet d=pair.0(0.1,1e-2)\nlet r=pair.0..pair.1\nlet s=pair.0..=2\nlet huge=pair.999999999999999999999999999999999999999999\nlet f:(x:`T)->`T=pair.0(x)\nlet main:()={pair.0=1\npair.1+=2\npair.0-=1\npair.1*=2\npair.0/=2\npair.1%=2\npair.0.1=3\np.*.0=4}\nlet text=\"{pair.0.1}:{pair.0(0.1)}\"";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    var count: usize = 0;
    for (ast.nodes.items(.tag), ast.nodes.items(.main_token), ast.nodes.items(.data)) |tag, main, data| {
        if (tag != .field_access) continue;
        count += 1;
        try std.testing.expectEqual(Token.Tag.period, ast.tokens.items(.tag)[main]);
        try std.testing.expectEqual(Token.Tag.number_literal, ast.tokens.items(.tag)[data.rhs]);
        for (ast.tokenSlice(data.rhs)) |byte| try std.testing.expect(std.ascii.isDigit(byte));
    }
    try std.testing.expect(count >= 20);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
}

test "positional selectors reject noncanonical digits and malformed suffixes under OOM" {
    for ([_][:0]const u8{
        "let x=pair.00",  "let x=pair.01",  "let x=pair.0x1",  "let x=pair.0b1",  "let x=pair.0o1",
        "let x=pair.1_0", "let x=pair.1e2", "let x=pair.1e+2", "let x=pair.1p-2", "let x=pair.1abc",
        "let x=pair.-1",  "let x=pair.+1",  "let x=pair.",     "let x=pair.0.01", "let x=pair.0.1e2",
        "let x=.[0=1]",   "let x=.[.0=1]",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "array literals support direct indexing slicing and chained suffixes under OOM" {
    const cases = [_]struct { expression: []const u8, tag: Node.Tag }{
        .{ .expression = "[1,2,3][0]", .tag = .array_access },
        .{ .expression = "[1,2,3][1..]", .tag = .slice },
        .{ .expression = "[1,2,3][..2]", .tag = .slice },
        .{ .expression = "[1,2,3][..]", .tag = .slice },
        .{ .expression = "[1,2,3][0..=1]", .tag = .slice },
        .{ .expression = "[1,2,3][-1]", .tag = .array_access },

        .{ .expression = "[[1,2],[3,4]][0][1]", .tag = .array_access },
        .{ .expression = "[1,2,3][1..][0]", .tag = .array_access },
        .{ .expression = "[1,2,3,][0]", .tag = .array_access },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let value={s}", .{case.expression}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(case.tag, ast.nodes.items(.tag)[node]);
        try std.testing.expectEqualStrings(case.expression, ast.getNodeSource(node));
        const operand = ast.nodes.items(.data)[node].lhs;
        try std.testing.expectEqualStrings("[", ast.tokenSlice(ast.firstToken(operand)));
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "anonymous constructors own named and positional operands with exact spans and OOM" {
    for ([_][:0]const u8{ ".[a=1,b=\"x\"]", ".[1,\"a\"]", ".[1,2]", ".[]", "Name.[a=.[1,2]]", "Name.[width]", ".[x,y]", ".[x=x,y=y]", ".[.red]", "Name.[.width]", ".[.red,1]" }) |expression| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let value={s}", .{expression}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(.struct_init, ast.nodes.items(.tag)[node]);
        const init = ast.fullStructInit(node).?;
        const range = ast.extraData(ast.nodes.items(.data)[node].rhs, Node.SubRange);
        try std.testing.expect(init.fields.ptr == ast.extra_data[range.start..range.end].ptr);
        try std.testing.expectEqual(std.mem.startsWith(u8, expression, "."), init.type_node == 0);
        try std.testing.expectEqualStrings(expression, ast.getNodeSource(node));
        if (std.mem.startsWith(u8, expression, ".[1")) {
            try std.testing.expectEqual(@as(usize, 2), init.fields.len);
            try std.testing.expectEqual(.number_literal, ast.nodes.items(.tag)[init.fields[0]]);
        }
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
    var ast = try parse(std.testing.allocator, "let a=[1,2]\nlet b=U.tag[1]\nlet c=.tag[1]\nlet d=U.none[]\nlet e=a[0]\nlet f=a[..]");
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const expected = [_]Node.Tag{ .array_init_two, .array_access, .array_access, .container_decl_arg, .array_access, .slice };
    for (ast.rootDecls(), expected) |decl, tag| try std.testing.expectEqual(tag, ast.nodes.items(.tag)[ast.decl(decl).ast.init_node]);
}

test "anonymous constructors reject mixed malformed and dotted assignments without panicking" {
    for ([_][:0]const u8{ "let a=.[a=1,2]", "let a=.[1,a=2]", "let a=Name.[.a=1]", "let a=.[", "let a=.[a=]", "let a=.[1,", "let a=.[a=1 b=2]", "let a=.[.a,b=1]", "let a=.[a=1,.b]", "let a=.[a=1,f()]", "let a=.[f(),a=1]" }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "constructor shorthand defers bare identifiers and preserves enum operands under OOM" {
    const cases = [_]struct { source: [:0]const u8, tags: []const Node.Tag }{
        .{ .source = "let value=Name.[width,height]", .tags = &.{ .identifier, .identifier } },
        .{ .source = "let value:Name=.[width,height]", .tags = &.{ .identifier, .identifier } },
        .{ .source = "let value=.[x,y]", .tags = &.{ .identifier, .identifier } },
        .{ .source = "let value=.[x=x,y=y]", .tags = &.{ .container_field, .container_field } },
        .{ .source = "let value=.[width,height=2,depth]", .tags = &.{ .identifier, .container_field, .identifier } },
        .{ .source = "let value=.[height=2,width]", .tags = &.{ .container_field, .identifier } },
        .{ .source = "let value=.[x,1]", .tags = &.{ .identifier, .number_literal } },
        .{ .source = "let value=Name.[.width]", .tags = &.{.enum_literal} },
        .{ .source = "let value=.[.red]", .tags = &.{.enum_literal} },
        .{ .source = "let value=.[.red,1]", .tags = &.{ .enum_literal, .number_literal } },
    };
    for (cases) |case| {
        var ast = try parse(std.testing.allocator, case.source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        const init = ast.fullStructInit(node).?;
        try std.testing.expectEqual(case.tags.len, init.fields.len);
        for (init.fields, case.tags) |operand, expected| try std.testing.expectEqual(expected, ast.nodes.items(.tag)[operand]);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{case.source});
    }
}

test "constructor shorthand preserves structural operands and token ranges" {
    const source = "let f:()=Rectangle.[width,height=2,depth,]";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);

    for (ast.nodes.items(.tag), 0..) |tag, i| if (tag == .struct_init) {
        const node: Node.Index = @intCast(i);
        const init = ast.fullStructInit(node).?;
        try std.testing.expectEqual(@as(usize, 3), init.fields.len);
        for (init.fields, [_][]const u8{ "width", "height=2", "depth" }, 0..) |field, text, index| {
            try std.testing.expectEqualStrings(text, ast.getNodeSource(field));
            try std.testing.expectEqual(if (index == 1) Node.Tag.container_field else Node.Tag.identifier, ast.nodes.items(.tag)[field]);
            if (index == 1) try std.testing.expect(ast.nodes.items(.data)[field].rhs != 0);
        }
        try std.testing.expectEqualStrings("Rectangle.[width,height=2,depth,]", ast.getNodeSource(node));
    };
    for ([_][:0]const u8{ "let f:()=R.[a=1,.b.c]", "let f:()=R.[.*]" }) |invalid| {
        var bad = try parse(std.testing.allocator, invalid);
        defer bad.deinit(std.testing.allocator);
        try std.testing.expect(bad.errors.len != 0);
    }
}

test "struct AST owns ordered members constructors attributes interpolation and exact source ranges" {
    const source = "@[public]\nlet A=struct {; fields\nx:int=0,\ny:str,\n@[public]\n@[stringify]\nlet toString:(self:A)->str=\"{self.x}:{self.y}\"\n}\nlet main:()={let a=A.[\nx=1, ; argument\ny=\"hé\",\n]\n@println(a)}";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const declaration = ast.decl(ast.rootDecls()[0]);
    try std.testing.expectEqual(@as(usize, 1), declaration.attributes.len);
    const members = ast.fullStruct(declaration.ast.init_node).?;
    try std.testing.expectEqual(@as(usize, 3), members.len);
    try std.testing.expectEqualStrings("struct {; fields\nx:int=0,\ny:str,\n@[public]\n@[stringify]\nlet toString:(self:A)->str=\"{self.x}:{self.y}\"\n}", ast.getNodeSource(declaration.ast.init_node));
    for (ast.nodes.items(.tag), 0..) |tag, i| if (tag == .struct_init) {
        const node: Node.Index = @intCast(i);
        const init = ast.fullStructInit(node).?;
        try std.testing.expectEqual(@as(usize, 2), init.fields.len);
        try std.testing.expectEqualStrings("A.[\nx=1, ; argument\ny=\"hé\",\n]", ast.getNodeSource(node));
    };
}

test "type constructor optional final comma preserves fields spans and OOM" {
    for ([_][:0]const u8{
        "let T=struct{x:int}",
        "let T=struct{x:int,y:str}",
        "let T=struct{x:int=1, y:int=2 ; final field\n\n}",
        "let T=struct{let f:()->int=1\nx:int\n}",
        "let T=struct{x:int,\nlet f:()->int=1\ny:int}",
        "let T=union{value:int}",
        "let T=union{value:int,none}",
        "let T=union{none ; final variant\n\n}",
        "let T=union{none, value:int\n}",
        "let T=enum{red}",
        "let T=enum{red,blue}",
        "let T=enum{red,blue ; final variant\n\n}",
        "let T=enum{red,blue,}",
        "let T=struct{x:int,}",
        "let T=union{none,}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(Node.Tag.container_decl, ast.nodes.items(.tag)[node]);
        const members = ast.fullStruct(node).?;
        try std.testing.expect(members.len != 0);
        const field = members[members.len - 1];
        try std.testing.expectEqual(Node.Tag.container_field, ast.nodes.items(.tag)[field]);
        const data = ast.nodes.items(.data)[field];
        const name = ast.tokenSlice(ast.nodes.items(.main_token)[field]);
        if (std.mem.eql(u8, name, "none") or std.mem.eql(u8, name, "red") or std.mem.eql(u8, name, "blue")) {
            try std.testing.expectEqual(@as(Node.Index, 0), data.lhs);
            try std.testing.expectEqual(@as(Node.Index, 0), data.rhs);
        } else {
            try std.testing.expect(data.lhs != 0);
        }
        try std.testing.expectEqualStrings("}", ast.tokenSlice(ast.lastToken(node)));
        try std.testing.expectEqualStrings(source[6..], ast.getNodeSource(node));
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "type constructor optional final comma rejects missing member separators and OOM" {
    for ([_][:0]const u8{
        "let T=struct{x:int y:int}",
        "let T=struct{x:int\ny:int}",
        "let T=struct{x:int ; not a separator\ny:int}",
        "let T=struct{x:int\nlet f:()->int=1\n}",
        "let T=struct{x:int\n@[public]\nlet f:()->int=1\n}",
        "let T=union{value:int none}",
        "let T=union{value:int\nnone}",
        "let T=union{none\nvalue:int}",
        "let T=union{none\nlet f:()->int=1\n}",
        "let T=enum{red blue}",
        "let T=enum{red ; not a separator\nblue}",
        "let T=enum{red\nlet f:()->int=1\n}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "malformed structs constructors and attributes recover without panicking" {
    for ([_][:0]const u8{
        "let A=struct",               "let A=struct {x}",           "let A=struct {x:int y:int}",
        "let A=struct {x:int=,}",     "let A=struct {@[public]\n}", "let A=struct {var x:int,}",
        "let a=A.[x=,]",              "let a=A.[x=]",               "let a=A.[x=1,.x.y]",
        "let A=struct {let f:()=\n}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
    }
}

fn parseStructInit(self: *Parser, type_node: Node.Index) Error!Node.Index {
    _ = self.assertToken(.period);
    const lbracket = self.assertToken(.l_bracket);
    const top = self.scratch.items.len;
    defer self.scratch.shrinkRetainingCapacity(top);
    var has_named = false;
    var has_positional = false;
    self.eatNewLines();
    while (self.token_tags[self.tok_i] != .r_bracket) {
        const assignment = self.token_tags[self.tok_i] == .identifier and self.token_tags[self.tok_i + 1] == .equal;
        const operand = if (assignment) blk: {
            if (has_positional) return self.fail(.mixed_initializer_operands);
            has_named = true;
            const name = self.assertToken(.identifier);
            _ = self.assertToken(.equal);
            self.eatNewLines();
            const value = try self.expectExpr();
            break :blk try self.addNode(.{ .tag = .container_field, .main_token = name, .data = .{ .lhs = 0, .rhs = value } });
        } else try self.expectExpr();
        // Bare identifiers stay raw: named context makes them same-name fields,
        // while an uncontextualized list of identifiers remains positional.
        if (!assignment and self.nodes.items(.tag)[operand] != .identifier) {
            if (has_named) return self.fail(.mixed_initializer_operands);
            has_positional = true;
        }
        try self.scratch.append(self.allocator, operand);
        self.eatNewLines();
        if (self.eatToken(.comma) == null) break;
        self.eatNewLines();
    }
    _ = try self.expectToken(.r_bracket);
    const range = try self.listToSpan(self.scratch.items[top..]);
    return self.addNode(.{ .tag = .struct_init, .main_token = lbracket, .data = .{ .lhs = type_node, .rhs = try self.addExtra(range) } });
}

fn parseStruct(self: *Parser) Error!Node.Index {
    const keyword = self.nextToken();
    const is_union = self.token_tags[keyword] == .keyword_union;
    const is_enum = self.token_tags[keyword] == .keyword_enum;
    if (is_enum and self.token_tags[self.tok_i] == .l_paren) return self.fail(.unsupported_enum_backing);
    _ = try self.expectToken(.l_brace);
    const top = self.scratch.items.len;
    defer self.scratch.shrinkRetainingCapacity(top);
    while (true) {
        _ = try self.eatDocComments();
        const member = switch (self.token_tags[self.tok_i]) {
            .newline => {
                self.tok_i += 1;
                continue;
            },
            .r_brace => break,
            .keyword_let => try self.parseDecl(),
            .at_sign_l_bracket => try self.expectAttrDecl(),
            .identifier => blk: {
                const name = self.nextToken();
                var after_name = self.tok_i;
                while (self.token_tags[after_name] == .newline) : (after_name += 1) {}
                const ty = if ((is_enum and self.token_tags[self.tok_i] != .colon) or
                    (is_union and (self.token_tags[self.tok_i] == .comma or self.token_tags[after_name] == .r_brace))) 0 else blk_type: {
                    _ = try self.expectToken(.colon);
                    break :blk_type try self.expectTypeExpr();
                };
                const value = if (self.eatToken(.equal) != null) try self.expectExpr() else 0;
                if (self.eatToken(.comma) == null) {
                    var next = self.tok_i;
                    while (self.token_tags[next] == .newline) : (next += 1) {}
                    if (self.token_tags[next] == .r_brace) {
                        self.tok_i = next;
                    } else {
                        _ = try self.expectToken(.comma);
                    }
                }
                break :blk try self.addNode(.{ .tag = .container_field, .main_token = name, .data = .{ .lhs = ty, .rhs = value } });
            },
            else => return self.fail(.expected_decl),
        };
        try self.scratch.append(self.allocator, member);
    }
    _ = self.nextToken();
    const members = try self.listToSpan(self.scratch.items[top..]);
    return self.addNode(.{ .tag = .container_decl, .main_token = keyword, .data = .{ .lhs = members.start, .rhs = members.end } });
}

/// SuffixOp
///     <- LBRACKET Expr ((DOTDOT / DOTDOTEQUAL) Expr?)? RBRACKET
///      / DOT IDENTIFIER
///      / DOT EXCLAMATIONMARK
///      / DOT ASTERISK
fn parseSuffixOp(self: *Parser, lhs: Node.Index) Error!Node.Index {
    switch (self.token_tags[self.tok_i]) {
        .l_bracket => {
            const lbracket = self.nextToken();
            while (self.token_tags[self.tok_i] == .newline) self.tok_i += 1;
            if ((self.token_tags[self.tok_i] == .period and self.token_tags[self.tok_i + 1] == .identifier and
                switch (self.token_tags[self.tok_i + 2]) {
                    .equal, .newline, .r_bracket => true,
                    .comma => legacy: {
                        var next = self.tok_i + 3;
                        while (self.token_tags[next] == .newline) : (next += 1) {}
                        break :legacy self.token_tags[next] != .r_bracket;
                    },
                    else => false,
                }) or self.token_tags[self.tok_i] == .r_bracket)
            {
                const top = self.scratch.items.len;
                defer self.scratch.shrinkRetainingCapacity(top);
                while (self.token_tags[self.tok_i] != .r_bracket) {
                    _ = try self.expectToken(.period);
                    const name = try self.expectToken(.identifier);
                    const value = if (self.eatToken(.equal) != null) try self.expectExpr() else 0;
                    try self.scratch.append(self.allocator, try self.addNode(.{ .tag = .container_field, .main_token = name, .data = .{ .lhs = 0, .rhs = value } }));
                    const comma = self.eatToken(.comma) != null;
                    while (self.token_tags[self.tok_i] == .newline) self.tok_i += 1;
                    if (!comma) break;
                }
                _ = try self.expectToken(.r_bracket);
                return self.addNode(.{ .tag = .container_decl_arg, .main_token = lbracket, .data = .{ .lhs = lhs, .rhs = try self.addExtra(try self.listToSpan(self.scratch.items[top..])) } });
            }
            const index_expr = if (self.token_tags[self.tok_i] == .period_period or self.token_tags[self.tok_i] == .period_period_equal)
                0
            else
                try self.parseExprPrecedence(.piped_call, false, true);
            if (index_expr == 0 and self.token_tags[self.tok_i] != .period_period and self.token_tags[self.tok_i] != .period_period_equal) return self.fail(.expected_expr);

            switch (self.token_tags[self.tok_i]) {
                .period_period, .period_period_equal => {
                    const range_token = self.nextToken();
                    const end_expr = try self.parseExpr();
                    _ = self.eatToken(.comma);
                    while (self.token_tags[self.tok_i] == .newline) self.tok_i += 1;
                    _ = try self.expectToken(.r_bracket);
                    return self.addNode(.{
                        .tag = .slice,
                        .main_token = lbracket,
                        .data = .{
                            .lhs = lhs,
                            .rhs = try self.addNode(.{
                                .tag = .range,
                                .main_token = range_token,
                                .data = .{
                                    .lhs = index_expr,
                                    .rhs = end_expr,
                                },
                            }),
                        },
                    });
                },
                else => {
                    _ = self.eatToken(.comma);
                    while (self.token_tags[self.tok_i] == .newline) self.tok_i += 1;
                    _ = try self.expectToken(.r_bracket);
                    return self.addNode(.{
                        .tag = .array_access,
                        .main_token = lbracket,
                        .data = .{
                            .lhs = lhs,
                            .rhs = index_expr,
                        },
                    });
                },
            }
        },
        .period => switch (self.token_tags[self.tok_i + 1]) {
            .l_bracket => return self.parseStructInit(lhs),
            .identifier, .number_literal => {
                if (self.token_tags[self.tok_i + 1] == .number_literal) {
                    var lexer: Tokenizer = .{
                        .buffer = self.source,
                        .index = self.token_starts[self.tok_i + 1],
                        .previous_tag = .period,
                    };
                    const token = lexer.next();
                    const selector = self.source[token.start..token.end];
                    // Validate spelling only: even an overflowing index is a
                    // syntactically valid selector for semantic lookup to reject.
                    if (selector.len > 1 and selector[0] == '0') return self.fail(.expected_suffix_op);
                    for (selector) |byte| {
                        if (!std.ascii.isDigit(byte)) return self.fail(.expected_suffix_op);
                    }
                }
                return self.addNode(.{
                    .tag = .field_access,
                    .main_token = self.nextToken(),
                    .data = .{
                        .lhs = lhs,
                        .rhs = self.nextToken(),
                    },
                });
            },
            .bang => return self.addNode(.{
                .tag = .unwrap,
                .main_token = self.nextToken(),
                .data = .{
                    .lhs = lhs,
                    .rhs = self.nextToken(),
                },
            }),
            .asterisk => return self.addNode(.{
                .tag = .deref,
                .main_token = self.nextToken(),
                .data = .{
                    .lhs = lhs,
                    .rhs = self.nextToken(),
                },
            }),
            else => {
                self.tok_i += 1;
                try self.warn(.expected_suffix_op);
                return null_node;
            },
        },
        else => return null_node,
    }
}

/// FnProto <- ParamDeclList (ARROW TypeExpr)?
/// ParamDeclList <- LPAREN (ParamDecl COMMA)* ParamDecl? RPAREN
fn parseFnProto(self: *Parser) Error!Node.Index {
    const fn_token = self.assertToken(.l_paren);

    // We want the fn proto node to be before its children in the array. TODO: why?
    const fn_proto_index = try self.reserveNode(.fn_proto);
    errdefer self.unreserveNode(fn_proto_index);
    const params = try self.parseList(.r_paren, .expected_comma_after_param, expectParamDecl, false);
    const ret_type = if (self.eatToken(.arrow) != null) try self.expectTypeExpr() else null_node;

    return switch (params) {
        .zero_or_one => |param| self.setNode(fn_proto_index, .{
            .tag = .fn_proto_one,
            .main_token = fn_token,
            .data = .{
                .lhs = param,
                .rhs = ret_type,
            },
        }),
        .multi => |span| self.setNode(fn_proto_index, .{
            .tag = .fn_proto,
            .main_token = fn_token,
            .data = .{
                .lhs = try self.addExtra(span),
                .rhs = ret_type,
            },
        }),
    };
}

/// ParamDecl <- (IDENTIFIER COLON)? TypeExpr
fn expectParamDecl(self: *Parser) Error!Node.Index {
    if (self.token_tags[self.tok_i] == .identifier and
        self.token_tags[self.tok_i + 1] == .colon)
    {
        self.tok_i += 2;
    }
    return self.expectTypeExpr();
}

/// Give a helpful error message for those transitioning from
/// C's 'struct Foo {};' to Nov's 'const Foo = struct {};'.
fn parseCStyleContainer(self: *Parser) Error!bool {
    const main_token = self.tok_i;
    switch (self.token_tags[self.tok_i]) {
        .keyword_enum, .keyword_union, .keyword_struct => {},
        else => return false,
    }
    const identifier = self.tok_i + 1;
    if (self.token_tags[identifier] != .identifier) return false;
    self.tok_i += 2;

    try self.warnMsg(.{
        .tag = .nov_style_container,
        .is_note = true,
        .token = identifier,
        .extra = .{ .expected_tag = self.token_tags[main_token] },
    });

    _ = try self.expectToken(.l_brace);
    // _ = try self.parseContainerMembers(); // TODO
    _ = try self.expectToken(.r_brace);
    try self.expectNewLine(.expected_newline_after_decl);
    return true;
}

/// ExprList <- (Expr COMMA)* Expr?
fn parseExprList(
    self: *Parser,
    comptime ending_token_tag: Token.Tag,
    comptime error_tag: Ast.Error.Tag,
) Error!SmallSpan {
    return self.parseList(ending_token_tag, error_tag, expectExpr, false);
}

const SmallSpan = union(enum) {
    zero_or_one: Node.Index,
    multi: Node.SubRange,
};

// this should ignore new lines and handle commas correctly
// it's fine to ignore new lines since everything is comma separated
fn parseList(
    self: *Parser,
    comptime ending_token_tag: Token.Tag,
    comptime error_tag: Ast.Error.Tag,
    comptime parseFn: fn (*Parser) Error!Node.Index,
    first_is_type: bool,
) Error!SmallSpan {
    if (self.eatToken(ending_token_tag) != null) {
        return .{ .zero_or_one = null_node };
    }

    const scratch_top = self.scratch.items.len;
    defer self.scratch.shrinkRetainingCapacity(scratch_top);
    var comma = true;
    sw: switch (self.token_tags[self.tok_i]) {
        ending_token_tag => self.tok_i += 1, // break
        .newline => {
            self.tok_i += 1;
            continue :sw self.token_tags[self.tok_i];
        },
        .comma => {
            if (comma) {
                _ = try parseFn(self); // should return the correct warning
                unreachable;
            }
            comma = true;
            self.tok_i += 1;
            continue :sw self.token_tags[self.tok_i];
        },
        else => {
            if (!comma) {
                try self.warn(error_tag);
            }
            const item = if (first_is_type and self.scratch.items.len == scratch_top)
                try self.expectTypeExpr()
            else
                try parseFn(self);
            try self.scratch.append(self.allocator, item);
            comma = false;
            continue :sw self.token_tags[self.tok_i];
        },
    }
    const items = self.scratch.items[scratch_top..];
    return switch (items.len) {
        0 => .{ .zero_or_one = null_node },
        1 => .{ .zero_or_one = items[0] },
        else => .{ .multi = try self.listToSpan(items) },
    };
}

fn listToSpan(self: *Parser, list: []const Node.Index) Allocator.Error!Node.SubRange {
    try self.extra_data.appendSlice(self.allocator, list);
    return .{
        .start = @intCast(self.extra_data.items.len - list.len),
        .end = @intCast(self.extra_data.items.len),
    };
}

fn addNode(self: *Parser, node: Ast.Node) Allocator.Error!Node.Index {
    const result: Node.Index = @intCast(self.nodes.len);
    try self.nodes.append(self.allocator, node);
    return result;
}

fn setNode(self: *Parser, index: usize, node: Ast.Node) Node.Index {
    self.nodes.set(index, node);
    return @intCast(index);
}

fn reserveNode(self: *Parser, tag: Ast.Node.Tag) Allocator.Error!usize {
    try self.nodes.resize(self.allocator, self.nodes.len + 1);
    self.nodes.items(.tag)[self.nodes.len - 1] = tag;
    return self.nodes.len - 1;
}

fn unreserveNode(self: *Parser, node_index: usize) void {
    if (self.nodes.len == node_index) {
        self.nodes.resize(self.allocator, self.nodes.len - 1) catch unreachable;
    } else {
        // There is a zombie node left in the tree
        // self.nodes.items(.tag)[node_index] = .no_op;
        // self.nodes.items(.main_token)[node_index] = self.tok_i;
    }
}

fn addExtra(self: *Parser, extra: anytype) Allocator.Error!Node.Index {
    const info = @typeInfo(@TypeOf(extra)).@"struct";
    try self.extra_data.ensureUnusedCapacity(self.allocator, info.field_names.len);
    const result: Node.Index = @intCast(self.extra_data.items.len);
    inline for (info.field_names, info.field_types) |name, field_type| {
        comptime std.debug.assert(field_type == Node.Index);
        self.extra_data.appendAssumeCapacity(@field(extra, name));
    }
    return result;
}

/// Returns current token and advances the token index
fn nextToken(self: *Parser) TokenIndex {
    const result = self.tok_i;
    self.tok_i += 1;
    return result;
}

fn expectToken(self: *Parser, tag: Token.Tag) Error!TokenIndex {
    if (self.token_tags[self.tok_i] != tag) {
        return self.failExpected(tag);
    }
    return self.nextToken();
}

fn expectNewLine(self: *Parser, error_tag: Ast.Error.Tag) Error!void {
    switch (self.token_tags[self.tok_i]) {
        .newline => self.tok_i += 1,
        .doc_comment => {
            try self.warnMsg(.{
                .tag = .same_line_doc_comment,
                .token = self.tok_i,
            });
            self.tok_i += 1;
            _ = self.eatToken(.newline);
        },
        else => try self.warn(error_tag),
    }
}

// TODO: result is weird because newline is a token and used like a semicolon
fn tokensOnSameLine(self: *Parser, tok1: TokenIndex, tok2: TokenIndex) bool {
    return std.mem.indexOfScalar(u8, self.source[self.token_starts[tok1]..self.token_starts[tok2]], '\n') == null;
}

fn eatNewLines(self: *Parser) void {
    while (self.token_tags[self.tok_i] == .newline) {
        self.tok_i += 1;
    }
}

/// Skips over doc comment tokens. Returns the first one, if any.
fn eatDocComments(self: *Parser) Allocator.Error!?TokenIndex {
    if (self.eatToken(.doc_comment)) |first_doc_comment| {
        while (true) {
            switch (self.token_tags[self.tok_i]) {
                .doc_comment, .newline => self.tok_i += 1,
                else => break,
            }
        }
        return first_doc_comment;
    }
    return null;
}

fn eatToken(self: *Parser, tag: Token.Tag) ?TokenIndex {
    return if (self.token_tags[self.tok_i] == tag) self.nextToken() else null;
}

fn assertToken(self: *Parser, tag: Token.Tag) TokenIndex {
    const token = self.nextToken();
    std.debug.assert(self.token_tags[token] == tag);
    return token;
}

fn findNextTopLevelDecl(self: *Parser) void {
    var level: usize = 0;
    while (true) : (self.tok_i += 1) {
        switch (self.token_tags[self.tok_i]) {
            .l_paren, .l_bracket, .l_brace => level += 1,
            .r_paren, .r_bracket, .r_brace => level -|= 1,
            .at_sign_l_bracket, .keyword_let => {
                if (level == 0) {
                    return;
                }
            },
            .newline => {
                if (level == 0) {
                    self.tok_i += 1;
                    return;
                }
            },
            .eof => return,
            else => {},
        }
    }
}

fn findNextStmt(self: *Parser) void {
    var level: usize = 0;
    while (true) : (self.tok_i += 1) {
        switch (self.token_tags[self.tok_i]) {
            .keyword_let => if (level == 0) return,
            .l_brace => level += 1,
            .r_brace => {
                if (level == 0) {
                    return;
                }
                level -= 1;
            },
            .newline => {
                if (level == 0) {
                    self.tok_i += 1;
                    return;
                }
            },
            .eof => return,
            else => {},
        }
    }
}

fn warnExpected(self: *Parser, expected_token: Token.Tag) Allocator.Error!void {
    @branchHint(.cold);
    try self.warnMsg(.{
        .tag = .expected_token,
        .token = self.tok_i,
        .extra = .{ .expected_tag = expected_token },
    });
}

fn warn(self: *Parser, error_tag: Ast.Error.Tag) Allocator.Error!void {
    @branchHint(.cold);
    try self.warnMsg(.{ .tag = error_tag, .token = self.tok_i });
}

fn warnMsg(self: *Parser, msg: Ast.Error) Allocator.Error!void {
    @branchHint(.cold);
    switch (msg.tag) {
        .expected_newline_after_decl,
        .expected_newline_after_stmt, // TODO: weird
        .expected_newline_after_attr,
        .expected_newline_or_else,
        .expected_newline_or_lbrace,
        // .expected_comma_after_field,
        .expected_comma_after_arg,
        .expected_comma_after_param,
        // .expected_comma_after_initializer,
        // .expected_comma_after_match_prong,
        // .expected_comma_after_for_operand,
        // .expected_comma_after_capture,
        // .expected_token,
        .expected_block,
        .expected_block_or_assignment,
        // .expected_block_or_expr,
        // .expected_block_or_field,
        // .expected_expr, // TODO: not prev?
        .expected_expr_or_assignment,
        // .expected_labelable,
        .expected_param_list,
        .expected_prefix_expr,
        // .expected_primary_type_expr,
        .expected_suffix_op,
        .expected_type_expr,
        // .expected_loop_payload,
        // .expected_container,
        => if (msg.token != 0) {
            // => if (msg.token != 0 and !self.tokensOnSameLine(msg.token - 1, msg.token)) {
            var copy = msg;
            copy.token_is_prev = true;
            copy.token -= 1;
            return self.errors.append(self.allocator, copy);
        },
        else => {},
    }
    try self.errors.append(self.allocator, msg);
}

fn failExpected(self: *Parser, expected_token: Token.Tag) Error {
    @branchHint(.cold);
    return self.failMsg(.{
        .tag = .expected_token,
        .token = self.tok_i,
        .extra = .{ .expected_tag = expected_token },
    });
}

fn fail(self: *Parser, tag: Ast.Error.Tag) Error {
    @branchHint(.cold);
    return self.failMsg(.{ .tag = tag, .token = self.tok_i });
}

fn failMsg(self: *Parser, msg: Ast.Error) Error {
    @branchHint(.cold);
    try self.warnMsg(msg);
    return error.ParseError;
}

fn testParseAllocationFailures(allocator: Allocator, source: [:0]const u8) !void {
    var ast = try parse(allocator, source);
    defer ast.deinit(allocator);
    try std.testing.expectEqual(Token.Tag.eof, ast.tokens.items(.tag)[ast.tokens.len - 1]);
    try std.testing.expectEqual(source.len, ast.tokens.items(.start)[ast.lastToken(0)]);
}

test "inferred closures preserve markers grammar source bounds and OOM" {
    const source = "let f=(x, y:int){x+y}\nlet g=(x)->int{x*2}\nlet h=(x:&int){x}\nlet z=(){@print(1)\n}\nlet t=(Name)->Name\nlet d:(x:int)={}\nlet nested=(x){(y){x+y}}\nlet text=\"{map((x){\"{x}\"})}\"";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const roots = ast.rootDecls();
    for (roots[0..4], 0..) |root, i| {
        const node = ast.decl(root).ast.init_node;
        const closure = ast.functionExpr(node).?;
        try std.testing.expectEqual(i != 1, closure.proto.ast.infer_result);
        const result = ast.nodes.items(.data)[closure.proto.ast.proto_node].rhs;
        try std.testing.expect(result != 0);
        if (i != 1) {
            try std.testing.expect(closure.proto.ast.return_type == null);
            try std.testing.expectEqual(Node.Tag.inferred_type, ast.nodes.items(.tag)[result]);
            try std.testing.expectEqualStrings(")", ast.tokenSlice(ast.firstToken(result)));
            try std.testing.expectEqual(ast.firstToken(result), ast.lastToken(result));
            try std.testing.expect(ast.lastToken(closure.proto.ast.proto_node) < ast.firstToken(closure.body));
        }
        try std.testing.expectEqualStrings("(", ast.tokenSlice(ast.firstToken(node)));
        try std.testing.expectEqualStrings("}", ast.tokenSlice(ast.lastToken(node)));
        var iterator = closure.proto.iterate(&ast);
        if (i != 3) {
            const param = iterator.next().?;
            try std.testing.expectEqual(i < 2, param.inferred);
            try std.testing.expectEqualStrings("x", ast.tokenSlice(param.name_token.?));
            try std.testing.expect(param.type_expr != 0);
            if (param.inferred) {
                try std.testing.expectEqual(Node.Tag.inferred_type, ast.nodes.items(.tag)[param.type_expr]);
                try std.testing.expectEqual(param.name_token.?, ast.firstToken(param.type_expr));
                try std.testing.expectEqual(param.name_token.?, ast.lastToken(param.type_expr));
            }
        }
        if (i == 0) try std.testing.expect(!iterator.next().?.inferred);
        try std.testing.expect(iterator.next() == null);
    }
    const type_proto = ast.fullFnProto(ast.decl(roots[4]).ast.init_node).?;
    try std.testing.expect(!type_proto.ast.infer_result);
    var types = type_proto.iterate(&ast);
    const type_param = types.next().?;
    try std.testing.expect(!type_param.inferred);
    try std.testing.expect(type_param.name_token == null);
    try std.testing.expectEqual(Node.Tag.identifier, ast.nodes.items(.tag)[type_param.type_expr]);
    try std.testing.expect(!ast.fullFnProto(ast.decl(roots[5]).ast.type_node).?.ast.infer_result);
    for (ast.nodes.items(.tag), 0..) |tag, index| {
        if (tag == .inferred_type) {
            const data = ast.nodes.items(.data)[index];
            try std.testing.expectEqual(@as(Node.Index, 0), data.lhs);
            try std.testing.expectEqual(@as(Node.Index, 0), data.rhs);
        }
        try std.testing.expect(ast.firstToken(@intCast(index)) < ast.tokens.len);
        try std.testing.expect(ast.lastToken(@intCast(index)) < ast.tokens.len);
    }
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    for ([_][:0]const u8{ "let f=(x){", "let f=(x,y:){x}", "let f=(x){(y){", "let f=(x) x*2" }) |broken| {
        var recovered = try parse(std.testing.allocator, broken);
        defer recovered.deinit(std.testing.allocator);
        try std.testing.expect(recovered.errors.len != 0);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{broken});
    }
}

test "generic closures preserve structural signatures local functions and immediate calls under OOM" {
    const source = "let main:()={let identity=(value:`T)->`T{value}\nlet local:(value:`U)->`U=value\n@print((item:`V)->`V{item}(true),local(false))\n}";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const body = ast.declFunction(ast.rootDecls()[0]).?.body;
    var buffer: [2]Node.Index = undefined;
    const statements = ast.fullBlock(&buffer, body).?.ast.statements;
    const closure = ast.functionExpr(ast.decl(statements[0]).ast.init_node).?;
    const proto = closure.proto;
    var params = proto.iterate(&ast);
    const param = params.next().?;
    try std.testing.expectEqual(Ast.Node.Tag.type_variable, ast.nodes.items(.tag)[param.type_expr]);
    try std.testing.expectEqualStrings("`T", ast.tokenSlice(ast.firstToken(proto.ast.return_type.?)));
    try std.testing.expect(ast.declFunction(statements[1]) != null);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
}

test "closures preserve function expression views delimiters comments and parser OOM" {
    const source = "let make=(base:int)->(int)->int {\n; capture\n(value:int)->int {base+value}\n}\nlet instant=()->int {7}()\n";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const declaration = ast.rootDecls()[0];
    const node = ast.decl(declaration).ast.init_node;
    const function = ast.functionExpr(node).?;
    try std.testing.expectEqual(function.proto.ast.proto_node, ast.declFunction(declaration).?.proto_node);
    try std.testing.expectEqual(function.body, ast.declFunction(declaration).?.body);
    try std.testing.expectEqualStrings("(", ast.tokenSlice(ast.firstToken(node)));
    try std.testing.expectEqualStrings("}", ast.tokenSlice(ast.lastToken(node)));
    var buffer: [2]Node.Index = undefined;
    const inner = ast.fullBlock(&buffer, function.body).?.ast.statements[0];
    try std.testing.expect(ast.functionExpr(inner) != null);
    const immediate = ast.fullCall(ast.decl(ast.rootDecls()[1]).ast.init_node).?;
    try std.testing.expect(ast.functionExpr(immediate.ast.fn_expr) != null);
    try std.testing.expectEqualStrings(")", ast.tokenSlice(ast.lastToken(ast.decl(ast.rootDecls()[1]).ast.init_node)));
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    for ([_][:0]const u8{
        "let f=()->int {", "let f=(x:int)->int {return", "let f=(x:)->int {}", "let f=()->int {()->int {",
    }) |broken| {
        var recovered = try parse(std.testing.allocator, broken);
        defer recovered.deinit(std.testing.allocator);
        try std.testing.expect(recovered.errors.len != 0);
        try std.testing.expectEqual(Token.Tag.eof, recovered.tokens.items(.tag)[recovered.lastToken(0)]);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{broken});
    }
}

test "constructor trailing comma preserves single payload nodes tokens and OOM" {
    for ([_][:0]const u8{
        "let x=U.tag[1,]",
        "let x=.tag[\n1,\n]",
        "let x=U.tag[\n.red,\n]",
        "let x=.tag[.[x=1],]",
        "let x=U.tag[(x:int)->int{x},]",
        "let x=U.tag[\n1..=2,\n]",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        const tag = ast.nodes.items(.tag)[node];
        try std.testing.expect(tag == .array_access or tag == .slice);
        try std.testing.expect(ast.hasTrailingComma(node));
        try std.testing.expectEqualStrings("]", ast.tokenSlice(ast.lastToken(node)));
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
    for ([_][:0]const u8{ "let x=U.tag[1,,]", "let x=U.tag[1,2]", "let x=U.tag[1..2,,]", "let x=U.tag[,]" }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
    }
}

test "inclusive string slicing preserves operators omitted bounds spans and OOM" {
    for ([_][:0]const u8{ "let x=text[1..=2]", "let x=text[..=2]", "let x=text[1..=]", "let x=text[..=]" }, 0..) |source, i| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        const view = ast.fullSlice(node).?.ast;
        try std.testing.expectEqualStrings("..=", ast.tokenSlice(ast.nodes.items(.main_token)[ast.nodes.items(.data)[node].rhs]));
        try std.testing.expectEqual(i == 0 or i == 2, view.start != 0);
        try std.testing.expectEqual(i < 2, view.end != 0);
        try std.testing.expectEqualStrings("text", ast.tokenSlice(ast.firstToken(node)));
        try std.testing.expectEqualStrings("]", ast.tokenSlice(ast.lastToken(node)));
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "string slicing parser accessors delimiters and OOM" {
    const source = "let a=text[1..2]\nlet b=text[..2]\nlet c=text[1..]\nlet d=text[..]\nlet e=text[..][0..1]";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    for (ast.rootDecls(), 0..) |decl, i| {
        const node = ast.decl(decl).ast.init_node;
        const view = ast.fullSlice(node).?.ast;
        try std.testing.expectEqualStrings("text", ast.tokenSlice(ast.firstToken(node)));
        try std.testing.expectEqualStrings("]", ast.tokenSlice(ast.lastToken(node)));
        try std.testing.expectEqualStrings("[", ast.tokenSlice(view.lbracket));
        try std.testing.expectEqual(i != 1 and i != 3, view.start != 0);
        try std.testing.expectEqual(i != 2 and i != 3, view.end != 0);
        const range = ast.nodes.items(.data)[node].rhs;
        try std.testing.expectEqualStrings(if (view.start == 0) ".." else if (i == 4) "0" else "1", ast.tokenSlice(ast.firstToken(range)));
    }
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
}

test "source range types preserve prefix spans and expression range syntax" {
    const source = "let R=..u8\nlet A=[]..u8\nlet f:(r:..`T)->[]..`T\nlet g:()={let r=@as(..u8,0..1)\nlet a=[1,2]\nlet s=a[..1]\n}\n";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
    try std.testing.expectEqual(Node.Tag.range, ast.nodes.items(.tag)[node]);
    try std.testing.expectEqual(@as(Node.Index, 0), ast.nodes.items(.data)[node].lhs);
    try std.testing.expectEqualStrings("..u8", ast.getNodeSource(node));
    try std.testing.expectEqualStrings("[]..u8", ast.getNodeSource(ast.decl(ast.rootDecls()[1]).ast.init_node));
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
}

test "ascription parses explicit array and function types in ordinary call views" {
    const source = "let a = @as([]int, [])\nlet f = @as((n: int) -> int, id)\nlet s = \"{@as((int) -> int, id)(1)}\"\nlet other = @assert([1], true)";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const array = ast.fullCall(ast.decl(ast.rootDecls()[0]).ast.init_node).?;
    try std.testing.expectEqual(@as(usize, 2), array.ast.args.len);
    try std.testing.expectEqual(Node.Tag.array_type, ast.nodes.items(.tag)[array.ast.args[0]]);
    const function = ast.fullCall(ast.decl(ast.rootDecls()[1]).ast.init_node).?;
    try std.testing.expect(ast.fullFnProto(function.ast.args[0]) != null);
    try std.testing.expectEqualStrings("@as", ast.tokenSlice(ast.firstToken(function.ast.fn_expr)));
    try std.testing.expectEqualStrings(")", ast.tokenSlice(ast.lastToken(ast.decl(ast.rootDecls()[1]).ast.init_node)));
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
}

test "quoted interpolation recursively populates nested strings with exact spans and OOM" {
    const source = "let text=\"{\"a\"}:{greet(\"Ada\")}:{\"inner {greet(\"deep {name}\")}\"}:{f('{', '}', '\\'', '\\\\', '\\u{7d}')}:{\"\\\"\\u{7b}\\{\\}\"}:{@\"unbalanced { name\"}\"\nlet later=42";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const outer = ast.decl(ast.rootDecls()[0]).ast.init_node;
    const data = ast.nodes.items(.data)[outer];
    const expressions = ast.extra_data[data.lhs..data.rhs];
    try std.testing.expectEqual(@as(usize, 6), expressions.len);
    for (expressions, [_][]const u8{
        "\"a\"",                                 "greet(\"Ada\")",        "\"inner {greet(\"deep {name}\")}\"",
        "f('{', '}', '\\'', '\\\\', '\\u{7d}')", "\"\\\"\\u{7b}\\{\\}\"", "@\"unbalanced { name\"",
    }) |node, expected| {
        try std.testing.expect(node != 0);
        try std.testing.expectEqualStrings(expected, ast.getNodeSource(node));
    }
    const nested = ast.nodes.items(.data)[expressions[2]];
    try std.testing.expectEqual(@as(u32, 1), nested.rhs - nested.lhs);
    const call = ast.fullCall(ast.extra_data[nested.lhs]).?;
    const deep = ast.nodes.items(.data)[call.ast.args[0]];
    try std.testing.expectEqual(@as(u32, 1), deep.rhs - deep.lhs);
    try std.testing.expectEqualStrings("name", ast.getNodeSource(ast.extra_data[deep.lhs]));
    try std.testing.expectEqualStrings("let later=42", ast.getNodeSource(ast.rootDecls()[1]));
    try std.testing.expectEqualStrings(source, ast.getNodeSource(0));
    try std.testing.expectEqual(source.len, ast.tokens.items(.start)[ast.lastToken(0)]);
    var lexer = Tokenizer.init(source);
    var index: usize = 0;
    while (true) : (index += 1) {
        const token = lexer.next();
        try std.testing.expectEqual(token.tag, ast.tokens.items(.tag)[index]);
        try std.testing.expectEqual(token.start, ast.tokens.items(.start)[index]);
        if (token.tag == .eof) break;
    }
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
}

test "quoted interpolation rejects outside syntax but permits quoted punctuation" {
    for ([_][:0]const u8{
        "let text=\"{{1}}\"",                  "let text=\"{f({1})}\"",
        "let text=\"{if true {1}}\"",          "let text=\"{return \"x\"}\"",
        "let text=\"{f(\"x\"); comment}\"",    "let text=\"{f(\"x\");;; doc}\"",
        "let text=\"{f(\"x\"):format}\"",      "let text=\"{f(\"x\")\\n}\"",
        "let text=\"{greet(\"Ada\",)} {f(}\"",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        const data = ast.nodes.items(.data)[node];
        try std.testing.expect(data.rhs > data.lhs);
        try std.testing.expectEqual(@as(Node.Index, 0), ast.extra_data[data.rhs - 1]);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
    for ([_][:0]const u8{
        "let text=\"{\"; : \\\\ \\{ \\}\"}\"",
        "let text=\"{f(';', ':', '{', '}', '\\\\')}\"",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const data = ast.nodes.items(.data)[ast.decl(ast.rootDecls()[0]).ast.init_node];
        try std.testing.expectEqual(@as(u32, 1), data.rhs - data.lhs);
        try std.testing.expect(ast.extra_data[data.lhs] != 0);
    }
}

test "quoted interpolation walks deeply nested strings without recursion" {
    const levels = 60;
    var source: ["let text=".len + levels * 4 + 3:0]u8 = undefined;
    @memcpy(source[0.."let text=".len], "let text=");
    var offset: usize = "let text=".len;
    for (0..levels) |_| {
        @memcpy(source[offset..][0..2], "\"{");
        offset += 2;
    }
    @memcpy(source[offset..][0..3], "\"a\"");
    offset += 3;
    for (0..levels) |_| {
        @memcpy(source[offset..][0..2], "}\"");
        offset += 2;
    }
    source[offset] = 0;
    var ast = try parse(std.testing.allocator, &source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    var node = ast.decl(ast.rootDecls()[0]).ast.init_node;
    for (0..levels) |_| {
        try std.testing.expectEqual(Node.Tag.string_literal, ast.nodes.items(.tag)[node]);
        const data = ast.nodes.items(.data)[node];
        try std.testing.expectEqual(@as(u32, 1), data.rhs - data.lhs);
        node = ast.extra_data[data.lhs];
        try std.testing.expect(node != 0);
    }
    try std.testing.expectEqualStrings("\"a\"", ast.getNodeSource(node));
    try std.testing.expectEqualStrings(&source, ast.getNodeSource(0));
}

test "quoted interpolation retains EOF diagnostics and malformed input ownership" {
    const source = "let text=\"{\"nested {greet(\"Ada\")}\"}\"\nlet broken=";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 1), ast.errors.len);
    var lexer = Tokenizer.init(source);
    var original_eof: TokenIndex = 0;
    while (lexer.next().tag != .eof) : (original_eof += 1) {}
    try std.testing.expectEqual(original_eof, ast.errors[0].token);
    try std.testing.expectEqual(source.len, ast.tokens.items(.start)[original_eof]);
    try std.testing.expect(original_eof < ast.lastToken(0));
    for ([_][:0]const u8{
        source,                       "let text=\"{greet(\"Ada\")}", "let text=\"{\"unterminated",
        "let text=\"{'unterminated}", "let text=\"{\"x\n\"}\"",      "let text=\"{\"x\x00\"}\"",
    }) |raw| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{raw});
    }
}

test "interpolation preserves root EOF and original token indices" {
    for ([_][:0]const u8{
        "let text=\"{f(1)}\"\nlet later=42\n; trailing",
        "let text=\"{f(1)}:{g(2)}\"\nlet later=42\n; trailing",
        "let text=\"{f(}:{g(2)}:{h(3)}\"\nlet later=42\n; trailing",
        "let text=\"{f(1)}:{g(}\"\nlet later=42\n; trailing",
        "let text=\"{return 1}\"\nlet later=42\n; trailing",
        "let text=\"{f(1)\"\nlet later=42\n; trailing",
        "let text=\"{\\\"quoted\\\"}\"\nlet later=42\n; trailing",
        "let text=\"\\{literal\\}\"\nlet later=42\n; trailing",
        "let text=\"plain\"\nlet later=42\n; trailing",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const last = ast.lastToken(0);
        try std.testing.expectEqual(Token.Tag.eof, ast.tokens.items(.tag)[last]);
        try std.testing.expectEqual(source.len, ast.tokens.items(.start)[last]);
        try std.testing.expectEqualStrings("", ast.tokenSlice(last));
        try std.testing.expectEqualStrings(source, ast.getNodeSource(0));
        try std.testing.expectEqualStrings("let later=42", ast.getNodeSource(ast.rootDecls()[1]));
        var lexer = Tokenizer.init(source);
        var index: usize = 0;
        while (true) : (index += 1) {
            const token = lexer.next();
            try std.testing.expectEqual(token.tag, ast.tokens.items(.tag)[index]);
            try std.testing.expectEqual(token.start, ast.tokens.items(.start)[index]);
            if (token.tag == .eof) break;
        }
        const original_count = index + 1;
        // No synthetic EOF is needed if no fragment tokens were appended.
        if (ast.tokens.len != original_count) {
            try std.testing.expect(last > index);
            try std.testing.expectEqual(Token.Tag.eof, ast.tokens.items(.tag)[last - 1]);
            try std.testing.expect(ast.tokens.items(.start)[last - 1] < source.len);
        }
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "interpolation retains original EOF diagnostic indices" {
    for ([_][:0]const u8{
        "let text=\"{f(1)}\"\nlet broken=",
        "let text=\"{f(1)}:{g(2)}\"\nlet broken=",
        "let text=\"{f(}:{g(2)}\"\nlet broken=",
        "let text=\"{f(1)}:{g(}\"\nlet broken=",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 1), ast.errors.len);
        try std.testing.expectEqual(Ast.Error.Tag.expected_expr, ast.errors[0].tag);
        const error_token = ast.errors[0].token;
        var lexer = Tokenizer.init(source);
        var original_eof: TokenIndex = 0;
        while (lexer.next().tag != .eof) : (original_eof += 1) {}
        try std.testing.expectEqual(original_eof, error_token);
        try std.testing.expectEqual(Token.Tag.eof, ast.tokens.items(.tag)[error_token]);
        try std.testing.expectEqual(source.len, ast.tokens.items(.start)[error_token]);
        try std.testing.expectEqual(source.len, ast.tokens.items(.start)[ast.lastToken(0)]);
        try std.testing.expect(error_token < ast.lastToken(0));
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "interpolation nodes share identities and retain original source offsets" {
    const source = "let text = \"a{outer(inner(1), 2)}b{n + 1}c\\{literal\\}\"";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const string = ast.decl(ast.rootDecls()[0]).ast.init_node;
    const data = ast.nodes.items(.data)[string];
    const expressions = ast.extra_data[data.lhs..data.rhs];
    try std.testing.expectEqual(@as(usize, 2), expressions.len);
    try std.testing.expect(expressions[0] > string and expressions[1] > expressions[0]);
    try std.testing.expect(ast.fullCall(expressions[0]) != null);
    try std.testing.expectEqual(Node.Tag.add, ast.nodes.items(.tag)[expressions[1]]);
    for (expressions, [_][]const u8{ "outer(inner(1), 2)", "n + 1" }) |node, expected| {
        const first = ast.firstToken(node);
        const last = ast.lastToken(node);
        const starts = ast.tokens.items(.start);
        try std.testing.expectEqualStrings(expected, source[starts[first] .. starts[last] + ast.tokenSlice(last).len]);
    }
    for ([_][:0]const u8{ source, "let text = \"{f(1,)}:{f(} {return 1}\"" }) |raw| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{raw});
    }
}

test "parser ownership survives allocation failures" {
    const sources = [_][:0]const u8{
        "",
        "let answer: int = 1 + 2",
        "let arrays = [[\n], [1,], [1, 2, 3,\n],]\nlet broken = [1",
        "let broken = f(1,,2)\nlet invalid: (x: int,,y: int) = 0\nlet valid = 42",
        "let value = loop {}\nlet f: () = {\nloop {}\nlet valid = 42\nvalid\n}",
        "let f: () -> void = loop true {loop false {continue}\nif true {break}}",
        "let value = loop : tick() {break loop i < 10 : i += 1 {break 1 + 2}}",
        "let broken = loop true : i +=\nlet valid = 42",
        "let broken = loop : tick(",
        "let f: () = loop i in 0..10 {continue}",
        "let f: () = loop _ in -{{128}}..{0} {break}",
        "let broken = loop i in 0..\nlet valid = 42",
        "let broken = loop true : a[0] += 1 {break [1, 2, 3,]}",
        "let value = loop ready : {loop i < limit : {i += 1} {break}} {break 1}",
        "let value = loop : {tick()} {break 1}",
        "let value = loop ready : label: {tick()} {break 1}",
        "let add: (a: int, b: int, c: int) -> int = {\nlet sum = a + b\nlet result = sum + c\nresult\n}\nlet answer = add(1, 2, 3)",
        "let value = {\nlet broken =\nlet valid = 42\nvalid\n}\nlet missing =",
        "let a =\nlet b =\nlet c =\nlet d =\nlet e =\nlet f =\nlet g =\nlet h =",
    };
    for (sources) |source| {
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "array capability syntax owns optional mut tokens and nested child types" {
    for ([_][:0]const u8{ "[]int", "[]mut int", "[]mut []int", "[] []mut int", "[]\nmut\nint" }, 0..) |syntax, i| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let A = {s}", .{syntax}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(Node.Tag.array_type, ast.nodes.items(.tag)[node]);
        const data = ast.nodes.items(.data)[node];
        try std.testing.expectEqual(i == 1 or i == 2 or i == 4, data.lhs != 0);
        if (data.lhs != 0) try std.testing.expectEqualStrings("mut", ast.tokenSlice(data.lhs));
        try std.testing.expectEqualStrings("[", ast.tokenSlice(ast.firstToken(node)));
        try std.testing.expectEqual(ast.lastToken(data.rhs), ast.lastToken(node));
        if (i == 2 or i == 3) {
            try std.testing.expectEqual(Node.Tag.array_type, ast.nodes.items(.tag)[data.rhs]);
            try std.testing.expectEqual(i == 3, ast.nodes.items(.data)[data.rhs].lhs != 0);
        }
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "array capability syntax parses signatures generics refs builtins and trailing lists" {
    for ([_][:0]const u8{
        "let f: (a: []mut `T, b: &mut []mut `T,) -> []mut `T = a",
        "let A = []mut &mut int\nlet B = []mut (int) -> []mut int",
        "let A = []mut Option([]mut int,)\nlet B = Option([]mut []int, [] []mut int,)",
        "let x = @as([]\nmut\n[]int, [],)\nlet T = @TypeOf(@as([]mut int, [],))",
        "let A = []mut @TypeOf(x)\nlet f: () = {let a: &[]mut int = &x\nlet mut b: []int = []\n}",
        "let x = f([]mut &int, []`T, []@TypeOf(x), [], [1, 2,],)",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        errdefer std.debug.print("array capability parser fixture: {s}\n", .{source});
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
    for ([_][:0]const u8{ "let A = []mut", "let A: []mut = []", "let A = f([]mut,)", "let A = []mut mut int" }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "readonly array view syntax owns child types and closing brackets under OOM" {
    for ([_][:0]const u8{ "&[int]", "&[[]mut int]", "&[`T]", "&[&[int]]", "&[&mut int]", "&[Option([]mut int)]", "&[(int) -> int]", "&\n[\nint\n]" }) |syntax| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let A = {s}", .{syntax}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(Node.Tag.array_view_type, ast.nodes.items(.tag)[node]);
        const data = ast.nodes.items(.data)[node];
        try std.testing.expectEqual(@as(Node.Index, 0), data.lhs);
        try std.testing.expect(data.rhs != 0);
        try std.testing.expectEqualStrings("&", ast.tokenSlice(ast.firstToken(node)));
        try std.testing.expectEqualStrings("]", ast.tokenSlice(ast.lastToken(node)));
        try std.testing.expect(ast.lastToken(data.rhs) < ast.lastToken(node));
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "readonly array view syntax preserves handle references and expression borrows" {
    const source = "let f:(a:&[int], b:&[[]mut int], c:&[`T], d:&[]int, e:&mut int)->&[int]=a\nlet x=@as(&[int],items)\nlet y=&owner\nlet z=&items[0]";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    var views: usize = 0;
    var references: usize = 0;
    var borrows: usize = 0;
    for (ast.nodes.items(.tag)) |tag| switch (tag) {
        .array_view_type => views += 1,
        .ref_type => references += 1,
        .ref_of => borrows += 1,
        else => {},
    };
    try std.testing.expectEqual(@as(usize, 5), views);
    try std.testing.expectEqual(@as(usize, 2), references);
    try std.testing.expectEqual(@as(usize, 2), borrows);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
}

test "readonly array view syntax rejects deferred mutable views and malformed children under OOM" {
    for ([_][:0]const u8{
        "let A:&mut [int]=x", "let A=&mut [int]", "let A:&mut\n[int]=x",
        "let A=&[int",        "let A=&[int,]",    "let A=&[mut int]",
        "let A=&[[]mut]",     "let A=&[\n]",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "local reference type parser distinguishes readonly mutable and expression borrows" {
    const source = "let f:()={let a:&i32 = &owner\nlet mut b:&mut []f64 = &items\nlet c:& &mut i32 = &owner\n}";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    errdefer for (ast.errors) |parse_error| {
        std.debug.print("reference parser: {s} at {s}\n", .{ @tagName(parse_error.tag), ast.tokenSlice(parse_error.token) });
    };
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    var types: usize = 0;
    var mutable: usize = 0;
    var expressions: usize = 0;
    for (ast.nodes.items(.tag), ast.nodes.items(.data), 0..) |tag, data, i| {
        if (tag == .ref_type) {
            types += 1;
            try std.testing.expectEqualStrings("&", ast.tokenSlice(ast.firstToken(@intCast(i))));
            if (data.lhs != 0) {
                mutable += 1;
                try std.testing.expectEqualStrings("mut", ast.tokenSlice(data.lhs));
            }
            try std.testing.expectEqual(ast.lastToken(data.rhs), ast.lastToken(@intCast(i)));
        } else if (tag == .ref_of) expressions += 1;
    }
    try std.testing.expectEqual(@as(usize, 4), types);
    try std.testing.expectEqual(@as(usize, 2), mutable);
    try std.testing.expectEqual(@as(usize, 3), expressions);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
}

test "zip iteration AST contract comments interpolation and allocation failures" {
    for ([_][:0]const u8{
        "let f=loop item,index in items,0.. {item} else {false}",
        "let f=loop &item, &other, index in items, others, 0.. {continue}",
        "let f=loop item,index in [1,2],0..=1 {}",
        "let f=loop item,index in \"é😀\",0.. {}",
        "let f=loop item in 0.. {}",
        "let f=loop & ; loan\nitem, ; capture\nindex in ; source\nitems, ; counter\n0.. ; body\n{continue} else {}",
        "let f=loop item,index in items,0.. {@println(\"{item}:{index}\")} else {}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        errdefer std.debug.print("zip parser fixture: {s}\n", .{source});
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        var found = false;
        for (ast.nodes.items(.tag), 0..) |tag, index| {
            if (tag != .loop_range) continue;
            found = true;
            const node: Node.Index = @intCast(index);
            const loop = ast.fullRange(node).?;
            const bindings = ast.iterationBindings(node);
            const sources = ast.iterationSources(node);
            try std.testing.expect(bindings.len != 0);
            try std.testing.expectEqual(bindings.len, sources.len);
            try std.testing.expectEqual(loop.binding, bindings[0]);
            try std.testing.expectEqual(loop.source, sources[0]);
            try std.testing.expectEqualStrings("loop", ast.tokenSlice(ast.firstToken(node)));
            try std.testing.expectEqualStrings("}", ast.tokenSlice(ast.lastToken(node)));
            for (sources) |input| {
                if (ast.nodes.items(.tag)[input] != .range) continue;
                if (ast.nodes.items(.data)[input].rhs == 0) {
                    try std.testing.expectEqualStrings("..", ast.tokenSlice(ast.lastToken(input)));
                    try std.testing.expectEqual(ast.nodes.items(.main_token)[input], ast.lastToken(input));
                }
            }
        }
        try std.testing.expect(found);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "iteration continuations preserve fields lists spans interpolation and allocation cleanup" {
    for ([_][:0]const u8{
        "let f=loop item in items : index += 1 {}",
        "let f=loop item in [1,2] : index += 1 {continue} else {false}",
        "let f=loop rune in \"é😀\" : tick() {break rune} else {'?'}",
        "let f=loop i in 0..2 : tick() {}",
        "let f=loop i in 0..=2 : tick() {} else {}",
        "let f=loop &item in items : tick() {}",
        "let f=loop item,index in items,0.. : tick() {}",
        "let f=loop &item,&other in items,others : {index += 1} {continue} else {}",
        "let f=loop item in items : {} {} else if ready {false} else {true}",
        "let f=loop i in 0..{limit()} : {tick()} {}",
        "let f=loop item,index in items,0.. : {tick()} + 1 {}",
        "let f=loop item in ; source\nitems : {; step\nindex += 1} {continue} else {}",
        "let f=[loop item in items : tick() {},1]\nlet g=call(loop i in 0.. : {} {},2)",
        "let f=loop item in items : {tick()} {break \"{item}\"} else {\"\"}",
    }) |source| {
        errdefer std.debug.print("iteration continuation fixture: {s}\n", .{source});
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        var found = false;
        for (ast.nodes.items(.tag), 0..) |tag, i| {
            if (tag != .loop_range) continue;
            found = true;
            const node: Node.Index = @intCast(i);
            const loop = ast.fullRange(node).?;
            try std.testing.expect(loop.continuation != 0);
            try std.testing.expectEqual(loop, ast.extraData(ast.nodes.items(.data)[node].lhs, Node.RangeLoop));
            const bindings = ast.iterationBindings(node);
            const sources = ast.iterationSources(node);
            try std.testing.expectEqual(bindings.len, sources.len);
            try std.testing.expectEqual(loop.binding, bindings[0]);
            try std.testing.expectEqual(loop.source, sources[0]);
            try std.testing.expectEqualStrings(":", ast.tokenSlice(ast.firstToken(loop.continuation) - 1));
            try std.testing.expectEqualStrings("loop", ast.tokenSlice(ast.firstToken(node)));
            try std.testing.expectEqualStrings("}", ast.tokenSlice(ast.lastToken(node)));
            const span = ast.nodeToSpan(node);
            try std.testing.expectEqualStrings("loop", ast.source[span.start..][0..4]);
            try std.testing.expect(ast.lastToken(loop.continuation) < ast.firstToken(loop.body));
            try std.testing.expect(span.start < span.end and span.end <= source.len);
        }
        try std.testing.expect(found);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "iteration continuation errors preserve recovery and allocation cleanup" {
    for ([_][:0]const u8{
        "loop item in items :",
        "loop item in items : index +=",
        "loop item in items : tick(",
        "loop item in items : {}",
        "loop item in items : tick()",
        "loop item in items : index += 1, other += 1 {}",
        "loop item in items :\ntick() {}",
        "loop item in items : tick()\n{}",
        "loop item in items {} : tick()",
        "loop item,index in items,0.. by 2 : tick() {}",
    }) |expression| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let f={s}\nlet valid=42", .{expression}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        for (ast.errors) |err| try std.testing.expect(ast.tokens.items(.start)[err.token] <= source.len);
        try std.testing.expectEqualStrings("42", ast.tokenSlice(ast.lastToken(ast.rootDecls()[ast.rootDecls().len - 1])));
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "zip iteration rejects malformed headers and non-source open ranges" {
    for ([_][:0]const u8{
        "loop x,y in items {}",          "loop x in items,0.. {}",
        "loop x, in items,other {}",     "loop x,& in items,other {}",
        "loop x,y in items, {}",         "loop x,y in ,items {}",
        "loop x,y in items,0..= {}",     "loop x,y in items,.. {}",
        "loop x,y in items,0..1..2 {}",  "loop x,y in items,0..",
        "loop x,y in items,0.. {} else", "loop x,y in items,0.. by 2 {}",
        "0..",                           "[0..]",
        "make(0..)",                     "loop x in make(0..) {}",
    }) |header| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let f={s}\nlet valid=42", .{header}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        errdefer std.debug.print("malformed zip fixture: {s}\n", .{source});
        try std.testing.expect(ast.errors.len != 0);
        for (ast.errors) |err| try std.testing.expect(ast.tokens.items(.start)[err.token] <= source.len);
        try std.testing.expectEqualStrings("42", ast.tokenSlice(ast.lastToken(ast.rootDecls()[ast.rootDecls().len - 1])));
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "iteration parser accessors retain reference captures sources spans and exhaustion" {
    for ([_][:0]const u8{
        "let f:()=loop item in items {} else {}",
        "let f:()=loop &item in ; source\nitems {continue} else {}",
        "let f:()=loop & ; capture\nitem in items {} else {}",
        "let f:()=loop item in \"é\\0😀\" {} else {}",
        "let f:()=loop item in [true,false] {} else {}",
        "let f:()=loop item in make() {} else {}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        errdefer std.debug.print("iteration parser fixture: {s}\n", .{source});
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        const loop = ast.fullRange(node).?;
        const by_ref = ast.nodes.items(.tag)[loop.binding] == .ref_of;
        const binding = if (by_ref) ast.nodes.items(.data)[loop.binding].rhs else loop.binding;
        try std.testing.expectEqualStrings("item", ast.tokenSlice(ast.nodes.items(.main_token)[binding]));
        try std.testing.expectEqualStrings(if (by_ref) "&" else "item", ast.tokenSlice(ast.firstToken(loop.binding)));
        try std.testing.expectEqualStrings("item", ast.tokenSlice(ast.lastToken(loop.binding)));
        try std.testing.expectEqualStrings("loop", ast.tokenSlice(ast.firstToken(node)));
        try std.testing.expectEqualStrings("}", ast.tokenSlice(ast.lastToken(node)));
        try std.testing.expectEqual(source.len - 1, ast.tokens.items(.start)[ast.lastToken(node)]);
        try std.testing.expect(loop.source != 0 and loop.body != 0 and loop.else_expr != 0);
        try std.testing.expect(ast.fullRange(loop.source) == null);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
    for ([_][:0]const u8{
        "let f:()=loop x,y in items {}",
        "let f:()=loop &x,y in items {}",
        "let f:()=loop x in items,other {}",
        "let f:()=loop x in items by 2 {}",
        "let f:()=loop &x in items by 2 {}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        try std.testing.expectEqual(Ast.Error.Tag.unsupported_range_loop, ast.errors[0].tag);
    }
}

test "range headers preserve dedicated fields spans delimiters and recovery" {
    const source = "let f: () = loop i in ; start\n{0}.. ; end\n10 {continue}";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
    const range = ast.fullRange(node).?;
    try std.testing.expectEqualStrings("i", ast.tokenSlice(ast.nodes.items(.main_token)[range.binding]));
    try std.testing.expect(!(ast.tokens.items(.tag)[ast.nodes.items(.main_token)[range.source]] == .period_period_equal));
    try std.testing.expectEqualStrings("..", ast.tokenSlice(ast.nodes.items(.main_token)[range.source]));
    try std.testing.expectEqualStrings("loop", ast.tokenSlice(ast.firstToken(node)));
    try std.testing.expectEqual(source.len - 1, ast.tokens.items(.start)[ast.lastToken(node)]);
    try std.testing.expectEqual(Node.Tag.range, ast.nodes.items(.tag)[range.source]);
    try std.testing.expectEqual(Node.Tag.number_literal, ast.nodes.items(.tag)[ast.nodes.items(.data)[range.source].rhs]);
    try std.testing.expect(ast.fullRange(range.source) == null);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    for ([_][:0]const u8{
        "loop i in ..2 {}",        "loop i in 0..= {}",
        "loop i in 0..2 {} else",  "loop i in 0..2 by 2 {}",
        "loop i, j in 0..2 {}",    "loop & in 0..2 {}",
        "loop i in 0..2, 0..3 {}", "loop i in 0..2",
        "loop i in 0..",           "loop i in 0..2 += 1 {}",
        "loop i in 0..2\n\n{}",    "for i in 0..2 {}",
    }) |header| {
        const broken = try std.fmt.allocPrintSentinel(std.testing.allocator, "let f: () = {s}\nlet valid: int = 42", .{header}, 0);
        defer std.testing.allocator.free(broken);
        var result = try parse(std.testing.allocator, broken);
        defer result.deinit(std.testing.allocator);
        errdefer std.debug.print("range header: {s}\n", .{header});
        try std.testing.expect(result.errors.len != 0);
        for (result.errors) |err| try std.testing.expect(result.tokens.items(.start)[err.token] <= broken.len);
        try std.testing.expectEqualStrings("42", result.tokenSlice(result.lastToken(result.rootDecls()[result.rootDecls().len - 1])));
    }
}

test "range else metadata preserves source bounds delimiters and raw operators" {
    for ([_][]const u8{ "..", "..=" }) |operator| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let f: () = loop i in ; start\n{{0}}{s} ; end\n2 {{break true}} else if true {{false}} else {{true}}", .{operator}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        const range = ast.fullRange(node).?;
        try std.testing.expectEqualStrings(operator, ast.tokenSlice(ast.nodes.items(.main_token)[range.source]));
        try std.testing.expectEqual(Node.Tag.if_else, ast.nodes.items(.tag)[range.else_expr]);
        try std.testing.expectEqualStrings("else", ast.tokenSlice(ast.lastToken(range.body) + 1));
        try std.testing.expectEqual(source.len - 1, ast.tokens.items(.start)[ast.lastToken(node)]);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
}

test "inclusive range headers retain raw tokens and reject malformed ranges" {
    const source = "let f: () = loop i in ; start\n{0}..= ; end\n10 {continue}";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const range = ast.fullRange(ast.decl(ast.rootDecls()[0]).ast.init_node).?;
    try std.testing.expect((ast.tokens.items(.tag)[ast.nodes.items(.main_token)[range.source]] == .period_period_equal));
    try std.testing.expectEqualStrings("..=", ast.tokenSlice(ast.nodes.items(.main_token)[range.source]));
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    for ([_][:0]const u8{
        "let f: () = loop i in ..=2 {}",
        "let f: () = loop i in 0..=2 {} else",
        "let f: () = loop i in 0..=2 by 2 {}",
        "let f: () = loop i in 0..=2\n\n{}",
    }) |broken| {
        var result = try parse(std.testing.allocator, broken);
        defer result.deinit(std.testing.allocator);
        try std.testing.expect(result.errors.len != 0);
    }
}

test "backtick bare return preserves declaration separator and multiline operands" {
    const source = "let finish:()->`T=return\nlet main:()={finish()}";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    try std.testing.expectEqual(@as(usize, 2), ast.rootDecls().len);
    const returned = ast.decl(ast.rootDecls()[0]).ast.init_node;
    try std.testing.expectEqual(Node.Tag.@"return", ast.nodes.items(.tag)[returned]);
    try std.testing.expectEqual(@as(Node.Index, 0), ast.nodes.items(.data)[returned].rhs);
    try std.testing.expectEqualStrings("return", ast.tokenSlice(ast.lastToken(returned)));
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    var valued = try parse(std.testing.allocator, "let f:()->bool=return\ntrue\nlet main:()={}");
    defer valued.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), valued.errors.len);
    const operand = valued.nodes.items(.data)[valued.decl(valued.rootDecls()[0]).ast.init_node].rhs;
    try std.testing.expectEqualStrings("true", valued.tokenSlice(valued.firstToken(operand)));
}

test "backtick signature nodes retain spans and malformed variables fail" {
    const source = "let first: (items: []`T) -> `T = items[0]";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    var count: usize = 0;
    for (ast.nodes.items(.tag), 0..) |tag, i| {
        if (tag != .type_variable) continue;
        const node: Node.Index = @intCast(i);
        count += 1;
        try std.testing.expectEqual(ast.firstToken(node), ast.lastToken(node));
        try std.testing.expectEqualStrings("`T", ast.tokenSlice(ast.firstToken(node)));
    }
    try std.testing.expectEqual(@as(usize, 2), count);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    for ([_][:0]const u8{ "let f:(x:`)->`T=x", "let f:(x:`1)->`T=x", "let f:(x:``T)->`T=x", "let f:(x:` T)->`T=x" }) |broken| {
        var result = try parse(std.testing.allocator, broken);
        defer result.deinit(std.testing.allocator);
        try std.testing.expect(result.errors.len != 0);
        try std.testing.expect(result.errors[0].token < result.tokens.len);
        var invalid_found = false;
        for (result.tokens.items(.tag), 0..) |tag, index| {
            if (tag != .invalid) continue;
            try std.testing.expectEqualStrings("`", result.tokenSlice(@intCast(index)));
            invalid_found = true;
        }
        try std.testing.expect(invalid_found);
    }
}

test "bitwise binaries retain shared precedence and reject compound assignments" {
    var ast = try parse(std.testing.allocator, "let f: (a: i8, b: i8) -> bool = ~a & b ^ 1 | 2 == 0");
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const tags = ast.nodes.items(.tag);
    const data = ast.nodes.items(.data);
    const comparison = ast.decl(ast.rootDecls()[0]).ast.init_node;
    try std.testing.expectEqual(Node.Tag.equal_equal, tags[comparison]);
    const bit_or = data[comparison].lhs;
    try std.testing.expectEqual(Node.Tag.bit_or, tags[bit_or]);
    const bit_xor = data[bit_or].lhs;
    try std.testing.expectEqual(Node.Tag.bit_xor, tags[bit_xor]);
    const bit_and = data[bit_xor].lhs;
    try std.testing.expectEqual(Node.Tag.bit_and, tags[bit_and]);
    try std.testing.expectEqual(Node.Tag.bit_not, tags[data[bit_and].lhs]);
    for ([_][:0]const u8{
        "let f: () = {let mut n: int = 1\nn &= 2}",
        "let f: () = {let mut n: int = 1\nn |= 2}",
        "let f: () = {let mut n: int = 1\nn ^= 2}",
    }) |source| {
        var result = try parse(std.testing.allocator, source);
        defer result.deinit(std.testing.allocator);
        try std.testing.expect(result.errors.len != 0);
    }
}

test "match bracket captures preserve variant patterns binding spans and OOM" {
    const source = "let f:(u:U)->int=match u{.ok\n[\nvalue\n]=>value\n.err[error]=>0\n.none=>1}";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
    const cases = ast.fullMatch(node).?.ast.cases;
    try std.testing.expectEqual(@as(usize, 3), cases.len);
    const first = ast.fullMatchCase(cases[0]).?.ast;
    try std.testing.expectEqual(@as(usize, 1), first.values.len);
    try std.testing.expectEqual(Node.Tag.enum_literal, ast.nodes.items(.tag)[first.values[0]]);
    try std.testing.expectEqualStrings(".ok", ast.getNodeSource(first.values[0]));
    try std.testing.expectEqualStrings("value", ast.tokenSlice(first.capture_token.?));
    try std.testing.expect(first.capture_token.? < first.arrow_token);
    try std.testing.expectEqualStrings("error", ast.tokenSlice(ast.fullMatchCase(cases[1]).?.ast.capture_token.?));
    try std.testing.expectEqual(null, ast.fullMatchCase(cases[2]).?.ast.capture_token);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    // Constructors outside a match still contain an expression, not a binding.
    var constructor = try parse(std.testing.allocator, "let value=U.ok[1+2]");
    defer constructor.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), constructor.errors.len);
}

test "match bracket captures reject legacy pipes and nonbinding payload patterns" {
    for ([_][:0]const u8{
        "let f=match u{.ok=>|value|value\n_=>0}",
        "let f=match u{.ok[value]=>|other|other\n_=>0}",
        "let f=match u{.ok[]=>0\n_=>0}",
        "let f=match u{.ok[1]=>0\n_=>0}",
        "let f=match u{.ok[a,b]=>0\n_=>0}",
        "let f=match u{.ok[mut value]=>0\n_=>0}",
        "let f=match u{.ok[&value]=>0\n_=>0}",
        "let f=match u{.ok[.some[value]]=>0\n_=>0}",
        "let f=match u{.ok[value=>value\n_=>0}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        for (ast.errors) |err| try std.testing.expect(ast.tokens.items(.start)[err.token] <= source.len);
    }
}

test "match subjects alternatives helpers delimiters recovery and OOM" {
    const source = "let f: (n: int) -> int = match n, n {\n0 | 1, _ => {let x: int = n\nx}\n_ => n\n}";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
    const match = ast.fullMatch(node).?.ast;
    try std.testing.expectEqual(@as(usize, 2), match.subjects.len);
    try std.testing.expectEqual(@as(usize, 2), match.cases.len);
    try std.testing.expectEqualStrings("match", ast.tokenSlice(ast.firstToken(node)));
    try std.testing.expectEqual(source.len - 1, ast.tokens.items(.start)[ast.lastToken(node)]);
    const prong = ast.fullMatchCase(match.cases[0]).?.ast;
    try std.testing.expectEqual(@as(usize, 2), prong.values.len);
    try std.testing.expectEqual(Node.Tag.bit_or, ast.nodes.items(.tag)[prong.values[0]]);
    try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    for ([_][:0]const u8{
        "let f = match n {",                  "let f = match n {0 => 1",             "let f = match n {0 => 1\n",
        "let f = match n, {}",                "let f = match n {0,,1 => 1\n_ => 2}", "let f = match n {0 => |capture capture\n_ => 2}",
        "let f = match n {0 | => 1\n_ => 2}", "let f = 1 |>\n",
    }) |broken| {
        var result = try parse(std.testing.allocator, broken);
        defer result.deinit(std.testing.allocator);
        try std.testing.expect(result.errors.len != 0);
        for (result.errors) |err| try std.testing.expect(result.tokens.items(.start)[err.token] <= broken.len);
    }
}

test "unconditional loops preserve blocks ambiguity comments and EOF spans" {
    for ([_]struct { text: [:0]const u8, conditional: bool }{
        .{ .text = "loop {}", .conditional = false },
        .{ .text = "loop {break}", .conditional = false },
        .{ .text = "loop ; body\n{continue}", .conditional = false },
        .{ .text = "loop {true} {}", .conditional = true },
        .{ .text = "loop {true}{}", .conditional = true },
        .{ .text = "loop\n{}", .conditional = false },
        .{ .text = "loop {true} ; condition\n+ false {}", .conditional = true },
        .{ .text = "loop {{break}}", .conditional = false },
    }) |case| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let f: () -> void = {s}", .{case.text}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(Node.Tag.loop_condition, ast.nodes.items(.tag)[node]);
        try std.testing.expectEqual(case.conditional, ast.nodes.items(.data)[node].lhs != 0);
        try std.testing.expectEqualStrings("loop", ast.tokenSlice(ast.firstToken(node)));
        try std.testing.expectEqual(source.len - 1, ast.tokens.items(.start)[ast.lastToken(node)]);
    }
    // A newline before a second block ends the first loop, as with condition loops.
    var separate = try parse(std.testing.allocator, "let f: () -> void = {loop {break} ; end\n{}\n}");
    defer separate.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), separate.errors.len);
    for ([_][:0]const u8{ "let f = loop {", "let f = loop {break", "let f = loop {} else {}\nlet after = 0" }) |source| {
        var broken = try parse(std.testing.allocator, source);
        defer broken.deinit(std.testing.allocator);
        try std.testing.expect(broken.errors.len != 0);
        for (broken.errors) |err| try std.testing.expect(broken.tokens.items(.start)[err.token] <= source.len);
    }
}

test "conditional loop else extras preserve spans and existing newline grammar" {
    for ([_][:0]const u8{
        "let x = loop false {} else {false}",
        "let x = loop true : tick() {break true} else {false}",
        "let x = loop {true} : {} {} else if true {false} else {true}",
        "let x = loop false {} else {; fallback\nfalse}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(Node.Tag.loop_else, ast.nodes.items(.tag)[node]);
        const loop = ast.fullLoop(node).?;
        try std.testing.expect(loop.condition != 0 and loop.else_expr != 0);
        try std.testing.expectEqualStrings("loop", ast.tokenSlice(ast.firstToken(node)));
        try std.testing.expectEqual(source.len - 1, ast.tokens.items(.start)[ast.lastToken(node)]);
    }
    // Like if/else, a newline before else ends the expression.
    var broken = try parse(std.testing.allocator, "let x = loop false {}\nelse {}\nlet after = 0");
    defer broken.deinit(std.testing.allocator);
    try std.testing.expect(broken.errors.len != 0);
    var incomplete = try parse(std.testing.allocator, "let x = loop false {} else {");
    defer incomplete.deinit(std.testing.allocator);
    try std.testing.expect(incomplete.errors.len != 0);
}

test "continuation loop extras and EOF source spans" {
    for ([_]struct { text: [:0]const u8, conditional: bool }{
        .{ .text = "loop i < 10 : i += 1 {}", .conditional = true },
        .{ .text = "loop : tick() {break 42}", .conditional = false },
        .{ .text = "loop true : a[0] += ; step\n1 {continue}", .conditional = true },
        .{ .text = "loop {true} : tick(1, 2,) {break [1, 2, 3,]}", .conditional = true },
        .{ .text = "loop : tick() {; body\nbreak loop : next() {break 1 + 2 * 3}}", .conditional = false },
    }) |case| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let value = {s}", .{case.text}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);

        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(Node.Tag.loop_cont, ast.nodes.items(.tag)[node]);
        const loop = ast.fullLoop(node).?;
        const extra = ast.extraData(ast.nodes.items(.data)[node].rhs, Node.LoopCont);
        try std.testing.expectEqual(case.conditional, loop.condition != 0);
        try std.testing.expectEqual(extra.continuation, loop.continuation);
        try std.testing.expectEqual(extra.body, loop.body);
        try std.testing.expect(loop.continuation != 0);
        try std.testing.expectEqualStrings("loop", ast.tokenSlice(ast.firstToken(node)));
        try std.testing.expectEqual(source.len - 1, ast.tokens.items(.start)[ast.lastToken(node)]);
        try std.testing.expectEqualStrings("}", ast.tokenSlice(ast.lastToken(loop.body)));
    }
}

test "bare block continuations distinguish separators from block labels" {
    for ([_][:0]const u8{
        "let value = loop ready : {tick()} {break 1}",
        "let value = loop i < limit : {i += 1} {break 1}",
        "let value = loop true : {} {break 1}",
        "let value = loop {true} : {tick()} {break 1}",
        "let value = loop : {tick()} {break 1}",
        "let value = loop ready : {loop inner : {tick()} {break}} {break 1}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(Node.Tag.loop_cont, ast.nodes.items(.tag)[node]);
        const loop = ast.fullLoop(node).?;
        try std.testing.expectEqual(std.mem.indexOf(u8, source, "loop :") == null, loop.condition != 0);
        try std.testing.expectEqual(source.len - 1, ast.tokens.items(.start)[ast.lastToken(node)]);
        for (ast.nodes.items(.tag), 0..) |tag, i| {
            if (tag != .loop_cont) continue;
            const nested = ast.fullLoop(@intCast(i)).?;
            const brace = ast.nodes.items(.main_token)[nested.continuation];
            try std.testing.expectEqual(Token.Tag.l_brace, ast.tokens.items(.tag)[brace]);
            try std.testing.expectEqual(brace, ast.firstToken(nested.continuation));
            const header_end = if (nested.condition == 0) ast.nodes.items(.main_token)[i] else ast.lastToken(nested.condition);
            try std.testing.expectEqual(header_end + 2, brace);
        }
    }
    for ([_][:0]const u8{
        "let value = loop ready : label: {tick()} {break 1}",
        "let value = loop : label: {tick()} {break 1}",
        "let value = loop {label: {true}} : {} {break 1}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        var labels: usize = 0;
        for (ast.nodes.items(.tag), ast.nodes.items(.main_token), 0..) |tag, main, i| {
            switch (tag) {
                .block, .block_two, .block_newline, .block_two_newline => {
                    const first = ast.firstToken(@intCast(i));
                    if (first == main) continue;
                    labels += 1;
                    try std.testing.expectEqualStrings("label", ast.tokenSlice(first));
                },
                else => {},
            }
        }
        try std.testing.expectEqual(@as(usize, 1), labels);
    }
}

test "value loops remain expressions inside lists and preserve break spans" {
    for ([_][:0]const u8{
        "let value = [loop {break 1}, loop : tick() {break 2}, 3]",
        "let value = call(loop {break 1}, loop true : tick() {break 2},)",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        var breaks: usize = 0;
        for (ast.nodes.items(.tag), 0..) |tag, i| {
            if (tag != .@"break") continue;
            breaks += 1;
            const node: Node.Index = @intCast(i);
            try std.testing.expectEqualStrings("break", ast.tokenSlice(ast.firstToken(node)));
            try std.testing.expectEqual(ast.lastToken(ast.nodes.items(.data)[node].rhs), ast.lastToken(node));
        }
        try std.testing.expectEqual(@as(usize, 2), breaks);
    }
}

test "malformed continuation loops recover through lists blocks and EOF" {
    for ([_][]const u8{
        "loop i < 10 : {}",
        "loop true : i += {}",
        "loop true : tick(1,,2) {}",
        "loop true : a[,1] = 2 {}",
        "loop true : i += 1, j += 1 {}",
        "loop true\n: i += 1 {}",
        "loop true :\ni += 1 {}",
        "loop true : i += 1\n{}",
    }) |expression| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let broken = {s}\nlet valid = 42", .{expression}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);

        try std.testing.expect(ast.errors.len != 0);
        try std.testing.expect(ast.rootDecls().len != 0);
        const last = ast.decl(ast.rootDecls()[ast.rootDecls().len - 1]);
        try std.testing.expectEqualStrings("valid", ast.tokenSlice(last.ast.let_token + 1));
    }
    for ([_][:0]const u8{
        "let value = loop :",                   "let value = loop true : i +=",     "let value = loop : tick(",
        "let value = loop : tick() {break [1,", "let value = loop true : tick() {",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        for (ast.errors) |err| try std.testing.expect(ast.tokens.items(.start)[err.token] <= source.len);
    }
    var ast = try parse(std.testing.allocator, "let f = {\nloop true : tick(1,,2) {}\nlet valid = 42\nvalid\n}\nlet after = 0");
    defer ast.deinit(std.testing.allocator);
    try std.testing.expect(ast.errors.len != 0);
    try std.testing.expectEqual(@as(usize, 2), ast.rootDecls().len);
    var buffer: [2]Node.Index = undefined;
    const block = ast.fullBlock(&buffer, ast.decl(ast.rootDecls()[0]).ast.init_node).?;
    try std.testing.expectEqual(@as(usize, 2), block.ast.statements.len);
    try std.testing.expectEqualStrings("valid", ast.tokenSlice(ast.decl(block.ast.statements[0]).ast.let_token + 1));
}

test "condition loop AST preserves nested blocks controls and source boundaries" {
    const source = "let f: () -> void = loop {true} {if false {break} else {continue}}";
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    const loop = ast.decl(ast.rootDecls()[0]).ast.init_node;
    try std.testing.expectEqual(Node.Tag.loop_condition, ast.nodes.items(.tag)[loop]);
    try std.testing.expectEqualStrings("loop", ast.tokenSlice(ast.firstToken(loop)));
    try std.testing.expectEqual(source.len - 1, ast.tokens.items(.start)[ast.lastToken(loop)]);
    for (ast.nodes.items(.tag), 0..) |tag, node| {
        if (tag == .@"break" or tag == .@"continue")
            try std.testing.expectEqual(ast.firstToken(@intCast(node)), ast.lastToken(@intCast(node)));
    }
    const formatted = try Formatter.format(std.testing.allocator, source);
    defer std.testing.allocator.free(formatted);
}

test "unsupported loops diagnose their keyword and preserve following declarations" {
    const expressions = [_][]const u8{
        "loop i < 10 : i += 1, j += 1 {}",
        "loop {} else {}",
        "loop : next {} else {}",
        "outer: loop {}",
        "outer: loop true {}",
    };
    for (expressions) |expression| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let value = {s}\nlet valid = 42", .{expression}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 1), ast.errors.len);
        try std.testing.expectEqual(Ast.Error.Tag.unsupported_loop, ast.errors[0].tag);
        try std.testing.expectEqual(Token.Tag.keyword_loop, ast.tokens.items(.tag)[ast.errors[0].token]);
        try std.testing.expectEqual(std.mem.indexOf(u8, source, "loop").?, ast.tokens.items(.start)[ast.errors[0].token]);
        try std.testing.expectEqual(@as(usize, 1), ast.rootDecls().len);
        const declaration = ast.decl(ast.rootDecls()[0]);
        try std.testing.expectEqualStrings("valid", ast.tokenSlice(declaration.ast.let_token + 1));
    }
}

test "unsupported loops recover within blocks and at EOF" {
    var ast = try parse(std.testing.allocator, "let f: () = {\nouter: loop {\nlet hidden = 0\n}\nlet valid = 42\nvalid\n}\nlet after = 0");
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 1), ast.errors.len);
    try std.testing.expectEqual(@as(usize, 2), ast.rootDecls().len);
    var buffer: [2]Node.Index = undefined;
    const block = ast.fullBlock(&buffer, ast.decl(ast.rootDecls()[0]).ast.init_node).?;
    try std.testing.expectEqual(@as(usize, 2), block.ast.statements.len);
    const declaration = ast.decl(block.ast.statements[0]);
    try std.testing.expectEqualStrings("valid", ast.tokenSlice(declaration.ast.let_token + 1));

    var truncated = try parse(std.testing.allocator, "let value = loop");
    defer truncated.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 1), truncated.errors.len);
    try std.testing.expectEqual(Token.Tag.keyword_loop, truncated.tokens.items(.tag)[truncated.errors[0].token]);
}

test "array literals accept empty multiline forms and trailing separators" {
    const literals = [_][]const u8{
        "[]",      "[\n\n]",       "[; comment\n]", "[1]",                    "[1,]", "[1,\n\n]",
        "[1, 2,]", "[1, 2, 3,\n]", "[[1,], [\n],]", "[\r\n\t1,\r\n\t2,\r\n]",
    };
    const counts = [_]usize{ 0, 0, 0, 1, 1, 1, 2, 3, 2, 2 };
    for (literals, counts) |literal, count| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let value = {s}\nlet next = 0", .{literal}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        try std.testing.expectEqual(@as(usize, 2), ast.rootDecls().len);
        const node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        const data = ast.nodes.items(.data)[node];
        const compact = [_]Node.Index{ data.lhs, data.rhs };
        const elements = switch (ast.nodes.items(.tag)[node]) {
            .array_init_two => compact[0..count],
            .array_init => ast.extra_data[data.lhs..data.rhs],
            else => return error.TestUnexpectedResult,
        };
        try std.testing.expectEqual(count, elements.len);
        if (count < 2) try std.testing.expectEqual(@as(Node.Index, 0), data.rhs);
        if (count == 0) try std.testing.expectEqual(@as(Node.Index, 0), data.lhs);
        for (elements, 0..) |element, i| {
            try std.testing.expect(element != 0);
            if (ast.nodes.items(.tag)[element] == .number_literal) {
                var buffer: [16]u8 = undefined;
                const expected = try std.fmt.bufPrint(&buffer, "{d}", .{i + 1});
                try std.testing.expectEqualStrings(expected, ast.tokenSlice(ast.firstToken(element)));
            }
        }
    }
}

test "malformed array and call lists diagnose and preserve following declarations" {
    const expressions = [_][]const u8{
        "[,]",              "[1,,2]",     "[1,\n,2]",  "[1)",  "[1}",    "[1 2]",
        "f(,)",             "f(1,,2)",    "f(1,\n,2)", "f(1]", "f(1 2)", "(,)",
        "(x: int,,y: int)", "(int bool)",
    };
    for (expressions) |expression| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let broken = {s}\nlet valid = 42", .{expression}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        const last = ast.decl(ast.rootDecls()[ast.rootDecls().len - 1]);
        try std.testing.expectEqualStrings("valid", ast.tokenSlice(last.ast.let_token + 1));
    }
}

test "unterminated array after an element expects a closing bracket at EOF" {
    const sources = [_][:0]const u8{ "let broken = [1", "let broken = [1\n" };
    for (sources) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 1), ast.errors.len);
        try std.testing.expectEqual(Ast.Error.Tag.expected_token, ast.errors[0].tag);
        try std.testing.expectEqual(Token.Tag.r_bracket, ast.errors[0].extra.expected_tag);
        try std.testing.expectEqual(Token.Tag.eof, ast.tokens.items(.tag)[ast.errors[0].token]);
    }
}

test "parse empty source" {
    var ast = try parse(std.testing.allocator, "");
    defer ast.deinit(std.testing.allocator);

    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    try std.testing.expectEqual(@as(usize, 0), ast.rootDecls().len);
    try std.testing.expectEqual(Node.Tag.root, ast.nodes.items(.tag)[0]);
    try std.testing.expectEqual(Token.Tag.eof, ast.tokens.items(.tag)[0]);
}

test "multiplication binds tighter than addition" {
    var ast = try parse(std.testing.allocator, "let answer = 1 + 2 * 3\n");
    defer ast.deinit(std.testing.allocator);

    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    try std.testing.expectEqual(@as(usize, 1), ast.rootDecls().len);
    const initializer = ast.decl(ast.rootDecls()[0]).ast.init_node;
    try std.testing.expectEqual(Node.Tag.add, ast.nodes.items(.tag)[initializer]);
    const rhs = ast.nodes.items(.data)[initializer].rhs;
    try std.testing.expectEqual(Node.Tag.mul, ast.nodes.items(.tag)[rhs]);
}

test "parse multiline and typed declarations" {
    const source =
        \\let x =
        \\    #3 + 1
        \\    + 1
        \\let y: &mut int = &x
        \\
    ;
    var ast = try parse(std.testing.allocator, source);
    defer ast.deinit(std.testing.allocator);

    try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
    try std.testing.expectEqual(@as(usize, 2), ast.rootDecls().len);
    const typed_decl = ast.decl(ast.rootDecls()[1]);
    try std.testing.expect(typed_decl.ast.type_node != 0);
    try std.testing.expect(typed_decl.ast.init_node != 0);
}

test "declaration separators preserve single newline continuations" {
    const sources = [_][:0]const u8{
        "let answer =\n    1 + 2\nlet next = 3\n",
        "let answer = 1 +\n    2\nlet next = 3\n",
        "let answer = 1\n    + 2\nlet next = 3\n",
        "\n\nlet answer = 1 + 2\n\nlet next = 3\n\n",
        "let answer = 1 + 2 ; comment\nlet next = 3\n",
        "let answer =\r\n\t1 +\r\n\t2\r\nlet next = 3\r\n",
    };
    for (sources) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);

        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        try std.testing.expectEqual(@as(usize, 2), ast.rootDecls().len);
        const initializer = ast.decl(ast.rootDecls()[0]).ast.init_node;
        try std.testing.expectEqual(Node.Tag.add, ast.nodes.items(.tag)[initializer]);
        const next_token = ast.nodes.items(.main_token)[ast.rootDecls()[1]];
        try std.testing.expectEqualStrings("next", ast.tokenSlice(next_token + 1));
    }
}

test "EOF terminates complete declarations without consuming the EOF token" {
    const sources = [_][:0]const u8{
        "let answer = 42",
        "let answer: int = 42",
        "let answer: int",
        "let answer = 42 ; trailing comment",
        "let answer =\n    40 +\n    2",
        "let answer = {42}",
        "let answer = add(40, 2)",
        "let answer: () -> int = 42",
    };
    for (sources) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);

        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        try std.testing.expectEqual(@as(usize, 1), ast.rootDecls().len);
        const last_token = ast.tokens.len - 1;
        try std.testing.expectEqual(Token.Tag.eof, ast.tokens.items(.tag)[last_token]);
        try std.testing.expectEqual(source.len, ast.tokens.items(.start)[last_token]);
    }
}

test "EOF does not replace missing delimiters or declaration separators" {
    const sources = [_][:0]const u8{
        "let answer = {42",
        "let answer = add(40, 2",
        "let answer: (value: int",
        "let first = 1 let second = 2",
    };
    for (sources) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
    }
}

test "incomplete initializers diagnose EOF with and without final newline" {
    const sources = [_][:0]const u8{
        "let broken =",
        "let broken =\n",
        "let broken = 1 +",
        "let broken = 1 +\n",
    };
    for (sources) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);

        try std.testing.expect(ast.errors.len != 0);
        try std.testing.expectEqual(Ast.Error.Tag.expected_expr, ast.errors[0].tag);
        const error_token = ast.errors[0].token;
        try std.testing.expectEqual(Token.Tag.eof, ast.tokens.items(.tag)[error_token]);
        try std.testing.expectEqual(source.len, ast.tokens.items(.start)[error_token]);
    }
}

test "blank line stops continuation and recovery preserves next declaration" {
    const sources = [_][:0]const u8{
        "let broken =\n\n1\nlet valid = 42\n",
        "let broken = 1 +\n\n2\nlet valid = 42\n",
    };
    for (sources) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);

        try std.testing.expect(ast.errors.len != 0);
        try std.testing.expectEqual(Ast.Error.Tag.expected_expr, ast.errors[0].tag);
        const declaration = ast.rootDecls()[ast.rootDecls().len - 1];
        const let_token = ast.nodes.items(.main_token)[declaration];
        try std.testing.expectEqualStrings("valid", ast.tokenSlice(let_token + 1));
    }
}

test "block recovery preserves the next declaration and block boundary" {
    const malformed = [_][]const u8{
        "let broken =\n",
        "let broken:\n",
        "let broken = -\n",
        "let broken = ; comment\r\n",
        "-\n",
        "- ) {\nlet hidden = 0\n}\n",
    };
    for (malformed) |prefix| {
        const source = try std.fmt.allocPrintSentinel(std.testing.allocator, "let value = {{\n{s}let valid = 42\nvalid\n}}\nlet after = 0", .{prefix}, 0);
        defer std.testing.allocator.free(source);
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);

        try std.testing.expectEqual(@as(usize, 1), ast.errors.len);
        try std.testing.expectEqual(@as(usize, 2), ast.rootDecls().len);
        const block_node = ast.decl(ast.rootDecls()[0]).ast.init_node;
        var buffer: [2]Node.Index = undefined;
        const block = ast.fullBlock(&buffer, block_node).?;
        try std.testing.expectEqual(@as(usize, 2), block.ast.statements.len);
        const declaration = ast.decl(block.ast.statements[0]);
        try std.testing.expectEqualStrings("valid", ast.tokenSlice(declaration.ast.let_token + 1));
        if (std.mem.eql(u8, prefix, "let broken =\n")) {
            try std.testing.expectEqual(Ast.Error.Tag.expected_expr, ast.errors[0].tag);
            try std.testing.expectEqual(declaration.ast.let_token, ast.errors[0].token);
            try std.testing.expectEqual(std.mem.indexOf(u8, source, "let valid").?, ast.tokens.items(.start)[ast.errors[0].token]);
        }
        try std.testing.expectEqualStrings("valid", ast.tokenSlice(ast.firstToken(block.ast.statements[1])));
        try std.testing.expectEqualStrings("}", ast.tokenSlice(block.ast.rbrace));
        const after = ast.decl(ast.rootDecls()[1]);
        try std.testing.expectEqualStrings("after", ast.tokenSlice(after.ast.let_token + 1));
    }
}

test "block recovery preserves closing brace and diagnoses incomplete EOF" {
    const sources = [_][:0]const u8{
        "let value = {\nlet broken =\n}\nlet after = 0",
        "let value = {\n-\n}\nlet after = 0",
    };
    for (sources) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 1), ast.errors.len);
        try std.testing.expectEqual(@as(usize, 2), ast.rootDecls().len);
        var buffer: [2]Node.Index = undefined;
        const block = ast.fullBlock(&buffer, ast.decl(ast.rootDecls()[0]).ast.init_node).?;
        try std.testing.expectEqual(@as(usize, 0), block.ast.statements.len);
    }
    var ast = try parse(std.testing.allocator, "let value = {\nlet broken =");
    defer ast.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 2), ast.errors.len);
    try std.testing.expectEqual(Ast.Error.Tag.expected_expr, ast.errors[0].tag);
    try std.testing.expectEqual(Ast.Error.Tag.expected_token, ast.errors[1].tag);
    try std.testing.expectEqual(Token.Tag.r_brace, ast.errors[1].extra.expected_tag);
}

test "recover after a declaration without an initializer" {
    var ast = try parse(std.testing.allocator, "let broken =\nlet valid = 42\n");
    defer ast.deinit(std.testing.allocator);

    try std.testing.expectEqual(@as(usize, 1), ast.errors.len);
    try std.testing.expectEqual(Ast.Error.Tag.expected_expr, ast.errors[0].tag);
    try std.testing.expectEqual(@as(usize, 1), ast.rootDecls().len);
    const declaration = ast.rootDecls()[0];
    const let_token = ast.nodes.items(.main_token)[declaration];
    try std.testing.expectEqualStrings("valid", ast.tokenSlice(let_token + 1));
}

test "reusable range expression precedence slice match separation and malformed input" {
    for ([_][:0]const u8{
        "let r=1 + 2..=3 * 4",
        "let f: () = loop i in range {}",
        "let f: () = loop i in source() {}",
        "let f: () = loop i in if true {0..2} else {1..=2} {}",
        "let f: () = loop i in {let r=0..2\nr} {}",
        "let f: () = a[1..3]",
        "let f: () = a[1..=3]",
        "let f: () = a[1..]",
        "let f: () = match n {0..=3 => true\n_ => false}",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expectEqual(@as(usize, 0), ast.errors.len);
        try TestAllocations.checkAllAllocationFailures(std.testing.allocator, testParseAllocationFailures, .{source});
    }
    for ([_][:0]const u8{
        "let r=0..1..2", "let r=0..=1..2", "let r=..2", "let r=0..", "let r=0..=", "let r=0..2 by 1",
    }) |source| {
        var ast = try parse(std.testing.allocator, source);
        defer ast.deinit(std.testing.allocator);
        try std.testing.expect(ast.errors.len != 0);
        if (std.mem.indexOf(u8, source, "1..2") != null)
            try std.testing.expectEqual(@as(Ast.Error.Tag, .chained_range_operators), ast.errors[0].tag);
    }
}
