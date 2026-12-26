//! Ast -> Hir Conversion
//! Removes syntax sugar and preforms symbol/name resolution.
const std = @import("std");
const ast = @import("parse").Ast;
const Ast = ast.Ast;
const common = @import("common");
const lex = @import("lex");
const hir = @import("Hir.zig");
const Hir = hir.Hir;
const diag = @import("diagnostics");
const errors = @import("errors.zig");

allocator: std.mem.Allocator,
tpa: std.mem.Allocator,
context: *common.Context,
builder: hir.HirBuilder,
file: common.FileId,
tree: *const Ast,
in_loop: bool = false,
in_func: bool = false,
in_lvalue: bool = false,
in_match_arm: bool = false,
has_mod_expr: bool = false,
at_toplevel: bool = false,

pub fn init(allocator: std.mem.Allocator, context: *common.Context, file: common.FileId, source: []const u8, tree: *const Ast) @This() {
    var tpa = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer tpa.deinit();
    return @This() {
        .allocator = allocator,
        .tpa = tpa.allocator(),
        .context = context,
        .file = file,
        .builder = .init(allocator, source, context),
        .tree = tree,
    };
}

pub fn deinit(self: *@This()) void {
    self.builder.deinit();
}

fn intern_span(self: *@This(), span: common.Span) !common.intern.InternId {
    return try self.context.intern_pool.put(span.get_string(self.builder.source));
}

fn binary_operator_to_overload(self: *@This(), op: lex.Tag, left: hir.HirNodeId, right: hir.HirNodeId) !hir.HirNodeId {
    const op_type: common.intrins.OverloadOp = switch(op) {
        .plus => .add,
        .minus => .sub,
        .star => .mul,
        .slash => .div,
        .lt2 => .lshift,
        .gt2 => .rshift,
        .pipe => .bitor,
        .amp => .bitand,
        .caret => .bitxor,
        .eq2 => .eq,
        .bangeq => .neq,
        .lt => .lt,
        .gt => .gt,
        .lteq => .lteq,
        .gteq => .gteq,
        .amp2 => .logand,
        .pipe2 => .logor,
        else => unreachable,
    };

    const funcidstr = common.intrins.get_operator_overload(op_type);

    const symbol = self.builder.symbol_of(funcidstr).?;

    const term = hir.Terminal {
        .id = symbol,
    };
    const termid = try self.builder.add_node(.terminal, .init(0, self.file), term);

    const access = hir.Access {
        .left = left,
        .right = termid,
    };

    const accessid = try self.builder.add_node(.access, .init(0, self.file), access);

    const call = try self.make_fn_call(accessid, &.{ right });
    return call;
}

fn unary_operator_to_overload(self: *@This(), op: lex.Tag, expr: hir.HirNodeId) !hir.HirNodeId {
    const op_type: common.intrins.OverloadOp = switch(op) {
        .bang => .lognot,
        .minus => .negate,
        .tilde => .bitnot,
        .star => .deref,
        .amp => .ref,
        .amp2 => .ref,
        else => unreachable,
    };

    const funcidstr = common.intrins.get_operator_overload(op_type);

    const access_value = hir.AccessValue {
        .id = try self.context.intern_pool.put(funcidstr),
    };
    const access = hir.Access {
        .left = expr,
        .right = access_value,
    };

    const accessid = try self.builder.add_node(.access, .init(0, self.file), access);

    var call = try self.make_fn_call(accessid, &.{});

    if (op == .amp2) {
        call = try self.unary_operator_to_overload(.amp, call);
    }
    return call;
}

fn ast_modifier_to_hir_modifier(_: *@This(), mod: ast.BindingModifier) !hir.BindingModifier {
    return switch(mod.kind) {
        .alias => .alias,
        .move => .move,
        .mut => .mut,
    };
}
fn make_fn_call(self: *@This(), left: hir.HirNodeId, args: []const hir.HirNodeId) !hir.HirNodeId {
    var oargs: std.ArrayList(hir.FnArg) = .empty;
    for (args) |arg| {
        try oargs.append(self.allocator, hir.FnArg { .expr = arg, .is_generic = false, .param_name = null });
    }

    const call = hir.FnCall {
        .left = left,
        .args = try oargs.toOwnedSlice(self.allocator),
    };
    const callid = try self.builder.add_node(.fn_call, .init(0, self.file), call);
    return callid;
}


fn make_binding(self: *@This(), id: common.Span, expr: hir.HirNodeId, mod: ?hir.BindingModifier) !hir.HirNodeId {
    const intern = try self.context.intern_pool.put(id.get_string(self.builder.source));

    const nextid = self.builder.symtab.get_next_symbolid();
    const binding = hir.Binding {
        .id = nextid,
        .initialization = expr,
        .modifier = mod,
        .ty = null,
    };

    const binding_id = try self.builder.add_node(.binding, .init(0, self.file), binding);
    const symid = try self.builder.symtab.add_symbol(.{
        .declaration = binding_id,
        .id = intern,
        .span = id,
    });

    std.debug.assert(symid == nextid);

    return binding_id;
}

fn make_direct_access(self: *@This(), left: hir.HirNodeId, right: []const u8) !hir.HirNodeId {
    const rightid = try self.context.intern_pool.put(right);
    const access = hir.Access {
        .left = left,
        .right = .{ .id = rightid },
    };

    const accessid = try self.builder.add_node(.access, .init(0, self.file), access);
    return accessid;
}

fn make_multitype(self: *@This(), op: hir.TypeBinaryExprType, vals: []const hir.HirNodeId) !hir.HirNodeId {
    var expr: hir.HirNodeId = vals[0];
    if (vals.len == 1) return vals[0];
    for (1..vals.len) |i| {
        expr = try self.builder.add_node(.type_binary_expr, .init(0, self.file), hir.TypeBinaryExpr {
            .left = expr,
            .right = vals[i],
            .ty = op,
        });
    }
    return expr;
}

fn make_unit_type(self: *@This(), span: common.Span) !hir.HirNodeId {
    const unit = try self.make_prelude_import("unit", span);
    return unit;
}

fn make_label(self: *@This(), id: common.Span, expr: hir.HirNodeId) !hir.HirNodeId {
    const intern = try self.context.intern_pool.put(id.get_string(self.builder.source));

    const label = hir.TypeLabel {
        .id = intern,
        .expr = expr,
    };
    const labelid = try self.builder.add_node(.type_label, .init(0, self.file), label);
    return labelid;
}

fn make_block(self: *@This(), scope: hir.ScopeId, exprs: []const hir.HirNodeId) !hir.HirNodeId {
    const expr_arr = try self.allocator.dupe(hir.HirNodeId, exprs);
    const block = hir.Block {
        .scope = scope,
        .statements = expr_arr,
    };

    const blockid = try self.builder.add_node(.block, .init(0, self.file), block);
    return blockid;
}

fn wrap_block(self: *@This(), exprs: []const hir.HirNodeId) !hir.HirNodeId {
    const scope = try self.builder.add_scope(false);
    const block = try self.make_block(scope, exprs);
    return block;
}

fn make_prelude_import(self: *@This(), value: []const u8, span: common.Span) !hir.HirNodeId {
    const prelude_name = "prelude";
    const prelude_name_id = try self.context.intern_pool.put(prelude_name);
    const literal_node = hir.Literal {
        .string = prelude_name_id,
    };
    const terminal_node = hir.Terminal {
        .literal = literal_node,
    };
    const literal_nodeid = try self.builder.add_node(.terminal, span, terminal_node);
    const import_node = hir.Import {
        .value = literal_nodeid,
    };
    const import_nodeid = try self.builder.add_node(.import, span, import_node);

    const value_id = try self.context.intern_pool.put(value);

    const access_node = hir.Access {
        .left = import_nodeid,
        .right = .{ .id = value_id },
    };

    const access_nodeid = try self.builder.add_node(.access, .init(0, self.file), access_node);
    return access_nodeid;
}

fn make_label_from_function(self: *@This(), astid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(astid).@"0" == .fn_decl);
    const func: *ast.FnDecl = @alignCast(@ptrCast(self.tree.get(astid).@"1"));

    const label_ty = try self.make_type_from_function(astid);
    const default = if (func.body) |bd| blk: {
        const old_scope = self.builder.symtab.scope;
        _ = try self.builder.symtab.add_scope(true);
        var params: std.ArrayList(hir.LambdaParameter) = .empty;
        for (func.params) |p| {
            const mod: ?hir.BindingModifier = if (p.id.modifier) |mod| switch(mod.kind) {
                .alias => .alias,
                .move => .move,
                .mut => .mut,
            } else null;
            const par = hir.LambdaParameter {
                .id = try self.intern_span(p.id.id.span.a),
                .is_generic = p.is_generic,
                .modifier = mod,
                .ty = null,
            };
            try params.append(self.allocator, par);
            _ = try self.builder.symtab.add_symbol(.{
                .declaration = null,
                .id = par.id,
                .span = p.id.id.span.a,
            });
        }
        const old_in_func = self.in_func;
        self.in_func = true;
        const block = try self.lower_single(bd);
        self.in_func = old_in_func;
        self.builder.symtab.into_scope(old_scope);
        const lambda = hir.Lambda {
            .block = block,
            .return_ty = null,
            .params = try params.toOwnedSlice(self.allocator),
        };
        const lid = try self.builder.add_node(.lambda, self.tree.get_span(astid), lambda);
        break :blk lid;
    } else null;

    //NOTE: The default may actually go on the expression of the label instead of the label itself in the future.
    const label = try self.make_label(func.ident.span.a, label_ty);
    if (default) |def| {
        const default_node = hir.TypeDefault {
            .left = label,
            .right = def,
        };

        const default_nodeid = try self.builder.add_node(.type_default, self.tree.get_span(astid), default_node);
        return default_nodeid;
    }
    return label;
}

fn make_type_from_function(self: *@This(), astid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(astid).@"0" == .fn_decl);
    const func: *ast.FnDecl = @alignCast(@ptrCast(self.tree.get(astid).@"1"));

    var ret: hir.HirNodeId = undefined;
    
    if (func.return_ty) |rt| {
        ret = try self.lower_single(rt);
    } else {
        ret = try self.make_unit_type(self.tree.get_span(astid));
    }

    var params: std.ArrayList(hir.FnTypeParam) = .empty;

    for (func.params) |param| {
        var p: hir.FnTypeParam = undefined;
        if (param.is_generic) {
//            if (param.ty) |t| {
//                p = .{ .generic = .{ 
//                    }
//                };
//            } else {
//                p = .{ .generic = null };
//            }
        } else {
            p = .{ .other = try self.lower_single(param.ty.?)};
        }
        try params.append(self.allocator, p);
    }

    const func_ty = hir.TypeFunction {
        .params = try params.toOwnedSlice(self.allocator),
        .ret = ret,
    };
    
    const node = hir.TypeTerminal {
        .func = func_ty,
    };

    const nodeid = try self.builder.add_node(.type_terminal, self.tree.get_span(astid), node);
    return nodeid;
}

fn make_lambda_from_function(self: *@This(), astid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(astid).@"0" == .fn_decl);
    const func: *ast.FnDecl = @alignCast(@ptrCast(self.tree.get(astid).@"1"));
    std.debug.assert(func.body != null);
    var params: std.ArrayList(hir.LambdaParameter) = .empty;
    const old_scope = self.builder.symtab.scope;
    _ = try self.builder.symtab.add_scope(true);
    for (func.params) |param| {
        const param_id = try self.intern_span(param.id.id.span.a);
        _ = try self.builder.symtab.add_symbol(.{
            .declaration = astid,
            .id = param_id,
            .span = param.id.id.span.a,
        });
        const ty = if (param.ty) |t| try self.lower_single(t) else null;
        const lp = hir.LambdaParameter {
            .id = param_id,
            .is_generic = param.is_generic,
            .modifier = if(param.id.modifier) |mod| try self.ast_modifier_to_hir_modifier(mod) else null,
            .ty = ty,
        };
        try params.append(self.allocator, lp);
    }
    const ret_typ = if (func.return_ty) |rt| try self.lower_single(rt) else null;
    const old_in_func = self.in_func;
    self.in_func = true;
    const block = try self.lower_single(func.body.?);
    self.in_func = old_in_func;
    self.builder.symtab.into_scope(old_scope);
    const node = hir.Lambda {
        .block = block,
        .return_ty = ret_typ,
        .params = try params.toOwnedSlice(self.allocator),
    };
    const nodeid = try self.builder.add_node(.lambda, self.tree.get_span(astid), node);
    return nodeid;
}

fn make_if_like(self: *@This(), condition: hir.HirNodeId, then: hir.HirNodeId, else_id: hir.HirNodeId) !hir.HirNodeId {

    const True = try self.make_type_literal(.{ .@"bool" = true }, self.builder.get_span(then));
    const False = try self.make_type_literal(.{ .@"bool" = false }, self.builder.get_span(else_id));

    var arms: std.ArrayList(hir.MatchArm) = try .initCapacity(self.allocator, 2);

    arms.appendAssumeCapacity(.{
        .block = then,
        .captures = null,
        .pattern = True,
    });

    arms.appendAssumeCapacity(.{
        .block = else_id,
        .captures = null,
        .pattern = False,
    });

    const match = hir.Match {
        .expr = condition,
        .arms = try arms.toOwnedSlice(self.allocator),
    };

    const matchid = try self.builder.add_node(.match, .init(0, self.file), match);
    return matchid;
}

fn make_literal(self: *@This(), literal: hir.Literal, span: common.Span) !hir.HirNodeId {
    const node = hir.Terminal {
        .literal = literal,
    };
    const nodeid = try self.builder.add_node(.terminal, span, node);
    return nodeid;
}

fn make_type_literal(self: *@This(), literal: hir.Literal, span: common.Span) !hir.HirNodeId {
    const node = hir.TypeTerminal {
        .literal = literal,
    };
    const nodeid = try self.builder.add_node(.type_terminal, span, node);
    return nodeid;
}

fn ident_to_intern(self: *@This(), id: ast.Ident) !common.intern.InternId {
    if (id.span.is_b()) {
        return error.InvalidIdentifier;
    }
    return try self.context.intern_pool.put(id.span.a.get_string(self.builder.source));
}




fn init_int_from_string(self: *@This(), _value: []const u8) !common.numbers.Int {
    var value = try self.allocator.dupe(u8, _value);
    var negative: bool = false;
    if (value[0] == '-') {
        negative = true;
        value = value[1..];
    }
    var base: u8 = 10;
    if (value[0] == '0' and value.len > 1) {
        switch(value[1]) {
            'x', 'X' => base = 16,
            'o', 'O', => base = 8,
            'b', 'B' => base = 2,
            else => {},
        }
        value = value[1..];
    }

    var num = try common.numbers.Int.init(self.allocator);
    try num.setString(base, value);
    return num;
}

fn convert_string(self: *@This(), _value: []const u8) ![]const u8 {
    var out: std.ArrayList(u8) = try .initCapacity(self.allocator, _value.len);
    for (_value, 0..) |c, i| {
        if (c == '\\') {
            var char: ?u8 = null;
            var size: usize = 0;
            switch(_value[i+1]) {
                '0' => char = 0,
                'n' => char = '\n',
                't' => char = '\t',
                'r' => char = '\r',
                'v' => char = 11,
                'f' => char = 12,
                'b' => char = 127,
                '\'' => char = '\'',
                '"' => char = '"',
                '\\' => char = '\\',
                'x' => size = 2,
                'u' => size = 4,
                'U' => size = 8,
                else => {},
            }
            var k: usize = 0;
            while (size > 0) : (size -= 1) {
                const value = try std.fmt.charToDigit(_value[i], 16);
                try out.append(self.allocator, value);
                k -= 1;
            }
            if(char) |ch| try out.append(self.allocator, ch);
            continue;
        }
        try out.append(self.allocator, c);
    }
    return try out.toOwnedSlice(self.allocator);
}
fn resolve_top_level(self: *@This()) !void {
    const scope = try self.builder.symtab.add_scope(true);
    std.debug.assert(scope == 0);
    for (self.tree.program.items) |i| {
        switch(self.tree.get(i).@"0") {
            .fn_decl => {
                const node: *ast.FnDecl = @alignCast(@ptrCast(self.tree.get(i).@"1"));
                _ = try self.builder.symtab.add_symbol(.{ 
                    .declaration = i, 
                    .span = node.ident.span.a,
                    .id = try self.intern_span(node.ident.span.a)
                });
            },
            .var_decl => {
                const node: *ast.VarDecl = @alignCast(@ptrCast(self.tree.get(i).@"1"));
                const id = try self.builder.symtab.add_symbol(.{
                    .declaration = i,
                    .span = node.id.id.span.a,
                    .id = try self.intern_span(node.id.id.span.a)
                });
                std.debug.print("DEBUG: {}\n", .{id});
            },
            else => continue,
        }
    }
}

pub fn lower(self: *@This()) !Hir {
    try self.resolve_top_level();
    var top: std.ArrayList(hir.HirNodeId) = .empty;
    for (self.tree.program.items) |i| {
        if (self.tree.get(i).@"0" == .mod_stmt) {
            try self.lower_mod_stmt(i);
        } else {
            try top.append(self.allocator, try self.lower_single(i));
        }
    }
    self.builder.top = top;
    return try self.builder.build();
}
fn lower_single(self: *@This(), nodeid: ast.AstNodeId) anyerror!hir.HirNodeId {
    const kind, _ = self.tree.get(nodeid);
    const out = switch (kind) {
        .poison => try self.lower_poison(nodeid),
        .binary_expr => try self.lower_binary_expr(nodeid),
        .unary_expr => try self.lower_unary_expr(nodeid),
        .terminal => try self.lower_terminal(nodeid),
        .array_literal => try self.lower_array_literal(nodeid),
        .type_function => try self.lower_type_function(nodeid),
        .type_binary_expr => try self.lower_type_binary_expr(nodeid),
        .type_metadata => try self.lower_type_metadata(nodeid),
        .type_literal => try self.lower_type_literal(nodeid),
        .type_modifier => try self.lower_type_modifier(nodeid),
        .type_prefix => try self.lower_type_prefix(nodeid),
        .type_label => try self.lower_type_label(nodeid),
        .type_default => try self.lower_type_default(nodeid),
        .type_enum => try self.lower_type_enum(nodeid),
        .type_set => try self.lower_type_set(nodeid),
        .type_struct => try self.lower_type_struct(nodeid),
        .type_impl => try self.lower_type_impl(nodeid),
        .type_range => try self.lower_type_range(nodeid),
        .assignment => try self.lower_assignment(nodeid),
        .match => try self.lower_match(nodeid),
        .while_loop => try self.lower_while(nodeid),
        .for_loop => try self.lower_for(nodeid),
        .loop => try self.lower_loop(nodeid),
        .loop_control => try self.lower_loop_control(nodeid),
        .block => try self.lower_block(nodeid),
        .var_decl => try self.lower_var_decl(nodeid),
        .fn_decl => try self.lower_fn_decl(nodeid),
        .fn_call => try self.lower_fn_call(nodeid),
        .lambda => try self.lower_lambda(nodeid),
        .return_stmt => try self.lower_return(nodeid),
        .terminated => try self.lower_terminated(nodeid),
        .initializer => try self.lower_initializer(nodeid),
        .access_operator => try self.lower_access(nodeid),
        .index => try self.lower_index(nodeid),
        .unwrap => try self.lower_unwrap(nodeid),
        .slice => try self.lower_slice(nodeid),
        .import => try self.lower_import(nodeid),
        //.attribute_list => try self.lower_attribute_list(nodeid),
        else => |e| {
            if (e == .mod_stmt and self.has_mod_expr) {
                const err = errors.TooManyModulesError {
                    .span = self.tree.get_span(nodeid),
                };
                const errid = try self.context.session.push(try err.get_error_type(self.allocator));
                const poison = try self.builder.add_node(.poison, self.tree.get_span(nodeid), hir.Poison {.error_id = errid});
                return poison;
            }
            std.debug.print("UNIMPLEMENTED: {any}\n", .{e});
            unreachable;
        },
    };
    return out;
}

fn lower_mod_stmt(self: *@This(), nodeid: ast.AstNodeId) !void {
    std.debug.assert(self.tree.get(nodeid).@"0" == .mod_stmt);
    const ast_node: *ast.ModStmt = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    if (self.has_mod_expr) {
        const err = errors.TooManyModulesError {
            .span = self.tree.get_span(nodeid),
        };
        const errid = try self.context.session.push(try err.get_error_type(self.allocator));
        _ = errid;
    }
    const expr = try self.lower_single(ast_node.expression);
    self.has_mod_expr = true;
    self.builder.set_mod_expr(expr);
}

fn lower_poison(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .poison);
    const ast_node: *ast.Poison = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    
    const node = hir.Poison {
        .error_id = ast_node.error_id,
    };

    const out = try self.builder.add_node(.poison, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_binary_expr(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .binary_expr);
    const ast_node: *ast.BinaryExpr = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const left = try self.lower_single(ast_node.left);
    const right = try self.lower_single(ast_node.right);

    const op: hir.BinaryExprKind = switch(ast_node.op.tag) {
        .amp => .bitand,
        .pipe => .bitor,
        .caret => .bitxor,
        .eq2 => .eq,
        .bangeq => .neq,
        .lt => .lt,
        .lteq => .lteq,
        .gt => .gt,
        .gteq => .gteq,
        .plus => .add,
        .minus => .sub,
        .star => .mult,
        .slash => .div,
        .percent => .mod,
        .lt2 => .lshift,
        .gt2 => .rshift,
        else => unreachable,
    };

    const node = hir.BinaryExpr {
        .left = left,
        .right = right,
        .kind = op,
    };

    const out = try self.builder.add_node(.binary_expr, self.tree.get_span(nodeid), node);
    return out;
}


fn lower_unary_expr(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .unary_expr);
    const ast_node: *ast.UnaryExpr = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const expr = try self.lower_single(ast_node.expr);
    const overload = try self.unary_operator_to_overload(ast_node.op.tag, expr);
    return overload;
}

fn lower_terminal(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .terminal);
    const ast_node: *ast.Terminal = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const span = self.tree.get_span(nodeid);
    switch(ast_node.termtype) {
        .symbol => |id| {
            const intern_id = try self.context.intern_pool.put(id.span.a.get_string(self.builder.source));
            const term = hir.Terminal {
                .literal = .{
                    .symbol = intern_id,
                },
            };

            const termid = try self.builder.add_node(.terminal, self.tree.get_span(nodeid), term);
            return termid;
        },
        .value => |tok| {
            const str = tok.span.get_string(self.builder.source);
            switch (tok.tag) {
                .int_literal => {
                    const term = hir.Terminal {
                        .literal = .{
                            .integer = try self.init_int_from_string(str),
                        },
                    };
                    const termid = try self.builder.add_node(.terminal, span, term);
                    return termid;
                },
                .float_literal => {
                    const term = hir.Terminal {
                        .literal = .{
                            .float = try common.numbers.Float.init_str(str),
                        },
                    };
                    const termid = try self.builder.add_node(.terminal, span, term);
                    return termid;
                },
                .keyword_true, .keyword_false => {
                    const term = hir.Terminal {
                        .literal = .{
                            .@"bool" = if(tok.tag == .keyword_true) true else false,
                        },
                    };
                    const termid = try self.builder.add_node(.terminal, span, term);
                    return termid;
                },
                .string_literal => {
                    const escaped = try self.convert_string(str);
                    const id = try self.context.intern_pool.put(escaped);
                    const term = hir.Terminal {
                        .literal = .{
                            .string = id,
                        },
                    };
                    const termid = try self.builder.add_node(.terminal, span, term);
                    return termid;
                },
                .raw_string_literal => {
                    const content = str[1..str.len-1];
                    const id = try self.context.intern_pool.put(content);
                    const term = hir.Terminal {
                        .literal = .{
                            .string = id,
                        },
                    };
                    const termid = try self.builder.add_node(.terminal, span, term);
                    return termid;
                },
                .ident => {
                    const sym_id = try self.builder.id_of(str);
                    if (sym_id == null) {
                        const err = errors.UnkownIdentifierError {
                            .id = tok.span,
                        };

                        const errid = try self.context.session.push(try err.get_error_type(self.allocator));
                        const errnode = try self.builder.add_node(.poison, span, hir.Poison { .error_id = errid });
                        return errnode;
                    }
                    const term = hir.Terminal {
                        .id = sym_id.?,
                    };
                    const termid = try self.builder.add_node(.terminal, span, term);
                    return termid;
                },
                else => unreachable,
            }
        },
        .discard => {
            const lit = hir.Literal.discard;
            const term = hir.Terminal {
                .literal = lit,
            };
            const out = try self.builder.add_node(.terminal, self.tree.get_span(nodeid), term);
            return out;
        },
    }
    unreachable;
}


fn lower_array_literal(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .array_literal);
    const ast_node: *ast.ArrayLiteral = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const span = self.tree.get_span(nodeid);
    var vals: std.ArrayList(hir.HirNodeId) = .empty;
    for (ast_node.values) |v| {
        try vals.append(self.allocator, try self.lower_single(v));
    }
    const arr = hir.ArrayLiteral {
        .values = try vals.toOwnedSlice(self.allocator),
    };
    const node = hir.Terminal {
        .array = arr,
    };
    const out = try self.builder.add_node(.terminal, span, node);
    return out;
}

fn lower_type_function(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_function);
    const ast_node: *ast.TypeFunction = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const span = self.tree.get_span(nodeid);
    var params: std.ArrayList(hir.FnTypeParam) = .empty;

    for (ast_node.params) |p| {
        switch(p) {
            .@"type" => |ty| try params.append(self.allocator, .{ .other = try self.lower_single(ty)}),
            .generic => |gen| {
                const id = try self.ident_to_intern(gen.id);
                const expr = if (gen.expr) |expr| try self.lower_single(expr) else null;
                try params.append(self.allocator, .{ .generic = .{ .id = id, .tyexpr = expr }});
            }
        }
    }
    const ret = if (ast_node.ret_ty) |ret| try self.lower_single(ret) else null;

    const fn_type = hir.TypeFunction {
        .params = try params.toOwnedSlice(self.allocator),
        .ret = ret,
    };

    const node = hir.TypeTerminal {
        .func = fn_type,
    };
    const out = try self.builder.add_node(.type_terminal, span, node);
    return out;
}

fn lower_type_binary_expr(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_binary_expr);
    const ast_node: *ast.TypeBinaryExpr = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const span = self.tree.get_span(nodeid);

    const left = try self.lower_single(ast_node.left);
    const right = try self.lower_single(ast_node.right);

    const op: hir.TypeBinaryExprType = switch(ast_node.op) {
        .Union => .@"union",
        .Product => .product,
        .Intersection => .intersection,
        .Difference => .difference,
        .Membership => .membership,
        .Subset => .subset,
        .SuperSet => .superset,
        .StrictSubset => .strict_subset,
        .StrictSuperSet => .strict_superset,
        .Equality => .equality,
    };

    const node = hir.TypeBinaryExpr {
        .left = left,
        .right = right,
        .ty = op,
    };
    const out = try self.builder.add_node(.type_binary_expr, span, node);
    return out;
}

fn lower_type_metadata(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_metadata);
    const ast_node: *ast.TypeMetadata = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const span = self.tree.get_span(nodeid);

    const left = try self.lower_single(ast_node.left);
    const right = try self.lower_single(ast_node.right);

    const op: hir.TypeBinaryExprType = switch(ast_node.op) {
        .associative => .associative,
    };

    const node = hir.TypeBinaryExpr {
        .left = left,
        .right = right,
        .ty = op,
    };

    const out = try self.builder.add_node(.type_binary_expr, span, node);
    return out;
}
fn lower_type_literal(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_literal);
    const ast_node: *ast.TypeLiteral = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const span = self.tree.get_span(nodeid);
    const out_node: hir.TypeTerminal = switch(ast_node.*) {
        .@"type" => .@"type",
        .discard => hir.TypeTerminal { .literal = .discard },
        .self => .Self,
        .@"anytype" => .@"anytype",
        .anyint => .anyint,
        .anyfloat => .anyfloat,
        .symbol => |id| blk: {
            const intern = try self.intern_span(id.span.a);
            break :blk hir.TypeTerminal { .literal = .{ .symbol = intern }};
        },
        .value => |val| blk: {
            const str = val.span.get_string(self.builder.source);
            const lit: hir.Literal = switch(val.tag) {
                .int_literal => .{ .integer = try self.init_int_from_string(str), },
                .float_literal => .{ .float = try common.numbers.Float.init_str(str) },
                .keyword_true, .keyword_false => .{ .@"bool" = if (val.tag == .keyword_true) true else false, },
                .string_literal => blk2: {
                    const escaped = try self.convert_string(str);
                    const id = try self.context.intern_pool.put(escaped);
                    break :blk2 .{ .string = id };
                },
                .raw_string_literal => blk3: {
                    const content = str[1..str.len-1];
                    const id = try self.context.intern_pool.put(content);
                    break :blk3 .{ .string = id };
                },
                else => unreachable,

            };

            const term = hir.TypeTerminal {
                .literal = lit,
            };
            break :blk term;
        },
    };
    return try self.builder.add_node(.type_terminal, span, out_node);
} 

fn lower_type_modifier(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_modifier);
    const ast_node: *ast.TypeModifier = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    var expr = try self.lower_single(ast_node.expr);
    for (ast_node.mods) |mod| {
        const string = switch(mod) {
            .Array => "array",
            .Reference => "ref",
            .ReferenceMut => "refmut",
            .Slice => "slice",
        };
        const prelude_id = try self.make_prelude_import(string, self.tree.get_span(nodeid));

        expr = try self.make_fn_call(prelude_id, &[_]hir.HirNodeId { expr });
    }
    return expr;
}

fn lower_type_prefix(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_prefix);
    const ast_node: *ast.TypePrefix = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const span = self.tree.get_span(nodeid);

    const expr = try self.lower_single(ast_node.expr);

    const op: hir.TypePrefixKind = switch(ast_node.kind) {
        .relevant => .relevant,
    };

    const node = hir.TypePrefix {
        .expr = expr,
        .kind = op,
    };

    const out = try self.builder.add_node(.type_prefix, span, node);
    return out;
}

 fn lower_type_label(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_label);
    const ast_node: *ast.TypeLabel = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const span = self.tree.get_span(nodeid);

    const expr = try self.lower_single(ast_node.expr);

    const label_id = 
        if (ast_node.label == .discard) null else 
            try self.context.intern_pool.put(ast_node.label.span.a.get_string(self.builder.source));
    const node = hir.TypeLabel {
        .expr = expr,
        .id = label_id,
    };

    const out = try self.builder.add_node(.type_label, span, node);
    return out;
 }

fn lower_type_default(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_default);
    const ast_node: *ast.TypeDefault = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const span = self.tree.get_span(nodeid);

    const left = try self.lower_single(ast_node.left);
    const right = try self.lower_single(ast_node.right);

    const node = hir.TypeDefault {
        .left = left,
        .right = right,
    };

    const out = try self.builder.add_node(.type_default, span, node);
    return out;
}

fn lower_type_enum(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_enum);
    const ast_node: *ast.TypeEnum = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    var variants: std.ArrayList(hir.HirNodeId) = .empty;
    for (ast_node.variants) |variant| {
        try variants.append(self.allocator, try self.lower_single(variant));
    }

    const out = try self.make_multitype(.@"union", try variants.toOwnedSlice(self.allocator));
    return out;
}

fn lower_type_set(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_set);
    const ast_node: *ast.TypeSet = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    var exprs: std.ArrayList(hir.HirNodeId) = try .initCapacity(self.allocator, ast_node.values.len);
    for (ast_node.values) |v| {
        try exprs.append(self.allocator, try self.lower_single(v));
    }

    const node = hir.TypeTerminal {
        .set = try exprs.toOwnedSlice(self.allocator),
    };

    const out = try self.builder.add_node(.type_terminal, self.tree.get_span(nodeid), node);
    return out;
}



fn lower_type_struct(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_struct);
    const ast_node: *ast.TypeStruct = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    var fields: std.ArrayList(hir.HirNodeId) = .empty;
    for (ast_node.field_labels, ast_node.field_exprs) |ast_label, ast_expr| {
        const expr = try self.lower_single(ast_expr);
        const label = if (ast_label == .discard) null else 
            try self.context.intern_pool.put(ast_label.span.a.get_string(self.builder.source));
        var combined_span = self.tree.get_span(expr);
        if (ast_label == .span) {
            combined_span.merge(ast_label.span.a);
        }
        const label_node = hir.TypeLabel {
            .expr = expr,
            .id = label,
        };
        const label_id = try self.builder.add_node(.type_label, combined_span, label_node);
        try fields.append(self.allocator, label_id);
    }

    const out = try self.make_multitype(.product, try fields.toOwnedSlice(self.allocator));
    return out;
} 

fn lower_type_impl(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_impl);
    const ast_node: *ast.TypeImpl = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    var exprs: std.ArrayList(hir.HirNodeId) = .empty;
    for (ast_node.declarations) |decl| {
        const kind = self.tree.get(decl).@"0";
        switch(kind) {
            .var_decl => { std.log.err("Unimplemented\n", .{}); unreachable; },
            .fn_decl => {
                const expr = try self.make_label_from_function(decl);
                try exprs.append(self.allocator, expr);
            },
            else => unreachable,
        }
    }

    if (exprs.items.len > 1) {
        const out = try self.make_multitype(.@"union", try exprs.toOwnedSlice(self.allocator));
        return out;
    } else {
        if (exprs.items.len == 0) {
            return try self.make_unit_type(self.tree.get_span(nodeid));
        } 
        return exprs.items[0];
    }
    unreachable;
}

fn lower_type_range(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .type_range);
    const ast_node: *ast.TypeRange = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    
    const left = try self.lower_single(ast_node.start);
    const right = try self.lower_single(ast_node.end);

    const range = hir.TypeRange {
        .left = left,
        .right = right,
        .left_inclusive = ast_node.start_inclusive,
        .right_inclusive = ast_node.end_inclusive,
    };

    const node = hir.TypeTerminal {
        .range = range,
    };

    const out = try self.builder.add_node(.type_terminal, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_assignment(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .assignment);
    const ast_node: *ast.Assignment = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    
    const saved_in_lvalue = self.in_lvalue;
    self.in_lvalue = true;
    const lvalue = try self.lower_single(ast_node.lvalue);
    self.in_lvalue = saved_in_lvalue;

    const combined_op: ?hir.BinaryExprKind = switch(ast_node.op.tag) {
        .eq => null,
        .pluseq => .add,
        .minuseq => .sub,
        .stareq => .mult,
        .slasheq => .div,
        .percenteq => .mod,
        .lt2eq => .lshift,
        .gt2eq => .rshift,
        .ampeq => .bitand,
        .pipeeq => .bitor,
        .careteq => .bitxor,
        .amp2eq => .logand,
        .pipe2eq => .logor,
        else => unreachable,
    };

    var expr = try self.lower_single(ast_node.expr);

    if (combined_op) |c| {
        const node = hir.BinaryExpr {
            .kind = c,
            .left = lvalue,
            .right = expr,
        };
        expr = try self.builder.add_node(.binary_expr, self.tree.get_span(nodeid), node);
    }

    const assignment = hir.Assignment {
        .left = lvalue,
        .right = expr,
    };

    const out = try self.builder.add_node(.assignment, self.tree.get_span(nodeid), assignment);
    return out;
}

fn lower_match(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .match);
    const ast_node: *ast.Match = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const expr = try self.lower_single(ast_node.expr);

    var arms: std.ArrayList(hir.MatchArm) = .empty;

    for (ast_node.arms) |arm| {
        const old_scope = self.builder.symtab.scope;
        _ = try self.builder.symtab.add_scope(true);
        const pattern = try self.lower_single(arm.pattern);
        
        var captures: std.ArrayList(?common.intern.InternId) = .empty;

        if (arm.captures) |capts| {
            for (capts) |capture| {
                if (capture == .discard) {
                    try captures.append(self.allocator, null);
                } else {
                    const id = try self.context.intern_pool.put(capture.span.a.get_string(self.builder.source));
                    _ = try self.builder.symtab.add_symbol(.{
                        .declaration = null,
                        .id = id,
                        .span = capture.span.a,
                    });
                    try captures.append(self.allocator, id);
                }
            }
        }

        const body = try self.lower_single(arm.block);

        const match_arm = hir.MatchArm {
            .block = body,
            .captures = try captures.toOwnedSlice(self.allocator),
            .pattern = pattern,
        };

        self.builder.symtab.into_scope(old_scope);

        try arms.append(self.allocator, match_arm);
    }

    const node = hir.Match {
        .expr = expr,
        .arms = try arms.toOwnedSlice(self.allocator),
    };

    const out = try self.builder.add_node(.match, self.tree.get_span(nodeid), node);
    return out;
}


fn lower_while(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .while_loop);
    const ast_node: *ast.WhileLoop = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const condition = try self.lower_single(ast_node.condition);

    const block = try self.lower_single(ast_node.block);

    const loop_control = try self.builder.add_node(.loop_control, self.tree.get_span(nodeid),
        hir.LoopControl.@"break");

    const body = try self.make_if_like(condition, block, loop_control);
    const loop = try self.builder.add_node(.loop, self.tree.get_span(nodeid),
        hir.Loop { .block = body });
    return loop;
}

fn lower_for(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .for_loop);
    const ast_node: *ast.ForLoop = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const iterator = try self.lower_single(ast_node.expr);
    const iterator_variable_intern_id = try self.context.intern_pool.put("__iterator");
    const iterator_binding_node = hir.Binding {
        .id = iterator_variable_intern_id,
        .initialization = iterator,
        .modifier = .mut,
        .ty = null,
    };
     const id = try self.builder.add_node(.binding, self.tree.get_span(nodeid), iterator_binding_node);

    const old_scope = self.builder.symtab.scope;
    _ = try self.builder.symtab.add_scope(true);

    const iterator_variable_id = try self.builder.symtab.add_symbol(.{
        .declaration = id,
        .id = try self.intern_span(ast_node.ident.span.a),
        .span = ast_node.ident.span.a,
    });

    const iterator_variable_term = try self.builder.add_node(.terminal, self.tree.get_span(nodeid), hir.Terminal { .id = iterator_variable_id, });
    const iterator_advance_access = try self.make_direct_access(iterator_variable_term, common.intrins.get_operator_overload(.next));

    const iterator_advance = try self.make_fn_call(iterator_advance_access, &[_]hir.HirNodeId{});

    const old_in_loop = self.in_loop;
    self.in_loop = true;
    const body = try self.lower_single(ast_node.block);
    self.in_loop = old_in_loop;

    const end_pattern = try self.make_type_literal(.{.symbol = try self.context.intern_pool.put("end")}, self.tree.get_span(nodeid));

    const discard_pattern = try self.make_type_literal(.discard, self.tree.get_span(nodeid));

    const loop_break = try self.builder.add_node(.loop_control, self.tree.get_span(nodeid),
        hir.LoopControl.@"break");

    self.builder.symtab.into_scope(old_scope);

    var arms: std.ArrayList(hir.MatchArm) = try .initCapacity(self.allocator, 2);

    arms.appendAssumeCapacity(.{
        .pattern = end_pattern,
        .block = loop_break,
        .captures = null,
    });

    arms.appendAssumeCapacity(.{
        .pattern = discard_pattern,
        .block = body,
        .captures = try self.allocator.dupe(?common.intern.InternId, 
            &[_]?common.intern.InternId { try self.context.intern_pool.put(ast_node.ident.span.a.get_string(self.builder.source)) }), 
    });

    const match_node = hir.Match {
        .expr = iterator_advance,
        .arms = try arms.toOwnedSlice(self.allocator),
    };

    const match = try self.builder.add_node(.match, self.tree.get_span(nodeid), match_node);

    const loop = try self.builder.add_node(.loop, self.tree.get_span(nodeid), hir.Loop { .block = match });
    return loop;
}

fn lower_loop(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .loop);
    const ast_node: *ast.Loop = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const block = try self.lower_single(ast_node.block);

    const node = hir.Loop {
        .block = block,
    };

    const out = try self.builder.add_node(.loop, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_loop_control(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .loop_control);
    const ast_node: *ast.LoopControl = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    if (!self.in_loop) {
        const err = errors.IncorrectContextError {
            .kind = switch(ast_node.control) {
                .@"break" => .@"break",
                .@"continue" => .@"continue",
            },
            .span = self.tree.get_span(nodeid),
        };
        const errid = try self.context.session.push(try err.get_error_type(self.allocator));
        const poison = try self.builder.add_node(.poison, self.tree.get_span(nodeid), hir.Poison {.error_id = errid});
        return poison;
    }

    const node: hir.LoopControl = switch(ast_node.control) {
        .@"break" => .@"break",
        .@"continue" => .@"continue",
    };

    const out = try self.builder.add_node(.loop_control, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_block(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .block);
    const ast_node: *ast.Block = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const old_scope = self.builder.symtab.scope;
    const new_scope = try self.builder.symtab.add_scope(true);
    var exprs: std.ArrayList(hir.HirNodeId) = try .initCapacity(self.allocator, ast_node.exprs.len);
    for (ast_node.exprs) |expr| {
        const hir_expr = try self.lower_single(expr);
        exprs.appendAssumeCapacity(hir_expr);
    }

    self.builder.symtab.into_scope(old_scope);

    const node = hir.Block {
        .scope = new_scope,
        .statements = try exprs.toOwnedSlice(self.allocator),
    };

    const out = try self.builder.add_node(.block, self.tree.get_span(nodeid), node);
    return out;
}


fn lower_var_decl(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .var_decl);
    const ast_node: *ast.VarDecl = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
    const ident = ast_node.id;
    if (ident.id == .discard) {
        //Cannot use '_' as a variable name
        return error.HirError;
    }
    const expr = try self.lower_single(ast_node.initialize);
    const ident_intern_id = try self.context.intern_pool.put(ast_node.id.id.span.a.get_string(self.builder.source));
    const symid = try self.builder.symtab.add_symbol(.{
        .declaration = nodeid,
        .id = ident_intern_id,
        .span = ast_node.id.id.span.a
    });

    const mod: ?hir.BindingModifier = if (ident.modifier) |mod| switch(mod.kind) {
        .alias => .alias,
        .mut => .mut,
        .move => .move,
    } else null;

    const node = hir.Binding {
        .id = symid,
        .initialization = expr,
        .modifier = mod,
        .ty = if(ast_node.ty) |ty| try self.lower_single(ty) else null,
    };

    const out = try self.builder.add_node(.binding, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_fn_decl(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .fn_decl);
    const ast_node: *ast.FnDecl = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const lambda = try self.make_lambda_from_function(nodeid);

    const binding = try self.make_binding(ast_node.ident.span.a, lambda, null);
    return binding;
}

fn lower_fn_call(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .fn_call);
    const ast_node: *ast.FnCall = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const left = try self.lower_single(ast_node.left);

    var args: std.ArrayList(hir.FnArg) = try .initCapacity(self.allocator, ast_node.params.len);

    for (ast_node.params) |fn_arg| {
        const value = try self.lower_single(fn_arg.val);
        const id = if(fn_arg.id) |id| try self.context.intern_pool.put(id.span.a.get_string(self.builder.source)) else null;
        const is_generic = fn_arg.is_generic;

        const arg = hir.FnArg {
            .expr = value,
            .is_generic = is_generic,
            .param_name = id,
        };

        args.appendAssumeCapacity(arg);
    }

    const node = hir.FnCall {
        .left = left,
        .args = try args.toOwnedSlice(self.allocator),
    };

    const out = try self.builder.add_node(.fn_call, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_lambda(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .lambda);
    const ast_node: *ast.Lambda = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const old_scope = self.builder.symtab.scope;
    _ = try self.builder.symtab.add_scope(true);

    var params: std.ArrayList(hir.LambdaParameter) = try .initCapacity(self.allocator, ast_node.params.len);
    for (ast_node.params) |param| {
        const id = try self.context.intern_pool.put(param.ident.span.a.get_string(self.builder.source));
        const mod: ?hir.BindingModifier = if (param.mod) |m| 
            switch(m.kind) {
                .alias => .alias,
                .mut => .mut,
                .move => .move,
            }
            else null;

        const ty = if (param.ty) |t| try self.lower_single(t) else null;
        params.appendAssumeCapacity(.{
            .is_generic = param.is_generic,
            .id = id,
            .modifier = mod,
            .ty = ty,
        });
    }

    const ret_ty = if (ast_node.ret_ty) |ret| try self.lower_single(ret) else null;
    const old_in_function = self.in_func;
    self.in_func = true;
    const body = try self.lower_single(ast_node.expr);
    self.in_func = old_in_function;

    self.builder.symtab.into_scope(old_scope);
    const node = hir.Lambda {
        .block = body,
        .params = try params.toOwnedSlice(self.allocator),
        .return_ty = ret_ty,
    };

    const out = try self.builder.add_node(.lambda, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_return(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .return_stmt);
    const ast_node: *ast.ReturnStmt = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    if (!self.in_func) {
        const err = errors.IncorrectContextError {
            .kind = .@"return",
            .span = self.tree.get_span(nodeid),
        };
        const errid = try self.context.session.push(try err.get_error_type(self.allocator));
        const poison = try self.builder.add_node(.poison, self.tree.get_span(nodeid), hir.Poison { .error_id = errid });
        return poison;
    }

    const expr = try self.lower_single(ast_node.expr);

    const node = hir.Return {
        .expr = expr,
    };

    const out = try self.builder.add_node(.return_stmt, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_terminated(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .terminated);
    const ast_node: *ast.Terminated = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const expr = try self.lower_single(ast_node.expr);
    const node = hir.Terminated {
        .node = expr,
    };

    const out = try self.builder.add_node(.terminated, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_initializer(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .initializer);
    const ast_node: *ast.Initializer = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const ty = if (ast_node.ty) |t| try self.lower_single(t) else null;

    var fields: std.ArrayList(hir.CompoundLiteralValue) = try .initCapacity(self.allocator, ast_node.fields.len);
    for (ast_node.fields) |field| {
        const field_expr = try self.lower_single(field.value);

        const id = if (field.id) |id| try self.context.intern_pool.put(id.span.a.get_string(self.builder.source)) else null;

        const f = hir.CompoundLiteralValue {
            .label = id,
            .value = field_expr,
        };

        fields.appendAssumeCapacity(f);
    }

    const compound_lit = hir.CompoundLiteral {
        .ty = ty,
        .values = try fields.toOwnedSlice(self.allocator),
    };

    const node = hir.Terminal {
        .compound = compound_lit,
    };

    const out = try self.builder.add_node(.terminal, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_access(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .access_operator);
    const ast_node: *ast.AccessOperator = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const left = try self.lower_single(ast_node.left);

    var right: ?hir.AccessValue = null;
    if (ast_node.right.tag == .ident) {
        right = .{ .id = try self.context.intern_pool.put(ast_node.right.span.get_string(self.builder.source))};
    } else if (ast_node.right.tag == .int_literal) {
        const lit = hir.Literal {
            .integer = try self.init_int_from_string(ast_node.right.span.get_string(self.builder.source)),
        };
        const term = hir.Terminal {
            .literal = lit,
        };
        right = .{ .number = try self.builder.add_node(.terminal, ast_node.right.span, term)};
    }

    const node = hir.Access {
        .left = left,
        .right = right.?,
    };

    const out = try self.builder.add_node(.access, self.tree.get_span(nodeid), node);
    return out;
}

fn lower_index(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .index);
    const ast_node: *ast.IndexOp = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const left = try self.lower_single(ast_node.expr);

    const index_expr = try self.lower_single(ast_node.index);

    const access = try self.make_direct_access(left, common.intrins.get_operator_overload(.index));

    const call = try self.make_fn_call(access, &[_]hir.HirNodeId{index_expr});
    
    return call;
}

fn lower_unwrap(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .unwrap);
    const ast_node: *ast.Unwrap = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const expr = try self.lower_single(ast_node.expr);

    const access = try self.make_direct_access(expr, common.intrins.get_operator_overload(.unwrap));

    const call = try self.make_fn_call(access, &[_]hir.HirNodeId{});
    return call;
}

fn lower_slice(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .slice);
    const ast_node: *ast.SliceOp = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const left = try self.lower_single(ast_node.left);

    const start = try self.lower_single(ast_node.left);

    const end = if (ast_node.right) |right| try self.lower_single(right) else null;

    const access = try self.make_direct_access(left, common.intrins.get_operator_overload(.slice));

    const second_arg = if(end) |e| e else try self.make_literal(.{ .symbol = try self.context.intern_pool.put("null")}, self.tree.get_span(nodeid));

    const call = try self.make_fn_call(access, &[_]hir.HirNodeId{start, second_arg});
    return call;
}

fn lower_import(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .import);
    const ast_node: *ast.Import = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const expr = try self.lower_single(ast_node.expr);

    const node = hir.Import {
        .value = expr,
    };

    const import = try self.builder.add_node(.import, self.tree.get_span(nodeid), node);

    return import;
}



//TODO: Implement
//fn lower_attribute_list(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
//    std.debug.assert(self.tree.get(nodeid).@"0" == .attribute_list);
//    const ast_node: *ast.AttributeList = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));
//    const expr = try self.lower_single(ast_node.value);
//    var attribs: std.ArrayList(hir.Attribute) = try .initCapacity(self.allocator, ast_node.attributes.len);
//
//    for (ast_node.attributes) |attrib| {
//        const intern_id = try self.context.intern_pool.put(attrib.id.span.a.get_string(self.builder.source));
//        const symbol = 
//
//    }
//}
