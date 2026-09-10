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
        else => unreachable,
    };

    const funcidstr = common.intrins.get_operator_overload(op_type);

    const symbol = self.builder.symbol_of(funcidstr).?;

    const term = hir.Terminal {
        .id = symbol,
    };

    const termid = try self.builder.add_node(.terminal, .init(0, self.file), term);

    const access = hir.Access {
        .left = expr,
        .right = termid,
    };

    const accessid = try self.builder.add_node(.access, .init(0, self.file), access);

    const call = try self.make_fn_call(accessid, &.{});
    return call;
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
    const sym = try self.builder.add_symbol(id);
    const intern = self.builder.get_symbol(sym).id;

    const binding = hir.Binding {
        .id = intern,
        .initialization = expr,
        .modifier = mod,
    };

    const binding_id = try self.builder.add_node(.binding, .init(0, self.file), binding);
    return binding_id;
}

fn make_direct_access(self: *@This(), left: hir.HirNodeId, right: []const u8) !hir.HirNodeId {
    const sym = self.builder.symbol_of(right);
    if (sym == null) {
        unreachable;
    }

    const term = hir.Terminal {
        .id = sym.?,
    };

    const rightid = try self.builder.add_node(.terminal, .init(0, self.file), term);

    const access = hir.Access {
        .left = left,
        .right = rightid,
    };

    const accessid = try self.builder.add_node(.access, .init(0, self.file), access);
    return accessid;
}

fn make_multitype(self: *@This(), op: hir.TypeBinaryExprType, vals: []const hir.HirNodeId) !hir.HirNodeId {
    var expr: hir.HirNodeId = vals[0];
    if (vals.len == 0) unreachable;
    if (vals.len % 2 == 0) unreachable;
    for (1..vals.len) |i| {
        expr = try self.builder.add_node(.type_binary_expr, .init(0, self.file), hir.TypeBinaryExpr {
            .left = expr,
            .right = vals[i],
            .ty = op,
        });
    }
    return expr;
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

fn make_block(self: *@This(), scope: hir.ScopeId, mod: ?hir.EvalModifier, exprs: []const hir.HirNodeId) !hir.HirNodeId {
    const expr_arr = try self.allocator.dupe(hir.HirNodeId, exprs);
    const block = hir.Block {
        .scope = scope,
        .statements = expr_arr,
        .mod = mod,
    };

    const blockid = try self.builder.add_node(.block, .init(0, self.file), block);
    return blockid;
}

fn ident_to_intern(self: *@This(), id: ast.Ident) !common.intern.InternId {
    if (id.span.is_b()) {
        return error.InvalidIdentifier;
    }
    return try self.context.intern_pool.put(id.span.a.get_string(self.builder.source));
}


pub fn lower(self: *@This()) !Hir {
    for (self.tree.node, 0..) |_, i| {
        _ = try self.lower_single(i);
    }
    return try self.builder.build();
}

fn lower_single(self: *@This(), nodeid: ast.AstNodeId) anyerror!hir.HirNodeId {
    const kind, _ = self.tree.get(nodeid);
    const out = switch (kind) {
        .poison => try self.lower_poison(nodeid),
        .item => try self.lower_item(nodeid),
        .mod_stmt => try self.lower_mod_stmt(nodeid),
        .binary_expr => try self.lower_binary_expr(nodeid),
        .unary_expr => try self.lower_unary_expr(nodeid),
        .terminal => try self.lower_terminal(nodeid),
        .type_binary_expr => try self.lower_type_binary_expr(nodeid),
        .type_metadata => try self.lower_type_metadat(nodeid),
        .type_literal => try self.lower_type_literal(nodeid),
        .type_modifier => try self.lower_type_modifier(nodeid),
        .type_prefix => try self.lower_type_prefix(nodeid),
        .type_label => try self.lower_type_label(nodeid),
        .type_default => try self.lower_type_default(nodeid),
        .type_enum => try self.lower_enum(nodeid),
        .type_struct => try self.lower_struct(nodeid),
        .type_impl => try self.lower_impl(nodeid),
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
        .attribute_list => try self.lower_attribute_list(nodeid),
        else => |e| {
            std.debug.print("UNIMPLEMENTED: {any}\n", .{e});
            unreachable;
        },
    };
    return out;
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

fn lower_item(self: *@This(), nodeid: ast.AstNodeId) !hir.HirNodeId {
    std.debug.assert(self.tree.get(nodeid).@"0" == .item);
    const ast_node: *ast.Item = @alignCast(@ptrCast(self.tree.get(nodeid).@"1"));

    const item = try self.lower_single(ast_node.item);
    const linkage = if (ast_node.linkage) |linkage|
            switch(linkage) {
                .@"extern" => hir.Linkage.@"extern",
                .@"export" => hir.Linkage.@"export",
            } else null;
}



