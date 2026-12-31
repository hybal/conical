//! Hir -> Tir conversion, produces untype instructions
const std = @import("std");
const common = @import("common");
const hir = @import("hir").hir;
const HirNodeId = hir.HirNodeId;
const types = @import("types");
const set = types.set;
const tir = @import("Tir.zig");
const InstrId = tir.InstrId;

tree: *const hir.Hir,
source: []const u8,
file: common.FileId,
builder: tir.TirBuilder,
context: *common.Context,
allocator: std.mem.Allocator,



pub fn init(allocator: std.mem.Allocator, context: *common.Context, file: common.FileId, source: []const u8, tree: *const hir.Hir) @This() {
    return @This() {
        .tree = tree,
        .source = source,
        .file = file,
        .builder = .init(allocator, context, source),
        .allocator = allocator,
        .context = context,
    };
}


pub fn lower(self: *@This()) !tir.Tir {
    if (self.tree.mod_expr) |mod| {
        self.builder.mod_expr = try self.lower_single(mod);
    }
    for (self.tree.top) |node| {
        _ = try self.lower_single(node);
    }
    return try self.builder.build();
}

pub fn lower_single(self: *@This(), hirnode: HirNodeId) anyerror!InstrId {
    const kind, _ = self.tree.get(hirnode);
    const out = switch(kind) {
        .poison => try self.lower_poison(hirnode),
        .terminal => try self.lower_terminal(hirnode),
        .terminated => try self.lower_terminated(hirnode),
        .unary_expr => try self.lower_unary_expr(hirnode),
        .binary_expr => try self.lower_binary_expr(hirnode),
        .access => try self.lower_access(hirnode),
        .assignment => try self.lower_assignment(hirnode),
        .loop => try self.lower_loop(hirnode),
        .loop_control => try self.lower_loop_control(hirnode),
        //.match => try self.lower_match(hirnode),
        .block => try self.lower_block(hirnode),
        .binding => try self.lower_binding(hirnode),
        .type_binary_expr => try self.lower_type_binary_expr(hirnode),
        //.type_terminal => try self.lower_type_terminal(hirnode),
        .type_label => try self.lower_type_label(hirnode),
        .type_default => try self.lower_type_default(hirnode),
        .return_stmt => try self.lower_return_stmt(hirnode),
        .lambda => try self.lower_lambda(hirnode),
        //.fn_call => try self.lower_fn_call(hirnode),
        //.attributes => try self.lower_attributes(hirnode),
        //.import => try self.lower_import(hirnode),
        else => {
        	std.debug.print("unimplemented: {}\n", .{kind});
        	unreachable;
        },
    };
    return out;
}

pub fn lower_single_as_block(self: *@This(), hirnode: HirNodeId) !tir.BlockId {
    //This is kind of a terrible way of tracking this
    // but it will be fine for now
    const start = self.builder.instrs.items.len;
    const end = try self.lower_single(hirnode);
    const blk = tir.Block {
        .arguments = &.{},
        .instrs = .{
            .start = start,
            .end = end
        },
    };
    const blkid = try self.builder.add_block(blk, self.tree.get_span(hirnode));
    return blkid;
}

pub fn lower_poison(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .poison);
    const hir_node: *hir.Poison = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const instr = tir.Instr {
        .kind = .poison,
        .args = .{.{ .err = hir_node.error_id }, .none}
    };

    const instrid = try self.builder.add_instr(instr, self.tree.get_span(hirnode));
    return instrid;
}

pub fn lower_terminal(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .terminal);
    const hir_node: *hir.Terminal = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);

    switch (hir_node.*) {
        .literal => |lit| {
            const constant: tir.Constant = switch(lit) {
                .@"bool" => |b| .{ .@"bool" = b },
                .integer => |i| .{ .int = i },
                .float => |f| .{ .float = f },
                .symbol => |s| .{ .symbol = s },
                .string => |s| .{ .string = s },
                .discard => .discard,
            };
            const constantid = try self.builder.add_constant(constant, span); 
            const id = try self.builder.add_instr(.{
                .kind = .constant,
                .args = .{ .{ .constant = constantid }, .none},
            }, span);
            return id;
        },
        .id => |id| {
            const hir_id = self.tree.symtab.get_symbol(id).declaration.?;
            const instrid = try self.lower_single(hir_id);
            return instrid;
        },
        .compound => |c| {
            const ty = if (c.ty) |t| try self.lower_single(t) else null;
            var vals: std.ArrayList(tir.NamedValue) = .empty;

            for (c.values) |v| {
                const name = tir.NamedValue {
                    .id = v.label,
                    .value = try self.lower_single(v.value),
                };
                try vals.append(self.allocator, name);
            }
            const compound: tir.Compound = .{
                .is_array = false,
                .explicit_type = ty,
                .values = try vals.toOwnedSlice(self.allocator),
            };
            const compoundid = try self.builder.add_compound(compound, span);
            const instrid = try self.builder.add_instr(.{ .kind = .compound, .args = .{ .{ .compound = compoundid}, .none}}, span);
            return instrid;

        },
        .array => |arr| {
            var vals: std.ArrayList(tir.NamedValue) = .empty;
            for (arr.values) |v| {
                const name = tir.NamedValue {
                    .id = null,
                    .value = try self.lower_single(v),
                };
                try vals.append(self.allocator, name);
            }
            const array = tir.Compound {
                .explicit_type = null,
                .is_array = true,
                .values = try vals.toOwnedSlice(self.allocator),
            };
            const compoundid = try self.builder.add_compound(array, span);
            const instrid = try self.builder.add_instr(.{ .kind = .compound, .args = .{ .{ .compound = compoundid}, .none}}, span);
            return instrid;
        },
    }
}

pub fn lower_terminated(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .terminated);
    const hir_node: *hir.Terminated = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);
    const inner = try self.lower_single(hir_node.node);
    const discardid = try self.builder.add_instr(.{
        .kind = .discard,
        .args = .{ .{ .instr = inner }, .none},
    }, span);
    return discardid;
}

pub fn lower_unary_expr(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .unary_expr);
    const hir_node: *hir.UnaryExpr = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);

    const inner = try self.lower_single(hir_node.expr);

    switch(hir_node.ty) {
        .dereference => {
            const load = try self.builder.add_instr(.{
                .kind = .load,
                .args = .{ .{ .instr = inner }, .none},
            }, span);
            return load;
        },
        .reference => {
            const ref = try self.builder.add_instr(.{
                .kind = .ref,
                .args = .{ .{ .instr = inner }, .none},
            }, span);
            return ref;
        },
    }
    unreachable;
}


pub fn lower_binary_expr(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .binary_expr);
    const hir_node: *hir.BinaryExpr = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);

    const left = try self.lower_single(hir_node.left);
    const right = try self.lower_single(hir_node.right);

    const instrkind: tir.InstrKind = switch(hir_node.kind) {
        .add => .add,
        .sub => .sub,
        .mult => .mult,
        .div => .div,
        .mod => .rem,
        .lt => .lt,
        .gt => .gt,
        .lteq => .lteq,
        .gteq => .gteq,
        .eq => .eq,
        .neq => .neq,
        .lshift => .lshift,
        .rshift => .rshift,
        .bitor => .bitor,
        .bitand => .bitand,
        .bitxor => .bitxor,
        .logor => .logor,
        .logand => .logand,
    };

    const instr = try self.builder.add_instr(.{
        .kind = instrkind,
        .args = .{ .{ .instr = left }, .{ .instr = right }},
    }, span);
    return instr;
}

pub fn lower_access(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .access);
    const hir_node: *hir.Access = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);

    const left = try self.lower_single(hir_node.left);

    switch(hir_node.right) {
        .id => |id| {
            const instr = try self.builder.add_instr(.{
                .kind = .access,
                .args = .{ .{ .instr = left }, .{ .id = id }},
            }, span);
            return instr;
        },
        .number => |num| {
            const numid = try self.lower_single(num);
            const instr = try self.builder.add_instr(.{
                .kind = .access,
                .args = .{ .{ .instr = left }, .{ .instr = numid }},
            }, span);
            return instr;
        },
    }
}

//TODO: Validate lvalue semantics
pub fn lower_assignment(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .assignment);
    const hir_node: *hir.Assignment = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);
    const left = try self.lower_single(hir_node.left);
    const right = try self.lower_single(hir_node.right);

    const store = try self.builder.add_instr(.{ 
        .kind = .store,
        .args = .{.{ .instr = left }, .{ .instr = right }},
    }, span);

    return store;
}

pub fn lower_loop(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .loop);
    const hir_node: *hir.Loop = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);
    _ = hir_node;
    _ = span;
    unreachable;
}

pub fn lower_binding(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .binding);
    const hir_node: *hir.Binding = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    var expected_ty: ?InstrId = null;
    if (hir_node.ty) |ty_hir| {
        expected_ty = try self.lower_single(ty_hir);
    }
    
    const initialize = try self.lower_single(hir_node.initialization);
    try self.builder.add_symbol_ref(hir_node.id, initialize);
    try self.builder.symbol_table.put(hir_node.id, initialize);
    if (expected_ty) |tyid| {
        try self.builder.add_expected_type(initialize, tyid);
    }
    return initialize;
}

pub fn lower_loop_control(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .loop_control);
    const hir_node: *hir.LoopControl = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    _ = hir_node;
    unreachable;
}

pub fn lower_block(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .block);
    const hir_node: *hir.Block = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    var out: InstrId = undefined;
    for (hir_node.statements) |stmt| {
        out = try self.lower_single(stmt);
    }
    return out;
}


pub fn lower_lambda(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .lambda);
    const hir_node: *hir.Lambda = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);
    var params: std.ArrayList(InstrId) = .empty;
    for (hir_node.params) |p| {
        const ptyid = if (p.ty) |pty| 
            try self.lower_single(pty) 
        else 
            try self.builder.add_instr(.{
                .kind = .type_var,
                .args = .{ .none, .none },
            }, span);
        try params.append(self.allocator, ptyid);
    }
    const retid = if (hir_node.return_ty) |ret| 
            try self.lower_single(ret)
        else
            try self.builder.add_instr(.{
                .kind = .unit,
                .args = .{ .none, .none },
            }, span);
    const block = try self.lower_single_as_block(hir_node.block);
    const func = tir.Function {
        .params = try params.toOwnedSlice(self.allocator),
        .ret = retid,
        .block = block,
    };
    const funcid = try self.builder.add_function(func, span);

    const constant = tir.Constant {
        .function = funcid,
    };
    const constid = try self.builder.add_constant(constant, span);
    const instrid = try self.builder.add_instr(.{
        .kind = .constant,
        .args = .{ .{ .constant = constid }, .none },
    }, span);
    return instrid;
}

pub fn lower_type_binary_expr(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .type_binary_expr);
    const hir_node: *hir.TypeBinaryExpr = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);
    
    const kind: tir.InstrKind = switch(hir_node.ty) {
    	.@"union" => .@"union",
    	.product => .product,
    	.intersection => .intersection,
    	.difference => .difference,
    	.membership => .membership,
    	.subset => .subset,
    	.superset => .superset,
    	.strict_subset => .strict_subset,
    	.strict_superset => .strict_superset,
    	.equality => .set_equal,
    	.associative => .associative,
    };
    
    const left = try self.lower_single(hir_node.left);
    const right = try self.lower_single(hir_node.right);
    
    const out = try self.builder.add_instr(.{
    	.kind = kind,
    	.args = .{ .{ .instr = left }, .{ .instr = right }},
    }, span);
    return out;
}

pub fn lower_type_label(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .type_label);
    const hir_node: *hir.TypeLabel = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);
   	const expr = try self.lower_single(hir_node.expr);
   	const out = try self.builder.add_instr(.{
   		.kind = .label,
   		.args = .{ .{ .instr = expr }, .none },
   	}, span);
   	return out;
}

pub fn lower_type_default(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .type_default);
    const hir_node: *hir.TypeDefault = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);
    const left = try self.lower_single(hir_node.left);
    const right = try self.lower_single(hir_node.right);
    const out = try self.builder.add_instr(.{
    	.kind = .default,
    	.args = .{ .{ .instr = left }, .{ .instr = right } },
    }, span);
    return out;
}

pub fn lower_return_stmt(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .return_stmt);
    const hir_node: *hir.Return = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);
    const expr = try self.lower_single(hir_node.expr);
    const out = try self.builder.add_instr(.{
    	.kind = .yield,
    	.args = .{ .{ .instr = expr }, .none },
    }, span);
    return out;
}

pub fn lower_type_terminal(self: *@This(), hirnode: HirNodeId) !InstrId {
    std.debug.assert(self.tree.get(hirnode).@"0" == .type_terminal);
    const hir_node: *hir.TypeTerminal = @alignCast(@ptrCast(self.tree.get(hirnode).@"1"));
    const span = self.tree.get_span(hirnode);
    switch (hir_node.*) {
    	.literal => |v| {
    		if (v == .discard) {
    			return try self.builder.add_instr(.{
    				.kind = .discard,
    				.args = .{ .none, .none },
    			}, span);
    		}
    		const lit: tir.Constant = switch (v) {
    			.integer => |i| .{ .int = i },
    			.float => |f| .{ .float = f },
    			.@"bool" => |b| .{ .@"bool" = b },
    			.string => |s| .{ .string = s },
    			.symbol => |s| .{ .symbol = s },
    			.discard => unreachable,
    		};
    		const litid = try self.builder.add_constant(lit);
    		const instr = try self.builder.add_instr(.{
    			.kind = .constant,
    			.args = .{ .{ .constant = litid }, .none },
    		}, span);
    		return instr;
    	},
    	.ident => |id| {
    		return self.builder.symbol_table.get(id).?;
    	},
    }
}
