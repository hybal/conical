const std = @import("std");
const tir = @import("Tir.zig");
const common = @import("common");
const types = @import("types");
const Type = types.Type.Type;
const errors = @import("./errors.zig");

pub const Anal = @This();

allocator: std.mem.Allocator,
context: *common.Context,
program: *tir.Tir,
source: []const u8,
file: common.FileId,
in_comptime: bool,
analysis_info: AnalysisInfo,
function_ret: ?tir.InstrId,

pub fn init(allocator: std.mem.Allocator, context: *common.Context, file: common.FileId, source: []const u8, program: *tir.Tir) @This() {
	return Anal {
		.allocator = allocator,
		.context = context,
		.program = program,
		.source = source,
		.file = file,
		.in_comptime = false,
		.analysis_info = .init(allocator),
		.function_ret = null,
	};
}


pub const Value = union(enum) {
	value: types.set.Value,
	set: types.set.Set,
};

pub const Taint = enum {
    runtime,
    compiletime,
};

pub const State = enum {
    done,
    unanalyzed,
    in_progress,
    poisoned,
};

pub const AnalysisInfo = struct {
    types: std.AutoHashMap(tir.InstrId, Type),
    cvalues: std.AutoHashMap(tir.InstrId, Value),
    taint: std.AutoHashMap(tir.InstrId, Taint),
    analysis_state: std.AutoHashMap(tir.InstrId, State),
    
    pub fn init(allocator: std.mem.Allocator) AnalysisInfo {
    	return AnalysisInfo {
    		.types = .init(allocator),
    		.cvalues = .init(allocator),
    		.taint = .init(allocator),
    		.analysis_state = .init(allocator),
    	};
    }
};


fn get_instr_state(self: *const @This(), instrid: tir.InstrId) State {
    return self.analysis_info.analysis_state.get(instrid) orelse .unanalyzed;
}

fn is_instr_done(self: *const @This(), instrid: tir.InstrId) bool {
    const state = self.get_instr_state(instrid);
    return state == .done or state == .poisoned;
}

fn set_instr_state(self: *@This(), instrid: tir.InstrId, state: State) !void {
    try self.analysis_info.analysis_state.put(instrid, state);
}


pub fn analyze(self: *@This()) !void {
    const mod_expr = self.program.get_mod_expr();
    if (mod_expr) |mod| {
        try self.analyze_instr(mod);
    }
}

fn typeof(self: *@This(), instrid: tir.InstrId) anyerror!Type {
    if (self.analysis_info.types.get(instrid)) |ty| {
        return ty;
    }
    try self.analyze_type(instrid);
    return self.analysis_info.types.get(instrid).?;
}

fn taintof(self: *@This(), instrid: tir.InstrId) !Taint {
    if (self.analysis_info.taint.get(instrid)) |t| {
        return t;
    }
    //try self.analyze_taint(instrid);
    return self.analysis_info.taint.get(instrid).?;
}

fn valueof(self: *@This(), instrid: tir.InstrId) !Value {
    if (self.analysis_info.cvalues.get(instrid)) |v| {
        return v;
    }
    //try self.analyze_eval(instrid);
    return self.analysis_info.cvalues.get(instrid).?;
}

fn analyze_instr(self: *@This(), instrid: tir.InstrId) !void {
    if (self.is_instr_done(instrid)) return;
    try self.set_instr_state(instrid, .in_progress);
    _ = try self.typeof(instrid);
    //_ = try self.taintof(instrid);
}

fn analyze_block(self: *@This(), blockid: tir.BlockId) !void {
    const block = self.program.get_block(blockid);
    for (block.instrs.start..block.instrs.end) |i| {
        try self.analyze_instr(i);
    }
}

fn analyze_function(self: *@This(), funcid: tir.FunctionId) !void {
    const func = self.program.get_function(funcid);
    for (func.params) |p| {
        try self.analyze_instr(p);
    }
    try self.analyze_instr(func.ret);
    try self.analyze_block(func.block);
}

fn analyze_type(self: *@This(), instrid: tir.InstrId) !void {
    const kind = self.program.get_instr(instrid).kind;
    const args = self.program.get_instr(instrid).args;
    var typ: Type = undefined;
    var Bool = try types.set.Set.initScalar(.{ .@"bool" = false });
    try Bool.union_with(self.allocator, &try types.set.Set.initScalar(.{ .@"bool" = true }));
    
    switch(kind) {
        .poison => {
            try self.set_instr_state(instrid, .poisoned);
            return;
        },
        .constant => {
            const constant = self.program.get_constant(args[0].constant);
            switch(constant) {
                .function => |f| {
                    _ = f;
                    //TODO
                },
                .discard => { },
                else => {
                    const val: types.set.Value = switch(constant) {
                        .int => |i| .{ .int = i },
                        .float => |f| .{ .float = f },
                        .@"bool" => |v| .{ .@"bool" = v },
                        .symbol => |s| .{ .symbol = s },
                        else => unreachable,
                    };
                    typ.set = try types.set.Set.initScalar(val);

                }
            }
        },
        .add => {
        	typ = (try self.analyze_binary_overload(.add, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .sub => {
        	typ = (try self.analyze_binary_overload(.sub, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .mult => {
        	typ = (try self.analyze_binary_overload(.mul, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .div => {
        	typ = (try self.analyze_binary_overload(.div, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .rem => {
        	typ = (try self.analyze_binary_overload(.rem, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .lshift => {
        	typ = (try self.analyze_binary_overload(.lshift, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .rshift => {
        	typ = (try self.analyze_binary_overload(.rshift, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .bitor => {
        	typ = (try self.analyze_binary_overload(.bitor, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .bitand => {
        	typ = (try self.analyze_binary_overload(.bitand, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .bitxor => {
        	typ = (try self.analyze_binary_overload(.bitxor, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .lt => {
        	typ = (try self.analyze_binary_overload(.lt, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .gt => {
        	typ = (try self.analyze_binary_overload(.gt, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .lteq => {
        	typ = (try self.analyze_binary_overload(.lteq, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .gteq => {
        	typ = (try self.analyze_binary_overload(.gteq, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .eq => {
        	typ = (try self.analyze_binary_overload(.eq, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .neq => {
        	typ = (try self.analyze_binary_overload(.neq, args[0].instr, args[1].instr)).signature.ret.*;
        },
        .logor => {
        	const left = try self.typeof(args[0].instr);
        	if (self.type_has_overload(left, .logor)) {
        		typ = (try self.analyze_binary_overload(.logor, args[0].instr, args[1].instr)).signature.ret.*;
        	} else {
        		const right = try self.typeof(args[1].instr);
        		if (right.set.compare(&Bool) != .subset) {
        			return error.TypeError;
        		}
        		typ = .{ .set = try Bool.clone(self.allocator) };
        	}
        },
        .logand => {
        	const left = try self.typeof(args[0].instr);
        	if (self.type_has_overload(left, .logand)) {
        		typ = (try self.analyze_binary_overload(.logand, args[0].instr, args[1].instr)).signature.ret.*;
        	} else {
        		const right = try self.typeof(args[1].instr);
        		if (right.set.compare(&Bool) != .subset) {
        			return error.TypeError;
        		}
        		typ = .{ .set = try Bool.clone(self.allocator)};
        	}
        },
        .ref => {
        	const value = try self.typeof(args[0].instr);
        	var vtype = try value.set.clone(self.allocator);
        	try vtype.ref_self(self.allocator);
        	typ = .{ .set = vtype };
        },
        .access => {
        	const left = try self.typeof(args[0].instr);
        	if (args[1] == .instr) {
        		const right = self.program.get_instr(args[1].instr);
        		if (right.kind != .constant) {
        			//error: expected a constant (not actually sure how this would even show up)
        			return error.TypeError;
        		}
        		const val = self.program.get_constant(right.args[0].constant);
        		if (val != .int) {
        			//error: access must be an integer or identifier
        			return error.TypeError;
        		}
        		if (!val.int.fits(usize)) {
        			//error: tuple access must be within [0, usize]
        			return error.TypeError;
        		}
        		const index = try val.int.toInt(usize);
        		if (left.set != .product) {
        			//error: type does support tuple access, or no such label
        			return error.TypeError;
        		}
        		if (index >= left.set.product.len) {
        			//error: no such label
        			return error.TypeError;
        		}
        		typ = .{ .set = try left.set.product[0].clone(self.allocator)};
        	} else if (args[1] == .id) {
        		if (!left.set.has_label(args[1].id)) {
        			//error: no such label
        			return error.TypeError;
        		}
        		typ = .{ .set = left.set.get_label(args[1].id).?.* };
        	} else {
        		unreachable;
        	}
        },
        .discard => {
        	typ = .{ .set = .empty };
        },
        .load => {
        	const val = try self.typeof(args[0].instr);
        	typ = val;
        },
        .@"union" => {
       		const left = try self.valueof(args[0].instr);
       		const right = try self.valueof(args[1].instr);
        	var set: types.set.Set = .empty;
        	switch (left) {
        		.value =>  {
        			if (left.value == .composite) {
        				return error.TypeError;
        			}
        			try set.union_value(self.allocator, left.value);
        		},
        		.set => try set.union_with(self.allocator, &left.set),
        	}
        	switch(right) {
        		.value => {
        			if (right.value == .composite) {
        				return error.TypeError;
        			}
        			try set.union_value(self.allocator, right.value);
        		},
        		.set => try set.union_with(self.allocator, &right.set),
        	}
        	typ = .{ .set = set };
        },
        .product => {
        	const left = try self.valueof(args[0].instr);
        	const right = try self.valueof(args[1].instr);
        	var set: types.set.Set = .empty;
        	switch (left) {
        		.value => {
        			if (left.value == .composite) {
        				return error.TypeError;
        			}
        			try set.product_value(self.allocator, left.value);
        		},
        		.set => try set.product_with(self.allocator, &left.set),
        	}
        	switch(right) {
        		.value => {
        			if (right.value == .composite) {
        				return error.TypeError;
        			}
        			try set.product_value(self.allocator, right.value);
        		},
        		.set => try set.product_with(self.allocator, &right.set),
        	}
        	typ = .{ .set = set };
        },
        .intersection => {
        	const left = try self.valueof(args[0].instr);
        	const right = try self.valueof(args[1].instr);
        	var set: types.set.Set = .empty;
        	
        	switch (left) {
        		.value => {
        			if (left.value == .composite) {
        				return error.TypeError;
        			}
        			try set.intersect_with(self.allocator, &try .initScalar(left.value));
        		},
        		.set => try set.intersect_with(self.allocator, &left.set),
        	}
        	switch (right) {
        		.value => {
        			if (right.value == .composite) {
        				return error.TypeError;
        			}
        			try set.intersect_with(self.allocator, &try .initScalar(right.value));
        		},
        		.set => try set.intersect_with(self.allocator, &right.set),
        	}
        },
        .unit => {
        	typ = .{ .set = .empty };
        },
        .difference => {
	    	const left = try self.valueof(args[0].instr);
	    	const right = try self.valueof(args[1].instr);
	    	var set: types.set.Set = .empty;
	    	
	    	switch (left) {
	    		.value => {
	    			if (left.value == .composite) {
	    				return error.TypeError;
	    			}
	    			try set.difference_with(self.allocator, &try .initScalar(left.value));
	    		},
	    		.set => try set.difference_with(self.allocator, &left.set),
	    	}
	    	switch (right) {
	    		.value => {
	    			if (right.value == .composite) {
	    				return error.TypeError;
	    			}
	    			try set.difference_with(self.allocator, &try .initScalar(right.value));
	    		},
	    		.set => try set.difference_with(self.allocator, &right.set),
	    	}
        },
        .cast => {
        	const right = try self.valueof(args[1].instr);
        	switch(right) {
        		.value => {
        			if (right.value == .composite) {
        				return error.TypeError;
        			}
        			typ = .{ .set = try .initScalar(right.value)};
        		},
        		.set => {
        			typ = .{ .set = right.set };
        		},
        	}
        },
        .associative => {
	    	const left = try self.valueof(args[0].instr);
	    	const right = try self.valueof(args[1].instr);
	    	var set: types.set.Set = .empty;
	    	
	    	switch (left) {
	    		.value => {
	    			if (left.value == .composite) {
	    				return error.TypeError;
	    			}
	    			try set.associative_with(self.allocator, &try .initScalar(left.value));
	    		},
	    		.set => try set.associative_with(self.allocator, &left.set),
	    	}
	    	switch (right) {
	    		.value => {
	    			if (right.value == .composite) {
	    				return error.TypeError;
	    			}
	    			try set.associative_with(self.allocator, &try .initScalar(right.value));
	    		},
	    		.set => try set.associative_with(self.allocator, &right.set),
	    	}
        },
        else => unreachable,
	}
	try self.analysis_info.types.put(instrid, typ);
}

fn type_has_overload(self: *@This(), ty: Type, op: common.intrins.OverloadOp) bool {
	const assoc_func_id = self.context.intern_pool.getId(common.intrins.get_operator_overload(op));
	return ty.set.has_label(assoc_func_id);
}


fn analyze_binary_overload(self: *@This(), op: common.intrins.OverloadOp, leftinstr: tir.InstrId, rightinstr: tir.InstrId) !types.Closure {
    const leftset = (try self.typeof(leftinstr)).set;
    const rightset = (try self.typeof(rightinstr)).set;
    const assoc_func_id = self.context.intern_pool.getId(common.intrins.get_operator_overload(op));
    if (!leftset.has_label(assoc_func_id)) {
        return error.TypeError;
    }


    const assoc_func = leftset.get_label(assoc_func_id).?;
    //TODO: Add the case where assoc_func is a default
    if (assoc_func.* != .finite or assoc_func.finite != .closure) {
    	//Likely this should be a "operation is not defined for this type" 
    	// with a note that there is a label that matches the expected one
    	// but is not a function
    	return error.TypeError;
    }
    const closure = assoc_func.finite.closure;
    const signature = closure.signature.args;
    if (signature.len != 2) {
    	return error.TypeError;
    }
	if (leftset.compare(&signature[0].set) == .superset) {
		return error.TypeError;
	}
	if (rightset.compare(&signature[1].set) == .superset) {
		return error.TypeError;
	}
	return closure;
}
