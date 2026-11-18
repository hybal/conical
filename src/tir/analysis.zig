const std = @import("std");
const tir = @import("Tir.zig");
const common = @import("common");
const types = @import("types");
const Type = types.Type.Type;
const errors = @import("./errors.zig");

allocator: std.mem.Allocator,
context: *common.Context,
program: *tir.Tir,
source: []const u8,
file: common.FileId,
in_comptime: bool,
analysis_stack: std.ArrayList(tir.InstrId),
analysis_info: AnalysisInfo,


pub const Value = union(enum) {
    int: common.numbers.Int,
    float: common.numbers.Float,
    array: []Value,
    data: []u8,
    @"type": types.Type,
    function: tir.FunctionId,
    compound: tir.Compound,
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


fn push_instr(self: *@This(), instrid: tir.InstrId) !void {
    try self.analysis_stack.append(self.allocator, instrid);
}

fn pop_instr(self: *@This()) ?tir.InstrId {
    return self.analysis_stack.pop();
}

pub fn analyze(self: *@This()) !void {
    const mod_expr = self.program.get_mod_expr();
    if (mod_expr) |mod| {
        try analyze_instr(mod);
    }
}

fn typeof(self: *@This(), instrid: tir.InstrId) !Type {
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
    try self.analyze_taint(instrid);
    return self.analysis_info.taint.get(instrid).?;
}

fn eval(self: *@This(), instrid: tir.InstrId) !Value {
    if (self.analysis_info.cvalues.get(instrid)) |v| {
        return v;
    }
    try self.analyze_eval(instrid);
    return self.analysis_info.cvalues.get(instrid).?;
}

fn analyze_instr(self: *@This(), instrid: tir.InstrId) !void {
    if (self.is_instr_done(instrid)) return;
    try self.set_instr_state(instrid, .in_progress);
    _ = try self.typeof(instrid);
    _ = try self.taintof(instrid);
}

fn analyze_function(self: *@This(), funcid: tir.FunctionId) !void {
}

fn analyze_type(self: *@This(), instrid: tir.InstrId) !void {
    const kind = self.program.get_instr(instrid).kind;
    const args = self.program.get_instr(instrid).args;
    var typ = Type.init();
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
                    const val: Value = switch(constant) {
                        .int => |i| .{ .int = i },
                        .float => |f| .{ .float = f },
                        .@"bool" => |v| .{ .@"bool" = v },
                        .symbol => |s| .{ .symbol = s },
                        else => unreachable,
                    };
                    typ.set = types.set.Set.initScalar(val);

                }
            }
        },
        .add => {
            const left = try self.typeof(args[0].instr);
            const right = try self.typeof(args[1].instr);

            if (left.set.compare(&right.set) == .superset) {
                return error.TypeError;
            }

            const assoc_func_id = self.context.intern_pool.getId(common.intrins.get_operator_overload(.add));
            if (!left.set.has_label(assoc_func_id)) {
                return error.TypeError;
            }

            const assoc_func = left.set.get_label(assoc_func_id) orelse unreachable;
        },
    }
}
