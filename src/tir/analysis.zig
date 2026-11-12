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
type_table: std.AutoHashMap(tir.InstrId, Type),

pub const Value = union(enum) {
    int: common.numbers.Int,
    float: common.numbers.Float,
    array: []Value,
    data: []u8,
    @"type": types.Type,
    function: tir.FunctionId,
    compound: tir.Compound,
};

fn typeof(self: *@This(), instrid: tir.InstrId) Type {
    return self.type_table.get(instrid).?;
}


fn eval(self: *@This(), instrid: tir.InstrId) !Value {
    const instr_kind: tir.InstrKind = self.program.get_instr(instrid).kind;
    const instr_args = self.program.get_instr(instrid).args;
    switch(instr_kind) {
        .add => {
            const left_ty = self.typeof(instr_args[0].?.instr);
            const right_ty = self.typeof(instr_args[1].?.instr);
            const override_name = self.context.intern_pool.getId(common.intrins.get_operator_overload(.add));
            if (!left_ty.set.has_label(override_name) and !right_ty.set.has_label(override_name)) {
                return error.TypeError;
            }

        },
    }
}
