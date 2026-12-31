const std = @import("std");
const common = @import("common");
const hir = @import("hir");
const diag = @import("diagnostics");




pub const InstrKind = enum(u8) {
    ///(errorid): represents an incorrect portion of the program
    poison,
    ///(constantid): reference to a constant in the constant array
    constant,
    ///(compoundid): reference to a compound initializer, also constructs it
    compound,
    ///(instrid): loads data from a pointer
    load,
    ///(instrid): stores data to a slot
    store,
    ///(instrid): the reference operator, unresolved
    ref,
    ///(instrid, instrid): the add _operator_, it is **not** addition. Same with the rest of the arithmetic/bitwise operators.
    add,
    ///(instrid, instrid): the subtraction operator 
    sub,
    ///(instrid, instrid): the multiplication operator 
    mult,
    ///(instrid, instrid): the division operator
    div,
    ///(instrid, instrid): the remainder/modulo operator
    rem,
    ///(instrid, instrid): the less-then operator
    lt,
    ///(instrid, instrid): the greater-then operator
    gt,
    ///(instrid, instrid): the less-then-equal operator
    lteq,
    ///(instrid, instrid): the greater-then-equal operator
    gteq,
    ///(instrid, instrid): the equality operator
    eq,
    ///(instrid, instrid): the inequality operator
    neq,
    ///(instrid, instrid): the left-shift operator
    lshift,
    ///(instrid, instrid): the right-shift operator
    rshift,
    ///(instrid, instrid): the bitwise-or operator
    bitor,
    ///(instrid, instrid): the bitwise-and operator
    bitand,
    ///(instrid, instrid): the bitwise-xor operator
    bitxor,
    ///(instrid, instrid): the logical or/disjunction between two boolean values (has a default operation)
    logor,
    ///(instrid, instrid): the logical and/conjunction between two boolean values (also has a default operation)
    logand,
    discard,
    ///(), represents the unit type, or an empty set
    unit,
    ///(instrid, instrid): the set union operation
    @"union",
    ///(instrid, instrid): the cartesian product operation
    product,
    ///(instrid, instrid): the intersection operation
    intersection,
    ///(instrid, instrid): the difference operation
    difference,
    ///(instrid, instrid): the associative operation
    associative,
    ///(instrid, instrid): set membership check
    membership,
    ///(internid, instrid): set-label operation
    label,
    ///(instrid, instrid): subset-or-equal check
    subset,
    ///(instrid, instrid): strict subset check
    strict_subset,
    ///(instrid, instrid): superset-or-equal check
    superset,
    ///(instrid, instrid): strict superset check
    strict_superset,
    ///(instrid, instrid): set equality check
    set_equal,
    ///(instrid, instrid): set default
    default,
    ///(), create a new type variable, may be removed
    type_var,
    ///(instrid, instrid): casts a value to a new type, mostly used for match expressions
    cast,
    ///(instrid, instrid | internid): field access operation, either with a identifier or a constant integer
    access,
    ///(functionid, argid): a function call, argid is a reference to an arguments array
    call,
    ///(instrid, argid): a dynamic function call
    dyncall,
    ///(instrid, instrid): 
    match,
    ///(blockid): an unconditional jump
    jump,
    ///(blockid, instrid): a conditional jump, jumps if arg2 is true
    branch,
    ///(blockid, instrid): a conditional jump, jumps if arg2 is false
    nbranch,
    ///(?instrid): yields control back to the previous block, with an optional value
    yield,

    pub fn format(self: @This(), w: *std.Io.Writer) !void {
        try w.print("{s} ", .{@tagName(self)});
    }
};

pub const InstrArg = union(enum) {
    instr: InstrId,
    arg: ArgId,
    id: common.intern.InternId,
    block: BlockId,
    constant: ConstantId,
    compound: CompoundId,
    err: diag.ErrorId,
    none,

    pub fn format(self: @This(), tir: *const Tir, context: *common.Context, w: *std.Io.Writer) !void {
        switch (self) {
            .instr => |i| try w.print("instr@{}", .{i}),
            .arg => |argid| try w.print("arg@{}", .{argid}),
            .id => |id| try w.print("{s}", .{context.intern_pool.get(id).?}),
            .block => |id| try w.print("block@{}", .{id}),
            .constant => |c| try tir.get_constant(c).format(tir, context, w),
            .compound => |comp| try tir.get_compound(comp).format(tir, context, w),
            .err => |id| try w.print("error@{}", .{id}),
            .none => {},
        }
    }
};

pub const Instr = struct {
    kind: InstrKind,
    args: [2]InstrArg,

    pub fn format(self: @This(), tir: *const Tir, context: *common.Context, w: *std.Io.Writer) error{WriteFailed}!void {
        try self.kind.format(w);
        try self.args[0].format(tir, context, w);
        _ = try w.write(", ");
        try self.args[1].format(tir, context, w);
    }
};

pub const InstrId = usize;

pub const InstrSpan = struct {
    start: InstrId,
    end: InstrId,
};

pub const Block = struct {
    instrs: InstrSpan,
    arguments: []BlockArg,

    pub fn format(self: @This(), tir: *const Tir, context: *common.Context, w: *std.Io.Writer) !void {
        if (self.arguments.len != 0) unreachable;
        for (self.instrs.start..self.instrs.end) |i| {
            try w.print("{}: ", .{i});
            try tir.get_instr(i).format(tir, context, w);
            _ = try w.write("\n");
        }
        _ = try w.write("\n");
    }
};

pub const BlockId = usize;
pub const ArgId = usize;
pub const ConstantId = usize;
pub const CompoundId = usize;

pub const BlockArg = struct {
    name: common.intern.InternId,
};

pub const NamedValue = struct {
    id: ?common.intern.InternId,
    value: InstrId,

    pub fn format(self: @This(), tir: *const Tir, context: *common.Context, w: *std.Io.Writer) !void {
        if (self.id) |id| {
            try w.print(".{s} = ", .{context.intern_pool.get(id).?});
        }
        try tir.get_instr(self.value).format(tir, context, w);
    }
};
pub const ArgList = struct {
    args: []NamedValue,

    pub fn format(self: @This(), tir: *const Tir, context: *common.Context, w: *std.Io.Writer) !void {
        for (self.args, 0..) |arg, i| {
            try arg.format(tir, context, w);
            if (i < self.args.len -% 1) {
                _ = try w.write(", ");
            } 
        }
    }
};

pub const Constant = union(enum) {
    int: common.numbers.Int,
    float: common.numbers.Float,
    @"bool": bool,
    symbol: common.intern.InternId,
    function: FunctionId,
    string: common.intern.InternId, //Will probably be removed
    discard,

    pub fn format(self: @This(), _: *const Tir, context: *common.Context, w: *std.Io.Writer) !void {
        switch(self) {
            .int => |int| try int.format(w),
            .float => |float| try float.format(w),
            .@"bool" => |b| try w.print("{}", .{b}),
            .symbol => |id| try w.print(".{s}", .{context.intern_pool.get(id).?}),
            .function => |id| try w.print("func@{}", .{id}),
            .string => |str| try w.print("\"{s}\"", .{context.intern_pool.get(str).?}),
            .discard => _ = try w.write("_"), 
        }
    }
};

pub const Compound = struct {
    values: []NamedValue,
    is_array: bool,
    explicit_type: ?InstrId,

    pub fn format(self: @This(), tir: *const Tir, context: *common.Context, w: *std.Io.Writer) !void {
        _ = try w.write(".");
        if (self.explicit_type) |ty| {
            _ = try w.write("(");
            try tir.get_instr(ty).format(tir, context, w);
        }

        if (self.is_array) {_ = try w.write("[");} else {_ = try w.write("{");}
        for (self.values, 0..) |v, i| {
            try v.format(tir, context, w);
            if (i < self.values.len -% 1) _ = try w.write(", ");
        }
        if (self.is_array) {_ = try w.write("]");} else {_ = try w.write("}");}
    }

};

pub const Function = struct {
    params: []InstrId,
    ret: InstrId,
    block: BlockId,

    pub fn format(self: @This(), tir: *const Tir, context: *common.Context, w: *std.Io.Writer) !void {
        _ = try w.write("\\(");
        for (self.params, 0..) |p, i| {
            try w.print("instr@{}, ", .{p});
            if (i < self.params.len -% 1) _ = try w.write(", ");
        }
        _ = try w.write(") ");
        try w.print("instr@{} =>", .{self.ret});
        try tir.get_block(self.block).format(tir, context, w);
    }

};

pub const FunctionId = usize;


pub const Tir = struct {
    instrs: []Instr,
    args: []ArgList,
    constants: []Constant,
    compounds: []Compound,
    blocks: []Block,
    functions: []Function,
    mod_expr: ?InstrId,
    span_table: std.AutoHashMap(InstrId, common.Span),
    expected_type_table: std.AutoHashMap(InstrId, InstrId),
    symbol_table: std.AutoHashMap(hir.hir.SymbolId, InstrId),


    pub fn get_instr(self: *const @This(), instrid: InstrId) Instr {
        return self.instrs[instrid];
    }

    pub fn get_constant(self: *const @This(), id: ConstantId) Constant {
        return self.constants[id];
    }

    pub fn get_compound(self: *const @This(), id: CompoundId) Compound {
        return self.compounds[id];
    }

    pub fn get_args(self: *const @This(), id: ArgId) ArgList {
        return self.args[id];
    }

    pub fn get_block(self: *const @This(), id: BlockId) Block {
        return self.blocks[id];
    }

    pub fn get_function(self: *const @This(), id: FunctionId) Function {
        return self.functions[id];
    }

    pub fn get_mod_expr(self: *const @This()) ?InstrId {
        return self.mod_expr;
    }

    pub fn get_instr_span(self: *const @This(), id: Instr) common.Span {
        return self.span_table.get(id).?;
    }

    pub fn printer(self: *const @This(), context: *common.Context) TirPrinter {
        return .init(self, context);
    }

    pub fn format(self: @This(), context: *common.Context, w: *std.Io.Writer) !void {
        if (self.mod_expr) |mod| {
            try w.print("mod instr@{}\n", .{mod});
            try w.print("{}: ", .{mod});
            try self.get_instr(mod).format(&self, context, w);
        }
        for (self.functions) |func| {
            try func.format(&self, context, w);
            _ = try w.write("\n");
        }
    }
};

pub const TirPrinter = struct {
    tir: *const Tir,
    context: *common.Context,
    pub fn init(tir: *const Tir, context: *common.Context) @This() {
        return .{
            .tir = tir,
            .context = context,
        };
    }
    pub fn format(self: @This(), w: *std.Io.Writer) !void {
        try self.tir.format(self.context, w);
    }
};

pub const TirBuilder = struct {
    allocator: std.mem.Allocator,
    context: *common.Context,
    source: []const u8,
    instrs: std.ArrayList(Instr),
    args: std.ArrayList(ArgList),
    constants: std.ArrayList(Constant),
    compounds: std.ArrayList(Compound),
    blocks: std.ArrayList(Block),
    functions: std.ArrayList(Function),
    mod_expr: ?InstrId,
    span_table: std.AutoHashMap(InstrId, common.Span),
    symbol_table: std.AutoHashMap(hir.hir.SymbolId, InstrId),
    expected_type_table: std.AutoHashMap(InstrId, InstrId),

    pub fn init(allocator: std.mem.Allocator, context: *common.Context, source: []const u8) @This() {
        return .{
            .allocator = allocator,
            .context = context,
            .source = source,
            .instrs = .empty,
            .args = .empty,
            .constants = .empty,
            .compounds = .empty,
            .blocks = .empty,
            .functions = .empty,
            .mod_expr = null,
            .span_table = .init(allocator),
            .symbol_table = .init(allocator),
            .expected_type_table = .init(allocator),
        };
    }


    pub fn add_instr(self: *@This(), instr: Instr, span: common.Span) !InstrId {
        const id = self.instrs.items.len;
        try self.instrs.append(self.allocator, instr);
        try self.span_table.put(id, span);
        return id;
    }

    pub fn add_arglist(self: *@This(), arglist: ArgList, span: common.Span) !ArgId {
        const id = self.args.items.len;
        try self.args.append(self.allocator, arglist);
        try self.span_table.put(id, span);
        return id;
    }

    pub fn add_constant(self: *@This(), constant: Constant, span: common.Span) !ConstantId {
        const id = self.constants.items.len;
        try self.constants.append(self.allocator, constant);
        try self.span_table.put(id, span);
        return id;
    }

    pub fn add_compound(self: *@This(), compound: Compound, span: common.Span) !CompoundId {
        const id = self.compounds.items.len;
        try self.compounds.append(self.allocator, compound);
        try self.span_table.put(id, span);
        return id;
    }

    pub fn add_block(self: *@This(), block: Block, span: common.Span) !BlockId {
        const id = self.blocks.items.len;
        try self.blocks.append(self.allocator, block);
        try self.span_table.put(id, span);
        return id;
    }

    pub fn add_function(self: *@This(), func: Function, span: common.Span) !FunctionId {
        const id = self.functions.items.len;
        try self.functions.append(self.allocator, func);
        try self.span_table.put(id, span);
        return id;
    }

    pub fn add_symbol_ref(self: *@This(), symbol: hir.hir.SymbolId, instrid: InstrId) !void {
        try self.symbol_table.put(symbol, instrid);
    }

    pub fn add_expected_type(self: *@This(), instrid: InstrId, ty: InstrId) !void {
        try self.expected_type_table.put(instrid, ty);
    }

    pub fn build(self: *@This()) !Tir {
        const out = Tir {
            .args = try self.args.toOwnedSlice(self.allocator),
            .blocks = try self.blocks.toOwnedSlice(self.allocator),
            .compounds = try self.compounds.toOwnedSlice(self.allocator),
            .constants = try self.constants.toOwnedSlice(self.allocator),
            .functions = try self.functions.toOwnedSlice(self.allocator),
            .instrs = try self.instrs.toOwnedSlice(self.allocator),
            .mod_expr = self.mod_expr,
            .span_table = self.span_table,
            .expected_type_table = self.expected_type_table,
            .symbol_table = self.symbol_table,
        };

        return out;
    }

};
