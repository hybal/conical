const std = @import("std");
const ast = @import("parse");
const Ast = ast.Ast;
const common = @import("common");
const diag = @import("diagnostics");

const Int = common.numbers.Int;
const Float = common.numbers.Float;

pub const Poison = struct {
    error_id: diag.ErrorId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = tree;
        try w.print("<POISON: {}>", .{self.error_id});
    }
};

pub const ModExpr = struct {
    expr: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("mod ");
        try tree.format_node(self.expr, w);
        _ = try w.write(";");
    }
};

pub const Terminal = union(enum) {
    literal: Literal,
    id: SymbolId,
    compound: CompoundLiteral,
    array: ArrayLiteral,


    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        switch(self.*) {
            .literal => |lit| try lit.format(tree, w),
            .id => |sym|  try tree.print_ident(tree.tree.symtab.get_symbol(sym).id, w),
            .compound => |c| try c.format(tree, w),
            .array => |a| try a.format(tree, w),
        }
    }
};

pub const Literal = union(enum) {
    integer: Int,
    float: Float,
    string: InternId,
    @"bool": bool,
    symbol: InternId,
    discard,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        switch(self.*) {
            .integer => |int| {
                try int.format(w);
            },
            .float => |float| {
                try float.format(w);
            },
            .string => |str| {
                _ = try w.write("\"");
                try tree.print_ident(str, w);
                _ = try w.write("\"");
            },
            .@"bool" => |b| {
                try w.print("{}", .{b});
            },
            .symbol => |sym| {
                _ = try w.write(".");
                try tree.print_ident(sym, w);
            },
            .discard => _ = try w.write("_"),
        }
    }
};

pub const CompoundLiteral = struct {
    ty: ?HirNodeId,
    values: []CompoundLiteralValue,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = try w.write(".");
        if (self.ty) |ty| {
            const old_assumed_type = tree.in_assumed_type;
            tree.in_assumed_type = true;
 
            _ = try w.write("(");
            try tree.format_node(ty, w);
            _ = try w.write(") ");
            tree.in_assumed_type = old_assumed_type;
        }
        _ = try w.write("{");
        for (self.values, 0..) |f, i| {
            try f.format(tree, w);
            if (i < self.values.len -| 1) _ = try w.write(", ");
        }
        _ = try w.write("}");
    }
};

pub const ArrayLiteral = struct {
    values: []HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("[");
        for (self.values, 0..) |v, i| {
            try tree.format_node(v, w);
            if (i < self.values.len -| 1) _ = try w.write(", ");
        }
        _ = try w.write("]");
    }
};

pub const CompoundLiteralValue = struct {
    //Here null does not mean _, it actually means its absent
    //In compiler rewrite its type signature would be closer to InternId | .discard
    label: ?InternId,
    value: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        if (self.label) |label| {
            _ = try w.write(".");
            try tree.print_ident(label, w);
            _ = try w.write(" = ");
        }
        try tree.format_node(self.value, w);
    }
};

pub const Terminated = struct {
    node: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.node, w);
        _ = try w.write(";");
    }
};

pub const BinaryExpr = struct {
    kind: BinaryExprKind,
    left: HirNodeId,
    right: HirNodeId,

    pub fn format(self: @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.left, w);
        try self.kind.format(tree, w);
        try tree.format_node(self.right, w);
    }
};

/// This should only contain the operators that require type checking to resolve
pub const BinaryExprKind = enum {
    add,
    sub,
    mult,
    div,
    mod,
    lt,
    gt,
    lteq,
    gteq,
    lshift,
    rshift,
    bitor,
    bitand,
    bitxor,
    logor,
    logand,
    eq,
    neq,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const str = switch(self.*) {
            .add => "+",
            .sub => "-",
            .mult => "*",
            .div => "/",
            .mod => "%",
            .lt => "<",
            .gt => ">",
            .lteq => "<=",
            .gteq => ">=",
            .lshift => "<<",
            .rshift => ">>",
            .bitor => "|",
            .bitand => "&",
            .bitxor => "^",
            .logor => "||",
            .logand => "&&",
            .eq => "==",
            .neq => "!=",
        };
        _ = tree;
        try w.print(" {s} ", .{str});
    }
};

pub const UnaryExpr = struct {
    ty: UnaryExprType,
    expr: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        try self.ty.format(tree, w);
        try tree.format_node(self.expr, w);
    }
};

pub const UnaryExprType = enum {
    reference,
    dereference,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = tree;
        switch(self.*) {
            .reference => _ = try w.write("&"),
            .dereference => _ = try w.write("*"),
        }
    }
};

pub const AccessValue = union(enum) {
    id: InternId,
    number: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        switch(self.*) {
            .id => |id| try tree.print_ident(id, w),
            .number => |num| try tree.format_node(num, w),
        }
    }
};
pub const Access = struct {
    left: HirNodeId,
    right: AccessValue,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.left, w);
        _ = try w.write(".");
        try self.right.format(tree, w);
    }
};

pub const Assignment = struct {
    left: HirNodeId,
    right: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.left, w);
        _ = try w.write(" = ");
        try tree.format_node(self.right, w);
        _ = try w.write(";");
    }
};

pub const Loop = struct {
    block: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        try w.print("loop ", .{});
        try tree.format_node(self.block, w);
    }
};

pub const LoopControl = enum {
    @"break",
    @"continue",

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const str = switch(self.*) {
            .@"continue" => "continue",
            .@"break" => "break",
        };
        try w.print("{s}", .{str});
        _ = tree;
    }
};

pub const Match = struct {
    expr: HirNodeId,
    arms: []MatchArm,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("match ");
        try tree.format_node(self.expr, w);
        _ = try w.write(" {\n\t");

        for (self.arms, 0..) |arm, i| {
            try arm.format(tree, w);
            if (i < self.arms.len -| 1) _ = try w.write(",\n\t");
        }
        _ = try w.write("}");
    }
};

pub const MatchArm = struct {
    pattern: HirNodeId,
    captures: ?[]?InternId,
    block: HirNodeId,


    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_assumed_type = tree.in_assumed_type;
        tree.in_assumed_type = true;

        try tree.format_node(self.pattern, w);
        tree.in_assumed_type = old_assumed_type;
        try w.print(" => ", .{});
        if (self.captures) |captures| {
            if (captures.len > 0) {
                try w.print("|", .{});
                for (captures, 0..) |capture, i| {
                    try tree.print_ident(capture, w);
                    if (i < captures.len - 1) try w.print(", ", .{});
                }
                try w.print("| ", .{});
            }
        }
        try tree.format_node(self.block, w);
    }
};

pub const Attribute = struct {
    id: InternId,
    args: ?[]HirNodeId,
    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = self;
        _ = tree;
        _ = w;
    }

};

pub const Attributes = struct {
    attributes: []Attribute,
    subject: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = self;
        _ = tree;
        _ = w;
    }
};

pub const Block = struct {
    statements: []HirNodeId,
    scope: ScopeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        try w.print("{{\n", .{});
        for (self.statements) |stmt| {
            try w.print("\t", .{});
            try tree.format_node(stmt, w);
            try w.print("\n", .{});
        }
        try w.print("}}", .{});
    }
};

pub const Binding = struct {
    id: SymbolId,
    ty: ?HirNodeId,
    modifier: ?BindingModifier,
    initialization: HirNodeId,


    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("let ");
        if (self.modifier) |mod| {
            try mod.format(tree, w);
        }
        try tree.print_ident(tree.tree.symtab.get_symbol(self.id).id, w);
        if (self.ty) |ty| {
            const old_assumed_type = tree.in_assumed_type;
            tree.in_assumed_type = true;
 
            _ = try w.write(": ");
            try tree.format_node(ty, w);
            tree.in_assumed_type = old_assumed_type;
        }
        _ = try w.write(" = ");
        try tree.format_node(self.initialization, w);
        _ = try w.write(";\n");
    }
};

pub const BindingModifier = enum {
    alias,
    move,
    mut,


    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = tree;
        const str = switch(self.*) {
            .alias => "alias",
            .mut => "mut",
            .move => "move",
        };
        try w.print("{s} ", .{str});
    }
};

pub const TypeBinaryExprType = enum {
    @"union",
    product,
    intersection,
    difference,
    membership,
    subset,
    superset,
    strict_subset,
    strict_superset,
    equality,
    associative,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }
        const str = switch (self.*) {
            .@"union" => "|",
            .product => "*",
            .difference => "-",
            .intersection => "&",
            .equality => "==",
            .subset => "<=",
            .strict_subset => "<",
            .superset => ">=",
            .strict_superset => ">",
            .membership => "in",
            .associative => "with",
        };
        try w.print(" {s} ", .{str});
        tree.in_type = old_in_type;
    }
};
pub const TypeBinaryExpr = struct {
    ty: TypeBinaryExprType,
    left: HirNodeId,
    right: HirNodeId,


    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        try tree.format_node(self.left, w);
        try self.ty.format(tree, w);
        try tree.format_node(self.right, w);
        tree.in_type = old_in_type;
    }
};

pub const TypeTerminal = union(enum) {
    literal: Literal,
    ident: SymbolId,
    range: TypeRange,
    label: TypeLabel,
    func: TypeFunction,
    //Set is separated to enable the set of empty elements
    set: []HirNodeId,
    Self,
    @"type",
    @"anytype",
    @"anyint",
    @"anyfloat",

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }

        switch(self.*) {
            .literal => |lit| {
                try lit.format(tree, w);
            },
            .ident => |id| {
                try tree.print_ident(tree.tree.symtab.get_symbol(id).id, w);
            },
            .range => |range| {
                try range.format(tree, w);
            },
            .label => |label| {
                try label.format(tree, w);
            },
            .func => |func| {
                try func.format(tree, w);
            },
            .set => |s| {
                _ = try w.write(".{");
                for (s, 0..) |ss, i| {
                    try tree.format_node(ss, w);
                    if (i < s.len -| 1) _ = try w.write(", ");
                }
                _ = try w.write("}");
            },
            .Self => _ = try w.write("Self"),
            .@"type" => _ = try w.write("type"),
            .@"anytype" => _ = try w.write("anytype"),
            .anyint => _ = try w.write("anyint"),
            .anyfloat => _ = try w.write("anyfloat"),
        }

        tree.in_type = old_in_type;
    }

};

pub const TypeRange = struct {
    left: HirNodeId,
    right: HirNodeId,
    left_inclusive: bool,
    right_inclusive: bool,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }
        try tree.format_node(self.left, w);
        if (!self.left_inclusive) _ = try w.write("!");
        _ = try w.write("..");
        if (!self.right_inclusive) _ = try w.write("!");
        try tree.format_node(self.right, w);
        tree.in_type = old_in_type;
    }
};

pub const TypeLabel = struct {
    /// Should only be null if it is _
    id: ?InternId, 
    expr: HirNodeId,


    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        if (self.id) |label| {
            try tree.print_ident(label, w);
        } else {
            _ = try w.write("_");
        }
        _ = try w.write(": ");
        try tree.format_node(self.expr, w);
        tree.in_type = old_in_type;
    }
};

pub const Generic = struct {
    id: InternId,
    tyexpr: ?HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("$");
        try tree.print_ident(self.id, w);
        if (self.tyexpr) |ty| {
            _ = try w.write(": ");
            try tree.format_node(ty, w);
        }
    }
};

pub const FnTypeParam = union(enum) {
    generic: Generic,
    other: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }

        switch(self.*) {
            .generic => |gen| {
                try gen.format(tree, w);
            },
            .other => |expr| {
                try tree.format_node(expr, w);
            }
        }
        tree.in_type = old_in_type;
    }
};

pub const TypeFunction = struct {
    params: []FnTypeParam,
    ret: ?HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        _ = try w.write("fn ");
        _ = try w.write("(");
        for (self.params, 0..) |p, i| {
            try p.format(tree, w);
            if (i < self.params.len -| 1) _ = try w.write(", ");
        }
        _ = try w.write(")");
        if (self.ret) |ret| {
            try tree.format_node(ret, w);
        }
        tree.in_type = old_in_type;
    }
};

pub const TypePrefix = struct {
    kind: TypePrefixKind,
    expr: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        try self.kind.format(tree, w);
        try tree.format_node(self.expr, w);
        tree.in_type = old_in_type;
    }
};

pub const TypePrefixKind = enum {
    relevant,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        _ = self;
        _ = try w.write("rel ");
        tree.in_type = old_in_type;
    }
};

pub const TypeDefault = struct {
    left: HirNodeId,
    right: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        try tree.format_node(self.left, w);
        _ = try w.write(" := ");
        try tree.format_node(self.right, w);
        tree.in_type = old_in_type;
    }
};

pub const Return = struct {
    expr: HirNodeId,


    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("return ");
        try tree.format_node(self.expr, w);
    }
};

pub const LambdaParameter = struct {
    id: InternId,
    modifier: ?BindingModifier,
    is_generic: bool,
    ty: ?HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        if (self.modifier) |mod| {
            try mod.format(tree, w);
        }
        if (self.is_generic) {
            _ = try w.write("$");
        }

        try tree.print_ident(self.id, w);

        if (self.ty) |ty| {
            const old_assumed_type = tree.in_assumed_type;
            tree.in_assumed_type = true;
            _ = try w.write(": ");
            try tree.format_node(ty, w);
            tree.in_assumed_type = old_assumed_type;
        }
    }
};


pub const Lambda = struct {
    params: []LambdaParameter,
    return_ty: ?HirNodeId,
    block: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("\\");

        if (self.params.len == 0) {
            _ = try w.write("()");
        } else if (self.params.len == 1) {
            try self.params[0].format(tree, w);
        } else {
            _ = try w.write("(");
            for (self.params, 0..) |p, i| {
                try p.format(tree, w);
                if (i < self.params.len - 1) _ = try w.write(", ");
            }
            _ = try w.write(")");
        }

        if (self.return_ty) |ret| {
            const old_assumed_type = tree.in_assumed_type;
            tree.in_assumed_type = true;
            _ = try w.write(" ");
            try tree.format_node(ret, w);
            tree.in_assumed_type = old_assumed_type;
        }

        _ = try w.write(" => ");
        try tree.format_node(self.block, w);
    }
};

pub const FnArg = struct {
    expr: HirNodeId,
    is_generic: bool,
    param_name: ?InternId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        if (self.param_name) |id| {
            _ = try w.write(".");
            if (self.is_generic) _ = try w.write("$");
            try tree.print_ident(id, w);
            _ = try w.write(" = ");
        }
        try tree.format_node(self.expr, w);
    }
};

pub const FnCall = struct {
    left: HirNodeId,
    args: []FnArg,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.left, w);

        _ = try w.write("(");
        for (self.args, 0..) |p, i| {
            try p.format(tree, w);
            if (i < self.args.len -| 1) _ = try w.write(", ");
        }
        _ = try w.write(")");
    }
};

pub const Import = struct {
    value: HirNodeId,

    pub fn format(self: *const @This(), tree: *HirPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("import ");
        try tree.format_node(self.value, w);
    }
};


pub const HirNodeId = usize;

pub const HirKind = enum {
    poison,
    terminal,
    terminated,
    unary_expr,
    binary_expr,
    access,
    assignment,
    loop,
    loop_control,
    match,
    block,
    binding,
    type_binary_expr,
    type_terminal,
    type_label,
    type_prefix,
    type_default,
    return_stmt,
    lambda,
    fn_call,
    attributes,
    import,
};

const HirNodeType = struct {
    poison: Poison,
    terminal: Terminal,
    terminated: Terminated,
    unary_expr: UnaryExpr,
    binary_expr: BinaryExpr,
    access: Access,
    assignment: Assignment,
    loop: Loop,
    loop_control: LoopControl,
    match: Match,
    block: Block,
    binding: Binding,
    type_binary_expr: TypeBinaryExpr,
    type_terminal: TypeTerminal,
    type_label: TypeLabel,
    type_prefix: TypePrefix,
    type_default: TypeDefault,
    return_stmt: Return,
    lambda: Lambda,
    fn_call: FnCall,
    attributes: Attributes,
    import: Import,
};

fn HirNodeTypeFinal() type {
    const info = @typeInfo(HirNodeType).@"struct";
    var new_fields_types: [info.field_types.len]type = undefined;
    var new_fields_names: [info.field_names.len][]const u8 = undefined;
    inline for (info.field_types, info.field_names, 0..) |field_type, field_name, i| {
        new_fields_types[i] = []field_type;
        new_fields_names[i] = field_name;
    }
    return @Struct(
        .auto,
        null,
        &new_fields_names,
        &new_fields_types,
        &@splat(.{}),
    );
}

fn HirNodeTypeBuilder() type {
    const info = @typeInfo(HirNodeType).@"struct";
    var new_fields_types: [info.field_types.len]type = undefined;
    var new_fields_names: [info.field_names.len][]const u8 = undefined;
    inline for (info.field_types, info.field_names, 0..) |field_type, field_name, i| {
        new_fields_types[i] = std.ArrayList(field_type);
        new_fields_names[i] = field_name;
    }
    return @Struct(
        .auto,
        null,
        &new_fields_names,
        &new_fields_types,
        &@splat(.{}),
    );

}

pub const SpanId = ast.Ast.SpanId;

pub const ScopeId = usize;

pub const SymbolId = usize;

pub const InternId = common.intern.InternId;

pub const Symbol = struct {
    ///Should only be null for builtins or generated symbols
    span: ?common.Span,
    id: InternId,
    declaration: ?HirNodeId,
};

pub const Scope = struct {
    ///The scope that this one is contained in
    ///null for the top-level scope
    parent: ?ScopeId,
    ///Contains every created symbol in this scope, indexed using SymbolId
    symbols: std.ArrayList(Symbol),
    ///A quick lookup table for interned strings to symbolid, only represents the currently activated symbol.
    ///So, if there is a same-scope shadow it will return the most recent one.
    lookup: std.AutoHashMap(InternId, SymbolId),
};

pub const SymbolTable = struct {
    scopes: std.ArrayList(Scope),
    allocator: std.mem.Allocator,
    scope: ScopeId,

    pub fn init(allocator: std.mem.Allocator) @This() {
        return .{
            .scopes = .empty,
            .allocator = allocator,
            .scope = 0,
        };
    }

    pub fn add_scope(self: *@This(), descend: bool) !ScopeId {
        try self.scopes.append(self.allocator, .{
            .parent = if (self.scopes.items.len == 0) null else self.scope,
            .symbols = .empty,
            .lookup = .init(self.allocator),
        });
        const new_id = self.scopes.items.len - 1;
        if (descend) {
            self.scope = new_id;
        }
        return new_id;
    }

    pub fn into_scope(self: *@This(), scope: ScopeId) void {
        self.scope = scope;
    }

    pub fn id_of(self: *@This(), id: InternId) ?SymbolId {
        var current_scope: ?ScopeId = self.scope;
        while (current_scope) |cs| {
            if (self.scopes.items.len < cs) unreachable;
            if (self.scopes.items[cs].lookup.get(id)) |l| {
                return l;
            }
            current_scope = self.scopes.items[cs].parent;
        }
        return null;
    }

    pub fn get_symbol(self: *const @This(), id: SymbolId) Symbol {
        return self.scopes.items[self.scope].symbols.items[id];
    }

    pub fn add_symbol(self: *@This(), symbol: Symbol) !SymbolId {
        try self.scopes.items[self.scope].symbols.append(self.allocator, symbol);
        const id = self.scopes.items[self.scope].symbols.items.len - 1;
        try self.scopes.items[self.scope].lookup.put(symbol.id, id);
        return id;
    }

    pub fn get_next_symbolid(self: *@This()) SymbolId {
        return self.scopes.items[self.scope].symbols.items.len;
    }
};

pub const HirPrinter = struct {
    tree: *const Hir,
    context: *common.Context,
    source: []const u8,
    in_type: bool = false,
    in_assumed_type: bool = false,

    pub fn format(self: @This(), w: *std.Io.Writer) !void {
    	if (self.tree.mod_expr) |mod| {
    		_ = try w.write("mod ");
    		self.format_node(mod, w) catch return error.WriteFailed;
    		_ = try w.write(";\n");
    	}
        for (self.tree.top) |i| {
            self.format_node(i, w) catch return error.WriteFailed;
            _ = try w.write("\n");
        }
    }

    pub fn format_node(self: @This(), nodeid: HirNodeId, w: *std.Io.Writer) anyerror!void {
        var this = self;
        const kind, const node = self.tree.get(nodeid);
        inline for(comptime std.meta.tags(HirKind)) |tag| {
            const fl = @FieldType(HirNodeType, @tagName(tag));
            if (kind == tag) {
                try @as(*fl, @ptrCast(@alignCast(node))).format(&this, w);
            }
        }
    }

    pub fn print_ident(self: *@This(), id: ?InternId, w: *std.Io.Writer) !void {
        if (id) |i| {
            const str = self.context.intern_pool.get(i).?;
            try w.print("{s}", .{str});
        } else {
            _ = try w.write("_");
        }
    }

};

pub const HirNode = struct {
    kind: HirKind,
    span: SpanId,
    index: usize,
};

pub const Hir = struct {
    mod_expr: ?HirNodeId,
    symtab: SymbolTable,
    spans: []common.Span,
    nodes: []HirNode,
    top: []HirNodeId,
    internal_nodes: HirNodeTypeFinal(),

    pub fn get(self: *const @This(), id: HirNodeId) struct {HirKind, *anyopaque} {
        const node = self.get_node(id);
        const node_index = node.index;
        const node_kind = node.kind;
        inline for (comptime std.meta.tags(HirKind)) |tag| {
            if (node_kind == tag) {
                return .{
                    tag,
                    @constCast(&@field(self.internal_nodes, @tagName(tag))[node_index]),
                };
            }
        }
        unreachable;
    }

    pub fn get_node(self: *const @This(), id: HirNodeId) HirNode {
        return self.nodes[id];
    }

    pub fn get_span(self: *const @This(), id: HirNodeId) common.Span {
        return self.spans[self.get_node(id).span];
    }

    pub fn is_poison(self: *const @This(), id: HirNodeId) bool {
        return self.get_node(id).kind == .poison;
    }

    pub fn printer(self: *const @This(), ctx: *common.Context, source: []const u8) HirPrinter {
        return HirPrinter {
            .context = ctx,
            .source = source,
            .tree = self,
        };
    }

    pub fn deinit(self: *const @This(), allocator: std.mem.Allocator) void {
        inline for (comptime std.meta.fieldNames(HirNodeTypeFinal())) |fl| {
            allocator.free(@field(self.internal_nodes, fl));
        }
    }
};

pub const HirBuilder = struct {
    symtab: SymbolTable,
    mod_expr: ?HirNodeId,
    allocator: std.mem.Allocator,
    spans: std.ArrayList(common.Span),
    nodes: std.ArrayList(HirNode),
    internal_nodes: HirNodeTypeBuilder(),
    source: []const u8,
    context: *common.Context,
    top: ?std.ArrayList(HirNodeId),


    pub fn init(allocator: std.mem.Allocator, source: []const u8, ctx: *common.Context) @This() {
        var internal: HirNodeTypeBuilder() = undefined;
        inline for (comptime std.meta.fieldNames(HirNodeTypeBuilder())) |field| {
            @field(internal, field) = .empty;
        }
        const out = HirBuilder {
            .symtab = .init(allocator),
            .mod_expr = null,
            .allocator = allocator,
            .spans = .empty,
            .nodes = .empty,
            .source = source,
            .context = ctx,
            .internal_nodes = internal,
            .top = null,
        };
        return out;
    }

    pub fn get(self: *const @This(), id: HirNodeId) struct {HirKind, *anyopaque} {
        const node = self.get_node(id);
        const node_index = node.index;
        const node_kind = node.kind;
        inline for (comptime std.meta.tags(HirKind)) |tag| {
            if (node_kind == tag) {
                return .{
                    tag,
                    @constCast(&@field(self.internal_nodes, @tagName(tag)).items[node_index]),
                };
            }
        }
        unreachable;
    }

    pub fn build(self: *@This()) !Hir {
        var out: Hir = undefined;

        inline for (comptime std.meta.fieldNames(HirNodeTypeBuilder())) |fl| {
            @field(out.internal_nodes, fl) = try @field(self.internal_nodes, fl).toOwnedSlice(self.allocator);
        }

        if (self.top == null) {
            return error.MissingTop;
        }
        out.top = try self.top.?.toOwnedSlice(self.allocator);
        out.symtab = self.symtab;
        out.mod_expr = self.mod_expr;
        out.spans = try self.spans.toOwnedSlice(self.allocator);
        out.nodes = try self.nodes.toOwnedSlice(self.allocator);
        return out;
    }

    fn append(self: *@This(), array: anytype, data: anytype) !HirNodeId {
        try array.append(self.allocator, data);
        return array.items.len - 1;
    }

    pub fn add_node(self: *@This(), comptime kind: HirKind, span: common.Span, data: anytype) !HirNodeId {
        const id_name = @tagName(kind);
        const id = try self.append(&@field(self.internal_nodes, id_name), data);
        const spanid = try self.append(&self.spans, span);
        const out = try self.append(&self.nodes, HirNode {
            .kind = kind,
            .span = spanid,
            .index = id,
        });
        return out;
    }

    pub fn get_node(self: *const @This(), id: HirNodeId) HirNode {
        return self.nodes.items[id];
    }

    pub fn get_span(self: *const @This(), id: HirNodeId) common.Span {
        return self.spans.items[self.get_node(id).span];
    }

    pub fn is_poison(self: *const @This(), id: HirNodeId) bool {
        return self.get_node(id).kind == .poison;
    }

    pub fn set_mod_expr(self: *@This(), id: HirNodeId) void {
        self.mod_expr = id;
    }

    pub fn id_of(self: *@This(), string: []const u8) !?SymbolId {
        const intern = try self.context.intern_pool.put(string);
        const out = self.symtab.id_of(intern);
        return out;
    }

    pub fn deinit(self: *@This()) void {
        inline for (comptime std.meta.fieldNames(HirNodeTypeFinal())) |fl| {
            @field(self.internal_nodes, fl).deinit(self.allocator);
        }
    }
};

