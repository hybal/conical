const std = @import("std");
const common = @import("common");
const Token = @import("lex").Token;
const ErrorId = @import("diagnostics").ErrorId;


/// Represents a binary expression of the form: left op right
pub const BinaryExpr = struct {
    op: Token, //the operation
    left: AstNodeId, //left hand side of the operation
    right: AstNodeId, //right hand side of the operation

    pub fn format(self: @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.left, w);
        try w.print(" {s} ", .{ self.op.to_string(tree.source) });
        try tree.format_node(self.right, w);
    }
};

/// Represents a unary expression of the form: op expr
pub const UnaryExpr = struct {
    op: Token, //the operation
    expr: AstNodeId, //the operation its applied to
    
    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = try w.write(self.op.to_string(tree.source));
        try tree.format_node(self.expr, w);
    }
};

/// Represents a field or method access, has the form: expr.(ident | integer)
pub const AccessOperator = struct {
    left: AstNodeId,
    right: Token,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.left, w);
        try w.print(".{s}", .{self.right.to_string(tree.source)});
    }

};

pub const SliceOp = struct {
    expr: AstNodeId,
    left: AstNodeId,
    right: ?AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.expr, w);
        _ = try w.write("[");
        try tree.format_node(self.left, w);
        _ = try w.write("..");
        if (self.right) |right| {
            try tree.format_node(right, w);
        }
        _ = try w.write("]");
    }

};

pub const IndexOp = struct {
    expr: AstNodeId,
    index: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.expr, w);
        _ = try w.write("[");
        try tree.format_node(self.index, w);
        _ = try w.write("]");
    }
};

pub const ArrayLiteral = struct {
    values: []AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("[");
        for (self.values, 0..) |v, i| {
            try tree.format_node(v, w);
            if (i < self.values.len -| 1) _ = try w.write(", ");
        }
        _ = try w.write("]");
    }
};

pub const Unwrap = struct {
    expr: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.expr, w);
        _ = try w.write("?");
    }
};

/// Represents an assignment operaton including compound assignment operations like += or *=
pub const Assignment = struct {
    op: Token,
    lvalue: AstNodeId,
    expr: AstNodeId,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.lvalue, w);
        _ = try w.write(self.op.to_string(tree.source));
        try tree.format_node(self.expr, w);
        _ = try w.write(";");
    }
};

pub const Ident = union(enum) {
    span: common.Either(common.Span, ErrorId),
    discard
};

pub const BindingId = struct {
    id: Ident,
    modifier: ?BindingModifier,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        if (self.modifier) |mod| {
            try mod.format(tree, w);
        }
        try tree.print_ident(self.id, w);
    }
};

pub const TypeBinaryOp = enum {
    Union,
    Product,
    Difference,
    Intersection,
    Equality,
    Subset,
    StrictSubset,
    SuperSet,
    StrictSuperSet,
    Membership,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }
        const str = switch (self.*) {
            .Union => "|",
            .Product => "*",
            .Difference => "-",
            .Intersection => "&",
            .Equality => "==",
            .Subset => "<=",
            .StrictSubset => "<",
            .SuperSet => ">=",
            .StrictSuperSet => ">",
            .Membership => "in",
        };
        try w.print(" {s} ", .{str});
        tree.in_type = old_in_type;
    }

};

pub const TypeModifierOp = union(enum) {
    Reference,
    ReferenceMut,
    Slice,
    Array: AstNodeId,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }

        switch (self.*) {
            .Reference => _ = try w.write("&"),
            .ReferenceMut => _ = try w.write("&mut "),
            .Slice => _ = try w.write("[]"),
            .Array => |v| {
                _ = try w.write("[");
                try tree.format_node(v, w);
                _ = try w.write("]");
            }
        }
        tree.in_type = old_in_type;
    }
};

pub const TypeModifier = struct {
    mods: []TypeModifierOp,
    expr: AstNodeId,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        for (self.mods) |mod| {
            try mod.format(tree, w);
        }
        try tree.format_node(self.expr, w);
        tree.in_type = old_in_type;
    }
};

/// In the future this can contain linear/affine/distinct prefix types
pub const TypePrefixKind = enum {
    relevant,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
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

pub const TypePrefix = struct {
    kind: TypePrefixKind,
    expr: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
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

pub const TypeMetadata = struct {
    left: AstNodeId,
    right: AstNodeId,
    op: TypeMetadataOp,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        try tree.format_node(self.left, w);
        try self.op.format(tree, w);
        try tree.format_node(self.right, w);
        tree.in_type = old_in_type;
    }

};

pub const TypeMetadataOp = enum {
    associative,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        _ = self;
        _ = try w.write(" with ");
        tree.in_type = old_in_type;
    }
};

pub const TypeBinaryExpr = struct {
    left: AstNodeId,
    right: AstNodeId,
    op: TypeBinaryOp,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        try tree.format_node(self.left, w);
        try self.op.format(tree, w);
        try tree.format_node(self.right, w);
        tree.in_type = old_in_type;
    }
};

pub const TypeRange = struct {
    start: AstNodeId,
    start_inclusive: bool,
    end: AstNodeId,
    end_inclusive: bool,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        try tree.format_node(self.start, w);
        if (!self.start_inclusive) _ = try w.write("!");
        _ = try w.write("..");
        if (!self.end_inclusive) _ = try w.write("!");
        try tree.format_node(self.end, w);
        tree.in_type = old_in_type;
    }
};

pub const TypeLabel = struct {
    label: Ident,
    expr: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        try tree.print_ident(self.label, w);
        _ = try w.write(": ");
        try tree.format_node(self.expr, w);
        tree.in_type = old_in_type;
    }
};

pub const TypeDefault = struct {
    left: AstNodeId,
    right: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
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

pub const TypeStruct = struct {
    field_labels: []Ident,
    field_exprs: []AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        _ = try w.write("struct {\n\t");
        for (self.field_labels, self.field_exprs, 0..) |l, e, i| {
            _ = try w.write("\t");
            try tree.print_ident(l, w);
            _ = try w.write(": ");
            try tree.format_node(e, w);
            if (i < self.field_exprs.len -| 1) _ = try w.write(", ");
        }
        _ = try w.write("\n}");
        tree.in_type = old_in_type;
    }
};

pub const TypeEnum = struct {
    variants: []AstNodeId,
    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        _ = try w.write("enum {\n");
        for (self.variants, 0..) |v, i| {
            _ = try w.write("\t");
            try tree.format_node(v, w);
            if (i < self.variants.len -| 1) _ = try w.write(",\n");

        }
        _ = try w.write("\n}");
        tree.in_type = old_in_type;
    }

};

pub const TypeSet = struct {
    values: []AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        _ = try w.write(".{");
        for (self.values, 0..) |v, i| {
            try tree.format_node(v, w);
            if (i < self.values.len -| 1) _ = try w.write(", ");

        }
        _ = try w.write("}");
        tree.in_type = old_in_type;
    }

};

pub const TypeImpl = struct {
    declarations: []AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        _ = try w.write("impl {\n\t");
        for (self.declarations) |d| {
            _ = try w.write("\t");
            try tree.format_node(d, w);
        }
        _ = try w.write("\n}");
        tree.in_type = old_in_type;
    }
};

pub const TypeLiteral = union(enum) {
    value: Token,
    symbol: Ident,
    self,
    anyint,
    @"anytype",
    anyfloat,
    @"type",
    discard,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_in_type = tree.in_type;
        if (!tree.in_type and !tree.in_assumed_type) {
            _ = try w.write("type ");
            tree.in_type = true;
        }


        switch(self.*) {
            .value => |tok| {
                try w.print("{s}", .{tok.to_string(tree.source)});
            },
            .symbol => |id| {
                _ = try w.write(".");
                try tree.print_ident(id, w);
            },
            .self => _ = try w.write("Self"),
            .anyint => _ = try w.write("anyint"),
            .anyfloat => _ = try w.write("anyfloat"),
            .@"anytype" => _ = try w.write("anytype"),
            .@"type" => _ = try w.write("type"),
            .discard => _ = try w.write("_"),
        }
        tree.in_type = old_in_type;
    }
};

pub const Generic = struct {
    id: Ident,
    expr: ?AstNodeId,
};

pub const TypeFnParam = union(enum) {
    @"type": AstNodeId,
    generic: Generic,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        switch(self.*) {
            .@"type" => |v| try tree.format_node(v, w),
            .generic => |g| {
                _ = try w.write("$");
                try tree.print_ident(g.id, w);
                if (g.expr) |expr| {
                    _ = try w.write(": ");
                    try tree.format_node(expr, w);
                }
            },
        }
    }
};
pub const TypeFunction = struct {
    params: []TypeFnParam,
    ret_ty: ?AstNodeId,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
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
        if (self.ret_ty) |ret| {
            try tree.format_node(ret, w);
        }
        tree.in_type = old_in_type;
    }
};

pub const TerminalType = union(enum) {
    value: Token,
    symbol: Ident,
    discard,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        switch(self.*) {
            .value => |tok| {
                try w.print("{s}", .{tok.to_string(tree.source)});
            },
            .symbol => |id| {
                _ = try w.write(".");
                try tree.print_ident(id, w);
            },
            .discard => _ = try w.write("_"),
        }
    }
};

pub const Terminal = struct {
    termtype: TerminalType,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try self.termtype.format(tree, w);
    }
};

pub const InitializerField = struct {
    id: ?Ident,
    value: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        if (self.id) |id| {
            _ = try w.write(".");
            try tree.print_ident(id, w);
            _ = try w.write(" = ");
        }
        try tree.format_node(self.value, w);
    }
};
pub const Initializer = struct {
    ty: ?AstNodeId,
    fields: []InitializerField,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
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
        for (self.fields, 0..) |f, i| {
            try f.format(tree, w);
            if (i < self.fields.len -| 1) _ = try w.write(", ");
        }
        _ = try w.write("}");
    }
};

//a variable decleration ast node
pub const VarDecl = struct {
    id: BindingId,
    ty: ?AstNodeId,
    initialize: AstNodeId,
    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("let ");
        try self.id.format(tree, w);
        if (self.ty) |ty| {
            const old_assumed_type = tree.in_assumed_type;
            tree.in_assumed_type = true;
 
            _ = try w.write(": ");
            try tree.format_node(ty, w);
            tree.in_assumed_type = old_assumed_type;
        }
        _ = try w.write(" = ");
        try tree.format_node(self.initialize, w);
        _ = try w.write(";\n");
    }
};

pub const BindingModifierKind = enum {
    alias,
    mut,
    move,
};

pub const BindingModifier = struct {
    span: common.Span,
    kind: BindingModifierKind,
    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = tree;
        const str = switch(self.kind) {
            .alias => "alias",
            .mut => "mut",
            .move => "move",
        };
        try w.print("{s} ", .{str});
    }
};

pub const FnParam = struct {
    id: BindingId,
    ty: ?AstNodeId,
    is_generic: bool,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        if (self.is_generic) _ = try w.write("$");
        try self.id.format(tree, w);
        if (self.ty) |ty| {
            const old_assumed_type = tree.in_assumed_type;
            tree.in_assumed_type = true;
 
            _ = try w.write(": ");
            try tree.format_node(ty, w);
            tree.in_assumed_type = old_assumed_type;
        }
    }
};

pub const FnDecl = struct {
    ident: Ident,
    params: []FnParam,
    return_ty: ?AstNodeId,
    body: ?AstNodeId,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("fn ");
        try tree.print_ident(self.ident, w);
        _ = try w.write("(");
        for (self.params, 0..) |p, i| {
            try p.format(tree, w);
            if (i < self.params.len -| 1) _ = try w.write(", ");
        }
        _ = try w.write(")");

        if (self.return_ty) |ret| {
            _ = try w.write(" ");
            const old_assumed_type = tree.in_assumed_type;
            tree.in_assumed_type = true;
 
            try tree.format_node(ret, w);
            tree.in_assumed_type = old_assumed_type;
        }
        if (self.body) |body| {
            _ = try w.write(" => ");
            try tree.format_node(body, w);
            _ = try w.write("\n");
        } else {
            _ = try w.write(";\n");
        }
    }
};


pub const ModStmt = struct {
    expression: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("mod ");
        try tree.format_node(self.expression, w);
        _ = try w.write(";");
    }
};

pub const Import = struct {
    expr: AstNodeId,


    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("import ");
        try tree.format_node(self.expr, w);
    }
};

pub const ReturnStmt = struct {
    expr: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("return ");
        try tree.format_node(self.expr, w);
    }
};

pub const Terminated = struct {
    expr: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.expr, w);
        _ = try w.write(";");
    }
};

pub const FnArg = struct {
    id: ?Ident,
    val: AstNodeId,
    is_generic: bool,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        if (self.id) |id| {
            _ = try w.write(".");
            if (self.is_generic) _ = try w.write("$");
            try tree.print_ident(id, w);
            _ = try w.write(" = ");
        }
        try tree.format_node(self.val, w);
    }
};
pub const FnCall = struct {
    left: AstNodeId,
    params: []FnArg,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try tree.format_node(self.left, w);

        _ = try w.write("(");
        for (self.params, 0..) |p, i| {
            try p.format(tree, w);
            if (i < self.params.len -| 1) _ = try w.write(", ");
        }
        _ = try w.write(")");
    }
};

pub const LambdaParam = struct {
    mod: ?BindingModifier,
    ident: Ident,
    ty: ?AstNodeId,
    is_generic: bool,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        if (self.mod) |mod| {
            try mod.format(tree, w);
        }
        if (self.is_generic) {
            _ = try w.write("$");
        }

        try tree.print_ident(self.ident, w);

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
    params: []LambdaParam,
    ret_ty: ?AstNodeId,
    expr: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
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

        if (self.ret_ty) |ret| {
            const old_assumed_type = tree.in_assumed_type;
            tree.in_assumed_type = true;
 
            try tree.format_node(ret, w);
            tree.in_assumed_type = old_assumed_type;
        }

        _ = try w.write(" => ");
        try tree.format_node(self.expr, w);
    }
};

pub const Attribute = struct {
    id: Ident,
    args: []AstNodeId,
    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = try w.write("@");
        try tree.print_ident(self.id, w);
        _ = try w.write("(");
        for (self.args, 0..) |arg, i| {
            try tree.format_node(arg, w);
            if (i < self.args.len -% 1) _ = try w.write(", ");
        }
        _ = try w.write(")");
    }
};

pub const AttributeList = struct {
    attributes: []Attribute,
    value: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        for (self.attributes) |att| {
            try att.format(tree, w);
        }
        _ = try w.write(" ");
        try tree.format_node(self.value, w);
    }
};

pub const Match = struct {
    arms: []MatchArm,
    expr: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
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
    pattern: AstNodeId,
    captures: ?[]Ident,
    block: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const old_assumed_type = tree.in_assumed_type;
        tree.in_assumed_type = true;

        try tree.format_node(self.pattern, w);
        tree.in_assumed_type = old_assumed_type;
        try w.print(" => ", .{});
        if (self.captures) |captures| {
            try w.print("|", .{});
            for (captures, 0..) |capture, i| {
                try tree.print_ident(capture, w);
                if (i < captures.len - 1) try w.print(", ", .{});
            }
            try w.print("| ", .{});
        }
        try tree.format_node(self.block, w);
    }
};

pub const LoopControlType = enum {
    @"continue",
    @"break",
};

pub const LoopControl = struct {
    control: LoopControlType,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        const str = switch(self.control) {
            .@"continue" => "continue",
            .@"break" => "break",
        };
        try w.print("{s}", .{str});
        _ = tree;
    }

};

pub const Loop = struct {
    block: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try w.print("loop ", .{});
        try tree.format_node(self.block, w);
    }
};

pub const ForLoop = struct {
    ident: Ident,
    block: AstNodeId,
    expr: AstNodeId,
    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try w.print("for ", .{});
        try w.print("{s}", .{self.ident.span.a.get_string(tree.source)});

    }
};

pub const WhileLoop = struct {
    condition: AstNodeId,
    block: AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try w.print("while ", .{});
        try tree.format_node(self.condition, w);
        try w.print(" ", .{});
        try tree.format_node(self.block, w);
    }
};

pub const Block = struct {
    exprs: []AstNodeId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        try w.print("{{\n", .{});
        for (self.exprs) |expr| {
            try w.print("\t", .{});
            try tree.format_node(expr, w);
            try w.print("\n", .{});
        }
        try w.print("}}\n", .{});
    }

};

pub const Poison = struct {
    error_id: ErrorId,

    pub fn format(self: *const @This(), tree: *AstPrinter, w: *std.Io.Writer) !void {
        _ = tree;
        try w.print("<POISON: {}>", .{self.error_id});
    }
};

pub const Program = struct {
    items: []AstNodeId,
};

pub const SpanId = usize;
pub const AstNodeId = usize;

pub const AstNode = struct {
    kind: AstKind,
    span: SpanId,
    index: usize,
};

pub const AstKind = enum {
    poison,
    mod_stmt,
    binary_expr,
    unary_expr,
    terminal,
    type_binary_expr,
    type_metadata,
    type_literal,
    type_modifier,
    type_prefix,
    type_label,
    type_default,
    type_enum,
    type_set,
    type_struct,
    type_impl,
    type_range,
    type_function,
    assignment,
    match,
    while_loop,
    for_loop,
    loop,
    loop_control,
    block,
    var_decl,
    fn_decl,
    fn_call,
    lambda,
    return_stmt,
    terminated,
    initializer,
    array_literal,
    access_operator,
    index,
    unwrap,
    slice,
    import,
    attribute_list,
};

pub const Ast = struct {
    program: Program,
    node: []const AstNode,
    poison: []const Poison,
    span: []const common.Span,
    mod_stmt: []const ModStmt,
    binary_expr: []const BinaryExpr,
    unary_expr: []const UnaryExpr,
    terminal: []const Terminal,
    type_binary_expr: []const TypeBinaryExpr,
    type_metadata: []const TypeMetadata,
    type_literal: []const TypeLiteral,
    type_modifier: []const TypeModifier,
    type_prefix: []const TypePrefix,
    type_label: []const TypeLabel,
    type_default: []const TypeDefault,
    type_enum: []const TypeEnum,
    type_set: []const TypeSet,
    type_struct: []const TypeStruct,
    type_impl: []const TypeImpl,
    type_range: []const TypeRange,
    type_function: []const TypeFunction,
    assignment: []const Assignment,
    match: []const Match,
    while_loop: []const WhileLoop,
    for_loop: []const ForLoop,
    loop: []const Loop,
    loop_control: []const LoopControl,
    block: []const Block,
    var_decl: []const VarDecl,
    fn_decl: []const FnDecl,
    fn_call: []const FnCall,
    lambda: []const Lambda,
    return_stmt: []const ReturnStmt,
    terminated: []const Terminated,
    initializer: []const Initializer,
    array_literal: []const ArrayLiteral,
    access_operator: []const AccessOperator,
    index: []const IndexOp,
    unwrap: []const Unwrap,
    slice: []const SliceOp,
    import: []const Import,
    attribute_list: []const AttributeList,

    pub fn get(self: *const @This(), id: AstNodeId) struct {AstKind, *anyopaque} {
        const node_index = self.node[id].index;
        const node_kind = self.node[id].kind;
        inline for (comptime std.meta.tags(AstKind)) |tag| {
            if (node_kind == tag) {
                const field_name = comptime @tagName(tag);

                comptime {
                    if (!@hasField(@This(), field_name)) {
                        @compileError("Missing field " ++ field_name);
                    }
                }

                return .{
                    tag,
                    @constCast(&@field(self, field_name)[node_index]),
                };
            }
        }
        unreachable;
    }

    pub fn get_node(self: *const @This(), id: AstNodeId) AstNode {
        return self.node[id];
    }

    pub fn get_span(self: *const @This(), id: AstNodeId) common.Span {
        return self.span[self.node[id].span];
    }

    pub fn get_program(self: *const @This()) Program {
        return self.program;
    }

    pub fn printer(self: *const @This(), context: *common.Context, source: []const u8) AstPrinter {
        return .{
            .ast = self,
            .context = context,
            .source = source,
        };
    }

    pub fn deinit(self: *const @This(), allocator: std.mem.Allocator) void {
        inline for (comptime std.meta.fieldNames(Ast)) |fl| {
            if ((comptime std.mem.eql(u8, fl, "program"))) {
                allocator.free(self.program.expressions);
            } else {
                allocator.free(@field(self, fl));
            }
        }
    }
};

const AstPrinter = struct {
    ast: *const Ast,
    context: *common.Context,
    source: []const u8,
    in_type: bool = false,
    in_assumed_type: bool = false,

    pub fn format(self: @This(), w: *std.Io.Writer) !void {
        for (self.ast.program.items) |i| {
            self.format_node(i, w) catch return error.WriteFailed;
            _ = try w.write("\n");
        }
    }

    pub fn format_node(self: @This(), nodeid: AstNodeId, w: *std.Io.Writer) anyerror!void {
        var this = self;
        const kind, const node = self.ast.get(nodeid);
        inline for(comptime std.meta.tags(AstKind)) |tag| {
            const fl = @FieldType(Ast, @tagName(tag));
            if (kind == tag) {
                const ty = std.meta.Child(fl);
                try @as(*ty, @ptrCast(@alignCast(node))).format(&this, w);
            }
        }
    }

    pub fn print_ident(self: @This(), id: Ident, w: *std.Io.Writer) !void {
        if (id == .discard) {
            try w.print("_", .{});
        } else {
            try w.print("{s}", .{id.span.a.get_string(self.source)});
        }
    }
};

fn TransformFieldType(comptime T: type) type {
    return switch(@typeInfo(T)) {
        .pointer => |ptr| {
            if (ptr.size == .slice) {
                return std.ArrayList(ptr.child);
            }
            return T;
        },
        else => T,
    };
}

fn TransformAst(comptime S: type) type {
    const info = @typeInfo(S).@"struct";

    var new_fields_names: [info.field_names.len][]const u8 = undefined;
    var new_fields_types: [info.field_types.len]type = undefined;

    inline for (info.field_names, info.field_types, 0..) |name, ty, i| {
        new_fields_names[i] = name;
        if (std.mem.eql(u8, name, "program")) {
            new_fields_types[i] = ?Program;
        } else {
            new_fields_types[i] = TransformFieldType(ty);
        }
    }

    return @Struct(
        .auto,
        null,
        &new_fields_names,
        &new_fields_types,
        &@splat(.{}),
    );
}

// Comptime in zig is kind of strange, but this essentially creates an inner type of every field in Ast + 's' and also translates all of the slices to std.ArrayList types.
fn _AstBuilder() type {
    const Base = TransformAst(Ast);

    return struct {
        Self: Base,
        allocator: std.mem.Allocator,
        pub fn init(allocator: std.mem.Allocator) @This() {
            var out: Base = undefined;
            inline for (@typeInfo(Base).@"struct".field_names) |field| {
                if (comptime std.mem.eql(u8, field, "program")) {
                    @field(out, field) = null;
                } else {
                    @field(out, field) = .empty;
                }
            }
            return .{ .Self = out, .allocator = allocator, };
        }

        pub fn deinit(self: *@This()) void {
            inline for(comptime std.meta.fieldNames(Base)) |fl| {
                if (!comptime std.mem.eql(u8, fl, "program")) {
                    @field(self.Self, fl).deinit(self.allocator);
                }
            }
        }

        fn append(self: *@This(), array: anytype, data: anytype) !usize {
            try array.append(self.allocator, data);
            return array.items.len - 1;
        }

        pub fn add_node(self: *@This(),
            comptime kind: AstKind,
            span: common.Span,
            data: anytype) !AstNodeId {
            const id_name = @tagName(kind);
            const id = try self.append(&@field(self.Self, id_name), data);
            const spanid = try self.append(&self.Self.span, span);

            const out = try self.append(&self.Self.node, AstNode {
                .kind = kind,
                .span = spanid,
                .index = id,
            });
            return out;
        }
        
        pub fn get(self: *@This(), id: AstNodeId) struct { AstKind, *anyopaque } {
            const node = self.Self.node.items[id];
            const node_index = node.index;
            const node_kind = node.kind;

            inline for (comptime std.meta.tags(AstKind)) |tag| {
                if (node_kind == tag) {
                    const field_name = comptime @tagName(tag);

                    comptime {
                        if (!@hasField(Base, field_name)) {
                            @compileError("Missing field" ++ field_name);
                        }
                    }

                    return .{
                        tag,
                        @constCast(&@field(self.Self, field_name).items[node_index]),
                    };
                }
            }
            unreachable;
        }

        pub fn build(self: *@This()) !Ast {
            var out: Ast = undefined;

            inline for (comptime std.meta.fieldNames(Base)) |fl| {
                if (!comptime std.mem.eql(u8, fl, "program")) {
                    @field(out, fl) = try @field(self.Self, fl).toOwnedSlice(self.allocator);
                } else {
                    if (self.Self.program == null) {
                        return error.UnsetFieldProgram;
                    }
                    out.program = self.Self.program.?;
                }

            }

            return out;

        }

        pub fn get_or_null(self: *@This(), T: type, kind: AstKind, id: AstNodeId) ?*T {
            const node = self.get(id);
            if (node.@"0" == kind) {
                return @as(*T, @alignCast(@ptrCast(node.@"1")));
            }
            return null;
        }

        pub fn get_node(self: *@This(), id: AstNodeId) AstNode {
            return self.Self.node.items[id];
        }

        pub fn get_span(self: *@This(), id: AstNodeId) common.Span {
            return self.Self.span.items[self.Self.node.items[id].span];
        }

        pub fn set_program(self: *@This(), prog: Program) void {
            self.Self.program = prog;
        }

        pub fn get_program(self: *@This()) ?Program {
            return self.Self.program;
        }

        pub fn is_poison(self: *const @This(), id: AstNodeId) bool {
            return self.Self.node.items.len > id and self.Self.nodes.items[id].kind == .poison;
        }

    };
}

pub const AstBuilder = _AstBuilder();

