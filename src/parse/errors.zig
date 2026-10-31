const std = @import("std");
const diag = @import("diagnostics");
const common = @import("common");
const lex = @import("lex");
const ast = @import("Ast.zig");
const fmt = std.fmt.allocPrint;

const ParseErrorKind = enum(u16) {
    unexpected_token = diag.PARSE_ERROR_RANGE.@"0",
    unexpected_declaration,
    expected_expression,
    unexpected_expression,
    expected_token,
    malformed_expression,
    malformed_declaration,
    malformed_statement,
    unmatched_delimeter,
    eof,

};

comptime {
    const info = @typeInfo(ParseErrorKind).@"enum";
    for (info.fields) |field| {
        if (field.value > diag.PARSE_ERROR_RANGE.@"1") {
            @compileError("A field in ParseErrorKind exceeds the allowed limit");
        }
    }
}

pub const EOFError = struct {
    span: common.Span,
    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        _ = builder
            .code(@intFromEnum(ParseErrorKind.eof))
            .severity(.Error)
            .span(self.span)
            .message("unexpected eof");
        return try builder.build();
    }

    pub fn get_error_type(self: *const @This(), allocator: std.mem.Allocator) !diag.ErrorType {
        const vtable = struct {
            pub fn to_diagnostic(_self: *const anyopaque, _allocator: std.mem.Allocator) !diag.Diagnostic {
                return EOFError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

        return diag.ErrorType {

            .ptr = try common.createWith(allocator, self.*),
            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
        };
    }
};


pub const UnexpectedTokenError = struct {
    found: lex.Token,
    notes: ?[]const []const u8 = null,

    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        _ = builder
            .code(@intFromEnum(ParseErrorKind.unexpected_token))
            .severity(.Error)
            .span(self.found.span)
            .message("unexpected token");
        if (self.notes) |notes| {
            for (notes) |note| {
                _ = try builder.add_note(note);
            }
        }
        return try builder.build();
    }

    pub fn get_error_type(self: *const @This(), allocator: std.mem.Allocator) !diag.ErrorType {
        const vtable = struct {
            pub fn to_diagnostic(_self: *const anyopaque, _allocator: std.mem.Allocator) !diag.Diagnostic {
                return UnexpectedTokenError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

//        return diag.ErrorType {
//
//            .ptr = try common.createWith(allocator, self.*),
//            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
//        };
        _ = vtable;
        _ = self;
        _ = allocator;
        unreachable;
    }
};

pub const ExpectedTokensError = struct {
    expected: []const lex.Tag,
    span: common.Span,
    help: ?[]const u8 = null,
    notes: ?[]const []const u8 = null,


    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        var msg: std.ArrayList(u8) = .empty;
        try msg.appendSlice(allocator, "expected one of: [ ");
        for (self.expected, 0..) |tag, i| {
            try msg.appendSlice(allocator, tag.to_string());
            if (i != self.expected.len - 1) {
                try msg.appendSlice(allocator, ", ");
            }
        }
        try msg.appendSlice(allocator, " ]");
        _ = builder
            .code(@intFromEnum(ParseErrorKind.expected_token))
            .severity(.Error)
            .span(self.span)
            .message(try msg.toOwnedSlice(allocator));
        if (self.notes) |notes| {
            for (notes) |note| {
                _ = try builder.add_note(note);
            }
        }
        if (self.help) |help| {
            _ = builder.help(help);
        }
        return try builder.build();
    }

    pub fn get_error_type(self: *const @This(), allocator: std.mem.Allocator) !diag.ErrorType {
        const vtable = struct {
            pub fn to_diagnostic(_self: *const anyopaque, _allocator: std.mem.Allocator) !diag.Diagnostic {
                return ExpectedTokensError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

        return diag.ErrorType {

            .ptr = try common.createWith(allocator, self.*),
            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
        };
    }

};


pub const UnexpectedDeclarationError = struct {
    span: common.Span,
    ty: ast.AstKind,
    notes: ?[]const []const u8 = null,

    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        const msg = try std.fmt.allocPrint(allocator, "Unexpected declaration `{s}`", .{ @tagName(self.ty) });
        _ = builder
            .code(@intFromEnum(ParseErrorKind.unexpected_declaration))
            .severity(.Error)
            .span(self.span)
            .message(msg);
        if (self.notes) |notes| {
            for (notes) |note| {
                _ = try builder.add_note(note);
            }
        }
        return try builder.build();
    }
    pub fn get_error_type(self: *const @This(), allocator: std.mem.Allocator) !diag.ErrorType {
        const vtable = struct {
            pub fn to_diagnostic(_self: *const anyopaque, _allocator: std.mem.Allocator) !diag.Diagnostic {
                return UnexpectedDeclarationError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

        return diag.ErrorType {

            .ptr = try common.createWith(allocator, self.*),
            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
        };
    }
};
pub const ExpectedTokenError = struct {
    span: common.Span,
    expected: lex.Tag,
    notes: ?[]const []const u8 = null,
    help: ?[]const u8 = null,

    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        const msg = try fmt(allocator, "expected `{s}`",
            .{
                self.expected.to_string(),
            });
        _ = builder
            .code(@intFromEnum(ParseErrorKind.expected_token))
            .severity(.Error)
            .span(self.span)
            .message(msg);
        if (self.help) |help| {
            _ = builder.help(help);
        }
        if (self.notes) |notes| {
            for (notes) |note| {
                _ = try builder.add_note(note);
            }
        }
        return try builder.build();
    }


    pub fn get_error_type(self: *const @This(), allocator: std.mem.Allocator) !diag.ErrorType {
        const vtable = struct {
            pub fn to_diagnostic(_self: *const anyopaque, _allocator: std.mem.Allocator) !diag.Diagnostic {
                return ExpectedTokenError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

        return diag.ErrorType {

            .ptr = try common.createWith(allocator, self.*),
            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
        };
    }
};

pub const ExpressionType = enum {
    type_expression,
    expression,
    block,

    pub fn to_string(self: @This()) []const u8 {
        return switch(self) {
            .expression => "expression",
            .type_expression => "type expression",
            .block => "block",
        };
    }
};

pub const ExpectedExpressionError = struct {
    span: common.Span,
    expected: ExpressionType,
    notes: ?std.ArrayList([]const u8) = null,

    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        const msg = try fmt(allocator, "expected `{s}`",
            .{
                self.expected.to_string(),
            });
        var out = builder
            .code(@intFromEnum(ParseErrorKind.expected_expression))
            .severity(.Error)
            .span(self.span)
            .message(msg);
        if (self.notes) |notes| {
            for (notes.items) |note| {
                _ = try out.add_note(note);
            }
        }

        return try builder.build();
    }


    pub fn get_error_type(self: *const @This(), allocator: std.mem.Allocator) !diag.ErrorType {
        const vtable = struct {
            pub fn to_diagnostic(_self: *const anyopaque, _allocator: std.mem.Allocator) !diag.Diagnostic {
                return ExpectedExpressionError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

        return diag.ErrorType {

            .ptr = try common.createWith(allocator, self.*),
            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
        };
    }
};


pub const UnmatchedDelimeterError = struct {
    span: common.Span,
    expected: lex.Tag,

    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        const msg = try fmt(allocator, "unmatched delimeter, expected `{s}`", self.expected.to_string());

        _ = try builder
            .code(@intFromEnum(ParseErrorKind.unmatched_delimeter))
            .severity(.Error)
            .span(self.span)
            .message(msg)
            .add_label(diag.Label {
                .message = "started here",
                .span = self.span,
                .style = .primary,
            });

        return try builder.build();
    }

    pub fn get_error_type(self: *const @This(), allocator: std.mem.Allocator) !diag.ErrorType {
        const vtable = struct {
            pub fn to_diagnostic(_self: *const anyopaque, _allocator: std.mem.Allocator) !diag.Diagnostic {
                return UnmatchedDelimeterError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

        return diag.ErrorType {

            .ptr = try common.createWith(allocator, self.*),
            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
        };
    }


};
