const std = @import("std");
const diag = @import("diagnostics");
const common = @import("common");
const lex = @import("lex");
const fmt = std.fmt.allocPrint;

const SemanticErrorKind = enum(u16) {
    unknown_ident = diag.SEMANTIC_ERROR_RANGE.@"0",
    incorrect_context,
    too_many_modules,
};

comptime {
    const info = @typeInfo(SemanticErrorKind).@"enum";
    for (info.field_values) |field| {
        if (field > diag.SEMANTIC_ERROR_RANGE.@"1") {
            @compileError("A field in SemanticErrorKind exceeds the allowed limit");
        }
    }
}


pub const UnkownIdentifierError = struct {
    id: common.Span,
    notes: ?[]const []const u8 = null,

    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        _ = builder
            .code(@intFromEnum(SemanticErrorKind.unknown_ident))
            .severity(.Error)
            .span(self.id)
            .message("Unknown Identifier");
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
                return UnkownIdentifierError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

        return diag.ErrorType {

            .ptr = try common.createWith(allocator, self.*),
            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
        };
    }
};

pub const IncorrectContextError = struct {
    kind: enum {
        @"break",
        @"continue",
        @"return",
    },
    span: common.Span,
    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        const kind = switch(self.kind) {
            .@"break" => "break",
            .@"continue" => "continue",
            .@"return" => "return",
        };
        const context = switch(self.kind) {
            .@"break", .@"continue" => "loop",
            .@"return" => "function",
        };
        _ = builder
            .code(@intFromEnum(SemanticErrorKind.incorrect_context))
            .severity(.Error)
            .span(self.span)
            .message(try fmt(allocator, "'{s}' outside of {s}", .{kind, context}));
        return try builder.build();
    }

    pub fn get_error_type(self: *const @This(), allocator: std.mem.Allocator) !diag.ErrorType {
        const vtable = struct {
            pub fn to_diagnostic(_self: *const anyopaque, _allocator: std.mem.Allocator) !diag.Diagnostic {
                return IncorrectContextError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

        return diag.ErrorType {

            .ptr = try common.createWith(allocator, self.*),
            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
        };
    }

};

pub const TooManyModulesError = struct {
    span: common.Span,
    pub fn to_diagnostic(self: *const @This(), allocator: std.mem.Allocator) !diag.Diagnostic {
        var builder = diag.DiagnosticBuilder.init(allocator);
        _ = try builder
            .code(@intFromEnum(SemanticErrorKind.too_many_modules))
            .severity(.Error)
            .span(self.span)
            .message("unexpected module statement")
            .add_note("there can only be one module statement per file");
        return try builder.build();
    }

    pub fn get_error_type(self: *const @This(), allocator: std.mem.Allocator) !diag.ErrorType {
        const vtable = struct {
            pub fn to_diagnostic(_self: *const anyopaque, _allocator: std.mem.Allocator) !diag.Diagnostic {
                return TooManyModulesError.to_diagnostic(@alignCast(@ptrCast(_self)), _allocator);
            }
        };

        return diag.ErrorType {

            .ptr = try common.createWith(allocator, self.*),
            .vtable = .{ .to_diagnostic = &vtable.to_diagnostic},
        };
    }

};

