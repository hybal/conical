const std = @import("std");
const set = @import("./set.zig");
const Set = set.Set;
const Type = @import("./type.zig").Type;
const common = @import("common");


pub const Closure = struct {
    env: *Type,
    signature: FnSignature,

    pub fn equal(self: *const @This(), other: *const @This()) bool {
        if (self.env.set.compare(&other.env.set) == .subset) return false;
        if (!self.signature.equal(&other.signature)) return false;
        return true;
    }
    
    pub fn format(self: @This(), context: *common.Context, w: *std.Io.Writer) !void {
    	try self.signature.format(context, w);
    }
};


pub const FnSignature = struct {
    args: []Type,
    ret: *Type,

    pub fn equal(self: *const @This(), other: *const @This()) bool {
        if (self.args.len != other.args.len) return false;
        if (self.ret.set.compare(&other.ret.set) == .subset) return false;
        for (self.args, other.args) |s, o| {
            if (s.set.compare(&o.set) == .subset) return false;
        }
        return true;
    }
    
    pub fn format(self: @This(), context: *common.Context, w: *std.Io.Writer) !void {
    	try w.write("fn (");
    	for (self.args, 0..) |arg, i| {
    		try arg.format(context, w);
    		if (i < self.args.len) try w.write(", ");
    	}
    	try w.write(") ->");
    	try self.ret.format(context, w);
    }
};

