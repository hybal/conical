
const _set = @import("./set.zig");
const _type = @import("./type.zig");
const _closure = @import("./closure.zig");

pub const set = _set;

pub const Type = _type;

pub const Closure = _closure.Closure;
pub const FnSignature = _closure.FnSignature;

test {
    _ = @import("./test.zig");
}
