const _tir = @import("./Tir.zig");
const _eval = @import("./eval.zig");
const _lower = @import("./lower.zig");
const _anal = @import("analysis.zig");

pub const eval = _eval;
pub const analysis = _anal;
pub const Tir = _tir;
pub const lower = _lower;
