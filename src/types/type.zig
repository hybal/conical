const std = @import("std");
const common = @import("common");
const set = @import("./set.zig");

pub const Type = struct {
    set: set.Set,

    pub fn init() @This() {
        return @This() {
            .set = .empty,
        };
    }

};
