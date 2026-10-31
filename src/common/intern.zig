
const std = @import("std");
const builtin = @import("builtin");

pub const InternId = usize;

const hash_algo = switch(@sizeOf(usize)) {
    32 => std.hash.Fnv1a_32,
    64 => std.hash.Fnv1a_64,
    else => std.hash.Fnv1a_32,
};

pub const InternPool = struct {
    pool: std.AutoHashMap(InternId, []const u8),

    pub fn init(allocator: std.mem.Allocator) @This() {
        return .{
            .pool = .init(allocator),
        };
    }

    pub fn put(self: *@This(), string: []const u8) !InternId {
        const id = hash_algo.hash(string);
        _ = try self.pool.getOrPutValue(id, string);
        return id;
    }

    pub fn get(self: *@This(), id: InternId) ?[]const u8 {
        return self.pool.get(id);
    }

    pub fn getId(self: *@This(), string: []const u8) InternId {
        _ = self;
        return hash_algo.hash(string);
    }

    pub fn has_string(self: *@This(), string: []const u8) bool {
        const id = hash_algo.hash(string);
        return self.pool.contains(id);
    }
};

