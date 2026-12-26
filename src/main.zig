const std = @import("std");
const diag = @import("diagnostics");
const common = @import("common");
const lex = @import("lex");
const parse = @import("parse");
const hir = @import("hir");
const types = @import("types");
const tir = @import("tir");
//const sets = @import("types").set;
//const mir = @import("mir");
//const sema = @import("sema");
//const backend = @import("backend");
//const bindings = @import("bindings");
//const driver = @import("driver");



pub fn main(init: std.process.Init) !u8 {
    var alloc = std.heap.DebugAllocator(.{ 
    }).init;
    const gpa = alloc.allocator();
    var ctx = common.Context.init(gpa);
    var args_iter = init.minimal.args.iterate();
    _ = args_iter.skip();
    const path = args_iter.next();
    if (path == null) {
        std.log.err("requires file path\n", .{});
        return 1;
    }
    const pathf = try common.path.Path.create(path.?, gpa);
    const file = try ctx.file_store.put(.{ .file = pathf });
    const buffer = try std.Io.Dir.cwd().readFileAlloc(init.io, path.?, gpa, .unlimited);
    //_ = hir;
    const buff: []u8 = try gpa.alloc(u8, 10*1024);
    var parser = try parse.init(&ctx, buffer, file, gpa);
    const ast = parser.parse() catch |e| {
        return e;
    };
    std.log.debug("\n{f}\n", .{ast.printer(&ctx, buffer)});

    var hir_ctx = hir.lower.init(gpa, &ctx, file, buffer, &ast);
    const hir_tree = try hir_ctx.lower();
    std.log.debug("\n{f}\n", .{hir_tree.printer(&ctx, buffer)});

    var tir_ctx = tir.lower.init(gpa, &ctx, file, buffer, &hir_tree);
    var tir_val = try tir_ctx.lower();
    std.log.debug("\n{f}\n", .{tir_val.printer(&ctx)});
    var anal = tir.analysis.init(gpa, &ctx, file, buffer, &tir_val);
    try anal.analyze();
    
    const stderr = std.debug.lockStderr(buff);
    try ctx.session.emit(&ctx, init.io, &stderr.file_writer.interface);
    std.debug.unlockStderr();
    defer _ = alloc.deinitWithoutLeakChecks();
    
    return 0;
}

test {
    //_ = @import("tests.zig");
    //_ = @import("parse");
    //try std.testing.expect(false);
    //std.testing.refAllDeclsRecursive(hir);
    //std.testing.refAllDeclsRecursive(mir);
    //std.testing.refAllDeclsRecursive(sema);
    //std.testing.refAllDeclsRecursive(bindings);
    //std.testing.refAllDeclsRecursive(driver);
}



