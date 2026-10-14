const std = @import("std");
const print = std.debug.print;
const Io = std.Io;

const zolly_zoger = @import("zolly_zoger");

pub fn main(init: std.process.Init) !void {
    const arena: std.mem.Allocator = init.arena.allocator();
    _ = arena;
    const io = init.io;
    _ = io;

    // var threaded: std.Io.Threaded = .init(allocator, .{});
    // const io = threaded.io();
    // defer threaded.deinit();

    zolly_zoger.bencode.RECURSION_LIMIT = 3;
    print("RECURSION_LIMIT {}\n", .{zolly_zoger.bencode.RECURSION_LIMIT});
}
