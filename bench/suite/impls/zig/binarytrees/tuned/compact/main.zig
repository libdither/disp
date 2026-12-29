const std = @import("std");

const Node = struct { l: ?*Node = null, r: ?*Node = null };

fn make(a: std.mem.Allocator, d: usize) !*Node {
    const n = try a.create(Node);
    n.* = if (d == 0) .{} else .{ .l = try make(a, d - 1), .r = try make(a, d - 1) };
    return n;
}

fn check(n: *const Node) usize {
    return if (n.l) |l| 1 + check(l) + check(n.r.?) else 1;
}

pub fn main(init: std.process.Init) !void {
    var args = init.minimal.args.iterate();
    _ = args.skip();
    const max_d = @max(6, if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 10 else 10);

    var buf: [4096]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &buf);
    const out = &w.interface;

    var arena = std.heap.ArenaAllocator.init(init.gpa);
    defer arena.deinit();
    try out.print("stretch tree of depth {d}\t check: {d}\n", .{ max_d + 1, check(try make(arena.allocator(), max_d + 1)) });

    var ll_arena = std.heap.ArenaAllocator.init(init.gpa);
    defer ll_arena.deinit();
    const ll = try make(ll_arena.allocator(), max_d);

    var d: usize = 4;
    while (d <= max_d) : (d += 2) {
        const iters = @as(usize, 1) << @intCast(max_d - d + 4);
        var sum: usize = 0;
        for (0..iters) |_| {
            _ = arena.reset(.retain_capacity);
            sum += check(try make(arena.allocator(), d));
        }
        try out.print("{d}\t trees of depth {d}\t check: {d}\n", .{ iters, d, sum });
    }
    try out.print("long lived tree of depth {d}\t check: {d}\n", .{ max_d, check(ll) });
    try out.flush();
}
