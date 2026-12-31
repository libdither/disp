const std = @import("std");

const Node = struct {
    left: ?*Node,
    right: ?*Node,
};

fn makeTree(allocator: std.mem.Allocator, depth: usize) !*Node {
    const node = try allocator.create(Node);
    if (depth == 0) {
        node.* = .{ .left = null, .right = null };
    } else {
        node.* = .{
            .left = try makeTree(allocator, depth - 1),
            .right = try makeTree(allocator, depth - 1),
        };
    }
    return node;
}

fn checkTree(node: *const Node) usize {
    if (node.left) |l| {
        return 1 + checkTree(l) + checkTree(node.right.?);
    }
    return 1;
}

pub fn main(init: std.process.Init) !void {
    const backing = std.heap.smp_allocator;
    var n: usize = 10;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 10;
        }
    }

    const min_depth: usize = 4;
    const max_depth: usize = @max(min_depth + 2, n);
    const stretch_depth: usize = try std.math.add(usize, max_depth, 1);

    var out_buf: [4096]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &w.interface;

    {
        var stretch_arena = std.heap.ArenaAllocator.init(backing);
        defer stretch_arena.deinit();
        const stretch_tree = try makeTree(stretch_arena.allocator(), stretch_depth);
        try out.print("stretch tree of depth {d}\t check: {d}\n", .{ stretch_depth, checkTree(stretch_tree) });
    }

    var long_lived_arena = std.heap.ArenaAllocator.init(backing);
    defer long_lived_arena.deinit();
    const long_lived_tree = try makeTree(long_lived_arena.allocator(), max_depth);

    var depth: usize = min_depth;
    while (depth <= max_depth) : (depth += 2) {
        const iterations: usize = @as(usize, 1) << @intCast(max_depth - depth + min_depth);
        var loop_arena = std.heap.ArenaAllocator.init(backing);
        defer loop_arena.deinit();
        var total: usize = 0;
        for (0..iterations) |_| {
            _ = loop_arena.reset(.retain_capacity);
            const tree = try makeTree(loop_arena.allocator(), depth);
            total += checkTree(tree);
        }
        try out.print("{d}\t trees of depth {d}\t check: {d}\n", .{ iterations, depth, total });
    }

    try out.print("long lived tree of depth {d}\t check: {d}\n", .{ max_depth, checkTree(long_lived_tree) });
    try out.flush();
}
