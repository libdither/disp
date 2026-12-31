const std = @import("std");

const Node = struct {
    left: ?*Node,
    right: ?*Node,
};

fn makeTree(allocator: std.mem.Allocator, depth: usize) !*Node {
    const node = try allocator.create(Node);
    errdefer allocator.destroy(node);
    if (depth == 0) {
        node.* = .{ .left = null, .right = null };
    } else {
        const left = try makeTree(allocator, depth - 1);
        errdefer freeTree(allocator, left);
        const right = try makeTree(allocator, depth - 1);
        node.* = .{ .left = left, .right = right };
    }
    return node;
}

fn checkTree(node: *const Node) usize {
    var sum: usize = 1;
    if (node.left) |l| sum += checkTree(l);
    if (node.right) |r| sum += checkTree(r);
    return sum;
}

fn freeTree(allocator: std.mem.Allocator, node: *Node) void {
    if (node.left) |l| freeTree(allocator, l);
    if (node.right) |r| freeTree(allocator, r);
    allocator.destroy(node);
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;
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
        const stretch_tree = try makeTree(allocator, stretch_depth);
        defer freeTree(allocator, stretch_tree);
        try out.print("stretch tree of depth {d}\t check: {d}\n", .{ stretch_depth, checkTree(stretch_tree) });
    }

    const long_lived_tree = try makeTree(allocator, max_depth);
    defer freeTree(allocator, long_lived_tree);

    var depth: usize = min_depth;
    while (depth <= max_depth) : (depth += 2) {
        const iterations: usize = @as(usize, 1) << @intCast(max_depth - depth + min_depth);
        var total: usize = 0;
        for (0..iterations) |_| {
            const tree = try makeTree(allocator, depth);
            total += checkTree(tree);
            freeTree(allocator, tree);
        }
        try out.print("{d}\t trees of depth {d}\t check: {d}\n", .{ iterations, depth, total });
    }

    try out.print("long lived tree of depth {d}\t check: {d}\n", .{ max_depth, checkTree(long_lived_tree) });
    try out.flush();
}
