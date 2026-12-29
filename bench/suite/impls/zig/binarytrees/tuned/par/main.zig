const std = @import("std");

const Node = struct {
    left: u32,
    right: u32,
};

const Pool = struct {
    nodes: []Node,
    next: u32,

    inline fn reset(self: *Pool) void {
        self.next = 1;
    }

    fn makeTree(self: *Pool, depth: usize) u32 {
        @setRuntimeSafety(false);
        const id = self.next;
        self.next += 1;
        if (depth == 0) {
            self.nodes[id] = .{ .left = 0, .right = 0 };
        } else {
            const l = self.makeTree(depth - 1);
            const r = self.makeTree(depth - 1);
            self.nodes[id] = .{ .left = l, .right = r };
        }
        return id;
    }

    fn checkTree(self: *const Pool, id: u32) usize {
        @setRuntimeSafety(false);
        const nd = self.nodes[id];
        if (nd.left == 0) return 1;
        return 1 + self.checkTree(nd.left) + self.checkTree(nd.right);
    }
};

fn depthWorker(allocator: std.mem.Allocator, depth: usize, iters: usize, out_sum: *usize) void {
    const cap = (@as(usize, 1) << @intCast(depth + 1));
    const nodes = allocator.alloc(Node, cap) catch unreachable;
    defer allocator.free(nodes);
    var pool = Pool{ .nodes = nodes, .next = 1 };
    var sum: usize = 0;
    for (0..iters) |_| {
        pool.reset();
        const root = pool.makeTree(depth);
        sum += pool.checkTree(root);
    }
    out_sum.* = sum;
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 10 else 10;

    const min_depth: usize = 4;
    const max_depth: usize = @max(min_depth + 2, n);
    const stretch_depth: usize = max_depth + 1;

    var out_buf: [4096]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &w.interface;

    {
        const cap = (@as(usize, 1) << @intCast(stretch_depth + 1));
        const nodes = try allocator.alloc(Node, cap);
        defer allocator.free(nodes);
        var pool = Pool{ .nodes = nodes, .next = 1 };
        const root = pool.makeTree(stretch_depth);
        try out.print("stretch tree of depth {d}\t check: {d}\n", .{ stretch_depth, pool.checkTree(root) });
    }

    const ll_cap = (@as(usize, 1) << @intCast(max_depth + 1));
    const ll_nodes = try allocator.alloc(Node, ll_cap);
    defer allocator.free(ll_nodes);
    var ll_pool = Pool{ .nodes = ll_nodes, .next = 1 };
    const ll_root = ll_pool.makeTree(max_depth);

    const num_depths = (max_depth - min_depth) / 2 + 1;
    var sums: [32]usize = @splat(0);
    var threads: [32]std.Thread = undefined;
    var spawned: usize = 0;

    if (max_depth >= 10) {
        for (0..num_depths) |idx| {
            const d = min_depth + idx * 2;
            const iters = @as(usize, 1) << @intCast(max_depth - d + min_depth);
            if (idx + 1 == num_depths) {
                depthWorker(allocator, d, iters, &sums[idx]);
            } else {
                threads[spawned] = try std.Thread.spawn(.{}, depthWorker, .{ allocator, d, iters, &sums[idx] });
                spawned += 1;
            }
        }
        for (threads[0..spawned]) |th| th.join();
    } else {
        for (0..num_depths) |idx| {
            const d = min_depth + idx * 2;
            const iters = @as(usize, 1) << @intCast(max_depth - d + min_depth);
            depthWorker(allocator, d, iters, &sums[idx]);
        }
    }

    for (0..num_depths) |idx| {
        const d = min_depth + idx * 2;
        const iters = @as(usize, 1) << @intCast(max_depth - d + min_depth);
        try out.print("{d}\t trees of depth {d}\t check: {d}\n", .{ iters, d, sums[idx] });
    }
    try out.print("long lived tree of depth {d}\t check: {d}\n", .{ max_depth, ll_pool.checkTree(ll_root) });
    try out.flush();
}
