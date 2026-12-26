const std = @import("std");

const LEAF_SALT: u64 = 0x9E3779B97F4A7C15;
const NODE_SALT: u64 = 0xD1B54A32D192ED03;

const Node = struct {
    hash: u64,
    left: ?*Node,
    right: ?*Node,
};

inline fn mix64(x_in: u64) u64 {
    var x = x_in;
    x = (x ^ (x >> 30)) *% 0xBF58476D1CE4E5B9;
    x = (x ^ (x >> 27)) *% 0x94D049BB133111EB;
    return x ^ (x >> 31);
}

inline fn nodeHash(lh: u64, rh: u64) u64 {
    const rot = (rh << 17) | (rh >> 47);
    return mix64(lh ^ rot ^ NODE_SALT);
}

fn build(allocator: std.mem.Allocator, depth: usize, idx: u64) !*Node {
    const node = try allocator.create(Node);
    if (depth == 0) {
        node.* = .{
            .hash = mix64(idx ^ LEAF_SALT),
            .left = null,
            .right = null,
        };
    } else {
        const left = try build(allocator, depth - 1, idx << 1);
        const right = try build(allocator, depth - 1, (idx << 1) | 1);
        node.* = .{
            .hash = nodeHash(left.hash, right.hash),
            .left = left,
            .right = right,
        };
    }
    return node;
}

fn verify(node: *const Node) u64 {
    const left = node.left orelse return 1;
    const right = node.right orelse return 1;
    const lc = verify(left);
    const rc = verify(right);
    if (lc == 0 or rc == 0 or node.hash != nodeHash(left.hash, right.hash)) {
        return 0;
    }
    return 1 + lc + rc;
}

pub fn main(init: std.process.Init) !void {
    var depth: usize = 10;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            depth = std.fmt.parseInt(usize, arg, 10) catch 10;
        }
    }

    var arena = std.heap.ArenaAllocator.init(std.heap.smp_allocator);
    defer arena.deinit();
    const allocator = arena.allocator();

    const root = try build(allocator, depth, 0);
    const verified = verify(root);

    var out_buf: [256]u8 = undefined;
    var writer = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &writer.interface;
    try out.print("{x:0>16} {d}\n", .{ root.hash, verified });
    try out.flush();
}
