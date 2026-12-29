const std = @import("std");

const Stage = struct {
    prime: u32,
    next: ?*Stage,
};

pub fn main(init: std.process.Init) !void {
    var n: usize = 100;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 100;
        }
    }
    if (n == 0) return;

    var arena = std.heap.ArenaAllocator.init(std.heap.smp_allocator);
    defer arena.deinit();
    const allocator = arena.allocator();

    var head: ?*Stage = null;
    var tail: ?*Stage = null;
    var found: usize = 0;
    var cand: u32 = 2;

    var out_buf: [8192]u8 = undefined;
    var writer = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &writer.interface;

    while (found < n) : (cand += 1) {
        var passed = true;
        var cur = head;
        while (cur) |s| {
            if (cand % s.prime == 0) {
                passed = false;
                break;
            }
            cur = s.next;
        }
        if (passed) {
            try out.print("{d}\n", .{cand});
            const node = try allocator.create(Stage);
            node.* = .{ .prime = cand, .next = null };
            if (tail) |t| {
                t.next = node;
            } else {
                head = node;
            }
            tail = node;
            found += 1;
        }
    }
    try out.flush();
}
