const std = @import("std");

pub fn main(init: std.process.Init.Minimal) !void {
    var args = init.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 7 else 7;

    var p1: [32]u8 = undefined;
    var p: [32]u8 = undefined;
    var cnt: [32]u8 = @splat(0);
    for (0..n) |i| p1[i] = @intCast(i);

    var max_flips: i64 = 0;
    var checksum: i64 = 0;
    var sign: i64 = 1;
    var r = n;

    outer: while (true) {
        while (r > 1) : (r -= 1) cnt[r - 1] = @intCast(r);
        @memcpy(p[0..n], p1[0..n]);
        var flips: i64 = 0;
        while (p[0] != 0) : (flips += 1) std.mem.reverse(u8, p[0 .. p[0] + 1]);
        max_flips = @max(max_flips, flips);
        checksum += sign * flips;
        sign = -sign;

        while (true) {
            if (r == n) break :outer;
            std.mem.rotate(u8, p1[0 .. r + 1], 1);
            cnt[r] -= 1;
            if (cnt[r] > 0) break;
            r += 1;
        }
    }

    var buf: [128]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(std.Io.Threaded.global_single_threaded.io(), &buf);
    try w.interface.print("{d}\nPfannkuchen({d}) = {d}\n", .{ checksum, n, max_flips });
    try w.interface.flush();
}
