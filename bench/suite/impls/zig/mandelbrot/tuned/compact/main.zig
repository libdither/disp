const std = @import("std");

pub fn main(init: std.process.Init.Minimal) !void {
    var args = init.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 200 else 200;

    const inv = 2.0 / @as(f64, @floatFromInt(n));
    var buf: [8192]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(std.Io.Threaded.global_single_threaded.io(), &buf);
    const out = &w.interface;
    try out.print("P4\n{d} {d}\n", .{ n, n });

    for (0..n) |y| {
        const ci = @as(f64, @floatFromInt(y)) * inv - 1.0;
        var byte: u8 = 0;
        var bits: u4 = 0;
        for (0..n) |x| {
            const cr = @as(f64, @floatFromInt(x)) * inv - 1.5;
            var zr: f64 = 0;
            var zi: f64 = 0;
            var tr: f64 = 0;
            var ti: f64 = 0;
            for (0..50) |_| {
                zi = (zr + zr) * zi + ci;
                zr = tr - ti + cr;
                tr = zr * zr;
                ti = zi * zi;
                if (tr + ti > 4.0) break;
            }
            byte = (byte << 1) | @intFromBool(tr + ti <= 4.0);
            bits += 1;
            if (bits == 8) {
                try out.writeByte(byte);
                byte = 0;
                bits = 0;
            }
        }
        if (bits > 0) try out.writeByte(byte << @intCast(8 - bits));
    }
    try out.flush();
}
