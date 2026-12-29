const std = @import("std");

fn mul(comptime tr: bool, u: []const f64, out: []f64) void {
    for (0..u.len) |i| {
        var s: f64 = 0;
        for (0..u.len) |j| {
            const a = if (tr) j else i;
            const d: u64 = (i + j) * (i + j + 1) / 2 + a + 1;
            s += u[j] / @as(f64, @floatFromInt(d));
        }
        out[i] = s;
    }
}

pub fn main(init: std.process.Init) !void {
    const alloc = init.gpa;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 100 else 100;

    const u = try alloc.alloc(f64, n);
    defer alloc.free(u);
    const v = try alloc.alloc(f64, n);
    defer alloc.free(v);
    const t = try alloc.alloc(f64, n);
    defer alloc.free(t);
    @memset(u, 1);

    for (0..10) |_| {
        mul(false, u, t);
        mul(true, t, v);
        mul(false, v, t);
        mul(true, t, u);
    }

    var vbv: f64 = 0;
    var vv: f64 = 0;
    for (u, v) |x, y| {
        vbv += x * y;
        vv += y * y;
    }

    var buf: [64]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &buf);
    try w.interface.print("{d:.9}\n", .{@sqrt(vbv / vv)});
    try w.interface.flush();
}
