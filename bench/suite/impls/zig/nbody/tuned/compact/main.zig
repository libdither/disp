const std = @import("std");

const PI = 3.141592653589793;
const SM = 4.0 * PI * PI;
const DY = 365.24;

const Body = struct { p: [3]f64, v: [3]f64, m: f64 };

fn energy(bs: []const Body) f64 {
    var e: f64 = 0;
    for (bs, 0..) |a, i| {
        e += 0.5 * a.m * (a.v[0] * a.v[0] + a.v[1] * a.v[1] + a.v[2] * a.v[2]);
        for (bs[i + 1 ..]) |b| {
            var d2: f64 = 0;
            for (0..3) |k| d2 += (a.p[k] - b.p[k]) * (a.p[k] - b.p[k]);
            e -= (a.m * b.m) / @sqrt(d2);
        }
    }
    return e;
}

pub fn main(init: std.process.Init.Minimal) !void {
    var args = init.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 1000 else 1000;

    var bs = [_]Body{
        .{ .p = .{ 0, 0, 0 }, .v = .{ 0, 0, 0 }, .m = SM },
        .{
            .p = .{ 4.84143144246472090e+00, -1.16032004402742839e+00, -1.03622044471123109e-01 },
            .v = .{ 1.66007664274403694e-03 * DY, 7.69901118419740425e-03 * DY, -6.90460016972063023e-05 * DY },
            .m = 9.54791938424326609e-04 * SM,
        },
        .{
            .p = .{ 8.34336671824457987e+00, 4.12479856412430479e+00, -4.03523417114321381e-01 },
            .v = .{ -2.76742510726862411e-03 * DY, 4.99852801234917238e-03 * DY, 2.30417297573763929e-05 * DY },
            .m = 2.85885980666130812e-04 * SM,
        },
        .{
            .p = .{ 1.28943695621391310e+01, -1.51111514016986312e+01, -2.23307578892655734e-01 },
            .v = .{ 2.96460137564761618e-03 * DY, 2.37847173959480950e-03 * DY, -2.96589568540237556e-05 * DY },
            .m = 4.36624404335156298e-05 * SM,
        },
        .{
            .p = .{ 1.53796971148509165e+01, -2.59193146099879641e+01, 1.79258772950371181e-01 },
            .v = .{ 2.68067772490389322e-03 * DY, 1.62824170038242295e-03 * DY, -9.51592254519715870e-05 * DY },
            .m = 5.15138902046611451e-05 * SM,
        },
    };

    for (bs[1..]) |b| for (0..3) |k| {
        bs[0].v[k] -= b.v[k] * b.m / SM;
    };

    const e0 = energy(&bs);
    for (0..n) |_| {
        for (0..5) |i| for (i + 1..5) |j| {
            var d: [3]f64 = undefined;
            var d2: f64 = 0;
            for (0..3) |k| {
                d[k] = bs[i].p[k] - bs[j].p[k];
                d2 += d[k] * d[k];
            }
            const mag = 0.01 / (d2 * @sqrt(d2));
            for (0..3) |k| {
                bs[i].v[k] -= d[k] * bs[j].m * mag;
                bs[j].v[k] += d[k] * bs[i].m * mag;
            }
        };
        for (&bs) |*b| for (0..3) |k| {
            b.p[k] += 0.01 * b.v[k];
        };
    }

    var buf: [128]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(std.Io.Threaded.global_single_threaded.io(), &buf);
    try w.interface.print("{d:.9}\n{d:.9}\n", .{ e0, energy(&bs) });
    try w.interface.flush();
}
