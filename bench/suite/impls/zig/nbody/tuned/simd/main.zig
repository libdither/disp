const std = @import("std");

const PI: f64 = 3.141592653589793;
const SOLAR_MASS: f64 = 4.0 * PI * PI;
const DAYS_PER_YEAR: f64 = 365.24;
const Vec4 = @Vector(4, f64);
const Vec2 = @Vector(2, f64);

const PAIRS = [10][2]usize{
    .{ 0, 1 }, .{ 0, 2 }, .{ 0, 3 }, .{ 0, 4 },
    .{ 1, 2 }, .{ 1, 3 }, .{ 1, 4 },
    .{ 2, 3 }, .{ 2, 4 },
    .{ 3, 4 },
};

const System = struct {
    pos: [5]Vec4,
    vel: [5]Vec4,
    mass: [5]f64,
};

fn initSystem() System {
    var sys = System{
        .pos = .{
            .{ 0.0, 0.0, 0.0, 0.0 },
            .{ 4.84143144246472090e+00, -1.16032004402742839e+00, -1.03622044471123109e-01, 0.0 },
            .{ 8.34336671824457987e+00, 4.12479856412430479e+00, -4.03523417114321381e-01, 0.0 },
            .{ 1.28943695621391310e+01, -1.51111514016986312e+01, -2.23307578892655734e-01, 0.0 },
            .{ 1.53796971148509165e+01, -2.59193146099879641e+01, 1.79258772950371181e-01, 0.0 },
        },
        .vel = .{
            .{ 0.0, 0.0, 0.0, 0.0 },
            .{ 1.66007664274403694e-03 * DAYS_PER_YEAR, 7.69901118419740425e-03 * DAYS_PER_YEAR, -6.90460016972063023e-05 * DAYS_PER_YEAR, 0.0 },
            .{ -2.76742510726862411e-03 * DAYS_PER_YEAR, 4.99852801234917238e-03 * DAYS_PER_YEAR, 2.30417297573763929e-05 * DAYS_PER_YEAR, 0.0 },
            .{ 2.96460137564761618e-03 * DAYS_PER_YEAR, 2.37847173959480950e-03 * DAYS_PER_YEAR, -2.96589568540237556e-05 * DAYS_PER_YEAR, 0.0 },
            .{ 2.68067772490389322e-03 * DAYS_PER_YEAR, 1.62824170038242295e-03 * DAYS_PER_YEAR, -9.51592254519715870e-05 * DAYS_PER_YEAR, 0.0 },
        },
        .mass = .{
            SOLAR_MASS,
            9.54791938424326609e-04 * SOLAR_MASS,
            2.85885980666130812e-04 * SOLAR_MASS,
            4.36624404335156298e-05 * SOLAR_MASS,
            5.15138902046611451e-05 * SOLAR_MASS,
        },
    };
    var p: Vec4 = @splat(0.0);
    for (1..5) |i| {
        p += sys.vel[i] * @as(Vec4, @splat(sys.mass[i]));
    }
    sys.vel[0] = -p / @as(Vec4, @splat(SOLAR_MASS));
    return sys;
}

fn energy(sys: *const System) f64 {
    var e: f64 = 0.0;
    for (0..5) |i| {
        const v = sys.vel[i];
        e += 0.5 * sys.mass[i] * (v[0] * v[0] + v[1] * v[1] + v[2] * v[2]);
        for (i + 1..5) |j| {
            const d = sys.pos[i] - sys.pos[j];
            const dist = @sqrt(d[0] * d[0] + d[1] * d[1] + d[2] * d[2]);
            e -= (sys.mass[i] * sys.mass[j]) / dist;
        }
    }
    return e;
}

fn advanceN(sys: *System, n: usize) void {
    @setRuntimeSafety(false);
    const dt_v4: Vec4 = @splat(0.01);
    const dt_v2: Vec2 = @splat(0.01);
    const mass = sys.mass;
    var pos = sys.pos;
    var vel = sys.vel;

    for (0..n) |_| {
        var diffs: [10]Vec4 = undefined;
        var dsq: [10]f64 = undefined;
        inline for (PAIRS, 0..) |pr, k| {
            const d = pos[pr[0]] - pos[pr[1]];
            diffs[k] = d;
            dsq[k] = d[0] * d[0] + d[1] * d[1] + d[2] * d[2];
        }

        inline for (0..5) |g| {
            const k0 = g * 2;
            const k1 = k0 + 1;
            const d2: Vec2 = .{ dsq[k0], dsq[k1] };
            const mag2 = dt_v2 / (d2 * @sqrt(d2));

            const a0 = PAIRS[k0][0];
            const b0 = PAIRS[k0][1];
            const m0 = mag2[0];
            vel[a0] -= diffs[k0] * @as(Vec4, @splat(mass[b0] * m0));
            vel[b0] += diffs[k0] * @as(Vec4, @splat(mass[a0] * m0));

            const a1 = PAIRS[k1][0];
            const b1 = PAIRS[k1][1];
            const m1 = mag2[1];
            vel[a1] -= diffs[k1] * @as(Vec4, @splat(mass[b1] * m1));
            vel[b1] += diffs[k1] * @as(Vec4, @splat(mass[a1] * m1));
        }

        inline for (0..5) |i| {
            pos[i] += dt_v4 * vel[i];
        }
    }

    sys.pos = pos;
    sys.vel = vel;
}

pub fn main(init: std.process.Init.Minimal) !void {
    var args = init.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 1000 else 1000;

    var sys = initSystem();
    const e0 = energy(&sys);
    advanceN(&sys, n);
    const e1 = energy(&sys);

    var out_buf: [256]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(std.Io.Threaded.global_single_threaded.io(), &out_buf);
    try w.interface.print("{d:.9}\n{d:.9}\n", .{ e0, e1 });
    try w.interface.flush();
}
