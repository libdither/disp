const std = @import("std");

const PI: f64 = 3.141592653589793;
const SOLAR_MASS: f64 = 4.0 * PI * PI;
const DAYS_PER_YEAR: f64 = 365.24;

const Vec3 = struct {
    x: f64,
    y: f64,
    z: f64,

    fn sub(a: Vec3, b: Vec3) Vec3 {
        return .{ .x = a.x - b.x, .y = a.y - b.y, .z = a.z - b.z };
    }

    fn normSq(v: Vec3) f64 {
        return v.x * v.x + v.y * v.y + v.z * v.z;
    }

    fn addScaled(v: *Vec3, dir: Vec3, s: f64) void {
        v.x += dir.x * s;
        v.y += dir.y * s;
        v.z += dir.z * s;
    }

    fn addScaled2(v: *Vec3, dir: Vec3, s1: f64, s2: f64) void {
        v.x += (dir.x * s1) * s2;
        v.y += (dir.y * s1) * s2;
        v.z += (dir.z * s1) * s2;
    }

    fn subScaled2(v: *Vec3, dir: Vec3, s1: f64, s2: f64) void {
        v.x -= (dir.x * s1) * s2;
        v.y -= (dir.y * s1) * s2;
        v.z -= (dir.z * s1) * s2;
    }
};

const Body = struct {
    pos: Vec3,
    vel: Vec3,
    mass: f64,
};

fn solarSystem() [5]Body {
    return .{
        .{
            .pos = .{ .x = 0.0, .y = 0.0, .z = 0.0 },
            .vel = .{ .x = 0.0, .y = 0.0, .z = 0.0 },
            .mass = SOLAR_MASS,
        },
        .{
            .pos = .{ .x = 4.84143144246472090e+00, .y = -1.16032004402742839e+00, .z = -1.03622044471123109e-01 },
            .vel = .{
                .x = 1.66007664274403694e-03 * DAYS_PER_YEAR,
                .y = 7.69901118419740425e-03 * DAYS_PER_YEAR,
                .z = -6.90460016972063023e-05 * DAYS_PER_YEAR,
            },
            .mass = 9.54791938424326609e-04 * SOLAR_MASS,
        },
        .{
            .pos = .{ .x = 8.34336671824457987e+00, .y = 4.12479856412430479e+00, .z = -4.03523417114321381e-01 },
            .vel = .{
                .x = -2.76742510726862411e-03 * DAYS_PER_YEAR,
                .y = 4.99852801234917238e-03 * DAYS_PER_YEAR,
                .z = 2.30417297573763929e-05 * DAYS_PER_YEAR,
            },
            .mass = 2.85885980666130812e-04 * SOLAR_MASS,
        },
        .{
            .pos = .{ .x = 1.28943695621391310e+01, .y = -1.51111514016986312e+01, .z = -2.23307578892655734e-01 },
            .vel = .{
                .x = 2.96460137564761618e-03 * DAYS_PER_YEAR,
                .y = 2.37847173959480950e-03 * DAYS_PER_YEAR,
                .z = -2.96589568540237556e-05 * DAYS_PER_YEAR,
            },
            .mass = 4.36624404335156298e-05 * SOLAR_MASS,
        },
        .{
            .pos = .{ .x = 1.53796971148509165e+01, .y = -2.59193146099879641e+01, .z = 1.79258772950371181e-01 },
            .vel = .{
                .x = 2.68067772490389322e-03 * DAYS_PER_YEAR,
                .y = 1.62824170038242295e-03 * DAYS_PER_YEAR,
                .z = -9.51592254519715870e-05 * DAYS_PER_YEAR,
            },
            .mass = 5.15138902046611451e-05 * SOLAR_MASS,
        },
    };
}

fn offsetMomentum(bodies: *[5]Body) void {
    var p: Vec3 = .{ .x = 0.0, .y = 0.0, .z = 0.0 };
    for (bodies) |b| p.addScaled(b.vel, b.mass);
    bodies[0].vel = .{
        .x = -p.x / SOLAR_MASS,
        .y = -p.y / SOLAR_MASS,
        .z = -p.z / SOLAR_MASS,
    };
}

fn energy(bodies: *const [5]Body) f64 {
    var e: f64 = 0.0;
    for (bodies, 0..) |bi, i| {
        e += 0.5 * bi.mass * bi.vel.normSq();
        for (bodies[i + 1 ..]) |bj| {
            const d = bi.pos.sub(bj.pos);
            e -= (bi.mass * bj.mass) / @sqrt(d.normSq());
        }
    }
    return e;
}

fn advance(bodies: *[5]Body, dt: f64) void {
    for (bodies, 0..) |*bi, i| {
        for (bodies[i + 1 ..]) |*bj| {
            const d = bi.pos.sub(bj.pos);
            const dsq = d.normSq();
            const mag = dt / (dsq * @sqrt(dsq));
            bi.vel.subScaled2(d, bj.mass, mag);
            bj.vel.addScaled2(d, bi.mass, mag);
        }
    }
    for (bodies) |*b| {
        b.pos.x += dt * b.vel.x;
        b.pos.y += dt * b.vel.y;
        b.pos.z += dt * b.vel.z;
    }
}

pub fn main(init: std.process.Init.Minimal) !void {
    var n: usize = 1000;
    var args = init.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 1000;
        }
    }

    var bodies = solarSystem();
    offsetMomentum(&bodies);

    var out_buf: [256]u8 = undefined;
    const io = std.Io.Threaded.global_single_threaded.io();
    var w = std.Io.File.stdout().writerStreaming(io, &out_buf);
    const out = &w.interface;

    try out.print("{d:.9}\n", .{energy(&bodies)});
    for (0..n) |_| {
        advance(&bodies, 0.01);
    }
    try out.print("{d:.9}\n", .{energy(&bodies)});
    try out.flush();
}
