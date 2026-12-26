const std = @import("std");

inline fn evalA(i: usize, j: usize) f64 {
    const iu: u64 = @intCast(i);
    const ju: u64 = @intCast(j);
    const ij = iu + ju;
    const denom = (ij * (ij + 1)) / 2 + iu + 1;
    return 1.0 / @as(f64, @floatFromInt(denom));
}

fn mulAv(u: []const f64, out: []f64) void {
    const n = u.len;
    for (0..n) |i| {
        var s: f64 = 0.0;
        for (0..n) |j| {
            s += evalA(i, j) * u[j];
        }
        out[i] = s;
    }
}

fn mulAtv(u: []const f64, out: []f64) void {
    const n = u.len;
    for (0..n) |i| {
        var s: f64 = 0.0;
        for (0..n) |j| {
            s += evalA(j, i) * u[j];
        }
        out[i] = s;
    }
}

fn mulAtAv(u: []const f64, tmp: []f64, out: []f64) void {
    mulAv(u, tmp);
    mulAtv(tmp, out);
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;
    var n: usize = 100;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 100;
        }
    }

    const u = try allocator.alloc(f64, n);
    defer allocator.free(u);
    const v = try allocator.alloc(f64, n);
    defer allocator.free(v);
    const tmp = try allocator.alloc(f64, n);
    defer allocator.free(tmp);

    @memset(u, 1.0);
    @memset(v, 0.0);

    for (0..10) |_| {
        mulAtAv(u, tmp, v);
        mulAtAv(v, tmp, u);
    }

    var vBv: f64 = 0.0;
    var vv: f64 = 0.0;
    for (0..n) |i| {
        vBv += u[i] * v[i];
        vv += v[i] * v[i];
    }

    var out_buf: [256]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &w.interface;
    try out.print("{d:.9}\n", .{@sqrt(vBv / vv)});
    try out.flush();
}
