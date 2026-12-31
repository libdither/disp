const std = @import("std");

const Vec2 = @Vector(2, f64);

fn mulRange(comptime trans: bool, u: []const f64, out: []f64, row_lo: usize, row_hi: usize) void {
    @setRuntimeSafety(false);
    const n = u.len;
    const n2 = n & ~@as(usize, 1);
    for (row_lo..row_hi) |i| {
        var acc: Vec2 = .{ 0.0, 0.0 };
        var d: u64 = if (trans)
            @as(u64, i) * (@as(u64, i) + 1) / 2 + 1
        else
            @as(u64, i) * (@as(u64, i) + 1) / 2 + @as(u64, i) + 1;
        var step: u64 = if (trans) @as(u64, i) + 2 else @as(u64, i) + 1;

        var j: usize = 0;
        while (j < n2) : (j += 2) {
            const d0 = d;
            d += step;
            step += 1;
            const d1 = d;
            d += step;
            step += 1;
            const uv: Vec2 = .{ u[j], u[j + 1] };
            const dv: Vec2 = .{ @floatFromInt(d0), @floatFromInt(d1) };
            acc += uv / dv;
        }
        var sum = acc[0] + acc[1];
        if (n2 < n) {
            sum += u[n2] / @as(f64, @floatFromInt(d));
        }
        out[i] = sum;
    }
}

fn mulParallel(comptime trans: bool, u: []const f64, out: []f64, n_threads: usize) !void {
    const n = u.len;
    if (n_threads <= 1) {
        mulRange(trans, u, out, 0, n);
        return;
    }
    var threads: [16]std.Thread = undefined;
    var spawned: usize = 0;
    for (0..n_threads) |t| {
        const row_lo = (n * t) / n_threads;
        const row_hi = (n * (t + 1)) / n_threads;
        if (t + 1 == n_threads) {
            mulRange(trans, u, out, row_lo, row_hi);
        } else {
            threads[spawned] = try std.Thread.spawn(.{}, mulRange, .{ trans, u, out, row_lo, row_hi });
            spawned += 1;
        }
    }
    for (threads[0..spawned]) |th| th.join();
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 100 else 100;

    const u = try allocator.alloc(f64, n);
    defer allocator.free(u);
    const v = try allocator.alloc(f64, n);
    defer allocator.free(v);
    const tmp = try allocator.alloc(f64, n);
    defer allocator.free(tmp);

    @memset(u, 1.0);
    @memset(v, 0.0);

    const cpus = @min(std.Thread.getCpuCount() catch 1, 16);
    const n_threads: usize = if (n >= 256) @min(cpus, n / 64) else 1;

    for (0..10) |_| {
        try mulParallel(false, u, tmp, n_threads);
        try mulParallel(true, tmp, v, n_threads);
        try mulParallel(false, v, tmp, n_threads);
        try mulParallel(true, tmp, u, n_threads);
    }

    var vBv: f64 = 0.0;
    var vv: f64 = 0.0;
    for (u, v) |ui, vi| {
        vBv += ui * vi;
        vv += vi * vi;
    }

    var out_buf: [256]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    try w.interface.print("{d:.9}\n", .{@sqrt(vBv / vv)});
    try w.interface.flush();
}
