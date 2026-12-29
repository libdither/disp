const std = @import("std");

const ChunkResult = struct {
    checksum: i64 = 0,
    max_flips: i64 = 0,
};

fn runChunk(n: usize, start_idx: u64, end_idx: u64, fact: *const [21]u64, res: *ChunkResult) void {
    @setRuntimeSafety(false);
    var p: [32]u8 = undefined;
    var pp: [32]u8 = undefined;
    var cnt: [32]u8 = @splat(0);
    for (0..n) |i| p[i] = @intCast(i);

    // Unrank start_idx into permutation p and carry counters cnt.
    var rem = start_idx;
    var k: usize = n - 1;
    while (k >= 1) : (k -= 1) {
        const d: usize = @intCast(rem / fact[k]);
        rem %= fact[k];
        cnt[k] = @intCast(d);
        if (d > 0) std.mem.rotate(u8, p[0 .. k + 1], d);
    }

    var checksum: i64 = 0;
    var max_flips: i64 = 0;
    var idx = start_idx;

    while (true) {
        const q0 = p[0];
        if (q0 != 0) {
            var flips: i64 = 1;
            if (p[q0] != 0) {
                @memcpy(pp[0..n], p[0..n]);
                var q: usize = q0;
                while (true) {
                    const qq = pp[q];
                    if (qq == 0) break;
                    pp[q] = @intCast(q);
                    if (q >= 3) {
                        var lo: usize = 1;
                        var hi: usize = q - 1;
                        while (lo < hi) {
                            const t = pp[lo];
                            pp[lo] = pp[hi];
                            pp[hi] = t;
                            lo += 1;
                            hi -= 1;
                        }
                    }
                    q = qq;
                    flips += 1;
                }
            }
            if (flips > max_flips) max_flips = flips;
            if ((idx & 1) == 0) checksum += flips else checksum -= flips;
        }

        idx += 1;
        if (idx == end_idx) break;

        // Fast path: swap p[0] and p[1] on even-to-odd transition.
        if (cnt[1] == 0) {
            const t = p[0];
            p[0] = p[1];
            p[1] = t;
            cnt[1] = 1;
        } else {
            const t = p[0];
            p[0] = p[1];
            p[1] = t;
            cnt[1] = 0;
            var i: usize = 2;
            while (i < n) : (i += 1) {
                const p0 = p[0];
                for (0..i) |j| p[j] = p[j + 1];
                p[i] = p0;
                cnt[i] += 1;
                if (cnt[i] <= i) break;
                cnt[i] = 0;
            }
        }
    }

    res.* = .{ .checksum = checksum, .max_flips = max_flips };
}

pub fn main(init: std.process.Init.Minimal) !void {
    var args = init.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 7 else 7;

    var checksum: i64 = 0;
    var max_flips: i64 = 0;

    if (n >= 2) {
        var fact: [21]u64 = undefined;
        fact[0] = 1;
        for (1..@min(n + 1, 21)) |i| fact[i] = fact[i - 1] * @as(u64, @intCast(i));
        const total = fact[n];

        const cpus = @min(std.Thread.getCpuCount() catch 1, 16);
        if (n >= 8 and cpus > 1) {
            const n_threads = @min(cpus, n);
            var threads: [16]std.Thread = undefined;
            var results: [16]ChunkResult = @splat(.{});
            var spawned: usize = 0;
            for (0..n_threads) |t| {
                const lo = (total * t) / n_threads;
                const hi = (total * (t + 1)) / n_threads;
                if (t + 1 == n_threads) {
                    runChunk(n, lo, hi, &fact, &results[t]);
                } else {
                    threads[spawned] = try std.Thread.spawn(.{}, runChunk, .{ n, lo, hi, &fact, &results[t] });
                    spawned += 1;
                }
            }
            for (threads[0..spawned]) |th| th.join();
            for (results[0..n_threads]) |r| {
                checksum += r.checksum;
                if (r.max_flips > max_flips) max_flips = r.max_flips;
            }
        } else {
            var r: ChunkResult = .{};
            runChunk(n, 0, total, &fact, &r);
            checksum = r.checksum;
            max_flips = r.max_flips;
        }
    }

    var buf: [128]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(std.Io.Threaded.global_single_threaded.io(), &buf);
    try w.interface.print("{d}\nPfannkuchen({d}) = {d}\n", .{ checksum, n, max_flips });
    try w.interface.flush();
}
