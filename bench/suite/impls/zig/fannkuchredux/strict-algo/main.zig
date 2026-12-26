const std = @import("std");

pub fn main(init: std.process.Init) !void {
    const allocator = init.gpa;
    var n: usize = 7;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 7;
        }
    }

    const perm1 = try allocator.alloc(usize, n);
    defer allocator.free(perm1);
    const perm = try allocator.alloc(usize, n);
    defer allocator.free(perm);
    const count = try allocator.alloc(usize, n);
    defer allocator.free(count);

    for (0..n) |i| {
        perm1[i] = i;
        perm[i] = 0;
        count[i] = 0;
    }

    var max_flips: i64 = 0;
    var checksum: i64 = 0;
    var perm_count: u64 = 0;
    var r: usize = n;

    while (true) {
        while (r != 1) {
            count[r - 1] = r;
            r -= 1;
        }

        for (0..n) |i| {
            perm[i] = perm1[i];
        }

        var flips: i64 = 0;
        var k = perm[0];
        while (k != 0) {
            var lo: usize = 0;
            var hi: usize = k;
            while (lo < hi) {
                const tmp = perm[lo];
                perm[lo] = perm[hi];
                perm[hi] = tmp;
                lo += 1;
                hi -= 1;
            }
            flips += 1;
            k = perm[0];
        }

        if (flips > max_flips) {
            max_flips = flips;
        }
        if ((perm_count & 1) == 0) {
            checksum += flips;
        } else {
            checksum -= flips;
        }
        perm_count += 1;

        while (true) {
            if (r == n) {
                var out_buf: [256]u8 = undefined;
                var w = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
                const out = &w.interface;
                try out.print("{d}\nPfannkuchen({d}) = {d}\n", .{ checksum, n, max_flips });
                try out.flush();
                return;
            }
            const perm0 = perm1[0];
            var i: usize = 0;
            while (i < r) : (i += 1) {
                perm1[i] = perm1[i + 1];
            }
            perm1[r] = perm0;
            count[r] -= 1;
            if (count[r] > 0) break;
            r += 1;
        }
    }
}
