const std = @import("std");

const Vec4 = @Vector(4, f64);

fn mandel8(cr_ptr: [*]const f64, ci_s: f64) u8 {
    @setRuntimeSafety(false);
    const cr0: Vec4 = cr_ptr[0..4].*;
    const cr1: Vec4 = cr_ptr[4..8].*;
    const ci: Vec4 = @splat(ci_s);
    const four: Vec4 = @splat(4.0);
    var zr0: Vec4 = cr0;
    var zi0: Vec4 = ci;
    var zr1: Vec4 = cr1;
    var zi1: Vec4 = ci;
    var tr0 = zr0 * zr0;
    var ti0 = zi0 * zi0;
    var tr1 = zr1 * zr1;
    var ti1 = zi1 * zi1;

    // 49 remaining iterations (iter 0 already initialized zr=cr, zi=ci), checked every 7 steps.
    var outer: usize = 0;
    while (outer < 7) : (outer += 1) {
        if (!@reduce(.Or, (tr0 + ti0 <= four) | (tr1 + ti1 <= four))) return 0;
        inline for (0..7) |_| {
            zi0 = (zr0 + zr0) * zi0 + ci;
            zr0 = tr0 - ti0 + cr0;
            tr0 = zr0 * zr0;
            ti0 = zi0 * zi0;

            zi1 = (zr1 + zr1) * zi1 + ci;
            zr1 = tr1 - ti1 + cr1;
            tr1 = zr1 * zr1;
            ti1 = zi1 * zi1;
        }
    }

    const m0 = tr0 + ti0 <= four;
    const m1 = tr1 + ti1 <= four;
    var byte: u8 = 0;
    inline for (0..4) |k| {
        if (m0[k]) byte |= @as(u8, 1) << @intCast(7 - k);
        if (m1[k]) byte |= @as(u8, 1) << @intCast(3 - k);
    }
    return byte;
}

fn renderRange(img: []u8, cr_table: []const f64, n: usize, row_bytes: usize, inv_n: f64, y0: usize, y1: usize) void {
    @setRuntimeSafety(false);
    const full_bytes = n / 8;
    const rem_bits = n % 8;
    const mask: u8 = if (rem_bits == 0) 0xFF else @as(u8, 0xFF) << @intCast(8 - rem_bits);

    for (y0..y1) |y| {
        const ci = @as(f64, @floatFromInt(y)) * inv_n - 1.0;
        const row = img[y * row_bytes .. (y + 1) * row_bytes];
        for (0..full_bytes) |bx| {
            row[bx] = mandel8(cr_table.ptr + bx * 8, ci);
        }
        if (rem_bits > 0) {
            row[full_bytes] = mandel8(cr_table.ptr + full_bytes * 8, ci) & mask;
        }
    }
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 200 else 200;

    const inv_n = 2.0 / @as(f64, @floatFromInt(n));
    const row_bytes = (n + 7) / 8;
    const padded_n = row_bytes * 8;

    const cr_table = try allocator.alloc(f64, padded_n);
    defer allocator.free(cr_table);
    for (0..n) |x| cr_table[x] = @as(f64, @floatFromInt(x)) * inv_n - 1.5;
    for (n..padded_n) |x| cr_table[x] = 4.0;

    var hdr_buf: [64]u8 = undefined;
    const hdr = try std.fmt.bufPrint(&hdr_buf, "P4\n{d} {d}\n", .{ n, n });
    const total = try allocator.alloc(u8, hdr.len + n * row_bytes);
    defer allocator.free(total);
    @memcpy(total[0..hdr.len], hdr);
    const pixels = total[hdr.len..];

    const cpus = @min(std.Thread.getCpuCount() catch 1, 16);
    if (n >= 64 and cpus > 1) {
        const n_threads = @min(cpus, n / 16);
        var threads: [16]std.Thread = undefined;
        var spawned: usize = 0;
        for (0..n_threads) |t| {
            const y0 = (n * t) / n_threads;
            const y1 = (n * (t + 1)) / n_threads;
            if (t + 1 == n_threads) {
                renderRange(pixels, cr_table, n, row_bytes, inv_n, y0, y1);
            } else {
                threads[spawned] = try std.Thread.spawn(.{}, renderRange, .{ pixels, cr_table, n, row_bytes, inv_n, y0, y1 });
                spawned += 1;
            }
        }
        for (threads[0..spawned]) |th| th.join();
    } else {
        renderRange(pixels, cr_table, n, row_bytes, inv_n, 0, n);
    }

    try std.Io.File.stdout().writeStreamingAll(init.io, total);
}
