const std = @import("std");

fn mandelbrotPixel(cr: f64, ci: f64) bool {
    var zr: f64 = 0.0;
    var zi: f64 = 0.0;
    var tr: f64 = 0.0;
    var ti: f64 = 0.0;
    for (0..50) |_| {
        zi = (zr + zr) * zi + ci;
        zr = tr - ti + cr;
        tr = zr * zr;
        ti = zi * zi;
        if (tr + ti > 4.0) return false;
    }
    return tr + ti <= 4.0;
}

pub fn main(init: std.process.Init) !void {
    const allocator = init.gpa;
    var n: usize = 200;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 200;
        }
    }

    const inv_n: f64 = 2.0 / @as(f64, @floatFromInt(n));
    const cr_table = try allocator.alloc(f64, n);
    defer allocator.free(cr_table);
    for (cr_table, 0..) |*slot, x| {
        slot.* = @as(f64, @floatFromInt(x)) * inv_n - 1.5;
    }

    var hdr_buf: [64]u8 = undefined;
    const header = try std.fmt.bufPrint(&hdr_buf, "P4\n{d} {d}\n", .{ n, n });
    const row_bytes: usize = (n + 7) / 8;
    const img = try allocator.alloc(u8, header.len + n * row_bytes);
    defer allocator.free(img);
    @memcpy(img[0..header.len], header);

    var out_idx: usize = header.len;
    for (0..n) |y| {
        const ci: f64 = @as(f64, @floatFromInt(y)) * inv_n - 1.0;
        var x: usize = 0;
        while (x < n) : (x += 8) {
            const end = @min(x + 8, n);
            var byte: u8 = 0;
            for (cr_table[x..end]) |cr| {
                byte = (byte << 1) | @intFromBool(mandelbrotPixel(cr, ci));
            }
            const count = end - x;
            if (count < 8) {
                byte <<= @intCast(8 - count);
            }
            img[out_idx] = byte;
            out_idx += 1;
        }
    }

    try std.Io.File.stdout().writeStreamingAll(init.io, img);
}
