const std = @import("std");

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
    const row_bytes: usize = (n / 8) + @intFromBool((n % 8) != 0);
    const row = try allocator.alloc(u8, row_bytes);
    defer allocator.free(row);

    var out_buf: [8192]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &w.interface;
    try out.print("P4\n{d} {d}\n", .{ n, n });

    for (0..n) |y| {
        const ci: f64 = @as(f64, @floatFromInt(y)) * inv_n - 1.0;
        var byte: u8 = 0;
        var bit_num: u4 = 0;
        var col_idx: usize = 0;

        for (0..n) |x| {
            const cr: f64 = @as(f64, @floatFromInt(x)) * inv_n - 1.5;
            var zr: f64 = 0.0;
            var zi: f64 = 0.0;
            var tr: f64 = 0.0;
            var ti: f64 = 0.0;

            var iter: usize = 0;
            while (iter < 50) : (iter += 1) {
                zi = (zr + zr) * zi + ci;
                zr = tr - ti + cr;
                tr = zr * zr;
                ti = zi * zi;
                if (tr + ti > 4.0) break;
            }

            byte <<= 1;
            if (tr + ti <= 4.0) {
                byte |= 1;
            }
            bit_num += 1;

            if (bit_num == 8) {
                row[col_idx] = byte;
                col_idx += 1;
                byte = 0;
                bit_num = 0;
            }
        }

        if (bit_num > 0) {
            row[col_idx] = byte << @intCast(8 - bit_num);
        }
        try out.writeAll(row);
    }

    try out.flush();
}
