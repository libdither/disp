const std = @import("std");

const Result = struct {
    checksum: i64,
    max_flips: i64,
};

fn fannkuch(allocator: std.mem.Allocator, n: usize) !Result {
    const perm1 = try allocator.alloc(usize, n);
    defer allocator.free(perm1);
    const perm = try allocator.alloc(usize, n);
    defer allocator.free(perm);
    const count = try allocator.alloc(usize, n);
    defer allocator.free(count);

    for (perm1, 0..) |*slot, i| slot.* = i;
    @memset(count, 0);

    var max_flips: i64 = 0;
    var checksum: i64 = 0;
    var sign: i64 = 1;
    var r: usize = n;

    while (true) {
        while (r > 1) {
            count[r - 1] = r;
            r -= 1;
        }

        @memcpy(perm, perm1);
        var flips: i64 = 0;
        while (perm[0] != 0) {
            std.mem.reverse(usize, perm[0 .. perm[0] + 1]);
            flips += 1;
        }

        max_flips = @max(max_flips, flips);
        checksum += sign * flips;
        sign = -sign;

        while (true) {
            if (r == n) {
                return .{ .checksum = checksum, .max_flips = max_flips };
            }
            std.mem.rotate(usize, perm1[0 .. r + 1], 1);
            count[r] -= 1;
            if (count[r] > 0) break;
            r += 1;
        }
    }
}

pub fn main(init: std.process.Init) !void {
    var n: usize = 7;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 7;
        }
    }

    const res = try fannkuch(init.gpa, n);
    var out_buf: [256]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &w.interface;
    try out.print("{d}\nPfannkuchen({d}) = {d}\n", .{ res.checksum, n, res.max_flips });
    try out.flush();
}
