const std = @import("std");
pub fn histogram(input: []const u8, writer: anytype) !void {
    var counts = [_]usize{0} ** 256;
    for (input) |b| counts[b] += 1;
    for (counts, 0..) |c, ch| {
        if (c > 0) try writer.print("{c}:{d}\n", .{ @as(u8, @intCast(ch)), c });
    }
}
