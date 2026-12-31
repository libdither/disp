const std = @import("std");
pub fn prefixLast(a: []const i64) i64 {
    var acc: i64 = 0;
    for (a) |v| acc += v;
    return acc;
}
