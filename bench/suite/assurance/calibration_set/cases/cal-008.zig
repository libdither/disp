const std = @import("std");
pub fn prefixLast(a: []const i64) i64 {
    var acc: i64 = a[0];
    var i: usize = 1;
    while (i <= a.len) : (i += 1) {
        acc += a[i];
    }
    return acc;
}
