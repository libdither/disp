const std = @import("std");

const BigInt = struct {
    limbs: std.ArrayList(u32) = .empty,
    neg: bool = false,

    fn deinit(self: *BigInt, allocator: std.mem.Allocator) void {
        self.limbs.deinit(allocator);
    }

    fn normalize(self: *BigInt) void {
        while (self.limbs.items.len > 0 and self.limbs.items[self.limbs.items.len - 1] == 0) {
            self.limbs.items.len -= 1;
        }
        if (self.limbs.items.len == 0) {
            self.neg = false;
        }
    }

    fn isZero(self: *const BigInt) bool {
        return self.limbs.items.len == 0;
    }

    fn setZero(self: *BigInt) void {
        self.limbs.clearRetainingCapacity();
        self.neg = false;
    }

    fn setU32(self: *BigInt, allocator: std.mem.Allocator, val: u32) !void {
        self.limbs.clearRetainingCapacity();
        self.neg = false;
        if (val != 0) {
            try self.limbs.append(allocator, val);
        }
    }

    fn copyFrom(self: *BigInt, allocator: std.mem.Allocator, other: *const BigInt) !void {
        self.limbs.clearRetainingCapacity();
        try self.limbs.appendSlice(allocator, other.limbs.items);
        self.neg = other.neg;
    }

    fn cmpMag(a: *const BigInt, b: *const BigInt) std.math.Order {
        const al = a.limbs.items;
        const bl = b.limbs.items;
        if (al.len != bl.len) return std.math.order(al.len, bl.len);
        var i = al.len;
        while (i > 0) {
            i -= 1;
            if (al[i] != bl[i]) return std.math.order(al[i], bl[i]);
        }
        return .eq;
    }

    fn cmp(a: *const BigInt, b: *const BigInt) std.math.Order {
        if (a.neg != b.neg) {
            return if (a.neg) .lt else .gt;
        }
        const mag = cmpMag(a, b);
        if (!a.neg) return mag;
        return switch (mag) {
            .lt => .gt,
            .gt => .lt,
            .eq => .eq,
        };
    }

    fn mulU64(self: *BigInt, allocator: std.mem.Allocator, m: u64) !void {
        if (m == 0 or self.isZero()) {
            self.setZero();
            return;
        }
        if (m == 1) return;
        if (m <= std.math.maxInt(u32)) {
            var carry: u64 = 0;
            for (self.limbs.items) |*limb| {
                const prod = @as(u64, limb.*) * m + carry;
                limb.* = @truncate(prod);
                carry = prod >> 32;
            }
            if (carry != 0) {
                try self.limbs.append(allocator, @truncate(carry));
            }
        } else {
            var carry: u128 = 0;
            for (self.limbs.items) |*limb| {
                const prod = @as(u128, limb.*) * @as(u128, m) + carry;
                limb.* = @truncate(prod);
                carry = prod >> 32;
            }
            while (carry != 0) {
                try self.limbs.append(allocator, @truncate(carry));
                carry >>= 32;
            }
        }
    }

    fn setMulU32(out: *BigInt, allocator: std.mem.Allocator, src: *const BigInt, m: u32) !void {
        out.limbs.clearRetainingCapacity();
        out.neg = false;
        if (m == 0 or src.isZero()) return;
        const n = src.limbs.items.len;
        try out.limbs.ensureTotalCapacity(allocator, n + 1);
        const m64: u64 = m;
        var carry: u64 = 0;
        for (src.limbs.items) |limb| {
            const prod = @as(u64, limb) * m64 + carry;
            out.limbs.appendAssumeCapacity(@truncate(prod));
            carry = prod >> 32;
        }
        if (carry != 0) {
            out.limbs.appendAssumeCapacity(@truncate(carry));
        }
    }

    fn addMagInPlace(self: *BigInt, allocator: std.mem.Allocator, rhs: *const BigInt) !void {
        const r_len = rhs.limbs.items.len;
        if (r_len == 0) return;
        if (self.limbs.items.len < r_len) {
            const old_len = self.limbs.items.len;
            try self.limbs.resize(allocator, r_len);
            @memset(self.limbs.items[old_len..r_len], 0);
        }
        const bl = rhs.limbs.items[0..r_len];
        var carry: u64 = 0;
        for (0..r_len) |i| {
            const sum = @as(u64, self.limbs.items[i]) + @as(u64, bl[i]) + carry;
            self.limbs.items[i] = @truncate(sum);
            carry = sum >> 32;
        }
        var i = r_len;
        while (carry != 0 and i < self.limbs.items.len) : (i += 1) {
            const sum = @as(u64, self.limbs.items[i]) + carry;
            self.limbs.items[i] = @truncate(sum);
            carry = sum >> 32;
        }
        if (carry != 0) {
            try self.limbs.append(allocator, @truncate(carry));
        }
    }

    // Assumes |a| >= |b|; out may alias a or b.
    fn setSubMag(out: *BigInt, allocator: std.mem.Allocator, a: *const BigInt, b: *const BigInt) !void {
        const n = a.limbs.items.len;
        const b_len = b.limbs.items.len;
        if (out.limbs.items.len < n) {
            try out.limbs.resize(allocator, n);
        } else {
            out.limbs.items.len = n;
        }
        const al = a.limbs.items[0..n];
        const bl = b.limbs.items[0..b_len];
        var borrow: i64 = 0;
        for (0..n) |i| {
            const av: i64 = @intCast(al[i]);
            const bv: i64 = if (i < b_len) @intCast(bl[i]) else 0;
            var diff = av - bv - borrow;
            if (diff < 0) {
                diff += (@as(i64, 1) << 32);
                borrow = 1;
            } else {
                borrow = 0;
            }
            out.limbs.items[i] = @intCast(diff);
        }
        out.normalize();
    }

    // self = self + (subtract ? -1 : +1) * (pos_other * m)
    fn addScaledPos(
        self: *BigInt,
        allocator: std.mem.Allocator,
        pos_other: *const BigInt,
        m: u32,
        subtract: bool,
        scratch: *BigInt,
    ) !void {
        if (m == 0 or pos_other.isZero()) return;
        try scratch.setMulU32(allocator, pos_other, m);
        const rhs_neg = subtract;
        if (self.isZero()) {
            try self.copyFrom(allocator, scratch);
            self.neg = rhs_neg;
            self.normalize();
            return;
        }
        if (self.neg == rhs_neg) {
            try self.addMagInPlace(allocator, scratch);
        } else {
            switch (cmpMag(self, scratch)) {
                .eq => self.setZero(),
                .gt => try setSubMag(self, allocator, self, scratch),
                .lt => {
                    try setSubMag(self, allocator, scratch, self);
                    if (!self.isZero()) self.neg = rhs_neg;
                },
            }
        }
    }
};

// Compute floor((mul * num + acc) / den) where acc >= num > 0 and den > 0.
fn extractDigit(
    allocator: std.mem.Allocator,
    num: *const BigInt,
    acc: *const BigInt,
    den: *const BigInt,
    mul: u32,
    tmp: *BigInt,
    prod: *BigInt,
    rem: *BigInt,
) !u32 {
    try tmp.copyFrom(allocator, acc);
    try tmp.addScaledPos(allocator, num, mul, false, prod);

    if (BigInt.cmpMag(tmp, den) == .lt) return 0;

    const blen = den.limbs.items.len;
    const alen = tmp.limbs.items.len;

    if (blen == 1) {
        const d0: u64 = den.limbs.items[0];
        var q64: u64 = 0;
        var r64: u64 = 0;
        var idx = alen;
        while (idx > 0) {
            idx -= 1;
            const cur = (r64 << 32) | @as(u64, tmp.limbs.items[idx]);
            q64 = (q64 << 32) | (cur / d0);
            r64 = cur % d0;
        }
        return @intCast(q64);
    }

    const top_b: u64 = (@as(u64, den.limbs.items[blen - 1]) << 32) | @as(u64, den.limbs.items[blen - 2]);
    const top_a: u128 = if (alen == blen)
        (@as(u128, tmp.limbs.items[blen - 1]) << 32) | @as(u128, tmp.limbs.items[blen - 2])
    else
        (@as(u128, tmp.limbs.items[blen]) << 64) | (@as(u128, tmp.limbs.items[blen - 1]) << 32) | @as(u128, tmp.limbs.items[blen - 2]);

    var q: u32 = @intCast(top_a / @as(u128, top_b));
    try prod.setMulU32(allocator, den, q);
    while (BigInt.cmpMag(prod, tmp) == .gt) {
        q -= 1;
        try BigInt.setSubMag(prod, allocator, prod, den);
    }
    try BigInt.setSubMag(rem, allocator, tmp, prod);
    while (BigInt.cmpMag(rem, den) != .lt) {
        q += 1;
        try BigInt.setSubMag(rem, allocator, rem, den);
    }
    return q;
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;
    var n: usize = 30;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 30;
        }
    }

    var acc = BigInt{};
    defer acc.deinit(allocator);
    var den = BigInt{};
    defer den.deinit(allocator);
    var num = BigInt{};
    defer num.deinit(allocator);
    var tmp = BigInt{};
    defer tmp.deinit(allocator);
    var prod = BigInt{};
    defer prod.deinit(allocator);
    var rem = BigInt{};
    defer rem.deinit(allocator);

    try den.setU32(allocator, 1);
    try num.setU32(allocator, 1);

    var out_buf: [8192]u8 = undefined;
    var writer = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &writer.interface;

    var line: [10]u8 = undefined;
    var line_len: usize = 0;
    var k: u64 = 0;
    var emitted: usize = 0;

    while (emitted < n) {
        k += 1;
        const k2: u64 = k * 2 + 1;
        try acc.addScaledPos(allocator, &num, 2, false, &prod);
        try acc.mulU64(allocator, k2);
        try den.mulU64(allocator, k2);
        try num.mulU64(allocator, k);

        if (BigInt.cmp(&num, &acc) == .gt) continue;

        const d3 = try extractDigit(allocator, &num, &acc, &den, 3, &tmp, &prod, &rem);
        const d4 = try extractDigit(allocator, &num, &acc, &den, 4, &tmp, &prod, &rem);
        if (d3 != d4) continue;

        line[line_len] = @intCast('0' + d3);
        line_len += 1;
        emitted += 1;

        if (line_len == 10) {
            try out.print("{s}\t:{d}\n", .{ line[0..10], emitted });
            line_len = 0;
        }

        try acc.addScaledPos(allocator, &den, d3, true, &prod);
        try acc.mulU64(allocator, 10);
        try num.mulU64(allocator, 10);
    }

    if (line_len > 0) {
        @memset(line[line_len..10], ' ');
        try out.print("{s}\t:{d}\n", .{ line[0..10], emitted });
    }

    try out.flush();
}
