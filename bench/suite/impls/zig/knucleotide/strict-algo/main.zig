const std = @import("std");

const EMPTY_KEY: u64 = std.math.maxInt(u64);
const BASES = [4]u8{ 'A', 'C', 'G', 'T' };
const QUERIES = [_][]const u8{
    "GGT",
    "GGTA",
    "GGTATT",
    "GGTATTTTAATT",
    "GGTATTTTAATTTATAGT",
};

const KmerTable = struct {
    keys: []u64,
    vals: []u64,
    mask: usize,
    len: usize,

    fn init(allocator: std.mem.Allocator, cap: usize) !KmerTable {
        const keys = try allocator.alloc(u64, cap);
        errdefer allocator.free(keys);
        const vals = try allocator.alloc(u64, cap);
        @memset(keys, EMPTY_KEY);
        return .{
            .keys = keys,
            .vals = vals,
            .mask = cap - 1,
            .len = 0,
        };
    }

    fn deinit(self: *KmerTable, allocator: std.mem.Allocator) void {
        allocator.free(self.keys);
        allocator.free(self.vals);
    }

    inline fn hashKey(key: u64) usize {
        var x = key;
        x = (x ^ (x >> 30)) *% 0xBF58476D1CE4E5B9;
        x = (x ^ (x >> 27)) *% 0x94D049BB133111EB;
        x ^= x >> 31;
        return @truncate(x);
    }

    fn grow(self: *KmerTable, allocator: std.mem.Allocator) !void {
        const new_cap = self.keys.len * 2;
        var next = try KmerTable.init(allocator, new_cap);
        for (self.keys, self.vals) |k, v| {
            if (k == EMPTY_KEY) continue;
            var idx = hashKey(k) & next.mask;
            while (next.keys[idx] != EMPTY_KEY) {
                idx = (idx + 1) & next.mask;
            }
            next.keys[idx] = k;
            next.vals[idx] = v;
            next.len += 1;
        }
        self.deinit(allocator);
        self.* = next;
    }

    fn inc(self: *KmerTable, allocator: std.mem.Allocator, key: u64) !void {
        if ((self.len + 1) * 10 >= self.keys.len * 7) {
            try self.grow(allocator);
        }
        var idx = hashKey(key) & self.mask;
        while (true) {
            const cur = self.keys[idx];
            if (cur == key) {
                self.vals[idx] += 1;
                return;
            }
            if (cur == EMPTY_KEY) {
                self.keys[idx] = key;
                self.vals[idx] = 1;
                self.len += 1;
                return;
            }
            idx = (idx + 1) & self.mask;
        }
    }

    fn get(self: *const KmerTable, key: u64) u64 {
        var idx = hashKey(key) & self.mask;
        while (true) {
            const cur = self.keys[idx];
            if (cur == key) return self.vals[idx];
            if (cur == EMPTY_KEY) return 0;
            idx = (idx + 1) & self.mask;
        }
    }
};

const FreqEntry = struct {
    code: u8,
    cnt: u64,
};

fn freqLessThan(_: void, a: FreqEntry, b: FreqEntry) bool {
    if (a.cnt != b.cnt) return a.cnt > b.cnt;
    return a.code < b.code;
}

fn writePct(out: *std.Io.Writer, cnt: u64, total: u64) !void {
    const val = (200_000 * cnt + total) / (2 * total);
    try out.print("{d}.{d:0>3}\n", .{ val / 1000, val % 1000 });
}

fn encodeBase(ch: u8) ?u8 {
    return switch (ch) {
        'A', 'a' => 0,
        'C', 'c' => 1,
        'G', 'g' => 2,
        'T', 't' => 3,
        else => null,
    };
}

fn packPattern(pat: []const u8) u64 {
    var acc: u64 = 0;
    for (pat) |ch| {
        acc = (acc << 2) | encodeBase(ch).?;
    }
    return acc;
}

fn countKmer(allocator: std.mem.Allocator, seq: []const u8, pat: []const u8) !u64 {
    const k = pat.len;
    if (seq.len < k) return 0;

    const max_possible: usize = if (k <= 9) (@as(usize, 1) << @intCast(2 * k)) else seq.len;
    const raw_cap = @max(@as(usize, 128), @min(max_possible, seq.len) * 2);
    const init_cap = std.math.ceilPowerOfTwo(usize, @min(raw_cap, @as(usize, 1) << 20)) catch (@as(usize, 1) << 20);

    var table = try KmerTable.init(allocator, init_cap);
    defer table.deinit(allocator);

    const mask: u64 = (@as(u64, 1) << @intCast(2 * k)) - 1;
    var win: u64 = 0;
    for (0..k - 1) |i| {
        win = (win << 2) | seq[i];
    }
    for (k - 1..seq.len) |i| {
        win = ((win << 2) | seq[i]) & mask;
        try table.inc(allocator, win);
    }
    return table.get(packPattern(pat));
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;

    var in_buf: [65536]u8 = undefined;
    var reader = std.Io.File.stdin().readerStreaming(init.io, &in_buf);
    const data = try reader.interface.allocRemaining(allocator, .unlimited);
    defer allocator.free(data);

    var seq: std.ArrayList(u8) = .empty;
    defer seq.deinit(allocator);

    var collecting = false;
    var pos: usize = 0;
    while (pos < data.len) {
        const line_end = if (std.mem.indexOfScalarPos(u8, data, pos, '\n')) |nl| nl else data.len;
        const line = data[pos..line_end];
        pos = if (line_end < data.len) line_end + 1 else data.len;

        if (line.len > 0 and line[0] == '>') {
            if (collecting) break;
            if (std.mem.startsWith(u8, line, ">THREE")) {
                collecting = true;
            }
            continue;
        }
        if (collecting) {
            for (line) |ch| {
                if (encodeBase(ch)) |code| {
                    try seq.append(allocator, code);
                }
            }
        }
    }

    var out_buf: [4096]u8 = undefined;
    var writer = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &writer.interface;

    // 1-mers
    var c1 = [_]u64{ 0, 0, 0, 0 };
    for (seq.items) |b| {
        c1[b] += 1;
    }
    var e1: [4]FreqEntry = undefined;
    for (0..4) |i| {
        e1[i] = .{ .code = @intCast(i), .cnt = c1[i] };
    }
    std.mem.sort(FreqEntry, &e1, {}, freqLessThan);
    const denom1: u64 = if (seq.items.len > 0) seq.items.len else 1;
    for (e1) |e| {
        try out.writeByte(BASES[e.code]);
        try out.writeByte(' ');
        try writePct(out, e.cnt, denom1);
    }
    try out.writeByte('\n');

    // 2-mers
    var c2: [16]u64 = @splat(0);
    if (seq.items.len >= 2) {
        for (0..seq.items.len - 1) |i| {
            c2[(@as(usize, seq.items[i]) << 2) | @as(usize, seq.items[i + 1])] += 1;
        }
    }
    var e2: [16]FreqEntry = undefined;
    for (0..16) |i| {
        e2[i] = .{ .code = @intCast(i), .cnt = c2[i] };
    }
    std.mem.sort(FreqEntry, &e2, {}, freqLessThan);
    const denom2: u64 = if (seq.items.len > 1) seq.items.len - 1 else 1;
    for (e2) |e| {
        try out.writeByte(BASES[e.code >> 2]);
        try out.writeByte(BASES[e.code & 3]);
        try out.writeByte(' ');
        try writePct(out, e.cnt, denom2);
    }
    try out.writeByte('\n');

    // Queries
    for (QUERIES) |q| {
        const cnt = try countKmer(allocator, seq.items, q);
        try out.print("{d}\t{s}\n", .{ cnt, q });
    }

    try out.flush();
}
