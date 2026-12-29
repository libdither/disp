const std = @import("std");

const LINE_LEN: usize = 60;
const IM: u32 = 139968;
const IA: u32 = 3877;
const IC: u32 = 29573;
const IM_F64: f64 = 139968.0;

const ALU =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" ++
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" ++
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" ++
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

fn fillLut(lut: *[IM]u8, chars: []const u8, probs: []const f64) void {
    @setRuntimeSafety(false);
    var cum: f64 = 0.0;
    var prev: usize = 0;
    for (chars, probs, 0..) |ch, p, idx| {
        cum += p;
        const end: usize = if (idx + 1 == chars.len) IM else blk: {
            var lim: usize = @intFromFloat(cum * IM_F64);
            while (lim < IM and (@as(f64, @floatFromInt(lim)) / IM_F64) < cum) lim += 1;
            while (lim > 0 and (@as(f64, @floatFromInt(lim - 1)) / IM_F64) >= cum) lim -= 1;
            break :blk @min(IM, lim);
        };
        if (end > prev) {
            @memset(lut[prev..end], ch);
            prev = end;
        }
    }
}

const BufOut = struct {
    io: std.Io,
    file: std.Io.File,
    buf: [262144]u8 = undefined,
    len: usize = 0,

    fn flush(self: *BufOut) !void {
        if (self.len > 0) {
            try self.file.writeStreamingAll(self.io, self.buf[0..self.len]);
            self.len = 0;
        }
    }

    inline fn ensure(self: *BufOut, need: usize) !void {
        if (self.len + need > self.buf.len) try self.flush();
    }

    fn writeSlice(self: *BufOut, s: []const u8) !void {
        try self.ensure(s.len);
        @memcpy(self.buf[self.len .. self.len + s.len], s);
        self.len += s.len;
    }
};

fn repeatFasta(out: *BufOut, count: usize) !void {
    @setRuntimeSafety(false);
    // Pre-build a full period of ALU wrapped at 60-byte lines: 287 lines * 61 bytes = 17507 bytes.
    const ext = ALU ++ ALU[0..LINE_LEN];
    var period_buf: [ALU.len * (LINE_LEN + 1)]u8 = undefined;
    var pos: usize = 0;
    var off: usize = 0;
    for (0..ALU.len) |_| {
        @memcpy(period_buf[off .. off + LINE_LEN], ext[pos .. pos + LINE_LEN]);
        period_buf[off + LINE_LEN] = '\n';
        off += LINE_LEN + 1;
        pos = (pos + LINE_LEN) % ALU.len;
    }

    const period_chars = ALU.len * LINE_LEN;
    var rem = count;
    while (rem >= period_chars) {
        try out.writeSlice(&period_buf);
        rem -= period_chars;
    }
    pos = 0;
    while (rem >= LINE_LEN) {
        try out.ensure(LINE_LEN + 1);
        @memcpy(out.buf[out.len .. out.len + LINE_LEN], ext[pos .. pos + LINE_LEN]);
        out.buf[out.len + LINE_LEN] = '\n';
        out.len += LINE_LEN + 1;
        pos += LINE_LEN;
        if (pos >= ALU.len) pos -= ALU.len;
        rem -= LINE_LEN;
    }
    if (rem > 0) {
        try out.ensure(rem + 1);
        @memcpy(out.buf[out.len .. out.len + rem], ext[pos .. pos + rem]);
        out.buf[out.len + rem] = '\n';
        out.len += rem + 1;
    }
}

fn randomFasta(out: *BufOut, lut: *const [IM]u8, count: usize, seed: *u32) !void {
    @setRuntimeSafety(false);
    var s = seed.*;
    var rem = count;
    while (rem >= LINE_LEN) {
        try out.ensure(LINE_LEN + 1);
        const dst = out.buf[out.len..];
        var i: usize = 0;
        while (i < LINE_LEN) : (i += 4) {
            s = (s * IA + IC) % IM;
            dst[i] = lut[s];
            s = (s * IA + IC) % IM;
            dst[i + 1] = lut[s];
            s = (s * IA + IC) % IM;
            dst[i + 2] = lut[s];
            s = (s * IA + IC) % IM;
            dst[i + 3] = lut[s];
        }
        dst[LINE_LEN] = '\n';
        out.len += LINE_LEN + 1;
        rem -= LINE_LEN;
    }
    if (rem > 0) {
        try out.ensure(rem + 1);
        const dst = out.buf[out.len..];
        for (0..rem) |i| {
            s = (s * IA + IC) % IM;
            dst[i] = lut[s];
        }
        dst[rem] = '\n';
        out.len += rem + 1;
    }
    seed.* = s;
}

pub fn main(init: std.process.Init.Minimal) !void {
    var args = init.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 1000 else 1000;

    var iub_lut: [IM]u8 = undefined;
    const iub_p = [_]f64{ 0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02 };
    fillLut(&iub_lut, "acgtBDHKMNRSVWY", &iub_p);

    var hs_lut: [IM]u8 = undefined;
    const hs_p = [_]f64{ 0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008 };
    fillLut(&hs_lut, "acgt", &hs_p);

    var out = BufOut{
        .io = std.Io.Threaded.global_single_threaded.io(),
        .file = std.Io.File.stdout(),
    };
    var seed: u32 = 42;

    try out.writeSlice(">ONE Homo sapiens alu\n");
    try repeatFasta(&out, 2 * n);
    try out.writeSlice(">TWO IUB ambiguity codes\n");
    try randomFasta(&out, &iub_lut, 3 * n, &seed);
    try out.writeSlice(">THREE Homo sapiens frequency\n");
    try randomFasta(&out, &hs_lut, 5 * n, &seed);
    try out.flush();
}
