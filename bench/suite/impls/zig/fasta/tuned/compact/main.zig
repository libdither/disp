const std = @import("std");

const ALU =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" ++
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" ++
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" ++
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

fn writeRepeat(out: *std.Io.Writer, count: usize) !void {
    const ext = ALU ++ ALU[0..60];
    var pos: usize = 0;
    var rem = count;
    while (rem > 0) {
        const m = @min(rem, 60);
        try out.writeAll(ext[pos .. pos + m]);
        try out.writeByte('\n');
        pos = (pos + m) % ALU.len;
        rem -= m;
    }
}

fn writeRandom(out: *std.Io.Writer, chars: []const u8, probs: []const f64, count: usize, seed: *u32) !void {
    var cum: [16]f64 = undefined;
    var acc: f64 = 0;
    for (probs, 0..) |p, i| {
        acc += p;
        cum[i] = acc;
    }
    var line: [61]u8 = undefined;
    var s = seed.*;
    var rem = count;
    while (rem > 0) {
        const m = @min(rem, 60);
        for (0..m) |i| {
            s = (s * 3877 + 29573) % 139968;
            const r = @as(f64, @floatFromInt(s)) / 139968.0;
            var j: usize = 0;
            while (j + 1 < chars.len and r >= cum[j]) : (j += 1) {}
            line[i] = chars[j];
        }
        line[m] = '\n';
        try out.writeAll(line[0 .. m + 1]);
        rem -= m;
    }
    seed.* = s;
}

pub fn main(init: std.process.Init.Minimal) !void {
    var args = init.args.iterate();
    _ = args.skip();
    const n = if (args.next()) |a| std.fmt.parseInt(usize, a, 10) catch 1000 else 1000;

    var buf: [65536]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(std.Io.Threaded.global_single_threaded.io(), &buf);
    const out = &w.interface;
    var seed: u32 = 42;

    try out.writeAll(">ONE Homo sapiens alu\n");
    try writeRepeat(out, 2 * n);
    try out.writeAll(">TWO IUB ambiguity codes\n");
    const iub_p = [_]f64{ 0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02 };
    try writeRandom(out, "acgtBDHKMNRSVWY", &iub_p, 3 * n, &seed);
    try out.writeAll(">THREE Homo sapiens frequency\n");
    const hs_p = [_]f64{ 0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008 };
    try writeRandom(out, "acgt", &hs_p, 5 * n, &seed);
    try out.flush();
}
