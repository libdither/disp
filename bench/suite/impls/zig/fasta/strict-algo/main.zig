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

const Entry = struct {
    ch: u8,
    p: f64,
};

const IUB_PROBS = [_]Entry{
    .{ .ch = 'a', .p = 0.27 },
    .{ .ch = 'c', .p = 0.12 },
    .{ .ch = 'g', .p = 0.12 },
    .{ .ch = 't', .p = 0.27 },
    .{ .ch = 'B', .p = 0.02 },
    .{ .ch = 'D', .p = 0.02 },
    .{ .ch = 'H', .p = 0.02 },
    .{ .ch = 'K', .p = 0.02 },
    .{ .ch = 'M', .p = 0.02 },
    .{ .ch = 'N', .p = 0.02 },
    .{ .ch = 'R', .p = 0.02 },
    .{ .ch = 'S', .p = 0.02 },
    .{ .ch = 'V', .p = 0.02 },
    .{ .ch = 'W', .p = 0.02 },
    .{ .ch = 'Y', .p = 0.02 },
};

const HOMOSAPIENS_PROBS = [_]Entry{
    .{ .ch = 'a', .p = 0.3029549426680 },
    .{ .ch = 'c', .p = 0.1979883004921 },
    .{ .ch = 'g', .p = 0.1975473066391 },
    .{ .ch = 't', .p = 0.3015094502008 },
};

fn buildCum(comptime len: usize, table: [len]Entry) [len]Entry {
    var out: [len]Entry = undefined;
    var cum: f64 = 0.0;
    for (0..len) |i| {
        cum += table[i].p;
        out[i] = .{ .ch = table[i].ch, .p = cum };
    }
    return out;
}

fn repeatFasta(out: *std.Io.Writer, count: usize) !void {
    const ext = ALU ++ ALU[0..LINE_LEN];
    const k = ALU.len;
    var pos: usize = 0;
    var rem = count;
    while (rem > 0) {
        const m = @min(rem, LINE_LEN);
        try out.writeAll(ext[pos .. pos + m]);
        try out.writeByte('\n');
        pos = (pos + m) % k;
        rem -= m;
    }
}

fn randomFasta(out: *std.Io.Writer, table: []const Entry, count: usize, seed: *u32) !void {
    var line: [LINE_LEN + 1]u8 = undefined;
    var rem = count;
    var s = seed.*;
    const last_idx = table.len - 1;
    while (rem > 0) {
        const m = @min(rem, LINE_LEN);
        for (0..m) |i| {
            s = (s * IA + IC) % IM;
            const r = @as(f64, @floatFromInt(s)) / IM_F64;
            var ch = table[last_idx].ch;
            for (table[0..last_idx]) |e| {
                if (r < e.p) {
                    ch = e.ch;
                    break;
                }
            }
            line[i] = ch;
        }
        line[m] = '\n';
        try out.writeAll(line[0 .. m + 1]);
        rem -= m;
    }
    seed.* = s;
}

pub fn main(init: std.process.Init) !void {
    var n: usize = 1000;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 1000;
        }
    }

    const iub = comptime buildCum(IUB_PROBS.len, IUB_PROBS);
    const hs = comptime buildCum(HOMOSAPIENS_PROBS.len, HOMOSAPIENS_PROBS);

    var out_buf: [65536]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &w.interface;

    try out.writeAll(">ONE Homo sapiens alu\n");
    try repeatFasta(out, 2 * n);

    var seed: u32 = 42;
    try out.writeAll(">TWO IUB ambiguity codes\n");
    try randomFasta(out, &iub, 3 * n, &seed);

    try out.writeAll(">THREE Homo sapiens frequency\n");
    try randomFasta(out, &hs, 5 * n, &seed);

    try out.flush();
}
