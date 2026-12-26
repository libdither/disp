const std = @import("std");

const VARIANT_NAMES = [9][]const u8{
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct",
};

const WIN_MASK: u32 = (1 << 24) - 1;
const LO12_MASK: u32 = (1 << 12) - 1;

fn pack3(comptime bases: [8]u32) u32 {
    var acc: u32 = 0;
    for (bases) |b| {
        acc = (acc << 3) | b;
    }
    return acc;
}

const FWD_STEM: u32 = pack3(.{ 1, 3, 3, 3, 4, 1, 1, 1 });
const REV_STEM: u32 = pack3(.{ 4, 4, 4, 1, 2, 2, 2, 4 });

const POS_MASKS: [8]u32 = blk: {
    var m: [8]u32 = undefined;
    for (0..8) |p| {
        const shift: u5 = @intCast(21 - 3 * p);
        m[p] = WIN_MASK & ~(@as(u32, 7) << shift);
    }
    break :blk m;
};

const BASE_LUT: [256]u8 = blk: {
    var t: [256]u8 = @splat(0);
    t['a'] = 1;
    t['A'] = 1;
    t['c'] = 2;
    t['C'] = 2;
    t['g'] = 3;
    t['G'] = 3;
    t['t'] = 4;
    t['T'] = 4;
    break :blk t;
};

inline fn recordHit(counts: *[9]u64, last_end: *[9]usize, pat: usize, end_pos: usize) void {
    const start_pos = end_pos - 8;
    if (start_pos >= last_end[pat]) {
        counts[pat] += 1;
        last_end[pat] = end_pos;
    }
}

fn checkFwd(counts: *[9]u64, last_end: *[9]usize, df: u32, end_pos: usize) void {
    if (df == 0) {
        recordHit(counts, last_end, 0, end_pos);
        return;
    }
    inline for (0..8) |p| {
        if ((df & POS_MASKS[p]) == 0) {
            recordHit(counts, last_end, p + 1, end_pos);
            return;
        }
    }
}

fn checkRev(counts: *[9]u64, last_end: *[9]usize, dr: u32, end_pos: usize) void {
    if (dr == 0) {
        recordHit(counts, last_end, 0, end_pos);
        return;
    }
    inline for (0..8) |p| {
        if ((dr & POS_MASKS[7 - p]) == 0) {
            recordHit(counts, last_end, p + 1, end_pos);
            return;
        }
    }
}

fn countVariants(seq: []const u8) [9]u64 {
    var counts: [9]u64 = @splat(0);
    var last_end: [9]usize = @splat(0);
    var win: u32 = 0;
    var ok: usize = 0;

    for (seq, 0..) |ch, i| {
        const bid = BASE_LUT[ch];
        if (bid == 0) {
            win = 0;
            ok = 0;
            continue;
        }
        win = ((win << 3) | bid) & WIN_MASK;
        ok += 1;
        if (ok >= 8) {
            const df = win ^ FWD_STEM;
            if ((df & LO12_MASK) == 0 or (df >> 12) == 0) {
                checkFwd(&counts, &last_end, df, i + 1);
            }
            const dr = win ^ REV_STEM;
            if ((dr & LO12_MASK) == 0 or (dr >> 12) == 0) {
                checkRev(&counts, &last_end, dr, i + 1);
            }
        }
    }
    return counts;
}

// Pass 1: tHa[Nt] -> <4>
fn subPass1(src: []const u8, dst: []u8) usize {
    var i: usize = 0;
    var out: usize = 0;
    while (i < src.len) {
        if (src[i] == 't' and i + 4 <= src.len and src[i + 1] == 'H' and src[i + 2] == 'a' and (src[i + 3] == 'N' or src[i + 3] == 't')) {
            dst[out] = '<';
            dst[out + 1] = '4';
            dst[out + 2] = '>';
            out += 3;
            i += 4;
        } else {
            dst[out] = src[i];
            out += 1;
            i += 1;
        }
    }
    return out;
}

// Pass 2: aND|caN|Ha[DS]|WaS -> <3>
fn subPass2(src: []const u8, dst: []u8) usize {
    var i: usize = 0;
    var out: usize = 0;
    while (i < src.len) {
        const c0 = src[i];
        var hit = false;
        if (i + 3 <= src.len and (c0 == 'a' or c0 == 'c' or c0 == 'H' or c0 == 'W')) {
            const c1 = src[i + 1];
            const c2 = src[i + 2];
            hit = (c0 == 'a' and c1 == 'N' and c2 == 'D') or
                (c0 == 'c' and c1 == 'a' and c2 == 'N') or
                (c0 == 'H' and c1 == 'a' and (c2 == 'D' or c2 == 'S')) or
                (c0 == 'W' and c1 == 'a' and c2 == 'S');
        }
        if (hit) {
            dst[out] = '<';
            dst[out + 1] = '3';
            dst[out + 2] = '>';
            out += 3;
            i += 3;
        } else {
            dst[out] = c0;
            out += 1;
            i += 1;
        }
    }
    return out;
}

// Pass 3: a[NSt]|BY -> <2>
fn subPass3(src: []const u8, dst: []u8) usize {
    var i: usize = 0;
    var out: usize = 0;
    while (i < src.len) {
        const c0 = src[i];
        var hit = false;
        if (i + 2 <= src.len and (c0 == 'a' or c0 == 'B')) {
            const c1 = src[i + 1];
            hit = (c0 == 'a' and (c1 == 'N' or c1 == 'S' or c1 == 't')) or
                (c0 == 'B' and c1 == 'Y');
        }
        if (hit) {
            dst[out] = '<';
            dst[out + 1] = '2';
            dst[out + 2] = '>';
            out += 3;
            i += 2;
        } else {
            dst[out] = c0;
            out += 1;
            i += 1;
        }
    }
    return out;
}

// Pass 4: <[^>]*> -> |
fn subPass4(src: []const u8, dst: []u8) usize {
    var i: usize = 0;
    var out: usize = 0;
    while (i < src.len) {
        if (src[i] == '<') {
            if (std.mem.indexOfScalarPos(u8, src, i + 1, '>')) |gt| {
                dst[out] = '|';
                out += 1;
                i = gt + 1;
                continue;
            } else {
                const rem = src.len - i;
                @memcpy(dst[out .. out + rem], src[i..]);
                out += rem;
                break;
            }
        }
        dst[out] = src[i];
        out += 1;
        i += 1;
    }
    return out;
}

// Pass 5: \|[^|][^|]*\| -> - (returns final byte length)
fn subPass5Len(src: []const u8) usize {
    var i: usize = 0;
    var flen: usize = 0;
    while (i < src.len) {
        if (src[i] == '|' and i + 1 < src.len and src[i + 1] != '|') {
            if (std.mem.indexOfScalarPos(u8, src, i + 2, '|')) |nxt| {
                flen += 1;
                i = nxt + 1;
                continue;
            } else {
                flen += src.len - i;
                break;
            }
        }
        flen += 1;
        i += 1;
    }
    return flen;
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;

    var in_buf: [65536]u8 = undefined;
    var reader = std.Io.File.stdin().readerStreaming(init.io, &in_buf);
    const raw = try reader.interface.allocRemaining(allocator, .unlimited);
    defer allocator.free(raw);

    const ilen = raw.len;

    // Strip >.*\n and \n into buf_a
    const cap = ilen + (ilen / 2) + 64;
    const buf_a = try allocator.alloc(u8, cap);
    defer allocator.free(buf_a);
    const buf_b = try allocator.alloc(u8, cap);
    defer allocator.free(buf_b);

    var clen: usize = 0;
    var i: usize = 0;
    while (i < raw.len) {
        const c = raw[i];
        if (c == '>') {
            if (std.mem.indexOfScalarPos(u8, raw, i + 1, '\n')) |nl| {
                i = nl + 1;
                continue;
            }
        } else if (c == '\n') {
            i += 1;
            continue;
        }
        buf_a[clen] = c;
        clen += 1;
        i += 1;
    }

    const counts = countVariants(buf_a[0..clen]);

    const l1 = subPass1(buf_a[0..clen], buf_b);
    const l2 = subPass2(buf_b[0..l1], buf_a);
    const l3 = subPass3(buf_a[0..l2], buf_b);
    const l4 = subPass4(buf_b[0..l3], buf_a);
    const flen = subPass5Len(buf_a[0..l4]);

    var out_buf: [4096]u8 = undefined;
    var writer = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &writer.interface;

    for (VARIANT_NAMES, counts) |name, cnt| {
        try out.print("{s} {d}\n", .{ name, cnt });
    }
    try out.print("\n{d}\n{d}\n{d}\n", .{ ilen, clen, flen });
    try out.flush();
}
