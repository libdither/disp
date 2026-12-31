const std = @import("std");

const COMP: [256]u8 = blk: {
    var t: [256]u8 = undefined;
    for (0..256) |i| t[i] = @intCast(i);
    for ("ABCDGHKMNRSTUVWY", "TVGHCDMKNYSAABWR") |s, d| {
        t[s] = d;
        t[s + 32] = d;
    }
    break :blk t;
};

const Section = struct {
    hdr: []const u8,
    body: []const u8,
    out: []u8 = &.{},
    out_len: usize = 0,
};

fn processSection(allocator: std.mem.Allocator, sec: *Section) void {
    @setRuntimeSafety(false);
    const body = sec.body;
    if (body.len == 0) {
        sec.out = &.{};
        sec.out_len = 0;
        return;
    }
    // Worst case: every char is sequence + 1 newline per 60 chars + 2.
    const cap = body.len + body.len / 60 + 4;
    const dst = allocator.alloc(u8, cap) catch unreachable;
    var op: usize = 0;
    var col: usize = 0;
    var i: usize = body.len;

    while (i > 0) {
        // Fast inner path: scan backwards up to remaining chars in this 60-byte line.
        const need = 60 - col;
        if (i >= need) {
            var k: usize = 0;
            while (k < need) : (k += 1) {
                i -= 1;
                const b = body[i];
                if (b <= '\r') {
                    if (b == '\n' or b == '\r') break;
                }
                dst[op] = COMP[b];
                op += 1;
                col += 1;
            }
            if (col == 60) {
                dst[op] = '\n';
                op += 1;
                col = 0;
            }
        } else {
            i -= 1;
            const b = body[i];
            if (b != '\n' and b != '\r') {
                dst[op] = COMP[b];
                op += 1;
                col += 1;
                if (col == 60) {
                    dst[op] = '\n';
                    op += 1;
                    col = 0;
                }
            }
        }
    }
    if (col > 0) {
        dst[op] = '\n';
        op += 1;
    }
    sec.out = dst;
    sec.out_len = op;
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;

    var in_buf: [65536]u8 = undefined;
    var rdr = std.Io.File.stdin().readerStreaming(init.io, &in_buf);
    const data = try rdr.interface.allocRemaining(allocator, .unlimited);
    defer allocator.free(data);

    var secs: std.ArrayList(Section) = .empty;
    defer {
        for (secs.items) |s| {
            if (s.out.len > 0) allocator.free(s.out);
        }
        secs.deinit(allocator);
    }

    var pos: usize = 0;
    while (pos < data.len) {
        var hdr: []const u8 = &.{};
        if (data[pos] == '>') {
            const nl = std.mem.indexOfScalarPos(u8, data, pos, '\n');
            const end = if (nl) |idx| idx + 1 else data.len;
            hdr = data[pos..end];
            pos = end;
        }
        const next = std.mem.indexOfScalarPos(u8, data, pos, '>') orelse data.len;
        try secs.append(allocator, .{ .hdr = hdr, .body = data[pos..next] });
        pos = next;
    }

    if (secs.items.len > 1 and data.len >= 2 * 1024 * 1024) {
        var threads: [16]std.Thread = undefined;
        var spawned: usize = 0;
        const last = secs.items.len - 1;
        for (0..last) |idx| {
            if (spawned < threads.len) {
                threads[spawned] = try std.Thread.spawn(.{}, processSection, .{ allocator, &secs.items[idx] });
                spawned += 1;
            } else {
                processSection(allocator, &secs.items[idx]);
            }
        }
        processSection(allocator, &secs.items[last]);
        for (threads[0..spawned]) |th| th.join();
    } else {
        for (secs.items) |*s| processSection(allocator, s);
    }

    const stdout = std.Io.File.stdout();
    for (secs.items) |s| {
        if (s.hdr.len > 0) try stdout.writeStreamingAll(init.io, s.hdr);
        if (s.out_len > 0) try stdout.writeStreamingAll(init.io, s.out[0..s.out_len]);
    }
}
