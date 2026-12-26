const std = @import("std");

const LINE_LEN: usize = 60;

const COMP_TABLE: [256]u8 = blk: {
    var t: [256]u8 = undefined;
    for (0..256) |i| {
        t[i] = @intCast(i);
    }
    const src = "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy";
    const dst = "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR";
    for (src, dst) |s, d| {
        t[s] = d;
    }
    break :blk t;
};

fn flushSection(out: *std.Io.Writer, header: ?[]const u8, seq: []const u8) !void {
    if (header == null and seq.len == 0) return;
    if (header) |h| {
        try out.writeAll(h);
    }
    var line_buf: [LINE_LEN + 1]u8 = undefined;
    var rem = seq.len;
    while (rem > 0) {
        const m = @min(rem, LINE_LEN);
        for (0..m) |j| {
            line_buf[j] = seq[rem - 1 - j];
        }
        line_buf[m] = '\n';
        try out.writeAll(line_buf[0 .. m + 1]);
        rem -= m;
    }
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.smp_allocator;

    var in_buf: [65536]u8 = undefined;
    var reader = std.Io.File.stdin().readerStreaming(init.io, &in_buf);
    const data = try reader.interface.allocRemaining(allocator, .unlimited);
    defer allocator.free(data);

    var out_buf: [65536]u8 = undefined;
    var writer = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &writer.interface;

    var seq: std.ArrayList(u8) = .empty;
    defer seq.deinit(allocator);
    try seq.ensureTotalCapacity(allocator, data.len);

    var header: ?[]const u8 = null;
    var pos: usize = 0;
    while (pos < data.len) {
        const line_end = if (std.mem.indexOfScalarPos(u8, data, pos, '\n')) |nl| nl + 1 else data.len;
        const line = data[pos..line_end];
        pos = line_end;

        if (line.len > 0 and line[0] == '>') {
            try flushSection(out, header, seq.items);
            header = line;
            seq.clearRetainingCapacity();
        } else {
            for (line) |b| {
                if (b == '\r' or b == '\n') continue;
                seq.appendAssumeCapacity(COMP_TABLE[b]);
            }
        }
    }
    try flushSection(out, header, seq.items);
    try out.flush();
}
