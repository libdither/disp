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

fn emitRev(out: *std.Io.Writer, sec: []const u8) !void {
    var line: [61]u8 = undefined;
    var col: usize = 0;
    var i = sec.len;
    while (i > 0) {
        i -= 1;
        const b = sec[i];
        if (b == '\n' or b == '\r') continue;
        line[col] = COMP[b];
        col += 1;
        if (col == 60) {
            line[60] = '\n';
            try out.writeAll(&line);
            col = 0;
        }
    }
    if (col > 0) {
        line[col] = '\n';
        try out.writeAll(line[0 .. col + 1]);
    }
}

pub fn main(init: std.process.Init) !void {
    var in_buf: [65536]u8 = undefined;
    var rdr = std.Io.File.stdin().readerStreaming(init.io, &in_buf);
    const data = try rdr.interface.allocRemaining(init.gpa, .unlimited);
    defer init.gpa.free(data);

    var out_buf: [65536]u8 = undefined;
    var w = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &w.interface;

    var pos: usize = 0;
    while (pos < data.len) {
        if (data[pos] == '>') {
            const nl = std.mem.indexOfScalarPos(u8, data, pos, '\n') orelse data.len - 1;
            const end = @min(nl + 1, data.len);
            try out.writeAll(data[pos..end]);
            pos = end;
        }
        const next = std.mem.indexOfScalarPos(u8, data, pos, '>') orelse data.len;
        try emitRev(out, data[pos..next]);
        pos = next;
    }
    try out.flush();
}
