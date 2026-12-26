const std = @import("std");

const FNV_OFFSET: u64 = 0xCBF29CE484222325;
const FNV_PRIME: u64 = 1099511628211;

const Field = struct {
    key: []const u8,
    val: Value,
};

const Value = union(enum) {
    null_val,
    bool_val: bool,
    int_val: i64,
    str_val: []const u8,
    arr: []Value,
    obj: []Field,
};

const ParseError = error{
    InvalidJson,
    OutOfMemory,
};

fn appendU64(allocator: std.mem.Allocator, list: *std.ArrayList(u8), val: u64) !void {
    var buf: [24]u8 = undefined;
    var v = val;
    var i: usize = buf.len;
    if (v == 0) {
        try list.append(allocator, '0');
        return;
    }
    while (v > 0) {
        i -= 1;
        buf[i] = @intCast('0' + (v % 10));
        v /= 10;
    }
    try list.appendSlice(allocator, buf[i..]);
}

fn appendI64(allocator: std.mem.Allocator, list: *std.ArrayList(u8), val: i64) !void {
    if (val < 0) {
        try list.append(allocator, '-');
        const mag: u64 = @intCast(-@as(i128, val));
        try appendU64(allocator, list, mag);
    } else {
        try appendU64(allocator, list, @intCast(val));
    }
}

fn generateJson(allocator: std.mem.Allocator, n: usize) !std.ArrayList(u8) {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(allocator);
    try out.ensureTotalCapacity(allocator, n * 128 + 32);

    try out.appendSlice(allocator, "{\"items\":[");
    for (0..n) |i| {
        if (i > 0) try out.append(allocator, ',');
        const iu: u64 = @intCast(i);
        try out.appendSlice(allocator, "{\"id\":");
        try appendU64(allocator, &out, iu);
        if ((i % 2) == 0) {
            try out.appendSlice(allocator, ",\"active\":true,\"name\":\"item_");
        } else {
            try out.appendSlice(allocator, ",\"active\":false,\"name\":\"item_");
        }
        try appendU64(allocator, &out, iu);
        try out.appendSlice(allocator, "\",\"tags\":[");
        try appendU64(allocator, &out, iu % 7);
        try out.append(allocator, ',');
        try appendU64(allocator, &out, (iu + 1) % 7);
        try out.append(allocator, ',');
        try appendU64(allocator, &out, (iu + 2) % 7);
        try out.appendSlice(allocator, "],\"meta\":{\"score\":");
        try appendU64(allocator, &out, (iu * 37 + 11) % 10000);
        try out.appendSlice(allocator, ",\"opt\":");
        if ((i % 5) == 0) {
            try out.appendSlice(allocator, "null");
        } else {
            try appendU64(allocator, &out, (iu * 17 + 3) % 1000);
        }
        try out.appendSlice(allocator, "}}");
    }
    try out.appendSlice(allocator, "],\"count\":");
    try appendU64(allocator, &out, @intCast(n));
    try out.append(allocator, '}');
    return out;
}

const Parser = struct {
    src: []const u8,
    pos: usize,
    allocator: std.mem.Allocator,

    fn skipWs(self: *Parser) void {
        while (self.pos < self.src.len) {
            switch (self.src[self.pos]) {
                ' ', '\t', '\n', '\r' => self.pos += 1,
                else => break,
            }
        }
    }

    fn expectBytes(self: *Parser, lit: []const u8) ParseError!void {
        if (self.pos + lit.len > self.src.len or !std.mem.eql(u8, self.src[self.pos .. self.pos + lit.len], lit)) {
            return error.InvalidJson;
        }
        self.pos += lit.len;
    }

    fn parseValue(self: *Parser) ParseError!Value {
        self.skipWs();
        if (self.pos >= self.src.len) return error.InvalidJson;
        return switch (self.src[self.pos]) {
            'n' => {
                try self.expectBytes("null");
                return .null_val;
            },
            't' => {
                try self.expectBytes("true");
                return .{ .bool_val = true };
            },
            'f' => {
                try self.expectBytes("false");
                return .{ .bool_val = false };
            },
            '"' => .{ .str_val = try self.parseString() },
            '[' => .{ .arr = try self.parseArray() },
            '{' => .{ .obj = try self.parseObject() },
            '-', '0'...'9' => .{ .int_val = try self.parseInt() },
            else => error.InvalidJson,
        };
    }

    fn parseString(self: *Parser) ParseError![]const u8 {
        if (self.pos >= self.src.len or self.src[self.pos] != '"') return error.InvalidJson;
        self.pos += 1;
        const start = self.pos;
        while (self.pos < self.src.len) {
            const c = self.src[self.pos];
            if (c == '"') {
                const slice = self.src[start..self.pos];
                self.pos += 1;
                return slice;
            }
            if (c == '\\') {
                return self.parseEscapedString(start);
            }
            self.pos += 1;
        }
        return error.InvalidJson;
    }

    fn parseEscapedString(self: *Parser, start: usize) ParseError![]const u8 {
        var buf: std.ArrayList(u8) = .empty;
        try buf.appendSlice(self.allocator, self.src[start..self.pos]);
        while (self.pos < self.src.len) {
            const c = self.src[self.pos];
            if (c == '"') {
                self.pos += 1;
                return buf.toOwnedSlice(self.allocator);
            }
            if (c == '\\') {
                self.pos += 1;
                if (self.pos >= self.src.len) return error.InvalidJson;
                const esc = self.src[self.pos];
                self.pos += 1;
                const mapped: u8 = switch (esc) {
                    '"' => '"',
                    '\\' => '\\',
                    '/' => '/',
                    'b' => 0x08,
                    'f' => 0x0C,
                    'n' => '\n',
                    'r' => '\r',
                    't' => '\t',
                    else => return error.InvalidJson,
                };
                try buf.append(self.allocator, mapped);
            } else {
                try buf.append(self.allocator, c);
                self.pos += 1;
            }
        }
        return error.InvalidJson;
    }

    fn parseInt(self: *Parser) ParseError!i64 {
        var neg = false;
        if (self.pos < self.src.len and self.src[self.pos] == '-') {
            neg = true;
            self.pos += 1;
        }
        if (self.pos >= self.src.len or self.src[self.pos] < '0' or self.src[self.pos] > '9') {
            return error.InvalidJson;
        }
        var acc: i64 = 0;
        while (self.pos < self.src.len) {
            const c = self.src[self.pos];
            if (c < '0' or c > '9') break;
            acc = acc * 10 + @as(i64, c - '0');
            self.pos += 1;
        }
        return if (neg) -acc else acc;
    }

    fn parseArray(self: *Parser) ParseError![]Value {
        self.pos += 1; // skip '['
        self.skipWs();
        var items: std.ArrayList(Value) = .empty;
        if (self.pos < self.src.len and self.src[self.pos] == ']') {
            self.pos += 1;
            return items.toOwnedSlice(self.allocator);
        }
        while (true) {
            const val = try self.parseValue();
            try items.append(self.allocator, val);
            self.skipWs();
            if (self.pos >= self.src.len) return error.InvalidJson;
            if (self.src[self.pos] == ',') {
                self.pos += 1;
                continue;
            }
            if (self.src[self.pos] == ']') {
                self.pos += 1;
                break;
            }
            return error.InvalidJson;
        }
        return items.toOwnedSlice(self.allocator);
    }

    fn parseObject(self: *Parser) ParseError![]Field {
        self.pos += 1; // skip '{'
        self.skipWs();
        var fields: std.ArrayList(Field) = .empty;
        if (self.pos < self.src.len and self.src[self.pos] == '}') {
            self.pos += 1;
            return fields.toOwnedSlice(self.allocator);
        }
        while (true) {
            self.skipWs();
            const key = try self.parseString();
            self.skipWs();
            if (self.pos >= self.src.len or self.src[self.pos] != ':') return error.InvalidJson;
            self.pos += 1;
            const val = try self.parseValue();
            try fields.append(self.allocator, .{ .key = key, .val = val });
            self.skipWs();
            if (self.pos >= self.src.len) return error.InvalidJson;
            if (self.src[self.pos] == ',') {
                self.pos += 1;
                continue;
            }
            if (self.src[self.pos] == '}') {
                self.pos += 1;
                break;
            }
            return error.InvalidJson;
        }
        return fields.toOwnedSlice(self.allocator);
    }
};

const WalkResult = struct {
    node_count: u64,
    int_sum: u64,
};

fn walkAst(val: Value) WalkResult {
    return switch (val) {
        .null_val, .bool_val, .str_val => .{ .node_count = 1, .int_sum = 0 },
        .int_val => |v| .{ .node_count = 1, .int_sum = @bitCast(v) },
        .arr => |items| {
            var res = WalkResult{ .node_count = 1, .int_sum = 0 };
            for (items) |item| {
                const sub = walkAst(item);
                res.node_count += sub.node_count;
                res.int_sum +%= sub.int_sum;
            }
            return res;
        },
        .obj => |fields| {
            var res = WalkResult{ .node_count = 1, .int_sum = 0 };
            for (fields) |f| {
                const sub = walkAst(f.val);
                res.node_count += sub.node_count;
                res.int_sum +%= sub.int_sum;
            }
            return res;
        },
    };
}

fn serializeString(allocator: std.mem.Allocator, out: *std.ArrayList(u8), s: []const u8) !void {
    try out.append(allocator, '"');
    for (s) |c| {
        switch (c) {
            '"' => try out.appendSlice(allocator, "\\\""),
            '\\' => try out.appendSlice(allocator, "\\\\"),
            '\n' => try out.appendSlice(allocator, "\\n"),
            '\r' => try out.appendSlice(allocator, "\\r"),
            '\t' => try out.appendSlice(allocator, "\\t"),
            else => try out.append(allocator, c),
        }
    }
    try out.append(allocator, '"');
}

fn serializeAst(allocator: std.mem.Allocator, out: *std.ArrayList(u8), val: Value) !void {
    switch (val) {
        .null_val => try out.appendSlice(allocator, "null"),
        .bool_val => |b| try out.appendSlice(allocator, if (b) "true" else "false"),
        .int_val => |v| try appendI64(allocator, out, v),
        .str_val => |s| try serializeString(allocator, out, s),
        .arr => |items| {
            try out.append(allocator, '[');
            for (items, 0..) |item, idx| {
                if (idx > 0) try out.append(allocator, ',');
                try serializeAst(allocator, out, item);
            }
            try out.append(allocator, ']');
        },
        .obj => |fields| {
            try out.append(allocator, '{');
            for (fields, 0..) |f, idx| {
                if (idx > 0) try out.append(allocator, ',');
                try serializeString(allocator, out, f.key);
                try out.append(allocator, ':');
                try serializeAst(allocator, out, f.val);
            }
            try out.append(allocator, '}');
        },
    }
}

fn fnv1a64(bytes: []const u8) u64 {
    var h: u64 = FNV_OFFSET;
    for (bytes) |b| {
        h = (h ^ @as(u64, b)) *% FNV_PRIME;
    }
    return h;
}

pub fn main(init: std.process.Init) !void {
    const base_alloc = std.heap.smp_allocator;
    var n: usize = 50;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(usize, arg, 10) catch 50;
        }
    }

    var s1 = try generateJson(base_alloc, n);
    defer s1.deinit(base_alloc);

    var arena = std.heap.ArenaAllocator.init(base_alloc);
    defer arena.deinit();

    var parser = Parser{
        .src = s1.items,
        .pos = 0,
        .allocator = arena.allocator(),
    };
    const ast = try parser.parseValue();
    parser.skipWs();
    if (parser.pos != parser.src.len) return error.InvalidJson;

    const walked = walkAst(ast);

    var s2: std.ArrayList(u8) = .empty;
    defer s2.deinit(base_alloc);
    try s2.ensureTotalCapacity(base_alloc, s1.items.len);
    try serializeAst(base_alloc, &s2, ast);

    if (!std.mem.eql(u8, s1.items, s2.items)) {
        return error.RoundtripMismatch;
    }

    const hash = fnv1a64(s2.items);

    var out_buf: [256]u8 = undefined;
    var writer = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &writer.interface;
    try out.print("{d} {d} {d} {x:0>16}\n", .{ s2.items.len, walked.node_count, walked.int_sum, hash });
    try out.flush();
}
