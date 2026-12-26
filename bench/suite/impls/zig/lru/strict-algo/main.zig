const std = @import("std");

const CAP: usize = 256;
const KEY_SPACE: usize = 512;
const KEY_MASK: u64 = 511;
const NONE: u16 = 0xFFFF;

const FNV_OFFSET: u64 = 0xCBF29CE484222325;
const FNV_PRIME: u64 = 1099511628211;
const LCG_A: u64 = 6364136223846793005;
const LCG_C: u64 = 1442695040888963407;

const LruCache = struct {
    key_to_slot: [KEY_SPACE]u16 = @splat(NONE),
    keys: [CAP]u32 = undefined,
    vals: [CAP]u32 = undefined,
    prev: [CAP]u16 = @splat(NONE),
    next: [CAP]u16 = @splat(NONE),
    head: u16 = NONE,
    tail: u16 = NONE,
    size: usize = 0,

    fn moveToFront(self: *LruCache, slot: u16) void {
        if (self.head == slot) return;
        const p = self.prev[slot];
        const nx = self.next[slot];
        if (p != NONE) {
            self.next[p] = nx;
        } else {
            self.head = nx;
        }
        if (nx != NONE) {
            self.prev[nx] = p;
        } else {
            self.tail = p;
        }
        self.insertFront(slot);
    }

    fn insertFront(self: *LruCache, slot: u16) void {
        self.prev[slot] = NONE;
        self.next[slot] = self.head;
        if (self.head != NONE) {
            self.prev[self.head] = slot;
        } else {
            self.tail = slot;
        }
        self.head = slot;
    }

    fn evictTail(self: *LruCache) u16 {
        const victim = self.tail;
        self.key_to_slot[self.keys[victim]] = NONE;
        const p = self.prev[victim];
        self.tail = p;
        if (p != NONE) {
            self.next[p] = NONE;
        } else {
            self.head = NONE;
        }
        self.prev[victim] = NONE;
        self.next[victim] = NONE;
        return victim;
    }

    fn get(self: *LruCache, key: usize) ?u32 {
        const slot = self.key_to_slot[key];
        if (slot == NONE) return null;
        self.moveToFront(slot);
        return self.vals[slot];
    }

    fn put(self: *LruCache, key: usize, val: u32) bool {
        const existing = self.key_to_slot[key];
        if (existing != NONE) {
            self.vals[existing] = val;
            self.moveToFront(existing);
            return false;
        }
        var evicted = false;
        var slot: u16 = undefined;
        if (self.size >= CAP) {
            slot = self.evictTail();
            evicted = true;
        } else {
            slot = @intCast(self.size);
            self.size += 1;
        }
        self.keys[slot] = @intCast(key);
        self.vals[slot] = val;
        self.key_to_slot[key] = slot;
        self.insertFront(slot);
        return evicted;
    }
};

pub fn main(init: std.process.Init) !void {
    var n: u64 = 2000;
    var args = init.minimal.args.iterate();
    _ = args.skip();
    if (args.next()) |arg| {
        if (arg.len > 0) {
            n = std.fmt.parseInt(u64, arg, 10) catch 2000;
        }
    }

    var cache = LruCache{};
    var state: u64 = 0x123456789ABCDEF0;
    var checksum: u64 = FNV_OFFSET;
    var hits: u64 = 0;
    var misses: u64 = 0;
    var evictions: u64 = 0;

    var step: u64 = 0;
    while (step < n) : (step += 1) {
        state = state *% LCG_A +% LCG_C;
        const op = (state >> 32) % 10;
        const key: usize = @intCast((state >> 16) & KEY_MASK);
        if (op < 6) {
            if (cache.get(key)) |val| {
                hits += 1;
                checksum = (checksum ^ @as(u64, val)) *% FNV_PRIME;
            } else {
                misses += 1;
                checksum = (checksum ^ @as(u64, key + 1)) *% FNV_PRIME;
            }
        } else {
            const val: u32 = @truncate((state >> 8) ^ step);
            if (cache.put(key, val)) {
                evictions += 1;
            }
        }
    }

    var cur = cache.head;
    while (cur != NONE) : (cur = cache.next[cur]) {
        const mixed: u64 = (@as(u64, cache.keys[cur]) << 32) | @as(u64, cache.vals[cur]);
        checksum = (checksum ^ mixed) *% FNV_PRIME;
    }

    var out_buf: [256]u8 = undefined;
    var writer = std.Io.File.stdout().writerStreaming(init.io, &out_buf);
    const out = &writer.interface;
    try out.print("{d} {d} {d} {d} {x:0>16}\n", .{ hits, misses, evictions, cache.size, checksum });
    try out.flush();
}
