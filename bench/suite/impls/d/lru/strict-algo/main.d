import std.conv : to;
import std.stdio : writefln;

enum size_t CAP = 256;
enum size_t KEY_SPACE = 512;
enum int NONE = -1;

enum ulong FNV_OFFSET = 0xCBF29CE484222325UL;
enum ulong FNV_PRIME = 1099511628211UL;
enum ulong LCG_A = 6364136223846793005UL;
enum ulong LCG_C = 1442695040888963407UL;

struct LruCache {
    int[KEY_SPACE] keyToSlot;
    int[CAP] slotKey;
    uint[CAP] slotVal;
    int[CAP] prevSlot;
    int[CAP] nextSlot;
    int head = NONE;
    int tail = NONE;
    int size = 0;

    void init() @safe pure nothrow @nogc {
        keyToSlot[] = NONE;
        prevSlot[] = NONE;
        nextSlot[] = NONE;
        head = NONE;
        tail = NONE;
        size = 0;
    }

    void unlink(int s) @safe pure nothrow @nogc {
        int p = prevSlot[s];
        int nx = nextSlot[s];
        if (p != NONE) {
            nextSlot[p] = nx;
        } else {
            head = nx;
        }
        if (nx != NONE) {
            prevSlot[nx] = p;
        } else {
            tail = p;
        }
        prevSlot[s] = NONE;
        nextSlot[s] = NONE;
    }

    void pushFront(int s) @safe pure nothrow @nogc {
        prevSlot[s] = NONE;
        nextSlot[s] = head;
        if (head != NONE) {
            prevSlot[head] = s;
        } else {
            tail = s;
        }
        head = s;
    }

    void moveToFront(int s) @safe pure nothrow @nogc {
        if (head == s) {
            return;
        }
        unlink(s);
        pushFront(s);
    }

    bool get(int key, out uint val) @safe pure nothrow @nogc {
        int s = keyToSlot[key];
        if (s == NONE) {
            return false;
        }
        val = slotVal[s];
        moveToFront(s);
        return true;
    }

    bool put(int key, uint val) @safe pure nothrow @nogc {
        int s = keyToSlot[key];
        if (s != NONE) {
            slotVal[s] = val;
            moveToFront(s);
            return false;
        }
        bool evicted = false;
        if (size < CAP) {
            s = size++;
        } else {
            s = tail;
            keyToSlot[slotKey[s]] = NONE;
            unlink(s);
            evicted = true;
        }
        slotKey[s] = key;
        slotVal[s] = val;
        keyToSlot[key] = s;
        pushFront(s);
        return evicted;
    }
}

void main(string[] args) @safe {
    ulong n = (args.length > 1) ? to!ulong(args[1]) : 2000UL;

    LruCache cache;
    cache.init();

    ulong state = 0x123456789ABCDEF0UL;
    ulong checksum = FNV_OFFSET;
    ulong hits = 0;
    ulong misses = 0;
    ulong evictions = 0;

    for (ulong step = 0; step < n; step++) {
        state = state * LCG_A + LCG_C;
        ulong op = (state >> 32) % 10UL;
        int key = cast(int) ((state >> 16) & 511UL);
        if (op < 6UL) {
            uint val;
            if (cache.get(key, val)) {
                hits++;
                checksum = (checksum ^ cast(ulong) val) * FNV_PRIME;
            } else {
                misses++;
                checksum = (checksum ^ cast(ulong) (key + 1)) * FNV_PRIME;
            }
        } else {
            uint val = cast(uint) (((state >> 8) ^ step) & 0xFFFF_FFFFUL);
            if (cache.put(key, val)) {
                evictions++;
            }
        }
    }

    for (int cur = cache.head; cur != NONE; cur = cache.nextSlot[cur]) {
        ulong mixed = (cast(ulong) cache.slotKey[cur] << 32) | cast(ulong) cache.slotVal[cur];
        checksum = (checksum ^ mixed) * FNV_PRIME;
    }

    writefln("%d %d %d %d %016x", hits, misses, evictions, cache.size, checksum);
}
