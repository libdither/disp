import std.stdio : stdin, writefln;

ubyte[] readAllStdin() {
    ubyte[] data = new ubyte[](65536);
    size_t len = 0;
    while (true) {
        if (len == data.length) {
            data.length = data.length * 2;
        }
        auto chunk = stdin.rawRead(data[len .. $]);
        if (chunk.length == 0) {
            break;
        }
        len += chunk.length;
    }
    return data[0 .. len];
}

ubyte[256] makeBaseIdTable() @safe pure nothrow @nogc {
    ubyte[256] tbl = 0;
    tbl['a'] = 1; tbl['A'] = 1;
    tbl['c'] = 2; tbl['C'] = 2;
    tbl['g'] = 3; tbl['G'] = 3;
    tbl['t'] = 4; tbl['T'] = 4;
    return tbl;
}

uint pack3(uint b0, uint b1, uint b2, uint b3, uint b4, uint b5, uint b6, uint b7) @safe pure nothrow @nogc {
    return (b0 << 21) | (b1 << 18) | (b2 << 15) | (b3 << 12) |
           (b4 << 9)  | (b5 << 6)  | (b6 << 3)  | b7;
}

enum uint WIN_MASK = (1u << 24) - 1u;
enum uint LO12_MASK = (1u << 12) - 1u;
enum uint FWD_STEM = pack3(1, 3, 3, 3, 4, 1, 1, 1); // agggtaaa
enum uint REV_STEM = pack3(4, 4, 4, 1, 2, 2, 2, 4); // tttaccct

enum uint M_P0 = WIN_MASK & ~(7u << 21);
enum uint M_P1 = WIN_MASK & ~(7u << 18);
enum uint M_P2 = WIN_MASK & ~(7u << 15);
enum uint M_P3 = WIN_MASK & ~(7u << 12);
enum uint M_P4 = WIN_MASK & ~(7u << 9);
enum uint M_P5 = WIN_MASK & ~(7u << 6);
enum uint M_P6 = WIN_MASK & ~(7u << 3);
enum uint M_P7 = WIN_MASK & ~7u;

void recordHit(ref ulong[9] counts, ref size_t[9] nextAllowed, size_t patIdx, size_t endIdx) @safe pure nothrow @nogc {
    if (endIdx >= nextAllowed[patIdx]) {
        counts[patIdx]++;
        nextAllowed[patIdx] = endIdx + 8;
    }
}

ulong[9] countVariants(const(ubyte)[] seq) @safe pure nothrow @nogc {
    static immutable ubyte[256] baseId = makeBaseIdTable();
    ulong[9] counts = 0;
    size_t[9] nextAllowed = [7, 7, 7, 7, 7, 7, 7, 7, 7];

    uint win = 0;
    size_t ok = 0;
    foreach (i, c; seq) {
        uint bid = baseId[c];
        if (bid == 0) {
            win = 0;
            ok = 0;
            continue;
        }
        win = ((win << 3) | bid) & WIN_MASK;
        ok++;
        if (ok < 8) {
            continue;
        }

        uint df = win ^ FWD_STEM;
        if ((df & LO12_MASK) == 0 || (df >> 12) == 0) {
            if (df == 0) recordHit(counts, nextAllowed, 0, i);
            else if ((df & M_P0) == 0) recordHit(counts, nextAllowed, 1, i);
            else if ((df & M_P1) == 0) recordHit(counts, nextAllowed, 2, i);
            else if ((df & M_P2) == 0) recordHit(counts, nextAllowed, 3, i);
            else if ((df & M_P3) == 0) recordHit(counts, nextAllowed, 4, i);
            else if ((df & M_P4) == 0) recordHit(counts, nextAllowed, 5, i);
            else if ((df & M_P5) == 0) recordHit(counts, nextAllowed, 6, i);
            else if ((df & M_P6) == 0) recordHit(counts, nextAllowed, 7, i);
            else if ((df & M_P7) == 0) recordHit(counts, nextAllowed, 8, i);
        }

        uint dr = win ^ REV_STEM;
        if ((dr & LO12_MASK) == 0 || (dr >> 12) == 0) {
            if (dr == 0) recordHit(counts, nextAllowed, 0, i);
            else if ((dr & M_P7) == 0) recordHit(counts, nextAllowed, 1, i);
            else if ((dr & M_P6) == 0) recordHit(counts, nextAllowed, 2, i);
            else if ((dr & M_P5) == 0) recordHit(counts, nextAllowed, 3, i);
            else if ((dr & M_P4) == 0) recordHit(counts, nextAllowed, 4, i);
            else if ((dr & M_P3) == 0) recordHit(counts, nextAllowed, 5, i);
            else if ((dr & M_P2) == 0) recordHit(counts, nextAllowed, 6, i);
            else if ((dr & M_P1) == 0) recordHit(counts, nextAllowed, 7, i);
            else if ((dr & M_P0) == 0) recordHit(counts, nextAllowed, 8, i);
        }
    }

    return counts;
}

// Pass 1: tHa[Nt] -> <4>
size_t subPass1(const(ubyte)[] src, ubyte[] dst) @safe pure nothrow @nogc {
    size_t i = 0;
    size_t o = 0;
    const size_t n = src.length;
    while (i < n) {
        ubyte c0 = src[i];
        if (c0 == 't' && i + 4 <= n && src[i + 1] == 'H' && src[i + 2] == 'a' &&
            (src[i + 3] == 'N' || src[i + 3] == 't')) {
            dst[o++] = '<';
            dst[o++] = '4';
            dst[o++] = '>';
            i += 4;
        } else {
            dst[o++] = c0;
            i++;
        }
    }
    return o;
}

// Pass 2: aND|caN|Ha[DS]|WaS -> <3>
size_t subPass2(const(ubyte)[] src, ubyte[] dst) @safe pure nothrow @nogc {
    size_t i = 0;
    size_t o = 0;
    const size_t n = src.length;
    while (i < n) {
        ubyte c0 = src[i];
        bool hit = false;
        if (i + 3 <= n && (c0 == 'a' || c0 == 'c' || c0 == 'H' || c0 == 'W')) {
            ubyte c1 = src[i + 1];
            ubyte c2 = src[i + 2];
            hit = (c0 == 'a' && c1 == 'N' && c2 == 'D') ||
                  (c0 == 'c' && c1 == 'a' && c2 == 'N') ||
                  (c0 == 'H' && c1 == 'a' && (c2 == 'D' || c2 == 'S')) ||
                  (c0 == 'W' && c1 == 'a' && c2 == 'S');
        }
        if (hit) {
            dst[o++] = '<';
            dst[o++] = '3';
            dst[o++] = '>';
            i += 3;
        } else {
            dst[o++] = c0;
            i++;
        }
    }
    return o;
}

// Pass 3: a[NSt]|BY -> <2>
size_t subPass3(const(ubyte)[] src, ubyte[] dst) @safe pure nothrow @nogc {
    size_t i = 0;
    size_t o = 0;
    const size_t n = src.length;
    while (i < n) {
        ubyte c0 = src[i];
        bool hit = false;
        if (i + 2 <= n && (c0 == 'a' || c0 == 'B')) {
            ubyte c1 = src[i + 1];
            hit = (c0 == 'a' && (c1 == 'N' || c1 == 'S' || c1 == 't')) ||
                  (c0 == 'B' && c1 == 'Y');
        }
        if (hit) {
            dst[o++] = '<';
            dst[o++] = '2';
            dst[o++] = '>';
            i += 2;
        } else {
            dst[o++] = c0;
            i++;
        }
    }
    return o;
}

// Pass 4: <[^>]*> -> |
size_t subPass4(const(ubyte)[] src, ubyte[] dst) @safe pure nothrow @nogc {
    size_t i = 0;
    size_t o = 0;
    const size_t n = src.length;
    while (i < n) {
        ubyte c0 = src[i];
        if (c0 == '<') {
            size_t j = i + 1;
            while (j < n && src[j] != '>') {
                j++;
            }
            if (j < n) {
                dst[o++] = '|';
                i = j + 1;
            } else {
                size_t rem = n - i;
                dst[o .. o + rem] = src[i .. n];
                o += rem;
                break;
            }
        } else {
            dst[o++] = c0;
            i++;
        }
    }
    return o;
}

// Pass 5: \|[^|][^|]*\| -> -
size_t subPass5(const(ubyte)[] src, ubyte[] dst) @safe pure nothrow @nogc {
    size_t i = 0;
    size_t o = 0;
    const size_t n = src.length;
    while (i < n) {
        ubyte c0 = src[i];
        if (c0 == '|' && i + 1 < n && src[i + 1] != '|') {
            size_t j = i + 2;
            while (j < n && src[j] != '|') {
                j++;
            }
            if (j < n) {
                dst[o++] = '-';
                i = j + 1;
            } else {
                size_t rem = n - i;
                dst[o .. o + rem] = src[i .. n];
                o += rem;
                break;
            }
        } else {
            dst[o++] = c0;
            i++;
        }
    }
    return o;
}

void main() {
    auto raw = readAllStdin();
    const size_t ilen = raw.length;

    ubyte[] bufA = new ubyte[](ilen + 16);
    size_t clen = 0;
    size_t i = 0;
    while (i < ilen) {
        ubyte c = raw[i];
        if (c == '>') {
            while (i < ilen && raw[i] != '\n') {
                i++;
            }
            if (i < ilen) {
                i++;
            }
        } else if (c == '\n') {
            i++;
        } else {
            bufA[clen++] = c;
            i++;
        }
    }

    auto counts = countVariants(bufA[0 .. clen]);

    static immutable string[9] PATTERNS = [
        "agggtaaa|tttaccct",
        "[cgt]gggtaaa|tttaccc[acg]",
        "a[act]ggtaaa|tttacc[agt]t",
        "ag[act]gtaaa|tttac[agt]ct",
        "agg[act]taaa|ttta[agt]cct",
        "aggg[acg]aaa|ttt[cgt]ccct",
        "agggt[cgt]aa|tt[acg]accct",
        "agggta[cgt]a|t[acg]taccct",
        "agggtaa[cgt]|[acg]ttaccct",
    ];
    foreach (idx, pat; PATTERNS) {
        writefln("%s %d", pat, counts[idx]);
    }

    // Pass 3 can expand up to 3/2x; size ping-pong buffers safely.
    size_t capB = (clen * 3) / 2 + 16;
    ubyte[] bufB = new ubyte[](capB);

    size_t l1 = subPass1(bufA[0 .. clen], bufB);
    size_t l2 = subPass2(bufB[0 .. l1], bufA);
    size_t l3 = subPass3(bufA[0 .. l2], bufB);
    if (bufA.length < l3) {
        bufA.length = l3;
    }
    size_t l4 = subPass4(bufB[0 .. l3], bufA);
    size_t flen = subPass5(bufA[0 .. l4], bufB);

    writefln("\n%d\n%d\n%d", ilen, clen, flen);
}
