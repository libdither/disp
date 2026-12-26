import std.stdio : stdin, writef, writefln, writeln;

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

ubyte[] extractThree(const(ubyte)[] input) @safe pure nothrow {
    ubyte[] seq = new ubyte[](65536);
    size_t seqLen = 0;
    bool collecting = false;

    size_t i = 0;
    const size_t n = input.length;
    while (i < n) {
        size_t lineStart = i;
        while (i < n && input[i] != '\n') {
            i++;
        }
        size_t lineEnd = i;
        if (i < n) {
            i++;
        }

        if (lineStart < lineEnd && input[lineStart] == '>') {
            if (collecting) {
                break;
            }
            if (lineEnd - lineStart >= 6 &&
                input[lineStart + 1] == 'T' &&
                input[lineStart + 2] == 'H' &&
                input[lineStart + 3] == 'R' &&
                input[lineStart + 4] == 'E' &&
                input[lineStart + 5] == 'E') {
                collecting = true;
            }
            continue;
        }

        if (!collecting) {
            continue;
        }

        if (seqLen + (lineEnd - lineStart) > seq.length) {
            size_t newCap = seq.length * 2;
            while (newCap < seqLen + (lineEnd - lineStart)) {
                newCap *= 2;
            }
            seq.length = newCap;
        }

        foreach (pos; lineStart .. lineEnd) {
            ubyte c = input[pos];
            if (c == 'a' || c == 'A') {
                seq[seqLen++] = 0;
            } else if (c == 'c' || c == 'C') {
                seq[seqLen++] = 1;
            } else if (c == 'g' || c == 'G') {
                seq[seqLen++] = 2;
            } else if (c == 't' || c == 'T') {
                seq[seqLen++] = 3;
            }
        }
    }

    return seq[0 .. seqLen];
}

struct FreqItem {
    uint key;
    ulong count;
}

void sortFreqs(FreqItem[] items) @safe pure nothrow @nogc {
    foreach (i; 1 .. items.length) {
        auto cur = items[i];
        size_t j = i;
        while (j > 0 && (items[j - 1].count < cur.count ||
               (items[j - 1].count == cur.count && items[j - 1].key > cur.key))) {
            items[j] = items[j - 1];
            j--;
        }
        items[j] = cur;
    }
}

ulong pctHalfUpScaled(ulong cnt, ulong total) @safe pure nothrow @nogc {
    return (200_000UL * cnt + total) / (2UL * total);
}

struct KmerSlot {
    ulong key;
    ulong count;
}

struct KmerTable {
    KmerSlot[] slots;
    size_t mask;
    size_t used;

    static size_t hashKey(ulong k) @safe pure nothrow @nogc {
        k ^= k >> 33;
        k *= 0xff51afd7ed558ccdUL;
        k ^= k >> 33;
        return cast(size_t) k;
    }

    void init(size_t initialCap) @safe pure nothrow {
        slots = new KmerSlot[](initialCap);
        mask = initialCap - 1;
        used = 0;
    }

    void rehash() @safe pure nothrow {
        auto oldSlots = slots;
        size_t newCap = oldSlots.length * 2;
        slots = new KmerSlot[](newCap);
        mask = newCap - 1;
        foreach (ref s; oldSlots) {
            if (s.count != 0) {
                size_t idx = hashKey(s.key) & mask;
                while (slots[idx].count != 0) {
                    idx = (idx + 1) & mask;
                }
                slots[idx] = s;
            }
        }
    }

    void inc(ulong key) @safe pure nothrow {
        if (used * 2 >= slots.length) {
            rehash();
        }
        size_t idx = hashKey(key) & mask;
        while (slots[idx].count != 0) {
            if (slots[idx].key == key) {
                slots[idx].count++;
                return;
            }
            idx = (idx + 1) & mask;
        }
        slots[idx].key = key;
        slots[idx].count = 1;
        used++;
    }

    ulong get(ulong key) const @safe pure nothrow @nogc {
        size_t idx = hashKey(key) & mask;
        while (slots[idx].count != 0) {
            if (slots[idx].key == key) {
                return slots[idx].count;
            }
            idx = (idx + 1) & mask;
        }
        return 0;
    }
}

ulong encodePattern(string pat) @safe pure nothrow @nogc {
    ulong key = 0;
    foreach (ch; pat) {
        ulong code = 0;
        if (ch == 'C' || ch == 'c') code = 1;
        else if (ch == 'G' || ch == 'g') code = 2;
        else if (ch == 'T' || ch == 't') code = 3;
        key = (key << 2) | code;
    }
    return key;
}

ulong countKmer(const(ubyte)[] seq, size_t k, ulong targetKey, size_t initCap) @safe pure nothrow {
    if (seq.length < k) {
        return 0;
    }
    KmerTable tbl;
    tbl.init(initCap);

    const ulong mask = (1UL << (2 * k)) - 1UL;
    ulong key = 0;
    foreach (i; 0 .. k - 1) {
        key = (key << 2) | seq[i];
    }
    foreach (i; k - 1 .. seq.length) {
        key = ((key << 2) | seq[i]) & mask;
        tbl.inc(key);
    }
    return tbl.get(targetKey);
}

void main() {
    auto input = readAllStdin();
    auto seq = extractThree(input);
    const size_t n = seq.length;
    static immutable char[4] BASES = ['A', 'C', 'G', 'T'];

    // 1-mers
    ulong[4] c1 = 0;
    foreach (b; seq) {
        c1[b]++;
    }
    FreqItem[4] e1;
    foreach (uint k; 0 .. 4) {
        e1[k] = FreqItem(k, c1[k]);
    }
    sortFreqs(e1[]);
    const ulong denom1 = (n > 0) ? n : 1;
    foreach (item; e1) {
        ulong scaled = pctHalfUpScaled(item.count, denom1);
        writefln("%c %d.%03d", BASES[item.key], scaled / 1000, scaled % 1000);
    }
    writeln();

    // 2-mers
    ulong[16] c2 = 0;
    if (n >= 2) {
        foreach (i; 0 .. n - 1) {
            c2[(seq[i] << 2) | seq[i + 1]]++;
        }
    }
    FreqItem[16] e2;
    foreach (uint k; 0 .. 16) {
        e2[k] = FreqItem(k, c2[k]);
    }
    sortFreqs(e2[]);
    const ulong denom2 = (n > 1) ? (n - 1) : 1;
    foreach (item; e2) {
        ulong scaled = pctHalfUpScaled(item.count, denom2);
        writefln("%c%c %d.%03d", BASES[item.key >> 2], BASES[item.key & 3], scaled / 1000, scaled % 1000);
    }
    writeln();

    // k-mer pattern counts
    static immutable string[5] QUERIES = [
        "GGT",
        "GGTA",
        "GGTATT",
        "GGTATTTTAATT",
        "GGTATTTTAATTTATAGT",
    ];
    static immutable size_t[5] INIT_CAPS = [128, 512, 8192, 65536, 65536];

    foreach (idx, q; QUERIES) {
        ulong cnt = countKmer(seq, q.length, encodePattern(q), INIT_CAPS[idx]);
        writefln("%d\t%s", cnt, q);
    }
}
