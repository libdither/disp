import std.conv : to;
import std.stdio : stdout;

enum uint IM = 139968;
enum uint IA = 3877;
enum uint IC = 29573;
enum size_t LINE_WIDTH = 60;

enum string ALU =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" ~
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" ~
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" ~
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

struct Freq {
    ubyte ch;
    double p;
}

struct OutBuf {
    ubyte[65536] buf;
    size_t pos = 0;

    void flush() {
        if (pos > 0) {
            stdout.rawWrite(buf[0 .. pos]);
            pos = 0;
        }
    }

    void ensure(size_t need) {
        if (pos + need > buf.length) {
            flush();
        }
    }

    void writeStr(string s) {
        auto bytes = cast(const(ubyte)[]) s;
        size_t off = 0;
        while (off < bytes.length) {
            size_t avail = buf.length - pos;
            if (avail == 0) {
                flush();
                avail = buf.length;
            }
            size_t take = bytes.length - off;
            if (take > avail) {
                take = avail;
            }
            buf[pos .. pos + take] = bytes[off .. off + take];
            pos += take;
            off += take;
        }
    }
}

void makeCumulative(Freq[] tbl) @safe pure nothrow @nogc {
    double cum = 0.0;
    foreach (i; 0 .. tbl.length) {
        cum += tbl[i].p;
        tbl[i].p = cum;
    }
    tbl[$ - 1].p = 2.0;
}

void repeatFasta(ref OutBuf ob, string seq, size_t count) {
    string ext = seq ~ seq[0 .. LINE_WIDTH];
    auto extBytes = cast(const(ubyte)[]) ext;
    const size_t k = seq.length;
    size_t idx = 0;
    size_t rem = count;

    while (rem > 0) {
        size_t m = (rem >= LINE_WIDTH) ? LINE_WIDTH : rem;
        ob.ensure(m + 1);
        ob.buf[ob.pos .. ob.pos + m] = extBytes[idx .. idx + m];
        ob.pos += m;
        ob.buf[ob.pos++] = '\n';
        idx += m;
        if (idx >= k) {
            idx -= k;
        }
        rem -= m;
    }
}

void randomFasta(ref OutBuf ob, const Freq[] tbl, size_t count, ref uint seed) {
    size_t rem = count;
    uint s = seed;

    while (rem > 0) {
        size_t m = (rem >= LINE_WIDTH) ? LINE_WIDTH : rem;
        ob.ensure(m + 1);
        foreach (_; 0 .. m) {
            s = (s * IA + IC) % IM;
            double r = cast(double) s / cast(double) IM;
            size_t j = 0;
            while (r >= tbl[j].p) {
                j++;
            }
            ob.buf[ob.pos++] = tbl[j].ch;
        }
        ob.buf[ob.pos++] = '\n';
        rem -= m;
    }

    seed = s;
}

void main(string[] args) {
    size_t n = (args.length > 1) ? to!size_t(args[1]) : 1000;

    Freq[15] iub = [
        Freq('a', 0.27), Freq('c', 0.12), Freq('g', 0.12), Freq('t', 0.27),
        Freq('B', 0.02), Freq('D', 0.02), Freq('H', 0.02), Freq('K', 0.02),
        Freq('M', 0.02), Freq('N', 0.02), Freq('R', 0.02), Freq('S', 0.02),
        Freq('V', 0.02), Freq('W', 0.02), Freq('Y', 0.02),
    ];
    Freq[4] homosapiens = [
        Freq('a', 0.3029549426680),
        Freq('c', 0.1979883004921),
        Freq('g', 0.1975473066391),
        Freq('t', 0.3015094502008),
    ];

    makeCumulative(iub[]);
    makeCumulative(homosapiens[]);

    OutBuf ob;
    uint seed = 42;

    ob.writeStr(">ONE Homo sapiens alu\n");
    repeatFasta(ob, ALU, 2 * n);

    ob.writeStr(">TWO IUB ambiguity codes\n");
    randomFasta(ob, iub[], 3 * n, seed);

    ob.writeStr(">THREE Homo sapiens frequency\n");
    randomFasta(ob, homosapiens[], 5 * n, seed);

    ob.flush();
}
