import std.stdio : stdin, stdout;

enum size_t LINE_WIDTH = 60;

ubyte[256] makeCompTable() @safe pure nothrow @nogc {
    ubyte[256] tbl;
    foreach (i; 0 .. 256) {
        tbl[i] = cast(ubyte) i;
    }
    enum string src = "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy";
    enum string dst = "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR";
    foreach (i; 0 .. src.length) {
        tbl[cast(ubyte) src[i]] = cast(ubyte) dst[i];
    }
    return tbl;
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

    void writeBytes(const(ubyte)[] data) {
        size_t off = 0;
        while (off < data.length) {
            size_t avail = buf.length - pos;
            if (avail == 0) {
                flush();
                avail = buf.length;
            }
            size_t take = data.length - off;
            if (take > avail) {
                take = avail;
            }
            buf[pos .. pos + take] = data[off .. off + take];
            pos += take;
            off += take;
        }
    }
}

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

void flushSection(
    ref OutBuf ob,
    const ref ubyte[256] comp,
    const(ubyte)[] header,
    bool hasHeader,
    const(ubyte)[] seq
) {
    if (!hasHeader && seq.length == 0) {
        return;
    }
    if (hasHeader) {
        ob.writeBytes(header);
    }
    size_t rem = seq.length;
    while (rem > 0) {
        size_t m = (rem >= LINE_WIDTH) ? LINE_WIDTH : rem;
        ob.ensure(m + 1);
        foreach (_; 0 .. m) {
            ob.buf[ob.pos++] = comp[seq[--rem]];
        }
        ob.buf[ob.pos++] = '\n';
    }
}

void main() {
    immutable ubyte[256] comp = makeCompTable();
    auto input = readAllStdin();

    ubyte[] seq = new ubyte[](65536);
    size_t seqLen = 0;
    const(ubyte)[] header = null;
    bool hasHeader = false;
    OutBuf ob;

    size_t i = 0;
    const size_t n = input.length;
    while (i < n) {
        size_t lineStart = i;
        while (i < n && input[i] != '\n') {
            i++;
        }
        if (i < n) {
            i++;
        }
        size_t lineEnd = i;

        if (input[lineStart] == '>') {
            flushSection(ob, comp, header, hasHeader, seq[0 .. seqLen]);
            header = input[lineStart .. lineEnd];
            hasHeader = true;
            seqLen = 0;
        } else {
            size_t end = lineEnd;
            while (end > lineStart && (input[end - 1] == '\n' || input[end - 1] == '\r')) {
                end--;
            }
            size_t addLen = end - lineStart;
            if (addLen > 0) {
                if (seqLen + addLen > seq.length) {
                    size_t newCap = seq.length * 2;
                    while (newCap < seqLen + addLen) {
                        newCap *= 2;
                    }
                    seq.length = newCap;
                }
                seq[seqLen .. seqLen + addLen] = input[lineStart .. end];
                seqLen += addLen;
            }
        }
    }

    flushSection(ob, comp, header, hasHeader, seq[0 .. seqLen]);
    ob.flush();
}
