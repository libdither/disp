import std.conv : to;
import std.stdio : writefln;

enum ulong FNV_OFFSET = 0xCBF29CE484222325UL;
enum ulong FNV_PRIME = 1099511628211UL;

struct ByteBuf {
    ubyte[] data;
    size_t len = 0;

    void ensure(size_t add) @safe pure nothrow {
        size_t need = len + add;
        if (data.length < need) {
            size_t newCap = (data.length == 0) ? 256 : data.length * 2;
            while (newCap < need) {
                newCap *= 2;
            }
            data.length = newCap;
        }
    }

    void putByte(ubyte b) @safe pure nothrow {
        ensure(1);
        data[len++] = b;
    }

    void putStr(const(char)[] s) @safe pure nothrow {
        ensure(s.length);
        data[len .. len + s.length] = cast(const(ubyte)[]) s;
        len += s.length;
    }

    void putUlong(ulong v) @safe pure nothrow {
        if (v == 0) {
            putByte('0');
            return;
        }
        ubyte[24] tmp;
        size_t p = 0;
        while (v > 0) {
            tmp[p++] = cast(ubyte) ('0' + (v % 10));
            v /= 10;
        }
        ensure(p);
        while (p > 0) {
            data[len++] = tmp[--p];
        }
    }

    void putLong(long v) @safe pure nothrow {
        if (v < 0) {
            putByte('-');
            ulong uv = cast(ulong) (-(v + 1)) + 1UL;
            putUlong(uv);
        } else {
            putUlong(cast(ulong) v);
        }
    }

    const(ubyte)[] slice() const @safe pure nothrow @nogc {
        return data[0 .. len];
    }
}

void generateJson(ref ByteBuf buf, ulong n) @safe pure nothrow {
    buf.ensure(cast(size_t) (n * 112 + 64));
    buf.putStr(`{"items":[`);
    for (ulong i = 0; i < n; i++) {
        if (i > 0) {
            buf.putByte(',');
        }
        ulong score = (i * 37 + 11) % 10000;
        buf.putStr(`{"id":`);
        buf.putUlong(i);
        buf.putStr(`,"active":`);
        buf.putStr((i % 2 == 0) ? "true" : "false");
        buf.putStr(`,"name":"item_`);
        buf.putUlong(i);
        buf.putStr(`","tags":[`);
        buf.putUlong(i % 7);
        buf.putByte(',');
        buf.putUlong((i + 1) % 7);
        buf.putByte(',');
        buf.putUlong((i + 2) % 7);
        buf.putStr(`],"meta":{"score":`);
        buf.putUlong(score);
        buf.putStr(`,"opt":`);
        if (i % 5 == 0) {
            buf.putStr("null");
        } else {
            buf.putUlong((i * 17 + 3) % 1000);
        }
        buf.putStr("}}");
    }
    buf.putStr(`],"count":`);
    buf.putUlong(n);
    buf.putByte('}');
}

enum JKind : ubyte {
    Null,
    Bool,
    Int,
    Str,
    Arr,
    Obj,
}

struct JField {
    const(char)[] key;
    int val;
}

struct JNode {
    JKind kind;
    bool boolVal;
    long intVal;
    const(char)[] strVal;
    size_t start;
    size_t len;
}

struct Arena {
    JNode[] nodes;
    size_t nodeLen = 0;
    int[] elems;
    size_t elemLen = 0;
    JField[] fields;
    size_t fieldLen = 0;

    int addNode(JNode n) @safe pure nothrow {
        if (nodeLen == nodes.length) {
            nodes.length = (nodes.length == 0) ? 256 : nodes.length * 2;
        }
        int id = cast(int) nodeLen;
        nodes[nodeLen++] = n;
        return id;
    }

    size_t pushElems(const(int)[] src) @safe pure nothrow {
        size_t start = elemLen;
        if (elemLen + src.length > elems.length) {
            size_t newCap = (elems.length == 0) ? 256 : elems.length * 2;
            while (newCap < elemLen + src.length) {
                newCap *= 2;
            }
            elems.length = newCap;
        }
        elems[elemLen .. elemLen + src.length] = src[];
        elemLen += src.length;
        return start;
    }

    size_t pushFields(const(JField)[] src) @safe pure nothrow {
        size_t start = fieldLen;
        if (fieldLen + src.length > fields.length) {
            size_t newCap = (fields.length == 0) ? 256 : fields.length * 2;
            while (newCap < fieldLen + src.length) {
                newCap *= 2;
            }
            fields.length = newCap;
        }
        fields[fieldLen .. fieldLen + src.length] = src[];
        fieldLen += src.length;
        return start;
    }
}

struct Parser {
    const(char)[] src;
    size_t pos = 0;
    bool err = false;
    Arena arena;

    int[] tmpElems;
    size_t tmpElemLen = 0;
    JField[] tmpFields;
    size_t tmpFieldLen = 0;

    void pushTmpElem(int id) @safe pure nothrow {
        if (tmpElemLen == tmpElems.length) {
            tmpElems.length = (tmpElems.length == 0) ? 64 : tmpElems.length * 2;
        }
        tmpElems[tmpElemLen++] = id;
    }

    void pushTmpField(JField f) @safe pure nothrow {
        if (tmpFieldLen == tmpFields.length) {
            tmpFields.length = (tmpFields.length == 0) ? 64 : tmpFields.length * 2;
        }
        tmpFields[tmpFieldLen++] = f;
    }

    void skipWs() @safe pure nothrow @nogc {
        while (pos < src.length) {
            char c = src[pos];
            if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
                pos++;
            } else {
                break;
            }
        }
    }

    const(char)[] parseRawString() @safe pure nothrow {
        if (pos >= src.length || src[pos] != '"') {
            err = true;
            return null;
        }
        pos++;
        size_t start = pos;
        while (pos < src.length) {
            char c = src[pos];
            if (c == '"') {
                auto s = src[start .. pos];
                pos++;
                return s;
            }
            if (c == '\\') {
                char[] unesc;
                unesc ~= src[start .. pos];
                while (pos < src.length) {
                    char ch = src[pos++];
                    if (ch == '"') {
                        return unesc;
                    }
                    if (ch == '\\') {
                        if (pos >= src.length) {
                            err = true;
                            return null;
                        }
                        char esc = src[pos++];
                        switch (esc) {
                            case '"':  unesc ~= '"'; break;
                            case '\\': unesc ~= '\\'; break;
                            case '/':  unesc ~= '/'; break;
                            case 'b':  unesc ~= '\b'; break;
                            case 'f':  unesc ~= '\f'; break;
                            case 'n':  unesc ~= '\n'; break;
                            case 'r':  unesc ~= '\r'; break;
                            case 't':  unesc ~= '\t'; break;
                            default:   err = true; return null;
                        }
                    } else {
                        unesc ~= ch;
                    }
                }
                err = true;
                return null;
            }
            pos++;
        }
        err = true;
        return null;
    }

    int parseInt() @safe pure nothrow {
        bool neg = false;
        if (pos < src.length && src[pos] == '-') {
            neg = true;
            pos++;
        }
        if (pos >= src.length || src[pos] < '0' || src[pos] > '9') {
            err = true;
            return -1;
        }
        ulong acc = 0;
        while (pos < src.length && src[pos] >= '0' && src[pos] <= '9') {
            acc = acc * 10 + cast(ulong) (src[pos] - '0');
            pos++;
        }
        long val = neg ? -cast(long) acc : cast(long) acc;
        return arena.addNode(JNode(JKind.Int, false, val, null, 0, 0));
    }

    int parseArray() @safe pure nothrow {
        pos++; // skip '['
        skipWs();
        size_t base = tmpElemLen;
        if (pos < src.length && src[pos] == ']') {
            pos++;
            return arena.addNode(JNode(JKind.Arr, false, 0, null, 0, 0));
        }
        while (true) {
            int child = parseValue();
            if (err) {
                return -1;
            }
            pushTmpElem(child);
            skipWs();
            if (pos >= src.length) {
                err = true;
                return -1;
            }
            if (src[pos] == ',') {
                pos++;
                skipWs();
            } else if (src[pos] == ']') {
                pos++;
                break;
            } else {
                err = true;
                return -1;
            }
        }
        size_t count = tmpElemLen - base;
        size_t start = arena.pushElems(tmpElems[base .. tmpElemLen]);
        tmpElemLen = base;
        return arena.addNode(JNode(JKind.Arr, false, 0, null, start, count));
    }

    int parseObject() @safe pure nothrow {
        pos++; // skip '{'
        skipWs();
        size_t base = tmpFieldLen;
        if (pos < src.length && src[pos] == '}') {
            pos++;
            return arena.addNode(JNode(JKind.Obj, false, 0, null, 0, 0));
        }
        while (true) {
            auto key = parseRawString();
            if (err) {
                return -1;
            }
            skipWs();
            if (pos >= src.length || src[pos] != ':') {
                err = true;
                return -1;
            }
            pos++;
            int val = parseValue();
            if (err) {
                return -1;
            }
            pushTmpField(JField(key, val));
            skipWs();
            if (pos >= src.length) {
                err = true;
                return -1;
            }
            if (src[pos] == ',') {
                pos++;
                skipWs();
            } else if (src[pos] == '}') {
                pos++;
                break;
            } else {
                err = true;
                return -1;
            }
        }
        size_t count = tmpFieldLen - base;
        size_t start = arena.pushFields(tmpFields[base .. tmpFieldLen]);
        tmpFieldLen = base;
        return arena.addNode(JNode(JKind.Obj, false, 0, null, start, count));
    }

    int parseValue() @safe pure nothrow {
        skipWs();
        if (pos >= src.length) {
            err = true;
            return -1;
        }
        char c = src[pos];
        if (c == 'n') {
            if (pos + 4 <= src.length && src[pos .. pos + 4] == "null") {
                pos += 4;
                return arena.addNode(JNode(JKind.Null, false, 0, null, 0, 0));
            }
            err = true;
            return -1;
        }
        if (c == 't') {
            if (pos + 4 <= src.length && src[pos .. pos + 4] == "true") {
                pos += 4;
                return arena.addNode(JNode(JKind.Bool, true, 0, null, 0, 0));
            }
            err = true;
            return -1;
        }
        if (c == 'f') {
            if (pos + 5 <= src.length && src[pos .. pos + 5] == "false") {
                pos += 5;
                return arena.addNode(JNode(JKind.Bool, false, 0, null, 0, 0));
            }
            err = true;
            return -1;
        }
        if (c == '"') {
            auto s = parseRawString();
            if (err) {
                return -1;
            }
            return arena.addNode(JNode(JKind.Str, false, 0, s, 0, 0));
        }
        if (c == '[') {
            return parseArray();
        }
        if (c == '{') {
            return parseObject();
        }
        if (c == '-' || (c >= '0' && c <= '9')) {
            return parseInt();
        }
        err = true;
        return -1;
    }
}

struct WalkResult {
    ulong nodeCount;
    ulong intSum;
}

WalkResult walkAst(const ref Arena a, int idx) @safe pure nothrow @nogc {
    const node = a.nodes[idx];
    final switch (node.kind) {
        case JKind.Null:
        case JKind.Bool:
        case JKind.Str:
            return WalkResult(1, 0);
        case JKind.Int:
            return WalkResult(1, cast(ulong) node.intVal);
        case JKind.Arr:
            ulong cnt = 1;
            ulong total = 0;
            foreach (k; node.start .. node.start + node.len) {
                auto r = walkAst(a, a.elems[k]);
                cnt += r.nodeCount;
                total += r.intSum;
            }
            return WalkResult(cnt, total);
        case JKind.Obj:
            ulong cnt = 1;
            ulong total = 0;
            foreach (k; node.start .. node.start + node.len) {
                auto r = walkAst(a, a.fields[k].val);
                cnt += r.nodeCount;
                total += r.intSum;
            }
            return WalkResult(cnt, total);
    }
}

void serializeStr(ref ByteBuf buf, const(char)[] s) @safe pure nothrow {
    buf.putByte('"');
    foreach (ch; s) {
        if (ch == '"') {
            buf.putStr(`\"`);
        } else if (ch == '\\') {
            buf.putStr(`\\`);
        } else if (ch == '\n') {
            buf.putStr(`\n`);
        } else if (ch == '\r') {
            buf.putStr(`\r`);
        } else if (ch == '\t') {
            buf.putStr(`\t`);
        } else {
            buf.putByte(cast(ubyte) ch);
        }
    }
    buf.putByte('"');
}

void serializeAst(ref ByteBuf buf, const ref Arena a, int idx) @safe pure nothrow {
    const node = a.nodes[idx];
    final switch (node.kind) {
        case JKind.Null:
            buf.putStr("null");
            break;
        case JKind.Bool:
            buf.putStr(node.boolVal ? "true" : "false");
            break;
        case JKind.Int:
            buf.putLong(node.intVal);
            break;
        case JKind.Str:
            serializeStr(buf, node.strVal);
            break;
        case JKind.Arr:
            buf.putByte('[');
            foreach (i; 0 .. node.len) {
                if (i > 0) {
                    buf.putByte(',');
                }
                serializeAst(buf, a, a.elems[node.start + i]);
            }
            buf.putByte(']');
            break;
        case JKind.Obj:
            buf.putByte('{');
            foreach (i; 0 .. node.len) {
                if (i > 0) {
                    buf.putByte(',');
                }
                const f = a.fields[node.start + i];
                serializeStr(buf, f.key);
                buf.putByte(':');
                serializeAst(buf, a, f.val);
            }
            buf.putByte('}');
            break;
    }
}

ulong fnv1a64(const(ubyte)[] data) @safe pure nothrow @nogc {
    ulong h = FNV_OFFSET;
    foreach (b; data) {
        h = (h ^ cast(ulong) b) * FNV_PRIME;
    }
    return h;
}

int main(string[] args) @safe {
    ulong n = (args.length > 1) ? to!ulong(args[1]) : 50UL;

    ByteBuf s1;
    generateJson(s1, n);

    Parser parser;
    parser.src = cast(const(char)[]) s1.slice();
    int root = parser.parseValue();
    parser.skipWs();
    if (parser.err || root < 0 || parser.pos != parser.src.length) {
        return 1;
    }

    auto walkRes = walkAst(parser.arena, root);

    ByteBuf s2;
    s2.ensure(s1.len);
    serializeAst(s2, parser.arena, root);

    if (s2.slice() != s1.slice()) {
        return 1;
    }

    ulong h = fnv1a64(s2.slice());
    writefln("%d %d %d %016x", s2.len, walkRes.nodeCount, walkRes.intSum, h);
    return 0;
}
