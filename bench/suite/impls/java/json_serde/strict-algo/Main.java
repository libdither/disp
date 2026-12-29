import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;

public final class Main {
    private static final int J_NULL = 0;
    private static final int J_BOOL = 1;
    private static final int J_INT = 2;
    private static final int J_STR = 3;
    private static final int J_ARR = 4;
    private static final int J_OBJ = 5;

    private static final class JKV {
        final String key;
        final JVal val;

        JKV(String key, JVal val) {
            this.key = key;
            this.val = val;
        }
    }

    private static final class JVal {
        final int kind;
        final boolean bVal;
        final long iVal;
        final String sVal;
        final List<JVal> arrVal;
        final List<JKV> objVal;

        private JVal(int kind, boolean bVal, long iVal, String sVal, List<JVal> arrVal, List<JKV> objVal) {
            this.kind = kind;
            this.bVal = bVal;
            this.iVal = iVal;
            this.sVal = sVal;
            this.arrVal = arrVal;
            this.objVal = objVal;
        }

        static final JVal NULL_VAL = new JVal(J_NULL, false, 0L, null, null, null);
        static final JVal TRUE_VAL = new JVal(J_BOOL, true, 0L, null, null, null);
        static final JVal FALSE_VAL = new JVal(J_BOOL, false, 0L, null, null, null);

        static JVal ofInt(long v) { return new JVal(J_INT, false, v, null, null, null); }
        static JVal ofStr(String s) { return new JVal(J_STR, false, 0L, s, null, null); }
        static JVal ofArr(List<JVal> a) { return new JVal(J_ARR, false, 0L, null, a, null); }
        static JVal ofObj(List<JKV> o) { return new JVal(J_OBJ, false, 0L, null, null, o); }
    }

    private static final class ByteBuf {
        byte[] data;
        int len;

        ByteBuf(int cap) {
            this.data = new byte[Math.max(32, cap)];
            this.len = 0;
        }

        private void ensure(int extra) {
            if (len + extra > data.length) {
                data = Arrays.copyOf(data, Math.max(data.length << 1, len + extra));
            }
        }

        void add(byte b) {
            if (len == data.length) {
                data = Arrays.copyOf(data, data.length << 1);
            }
            data[len++] = b;
        }

        void addAscii(String s) {
            int n = s.length();
            ensure(n);
            for (int i = 0; i < n; i++) {
                data[len++] = (byte) s.charAt(i);
            }
        }

        void addInt(long v) {
            addAscii(Long.toString(v));
        }

        boolean equalsBytes(byte[] other, int otherLen) {
            if (this.len != otherLen) return false;
            for (int i = 0; i < len; i++) {
                if (this.data[i] != other[i]) return false;
            }
            return true;
        }
    }

    private static final class Parser {
        final byte[] src;
        final int len;
        int pos;

        Parser(byte[] src, int len) {
            this.src = src;
            this.len = len;
            this.pos = 0;
        }

        void skipWS() {
            while (pos < len) {
                byte c = src[pos];
                if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
                    pos++;
                } else {
                    break;
                }
            }
        }

        JVal parseValue() {
            skipWS();
            if (pos >= len) return null;
            byte c = src[pos];
            if (c == 'n') {
                if (pos + 4 <= len && src[pos + 1] == 'u' && src[pos + 2] == 'l' && src[pos + 3] == 'l') {
                    pos += 4;
                    return JVal.NULL_VAL;
                }
                return null;
            }
            if (c == 't') {
                if (pos + 4 <= len && src[pos + 1] == 'r' && src[pos + 2] == 'u' && src[pos + 3] == 'e') {
                    pos += 4;
                    return JVal.TRUE_VAL;
                }
                return null;
            }
            if (c == 'f') {
                if (pos + 5 <= len && src[pos + 1] == 'a' && src[pos + 2] == 'l' && src[pos + 3] == 's' && src[pos + 4] == 'e') {
                    pos += 5;
                    return JVal.FALSE_VAL;
                }
                return null;
            }
            if (c == '"') {
                String s = parseString();
                return s != null ? JVal.ofStr(s) : null;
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
            return null;
        }

        JVal parseInt() {
            boolean neg = false;
            if (src[pos] == '-') {
                neg = true;
                pos++;
            }
            if (pos >= len || src[pos] < '0' || src[pos] > '9') return null;
            long val = 0L;
            while (pos < len && src[pos] >= '0' && src[pos] <= '9') {
                val = val * 10L + (src[pos] - '0');
                pos++;
            }
            return JVal.ofInt(neg ? -val : val);
        }

        String parseString() {
            if (pos >= len || src[pos] != '"') return null;
            pos++;
            int start = pos;
            while (pos < len && src[pos] != '"' && src[pos] != '\\') {
                pos++;
            }
            if (pos < len && src[pos] == '"') {
                String s = new String(src, start, pos - start, StandardCharsets.US_ASCII);
                pos++;
                return s;
            }
            StringBuilder sb = new StringBuilder();
            sb.append(new String(src, start, pos - start, StandardCharsets.US_ASCII));
            while (pos < len) {
                byte c = src[pos++];
                if (c == '"') {
                    return sb.toString();
                }
                if (c == '\\') {
                    if (pos >= len) return null;
                    byte esc = src[pos++];
                    switch (esc) {
                        case '"': sb.append('"'); break;
                        case '\\': sb.append('\\'); break;
                        case '/': sb.append('/'); break;
                        case 'b': sb.append('\b'); break;
                        case 'f': sb.append('\f'); break;
                        case 'n': sb.append('\n'); break;
                        case 'r': sb.append('\r'); break;
                        case 't': sb.append('\t'); break;
                        default: return null;
                    }
                } else {
                    sb.append((char) (c & 0xFF));
                }
            }
            return null;
        }

        JVal parseArray() {
            pos++; // '['
            skipWS();
            List<JVal> items = new ArrayList<>();
            if (pos < len && src[pos] == ']') {
                pos++;
                return JVal.ofArr(items);
            }
            while (true) {
                JVal v = parseValue();
                if (v == null) return null;
                items.add(v);
                skipWS();
                if (pos >= len) return null;
                if (src[pos] == ',') {
                    pos++;
                    continue;
                }
                if (src[pos] == ']') {
                    pos++;
                    return JVal.ofArr(items);
                }
                return null;
            }
        }

        JVal parseObject() {
            pos++; // '{'
            skipWS();
            List<JKV> entries = new ArrayList<>();
            if (pos < len && src[pos] == '}') {
                pos++;
                return JVal.ofObj(entries);
            }
            while (true) {
                skipWS();
                String k = parseString();
                if (k == null) return null;
                skipWS();
                if (pos >= len || src[pos] != ':') return null;
                pos++;
                JVal v = parseValue();
                if (v == null) return null;
                entries.add(new JKV(k, v));
                skipWS();
                if (pos >= len) return null;
                if (src[pos] == ',') {
                    pos++;
                    continue;
                }
                if (src[pos] == '}') {
                    pos++;
                    return JVal.ofObj(entries);
                }
                return null;
            }
        }
    }

    private static long walkNodes;
    private static long walkIntSum;

    private static void walk(JVal v) {
        switch (v.kind) {
            case J_NULL:
            case J_BOOL:
            case J_STR:
                walkNodes++;
                break;
            case J_INT:
                walkNodes++;
                walkIntSum += v.iVal;
                break;
            case J_ARR:
                walkNodes++;
                for (int i = 0; i < v.arrVal.size(); i++) {
                    walk(v.arrVal.get(i));
                }
                break;
            case J_OBJ:
                walkNodes++;
                for (int i = 0; i < v.objVal.size(); i++) {
                    walk(v.objVal.get(i).val);
                }
                break;
            default:
                break;
        }
    }

    private static void appendEscapedString(ByteBuf dst, String s) {
        dst.add((byte) '"');
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            switch (c) {
                case '"': dst.addAscii("\\\""); break;
                case '\\': dst.addAscii("\\\\"); break;
                case '\b': dst.addAscii("\\b"); break;
                case '\f': dst.addAscii("\\f"); break;
                case '\n': dst.addAscii("\\n"); break;
                case '\r': dst.addAscii("\\r"); break;
                case '\t': dst.addAscii("\\t"); break;
                default: dst.add((byte) c); break;
            }
        }
        dst.add((byte) '"');
    }

    private static void serialize(ByteBuf dst, JVal v) {
        switch (v.kind) {
            case J_NULL:
                dst.addAscii("null");
                break;
            case J_BOOL:
                dst.addAscii(v.bVal ? "true" : "false");
                break;
            case J_INT:
                dst.addInt(v.iVal);
                break;
            case J_STR:
                appendEscapedString(dst, v.sVal);
                break;
            case J_ARR:
                dst.add((byte) '[');
                for (int i = 0; i < v.arrVal.size(); i++) {
                    if (i > 0) dst.add((byte) ',');
                    serialize(dst, v.arrVal.get(i));
                }
                dst.add((byte) ']');
                break;
            case J_OBJ:
                dst.add((byte) '{');
                for (int i = 0; i < v.objVal.size(); i++) {
                    if (i > 0) dst.add((byte) ',');
                    JKV kv = v.objVal.get(i);
                    appendEscapedString(dst, kv.key);
                    dst.add((byte) ':');
                    serialize(dst, kv.val);
                }
                dst.add((byte) '}');
                break;
            default:
                break;
        }
    }

    private static ByteBuf generateJSON(int n) {
        ByteBuf buf = new ByteBuf(n * 112 + 32);
        buf.addAscii("{\"items\":[");
        for (int i = 0; i < n; i++) {
            if (i > 0) buf.add((byte) ',');
            buf.addAscii("{\"id\":");
            buf.addInt(i);
            if ((i & 1) == 0) {
                buf.addAscii(",\"active\":true,\"name\":\"item_");
            } else {
                buf.addAscii(",\"active\":false,\"name\":\"item_");
            }
            buf.addInt(i);
            buf.addAscii("\",\"tags\":[");
            buf.addInt(i % 7);
            buf.add((byte) ',');
            buf.addInt((i + 1) % 7);
            buf.add((byte) ',');
            buf.addInt((i + 2) % 7);
            buf.addAscii("],\"meta\":{\"score\":");
            buf.addInt((i * 37L + 11L) % 10000L);
            buf.addAscii(",\"opt\":");
            if (i % 5 == 0) {
                buf.addAscii("null}}");
            } else {
                buf.addInt((i * 17L + 3L) % 1000L);
                buf.addAscii("}}");
            }
        }
        buf.addAscii("],\"count\":");
        buf.addInt(n);
        buf.add((byte) '}');
        return buf;
    }

    private static long fnv1a64(byte[] data, int len) {
        long h = 0xCBF29CE484222325L;
        final long prime = 1099511628211L;
        for (int i = 0; i < len; i++) {
            h ^= (data[i] & 0xFFL);
            h *= prime;
        }
        return h;
    }

    private static String solve(int n) {
        ByteBuf s = generateJSON(n);
        Parser p = new Parser(s.data, s.len);
        JVal ast = p.parseValue();
        if (ast == null) {
            System.exit(1);
        }
        p.skipWS();
        if (p.pos != p.len) {
            System.exit(1);
        }

        walkNodes = 0L;
        walkIntSum = 0L;
        walk(ast);

        ByteBuf s2 = new ByteBuf(s.len);
        serialize(s2, ast);
        if (!s2.equalsBytes(s.data, s.len)) {
            System.exit(1);
        }

        long hash = fnv1a64(s2.data, s2.len);
        return String.format(Locale.ROOT, "%d %d %s %016x\n",
            s2.len, walkNodes, Long.toUnsignedString(walkIntSum), hash);
    }

    public static void main(String[] args) {
        int n = 50;
        if (args.length > 0 && !args[0].isEmpty()) {
            try {
                int v = Integer.parseInt(args[0]);
                if (v >= 0) n = v;
            } catch (NumberFormatException ignored) {
            }
        }

        int iters = 0;
        String rawIters = System.getenv("BENCH_ITERS");
        if (rawIters != null && !rawIters.isEmpty()) {
            try { iters = Integer.parseInt(rawIters.trim()); } catch (NumberFormatException ignored) {}
        }
        if (iters > 0) {
            String out = "";
            for (int iter = 0; iter < iters; iter++) {
                long t0 = System.nanoTime();
                out = solve(n);
                long dt = System.nanoTime() - t0;
                System.err.println("ITER_NS " + dt);
            }
            System.out.print(out);
        } else {
            System.out.print(solve(n));
        }
    }
}
