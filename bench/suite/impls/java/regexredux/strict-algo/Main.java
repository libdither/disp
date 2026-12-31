import java.io.IOException;
import java.util.Arrays;

public final class Main {
    private static final String[] VARIANT_NAMES = {
        "agggtaaa|tttaccct",
        "[cgt]gggtaaa|tttaccc[acg]",
        "a[act]ggtaaa|tttacc[agt]t",
        "ag[act]gtaaa|tttac[agt]ct",
        "agg[act]taaa|ttta[agt]cct",
        "aggg[acg]aaa|ttt[cgt]ccct",
        "agggt[cgt]aa|tt[acg]accct",
        "agggta[cgt]a|t[acg]taccct",
        "agggtaa[cgt]|[acg]ttaccct"
    };

    private static final class ByteBuf {
        byte[] data;
        int len;

        ByteBuf(int cap) {
            this.data = new byte[Math.max(16, cap)];
            this.len = 0;
        }

        void reset() {
            this.len = 0;
        }

        void ensure(int extra) {
            if (len + extra > data.length) {
                int next = Math.max(data.length << 1, len + extra);
                data = Arrays.copyOf(data, next);
            }
        }

        void add(byte b) {
            if (len == data.length) {
                data = Arrays.copyOf(data, data.length << 1);
            }
            data[len++] = b;
        }

        void add3(byte b0, byte b1, byte b2) {
            ensure(3);
            data[len++] = b0;
            data[len++] = b1;
            data[len++] = b2;
        }

        void addRange(byte[] src, int off, int count) {
            if (count <= 0) return;
            ensure(count);
            System.arraycopy(src, off, data, len, count);
            len += count;
        }
    }

    private static int encode8(int[] b) {
        return (b[0] << 14) | (b[1] << 12) | (b[2] << 10) | (b[3] << 8)
             | (b[4] << 6) | (b[5] << 4) | (b[6] << 2) | b[7];
    }

    private static byte[] buildVariantLUT() {
        byte[] lut = new byte[65536];
        Arrays.fill(lut, (byte) -1);
        int[] fwd = {0, 2, 2, 2, 3, 0, 0, 0}; // agggtaaa
        int[] rev = {3, 3, 3, 0, 1, 1, 1, 3}; // tttaccct

        lut[encode8(fwd)] = 0;
        lut[encode8(rev)] = 0;

        for (int pos = 0; pos < 8; pos++) {
            for (int alt = 0; alt < 4; alt++) {
                if (alt != fwd[pos]) {
                    int[] m = fwd.clone();
                    m[pos] = alt;
                    lut[encode8(m)] = (byte) (pos + 1);
                }
                if (alt != rev[pos]) {
                    int[] m = rev.clone();
                    m[pos] = alt;
                    lut[encode8(m)] = (byte) (8 - pos);
                }
            }
        }
        return lut;
    }

    private static int indexByte(byte[] arr, int from, int end, byte target) {
        for (int i = from; i < end; i++) {
            if (arr[i] == target) return i;
        }
        return -1;
    }

    private static ByteBuf stripHeadersAndNewlines(byte[] raw) {
        ByteBuf dst = new ByteBuf(raw.length);
        int n = raw.length;
        int i = 0;
        while (i < n) {
            if (raw[i] == '>') {
                int nl = indexByte(raw, i, n, (byte) '\n');
                if (nl >= 0) {
                    i = nl + 1;
                    continue;
                }
            }
            if (raw[i] == '\n') {
                i++;
                continue;
            }
            dst.add(raw[i]);
            i++;
        }
        return dst;
    }

    private static int[] countVariants(byte[] seq, int len) {
        byte[] baseCode = new byte[256];
        Arrays.fill(baseCode, (byte) 4);
        baseCode['a'] = 0; baseCode['A'] = 0;
        baseCode['c'] = 1; baseCode['C'] = 1;
        baseCode['g'] = 2; baseCode['G'] = 2;
        baseCode['t'] = 3; baseCode['T'] = 3;

        byte[] lut = buildVariantLUT();
        int[] counts = new int[9];
        int[] lastEnd = new int[9];
        int win = 0;
        int valid = 0;

        for (int i = 0; i < len; i++) {
            int c = baseCode[seq[i] & 0xFF];
            if (c < 4) {
                win = ((win << 2) | c) & 0xFFFF;
                valid++;
                if (valid >= 8) {
                    int p = lut[win];
                    if (p >= 0) {
                        int start = i - 7;
                        if (start >= lastEnd[p]) {
                            counts[p]++;
                            lastEnd[p] = i + 1;
                        }
                    }
                }
            } else {
                valid = 0;
            }
        }
        return counts;
    }

    // Pass 1: tHa[Nt] -> <4>
    private static void subPass1(ByteBuf src, ByteBuf dst) {
        dst.reset();
        byte[] s = src.data;
        int n = src.len;
        int i = 0;
        while (i < n) {
            if (i + 3 < n && s[i] == 't' && s[i + 1] == 'H' && s[i + 2] == 'a'
                && (s[i + 3] == 'N' || s[i + 3] == 't')) {
                dst.add3((byte) '<', (byte) '4', (byte) '>');
                i += 4;
            } else {
                dst.add(s[i++]);
            }
        }
    }

    // Pass 2: aND|caN|Ha[DS]|WaS -> <3>
    private static void subPass2(ByteBuf src, ByteBuf dst) {
        dst.reset();
        byte[] s = src.data;
        int n = src.len;
        int i = 0;
        while (i < n) {
            if (i + 2 < n) {
                byte b0 = s[i], b1 = s[i + 1], b2 = s[i + 2];
                if ((b0 == 'a' && b1 == 'N' && b2 == 'D')
                    || (b0 == 'c' && b1 == 'a' && b2 == 'N')
                    || (b0 == 'H' && b1 == 'a' && (b2 == 'D' || b2 == 'S'))
                    || (b0 == 'W' && b1 == 'a' && b2 == 'S')) {
                    dst.add3((byte) '<', (byte) '3', (byte) '>');
                    i += 3;
                    continue;
                }
            }
            dst.add(s[i++]);
        }
    }

    // Pass 3: a[NSt]|BY -> <2>
    private static void subPass3(ByteBuf src, ByteBuf dst) {
        dst.reset();
        byte[] s = src.data;
        int n = src.len;
        int i = 0;
        while (i < n) {
            if (i + 1 < n) {
                byte b0 = s[i], b1 = s[i + 1];
                if ((b0 == 'a' && (b1 == 'N' || b1 == 'S' || b1 == 't'))
                    || (b0 == 'B' && b1 == 'Y')) {
                    dst.add3((byte) '<', (byte) '2', (byte) '>');
                    i += 2;
                    continue;
                }
            }
            dst.add(s[i++]);
        }
    }

    // Pass 4: <[^>]*> -> |
    private static void subPass4(ByteBuf src, ByteBuf dst) {
        dst.reset();
        byte[] s = src.data;
        int n = src.len;
        int i = 0;
        while (i < n) {
            int lt = indexByte(s, i, n, (byte) '<');
            if (lt < 0) {
                dst.addRange(s, i, n - i);
                break;
            }
            dst.addRange(s, i, lt - i);
            int gt = indexByte(s, lt + 1, n, (byte) '>');
            if (gt < 0) {
                dst.addRange(s, lt, n - lt);
                break;
            }
            dst.add((byte) '|');
            i = gt + 1;
        }
    }

    // Pass 5: \|[^|][^|]*\| -> -
    private static void subPass5(ByteBuf src, ByteBuf dst) {
        dst.reset();
        byte[] s = src.data;
        int n = src.len;
        int i = 0;
        while (i < n) {
            int bar = indexByte(s, i, n, (byte) '|');
            if (bar < 0) {
                dst.addRange(s, i, n - i);
                break;
            }
            dst.addRange(s, i, bar - i);
            i = bar;
            if (i + 2 < n && s[i + 1] != '|') {
                int end = indexByte(s, i + 2, n, (byte) '|');
                if (end >= 0) {
                    dst.add((byte) '-');
                    i = end + 1;
                    continue;
                }
                dst.addRange(s, i, n - i);
                break;
            }
            dst.add((byte) '|');
            i++;
        }
    }

    private static String solve(byte[] raw) {
        int ilen = raw.length;
        ByteBuf stripped = stripHeadersAndNewlines(raw);
        int clen = stripped.len;

        int[] counts = countVariants(stripped.data, stripped.len);

        int cap = clen + (clen >>> 3) + 16;
        ByteBuf bufA = new ByteBuf(cap);
        ByteBuf bufB = new ByteBuf(cap);

        subPass1(stripped, bufA);
        subPass2(bufA, bufB);
        subPass3(bufB, bufA);
        subPass4(bufA, bufB);
        subPass5(bufB, bufA);
        int flen = bufA.len;

        StringBuilder sb = new StringBuilder(512);
        for (int i = 0; i < VARIANT_NAMES.length; i++) {
            sb.append(VARIANT_NAMES[i]).append(' ').append(counts[i]).append('\n');
        }
        sb.append('\n').append(ilen).append('\n').append(clen).append('\n').append(flen).append('\n');
        return sb.toString();
    }

    public static void main(String[] args) throws IOException {
        byte[] raw = System.in.readAllBytes();
        int iters = 0;
        String rawIters = System.getenv("BENCH_ITERS");
        if (rawIters != null && !rawIters.isEmpty()) {
            try { iters = Integer.parseInt(rawIters.trim()); } catch (NumberFormatException ignored) {}
        }
        if (iters > 0) {
            String out = "";
            for (int iter = 0; iter < iters; iter++) {
                long t0 = System.nanoTime();
                out = solve(raw);
                long dt = System.nanoTime() - t0;
                System.err.println("ITER_NS " + dt);
            }
            System.out.print(out);
        } else {
            System.out.print(solve(raw));
        }
    }
}
