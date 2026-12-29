import java.io.IOException;
import java.util.Arrays;
import java.util.Locale;

public final class Main {
    private static final byte[] BASE_ENC = new byte[256];
    private static final boolean[] IS_BASE = new boolean[256];

    static {
        BASE_ENC['a'] = 0; BASE_ENC['A'] = 0; IS_BASE['a'] = true; IS_BASE['A'] = true;
        BASE_ENC['c'] = 1; BASE_ENC['C'] = 1; IS_BASE['c'] = true; IS_BASE['C'] = true;
        BASE_ENC['g'] = 2; BASE_ENC['G'] = 2; IS_BASE['g'] = true; IS_BASE['G'] = true;
        BASE_ENC['t'] = 3; BASE_ENC['T'] = 3; IS_BASE['t'] = true; IS_BASE['T'] = true;
    }

    private static final class KmerTable {
        private long[] keys; // stored as key + 1; 0 means empty slot
        private int[] vals;
        private int mask;
        private int shift;
        private int size;
        private int limit;

        KmerTable(int capPow2) {
            int cap = Math.max(64, capPow2);
            int bits = 0;
            while ((1 << bits) < cap) {
                bits++;
            }
            int sz = 1 << bits;
            this.keys = new long[sz];
            this.vals = new int[sz];
            this.mask = sz - 1;
            this.shift = 64 - bits;
            this.size = 0;
            this.limit = (sz * 2) / 3;
        }

        private void grow() {
            long[] oldKeys = this.keys;
            int[] oldVals = this.vals;
            int newSz = oldKeys.length << 1;
            this.keys = new long[newSz];
            this.vals = new int[newSz];
            this.mask = newSz - 1;
            this.shift--;
            this.limit = (newSz * 2) / 3;
            for (int i = 0; i < oldKeys.length; i++) {
                long k = oldKeys[i];
                if (k == 0L) continue;
                int idx = (int) ((k * 0x9E3779B97F4A7C15L) >>> this.shift) & this.mask;
                while (this.keys[idx] != 0L) {
                    idx = (idx + 1) & this.mask;
                }
                this.keys[idx] = k;
                this.vals[idx] = oldVals[i];
            }
        }

        void inc(long key) {
            if (this.size >= this.limit) {
                grow();
            }
            long k = key + 1L;
            int idx = (int) ((k * 0x9E3779B97F4A7C15L) >>> this.shift) & this.mask;
            while (true) {
                long ek = this.keys[idx];
                if (ek == k) {
                    this.vals[idx]++;
                    return;
                }
                if (ek == 0L) {
                    this.keys[idx] = k;
                    this.vals[idx] = 1;
                    this.size++;
                    return;
                }
                idx = (idx + 1) & this.mask;
            }
        }

        int get(long key) {
            long k = key + 1L;
            int idx = (int) ((k * 0x9E3779B97F4A7C15L) >>> this.shift) & this.mask;
            while (true) {
                long ek = this.keys[idx];
                if (ek == k) {
                    return this.vals[idx];
                }
                if (ek == 0L) {
                    return 0;
                }
                idx = (idx + 1) & this.mask;
            }
        }
    }

    private static final class FreqEntry implements Comparable<FreqEntry> {
        final String key;
        final long count;

        FreqEntry(String key, long count) {
            this.key = key;
            this.count = count;
        }

        @Override
        public int compareTo(FreqEntry o) {
            int cmp = Long.compare(o.count, this.count);
            if (cmp != 0) return cmp;
            return this.key.compareTo(o.key);
        }
    }

    private static byte[] readSectionThree(byte[] raw) {
        int n = raw.length;
        int pos = 0;
        boolean inThree = false;
        byte[] seq = new byte[Math.max(1024, n / 2)];
        int seqLen = 0;

        while (pos < n) {
            int lineStart = pos;
            while (pos < n && raw[pos] != '\n') {
                pos++;
            }
            int lineEnd = pos;
            if (pos < n) pos++; // skip '\n'

            if (lineStart < lineEnd && raw[lineStart] == '>') {
                if (inThree) {
                    break;
                }
                if (lineEnd - lineStart >= 6
                    && raw[lineStart + 1] == 'T'
                    && raw[lineStart + 2] == 'H'
                    && raw[lineStart + 3] == 'R'
                    && raw[lineStart + 4] == 'E'
                    && raw[lineStart + 5] == 'E') {
                    inThree = true;
                }
            } else if (inThree) {
                for (int i = lineStart; i < lineEnd; i++) {
                    int b = raw[i] & 0xFF;
                    if (IS_BASE[b]) {
                        if (seqLen == seq.length) {
                            seq = Arrays.copyOf(seq, seq.length << 1);
                        }
                        seq[seqLen++] = BASE_ENC[b];
                    }
                }
            }
        }
        return Arrays.copyOf(seq, seqLen);
    }

    private static void appendFreqs(StringBuilder sb, FreqEntry[] entries, int total) {
        Arrays.sort(entries);
        long denom = Math.max(1L, (long) total);
        for (FreqEntry e : entries) {
            long scaled = (200000L * e.count + denom) / (2L * denom);
            sb.append(String.format(Locale.ROOT, "%s %d.%03d\n", e.key, scaled / 1000L, scaled % 1000L));
        }
    }

    private static int countPattern(byte[] seq, String pat) {
        int k = pat.length();
        if (seq.length < k) {
            return 0;
        }
        int initCap = 64;
        if (k == 4) {
            initCap = 512;
        } else if (k == 6) {
            initCap = 8192;
        } else if (k >= 12) {
            int est = Math.min(seq.length, 1 << 20);
            initCap = 1024;
            while (initCap < est) {
                initCap <<= 1;
            }
        }

        KmerTable ht = new KmerTable(initCap);
        long mask = (1L << (2 * k)) - 1L;
        long key = 0L;
        for (int i = 0; i < k - 1; i++) {
            key = (key << 2) | (seq[i] & 0xFFL);
        }
        for (int i = k - 1; i < seq.length; i++) {
            key = ((key << 2) | (seq[i] & 0xFFL)) & mask;
            ht.inc(key);
        }

        long target = 0L;
        for (int i = 0; i < k; i++) {
            target = (target << 2) | (BASE_ENC[pat.charAt(i) & 0xFF] & 0xFFL);
        }
        return ht.get(target);
    }

    private static String solve(byte[] raw) {
        byte[] seq = readSectionThree(raw);

        long[] c1 = new long[4];
        for (byte b : seq) {
            c1[b]++;
        }
        long[] c2 = new long[16];
        for (int i = 0; i + 1 < seq.length; i++) {
            c2[(seq[i] << 2) | seq[i + 1]]++;
        }

        String bases = "ACGT";
        FreqEntry[] e1 = new FreqEntry[4];
        for (int i = 0; i < 4; i++) {
            e1[i] = new FreqEntry(bases.substring(i, i + 1), c1[i]);
        }
        FreqEntry[] e2 = new FreqEntry[16];
        for (int i = 0; i < 4; i++) {
            for (int j = 0; j < 4; j++) {
                e2[i * 4 + j] = new FreqEntry("" + bases.charAt(i) + bases.charAt(j), c2[i * 4 + j]);
            }
        }

        StringBuilder sb = new StringBuilder(1024);
        appendFreqs(sb, e1, seq.length);
        sb.append('\n');
        appendFreqs(sb, e2, Math.max(1, seq.length - 1));
        sb.append('\n');

        String[] patterns = {
            "GGT",
            "GGTA",
            "GGTATT",
            "GGTATTTTAATT",
            "GGTATTTTAATTTATAGT"
        };
        for (String pat : patterns) {
            sb.append(countPattern(seq, pat)).append('\t').append(pat).append('\n');
        }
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
