import java.util.Arrays;
import java.util.Locale;

public final class Main {
    private static final int CACHE_CAP = 256;
    private static final int KEY_SPACE = 512;
    private static final long FNV_PRIME = 1099511628211L;

    private static final class LruCache {
        final int[] slotOfKey = new int[KEY_SPACE];
        final long[] keys = new long[CACHE_CAP];
        final long[] vals = new long[CACHE_CAP];
        final int[] prev = new int[CACHE_CAP];
        final int[] next = new int[CACHE_CAP];
        int head = -1;
        int tail = -1;
        int size = 0;
        long lastVal = 0L;

        LruCache() {
            Arrays.fill(slotOfKey, -1);
        }

        private void moveToFront(int idx) {
            if (idx == head) return;
            int p = prev[idx];
            int n = next[idx];
            if (p != -1) {
                next[p] = n;
            }
            if (n != -1) {
                prev[n] = p;
            } else {
                tail = p;
            }
            prev[idx] = -1;
            next[idx] = head;
            if (head != -1) {
                prev[head] = idx;
            }
            head = idx;
            if (tail == -1) {
                tail = idx;
            }
        }

        boolean get(int key) {
            int idx = slotOfKey[key];
            if (idx == -1) return false;
            moveToFront(idx);
            lastVal = vals[idx];
            return true;
        }

        boolean put(int key, long val) {
            int existing = slotOfKey[key];
            if (existing != -1) {
                vals[existing] = val;
                moveToFront(existing);
                return false;
            }
            boolean evicted = false;
            int idx;
            if (size == CACHE_CAP) {
                evicted = true;
                idx = tail;
                slotOfKey[(int) keys[idx]] = -1;
                int p = prev[idx];
                tail = p;
                if (p != -1) {
                    next[p] = -1;
                } else {
                    head = -1;
                }
            } else {
                idx = size++;
            }
            keys[idx] = key;
            vals[idx] = val;
            prev[idx] = -1;
            next[idx] = head;
            if (head != -1) {
                prev[head] = idx;
            } else {
                tail = idx;
            }
            head = idx;
            slotOfKey[key] = idx;
            return evicted;
        }
    }

    private static String solve(long n) {
        LruCache cache = new LruCache();
        long state = 0x123456789ABCDEF0L;
        long checksum = 0xCBF29CE484222325L;
        long hits = 0L;
        long misses = 0L;
        long evictions = 0L;

        for (long step = 0L; Long.compareUnsigned(step, n) < 0; step++) {
            state = state * 6364136223846793005L + 1442695040888963407L;
            long op = (state >>> 32) % 10L;
            int key = (int) ((state >>> 16) & 511L);
            if (op < 6L) {
                if (cache.get(key)) {
                    hits++;
                    checksum = (checksum ^ cache.lastVal) * FNV_PRIME;
                } else {
                    misses++;
                    checksum = (checksum ^ (key + 1L)) * FNV_PRIME;
                }
            } else {
                long val = ((state >>> 8) ^ step) & 0xFFFFFFFFL;
                if (cache.put(key, val)) {
                    evictions++;
                }
            }
        }

        for (int cur = cache.head; cur != -1; cur = cache.next[cur]) {
            long packed = (cache.keys[cur] << 32) | cache.vals[cur];
            checksum = (checksum ^ packed) * FNV_PRIME;
        }

        return String.format(Locale.ROOT, "%d %d %d %d %016x\n", hits, misses, evictions, cache.size, checksum);
    }

    public static void main(String[] args) {
        long n = 2000L;
        if (args.length > 0 && !args[0].isEmpty()) {
            try {
                n = Long.parseUnsignedLong(args[0]);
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
