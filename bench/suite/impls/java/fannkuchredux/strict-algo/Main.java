public final class Main {
    private static String solve(int n) {
        int[] perm = new int[n];
        int[] perm1 = new int[n];
        int[] count = new int[n];
        for (int i = 0; i < n; i++) {
            perm1[i] = i;
        }

        int maxFlips = 0;
        int checksum = 0;
        int permCount = 0;
        int r = n;

        while (true) {
            while (r != 1) {
                count[r - 1] = r;
                r--;
            }

            System.arraycopy(perm1, 0, perm, 0, n);
            int flips = 0;
            while (true) {
                int k = perm[0];
                if (k == 0) {
                    break;
                }
                int k2 = (k + 1) >> 1;
                for (int i = 0; i < k2; i++) {
                    int tmp = perm[i];
                    perm[i] = perm[k - i];
                    perm[k - i] = tmp;
                }
                flips++;
            }

            if (flips > maxFlips) {
                maxFlips = flips;
            }
            if ((permCount & 1) == 0) {
                checksum += flips;
            } else {
                checksum -= flips;
            }

            while (true) {
                if (r == n) {
                    return checksum + "\nPfannkuchen(" + n + ") = " + maxFlips + "\n";
                }
                int perm0 = perm1[0];
                for (int i = 0; i < r; i++) {
                    perm1[i] = perm1[i + 1];
                }
                perm1[r] = perm0;
                count[r]--;
                if (count[r] > 0) {
                    break;
                }
                r++;
            }
            permCount++;
        }
    }

    public static void main(String[] args) {
        int n = 7;
        if (args.length > 0 && !args[0].isEmpty()) {
            try {
                int v = Integer.parseInt(args[0]);
                if (v >= 1) n = v;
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
