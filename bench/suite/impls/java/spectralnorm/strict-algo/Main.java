import java.util.Locale;

public final class Main {
    private static double evalA(int i, int j) {
        long s = (long) i + (long) j;
        return 1.0 / (double) ((s * (s + 1L)) / 2L + (long) i + 1L);
    }

    private static void mulAv(int n, double[] v, double[] av) {
        for (int i = 0; i < n; i++) {
            double sum = 0.0;
            for (int j = 0; j < n; j++) {
                sum += evalA(i, j) * v[j];
            }
            av[i] = sum;
        }
    }

    private static void mulAtv(int n, double[] v, double[] atv) {
        for (int i = 0; i < n; i++) {
            double sum = 0.0;
            for (int j = 0; j < n; j++) {
                sum += evalA(j, i) * v[j];
            }
            atv[i] = sum;
        }
    }

    private static void mulAtAv(int n, double[] v, double[] atav, double[] tmp) {
        mulAv(n, v, tmp);
        mulAtv(n, tmp, atav);
    }

    private static String solve(int n) {
        double[] u = new double[n];
        double[] v = new double[n];
        double[] tmp = new double[n];
        for (int i = 0; i < n; i++) {
            u[i] = 1.0;
        }

        for (int i = 0; i < 10; i++) {
            mulAtAv(n, u, v, tmp);
            mulAtAv(n, v, u, tmp);
        }

        double vBv = 0.0;
        double vv = 0.0;
        for (int i = 0; i < n; i++) {
            vBv += u[i] * v[i];
            vv += v[i] * v[i];
        }

        return String.format(Locale.ROOT, "%.9f\n", Math.sqrt(vBv / vv));
    }

    public static void main(String[] args) {
        int n = 100;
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
