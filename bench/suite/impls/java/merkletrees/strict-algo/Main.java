import java.util.Locale;

public final class Main {
    private static final class Node {
        final long hash;
        final Node left;
        final Node right;

        Node(long hash, Node left, Node right) {
            this.hash = hash;
            this.left = left;
            this.right = right;
        }
    }

    private static long mix64(long x) {
        x = (x ^ (x >>> 30)) * 0xBF58476D1CE4E5B9L;
        x = (x ^ (x >>> 27)) * 0x94D049BB133111EBL;
        return x ^ (x >>> 31);
    }

    private static long nodeHash(long lh, long rh) {
        long rot = (rh << 17) | (rh >>> 47);
        return mix64(lh ^ rot ^ 0xD1B54A32D192ED03L);
    }

    private static Node build(int depth, long idx) {
        if (depth == 0) {
            return new Node(mix64(idx ^ 0x9E3779B97F4A7C15L), null, null);
        }
        Node left = build(depth - 1, idx << 1);
        Node right = build(depth - 1, (idx << 1) | 1L);
        return new Node(nodeHash(left.hash, right.hash), left, right);
    }

    private static long verify(Node node) {
        if (node.left == null) {
            return 1L;
        }
        if (node.hash != nodeHash(node.left.hash, node.right.hash)) {
            return 0L;
        }
        long lc = verify(node.left);
        if (lc == 0L) {
            return 0L;
        }
        long rc = verify(node.right);
        if (rc == 0L) {
            return 0L;
        }
        return 1L + lc + rc;
    }

    private static String solve(int depth) {
        Node root = build(depth, 0L);
        long verified = verify(root);
        return String.format(Locale.ROOT, "%016x %d\n", root.hash, verified);
    }

    public static void main(String[] args) {
        int depth = 10;
        if (args.length > 0 && !args[0].isEmpty()) {
            try {
                int v = Integer.parseInt(args[0]);
                if (v >= 0) depth = v;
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
                out = solve(depth);
                long dt = System.nanoTime() - t0;
                System.err.println("ITER_NS " + dt);
            }
            System.out.print(out);
        } else {
            System.out.print(solve(depth));
        }
    }
}
