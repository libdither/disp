public final class Main {
    private static final class Node {
        final Node left;
        final Node right;

        Node(Node left, Node right) {
            this.left = left;
            this.right = right;
        }

        long check() {
            if (left == null) {
                return 1L;
            }
            return 1L + left.check() + right.check();
        }
    }

    private static Node build(int depth) {
        if (depth > 0) {
            return new Node(build(depth - 1), build(depth - 1));
        }
        return new Node(null, null);
    }

    private static String solve(int n) {
        int minDepth = 4;
        int maxDepth = Math.max(minDepth + 2, n);
        int stretchDepth = maxDepth + 1;

        StringBuilder sb = new StringBuilder(512);
        sb.append("stretch tree of depth ").append(stretchDepth)
          .append("\t check: ").append(build(stretchDepth).check()).append('\n');

        Node longLivedTree = build(maxDepth);

        for (int depth = minDepth; depth <= maxDepth; depth += 2) {
            long iterations = 1L << (maxDepth - depth + minDepth);
            long total = 0L;
            for (long i = 0; i < iterations; i++) {
                total += build(depth).check();
            }
            sb.append(iterations).append("\t trees of depth ").append(depth)
              .append("\t check: ").append(total).append('\n');
        }

        sb.append("long lived tree of depth ").append(maxDepth)
          .append("\t check: ").append(longLivedTree.check()).append('\n');
        return sb.toString();
    }

    public static void main(String[] args) {
        int n = 10;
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
