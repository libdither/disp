public final class Main {
    private static final class Node {
        final Node left;
        final Node right;

        Node(Node left, Node right) {
            this.left = left;
            this.right = right;
        }

        int check() {
            if (left == null) {
                return 1;
            }
            return 1 + left.check() + right.check();
        }
    }

    private static Node build(int depth) {
        if (depth > 0) {
            return new Node(build(depth - 1), build(depth - 1));
        }
        return new Node(null, null);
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

        int minDepth = 4;
        int maxDepth = Math.max(minDepth + 2, n);
        int stretchDepth = maxDepth + 1;

        StringBuilder sb = new StringBuilder(512);
        sb.append("stretch tree of depth ").append(stretchDepth)
          .append("\t check: ").append(build(stretchDepth).check()).append('\n');

        Node longLivedTree = build(maxDepth);

        for (int depth = minDepth; depth <= maxDepth; depth += 2) {
            int iterations = 1 << (maxDepth - depth + minDepth);
            int total = 0;
            for (int i = 0; i < iterations; i++) {
                total += build(depth).check();
            }
            sb.append(iterations).append("\t trees of depth ").append(depth)
              .append("\t check: ").append(total).append('\n');
        }

        sb.append("long lived tree of depth ").append(maxDepth)
          .append("\t check: ").append(longLivedTree.check()).append('\n');
        System.out.print(sb.toString());
    }
}
