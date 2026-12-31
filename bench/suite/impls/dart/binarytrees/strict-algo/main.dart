import 'dart:io';

final class Node {
  final Node? left;
  final Node? right;
  const Node(this.left, this.right);
}

Node makeTree(int depth) {
  if (depth <= 0) return const Node(null, null);
  final d1 = depth - 1;
  return Node(makeTree(d1), makeTree(d1));
}

int checkTree(Node node) {
  final l = node.left;
  if (l == null) return 1;
  return 1 + checkTree(l) + checkTree(node.right!);
}

String solve(int n) {
  const minDepth = 4;
  final maxDepth = (minDepth + 2) > n ? (minDepth + 2) : n;
  final stretchDepth = maxDepth + 1;
  final sb = StringBuffer();
  sb.writeln('stretch tree of depth $stretchDepth\t check: ${checkTree(makeTree(stretchDepth))}');
  final longLived = makeTree(maxDepth);
  for (int depth = minDepth; depth <= maxDepth; depth += 2) {
    final iters = 1 << (maxDepth - depth + minDepth);
    int chk = 0;
    for (int i = 0; i < iters; i++) {
      chk += checkTree(makeTree(depth));
    }
    sb.writeln('$iters\t trees of depth $depth\t check: $chk');
  }
  sb.writeln('long lived tree of depth $maxDepth\t check: ${checkTree(longLived)}');
  return sb.toString();
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 10)
      : 10;
  final raw = Platform.environment['BENCH_ITERS'] ?? '';
  final iters = int.tryParse(raw) ?? 0;
  if (iters > 0) {
    final sw = Stopwatch();
    final freq = sw.frequency;
    String out = '';
    for (int i = 0; i < iters; i++) {
      sw.reset();
      sw.start();
      out = solve(n);
      sw.stop();
      final ns = (sw.elapsedTicks * 1000000000) ~/ freq;
      stderr.writeln('ITER_NS ${ns > 0 ? ns : 1}');
    }
    stdout.write(out);
  } else {
    stdout.write(solve(n));
  }
}
