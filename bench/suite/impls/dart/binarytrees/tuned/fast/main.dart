import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

class Arena {
  final Uint32List child;
  Arena(int depth) : child = Uint32List((2 << depth) - 1);

  // Allocate siblings consecutively in breadth-first order.
  void build(int depth) {
    var next = 1;
    var start = 0;
    for (var level = 0; level < depth; level++) {
      final end = next;
      while (start < end) {
        child[start++] = next;
        next += 2;
      }
    }
    child.fillRange(start, next, 0);
  }

  int check([int i = 0]) {
    final left = child[i];
    return left == 0 ? 1 : 1 + check(left) + check(left + 1);
  }
}

String solve(int size) {
  final n = max(6, size);
  final out = StringBuffer();
  final stretch = Arena(n + 1)..build(n + 1);
  out.writeln('stretch tree of depth ${n + 1}\t check: ${stretch.check()}');
  final tree = Arena(n)..build(n);
  final scratch = Arena(n);
  for (var d = 4; d <= n; d += 2) {
    final count = 1 << (n - d + 4);
    var sum = 0;
    for (var i = 0; i < count; i++) {
      scratch.build(d);
      sum += scratch.check();
    }
    out.writeln('$count\t trees of depth $d\t check: $sum');
  }
  out.writeln('long lived tree of depth $n\t check: ${tree.check()}');
  return out.toString();
}

void main(List<String> args) {
  final n = args.isEmpty ? 10 : int.parse(args.first);
  final iters = int.tryParse(Platform.environment['BENCH_ITERS'] ?? '') ?? 0;
  late String result;
  for (var i = 0; i < max(1, iters); i++) {
    final clock = Stopwatch()..start();
    result = solve(n);
    clock.stop();
    if (iters > 0)
      stderr.writeln(
        'ITER_NS ${clock.elapsedTicks * 1000000000 ~/ clock.frequency}',
      );
  }
  stdout.write(result);
}
