import 'dart:io';
import 'dart:isolate';
import 'dart:math';
import 'dart:typed_data';

(int, int) block(int n, int offset) {
  final p = Int32List(n);
  final work = Int32List(n);
  final count = Int32List(n);
  for (var i = 0; i < n; i++) {
    p[i] = (i + offset) % n;
  }

  // A rotation covers (n-1)! permutations, even except when n = 2.
  var sign = n == 2 && offset == 1 ? -1 : 1;
  var sum = 0, best = 0;
  while (true) {
    var k = p[0];
    if (k != 0) {
      var flips = 1;
      if (p[k] != 0) {
        for (var i = 1; i < n; i++) {
          work[i] = p[i];
        }
        while (work[k] != 0) {
          final next = work[k];
          work[k] = k;
          for (int i = 1, j = k - 1; i < j; i++, j--) {
            final tmp = work[i];
            work[i] = work[j];
            work[j] = tmp;
          }
          k = next;
          flips++;
        }
      }
      sum += sign * flips;
      best = max(best, flips);
    }
    sign = -sign;
    var r = 1;
    while (r < n - 1) {
      final first = p[0];
      for (var i = 0; i < r; i++) {
        p[i] = p[i + 1];
      }
      p[r] = first;
      if (++count[r] <= r) break;
      count[r++] = 0;
    }
    if (r >= n - 1) return (sum, best);
  }
}

Future<String> solve(int n) async {
  final workers = n < 8 ? 1 : min(3, Platform.numberOfProcessors);
  (int, int) run(int worker) {
    var sum = 0, best = 0;
    for (var i = worker; i < n; i += workers) {
      final (partial, flips) = block(n, i);
      sum += partial;
      best = max(best, flips);
    }
    return (sum, best);
  }

  final blocks = workers == 1
      ? [run(0)]
      : await Future.wait(
          List.generate(workers, (i) => Isolate.run(() => run(i))),
        );
  var sum = 0, best = 0;
  for (final (partial, flips) in blocks) {
    sum += partial;
    best = max(best, flips);
  }
  return '$sum\nPfannkuchen($n) = $best\n';
}

Future<void> main(List<String> args) async {
  final n = args.isEmpty ? 7 : int.parse(args.first);
  final iters = int.tryParse(Platform.environment['BENCH_ITERS'] ?? '') ?? 0;
  late String result;
  for (var i = 0; i < max(1, iters); i++) {
    final clock = Stopwatch()..start();
    result = await solve(n);
    clock.stop();
    if (iters > 0)
      stderr.writeln(
        'ITER_NS ${clock.elapsedTicks * 1000000000 ~/ clock.frequency}',
      );
  }
  stdout.write(result);
}
