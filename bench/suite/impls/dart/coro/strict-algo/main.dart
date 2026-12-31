import 'dart:io';

final class Stage {
  final int prime;
  Stage? next;
  Stage(this.prime);
}

String solve(int n) {
  if (n <= 0) return '';
  Stage? head;
  Stage? tail;
  int found = 0;
  int cand = 2;
  final sb = StringBuffer();

  while (found < n) {
    Stage? cur = head;
    bool passed = true;
    while (cur != null) {
      if (cand % cur.prime == 0) {
        passed = false;
        break;
      }
      cur = cur.next;
    }
    if (passed) {
      sb.writeln(cand);
      final node = Stage(cand);
      if (tail != null) {
        tail.next = node;
      } else {
        head = node;
      }
      tail = node;
      found++;
    }
    cand++;
  }
  return sb.toString();
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 100)
      : 100;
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
