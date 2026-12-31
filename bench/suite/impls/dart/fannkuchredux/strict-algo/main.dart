import 'dart:io';
import 'dart:typed_data';

String solve(int n) {
  if (n <= 1) return '0\nPfannkuchen($n) = 0\n';
  final perm = Int32List(n);
  final perm1 = Int32List(n);
  final count = Int32List(n);
  for (int i = 0; i < n; i++) {
    perm1[i] = i;
    count[i] = i + 1;
  }
  int maxFlips = 0;
  int checksum = 0;
  int permIdx = 0;

  while (true) {
    int k = perm1[0];
    if (k != 0) {
      for (int i = 0; i < n; i++) {
        perm[i] = perm1[i];
      }
      int flips = 0;
      while (k != 0) {
        int lo = 0;
        int hi = k;
        while (lo < hi) {
          final t = perm[lo];
          perm[lo] = perm[hi];
          perm[hi] = t;
          lo++;
          hi--;
        }
        flips++;
        k = perm[0];
      }
      if (flips > maxFlips) maxFlips = flips;
      checksum += (permIdx & 1) == 0 ? flips : -flips;
    }
    permIdx++;
    int r = 1;
    while (true) {
      if (r == n) {
        return '$checksum\nPfannkuchen($n) = $maxFlips\n';
      }
      final p0 = perm1[0];
      for (int i = 0; i < r; i++) {
        perm1[i] = perm1[i + 1];
      }
      perm1[r] = p0;
      final c = count[r] - 1;
      count[r] = c;
      if (c > 0) break;
      count[r] = r + 1;
      r++;
    }
  }
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 7)
      : 7;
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
