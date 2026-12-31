import 'dart:io';

String solve(int n) {
  BigInt acc = BigInt.zero;
  BigInt den = BigInt.one;
  BigInt num = BigInt.one;
  final BigInt big3 = BigInt.from(3);
  final BigInt big10 = BigInt.from(10);
  int k = 0;
  int i = 0;
  final out = StringBuffer();
  final line = StringBuffer();

  while (i < n) {
    k++;
    final k2 = BigInt.from(k * 2 + 1);
    acc = (acc + (num << 1)) * k2;
    den = den * k2;
    num = num * BigInt.from(k);
    if (num > acc) continue;
    final tmp = num * big3 + acc;
    final d3 = tmp ~/ den;
    final rem = tmp - d3 * den;
    if (rem + num >= den) continue;
    line.write(d3.toInt());
    i++;
    if (line.length == 10) {
      out.write('${line.toString()}\t:$i\n');
      line.clear();
    }
    acc = (acc - den * d3) * big10;
    num = num * big10;
  }

  if (line.isNotEmpty) {
    out.write('${line.toString().padRight(10)}\t:$i\n');
  }
  return out.toString();
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 30)
      : 30;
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
