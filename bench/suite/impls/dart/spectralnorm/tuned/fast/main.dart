import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

Float64List row(int i, Float64List a) {
  var den = i * (i + 1) ~/ 2 + i + 1;
  for (var j = 0; j < a.length; j++) {
    a[j] = 1.0 / den;
    den += i + j + 1;
  }
  return a;
}

double dot(Float64List x, Float64List y) {
  var sum = 0.0;
  for (var i = 0; i < x.length; i++) {
    sum += x[i] * y[i];
  }
  return sum;
}

String solve(int n) {
  final matrix = n <= 4096
      ? List.generate(n, (i) => row(i, Float64List(n)))
      : null;
  final scratch = Float64List(n);

  void step(Float64List x, Float64List out) {
    out.fillRange(0, n, 0);
    final pairs = Float64x2List.view(out.buffer, 0, n ~/ 2);
    for (var i = 0; i < n; i++) {
      final a = matrix?[i] ?? row(i, scratch);
      final scale = dot(a, x);
      final values = Float64x2List.view(a.buffer, 0, pairs.length);
      final factor = Float64x2.splat(scale);
      for (var j = 0; j < pairs.length; j++) {
        pairs[j] = pairs[j] + values[j] * factor;
      }
      if (n.isOdd) out[n - 1] += a[n - 1] * scale;
    }
  }

  final u = Float64List(n)..fillRange(0, n, 1);
  final v = Float64List(n);
  for (var i = 0; i < 10; i++) {
    step(u, v);
    step(v, u);
  }
  return '${sqrt(dot(u, v) / dot(v, v)).toStringAsFixed(9)}\n';
}

void main(List<String> args) {
  final n = args.isEmpty ? 100 : int.parse(args.first);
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
