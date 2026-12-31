import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

double evalA(int i, int j) {
  final ij = i + j;
  return 1.0 / ((ij * (ij + 1)) ~/ 2 + i + 1);
}

void mulAv(Float64List u, Float64List out, int n) {
  for (int i = 0; i < n; i++) {
    double s = 0.0;
    for (int j = 0; j < n; j++) {
      s += evalA(i, j) * u[j];
    }
    out[i] = s;
  }
}

void mulAtv(Float64List u, Float64List out, int n) {
  for (int i = 0; i < n; i++) {
    double s = 0.0;
    for (int j = 0; j < n; j++) {
      s += evalA(j, i) * u[j];
    }
    out[i] = s;
  }
}

void mulAtAv(Float64List u, Float64List tmp, Float64List out, int n) {
  mulAv(u, tmp, n);
  mulAtv(tmp, out, n);
}

String solve(int n) {
  final u = Float64List(n);
  final v = Float64List(n);
  final tmp = Float64List(n);
  for (int i = 0; i < n; i++) {
    u[i] = 1.0;
  }
  for (int iter = 0; iter < 10; iter++) {
    mulAtAv(u, tmp, v, n);
    mulAtAv(v, tmp, u, n);
  }
  double vBv = 0.0;
  double vv = 0.0;
  for (int i = 0; i < n; i++) {
    final vi = v[i];
    vBv += u[i] * vi;
    vv += vi * vi;
  }
  return '${sqrt(vBv / vv).toStringAsFixed(9)}\n';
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
