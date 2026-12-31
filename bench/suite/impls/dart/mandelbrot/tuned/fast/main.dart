import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

bool inside(double x, double y) {
  final yy = y * y;
  final q = (x - 0.25) * (x - 0.25) + yy;
  if (q * (q + x - 0.25) < 0.25 * yy || (x + 1) * (x + 1) + yy < 0.0625) {
    return true;
  }
  var a = x, b = y;
  for (var i = 0; i < 50; i++) {
    final aa = a * a, bb = b * b;
    if (aa + bb > 4) return false;
    b = (a + a) * b + y;
    a = aa - bb + x;
  }
  return true;
}

Uint8List solve(int n) {
  final scale = 2.0 / n;
  final real = Float64List(n);
  for (var x = 0; x < n; x++) {
    real[x] = x * scale - 1.5;
  }
  final stride = (n + 7) ~/ 8;
  final header = 'P4\n$n $n\n'.codeUnits;
  final out = Uint8List(header.length + n * stride)..setAll(0, header);
  for (var y = 0; y < n; y++) {
    final ci = y * scale - 1.0;
    final offset = header.length + y * stride;
    final mirror = n - y;
    if (mirror < y && mirror * scale - 1.0 == -ci) {
      out.setRange(
        offset,
        offset + stride,
        out,
        header.length + mirror * stride,
      );
    } else {
      for (var x = 0; x < n; x++) {
        if (inside(real[x], ci)) out[offset + (x >> 3)] |= 128 >> (x & 7);
      }
    }
  }
  return out;
}

void main(List<String> args) {
  final n = args.isEmpty ? 200 : int.parse(args.first);
  final iters = int.tryParse(Platform.environment['BENCH_ITERS'] ?? '') ?? 0;
  late Uint8List result;
  for (var i = 0; i < max(1, iters); i++) {
    final clock = Stopwatch()..start();
    result = solve(n);
    clock.stop();
    if (iters > 0)
      stderr.writeln(
        'ITER_NS ${clock.elapsedTicks * 1000000000 ~/ clock.frequency}',
      );
  }
  stdout.add(result);
}
