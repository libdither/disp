import 'dart:io';
import 'dart:typed_data';

Uint8List solve(int n) {
  final header = 'P4\n$n $n\n'.codeUnits;
  final rowBytes = (n + 7) >> 3;
  final out = Uint8List(header.length + n * rowBytes);
  for (int i = 0; i < header.length; i++) {
    out[i] = header[i];
  }
  int pos = header.length;
  final invN = 2.0 / n;
  final crs = Float64List(n);
  for (int x = 0; x < n; x++) {
    crs[x] = x * invN - 1.5;
  }

  for (int y = 0; y < n; y++) {
    final ci = y * invN - 1.0;
    int bitAcc = 0;
    int bitNum = 0;
    for (int x = 0; x < n; x++) {
      final cr = crs[x];
      double zr = cr;
      double zi = ci;
      int bit = 1;
      for (int it = 0; it < 50; it++) {
        final tr = zr * zr;
        final ti = zi * zi;
        if (tr + ti > 4.0) {
          bit = 0;
          break;
        }
        zi = (zr + zr) * zi + ci;
        zr = tr - ti + cr;
      }
      bitAcc = (bitAcc << 1) | bit;
      bitNum++;
      if (bitNum == 8) {
        out[pos++] = bitAcc;
        bitAcc = 0;
        bitNum = 0;
      }
    }
    if (bitNum > 0) {
      out[pos++] = bitAcc << (8 - bitNum);
    }
  }
  return out;
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 200)
      : 200;
  final raw = Platform.environment['BENCH_ITERS'] ?? '';
  final iters = int.tryParse(raw) ?? 0;
  if (iters > 0) {
    final sw = Stopwatch();
    final freq = sw.frequency;
    Uint8List out = Uint8List(0);
    for (int i = 0; i < iters; i++) {
      sw.reset();
      sw.start();
      out = solve(n);
      sw.stop();
      final ns = (sw.elapsedTicks * 1000000000) ~/ freq;
      stderr.writeln('ITER_NS ${ns > 0 ? ns : 1}');
    }
    stdout.add(out);
  } else {
    stdout.add(solve(n));
  }
}
