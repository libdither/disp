import 'dart:io';
import 'dart:typed_data';

const int im = 139968;
const int ia = 3877;
const int ic = 29573;

final Uint8List alu = Uint8List.fromList(
  ('GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG'
   'GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT'
   'GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG'
   'CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA')
      .codeUnits,
);

Uint8List buildLut(List<int> chars, List<double> probs) {
  final lut = Uint8List(im);
  double cum = 0.0;
  int prev = 0;
  final last = chars.length - 1;
  for (int idx = 0; idx <= last; idx++) {
    cum += probs[idx];
    int end;
    if (idx == last) {
      end = im;
    } else {
      int limit = (cum * im).toInt();
      while (limit < im && (limit / im) < cum) {
        limit++;
      }
      while (limit > 0 && ((limit - 1) / im) >= cum) {
        limit--;
      }
      end = limit < im ? limit : im;
    }
    if (end > prev) {
      final ch = chars[idx];
      for (int i = prev; i < end; i++) {
        lut[i] = ch;
      }
      prev = end;
    }
  }
  return lut;
}

final Uint8List iubLut = buildLut(
  'acgtBDHKMNRSVWY'.codeUnits,
  [0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02],
);

final Uint8List hsLut = buildLut(
  'acgt'.codeUnits,
  [0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008],
);

int writeAscii(Uint8List buf, int pos, String s) {
  for (int i = 0; i < s.length; i++) {
    buf[pos++] = s.codeUnitAt(i);
  }
  return pos;
}

Uint8List solve(int n) {
  final h1 = '>ONE Homo sapiens alu\n';
  final h2 = '>TWO IUB ambiguity codes\n';
  final h3 = '>THREE Homo sapiens frequency\n';
  int linesFor(int len) => len <= 0 ? 0 : (len + 59) ~/ 60;
  final total = h1.length +
      2 * n +
      linesFor(2 * n) +
      h2.length +
      3 * n +
      linesFor(3 * n) +
      h3.length +
      5 * n +
      linesFor(5 * n);
  final out = Uint8List(total);
  int pos = 0;

  pos = writeAscii(out, pos, h1);
  final k = alu.length;
  final ext = Uint8List(k + 60);
  ext.setRange(0, k, alu);
  ext.setRange(k, k + 60, alu);
  int seqPos = 0;
  int rem = 2 * n;
  while (rem > 0) {
    final m = rem >= 60 ? 60 : rem;
    for (int i = 0; i < m; i++) {
      out[pos++] = ext[seqPos + i];
    }
    out[pos++] = 10;
    seqPos += m;
    if (seqPos >= k) seqPos -= k;
    rem -= m;
  }

  int seed = 42;
  pos = writeAscii(out, pos, h2);
  rem = 3 * n;
  while (rem > 0) {
    final m = rem >= 60 ? 60 : rem;
    for (int i = 0; i < m; i++) {
      seed = (seed * ia + ic) % im;
      out[pos++] = iubLut[seed];
    }
    out[pos++] = 10;
    rem -= m;
  }

  pos = writeAscii(out, pos, h3);
  rem = 5 * n;
  while (rem > 0) {
    final m = rem >= 60 ? 60 : rem;
    for (int i = 0; i < m; i++) {
      seed = (seed * ia + ic) % im;
      out[pos++] = hsLut[seed];
    }
    out[pos++] = 10;
    rem -= m;
  }

  return out;
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 1000)
      : 1000;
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
