import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

const alu =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG"
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT"
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG"
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

const modulus = 139968;

Uint8List table(String letters, List<double> probabilities) {
  final lut = Uint8List(modulus);
  var start = 0;
  var limit = 0.0;
  for (var i = 0; i < letters.length; i++) {
    limit += probabilities[i];
    final end = min(modulus, (limit * modulus).ceil());
    lut.fillRange(start, end, letters.codeUnitAt(i));
    start = end;
  }
  return lut;
}

final iub = table('acgtBDHKMNRSVWY', [
  .27,
  .12,
  .12,
  .27,
  ...List.filled(11, .02),
]);
final human = table('acgt', [
  .302954942668,
  .1979883004921,
  .1975473066391,
  .3015094502008,
]);

Uint8List solve(int n) {
  const first = '>ONE Homo sapiens alu\n';
  const second = '>TWO IUB ambiguity codes\n';
  const third = '>THREE Homo sapiens frequency\n';
  int lines(int count) => (count + 59) ~/ 60;
  final headers = first.length + second.length + third.length;
  final out = Uint8List(
    headers + 10 * n + lines(2 * n) + lines(3 * n) + lines(5 * n),
  );
  var pos = 0;

  // The generator cycles after visiting all residues. Reuse that period for both alphabets.
  final period = min(8 * n, modulus);
  final ambiguity = Uint8List(period + 60);
  final frequency = Uint8List(period + 60);
  final firstTable = iub, secondTable = human;
  var seed = 42;
  for (var i = 0; i < period; i++) {
    seed = (seed * 3877 + 29573) % modulus;
    ambiguity[i] = firstTable[seed];
    frequency[i] = secondTable[seed];
  }

  final dest = ByteData.sublistView(out);
  void emit(String header, int count, Uint8List bases, int offset) {
    out.setAll(pos, header.codeUnits);
    pos += header.length;
    final length = bases.length - 60;
    bases.setRange(length, length + min(60, length), bases);
    final src = ByteData.sublistView(bases);
    while (count >= 60) {
      for (var i = 0; i < 56; i += 8) {
        dest.setUint64(
          pos + i,
          src.getUint64(offset + i, Endian.host),
          Endian.host,
        );
      }
      dest.setUint32(
        pos + 56,
        src.getUint32(offset + 56, Endian.host),
        Endian.host,
      );
      out[pos + 60] = 10;
      pos += 61;
      count -= 60;
      offset += 60;
      if (offset >= length) offset -= length;
    }
    if (count > 0) {
      out.setRange(pos, pos + count, bases, offset);
      pos += count;
      out[pos++] = 10;
    }
  }

  final repeat = Uint8List(alu.length + 60)..setAll(0, alu.codeUnits);
  emit(first, 2 * n, repeat, 0);
  emit(second, 3 * n, ambiguity, 0);
  emit(third, 5 * n, frequency, 3 * n % modulus);
  return out;
}

void main(List<String> args) {
  final n = args.isEmpty ? 1000 : int.parse(args.first);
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
