import 'dart:io';

const alu =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG"
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT"
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG"
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

void main(List<String> args) {
  final n = args.isEmpty ? 1000 : int.parse(args.first);
  var seed = 42;
  void emit(int count, int Function(int) base) {
    final out = StringBuffer();
    for (var i = 0; i < count; i++) {
      out.writeCharCode(base(i));
      if (i % 60 == 59 || i + 1 == count) out.writeln();
      if (out.length >= 65536) {
        stdout.write(out);
        out.clear();
      }
    }
    stdout.write(out);
  }

  void random(int count, String letters, List<double> limits) {
    for (var i = 1; i < limits.length; i++) {
      limits[i] += limits[i - 1];
    }
    emit(count, (_) {
      seed = (seed * 3877 + 29573) % 139968;
      return letters.codeUnitAt(limits.indexWhere((p) => p > seed / 139968));
    });
  }

  print('>ONE Homo sapiens alu');
  emit(2 * n, (i) => alu.codeUnitAt(i % alu.length));
  print('>TWO IUB ambiguity codes');
  random(3 * n, 'acgtBDHKMNRSVWY', [
    .27,
    .12,
    .12,
    .27,
    ...List.filled(11, .02),
  ]);
  print('>THREE Homo sapiens frequency');
  random(5 * n, 'acgt', [
    .302954942668,
    .1979883004921,
    .1975473066391,
    .3015094502008,
  ]);
}
