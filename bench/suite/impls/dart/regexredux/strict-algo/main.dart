import 'dart:io';
import 'dart:typed_data';

const List<String> variants = [
  'agggtaaa|tttaccct',
  '[cgt]gggtaaa|tttaccc[acg]',
  'a[act]ggtaaa|tttacc[agt]t',
  'ag[act]gtaaa|tttac[agt]ct',
  'agg[act]taaa|ttta[agt]cct',
  'aggg[acg]aaa|ttt[cgt]ccct',
  'agggt[cgt]aa|tt[acg]accct',
  'agggta[cgt]a|t[acg]taccct',
  'agggtaa[cgt]|[acg]ttaccct',
];

Future<Uint8List> readAllStdin() async {
  final bb = BytesBuilder(copy: false);
  await for (final chunk in stdin) {
    bb.add(chunk);
  }
  return bb.takeBytes();
}

String solve(Uint8List data) {
  final ilen = data.length;
  final stripped = Uint8List(ilen);
  int clen = 0;
  int i = 0;
  while (i < ilen) {
    final b = data[i];
    if (b == 62) {
      int nl = -1;
      for (int j = i + 1; j < ilen; j++) {
        if (data[j] == 10) {
          nl = j;
          break;
        }
      }
      if (nl == -1) {
        stripped[clen++] = b;
        i++;
      } else {
        i = nl + 1;
      }
    } else if (b == 10) {
      i++;
    } else {
      stripped[clen++] = b;
      i++;
    }
  }
  final seq = String.fromCharCodes(stripped, 0, clen);
  final sb = StringBuffer();
  for (final pat in variants) {
    final rx = RegExp(pat, caseSensitive: false);
    final cnt = rx.allMatches(seq).length;
    sb.writeln('$pat $cnt');
  }
  String subbed = seq;
  subbed = subbed.replaceAll(RegExp(r'tHa[Nt]'), '<4>');
  subbed = subbed.replaceAll(RegExp(r'aND|caN|Ha[DS]|WaS'), '<3>');
  subbed = subbed.replaceAll(RegExp(r'a[NSt]|BY'), '<2>');
  subbed = subbed.replaceAll(RegExp(r'<[^>]*>'), '|');
  subbed = subbed.replaceAll(RegExp(r'\|[^|][^|]*\|'), '-');
  sb.writeln();
  sb.writeln(ilen);
  sb.writeln(clen);
  sb.writeln(subbed.length);
  return sb.toString();
}

Future<void> main(List<String> args) async {
  final data = await readAllStdin();
  final raw = Platform.environment['BENCH_ITERS'] ?? '';
  final iters = int.tryParse(raw) ?? 0;
  if (iters > 0) {
    final sw = Stopwatch();
    final freq = sw.frequency;
    String out = '';
    for (int i = 0; i < iters; i++) {
      sw.reset();
      sw.start();
      out = solve(data);
      sw.stop();
      final ns = (sw.elapsedTicks * 1000000000) ~/ freq;
      stderr.writeln('ITER_NS ${ns > 0 ? ns : 1}');
    }
    stdout.write(out);
  } else {
    stdout.write(solve(data));
  }
}
