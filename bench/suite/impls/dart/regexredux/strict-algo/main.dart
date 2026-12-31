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

List<int> countVariants(Uint8List seq) {
  final codes = Int8List(256)..fillRange(0, 256, -1);
  for (int i = 0; i < 4; i++) {
    codes['ACGT'.codeUnitAt(i)] = codes['acgt'.codeUnitAt(i)] = i;
  }
  final lookup = Int8List(65536)..fillRange(0, 65536, -1);
  for (final word in ['agggtaaa', 'tttaccct']) {
    final key = word.codeUnits.fold<int>(0, (key, c) => (key << 2) | codes[c]);
    lookup[key] = 0;
    for (int i = 0; i < 8; i++) {
      for (int change = 1; change <= 3; change++) {
        final variant = key ^ (change << (2 * (7 - i)));
        lookup[variant] = word == 'agggtaaa' ? i + 1 : 8 - i;
      }
    }
  }

  final counts = List.filled(9, 0);
  final available = List.filled(9, 0);
  int key = 0;
  int valid = 0;
  for (int i = 0; i < seq.length; i++) {
    final base = codes[seq[i]];
    if (base < 0) {
      valid = 0;
      continue;
    }
    key = ((key << 2) | base) & 0xffff;
    final id = lookup[key];
    if (++valid >= 8 && id >= 0 && i - 7 >= available[id]) {
      counts[id]++;
      available[id] = i + 1;
    }
  }
  return counts;
}

Uint8List substitute(
  Uint8List src,
  Uint8List dst,
  List<String> patterns,
  String replacement,
) {
  final width = patterns.first.length;
  final bytes = replacement.codeUnits;
  int i = 0;
  int j = 0;
  scan:
  while (i < src.length) {
    if (i + width <= src.length) {
      for (final pattern in patterns) {
        int k = 0;
        while (k < width && src[i + k] == pattern.codeUnitAt(k)) {
          k++;
        }
        if (k == width) {
          dst.setRange(j, j + bytes.length, bytes);
          j += bytes.length;
          i += width;
          continue scan;
        }
      }
    }
    dst[j++] = src[i++];
  }
  return Uint8List.sublistView(dst, 0, j);
}

Uint8List collapse(
  Uint8List src,
  Uint8List dst,
  String open,
  String close,
  String replacement,
  int min,
) {
  int i = 0;
  int j = 0;
  while (i < src.length) {
    if (src[i] == open.codeUnitAt(0)) {
      final end = src.indexOf(close.codeUnitAt(0), i + 1);
      if (end < 0) {
        dst.setRange(j, j + src.length - i, src, i);
        j += src.length - i;
        break;
      }
      if (end - i - 1 >= min) {
        dst[j++] = replacement.codeUnitAt(0);
        i = end + 1;
        continue;
      }
    }
    dst[j++] = src[i++];
  }
  return Uint8List.sublistView(dst, 0, j);
}

String solve(Uint8List data) {
  final last = data.lastIndexOf(10);
  final a = Uint8List(data.length * 3 ~/ 2);
  int clen = 0;
  for (int i = 0; i < data.length; i++) {
    if (data[i] == 62 && i < last) {
      i = data.indexOf(10, i);
    } else if (data[i] != 10) {
      a[clen++] = data[i];
    }
  }
  var seq = Uint8List.sublistView(a, 0, clen);
  final counts = countVariants(seq);
  final sb = StringBuffer();
  for (int i = 0; i < variants.length; i++) {
    sb.writeln('${variants[i]} ${counts[i]}');
  }

  final b = Uint8List(clen * 3 ~/ 2);
  seq = substitute(seq, b, ['tHaN', 'tHat'], '<4>');
  seq = substitute(seq, a, ['aND', 'caN', 'HaD', 'HaS', 'WaS'], '<3>');
  seq = substitute(seq, b, ['aN', 'aS', 'at', 'BY'], '<2>');
  seq = collapse(seq, a, '<', '>', '|', 0);
  seq = collapse(seq, b, '|', '|', '-', 1);
  sb.writeln('\n${data.length}\n$clen\n${seq.length}');
  return sb.toString();
}

Future<void> main(List<String> args) async {
  final data = await readAllStdin();
  final raw = Platform.environment['BENCH_ITERS'] ?? '';
  final iters = int.tryParse(raw) ?? 0;
  if (iters > 0) {
    final sw = Stopwatch();
    String out = '';
    for (int i = 0; i < iters; i++) {
      sw.reset();
      sw.start();
      out = solve(data);
      sw.stop();
      final ns = sw.elapsedMicroseconds * 1000;
      stderr.writeln('ITER_NS ${ns > 0 ? ns : 1}');
    }
    stdout.write(out);
  } else {
    stdout.write(solve(data));
  }
}
