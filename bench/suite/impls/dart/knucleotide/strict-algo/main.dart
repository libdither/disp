import 'dart:io';
import 'dart:typed_data';

const List<String> queries = [
  'GGT',
  'GGTA',
  'GGTATT',
  'GGTATTTTAATT',
  'GGTATTTTAATTTATAGT',
];

Future<Uint8List> readAllStdin() async {
  final bb = BytesBuilder(copy: false);
  await for (final chunk in stdin) {
    bb.add(chunk);
  }
  return bb.takeBytes();
}

bool isSpace(int c) => c == 32 || (c >= 9 && c <= 13);

Int8List extractThree(Uint8List data) {
  final out = Int8List(data.length);
  int size = 0;
  bool collecting = false;
  int start = 0;
  while (start < data.length) {
    int end = start;
    while (end < data.length && data[end] != 10 && data[end] != 13) {
      end++;
    }
    if (data[start] == 62) {
      if (collecting) break;
      collecting =
          end - start >= 6 &&
          String.fromCharCodes(data, start, start + 6) == '>THREE';
    } else if (collecting) {
      int stop = end;
      while (start < stop && isSpace(data[start])) {
        start++;
      }
      while (stop > start && isSpace(data[stop - 1])) {
        stop--;
      }
      for (int j = start; j < stop; j++) {
        out[size++] = baseCode(data[j]);
      }
    }
    start = end + 1;
  }
  return Int8List.sublistView(out, 0, size);
}

int baseCode(int c) {
  if (c >= 97 && c <= 122) c -= 32;
  if (c == 65) return 0;
  if (c == 67) return 1;
  if (c == 71) return 2;
  if (c == 84) return 3;
  return -1;
}

String fmtPctHalfUp(int cnt, int total) {
  final val = (200000 * cnt + total) ~/ (2 * total);
  final whole = val ~/ 1000;
  final frac = (val % 1000).toString().padLeft(3, '0');
  return '$whole.$frac';
}

String solve(Uint8List data) {
  final seq = extractThree(data);
  final n = seq.length;
  final c1 = Int64List(4);
  for (final code in seq) {
    if (code >= 0) c1[code]++;
  }

  final sb = StringBuffer();
  const bases = ['A', 'C', 'G', 'T'];
  final e1 = [0, 1, 2, 3];
  e1.sort((a, b) {
    final d = c1[b] - c1[a];
    return d != 0 ? d : a - b;
  });
  final denom1 = n > 0 ? n : 1;
  for (final idx in e1) {
    sb.writeln('${bases[idx]} ${fmtPctHalfUp(c1[idx], denom1)}');
  }
  sb.writeln();

  final c2 = Int64List(16);
  for (int i = 0; i < n - 1; i++) {
    final a = seq[i];
    final b = seq[i + 1];
    if (a >= 0 && b >= 0) c2[(a << 2) | b]++;
  }
  final e2 = List<int>.generate(16, (i) => i);
  e2.sort((a, b) {
    final d = c2[b] - c2[a];
    return d != 0 ? d : a - b;
  });
  final denom2 = n > 1 ? n - 1 : 1;
  for (final idx in e2) {
    sb.writeln(
      '${bases[idx >> 2]}${bases[idx & 3]} ${fmtPctHalfUp(c2[idx], denom2)}',
    );
  }
  sb.writeln();

  for (final q in queries) {
    final mask = (1 << (2 * q.length)) - 1;
    final counts = <int, int>{};
    int key = 0;
    int valid = 0;
    for (final code in seq) {
      if (code < 0) {
        valid = 0;
        continue;
      }
      key = ((key << 2) | code) & mask;
      if (++valid >= q.length) counts[key] = (counts[key] ?? 0) + 1;
    }
    final target = q.codeUnits.fold<int>(
      0,
      (key, c) => (key << 2) | baseCode(c),
    );
    sb.writeln('${counts[target] ?? 0}\t$q');
  }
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
