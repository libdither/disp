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

Uint8List extractThree(Uint8List data) {
  final len = data.length;
  final out = Uint8List(len);
  int outLen = 0;
  bool collecting = false;
  int i = 0;
  while (i < len) {
    int end = i;
    while (end < len && data[end] != 10) {
      end++;
    }
    int lineEnd = end;
    if (lineEnd > i && data[lineEnd - 1] == 13) lineEnd--;
    if (i < lineEnd && data[i] == 62) {
      if (collecting) break;
      if (lineEnd - i >= 6 &&
          data[i + 1] == 84 &&
          data[i + 2] == 72 &&
          data[i + 3] == 82 &&
          data[i + 4] == 69 &&
          data[i + 5] == 69) {
        collecting = true;
      }
    } else if (collecting) {
      for (int j = i; j < lineEnd; j++) {
        int c = data[j];
        if (c == 32 || c == 9) continue;
        if (c >= 97 && c <= 122) c -= 32;
        out[outLen++] = c;
      }
    }
    i = end + 1;
  }
  return Uint8List.sublistView(out, 0, outLen);
}

int baseCode(int c) {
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
  final enc = Int8List(n);
  final c1 = Int32List(4);
  for (int i = 0; i < n; i++) {
    final code = baseCode(seq[i]);
    enc[i] = code;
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

  final c2 = Int32List(16);
  for (int i = 0; i < n - 1; i++) {
    final a = enc[i];
    final b = enc[i + 1];
    if (a >= 0 && b >= 0) c2[(a << 2) | b]++;
  }
  final e2 = List<int>.generate(16, (i) => i);
  e2.sort((a, b) {
    final d = c2[b] - c2[a];
    return d != 0 ? d : a - b;
  });
  final denom2 = n > 1 ? n - 1 : 1;
  for (final idx in e2) {
    sb.writeln('${bases[idx >> 2]}${bases[idx & 3]} ${fmtPctHalfUp(c2[idx], denom2)}');
  }
  sb.writeln();

  for (final q in queries) {
    final ql = q.length;
    int cnt = 0;
    if (n >= ql) {
      int target = 0;
      for (int i = 0; i < ql; i++) {
        target = (target << 2) | baseCode(q.codeUnitAt(i));
      }
      final mask = (1 << (2 * ql)) - 1;
      int win = 0;
      int valid = 0;
      for (int i = 0; i < n; i++) {
        final code = enc[i];
        if (code < 0) {
          win = 0;
          valid = 0;
        } else {
          win = ((win << 2) | code) & mask;
          valid++;
          if (valid >= ql && win == target) cnt++;
        }
      }
    }
    sb.writeln('$cnt\t$q');
  }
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
