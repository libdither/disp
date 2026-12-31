import 'dart:io';
import 'dart:typed_data';

Uint8List buildCompTable() {
  final t = Uint8List(256);
  for (int i = 0; i < 256; i++) {
    t[i] = i;
  }
  const from = 'ABCDGHKMNRSTUVWYabcdghkmnrstuvwy';
  const to = 'TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR';
  for (int i = 0; i < from.length; i++) {
    t[from.codeUnitAt(i)] = to.codeUnitAt(i);
  }
  return t;
}

final Uint8List comp = buildCompTable();

Future<Uint8List> readAllStdin() async {
  final bb = BytesBuilder(copy: false);
  await for (final chunk in stdin) {
    bb.add(chunk);
  }
  return bb.takeBytes();
}

int flushRevComp(Uint8List input, int start, int end, Uint8List out, int outPos) {
  int col = 0;
  for (int j = end - 1; j >= start; j--) {
    final b = input[j];
    if (b == 10 || b == 13) continue;
    out[outPos++] = comp[b];
    col++;
    if (col == 60) {
      out[outPos++] = 10;
      col = 0;
    }
  }
  if (col > 0) {
    out[outPos++] = 10;
  }
  return outPos;
}

Uint8List solve(Uint8List input) {
  final len = input.length;
  final out = Uint8List(len + (len ~/ 60) + 64);
  int outPos = 0;
  int seqStart = 0;
  bool inRecord = false;
  int i = 0;
  while (i < len) {
    int lineEnd = i;
    while (lineEnd < len && input[lineEnd] != 10) {
      lineEnd++;
    }
    final nextPos = lineEnd < len ? lineEnd + 1 : len;
    if (input[i] == 62) {
      if (inRecord) {
        outPos = flushRevComp(input, seqStart, i, out, outPos);
      }
      for (int k = i; k < nextPos; k++) {
        out[outPos++] = input[k];
      }
      seqStart = nextPos;
      inRecord = true;
    } else if (!inRecord) {
      seqStart = i;
      inRecord = true;
    }
    i = nextPos;
  }
  if (inRecord) {
    outPos = flushRevComp(input, seqStart, len, out, outPos);
  }
  return Uint8List.sublistView(out, 0, outPos);
}

Future<void> main(List<String> args) async {
  final input = await readAllStdin();
  final raw = Platform.environment['BENCH_ITERS'] ?? '';
  final iters = int.tryParse(raw) ?? 0;
  if (iters > 0) {
    final sw = Stopwatch();
    final freq = sw.frequency;
    Uint8List out = Uint8List(0);
    for (int i = 0; i < iters; i++) {
      sw.reset();
      sw.start();
      out = solve(input);
      sw.stop();
      final ns = (sw.elapsedTicks * 1000000000) ~/ freq;
      stderr.writeln('ITER_NS ${ns > 0 ? ns : 1}');
    }
    stdout.add(out);
  } else {
    stdout.add(solve(input));
  }
}
