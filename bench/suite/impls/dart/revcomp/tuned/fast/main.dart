import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

Uint8List complements() {
  final t = Uint8List(256);
  for (var i = 0; i < t.length; i++) {
    t[i] = i;
  }
  const from = 'ABCDGHKMNRSTUVWY', to = 'TVGHCDMKNYSAABWR';
  for (var i = 0; i < from.length; i++) {
    final b = from.codeUnitAt(i);
    t[b] = t[b + 32] = to.codeUnitAt(i);
  }
  return t;
}

final table = complements();

bool newline(int b) => b == 10 || b == 13;

// Test eight lanes in parallel, then locate any candidate header precisely.
int nextHeader(Uint8List bytes, ByteData words, int i) {
  while (i < bytes.length) {
    if (i + 8 <= bytes.length) {
      final x = words.getUint64(i, Endian.host) ^ 0x3e3e3e3e3e3e3e3e;
      if ((x - 0x0101010101010101) & ~x & 0x8080808080808080 == 0) {
        i += 8;
        continue;
      }
    }
    if (bytes[i] == 62 && (i == 0 || newline(bytes[i - 1]))) break;
    i++;
  }
  return i;
}

Uint8List solve(Uint8List input) {
  final n = input.length;
  final out = Uint8List(n + n ~/ 60 + 1);
  final words = ByteData.sublistView(input);
  final comp = table;
  var pos = 0, start = 0;
  while (start < n) {
    final end = nextHeader(input, words, start);
    var i = end;
    while (i > start) {
      final limit = pos + 60;
      final first = pos;
      while (i >= start + 4 && pos <= limit - 4) {
        final word = words.getUint32(i - 4, Endian.little);
        // A control byte may be CR or LF. Handle that group one byte at a time.
        if ((word - 0x0e0e0e0e) & ~word & 0x80808080 != 0) {
          final b = input[--i];
          if (!newline(b)) out[pos++] = comp[b];
        } else {
          out[pos++] = comp[word >> 24];
          out[pos++] = comp[(word >> 16) & 255];
          out[pos++] = comp[(word >> 8) & 255];
          out[pos++] = comp[word & 255];
          i -= 4;
        }
      }
      while (i > start && pos < limit) {
        final b = input[--i];
        if (!newline(b)) out[pos++] = comp[b];
      }
      if (pos != first) out[pos++] = 10;
    }
    start = end;
    while (start < n && !newline(input[start])) {
      start++;
    }
    if (start < n && input[start] == 13) start++;
    if (start < n && input[start] == 10) start++;
    out.setRange(pos, pos + start - end, input, end);
    pos += start - end;
  }
  return Uint8List.sublistView(out, 0, pos);
}

Future<void> main(List<String> args) async {
  final input = await stdin.fold(
    BytesBuilder(copy: false),
    (b, chunk) => b..add(chunk),
  );
  final bytes = input.takeBytes();
  final iters = int.tryParse(Platform.environment['BENCH_ITERS'] ?? '') ?? 0;
  late Uint8List result;
  for (var i = 0; i < max(1, iters); i++) {
    final clock = Stopwatch()..start();
    result = solve(bytes);
    clock.stop();
    if (iters > 0)
      stderr.writeln(
        'ITER_NS ${clock.elapsedTicks * 1000000000 ~/ clock.frequency}',
      );
  }
  stdout.add(result);
}
