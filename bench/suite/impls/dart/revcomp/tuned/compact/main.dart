import 'dart:convert';
import 'dart:io';

Future<void> main() async {
  final input = await stdin.transform(latin1.decoder).join();
  const from = 'ABCDGHKMNRSTUVWY';
  const to = 'TVGHCDMKNYSAABWR';
  final bases = <int>[];
  void flush() {
    var col = 0;
    final out = <int>[];
    for (final b in bases.reversed) {
      out.add(b);
      if (++col == 60) {
        out.add(10);
        col = 0;
      }
    }
    if (col != 0) out.add(10);
    stdout.add(out);
    bases.clear();
  }

  for (final match in RegExp(r'[^\r\n]*(?:\r\n?|\n|$)').allMatches(input)) {
    final line = match[0]!;
    if (line.startsWith('>')) {
      flush();
      stdout.add(line.codeUnits);
    } else {
      for (final b in line.codeUnits) {
        if (b == 10 || b == 13) continue;
        final i = from.codeUnits.indexOf(b >= 97 && b <= 122 ? b - 32 : b);
        bases.add(i < 0 ? b : to.codeUnitAt(i));
      }
    }
  }
  flush();
}
