import 'dart:io';
import 'dart:typed_data';

bool inside(double x, double y) {
  var a = x, b = y;
  for (var i = 0; i < 50; i++) {
    if (a * a + b * b > 4) return false;
    final next = a * a - b * b + x;
    b = 2 * a * b + y;
    a = next;
  }
  return true;
}

void main(List<String> args) {
  final n = args.isEmpty ? 200 : int.parse(args.first);
  final scale = 2.0 / n;
  stdout.write('P4\n$n $n\n');
  for (var y = 0; y < n; y++) {
    final row = Uint8List((n + 7) ~/ 8);
    for (var x = 0; x < n; x++) {
      if (inside(x * scale - 1.5, y * scale - 1)) {
        row[x ~/ 8] |= 128 >> (x % 8);
      }
    }
    stdout.add(row);
  }
}
