import 'dart:convert';
import 'dart:io';

const int fnvOffset = 0xcbf29ce484222325;
const int fnvPrime = 1099511628211;

String generateJson(int n) {
  final sb = StringBuffer('{"items":[');
  for (int i = 0; i < n; i++) {
    if (i > 0) sb.write(',');
    final active = (i % 2 == 0) ? 'true' : 'false';
    final opt = (i % 5 == 0) ? 'null' : '${(i * 17 + 3) % 1000}';
    final score = (i * 37 + 11) % 10000;
    sb.write('{"id":$i,"active":$active,"name":"item_$i","tags":[${i % 7},${(i + 1) % 7},${(i + 2) % 7}],"meta":{"score":$score,"opt":$opt}}');
  }
  sb.write('],"count":$n}');
  return sb.toString();
}

(int, int) walkAst(Object? val) {
  if (val == null || val is bool || val is String) {
    return (1, 0);
  }
  if (val is int) {
    return (1, val);
  }
  if (val is List) {
    int cnt = 1;
    int total = 0;
    for (final item in val) {
      final (c, s) = walkAst(item);
      cnt += c;
      total += s;
    }
    return (cnt, total);
  }
  if (val is Map) {
    int cnt = 1;
    int total = 0;
    for (final v in val.values) {
      final (c, s) = walkAst(v);
      cnt += c;
      total += s;
    }
    return (cnt, total);
  }
  throw StateError('Unsupported JSON value');
}

int fnv1a64(String s) {
  int h = fnvOffset;
  final len = s.length;
  for (int i = 0; i < len; i++) {
    h = (h ^ s.codeUnitAt(i)) * fnvPrime;
  }
  return h;
}

String hex64(int v) {
  final hi = (v >>> 32).toRadixString(16).padLeft(8, '0');
  final lo = (v & 0xffffffff).toRadixString(16).padLeft(8, '0');
  return '$hi$lo';
}

String solve(int n) {
  final raw = generateJson(n);
  final ast = jsonDecode(raw);
  final (nodeCount, intSum) = walkAst(ast);
  final reserialized = jsonEncode(ast);
  if (reserialized != raw) {
    throw StateError('roundtrip mismatch');
  }
  final h = fnv1a64(reserialized);
  return '${reserialized.length} $nodeCount $intSum ${hex64(h)}\n';
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 50)
      : 50;
  final raw = Platform.environment['BENCH_ITERS'] ?? '';
  final iters = int.tryParse(raw) ?? 0;
  if (iters > 0) {
    final sw = Stopwatch();
    final freq = sw.frequency;
    String out = '';
    for (int i = 0; i < iters; i++) {
      sw.reset();
      sw.start();
      out = solve(n);
      sw.stop();
      final ns = (sw.elapsedTicks * 1000000000) ~/ freq;
      stderr.writeln('ITER_NS ${ns > 0 ? ns : 1}');
    }
    stdout.write(out);
  } else {
    stdout.write(solve(n));
  }
}
