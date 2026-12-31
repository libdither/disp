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
    sb.write(
      '{"id":$i,"active":$active,"name":"item_$i","tags":[${i % 7},${(i + 1) % 7},${(i + 2) % 7}],"meta":{"score":$score,"opt":$opt}}',
    );
  }
  sb.write('],"count":$n}');
  return sb.toString();
}

// The generated grammar uses compact ASCII, unescaped strings and integers.
final class Parser {
  final String input;
  int pos = 0;
  Parser(this.input);

  bool take(String token) {
    if (!input.startsWith(token, pos)) return false;
    pos += token.length;
    return true;
  }

  String text() {
    if (!take('"')) throw FormatException('expected string');
    final end = input.indexOf('"', pos);
    if (end < 0) throw FormatException('unterminated string');
    final s = input.substring(pos, end);
    pos = end + 1;
    return s;
  }

  Object? value() {
    if (take('{')) {
      final obj = <String, Object?>{};
      if (take('}')) return obj;
      do {
        final key = text();
        if (!take(':')) throw FormatException('expected colon');
        obj[key] = value();
      } while (take(','));
      if (!take('}')) throw FormatException('expected }');
      return obj;
    }
    if (take('[')) {
      final arr = <Object?>[];
      if (take(']')) return arr;
      do {
        arr.add(value());
      } while (take(','));
      if (!take(']')) throw FormatException('expected ]');
      return arr;
    }
    if (input.startsWith('"', pos)) return text();
    if (take('true')) return true;
    if (take('false')) return false;
    if (take('null')) return null;
    final start = pos;
    while (pos < input.length) {
      final c = input.codeUnitAt(pos);
      if (c < 48 || c > 57) break;
      pos++;
    }
    return int.parse(input.substring(start, pos));
  }

  Object? parse() {
    final ast = value();
    if (pos != input.length) throw FormatException('trailing input');
    return ast;
  }
}

void serializeAst(Object? val, StringBuffer out) {
  if (val is Map<String, Object?>) {
    out.write('{');
    bool first = true;
    for (final entry in val.entries) {
      if (!first) out.write(',');
      first = false;
      out.write('"${entry.key}":');
      serializeAst(entry.value, out);
    }
    out.write('}');
  } else if (val is List<Object?>) {
    out.write('[');
    for (int i = 0; i < val.length; i++) {
      if (i > 0) out.write(',');
      serializeAst(val[i], out);
    }
    out.write(']');
  } else if (val is String) {
    out.write('"$val"');
  } else {
    out.write(val);
  }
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
  final ast = Parser(raw).parse();
  final (nodeCount, intSum) = walkAst(ast);
  final buffer = StringBuffer();
  serializeAst(ast, buffer);
  final reserialized = buffer.toString();
  if (reserialized != raw) {
    throw StateError('roundtrip mismatch');
  }
  final h = fnv1a64(reserialized);
  // Native Dart int arithmetic wraps at 64 bits. Print the unsigned bit pattern.
  final unsignedSum = BigInt.from(intSum).toUnsigned(64);
  return '${reserialized.length} $nodeCount $unsignedSum ${hex64(h)}\n';
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 50)
      : 50;
  final raw = Platform.environment['BENCH_ITERS'] ?? '';
  final iters = int.tryParse(raw) ?? 0;
  if (iters > 0) {
    final sw = Stopwatch();
    String out = '';
    for (int i = 0; i < iters; i++) {
      sw.reset();
      sw.start();
      out = solve(n);
      sw.stop();
      final ns = sw.elapsedMicroseconds * 1000;
      stderr.writeln('ITER_NS ${ns > 0 ? ns : 1}');
    }
    stdout.write(out);
  } else {
    stdout.write(solve(n));
  }
}
