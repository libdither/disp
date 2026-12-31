import 'dart:io';
import 'dart:typed_data';

const int fnvOffset = 0xcbf29ce484222325;
const int fnvPrime = 1099511628211;
const int lcgA = 6364136223846793005;
const int lcgC = 1442695040888963407;
const int cap = 256;
const int keySpace = 512;
const int keyMask = 511;

String hex64(int v) {
  final hi = (v >>> 32).toRadixString(16).padLeft(8, '0');
  final lo = (v & 0xffffffff).toRadixString(16).padLeft(8, '0');
  return '$hi$lo';
}

String solve(int n) {
  final prev = Int32List(keySpace)..fillRange(0, keySpace, -1);
  final next = Int32List(keySpace)..fillRange(0, keySpace, -1);
  final vals = Int64List(keySpace);
  final present = Uint8List(keySpace);

  int head = -1;
  int tail = -1;
  int size = 0;

  void unlink(int k) {
    final p = prev[k];
    final nx = next[k];
    if (p != -1) {
      next[p] = nx;
    } else {
      head = nx;
    }
    if (nx != -1) {
      prev[nx] = p;
    } else {
      tail = p;
    }
    prev[k] = -1;
    next[k] = -1;
  }

  void pushFront(int k) {
    prev[k] = -1;
    next[k] = head;
    if (head != -1) {
      prev[head] = k;
    } else {
      tail = k;
    }
    head = k;
  }

  int state = 0x123456789abcdef0;
  int checksum = fnvOffset;
  int hits = 0;
  int misses = 0;
  int evictions = 0;

  for (int step = 0; step < n; step++) {
    state = state * lcgA + lcgC;
    final op = (state >>> 32) % 10;
    final key = (state >>> 16) & keyMask;
    if (op < 6) {
      if (present[key] != 0) {
        if (head != key) {
          unlink(key);
          pushFront(key);
        }
        hits++;
        checksum = (checksum ^ vals[key]) * fnvPrime;
      } else {
        misses++;
        checksum = (checksum ^ (key + 1)) * fnvPrime;
      }
    } else {
      final val = ((state >>> 8) ^ step) & 0xffffffff;
      if (present[key] != 0) {
        vals[key] = val;
        if (head != key) {
          unlink(key);
          pushFront(key);
        }
      } else {
        if (size >= cap) {
          final ev = tail;
          unlink(ev);
          present[ev] = 0;
          size--;
          evictions++;
        }
        present[key] = 1;
        vals[key] = val;
        pushFront(key);
        size++;
      }
    }
  }

  int cur = head;
  while (cur != -1) {
    final mixed = (cur << 32) | vals[cur];
    checksum = (checksum ^ mixed) * fnvPrime;
    cur = next[cur];
  }

  return '$hits $misses $evictions $size ${hex64(checksum)}\n';
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 2000)
      : 2000;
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
