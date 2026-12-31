import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

const double pi = 3.141592653589793;
const double solarMass = 4.0 * pi * pi;
const double daysPerYear = 365.24;
const double dt = 0.01;

Float64List initState() {
  final s = Float64List(35);
  s[6] = solarMass;

  s[7] = 4.84143144246472090e+00;
  s[8] = -1.16032004402742839e+00;
  s[9] = -1.03622044471123109e-01;
  s[10] = 1.66007664274403694e-03 * daysPerYear;
  s[11] = 7.69901118419740425e-03 * daysPerYear;
  s[12] = -6.90460016972063023e-05 * daysPerYear;
  s[13] = 9.54791938424326609e-04 * solarMass;

  s[14] = 8.34336671824457987e+00;
  s[15] = 4.12479856412430479e+00;
  s[16] = -4.03523417114321381e-01;
  s[17] = -2.76742510726862411e-03 * daysPerYear;
  s[18] = 4.99852801234917238e-03 * daysPerYear;
  s[19] = 2.30417297573763929e-05 * daysPerYear;
  s[20] = 2.85885980666130812e-04 * solarMass;

  s[21] = 1.28943695621391310e+01;
  s[22] = -1.51111514016986312e+01;
  s[23] = -2.23307578892655734e-01;
  s[24] = 2.96460137564761618e-03 * daysPerYear;
  s[25] = 2.37847173959480950e-03 * daysPerYear;
  s[26] = -2.96589568540237556e-05 * daysPerYear;
  s[27] = 4.36624404335156298e-05 * solarMass;

  s[28] = 1.53796971148509165e+01;
  s[29] = -2.59193146099879641e+01;
  s[30] = 1.79258772950371181e-01;
  s[31] = 2.68067772490389322e-03 * daysPerYear;
  s[32] = 1.62824170038242295e-03 * daysPerYear;
  s[33] = -9.51592254519715870e-05 * daysPerYear;
  s[34] = 5.15138902046611451e-05 * solarMass;

  double px = 0.0;
  double py = 0.0;
  double pz = 0.0;
  for (int i = 7; i < 35; i += 7) {
    final m = s[i + 6];
    px += s[i + 3] * m;
    py += s[i + 4] * m;
    pz += s[i + 5] * m;
  }
  s[3] = -px / solarMass;
  s[4] = -py / solarMass;
  s[5] = -pz / solarMass;
  return s;
}

double energy(Float64List s) {
  double e = 0.0;
  for (int i = 0; i < 35; i += 7) {
    final vx = s[i + 3];
    final vy = s[i + 4];
    final vz = s[i + 5];
    final mi = s[i + 6];
    e += 0.5 * mi * (vx * vx + vy * vy + vz * vz);
    for (int j = i + 7; j < 35; j += 7) {
      final dx = s[i] - s[j];
      final dy = s[i + 1] - s[j + 1];
      final dz = s[i + 2] - s[j + 2];
      final dist = sqrt(dx * dx + dy * dy + dz * dz);
      e -= (mi * s[j + 6]) / dist;
    }
  }
  return e;
}

void advance(Float64List s, int steps) {
  for (int k = 0; k < steps; k++) {
    for (int i = 0; i < 28; i += 7) {
      final xi = s[i];
      final yi = s[i + 1];
      final zi = s[i + 2];
      final mi = s[i + 6];
      for (int j = i + 7; j < 35; j += 7) {
        final dx = xi - s[j];
        final dy = yi - s[j + 1];
        final dz = zi - s[j + 2];
        final d2 = dx * dx + dy * dy + dz * dz;
        final mag = dt / (d2 * sqrt(d2));
        final mj = s[j + 6];
        s[i + 3] -= (dx * mj) * mag;
        s[i + 4] -= (dy * mj) * mag;
        s[i + 5] -= (dz * mj) * mag;
        s[j + 3] += (dx * mi) * mag;
        s[j + 4] += (dy * mi) * mag;
        s[j + 5] += (dz * mi) * mag;
      }
    }
    for (int i = 0; i < 35; i += 7) {
      s[i] += dt * s[i + 3];
      s[i + 1] += dt * s[i + 4];
      s[i + 2] += dt * s[i + 5];
    }
  }
}

String solve(int steps) {
  final s = initState();
  final e0 = energy(s);
  advance(s, steps);
  final e1 = energy(s);
  return '${e0.toStringAsFixed(9)}\n${e1.toStringAsFixed(9)}\n';
}

void main(List<String> args) {
  final n = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 1000)
      : 1000;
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
