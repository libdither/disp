import 'dart:io';
import 'dart:math';

const mass = 4 * pi * pi;
const year = 365.24;

final class Body {
  double x, y, z, vx, vy, vz;
  final double m;
  Body(this.x, this.y, this.z, this.vx, this.vy, this.vz, this.m);

  @pragma('vm:prefer-inline')
  void interact(Body b) {
    final dx = x - b.x, dy = y - b.y, dz = z - b.z;
    final d = dx * dx + dy * dy + dz * dz;
    final mag = 0.01 / (d * sqrt(d));
    vx -= dx * b.m * mag;
    vy -= dy * b.m * mag;
    vz -= dz * b.m * mag;
    b.vx += dx * m * mag;
    b.vy += dy * m * mag;
    b.vz += dz * m * mag;
  }

  void move() {
    x += vx * 0.01;
    y += vy * 0.01;
    z += vz * 0.01;
  }
}

double energy(List<Body> planets) {
  var e = 0.0;
  for (var i = 0; i < planets.length; i++) {
    final a = planets[i];
    e += 0.5 * a.m * (a.vx * a.vx + a.vy * a.vy + a.vz * a.vz);
    for (var j = i + 1; j < planets.length; j++) {
      final b = planets[j];
      final x = a.x - b.x, y = a.y - b.y, z = a.z - b.z;
      e -= a.m * b.m / sqrt(x * x + y * y + z * z);
    }
  }
  return e;
}

String solve(int steps) {
  final planets = [
    Body(0.0, 0.0, 0.0, 0.0, 0.0, 0.0, mass),
    Body(
      4.841431442464721,
      -1.1603200440274284,
      -0.10362204447112311,
      0.001660076642744037 * year,
      0.007699011184197404 * year,
      -6.90460016972063e-05 * year,
      0.0009547919384243266 * mass,
    ),
    Body(
      8.34336671824458,
      4.124798564124305,
      -0.4035234171143214,
      -0.002767425107268624 * year,
      0.004998528012349172 * year,
      2.3041729757376393e-05 * year,
      0.0002858859806661308 * mass,
    ),
    Body(
      12.894369562139131,
      -15.111151401698631,
      -0.22330757889265573,
      0.002964601375647616 * year,
      0.0023784717395948095 * year,
      -2.9658956854023756e-05 * year,
      4.366244043351563e-05 * mass,
    ),
    Body(
      15.379697114850917,
      -25.919314609987964,
      0.17925877295037118,
      0.0026806777249038932 * year,
      0.001628241700382423 * year,
      -9.515922545197159e-05 * year,
      5.1513890204661145e-05 * mass,
    ),
  ];
  final [sun, jupiter, saturn, uranus, neptune] = planets;
  var px = 0.0, py = 0.0, pz = 0.0;
  for (final b in planets) {
    px += b.vx * b.m;
    py += b.vy * b.m;
    pz += b.vz * b.m;
  }
  sun.vx = -px / mass;
  sun.vy = -py / mass;
  sun.vz = -pz / mass;
  final before = energy(planets);
  for (var i = 0; i < steps; i++) {
    sun.interact(jupiter);
    sun.interact(saturn);
    sun.interact(uranus);
    sun.interact(neptune);
    jupiter.interact(saturn);
    jupiter.interact(uranus);
    jupiter.interact(neptune);
    saturn.interact(uranus);
    saturn.interact(neptune);
    uranus.interact(neptune);
    sun.move();
    jupiter.move();
    saturn.move();
    uranus.move();
    neptune.move();
  }
  return '${before.toStringAsFixed(9)}\n${energy(planets).toStringAsFixed(9)}\n';
}

void main(List<String> args) {
  final n = args.isEmpty ? 1000 : int.parse(args.first);
  final iters = int.tryParse(Platform.environment['BENCH_ITERS'] ?? '') ?? 0;
  late String result;
  for (var i = 0; i < max(1, iters); i++) {
    final clock = Stopwatch()..start();
    result = solve(n);
    clock.stop();
    if (iters > 0)
      stderr.writeln(
        'ITER_NS ${clock.elapsedTicks * 1000000000 ~/ clock.frequency}',
      );
  }
  stdout.write(result);
}
