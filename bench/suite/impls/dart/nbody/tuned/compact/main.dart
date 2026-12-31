import 'dart:math';

const mass = 4 * pi * pi;
const year = 365.24;

void main(List<String> args) {
  final n = args.isEmpty ? 1000 : int.parse(args.first);
  final planets = <List<double>>[
    [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, mass],
    [
      4.841431442464721,
      -1.1603200440274284,
      -0.10362204447112311,
      0.001660076642744037 * year,
      0.007699011184197404 * year,
      -6.90460016972063e-05 * year,
      0.0009547919384243266 * mass,
    ],
    [
      8.34336671824458,
      4.124798564124305,
      -0.4035234171143214,
      -0.002767425107268624 * year,
      0.004998528012349172 * year,
      2.3041729757376393e-05 * year,
      0.0002858859806661308 * mass,
    ],
    [
      12.894369562139131,
      -15.111151401698631,
      -0.22330757889265573,
      0.002964601375647616 * year,
      0.0023784717395948095 * year,
      -2.9658956854023756e-05 * year,
      4.366244043351563e-05 * mass,
    ],
    [
      15.379697114850917,
      -25.919314609987964,
      0.17925877295037118,
      0.0026806777249038932 * year,
      0.001628241700382423 * year,
      -9.515922545197159e-05 * year,
      5.1513890204661145e-05 * mass,
    ],
  ];
  for (var k = 3; k < 6; k++) {
    var momentum = 0.0;
    for (final a in planets) {
      momentum += a[k] * a[6];
    }
    planets[0][k] = -momentum / mass;
  }

  double step(bool advance) {
    var energy = 0.0;
    for (var i = 0; i < planets.length; i++) {
      final a = planets[i];
      if (!advance) {
        energy += a[6] / 2 * (a[3] * a[3] + a[4] * a[4] + a[5] * a[5]);
      }
      for (var j = i + 1; j < planets.length; j++) {
        final b = planets[j];
        final delta = List.generate(3, (k) => a[k] - b[k]);
        final d = delta.fold(0.0, (sum, x) => sum + x * x);
        if (advance) {
          final mag = 0.01 / (d * sqrt(d));
          for (var k = 0; k < 3; k++) {
            a[k + 3] -= delta[k] * b[6] * mag;
            b[k + 3] += delta[k] * a[6] * mag;
          }
        } else {
          energy -= a[6] * b[6] / sqrt(d);
        }
      }
      if (advance) {
        for (var k = 0; k < 3; k++) {
          a[k] += 0.01 * a[k + 3];
        }
      }
    }
    return energy;
  }

  print(step(false).toStringAsFixed(9));
  for (var i = 0; i < n; i++) {
    step(true);
  }
  print(step(false).toStringAsFixed(9));
}
