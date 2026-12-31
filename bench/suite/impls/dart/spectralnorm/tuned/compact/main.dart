import 'dart:math';

void main(List<String> args) {
  final n = args.isEmpty ? 100 : int.parse(args.first);
  List<double> mul(List<double> x, bool transpose) => List.generate(n, (i) {
    var sum = 0.0;
    for (var j = 0; j < n; j++) {
      final k = i + j;
      sum += 1.0 / (k * (k + 1) ~/ 2 + (transpose ? j : i) + 1) * x[j];
    }
    return sum;
  });

  List<double> step(List<double> x) => mul(mul(x, false), true);
  var u = List.filled(n, 1.0), v = u;
  for (var i = 0; i < 10; i++) {
    v = step(u);
    u = step(v);
  }
  var uv = 0.0, vv = 0.0;
  for (var i = 0; i < n; i++) {
    uv += u[i] * v[i];
    vv += v[i] * v[i];
  }
  print(sqrt(uv / vv).toStringAsFixed(9));
}
