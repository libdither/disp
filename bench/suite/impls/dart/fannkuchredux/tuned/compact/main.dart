import 'dart:math';

void main(List<String> args) {
  final n = args.isEmpty ? 7 : int.parse(args.first);
  final p = List.generate(n, (i) => i);
  var sum = 0, sign = 1, best = 0;

  void visit(int size) {
    if (size > 1) {
      for (var i = 0; i < size; i++) {
        visit(size - 1);
        p.insert(size - 1, p.removeAt(0));
      }
    } else {
      final work = p.toList();
      var flips = 0;
      while (work.isNotEmpty && work.first != 0) {
        final end = work.first + 1;
        work.setAll(0, work.sublist(0, end).reversed);
        flips++;
      }
      best = max(best, flips);
      sum += sign * flips;
      sign = -sign;
    }
  }

  visit(n);
  print('$sum\nPfannkuchen($n) = $best');
}
