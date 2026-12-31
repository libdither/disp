import 'dart:math';

class Tree {
  final Tree? left, right;
  Tree(int d)
    : left = d == 0 ? null : Tree(d - 1),
      right = d == 0 ? null : Tree(d - 1);

  int check() => left == null ? 1 : 1 + left!.check() + right!.check();
}

void main(List<String> args) {
  final n = max(6, args.isEmpty ? 10 : int.parse(args.first));
  print('stretch tree of depth ${n + 1}\t check: ${Tree(n + 1).check()}');
  final tree = Tree(n);
  for (var d = 4; d <= n; d += 2) {
    final count = 1 << (n - d + 4);
    var sum = 0;
    for (var i = 0; i < count; i++) {
      sum += Tree(d).check();
    }
    print('$count\t trees of depth $d\t check: $sum');
  }
  print('long lived tree of depth $n\t check: ${tree.check()}');
}
