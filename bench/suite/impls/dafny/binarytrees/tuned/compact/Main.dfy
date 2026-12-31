datatype Tree = Leaf | Node(left: Tree, right: Tree)

function Build(d: nat): Tree {
  if d == 0 then Leaf else Node(Build(d-1), Build(d-1))
}

function Check(t: Tree): int {
  if t.Leaf? then 1 else 1 + Check(t.left) + Check(t.right)
}

method Main(args: seq<string>) {
  var n := 10;
  if |args| > 1 && |args[1]| > 0 {
    n := 0;
    for i := 0 to |args[1]| {
      n := 10*n + (args[1][i] as int - 48);
    }
  }
  if n < 6 { n := 6; }
  print "stretch tree of depth ", n+1, "\t check: ", Check(Build(n+1)), "\n";
  var tree := Build(n);
  var d := 4;
  while d <= n {
    var count := (1 as bv64 << (n-d+4)) as int;
    var sum := 0;
    for i := 0 to count {
      sum := sum + Check(Build(d));
    }
    print count, "\t trees of depth ", d, "\t check: ", sum, "\n";
    d := d + 2;
  }
  print "long lived tree of depth ", n, "\t check: ", Check(tree), "\n";
}
