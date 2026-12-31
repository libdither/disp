newtype I = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

// Breadth-first pool. Siblings are adjacent, and zero marks a leaf.
method Build(pool: array<I>, depth: int) {
  var end := (1 as bv64 << depth) as I;
  for i: I := 1 to end {
    pool[i] := i + i;
  }
  for i: I := end to end + end {
    pool[i] := 0;
  }
}

method Check(pool: array<I>, root: I) returns (count: I) {
  var left := pool[root];
  if left == 0 { return 1; }
  var a := Check(pool, left);
  var b := Check(pool, left + 1);
  return 1 + a + b;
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
  var pool := new I[(1 as bv64 << (n+2)) as int];
  Build(pool, n+1);
  var stretch := Check(pool, 1);
  print "stretch tree of depth ", n+1, "\t check: ", stretch, "\n";

  var tree := new I[(1 as bv64 << (n+1)) as int];
  Build(tree, n);
  var d := 4;
  while d <= n {
    var count := (1 as bv64 << (n-d+4)) as I;
    var sum: I := 0;
    for i: I := 0 to count {
      Build(pool, d);
      var size := Check(pool, 1);
      sum := sum + size;
    }
    print count, "\t trees of depth ", d, "\t check: ", sum, "\n";
    d := d + 2;
  }
  var total := Check(tree, 1);
  print "long lived tree of depth ", n, "\t check: ", total, "\n";
}
