method Main(args: seq<string>) {
  var n := 7;
  if |args| > 1 && |args[1]| > 0 {
    n := 0;
    for i := 0 to |args[1]| {
      n := 10*n + (args[1][i] as int - 48);
    }
  }
  var p := new int[n](i => i);
  var count := new int[n](i => i+1);
  var sum, sign, best := 0, 1, 0;
  while n > 1 {
    var q := new int[n](i => p[i]);
    var flips := 0;
    while q[0] > 0 {
      var k := q[0];
      for i := 0 to (k+1)/2 {
        q[i], q[k-i] := q[k-i], q[i];
      }
      flips := flips + 1;
    }
    if flips > best { best := flips; }
    sum, sign := sum + sign*flips, -sign;
    var r := 1;
    while r < n {
      var first := p[0];
      for i := 0 to r { p[i] := p[i+1]; }
      p[r] := first;
      count[r] := count[r]-1;
      if count[r] > 0 { break; }
      count[r], r := r+1, r+1;
    }
    if r == n { break; }
  }
  print sum, "\nPfannkuchen(", n, ") = ", best, "\n";
}
