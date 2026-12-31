newtype I = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

method Main(args: seq<string>) {
  var n := 7;
  if |args| > 1 && |args[1]| > 0 {
    n := 0;
    for i := 0 to |args[1]| {
      n := 10*n + (args[1][i] as int - 48);
    }
  }
  var size := n as I;
  var p := new I[n](i => i as I);
  var count := new I[n](i => i as I);
  var q := new I[n];
  var sum: I, best: I, sign: I := 0, 0, 1;
  while size > 1 {
    var k := p[0];
    if k != 0 {
      var flips: I := 1;
      if p[k] != 0 {
        for i: I := 1 to size { q[i] := p[i]; }
        // The endpoints of a flip become the next head and a fixed point.
        while q[k] != 0 {
          var lo: I, hi := 1, k-1;
          while lo < hi {
            q[lo], q[hi] := q[hi], q[lo];
            lo, hi := lo+1, hi-1;
          }
          k, q[k] := q[k], k;
          flips := flips + 1;
        }
      }
      if flips > best { best := flips; }
      sum := sum + sign*flips;
    }
    sign := -sign;
    p[0], p[1] := p[1], p[0];
    if sign < 0 { continue; }

    var r: I := 2;
    while r < size {
      var first := p[0];
      for i: I := 0 to r { p[i] := p[i+1]; }
      p[r] := first;
      if count[r] > 0 {
        count[r] := count[r]-1;
        break;
      }
      count[r], r := r, r+1;
    }
    if r == size { break; }
  }
  print sum, "\nPfannkuchen(", n, ") = ", best, "\n";
}
