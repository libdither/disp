import opened BenchF64

method Main(args: seq<string>) {
  var n := 200;
  if |args| > 1 && |args[1]| > 0 {
    n := 0;
    for i := 0 to |args[1]| {
      n := 10*n + (args[1][i] as int - 48);
    }
  }
  print "P4\n", n, " ", n, "\n";
  var scale := Div(FromInt(2), FromInt(n));
  var offset, one, four := Parse("1.5"), FromInt(1), FromInt(4);
  var stride := (n+7)/8;
  var out := new bv8[n*stride];
  for y := 0 to n {
    var b := Sub(Mul(FromU64(y as bv64), scale), one);
    var bits: bv8 := 0;
    for x := 0 to n {
      var a := Sub(Mul(FromInt(x), scale), offset);
      var r, z := a, b;
      var bit: bv8 := 1;
      for k := 0 to 50 {
        var rr, zz := Mul(r, r), Mul(z, z);
        if Gt(Add(rr, zz), four) {
          bit := 0;
          break;
        }
        z := Add(Mul(Add(r, r), z), b);
        r := Add(Sub(rr, zz), a);
      }
      bits := (bits << 1) | bit;
      if x%8 == 7 || x+1 == n {
        out[y*stride + x/8] := bits << ((7-x%8) as int);
        bits := 0;
      }
    }
  }
  BenchIO.WriteStdoutBytes(out, out.Length);
}
