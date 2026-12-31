import opened BenchF64

newtype I = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

method Main(args: seq<string>) {
  var n := 200;
  if |args| > 1 && |args[1]| > 0 {
    n := 0;
    for i := 0 to |args[1]| {
      n := 10*n + (args[1][i] as int - 48);
    }
  }
  var size := n as I;
  print "P4\n", n, " ", n, "\n";
  var scale := Div(FromInt(2), FromInt(n));
  var offset, one, four := Parse("1.5"), FromInt(1), FromInt(4);
  var stride := (size+7)/8;
  var out := new bv8[size*stride];
  var quarter, radius := Parse("0.25"), Parse("0.0625");
  var realPart := new F64[n](i => Sub(Mul(FromInt(i), scale), offset));
  for y: I := 0 to size {
    var b := Sub(Mul(FromU64(y as bv64), scale), one);
    var bits: bv8 := 0;
    for x: I := 0 to size {
      var a := realPart[x];
      var u, v, bb := Sub(a, quarter), Add(a, one), Mul(b, b);
      var q := Add(Mul(u, u), bb);
      // Points inside the main cardioid or period-two bulb cannot escape.
      var inside := Lt(Mul(q, Add(q, u)), Mul(quarter, bb)) || Lt(Add(Mul(v, v), bb), radius);
      var r, z := a, b;
      var bit: bv8 := 1;
      for k: I := 0 to (if inside then 0 else 50) {
        var rr, zz := Mul(r, r), Mul(z, z);
        if Gt(Add(rr, zz), four) {
          bit := 0;
          break;
        }
        z := Add(Mul(Add(r, r), z), b);
        r := Add(Sub(rr, zz), a);
      }
      bits := (bits << 1) | bit;
      if x%8 == 7 || x+1 == size {
        out[y*stride + x/8] := bits << ((7-x%8) as int);
        bits := 0;
      }
    }
  }
  BenchIO.WriteStdoutBytes(out, out.Length);
}
