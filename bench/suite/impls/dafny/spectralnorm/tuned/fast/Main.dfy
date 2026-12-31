import opened BenchF64

newtype I = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

method Multiply(u: array<F64>, out: array<F64>, transpose: bool) {
  var one := FromInt(1);
  var n := u.Length as I;
  for i: I := 0 to n {
    var sum := Zero();
    var row := i as bv64;
    var d := ((row*(row+1)) >> 1) + (if transpose then 1 else row+1);
    var step := row + (if transpose then 2 else 1);
    var j: I := 0;
    while j+3 < n {
      sum := Add(sum, Mul(Div(one, FromU64(d)), u[j]));
      sum := Add(sum, Mul(Div(one, FromU64(d+step)), u[j+1]));
      sum := Add(sum, Mul(Div(one, FromU64(d+2*step+1)), u[j+2]));
      sum := Add(sum, Mul(Div(one, FromU64(d+3*step+3)), u[j+3]));
      d, step, j := d+4*step+6, step+4, j+4;
    }
    while j < n {
      sum := Add(sum, Mul(Div(one, FromU64(d)), u[j]));
      d, step, j := d+step, step+1, j+1;
    }
    out[i] := sum;
  }
}

method Main(args: seq<string>) {
  var n := 100;
  if |args| > 1 && |args[1]| > 0 {
    n := 0;
    for i := 0 to |args[1]| {
      n := 10*n + (args[1][i] as int - 48);
    }
  }
  var size := n as I;
  var u := new F64[n](_ => FromInt(1));
  var v := new F64[n];
  var tmp := new F64[n];
  for k := 0 to 10 {
    Multiply(u, tmp, false);
    Multiply(tmp, v, true);
    Multiply(v, tmp, false);
    Multiply(tmp, u, true);
  }
  var uv, vv := Zero(), Zero();
  for i: I := 0 to size {
    uv := Add(uv, Mul(u[i], v[i]));
    vv := Add(vv, Mul(v[i], v[i]));
  }
  print ToFixed9(Sqrt(Div(uv, vv))), "\n";
}
