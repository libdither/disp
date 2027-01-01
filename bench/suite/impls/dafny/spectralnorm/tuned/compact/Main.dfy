import opened BenchF64

method Multiply(u: array<F64>, out: array<F64>, transpose: bool) {
  var one := FromInt(1);
  var n := u.Length as int;
  for i := 0 to n {
    var sum := Zero();
    for j := 0 to n {
      var k := i+j;
      var d := k*(k+1)/2 + (if transpose then j else i) + 1;
      sum := Add(sum, Mul(Div(one, FromInt(d)), u[j]));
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
  for i := 0 to n {
    uv := Add(uv, Mul(u[i], v[i]));
    vv := Add(vv, Mul(v[i], v[i]));
  }
  print ToFixed9(Sqrt(Div(uv, vv))), "\n";
}
