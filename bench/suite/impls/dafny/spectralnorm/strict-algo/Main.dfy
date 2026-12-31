newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000

function ParseInt(s: string, fallback: int): int {
  if |s| == 0 then fallback else ParseIntAux(s, 0, 0, false)
}

function ParseIntAux(s: string, i: nat, acc: int, seen: bool): int
  decreases |s| - i
{
  if i >= |s| then (if seen then acc else 0)
  else if '0' <= s[i] <= '9' then
    ParseIntAux(s, i + 1, acc * 10 + (s[i] as int - '0' as int), true)
  else if seen then acc
  else ParseIntAux(s, i + 1, acc, false)
}

method MulAv(n: i32, u: array<BenchF64.F64>, out: array<BenchF64.F64>, one: BenchF64.F64, zero: BenchF64.F64) {
  var i: i32 := 0;
  while i < n {
    var s := zero;
    var iu: bv64 := i as bv64;
    var j: i32 := 0;
    while j < n {
      var ij: bv64 := iu + (j as bv64);
      var denom: bv64 := ((ij * (ij + 1)) >> 1) + iu + 1;
      s := BenchF64.Add(s, BenchF64.Mul(BenchF64.Div(one, BenchF64.FromU64(denom)), u[j]));
      j := j + 1;
    }
    out[i] := s;
    i := i + 1;
  }
}

method MulAtv(n: i32, u: array<BenchF64.F64>, out: array<BenchF64.F64>, one: BenchF64.F64, zero: BenchF64.F64) {
  var i: i32 := 0;
  while i < n {
    var s := zero;
    var iu: bv64 := i as bv64;
    var j: i32 := 0;
    while j < n {
      var ju: bv64 := j as bv64;
      var ij: bv64 := ju + iu;
      var denom: bv64 := ((ij * (ij + 1)) >> 1) + ju + 1;
      s := BenchF64.Add(s, BenchF64.Mul(BenchF64.Div(one, BenchF64.FromU64(denom)), u[j]));
      j := j + 1;
    }
    out[i] := s;
    i := i + 1;
  }
}

method Main(args: seq<string>) {
  var n: i32 := (if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 100) else 100) as i32;
  var zero := BenchF64.Zero();
  var one := BenchF64.Parse("1.0");
  var u := new BenchF64.F64[n as nat](_ => one);
  var v := new BenchF64.F64[n as nat](_ => zero);
  var tmp := new BenchF64.F64[n as nat](_ => zero);

  var iter: i32 := 0;
  while iter < 10 {
    MulAv(n, u, tmp, one, zero);
    MulAtv(n, tmp, v, one, zero);
    MulAv(n, v, tmp, one, zero);
    MulAtv(n, tmp, u, one, zero);
    iter := iter + 1;
  }

  var vBv := zero;
  var vv := zero;
  var i: i32 := 0;
  while i < n {
    vBv := BenchF64.Add(vBv, BenchF64.Mul(u[i], v[i]));
    vv := BenchF64.Add(vv, BenchF64.Mul(v[i], v[i]));
    i := i + 1;
  }
  var res := BenchF64.Sqrt(BenchF64.Div(vBv, vv));
  print BenchF64.ToFixed9(res), "\n";
}
