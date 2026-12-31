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

method InitBodies() returns (
  xs: array<BenchF64.F64>, ys: array<BenchF64.F64>, zs: array<BenchF64.F64>,
  vxs: array<BenchF64.F64>, vys: array<BenchF64.F64>, vzs: array<BenchF64.F64>,
  ms: array<BenchF64.F64>
) {
  var pi := BenchF64.Parse("3.141592653589793");
  var solarMass := BenchF64.Mul(BenchF64.Mul(BenchF64.Parse("4.0"), pi), pi);
  var daysPerYear := BenchF64.Parse("365.24");
  var z := BenchF64.Zero();

  xs := new BenchF64.F64[5](_ => z);
  ys := new BenchF64.F64[5](_ => z);
  zs := new BenchF64.F64[5](_ => z);
  vxs := new BenchF64.F64[5](_ => z);
  vys := new BenchF64.F64[5](_ => z);
  vzs := new BenchF64.F64[5](_ => z);
  ms := new BenchF64.F64[5](_ => z);

  // Sun
  ms[0] := solarMass;

  // Jupiter
  xs[1] := BenchF64.Parse("4.84143144246472090e+00");
  ys[1] := BenchF64.Parse("-1.16032004402742839e+00");
  zs[1] := BenchF64.Parse("-1.03622044471123109e-01");
  vxs[1] := BenchF64.Mul(BenchF64.Parse("1.66007664274403694e-03"), daysPerYear);
  vys[1] := BenchF64.Mul(BenchF64.Parse("7.69901118419740425e-03"), daysPerYear);
  vzs[1] := BenchF64.Mul(BenchF64.Parse("-6.90460016972063023e-05"), daysPerYear);
  ms[1] := BenchF64.Mul(BenchF64.Parse("9.54791938424326609e-04"), solarMass);

  // Saturn
  xs[2] := BenchF64.Parse("8.34336671824457987e+00");
  ys[2] := BenchF64.Parse("4.12479856412430479e+00");
  zs[2] := BenchF64.Parse("-4.03523417114321381e-01");
  vxs[2] := BenchF64.Mul(BenchF64.Parse("-2.76742510726862411e-03"), daysPerYear);
  vys[2] := BenchF64.Mul(BenchF64.Parse("4.99852801234917238e-03"), daysPerYear);
  vzs[2] := BenchF64.Mul(BenchF64.Parse("2.30417297573763929e-05"), daysPerYear);
  ms[2] := BenchF64.Mul(BenchF64.Parse("2.85885980666130812e-04"), solarMass);

  // Uranus
  xs[3] := BenchF64.Parse("1.28943695621391310e+01");
  ys[3] := BenchF64.Parse("-1.51111514016986312e+01");
  zs[3] := BenchF64.Parse("-2.23307578892655734e-01");
  vxs[3] := BenchF64.Mul(BenchF64.Parse("2.96460137564761618e-03"), daysPerYear);
  vys[3] := BenchF64.Mul(BenchF64.Parse("2.37847173959480950e-03"), daysPerYear);
  vzs[3] := BenchF64.Mul(BenchF64.Parse("-2.96589568540237556e-05"), daysPerYear);
  ms[3] := BenchF64.Mul(BenchF64.Parse("4.36624404335156298e-05"), solarMass);

  // Neptune
  xs[4] := BenchF64.Parse("1.53796971148509165e+01");
  ys[4] := BenchF64.Parse("-2.59193146099879641e+01");
  zs[4] := BenchF64.Parse("1.79258772950371181e-01");
  vxs[4] := BenchF64.Mul(BenchF64.Parse("2.68067772490389322e-03"), daysPerYear);
  vys[4] := BenchF64.Mul(BenchF64.Parse("1.62824170038242295e-03"), daysPerYear);
  vzs[4] := BenchF64.Mul(BenchF64.Parse("-9.51592254519715870e-05"), daysPerYear);
  ms[4] := BenchF64.Mul(BenchF64.Parse("5.15138902046611451e-05"), solarMass);

  var px := z;
  var py := z;
  var pz := z;
  var i: i32 := 0;
  while i < 5 {
    px := BenchF64.Add(px, BenchF64.Mul(vxs[i], ms[i]));
    py := BenchF64.Add(py, BenchF64.Mul(vys[i], ms[i]));
    pz := BenchF64.Add(pz, BenchF64.Mul(vzs[i], ms[i]));
    i := i + 1;
  }
  vxs[0] := BenchF64.Div(BenchF64.Neg(px), solarMass);
  vys[0] := BenchF64.Div(BenchF64.Neg(py), solarMass);
  vzs[0] := BenchF64.Div(BenchF64.Neg(pz), solarMass);
}

method Energy(
  xs: array<BenchF64.F64>, ys: array<BenchF64.F64>, zs: array<BenchF64.F64>,
  vxs: array<BenchF64.F64>, vys: array<BenchF64.F64>, vzs: array<BenchF64.F64>,
  ms: array<BenchF64.F64>
) returns (e: BenchF64.F64) {
  var half := BenchF64.Parse("0.5");
  e := BenchF64.Zero();
  var i: i32 := 0;
  while i < 5 {
    var v2 := BenchF64.Add(
      BenchF64.Add(BenchF64.Mul(vxs[i], vxs[i]), BenchF64.Mul(vys[i], vys[i])),
      BenchF64.Mul(vzs[i], vzs[i])
    );
    e := BenchF64.Add(e, BenchF64.Mul(BenchF64.Mul(half, ms[i]), v2));
    var j: i32 := i + 1;
    while j < 5 {
      var dx := BenchF64.Sub(xs[i], xs[j]);
      var dy := BenchF64.Sub(ys[i], ys[j]);
      var dz := BenchF64.Sub(zs[i], zs[j]);
      var d2 := BenchF64.Add(BenchF64.Add(BenchF64.Mul(dx, dx), BenchF64.Mul(dy, dy)), BenchF64.Mul(dz, dz));
      var dist := BenchF64.Sqrt(d2);
      e := BenchF64.Sub(e, BenchF64.Div(BenchF64.Mul(ms[i], ms[j]), dist));
      j := j + 1;
    }
    i := i + 1;
  }
}

method Advance(
  xs: array<BenchF64.F64>, ys: array<BenchF64.F64>, zs: array<BenchF64.F64>,
  vxs: array<BenchF64.F64>, vys: array<BenchF64.F64>, vzs: array<BenchF64.F64>,
  ms: array<BenchF64.F64>,
  dt: BenchF64.F64
) {
  var i: i32 := 0;
  while i < 5 {
    var xi := xs[i];
    var yi := ys[i];
    var zi := zs[i];
    var vxi := vxs[i];
    var vyi := vys[i];
    var vzi := vzs[i];
    var mi := ms[i];
    var j: i32 := i + 1;
    while j < 5 {
      var dx := BenchF64.Sub(xi, xs[j]);
      var dy := BenchF64.Sub(yi, ys[j]);
      var dz := BenchF64.Sub(zi, zs[j]);
      var d2 := BenchF64.Add(BenchF64.Add(BenchF64.Mul(dx, dx), BenchF64.Mul(dy, dy)), BenchF64.Mul(dz, dz));
      var mag := BenchF64.Div(dt, BenchF64.Mul(d2, BenchF64.Sqrt(d2)));
      var mj := ms[j];
      // Exact left-associative (dx * mass) * mag matching oracle.
      vxi := BenchF64.Sub(vxi, BenchF64.Mul(BenchF64.Mul(dx, mj), mag));
      vyi := BenchF64.Sub(vyi, BenchF64.Mul(BenchF64.Mul(dy, mj), mag));
      vzi := BenchF64.Sub(vzi, BenchF64.Mul(BenchF64.Mul(dz, mj), mag));
      vxs[j] := BenchF64.Add(vxs[j], BenchF64.Mul(BenchF64.Mul(dx, mi), mag));
      vys[j] := BenchF64.Add(vys[j], BenchF64.Mul(BenchF64.Mul(dy, mi), mag));
      vzs[j] := BenchF64.Add(vzs[j], BenchF64.Mul(BenchF64.Mul(dz, mi), mag));
      j := j + 1;
    }
    vxs[i] := vxi;
    vys[i] := vyi;
    vzs[i] := vzi;
    i := i + 1;
  }
  i := 0;
  while i < 5 {
    xs[i] := BenchF64.Add(xs[i], BenchF64.Mul(dt, vxs[i]));
    ys[i] := BenchF64.Add(ys[i], BenchF64.Mul(dt, vys[i]));
    zs[i] := BenchF64.Add(zs[i], BenchF64.Mul(dt, vzs[i]));
    i := i + 1;
  }
}

method Main(args: seq<string>) {
  var steps: i32 := (if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 1000) else 1000) as i32;
  var xs, ys, zs, vxs, vys, vzs, ms := InitBodies();
  var e0 := Energy(xs, ys, zs, vxs, vys, vzs, ms);
  var dt := BenchF64.Parse("0.01");
  var s: i32 := 0;
  while s < steps {
    Advance(xs, ys, zs, vxs, vys, vzs, ms, dt);
    s := s + 1;
  }
  var e1 := Energy(xs, ys, zs, vxs, vys, vzs, ms);
  print BenchF64.ToFixed9(e0), "\n", BenchF64.ToFixed9(e1), "\n";
}
