import opened BenchF64

newtype I = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

function Norm2(x: F64, y: F64, z: F64): F64 {
  Add(Add(Mul(x, x), Mul(y, y)), Mul(z, z))
}

method Energy(s: array<F64>) returns (e: F64) {
  e := Zero();
  var half := Parse("0.5");
  var i: I := 0;
  while i < 35 {
    var v2 := Norm2(s[i+3], s[i+4], s[i+5]);
    e := Add(e, Mul(Mul(half, s[i+6]), v2));
    var j := i+7;
    while j < 35 {
      var d2 := Norm2(Sub(s[i], s[j]), Sub(s[i+1], s[j+1]), Sub(s[i+2], s[j+2]));
      e := Sub(e, Div(Mul(s[i+6], s[j+6]), Sqrt(d2)));
      j := j+7;
    }
    i := i+7;
  }
}

method Main(args: seq<string>) {
  var n := 1000;
  if |args| > 1 && |args[1]| > 0 {
    n := 0;
    for i := 0 to |args[1]| {
      n := 10*n + (args[1][i] as int - 48);
    }
  }
  var size := n as I;
  // x, y, z, vx, vy, vz and mass in AU/year units, with solar momentum balanced.
  var initial := [
    "0.0", "0.0", "0.0",
    "-0.00038766340719874267", "-0.0032753590371765707", "2.3935734080003e-05", "39.47841760435743",
    "4.841431442464721", "-1.1603200440274284", "-0.10362204447112311",
    "0.606326392995832", "2.81198684491626", "-0.02521836165988763", "0.03769367487038949",
    "8.34336671824458", "4.124798564124305", "-0.4035234171143214",
    "-1.0107743461787924", "1.8256623712304119", "0.008415761376584154", "0.011286326131968767",
    "12.894369562139131", "-15.111151401698631", "-0.22330757889265573",
    "1.0827910064415354", "0.8687130181696082", "-0.010832637401363636", "0.0017237240570597112",
    "15.379697114850917", "-25.919314609987964", "0.17925877295037118",
    "0.979090732243898", "0.5946989986476762", "-0.034755955504078104", "0.0020336868699246304"
  ];
  var s := new F64[35](i => Parse(initial[i]));
  var dt := Parse("0.01");
  var before := Energy(s);
  for step: I := 0 to size {
    var i: I := 0;
    while i < 35 {
      var j := i+7;
      var x, y, z, m := s[i], s[i+1], s[i+2], s[i+6];
      var vx, vy, vz := s[i+3], s[i+4], s[i+5];
      while j < 35 {
        var dx, dy, dz := Sub(x, s[j]), Sub(y, s[j+1]), Sub(z, s[j+2]);
        var d2 := Add(Add(Mul(dx, dx), Mul(dy, dy)), Mul(dz, dz));
        var mag := Div(dt, Mul(d2, Sqrt(d2)));
        var other := s[j+6];
        vx := Sub(vx, Mul(Mul(dx, other), mag));
        vy := Sub(vy, Mul(Mul(dy, other), mag));
        vz := Sub(vz, Mul(Mul(dz, other), mag));
        s[j+3] := Add(s[j+3], Mul(Mul(dx, m), mag));
        s[j+4] := Add(s[j+4], Mul(Mul(dy, m), mag));
        s[j+5] := Add(s[j+5], Mul(Mul(dz, m), mag));
        j := j+7;
      }
      s[i+3], s[i+4], s[i+5] := vx, vy, vz;
      s[i] := Add(x, Mul(dt, vx));
      s[i+1] := Add(y, Mul(dt, vy));
      s[i+2] := Add(z, Mul(dt, vz));
      i := i+7;
    }
  }
  var after := Energy(s);
  print ToFixed9(before), "\n", ToFixed9(after), "\n";
}
