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

method AppendIntAscii(buf: array<bv8>, pos0: i32, v0: i32) returns (pos: i32) {
  pos := pos0;
  var v := v0;
  if v == 0 {
    buf[pos] := 48;
    pos := pos + 1;
    return;
  }
  var tmp := new bv8[12](_ => 0);
  var k: i32 := 0;
  while v > 0 {
    tmp[k] := (48 + (v % 10) as int) as bv8;
    v := v / 10;
    k := k + 1;
  }
  while k > 0 {
    k := k - 1;
    buf[pos] := tmp[k];
    pos := pos + 1;
  }
}

method Main(args: seq<string>) {
  var n: i32 := (if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 200) else 200) as i32;
  var zero := BenchF64.Zero();
  var one := BenchF64.Parse("1.0");
  var oneHalf := BenchF64.Parse("1.5");
  var two := BenchF64.Parse("2.0");
  var four := BenchF64.Parse("4.0");
  var invN := BenchF64.Div(two, BenchF64.FromU64(n as bv64));

  var crs := new BenchF64.F64[n as nat](_ => zero);
  var x: i32 := 0;
  while x < n {
    crs[x] := BenchF64.Sub(BenchF64.Mul(BenchF64.FromU64(x as bv64), invN), oneHalf);
    x := x + 1;
  }

  var rowBytes: i32 := (n + 7) / 8;
  var out := new bv8[(n * rowBytes + 32) as nat](_ => 0);
  var pos: i32 := 0;
  out[pos] := 80; pos := pos + 1; // 'P'
  out[pos] := 52; pos := pos + 1; // '4'
  out[pos] := 10; pos := pos + 1; // '\n'
  pos := AppendIntAscii(out, pos, n);
  out[pos] := 32; pos := pos + 1; // ' '
  pos := AppendIntAscii(out, pos, n);
  out[pos] := 10; pos := pos + 1; // '\n'

  var y: i32 := 0;
  while y < n {
    var ci := BenchF64.Sub(BenchF64.Mul(BenchF64.FromU64(y as bv64), invN), one);
    var bitAcc: bv8 := 0;
    var bitNum: i32 := 0;
    x := 0;
    while x < n {
      var cr := crs[x];
      var zr := cr;
      var zi := ci;
      var bit: bv8 := 1;
      var it: i32 := 0;
      while it < 50 {
        var tr := BenchF64.Mul(zr, zr);
        var ti := BenchF64.Mul(zi, zi);
        if BenchF64.Gt(BenchF64.Add(tr, ti), four) {
          bit := 0;
          break;
        }
        zi := BenchF64.Add(BenchF64.Mul(BenchF64.Add(zr, zr), zi), ci);
        zr := BenchF64.Add(BenchF64.Sub(tr, ti), cr);
        it := it + 1;
      }
      bitAcc := (bitAcc << 1) | bit;
      bitNum := bitNum + 1;
      if bitNum == 8 {
        out[pos] := bitAcc;
        pos := pos + 1;
        bitAcc := 0;
        bitNum := 0;
      }
      x := x + 1;
    }
    if bitNum > 0 {
      out[pos] := bitAcc << ((8 - bitNum) as int);
      pos := pos + 1;
    }
    y := y + 1;
  }

  BenchIO.WriteStdoutBytes(out, pos as int);
}
