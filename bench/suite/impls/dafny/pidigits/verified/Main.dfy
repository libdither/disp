function ParseNatAux(s: string, i: nat, acc: nat): nat
  requires i <= |s|
  decreases |s| - i
{
  if i == |s| then acc
  else if '0' <= s[i] <= '9' then
    ParseNatAux(s, i + 1, acc * 10 + (s[i] as int - '0' as int))
  else acc
}

function ParseNat(s: string, fallback: nat): nat {
  if |s| == 0 then fallback else ParseNatAux(s, 0, 0)
}

lemma DivNonNeg(a: int, b: int)
  requires a >= 0 && b > 0
  ensures a / b >= 0
  ensures a - b * (a / b) >= 0
{}

method DigitToChar(d: nat) returns (c: char)
  requires d <= 9
  ensures '0' <= c <= '9'
{
  c := ('0' as int + d) as char;
}

method RunSpigot(n: nat)
  decreases *
{
  var acc: int := 0;
  var den: int := 1;
  var num: int := 1;
  var k: nat := 0;
  var i: nat := 0;
  var line := new char[10];
  var col: nat := 0;

  while i < n
    invariant 0 <= i <= n
    invariant den >= 1
    invariant num >= 1
    invariant 0 <= col < 10
    invariant i % 10 == col
    decreases *
  {
    k := k + 1;
    var k2: int := k * 2 + 1;
    assert k2 >= 3;
    acc := (acc + num * 2) * k2;
    den := den * k2;
    num := num * k;
    assert den >= 1 && num >= 1;
    if num > acc {
      continue;
    }
    assert acc >= num >= 1;
    var n3 := num * 3 + acc;
    var n4 := num * 4 + acc;
    DivNonNeg(n3, den);
    DivNonNeg(n4, den);
    var d3 := n3 / den;
    var d4 := n4 / den;
    if d3 != d4 || d3 > 9 {
      continue;
    }
    assert 0 <= d3 <= 9;
    var ch := DigitToChar(d3);
    line[col] := ch;
    col := col + 1;
    i := i + 1;
    if col == 10 {
      print line[..], "\t:", i, "\n";
      col := 0;
    }
    acc := (acc - den * d3) * 10;
    num := num * 10;
  }

  if col > 0 {
    var p: nat := col;
    while p < 10
      invariant col <= p <= 10
      decreases 10 - p
    {
      line[p] := ' ';
      p := p + 1;
    }
    print line[..], "\t:", i, "\n";
  }
}

method Main(args: seq<string>)
  decreases *
{
  var n: nat := if |args| > 1 && |args[1]| > 0 then ParseNat(args[1], 30) else 30;
  RunSpigot(n);
}
