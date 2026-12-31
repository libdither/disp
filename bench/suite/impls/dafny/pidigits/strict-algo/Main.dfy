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

method Main(args: seq<string>) {
  var n := if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 30) else 30;
  var acc: int := 0;
  var den: int := 1;
  var num: int := 1;
  var k: int := 0;
  var i: int := 0;
  var line := new char[10];
  var col: int := 0;

  while i < n {
    k := k + 1;
    var k2 := k * 2 + 1;
    acc := (acc + num * 2) * k2;
    den := den * k2;
    num := num * k;
    if num > acc {
      continue;
    }
    var d3 := (num * 3 + acc) / den;
    var d4 := (num * 4 + acc) / den;
    if d3 != d4 {
      continue;
    }
    line[col] := ('0' as int + d3) as char;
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
    var p := col;
    while p < 10 {
      line[p] := ' ';
      p := p + 1;
    }
    print line[..], "\t:", i, "\n";
  }
}
