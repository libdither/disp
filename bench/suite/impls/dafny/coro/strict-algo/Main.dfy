newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000

class SieveStage {
  var prime: i32
  var prev: SieveStage?
  var cur: i32

  constructor Source() {
    prime := 0;
    prev := null;
    cur := 2;
  }

  constructor Filter(p: i32, upstream: SieveStage) {
    prime := p;
    prev := upstream;
    cur := 0;
  }

  method Next() returns (v: i32) {
    if prev == null {
      v := cur;
      cur := cur + 1;
    } else {
      while true {
        var x := prev.Next();
        if x % prime != 0 {
          v := x;
          return;
        }
      }
    }
  }
}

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
  var n := if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 100) else 100;
  if n <= 0 {
    return;
  }
  var head := new SieveStage.Source();
  var i := 0;
  while i < n {
    var p := head.Next();
    print p, "\n";
    head := new SieveStage.Filter(p, head);
    i := i + 1;
  }
}
