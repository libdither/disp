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

method Fannkuch(n: i32) returns (checksum: i32, maxFlips: i32) {
  if n <= 1 {
    return 0, 0;
  }
  var nNat := n as nat;
  var perm := new i32[nNat](_ => 0);
  var perm1 := new i32[nNat](i => i as i32);
  var count := new i32[nNat](i => (i + 1) as i32);

  maxFlips := 0;
  checksum := 0;
  var permIdx: i32 := 0;

  while true {
    var k := perm1[0];
    if k != 0 {
      var i: i32 := 0;
      while i < n {
        perm[i] := perm1[i];
        i := i + 1;
      }
      var flips: i32 := 0;
      while k != 0 {
        var lo: i32 := 0;
        var hi: i32 := k;
        while lo < hi {
          var tmp := perm[lo];
          perm[lo] := perm[hi];
          perm[hi] := tmp;
          lo := lo + 1;
          hi := hi - 1;
        }
        flips := flips + 1;
        k := perm[0];
      }
      if flips > maxFlips {
        maxFlips := flips;
      }
      if permIdx % 2 == 0 {
        checksum := checksum + flips;
      } else {
        checksum := checksum - flips;
      }
    }
    permIdx := permIdx + 1;

    var r: i32 := 1;
    while true {
      if r == n {
        return checksum, maxFlips;
      }
      var p0 := perm1[0];
      var j: i32 := 0;
      while j < r {
        perm1[j] := perm1[j + 1];
        j := j + 1;
      }
      perm1[r] := p0;
      count[r] := count[r] - 1;
      if count[r] > 0 {
        break;
      }
      count[r] := r + 1;
      r := r + 1;
    }
  }
}

method Main(args: seq<string>) {
  var n := if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 7) else 7;
  var chk, mf := Fannkuch(n as i32);
  print chk, "\n";
  print "Pfannkuchen(", n, ") = ", mf, "\n";
}
