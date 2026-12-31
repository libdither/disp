ghost predicate InRange(a: seq<int>, n: int) {
  |a| == n && forall i :: 0 <= i < n ==> 0 <= a[i] < n
}

ghost predicate Distinct(a: seq<int>) {
  forall i, j :: 0 <= i < j < |a| ==> a[i] != a[j]
}

ghost predicate IsPerm(a: seq<int>, n: int) {
  InRange(a, n) && Distinct(a)
}

ghost function Pow2(k: nat): nat
  decreases k
{
  if k == 0 then 1 else 2 * Pow2(k - 1)
}

// Conway Topswops potential: sum_{j=1}^{len-1} (if a[j] == j then 2^j else 0).
// Every prefix flip a[0..k] fixes a[k] = k while preserving a[j] for j > k,
// strictly increasing FixedMask(a) by at least 2!
ghost function FixedMaskPrefix(a: seq<int>, len: nat): nat
  requires len <= |a|
  decreases len
{
  if len <= 1 then 0
  else FixedMaskPrefix(a, len - 1) + (if a[len - 1] == len - 1 then Pow2(len - 1) else 0)
}

lemma FixedMaskBound(a: seq<int>, len: nat)
  requires len <= |a|
  ensures FixedMaskPrefix(a, len) < Pow2(len)
  decreases len
{
  if len <= 1 {
  } else {
    FixedMaskBound(a, len - 1);
  }
}

lemma FixedMaskIncreasesAfterFlip(oldA: seq<int>, newA: seq<int>, k: nat, len: nat)
  requires 1 <= k < len <= |oldA| && |newA| == |oldA|
  requires oldA[k] != k
  requires newA[k] == k
  requires forall j :: k < j < len ==> newA[j] == oldA[j]
  ensures FixedMaskPrefix(newA, len) > FixedMaskPrefix(oldA, len)
  decreases len
{
  if len == k + 1 {
    FixedMaskBound(oldA, k);
    assert FixedMaskPrefix(oldA, k + 1) == FixedMaskPrefix(oldA, k);
    assert FixedMaskPrefix(newA, k + 1) == FixedMaskPrefix(newA, k) + Pow2(k);
  } else {
    FixedMaskIncreasesAfterFlip(oldA, newA, k, len - 1);
  }
}

ghost function Fact(k: nat): nat
  decreases k
{
  if k == 0 then 1 else k * Fact(k - 1)
}

lemma FactPositive(k: nat)
  ensures Fact(k) >= 1
  decreases k
{
  if k > 0 {
    FactPositive(k - 1);
  }
}

// Mixed-radix potential for the CLBG `count` array: sum_{j=1}^{len-1} (count[j] - 1) * j!
ghost function MixedRadix(c: seq<int>, len: nat): nat
  requires len <= |c|
  requires forall j :: 1 <= j < len ==> 1 <= c[j] <= j + 1
  decreases len
{
  if len <= 1 then 0
  else MixedRadix(c, len - 1) + (c[len - 1] - 1) * Fact(len - 1)
}

lemma MixedRadixFullReset(c: seq<int>, r: nat)
  requires 1 <= r <= |c|
  requires forall j :: 1 <= j < r ==> c[j] == j + 1
  ensures MixedRadix(c, r) == Fact(r) - 1
  decreases r
{
  if r == 1 {
  } else {
    MixedRadixFullReset(c, r - 1);
    assert MixedRadix(c, r) == (Fact(r - 1) - 1) + (r - 1) * Fact(r - 1);
    assert Fact(r) == r * Fact(r - 1);
  }
}

lemma MixedRadixTailSame(c1: seq<int>, c2: seq<int>, r: nat, len: nat)
  requires 1 <= r < len <= |c1| && |c2| == |c1|
  requires forall j :: 1 <= j < len ==> 1 <= c1[j] <= j + 1 && 1 <= c2[j] <= j + 1
  requires forall j :: 1 <= j < r ==> c1[j] == 1 && c2[j] == j + 1
  requires c2[r] == c1[r] - 1
  requires forall j :: r < j < len ==> c2[j] == c1[j]
  ensures MixedRadix(c2, len) + 1 == MixedRadix(c1, len)
  decreases len
{
  if len == r + 1 {
    MixedRadixAllOnes(c1, r);
    MixedRadixFullReset(c2, r);
    assert MixedRadix(c1, r + 1) == (c1[r] - 1) * Fact(r);
    assert MixedRadix(c2, r + 1) == (Fact(r) - 1) + (c1[r] - 2) * Fact(r);
  } else {
    MixedRadixTailSame(c1, c2, r, len - 1);
  }
}

lemma MixedRadixAllOnes(c: seq<int>, r: nat)
  requires 1 <= r <= |c|
  requires forall j :: 1 <= j < r ==> c[j] == 1
  ensures MixedRadix(c, r) == 0
  decreases r
{
  if r > 1 {
    MixedRadixAllOnes(c, r - 1);
  }
}

method ReversePrefix(a: array<int>, k: nat)
  requires k < a.Length
  requires IsPerm(a[..], a.Length)
  modifies a
  ensures IsPerm(a[..], a.Length)
  ensures forall i :: 0 <= i <= k ==> a[i] == old(a[k - i])
  ensures forall i :: k < i < a.Length ==> a[i] == old(a[i])
{
  var lo: int := 0;
  var hi: int := k;
  while lo < hi
    invariant 0 <= lo <= k && 0 <= hi <= k && lo + hi == k
    invariant forall i :: 0 <= i < lo ==> a[i] == old(a[k - i])
    invariant forall i :: hi < i <= k ==> a[i] == old(a[k - i])
    invariant forall i :: lo <= i <= hi ==> a[i] == old(a[i])
    invariant forall i :: k < i < a.Length ==> a[i] == old(a[i])
    decreases hi - lo
  {
    var tmp := a[lo];
    a[lo] := a[hi];
    a[hi] := tmp;
    lo := lo + 1;
    hi := hi - 1;
  }
}

method RotatePrefix(a: array<int>, r: nat)
  requires 1 <= r < a.Length
  requires IsPerm(a[..], a.Length)
  modifies a
  ensures IsPerm(a[..], a.Length)
  ensures a[r] == old(a[0])
  ensures forall i :: 0 <= i < r ==> a[i] == old(a[i + 1])
  ensures forall i :: r < i < a.Length ==> a[i] == old(a[i])
{
  var p0 := a[0];
  var j: nat := 0;
  while j < r
    invariant 0 <= j <= r
    invariant forall i :: 0 <= i < j ==> a[i] == old(a[i + 1])
    invariant forall i :: j <= i < a.Length ==> a[i] == old(a[i])
    decreases r - j
  {
    a[j] := a[j + 1];
    j := j + 1;
  }
  a[r] := p0;
}

method CountFlips(perm1: array<int>, perm: array<int>) returns (flips: nat)
  requires perm1.Length >= 2 && perm.Length == perm1.Length && perm != perm1
  requires IsPerm(perm1[..], perm1.Length)
  modifies perm
  ensures flips >= 0
  ensures perm1[0] == 0 ==> flips == 0
  ensures perm1[0] != 0 ==> flips >= 1
{
  var n := perm1.Length;
  var k := perm1[0];
  if k == 0 {
    return 0;
  }
  var i: nat := 0;
  while i < n
    invariant 0 <= i <= n
    invariant forall j :: 0 <= j < i ==> perm[j] == perm1[j]
    decreases n - i
  {
    perm[i] := perm1[i];
    i := i + 1;
  }
  assert perm[..] == perm1[..];

  flips := 0;
  while k != 0
    invariant IsPerm(perm[..], n)
    invariant k == perm[0]
    invariant 0 <= k < n
    invariant flips >= 0
    invariant flips == 0 ==> k != 0
    decreases Pow2(n) - FixedMaskPrefix(perm[..], n)
  {
    ghost var before := perm[..];
    assert before[k] != k;
    FixedMaskBound(before, n);
    ReversePrefix(perm, k);
    FixedMaskIncreasesAfterFlip(before, perm[..], k, n);
    FixedMaskBound(perm[..], n);
    flips := flips + 1;
    k := perm[0];
  }
}

method Fannkuch(n: nat) returns (checksum: int, maxFlips: nat)
  ensures n <= 1 ==> checksum == 0 && maxFlips == 0
{
  if n <= 1 {
    return 0, 0;
  }
  var perm := new int[n](_ => 0);
  var perm1 := new int[n](i => i);
  var count := new int[n](i => i + 1);

  maxFlips := 0;
  checksum := 0;
  var permIdx: nat := 0;

  while true
    invariant IsPerm(perm1[..], n)
    invariant forall j :: 1 <= j < n ==> 1 <= count[j] <= j + 1
    decreases MixedRadix(count[..], n)
  {
    var flips := CountFlips(perm1, perm);
    if flips > maxFlips {
      maxFlips := flips;
    }
    if permIdx % 2 == 0 {
      checksum := checksum + flips;
    } else {
      checksum := checksum - flips;
    }
    permIdx := permIdx + 1;

    ghost var oldCount := count[..];
    var r: nat := 1;
    while true
      invariant 1 <= r <= n
      invariant IsPerm(perm1[..], n)
      invariant forall j :: 1 <= j < r ==> oldCount[j] == 1 && count[j] == j + 1
      invariant forall j :: r <= j < n ==> count[j] == oldCount[j] && 1 <= count[j] <= j + 1
      decreases n - r
    {
      if r == n {
        return checksum, maxFlips;
      }
      RotatePrefix(perm1, r);
      count[r] := count[r] - 1;
      if count[r] > 0 {
        MixedRadixTailSame(oldCount, count[..], r, n);
        break;
      }
      count[r] := r + 1;
      r := r + 1;
    }
  }
}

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

method Main(args: seq<string>) {
  var n: nat := if |args| > 1 && |args[1]| > 0 then ParseNat(args[1], 7) else 7;
  var chk, mf := Fannkuch(n);
  print chk, "\n";
  print "Pfannkuchen(", n, ") = ", mf, "\n";
}
