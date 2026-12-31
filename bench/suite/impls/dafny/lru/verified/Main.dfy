const CAP: int := 256
const KEY_SPACE: int := 512
const LCG_A: bv64 := 6364136223846793005
const LCG_C: bv64 := 1442695040888963407
const FNV_OFFSET: bv64 := 0xCBF29CE484222325
const FNV_PRIME: bv64 := 1099511628211

ghost predicate DistinctSeq(s: seq<int>) {
  forall i, j :: 0 <= i < j < |s| ==> s[i] != s[j]
}

ghost predicate ValidState(
  ord: seq<int>,
  pres: seq<bool>,
  pr: seq<int>,
  nx: seq<int>,
  hd: int,
  tl: int
) {
  |pres| == KEY_SPACE
  && |pr| == KEY_SPACE
  && |nx| == KEY_SPACE
  && |ord| <= CAP
  && DistinctSeq(ord)
  && (forall i :: 0 <= i < |ord| ==> 0 <= ord[i] < KEY_SPACE && pres[ord[i]])
  && (forall k :: 0 <= k < KEY_SPACE && pres[k] ==> k in ord)
  && (forall k :: 0 <= k < KEY_SPACE && !pres[k] ==> pr[k] == -1 && nx[k] == -1)
  && (|ord| == 0 ==> hd == -1 && tl == -1)
  && (|ord| > 0 ==> hd == ord[0] && tl == ord[|ord| - 1])
  && (forall i {:trigger pr[ord[i]]} :: 0 <= i < |ord| ==> pr[ord[i]] == (if i == 0 then -1 else ord[i - 1]))
  && (forall i {:trigger nx[ord[i]]} :: 0 <= i < |ord| ==> nx[ord[i]] == (if i + 1 == |ord| then -1 else ord[i + 1]))
}

ghost function FindIdx(ord: seq<int>, k: int): nat
  requires k in ord
  ensures FindIdx(ord, k) < |ord| && ord[FindIdx(ord, k)] == k
  decreases |ord|
{
  if ord[0] == k then 0 else 1 + FindIdx(ord[1..], k)
}

lemma LemmaInsertFrontValid(
  oldOrd: seq<int>, oldPres: seq<bool>, oldPr: seq<int>, oldNx: seq<int>,
  oldHd: int, oldTl: int,
  k: int,
  newPres: seq<bool>, newPr: seq<int>, newNx: seq<int>,
  newHd: int, newTl: int
)
  requires ValidState(oldOrd, oldPres, oldPr, oldNx, oldHd, oldTl)
  requires 0 <= k < KEY_SPACE && !oldPres[k] && |oldOrd| < CAP
  requires newPres == oldPres[k := true]
  requires newNx == oldNx[k := oldHd]
  requires newPr == (if oldHd != -1 then oldPr[k := -1][oldHd := k] else oldPr[k := -1])
  requires newHd == k
  requires newTl == (if oldHd != -1 then oldTl else k)
  ensures ValidState([k] + oldOrd, newPres, newPr, newNx, newHd, newTl)
{
  var ord := [k] + oldOrd;
  assert !(k in oldOrd);
  forall x | 0 <= x < KEY_SPACE && newPres[x]
    ensures x in ord
  {
    if x == k {
      assert ord[0] == k;
    } else {
      assert x in oldOrd;
      var j := FindIdx(oldOrd, x);
      assert ord[j + 1] == x;
    }
  }
  forall i | 0 <= i < |ord|
    ensures newPr[ord[i]] == (if i == 0 then -1 else ord[i - 1])
    ensures newNx[ord[i]] == (if i + 1 == |ord| then -1 else ord[i + 1])
  {
    if i == 0 {
      assert ord[0] == k;
      if |oldOrd| > 0 {
        assert oldHd == oldOrd[0] == ord[1];
      }
    } else {
      assert ord[i] == oldOrd[i - 1] && ord[i] != k;
      assert oldNx[oldOrd[i - 1]] == (if i == |oldOrd| then -1 else oldOrd[i]);
      assert oldPr[oldOrd[i - 1]] == (if i - 1 == 0 then -1 else oldOrd[i - 2]);
      if i == 1 {
        assert ord[1] == oldHd;
      } else {
        assert ord[i] != oldHd;
      }
      if i + 1 < |ord| {
        assert ord[i + 1] == oldOrd[i];
      }
    }
  }
}

lemma LemmaRemoveDistinct(oldOrd: seq<int>, idx: nat)
  requires DistinctSeq(oldOrd) && idx < |oldOrd|
  ensures DistinctSeq(oldOrd[..idx] + oldOrd[idx + 1..])
{
  var ord := oldOrd[..idx] + oldOrd[idx + 1..];
  forall i, j | 0 <= i < j < |ord|
    ensures ord[i] != ord[j]
  {
    var oi := if i < idx then i else i + 1;
    var oj := if j < idx then j else j + 1;
    assert oi < oj && ord[i] == oldOrd[oi] && ord[j] == oldOrd[oj];
  }
}

lemma LemmaRemovePrev(
  oldOrd: seq<int>, oldPres: seq<bool>, oldPr: seq<int>, oldNx: seq<int>,
  oldHd: int, oldTl: int,
  idx: nat, k: int, p: int, n: int,
  newPr: seq<int>
)
  requires ValidState(oldOrd, oldPres, oldPr, oldNx, oldHd, oldTl)
  requires idx < |oldOrd| && oldOrd[idx] == k
  requires p == (if idx == 0 then -1 else oldOrd[idx - 1])
  requires n == (if idx + 1 == |oldOrd| then -1 else oldOrd[idx + 1])
  requires newPr == (if n != -1 then oldPr[n := p][k := -1] else oldPr[k := -1])
  ensures var ord := oldOrd[..idx] + oldOrd[idx + 1..];
          forall i {:trigger newPr[ord[i]]} :: 0 <= i < |ord| ==> newPr[ord[i]] == (if i == 0 then -1 else ord[i - 1])
{
  var ord := oldOrd[..idx] + oldOrd[idx + 1..];
  forall i | 0 <= i < |ord|
    ensures newPr[ord[i]] == (if i == 0 then -1 else ord[i - 1])
  {
    if i < idx {
      assert ord[i] == oldOrd[i] && ord[i] != k && ord[i] != n;
      assert oldPr[oldOrd[i]] == (if i == 0 then -1 else oldOrd[i - 1]);
      if i > 0 { assert ord[i - 1] == oldOrd[i - 1]; }
    } else {
      assert ord[i] == oldOrd[i + 1] && ord[i] != k;
      if i == idx {
        assert ord[i] == n;
        if idx > 0 { assert ord[i - 1] == oldOrd[idx - 1] == p; }
      } else {
        assert ord[i] != n;
        assert oldPr[oldOrd[i + 1]] == oldOrd[i];
        assert ord[i - 1] == oldOrd[i];
      }
    }
  }
}

lemma LemmaRemoveNext(
  oldOrd: seq<int>, oldPres: seq<bool>, oldPr: seq<int>, oldNx: seq<int>,
  oldHd: int, oldTl: int,
  idx: nat, k: int, p: int, n: int,
  newNx: seq<int>
)
  requires ValidState(oldOrd, oldPres, oldPr, oldNx, oldHd, oldTl)
  requires idx < |oldOrd| && oldOrd[idx] == k
  requires p == (if idx == 0 then -1 else oldOrd[idx - 1])
  requires n == (if idx + 1 == |oldOrd| then -1 else oldOrd[idx + 1])
  requires newNx == (if p != -1 then oldNx[p := n][k := -1] else oldNx[k := -1])
  ensures var ord := oldOrd[..idx] + oldOrd[idx + 1..];
          forall i {:trigger newNx[ord[i]]} :: 0 <= i < |ord| ==> newNx[ord[i]] == (if i + 1 == |ord| then -1 else ord[i + 1])
{
  var ord := oldOrd[..idx] + oldOrd[idx + 1..];
  forall i | 0 <= i < |ord|
    ensures newNx[ord[i]] == (if i + 1 == |ord| then -1 else ord[i + 1])
  {
    if i < idx {
      assert ord[i] == oldOrd[i] && ord[i] != k;
      if i + 1 == idx {
        assert ord[i] == p;
        if idx + 1 < |oldOrd| { assert ord[i + 1] == oldOrd[idx + 1] == n; }
      } else {
        assert ord[i] != p;
        assert oldNx[oldOrd[i]] == oldOrd[i + 1];
        assert ord[i + 1] == oldOrd[i + 1];
      }
    } else {
      assert ord[i] == oldOrd[i + 1] && ord[i] != k && ord[i] != p;
      assert oldNx[oldOrd[i + 1]] == (if i + 2 == |oldOrd| then -1 else oldOrd[i + 2]);
      if i + 1 < |ord| { assert ord[i + 1] == oldOrd[i + 2]; }
    }
  }
}

lemma LemmaRemoveValid(
  oldOrd: seq<int>, oldPres: seq<bool>, oldPr: seq<int>, oldNx: seq<int>,
  oldHd: int, oldTl: int,
  idx: nat, k: int, p: int, n: int,
  newPres: seq<bool>, newPr: seq<int>, newNx: seq<int>,
  newHd: int, newTl: int
)
  requires ValidState(oldOrd, oldPres, oldPr, oldNx, oldHd, oldTl)
  requires idx < |oldOrd| && oldOrd[idx] == k
  requires p == (if idx == 0 then -1 else oldOrd[idx - 1])
  requires n == (if idx + 1 == |oldOrd| then -1 else oldOrd[idx + 1])
  requires newPres == oldPres[k := false]
  requires newNx == (if p != -1 then oldNx[p := n][k := -1] else oldNx[k := -1])
  requires newPr == (if n != -1 then oldPr[n := p][k := -1] else oldPr[k := -1])
  requires newHd == (if p != -1 then oldHd else n)
  requires newTl == (if n != -1 then oldTl else p)
  ensures ValidState(oldOrd[..idx] + oldOrd[idx + 1..], newPres, newPr, newNx, newHd, newTl)
{
  var ord := oldOrd[..idx] + oldOrd[idx + 1..];
  LemmaRemoveDistinct(oldOrd, idx);
  LemmaRemovePrev(oldOrd, oldPres, oldPr, oldNx, oldHd, oldTl, idx, k, p, n, newPr);
  LemmaRemoveNext(oldOrd, oldPres, oldPr, oldNx, oldHd, oldTl, idx, k, p, n, newNx);

  forall x | 0 <= x < KEY_SPACE && newPres[x]
    ensures x in ord
  {
    assert x != k && oldPres[x];
    var j := FindIdx(oldOrd, x);
    assert j != idx;
    if j < idx {
      assert ord[j] == x;
    } else {
      assert ord[j - 1] == x;
    }
  }
  forall x | 0 <= x < KEY_SPACE && !newPres[x]
    ensures newPr[x] == -1 && newNx[x] == -1
  {
    if x != k {
      assert !oldPres[x];
      assert p != -1 ==> oldPres[p];
      assert n != -1 ==> oldPres[n];
      assert x != p && x != n;
    }
  }
}

class VerifiedLruCache {
  const present: array<bool>
  const vals: array<bv64>
  const prev: array<int>
  const next: array<int>
  var head: int
  var tail: int
  var size: int
  ghost var order: seq<int>

  ghost predicate Valid()
    reads this, present, prev, next
  {
    present.Length == KEY_SPACE
    && vals.Length == KEY_SPACE
    && prev.Length == KEY_SPACE
    && next.Length == KEY_SPACE
    && (present as object != vals as object)
    && (present as object != prev as object)
    && (present as object != next as object)
    && (vals as object != prev as object)
    && (vals as object != next as object)
    && (prev != next)
    && size == |order|
    && ValidState(order, present[..], prev[..], next[..], head, tail)
  }

  constructor()
    ensures Valid()
    ensures size == 0 && order == []
    ensures fresh(present) && fresh(vals) && fresh(prev) && fresh(next)
  {
    present := new bool[KEY_SPACE](_ => false);
    vals := new bv64[KEY_SPACE](_ => 0);
    prev := new int[KEY_SPACE](_ => -1);
    next := new int[KEY_SPACE](_ => -1);
    head := -1;
    tail := -1;
    size := 0;
    order := [];
  }

  method RemoveKey(k: int)
    requires Valid()
    requires 0 <= k < KEY_SPACE && present[k]
    modifies this, present, prev, next
    ensures Valid()
    ensures !present[k]
    ensures size == old(size) - 1
    ensures forall x :: 0 <= x < KEY_SPACE && x != k ==> present[x] == old(present[x])
  {
    ghost var oldOrd := order;
    ghost var oldPres := present[..];
    ghost var oldPr := prev[..];
    ghost var oldNx := next[..];
    ghost var oldHd := head;
    ghost var oldTl := tail;
    ghost var idx := FindIdx(oldOrd, k);

    var p := prev[k];
    var n := next[k];
    assert oldPr[oldOrd[idx]] == p && oldNx[oldOrd[idx]] == n;
    assert p == (if idx == 0 then -1 else oldOrd[idx - 1]);
    assert n == (if idx + 1 == |oldOrd| then -1 else oldOrd[idx + 1]);
    if p != -1 {
      assert 0 <= p < KEY_SPACE;
      next[p] := n;
    } else {
      head := n;
    }
    if n != -1 {
      assert 0 <= n < KEY_SPACE;
      prev[n] := p;
    } else {
      tail := p;
    }
    prev[k] := -1;
    next[k] := -1;
    present[k] := false;
    size := size - 1;
    order := oldOrd[..idx] + oldOrd[idx + 1..];

    LemmaRemoveValid(
      oldOrd, oldPres, oldPr, oldNx, oldHd, oldTl,
      idx, k, p, n,
      present[..], prev[..], next[..], head, tail
    );
  }

  method InsertFront(k: int, v: bv64)
    requires Valid()
    requires 0 <= k < KEY_SPACE && !present[k]
    requires size < CAP
    modifies this, present, vals, prev, next
    ensures Valid()
    ensures present[k] && vals[k] == v
    ensures head == k && size == old(size) + 1
    ensures order == [k] + old(order)
  {
    ghost var oldOrd := order;
    ghost var oldPres := present[..];
    ghost var oldPr := prev[..];
    ghost var oldNx := next[..];
    ghost var oldHd := head;
    ghost var oldTl := tail;

    prev[k] := -1;
    next[k] := head;
    if head != -1 {
      prev[head] := k;
    } else {
      tail := k;
    }
    head := k;
    present[k] := true;
    vals[k] := v;
    size := size + 1;
    order := [k] + oldOrd;

    LemmaInsertFrontValid(
      oldOrd, oldPres, oldPr, oldNx, oldHd, oldTl,
      k,
      present[..], prev[..], next[..], head, tail
    );
  }

  method Get(k: int) returns (found: bool, v: bv64)
    requires Valid()
    requires 0 <= k < KEY_SPACE
    modifies this, present, vals, prev, next
    ensures Valid()
    ensures found == old(present[k])
    ensures found ==> v == old(vals[k]) && head == k
    ensures size == old(size)
  {
    if present[k] {
      v := vals[k];
      if head != k {
        RemoveKey(k);
        InsertFront(k, v);
      }
      found := true;
    } else {
      found := false;
      v := 0;
    }
  }

  method Put(k: int, v: bv64) returns (evicted: bool)
    requires Valid()
    requires 0 <= k < KEY_SPACE
    modifies this, present, vals, prev, next
    ensures Valid()
    ensures present[k] && vals[k] == v && head == k
    ensures evicted <==> (!old(present[k]) && old(size) == CAP)
    ensures 1 <= size <= CAP
  {
    evicted := false;
    if present[k] {
      if head == k {
        vals[k] := v;
      } else {
        RemoveKey(k);
        InsertFront(k, v);
      }
    } else {
      if size == CAP {
        var oldTail := tail;
        assert oldTail == order[size - 1];
        RemoveKey(oldTail);
        evicted := true;
      }
      InsertFront(k, v);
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

method FormatHex16(v: bv64) returns (out: string)
  ensures |out| == 16
{
  var hex := "0123456789abcdef";
  var s := new char[16];
  var i: nat := 0;
  while i < 16
    invariant 0 <= i <= 16
    decreases 16 - i
  {
    var shift: nat := (15 - i) * 4;
    var nib: nat := ((v >> shift) & 0xf) as nat;
    assert nib < 16;
    s[i] := hex[nib];
    i := i + 1;
  }
  out := s[..];
}

method Main(args: seq<string>) {
  var n: nat := if |args| > 1 && |args[1]| > 0 then ParseNat(args[1], 2000) else 2000;
  var cache := new VerifiedLruCache();
  var state: bv64 := 0x123456789ABCDEF0;
  var checksum: bv64 := FNV_OFFSET;
  var hits: nat := 0;
  var misses: nat := 0;
  var evictions: nat := 0;

  var step: nat := 0;
  while step < n
    invariant 0 <= step <= n
    invariant cache.Valid()
    invariant hits + misses <= step
    invariant evictions <= step
    decreases n - step
  {
    state := state * LCG_A + LCG_C;
    var op: bv64 := (state >> 32) % 10;
    var keyBv: bv64 := (state >> 16) & 511;
    assert keyBv < 512;
    var key: int := keyBv as int;
    if op < 6 {
      var found, valOut := cache.Get(key);
      if found {
        hits := hits + 1;
        checksum := (checksum ^ valOut) * FNV_PRIME;
      } else {
        misses := misses + 1;
        checksum := (checksum ^ ((key as bv64) + 1)) * FNV_PRIME;
      }
    } else {
      var stepBv: bv64 := (step % 0x1_0000_0000_0000_0000) as bv64;
      var v: bv64 := ((state >> 8) ^ stepBv) & 0xFFFFFFFF;
      var ev := cache.Put(key, v);
      if ev {
        evictions := evictions + 1;
      }
    }
    step := step + 1;
  }

  var cur := cache.head;
  ghost var idx: nat := 0;
  while cur != -1
    invariant cache.Valid()
    invariant 0 <= idx <= cache.size
    invariant idx == cache.size <==> cur == -1
    invariant idx < cache.size ==> cur == cache.order[idx]
    decreases cache.size - idx
  {
    assert 0 <= idx < cache.size;
    assert cur == cache.order[idx];
    assert 0 <= cur < KEY_SPACE;
    assert cache.next[..][cache.order[idx]] == (if idx + 1 == cache.size then -1 else cache.order[idx + 1]);
    var mixed: bv64 := ((cur as bv64) << 32) | cache.vals[cur];
    checksum := (checksum ^ mixed) * FNV_PRIME;
    cur := cache.next[cur];
    idx := idx + 1;
    if idx < cache.size {
      assert cur == cache.order[idx] && 0 <= cur;
    } else {
      assert cur == -1;
    }
  }
  assert idx == cache.size;

  var hexStr := FormatHex16(checksum);
  print hits, " ", misses, " ", evictions, " ", cache.size, " ", hexStr, "\n";
}
