newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000
newtype i64 = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

const CAP: i32 := 256
const KEY_SPACE: nat := 512
const LCG_A: bv64 := 6364136223846793005
const LCG_C: bv64 := 1442695040888963407
const FNV_OFFSET: bv64 := 0xCBF29CE484222325
const FNV_PRIME: bv64 := 1099511628211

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

method FormatHex16(v: bv64) returns (out: string) {
  var hex := "0123456789abcdef";
  var s := new char[16];
  var i := 0;
  while i < 16 {
    var shift := (15 - i) * 4;
    var nib := ((v >> shift) & 0xf) as int;
    s[i] := hex[nib];
    i := i + 1;
  }
  out := s[..];
}

class LruCache {
  var present: array<bool>
  var vals: array<bv64>
  var prev: array<i32>
  var next: array<i32>
  var head: i32
  var tail: i32
  var size: i32

  constructor() {
    present := new bool[KEY_SPACE](_ => false);
    vals := new bv64[KEY_SPACE](_ => 0);
    prev := new i32[KEY_SPACE](_ => -1);
    next := new i32[KEY_SPACE](_ => -1);
    head := -1;
    tail := -1;
    size := 0;
  }

  method Unlink(k: i32) {
    var p := prev[k];
    var n := next[k];
    if p != -1 {
      next[p] := n;
    } else {
      head := n;
    }
    if n != -1 {
      prev[n] := p;
    } else {
      tail := p;
    }
    prev[k] := -1;
    next[k] := -1;
  }

  method PushFront(k: i32) {
    prev[k] := -1;
    next[k] := head;
    if head != -1 {
      prev[head] := k;
    } else {
      tail := k;
    }
    head := k;
  }

  method MoveToFront(k: i32) {
    if head != k {
      Unlink(k);
      PushFront(k);
    }
  }

  method Get(k: i32) returns (found: bool, v: bv64) {
    if present[k] {
      MoveToFront(k);
      return true, vals[k];
    } else {
      return false, 0;
    }
  }

  method Put(k: i32, v: bv64) returns (evicted: bool) {
    evicted := false;
    if present[k] {
      vals[k] := v;
      MoveToFront(k);
    } else {
      if size == CAP {
        var oldTail := tail;
        Unlink(oldTail);
        present[oldTail] := false;
        size := size - 1;
        evicted := true;
      }
      present[k] := true;
      vals[k] := v;
      PushFront(k);
      size := size + 1;
    }
  }
}

method Main(args: seq<string>) {
  var n: i64 := (if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 2000) else 2000) as i64;
  var cache := new LruCache();
  var state: bv64 := 0x123456789ABCDEF0;
  var checksum: bv64 := FNV_OFFSET;
  var hits: i64 := 0;
  var misses: i64 := 0;
  var evictions: i64 := 0;

  var step: i64 := 0;
  while step < n {
    state := state * LCG_A + LCG_C;
    var op: bv64 := (state >> 32) % 10;
    var key: i32 := ((state >> 16) & 511) as i32;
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
      var v: bv64 := ((state >> 8) ^ (step as bv64)) & 0xFFFFFFFF;
      var ev := cache.Put(key, v);
      if ev {
        evictions := evictions + 1;
      }
    }
    step := step + 1;
  }

  var cur := cache.head;
  while cur != -1 {
    var mixed: bv64 := ((cur as bv64) << 32) | cache.vals[cur];
    checksum := (checksum ^ mixed) * FNV_PRIME;
    cur := cache.next[cur];
  }

  var hexStr := FormatHex16(checksum);
  print hits, " ", misses, " ", evictions, " ", cache.size, " ", hexStr, "\n";
}
