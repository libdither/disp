newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000
newtype i64 = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

class KmerTable {
  var keys: array<bv64>
  var vals: array<i64>
  var used: array<bool>
  var cap: i32
  var mask: bv64
  var size: i32

  constructor(initCap: i32) {
    var c: i32 := 16;
    while c < initCap {
      c := c * 2;
    }
    cap := c;
    mask := (c - 1) as bv64;
    keys := new bv64[c as nat](_ => 0);
    vals := new i64[c as nat](_ => 0);
    used := new bool[c as nat](_ => false);
    size := 0;
  }

  function HashKey(k: bv64): bv64 {
    var x := (k ^ (k >> 30)) * 0xBF58476D1CE4E5B9;
    x ^ (x >> 27)
  }

  method Grow() {
    var oldKeys := keys;
    var oldVals := vals;
    var oldUsed := used;
    var oldCap := cap;

    var newCap := cap * 2;
    var newMask := (newCap - 1) as bv64;
    var nk := new bv64[newCap as nat](_ => 0);
    var nv := new i64[newCap as nat](_ => 0);
    var nu := new bool[newCap as nat](_ => false);

    var i: i32 := 0;
    while i < oldCap {
      if oldUsed[i] {
        var k := oldKeys[i];
        var slot := (HashKey(k) & newMask) as i32;
        while nu[slot] {
          slot := ((slot + 1) as bv64 & newMask) as i32;
        }
        nk[slot] := k;
        nv[slot] := oldVals[i];
        nu[slot] := true;
      }
      i := i + 1;
    }
    keys := nk;
    vals := nv;
    used := nu;
    cap := newCap;
    mask := newMask;
  }

  method Inc(k: bv64) {
    if (size + 1) * 2 > cap {
      Grow();
    }
    var slot := (HashKey(k) & mask) as i32;
    while used[slot] {
      if keys[slot] == k {
        vals[slot] := vals[slot] + 1;
        return;
      }
      slot := ((slot + 1) as bv64 & mask) as i32;
    }
    keys[slot] := k;
    vals[slot] := 1;
    used[slot] := true;
    size := size + 1;
  }

  method Get(k: bv64) returns (cnt: i64) {
    var slot := (HashKey(k) & mask) as i32;
    while used[slot] {
      if keys[slot] == k {
        return vals[slot];
      }
      slot := ((slot + 1) as bv64 & mask) as i32;
    }
    return 0;
  }
}

method ExtractThree(inp: array<bv8>) returns (dna: array<bv8>, dnaLen: i32) {
  var n := inp.Length as i32;
  dna := new bv8[(if n > 64 then n else 64) as nat](_ => 0);
  dnaLen := 0;
  var collecting := false;
  var i: i32 := 0;
  while i < n {
    var lineStart := i;
    while i < n && inp[i] != 10 && inp[i] != 13 {
      i := i + 1;
    }
    var contentEnd := i;
    if i < n {
      if inp[i] == 13 && i + 1 < n && inp[i + 1] == 10 {
        i := i + 2;
      } else {
        i := i + 1;
      }
    }
    if lineStart < contentEnd && inp[lineStart] == 62 { // '>'
      if collecting {
        break;
      }
      if contentEnd - lineStart >= 6
         && inp[lineStart + 1] == 84 // 'T'
         && inp[lineStart + 2] == 72 // 'H'
         && inp[lineStart + 3] == 82 // 'R'
         && inp[lineStart + 4] == 69 // 'E'
         && inp[lineStart + 5] == 69 // 'E'
      {
        collecting := true;
      }
      continue;
    }
    if collecting {
      var p := lineStart;
      while p < contentEnd {
        var b := inp[p];
        if b == 65 || b == 97 {
          dna[dnaLen] := 0; dnaLen := dnaLen + 1;
        } else if b == 67 || b == 99 {
          dna[dnaLen] := 1; dnaLen := dnaLen + 1;
        } else if b == 71 || b == 103 {
          dna[dnaLen] := 2; dnaLen := dnaLen + 1;
        } else if b == 84 || b == 116 {
          dna[dnaLen] := 3; dnaLen := dnaLen + 1;
        }
        p := p + 1;
      }
    }
  }
}

method PrintPct(tag: string, cnt: i64, total: i64) {
  var denom: i64 := if total > 0 then total else 1;
  var val: i64 := (200000 * cnt + denom) / (2 * denom);
  var whole := val / 1000;
  var frac := val % 1000;
  print tag, " ", whole, ".";
  if frac < 10 {
    print "00", frac, "\n";
  } else if frac < 100 {
    print "0", frac, "\n";
  } else {
    print frac, "\n";
  }
}

function PackPattern(pat: string): bv64 {
  PackPatternAux(pat, 0, 0)
}

function PackPatternAux(pat: string, i: nat, acc: bv64): bv64
  decreases |pat| - i
{
  if i >= |pat| then acc
  else
    var c := pat[i];
    var code: bv64 :=
      if c == 'A' || c == 'a' then 0
      else if c == 'C' || c == 'c' then 1
      else if c == 'G' || c == 'g' then 2
      else 3;
    PackPatternAux(pat, i + 1, (acc << 2) | code)
}

method CountAllKmers(dna: array<bv8>, n: i32, k: i32) returns (tbl: KmerTable) {
  var initCap: i32 := if k <= 4 then 512 else if k == 6 then 8192 else 16384;
  tbl := new KmerTable(initCap);
  if n < k {
    return;
  }
  var mask: bv64 := (1 as bv64 << ((k * 2) as int)) - 1;
  var code: bv64 := 0;
  var i: i32 := 0;
  while i < k - 1 {
    code := (code << 2) | (dna[i] as bv64);
    i := i + 1;
  }
  while i < n {
    code := ((code << 2) | (dna[i] as bv64)) & mask;
    tbl.Inc(code);
    i := i + 1;
  }
}

method Main(args: seq<string>) {
  var inp := BenchIO.ReadStdinBytes();
  var dna, n := ExtractThree(inp);
  var bases := "ACGT";

  // 1-mers
  var c1 := new i64[4](_ => 0);
  var i: i32 := 0;
  while i < n {
    var b := dna[i] as int;
    c1[b] := c1[b] + 1;
    i := i + 1;
  }
  var ord1 := new i32[4](idx => idx as i32);
  var a: i32 := 0;
  while a < 4 {
    var b: i32 := a + 1;
    while b < 4 {
      var ia := ord1[a];
      var ib := ord1[b];
      if c1[ib] > c1[ia] || (c1[ib] == c1[ia] && ib < ia) {
        ord1[a] := ib;
        ord1[b] := ia;
      }
      b := b + 1;
    }
    a := a + 1;
  }
  a := 0;
  while a < 4 {
    var idx := ord1[a] as int;
    PrintPct([bases[idx]], c1[idx], n as i64);
    a := a + 1;
  }
  print "\n";

  // 2-mers
  var c2 := new i64[16](_ => 0);
  if n >= 2 {
    i := 0;
    while i < n - 1 {
      var code := ((dna[i] as int) * 4) + (dna[i + 1] as int);
      c2[code] := c2[code] + 1;
      i := i + 1;
    }
  }
  var ord2 := new i32[16](idx => idx as i32);
  a := 0;
  while a < 16 {
    var b: i32 := a + 1;
    while b < 16 {
      var ia := ord2[a];
      var ib := ord2[b];
      if c2[ib] > c2[ia] || (c2[ib] == c2[ia] && ib < ia) {
        ord2[a] := ib;
        ord2[b] := ia;
      }
      b := b + 1;
    }
    a := a + 1;
  }
  var denom2: i64 := if n > 1 then (n - 1) as i64 else 1;
  a := 0;
  while a < 16 {
    var idx := ord2[a] as int;
    PrintPct([bases[idx / 4], bases[idx % 4]], c2[idx], denom2);
    a := a + 1;
  }
  print "\n";

  // k-mer hash tables for k = 3, 4, 6, 12, 18
  var queries: seq<string> := ["GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT"];
  var qi := 0;
  while qi < |queries| {
    var q := queries[qi];
    var tbl := CountAllKmers(dna, n, |q| as i32);
    var cnt := tbl.Get(PackPattern(q));
    print cnt, "\t", q, "\n";
    qi := qi + 1;
  }
}
