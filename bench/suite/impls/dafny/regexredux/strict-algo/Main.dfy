newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000

// 2-bit DNA encoding: A=0, C=1, G=2, T=3
// "agggtaaa" -> [0,2,2,2,3,0,0,0] = 0x2AC0
// "tttaccct" -> [3,3,3,0,1,1,1,3] = 0xFC57
const FWD_PACKED: bv32 := 0x2AC0
const REV_PACKED: bv32 := 0xFC57

function BaseCode(b: bv8): i32 {
  if b == 65 || b == 97 then 0
  else if b == 67 || b == 99 then 1
  else if b == 71 || b == 103 then 2
  else if b == 84 || b == 116 then 3
  else -1
}

// If `diff` (16 bits = 8 x 2-bit slots, slot 0 = MSB bits 14..15, slot 7 = LSB bits 0..1)
// has at most 1 non-zero slot, returns 0 (exact match) or 1..8 (1-based slot index); else -1.
function MatchSingleDiff(diff: bv32): i32 {
  if diff == 0 then 0
  else if (diff & 0x3FFF) == 0 then 1
  else if (diff & 0xCFFF) == 0 then 2
  else if (diff & 0xF3FF) == 0 then 3
  else if (diff & 0xFCFF) == 0 then 4
  else if (diff & 0xFF3F) == 0 then 5
  else if (diff & 0xFFCF) == 0 then 6
  else if (diff & 0xFFF3) == 0 then 7
  else if (diff & 0xFFFC) == 0 then 8
  else -1
}

method StripHeaders(inp: array<bv8>) returns (seqBuf: array<bv8>, clen: i32) {
  var ilen := inp.Length as i32;
  seqBuf := new bv8[(if ilen > 1 then ilen else 1) as nat](_ => 0);
  clen := 0;
  var i: i32 := 0;
  while i < ilen {
    var b := inp[i];
    if b == 62 { // '>'
      var j := i + 1;
      while j < ilen && inp[j] != 10 {
        j := j + 1;
      }
      if j < ilen {
        i := j + 1;
      } else {
        seqBuf[clen] := b;
        clen := clen + 1;
        i := i + 1;
      }
    } else if b == 10 {
      i := i + 1;
    } else {
      seqBuf[clen] := b;
      clen := clen + 1;
      i := i + 1;
    }
  }
}

method CountVariants(seqBuf: array<bv8>, n: i32) returns (counts: array<i32>) {
  counts := new i32[9](_ => 0);
  var lastEnd := new i32[9](_ => 0);
  var win: bv32 := 0;
  var run: i32 := 0;
  var i: i32 := 0;
  while i < n {
    var code := BaseCode(seqBuf[i]);
    if code < 0 {
      run := 0;
      win := 0;
    } else {
      win := ((win << 2) | (code as bv32)) & 0xFFFF;
      run := run + 1;
      if run >= 8 {
        var start := i - 7;
        var mf := MatchSingleDiff(win ^ FWD_PACKED);
        if mf >= 0 {
          if start >= lastEnd[mf] {
            counts[mf] := counts[mf] + 1;
            lastEnd[mf] := i + 1;
          }
        }
        var mr := MatchSingleDiff(win ^ REV_PACKED);
        if mr >= 0 {
          var pat: i32 := if mr == 0 then 0 else 9 - mr;
          if start >= lastEnd[pat] {
            counts[pat] := counts[pat] + 1;
            lastEnd[pat] := i + 1;
          }
        }
      }
    }
    i := i + 1;
  }
}

// Pass 1: tHa[Nt] -> <4>
method SubPass1(src: array<bv8>, n: i32, dst: array<bv8>) returns (outLen: i32) {
  outLen := 0;
  var i: i32 := 0;
  while i < n {
    if i + 3 < n && src[i] == 116 && src[i + 1] == 72 && src[i + 2] == 97
       && (src[i + 3] == 78 || src[i + 3] == 116)
    {
      dst[outLen] := 60; dst[outLen + 1] := 52; dst[outLen + 2] := 62;
      outLen := outLen + 3;
      i := i + 4;
    } else {
      dst[outLen] := src[i];
      outLen := outLen + 1;
      i := i + 1;
    }
  }
}

// Pass 2: aND|caN|Ha[DS]|WaS -> <3>
method SubPass2(src: array<bv8>, n: i32, dst: array<bv8>) returns (outLen: i32) {
  outLen := 0;
  var i: i32 := 0;
  while i < n {
    var b0 := src[i];
    if i + 2 < n && (
         (b0 == 97 && src[i + 1] == 78 && src[i + 2] == 68)
      || (b0 == 99 && src[i + 1] == 97 && src[i + 2] == 78)
      || (b0 == 72 && src[i + 1] == 97 && (src[i + 2] == 68 || src[i + 2] == 83))
      || (b0 == 87 && src[i + 1] == 97 && src[i + 2] == 83)
    ) {
      dst[outLen] := 60; dst[outLen + 1] := 51; dst[outLen + 2] := 62;
      outLen := outLen + 3;
      i := i + 3;
    } else {
      dst[outLen] := b0;
      outLen := outLen + 1;
      i := i + 1;
    }
  }
}

// Pass 3: a[NSt]|BY -> <2>  (NOTE: expands 2 bytes -> 3 bytes, caller ensures dst capacity >= 2*n)
method SubPass3(src: array<bv8>, n: i32, dst: array<bv8>) returns (outLen: i32) {
  outLen := 0;
  var i: i32 := 0;
  while i < n {
    var b0 := src[i];
    if i + 1 < n && (
         (b0 == 97 && (src[i + 1] == 78 || src[i + 1] == 83 || src[i + 1] == 116))
      || (b0 == 66 && src[i + 1] == 89)
    ) {
      dst[outLen] := 60; dst[outLen + 1] := 50; dst[outLen + 2] := 62;
      outLen := outLen + 3;
      i := i + 2;
    } else {
      dst[outLen] := b0;
      outLen := outLen + 1;
      i := i + 1;
    }
  }
}

// Pass 4: <[^>]*> -> |
method SubPass4(src: array<bv8>, n: i32, dst: array<bv8>) returns (outLen: i32) {
  outLen := 0;
  var i: i32 := 0;
  while i < n {
    if src[i] == 60 { // '<'
      var j := i + 1;
      while j < n && src[j] != 62 {
        j := j + 1;
      }
      if j < n {
        dst[outLen] := 124; // '|'
        outLen := outLen + 1;
        i := j + 1;
      } else {
        dst[outLen] := 60;
        outLen := outLen + 1;
        i := i + 1;
      }
    } else {
      dst[outLen] := src[i];
      outLen := outLen + 1;
      i := i + 1;
    }
  }
}

// Pass 5: \|[^|][^|]*\| -> -
method SubPass5(src: array<bv8>, n: i32, dst: array<bv8>) returns (outLen: i32) {
  outLen := 0;
  var i: i32 := 0;
  while i < n {
    if src[i] == 124 { // '|'
      if i + 1 < n && src[i + 1] != 124 {
        var j := i + 2;
        while j < n && src[j] != 124 {
          j := j + 1;
        }
        if j < n {
          dst[outLen] := 45; // '-'
          outLen := outLen + 1;
          i := j + 1;
        } else {
          dst[outLen] := 124;
          outLen := outLen + 1;
          i := i + 1;
        }
      } else {
        dst[outLen] := 124;
        outLen := outLen + 1;
        i := i + 1;
      }
    } else {
      dst[outLen] := src[i];
      outLen := outLen + 1;
      i := i + 1;
    }
  }
}

method Main(args: seq<string>) {
  var inp := BenchIO.ReadStdinBytes();
  var ilen := inp.Length as i32;
  var bufA, clen := StripHeaders(inp);
  var counts := CountVariants(bufA, clen);

  var names: seq<string> := [
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct"
  ];
  var pi := 0;
  while pi < 9 {
    print names[pi], " ", counts[pi], "\n";
    pi := pi + 1;
  }

  // Ping-pong buffers (allocate 2*clen + 16 so Pass 3's 2->3 expansion never overflows).
  var cap := clen * 2 + 16;
  var bufB := new bv8[cap as nat](_ => 0);
  var len1 := SubPass1(bufA, clen, bufB);

  var bufC := new bv8[cap as nat](_ => 0);
  var len2 := SubPass2(bufB, len1, bufC);
  var len3 := SubPass3(bufC, len2, bufB);
  var len4 := SubPass4(bufB, len3, bufC);
  var flen := SubPass5(bufC, len4, bufB);

  print "\n", ilen, "\n", clen, "\n", flen, "\n";
}
