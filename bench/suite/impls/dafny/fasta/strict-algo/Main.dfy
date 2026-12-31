newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000

const IM: i32 := 139968
const IA: i32 := 3877
const IC: i32 := 29573

class ByteWriter {
  var buf: array<bv8>
  var len: i32

  constructor(cap: i32) {
    var c := if cap < 4096 then 4096 else cap;
    buf := new bv8[c as nat](_ => 0);
    len := 0;
  }

  method Ensure(extra: i32) {
    var need := len + extra;
    if need > buf.Length as i32 {
      var ncap := buf.Length as i32 * 2;
      while ncap < need {
        ncap := ncap * 2;
      }
      var nb := new bv8[ncap as nat](_ => 0);
      var i: i32 := 0;
      while i < len {
        nb[i] := buf[i];
        i := i + 1;
      }
      buf := nb;
    }
  }

  method WriteAscii(s: string) {
    var m := |s| as i32;
    Ensure(m);
    var i: i32 := 0;
    while i < m {
      buf[len] := (s[i] as int) as bv8;
      len := len + 1;
      i := i + 1;
    }
  }
}

method BuildLut(chars: seq<bv8>, probs: seq<string>) returns (lut: array<bv8>) {
  lut := new bv8[IM as nat](_ => 0);
  var imF := BenchF64.FromInt(IM as int);
  var cum := BenchF64.Zero();
  var prev: i32 := 0;
  var idx := 0;
  while idx < |chars| {
    cum := BenchF64.Add(cum, BenchF64.Parse(probs[idx]));
    var endIdx: i32;
    if idx == |chars| - 1 {
      endIdx := IM;
    } else {
      var lim := BenchF64.ToInt(BenchF64.Mul(cum, imF)) as i32;
      while lim < IM && BenchF64.Lt(BenchF64.Div(BenchF64.FromInt(lim as int), imF), cum) {
        lim := lim + 1;
      }
      while lim > 0 && BenchF64.Ge(BenchF64.Div(BenchF64.FromInt((lim - 1) as int), imF), cum) {
        lim := lim - 1;
      }
      endIdx := if lim > IM then IM else lim;
    }
    var j := prev;
    while j < endIdx {
      lut[j] := chars[idx];
      j := j + 1;
    }
    if endIdx > prev {
      prev := endIdx;
    }
    idx := idx + 1;
  }
}

method RepeatFasta(alu: string, count: i32, w: ByteWriter) {
  var k := |alu| as i32;
  var ext := new bv8[(k + 60) as nat](_ => 0);
  var i: i32 := 0;
  while i < k {
    ext[i] := (alu[i] as int) as bv8;
    i := i + 1;
  }
  i := 0;
  while i < 60 {
    ext[k + i] := ext[i];
    i := i + 1;
  }
  var lines := (count + 59) / 60;
  w.Ensure(count + lines);
  var pos: i32 := 0;
  var rem := count;
  while rem > 0 {
    var m: i32 := if rem >= 60 then 60 else rem;
    var j: i32 := 0;
    while j < m {
      w.buf[w.len] := ext[pos + j];
      w.len := w.len + 1;
      j := j + 1;
    }
    w.buf[w.len] := 10;
    w.len := w.len + 1;
    pos := (pos + m) % k;
    rem := rem - m;
  }
}

method RandomFasta(lut: array<bv8>, count: i32, seed0: i32, w: ByteWriter) returns (seed: i32) {
  var lines := (count + 59) / 60;
  w.Ensure(count + lines);
  seed := seed0;
  var rem := count;
  while rem > 0 {
    var m: i32 := if rem >= 60 then 60 else rem;
    var j: i32 := 0;
    while j < m {
      seed := (seed * IA + IC) % IM;
      w.buf[w.len] := lut[seed];
      w.len := w.len + 1;
      j := j + 1;
    }
    w.buf[w.len] := 10;
    w.len := w.len + 1;
    rem := rem - m;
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
  var n: i32 := (if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 1000) else 1000) as i32;
  var alu :=
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

  var iubChars: seq<bv8> := [97, 99, 103, 116, 66, 68, 72, 75, 77, 78, 82, 83, 86, 87, 89];
  var iubProbs: seq<string> := [
    "0.27", "0.12", "0.12", "0.27",
    "0.02", "0.02", "0.02", "0.02", "0.02", "0.02", "0.02", "0.02", "0.02", "0.02", "0.02"
  ];
  var hsChars: seq<bv8> := [97, 99, 103, 116];
  var hsProbs: seq<string> := [
    "0.3029549426680", "0.1979883004921", "0.1975473066391", "0.3015094502008"
  ];

  var iubLut := BuildLut(iubChars, iubProbs);
  var hsLut := BuildLut(hsChars, hsProbs);

  var estCap := n * 11 + 256;
  var w := new ByteWriter(estCap);

  w.WriteAscii(">ONE Homo sapiens alu\n");
  RepeatFasta(alu, 2 * n, w);
  w.WriteAscii(">TWO IUB ambiguity codes\n");
  var seed := RandomFasta(iubLut, 3 * n, 42, w);
  w.WriteAscii(">THREE Homo sapiens frequency\n");
  var _ := RandomFasta(hsLut, 5 * n, seed, w);

  BenchIO.WriteStdoutBytes(w.buf, w.len as int);
}
