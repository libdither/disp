newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000

class ByteBuf {
  var data: array<bv8>
  var len: i32

  constructor(cap: i32) {
    var c := if cap < 4096 then 4096 else cap;
    data := new bv8[c as nat](_ => 0);
    len := 0;
  }

  method Ensure(extra: i32) {
    var need := len + extra;
    if need > data.Length as i32 {
      var ncap := data.Length as i32 * 2;
      while ncap < need {
        ncap := ncap * 2;
      }
      var nb := new bv8[ncap as nat](_ => 0);
      var i: i32 := 0;
      while i < len {
        nb[i] := data[i];
        i := i + 1;
      }
      data := nb;
    }
  }

  method AppendSlice(src: array<bv8>, start: i32, stop: i32) {
    var count := stop - start;
    if count <= 0 {
      return;
    }
    Ensure(count);
    var i: i32 := 0;
    while i < count {
      data[len] := src[start + i];
      len := len + 1;
      i := i + 1;
    }
  }
}

method MakeCompTable() returns (tbl: array<bv8>) {
  tbl := new bv8[256](i => i as bv8);
  // A/a -> T, B/b -> V, C/c -> G, D/d -> H, G/g -> C, H/h -> D
  tbl[65] := 84; tbl[97] := 84;
  tbl[66] := 86; tbl[98] := 86;
  tbl[67] := 71; tbl[99] := 71;
  tbl[68] := 72; tbl[100] := 72;
  tbl[71] := 67; tbl[103] := 67;
  tbl[72] := 68; tbl[104] := 68;
  // K/k -> M, M/m -> K, N/n -> N, R/r -> Y, S/s -> S
  tbl[75] := 77; tbl[107] := 77;
  tbl[77] := 75; tbl[109] := 75;
  tbl[78] := 78; tbl[110] := 78;
  tbl[82] := 89; tbl[114] := 89;
  tbl[83] := 83; tbl[115] := 83;
  // T/t -> A, U/u -> A, V/v -> B, W/w -> W, Y/y -> R
  tbl[84] := 65; tbl[116] := 65;
  tbl[85] := 65; tbl[117] := 65;
  tbl[86] := 66; tbl[118] := 66;
  tbl[87] := 87; tbl[119] := 87;
  tbl[89] := 82; tbl[121] := 82;
}

method FlushSection(
  inp: array<bv8>,
  hasHeader: bool,
  hdrStart: i32,
  hdrEnd: i32,
  seqBuf: ByteBuf,
  comp: array<bv8>,
  out: ByteBuf
) {
  if !hasHeader && seqBuf.len == 0 {
    return;
  }
  if hasHeader {
    out.AppendSlice(inp, hdrStart, hdrEnd);
  }
  var n := seqBuf.len;
  if n == 0 {
    return;
  }
  var lines := (n + 59) / 60;
  out.Ensure(n + lines);
  var idx: i32 := n;
  while idx > 0 {
    var chunk: i32 := if idx >= 60 then 60 else idx;
    var k: i32 := 0;
    while k < chunk {
      idx := idx - 1;
      out.data[out.len] := comp[seqBuf.data[idx] as int];
      out.len := out.len + 1;
      k := k + 1;
    }
    out.data[out.len] := 10;
    out.len := out.len + 1;
  }
}

method Main(args: seq<string>) {
  var inp := BenchIO.ReadStdinBytes();
  var n := inp.Length as i32;
  var comp := MakeCompTable();
  var out := new ByteBuf(n + 1024);
  var seqBuf := new ByteBuf(if n > 4096 then n else 4096);

  var hasHeader := false;
  var hdrStart: i32 := 0;
  var hdrEnd: i32 := 0;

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
    var lineEnd := i;
    if inp[lineStart] == 62 { // '>'
      FlushSection(inp, hasHeader, hdrStart, hdrEnd, seqBuf, comp, out);
      hasHeader := true;
      hdrStart := lineStart;
      hdrEnd := lineEnd;
      seqBuf.len := 0;
    } else {
      seqBuf.AppendSlice(inp, lineStart, contentEnd);
    }
  }
  FlushSection(inp, hasHeader, hdrStart, hdrEnd, seqBuf, comp, out);
  BenchIO.WriteStdoutBytes(out.data, out.len as int);
}
