private def IM : Nat := 139968
private def IM32 : UInt32 := 139968
private def IMF : Float := 139968.0

private def aluBytes : ByteArray :=
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA".toUTF8

private def buildLut (chars : ByteArray) (probs : Array Float) : ByteArray := Id.run do
  let mut lut := ByteArray.emptyWithCapacity IM
  let mut cum : Float := 0.0
  let mut prev : Nat := 0
  let nTbl := chars.size
  for idx in [0:nTbl] do
    cum := cum + probs[idx]!
    let endIdx : Nat :=
      if idx + 1 == nTbl then IM
      else Id.run do
        let mut lim : Nat := (cum * IMF).toUInt64.toNat
        while lim < IM && (lim.toUInt64.toFloat / IMF) < cum do
          lim := lim + 1
        while lim > 0 && ((lim - 1).toUInt64.toFloat / IMF) >= cum do
          lim := lim - 1
        return min IM lim
    let ch := chars.get! idx
    for _ in [prev:endIdx] do
      lut := lut.push ch
    if endIdx > prev then prev := endIdx
  return lut

private def writeRepeat (out : IO.FS.Stream) (total : Nat) : IO Unit := do
  let alu := aluBytes
  let k := alu.size
  let ext := alu ++ alu.extract 0 60
  -- Pre-build full 287-line period (17507 bytes) for bulk copySlice emission.
  let mut period := ByteArray.emptyWithCapacity (k * 61)
  let mut pos := 0
  for _ in [0:k] do
    period := ext.copySlice pos period period.size 60 false
    period := period.push 10
    pos := (pos + 60) % k
  let mut buf := ByteArray.emptyWithCapacity 131072
  buf := buf ++ ">ONE Homo sapiens alu\n".toUTF8
  let periodChars := k * 60
  let mut rem := total
  while rem >= periodChars do
    buf := period.copySlice 0 buf buf.size period.size false
    rem := rem - periodChars
    if buf.size >= 98304 then
      out.write buf
      buf := ByteArray.emptyWithCapacity 131072
  pos := 0
  while rem >= 60 do
    buf := ext.copySlice pos buf buf.size 60 false
    buf := buf.push 10
    pos := pos + 60
    if pos >= k then pos := pos - k
    rem := rem - 60
    if buf.size >= 98304 then
      out.write buf
      buf := ByteArray.emptyWithCapacity 131072
  if rem > 0 then
    buf := ext.copySlice pos buf buf.size rem false
    buf := buf.push 10
  if buf.size > 0 then
    out.write buf

private partial def fillLines (lut : ByteArray) (hlut : lut.size = IM) (buf : ByteArray)
    (rem : Nat) (s : UInt32) : ByteArray × UInt32 × Nat :=
  if rem < 60 || buf.size >= 130900 then
    (buf, s, rem)
  else
    let rec fill60 (k : UInt32) (b : ByteArray) (s : UInt32) : ByteArray × UInt32 :=
      if k == 0 then (b.push 10, s)
      else
        let s1 := (s * 3877 + 29573) % IM32
        let s2 := (s1 * 3877 + 29573) % IM32
        let s3 := (s2 * 3877 + 29573) % IM32
        let s4 := (s3 * 3877 + 29573) % IM32
        let b1 := b.push (lut.get! s1.toNat)
        let b2 := b1.push (lut.get! s2.toNat)
        let b3 := b2.push (lut.get! s3.toNat)
        let b4 := b3.push (lut.get! s4.toNat)
        fill60 (k - 1) b4 s4
    let (buf1, s1) := fill60 15 buf s
    fillLines lut hlut buf1 (rem - 60) s1

private def writeRandom (out : IO.FS.Stream) (header : String) (lut : ByteArray)
    (total : Nat) (seed0 : UInt32) : IO UInt32 := do
  let mut buf := ByteArray.emptyWithCapacity 131072
  buf := buf ++ header.toUTF8
  let mut s := seed0
  let mut rem := total
  if hlut : lut.size = IM then
    while rem >= 60 do
      let (b1, s1, r1) := fillLines lut hlut buf rem s
      buf := b1; s := s1; rem := r1
      if buf.size >= 130900 then
        out.write buf
        buf := ByteArray.emptyWithCapacity 131072
  if rem > 0 then
    for _ in [0:rem] do
      s := (s * 3877 + 29573) % IM32
      buf := buf.push (lut.get! s.toNat)
    buf := buf.push 10
  if buf.size > 0 then
    out.write buf
  return s

def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 1000
  let out ← IO.getStdout
  writeRepeat out (2 * n)
  let iubLut := buildLut "acgtBDHKMNRSVWY".toUTF8 (#[0.27, 0.12, 0.12, 0.27] ++ Array.replicate 11 0.02)
  let hsLut := buildLut "acgt".toUTF8 #[0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008]
  let s1 ← writeRandom out ">TWO IUB ambiguity codes\n" iubLut (3 * n) 42
  let _ ← writeRandom out ">THREE Homo sapiens frequency\n" hsLut (5 * n) s1
