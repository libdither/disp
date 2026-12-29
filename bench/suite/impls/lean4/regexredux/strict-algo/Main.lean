def readAllStdin : IO ByteArray := do
  let stdin ← IO.getStdin
  let mut chunks : Array ByteArray := #[]
  let mut total : Nat := 0
  repeat
    let chunk ← stdin.read 65536
    if chunk.size == 0 then
      break
    total := total + chunk.size
    chunks := chunks.push chunk
  if chunks.size == 0 then
    return ByteArray.empty
  if chunks.size == 1 then
    return chunks[0]!
  let mut out := ByteArray.emptyWithCapacity total
  for c in chunks do
    out := c.copySlice 0 out out.size c.size false
  return out

def stripHeadersAndNewlines (raw : ByteArray) : ByteArray := Id.run do
  let n := raw.size
  let mut out := ByteArray.emptyWithCapacity n
  let mut i : Nat := 0
  while i < n do
    let b := raw.get! i
    if b == 62 then -- '>'
      let mut j := i + 1
      while j < n && raw.get! j != 10 do
        j := j + 1
      if j < n then
        i := j + 1
      else
        out := out.push b
        i := i + 1
    else if b == 10 then
      i := i + 1
    else
      out := out.push b
      i := i + 1
  return out

def baseLut : ByteArray := Id.run do
  let mut t := ByteArray.emptyWithCapacity 256
  for _ in [0:256] do
    t := t.push 4
  t := t.set! 65 0; t := t.set! 97 0   -- A/a
  t := t.set! 67 1; t := t.set! 99 1   -- C/c
  t := t.set! 71 2; t := t.set! 103 2  -- G/g
  t := t.set! 84 3; t := t.set! 116 3  -- T/t
  return t

def countVariants (seq : ByteArray) : Array Nat := Id.run do
  let lut := baseLut
  -- FWD = agggtaaa (0,2,2,2,3,0,0,0) in 3-bit lanes
  let fwd : UInt32 :=
    ((0 : UInt32) <<< 21) ||| ((2 : UInt32) <<< 18) ||| ((2 : UInt32) <<< 15)
    ||| ((2 : UInt32) <<< 12) ||| ((3 : UInt32) <<< 9)
  -- REV = tttaccct (3,3,3,0,1,1,1,3) in 3-bit lanes
  let rev : UInt32 :=
    ((3 : UInt32) <<< 21) ||| ((3 : UInt32) <<< 18) ||| ((3 : UInt32) <<< 15)
    ||| ((1 : UInt32) <<< 9) ||| ((1 : UInt32) <<< 6) ||| ((1 : UInt32) <<< 3) ||| (3 : UInt32)
  let laneMask : UInt32 := 0x249249
  let mut counts : Array Nat := Array.replicate 9 0
  let mut lastEnd : Array Nat := Array.replicate 9 0
  let mut w : UInt32 := 0
  let mut valid : Nat := 0
  let n := seq.size
  for i in [0:n] do
    let code := lut.get! (seq.get! i).toNat
    if code < 4 then
      w := ((w <<< 3) ||| code.toUInt32) &&& 0xFFFFFF
      valid := valid + 1
      if valid >= 8 then
        let startPos := i - 7
        let endPos := i + 1
        let dF := w ^^^ fwd
        let nzF := (dF ||| (dF >>> 1)) &&& laneMask
        if (nzF &&& (nzF - 1)) == 0 then
          let pat : Nat :=
            if nzF == 0 then 0
            else if nzF == 0x200000 then 1
            else if nzF == 0x040000 then 2
            else if nzF == 0x008000 then 3
            else if nzF == 0x001000 then 4
            else if nzF == 0x000200 then 5
            else if nzF == 0x000040 then 6
            else if nzF == 0x000008 then 7
            else 8
          if startPos >= lastEnd[pat]! then
            counts := counts.set! pat (counts[pat]! + 1)
            lastEnd := lastEnd.set! pat endPos
        else
          let dR := w ^^^ rev
          let nzR := (dR ||| (dR >>> 1)) &&& laneMask
          if (nzR &&& (nzR - 1)) == 0 then
            let pat : Nat :=
              if nzR == 0 then 0
              else if nzR == 0x200000 then 8
              else if nzR == 0x040000 then 7
              else if nzR == 0x008000 then 6
              else if nzR == 0x001000 then 5
              else if nzR == 0x000200 then 4
              else if nzR == 0x000040 then 3
              else if nzR == 0x000008 then 2
              else 1
            if startPos >= lastEnd[pat]! then
              counts := counts.set! pat (counts[pat]! + 1)
              lastEnd := lastEnd.set! pat endPos
    else
      valid := 0
  return counts

-- Pass 1: tHa[Nt] -> <4>
def subPass1 (src : ByteArray) : ByteArray := Id.run do
  let n := src.size
  let mut dst := ByteArray.emptyWithCapacity n
  let mut i : Nat := 0
  while i < n do
    let b0 := src.get! i
    if b0 == 116 && i + 3 < n
        && src.get! (i + 1) == 72
        && src.get! (i + 2) == 97
        && (src.get! (i + 3) == 78 || src.get! (i + 3) == 116) then
      dst := dst.push 60; dst := dst.push 52; dst := dst.push 62
      i := i + 4
    else
      dst := dst.push b0
      i := i + 1
  return dst

-- Pass 2: aND|caN|Ha[DS]|WaS -> <3>
def subPass2 (src : ByteArray) : ByteArray := Id.run do
  let n := src.size
  let mut dst := ByteArray.emptyWithCapacity n
  let mut i : Nat := 0
  while i < n do
    let b0 := src.get! i
    let matched : Bool :=
      if i + 2 < n then
        let b1 := src.get! (i + 1)
        let b2 := src.get! (i + 2)
        (b0 == 97 && b1 == 78 && b2 == 68)
        || (b0 == 99 && b1 == 97 && b2 == 78)
        || (b0 == 72 && b1 == 97 && (b2 == 68 || b2 == 83))
        || (b0 == 87 && b1 == 97 && b2 == 83)
      else false
    if matched then
      dst := dst.push 60; dst := dst.push 51; dst := dst.push 62
      i := i + 3
    else
      dst := dst.push b0
      i := i + 1
  return dst

-- Pass 3: a[NSt]|BY -> <2>
def subPass3 (src : ByteArray) : ByteArray := Id.run do
  let n := src.size
  let mut dst := ByteArray.emptyWithCapacity (n + n / 4)
  let mut i : Nat := 0
  while i < n do
    let b0 := src.get! i
    let matched : Bool :=
      if i + 1 < n then
        let b1 := src.get! (i + 1)
        (b0 == 97 && (b1 == 78 || b1 == 83 || b1 == 116))
        || (b0 == 66 && b1 == 89)
      else false
    if matched then
      dst := dst.push 60; dst := dst.push 50; dst := dst.push 62
      i := i + 2
    else
      dst := dst.push b0
      i := i + 1
  return dst

-- Pass 4: <[^>]*> -> |
def subPass4 (src : ByteArray) : ByteArray := Id.run do
  let n := src.size
  let mut dst := ByteArray.emptyWithCapacity n
  let mut i : Nat := 0
  while i < n do
    let b0 := src.get! i
    if b0 == 60 then -- '<'
      let mut j := i + 1
      while j < n && src.get! j != 62 do
        j := j + 1
      if j < n then
        dst := dst.push 124 -- '|'
        i := j + 1
      else
        dst := src.copySlice i dst dst.size (n - i) false
        break
    else
      dst := dst.push b0
      i := i + 1
  return dst

-- Pass 5: \|[^|][^|]*\| -> -
def subPass5 (src : ByteArray) : ByteArray := Id.run do
  let n := src.size
  let mut dst := ByteArray.emptyWithCapacity n
  let mut i : Nat := 0
  while i < n do
    let b0 := src.get! i
    if b0 == 124 && i + 1 < n && src.get! (i + 1) != 124 then
      let mut j := i + 2
      while j < n && src.get! j != 124 do
        j := j + 1
      if j < n then
        dst := dst.push 45 -- '-'
        i := j + 1
      else
        dst := src.copySlice i dst dst.size (n - i) false
        break
    else
      dst := dst.push b0
      i := i + 1
  return dst

def main (_ : List String) : IO Unit := do
  let raw ← readAllStdin
  let ilen := raw.size
  let seq := stripHeadersAndNewlines raw
  let clen := seq.size
  let counts := countVariants seq
  let s1 := subPass1 seq
  let s2 := subPass2 s1
  let s3 := subPass3 s2
  let s4 := subPass4 s3
  let s5 := subPass5 s4
  let flen := s5.size
  let names : Array String := #[
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct"
  ]
  let mut outStr := ""
  for i in [0:9] do
    outStr := outStr ++ s!"{names[i]!} {counts[i]!}\n"
  outStr := outStr ++ s!"\n{ilen}\n{clen}\n{flen}\n"
  let out ← IO.getStdout
  out.putStr outStr
