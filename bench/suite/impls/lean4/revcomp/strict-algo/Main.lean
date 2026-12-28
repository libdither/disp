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

def compTable : ByteArray := Id.run do
  let mut t := ByteArray.emptyWithCapacity 256
  for i in [0:256] do
    t := t.push i.toUInt8
  let pairs : Array (UInt8 × UInt8) := #[
    (65, 84), (97, 84),   -- A/a -> T
    (66, 86), (98, 86),   -- B/b -> V
    (67, 71), (99, 71),   -- C/c -> G
    (68, 72), (100, 72),  -- D/d -> H
    (71, 67), (103, 67),  -- G/g -> C
    (72, 68), (104, 68),  -- H/h -> D
    (75, 77), (107, 77),  -- K/k -> M
    (77, 75), (109, 75),  -- M/m -> K
    (78, 78), (110, 78),  -- N/n -> N
    (82, 89), (114, 89),  -- R/r -> Y
    (83, 83), (115, 83),  -- S/s -> S
    (84, 65), (116, 65),  -- T/t -> A
    (85, 65), (117, 65),  -- U/u -> A
    (86, 66), (118, 66),  -- V/v -> B
    (87, 87), (119, 87),  -- W/w -> W
    (89, 82), (121, 82)   -- Y/y -> R
  ]
  for (k, v) in pairs do
    t := t.set! k.toNat v
  return t

def flushSeq (out : IO.FS.Stream) (buf0 : ByteArray) (seq : ByteArray) : IO ByteArray := do
  if seq.size == 0 then
    return buf0
  let mut buf := buf0
  let mut idx : Nat := seq.size
  let mut col : Nat := 0
  while idx > 0 do
    idx := idx - 1
    buf := buf.push (seq.get! idx)
    col := col + 1
    if col == 60 then
      buf := buf.push 10
      col := 0
      if buf.size >= 65536 then
        out.write buf
        buf := ByteArray.emptyWithCapacity 65536
  if col > 0 then
    buf := buf.push 10
  if buf.size >= 65536 then
    out.write buf
    buf := ByteArray.emptyWithCapacity 65536
  return buf

def main (_ : List String) : IO Unit := do
  let input ← readAllStdin
  let out ← IO.getStdout
  let tbl := compTable
  let n := input.size
  let mut buf := ByteArray.emptyWithCapacity 65536
  let mut seq := ByteArray.emptyWithCapacity 65536
  let mut pos : Nat := 0
  while pos < n do
    if input.get! pos == 62 then -- '>'
      buf ← flushSeq out buf seq
      seq := ByteArray.emptyWithCapacity 65536
      let start := pos
      while pos < n && input.get! pos != 10 do
        pos := pos + 1
      if pos < n then
        pos := pos + 1
      buf := input.copySlice start buf buf.size (pos - start) false
      if buf.size >= 65536 then
        out.write buf
        buf := ByteArray.emptyWithCapacity 65536
    else
      while pos < n do
        let b := input.get! pos
        pos := pos + 1
        if b == 10 then
          break
        if b != 13 then
          seq := seq.push (tbl.get! b.toNat)
  buf ← flushSeq out buf seq
  if buf.size > 0 then
    out.write buf
