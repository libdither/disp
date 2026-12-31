private def readAllStdin : IO ByteArray := do
  let stdin ← IO.getStdin
  let mut chunks : Array ByteArray := #[]
  let mut total : Nat := 0
  repeat
    let chunk ← stdin.read 65536
    if chunk.size == 0 then break
    total := total + chunk.size
    chunks := chunks.push chunk
  if chunks.size == 0 then return ByteArray.empty
  if chunks.size == 1 then return chunks[0]!
  let mut out := ByteArray.emptyWithCapacity total
  for c in chunks do
    out := c.copySlice 0 out out.size c.size false
  return out

private def compTable : ByteArray := Id.run do
  let mut t := ByteArray.mk (Array.ofFn fun i : Fin 256 => i.val.toUInt8)
  let src := "ABCDGHKMNRSTUVWY".toUTF8
  let dst := "TVGHCDMKNYSAABWR".toUTF8
  for i in [0:src.size] do
    let s := (src.get! i).toNat
    let d := dst.get! i
    t := (t.set! s d).set! (s + 32) d
  return t

private partial def revBody (tbl inp : ByteArray) (lo hi : Nat) : ByteArray := Id.run do
  if hi <= lo then return ByteArray.empty
  let span := hi - lo
  let mut out := ByteArray.emptyWithCapacity (span + span / 60 + 2)
  let mut i : Nat := hi
  let mut col : UInt32 := 0
  while i > lo do
    i := i - 1
    let b := inp.get! i
    if b != 10 && b != 13 then
      out := out.push (tbl.get! b.toNat)
      col := col + 1
      if col == 60 then
        out := out.push 10
        col := 0
  if col > 0 then
    out := out.push 10
  return out

def main (_ : List String) : IO Unit := do
  let inp ← readAllStdin
  let out ← IO.getStdout
  let tbl := compTable
  let n := inp.size
  let mut sections : Array (Nat × Nat × Nat × Nat) := #[]
  let mut pos := 0
  while pos < n do
    let h0 := pos
    if inp.get! pos == 62 then
      while pos < n && inp.get! pos != 10 do pos := pos + 1
      if pos < n then pos := pos + 1
    let h1 := pos
    let b0 := pos
    while pos < n && inp.get! pos != 62 do pos := pos + 1
    sections := sections.push (h0, h1, b0, pos)
  if sections.size > 1 && n >= 16384 then
    let mut tasks : Array (Nat × Nat × Task ByteArray) := Array.mkEmpty sections.size
    for (h0, h1, b0, b1) in sections do
      tasks := tasks.push (h0, h1, Task.spawn fun _ => revBody tbl inp b0 b1)
    for (h0, h1, tk) in tasks do
      if h1 > h0 then out.write (inp.extract h0 h1)
      let body := tk.get
      if body.size > 0 then out.write body
  else
    for (h0, h1, b0, b1) in sections do
      if h1 > h0 then out.write (inp.extract h0 h1)
      let body := revBody tbl inp b0 b1
      if body.size > 0 then out.write body
