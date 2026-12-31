def compTable : ByteArray := Id.run do
  let mut t := ByteArray.mk (Array.ofFn fun i : Fin 256 => i.val.toUInt8)
  let src := "ABCDGHKMNRSTUVWY".toUTF8
  let dst := "TVGHCDMKNYSAABWR".toUTF8
  for i in [0:src.size] do
    let s := (src.get! i).toNat; let d := dst.get! i
    t := (t.set! s d).set! (s + 32) d
  return t

def emitRev (out : IO.FS.Stream) (tbl inp : ByteArray) (lo hi : Nat) : IO Unit := do
  let mut buf := ByteArray.emptyWithCapacity 65536
  let mut i := hi; let mut col := 0
  while i > lo do
    i := i - 1
    let b := inp.get! i
    if b != 10 && b != 13 then
      buf := buf.push (tbl.get! b.toNat)
      col := col + 1
      if col == 60 then
        buf := buf.push 10; col := 0
        if buf.size >= 65536 then out.write buf; buf := ByteArray.emptyWithCapacity 65536
  if col > 0 then buf := buf.push 10
  if buf.size > 0 then out.write buf

def main (_ : List String) : IO Unit := do
  let stdin ← IO.getStdin; let out ← IO.getStdout
  let mut chunks : Array ByteArray := #[]; let mut tot := 0
  repeat
    let c ← stdin.read 65536
    if c.size == 0 then break
    tot := tot + c.size; chunks := chunks.push c
  let mut inp := ByteArray.emptyWithCapacity tot
  for c in chunks do inp := c.copySlice 0 inp inp.size c.size false
  let tbl := compTable; let n := inp.size; let mut pos := 0
  while pos < n do
    if inp.get! pos == 62 then
      let s := pos
      while pos < n && inp.get! pos != 10 do pos := pos + 1
      if pos < n then pos := pos + 1
      out.write (inp.extract s pos)
    let lo := pos
    while pos < n && inp.get! pos != 62 do pos := pos + 1
    emitRev out tbl inp lo pos
