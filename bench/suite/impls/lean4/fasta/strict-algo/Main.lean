def aluBytes : ByteArray :=
  ("GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA").toUTF8

def makeCumTable (entries : Array (UInt8 × Float)) : ByteArray × FloatArray := Id.run do
  let mut chars := ByteArray.emptyWithCapacity entries.size
  let mut probs := FloatArray.emptyWithCapacity entries.size
  let mut acc : Float := 0.0
  for (ch, p) in entries do
    acc := acc + p
    chars := chars.push ch
    probs := probs.push acc
  return (chars, probs)

def iubTable : ByteArray × FloatArray :=
  makeCumTable #[
    (97, 0.27), (99, 0.12), (103, 0.12), (116, 0.27),
    (66, 0.02), (68, 0.02), (72, 0.02), (75, 0.02),
    (77, 0.02), (78, 0.02), (82, 0.02), (83, 0.02),
    (86, 0.02), (87, 0.02), (89, 0.02)
  ]

def homoSapiensTable : ByteArray × FloatArray :=
  makeCumTable #[
    (97, 0.3029549426680),
    (99, 0.1979883004921),
    (103, 0.1975473066391),
    (116, 0.3015094502008)
  ]

@[inline] def flushBuf (out : IO.FS.Stream) (buf : ByteArray) : IO ByteArray := do
  if buf.size >= 65536 then
    out.write buf
    return ByteArray.emptyWithCapacity 65536
  else
    return buf

def writeRepeat (out : IO.FS.Stream) (buf0 : ByteArray) (header : String) (total : Nat) : IO ByteArray := do
  let mut buf := buf0 ++ header.toUTF8
  let alu := aluBytes
  let aluLen := alu.size
  let mut pos : Nat := 0
  let mut rem : Nat := total
  while rem > 0 do
    let lineLen := if rem < 60 then rem else 60
    for _ in [0:lineLen] do
      buf := buf.push (alu.get! pos)
      pos := pos + 1
      if pos == aluLen then
        pos := 0
    buf := buf.push 10
    rem := rem - lineLen
    buf ← flushBuf out buf
  return buf

def writeRandom (out : IO.FS.Stream) (buf0 : ByteArray) (seed0 : UInt32) (header : String)
    (total : Nat) (chars : ByteArray) (probs : FloatArray) : IO (ByteArray × UInt32) := do
  let mut buf := buf0 ++ header.toUTF8
  let mut seed := seed0
  let nTbl := chars.size
  let lastCh := chars.get! (nTbl - 1)
  let mut rem : Nat := total
  while rem > 0 do
    let lineLen := if rem < 60 then rem else 60
    for _ in [0:lineLen] do
      seed := (seed * 3877 + 29573) % 139968
      let r : Float := seed.toFloat / 139968.0
      let mut chosen := lastCh
      for j in [0:nTbl] do
        if r < probs.get! j then
          chosen := chars.get! j
          break
      buf := buf.push chosen
    buf := buf.push 10
    rem := rem - lineLen
    buf ← flushBuf out buf
  return (buf, seed)

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 1000
  let out ← IO.getStdout
  let mut buf := ByteArray.emptyWithCapacity 65536
  let mut seed : UInt32 := 42
  buf ← writeRepeat out buf ">ONE Homo sapiens alu\n" (2 * n)
  let (iubC, iubP) := iubTable
  (buf, seed) ← writeRandom out buf seed ">TWO IUB ambiguity codes\n" (3 * n) iubC iubP
  let (hsC, hsP) := homoSapiensTable
  (buf, _) ← writeRandom out buf seed ">THREE Homo sapiens frequency\n" (5 * n) hsC hsP
  if buf.size > 0 then
    out.write buf
