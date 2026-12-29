def alu : ByteArray :=
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA".toUTF8

def emitRepeat (out : IO.FS.Stream) (n : Nat) : IO Unit := do
  let ext := alu ++ alu.extract 0 60
  let mut buf := ">ONE Homo sapiens alu\n".toUTF8
  let mut pos := 0; let mut rem := n
  while rem > 0 do
    let m := min rem 60
    buf := ext.copySlice pos buf buf.size m false |>.push 10
    pos := (pos + m) % alu.size; rem := rem - m
    if buf.size >= 65536 then out.write buf; buf := ByteArray.emptyWithCapacity 65536
  if buf.size > 0 then out.write buf

def emitRand (out : IO.FS.Stream) (hdr chars : String) (ps : Array Float) (n : Nat) (s0 : UInt32) : IO UInt32 := do
  let cs := chars.toUTF8
  let mut cum := FloatArray.emptyWithCapacity ps.size
  let mut acc := 0.0
  for p in ps do acc := acc + p; cum := cum.push acc
  let mut buf := hdr.toUTF8
  let mut s := s0; let mut rem := n
  while rem > 0 do
    let m := min rem 60
    for _ in [0:m] do
      s := (s * 3877 + 29573) % 139968
      let r := s.toFloat / 139968.0
      let mut j := 0
      while j + 1 < cs.size && r >= cum.get! j do j := j + 1
      buf := buf.push (cs.get! j)
    buf := buf.push 10; rem := rem - m
    if buf.size >= 65536 then out.write buf; buf := ByteArray.emptyWithCapacity 65536
  if buf.size > 0 then out.write buf
  return s

def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 1000
  let out ← IO.getStdout
  emitRepeat out (2 * n)
  let s ← emitRand out ">TWO IUB ambiguity codes\n" "acgtBDHKMNRSVWY"
    (#[0.27, 0.12, 0.12, 0.27] ++ Array.replicate 11 0.02) (3 * n) 42
  let _ ← emitRand out ">THREE Homo sapiens frequency\n" "acgt"
    #[0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008] (5 * n) s
