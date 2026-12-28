def iteratePixel (cr ci : Float) : Nat → Float → Float → Float → Float → Bool
  | 0, _, _, tr, ti => tr + ti <= 4.0
  | k + 1, zr, zi, tr, ti =>
    if tr + ti > 4.0 then
      false
    else
      let zi' := (zr + zr) * zi + ci
      let zr' := tr - ti + cr
      iteratePixel cr ci k zr' zi' (zr' * zr') (zi' * zi')

def renderMandelbrot (n : Nat) : ByteArray := Id.run do
  let header := s!"P4\n{n} {n}\n".toUTF8
  let rowBytes := (n + 7) / 8
  let mut out := ByteArray.emptyWithCapacity (header.size + n * rowBytes)
  out := out ++ header
  let invN : Float := 2.0 / Float.ofNat n
  for y in [0:n] do
    let ci : Float := Float.ofNat y * invN - 1.0
    let mut byteAcc : UInt8 := 0
    let mut bitCount : Nat := 0
    for x in [0:n] do
      let cr : Float := Float.ofNat x * invN - 1.5
      let inside := iteratePixel cr ci 50 0.0 0.0 0.0 0.0
      byteAcc := (byteAcc <<< 1) ||| (if inside then 1 else 0)
      bitCount := bitCount + 1
      if bitCount == 8 then
        out := out.push byteAcc
        byteAcc := 0
        bitCount := 0
    if bitCount > 0 then
      out := out.push (byteAcc <<< (8 - bitCount).toUInt8)
  return out

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 200
  let out ← IO.getStdout
  out.write (renderMandelbrot n)
