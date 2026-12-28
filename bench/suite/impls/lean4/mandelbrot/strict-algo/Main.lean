private def fFour : Float := 4.0
private def fZero : Float := 0.0
private def fOne : Float := 1.0
private def fOneHalf : Float := 1.5
private def fTwo : Float := 2.0

def iteratePixel (cr ci : Float) : Nat → Float → Float → Float → Float → Bool
  | 0, _, _, tr, ti => tr + ti <= fFour
  | k + 1, zr, zi, tr, ti =>
    if tr + ti > fFour then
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
  let invN : Float := fTwo / n.toUInt64.toFloat
  for y in [0:n] do
    let ci : Float := y.toUInt64.toFloat * invN - fOne
    let mut byteAcc : UInt8 := 0
    let mut bitCount : Nat := 0
    for x in [0:n] do
      let cr : Float := x.toUInt64.toFloat * invN - fOneHalf
      let inside := iteratePixel cr ci 50 fZero fZero fZero fZero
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
