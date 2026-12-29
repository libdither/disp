def inside (cr ci : Float) : Bool := Id.run do
  let mut zr := 0.0; let mut zi := 0.0; let mut tr := 0.0; let mut ti := 0.0
  for _ in [0:50] do
    zi := (zr + zr) * zi + ci
    zr := tr - ti + cr
    tr := zr * zr; ti := zi * zi
    if tr + ti > 4.0 then return false
  return true

def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 200
  let inv := 2.0 / n.toUInt64.toFloat
  let hdr := s!"P4\n{n} {n}\n".toUTF8
  let mut out := ByteArray.emptyWithCapacity (hdr.size + n * ((n + 7) / 8)) ++ hdr
  for y in [0:n] do
    let ci := y.toUInt64.toFloat * inv - 1.0
    let mut b : UInt8 := 0; let mut k := 0
    for x in [0:n] do
      b := (b <<< 1) ||| if inside (x.toUInt64.toFloat * inv - 1.5) ci then 1 else 0
      k := k + 1
      if k == 8 then out := out.push b; b := 0; k := 0
    if k > 0 then out := out.push (b <<< (8 - k).toUInt8)
  (← IO.getStdout).write out
