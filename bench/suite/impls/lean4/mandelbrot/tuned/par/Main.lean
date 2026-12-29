@[inline] private partial def iterLoop (cr ci : Float) (k : UInt32) (zr zi tr ti : Float) : UInt8 :=
  if tr + ti > 4.0 then 0
  else if k == 0 then 1
  else
    let zi1 := (zr + zr) * zi + ci
    let zr1 := tr - ti + cr
    let tr1 := zr1 * zr1
    let ti1 := zi1 * zi1
    if k == 1 then
      if tr1 + ti1 <= 4.0 then 1 else 0
    else if tr1 + ti1 > 4.0 then 0
    else
      let zi2 := (zr1 + zr1) * zi1 + ci
      let zr2 := tr1 - ti1 + cr
      iterLoop cr ci (k - 2) zr2 zi2 (zr2 * zr2) (zi2 * zi2)

@[inline] private def evalPx (cr ci : Float) : UInt8 :=
  let cm := cr - 0.25
  let ci2 := ci * ci
  let q := cm * cm + ci2
  if q * (q + cm) < 0.25 * ci2 then 1
  else
    let cp := cr + 1.0
    if cp * cp + ci2 < 0.0625 then 1
    else iterLoop cr ci 49 cr ci (cr * cr) ci2

private def renderBand (crArr : FloatArray) (n rowBytes y0 y1 : Nat) (invN : Float) : ByteArray := Id.run do
  let mut out := ByteArray.emptyWithCapacity ((y1 - y0) * rowBytes)
  let fullBytes := n / 8
  let remBits := n % 8
  for y in [y0:y1] do
    let ci := y.toUInt64.toFloat * invN - 1.0
    for bx in [0:fullBytes] do
      let x0 := bx * 8
      let byte : UInt8 :=
        if h : x0 + 7 < crArr.size then
          let b0 := evalPx (crArr[x0]'(by omega)) ci
          let b1 := evalPx (crArr[x0 + 1]'(by omega)) ci
          let b2 := evalPx (crArr[x0 + 2]'(by omega)) ci
          let b3 := evalPx (crArr[x0 + 3]'(by omega)) ci
          let b4 := evalPx (crArr[x0 + 4]'(by omega)) ci
          let b5 := evalPx (crArr[x0 + 5]'(by omega)) ci
          let b6 := evalPx (crArr[x0 + 6]'(by omega)) ci
          let b7 := evalPx (crArr[x0 + 7]'h) ci
          (b0 <<< 7) ||| (b1 <<< 6) ||| (b2 <<< 5) ||| (b3 <<< 4) |||
          (b4 <<< 3) ||| (b5 <<< 2) ||| (b6 <<< 1) ||| b7
        else 0
      out := out.push byte
    if remBits > 0 then
      let mut byte : UInt8 := 0
      for k in [0:remBits] do
        byte := (byte <<< 1) ||| evalPx (crArr.get! (fullBytes * 8 + k)) ci
      out := out.push (byte <<< (8 - remBits).toUInt8)
  return out

def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 200
  let rowBytes := (n + 7) / 8
  let padded := max 8 (rowBytes * 8)
  let invN := 2.0 / n.toUInt64.toFloat
  let mut crArr := FloatArray.emptyWithCapacity padded
  for x in [0:padded] do
    crArr := crArr.push (x.toUInt64.toFloat * invN - 1.5)
  let out ← IO.getStdout
  out.write s!"P4\n{n} {n}\n".toUTF8
  if n >= 64 then
    let nTasks := min 8 (n / 16)
    let mut tasks : Array (Task ByteArray) := Array.mkEmpty nTasks
    for t in [0:nTasks] do
      let y0 := (n * t) / nTasks
      let y1 := (n * (t + 1)) / nTasks
      tasks := tasks.push (Task.spawn fun _ => renderBand crArr n rowBytes y0 y1 invN)
    for tk in tasks do
      out.write tk.get
  else
    out.write (renderBand crArr n rowBytes 0 n invN)
