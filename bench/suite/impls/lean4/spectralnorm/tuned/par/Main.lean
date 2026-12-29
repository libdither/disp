def formatFixed9 (x : Float) : String :=
  let bits : UInt64 := x.toBits
  let neg : Bool := (bits >>> 63) != 0
  let expBits : Nat := ((bits >>> 52) &&& 0x7FF).toNat
  let fracBits : Nat := (bits &&& 0xFFFFFFFFFFFFF).toNat
  let pfx := if neg then "-" else ""
  if expBits == 0 && fracBits == 0 then pfx ++ "0.000000000"
  else
    let (mant, e2) : Nat × Int :=
      if expBits == 0 then (fracBits, -1074)
      else ((1 <<< 52) + fracBits, (expBits : Int) - 1075)
    let scale : Nat := 1000000000
    let scaled : Nat :=
      if e2 >= 0 then mant * scale * (1 <<< e2.toNat)
      else
        let shift : Nat := (-e2).toNat
        let num : Nat := mant * scale
        let den : Nat := 1 <<< shift
        let q : Nat := num / den
        let r : Nat := num % den
        let half : Nat := 1 <<< (shift - 1)
        if r > half then q + 1 else if r < half then q else if q % 2 == 1 then q + 1 else q
    let fracStr := toString (scaled % scale)
    let pad := String.ofList (List.replicate (9 - fracStr.length) '0')
    s!"{pfx}{scaled / scale}.{pad}{fracStr}"

private partial def rowSum (v : FloatArray) (j : Nat) (d step : UInt64) (acc : Float) : Float :=
  if h4 : j + 3 < v.size then
    let d0 := d; let d1 := d0 + step; let d2 := d1 + step + 1; let d3 := d2 + step + 2
    let s0 := acc + (v[j]'(by omega)) / d0.toFloat
    let s1 := s0 + (v[j + 1]'(by omega)) / d1.toFloat
    let s2 := s1 + (v[j + 2]'(by omega)) / d2.toFloat
    let s3 := s2 + (v[j + 3]'h4) / d3.toFloat
    rowSum v (j + 4) (d3 + step + 3) (step + 4) s3
  else if h : j < v.size then
    rowSum v (j + 1) (d + step) (step + 1) (acc + (v[j]'h) / d.toFloat)
  else
    acc

private def mulChunk (trans : Bool) (v : FloatArray) (i0 i1 : Nat) : FloatArray := Id.run do
  let mut out := FloatArray.emptyWithCapacity (i1 - i0)
  for i in [i0:i1] do
    let iu := i.toUInt64
    let d0 : UInt64 := if trans then (iu * (iu + 1)) / 2 + 1 else (iu * (iu + 1)) / 2 + iu + 1
    let step0 : UInt64 := if trans then iu + 2 else iu + 1
    out := out.push (rowSum v 0 d0 step0 0.0)
  return out

private def mulPar (trans : Bool) (v : FloatArray) : FloatArray :=
  let n := v.size
  if n < 128 then
    mulChunk trans v 0 n
  else Id.run do
    let nTasks := min 8 (n / 32)
    let mut tasks : Array (Task FloatArray) := Array.mkEmpty nTasks
    for t in [0:nTasks] do
      let i0 := (n * t) / nTasks
      let i1 := (n * (t + 1)) / nTasks
      tasks := tasks.push (Task.spawn fun _ => mulChunk trans v i0 i1)
    let mut out := FloatArray.emptyWithCapacity n
    for tk in tasks do
      let chunk := tk.get
      for k in [0:chunk.size] do
        out := out.push (chunk.get! k)
    return out

def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 100
  let mut u := FloatArray.mk (Array.replicate n 1.0)
  let mut v := FloatArray.mk (Array.replicate n 0.0)
  for _ in [0:10] do
    v := mulPar true (mulPar false u)
    u := mulPar true (mulPar false v)
  let mut vBv : Float := 0.0
  let mut vv : Float := 0.0
  for i in [0:n] do
    let ui := u.get! i
    let vi := v.get! i
    vBv := vBv + ui * vi
    vv := vv + vi * vi
  IO.println (formatFixed9 (Float.sqrt (vBv / vv)))
