def formatFixed9 (x : Float) : String :=
  let bits : UInt64 := x.toBits
  let neg : Bool := (bits >>> 63) != 0
  let expBits : Nat := ((bits >>> 52) &&& 0x7FF).toNat
  let fracBits : Nat := (bits &&& 0xFFFFFFFFFFFFF).toNat
  let pfx := if neg then "-" else ""
  if expBits == 0 && fracBits == 0 then
    pfx ++ "0.000000000"
  else
    let (mant, e2) : Nat × Int :=
      if expBits == 0 then (fracBits, -1074)
      else ((1 <<< 52) + fracBits, (expBits : Int) - 1075)
    let scale : Nat := 1000000000
    let scaled : Nat :=
      if e2 >= 0 then
        mant * scale * (1 <<< e2.toNat)
      else
        let shift : Nat := (-e2).toNat
        let num : Nat := mant * scale
        let den : Nat := 1 <<< shift
        let q : Nat := num / den
        let r : Nat := num % den
        let half : Nat := 1 <<< (shift - 1)
        if r > half then q + 1
        else if r < half then q
        else if q % 2 == 1 then q + 1
        else q
    let intPart := scaled / scale
    let fracPart := scaled % scale
    let fracStr := toString fracPart
    let pad := String.ofList (List.replicate (9 - fracStr.length) '0')
    s!"{pfx}{intPart}.{pad}{fracStr}"

@[inline] def evalA (i j : Nat) : Float :=
  let s := i + j
  1.0 / Float.ofNat ((s * (s + 1)) / 2 + i + 1)

def mulAv (n : Nat) (v : FloatArray) (out0 : FloatArray) : FloatArray := Id.run do
  let mut out := out0
  for i in [0:n] do
    let mut sum : Float := 0.0
    for j in [0:n] do
      sum := sum + evalA i j * v.get! j
    out := out.set! i sum
  return out

def mulAtv (n : Nat) (v : FloatArray) (out0 : FloatArray) : FloatArray := Id.run do
  let mut out := out0
  for i in [0:n] do
    let mut sum : Float := 0.0
    for j in [0:n] do
      sum := sum + evalA j i * v.get! j
    out := out.set! i sum
  return out

def spectralNorm (n : Nat) : Float := Id.run do
  let mut u := FloatArray.emptyWithCapacity n
  let mut v := FloatArray.emptyWithCapacity n
  let mut tmp := FloatArray.emptyWithCapacity n
  for _ in [0:n] do
    u := u.push 1.0
    v := v.push 0.0
    tmp := tmp.push 0.0
  for _ in [0:10] do
    tmp := mulAv n u tmp
    v := mulAtv n tmp v
    tmp := mulAv n v tmp
    u := mulAtv n tmp u
  let mut vBv : Float := 0.0
  let mut vv : Float := 0.0
  for i in [0:n] do
    let ui := u.get! i
    let vi := v.get! i
    vBv := vBv + ui * vi
    vv := vv + vi * vi
  return Float.sqrt (vBv / vv)

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 100
  IO.println (formatFixed9 (spectralNorm n))
