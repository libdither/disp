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

private def fOne : Float := 1.0

@[inline] def evalA (i j : USize) : Float :=
  let s := i + j
  fOne / ((s * (s + 1)) >>> 1 + i + 1).toUInt64.toFloat

partial def innerAv (i : USize) (v : FloatArray) (vn : USize) (hvn : vn.toNat = v.size) (j : USize) (sum : Float) : Float :=
  if h : j < vn then
    innerAv i v vn hvn (j + 1) (sum + evalA i j * v.uget j (hvn ▸ h))
  else
    sum

partial def innerAtv (i : USize) (v : FloatArray) (vn : USize) (hvn : vn.toNat = v.size) (j : USize) (sum : Float) : Float :=
  if h : j < vn then
    innerAtv i v vn hvn (j + 1) (sum + evalA j i * v.uget j (hvn ▸ h))
  else
    sum

partial def outerAv (v : FloatArray) (vn : USize) (hvn : vn.toNat = v.size) (out : FloatArray) (i : USize) : FloatArray :=
  if i < vn then
    let sum := innerAv i v vn hvn 0 0.0
    outerAv v vn hvn (out.set! i.toNat sum) (i + 1)
  else
    out

partial def outerAtv (v : FloatArray) (vn : USize) (hvn : vn.toNat = v.size) (out : FloatArray) (i : USize) : FloatArray :=
  if i < vn then
    let sum := innerAtv i v vn hvn 0 0.0
    outerAtv v vn hvn (out.set! i.toNat sum) (i + 1)
  else
    out

def runAv (v out : FloatArray) : FloatArray :=
  let vn := v.size.toUSize
  if h : vn.toNat = v.size then outerAv v vn h out 0 else out

def runAtv (v out : FloatArray) : FloatArray :=
  let vn := v.size.toUSize
  if h : vn.toNat = v.size then outerAtv v vn h out 0 else out

def spectralNorm (n : Nat) : Float := Id.run do
  let mut u := FloatArray.emptyWithCapacity n
  let mut v := FloatArray.emptyWithCapacity n
  let mut tmp := FloatArray.emptyWithCapacity n
  for _ in [0:n] do
    u := u.push 1.0
    v := v.push 0.0
    tmp := tmp.push 0.0
  for _ in [0:10] do
    tmp := runAv u tmp
    v := runAtv tmp v
    tmp := runAv v tmp
    u := runAtv tmp u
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
