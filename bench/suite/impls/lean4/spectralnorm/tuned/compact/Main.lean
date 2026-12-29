def fmt9 (x : Float) : String :=
  let n := (x.abs * 1e9 + 0.5).toUInt64
  let f := toString (n % 1000000000)
  s!"{n / 1000000000}.{String.ofList (List.replicate (9 - f.length) '0')}{f}"

def mul (trans : Bool) (u : FloatArray) : FloatArray := Id.run do
  let n := u.size
  let mut out := FloatArray.emptyWithCapacity n
  for i in [0:n] do
    let mut s := 0.0
    for j in [0:n] do
      let a := if trans then j else i
      let b := if trans then i else j
      let d := (a + b) * (a + b + 1) / 2 + a + 1
      s := s + u.get! j / d.toUInt64.toFloat
    out := out.push s
  return out

def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 100
  let mut u := FloatArray.mk (Array.replicate n 1.0)
  let mut v := FloatArray.mk (Array.replicate n 0.0)
  for _ in [0:10] do
    v := mul true (mul false u)
    u := mul true (mul false v)
  let mut vbv := 0.0; let mut vv := 0.0
  for i in [0:n] do
    let ui := u.get! i; let vi := v.get! i
    vbv := vbv + ui * vi; vv := vv + vi * vi
  IO.println (fmt9 (Float.sqrt (vbv / vv)))
