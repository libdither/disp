def pushAscii (buf0 : ByteArray) (s : String) : ByteArray :=
  buf0 ++ s.toUTF8

def computePiDigits (n : Nat) : ByteArray := Id.run do
  let mut out := ByteArray.emptyWithCapacity (n * 2 + 32)
  let mut acc : Int := 0
  let mut den : Int := 1
  let mut num : Int := 1
  let mut k : Nat := 0
  let mut emitted : Nat := 0
  while emitted < n do
    k := k + 1
    let k2 : Int := (2 * k + 1 : Nat)
    acc := (acc + num * 2) * k2
    den := den * k2
    num := num * (k : Int)
    if acc < num then
      continue
    let d3 : Int := (num * 3 + acc) / den
    let d4 : Int := (num * 4 + acc) / den
    if d3 != d4 then
      continue
    out := out.push (48 + d3.toNat.toUInt8)
    emitted := emitted + 1
    if emitted % 10 == 0 then
      out := pushAscii out s!"\t:{emitted}\n"
    acc := (acc - den * d3) * 10
    num := num * 10
  let rem := n % 10
  if rem != 0 then
    for _ in [0:10 - rem] do
      out := out.push 32
    out := pushAscii out s!"\t:{n}\n"
  return out

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 30
  let out ← IO.getStdout
  out.write (computePiDigits n)
