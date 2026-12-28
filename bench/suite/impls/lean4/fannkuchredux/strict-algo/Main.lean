def fannkuch (n : Nat) : Int × Nat := Id.run do
  if n <= 1 then
    return (0, 0)
  let mut perm := ByteArray.emptyWithCapacity n
  let mut perm1 := ByteArray.emptyWithCapacity n
  let mut count := ByteArray.emptyWithCapacity n
  for i in [0:n] do
    perm := perm.push 0
    perm1 := perm1.push i.toUInt8
    count := count.push 0
  let mut r : Nat := n
  let mut maxFlips : Nat := 0
  let mut checksum : Int := 0
  let mut permCount : Nat := 0
  repeat
    while r != 1 do
      count := count.set! (r - 1) r.toUInt8
      r := r - 1
    let mut k : Nat := (perm1.get! 0).toNat
    if k != 0 then
      for i in [0:n] do
        perm := perm.set! i (perm1.get! i)
      let mut flips : Nat := 0
      while k != 0 do
        let mut i : Nat := 0
        let mut j : Nat := k
        while i < j do
          let tmp := perm.get! i
          perm := perm.set! i (perm.get! j)
          perm := perm.set! j tmp
          i := i + 1
          j := j - 1
        flips := flips + 1
        k := (perm.get! 0).toNat
      if flips > maxFlips then
        maxFlips := flips
      if permCount % 2 == 0 then
        checksum := checksum + flips
      else
        checksum := checksum - flips
    let mut done := false
    repeat
      if r == n then
        done := true
        break
      let p0 := perm1.get! 0
      for i in [0:r] do
        perm1 := perm1.set! i (perm1.get! (i + 1))
      perm1 := perm1.set! r p0
      let c := (count.get! r) - 1
      count := count.set! r c
      if c > 0 then
        break
      r := r + 1
    if done then
      break
    permCount := permCount + 1
  return (checksum, maxFlips)

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 7
  let (checksum, maxFlips) := fannkuch n
  IO.println s!"{checksum}\nPfannkuchen({n}) = {maxFlips}"
