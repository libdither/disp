def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 7
  if n <= 1 then IO.println s!"0\nPfannkuchen({n}) = 0"; return
  let mut p := ByteArray.mk (Array.replicate n 0)
  let mut p1 := ByteArray.mk (Array.ofFn fun i : Fin n => i.val.toUInt8)
  let mut cnt := p
  let mut r := n; let mut mf := 0; let mut chk : Int := 0; let mut sign : Int := 1
  repeat
    while r != 1 do cnt := cnt.set! (r - 1) r.toUInt8; r := r - 1
    let mut k := (p1.get! 0).toNat
    if k != 0 then
      p := p1.copySlice 0 p 0 n false
      let mut fl := 0
      while k != 0 do
        for i in [0:(k + 1) / 2] do
          let t := p.get! i; p := (p.set! i (p.get! (k - i))).set! (k - i) t
        fl := fl + 1; k := (p.get! 0).toNat
      mf := max mf fl; chk := chk + sign * fl
    sign := -sign
    while r < n do
      let p0 := p1.get! 0
      for i in [0:r] do p1 := p1.set! i (p1.get! (i + 1))
      p1 := p1.set! r p0
      let c := cnt.get! r - 1; cnt := cnt.set! r c
      if c > 0 then break
      r := r + 1
    if r == n then break
  IO.println s!"{chk}\nPfannkuchen({n}) = {mf}"
