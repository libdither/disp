private def rotateLeft (a : ByteArray) (len d : Nat) : ByteArray := Id.run do
  if d == 0 || len <= 1 then return a
  let mut tmp := ByteArray.emptyWithCapacity d
  for i in [0:d] do
    tmp := tmp.push (a.get! i)
  let mut out := a
  for i in [0:len - d] do
    out := out.set! i (out.get! (i + d))
  for i in [0:d] do
    out := out.set! (len - d + i) (tmp.get! i)
  return out

private def runChunk (n : Nat) (fact : Array UInt64) (startIdx endIdx : UInt64) : Int × Nat := Id.run do
  let mut p := ByteArray.emptyWithCapacity n
  let mut pp := ByteArray.emptyWithCapacity n
  let mut cnt := ByteArray.emptyWithCapacity n
  for i in [0:n] do
    p := p.push i.toUInt8
    pp := pp.push 0
    cnt := cnt.push 0
  let mut rem := startIdx
  let mut k := n - 1
  while k >= 1 do
    let fk := fact[k]!
    let d := (rem / fk).toNat
    rem := rem % fk
    cnt := cnt.set! k d.toUInt8
    if d > 0 then
      p := rotateLeft p (k + 1) d
    k := k - 1
  let mut checksum : Int := 0
  let mut maxFlips : Nat := 0
  let mut idx := startIdx
  repeat
    let q0 := (p.get! 0).toNat
    if q0 != 0 then
      let mut flips : Nat := 1
      if p.get! q0 != 0 then
        pp := p.copySlice 0 pp 0 n false
        let mut q := q0
        repeat
          let qq := (pp.get! q).toNat
          if qq == 0 then break
          pp := pp.set! q q.toUInt8
          if q >= 3 then
            let mut lo := 1
            let mut hi := q - 1
            while lo < hi do
              let t := pp.get! lo
              pp := pp.set! lo (pp.get! hi)
              pp := pp.set! hi t
              lo := lo + 1
              hi := hi - 1
          q := qq
          flips := flips + 1
      if flips > maxFlips then maxFlips := flips
      if (idx &&& 1) == 0 then
        checksum := checksum + flips
      else
        checksum := checksum - flips
    idx := idx + 1
    if idx == endIdx then break
    let c1 := cnt.get! 1
    let p0 := p.get! 0
    let p1 := p.get! 1
    p := (p.set! 0 p1).set! 1 p0
    if c1 == 0 then
      cnt := cnt.set! 1 1
    else
      cnt := cnt.set! 1 0
      let mut i := 2
      while i < n do
        let first := p.get! 0
        for j in [0:i] do
          p := p.set! j (p.get! (j + 1))
        p := p.set! i first
        let ci := cnt.get! i + 1
        if ci.toNat <= i then
          cnt := cnt.set! i ci
          break
        cnt := cnt.set! i 0
        i := i + 1
  return (checksum, maxFlips)

def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 7
  if n <= 1 then
    IO.println s!"0\nPfannkuchen({n}) = 0"
    return
  let mut fact : Array UInt64 := Array.mkEmpty (n + 1)
  fact := fact.push 1
  for i in [1:n + 1] do
    fact := fact.push (fact[i - 1]! * i.toUInt64)
  let total := fact[n]!
  let (checksum, maxFlips) ←
    if n >= 8 then
      let nTasks : UInt64 := min 8 n.toUInt64
      let mut tasks : Array (Task (Int × Nat)) := Array.mkEmpty nTasks.toNat
      for t in [0:nTasks.toNat] do
        let tu := t.toUInt64
        let lo := (total * tu) / nTasks
        let hi := (total * (tu + 1)) / nTasks
        tasks := tasks.push (Task.spawn fun _ => runChunk n fact lo hi)
      let mut chk : Int := 0
      let mut mf : Nat := 0
      for tk in tasks do
        let (c, m) := tk.get
        chk := chk + c
        if m > mf then mf := m
      pure (chk, mf)
    else
      pure (runChunk n fact 0 total)
  IO.println s!"{checksum}\nPfannkuchen({n}) = {maxFlips}"
