def readAllStdin : IO ByteArray := do
  let stdin ← IO.getStdin
  let mut chunks : Array ByteArray := #[]
  let mut total : Nat := 0
  repeat
    let chunk ← stdin.read 65536
    if chunk.size == 0 then
      break
    total := total + chunk.size
    chunks := chunks.push chunk
  if chunks.size == 0 then
    return ByteArray.empty
  if chunks.size == 1 then
    return chunks[0]!
  let mut out := ByteArray.emptyWithCapacity total
  for c in chunks do
    out := c.copySlice 0 out out.size c.size false
  return out

def baseEncodeTable : ByteArray := Id.run do
  let mut t := ByteArray.emptyWithCapacity 256
  for _ in [0:256] do
    t := t.push 255
  t := t.set! 65 0; t := t.set! 97 0   -- A/a
  t := t.set! 67 1; t := t.set! 99 1   -- C/c
  t := t.set! 71 2; t := t.set! 103 2  -- G/g
  t := t.set! 84 3; t := t.set! 116 3  -- T/t
  return t

def extractThree (input : ByteArray) : ByteArray := Id.run do
  let n := input.size
  let enc := baseEncodeTable
  let mut pos : Nat := 0
  let mut found := false
  while pos < n do
    if input.get! pos == 62 then -- '>'
      if pos + 6 <= n
          && input.get! (pos + 1) == 84
          && input.get! (pos + 2) == 72
          && input.get! (pos + 3) == 82
          && input.get! (pos + 4) == 69
          && input.get! (pos + 5) == 69 then
        while pos < n && input.get! pos != 10 do
          pos := pos + 1
        if pos < n then
          pos := pos + 1
        found := true
        break
    while pos < n && input.get! pos != 10 do
      pos := pos + 1
    if pos < n then
      pos := pos + 1
  if !found then
    return ByteArray.empty
  let mut seq := ByteArray.emptyWithCapacity (n - pos)
  while pos < n do
    if input.get! pos == 62 then
      break
    while pos < n do
      let b := input.get! pos
      pos := pos + 1
      if b == 10 then
        break
      let code := enc.get! b.toNat
      if code < 4 then
        seq := seq.push code
  return seq

def formatPct (count total : Nat) : String :=
  let denom := if total == 0 then 1 else total
  let scaled := (200000 * count + denom) / (2 * denom)
  let intPart := scaled / 1000
  let fracPart := scaled % 1000
  let fs := toString fracPart
  let pad := String.ofList (List.replicate (3 - fs.length) '0')
  s!"{intPart}.{pad}{fs}"

@[inline] def hashKey (k : UInt64) : UInt64 :=
  (k ^^^ (k >>> 33)) * 0xff51afd7ed558ccd

def countKmerTable (seq : ByteArray) (k : Nat) (target : UInt64) : Nat := Id.run do
  let n := seq.size
  if n < k then
    return 0
  let mask : UInt64 := (1 <<< (2 * k).toUInt64) - 1
  let initCap : Nat := if k <= 4 then 512 else if k <= 6 then 8192 else 65536
  let mut cap : Nat := initCap
  let mut capMask : Nat := cap - 1
  let mut keys : Array UInt64 := Array.replicate cap 0
  let mut vals : Array UInt32 := Array.replicate cap 0
  let mut used : Nat := 0
  let mut win : UInt64 := 0
  for i in [0:k - 1] do
    win := (win <<< 2) ||| (seq.get! i).toUInt64
  for i in [k - 1:n] do
    win := ((win <<< 2) ||| (seq.get! i).toUInt64) &&& mask
    if used * 10 >= cap * 7 then
      let newCap := cap * 2
      let newMask := newCap - 1
      let mut newKeys : Array UInt64 := Array.replicate newCap 0
      let mut newVals : Array UInt32 := Array.replicate newCap 0
      for j in [0:cap] do
        let v := vals[j]!
        if v != 0 then
          let key := keys[j]!
          let mut slot := (hashKey key).toNat &&& newMask
          while newVals[slot]! != 0 do
            slot := (slot + 1) &&& newMask
          newKeys := newKeys.set! slot key
          newVals := newVals.set! slot v
      cap := newCap
      capMask := newMask
      keys := newKeys
      vals := newVals
    let mut slot := (hashKey win).toNat &&& capMask
    repeat
      let v := vals[slot]!
      if v == 0 then
        keys := keys.set! slot win
        vals := vals.set! slot 1
        used := used + 1
        break
      if keys[slot]! == win then
        vals := vals.set! slot (v + 1)
        break
      slot := (slot + 1) &&& capMask
  let mut slot := (hashKey target).toNat &&& capMask
  repeat
    let v := vals[slot]!
    if v == 0 then
      return 0
    if keys[slot]! == target then
      return v.toNat
    slot := (slot + 1) &&& capMask

def encodePattern (s : String) : UInt64 := Id.run do
  let bs := s.toUTF8
  let enc := baseEncodeTable
  let mut acc : UInt64 := 0
  for i in [0:bs.size] do
    acc := (acc <<< 2) ||| (enc.get! (bs.get! i).toNat).toUInt64
  return acc

def main (_ : List String) : IO Unit := do
  let input ← readAllStdin
  let seq := extractThree input
  let n := seq.size
  let baseChars : Array Char := #['A', 'C', 'G', 'T']
  let mut c1 : Array Nat := Array.replicate 4 0
  for i in [0:n] do
    let b := (seq.get! i).toNat
    c1 := c1.set! b (c1[b]! + 1)
  let mut rows1 : Array (String × Nat) := #[]
  for i in [0:4] do
    rows1 := rows1.push (String.singleton baseChars[i]!, c1[i]!)
  rows1 := rows1.qsort fun a b => if a.2 != b.2 then a.2 > b.2 else a.1 < b.1
  let mut outStr := ""
  for (key, cnt) in rows1 do
    outStr := outStr ++ s!"{key} {formatPct cnt n}\n"
  outStr := outStr ++ "\n"
  let mut c2 : Array Nat := Array.replicate 16 0
  if n >= 2 then
    let mut prev := (seq.get! 0).toNat
    for i in [1:n] do
      let cur := (seq.get! i).toNat
      let idx := (prev <<< 2) ||| cur
      c2 := c2.set! idx (c2[idx]! + 1)
      prev := cur
  let mut rows2 : Array (String × Nat) := #[]
  for i in [0:4] do
    for j in [0:4] do
      let key := String.ofList [baseChars[i]!, baseChars[j]!]
      rows2 := rows2.push (key, c2[(i <<< 2) ||| j]!)
  rows2 := rows2.qsort fun a b => if a.2 != b.2 then a.2 > b.2 else a.1 < b.1
  let total2 := if n > 1 then n - 1 else 1
  for (key, cnt) in rows2 do
    outStr := outStr ++ s!"{key} {formatPct cnt total2}\n"
  outStr := outStr ++ "\n"
  let patterns : Array (Nat × String) := #[
    (3, "GGT"),
    (4, "GGTA"),
    (6, "GGTATT"),
    (12, "GGTATTTTAATT"),
    (18, "GGTATTTTAATTTATAGT")
  ]
  for (k, pat) in patterns do
    let cnt := countKmerTable seq k (encodePattern pat)
    outStr := outStr ++ s!"{cnt}\t{pat}\n"
  let out ← IO.getStdout
  out.putStr outStr
