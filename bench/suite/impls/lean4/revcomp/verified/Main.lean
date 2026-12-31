def compByte (b : UInt8) : UInt8 :=
  match b with
  | 65 | 97  => 84  -- A/a -> T
  | 66 | 98  => 86  -- B/b -> V
  | 67 | 99  => 71  -- C/c -> G
  | 68 | 100 => 72  -- D/d -> H
  | 71 | 103 => 67  -- G/g -> C
  | 72 | 104 => 68  -- H/h -> D
  | 75 | 107 => 77  -- K/k -> M
  | 77 | 109 => 75  -- M/m -> K
  | 78 | 110 => 78  -- N/n -> N
  | 82 | 114 => 89  -- R/r -> Y
  | 83 | 115 => 83  -- S/s -> S
  | 84 | 116 => 65  -- T/t -> A
  | 85 | 117 => 65  -- U/u -> A
  | 86 | 118 => 66  -- V/v -> B
  | 87 | 119 => 87  -- W/w -> W
  | 89 | 121 => 82  -- Y/y -> R
  | other    => other

def isCanonicalUpper (b : UInt8) : Bool :=
  b == 65 || b == 66 || b == 67 || b == 68 || b == 71 ||
  b == 72 || b == 75 || b == 77 || b == 78 || b == 82 ||
  b == 83 || b == 84 || b == 86 || b == 87 || b == 89

theorem compByte_involutive_upper :
    ∀ b : UInt8, isCanonicalUpper b = true → compByte (compByte b) = b := by
  decide

theorem compByte_idempotent_3 :
    ∀ b : UInt8, compByte (compByte (compByte b)) = compByte b := by
  decide

def isLowerIub (b : UInt8) : Bool :=
  b == 97 || b == 98 || b == 99 || b == 100 || b == 103 ||
  b == 104 || b == 107 || b == 109 || b == 110 || b == 114 ||
  b == 115 || b == 116 || b == 117 || b == 118 || b == 119 || b == 121

theorem compByte_case_eq :
    ∀ b : UInt8, isLowerIub b = true → compByte b = compByte (b - 32) := by
  decide

def revcompList (xs : List UInt8) : List UInt8 :=
  (xs.map compByte).reverse

theorem revcompList_length (xs : List UInt8) :
    (revcompList xs).length = xs.length := by
  simp [revcompList]

theorem revcompList_involutive (xs : List UInt8)
    (h : ∀ b ∈ xs, compByte (compByte b) = b) :
    revcompList (revcompList xs) = xs := by
  unfold revcompList
  rw [List.map_reverse, List.reverse_reverse, List.map_map]
  induction xs with
  | nil => rfl
  | cons a tl ih =>
    simp only [List.map_cons, Function.comp_apply]
    have ha : compByte (compByte a) = a := h a (by simp)
    rw [ha, ih (fun b hb => h b (by simp [hb]))]

def compTable : ByteArray :=
  ByteArray.mk (Array.ofFn (n := 256) fun i => compByte i.val.toUInt8)

theorem compTable_size : compTable.size = 256 := by
  simp [compTable, ByteArray.size]

theorem compTable_get_eq (b : UInt8) :
    compTable.data[b.toNat]'(by rw [show compTable.data.size = 256 by simp [compTable]]; exact b.toNat_lt) =
      compByte b := by
  simp [compTable]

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

def flushSeq (out : IO.FS.Stream) (buf0 : ByteArray) (seq : ByteArray) : IO ByteArray := do
  if seq.size == 0 then
    return buf0
  let mut buf := buf0
  let mut idx : Nat := seq.size
  let mut col : Nat := 0
  while idx > 0 do
    idx := idx - 1
    buf := buf.push (seq.get! idx)
    col := col + 1
    if col == 60 then
      buf := buf.push 10
      col := 0
      if buf.size >= 65536 then
        out.write buf
        buf := ByteArray.emptyWithCapacity 65536
  if col > 0 then
    buf := buf.push 10
  if buf.size >= 65536 then
    out.write buf
    buf := ByteArray.emptyWithCapacity 65536
  return buf

def main (_ : List String) : IO Unit := do
  let input ← readAllStdin
  let out ← IO.getStdout
  let tbl := compTable
  let n := input.size
  let mut buf := ByteArray.emptyWithCapacity 65536
  let mut seq := ByteArray.emptyWithCapacity 65536
  let mut pos : Nat := 0
  while pos < n do
    if input.get! pos == 62 then
      buf ← flushSeq out buf seq
      seq := ByteArray.emptyWithCapacity 65536
      let start := pos
      while pos < n && input.get! pos != 10 do
        pos := pos + 1
      if pos < n then
        pos := pos + 1
      buf := input.copySlice start buf buf.size (pos - start) false
      if buf.size >= 65536 then
        out.write buf
        buf := ByteArray.emptyWithCapacity 65536
    else
      while pos < n do
        let b := input.get! pos
        pos := pos + 1
        if b == 10 then
          break
        if b != 13 then
          seq := seq.push (tbl.get! b.toNat)
  buf ← flushSeq out buf seq
  if buf.size > 0 then
    out.write buf
