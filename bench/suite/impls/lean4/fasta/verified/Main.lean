def aluBytes : ByteArray :=
  ("GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA").toUTF8

def IM : Nat := 139968
def IA : Nat := 3877
def IC : Nat := 29573
def LINE_WIDTH : Nat := 60

@[inline] def lcgNext (seed : Nat) : Nat :=
  (seed * IA + IC) % IM

theorem lcgNext_lt (seed : Nat) : lcgNext seed < IM :=
  Nat.mod_lt _ (by decide)

theorem lcgNext_bounds (seed : Nat) : 0 ≤ lcgNext seed ∧ lcgNext seed < 139968 :=
  ⟨Nat.zero_le _, lcgNext_lt seed⟩

def sectionLengths (n : Nat) : Nat × Nat × Nat :=
  (2 * n, 3 * n, 5 * n)

theorem sectionLengths_sum (n : Nat) :
    let (a, b, c) := sectionLengths n
    a + b + c = 10 * n := by
  simp only [sectionLengths]
  omega

def wrappedBytes (n : Nat) : Nat :=
  n + (n + 59) / 60

theorem wrappedBytes_zero : wrappedBytes 0 = 0 := rfl

theorem wrappedBytes_le60 (n : Nat) (h1 : 0 < n) (h2 : n ≤ 60) :
    wrappedBytes n = n + 1 := by
  unfold wrappedBytes
  have hdiv : (n + 59) / 60 = 1 := by omega
  omega

theorem wrappedBytes_step (n : Nat) (h : 60 ≤ n) :
    wrappedBytes n = 61 + wrappedBytes (n - 60) := by
  unfold wrappedBytes
  have hdiv : (n + 59) / 60 = 1 + (n - 60 + 59) / 60 := by omega
  omega

@[inline] def pickIub (s : Nat) : UInt8 :=
  if s ≤ 109175 then
    if s ≤ 54587 then if s ≤ 37791 then 97 else 99
    else if s ≤ 71383 then 103 else 116
  else if s ≤ 125971 then
    if s ≤ 117573 then
      if s ≤ 111974 then 66 else if s ≤ 114773 then 68 else 72
    else if s ≤ 120372 then 75
    else if s ≤ 123171 then 77 else 78
  else if s ≤ 131569 then
    if s ≤ 128770 then 82 else 83
  else if s ≤ 134369 then 86
  else if s ≤ 137168 then 87 else 89

@[inline] def pickHs (s : Nat) : UInt8 :=
  if s ≤ 70116 then if s ≤ 42403 then 97 else 99
  else if s ≤ 97766 then 103 else 116

def pushRepeatLine (alu : ByteArray) (pos : Nat) : Nat → ByteArray → ByteArray × Nat
  | 0, buf => (buf.push 10, pos)
  | k + 1, buf =>
    let b := alu.get! pos
    let pos1 := if pos + 1 == alu.size then 0 else pos + 1
    pushRepeatLine alu pos1 k (buf.push b)

theorem pushRepeatLine_size (alu : ByteArray) (pos k : Nat) (buf : ByteArray) :
    (pushRepeatLine alu pos k buf).1.size = buf.size + k + 1 := by
  induction k generalizing pos buf with
  | zero =>
    simp [pushRepeatLine, ByteArray.size_push]
  | succ k ih =>
    simp only [pushRepeatLine, ih, ByteArray.size_push]
    omega

def repeatFastaGo (alu : ByteArray) (rem pos : Nat) (buf : ByteArray) : ByteArray :=
  if _h : rem = 0 then buf
  else if rem < 60 then
    let (buf1, _) := pushRepeatLine alu pos rem buf
    buf1
  else
    let (buf1, pos1) := pushRepeatLine alu pos 60 buf
    repeatFastaGo alu (rem - 60) pos1 buf1
termination_by rem

theorem repeatFastaGo_size (alu : ByteArray) (rem pos : Nat) (buf : ByteArray) :
    (repeatFastaGo alu rem pos buf).size = buf.size + wrappedBytes rem := by
  unfold repeatFastaGo
  by_cases h0 : rem = 0
  · simp [h0, wrappedBytes_zero]
  · simp only [h0, ↓reduceDIte]
    by_cases hlt : rem < 60
    · simp only [hlt, ↓reduceIte, pushRepeatLine_size, wrappedBytes_le60 rem (by omega) (by omega)]
      omega
    · simp only [hlt, ↓reduceIte]
      have hrec := repeatFastaGo_size alu (rem - 60)
        (pushRepeatLine alu pos 60 buf).2 (pushRepeatLine alu pos 60 buf).1
      rw [hrec, pushRepeatLine_size, wrappedBytes_step rem (by omega)]
      omega
termination_by rem

def repeatFasta (total : Nat) : ByteArray :=
  repeatFastaGo aluBytes total 0 (ByteArray.emptyWithCapacity (wrappedBytes total))

theorem repeatFasta_size (total : Nat) :
    (repeatFasta total).size = wrappedBytes total := by
  unfold repeatFasta
  rw [repeatFastaGo_size]
  have hempty : (ByteArray.emptyWithCapacity (wrappedBytes total)).size = 0 := rfl
  omega

def pushRandomLine (pick : Nat → UInt8) : Nat → Nat → ByteArray → ByteArray × Nat
  | 0, seed, buf => (buf.push 10, seed)
  | k + 1, seed, buf =>
    let s1 := lcgNext seed
    pushRandomLine pick k s1 (buf.push (pick s1))

theorem pushRandomLine_size (pick : Nat → UInt8) (k seed : Nat) (buf : ByteArray) :
    (pushRandomLine pick k seed buf).1.size = buf.size + k + 1 := by
  induction k generalizing seed buf with
  | zero =>
    simp [pushRandomLine, ByteArray.size_push]
  | succ k ih =>
    simp only [pushRandomLine]
    rw [ih, ByteArray.size_push]
    omega

theorem pushRandomLine_seed_lt (pick : Nat → UInt8) (k seed : Nat) (buf : ByteArray)
    (hs : seed < IM) :
    (pushRandomLine pick k seed buf).2 < IM := by
  induction k generalizing seed buf with
  | zero => exact hs
  | succ k ih =>
    simp only [pushRandomLine]
    exact ih (lcgNext seed) (buf.push (pick (lcgNext seed))) (lcgNext_lt seed)

def randomFastaGo (pick : Nat → UInt8) (rem seed : Nat) (buf : ByteArray) : ByteArray × Nat :=
  if _h : rem = 0 then (buf, seed)
  else if rem < 60 then
    pushRandomLine pick rem seed buf
  else
    let (buf1, seed1) := pushRandomLine pick 60 seed buf
    randomFastaGo pick (rem - 60) seed1 buf1
termination_by rem

theorem randomFastaGo_size (pick : Nat → UInt8) (rem seed : Nat) (buf : ByteArray) :
    (randomFastaGo pick rem seed buf).1.size = buf.size + wrappedBytes rem := by
  unfold randomFastaGo
  by_cases h0 : rem = 0
  · simp [h0, wrappedBytes_zero]
  · simp only [h0, ↓reduceDIte]
    by_cases hlt : rem < 60
    · simp only [hlt, ↓reduceIte, pushRandomLine_size, wrappedBytes_le60 rem (by omega) (by omega)]
      omega
    · simp only [hlt, ↓reduceIte]
      have hrec := randomFastaGo_size pick (rem - 60)
        (pushRandomLine pick 60 seed buf).2 (pushRandomLine pick 60 seed buf).1
      rw [hrec, pushRandomLine_size, wrappedBytes_step rem (by omega)]
      omega
termination_by rem

theorem randomFastaGo_seed_lt (pick : Nat → UInt8) (rem seed : Nat) (buf : ByteArray)
    (hs : seed < IM) :
    (randomFastaGo pick rem seed buf).2 < IM := by
  unfold randomFastaGo
  by_cases h0 : rem = 0
  · simp [h0, hs]
  · simp only [h0, ↓reduceDIte]
    by_cases hlt : rem < 60
    · simp only [hlt, ↓reduceIte]
      exact pushRandomLine_seed_lt pick rem seed buf hs
    · simp only [hlt, ↓reduceIte]
      exact randomFastaGo_seed_lt pick (rem - 60)
        (pushRandomLine pick 60 seed buf).2 (pushRandomLine pick 60 seed buf).1
        (pushRandomLine_seed_lt pick 60 seed buf hs)
termination_by rem

def randomFasta (pick : Nat → UInt8) (total seed : Nat) : ByteArray × Nat :=
  randomFastaGo pick total seed (ByteArray.emptyWithCapacity (wrappedBytes total))

theorem randomFasta_size (pick : Nat → UInt8) (total seed : Nat) :
    (randomFasta pick total seed).1.size = wrappedBytes total := by
  unfold randomFasta
  rw [randomFastaGo_size]
  have hempty : (ByteArray.emptyWithCapacity (wrappedBytes total)).size = 0 := rfl
  omega

theorem randomFasta_seed_lt (pick : Nat → UInt8) (total seed : Nat) (hs : seed < IM) :
    (randomFasta pick total seed).2 < IM :=
  randomFastaGo_seed_lt pick total seed _ hs

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 1000
  let (len1, len2, len3) := sectionLengths n
  let out ← IO.getStdout
  out.write ">ONE Homo sapiens alu\n".toUTF8
  out.write (repeatFasta len1)
  out.write ">TWO IUB ambiguity codes\n".toUTF8
  let (b2, seed1) := randomFasta pickIub len2 42
  out.write b2
  out.write ">THREE Homo sapiens frequency\n".toUTF8
  let (b3, _) := randomFasta pickHs len3 seed1
  out.write b3
