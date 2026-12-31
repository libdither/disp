structure LruCache (cap : Nat) where
  entries : List (UInt32 × UInt32)

def LruCache.empty (cap : Nat) : LruCache cap :=
  ⟨[]⟩

def listLookup (k : UInt32) : List (UInt32 × UInt32) → Option UInt32
  | [] => none
  | (ek, ev) :: rest => if ek == k then some ev else listLookup k rest

def listRemove (k : UInt32) : List (UInt32 × UInt32) → List (UInt32 × UInt32)
  | [] => []
  | (ek, ev) :: rest =>
    if ek == k then listRemove k rest
    else (ek, ev) :: listRemove k rest

theorem listRemove_length_le (k : UInt32) (xs : List (UInt32 × UInt32)) :
    (listRemove k xs).length ≤ xs.length := by
  induction xs with
  | nil => exact Nat.le_refl 0
  | cons hd tl ih =>
    cases hd with
    | mk ek ev =>
      simp only [listRemove]
      split
      · exact Nat.le_trans ih (Nat.le_succ _)
      · simp only [List.length_cons]
        exact Nat.succ_le_succ ih

theorem listRemove_length_lt_of_lookup (k v : UInt32) (xs : List (UInt32 × UInt32))
    (h : listLookup k xs = some v) :
    (listRemove k xs).length < xs.length := by
  induction xs with
  | nil => simp [listLookup] at h
  | cons hd tl ih =>
    cases hd with
    | mk ek ev =>
      simp only [listLookup] at h
      simp only [listRemove]
      split
      · next heq =>
        exact Nat.lt_succ_of_le (listRemove_length_le k tl)
      · next hne =>
        simp only [hne, Bool.false_eq_true, ↓reduceIte] at h
        have hlt := ih h
        simp only [List.length_cons]
        omega

def LruCache.lookup (c : LruCache cap) (k : UInt32) : Option UInt32 :=
  listLookup k c.entries

def LruCache.get (c : LruCache cap) (k : UInt32) : Option UInt32 × LruCache cap :=
  match listLookup k c.entries with
  | none => (none, c)
  | some v => (some v, ⟨(k, v) :: listRemove k c.entries⟩)

def LruCache.put (c : LruCache cap) (k v : UInt32) : Bool × LruCache cap :=
  match listLookup k c.entries with
  | some _ => (false, ⟨(k, v) :: listRemove k c.entries⟩)
  | none =>
    let evicted := decide (c.entries.length ≥ cap)
    let nextEntries := ((k, v) :: c.entries).take cap
    (evicted, ⟨nextEntries⟩)

theorem LruCache.get_hit_iff_lookup (c : LruCache cap) (k : UInt32) :
    (c.get k).1 = c.lookup k := by
  unfold LruCache.get LruCache.lookup
  cases listLookup k c.entries <;> rfl

theorem LruCache.hit_miss_disjoint (c : LruCache cap) (k : UInt32) :
    ¬ ((c.get k).1.isSome = true ∧ (c.get k).1.isNone = true) := by
  cases (c.get k).1 <;> simp

theorem LruCache.get_miss_unchanged (c : LruCache cap) (k : UInt32)
    (h : c.lookup k = none) :
    (c.get k).2 = c := by
  unfold LruCache.get
  unfold LruCache.lookup at h
  rw [h]

theorem LruCache.get_hit_mru (c : LruCache cap) (k v : UInt32)
    (h : c.lookup k = some v) :
    (c.get k).2.entries.head? = some (k, v) := by
  unfold LruCache.get
  unfold LruCache.lookup at h
  rw [h]
  rfl

theorem LruCache.get_size_le (c : LruCache cap) (k : UInt32)
    (h : c.entries.length ≤ cap) :
    (c.get k).2.entries.length ≤ cap := by
  unfold LruCache.get
  cases hlu : listLookup k c.entries with
  | none => exact h
  | some v =>
    have hlt := listRemove_length_lt_of_lookup k v c.entries hlu
    simp only [List.length_cons]
    omega

theorem LruCache.put_size_le (c : LruCache cap) (k v : UInt32)
    (h : c.entries.length ≤ cap) :
    (c.put k v).2.entries.length ≤ cap := by
  unfold LruCache.put
  cases hlu : listLookup k c.entries with
  | some v0 =>
    have hlt := listRemove_length_lt_of_lookup k v0 c.entries hlu
    simp only [List.length_cons]
    omega
  | none =>
    simp only [List.length_take]
    exact Nat.min_le_left _ _

theorem LruCache.put_mru (c : LruCache cap) (k v : UInt32) (hcap : 0 < cap) :
    (c.put k v).2.entries.head? = some (k, v) := by
  unfold LruCache.put
  cases listLookup k c.entries with
  | some _ => rfl
  | none =>
    cases cap with
    | zero => omega
    | succ m => rfl

theorem LruCache.put_lookup_hit (c : LruCache cap) (k v : UInt32) (hcap : 0 < cap) :
    (c.put k v).2.lookup k = some v := by
  unfold LruCache.put LruCache.lookup
  cases listLookup k c.entries with
  | some _ => simp [listLookup]
  | none =>
    cases cap with
    | zero => omega
    | succ m => simp [List.take, listLookup]

def CAP : Nat := 256
def FNV_OFFSET : UInt64 := 0xCBF29CE484222325
def FNV_PRIME : UInt64 := 1099511628211
def INIT_STATE : UInt64 := 0x123456789ABCDEF0
def LCG_A : UInt64 := 6364136223846793005
def LCG_C : UInt64 := 1442695040888963407

def runSteps : Nat → Nat → UInt64 → UInt64 → UInt64 → UInt64 → UInt64 → LruCache CAP →
    UInt64 × UInt64 × UInt64 × LruCache CAP × UInt64
  | 0, _, _, checksum, hits, misses, evictions, cache =>
    (hits, misses, evictions, cache, checksum)
  | rem + 1, step, state, checksum, hits, misses, evictions, cache =>
    let st1 := state * LCG_A + LCG_C
    let op := (st1 >>> 32) % 10
    let key64 := (st1 >>> 16) &&& 511
    let key32 := key64.toUInt32
    if op < 6 then
      let (res, cache1) := cache.get key32
      match res with
      | some v =>
        let chk1 := (checksum ^^^ v.toUInt64) * FNV_PRIME
        runSteps rem (step + 1) st1 chk1 (hits + 1) misses evictions cache1
      | none =>
        let chk1 := (checksum ^^^ (key64 + 1)) * FNV_PRIME
        runSteps rem (step + 1) st1 chk1 hits (misses + 1) evictions cache1
    else
      let val32 := (((st1 >>> 8) ^^^ step.toUInt64) &&& 0xFFFFFFFF).toUInt32
      let (ev, cache1) := cache.put key32 val32
      let evictions1 := if ev then evictions + 1 else evictions
      runSteps rem (step + 1) st1 checksum hits misses evictions1 cache1

theorem runSteps_size_le (rem step : Nat) (state checksum hits misses evictions : UInt64)
    (cache : LruCache CAP) (h : cache.entries.length ≤ CAP) :
    (runSteps rem step state checksum hits misses evictions cache).2.2.2.1.entries.length ≤ CAP := by
  induction rem generalizing step state checksum hits misses evictions cache with
  | zero => exact h
  | succ rem ih =>
    simp only [runSteps]
    split
    · cases hget : cache.get (((state * LCG_A + LCG_C) >>> 16) &&& 511).toUInt32 with
      | mk res cache1 =>
        have h1 : cache1.entries.length ≤ CAP := by
          have := LruCache.get_size_le cache (((state * LCG_A + LCG_C) >>> 16) &&& 511).toUInt32 h
          rw [hget] at this
          exact this
        cases res with
        | none => exact ih _ _ _ _ _ _ cache1 h1
        | some v => exact ih _ _ _ _ _ _ cache1 h1
    · cases hput : cache.put (((state * LCG_A + LCG_C) >>> 16) &&& 511).toUInt32
          ((((state * LCG_A + LCG_C) >>> 8) ^^^ step.toUInt64) &&& 0xFFFFFFFF).toUInt32 with
      | mk ev cache1 =>
        have h1 : cache1.entries.length ≤ CAP := by
          have := LruCache.put_size_le cache (((state * LCG_A + LCG_C) >>> 16) &&& 511).toUInt32
            ((((state * LCG_A + LCG_C) >>> 8) ^^^ step.toUInt64) &&& 0xFFFFFFFF).toUInt32 h
          rw [hput] at this
          exact this
        exact ih _ _ _ _ _ _ cache1 h1

def finalHash (checksum : UInt64) : List (UInt32 × UInt32) → UInt64
  | [] => checksum
  | (k, v) :: rest =>
    let mixed := (k.toUInt64 <<< 32) ||| v.toUInt64
    finalHash ((checksum ^^^ mixed) * FNV_PRIME) rest

def runLru (n : Nat) : UInt64 × UInt64 × UInt64 × Nat × UInt64 :=
  let (hits, misses, evictions, cache, chk0) :=
    runSteps n 0 INIT_STATE FNV_OFFSET 0 0 0 (LruCache.empty CAP)
  let chk := finalHash chk0 cache.entries
  (hits, misses, evictions, cache.entries.length, chk)

theorem runLru_size_le (n : Nat) : (runLru n).2.2.2.1 ≤ CAP := by
  unfold runLru
  exact runSteps_size_le n 0 INIT_STATE FNV_OFFSET 0 0 0 (LruCache.empty CAP) (Nat.zero_le CAP)

def hexDigit (n : Nat) : UInt8 :=
  if n < 10 then (48 + n).toUInt8 else (87 + n).toUInt8

def toHex16 (v : UInt64) : String :=
  let bytes := ByteArray.mk <| Array.ofFn (n := 16) fun i =>
    let shift : UInt64 := (60 - i.val * 4).toUInt64
    let nib := ((v >>> shift) &&& 0xF).toNat
    hexDigit nib
  String.fromUTF8! bytes

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 2000
  let (hits, misses, evictions, size, checksum) := runLru n
  IO.println s!"{hits} {misses} {evictions} {size} {toHex16 checksum}"
