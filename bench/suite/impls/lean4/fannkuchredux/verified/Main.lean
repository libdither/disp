def flipIdx (k i : Nat) : Nat :=
  if i ≤ k then k - i else i

theorem flipIdx_involutive (k i : Nat) : flipIdx k (flipIdx k i) = i := by
  by_cases h : i ≤ k
  · have h2 : k - i ≤ k := by omega
    simp [flipIdx, h, h2]
    omega
  · simp [flipIdx, h]

theorem flipIdx_lt (k n i : Nat) (hk : k < n) (hi : i < n) : flipIdx k i < n := by
  unfold flipIdx
  split <;> omega

def flipPrefix (p : Array UInt8) (k : Nat) : Array UInt8 :=
  if hk : k < p.size then
    Array.ofFn (n := p.size) fun i => p[flipIdx k i.val]'(flipIdx_lt k p.size i.val hk i.isLt)
  else
    p

theorem flipPrefix_size (p : Array UInt8) (k : Nat) :
    (flipPrefix p k).size = p.size := by
  unfold flipPrefix
  split <;> simp

theorem flipPrefix_involutive (p : Array UInt8) (k : Nat) :
    flipPrefix (flipPrefix p k) k = p := by
  by_cases hk : k < p.size
  · apply Array.ext
    · rw [flipPrefix_size, flipPrefix_size]
    · intro i _ _
      simp only [flipPrefix, hk, ↓reduceDIte, Array.size_ofFn, Array.getElem_ofFn, flipIdx_involutive]
  · simp only [flipPrefix, hk, ↓reduceDIte]

def rotLeftIdx (r i : Nat) : Nat :=
  if i < r then i + 1 else if i == r then 0 else i

theorem rotLeftIdx_lt (r n i : Nat) (hr : r < n) (hi : i < n) : rotLeftIdx r i < n := by
  unfold rotLeftIdx
  split
  · omega
  · split <;> omega

def rotLeft (p : Array UInt8) (r : Nat) : Array UInt8 :=
  if hr : r < p.size then
    Array.ofFn (n := p.size) fun i => p[rotLeftIdx r i.val]'(rotLeftIdx_lt r p.size i.val hr i.isLt)
  else
    p

theorem rotLeft_size (p : Array UInt8) (r : Nat) :
    (rotLeft p r).size = p.size := by
  unfold rotLeft
  split <;> simp

def fact : Nat → Nat
  | 0 => 1
  | n + 1 => (n + 1) * fact n

theorem fact_pos (n : Nat) : 0 < fact n := by
  induction n with
  | zero => exact Nat.zero_lt_one
  | succ n ih =>
    simp only [fact]
    exact Nat.mul_pos (Nat.succ_pos n) ih

def countFlipsGo : Nat → Array UInt8 → Nat → Nat
  | 0, _, flips => flips
  | fuel + 1, p, flips =>
    if h : 0 < p.size then
      let k := (p[0]'h).toNat
      if k == 0 then flips
      else countFlipsGo fuel (flipPrefix p k) (flips + 1)
    else flips

def countFlips (fuel : Nat) (p : Array UInt8) : Nat :=
  countFlipsGo fuel p 0

theorem countFlips_nonneg (fuel : Nat) (p : Array UInt8) :
    0 ≤ countFlips fuel p :=
  Nat.zero_le _

theorem countFlips_zero_of_head_zero (fuel : Nat) (p : Array UInt8)
    (h0 : 0 < p.size) (hz : p[0]'h0 = 0) :
    countFlips (fuel + 1) p = 0 := by
  simp [countFlips, countFlipsGo, h0, hz]

def advancePerm (n : Nat) : Nat → Array UInt8 → Array Nat → Nat → Bool × Array UInt8 × Array Nat
  | 0, p, cnt, _ => (false, p, cnt)
  | fuel + 1, p, cnt, r =>
    if r < n then
      let p1 := rotLeft p r
      if hrc : r < cnt.size then
        let c := cnt[r]'hrc - 1
        if c > 0 then
          (true, p1, cnt.set r c hrc)
        else
          advancePerm n fuel p1 (cnt.set r (r + 1) hrc) (r + 1)
      else
        (false, p1, cnt)
    else
      (false, p, cnt)

theorem advancePerm_size (n fuel : Nat) (p : Array UInt8) (cnt : Array Nat) (r : Nat) :
    (advancePerm n fuel p cnt r).2.1.size = p.size := by
  induction fuel generalizing p cnt r with
  | zero => rfl
  | succ fuel ih =>
    simp only [advancePerm]
    split
    · split
      · split
        · simp [rotLeft_size]
        · rw [ih, rotLeft_size]
      · simp [rotLeft_size]
    · rfl

def fkLoop (n flipFuel : Nat) : Nat → Array UInt8 → Array Nat → Nat → Int → Nat → Int × Nat
  | 0, _, _, _, checksum, maxFlips => (checksum, maxFlips)
  | rem + 1, p, cnt, permIdx, checksum, maxFlips =>
    let flips := countFlips flipFuel p
    let maxFlips1 := if flips > maxFlips then flips else maxFlips
    let checksum1 := if permIdx % 2 == 0 then checksum + (flips : Int) else checksum - (flips : Int)
    let (more, p1, cnt1) := advancePerm n (n + 1) p cnt 1
    if more then
      fkLoop n flipFuel rem p1 cnt1 (permIdx + 1) checksum1 maxFlips1
    else
      (checksum1, maxFlips1)

def fannkuch (n : Nat) : Int × Nat :=
  if n <= 1 then (0, 0)
  else
    let totalPerms := fact n
    let p0 : Array UInt8 := Array.ofFn (n := n) fun i => i.val.toUInt8
    let cnt0 : Array Nat := Array.ofFn (n := n) fun i => i.val + 1
    fkLoop n totalPerms totalPerms p0 cnt0 0 0 0

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 7
  let (checksum, maxFlips) := fannkuch n
  IO.println s!"{checksum}\nPfannkuchen({n}) = {maxFlips}"
