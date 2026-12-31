@[inline] def mix64 (x0 : UInt64) : UInt64 :=
  let x := (x0 ^^^ (x0 >>> 30)) * 0xBF58476D1CE4E5B9
  let x := (x ^^^ (x >>> 27)) * 0x94D049BB133111EB
  x ^^^ (x >>> 31)

@[inline] def nodeHash (lh rh : UInt64) : UInt64 :=
  let rot := (rh <<< 17) ||| (rh >>> 47)
  mix64 (lh ^^^ rot ^^^ 0xD1B54A32D192ED03)

inductive MNode where
  | leaf (h : UInt64)
  | branch (h : UInt64) (l r : MNode)

@[inline] def MNode.hash : MNode → UInt64
  | .leaf h => h
  | .branch h _ _ => h

def MNode.depth : MNode → Nat
  | .leaf _ => 0
  | .branch _ l r => 1 + max l.depth r.depth

def MNode.nodeCount : MNode → Nat
  | .leaf _ => 1
  | .branch _ l r => 1 + l.nodeCount + r.nodeCount

def MNode.leafCount : MNode → Nat
  | .leaf _ => 1
  | .branch _ l r => l.leafCount + r.leafCount

def buildTree : Nat → UInt64 → MNode
  | 0, idx => .leaf (mix64 (idx ^^^ 0x9E3779B97F4A7C15))
  | d + 1, idx =>
    let l := buildTree d (idx <<< 1)
    let r := buildTree d ((idx <<< 1) ||| 1)
    .branch (nodeHash l.hash r.hash) l r

def verifyTree : MNode → Nat
  | .leaf _ => 1
  | .branch h l r =>
    if h == nodeHash l.hash r.hash then
      let lc := verifyTree l
      if lc == 0 then 0
      else
        let rc := verifyTree r
        if rc == 0 then 0 else 1 + lc + rc
    else 0

theorem nodeHash_deterministic (lh1 lh2 rh1 rh2 : UInt64)
    (hl : lh1 = lh2) (hr : rh1 = rh2) :
    nodeHash lh1 rh1 = nodeHash lh2 rh2 := by
  subst hl
  subst hr
  rfl

theorem MNode.depth_buildTree (d : Nat) :
    ∀ idx : UInt64, (buildTree d idx).depth = d := by
  induction d with
  | zero =>
    intro idx
    rfl
  | succ d ih =>
    intro idx
    simp only [buildTree, MNode.depth, ih]
    omega

theorem MNode.leafCount_buildTree (d : Nat) :
    ∀ idx : UInt64, (buildTree d idx).leafCount = 2 ^ d := by
  induction d with
  | zero =>
    intro idx
    rfl
  | succ d ih =>
    intro idx
    simp only [buildTree, MNode.leafCount, ih]
    rw [Nat.pow_succ]
    omega

theorem MNode.nodeCount_buildTree_plus_one (d : Nat) :
    ∀ idx : UInt64, (buildTree d idx).nodeCount + 1 = 2 ^ (d + 1) := by
  induction d with
  | zero =>
    intro idx
    rfl
  | succ d ih =>
    intro idx
    simp only [buildTree, MNode.nodeCount]
    have hl := ih (idx <<< 1)
    have hr := ih ((idx <<< 1) ||| 1)
    rw [Nat.pow_succ]
    omega

theorem MNode.nodeCount_buildTree (d : Nat) (idx : UInt64) :
    (buildTree d idx).nodeCount = 2 ^ (d + 1) - 1 := by
  have h := MNode.nodeCount_buildTree_plus_one d idx
  omega

theorem verifyTree_buildTree_plus_one (d : Nat) :
    ∀ idx : UInt64, verifyTree (buildTree d idx) + 1 = 2 ^ (d + 1) := by
  induction d with
  | zero =>
    intro idx
    rfl
  | succ d ih =>
    intro idx
    simp only [buildTree, verifyTree, beq_self_eq_true, ↓reduceIte]
    have hl := ih (idx <<< 1)
    have hr := ih ((idx <<< 1) ||| 1)
    have hpow : 0 < 2 ^ (d + 1) := Nat.pow_pos (by decide)
    have hlc_pos : verifyTree (buildTree d (idx <<< 1)) ≠ 0 := by omega
    have hrc_pos : verifyTree (buildTree d ((idx <<< 1) ||| 1)) ≠ 0 := by omega
    have hlc_beq : (verifyTree (buildTree d (idx <<< 1)) == 0) = false :=
      beq_false_of_ne hlc_pos
    have hrc_beq : (verifyTree (buildTree d ((idx <<< 1) ||| 1)) == 0) = false :=
      beq_false_of_ne hrc_pos
    rw [hlc_beq, hrc_beq]
    simp only [Bool.false_eq_true, ↓reduceIte]
    rw [Nat.pow_succ]
    omega

theorem verifyTree_buildTree (d : Nat) (idx : UInt64) :
    verifyTree (buildTree d idx) = 2 ^ (d + 1) - 1 := by
  have h := verifyTree_buildTree_plus_one d idx
  omega

theorem verifyTree_buildTree_pos (d : Nat) (idx : UInt64) :
    0 < verifyTree (buildTree d idx) := by
  have h := verifyTree_buildTree_plus_one d idx
  have hpow : 2 ≤ 2 ^ (d + 1) := by
    rw [Nat.pow_succ]
    have hp : 1 ≤ 2 ^ d := Nat.pow_pos (by decide)
    omega
  omega

def hexDigit (n : Nat) : UInt8 :=
  if n < 10 then (48 + n).toUInt8 else (87 + n).toUInt8

def toHex16 (v : UInt64) : String :=
  let bytes := ByteArray.mk <| Array.ofFn (n := 16) fun i =>
    let shift : UInt64 := (60 - i.val * 4).toUInt64
    let nib := ((v >>> shift) &&& 0xF).toNat
    hexDigit nib
  String.fromUTF8! bytes

def main (args : List String) : IO Unit := do
  let d : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 10
  let root := buildTree d 0
  let verified := verifyTree root
  IO.println s!"{toHex16 root.hash} {verified}"
