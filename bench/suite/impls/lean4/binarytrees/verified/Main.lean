inductive BinTree where
  | leaf : BinTree
  | node : UInt32 → BinTree → BinTree → BinTree

def makeTree : Nat → UInt32 → BinTree
  | 0, _ => .leaf
  | d + 1, tag =>
    let l := makeTree d (tag * 2 + 1)
    let r := makeTree d (tag * 2 + 2)
    .node tag l r

def checkTree : BinTree → Nat
  | .leaf => 1
  | .node _ l r => 1 + checkTree l + checkTree r

def treeDepth : BinTree → Nat
  | .leaf => 0
  | .node _ l r => 1 + max (treeDepth l) (treeDepth r)

def minDepth : Nat := 4

def maxDepthOf (n : Nat) : Nat :=
  if minDepth + 2 > n then minDepth + 2 else n

theorem checkTree_pos (t : BinTree) : 1 ≤ checkTree t := by
  cases t with
  | leaf => exact Nat.le_refl 1
  | node _ l r =>
    simp only [checkTree]
    omega

theorem checkTree_step (d : Nat) (tag : UInt32) :
    checkTree (makeTree (d + 1) tag) =
      1 + checkTree (makeTree d (tag * 2 + 1)) + checkTree (makeTree d (tag * 2 + 2)) :=
  rfl

theorem checkTree_makeTree_plus_one (d : Nat) :
    ∀ tag : UInt32, checkTree (makeTree d tag) + 1 = 2 ^ (d + 1) := by
  induction d with
  | zero =>
    intro tag
    rfl
  | succ d ih =>
    intro tag
    simp only [makeTree, checkTree]
    have hl := ih (tag * 2 + 1)
    have hr := ih (tag * 2 + 2)
    rw [Nat.pow_succ]
    omega

theorem checkTree_makeTree (d : Nat) (tag : UInt32) :
    checkTree (makeTree d tag) = 2 ^ (d + 1) - 1 := by
  have h := checkTree_makeTree_plus_one d tag
  omega

theorem treeDepth_makeTree (d : Nat) :
    ∀ tag : UInt32, treeDepth (makeTree d tag) = d := by
  induction d with
  | zero =>
    intro tag
    rfl
  | succ d ih =>
    intro tag
    simp only [makeTree, treeDepth, ih]
    omega

theorem maxDepthOf_ge_six (n : Nat) : 6 ≤ maxDepthOf n := by
  unfold maxDepthOf minDepth
  split <;> omega

def sumTreesLoop : Nat → Nat → Nat → Nat → Nat
  | 0, _, _, acc => acc
  | k + 1, d, i, acc =>
    let t := makeTree d i.toUInt32
    sumTreesLoop k d (i + 1) (acc + checkTree t)

theorem sumTreesLoop_eq (k d i acc : Nat) :
    sumTreesLoop k d i acc = acc + k * (2 ^ (d + 1) - 1) := by
  induction k generalizing i acc with
  | zero => simp [sumTreesLoop]
  | succ k ih =>
    simp only [sumTreesLoop, checkTree_makeTree, ih]
    rw [Nat.succ_mul]
    omega

def depthLoop (maxDepth depth : Nat) : IO Unit := do
  if depth <= maxDepth then
    let iterations : Nat := 1 <<< (maxDepth - depth + minDepth)
    let total := sumTreesLoop iterations depth 0 0
    IO.println s!"{iterations}\t trees of depth {depth}\t check: {total}"
    depthLoop maxDepth (depth + 2)
termination_by maxDepth + 2 - depth

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 10
  let maxDepth := maxDepthOf n
  let stretchDepth := maxDepth + 1
  let stretchCheck := checkTree (makeTree stretchDepth 0)
  IO.println s!"stretch tree of depth {stretchDepth}\t check: {stretchCheck}"
  let longLived := makeTree maxDepth 1
  depthLoop maxDepth minDepth
  IO.println s!"long lived tree of depth {maxDepth}\t check: {checkTree longLived}"
