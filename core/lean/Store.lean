import KernelLift

namespace DispCore
open KernelTree KernelLift

/-- Logical views may alias. In particular a flat store has just one physical log. -/
inductive Bucket where
  | subst | memo | pred | eqs | facts
  deriving DecidableEq

structure SoundStore where
  empty : Tree
  read : Bucket → Tree → Tree
  push : Bucket → Tree → Tree → Tree
  shares : Bucket → Bucket → Bool
  clear : pair_fst_m empty = tFalse
  start : ∀ i, read i empty = Tree.leaf
  flag : ∀ i e l, pair_fst_m (push i e l) = pair_fst_m e
  prune_read : ∀ i e, read i (.fork tTrue (pair_snd_m e)) = read i e
  self : ∀ i, shares i i = true
  update : ∀ i j e l, read j (push i e l) =
    if shares i j then Tree.fork l (read j e) else read j e

def flatStore : SoundStore where
  empty := .fork tFalse .leaf
  read _ := pair_snd_m
  push _ e l := .fork (pair_fst_m e) (.fork l (pair_snd_m e))
  shares _ _ := true
  clear := rfl
  start _ := rfl
  flag _ _ _ := rfl
  prune_read _ _ := rfl
  self _ := rfl
  update _ _ _ _ := rfl

-- Paths through the right-nested record. The last field occupies the tail.
private def index : Bucket → Nat
  | .subst => 1 | .memo => 2 | .pred => 3 | .eqs => 4 | .facts => 5

private def tail : Nat → Tree → Tree
  | 0, e => e
  | n+1, e => tail n (pair_snd_m e)

private def put : Nat → Tree → Tree → Tree
  | 0, _, x => x
  | n+1, e, x => .fork (pair_fst_m e) (put n (pair_snd_m e) x)

private def field (i : Bucket) (e : Tree) :=
  let xs := tail (index i) e
  if i = .facts then xs else pair_fst_m xs

def bucketStore : SoundStore where
  empty := .fork tFalse (.fork .leaf (.fork .leaf (.fork .leaf (.fork .leaf .leaf))))
  read := field
  push i e l :=
    let xs := Tree.fork l (field i e)
    put (index i) e (if i = .facts then xs else .fork xs (tail (index i + 1) e))
  shares i j := decide (i = j)
  clear := rfl
  start i := by cases i <;> rfl
  flag i _ _ := by cases i <;> rfl
  prune_read i _ := by cases i <;> rfl
  self i := by cases i <;> rfl
  update i j _ _ := by cases i <;> cases j <;> rfl

-- The exported initial value selects the specialization. Definitional equality
-- checks every actual read and update in the lifted checker against this model.
abbrev activeStore := match pair_snd_m t_empty_env with
  | Tree.leaf => flatStore
  | _ => bucketStore

-- Give generalize a single spelling for the compiled substitution projection.
macro "fold_subst " e:ident : tactic =>
  `(tactic| first
    | rw [show pair_fst_m (pair_snd_m $e) = activeStore.read .subst $e from rfl]
    | rw [show pair_snd_m $e = activeStore.read .subst $e from rfl])

namespace SoundStore
def log (keep : Tree → Bool) : Tree → Tree
  | .fork l xs => if keep (pair_fst_m l) then .fork l (log keep xs) else log keep xs
  | xs => xs

variable (s : SoundStore) (i j : Bucket) (e l : Tree) (keep : Tree → Bool)

theorem empty_log : log keep (s.read i s.empty) = Tree.leaf := by rw [s.start]; rfl

theorem hit (h : keep (pair_fst_m l) = true) :
    log keep (s.read i (s.push i e l)) = Tree.fork l (log keep (s.read i e)) := by
  simp only [s.update, s.self, ite_true, log, h]

theorem frame (h : keep (pair_fst_m l) = false) :
    log keep (s.read j (s.push i e l)) = log keep (s.read j e) := by
  rw [s.update]
  split <;> simp [log, h]

def matchesTag (tag other : Tree) : Bool :=
  match tree_eq_m other tag with
  | .leaf => true
  | _ => false

-- The actual lifted readers factor through the logical log. The first reads
-- the newest binding. The second still sees shadowed values.
theorem readers (xs tag k v : Tree) :
    env_lookup_tagged_m (log (matchesTag tag) xs) tag k = env_lookup_tagged_m xs tag k ∧
    env_has_pair_m (log (matchesTag tag) xs) tag k v = env_has_pair_m xs tag k v := by
  induction xs with
  | leaf | stem => exact ⟨rfl, rfl⟩
  | fork l _ _ ih =>
    cases h : tree_eq_m (pair_fst_m l) tag <;>
      simp only [log, matchesTag, h, ite_true, Bool.false_eq_true, ite_false,
        env_lookup_tagged_m, env_has_pair_m, ih.1, ih.2, selT, and_self]

/-- Each tag has a home view. The physical logs need not agree on other tags. -/
inductive SameHistory (s t : SoundStore) (home : Tree → Bucket) : Tree → Tree → Prop where
  | empty : SameHistory s t home s.empty t.empty
  | prune {x y} (h : SameHistory s t home x y) :
    SameHistory s t home (.fork tTrue (pair_snd_m x)) (.fork tTrue (pair_snd_m y))
  | push {x y} (h : SameHistory s t home x y) (l : Tree) :
    SameHistory s t home (s.push (home (pair_fst_m l)) x l) (t.push (home (pair_fst_m l)) y l)

theorem SameHistory.project {s t : SoundStore} {home x y} (h : SameHistory s t home x y)
    (keep : Tree → Bool) (i : Bucket) (route : ∀ k, keep k = true → home k = i) :
    log keep (s.read i x) = log keep (t.read i y) := by
  induction h with
  | empty => rw [empty_log, empty_log]
  | prune _ ih => rw [s.prune_read, t.prune_read, ih]
  | push _ l ih =>
    cases k : keep (pair_fst_m l) with
    | false => rw [frame _ _ _ _ _ _ k, frame _ _ _ _ _ _ k, ih]
    | true => rw [route _ k, hit _ _ _ _ _ k, hit _ _ _ _ _ k, ih]

end SoundStore
end DispCore
