import Replay
import FlatLift

namespace DispCore.Paired
open KernelTree KernelLift SoundStore

set_option maxRecDepth 100000
set_option maxHeartbeats 4000000

def flat : Replay flatStore where
  root := FlatTree.t_check_cert
  check := FlatLift.check_cert_m
  deps row e := FlatLift.cert_walk_m (.stem (.fork row e))
  ingest := FlatLift.Ty_assume_verified_m
  handler := FlatLift.dispatch_row_c1
  partialHandler := FlatLift.dispatch_row_c2
  dispatch := FlatLift.dispatch_row_m
  computes := FlatLift.check_cert_l1
  node c := by
    rcases c with _ | _ | ⟨_, _ | _ | ⟨_, _ | _ | ⟨_, _ | _ | _⟩⟩⟩ <;> rfl
  imports _ _ ds := by cases ds <;> rw [FlatLift.cert_walk_m, FlatLift.cert_walk_th_m] <;> rfl

abbrev E := Related bucketStore flatStore
abbrev V := @Eq Tree
abbrev Rel := Tree → Tree → Prop

inductive P (R S : Rel) : Rel where
 | mk {a b c d} (x : R a b) (y : S c d) : P R S (.fork a c) (.fork b d)

variable {R S : Rel} {x y a b c d e f : Tree}

theorem first (h : P R S x y) : R (pair_fst_m x) (pair_fst_m y) := by cases h; assumption
theorem second (h : P R S x y) : S (pair_snd_m x) (pair_snd_m y) := by cases h; assumption
theorem pack (h : R x y) (i : S a b) : P R S (.fork x a) (.fork y b) := .mk h i
theorem pick (h : V x y) (i : R a b) (j : R c d) : R (selT x a c) (selT y b d) := by
  cases h; cases x <;> assumption

theorem same (z : Tree) : V z z := rfl
theorem lift1 (g : Tree → Tree) (h : V x y) : V (g x) (g y) := by cases h; rfl
theorem lift2 (g : Tree → Tree → Tree) (h : V x y) (i : V a b) : V (g x a) (g y b) := by
  cases h; cases i; rfl
theorem lift3 (g : Tree → Tree → Tree → Tree) (h : V x y) (i : V a b) (j : V c d) :
    V (g x a c) (g y b d) := by cases h; cases i; cases j; rfl
theorem lift4 (g : Tree → Tree → Tree → Tree → Tree) (h : V x y) (i : V a b) (j : V c d) (k : V e f) :
    V (g x a c e) (g y b d f) := by cases h; cases i; cases j; cases k; rfl

theorem readFlag (h : E x y) : V (pair_fst_m x) (pair_fst_m y) :=
  (store_observations h .leaf .leaf .leaf .leaf .leaf).1

theorem recordEntry (h : E x y) (i : V a b) :
    E (bucketStore.push (historyBucket (pair_fst_m a)) x a) (flatStore.push .facts y b) := by
  cases i; exact SameHistory.push h a

theorem prune (h : E x y) : E (.fork .leaf (pair_snd_m x)) (.fork .leaf (pair_snd_m y)) := .prune h
theorem resolve (h : E x y) (i : V a b) :
    V (resolve_head_m (bucketStore.read .subst x) a) (resolve_head_m (pair_snd_m y) b) := by
  cases i; exact (store_observations h .leaf .leaf a .leaf .leaf).2.2.2.2.1
theorem deep (h : E x y) (i : V a b) :
    V (deep_resolve_m (bucketStore.read .subst x) a) (deep_resolve_m (pair_snd_m y) b) := by
  cases i; exact (store_observations h .leaf .leaf a .leaf .leaf).2.2.2.2.2
theorem lookup (h : E x y) (i : V a b) (j : V c d) :
    V (env_lookup_tagged_m (bucketStore.read (historyBucket a) x) a c)
      (env_lookup_tagged_m (pair_snd_m y) b d) := by
  cases i; cases j; exact (store_observations h a c .leaf .leaf .leaf).2.2.1
theorem hasPair (h : E x y) (i : V a b) (j : V c d) (k : V e f) :
    V (env_has_pair_m (bucketStore.read (historyBucket a) x) a c e)
      (env_has_pair_m (pair_snd_m y) b d f) := by
  cases i; cases j; cases k; exact (store_observations h a c e .leaf .leaf).2.2.2.1

private theorem flatMemo (z g u xs : Tree) :
    memoWith (storeEq flatStore z) g u xs = FlatLift.env_lookup_memo_m xs z g u := by
  induction xs with
  | leaf | stem => rfl
  | fork _ _ _ ih => rw [memoWith, FlatLift.env_lookup_memo_m, ih]; rfl

private theorem flatStep (z inv m : Tree) : storeStep flatStore z inv m = FlatLift.m_step_env_m z inv m := by
  simp only [storeStep, flatMemo]
  rfl

theorem step (h : E x y) (i : V a b) (j : V c d) :
    V (m_step_env_m x a c) (FlatLift.m_step_env_m y b d) := by
  cases i; cases j
  rw [← step_specialization, ← flatStep]
  exact history_step h _ _

theorem compare (h : E x y) (i : V a b) (j : V c d) :
    V (check_eq_go_m x a c) (FlatLift.check_eq_go_m y b d) := by
  cases i; cases j; exact history_eq h a c

private theorem flatAnc (z g u xs : Tree) :
    ancestors flatStore z g u xs = FlatLift.valid_ancestors_m xs z g u := by
  induction xs with
  | leaf | stem => rfl
  | fork _ _ _ ih => rw [ancestors, FlatLift.valid_ancestors_m, ih]; rfl

theorem anc (h : E x y) (i : V a b) (j : V c d) :
    E (valid_ancestors_m (bucketStore.read .facts x) x a c)
      (FlatLift.valid_ancestors_m (pair_snd_m y) y b d) := by
  cases i; cases j
  rw [← ancestors_specialization, ← flatAnc]
  exact history_ancestors h a c

theorem dirty (h : E x y) :
    bucketStore.read .subst x = FlatLift.project_changes_m (pair_snd_m y) tTrue ∧
    bucketStore.read .eqs x = FlatLift.project_changes_m (pair_snd_m y) tFalse := by
  induction h with
  | empty => exact ⟨rfl,rfl⟩
  | prune _ ih => exact ih
  | @push x y _ l ih =>
    change bucketStore.read .subst _ = FlatLift.project_changes_m (.fork l (pair_snd_m y)) tTrue ∧
           bucketStore.read .eqs _ = FlatLift.project_changes_m (.fork l (pair_snd_m y)) tFalse
    rw [bucketStore.update, bucketStore.update, FlatLift.project_changes_m, FlatLift.project_changes_m,
        ← ih.1, ← ih.2]
    simp only [FlatLift.pair_fst_m, FlatLift.tree_eq_m]
    generalize pair_fst_m l = tag
    by_cases i : tag = natToTree 1
    · subst tag; exact ⟨rfl,rfl⟩
    by_cases j : tag = natToTree 2
    · subst tag; exact ⟨rfl,rfl⟩
    by_cases k : tag = natToTree 10
    · subst tag; exact ⟨rfl,rfl⟩
    have miss (v : Tree) (ne : tag ≠ v) : tree_eq_m tag v = tFalse :=
      (tree_eq_bool tag v).resolve_left (fun e => ne (tree_eq_inv tag v e))
    change _ = selT (selT tTrue (tree_eq_m tag (natToTree 1))
      (selT (tree_eq_m tag (natToTree 2)) tTrue (tree_eq_m tag (natToTree 10)))) _ _ ∧
      _ = selT (selT tFalse (tree_eq_m tag (natToTree 1))
      (selT (tree_eq_m tag (natToTree 2)) tTrue (tree_eq_m tag (natToTree 10)))) _ _
    simp only [historyBucket, matchesTag, miss _ i, miss _ j, miss _ k]
    cases tree_eq_m tag (natToTree 9) <;> cases tree_eq_m tag (natToTree 3) <;> exact ⟨rfl,rfl⟩

local notation "N7" => (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.leaf))))))))

theorem univ (h : E x y) (i : V a b) (j : V c d) :
    V (env_has_univ_le_m (bucketStore.read .facts x) a c)
      (env_has_univ_le_m (pair_snd_m y) b d) := by
  cases i; cases j
  induction h with
  | empty => rfl
  | prune _ ih => exact ih
  | @push x y _ l ih =>
    change _ = env_has_univ_le_m (.fork l (pair_snd_m y)) a c
    rw [bucketStore.update, env_has_univ_le_m, ← ih]
    cases eq : tree_eq_m (pair_fst_m l) N7 with
    | leaf =>
      rw [tree_eq_inv _ _ eq]
      change env_has_univ_le_m (.fork l _) a c = _
      rw [env_has_univ_le_m, eq]
    | stem | fork =>
      split
      · rw [env_has_univ_le_m, eq]
      · rfl

abbrev C := P E V
abbrev F := P C V
abbrev Callback (R S : Rel) (g g' : Tree → Tree) := ∀ {u v}, R u v → S (g u) (g' v)

theorem splitInput
    (scan : ∀ {l r}, V l r → ∀ {u v}, C u v → ∀ {a b}, E a b →
      E (Ops_split_facts_m l u a) (FlatLift.Ops_split_facts_m r v b))
    (h : E x y) (i : C a b) (j : E c d) :
    E (Ops_split_facts_m (bucketStore.read .facts x) a c)
      (FlatLift.Ops_split_facts_m (pair_snd_m y) b d) := by
  cases i with
  | mk he hn =>
    rw [history_split_input h]
    exact scan (same _) (pack he hn) j

theorem useHandler {g g'} (h : Agree bucketStore flatStore g g') : Callback F V g g' := by
  intro u v s
  cases s with
  | mk hc ht =>
    cases hc with
    | mk he hn => cases hn; cases ht; exact h _ _ he _ _

theorem call {g g'} (h : Callback R S g g') (i : R x y) : S (g x) (g' y) := h i

theorem substLog (h : E x y) :
    V (bucketStore.read .subst x) (FlatLift.project_changes_m (pair_snd_m y) tTrue) := (dirty h).1
theorem eqLog (h : E x y) :
    V (bucketStore.read .eqs x) (FlatLift.project_changes_m (pair_snd_m y) tFalse) := (dirty h).2

end DispCore.Paired
