import Proofs

namespace DispCore
open KernelTree KernelLift SoundStore

def historyBucket (k : Tree) : Bucket :=
  if matchesTag (natToTree 1) k then .subst
  else if matchesTag (natToTree 9) k then .memo
  else if matchesTag (natToTree 3) k then .pred
  else if matchesTag (natToTree 2) k || matchesTag (natToTree 10) k then .eqs
  else .facts

abbrev Related := fun s t => SameHistory s t historyBucket

-- Separate the two reads from the judgement they implement.
def storeEq (s : SoundStore) (e a b : Tree) :=
  selT (tree_eq_m a b) .leaf
    (compare_val_m (deep_resolve_m (s.read .subst e) a) (.stem .leaf)
      (s.read .eqs e) (deep_resolve_m (s.read .subst e) b))

def memoWith (eq : Tree → Tree → Tree) (f x : Tree) : Tree → Tree
  | .fork l rest =>
    let k := pair_fst_m (pair_snd_m l)
    selT (selT (tree_eq_m (pair_fst_m l) (natToTree 9))
      (selT (tree_eq_m (eq (pair_fst_m k) f) .leaf)
        (tree_eq_m (eq (pair_snd_m k) x) .leaf) (.stem .leaf)) (.stem .leaf))
      (.stem (pair_snd_m (pair_snd_m l))) (memoWith eq f x rest)
  | _ => .leaf

theorem memo_specialization (e f x xs : Tree) :
    memoWith (storeEq activeStore e) f x xs = env_lookup_memo_m xs e f x := by
  induction xs with
  | leaf | stem => rfl
  | fork _ _ _ ih => rw [memoWith, env_lookup_memo_m, ih]; rfl

variable {s t : SoundStore} {x y : Tree}

private theorem compare_heads (h : Related s t x y) (a b : Tree) :
    compare_head_m (s.read .eqs x) a b = compare_head_m (t.read .eqs y) a b := by
  have sym (tag : Tree) (atEq : historyBucket tag = .eqs) :
      env_has_sym_m (s.read .eqs x) tag a b = env_has_sym_m (t.read .eqs y) tag a b := by
    have pair := fun u v => (store_observations h tag u v .leaf .leaf).2.2.2.1
    rw [atEq] at pair
    rw [env_has_sym_m, env_has_sym_m, pair, pair]
  unfold compare_head_m
  rw [sym (.fork .leaf (.fork .leaf .leaf)) rfl, sym (natToTree 10) rfl]

private theorem compare_values (h : Related s t x y) (a boxed b : Tree) :
    compare_val_m a boxed (s.read .eqs x) b = compare_val_m a boxed (t.read .eqs y) b := by
  induction a using payloadInd generalizing boxed b with
  | leaf => simp only [compare_val_m, compare_heads h]
  | stem _ ih => rw [compare_val_m, compare_val_m]; simp only [compare_heads h, ih]
  | fork l r il ir iu iw =>
    rw [compare_val_m, compare_val_m]
    cases r <;> simp only [triT, id] at iu iw <;>
      simp only [compare_heads h, il, ir, iu, iw]

theorem history_eq (h : Related s t x y) (a b : Tree) : storeEq s x a b = storeEq t y a b := by
  have deep (z) : deep_resolve_m (s.read .subst x) z = deep_resolve_m (t.read .subst y) z :=
    (store_observations h .leaf .leaf z .leaf .leaf).2.2.2.2.2
  unfold storeEq
  rw [deep, deep, compare_values h]

private theorem memo_project (eq : Tree → Tree → Tree) (f a xs : Tree) :
    memoWith eq f a (log (matchesTag (natToTree 9)) xs) = memoWith eq f a xs := by
  induction xs with
  | leaf | stem => rfl
  | fork l _ _ ih =>
    cases e : tree_eq_m (pair_fst_m l) (natToTree 9) <;>
      simp only [log, matchesTag, e, ite_true, Bool.false_eq_true, ite_false, memoWith, ih, selT]

theorem history_memo (h : Related s t x y) (f a : Tree) :
    memoWith (storeEq s x) f a (s.read .memo x) =
    memoWith (storeEq t y) f a (t.read .memo y) := by
  have proj := h.project (matchesTag (natToTree 9)) .memo (by
    intro k e
    unfold matchesTag at e
    split at e
    · rw [tree_eq_inv k (natToTree 9) (by assumption)]; rfl
    · contradiction)
  rw [← memo_project, proj, memo_project]
  generalize t.read .memo y = xs
  induction xs with
  | leaf | stem => rfl
  | fork _ _ _ ih => simp only [memoWith, history_eq h, ih]

local notation "N2" => Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)
local notation "N4" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))
local notation "N8" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))
local notation "N1" => Tree.fork Tree.leaf Tree.leaf
local notation "N3" => Tree.fork Tree.leaf N2

-- One model for both physical layouts. The specialization proof checks every
-- branch against the lifted machine, including its behavior on malformed states.
def storeStep (s : SoundStore) (e inv m : Tree) : Tree :=
  let resolve := resolve_head_m (s.read .subst e)
  let f := resolve (pair_fst_m (pair_snd_m m))
  let a := resolve (pair_fst_m (pair_snd_m (pair_snd_m m)))
  let st := pair_snd_m (pair_snd_m (pair_snd_m m))
  let deliver := m_deliver_go_m st inv
  let stuck := fun g => Tree.fork N2 (.fork g (.fork a st))
  let memo := memoWith (storeEq s e) f a (s.read .memo e)
  let lhs := selT (v_is_eq1_m f) (pair_snd_m f) tFalse
  let eq := storeEq s e lhs a
  let fallback := selT (selT inv (selT (is_fix_val_m f) (v_is_sym_m a) tFalse) tFalse)
    (stuck f) (m_step_core_go_m inv f a st)
  let compare := selT (tree_eq_m eq .leaf) (deliver tFalse)
    (selT (tree_eq_m eq N1) (deliver (.stem tFalse)) (stuck (.fork N3 lhs)))
  selT (selT (is_fork_m m) (tree_eq_m (pair_fst_m m) N1) tFalse)
    (selT (is_stem_m memo) (deliver (.fork N2 (pair_fst_m memo)))
    (selT (env_has_pair_m (s.read .pred e) N3 a f) (deliver tFalse)
    (selT (tree_eq_m f (.stem t_id_comb)) (deliver a)
    (selT (selT (tree_eq_m f (.stem t_Tree)) (is_stem_m a) tFalse) (deliver tFalse)
    (selT (tree_eq_m f (.stem t_tree_eq)) (deliver (.fork N3 a))
    (selT (returns_bool_m .leaf f) compare fallback)))))) m

theorem step_specialization (e inv m : Tree) :
    storeStep activeStore e inv m = m_step_env_m e inv m := by
  simp only [storeStep, memo_specialization]
  rfl

theorem history_step (h : Related s t x y) (inv m : Tree) :
    storeStep s x inv m = storeStep t y inv m := by
  have head (a) : resolve_head_m (s.read .subst x) a = resolve_head_m (t.read .subst y) a :=
    (store_observations h .leaf .leaf a .leaf .leaf).2.2.2.2.1
  have pred (a f) : env_has_pair_m (s.read .pred x) N3 a f = env_has_pair_m (t.read .pred y) N3 a f :=
    (store_observations h N3 a f .leaf .leaf).2.2.2.1
  simp only [storeStep, head, pred, history_memo h, history_eq h]

def storeSteps (s : SoundStore) (e inv : Tree) : Tree → Tree → Tree
  | .leaf, m => m
  | .stem n, m | .fork _ n, m =>
    selT (tree_eq_m (pair_fst_m m) N1) (storeSteps s e inv n (storeStep s e inv m)) m

theorem steps_specialization (e inv n m : Tree) :
    storeSteps activeStore e inv n m = m_steps_env_go_m n e inv m := by
  induction n generalizing m <;> simp only [storeSteps, m_steps_env_go_m, step_specialization, *]

theorem history_steps (h : Related s t x y) (inv n m : Tree) :
    storeSteps s x inv n m = storeSteps t y inv n m := by
  induction n generalizing m <;> simp only [storeSteps, history_step h, *]

#print axioms step_specialization
#print axioms history_step
#print axioms steps_specialization
#print axioms history_steps


private theorem project_tag (h : Related s t x y) (tag : Tree) (i : Bucket)
    (route : historyBucket tag = i) :
    log (matchesTag tag) (s.read i x) = log (matchesTag tag) (t.read i y) := by
  apply h.project
  intro k e
  unfold matchesTag at e
  split at e
  · rw [tree_eq_inv k tag (by assumption), route]
  · contradiction

private theorem split_log (xs e n before : Tree) :
    Ops_split_facts_m (log (matchesTag N8) xs) (.fork e n) before =
    Ops_split_facts_m xs (.fork e n) before := by
  induction xs generalizing e n with
  | leaf | stem => rfl
  | fork l xs _ ih =>
    have has := fun k v => (readers xs N8 k v).2
    cases tag : tree_eq_m (pair_fst_m l) N8 <;>
      simp only [log, matchesTag, tag, ite_true, Bool.false_eq_true, ite_false,
        Ops_split_facts_m, has, selT]
    all_goals exact ih _ _

-- Order and duplicate suppression are preserved even as the scan changes its context.
theorem history_split_input (h : Related s t x y) (e n before : Tree) :
    Ops_split_facts_m (s.read .facts x) (.fork e n) before =
    Ops_split_facts_m (t.read .facts y) (.fork e n) before := by
  rw [← split_log, project_tag h N8 .facts rfl, split_log]

def ancestors (s : SoundStore) (e a u : Tree) : Tree → Tree
  | .fork l rest =>
    let prev := ancestors s e a u rest
    let deep := deep_resolve_m (s.read .subst e)
    let data := pair_snd_m l
    selT (selT (tree_eq_m (pair_fst_m l) N4)
      (v_strict_subterm_m (deep a) (deep (pair_snd_m data))) (.stem .leaf))
      (s.push .facts prev (.fork N4 (.fork (pair_fst_m data) (.fork N2 u)))) prev
  | _ => e

theorem ancestors_specialization (e a u xs : Tree) :
    ancestors activeStore e a u xs = valid_ancestors_m xs e a u := by
  induction xs with
  | leaf | stem => rfl
  | fork _ _ _ ih => rw [ancestors, valid_ancestors_m, ih]; rfl

private theorem ancestors_log (s : SoundStore) (e a u xs : Tree) :
    ancestors s e a u (log (matchesTag N4) xs) = ancestors s e a u xs := by
  induction xs with
  | leaf | stem => rfl
  | fork l _ _ ih =>
    cases tag : tree_eq_m (pair_fst_m l) N4 <;>
      simp only [log, matchesTag, tag, ite_true, Bool.false_eq_true, ite_false, ancestors, ih, selT]

theorem history_ancestors (h : Related s t x y) (a u : Tree) :
    Related s t (ancestors s x a u (s.read .facts x)) (ancestors t y a u (t.read .facts y)) := by
  rw [← ancestors_log, project_tag h N4 .facts rfl, ancestors_log]
  have deep (z) : deep_resolve_m (s.read .subst x) z = deep_resolve_m (t.read .subst y) z :=
    (store_observations h .leaf .leaf z .leaf .leaf).2.2.2.2.2
  generalize t.read .facts y = xs
  induction xs with
  | leaf | stem => exact h
  | fork l xs _ ih =>
    simp only [ancestors, deep]
    have push := SameHistory.push ih (.fork N4 (.fork (pair_fst_m (pair_snd_m l)) (.fork N2 u)))
    cases selT (tree_eq_m (pair_fst_m l) N4)
      (v_strict_subterm_m (deep_resolve_m (t.read .subst y) a)
        (deep_resolve_m (t.read .subst y) (pair_snd_m (pair_snd_m l)))) (.stem .leaf)
    · exact push
    all_goals exact ih

#print axioms history_split_input
#print axioms ancestors_specialization
#print axioms history_ancestors

#print axioms memo_specialization
#print axioms history_eq
#print axioms history_memo

end DispCore
