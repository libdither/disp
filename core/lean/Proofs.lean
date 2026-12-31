/-
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Proofs of `BSpec` (Lean 4)
  ====================================================================================
  Every statement of `Spec.lean`, proved with zero `sorry` and zero axioms
  beyond Lean's `propext` / `Quot.sound`.
-/
import Tree
import KernelTree
import Lift
import KernelLift
import Spec
import Sem
import Model
import Sound

namespace DispCore
open KernelTree KernelLift Effects

-- ================================================================
-- 2. Valid Handler Stacks
-- ================================================================

theorem valid_row (row : Tree) : RowHandler (dispatch_row_c1 row) :=
  ⟨row, dispatch_row_l1 row⟩

theorem valid_H_FULL : RowHandler t_H_FULL := valid_row t_ROW_FULL

theorem valid_stacks_proved :
    RowHandler KernelTree.t_H_PURE ∧
    RowHandler KernelTree.t_H_BASE ∧
    RowHandler KernelTree.t_H_IND ∧
    RowHandler KernelTree.t_H_DATA ∧
    RowHandler KernelTree.t_H_ELIM ∧
    RowHandler KernelTree.t_H_FULL ∧
    RowHandler KernelTree.t_H_HYBRID ∧
    RowHandler KernelTree.t_H_INTENSIONAL ∧
    (∀ row h, EvalsTo KernelTree.t_dispatch_row row h → RowHandler h) := by
  exact ⟨valid_row t_ROW_PURE, valid_row t_ROW_BASE, valid_row t_ROW_IND, valid_row t_ROW_DATA,
    valid_row t_ROW_ELIM, valid_H_FULL, valid_row t_ROW_HYBRID, valid_row t_ROW_INTENSIONAL,
    fun row _ h => ⟨row, h⟩⟩

-- ================================================================
-- 3. `check_eff` Evaluation Bridge & Compositional Soundness
-- ================================================================

theorem check_eff_eval {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree}
    (hh1 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM))
    (hh2 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
    {T v pf r : Tree}
    (hev : EvalsTo4 KernelTree.t_check_eff h T v pf r) :
    r = check_eff_m h hC1 hM T v pf := by
  obtain ⟨r3, ⟨r2, ⟨r1, h1, h2⟩, h3⟩, h4⟩ := hev
  have e1 := evalsTo_det h1 (check_eff_l1 h hC1 hM hh1 hh2); subst e1
  have e2 := evalsTo_det h2 (check_eff_l2 h hC1 hM hh1 hh2 T); subst e2
  have e3 := evalsTo_det h3 (check_eff_l3 h hC1 hM hh1 hh2 T v); subst e3
  exact evalsTo_det h4 (check_eff_l4 h hC1 hM hh1 hh2 T v pf)

theorem check_eff_run {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree}
    (hh1 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM))
    (hh2 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
    (T v pf : Tree) :
    EvalsTo4 KernelTree.t_check_eff h T v pf (check_eff_m h hC1 hM T v pf) :=
  ⟨_, ⟨_, ⟨_, check_eff_l1 h hC1 hM hh1 hh2,
    check_eff_l2 h hC1 hM hh1 hh2 T⟩,
    check_eff_l3 h hC1 hM hh1 hh2 T v⟩,
    check_eff_l4 h hC1 hM hh1 hh2 T v pf⟩

theorem check_eff_bound {h T v pf} (row : RowHandler h)
    (ok : EvalsTo4 KernelTree.t_check_eff h T v pf tTrue) :
    BLo (proofSize pf + 1) T v := by
  obtain ⟨_, _, hh1, hh2, sound⟩ := row_handler_sound row
  exact check_eff_m_bound sound (check_eff_eval hh1 hh2 ok).symm

-- The impossibility results also cover types without an exact interpretation.
theorem reject_rogue_univ {h T v X k lvl j pf} (row : RowHandler h) (bound : lvl ≤ j)
    (e : EvalsTo T v (tEffOp (tTyInUniv j X) k)) :
    ¬ EvalsTo4 KernelTree.t_check_eff h (tUniv lvl) T pf tTrue :=
  fun ok => no_rogue_univ bound e (check_eff_bound row ok)

theorem reject_curry_type {h T f F k lvl pf} (row : RowHandler h)
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) :
    ¬ EvalsTo4 KernelTree.t_check_eff h (tUniv lvl) T pf tTrue :=
  fun ok => no_curry_type e (check_eff_bound row ok)

theorem reject_curry_inhabitant {h T f F k pf} (row : RowHandler h)
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) (empty : EvalsTo F f tEmpty) :
    ¬ EvalsTo4 KernelTree.t_check_eff h T f pf tTrue :=
  fun ok => no_curry_inhabitant e empty (check_eff_bound row ok)

theorem check_eff_sound_proved :
    ∀ h T v pf,
      RowHandler h →
      EvalsTo4 KernelTree.t_check_eff h T v pf tTrue →
      SemInhabits T v := by
  intro h T v pf hv hev
  obtain ⟨hC1, hM, hh1, hh2, hsound⟩ := row_handler_sound hv
  exact check_eff_m_sound hsound (check_eff_eval hh1 hh2 hev).symm

-- ================================================================
-- 4. Consistency, Stratification, Well-Foundedness & Anti-Cheat Corollaries
-- ================================================================

theorem tEmpty_tySem : TySem 0 tEmpty (fun v => EvalsTo tEmpty v tTrue) := by
  apply tySemEff_bool
  exact fun v _ e => .inr (evalsTo_det e (evals_K tFalse v))

theorem tUnit_tySem : TySem 0 tUnit (fun v => EvalsTo tUnit v tTrue) := by
  apply tySemEff_bool
  intro v r e
  rw [evalsTo_det e (is_leaf_l1 v)]
  cases v <;> first | exact .inl rfl | exact .inr rfl

theorem tEq_tySem (a b : Tree) : TySem 0 (tEq a b) (fun v => EvalsTo (tEq a b) v tTrue) := by
  apply tySemEff_bool
  intro v r e
  rw [evalsTo_det e (Eq_l3 a b v)]
  exact tree_eq_bool (.fork v a) (.fork .leaf b)

theorem no_empty_proved :
    ∀ h v pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h tEmpty v pf tTrue := by
  intro h v pf hv hev
  have h1 : EvalsTo tEmpty v tTrue := check_eff_sound_proved h tEmpty v pf hv hev 0 _ tEmpty_tySem
  exact K_eval_false_absurd h1

theorem no_unit_to_empty_proved :
    ∀ h f pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue := by
  intro h f pf hv hev
  have hTy : TySem 0 (tFn tUnit tEmpty)
      (fun g => ∀ a, EvalsTo tUnit a tTrue → ∃ y, EvalsTo g a y ∧ EvalsTo tEmpty y tTrue) :=
    tySemEff_pi (F := .fork .leaf tEmpty) (Q := fun _ y => EvalsTo tEmpty y tTrue)
      tUnit_tySem (fun a _ => ⟨tEmpty, evals_K tEmpty a⟩)
      (fun a B _ he => by rw [evalsTo_det he (evals_K tEmpty a)]; exact tEmpty_tySem)
  have hf := check_eff_sound_proved h (tFn tUnit tEmpty) f pf hv hev 0 _ hTy
  have hleaf : EvalsTo tUnit Tree.leaf tTrue := is_leaf_l1 Tree.leaf
  obtain ⟨y, _, hy⟩ := hf Tree.leaf hleaf
  exact K_eval_false_absurd hy

theorem no_false_eq_proved :
    ∀ h v pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h
          (tEq (natToTree 0) (natToTree 1)) v pf tTrue := by
  intro h v pf hv hev
  have h1 := check_eff_sound_proved h (tEq (natToTree 0) (natToTree 1)) v pf hv hev 0 _
    (tEq_tySem (natToTree 0) (natToTree 1))
  exact Tree.noConfusion (tEq_eval_true_inv h1).2

theorem no_type_in_type_proved :
    ∀ h k pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue := by
  intro h k pf hv hev
  exact reject_rogue_univ hv (Nat.le_refl k) (Universe_l2 (natToTree k) .leaf) hev

theorem no_inf_w_proved :
    ∀ h v pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h
          (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf tTrue := by
  intro h v pf hv hev
  have hTy : TySem 0 (tW tUnit (Tree.fork Tree.leaf tUnit))
      (WSem (fun x => EvalsTo tUnit x tTrue) (fun _ y => EvalsTo tUnit y tTrue)) :=
    tySemEff_w (F := .fork .leaf tUnit) (Q := fun _ y => EvalsTo tUnit y tTrue)
      tUnit_tySem (fun a _ => ⟨tUnit, evals_K tUnit a⟩)
      (fun a B _ he => by rw [evalsTo_det he (evals_K tUnit a)]; exact tUnit_tySem)
  have hw := check_eff_sound_proved h (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf hv hev 0 _ hTy
  clear hev hv
  induction hw with
  | sup a f _ htot _ ih =>
    have hleaf : EvalsTo tUnit Tree.leaf tTrue := is_leaf_l1 Tree.leaf
    obtain ⟨y, hy⟩ := htot Tree.leaf hleaf
    exact ih Tree.leaf y hleaf hy

theorem no_eff_pure_proved :
    ∀ h T v x,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h T v (tEffPure x) tTrue := by
  intro h T v x hv hev
  obtain ⟨hC1, hM, hh1, hh2, _⟩ := row_handler_sound hv
  have hm : check_eff_m h hC1 hM T v (tEffPure x) = Tree.leaf :=
    (check_eff_eval hh1 hh2 hev).symm
  unfold check_eff_m tEffPure at hm
  rw [eff_engine_m] at hm
  simp only [pair_fst_m, pair_snd_m, triT, tree_eq_refl, selT] at hm
  exact Tree.noConfusion hm

-- ================================================================
-- 5. Stack monotonicity for induction and eliminators
-- ================================================================

private theorem stack_le {h k : Tree} {c d : Tree → (Tree → Tree) → Tree}
    {m n : Tree → (Tree → Tree) → Tree → Tree}
    (h1 : ∀ g f, (∀ r, EvalsTo g r (f r)) → EvalsTo h g (c g f))
    (h2 : ∀ g f, (∀ r, EvalsTo g r (f r)) → ∀ fr, EvalsTo (c g f) fr (m g f fr))
    (k1 : ∀ g f, (∀ r, EvalsTo g r (f r)) → EvalsTo k g (d g f))
    (k2 : ∀ g f, (∀ r, EvalsTo g r (f r)) → ∀ fr, EvalsTo (d g f) fr (n g f fr))
    (step : ∀ a b f g, GoLe f g → ∀ fr, m a f fr = Tree.leaf → n b g fr = Tree.leaf) : StackLe h k := by
  intro T v pf ok
  have hm := (check_eff_eval h1 h2 ok).symm
  have hn := eff_engine_mono h k c d m n step pf _ hm
  unfold tTrue; rw [← hn]
  exact check_eff_run k1 k2 T v pf

theorem stack_monotone_proved :
    ∀ row larger h k, EvalsTo2 t_row_subset row larger tTrue →
      EvalsTo t_dispatch_row row h → EvalsTo t_dispatch_row larger k → StackLe h k := by
  intro row larger h k hs hh hk
  obtain ⟨f, hf, hval⟩ := hs
  rw [evalsTo_det hf (row_subset_l1 row)] at hval
  have sub := (evalsTo_det hval (row_subset_l2 row larger)).symm
  rw [evalsTo_det hh (dispatch_row_l1 row), evalsTo_det hk (dispatch_row_l1 larger)]
  exact stack_le (dispatch_row_l2 row) (dispatch_row_l3 row)
    (dispatch_row_l2 larger) (dispatch_row_l3 larger) (dispatch_row_mono sub)


-- Packed certificates and their direct dependencies.
theorem size_l {l r : Tree} {N : Nat} (h : proofSize (Tree.fork l r) ≤ N) : proofSize l ≤ N :=
  Nat.le_trans (Nat.le_max_left _ (proofSize r)) (Nat.le_of_lt h)
theorem size_r {l r : Tree} {N : Nat} (h : proofSize (Tree.fork l r) ≤ N) : proofSize r ≤ N :=
  Nat.le_trans (Nat.le_max_right (proofSize l) _) (Nat.le_of_lt h)

theorem when_true {c a : Tree} (h : selT c a (Tree.stem Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ a = Tree.leaf := by
  rcases selT_cases h with ⟨hc, ha⟩ | ⟨_, hf⟩
  · exact ⟨hc, ha⟩
  · exact Tree.noConfusion hf

theorem when_some {c a : Tree} (h : is_stem_m (selT c a Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ is_stem_m a = Tree.leaf ∧ selT c a Tree.leaf = a := by
  cases c with
  | leaf => exact ⟨rfl, h, rfl⟩
  | stem | fork => exact Tree.noConfusion h

set_option maxRecDepth 4096 in
theorem import_product_sound {N env T v} (he : EnvSat [] N env)
    (up : BUp (N+1) T v) : EnvSat [] N (Ty_assume_verified_m env T v) := by
  unfold Ty_assume_verified_m
  induction v generalizing env T with
  | leaf | stem => exact Ty_assume_closed_sound he up
  | fork x y _ ih =>
    rw [Ty_import_product_m]
    refine selT_ind (P := EnvSat [] N) (fun eq => ?_) (fun _ => Ty_assume_closed_sound he up)
    have tp : T = tPair (pair_fst_m (pair_fst_m (product_parts_m T)))
        (pair_snd_m (pair_fst_m (product_parts_m T))) := by
      unfold product_parts_m at eq ⊢
      have same := (when_some eq).1
      rw [selT_pos same]
      exact tree_eq_inv _ _ same
    obtain ⟨hx, hy⟩ := pair_up (Eq.mp (congrArg (fun U => BUp (N+1) U (.fork x y)) tp) up)
    exact ih (Ty_assume_closed_sound he hx) hy

/-! ### One walker for every theory

`cert_walk_th` asks a theory four questions. A model of the theory interprets its answers, and the
walk is sound for that interpretation. The core and the power kernels are two instances. -/

abbrev askAllowed : Tree := .leaf
abbrev askLe : Tree := .fork .leaf askAllowed
abbrev askCheck : Tree := .fork .leaf askLe
abbrev askAssume : Tree := .fork .leaf askCheck

/-- What environments and accepted claims mean, as preserved by a theory's answers. -/
structure TheoryModel (ask : Tree → Tree → Tree) where
  Inv : Tree → Prop
  ClaimOk : Tree → Tree → Tree → Prop
  empty : Inv t_empty_env
  check : ∀ {mode env T v pf}, ask askAllowed mode = .leaf → Inv env →
    ask askCheck (.fork mode (.fork env (.fork T (.fork v pf)))) = .leaf → ClaimOk mode T v
  assume : ∀ {mode env dep}, ask askLe (.fork (pair_fst_m dep) mode) = .leaf → Inv env →
    ClaimOk (pair_fst_m dep) (Cert.ty dep) (Cert.val dep) → Inv (ask askAssume (.fork env dep))

inductive ImportPath : Tree → Tree → Prop where
  | here (m) : ImportPath m m
  | step {row deps T v pf dep dst}
      (edge : row_has_m deps dep = Tree.leaf)
      (path : ImportPath dep dst) :
      ImportPath (.fork row (.fork deps (.fork T (.fork v pf)))) dst

section Walk
variable {th : Tree} {c1 : Tree → Tree} {ask : Tree → Tree → Tree}

theorem walk_fields (mode deps T v pf : Tree) :
    let list := cert_walk_th_m th c1 ask (.stem (.fork mode t_empty_env)) deps
    cert_walk_th_m th c1 ask .leaf (.fork mode (.fork deps (.fork T (.fork v pf)))) =
      selT (ask askAllowed mode) (selT (is_stem_m list)
        (ask askCheck (.fork mode (.fork (pair_fst_m list) (.fork T (.fork v pf)))))
        (.stem .leaf)) (.stem .leaf) := rfl

theorem walk_cons (mode env dep rest : Tree) :
    cert_walk_th_m th c1 ask (.stem (.fork mode env)) (.fork dep rest) =
      selT (selT (ask askLe (.fork (pair_fst_m dep) mode)) (cert_walk_th_m th c1 ask .leaf dep) (.stem .leaf))
        (cert_walk_th_m th c1 ask (.stem (.fork mode (ask askAssume (.fork env dep)))) rest) .leaf := by
  rw [cert_walk_th_m]; rfl

/-- An accepted certificate has five fields, an allowed mode, checked imports, and a checked claim. -/
theorem walk_cert {c} (ok : cert_walk_th_m th c1 ask .leaf c = .leaf) :
    ∃ mode deps T v pf, c = .fork mode (.fork deps (.fork T (.fork v pf))) ∧
      ask askAllowed mode = .leaf ∧
      is_stem_m (cert_walk_th_m th c1 ask (.stem (.fork mode t_empty_env)) deps) = .leaf ∧
      ask askCheck (.fork mode (.fork
        (pair_fst_m (cert_walk_th_m th c1 ask (.stem (.fork mode t_empty_env)) deps))
        (.fork T (.fork v pf)))) = .leaf := by
  cases c with
  | leaf | stem => exact Tree.noConfusion ok
  | fork mode r =>
    cases r with
    | leaf | stem => exact Tree.noConfusion ok
    | fork deps r =>
      cases r with
      | leaf | stem => exact Tree.noConfusion ok
      | fork T r =>
        cases r with
        | leaf | stem => exact Tree.noConfusion ok
        | fork v pf =>
          rw [walk_fields] at ok
          obtain ⟨allowed, rest⟩ := when_true ok
          obtain ⟨imports, checked⟩ := when_true rest
          exact ⟨mode, deps, T, v, pf, rfl, allowed, imports, checked⟩

/-- An accepted import list admits its head, checks it, and extends the environment by it. -/
theorem walk_import {mode env dep rest}
    (ok : is_stem_m (cert_walk_th_m th c1 ask (.stem (.fork mode env)) (.fork dep rest)) = .leaf) :
    let next := cert_walk_th_m th c1 ask (.stem (.fork mode (ask askAssume (.fork env dep)))) rest
    ask askLe (.fork (pair_fst_m dep) mode) = .leaf ∧ cert_walk_th_m th c1 ask .leaf dep = .leaf ∧
      is_stem_m next = .leaf ∧
      cert_walk_th_m th c1 ask (.stem (.fork mode env)) (.fork dep rest) = next := by
  rw [walk_cons] at ok ⊢
  obtain ⟨hc, ht, e⟩ := when_some ok
  exact ⟨(when_true hc).1, (when_true hc).2, ht, e⟩

theorem cert_walk_th_sound (M : TheoryModel ask) (node : Tree) :
    (cert_walk_th_m th c1 ask .leaf node = .leaf →
      M.ClaimOk (pair_fst_m node) (Cert.ty node) (Cert.val node)) ∧
    ∀ mode env, M.Inv env →
      is_stem_m (cert_walk_th_m th c1 ask (.stem (.fork mode env)) node) = .leaf →
      M.Inv (pair_fst_m (cert_walk_th_m th c1 ask (.stem (.fork mode env)) node)) := by
  induction node using payloadInd with
  | leaf => exact ⟨fun h => Tree.noConfusion h, fun _ _ he _ => he⟩
  | stem => exact ⟨fun h => Tree.noConfusion h, fun _ _ _ h => Tree.noConfusion h⟩
  | fork l r il ir ideps _ =>
    constructor
    · intro h
      obtain ⟨_, _, _, _, _, e, allowed, imports, checked⟩ := walk_cert h
      cases e
      exact M.check allowed (ideps.2 _ _ M.empty imports) checked
    · intro mode env he h
      obtain ⟨le, checked, rest, e⟩ := walk_import h
      rw [e]
      exact ir.2 _ _ (M.assume le he (il.1 checked)) rest

/-- Every listed import is admitted by the importer's mode and is itself accepted. -/
theorem walk_dep {mode deps dep} (edge : row_has_m deps dep = .leaf) : ∀ {env},
    is_stem_m (cert_walk_th_m th c1 ask (.stem (.fork mode env)) deps) = .leaf →
    ask askLe (.fork (pair_fst_m dep) mode) = .leaf ∧ cert_walk_th_m th c1 ask .leaf dep = .leaf := by
  induction deps with
  | leaf | stem => exact Tree.noConfusion edge
  | fork hd tl _ ih =>
    intro env ok
    obtain ⟨le, checked, rest, _⟩ := walk_import ok
    rw [row_has_m] at edge
    rcases selT_cases edge with ⟨eq, _⟩ | ⟨_, tail⟩
    · rw [← tree_eq_inv _ _ eq]
      exact ⟨le, checked⟩
    · exact ih tail rest

/-- A property of modes that imports inherit holds along every import path. -/
theorem cert_walk_th_policy {Safe : Tree → Prop}
    (inherit : ∀ {dep mode}, ask askLe (.fork dep mode) = .leaf → Safe mode → Safe dep) {m dst}
    (path : ImportPath m dst) (ok : cert_walk_th_m th c1 ask .leaf m = .leaf)
    (safe : Safe (pair_fst_m m)) : Safe (pair_fst_m dst) := by
  induction path with
  | here => exact safe
  | step edge _ ih =>
    obtain ⟨_, _, _, _, _, e, _, imports, _⟩ := walk_cert ok
    cases e
    obtain ⟨le, checked⟩ := walk_dep edge imports
    exact ih checked (inherit le safe)

end Walk

/-- A lower bound at one size gives the upper bound at every size. -/
theorem BLo_BUp_all {m T v} (h : BLo m T v) (n : Nat) : BUp n T v :=
  BUp_le (Nat.le_max_right m n) _ _ (BLo_BUp _ _ _ (BLo_le (Nat.le_max_left m n) _ _ h))

theorem check_claim_sound {row env T v pf} (he : ∀ N, EnvSat [] N env)
    (ok : check_claim_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) env
      (.fork T (.fork v pf)) = .leaf) : BLo (proofSize pf + 1) T v :=
  goal_call_sound (eff_engine_sound (dispatch_row_c1 row) (dispatch_row_c2 row) _ (dispatch_row_sound row)
    pf _ (Nat.le_refl _) [] _ (goal_call_m (.stem T) (.stem v)) pf ok (he _)) (.conc T) (.conc v)

/-- The core theory: facts hold at every size, and an accepted claim has its type at some size. -/
def coreModel : TheoryModel core_theory_m where
  Inv env := ∀ N, EnvSat [] N env
  ClaimOk _ T v := ∃ n, BLo n T v
  empty := fun _ => EnvSat.empty
  check := fun _ he ok => ⟨_, check_claim_sound he ok⟩
  assume := fun _ he ⟨_, ok⟩ N => import_product_sound (he N) (BLo_BUp_all ok _)

theorem cert_walk_ok (node : Tree) :
    (cert_walk_m Tree.leaf node = Tree.leaf → ∃ n, BLo n (Cert.ty node) (Cert.val node)) ∧
    ∀ row env, (∀ N, EnvSat [] N env) →
      is_stem_m (cert_walk_m (.stem (.fork row env)) node) = Tree.leaf →
      ∀ N, EnvSat [] N (pair_fst_m (cert_walk_m (.stem (.fork row env)) node)) :=
  cert_walk_th_sound coreModel node

-- Keep the evaluation witness until the product has been split. SemInhabits
-- alone is conditional on a meaning for the entire product.
theorem packed_claims_inhabit {entries T v n} (packed : PackedClaims entries T v)
    (up : BUp (n+1) T v) : AllInhabit entries := by
  induction packed with
  | nil => intro A a h; cases h
  | single =>
    intro A a h
    cases List.mem_singleton.mp h
    exact BUp_exact up
  | @cons T v rest U w P _ ev ih =>
    obtain ⟨_, hf, hp⟩ := ev
    rw [evalsTo_det hf (Pair_l1 T)] at hp
    rw [evalsTo_det hp (Pair_l2 T U)] at up
    obtain ⟨left, right⟩ := pair_up up
    intro A a h
    rcases List.mem_cons.mp h with eq | tail
    · cases eq
      exact BUp_exact left
    · exact ih right A a tail

theorem check_cert_entries_sound {c entries} (h : EvalsTo KernelTree.t_check_cert c .leaf)
    (packed : PackedClaims entries (Cert.ty c) (Cert.val c)) : AllInhabit entries :=
  have ⟨_, ok⟩ := (cert_walk_ok c).1 (evalsTo_det (check_cert_l1 c) h)
  packed_claims_inhabit packed (BLo_BUp_all ok 1)

theorem check_cert_sound_proved (row deps T v proof : Tree)
    (h : EvalsTo t_B (.fork row (.fork deps (.fork T (.fork v proof)))) tTrue) :
    SemInhabits T v :=
  check_cert_entries_sound h .single T v (List.mem_singleton.mpr rfl)

def RowPolicy (P : Tree → Prop) (row : Tree) : Prop :=
  ∀ cap, row_has_m row cap = Tree.leaf → P cap

def ElimRow := RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = Tree.leaf)

private theorem absent {row cap} (fits : ElimRow row)
    (miss : row_has_m t_ROW_ELIM cap = tFalse) : row_has_m row cap = tFalse := by
  have h : row_has_m row cap ≠ Tree.leaf := fun hit => Tree.noConfusion (miss.symm.trans (fits cap hit))
  clear fits
  induction row with
  | leaf | stem => rfl
  | fork hd tl _ ih =>
    rw [row_has_m] at h ⊢
    exact selT_ind (P := fun x => x = tFalse) (fun e => absurd (selT_pos e) h) (fun e => ih (by rwa [selT_neg e] at h))

-- Induction uses tags 10 through 12.
def ElimRejects (g : Tree) (go : Tree → Tree) (ctx goal k : Tree) (tag : Nat) (args : Tree) : Prop :=
  let frame := Tree.fork ctx (Tree.fork goal (Tree.fork (Tree.fork (natToTree tag) args) k))
  (∀ x, EvalsTo g x (go x)) →
    EvalsTo2 t_H_ELIM g frame tFalse ∧
    ∀ row, ElimRow row → EvalsTo3 t_dispatch_row row g frame tFalse

private theorem refuse {g go ctx goal k tag args}
    (no : let op := Tree.fork (natToTree tag) args
          let f := Tree.fork ctx (Tree.fork goal (Tree.fork op k))
          H_ELIM_m g go f = tFalse ∧ proj_pure_m op = Tree.leaf ∧
          proj_pi_m op = Tree.leaf ∧ proj_univ_m op = Tree.leaf ∧
          proj_tree_rec_m op = Tree.leaf ∧ proj_w_rec_m op = Tree.leaf ∧
          tree_eq_m (natToTree tag) (natToTree 17) = tFalse ∧
          tree_eq_m (natToTree tag) (natToTree 18) = tFalse) :
    ElimRejects g go ctx goal k tag args := by
  intro hg
  obtain ⟨fixed, pure, pi, univ, tr, wr, split, compare⟩ := no
  refine ⟨⟨_, H_ELIM_l1 g go hg, fixed ▸ H_ELIM_l2 g go hg _⟩, ?_⟩
  intro row fits
  refine ⟨_, ⟨_, dispatch_row_l1 _, dispatch_row_l2 _ g go hg⟩, ?_⟩
  have recOff := absent (cap := Tree.fork (natToTree 2) Tree.leaf) fits rfl
  suffices dispatch_row_m row g go (Tree.fork ctx (Tree.fork goal
      (Tree.fork (Tree.fork (natToTree tag) args) k))) = tFalse from
    this ▸ dispatch_row_l3 row g go hg _
  unfold dispatch_row_m
  unfold H_ELIM_m at fixed
  simp only [natToTree] at recOff
  rw [recOff]
  simp only [pair_fst_m, pair_snd_m, triT, pure, pi, univ, tr, wr, split, compare] at fixed ⊢
  have miss : is_stem_m Tree.leaf ≠ Tree.leaf := by decide
  simp only [selT_neg miss] at fixed ⊢
  refine selT_ind (P := fun x => x = tFalse) (fun _ => rfl) (fun i => ?_)
  rw [selT_neg i] at fixed
  refine selT_ind (P := fun x => x = tFalse) (fun w => ?_) (fun _ => rfl)
  rw [selT_pos w] at fixed
  exact selT_ind (P := fun x => x = tFalse) (fun _ => fixed) (fun _ => rfl)

theorem elim_rejects_recursion (g go ctx goal k args) :
    let rejects := fun tag => ElimRejects g go ctx goal k tag args
    rejects 10 ∧ rejects 11 ∧ rejects 12 := by
  repeat' first | exact refuse ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩ | constructor

-- On a function goal W.Check cannot check a fixpoint, in any row.
theorem elim_rejects_w_fix (g go env next goal k steps A rest resume)
    (read : Ops_read_m env goal steps = .stem (.fork (.stem .leaf) (.fork A (.fork rest resume)))) :
    ElimRejects g go (Tree.fork env next) goal k 13 steps := by
  have reject : Ops_w_step_m g go (Tree.fork (Tree.fork env next)
      (Tree.fork goal (Tree.fork (Tree.fork Tree.leaf steps) k))) = tFalse := by
    simp only [Ops_w_step_m, pair_fst_m, pair_snd_m, triT, read]
    rfl
  exact refuse ⟨reject, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩

theorem import_policy {P : Tree → Prop} {m dst : Tree}
    (path : ImportPath m dst)
    (ok : cert_walk_m Tree.leaf m = Tree.leaf) (safe : RowPolicy P (pair_fst_m m)) :
    RowPolicy P (pair_fst_m dst) :=
  cert_walk_th_policy (Safe := RowPolicy P) (fun sub safe cap has => safe cap (row_has_allowed sub has))
    path ok safe

theorem elim_import {body dst}
    (ok : EvalsTo t_check_cert (Tree.fork t_ROW_ELIM body) tTrue)
    (path : ImportPath (Tree.fork t_ROW_ELIM body) dst) : ElimRow (pair_fst_m dst) := by
  exact import_policy (P := fun c => row_has_m t_ROW_ELIM c = Tree.leaf)
    path (evalsTo_det (check_cert_l1 _) ok) (fun _ h => h)

section
open SoundStore

-- Resolving an atom or an entire value depends only on substitution entries.
theorem resolve_log (xs v : Tree) :
    resolve_head_m (log (matchesTag (natToTree 1)) xs) v = resolve_head_m xs v ∧
    deep_resolve_m (log (matchesTag (natToTree 1)) xs) v = deep_resolve_m xs v := by
  change resolve_head_m (log (matchesTag (Tree.fork .leaf .leaf)) xs) v = _ ∧
    deep_resolve_m (log (matchesTag (Tree.fork .leaf .leaf)) xs) v = _
  induction xs generalizing v with
  | leaf | stem => exact ⟨rfl, rfl⟩
  | fork l xs _ ih =>
    have head := fun u => (ih u).1
    have deep := fun u => (ih u).2
    cases h : tree_eq_m (pair_fst_m l) (Tree.fork Tree.leaf Tree.leaf) <;>
      simp only [log, matchesTag, h,
        ite_true, Bool.false_eq_true, ite_false, resolve_head_m, deep_resolve_m, head, deep, selT, and_self]
    all_goals
      constructor
      · cases e : v_is_sym_m v
        · rfl
        all_goals cases xs <;> simp only [resolve_head_m, e, selT]
      · cases e : is_stem_m v
        · cases xs <;> simp only [deep_resolve_m, e, selT]
        all_goals rfl

-- Keep the equality context fixed while filtering the memo log.
theorem memo_log (xs full f x : Tree) :
    env_lookup_memo_m (log (matchesTag (natToTree 9)) xs) full f x = env_lookup_memo_m xs full f x := by
  induction xs with
  | leaf | stem => rfl
  | fork l _ _ ih =>
    cases h : tree_eq_m (pair_fst_m l) (natToTree 9) <;>
      simp only [log, matchesTag, h, ite_true, Bool.false_eq_true, ite_false, env_lookup_memo_m, ih, selT] <;>
      cases is_fork_m l <;> rfl

private theorem match_eq {t k} (h : matchesTag t k = true) : k = t := by
  unfold matchesTag at h
  split at h
  · exact tree_eq_inv _ _ (by assumption)
  · contradiction

theorem store_observations {s t home x y} (h : SameHistory s t home x y)
    (tag k v f full : Tree) :
    pair_fst_m x = pair_fst_m y ∧
    env_lookup_memo_m (s.read (home (natToTree 9)) x) full f k =
      env_lookup_memo_m (t.read (home (natToTree 9)) y) full f k ∧
    env_lookup_tagged_m (s.read (home tag) x) tag k = env_lookup_tagged_m (t.read (home tag) y) tag k ∧
    env_has_pair_m (s.read (home tag) x) tag k v = env_has_pair_m (t.read (home tag) y) tag k v ∧
    resolve_head_m (s.read (home (natToTree 1)) x) v = resolve_head_m (t.read (home (natToTree 1)) y) v ∧
    deep_resolve_m (s.read (home (natToTree 1)) x) v = deep_resolve_m (t.read (home (natToTree 1)) y) v := by
  constructor
  · induction h with
    | empty => rw [s.clear, t.clear]
    | prune => rfl
    | push _ _ ih => rw [s.flag, t.flag, ih]
  have hm := h.project (matchesTag (natToTree 9)) (home (natToTree 9)) (fun _ e => congrArg home (match_eq e))
  refine ⟨by rw [← memo_log, hm, memo_log], ?_⟩
  have ht := h.project (matchesTag tag) (home tag) (fun _ e => congrArg home (match_eq e))
  obtain ⟨get, has⟩ := readers (s.read (home tag) x) tag k v
  rw [ht] at get has
  obtain ⟨get', has'⟩ := readers (t.read (home tag) y) tag k v
  have hs := h.project (matchesTag (natToTree 1)) (home (natToTree 1)) (fun _ e => congrArg home (match_eq e))
  obtain ⟨sh, sd⟩ := resolve_log (s.read (home (natToTree 1)) x) v
  rw [hs] at sh sd
  obtain ⟨sh', sd'⟩ := resolve_log (t.read (home (natToTree 1)) y) v
  exact ⟨get.symm.trans get', has.symm.trans has', sh.symm.trans sh', sd.symm.trans sd'⟩

end

theorem bProofs : BSpec where
  valid_stacks            := valid_stacks_proved
  check_eff_sound         := check_eff_sound_proved
  no_empty                := no_empty_proved
  no_unit_to_empty        := no_unit_to_empty_proved
  no_false_eq             := no_false_eq_proved
  no_type_in_type         := no_type_in_type_proved
  no_inf_w                := no_inf_w_proved
  no_eff_pure             := no_eff_pure_proved
  stack_monotone          := stack_monotone_proved
  check_cert_sound        := check_cert_sound_proved

#print axioms tySemEff_det
#print axioms tySemEff_cumul
#print axioms tySemEff_bool
#print axioms Effects.bridge
#print axioms Effects.BLo_BUp
#print axioms Effects.BLo_le
#print axioms Effects.BUp_le
#print axioms Effects.exact_transfer
#print axioms Effects.sem_effLoK
#print axioms Effects.BUp_of_effUpK
#print axioms Effects.exactIn_effLoK
#print axioms Effects.BLo_effLoK
#print axioms Effects.BUp_of_success
#print axioms Effects.EffSem_iff
#print axioms Effects.valid_eff_ty
#print axioms Effects.ValidEff_op
#print axioms Effects.ValidEff_and_then
#print axioms Effects.EffLoK_and_then
#print axioms Effects.EffUpK_and_then_inv
#print axioms Effects.BUp_and_then_inv
#print axioms Effects.BLo_and_then
#print axioms Effects.ValidEff_and_then_typed
#print axioms Effects.decides_sound
#print axioms Effects.no_rogue_univ
#print axioms Effects.no_curry_type
#print axioms Effects.no_curry_inhabitant
#print axioms Effects.tySemEff_data
#print axioms Effects.eff_pure_eval
#print axioms Effects.and_then_to
#print axioms Effects.and_then_s
#print axioms Effects.EffSem_and_then
#print axioms Effects.EffUpK_and_then_iff
#print axioms Effects.tySemEff_valid
#print axioms Effects.tySemEff_pi
#print axioms Effects.tySemEff_w
#print axioms Effects.w_rec_sound
#print axioms Effects.tySemEff_univ
#print axioms Effects.tySemEff_request_lt
#print axioms Effects.tySemEff_no_curry
#print axioms reject_rogue_univ
#print axioms reject_curry_type
#print axioms reject_curry_inhabitant
#print axioms cert_walk_th_sound
#print axioms cert_walk_th_policy
#print axioms check_cert_entries_sound
#print axioms bProofs
#print axioms elim_rejects_recursion
#print axioms elim_rejects_w_fix
#print axioms elim_import
#print axioms store_partition
#print axioms SoundStore.SameHistory.project
#print axioms store_observations

end DispCore
