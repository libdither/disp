/-
  Disp Minimal Layer 1 Reference Kernel (`core/min_kernel.disp`): Proofs of `MinBSpec` (Lean 4)
  =============================================================================================
  Zero `sorry`, zero extra axioms beyond Lean's `propext` / `Quot.sound`.
  Zero `Store`, `StoreReplay`, `Replay`, `Paired`, or `Equivalence` dependency.
-/
import Tree
import Lift
import Semantics
import Sem
import MinTree
import MinLift
import MinSpec
import MinModel
import MinRecursors
import MinSound

namespace DispCore
namespace MinCore
open MinTree MinLift DispCore.Effects DispCore.MinCore.Effects

-- ================================================================
-- 1. `check_eff` Evaluation Bridge & Soundness
-- ================================================================

theorem check_eff_eval {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree}
    (hh1 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM))
    (hh2 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
    {T v pf r : Tree}
    (hev : EvalsTo4 MinTree.t_check_eff h T v pf r) :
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
    EvalsTo4 MinTree.t_check_eff h T v pf (check_eff_m h hC1 hM T v pf) :=
  ⟨_, ⟨_, ⟨_, check_eff_l1 h hC1 hM hh1 hh2,
    check_eff_l2 h hC1 hM hh1 hh2 T⟩,
    check_eff_l3 h hC1 hM hh1 hh2 T v⟩,
    check_eff_l4 h hC1 hM hh1 hh2 T v pf⟩

theorem check_eff_bound {h T v pf} (row : RowHandler h)
    (ok : EvalsTo4 MinTree.t_check_eff h T v pf tTrue) :
    BLo (proofSize pf + 1) T v := by
  obtain ⟨_, _, hh1, hh2, sound⟩ := row_handler_sound row
  exact check_eff_m_bound sound (check_eff_eval hh1 hh2 ok).symm

theorem reject_rogue_univ {h T v X k lvl j pf} (row : RowHandler h) (bound : lvl ≤ j)
    (e : EvalsTo T v (tEffOp (tTyInUniv j X) k)) :
    ¬ EvalsTo4 MinTree.t_check_eff h (tUniv lvl) T pf tTrue :=
  fun ok => no_rogue_univ bound e (check_eff_bound row ok)

theorem reject_curry_type {h T f F k lvl pf} (row : RowHandler h)
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) :
    ¬ EvalsTo4 MinTree.t_check_eff h (tUniv lvl) T pf tTrue :=
  fun ok => no_curry_type e (check_eff_bound row ok)

theorem reject_curry_inhabitant {h T f F k pf} (row : RowHandler h)
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) (empty : EvalsTo F f tEmpty) :
    ¬ EvalsTo4 MinTree.t_check_eff h T f pf tTrue :=
  fun ok => no_curry_inhabitant e empty (check_eff_bound row ok)

theorem check_eff_sound_proved :
    ∀ h T v pf,
      RowHandler h →
      EvalsTo4 MinTree.t_check_eff h T v pf tTrue →
      SemInhabits T v := by
  intro h T v pf hv hev
  obtain ⟨hC1, hM, hh1, hh2, hsound⟩ := row_handler_sound hv
  exact check_eff_m_sound hsound (check_eff_eval hh1 hh2 hev).symm

-- ================================================================
-- 2. Consistency, Stratification, Well-Foundedness & Anti-Cheat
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
    ∀ h v pf, RowHandler h → ¬ EvalsTo4 MinTree.t_check_eff h tEmpty v pf tTrue := by
  intro h v pf hv hev
  exact K_eval_false_absurd (check_eff_sound_proved h tEmpty v pf hv hev 0 _ tEmpty_tySem)

theorem no_unit_to_empty_proved :
    ∀ h f pf, RowHandler h → ¬ EvalsTo4 MinTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue := by
  intro h f pf hv hev
  have hTy : TySem 0 (tFn tUnit tEmpty)
      (fun g => ∀ a, EvalsTo tUnit a tTrue → ∃ y, EvalsTo g a y ∧ EvalsTo tEmpty y tTrue) :=
    tySemEff_pi (F := .fork .leaf tEmpty) (Q := fun _ y => EvalsTo tEmpty y tTrue)
      tUnit_tySem (fun a _ => ⟨tEmpty, evals_K tEmpty a⟩)
      (fun a B _ he => by rw [evalsTo_det he (evals_K tEmpty a)]; exact tEmpty_tySem)
  obtain ⟨y, _, hy⟩ := check_eff_sound_proved h (tFn tUnit tEmpty) f pf hv hev 0 _ hTy
    Tree.leaf (is_leaf_l1 Tree.leaf)
  exact K_eval_false_absurd hy

theorem no_false_eq_proved :
    ∀ h v pf, RowHandler h →
      ¬ EvalsTo4 MinTree.t_check_eff h (tEq (natToTree 0) (natToTree 1)) v pf tTrue := by
  intro h v pf hv hev
  have h1 := check_eff_sound_proved h (tEq (natToTree 0) (natToTree 1)) v pf hv hev 0 _
    (tEq_tySem (natToTree 0) (natToTree 1))
  exact Tree.noConfusion (tEq_eval_true_inv h1).2

theorem no_type_in_type_proved :
    ∀ h k pf, RowHandler h → ¬ EvalsTo4 MinTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue := by
  intro h k pf hv hev
  exact reject_rogue_univ hv (Nat.le_refl k) (Universe_l2 (natToTree k) .leaf) hev

theorem no_inf_w_proved :
    ∀ h v pf, RowHandler h →
      ¬ EvalsTo4 MinTree.t_check_eff h (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf tTrue := by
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
    obtain ⟨y, hy⟩ := htot Tree.leaf (is_leaf_l1 Tree.leaf)
    exact ih Tree.leaf y (is_leaf_l1 Tree.leaf) hy

theorem no_eff_pure_proved :
    ∀ h T v x, RowHandler h → ¬ EvalsTo4 MinTree.t_check_eff h T v (tEffPure x) tTrue := by
  intro h T v x hv hev
  obtain ⟨hC1, hM, hh1, hh2, _⟩ := row_handler_sound hv
  have hm : check_eff_m h hC1 hM T v (tEffPure x) = Tree.leaf :=
    (check_eff_eval hh1 hh2 hev).symm
  unfold check_eff_m tEffPure at hm
  rw [eff_engine_m] at hm
  simp only [pair_fst_m, pair_snd_m, triT, tree_eq_refl, selT] at hm
  exact Tree.noConfusion hm

-- ================================================================
-- 3. Stack Monotonicity & Closed Certificate Soundness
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

theorem size_l {l r : Tree} {N : Nat} (h : proofSize (Tree.fork l r) ≤ N) : proofSize l ≤ N :=
  Nat.le_trans (Nat.le_max_left _ (proofSize r)) (Nat.le_of_lt h)
theorem size_r {l r : Tree} {N : Nat} (h : proofSize (Tree.fork l r) ≤ N) : proofSize r ≤ N :=
  Nat.le_trans (Nat.le_max_right (proofSize l) _) (Nat.le_of_lt h)

private theorem when_true {c a : Tree} (h : selT c a (Tree.stem Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ a = Tree.leaf := by
  rcases selT_cases h with ⟨hc, ha⟩ | ⟨_, hf⟩
  · exact ⟨hc, ha⟩
  · exact Tree.noConfusion hf

private theorem when_some {c a : Tree} (h : is_stem_m (selT c a Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ is_stem_m a = Tree.leaf ∧
      pair_fst_m (selT c a Tree.leaf) = pair_fst_m a := by
  cases c with
  | leaf => exact ⟨rfl, h, rfl⟩
  | stem | fork => exact Tree.noConfusion h

set_option maxRecDepth 4096 in
theorem import_product_sound {N env T v} (he : EnvSat [] N env)
    (ok : BLo (N+1) T v) : EnvSat [] N (ty_import_product_m v env T) := by
  have up := BLo_BUp _ _ _ ok
  clear ok
  induction v generalizing env T with
  | leaf | stem => exact ty_assume_base_sound he (.conc _) (.conc _) up
  | fork x y _ ih =>
    rw [ty_import_product_m]
    refine selT_ind (P := EnvSat [] N) (fun eq => ?_) (fun _ => ty_assume_base_sound he (.conc _) (.conc _) up)
    have tp : T = tPair (pair_fst_m (pair_fst_m (product_parts_m T)))
        (pair_snd_m (pair_fst_m (product_parts_m T))) := by
      unfold product_parts_m at eq ⊢
      have same := (when_some eq).1
      rw [selT_pos same]
      exact tree_eq_inv _ _ same
    obtain ⟨hx, hy⟩ := pair_up (Eq.mp (congrArg (fun U => BUp (N+1) U (.fork x y)) tp) up)
    exact ih (ty_assume_base_sound he (.conc _) (.conc _) hx) hy

private def ImportsOk (N : Nat) (node : Tree) : Prop :=
  ∀ row env, EnvSat [] N env →
    is_stem_m (cert_walk_m (.stem (.fork row env)) node) = Tree.leaf →
    EnvSat [] N (pair_fst_m (cert_walk_m (.stem (.fork row env)) node))

theorem cert_walk_ok (node : Tree) (N : Nat) (bound : proofSize node ≤ N) :
    (cert_walk_m Tree.leaf node = Tree.leaf →
      BLo (N+1) (pair_fst_m (pair_snd_m (pair_snd_m node)))
        (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m node))))) ∧ ImportsOk N node := by
  induction node using payloadInd with
  | leaf => exact ⟨fun h => Tree.noConfusion h, fun _ _ he _ => he⟩
  | stem => exact ⟨fun h => Tree.noConfusion h, fun _ _ _ h => Tree.noConfusion h⟩
  | fork l r il ir ideps _ =>
    constructor
    · intro h
      cases r with
      | leaf | stem => exact Tree.noConfusion h
      | fork deps rest =>
        cases rest with
        | leaf | stem => exact Tree.noConfusion h
        | fork T rest =>
          cases rest with
          | leaf | stem => exact Tree.noConfusion h
          | fork v pf =>
            obtain ⟨hi, hc⟩ := when_true (when_true (c := row_subset_m l t_ROW_INTENSIONAL) h).2
            have he := (ideps (size_l (size_r bound))).2 l t_empty_env EnvSat.empty hi
            have bn := size_r (size_r (size_r (size_r bound)))
            have checked := eff_engine_sound (dispatch_row_c1 l) (dispatch_row_c2 l)
              _ (dispatch_row_sound l) pf N bn [] _ (goal_call_m (.stem T) (.stem v)) pf hc he
            exact goal_call_sound checked (.conc T) (.conc v)
    · intro row env he h
      rw [cert_walk_m] at h ⊢
      simp only [is_leaf_m, is_stem_m, selT, triT, pair_fst_m, pair_snd_m] at h ⊢
      obtain ⟨hc, ht, e⟩ := when_some h
      refine Eq.mpr (congrArg (EnvSat [] N) e) ?_
      have dep := (il (size_l bound)).1 (when_true hc).2
      exact (ir (size_r bound)).2 row _ (import_product_sound he dep) ht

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
    · cases eq; exact BUp_exact left
    · exact ih right A a tail

theorem check_cert_entries_sound {c entries} (h : EvalsTo MinTree.t_check_cert c .leaf)
    (packed : PackedClaims entries (Cert.ty c) (Cert.val c)) : AllInhabit entries :=
  packed_claims_inhabit packed (BLo_BUp (proofSize c + 1) _ _
    ((cert_walk_ok c (proofSize c) (Nat.le_refl _)).1 (evalsTo_det (check_cert_l1 c) h)))

theorem check_cert_sound_proved (row deps T v proof : Tree)
    (h : EvalsTo t_B (.fork row (.fork deps (.fork T (.fork v proof)))) tTrue) :
    SemInhabits T v :=
  check_cert_entries_sound h .single T v (List.mem_singleton.mpr rfl)

-- ================================================================
-- 4. Capability-Row Policy & Transitive Import Enforcement
-- ================================================================

def RowPolicy (P : Tree → Prop) (row : Tree) : Prop :=
  ∀ cap, row_has_m row cap = Tree.leaf → P cap

inductive ImportPath : Tree → Tree → Prop where
  | here (m) : ImportPath m m
  | step {row deps T v pf dep dst}
      (edge : row_has_m deps dep = Tree.leaf)
      (path : ImportPath dep dst) :
      ImportPath (.fork row (.fork deps (.fork T (.fork v pf)))) dst

private theorem import_checked {row deps T v pf dep}
    (ok : cert_walk_m Tree.leaf (.fork row (.fork deps (.fork T (.fork v pf)))) = Tree.leaf)
    (edge : row_has_m deps dep = Tree.leaf) :
    row_subset_m (pair_fst_m dep) row = Tree.leaf ∧ cert_walk_m Tree.leaf dep = Tree.leaf := by
  have list : is_stem_m (cert_walk_m (.stem (.fork row t_empty_env)) deps) = Tree.leaf :=
    (when_true (when_true (c := row_subset_m row t_ROW_INTENSIONAL) ok).2).1
  clear ok
  generalize t_empty_env = env at list
  induction deps generalizing env with
  | leaf | stem => exact Tree.noConfusion edge
  | fork hd tl _ ih =>
    rw [cert_walk_m] at list
    simp only [is_leaf_m, is_stem_m, selT, triT, pair_fst_m, pair_snd_m] at list
    obtain ⟨hi, ht, _⟩ := when_some list
    rw [row_has_m] at edge
    rcases selT_cases edge with ⟨eq, _⟩ | ⟨_, rest⟩
    · rw [tree_eq_inv _ _ eq] at hi
      exact when_true hi
    · exact ih rest _ ht

theorem import_policy {P : Tree → Prop} {m dst : Tree}
    (path : ImportPath m dst)
    (ok : cert_walk_m Tree.leaf m = Tree.leaf) (safe : RowPolicy P (pair_fst_m m)) :
    RowPolicy P (pair_fst_m dst) := by
  induction path with
  | here => exact safe
  | @step row _ _ _ _ dep _ edge _ ih =>
    obtain ⟨sub, checked⟩ := import_checked ok edge
    apply ih checked
    intro cap has
    exact safe cap (row_has_allowed sub has)

theorem minBProofs : MinBSpec where
  valid_rows       := fun row _ h => ⟨row, h⟩
  check_eff_sound  := check_eff_sound_proved
  no_empty         := no_empty_proved
  no_unit_to_empty := no_unit_to_empty_proved
  no_false_eq      := no_false_eq_proved
  no_type_in_type  := no_type_in_type_proved
  no_inf_w         := no_inf_w_proved
  no_eff_pure      := no_eff_pure_proved
  stack_monotone   := stack_monotone_proved
  check_cert_sound := check_cert_sound_proved

#print axioms minBProofs
#print axioms check_cert_entries_sound
#print axioms import_policy
#print axioms reject_rogue_univ
#print axioms reject_curry_type
#print axioms reject_curry_inhabitant

end MinCore
end DispCore
