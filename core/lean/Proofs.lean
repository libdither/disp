/-
  Disp Blessed Core (`B`): proofs of `BSpec` (Lean 4)
  ===================================================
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
open KernelTree KernelLift

-- ================================================================
-- 1. `b_as(T, f)` behaves as `f`
-- ================================================================

theorem b_as_identity_proved :
    ∀ T f cut x v,
      EvalsTo2 KernelTree.t_b_as T f cut →
      (EvalsTo cut x v ↔ EvalsTo f x v) := by
  intro T f cut x v hcut
  obtain ⟨r1, hr1, hr2⟩ := hcut
  have heq1 : r1 = b_as_c1 T := evalsTo_det hr1 (b_as_l1 T)
  subst heq1
  have hcut_eq : cut = Tree.fork (Tree.stem KernelTree.t_b_as_apply) (Tree.fork Tree.leaf (Tree.fork T f)) :=
    evalsTo_det hr2 (b_as_l2 T f)
  subst hcut_eq
  unfold EvalsTo mStart
  have h1 : mStep (Machine.run (Tree.fork (Tree.stem KernelTree.t_b_as_apply) (Tree.fork Tree.leaf (Tree.fork T f))) x []) =
      Machine.run KernelTree.t_b_as_apply x [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x] := rfl
  have h2 : mStep (Machine.run KernelTree.t_b_as_apply x [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) =
      Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem KernelTree.t_pair_snd)), Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x] := rfl
  have h3 : mSettle (Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem KernelTree.t_pair_snd)), Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) =
      Machine.run (Tree.fork (Tree.stem KernelTree.t_pair_snd) (Tree.fork Tree.leaf x)) (Tree.fork T f) [] := by
    rw [mSettle_stem]
    change mSettle (Machine.run (Tree.stem (Tree.stem KernelTree.t_pair_snd)) (Tree.fork Tree.leaf x)
      [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) = _
    rw [mSettle_stem]
    exact mSettle_fork _ _ _ _
  have h4 : mStep (Machine.run (Tree.fork (Tree.stem KernelTree.t_pair_snd) (Tree.fork Tree.leaf x)) (Tree.fork T f) []) =
      Machine.run KernelTree.t_pair_snd (Tree.fork T f) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have h5 : mStep (Machine.run KernelTree.t_pair_snd (Tree.fork T f) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      Machine.run (Tree.fork Tree.leaf KernelTree.t_test) T [Frame.to f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have h6 : mStep (Machine.run (Tree.fork Tree.leaf KernelTree.t_test) T [Frame.to f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      Machine.run KernelTree.t_test f [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  rw [reaches_iff_step, h1, reaches_iff_step, h2, ← reaches_of_settle, h3,
      reaches_iff_step, h4, reaches_iff_step, h5, reaches_iff_step, h6,
      reaches_iff_step]
  cases f with
  | leaf =>
    simp [KernelTree.t_test, KernelTree.t_true, mStep, mSettle_fork, mRule, mDeliver]
  | stem c =>
    have hs : mStep (Machine.run KernelTree.t_test (Tree.stem c) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.stem c))]) =
        Machine.run Tree.leaf c [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.stem c))] := rfl
    rw [hs, ← reaches_of_settle, mSettle_leaf, reaches_of_settle]
    simp [mDeliver]
  | fork a b =>
    have hs : mStep (Machine.run KernelTree.t_test (Tree.fork a b) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.fork a b))]) =
        Machine.run Tree.leaf a [Frame.to b, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.fork a b))] := rfl
    rw [hs, ← reaches_of_settle, mSettle_leaf]
    change Reaches (mSettle (Machine.run (Tree.stem a) b [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.fork a b))])) v ↔ _
    rw [mSettle_stem, reaches_of_settle]
    cases a with
    | leaf =>
      simp only [mDeliver]
      rw [reaches_iff_step (Machine.run (Tree.fork Tree.leaf b) x [])]
      simp [mStep, mSettle_fork, mRule, mDeliver]
    | stem c => simp [mDeliver]
    | fork l s => simp [mDeliver]

-- ================================================================
-- 2. `b_check` and `b_check_module` are sound
-- ================================================================

theorem b_check_eval {depth fuel T v r : Tree}
    (h : EvalsTo4 t_b_check depth fuel T v r) : r = b_check_m depth fuel T v := by
  obtain ⟨r3, ⟨r2, ⟨r1, h1, h2⟩, h3⟩, h4⟩ := h
  have e1 := evalsTo_det h1 (b_check_l1 depth); subst e1
  have e2 := evalsTo_det h2 (b_check_l2 depth fuel); subst e2
  have e3 := evalsTo_det h3 (b_check_l3 depth fuel T); subst e3
  exact evalsTo_det h4 (b_check_l4 depth fuel T v)

theorem b_check_m_sound {depth fuel T v : Tree}
    (h : b_check_m depth fuel T v = Tree.leaf) : SemInhabits T v := by
  intro lvl P hP
  exact (bridge (flen fuel + 1) hP v).1 (engine_check_sound h)

theorem b_check_sound_proved :
    ∀ depth fuel T v,
      EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) T v tTrue →
      SemInhabits T v := by
  intro depth fuel T v h
  exact b_check_m_sound (b_check_eval h).symm

theorem tEmpty_tySem : TySem 0 tEmpty (fun v => EvalsTo tEmpty v tTrue) :=
  TySemLevel.pred tEmpty (fun _ e => Tree.noConfusion e)
    (fun _ e => by cases e) (fun _ e => by cases e)

theorem tUnit_tySem : TySem 0 tUnit (fun v => EvalsTo tUnit v tTrue) :=
  TySemLevel.pred tUnit (fun _ e => Tree.noConfusion e)
    (fun _ e => by cases e) (fun _ e => by cases e)

theorem b_no_empty_proved :
    ∀ depth fuel v,
      ¬ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) tEmpty v tTrue := by
  intro depth fuel v h
  have hev : EvalsTo tEmpty v tTrue := b_check_sound_proved depth fuel tEmpty v h 0 _ tEmpty_tySem
  exact K_eval_false_absurd hev

theorem b_no_unit_to_empty_proved :
    ∀ depth fuel f,
      ¬ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) (tFn tUnit tEmpty) f tTrue := by
  intro depth fuel f h
  have hTy : TySem 0 (tFn tUnit tEmpty)
      (fun g => ∀ a, EvalsTo tUnit a tTrue → ∃ y, EvalsTo g a y ∧ EvalsTo tEmpty y tTrue) :=
    TySemLevel.pi tUnit (Tree.fork Tree.leaf tEmpty) _ (fun _ y => EvalsTo tEmpty y tTrue)
      tUnit_tySem (fun a _ => ⟨tEmpty, evals_K tEmpty a⟩)
      (fun a B _ he => by rw [evalsTo_det he (evals_K tEmpty a)]; exact tEmpty_tySem)
  have hf := b_check_sound_proved depth fuel (tFn tUnit tEmpty) f h 0 _ hTy
  have hleaf : EvalsTo tUnit Tree.leaf tTrue := is_leaf_l1 Tree.leaf
  obtain ⟨y, _, hy⟩ := hf Tree.leaf hleaf
  exact K_eval_false_absurd hy

theorem b_no_false_eq_proved :
    ∀ depth fuel v,
      ¬ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel)
          (tEq (natToTree 0) (natToTree 1)) v tTrue := by
  intro depth fuel v h
  have h1 := b_check_sound_proved depth fuel (tEq (natToTree 0) (natToTree 1)) v h 0 _
    (TySemLevel.eq (natToTree 0) (natToTree 1))
  exact Tree.noConfusion h1.2

theorem b_no_type_in_type_proved :
    ∀ depth fuel k,
      ¬ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) (tUniv k) (tUniv k) tTrue := by
  intro depth fuel k h
  have hTy : TySem (k + 1) (tUniv k) (IsTyUpto (k + 1) k) :=
    TySemLevel.univ k (Nat.lt_succ_self k)
  have h1 := b_check_sound_proved depth fuel (tUniv k) (tUniv k) h (k + 1) _ hTy
  obtain ⟨P, hP⟩ := (isTyUpto_lt (Nat.lt_succ_self k)).1 h1
  exact Nat.lt_irrefl k (tySem_univ_lt hP)

theorem b_no_inf_w_proved :
    ∀ depth fuel v,
      ¬ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel)
          (tW tUnit (Tree.fork Tree.leaf tUnit)) v tTrue := by
  intro depth fuel v h
  have hTy : TySem 0 (tW tUnit (Tree.fork Tree.leaf tUnit))
      (WSem (fun x => EvalsTo tUnit x tTrue) (fun _ y => EvalsTo tUnit y tTrue)) :=
    TySemLevel.w tUnit (Tree.fork Tree.leaf tUnit) _ (fun _ y => EvalsTo tUnit y tTrue)
      tUnit_tySem (fun a _ => ⟨tUnit, evals_K tUnit a⟩)
      (fun a B _ he => by rw [evalsTo_det he (evals_K tUnit a)]; exact tUnit_tySem)
  have hw := b_check_sound_proved depth fuel (tW tUnit (Tree.fork Tree.leaf tUnit)) v h 0 _ hTy
  clear h
  induction hw with
  | sup a f _ htot _ ih =>
    have hleaf : EvalsTo tUnit Tree.leaf tTrue := is_leaf_l1 Tree.leaf
    obtain ⟨y, hy⟩ := htot Tree.leaf hleaf
    exact ih Tree.leaf y hleaf hy

theorem b_check_row_eval {row depth fuel T v r : Tree}
    (h : EvalsTo5 t_b_check_row row depth fuel T v r) : r = b_check_row_m row depth fuel T v := by
  obtain ⟨r4, ⟨r3, ⟨r2, ⟨r1, h1, h2⟩, h3⟩, h4⟩, h5⟩ := h
  have e1 := evalsTo_det h1 (b_check_row_l1 row); subst e1
  have e2 := evalsTo_det h2 (b_check_row_l2 row depth); subst e2
  have e3 := evalsTo_det h3 (b_check_row_l3 row depth fuel); subst e3
  have e4 := evalsTo_det h4 (b_check_row_l4 row depth fuel T); subst e4
  exact evalsTo_det h5 (b_check_row_l5 row depth fuel T v)

theorem b_check_row_m_sound {row depth fuel T v : Tree}
    (h : b_check_row_m row depth fuel T v = Tree.leaf) : SemInhabits T v := by
  intro lvl P hP
  exact (bridge (flen fuel + 1) hP v).1 (engine_check_row_sound h)

theorem b_check_row_sound_proved :
    ∀ row depth fuel T v,
      EvalsTo5 KernelTree.t_b_check_row row (natToTree depth) (natToTree fuel) T v tTrue →
      SemInhabits T v := by
  intro row depth fuel T v h
  exact b_check_row_m_sound (b_check_row_eval h).symm

theorem b_check_row_monotone_proved :
    ∀ r1 r2 depth fuel T v,
      RowLe r1 r2 →
      EvalsTo5 KernelTree.t_b_check_row r1 (natToTree depth) (natToTree fuel) T v tTrue →
      EvalsTo5 KernelTree.t_b_check_row r2 (natToTree depth) (natToTree fuel) T v tTrue := by
  intro r1 r2 depth fuel T v hr h1
  have hm := b_check_row_mono hr (b_check_row_eval h1).symm
  unfold tTrue
  rw [← hm]
  exact ⟨_, ⟨_, ⟨_, ⟨_, b_check_row_l1 r2, b_check_row_l2 r2 _⟩, b_check_row_l3 r2 _ _⟩,
    b_check_row_l4 r2 _ _ T⟩, b_check_row_l5 r2 _ _ T v⟩

theorem b_check_module_eval {depth fuel entries r : Tree}
    (h : EvalsTo3 t_b_check_module depth fuel entries r) :
    r = b_check_module_m depth fuel entries := by
  obtain ⟨r2, ⟨r1, h1, h2⟩, h3⟩ := h
  have e1 := evalsTo_det h1 (b_check_module_l1 depth); subst e1
  have e2 := evalsTo_det h2 (b_check_module_l2 depth fuel); subst e2
  exact evalsTo_det h3 (b_check_module_l3 depth fuel entries)

theorem b_check_module_row_m_sound (row depth fuel : Tree) :
    ∀ entries, b_check_module_row_m row depth fuel entries = Tree.leaf → AllInhabit entries := by
  intro entries
  induction entries with
  | leaf => intro _; exact AllInhabit.nil
  | stem _ => intro h; exact Tree.noConfusion h
  | fork xl xr _ ihr =>
    intro h
    rcases selT_cases h with ⟨_, hf⟩ | ⟨hns, hrest⟩
    · exact Tree.noConfusion hf
    · have hshape := not_false_inv hns
      obtain ⟨h1, h2⟩ := and_inv hshape
      obtain ⟨nm, tv, rfl⟩ := is_fork_inv h1
      obtain ⟨T, v, rfl⟩ := is_fork_inv h2
      obtain ⟨hc, htail⟩ := and_inv hrest
      exact AllInhabit.cons nm T v xr (b_check_row_m_sound hc) (ihr htail)

theorem b_check_module_sound_proved :
    ∀ depth fuel entries,
      EvalsTo3 KernelTree.t_B (natToTree depth) (natToTree fuel) entries tTrue →
      AllInhabit entries := by
  intro depth fuel entries h
  have hm : b_check_module_m (natToTree depth) (natToTree fuel) entries = Tree.leaf :=
    (b_check_module_eval h).symm
  have hrow : b_check_module_row_m (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))
      (natToTree depth) (natToTree fuel) entries = Tree.leaf := by
    cases entries with
    | leaf => rfl
    | stem _ => exact Tree.noConfusion hm
    | fork _ _ => exact hm
  exact b_check_module_row_m_sound _ _ _ entries hrow

-- ================================================================
-- 3. Complete `BSpec` bundle + axiom audit
-- ================================================================

theorem bProofs : BSpec where
  b_as_identity        := b_as_identity_proved
  b_check_sound        := b_check_sound_proved
  b_no_empty           := b_no_empty_proved
  b_no_unit_to_empty   := b_no_unit_to_empty_proved
  b_no_false_eq        := b_no_false_eq_proved
  b_no_type_in_type    := b_no_type_in_type_proved
  b_no_inf_w           := b_no_inf_w_proved
  b_check_row_sound    := b_check_row_sound_proved
  b_check_row_monotone := b_check_row_monotone_proved
  b_check_module_sound := b_check_module_sound_proved

#print axioms b_as_identity_proved
#print axioms bProofs

end DispCore
