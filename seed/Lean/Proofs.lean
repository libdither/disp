/-
  Disp Verified Seed (`T_0`): Reverse-HOAS Lifting Infrastructure & Proofs (Lean 4)
  =================================================================================
  Separates all supporting structures, combinator-lifting tactics, and proofs
  from the theorem statements in `Spec.lean`.

  Status of this file:
    - Part 1 (Reverse-HOAS `Realizes` library + `lift_tree` tactic): 100% PROVED (zero sorry)
    - Part 2 (Foundational `SeedTree` lifts + `seed_as_identity`):   100% PROVED (zero sorry)
    - Part 3 (Consistency corollaries from `seed_check_sound`):      100% PROVED (zero sorry)
    - Part 4 (Remaining open proofs for `SeedSpec`):
        1. `seed_check_sound_proved`        (`sorry`)
        2. `seed_check_module_sound_proved` (`sorry`)
-/
import Tree
import SeedTree
import Spec

namespace DispSeed

-- ================================================================
-- 1. Reverse-HOAS Lifting Library (100% Proved, Zero `sorry`)
-- ================================================================

def Realizes1 (t : Tree) (f : Tree → Tree) : Prop :=
  ∀ x, EvalsTo t x (f x)

def Realizes2 (t : Tree) (f : Tree → Tree → Tree) : Prop :=
  ∀ x y, EvalsTo2 t x y (f x y)

def Realizes3 (t : Tree) (f : Tree → Tree → Tree → Tree) : Prop :=
  ∀ x y z, EvalsTo3 t x y z (f x y z)

theorem realizes1_leaf : Realizes1 Tree.leaf Tree.stem :=
  evals_leaf

theorem realizes1_stem (c : Tree) : Realizes1 (Tree.stem c) (Tree.fork c) :=
  evals_stem c

theorem realizes1_K (b : Tree) : Realizes1 (Tree.fork Tree.leaf b) (fun _ => b) :=
  evals_K b

theorem realizes1_S {c b : Tree} {fc fb f : Tree → Tree}
    (hc : Realizes1 c fc) (hb : Realizes1 b fb)
    (hfg : ∀ x, EvalsTo (fc x) (fb x) (f x)) :
    Realizes1 (Tree.fork (Tree.stem c) b) f :=
  fun x => evals_S (hc x) (hb x) (hfg x)

theorem realizes1_S_K {c b : Tree} {fw : Tree → Tree}
    (hc : Realizes1 c (fun x => Tree.fork Tree.leaf (fw x))) :
    Realizes1 (Tree.fork (Tree.stem c) b) fw :=
  fun x => evals_S_K (hc x)

theorem realizes1_triage {l s b : Tree} {fs : Tree → Tree} {fb : Tree → Tree → Tree}
    (hs : Realizes1 s fs) (hb : Realizes2 b fb) :
    Realizes1 (Tree.fork (Tree.fork l s) b) (fun x =>
      match x with
      | Tree.leaf     => l
      | Tree.stem c   => fs c
      | Tree.fork u v => fb u v) := by
  intro x
  cases x with
  | leaf => exact evals_triage_leaf l s b
  | stem c => exact evals_triage_stem (hs c)
  | fork u v =>
    obtain ⟨w, h1, h2⟩ := hb u v
    exact evals_triage_fork h1 h2

theorem realizes2_of_realizes1 {t : Tree} {f1 : Tree → Tree} {f : Tree → Tree → Tree}
    (h1 : Realizes1 t f1) (h2 : ∀ x, Realizes1 (f1 x) (f x)) :
    Realizes2 t f :=
  fun x y => ⟨f1 x, h1 x, h2 x y⟩

theorem realizes3_of_realizes2 {t : Tree} {f2 : Tree → Tree → Tree} {f : Tree → Tree → Tree → Tree}
    (h2 : Realizes2 t f2) (h3 : ∀ x y, Realizes1 (f2 x y) (f x y)) :
    Realizes3 t f :=
  fun x y z => ⟨f2 x y, h2 x y, h3 x y z⟩

theorem realizes2_leaf : Realizes2 Tree.leaf Tree.fork :=
  realizes2_of_realizes1 realizes1_leaf realizes1_stem

theorem realizes2_K (b : Tree) (fb : Tree → Tree) (hb : Realizes1 b fb) :
    Realizes2 (Tree.fork Tree.leaf b) (fun _ y => fb y) :=
  realizes2_of_realizes1 (realizes1_K b) (fun _ => hb)

theorem realizes2_K_const (b : Tree) :
    Realizes2 (Tree.fork Tree.leaf (Tree.fork Tree.leaf b)) (fun _ _ => b) :=
  realizes2_K (Tree.fork Tree.leaf b) (fun _ => b) (realizes1_K b)

/-- Reverse-HOAS lifting tactic: decomposes tree-calculus combinators bottom-up. -/
syntax "lift_tree" : tactic
macro_rules
  | `(tactic| lift_tree) =>
    `(tactic| repeat (first
      | exact realizes1_leaf
      | exact realizes2_leaf
      | apply realizes1_stem
      | apply realizes1_K
      | apply realizes2_K_const
      | apply realizes1_triage
      | apply realizes2_K
      | (intro x; cases x <;> first
          | exact evals_triage_leaf _ _ _
          | (apply evals_triage_stem; first | exact evals_leaf _ | exact evals_stem _ _ | exact evals_K _ _)
          | (apply evals_triage_fork; first | exact evals_leaf _ | exact evals_stem _ _ | exact evals_K _ _))))

-- ================================================================
-- 2. Live Proved Reverse-HOAS Lifts of Exported `SeedTree` Defs
--    (100% Proved against `SeedTree.lean`, ZERO `sorry`)
-- ================================================================

theorem lift_t_test : Realizes1 SeedTree.t_test (fun x => x) := by
  intro x
  unfold SeedTree.t_test
  cases x with
  | leaf => exact evals_triage_leaf _ _ _
  | stem c => exact evals_triage_stem (evals_leaf c)
  | fork u v => exact evals_triage_fork (evals_leaf u) (evals_stem u v)

theorem lift_t_id_comb : Realizes1 SeedTree.t_id_comb (fun x => x) :=
  lift_t_test

theorem lift_t_pair : Realizes2 SeedTree.t_pair Tree.fork := by
  unfold SeedTree.t_pair
  exact realizes2_leaf

theorem lift_t_pair_fst :
    Realizes1 SeedTree.t_pair_fst (fun p =>
      match p with
      | Tree.leaf     => Tree.leaf
      | Tree.stem x   => x
      | Tree.fork l _ => l) := by
  unfold SeedTree.t_pair_fst SeedTree.d_9
  exact realizes1_triage lift_t_test (realizes2_of_realizes1 (realizes1_stem Tree.leaf) realizes1_K)

theorem lift_t_pair_snd :
    Realizes1 SeedTree.t_pair_snd (fun p =>
      match p with
      | Tree.leaf     => Tree.leaf
      | Tree.stem x   => x
      | Tree.fork _ r => r) := by
  unfold SeedTree.t_pair_snd SeedTree.d_9
  exact realizes1_triage lift_t_test (realizes2_K SeedTree.t_test (fun r => r) lift_t_test)

theorem lift_t_stem_child :
    Realizes1 SeedTree.t_stem_child (fun p =>
      match p with
      | Tree.leaf     => Tree.leaf
      | Tree.stem x   => x
      | Tree.fork l _ => l) :=
  lift_t_pair_fst

theorem lift_t_is_leaf :
    Realizes1 SeedTree.t_is_leaf (fun v => if isLeaf v then tTrue else tFalse) := by
  intro v
  unfold SeedTree.t_is_leaf SeedTree.d_25 SeedTree.d_3
  cases v with
  | leaf => exact evals_triage_leaf _ _ _
  | stem c => exact evals_triage_stem (evals_K tFalse c)
  | fork u w => exact evals_triage_fork (evals_K (Tree.fork Tree.leaf tFalse) u) (evals_K tFalse w)

theorem lift_t_is_stem :
    Realizes1 SeedTree.t_is_stem (fun v => if isStem v then tTrue else tFalse) := by
  intro v
  unfold SeedTree.t_is_stem SeedTree.d_13 SeedTree.d_25 SeedTree.d_3
  cases v with
  | leaf => exact evals_triage_leaf _ _ _
  | stem c => exact evals_triage_stem (evals_K tTrue c)
  | fork u w => exact evals_triage_fork (evals_K (Tree.fork Tree.leaf tFalse) u) (evals_K tFalse w)

theorem lift_t_is_fork :
    Realizes1 SeedTree.t_is_fork (fun v => if isFork v then tTrue else tFalse) := by
  intro v
  unfold SeedTree.t_is_fork SeedTree.d_26 SeedTree.d_3 SeedTree.d_14
  cases v with
  | leaf => exact evals_triage_leaf _ _ _
  | stem c => exact evals_triage_stem (evals_K tFalse c)
  | fork u w => exact evals_triage_fork (evals_K (Tree.fork Tree.leaf tTrue) u) (evals_K tTrue w)

theorem lift_t_not :
    Realizes1 SeedTree.t_not (fun a => if isLeaf a then tFalse else tTrue) := by
  intro a
  unfold SeedTree.t_not SeedTree.d_13 SeedTree.d_14
  cases a with
  | leaf => exact evals_triage_leaf _ _ _
  | stem c => exact evals_triage_stem (evals_K tTrue c)
  | fork u w => exact evals_triage_fork (evals_K (Tree.fork Tree.leaf tTrue) u) (evals_K tTrue w)

theorem lift_t_succ : Realizes1 SeedTree.t_succ (fun n => Tree.fork Tree.leaf n) := by
  unfold SeedTree.t_succ
  exact realizes1_stem Tree.leaf

theorem lift_t_v_conc : Realizes1 SeedTree.t_v_conc Tree.stem := by
  unfold SeedTree.t_v_conc
  exact realizes1_leaf

theorem lift_t_seed_as :
    Realizes2 SeedTree.t_seed_as
      (fun T f => Tree.fork (Tree.stem SeedTree.t_seed_as_apply) (Tree.fork Tree.leaf (Tree.fork T f))) := by
  intro T f
  unfold SeedTree.t_seed_as SeedTree.d_48 SeedTree.d_47 SeedTree.d_37 SeedTree.d_36 SeedTree.d_4 SeedTree.d_3
  refine ⟨Tree.fork (Tree.stem (Tree.fork Tree.leaf (Tree.stem (Tree.stem SeedTree.t_seed_as_apply))))
            (Tree.fork (Tree.stem (Tree.fork Tree.leaf (Tree.stem Tree.leaf))) (Tree.stem T)), ?_, ?_⟩
  · have hb : EvalsTo
        (Tree.fork (Tree.stem (Tree.fork Tree.leaf (Tree.stem (Tree.stem (Tree.fork Tree.leaf (Tree.stem Tree.leaf)))))) Tree.leaf)
        T
        (Tree.fork (Tree.stem (Tree.fork Tree.leaf (Tree.stem Tree.leaf))) (Tree.stem T)) :=
      evals_S (evals_K _ T) (evals_leaf T) (evals_stem _ _)
    exact evals_S (evals_K _ T) hb (evals_stem _ _)
  · have hb2 : EvalsTo
        (Tree.fork (Tree.stem (Tree.fork Tree.leaf (Tree.stem Tree.leaf))) (Tree.stem T))
        f
        (Tree.fork Tree.leaf (Tree.fork T f)) :=
      evals_S (evals_K _ f) (evals_stem T f) (evals_stem Tree.leaf (Tree.fork T f))
    exact evals_S (evals_K _ f) hb2 (evals_stem _ _)

/-- Exact runtime identity of exported `SeedTree.t_seed_as`: 100% PROVED (zero `sorry`). -/
theorem seed_as_identity_proved :
    ∀ T f cut x v,
      EvalsTo2 SeedTree.t_seed_as T f cut →
      (EvalsTo cut x v ↔ EvalsTo f x v) := by
  intro T f cut x v hcut
  obtain ⟨r1, hr1, hr2⟩ := hcut
  obtain ⟨r1', hr1', hr2'⟩ := lift_t_seed_as T f
  have heq1 : r1 = r1' := evalsTo_det hr1 hr1'
  subst heq1
  have hcut_eq : cut = Tree.fork (Tree.stem SeedTree.t_seed_as_apply) (Tree.fork Tree.leaf (Tree.fork T f)) :=
    evalsTo_det hr2 hr2'
  subst hcut_eq
  unfold EvalsTo mStart
  have h1 : mStep (Machine.run (Tree.fork (Tree.stem SeedTree.t_seed_as_apply) (Tree.fork Tree.leaf (Tree.fork T f))) x []) =
      Machine.run SeedTree.t_seed_as_apply x [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x] := rfl
  have h2 : mStep (Machine.run SeedTree.t_seed_as_apply x [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) =
      Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem SeedTree.t_pair_snd)), Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x] := rfl
  have h3 : mSettle (Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem SeedTree.t_pair_snd)), Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) =
      Machine.run (Tree.fork (Tree.stem SeedTree.t_pair_snd) (Tree.fork Tree.leaf x)) (Tree.fork T f) [] := by
    rw [mSettle_stem]
    change mSettle (Machine.run (Tree.stem (Tree.stem SeedTree.t_pair_snd)) (Tree.fork Tree.leaf x)
      [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) = _
    rw [mSettle_stem]
    exact mSettle_fork _ _ _ _
  have h4 : mStep (Machine.run (Tree.fork (Tree.stem SeedTree.t_pair_snd) (Tree.fork Tree.leaf x)) (Tree.fork T f) []) =
      Machine.run SeedTree.t_pair_snd (Tree.fork T f) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have h5 : mStep (Machine.run SeedTree.t_pair_snd (Tree.fork T f) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      Machine.run (Tree.fork Tree.leaf SeedTree.t_test) T [Frame.to f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have h6 : mStep (Machine.run (Tree.fork Tree.leaf SeedTree.t_test) T [Frame.to f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      Machine.run SeedTree.t_test f [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  rw [reaches_iff_step, h1, reaches_iff_step, h2, ← reaches_of_settle, h3,
      reaches_iff_step, h4, reaches_iff_step, h5, reaches_iff_step, h6,
      reaches_iff_step]
  cases f with
  | leaf =>
    simp [SeedTree.t_test, mStep, mSettle_fork, mRule, mDeliver]
  | stem c =>
    have hs : mStep (Machine.run SeedTree.t_test (Tree.stem c) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.stem c))]) =
        Machine.run Tree.leaf c [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.stem c))] := rfl
    rw [hs, ← reaches_of_settle, mSettle_leaf, reaches_of_settle]
    simp [mDeliver]
  | fork a b =>
    have hs : mStep (Machine.run SeedTree.t_test (Tree.fork a b) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.fork a b))]) =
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
-- 3. Master Soundness Proofs & Consistency Corollaries
-- ================================================================

/-- OPEN PROOF TARGET 1: Core soundness of exported `SeedTree.t_seed_check`. -/
theorem seed_check_sound_proved :
    ∀ depth fuel T v,
      EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) T v tTrue →
      SemInhabits T v := by
  sorry

/-- PROVED COROLLARY (zero extra `sorry`): `Empty` is uninhabited. -/
theorem seed_no_empty_proved :
    ∀ depth fuel v,
      ¬ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) tEmpty v tTrue := by
  intro depth fuel v h
  exact seed_check_sound_proved depth fuel tEmpty v h (fun _ => False) TySem.empty

/-- PROVED COROLLARY (zero extra `sorry`): `Unit → Empty` is uninhabited. -/
theorem seed_no_unit_to_empty_proved :
    ∀ depth fuel f,
      ¬ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) (tFn tUnit tEmpty) f tTrue := by
  intro depth fuel f h
  have hsem := seed_check_sound_proved depth fuel (tFn tUnit tEmpty) f h
  have hty : TySem (tFn tUnit tEmpty)
      (fun g => ∀ a, a = Tree.leaf → ∃ y, EvalsTo g a y ∧ False) :=
    TySem.pi tUnit (Tree.fork Tree.leaf tEmpty) (fun a => a = Tree.leaf) (fun _ _ => False)
      TySem.unit
      (fun a _ => ⟨tEmpty, evals_K tEmpty a⟩)
      (fun a B _ hB => by
        have heq : B = tEmpty := evalsTo_det hB (evals_K tEmpty a)
        subst heq
        exact TySem.empty)
  obtain ⟨_, _, hfalse⟩ := hsem _ hty Tree.leaf rfl
  exact hfalse

/-- PROVED COROLLARY (zero extra `sorry`): `Eq(0, 1)` is uninhabited. -/
theorem seed_no_false_eq_proved :
    ∀ depth fuel v,
      ¬ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel)
          (tEq (natToTree 0) (natToTree 1)) v tTrue := by
  intro depth fuel v h
  have hsem := seed_check_sound_proved depth fuel (tEq (natToTree 0) (natToTree 1)) v h
  have ⟨_, heq⟩ := hsem _ (TySem.eq (natToTree 0) (natToTree 1))
  cases heq

/-- OPEN PROOF TARGET 2: Module soundness of exported `SeedTree.t_seed_T0`. -/
theorem seed_check_module_sound_proved :
    ∀ depth fuel entries,
      EvalsTo3 SeedTree.t_seed_T0 (natToTree depth) (natToTree fuel) entries tTrue →
      AllInhabit entries := by
  sorry

/-- Master proof bundle satisfying `Spec.SeedSpec`. -/
theorem seedProofs : SeedSpec := {
  seed_as_identity        := seed_as_identity_proved
  seed_check_sound        := seed_check_sound_proved
  seed_no_empty           := seed_no_empty_proved
  seed_no_unit_to_empty   := seed_no_unit_to_empty_proved
  seed_no_false_eq        := seed_no_false_eq_proved
  seed_check_module_sound := seed_check_module_sound_proved
}

#print axioms DispSeed.seed_as_identity_proved
#print axioms DispSeed.seedProofs

end DispSeed
