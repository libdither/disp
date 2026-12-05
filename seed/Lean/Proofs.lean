/-
  Disp Verified Seed (`T_0`): proofs of `SeedSpec` (Lean 4)
  =========================================================
  Every statement of `Spec.lean`, proved with no `sorry` and no axiom beyond Lean's own.

  How the proof is put together:
    `Lift.lean`, `SeedLift.lean`  each def of `seed.disp` as a host function, with a checked
                                  derivation that the exported tree computes it (generated
                                  by `seed/lift.ts`)
    `Sem.lean`                    a reading of type codes that brackets `TySem` (`bridge`)
    `Model.lean`                  what the checker's helpers mean
    `Sound.lean`                  the engine is sound, by induction on fuel
    this file                     the two entry points, and the `seed_as` identity
-/
import Tree
import SeedTree
import Lift
import SeedLift
import Spec
import Sem
import Model
import Sound

namespace DispSeed
open SeedTree SeedLift

-- ================================================================
-- 1. `seed_as(T, f)` behaves as `f`
-- ================================================================

theorem seed_as_identity_proved :
    ∀ T f cut x v,
      EvalsTo2 SeedTree.t_seed_as T f cut →
      (EvalsTo cut x v ↔ EvalsTo f x v) := by
  intro T f cut x v hcut
  obtain ⟨r1, hr1, hr2⟩ := hcut
  have heq1 : r1 = seed_as_c1 T := evalsTo_det hr1 (seed_as_l1 T)
  subst heq1
  have hcut_eq : cut = Tree.fork (Tree.stem SeedTree.t_seed_as_apply) (Tree.fork Tree.leaf (Tree.fork T f)) :=
    evalsTo_det hr2 (seed_as_l2 T f)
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
-- 2. `seed_check` and `seed_check_module` are sound
-- ================================================================

theorem seed_check_eval {depth fuel T v r : Tree}
    (h : EvalsTo4 t_seed_check depth fuel T v r) : r = seed_check_m depth fuel T v := by
  obtain ⟨r3, ⟨r2, ⟨r1, h1, h2⟩, h3⟩, h4⟩ := h
  have e1 := evalsTo_det h1 (seed_check_l1 depth)
  subst e1
  have e2 := evalsTo_det h2 (seed_check_l2 depth fuel)
  subst e2
  have e3 := evalsTo_det h3 (seed_check_l3 depth fuel T)
  subst e3
  exact evalsTo_det h4 (seed_check_l4 depth fuel T v)

theorem seed_check_m_sound {depth fuel T v : Tree}
    (h : seed_check_m depth fuel T v = Tree.leaf) : SemInhabits T v := by
  intro P hP
  exact (bridge hP _ v).1 (engine_check_sound h)

/-- Core soundness of exported `SeedTree.t_seed_check`. -/
theorem seed_check_sound_proved :
    ∀ depth fuel T v,
      EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) T v tTrue →
      SemInhabits T v := by
  intro depth fuel T v h
  exact seed_check_m_sound (seed_check_eval h).symm

/-- Corollary: `Empty` is uninhabited. -/
theorem seed_no_empty_proved :
    ∀ depth fuel v,
      ¬ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) tEmpty v tTrue := by
  intro depth fuel v h
  exact seed_check_sound_proved depth fuel tEmpty v h (fun _ => False) TySem.empty

/-- Corollary: `Unit → Empty` is uninhabited. -/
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

/-- Corollary: `Eq(0, 1)` is uninhabited. -/
theorem seed_no_false_eq_proved :
    ∀ depth fuel v,
      ¬ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel)
          (tEq (natToTree 0) (natToTree 1)) v tTrue := by
  intro depth fuel v h
  have hsem := seed_check_sound_proved depth fuel (tEq (natToTree 0) (natToTree 1)) v h
  have ⟨_, heq⟩ := hsem _ (TySem.eq (natToTree 0) (natToTree 1))
  cases heq

theorem add_cert_sound {n : Nat} {certs T v : Tree}
    (hC : CertsSat n certs) (hlo : BLo (n + 1) T v) :
    CertsSat n (add_cert_m certs T v) := by
  have hup : BUp (n + 1) T v := BLo_BUp (n + 1) T v hlo
  have hCuts1 : EnvSat [] n (Tree.fork (Tree.fork (natToTree 11) (Tree.fork (Tree.fork (Tree.stem T) (Tree.stem v)) Tree.leaf)) (pair_snd_m certs)) :=
    EnvSat.cons (LayerSat.cert (Den.conc T) (Den.conc v) hup) hC.2
  unfold add_cert_m
  refine selT_ind (P := CertsSat n) (fun c => ?_) (fun _ => ⟨hC.1, hCuts1⟩)
  obtain ⟨_, c⟩ := and_inv c
  obtain ⟨c1, c⟩ := and_inv c
  obtain ⟨c2, c3⟩ := and_inv c
  obtain ⟨tg, td, rfl⟩ := is_fork_inv c1
  have etg : tg = natToTree 8 := tree_eq_inv _ _ c2
  subst etg
  obtain ⟨TA, TF, rfl⟩ := is_fork_inv c3
  have hpi : ∀ a, BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo v a y ∧ BUp n B y :=
    BUp_to_UpK hup
  exact ⟨EnvSat.cons (LayerSat.total (Den.conc v) (Den.conc TA) (Den.conc TF) hpi) hC.1, hCuts1⟩

theorem module_go_sound (depth fuel : Tree) :
    ∀ entries certs, CertsSat (flen fuel) certs →
      seed_check_module_go_m entries certs depth fuel = Tree.leaf → AllInhabit entries := by
  intro entries
  induction entries with
  | leaf =>
    intro _ _ _
    exact AllInhabit.nil
  | stem xs _ =>
    intro _ _ h
    exact Tree.noConfusion h
  | fork xl xr _ ihr =>
    intro certs hC h
    have h' : selT (selT (selT (is_fork_m xl) (is_fork_m (pair_snd_m xl)) (Tree.stem Tree.leaf))
          (Tree.stem Tree.leaf) Tree.leaf) (Tree.stem Tree.leaf)
        (selT (seed_engine_m fuel certs (RChk Tree.leaf depth Tree.leaf (Tree.stem (pair_fst_m (pair_snd_m xl)))
            (Tree.stem (pair_snd_m (pair_snd_m xl))) Tree.leaf))
          (seed_check_module_go_m xr (add_cert_m certs (pair_fst_m (pair_snd_m xl)) (pair_snd_m (pair_snd_m xl))) depth fuel)
          (Tree.stem Tree.leaf)) = Tree.leaf := h
    replace h' := selT_cases h'
    rcases h' with ⟨_, h'⟩ | ⟨hg, h'⟩
    · exact Tree.noConfusion h'
    obtain ⟨g1, g2⟩ := and_inv (not_false_inv hg)
    obtain ⟨name, tvp, rfl⟩ := is_fork_inv g1
    obtain ⟨T, v, e⟩ := is_fork_inv g2
    have e' : tvp = Tree.fork T v := e
    subst e'
    obtain ⟨hchk, hrest⟩ := and_inv h'
    have hlo : BLo (flen fuel + 1) T v := engine_check_in_sound hC hchk
    exact AllInhabit.cons name T v xr (fun P hP => (bridge hP _ v).1 hlo)
      (ihr _ (add_cert_sound hC hlo) hrest)

theorem module_m_sound (depth fuel : Tree) :
    ∀ entries, seed_check_module_m depth fuel entries = Tree.leaf → AllInhabit entries :=
  fun entries h => module_go_sound depth fuel entries (Tree.fork Tree.leaf Tree.leaf) (certsSat_nil _) h

/-- Module soundness of exported `SeedTree.t_seed_T0`. -/
theorem seed_check_module_sound_proved :
    ∀ depth fuel entries,
      EvalsTo3 SeedTree.t_seed_T0 (natToTree depth) (natToTree fuel) entries tTrue →
      AllInhabit entries := by
  intro depth fuel entries h
  obtain ⟨r2, ⟨r1, h1, h2⟩, h3⟩ := h
  have e1 := evalsTo_det h1 (seed_check_module_l1 _)
  subst e1
  have e2 := evalsTo_det h2 (seed_check_module_l2 _ _)
  subst e2
  have e3 : tTrue = seed_check_module_m _ _ entries :=
    evalsTo_det h3 (seed_check_module_l3 _ _ entries)
  exact module_m_sound _ _ entries e3.symm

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
