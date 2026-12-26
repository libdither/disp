/- The two recursion rules use the same step-indexed model as ordinary Pi application. -/
import MinModel

namespace DispCore
namespace MinCore
open MinTree MinLift DispCore.Effects DispCore.MinCore.Effects

set_option maxRecDepth 100000

theorem den_sealed {ρ : List Tree} (head : Tree) {v x} (h : Den ρ v x) :
    Den ρ (v_fork_m (Tree.stem (Tree.stem head)) (v_fork_m tFalse v)) (sealedFn head x) :=
  den_v_fork (Den.conc _) (den_v_fork (Den.conc _) h)

set_option maxHeartbeats 4000000

def secondField (F x y : Tree) := sealedFn (delayed_m F x) y

private theorem advance_inv {m r} (k : Nat) (h : Reaches m r) : Reaches (mAdvance k m) r := by
  induction k generalizing m with
  | zero => exact h
  | succ k ih => exact ih ((reaches_iff_step m r).mp h)

theorem sigma_start (A F x y : Tree) :
    mAdvance 66 (mStart (tSigma A F) (.fork x y)) =
      Machine.run (.fork (.stem (.fork (.stem (.fork .leaf t_and_then)) A))
        (.fork .leaf (secondField F x y))) x [] := by
  -- Separate the two projections of the family from the projections of its argument.
  let first := Tree.fork (.stem (.fork .leaf t_and_then)) A
  let call := Tree.fork (.stem (.fork .leaf (.stem (.stem first)))) tFalse
  let fields := Tree.fork x y
  let pending := Machine.run t_pair_fst fields
    [.res (delayed_c1 F), .res t_seal, .s t_pair_snd fields, .res call, .s t_pair_fst fields]
  have prepare : mAdvance 51 (mStart (tSigma A F) fields) = pending := by
    cases A <;> cases F <;> rfl
  have start : mAdvance 15 pending =
      mDeliver x [.res (.fork (.stem first) (.fork .leaf (secondField F x y)))] := by
    cases x <;> cases y <;> rfl
  rw [show 66 = 51+15 from rfl, mAdvance_add, prepare, start, mDeliver_res]

theorem sigma_split {A F x y r} (e : EvalsTo (tSigma A F) (.fork x y) r) :
    ∃ m, EvalsTo A x m ∧ Seq m (secondField F x y) r := by
  have h := advance_inv 66 e
  rw [sigma_start] at h
  have h' := reaches_run_fork_inv (reaches_run_fork_inv h)
  rw [mRule_SK] at h'
  obtain ⟨m, t, hm, ht, seq⟩ := (and_then_s (mStart A x) (.fork .leaf (secondField F x y)) x r).mp
    (deliver_S_notK_inv (by intro w h; cases h) h')
  cases evalsTo_det ht (evals_K _ _)
  exact ⟨m, hm, seq⟩

theorem field_eval {B F x y r} (family : EvalsTo F x B)
    : EvalsTo (secondField F x y) tTrue r ↔ EvalsTo B y r := by
  have call : EvalsTo (delayed_m F x) tTrue B := evals_S (evals_K _ _) (evals_K _ _) family
  exact sealed_eval call

theorem pair_second_inv {B x y r} (h : EvalsTo (secondField (.fork .leaf B) x y) tTrue r) :
    EvalsTo B y r := (field_eval (evals_K _ _)).mp h

theorem pair_up {n A B x y} (h : BUp (n+1) (tPair A B) (.fork x y)) :
    BUp (n+1) A x ∧ BUp (n+1) B y := by
  obtain ⟨left, ⟨r, e, ok⟩, _⟩ := BUp_and_then_inv h (fun _ => sigma_split)
  exact ⟨left, BUp_of_effUpK (pair_second_inv e) ok⟩

-- Evidence for a recursive call identifies its argument with the child.
theorem in_domain {n A x arg}
    (h : BLo n (tSigma A (sealedFn t_eq_with x)) arg) : BUp (n+1) A x := by
  have up := BLo_BUp _ _ _ (BLo_le (Nat.le_succ n) _ _ h)
  cases arg with
  | leaf =>
    obtain ⟨⟨_, e, ok⟩, _⟩ := up
    rw [evalsTo_det e (show EvalsTo _ _ tFalse from ⟨12, rfl⟩)] at ok
    cases ok
  | stem =>
    obtain ⟨⟨_, e, ok⟩, _⟩ := up
    rw [evalsTo_det e (show EvalsTo _ _ tFalse from ⟨13, rfl⟩)] at ok
    cases ok
  | fork a b =>
    obtain ⟨left, ⟨r, e, ok⟩, _⟩ := BUp_and_then_inv up (fun _ => sigma_split)
    have call : EvalsTo (sealedFn t_eq_with x) a (tEq a x) := evals_S (Eq_l1 a) (evals_K _ _) (Eq_l2 _ _)
    have hb := (field_eval call).mp e
    have ty : EffTy 0 (tEq a x) (fun v => EvalsTo (tEq a x) v tTrue) := by
      apply tySemEff_bool
      intro v s hv
      rw [evalsTo_det hv (Eq_l3 _ _ _)]
      exact tree_eq_bool (.fork v a) (.fork .leaf x)
    have success := BUp_exact (BUp_of_effUpK hb ok) _ _ ty
    exact (tEq_eval_true_inv success).2 ▸ left

theorem tree_ih_sound {ρ n env A F f x TA TF fn c}
    (ok : EnvSat ρ n env) (ha : Den ρ A TA) (hf : Den ρ F TF) (hd : Den ρ f fn) (hx : Den ρ x c)
    (ih : BUp (n+1) TA c → ∃ T y, EvalsTo TF c T ∧ EvalsTo fn c y ∧ BUp n T y) :
    EnvSat ρ n (tree_ih_m env A F f x) := by
  have delay : ∀ {v g}, Den ρ v g →
      Den ρ (v_fork_m (v_stem_m (v_fork_m tFalse v)) (v_fork_m tFalse x)) (delayed_m g c) :=
    fun h => den_v_fork (den_v_stem (den_v_fork (Den.conc _) h)) (den_v_fork (Den.conc _) hx)
  unfold tree_ih_m
  refine selT_ind (P := EnvSat ρ n) (fun h => ?_) (fun _ => ok)
  obtain ⟨v, hv⟩ := is_stem_inv h
  rw [hv]
  have eq := den_sealed t_eq_with hx
  obtain ⟨R, e, hr⟩ := eval_mach_sim (n := 0) (steps := natToTree 512) EnvSat.empty
    (sim_den (.run (.conc t_Sigma) ha (.to eq .nil))) hv
  have target := reaches_of_evalsTo t_Sigma TA _ [.to (sealedFn t_eq_with c)] _ (Sigma_l1 TA)
    (show Reaches (mDeliver (Sigma_c1 TA) [.to (sealedFn t_eq_with c)]) (tSigma TA (sealedFn t_eq_with c))
      from Sigma_l2 TA (sealedFn t_eq_with c))
  rw [mAdvance_det e target] at hr
  refine envSat_push ok (LayerSat.pi (delay hd) hr (delay hf) ?_)
  intro arg harg T ht
  obtain ⟨U, y, hu, hy, hb⟩ := ih (in_domain harg)
  have eq : T = U := evalsTo_det ht (evals_S (evals_K TF arg) (evals_K c arg) hu)
  subst U
  exact ⟨y, evals_S (evals_K fn arg) (evals_K c arg) hy, hb⟩

abbrev wFamily (B W F : Tree) :=
  Tree.fork (Tree.stem (sealedFn t_w_at_shape (Tree.fork W F))) B

-- A W assumption quantifies over terminating B(a). Recover this evaluation
-- from the checked step's first Pi, even if the family is partial elsewhere.
private theorem shape_inv {B W F a T} (h : EvalsTo (wFamily B W F) a T) :
    ∃ pos, EvalsTo B a pos ∧
      EvalsTo (sealedFn t_w_at_pos (Tree.fork a (Tree.fork W F))) pos T := by
  let data := Tree.fork W F
  let cont := sealedFn t_w_at_pos (Tree.fork a data)
  have hc : EvalsTo (sealedFn t_w_at_shape data) a cont :=
    evals_S (w_at_shape_l1 a) (evals_K data a) (w_at_shape_l2 a data)
  unfold EvalsTo mStart at h
  rw [reaches_iff_step] at h
  obtain ⟨v, hv, hr⟩ := (reaches_append_iff (Machine.run (sealedFn t_w_at_shape data) a [])
    [Frame.s B a] T).mp h
  have e := evalsTo_det hc hv
  subst v
  exact deliver_sealed_inv hr

private theorem delay_inv {F x u T} (h : EvalsTo (delayed_m F x) u T) : EvalsTo F x T := by
  unfold EvalsTo mStart at h
  rw [reaches_iff_step] at h
  cases F with
  | fork l r =>
    cases l with
    | leaf =>
      have e := mAdvance_det (reaches_of_step h) (show EvalsTo (delayed_m (Tree.fork Tree.leaf r) x) u r from evals_S_K (evals_K _ u))
      exact e.symm ▸ evals_K r x
    | _ => exact h
  | _ => exact h

-- Induction on children needs only application and the two introduction
-- rules. It is independent of the representation of a typing judgment.
private theorem w_induction {lo up : Effects.Rel} {A B F step w}
    (widen : ∀ T v, lo T v → up T v)
    (app : ∀ {D G g}, lo (tPi D G) g → Effects.PiLo lo up D G g)
    (arr : ∀ {D G g}, Effects.PiLo up lo D G g → up (tPi D G) g)
    (tree : ∀ {child}, WUp lo up A B child → up (tW A B) child)
    (checked : Effects.PiLo lo up A (wFamily B (tW A B) F) step)
    (h : WUp lo up A B w) :
    ∃ T y, EvalsTo F w T ∧ EvalsTo (sealedFn t_w_rec_h step) w y ∧ lo T y := by
  induction h with
  | sup a f ha total kids ih =>
    obtain ⟨T, u, ht, hu, h1⟩ := checked _ ha
    obtain ⟨pos, hp, ht'⟩ := shape_inv ht
    have e := evalsTo_det ht' (evals_S (w_at_pos_l1 pos) (evals_K _ pos) (w_at_pos_l2 pos _))
    subst T
    have hf : up (tPi pos (Tree.fork Tree.leaf (tW A B))) f := by
      apply arr
      intro p hpos
      obtain ⟨child, hc⟩ := total _ hp p hpos
      exact ⟨_, _, evals_K _ p, hc, tree (kids _ hp _ _ hpos hc)⟩
    obtain ⟨U, v, hU, hv, h2⟩ := app h1 _ hf
    have e := evalsTo_det hU (evals_S (w_at_children_l1 f) (evals_K _ f) (w_at_children_l2 f _))
    subst U
    have hi : up (tPi pos (compose_m F f)) (compose_m (sealedFn t_w_rec_h step) f) := by
      apply arr
      intro p hpos
      obtain ⟨c, hc⟩ := total _ hp _ hpos
      obtain ⟨C, y, he, hy, hb⟩ := ih _ hp _ _ hpos hc
      exact ⟨C, y, evals_S (evals_K F p) hc he, evals_S (evals_K _ p) hc hy,
        widen _ _ hb⟩
    obtain ⟨V, y, hV, hy, h3⟩ := app h2 _ hi
    exact ⟨V, y, delay_inv hV, w_rec_beta a f step u v y hu hv hy, h3⟩

namespace Effects

theorem apply_pi {n A F f} (h : BLo (n+1) (tPi A F) f) : PiLo (BLo n) (BUp n) A F f := by
  obtain ⟨r, e, ok⟩ := BLo_effLoK h
  rw [evalsTo_det e (pi_eval A F f)] at ok
  cases ok with
  | forall_ app => exact app

theorem assume_pi {n A F f} (h : PiLo (BUp n) (BLo n) A F f) : BUp n (tPi A F) f := by
  apply BUp_le (Nat.le_succ n)
  refine BUp_of_effUpK (pi_eval A F f) (.forall_ ?_ (eff_pure_eval _) .eff_t)
  intro a ha T ht
  obtain ⟨U, y, hu, hy, hb⟩ := h a ha
  cases evalsTo_det hu ht
  exact ⟨y, hy, hb⟩

theorem assume_w {n A B w} (h : WUp (BLo n) (BUp n) A B w) : BUp n (tW A B) w :=
  BUp_le (Nat.le_succ n) _ _ (BUp_of_effUpK (w_eval A B w) (.in_w h (eff_pure_eval _) .eff_t))

theorem w_rec_sound {n A B F step}
    (checked : BLo (n+1) (tPi A (wFamily B (tW A B) F)) step) :
    PiLo (BLo (n+1)) (BUp (n+1)) (tW A B) F (sealedFn t_w_rec_h step) := by
  intro w hw
  obtain ⟨⟨r, e, ok⟩, _⟩ := hw
  rw [evalsTo_det e (w_eval A B w)] at ok
  cases ok with
  | in_w h =>
    obtain ⟨T, y, ht, hy, hb⟩ := w_induction (BLo_BUp n)
      (fun q => apply_pi (BLo_le (Nat.le_succ n) _ _ q))
      assume_pi assume_w (apply_pi checked) h
    exact ⟨T, y, ht, hy, BLo_le (Nat.le_succ n) _ _ hb⟩

end Effects
end MinCore
end DispCore
