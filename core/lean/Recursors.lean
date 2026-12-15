/- The two recursion rules use the same step-indexed model as ordinary Pi application. -/
import Model

namespace DispCore
open KernelTree KernelLift

set_option maxRecDepth 100000

abbrev sealedFn (head data : Tree) := Tree.fork (Tree.stem head) (Tree.fork Tree.leaf data)

theorem den_sealed {ρ : List Tree} (head : Tree) {v x} (h : Den ρ v x) :
    Den ρ (v_fork_m (Tree.stem (Tree.stem head)) (v_fork_m tFalse v)) (sealedFn head x) :=
  den_v_fork (Den.conc _) (den_v_fork (Den.conc _) h)

-- The recursive result is available only to a caller with evidence that x : A.
theorem in_domain {n A x arg}
    (h : BLo n (tSigma A (sealedFn t_eq_with x)) arg) : BUp (n+1) A x := by
  have h' := BUp_upK (BLo_BUp (n+2) _ _ (BLo_le (Nat.le_add_right n 2) _ _ h))
  rw [tyKind_sigma] at h'
  obtain ⟨y, e, _, hy, he⟩ := h'
  have eq := BUp_upK (he (tEq y x) (evals_S (eq_with_l1 y) (evals_K x y) (eq_with_l2 y x)))
  rw [tyKind_eq] at eq
  exact (show y = x from eq.2) ▸ hy

theorem tree_ih_sound {ρ n env A F f x TA TF fn c}
    (ok : EnvSat ρ n env) (ha : Den ρ A TA) (hf : Den ρ F TF) (hd : Den ρ f fn) (hx : Den ρ x c)
    (ih : BUp (n+1) TA c → ∃ T y, EvalsTo TF c T ∧ EvalsTo fn c y ∧ BUp n T y) :
    EnvSat ρ n (Ops_tree_ih_m env A F f x) := by
  have delay : ∀ {v g}, Den ρ v g →
      Den ρ (v_fork_m (v_stem_m (v_fork_m tFalse v)) (v_fork_m tFalse x)) (delayed_m g c) :=
    fun h => den_v_fork (den_v_stem (den_v_fork (Den.conc _) h)) (den_v_fork (Den.conc _) hx)
  refine envSat_push_facts ok (LayerSat.pi (delay hd)
    (den_sealed t_Sigma_h (den_v_fork ha (den_sealed t_eq_with hx))) (delay hf) ?_)
  intro arg harg T ht
  obtain ⟨U, y, hu, hy, hb⟩ := ih (in_domain harg)
  have eq : T = U := evalsTo_det ht (evals_S (evals_K TF arg) (evals_K c arg) hu)
  subst U
  exact ⟨y, evals_S (evals_K fn arg) (evals_K c arg) hy, hb⟩

private theorem pi_sem {lvl A F P} (h : TySem lvl (tPi A F) P) :
    ∃ PA, ∃ PB : Tree → Tree → Prop, TySem lvl A PA ∧ (∀ a, PA a → ∃ T, EvalsTo F a T) ∧
      (∀ a T, PA a → EvalsTo F a T → TySem lvl T (PB a)) ∧
      (∀ f, P f ↔ ∀ a, PA a → ∃ y, EvalsTo f a y ∧ PB a y) := by
  generalize he : tPi A F = T at h
  induction h with
  | ext _ _ _ _ iff ih =>
    obtain ⟨PA, PB, ha, ht, hb, hp⟩ := ih he
    exact ⟨PA, PB, ha, ht, hb, fun v => (iff v).symm.trans (hp v)⟩
  | pred _ hp => exact absurd he.symm (hp.2.2.1 (Tree.fork A F))
  | eq _ _ => exact absurd he (wait_fork_ne t_Eq_h_ne_t_Pi_h.symm)
  | sigma _ _ _ _ _ _ _ _ _ => exact absurd he (wait_fork_ne t_Sigma_h_ne_t_Pi_h.symm)
  | univ _ _ => exact absurd he (wait_fork_ne t_Pi_h_ne_t_Univ_h)
  | w _ _ _ _ _ _ _ _ _ => exact absurd he (wait_fork_ne t_Pi_h_ne_t_W_h)
  | pi _ _ PA PB ha ht hb _ _ =>
    unfold tPi at he
    cases he
    exact ⟨PA, PB, ha, ht, hb, fun _ => Iff.rfl⟩

private theorem apply_pi {n A F f a} (hf : BLo (n+1) (tPi A F) f) (ha : BUp n A a) :
    ∃ T y, EvalsTo F a T ∧ EvalsTo f a y ∧ BLo n T y := by
  rw [BLo_succ, tyKind_pi] at hf
  rcases hf with h | ⟨k, P, ht, h⟩
  · exact h a ha
  obtain ⟨PA, PB, hA, tot, hB, hp⟩ := pi_sem ht
  have hpa := BUp_exact ha k PA hA
  obtain ⟨T, he⟩ := tot _ hpa
  obtain ⟨y, hy, hb⟩ := (hp _).mp h _ hpa
  exact ⟨T, y, he, hy, BLo_of_exact ⟨k, PB a, hB _ _ hpa he, hb⟩⟩

private theorem assume_pi {n A F f}
    (h : ∀ a, BLo n A a → ∃ T y, EvalsTo F a T ∧ EvalsTo f a y ∧ BUp n T y) :
    BUp n (tPi A F) f := by
  apply BUp_le (Nat.le_succ n)
  rw [BUp_succ, tyKind_pi]
  constructor
  · intro a ha T ht
    obtain ⟨U, y, hu, hy, hb⟩ := h a ha
    have eq := evalsTo_det hu ht
    subst U
    exact ⟨y, hy, hb⟩
  intro k P ht
  obtain ⟨PA, PB, hA, _, hB, hp⟩ := pi_sem ht
  apply (hp _).mpr
  intro a ha
  obtain ⟨U, y, hu, hy, hb⟩ := h a (BLo_of_exact ⟨k, PA, hA, ha⟩)
  exact ⟨y, hy, BUp_exact hb k (PB a) (hB _ _ ha hu)⟩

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
  cases B with
  | fork l r =>
    cases l with
    | leaf => exact ⟨r, evals_K r a, hr⟩
    | _ => obtain ⟨p, hp, ht⟩ := (reaches_append_iff (Machine.run _ a []) [Frame.res cont] T).mp hr; exact ⟨p, hp, by simpa [mDeliver, EvalsTo, mStart] using ht⟩
  | _ => obtain ⟨p, hp, ht⟩ := (reaches_append_iff (Machine.run _ a []) [Frame.res cont] T).mp hr; exact ⟨p, hp, by simpa [mDeliver, EvalsTo, mStart] using ht⟩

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

theorem w_rec_sound {n A B F step}
    (checked : BLo (n+1) (tPi A (wFamily B (tW A B) F)) step) :
    BLo (n+2) (tPi (tW A B) F) (w_rec_m step) := by
  apply BLo_of_LoK
  rw [tyKind_pi]
  intro w hw
  have h := BUp_upK hw
  rw [tyKind_w] at h
  change WUp (BLo n) (BUp n) A B w at h
  clear hw
  induction h with
  | sup a f ha total kids ih =>
    obtain ⟨T, u, ht, hu, h1⟩ := apply_pi checked ha
    obtain ⟨pos, hp, ht'⟩ := shape_inv ht
    have e := evalsTo_det ht' (evals_S (w_at_pos_l1 pos) (evals_K _ pos) (w_at_pos_l2 pos _))
    subst T
    have hf : BUp n (tPi pos (Tree.fork Tree.leaf (tW A B))) f := by
      apply assume_pi
      intro p hpos
      obtain ⟨child, hc⟩ := total _ hp p hpos
      exact ⟨_, _, evals_K _ p, hc, WUp_to_BUp_w (kids _ hp _ _ hpos hc)⟩
    obtain ⟨U, v, hU, hv, h2⟩ := apply_pi (BLo_le (Nat.le_succ n) _ _ h1) hf
    have e := evalsTo_det hU (evals_S (w_at_children_l1 f) (evals_K _ f) (w_at_children_l2 f _))
    subst U
    have hi : BUp n (tPi pos (compose_m F f)) (compose_m (w_rec_m step) f) := by
      apply assume_pi
      intro p hpos
      obtain ⟨c, hc⟩ := total _ hp _ hpos
      obtain ⟨C, y, he, hy, hb⟩ := ih _ hp _ _ hpos hc
      exact ⟨C, y, evals_S (evals_K F p) hc he, evals_S (evals_K _ p) hc hy,
        BUp_le (Nat.le_succ n) _ _ (BLo_BUp _ _ _ hb)⟩
    obtain ⟨V, y, hV, hy, h3⟩ := apply_pi (BLo_le (Nat.le_succ n) _ _ h2) hi
    exact ⟨V, y, delay_inv hV, w_rec_beta a f step u v y hu hv hy, BLo_le (Nat.le_succ n) _ _ h3⟩

end DispCore
