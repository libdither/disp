/-
  Disp Minimal Reference Kernel (`core/min_kernel.disp`): Modular Handler Soundness (Lean 4)
  ==========================================================================================
  Flat-store-only, no StepGoal, no MemoEval, no Prism/H_* boilerplate.
-/
import Lean
import Tree
import Lift
import Semantics
import Sem
import MinTree
import MinLift
import MinSpec
import MinModel
import MinRecursors

namespace DispCore
namespace MinCore
open MinTree MinLift DispCore.Effects DispCore.MinCore.Effects

set_option maxRecDepth 100000
set_option linter.unusedSimpArgs false

local notation "N1" => Tree.fork Tree.leaf Tree.leaf
local notation "N2" => Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)
local notation "N3" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))
local notation "N4" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))
local notation "N5" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))
local notation "N6" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))
local notation "N7" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))
local notation "N8" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))
local notation "N9" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))
local notation "N10" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))))
local notation "N11" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))))
local notation "N12" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))))))
local notation "N13" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))))))
local notation "N14" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))))))))

private theorem selT_ne {c a b : Tree} (h : c ≠ Tree.leaf) : selT c a b = b := by
  cases c <;> first | exact absurd rfl h | rfl

private theorem selT_false_inv {c a : Tree} (h : selT c a (Tree.stem Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ a = Tree.leaf := by
  rcases selT_cases h with ⟨hc, ha⟩ | ⟨_, hf⟩
  · exact ⟨hc, ha⟩
  · exact Tree.noConfusion hf

private theorem selT_or_right (c : Tree) {b : Tree} (hb : b = Tree.leaf) :
    selT c Tree.leaf b = Tree.leaf := by
  subst hb; cases c <;> rfl

-- ================================================================
-- 1. Proof size, Goal Soundness, and Handler Soundness Interfaces
-- ================================================================

def proofSize : Tree → Nat
  | Tree.leaf => 0
  | Tree.stem x => proofSize x + 1
  | Tree.fork l r => max (proofSize l) (proofSize r) + 1

/-- A positive goal must terminate with a true effect. Validity constrains
    every result reachable by inverse simulation, including continuations. -/
def GoalResult (N : Nat) (ρ : List Tree) (goal : Tree) : Prop :=
  match valid_goal_m goal with
  | .leaf => ∀ j, pair_fst_m (pair_snd_m goal) = natToTree j → ∀ r,
      InvSim r ρ (pair_snd_m (pair_snd_m (pair_snd_m goal))) → ValidEff j r
  | _ => ∀ M, Sim ρ (pair_snd_m goal) M → ∃ r, Reaches M r ∧ EffLoK (BLo N) (BUp N) r

def GoalOk (N : Nat) (ρ : List Tree) (env goal : Tree) : Prop :=
  EnvSat ρ N env → GoalResult N ρ goal

theorem valid_neg {goal} (h : valid_goal_m goal ≠ .leaf) : valid_goal_m goal = tFalse := by
  unfold valid_goal_m at *
  by_cases fork : is_fork_m goal = .leaf
  · rw [selT_pos fork] at *
    exact (tree_eq_bool _ _).resolve_left h
  exact selT_neg fork

theorem eff_mode {goal} (tag : tree_eq_m (pair_fst_m goal) .leaf = .leaf) :
    valid_goal_m goal ≠ .leaf := by
  intro h
  obtain ⟨_,rfl⟩ := tagged_inv h
  cases tag

theorem goal_call_sound {n ρ tv vv T x} (h : GoalResult n ρ (goal_call_m tv vv))
    (ht : Den ρ tv T) (hv : Den ρ vv x) : BLo (n+1) T x :=
  .inl (h _ (sim_den (.run ht hv .nil)))

theorem goal_result_sound {n ρ tv fn arg T f x} (h : GoalResult n ρ (.fork .leaf (.fork N1 (.fork fn (.fork arg (.fork (.fork N1 tv) .leaf))))))
    (ht : Den ρ tv T) (hf : Den ρ fn f) (hx : Den ρ arg x) :
    ∃ y, EvalsTo f x y ∧ BLo (n+1) T y := by
  obtain ⟨r,hr,ok⟩ := h _ (sim_den (.run hf hx (.res ht .nil)))
  obtain ⟨y,e,rest⟩ := reaches_evals_inv hr
  rw [mDeliver_res] at rest
  exact ⟨y,e,.inl ⟨r,rest,ok⟩⟩

theorem goal_body_sound {n ρ fam fn arg F f x} (h : GoalResult n ρ (goal_body_m fam fn arg))
    (hF : Den ρ fam F) (hf : Den ρ fn f) (hx : Den ρ arg x) :
    ∃ D y, EvalsTo F x D ∧ EvalsTo f x y ∧ BLo (n+1) D y := by
  obtain ⟨r,hr,ok⟩ := h _ (sim_den (.run hf hx (.fam hF hx .nil)))
  obtain ⟨y,ey,rest⟩ := reaches_evals_inv hr
  rw [mDeliver] at rest
  obtain ⟨D,eD,done⟩ := reaches_evals_inv rest
  rw [mDeliver_to] at done
  exact ⟨D,y,eD,ey,.inl ⟨r,done,ok⟩⟩

def GoOk (N : Nat) (goM : Tree → Tree) : Prop :=
  ∀ ρ env goal pf,
    goM (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork goal pf)) = Tree.leaf →
    GoalOk N ρ env goal

/-- Soundness contract for any handler step or composed handler (`go -> goM -> frame -> Bool`). -/
def SoundHandler (hM : Tree → (Tree → Tree) → Tree → Tree) : Prop :=
  ∀ N0 N go goM ρ env goal op k,
    N0 < N →
    GoOk N0 goM →
    hM go goM (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork goal (Tree.fork op k))) = Tree.leaf →
    GoalOk N ρ env goal

theorem sim_done_inv {ρ : List Tree} {v : Tree} {M : Machine}
    (h : Sim ρ (Tree.fork Tree.leaf v) M) :
    ∃ t, Reaches M t ∧ Den ρ v t := by
  obtain ⟨M', hd, hr⟩ := h
  cases hd with
  | done hD => exact ⟨_, hr _ (reaches_done _), hD⟩

-- ================================================================
-- 2. Request decoding, environment updates and continuations
-- ================================================================

set_option maxHeartbeats 4000000

theorem ordinary_sound {ρ v t} (hd : Den ρ v t) (test : ordinary_m v = .leaf) :
    ¬ IsEffOp t := by
  rintro ⟨op,k,rfl⟩
  rcases or_inv test with leaf | test
  · cases v_is_leaf_sound leaf hd
  rcases or_inv test with stem | test
  · obtain ⟨_,e,_⟩ := v_is_stem_sound stem hd
    cases e
  obtain ⟨fork, nk⟩ := and_inv test
  obtain ⟨_,_,e,l,_⟩ := v_is_fork_sound fork hd
  exact v_not_k_sound nk l op (Tree.fork.inj e).1.symm

theorem request_sound {ρ v r p} (hd : Den ρ v r) (test : request_m v = .stem p) :
    ∃ tag a rest k t A b K, p = .fork tag (.fork a (.fork rest k)) ∧
      Den ρ tag t ∧ Den ρ a A ∧ Den ρ rest b ∧ Den ρ k K ∧
      r = tEffOp (.fork t (.fork A b)) K := by
  unfold request_m at test
  rcases selT_cases test with ⟨h1, test⟩ | ⟨_,bad⟩
  · rcases selT_cases test with ⟨h2, eq⟩ | ⟨_,bad⟩
    · obtain ⟨fork, h⟩ := and_inv h1
      obtain ⟨head, leaf⟩ := and_inv h
      obtain ⟨op, data⟩ := and_inv h2
      obtain ⟨_,_,rfl,l,k⟩ := v_is_fork_sound fork hd
      obtain ⟨_,_,rfl,z,o⟩ := v_is_fork_sound head l
      obtain ⟨_,_,rfl,t,d⟩ := v_is_fork_sound op o
      obtain ⟨_,_,rfl,a,b⟩ := v_is_fork_sound data d
      rw [v_is_leaf_sound leaf z]
      exact ⟨_,_,_,_,_,_,_,_,(Tree.stem.inj eq).symm,t,a,b,k,rfl⟩
    · cases bad
  · cases bad

theorem ty_fact_sound {ρ n env tag a rest t A b K}
    (he : EnvSat ρ n env) (ht : Den ρ tag t) (ha : Den ρ a A) (hb : Den ρ rest b)
    (ok : EffUpK (BLo n) (BUp n) (tEffOp (.fork t (.fork A b)) K)) :
    EnvSat ρ n (ty_fact_m env tag a rest) ∧ BUp (n+1) K tTrue := by
  constructor
  · unfold ty_fact_m
    refine selT_ind (P := EnvSat ρ n) (fun h => ?_) (fun _ => ?_)
    · obtain ⟨tag_eq, h⟩ := and_inv h
      have eq := tree_eq_inv _ _ tag_eq
      rw [eq] at ht
      obtain ⟨stem, nat⟩ := and_inv h
      obtain ⟨j, rfl⟩ := is_stem_inv stem
      obtain ⟨i, hi⟩ := Nat_inv nat
      change j = natToTree i at hi
      rw [den_conc_inv ht, den_conc_inv ha, hi] at ok
      subst j
      exact envSat_push he (.univ hb (univ_inv (j := i) ok).1)
    · refine selT_ind (P := EnvSat ρ n) (fun fork => ?_) (fun _ => he)
      obtain ⟨F,x,rfl,hf,hx⟩ := v_is_fork_sound fork hb
      refine selT_ind (P := EnvSat ρ n) (fun eq => ?_) (fun _ => ?_)
      · rw [tree_eq_inv _ _ eq] at ht
        rw [den_conc_inv ht] at ok
        cases ok with
        | forall_ app => exact envSat_push he (.pi hx ha hf app)
      · refine selT_ind (P := EnvSat ρ n) (fun eq => ?_) (fun _ => he)
        rw [tree_eq_inv _ _ eq] at ht
        rw [den_conc_inv ht] at ok
        cases ok with
        | in_w hw => exact envSat_push he (.w hx ha hf hw)
  · cases ok with
    | forall_ _ e hk | in_univ _ e hk | in_w _ e hk => exact BUp_of_effUpK e hk

theorem ty_result_sound {ρ n env v r} (he : EnvSat ρ n env) (hd : Den ρ v r)
    (ok : EffUpK (BLo n) (BUp n) r) : EnvSat ρ n (ty_result_m env v) := by
  unfold ty_result_m
  refine selT_ind (P := EnvSat ρ n) (fun test => ?_) (fun _ => ?_)
  · obtain ⟨p,eq⟩ := is_stem_inv test
    obtain ⟨tag,a,rest,k,t,A,b,K,rfl,ht,ha,hb,hk,rfl⟩ := request_sound hd eq
    obtain ⟨next,typed⟩ := ty_fact_sound he ht ha hb ok
    rw [eq]
    refine selT_ind (P := EnvSat ρ n) (fun _ => next) (fun _ => ?_)
    exact envSat_push next (.typed (.conc _) hk (BUp_le (Nat.le_succ n) _ _ typed))
  · refine selT_ind (P := EnvSat ρ n) (fun bad => ?_) (fun _ => he)
    obtain ⟨stem, h⟩ := and_inv bad
    obtain ⟨ordinary, h⟩ := and_inv h
    obtain ⟨nt, ne⟩ := and_inv h
    have no := ordinary_sound hd ordinary
    obtain ⟨z,rfl⟩ := is_stem_inv stem
    cases den_conc_inv hd
    cases ok with
    | pure_t => exact absurd (tree_eq_refl _) (not_inv nt)
    | eff_t => exact absurd (tree_eq_refl _) (not_inv ne)
    | _ => exact absurd ⟨_,_,rfl⟩ no

theorem inv_done {ρ v r} (inv : InvSim r ρ (.fork .leaf v)) : Den ρ v r := by
  rcases inv with bad | ⟨_,hd,hr⟩
  · cases bad
  cases hd with
  | done h => rw [mAdvance_det hr (reaches_done _)]; exact h

private theorem learn_eq_sound {ρ n env f x F X r} (he : EnvSat ρ n env)
    (hf : Den ρ f F) (hx : Den ρ x X) (e : EvalsTo F X r)
    (ok : EffUpK (BLo n) (BUp n) r) (eq : v_is_eq1_m f = .leaf) :
    EnvSat ρ n (assume_eq_pair_m env (pair_snd_m f) x) := by
  obtain ⟨a,ha,rfl⟩ := v_eq1_sound eq hf
  rw [evalsTo_det e (tree_eq_l2 a X)] at ok
  rcases tree_eq_bool a X with yes | no
  · cases tree_eq_inv _ _ yes
    exact assume_eq_pair_sound he ha hx
  · rw [no] at ok; cases ok

theorem ty_assume_base_sound {ρ n env tv vv T x}
    (he : EnvSat ρ n env) (hv : Den ρ vv x) (ht : Den ρ tv T)
    (up : BUp (n+1) T x) : EnvSat ρ n (ty_assume_base_m (.fork env (lenT ρ)) tv vv) := by
  have ht' := resolve_env_sound he ht
  have typed := envSat_push he (.typed hv ht' (BUp_le (Nat.le_succ n) _ _ up))
  obtain ⟨r,e,ok⟩ := up.1
  have inv : InvSim r ρ (.fork N1 (.fork (resolve_head_m (pair_snd_m env) tv) (.fork vv .leaf))) :=
    .inr ⟨_,.run ht' hv .nil,e⟩
  have run := m_steps_env_inv he (natToTree 64) inv
  unfold ty_assume_base_m
  have fst_ctx : pair_fst_m (.fork env (lenT ρ)) = env := rfl
  simp only [fst_ctx]
  simp only [pair_fst_m, pair_snd_m, triT] at run ⊢
  refine selT_ind (P := EnvSat ρ n) (fun _ => typed) (fun _ => ?_)
  refine selT_ind (P := EnvSat ρ n) (fun done => ?_) (fun _ => ?_)
  · obtain ⟨v,eq⟩ := tagged_leaf_inv done
    rw [eq]
    exact ty_result_sound typed (resolve_env_sound he (inv_done (eq ▸ run))) ok
  refine selT_ind (P := EnvSat ρ n) (fun test => ?_) (fun _ => ?_)
  · generalize m_steps_env_go_m (natToTree 64) env .leaf _ = m at run test ⊢
    rcases run with rfl | ⟨_,hd,hr⟩
    · cases test
    cases hd with
    | stuck hf hx hs =>
      cases hs with
      | nil => exact learn_eq_sound typed hf hx hr ok (and_inv (and_inv test).2).2
      | _ => cases test
    | _ => cases test
  refine selT_ind (P := EnvSat ρ n) (fun test => ?_) (fun _ => typed)
  have sem := decides_sound (steps := natToTree 64) he ht' test
  exact envSat_push typed (.pred hv ht' (BUp_exact up 0 _ sem))

theorem GoalResult.weaken {ρ ρ' n N goal} (ex : Ext ρ ρ') (le : n ≤ N)
    (h : GoalResult n ρ' goal) : GoalResult N ρ goal := by
  unfold GoalResult at h ⊢
  split at h
  · exact fun j e r inv => h j e r (invSim_ext ex inv)
  · intro m sm
    obtain ⟨r,hr,ok⟩ := h m (sim_ext ex sm)
    exact ⟨r,hr,effLo_mono (BLo_le le) (BUp_le le) ok⟩

theorem has_univ_le_sound {ρ n xs v T k} (h : ListSat ρ n xs) (hv : Den ρ v T)
    (e : env_has_univ_le_m xs v (natToTree k) = Tree.leaf) : ∃ P, TySem k T P := by
  induction h with
  | nil => exact Tree.noConfusion e
  | cons hl _ ih =>
    rw [env_has_univ_le_m] at e
    rcases or_inv e with hc | ht
    · obtain ⟨h1, h23⟩ := and_inv hc
      obtain ⟨h2, h3⟩ := and_inv h23
      obtain ⟨v', T', j, rfl, hd, P, hP⟩ := layer_inv7 hl (tree_eq_inv _ _ h1)
      have ev : v' = v := tree_eq_inv _ _ h2
      subst v'
      rw [den_det hd hv] at hP
      exact ⟨P, tySemEff_cumul (nat_not_lt_le (not_inv h3)) hP⟩
    · exact ih ht

theorem valid_ordinary {r j} (no : ¬ IsEffOp r) : ValidEff j r := by
  by_cases ht : r = tTrue
  · subst r; exact ⟨True,.pure_t trivial⟩
  by_cases he : r = tEffPure tTrue
  · subst r; exact ⟨True,.eff_t trivial⟩
  exact ⟨False,.other ht he no id⟩

theorem valid_call_sound {ρ n env f x F X st fs r j}
    (he : EnvSat ρ n env) (hf : Den ρ f F) (hx : Den ρ x X) (hs : DenStack ρ st fs)
    (e : Reaches (.run F X fs) r)
    (test : selT (returns_bool_m st f) .leaf
      (selT (is_leaf_m st)
        (selT (decides_m (.fork env (lenT ρ)) f (natToTree 64)) .leaf
          (selT (env_has_univ_le_m (pair_snd_m env) f (natToTree j)) .leaf
            (selT (is_stem_m (env_lookup_tagged_m (pair_snd_m env) N4 (.fork f (natToTree j))))
              (v_strict_subterm_m (deep_resolve_m (pair_snd_m env) x)
                (deep_resolve_m (pair_snd_m env) (pair_fst_m (env_lookup_tagged_m (pair_snd_m env) N4 (.fork f (natToTree j))))))
              tFalse))) tFalse) = .leaf) :
    ValidEff j r := by
  rcases or_inv test with bool | test
  · obtain ⟨_, hy, ey⟩ := reaches_evals_inv e
    apply valid_ordinary
    rcases final_stack hs (f := f) bool (final_eq hf hy) ey with rfl | rfl <;>
      rintro ⟨_,_,bad⟩ <;> cases bad
  obtain ⟨nil, test⟩ := and_inv test
  cases is_leaf_inv nil
  cases hs
  rcases or_inv test with dec | test
  · have t := tySemEff_cumul (Nat.zero_le j) (decides_sound he hf dec)
    exact tySemEff_valid.mp ⟨_,t⟩ X r e
  rcases or_inv test with known | test
  · exact tySemEff_valid.mp (has_univ_le_sound (EnvSat.entries he) hf known) X r e
  obtain ⟨some, sub⟩ := selT_false_inv test
  obtain ⟨orig, eq⟩ := is_stem_inv some
  obtain ⟨_,hl,tag,key,val⟩ := lookup_tagged_sat (EnvSat.entries he) eq
  obtain ⟨f',v,G,Y,i,rfl,hg,hy,ih⟩ := layer_inv4 hl tag
  obtain ⟨ef,ej⟩ := Tree.fork.inj key
  cases natToTree_inj ej
  subst f'
  rw [den_det hg hf] at ih
  rw [eq] at sub
  change v = orig at val
  subst orig
  exact ih X (strict_subterm_sound (deep_sound (EnvSat.entries he) hx)
    (deep_sound (EnvSat.entries he) hy) sub) r e

private theorem valid_sub_trans {a b c} (ab : Sub a b) (bc : Sub b c) : Sub a c := by
  induction bc with
  | refl => exact ab
  | stem _ ih => exact .stem ih
  | forkl _ ih => exact .forkl ih
  | forkr _ ih => exact .forkr ih

private theorem valid_strict_sub {a b} (h : StrictSub a b) : Sub a b := by
  rcases h with ⟨_, rfl, h⟩ | ⟨_, _, rfl, h | h⟩
  · exact .stem h
  · exact .forkl h
  · exact .forkr h

private theorem valid_sub_strict {a b c} (ab : Sub a b) (bc : StrictSub b c) : StrictSub a c := by
  rcases bc with ⟨_, rfl, h⟩ | ⟨_, _, rfl, h | h⟩
  · exact .inl ⟨_, rfl, valid_sub_trans ab h⟩
  · exact .inr ⟨_, _, rfl, .inl (valid_sub_trans ab h)⟩
  · exact .inr ⟨_, _, rfl, .inr (valid_sub_trans ab h)⟩

private theorem valid_branch {ρ n a b c} (yes : a = Tree.leaf → EnvSat ρ n b)
    (no : EnvSat ρ n c) : EnvSat ρ n (selT a b c) := by
  cases a
  · exact yes rfl
  · exact no
  · exact no

-- An outer induction hypothesis still covers descendants of the inner
-- variable when its whole range lies below the original outer argument.
theorem valid_ancestors_sound {ρ n env x X facts Y}
    (he : EnvSat ρ n env) (hx : Den ρ x X) (bound : Sub Y X) (sat : ListSat ρ n facts) :
    EnvSat (ρ ++ [Y]) n (valid_ancestors_m facts env x (lenT ρ)) := by
  induction sat with
  | nil => exact envSat_ext (ext_app ρ [Y]) he
  | cons hl _ ih =>
    rw [valid_ancestors_m]
    apply valid_branch
    · intro test
      obtain ⟨tag,sub⟩ := and_inv test
      obtain ⟨f,v,F,Z,j,rfl,hf,hv,old⟩ := layer_inv4 hl (tree_eq_inv _ _ tag)
      have parent := strict_subterm_sound (deep_sound (EnvSat.entries he) hx)
        (deep_sound (EnvSat.entries he) hv) sub
      have child : ∀ z, StrictSub z Y → ∀ r, EvalsTo F z r → ValidEff j r :=
        fun z h => old z (valid_sub_strict (valid_sub_trans (valid_strict_sub h) bound) parent)
      exact envSat_push ih (.valid (den_ext (ext_app ρ [Y]) hf)
        (Den.sym (symAt_len ρ Y [])) child)
    · exact ih

-- Deliver an arbitrary fresh value through the outer stack. Returning the
-- same symbol witnesses identity for every extension of the valuation.
private theorem strip_outer {ρ n env st fs steps}
    (he : EnvSat ρ n env) (hs : DenStack ρ st fs)
    (test : selT (is_leaf_m st) .leaf
      (tree_eq_m (eval_mach_m env steps (m_deliver_go_m st tFalse (.fork N2 (lenT ρ))))
        (.stem (.fork N2 (lenT ρ)))) = .leaf)
    (pre : List Frame) (m : Machine) (r : Tree) :
    Reaches (appendStack (pre ++ fs) m) r ↔ Reaches (appendStack pre m) r := by
  rcases or_inv test with nil | eq
  · cases is_leaf_inv nil
    cases hs
    rw [List.append_nil]
  have pass (a : Tree) : Reaches (mDeliver a fs) a := by
    have ex := ext_app ρ [a]
    have fresh := Den.sym (symAt_len ρ a [])
    obtain ⟨_,reached,den⟩ := eval_mach_sim (envSat_ext ex he)
      (sim_deliver (denStack_ext ex hs) fresh) (tree_eq_inv _ _ eq)
    rw [← den_det fresh den] at reached
    exact reached
  have append : appendStack (pre ++ fs) m = appendStack fs (appendStack pre m) := by
    cases m with
    | done v => exact mDeliver_append v pre fs
    | run => simp [appendStack]
  rw [append, reaches_append_iff]
  constructor
  · rintro ⟨a,ha,out⟩
    exact mAdvance_det (pass a) out ▸ ha
  · exact fun hr => ⟨r,hr,pass r⟩

theorem seq_thunk_sound {ρ n env st fs steps thunk}
    (he : EnvSat ρ n env) (hs : DenStack ρ st fs)
    (test : seq_thunk_m (.fork env (lenT ρ)) st steps = .stem thunk) :
    ∃ t, Den ρ thunk t ∧ ∀ M r, Reaches (appendStack fs M) r ↔
      ∃ a, Reaches M a ∧ Seq a t r := by
  unfold seq_thunk_m at test
  rcases selT_cases test with ⟨shape,test⟩ | ⟨_,bad⟩
  · obtain ⟨fork,h⟩ := and_inv shape
    obtain ⟨fr,tail,rfl⟩ := is_fork_inv fork
    obtain ⟨head,h⟩ := and_inv h
    obtain ⟨fork,nil⟩ := and_inv h
    obtain ⟨second,outer,e⟩ := is_fork_inv fork
    change tail = .fork second outer at e
    subst tail
    have eh : fr = .fork N1 (.stem t_and_then) := tree_eq_inv _ _ head
    subst fr
    cases hs with
    | res fn hs =>
      cases den_conc_inv fn
      cases hs with
      | to ht last =>
        cases Tree.stem.inj test
        exact ⟨_,ht,fun M r => (strip_outer (steps := steps) he last nil
          [.res t_and_then, .to _] M r).trans (and_then_to M _ r)⟩
      | res | fam => cases test
      | @s b x tb tx _ _ hb hx last =>
        obtain ⟨t,et,ht⟩ := eval_mach_sim he (sim_den (.run hb hx .nil)) (steps := steps) test
        refine ⟨t,ht,fun M r => (strip_outer (steps := steps) he last nil
          [.res t_and_then, .s tb tx] M r).trans ((and_then_s M tb tx r).trans ?_)⟩
        constructor
        · rintro ⟨a,u,ha,eu,seq⟩
          cases evalsTo_det et eu
          exact ⟨a,ha,seq⟩
        · rintro ⟨a,ha,seq⟩
          exact ⟨a,t,ha,et,seq⟩
  · cases bad

abbrev resolved (env f : Tree) := resolve_head_m (pair_snd_m env) f

theorem sequence_at_find {env nx inv m p} (steps) {P : Tree → Prop}
    (next : ∀ {cur}, P cur → P (m_step_env_m env inv cur)) (hm : P m)
    (test : sequence_at_m steps (.fork env nx) inv m = .stem p) :
    ∃ cur fl t, P cur ∧ pair_fst_m cur = N1 ∧
      seq_thunk_m (.fork env nx) (pair_snd_m (pair_snd_m (pair_snd_m cur))) fl = .stem t ∧
      p = .fork (resolved env (pair_fst_m (pair_snd_m cur)))
        (.fork (resolved env (pair_fst_m (pair_snd_m (pair_snd_m cur)))) t) := by
  induction steps generalizing m with
  | leaf | stem _ ih | fork _ _ _ ih =>
    rw [sequence_at_m] at test
    rcases selT_cases test with ⟨tag,test⟩ | ⟨_,bad⟩
    · rcases selT_cases test with ⟨head,eq⟩ | ⟨_,rest⟩
      · obtain ⟨thunk,et⟩ := is_stem_inv head
        rw [et] at eq
        exact ⟨m,_,thunk,hm,tree_eq_inv _ _ (and_inv tag).2,et,(Tree.stem.inj eq).symm⟩
      · first | cases rest | exact ih (next hm) rest
    · cases bad

theorem sequence_at_miss {ρ n env m r} (steps)
    (he : EnvSat ρ n env) (hm : InvSim r ρ m) :
    is_stem_m (sequence_at_m steps (.fork env (lenT ρ)) tTrue m) ≠ .leaf →
    InvSim r ρ (pair_snd_m (sequence_at_m steps (.fork env (lenT ρ)) tTrue m)) := by
  induction steps generalizing m with
  | leaf | stem _ ih | fork _ _ _ ih =>
    rw [sequence_at_m]
    refine selT_ind (P := fun s => is_stem_m s ≠ .leaf → InvSim r ρ (pair_snd_m s))
      (fun _ => ?_) (fun _ _ => hm)
    refine selT_ind (P := fun s => is_stem_m s ≠ .leaf → InvSim r ρ (pair_snd_m s))
      (fun _ miss => absurd rfl miss) (fun _ => ?_)
    first | exact fun _ => hm | exact ih (m_step_env_inv he hm)

theorem sequence_at_sim {ρ n env steps m M p}
    (he : EnvSat ρ n env) (h : Sim ρ m M)
    (test : sequence_at_m steps (.fork env (lenT ρ)) tFalse m = .stem p) :
    ∃ f v thunk A x t, p = .fork f (.fork v thunk) ∧ Den ρ f A ∧ Den ρ v x ∧ Den ρ thunk t ∧
      ∀ a r, EvalsTo A x a → Seq a t r → Reaches M r := by
  obtain ⟨cur,fl,t,⟨_,hd,hr⟩,tag,et,rfl⟩ := sequence_at_find (P := fun cur => Sim ρ cur M) steps (m_step_env_sim he) h test
  cases hd with
  | run hf hx hs =>
    obtain ⟨_,ht,split⟩ := seq_thunk_sound he hs et
    exact ⟨_,_,_,_,_,_,rfl,resolve_env_sound he hf,resolve_env_sound he hx,ht,
      fun a r e s => hr r ((split (.run _ _ []) r).mpr ⟨a,e,s⟩)⟩
  | _ => cases tag

theorem sequence_at_inv {ρ n env steps m r p}
    (he : EnvSat ρ n env) (h : InvSim r ρ m)
    (test : sequence_at_m steps (.fork env (lenT ρ)) tTrue m = .stem p) :
    ∃ f v thunk A x t, p = .fork f (.fork v thunk) ∧ Den ρ f A ∧ Den ρ v x ∧ Den ρ thunk t ∧
      ∃ a, EvalsTo A x a ∧ Seq a t r := by
  obtain ⟨cur,fl,t,hi,tag,et,rfl⟩ := sequence_at_find (P := InvSim r ρ) steps (m_step_env_inv he) h test
  rcases hi with rfl | ⟨_,hd,hr⟩
  · cases tag
  cases hd with
  | @run _ _ _ A x _ hf hx hs =>
    obtain ⟨_,ht,split⟩ := seq_thunk_sound he hs et
    exact ⟨_,_,_,_,_,_,rfl,resolve_env_sound he hf,resolve_env_sound he hx,ht,
      (split (.run A x []) r).mp hr⟩
  | _ => cases tag

theorem decoded_pair {sf p} (hp : decode_branch_fn_m sf = .stem p) :
    ∃ a b, p = .fork a b := by
  unfold decode_branch_fn_m at hp
  rcases selT_cases hp with ⟨_,h1⟩ | ⟨_,bad⟩
  · rcases selT_cases h1 with ⟨_,h2⟩ | ⟨_,bad⟩
    · exact ⟨_,_,(Tree.stem.inj h2).symm⟩
    · cases bad
  · cases bad

theorem Ops_invert_sound {ρ n env m r} (steps tail)
    (he : EnvSat ρ n env) (hi : InvSim r ρ m) (ok : EffUpK (BLo n) (BUp n) r) :
    EnvSat ρ n (invert_base_m steps (.fork env (lenT ρ)) m tail) := by
  induction steps generalizing m env tail with
  | leaf | stem _ ih | fork _ _ _ ih =>
    rw [invert_base_m]
    have orig := hi
    rcases hi with rfl | ⟨_,hd,hr⟩
    · exact he
    cases hd with
    | done hv =>
      rw [mAdvance_det hr (reaches_done _)] at ok
      exact ty_result_sound he (resolve_env_sound he hv) ok
    | @stuck f x st F X fs hf hx hs =>
      cases hs with
      | nil =>
        refine selT_ind (P := EnvSat ρ n) (c := v_is_eq1_m f) (fun eq => ?_)
          (fun _ => ty_assume_base_sound he hx hf (BUp_of_effUpK hr ok))
        exact learn_eq_sound he hf hx hr ok eq
      | @res sf S rest fs' hfn hs' =>
        refine selT_ind (P := EnvSat ρ n)
          (c := selT (v_is_eq1_m f) (selT (is_leaf_m rest) .leaf tFalse) tFalse)
          (fun test => ?_) (fun _ => he)
        obtain ⟨eq,nil⟩ := and_inv test
        have nil := (and_inv nil).1
        cases is_leaf_inv nil
        cases hs'
        refine selT_ind (P := EnvSat ρ n) (c := is_stem_m (decode_branch_fn_m sf))
          (fun hit => ?_) (fun _ => he)
        obtain ⟨p,hp⟩ := is_stem_inv hit
        obtain ⟨a,b,rfl⟩ := decoded_pair hp
        obtain ⟨t,u,ht,hu,et,eu⟩ := decode_branch_fn_sound hp hfn
        obtain ⟨A,ha,rfl⟩ := v_eq1_sound eq hf
        obtain ⟨z,ez,hz⟩ := reaches_evals_inv hr
        rw [mDeliver_res, evalsTo_det ez (tree_eq_l2 A X)] at hz
        change EvalsTo S (tree_eq_m A X) r at hz
        simp only [hp,pair_fst_m,pair_snd_m,triT]
        refine selT_ind (P := EnvSat ρ n) (fun neg => ?_) (fun _ => ?_)
        · rw [tree_eq_inv _ _ (and_inv neg).1] at ht
          have ne : A ≠ X := by
            intro same
            subst X
            rw [tree_eq_refl] at hz
            rw [evalsTo_det hz et, den_conc_inv ht] at ok
            cases ok
          refine selT_ind (P := EnvSat ρ n) (fun yes => ?_)
            (fun _ => envSat_push he (.neq ha hx ne))
          exact absurd ((check_eq_sound he ha hx).1 (is_leaf_inv yes)) ne
        · refine selT_ind (P := EnvSat ρ n) (fun pos => ?_) (fun _ => he)
          rw [tree_eq_inv _ _ (and_inv pos).2] at hu
          by_cases same : A = X
          · subst X
            exact assume_eq_pair_sound he ha hx
          · rw [evalsTo_det hz (eu _ (fun e => same (tree_eq_inv _ _ e))), den_conc_inv hu] at ok
            cases ok
      | @to _ _ st' _ _ _ | @s _ _ _ _ st' _ _ _ _ | @fam _ _ _ _ st' _ _ _ _ =>
        refine selT_ind (P := EnvSat ρ n)
          (c := selT (v_is_eq1_m f) (selT (is_leaf_m st') tFalse tFalse) tFalse)
          (fun h => Tree.noConfusion (and_inv (and_inv h).2).2) (fun _ => he)
    | @run f x st F X fs hf hx hs =>
      have next : EnvSat ρ n (selT (selT tail (selT (is_leaf_m st) (v_is_sym_m x) tFalse) tFalse)
          (ty_assume_base_m (.fork env (lenT ρ)) f x) env) := by
        refine selT_ind (P := EnvSat ρ n) (fun test => ?_) (fun _ => he)
        have nil := is_leaf_inv (and_inv (and_inv test).2).1
        subst st; cases hs
        exact ty_assume_base_sound he hx hf (BUp_of_effUpK hr ok)
      first | exact next | exact ih _ next (m_step_env_inv next orig)

private theorem decompose_sound {ρ n env steps f v A x} (go : Tree) (goM : Tree → Tree)
    (he : EnvSat ρ n env) (hf : Den ρ f A) (hv : Den ρ v x) (up : BUp (n+1) A x)
    (learn : ∀ {m r p}, InvSim r ρ m → EffUpK (BLo n) (BUp n) r →
      sequence_at_m steps (.fork env (lenT ρ)) tTrue m = .stem p → EnvSat ρ n (goM p)) :
    EnvSat ρ n (decompose_m go goM (.fork env (lenT ρ)) steps f v) := by
  obtain ⟨r,e,good⟩ := up.1
  have inv := m_step_core_inv (resolve_env_sound he hf) (resolve_env_sound he hv) .nil e
  unfold decompose_m
  refine selT_ind (P := EnvSat ρ n) (fun hit => ?_)
    (fun _ => selT_ind (P := EnvSat ρ n) (fun _ => he)
      (fun _ => Ops_invert_sound steps tTrue he inv good))
  obtain ⟨p,parts⟩ := is_stem_inv hit
  rw [parts]
  exact learn inv good parts

theorem learn_sequence_sound {ρ n env steps m r p} (fuel : Tree)
    (he : EnvSat ρ n env) (inv : InvSim r ρ m) (good : EffUpK (BLo n) (BUp n) r)
    (parts : sequence_at_m steps (.fork env (lenT ρ)) tTrue m = .stem p) :
    EnvSat ρ n (learn_sequence_base_m fuel (.fork env (lenT ρ)) steps p) := by
  induction fuel generalizing env m r p with
  | leaf | stem fuel ih | fork _ fuel _ ih =>
    obtain ⟨f,v,thunk,_,_,_,rfl,hf,hx,hd,_,first,seq⟩ := sequence_at_inv he inv parts
    obtain ⟨left,y,ey,right⟩ := EffUpK_and_then_inv seq good
    have up := BUp_of_effUpK first left
    have base := ty_assume_base_sound he hx hf up
    let head := Tree.fork (ty_assume_base_m (.fork env (lenT ρ)) f v) (lenT ρ)
    have next : EnvSat ρ n (pair_fst_m head) := base
    try
      have nested := decompose_sound (steps := steps) (learn_sequence_base_c3 fuel head steps)
        (learn_sequence_base_m fuel head steps) base hf hx up (fun a b c => ih base a b c)
      have next := selT_ind (c := selT (selT (is_stem_m v) tFalse .leaf) (selT (v_is_stem_m v) .leaf (v_is_fork_m v)) tFalse) (P := EnvSat ρ n) (fun _ => nested) (fun _ => base)
    have tail : InvSim y ρ (.fork N1 (.fork thunk (.fork (.stem .leaf) .leaf))) :=
      .inr ⟨_,.run hd (.conc tTrue) .nil,ey⟩
    have endSat := Ops_invert_sound steps tTrue next tail right
    rw [learn_sequence_base_m]
    try
      refine selT_ind (P := EnvSat ρ n) (fun hit => ?_) (fun _ => ?_)
      obtain ⟨_,result⟩ := is_stem_inv hit
      rw [result]
      exact ih next tail right result
    exact endSat

theorem inv_step_sound {ρ n env m r} (steps)
    (he : EnvSat ρ n env) (inv : InvSim r ρ m) (good : EffUpK (BLo n) (BUp n) r) :
    EnvSat ρ n (inv_step_m steps (.fork env (lenT ρ)) m) := by
  unfold inv_step_m
  refine selT_ind (P := EnvSat ρ n) (fun hit => ?_) (fun miss => ?_)
  · obtain ⟨_,parts⟩ := is_stem_inv hit
    rw [parts]
    exact learn_sequence_sound (natToTree 8) he inv good parts
  · exact Ops_invert_sound steps tFalse he (sequence_at_miss steps he inv miss) good

theorem split_facts_sound {ρ n facts env u}
    (hs : ListSat ρ (n+1) facts) (he : EnvSat ρ n env) :
    EnvSat ρ n (split_facts_m facts (.fork env (lenT ρ)) u) := by
  induction facts generalizing env with
  | leaf => exact he
  | stem => cases hs
  | fork l rest _ ih =>
    cases hs with
    | cons hl tail =>
      rw [split_facts_m]
      apply ih tail
      refine selT_ind (P := EnvSat ρ n) (fun test => ?_) (fun _ => he)
      obtain ⟨tag,key⟩ := and_inv test
      obtain ⟨v,P,x,T,rfl,hv,ht,up⟩ := layer_inv8 hl (tree_eq_inv _ _ tag)
      exact decompose_sound _ _ he ht hv up
        (fun a b c => learn_sequence_sound (natToTree 8) he a b c)

theorem after_subst_sound {ρ n env next}
    (before : EnvSat ρ (n+1) env) (he : EnvSat ρ n next) :
    EnvSat ρ n (after_subst_m (.fork env (lenT ρ)) next) := by
  unfold after_subst_m
  exact selT_ind (P := EnvSat ρ n) (fun _ => split_facts_sound (EnvSat.entries before) he) (fun _ => he)

theorem ty_assume_sound {ρ n env tv T x}
    (he : EnvSat ρ (n+1) env) (ht : Den ρ tv T) (up : BUp (n+1) T x) :
    EnvSat (ρ ++ [x]) n (ty_assume_m env tv (lenT ρ)) := by
  have ex := ext_app ρ [x]
  have he' := envSat_ext ex he
  have h := after_subst_sound he' (ty_assume_base_sound (envSat_le (Nat.le_succ n) he') (.sym (symAt_len ρ x [])) (den_ext ex ht) up)
  rw [lenT_snoc] at h
  exact h

-- Induct on the recursive call reached by the actual goal. A halted inverse
-- computation cannot pass the empty-stack check.
theorem Ops_ind_valid_sound {n N go goM ρ env j m steps k}
    (lt : n < N) (ok : GoOk n goM)
    (h : ind_valid_m go goM (.fork env (lenT ρ)) j m steps k = .leaf) :
    EnvSat ρ N env → ∀ lvl, j = natToTree lvl → ∀ r, InvSim r ρ m → ValidEff lvl r := by
  intro he lvl hj r inv
  change j = natToTree lvl at hj
  subst j
  change InvSim r ρ m at inv
  have he0 := envSat_le lt he
  have hi := m_steps_env_inv he0 steps inv
  unfold ind_valid_m at h
  have hfst : pair_fst_m (.fork env (lenT ρ)) = env := rfl
  simp only [hfst] at h
  obtain ⟨cond,body⟩ := and_inv h
  obtain ⟨rfk,cond⟩ := and_inv cond
  obtain ⟨runTag,nil⟩ := and_inv cond
  generalize m_steps_env_go_m steps env .leaf m = cur at hi rfk runTag nil body
  rcases hi with rfl | ⟨_,hd,hr⟩
  · cases nil
  have hs := denMach_resume hd
  unfold mResume at hs
  generalize selT (v_is_sym_m cur) (Tree.fork N1 (pair_snd_m cur)) cur = run at hs rfk runTag nil body
  cases hs with
  | done => cases runTag
  | @run f x st F X fs hf hx hst | @stuck f x st F X fs hf hx hst =>
    change is_leaf_m st = .leaf at nil
    cases is_leaf_inv nil
    cases hst
    have all : ∀ y, Sub y X → ∀ r, EvalsTo F y r → ValidEff lvl r := by
      apply strictSub_ind
      intro y ih bound out ey
      have ext := ext_app ρ [y]
      have sym := Den.sym (symAt_len ρ y [])
      have funDen := den_ext ext hf
      have prior := valid_ancestors_sound he0 hx bound (EnvSat.entries he0)
      have child : ∀ z, StrictSub z y → ∀ r, EvalsTo F z r → ValidEff lvl r :=
        fun z h => ih z h (valid_sub_trans (valid_strict_sub h) bound)
      have he1 : EnvSat (ρ ++ [y]) (n+1) (.fork (pair_fst_m (valid_ancestors_m (pair_snd_m env) env x (lenT ρ)))
          (.fork (.fork N4 (.fork (.fork f (natToTree lvl)) (.fork N2 (lenT ρ))))
            (pair_snd_m (valid_ancestors_m (pair_snd_m env) env x (lenT ρ))))) :=
        envSat_push (valid_ancestors_sound (envSat_le lt he) hx bound (EnvSat.entries (envSat_le lt he)))
          (.valid funDen sym child)
      have next := after_subst_sound he1
        (ty_assume_base_sound (envSat_le (Nat.le_succ n) he1) sym (.conc t_Tree) (BUp_of_effUpK (tree_total y) .pure_t))
      simp only [pair_fst_m, pair_snd_m, triT] at body
      rw [← lenT_snoc ρ y] at body
      rw [lenT_snoc] at next
      exact ok _ _ _ k body next lvl rfl out (m_step_core_inv funDen sym .nil ey)
    exact all X (.refl X) r hr

theorem Ops_fn_call_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {env goal f A fam x steps pf_x k tf TA TF : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM) (hE : EnvSat ρ N env)
    (hf : Den ρ f tf) (hA : Den ρ A TA) (hF : Den ρ fam TF)
    (hcall : ∀ tx, Den ρ x tx → BLo N TA tx → ∀ B, EvalsTo TF tx B → ∃ y, EvalsTo tf tx y ∧ BUp N B y)
    (h : fn_call_m go goM (Tree.fork env (lenT ρ)) goal f A fam x steps pf_x k = Tree.leaf) :
    GoalOk N ρ env goal := by
  unfold fn_call_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hwf, h1⟩ | ⟨_, hf0⟩
  · obtain ⟨tx, hx⟩ := v_wf_den hwf
    rcases selT_cases h1 with ⟨hgoX, hrest⟩ | ⟨_, hf1⟩
    · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
      have hloX := goal_call_sound (hgo ρ env _ pf_x hgoX hE0) hA hx
      rcases selT_cases hrest with ⟨hstem, hck⟩ | ⟨_, hf2⟩
      · obtain ⟨rv, hrv⟩ := is_stem_inv hstem
        obtain ⟨B, hFB, hB⟩ := eval_mach_sim hE0 (sim_den (DenMach.run hF hx DenStack.nil)) hrv
        obtain ⟨y, hfy, hBy⟩ := hcall tx hx (BLo_le hlt TA tx hloX) B hFB
        have ex := ext_app ρ [y]
        have hEext := envSat_ext ex (envSat_le hlt hE)
        have hEn := envSat_le (Nat.le_succ N0) hEext
        have hB' := den_ext ex hB
        have hBy' := BUp_le hlt B y hBy
        have hEnv0 : EnvSat (ρ ++ [y]) N0
            (selT (v_k_shaped_m f) (ty_assume_base_m (.fork env (lenT (ρ ++ [y]))) rv (v_right_m f)) env) :=
          selT_ind (P := EnvSat (ρ ++ [y]) N0)
            (fun hk => by
              obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hf
              rw [evalsTo_det hfy (evals_K w tx)] at hBy'
              exact ty_assume_base_sound hEn (den_ext ex hw) hB' hBy')
            (fun _ => hEn)
        have hEnv1 := ty_assume_base_sound hEnv0 (.sym (symAt_len ρ y [])) hB' hBy'
        have hAfter := after_subst_sound hEext hEnv1
        have hE2 := envSat_push hAfter
          (LayerSat.memo (den_ext ex hf) (den_ext ex hx) (symAt_len ρ y []) hfy)
        rw [hrv] at hck; simp only [pair_fst_m, triT] at hck
        rw [← lenT_snoc ρ y] at hck
        intro _
        have le := Nat.le_of_lt hlt
        exact GoalResult.weaken ex le
          (hgo (ρ ++ [y]) _ goal k hck hE2)
      · exact Tree.noConfusion hf2
    · exact Tree.noConfusion hf1
  · exact Tree.noConfusion hf0

theorem env_has_type_sound {ρ n env vv tv} (he : EnvSat ρ n env)
    (has : env_has_pair_m (pair_snd_m env) N8 vv tv = .leaf) :
    ∃ x T, Den ρ vv x ∧ Den ρ tv T ∧ BUp n T x := by
  obtain ⟨l,hl,tag,key,val⟩ := has_pair_sat (EnvSat.entries he) has
  obtain ⟨v,t,x,T,rfl,hv,ht,up⟩ := layer_inv8 hl tag
  exact ⟨x,T,key ▸ hv,val ▸ ht,up⟩

theorem tail_call {ρ n env m M} (he : EnvSat ρ n env) (sm : Sim ρ m M)
    (run : valid_goal_m m = .leaf) (empty : is_leaf_m (pair_snd_m (pair_snd_m (pair_snd_m m))) = .leaf) :
    ∃ T x, Den ρ (resolved env (pair_fst_m (pair_snd_m m))) T ∧
      Den ρ (resolved env (pair_fst_m (pair_snd_m (pair_snd_m m)))) x ∧
      ∀ r, EvalsTo T x r → Reaches M r := by
  obtain ⟨_,hd,hr⟩ := sm
  cases hd with
  | @run f x st F X fs hf hx hs =>
    have nil : st = .leaf := is_leaf_inv empty
    subst st; cases hs
    exact ⟨_,_,resolve_env_sound he hf,resolve_env_sound he hx,hr⟩
  | _ => cases run

theorem transfer_sim {ρ n env m M p} (he : EnvSat ρ n env) (sm : Sim ρ m M)
    (steps) (e : transfer_scan_m steps env m = .stem p) :
    ∃ tv vv T x, p = .fork tv vv ∧ Den ρ tv T ∧ Den ρ vv x ∧
      env_has_pair_m (pair_snd_m env) N8 vv tv = .leaf ∧
      ∀ r, EvalsTo T x r → Reaches M r := by
  induction steps generalizing m with
  | leaf | stem _ ih | fork _ _ _ ih =>
    rw [transfer_scan_m] at e
    rcases selT_cases e with ⟨run,h⟩ | ⟨_,bad⟩
    · rcases selT_cases h with ⟨both,eq⟩ | ⟨_,rest⟩
      · obtain ⟨nil,has⟩ := and_inv both
        obtain ⟨T,x,ht,hx,back⟩ := tail_call he sm run nil
        exact ⟨_,_,T,x,(Tree.stem.inj eq).symm,ht,hx,has,back⟩
      · first | cases rest | exact ih (m_step_env_sim he sm) rest
    · cases bad

abbrev effectMach (env goal steps : Tree) : Tree :=
  selT (valid_goal_m goal)
    (m_steps_env_go_m steps env .leaf (pair_snd_m (pair_snd_m (pair_snd_m goal))))
    (m_steps_env_go_m steps env (.stem .leaf) (to_call_m steps env (pair_snd_m goal)))

theorem effect_done {ρ n env goal steps v}
    (he : EnvSat ρ n env) (mode : valid_goal_m goal ≠ .leaf)
    (done : effectMach env goal steps = .fork .leaf v)
    (prove : ∀ r, Den ρ (resolved env v) r → EffLoK (BLo n) (BUp n) r) :
    GoalResult n ρ goal := by
  unfold effectMach at done
  rw [selT_neg mode] at done
  unfold GoalResult
  rw [valid_neg mode]
  intro M sm
  have fin := m_steps_env_sim he steps (to_call_sim he steps sm)
  rw [done] at fin
  obtain ⟨r,hr,hd⟩ := sim_done_inv fin
  exact ⟨r,hr,prove r (resolve_env_sound he hd)⟩

theorem close_goal_sound {ρ n env goal steps} (he : EnvSat ρ n env)
    (h : close_goal_m (.fork env (lenT ρ)) goal steps = .leaf) :
    GoalResult n ρ goal := by
  unfold close_goal_m at h
  by_cases mode : valid_goal_m goal = .leaf
  · obtain ⟨args,rfl⟩ := tagged_inv mode
    intro j hj r inv
    have hi := m_steps_env_inv he steps inv
    change InvSim r ρ (effectMach env (.fork N1 args) steps) at hi
    change selT (selT (is_fork_m (effectMach env (.fork N1 args) steps))
        (is_leaf_m (pair_fst_m (effectMach env (.fork N1 args) steps))) (.stem .leaf))
      (selT (valid_goal_m (.fork N1 args))
        (ordinary_m (resolved env (pair_snd_m (effectMach env (.fork N1 args) steps)))) _)
      (selT (valid_goal_m (.fork N1 args)) _ (.stem .leaf)) = .leaf at h
    have m2 : valid_goal_m (.fork N1 args) = .leaf := mode
    have hctx : pair_fst_m (.fork env (lenT ρ)) = env := rfl
    have hg : pair_snd_m (.fork N1 args) = args := rfl
    simp only [effectMach, selT_pos m2, hctx, hg] at hi h hj
    rw [hj] at h
    generalize m_steps_env_go_m steps env .leaf (pair_snd_m (pair_snd_m args)) = cur at hi h
    rcases hi with rfl | ⟨_,hd,hr⟩
    · cases h
    cases hd with
    | done hv =>
      rw [mAdvance_det hr (reaches_done _)]
      exact valid_ordinary (ordinary_sound (resolve_env_sound he hv) h)
    | run hf hx hs | stuck hf hx hs => exact valid_call_sound he hf hx hs hr h
  · change selT (selT (is_fork_m (effectMach env goal steps))
        (is_leaf_m (pair_fst_m (effectMach env goal steps))) (.stem .leaf))
      (selT (valid_goal_m goal) _
        (selT (tree_eq_m (resolved env (pair_snd_m (effectMach env goal steps))) (.stem .leaf)) .leaf
          (tree_eq_m (resolved env (pair_snd_m (effectMach env goal steps))) (.stem (tEffPure tTrue)))))
      (selT (valid_goal_m goal) _ (.stem .leaf)) = .leaf at h
    simp only [selT_neg mode] at h
    obtain ⟨done,chk⟩ := and_inv h
    obtain ⟨v,eq⟩ := tagged_leaf_inv done
    rw [eq] at chk
    have eq' : effectMach env goal steps = .fork .leaf v := by
      unfold effectMach; rw [selT_neg mode]; exact eq
    refine effect_done (steps := steps) (v := v) he mode eq' ?_
    intro r hd
    rcases or_inv chk with t | t
    · have h : resolved env v = .stem tTrue := tree_eq_inv _ _ t
      rw [h] at hd; rw [den_conc_inv hd]; exact .pure_t
    · have h : resolved env v = .stem (tEffPure tTrue) := tree_eq_inv _ _ t
      rw [h] at hd; rw [den_conc_inv hd]; exact .eff_t

theorem resolve_inv {ρ n xs} (sat : ListSat ρ n xs) :
    ∀ {v t}, Den ρ (resolve_head_m xs v) t → Den ρ v t := by
  induction sat with
  | nil => exact fun h => h
  | cons hl _ ih =>
    intro v t h
    rw [resolve_head_m] at h
    rcases selT_cases_den : v_is_sym_m v with _ | _ | _
    · rw [selT_cases_den] at h
      rw [selT_pos (show Tree.leaf = Tree.leaf from rfl)] at h
      generalize cond : selT _ _ (Tree.stem Tree.leaf) = c at h
      cases c with
      | leaf =>
        obtain ⟨tag,eq⟩ := and_inv cond
        obtain ⟨u,w,x,rfl,hu,hw⟩ := layer_inv1 hl (tree_eq_inv _ _ tag)
        have same := den_det (ih h) hw
        subst t
        apply ih
        rw [tree_eq_inv _ _ eq]
        exact .sym hu
      | stem | fork => exact ih h
    · rw [selT_cases_den] at h; exact h
    · rw [selT_cases_den] at h; exact h

private theorem split_shapes {n N goM ρ env goal u x k}
    (lt : n < N) (ok : GoOk n goM) (he : EnvSat ρ N env)
    (hu : symAt ρ u = some x) (arm : Tree → Tree → Tree)
    (sound : ∀ {ρ' v}, Ext ρ ρ' → Den ρ' v x → EnvSat ρ' n (arm v (lenT ρ')))
    (zero : goM (.fork (.fork (split_facts_m (pair_snd_m env) (.fork (arm (.stem .leaf) (lenT ρ)) (lenT ρ)) env) (lenT ρ))
      (.fork goal (pair_fst_m k))) = .leaf)
    (one : goM (.fork (.fork (split_facts_m (pair_snd_m env)
      (.fork (arm (v_stem_m (.fork N2 (lenT ρ))) (.fork .leaf (lenT ρ))) (.fork .leaf (lenT ρ))) env) (.fork .leaf (lenT ρ)))
      (.fork goal (pair_fst_m (pair_snd_m k)))) = .leaf)
    (two : goM (.fork (.fork (split_facts_m (pair_snd_m env)
      (.fork (arm (v_fork_m (.fork N2 (lenT ρ)) (.fork N2 (.fork .leaf (lenT ρ)))) (.fork .leaf (.fork .leaf (lenT ρ))))
        (.fork .leaf (.fork .leaf (lenT ρ)))) env)
      (.fork .leaf (.fork .leaf (lenT ρ)))) (.fork goal (pair_snd_m (pair_snd_m k)))) = .leaf) :
    GoalResult N ρ goal := by
  have cont : ∀ {ρ' v pf}, Ext ρ ρ' → Den ρ' v x →
      goM (.fork (.fork (split_facts_m (pair_snd_m env) (.fork (arm v (lenT ρ')) (lenT ρ')) env) (lenT ρ')) (.fork goal pf)) = .leaf →
      GoalResult N ρ goal := by
    intro ρ' v pf ex hv call
    exact GoalResult.weaken ex (Nat.le_of_lt lt) (ok _ _ _ _ call
      (split_facts_sound (listSat_ext ex (EnvSat.entries (envSat_le lt he))) (sound ex hv)))
  cases x with
  | leaf => exact cont (ext_refl _) (.conc .leaf) zero
  | stem c =>
    rw [← lenT_snoc ρ c] at one
    exact cont (ext_app ρ [c]) (den_v_stem (.sym (symAt_len ρ c []))) one
  | fork a b =>
    rw [← lenT_snoc2 ρ a b] at two
    exact cont (ext_app ρ [a,b])
      (den_v_fork (.sym (symAt_len ρ a [b])) (.sym (symAt_len1 ρ a b []))) two

private theorem split3_sound {n N go goM ρ env goal u x k}
    (lt : n < N) (ok : GoOk n goM) (he : EnvSat ρ N env) (hu : symAt ρ u = some x)
    (h : split3_m go goM env u (lenT ρ) goal k = .leaf) :
    GoalResult N ρ goal := by
  unfold split3_m at h
  obtain ⟨_,h⟩ := and_inv h
  obtain ⟨_,h⟩ := and_inv h
  obtain ⟨zero,h⟩ := and_inv h
  obtain ⟨one,two⟩ := and_inv h
  exact split_shapes (k := k) lt ok he hu (fun v _ => .fork (pair_fst_m env) (.fork (.fork N1 (.fork u v)) (pair_snd_m env)))
    (fun ex hv => envSat_push (envSat_ext ex (envSat_le (Nat.le_of_lt lt) he))
      (.subst (symAt_ext ex hu) hv)) zero one two

private theorem split_equal {n N goM ρ env goal va vb a b k}
    (lt : n < N) (ok : GoOk n goM) (he : EnvSat ρ N env) (ha : Den ρ va a) (hb : Den ρ vb b)
    (yes : goM (.fork (.fork (split_facts_m (pair_snd_m env) (.fork (assume_eq_pair_m env va vb) (lenT ρ)) env) (lenT ρ))
      (.fork goal (pair_fst_m k))) = .leaf)
    (no : goM (.fork (.fork (split_facts_m (pair_snd_m env) (.fork (.fork (pair_fst_m env) (.fork (.fork N10 (.fork va vb)) (pair_snd_m env))) (lenT ρ)) env) (lenT ρ))
      (.fork goal (pair_snd_m k))) = .leaf) : GoalResult N ρ goal := by
  have le := Nat.le_of_lt lt
  have he0 := envSat_le le he
  by_cases eq : a = b
  · subst b
    exact GoalResult.weaken (ext_refl _) le (ok _ _ _ _ yes
      (split_facts_sound (EnvSat.entries (envSat_le lt he)) (assume_eq_pair_sound he0 ha hb)))
  · exact GoalResult.weaken (ext_refl _) le (ok _ _ _ _ no
      (split_facts_sound (EnvSat.entries (envSat_le lt he)) (envSat_push he0 (.neq ha hb eq))))

theorem descendant_symbol {ρ env u w x} (test : descendant_of_m env u w = .leaf)
    (hw : Den ρ w x) : symAt ρ (pair_snd_m w) = some x := by
  obtain ⟨_,rfl⟩ := v_is_sym_inv (and_inv test).1
  exact den_sym_inv hw

private theorem learn_pos_sound {ρ n env q w tq tw}
    (hE : EnvSat ρ n env) (hq : Den ρ q tq) (hw : Den ρ w tw) (hev : EvalsTo tq tw tTrue) :
    EnvSat ρ n (selT (v_is_eq1_m q) (assume_eq_pair_m env (pair_snd_m q) w)
      (selT (v_is_sym_m w) (.fork (pair_fst_m env) (.fork (.fork N3 (.fork w q)) (pair_snd_m env))) env)) := by
  refine selT_ind (P := EnvSat ρ n) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨txc, hxc, e3⟩ := v_eq1_sound h1 hq; subst e3
    have e5 : txc = tw := tree_eq_inv txc tw (evalsTo_det (tree_eq_l2 txc tw) hev); subst e5
    exact assume_eq_pair_sound hE hxc hw
  · refine selT_ind (P := EnvSat ρ n) (fun h1 => ?_) (fun _ => hE)
    obtain ⟨u, rfl⟩ := v_is_sym_inv h1
    exact envSat_push hE (LayerSat.pred hw hq hev)

private theorem learn_neg_sound {ρ n env q w tq tw r}
    (hE : EnvSat ρ n env) (hq : Den ρ q tq) (hw : Den ρ w tw)
    (hev : EvalsTo tq tw r) (hne : r ≠ Tree.leaf) :
    EnvSat ρ n (selT (v_is_eq1_m q) (.fork (pair_fst_m env) (.fork (.fork N10 (.fork (pair_snd_m q) w)) (pair_snd_m env))) env) := by
  refine selT_ind (P := EnvSat ρ n) (fun h => ?_) (fun _ => hE)
  obtain ⟨tx, hx, rfl⟩ := v_eq1_sound h hq
  refine envSat_push hE (LayerSat.neq hx hw ?_)
  intro e; subst tw
  exact hne ((evalsTo_det hev (tree_eq_l2 tx tx)).trans (tree_eq_refl tx))

theorem step_hyp_sound {n N go goM ρ env goal u P steps k}
    (lt : n < N) (ok : GoOk n goM)
    (h : step_hyp_m go goM (.fork env (lenT ρ)) goal u P steps k = .leaf) :
    GoalOk N ρ env goal := by
  intro he
  have le := Nat.le_of_lt lt
  have he0 := envSat_le le he
  have cont : ∀ {e pf}, goM (.fork (.fork (after_subst_m (.fork env (lenT ρ)) e) (lenT ρ)) (.fork goal pf)) = .leaf →
      EnvSat ρ n e → GoalResult N ρ goal :=
    fun yes sat => GoalResult.weaken (ext_refl _) le
      (ok ρ _ _ _ yes (after_subst_sound (envSat_le lt he) sat))
  unfold step_hyp_m at h
  obtain ⟨has,check⟩ := and_inv h
  have source : ∃ x T, Den ρ (.fork N2 u) x ∧ Den ρ P T ∧ BUp (n+1) T x := by
    rcases or_inv has with typed | has
    · exact env_has_type_sound (envSat_le lt he) typed
    rcases or_inv has with typed | pred
    · obtain ⟨x,T,hx,ht,up⟩ := env_has_type_sound (envSat_le lt he) typed
      exact ⟨x,T,resolve_inv (EnvSat.entries he) hx,ht,up⟩
    · obtain ⟨_,hl,tag,key,val⟩ := has_pair_sat (EnvSat.entries he) pred
      obtain ⟨_,_,x,T,rfl,hx,ht,e⟩ := layer_inv3 hl tag
      exact ⟨x,T,key ▸ hx,val ▸ ht,BUp_of_effUpK e .pure_t⟩
  obtain ⟨x,T,hx,ht,⟨r,e,good⟩,_⟩ := source
  have inv : InvSim r ρ (m_step_core_go_m .leaf (resolve_head_m (pair_snd_m env) P) (resolve_head_m (pair_snd_m env) (.fork N2 u)) .leaf) :=
    m_step_core_inv (resolve_env_sound he ht) (resolve_env_sound he hx) .nil e
  rcases selT_cases check with ⟨some,call⟩ | ⟨miss,test⟩
  · obtain ⟨p,parts⟩ := is_stem_inv some
    rw [parts] at call
    exact cont call (learn_sequence_sound (natToTree 8) he0 inv good parts)
  have hi := sequence_at_miss steps he0 inv miss
  have hfst : pair_fst_m (.fork env (lenT ρ)) = env := rfl
  simp only [hfst] at test
  change InvSim r ρ (pair_snd_m (sequence_at_m steps (.fork env (lenT ρ)) .leaf
    (m_step_core_go_m .leaf (resolve_head_m (pair_snd_m env) P) (resolve_head_m (pair_snd_m env) (.fork N2 u)) .leaf))) at hi
  generalize pair_snd_m (sequence_at_m steps (.fork env (lenT ρ)) .leaf
    (m_step_core_go_m .leaf (resolve_head_m (pair_snd_m env) P) (resolve_head_m (pair_snd_m env) (.fork N2 u)) .leaf)) = cur at hi test
  rcases selT_cases test with ⟨tri,arms⟩ | ⟨_,test⟩
  · obtain ⟨_,tests⟩ := and_inv tri
    obtain ⟨stuck,tests⟩ := and_inv tests
    obtain ⟨_,tests⟩ := and_inv tests
    obtain ⟨_,tests⟩ := and_inv tests
    obtain ⟨_,desc⟩ := and_inv tests
    obtain ⟨_,arms⟩ := and_inv (and_inv arms).2
    obtain ⟨zero,arms⟩ := and_inv arms
    obtain ⟨one,two⟩ := and_inv arms
    rcases hi with rfl | ⟨_,hd,hr⟩
    · cases desc
    cases hd with
    | @stuck q w st Q W fs hq hw hs =>
      have hu := descendant_symbol desc hw
      refine split_shapes (k := k) lt ok he hu (fun v nx =>
        inv_step_m steps (.fork (.fork (pair_fst_m env) (.fork (.fork N1 (.fork (pair_snd_m w) v)) (pair_snd_m env))) nx)
          (m_step_core_go_m .leaf q v st)) ?_ zero one two
      intro ρ' v ex hv
      exact inv_step_sound steps
        (envSat_push (envSat_ext ex he0) (.subst (symAt_ext ex hu) hv))
        (m_step_core_inv (den_ext ex hq) hv (denStack_ext ex hs) hr) good
    | _ => cases stuck
  rcases selT_cases test with ⟨_,rest⟩ | ⟨branch,test⟩
  · exact cont rest (Ops_invert_sound .leaf tFalse he0 hi good)
  · have stuck := not_false_inv (show selT _ tFalse tTrue ≠ .leaf from
      fun no => branch (selT_pos no |>.trans rfl))
    obtain ⟨frame,check⟩ := selT_false_inv test
    obtain ⟨_,check⟩ := and_inv check
    obtain ⟨_,decode⟩ := and_inv check
    obtain ⟨some,branches⟩ := selT_false_inv decode
    obtain ⟨_,both⟩ := and_inv branches
    obtain ⟨yes,no⟩ := and_inv both
    rcases hi with rfl | ⟨_,hd,hr⟩
    · cases frame
    cases hd with
    | @stuck q w st Q W fs hq hw hs =>
      cases hs with
      | @res sf sf' st' fs' hfn hs' =>
        simp only [pair_fst_m,pair_snd_m,triT] at some yes no
        obtain ⟨p,hp⟩ := is_stem_inv some
        obtain ⟨a,b,rfl⟩ := decoded_pair hp
        rw [hp] at yes no
        obtain ⟨t,f,hdt,hdf,et,ef⟩ := decode_branch_fn_sound hp hfn
        obtain ⟨z,ez,hz⟩ := reaches_evals_inv hr
        rw [mDeliver_res] at hz
        obtain ⟨y,ey,hy⟩ := reaches_evals_inv hz
        by_cases ht : z = tTrue
        · subst z
          cases evalsTo_det ey et
          exact cont yes (inv_step_sound steps (learn_pos_sound he0 hq hw ez)
            (inv_deliver hs' hdt hy) good)
        · cases evalsTo_det ey (ef z ht)
          exact cont no (inv_step_sound steps (learn_neg_sound he0 hq hw ez ht)
            (inv_deliver hs' hdf hy) good)
      | _ => cases frame
    | _ => cases stuck

theorem split_valid_sound {n N go goM ρ env goal steps k}
    (lt : n < N) (ok : GoOk n goM)
    (h : split_valid_m go goM (.fork env (lenT ρ)) goal steps k = .leaf) :
    GoalOk N ρ env goal := by
  intro he
  unfold split_valid_m at h
  obtain ⟨mode,h⟩ := and_inv h
  obtain ⟨args,rfl⟩ := tagged_inv mode
  intro j hj r inv
  have hi := m_steps_env_inv he steps inv
  have fst : pair_fst_m (.fork env (lenT ρ)) = env := rfl
  rw [fst] at h
  generalize m_steps_env_go_m steps env .leaf _ = cur at hi h
  rcases hi with rfl | ⟨_,hd,_⟩
  · cases h
  cases hd with
  | done hv =>
    obtain ⟨_,h⟩ := selT_cases h |>.resolve_left (by intro e; cases e.1)
    obtain ⟨_,h⟩ := and_inv h
    obtain ⟨desc,h⟩ := and_inv h
    have hu := descendant_symbol desc (resolve_env_sound he hv)
    exact split3_sound lt ok he hu h j hj r inv
  | run => cases h
  | stuck hf hx hs =>
    rcases selT_cases h with ⟨_,h⟩ | ⟨bad,_⟩
    · rcases selT_cases h with ⟨tri,h⟩ | ⟨_,h⟩
      · have hu := descendant_symbol (and_inv (and_inv (and_inv tri).2).2).2 hx
        exact split3_sound lt ok he hu h j hj r inv
      · obtain ⟨test,h⟩ := and_inv h
        obtain ⟨_,ha,_⟩ := v_eq1_sound (and_inv test).1 hf
        obtain ⟨yes,no⟩ := and_inv (and_inv h).2
        exact split_equal (k := k) lt ok he (resolve_env_sound he ha) (resolve_env_sound he hx)
          yes no j hj r inv
    · exact absurd rfl bad

theorem intensional_step_sound : SoundHandler intensional_step_m := by
  intro n N go goM ρ env goal op k lt ok h he
  unfold intensional_step_m at h
  simp only [pair_fst_m,pair_snd_m,triT] at h
  rcases selT_cases h with ⟨_,split⟩ | ⟨_,h⟩
  · obtain ⟨nat,h⟩ := and_inv split
    obtain ⟨bound,h⟩ := and_inv h
    obtain ⟨_,hu⟩ := symAt_nat_lt ρ nat bound
    exact split3_sound lt ok he hu h
  obtain ⟨_,h⟩ := and_inv h
  obtain ⟨fa,h⟩ := and_inv h
  obtain ⟨fb,h⟩ := and_inv h
  obtain ⟨yes,no⟩ := and_inv h
  obtain ⟨_,ha⟩ := v_wf_den fa
  obtain ⟨_,hb⟩ := v_wf_den fb
  exact split_equal (k := k) lt ok he ha hb yes no

theorem pure_step_sound : SoundHandler pure_step_m := by
  intro n N go goM ρ env goal op k lt ok h
  have le := Nat.le_of_lt lt
  have he0_of : ∀ he : EnvSat ρ N env, EnvSat ρ n env := envSat_le le
  unfold pure_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_,check⟩ | ⟨_,h⟩
  · intro he
    rcases or_inv check with close | test
    · exact close_goal_sound he close
    obtain ⟨gfk,test⟩ := and_inv test
    obtain ⟨glf,test⟩ := and_inv test
    have effM : valid_goal_m goal ≠ .leaf := by
      intro hm; obtain ⟨_, rfl⟩ := tagged_inv hm; cases is_leaf_inv glf
    unfold GoalResult
    rw [valid_neg effM]
    intro M sm
    obtain ⟨rfk,test⟩ := and_inv test
    obtain ⟨r1,test⟩ := and_inv test
    obtain ⟨nil,test⟩ := and_inv test
    obtain ⟨has,dec⟩ := and_inv test
    have run : valid_goal_m (to_call_m (pair_snd_m op) env (pair_snd_m goal)) = .leaf := by
      unfold valid_goal_m; simp only [pair_fst_m, pair_snd_m, triT]; rw [selT_pos rfk]; exact r1
    obtain ⟨_,_,ht,hv,back⟩ := tail_call he (to_call_sim he _ sm) run nil
    obtain ⟨_,_,dx,dt,up⟩ := env_has_type_sound he has
    have sem := decides_sound he dt dec
    cases den_det dt ht; cases den_det dx hv
    obtain ⟨r,ev,good⟩ := BLo_effLoK (exact_transfer sem up)
    exact ⟨r,back _ ev,good⟩
  rcases selT_cases h with ⟨_,seq⟩ | ⟨_,h⟩
  · intro he
    have he0 := he0_of he
    obtain ⟨_,h⟩ := and_inv seq
    obtain ⟨some,cont⟩ := and_inv h
    obtain ⟨p,parts⟩ := is_stem_inv some
    rw [parts] at cont
    by_cases mode : valid_goal_m goal = .leaf
    · rw [mode, selT_pos rfl] at parts
      simp only [selT_pos mode] at cont
      obtain ⟨args,rfl⟩ := tagged_inv mode
      intro j hj out inv
      obtain ⟨f,v,thunk,A,x,t,rfl,hf,hx,ht,a,first,seq⟩ := sequence_at_inv he inv parts
      obtain ⟨l,r⟩ := and_inv cont
      have valid := ok ρ env _ _ l he0 j hj a (.inr ⟨_,.run hf hx .nil,first⟩)
      refine ValidEff_and_then_typed (n := n+1) first valid ?_ seq
      intro up y ey
      have next := after_subst_sound (envSat_le lt he) (ty_assume_base_sound he0 hx hf up)
      exact ok ρ _ _ _ r next j hj y (.inr ⟨_,.run ht (.conc tTrue) .nil,ey⟩)
    · rw [selT_neg mode, valid_neg mode] at parts
      simp only [selT_neg mode] at cont
      unfold GoalResult
      rw [valid_neg mode]
      intro M sm
      obtain ⟨f,v,thunk,A,x,t,rfl,hf,hx,ht,join⟩ := sequence_at_sim he sm parts
      obtain ⟨l,r⟩ := and_inv cont
      have left := goal_call_sound (ok ρ env _ _ l he0) hf hx
      have next := after_subst_sound (envSat_le lt he) (ty_assume_base_sound he0 hx hf (BLo_BUp _ _ _ left))
      obtain ⟨out,eout,right⟩ := ok ρ _ _ _ r next _ (sim_den (.run ht (.conc tTrue) .nil))
      obtain ⟨a,first,good⟩ := BLo_effLoK left
      obtain ⟨z,seq,both⟩ := EffLoK_and_then good eout right
      exact ⟨z,join a z first seq,effLo_mono (BLo_le le) (BUp_le le) both⟩
  rcases selT_cases h with ⟨_,hyp⟩ | ⟨_,h⟩
  · obtain ⟨_,h⟩ := and_inv hyp
    obtain ⟨_,hyp⟩ := and_inv h
    exact step_hyp_sound lt ok hyp
  rcases selT_cases h with ⟨_,sv⟩ | ⟨_,h⟩
  · exact split_valid_sound lt ok sv
  rcases selT_cases h with ⟨_,cut⟩ | ⟨_,bad⟩
  · intro he
    have he0 := he0_of he
    obtain ⟨_,h⟩ := and_inv cut
    obtain ⟨_,h⟩ := and_inv h
    obtain ⟨l,r⟩ := and_inv h
    have lo := goal_call_sound (ok ρ env _ _ l he0) (.conc _) (.conc _)
    have he1 := after_subst_sound (envSat_le lt he) (ty_assume_base_sound he0 (.conc _) (.conc _) (BLo_BUp _ _ _ lo))
    exact GoalResult.weaken (ext_refl _) le (ok ρ _ _ _ r he1)
  · exact Tree.noConfusion bad

/-- A head is checked for truth in a typing goal and for formation in a validity goal. -/
def HeadOk (N : Nat) (goal op : Tree) :=
  (valid_goal_m goal ≠ .leaf → EffLoK (BLo N) (BUp N) (tEffOp op t_eff_pure)) ∧
  (∀ args j, goal = .fork N1 args → pair_fst_m args = natToTree j →
    ∃ H, OpSem (EffTyUpto j) j op H)

theorem read_op_sound {n N go goM ρ env goal steps pf p}
    (le : n ≤ N) (ok : GoOk n goM) (he : EnvSat ρ N env)
    (read : read_op_m env goal steps = .stem p)
    (head : ∀ tag a rest k t A b, p = .fork tag (.fork a (.fork rest k)) →
      Den ρ tag t → Den ρ a A → Den ρ rest b →
      HeadOk N goal (.fork t (.fork A b)) ∧
      finish_k_m go goM (.fork env (lenT ρ)) goal tag a rest k pf = .leaf) :
    GoalResult N ρ goal := by
  unfold read_op_m at read
  rcases selT_cases read with ⟨done,test⟩ | ⟨_,bad⟩
  · obtain ⟨v,done⟩ := tagged_leaf_inv done
    rw [done] at test
    change request_m (resolved env v) = .stem p at test
    by_cases mode : valid_goal_m goal = .leaf
    · obtain ⟨args,rfl⟩ := tagged_inv mode
      intro j hj r inv
      have hi := m_steps_env_inv he steps inv
      change InvSim r ρ (effectMach env (.fork N1 args) steps) at hi
      change effectMach env (.fork N1 args) steps = .fork .leaf v at done
      rw [done] at hi
      obtain ⟨tag,a,b,k,t,A,B,K,hp,ht,ha,hb,hk,rfl⟩ :=
        request_sound (resolve_env_sound he (inv_done hi)) test
      obtain ⟨heads,finish⟩ := head tag a b k t A B hp ht ha hb
      obtain ⟨H,sem⟩ := heads.2 args j rfl hj
      refine ValidEff_op sem ?_
      intro hp y ey
      unfold finish_k_m at finish
      rcases selT_cases finish with ⟨pureK,_⟩ | ⟨_,call⟩
      · have eq : k = .stem t_eff_pure := tree_eq_inv _ _ pureK
        subst k
        rw [den_conc_inv hk] at ey
        rw [evalsTo_det ey (eff_pure_eval _)]
        exact ⟨True,.eff_t trivial⟩
      · have good : EffSem (EffTyUpto j) j (tEffOp (.fork t (.fork A B)) t_eff_pure) H :=
          .op sem id (fun _ => ⟨_,eff_pure_eval _⟩) (fun h z ez => by
            rw [evalsTo_det ez (eff_pure_eval _)]; exact .eff_t h)
        have next := (ty_fact_sound (envSat_le le he) ht ha hb
          (effLo_up (BLo_BUp n) (sem_effLoK n good hp))).1
        rw [selT_pos mode] at call
        exact ok ρ _ _ _ call next j hj y (.inr ⟨_,.run hk (.conc tTrue) .nil,ey⟩)
    · refine effect_done he mode done ?_
      intro r hd
      obtain ⟨tag,a,b,k,t,A,B,K,hp,ht,ha,hb,hk,rfl⟩ := request_sound hd test
      obtain ⟨heads,finish⟩ := head tag a b k t A B hp ht ha hb
      have lo := heads.1 mode
      unfold finish_k_m at finish
      rcases selT_cases finish with ⟨pureK,_⟩ | ⟨_,call⟩
      · have eq : k = .stem t_eff_pure := tree_eq_inv _ _ pureK
        subst k
        rw [den_conc_inv hk]
        exact lo
      · have next := (ty_fact_sound (envSat_le le he) ht ha hb
          (effUp_mono (BLo_le le) (BUp_le le) (effLo_up (BLo_BUp N) lo))).1
        rw [selT_neg mode] at call
        obtain ⟨y,ey,hy⟩ := ok ρ _ _ _ call next _ (sim_den (.run hk (.conc tTrue) .nil))
        have tail := effLo_mono (BLo_le le) (BUp_le le) hy
        cases lo with
        | forall_ h _ _ => exact .forall_ h ey tail
        | in_univ h _ _ => exact .in_univ h ey tail
        | in_w h _ _ => exact .in_w h ey tail
  · cases bad

theorem univ_step_sound : SoundHandler univ_step_m := by
  intro n N go goM ρ env goal op k lt ok h he
  have le := Nat.le_of_lt lt
  have he0 := envSat_le le he
  unfold univ_step_m at h
  simp only [pair_fst_m,pair_snd_m,triT] at h
  rcases selT_cases h with ⟨_,check⟩ | ⟨_,h⟩
  · obtain ⟨some,h⟩ := and_inv check
    obtain ⟨p,read⟩ := is_stem_inv some
    rw [read] at h
    refine read_op_sound (go := go) (pf := k) le ok he read ?_
    intro tag a b res t A B eq ht ha hb
    subst p
    simp only [pair_fst_m,pair_snd_m,triT] at h
    obtain ⟨tagEq,h⟩ := and_inv h
    obtain ⟨h,finish⟩ := and_inv h
    obtain ⟨conc,h⟩ := and_inv h
    obtain ⟨nat,body⟩ := and_inv h
    refine ⟨?_,finish⟩
    obtain ⟨level,rfl⟩ := is_stem_inv conc
    change Nat_m level = .leaf at nat
    obtain ⟨j,rfl⟩ := Nat_inv nat
    cases tree_eq_inv _ _ tagEq
    rw [den_conc_inv ht,den_conc_inv ha]
    change HeadOk N goal (tTyInUniv j B)
    constructor
    · intro mode
      refine .in_univ ?_ (eff_pure_eval _) .eff_t
      rw [selT_neg mode] at body
      rcases or_inv body with has | body
      · exact has_univ_le_sound (EnvSat.entries he) hb has
      rcases or_inv body with dec | call
      · exact ⟨_,tySemEff_cumul (Nat.zero_le j) (decides_sound he hb dec)⟩
      apply valid_eff_ty
      intro x r e
      have ex := ext_app ρ [x]
      rw [← lenT_snoc ρ x] at call
      have next := ty_assume_sound (envSat_le lt he) (.conc t_Tree) (BUp_of_effUpK (tree_total x) .pure_t)
      exact ok (ρ ++ [x]) _ _ _ call next j rfl r
        (.inr ⟨_,.run (den_ext ex hb) (.sym (symAt_len ρ x [])) .nil,e⟩)
    · intro args lvl eq hj
      subst goal
      have mode : valid_goal_m (.fork N1 args) = .leaf := rfl
      rw [selT_pos mode] at body
      change nat_lt_m (natToTree j) (pair_fst_m args) = .leaf at body
      rw [hj] at body
      exact ⟨_,.op_univ (nat_lt_sound body)⟩
  obtain ⟨cond,h⟩ := and_inv h
  obtain ⟨_,cond⟩ := and_inv cond
  obtain ⟨_,cond⟩ := and_inv cond
  obtain ⟨_,glf⟩ := and_inv cond
  have effM : valid_goal_m goal ≠ .leaf := by
    intro hm; obtain ⟨_, rfl⟩ := tagged_inv hm; cases is_leaf_inv glf
  unfold GoalResult
  rw [valid_neg effM]
  intro M sm
  obtain ⟨some,h⟩ := and_inv h
  obtain ⟨p,e⟩ := is_stem_inv some
  obtain ⟨tv,vv,T,x,rfl,ht,hv,has,back⟩ := transfer_sim he sm _ e
  rw [e] at h
  obtain ⟨nat,body⟩ := and_inv h
  obtain ⟨_,_,dx,dt,up⟩ := env_has_type_sound he has
  cases den_det dt ht
  cases den_det dx hv
  obtain ⟨j,ej⟩ := Nat_inv nat
  rw [ej] at body
  have type : ∃ P, EffTy j T P := by
    rcases or_inv body with known | call
    · exact has_univ_le_sound (EnvSat.entries he) ht known
    exact BLo_univ_inv (goal_call_sound (ok ρ env _ _ call he0) (.conc (tUniv j)) ht)
  obtain ⟨_,ty⟩ := type
  obtain ⟨r,ev,good⟩ := BLo_effLoK (exact_transfer ty up)
  exact ⟨r,back _ ev,good⟩

theorem Ops_form_sound {n go goM ρ env j a f k A F}
    (ok : GoOk n goM) (he : EnvSat ρ (n+1) env) (ha : Den ρ a A) (hf : Den ρ f F)
    (form : form_ty_m go goM (.fork env (lenT ρ)) (natToTree j) a f k = .leaf) :
    ∃ P, ∃ Q : Tree → Tree → Prop, EffTy j A P ∧ (∀ x, P x → ∃ B, EvalsTo F x B) ∧
      (∀ x B, P x → EvalsTo F x B → EffTy j B (Q x)) := by
  unfold form_ty_m at form
  simp only [pair_fst_m,pair_snd_m,triT] at form
  obtain ⟨_,h⟩ := and_inv form
  obtain ⟨left,right⟩ := and_inv h
  have lo := goal_call_sound (ok ρ env _ _ left (envSat_le (Nat.le_succ n) he)) (.conc (tUniv j)) ha
  obtain ⟨P,ty⟩ := BLo_univ_inv lo
  have family : ∀ x, P x → ∃ B, EvalsTo F x B ∧ ∃ R, EffTy j B R := by
    intro x hx
    have next := ty_assume_sound he ha ((bridge (n+1) ty x).2 hx)
    rw [← lenT_snoc ρ x] at right
    obtain ⟨B,eb,lo⟩ := goal_result_sound (ok (ρ ++ [x]) _ _ _ right next)
      (.conc (tUniv j)) (den_ext (ext_app ρ [x]) hf) (.sym (symAt_len ρ x []))
    exact ⟨B,eb,BLo_univ_inv lo⟩
  refine ⟨P,fun x y => ∃ B R, EvalsTo F x B ∧ EffTy j B R ∧ R y,ty,?_,?_⟩
  · intro x hx
    obtain ⟨B,e,_⟩ := family x hx
    exact ⟨B,e⟩
  intro x B hx e
  obtain ⟨_,e',R,hr⟩ := family x hx
  cases evalsTo_det e e'
  have iff : ∀ y, R y ↔ ∃ D S, EvalsTo F x D ∧ EffTy j D S ∧ S y := by
    intro y
    refine ⟨fun p => ⟨_,_,e,hr,p⟩,?_⟩
    rintro ⟨D,S,ed,hd,s⟩
    cases evalsTo_det e ed
    exact (tySemEff_det hd hr y).mp s
  cases hr with
  | intro total valid =>
    exact .intro (fun y h => total y ((iff y).mpr h)) (fun y r h => EffSem_iff (valid y r h) (iff y))

theorem Ops_intro_sound {n N go goM ρ env goal steps pf ind}
    (lt : n < N) (ok : GoOk n goM)
    (h : intro_fn_m go goM (.fork env (lenT ρ)) goal steps pf ind = .leaf) :
    GoalOk N ρ env goal := by
  intro he
  have le := Nat.le_of_lt lt
  have he0 := envSat_le le he
  unfold intro_fn_m at h
  obtain ⟨some,h⟩ := and_inv h
  obtain ⟨p,read⟩ := is_stem_inv some
  rw [read] at h
  refine read_op_sound (go := go) (pf := pf) le ok he read ?_
  intro tag a b res t A B eq ht ha hb
  subst p
  simp only [pair_fst_m,pair_snd_m,triT] at h
  obtain ⟨tagEq,h⟩ := and_inv h
  obtain ⟨h,finish⟩ := and_inv h
  obtain ⟨fork,body⟩ := and_inv h
  refine ⟨?_,finish⟩
  obtain ⟨F,f,rfl,hF,hf⟩ := v_is_fork_sound fork hb
  cases tree_eq_inv _ _ tagEq
  rw [den_conc_inv ht]
  change HeadOk N goal (tTyForall A F f)
  constructor
  · intro mode
    rw [selT_neg mode] at body
    refine .forall_ ?_ (eff_pure_eval _) .eff_t
    intro x
    induction x using strictSub_ind with
    | _ x ih =>
      intro hx
      have next := ty_assume_sound (envSat_le lt he) ha (BUp_le lt _ _ hx)
      have ex := ext_app ρ [x]
      have recSat : LayerSat (ρ ++ [x]) n
          (.fork N6 (.fork (v_right_m b) (.fork (.fork a (v_left_m b)) (.fork N2 (lenT ρ))))) := by
        refine .recur (den_ext ex hf) (den_ext ex ha) (den_ext ex hF) (.sym (symAt_len ρ x [])) ?_
        intro y sub lo B e
        obtain ⟨D,z,ed,ez,lz⟩ := ih y sub (BLo_BUp N _ _ (BLo_le le _ _ lo))
        cases evalsTo_det e ed
        exact ⟨z,ez,BUp_le le _ _ (BLo_BUp N _ _ lz)⟩
      rw [← lenT_snoc ρ x] at body
      have sym := Den.sym (symAt_len ρ x [])
      have checked := ok (ρ ++ [x]) _ _ _ body
      have sat := selT_ind (P := EnvSat (ρ ++ [x]) n) (c := ind)
        (fun _ => envSat_push next recSat) (fun _ => next)
      obtain ⟨D,y,ed,ey,lo⟩ := goal_body_sound (checked sat) (den_ext ex hF) (den_ext ex hf) sym
      exact ⟨D,y,ed,ey,BLo_le lt _ _ lo⟩
  · intro args j eq hj
    subst goal
    have mode : valid_goal_m (.fork N1 args) = .leaf := rfl
    rw [selT_pos mode] at body
    obtain ⟨_,form⟩ := and_inv body
    simp only [pair_fst_m,pair_snd_m,triT] at form hj
    rw [hj] at form
    obtain ⟨_,_,ty,total,valid⟩ := Ops_form_sound ok (envSat_le lt he) ha hF form
    exact ⟨_,.op_forall ty total valid⟩

theorem pi_step_sound : SoundHandler pi_step_m := by
  intro N0 N go goM ρ env goal op k hlt hgo h
  unfold pi_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, hchk⟩ | ⟨_, h1⟩
  · exact Ops_intro_sound hlt hgo hchk
  rcases selT_cases h1 with ⟨_, happ⟩ | ⟨_, hf⟩
  · intro hE
    obtain ⟨_, hp⟩ := and_inv happ
    obtain ⟨hp, hcf⟩ := and_inv hp
    obtain ⟨l, hlay, ht, hk, hpp⟩ := has_pair_sat (EnvSat.entries hE) hp
    obtain ⟨f', A', F', tf, TA, TF, rfl, hDf, hA, hF, hpi⟩ := layer_inv5 hlay ht
    simp only [pair_fst_m, pair_snd_m, triT] at hk hpp
    rw [hk] at hDf
    rw [← hpp] at hcf
    exact Ops_fn_call_sound hlt hgo hE hDf hA hF (fun tx _ => hpi tx) hcf hE
  · exact Tree.noConfusion hf

theorem ind_step_sound : SoundHandler ind_step_m := by
  intro N0 N go goM ρ env goal op k hlt hgo h
  unfold ind_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, hchk⟩ | ⟨_, h1⟩
  · rcases selT_cases hchk with ⟨mode,valid⟩ | ⟨_,check⟩
    · obtain ⟨args,rfl⟩ := tagged_inv mode
      intro he j hj r inv
      exact Ops_ind_valid_sound hlt hgo valid he j hj r inv
    · exact Ops_intro_sound hlt hgo check
  rcases selT_cases h1 with ⟨_, happ⟩ | ⟨_, hf⟩
  · intro hE
    rcases selT_cases happ with ⟨hhit, h2a⟩ | ⟨_, hf⟩
    · rcases selT_cases h2a with ⟨hsub, h3⟩ | ⟨_, hf⟩
      · obtain ⟨p, hp⟩ := is_stem_inv hhit
        obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat (EnvSat.entries hE) hp
        obtain ⟨f0, A0, F0, orig0, tf, TA, TF, to, rfl, hDf, hA, hF, ho, hih⟩ := layer_inv6 hlay ht
        have ef : f0 = resolve_head_m (pair_snd_m env) (pair_fst_m (pair_snd_m op)) := hk
        have ep : Tree.fork (Tree.fork A0 F0) orig0 = p := hpp
        rw [hp, ← ep] at h3 hsub
        rw [ef] at hDf
        exact Ops_fn_call_sound hlt hgo hE hDf hA hF
          (fun tx hDx => hih tx (strict_subterm_sound (deep_sound (EnvSat.entries hE) hDx)
            (deep_sound (EnvSat.entries hE) ho) hsub)) h3 hE
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem tree_cases_sound {n goM ρ env va vf vv A F fn k}
    (ok : GoOk n goM) (he : EnvSat ρ (n+1) env) (ha : Den ρ va A) (hf : Den ρ vf F) (hv : Den ρ vv fn)
    (cases : let branches := tree_cases_m (Tree.fork env (lenT ρ)) va vf vv
             let run := fun b p => goM (Tree.fork (pair_fst_m b) (Tree.fork (pair_snd_m b) p)) = Tree.leaf
             run (pair_fst_m branches) (pair_fst_m k) ∧
             run (pair_fst_m (pair_snd_m branches)) (pair_fst_m (pair_snd_m k)) ∧
             run (pair_snd_m (pair_snd_m branches)) (pair_snd_m (pair_snd_m k))) :
    PiLo (BLo (n+1)) (BUp (n+1)) A F fn := by
  have parent : ∀ x children, BUp (n+1) A x →
      EnvSat (ρ ++ x :: children) n (ty_assume_m env va (lenT ρ)) :=
    fun x children hx => by
      have next := envSat_ext (ext_app (ρ ++ [x]) children) (ty_assume_sound he ha hx)
      simpa using next
  have domain : ∀ x children, BUp (n+1) A x →
      ListSat (ρ ++ x :: children) (n+1) (.fork (.fork N8 (.fork (.fork N2 (lenT ρ)) va)) .leaf) :=
    fun x children hx => .cons (.typed (.sym (symAt_len ρ x children)) (den_ext (ext_app ρ _) ha) hx) .nil
  have weaken : ∀ x, (BUp (n+1) A x → ∃ T y, EvalsTo F x T ∧ EvalsTo fn x y ∧ BLo (n+1) T y) →
      BUp (n+1) A x → ∃ T y, EvalsTo F x T ∧ EvalsTo fn x y ∧ BUp n T y := by
    intro x ih hx
    obtain ⟨T, y, ht, hy, hb⟩ := ih hx
    exact ⟨T, y, ht, hy, BUp_le (Nat.le_succ n) _ _ (BLo_BUp _ _ _ hb)⟩
  obtain ⟨leaf, stem, fork⟩ := cases
  have fst : ∀ x y, pair_fst_m (.fork x y) = x := fun _ _ => rfl
  have snd : ∀ x y, pair_snd_m (.fork x y) = y := fun _ _ => rfl
  simp only [tree_cases_m,fst,snd] at leaf stem fork
  intro x
  induction x with
  | leaf =>
    intro hx
    have ext := ext_app ρ [Tree.leaf]
    have e := envSat_push (parent _ [] hx) (LayerSat.subst (symAt_len ρ _ []) (Den.conc _))
    rw [← lenT_snoc ρ Tree.leaf] at leaf
    exact goal_body_sound (ok _ _ _ _ leaf (split_facts_sound (domain _ [] hx) e)) (den_ext ext hf) (den_ext ext hv) (.conc _)
  | stem c ih =>
    intro hx
    have ext := ext_app ρ [Tree.stem c, c]
    have hc := Den.sym (symAt_len1 ρ (Tree.stem c) c [])
    have e := tree_ih_sound (parent _ [c] hx) (den_ext ext ha)
      (den_ext ext hf) (den_ext ext hv) hc (weaken c ih)
    have hd := den_v_stem hc
    have e' := envSat_push e (LayerSat.subst (symAt_len ρ _ [c]) hd)
    rw [← lenT_snoc2 ρ (Tree.stem c) c] at stem
    exact goal_body_sound (ok _ _ _ _ stem (split_facts_sound (domain _ [c] hx) e')) (den_ext ext hf) (den_ext ext hv) hd
  | fork l r il ir =>
    intro hx
    let x := Tree.fork l r
    have ext := ext_app ρ [x, l, r]
    have hl := Den.sym (symAt_len1 ρ x l [r])
    have hr : symAt (ρ ++ [x, l, r]) (Tree.fork Tree.leaf (Tree.fork Tree.leaf (lenT ρ))) = some r := by
      rw [← lenT_snoc2 ρ x l]
      simpa using symAt_len (ρ ++ [x, l]) r []
    have e := tree_ih_sound (parent _ [l,r] hx) (den_ext ext ha)
      (den_ext ext hf) (den_ext ext hv) hl (weaken l il)
    have e' := tree_ih_sound e (den_ext ext ha)
      (den_ext ext hf) (den_ext ext hv) (Den.sym hr) (weaken r ir)
    have hd := den_v_fork hl (Den.sym hr)
    have e'' := envSat_push e' (LayerSat.subst (symAt_len ρ _ [l,r]) hd)
    have len := lenT_snoc (ρ ++ [x,l]) r
    rw [lenT_snoc2] at len
    simp only [List.append_assoc, List.cons_append, List.nil_append] at len
    rw [← len] at fork
    exact goal_body_sound (ok _ _ _ _ fork (split_facts_sound (domain _ [l,r] hx) e'')) (den_ext ext hf) (den_ext ext hv) hd

theorem tree_rec_step_sound : SoundHandler tree_rec_step_m := by
  intro n N go goM ρ env goal op k lt ok h he
  have le := Nat.le_of_lt lt
  unfold tree_rec_step_m at h
  simp only [pair_fst_m,pair_snd_m,triT] at h
  rcases selT_cases h with ⟨_,h⟩ | ⟨_,bad⟩
  · rcases selT_cases h with ⟨mode,valid⟩ | ⟨mode,h⟩
    · obtain ⟨args,rfl⟩ := tagged_inv mode
      intro j hj r inv
      exact Ops_ind_valid_sound lt ok valid he j hj r inv
    obtain ⟨some,h⟩ := and_inv h
    obtain ⟨p,read⟩ := is_stem_inv some
    rw [read] at h
    refine read_op_sound (go := go) (pf := k) le ok he read ?_
    intro tag a b res t A B eq ht ha hb
    subst p
    simp only [pair_fst_m,pair_snd_m,triT] at h
    obtain ⟨tagEq,h⟩ := and_inv h
    obtain ⟨h,finish⟩ := and_inv h
    obtain ⟨fork,h⟩ := and_inv h
    have h := (and_inv (and_inv (and_inv (and_inv (and_inv (and_inv (and_inv (and_inv (and_inv h).2).2).2).2).2).2).2).2).2
    obtain ⟨l,h⟩ := and_inv h
    obtain ⟨s,f⟩ := and_inv h
    refine ⟨⟨?_,fun args _ e _ => False.elim (mode (e ▸ rfl))⟩,finish⟩
    intro _
    obtain ⟨F,fn,rfl,hF,hf⟩ := v_is_fork_sound fork hb
    cases tree_eq_inv _ _ tagEq
    rw [den_conc_inv ht]
    have pi := tree_cases_sound (k := selT (tree_eq_m res (.stem t_eff_pure)) k (pair_fst_m k)) ok (envSat_le lt he) ha hF hf ⟨l,s,f⟩
    exact effLo_mono (BLo_le lt) (BUp_le lt) (.forall_ pi (eff_pure_eval _) .eff_t)
  · exact Tree.noConfusion bad

-- The generated constructors take hundreds of symbolic steps. Materialize each state
-- once, then let the kernel check the individual transitions by definitional equality.
section
open Lean Meta Elab Tactic
private partial def normalizeCtorState (e : Expr) : MetaM Expr := do
  if e.isFVar || e.isConst then return e
  let e ← withTransparency .all <| whnf e
  if e.isAppOf ``Tree.fork then
    return mkApp2 (mkConst ``Tree.fork) (← normalizeCtorState e.appFn!.appArg!) (← normalizeCtorState e.appArg!)
  else if e.isAppOf ``Tree.stem then
    return mkApp (mkConst ``Tree.stem) (← normalizeCtorState e.appArg!)
  else if e.isFVar || e.isConst then return e
  else throwError "not a tree {e}"

private def ctorStart (f a b : Tree) : Tree :=
  .fork (.fork .leaf .leaf) (.fork (.stem f) (.fork a (.fork (.fork .leaf b) .leaf)))

private def ctorResult (n : Nat) (m : Tree) : Tree :=
  let r := m_steps_env_go_m (natToTree n) t_empty_env tFalse m
  pair_fst_m (selT (selT (is_fork_m r) (is_leaf_m (pair_fst_m r)) tFalse)
    (.stem (resolve_head_m (pair_snd_m t_empty_env) (pair_snd_m r))) .leaf)

private theorem ctorStep (n : Nat) (s v out : Tree)
    (eq : m_step_env_m t_empty_env tFalse (.fork (.fork .leaf .leaf) s) = v)
    (tail : ctorResult n v = out) :
    ctorResult (n+1) (.fork (.fork .leaf .leaf) s) = out := by
  subst v
  exact tail

private theorem m_steps_env_go_succ (n : Nat) (env inv s : Tree) :
    m_steps_env_go_m (natToTree (n + 1)) env inv (.fork (.fork .leaf .leaf) s) =
      m_steps_env_go_m (natToTree n) env inv (m_step_env_m env inv (.fork (.fork .leaf .leaf) s)) := rfl

private theorem construct_ty_eq_ctorResult (f a b : Tree) :
    construct_ty_m f a b = ctorResult 512 (ctorStart f a b) := by
  unfold construct_ty_m ctorResult ctorStart
  rw [m_steps_env_go_succ 511]
  rfl

elab "traceBuild" : tactic => withMainContext do
  let target ← getMainTarget
  let startArgs := target.appFn!.appArg!.appArg!.getAppArgs
  let mut m ← normalizeCtorState (mkApp3 (mkConst ``ctorStart) startArgs[0]! startArgs[1]! startArgs[2]!)
  let mut frames := #[]
  for n in [:512] do
    unless m.isAppOf ``Tree.fork && m.appFn!.appArg!.isAppOf ``Tree.fork do break
    let v ← normalizeCtorState (mkApp3 (mkConst ``m_step_env_m) (mkConst ``t_empty_env) (mkConst ``tFalse) m)
    frames := frames.push (mkApp5 (mkConst ``ctorStep) (mkRawNatLit (511 - n)) m.appArg! v target.appArg! (← mkEqRefl v))
    m := v
  let mut pf ← mkEqRefl target.appArg!
  for frame in frames.reverse do pf := mkApp frame pf
  (← getMainGoal).assign pf
  replaceMainGoal []

def v_family (tag a b : Tree) : Tree :=
  v_fork_m
    (v_stem_m
      (v_fork_m
        (.stem (.stem (.fork .leaf (.fork (.stem (.fork .leaf .leaf)) (.stem .leaf)))))
        (v_fork_m
          (.stem (.stem (.fork .leaf (.stem tag))))
          (v_fork_m (v_stem_m (v_fork_m tFalse (v_stem_m a))) (v_stem_m b)))))
    (.stem (.fork .leaf t_eff_pure))

set_option maxHeartbeats 8000000 in
theorem buildW (a b : Tree) : construct_ty_m t_W a b = v_family N2 a b := by
  rw [construct_ty_eq_ctorResult]; cases a <;> cases b <;> traceBuild
set_option maxHeartbeats 8000000 in
theorem buildPi (a b : Tree) : construct_ty_m t_Pi a b = v_family .leaf a b := by
  rw [construct_ty_eq_ctorResult]; cases a <;> cases b <;> traceBuild
set_option maxHeartbeats 8000000 in
theorem buildFn (a b : Tree) : construct_ty_m t_Fn a b = v_family .leaf a (v_fork_m tFalse b) := by
  rw [construct_ty_eq_ctorResult]; cases a <;> cases b <;> traceBuild
end

theorem den_W {ρ a b A B} (ha : Den ρ a A) (hb : Den ρ b B) :
    Den ρ (construct_ty_m t_W a b) (tW A B) := by
  rw [buildW]
  exact den_v_fork (den_v_stem (den_v_fork (.conc _) (den_v_fork (.conc _)
    (den_v_fork (den_v_stem (den_v_fork (.conc _) (den_v_stem ha))) (den_v_stem hb))))) (.conc _)

theorem den_Pi {ρ a b A B} (ha : Den ρ a A) (hb : Den ρ b B) :
    Den ρ (construct_ty_m t_Pi a b) (tPi A B) := by
  rw [buildPi]
  exact den_v_fork (den_v_stem (den_v_fork (.conc _) (den_v_fork (.conc _)
    (den_v_fork (den_v_stem (den_v_fork (.conc _) (den_v_stem ha))) (den_v_stem hb))))) (.conc _)

theorem den_children {ρ a b p A B P} (ha : Den ρ a A) (hb : Den ρ b B) (hp : Den ρ p P) :
    Den ρ (construct_ty_m t_Fn p (construct_ty_m t_W a b)) (tPi P (.fork .leaf (tW A B))) := by
  rw [buildFn, ← buildPi]
  exact den_Pi hp (den_v_fork (.conc _) (den_W ha hb))

theorem child_w {n A B y} (lo : BLo (n+1) (tW A B) y) : WLo (BLo n) (BUp n) A B y := by
  obtain ⟨r,e,good⟩ := BLo_effLoK lo
  rw [evalsTo_det e (w_eval A B y)] at good
  cases good with | in_w h => exact h

theorem w_step_sound : SoundHandler w_step_m := by
  intro n N go goM ρ env goal op k lt ok h he
  have le := Nat.le_of_lt lt
  have he0 := envSat_le le he
  unfold w_step_m at h
  have fst : ∀ x y, pair_fst_m (.fork x y) = x := fun _ _ => rfl
  have snd : ∀ x y, pair_snd_m (.fork x y) = y := fun _ _ => rfl
  simp only [fst,snd] at h
  rcases selT_cases h with ⟨_,check⟩ | ⟨_,h⟩
  · obtain ⟨some,h⟩ := and_inv check
    obtain ⟨p,read⟩ := is_stem_inv some
    rw [read] at h
    refine read_op_sound (go := go) (pf := k) le ok he read ?_
    intro tag a b res t A X eq ht ha hb
    subst p
    have stem : ∀ x, pair_fst_m (.stem x) = x := fun _ => rfl
    simp only [fst,snd,stem] at h
    obtain ⟨tagEq,h⟩ := and_inv h
    obtain ⟨h,finish⟩ := and_inv h
    obtain ⟨fork,body⟩ := and_inv h
    refine ⟨?_,finish⟩
    obtain ⟨B,w,rfl,hB,hw⟩ := v_is_fork_sound fork hb
    cases tree_eq_inv _ _ tagEq
    rw [den_conc_inv ht]
    change HeadOk N goal (tTyInW A B w)
    constructor
    · intro mode
      rw [selT_neg mode] at body
      obtain ⟨shape,h⟩ := and_inv body
      obtain ⟨_,h⟩ := and_inv h
      obtain ⟨l,h⟩ := and_inv h
      obtain ⟨pos,r⟩ := and_inv h
      obtain ⟨x,f,rfl,hx,hf⟩ := v_is_fork_sound shape hw
      have lo := goal_call_sound (ok ρ env _ _ l he0) ha hx
      obtain ⟨v,ev⟩ := is_stem_inv pos
      rw [ev,stem] at r
      obtain ⟨P,ep,hp⟩ := eval_mach_sim he0 (sim_den (.run hB hx .nil)) ev
      have children := goal_call_sound (ok ρ env _ _ r he0) (den_children ha hB hp) hf
      refine .in_w (.sup x f P (BLo_le lt _ _ lo) ep ?_ ?_) (eff_pure_eval _) .eff_t
      · intro y hy
        obtain ⟨_,c,_,ec,_⟩ := apply_pi children y (BUp_le le _ _ hy)
        exact ⟨c,ec⟩
      · intro y c hy ec
        obtain ⟨R,d,er,ed,ld⟩ := apply_pi children y (BUp_le le _ _ hy)
        rw [evalsTo_det er (evals_K _ _),evalsTo_det ed ec] at ld
        exact child_w (BLo_le (Nat.le_succ_of_le le) _ _ ld)
    · intro args j eq hj
      subst goal
      have mode : valid_goal_m (.fork N1 args) = .leaf := rfl
      rw [selT_pos mode,snd,hj] at body
      obtain ⟨_,_,ty,total,valid⟩ := Ops_form_sound ok (envSat_le lt he) ha hB body
      exact ⟨_,.op_w ty total valid⟩
  obtain ⟨_,h⟩ := and_inv h
  obtain ⟨hit,call⟩ := and_inv h
  obtain ⟨ab,hab⟩ := is_stem_inv hit
  obtain ⟨l,hlay,ht,hk,hpp⟩ := lookup_tagged_sat (EnvSat.entries he) hab
  obtain ⟨key,a,b,w,A,B,rfl,hw,ha,hb,up⟩ := layer_inv11 hlay ht
  have ek : key = .fork N2 (pair_fst_m (pair_snd_m op)) := hk
  have eab : .fork a b = ab := hpp
  subst key ab
  have hu := den_sym_inv hw
  rw [hab] at call
  have stem : ∀ x, pair_fst_m (.stem x) = x := fun _ => rfl
  simp only [fst,snd,stem] at call
  cases up with
  | sup x f hx tot child =>
    have ex := ext_app ρ [x,f]
    have first := ty_assume_sound (envSat_le lt he) ha (BUp_le lt _ _ hx)
    have first' := envSat_ext (ext_app (ρ ++ [x]) [f]) first
    simp only [List.append_assoc, List.cons_append, List.nil_append] at first'
    have dx := Den.sym (symAt_len ρ x [f])
    have df := Den.sym (symAt_len1 ρ x f [])
    have next := split_facts_sound (u := env) (listSat_ext ex (EnvSat.entries (envSat_le lt he)))
      (envSat_push first' (.subst (symAt_ext ex hu) (den_v_fork dx df)))
    rw [← lenT_snoc2 ρ x f] at call
    refine GoalResult.weaken ex le (ok _ _ _ _ call ?_)
    refine selT_ind (P := EnvSat (ρ ++ [x,f]) n) (fun some => ?_) (fun _ => next)
    obtain ⟨v,ev⟩ := is_stem_inv some
    rw [ev,stem]
    have ex1 := ext_app ρ [x]
    obtain ⟨P,ep,hp⟩ := eval_mach_sim first (sim_den (.run (den_ext ex1 hb) (.sym (symAt_len ρ x [])) .nil)) ev
    have hp' := den_ext (ext_app (ρ ++ [x]) [f]) hp
    simp only [List.append_assoc, List.cons_append, List.nil_append] at hp'
    refine ty_assume_base_sound next df (den_children (den_ext ex ha) (den_ext ex hb) hp') ?_
    apply BUp_le lt
    apply assume_pi
    intro y hy
    obtain ⟨z,ez⟩ := tot P ep y hy
    exact ⟨_,z,evals_K _ _,ez,assume_w (child P ep y z hy ez)⟩

theorem inspect_w_data {ρ env tv p}
    (ev : inspect_ty_m (.fork env (lenT ρ)) tv = .stem p)
    (tag : tree_eq_m (pair_fst_m p) (.stem N2) = .leaf) :
    ∃ a b A B, pair_snd_m p = .fork a b ∧ Den ρ a A ∧ Den ρ b B := by
  have tag := tree_eq_inv _ _ tag
  unfold inspect_ty_m at ev
  simp only [pair_fst_m,pair_snd_m,triT] at ev
  rcases selT_cases ev with ⟨_,ev⟩ | ⟨_,bad⟩
  · rcases selT_cases ev with ⟨_,ev⟩ | ⟨_,bad⟩
    · rcases selT_cases ev with ⟨guard,ev⟩ | ⟨_,bad⟩
      · obtain ⟨_,wa⟩ := and_inv (and_inv guard).2
        rcases selT_cases ev with ⟨simple,e⟩ | ⟨_,ev⟩
        · cases Tree.stem.inj e
          rcases or_inv (and_inv simple).1 with univ | stem
          · have eq := tag.symm.trans (tree_eq_inv _ _ univ); cases eq
          · have eq := (congrArg v_is_stem_m tag).symm.trans stem; cases eq
        rcases selT_cases ev with ⟨fork,e⟩ | ⟨_,bad⟩
        · obtain ⟨_,wb⟩ := and_inv (and_inv fork).2
          obtain ⟨A,ha⟩ := v_wf_den wa
          obtain ⟨B,hb⟩ := v_wf_den wb
          cases Tree.stem.inj e
          exact ⟨_,_,_,_,rfl,ha,hb⟩
        · cases bad
      · cases bad
    · cases bad
  · cases bad

theorem w_rec_step_sound : SoundHandler w_rec_step_m := by
  intro n N go goM ρ env goal op k lt ok h he
  have le := Nat.le_of_lt lt
  have he0 := envSat_le le he
  unfold w_rec_step_m at h
  obtain ⟨mode,h⟩ := and_inv h
  have mode := not_inv mode
  obtain ⟨_,h⟩ := and_inv h
  obtain ⟨some,h⟩ := and_inv h
  obtain ⟨p,read⟩ := is_stem_inv some
  rw [read] at h
  refine read_op_sound (go := go) (pf := k) le ok he read ?_
  intro tag dom b res t D X eq ht hd hb
  subst p
  obtain ⟨tagEq,h⟩ := and_inv h
  obtain ⟨h,finish⟩ := and_inv h
  obtain ⟨fork,h⟩ := and_inv h
  obtain ⟨inspect,h⟩ := and_inv h
  obtain ⟨q,eq⟩ := is_stem_inv inspect
  rw [eq] at h
  obtain ⟨codeAndFork,h⟩ := and_inv h
  obtain ⟨codeEq,_⟩ := and_inv codeAndFork
  obtain ⟨va,vb,A,B,hp,ha,hB⟩ := inspect_w_data eq codeEq
  obtain ⟨wait,h⟩ := and_inv h
  obtain ⟨same,call⟩ := and_inv h
  refine ⟨⟨?_,fun args _ e _ => False.elim (mode (e ▸ rfl))⟩,finish⟩
  intro _
  obtain ⟨F,fn,rfl,hf,hfn⟩ := v_is_fork_sound fork hb
  cases tree_eq_inv _ _ tagEq
  rw [den_conc_inv ht]
  change tree_eq_m dom (construct_ty_m t_W (pair_fst_m (pair_snd_m q)) (pair_snd_m (pair_snd_m q))) = .leaf at same
  rw [hp] at same
  have same : dom = construct_ty_m t_W va vb := tree_eq_inv _ _ same
  rw [same] at hd
  rw [den_det hd (den_W ha hB)]
  obtain ⟨step,rfl,ds⟩ := is_wait_of_sound (h := t_w_rec_h) wait hfn
  have data := den_v_fork (den_W ha hB) hf
  have d := den_Pi ha (den_v_fork (den_v_stem (den_sealed t_w_at_shape data)) hB)
  have call' : goM (.fork (.fork env (lenT ρ)) (.fork (goal_call_m (construct_ty_m t_Pi va
      (v_fork_m (v_stem_m (v_fork_m (.stem (.stem t_w_at_shape)) (v_fork_m tFalse (v_fork_m (construct_ty_m t_W va vb) (v_left_m b))))) vb))
      (resolve_head_m (pair_snd_m env) (v_right_m (v_right_m (v_right_m b)))))
      (selT (tree_eq_m res (.stem t_eff_pure)) k (pair_fst_m k)))) = .leaf := by
    rw [show pair_snd_m (pair_fst_m (.stem q)) = .fork va vb from hp] at call
    have hva : pair_fst_m (Tree.fork va vb) = va := rfl
    have hvb : pair_snd_m (Tree.fork va vb) = vb := rfl
    have hb' : pair_fst_m (pair_snd_m (pair_snd_m (pair_fst_m (Tree.stem (Tree.fork (Tree.stem Tree.leaf) (Tree.fork dom (Tree.fork b res))))))) = b := rfl
    have hres' : pair_snd_m (pair_snd_m (pair_snd_m (pair_fst_m (Tree.stem (Tree.fork (Tree.stem Tree.leaf) (Tree.fork dom (Tree.fork b res))))))) = res := rfl
    have hctx : pair_fst_m (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork goal (Tree.fork op k))) = Tree.fork env (lenT ρ) := rfl
    have hk : pair_snd_m (pair_snd_m (pair_snd_m (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork goal (Tree.fork op k))))) = k := rfl
    rw [hva, hvb, hb', hres', hctx, hk] at call
    generalize construct_ty_m t_W va vb = cw at call ⊢
    generalize construct_ty_m t_Pi va = cp at call ⊢
    have hseal : ∀ p,
        selT (is_stem_m (selT (is_stem_m p) (.stem (.fork .leaf (pair_fst_m p))) (.fork N1 (.fork (.stem .leaf) p))))
          (.stem (.fork (.stem t_w_at_shape) (pair_fst_m (selT (is_stem_m p) (.stem (.fork .leaf (pair_fst_m p))) (.fork N1 (.fork (.stem .leaf) p))))))
          (.fork N1 (.fork (.stem (.stem t_w_at_shape)) (selT (is_stem_m p) (.stem (.fork .leaf (pair_fst_m p))) (.fork N1 (.fork (.stem .leaf) p))))) =
        v_fork_m (.stem (.stem t_w_at_shape)) (v_fork_m tFalse p) := fun p => by cases p <;> rfl
    rw [hseal] at call
    exact call
  have valid := goal_call_sound (ok ρ env _ _ call' he0) d (resolve_env_sound he ds)
  exact effLo_mono (BLo_le lt) (BUp_le lt) (.forall_ (w_rec_sound valid) (eff_pure_eval _) .eff_t)


theorem eff_engine_sound (h : Tree) (hC1 : Tree → (Tree → Tree) → Tree)
    (hM : Tree → (Tree → Tree) → Tree → Tree) (hsound : SoundHandler hM) :
    ∀ branch N, proofSize branch ≤ N → GoOk N (eff_engine_m h hC1 hM branch) := by
  intro branch
  induction branch with
  | leaf | stem =>
    intro N _ ρ env goal pf hr hE
    exact absurd (selT_false_inv hr).1 (env_not_pruned hE)
  | fork l r il ir =>
    intro N hn ρ env goal pf hr
    let m := max (proofSize l) (proofSize r)
    have hl : proofSize l ≤ m := Nat.le_max_left _ _
    have hr' : proofSize r ≤ m := Nat.le_max_right _ _
    have hlt : m < N := hn
    rcases selT_cases hr with ⟨hp, _⟩ | ⟨_, hr1⟩
    · intro hE
      exact absurd hp (env_not_pruned hE)
    rcases selT_cases hr1 with ⟨_, hr2⟩ | ⟨_, hr2⟩
    · exact hsound m N _ _ ρ env goal _ r hlt
        (ir m hr') (selT_false_inv hr2).2
    · rcases selT_cases hr2 with ⟨_, hlft⟩ | ⟨_, hrgt⟩
      · exact il N (Nat.le_trans hl (Nat.le_of_lt hlt)) ρ env goal pf hlft
      · exact ir N (Nat.le_trans hr' (Nat.le_of_lt hlt)) ρ env goal pf hrgt

theorem check_eff_m_bound {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree} (hsound : SoundHandler hM)
    {T v pf : Tree} (hchk : check_eff_m h hC1 hM T v pf = Tree.leaf) :
    BLo (proofSize pf + 1) T v := by
  have hg := eff_engine_sound h hC1 hM hsound pf (proofSize pf) (Nat.le_refl _) [] t_empty_env
    (goal_call_m (.stem T) (.stem v)) pf hchk EnvSat.empty
  exact goal_call_sound hg (.conc T) (.conc v)

theorem check_eff_m_sound {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree} (hsound : SoundHandler hM)
    {T v pf : Tree} (hchk : check_eff_m h hC1 hM T v pf = Tree.leaf) :
    SemInhabits T v := by
  intro lvl P hP
  exact (bridge _ hP v).1 (check_eff_m_bound hsound hchk)

theorem dispatch_row_sound (row : Tree) : SoundHandler (dispatch_row_m row) := by
  intro m n go goM ρ env goal op k lt ok h
  unfold dispatch_row_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, bad⟩ | ⟨_, h⟩
  · exact Tree.noConfusion bad
  rcases selT_cases h with ⟨_, step⟩ | ⟨_, h⟩
  · exact pure_step_sound m n go goM ρ env goal _ k lt ok step
  rcases selT_cases h with ⟨_, step⟩ | ⟨_, h⟩
  · exact pi_step_sound m n go goM ρ env goal _ k lt ok (and_inv step).2
  rcases selT_cases h with ⟨_, step⟩ | ⟨_, h⟩
  · exact univ_step_sound m n go goM ρ env goal _ k lt ok (and_inv step).2
  rcases selT_cases h with ⟨_, step⟩ | ⟨_, h⟩
  · exact ind_step_sound m n go goM ρ env goal _ k lt ok (and_inv step).2
  rcases selT_cases h with ⟨_, step⟩ | ⟨_, h⟩
  · exact w_step_sound m n go goM ρ env goal _ k lt ok (and_inv step).2
  rcases selT_cases h with ⟨_, step⟩ | ⟨_, h⟩
  · exact tree_rec_step_sound m n go goM ρ env goal _ k lt ok (and_inv step).2
  rcases selT_cases h with ⟨_, step⟩ | ⟨_, h⟩
  · exact w_rec_step_sound m n go goM ρ env goal _ k lt ok (and_inv step).2
  rcases selT_cases h with ⟨_, step⟩ | ⟨_, h⟩
  · exact intensional_step_sound m n go goM ρ env goal _ k lt ok (and_inv step).2
  exact Tree.noConfusion h

theorem row_handler_sound {h : Tree} (hv : RowHandler h) :
    ∃ (hC1 : Tree → (Tree → Tree) → Tree) (hM : Tree → (Tree → Tree) → Tree → Tree),
      (∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM)) ∧
      (∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr)) ∧
      SoundHandler hM := by
  obtain ⟨row, eval⟩ := hv
  rw [evalsTo_det eval (dispatch_row_l1 row)]
  exact ⟨dispatch_row_c2 row, dispatch_row_m row, dispatch_row_l2 row,
    dispatch_row_l3 row, dispatch_row_sound row⟩

-- ================================================================
-- Stack monotonicity
-- ================================================================

def GoLe (f g : Tree → Tree) : Prop :=
  ∀ r, f r = Tree.leaf → g r = Tree.leaf

theorem branch_mono {c a b x y : Tree}
    (yes : a = Tree.leaf → x = Tree.leaf) (no : b = Tree.leaf → y = Tree.leaf) :
    selT c a b = Tree.leaf → selT c x y = Tree.leaf := by
  cases c <;> assumption

theorem and_mono {a b x y : Tree}
    (left : a = Tree.leaf → x = Tree.leaf) (right : b = Tree.leaf → y = Tree.leaf)
    (h : selT a b (Tree.stem Tree.leaf) = Tree.leaf) : selT x y (Tree.stem Tree.leaf) = Tree.leaf := by
  obtain ⟨ha, hb⟩ := and_inv h
  rw [left ha, right hb]; rfl

macro "mono_step " h:ident : tactic => `(tactic|
  repeat' first
    | exact id
    | exact $h _
    | apply branch_mono
    | apply and_mono
    | intro bad; exact Tree.noConfusion bad)

theorem pure_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    pure_step_m g1 m1 fr = Tree.leaf → pure_step_m g2 m2 fr = Tree.leaf := by
  unfold pure_step_m step_hyp_m split_valid_m split3_m
  mono_step hle

theorem intensional_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    intensional_step_m g1 m1 fr = Tree.leaf → intensional_step_m g2 m2 fr = Tree.leaf := by
  unfold intensional_step_m split3_m
  mono_step hle

theorem univ_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    univ_step_m g1 m1 fr = Tree.leaf → univ_step_m g2 m2 fr = Tree.leaf := by
  unfold univ_step_m finish_k_m
  mono_step hle

theorem pi_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    pi_step_m g1 m1 fr = Tree.leaf → pi_step_m g2 m2 fr = Tree.leaf := by
  unfold pi_step_m fn_call_m intro_fn_m form_ty_m finish_k_m
  mono_step hle

theorem ind_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    ind_step_m g1 m1 fr = Tree.leaf → ind_step_m g2 m2 fr = Tree.leaf := by
  unfold ind_step_m fn_call_m ind_valid_m intro_fn_m form_ty_m finish_k_m
  mono_step hle

theorem tree_rec_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    tree_rec_step_m g1 m1 fr = Tree.leaf → tree_rec_step_m g2 m2 fr = Tree.leaf := by
  unfold tree_rec_step_m ind_valid_m finish_k_m
  mono_step hle

theorem w_rec_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    w_rec_step_m g1 m1 fr = Tree.leaf → w_rec_step_m g2 m2 fr = Tree.leaf := by
  unfold w_rec_step_m finish_k_m
  mono_step hle

theorem w_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    w_step_m g1 m1 fr = Tree.leaf → w_step_m g2 m2 fr = Tree.leaf := by
  unfold w_step_m form_ty_m finish_k_m
  mono_step hle

theorem eff_engine_mono (h1 h2 : Tree)
    (c1 c2 : Tree → (Tree → Tree) → Tree)
    (m1 m2 : Tree → (Tree → Tree) → Tree → Tree)
    (hstep : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 →
      ∀ fr, m1 g1 f1 fr = Tree.leaf → m2 g2 f2 fr = Tree.leaf) :
    ∀ branch, GoLe (eff_engine_m h1 c1 m1 branch) (eff_engine_m h2 c2 m2 branch) := by
  intro branch
  induction branch with
  | leaf | stem => intro req h; exact h
  | fork l r il ir =>
    intro req h
    rw [eff_engine_m] at h ⊢
    rcases selT_cases h with ⟨e, _⟩ | ⟨e, h⟩
    · rw [e]; rfl
    rw [selT_ne e]
    rcases selT_cases h with ⟨ep, h⟩ | ⟨ep, h⟩
    · obtain ⟨eo, hh⟩ := selT_false_inv h
      rw [ep, show ∀ a b, selT Tree.leaf a b = a from by intros; rfl, eo]
      exact hstep _ _ _ _ ir _ hh
    · rw [selT_ne ep]
      rcases selT_cases h with ⟨el, h⟩ | ⟨el, h⟩
      · rw [el]; exact il _ h
      · rw [selT_ne el]; exact ir _ h

theorem row_has_allowed {row larger cap : Tree} (sub : row_subset_m row larger = Tree.leaf)
    (hit : row_has_m row cap = Tree.leaf) : row_has_m larger cap = Tree.leaf := by
  induction row with
  | leaf => exact Tree.noConfusion hit
  | stem => exact Tree.noConfusion sub
  | fork hd tl _ ih =>
    rw [row_subset_m] at sub
    rw [row_has_m] at hit
    obtain ⟨head, rest⟩ := and_inv sub
    rcases selT_cases hit with ⟨eq, _⟩ | ⟨_, more⟩
    · rw [← tree_eq_inv _ _ eq]
      exact head
    · exact ih rest more

theorem dispatch_row_mono {row larger : Tree} (sub : row_subset_m row larger = Tree.leaf)
    (g1 g2 : Tree) (m1 m2 : Tree → Tree) (hle : GoLe m1 m2) (fr : Tree) :
    dispatch_row_m row g1 m1 fr = Tree.leaf → dispatch_row_m larger g2 m2 fr = Tree.leaf := by
  unfold dispatch_row_m
  refine branch_mono id ?_
  refine branch_mono (pure_step_mono hle _) ?_
  have allow := fun cap => row_has_allowed (cap := cap) sub
  refine branch_mono (and_mono (allow _) (pi_step_mono hle _)) ?_
  refine branch_mono (and_mono (allow _) (univ_step_mono hle _)) ?_
  refine branch_mono (and_mono (allow _) (ind_step_mono hle _)) ?_
  refine branch_mono (and_mono (allow _) (w_step_mono hle _)) ?_
  refine branch_mono (and_mono (allow _) (tree_rec_step_mono hle _)) ?_
  refine branch_mono (and_mono (allow _) (w_rec_step_mono hle _)) ?_
  refine branch_mono (and_mono (allow _) (intensional_step_mono hle _)) ?_
  exact id

end MinCore
end DispCore
