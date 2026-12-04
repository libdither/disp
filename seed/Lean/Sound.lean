/-
  Disp Verified Seed (`T_0`): the engine is sound (Lean 4)
  ========================================================
  Works on the host model of the engine (`seed_engine_m` in `SeedLift.lean`).

  `OkAt N req`: the engine answers `true` on `req` with at most `N` units of fuel.
  The main statement, by induction on `N` (`below_all`):

    run:    a successful `RRun` of a machine that stands for the concrete machine `M`
            means `M` halts with some `t`, and the engine went on to deliver `t`
            to the frame list (`Cont`).
    check:  a successful `RChk` of `v : T` means the tree `v` stands for is in `T`
            read at level `N + 1` (`BLo`, see `Sem.lean`), and the engine went on to
            deliver it.

  Every engine step spends fuel, so an environment true at level `N` is still true at
  the lower level of every sub-request: that is what lets function assumptions be used.
-/
import Tree
import SeedTree
import Lift
import SeedLift
import Spec
import Sem
import Model

namespace DispSeed
open SeedTree SeedLift

local notation "N1" => Tree.fork Tree.leaf Tree.leaf
local notation "N2" => Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)
local notation "N3" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))
local notation "N4" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))
local notation "N5" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))
local notation "N6" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))
local notation "N7" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))
local notation "N8" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))

-- ================================================================
-- Requests, fuel and the statement
-- ================================================================

abbrev RRun (env depth nx mach k : Tree) : Tree :=
  Tree.fork Tree.leaf (Tree.fork env (Tree.fork depth (Tree.fork nx (Tree.fork mach k))))

abbrev RChk (env depth nx tv v k : Tree) : Tree :=
  Tree.fork N1 (Tree.fork env (Tree.fork depth (Tree.fork nx (Tree.fork tv (Tree.fork v k)))))

abbrev RRet (env nx v k : Tree) : Tree :=
  Tree.fork N2 (Tree.fork env (Tree.fork nx (Tree.fork v k)))

/-- How many engine steps a fuel tree pays for. -/
def flen : Tree → Nat
  | Tree.leaf => 0
  | Tree.stem x => flen x + 1
  | Tree.fork _ x => flen x + 1

def OkAt (N : Nat) (req : Tree) : Prop :=
  ∃ f, flen f ≤ N ∧ seed_engine_m f req = Tree.leaf

/-- `goM` is an engine with at most `N` units of fuel. -/
def StepOk (N : Nat) (goM : Tree → Tree) : Prop :=
  ∀ req, goM req = Tree.leaf → OkAt N req

theorem okAt_inv {N : Nat} {req : Tree} (h : OkAt N req) :
    ∃ N0 go goM fl, N0 < N ∧ StepOk N0 goM ∧
      seed_step_m go goM fl (pair_fst_m req) (pair_snd_m req) = Tree.leaf := by
  obtain ⟨f, hf, he⟩ := h
  cases f with
  | leaf => exact Tree.noConfusion he
  | stem xs =>
    exact ⟨flen xs, _, seed_engine_m xs, xs, hf, fun _ hr => ⟨xs, Nat.le_refl _, hr⟩, he⟩
  | fork xl xr =>
    exact ⟨flen xr, _, seed_engine_m xr, xr, hf, fun _ hr => ⟨xr, Nat.le_refl _, hr⟩, he⟩

/-- The engine went on to deliver (a value standing for) `t` to the frame list `k`. -/
def Cont (N : Nat) (ρ : List Tree) (t k : Tree) : Prop :=
  ∃ ρ' env' v' n, Ext ρ ρ' ∧ Den ρ' v' t ∧ n < N ∧ EnvSat ρ' n env' ∧
    OkAt n (RRet env' (lenT ρ') v' k)

def RunS (N : Nat) : Prop :=
  ∀ (ρ : List Tree) (env depth nx mach k : Tree) (M : Machine), nx = lenT ρ →
    OkAt N (RRun env depth nx mach k) → EnvSat ρ N env → Sim ρ mach M →
    ∃ t, Reaches M t ∧ Cont N ρ t k

def ChkS (N : Nat) : Prop :=
  ∀ (ρ : List Tree) (env depth nx tv v k T t : Tree), nx = lenT ρ →
    OkAt N (RChk env depth nx tv v k) → EnvSat ρ N env → Den ρ tv T → Den ρ v t →
    BLo (N + 1) T t ∧ Cont N ρ t k

def Below (N : Nat) : Prop := ∀ n, n < N → RunS n ∧ ChkS n

theorem below_le {N M : Nat} (h : Below N) (hle : M ≤ N) : Below M :=
  fun n hn => h n (Nat.lt_of_lt_of_le hn hle)

theorem cont_le {N M : Nat} {ρ : List Tree} {t k : Tree} (hle : M ≤ N)
    (h : Cont M ρ t k) : Cont N ρ t k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  exact ⟨ρ', env', v', n, hx, hd, Nat.lt_of_lt_of_le hlt hle, hE, hok⟩

theorem cont_ext {N : Nat} {ρ ρ0 : List Tree} {t k : Tree} (hx0 : Ext ρ0 ρ)
    (h : Cont N ρ t k) : Cont N ρ0 t k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  exact ⟨ρ', env', v', n, ext_trans hx0 hx, hd, hlt, hE, hok⟩

-- ================================================================
-- One lemma per frame: what a successful delivery to it means
-- ================================================================

theorem ret_inv {n : Nat} {env nx v fr k : Tree}
    (h : OkAt n (RRet env nx v (Tree.fork fr k))) :
    ∃ m go goM, m < n ∧ StepOk m goM ∧
      ret_frame_m go goM env nx v (pair_fst_m fr) (pair_snd_m fr) k = Tree.leaf := by
  obtain ⟨m, go, goM, fl, hlt, hgo, hs⟩ := okAt_inv h
  exact ⟨m, go, goM, hlt, hgo, hs⟩

/-- `KRet(w)`: the delivered value is dropped and `w` is delivered. -/
theorem cont_KRet {N : Nat} {ρ : List Tree} {t k w tw : Tree}
    (h : Cont N ρ t (Tree.fork (Tree.fork Tree.leaf w) k)) (hw : Den ρ w tw) :
    Cont N ρ tw k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RRet env' (lenT ρ') w k) = Tree.leaf := hs
  exact ⟨ρ', env', w, m, hx, den_ext hx hw, Nat.lt_trans hlt1 hlt,
    envSat_le (Nat.le_of_lt hlt1) hE, hgo _ h1⟩

/-- `KRun(depth, mach)`: the delivered value is dropped and `mach` is run. -/
theorem cont_KRun {N : Nat} {ρ : List Tree} {t k depth mach : Tree} {M : Machine}
    (IH : Below N)
    (h : Cont N ρ t (Tree.fork (Tree.fork N1 (Tree.fork depth mach)) k))
    (hm : Sim ρ mach M) : ∃ t', Reaches M t' ∧ Cont N ρ t' k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RRun env' depth (lenT ρ') mach k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  obtain ⟨t', hr, hc⟩ := (IH m hm_lt).1 ρ' env' depth _ mach k M rfl (hgo _ h1)
    (envSat_le (Nat.le_of_lt hlt1) hE) (sim_ext hx hm)
  exact ⟨t', hr, cont_ext hx (cont_le (Nat.le_of_lt hm_lt) hc)⟩

/-- `KChk(depth, w)`: the delivered value is a type, and `w` is checked against it. -/
theorem cont_KChk {N : Nat} {ρ : List Tree} {T k depth w tw : Tree}
    (IH : Below N)
    (h : Cont N ρ T (Tree.fork (Tree.fork N2 (Tree.fork depth w)) k))
    (hw : Den ρ w tw) : BLo N T tw ∧ Cont N ρ tw k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RChk env' depth (lenT ρ') v' w k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  obtain ⟨hlo, hc⟩ := (IH m hm_lt).2 ρ' env' depth _ v' w k T tw rfl (hgo _ h1)
    (envSat_le (Nat.le_of_lt hlt1) hE) hd (den_ext hx hw)
  exact ⟨BLo_le (Nat.succ_le_of_lt hm_lt) _ _ hlo, cont_ext hx (cont_le (Nat.le_of_lt hm_lt) hc)⟩

/-- `KPi(depth, fam, x)`: the delivered value is `f(x)`, checked against `fam(x)`. -/
theorem cont_KPi {N : Nat} {ρ : List Tree} {y k depth fam x TF a : Tree}
    (IH : Below N)
    (h : Cont N ρ y (Tree.fork (Tree.fork N3 (Tree.fork depth (Tree.fork fam x))) k))
    (hf : Den ρ fam TF) (hxa : Den ρ x a) :
    ∃ B, EvalsTo TF a B ∧ BLo N B y ∧ Cont N ρ y k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RRun env' depth (lenT ρ')
      (Tree.fork N1 (Tree.fork fam (Tree.fork x Tree.leaf)))
      (Tree.fork (Tree.fork N2 (Tree.fork depth v')) k)) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  obtain ⟨B, hB, hc⟩ := (IH m hm_lt).1 ρ' env' depth _ _ _ (Machine.run TF a []) rfl (hgo _ h1)
    (envSat_le (Nat.le_of_lt hlt1) hE)
    (sim_den (DenMach.run (den_ext hx hf) (den_ext hx hxa) DenStack.nil))
  obtain ⟨hlo, hc2⟩ := cont_KChk (below_le IH (Nat.le_of_lt hm_lt)) hc hd
  exact ⟨B, hB, BLo_le (Nat.le_of_lt hm_lt) _ _ hlo,
    cont_ext hx (cont_le (Nat.le_of_lt hm_lt) hc2)⟩

/-- `KRes(depth, st)`: the delivered value is a result type `B`; the stack `st` is resumed
    with a fresh symbol, which may stand for any `y` assumed at `B`. -/
theorem cont_KRes {N : Nat} {ρ : List Tree} {B k depth st y : Tree} {fs : List Frame}
    (IH : Below N)
    (h : Cont N ρ B (Tree.fork (Tree.fork N4 (Tree.fork depth st)) k))
    (hst : DenStack ρ st fs) (hy : BUp N B y) :
    ∃ t, Reaches (mDeliver y fs) t ∧ Cont N ρ t k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RRun (seed_assume_m env' v' (lenT ρ')) depth (Tree.fork Tree.leaf (lenT ρ'))
      (v_deliver_m st (Tree.fork N2 (lenT ρ'))) k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  have hx' : Ext ρ' (ρ' ++ [y]) := ext_app _ _
  have hsy : symAt (ρ' ++ [y]) (lenT ρ') = some y := symAt_len ρ' y []
  have hE' : EnvSat (ρ' ++ [y]) m (seed_assume_m env' v' (lenT ρ')) :=
    assume_sound (envSat_ext hx' (envSat_le (Nat.le_of_lt hlt1) hE)) hsy (den_ext hx' hd)
      (BUp_le (Nat.succ_le_of_lt hm_lt) _ _ hy)
  obtain ⟨t, hr, hc⟩ := (IH m hm_lt).1 (ρ' ++ [y]) _ depth _ _ k (mDeliver y fs)
    (lenT_snoc ρ' y).symm (hgo _ h1) hE'
    (sim_deliver (denStack_ext (ext_trans hx hx') hst) (Den.sym hsy))
  exact ⟨t, hr, cont_ext (ext_trans hx hx') (cont_le (Nat.le_of_lt hm_lt) hc)⟩

/-- `KSplit(u, u1, u2, out)`: the delivered value types `u2`; `u = fork(u1, u2)` is recorded
    and `out` is delivered. -/
theorem cont_KSplit {N : Nat} {ρ : List Tree} {B k u u1 u2 out a1 a2 to : Tree}
    (h : Cont N ρ B
      (Tree.fork (Tree.fork N5 (Tree.fork u (Tree.fork u1 (Tree.fork u2 out)))) k))
    (hu : symAt ρ u = some (Tree.fork a1 a2)) (h1 : symAt ρ u1 = some a1)
    (h2 : symAt ρ u2 = some a2) (hB : BUp N B a2) (ho : Den ρ out to) :
    Cont N ρ to k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have hg : goM (RRet
      (Tree.fork (Tree.fork N1 (Tree.fork u (v_fork_m (Tree.fork N2 u1) (Tree.fork N2 u2))))
        (seed_assume_m env' v' u2)) (lenT ρ') out k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  have hE' := assume_sound (envSat_le (Nat.le_of_lt hlt1) hE) (symAt_ext hx h2) hd
    (BUp_le (Nat.succ_le_of_lt hm_lt) _ _ hB)
  exact ⟨ρ', _, out, m, hx, den_ext hx ho, hm_lt,
    EnvSat.cons (LayerSat.subst (symAt_ext hx hu)
      (den_v_fork (Den.sym (symAt_ext hx h1)) (Den.sym (symAt_ext hx h2)))) hE',
    hgo _ hg⟩

-- ================================================================
-- Sub-requests of one engine step
-- ================================================================

theorem go_ret {N0 : Nat} {goM : Tree → Tree} {ρ : List Tree} {env nx v k t : Tree}
    (hgo : StepOk N0 goM) (hn : nx = lenT ρ)
    (h : goM (RRet env nx v k) = Tree.leaf) (hE : EnvSat ρ N0 env) (hv : Den ρ v t) :
    Cont (N0 + 1) ρ t k := by
  subst hn
  exact ⟨ρ, env, v, N0, ext_refl ρ, hv, Nat.lt_succ_self N0, hE, hgo _ h⟩

theorem go_chk {N0 : Nat} {goM : Tree → Tree} {ρ : List Tree} {env depth nx tv v k T t : Tree}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM) (hn : nx = lenT ρ)
    (h : goM (RChk env depth nx tv v k) = Tree.leaf) (hE : EnvSat ρ N0 env)
    (hT : Den ρ tv T) (hv : Den ρ v t) : BLo (N0 + 1) T t ∧ Cont N0 ρ t k :=
  (IH N0 (Nat.lt_succ_self N0)).2 ρ env depth nx tv v k T t hn (hgo _ h) hE hT hv

theorem go_run {N0 : Nat} {goM : Tree → Tree} {ρ : List Tree} {env depth nx mach k : Tree}
    {M : Machine}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM) (hn : nx = lenT ρ)
    (h : goM (RRun env depth nx mach k) = Tree.leaf) (hE : EnvSat ρ N0 env)
    (hm : Sim ρ mach M) : ∃ t, Reaches M t ∧ Cont N0 ρ t k :=
  (IH N0 (Nat.lt_succ_self N0)).1 ρ env depth nx mach k M hn (hgo _ h) hE hm

/-- A run step that hands over to a sub-request, possibly with new symbols. -/
theorem run_via {N0 : Nat} {goM : Tree → Tree} {ρ ρ' : List Tree} {env depth nx mach k : Tree}
    {M M' : Machine}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM) (hx : Ext ρ ρ') (hn : nx = lenT ρ')
    (h : goM (RRun env depth nx mach k) = Tree.leaf) (hE : EnvSat ρ' N0 env)
    (hm : Sim ρ' mach M') (hred : ∀ r, Reaches M' r → Reaches M r) :
    ∃ t, Reaches M t ∧ Cont (N0 + 1) ρ t k := by
  obtain ⟨t, hr, hc⟩ := go_run IH hgo hn h hE hm
  exact ⟨t, hred t hr, cont_ext hx (cont_le (Nat.le_succ N0) hc)⟩

/-- Splitting a `Sigma`-typed symbol into two fresh ones. -/
theorem split_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth u out k tx to : Tree}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hu : symAt ρ u = some tx) (ho : Den ρ out to)
    (h : split_sigma_m go goM env depth (lenT ρ) u (env_lookup_tagged_m env N6 u) out k
      = Tree.leaf) :
    ∃ v1 v2, tx = Tree.fork v1 v2 ∧ Cont N0 (ρ ++ [v1, v2]) to k := by
  unfold split_sigma_m at h
  obtain ⟨hs, hrun⟩ := and_inv h
  obtain ⟨p, hp⟩ := is_stem_inv hs
  rw [hp] at hrun
  obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hp
  obtain ⟨u0, A, F, t0, TA, TF, rfl, hu0, hA, hF, v1, v2, rfl, hv1, hv2⟩ := layer_inv6 hl e1
  have e2' : u0 = u := e2
  subst e2'
  have e3' : Tree.fork A F = p := e3
  subst e3'
  have e4 : Tree.fork v1 v2 = tx := Option.some.inj (hu0.symm.trans hu)
  subst e4
  have hx' : Ext ρ (ρ ++ [v1, v2]) := ext_app _ _
  have hs1 : symAt (ρ ++ [v1, v2]) (lenT ρ) = some v1 := symAt_len ρ v1 [v2]
  have hs2 : symAt (ρ ++ [v1, v2]) (Tree.fork Tree.leaf (lenT ρ)) = some v2 :=
    symAt_len1 ρ v1 v2 []
  have hE0 : EnvSat (ρ ++ [v1, v2]) N0 env := envSat_ext hx' (envSat_le (Nat.le_succ N0) hE)
  have hE' := assume_sound hE0 hs1 (den_ext hx' hA) hv1
  have hrun' : goM (RRun (seed_assume_m env A (lenT ρ)) depth
      (Tree.fork Tree.leaf (Tree.fork Tree.leaf (lenT ρ)))
      (Tree.fork N1 (Tree.fork F (Tree.fork (Tree.fork N2 (lenT ρ)) Tree.leaf)))
      (Tree.fork (Tree.fork N5 (Tree.fork u0 (Tree.fork (lenT ρ)
        (Tree.fork (Tree.fork Tree.leaf (lenT ρ)) out)))) k)) = Tree.leaf := hrun
  obtain ⟨B, hB, hc⟩ := go_run IH hgo (lenT_snoc2 ρ v1 v2).symm hrun' hE'
    (sim_den (DenMach.run (den_ext hx' hF) (Den.sym hs1) DenStack.nil))
  exact ⟨v1, v2, rfl, cont_KSplit hc (symAt_ext hx' hu) hs1 hs2
    (BUp_le (Nat.le_succ N0) _ _ (hv2 B hB)) (den_ext hx' ho)⟩

-- ================================================================
-- Check steps
-- ================================================================

theorem chk_bool_sound {ρ : List Tree} {n : Nat} {env v t : Tree}
    (hE : EnvSat ρ n env) (hv : Den ρ v t) (h : chk_bool_m env v = Tree.leaf) :
    t = Tree.leaf ∨ t = Tree.stem Tree.leaf := by
  unfold chk_bool_m at h
  rcases or_inv h with c1 | h
  · exact Or.inl (v_is_leaf_sound c1 hv)
  rcases or_inv h with c2 | c3
  · obtain ⟨c21, c22⟩ := and_inv c2
    obtain ⟨c, rfl, hc⟩ := v_is_stem_sound c21 hv
    have e := v_is_leaf_sound c22 hc
    subst e
    exact Or.inr rfl
  · obtain ⟨c31, c32⟩ := and_inv c3
    obtain ⟨u, rfl⟩ := v_is_sym_inv c31
    obtain ⟨l, hl, e1, e2⟩ := has_tag_sat hE c32
    obtain ⟨u0, t0, rfl, hu0, hb⟩ := layer_inv3 hl e1
    have e2' : u0 = u := e2
    subst e2'
    have e3 : t0 = t := Option.some.inj (hu0.symm.trans (den_sym_inv hv))
    subst e3
    exact hb

theorem chk_nat_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth tv v k T t : Tree}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hT : Den ρ tv T) (hk : tyKind T = TyK.nat)
    (hv : Den ρ v t)
    (h : chk_nat_m go goM env depth (lenT ρ) tv v k = Tree.leaf) :
    (∃ m, t = natToTree m) ∧ Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold chk_nat_m at h
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · exact ⟨⟨0, v_is_leaf_sound c hv⟩, go_ret hgo rfl h hE0 hv⟩
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨c1, c2⟩ := and_inv c
    obtain ⟨u, rfl⟩ := v_is_sym_inv c1
    obtain ⟨l, hl, e1, e2⟩ := has_tag_sat hE c2
    obtain ⟨u0, m, rfl, hu0⟩ := layer_inv4 hl e1
    have e2' : u0 = u := e2
    subst e2'
    exact ⟨⟨m, Option.some.inj ((den_sym_inv hv).symm.trans hu0)⟩, go_ret hgo rfl h hE0 hv⟩
  obtain ⟨c, h⟩ := and_inv h
  obtain ⟨c1, c2⟩ := and_inv c
  obtain ⟨t1, t2, rfl, hl, hr⟩ := v_is_fork_sound c1 hv
  have e := v_is_leaf_sound c2 hl
  subst e
  obtain ⟨hlo, hc⟩ := go_chk IH hgo rfl h hE0 hT hr
  rw [BLo_succ, hk] at hlo
  obtain ⟨m, e⟩ : ∃ m, t2 = natToTree m := hlo
  subst e
  exact ⟨⟨m + 1, rfl⟩, cont_le (Nat.le_succ N0) (cont_KRet hc hv)⟩

theorem chk_sigma_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth tv A F v k T TA TF t : Tree}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hT : Den ρ tv T) (hk : tyKind T = TyK.sigma TA TF)
    (hA : Den ρ A TA) (hF : Den ρ F TF) (hv : Den ρ v t)
    (h : chk_sigma_m go goM env depth (lenT ρ) tv A F v k = Tree.leaf) :
    BLo (N0 + 1 + 1) T t ∧ Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  have IH0 : Below N0 := below_le IH (Nat.le_succ N0)
  unfold chk_sigma_m at h
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨t1, t2, rfl, hl, hr⟩ := v_is_fork_sound c hv
    obtain ⟨hlo1, hc⟩ := go_chk IH hgo rfl h hE0 hA hl
    obtain ⟨B, hB, hc2⟩ := cont_KRun IH0 hc (sim_den (DenMach.run hF hl DenStack.nil))
    obtain ⟨hlo2, hc3⟩ := cont_KChk IH0 hc2 hr
    refine ⟨?_, cont_le (Nat.le_succ N0) (cont_KRet hc3 hv)⟩
    rw [BLo_succ, hk]
    exact ⟨t1, t2, rfl, hlo1, B, hB, BLo_le (Nat.le_succ N0) _ _ hlo2⟩
  obtain ⟨c, h⟩ := and_inv h
  obtain ⟨c1, _⟩ := and_inv c
  obtain ⟨u, rfl⟩ := v_is_sym_inv c1
  have hu := den_sym_inv hv
  have h' : split_sigma_m go goM env (pair_snd_m depth) (lenT ρ) u
      (env_lookup_tagged_m env N6 u) tv
      (Tree.fork (Tree.fork N2 (Tree.fork (pair_snd_m depth)
        (v_fork_m (Tree.fork N2 (lenT ρ)) (Tree.fork N2 (Tree.fork Tree.leaf (lenT ρ))))))
        k) = Tree.leaf := h
  obtain ⟨v1, v2, rfl, hc⟩ := split_core IH hgo hE hu hT h'
  have hx' : Ext ρ (ρ ++ [v1, v2]) := ext_app _ _
  have hs1 : symAt (ρ ++ [v1, v2]) (lenT ρ) = some v1 := symAt_len ρ v1 [v2]
  have hs2 : symAt (ρ ++ [v1, v2]) (Tree.fork Tree.leaf (lenT ρ)) = some v2 :=
    symAt_len1 ρ v1 v2 []
  obtain ⟨hlo, hc2⟩ := cont_KChk IH0 hc (den_v_fork (Den.sym hs1) (Den.sym hs2))
  exact ⟨BLo_le (Nat.le_trans (Nat.le_succ N0) (Nat.le_succ (N0 + 1))) _ _ hlo,
    cont_ext hx' (cont_le (Nat.le_succ N0) hc2)⟩

/-- The machine `pi_mach` builds stands for the plain call `v(x)`. -/
theorem pi_mach_sim {ρ : List Tree} {v x t a : Tree} (hv : Den ρ v t) (hx : Den ρ x a) :
    Sim ρ (pi_mach_m v x) (Machine.run t a []) := by
  unfold pi_mach_m
  refine selT_ind (P := fun m => Sim ρ m (Machine.run t a [])) (fun hfix => ?_)
    (fun _ => sim_den (DenMach.run hv hx DenStack.nil))
  unfold is_fix_val_m at hfix
  obtain ⟨c1, hfix⟩ := and_inv hfix
  obtain ⟨c2, _⟩ := and_inv hfix
  obtain ⟨tl, tr, rfl, hl, hr⟩ := v_is_fork_sound c1 hv
  have e := tree_eq_inv _ _ c2
  rw [e] at hl ⊢
  have e2 := den_conc_inv hl
  subst e2
  obtain ⟨c0, e0⟩ := fix_sig_stem
  rw [e0]
  exact sim_s_mach (Den.conc c0) hr hx DenStack.nil

theorem chk_pi_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth A F v k TA TF t : Tree}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hA : Den ρ A TA) (hF : Den ρ F TF) (hv : Den ρ v t)
    (h : chk_pi_m go goM env depth (lenT ρ) A F v k = Tree.leaf) :
    (∀ a, BUp (N0 + 1) TA a → ∃ B y, EvalsTo TF a B ∧ EvalsTo t a y ∧ BLo (N0 + 1) B y) ∧
      Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  have IH0 : Below N0 := below_le IH (Nat.le_succ N0)
  unfold chk_pi_m at h
  obtain ⟨hbody, hret⟩ := and_inv h
  refine ⟨fun a => ?_, go_ret hgo rfl hret hE0 hv⟩
  refine strictSub_ind
    (P := fun a => BUp (N0 + 1) TA a →
      ∃ B y, EvalsTo TF a B ∧ EvalsTo t a y ∧ BLo (N0 + 1) B y)
    (fun a iha hup => ?_) a
  have hx' : Ext ρ (ρ ++ [a]) := ext_app _ _
  have hs : symAt (ρ ++ [a]) (lenT ρ) = some a := symAt_len ρ a []
  have hassume := assume_sound (envSat_ext hx' hE0) hs (den_ext hx' hA) hup
  have hE' : EnvSat (ρ ++ [a]) N0 (pi_env_m env A F v (lenT ρ)) := by
    unfold pi_env_m
    refine selT_ind (P := EnvSat (ρ ++ [a]) N0) (fun _ => ?_) (fun _ => hassume)
    refine EnvSat.cons (LayerSat.recur (den_ext hx' hv) (den_ext hx' hA) (den_ext hx' hF)
      (Den.sym hs) (fun a' hsub hlo B hB => ?_)) hassume
    obtain ⟨B', y, hB', hy, hlo'⟩ :=
      iha a' hsub (BLo_BUp _ _ _ (BLo_le (Nat.le_succ N0) _ _ hlo))
    have e : B' = B := evalsTo_det hB' hB
    subst e
    exact ⟨y, hy, BUp_le (Nat.le_succ N0) _ _ (BLo_BUp _ _ _ hlo')⟩
  obtain ⟨y, hy, hc⟩ := go_run IH hgo (lenT_snoc ρ a).symm hbody hE'
    (pi_mach_sim (den_ext hx' hv) (Den.sym hs))
  obtain ⟨B, hB, hlo, _⟩ := cont_KPi IH0 hc (den_ext hx' hF) (Den.sym hs)
  exact ⟨B, y, hB, hy, BLo_le (Nat.le_succ N0) _ _ hlo⟩

theorem chk_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {fl env depth tv0 v0 k T t : Tree}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hT0 : Den ρ tv0 T) (hv0 : Den ρ v0 t)
    (h : chk_step_m go goM fl env depth (lenT ρ) tv0 v0 k = Tree.leaf) :
    BLo (N0 + 1 + 1) T t ∧ Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold chk_step_m at h
  replace h := selT_cases h
  rcases h with ⟨hp, _⟩ | ⟨_, h⟩
  · exact absurd hp (env_not_pruned hE)
  have hT := resolve_sound hE (natToTree 16) hT0
  have hv := resolve_sound hE (natToTree 16) hv0
  generalize resolve_head_m (natToTree 16) env tv0 = tv at hT h
  generalize resolve_head_m (natToTree 16) env v0 = v at hv h
  unfold chk_ty_m at h
  replace h := selT_cases h
  rcases h with ⟨_, h⟩ | ⟨hnf, h⟩
  · exact Tree.noConfusion h
  obtain ⟨tg, td, rfl, htg, htd⟩ := v_is_fork_sound (not_false_inv hnf) hT
  have hd := resolve_sound hE (natToTree 16) htd
  generalize resolve_head_m (natToTree 16) env (v_right_m tv) = dat at hd h
  generalize v_left_m tv = tag at htg h
  unfold chk_tag_m at h
  -- Any
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv htg
    subst e2
    refine ⟨?_, go_ret hgo rfl h hE0 hv⟩
    rw [BLo_succ, tyKind_0]
    exact True.intro
  -- Empty
  replace h := selT_cases h
  rcases h with ⟨_, h⟩ | ⟨_, h⟩
  · exact Tree.noConfusion h
  -- Unit
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv htg
    subst e2
    obtain ⟨c1, hr⟩ := and_inv h
    refine ⟨?_, go_ret hgo rfl hr hE0 hv⟩
    rw [BLo_succ, tyKind_2]
    exact v_is_leaf_sound c1 hv
  -- Bool
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv htg
    subst e2
    obtain ⟨c1, hr⟩ := and_inv h
    refine ⟨?_, go_ret hgo rfl hr hE0 hv⟩
    rw [BLo_succ, tyKind_3]
    exact chk_bool_sound hE hv c1
  -- Nat
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv htg
    subst e2
    obtain ⟨hn, hc⟩ := chk_nat_core IH hgo hE hT (tyKind_4 td) hv h
    refine ⟨?_, hc⟩
    rw [BLo_succ, tyKind_4]
    exact hn
  -- Tree
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv htg
    subst e2
    obtain ⟨_, hr⟩ := and_inv h
    refine ⟨?_, go_ret hgo rfl hr hE0 hv⟩
    rw [BLo_succ, tyKind_5]
    exact True.intro
  replace h := selT_cases h
  rcases h with ⟨_, h⟩ | ⟨hnf2, h⟩
  · exact Tree.noConfusion h
  obtain ⟨ta, tb, rfl, hda, hdb⟩ := v_is_fork_sound (not_false_inv hnf2) hd
  -- Eq
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv htg
    subst e2
    obtain ⟨c1, hr⟩ := and_inv h
    obtain ⟨c2, c3⟩ := and_inv c1
    refine ⟨?_, go_ret hgo rfl hr hE0 hv⟩
    rw [BLo_succ, tyKind_6]
    exact ⟨v_is_leaf_sound c2 hv, (check_eq_sound hE fl hda hdb).1 (tree_eq_inv _ _ c3)⟩
  -- Sigma
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv htg
    subst e2
    exact chk_sigma_core IH hgo hE hT (tyKind_7 ta tb) hda hdb hv h
  -- Pi
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv htg
    subst e2
    obtain ⟨hall, hc⟩ := chk_pi_core IH hgo hE hda hdb hv h
    refine ⟨?_, hc⟩
    rw [BLo_succ, tyKind_8]
    exact hall
  · exact Tree.noConfusion h

-- ================================================================
-- Run steps
-- ================================================================

/-- Call of a function known only by its type: `hp` is what that type promises. -/
theorem run_call_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth A F x st k TA TF tx tf : Tree} {fs : List Frame}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hA : Den ρ A TA) (hF : Den ρ F TF) (dx : Den ρ x tx)
    (hst : DenStack ρ st fs)
    (hp : BLo (N0 + 1) TA tx → ∀ B, EvalsTo TF tx B → ∃ y, EvalsTo tf tx y ∧ BUp (N0 + 1) B y)
    (h : run_call_m go goM env depth (lenT ρ) A F x st k = Tree.leaf) :
    ∃ t, Reaches (Machine.run tf tx fs) t ∧ Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  have IH0 : Below N0 := below_le IH (Nat.le_succ N0)
  unfold run_call_m at h
  obtain ⟨hlo, hc⟩ := go_chk IH hgo rfl h hE0 hA dx
  obtain ⟨B, hB, hc2⟩ := cont_KRun IH0 hc (sim_den (DenMach.run hF dx DenStack.nil))
  obtain ⟨y, hy, hup⟩ := hp hlo B hB
  obtain ⟨t, hr, hc3⟩ := cont_KRes IH0 hc2 hst (BUp_le (Nat.le_succ N0) _ _ hup)
  exact ⟨t, reaches_of_evalsTo _ _ _ _ _ hy hr, cont_le (Nat.le_succ N0) hc3⟩

/-- Triage on a typed symbol: every branch the engine tried covers one shape of its value. -/
theorem run_split_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth l s b u st k tl ts tb tx : Tree} {fs : List Frame}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hu : symAt ρ u = some tx)
    (dl : Den ρ l tl) (ds : Den ρ s ts) (db : Den ρ b tb) (hst : DenStack ρ st fs)
    (h : run_split_m go goM env depth (lenT ρ) l s b u st k = Tree.leaf) :
    ∃ t, Reaches (Machine.run (Tree.fork (Tree.fork tl ts) tb) tx fs) t ∧
      Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold run_split_m at h
  -- Bool
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨l0, hl0, e1, e2⟩ := has_tag_sat hE c
    obtain ⟨u0, t0, rfl, hu0, hb0⟩ := layer_inv3 hl0 e1
    have e2' : u0 = u := e2
    subst e2'
    have e3 : t0 = tx := Option.some.inj (hu0.symm.trans hu)
    subst e3
    obtain ⟨h1, h2⟩ := and_inv h
    rcases hb0 with rfl | rfl
    · exact run_via IH hgo (ext_refl ρ) rfl h1
        (EnvSat.cons (LayerSat.subst hu (Den.conc _)) hE0)
        (sim_deliver hst dl) (fun r hr => reaches_run_fork hr)
    · exact run_via IH hgo (ext_refl ρ) rfl h2
        (EnvSat.cons (LayerSat.subst hu (Den.conc _)) hE0)
        (sim_den (DenMach.run ds (Den.conc Tree.leaf) hst)) (fun r hr => reaches_run_fork hr)
  -- Nat
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨l0, hl0, e1, e2⟩ := has_tag_sat hE c
    obtain ⟨u0, m, rfl, hu0⟩ := layer_inv4 hl0 e1
    have e2' : u0 = u := e2
    subst e2'
    have e3 : natToTree m = tx := Option.some.inj (hu0.symm.trans hu)
    subst e3
    obtain ⟨h1, h2⟩ := and_inv h
    cases m with
    | zero =>
      exact run_via IH hgo (ext_refl ρ) rfl h1
        (EnvSat.cons (LayerSat.subst hu (Den.conc _)) hE0)
        (sim_deliver hst dl) (fun r hr => reaches_run_fork hr)
    | succ m =>
      have hx' : Ext ρ (ρ ++ [natToTree m]) := ext_app _ _
      have hs1 : symAt (ρ ++ [natToTree m]) (lenT ρ) = some (natToTree m) := symAt_len ρ _ []
      exact run_via IH hgo hx' (lenT_snoc ρ _).symm h2
        (EnvSat.cons (LayerSat.nat hs1)
          (EnvSat.cons (LayerSat.subst (symAt_ext hx' hu)
            (Den.forkv (Den.conc Tree.leaf) (Den.sym hs1))) (envSat_ext hx' hE0)))
        (sim_den (DenMach.run (den_ext hx' db) (Den.conc Tree.leaf)
          (DenStack.to (Den.sym hs1) (denStack_ext hx' hst))))
        (fun r hr => reaches_run_fork hr)
  -- Tree
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · unfold run_split_tree_m at h
    obtain ⟨h1, h23⟩ := and_inv h
    obtain ⟨h2, h3⟩ := and_inv h23
    cases tx with
    | leaf =>
      exact run_via IH hgo (ext_refl ρ) rfl h1
        (EnvSat.cons (LayerSat.subst hu (Den.conc _)) hE0)
        (sim_deliver hst dl) (fun r hr => reaches_run_fork hr)
    | stem c0 =>
      have hx' : Ext ρ (ρ ++ [c0]) := ext_app _ _
      have hs1 : symAt (ρ ++ [c0]) (lenT ρ) = some c0 := symAt_len ρ _ []
      exact run_via IH hgo hx' (lenT_snoc ρ _).symm h2
        (EnvSat.cons (LayerSat.tree hs1)
          (EnvSat.cons (LayerSat.subst (symAt_ext hx' hu) (den_v_stem (Den.sym hs1)))
            (envSat_ext hx' hE0)))
        (sim_den (DenMach.run (den_ext hx' ds) (Den.sym hs1) (denStack_ext hx' hst)))
        (fun r hr => reaches_run_fork hr)
    | fork a0 b0 =>
      have hx' : Ext ρ (ρ ++ [a0, b0]) := ext_app _ _
      have hs1 : symAt (ρ ++ [a0, b0]) (lenT ρ) = some a0 := symAt_len ρ a0 [b0]
      have hs2 : symAt (ρ ++ [a0, b0]) (Tree.fork Tree.leaf (lenT ρ)) = some b0 :=
        symAt_len1 ρ a0 b0 []
      exact run_via IH hgo hx' (lenT_snoc2 ρ _ _).symm h3
        (EnvSat.cons (LayerSat.tree hs2) (EnvSat.cons (LayerSat.tree hs1)
          (EnvSat.cons (LayerSat.subst (symAt_ext hx' hu)
            (den_v_fork (Den.sym hs1) (Den.sym hs2))) (envSat_ext hx' hE0))))
        (sim_den (DenMach.run (den_ext hx' db) (Den.sym hs1)
          (DenStack.to (Den.sym hs2) (denStack_ext hx' hst))))
        (fun r hr => reaches_run_fork hr)
  -- Sigma
  obtain ⟨v1, v2, rfl, hc⟩ := split_core IH hgo hE hu (Den.conc Tree.leaf) h
  have hx' : Ext ρ (ρ ++ [v1, v2]) := ext_app _ _
  have hs1 : symAt (ρ ++ [v1, v2]) (lenT ρ) = some v1 := symAt_len ρ v1 [v2]
  have hs2 : symAt (ρ ++ [v1, v2]) (Tree.fork Tree.leaf (lenT ρ)) = some v2 :=
    symAt_len1 ρ v1 v2 []
  obtain ⟨t, hr, hc2⟩ := cont_KRun (below_le IH (Nat.le_succ N0)) hc
    (sim_den (DenMach.run (den_ext hx' db) (Den.sym hs1)
      (DenStack.to (Den.sym hs2) (denStack_ext hx' hst))))
  exact ⟨t, reaches_run_fork hr, cont_ext hx' (cont_le (Nat.le_succ N0) hc2)⟩

theorem run_tri_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth f l s b x st k tl ts tb tx : Tree} {fs : List Frame}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (df : Den ρ f (Tree.fork (Tree.fork tl ts) tb))
    (dl : Den ρ l tl) (ds : Den ρ s ts) (db : Den ρ b tb) (dx : Den ρ x tx)
    (hst : DenStack ρ st fs)
    (h : run_tri_m go goM env depth (lenT ρ) f l s b x st k = Tree.leaf) :
    ∃ t, Reaches (Machine.run (Tree.fork (Tree.fork tl ts) tb) tx fs) t ∧
      Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold run_tri_m at h
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv df
    cases e2
    exact run_via IH hgo (ext_refl ρ) rfl h hE0 (sim_deliver hst dx)
      (fun r hr => reaches_of_evalsTo _ _ _ _ _ (evals_I tx) hr)
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := v_is_leaf_sound c dx
    subst e
    exact run_via IH hgo (ext_refl ρ) rfl h hE0 (sim_deliver hst dl)
      (fun r hr => reaches_run_fork hr)
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨c0, rfl, dc⟩ := v_is_stem_sound c dx
    exact run_via IH hgo (ext_refl ρ) rfl h hE0 (sim_den (DenMach.run ds dc hst))
      (fun r hr => reaches_run_fork hr)
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨a0, b0, rfl, da, dbb⟩ := v_is_fork_sound c dx
    exact run_via IH hgo (ext_refl ρ) rfl h hE0
      (sim_den (DenMach.run db da (DenStack.to dbb hst)))
      (fun r hr => reaches_run_fork hr)
  obtain ⟨c, h⟩ := and_inv h
  obtain ⟨c1, _⟩ := and_inv c
  obtain ⟨u, rfl⟩ := v_is_sym_inv c1
  have h' : run_split_m go goM env (pair_snd_m depth) (lenT ρ) l s b u st k = Tree.leaf := h
  exact run_split_core IH hgo hE (den_sym_inv dx) dl ds db hst h'

theorem run_fork_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth f a b x st k ta tb tx : Tree} {fs : List Frame}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (df : Den ρ f (Tree.fork ta tb))
    (da : Den ρ a ta) (db : Den ρ b tb) (dx : Den ρ x tx) (hst : DenStack ρ st fs)
    (h : run_fork_m go goM env depth (lenT ρ) f a b x st k = Tree.leaf) :
    ∃ t, Reaches (Machine.run (Tree.fork ta tb) tx fs) t ∧ Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold run_fork_m at h
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := v_is_leaf_sound c da
    subst e
    exact run_via IH hgo (ext_refl ρ) rfl h hE0 (sim_deliver hst db)
      (fun r hr => reaches_run_fork hr)
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨c0, rfl, dc⟩ := v_is_stem_sound c da
    exact run_via IH hgo (ext_refl ρ) rfl h hE0 (sim_s_mach dc db dx hst) (fun r hr => hr)
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨tl, ts, rfl, dl, ds⟩ := v_is_fork_sound c da
    exact run_tri_core IH hgo hE df dl ds db dx hst h
  · exact Tree.noConfusion h

theorem run_app_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {fl env depth f x st k tf tx : Tree} {fs : List Frame}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (df : Den ρ f tf) (dx : Den ρ x tx)
    (hst : DenStack ρ st fs)
    (h : run_app_m go goM fl env depth (lenT ρ) f x st k = Tree.leaf) :
    ∃ t, Reaches (Machine.run tf tx fs) t ∧ Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold run_app_m at h
  -- `tree_eq` applied to its first argument: kept as an opaque call
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ c
    subst e
    have e2 := den_conc_inv df
    subst e2
    exact run_via IH hgo (ext_refl ρ) rfl h hE0
      (sim_deliver hst (Den.call (Den.conc _) dx (tree_eq_l1 tx)))
      (fun r hr => reaches_of_evalsTo _ _ _ _ _ (tree_eq_l1 tx) hr)
  -- `tree_eq(a)` applied to its second argument: answered by `check_eq_go`
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨c1, c2⟩ := and_inv c
    obtain ⟨p, rfl⟩ := v_is_call_inv c1
    obtain ⟨f0, a, tf0, ta, rfl, df0, da, hev⟩ := den_call_inv df
    have e : f0 = Tree.stem t_tree_eq := tree_eq_inv _ _ c2
    subst e
    have e2 := den_conc_inv df0
    subst e2
    have e3 : tf = tree_eq_c1 ta := evalsTo_det hev (tree_eq_l1 ta)
    subst e3
    have hq := check_eq_sound hE fl da dx
    have h' : run_teq_m go goM env depth (lenT ρ) (check_eq_go_m fl env a x) st k
        = Tree.leaf := h
    unfold run_teq_m at h'
    replace h' := selT_cases h'
    rcases h' with ⟨c3, h'⟩ | ⟨_, h'⟩
    · have e4 := hq.1 (tree_eq_inv _ _ c3)
      subst e4
      have hev2 : EvalsTo (tree_eq_c1 ta) ta Tree.leaf := by
        have h2 := tree_eq_l2 ta ta
        rw [tree_eq_refl] at h2
        exact h2
      exact run_via IH hgo (ext_refl ρ) rfl h' hE0 (sim_deliver hst (Den.conc Tree.leaf))
        (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev2 hr)
    replace h' := selT_cases h'
    rcases h' with ⟨c3, h'⟩ | ⟨_, h'⟩
    · have hne := hq.2 (tree_eq_inv _ _ c3)
      have hev2 : EvalsTo (tree_eq_c1 ta) tx (Tree.stem Tree.leaf) := by
        have h2 := tree_eq_l2 ta tx
        rw [tree_eq_ne hne] at h2
        exact h2
      exact run_via IH hgo (ext_refl ρ) rfl h' hE0
        (sim_deliver hst (Den.conc (Tree.stem Tree.leaf)))
        (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev2 hr)
    · exact Tree.noConfusion h'
  -- armed recursive call (`LRec`)
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨info, hinfo⟩ := is_stem_inv c
    rw [hinfo] at h
    obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hinfo
    obtain ⟨f0, A, F, orig, tf0, TA, TF, to, rfl, df0, hA, hF, ho, hp⟩ := layer_inv8 hl e1
    have e2' : f0 = f := e2
    subst e2'
    have e3' : Tree.fork (Tree.fork A F) orig = info := e3
    subst e3'
    have e4 := den_det df0 df
    subst e4
    have h' : run_rec_m go goM fl env depth (lenT ρ) (Tree.fork (Tree.fork A F) orig) x st k
        = Tree.leaf := h
    unfold run_rec_m at h'
    obtain ⟨hs, hcall⟩ := and_inv h'
    have hsub : StrictSub tx to :=
      strict_subterm_sound (deep_sound hE _ dx) (deep_sound hE _ ho) hs
    exact run_call_core IH hgo hE hA hF dx hst (fun ha => hp tx hsub ha) hcall
  -- `seed_as(T, fn)` cut
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · unfold is_cut_m at c
    obtain ⟨c1, c⟩ := and_inv c
    obtain ⟨c2, c⟩ := and_inv c
    obtain ⟨c3, c4⟩ := and_inv c
    obtain ⟨tl, tr, rfl, dl, dr⟩ := v_is_fork_sound c1 df
    obtain ⟨tc, rfl, dch⟩ := v_is_stem_sound c2 dl
    rw [tree_eq_inv _ _ c3] at dch
    have e2 := den_conc_inv dch
    subst e2
    obtain ⟨tp, rfl, dp⟩ := v_k_shaped_sound c4 dr
    generalize v_right_m (v_right_m f) = p at dp h
    unfold run_cut_m at h
    replace h := selT_cases h
    rcases h with ⟨c5, h⟩ | ⟨_, h⟩
    · obtain ⟨cp, rfl⟩ := is_stem_inv c5
      have e3 := den_conc_inv dp
      subst e3
      have h' : run_cut_conc_m go goM env depth (lenT ρ) (pair_fst_m tp) (pair_snd_m tp) x st k
          = Tree.leaf := h
      unfold run_cut_conc_m at h'
      obtain ⟨h1, h2⟩ := and_inv h'
      have hchk := go_chk IH hgo (ρ := []) rfl h1 EnvSat.nil (Den.conc _) (Den.conc _)
      have hup := BLo_BUp _ _ _ hchk.1
      have hx' : Ext ρ (ρ ++ [pair_snd_m tp]) := ext_app _ _
      have hs1 : symAt (ρ ++ [pair_snd_m tp]) (lenT ρ) = some (pair_snd_m tp) :=
        symAt_len ρ _ []
      have hE' := assume_sound (envSat_ext hx' hE0) hs1 (Den.conc (pair_fst_m tp)) hup
      exact run_via IH hgo hx' (lenT_snoc ρ _).symm h2 hE'
        (sim_den (DenMach.run (Den.sym hs1) (den_ext hx' dx) (denStack_ext hx' hst)))
        (fun r hr => cut_reaches hr)
    replace h := selT_cases h
    rcases h with ⟨c5, h⟩ | ⟨_, h⟩
    · obtain ⟨pa, pb, rfl, _, dpb⟩ := v_is_fork_sound c5 dp
      exact run_via IH hgo (ext_refl ρ) rfl h hE0 (sim_den (DenMach.run dpb dx hst))
        (fun r hr => cut_reaches (p := Tree.fork pa pb) hr)
    · exact Tree.noConfusion h
  -- symbol with a `Pi` type
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨u, rfl⟩ := v_is_sym_inv c
    have h' : run_sym_m go goM env depth (lenT ρ) (env_lookup_tagged_m env N7 u) x st k
        = Tree.leaf := h
    unfold run_sym_m at h'
    obtain ⟨hs, hcall⟩ := and_inv h'
    obtain ⟨p, hp⟩ := is_stem_inv hs
    rw [hp] at hcall
    obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hp
    obtain ⟨u0, A, F, t0, TA, TF, rfl, hu0, hA, hF, hpi⟩ := layer_inv7 hl e1
    have e2' : u0 = u := e2
    subst e2'
    have e3' : Tree.fork A F = p := e3
    subst e3'
    have e4 : t0 = tf := Option.some.inj (hu0.symm.trans (den_sym_inv df))
    subst e4
    exact run_call_core IH hgo hE hA hF dx hst (fun ha => hpi tx ha) hcall
  -- leaf, stem, fork
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · have e := v_is_leaf_sound c df
    subst e
    exact run_via IH hgo (ext_refl ρ) rfl h hE0 (sim_deliver hst (den_v_stem dx))
      (fun r hr => reaches_run_leaf hr)
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨c0, rfl, dc⟩ := v_is_stem_sound c df
    exact run_via IH hgo (ext_refl ρ) rfl h hE0 (sim_deliver hst (den_v_fork dc dx))
      (fun r hr => reaches_run_stem hr)
  replace h := selT_cases h
  rcases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨ta, tb, rfl, da, db⟩ := v_is_fork_sound c df
    exact run_fork_core IH hgo hE df da db dx hst h
  · exact Tree.noConfusion h

theorem run_core {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {fl env depth mach k : Tree} {M : Machine}
    (IH : Below (N0 + 1)) (hgo : StepOk N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hm : DenMach ρ mach M)
    (h : run_step_m go goM fl env depth (lenT ρ) mach k = Tree.leaf) :
    ∃ t, Reaches M t ∧ Cont (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold run_step_m at h
  replace h := selT_cases h
  rcases h with ⟨hp, _⟩ | ⟨_, h⟩
  · exact absurd hp (env_not_pruned hE)
  cases hm with
  | done hv =>
    have h1 : goM (RRet env (lenT ρ) _ k) = Tree.leaf := h
    exact ⟨_, reaches_done _, go_ret hgo rfl h1 hE0 hv⟩
  | @run f x st tf tx fs df dx hst =>
    have h1 : run_app_m go goM fl env depth (lenT ρ) (resolve_head_m (natToTree 16) env f)
        (resolve_head_m (natToTree 16) env x) st k = Tree.leaf := h
    exact run_app_core IH hgo hE (resolve_sound hE _ df) (resolve_sound hE _ dx) hst h1

-- ================================================================
-- The induction on fuel
-- ================================================================

theorem sound_step {N : Nat} (IH : Below N) : RunS N ∧ ChkS N := by
  constructor
  · intro ρ env depth nx mach k M hn hok hE hm
    subst hn
    obtain ⟨N0, go, goM, fl, hlt, hgo, hs⟩ := okAt_inv hok
    have hs' : run_step_m go goM fl env depth (lenT ρ) mach k = Tree.leaf := hs
    obtain ⟨M', hd, hred⟩ := hm
    obtain ⟨t, hr, hc⟩ := run_core (below_le IH (Nat.succ_le_of_lt hlt)) hgo
      (envSat_le (Nat.succ_le_of_lt hlt) hE) hd hs'
    exact ⟨t, hred t hr, cont_le (Nat.succ_le_of_lt hlt) hc⟩
  · intro ρ env depth nx tv v k T t hn hok hE hT hv
    subst hn
    obtain ⟨N0, go, goM, fl, hlt, hgo, hs⟩ := okAt_inv hok
    have hs' : chk_step_m go goM fl env depth (lenT ρ) tv v k = Tree.leaf := hs
    obtain ⟨hlo, hc⟩ := chk_core (below_le IH (Nat.succ_le_of_lt hlt)) hgo
      (envSat_le (Nat.succ_le_of_lt hlt) hE) hT hv hs'
    exact ⟨BLo_le (Nat.succ_le_succ (Nat.succ_le_of_lt hlt)) _ _ hlo,
      cont_le (Nat.succ_le_of_lt hlt) hc⟩

theorem below_all : ∀ N, Below N := by
  intro N
  induction N with
  | zero =>
    intro n hn
    exact absurd hn (Nat.not_lt_zero n)
  | succ N ih =>
    intro n hn
    rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ hn) with h | h
    · exact ih n h
    · subst h
      exact sound_step ih

/-- A successful engine check of `v : T` in the empty context puts `v` in `T` at some level. -/
theorem engine_check_sound {fuel depth T v : Tree}
    (h : seed_engine_m fuel (RChk Tree.leaf depth Tree.leaf (Tree.stem T) (Tree.stem v) Tree.leaf)
      = Tree.leaf) : BLo (flen fuel + 1) T v :=
  ((sound_step (below_all (flen fuel))).2 [] Tree.leaf depth Tree.leaf (Tree.stem T)
    (Tree.stem v) Tree.leaf T v rfl ⟨fuel, Nat.le_refl _, h⟩ EnvSat.nil (Den.conc T)
    (Den.conc v)).1

end DispSeed
