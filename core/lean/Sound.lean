/-
  Disp Blessed Core (`B`): the engine is sound (Lean 4)
  =====================================================
  Simultaneous fuel induction proving:
    - `RunS N`: symbolic machine execution is sound
    - `ChkS N`: type checking (`v : tv`) proves `BLo (N + 1) T t`
    - `InvS N`: predicate inversion (`mach == true`) is sound
-/
import Tree
import KernelTree
import Lift
import KernelLift
import Spec
import Sem
import Model

namespace DispCore
open KernelTree KernelLift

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

-- ================================================================
-- Requests, fuel and the 3-way induction statement
-- ================================================================

abbrev RRun (env depth nx mach k : Tree) : Tree :=
  Tree.fork Tree.leaf (Tree.fork env (Tree.fork depth (Tree.fork nx (Tree.fork mach k))))

abbrev RChk (env depth nx tv v k : Tree) : Tree :=
  Tree.fork N1 (Tree.fork env (Tree.fork depth (Tree.fork nx (Tree.fork tv (Tree.fork v k)))))

abbrev RRet (env nx v k : Tree) : Tree :=
  Tree.fork N2 (Tree.fork env (Tree.fork nx (Tree.fork v k)))

abbrev RInv (env depth nx mach k : Tree) : Tree :=
  Tree.fork N3 (Tree.fork env (Tree.fork depth (Tree.fork nx (Tree.fork mach k))))

def flen : Tree → Nat
  | Tree.leaf => 0
  | Tree.stem x => flen x + 1
  | Tree.fork _ x => flen x + 1

def OkAt (row : Tree) (N : Nat) (req : Tree) : Prop :=
  ∃ f, flen f ≤ N ∧ b_engine_m row f req = Tree.leaf

def StepOk (row : Tree) (N : Nat) (goM : Tree → Tree) : Prop :=
  ∀ req, goM req = Tree.leaf → OkAt row N req

theorem okAt_inv {row : Tree} {N : Nat} {req : Tree} (h : OkAt row N req) :
    ∃ N0 go goM fl, N0 < N ∧ StepOk row N0 goM ∧
      b_step_m go goM row fl (pair_fst_m req) (pair_snd_m req) = Tree.leaf := by
  obtain ⟨f, hf, he⟩ := h
  cases f with
  | leaf => exact Tree.noConfusion he
  | stem xs => exact ⟨flen xs, _, b_engine_m row xs, xs, hf, fun _ hr => ⟨xs, Nat.le_refl _, hr⟩, he⟩
  | fork xl xr => exact ⟨flen xr, _, b_engine_m row xr, xr, hf, fun _ hr => ⟨xr, Nat.le_refl _, hr⟩, he⟩

def Cont (row : Tree) (N : Nat) (ρ : List Tree) (t k : Tree) : Prop :=
  ∃ ρ' env' v' n, Ext ρ ρ' ∧ Den ρ' v' t ∧ n < N ∧ EnvSat ρ' n env' ∧
    OkAt row n (RRet env' (lenT ρ') v' k)

def RunS (row : Tree) (N : Nat) : Prop :=
  ∀ (ρ : List Tree) (env depth nx mach k : Tree) (M : Machine), nx = lenT ρ →
    OkAt row N (RRun env depth nx mach k) → EnvSat ρ N env → Sim ρ mach M →
    ∃ t, Reaches M t ∧ Cont row N ρ t k

def ChkS (row : Tree) (N : Nat) : Prop :=
  ∀ (ρ : List Tree) (env depth nx tv v k T t : Tree), nx = lenT ρ →
    OkAt row N (RChk env depth nx tv v k) → EnvSat ρ N env → Den ρ tv T → Den ρ v t →
    BLo (N + 1) T t ∧ Cont row N ρ t k

def InvS (row : Tree) (N : Nat) : Prop :=
  ∀ (ρ : List Tree) (env depth nx mach k : Tree), nx = lenT ρ →
    OkAt row N (RInv env depth nx mach k) → EnvSat ρ N env → InvSim ρ mach →
    Cont row N ρ Tree.leaf k

def Below (row : Tree) (N : Nat) : Prop := ∀ n, n < N → RunS row n ∧ ChkS row n ∧ InvS row n

theorem below_le {row : Tree} {N M : Nat} (h : Below row N) (hle : M ≤ N) : Below row M :=
  fun n hn => h n (Nat.lt_of_lt_of_le hn hle)

theorem cont_le {row : Tree} {N M : Nat} {ρ : List Tree} {t k : Tree} (hle : M ≤ N)
    (h : Cont row M ρ t k) : Cont row N ρ t k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  exact ⟨ρ', env', v', n, hx, hd, Nat.lt_of_lt_of_le hlt hle, hE, hok⟩

theorem cont_ext {row : Tree} {N : Nat} {ρ ρ0 : List Tree} {t k : Tree} (hx0 : Ext ρ0 ρ)
    (h : Cont row N ρ t k) : Cont row N ρ0 t k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  exact ⟨ρ', env', v', n, ext_trans hx0 hx, hd, hlt, hE, hok⟩

-- ================================================================
-- Continuation frame lemmas (tags 0..9)
-- ================================================================

theorem ret_inv {row : Tree} {n : Nat} {env nx v fr k : Tree}
    (h : OkAt row n (RRet env nx v (Tree.fork fr k))) :
    ∃ m go goM, m < n ∧ StepOk row m goM ∧
      ret_frame_m go goM env nx v (pair_fst_m fr) (pair_snd_m fr) k = Tree.leaf := by
  obtain ⟨m, go, goM, fl, hlt, hgo, hs⟩ := okAt_inv h
  exact ⟨m, go, goM, hlt, hgo, hs⟩

theorem cont_KRet {row : Tree} {N : Nat} {ρ : List Tree} {t k w tw : Tree}
    (h : Cont row N ρ t (Tree.fork (Tree.fork Tree.leaf w) k)) (hw : Den ρ w tw) :
    Cont row N ρ tw k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RRet env' (lenT ρ') w k) = Tree.leaf := hs
  exact ⟨ρ', env', w, m, hx, den_ext hx hw, Nat.lt_trans hlt1 hlt,
    envSat_le (Nat.le_of_lt hlt1) hE, hgo _ h1⟩

theorem cont_KRun {row : Tree} {N : Nat} {ρ : List Tree} {t k depth mach : Tree} {M : Machine}
    (IH : Below row N)
    (h : Cont row N ρ t (Tree.fork (Tree.fork N1 (Tree.fork depth mach)) k))
    (hm : Sim ρ mach M) : ∃ t', Reaches M t' ∧ Cont row N ρ t' k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RRun env' depth (lenT ρ') mach k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  obtain ⟨t', hr, hc⟩ := (IH m hm_lt).1 ρ' env' depth _ mach k M rfl (hgo _ h1)
    (envSat_le (Nat.le_of_lt hlt1) hE) (sim_ext hx hm)
  exact ⟨t', hr, cont_ext hx (cont_le (Nat.le_of_lt hm_lt) hc)⟩

theorem cont_KChk {row : Tree} {N : Nat} {ρ : List Tree} {T k depth w tw : Tree}
    (IH : Below row N)
    (h : Cont row N ρ T (Tree.fork (Tree.fork N2 (Tree.fork depth w)) k))
    (hw : Den ρ w tw) : BLo N T tw ∧ Cont row N ρ tw k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RChk env' depth (lenT ρ') v' w k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  obtain ⟨hlo, hc⟩ := (IH m hm_lt).2.1 ρ' env' depth _ v' w k T tw rfl (hgo _ h1)
    (envSat_le (Nat.le_of_lt hlt1) hE) hd (den_ext hx hw)
  exact ⟨BLo_le (Nat.succ_le_of_lt hm_lt) _ _ hlo, cont_ext hx (cont_le (Nat.le_of_lt hm_lt) hc)⟩

theorem cont_KPi {row : Tree} {N : Nat} {ρ : List Tree} {y k depth fam x TF a : Tree}
    (IH : Below row N)
    (h : Cont row N ρ y (Tree.fork (Tree.fork N3 (Tree.fork depth (Tree.fork fam x))) k))
    (hf : Den ρ fam TF) (hxa : Den ρ x a) :
    ∃ B, EvalsTo TF a B ∧ BLo N B y ∧ Cont row N ρ y k := by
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

theorem cont_KRes {row : Tree} {N : Nat} {ρ : List Tree} {B k depth f x st tf tx y : Tree} {fs : List Frame}
    (IH : Below row N)
    (h : Cont row N ρ B (Tree.fork (Tree.fork N4 (Tree.fork depth (Tree.fork (Tree.fork f x) st))) k))
    (hf : Den ρ f tf) (hx0 : Den ρ x tx) (hst : DenStack ρ st fs)
    (hev : EvalsTo tf tx y) (hy : BUp N B y) :
    ∃ t, Reaches (mDeliver y fs) t ∧ Cont row N ρ t k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RRun
      (Tree.fork (Tree.fork N9 (Tree.fork (Tree.fork f x) (lenT ρ'))) (b_assume_m env' v' (lenT ρ')))
      depth (Tree.fork Tree.leaf (lenT ρ'))
      (v_deliver_m st (Tree.fork N2 (lenT ρ'))) k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  have hx' : Ext ρ' (ρ' ++ [y]) := ext_app _ _
  have hsy : symAt (ρ' ++ [y]) (lenT ρ') = some y := symAt_len ρ' y []
  have hxAll : Ext ρ (ρ' ++ [y]) := ext_trans hx hx'
  have hE0 : EnvSat (ρ' ++ [y]) m (b_assume_m env' v' (lenT ρ')) :=
    assume_sound (envSat_ext hx' (envSat_le (Nat.le_of_lt hlt1) hE)) hsy (den_ext hx' hd)
      (BUp_le (Nat.succ_le_of_lt hm_lt) _ _ hy)
  have hE' : EnvSat (ρ' ++ [y]) m _ :=
    EnvSat.cons (LayerSat.memo (den_ext hxAll hf) (den_ext hxAll hx0) hsy hev) hE0
  obtain ⟨t, hr, hc⟩ := (IH m hm_lt).1 (ρ' ++ [y]) _ depth _ _ k (mDeliver y fs)
    (lenT_snoc ρ' y).symm (hgo _ h1) hE'
    (sim_deliver (denStack_ext hxAll hst) (Den.sym hsy))
  exact ⟨t, hr, cont_ext hxAll (cont_le (Nat.le_of_lt hm_lt) hc)⟩

theorem cont_KSplit {row : Tree} {N : Nat} {ρ : List Tree} {B k u u1 u2 out a1 a2 to : Tree}
    (h : Cont row N ρ B
      (Tree.fork (Tree.fork N5 (Tree.fork u (Tree.fork u1 (Tree.fork u2 out)))) k))
    (hu : symAt ρ u = some (Tree.fork a1 a2)) (h1 : symAt ρ u1 = some a1)
    (h2 : symAt ρ u2 = some a2) (hB : BUp N B a2) (ho : Den ρ out to) :
    Cont row N ρ to k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have hg : goM (RRet
      (Tree.fork (Tree.fork N1 (Tree.fork u (v_fork_m (Tree.fork N2 u1) (Tree.fork N2 u2))))
        (b_assume_m env' v' u2)) (lenT ρ') out k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  have hE' := assume_sound (envSat_le (Nat.le_of_lt hlt1) hE) (symAt_ext hx h2) hd
    (BUp_le (Nat.succ_le_of_lt hm_lt) _ _ hB)
  exact ⟨ρ', _, out, m, hx, den_ext hx ho, hm_lt,
    EnvSat.cons (LayerSat.subst (symAt_ext hx hu)
      (den_v_fork (Den.sym (symAt_ext hx h1)) (Den.sym (symAt_ext hx h2)))) hE',
    hgo _ hg⟩

theorem cont_KTrue {row : Tree} {N : Nat} {ρ : List Tree} {r k w tw : Tree}
    (h : Cont row N ρ r (Tree.fork (Tree.fork N6 w) k)) (hw : Den ρ w tw) :
    r = Tree.leaf ∧ Cont row N ρ tw k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : selT (v_is_leaf_m (resolve_head_m (natToTree 16) env' v'))
      (goM (RRet env' (lenT ρ') w k)) (Tree.stem Tree.leaf) = Tree.leaf := hs
  obtain ⟨hlf, hret⟩ := and_inv h1
  have hr : r = Tree.leaf := v_is_leaf_sound hlf (resolve_sound hE _ hd)
  exact ⟨hr, ⟨ρ', env', w, m, hx, den_ext hx hw, Nat.lt_trans hlt1 hlt,
    envSat_le (Nat.le_of_lt hlt1) hE, hgo _ hret⟩⟩

theorem cont_KChkTy {row : Tree} {N : Nat} {ρ : List Tree} {t k depth tv T : Tree}
    (IH : Below row N)
    (h : Cont row N ρ t (Tree.fork (Tree.fork N7 (Tree.fork depth tv)) k))
    (hT : Den ρ tv T) : ∃ m, m < N ∧ BLo (m + 1) T t ∧ Cont row N ρ t k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RChk env' depth (lenT ρ') tv v' k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  obtain ⟨hlo, hc⟩ := (IH m hm_lt).2.1 ρ' env' depth _ tv v' k T t rfl (hgo _ h1)
    (envSat_le (Nat.le_of_lt hlt1) hE) (den_ext hx hT) hd
  exact ⟨m, hm_lt, hlo, cont_ext hx (cont_le (Nat.le_of_lt hm_lt) hc)⟩

theorem cont_KWChk {row : Tree} {N : Nat} {ρ : List Tree} {B1 k depth tv v2 T t2 : Tree}
    (IH : Below row N)
    (h : Cont row N ρ B1 (Tree.fork (Tree.fork N8 (Tree.fork depth (Tree.fork tv v2))) k))
    (hT : Den ρ tv T) (hv2 : Den ρ v2 t2) :
    BLo N (tPi B1 (Tree.fork Tree.leaf T)) t2 ∧ Cont row N ρ t2 k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have h1 : goM (RChk env' depth (lenT ρ')
      (v_stem_m (v_fork_m (Tree.stem N2) (v_fork_m v' (v_fork_m (Tree.stem Tree.leaf) tv))))
      v2 k) = Tree.leaf := hs
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  have hpiD : Den ρ'
      (v_stem_m (v_fork_m (Tree.stem N2) (v_fork_m v' (v_fork_m (Tree.stem Tree.leaf) tv))))
      (tPi B1 (Tree.fork Tree.leaf T)) :=
    den_v_stem (den_v_fork (Den.conc N2) (den_v_fork hd (den_v_fork (Den.conc Tree.leaf) (den_ext hx hT))))
  obtain ⟨hlo, hc⟩ := (IH m hm_lt).2.1 ρ' env' depth _ _ v2 k _ t2 rfl (hgo _ h1)
    (envSat_le (Nat.le_of_lt hlt1) hE) hpiD (den_ext hx hv2)
  exact ⟨BLo_le (Nat.succ_le_of_lt hm_lt) _ _ hlo, cont_ext hx (cont_le (Nat.le_of_lt hm_lt) hc)⟩

theorem cont_KSplitW {row : Tree} {N : Nat} {ρ : List Tree} {B1 k u u1 u2 A B out a1 a2 to TA TB : Tree}
    (h : Cont row N ρ B1
      (Tree.fork (Tree.fork N9 (Tree.fork u (Tree.fork (Tree.fork u1 u2) (Tree.fork (Tree.fork A B) out)))) k))
    (hu : symAt ρ u = some (Tree.fork a1 a2)) (h1 : symAt ρ u1 = some a1)
    (h2 : symAt ρ u2 = some a2) (hA : Den ρ A TA) (hB : Den ρ B TB)
    (heB : EvalsTo TB a1 B1)
    (htot : ∀ b, BLo N B1 b → ∃ y, EvalsTo a2 b y)
    (hch : ∀ b y, BLo N B1 b → EvalsTo a2 b y → WUp (BLo N) (BUp N) TA TB y)
    (ho : Den ρ out to) :
    Cont row N ρ to k := by
  obtain ⟨ρ', env', v', n, hx, hd, hlt, hE, hok⟩ := h
  obtain ⟨m, go, goM, hlt1, hgo, hs⟩ := ret_inv hok
  have hm_lt : m < N := Nat.lt_trans hlt1 hlt
  have hle : m ≤ N := Nat.le_of_lt hm_lt
  have htwD : Den ρ' (v_fork_m (Tree.stem Tree.leaf)
      (v_stem_m (v_fork_m (Tree.stem N4) (v_fork_m A B))))
      (Tree.fork Tree.leaf (tW TA TB)) :=
    den_v_fork (Den.conc Tree.leaf)
      (den_v_stem (den_v_fork (Den.conc N4) (den_v_fork (den_ext hx hA) (den_ext hx hB))))
  have hpi : ∀ b, BLo m B1 b → ∀ R, EvalsTo (Tree.fork Tree.leaf (tW TA TB)) b R →
      ∃ y, EvalsTo a2 b y ∧ BUp m R y := by
    intro b hb R hR
    have eR : R = tW TA TB := evalsTo_det hR (evals_K (tW TA TB) b); subst eR
    obtain ⟨y, hy⟩ := htot b (BLo_le hle _ _ hb)
    exact ⟨y, hy, WUp_to_BUp_w (WUp_mono (BLo_le hle) (BUp_le hle) (hch b y (BLo_le hle _ _ hb) hy))⟩
  have hE1 : EnvSat ρ' m
      (Tree.fork (Tree.fork N5 (Tree.fork u2 (Tree.fork v'
        (v_fork_m (Tree.stem Tree.leaf) (v_stem_m (v_fork_m (Tree.stem N4) (v_fork_m A B))))))) env') :=
    EnvSat.cons (LayerSat.pi_sym (symAt_ext hx h2) hd htwD hpi) (envSat_le (Nat.le_of_lt hlt1) hE)
  have hE2 : EnvSat ρ' m
      (Tree.fork (Tree.fork N14 (Tree.fork u2 (Tree.fork u (Tree.fork v' (Tree.fork A B))))) _) :=
    EnvSat.cons (LayerSat.wf (symAt_ext hx h2) (symAt_ext hx hu) hd (den_ext hx hA) (den_ext hx hB)
      ⟨a1, rfl, heB⟩
      (fun b hb => htot b (BLo_le hle _ _ hb))
      (fun b y hb hy => WUp_mono (BLo_le hle) (BUp_le hle) (hch b y (BLo_le hle _ _ hb) hy))) hE1
  have hE3 : EnvSat ρ' m _ :=
    EnvSat.cons (LayerSat.subst (symAt_ext hx hu)
      (den_v_fork (Den.sym (symAt_ext hx h1)) (Den.sym (symAt_ext hx h2)))) hE2
  exact ⟨ρ', _, out, m, hx, den_ext hx ho, hm_lt, hE3, hgo _ hs⟩

-- ================================================================
-- Sub-request helpers
-- ================================================================

theorem go_ret {row : Tree} {N0 : Nat} {goM : Tree → Tree} {ρ : List Tree} {env nx v k t : Tree}
    (hgo : StepOk row N0 goM) (hn : nx = lenT ρ)
    (h : goM (RRet env nx v k) = Tree.leaf) (hE : EnvSat ρ N0 env) (hv : Den ρ v t) :
    Cont row (N0 + 1) ρ t k := by
  subst hn
  exact ⟨ρ, env, v, N0, ext_refl ρ, hv, Nat.lt_succ_self N0, hE, hgo _ h⟩

theorem go_chk {row : Tree} {N0 : Nat} {goM : Tree → Tree} {ρ : List Tree} {env depth nx tv v k T t : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM) (hn : nx = lenT ρ)
    (h : goM (RChk env depth nx tv v k) = Tree.leaf) (hE : EnvSat ρ N0 env)
    (hT : Den ρ tv T) (hv : Den ρ v t) : BLo (N0 + 1) T t ∧ Cont row N0 ρ t k :=
  (IH N0 (Nat.lt_succ_self N0)).2.1 ρ env depth nx tv v k T t hn (hgo _ h) hE hT hv

theorem go_run {row : Tree} {N0 : Nat} {goM : Tree → Tree} {ρ : List Tree} {env depth nx mach k : Tree}
    {M : Machine}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM) (hn : nx = lenT ρ)
    (h : goM (RRun env depth nx mach k) = Tree.leaf) (hE : EnvSat ρ N0 env)
    (hm : Sim ρ mach M) : ∃ t, Reaches M t ∧ Cont row N0 ρ t k :=
  (IH N0 (Nat.lt_succ_self N0)).1 ρ env depth nx mach k M hn (hgo _ h) hE hm

theorem go_inv {row : Tree} {N0 : Nat} {goM : Tree → Tree} {ρ : List Tree} {env depth nx mach k : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM) (hn : nx = lenT ρ)
    (h : goM (RInv env depth nx mach k) = Tree.leaf) (hE : EnvSat ρ N0 env)
    (hm : InvSim ρ mach) : Cont row N0 ρ Tree.leaf k :=
  (IH N0 (Nat.lt_succ_self N0)).2.2 ρ env depth nx mach k hn (hgo _ h) hE hm

theorem run_via {row : Tree} {N0 : Nat} {goM : Tree → Tree} {ρ ρ' : List Tree} {env depth nx mach k : Tree}
    {M M' : Machine}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM) (hx : Ext ρ ρ') (hn : nx = lenT ρ')
    (h : goM (RRun env depth nx mach k) = Tree.leaf) (hE : EnvSat ρ' N0 env)
    (hm : Sim ρ' mach M') (hred : ∀ r, Reaches M' r → Reaches M r) :
    ∃ t, Reaches M t ∧ Cont row (N0 + 1) ρ t k := by
  obtain ⟨t, hr, hc⟩ := go_run IH hgo hn h hE hm
  exact ⟨t, hred t hr, cont_ext hx (cont_le (Nat.le_succ N0) hc)⟩

theorem split_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth u out k tx to : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hu : symAt ρ u = some tx) (ho : Den ρ out to)
    (h : split_sigma_m go goM env depth (lenT ρ) u (env_lookup_tagged_m env N4 u) out k
      = Tree.leaf) :
    ∃ v1 v2, tx = Tree.fork v1 v2 ∧ Cont row N0 (ρ ++ [v1, v2]) to k := by
  unfold split_sigma_m at h
  obtain ⟨hs, hrun⟩ := and_inv h
  obtain ⟨p, hp⟩ := is_stem_inv hs
  rw [hp] at hrun
  obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hp
  obtain ⟨u0, A, F, t0, TA, TF, rfl, hu0, hA, hF, v1, v2, rfl, hv1, hv2⟩ := layer_inv4 hl e1
  have e2' : u0 = u := e2; subst e2'
  have e3' : Tree.fork A F = p := e3; subst e3'
  have e4 : Tree.fork v1 v2 = tx := Option.some.inj (hu0.symm.trans hu); subst e4
  have hx' : Ext ρ (ρ ++ [v1, v2]) := ext_app _ _
  have hs1 : symAt (ρ ++ [v1, v2]) (lenT ρ) = some v1 := symAt_len ρ v1 [v2]
  have hs2 : symAt (ρ ++ [v1, v2]) (Tree.fork Tree.leaf (lenT ρ)) = some v2 := symAt_len1 ρ v1 v2 []
  have hE0 : EnvSat (ρ ++ [v1, v2]) N0 env := envSat_ext hx' (envSat_le (Nat.le_succ N0) hE)
  have hE' := assume_sound hE0 hs1 (den_ext hx' hA) hv1
  have hrun' : goM (RRun (b_assume_m env A (lenT ρ)) depth
      (Tree.fork Tree.leaf (Tree.fork Tree.leaf (lenT ρ)))
      (Tree.fork N1 (Tree.fork F (Tree.fork (Tree.fork N2 (lenT ρ)) Tree.leaf)))
      (Tree.fork (Tree.fork N5 (Tree.fork u0 (Tree.fork (lenT ρ)
        (Tree.fork (Tree.fork Tree.leaf (lenT ρ)) out)))) k)) = Tree.leaf := hrun
  obtain ⟨B, hB, hc⟩ := go_run IH hgo (lenT_snoc2 ρ v1 v2).symm hrun' hE'
    (sim_den (DenMach.run (den_ext hx' hF) (Den.sym hs1) DenStack.nil))
  exact ⟨v1, v2, rfl, cont_KSplit hc (symAt_ext hx' hu) hs1 hs2
    (BUp_le (Nat.le_succ N0) _ _ (hv2 B hB)) (den_ext hx' ho)⟩

theorem split_w_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth u out k tx to : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hu : symAt ρ u = some tx) (ho : Den ρ out to)
    (h : split_w_m go goM env depth (lenT ρ) u (env_lookup_tagged_m env N11 u) out k
      = Tree.leaf) :
    ∃ v1 v2, tx = Tree.fork v1 v2 ∧ Cont row N0 (ρ ++ [v1, v2]) to k := by
  unfold split_w_m at h
  obtain ⟨hs, hrun⟩ := and_inv h
  obtain ⟨p, hp⟩ := is_stem_inv hs
  rw [hp] at hrun
  obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hp
  obtain ⟨u0, A, F, t0, TA, TF, rfl, hu0, hA, hF, hw⟩ := layer_inv11 hl e1
  have e2' : u0 = u := e2; subst e2'
  have e3' : Tree.fork A F = p := e3; subst e3'
  have e4 : t0 = tx := Option.some.inj (hu0.symm.trans hu); subst e4
  cases hw with
  | sup v1 v2 hv1 htot hch =>
    have hx' : Ext ρ (ρ ++ [v1, v2]) := ext_app _ _
    have hs1 : symAt (ρ ++ [v1, v2]) (lenT ρ) = some v1 := symAt_len ρ v1 [v2]
    have hs2 : symAt (ρ ++ [v1, v2]) (Tree.fork Tree.leaf (lenT ρ)) = some v2 := symAt_len1 ρ v1 v2 []
    have hE0 : EnvSat (ρ ++ [v1, v2]) N0 env := envSat_ext hx' (envSat_le (Nat.le_succ N0) hE)
    have hE' := assume_sound hE0 hs1 (den_ext hx' hA) hv1
    have hrun' : goM (RRun (b_assume_m env A (lenT ρ)) depth
        (Tree.fork Tree.leaf (Tree.fork Tree.leaf (lenT ρ)))
        (Tree.fork N1 (Tree.fork F (Tree.fork (Tree.fork N2 (lenT ρ)) Tree.leaf)))
        (Tree.fork (Tree.fork N9 (Tree.fork u0 (Tree.fork (Tree.fork (lenT ρ) (Tree.fork Tree.leaf (lenT ρ)))
          (Tree.fork (Tree.fork A F) out)))) k)) = Tree.leaf := hrun
    obtain ⟨B1, hB1, hc⟩ := go_run IH hgo (lenT_snoc2 ρ v1 v2).symm hrun' hE'
      (sim_den (DenMach.run (den_ext hx' hF) (Den.sym hs1) DenStack.nil))
    exact ⟨v1, v2, rfl, cont_KSplitW hc (symAt_ext hx' hu) hs1 hs2
      (den_ext hx' hA) (den_ext hx' hF) hB1
      (fun b hb => htot B1 hB1 b (BLo_le (Nat.le_succ N0) _ _ hb))
      (fun b y hb hy => WUp_mono (BLo_le (Nat.le_succ N0)) (BUp_le (Nat.le_succ N0))
        (hch B1 hB1 b y (BLo_le (Nat.le_succ N0) _ _ hb) hy))
      (den_ext hx' ho)⟩

-- ================================================================
-- Check steps (`chk_step`)
-- ================================================================

theorem chk_sigma_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth tv A F v k T TA TF t : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hT : Den ρ tv T) (hk : tyKind T = TyK.sigma TA TF)
    (hA : Den ρ A TA) (hF : Den ρ F TF) (hv : Den ρ v t)
    (h : chk_sigma_m go goM env depth (lenT ρ) tv A F v k = Tree.leaf) :
    BLo (N0 + 1 + 1) T t ∧ Cont row (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  have IH0 : Below row N0 := below_le IH (Nat.le_succ N0)
  unfold chk_sigma_m at h
  rcases selT_cases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨t1, t2, rfl, hl, hr⟩ := v_is_fork_sound c hv
    obtain ⟨hlo1, hc⟩ := go_chk IH hgo rfl h hE0 hA hl
    obtain ⟨B, hB, hc2⟩ := cont_KRun IH0 hc (sim_den (DenMach.run hF hl DenStack.nil))
    obtain ⟨hlo2, hc3⟩ := cont_KChk IH0 hc2 hr
    refine ⟨BLo_of_LoK ?_, cont_le (Nat.le_succ N0) (cont_KRet hc3 hv)⟩
    rw [hk]
    exact ⟨t1, t2, rfl, hlo1, B, hB, BLo_le (Nat.le_succ N0) _ _ hlo2⟩
  obtain ⟨c, h⟩ := and_inv h
  obtain ⟨c1, _⟩ := and_inv c
  obtain ⟨u, rfl⟩ := v_is_sym_inv c1
  have hu := den_sym_inv hv
  have h' : split_sigma_m go goM env (pair_snd_m depth) (lenT ρ) u
      (env_lookup_tagged_m env N4 u) tv
      (Tree.fork (Tree.fork N2 (Tree.fork (pair_snd_m depth)
        (v_fork_m (Tree.fork N2 (lenT ρ)) (Tree.fork N2 (Tree.fork Tree.leaf (lenT ρ))))))
        k) = Tree.leaf := h
  obtain ⟨v1, v2, rfl, hc⟩ := split_core IH hgo hE hu hT h'
  have hx' : Ext ρ (ρ ++ [v1, v2]) := ext_app _ _
  have hs1 : symAt (ρ ++ [v1, v2]) (lenT ρ) = some v1 := symAt_len ρ v1 [v2]
  have hs2 : symAt (ρ ++ [v1, v2]) (Tree.fork Tree.leaf (lenT ρ)) = some v2 := symAt_len1 ρ v1 v2 []
  obtain ⟨hlo, hc2⟩ := cont_KChk IH0 hc (den_v_fork (Den.sym hs1) (Den.sym hs2))
  exact ⟨BLo_le (Nat.le_trans (Nat.le_succ N0) (Nat.le_succ (N0 + 1))) _ _ hlo,
    cont_ext hx' (cont_le (Nat.le_succ N0) hc2)⟩

theorem tySem_pi_inv {lvl : Nat} {A fam : Tree} {P : Tree → Prop}
    (h : TySem lvl (tPi A fam) P) :
    ∃ (PA : Tree → Prop) (PB : Tree → Tree → Prop), TySem lvl A PA ∧
      (∀ a, PA a → ∃ B, EvalsTo fam a B) ∧
      (∀ a B, PA a → EvalsTo fam a B → TySem lvl B (PB a)) ∧
      (∀ f, P f ↔ ∀ a, PA a → ∃ y, EvalsTo f a y ∧ PB a y) := by
  generalize he : tPi A fam = T at h
  induction h with
  | ext _ _ _ _ hiff ih =>
    obtain ⟨PA, PB, hA, htot, hB, hp⟩ := ih he
    exact ⟨PA, PB, hA, htot, hB, fun f => (hiff f).symm.trans (hp f)⟩
  | pred _ hns _ _ => exact absurd he.symm (hns _)
  | eq _ _ => unfold tPi tEq at he; cases he
  | sigma _ _ _ _ _ _ _ _ _ => unfold tPi tSigma at he; cases he
  | univ _ _ => unfold tPi tUniv natToTree at he; cases he
  | w _ _ _ _ _ _ _ _ _ => unfold tPi tW natToTree at he; cases he
  | pi A' fam' PA PB hA htot hB _ _ =>
    unfold tPi at he
    cases he
    exact ⟨PA, PB, hA, htot, hB, fun _ => Iff.rfl⟩

theorem BLo_pi_w_inv {n m : Nat} (hle : n ≤ m) {B1 TA TF t2 : Tree}
    (h : BLo n (tPi B1 (Tree.fork Tree.leaf (tW TA TF))) t2) :
    (∀ b, BUp m B1 b → ∃ y, EvalsTo t2 b y) ∧
    (∀ b y, BUp m B1 b → EvalsTo t2 b y → WLo (BLo m) (BUp m) TA TF y) := by
  have fromExact : ExactIn (tPi B1 (Tree.fork Tree.leaf (tW TA TF))) t2 →
      (∀ b, BUp m B1 b → ∃ y, EvalsTo t2 b y) ∧
      (∀ b y, BUp m B1 b → EvalsTo t2 b y → WLo (BLo m) (BUp m) TA TF y) := by
    rintro ⟨k, P, hTy, ht2⟩
    obtain ⟨PA, PB, hA, _, hB, hp⟩ := tySem_pi_inv hTy
    have hf := (hp t2).1 ht2
    constructor
    · intro b hb
      obtain ⟨y, hy, _⟩ := hf b (BUp_exact hb k PA hA)
      exact ⟨y, hy⟩
    · intro b y hb hy
      have hpa : PA b := BUp_exact hb k PA hA
      obtain ⟨y', hy', hpb⟩ := hf b hpa
      have ey : y = y' := evalsTo_det hy hy'; subst ey
      exact BLo_w_to_WLo (BLo_of_exact ⟨k, PB b, hB b (tW TA TF) hpa (evals_K _ b), hpb⟩)
  cases n with
  | zero => exact fromExact h
  | succ n =>
    rw [BLo_succ, tyKind_pi] at h
    rcases h with hlo | hex
    · have hnm : n ≤ m := Nat.le_trans (Nat.le_succ n) hle
      constructor
      · intro b hb
        obtain ⟨_, y, _, hy, _⟩ := hlo b (BUp_le hnm _ _ hb)
        exact ⟨y, hy⟩
      · intro b y hb hy
        obtain ⟨B', y', hB', hy', hlo'⟩ := hlo b (BUp_le hnm _ _ hb)
        have eB : B' = tW TA TF := evalsTo_det hB' (evals_K _ b); subst eB
        have ey : y = y' := evalsTo_det hy hy'; subst ey
        exact BLo_w_to_WLo (BLo_le hnm _ _ hlo')
    · exact fromExact hex

theorem chk_w_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {fl : Tree} {ρ : List Tree}
    {env depth tv A F v k T TA TF t : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hT : Den ρ tv T) (heT : T = tW TA TF)
    (hA : Den ρ A TA) (hF : Den ρ F TF) (hv : Den ρ v t)
    (h : chk_w_m go goM fl env depth (lenT ρ) tv A F v k = Tree.leaf) :
    BLo (N0 + 1 + 1) T t ∧ Cont row (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  have IH0 : Below row N0 := below_le IH (Nat.le_succ N0)
  subst heT
  unfold chk_w_m at h
  rcases selT_cases h with ⟨c, h⟩ | ⟨_, h⟩
  · obtain ⟨t1, t2, rfl, hl, hr⟩ := v_is_fork_sound c hv
    obtain ⟨hlo1, hc⟩ := go_chk IH hgo rfl h hE0 hA hl
    obtain ⟨B1, hB1, hc2⟩ := cont_KRun IH0 hc (sim_den (DenMach.run hF hl DenStack.nil))
    obtain ⟨hlo2, hc3⟩ := cont_KWChk IH0 hc2 hT hr
    obtain ⟨htot, hch⟩ := BLo_pi_w_inv (Nat.le_succ N0) hlo2
    refine ⟨BLo_of_LoK ?_, cont_le (Nat.le_succ N0) (cont_KRet hc3 hv)⟩
    rw [tyKind_w]
    exact WLo.sup t1 t2 B1 hlo1 hB1 htot hch
  obtain ⟨hsym, h1⟩ := and_inv h
  obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
  have hu := den_sym_inv hv
  obtain ⟨hc, h2⟩ := and_inv h1
  obtain ⟨hst, heqs⟩ := and_inv hc
  obtain ⟨heqA, heqB⟩ := and_inv heqs
  obtain ⟨p, hp⟩ := is_stem_inv hst
  rw [hp] at heqA heqB
  obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hp
  obtain ⟨u0, A0, F0, t0, TA0, TF0, rfl, hu0, hA0, hF0, hw⟩ := layer_inv11 hl e1
  have eu : u0 = u := e2; subst eu
  have ep : Tree.fork A0 F0 = p := e3; subst ep
  have et : t0 = t := Option.some.inj (hu0.symm.trans hu); subst et
  have eTA : TA0 = TA := (check_eq_sound hE fl hA0 hA).1 (tree_eq_inv _ _ heqA); subst TA0
  have eTF : TF0 = TF := (check_eq_sound hE fl hF0 hF).1 (tree_eq_inv _ _ heqB); subst TF0
  obtain ⟨hchkU, hret⟩ := and_inv h2
  have hexTy : ∃ lvl P, TySem lvl (tW TA TF) P := by
    rcases or_inv hchkU with h0 | h12
    · obtain ⟨hloU, _⟩ := go_chk IH hgo rfl h0 hE0 (Den.conc (tUniv 0)) hT
      obtain ⟨P, hTy⟩ := BLo_univ_inv hloU
      exact ⟨0, P, hTy⟩
    · rcases or_inv h12 with h1' | h2'
      · obtain ⟨hloU, _⟩ := go_chk IH hgo rfl h1' hE0 (Den.conc (tUniv 1)) hT
        obtain ⟨P, hTy⟩ := BLo_univ_inv hloU
        exact ⟨1, P, hTy⟩
      · obtain ⟨hloU, _⟩ := go_chk IH hgo rfl h2' hE0 (Den.conc (tUniv 2)) hT
        obtain ⟨P, hTy⟩ := BLo_univ_inv hloU
        exact ⟨2, P, hTy⟩
  obtain ⟨lvl, P, hTy⟩ := hexTy
  exact ⟨exact_transfer hTy (WUp_to_BUp_w hw), go_ret hgo rfl hret hE0 hv⟩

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
  have e2 := den_conc_inv hl; subst e2
  obtain ⟨c0, e0⟩ := fix_sig_stem
  rw [e0]
  exact sim_s_mach (Den.conc c0) hr hx DenStack.nil

theorem chk_pi_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth A F v k TA TF t : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hA : Den ρ A TA) (hF : Den ρ F TF) (hv : Den ρ v t)
    (h : chk_pi_m go goM env depth (lenT ρ) A F v k = Tree.leaf) :
    (∀ a, BUp (N0 + 1) TA a → ∃ B y, EvalsTo TF a B ∧ EvalsTo t a y ∧ BLo (N0 + 1) B y) ∧
      Cont row (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  have IH0 : Below row N0 := below_le IH (Nat.le_succ N0)
  unfold chk_pi_m at h
  obtain ⟨hbody, hret⟩ := and_inv h
  refine ⟨fun a hup => ?_, go_ret hgo rfl hret hE0 hv⟩
  by_cases hfixW : is_fix_val_m v = Tree.leaf ∧ is_stem_m (tw_fam_of_m env A) = Tree.leaf
  · obtain ⟨hfix, hst⟩ := hfixW
    obtain ⟨B0, hB0eq⟩ := is_stem_inv hst
    obtain ⟨TA0, TB0, rfl, hB0⟩ := tw_fam_of_sound hE hA hB0eq
    have hw0 : WUp (BLo N0) (BUp N0) TA0 TB0 a := by
      have h1 := BUp_upK hup
      rw [tyKind_w] at h1
      exact h1
    revert hup
    refine wUp_desc_ind
      (P := fun a => BUp (N0 + 1) (tW TA0 TB0) a →
        ∃ B y, EvalsTo TF a B ∧ EvalsTo t a y ∧ BLo (N0 + 1) B y)
      (fun a _ iha hup => ?_) a hw0
    have hx' : Ext ρ (ρ ++ [a]) := ext_app _ _
    have hs : symAt (ρ ++ [a]) (lenT ρ) = some a := symAt_len ρ a []
    have hassume := assume_sound (envSat_ext hx' hE0) hs (den_ext hx' hA) hup
    have hE' : EnvSat (ρ ++ [a]) N0 (pi_env_m env A F v (lenT ρ)) := by
      unfold pi_env_m
      rw [selT_pos hfix, selT_pos hst, hB0eq]
      refine EnvSat.cons (LayerSat.wrec (Nat.le_refl N0) (den_ext hx' hv) (den_ext hx' hA)
        (den_ext hx' hF) hs (den_ext hx' hB0) (fun a' hdesc hlo B hB => ?_)) hassume
      obtain ⟨B', y, hB', hy, hlo'⟩ :=
        iha a' hdesc (BLo_BUp _ _ _ (BLo_le (Nat.le_succ N0) _ _ hlo))
      have e : B' = B := evalsTo_det hB' hB; subst e
      exact ⟨y, hy, BUp_le (Nat.le_succ N0) _ _ (BLo_BUp _ _ _ hlo')⟩
    obtain ⟨y, hy, hc⟩ := go_run IH hgo (lenT_snoc ρ a).symm hbody hE'
      (pi_mach_sim (den_ext hx' hv) (Den.sym hs))
    obtain ⟨B, hB, hlo, _⟩ := cont_KPi IH0 hc (den_ext hx' hF) (Den.sym hs)
    exact ⟨B, y, hB, hy, BLo_le (Nat.le_succ N0) _ _ hlo⟩
  · revert hup
    refine strictSub_ind
      (P := fun a => BUp (N0 + 1) TA a →
        ∃ B y, EvalsTo TF a B ∧ EvalsTo t a y ∧ BLo (N0 + 1) B y)
      (fun a iha hup => ?_) a
    have hx' : Ext ρ (ρ ++ [a]) := ext_app _ _
    have hs : symAt (ρ ++ [a]) (lenT ρ) = some a := symAt_len ρ a []
    have hassume := assume_sound (envSat_ext hx' hE0) hs (den_ext hx' hA) hup
    have hE' : EnvSat (ρ ++ [a]) N0 (pi_env_m env A F v (lenT ρ)) := by
      unfold pi_env_m
      refine selT_ind (P := EnvSat (ρ ++ [a]) N0) (fun hfix => ?_) (fun _ => hassume)
      have hns : is_stem_m (tw_fam_of_m env A) ≠ Tree.leaf := fun hst => hfixW ⟨hfix, hst⟩
      rw [selT_neg hns]
      refine EnvSat.cons (LayerSat.recur (den_ext hx' hv) (den_ext hx' hA) (den_ext hx' hF)
        (Den.sym hs) (fun a' hsub hlo B hB => ?_)) hassume
      obtain ⟨B', y, hB', hy, hlo'⟩ :=
        iha a' hsub (BLo_BUp _ _ _ (BLo_le (Nat.le_succ N0) _ _ hlo))
      have e : B' = B := evalsTo_det hB' hB; subst e
      exact ⟨y, hy, BUp_le (Nat.le_succ N0) _ _ (BLo_BUp _ _ _ hlo')⟩
    obtain ⟨y, hy, hc⟩ := go_run IH hgo (lenT_snoc ρ a).symm hbody hE'
      (pi_mach_sim (den_ext hx' hv) (Den.sym hs))
    obtain ⟨B, hB, hlo, _⟩ := cont_KPi IH0 hc (den_ext hx' hF) (Den.sym hs)
    exact ⟨B, y, hB, hy, BLo_le (Nat.le_succ N0) _ _ hlo⟩

theorem chk_univ_fam_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth A F v k TA TF t : Tree} {lvl : Nat}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hA : Den ρ A TA) (hF : Den ρ F TF) (hv : Den ρ v t)
    (h : chk_univ_fam_m go goM env depth (lenT ρ) (natToTree lvl) A F v k = Tree.leaf) :
    (∃ PA, TySem lvl TA PA ∧
      (∀ a, PA a → ∃ B, EvalsTo TF a B) ∧
      (∀ a B, PA a → EvalsTo TF a B → ∃ Q, TySem lvl B Q)) ∧
      Cont row (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  have IH0 : Below row N0 := below_le IH (Nat.le_succ N0)
  unfold chk_univ_fam_m at h
  obtain ⟨hchkA, hrest⟩ := and_inv h
  obtain ⟨hloA, _⟩ := go_chk IH hgo rfl hchkA hE0 (Den.conc (tUniv lvl)) hA
  obtain ⟨PA, hTyA⟩ := BLo_univ_inv hloA
  rcases selT_cases hrest with ⟨hkf, hchkB⟩ | ⟨_, hrest2⟩
  · obtain ⟨TB, rfl, hTB⟩ := v_k_shaped_sound hkf hF
    obtain ⟨hloB, hcB⟩ := go_chk IH hgo rfl hchkB hE0 (Den.conc (tUniv lvl)) hTB
    obtain ⟨PB, hTyB⟩ := BLo_univ_inv hloB
    refine ⟨⟨PA, hTyA, fun a _ => ⟨TB, evals_K TB a⟩, fun a B _ he => ?_⟩,
      cont_le (Nat.le_succ N0) (cont_KRet hcB hv)⟩
    have e : B = TB := evalsTo_det he (evals_K TB a); subst e
    exact ⟨PB, hTyB⟩
  · obtain ⟨hrunF, hret⟩ := and_inv hrest2
    refine ⟨⟨PA, hTyA, ?_, ?_⟩, go_ret hgo rfl hret hE0 hv⟩
    · intro a ha
      have hup : BUp (N0 + 1) TA a := (bridge (N0 + 1) hTyA a).2 ha
      have hx' : Ext ρ (ρ ++ [a]) := ext_app _ _
      have hs : symAt (ρ ++ [a]) (lenT ρ) = some a := symAt_len ρ a []
      have hE' := assume_sound (envSat_ext hx' hE0) hs (den_ext hx' hA) hup
      obtain ⟨B, hB, _⟩ := go_run IH hgo (lenT_snoc ρ a).symm hrunF hE'
        (sim_den (DenMach.run (den_ext hx' hF) (Den.sym hs) DenStack.nil))
      exact ⟨B, hB⟩
    · intro a B ha hfam
      have hup : BUp (N0 + 1) TA a := (bridge (N0 + 1) hTyA a).2 ha
      have hx' : Ext ρ (ρ ++ [a]) := ext_app _ _
      have hs : symAt (ρ ++ [a]) (lenT ρ) = some a := symAt_len ρ a []
      have hE' := assume_sound (envSat_ext hx' hE0) hs (den_ext hx' hA) hup
      obtain ⟨B', hB', hc⟩ := go_run IH hgo (lenT_snoc ρ a).symm hrunF hE'
        (sim_den (DenMach.run (den_ext hx' hF) (Den.sym hs) DenStack.nil))
      have e : B' = B := evalsTo_det hB' hfam; subst e
      obtain ⟨m, _, hloB, _⟩ := cont_KChkTy IH0 hc (Den.conc (tUniv lvl))
      exact BLo_univ_inv hloB

theorem chk_univ_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth v k t : Tree} {lvl : Nat}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hv : Den ρ v t)
    (h : chk_univ_m go goM row env depth (lenT ρ) (natToTree lvl) v k = Tree.leaf) :
    (∃ P, TySem lvl t P) ∧ Cont row (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold chk_univ_m at h
  rcases selT_cases h with ⟨hsym, h1⟩ | ⟨_, h⟩
  · obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
    obtain ⟨hc, hret⟩ := and_inv h1
    obtain ⟨hst, hnlt⟩ := and_inv hc
    obtain ⟨kj, hkj⟩ := is_stem_inv hst
    obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hkj
    obtain ⟨u0, T0, j, rfl, hu0, ⟨P, hTy⟩⟩ := layer_inv7 hl e1
    have eu : u0 = u := e2; subst eu
    have ek : natToTree j = kj := e3; subst ek
    have et : T0 = t := Option.some.inj (hu0.symm.trans (den_sym_inv hv)); subst et
    rw [hkj] at hnlt
    have hle : j ≤ lvl := nat_not_lt_le (not_inv hnlt)
    exact ⟨⟨P, tySem_cumul hle hTy⟩, go_ret hgo rfl hret hE0 hv⟩
  rcases selT_cases h with ⟨hwe, h1⟩ | ⟨_, h⟩
  · obtain ⟨p, rfl, hp⟩ := is_wait_of_sound hwe hv
    have hd' := resolve_sound hE (natToTree 16) hp
    generalize resolve_head_m (natToTree 16) env (v_right_m (v_right_m v)) = dat at hd' h1
    obtain ⟨hfk, hret⟩ := and_inv h1
    obtain ⟨ta, tb, rfl, _, _⟩ := v_is_fork_sound hfk hd'
    exact ⟨⟨_, TySemLevel.eq ta tb⟩, go_ret hgo rfl hret hE0 hv⟩
  rcases selT_cases h with ⟨hws, h1⟩ | ⟨_, h⟩
  · obtain ⟨p, rfl, hp⟩ := is_wait_of_sound hws hv
    have hd' := resolve_sound hE (natToTree 16) hp
    generalize resolve_head_m (natToTree 16) env (v_right_m (v_right_m v)) = dat at hd' h1
    obtain ⟨hfk, hfam⟩ := and_inv h1
    obtain ⟨ta, tb, rfl, hda, hdb⟩ := v_is_fork_sound hfk hd'
    obtain ⟨⟨PA, hTyA, htot, hB⟩, hc⟩ := chk_univ_fam_core IH hgo hE hda hdb hv hfam
    exact ⟨tySem_sigma_of_pointwise hTyA htot hB, hc⟩
  rcases selT_cases h with ⟨hst, h1⟩ | ⟨_, h⟩
  · obtain ⟨inner, rfl, hinner⟩ := v_is_stem_sound hst hv
    have hi' := resolve_sound hE (natToTree 16) hinner
    generalize resolve_head_m (natToTree 16) env (v_child_m v) = iv at hi' h1
    obtain ⟨hfk, h2⟩ := and_inv h1
    obtain ⟨tg, td, rfl, htg, htd⟩ := v_is_fork_sound hfk hi'
    have hd' := resolve_sound hE (natToTree 16) htd
    generalize resolve_head_m (natToTree 16) env (v_right_m iv) = dat at hd' h2
    generalize v_left_m iv = tag at htg h2
    unfold chk_univ_stem_m at h2
    rcases selT_cases h2 with ⟨ht3, h3⟩ | ⟨_, h2⟩
    · have e1 := tree_eq_inv _ _ ht3; subst e1
      have e2 := den_conc_inv htg; subst e2
      obtain ⟨hc, hret⟩ := and_inv h3
      obtain ⟨_, hc1⟩ := and_inv hc
      obtain ⟨hds, hc2⟩ := and_inv hc1
      obtain ⟨hnat, hlt⟩ := and_inv hc2
      obtain ⟨dj, rfl⟩ := is_stem_inv hds
      have e3 := den_conc_inv hd'; subst e3
      obtain ⟨j, rfl⟩ := TNat_inv hnat
      have hj : j < lvl := nat_lt_sound hlt
      exact ⟨⟨IsTyUpto lvl j, TySemLevel.univ j hj⟩, go_ret hgo rfl hret hE0 hv⟩
    rcases selT_cases h2 with ⟨_, hf⟩ | ⟨hnf, h2⟩
    · exact Tree.noConfusion hf
    obtain ⟨ta, tb, rfl, hda, hdb⟩ := v_is_fork_sound (not_false_inv hnf) hd'
    rcases selT_cases h2 with ⟨ht2, h3⟩ | ⟨_, h2⟩
    · have e1 := tree_eq_inv _ _ ht2; subst e1
      have e2 := den_conc_inv htg; subst e2
      obtain ⟨_, hfam⟩ := and_inv h3
      obtain ⟨⟨PA, hTyA, htot, hB⟩, hc⟩ := chk_univ_fam_core IH hgo hE hda hdb hv hfam
      exact ⟨tySem_pi_of_pointwise hTyA htot hB, hc⟩
    obtain ⟨ht4, h3⟩ := and_inv h2
    have e1 := tree_eq_inv _ _ ht4; subst e1
    have e2 := den_conc_inv htg; subst e2
    obtain ⟨_, hfam⟩ := and_inv h3
    obtain ⟨⟨PA, hTyA, htot, hB⟩, hc⟩ := chk_univ_fam_core IH hgo hE hda hdb hv hfam
    exact ⟨tySem_w_of_pointwise hTyA htot hB, hc⟩
  obtain ⟨hps, hret⟩ := and_inv h
  obtain ⟨hns, hne, hnsig⟩ := v_is_pred_shape_sound hps hv
  exact ⟨⟨_, TySemLevel.pred t hns hne hnsig⟩, go_ret hgo rfl hret hE0 hv⟩

theorem chk_pred_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth P v k TP t : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hP : Den ρ P TP) (hv : Den ρ v t)
    (hpred : IsPredShape TP)
    (h : chk_pred_m go goM env depth (lenT ρ) P v k = Tree.leaf) :
    BLo (N0 + 1 + 1) TP t ∧ Cont row (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold chk_pred_m at h
  rcases selT_cases h with ⟨c, hret⟩ | ⟨_, h⟩
  · obtain ⟨hk, hr⟩ := and_inv c
    obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hP
    have e := tree_eq_inv _ _ hr; rw [e] at hw
    have e2 := den_conc_inv hw; subst e2
    have hev : EvalsTo (Tree.fork Tree.leaf Tree.leaf) t tTrue := K_eval_true t
    refine ⟨BLo_of_LoK ?_, go_ret hgo rfl hret hE0 hv⟩
    rw [tyKind_pred hpred]; exact hev
  rcases selT_cases h with ⟨_, hf⟩ | ⟨_, h⟩
  · exact Tree.noConfusion hf
  rcases selT_cases h with ⟨c, hret⟩ | ⟨_, hrun⟩
  · obtain ⟨hsym, hpair⟩ := and_inv c
    obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
    obtain ⟨l, hl, e1, e2, e3⟩ := has_pair_sat hE hpair
    obtain ⟨u0, P0, t0, tP0, rfl, hu0, hP0, hev⟩ := layer_inv3 hl e1
    have eu : u0 = u := e2; subst eu
    have eP : P0 = P := e3; subst eP
    have et : t0 = t := Option.some.inj (hu0.symm.trans (den_sym_inv hv)); subst et
    have etP : tP0 = TP := den_det hP0 hP; subst etP
    refine ⟨BLo_of_LoK ?_, go_ret hgo rfl hret hE0 hv⟩
    rw [tyKind_pred hpred]; exact hev
  obtain ⟨r, hr, hc⟩ := go_run IH hgo rfl hrun hE0 (sim_den (DenMach.run hP hv DenStack.nil))
  obtain ⟨er, hc2⟩ := cont_KTrue hc hv
  subst er
  refine ⟨BLo_of_LoK ?_, cont_le (Nat.le_succ N0) hc2⟩
  rw [tyKind_pred hpred]; exact hr

theorem reaches_done_inv {v r : Tree} (h : Reaches (Machine.done v) r) : v = r := by
  obtain ⟨n, hn⟩ := h
  induction n with
  | zero => exact Machine.done.inj hn
  | succ k ih => exact ih hn

theorem chk_step_sound {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {fl : Tree}
    {ρ : List Tree} {env depth tv v k T t : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hT : Den ρ tv T) (hv : Den ρ v t)
    (h : chk_step_m go goM row fl env depth (lenT ρ) tv v k = Tree.leaf) :
    BLo (N0 + 1 + 1) T t ∧ Cont row (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold chk_step_m at h
  rw [selT_neg (env_not_pruned hE)] at h
  have hT' := resolve_sound hE (natToTree 16) hT
  have hv' := resolve_sound hE (natToTree 16) hv
  generalize resolve_head_m (natToTree 16) env tv = tv1 at hT' h
  generalize resolve_head_m (natToTree 16) env v = v1 at hv' h
  unfold chk_ty_m at h
  rcases selT_cases h with ⟨c, h1⟩ | ⟨_, h⟩
  · obtain ⟨hsym, hlu⟩ := and_inv c
    obtain ⟨X, rfl⟩ := v_is_sym_inv hsym
    obtain ⟨kj, hkj⟩ := is_stem_inv hlu
    obtain ⟨l7, hl7, e71, e72, _⟩ := lookup_tagged_sat hE hkj
    obtain ⟨X0, T0, lvl, rfl, hX0, ⟨P, hTy⟩⟩ := layer_inv7 hl7 e71
    have eX : X0 = X := e72; subst X0
    have eT : T0 = T := Option.some.inj (hX0.symm.trans (den_sym_inv hT')); subst T0
    obtain ⟨c2, hret⟩ := and_inv h1
    obtain ⟨_, c2a⟩ := and_inv c2
    obtain ⟨hvsym, hpair⟩ := and_inv c2a
    obtain ⟨u, rfl⟩ := v_is_sym_inv hvsym
    obtain ⟨l8, hl8, e81, e82, e83⟩ := has_pair_sat hE hpair
    obtain ⟨u0, X1, a0, T1, rfl, hu0, hX1, hup⟩ := layer_inv8 hl8 e81
    have eu : u0 = u := e82; subst u0
    have eX1 : X1 = X := e83; subst X1
    have ea : a0 = t := Option.some.inj (hu0.symm.trans (den_sym_inv hv')); subst a0
    have eT1 : T1 = T := Option.some.inj (hX1.symm.trans (den_sym_inv hT')); subst T1
    exact ⟨exact_transfer hTy hup, go_ret hgo rfl hret hE0 hv'⟩
  rcases selT_cases h with ⟨hwe, h1⟩ | ⟨_, h⟩
  · obtain ⟨p, rfl, hp⟩ := is_wait_of_sound hwe hT'
    have hd' := resolve_sound hE (natToTree 16) hp
    generalize resolve_head_m (natToTree 16) env (v_right_m (v_right_m tv1)) = dat at hd' h1
    obtain ⟨hc, hret⟩ := and_inv h1
    obtain ⟨hfk, hc1⟩ := and_inv hc
    obtain ⟨hlf, heq⟩ := and_inv hc1
    obtain ⟨ta, tb, rfl, hda, hdb⟩ := v_is_fork_sound hfk hd'
    refine ⟨BLo_of_LoK ?_, go_ret hgo rfl hret hE0 hv'⟩
    rw [show Tree.fork (Tree.stem t_TEq_h) (Tree.fork Tree.leaf (Tree.fork ta tb)) = tEq ta tb from rfl, tyKind_eq]
    exact ⟨v_is_leaf_sound hlf hv', (check_eq_sound hE _ hda hdb).1 (tree_eq_inv _ _ heq)⟩
  rcases selT_cases h with ⟨hws, h1⟩ | ⟨_, h⟩
  · obtain ⟨p, rfl, hp⟩ := is_wait_of_sound hws hT'
    have hd' := resolve_sound hE (natToTree 16) hp
    generalize resolve_head_m (natToTree 16) env (v_right_m (v_right_m tv1)) = dat at hd' h1
    obtain ⟨hfk, hsig⟩ := and_inv h1
    obtain ⟨ta, tb, rfl, hda, hdb⟩ := v_is_fork_sound hfk hd'
    exact chk_sigma_core IH hgo hE hT' rfl hda hdb hv' hsig
  rcases selT_cases h with ⟨hst, h1⟩ | ⟨_, h⟩
  · obtain ⟨inner, rfl, hinner⟩ := v_is_stem_sound hst hT'
    have hi' := resolve_sound hE (natToTree 16) hinner
    generalize resolve_head_m (natToTree 16) env (v_child_m tv1) = iv at hi' h1
    obtain ⟨hfk, h2⟩ := and_inv h1
    obtain ⟨tg, td, rfl, htg, htd⟩ := v_is_fork_sound hfk hi'
    have hd' := resolve_sound hE (natToTree 16) htd
    generalize resolve_head_m (natToTree 16) env (v_right_m iv) = dat at hd' h2
    generalize v_left_m iv = tag at htg h2
    unfold chk_stem_tag_m at h2
    rcases selT_cases h2 with ⟨ht3, h3⟩ | ⟨_, h2⟩
    · have e1 := tree_eq_inv _ _ ht3; subst e1
      have e2 := den_conc_inv htg; subst e2
      obtain ⟨hc, hu⟩ := and_inv h3
      obtain ⟨_, hc1⟩ := and_inv hc
      obtain ⟨hds, hnat⟩ := and_inv hc1
      obtain ⟨dk, rfl⟩ := is_stem_inv hds
      have e3 := den_conc_inv hd'; subst e3
      obtain ⟨lvl, rfl⟩ := TNat_inv hnat
      obtain ⟨hTy, hcont⟩ := chk_univ_core IH hgo hE hv' hu
      refine ⟨BLo_of_LoK ?_, hcont⟩
      rw [show Tree.stem (Tree.fork N3 (natToTree lvl)) = tUniv lvl from rfl, tyKind_univ]
      exact hTy
    rcases selT_cases h2 with ⟨_, hf⟩ | ⟨hnf, h2⟩
    · exact Tree.noConfusion hf
    obtain ⟨ta, tb, rfl, hda, hdb⟩ := v_is_fork_sound (not_false_inv hnf) hd'
    rcases selT_cases h2 with ⟨ht2, h3⟩ | ⟨_, h2⟩
    · have e1 := tree_eq_inv _ _ ht2; subst e1
      have e2 := den_conc_inv htg; subst e2
      obtain ⟨_, hpi⟩ := and_inv h3
      obtain ⟨hf, hcont⟩ := chk_pi_core IH hgo hE hda hdb hv' hpi
      refine ⟨BLo_of_LoK ?_, hcont⟩
      rw [show Tree.stem (Tree.fork N2 (Tree.fork ta tb)) = tPi ta tb from rfl, tyKind_pi]
      exact hf
    obtain ⟨ht4, h3⟩ := and_inv h2
    have e1 := tree_eq_inv _ _ ht4; subst e1
    have e2 := den_conc_inv htg; subst e2
    obtain ⟨_, hw⟩ := and_inv h3
    exact chk_w_core IH hgo hE hT' rfl hda hdb hv' hw
  obtain ⟨hps, hpred⟩ := and_inv h
  exact chk_pred_core IH hgo hE hT' hv' (v_is_pred_shape_sound hps hT') hpred

-- ================================================================
-- Predicate inversion steps (`inv_step`)
-- ================================================================

theorem inv_via {row : Tree} {N0 : Nat} {goM : Tree → Tree} {ρ ρ' : List Tree} {env depth nx mach k : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM) (hx : Ext ρ ρ') (hn : nx = lenT ρ')
    (h : goM (RInv env depth nx mach k) = Tree.leaf) (hE : EnvSat ρ' N0 env)
    (hm : InvSim ρ' mach) : Cont row (N0 + 1) ρ Tree.leaf k :=
  cont_ext hx (cont_le (Nat.le_succ N0) (go_inv IH hgo hn h hE hm))

theorem inv_step_sound {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {fl : Tree}
    {ρ : List Tree} {env depth mach k : Tree}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hm : InvSim ρ mach)
    (h : inv_step_m go goM fl env depth (lenT ρ) mach k = Tree.leaf) :
    Cont row (N0 + 1) ρ Tree.leaf k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  unfold inv_step_m at h
  rw [selT_neg (env_not_pruned hE)] at h
  rcases hm with rfl | ⟨M', hdm, hreach⟩
  · exact go_ret hgo rfl h hE0 (Den.conc Tree.leaf)
  cases hdm with
  | @done v tv hdv =>
    have e : tv = Tree.leaf := reaches_done_inv hreach
    subst e
    have h1 : selT (tree_eq_m (resolve_head_m (natToTree 16) env v) (Tree.stem (Tree.stem Tree.leaf)))
        Tree.leaf (goM (RRet env (lenT ρ) (Tree.stem Tree.leaf) k)) = Tree.leaf := h
    rcases selT_cases h1 with ⟨hf, _⟩ | ⟨_, hret⟩
    · have hrv := resolve_sound hE (natToTree 16) hdv
      rw [tree_eq_inv _ _ hf] at hrv
      exact Tree.noConfusion (den_conc_inv hrv)
    · exact go_ret hgo rfl hret hE0 (Den.conc Tree.leaf)
  | @run f0 x0 st tf tx fs hf0 hx0 hst =>
    have h1 : inv_app_m go goM fl env depth (lenT ρ)
        (resolve_head_m (natToTree 16) env f0) (resolve_head_m (natToTree 16) env x0) st k = Tree.leaf := h
    have hf := resolve_sound hE (natToTree 16) hf0
    have hx := resolve_sound hE (natToTree 16) hx0
    generalize resolve_head_m (natToTree 16) env f0 = f at hf h1
    generalize resolve_head_m (natToTree 16) env x0 = x at hx h1
    unfold inv_app_m at h1
    -- 1. `tree_eq` first arg
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, h1⟩
    · have e := tree_eq_inv _ _ hc; subst e
      have e2 := den_conc_inv hf; subst e2
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hreach
      exact inv_via IH hgo (ext_refl ρ) rfl h2 hE0
        (inv_deliver hst (Den.call (Den.conc t_tree_eq) hx hy) hd)
    -- 2. `tree_eq` second arg
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, h1⟩
    · obtain ⟨hcall, hteq⟩ := and_inv hc
      obtain ⟨p, rfl⟩ := v_is_call_inv hcall
      obtain ⟨f1, a, tf1, ta, rfl, hf1, ha, hev1⟩ := den_call_inv hf
      have e1 := tree_eq_inv _ _ hteq; subst e1
      have e2 := den_conc_inv hf1; subst e2
      have hce := check_eq_sound hE fl ha hx
      have hev_eq : EvalsTo tf tx (tree_eq_m ta tx) := by
        have h1' := tree_eq_l1 ta
        have e3 := evalsTo_det hev1 h1'; subst e3
        exact tree_eq_l2 ta tx
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hreach
      have ey : y = tree_eq_m ta tx := evalsTo_det hy hev_eq; subst ey
      unfold inv_teq_m at h2
      rcases selT_cases h2 with ⟨heq0, h3⟩ | ⟨_, h2⟩
      · have e3 := hce.1 (tree_eq_inv _ _ heq0); subst e3
        rw [tree_eq_refl] at hd
        exact inv_via IH hgo (ext_refl ρ) rfl h3 hE0 (inv_deliver hst (Den.conc Tree.leaf) hd)
      rcases selT_cases h2 with ⟨heq1, h3⟩ | ⟨_, h2⟩
      · have hne := hce.2 (tree_eq_inv _ _ heq1)
        rw [tree_eq_ne hne] at hd
        exact inv_via IH hgo (ext_refl ρ) rfl h3 hE0
          (inv_deliver hst (Den.conc (Tree.stem Tree.leaf)) hd)
      rcases selT_cases h2 with ⟨hnil, hret⟩ | ⟨_, h2⟩
      · have en := is_leaf_inv hnil; subst en
        cases hst
        rw [mDeliver_nil] at hd
        have ea : ta = tx := tree_eq_inv ta tx (reaches_done_inv hd)
        subst ea
        exact go_ret hgo rfl hret (EnvSat.cons (LayerSat.eq ha hx) hE0) (Den.conc Tree.leaf)
      rcases selT_cases h2 with ⟨hcond, hboth⟩ | ⟨_, h2⟩
      · obtain ⟨htag, hfn⟩ := and_inv hcond
        cases hst with
        | nil => exact Tree.noConfusion (tree_eq_inv _ _ htag)
        | to _ _ => exact Tree.noConfusion (tree_eq_inv _ _ htag)
        | s _ _ _ => cases (tree_eq_inv _ _ htag)
        | res hfnD hst' =>
          have efn := tree_eq_inv _ _ hfn; subst efn
          have etfn := den_conc_inv hfnD; subst etfn
          rw [mDeliver_res] at hd
          obtain ⟨h_eq, h_ne⟩ := and_inv hboth
          by_cases hax : ta = tx
          · subst hax
            rw [tree_eq_refl] at hd
            obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hd
            have er : r = t_cond_t := evalsTo_det hr cond_eval_true; subst er
            have hE_eq : EnvSat ρ N0 (selT (v_is_sym_m a)
                (Tree.fork (Tree.fork N1 (Tree.fork (pair_snd_m a) x)) env)
                (selT (v_is_sym_m x)
                  (Tree.fork (Tree.fork N1 (Tree.fork (pair_snd_m x) a)) env)
                  (Tree.fork (Tree.fork N2 (Tree.fork a x)) env))) := by
              refine selT_ind (P := EnvSat ρ N0) (fun hsa => ?_) (fun _ => ?_)
              · obtain ⟨ua, rfl⟩ := v_is_sym_inv hsa
                exact EnvSat.cons (LayerSat.subst (den_sym_inv ha) hx) hE0
              refine selT_ind (P := EnvSat ρ N0) (fun hsx => ?_) (fun _ => ?_)
              · obtain ⟨ux, rfl⟩ := v_is_sym_inv hsx
                exact EnvSat.cons (LayerSat.subst (den_sym_inv hx) ha) hE0
              exact EnvSat.cons (LayerSat.eq ha hx) hE0
            exact inv_via IH hgo (ext_refl ρ) rfl h_eq hE_eq (inv_deliver hst' (Den.conc t_cond_t) hd')
          · rw [tree_eq_ne hax] at hd
            obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hd
            have er : r = t_cond_f := evalsTo_det hr (cond_eval_false (fun e => Tree.noConfusion e))
            subst er
            exact inv_via IH hgo (ext_refl ρ) rfl h_ne hE0 (inv_deliver hst' (Den.conc t_cond_f) hd')
      rcases selT_cases h2 with ⟨hsel, hboth⟩ | ⟨_, hret⟩
      · obtain ⟨htag, hsf⟩ := and_inv hsel
        cases hst with
        | nil => exact Tree.noConfusion (tree_eq_inv _ _ htag)
        | to _ _ => exact Tree.noConfusion (tree_eq_inv _ _ htag)
        | s _ _ _ => cases (tree_eq_inv _ _ htag)
        | res hfnD hst' =>
          obtain ⟨tth, tel, hth, hel, hevT, hevF⟩ := is_sel_fn_sound hsf hfnD
          rw [mDeliver_res] at hd
          obtain ⟨h_eq, h_ne⟩ := and_inv hboth
          by_cases hax : ta = tx
          · subst hax
            rw [tree_eq_refl] at hd
            obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hd
            have er : r = tth := evalsTo_det hr hevT; subst er
            have hE_eq : EnvSat ρ N0 (selT (v_is_sym_m a)
                (Tree.fork (Tree.fork N1 (Tree.fork (pair_snd_m a) x)) env)
                (selT (v_is_sym_m x)
                  (Tree.fork (Tree.fork N1 (Tree.fork (pair_snd_m x) a)) env)
                  (Tree.fork (Tree.fork N2 (Tree.fork a x)) env))) := by
              refine selT_ind (P := EnvSat ρ N0) (fun hsa => ?_) (fun _ => ?_)
              · obtain ⟨ua, rfl⟩ := v_is_sym_inv hsa
                exact EnvSat.cons (LayerSat.subst (den_sym_inv ha) hx) hE0
              refine selT_ind (P := EnvSat ρ N0) (fun hsx => ?_) (fun _ => ?_)
              · obtain ⟨ux, rfl⟩ := v_is_sym_inv hsx
                exact EnvSat.cons (LayerSat.subst (den_sym_inv hx) ha) hE0
              exact EnvSat.cons (LayerSat.eq ha hx) hE0
            exact inv_via IH hgo (ext_refl ρ) rfl h_eq hE_eq (inv_deliver hst' hth hd')
          · rw [tree_eq_ne hax] at hd
            obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hd
            have er : r = tel := evalsTo_det hr (hevF _ (fun e => Tree.noConfusion e)); subst er
            exact inv_via IH hgo (ext_refl ρ) rfl h_ne hE0 (inv_deliver hst' hel hd')
      · exact go_ret hgo rfl hret hE0 (Den.conc Tree.leaf)
    -- 3. Recursive predicate self-call `P(v_sym(w))`
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, h1⟩
    · obtain ⟨hsym, _⟩ := and_inv hc
      obtain ⟨w, rfl⟩ := v_is_sym_inv hsym
      have hw := den_sym_inv hx
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hreach
      unfold inv_rec_pred_m at h2
      rcases selT_cases h2 with ⟨hnil, hret⟩ | ⟨_, h2⟩
      · have en := is_leaf_inv hnil; subst en
        cases hst
        rw [mDeliver_nil] at hd
        have ey : y = Tree.leaf := reaches_done_inv hd; subst ey
        exact go_ret hgo rfl hret (EnvSat.cons (LayerSat.pred hw hf hy) hE0) (Den.conc Tree.leaf)
      rcases selT_cases h2 with ⟨hcond, hboth⟩ | ⟨_, h2⟩
      · obtain ⟨htag, hfn⟩ := and_inv hcond
        cases hst with
        | nil => exact Tree.noConfusion (tree_eq_inv _ _ htag)
        | to _ _ => exact Tree.noConfusion (tree_eq_inv _ _ htag)
        | s _ _ _ => cases (tree_eq_inv _ _ htag)
        | res hfnD hst' =>
          have efn := tree_eq_inv _ _ hfn; subst efn
          have etfn := den_conc_inv hfnD; subst etfn
          rw [mDeliver_res] at hd
          obtain ⟨h_t, h_f⟩ := and_inv hboth
          by_cases hyl : y = Tree.leaf
          · subst hyl
            obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hd
            have er : r = t_cond_t := evalsTo_det hr cond_eval_true; subst er
            exact inv_via IH hgo (ext_refl ρ) rfl h_t
              (EnvSat.cons (LayerSat.pred hw hf hy) hE0) (inv_deliver hst' (Den.conc t_cond_t) hd')
          · obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hd
            have er : r = t_cond_f := evalsTo_det hr (cond_eval_false hyl); subst er
            exact inv_via IH hgo (ext_refl ρ) rfl h_f hE0 (inv_deliver hst' (Den.conc t_cond_f) hd')
      rcases selT_cases h2 with ⟨hsel, hboth⟩ | ⟨_, hret⟩
      · obtain ⟨htag, hsf⟩ := and_inv hsel
        cases hst with
        | nil => exact Tree.noConfusion (tree_eq_inv _ _ htag)
        | to _ _ => exact Tree.noConfusion (tree_eq_inv _ _ htag)
        | s _ _ _ => cases (tree_eq_inv _ _ htag)
        | res hfnD hst' =>
          obtain ⟨tth, tel, hth, hel, hevT, hevF⟩ := is_sel_fn_sound hsf hfnD
          rw [mDeliver_res] at hd
          obtain ⟨h_t, h_f⟩ := and_inv hboth
          by_cases hyl : y = Tree.leaf
          · subst hyl
            obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hd
            have er : r = tth := evalsTo_det hr hevT; subst er
            exact inv_via IH hgo (ext_refl ρ) rfl h_t
              (EnvSat.cons (LayerSat.pred hw hf hy) hE0) (inv_deliver hst' hth hd')
          · obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hd
            have er : r = tel := evalsTo_det hr (hevF y hyl); subst er
            exact inv_via IH hgo (ext_refl ρ) rfl h_f hE0 (inv_deliver hst' hel hd')
      · exact go_ret hgo rfl hret hE0 (Den.conc Tree.leaf)
    -- 4. Leaf / Stem / Fork rules
    rcases selT_cases h1 with ⟨hlf, h2⟩ | ⟨_, h1⟩
    · have e := v_is_leaf_sound hlf hf; subst e
      exact inv_via IH hgo (ext_refl ρ) rfl h2 hE0
        (inv_deliver hst (den_v_stem hx) (reaches_run_leaf_inv hreach))
    rcases selT_cases h1 with ⟨hstf, h2⟩ | ⟨_, h1⟩
    · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound hstf hf
      exact inv_via IH hgo (ext_refl ρ) rfl h2 hE0
        (inv_deliver hst (den_v_fork hc hx) (reaches_run_stem_inv hreach))
    rcases selT_cases h1 with ⟨hfk, h2⟩ | ⟨_, hret⟩
    · obtain ⟨ta, tb, rfl, ha, hb⟩ := v_is_fork_sound hfk hf
      unfold inv_fork_m at h2
      rcases selT_cases h2 with ⟨haL, h3⟩ | ⟨_, h2⟩
      · have e := v_is_leaf_sound haL ha; subst e
        exact inv_via IH hgo (ext_refl ρ) rfl h3 hE0
          (inv_deliver hst hb (reaches_run_fork_inv hreach))
      rcases selT_cases h2 with ⟨haS, h3⟩ | ⟨_, h2⟩
      · obtain ⟨tc, rfl, hc⟩ := v_is_stem_sound haS ha
        exact inv_via IH hgo (ext_refl ρ) rfl h3 hE0 (inv_s_mach hc hb hx hst hreach)
      rcases selT_cases h2 with ⟨haF, h3⟩ | ⟨_, hret2⟩
      · obtain ⟨tl, ts, rfl, hl, hs⟩ := v_is_fork_sound haF ha
        unfold inv_tri_m at h3
        rcases selT_cases h3 with ⟨hid, h4⟩ | ⟨_, h3⟩
        · have e1 := tree_eq_inv _ _ hid; subst e1
          have e2 := den_conc_inv hf
          have hri : Reaches (mDeliver tx fs) tTrue := by
            rw [e2] at hreach
            have ⟨y, hy, hd⟩ := reaches_evals_inv hreach
            have ey : y = tx := evalsTo_det hy (evals_I tx); subst ey; exact hd
          exact inv_via IH hgo (ext_refl ρ) rfl h4 hE0 (inv_deliver hst hx hri)
        rcases selT_cases h3 with ⟨hxL, h4⟩ | ⟨_, h3⟩
        · have e := v_is_leaf_sound hxL hx; subst e
          exact inv_via IH hgo (ext_refl ρ) rfl h4 hE0
            (inv_deliver hst hl (reaches_run_fork_inv hreach))
        rcases selT_cases h3 with ⟨hxS, h4⟩ | ⟨_, h3⟩
        · obtain ⟨tc, rfl, hc⟩ := v_is_stem_sound hxS hx
          exact inv_via IH hgo (ext_refl ρ) rfl h4 hE0
            (Or.inr ⟨_, DenMach.run hs hc hst, reaches_run_fork_inv hreach⟩)
        rcases selT_cases h3 with ⟨hxF, h4⟩ | ⟨_, h3⟩
        · obtain ⟨tu, tw, rfl, hu, hw⟩ := v_is_fork_sound hxF hx
          exact inv_via IH hgo (ext_refl ρ) rfl h4 hE0
            (Or.inr ⟨_, DenMach.run hb hu (DenStack.to hw hst), reaches_run_fork_inv hreach⟩)
        rcases selT_cases h3 with ⟨hc, h4⟩ | ⟨_, hret3⟩
        · obtain ⟨hsym, _⟩ := and_inv hc
          obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
          have hu := den_sym_inv hx
          unfold inv_split_m at h4
          obtain ⟨h_l, h_sf⟩ := and_inv h4
          obtain ⟨h_s, h_f⟩ := and_inv h_sf
          cases tx with
          | leaf =>
            exact inv_via IH hgo (ext_refl ρ) rfl h_l
              (EnvSat.cons (LayerSat.subst hu (Den.conc Tree.leaf)) hE0)
              (inv_deliver hst hl (reaches_run_fork_inv hreach))
          | stem tx1 =>
            have hx' : Ext ρ (ρ ++ [tx1]) := ext_app _ _
            have hs1 : symAt (ρ ++ [tx1]) (lenT ρ) = some tx1 := symAt_len ρ tx1 []
            exact inv_via IH hgo hx' (lenT_snoc ρ tx1).symm h_s
              (EnvSat.cons (LayerSat.subst (symAt_ext hx' hu) (Den.stemv (Den.sym hs1))) (envSat_ext hx' hE0))
              (Or.inr ⟨_, DenMach.run (den_ext hx' hs) (Den.sym hs1) (denStack_ext hx' hst),
                reaches_run_fork_inv hreach⟩)
          | fork tx1 tx2 =>
            have hx' : Ext ρ (ρ ++ [tx1, tx2]) := ext_app _ _
            have hs1 : symAt (ρ ++ [tx1, tx2]) (lenT ρ) = some tx1 := symAt_len ρ tx1 [tx2]
            have hs2 : symAt (ρ ++ [tx1, tx2]) (Tree.fork Tree.leaf (lenT ρ)) = some tx2 := symAt_len1 ρ tx1 tx2 []
            exact inv_via IH hgo hx' (lenT_snoc2 ρ tx1 tx2).symm h_f
              (EnvSat.cons (LayerSat.subst (symAt_ext hx' hu) (den_v_fork (Den.sym hs1) (Den.sym hs2)))
                (envSat_ext hx' hE0))
              (Or.inr ⟨_, DenMach.run (den_ext hx' hb) (Den.sym hs1)
                (DenStack.to (Den.sym hs2) (denStack_ext hx' hst)), reaches_run_fork_inv hreach⟩)
        · exact go_ret hgo rfl hret3 hE0 (Den.conc Tree.leaf)
      · exact go_ret hgo rfl hret2 hE0 (Den.conc Tree.leaf)
    · exact go_ret hgo rfl hret hE0 (Den.conc Tree.leaf)

-- ================================================================
-- Run steps (`run_step`)
-- ================================================================

theorem run_call_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth f A F x st k tf TA TF tx : Tree} {fs : List Frame}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE0 : EnvSat ρ N0 env)
    (hf : Den ρ f tf) (hA : Den ρ A TA) (hF : Den ρ F TF) (hx : Den ρ x tx) (hst : DenStack ρ st fs)
    (hcall : BLo (N0 + 1) TA tx → ∀ B, EvalsTo TF tx B → ∃ y, EvalsTo tf tx y ∧ BUp N0 B y)
    (h : run_call_m go goM env depth (lenT ρ) f A F x st k = Tree.leaf) :
    ∃ t, Reaches (Machine.run tf tx fs) t ∧ Cont row (N0 + 1) ρ t k := by
  have IH0 : Below row N0 := below_le IH (Nat.le_succ N0)
  unfold run_call_m at h
  rcases selT_cases h with ⟨hmemo, hrun⟩ | ⟨_, hchk⟩
  · obtain ⟨u, hu⟩ := is_stem_inv hmemo
    rw [hu] at hrun
    obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE0 hu
    obtain ⟨f0, x0, u0, tf0, tx0, tu, rfl, hf0, hx0, hu0, hev⟩ := layer_inv9 hl e1
    have ef : f0 = f := (Tree.fork.inj e2).1; subst ef
    have ex : x0 = x := (Tree.fork.inj e2).2; subst ex
    have eu : u0 = u := e3; subst eu
    have etf : tf0 = tf := den_det hf0 hf; subst etf
    have etx : tx0 = tx := den_det hx0 hx; subst etx
    exact run_via IH hgo (ext_refl ρ) rfl hrun hE0 (sim_deliver hst (Den.sym hu0))
      (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev hr)
  · obtain ⟨hlo, hc⟩ := go_chk IH hgo rfl hchk hE0 hA hx
    obtain ⟨B, hB, hc2⟩ := cont_KRun IH0 hc (sim_den (DenMach.run hF hx DenStack.nil))
    obtain ⟨y, hy, hup⟩ := hcall hlo B hB
    obtain ⟨t, hr, hc3⟩ := cont_KRes IH0 hc2 hf hx hst hy hup
    exact ⟨t, reaches_of_evalsTo _ _ _ _ _ hy hr, cont_le (Nat.le_succ N0) hc3⟩

theorem run_split_pred_core {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {ρ : List Tree}
    {env depth P l s b u st k tP tl ts tb tx : Tree} {fs : List Frame}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hP : Den ρ P tP) (hu : symAt ρ u = some tx)
    (hev : EvalsTo tP tx tTrue)
    (hl : Den ρ l tl) (hs : Den ρ s ts) (hb : Den ρ b tb) (hst : DenStack ρ st fs)
    (h : run_split_pred_m go goM env depth (lenT ρ) P l s b u st k = Tree.leaf) :
    ∃ t, Reaches (Machine.run (Tree.fork (Tree.fork tl ts) tb) tx fs) t ∧ Cont row (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  have IH0 : Below row N0 := below_le IH (Nat.le_succ N0)
  unfold run_split_pred_m inv_branch_m at h
  obtain ⟨h_l, h_sf⟩ := and_inv h
  obtain ⟨h_s, h_f⟩ := and_inv h_sf
  cases tx with
  | leaf =>
    have hE' := EnvSat.cons (LayerSat.subst hu (Den.conc Tree.leaf)) hE0
    have hc := go_inv IH hgo rfl h_l hE'
      (Or.inr ⟨_, DenMach.run hP (Den.conc Tree.leaf) DenStack.nil, hev⟩)
    obtain ⟨t, hr, hc2⟩ := cont_KRun IH0 hc (sim_deliver hst hl)
    exact ⟨t, reaches_run_fork hr, cont_le (Nat.le_succ N0) hc2⟩
  | stem tx1 =>
    have hx' : Ext ρ (ρ ++ [tx1]) := ext_app _ _
    have hs1 : symAt (ρ ++ [tx1]) (lenT ρ) = some tx1 := symAt_len ρ tx1 []
    have hE' := EnvSat.cons (LayerSat.subst (symAt_ext hx' hu) (Den.stemv (Den.sym hs1))) (envSat_ext hx' hE0)
    have hc := go_inv IH hgo (lenT_snoc ρ tx1).symm h_s hE'
      (Or.inr ⟨_, DenMach.run (den_ext hx' hP) (Den.stemv (Den.sym hs1)) DenStack.nil, hev⟩)
    obtain ⟨t, hr, hc2⟩ := cont_KRun IH0 hc
      (sim_den (DenMach.run (den_ext hx' hs) (Den.sym hs1) (denStack_ext hx' hst)))
    exact ⟨t, reaches_run_fork hr, cont_ext hx' (cont_le (Nat.le_succ N0) hc2)⟩
  | fork tx1 tx2 =>
    have hx' : Ext ρ (ρ ++ [tx1, tx2]) := ext_app _ _
    have hs1 : symAt (ρ ++ [tx1, tx2]) (lenT ρ) = some tx1 := symAt_len ρ tx1 [tx2]
    have hs2 : symAt (ρ ++ [tx1, tx2]) (Tree.fork Tree.leaf (lenT ρ)) = some tx2 := symAt_len1 ρ tx1 tx2 []
    have hE' := EnvSat.cons
      (LayerSat.subst (symAt_ext hx' hu) (den_v_fork (Den.sym hs1) (Den.sym hs2)))
      (envSat_ext hx' hE0)
    have hc := go_inv IH hgo (lenT_snoc2 ρ tx1 tx2).symm h_f hE'
      (Or.inr ⟨_, DenMach.run (den_ext hx' hP) (den_v_fork (Den.sym hs1) (Den.sym hs2)) DenStack.nil, hev⟩)
    obtain ⟨t, hr, hc2⟩ := cont_KRun IH0 hc
      (sim_den (DenMach.run (den_ext hx' hb) (Den.sym hs1)
        (DenStack.to (Den.sym hs2) (denStack_ext hx' hst))))
    exact ⟨t, reaches_run_fork hr, cont_ext hx' (cont_le (Nat.le_succ N0) hc2)⟩

theorem run_step_sound {row : Tree} {N0 : Nat} {go : Tree} {goM : Tree → Tree} {fl : Tree}
    {ρ : List Tree} {env depth mach k : Tree} {M : Machine}
    (IH : Below row (N0 + 1)) (hgo : StepOk row N0 goM)
    (hE : EnvSat ρ (N0 + 1) env) (hm : Sim ρ mach M)
    (h : run_step_m go goM row fl env depth (lenT ρ) mach k = Tree.leaf) :
    ∃ t, Reaches M t ∧ Cont row (N0 + 1) ρ t k := by
  have hE0 := envSat_le (Nat.le_succ N0) hE
  have IH0 : Below row N0 := below_le IH (Nat.le_succ N0)
  obtain ⟨M', hdm, hred⟩ := hm
  suffices ∃ t, Reaches M' t ∧ Cont row (N0 + 1) ρ t k by
    obtain ⟨t, hr, hc⟩ := this; exact ⟨t, hred t hr, hc⟩
  unfold run_step_m at h
  rw [selT_neg (env_not_pruned hE)] at h
  cases hdm with
  | @done v t hv =>
    exact ⟨t, ⟨0, rfl⟩, go_ret hgo rfl h hE0 hv⟩
  | @run f0 x0 st tf tx fs hf0 hx0 hst =>
    have h1 : run_app_m go goM row fl env depth (lenT ρ)
        (resolve_head_m (natToTree 16) env f0) (resolve_head_m (natToTree 16) env x0) st k = Tree.leaf := h
    have hf := resolve_sound hE (natToTree 16) hf0
    have hx := resolve_sound hE (natToTree 16) hx0
    generalize resolve_head_m (natToTree 16) env f0 = f at hf h1
    generalize resolve_head_m (natToTree 16) env x0 = x at hx h1
    unfold run_app_m at h1
    -- 1. `tree_eq` first arg
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, h1⟩
    · have e := tree_eq_inv _ _ hc; subst e
      have e2 := den_conc_inv hf; subst e2
      exact run_via IH hgo (ext_refl ρ) rfl h2 hE0
        (sim_deliver hst (Den.call (Den.conc t_tree_eq) hx (tree_eq_l1 tx)))
        (fun r hr => reaches_of_evalsTo _ _ _ _ _ (tree_eq_l1 tx) hr)
    -- 2. `tree_eq` second arg
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, h1⟩
    · obtain ⟨hcall, hteq⟩ := and_inv hc
      obtain ⟨p, rfl⟩ := v_is_call_inv hcall
      obtain ⟨f1, a, tf1, ta, rfl, hf1, ha, hev1⟩ := den_call_inv hf
      have e1 := tree_eq_inv _ _ hteq; subst e1
      have e2 := den_conc_inv hf1; subst e2
      have hce := check_eq_sound hE fl ha hx
      have hev_eq : EvalsTo tf tx (tree_eq_m ta tx) := by
        have e3 := evalsTo_det hev1 (tree_eq_l1 ta); subst e3
        exact tree_eq_l2 ta tx
      unfold run_teq_m at h2
      rcases selT_cases h2 with ⟨h0, h3⟩ | ⟨_, h2⟩
      · have e3 := hce.1 (tree_eq_inv _ _ h0); subst e3
        rw [tree_eq_refl] at hev_eq
        exact run_via IH hgo (ext_refl ρ) rfl h3 hE0 (sim_deliver hst (Den.conc Tree.leaf))
          (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev_eq hr)
      rcases selT_cases h2 with ⟨h1', h3⟩ | ⟨_, h2⟩
      · have hne := hce.2 (tree_eq_inv _ _ h1')
        rw [tree_eq_ne hne] at hev_eq
        exact run_via IH hgo (ext_refl ρ) rfl h3 hE0
          (sim_deliver hst (Den.conc (Tree.stem Tree.leaf)))
          (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev_eq hr)
      obtain ⟨_, hboth⟩ := and_inv h2
      obtain ⟨hbr1, hbr2⟩ := and_inv hboth
      cases decEq ta tx with
      | isTrue heq =>
        subst heq
        rw [tree_eq_refl] at hev_eq
        exact run_via IH hgo (ext_refl ρ) rfl hbr1 (assume_eq_pair_sound hE0 ha hx)
          (sim_deliver hst (Den.conc Tree.leaf))
          (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev_eq hr)
      | isFalse hne =>
        rw [tree_eq_ne hne] at hev_eq
        exact run_via IH hgo (ext_refl ρ) rfl hbr2
          (EnvSat.cons (LayerSat.neq (resolve_sound hE0 (natToTree 16) ha) (resolve_sound hE0 (natToTree 16) hx) hne) hE0)
          (sim_deliver hst (Den.conc (Tree.stem Tree.leaf)))
          (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev_eq hr)
    -- 3. `LPred(x, f)` fast path
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, h1⟩
    · obtain ⟨hsym, hpair⟩ := and_inv hc
      obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
      obtain ⟨l, hl, e1, e2, e3⟩ := has_pair_sat hE hpair
      obtain ⟨u0, P0, t0, tP0, rfl, hu0, hP0, hev⟩ := layer_inv3 hl e1
      have eu : u0 = u := e2; subst eu
      have eP : P0 = f := e3; subst eP
      have et : t0 = tx := Option.some.inj (hu0.symm.trans (den_sym_inv hx)); subst et
      have etP : tP0 = tf := den_det hP0 hf; subst etP
      exact run_via IH hgo (ext_refl ρ) rfl h2 hE0 (sim_deliver hst (Den.conc Tree.leaf))
        (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev hr)
    -- 4. `LRec` recursive call
    rcases selT_cases h1 with ⟨hrec_c, h2⟩ | ⟨_, h1⟩
    · obtain ⟨_, hrec⟩ := and_inv hrec_c
      obtain ⟨info, hinfo⟩ := is_stem_inv hrec
      rw [hinfo] at h2
      obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hinfo
      obtain ⟨f0, A, F, orig, tf0, TA, TF, to, rfl, hf0, hA, hF, ho, hrecP⟩ := layer_inv6 hl e1
      have ef : f0 = f := e2; subst ef
      have einfo : Tree.fork (Tree.fork A F) orig = info := e3; subst einfo
      have etf : tf0 = tf := den_det hf0 hf; subst etf
      unfold run_rec_m at h2
      obtain ⟨hsub, hcall⟩ := and_inv h2
      have hss := strict_subterm_sound (deep_sound hE (natToTree 16) hx) (deep_sound hE (natToTree 16) ho) hsub
      exact run_call_core IH hgo hE0 hf hA hF hx hst (fun ha B hB =>
        let ⟨y, hy, hup⟩ := hrecP tx hss ha B hB; ⟨y, hy, BUp_le (Nat.le_succ N0) _ _ hup⟩) hcall
    -- 4b. `LWRec` W-structural recursive call
    rcases selT_cases h1 with ⟨hwrec_c, h2⟩ | ⟨_, h1⟩
    · obtain ⟨_, hwrec⟩ := and_inv hwrec_c
      obtain ⟨_, h2⟩ := and_inv h2
      obtain ⟨info, hinfo⟩ := is_stem_inv hwrec
      rw [hinfo] at h2
      obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hinfo
      obtain ⟨f0, A, F, orig, B0, _, _, _, _, _, _, rfl, _, _, _, _, _, _, _⟩ := layer_inv13 hl e1
      have ef : f0 = f := e2; subst ef
      have einfo : Tree.fork (Tree.fork A F) (Tree.fork orig B0) = info := e3; subst einfo
      obtain ⟨tf0, TA, TF, to, TB0, N_rec, _, hf0, hA, hF, ho, hB0, hrecP, hdesc⟩ := w_rec_desc_sound hE hinfo
      have etf : tf0 = tf := den_det hf0 hf; subst etf
      unfold run_w_rec_m at h2
      obtain ⟨hcond, hcall⟩ := and_inv h2
      obtain ⟨hxsym, hwdesc⟩ := and_inv hcond
      obtain ⟨cx, rfl⟩ := v_is_sym_inv hxsym
      have hwd := hdesc cx tx (den_sym_inv hx) hwdesc
      exact run_call_core IH hgo hE0 hf hA hF hx hst (fun ha B hB =>
        let ⟨y, hy, hup⟩ := hrecP tx hwd ha B hB; ⟨y, hy, BUp_le (Nat.le_succ N0) _ _ hup⟩) hcall
    -- 5. `b_as` cut
    rcases selT_cases h1 with ⟨hcut, h2⟩ | ⟨_, h1⟩
    · unfold is_cut_m at hcut
      obtain ⟨c1, hcut⟩ := and_inv hcut
      obtain ⟨c2, hcut⟩ := and_inv hcut
      obtain ⟨c3, c4⟩ := and_inv hcut
      obtain ⟨tl, tr, rfl, hl, hr⟩ := v_is_fork_sound c1 hf
      obtain ⟨c0, rfl, hc0⟩ := v_is_stem_sound c2 hl
      have e3 := tree_eq_inv _ _ c3; rw [e3] at hc0
      have e4 := den_conc_inv hc0; subst e4
      obtain ⟨tp, rfl, hp⟩ := v_k_shaped_sound c4 hr
      unfold run_cut_m at h2
      rcases selT_cases h2 with ⟨hconc, h3⟩ | ⟨_, h2⟩
      · obtain ⟨cp, hcp⟩ := is_stem_inv hconc
        rw [hcp] at hp h3
        have ep := den_conc_inv hp; subst ep
        unfold run_cut_conc_m at h3
        rcases selT_cases h3 with ⟨hpi, h4⟩ | ⟨_, h4⟩
        · obtain ⟨hstT, hpi⟩ := and_inv hpi
          obtain ⟨hfk1, hpi⟩ := and_inv hpi
          obtain ⟨htag2, hfk2⟩ := and_inv hpi
          obtain ⟨cT_in, hcT⟩ := is_stem_inv hstT
          have hcT' : pair_fst_m tp = Tree.stem cT_in := hcT
          obtain ⟨tg, dt, hdt⟩ := is_fork_inv hfk1
          have hdt' : cT_in = Tree.fork tg dt := by
            have h1 : pair_fst_m (pair_fst_m tp) = Tree.fork tg dt := hdt
            rw [hcT'] at h1; exact h1
          obtain ⟨cA, cF, hcAF⟩ := is_fork_inv hfk2
          have e_tg : tg = N2 := by
            have h1 : tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m tp))) N2 = Tree.leaf := htag2
            rw [hcT'] at h1
            change tree_eq_m (pair_fst_m cT_in) N2 = Tree.leaf at h1
            rw [hdt'] at h1
            exact tree_eq_inv _ _ h1
          have hcAF' : dt = Tree.fork cA cF := by
            have h1 : pair_snd_m (pair_fst_m (pair_fst_m tp)) = Tree.fork cA cF := hcAF
            rw [hcT'] at h1
            change pair_snd_m cT_in = Tree.fork cA cF at h1
            rw [hdt'] at h1
            exact h1
          have hcT_eq : pair_fst_m tp = tPi cA cF := by
            rw [hcT', hdt', e_tg, hcAF']; rfl
          have hA_eq : pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp))) = cA := by
            rw [hcT_eq]; rfl
          have hF_eq : pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp))) = cF := by
            rw [hcT_eq]; rfl
          rcases selT_cases h4 with ⟨hpair, hcached⟩ | ⟨_, h4⟩
          · change env_has_pair_m env N5 (Tree.stem (pair_snd_m tp))
              (Tree.fork (Tree.stem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                (Tree.stem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))) = Tree.leaf at hpair
            change selT (v_is_sym_m x)
              (run_call_m go goM env depth (lenT ρ) (Tree.stem (pair_snd_m tp))
                (Tree.stem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                (Tree.stem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp))))) x st k)
              (goM (RRun env depth (lenT ρ) (Tree.fork N1 (Tree.fork (Tree.stem (pair_snd_m tp)) (Tree.fork x st))) k)) = Tree.leaf at hcached
            rw [hA_eq, hF_eq] at hpair hcached
            rcases selT_cases hcached with ⟨_, hcall⟩ | ⟨_, hrun⟩
            · obtain ⟨l, hl, e1, e2, e3⟩ := has_pair_sat hE hpair
              obtain ⟨A, F, TA, TF, ep, hA, hF, hpiP⟩ := layer_inv5_val hl e1 e2 (Den.conc _)
              rw [ep] at e3
              injection e3 with eA eF
              subst eA; subst eF
              obtain ⟨t, hr, hc⟩ := run_call_core IH hgo hE0 (Den.conc _) hA hF hx hst (fun ha B hB =>
                let ⟨y, hy, hup⟩ := hpiP tx ha B hB; ⟨y, hy, BUp_le (Nat.le_succ N0) _ _ hup⟩) hcall
              exact ⟨t, cut_reaches hr, hc⟩
            · exact run_via IH hgo (ext_refl ρ) rfl hrun hE0
                (sim_den (DenMach.run (Den.conc _) hx hst)) (fun r hr => cut_reaches hr)
          · obtain ⟨hchk, h5⟩ := and_inv h4
            have hchk' : goM (RChk Tree.leaf depth (lenT []) (Tree.stem (pair_fst_m tp)) (Tree.stem (pair_snd_m tp)) Tree.leaf) = Tree.leaf := hchk
            obtain ⟨hlo, _⟩ := go_chk IH hgo rfl hchk' EnvSat.nil (Den.conc _) (Den.conc _)
            have hup : BUp (N0 + 1) (pair_fst_m tp) (pair_snd_m tp) := BLo_BUp _ _ _ hlo
            have hupPi := BUp_upK hup
            rw [hcT_eq, tyKind_pi] at hupPi
            have hupPi' : ∀ a, BLo N0 cA a → ∀ B, EvalsTo cF a B → ∃ y, EvalsTo (pair_snd_m tp) a y ∧ BUp N0 B y :=
              hupPi
            change selT (v_is_sym_m x)
              (run_call_m go goM
                (Tree.fork (Tree.fork N5 (Tree.fork (Tree.stem (pair_snd_m tp))
                  (Tree.fork (Tree.stem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                    (Tree.stem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))))) env)
                depth (lenT ρ) (Tree.stem (pair_snd_m tp))
                (Tree.stem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                (Tree.stem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp))))) x st k)
              (goM (RRun
                (Tree.fork (Tree.fork N5 (Tree.fork (Tree.stem (pair_snd_m tp))
                  (Tree.fork (Tree.stem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                    (Tree.stem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))))) env)
                depth (lenT ρ) (Tree.fork N1 (Tree.fork (Tree.stem (pair_snd_m tp)) (Tree.fork x st))) k)) = Tree.leaf at h5
            rw [hA_eq, hF_eq] at h5
            have hE2 : EnvSat ρ N0
                (Tree.fork (Tree.fork N5 (Tree.fork (Tree.stem (pair_snd_m tp))
                  (Tree.fork (Tree.stem cA) (Tree.stem cF)))) env) :=
              EnvSat.cons (LayerSat.pi_conc (Den.conc cA) (Den.conc cF) hupPi') hE0
            rcases selT_cases h5 with ⟨_, hcall⟩ | ⟨_, hrun⟩
            · have hcallPi : BLo (N0 + 1) cA tx → ∀ B, EvalsTo cF tx B →
                  ∃ y, EvalsTo (pair_snd_m tp) tx y ∧ BUp N0 B y := by
                intro ha B hB
                rw [hcT_eq, BLo_succ, tyKind_pi] at hlo
                rcases hlo with hloK | ⟨k, P, hTy, hcf⟩
                · obtain ⟨B', y, hB', hy, hlo'⟩ := hloK tx (BUp_le (Nat.le_succ N0) _ _ (BLo_BUp _ _ _ ha))
                  have eB : B' = B := evalsTo_det hB' hB; subst eB
                  exact ⟨y, hy, BLo_BUp _ _ _ hlo'⟩
                · have hup2 := BUp_upK ((bridge (N0 + 2) hTy _).2 hcf)
                  rw [tyKind_pi] at hup2
                  obtain ⟨y, hy, hup'⟩ := hup2 tx ha B hB
                  exact ⟨y, hy, BUp_le (Nat.le_succ N0) _ _ hup'⟩
              obtain ⟨t, hr, hc⟩ := run_call_core IH hgo hE2 (Den.conc _) (Den.conc cA) (Den.conc cF) hx hst hcallPi hcall
              exact ⟨t, cut_reaches hr, hc⟩
            · exact run_via IH hgo (ext_refl ρ) rfl hrun hE2
                (sim_den (DenMach.run (Den.conc _) hx hst)) (fun r hr => cut_reaches hr)
        · obtain ⟨hchk, h5⟩ := and_inv h4
          have hchk' : goM (RChk Tree.leaf depth (lenT []) (Tree.stem (pair_fst_m tp)) (Tree.stem (pair_snd_m tp)) Tree.leaf) = Tree.leaf := hchk
          obtain ⟨hlo, _⟩ := go_chk IH hgo rfl hchk' EnvSat.nil (Den.conc _) (Den.conc _)
          have hup : BUp (N0 + 1) (pair_fst_m tp) (pair_snd_m tp) := BLo_BUp _ _ _ hlo
          have hx' : Ext ρ (ρ ++ [pair_snd_m tp]) := ext_app _ _
          have hs : symAt (ρ ++ [pair_snd_m tp]) (lenT ρ) = some (pair_snd_m tp) := symAt_len ρ _ []
          have hE' := assume_sound (envSat_ext hx' hE0) hs (Den.conc _) hup
          exact run_via IH hgo hx' (lenT_snoc ρ _).symm h5 hE'
            (sim_den (DenMach.run (Den.sym hs) (den_ext hx' hx) (denStack_ext hx' hst)))
            (fun r hr => cut_reaches hr)
      · obtain ⟨hfk, h3⟩ := and_inv h2
        obtain ⟨_, t2, rfl, _, hr2⟩ := v_is_fork_sound hfk hp
        exact run_via IH hgo (ext_refl ρ) rfl h3 hE0
          (sim_den (DenMach.run hr2 hx hst)) (fun r hr => cut_reaches hr)
    -- 6. Symbol head `LWF` or `LPi`
    rcases selT_cases h1 with ⟨hsym, h2⟩ | ⟨_, h1⟩
    · obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
      have hu := den_sym_inv hf
      rcases selT_cases h2 with ⟨hwfh, h3⟩ | ⟨_, h3⟩
      · obtain ⟨_, h3⟩ := and_inv h3
        obtain ⟨d, hd⟩ := is_stem_inv hwfh
        rw [hd] at h3
        obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hd
        obtain ⟨u2, parent, B1, A, B, t2, tu, TB1, TA, TB, rfl, hu2, hpar, hB1, hA, hB, ⟨v1, htu, hFB⟩, htot, hch⟩ :=
          layer_inv14 hl e1
        have eu : u2 = u := e2; subst eu
        have ed : Tree.fork parent (Tree.fork B1 (Tree.fork A B)) = d := e3; subst ed
        have et2 : t2 = tf := Option.some.inj (hu2.symm.trans hu); subst et2
        unfold run_w_call_m at h3
        rcases selT_cases h3 with ⟨hmemo, hrun⟩ | ⟨_, h3⟩
        · obtain ⟨um, hum⟩ := is_stem_inv hmemo
          rw [hum] at hrun
          obtain ⟨lm, hlm, em1, em2, em3⟩ := lookup_tagged_sat hE0 hum
          obtain ⟨f0, x0, u0, tf0, tx0, tum, rfl, hf0, hx0, hu0, hev⟩ := layer_inv9 hlm em1
          have ef : f0 = Tree.fork N2 u2 := (Tree.fork.inj em2).1; subst ef
          have ex : x0 = x := (Tree.fork.inj em2).2; subst ex
          have eum : u0 = um := em3; subst eum
          have etf0 : tf0 = t2 := den_det hf0 hf; subst etf0
          have etx0 : tx0 = tx := den_det hx0 hx; subst etx0
          exact run_via IH hgo (ext_refl ρ) rfl hrun hE0 (sim_deliver hst (Den.sym hu0))
            (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev hr)
        · obtain ⟨hchk, hrun⟩ := and_inv h3
          obtain ⟨hlo, _⟩ := go_chk IH hgo rfl hchk hE0 hB1 hx
          obtain ⟨y, hy⟩ := htot tx hlo
          have hwy : WUp (BLo (N0 + 1)) (BUp (N0 + 1)) TA TB y := hch tx y hlo hy
          have hx' : Ext ρ (ρ ++ [y]) := ext_app _ _
          have hsy : symAt (ρ ++ [y]) (lenT ρ) = some y := symAt_len ρ y []
          have hE1 : EnvSat (ρ ++ [y]) (N0 + 1)
              (Tree.fork (Tree.fork N11 (Tree.fork (lenT ρ) (Tree.fork A B))) env) :=
            EnvSat.cons (LayerSat.w hsy (den_ext hx' hA) (den_ext hx' hB) hwy) (envSat_ext hx' hE)
          have hstep : WStep (BLo (N0 + 1)) TB y tu := by
            rw [htu]; exact WStep.child hFB hlo hy
          have hE2 : EnvSat (ρ ++ [y]) N0
              (Tree.fork (Tree.fork N12 (Tree.fork (lenT ρ) (Tree.fork parent B))) _) :=
            EnvSat.cons_wsub (Nat.le_succ N0) hsy (symAt_ext hx' hpar) (den_ext hx' hB) hstep hE1
          have hE3 : EnvSat (ρ ++ [y]) N0 _ :=
            EnvSat.cons (LayerSat.memo (den_ext hx' hf) (den_ext hx' hx) hsy hy) hE2
          exact run_via IH hgo hx' (lenT_snoc ρ y).symm hrun hE3
            (sim_deliver (denStack_ext hx' hst) (Den.sym hsy))
            (fun r hr => reaches_of_evalsTo _ _ _ _ _ hy hr)
      · obtain ⟨_, h3⟩ := and_inv h3
        unfold run_sym_m at h3
        obtain ⟨hstL, hcall⟩ := and_inv h3
        obtain ⟨p, hp⟩ := is_stem_inv hstL
        rw [hp] at hcall
        obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hp
        obtain ⟨A, F, TA, TF, ep, hA, hF, hpiP⟩ := layer_inv5_sym hl e1 e2 hu
        rw [ep] at e3; subst e3
        exact run_call_core IH hgo hE0 hf hA hF hx hst (fun ha B hB =>
          let ⟨y, hy, hup⟩ := hpiP tx ha B hB; ⟨y, hy, BUp_le (Nat.le_succ N0) _ _ hup⟩) hcall
    -- 7. Verified concrete `LPi` on symbol arg
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, h1⟩
    · obtain ⟨_, hstL⟩ := and_inv hc
      obtain ⟨_, h2⟩ := and_inv h2
      unfold run_sym_m at h2
      obtain ⟨_, hcall⟩ := and_inv h2
      obtain ⟨p, hp⟩ := is_stem_inv hstL
      rw [hp] at hcall
      obtain ⟨l, hl, e1, e2, e3⟩ := lookup_tagged_sat hE hp
      obtain ⟨A, F, TA, TF, ep, hA, hF, hpiP⟩ := layer_inv5_val hl e1 e2 hf
      rw [ep] at e3; subst e3
      exact run_call_core IH hgo hE0 hf hA hF hx hst (fun ha B hB =>
        let ⟨y, hy, hup⟩ := hpiP tx ha B hB; ⟨y, hy, BUp_le (Nat.le_succ N0) _ _ hup⟩) hcall
    -- 8. Leaf / Stem / Fork rules
    rcases selT_cases h1 with ⟨hlf, h2⟩ | ⟨_, h1⟩
    · have e := v_is_leaf_sound hlf hf; subst e
      exact run_via IH hgo (ext_refl ρ) rfl h2 hE0 (sim_deliver hst (den_v_stem hx))
        (fun r hr => reaches_run_leaf hr)
    rcases selT_cases h1 with ⟨hstf, h2⟩ | ⟨_, h1⟩
    · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound hstf hf
      exact run_via IH hgo (ext_refl ρ) rfl h2 hE0 (sim_deliver hst (den_v_fork hc hx))
        (fun r hr => reaches_run_stem hr)
    obtain ⟨hfk, h2⟩ := and_inv h1
    obtain ⟨ta, tb, rfl, ha, hb⟩ := v_is_fork_sound hfk hf
    unfold run_fork_m at h2
    rcases selT_cases h2 with ⟨haL, h3⟩ | ⟨_, h2⟩
    · have e := v_is_leaf_sound haL ha; subst e
      exact run_via IH hgo (ext_refl ρ) rfl h3 hE0 (sim_deliver hst hb) (fun r hr => reaches_run_fork hr)
    rcases selT_cases h2 with ⟨haS, h3⟩ | ⟨_, h2⟩
    · obtain ⟨tc, rfl, hc⟩ := v_is_stem_sound haS ha
      exact run_via IH hgo (ext_refl ρ) rfl h3 hE0 (sim_s_mach hc hb hx hst) (fun _ hr => hr)
    obtain ⟨haF, h3⟩ := and_inv h2
    obtain ⟨tl, ts, rfl, hl, hs⟩ := v_is_fork_sound haF ha
    unfold run_tri_m at h3
    rcases selT_cases h3 with ⟨hid, h4⟩ | ⟨_, h3⟩
    · have e1 := tree_eq_inv _ _ hid; subst e1
      have e2 := den_conc_inv hf
      exact run_via IH hgo (ext_refl ρ) rfl h4 hE0 (sim_deliver hst hx) (fun r hr => by
        rw [e2]; exact reaches_of_evalsTo _ _ _ _ _ (evals_I tx) hr)
    rcases selT_cases h3 with ⟨hxL, h4⟩ | ⟨_, h3⟩
    · have e := v_is_leaf_sound hxL hx; subst e
      exact run_via IH hgo (ext_refl ρ) rfl h4 hE0 (sim_deliver hst hl) (fun r hr => reaches_run_fork hr)
    rcases selT_cases h3 with ⟨hxS, h4⟩ | ⟨_, h3⟩
    · obtain ⟨tc, rfl, hc⟩ := v_is_stem_sound hxS hx
      exact run_via IH hgo (ext_refl ρ) rfl h4 hE0
        (sim_den (DenMach.run hs hc hst)) (fun r hr => reaches_run_fork hr)
    rcases selT_cases h3 with ⟨hxF, h4⟩ | ⟨_, h3⟩
    · obtain ⟨tu, tw, rfl, hu, hw⟩ := v_is_fork_sound hxF hx
      exact run_via IH hgo (ext_refl ρ) rfl h4 hE0
        (sim_den (DenMach.run hb hu (DenStack.to hw hst))) (fun r hr => reaches_run_fork hr)
    obtain ⟨hc, h4⟩ := and_inv h3
    obtain ⟨hsym, _⟩ := and_inv hc
    obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
    have hu := den_sym_inv hx
    unfold run_split_m at h4
    rcases selT_cases h4 with ⟨_, hfalse⟩ | ⟨_, h4⟩
    · exact Tree.noConfusion hfalse
    rcases selT_cases h4 with ⟨hsig, h5⟩ | ⟨_, h4⟩
    · obtain ⟨v1, v2, rfl, hc2⟩ := split_core IH hgo hE hu (Den.conc Tree.leaf) h5
      have hx' : Ext ρ (ρ ++ [v1, v2]) := ext_app _ _
      have hs1 : symAt (ρ ++ [v1, v2]) (lenT ρ) = some v1 := symAt_len ρ v1 [v2]
      have hs2 : symAt (ρ ++ [v1, v2]) (Tree.fork Tree.leaf (lenT ρ)) = some v2 := symAt_len1 ρ v1 v2 []
      obtain ⟨t, hr, hc3⟩ := cont_KRun IH0 hc2
        (sim_den (DenMach.run (den_ext hx' hb) (Den.sym hs1)
          (DenStack.to (Den.sym hs2) (denStack_ext hx' hst))))
      exact ⟨t, reaches_run_fork hr, cont_ext hx' (cont_le (Nat.le_succ N0) hc3)⟩
    rcases selT_cases h4 with ⟨hw, h5⟩ | ⟨_, h4⟩
    · obtain ⟨_, h5⟩ := and_inv h5
      obtain ⟨v1, v2, rfl, hc2⟩ := split_w_core IH hgo hE hu (Den.conc Tree.leaf) h5
      have hx' : Ext ρ (ρ ++ [v1, v2]) := ext_app _ _
      have hs1 : symAt (ρ ++ [v1, v2]) (lenT ρ) = some v1 := symAt_len ρ v1 [v2]
      have hs2 : symAt (ρ ++ [v1, v2]) (Tree.fork Tree.leaf (lenT ρ)) = some v2 := symAt_len1 ρ v1 v2 []
      obtain ⟨t, hr, hc3⟩ := cont_KRun IH0 hc2
        (sim_den (DenMach.run (den_ext hx' hb) (Den.sym hs1)
          (DenStack.to (Den.sym hs2) (denStack_ext hx' hst))))
      exact ⟨t, reaches_run_fork hr, cont_ext hx' (cont_le (Nat.le_succ N0) hc3)⟩
    rcases selT_cases h4 with ⟨hpred, h5⟩ | ⟨_, h5⟩
    · obtain ⟨P, hP⟩ := is_stem_inv hpred
      rw [hP] at h5
      obtain ⟨l0, hl0, e1, e2, e3⟩ := lookup_tagged_sat hE hP
      obtain ⟨u0, P0, t0, tP0, rfl, hu0, hP0, hev⟩ := layer_inv3 hl0 e1
      have eu : u0 = u := e2; subst eu
      have eP : P0 = P := e3; subst eP
      have et : t0 = tx := Option.some.inj (hu0.symm.trans hu); subst et
      exact run_split_pred_core IH hgo hE hP0 hu hev hl hs hb hst h5
    · unfold run_split_tree_m at h5
      obtain ⟨h_l, h_sf⟩ := and_inv h5
      obtain ⟨h_s, h_f⟩ := and_inv h_sf
      cases tx with
      | leaf =>
        exact run_via IH hgo (ext_refl ρ) rfl h_l
          (EnvSat.cons (LayerSat.subst hu (Den.conc Tree.leaf)) hE0)
          (sim_deliver hst hl) (fun r hr => reaches_run_fork hr)
      | stem tx1 =>
        have hx' : Ext ρ (ρ ++ [tx1]) := ext_app _ _
        have hs1 : symAt (ρ ++ [tx1]) (lenT ρ) = some tx1 := symAt_len ρ tx1 []
        exact run_via IH hgo hx' (lenT_snoc ρ tx1).symm h_s
          (EnvSat.cons (LayerSat.subst (symAt_ext hx' hu) (Den.stemv (Den.sym hs1))) (envSat_ext hx' hE0))
          (sim_den (DenMach.run (den_ext hx' hs) (Den.sym hs1) (denStack_ext hx' hst)))
          (fun r hr => reaches_run_fork hr)
      | fork tx1 tx2 =>
        have hx' : Ext ρ (ρ ++ [tx1, tx2]) := ext_app _ _
        have hs1 : symAt (ρ ++ [tx1, tx2]) (lenT ρ) = some tx1 := symAt_len ρ tx1 [tx2]
        have hs2 : symAt (ρ ++ [tx1, tx2]) (Tree.fork Tree.leaf (lenT ρ)) = some tx2 := symAt_len1 ρ tx1 tx2 []
        exact run_via IH hgo hx' (lenT_snoc2 ρ tx1 tx2).symm h_f
          (EnvSat.cons (LayerSat.subst (symAt_ext hx' hu) (den_v_fork (Den.sym hs1) (Den.sym hs2)))
            (envSat_ext hx' hE0))
          (sim_den (DenMach.run (den_ext hx' hb) (Den.sym hs1)
            (DenStack.to (Den.sym hs2) (denStack_ext hx' hst))))
          (fun r hr => reaches_run_fork hr)

-- ================================================================
-- Main fuel induction & top-level engine soundness
-- ================================================================

theorem step_all (row : Tree) (N : Nat) (IH : Below row N) : RunS row N ∧ ChkS row N ∧ InvS row N := by
  refine ⟨?_, ?_, ?_⟩
  · intro ρ env depth nx mach k M hn hok hE hm
    obtain ⟨N0, go, goM, fl, hlt, hgo, hs⟩ := okAt_inv hok
    subst hn
    have hE1 := envSat_le (Nat.succ_le_of_lt hlt) hE
    obtain ⟨t, hr, hc⟩ := run_step_sound (below_le IH (Nat.succ_le_of_lt hlt)) hgo hE1 hm hs
    exact ⟨t, hr, cont_le (Nat.succ_le_of_lt hlt) hc⟩
  · intro ρ env depth nx tv v k T t hn hok hE hT hv
    obtain ⟨N0, go, goM, fl, hlt, hgo, hs⟩ := okAt_inv hok
    subst hn
    have hE1 := envSat_le (Nat.succ_le_of_lt hlt) hE
    obtain ⟨hlo, hc⟩ := chk_step_sound (below_le IH (Nat.succ_le_of_lt hlt)) hgo hE1 hT hv hs
    exact ⟨BLo_le (Nat.succ_le_succ (Nat.succ_le_of_lt hlt)) _ _ hlo, cont_le (Nat.succ_le_of_lt hlt) hc⟩
  · intro ρ env depth nx mach k hn hok hE hm
    obtain ⟨N0, go, goM, fl, hlt, hgo, hs⟩ := okAt_inv hok
    subst hn
    have hE1 := envSat_le (Nat.succ_le_of_lt hlt) hE
    exact cont_le (Nat.succ_le_of_lt hlt)
      (inv_step_sound (below_le IH (Nat.succ_le_of_lt hlt)) hgo hE1 hm hs)

theorem below_all (row : Tree) : ∀ N, Below row N := by
  intro N
  induction N with
  | zero => intro n hn; exact absurd hn (Nat.not_lt_zero n)
  | succ N ih =>
    intro n hn
    rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ hn) with hlt | heq
    · exact ih n hlt
    · subst heq; exact step_all row n ih

theorem engine_check_row_sound {row depth fuel T v : Tree}
    (h : b_check_row_m row depth fuel T v = Tree.leaf) :
    BLo (flen fuel + 1) T v :=
  ((below_all row (flen fuel + 1) (flen fuel) (Nat.lt_succ_self _)).2.1
    [] Tree.leaf depth Tree.leaf (Tree.stem T) (Tree.stem v) Tree.leaf T v rfl
    ⟨fuel, Nat.le_refl _, h⟩ EnvSat.nil (Den.conc T) (Den.conc v)).1

theorem engine_check_sound {depth fuel T v : Tree}
    (h : b_check_m depth fuel T v = Tree.leaf) :
    BLo (flen fuel + 1) T v := by
  have hrow : b_check_row_m (Tree.fork Tree.leaf N1) depth fuel T v = Tree.leaf := by
    cases fuel with
    | leaf => exact Tree.noConfusion h
    | stem xs => exact h
    | fork xl xr => exact h
  exact engine_check_row_sound hrow

-- ================================================================
-- Effect-row monotonicity (`RowLe r1 r2 → b_engine r1 ⊆ b_engine r2`)
-- ================================================================

theorem selT_mono {c a1 a2 b1 b2 : Tree}
    (ha : a1 = Tree.leaf → a2 = Tree.leaf) (hb : b1 = Tree.leaf → b2 = Tree.leaf)
    (h : selT c a1 b1 = Tree.leaf) : selT c a2 b2 = Tree.leaf := by
  cases c with
  | leaf => exact ha h
  | stem _ => exact hb h
  | fork _ _ => exact hb h

theorem and_mono {a1 a2 b1 b2 : Tree}
    (ha : a1 = Tree.leaf → a2 = Tree.leaf) (hb : b1 = Tree.leaf → b2 = Tree.leaf)
    (h : selT a1 b1 (Tree.stem Tree.leaf) = Tree.leaf) :
    selT a2 b2 (Tree.stem Tree.leaf) = Tree.leaf := by
  obtain ⟨h1, h2⟩ := and_inv h
  rw [ha h1]; exact hb h2

theorem or_mono {a1 a2 b1 b2 : Tree}
    (ha : a1 = Tree.leaf → a2 = Tree.leaf) (hb : b1 = Tree.leaf → b2 = Tree.leaf)
    (h : selT a1 Tree.leaf b1 = Tree.leaf) :
    selT a2 Tree.leaf b2 = Tree.leaf := by
  rcases or_inv h with h1 | h2
  · rw [ha h1]; rfl
  · cases a2 <;> first | rfl | exact hb h2

theorem row_gate_mono {c1 c2 b1 b2 : Tree}
    (hc : c1 = Tree.leaf → c2 = Tree.leaf) (hb : b1 = Tree.leaf → b2 = Tree.leaf)
    (h : selT c1 b1 (Tree.stem Tree.leaf) = Tree.leaf) :
    selT c2 b2 (Tree.stem Tree.leaf) = Tree.leaf :=
  and_mono hc hb h

theorem tFst_eq_pair_fst (t : Tree) : tFst t = pair_fst_m t := by cases t <;> rfl
theorem tSnd_eq_pair_snd (t : Tree) : tSnd t = pair_snd_m t := by cases t <;> rfl

theorem b_step_mono {go1 go2 : Tree} {goM1 goM2 : Tree → Tree} {r1 r2 fl tag a : Tree}
    (hgo : ∀ req, goM1 req = Tree.leaf → goM2 req = Tree.leaf)
    (hr : RowLe r1 r2)
    (h : b_step_m go1 goM1 r1 fl tag a = Tree.leaf) :
    b_step_m go2 goM2 r2 fl tag a = Tree.leaf := by
  obtain ⟨hpi, huniv, hw⟩ := hr
  rw [tFst_eq_pair_fst, tFst_eq_pair_fst] at hpi
  rw [tFst_eq_pair_fst, tSnd_eq_pair_snd, tFst_eq_pair_fst, tSnd_eq_pair_snd] at huniv
  rw [tSnd_eq_pair_snd, tSnd_eq_pair_snd, tSnd_eq_pair_snd, tSnd_eq_pair_snd] at hw
  unfold b_step_m at h ⊢
  refine selT_mono (fun h0 => ?_) (selT_mono (fun h1 => ?_) (selT_mono (fun h2 => ?_) (selT_mono (fun h3 => ?_) (fun hf => hf)))) h
  · -- run_step
    unfold run_step_m at h0 ⊢
    refine selT_mono id (selT_mono (hgo _) (fun ha => ?_)) h0
    unfold run_app_m at ha ⊢
    refine selT_mono (hgo _) (selT_mono (fun ht => ?_) (selT_mono (hgo _) (selT_mono (fun hr1 => ?_)
      (selT_mono (row_gate_mono hw (fun hwr => ?_)) (selT_mono (fun hcut => ?_)
      (selT_mono (fun hsym => ?_) (selT_mono (row_gate_mono hpi (fun hs => ?_))
      (selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (fun hfk => ?_) id)))))))))) ha
    · unfold run_teq_m at ht ⊢
      exact selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (and_mono (hgo _) (hgo _)) id)) ht
    · unfold run_rec_m at hr1 ⊢
      refine selT_mono (fun hc => ?_) id hr1
      unfold run_call_m at hc ⊢; exact selT_mono (hgo _) (hgo _) hc
    · unfold run_w_rec_m at hwr ⊢
      refine selT_mono (fun hc => ?_) id hwr
      unfold run_call_m at hc ⊢; exact selT_mono (hgo _) (hgo _) hc
    · unfold run_cut_m at hcut ⊢
      refine selT_mono (fun hcc => ?_) (selT_mono (hgo _) id) hcut
      unfold run_cut_conc_m at hcc ⊢
      exact selT_mono
        (selT_mono
          (selT_mono (fun hc => by unfold run_call_m at hc ⊢; exact selT_mono (hgo _) (hgo _) hc) (hgo _))
          (and_mono (hgo _) (selT_mono (fun hc => by unfold run_call_m at hc ⊢; exact selT_mono (hgo _) (hgo _) hc) (hgo _))))
        (and_mono (hgo _) (hgo _)) hcc
    · refine selT_mono (row_gate_mono hw (fun hwc => ?_)) (row_gate_mono hpi (fun hs => ?_)) hsym
      · unfold run_w_call_m at hwc ⊢
        exact selT_mono (hgo _) (and_mono (hgo _) (hgo _)) hwc
      · unfold run_sym_m at hs ⊢
        exact selT_mono (fun hc => by unfold run_call_m at hc ⊢; exact selT_mono (hgo _) (hgo _) hc) id hs
    · unfold run_sym_m at hs ⊢
      exact selT_mono (fun hc => by unfold run_call_m at hc ⊢; exact selT_mono (hgo _) (hgo _) hc) id hs
    · unfold run_fork_m at hfk ⊢
      refine selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (fun htri => ?_) id)) hfk
      unfold run_tri_m at htri ⊢
      refine selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (fun hsp => ?_) id)))) htri
      unfold run_split_m at hsp ⊢
      refine selT_mono id (selT_mono (fun hss => by unfold split_sigma_m at hss ⊢; exact selT_mono (hgo _) id hss)
        (selT_mono (row_gate_mono hw (fun hsw => by unfold split_w_m at hsw ⊢; exact selT_mono (hgo _) id hsw))
        (selT_mono (fun hsp2 => by unfold run_split_pred_m inv_branch_m at hsp2 ⊢; exact and_mono (hgo _) (and_mono (hgo _) (hgo _)) hsp2)
          (fun hst2 => by unfold run_split_tree_m at hst2 ⊢; exact and_mono (hgo _) (and_mono (hgo _) (hgo _)) hst2)))) hsp
  · -- chk_step
    unfold chk_step_m at h1 ⊢
    refine selT_mono id (fun hty => ?_) h1
    unfold chk_ty_m at hty ⊢
    refine selT_mono (and_mono (and_mono huniv id) (hgo _))
      (selT_mono (selT_mono (hgo _) id)
      (selT_mono (selT_mono (fun hcs => by
        unfold chk_sigma_m split_sigma_m at hcs ⊢
        exact selT_mono (hgo _) (selT_mono (selT_mono (hgo _) id) id) hcs) id)
      (selT_mono (selT_mono (fun hst => ?_) id)
      (selT_mono (fun hcp => by
        unfold chk_pred_m at hcp ⊢
        exact selT_mono (hgo _) (selT_mono id (selT_mono (hgo _) (hgo _))) hcp) id)))) hty
    unfold chk_stem_tag_m at hst ⊢
    refine selT_mono (and_mono (and_mono huniv id) (fun hu => ?_))
      (selT_mono id (selT_mono (row_gate_mono hpi (fun hpi2 => by
        unfold chk_pi_m at hpi2 ⊢; exact and_mono (hgo _) (hgo _) hpi2))
      (selT_mono (row_gate_mono hw (fun hcw => by
        unfold chk_w_m at hcw ⊢
        exact selT_mono (hgo _) (selT_mono (selT_mono (and_mono (or_mono (hgo _) (or_mono (hgo _) (hgo _))) (hgo _)) id) id) hcw)) id))) hst
    unfold chk_univ_m at hu ⊢
    refine selT_mono (selT_mono (hgo _) id)
      (selT_mono (selT_mono (hgo _) id)
      (selT_mono (selT_mono (fun huf => by
        unfold chk_univ_fam_m at huf ⊢
        exact and_mono (hgo _) (selT_mono (hgo _) (and_mono (hgo _) (hgo _))) huf) id)
      (selT_mono (selT_mono (fun hus => ?_) id) (selT_mono (hgo _) id)))) hu
    unfold chk_univ_stem_m at hus ⊢
    exact selT_mono (and_mono (and_mono huniv id) (hgo _))
      (selT_mono id (selT_mono (row_gate_mono hpi (fun huf => by
        unfold chk_univ_fam_m at huf ⊢
        exact and_mono (hgo _) (selT_mono (hgo _) (and_mono (hgo _) (hgo _))) huf))
      (selT_mono (row_gate_mono hw (fun huf => by
        unfold chk_univ_fam_m at huf ⊢
        exact and_mono (hgo _) (selT_mono (hgo _) (and_mono (hgo _) (hgo _))) huf)) id))) hus
  · -- ret_step
    unfold ret_step_m at h2 ⊢
    refine selT_mono id (fun hrf => ?_) h2
    unfold ret_frame_m at hrf ⊢
    exact selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (hgo _)
      (selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (selT_mono (hgo _) id)
      (selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (hgo _) id))))))))) hrf
  · -- inv_step
    unfold inv_step_m at h3 ⊢
    refine selT_mono id (selT_mono (selT_mono id (hgo _)) (selT_mono (fun hia => ?_) (hgo _))) h3
    unfold inv_app_m at hia ⊢
    refine selT_mono (hgo _) (selT_mono (fun hit => ?_) (selT_mono (fun hir => ?_)
      (selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (fun hif => ?_) (hgo _)))))) hia
    · unfold inv_teq_m at hit ⊢
      exact selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (hgo _)
        (selT_mono (and_mono (hgo _) (hgo _)) (selT_mono (and_mono (hgo _) (hgo _)) (hgo _))))) hit
    · unfold inv_rec_pred_m at hir ⊢
      exact selT_mono (hgo _) (selT_mono (and_mono (hgo _) (hgo _)) (selT_mono (and_mono (hgo _) (hgo _)) (hgo _))) hir
    · unfold inv_fork_m at hif ⊢
      refine selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (fun hit2 => ?_) (hgo _))) hif
      unfold inv_tri_m at hit2 ⊢
      exact selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (hgo _) (selT_mono (hgo _)
        (selT_mono (fun his => by unfold inv_split_m at his ⊢; exact and_mono (hgo _) (and_mono (hgo _) (hgo _)) his) (hgo _))))) hit2

theorem b_engine_mono {r1 r2 : Tree} (hr : RowLe r1 r2) :
    ∀ (fuel req : Tree), b_engine_m r1 fuel req = Tree.leaf → b_engine_m r2 fuel req = Tree.leaf := by
  intro fuel
  induction fuel with
  | leaf => intro req h; exact h
  | stem xs ih => intro req h; exact b_step_mono ih hr h
  | fork _ xr _ ihr => intro req h; exact b_step_mono ihr hr h

theorem b_check_row_mono {r1 r2 depth fuel T v : Tree} (hr : RowLe r1 r2)
    (h : b_check_row_m r1 depth fuel T v = Tree.leaf) :
    b_check_row_m r2 depth fuel T v = Tree.leaf :=
  b_engine_mono hr fuel _ h

end DispCore
