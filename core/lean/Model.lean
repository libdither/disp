/-
  Disp Blessed Core (`B`): what the checker's helper functions mean (Lean 4)
  =========================================================================
  Works on the host functions of `KernelLift.lean` (the `*_m` models), never on trees.
-/
import Tree
import KernelTree
import Lift
import KernelLift
import Spec
import Sem

namespace DispCore
open KernelTree KernelLift

set_option maxRecDepth 100000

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
local notation "N15" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))))))))

-- ================================================================
-- Booleans, selection, `Nat`, `nat_lt`, `tree_eq`
-- ================================================================

theorem selT_cases {c a b r : Tree} (h : selT c a b = r) :
    (c = Tree.leaf ∧ a = r) ∨ (c ≠ Tree.leaf ∧ b = r) := by
  cases c with
  | leaf => exact Or.inl ⟨rfl, h⟩
  | stem _ => exact Or.inr ⟨fun e => Tree.noConfusion e, h⟩
  | fork _ _ => exact Or.inr ⟨fun e => Tree.noConfusion e, h⟩

theorem selT_pos {c a b : Tree} (h : c = Tree.leaf) : selT c a b = a := by
  subst h; rfl

theorem selT_neg {c a b : Tree} (h : c ≠ Tree.leaf) : selT c a b = b := by
  cases c with
  | leaf => exact absurd rfl h
  | stem _ => rfl
  | fork _ _ => rfl

theorem selT_ind {P : Tree → Prop} {c a b : Tree}
    (h1 : c = Tree.leaf → P a) (h2 : c ≠ Tree.leaf → P b) : P (selT c a b) := by
  cases c with
  | leaf => exact h1 rfl
  | stem _ => exact h2 (fun e => Tree.noConfusion e)
  | fork _ _ => exact h2 (fun e => Tree.noConfusion e)

theorem and_inv {c x : Tree} (h : selT c x (Tree.stem Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ x = Tree.leaf := by
  cases c with
  | leaf => exact ⟨rfl, h⟩
  | stem _ => exact Tree.noConfusion h
  | fork _ _ => exact Tree.noConfusion h

theorem or_inv {c x : Tree} (h : selT c Tree.leaf x = Tree.leaf) :
    c = Tree.leaf ∨ x = Tree.leaf := by
  cases c with
  | leaf => exact Or.inl rfl
  | stem _ => exact Or.inr h
  | fork _ _ => exact Or.inr h

theorem not_inv {c : Tree} (h : selT c (Tree.stem Tree.leaf) Tree.leaf = Tree.leaf) :
    c ≠ Tree.leaf := by
  cases c with
  | leaf => exact Tree.noConfusion h
  | stem _ => exact fun e => Tree.noConfusion e
  | fork _ _ => exact fun e => Tree.noConfusion e

theorem not_false_inv {c : Tree} (h : selT c (Tree.stem Tree.leaf) Tree.leaf ≠ Tree.leaf) :
    c = Tree.leaf := by
  cases c with
  | leaf => rfl
  | stem _ => exact absurd rfl h
  | fork _ _ => exact absurd rfl h

theorem is_leaf_inv {v : Tree} (h : is_leaf_m v = Tree.leaf) : v = Tree.leaf := by
  cases v with
  | leaf => rfl
  | stem _ => exact Tree.noConfusion h
  | fork _ _ => exact Tree.noConfusion h

theorem is_stem_inv {v : Tree} (h : is_stem_m v = Tree.leaf) : ∃ c, v = Tree.stem c := by
  cases v with
  | leaf => exact Tree.noConfusion h
  | stem c => exact ⟨c, rfl⟩
  | fork _ _ => exact Tree.noConfusion h

theorem is_fork_inv {v : Tree} (h : is_fork_m v = Tree.leaf) : ∃ a b, v = Tree.fork a b := by
  cases v with
  | leaf => exact Tree.noConfusion h
  | stem _ => exact Tree.noConfusion h
  | fork a b => exact ⟨a, b, rfl⟩

theorem Nat_inv : ∀ {v : Tree}, Nat_m v = Tree.leaf → ∃ n : Nat, v = natToTree n := by
  intro v
  induction v with
  | leaf => intro _; exact ⟨0, rfl⟩
  | stem _ => intro h; exact Tree.noConfusion h
  | fork l r _ ihr =>
    intro h
    obtain ⟨hl, hr⟩ := and_inv (c := is_leaf_m l) (x := Nat_m r) h
    have el := is_leaf_inv hl
    subst el
    obtain ⟨n, rfl⟩ := ihr hr
    exact ⟨n + 1, rfl⟩

theorem nat_lt_sound : ∀ {a b : Nat},
    nat_lt_m (natToTree a) (natToTree b) = Tree.leaf → a < b := by
  intro a
  induction a with
  | zero =>
    intro b h
    cases b with
    | zero => exact Tree.noConfusion h
    | succ b => exact Nat.zero_lt_succ b
  | succ a ih =>
    intro b h
    cases b with
    | zero => exact Tree.noConfusion h
    | succ b => exact Nat.succ_lt_succ (ih h)

theorem nat_not_lt_le : ∀ {a b : Nat},
    nat_lt_m (natToTree a) (natToTree b) ≠ Tree.leaf → b ≤ a := by
  intro a
  induction a with
  | zero =>
    intro b h
    cases b with
    | zero => exact Nat.le_refl 0
    | succ b => exact absurd rfl h
  | succ a ih =>
    intro b h
    cases b with
    | zero => exact Nat.zero_le _
    | succ b => exact Nat.succ_le_succ (ih h)

theorem tree_eq_refl : ∀ a, tree_eq_m a a = Tree.leaf := by
  intro a
  induction a with
  | leaf => rfl
  | stem xs ih => exact ih
  | fork xl xr ihl ihr =>
    show selT (tree_eq_m xl xl) (tree_eq_m xr xr) (Tree.stem Tree.leaf) = Tree.leaf
    rw [ihl, ihr]; rfl

theorem tree_eq_inv : ∀ a b, tree_eq_m a b = Tree.leaf → a = b := by
  intro a
  induction a with
  | leaf => intro b h; exact (is_leaf_inv h).symm
  | stem xs ih =>
    intro b h
    cases b with
    | leaf => exact Tree.noConfusion h
    | stem c => rw [ih c h]
    | fork _ _ => exact Tree.noConfusion h
  | fork xl xr ihl ihr =>
    intro b h
    cases b with
    | leaf => exact Tree.noConfusion h
    | stem _ => exact Tree.noConfusion h
    | fork u w =>
      obtain ⟨h1, h2⟩ := and_inv (c := tree_eq_m xl u) (x := tree_eq_m xr w) h
      rw [ihl u h1, ihr w h2]

theorem tree_eq_bool : ∀ a b, tree_eq_m a b = Tree.leaf ∨ tree_eq_m a b = Tree.stem Tree.leaf := by
  intro a
  induction a with
  | leaf =>
    intro b; cases b <;> first | exact Or.inl rfl | exact Or.inr rfl
  | stem xs ih =>
    intro b
    cases b with
    | stem c => exact ih c
    | _ => exact Or.inr rfl
  | fork xl xr ihl ihr =>
    intro b
    cases b with
    | fork u w =>
      show selT (tree_eq_m xl u) (tree_eq_m xr w) (Tree.stem Tree.leaf) = Tree.leaf ∨
        selT (tree_eq_m xl u) (tree_eq_m xr w) (Tree.stem Tree.leaf) = Tree.stem Tree.leaf
      rcases ihl u with h | h
      · rw [h]; exact ihr w
      · rw [h]; exact Or.inr rfl
    | _ => exact Or.inr rfl

theorem tree_eq_ne {a b : Tree} (h : a ≠ b) : tree_eq_m a b = Tree.stem Tree.leaf := by
  rcases tree_eq_bool a b with h1 | h1
  · exact absurd (tree_eq_inv a b h1) h
  · exact h1

-- ================================================================
-- Groundings and denotation of symbolic values
-- ================================================================

def symAt : List Tree → Tree → Option Tree
  | [], _ => none
  | a :: r, u =>
    match u with
    | Tree.leaf => some a
    | Tree.fork Tree.leaf u' => symAt r u'
    | _ => none

def lenT : List Tree → Tree
  | [] => Tree.leaf
  | _ :: r => Tree.fork Tree.leaf (lenT r)

theorem symAt_not_stem : ∀ (ρ : List Tree) (c t : Tree), symAt ρ (Tree.stem c) ≠ some t := by
  intro ρ c t h
  cases ρ with
  | nil => cases h
  | cons _ _ => cases h

theorem symAt_append : ∀ (ρ : List Tree) (u : Tree) (e : List Tree) (t : Tree),
    symAt ρ u = some t → symAt (ρ ++ e) u = some t := by
  intro ρ
  induction ρ with
  | nil => intro u e t h; cases h
  | cons a r ih =>
    intro u e t h
    cases u with
    | leaf => exact h
    | stem _ => cases h
    | fork x u' =>
      cases x with
      | leaf => exact ih u' e t h
      | stem _ => cases h
      | fork _ _ => cases h

theorem symAt_len : ∀ (ρ : List Tree) (a : Tree) (e : List Tree),
    symAt (ρ ++ a :: e) (lenT ρ) = some a := by
  intro ρ
  induction ρ with
  | nil => intro a e; rfl
  | cons _ r ih => intro a e; exact ih a e

theorem symAt_len1 : ∀ (ρ : List Tree) (a b : Tree) (e : List Tree),
    symAt (ρ ++ a :: b :: e) (Tree.fork Tree.leaf (lenT ρ)) = some b := by
  intro ρ
  induction ρ with
  | nil => intro a b e; rfl
  | cons _ r ih => intro a b e; exact ih a b e

theorem lenT_snoc : ∀ (ρ : List Tree) (a : Tree),
    lenT (ρ ++ [a]) = Tree.fork Tree.leaf (lenT ρ) := by
  intro ρ
  induction ρ with
  | nil => intro a; rfl
  | cons _ r ih => intro a; show Tree.fork Tree.leaf (lenT (r ++ [a])) = _; rw [ih]; rfl

theorem lenT_snoc2 : ∀ (ρ : List Tree) (a b : Tree),
    lenT (ρ ++ [a, b]) = Tree.fork Tree.leaf (Tree.fork Tree.leaf (lenT ρ)) := by
  intro ρ
  induction ρ with
  | nil => intro a b; rfl
  | cons _ r ih => intro a b; show Tree.fork Tree.leaf (lenT (r ++ [a, b])) = _; rw [ih]; rfl

def Ext (ρ ρ' : List Tree) : Prop := ∃ e, ρ' = ρ ++ e

theorem ext_refl (ρ : List Tree) : Ext ρ ρ := ⟨[], (List.append_nil ρ).symm⟩
theorem ext_app (ρ e : List Tree) : Ext ρ (ρ ++ e) := ⟨e, rfl⟩
theorem ext_trans {ρ1 ρ2 ρ3 : List Tree} (h1 : Ext ρ1 ρ2) (h2 : Ext ρ2 ρ3) : Ext ρ1 ρ3 := by
  obtain ⟨e1, rfl⟩ := h1
  obtain ⟨e2, rfl⟩ := h2
  exact ⟨e1 ++ e2, List.append_assoc _ _ _⟩

theorem symAt_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {u t : Tree}
    (h : symAt ρ u = some t) : symAt ρ' u = some t := by
  obtain ⟨e, rfl⟩ := he
  exact symAt_append _ _ _ _ h

inductive Den (ρ : List Tree) : Tree → Tree → Prop where
  | conc (t : Tree) : Den ρ (Tree.stem t) t
  | stemv {c t : Tree} : Den ρ c t → Den ρ (Tree.fork Tree.leaf c) (Tree.stem t)
  | forkv {l r a b : Tree} : Den ρ l a → Den ρ r b →
      Den ρ (Tree.fork N1 (Tree.fork l r)) (Tree.fork a b)
  | sym {u t : Tree} : symAt ρ u = some t → Den ρ (Tree.fork N2 u) t
  | call {f x tf tx t : Tree} : Den ρ f tf → Den ρ x tx → EvalsTo tf tx t →
      Den ρ (Tree.fork N3 (Tree.fork f x)) t

theorem den_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {v t : Tree} (h : Den ρ v t) : Den ρ' v t := by
  obtain ⟨e, rfl⟩ := he
  induction h with
  | conc t => exact Den.conc t
  | stemv _ ih => exact Den.stemv ih
  | forkv _ _ ih1 ih2 => exact Den.forkv ih1 ih2
  | sym h => exact Den.sym (symAt_append _ _ _ _ h)
  | call _ _ he ih1 ih2 => exact Den.call ih1 ih2 he

theorem den_det {ρ : List Tree} {v t1 : Tree} (h1 : Den ρ v t1) :
    ∀ {t2 : Tree}, Den ρ v t2 → t1 = t2 := by
  induction h1 with
  | conc t => intro t2 h2; cases h2; rfl
  | stemv _ ih => intro t2 h2; cases h2 with | stemv h2' => rw [ih h2']
  | forkv _ _ ih1 ih2 => intro t2 h2; cases h2 with | forkv ha hb => rw [ih1 ha, ih2 hb]
  | sym h => intro t2 h2; cases h2 with | sym h' => exact Option.some.inj (h.symm.trans h')
  | call _ _ he ih1 ih2 =>
    intro t2 h2
    cases h2 with
    | call hf hx he' =>
      have e1 := ih1 hf; have e2 := ih2 hx; subst e1; subst e2
      exact evalsTo_det he he'

theorem den_conc_inv {ρ : List Tree} {c t : Tree} (h : Den ρ (Tree.stem c) t) : t = c := by
  cases h; rfl

theorem den_stemv_inv {ρ : List Tree} {c t : Tree} (h : Den ρ (Tree.fork Tree.leaf c) t) :
    ∃ t', t = Tree.stem t' ∧ Den ρ c t' := by
  cases h with | stemv h' => exact ⟨_, rfl, h'⟩

theorem den_forkv_inv {ρ : List Tree} {p t : Tree} (h : Den ρ (Tree.fork N1 p) t) :
    ∃ l r a b, p = Tree.fork l r ∧ t = Tree.fork a b ∧ Den ρ l a ∧ Den ρ r b := by
  cases h with | forkv h1 h2 => exact ⟨_, _, _, _, rfl, rfl, h1, h2⟩

theorem den_sym_inv {ρ : List Tree} {u t : Tree} (h : Den ρ (Tree.fork N2 u) t) :
    symAt ρ u = some t := by
  cases h with | sym h' => exact h'

theorem den_call_inv {ρ : List Tree} {p t : Tree} (h : Den ρ (Tree.fork N3 p) t) :
    ∃ f x tf tx, p = Tree.fork f x ∧ Den ρ f tf ∧ Den ρ x tx ∧ EvalsTo tf tx t := by
  cases h with | call h1 h2 h3 => exact ⟨_, _, _, _, rfl, h1, h2, h3⟩

-- ================================================================
-- Shape tests on symbolic values
-- ================================================================

theorem v_is_stem_v_inv {v : Tree} (h : v_is_stem_v_m v = Tree.leaf) :
    ∃ c, v = Tree.fork Tree.leaf c := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = Tree.leaf := tree_eq_inv _ _ h2
  subst e; exact ⟨b, rfl⟩

theorem v_is_fork_v_inv {v : Tree} (h : v_is_fork_v_m v = Tree.leaf) :
    ∃ p, v = Tree.fork N1 p := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = N1 := tree_eq_inv _ _ h2
  subst e; exact ⟨b, rfl⟩

theorem v_is_sym_inv {v : Tree} (h : v_is_sym_m v = Tree.leaf) :
    ∃ u, v = Tree.fork N2 u := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = N2 := tree_eq_inv _ _ h2
  subst e; exact ⟨b, rfl⟩

theorem v_is_call_inv {v : Tree} (h : v_is_call_m v = Tree.leaf) :
    ∃ p, v = Tree.fork N3 p := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = N3 := tree_eq_inv _ _ h2
  subst e; exact ⟨b, rfl⟩

theorem v_is_leaf_sound {ρ : List Tree} {v t : Tree}
    (h : v_is_leaf_m v = Tree.leaf) (hd : Den ρ v t) : t = Tree.leaf := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨c, rfl⟩ := is_stem_inv h1
  have e : c = Tree.leaf := is_leaf_inv h2
  subst e; exact den_conc_inv hd

theorem v_is_stem_sound {ρ : List Tree} {v t : Tree}
    (h : v_is_stem_m v = Tree.leaf) (hd : Den ρ v t) :
    ∃ c, t = Tree.stem c ∧ Den ρ (v_child_m v) c := by
  rcases or_inv h with h1 | h2
  · obtain ⟨c, rfl⟩ := v_is_stem_v_inv h1
    obtain ⟨t', rfl, hc⟩ := den_stemv_inv hd
    exact ⟨t', rfl, hc⟩
  · obtain ⟨h3, h4⟩ := and_inv h2
    obtain ⟨c, rfl⟩ := is_stem_inv h3
    obtain ⟨c', rfl⟩ := is_stem_inv h4
    have e2 := den_conc_inv hd
    subst e2
    exact ⟨c', rfl, Den.conc c'⟩

theorem v_is_fork_sound {ρ : List Tree} {v t : Tree}
    (h : v_is_fork_m v = Tree.leaf) (hd : Den ρ v t) :
    ∃ a b, t = Tree.fork a b ∧ Den ρ (v_left_m v) a ∧ Den ρ (v_right_m v) b := by
  rcases or_inv h with h1 | h2
  · obtain ⟨p, rfl⟩ := v_is_fork_v_inv h1
    obtain ⟨l, r, a, b, rfl, rfl, hl, hr⟩ := den_forkv_inv hd
    exact ⟨a, b, rfl, hl, hr⟩
  · obtain ⟨h3, h4⟩ := and_inv h2
    obtain ⟨c, rfl⟩ := is_stem_inv h3
    obtain ⟨a, b, rfl⟩ := is_fork_inv h4
    have e2 := den_conc_inv hd
    subst e2
    exact ⟨a, b, rfl, Den.conc a, Den.conc b⟩

theorem v_k_shaped_sound {ρ : List Tree} {v t : Tree}
    (h : v_k_shaped_m v = Tree.leaf) (hd : Den ρ v t) :
    ∃ w, t = Tree.fork Tree.leaf w ∧ Den ρ (v_right_m v) w := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl, hl, hr⟩ := v_is_fork_sound h1 hd
  have e := v_is_leaf_sound h2 hl
  subst e
  exact ⟨b, rfl, hr⟩

theorem v_not_k_sound {ρ : List Tree} {v t : Tree}
    (h : v_not_k_m v = Tree.leaf) (hd : Den ρ v t) :
    ∀ w, t ≠ Tree.fork Tree.leaf w := by
  intro w e
  rcases or_inv h with h1 | h1
  · have e1 := v_is_leaf_sound h1 hd
    rw [e1] at e; exact Tree.noConfusion e
  rcases or_inv h1 with h2 | h2
  · obtain ⟨c, hc, _⟩ := v_is_stem_sound h2 hd
    rw [hc] at e; exact Tree.noConfusion e
  obtain ⟨h3, h4⟩ := and_inv h2
  obtain ⟨a, b, hab, ha, _⟩ := v_is_fork_sound h3 hd
  rw [hab] at e
  have ea : a = Tree.leaf := (Tree.fork.inj e).1
  rcases or_inv h4 with h5 | h5
  · obtain ⟨c, hc, _⟩ := v_is_stem_sound h5 ha
    rw [hc] at ea; exact Tree.noConfusion ea
  · obtain ⟨x, y, hxy, _, _⟩ := v_is_fork_sound h5 ha
    rw [hxy] at ea; exact Tree.noConfusion ea

theorem den_v_stem {ρ : List Tree} {c t : Tree} (h : Den ρ c t) :
    Den ρ (v_stem_m c) (Tree.stem t) := by
  cases c with
  | leaf => cases h
  | stem c0 => have e := den_conc_inv h; subst e; exact Den.conc _
  | fork _ _ => exact Den.stemv h

theorem den_v_fork {ρ : List Tree} {l r a b : Tree} (hl : Den ρ l a) (hr : Den ρ r b) :
    Den ρ (v_fork_m l r) (Tree.fork a b) := by
  cases l with
  | leaf => cases hl
  | stem l0 =>
    cases r with
    | leaf => cases hr
    | stem r0 =>
      have e1 := den_conc_inv hl; have e2 := den_conc_inv hr; subst e1; subst e2
      exact Den.conc _
    | fork _ _ => exact Den.forkv hl hr
  | fork _ _ => exact Den.forkv hl hr

-- ================================================================
-- Symbolic machine states & forward/backward simulation
-- ================================================================

inductive DenStack (ρ : List Tree) : Tree → List Frame → Prop where
  | nil : DenStack ρ Tree.leaf []
  | to {a ta st : Tree} {fs : List Frame} : Den ρ a ta → DenStack ρ st fs →
      DenStack ρ (Tree.fork (Tree.fork Tree.leaf a) st) (Frame.to ta :: fs)
  | res {fn tfn st : Tree} {fs : List Frame} : Den ρ fn tfn → DenStack ρ st fs →
      DenStack ρ (Tree.fork (Tree.fork N1 fn) st) (Frame.res tfn :: fs)
  | s {b x tb tx st : Tree} {fs : List Frame} : Den ρ b tb → Den ρ x tx → DenStack ρ st fs →
      DenStack ρ (Tree.fork (Tree.fork N2 (Tree.fork b x)) st) (Frame.s tb tx :: fs)

inductive DenMach (ρ : List Tree) : Tree → Machine → Prop where
  | done {v t : Tree} : Den ρ v t → DenMach ρ (Tree.fork Tree.leaf v) (Machine.done t)
  | run {f x st tf tx : Tree} {fs : List Frame} : Den ρ f tf → Den ρ x tx → DenStack ρ st fs →
      DenMach ρ (Tree.fork N1 (Tree.fork f (Tree.fork x st))) (Machine.run tf tx fs)
  | stuck {f x st tf tx : Tree} {fs : List Frame} : Den ρ f tf → Den ρ x tx → DenStack ρ st fs →
      DenMach ρ (Tree.fork N2 (Tree.fork f (Tree.fork x st))) (Machine.run tf tx fs)

def Sim (ρ : List Tree) (mach : Tree) (M : Machine) : Prop :=
  ∃ M', DenMach ρ mach M' ∧ ∀ r, Reaches M' r → Reaches M r

/-- Backward simulation for `StepHyp`: either `mach` halted conservatively (`t_m_halt`)
    or it denotes a machine `M'` that reaches `tTrue`. -/
def InvSim (ρ : List Tree) (mach : Tree) : Prop :=
  mach = t_m_halt ∨ ∃ M', DenMach ρ mach M' ∧ Reaches M' tTrue

theorem denStack_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {st : Tree} {fs : List Frame}
    (h : DenStack ρ st fs) : DenStack ρ' st fs := by
  induction h with
  | nil => exact DenStack.nil
  | to ha _ ih => exact DenStack.to (den_ext he ha) ih
  | res ha _ ih => exact DenStack.res (den_ext he ha) ih
  | s hb hx _ ih => exact DenStack.s (den_ext he hb) (den_ext he hx) ih

theorem denMach_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {m : Tree} {M : Machine}
    (h : DenMach ρ m M) : DenMach ρ' m M := by
  cases h with
  | done hv => exact DenMach.done (den_ext he hv)
  | run hf hx hst => exact DenMach.run (den_ext he hf) (den_ext he hx) (denStack_ext he hst)
  | stuck hf hx hst => exact DenMach.stuck (den_ext he hf) (den_ext he hx) (denStack_ext he hst)

theorem sim_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {m : Tree} {M : Machine}
    (h : Sim ρ m M) : Sim ρ' m M := by
  obtain ⟨M', hd, hr⟩ := h
  exact ⟨M', denMach_ext he hd, hr⟩

theorem invSim_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {m : Tree}
    (h : InvSim ρ m) : InvSim ρ' m := by
  rcases h with rfl | ⟨M', hd, hr⟩
  · exact Or.inl rfl
  · exact Or.inr ⟨M', denMach_ext he hd, hr⟩

theorem denMach_resume {ρ : List Tree} {m : Tree} {M : Machine}
    (h : DenMach ρ m M) : DenMach ρ (m_resume_m m) M := by
  cases h with
  | done hv => exact DenMach.done hv
  | run hf hx hst => exact DenMach.run hf hx hst
  | stuck hf hx hst => exact DenMach.run hf hx hst

theorem sim_resume {ρ : List Tree} {m : Tree} {M : Machine}
    (h : Sim ρ m M) : Sim ρ (m_resume_m m) M := by
  obtain ⟨M', hd, hr⟩ := h
  exact ⟨M', denMach_resume hd, hr⟩

theorem sim_den {ρ : List Tree} {m : Tree} {M : Machine} (h : DenMach ρ m M) : Sim ρ m M :=
  ⟨M, h, fun _ hr => hr⟩

theorem sim_trans {ρ : List Tree} {m : Tree} {M M2 : Machine} (h : Sim ρ m M)
    (h2 : ∀ r, Reaches M r → Reaches M2 r) : Sim ρ m M2 := by
  obtain ⟨M', hd, hr⟩ := h
  exact ⟨M', hd, fun r x => h2 r (hr r x)⟩

theorem reaches_run_leaf {x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mDeliver (Tree.stem x) fs) r) : Reaches (Machine.run Tree.leaf x fs) r := by
  rw [← reaches_of_settle, mSettle_leaf, reaches_of_settle]; exact h

theorem reaches_run_leaf_inv {x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run Tree.leaf x fs) r) : Reaches (mDeliver (Tree.stem x) fs) r := by
  rw [← reaches_of_settle, mSettle_leaf, reaches_of_settle] at h; exact h

theorem reaches_run_stem {c x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mDeliver (Tree.fork c x) fs) r) : Reaches (Machine.run (Tree.stem c) x fs) r := by
  rw [← reaches_of_settle, mSettle_stem, reaches_of_settle]; exact h

theorem reaches_run_stem_inv {c x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (Tree.stem c) x fs) r) : Reaches (mDeliver (Tree.fork c x) fs) r := by
  rw [← reaches_of_settle, mSettle_stem, reaches_of_settle] at h; exact h

theorem reaches_run_fork {a b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mRule (Tree.fork a b) x fs) r) : Reaches (Machine.run (Tree.fork a b) x fs) r :=
  reaches_of_step h

theorem reaches_run_fork_inv {a b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (Tree.fork a b) x fs) r) : Reaches (mRule (Tree.fork a b) x fs) r :=
  (reaches_iff_step _ _).mp h

theorem mDeliver_nil (v : Tree) : mDeliver v [] = Machine.done v := by simp [mDeliver]
theorem mDeliver_to (v a : Tree) (fs : List Frame) :
    mDeliver v (Frame.to a :: fs) = Machine.run v a fs := by simp [mDeliver]
theorem mDeliver_res (v fn : Tree) (fs : List Frame) :
    mDeliver v (Frame.res fn :: fs) = Machine.run fn v fs := by simp [mDeliver]

theorem mRule_SK (v b x : Tree) (fs : List Frame) :
    mRule (Tree.fork (Tree.stem (Tree.fork Tree.leaf v)) b) x fs = mDeliver v (Frame.s b x :: fs) := by
  rcases v with _ | _ | ⟨(_ | _ | _), _⟩ <;> rcases b with _ | _ | ⟨(_ | _ | _), _⟩ <;> rfl

theorem reaches_S {c b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run c x (Frame.s b x :: fs)) r) :
    Reaches (Machine.run (Tree.fork (Tree.stem c) b) x fs) r := by
  apply reaches_run_fork
  rcases c with _ | _ | ⟨(_ | _ | _), cv⟩
  · exact h
  · exact h
  · rw [mRule_SK]; exact reaches_run_fork_inv h
  · exact h
  · exact h

theorem reaches_S_inv {c b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (Tree.fork (Tree.stem c) b) x fs) r) :
    Reaches (Machine.run c x (Frame.s b x :: fs)) r := by
  have h1 := reaches_run_fork_inv h
  rcases c with _ | _ | ⟨(_ | _ | _), cv⟩
  · exact h1
  · exact h1
  · rw [mRule_SK] at h1; exact reaches_run_fork h1
  · exact h1
  · exact h1

theorem deliver_S_K {t u x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run t u fs) r) :
    Reaches (mDeliver t (Frame.s (Tree.fork Tree.leaf u) x :: fs)) r := by
  rcases t with _ | _ | ⟨(_ | _ | _), tw⟩
  · exact h
  · exact h
  · exact reaches_run_fork_inv h
  · exact h
  · exact h

theorem deliver_S_K_inv {t u x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mDeliver t (Frame.s (Tree.fork Tree.leaf u) x :: fs)) r) :
    Reaches (Machine.run t u fs) r := by
  rcases t with _ | _ | ⟨(_ | _ | _), tw⟩
  · exact h
  · exact h
  · exact reaches_run_fork h
  · exact h
  · exact h

theorem deliver_S_lazy {t b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run b x (Frame.res t :: fs)) r) :
    Reaches (mDeliver t (Frame.s b x :: fs)) r := by
  obtain ⟨v2, _, hd'⟩ := (reaches_append_iff (mStart b x) (Frame.res t :: fs) r).mp h
  rw [mDeliver_res] at hd'
  rcases t with _ | _ | ⟨(_ | _ | _), tw⟩ <;> rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;>
    first
      | exact h
      | exact reaches_run_fork_inv hd'
      | (have h2 : Reaches (mDeliver bu (Frame.res _ :: fs)) r := reaches_run_fork_inv h
         rw [mDeliver_res] at h2; exact h2)

theorem deliver_S_notK_inv {t b x : Tree} {fs : List Frame} {r : Tree}
    (hnk : ∀ w, t ≠ Tree.fork Tree.leaf w)
    (h : Reaches (mDeliver t (Frame.s b x :: fs)) r) :
    Reaches (Machine.run b x (Frame.res t :: fs)) r := by
  rcases t with _ | _ | ⟨(_ | _ | _), tw⟩
  · rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;> first | exact h | exact reaches_run_fork (by simpa [mRule, mDeliver] using h)
  · rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;> first | exact h | exact reaches_run_fork (by simpa [mRule, mDeliver] using h)
  · exact absurd rfl (hnk tw)
  · rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;> first | exact h | exact reaches_run_fork (by simpa [mRule, mDeliver] using h)
  · rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;> first | exact h | exact reaches_run_fork (by simpa [mRule, mDeliver] using h)

theorem sim_deliver {ρ : List Tree} {st : Tree} {fs : List Frame} (hst : DenStack ρ st fs) :
    ∀ {v t : Tree}, Den ρ v t → Sim ρ (m_deliver_go_m st (Tree.stem Tree.leaf) v) (mDeliver t fs) := by
  induction hst with
  | nil => intro v t hv; rw [mDeliver_nil]; exact sim_den (DenMach.done hv)
  | to ha hst _ => intro v t hv; rw [mDeliver_to]; exact sim_den (DenMach.run hv ha hst)
  | res hfn hst _ => intro v t hv; rw [mDeliver_res]; exact sim_den (DenMach.run hfn hv hst)
  | @s b x tb tx st fs hb hx hst ih =>
    intro v t hv
    have e : m_deliver_go_m (Tree.fork (Tree.fork N2 (Tree.fork b x)) st) (Tree.stem Tree.leaf) v =
        selT (v_k_shaped_m v) (m_deliver_go_m st (Tree.stem Tree.leaf) (v_right_m v))
          (selT (v_k_shaped_m b)
            (Tree.fork N1 (Tree.fork v (Tree.fork (v_right_m b) st)))
            (Tree.fork N1 (Tree.fork b (Tree.fork x (Tree.fork (Tree.fork N1 v) st))))) := rfl
    rw [e]
    refine selT_ind (P := fun m => Sim ρ m (mDeliver t (Frame.s tb tx :: fs))) (fun hk => ?_) (fun _ => ?_)
    · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hv; exact ih hw
    · refine selT_ind (P := fun m => Sim ρ m (mDeliver t (Frame.s tb tx :: fs))) (fun hk => ?_) (fun _ => ?_)
      · obtain ⟨u, rfl, hu⟩ := v_k_shaped_sound hk hb
        exact ⟨_, DenMach.run hv hu hst, fun r h => deliver_S_K h⟩
      · exact ⟨_, DenMach.run hb hx (DenStack.res hv hst), fun r h => deliver_S_lazy h⟩

theorem sim_s_mach {ρ : List Tree} {c b x st tc tb tx : Tree} {fs : List Frame}
    (hc : Den ρ c tc) (hb : Den ρ b tb) (hx : Den ρ x tx) (hst : DenStack ρ st fs) :
    Sim ρ (m_s_mach_go_m (Tree.stem Tree.leaf) c b x st) (Machine.run (Tree.fork (Tree.stem tc) tb) tx fs) := by
  unfold m_s_mach_go_m
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork (Tree.stem tc) tb) tx fs))
    (fun hk => ?_) (fun _ => ?_)
  · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hc
    refine sim_trans (sim_deliver (DenStack.s hb hx hst) hw) (fun r h => ?_)
    apply reaches_run_fork; rw [mRule_SK]; exact h
  · exact ⟨_, DenMach.run hc hx (DenStack.s hb hx hst), fun r h => reaches_S h⟩

theorem inv_deliver {ρ : List Tree} {st : Tree} {fs : List Frame} (hst : DenStack ρ st fs) :
    ∀ {v t : Tree}, Den ρ v t → Reaches (mDeliver t fs) tTrue → InvSim ρ (m_deliver_go_m st Tree.leaf v) := by
  induction hst with
  | nil =>
    intro v t hv hr; rw [mDeliver_nil] at hr
    exact Or.inr ⟨_, DenMach.done hv, hr⟩
  | to ha hst _ =>
    intro v t hv hr; rw [mDeliver_to] at hr
    exact Or.inr ⟨_, DenMach.run hv ha hst, hr⟩
  | res hfn hst _ =>
    intro v t hv hr; rw [mDeliver_res] at hr
    exact Or.inr ⟨_, DenMach.run hfn hv hst, hr⟩
  | @s b x tb tx st fs hb hx hst ih =>
    intro v t hv hr
    have e : m_deliver_go_m (Tree.fork (Tree.fork N2 (Tree.fork b x)) st) Tree.leaf v =
        selT (v_k_shaped_m v) (m_deliver_go_m st Tree.leaf (v_right_m v))
          (selT (v_k_shaped_m b)
            (Tree.fork N1 (Tree.fork v (Tree.fork (v_right_m b) st)))
            (selT (selT (v_not_k_m v) (Tree.stem Tree.leaf) Tree.leaf)
              t_m_halt
              (Tree.fork N1 (Tree.fork b (Tree.fork x (Tree.fork (Tree.fork N1 v) st)))))) := rfl
    rw [e]
    refine selT_ind (P := fun m => InvSim ρ m) (fun hk => ?_) (fun _ => ?_)
    · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hv
      exact ih hw hr
    · refine selT_ind (P := fun m => InvSim ρ m) (fun hk => ?_) (fun _ => ?_)
      · obtain ⟨u, rfl, hu⟩ := v_k_shaped_sound hk hb
        exact Or.inr ⟨_, DenMach.run hv hu hst, deliver_S_K_inv hr⟩
      · refine selT_ind (P := fun m => InvSim ρ m) (fun _ => Or.inl rfl) (fun hnk => ?_)
        exact Or.inr ⟨_, DenMach.run hb hx (DenStack.res hv hst),
          deliver_S_notK_inv (v_not_k_sound (not_false_inv hnk) hv) hr⟩

theorem inv_s_mach {ρ : List Tree} {c b x st tc tb tx : Tree} {fs : List Frame}
    (hc : Den ρ c tc) (hb : Den ρ b tb) (hx : Den ρ x tx) (hst : DenStack ρ st fs)
    (hr : Reaches (Machine.run (Tree.fork (Tree.stem tc) tb) tx fs) tTrue) :
    InvSim ρ (m_s_mach_go_m Tree.leaf c b x st) := by
  unfold m_s_mach_go_m
  refine selT_ind (P := fun m => InvSim ρ m) (fun hk => ?_) (fun _ => ?_)
  · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hc
    have h1 := reaches_run_fork_inv hr
    rw [mRule_SK] at h1
    exact inv_deliver (DenStack.s hb hx hst) hw h1
  · exact Or.inr ⟨_, DenMach.run hc hx (DenStack.s hb hx hst), reaches_S_inv hr⟩

-- ================================================================
-- `is_sel_fn` and `cond` evaluation lemmas (for `RInv`)
-- ================================================================

theorem is_sel_fn_sound {ρ : List Tree} {sf tsf : Tree}
    (h : is_sel_fn_m sf = Tree.leaf) (hsf : Den ρ sf tsf) :
    ∃ tth tel,
      Den ρ (v_left_m (v_left_m sf)) tth ∧
      Den ρ (v_right_m (v_right_m (v_left_m sf))) tel ∧
      EvalsTo tsf Tree.leaf tth ∧
      (∀ r, r ≠ Tree.leaf → EvalsTo tsf r tel) := by
  unfold is_sel_fn_m at h
  obtain ⟨hf, h⟩ := and_inv h
  obtain ⟨hfl, h⟩ := and_inv h
  obtain ⟨hk1, h⟩ := and_inv h
  obtain ⟨hk2, h⟩ := and_inv h
  obtain ⟨hk3, heq⟩ := and_inv h
  obtain ⟨fl, fr, rfl, hdl, hdr⟩ := v_is_fork_sound hf hsf
  obtain ⟨fll, flr, rfl, hdll, hdlr⟩ := v_is_fork_sound hfl hdl
  obtain ⟨el1, rfl, hel1⟩ := v_k_shaped_sound hk1 hdlr
  obtain ⟨frr, rfl, hfrr⟩ := v_k_shaped_sound hk2 hdr
  obtain ⟨el2, rfl, hel2⟩ := v_k_shaped_sound hk3 hfrr
  have eel_v := tree_eq_inv _ _ heq
  rw [eel_v] at hel1
  have eel : el1 = el2 := den_det hel1 hel2
  subst eel
  rw [← eel_v] at hel1
  refine ⟨fll, el1, hdll, hel1, evals_triage_leaf _ _ _, fun r hr => ?_⟩
  cases r with
  | leaf => exact absurd rfl hr
  | stem c => exact evals_triage_stem (evals_K el1 c)
  | fork a b => exact evals_triage_fork (evals_K _ a) (evals_K el1 b)

theorem cond_eval_true : EvalsTo t_cond Tree.leaf t_cond_t := by
  unfold EvalsTo mStart
  rw [reaches_iff_step]
  exact ⟨0, rfl⟩

theorem cond_eval_false {r : Tree} (hr : r ≠ Tree.leaf) : EvalsTo t_cond r t_cond_f := by
  cases r with
  | leaf => exact absurd rfl hr
  | stem c => exact evals_triage_stem (evals_K t_cond_f c)
  | fork a b => exact evals_triage_fork (evals_K _ a) (evals_K t_cond_f b)

theorem decode_branch_fn_sound {ρ : List Tree} {sf tsf tv_br fv_br : Tree}
    (h : decode_branch_fn_m sf = Tree.stem (Tree.fork tv_br fv_br)) (hsf : Den ρ sf tsf) :
    ∃ tth tel,
      Den ρ tv_br tth ∧ Den ρ fv_br tel ∧
      EvalsTo tsf Tree.leaf tth ∧ (∀ r, r ≠ Tree.leaf → EvalsTo tsf r tel) := by
  unfold decode_branch_fn_m at h
  rcases selT_cases h with ⟨heq, h1⟩ | ⟨_, h2⟩
  · injection h1 with h1; injection h1 with etv efv; subst etv; subst efv
    have ec := tree_eq_inv _ _ heq; rw [ec] at hsf
    have ec2 := den_conc_inv hsf; subst ec2
    exact ⟨t_cond_t, t_cond_f, Den.conc _, Den.conc _, cond_eval_true, fun _ hr => cond_eval_false hr⟩
  · rcases selT_cases h2 with ⟨hisel, h3⟩ | ⟨_, hf⟩
    · injection h3 with h3; injection h3 with etv efv; subst etv; subst efv
      exact is_sel_fn_sound hisel hsf
    · exact Tree.noConfusion hf

theorem v_teq_lhs_sound {ρ : List Tree} {v tv lhs : Tree}
    (h : v_teq_lhs_m v = Tree.stem lhs) (hv : Den ρ v tv) :
    ∃ txc, Den ρ lhs txc ∧ tv = tree_eq_c1 txc := by
  unfold v_teq_lhs_m at h
  rcases selT_cases h with ⟨hc, h1⟩ | ⟨_, hf⟩
  · rcases selT_cases h1 with ⟨hteq, h2⟩ | ⟨_, hf⟩
    · obtain ⟨p, rfl⟩ := v_is_call_inv hc
      obtain ⟨fc, xc, tfc, txc, rfl, hfc, hxc, hevc⟩ := den_call_inv hv
      simp only [pair_fst_m, pair_snd_m, triT] at hteq h2
      injection h2 with elhs; subst elhs
      have e : fc = Tree.stem t_tree_eq := tree_eq_inv _ _ hteq
      rw [e] at hfc; have e2 := den_conc_inv hfc; subst e2
      exact ⟨txc, hxc, evalsTo_det hevc (tree_eq_l1 txc)⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem K_eval_true (v : Tree) : EvalsTo (Tree.fork Tree.leaf Tree.leaf) v tTrue :=
  evals_K Tree.leaf v

theorem K_eval_false_absurd {v : Tree} (h : EvalsTo (Tree.fork Tree.leaf (Tree.stem Tree.leaf)) v tTrue) :
    False :=
  Tree.noConfusion (evalsTo_det h (evals_K (Tree.stem Tree.leaf) v))

-- ================================================================
-- Environments (9 layers: 1..9)
-- ================================================================

inductive Sub : Tree → Tree → Prop where
  | refl (a : Tree) : Sub a a
  | stem {a c : Tree} : Sub a c → Sub a (Tree.stem c)
  | forkl {a l r : Tree} : Sub a l → Sub a (Tree.fork l r)
  | forkr {a l r : Tree} : Sub a r → Sub a (Tree.fork l r)

def StrictSub (a b : Tree) : Prop :=
  (∃ c, b = Tree.stem c ∧ Sub a c) ∨ (∃ l r, b = Tree.fork l r ∧ (Sub a l ∨ Sub a r))

theorem strictSub_ind {P : Tree → Prop} (h : ∀ a, (∀ a', StrictSub a' a → P a') → P a) :
    ∀ a, P a := by
  have key : ∀ b a, Sub a b → P a := by
    intro b
    induction b with
    | leaf =>
      intro a hs; cases hs
      refine h _ (fun a' hs' => ?_)
      rcases hs' with ⟨c, e, _⟩ | ⟨l, r, e, _⟩ <;> exact Tree.noConfusion e
    | stem c ih =>
      intro a hs
      cases hs with
      | refl =>
        refine h _ (fun a' hs' => ?_)
        rcases hs' with ⟨c', e, hc⟩ | ⟨l, r, e, _⟩
        · cases e; exact ih a' hc
        · exact Tree.noConfusion e
      | stem hc => exact ih a hc
    | fork l r ihl ihr =>
      intro a hs
      cases hs with
      | refl =>
        refine h _ (fun a' hs' => ?_)
        rcases hs' with ⟨c', e, _⟩ | ⟨l', r', e, hc⟩
        · exact Tree.noConfusion e
        · cases e; rcases hc with hc | hc
          · exact ihl a' hc
          · exact ihr a' hc
      | forkl hc => exact ihl a hc
      | forkr hc => exact ihr a hc
  exact fun a => key a a (Sub.refl a)

inductive LayerSat (ρ : List Tree) (n : Nat) : Tree → Prop where
  | subst {u v t : Tree} : symAt ρ u = some t → Den ρ v t →
      LayerSat ρ n (Tree.fork N1 (Tree.fork u v))
  | eq {a b t : Tree} : Den ρ a t → Den ρ b t →
      LayerSat ρ n (Tree.fork N2 (Tree.fork a b))
  | pred {v P t tP : Tree} : Den ρ v t → Den ρ P tP → EvalsTo tP t tTrue →
      LayerSat ρ n (Tree.fork N3 (Tree.fork v P))
  | sigma {v A F t TA TF : Tree} : Den ρ v t → Den ρ A TA → Den ρ F TF →
      (∃ v1 v2, t = Tree.fork v1 v2 ∧ BUp n TA v1 ∧ ∀ B, EvalsTo TF v1 B → BUp n B v2) →
      LayerSat ρ n (Tree.fork N4 (Tree.fork v (Tree.fork A F)))
  | pi {f A F tf TA TF : Tree} : Den ρ f tf → Den ρ A TA → Den ρ F TF →
      (∀ a, BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) →
      LayerSat ρ n (Tree.fork N5 (Tree.fork f (Tree.fork A F)))
  | recur {f A F orig tf TA TF to : Tree} : Den ρ f tf → Den ρ A TA → Den ρ F TF → Den ρ orig to →
      (∀ a, StrictSub a to → BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) →
      LayerSat ρ n (Tree.fork N6 (Tree.fork f (Tree.fork (Tree.fork A F) orig)))
  | univ {v T : Tree} {k : Nat} : Den ρ v T → (∃ P, TySem k T P) →
      LayerSat ρ n (Tree.fork N7 (Tree.fork v (natToTree k)))
  | abs {u X a T : Tree} : symAt ρ u = some a → symAt ρ X = some T → BUp n T a →
      LayerSat ρ n (Tree.fork N8 (Tree.fork u X))
  | memo {f x u tf tx tu : Tree} : Den ρ f tf → Den ρ x tx → symAt ρ u = some tu →
      EvalsTo tf tx tu →
      LayerSat ρ n (Tree.fork N9 (Tree.fork (Tree.fork f x) u))
  | neq {a b ta tb : Tree} : Den ρ a ta → Den ρ b tb → ta ≠ tb →
      LayerSat ρ n (Tree.fork N10 (Tree.fork a b))
  | w {v A B t TA TB : Tree} : Den ρ v t → Den ρ A TA → Den ρ B TB →
      WUp (BLo n) (BUp n) TA TB t →
      LayerSat ρ n (Tree.fork N11 (Tree.fork v (Tree.fork A B)))
  | wrec {f A F orig B0 tf TA TF to TB0 : Tree} {N_rec : Nat} :
      n ≤ N_rec →
      Den ρ f tf → Den ρ A TA → Den ρ F TF → symAt ρ orig = some to → Den ρ B0 TB0 →
      (∀ a, WDesc (BLo N_rec) TB0 a to → BLo n TA a → ∀ B, EvalsTo TF a B →
        ∃ y, EvalsTo tf a y ∧ BUp n B y) →
      LayerSat ρ n (Tree.fork N13 (Tree.fork f (Tree.fork (Tree.fork A F) (Tree.fork orig B0))))
  | wf {u2 u sv A B t2 tu tv1 TA TB : Tree} :
      symAt ρ u2 = some t2 → symAt ρ u = some tu → Den ρ sv tv1 → Den ρ A TA → Den ρ B TB →
      tu = Tree.fork tv1 t2 →
      (∀ TB1, EvalsTo TB tv1 TB1 → ∀ b, BLo n TB1 b → ∃ y, EvalsTo t2 b y) →
      (∀ TB1, EvalsTo TB tv1 TB1 → ∀ b y, BLo n TB1 b → EvalsTo t2 b y → WUp (BLo n) (BUp n) TA TB y) →
      LayerSat ρ n (Tree.fork N14 (Tree.fork u2 (Tree.fork u (Tree.fork sv (Tree.fork A B)))))
  | sigsnd {v2 fam arg t2 TF ta : Tree} :
      Den ρ v2 t2 → Den ρ fam TF → Den ρ arg ta →
      (∀ B, EvalsTo TF ta B → BUp n B t2) →
      LayerSat ρ n (Tree.fork N15 (Tree.fork v2 (Tree.fork fam arg)))

inductive ListSat (ρ : List Tree) : Nat → Tree → Prop where
  | nil {n : Nat} : ListSat ρ n Tree.leaf
  | cons {n : Nat} {l e : Tree} : LayerSat ρ n l → ListSat ρ n e → ListSat ρ n (Tree.fork l e)
  | cons_wsub {n k : Nat} {c p B tc tp TB e : Tree} :
      n ≤ k →
      symAt ρ c = some tc → symAt ρ p = some tp → Den ρ B TB →
      WStep (BLo k) TB tc tp →
      ListSat ρ k e →
      ListSat ρ n (Tree.fork (Tree.fork N12 (Tree.fork c (Tree.fork p B))) e)

structure EnvSat (ρ : List Tree) (n : Nat) (env : Tree) : Prop where
  is_rec : ∃ s m p e f, env = Tree.fork (Tree.stem Tree.leaf) (Tree.fork s (Tree.fork m (Tree.fork p (Tree.fork e f))))
  subst  : ListSat ρ n (pair_fst_m (pair_snd_m env))
  memo   : ListSat ρ n (pair_fst_m (pair_snd_m (pair_snd_m env)))
  pred   : ListSat ρ n (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m env))))
  eqs    : ListSat ρ n (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env)))))
  facts  : ListSat ρ n (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env)))))

theorem EnvSat.empty {ρ : List Tree} {n : Nat} : EnvSat ρ n t_empty_env :=
  ⟨⟨Tree.leaf, Tree.leaf, Tree.leaf, Tree.leaf, Tree.leaf, rfl⟩,
    ListSat.nil, ListSat.nil, ListSat.nil, ListSat.nil, ListSat.nil⟩

theorem envSat_subst {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ListSat ρ n (pair_fst_m (pair_snd_m env)) := h.subst

theorem envSat_memo {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ListSat ρ n (pair_fst_m (pair_snd_m (pair_snd_m env))) := h.memo

theorem envSat_pred {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ListSat ρ n (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m env)))) := h.pred

theorem envSat_eqs {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ListSat ρ n (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env))))) := h.eqs

theorem envSat_facts {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ListSat ρ n (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env))))) := h.facts

theorem envSat_push_subst {ρ : List Tree} {n : Nat} {env l : Tree} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (Tree.fork (pair_fst_m env) (Tree.fork (Tree.fork l (pair_fst_m (pair_snd_m env))) (pair_snd_m (pair_snd_m env)))) := by
  obtain ⟨s, m, p, e, f, rfl⟩ := h.is_rec
  exact ⟨⟨Tree.fork l s, m, p, e, f, rfl⟩, ListSat.cons hl h.subst, h.memo, h.pred, h.eqs, h.facts⟩

theorem envSat_push_memo {ρ : List Tree} {n : Nat} {env l : Tree} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (Tree.fork (pair_fst_m env) (Tree.fork (pair_fst_m (pair_snd_m env))
      (Tree.fork (Tree.fork l (pair_fst_m (pair_snd_m (pair_snd_m env)))) (pair_snd_m (pair_snd_m (pair_snd_m env)))))) := by
  obtain ⟨s, m, p, e, f, rfl⟩ := h.is_rec
  exact ⟨⟨s, Tree.fork l m, p, e, f, rfl⟩, h.subst, ListSat.cons hl h.memo, h.pred, h.eqs, h.facts⟩

theorem envSat_push_pred {ρ : List Tree} {n : Nat} {env l : Tree} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (Tree.fork (pair_fst_m env) (Tree.fork (pair_fst_m (pair_snd_m env))
      (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m env)))
        (Tree.fork (Tree.fork l (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m env)))))
          (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env)))))))) := by
  obtain ⟨s, m, p, e, f, rfl⟩ := h.is_rec
  exact ⟨⟨s, m, Tree.fork l p, e, f, rfl⟩, h.subst, h.memo, ListSat.cons hl h.pred, h.eqs, h.facts⟩

theorem envSat_push_eqs {ρ : List Tree} {n : Nat} {env l : Tree} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (Tree.fork (pair_fst_m env) (Tree.fork (pair_fst_m (pair_snd_m env))
      (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m env)))
        (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m env))))
          (Tree.fork (Tree.fork l (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env))))))
            (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env)))))))))) := by
  obtain ⟨s, m, p, e, f, rfl⟩ := h.is_rec
  exact ⟨⟨s, m, p, Tree.fork l e, f, rfl⟩, h.subst, h.memo, h.pred, ListSat.cons hl h.eqs, h.facts⟩

theorem envSat_push_facts {ρ : List Tree} {n : Nat} {env l : Tree} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (Tree.fork (pair_fst_m env) (Tree.fork (pair_fst_m (pair_snd_m env))
      (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m env)))
        (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m env))))
          (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env)))))
            (Tree.fork l (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env))))))))))) := by
  obtain ⟨s, m, p, e, f, rfl⟩ := h.is_rec
  exact ⟨⟨s, m, p, e, Tree.fork l f, rfl⟩, h.subst, h.memo, h.pred, h.eqs, ListSat.cons hl h.facts⟩

theorem layerSat_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {n : Nat} {l : Tree}
    (h : LayerSat ρ n l) : LayerSat ρ' n l := by
  cases h with
  | subst hu hv => exact LayerSat.subst (symAt_ext he hu) (den_ext he hv)
  | eq ha hb => exact LayerSat.eq (den_ext he ha) (den_ext he hb)
  | pred hv hP hev => exact LayerSat.pred (den_ext he hv) (den_ext he hP) hev
  | sigma hv hA hF hp => exact LayerSat.sigma (den_ext he hv) (den_ext he hA) (den_ext he hF) hp
  | pi hf hA hF hp => exact LayerSat.pi (den_ext he hf) (den_ext he hA) (den_ext he hF) hp
  | recur hf hA hF ho hp =>
    exact LayerSat.recur (den_ext he hf) (den_ext he hA) (den_ext he hF) (den_ext he ho) hp
  | univ hv hT => exact LayerSat.univ (den_ext he hv) hT
  | abs hu hX hb => exact LayerSat.abs (symAt_ext he hu) (symAt_ext he hX) hb
  | memo hf hx hu hev => exact LayerSat.memo (den_ext he hf) (den_ext he hx) (symAt_ext he hu) hev
  | neq ha hb hne => exact LayerSat.neq (den_ext he ha) (den_ext he hb) hne
  | w hv hA hB hw => exact LayerSat.w (den_ext he hv) (den_ext he hA) (den_ext he hB) hw
  | wrec hle hf hA hF ho hB0 hp =>
    exact LayerSat.wrec hle (den_ext he hf) (den_ext he hA) (den_ext he hF) (symAt_ext he ho) (den_ext he hB0) hp
  | wf hu2 hu hsv hA hB htu htot hch =>
    exact LayerSat.wf (symAt_ext he hu2) (symAt_ext he hu) (den_ext he hsv) (den_ext he hA) (den_ext he hB) htu htot hch
  | sigsnd hv2 hfam harg hB =>
    exact LayerSat.sigsnd (den_ext he hv2) (den_ext he hfam) (den_ext he harg) hB

theorem listSat_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {n : Nat} {xs : Tree}
    (h : ListSat ρ n xs) : ListSat ρ' n xs := by
  induction h with
  | nil => exact ListSat.nil
  | cons hl _ ih => exact ListSat.cons (layerSat_ext he hl) ih
  | cons_wsub hnk hc hp hB hstep _ ih =>
    exact ListSat.cons_wsub hnk (symAt_ext he hc) (symAt_ext he hp) (den_ext he hB) hstep ih

theorem envSat_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {n : Nat} {env : Tree}
    (h : EnvSat ρ n env) : EnvSat ρ' n env :=
  ⟨h.is_rec, listSat_ext he h.subst, listSat_ext he h.memo, listSat_ext he h.pred,
    listSat_ext he h.eqs, listSat_ext he h.facts⟩

theorem layerSat_le {ρ : List Tree} {m n : Nat} (hmn : m ≤ n) {l : Tree}
    (h : LayerSat ρ n l) : LayerSat ρ m l := by
  cases h with
  | subst hu hv => exact LayerSat.subst hu hv
  | eq ha hb => exact LayerSat.eq ha hb
  | pred hv hP hev => exact LayerSat.pred hv hP hev
  | sigma hv hA hF hp =>
    obtain ⟨v1, v2, e, h1, h2⟩ := hp
    exact LayerSat.sigma hv hA hF
      ⟨v1, v2, e, BUp_le hmn _ _ h1, fun B hB => BUp_le hmn _ _ (h2 B hB)⟩
  | pi hf hA hF hp =>
    refine LayerSat.pi hf hA hF (fun a ha B hB => ?_)
    obtain ⟨y, h1, h2⟩ := hp a (BLo_le hmn _ _ ha) B hB
    exact ⟨y, h1, BUp_le hmn _ _ h2⟩
  | recur hf hA hF ho hp =>
    refine LayerSat.recur hf hA hF ho (fun a hs ha B hB => ?_)
    obtain ⟨y, h1, h2⟩ := hp a hs (BLo_le hmn _ _ ha) B hB
    exact ⟨y, h1, BUp_le hmn _ _ h2⟩
  | univ hv hT => exact LayerSat.univ hv hT
  | abs hu hX hb => exact LayerSat.abs hu hX (BUp_le hmn _ _ hb)
  | memo hf hx hu hev => exact LayerSat.memo hf hx hu hev
  | neq ha hb hne => exact LayerSat.neq ha hb hne
  | w hv hA hB hw =>
    exact LayerSat.w hv hA hB (WUp_mono (BLo_le hmn) (BUp_le hmn) hw)
  | wrec hle hf hA hF ho hB0 hp =>
    refine LayerSat.wrec (Nat.le_trans hmn hle) hf hA hF ho hB0 (fun a hd ha B hB => ?_)
    obtain ⟨y, h1, h2⟩ := hp a hd (BLo_le hmn _ _ ha) B hB
    exact ⟨y, h1, BUp_le hmn _ _ h2⟩
  | wf hu2 hu hsv hA hB htu htot hch =>
    exact LayerSat.wf hu2 hu hsv hA hB htu
      (fun TB1 hTB1 b hb => htot TB1 hTB1 b (BLo_le hmn _ _ hb))
      (fun TB1 hTB1 b y hb hy => WUp_mono (BLo_le hmn) (BUp_le hmn) (hch TB1 hTB1 b y (BLo_le hmn _ _ hb) hy))
  | sigsnd hv2 hfam harg hB =>
    exact LayerSat.sigsnd hv2 hfam harg (fun B h => BUp_le hmn _ _ (hB B h))

theorem listSat_le {ρ : List Tree} {m n : Nat} (hmn : m ≤ n) {xs : Tree}
    (h : ListSat ρ n xs) : ListSat ρ m xs := by
  induction h generalizing m with
  | nil => exact ListSat.nil
  | cons hl _ ih => exact ListSat.cons (layerSat_le hmn hl) (ih hmn)
  | cons_wsub hnk hc hp hB hstep hEk _ =>
    exact ListSat.cons_wsub (Nat.le_trans hmn hnk) hc hp hB hstep hEk

theorem envSat_le {ρ : List Tree} {m n : Nat} (hmn : m ≤ n) {env : Tree}
    (h : EnvSat ρ n env) : EnvSat ρ m env :=
  ⟨h.is_rec, listSat_le hmn h.subst, listSat_le hmn h.memo, listSat_le hmn h.pred,
    listSat_le hmn h.eqs, listSat_le hmn h.facts⟩

theorem envSat_push_wsub {ρ : List Tree} {n k : Nat} {env c p B tc tp TB : Tree}
    (hnk : n ≤ k) (hc : symAt ρ c = some tc) (hp : symAt ρ p = some tp) (hB : Den ρ B TB)
    (hstep : WStep (BLo k) TB tc tp) (h : EnvSat ρ k env) :
    EnvSat ρ n (Tree.fork (pair_fst_m env) (Tree.fork (pair_fst_m (pair_snd_m env))
      (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m env)))
        (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m env))))
          (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env)))))
            (Tree.fork (Tree.fork N12 (Tree.fork c (Tree.fork p B)))
              (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env))))))))))) := by
  obtain ⟨s, m, pr, e, f, rfl⟩ := h.is_rec
  exact ⟨⟨s, m, pr, e, Tree.fork (Tree.fork N12 (Tree.fork c (Tree.fork p B))) f, rfl⟩,
    listSat_le hnk h.subst, listSat_le hnk h.memo, listSat_le hnk h.pred, listSat_le hnk h.eqs,
    ListSat.cons_wsub hnk hc hp hB hstep h.facts⟩

theorem layer_tag {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l) :
    pair_fst_m l ≠ Tree.leaf := by
  cases h <;> exact fun e => Tree.noConfusion e

theorem layer_inv1 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N1) :
    ∃ u v t, l = Tree.fork N1 (Tree.fork u v) ∧ symAt ρ u = some t ∧ Den ρ v t := by
  cases h <;> first | exact ⟨_, _, _, rfl, by assumption, by assumption⟩ | (simp [pair_fst_m, triT] at e)

theorem layer_inv2 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N2) :
    ∃ a b t, l = Tree.fork N2 (Tree.fork a b) ∧ Den ρ a t ∧ Den ρ b t := by
  cases h <;> first | exact ⟨_, _, _, rfl, by assumption, by assumption⟩ | (simp [pair_fst_m, triT] at e)

theorem layer_inv3 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N3) :
    ∃ v P t tP, l = Tree.fork N3 (Tree.fork v P) ∧ Den ρ v t ∧ Den ρ P tP ∧ EvalsTo tP t tTrue := by
  cases h <;> first | exact ⟨_, _, _, _, rfl, by assumption, by assumption, by assumption⟩ | (simp [pair_fst_m, triT] at e)

theorem layer_inv4 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N4) :
    ∃ v A F t TA TF, l = Tree.fork N4 (Tree.fork v (Tree.fork A F)) ∧ Den ρ v t ∧
      Den ρ A TA ∧ Den ρ F TF ∧
      (∃ v1 v2, t = Tree.fork v1 v2 ∧ BUp n TA v1 ∧ ∀ B, EvalsTo TF v1 B → BUp n B v2) := by
  cases h with
  | sigma hv hA hF hp => exact ⟨_, _, _, _, _, _, rfl, hv, hA, hF, hp⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv5 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N5) :
    ∃ f A F tf TA TF, l = Tree.fork N5 (Tree.fork f (Tree.fork A F)) ∧
      Den ρ f tf ∧ Den ρ A TA ∧ Den ρ F TF ∧
      (∀ a, BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) := by
  cases h with
  | pi hf hA hF hp => exact ⟨_, _, _, _, _, _, rfl, hf, hA, hF, hp⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv6 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N6) :
    ∃ f A F orig tf TA TF to, l = Tree.fork N6 (Tree.fork f (Tree.fork (Tree.fork A F) orig)) ∧
      Den ρ f tf ∧ Den ρ A TA ∧ Den ρ F TF ∧ Den ρ orig to ∧
      (∀ a, StrictSub a to → BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) := by
  cases h with
  | recur hf hA hF ho hp => exact ⟨_, _, _, _, _, _, _, _, rfl, hf, hA, hF, ho, hp⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv7 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N7) :
    ∃ v T k, l = Tree.fork N7 (Tree.fork v (natToTree k)) ∧ Den ρ v T ∧ (∃ P, TySem k T P) := by
  cases h with
  | univ hv hT => exact ⟨_, _, _, rfl, hv, hT⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv8 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N8) :
    ∃ u X a T, l = Tree.fork N8 (Tree.fork u X) ∧ symAt ρ u = some a ∧ symAt ρ X = some T ∧ BUp n T a := by
  cases h with
  | abs hu hX hb => exact ⟨_, _, _, _, rfl, hu, hX, hb⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv9 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N9) :
    ∃ f x u tf tx tu, l = Tree.fork N9 (Tree.fork (Tree.fork f x) u) ∧
      Den ρ f tf ∧ Den ρ x tx ∧ symAt ρ u = some tu ∧ EvalsTo tf tx tu := by
  cases h with
  | memo hf hx hu hev => exact ⟨_, _, _, _, _, _, rfl, hf, hx, hu, hev⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv10 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N10) :
    ∃ a b ta tb, l = Tree.fork N10 (Tree.fork a b) ∧ Den ρ a ta ∧ Den ρ b tb ∧ ta ≠ tb := by
  cases h with
  | neq ha hb hne => exact ⟨_, _, _, _, rfl, ha, hb, hne⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv11 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N11) :
    ∃ v A B t TA TB, l = Tree.fork N11 (Tree.fork v (Tree.fork A B)) ∧ Den ρ v t ∧
      Den ρ A TA ∧ Den ρ B TB ∧ WUp (BLo n) (BUp n) TA TB t := by
  cases h with
  | w hv hA hB hw => exact ⟨_, _, _, _, _, _, rfl, hv, hA, hB, hw⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv13 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N13) :
    ∃ f A F orig B0 tf TA TF to TB0 N_rec,
      l = Tree.fork N13 (Tree.fork f (Tree.fork (Tree.fork A F) (Tree.fork orig B0))) ∧
      n ≤ N_rec ∧ Den ρ f tf ∧ Den ρ A TA ∧ Den ρ F TF ∧ symAt ρ orig = some to ∧ Den ρ B0 TB0 ∧
      (∀ a, WDesc (BLo N_rec) TB0 a to → BLo n TA a → ∀ B, EvalsTo TF a B →
        ∃ y, EvalsTo tf a y ∧ BUp n B y) := by
  cases h with
  | wrec hle hf hA hF ho hB0 hp => exact ⟨_, _, _, _, _, _, _, _, _, _, _, rfl, hle, hf, hA, hF, ho, hB0, hp⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv14 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N14) :
    ∃ u2 u sv A B t2 tu tv1 TA TB,
      l = Tree.fork N14 (Tree.fork u2 (Tree.fork u (Tree.fork sv (Tree.fork A B)))) ∧
      symAt ρ u2 = some t2 ∧ symAt ρ u = some tu ∧ Den ρ sv tv1 ∧ Den ρ A TA ∧ Den ρ B TB ∧
      tu = Tree.fork tv1 t2 ∧
      (∀ TB1, EvalsTo TB tv1 TB1 → ∀ b, BLo n TB1 b → ∃ y, EvalsTo t2 b y) ∧
      (∀ TB1, EvalsTo TB tv1 TB1 → ∀ b y, BLo n TB1 b → EvalsTo t2 b y → WUp (BLo n) (BUp n) TA TB y) := by
  cases h with
  | wf hu2 hu hsv hA hB htu htot hch => exact ⟨_, _, _, _, _, _, _, _, _, _, rfl, hu2, hu, hsv, hA, hB, htu, htot, hch⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv15 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N15) :
    ∃ v2 fam arg t2 TF ta,
      l = Tree.fork N15 (Tree.fork v2 (Tree.fork fam arg)) ∧
      Den ρ v2 t2 ∧ Den ρ fam TF ∧ Den ρ arg ta ∧
      (∀ B, EvalsTo TF ta B → BUp n B t2) := by
  cases h with
  | sigsnd hv2 hfam harg hB => exact ⟨_, _, _, _, _, _, rfl, hv2, hfam, harg, hB⟩
  | _ => simp [pair_fst_m, triT] at e

theorem env_not_pruned {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    pair_fst_m env ≠ Tree.leaf := by
  obtain ⟨_, _, _, _, _, rfl⟩ := h.is_rec
  exact fun e => Tree.noConfusion e

theorem lookup_tagged_sat {ρ : List Tree} {n : Nat} {xs : Tree} (h : ListSat ρ n xs) :
    ∀ {tag key p : Tree}, env_lookup_tagged_m xs tag key = Tree.stem p →
      (htag : tag ≠ N12 := by decide) →
      ∃ l, LayerSat ρ n l ∧ pair_fst_m l = tag ∧ pair_fst_m (pair_snd_m l) = key ∧
        pair_snd_m (pair_snd_m l) = p := by
  induction h with
  | nil => intro tag key p e _; exact Tree.noConfusion e
  | @cons _ l e0 hl _ ih =>
    intro tag key p e htag
    have e' : selT (selT (tree_eq_m (pair_fst_m l) tag) (tree_eq_m (pair_fst_m (pair_snd_m l)) key)
          (Tree.stem Tree.leaf)) (Tree.stem (pair_snd_m (pair_snd_m l)))
          (env_lookup_tagged_m e0 tag key) = Tree.stem p := e
    rcases selT_cases e' with ⟨hc, hr⟩ | ⟨_, hr⟩
    · obtain ⟨h1, h2⟩ := and_inv hc
      exact ⟨l, hl, tree_eq_inv _ _ h1, tree_eq_inv _ _ h2, Tree.stem.inj hr⟩
    · exact ih hr htag
  | cons_wsub hnk _ _ _ _ _ ih =>
    intro tag key p e htag
    have e' : selT (selT (tree_eq_m N12 tag) (tree_eq_m _ key)
          (Tree.stem Tree.leaf)) (Tree.stem _)
          (env_lookup_tagged_m _ tag key) = Tree.stem p := e
    rcases selT_cases e' with ⟨hc, _⟩ | ⟨_, hr⟩
    · obtain ⟨h1, _⟩ := and_inv hc
      exact absurd (tree_eq_inv _ _ h1).symm htag
    · obtain ⟨l, hl, e1, e2, e3⟩ := ih hr htag
      exact ⟨l, layerSat_le hnk hl, e1, e2, e3⟩

theorem has_pair_sat {ρ : List Tree} {n : Nat} {xs : Tree} (h : ListSat ρ n xs) :
    ∀ {tag k1 k2 : Tree}, env_has_pair_m xs tag k1 k2 = Tree.leaf →
      (htag : tag ≠ N12 := by decide) →
      ∃ l, LayerSat ρ n l ∧ pair_fst_m l = tag ∧ pair_fst_m (pair_snd_m l) = k1 ∧
        pair_snd_m (pair_snd_m l) = k2 := by
  induction h with
  | nil => intro tag k1 k2 e _; exact Tree.noConfusion e
  | @cons _ l e0 hl _ ih =>
    intro tag k1 k2 e htag
    have e' : selT (selT (tree_eq_m (pair_fst_m l) tag)
          (selT (tree_eq_m (pair_fst_m (pair_snd_m l)) k1)
            (tree_eq_m (pair_snd_m (pair_snd_m l)) k2) (Tree.stem Tree.leaf))
          (Tree.stem Tree.leaf)) Tree.leaf (env_has_pair_m e0 tag k1 k2) = Tree.leaf := e
    rcases or_inv e' with hc | hr
    · obtain ⟨h1, h23⟩ := and_inv hc
      obtain ⟨h2, h3⟩ := and_inv h23
      exact ⟨l, hl, tree_eq_inv _ _ h1, tree_eq_inv _ _ h2, tree_eq_inv _ _ h3⟩
    · exact ih hr htag
  | cons_wsub hnk _ _ _ _ _ ih =>
    intro tag k1 k2 e htag
    have e' : selT (selT (tree_eq_m N12 tag)
          (selT (tree_eq_m _ k1) (tree_eq_m _ k2) (Tree.stem Tree.leaf))
          (Tree.stem Tree.leaf)) Tree.leaf (env_has_pair_m _ tag k1 k2) = Tree.leaf := e
    rcases or_inv e' with hc | hr
    · obtain ⟨h1, _⟩ := and_inv hc
      exact absurd (tree_eq_inv _ _ h1).symm htag
    · obtain ⟨l, hl, e1, e2, e3⟩ := ih hr htag
      exact ⟨l, layerSat_le hnk hl, e1, e2, e3⟩

theorem has_eq_sat {ρ : List Tree} {n : Nat} {xs : Tree} (h : ListSat ρ n xs) :
    ∀ {a b : Tree}, env_has_eq_m xs a b = Tree.leaf → ∃ t, Den ρ a t ∧ Den ρ b t := by
  induction h with
  | nil => intro a b e; exact Tree.noConfusion e
  | @cons _ l e0 hl _ ih =>
    intro a b e
    rcases selT_cases e with ⟨h1, h2⟩ | ⟨_, hr⟩
    · obtain ⟨_, htag⟩ := and_inv h1
      obtain ⟨a0, b0, t, rfl, ha, hb⟩ := layer_inv2 hl (tree_eq_inv _ _ htag)
      rcases selT_cases h2 with ⟨hm, _⟩ | ⟨_, hr⟩
      · rcases or_inv hm with h3 | h3
        · obtain ⟨h4, h5⟩ := and_inv h3
          have e4 := tree_eq_inv _ _ h4; have e5 := tree_eq_inv _ _ h5; subst e4; subst e5
          exact ⟨t, ha, hb⟩
        · obtain ⟨h4, h5⟩ := and_inv h3
          have e4 := tree_eq_inv _ _ h4; have e5 := tree_eq_inv _ _ h5; subst e4; subst e5
          exact ⟨t, hb, ha⟩
      · exact ih hr
    · exact ih hr
  | cons_wsub _ _ _ _ _ _ ih => intro a b e; exact ih e

theorem has_neq_sat {ρ : List Tree} {n : Nat} {xs : Tree} (h : ListSat ρ n xs) :
    ∀ {a b : Tree}, env_has_neq_m xs a b = Tree.leaf → ∃ ta tb, Den ρ a ta ∧ Den ρ b tb ∧ ta ≠ tb := by
  induction h with
  | nil => intro a b e; exact Tree.noConfusion e
  | @cons _ l e0 hl _ ih =>
    intro a b e
    rcases selT_cases e with ⟨h1, h2⟩ | ⟨_, hr⟩
    · obtain ⟨_, htag⟩ := and_inv h1
      obtain ⟨a0, b0, ta, tb, rfl, ha, hb, hne⟩ := layer_inv10 hl (tree_eq_inv _ _ htag)
      rcases selT_cases h2 with ⟨hm, _⟩ | ⟨_, hr⟩
      · rcases or_inv hm with h3 | h3
        · obtain ⟨h4, h5⟩ := and_inv h3
          have e4 := tree_eq_inv _ _ h4; have e5 := tree_eq_inv _ _ h5; subst e4; subst e5
          exact ⟨ta, tb, ha, hb, hne⟩
        · obtain ⟨h4, h5⟩ := and_inv h3
          have e4 := tree_eq_inv _ _ h4; have e5 := tree_eq_inv _ _ h5; subst e4; subst e5
          exact ⟨tb, ta, hb, ha, fun eq => hne eq.symm⟩
      · exact ih hr
    · exact ih hr
  | cons_wsub _ _ _ _ _ _ ih => intro a b e; exact ih e

theorem w_rec_desc_sound {ρ : List Tree} {n : Nat} {xs : Tree} (hE : ListSat ρ n xs) :
    ∀ {f A F orig B0 : Tree},
      env_lookup_tagged_m xs N13 f = Tree.stem (Tree.fork (Tree.fork A F) (Tree.fork orig B0)) →
      ∃ tf TA TF to TB0 N_rec,
        n ≤ N_rec ∧ Den ρ f tf ∧ Den ρ A TA ∧ Den ρ F TF ∧ symAt ρ orig = some to ∧ Den ρ B0 TB0 ∧
        (∀ a, WDesc (BLo N_rec) TB0 a to → BLo n TA a → ∀ R, EvalsTo TF a R →
          ∃ y, EvalsTo tf a y ∧ BUp n R y) ∧
        (∀ child tc, symAt ρ child = some tc →
          env_w_desc_m xs f B0 child orig = Tree.leaf → WDesc (BLo N_rec) TB0 tc to) := by
  induction hE with
  | nil => intro f A F orig B0 h; exact Tree.noConfusion h
  | @cons _ l e0 hl _ ih =>
    intro f A F orig B0 hlu
    have hlu' : selT (selT (tree_eq_m (pair_fst_m l) N13) (tree_eq_m (pair_fst_m (pair_snd_m l)) f)
          (Tree.stem Tree.leaf)) (Tree.stem (pair_snd_m (pair_snd_m l)))
          (env_lookup_tagged_m e0 N13 f) = Tree.stem (Tree.fork (Tree.fork A F) (Tree.fork orig B0)) := hlu
    rcases selT_cases hlu' with ⟨hc, hr⟩ | ⟨hnc, hr⟩
    · obtain ⟨h1, h2⟩ := and_inv hc
      obtain ⟨f', A', F', orig', B0', tf, TA, TF, to, TB0, N_rec, rfl, hle, hf, hA, hF, ho, hB0, hp⟩ :=
        layer_inv13 hl (tree_eq_inv _ _ h1)
      have ef : f' = f := tree_eq_inv _ _ h2; subst ef
      have e_info := Tree.stem.inj hr
      injection e_info with eAF eOB
      injection eAF with eA eF
      injection eOB with eO eB
      subst eA; subst eF; subst eO; subst eB
      refine ⟨tf, TA, TF, to, TB0, N_rec, hle, hf, hA, hF, ho, hB0, hp, fun child tc _ hd => ?_⟩
      simp only [env_w_desc_m, is_fork_m, pair_fst_m, pair_snd_m, triT, tree_eq_refl, selT] at hd
      exact Tree.noConfusion hd
    · obtain ⟨tf, TA, TF, to, TB0, N_rec, hle, hf, hA, hF, ho, hB0, hp, hdesc⟩ := ih hr
      refine ⟨tf, TA, TF, to, TB0, N_rec, hle, hf, hA, hF, ho, hB0, hp, fun child tc hch hd => ?_⟩
      have hnot12 : pair_fst_m l ≠ N12 := by cases hl <;> simp [pair_fst_m, triT]
      rcases selT_cases hd with ⟨_, hd1⟩ | ⟨_, hr0⟩
      · rcases selT_cases hd1 with ⟨h13, hd2⟩ | ⟨_, hd2⟩
        · rcases selT_cases hd2 with ⟨_, hbot⟩ | ⟨_, hr0⟩
          · exact Tree.noConfusion hbot
          · exact hdesc child tc hch hr0
        · rcases selT_cases hd2 with ⟨h12, _⟩ | ⟨_, hr0⟩
          · exact absurd (tree_eq_inv _ _ h12) hnot12
          · exact hdesc child tc hch hr0
      · exact hdesc child tc hch hr0
  | @cons_wsub _ k c p B tc0 tp0 TB e0 hnk hc0 hp0 hB0 hstep _ ih =>
    intro f A F orig B0 hlu
    obtain ⟨tf, TA, TF, to, TB0, N_rec, hle, hf, hA, hF, ho, hB, hp, hdesc⟩ := ih hlu
    refine ⟨tf, TA, TF, to, TB0, N_rec, Nat.le_trans hnk hle, hf, hA, hF, ho, hB,
      fun a hd ha R hR => ?_, fun child tc hch hd => ?_⟩
    · obtain ⟨y, hy, hup⟩ := hp a hd (BLo_le hnk _ _ ha) R hR
      exact ⟨y, hy, BUp_le hnk _ _ hup⟩
    · simp only [env_w_desc_m, is_fork_m, pair_fst_m, pair_snd_m, triT, tree_eq_m, selT] at hd
      rcases selT_cases hd with ⟨hcb, hthen⟩ | ⟨_, helse⟩
      · obtain ⟨hec, heb⟩ := and_inv hcb
        have ec := tree_eq_inv _ _ hec; subst ec
        have eb := tree_eq_inv _ _ heb; subst eb
        have etc : tc0 = tc := Option.some.inj (hc0.symm.trans hch); subst etc
        have eTB : TB = TB0 := den_det hB0 hB; subst eTB
        have hstepN : WStep (BLo N_rec) TB tc0 tp0 := WStep_mono (BLo_le hle) hstep
        rcases selT_cases hthen with ⟨heo, _⟩ | ⟨_, hrec⟩
        · have eo := tree_eq_inv _ _ heo; subst eo
          have eto : tp0 = to := Option.some.inj (hp0.symm.trans ho); subst eto
          exact WDesc.single hstepN
        · exact WDesc_trans (WDesc.single hstepN) (hdesc p tp0 hp0 hrec)
      · exact hdesc child tc hch helse

-- ================================================================
-- Resolution, equality and sub-term tests
-- ================================================================

theorem resolve_body {ρ : List Tree} {n : Nat} {subst : Tree} (hS : ListSat ρ n subst)
    (R : Tree → Tree) (hR : ∀ {v t : Tree}, Den ρ v t → Den ρ (R v) t)
    {v t : Tree} (h : Den ρ v t) :
    Den ρ (selT (is_leaf_m subst) v
      (selT (v_is_sym_m v)
        (selT (is_stem_m (env_lookup_tagged_m subst N1 (pair_snd_m v)))
          (R (pair_fst_m (env_lookup_tagged_m subst N1 (pair_snd_m v)))) v) v)) t := by
  refine selT_ind (P := fun r => Den ρ r t) (fun _ => h) (fun _ => ?_)
  refine selT_ind (P := fun r => Den ρ r t) (fun hs => ?_) (fun _ => h)
  refine selT_ind (P := fun r => Den ρ r t) (fun hl => ?_) (fun _ => h)
  obtain ⟨u, rfl⟩ := v_is_sym_inv hs
  obtain ⟨v', hv'⟩ := is_stem_inv hl
  obtain ⟨l, hlay, ht, hk, hp⟩ := lookup_tagged_sat hS hv'
  obtain ⟨u0, v0, t', rfl, hu, hd⟩ := layer_inv1 hlay ht
  have e1 : u0 = u := hk
  have e2 : v0 = v' := hp
  subst e1; subst e2
  have e3 : t' = t := Option.some.inj (hu.symm.trans (den_sym_inv h))
  subst e3
  rw [hv']
  exact hR hd

theorem resolve_sound {ρ : List Tree} {n : Nat} {subst : Tree} (hS : ListSat ρ n subst) :
    ∀ (fuel : Tree) {v t : Tree}, Den ρ v t → Den ρ (resolve_head_m fuel subst v) t := by
  intro fuel
  induction fuel with
  | leaf => intro v t h; exact h
  | stem xs ih => intro v t h; exact resolve_body hS (resolve_head_m xs subst) ih h
  | fork xl xr _ ih => intro v t h; exact resolve_body hS (resolve_head_m xr subst) ih h

theorem resolve_env_sound {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env) :
    ∀ (fuel : Tree) {v t : Tree}, Den ρ v t → Den ρ (resolve_head_m fuel (pair_fst_m (pair_snd_m env)) v) t :=
  resolve_sound (envSat_subst hE)

theorem deep_body {ρ : List Tree} (RH D : Tree → Tree)
    (hRH : ∀ {v t : Tree}, Den ρ v t → Den ρ (RH v) t)
    (hD : ∀ {v t : Tree}, Den ρ v t → Den ρ (D v) t)
    {v t : Tree} (h : Den ρ v t) :
    Den ρ (selT (is_fork_m (RH v))
      (selT (tree_eq_m (pair_fst_m (RH v)) Tree.leaf) (v_stem_m (D (pair_snd_m (RH v))))
        (selT (tree_eq_m (pair_fst_m (RH v)) N1)
          (v_fork_m (D (pair_fst_m (pair_snd_m (RH v)))) (D (pair_snd_m (pair_snd_m (RH v)))))
          (selT (tree_eq_m (pair_fst_m (RH v)) N3)
            (Tree.fork N3 (Tree.fork (D (pair_fst_m (pair_snd_m (RH v)))) (D (pair_snd_m (pair_snd_m (RH v))))))
            (RH v))))
      (RH v)) t := by
  have hr := hRH h
  generalize RH v = r at hr ⊢
  refine selT_ind (P := fun x => Den ρ x t) (fun hfk => ?_) (fun _ => hr)
  obtain ⟨tg, pl, rfl⟩ := is_fork_inv hfk
  refine selT_ind (P := fun x => Den ρ x t) (fun h0 => ?_) (fun _ => ?_)
  · have e := tree_eq_inv _ _ h0; subst e
    obtain ⟨t', rfl, hc⟩ := den_stemv_inv hr
    exact den_v_stem (hD hc)
  refine selT_ind (P := fun x => Den ρ x t) (fun h1 => ?_) (fun _ => ?_)
  · have e := tree_eq_inv _ _ h1; subst e
    obtain ⟨l, r', a, b, rfl, rfl, hl, hr'⟩ := den_forkv_inv hr
    exact den_v_fork (hD hl) (hD hr')
  refine selT_ind (P := fun x => Den ρ x t) (fun h3 => ?_) (fun _ => hr)
  have e := tree_eq_inv _ _ h3; subst e
  obtain ⟨f, x, tf, tx, rfl, hf, hx, hev⟩ := den_call_inv hr
  exact Den.call (hD hf) (hD hx) hev

theorem deep_sound {ρ : List Tree} {n : Nat} {subst : Tree} (hS : ListSat ρ n subst) :
    ∀ (fuel : Tree) {v t : Tree}, Den ρ v t → Den ρ (deep_resolve_m fuel subst v) t := by
  intro fuel
  induction fuel with
  | leaf => intro v t h; exact h
  | stem xs ih =>
    intro v t h
    exact deep_body (resolve_head_m (Tree.stem xs) subst) (deep_resolve_m xs subst)
      (resolve_sound hS _) ih h
  | fork xl xr _ ih =>
    intro v t h
    exact deep_body (resolve_head_m (Tree.fork xl xr) subst) (deep_resolve_m xr subst)
      (resolve_sound hS _) ih h

theorem subterm_body {ρ : List Tree} (S : Tree → Tree → Tree)
    (hS : ∀ {a b ta tb : Tree}, Den ρ a ta → Den ρ b tb → S a b = Tree.leaf → Sub ta tb)
    {a b ta tb : Tree} (ha : Den ρ a ta) (hb : Den ρ b tb)
    (h : selT (tree_eq_m a b) Tree.leaf
      (selT (v_is_stem_m b) (S a (v_child_m b))
        (selT (v_is_fork_m b) (selT (S a (v_left_m b)) Tree.leaf (S a (v_right_m b)))
          (Tree.stem Tree.leaf))) = Tree.leaf) : Sub ta tb := by
  rcases selT_cases h with ⟨hc, _⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ hc; subst e; rw [den_det ha hb]; exact Sub.refl _
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨c, rfl, hc'⟩ := v_is_stem_sound hc hb; exact Sub.stem (hS ha hc' h)
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨x, y, rfl, hx, hy⟩ := v_is_fork_sound hc hb
    rcases or_inv h with h1 | h2
    · exact Sub.forkl (hS ha hx h1)
    · exact Sub.forkr (hS ha hy h2)
  · exact Tree.noConfusion h

theorem subterm_sound {ρ : List Tree} :
    ∀ (fuel : Tree) {a b ta tb : Tree}, Den ρ a ta → Den ρ b tb →
      v_subterm_eq_m fuel a b = Tree.leaf → Sub ta tb := by
  intro fuel
  induction fuel with
  | leaf =>
    intro a b ta tb ha hb h
    rcases selT_cases h with ⟨hc, _⟩ | ⟨_, h⟩
    · have e := tree_eq_inv _ _ hc; subst e; rw [den_det ha hb]; exact Sub.refl _
    · exact Tree.noConfusion h
  | stem xs ih => intro a b ta tb ha hb h; exact subterm_body (v_subterm_eq_m xs) ih ha hb h
  | fork xl xr _ ih => intro a b ta tb ha hb h; exact subterm_body (v_subterm_eq_m xr) ih ha hb h

theorem strict_subterm_sound {ρ : List Tree} {fuel a b ta tb : Tree}
    (ha : Den ρ a ta) (hb : Den ρ b tb)
    (h : v_strict_subterm_m fuel a b = Tree.leaf) : StrictSub ta tb := by
  unfold v_strict_subterm_m at h
  rcases selT_cases h with ⟨_, h⟩ | ⟨_, h⟩
  · exact Tree.noConfusion h
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨c, rfl, hc'⟩ := v_is_stem_sound hc hb
    exact Or.inl ⟨c, rfl, subterm_sound _ ha hc' h⟩
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨x, y, rfl, hx, hy⟩ := v_is_fork_sound hc hb
    rcases or_inv h with h1 | h2
    · exact Or.inr ⟨x, y, rfl, Or.inl (subterm_sound _ ha hx h1)⟩
    · exact Or.inr ⟨x, y, rfl, Or.inr (subterm_sound _ ha hy h2)⟩
  · exact Tree.noConfusion h

def checkBody (env : Tree) (C : Tree → Tree → Tree) (a b : Tree) : Tree :=
  selT (tree_eq_m a b) Tree.leaf
  (selT (selT (is_stem_m a) (is_stem_m b) (Tree.stem Tree.leaf)) N1
  (selT (env_has_eq_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env))))) a b) Tree.leaf
  (selT (env_has_neq_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env))))) a b) N1
  (selT (selT (v_is_leaf_m a) (selT (v_is_stem_m b) Tree.leaf (v_is_fork_m b)) (Tree.stem Tree.leaf)) N1
  (selT (selT (v_is_leaf_m b) (selT (v_is_stem_m a) Tree.leaf (v_is_fork_m a)) (Tree.stem Tree.leaf)) N1
  (selT (selT (v_is_stem_m a) (v_is_fork_m b) (Tree.stem Tree.leaf)) N1
  (selT (selT (v_is_fork_m a) (v_is_stem_m b) (Tree.stem Tree.leaf)) N1
  (selT (selT (v_is_stem_m a) (v_is_stem_m b) (Tree.stem Tree.leaf)) (C (v_child_m a) (v_child_m b))
  (selT (selT (v_is_fork_m a) (v_is_fork_m b) (Tree.stem Tree.leaf))
    (selT (tree_eq_m (C (v_left_m a) (v_left_m b)) N1) N1
    (selT (tree_eq_m (C (v_right_m a) (v_right_m b)) N1) N1
    (selT (selT (tree_eq_m (C (v_left_m a) (v_left_m b)) Tree.leaf)
        (tree_eq_m (C (v_right_m a) (v_right_m b)) Tree.leaf) (Tree.stem Tree.leaf)) Tree.leaf N2)))
    N2)))))))))

theorem check_unfold_stem (xs env a b : Tree) :
    check_eq_go_m (Tree.stem xs) env a b =
      checkBody env (check_eq_go_m xs env) (resolve_head_m (Tree.stem xs) (pair_fst_m (pair_snd_m env)) a)
        (resolve_head_m (Tree.stem xs) (pair_fst_m (pair_snd_m env)) b) := rfl

theorem check_unfold_fork (xl xr env a b : Tree) :
    check_eq_go_m (Tree.fork xl xr) env a b =
      checkBody env (check_eq_go_m xr env) (resolve_head_m (Tree.fork xl xr) (pair_fst_m (pair_snd_m env)) a)
        (resolve_head_m (Tree.fork xl xr) (pair_fst_m (pair_snd_m env)) b) := rfl

theorem check_body {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env)
    (C : Tree → Tree → Tree)
    (hC : ∀ {a b ta tb : Tree}, Den ρ a ta → Den ρ b tb →
      (C a b = Tree.leaf → ta = tb) ∧ (C a b = N1 → ta ≠ tb))
    {a b ta tb : Tree} (ha : Den ρ a ta) (hb : Den ρ b tb) :
    (checkBody env C a b = Tree.leaf → ta = tb) ∧ (checkBody env C a b = N1 → ta ≠ tb) := by
  have yes : ta = tb → ((Tree.leaf : Tree) = Tree.leaf → ta = tb) ∧ (Tree.leaf = N1 → ta ≠ tb) :=
    fun e => ⟨fun _ => e, fun h => Tree.noConfusion h⟩
  have no : ta ≠ tb → (N1 = Tree.leaf → ta = tb) ∧ (N1 = N1 → ta ≠ tb) :=
    fun e => ⟨fun h => Tree.noConfusion h, fun _ => e⟩
  have unk : (N2 = Tree.leaf → ta = tb) ∧ (N2 = N1 → ta ≠ tb) :=
    ⟨fun h => Tree.noConfusion h, fun h => by cases h⟩
  unfold checkBody
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun n1 => ?_)
  · have e := tree_eq_inv _ _ h1; subst e; exact yes (den_det ha hb)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨x, rfl⟩ := is_stem_inv h2; obtain ⟨y, rfl⟩ := is_stem_inv h3
    have e1 := den_conc_inv ha; have e2 := den_conc_inv hb; subst e1; subst e2
    refine no (fun e => n1 ?_); subst e; exact tree_eq_refl _
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨t, h2, h3⟩ := has_eq_sat (envSat_eqs hE) h1; exact yes ((den_det ha h2).trans (den_det h3 hb))
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨ta', tb', h2, h3, hne⟩ := has_neq_sat (envSat_eqs hE) h1
    exact no (fun eq => hne ((den_det h2 ha).trans (eq.trans (den_det hb h3))))
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    have e1 := v_is_leaf_sound h2 ha; subst e1
    rcases or_inv h3 with h4 | h4
    · obtain ⟨c, rfl, _⟩ := v_is_stem_sound h4 hb; exact no (fun e => Tree.noConfusion e)
    · obtain ⟨x, y, rfl, _, _⟩ := v_is_fork_sound h4 hb; exact no (fun e => Tree.noConfusion e)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    have e1 := v_is_leaf_sound h2 hb; subst e1
    rcases or_inv h3 with h4 | h4
    · obtain ⟨c, rfl, _⟩ := v_is_stem_sound h4 ha; exact no (fun e => Tree.noConfusion e)
    · obtain ⟨x, y, rfl, _, _⟩ := v_is_fork_sound h4 ha; exact no (fun e => Tree.noConfusion e)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨c, rfl, _⟩ := v_is_stem_sound h2 ha
    obtain ⟨x, y, rfl, _, _⟩ := v_is_fork_sound h3 hb; exact no (fun e => Tree.noConfusion e)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨x, y, rfl, _, _⟩ := v_is_fork_sound h2 ha
    obtain ⟨c, rfl, _⟩ := v_is_stem_sound h3 hb; exact no (fun e => Tree.noConfusion e)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨ca, rfl, hca⟩ := v_is_stem_sound h2 ha
    obtain ⟨cb, rfl, hcb⟩ := v_is_stem_sound h3 hb
    have hc := hC hca hcb
    exact ⟨fun h => congrArg Tree.stem (hc.1 h), fun h e => hc.2 h (Tree.stem.inj e)⟩
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => unk)
  obtain ⟨h2, h3⟩ := and_inv h1
  obtain ⟨la, ra, rfl, hla, hra⟩ := v_is_fork_sound h2 ha
  obtain ⟨lb, rb, rfl, hlb, hrb⟩ := v_is_fork_sound h3 hb
  have hl := hC hla hlb; have hr := hC hra hrb
  refine selT_ind (P := fun r => (r = Tree.leaf → Tree.fork la ra = Tree.fork lb rb) ∧
    (r = N1 → Tree.fork la ra ≠ Tree.fork lb rb)) (fun h4 => ?_) (fun _ => ?_)
  · exact no (fun e => hl.2 (tree_eq_inv _ _ h4) (Tree.fork.inj e).1)
  refine selT_ind (P := fun r => (r = Tree.leaf → Tree.fork la ra = Tree.fork lb rb) ∧
    (r = N1 → Tree.fork la ra ≠ Tree.fork lb rb)) (fun h4 => ?_) (fun _ => ?_)
  · exact no (fun e => hr.2 (tree_eq_inv _ _ h4) (Tree.fork.inj e).2)
  refine selT_ind (P := fun r => (r = Tree.leaf → Tree.fork la ra = Tree.fork lb rb) ∧
    (r = N1 → Tree.fork la ra ≠ Tree.fork lb rb)) (fun h4 => ?_) (fun _ => unk)
  obtain ⟨h5, h6⟩ := and_inv h4
  have e1 := hl.1 (tree_eq_inv _ _ h5); have e2 := hr.1 (tree_eq_inv _ _ h6)
  subst e1; subst e2; exact yes rfl

theorem check_eq_sound {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env) :
    ∀ (fuel : Tree) {a b ta tb : Tree}, Den ρ a ta → Den ρ b tb →
      (check_eq_go_m fuel env a b = Tree.leaf → ta = tb) ∧
      (check_eq_go_m fuel env a b = N1 → ta ≠ tb) := by
  intro fuel
  induction fuel with
  | leaf => intro a b ta tb _ _; exact ⟨fun h => Tree.noConfusion h, fun h => by cases h⟩
  | stem xs ih =>
    intro a b ta tb ha hb; rw [check_unfold_stem]
    exact check_body hE _ ih (resolve_env_sound hE _ ha) (resolve_env_sound hE _ hb)
  | fork xl xr _ ih =>
    intro a b ta tb ha hb; rw [check_unfold_fork]
    exact check_body hE _ ih (resolve_env_sound hE _ ha) (resolve_env_sound hE _ hb)

theorem env_lookup_memo_sound {ρ : List Tree} {n0 n : Nat} {full_env : Tree}
    (hFull : EnvSat ρ n0 full_env) {cur : Tree} (hCur : ListSat ρ n cur) :
    ∀ {fl f x tf tx u : Tree}, Den ρ f tf → Den ρ x tx →
      env_lookup_memo_m cur fl full_env f x = Tree.stem u →
      ∃ tu, symAt ρ u = some tu ∧ EvalsTo tf tx tu := by
  induction hCur with
  | nil => intro _ _ _ _ _ _ _ _ h; exact Tree.noConfusion h
  | @cons _ l e0 hl _ ih =>
    intro fl f x tf tx u hf hx h
    rcases selT_cases h with ⟨h9, h1⟩ | ⟨_, hrec⟩
    · obtain ⟨_, htag⟩ := and_inv h9
      obtain ⟨f0, x0, u0, tf0, tx0, tu0, rfl, hf0, hx0, hu0, hev⟩ :=
        layer_inv9 hl (tree_eq_inv _ _ htag)
      rcases selT_cases h1 with ⟨hmatch, hret⟩ | ⟨_, hrec⟩
      · have eu : u0 = u := Tree.stem.inj hret; subst eu
        obtain ⟨hmf, hmx⟩ := and_inv hmatch
        have ef_eq : tf0 = tf := by
          rcases or_inv hmf with heq | hceq
          · have e := tree_eq_inv _ _ heq; subst e; exact den_det hf0 hf
          · obtain ⟨_, hce⟩ := and_inv hceq
            exact (check_eq_sound hFull fl hf0 hf).1 (tree_eq_inv _ _ hce)
        have ex_eq : tx0 = tx := by
          rcases or_inv hmx with heq | hceq
          · have e := tree_eq_inv _ _ heq; subst e; exact den_det hx0 hx
          · obtain ⟨_, hce⟩ := and_inv hceq
            exact (check_eq_sound hFull fl hx0 hx).1 (tree_eq_inv _ _ hce)
        subst ef_eq; subst ex_eq
        exact ⟨tu0, hu0, hev⟩
      · exact ih hf hx hrec
    · exact ih hf hx hrec
  | cons_wsub hnk _ _ _ _ _ ih =>
    intro fl f x tf tx u hf hx h
    exact ih hf hx h

-- ================================================================
-- Assumptions (`assume_ty`) & Wait-Closures
-- ================================================================

theorem assume_eq_pair_sound {ρ : List Tree} {M : Nat} {env a0 b0 t : Tree}
    (hE : EnvSat ρ M env) (hda : Den ρ a0 t) (hdb : Den ρ b0 t) :
    EnvSat ρ M (assume_eq_pair_m env a0 b0) := by
  unfold assume_eq_pair_m
  have hda' := resolve_env_sound hE (natToTree 16) hda
  have hdb' := resolve_env_sound hE (natToTree 16) hdb
  generalize resolve_head_m (natToTree 16) (pair_fst_m (pair_snd_m env)) a0 = ra at hda' ⊢
  generalize resolve_head_m (natToTree 16) (pair_fst_m (pair_snd_m env)) b0 = rb at hdb' ⊢
  refine selT_ind (P := EnvSat ρ M) (fun h2 => ?_) (fun _ => ?_)
  · exact absurd rfl ((check_eq_sound hE _ hda' hdb').2 (tree_eq_inv _ _ h2))
  · refine selT_ind (P := EnvSat ρ M) (fun _ => hE) (fun _ => ?_)
    have hbaseEq := envSat_push_eqs hE (LayerSat.eq hda' hdb')
    refine selT_ind (P := EnvSat ρ M) (fun ha => ?_) (fun _ => ?_)
    · refine selT_ind (P := EnvSat ρ M) (fun _ => ?_) (fun _ => hbaseEq)
      obtain ⟨ua, rfl⟩ := v_is_sym_inv ha
      have hua : symAt ρ ua = some t := by cases hda'; assumption
      exact envSat_push_subst hbaseEq (LayerSat.subst hua hdb')
    · refine selT_ind (P := EnvSat ρ M) (fun hb => ?_) (fun _ => hbaseEq)
      refine selT_ind (P := EnvSat ρ M) (fun _ => ?_) (fun _ => hbaseEq)
      obtain ⟨ub, rfl⟩ := v_is_sym_inv hb
      have hub : symAt ρ ub = some t := by cases hdb'; assumption
      exact envSat_push_subst hbaseEq (LayerSat.subst hub hda')

theorem is_wait_of_sound {ρ : List Tree} {h tv T : Tree}
    (hw : is_wait_of_m h tv = Tree.leaf) (hT : Den ρ tv T) :
    ∃ p, T = Tree.fork (Tree.stem h) (Tree.fork Tree.leaf p) ∧ Den ρ (v_right_m (v_right_m tv)) p := by
  unfold is_wait_of_m at hw
  obtain ⟨hfk, h1⟩ := and_inv hw
  obtain ⟨hst, h2⟩ := and_inv h1
  obtain ⟨heq, hk⟩ := and_inv h2
  obtain ⟨tl, tr, rfl, htl, htr⟩ := v_is_fork_sound hfk hT
  obtain ⟨c, rfl, hc⟩ := v_is_stem_sound hst htl
  have e1 := tree_eq_inv _ _ heq
  rw [e1] at hc
  have e2 := den_conc_inv hc; subst e2
  obtain ⟨p, rfl, hp⟩ := v_k_shaped_sound hk htr
  exact ⟨p, rfl, hp⟩

theorem Ty_wait_dat_sound {ρ : List Tree} {n : Nat} {env h tv T : Tree}
    (hE : EnvSat ρ n env) (hw : is_wait_of_m h tv = Tree.leaf) (hT : Den ρ tv T) :
    ∃ p, T = Tree.fork (Tree.stem h) (Tree.fork Tree.leaf p) ∧ Den ρ (Ty_wait_dat_m env tv) p := by
  obtain ⟨p, rfl, hp⟩ := is_wait_of_sound hw hT
  exact ⟨p, rfl, resolve_env_sound hE (natToTree 16) hp⟩

theorem Ty_wait_pair_sound {ρ : List Tree} {n : Nat} {env h tv T p : Tree}
    (hE : EnvSat ρ n env) (hw : Ty_wait_pair_m env h tv = Tree.stem p) (hT : Den ρ tv T) :
    ∃ a b ta tb, p = Tree.fork a b ∧
      T = Tree.fork (Tree.stem h) (Tree.fork Tree.leaf (Tree.fork ta tb)) ∧
      Den ρ a ta ∧ Den ρ b tb := by
  unfold Ty_wait_pair_m at hw
  rcases selT_cases hw with ⟨hiw, h1⟩ | ⟨_, hf⟩
  · obtain ⟨dp, rfl, hdp⟩ := Ty_wait_dat_sound hE hiw hT
    rcases selT_cases h1 with ⟨hfk, hst⟩ | ⟨_, hf⟩
    · obtain ⟨ta, tb, rfl, hda, hdb⟩ := v_is_fork_sound hfk hdp
      exact ⟨_, _, ta, tb, (Tree.stem.inj hst).symm, rfl, hda, hdb⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem Ty_univ_level_sound {ρ : List Tree} {n : Nat} {env tv T k : Tree}
    (hE : EnvSat ρ n env) (hw : Ty_univ_level_m env tv = Tree.stem k) (hT : Den ρ tv T) :
    ∃ k0 : Nat, k = natToTree k0 ∧ T = tUniv k0 := by
  unfold Ty_univ_level_m at hw
  rcases selT_cases hw with ⟨hiw, h1⟩ | ⟨_, hf⟩
  · obtain ⟨dp, rfl, hdp⟩ := Ty_wait_dat_sound hE hiw hT
    rcases selT_cases h1 with ⟨hc, hst⟩ | ⟨_, hf⟩
    · obtain ⟨hconc, hnat⟩ := and_inv hc
      obtain ⟨kv, hkv⟩ := is_stem_inv hconc
      rw [hkv] at hdp hnat hst; simp only [pair_fst_m, triT] at hnat hst
      have ekv := den_conc_inv hdp; subst ekv
      obtain ⟨k0, rfl⟩ := Nat_inv hnat
      exact ⟨k0, (Tree.stem.inj hst).symm, rfl⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem Ty_is_pred_not_wait {ρ : List Tree} {fl tv T hw : Tree}
    (hp : Ty_is_pred_go_m fl tv = Tree.leaf) (hT : Den ρ tv T)
    (hcheck : ∀ c, Den ρ (v_child_m (v_left_m tv)) c →
      check_eq_go_m fl t_empty_env (v_child_m (v_left_m tv)) (Tree.stem t_Eq_h) = N1 →
      check_eq_go_m fl t_empty_env (v_child_m (v_left_m tv)) (Tree.stem t_Sigma_h) = N1 →
      check_eq_go_m fl t_empty_env (v_child_m (v_left_m tv)) (Tree.stem t_Pi_h) = N1 →
      check_eq_go_m fl t_empty_env (v_child_m (v_left_m tv)) (Tree.stem t_Univ_h) = N1 →
      check_eq_go_m fl t_empty_env (v_child_m (v_left_m tv)) (Tree.stem t_W_h) = N1 →
      c ≠ hw) :
    ∀ p, T ≠ Tree.fork (Tree.stem hw) (Tree.fork Tree.leaf p) := by
  intro p e
  unfold Ty_is_pred_go_m at hp
  rcases or_inv hp with hl | h1
  · rw [v_is_leaf_sound hl hT] at e; exact Tree.noConfusion e
  rcases or_inv h1 with hs | hfk_rest
  · obtain ⟨_, hs', _⟩ := v_is_stem_sound hs hT; rw [hs'] at e; exact Tree.noConfusion e
  obtain ⟨hfk, hdisj⟩ := and_inv hfk_rest
  obtain ⟨tl, tr, rfl, htl, htr⟩ := v_is_fork_sound hfk hT
  injection e with el er
  rcases or_inv hdisj with hll | h2
  · rw [v_is_leaf_sound hll htl] at el; exact Tree.noConfusion el
  rcases or_inv h2 with hlf | h3
  · obtain ⟨_, _, el2, _, _⟩ := v_is_fork_sound hlf htl; rw [el2] at el; exact Tree.noConfusion el
  rcases or_inv h3 with hnk | h4
  · exact v_not_k_sound hnk htr p er
  obtain ⟨hst, hne⟩ := and_inv h4
  obtain ⟨hne1, hne⟩ := and_inv hne
  obtain ⟨hne2, hne⟩ := and_inv hne
  obtain ⟨hne3, hne⟩ := and_inv hne
  obtain ⟨hne4, hne5⟩ := and_inv hne
  obtain ⟨c, ec, hc⟩ := v_is_stem_sound hst htl
  rw [ec] at el; injection el with ec'
  exact hcheck c hc (tree_eq_inv _ _ hne1) (tree_eq_inv _ _ hne2) (tree_eq_inv _ _ hne3)
    (tree_eq_inv _ _ hne4) (tree_eq_inv _ _ hne5) ec'

theorem Ty_is_pred_sound {ρ : List Tree} {fl tv T : Tree}
    (hp : Ty_is_pred_go_m fl tv = Tree.leaf) (hT : Den ρ tv T) : IsPredShape T := by
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · exact Ty_is_pred_not_wait hp hT (fun _ hc h1 _ _ _ _ =>
      (check_eq_sound (n := 0) EnvSat.empty fl hc (Den.conc t_Eq_h)).2 h1)
  · exact Ty_is_pred_not_wait hp hT (fun _ hc _ h2 _ _ _ =>
      (check_eq_sound (n := 0) EnvSat.empty fl hc (Den.conc t_Sigma_h)).2 h2)
  · exact Ty_is_pred_not_wait hp hT (fun _ hc _ _ h3 _ _ =>
      (check_eq_sound (n := 0) EnvSat.empty fl hc (Den.conc t_Pi_h)).2 h3)
  · exact Ty_is_pred_not_wait hp hT (fun _ hc _ _ _ h4 _ =>
      (check_eq_sound (n := 0) EnvSat.empty fl hc (Den.conc t_Univ_h)).2 h4)
  · exact Ty_is_pred_not_wait hp hT (fun _ hc _ _ _ _ h5 =>
      (check_eq_sound (n := 0) EnvSat.empty fl hc (Den.conc t_W_h)).2 h5)

theorem Ty_assume_val_sound {ρ : List Tree} {M : Nat} {env tv vv a T : Tree}
    (hE : EnvSat ρ M env) (hvv : Den ρ vv a) (hT : Den ρ tv T)
    (hB : BUp (M + 1) T a) : EnvSat ρ M (Ty_assume_val_m env tv vv) := by
  unfold Ty_assume_val_m
  refine selT_ind (P := EnvSat ρ M) (fun _ => hE) (fun _ => ?_)
  have hT' := resolve_env_sound hE (natToTree 16) hT
  generalize resolve_head_m (natToTree 16) (pair_fst_m (pair_snd_m env)) tv = tv' at hT' ⊢
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨X, rfl⟩ := v_is_sym_inv h1
    refine selT_ind (P := EnvSat ρ M) (fun h2 => ?_) (fun _ => hE)
    obtain ⟨u, rfl⟩ := v_is_sym_inv h2
    refine selT_ind (P := EnvSat ρ M) (fun _ => ?_) (fun _ => hE)
    exact envSat_push_facts hE (LayerSat.abs (den_sym_inv hvv) (den_sym_inv hT') (BUp_le (Nat.le_succ M) _ _ hB))
  refine selT_ind (P := EnvSat ρ M) (fun hwe => ?_) (fun _ => ?_)
  · obtain ⟨ab, hab⟩ := is_stem_inv hwe
    obtain ⟨a1, b1, ta, tb, rfl, rfl, hda, hdb⟩ := Ty_wait_pair_sound hE hab hT'
    rw [hab]; simp only [pair_fst_m, pair_snd_m, triT]
    have hUp := BUp_upK hB
    rw [show Tree.fork (Tree.stem t_Eq_h) (Tree.fork Tree.leaf (Tree.fork ta tb)) = tEq ta tb from rfl, tyKind_eq] at hUp
    obtain ⟨e3, e4⟩ : a = Tree.leaf ∧ ta = tb := hUp
    subst e3; subst e4
    have hE1 := assume_eq_pair_sound hE hda hdb
    refine selT_ind (P := EnvSat ρ M) (fun h2 => ?_) (fun _ => hE1)
    obtain ⟨u, rfl⟩ := v_is_sym_inv h2
    exact envSat_push_subst hE1 (LayerSat.subst (den_sym_inv hvv) (Den.conc _))
  refine selT_ind (P := EnvSat ρ M) (fun hws => ?_) (fun _ => ?_)
  · obtain ⟨af, haf⟩ := is_stem_inv hws
    obtain ⟨a1, f1, ta, tb, rfl, rfl, hda, hdb⟩ := Ty_wait_pair_sound hE haf hT'
    rw [haf]; simp only [pair_fst_m, pair_snd_m, triT]
    have hUp := BUp_upK hB
    rw [show Tree.fork (Tree.stem t_Sigma_h) (Tree.fork Tree.leaf (Tree.fork ta tb)) = tSigma ta tb from rfl, tyKind_sigma] at hUp
    exact envSat_push_facts hE (LayerSat.sigma hvv hda hdb hUp)
  refine selT_ind (P := EnvSat ρ M) (fun hwp => ?_) (fun _ => ?_)
  · obtain ⟨af, haf⟩ := is_stem_inv hwp
    obtain ⟨a1, f1, ta, tb, rfl, rfl, hda, hdb⟩ := Ty_wait_pair_sound hE haf hT'
    rw [haf]; simp only [pair_fst_m, pair_snd_m, triT]
    have hUp := BUp_upK hB
    rw [show Tree.fork (Tree.stem t_Pi_h) (Tree.fork Tree.leaf (Tree.fork ta tb)) = tPi ta tb from rfl, tyKind_pi] at hUp
    exact envSat_push_facts hE (LayerSat.pi hvv hda hdb hUp)
  refine selT_ind (P := EnvSat ρ M) (fun hwu => ?_) (fun _ => ?_)
  · obtain ⟨kv, hkv⟩ := is_stem_inv hwu
    obtain ⟨k, rfl, rfl⟩ := Ty_univ_level_sound hE hkv hT'
    rw [hkv]
    have hUp := BUp_upK hB
    rw [tyKind_univ] at hUp
    exact envSat_push_facts hE (LayerSat.univ hvv hUp)
  refine selT_ind (P := EnvSat ρ M) (fun hww => ?_) (fun _ => ?_)
  · obtain ⟨ab, hab⟩ := is_stem_inv hww
    obtain ⟨a1, b1, ta, tb, rfl, rfl, hda, hdb⟩ := Ty_wait_pair_sound hE hab hT'
    rw [hab]; simp only [pair_fst_m, pair_snd_m, triT]
    have hUp := BUp_upK hB
    rw [show Tree.fork (Tree.stem t_W_h) (Tree.fork Tree.leaf (Tree.fork ta tb)) = tW ta tb from rfl, tyKind_w] at hUp
    exact envSat_push_facts hE (LayerSat.w hvv hda hdb hUp)
  · refine selT_ind (P := EnvSat ρ M) (fun hps => ?_) (fun _ => hE)
    have hpred := Ty_is_pred_sound hps hT'
    have hUp := BUp_upK hB
    rw [tyKind_pred hpred] at hUp
    refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨hk, hf⟩ := and_inv h1
      obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hT'
      have e := tree_eq_inv _ _ hf
      rw [e] at hw
      have e2 := den_conc_inv hw
      subst e2
      exact absurd hUp K_eval_false_absurd
    refine selT_ind (P := EnvSat ρ M) (fun _ => hE) (fun _ => ?_)
    exact envSat_push_pred hE (LayerSat.pred hvv hT' hUp)

theorem Ty_assume_sound {ρ : List Tree} {M : Nat} {env tv u a T : Tree}
    (hE : EnvSat ρ M env) (hu : symAt ρ u = some a) (hT : Den ρ tv T)
    (hB : BUp (M + 1) T a) : EnvSat ρ M (Ty_assume_m env tv u) :=
  Ty_assume_val_sound hE (Den.sym hu) hT hB

-- ================================================================
-- Machine stepping (`m_step_env`, `m_steps_env`, `eval_mach`, `m_apply_arg`)
-- ================================================================

theorem reaches_evals_inv {f x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run f x fs) r) : ∃ y, EvalsTo f x y ∧ Reaches (mDeliver y fs) r :=
  (reaches_append_iff (mStart f x) fs r).mp h

theorem cut_apply {p x y : Tree} (h : EvalsTo (pair_snd_m p) x y) :
    EvalsTo (Tree.fork (Tree.stem t_b_as_apply) (Tree.fork Tree.leaf p)) x y :=
  evals_S (evals_S (evals_K _ _) (evals_stem _ _) (evals_stem _ _)) (evals_K _ _)
    (evals_S (pair_snd_l1 p) (evals_K _ _) h)

theorem Ty_assume_verified_sound {ρ : List Tree} {M : Nat} {env T_v val_v : Tree}
    (hE : EnvSat ρ M env) (hB : BUp (M + 1) T_v val_v) :
    EnvSat ρ M (Ty_assume_verified_m env T_v val_v) := by
  unfold Ty_assume_verified_m
  have hE1 : EnvSat ρ M (Ty_assume_val_m env (Tree.stem T_v) (Tree.stem val_v)) :=
    Ty_assume_val_sound hE (Den.conc val_v) (Den.conc T_v) hB
  refine selT_ind (P := EnvSat ρ M) (fun hwp => ?_) (fun _ => hE1)
  obtain ⟨af, haf⟩ := is_stem_inv hwp
  have haf' : Ty_wait_pair_m t_empty_env t_Pi_h (Tree.stem T_v) = Tree.stem af := haf
  obtain ⟨a1, f1, ta, tb, rfl, eT, hda, hdb⟩ := Ty_wait_pair_sound (ρ := ρ) (n := 0) EnvSat.empty haf' (Den.conc T_v)
  rw [haf]; simp only [pair_fst_m, pair_snd_m, triT]
  have hUp := BUp_upK hB
  rw [eT, show Tree.fork (Tree.stem t_Pi_h) (Tree.fork Tree.leaf (Tree.fork ta tb)) = tPi ta tb from rfl, tyKind_pi] at hUp
  have hcut : ∀ a, BLo M ta a → ∀ B, EvalsTo tb a B → ∃ y, EvalsTo (b_as_m T_v val_v) a y ∧ BUp M B y := by
    intro a ha B hB
    obtain ⟨y, hy, hBy⟩ := hUp a ha B hB
    exact ⟨y, cut_apply (p := Tree.fork T_v val_v) hy, hBy⟩
  exact envSat_push_facts hE1 (LayerSat.pi (Den.conc (b_as_m T_v val_v)) hda hdb hcut)

theorem cut_reaches {p x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (pair_snd_m p) x fs) r) :
    Reaches (Machine.run (Tree.fork (Tree.stem t_b_as_apply) (Tree.fork Tree.leaf p)) x fs) r := by
  obtain ⟨y, hy, hd⟩ := reaches_evals_inv h
  exact reaches_of_evalsTo _ _ _ _ _ (cut_apply hy) hd

theorem cut_apply_inv {p x y : Tree}
    (h : EvalsTo (Tree.fork (Tree.stem t_b_as_apply) (Tree.fork Tree.leaf p)) x y) :
    EvalsTo (pair_snd_m p) x y := by
  unfold EvalsTo mStart at h ⊢
  have h1 : mStep (Machine.run (Tree.fork (Tree.stem t_b_as_apply) (Tree.fork Tree.leaf p)) x []) =
      Machine.run t_b_as_apply x [Frame.s (Tree.fork Tree.leaf p) x] := rfl
  have h2 : mStep (Machine.run t_b_as_apply x [Frame.s (Tree.fork Tree.leaf p) x]) =
      Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem t_pair_snd)), Frame.s (Tree.fork Tree.leaf p) x] := rfl
  have h3 : mSettle (Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem t_pair_snd)), Frame.s (Tree.fork Tree.leaf p) x]) =
      Machine.run (Tree.fork (Tree.stem t_pair_snd) (Tree.fork Tree.leaf x)) p [] := by
    rw [mSettle_stem]
    change mSettle (Machine.run (Tree.stem (Tree.stem t_pair_snd)) (Tree.fork Tree.leaf x)
      [Frame.s (Tree.fork Tree.leaf p) x]) = _
    rw [mSettle_stem]
    exact mSettle_fork _ _ _ _
  rw [reaches_iff_step, h1, reaches_iff_step, h2, ← reaches_of_settle, h3] at h
  have h4 : mStep (Machine.run (Tree.fork (Tree.stem t_pair_snd) (Tree.fork Tree.leaf x)) p []) =
      Machine.run t_pair_snd p [Frame.s (Tree.fork Tree.leaf x) p] := rfl
  rw [reaches_iff_step, h4] at h
  obtain ⟨r1, hr1, hd⟩ := reaches_evals_inv h
  have er1 : r1 = pair_snd_m p := evalsTo_det hr1 (pair_snd_l1 p)
  subst er1
  exact deliver_S_K_inv hd

theorem cut_reaches_inv {p x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (Tree.fork (Tree.stem t_b_as_apply) (Tree.fork Tree.leaf p)) x fs) r) :
    Reaches (Machine.run (pair_snd_m p) x fs) r := by
  obtain ⟨y, hy, hd⟩ := reaches_evals_inv h
  exact reaches_of_evalsTo _ _ _ _ _ (cut_apply_inv hy) hd

theorem fix_sig_stem : ∃ c0, t_fix_sig = Tree.stem c0 := ⟨_, rfl⟩

theorem tEq_eval_true_inv {a b v : Tree} (h : EvalsTo (tEq a b) v tTrue) :
    v = Tree.leaf ∧ a = b := by
  have hev : EvalsTo (tEq a b) v (Eq_h_m v (Tree.fork a b)) :=
    evals_S (Eq_h_l1 v) (evals_K _ _) (Eq_h_l2 v (Tree.fork a b))
  have eq : Eq_h_m v (Tree.fork a b) = Tree.leaf := evalsTo_det hev h
  cases v with
  | leaf =>
    have h2 : selT (tree_eq_m a b) Tree.leaf (Tree.stem Tree.leaf) = Tree.leaf := eq
    rcases selT_cases h2 with ⟨ht, _⟩ | ⟨_, hf⟩
    · exact ⟨rfl, tree_eq_inv a b ht⟩
    · exact Tree.noConfusion hf
  | stem _ => exact Tree.noConfusion eq
  | fork _ _ => exact Tree.noConfusion eq

theorem m_step_core_sim {ρ : List Tree} {f x st tf tx : Tree} {fs : List Frame}
    (hf : Den ρ f tf) (hx : Den ρ x tx) (hst : DenStack ρ st fs) :
    Sim ρ (m_step_core_go_m (Tree.stem Tree.leaf) f x st) (Machine.run tf tx fs) := by
  unfold m_step_core_go_m
  refine selT_ind (P := fun m => Sim ρ m (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h1 hf]
    exact sim_trans (sim_deliver hst (den_v_stem hx)) (fun _ hr => reaches_run_leaf hr)
  refine selT_ind (P := fun m => Sim ρ m (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h1 hf
    exact sim_trans (sim_deliver hst (den_v_fork hc hx)) (fun _ hr => reaches_run_stem hr)
  refine selT_ind (P := fun m => Sim ρ m (Machine.run tf tx fs)) (fun h1 => ?_)
    (fun _ => sim_den (DenMach.stuck hf hx hst))
  obtain ⟨a, b, rfl, ha, hb⟩ := v_is_fork_sound h1 hf
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork a b) tx fs)) (fun h2 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h2 ha]
    exact sim_trans (sim_deliver hst hb) (fun _ hr => reaches_run_fork hr)
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork a b) tx fs)) (fun h2 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h2 ha
    exact sim_s_mach hc hb hx hst
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork a b) tx fs)) (fun h2 => ?_)
    (fun _ => sim_den (DenMach.stuck hf hx hst))
  obtain ⟨l, s, rfl, hl, hs⟩ := v_is_fork_sound h2 ha
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork (Tree.fork l s) b) tx fs)) (fun h3 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h3 hx]
    exact sim_trans (sim_deliver hst hl) (fun _ hr => reaches_run_fork hr)
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork (Tree.fork l s) b) tx fs)) (fun h3 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h3 hx
    exact ⟨_, DenMach.run hs hc hst, fun _ hr => reaches_run_fork hr⟩
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork (Tree.fork l s) b) tx fs)) (fun h3 => ?_)
    (fun _ => sim_den (DenMach.stuck hf hx hst))
  obtain ⟨u, v, rfl, hu, hv⟩ := v_is_fork_sound h3 hx
  exact ⟨_, DenMach.run hb hu (DenStack.to hv hst), fun _ hr => reaches_run_fork hr⟩

theorem m_step_core_inv {ρ : List Tree} {f x st tf tx : Tree} {fs : List Frame}
    (hf : Den ρ f tf) (hx : Den ρ x tx) (hst : DenStack ρ st fs)
    (hr : Reaches (Machine.run tf tx fs) tTrue) :
    InvSim ρ (m_step_core_go_m Tree.leaf f x st) := by
  unfold m_step_core_go_m
  refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h1 hf] at hr
    exact inv_deliver hst (den_v_stem hx) (reaches_run_leaf_inv hr)
  refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h1 hf
    exact inv_deliver hst (den_v_fork hc hx) (reaches_run_stem_inv hr)
  refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩)
  obtain ⟨a, b, rfl, ha, hb⟩ := v_is_fork_sound h1 hf
  refine selT_ind (P := InvSim ρ) (fun h2 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h2 ha] at hr
    exact inv_deliver hst hb (reaches_run_fork_inv hr)
  refine selT_ind (P := InvSim ρ) (fun h2 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h2 ha
    exact inv_s_mach hc hb hx hst hr
  refine selT_ind (P := InvSim ρ) (fun h2 => ?_) (fun _ => Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩)
  obtain ⟨l, s, rfl, hl, hs⟩ := v_is_fork_sound h2 ha
  refine selT_ind (P := InvSim ρ) (fun h3 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h3 hx] at hr
    exact inv_deliver hst hl (reaches_run_fork_inv hr)
  refine selT_ind (P := InvSim ρ) (fun h3 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h3 hx
    exact Or.inr ⟨_, DenMach.run hs hc hst, reaches_run_fork_inv hr⟩
  refine selT_ind (P := InvSim ρ) (fun h3 => ?_) (fun _ => Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩)
  obtain ⟨u, v, rfl, hu, hv⟩ := v_is_fork_sound h3 hx
  exact Or.inr ⟨_, DenMach.run hb hu (DenStack.to hv hst), reaches_run_fork_inv hr⟩

theorem m_step_env_sim {ρ : List Tree} {n : Nat} {fl env m : Tree} {M : Machine}
    (hE : EnvSat ρ n env) (hS : Sim ρ m M) :
    Sim ρ (m_step_env_m fl env (Tree.stem Tree.leaf) m) M := by
  obtain ⟨M', hd, hreach⟩ := hS
  cases hd with
  | done hv => exact ⟨_, DenMach.done hv, hreach⟩
  | stuck hf hx hst => exact ⟨_, DenMach.stuck hf hx hst, hreach⟩
  | @run f0 x0 st tf tx fs hf0 hx0 hst =>
    refine sim_trans (M := Machine.run tf tx fs) ?_ hreach
    unfold m_step_env_m
    have hrun_tag : v_is_fork_v_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))) = Tree.leaf := rfl
    rw [hrun_tag]
    have hpf1 : pair_fst_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st)))) = f0 := rfl
    have hpf2 : pair_fst_m (pair_snd_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))) = x0 := rfl
    have hpf3 : pair_snd_m (pair_snd_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))) = st := rfl
    rw [hpf1, hpf2, hpf3]; simp only [selT]
    have hf := resolve_env_sound hE (natToTree 16) hf0
    have hx := resolve_env_sound hE (natToTree 16) hx0
    generalize resolve_head_m (natToTree 16) (pair_fst_m (pair_snd_m env)) f0 = f at hf ⊢
    generalize resolve_head_m (natToTree 16) (pair_fst_m (pair_snd_m env)) x0 = x at hx ⊢
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨u, hu⟩ := is_stem_inv h1
      obtain ⟨tu, hsu, hev⟩ := env_lookup_memo_sound hE hE.memo hf hx hu
      rw [hu]
      exact sim_trans (sim_deliver hst (Den.sym hsu)) (fun _ hr => reaches_of_evalsTo _ _ _ _ _ hev hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨l, hlay, ht, hk1, hk2⟩ := has_pair_sat hE.pred h1
      obtain ⟨k0, P0, t0, tP0, rfl, hk0, hP0, hev⟩ := layer_inv3 hlay ht
      have e1 : k0 = x := hk1; have e2 : P0 = f := hk2; subst e1; subst e2
      rw [den_det hx hk0, den_det hf hP0]
      exact sim_trans (sim_deliver hst (Den.conc _)) (fun _ hr => reaches_of_evalsTo _ _ _ _ _ hev hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · rw [v_is_leaf_sound h1 hf]
      exact sim_trans (sim_deliver hst (den_v_stem hx)) (fun _ hr => reaches_run_leaf hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h1 hf
      exact sim_trans (sim_deliver hst (den_v_fork hc hx)) (fun _ hr => reaches_run_stem hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound h1 hf
      exact sim_trans (sim_deliver hst hw) (fun _ hr => reaches_run_fork hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ h1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      exact sim_trans (sim_deliver hst hx) (fun _ hr => reaches_of_evalsTo _ _ _ _ _ (evals_I tx) hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨hcut, hfk⟩ := and_inv h1
      obtain ⟨p, rfl, hp⟩ := is_wait_of_sound hcut hf
      obtain ⟨a, b, rfl, _, hb⟩ := v_is_fork_sound hfk hp
      exact ⟨_, DenMach.run hb hx hst, fun _ hr => cut_reaches hr⟩
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ h1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      exact sim_trans (sim_deliver hst (Den.call (Den.conc t_tree_eq) hx (tree_eq_l1 tx)))
        (fun _ hr => reaches_of_evalsTo _ _ _ _ _ (tree_eq_l1 tx) hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨lhs, hlhs⟩ := is_stem_inv h1
      obtain ⟨txc, hxc, e3⟩ := v_teq_lhs_sound hlhs hf; subst e3
      rw [hlhs]
      refine selT_ind (P := fun m' => Sim ρ m' (Machine.run (tree_eq_c1 txc) tx fs)) (fun h2 => ?_) (fun _ => ?_)
      · have e4 := (check_eq_sound hE fl hxc hx).1 (tree_eq_inv _ _ h2); subst e4
        exact sim_trans (sim_deliver hst (Den.conc _)) (fun _ hr =>
          reaches_of_evalsTo _ _ _ _ _ (by rw [← tree_eq_refl txc]; exact tree_eq_l2 txc txc) hr)
      refine selT_ind (P := fun m' => Sim ρ m' (Machine.run (tree_eq_c1 txc) tx fs)) (fun h2 => ?_)
        (fun _ => sim_den (DenMach.stuck hf hx hst))
      have hne := (check_eq_sound hE fl hxc hx).2 (tree_eq_inv _ _ h2)
      exact sim_trans (sim_deliver hst (Den.conc _)) (fun _ hr =>
        reaches_of_evalsTo _ _ _ _ _ (by rw [← tree_eq_ne hne]; exact tree_eq_l2 txc tx) hr)
    exact m_step_core_sim hf hx hst

theorem m_step_env_inv {ρ : List Tree} {n : Nat} {fl env m : Tree}
    (hE : EnvSat ρ n env) (hI : InvSim ρ m) :
    InvSim ρ (m_step_env_m fl env Tree.leaf m) := by
  rcases hI with rfl | ⟨M', hd, hr⟩
  · exact Or.inl rfl
  cases hd with
  | done hv => exact Or.inr ⟨_, DenMach.done hv, hr⟩
  | stuck hf hx hst => exact Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩
  | @run f0 x0 st tf tx fs hf0 hx0 hst =>
    unfold m_step_env_m
    have hrun_tag : v_is_fork_v_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))) = Tree.leaf := rfl
    rw [hrun_tag]
    have hpf1 : pair_fst_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st)))) = f0 := rfl
    have hpf2 : pair_fst_m (pair_snd_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))) = x0 := rfl
    have hpf3 : pair_snd_m (pair_snd_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))) = st := rfl
    rw [hpf1, hpf2, hpf3]; simp only [selT]
    have hf := resolve_env_sound hE (natToTree 16) hf0
    have hx := resolve_env_sound hE (natToTree 16) hx0
    generalize resolve_head_m (natToTree 16) (pair_fst_m (pair_snd_m env)) f0 = f at hf ⊢
    generalize resolve_head_m (natToTree 16) (pair_fst_m (pair_snd_m env)) x0 = x at hx ⊢
    refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨u, hu⟩ := is_stem_inv h1
      obtain ⟨tu, hsu, hev⟩ := env_lookup_memo_sound hE hE.memo hf hx hu
      rw [hu]
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      rw [evalsTo_det hy hev] at hd
      exact inv_deliver hst (Den.sym hsu) hd
    refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨l, hlay, ht, hk1, hk2⟩ := has_pair_sat hE.pred h1
      obtain ⟨k0, P0, t0, tP0, rfl, hk0, hP0, hev⟩ := layer_inv3 hlay ht
      have e1 : k0 = x := hk1; have e2 : P0 = f := hk2; subst e1; subst e2
      rw [den_det hx hk0, den_det hf hP0] at hr
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      rw [evalsTo_det hy hev] at hd
      exact inv_deliver hst (Den.conc _) hd
    refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
    · rw [v_is_leaf_sound h1 hf] at hr
      exact inv_deliver hst (den_v_stem hx) (reaches_run_leaf_inv hr)
    refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h1 hf
      exact inv_deliver hst (den_v_fork hc hx) (reaches_run_stem_inv hr)
    refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound h1 hf
      exact inv_deliver hst hw (reaches_run_fork_inv hr)
    refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ h1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      rw [evalsTo_det hy (evals_I tx)] at hd
      exact inv_deliver hst hx hd
    refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨hcut, hfk⟩ := and_inv h1
      obtain ⟨p, rfl, hp⟩ := is_wait_of_sound hcut hf
      obtain ⟨a, b, rfl, _, hb⟩ := v_is_fork_sound hfk hp
      exact Or.inr ⟨_, DenMach.run hb hx hst, cut_reaches_inv hr⟩
    refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ h1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      rw [evalsTo_det hy (tree_eq_l1 tx)] at hd
      exact inv_deliver hst (Den.call (Den.conc t_tree_eq) hx (tree_eq_l1 tx)) hd
    refine selT_ind (P := InvSim ρ) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨lhs, hlhs⟩ := is_stem_inv h1
      obtain ⟨txc, hxc, e3⟩ := v_teq_lhs_sound hlhs hf; subst e3
      rw [hlhs]
      refine selT_ind (P := InvSim ρ) (fun h2 => ?_) (fun _ => ?_)
      · have e4 := (check_eq_sound hE fl hxc hx).1 (tree_eq_inv _ _ h2); subst e4
        obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
        have ey := evalsTo_det hy (tree_eq_l2 txc txc); rw [tree_eq_refl] at ey; subst ey
        exact inv_deliver hst (Den.conc _) hd
      refine selT_ind (P := InvSim ρ) (fun h2 => ?_) (fun _ => Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩)
      have hne := (check_eq_sound hE fl hxc hx).2 (tree_eq_inv _ _ h2)
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      have ey := evalsTo_det hy (tree_eq_l2 txc tx); rw [tree_eq_ne hne] at ey; subst ey
      exact inv_deliver hst (Den.conc _) hd
    refine selT_ind (P := InvSim ρ) (fun _ => Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩) (fun _ => ?_)
    exact m_step_core_inv hf hx hst hr

theorem m_steps_env_sim {ρ : List Tree} {n : Nat} {fl env : Tree} (hE : EnvSat ρ n env) :
    ∀ (steps : Tree) {m : Tree} {M : Machine}, Sim ρ m M →
      Sim ρ (m_steps_env_m fl env (Tree.stem Tree.leaf) steps m) M := by
  intro steps
  induction steps with
  | leaf => intro m M hS; exact hS
  | stem xs ih =>
    intro m M hS
    show Sim ρ (selT (tree_eq_m (pair_fst_m m) N1) (m_steps_env_go_m xs fl env (Tree.stem Tree.leaf)
      (m_step_env_m fl env (Tree.stem Tree.leaf) m)) m) M
    refine selT_ind (P := fun r => Sim ρ r M) (fun _ => ih (m_step_env_sim hE hS)) (fun _ => hS)
  | fork xl xr _ ih =>
    intro m M hS
    show Sim ρ (selT (tree_eq_m (pair_fst_m m) N1) (m_steps_env_go_m xr fl env (Tree.stem Tree.leaf)
      (m_step_env_m fl env (Tree.stem Tree.leaf) m)) m) M
    refine selT_ind (P := fun r => Sim ρ r M) (fun _ => ih (m_step_env_sim hE hS)) (fun _ => hS)

theorem m_steps_env_inv {ρ : List Tree} {n : Nat} {fl env : Tree} (hE : EnvSat ρ n env) :
    ∀ (steps : Tree) {m : Tree}, InvSim ρ m →
      InvSim ρ (m_steps_env_m fl env Tree.leaf steps m) := by
  intro steps
  induction steps with
  | leaf => intro m hI; exact hI
  | stem xs ih =>
    intro m hI
    show InvSim ρ (selT (tree_eq_m (pair_fst_m m) N1) (m_steps_env_go_m xs fl env Tree.leaf
      (m_step_env_m fl env Tree.leaf m)) m)
    refine selT_ind (P := InvSim ρ) (fun _ => ih (m_step_env_inv hE hI)) (fun _ => hI)
  | fork xl xr _ ih =>
    intro m hI
    show InvSim ρ (selT (tree_eq_m (pair_fst_m m) N1) (m_steps_env_go_m xr fl env Tree.leaf
      (m_step_env_m fl env Tree.leaf m)) m)
    refine selT_ind (P := InvSim ρ) (fun _ => ih (m_step_env_inv hE hI)) (fun _ => hI)

theorem eval_mach_sim {ρ : List Tree} {n : Nat} {fl env steps m0 v : Tree} {M : Machine}
    (hE : EnvSat ρ n env) (hS : Sim ρ m0 M)
    (he : eval_mach_m fl env steps m0 = Tree.stem v) :
    ∃ t, Reaches M t ∧ Den ρ v t := by
  unfold eval_mach_m at he
  have hS1 := m_steps_env_sim (fl := fl) hE steps (sim_resume hS)
  generalize m_steps_env_m fl env (Tree.stem Tree.leaf) steps (m_resume_m m0) = m1 at hS1 he
  rcases selT_cases he with ⟨hd, hst⟩ | ⟨_, hf⟩
  · obtain ⟨v1, rfl⟩ := v_is_stem_v_inv hd
    have ev : resolve_head_m (natToTree 16) (pair_fst_m (pair_snd_m env)) v1 = v := Tree.stem.inj hst
    obtain ⟨M', hdm, hreach⟩ := hS1
    cases hdm with
    | done hv1 =>
      subst ev
      exact ⟨_, hreach _ (reaches_done _), resolve_env_sound hE (natToTree 16) hv1⟩
  · exact Tree.noConfusion hf

theorem eval_goal_sim {ρ : List Tree} {n : Nat} {fl env goal steps p : Tree} {M_T M_v : Machine}
    (hE : EnvSat ρ n env) (hST : Sim ρ (pair_fst_m goal) M_T) (hSv : Sim ρ (pair_snd_m goal) M_v)
    (he : eval_goal_m fl env goal steps = Tree.stem p) :
    ∃ tv vv T t, p = Tree.fork tv vv ∧
      Reaches M_T T ∧ Den ρ tv T ∧ Reaches M_v t ∧ Den ρ vv t := by
  unfold eval_goal_m at he
  rcases selT_cases he with ⟨h1, h2⟩ | ⟨_, hf⟩
  · obtain ⟨tv, htv⟩ := is_stem_inv h1
    rcases selT_cases h2 with ⟨h3, h4⟩ | ⟨_, hf⟩
    · obtain ⟨vv, hvv⟩ := is_stem_inv h3
      rw [htv, hvv] at h4
      obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
      obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
      exact ⟨tv, vv, T, t, (Tree.stem.inj h4).symm, hRT, hDT, hRt, hDt⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem unfold_fix_app_sim {ρ : List Tree} {f x tf tx : Tree}
    (hf : Den ρ f tf) (hx : Den ρ x tx) :
    Sim ρ (unfold_fix_app_m f x) (Machine.run tf tx []) := by
  unfold unfold_fix_app_m
  refine selT_ind (P := fun m => Sim ρ m (Machine.run tf tx [])) (fun hfix => ?_)
    (fun _ => sim_den (DenMach.run hf hx DenStack.nil))
  unfold is_fix_val_m at hfix
  obtain ⟨hfk, hrest⟩ := and_inv hfix
  obtain ⟨hl, _⟩ := and_inv hrest
  obtain ⟨a, b, rfl, ha, hb⟩ := v_is_fork_sound hfk hf
  have ea := tree_eq_inv _ _ hl; rw [ea] at ha; have ea2 := den_conc_inv ha; subst ea2
  obtain ⟨c0, hc0⟩ := fix_sig_stem
  rw [hc0] at ha ⊢
  have hc : Den ρ (v_child_m (v_left_m f)) c0 := by
    rw [ea]
    show Den ρ (v_child_m (Tree.stem t_fix_sig)) c0
    rw [hc0]; exact Den.conc c0
  exact sim_s_mach hc hb hx DenStack.nil

theorem learn_stuck_sound {ρ : List Tree} {M : Nat} {env q w tq tw : Tree}
    (hE : EnvSat ρ M env) (hq : Den ρ q tq) (hw : Den ρ w tw) (hev : EvalsTo tq tw tTrue) :
    EnvSat ρ M (learn_stuck_m env q w) := by
  unfold learn_stuck_m
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨lhs, hlhs⟩ := is_stem_inv h1
    obtain ⟨txc, hxc, e3⟩ := v_teq_lhs_sound hlhs hq; subst e3
    rw [hlhs]; simp only [pair_fst_m, triT]
    have e4 : tree_eq_m txc tw = Tree.leaf := evalsTo_det (tree_eq_l2 txc tw) hev
    have e5 : txc = tw := tree_eq_inv txc tw e4; subst e5
    exact assume_eq_pair_sound hE hxc hw
  · refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => hE)
    obtain ⟨u, rfl⟩ := v_is_sym_inv h1
    exact envSat_push_pred hE (LayerSat.pred hw hq hev)

theorem Nat_natToTree : ∀ n : Nat, Nat_m (natToTree n) = Tree.leaf := by
  intro n
  induction n with
  | zero => rfl
  | succ k ih => exact ih

theorem symAt_nat_lt : ∀ (ρ : List Tree) {u : Tree},
    Nat_m u = Tree.leaf → nat_lt_m u (lenT ρ) = Tree.leaf → ∃ t, symAt ρ u = some t := by
  intro ρ
  induction ρ with
  | nil =>
    intro u hu hlt
    obtain ⟨n, rfl⟩ := Nat_inv hu
    cases n with
    | zero => exact Tree.noConfusion hlt
    | succ _ => exact Tree.noConfusion hlt
  | cons a r ih =>
    intro u hu hlt
    obtain ⟨n, rfl⟩ := Nat_inv hu
    cases n with
    | zero => exact ⟨a, rfl⟩
    | succ m => exact ih (Nat_natToTree m) hlt

private theorem v_wf_body {ρ : List Tree} (W : Tree → Tree)
    (hW : ∀ {v : Tree}, W v = Tree.leaf → ∃ t, Den ρ v t) {v : Tree}
    (h : selT (is_stem_m v) Tree.leaf
      (selT (v_is_stem_v_m v) (W (pair_snd_m v))
        (selT (v_is_fork_v_m v)
          (selT (is_fork_m (pair_snd_m v))
            (selT (W (pair_fst_m (pair_snd_m v))) (W (pair_snd_m (pair_snd_m v))) (Tree.stem Tree.leaf))
            (Tree.stem Tree.leaf))
          (selT (v_is_sym_m v) (selT (Nat_m (pair_snd_m v)) (nat_lt_m (pair_snd_m v) (lenT ρ)) (Tree.stem Tree.leaf))
            (selT (v_is_call_m v)
              (selT (is_fork_m (pair_snd_m v))
                (selT (tree_eq_m (pair_fst_m (pair_snd_m v)) (Tree.stem t_tree_eq)) (W (pair_snd_m (pair_snd_m v))) (Tree.stem Tree.leaf))
                (Tree.stem Tree.leaf))
              (Tree.stem Tree.leaf))))) = Tree.leaf) : ∃ t, Den ρ v t := by
  rcases selT_cases h with ⟨hc, _⟩ | ⟨_, h1⟩
  · obtain ⟨c, rfl⟩ := is_stem_inv hc; exact ⟨c, Den.conc c⟩
  rcases selT_cases h1 with ⟨hs, hw⟩ | ⟨_, h2⟩
  · obtain ⟨c, rfl⟩ := v_is_stem_v_inv hs
    obtain ⟨t, ht⟩ := hW hw; exact ⟨Tree.stem t, Den.stemv ht⟩
  rcases selT_cases h2 with ⟨hf, hw⟩ | ⟨_, h3⟩
  · obtain ⟨p, rfl⟩ := v_is_fork_v_inv hf
    obtain ⟨hpfk, hw'⟩ := and_inv hw
    obtain ⟨l, r, rfl⟩ := is_fork_inv hpfk
    obtain ⟨hw1, hw2⟩ := and_inv hw'
    obtain ⟨a, ha⟩ := hW hw1; obtain ⟨b, hb⟩ := hW hw2
    exact ⟨Tree.fork a b, Den.forkv ha hb⟩
  rcases selT_cases h3 with ⟨hsym, hn⟩ | ⟨_, h4⟩
  · obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
    obtain ⟨hnat, hlt⟩ := and_inv hn
    obtain ⟨t, ht⟩ := symAt_nat_lt ρ hnat hlt
    exact ⟨t, Den.sym ht⟩
  rcases selT_cases h4 with ⟨hcall, hcw⟩ | ⟨_, hf⟩
  · obtain ⟨p, rfl⟩ := v_is_call_inv hcall
    obtain ⟨hpfk, hcw'⟩ := and_inv hcw
    obtain ⟨f, a, rfl⟩ := is_fork_inv hpfk
    obtain ⟨hteq, hwa⟩ := and_inv hcw'
    have ef : f = Tree.stem t_tree_eq := tree_eq_inv _ _ hteq
    subst ef
    obtain ⟨ta, hta⟩ := hW hwa
    exact ⟨tree_eq_c1 ta, Den.call (Den.conc t_tree_eq) hta (tree_eq_l1 ta)⟩
  · exact Tree.noConfusion hf

theorem v_wf_den {ρ : List Tree} : ∀ (fuel : Tree) {v : Tree},
    v_wf_m fuel (lenT ρ) v = Tree.leaf → ∃ t, Den ρ v t := by
  intro fuel
  induction fuel with
  | leaf => intro _ h; exact Tree.noConfusion h
  | stem xs ih => intro v h; exact v_wf_body (v_wf_m xs (lenT ρ)) ih h
  | fork xl xr _ ih => intro v h; exact v_wf_body (v_wf_m xr (lenT ρ)) ih h

end DispCore
