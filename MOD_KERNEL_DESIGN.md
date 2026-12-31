# Unified `Mod` Architecture: Typed Effects, Power-Kernel Certificates, and Model Semantics

*Revision 5 (Final) — reviewed across 4 rounds of static and live-tested probes; all blockers resolved, core snippets live-verified; awaiting go-ahead before implementation.*

## 1. Goal & Motivation

Unify four currently fragmented mechanisms in `disp` under one model-oriented design inspired by **Lawvere's functorial semantics** ($\mathrm{Mod} : \mathbf{Th}^{\mathrm{op}} \to \mathbf{Cat}$):

1. **Regular program effects** ([`core/eff.disp`](core/eff.disp) is untyped `Eff`; [`lib/surface_core.disp`](lib/surface_core.disp) defines `Free(Op, Resp, R)` without algebraic laws).
2. **Derived type-theory extensions / peelers** (`Sigma`, `Refine`, `Path`, [`lib/theories/refinement.disp`](lib/theories/refinement.disp), [`lib/theories/cubical.disp`](lib/theories/cubical.disp), [`lib/theories/trie_memo_checker.disp`](lib/theories/trie_memo_checker.disp), `keeps` automation).
3. **Core kernel capabilities & `Cert` DAGs** ([`core/kernel.disp`](core/kernel.disp): `Cap`, `dispatch_row`, `cert_walk`, `check_cert`).
4. **Power-hierarchy extension kernels** ([`core/power_kernels.disp`](core/power_kernels.disp): `H_SUPER .. H_VOPENKA`, which currently bypass `Cert` via `check_power := check_eff` with no dependency DAGs and no import policy).

Under this design, every effect signature and kernel tier is paired with explicit laws / model interfaces:
- **Syntax** lives in `Free(Op, Resp, R)` (free signature trees; equational quotients are modeled via observational equivalence / carrier laws rather than primitive HIT quotients).
- **Handlers, runtimes, and external soundness proofs** are **models** (`ModOn(T, C)` / `Mod(T)` internally; `TySem` / `ExtUncondInhabits` / `OmegaInaccModel .. VopenkaModel` externally in Lean/Rocq).
- **Peelers, verified fast checkers, and module imports** induce contravariant model maps (`ModHom` / `Interp` internally; `Cert` import checking at the kernel boundary).
- **Effect incompatibility** (`FileTh` vs `AmbTh` over a shared observable resource counter) is proved as an ordinary uninhabitedness theorem (`ModJoin(FileTh, AmbTh, SameUses, C) -> Empty`), without ad-hoc conflict blacklists or leaky `Once` tags.

---

## 2. How Higher-Power Kernels, External Verification, and Gödel Fit into `Mod`

### 2.1 External Formalizations as Semantic Model Witnesses

A Lean 4 or Rocq 9 formalization externally connects an executable `.disp` checker to semantic models:

- **Unconditional tiers (`H_FULL`, `H_INTENSIONAL`, `H_SUPER`, `H_MAHLO`, `H_PI3`, `H_IMPRED`):**
  [`core/lean/Proofs.lean`](core/lean/Proofs.lean) and [`core/lean/ExtProofs.lean`](core/lean/ExtProofs.lean) construct closed realizability models (`TySem`, `SuperSem`, `MahloSem`, `Pi3Sem`, `IPropSem`) with **zero additional axioms** beyond each verifier's documented baseline (Lean 4 Init `[propext, Quot.sound]`; closed Rocq 9 declarations). Note that [`SemInhabits`](core/lean/Semantics.lean) is conditional on type formation/interpretation (`EffTy`).
- **Relative tiers (`H_CLASSICAL`, `H_TG`, `H_LC_MAHLO`, `H_MEAS`, `H_WOODIN`, `H_VOPENKA`):**
  [`core/lean/ExtSpec.lean:241-383`](core/lean/ExtSpec.lean) defines tree-closure model interfaces (`OmegaInaccModel`, `TGModel`, `ClassicalMahloModel`, `MeasurableModel`, `WoodinModel`, `VopenkaModel`) and proves specific consistency and anti-cheat consequences (`RelSound`, no self-membership, and classical double-negation elimination for `SmallType` predicates) parameterized over any inhabitant of the corresponding model record, with zero global axioms.
- Lean's `extends` chain (`VopenkaModel -> WoodinModel -> MeasurableModel -> ClassicalMahloModel -> TGModel -> OmegaInaccModel`) directly mirrors the contravariant restriction $\iota^* : \mathrm{Mod}(\mathbb{T}_2) \to \mathrm{Mod}(\mathbb{T}_1)$ along tier inclusions (`PowerTier.le`).

### 2.2 Two Axes of Kernel Modes (Deductive Hierarchy vs. Policy / World Flavor)

Kernel modes form a **2D preorder** (capability lists form a preorder under `row_subset` prior to quotienting by membership equivalence):

1. **Deductive tier ladder (vertical):**
   `Core` $\le$ `Super` $\le$ `Mahlo` $\le$ `Pi3` $\le$ `Impred` $\le$ `Classical` $\le$ `TG` $\le$ `LCMahlo` $\le$ `Meas` $\le$ `Woodin` $\le$ `Vopenka`.
   - *Precision note (matching [`core/tiers.json:6`](core/tiers.json)):* [`ExtRelSpec.strict_sep`](core/lean/ExtSpec.lean) establishes strict **deductive separation** of accepted judgments between tiers, and the model records form an increasing closure hierarchy over trees. Equivalence in consistency strength to the named set theories (`ZFC + ...`) remains unproved; the model records are explicit closure interfaces rather than interpretations of ZFC.
2. **Capability policies & world flavors (horizontal):**
   - **Incomparable capability policies (combinable):** `ROW_IND` and `ROW_ELIM` are incomparable policies (neither implies the other), **not** mutually contradictory — [`ROW_HYBRID`](core/kernel.disp) combines them and [`core/lean/Proofs.lean:27-42`](core/lean/Proofs.lean) verifies `H_HYBRID`.
   - **Restrictive refinements (nested, not disjoint):** Adding classical `LEM` restricts constructive models to a sub-class rather than contradicting the constructive core.
   - **Genuinely incompatible world principles (disjoint models):** Structural `Eq` in `disp` already distinguishes compiled function closures independently of `Cap.Intensional` (which adds `IntensionalOp.Split` / `SplitEq` structural tree-splitting rules). Combining intensional function-tree discrimination with function extensionality (`FunExt`) yields an empty shared model class.

### 2.3 Precise Role of Gödel / Löb

Gödel's Second Incompleteness Theorem and Löb's Theorem constrain **internal consistency and reflection** for sufficiently strong, recursively enumerable theories satisfying the standard derivability conditions (and do not by themselves prove that any specific tree-closure record in `ExtSpec.lean` is unconstructible in Lean without an interpretation theorem). Architecturally, this separates four regimes cleanly:

| Regime | Trusted mechanism | How it fits `Mod` |
|---|---|---|
| Base checker (`core/min_kernel.disp`, `core/kernel.disp`) | Externally verified once in Lean 4 & Rocq 9 | Avoids self-certification; anchors `CertifiedTransfer` ([`CATEGORICAL_SOUNDNESS_PLAN.md`](CATEGORICAL_SOUNDNESS_PLAN.md)). |
| Regular program effects (`State`/`Log` in `ROW_ELIM`, `File`/`Amb` in `ROW_FULL`) | Checked inside `disp` (`ROW_DATA` / `ROW_FULL` / `ROW_ELIM`) | Concrete models `Mod(T)` and incompatibility proofs `ModJoin(...) -> Empty` live completely inside `disp`. |
| Peelers & verified fast checkers (`Refine`, `trie_memo_checker.disp`) | Checked inside `disp` against base kernel | Relative translations (`ModHom` / `CertifiedTransfer`); zero TCB growth. |
| Power-hierarchy tiers (`core/power_kernels.disp`) | Externally verified in Lean/Rocq (unconditional for `Super..Impred`, relative to model records for `Classical..Vopenka`) | Enforced via `check_power_cert` reusing `cert_walk` over `ROW_FULL` core deps (note: power certs cannot depend on `ROW_ELIM` modules such as Layer 1 runners, and erased classical witnesses never enter core `LPi` assumptions). |

*Terminology note:* In Layer 1 (`lib/theory.disp`), `Mod(T)` is a **type of model objects**, `ModHom` is a carrier-preserving model transformation, and `Interp` is an arbitrary model map. Full functoriality into $\mathbf{Cat}$ additionally requires model homomorphisms and preservation laws, which can be layered on later without changing `Theory` or `ModOn`.

---

## 3. Four-Layer Architecture

| Layer | Files | Responsibility | Verification Boundary |
|---|---|---|---|
| **Layer 0a — Minimal Reference Kernel** | [`core/min_kernel.disp`](core/min_kernel.disp) (**untouched**) | 819-LOC base reference checker for `CertifiedTransfer`. | Lean/Rocq (`MinSpec`, `MinProofs`), C checker. |
| **Layer 0b — Core & Power-Tier Certificates** | [`core/kernel.disp`](core/kernel.disp) (**untouched**), [`core/power_kernels.disp`](core/power_kernels.disp) (`check_power_cert`), [`core/export.py`](core/export.py), [`lib/frontend/cli.disp`](lib/frontend/cli.disp), [`boot/disp-boot/src/lib.rs`](boot/disp-boot/src/lib.rs), [`core/verify_ext.sh`](core/verify_ext.sh), [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ) | Bring all 10 power tiers into `Cert` DAGs via a 10-line tier-only `check_power_cert` reusing existing `cert_walk` over `ROW_FULL` core deps — zero `lift.py` changes and zero `dispatch_tier` / `H_*` hash churn! | `core/verify.sh --strict`, `core/flat.sh`, `core/verify_ext.sh --strict` (updated audit), `cargo test` (`boot/disp-boot`), `disp core-export --ext --check`, `core/chk/test.py` negative stem-mode tests. |
| **Layer 1 — Typed `Mod` Core** | `lib/theory.disp` (**`ROW_DATA`**), `lib/theory_run.disp` (`ROW_ELIM`), narrow Fix B in [`lib/theories/auto.disp`](lib/theories/auto.disp) (Phase 1b, for `peel_free` only) | First-class `Sig`, `Alg`, `Theory`, `ModOn`, `Mod`, component-model `ModPair` / `ModJoin` + `SumSig`, `ModHom`, `Interp`, `SynTrans`, plus `w_rec` runners (`eval_op`, `free_bind`, `run_mod`, `pull_alg`, `PreservesLaws`, `hom_of_trans`, `peel_free`, `run_linear`). | Checked by `check_cert` (`ROW_DATA` $\subseteq$ both `ROW_FULL` and `ROW_ELIM`). |
| **Layer 2 — Concrete Effect Theories** | `lib/eff_state_log.disp` (`ROW_ELIM`), `lib/eff_file_amb.disp` (`ROW_FULL`), optional `lib/theories/tyop_mod.disp` | Non-vacuous pointwise `StateTh` + `LogTh` `PreservesLaws` (`ROW_ELIM`); genuine `Theory` values `FileTh`, `AmbTh`, and `ModJoin(FileTh, AmbTh, SameUses, C) -> Empty` (`ROW_FULL`, zero `ROW_HYBRID` needed!). | Checked by `check_cert`. |

---

## 4. Detailed Design: Layer 0b — Tier-Only `check_power_cert` in `core/power_kernels.disp`

### 4.1 Why Tier-Only `check_power_cert` Beats a New Recursive Walker in Phase 2

Two independent probe findings converge on a dramatically cleaner Phase 2 design:
1. **Soundness (`lem_witness` counterexample):** `H_CLASSICAL` accepts erased `lem_witness` at `Fn(Fn(Fn(Unit, Empty), Empty), Unit)`. With `dn := {f} => f(t)`, `delayed(lem_witness, dn)` evaluates to `3` (failing `Unit`), yet installing `lem_witness` via `Ty.assume_verified` lets both `H_FULL` and `H_CLASSICAL` accept `delayed(lem_witness, dn) : Unit -> Unit`! Therefore, Phase 2 power dependencies must **not** install core `env` facts.
2. **Simplicity:** Since Phase 2 power dependencies install zero `env` facts anyway, recursing into power dependencies buys nothing yet — and a 2-axis mode would also expose `tier_rule` row-labeling bypasses (`Rule.Fn`/`Rule.W` don't inspect `row`) and `lift.py` wrapper-skipping on `dispatch_tier`.

Instead, Phase 2 uses a **10-line, non-recursive `check_power_cert`** over a stem-tagged tier mode `t(tier)` with fixed `ROW_FULL` core dependencies:

```disp
/// Certified power-tier checker (`mode = t(tier)` for power tiers, plain row for core).
/// Reuses `cert_walk` directly for core dependencies:
///   - `cert_walk(t(pair(ROW_FULL, empty_env)), deps)` enforces `row_subset(dep.row, ROW_FULL)` on
///     every dependency (rejecting stems / power deps, `ROW_INTENSIONAL`, and `ROW_ELIM`),
///     recursively checks each core dependency, and installs genuine core `BLo` facts via `Ty.assume_verified`.
///   - All 10 `H_SUPER .. H_VOPENKA` and `dispatch_tier` hashes stay 100% unchanged!
check_power_cert := {c} =>
    if let Stem(tier) = Cert.row(c) {
        let (_, deps, ty, val, pf) := c
        is_fork(c) && is_fork(c.snd) && is_fork(c.snd.snd) && is_fork(c.snd.snd.snd) &&
        Nat(tier) && nat_le(tier, Tier.Vopenka.fst) &&
        if let Stem(env) = cert_walk(t(pair(ROW_FULL, empty_env)), deps) {
            let goal := goal_call(v_conc(ty), v_conc(val))
            eff_engine(dispatch_tier(tier), pf, Req.new(Ctx.new(env, 0), goal, pf))
        } else { false }
    } else { check_cert(c) }
```

**Why this is strictly superior for Phase 2:**
- **Zero changes** to [`core/kernel.disp`](core/kernel.disp), [`core/kernel.lock.json`](core/kernel.lock.json), [`core/lift.py`](core/lift.py), [`core/export_witness.py`](core/export_witness.py), `dispatch_tier`, or any of `H_SUPER .. H_VOPENKA`!
- **All soundness & policy checks hold automatically:**
  - `Power -> Power` (`lem_witness`) rejected by `row_subset(t(cl), ROW_FULL) = false` inside `cert_walk`.
  - `Power -> Core` rejected by `row_subset(t(cl), ROW_INTENSIONAL) = false` inside `check_cert`.
  - `ROW_INTENSIONAL -> Power` and `ROW_ELIM -> Power` rejected by `row_subset(..., ROW_FULL) = false`.
  - `ROW_BASE` / `ROW_IND` / `ROW_FULL` core certs flow upward cleanly into any tier `0..9`, with memo-cached `cert_walk(t, dep)` sharing intact.
  - Malformed stem payloads (e.g., `t(t)` non-canonical / out-of-range tier) rejected by `Nat(tier) && nat_le(tier, Tier.Vopenka.fst)`.
- **Minimal Lean 4 & Rocq 9 proof diff:** Directly composes existing [`cert_walk_ok`](core/lean/Proofs.lean) (instantiated at `max(n, proofSize dep)`, plus [`import_product_sound`](core/lean/Proofs.lean) and [`envSat_le`](core/lean/Model.lean) for `ExtEnvSat.allCore`, plus [`ExtEnvSat.replace`](core/lean/ExtProofs.lean) for the 3 extension-fact fields) with existing `ExtProofs` tier soundness theorems!
- **Clean path to Phase 3:** When Phase 3 introduces `ExtElem`-safe closed power-to-power facts (explicitly excluding erased witnesses), adding a recursive `power_cert_walk` builds cleanly on top.

### 4.2 Complete Lockfile Migration Inventory (All 6 Integration Sites)

1. [`core/power_kernels.disp`](core/power_kernels.disp): add `check_power_cert`; keep `dispatch_tier`, `H_SUPER .. H_VOPENKA`, and `check_power := check_eff` unchanged (preserving [`lib/theories/power_auto.disp:32`](lib/theories/power_auto.disp) and [`core/tiers.json`](core/tiers.json)).
2. [`core/export.py:70-82, 147, 184-193`](core/export.py): switch [`core/power_kernels.lock.json`](core/power_kernels.lock.json)'s `rootDef` / `rootSha256` to **`check_power_cert`**, update the generated `ExtTree` root banner at line 147, and keep `check_power`, `dispatch_tier`, and `H_SUPER .. H_VOPENKA` pinned.
3. [`lib/frontend/cli.disp:470-497`](lib/frontend/cli.disp): add `check_power_cert` to `CLI_EXT_PINNED` and set `root_nm := if (is_ext) { "check_power_cert" } else { "check_cert" }` at line 497.
4. [`boot/disp-boot/src/lib.rs:1220-1243`](boot/disp-boot/src/lib.rs): update `stage0_power_kernels_matches_cryptographic_lockfile` to verify `check_power_cert`'s `rootSha256` alongside `check_power`, `dispatch_tier`, and `H_SUPER .. H_VOPENKA`.
5. [`core/verify_ext.sh:106, 162`](core/verify_ext.sh): extend the Lean `--strict` axiom audit at line 106 to cover the new certificate soundness theorems, and update the Rocq `--strict` closed-declaration count at line 162 from `22` to `22 + N` matching added `Print Assumptions` checks in `core/rocq/ExtProofs.v`.
6. [`TYPE_SYSTEM.typ:46`](TYPE_SYSTEM.typ): update the documented extension root name from `check_power` to `check_power_cert`.

### 4.3 Mandatory Layer 0b Regression Tests

1. **Classical `lem_witness` regression test (non-vacuous, hand-written proof — live-verified!):**
   - Use **`delayed(lem_witness, dn)`** ([`core/eff.disp:33`](core/eff.disp), `dn := {f} => f(t)`) with an explicit hand-written `PiOp.Check` + `PiOp.App` proof (auto search doesn't synthesize it, and a literal lambda would constant-fold to `(t, 3)`).
   - **Positive control (mandatory):** Verify `eff_engine` accepts that proof under `Ty.assume_verified(empty_env, lem_ty, lem_witness)` in both `H_FULL` and `H_CLASSICAL`.
   - **Negative assertions:** Verify `check_power_cert` rejects importing `lem_s` into both `t(Tier.Classical.fst)` and `ROW_FULL`, and rejects `lem_witness` under `t(Tier.Impred.fst)`.
2. **Policy tests:** `ROW_BASE` core cert flows upward into `t(0)`; `ROW_ELIM` and `ROW_INTENSIONAL` core certs rejected as power deps; malformed stem `t(t)` rejected.
3. **C checker tests ([`core/chk/test.py`](core/chk/test.py)):** Add explicit negative tests confirming `disp_chk` rejects `t(tier)` stem modes and malformed payloads.

---

## 5. Detailed Design: Layer 1 — Typed `Mod` Library & Minimal `auto.disp` Fix B

### 5.1 Why Component-Model Joins (`ModPair` / `ModJoin`) Replace Intensional `Sum`

In intensional `disp`, `Eq` compares compiled tree representations, so a naive `Sum(T1, T2)` that wraps an algebra into `alg_in(true, alg)` **disproves `sum_univ`** (counterexample):
```disp
Pin : Theory := ((Empty, {_o} => Unit), {_C, alg} => Eq(alg, t))
pin_model : ModOn(Pin, Unit) := (t, t)
no_pin : Mod(Sum(Pin, Pin)) -> Empty := {m} => m.snd.snd.fst
```

**Solution:** Represent combined models directly as **component models on the same carrier `C`** (`ModPair` and `ModJoin`), and derive the combined operational algebra (`pair_alg` / `join_alg` over `SumSig`) separately. Projections, pairing (`pair_univ` — verified on two `Pin` models!), and derived operational handlers require **zero function extensionality** and **zero prover changes**. *(The `Pin` snippet is kept as a documented design test.)*

### 5.2 `lib/theory.disp` (Verified under `ROW_DATA` $\subseteq$ `ROW_FULL` $\cap$ `ROW_ELIM`)

Using `ROW_DATA` (`[Cap.Pi, Cap.Univ, Cap.W]`) allows **both** `ROW_FULL` modules (`lib/eff_file_amb.disp`) and `ROW_ELIM` modules (`lib/theory_run.disp`, `lib/eff_state_log.disp`) to import `lib/theory.disp` directly.

All 21 definitions below are **live-verified under `ROW_DATA` with zero prover edits**:

```disp
raw let elab_settings := cons(pair("seed_row", ROW_DATA), elab_settings)

Sig : Type_1 := Sigma(Type_0, {Op} => Op -> Type_0)
Alg : Sig -> Type_0 -> Type_0 := {S, C} => Pi(S.fst, {o} => (S.snd(o) -> C) -> C)
Theory : Type_1 := Sigma(Sig, {S} => Pi(Type_0, {C} => Alg(S, C) -> Type_0))
ModOn : {T : Theory} -> Type_0 -> Type_0 := {T, C} => Sigma(Alg(T.fst, C), {alg} => T.snd(C, alg))
Mod : Theory -> Type_1 := {T} => Sigma(Type_0, {C} => ModOn(T, C))

ModPair : Theory -> Theory -> Type_0 -> Type_0 :=
	{T1, T2, C} => Pair(ModOn(T1, C), ModOn(T2, C))

ModJoin : {T1 : Theory} -> {T2 : Theory} ->
	Pi(Type_0, {C} => ModOn(T1, C) -> ModOn(T2, C) -> Type_0) -> Type_0 -> Type_0 :=
	{T1, T2, Rel, C} => Sigma(ModOn(T1, C), {m1} => Sigma(ModOn(T2, C), {m2} => Rel(C, m1, m2)))

SumSig : Sig -> Sig -> Sig :=
	{S1, S2} => (Sigma(Bool, {b} => if (b) { S1.fst } else { S2.fst }),
	             {s} => if (s.fst) { S1.snd(s.snd) } else { S2.snd(s.snd) })

pair_inl  : {T1 : Theory} -> {T2 : Theory} -> {C : Type_0} -> ModPair(T1, T2, C) -> ModOn(T1, C) := {_T1, _T2, _C, p} => p.fst
pair_inr  : {T1 : Theory} -> {T2 : Theory} -> {C : Type_0} -> ModPair(T1, T2, C) -> ModOn(T2, C) := {_T1, _T2, _C, p} => p.snd
pair_univ : {T1 : Theory} -> {T2 : Theory} -> {C : Type_0} -> ModOn(T1, C) -> ModOn(T2, C) -> ModPair(T1, T2, C) := {_T1, _T2, _C, m1, m2} => (m1, m2)
pair_alg  : {T1 : Theory} -> {T2 : Theory} -> {C : Type_0} -> ModPair(T1, T2, C) -> Alg(SumSig(T1.fst, T2.fst), C) :=
	{_T1, _T2, _C, p, s, k} => if (s.fst) { p.fst.fst(s.snd, k) } else { p.snd.fst(s.snd, k) }

join_inl : {T1 : Theory} -> {T2 : Theory} ->
	{Rel : Pi(Type_0, {C} => ModOn(T1, C) -> ModOn(T2, C) -> Type_0)} ->
	{C : Type_0} -> ModJoin(T1, T2, Rel, C) -> ModOn(T1, C) := {_T1, _T2, _Rel, _C, j} => j.fst

join_inr : {T1 : Theory} -> {T2 : Theory} ->
	{Rel : Pi(Type_0, {C} => ModOn(T1, C) -> ModOn(T2, C) -> Type_0)} ->
	{C : Type_0} -> ModJoin(T1, T2, Rel, C) -> ModOn(T2, C) := {_T1, _T2, _Rel, _C, j} => j.snd.fst

join_alg : {T1 : Theory} -> {T2 : Theory} ->
	{Rel : Pi(Type_0, {C} => ModOn(T1, C) -> ModOn(T2, C) -> Type_0)} ->
	{C : Type_0} -> ModJoin(T1, T2, Rel, C) -> Alg(SumSig(T1.fst, T2.fst), C) :=
	{_T1, _T2, _Rel, _C, j, s, k} => if (s.fst) { j.fst.fst(s.snd, k) } else { j.snd.fst.fst(s.snd, k) }

ModHom : Theory -> Theory -> Type_1 := {T1, T2} => Pi(Type_0, {C} => ModOn(T2, C) -> ModOn(T1, C))
Interp : Theory -> Theory -> Type_1 := {T1, T2} => Mod(T2) -> Mod(T1)
hom_id : {T : Theory} -> ModHom(T, T) := {_T, _C, m} => m
hom_comp : {T1 : Theory} -> {T2 : Theory} -> {T3 : Theory} ->
	ModHom(T1, T2) -> ModHom(T2, T3) -> ModHom(T1, T3) := {_T1, _T2, _T3, f, g, C, m3} => f(C, g(C, m3))
interp_comp : {T1 : Theory} -> {T2 : Theory} -> {T3 : Theory} ->
	Interp(T1, T2) -> Interp(T2, T3) -> Interp(T1, T3) := {_T1, _T2, _T3, f, g, m3} => f(g(m3))

SynTrans : Sig -> Sig -> Type_0 :=
	{S1, S2} => Pi(S1.fst, {o} => Free(S2.fst, S2.snd, S1.snd(o)))
```

### 5.3 `lib/theory_run.disp` (`ROW_ELIM` — `Free` Execution & Peelers)

Probes showed why `eval_alg` failed inside `pull_alg`: ignoring `S`, `R`, `C` compiled `eval_alg` to `K(K(K core))`, which `m_deliver_go` drops without emitting a step! Unpacking `Op, Resp` and keeping `Op` live with `seq` fixes **`pull_alg`, `run_mod`, `free_bind`, `PreservesLaws`, and `hom_of_trans` on the unmodified prover** (all live-verified):

```disp
raw let elab_settings := cons(pair("seed_row", ROW_ELIM), elab_settings)

eval_op : {Op : Type_0} -> {Resp : Op -> Type_0} -> {R : Type_0} -> {C : Type_0} ->
	(R -> C) -> Pi(Op, {o} => (Resp(o) -> C) -> C) -> Free(Op, Resp, R) -> C :=
	{Op, _P, _R, _C, ret, alg} => seq(Op, w_rec({a, _f, ih} => if (a.fst) { alg(a.snd, ih) } else { ret(a.snd) }))

pull_alg : {S1 : Sig} -> {S2 : Sig} -> {C : Type_0} -> SynTrans(S1, S2) -> Alg(S2, C) -> Alg(S1, C) :=
	{S1, S2, C, tr, alg2, o, k} => eval_op(S2.fst, S2.snd, S1.snd(o), C, k, alg2, tr(o))

free_perform : {S : Sig} -> Pi(S.fst, {o} => Free(S.fst, S.snd, S.snd(o))) :=
	{_S, o} => sup(pair(true, o), {r} => sup(pair(false, r), {_e} => t))

PreservesLaws : {T1 : Theory} -> {T2 : Theory} -> SynTrans(T1.fst, T2.fst) -> Type_1 :=
	{T1, T2, tr} => Pi(Type_0, {C} => Pi(ModOn(T2, C), {m2} => T1.snd(C, pull_alg(T1.fst, T2.fst, C, tr, m2.fst))))

hom_of_trans : {T1 : Theory} -> {T2 : Theory} -> {tr : SynTrans(T1.fst, T2.fst)} ->
	PreservesLaws(T1, T2, tr) -> ModHom(T1, T2) :=
	{T1, T2, tr, pres, C, m2} => (pull_alg(T1.fst, T2.fst, C, tr, m2.fst), pres(C, m2))
```

Also includes `free_pure`, `free_op`, `free_bind`, `run_mod`, `run_linear` (closed single-shot interpreter whose single-shot guarantee is a property of `run_linear` itself, not of arbitrary user closures), and — in Phase 1b — `peel_free`.

### 5.4 Narrow `lib/theories/auto.disp` Fix B (Phase 1b — Justified Specifically for `peel_free`)

Because `eval_op` makes everything else pass on the unmodified prover, Fix B is scoped strictly to Phase 1b for `peel_free` (whose concrete `Free(...)` goal type is skipped by `is_abstract_goal`):
- Move [`one_signature`](lib/theories/auto.disp) (line 1335) above `search_step_core`.
- Add `conc_pi_ready(row, env, f, x, st)`: requires `row_has(row, Cap.Pi) && row_has(row, Cap.WRec)`, concrete `f` (not `fix`/`triage`), `v_is_sym(x)`, `in_term_pos(st)`, unambiguous `one_signature(env.facts, f, t)` with `Env.has_type(env, x, sig.fst)`.
- Wire `conc_pi_ready` synchronously into `search_step_core` (gated by `non_full && conc_pi_ready(...)`) and `handle_stuck` (`allow_conc`), preserving unfolding fallback.
- *(Note: editing `lib/theories/auto.disp` requires rebuilding the native compiler before running tests; This exact diff was verified to pass passes `peel_free` plus all 284 tests in `theories`, `elim`, `erased_poly`, and `core_stack`.)*

---

## 6. Detailed Design: Layer 2 — Concrete Effect Theories (Row-Split, Zero `ROW_HYBRID`)

Splitting the two effect files avoids any `ROW_FULL` (`lib/nat.disp`) vs `ROW_ELIM` (`pull_alg`) row collision:

### 6.1 `lib/eff_state_log.disp` (`ROW_ELIM` — Live-Verified)

- **`StateTh(S, R)` (non-vacuous observation + `ret`):**
  Bundling `run : C -> S -> Pair(R, S)` alone is vacuous (constant `run` admits every algebra!). Bundling **`ret : R -> C`** alongside `run` with `Eq(run(ret(r), s), pair(r, s))` plus the pointwise `get` and `put` laws eliminates vacuity:
  ```disp
  StateSig : Type_0 -> Sig := {S} => (Sigma(Bool, {b} => if (b) { Unit } else { S }), {o} => if (o.fst) { S } else { Unit })
  StateLaw : {S : Type_0} -> {R : Type_0} -> {C : Type_0} -> Alg(StateSig(S), C) -> Type_0 := {S, R, C, alg} =>
  	Sigma(C -> S -> Pair(R, S), {run} => Sigma(R -> C, {ret} =>
  		Pair({r : R, s : S} -> Eq(run(ret(r), s), pair(r, s)),
  		Pair({k : S -> C, s : S} -> Eq(run(alg((true, t), k), s), run(k(s), s)),
  		     {s1 : S, k : Unit -> C, s : S} -> Eq(run(alg((false, s1), k), s), run(k(t), s1))))))
  StateTh : Type_0 -> Type_0 -> Theory := {S, R} => (StateSig(S), StateLaw(S, R))
  ```
- **`state_mod : ModOn(StateTh(S, R), S -> Pair(R, S))`** verified.
- **`LogTh(M, R)` peeled to `StateTh(WList(M), R)`:** `log_to_state : SynTrans(LogSig(M), StateSig(WList(M)))` + **`log_ok : PreservesLaws(LogTh(M, R), StateTh(WList(M), R), log_to_state(M))`** verified (~14s proof search — budgeted in §7), deriving `log_mod_hom` via `hom_of_trans`.

### 6.2 `lib/eff_file_amb.disp` (`ROW_FULL` — Live-Verified)

Imports only `lib/nat.disp` and `lib/theory.disp` (`ROW_DATA` $\subseteq$ `ROW_FULL`), packaging `FileTh` and `AmbTh` as genuine `Theory` values joined directly by **`ModJoin`**:
```disp
NoSig  : Sig := (Empty, {_o} => Unit)
AmbSig : Sig := (Unit, {_o} => Bool)

FileTh : Theory := (NoSig, {C, _alg} =>
	Sigma(C -> Nat, {uses} =>
		Pair(Sigma(C, {one} => Eq(uses(one), 1)),
		     Pi(C, {c} => Eq(nat_le(uses(c), 1), true)))))

AmbTh : Theory := (AmbSig, {C, alg} =>
	Sigma(C -> Nat, {uses} =>
		Pi(Bool -> C, {k} => Eq(uses(alg(t, k)), Nat.add(uses(k(true)), uses(k(false)))))))

SameUses : Pi(Type_0, {C} => ModOn(FileTh, C) -> ModOn(AmbTh, C) -> Type_0) :=
	{C, m1, m2} => Pi(C, {c} => Eq(m1.snd.fst(c), m2.snd.fst(c)))

no_join : {C : Type_0} -> ModJoin(FileTh, AmbTh, SameUses, C) -> Empty := ...
```
- `no_join` (along with inhabited `FileTh` + `State` and `AmbTh` + `State` models) is already live-verified under `ROW_FULL` with zero conflict tables!

### 6.3 Optional: `lib/theories/tyop_mod.disp` (Coded Ground Universe)

Decoding a small ground code `MiniGroundCode` (`GUnit`, `GBool`, `GNat`, `GProd`) directly to `MiniGroundCode -> Tree -> Bool` makes decidability automatic by type (avoiding `Bool(ElGround(c)(v))` Boolean-as-proposition errors) and makes adequacy verify cleanly, though adequacy is then nearly trivial — so this module is marked **optional** rather than required for Phase 1.

---

## 7. Phased Implementation, Verification & Executable Benchmark Gates

### 7.1 Executable Native Benchmark Gate

Run **3 paired before/after cold runs** with fixtures intact and module caching disabled:
```bash
DISP_MEM_MAX=6G DISP_SWAP_MAX=256M DISP_TIMEOUT=300 \
  ./scripts/capped.sh python scripts/rss_run.py timeout 300 \
  bin/disp test --profile <suite>
```
Across:
1. `core/kernel.test.disp` (baseline: 709/709 tests, 0 `verify_ns` records, ~12.6s wall, ~141 MB peak RSS)
2. `lib/tests/core_stack.test.disp` (baseline: 66/66 tests, 194 `verify_ns` records, ~16.4s wall, ~150 MB peak RSS)
3. `core/power_kernels.test.disp` (baseline: 107/107 tests, 0 `verify_ns` records, ~2.9s wall, ~121 MB peak RSS)

Compute per-declaration and per-test durations by subtracting timestamps as in [`scripts/native-check.py:27-35`](scripts/native-check.py). Apply the `verify_ns` regression threshold ($\le 5\%$ median sum) only on suites that emit `verify_ns` records (`lib/tests/core_stack.test.disp` and new `lib/theory*.test.disp` suites), and require zero correctness regressions plus $\le 5\%$ wall-time / `test_ns` regression across all suites. (Note: `log_ok` in `lib/eff_state_log.disp` is budgeted at ~15s cold verification.)

### 7.2 Phase Matrix (Recommended Implementation Order)

| Phase | Scope | Mandatory Gates & Acceptance Tests |
|---|---|---|
| **Phase 1a — Typed `Mod` Core & Effect Theories (Zero Prover Edits)** | `lib/theory.disp` (`ROW_DATA`), `lib/theory_run.disp` (`ROW_ELIM`: `eval_op`, `pull_alg`, `free_bind`, `run_mod`, `PreservesLaws`, `hom_of_trans`, `run_linear`), `lib/eff_state_log.disp` (`ROW_ELIM`), `lib/eff_file_amb.disp` (`ROW_FULL`), tests | Full `disp test`; the `Pin` design test + `pair_univ` on `Pin`; `state_mod` + `log_ok` (`PreservesLaws`); `FileTh`/`AmbTh` inhabited models + `no_join : ModJoin(FileTh, AmbTh, SameUses, C) -> Empty`; zero `core/` or compiler edits. |
| **Phase 1b — Narrow `auto.disp` Fix B & `peel_free`** | `lib/theories/auto.disp` (`conc_pi_ready` gated on `Cap.Pi && Cap.WRec`, move `one_signature`) + compiler rebuild + `peel_free` in `lib/theory_run.disp` | `peel_free` verifies; edge-case + unfolding-fallback tests pass; full `disp test`; §7.1 cold native benchmark gate passes. |
| **Phase 2 — Tier-Only `check_power_cert` in `core/power_kernels.disp`** | 10-line `check_power_cert` in `core/power_kernels.disp` (reusing `cert_walk(t(pair(ROW_FULL, empty_env)), deps)` — zero `core/kernel.disp`, `lift.py`, `dispatch_tier`, or `H_*` changes!); lockfile migration in `core/export.py:70-82,147,184-193`, `lib/frontend/cli.disp:470-497`, `boot/disp-boot/src/lib.rs:1220-1243`, `core/verify_ext.sh:106,162`, `TYPE_SYSTEM.typ:46`; Lean 4 & Rocq 9 proofs (`ExtSpec`, `ExtProofs`) composing `cert_walk_ok` + existing tier theorems; `core/chk/test.py` negative stem-mode tests | `core/verify.sh --strict` (`core/kernel.disp` unchanged!), `core/flat.sh`, `core/verify_ext.sh --strict` (updated Lean axiom audit + Rocq closed-declaration count, 0 `sorry`/`Admitted`, 0 new axioms), `disp core-export --ext --check`, `cargo test` in `boot/disp-boot`, `core/chk/test.py`; **hand-written `delayed(lem_witness, dn)` positive-control + negative regression test passes**; policy rejection tests pass; §7.1 cold native benchmark gate passes. |
| **Phase 3 (Optional Follow-up)** | Extension-scoped closed-value dependency facts (`ExtElem`-safe, excluding erased witnesses) + recursive `power_cert_walk`; optional `tyop_mod.disp`; `lib/frontend/rows.disp` cleanup; `PreCir`-based `keeps` prover | `core/verify_ext.sh --strict` + full test suite. |
