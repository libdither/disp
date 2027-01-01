# Minimal Trusted Kernel & Verified Refinement Plan

*Revision 5 (2026-12-26), rebased on post-PR [#267](https://github.com/libdither/disp/pull/267) `origin/main` ([6c196b94af68](https://github.com/libdither/disp/commit/6c196b94af68)). Phases A–D complete; Phase E partially implemented (polymorphic VDC engine/walker stack, verified `TrieEnv` core fragment, experimental runnable 17-op/19-op `TrieEnv` checker, AB/BA benchmark harness, and type-bound experimental `--profile checker` gate; see §6).*

**Bottom-line goal:** Let `disp` arbitrarily optimize its proof checker — internal store layouts, memo tables, compressed certificate formats, derived rules, and eventually candidates produced by an automated recursive self-improvement (RSI) optimizer or agent swarm ([`GOALS.md`](GOALS.md)) — while keeping the trusted computing base (TCB) tiny and machine-checked in Lean 4, Rocq 9, and `disp` itself, so we can honestly say: *"the trusted kernel is only N lines of code long, and every faster checker is machine-checked against it."*

---

## 1. Honest Trust Boundary — The 3-Layer Stack ($S$ / $M$ / $F_i$)

### Why a semantic spec alone cannot close the loop

A purely declarative semantic specification $S$ — [`core/lean/Semantics.lean`](core/lean/Semantics.lean) (82 LOC) + [`core/lean/Spec.lean`](core/lean/Spec.lean) (129 LOC) + [`core/lean/Realizability.lean`](core/lean/Realizability.lean) (248 LOC) = **459 LOC** (Rocq: [`core/rocq/Semantics.v`](core/rocq/Semantics.v) 80 + [`core/rocq/Spec.v`](core/rocq/Spec.v) 107 + [`core/rocq/Realizability.v`](core/rocq/Realizability.v) 265 = **452 LOC**) — defines mathematical truth for human audit. It uses `Prop`-level quantification over `Tree -> Prop` and unbounded Tree Calculus evaluation (`EvalsTo`). Because $S$ is non-computable, **it cannot execute a certificate check inside `disp`**. You cannot pass a faster checker's refinement proof to $S$ and have `disp` verify it.

Therefore the minimal trusted core is necessarily a **pair** $(S, M)$: a declarative semantic truth anchor $S$ audited externally, plus a minimal executable reference checker $M$ proved sound against $S$ once.

### The three layers

| Layer | Artifact | Where it lives | How often it is audited | What it does |
|---|---|---|---|---|
| **Layer 0 — Semantic Spec $S$** | Reflective PCA + two-judgment realizability + `Pi`/`Sigma`/`W`/`Universe` | [`core/lean/Semantics.lean`](core/lean/Semantics.lean), [`Spec.lean`](core/lean/Spec.lean), [`Realizability.lean`](core/lean/Realizability.lean) (459 LOC) and Rocq mirrors (452 LOC) | **Once** (never edited for checker optimizations) | Defines mathematical truth for human audit. Init-only (zero Mathlib, zero external Rocq libraries). |
| **Layer 1 — Reference Kernel $M$** | One minimal executable `.disp` checker + one-time soundness & `CertifiedTransfer` proofs | Minimal $M_{\text{sym}}$: [`core/primitives.disp`](core/primitives.disp) (70) + [`core/min_kernel.disp`](core/min_kernel.disp) (768) = **838 LOC** (legacy production [`core/kernel.disp`](core/kernel.disp) stack: 1,365 LOC) + Lean/Rocq proofs & standalone C checkers ([`core/chk/`](core/chk/README.md)) | **Once** in Lean 4 & Rocq 9 (`BSpec`, `RealizabilitySpec`, `import_policy`, `CertifiedTransfer`) | Executes certificate checks in `disp` and anchors the external soundness & policy guarantee. |
| **Layer 2 — Untrusted Fast Checkers $F_1, F_2, \dots$** | Optimized `.disp` checkers with arbitrary stores, memoization, proof encodings, or derived rules | `.disp` modules / optimizer candidates | **Per candidate inside `disp`** (zero new Lean/Rocq proof lines per $F_i$) | Runs fast in production; each $F$ carries a relative-soundness proof checked by $M$ or an already-certified $F_k$. |

### The relative-soundness obligation and transitive chaining

To enter service, an untrusted checker $F$ supplies a constructive certificate translator $D : \text{Cert}_F \to \text{Cert}_M$ (with $D = \text{id}$ for representation-only changes) and a certificate accepted by $M$ — or **transitively** by an already-certified $F_k$ — proving:

$$\forall c : \text{Tree}.\; \text{IsTrue}(F(c)) \to \text{IsTrue}(M(D(c))) \land \text{SameClaim}(c, D(c))$$

Here `SameClaim(c, d)` is a computable check on translated certificates proved in Lean/Rocq to enforce three invariants:

1. **Top-level claim identity:** `(Cert.ty c, Cert.val c) = (Cert.ty d, Cert.val d)`, so `PackedClaims` ([`core/lean/Spec.lean:33`](core/lean/Spec.lean)) and `check_cert_entries_sound` ([`core/lean/Proofs.lean:320`](core/lean/Proofs.lean)) transfer every exported entry's `SemInhabits` / `AllInhabit` verdict.
2. **Dependency closure preservation:** Every dependency traversed by `cert_walk` (`ImportPath`, [`core/lean/Proofs.lean:398`](core/lean/Proofs.lean)) in $c$ corresponds to a checked dependency in $d$.
3. **Capability-row preservation at every reachable node:** `RowPolicy` ([`core/lean/Proofs.lean:330`](core/lean/Proofs.lean)) holds at every node reachable via `ImportPath` in $c$ whenever it holds for the root of $c$. Note that `import_policy` ([`core/lean/Proofs.lean:425`](core/lean/Proofs.lean)) proves row propagation *within* a single $M$-accepted certificate; cross-checker preservation under $D$ is a separate obligation enforced by `SameClaim`.

**Why transitive chaining avoids Gödel's 2nd theorem ([`FOUNDATIONS.md`](FOUNDATIONS.md) [P3], [`research/LOB_AND_CURRY.md`](research/LOB_AND_CURRY.md)):** No checker ever proves its own soundness. $M$ is proved sound externally in Lean 4 and Rocq 9; $F_1$ is verified by $M$ against $M$; $F_2$ is verified by $F_1$ against $F_1$; Lean/Rocq's one-time transitive transfer theorem (`certified_chain`, Phase A) collapses $M \Leftarrow F_1 \Leftarrow \dots \Leftarrow F_k$ back to $S$. Every hop requires an independently checkable `EvalsTo` acceptance witness — **never** taking the native loader's word that a bridge certificate passed.

### Orthogonal axis: native / hardware execution boundary

Tree Calculus checker refinement and native code generation are **independent axes** that compose cleanly at the `EvalsTo` boundary:

| Axis | Plan & modules | What it certifies |
|---|---|---|
| **Logical / algorithmic checker refinement ($F \Rightarrow M$)** | This plan (`core/`, `lib/virtual_double/`, `lib/checkers/`) | That an optimized Tree Calculus checker $F$ (stores, memoization, compressed proof formats, derived rules) implies $M$ on translated certificates under exact `EvalsTo` semantics. |
| **Native / hardware execution ($F_{\text{native}} \Rightarrow F$)** | [`CONTINUOUS_RSI.md`](CONTINUOUS_RSI.md) / [`archive/docs/OPTIMIZATION_PLAN.md`](archive/docs/OPTIMIZATION_PLAN.md) (`lib/wire/`, `lib/x86/`, `lib/gpu/`, `lib/legacy_compiler/flywheel/`, `boot/disp-boot/`) | That graph lowerings, x86-64/SPIR-V emission (`lib/x86/verify_laws.disp`, `lib/gpu/proofs.disp`), binary extraction (`lib/legacy_compiler/flywheel/certified_extract.disp`, `lib/legacy_compiler/flywheel/elf_audit.disp`), and runtime execution match Tree Calculus evaluation `EvalsTo`. |

Keeping these axes separate means an optimizer or swarm can evolve checker algorithms/proof formats and CPU/GPU backends independently without cross-contaminating proofs.

**Scope note on power extensions:** [`core/power_kernels.disp`](core/power_kernels.disp) (221 LOC, 10 large-cardinal/impredicative tiers `H_SUPER` … `H_VOPENKA`) calls `eff_engine(H_FULL, ...)` directly in open extension contexts (lines 107 and 206), outside `check_cert`. Closed-certificate `CertifiedTransfer` does not automatically cover open extension calls; those keep their verified handler path until separately bridged.

---

## 2. Completed Baseline (`1a84d0efab03`: PR #231 + PR #232)

### Exact current TCB and proof sizes

Measured directly on `origin/main` ([`1a84d0efab03`](https://github.com/libdither/disp/commit/1a84d0efab03)):

| Component | Files | LOC |
|---|---|---:|
| Active executable core (`.disp`) | [`core/primitives.disp`](core/primitives.disp) (70) + [`core/eff.disp`](core/eff.disp) (132) + [`core/store_buckets.disp`](core/store_buckets.disp) (11) + [`core/sym_machine.disp`](core/sym_machine.disp) (386) + [`core/kernel.disp`](core/kernel.disp) (791) | **1,390** |
| Flat store swap / optional extensions (`.disp`) | [`core/store_flat.disp`](core/store_flat.disp) (25); [`core/power_kernels.disp`](core/power_kernels.disp) (221) | 25 / 221 |
| Handwritten Lean 4 core (`core/lean/`, excl. generated `KernelTree`/`KernelLift`/`Flat*`/`Handlers`) | Spec & Semantics (`Spec` 198, `Sem` 432, `Realizability` 248 = 878) + Lifting & Machine (`Tree` 647, `Lift` 72, `Model` 2,248 = 2,967) + Soundness & Store (`Sound` 2,049, `Proofs` 576, `Store` 133, `Recursors` 212 = 2,970) + Paired Replay & Bridge (`StoreReplay` 226, `Replay` 129, `Paired` 182, `Equivalence` 68 = 605) | **7,420** |
| Handwritten Rocq 9 core (`core/rocq/`, excl. generated files) | Spec & Semantics (`Spec` 177, `Sem` 439, `Realizability` 265 = 881) + Lifting & Machine (`Tree` 646, `Lift` 81, `Model` 2,062 = 2,789) + Soundness & Store (`Sound` 1,754, `Proofs` 546, `Store` 107, `Recursors` 203 = 2,610) + Paired Replay & Bridge (`StoreReplay` 234, `Replay` 124, `Paired` 165, `Equivalence` 71 = 594) | **6,874** |
| Optional power-tier proofs (`ExtSpec` + `ExtProofs`) | Lean 4: 385 + 2,779 = 3,164 (grand total **10,584**); Rocq 9: 379 + 2,868 = 3,247 (grand total **10,121**) | 3,164 / 3,247 |
| Virtual double category library (`.disp`) | [`lib/virtual_double/`](lib/virtual_double/cell.disp) (`cell`, `optimization`, `scan`, `select` = 146 LOC at baseline; expanded in PR [#256](https://github.com/libdither/disp/pull/256) with `dedup`, `fold`, `hash_map`, `memo`, `repr`) | **146 → 1,305** |

Strict verification gates ([`core/verify.sh`](core/verify.sh) `--strict`, [`core/verify_ext.sh`](core/verify_ext.sh) `--strict`) are green with zero `sorry`/`Admitted`, Lean axioms restricted to `[propext, Quot.sound]`, and closed Rocq declarations (the legacy `core/flat.sh` / paired-store replay stack has since been retired in favor of `TransferCore`/`Witness`).

### What PR [#231](https://github.com/libdither/disp/pull/231) landed (Revision 3 Phases 1–4)

1. **Formation-conditional realizability bridge (`Realizability.lean`/`.v`):**
   - Instantiated `ReflectivePCA EvalsTo` (including lazy `evals_S_K` at [`core/lean/Tree.lean:554`](core/lean/Tree.lean)).
   - Separated `Formed k T` (`∃ P, EffTy k T P`) from `Realizes k T v` (`∃ P, EffTy k T P ∧ P v`), closing the vacuity gap in `SemInhabits` (`exact_iff`).
   - Proved full dependent `tySemEff_sigma`, `Section` characterization of `Pi`/`ForallSem`, `w_induction` for realized well-founded trees `WSem`, subterminal `equality_decode`, `universe_decode`/`universe_closed`, `tree_any_distinct`, and `tree_elimination` (exported `Ops.triage_domain` grants elimination on `Tree` and denies it on `Any`). Exported `RealizabilitySpec`.
   - Settled the capability-row / PER boundary: dropping `Cap.Intensional` does *not* imply automatic PER preservation (`is_leaf` on `Nat` at [`core/kernel.test.disp:995`](core/kernel.test.disp) distinguishes `0` and `2`, breaking `PER.Parity`). Unary realizability covers all rows; PERs apply only to explicitly respectful programs.
2. **Proof-engineering automation trial (discarded):**
   - Init-only macro/tactic refactoring of `Model` + `Sound` missed the 10% net line-saving gate (4,297 → 4,287 Lean, 3,816 → 3,823 Rocq) while regressing compile times (54.9s → 95.0s Lean, 12.6s → 17.7s Rocq). Original proofs were kept. *Lesson:* shrinking external proof cost comes from shrinking $M$ (Layer 1), not fancier tactics over a 1,365-LOC checker.
3. **Enriched presheaves, partial PERs, search budgets, and tactic reifier:**
   - Added [`lib/presheaf/enriched.disp`](lib/presheaf/enriched.disp) (`SetoidCat`, `PSh.NaturalExp`, `PSh.NaturalPi`, `Day.Balanced`, `Day.CoendEq`) and genuinely partial `PER.fn` in [`lib/hott/per.disp`](lib/hott/per.disp).
   - Separated per-path choice budgets and scoped failure caching in [`lib/prover/auto.disp`](lib/prover/auto.disp), generalized continuation layouts (`TacOp.Premises`, `Finish`, `Seq`, `Packed`) in [`lib/prover/tactics.disp`](lib/prover/tactics.disp), and added the cold native `refinement_profiles` benchmark in [`boot/disp-boot/src/lib.rs`](boot/disp-boot/src/lib.rs).
4. **Store-independent replay and `certified_transfer` prototype:**
   - Replaced physical-log sensitivity in [`core/kernel.disp:24–35`](core/kernel.disp) with logical history projections (`same_subst`, `same_eqs`).
   - Proved `store_replay` comparing both actual exported checkers (`SixBucketStore` vs `FlatStore`) on every raw input and output via `StoreReplay`, `Replay`, `Paired`, `core/paired.py`, and `Equivalence` (since retired in favor of `TransferCore` + `Witness`).
   - Proved `flat_transfer` (via `store_replay`) and the prototype `certified_transfer` (independent of `store_replay`, deriving `Transfer c` *if* `t_B` accepts a proof of `tPi t_Tree comparison`).
   - Checked `reader_case` (0.41s cold replay) and `skip_case` (totality of `env_lookup_tagged` + invariance under prepended unrelated `OpEnv.LMemo` entries, 27.19s cold replay, 58.5M replay interactions, 2,293 packed proof words) in [`lib/prover/refinement_cases.disp`](lib/prover/refinement_cases.disp).

**Open gap left by PR #231:** `certified_transfer` in `Equivalence.lean` (now superseded by [`core/lean/Transfer.lean`](core/lean/Transfer.lean)) was hardcoded to `FlatTree.t_check_cert` and `id`, and had **no** in-`disp` proof witness yet — `skip_case` only covered one reader (`env_lookup_tagged`), and doing it monolithically already cost 27.2s cold replay.

### What PR [#232](https://github.com/libdither/disp/pull/232) landed that directly unlocks this plan

- **Modular virtual double category (VDC) proof library ([`lib/virtual_double/`](lib/virtual_double/cell.disp), 146 LOC):** `RelCell`, `RelPaste`, `DecodeCell`, `FuseCells`, `ObserveCell`, `ScanCell`, `LookupCell`, and `SelectCell`.
- **Compounding proof reuse in production:** Using `ScanCell`/`SelectCell` and a shared cached bucket index ([`lib/frontend/assoc_buckets.disp`](lib/frontend/assoc_buckets.disp)), `disp` now machine-checks five real frontend index replacements (`st_finalize_exports` in [`export_index.opt.disp`](lib/frontend/export_index.opt.disp), plus `unshadowed_meta`, `matching_records`, `exported_guards` in [`binding_filter.opt.disp`](lib/frontend/binding_filter.opt.disp) and `st_merge_core_map` in [`core_index_impl.disp`](lib/frontend/core_index_impl.disp)). Marginal proof cost dropped from **21.59s** for the first standalone proof to **1.30s–3.56s** (5 lines of proof each) once relational lemmas were factored and cached.
- **Fast incremental verification:** Session prefix reuse in [`lib/frontend/loader.disp`](lib/frontend/loader.disp) and persistent module caching cut small-edit verification to **0.14s–0.39s** and standard-library loads by **12–22%** ([`archive/docs/OPTIMIZATION_PLAN.md`](archive/docs/OPTIMIZATION_PLAN.md) §3–5).

---

## 3. Concrete Role of Category Theory (No Handwaving)

Category theory enters this plan in exactly **three** places where it maps 1:1 to existing code and removes concrete engineering work — and nowhere else.

### 3.1 Realizability over a Reflective PCA (Layer 0 semantic anchor)

Implemented in [`core/lean/Realizability.lean`](core/lean/Realizability.lean) and [`core/rocq/Realizability.v`](core/rocq/Realizability.v). It gives a compact, auditable characterization of what `check_cert` acceptance means (`Formed k T` + `Realizes k T v`) without conflating raw realized trees with extensional universal objects (e.g., `id_comb` and `K(t)` both realize `Unit -> Unit`; `WSem` accepts arbitrary child-function trees for `W(Unit, K(Empty))`) and without falsely tying PER respectfulness to capability rows.

### 3.2 Polynomial Functors ($\mathbf{Poly}$ / dependent lenses) & Dialenses (Interaction & Translation)

- **Primary sources:** Niu & Spivak, [*Polynomial Functors: A Mathematical Theory of Interaction*](https://arxiv.org/pdf/2312.00990#page=5) (morphisms send positions forward and directions backward); Libkind & Spivak, [*Pattern Runs on Matter*](https://arxiv.org/pdf/2404.16321#page=1) (free monads $\mathfrak{m}_p$ as terminating decision trees running on cofree comonads $\mathfrak{c}_q$ as behavioral state via the module action $\Xi_{p,q} : \mathfrak{m}_p \otimes \mathfrak{c}_q \to \mathfrak{m}_{p \otimes q}$); Capucci et al., [*On a Fibrational Construction for Optics, Lenses, and Dialectica Categories*](https://arxiv.org/pdf/2403.16388#page=3) (dialenses unifying height-1 lenses and height-2 optics/Dialectica morphisms); de Paiva, [*The Dialectica Categories*](https://www.cl.cam.ac.uk/techreports/UCAM-CL-TR-213.pdf#page=1).
- **Exact match in `disp`:**
  1. **Proof trees running on checker environments:** In [`core/eff.disp`](core/eff.disp) and [`core/kernel.disp`](core/kernel.disp), a proof tree (`Eff` over `ProofOp`) is literally a terminating decision tree in the free monad $\mathfrak{m}_P$: each operation's **position** is a proof step (`PureOp`, `PiOp`, `UnivOp`, `IndOp`, `WOp`, `TreeRecOp`, `WRecOp`, `IntensionalOp`), and its **directions** are the subproof branches supplied in `k` (dispatched by `eff_engine`, [`core/kernel.disp:721–730`](core/kernel.disp)). The checker environment (`Env`, `Ctx`, `Goal`, `dispatch_row`) acts as the cofree behavioral responder $\mathfrak{c}_P$ answering each step with updated branch contexts.
  2. **Forward context refinement + backward goal decomposition:** Each rule moves **context refinement forward** (fresh symbols, substitutions, equalities, covering case splits) and pulls **goal obligations / counterexamples backward** to its premises. This links `core/kernel.disp`'s `Frame`/`Req` transitions directly to [`lib/meta/claim.disp`](lib/meta/claim.disp)'s Dialectica lenses (`Lens.new(fwd, back)`, `Lens.holds`, `Lens.then_lens`, `Claim.implies`; see [`research/CLAIMS_OVER_TREES.md`](research/CLAIMS_OVER_TREES.md) §9).
  3. **Constructive certificate translators $D : \text{Cert}_F \to \text{Cert}_M$:** When a faster checker $F$ uses a richer or compressed proof interface $P_F$ (e.g., batched steps, `MemoEval`, `StepGoal`, macro rules) than $M$'s interface $P_M$, a morphism $\phi : P_F \to \mathfrak{m}_{P_M}$ (lifted to a monad morphism $\mathfrak{m}_{P_F} \to \mathfrak{m}_{P_M}$) maps each $F$-operation forward to a finite $M$-derivation fragment and routes $M$'s open sub-obligations backward to $F$'s continuation slots. That gives $D$ structurally by recursion over proof trees and yields one local soundness proof obligation per $F$-operation rather than a monolithic AST translation proof.
- **Discipline check:** Keep categorizing `ProofOp` handlers by their four concrete operational mechanisms verified by `GoalResult` / `SoundHandler` ([`core/lean/Sound.lean:61–115`](core/lean/Sound.lean)) — (1) universal intro & type formation, (2) existential witness extension, (3) exhaustive case refinement with pruning, (4) sequential composition & closure — and only formalize fibrational/covering laws in Lean/Rocq when morphisms and stability laws are actually proved.

### 3.3 Virtual Double Categories (Modular Simulation Proofs Inside `disp`)

- **Primary source:** Cruttwell & Shulman, [*A Unified Framework for Generalized Multicategories*](https://arxiv.org/pdf/0907.2460#page=10) (Definition 2.1).
- **Exact match in `disp`:** [`lib/virtual_double/cell.disp`](lib/virtual_double/cell.disp) and [`lib/virtual_double/optimization.disp`](lib/virtual_double/optimization.disp) already implement relational simulation squares:
  - Vertical arrows are functions/transitions (`Env -> Env`, `Mach -> Mach`, `Cert -> Bool`).
  - Horizontal proarrows are representation invariants `R : A -> B -> Type_0` (e.g., `SameHistory` between `SixBucketStore` and `FlatStore`, or `LookupCell` between an indexed table and a list).
  - 2-cells are `RelCell`, composed vertically by `RelPaste` and discharged to end-to-end equality by `ObserveCell`:

```disp
// From lib/virtual_double/cell.disp and lib/virtual_double/optimization.disp:
// 1. Prove small local cells (one per store reader/writer) and paste vertically with RelPaste:
//    step_cell : RelCell(Tree, Tree, Tree, Tree, R_env, R_env, step_ref, step_fast)
// 2. For exact verdict equivalence (Phase B, D = id), close with ObserveCell:
//    ObserveCell(Tree, Tree, Bool, Bool, Bool, Eq, Eq, check_cert, fast_check,
//        checker_cell, {x} => x, {_x} => qed, {b} => b, {b} => b, {_c, _d, e} => e, c)
//      : Eq(check_cert(c), fast_check(c))
// 3. For one-way relative soundness with translator D (Phase C/E), use RelCell directly:
//    RelCell(Tree, Tree, Bool, Bool,
//        {c, d} => Pair(Eq(d, D(c)), Eq(same_claim(c, d), true)),
//        {a, b} => Eq(a, true) -> Eq(b, true),
//        fast_check, ref_check)
```

- **Why this fixes PR #231's bottleneck:** `skip_case` spent 27.19s cold replay proving one reader lemma monolithically. Factoring checker refinement into small, cached `RelCell` modules — one per store primitive, pasted through `m_step_env` → `dispatch_row` → `eff_engine` → `cert_walk` — mirrors PR #232's pattern that dropped frontend scan proof costs by 6–16×. PR [#256](https://github.com/libdither/disp/pull/256) extends this library with reusable `HashMap`/`TrieMap` ([`lib/virtual_double/hash_map.disp`](lib/virtual_double/hash_map.disp)), `MemoCell`/`BucketCache` ([`lib/virtual_double/memo.disp`](lib/virtual_double/memo.disp)), `ReprCell`/`ReprCell.observe_view` ([`lib/virtual_double/repr.disp`](lib/virtual_double/repr.disp)), `FoldCell`/`MapCell` ([`lib/virtual_double/fold.disp`](lib/virtual_double/fold.disp)), and `DedupCell` ([`lib/virtual_double/dedup.disp`](lib/virtual_double/dedup.disp)), letting Layer 2 checker stores and caches reuse pre-proved combinators directly.

### 3.4 What category theory does *not* eliminate

1. **One-time Lean/Rocq lifting & soundness proofs for $M$:** Proving that $M$'s exported Tree Calculus code satisfies `EvalsTo` lifting ([`core/lift.py`](core/lift.py)) and `BSpec`/`RealizabilitySpec` remains concrete operational verification in Lean 4 and Rocq 9.
2. **Backend / hardware correctness:** Tree Calculus refinement says nothing about x86-64/SPIR-V lowering, ELF packing, or `boot/disp-boot`'s Rust runtime; those stay on the [`CONTINUOUS_RSI.md`](CONTINUOUS_RSI.md) track.
3. **Gödel's 2nd theorem:** No categorical trick lets a checker prove its own consistency; external trust still terminates at $(S, M)$.
4. **Proof-size & translation blowup:** A clean monad morphism $D : \mathfrak{m}_{P_F} \to \mathfrak{m}_{P_M}$ can still blow up certificate size super-polynomially if $F$ hides sharing (like `MemoEval` or cut-like derived rules). Costs must be measured empirically.

---

## 4. Phased, Independently Gated Roadmap (Phases A–D Complete; Phase E Active)

> *Note:* Phases A–D below are retained as the original phase specifications and exit gates; all four are now implemented and verified (see §6 for exact results, TCB counts, and remaining Phase E deliverables).

### Phase A — Parameterized `CertifiedTransfer` & Transitive Chain (Lean 4 + Rocq 9)

**Scope:** Generalize `Equivalence.lean` / `Equivalence.v` (now [`core/lean/Transfer.lean`](core/lean/Transfer.lean) / [`core/rocq/Transfer.v`](core/rocq/Transfer.v)) against today's locked `t_check_cert` — zero edits to `core/kernel.disp`, `Model`, or `Sound`.

1. **Abstract `CertifiedChecker` interface:** Package the external guarantee of a checker tree $M$:
   - `entries_sound`: `EvalsTo M c tTrue → PackedClaims entries (Cert.ty c) (Cert.val c) → AllInhabit entries`
   - `policy_sound`: `EvalsTo M c tTrue → ImportPath c dst → RowPolicy P (pair_fst_m c) → RowPolicy P (pair_fst_m dst)`
   Instantiate it immediately for locked `KernelTree.t_check_cert` using `check_cert_entries_sound` and `import_policy`.
2. **Parameterized `Refines(M, F, D)` and `SameClaim`:**
   - Define the exported `disp` type `refinesType M F D` representing:
     `∀ c : Tree, IsTrue(F(c)) -> IsTrue(M(D(c))) ∧ SameClaim(c, D(c))`
     where `SameClaim` is a computable `Tree -> Tree -> Bool` predicate proved in Lean/Rocq to imply equal `(Cert.ty, Cert.val)`, root-row preservation, and an `ImportPath` correspondence preserving `RowPolicy` at every reachable dependency node (trivial when `D = id`, explicit skeleton/row check when `D ≠ id`).
   - Prove `refines_formed : EffTy 0 (refinesType M F D) ...` (generalizing `comparison_formed` via `tySemEff_data` at [`core/lean/Model.lean:1942`](core/lean/Model.lean), `tySemEff_pi`, and `tySemEff_sigma`).
   - Prove `certified_transfer`: given `CertifiedChecker M`, an independent `EvalsTo M cert tTrue` acceptance witness for `refinesType M F D` (never trusting the native loader!), derive `CertifiedChecker F`.
3. **Transitive chaining (`certified_chain`):**
   - Prove `SameClaim` is reflexive (for `id`) and transitive (under translator composition `compose D1 D2`).
   - Given `CertifiedChecker M`, an `M`-accepted witness for `Refines(M, F1, D1)`, and an `F1`-accepted witness (`EvalsTo F1 cert2 tTrue`) for `Refines(F1, F2, D2)`, derive `CertifiedChecker F2`.
4. Keep existing `store_replay` and `flat_transfer` untouched as regression anchors, and add all new theorems to [`core/verify.sh`](core/verify.sh)'s strict Lean axiom list and Rocq closed-context count.

- **Exit gate:** `./core/verify.sh --strict` and `./core/verify_ext.sh --strict` pass in both Lean 4 and Rocq 9 with zero extra axioms, plus a unit instantiation of `certified_chain` on a 2-hop chain (`M ← F1 ← F2`).

### Phase B — First Complete In-`disp` Checker Refinement Witness (`FlatStore` ↔ `SixBucketStore`)

**Scope:** Close PR #231's open witness gap by proving `FlatStore` refines `SixBucketStore` *inside `disp`*, and feeding the resulting certificate into Phase A's `certified_transfer`. This is the **hard scalability gate** before Phases C and D.

1. **Modular VDC decomposition (mirroring `StoreReplay`/`Replay`/`Paired`):**
   - Define `R_env : Tree -> Tree -> Type_0` relating a `SixBucketStore` environment to a `FlatStore` environment (same `pruned` flag and matching logical projections per bucket tag).
   - Build small, independently cached `.disp` lemma modules using `RelCell` and `RelPaste` ([`lib/virtual_double/cell.disp`](lib/virtual_double/cell.disp)):
     - Store primitives: `empty_env`, `with_pruned`, `push_*`, `same_subst`/`same_eqs`, `resolve_head`, `deep_resolve`, `env_lookup_tagged`, `env_has_pair`, `env_has_univ_le`.
     - Symbolic machine: `check_eq_go`, `env_lookup_memo`, `m_step_env`, `m_steps_env_go`.
     - Proof handlers & walker: `Ops.*` / `dispatch_row`, `eff_engine`, `Ty.assume_verified`, `cert_walk`.
   - Discharge end-to-end verdict equality `{c : Tree} -> Eq(FlatChecker.check_cert(c), check_cert(c))` via `ObserveCell` ([`lib/virtual_double/optimization.disp`](lib/virtual_double/optimization.disp)), packaging `Refines(check_cert, FlatChecker.check_cert, id)`.
2. **Independent Lean/Rocq acceptance witness:**
   - Export the resulting closed `Cert` tree and verify `EvalsTo KernelTree.t_check_cert cert tTrue` directly in Lean 4 and Rocq 9 (via lifted `check_cert_m` reduction or verified step trace — never trusting the native loader's boolean report).
   - Instantiate Phase A's `certified_transfer` with that witness to prove `CertifiedChecker FlatTree.t_check_cert` **without** invoking `store_replay`.
3. **Measure scalability:** Record cold/warm check time, search interactions, packed proof DAG size (`boot/disp-boot` `refinement_profiles`, [`scripts/bench-kernel.py`](scripts/bench-kernel.py)), and Lean/Rocq witness-checking time/memory.

- **Exit gate:** Complete `FlatStore` ↔ `SixBucketStore` refinement certificate accepted by pinned `check_cert` *and* independently witnessed under `EvalsTo` in Lean 4 and Rocq 9; per-lemma cold replay beats `skip_case`'s 27.19s monolithic cost (target: a few seconds per cached lemma module), and end-to-end witness verification completes within bounded memory/time. If replay or witness checking blows up, fix proof sharing / `auto.disp` / witness lifting before starting Phase C.

### Phase C — First Non-Identity Certificate Translator $D$ (Proof-Format & Derived-Rule Refinement)

**Scope:** Validate non-identity $\mathbf{Poly}$/dialens translators $D : \text{Cert}_F \to \text{Cert}_M$ and `SameClaim` preservation against today's locked `check_cert` (still zero edits to Lean/Rocq proofs of `core/kernel.disp`).

1. **Build $D$ as a structural morphism $\mathfrak{m}_{P_F} \to \mathfrak{m}_{P_M}$:**
   - Map each $F$-specific proof op forward to a finite `ProofOp` derivation tree in $M$, pulling $M$'s premise slots backward to $F$'s continuations, while walking `Cert.deps` to preserve dependency DAG shape and capability rows (`SameClaim(c, D(c))`).
2. **Prototype two concrete targets (lowest-risk first):**
   - **C1 — Compact / batched proof format (`F_batch`):** Add a fused/compact proof op (e.g., batched `Pi_Intro` or fused step+check node) with an expansion translator `D_batch : Cert_batch -> Cert_core`. Proves the full non-identity `Refines(M, F_batch, D_batch)` pipeline end-to-end inside `disp` and connects via Phase A's `certified_transfer` (and `certified_chain` on top of Phase B's `FlatChecker`).
   - **C2 — Derived-rule elimination probe:** Prototype dropping one candidate rule at a time (`PureOp.StepGoal`, then `IndOp.MemoEval`, then `TreeRecOp` under `ROW_ELIM`) with constructive translators `D` into the reduced checker, testing whether same-tree semantics and capability-row policies hold without blowup.
3. **Mandatory translation benchmarks:** Measure translator time, proof-size ratio $|D(c)| / |c|$, and replay time on:
   - `nat_add` ([`core/kernel.test.disp:185`](core/kernel.test.disp)),
   - `add_rhs` ([`core/kernel.test.disp:428`](core/kernel.test.disp), exercises `IndOp.MemoEval`),
   - `ack` ([`core/kernel.test.disp:449`](core/kernel.test.disp), nested induction + `MemoEval` under `ROW_IND` and `ROW_ELIM`),
   - `skip_case` ([`lib/prover/refinement_cases.disp:26`](lib/prover/refinement_cases.disp)).

- **Exit gate:** At least one real non-identity `(F, D)` proved sound in `disp` (including `SameClaim` and transitive row preservation) and certified via Phase A's `certified_transfer`/`certified_chain` with an independent `EvalsTo` witness; measured $|D(c)| / |c|$ and replay cost table across `nat_add`, `add_rhs`, `ack`, and `skip_case` establishes which rules can safely leave $M$ in Phase D.

### Phase D — Minimal Executable Reference Kernel $M$ Design & Bake-Off (Gated on Phases B–C)

**Do not touch Lean/Rocq soundness proofs for `core/kernel.disp` until Phases B and C succeed.**

**Scope:** Shrink the audited Layer 1 TCB below today's **1,365 `.disp` LOC** (and **7,420 Lean / 6,874 Rocq core LOC**) by comparing two concrete candidates in `.disp` *before* paying the one-time Lean/Rocq verification cost:

| Criterion | Candidate D1 — $M_{\text{sym}}$ (Minimal Symbolic Checker) | Candidate D2 — $M_{\text{gat}}$ (Non-Symbolic Realizer Checker) |
|---|---|---|
| **Core idea** | Stripped flat-store symbolic polynomial/dialens checker: drops `SixBucketStore`, bucket-dirty specialization (`same_subst`/`same_eqs`), and only those rules Phase C proved cheaply derivable (`StepGoal`, optionally `MemoEval`/`TreeRecOp`). | Concrete derivation checker inspired by `tree-semantics`'s `GatTree` (generalized algebraic theory of trees): drops [`core/sym_machine.disp`](core/sym_machine.disp) (386 LOC) and `Model.lean` (2,248 LOC) entirely, checking explicit combinatory/realizer derivations with zero symbolic machine. |
| **Target `.disp` TCB** | ~300–450 LOC | ~150–250 LOC |
| **Expected Lean/Rocq proof size** | Moderate shrink (simpler flat-only `Model` + fewer `Sound` handlers) | Large shrink (eliminates symbolic `Sim`/`InvSim` `Model` bulk altogether) |
| **Rules retained / risk** | Retains load-bearing rules (`IndOp` on arbitrary function trees, `WRecOp` where child calls are not structural subterms per [`Recursors.lean:145–173`](core/lean/Recursors.lean), `SplitValid`, binary `FRes` `StepHyp`, row gating). Low translator risk ($D$ is nearly identity). | High translator risk: $D : \text{Cert}_{\text{sym}} \to \text{Cert}_{\text{gat}}$ must compile symbolic runs, `triage` splits, `MemoEval`, and nested induction into concrete derivations — strictly gated on avoiding exponential blowup on `nat_add`, `ack`, and `skip_case`. |

**Coupled-caller & total-TCB accounting (before committing to either candidate):**
- Production callers ([`lib/frontend/loader.disp:970–1016`](lib/frontend/loader.disp), [`lib/frontend/rows.disp`](lib/frontend/rows.disp), [`lib/guards.disp`](lib/guards.disp), [`boot/disp-boot/src/lib.rs`](boot/disp-boot/src/lib.rs)) do **not** need to run slow $M$ at compile time — they keep running the fast certified checker $F_{\text{prod}}$ (initially today's `core/kernel.disp`), while the provenance manifest ([`core/kernel.lock.json`](core/kernel.lock.json), [`core/export.py`](core/export.py), [`lib/tools/core_trees.disp`](lib/tools/core_trees.disp)) pins $M$ plus the verified chain $M \Leftarrow F_{\text{prod}}$.
- Account separately for [`core/power_kernels.disp:107, 191–207`](core/power_kernels.disp) (`core/power_kernels.lock.json`), which calls `eff_engine(H_FULL, ...)` directly in open extension contexts.
- Count **total** reachable `.disp` lines (including `primitives.disp`, `eff.disp`, and any machine helper) plus total handwritten Lean 4 and Rocq 9 lines verifying $M$ and `CertifiedTransfer`.

- **Exit gate (Bake-Off Decision Rule):**
  1. Prototype both D1 and D2 in `.disp` with translators $D$ from current `core/kernel.disp` and benchmark `nat_add`, `add_rhs`, `ack`, and `skip_case`. Pick D2 *only* if its translator $D$ stays tractable in size and replay cost and `Refines(D2, kernel.disp, D)` is provable in `disp`; otherwise pick D1.
  2. Total audited TCB must genuinely shrink (target: $\ge 40\%$ fewer audited `.disp` lines and net drop in handwritten Lean + Rocq LOC).
  3. One-time Lean 4 + Rocq 9 verification of winning $M$ + `CertifiedTransfer` passes `./core/verify.sh --strict` and `./core/verify_ext.sh --strict`, and current production `core/kernel.disp` refines $M$ via an independently witnessed `Refines(M, kernel.disp, D)` certificate.

### Phase E — RSI / Swarm-Ready Self-Optimizing Checker Loop (`GOALS.md` Interface)

**Scope:** Expose the 3-layer stack as the exact interface for an automated optimizer or multi-agent swarm ([`GOALS.md`](GOALS.md)), allowing continuous checker optimization without ever expanding the external TCB $(S, M)$.

1. **Candidate contract:** Relative to the active certified frontier $(F_k, \text{chain}_k)$ rooted at frozen $(S, M)$, any candidate proposal is a 4-tuple:
   $$\text{Candidate} = \big(F_{\text{new}},\; D : \text{Cert}_{F_{\text{new}}} \to \text{Cert}_{F_k},\; \pi_{\text{ref}},\; \text{meta}\big)$$
   where $\pi_{\text{ref}}$ is a `Cert` (typically assembled from cached [`lib/virtual_double/`](lib/virtual_double/cell.disp) `RelCell`/`ObserveCell` lemmas) establishing `Refines(F_k, F_new, D)` (including `SameClaim` and transitive capability-row preservation).
2. **Zero-trust acceptance & scoring gate:**
   - **Hard soundness verdict (0/1):** Run certified $F_k$ on $\pi_{\text{ref}}$ (mirroring [`lib/legacy_compiler/flywheel/kernel_cert.disp`](lib/legacy_compiler/flywheel/kernel_cert.disp): zero trust in the proposer or search policy). Reject on `false`, timeout, or OOM. At release checkpoints, compact or externally check the chain's `EvalsTo` witnesses against Lean/Rocq's `certified_chain`.
   - **Held-out cost scoring:** Benchmark $F_{\text{new}}$ on disjoint held-out workloads via [`scripts/perf.py`](scripts/perf.py) (`--preset edits`, `--preset quick`) and [`scripts/bench-kernel.py`](scripts/bench-kernel.py) + `refinement_profiles`, following PR [#260](https://github.com/libdither/disp/pull/260)'s strict decoupled-cohort discipline ([`archive/experiments/proof-policy/README.md`](archive/experiments/proof-policy/README.md): bracketed local baselines, sequential AB/BA confirmation, and a `<= 0%` unseen-domain shift gate). Track cold/warm replay CPU, wall time, RSS, packed proof DAG size, and amortized verification cost of $\pi_{\text{ref}}$ itself (blocking reward hacking that shrinks proofs by inflating unchecked step cost or translation blowup).
3. **Parallel backend certification:** Lower promoted $F_{\text{new}}$ through [`lib/wire/graph.disp`](lib/wire/graph.disp) → [`lib/x86/verify_laws.disp`](lib/x86/verify_laws.disp) / [`lib/gpu/proofs.disp`](lib/gpu/proofs.disp) + [`lib/legacy_compiler/flywheel/certified_extract.disp`](lib/legacy_compiler/flywheel/certified_extract.disp) + [`lib/legacy_compiler/flywheel/elf_audit.disp`](lib/legacy_compiler/flywheel/elf_audit.disp) independently of the logical refinement chain.
4. **Chain compaction:** Periodically rebase `Refines(M, F_new, D_total)` directly onto $M$ (or compose translators at checkpoints) so external chain audit stays $O(1)$ hops even after many optimization generations.

- **Exit gate:** An automated loop proposes a new checker optimization beyond `SixBucketStore`, verifies its `Refines` certificate under the active certified checker, demonstrates net wall/CPU savings on held-out [`scripts/perf.py`](scripts/perf.py) + [`scripts/bench-kernel.py`](scripts/bench-kernel.py) workloads after charging verification cost, and leaves Layer 0 ($S$) and Layer 1 ($M$) untouched.

---

## 5. Settled Invariants & Key Risks

### Settled design invariants

1. **External trust anchor stays minimal and Init-only:** Lean 4 and Rocq 9 keep 1:1 parity on `Spec`, `Realizability`, `BSpec`, `CertifiedTransfer`, `certified_chain`, and strict axiom checks (`core/verify.sh --strict`).
2. **No circular self-soundness:** Every certified checker chain terminates at externally verified $M$ via independent `EvalsTo` acceptance witnesses, never trusting the native loader.
3. **Full claim & policy transfer:** `SameClaim` always enforces `(ty, val)` / `PackedClaims`, dependency closure (`cert_walk`), and `RowPolicy` at every reachable `ImportPath` node.
4. **Realizability vs. PERs:** Unary realizability (`Formed`/`Realizes`) covers all capability rows; PER extensionality ([`lib/hott/per.disp`](lib/hott/per.disp)) is proved explicitly per program/family, never assumed from capability rows.
5. **Two orthogonal axes:** Tree Calculus refinement ($F \Rightarrow M$, this plan) and native CPU/GPU execution ($F_{\text{native}} \Rightarrow F$, [`CONTINUOUS_RSI.md`](CONTINUOUS_RSI.md)) stay decoupled.
6. **Fallback preservation:** Keep `core/flat.sh` and `store_replay` green until the verified refinement chain strictly supersedes them *(done: superseded by `TransferCore` + `Witness`/`MinWitness` and retired)*.

### Key engineering risks (gated empirically)

- **In-`disp` proof scalability (Phase B gate):** If modular `RelCell` proofs of `FlatStore` ↔ `SixBucketStore` still hit replay or memory bottlenecks, fix proof sharing / caching before expanding scope.
- **Lean/Rocq witness replay cost (Phase B gate):** Checking `EvalsTo M cert tTrue` for a large `disp`-generated refinement certificate inside Lean/Rocq kernel reduction can hit heartbeat limits unless run through lifted definitions (`check_cert_m`) or modular step witnesses.
- **Translator blowup (Phase C & D gate):** Dropping `MemoEval` or the symbolic machine (`D2`) risks super-polynomial certificate expansion on `add_rhs`, `ack`, or `skip_case`; the bake-off decides on measured ratios, not speculation.
- **Open extension contexts (Phase D gate):** [`core/power_kernels.disp`](core/power_kernels.disp) invokes `eff_engine(H_FULL, ...)` directly; any cutover of $M$ must either preserve `H_FULL` for extensions or generalize `CertifiedTransfer` to open `eff_engine` contexts.

---

## 6. Execution Results (Phases A–D Complete; Phase E Partially Implemented)

Phases A–D are implemented and verified end-to-end across Lean 4 (Init-only, `[propext, Quot.sound]`), Rocq 9 (Init-only, `Closed under the global context`), `disp`, and `boot/disp-boot`. Phase E foundational infrastructure, polymorphic VDC engine/walker proofs, an experimental runnable Layer 2 `TrieEnv` checker, public AB/BA benchmarks, and an experimental type-bound `--profile checker` RSI gate are implemented with zero edits to frozen Tier 1a `core/` (remaining Phase E exit-gate items are tracked in §6.3).

### 6.1 Measured TCB shrinkage (Layer 0 + Layer 1)

| Layer / artifact | Legacy baseline (`1a84d0efab03`) | Legacy + `Transfer` | Minimal $M_{\text{sym}}$ (`core/min_kernel.disp`) | Delta vs baseline |
|---|---:|---:|---:|---:|
| **Layer 1 `.disp` checker** | 1,365 LOC (5 files, 252 defs) | 1,365 LOC | **838 LOC** ([`core/primitives.disp`](core/primitives.disp) 70 + [`core/min_kernel.disp`](core/min_kernel.disp) 768; 160 defs, 17,719 unique DAG nodes) | **−527 LOC (−38.6%)** |
| **Layer 0+1 handwritten Lean 4** | 7,420 LOC | 8,045 LOC | **6,940 LOC** (`Tree`, `Lift`, `Semantics`, `Sem`, `MinSpec`, `MinModel`, `MinRecursors`, `MinSound`, `MinProofs`, `MinRealizability`, `MinTransfer`) | **−480 LOC (−6.5%)** *(−1,105 vs +`Transfer`)* |
| **Layer 0+1 handwritten Rocq 9** | 6,874 LOC | 7,496 LOC | **6,467 LOC** (1:1 Rocq mirrors of the 11 Lean modules above) | **−407 LOC (−5.9%)** *(−1,029 vs +`Transfer`)* |

- Layer 0 semantic definitions are factored into [`core/lean/Semantics.lean`](core/lean/Semantics.lean) (82 LOC) and [`core/rocq/Semantics.v`](core/rocq/Semantics.v) (80 LOC) with zero dependency on `KernelTree` or `MinTree`.
- Standalone Layer 0+1 verification runs via [`core/verify_min.sh`](core/verify_min.sh) `--strict` (pinned by [`core/min_kernel.lock.json`](core/min_kernel.lock.json), `check_cert` SHA-256 `8a4e62c61ea5dea9...`) and is wired into [`.github/workflows/core.yml`](.github/workflows/core.yml) alongside [`core/verify.sh`](core/verify.sh) `--strict` and [`core/verify_ext.sh`](core/verify_ext.sh) `--strict`.

### 6.2 Phase-by-phase deliverables & benchmarks

- **Phase A — Parameterized `CertifiedTransfer` & `certified_chain`:**
  - Landed shared Layer 0+1 transfer core [`core/lean/TransferCore.lean`](core/lean/TransferCore.lean) (709 LOC) and [`core/rocq/TransferCore.v`](core/rocq/TransferCore.v) (707 LOC) with zero dependency on `KernelTree` or `MinTree`, instantiated by [`core/lean/Transfer.lean`](core/lean/Transfer.lean) / [`core/rocq/Transfer.v`](core/rocq/Transfer.v) and minimal-kernel mirrors [`core/lean/MinTransfer.lean`](core/lean/MinTransfer.lean) / [`core/rocq/MinTransfer.v`](core/rocq/MinTransfer.v), proving all 22 theorems (`CertifiedChecker`, `SameClaim`, `sameClaimCheck_eq`, `certRowsOk_policy`, `certified_transfer`, `certified_chain`, `certified_transfer_param`, `certified_chain_param`, `certified_transfer_universal`, `chain_unit_demo`).
  - The legacy paired-store replay stack (`Equivalence.{lean,v}`, `Paired.{lean,v}`, `Replay.{lean,v}`, `StoreReplay.{lean,v}`, `core/paired.py`, `core/flat.sh`) has been retired now that `TransferCore` + `Witness`/`MinWitness` strictly supersede it.

- **Phase B — Modular VDC store refinement & external `EvalsTo` witnesses:**
  - Modular `SixBucketStore` ↔ `FlatStore` store-primitive & symbolic-machine cells landed in [`lib/checkers/store_filters.disp`](lib/checkers/store_filters.disp), [`lib/checkers/store_refinement.disp`](lib/checkers/store_refinement.disp) (also surfaced as a verified `ReprView` via `ReprCell.observe_view`), and [`lib/checkers/store_refinement.test.disp`](lib/checkers/store_refinement.test.disp) (7/7 verified under `bin/disp test --verify`).
  - Added `vdc_store_case` in [`lib/prover/refinement_cases.disp`](lib/prover/refinement_cases.disp) and `refinement_profiles` in [`boot/disp-boot/src/lib.rs`](boot/disp-boot/src/lib.rs): **15.98s** cold replay (26.4M replay interactions, 35.7M search interactions, 3,014 DAG words) vs `skip_case`'s **49.15s** (58.5M replay / 77.7M search, 2,293 DAG words) — 2.2× fewer replay interactions while proving 4× as many store writes via pasted `RelCell`s.
  - Built zero-trust trace witness pipeline ([`core/fast_lift.py`](core/fast_lift.py), [`core/export_witness.py`](core/export_witness.py), [`lib/checkers/trace_cert.disp`](lib/checkers/trace_cert.disp), [`lib/checkers/witness_bundle.disp`](lib/checkers/witness_bundle.disp) + [`lib/checkers/witness_bundle.test.disp`](lib/checkers/witness_bundle.test.disp), [`core/lean/Witness.lean`](core/lean/Witness.lean) 185 LOC, [`core/rocq/Witness.v`](core/rocq/Witness.v) 170 LOC): independently verifies a 2-hop chain (`t_check_cert ←[id] F_fast ←[D_batch] F_batch`, 189 trace steps) in both Lean 4 and Rocq 9 with zero extra axioms.

- **Phase C — Non-identity $\mathbf{Poly}$ translators & derived-rule elimination benchmarks:**
  - [`lib/checkers/checker_refinement.disp`](lib/checkers/checker_refinement.disp) + [`lib/checkers/checker_refinement.test.disp`](lib/checkers/checker_refinement.test.disp) prove `F_batch` (`BatchSeq` op tag 19 + `D_batch` expansion) and `SameClaim` inside `disp`; [`lib/checkers/rule_elim_bench.disp`](lib/checkers/rule_elim_bench.disp) + [`lib/checkers/rule_elim_bench.test.disp`](lib/checkers/rule_elim_bench.test.disp) (27/27 tests) benchmark eliminating `PureOp.StepGoal`, `IndOp.MemoEval`, and `TreeRecOp`.
  - Measured proof-tree size ratios (`unique DAG nodes / total AST nodes`):

| Workload | Original | `D_batch` (compressed) | `D_no_stepgoal` | `D_no_memo` | Combined `D_d1` (`StepGoal` + `MemoEval`) |
|---|---:|---:|---:|---:|---:|
| `nat_add` | 392 / 3,067 | 392 / 3,067 (1.00×) | 392 / 3,067 (1.00×) | 392 / 3,067 (1.00×) | 392 / 3,067 (1.00× / 1.00×) |
| `add_rhs` (`MemoEval`) | 389 / 2,617 | 390 / 2,655 (1.01×) | 389 / 2,617 (1.00×) | 394 / 2,617 (1.01× / 1.00×) | 394 / 2,617 (1.01× / 1.00×) |
| `ack` (`MemoEval` + nested `Ind`) | 437 / 6,910 | 439 / 6,950 (1.01×) | 437 / 6,910 (1.00×) | 443 / 7,021 (1.01× / 1.02×) | 443 / 7,021 (1.01× / 1.02×) |
| `reuse_left` (`StepGoal`) | 534 / 1,869 | 535 / 1,909 (1.02×) | 531 / 1,853 (0.99×) | 534 / 1,869 (1.00×) | 531 / 1,853 (0.99× / 0.99×) |
| `skip_case` | 936 / 22,044 | 939 / 22,156 (1.01×) | 1,191 / 21,932 (1.27× / 0.99×) | 936 / 22,044 (1.00×) | 1,191 / 21,932 (1.27× / 0.99×) |

  - **Rule-elimination verdict:** `PureOp.StepGoal` and `IndOp.MemoEval` both eliminate cleanly at ~1.00–1.02× AST cost; `TreeRecOp` is **retained** because eliminating it requires `Cap.Ind`, which violates `ROW_ELIM` capability policy (confirmed by `cert_tr_add` / `cert_tr_ack` policy-barrier tests).

- **Phase D — Bake-off (D1 vs D2) & standalone minimal kernel with 2-hop witness chain:**
  - **Bake-off ([`lib/checkers/bakeoff_d1_d2.disp`](lib/checkers/bakeoff_d1_d2.disp) + [`lib/checkers/bakeoff_d1_d2.test.disp`](lib/checkers/bakeoff_d1_d2.test.disp), 34/34 tests):** Candidate D2 ([`lib/logics/ref_gat.disp`](lib/logics/ref_gat.disp), 229 LOC, zero symbolic machine) blew up certificate ASTs by **118×–206×** (**8.6×–12.1×** unique DAG nodes) on trivial `Nat(0..2)` checks (`Nat(0)`: 309 DAG / 8,380 AST vs `PureOp.Check(32)` 36 / 71; `Nat(1)`: 820 / 27,833 vs 68 / 135; `Nat(2)`: 1,182 / 51,871 vs 132 / 263) and **989 DAG / 80,745 AST** on just the base case `nat_add(0, b) = b`. **Candidate D1 ([`core/min_kernel.disp`](core/min_kernel.disp))** wins decisively.
  - **Zero-axiom 2-hop chain grounded directly at `MinTree.t_check_cert`:** [`lib/checkers/min_witness_bundle.disp`](lib/checkers/min_witness_bundle.disp) + [`lib/checkers/min_witness_bundle.test.disp`](lib/checkers/min_witness_bundle.test.disp) (10/10 tests, zero dependency on `core/kernel.disp`) + [`lib/checkers/min_trace_cert.disp`](lib/checkers/min_trace_cert.disp) + [`core/export_witness.py`](core/export_witness.py) (`--min`, 81 trace steps, 5,533 unique nodes) + [`core/lean/MinWitness.lean`](core/lean/MinWitness.lean) (175 LOC) + [`core/rocq/MinWitness.v`](core/rocq/MinWitness.v) (170 LOC) prove:
    1. **Hop 1:** `MinTree.t_check_cert ←[id] F_min_fast` (`mhop1_accepted`, `mhop1_certified`).
    2. **Hop 2:** `F_min_fast ←[D_prod] F_prod_min` (`mhop2_accepted`, `mhop2_chained`), where `D_prod` translates production `core/kernel.disp` syntax (eliminating both `PureOp.StepGoal` and `IndOp.MemoEval` with `msame_claim_check` enforcing `(ty, val)` and transitive `ImportPath` row preservation) and `F_prod_min` accepts real production certificates (`nat_add`, `add_rhs`, `ack`, `reuse_left`, `tr_add`, `tr_ack`, `reader_case`).
  - **Layer 2 VDC upgrade (`TrieMap` store + `MemoCell` bucket-cached checker, zero new Lean/Rocq lines):** [`lib/checkers/trie_memo_checker.disp`](lib/checkers/trie_memo_checker.disp) (38 kernel-verified definitions & theorems, reusing [`lib/virtual_double/hash_map.disp`](lib/virtual_double/hash_map.disp), [`memo.disp`](lib/virtual_double/memo.disp), and [`repr.disp`](lib/virtual_double/repr.disp)) + [`lib/checkers/trie_memo_checker.test.disp`](lib/checkers/trie_memo_checker.test.disp) (23/23 tests including constant-hash & constant-slot collision tests):
    1. Proves a depth-`d` binary hash-trie store (`TrieEnv`, 32 buckets at `d = 5` with `tree_hash5`) refines Layer 1 `Min.env_lookup_tagged` on `Subst` and `Typed` entries via `HashMap.put_cell`, `RelPaste`, and `ReprCell.observe_view` (isolated 64-query lookup on a 256-entry flat log: **0.531 ms → 0.318 ms**, **1.67× faster**).
    2. Proves slot-bucketed batch memoization (`MemoCell` + `BucketCache`) exact and soundness-preserving for any certified checker `M` (exercised on Layer 1 `Min.check_cert` and certified Layer 2 `MinW.F_prod_min`; inside `disp-native`, the runtime `APPLY_MEMO` table already deduplicates pointer-identical calls, so pure-Disp `MemoCell` primarily benefits non-memoizing compiled x86/Wasm/prover targets).

- **Phase E (in progress) — Polymorphic `eff_engine` + `cert_walk` VDC stack, verified `TrieEnv` core fragment, experimental runnable Layer 2 `TrieEnv` checker, and experimental type-bound RSI checker gate (zero edits to Tier 1a `core/`):**
  - **Verified generic VDC engine/walker stack ([`lib/checkers/engine_refinement.disp`](lib/checkers/engine_refinement.disp) + [`lib/checkers/engine_refinement.test.disp`](lib/checkers/engine_refinement.test.disp), 30 + 46 decls kernel-verified, 20/20 tests):**
    - Factors `eff_engine_cell`, `open_handler_extend`, `open_handler_compose_cell`, `cert_walk_go_cell`, `engine_run_pf_cell`, `cert_walk_top_cell`, `cert_walk_cell`, `cert_walk_repr_view`, and `cert_walk_refines` polymorphically over any two store representations `(S1, S2)` and relation `R_env : S1 -> S2 -> Type_0`.
    - Instantiated and verified on both `SixBucketStore` (`engine_refinement.test.disp`, exercising both `true`/`false` branches of the tag-2 open extension handler and direct `cert_walk_cell`/`cert_walk_repr_view`/`cert_walk_refines` wrappers) and `TrieEnv` (`trie_checker_e2e.disp`).
  - **Verified `TrieEnv` core fragment & experimental runnable checker ([`lib/checkers/trie_fast_ops.disp`](lib/checkers/trie_fast_ops.disp) 28/28 decls + [`lib/checkers/trie_checker_e2e.disp`](lib/checkers/trie_checker_e2e.disp) 26/26 decls + [`lib/checkers/trie_checker_e2e.test.disp`](lib/checkers/trie_checker_e2e.test.disp) 81/81 tests):**
    - **Verified fragment (Part 1):** Proves `trie_has_typed_cell`, `trie_resolve_head_cell`, `trie_typed_handler_cell`, `trie_cert_walk_eq`, `trie_cert_walk_view` (`ReprView`), and `trie_cert_walk_refines` (`RefinesType`) symbolically for arbitrary depth `d : Nat` and hash `hash : Tree -> List(Bool)` over a simplified typed-lookup/sequence handler fragment (not yet the full 17-op Layer 1 dispatcher), plus heuristic 5-bit structural key hash `env_key_hash5` (unary `nat_mod32` + bounded LFSR mix; $O(d + \text{bucket\_len})$ lookup without a universal uniformity guarantee on arbitrary compound keys).
    - **Experimental uncertified runnable checker (Part 2):** Implements `make_trie_checker`, `F_trie_min`, `F_trie_min_d3`, `F_trie_min_h5` (all **17** `core/min_kernel.disp` ops) and `F_trie_prod` (all **19** production ops via `D_prod`), combining `TrieEnv` (`Subst` + `Typed` hash tries) with separated `Memo`/`Pred` auxiliary buckets in `te_m_step` (differentially tested against `Min.check_cert` across production certs, `W`/`WRec`/`Intensional`, `Memo`/`Pred`, and malformed continuations). Because Part 1's fragment theorem does **not** certify Part 2's full 17-op `F_trie_min`, the type-bound gate rejects promoting `F_trie_min` until a full-endpoint refinement proof exists.
  - **Public bracketed AB/BA runtime benchmark ([`scripts/bench-layer2-checker.py`](scripts/bench-layer2-checker.py), 4 strictly alternating AB/BA pairs per workload, fresh memory-capped processes, pure in-process checker evaluation time via `IO.monotonic_ns` with anti-hoisting guards and pre-timing negative-cert sanity checks):**

| Workload | Baseline | Candidate | Base med | Cand med | Median Δ | Speedup | Wins | Peak RSS (Base → Cand) |
|---|---|---|---:|---:|---:|---:|---:|---:|
| `small_real` (6 real certs via `D_prod`) | `Min.check_cert` | `Trie.F_trie_min` | 2,431.21 ms | 1,665.84 ms | **−31.48%** | **1.46×** | 4/4 | 163.1 → 155.6 MiB |
| `small_real_prod` (6 real certs, incl. `D_prod`) | `K.check_cert` | `Trie.F_trie_prod` | 49.56 ms | 4,100.80 ms | +7,893.60% | 0.01× | 0/4 | 109.6 → 189.8 MiB |
| `scale_4` (`N=4` flat deps, `Q=4` lookups) | `Min.check_cert` | `Trie.F_trie_min` | 7.32 ms | 9.69 ms | +32.27% | 0.76× | 0/4 | 103.9 → 133.7 MiB |
| `scale_8` (`N=8` flat deps, `Q=8` lookups) | `Min.check_cert` | `Trie.F_trie_min` | 13.40 ms | 14.21 ms | +4.87% | 0.94× | 1/4 | 104.1 → 133.9 MiB |
| `scale_16` (`N=16` flat deps, `Q=16` lookups) | `Min.check_cert` | `Trie.F_trie_min` | 30.06 ms | 26.25 ms | **−7.22%** | **1.15×** | 4/4 | 104.5 → 134.5 MiB |
| `scale_64` (`N=64` flat deps, `Q=64` lookups) | `Min.check_cert` | `Trie.F_trie_min` | 245.94 ms | 100.73 ms | **−59.05%** | **2.44×** | 4/4 | 108.7 → 134.6 MiB |
| `scale_128` (`N=128` flat deps, `Q=128` lookups) | `Min.check_cert` | `Trie.F_trie_min` | 1,082.54 ms | 221.44 ms | **−80.03%** | **4.89×** | 4/4 | 121.9 → 134.2 MiB |
| `scale_256` (`N=256` flat deps, `Q=256` lookups) | `Min.check_cert` | `Trie.F_trie_min` | 4,034.43 ms | 403.59 ms | **−90.00%** | **10.00×** | 4/4 | 167.2 → 134.3 MiB |
| `scale_256` (`N=256` vs legacy `SixBucketStore`) | `K.check_cert` | `Trie.F_trie_min` | 95.75 ms | 343.16 ms | +254.07% | 0.28× | 0/4 | 106.8 → 134.3 MiB |
| `scale_256` (`d=3` depth A/B) | `Min.check_cert` | `Trie.F_trie_min_d3` | 3,038.63 ms | 293.00 ms | **−90.99%** | **10.37×** | 4/4 | 166.5 → 134.3 MiB |
| `scale_256` (`tree_hash5` hash A/B) | `Min.check_cert` | `Trie.F_trie_min_h5` | 3,019.88 ms | 427.41 ms | **−86.53%** | **7.07×** | 4/4 | 166.8 → 133.9 MiB |
| `unseen_shift` (`N=128` compound `(k,(k,t))` keys) | `Min.check_cert` | `Trie.F_trie_min` | 1,024.15 ms | 163.58 ms | **−83.48%** | **6.26×** | 4/4 | 121.7 → 133.7 MiB |

  - **Measured takeaways:** Against Layer 1 `Min.check_cert`, experimental `F_trie_min` breaks even around **$N^* \approx 10$–$12$** imported facts, reaching **1.46×** on the 6 pre-translated production certificates (`small_real`), **10.00×** (and lower peak RSS) at `N=256`, and **6.26×** on compound-key `unseen_shift`; `env_key_hash5` outperforms `tree_hash5` on unary Nats (avoiding top-5-node bucket collapse), while `d=3` edges out `d=5` slightly at `N=256` due to lower trie-put allocation cost. Against legacy `core/kernel.disp` (`SixBucketStore`), pure-Disp `F_trie_min` is still 3.6× slower on `scale_256` (due to per-key hashing/trie allocation) and `F_trie_prod` pays `D_prod` translation + un-bucketed `eqs`/`aux` scans on `small_real_prod`. (Note: illustrative payback figures of `52.1` runs on `scale_256` / `246.9` runs on `small_real` use Part 1's `189s` cold verification time; a full 17-op proof will carry its own verification cost.)
  - **Experimental type-bound RSI checker-proposal gate ([`scripts/rsi/checker_gate.py`](scripts/rsi/checker_gate.py), wired into [`scripts/rsi/gate.py`](scripts/rsi/gate.py) `--profile checker --checker-proposal <json>`, unit- and live-kernel-tested in [`scripts/rsi/test_rsi.py`](scripts/rsi/test_rsi.py)):**
    - Enforces Tier 2/3 `lib/checkers/**/*.disp` scope on the complete diff (independently of `--from-worker`, rejecting symlinks, whitespace paths, Tier 1a/1b edits, arbitrary commands, and manifest threshold overrides — all admission thresholds come strictly from trusted `checker_policy` config).
    - Runs 3-phase incumbent verification (`DISP_MOD_CACHE=0` cold, `DISP_MOD_CACHE=1` clean cache-fill with exact `(module, decl)` parity, and `DISP_MOD_CACHE=1` true warm cache-hit) alongside an ephemeral gate-generated `gate_bind_check.disp` (Tier-1a-inlined `gate_refines_type`) that binds `Cand.<refinement_theorem>` directly to `Cand.<candidate_checker>` and the Layer 1 target (`Min.check_cert` or `K.check_cert`), with strict 10-token `verify_ns` parsing and worktree-anchored path matching.
    - Benchmarks the pinned detached baseline worktree (`--baseline-root`) against the candidate worktree (`--candidate-root`) on the exact bound export, scoring strictly alternating AB/BA pairs on exact integer nanoseconds with a `<= 0%` unseen-domain shift gate and enforced `max_payback_runs`, plus an optional policy-controlled existing-witness export smoke check (`maybe_run_witness_smoke`, verifying symlinks + SHA-256 across all 5 `core/` exporter scripts). Classified as experimental (`needs_human`, never auto-promoted) until remaining §6.3 items land.

### 6.3 Remaining Phase E exit-gate items & follow-ups

1. **Full 17-op VDC refinement proof & 6-bucket Layer 2 parity with `K.check_cert`:** Extend the verified Part 1 handler cell in [`lib/checkers/trie_checker_e2e.disp`](lib/checkers/trie_checker_e2e.disp) from the simplified typed-lookup/sequence fragment to all 17 `core/min_kernel.disp` ops so `F_trie_min` itself clears `gate_bound_refinement`, separate `eqs`/`aux` buckets to reach parity with legacy `SixBucketStore`, and emit Layer 1 certs directly from the frontend to avoid runtime `D_prod` cost.
2. **Candidate-bound witness compaction, private held-out suites, & live swarm campaign:** Generalize [`core/export_witness.py`](core/export_witness.py) from the fixed 2-hop bundles to arbitrary candidate-bound chains with Lean 4 / Rocq 9 replay and persisted authenticated artifacts, move held-out/shift suites into private gate storage ([`CONTINUOUS_RSI.md`](CONTINUOUS_RSI.md) §3.4), emit append-only `pair` receipts into `decide.disp`, and run a live swarm campaign on `--profile checker` to close the Phase E exit gate.
3. **Open `power_kernels.disp` contexts:** Either rebase [`core/power_kernels.disp`](core/power_kernels.disp) onto `core/min_kernel.disp` or instantiate [`lib/checkers/engine_refinement.disp`](lib/checkers/engine_refinement.disp)'s `open_handler_compose_cell` (plus a simulation proof for its structural fallback) before retiring the legacy `core/kernel.disp` Lean/Rocq proofs.
