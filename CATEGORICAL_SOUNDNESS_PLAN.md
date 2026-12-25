# Categorical Semantics, Proof Engineering & Kernel Refinement Plan

*Revision 3 (2026-12-23). Sections 1–4 record the original baseline and goals. See [implementation results](#implementation-results) for the verification boundary and measurements.*

## 1. Goals & Honest Trust Boundary

This plan separates **four distinct workstreams**, each with its own measurable exit gate so no phase depends on speculative payoffs from a later one:

1. **Formation-conditional realizability bridge (Lean 4 + Rocq 9):** Characterize `core/lean/Spec.lean` and `core/rocq/Spec.v` cleanly in terms of a reflective Partial Combinatory Algebra (PCA) $\mathcal{A}$ (untyped Tree Calculus), realized assemblies, realized sections (`Pi`), dependent sequencing (`Sigma`), realized well-founded trees (`W`), and cumulative predicate universes — making the spec easier to audit without weakening or replacing the existing `BSpec` proofs.
2. **Targeted proof engineering in Lean 4 & Rocq 9:** Prototype Init-only proof automation on the real bulk of `Model` and `Sound` (paired `Sim`/`InvSim` stepping, operation-header decoding, `LayerSat` inversions), targeting a realistic **10–20%** net reduction with compile-time and readability gates.
3. **Stronger proof search & setoid-enriched categorical libraries in `disp`:** Extend `lib/presheaf.disp` and `lib/per.disp` with setoid-hom categories and partial-tracker PERs; instrument and improve `lib/theories/auto.disp` and fix `lib/theories/tactics.disp` reification gaps so real meta-proofs are succinct and fast.
4. **Store-independent replay & gated refinement bridge:** Fix physical-log dependence between `FlatStore` and `SixBucketStore`, prove store-level replay equivalence, and — *only* if an externally validated Lean/Rocq refinement bridge succeeds on a real example — evaluate extracting a smaller reference kernel.

### Explicit non-goals

- **No self-soundness breaking Gödel's 2nd theorem:** `disp` cannot prove absolute soundness of `H_FULL` inside `H_FULL` (`FOUNDATIONS.md` [P3], `research/LOB_AND_CURRY.md`). Lean 4 and Rocq 9 remain the external trust anchors.
- **No frontend/runtime TCB closure here:** Lean/Rocq verify the exported Tree Calculus definitions under `EvalsTo` (`TYPE_SYSTEM.typ`). Elaboration (`lib/frontend/`), native execution/codegen (`boot/disp-boot/`, `lib/x86/`), memo caching, and `core/export.py` remain separate verification/differential-testing tracks.
- **Zero heavyweight dependencies:** `core/lean/` and `core/rocq/` stay Init-only (no Mathlib, no external Rocq libraries).

---

## 2. Measured Baseline

Handwritten proof line counts (excluding generated `KernelTree` / `KernelLift`):

| Group | Lean 4 (`core/lean/`) | Rocq 9 (`core/rocq/`) | What dominates |
|---|---:|---:|---|
| Spec & semantics (`Spec`, `Sem`) | 630 | 616 | `ForallSem`, `WSem`, `TySemEff`, step-indexed `BLo`/`BUp` |
| Lifting & machine (`Tree`, `Lift`, `Model`) | 2,967 | 2,789 | `Sim` vs `InvSim`, lazy S, `Den`, `and_then`, tag inversions |
| Handler soundness & store (`Sound`, `Proofs`, `Store`, `Recursors`) | 2,959 | 2,604 | Per-rule `SoundHandler`, `StepHyp` inversion, `cert_walk`, `BSpec` |
| **Core subtotal** | **6,556** | **6,009** | `Model` + `Sound` = 4,297 Lean / 3,816 Rocq |
| Optional extensions (`ExtSpec`, `ExtProofs`) | 3,164 | 3,247 | 10 large-cardinal/power tiers (`H_SUPER` … `H_VOPENKA`) |
| **Grand total** | **9,720** | **9,256** | |

Important structural facts already true in the codebase:
- **Monotonicity automation already exists:** `Sound.lean:1933–1995` (`mono_step`) and `Sound.v:1662–1709` already reduce per-handler `GoLe` monotonicity to ~40 lines (< 3% of `Model` + `Sound`).
- **Shared handler helpers already exist:** split combinators (`Sound.lean:987–1044`), operation/continuation decoding (`Sound.lean:1219–1286`), `Ops_fn_call_sound` (`743–789`), and `Ops_intro_sound` (`1395–1451`).
- **Strict verification gates:** `core/verify.sh --strict` audits an explicit Lean theorem list (`verify.sh:105–120`) and requires an exact count of 61 Rocq `Closed under the global context` lines (`verify.sh:179–183`). Any new Lean/Rocq module or theorem must update both compilation lists and strict audit checks.

---

## 3. Corrected Mathematical Framing

### 3.1 Realizability bridge (and why raw accepted trees are *not* extensional universal objects)

Start from Tree Calculus as a **Reflective PCA** $\mathcal{A}$: `(Tree, EvalsTo)` with combinators (`K`, `S`), internal structural discrimination (`triage`), and decidable structural equality (`tree_eq`). Note the exact `S` law: `evals_S` gives the forward implication, while `evals_S_K` (`Tree.lean:554`) lets the right application diverge whenever the left returns a constant — so a strict two-way definedness law for that encoding would be false.

Over $\mathcal{A}$, distinguish explicitly:
- **Realized subsets / unary predicates** `P : Tree -> Prop` (equivalently, assemblies whose carrier is `{v | P v}` with realization relation `R v r := (r = v)` — **not** a constant assembly).
- **Extensional assemblies / PERs**, where distinct trees tracking the same behavior are identified.

Two critical corrections to naive categorical identifications:
1. **`SemInhabits` is conditional on type formation:** `SemInhabits T v := ∀ k P, EffTy k T P → P v` (`Spec.lean:94–95`) holds vacuously for any uninterpreted `T`. The semantic bridge must separate two judgments:
   - **Formation:** `∃ P, EffTy k T P` (unique up to pointwise `↔` by `tySemEff_det`, monotone in `k` by `tySemEff_cumul`; `Sem.lean:87–105`).
   - **Membership:** `P v` in that determined interpretation.
2. **Realizers vs. extensional universal objects:** Raw sets of accepted trees do **not** directly satisfy extensional universal properties:
   - *Pi counterexample:* `id_comb` and `K(t)` are distinct trees realizing the same function `Unit → Unit`, and every tree realizes `Empty → B`. So `ForallSem` characterizes **realizers of sections** (tracking codes of morphisms), not an extensional exponential whose elements are bare trees.
   - *W counterexample:* For `W(Unit, K(Empty))`, the polynomial $X \mapsto 1$ has a singleton extensional initial algebra, whereas `WSem` accepts `fork(t, f)` for every child-function tree `f`. So `WSem` characterizes **realized well-founded trees** (closure + structural induction); extensional initiality after quotienting remains a **deferred conjecture** until the category, quotient, and universal property are formally constructed.

The honest semantic bridge table:

| Construct | Actual semantics in `Spec.lean` / `Model.lean` | Bridge theorem to prove |
|---|---|---|
| `Empty`, `Unit`, `Bool` | Decidable Boolean predicates (`tEmpty`, `tUnit`, `Bool`) | Formation at level 0 + exact membership characterization |
| `Eq(a, b)` | `pair(v, a) == pair(t, b)` (requires `a = b` and witness `v = t`) | Subterminal assembly with explicit realizer `t` (preserving witness representation) |
| `Sigma(A, F)` | Sealed `and_then` sequencing first check and delayed dependent check | Full dependent-pair formation & membership theorem built on `EffSem_and_then` (`Model.lean:1910`) and `sigma_split` (`Recursors.lean:22`) — note membership is not generally decidable |
| `Pi(A, F)` | `ForallSem` via `TyOp.Forall` | Formation (`tySemEff_pi`) + characterization as **realizers of dependent sections** over the assembly of `A` |
| `W(A, B)` | `WSem` via `TyOp.InW` | Formation (`tySemEff_w`) + closure and structural induction for **realized well-founded trees** (deferring quotiented extensional initiality) |
| `Tree`, `Any` | Both admit every finite tree semantically; only `Tree` runs `triage` | Formation at level 0; explicitly preserve the operational distinction between semantic membership (`Any`) and elimination evidence (`Tree`) |
| `Universe(k)` | `EffTyUpto` cumulative hierarchy of interpretable effectful codes | Explicit decoding & closure laws for the represented type formers (deferring arbitrary small-map classification) |

Note on `TyOp` and `EffSem`: `TyOp` (`Forall`, `InUniv`, `InW`) is `disp`'s chosen 3-op request interface — not a uniquely minimal set (e.g., `Sigma` can wrap undecidable predicates, and the three requests could be packed under one tag). Likewise, `TySemEff` and `EffSem.op` enforce positive-input termination, continuation validity under the head obligation, and `Goal.Valid` admissibility — real invariants beyond an ordinary free monad.

### 3.2 Operational mechanisms of `ProofOp` (no premature fibration claims)

Rather than claiming an unproved Grothendieck topology or fibration (note: `Pi` introduction over `Empty` extends a satisfiable context to an unsatisfiable one, so its projection is not surjective), categorize `Sound.lean`'s handler steps by the **four actual mechanisms** already verified by `GoalResult` and `SoundHandler` (`Sound.lean:59–115`):

1. **Universal introduction & type formation:** `PiOp.Check`, `IndOp.Check`, `UnivOp.Check`, `WOp.Check` (formation and `sup` constructor branches), `TreeRecOp.Check`, `WRecOp.Check`.
2. **Existential extension by a computed/unpacked witness:** `PiOp.App`, `IndOp.App`, `WOp.Unpack`, `IndOp.MemoEval`.
3. **Exhaustive case refinement (with pruning):** `PureOp.StepHyp`, `PureOp.SplitValid`, `IntensionalOp.Split`, `IntensionalOp.SplitEq`.
4. **Sequential composition & closure:** `PureOp.Check`, `PureOp.AndThen`, `PureOp.Cut`, `PureOp.StepGoal`, `UnivOp.Transfer`, `Ops.finish_k`, `cert_walk`.

Only introduce formal fibration/covering terminology in Lean/Rocq if morphisms, composition, reindexing, and stability laws are actually proved.

### 3.3 PERs vs. capability rows

Removing `Cap.Intensional` does **not** give automatic PER preservation across all non-intensional rows. Concrete counterexample: `H_FULL` accepts `is_leaf` on `Nat` (`core/kernel.test.disp:984`), which distinguishes `0` and `2` even though `PER.Parity` (`lib/per.disp:93`) relates them. Therefore:
- Unary realizability (`Asm` / realized subsets) covers all rows including `ROW_INTENSIONAL`.
- `PER`-based extensionality applies to **explicitly respectful programs and families** (proved via `PER.fn` / `PER.Morph` or observational `Path`), never automatically from a capability row alone.

---

## 4. Phased Implementation Plan

Phases 1, 2, and 3 are independent and can proceed in parallel or sequentially. Phase 4 is a concrete, low-risk refinement experiment. Phase 5 is strictly gated on Phase 4 and an external Lean/Rocq bridge proof.

### Phase 1 — Formation-Conditional Realizability Bridge (Lean 4 + Rocq 9)

**Scope:** Zero edits to `core/kernel.disp`, `Model`, or `Sound`.

- Add `core/lean/Realizability.lean` and `core/rocq/Realizability.v` (provisional ~200–300 lines each, Init-only):
  - Define `ReflectivePCA` (with the forward `evals_S` law matching `evals_S_K` at `Tree.lean:554`) and instantiate it for `(Tree, EvalsTo, treeEq)`.
  - Define realized assemblies `(Carrier, Realizes)` explicitly and reuse the existing `ExactIn`, `ExactOut`, and `exactIn_out` bridge (`Sem.lean:221`) to expose a two-judgment API (`Formed k T` + `Realizes`).
  - Prove the missing **full dependent `Sigma` formation & membership theorem** (building on `EffSem_and_then` and `sigma_split`, plus the converse evaluation lemma, rejection of non-forks, dependent-family termination/interpretation premises, and exposing or replacing private `field_inv` in Lean).
  - Prove the **realized-section** characterization of `Pi`/`ForallSem`, the **realized-W closure & induction** characterization of `W`/`WSem`, the explicit-realizer subterminal characterization of `Eq`, and the decoding/closure laws for `Universe(k)`.
  - Export `RealizabilitySpec`, which **combines** these semantic/constructor lemmas with `bProofs` / `BProofs` to conclude explicitly that kernel acceptance plus type formation implies semantic membership (`ExactIn`).
- Update `core/verify.sh` (compilation lists, Lean axiom audit list, and Rocq's exact closed-context count).
- **Exit gate:** `./core/verify.sh --strict` passes with zero `sorry`/`Admitted` and zero extra axioms (`[propext, Quot.sound]` in Lean; exact updated closed-context count in Rocq).

### Phase 2 — Targeted Proof Engineering Prototype (Lean 4 + Rocq 9)

**Target:** Experimental **10–20%** net line reduction across `Model` + `Sound` (counting helper definitions/macros), with zero compile-time regression and equal or better readability.

Focus on the actual bulk identified by line audit rather than monotonicity (already automated):
- **2a. Paired machine simulation (`Model.lean:1388–1653`, `Model.v`):** Factor shared redex/tag-dispatch boilerplate between `m_step_core_sim` (forward `Sim`) and `m_step_core_inv` (backward `InvSim`) while keeping their distinct contracts explicit.
- **2b. Encoding & `LayerSat` inversion automation:** Automate repetitive `selT`/`and`/`or`/`is_fork`, operation-header decoding, and the eleven `LayerSat` / `OpEnv` inversion lemmas using lightweight Init-only Lean `macro_rules`/`simp` sets and idiomatic Rocq `Ltac`/`Ltac2`.
- **2c. Keep statements 1:1 parallel across Lean and Rocq** (`Realizability`, `Spec`, `BSpec`, audit coverage), allowing idiomatic proof automation inside `Model` and `Sound`.
- **Exit gate:** `./core/verify.sh --strict` and `./core/verify_ext.sh --strict` green; report exact before/after line counts (including helper definitions/macros) and enforce zero wall-clock compile-time regression for both Lean and Rocq. Proceed further only if net line savings, compile time, and readability all meet the bar.

### Phase 3 — Proof Search, Tactic Reifier & Setoid-Category Library in `disp`

**Scope:** Make meta-proofs and categorical proofs in `disp` concise, fast, and measurable.

- **3a. Setoid-enriched categorical & partial-PER library in `disp`:**
  - Address real gaps in `lib/presheaf.disp` (currently uses raw `Eq` for morphism equality; `PSh.exp`/`PSh.pi` omit naturality laws; `Day.tensor` retains presentation witnesses without coend quotient) and `lib/per.disp` (total functions on carrier).
  - Add a **setoid-hom category** (`SetoidCat` — homs with equivalence relations, composition respectfulness, pointwise morphism equality) and **partial-tracker PERs** (explicit domain restriction), reusing `lib/per.disp`'s `PER.Equiv` combinators.
- **3b. Targeted improvements to `lib/theories/auto.disp`:**
  - Build on what `auto.disp` already does (deterministic stepping until significant events, `and_then` detection, signature ordering, dependent-tail inversion, cycle detection, shared formation proofs) — **without** naively forcing `Pi_Check`, unary `StepHyp`, or `W_Unpack` to be blindly invertible (which breaks `IndOp`/`TreeRecOp`/`WRecOp`/`MemoEval` prefix selection and fuel sensitivity).
  - Concrete priorities:
    1. Separate symbolic-evaluation fuel, proof-depth limits, and genuine search-choice budgets.
    2. Cache failed applications and repeated refinements **only** within a fixed configuration (capability row, sharing mode, initial depth, remaining fuel/depth, and search path — `synth_goal`, `auto.disp:1082`); exclude path-dependent / cycle-pruned failures unless the cache key accounts for them.
    3. Add explicit lemma application and forward reasoning that emit replayable certificates.
    4. Share checked formation and inversion lemmas across related goals.
- **3c. Fix `lib/theories/tactics.disp` reification gaps:**
  - Generalize `reify_eff` (`tactics.disp:56–91`) beyond its hardcoded continuation shapes, with a regression matrix covering `StepHyp` (unary/binary/3-way), `SplitValid`, `W_Check` (multi-premise), `Univ_Check` (optional validity premise), `Pi_Check` formation, recursor continuations, and nontrivial `finish_k` continuations.
  - Add helpers that infer fresh symbol indices and default evaluation fuel, plus reusable lemma-application, inversion, and PER-chaining `peel` combinators.
- **3d. Accurate native benchmark gate:**
  - Measure cold native CPU/wall/RSS with `scripts/bench-kernel.py`.
  - Extend `boot/disp-boot/src/lib.rs`'s `recursor_profiles` pattern (`lib.rs:964`) to report search work, packed proof DAG size, and separate replay cost on checked-import fixtures (including `lib/presheaf/`, `lib/per.disp`, and a real meta-proof fixture).
- **Exit gate:** All suites green; measurable reduction in search work or proof DAG size on real meta-proofs and `lib/presheaf/` / `lib/per.disp` without replay regressions.

### Phase 4 — Store-Independent Replay & First In-`disp` Refinement Proof

**Scope:** Test the "verify kernel optimizations via refinement" idea on the cleanest, lowest-risk target first (`FlatStore` vs. `SixBucketStore`), keeping `core/flat.sh` as the independent fallback throughout.

- **4a. Remove physical-log sensitivity in `core/kernel.disp:295–309`:**
  - Currently `Ops.after_subst` compares `ctx.env.subst == env.subst` and `Ops.split_facts` compares `before.eqs != ctx.env.eqs`. Because `FlatStore` aliases all five logs while `SixBucketStore` separates them, memo-only or typing-only writes change physical control flow in `FlatStore` but not `SixBucketStore`.
  - A single entry-only dirty flag is insufficient. Preserve current bucketed behavior exactly with **two distinct logical change tests**:
    1. `after_subst`: whether a **substitution** entry was added.
    2. `split_facts`: whether an **equality or disequality** entry was added since the original `before` — evaluated relative to `before` throughout the recursive scan (since `Ops.decompose` can learn additional facts midway through the scan).
  - Add targeted regression tests covering unrelated writes, equality-only changes, disequality-only changes, substitutions, and equality learned midway through a scan, asserting preservation of existing bucketed verdicts.
  - Because kernel edits affect both locked roots, run `./core/verify.sh --strict`, `./core/verify_ext.sh --strict`, `./core/flat.sh`, and root-hash / bootstrap lockfile checks (`core/kernel.lock.json`, `core/power_kernels.lock.json`, `boot/disp-boot` pinned root tests) inside Phase 4a.
- **4b. Lift `store_observations` (`Proofs.lean:485–508`) to full replay equivalence:**
  - Extend `SameHistory` (`Store.lean:112`, which currently only has `empty` and `push`, keeping `pruned = false`) to cover pruning (`eff_engine`, `kernel.disp:706`).
  - Prove memo agreement using **each store's own** equality context, agreement of ordered fact scans (`valid_ancestors`, `split_facts`), and a theorem comparing **both actual exported checker trees** (`FlatStore` vs. `SixBucketStore`) on every raw certificate — including malformed certificates and identical step allowances — via a paired export or a common parameterized model proved equal to both exports.
- **4c. First checked `disp` refinement proof:**
  - Prove a nontrivial store/reader-refinement lemma *inside `disp`* strictly beyond the existing checked record/lookup equations in `core/store.test.disp:19` — e.g., recursive tagged lookup invariance (`env_lookup_tagged` / `env_has_pair`) under unrelated log entries — checked by `core/kernel.disp`, measuring certificate size and check time.
- **Exit gate:** Both `FlatStore` and `SixBucketStore` proved replay-equivalent on all raw certificates; `./core/verify.sh --strict`, `./core/verify_ext.sh --strict`, and `./core/flat.sh` green; checked `disp` refinement proof passes with measured check cost.

### Phase 5 (Gated / Conditional) — External Refinement Bridge & Potential Minimal Kernel Split

**Do NOT start Phase 5 until Phase 4 succeeds and its cost in `disp` is measured.** Until Phase 5's external bridge is proved, keep **one verified replay kernel + untrusted certificate compiler**.

- **5a. External Lean/Rocq meta-bridge (must be proved FIRST — non-circular chain):**
  **Prerequisite:** the exact locked reference checker $M$ already has an independent Lean 4 and Rocq 9 soundness + policy theorem.
  For actual exported trees $F$ (fast checker), $M$ (reference checker), and $D$ (constructive certificate translator, or identity for representation refinements), compose five explicit steps in Lean 4 and Rocq 9:
  1. **Independent soundness of $M$:** Lean/Rocq verify $M$'s `BSpec` and policy theorems directly.
  2. **Independent acceptance witness:** an `EvalsTo` acceptance witness under $M$ for the exact refinement claim and proof (through $M$'s validated dependency closure — never trusting the native loader to report success).
  3. **Formation & semantic decoding:** prove the exported relative-soundness type has an interpretation (`EffTy`, e.g. via `tySemEff_data` at `Model.lean:1942`) and decode that interpretation into an actual `EvalsTo` implication (explicitly covering all raw trees `c` or proving fast acceptance implies well-formedness).
  4. **Pinned implication for $F$, $M$, and $D$:** confirm the embedded $F$, $M$, and $D$ trees equal the locked implementations, yielding:
     $$F(c) \Downarrow \text{true} \implies \exists c'.\; D(c) \Downarrow c' \land M(c') \Downarrow \text{true} \land \text{SameClaim}(c, c')$$
     where `SameClaim` is a relation on translated dependency trees enforcing `(ty, val)`, packed claims (`PackedClaims`), dependency closures (`cert_walk`), and **row preservation at every reachable node** (note: `import_policy` at `Proofs.lean:425` proves propagation within one accepted certificate; cross-checker policy preservation is a separate obligation).
  5. **Transfer to $F$:** apply $M$'s soundness and policy theorems to the translated certificate $c'$.

  *Scope rule:* This bridge must be re-established for **each changed reference kernel $M$ or translator $D$** — an identity-translation store example alone cannot justify subsequent rule removal. Open extension contexts (`core/power_kernels.disp:191–207`) retain their existing verified implementation until separately covered.
- **5b. Same-tree rule audit (before removing *any* rule from $M$):**
  - **Keep in $M$:** `IndOp` (works on arbitrary function trees, not just `is_fix_val`), `WRecOp` (child-function calls are not structural subterms; see `Recursors.lean:145–173`), `SplitValid`, `StepHyp` binary `FRes` (`decode_branch_fn`), `MemoEval` (initially), and `IntensionalOp` (separately gated or explicitly excluded from the theorem).
  - **Only consider deriving after an explicit same-tree proof:** `TreeRecOp` (must reconstruct delayed evidence-taking `LPi` facts and parent refinement without violating `ROW_ELIM` capability policy) and `StepGoal` (must preserve stack, fuel, and first-tail-call invariants).
  - **Mandatory translation benchmark:** the existing Ackermann certificate (`core/kernel.test.disp:449`).
- **5c. Infrastructure & total-TCB accounting:**
  - Account for all coupled callers before splitting: `core/power_kernels.disp:191–207` (calls `eff_engine(H_FULL, ...)` in open extension contexts — not covered by a closed-cert theorem!), `core/export.py`, `lib/tools/core_trees.disp`, `core/lift.py`, `lib/frontend/loader.disp`, `lib/frontend/rows.disp`, and `boot/disp-boot/src/lib.rs:928–962`.
  - Measure total reachable trusted definitions (including 386-line `core/sym_machine.disp`) and handwritten proof lines — only adopt a split if total audited complexity genuinely drops.
- **Optional stratified `disp` showcase (deferred):** Only attempt after Phase 3–4, and only for an **explicitly level-bounded** (`< k`) core fragment (never unbounded `H_BASE` in `Type_1`, and never assuming `H_SUPER`'s `SuperSem` in `ExtSpec.lean:141–149` internalizes arbitrary `EffTy`).

---

## 5. Design decisions and results

### Settled by review

1. **Realizability model:** Start with formation-conditional unary realizability + realized assemblies in Phase 1; add PERs only for explicitly respectful programs/families (not as a blanket theorem for non-intensional rows).
2. **Wire format:** Keep `Eff` (`ProofOp`) and keep `MStuck` distinct from semantic `TyOp` requests. (A plain AST still needs arbitrary-tree validation and breaks `rows.disp`, `loader.disp`, and `auto.disp` for minimal gain.)
3. **Minimal rule retention:** Keep both recursion profiles, `WRecOp`, `SplitValid`, binary `FRes` `StepHyp`, and capability policies unless an explicit same-tree derivation + policy-preservation theorem exists.
4. **Refinement style:** Use identity translation + direct refinement for store/representation changes (Phase 4); use constructive translation `FastCert -> MinCert` if/when genuinely derived rules are attempted in Phase 5.
5. **Lean/Rocq parity:** Keep `Realizability`, `Spec`, `BSpec`, and strict audit coverage 1:1 parallel; allow idiomatic automation inside `Model` and `Sound`.
6. **Sequencing:** Run Phases 1, 2, and 3 independently of `OPTIMIZATION_PLAN.md`, prove store refinement in Phase 4, and gate Phase 5 on an externally verified refinement bridge.

### Implementation results

**Independent verification.** The two `Realizability` modules expose formation and membership separately, including closure under dependent constructors and a symbolic elimination check. In the empty context at 128 steps, the exported `Ops.triage_domain` grants elimination for `Tree` and denies it for `Any`. Both predicates accept every closed tree. The two `Equivalence` modules prove `store_replay` for every input and output of the exported checkers. `core/paired.py` generates proof terms from the independent flat export. Both provers check those terms against the exported trees. Strict verification also audits the independent `passed` helper. Rocq reports 99 closed declarations for the paired run and 92 for each standalone run. Run `./core/verify.sh --strict` for the paired audit, `./core/flat.sh` for the standalone flat audit and `./core/verify_ext.sh --strict` for the extensions.

**Proof engineering.** The automation prototype missed the 10% minimum line saving in both provers. Combined Model and Sound lines including helpers went from 4,297 to 4,287 in Lean and 3,816 to 3,823 in Rocq. Combined compile times on a shared machine went from 54.916 to 95.028 seconds and 12.618 to 17.746 seconds respectively. The original proofs remain in place.

**Search and replay.** The Rust `refinement_profiles` test measures cold search and cold replay with separate empty memo tables. To reproduce the comparison, keep the kernel, fixtures and profiler fixed and substitute only the pre-change `lib/theories/auto.disp` for the first run. The checked-import tests compare both the type and value of the bootstrap PER specialization to the library.

| Goal | Search interactions | Packed proof words | Replay interactions |
|---|---:|---:|---:|
| Presheaf identity | 2,087,626 → 2,098,329 | 2,092 → 2,087 | 915,733 → 914,361 |
| Discrete PER | 2,284,219 → 2,299,628 | 2,098 → 2,089 | 969,979 → 967,279 |
| Tagged lookup to a known hit | 2,635,174 → 2,643,734 | 2,085 → 2,079 | 1,111,925 → 1,111,505 |
| Tagged lookup on an arbitrary tail | 77,339,390 → 77,609,156 | 2,499 → 2,293 | 58,587,576 → 58,506,634 |

The arbitrary-tail certificate first establishes totality of `env_lookup_tagged` on trees. A second claim proves that prepending an unrelated memo entry preserves the lookup for every tail and key, including misses. Both claims are packed and checked under `ROW_FULL`. Cold replay took 0.41 seconds for the known hit and 27.19 seconds for the arbitrary tail. Search work increased on all four goals. The savings are in proof size and replay interactions. Wall times varied with load.

Choice limits apply along each search path, including erased applications, each successive formation application, universe guesses and induction prefixes. Failed signature attempts are reused within the same continuation and path. Shared closed formations remain available. General reuse of inversion proofs across goals is open. The Day construction retains presentations and compares them by balanced observations.

**Refinement boundary.** The pinned bucket checker is the reference. For the flat checker, `flat_transfer` uses the direct equivalence and the identity translator, preserving the complete dependency tree. `comparison_formed` interprets the pointwise comparison at level zero. Independently of `store_replay`, `certified_transfer` derives the same transfer *if* the reference checker accepts a proof of that comparison. The checked lookup lemma covers only the reader. An independent acceptance witness for the entire comparison remains open. The Ackermann tests exercise both stores under both rows. No rule has been removed, and open extension contexts remain outside this transfer theorem.
