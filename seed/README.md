# Verified Seed (`T_0`)

A standalone, closed minimal typechecker ([seed.disp](./seed.disp)) whose exact compiled tree-calculus representation is exported directly into Lean 4 and Rocq 9 for machine-checked soundness verification.

## Architecture

Instead of trusting a hand-transcribed model of the kernel, the trust boundary is a single pinned tree (`T_0 = seed_check_module`):

1. **[seed.disp](./seed.disp)** — Standalone Disp implementation (zero `use` imports):
   - Closed type descriptors only (tags `0..9`: `Any`, `Empty`, `Unit`, `Bool`, `Nat`, `Tree`, `Eq`, `Sigma`, `Pi`, `Type`). User trees are never executed as kernel closures.
   - First-order state: the local environment is a plain list of layers (`Env = List(Layer)`), module certificates (`certs = pair(totals, cuts)`) stay separate from local `Env` so local lookups never scan accumulated module exports, and the work left to do is a plain list of frames, never a closure. One engine step handles one request, so fuel counts engine steps.
   - Structural subterm termination guard (`LRec`), direct concrete application stepping inside `seed_engine` (compiling to a single zero-stack Wasm loop), and runtime identity cut combinator (`seed_as`).
2. **[export.ts](./export.ts)** — Compiles `seed.disp` with Disp's compiler and writes compact DAG-shared `Tree` definitions to:
   - [Lean/SeedTree.lean](./Lean/SeedTree.lean)
   - [Rocq/SeedTree.v](./Rocq/SeedTree.v)
   - [seed.lock.json](./seed.lock.json) (SHA-256 of the root tree and of every exported definition)

   It also runs **[lift.ts](./lift.ts)**, which writes [Lean/SeedLift.lean](./Lean/SeedLift.lean) / [Rocq/SeedLift.v](./Rocq/SeedLift.v): every def of `seed.disp` as a plain host function (`foo_m`), with a derivation, checked by the prover, that the exported tree computes that function. The provers never trust the generator: a wrong model or derivation fails to compile.
3. **Spec and proofs** (both Lean 4.30 and Rocq 9.1, zero external libraries, zero `sorry` / `Admitted`, zero added axioms):
   - [Lean/Tree.lean](./Lean/Tree.lean) / [Rocq/Tree.v](./Rocq/Tree.v) — Concrete tree-calculus abstract machine, determinism, stack composition (`reaches_append_iff`), and big-step combinator rules.
   - [Lean/Spec.lean](./Lean/Spec.lean) / [Rocq/Spec.v](./Rocq/Spec.v) — **Theorem statements only** (`SeedSpec` / `SEED_SPEC`) over the imported `SeedTree.t_seed_check` and `SeedTree.t_seed_T0`.
   - [Lean/Lift.lean](./Lean/Lift.lean) / [Rocq/Lift.v](./Rocq/Lift.v) — The few hand-written rules the generated derivations use.
   - [Lean/Sem.lean](./Lean/Sem.lean) / [Rocq/Sem.v](./Rocq/Sem.v) — A level-indexed reading of type codes, defined for every tree, that brackets the spec's `TySem` from both sides (`bridge`).
   - [Lean/Model.lean](./Lean/Model.lean) / [Rocq/Model.v](./Rocq/Model.v) — What the checker's helpers mean: symbolic values under a grounding of their symbols, environments that hold under it, the equality and sub-term tests.
   - [Lean/Sound.lean](./Lean/Sound.lean) / [Rocq/Sound.v](./Rocq/Sound.v) — The engine is sound, by induction on fuel: a successful run request means the concrete machine halts, a successful check request means the value is in the type.
   - [Lean/Proofs.lean](./Lean/Proofs.lean) / [Rocq/Proofs.v](./Rocq/Proofs.v) — The spec's theorems: `seed_as_identity`, `seed_check_sound`, `seed_check_module_sound`, and the corollaries `seed_no_empty`, `seed_no_unit_to_empty`, `seed_no_false_eq`.

## Commands

```bash
# Re-export SeedTree, SeedLift (Lean and Rocq) and seed.lock.json after editing seed.disp
npx tsx seed/export.ts

# Run all 4 checks (export freshness, seed.test.disp, Lean 4, Rocq 9)
./seed/verify.sh

# Also fail unless every theorem is axiom-free (what CI runs)
./seed/verify.sh --strict
```

CI runs automatically via [.github/workflows/seed.yml](../.github/workflows/seed.yml) whenever files under `seed/` change.
