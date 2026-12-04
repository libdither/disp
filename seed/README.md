# Verified Seed (`T_0`)

A standalone, closed minimal typechecker ([seed.disp](./seed.disp)) whose exact compiled tree-calculus representation is exported directly into Lean 4 and Rocq 9 for machine-checked soundness verification.

## Architecture

Instead of trusting a hand-transcribed model of the kernel, the trust boundary is a single pinned tree (`T_0 = seed_check_module`):

1. **[seed.disp](./seed.disp)** — Standalone Disp implementation (zero `use` imports):
   - Closed type descriptors only (tags `0..8`: `Any`, `Empty`, `Unit`, `Bool`, `Nat`, `Tree`, `Eq`, `Sigma`, `Pi`). User trees are never executed as kernel closures.
   - First-order declarative environment (`Env = List(Layer)`), no higher-order evaluator closures, no ambient shortcuts.
   - Structural subterm termination guard (`LRec`) and runtime identity cut combinator (`seed_as`).
2. **[export.ts](./export.ts)** — Compiles `seed.disp` with Disp's compiler and writes compact DAG-shared `Tree` definitions to:
   - [Lean/SeedTree.lean](./Lean/SeedTree.lean)
   - [Rocq/SeedTree.v](./Rocq/SeedTree.v)
   - [seed.lock.json](./seed.lock.json) (SHA-256 of the root tree and all 92 exported definitions)
3. **Clean Spec / Proof Separation** (both Lean 4.30 and Rocq 9.1, zero external libraries):
   - [Lean/Tree.lean](./Lean/Tree.lean) / [Rocq/Tree.v](./Rocq/Tree.v) — Concrete tree-calculus abstract machine, determinism, stack composition (`reaches_append_iff`), and big-step combinator rules (100% proved).
   - [Lean/Spec.lean](./Lean/Spec.lean) / [Rocq/Spec.v](./Rocq/Spec.v) — **Theorem statements only** (`SeedSpec` / `SEED_SPEC`) over the imported `SeedTree.t_seed_check` and `SeedTree.t_seed_T0`. Zero tactics, zero `sorry` / `Admitted`.
   - [Lean/Proofs.lean](./Lean/Proofs.lean) / [Rocq/Proofs.v](./Rocq/Proofs.v) — All supporting structures, reverse-HOAS `Realizes` combinators and `lift_tree` tactic, live proved lifts of foundational `SeedTree` definitions (including `seed_as_identity` proved with zero axioms), consistency corollaries (`seed_no_empty`, `seed_no_unit_to_empty`, `seed_no_false_eq`), and the remaining open targets (`seed_check_sound`, `seed_check_module_sound`).

## Commands

```bash
# Re-export SeedTree.lean, SeedTree.v, and seed.lock.json after editing seed.disp
npx tsx seed/export.ts

# Run all 4 checks (export freshness, seed.test.disp, Lean 4, Rocq 9)
./seed/verify.sh

# Intermediate kernel `T_0.5` (t05/): its tests, its T_0-checked laws (t05/laws/), and the
# certificate (t05/soundness.disp) that grounds its module checker in T_0 (minutes, ~7G peak)
./seed/verify.sh --t05

# Enforce zero `sorryAx` and zero open Rocq axioms (once proofs are complete)
./seed/verify.sh --strict
```

CI runs automatically via [.github/workflows/seed.yml](../.github/workflows/seed.yml) whenever files under `seed/` change.
