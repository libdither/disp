# disp progress over time

Historical checkpoints of **disp** graded on the same five axes and clause weights as
[`_AXES.md`](_AXES.md) and [`_SCORES.md`](_SCORES.md). Each row is pinned to a real commit;
percentages are derived from the clause strings by `scripts/awesome-scores.py` and the site loader.
The final row must match `disp (today)` in `_SCORES.md`.

| Date | Commit | Milestone | G1 | G2 | G3 | G4 | G5 | Note |
|---|---|---|---|---|---|---|---|---|
| 2021-12-31 | `adc6dfae1da0` | Early Rust lambda & hashdb | 0 · 0 · 0 | 0 · 0 · 0 | 0 · 0 · 0 | 0 · 0 · 0 | 0 · 0 · 0 · 0 | Content-addressed lambda calculus interpreter in Rust (`hashdb`) with Church encodings; no reflection, checker, or search. |
| 2025-05-15 | `11b2e4a7a786` | Tree calculus arrives | 1 · 0 · 0 | 0 · 0 · 0 | 0 · 0 · 0 | 0 · 0 · 0 | 0 · 0 · 0 · 0 | First tree calculus evaluator (`tree_eval`) in Rust: programs become inspectable trees, with no in-language checker yet. |
| 2026-03-05 | `76dedb59f4b0` | TS rewrite & CoC-on-trees | 1 · 1 · ½(prototype) | 1 · 0 · 0 | 0 · 0 · 0 | 0 · 0 · 0 | 0 · 0 · 0 · 0 | Fresh TypeScript rewrite with the first tree-native Calculus of Constructions dependent type checker. |
| 2026-05-09 | `5c3248ed7efa` | Kernel V2, Eq & stats | 1 · 1 · 1 | 1 · ½(examples only) · ½(propositional) | ½(mid-size kernel) · 0 · 0 | 0 · 0 · ½(cost report) | 0 · 0 · 0 · 0 | Callable types-as-predicates / data-as-eliminator kernel (`lib/kernel/`), propositional `Eq` (`eq_J`), adversarial soundness tests, and `--stats` step counting. |
| 2026-08-25 | `f32e55effbf7` | Provenance kernel & in-kernel proofs | 1 · 1 · 1 | 1 · ½(small library) · ½(Eq bridge) | ½(mid-size kernel) · ½(in-kernel proofs) · 0 | 0 · 0 · ½(cost report) | 0 · 0 · 0 · 0 | Auto-verified modules, native `rust-eager` reducer, first `.opt.disp` overlay, lazy-hypothesis provenance kernel with Eq bridge, and commutativity of addition proved in-kernel. |
| 2026-11-01 | `a5e051f49b1b` | Claim kernel & CEGIS | 1 · 1 · 1 | 1 · ½(no library) · ½(a few instances) | ½(two checkers mid-move) · ½(certificates in tests only) · ½(one core + refuter) | 0 · 0 · ½(cost report) | ½(basic search) · ½(checker only) · ½(counterexamples kept) · 0 | Witness-vs-challenge claims (`lib/claim.disp`), rule lenses + `honest` refuter, and `cegis` search over a listed candidate pool keeping counterexamples. |
| 2026-11-26 | `127d044e155f` | Evaluator-map kernel & stdlib | 1 · 1 · 1 | 1 · 1 · ½(Eq fragment) | ½(mid-size kernel) · ½(opt guards) · ½(one core + refuter) | 0 · 0 · ½(cost report) | ½(basic search) · ½(checker only) · ½(counterexamples kept) · 0 | Promoted evaluator-map kernel (`lib/kernel/`) with structural totality, checked stdlib (`prelude`, `list`, `nat`, `verdict`), and verified `.opt.disp` guard rewrites. |
| 2026-12-03 | `d9ede0c4a5e8` | Cubical Path, Wasm JIT & Flywheel | 1 · 1 · 1 | 1 · 1 · 1 | ½(mid-size kernel) · ½(partial fast-path certs) · ½(one core + refuter) | ½(Wasm fragment) · ½(Wasm fragment) · 1 | ½(Wasm fragment) · 1 · ½(counterexamples & learned rules) · ½(kernel & meta-opt) | Observational + Cartesian cubical `Path` (`Glue`, `Kan`, `S1`), guarded recursion, Wasm-0/1 formal semantics (`lib/wasm/`) + Cranelift JIT returning calibrated `(ops, misses)`, and optimization flywheel with `meta_score`. |
