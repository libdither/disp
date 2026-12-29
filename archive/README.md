# Archive

Retired code, historical research, and frozen benchmark dumps kept on disk for on-demand history lookups while hidden from default agent search via [`.ignore`](../.ignore). Earlier retired prototypes (`judge/`, `provenance-kernel/`, `type-system-goals/`, `playground-dial/`, `why-page/`, `one-offs/`) and superseded design proposals remain recoverable in git history.

## Directory

- [`experiments/`](experiments/) — Standalone [wire synthesis and rewrite search](experiments/wire/README.md) and [proof policy evolution](experiments/proof-policy/evolve.py). The [original study](experiments/wire/PLAN.md) records the results.
- [`live-kernel/`](live-kernel/) — The earlier two-op trusted-core kernel (`kernel/`, `std/`, `tests/`, `TYPE_THEORY.typ`, `KERNEL_DESIGN.md`, `NEGATIVE_TYPES.md`, `BUGS.md`). Superseded by [`core/kernel.disp`](../core/kernel.disp).
- [`evaluators/`](evaluators/) — Retired alternative evaluators (`rust-eager/`, `rust-ic-strands/`, `rust-ic-linear-strands/`, `tree-net/`, `rust-ic-net/`, `lambada/`). Superseded by the native compiler and browser WASM reducer in [`boot/disp-boot/`](../boot/disp-boot/) and `lib/`.
- [`research/`](research/) — Superseded research prototypes, reading notes, and design plans (cellular automata / interaction-net lattices, `RVSDG_VDC_PLAN.md`, `NATIVE_BOOTSTRAP_PLAN.typ`, `LIFETIME_OPTIMIZATION.md`, `barry-jay/`, `spacetime-wiring/`, `substrate-dynamics/`, `tree-readback/`, `constrained-program-search/`, `sequent.typ`, `effects-and-coeffects.typ`).
- [`bench/`](bench/) — Historical results and host harnesses. The [proposal rankings](bench/proposals/) can be [replayed on CPU](../bench/proposals/README.md#running-the-comparisons).
- [`docs/`](docs/) — Archived design documents and completed plans superseded by newer work (`EVALUATOR.md`, `OPTIMIZATION_PLAN.md`, `OUTLINE.md`, `test-migration.md`, `interaction-net-superposition-optimizer.typ`).
- [`reports/`](reports/) — Archived literature and research reports.
