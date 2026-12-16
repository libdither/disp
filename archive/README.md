# Archive

Retired code and historical research docs kept on disk for reference or where live tests/website examples still load them. Earlier retired prototypes (`judge/`, `provenance-kernel/`, `type-system-goals/`, `playground-dial/`, `why-page/`, `one-offs/`) and superseded design proposals were removed from the working tree and remain recoverable in git history.

## Directory

- [`live-kernel/`](live-kernel/) — The earlier two-op trusted-core kernel (`kernel/`, `std/`, `tests/`, `TYPE_THEORY.typ`, `KERNEL_DESIGN.md`, `NEGATIVE_TYPES.md`, `BUGS.md`). Superseded by [`core/kernel.disp`](../core/kernel.disp), but kept loadable because website playground examples and legacy tests still exercise its protocol.
- [`evaluators/`](evaluators/) — Archived alternative evaluators (`rust-ic-strands/`, `rust-ic-linear-strands/`, `tree-net/`, `rust-ic-net/`, `lambada/`). Superseded by the native compiler (`boot/disp-boot/` and `lib/`); kept on demand for differential conformance and interaction-net research.
- [`docs/`](docs/) — Archived design documents superseded by newer work, including [`interaction-net-superposition-optimizer.typ`](docs/interaction-net-superposition-optimizer.typ) (formerly `research/OPTIMIZER.typ`).
- [`reports/`](reports/) — Archived literature/reference reports (`Proof length minimization reward hacking.md`, `World models diffusion and library learning.md`) whose code pointers targeted retired host/evaluator paths.
