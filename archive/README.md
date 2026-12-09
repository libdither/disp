# Archive

Retired code kept on disk only where live tests or the website still load it. Earlier retired prototypes (`judge/`, `provenance-kernel/`, `type-system-goals/`, `playground-dial/`, `why-page/`, `one-offs/`) and superseded design proposals were removed from the working tree and remain recoverable in git history.

## Directory

- [`live-kernel/`](live-kernel/) — The earlier two-op trusted-core kernel (`kernel/`, `std/`, `tests/`, `TYPE_THEORY.typ`, `KERNEL_DESIGN.md`, `NEGATIVE_TYPES.md`, `BUGS.md`). Superseded by [`lib/kernel/`](../lib/kernel/), but kept loadable because host driver tests (`test/guards.test.ts`, `test/modules.test.ts`), website playground examples, and CI still exercise its protocol.
- [`evaluators/`](evaluators/) — Archived alternative evaluators (`rust-ic-strands/`, `rust-ic-linear-strands/`, `tree-net/`, `rust-ic-net/`, `lambada/`). Superseded by [`evaluators/wasm-eval/`](../evaluators/wasm-eval/) and [`evaluators/rust-eager/`](../evaluators/rust-eager/); kept loadable on demand for differential conformance and interaction-net research.
