# Spacetime Wiring Studio

An honest, programmable 2D cell-lattice simulator and Disp evaluator backend (`--evaluator=spacetime`) built around ONE underlying local reversible grid where every chip architecture (`Fabric`, `ASIC`, `FPGA`, `GPU`, `CPU`) is either a formal restriction or a sequential time-multiplexed compiler, and every cost is summed strictly from bottom-level cell events.

## Architecture

- [`lang.ts`](lang.ts) — Programmable wiring calculus lexer/parser, distinct-port & wire-liveness linearity checker, syntactic inverse `inv { ... }`, `loop N { ... }`, `seal Name { ... }`, `read(idx -> out)` reflection, explicit `forget(w)`, and 6 editable presets.
- [`lattice.ts`](lattice.ts) — The real 2D cell-lattice machine (`LatticeMachine`): 1-cell/tick signal transport over a hard-capacity 3-layer Manhattan router, local partial-bijection rules, 3 external firing regimes (`clocked`, `async`, `thermal` Brownian push + noise), live fault injection (`toggleFault`, `zapLiveWire`), true wave-by-wave physical time-reversal (`†`), and a real single-ALU stored-program CPU micro-cycle engine (`Row-0 ROM → IBus → 1 ALU → DBus → RegFile`).
- [`targets.ts`](targets.ts) — Formal restrictions & refuters (`Fabric ⊃ ASIC`, `Fabric ⊃ FPGA ⊃ GPU`, `FPGA/GPU → CPU`), automatic `FPGA → GPU` SIMT wave-predication compiler with physical warp barriers, `FPGA/GPU → CPU` single-ALU compiler, and the live Cross-Level Exchange-Rate Matrix.
- [`fast.ts`](fast.ts) — Fast parallel wavefront executor cross-checked bit-for-bit and counter-for-counter against the stepped 2D lattice.
- [`tree-bridge.ts`](tree-bridge.ts) — Self-contained, memo-free, spatially-priced Disp Tree Calculus reducer (`SpacetimeTreeMachine`, backing `--evaluator=spacetime` in `src/eval/spacetime.ts`) plus 6 Disp tree-calculus programs lowered onto the programmable 2D lattice.
- [`ui.ts`](ui.ts) & [`index.html`](index.html) — Live programmable IDE, 2D interactive lattice canvas (click empty cells to drop faults `×`, click `seal` frames to collapse/expand), Cross-Target Matrix, Thermal Push/Noise Sweep, and live 8-Check scorecard.

## Commands

```bash
# Re-bundle app.js from ui.ts
./node_modules/.bin/tsx research/spacetime-wiring/bundle.mts

# Run the full 8-check verification suite (memory-capped)
systemd-run --user --scope -p MemoryMax=2G -p MemorySwapMax=512M timeout 60 \
  ./node_modules/.bin/tsx research/spacetime-wiring/check.mts

# Run the Disp --evaluator=spacetime differential test suite
systemd-run --user --scope -p MemoryMax=2G -p MemorySwapMax=512M timeout 60 \
  ./node_modules/.bin/vitest run test/eval-spacetime.test.ts
```
