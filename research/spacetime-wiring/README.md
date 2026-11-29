# Spacetime Wiring Calculus — Multi-Scale Simulator & Evaluator

An executable simulator and disp evaluator backend for the **Spacetime Wiring Calculus**: a traced monoidal wiring calculus with linear/classical/static wire kinds (`lin`, `cls`, `sta`), explicit spatial routing and entropy vents (`init` / `drop`), staged reconfiguration sockets (`run : ⌈A → B⌉ ⊗ A → ⌈A → B⌉ ⊗ B`), recursive coarse-graining (`seal`), formal chip type-restrictions, and true physical time-reversal (`†`) on `drop`-free regions.

## Files

- `calculus.ts` — Core AST (`prim`, `route`, `seq`, `par`, `loop`, `init`, `drop`, `quote`, `run`, `seal`), linear/staging typechecker, exact syntactic inverse (`dagger`), staging specialization (`specializeStatic`), structural `codeDiff`, and binary-tree codec (`boxToTree`).
- `physics.ts` — Calibrated physical cost/error semiring: supply-voltage switching (`C·V²`), wire transport (`0.5 fF/hop · V²`), Pelgrom threshold mismatch fault probability, Landauer `kT ln 2` heat on `drop`, adiabatic energy recovery, binomial majority/QEC error suppression (`thickErrorRate`), and interval calibration checks (`checkCalibration`).
- `chips.ts` — Formal architecture type-restriction checker covering 7 chip targets (`fabric`, `asic`, `fpga`, `cpu`, `gpu`, `reversible`, `qec`).
- `spatial.ts` — Compiles any `Box` (sealed or expanded) to a 2D spatial cell grid, runs Dijkstra/BFS fault-aware wire routing with congestion avoidance, and simulates tick-by-tick pulse transport, local reconfiguration waves, and physical `†` backward waves.
- `engine.ts` — Recursive behavioral + cost evaluator (`evalBox`), live differential seal verification, arbitrary-depth zoom stack (`SpacetimeSimulator`), and autonomous config-rail optimizer (`AutoOptimizer`) that amortizes reconfiguration diff energy against projected savings and detects static-freeze windows.
- `tree-bridge.ts` — Memo-free, non-canonical spatial Tree Calculus machine (`SpacetimeTreeMachine`) charging explicit `DUP` copies, `DROP` heat, and H-tree wire hops. Powers disp's `--evaluator=spacetime` backend (`src/eval/spacetime.ts`).
- `library.ts` — Curated showcase programs: 4-bit nested sealed adder (`add4`), drop-free reversible Fredkin/adder bijection (`rev_add_swap`), looped self-reconfiguring ALU (`reconfig_alu`), linear-qubit quantum QEC patch (`qec_bell_patch`), and 4-lane SIMT GPU warp (`gpu_warp4`).
- `ui.ts`, `index.html`, `bundle.mts`, `app.js` — Interactive browser player (Spatial Grid, L0 Noisy Gate, and Disp Tree Calculus modes).
- `check.mts` — Headless verification suite (45 checks covering type/linearity laws, `†` round-trip bijections, exhaustive 256-pair 4-bit adder verification, chip restrictions, fault routing invariants, autonomous optimizer, L0 noise suppression, and disp tree examples).

## Running & Checking

```bash
# Bundle the browser player
tsx research/spacetime-wiring/bundle.mts

# Run the 45-check calculus & simulator verification suite
tsx research/spacetime-wiring/check.mts

# Run Vitest differential conformance & no-memo tests for --evaluator=spacetime
vitest run test/eval-spacetime.test.ts

# Run any disp file on the spacetime evaluator with physical stats
tsx src/run.ts --evaluator=spacetime --stats <file.disp>
```

Open `research/spacetime-wiring/index.html` via the repo file server (`scripts/dev-server.sh`) or through the website's `/evaluators/` page once merged.
