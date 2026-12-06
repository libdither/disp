# The substrate program: one bottom grid, one bridge calculus, and calibrated coarse-graining

Research argument and four-stage plan, 2026-12-06. Nothing new is built here. This pulls together what
the repo's existing hardware and reversibility experiments actually showed, names the missing bridge
between `GOALS.md` (program synthesis and optimization from specs) and `SUBSTRATE_GOALS.md` (one
reversible grid that every chip is a restriction of, with one small reflective calculus and one bottom
bill), and lays out the four stages needed to close the loop.

Terms used throughout:
- **the strand lattice** (`evaluators/rust-ic-strands`): disp's tree-calculus interaction net run as a
  cellular automaton where wires are paths of strands and agents walk.
- **block rule**: a reversible 2D cellular automaton that splits the grid into 2×2 blocks, applies one
  one-to-one table to every block, shifts the split by one cell, and repeats (Margolus's scheme;
  `research/SUBSTRATE_DYNAMICS.md`).
- **the chain property**: with one moving signal particle and fixed switch cells under a self-inverse
  block rule, every state reachable under random firing order or skip noise is a state of the clean
  run (`research/SUBSTRATE_DYNAMICS.md` §4).
- **restriction**: a decidable type/refuter over grid layouts and physical settings saying which runs
  are allowed on a tighter chip (`SUBSTRATE_GOALS.md` Checks 3–4).
- **coarse-grained law**: a fast formula predicting bottom-grid ticks, cells, heat and error from a
  physics-free run's counters without stepping cells (`SUBSTRATE_GOALS.md` Check 8;
  `research/COARSE_GRAINED_LATTICE.md`).

---

## 1. Where things stand: four islands

The repo already has four separate substrate prototypes. Each one solved one axis honestly and faked or
skipped the other three:

| island | real 1-rule grid? | real heat & error physics? | Turing-complete & reflective? | chips as restrictions? | predictive fast cost law? |
|---|---|---|---|---|---|
| `research/substrate-dynamics/` (`SUBSTRATE_DYNAMICS.md`) | yes (2×2 block rule + switch cell) | yes (noise, push, smooth/jumping clock, local counters) | no (2 switches, 1 gate) | no | partial (single-particle formulas) |
| `research/signal-fabric/` (`SIGNAL_FABRIC.md`) | no (analytical + Monte Carlo circuit model) | yes (calibrated CMOS, Pelgrom mismatch, adiabatic ramps) | no (fixed netlists) | partial (fixed vs. self-repairing fabric) | yes (for fixed netlists) |
| strand lattice + `COARSE_GRAINED_LATTICE.md` | yes (cellular automaton) | partial (thermal drive & barrier height; clock not reversible) | yes (full disp tree calculus) | no (cannot express fixed chips as restrictions) | yes (`Clocks ≈ 23·D + 0.7·W`, within ×1.10) |
| `research/spacetime-wiring/` | no (event-driven netlist + separate JS loop for CPU) | no (invented heat/area constants; skipped steps pause instead of reversing) | no (finite acyclic circuits; disp bridge uses 6 hand-written toys) | partial (compilers & refuters, but not over one bottom rule) | no (divides post-hoc stepped totals) |

Two lessons from those four islands force the shape of everything that follows:

1. **Why the bottom layer must be a spatial block grid, not a graph rewrite system.**
   `research/COMBINATOR_SEARCH_PLAN.md` (§5, §7) proved a footprint lower bound for interaction nets:
   because a graph rewrite has no built-in record of *where* a step fired, any reversible net must leave
   at least one mark per step. A spatial grid with an alternating block partition avoids those marks
   because the schedule itself supplies the "where" ([Margolus 1998](https://arxiv.org/pdf/comp-gas/9811002#page=3)).
2. **Why `spacetime-wiring/` is a sketchpad, not the substrate.**
   The studio in `research/spacetime-wiring/` illustrates cross-target trade-offs (ASIC, FPGA,
   predicated GPU, 1-ALU CPU, `†` reversal, fault detours), and its `--evaluator=spacetime` backend
   (`src/eval/spacetime.ts`) is a clean memo-free tree reducer. As a substrate model it fails
   `SUBSTRATE_GOALS.md` Checks 1, 2, 5, 6, 7 and 8: wires are global Dijkstra routes, the 1-ALU CPU
   runs a separate JS state machine, FPGA/GPU area carries a hardcoded `2×` surcharge, gates wait
   infinitely in JS latches instead of synchronizing physically, and the wire language cannot express
   recursion or reflection.

---

## 2. What the goal of this research program should be

Putting `GOALS.md` and `SUBSTRATE_GOALS.md` together gives **one closed, multi-scale loop**:

> **Build a single verifiable tower from a real local reversible grid up to a small reflective calculus
> and down into calibrated coarse-grained cost laws — so an optimizer can search over *both* program
> rewrites and hardware restrictions (ASIC, FPGA, GPU, CPU, self-configuring fabric) in microseconds,
> and verify winning candidates directly on the bottom physics.**

The repo already proved the top half of this pattern for one fixed sequential CPU target: the Wasm-0/1
optimization flywheel (`evaluators/wasm-eval/FLYWHEEL_DESIGN.md`, `lib/wasm/eval.disp`,
`lib/wasm/morphism.disp`, `evaluators/wasm-eval/flywheel/cost-model.ts`, `lib/search/egraph.disp`)
defines a deterministic machine inside disp, proves compiled routines equal to disp programs in the
kernel, calibrates a cheap coarse proxy (`ops` and cache `misses`) against real Cranelift nanoseconds
with drift checks, and feeds that into a self-hosted optimizer. The substrate program is the direct
generalization of that same pattern downward: replace the single fixed Wasm-0/1 CPU with **one
reversible 2D physical grid** whose restrictions cover ASIC, FPGA, GPU, 1-pulse CPU and
self-configuring fabric, and replace `(ops, misses)` with bottom-cell `(ticks, cells, heat, error)`.

This reframes three things that are easy to tangle together.

### Restrictions and compilers are duals, and the program needs both

`SUBSTRATE_GOALS.md` Check 3 says *"Every other chip is this chip restricted ... 'can be simulated
somehow' does not count."* At the same time, optimizing across real hardware requires running the same
program on an FPGA, a GPU and a CPU and comparing their bills. Those are two opposite directions of the
same hierarchy:

- **Restriction (downward — a type / refuter).** Fixes which grid patterns may appear, what ranges the
  external dials (clock, push, noise) may take, and which blocks of cells and ticks are read as one
  (the intrinsic cellular-automaton simulation order of
  [Arrighi, Nesme & Theyssier 2010](https://arxiv.org/pdf/1001.5471#page=2)). A restriction answers:
  *does this program already fit a cheaper, tighter chip, and what physical guarantee does that buy?*
- **Cross-level compiler (across/upward — a meaning-preserving lowering).** Takes a program that *breaks*
  a restriction — heterogeneous parallel ops aimed at a lockstep GPU, or parallel/recursive code aimed
  at a 1-ALU CPU — and translates it into a pattern that *meets* the tighter restriction (predicated
  warp waves, or passive code cells read by a sequential fetch-execute core). Because both source and
  target run on the **same bottom grid rule**, the space/time/heat/error exchange rate is measured from
  cell events, never invented.

### The Chain-Property Bridge: why CPU vs. FPGA vs. GPU is real physics

Combining `research/SUBSTRATE_DYNAMICS.md` with the chip hierarchy gives a concrete instance of Check 4
(*"a restriction is kept for what it buys"*):

- **A 1-ALU sequential CPU is a 1-particle restriction.** On a reversible block grid with switch cells
  (which are universal by [Morita 2011](https://www.kurims.kyoto-u.ac.jp/~kyodo/kokyuroku/contents/pdf/1744-11.pdf#page=7)),
  a stored-program CPU can be laid out so **only one signal particle moves at a time**, looping through
  passive code cells, one reusable switch-ALU, and register switch cells. Because only one particle
  moves, it automatically satisfies the **chain property** (`research/SUBSTRATE_DYNAMICS.md` §4):
  0 off-path states under arbitrary firing order or skip noise (measured over 1.9 million noisy ticks on
  the 2-switch torus). That buys total timing-noise immunity, tiny fixed area (one ALU regardless of
  program size), and minimum drive heat — paid for in sequential latency.
- **Parallel chips (FPGA, GPU, parallel fabric) trade that guarantee for speed.** Putting many moving
  signals on the grid at once runs operations in parallel, *specifically by leaving the 1-particle
  restriction*. Two moving signals can now miss each other (at 1% skip noise, the two-ball gate fails
  in 23% of runs; `SUBSTRATE_DYNAMICS.md` §4). So parallel hardware *must* pay synchronization energy:
  a shared clock carrying the energy (adiabatic/CMOS), broadcast lockstep barriers (GPU), or local step
  counters.
- **Fixed silicon (ASIC) vs. reconfigurable fabric (FPGA) trades writeability for area and power.**
  Forbidding runtime code-cell writes removes configuration overhead (measured on real 90 nm silicon as
  [14× dynamic power, 3.4–4.6× delay and 35× area](https://www.eecg.toronto.edu/~jayar/pubs/kuon/kuontcad06.pdf#page=12)
  for FPGAs over standard cells; `SIGNAL_FABRIC.md`), while a self-testing cell fabric can recover most
  of that energy gap by running near threshold and routing around dead cells.

On one bottom rule, the classic computer-architecture trade-offs stop being simulator knobs and become
consequences of which restriction a layout obeys.

---

## 3. The three genuinely hard open problems

Getting from the four islands to the closed loop runs straight through three real design bottlenecks.
None of them is mere engineering cleanup.

### Problem 1 — Multi-signal synchronization on a local reversible grid without stepping empty space

We already know the two extreme points on the 2×2 block grid (`SUBSTRATE_DYNAMICS.md` §3–4):
- **1 moving particle + switches:** immune to random firing and noise, zero clock overhead, but strictly
  sequential (zero parallelism).
- **Many ballistic particles:** parallel, but timing differences grow exponentially
  ([Frank 2017](https://www.sandia.gov/app/uploads/sites/210/2022/06/ICRC17-Frank-ABRC-preprint-6.0.pdf#page=1)),
  requiring either a global clock that burns energy proportional to speed (or ~2.2 kT/cell for a
  jumping clock) or Winfree–Qian local step counters
  ([Winfree & Qian 2023](https://arxiv.org/pdf/2301.01929#page=13)) that preserve exact history under
  random firing at the price of stepping every empty cell (~448 block firings for ~30 active particle
  firings, requiring ~3 kT/firing to finish).

**What needs to be solved:** find the cleanest local reversible rule that lets two parallel signals
meet and interact *without* stepping empty space and *without* hiding a magically damped infinite wait
latch in host code (since holding a damped level burns energy;
[Bennett 1982](https://fab.cba.mit.edu/classes/862.16/notes/computation/Bennett-1982.pdf#page=1)).
Three concrete candidates to test directly in a small reversible block CA:
1. **Globally asynchronous, locally synchronous (GALS) tiles:** small locally-clocked reversible gate
   patches (where timing is held over a few cells) connected across tile boundaries by 1-pulse
   handshake wires (inheriting the chain property on long wires).
2. **Wait-state / rotary reversible elements:** local memory states that record which of two inputs
   arrived first and fire the gate when the second arrives (following
   [Morita's rotary element](https://www.cs.auckland.ac.nz/~cristian/UMCreadings/revcomputCA.pdf#page=11)
   and [Frank's asynchronous ballistic elements](https://www.sandia.gov/app/uploads/sites/210/2022/06/ICRC17-Frank-ABRC-preprint-6.0.pdf#page=5)),
   keeping the state table strictly one-to-one.
3. **Localized step counters:** restricting Winfree–Qian time-marks to occupied wire tracks rather than
   the full 2D plane, and checking whether the reversible table stays finite and bounded.

### Problem 2 — The missing bridge calculus (small, Turing-complete, reflective, reversible-by-default)

Today there is a wide gap between the repo's two ends:
- **Disp's tree calculus** is tiny (3 rules), Turing-complete and reflective (programs are trees), but
  irreversible by default (`K` and triage silently drop subtrees) and non-spatial (hides copy, drop and
  wire distance).
- **Reversible circuit calculi** (Toffoli/Fredkin + `blank`/`assert0`, complete for finite partial
  bijections by [Cockett & Comfort 2018](https://arxiv.org/pdf/1804.10360#page=1), and implemented as
  `spacetime-wiring/lang.ts`) are spatial and reversible, but finite-only and non-reflective.
- Meanwhile, the repo's **two-way calculus** (`website/src/lib/evaluators/twoway/core.ts`) is
  Turing-complete and reversible, but spends 60–66% of its moves on program-counter and frame
  bookkeeping (`COMBINATOR_SEARCH_PLAN.md` §1).

**What needs to be designed:** a small (~6–8 rule) reversible-by-default reflective calculus — in the
spirit of [James & Sabry 2012](https://web.archive.org/web/20161007070937id_/http://www.cs.indiana.edu/~sabry/papers/information-effects.pdf#page=1)'s
reversible core with explicit information effects — that satisfies Checks 5, 6 and 7 simultaneously:
- **Explicit blank / uncompute / forget:** every ordinary rule is a local partial bijection; `blank`
  allocates known-zero structure, `assert0` reclaims known-zero structure, and `forget` is the *only*
  irreversible rule (counting exact bits leaving the grid at the
  [0.6931 kT Landauer floor](https://sites.pitt.edu/~jdnorton/lectures/Rotman_Summer_School_2013/thermo_computing_docs/Landauer_1961.pdf#page=5)).
- **Non-consuming read of code at rest (Check 6):** a program sits as passive data that `read` copies
  onto blank cells without consuming it, and without ever observing a half-finished step. That allows
  the program's inverse (`†`), restriction refuters, and chip models to be written *inside* the
  calculus.
- **Order-independent concurrency (Check 7):** causal-consistent reversibility
  ([Lanese et al. 2023](https://arxiv.org/pdf/2307.13360#page=2)): disjoint ready steps commute and can
  be undone in any order that undoes consequences first.
- **Clean sub-language correspondence with disp's type worlds:** disp's kernel already has composable
  world overlays (`lib/worlds/finite.disp`, `lib/worlds/linear.disp`, `lib/worlds/total.disp`). A
  program in the finite + linear + static-layout fragment should compile *directly* to fixed ASIC /
  FPGA / GPU patterns with zero dynamic allocation; a general recursive disp tree program compiles into
  the bridge calculus by turning every `S` into explicit `blank` + copy and every `K`/triage drop into
  explicit `forget`, and can then either run on reconfiguring fabric or lower to passive code cells on
  a 1-pulse sequential CPU.

### Problem 3 — Calibrated bottom-up coarse-graining (predictive fast laws, not post-hoc ratios)

Stepping a real 2D reversible block grid for a 32-bit multiply takes millions of cell updates — far too
slow to sit inside an optimizer's search loop (`GOALS.md`). On the other hand, hand-made cost formulas
drift into fiction the moment a layout changes.

**What needs to be solved (Check 8):** a two-tier calibrated evaluator, modeled directly on
`research/COARSE_GRAINED_LATTICE.md` (which predicted unseen strand-lattice programs to within ×1.10
using two constants, `23·D + 0.7·W`):
- **Level 0 (Ground Truth):** the real local reversible block grid with real noise/push/clock dials,
  run on small benchmarks and winning candidates.
- **Level 1 (Fast Wavefront + Fitted Predictor):** executes the bridge calculus at full speed on today's
  parallel hardware with physics skipped, records structural counters (`steps`, parallel depth `D`,
  work `W`, peak live cells, `blanks`, `bitsForgotten`, wire-length proxy, divergence factor), and maps
  those counters + a chosen chip restriction `(target, push, clock, noise)` to predicted
  `(ticks, cells, heat, error)`.
- **Continuous verification:** every predictor is checked against Level-0 runs on held-out programs;
  any restriction with no stable exchange rate against Level 0 is treated as a bug in the restriction
  or the bottom rule (`SUBSTRATE_GOALS.md` Check 3).

---

## 4. Four-stage roadmap

Each stage ends with a concrete, falsifiable milestone and a clear pivot check before moving on.

### Stage 1 — One real bottom CA holding all four chip patterns

Start directly from `research/substrate-dynamics/`'s reversible 2×2 block automaton (not from
`spacetime-wiring/lattice.ts`), plus the minimal local extension chosen for Problem 1.

- **Build:** ONE local `stepBlock()` kernel (zero per-chip branches in the engine) with the external
  dials from `SUBSTRATE_DYNAMICS.md` (noise, push, travelling clock well, optional local sync).
- **Milestone:** exhibit four real initial cell patterns evolved by that single `stepBlock()` function,
  all computing the same small benchmark (e.g., a 2-bit reversible adder and a 2-lane vector op):
  1. **ASIC pattern:** fixed mirrors/switches, zero code cells.
  2. **FPGA pattern:** switchboxes configured by passive bits sitting at rest.
  3. **GPU pattern:** a 2-lane lockstep broadcast column with warp barrier when lanes diverge.
  4. **1-pulse sequential CPU pattern:** one moving signal token looping through a passive code strip,
     one reusable switch-ALU, and register switch cells.
- **Verify:** measure real bottom-cell exchange rates (`cells/cell`, `ticks/tick`, `heat/step`,
  `error/step`) across all four patterns, and confirm the 1-pulse CPU pattern gets **0 off-path
  states** under random firing order and skip noise while parallel patterns display the measured
  clock/heat-vs-error curve.
- **Kill / pivot check:** if single-rule wait-state elements explode the block state table (making the
  local rule unreadable or slow), pivot immediately to GALS tiles (small clocked 2×2-block patches
  joined by 1-pulse async handshakes) and test whether the tile boundary keeps the chain property.

### Stage 2 — The small reversible reflective bridge calculus

Design the minimal middle calculus informed by `COMBINATOR_SEARCH_PLAN.md`, `REVERSIBLE_PIPELINE.md`,
and the Stage 1 primitives.

- **Build:** the calculus spec (~6–8 local rules: partial bijections, `blank`/`assert0`, `forget`,
  non-consuming `read` of code at rest), a clean reference reducer, and a compiler from arbitrary disp
  tree-calculus terms into it (replacing the 6 hand-written circuits in
  `research/spacetime-wiring/tree-bridge.ts`).
- **Milestone:**
  1. Write the calculus's own syntactic inverse (`inv`) and at least one restriction refuter (e.g.,
     finite-static / GPU-uniform checker) **inside the calculus itself** (Check 6).
  2. Run randomized disp tree-calculus terms through `disp -> bridge calculus -> fast reducer` and
     verify 100% output agreement with `eager`, exact `forget` bit accounting, and order-independent
     answers under random reduction order (Check 7).
  3. Verify that programs living in disp's finite + linear world (`lib/worlds/finite.disp`,
     `lib/worlds/linear.disp`) lower cleanly into the static-wire subset with zero dynamic allocation.
- **Kill / pivot check:** measure bookkeeping overhead on small arithmetic and list programs against
  the two-way calculus's 60–66% baseline (`COMBINATOR_SEARCH_PLAN.md` §1). If internal control marks
  dominate, stop encoding a program counter in the calculus and let Stage 1's spatial schedule carry
  time for static fragments while keeping sequential PC state solely inside the CPU pattern.

### Stage 3 — Compiler tower + calibrated fast predictor (Check 8)

Connect Stage 2 to Stage 1 and build the fast physics-free scorer.

- **Build:**
  1. Mechanical compilers from the Stage 2 bridge calculus down to Stage 1's real CA patterns:
     static/bounded sub-programs lower to ASIC / FPGA / GPU patterns (with automatic predication on
     divergent GPU blocks); arbitrary recursive or area-constrained programs lower to passive code
     strips for the 1-pulse CPU pattern.
  2. A fast parallel evaluator (running on today's CPU/GPU hardware with physics skipped) plus a fitted
     coarse-grained predictor mapping its counters + restriction choice to `(ticks, cells, heat, error)`.
- **Milestone:** on held-out programs never used in fitting, the fast predictor matches Stage 1's real
  `stepBlock()` totals (`ticks`, `cells`, `heat`, `error`) within ~10–20% across ASIC, FPGA, GPU and
  1-pulse CPU — at >1,000× the speed of stepping cells.
- **Kill / pivot check:** if wire congestion breaks constant exchange rates on larger programs, add an
  explicit spatial wire-length / Rent's-rule placement counter to the fast model (the exact open item
  noted under *"Wires"* in `SUBSTRATE_GOALS.md`) rather than fudging constants per benchmark.

### Stage 4 — Close the `GOALS.md` optimization loop

Hand the verified fast scorer to the optimization flywheel.

- **Build:** plug Stage 3's fast verified cost model into disp's existing certification and search
  flywheel (`evaluators/wasm-eval/FLYWHEEL_DESIGN.md`, `evaluators/wasm-eval/flywheel/cost-model.ts`,
  `lib/search/egraph.disp`, `lib/wasm/fo_opt.disp`, `lib/kernel/`, `research/CLAIMS_OVER_TREES.md`,
  `research/constrained-program-search/`).
- **Milestone:** given a disp specification and a resource price vector `(time, area, heat, error)` (or
  a target chip restriction), the optimizer searches jointly over **algorithm rewrites** and
  **hardware/policy choices** (which sub-functions become stuck fixed silicon vs. GPU lockstep waves
  vs. passive code on a 1-pulse CPU, and which push/clock speed to run at), then verifies the top
  candidate directly on Stage 1's real bottom CA.

---

## 5. Where existing pieces fit (and what not to extend)

| existing piece | role in the four-stage plan |
|---|---|
| `research/substrate-dynamics/` (`SUBSTRATE_DYNAMICS.md`) | Direct starting point for **Stage 1** (already has the real reversible block rule, switch cell, and thermal/clock/counter measurements). |
| `research/signal-fabric/` (`SIGNAL_FABRIC.md`) | Physical calibration layer for **Stage 1 & Stage 3** (real fJ/kT scales, Pelgrom mismatch, adiabatic ramp curves, fault-detour overhead). |
| `research/COMBINATOR_SEARCH_PLAN.md`, `REVERSIBLE_PIPELINE.md`, `research/combinator-search/` | Design constraints and lower bounds for **Stage 2** (footprint law, un-copy vs. erasure accounting, two-way bookkeeping baseline). |
| `research/COARSE_GRAINED_LATTICE.md` | Methodological template for **Stage 3** (deriving and out-of-sample validating a 2-to-4 parameter scaling law against a stepped CA). |
| `evaluators/wasm-eval/FLYWHEEL_DESIGN.md`, `flywheel/cost-model.ts`, `lib/wasm/{eval,morphism,fo_opt}.disp`, `lib/search/egraph.disp` | Existing Wasm-0/1 sequential-CPU instantiation of **Stage 3 & Stage 4** (deterministic machine inside disp + kernel-checked morphism + calibrated proxy with drift checks + self-hosted optimizer) to generalize from Wasm-0/1 onto the unified substrate. |
| `lib/worlds/{finite,linear,total}.disp` | Surface-level type worlds corresponding to **Stage 2 & Stage 3**'s static hardware restrictions. |
| `research/spacetime-wiring/` + `src/eval/spacetime.ts` | Keep `--evaluator=spacetime` as the memo-free disp tree backend, and keep the web studio as a **Level-1 intuition sketchpad**. Do **not** invest further in patching `lattice.ts` with more ad-hoc heat/area constants or circuit syntax — replace its bottom engine with Stage 1 once Stage 1 works. |

The highest-leverage order is **Stage 1 and Stage 2 in parallel (or Stage 1 first)**: Stage 1 retires
the physics risk (can a 1-pulse CPU and parallel spatial tiles really coexist on one small reversible
block rule?), and Stage 2 retires the language risk (is there a ~6–8 rule reversible reflective
calculus that bridges disp trees to circuits without drowning in bookkeeping?). Until both exist,
Stage 3's fast predictor has nothing real to calibrate against and Stage 4's optimizer would only be
optimizing a toy.

---

## Sources

External references reused here were fetch-verified in `research/SUBSTRATE_DYNAMICS.md`,
`research/SIGNAL_FABRIC.md`, `research/COMBINATOR_SEARCH_PLAN.md` and `research/REVERSIBLE_PIPELINE.md`:
- Margolus 1998 — [Crystalline Computation](https://arxiv.org/pdf/comp-gas/9811002#page=3)
- Arrighi, Nesme & Theyssier 2010 — [The projection subdynamics of cellular automata](https://arxiv.org/pdf/1001.5471#page=2)
- Morita 2011 — [Reversible Computing and Cellular Automata](https://www.kurims.kyoto-u.ac.jp/~kyodo/kokyuroku/contents/pdf/1744-11.pdf#page=7); [rotary element](https://www.cs.auckland.ac.nz/~cristian/UMCreadings/revcomputCA.pdf#page=11)
- Kuon & Rose 2006 — [Measuring the Gap Between FPGAs and ASICs](https://www.eecg.toronto.edu/~jayar/pubs/kuon/kuontcad06.pdf#page=12)
- Frank 2017 — [Asynchronous Ballistic Reversible Computing](https://www.sandia.gov/app/uploads/sites/210/2022/06/ICRC17-Frank-ABRC-preprint-6.0.pdf#page=1)
- Bennett 1982 — [The Thermodynamics of Computation — a Review](https://fab.cba.mit.edu/classes/862.16/notes/computation/Bennett-1982.pdf#page=1)
- Winfree & Qian 2023 — [Random firing of Margolus block rules with local time-marks](https://arxiv.org/pdf/2301.01929#page=13)
- Cockett & Comfort 2018 — [The Category TOF](https://arxiv.org/pdf/1804.10360#page=1)
- James & Sabry 2012 — [Information Effects](https://web.archive.org/web/20161007070937id_/http://www.cs.indiana.edu/~sabry/papers/information-effects.pdf#page=1)
- Landauer 1961 — [Irreversibility and Heat Generation in the Computing Process](https://sites.pitt.edu/~jdnorton/lectures/Rotman_Summer_School_2013/thermo_computing_docs/Landauer_1961.pdf#page=5)
- Lanese et al. 2023 — [Causal-Consistent Reversibility](https://arxiv.org/pdf/2307.13360#page=2)
