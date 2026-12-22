# From the Wire-Tree Simulator to Self-Improving Verified Synthesis

This is Disp's end-to-end build plan to go from the **Wire-Tree Studio simulator** already on `main` ([research/linear-effect-wiring/](research/linear-effect-wiring/)) to a **verified, hardware-costed, self-improving program synthesizer** ([GOALS.md](GOALS.md)).

The [previous plan](https://github.com/libdither/disp/blob/3384c72e682a620d7b54767fa4f20e4f5882d99c/OPTIMIZATION_PLAN.md) covers the two-Spark distributed worker protocol and raw x86/GPU search baselines; this plan keeps its evaluation discipline (**S/B/H** budgets, held-out streams, hard validity, independent judge) and unifies the entire stack around one intermediate representation: the **closed 8-constructor boxed wire-tree calculus** ([research/LINEAR_EFFECT_WIRING.md](research/LINEAR_EFFECT_WIRING.md)).

---

## 1. Core Architectural Bets (Why This Path Is Likely to Work)

Earlier synthesis and compiler efforts ran into two walls at once:
1. **Flat machine IRs (`lib/x86/`)** have a huge invalid search space and make verification hard because control flow, stack frames, and aliasing must be reverse-engineered back out (see the superseded RVSDG plan at [archive/research/RVSDG_VDC_PLAN.md](archive/research/RVSDG_VDC_PLAN.md), whose Virtual Double Category proof shell and spill-safe x86 / `MaskPCM` framing rules are folded into Phase 3 below).
2. **Self-rewriting calculi (Tree Calculus / interaction nets)** are clean to reflect on, but spend ~97% of work copying code and ~2,800× energy rewriting matter on every step ([research/SIGNAL_FABRIC.md](research/SIGNAL_FABRIC.md)).

The wire-tree calculus avoids both traps by enforcing four strict boundaries:

1. **Keep the 8-constructor core closed — no magic execution or hardware primitives.**
   Every wire carries a 2-shape binary tree (`Leaf | Fork(l, r)`) with strict 1-to-1 linearity. `Node` stays closed (`Leaf`, `Unleaf`, `Pair`, `Unpair`, `Switch`, `Loop`, `Box`, `Forget`). Hardware instructions (`u64_add`, `ram_load`, GPU kernels) **and** dynamic self-modification (`catalytic_exec`) are ordinary `Box` subgraphs with ground-truth specs inside the calculus, intercepted by verified backend overrides.
2. **Treat self-modification physically: catalysis, quiescence, and upfront reconfiguration cost.**
   Physically, laws never rewrite themselves — fast signals occasionally rewrite slow structure sitting behind an energy barrier. A dynamic program `cfg` runs through `Box(catalytic_exec) : (cfg, arg) -> (cfg, out)` where threading `cfg` linearly guarantees **quiescence** (nothing edits a circuit while a signal is inside it) and **catalytic reuse** (0 code copies across loop iterations). When intercepted by a hardware tile or JIT override, each call site (`slotKey`) pays reconfiguration work (`configBits`) only on a **slot miss** (`prevHash != nextHash`), and runs at native speed with 0 reconfiguration on **slot hits**.
3. **One verification mechanism (`Box` refinement squares) composes everything.**
   Using a **virtual double category** (VDC — a proof layer where horizontal chains are computations, vertical maps are representation encodings, and 2-cells are simulation proofs), every pass — e-graph rewrite, representation change, x86/GPU lowering, or `Box(catalytic_exec)` tile override — plugs into the same proof composition rule checked by [core/kernel.disp](core/kernel.disp).
4. **Stay hybrid on physical substrates.**
   Fixed-shape regions compile to flat registers, SIMD, x86/GPU code, or 2D reversible grids with zero heap allocation; unbounded dynamic trees (`Nat`, `List`, `Graph`) run on hash-consed arenas and linear-RAM `Box`es. We do not block compiler or synthesis progress on forcing dynamic trees onto a flat 2D cellular grid ([SUBSTRATE_GOALS.md](SUBSTRATE_GOALS.md)).

---

## 2. Measurement & Validity Contract (Shared Across Phases 1–6)

Every phase reports the same core metrics and obeys the same non-negotiable rules:

- **Hard validity:** An unverified or unsound candidate is never promoted to a default or archive, regardless of speed. Fast differential fuzzing filters candidates cheaply; only a formal proof (checked by `core/kernel.disp` or the Phase 5 wire-tree checker) admits a candidate.
- **Explicit cost breakdown:**
  - **Logical / simulator counters:** `Work` (total steps), `Span` (parallel critical-path latency), `configBits` (reconfiguration bits written on `catalytic_exec` slot misses), `erasedBits` (`Forget` preorder bits), `area` (recursive static node count), and `peakAncillas` (peak live leaves above baseline).
  - **Hardware measurements:** alternating paired runs with `RDPRU`/`RDTSCP` cycle counters on x86 ([boot/disp-boot/](boot/disp-boot/)), Vulkan dispatch + transfer timestamps on the two DGX Sparks ([lib/gpu/](lib/gpu/)), and 2D fabric energy/wire-length models ([research/SIGNAL_FABRIC.md](research/SIGNAL_FABRIC.md)).
- **Budgets (S, B, H):** Every optimization or synthesis run declares a retained-state **size cap `S`**, wall-clock/compute **budget `B`**, and expected **reuse horizon `H`**, minimizing end-to-end loss:
  $$L = T_{\mathrm{ready}} + \sum_{i=1}^{H_{\mathrm{actual}}} T_{\mathrm{call},i}$$
  where $T_{\mathrm{ready}}$ charges search, proof checking, compilation, network transfer, and slot reconfiguration.
- **Immutable judge:** The verification kernel, hardware harness, budget enforcer, and held-out single-use evaluation streams stay permanently outside the editable program.

---

## 3. Staged Build Plan (Simulator → Full Self-Improving Synthesis)

### Phase 0 — Baseline on `main` (Done)
- **Simulator:** Interactive 8-constructor Wire-Tree Studio with 25 presets, 4 lenses (`Signal`, `Heat`, `Hardware`, `Reflection`), coroutine `I/O`, and Playwright tests ([research/linear-effect-wiring/](research/linear-effect-wiring/)).
- **Native compiler & runtime:** Rust bootstrap runtime `disp-boot` ([boot/disp-boot/](boot/disp-boot/)) with hash-consed arena, memoization, x86-64 W^X runner + cycle harness, and native overrides (`morphism.rs`).
- **Proof & search pieces:** Verified kernel ([core/kernel.disp](core/kernel.disp)), hardened x86 translation validator ([lib/x86/verify.disp](lib/x86/verify.disp)), GPU SPIR-V backend ([lib/gpu/spirv.disp](lib/gpu/spirv.disp)), separation-logic masks ([lib/presheaf/pcm.disp](lib/presheaf/pcm.disp)), e-graph/search primitives ([lib/search/](lib/search/)), and x86/meta flywheel ([lib/flywheel/](lib/flywheel/)).

---

### Phase 1 — Simulator Upgrades: Catalytic Self-Modification, `Span`, & ADT Freeze
**Goal:** Validate the physical self-modification model interactively in the simulator *without* bloating the 8-constructor core, and freeze the ADT before writing Rust/Disp compilers against it.

1. **Catalytic self-interpreter (`Box(catalytic_exec)`):**
   - Keep `Node` at 8 constructors. Add `catalytic_exec : (cfg, arg) -> (cfg, out)` inside the existing 8-constructor calculus (wrapping `presets/interpreter.js` by copying `cfg` before passing it to the destructive interpreter so `cfg` exits intact; the pure spec therefore still pays copy/erasure work, while 0 copies/erasures is realized by the Reconfigurable Tile override below), plus thin arity wrappers `exec_n_m` where helpful.
   - Add a **Reconfigurable Tile Override** keyed by `Box(catalytic_exec)`'s structural hash in `core/eval.js` (widening the override hook and `verifyOverride` beyond pure `fn(xs)` so execution overrides can receive slot state, depth budget, and wire timestamps while remaining value-pure):
     - Tracks `slots` keyed by one uniform call-site path (`[...path, id].join('/')`), persisted across `Loop` iterations and threaded through `stepCoroutine` across `Yield`/`Resume` turns.
     - **Hierarchical reset:** child frames inside a loaded tile push `${id}.tile`, and reconfiguring an outer slot wipes all descendant slot entries (`key.startsWith(slotKey + '.')`).
     - **Cost-only purity & honest accounting:** `slots` affects only `reconfigCount`, `totalConfigBits`, and `Span` — never output values — and executing a loaded tile propagates the payload `cfg`'s own internal `Work`, `Span`, and `erasedBits` (unlike a value-only override that hides internal `Forget` nodes).
     - On miss (`prevHash !== nextHash`), bills `configBits = treeSize(strippedCfgTree)` (excluding UI `notes`) and compiles the graph; on hit, bills `0` config bits and runs the compiled tile directly.
     - Add a `maxDepth` guard alongside `maxSteps` to catch unbounded recursive `catalytic_exec` cleanly.
2. **Parallel `Span` metric:**
   - Track a `readyAt` timestamp per wire in `core/eval.js`; each firing outputs at `max(in.readyAt) + opTime` (with slot misses adding config latency). Report both `Work` and `Span` so parallel double-buffering beats sequential in-place rewriting quantitatively.
3. **Visualizer & presets:**
   - Add 4 presets: `exec_map` (1 reconfig, 0 code copies/erasures across list elements), `exec_self_upgrade` (in-place `meta_dagger` rewrite on one slot), `exec_hot_swap` (2 parallel slots: build while serving), and `exec_adaptive_repl` (coroutine holding `cfg` across I/O turns with 0 reconfigs until upgraded live).
   - Render `Box(catalytic_exec)` (when tile override is active) as a live morphing schematic of the loaded graph, allow zooming straight into the dynamically loaded graph at any timeline step, add `Reconfigs` + `Span` to the stats bar, and show slot history in `Reflection` + override toggle in `Hardware`.
4. **Freeze the `Switch` / `dagger` & canonical `Graph` encoding decisions:**
   - Settle the pre-existing `isReversible` wart in `core/graph.js` before freezing the ADT: chasing `terminal()` through `Box` fixes only `Box`-wrapped `Leaf`/`Pair` outputs (not passthrough/nested-`Switch`/`Loop` arms), whereas adopting constructor-preserving `Switch` + `Swap` (a 9th reversible-only primitive) makes `dagger` 100% blind and syntactic. Decide 8 vs. 9 explicitly and freeze the canonical binary-tree encoding of `Graph` with UI `notes` stripped outside the canonical `(nodes, edges)` tree so JS and Disp reflection encodings match bit-for-bit.

**Pass when:** `npm test` passes all unit and Playwright browser tests; `verifyOverride` confirms the Reconfigurable Tile override agrees with the pure 8-constructor `catalytic_exec` spec on every test input; `exec_map` records exactly 1 reconfig and 0 erasures on elements 2..N; `exec_hot_swap` strictly beats `exec_self_upgrade` on `Span`.

---

### Phase 2 — Native Wire-Tree Runtime & Disp Reference Spec (`lib/wire/` + `boot/disp-boot/`)
**Goal:** Prove that wire-tree graphs can execute at least as fast as Disp's current Tree Calculus reducer before touching the Disp compiler.

1. **Disp reference implementation (`lib/wire/`):**
   - Define the frozen `WireEdge`, `Node`, and `Graph` ADTs and reference `eval` in Disp:
     ```disp
     export Record.new("WireEdge", {
     	src_node : Nat,
     	src_port : Nat,
     	dst_node : Nat,
     	dst_port : Nat,
     })

     export Enum.new("Node", Enum.fix({Self} => <
     	Leaf,
     	Unleaf,
     	Pair,
     	Unpair,
     	Switch : [List(Self), List(WireEdge), List(Self), List(WireEdge)],
     	Loop   : [List(Self), List(WireEdge)],
     	Box    : [List(Self), List(WireEdge)],
     	Forget,
     >))

     export Record.new("Graph", {
     	nodes : List(Node),
     	edges : List(WireEdge),
     })
     ```
   - Differential-test `lib/wire/eval.disp` against the JS studio across all presets.
2. **Fast hash-consed Rust `Graph` evaluator (in `boot/disp-boot/`):**
   - Represent wire values as interned `u32` handles in a 2-shape (`Leaf | Fork`) hash-consed arena.
   - Implement O(1) verified `Box`-hash fast paths for:
     - `Box(copy_tree)` (O(1) handle copy while optionally recording logical tree-size work in profile mode; canonicalize `copyNat`/`dupNat`/`copy_bit` presets through this one shared `Box` hash so overrides actually fire),
     - `Box(tree_eq)` (O(1) handle equality),
     - `Box(catalytic_exec)` (direct cached graph compilation + slot hit/miss tracking),
     - `Box(mem_load)` / `Box(mem_store)` backed by reference-counted copy-on-write `u64[]` buffers (mutating in place whenever `refcount == 1` and copying on write otherwise — unconditionally sound even if a user-written `Loop`/`Switch` subgraph duplicates a handle without calling `Box(copy_tree)`).
   - Add `(box_hash, input_handles) -> output_handles` memoization (mirroring `boot/disp-boot/src/memo.rs`) so repeated sub-computations share work cleanly.

**Pass when:** The Rust `Graph` evaluator matches both the JS simulator and `lib/wire/eval.disp` bit-for-bit on all presets (including exact logical `Work`, `Span`, `configBits`, and `erasedBits` in profiled mode), and matches or beats `disp-boot`'s straight Tree Calculus reducer (`--strict-kernel`, while tracking any gap vs. x86-morphism mode) on arithmetic, list/tree traversal, and interpreter benchmarks.

---

### Phase 3 — Compiling Disp to Wire-Tree IR & Compositional Proofs (`VDC` + `x86` + `GPU`)
**Goal:** Make wire-tree `Graph` Disp's real mid-level compiler IR, replacing ad-hoc first-order lowering (`lib/x86/fo_x86.disp`) and unifying CPU and GPU targets under composable refinement proofs.

1. **Direct Disp → `Graph` compiler (`lib/wire/compile.disp`):**
   - Lower directly from Disp's desugared AST (skipping `S`/`K`/`I` bracket abstraction in [lib/frontend/bracket.disp](lib/frontend/bracket.disp) / [lib/frontend/cir.disp](lib/frontend/cir.disp)).
   - **3-shape ↔ 2-shape & intensionality boundary:** gate wire-tree lowering on non-intensional code (using `Cap.Intensional` and `Tree`/`Any` separation) bridged by an explicit VDC vertical encoding arrow `Tree3 <-> Tree2`, leaving code that inspects function syntax via `triage` on the Tree Calculus path.
   - **Linearity elaboration:** track variable use counts; emit `Box(copy_tree)` only on multi-use variables and `Forget` only on dropped variables.
   - **Strict-dataflow preservation of laziness:** compile `if`, `&&`, `||`, and `delayed` thunks into `Switch` arms or explicit `(graph_tree, env_tree)` closures so discarded branches never execute (preserving Disp's `K`-discard termination domain).
   - **Defunctionalization:** compile static calls to direct `Box` nodes; reserve `Box(catalytic_exec)` for genuinely first-class closures.
2. **Virtual Double Category proof shell (`lib/presheaf/vdc.disp` + `lib/wire/vdc.disp`):**
   - Implement the two-layer split (superseding `lib/ir/` in [archive/research/RVSDG_VDC_PLAN.md](archive/research/RVSDG_VDC_PLAN.md)): fast untyped passes on flat `Graph` paired with kernel-checked VDC simulation 2-cells (`RelVDC`):
     - Vertical composition of optimization passes (`pass_1 ; pass_2 ; lower`),
     - Horizontal congruence lifting sub-graph rewrites automatically through `Switch`, `Loop`, and `Box`,
     - Cartesian restrictions framing disjoint linear-RAM wires via [lib/presheaf/pcm.disp](lib/presheaf/pcm.disp) (`MaskPCM`), so `TokSplit`/`TokJoin` trap on overlap and commute cleanly on disjoint masks.
3. **Verified hardware lowering (`Box` → x86-64 & GPU SPIR-V):**
   - Lower fixed-shape `Graph` regions (`BitsN`, `U64`, `StaticPair`, linear RAM) to `lib/x86/` with a **spill-safe register allocator** (live-interval `last_uses`, balanced `[RSP + slot*8]` frames or explicit `Result.Err("reg_exhausted")`, never silently aliasing a reserved register), validated by a `Graph → x86` translation validator (or staged via `FO_IR` into [lib/x86/verify.disp](lib/x86/verify.disp) plus `x86_verify_pseudo_standalone`) and executed via `boot/disp-boot/src/morphism.rs`.
   - Lower GPU-eligible `Graph` regions to `lib/gpu/` (validated by `lib/gpu/proofs.disp` and executed via reproducible Vulkan harnesses on both DGX Sparks).
   - Lower fixed-width reversible subgraphs optionally to the 2D reconfigurable cell model ([research/SIGNAL_FABRIC.md](research/SIGNAL_FABRIC.md)) for energy/area estimation.

**Pass when:** Real Disp workloads — starting with unsigned 32-bit array reduction, `lib/stage/` kernels, and `lib/frontend/parse.disp` — compile `Disp → Graph → verified x86-64` (plus SPIR-V on GPU targets), run faster than `disp-boot` Tree Calculus, and emit one composed VDC certificate verified by `core/kernel.disp`.

---

### Phase 4 — Verified Compositional Optimization Over Wire-Tree `Box`es
**Goal:** Move Disp's optimization flywheel ([lib/search/](lib/search/), [lib/flywheel/](lib/flywheel/)) onto structured wire-tree graphs, where rewrites are compositional, valid by construction, and scored on real hardware.

1. **Structured rewrite families (every rule emits a VDC 2-cell):**
   - **Acyclic e-graph rewrites** ([lib/search/egraph.disp](lib/search/egraph.disp), [lib/search/linmem.disp](lib/search/linmem.disp)): dead-wire / `Forget` elimination, `copy_tree` hoisting, Bennett compute-copy-uncompute for reversible fragments, `Box` fusion, loop-invariant hoisting, and `Switch` folding.
   - **Representation transport** ([lib/search/repr_transport.disp](lib/search/repr_transport.disp)): automatically swapping unary `Nat` ↔ balanced `U64`, linked lists ↔ linear-RAM arrays, or AoS ↔ SoA layouts via tight vertical encoding arrows in the VDC.
   - **Specialization & space-time rewrites:** partial evaluation (`specialize(cfg, env)` turning per-iteration `copyTree(env)` into one-time `Box` config), loop unrolling / vectorization, and double-buffering `Box(catalytic_exec)` when `Span` dominates `area`.
2. **Multi-fidelity scoring & verification funnel:**
   - **Stage 1 (cheap proxy):** static/profiled `Work`, `Span`, `configBits`, `erasedBits`, `area`.
   - **Stage 2 (calibrated simulator):** `lib/x86/sim.disp` out-of-order CPU model and `research/signal-fabric/` fabric model (recalibrated whenever rank disagrees with silicon).
   - **Stage 3 (differential filter + formal proof):** fast property/fuzz check discards bad candidates in milliseconds; survivors must pass a full VDC proof check in `core/kernel.disp`.
   - **Stage 4 (real silicon measurement):** alternating paired timings (`RDPRU`/`RDTSCP` on x86, persistent-device Vulkan timestamps on both DGX Sparks), charging discovery and compile time into $L$.
3. **Interruptible, replayable, two-Spark distributed search:**
   - Make search step-bounded and resumable from an explicit frontier ([lib/search/trial.disp](lib/search/trial.disp), [lib/search/scorer.disp](lib/search/scorer.disp)).
   - Run the same content-addressed Disp worker on both DGX Sparks using typed content hashes, resource leases, deterministic decision logs, and local target measurement (carrying forward the distributed protocol and recovery checks from the previous plan).

**Pass when:** On fresh held-out benchmarks (`u32` reduction, [bench/games](bench/games), `lib/stage/` kernels, and Disp compiler sub-passes) under equal **S/B/H** budgets, the wire-tree optimizer beats the baseline compiler and handwritten controls where profitable (and cleanly returns the incumbent when doing nothing wins), with 100% kernel-verified promotions and full offline replay.

---

### Phase 5 — Symbolic Type Checking & Spec-Driven Program Synthesis
**Goal:** Go from *optimizing* a given reference program to *synthesizing* a verified, fast program directly from a formal specification ([GOALS.md](GOALS.md), [TYPE_SYSTEM_GOALS.md](TYPE_SYSTEM_GOALS.md)).

1. **Standalone symbolic evaluator / refuter over `Graph` (`lib/wire/sym_eval.disp`):**
   - Implement the [TYPE_SYSTEM_GOALS.md](TYPE_SYSTEM_GOALS.md) checker directly on wire-tree graphs: run `Graph`s on unknown wires (`VSym`), split on `Switch`, check `Loop` invariants via either explicit well-founded subterm decrease or step-indexed partial-correctness induction (Check 3 of `TYPE_SYSTEM_GOALS.md`), reuse proved lemmas at `Box` cuts, and handle `Pi` elimination at `Box(catalytic_exec)`.
   - Benchmark it head-to-head against [core/kernel.disp](core/kernel.disp) + [core/sym_machine.disp](core/sym_machine.disp). Only migrate the root Disp kernel off Tree Calculus if the wire-tree checker wins decisively on speed, memory, and proof simplicity **and** passes equivalent external soundness verification in Lean 4 / Rocq 9.
2. **Counterexample-Guided Inductive Synthesis (CEGIS) over typed `Graph` holes:**
   - Represent partial programs as linear `Graph`s with typed `Hole(in_pred, out_pred)` `Box`es.
   - **Tight synthesis loop:**
     1. Propose candidate `Box` graphs filling a hole (combining bottom-up enumeration over the `Box` library, type-directed sketching, e-graph rewriting, and optional metered/logged external LLM proposals).
     2. Run the **refuter** (concrete fast evaluator on accumulated counterexample inputs) to reject wrong candidates in microseconds.
     3. Run the **symbolic checker** to prove the survivor satisfies the specification for *all* inputs (or extract a new concrete counterexample input to tighten step 2!).
     4. Feed verified solutions straight into the **Phase 4 hardware optimizer** to minimize $L$ for the target machine.
   - Always run a paired **zero-LLM evaluation** alongside any LLM-seeded run so pure symbolic search progress is measured honestly.

**Pass when:** Given only formal specifications (type predicates + refuters, no reference implementations) across a held-out suite of arithmetic, data-structure, bit-twiddling, and parser/transformer tasks, the synthesizer produces kernel-verified, hardware-scored `Graph`s (and lowered x86/GPU `Box`es) with 100% soundness and strictly higher solve rate than brute-force search at equal budgets.

---

### Phase 6 — Full Self-Improving Synthesis (Closing the Reflective Loop Safely)
**Goal:** Let the synthesizer/optimizer inspect, rewrite, compress, and upgrade *its own* search, scoring, and proof components inside the same verified calculus ([GOALS.md](GOALS.md)).

1. **Make the optimizer itself a collection of `Graph`s in `Box(catalytic_exec)` slots:**
   - Express the **editable tower** as content-addressed `Graph`s: candidate proposers, rewrite-rule miners, proof tactics, cost/latency predictors, search schedulers, and library extractors (generalizing [lib/flywheel/meta_outer.disp](lib/flywheel/meta_outer.disp)).
   - Keep the **trusted floor strictly outside the editable `Graph`**: the verification kernel, external loss function, hardware timing harness, budget enforcer, and held-out exam streams cannot be edited by any successor.
2. **Idle practice & `Box` library compression (between requests):**
   - When developer queues are empty (within an idle compute budget), mine recurring winning subgraphs into new content-addressed `Box` abstractions, discover and formally verify new algebraic rewrite rules and proof lemmas, and calibrate cost predictors where simulator rank disagrees with real silicon.
   - Enforce the **size budget `S`** by compressing or pruning low-value archive entries (`lib/flywheel/archive.disp`) so retained state does not bloat unboundedly.
3. **Double-buffered multi-generation promotion:**
   - Stage candidate successor `Opt_{k+1}` beside incumbent `Opt_k` in isolated execution (the exact same double-buffered pattern validated in Phase 1).
   - Evaluate both on **fresh, single-use held-out synthesis and optimization streams** (never letting a task generator grade its own exam!), charging nested search, compilation, and slot reconfiguration costs against the same parent budget.
   - Promote `Opt_{k+1}` only when the independent judge confirms strictly lower loss or higher verified solve rate — preserving full evidence and instant rollback to `Opt_k`.

**Pass when:** Across at least 3 consecutive generations, `Opt_{k+1}` improves verified synthesis and optimization performance on unfamiliar held-out task families — both from identical initial libraries (proving algorithmic improvement, not just caching) and with retained archives — and continues adapting after an external workload shift (e.g. CPU ↔ GPU, small ↔ large `H`), with zero unverified promotions.

---

## 4. Key Risks & Early Kill Switches

| Risk | Where it shows up | Concrete mitigation / fallback |
| --- | --- | --- |
| **Wire-tree Rust evaluator is slower than Tree Calculus** (due to literal linear copying/dropping) | Phase 2 | Hash-consed 2-shape arena + O(1) `Box(copy_tree)`/`Box(tree_eq)` overrides + `(box_hash, inputs)` memoization; must beat or match `disp-boot` before starting Phase 3. |
| **Higher-order closures spend too much time in `Box(catalytic_exec)`** | Phase 3 | Defunctionalize static calls to `Box`, specialize hot `(cfg, env)` closures via partial evaluation, and attach native JIT compilation directly to `Box(catalytic_exec)` slot loads. |
| **VDC proof checking becomes too slow in `core/kernel.disp`** | Phase 3–4 | Verify at coarse `Box` granularity with memoized cuts (`as(T, pf)`), keep fuzzing strictly ahead of proving in the funnel, and accelerate checking via the Phase 5 symbolic graph checker. |
| **Combinatorial synthesis stalls on non-trivial algorithms** | Phase 5 | Combine typed hole decomposition, bottom-up `Box` library compression, CEGIS counterexamples, and metered LLM seeding (verified identically, always compared against zero-LLM). |
| **Self-modification overfits to past tasks or bloats archive state** | Phase 6 | Enforce retained-state cap `S`, evaluate on single-use held-out streams with exact-answer recall tests, bill discovery/config work into $L$, and keep the judge immutable. |

---

## 5. Immediate Next Action

Start **Phase 1** directly on `main` in [research/linear-effect-wiring/](research/linear-effect-wiring/): add `Box(catalytic_exec)`, the verified Reconfigurable Tile override (with hierarchical slot reset, `configBits`, `maxDepth`, and propagated payload `Work`/`Span`/`erasedBits`), parallel `Span`, the 4 self-modification presets (`exec_map`, `exec_self_upgrade`, `exec_hot_swap`, `exec_adaptive_repl`), and live tile visualization — settling the 8-vs-9 `Switch`/`dagger` & stripped-`notes` encoding decisions before freezing the ADT. Baseline reproduction scripts for existing local flywheel experiments remain at [scripts/optimizer-study.py](scripts/optimizer-study.py) and [research/LIFETIME_OPTIMIZATION.md](research/LIFETIME_OPTIMIZATION.md).
