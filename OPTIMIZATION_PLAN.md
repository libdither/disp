# From the Wire-Tree Simulator to Self-Improving Verified Synthesis

This is Disp's end-to-end build plan to go from the **Wire-Tree Studio simulator** already on `main` ([research/linear-effect-wiring/](research/linear-effect-wiring/)) to a **verified, hardware-costed, self-improving program synthesizer** ([GOALS.md](GOALS.md)).

The [previous plan](https://github.com/libdither/disp/blob/3384c72e682a620d7b54767fa4f20e4f5882d99c/OPTIMIZATION_PLAN.md) covers the two-Spark distributed worker protocol and raw x86/GPU search baselines; this plan keeps its evaluation discipline (**S/B/H** budgets, held-out streams, hard validity, independent judge) and unifies the entire stack—from high-level functional Disp down to reversible physical chip models—around **one multimodal wiring-graph IR**: the **Boxed Wire-Tree Calculus** ([research/LINEAR_EFFECT_WIRING.md](research/LINEAR_EFFECT_WIRING.md)).

---

## 1. Core Architectural Bets (Why This Path Is Likely to Work)

Earlier synthesis and compiler efforts ran into two walls at once:
1. **Flat machine IRs (`lib/x86/`)** have a huge invalid search space and make verification hard because control flow, stack frames, and aliasing must be reverse-engineered back out (see the superseded RVSDG plan at [archive/research/RVSDG_VDC_PLAN.md](archive/research/RVSDG_VDC_PLAN.md), whose Virtual Double Category proof shell and spill-safe x86 / `MaskPCM` framing rules are folded into Phase 3 below).
2. **Self-rewriting calculi (Tree Calculus / interaction nets)** are clean to reflect on, but spend ~97% of work copying code and ~2,800× energy rewriting matter on every step ([research/SIGNAL_FABRIC.md](research/SIGNAL_FABRIC.md)).

The wire-tree calculus avoids both traps by enforcing four strict boundaries:

1. **One multimodal `Graph(Op)` IR — closed at the floor, graded above (`Rev ≤ Lin ≤ Eff ≤ FP`).**
   Semantically, every pure value wire carries a 2-shape binary tree (`Leaf | Fork(l, r)`). Rather than maintaining separate IRs for functional code, CPU/GPU compilation, linear erasure accounting, and reversible hardware (or forcing CPU/GPU e-graphs through universal `copy_tree`/`Forget` plumbing), **one flat `Graph(Op)` datatype** covers the whole spectrum. Each region carries a **`Mode`** (`FP | Eff | Lin | Rev`), each port carries a **`PortKind`** (`TreeCopy | TreeLin | ClosCopy | ClosLin | MemBuf | CodeSlot(Mode) | ResToken(Nat)`), and **one structural validator (`check_mode`)** enforces the mode's wiring and opacity rules—turning Disp's predicate types ("a restriction is a type") directly into the IR's layer boundaries without dependently indexing the runtime AST:
   - **Port opacity & aggregate rules:** `Leaf`/`Unleaf`/`Pair`/`Unpair`/`Switch` scrutinees accept **only** `TreeCopy` or `TreeLin` (never `ClosCopy`, `ClosLin`, `MemBuf`, `CodeSlot`, or `ResToken` — so neither closures nor opaque handles can be smuggled inside a `Pair` or destructured by `Unpair`). `Pair` produces `TreeCopy` iff both inputs are `TreeCopy` (otherwise `TreeLin`); `Unpair` propagates its input kind.
   - **`FP` (high-level functional + effects):** Copyable kinds (`TreeCopy`, `ClosCopy`) fan out `0..N` times; linear kinds (`TreeLin`, `ClosLin`, `MemBuf`, `CodeSlot`, `ResToken`) fan out `== 1`. Higher-order `Lambda`/`Apply` and all `Op` dialects are allowed, with strict closure capture typing: `Lambda` produces `ClosCopy` **only if every captured free wire is copyable (`TreeCopy`/`ClosCopy`)**; capturing any linear port produces `ClosLin` (1-shot, fan-out `== 1`, eliminated by defunctionalization before `Eff`). Multiplicity (`Tail1` / `Affine01` / `Multi`) is a **checked handler contract** (bounded by each op's `max_mult`): under `Multi`, the *entire* live-across-suspension continuation and handler environment must be copyable-only (`TreeCopy`/`ClosCopy`); under `Affine01`, any linear wire live across a handled op site must either be forbidden or paired with an explicit `on_abort` cleanup graph releasing/returning it on continuation drop.
   - **`Eff` (CPU/GPU hardware IR — distributive Freyd/Elgot):** Same `TreeCopy` vs. linear `PortKind` discipline (zero `copy_tree`/`Forget` bloat on pure arithmetic, while `MemBuf`/`CodeSlot`/`ResToken` stay strictly linear and opaque), first-order only (no `ClosCopy`/`ClosLin`), acyclic with convex `Box`es, only `Tail1` handlers. Resumption multiplicity (`Tail1`) is strictly separated from **checked instantiated effect laws** (`EffLaw`: `PureTotal | PurePartial | PureCache | OrderedEffect`): an instantiated op's effective law joins its own verified base law (proved from `default_impl` for definable ops, or checked as a handler contract for abstract ops) with the summarized laws of all its undischarged child regions. Every `OrderedEffect` op *must* thread an explicit linear `ResToken` (or `MaskPCM`-framed `MemBuf`) to forbid implicit evaluation-order races; `PureTotal` and total `PureCache` ops (a semantically invisible monotonic cache whose output projection law guarantees splitting/merging/dropping the cache wire cannot change observable outputs, unlike observable commutative writes; joining `PureCache ⊔ PurePartial = PurePartial` retains partiality) gate DCE/LICM, while `PureTotal`/`PurePartial` gate CSE/memoization. **x86-64 and GPU SPIR-V compile directly from `Eff`.**
   - **`Lin` (closed linear wire-tree floor):** `Op = Empty`, all ports `TreeLin` (strictly 1-to-1 port bijection), closed 8-constructor primitives (`Leaf`, `Unleaf`, `Pair`, `Unpair`, `Switch`, `Loop`, `Box`, `Forget`) — zero magic primitives and zero untrusted axioms. Used for bit-exact reference specs, erasure accounting, and closed reflection. A `Lin` graph defines a **partial isomorphism** on its halting domain if it is `Forget`-free and every `Switch` recursively has injective arms with pairwise-disjoint output images (sufficient syntactic condition, guaranteed automatically under the 9-constructor constructor-preserving `Switch` + `Swap` option).
   - **`Rev` (reversible / physical chip floor):** Everything in a partial-isomorphism `Lin` graph plus fixed-shape finite port types, bounded/terminating loops, and **bijectivity**: both `g` and `dagger(g)` must be total on their declared finite port domains (equivalently, `g` is total & injective with equal finite domain and codomain cardinalities `|Dom| == |Cod|`, ruling out non-surjective injections like constant `0 -> 1` `Leaf` into `Bit`; optionally timed/placed onto a 2D adiabatic cell grid or billiard-ball model).
   - **Functorial box nesting & `Op` split:** A stricter `Box` may nest directly inside a looser region (`Rev` inside `Lin` inside `Eff` inside `FP`): crossing from `FP`/`Eff` into `Box(Lin)`/`Box(Rev)` accepts only `TreeCopy` inputs (coercing `TreeCopy → TreeLin` on entry and promoting `TreeLin → TreeCopy` on exit); linear opaque handles (`MemBuf`, `CodeSlot`, `ResToken`) may only cross into `Box(Eff)`/`Box(FP)` with identical `PortKind` (never `Lin`/`Rev` without explicit lowering), and closures (`ClosCopy`/`ClosLin`) remain strictly inside `FP`. Dialects compose with `Enum.prefix` + `+` + `Enum.prism` under a well-founded stratification order (`BaseOp < Op`), and `OpSpec` cleanly splits **definable ops** (`default_impl = Some(regions -> Graph(BaseOp))`, parameterized over lowered child regions) from **abstract effects** (`default_impl = None`, such as `IO`, `GpuOp.Barrier`, `SpecOp.Hole`, `CoreProofOp`, discharged by an enclosing handler or outer coroutine boundary).
   - **`Tail1` vs. `Affine01`/`Multi` lowering:** `Tail1` handlers use **evidence passing** and **lazy multi-level lowering**, keeping high-level `Op` tags intact through optimization and peeling to `Box(default_impl)` only for reference specs or VDC proofs. `Affine01`/`Multi` handlers peel via **scoped CPS** (`Done | Yield(tag, payload, saved)`) *only* inside handled `FP` regions before dropping to `Eff`.
2. **Treat self-modification physically: validated code packages, immutable logical code vs. private JIT slots, and quiescence.**
   Physically, laws never rewrite themselves — fast signals occasionally rewrite slow structure sitting behind an energy barrier. Any `Graph(Op)` at mode `m` serializes to a **validated code package** `CodePkg(m) = { mode, dialect_id, in_kinds, out_kinds, body_graph }` (checked by `check_mode` + signature/dialect match before execution, with UI `notes` stripped outside the canonical hash) and is held in a linear `CodeSlot(m)` wire executed via `exec(m) : (CodeSlot(m), arg) -> (CodeSlot(m), out)` (`Box(catalytic_exec)` on the closed `Lin` floor; handler-scoped `exec_with(handler, slot, arg)` on `FP`/`Eff`). Note that Phase 1's copying/destructive `catalytic_exec` spec inhabits **`Mode.Lin`**, not `Mode.Rev`; in `Mode.Rev`, dynamic execution is restricted to fixed-size reversible LUT/gate-array evaluators with catalytic control bits or external double-buffered reconfiguration between quiescent epochs. Threading `CodeSlot(m)` linearly guarantees **quiescence** (nothing edits a graph while signals are mid-flight inside it) and **catalytic reuse**. Self-modification splits into two strictly separated classes:
   - **Equivalence-preserving runtime optimization (invisible to logical `CodePkg`):** `exec(m)` always returns the **unchanged logical `CodePkg(m)`** on its output wire so optimizing or JIT-compiling a slot can never change observable code values. Tiered continuous JIT (Tier 0 Rust interpreter at $T_{\mathrm{ready}} \approx 0$ → Tier 1 static `Tail1` handler/evidence specialization, generalizing to Futamura partial evaluation where hot → Tier 2 verified x86/SPIR-V → Tier 3 async e-graph/layout hot-swap via double buffering, plus private inline-cache specialization) updates only a **private runtime compilation slot** keyed by the **full semantic context** `(code_hash, mode, dialect_id, handler_impl_hash, repr_abi_hash)`. Every compiled artifact *must* carry a VDC simulation 2-cell against that exact context, while per-call-site `slotKey` tracks `prevHash` to bill `configBits` and `Span` honestly on misses and `0` on hits.
   - **Explicit logical code updates & policy swaps:** Rewriting the *observable* code value (`CodePkg → CodePkg'`, e.g. Phase 1's `exec_self_upgrade` or Phase 6's successor promotion) is an explicit graph-to-graph wire transformation that produces a new `CodePkg'` and pays `configBits` on the next `exec` miss. Policy/heuristic swaps in Phase 6 live strictly at `FP`/`Eff` behind the immutable external judge + budget boundary.
3. **One compositional proof shell (`RelVDC` simulation squares) + explicit bridge obligations + dual `Graph`/`Comb` view.**
   Using a **virtual double category** (VDC — a proof shell where horizontal chains are computations, vertical maps are representation encodings, and 2-cells are simulation proofs), every intra-mode rewrite, `FP → Eff → Lin → Rev` lowering, dialect peeler, representation change, or backend codegen plugs into one composition rule checked by [core/kernel.disp](core/kernel.disp), backed by four explicit soundness obligations (not one handwaved lemma):
   1. **Generic graph congruence / substitution theorem (`RelVDC`):** proved once in `lib/wire/vdc.disp`, lifting per-op/per-node 2-cells through DAG wiring, `Switch`, `Loop` (step-indexed divergence preservation), `Box`, `MemBuf`/`MaskPCM` framing, and `ResToken` ordering.
   2. **End-to-end backend lowering validators (explicit TCB boundaries):** distinct from `x86_verify_pseudo_standalone` (which checks `XPseudo → XPseudo` peepholes), Phase 3 adds dedicated `Graph(Eff) → XPseudo` (`lib/wire/verify_x86.disp`) and `Graph(Eff) → GPU IR` (`lib/wire/verify_gpu.disp`) lowering validators, vertically composed with `x86_verify_pseudo_standalone` / `lib/gpu/proofs.disp` in `RelVDC`, plus a byte-decode round-trip check (`x86_verify_emit`) or explicit TCB declaration for the final binary emitters (`lib/x86/emit.disp`, `lib/gpu/spirv.disp`) and host runners.
   3. **Closed-floor `LinGraph → Comb` bridge:** keeping flat `WireEdge` `Graph(Op)` as the working IR while compiling convex acyclic `Lin`/`Rev` graphs via topological level scheduling into a width-checked free inductive combinator tree (`Comb`) for Lean 4 / Rocq 9 metatheory.
   4. **Phase 5 `FP` proof-handler soundness:** separate from `LinGraph → Comb`, required before any root-kernel migration (and requiring explicit termination measures for total synthesis specs).
   To keep proof checking off the JIT/optimizer hot path, we pre-prove and cache per-op/per-rewrite VDC 2-cells once and validate concrete outputs in microseconds via rule-trace replay + translation validation.
4. **Stay hybrid on physical substrates.**
   Fixed-shape regions (`U64`, `F32`, `BitsN`) unbox via verified representation arrows to flat registers, SIMD, x86/GPU code, or 2D reversible grids with zero heap allocation; unbounded dynamic trees (`Nat`, `List`, `Graph`) run on hash-consed arenas (`TreeCopy`/`TreeLin`) and linear-RAM `MemBuf` buffers. We do not block compiler or synthesis progress on forcing dynamic trees onto a flat 2D cellular grid ([SUBSTRATE_GOALS.md](SUBSTRATE_GOALS.md)).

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
**Goal:** Validate the physical self-modification model interactively in the simulator on the closed `Lin`/`Rev` slice *without* bloating the JS studio with `FP`/`Eff` machinery, and freeze the closed-floor ADT before writing Rust/Disp compilers against it.

1. **Catalytic self-interpreter (`Box(catalytic_exec)`, `Mode.Lin`):**
   - Keep `Node` at 8 constructors. Add `catalytic_exec : (cfg, arg) -> (cfg, out)` inside the closed `Mode.Lin` calculus (wrapping `presets/interpreter.js` by copying `cfg` before passing it to the destructive interpreter so `cfg` exits intact; the pure `Lin` spec therefore still pays copy/erasure work, while 0 *configuration* copies/erasures on hits is realized by the Reconfigurable Tile override below; `Mode.Rev` does not use this copying interpreter), plus thin arity wrappers `exec_n_m` where helpful.
   - Add a **Reconfigurable Tile Override** keyed by `Box(catalytic_exec)`'s structural hash in `core/eval.js` (widening the override hook and `verifyOverride` beyond pure `fn(xs)` so execution overrides can receive slot state, depth budget, and wire timestamps while remaining value-pure):
     - Tracks `slots` keyed by one uniform call-site path (`[...path, id].join('/')`), persisted across `Loop` iterations and threaded through `stepCoroutine` across `Yield`/`Resume` turns.
     - **Hierarchical reset & global compile cache:** child frames inside a loaded tile push `${id}.tile`, and reconfiguring an outer slot wipes all descendant slot entries (`key.startsWith(slotKey + '.')`) for honest `configBits` / `Span` accounting while keeping compiled graph artifacts in a global content-hash cache so shared inner tiles avoid redundant recompilation.
     - **Cost-only purity & split config/payload accounting:** `slots` affects only `reconfigCount`, `totalConfigBits`, and `Span` — never output values — and executing a loaded tile propagates the payload `cfg`'s own internal `Work`, `Span`, and `erasedBits` separately from configuration overhead (so a payload graph that legitimately erases data is billed honestly without hiding internal `Forget` nodes or conflating them with config erasures).
     - On miss (`prevHash !== nextHash`), bills `configBits = treeSize(strippedCfgTree)` (excluding UI `notes`) and compiles the graph; on hit, bills `0` config bits and runs the compiled tile directly.
     - Add a `maxDepth` guard alongside `maxSteps` to catch unbounded recursive `catalytic_exec` cleanly.
2. **Parallel `Span` metric:**
   - Track a `readyAt` timestamp per wire in `core/eval.js`; each firing outputs at `max(in.readyAt) + opTime` (with slot misses adding explicit configuration latency `configTime(configBits)`). Report both `Work` and `Span` so parallel double-buffering beats sequential in-place rewriting quantitatively.
3. **Visualizer & presets:**
   - Add 4 presets: `exec_map` (1 reconfig, 0 *configuration* copies/erasures across list elements), `exec_self_upgrade` (in-place `meta_dagger` rewrite on 1 slot), `exec_hot_swap` (2 parallel slots: build while serving the **identical request workload** as `exec_self_upgrade` under explicit `configTime(configBits)` and slot-area accounting), and `exec_adaptive_repl` (coroutine holding `cfg` across I/O turns with 0 reconfigs until upgraded live).
   - Render `Box(catalytic_exec)` (when tile override is active) as a live morphing schematic of the loaded graph, allow zooming straight into the dynamically loaded graph at any timeline step, add `Reconfigs` + `Span` to the stats bar, and show slot history in `Reflection` + override toggle in `Hardware`.
4. **Freeze the `Switch` / `dagger` & canonical closed-floor encoding decisions:**
   - Settle the pre-existing `isReversible` wart in `core/graph.js` before freezing the ADT: chasing `terminal()` through `Box` fixes only `Box`-wrapped `Leaf`/`Pair` outputs (not passthrough/nested-`Switch`/`Loop` arms), whereas adopting constructor-preserving `Switch` + `Swap` (a 9th reversible-only primitive) makes `dagger` 100% blind and syntactic. Decide 8 vs. 9 explicitly and freeze the canonical binary-tree encoding of the **closed `Lin`/`Rev` floor** `(nodes, edges)` with UI `notes` stripped outside the canonical tree and zero per-`Box` mode/kind fields (since in `Lin`/`Rev` every nested `Box` is closed-floor, every port is `TreeLin`, and arities are recovered from `edges`). In Phase 2, closed-floor hashing and `Lin` reflection apply a canonical projection **`strip_to_lin`** that strips recoverable `Mode`/`PortKind` metadata from all nested `Box`es before encoding, guaranteeing 100% bit-for-bit equality with Phase 1 nested-`Box` hashes (while `CodePkg(Eff)`/`CodePkg(FP)` retains explicit per-`Box` metadata where `PortKind`s are not recoverable from edges).

**Pass when:** `npm test` passes all unit and Playwright browser tests; `verifyOverride` confirms the Reconfigurable Tile override agrees with the pure 8-constructor `catalytic_exec` spec on every test input; `exec_map` records exactly 1 reconfig, `0` config bits, and `0` additional configuration copies/erasures on elements `2..N` (with payload work/erasures accounted separately); `exec_hot_swap` strictly beats `exec_self_upgrade` on `Span` on the identical workload with explicit `configTime` and 2-slot vs. 1-slot area reported.

---

### Phase 2 — Native Wire-Tree Runtime & Disp Reference Spec (`lib/wire/` + `boot/disp-boot/`)
**Goal:** Prove that wire-tree graphs can execute at least as fast as Disp's current Tree Calculus reducer before touching the Disp compiler.

1. **Disp reference implementation (`lib/wire/`):**
   - Define the **single unified multimodal `Graph(Op)` ADT** (with `Mode`, `PortKind`, `WireEdge`, `Node(Op)`, `Graph(Op)`, and `CodePkg` — `Graph(Empty)` at `Mode.Lin` with all `TreeLin` ports is the closed 8-constructor floor) and reference `eval` in Disp:
     ```disp
     export Enum.new("Mode", < FP, Eff, Lin, Rev >)
     export Enum.new("PortKind", <
     	TreeCopy,
     	TreeLin,
     	ClosCopy,
     	ClosLin,
     	MemBuf,
     	CodeSlot : [Mode],
     	ResToken : [Nat],
     >)

     export Record.new("WireEdge", {
     	src_node : Nat,
     	src_port : Nat,
     	dst_node : Nat,
     	dst_port : Nat,
     })

     export Enum.new("Node", {Op} => Enum.fix({Self} => <
     	Leaf, Unleaf, Pair, Unpair,
     	Switch : [List(Self), List(WireEdge), List(Self), List(WireEdge)],
     	Loop   : [List(Self), List(WireEdge)],
     	Box    : [Mode, List(PortKind), List(PortKind), List(Self), List(WireEdge)],
     	Forget,
     	Op     : [Op, List(Pair(List(Self), List(WireEdge)))],
     >))

     export Record.poly("Graph", {Op} => {
     	mode      : Mode,
     	in_kinds  : List(PortKind),
     	out_kinds : List(PortKind),
     	nodes     : List(Node(Op)),
     	edges     : List(WireEdge),
     })
     ```
   - Implement the single structural mode & opacity validator **`check_mode(g)`** (`lib/wire/check.disp`)—which doubles as Disp's predicate type for `FPGraph(Op)`, `EffGraph(Op)`, `LinGraph`, and `RevGraph`—enforcing:
     - **port opacity & aggregate propagation:** `Leaf`/`Unleaf`/`Pair`/`Unpair`/`Switch` scrutinees accept only `TreeCopy`/`TreeLin` (never `ClosCopy`/`ClosLin`/`MemBuf`/`CodeSlot`/`ResToken`); `Pair(TreeCopy, TreeCopy) → TreeCopy`, `Pair` with `TreeLin → TreeLin`, `Unpair(k) → (k, k)`,
     - **closure capture typing (`FP` only):** `Lambda` produces `ClosCopy` only when all captured free wires are copyable (`TreeCopy`/`ClosCopy`); capturing any linear wire (`TreeLin`, `ClosLin`, `MemBuf`, `CodeSlot`, `ResToken`) requires `ClosLin` (fan-out `== 1`). Neither closure kind is permitted outside `FP`,
     - **wire fan-out:** copyable kinds (`TreeCopy`, `ClosCopy`) allow `0..N` edges; linear kinds (`TreeLin`, `ClosLin`, `MemBuf`, `CodeSlot`, `ResToken`) require strictly `== 1` edge; in `Lin`/`Rev` all ports must be `TreeLin`,
     - **allowed nodes, partial isos & `Rev` bijectivity:** `Op = Empty` in `Lin`/`Rev`; `Lin` partial-isomorphism check requires no `Forget` and recursively injective `Switch` arms with pairwise-disjoint output images; `Rev` additionally requires fixed-shape finite port types, bounded loops, and total `g` + total `dagger(g)` on the declared finite domains (equivalently `|Dom| == |Cod|` on total injective finite maps); `Eff` allows only first-order `Tail1`-handled ops with every `OrderedEffect` op threading an explicit `ResToken`/`MemBuf`,
     - **functorial `Box` nesting:** `child_mode ≤ parent_mode`; `TreeCopy` inputs cross into `Box(Lin)`/`Box(Rev)` as `TreeLin` and exit back as `TreeCopy`, while `MemBuf`/`CodeSlot`/`ResToken` only enter `Box(Eff)`/`Box(FP)` with identical `PortKind` and `ClosCopy`/`ClosLin` stay strictly in `FP`,
     - **acyclicity and convex `Box`es** on every region (so `schedule` is total and never silently inlines a `Box`), and
     - **whole-continuation multiplicity checks** (under a `Multi` handler, every wire live across any handled op site *and* the handler environment must be copyable `TreeCopy`/`ClosCopy`; under an `Affine01` handler, any live linear resource requires an explicit `on_abort` cleanup graph).
   - Provide the canonical closed-floor projection **`strip_to_lin`** (stripping recoverable per-`Box` `Mode`/`PortKind` metadata on `Lin`/`Rev` graphs before canonical hashing/reflection so nested-`Box` hashes match Phase 1 bit-for-bit) and differential-test `lib/wire/eval.disp` (`Mode.Lin`/`Mode.Rev`) against the JS studio across all presets.
   - Add the **width-checked compiled combinator view (`lib/wire/comb.disp`)** — a free inductive series-parallel + permutation tree produced by topological level scheduling (`schedule : LinGraph -> Comb`) with explicit live-wire passthrough between levels:
     ```disp
     export Enum.new("Comb", Enum.fix({Self} => <
     	Id     : [Nat],
     	Perm   : [List(Nat)],
     	Seq    : [Self, Self],
     	Par    : [Self, Self],
     	Leaf, Unleaf, Pair, Unpair,
     	Switch : [Self, Self],
     	Loop   : [Self],
     	Box    : [Self],
     	Forget,
     >))
     ```
     Pair `Comb` with a structural width/bijection checker `check_comb : Comb -> Option(Pair(Nat, Nat))` (verifying every `Perm` is a bijection on `0..n-1` and every `Seq`/`Switch`/`Loop` matches exact wire widths), and thread per-wire `readyAt` timestamps through `comb_eval` (matching the DAG's `Span` so topological level barriers never inflate critical-path latency). Keeping flat `WireEdge` `Graph(Op)` as the working IR avoids `Seq`/`Par`/`Swap` coherence noise in e-graphs and hashing, while `Comb` gives Lean 4 / Rocq 9 a free inductive type with zero dangling-wire boilerplate.
   - Add the reflective dialect & mode-lowering library **`lib/wire/eff.disp`**:
     ```disp
     export Enum.new("HandlerMult", < Tail1, Affine01, Multi >)
     export Enum.new("EffLaw", < PureTotal, PurePartial, PureCache, OrderedEffect >)

     export Record.poly("OpSpec", {Op, BaseOp} => {
     	max_mult     : Op -> HandlerMult,
     	base_law     : Op -> EffLaw,
     	in_kinds     : Op -> List(PortKind),
     	out_kinds    : Op -> List(PortKind),
     	region_sigs  : Op -> List(Pair(List(PortKind), List(PortKind))),
     	default_impl : Op -> Option(List(Graph(BaseOp)) -> Graph(BaseOp)),
     })
     ```
     Require a well-founded dialect stratification order (`BaseOp < Op`), checked signature agreement on every `default_impl` template (splicing lowered child regions matching `region_sigs` into a `Graph(BaseOp)` matching `in_kinds`/`out_kinds`), and **checked instantiated effect laws**: an op instance's effective `EffLaw` is computed by joining its verified `base_law` (proved from `default_impl` for definable ops, or discharged as a handler contract for abstract ops) with the summarized `EffLaw`s of all its undischarged child regions. Cleanly separate **definable ops** (`Some`) from **abstract effects** (`None`). Implement `peel_tail1` (evidence passing / lazy substitution with zero CPS), `peel_cps` (scoped `Done | Yield(tag, payload, saved)` lowering for `Affine01`/`Multi` handlers with whole-continuation/handler-env checking and `on_abort` cleanup), **partial** `lower_eff_to_lin : EffGraph(Op) -> Result(LinGraph, ResidualAbstractOp)` (succeeding once all abstract ops are discharged/lifted to the outer coroutine boundary and `MemBuf`/`CodeSlot` lowered explicitly, while each hardware target declares its accepted residual dialects: x86 accepts `CpuOp + MemOp`, GPU accepts `GpuOp + MemOp`, closed floor accepts `Empty`), and **partial** `lower_lin_to_rev` (Bennett compute-copy-uncompute on terminating, fixed-shape finite `Lin` graphs `f`, producing the total finite bijection `(in, out_reg) -> (in, out_reg XOR f(in))` over arbitrary output registers with bounded scratch ancillas restored to `Leaf`s — callers supply `out_reg = 0` as the blank-initialization precondition to obtain `(in, f(in))`).
2. **Fast hash-consed Rust `Graph` evaluator (in `boot/disp-boot/`):**
   - Represent pure binary-tree wire values (`TreeCopy`/`TreeLin`) as interned `u32` handles in a 2-shape (`Leaf | Fork`) hash-consed arena (so `TreeCopy` fan-out in `Eff`/`FP` and `Box(copy_tree)` in `Lin` are both $O(1)$).
   - Implement O(1) verified fast paths keyed by canonical `Op` tag (in `Eff`/`FP`) or canonical `Box` hash (in `Lin`/`Rev`) for:
     - `Box(copy_tree)` (O(1) handle copy while optionally recording logical tree-size work in profile mode; canonicalize `copyNat`/`dupNat`/`copy_bit` presets through this one shared `Box` hash so overrides actually fire),
     - `Box(tree_eq)` / `Box(tree_hash)` (O(1) interned handle equality & structural hash — enabling $O(1)$ key lookups for in-graph memoization transforms),
     - `exec(m)` / `Box(catalytic_exec)` (validating `CodePkg` signature/dialect on entry, caching compiled artifacts globally by full semantic context `(code_hash, mode, dialect_id, handler_impl_hash, repr_abi_hash)`, keeping logical `CodePkg` immutable on output, and billing per-slot `configBits` on misses),
     - `MemOp.Load` / `MemOp.Store` (and closed-floor `Box(mem_load)` / `Box(mem_store)`) backed by reference-counted copy-on-write `u64[]` buffers whose refcount tracks **every** live reference (active registers, memo tables, saved coroutine frames, and snapshots — mutating in place *only* when total refcount `== 1`). Because `MemBuf` cannot enter `Pair`/`Unpair`/`Switch`/`Box(Lin)`, opaque handles can never be aliased through arena trees; any explicit `Eff → Lin` lowering converts them via `MemOp.to_trie` (or lazy trie materialization).
   - Add `(box_hash, input_handles) -> output_handles` memoization (mirroring `boot/disp-boot/src/memo.rs`, gated strictly on `PureTotal` / safe `PurePartial` boxes without mutating pinned `MemBuf`s).

**Pass when:** The Rust `Graph` evaluator matches both the JS simulator and `lib/wire/eval.disp` bit-for-bit on all `Lin`/`Rev` presets (including exact logical `Work`, `Span`, `configBits`, and split config/payload `erasedBits` in profiled mode), `check_mode` validates all 4 modes and rejects handle smuggling into `Pair`, non-convex `Box`es, cyclic regions, unsequenced `OrderedEffect`s, and `Multi`/`Affine01` linear-capture violations, `schedule : LinGraph -> Comb` + `check_comb` + `comb_eval` agrees bit-for-bit with `eval` (including `Span`), `lib/wire/eff.disp` lowers `FP → Eff → Lin` cleanly on test dialects (rejecting residual abstract ops on `Eff → Lin`), and the Rust evaluator matches or beats `disp-boot`'s straight Tree Calculus reducer (`--strict-kernel`, while tracking any gap vs. x86-morphism mode) on arithmetic, list/tree traversal, and interpreter benchmarks.

---

### Phase 3 — Compiling Disp to Multimodal Wire-Tree IR & Compositional Proofs (`VDC` + `x86` + `GPU`)
**Goal:** Make `Graph(Op)` Disp's real mid-level compiler IR, replacing ad-hoc first-order lowering (`lib/x86/fo_x86.disp`) and unifying CPU, GPU, and reversible targets under composable refinement proofs without forcing CPU/GPU code through strict `Lin` linearity.

1. **Direct Disp → `Graph(FP)` → `Graph(Eff)` compiler (`lib/wire/compile.disp`):**
   - Lower directly from Disp's desugared AST (skipping `S`/`K`/`I` bracket abstraction in [lib/frontend/bracket.disp](lib/frontend/bracket.disp) / [lib/frontend/cir.disp](lib/frontend/cir.disp)) into `Graph(FP)` with `Lambda`/`Apply` and algebraic effect ops (`CpuOp + MemOp + MetaOp + LinearIO`), then lower **`FP → Eff`** via lazy multi-level lowering—keeping pure wires `TreeCopy` and resource/code-slot wires linear (`MemBuf`, `CodeSlot`, `ResToken`) so CPU/GPU optimization never pays `copy_tree`/`Forget` bookkeeping while `OrderedEffect` ops remain explicitly sequenced.
   - **3-shape ↔ 2-shape & intensionality boundary:** gate wire-tree lowering on non-intensional code (using `Cap.Intensional` and `Tree`/`Any` separation) bridged by an explicit VDC vertical encoding arrow `Tree3 <-> Tree2`, leaving code that inspects function syntax via `triage` on the Tree Calculus path.
   - **Effect & linearity elaboration (`FP → Eff`):** compile `Tail1` handlers via **evidence passing** (threading handler tuples on `TreeCopy`/`ResToken` wires, specialized away at compile/JIT time), reserve scoped `peel_cps` for `Affine01`/`Multi` handlers (enforcing whole-continuation linearity and `on_abort` cleanup), and defer `TreeCopy → Box(copy_tree)/Forget` materialization strictly to the optional partial `Eff → Lin` pass (for bit-level specs, erasure accounting, or reversible targets).
   - **Strict-dataflow preservation of laziness:** compile `if`, `&&`, `||`, and `delayed` thunks into `Switch` arms or explicit `(CodePkg(Eff), env_tree)` closures so discarded branches never execute (preserving Disp's `K`-discard termination domain).
   - **Defunctionalization:** compile static `Lambda`/`Apply` calls to direct `Box` nodes; compile escaping `ClosCopy` closures to `(CodePkg(Eff), copy_env)` + `exec` and escaping `ClosLin` closures to linear `(CodeSlot(Eff), lin_env)` pairs (or reject escaping `ClosLin` across non-linear boundaries), ensuring no linear capture ever leaks into a copyable closure.
2. **Virtual Double Category proof shell (`lib/presheaf/vdc.disp` + `lib/wire/vdc.disp`):**
   - Implement the two-layer split (superseding `lib/ir/` in [archive/research/RVSDG_VDC_PLAN.md](archive/research/RVSDG_VDC_PLAN.md)): fast unindexed passes on flat `Graph(Op)` paired with kernel-checked Disp predicate types (`check_mode`) and VDC simulation 2-cells (`RelVDC`):
     - Vertical composition of intra-mode and inter-mode passes (`FP → Eff ; opt ; lower_x86` or `Eff → Lin → Rev`),
     - **Generic graph congruence & substitution meta-theorem** (proved once in `lib/wire/vdc.disp`): lifts per-op/per-node 2-cells compositionally through DAG wiring, `Switch`, `Loop` (step-indexed divergence preservation), `Box`, `MemBuf`/`MaskPCM` framing, and `ResToken` ordering—this is the explicit bridge that lets one cached per-op square (`target_handler(op)` simulates `default_impl(op)`) certify lowering an entire `Graph(Op)`,
     - Cartesian restrictions framing disjoint `MemBuf` wires via [lib/presheaf/pcm.disp](lib/presheaf/pcm.disp) (`MaskPCM`), so `TokSplit`/`TokJoin` trap on overlap and commute cleanly on disjoint masks.
3. **Verified hardware handlers & Tier 0→2 continuous JIT (`Graph(Eff)` → x86-64 & GPU SPIR-V):**
   - Lower fixed-shape `Graph(Eff)` regions (`CpuOp + MemOp` over `BitsN`, `U64`, `StaticPair`, `MemBuf`) directly from `Eff` to `lib/x86/` via a typed x86 handler with a **spill-safe register allocator** (live-interval `last_uses`, balanced `[RSP + slot*8]` frames or explicit `Result.Err("reg_exhausted")`, never silently aliasing a reserved register). Verify in explicitly composed `RelVDC` steps: (a) a dedicated **`Graph(Eff) → XPseudo` lowering validator (`lib/wire/verify_x86.disp`)** proving structured control flow, spill frames, and ABI encoding against `Graph(Eff)` semantics, vertically composed with (b) `x86_verify_pseudo_standalone` ([lib/x86/verify.disp](lib/x86/verify.disp)) for `XPseudo → XPseudo` peepholes, and (c) either a decode round-trip check (`x86_verify_emit`) over final emitted bytes or an explicit TCB boundary declaring `lib/x86/emit.disp` + `boot/disp-boot/src/morphism.rs` trusted until `x86_verify_emit` lands.
   - Attach **Tier 0→2 continuous JIT** to private `exec` compilation slots (keyed by full semantic context `(code_hash, mode, dialect_id, handler_impl_hash, repr_abi_hash)`, never mutating logical `CodePkg`): cold slots run in the Tier 0 Rust interpreter ($T_{\mathrm{ready}} \approx 0$); hot slots run Tier 1 **static `Tail1` handler/evidence specialization** (`specialize(handler, cfg)`, expanding to general Futamura partial evaluation only on profiled reflective hotspots) and Tier 2 verified x86 lowering—every promotion certified by cached per-op VDC squares + `verify_x86.disp`.
   - Lower GPU-eligible `Graph(Eff)` regions (`GpuOp + MemOp`) directly to `lib/gpu/`, verified by a dedicated **`Graph(Eff) → GPU IR` lowering validator (`lib/wire/verify_gpu.disp`)** vertically composed with `lib/gpu/proofs.disp` in `RelVDC` (with `lib/gpu/spirv.disp` byte emission and the Vulkan runtime explicitly declared in the GPU TCB), and executed via reproducible Vulkan harnesses on both DGX Sparks.
   - Lower terminating, fixed-shape reversible subgraphs via `Eff → Lin → Rev` (`RevOp`, with Bennett `(in, out_reg) -> (in, out_reg XOR f(in))`) optionally to the 2D reconfigurable cell model ([research/SIGNAL_FABRIC.md](research/SIGNAL_FABRIC.md)) for energy/area estimation.

**Pass when:** Real Disp workloads — starting with unsigned 32-bit array reduction, `lib/stage/` kernels, and `lib/frontend/parse.disp` — compile `Disp → Graph(FP) → Graph(Eff) → verified x86-64` (plus SPIR-V on GPU targets), run faster than `disp-boot` Tree Calculus, and emit one composed `RelVDC` certificate verified by `core/kernel.disp` down to `XPseudo` (plus `x86_verify_emit` or documented emitter TCB) and GPU IR (`verify_gpu.disp` + `lib/gpu/proofs.disp`).

---

### Phase 4 — Verified Compositional Optimization & IR-Space Search Over `Graph(Op)`
**Goal:** Move Disp's optimization flywheel ([lib/search/](lib/search/), [lib/flywheel/](lib/flywheel/)) onto multimodal `Graph(Eff)` (and optional `Lin`/`Rev` subgraphs), searching over **IR dialect rows, handler chains, and layouts** where every rewrite is compositional, valid by construction, and scored on real hardware.

1. **Structured rewrite & dialect-search families (every rule emits a cached VDC 2-cell):**
   - **Dialect lifting, peeling & acyclic e-graphs** ([lib/search/egraph.disp](lib/search/egraph.disp), [lib/search/linmem.disp](lib/search/linmem.disp)): run algebraic e-graphs natively at `Mode.Eff` (on `CpuOp`, `GpuOp`, `DiffOp` with Cartesian `TreeCopy` pure wires — zero `copy_tree`/`Forget` clutter), strictly gated by verified instantiated `EffLaw`s (DCE and LICM require `PureTotal` or total `PureCache` ops, since joining `PureCache ⊔ PurePartial = PurePartial` retains partiality; CSE requires `PureTotal`/`PurePartial` under domination; `OrderedEffect` nodes respect their `ResToken`/`MemBuf` chain). Lift loops into higher dialect ops (`GpuOp.ParReduce`, `CpuOp.SimdVec4`, reverse-mode `DiffOp` pullbacks), fold `Switch`, apply `Eff → Lin → Rev` (Bennett `(in, out_reg) -> (in, out_reg XOR f(in))`) only on terminating fixed-shape reversible fragments, and pick the lowest-loss peeler + target handler chain.
   - **Representation transport** ([lib/search/repr_transport.disp](lib/search/repr_transport.disp)): automatically swapping unary `Nat` ↔ balanced `U64`, linked lists ↔ linear-RAM arrays, or AoS ↔ SoA layouts via tight vertical encoding arrows in the VDC across `Op`/`Box` boundaries.
   - **Memoization as a verified graph transformation (`MemoOp` + `T_memo` + inline caching):** rather than relying only on one hardcoded global runtime table, treat memoization itself as a family of composable `Graph(Eff) -> Graph(Eff)` rewrites gated on `PureTotal` (or termination-preserving `PurePartial`) subgraphs and certified by **one reusable VDC 2-cell** (for any pure `f` and any bounded cache layout/eviction policy maintaining `forall (k, v) in cache, v == f(k)`, projecting away the cache wire simulates `f`):
     - *Data-wire memoization (`T_memo` + open-recursion `Loop` rewrite):* wrap chosen `Box(f)` subgraphs (and recursive `Loop` call-stack frames) with a **`PureCache` effect** (`MemoOp`, whose VDC projection law makes split, merge, and drop of the cache wire sound without serializing `Span`; total cache operations and `PureTotal`-wrapped calls allow unconditional DCE/LICM, whereas `PureCache ⊔ PurePartial` retains `PurePartial` so DCE/LICM remain forbidden unless `f` is proved terminating); key lookups stay $O(1)$ via fixed-width words or arena-backed `Box(tree_hash)`/`Box(tree_eq)`, and representation transport (`HashMap -> ring buffer / flat array`) automatically derives bottom-up dynamic programming.
     - *Code-rewriting memoization (private inline caching):* on hot misses inside an `exec` slot, update the slot's **private compiled artifact** with a specialized `Switch` prefix (`x == x0 => y0`)—never mutating the observable logical `CodePkg`—when high reuse horizon `H` amortizes `configBits`, unifying runtime memoization, inline caches, and Tier 1 specialization.
     - *Static memoization:* CSE / acyclic e-graph deduplication (space), LICM (time), and small-domain tabulation (`Bits8 -> Bits8` lookup arrays), all competing under the same `S/B/H` loss $L$ and explicit eviction accounting (`Forget` on `Lin`).
   - **Specialization, space-time rewrites & Tier 3 async JIT:** partial evaluation (`specialize(cfg, env)` turning constant evidence/env wires into one-time `Box` config), loop unrolling / vectorization, and Tier 3 asynchronous background optimization hot-swapped into live `exec` slots via double-buffering when `Span` dominates `area`.
2. **Multi-fidelity scoring & verification funnel:**
   - **Stage 1 (cheap proxy):** static/profiled `Work`, `Span`, `configBits`, `erasedBits`, `area`.
   - **Stage 2 (calibrated simulator):** `lib/x86/sim.disp` out-of-order CPU model and `research/signal-fabric/` fabric model (recalibrated whenever rank disagrees with silicon).
   - **Stage 3 (differential filter + fast proof validation):** fast property/fuzz check discards bad candidates in milliseconds; survivors validate via **rule-trace replay of pre-proved VDC 2-cells + translation validation** checked by `core/kernel.disp` (never proving whole search passes globally).
   - **Stage 4 (real silicon measurement):** alternating paired timings (`RDPRU`/`RDTSCP` on x86, persistent-device Vulkan timestamps on both DGX Sparks), charging discovery and compile time into $L$.
3. **Interruptible, replayable, two-Spark distributed search:**
   - Make search step-bounded and resumable from an explicit frontier ([lib/search/trial.disp](lib/search/trial.disp), [lib/search/scorer.disp](lib/search/scorer.disp)).
   - Run the same content-addressed Disp worker on both DGX Sparks using typed content hashes, resource leases, deterministic decision logs, and local target measurement (carrying forward the distributed protocol and recovery checks from the previous plan).

**Pass when:** On fresh held-out benchmarks (`u32` reduction, [bench/games](bench/games), `lib/stage/` kernels, and Disp compiler sub-passes) under equal **S/B/H** budgets, the wire-tree optimizer beats the baseline compiler and handwritten controls where profitable (and cleanly returns the incumbent when doing nothing wins), with 100% kernel-verified promotions and full offline replay.

---

### Phase 5 — Composable Effect-Handler Type Theories & Spec-Driven Synthesis
**Goal:** Go from *optimizing* a given reference program to *synthesizing* a verified, fast program directly from a formal specification ([GOALS.md](GOALS.md), [TYPE_SYSTEM_GOALS.md](TYPE_SYSTEM_GOALS.md)) — preserving and generalizing Disp's composable algebraic-effect type-theory architecture ([core/kernel.disp](core/kernel.disp), [core/power_kernels.disp](core/power_kernels.disp)) over `Graph(Op)`.

1. **Composable type-theory handler tower over `Graph(Op)` (`lib/wire/sym_eval.disp`):**
   - **Core trusted proof-effect row (`CoreProofOp`):** mirror [core/kernel.disp](core/kernel.disp) (`PureOp + PiOp + UnivOp + IndOp + WOp + TreeRecOp + WRecOp + IntensionalOp` + optional [core/power_kernels.disp](core/power_kernels.disp) tiers) as passive proof trees walked by composable handlers (`H_PURE`..`H_INTENSIONAL`), implementing [TYPE_SYSTEM_GOALS.md](TYPE_SYSTEM_GOALS.md) on wire-tree graphs (unknown wires `VSym`, `Switch` splitting, step-indexed partial-correctness induction on `Loop` for partial specs, plus explicit well-founded subterm decrease or bounded-step termination proofs whenever a spec requires totality, memoized `Box`/`Op` cuts, and `Pi` elimination at `exec`).
   - **Derived type-theory effect rows (untrusted until peeled or proved sound):** encode `LinearOp` (strict/affine/graded/Bennett usage), `RefinementOp` (liquid subtyping / LIA), `CubicalOp` (`Path`/`Coe`/`Ua` transport), `SepOp` (`MaskPCM` framing), and `StlcOp` ($O(n)$ checking) as `Effect.idx` rows whose `default_impl` peels into `CoreProofOp` certificates (or carries a one-time soundness theorem justifying a fast direct handler).
   - **Kernel decoupling & full soundness obligations:** keep `core/kernel.disp` on Tree Calculus (preserving ~19k lines of Lean 4 / Rocq 9 soundness proofs) while treating `Graph(Op)` as the mid-level compiler/optimizer/synthesis IR. Compile the wire-tree checker's hot path to a verified native morphism (Tier 2) and benchmark it head-to-head against [core/kernel.disp](core/kernel.disp) + [core/sym_machine.disp](core/sym_machine.disp); only migrate the root kernel off Tree Calculus if the wire-tree checker wins decisively on speed, memory, and proof simplicity **and** passes equivalent external soundness verification in Lean 4 / Rocq 9 covering *both* the closed floor (metatheory and `dagger` on `Comb` + total `schedule : LinGraph -> Comb` bridge + standalone black-box `catalytic_exec` adequacy) **and** the `FP`/`Eff` proof-handler layer (`FP → Eff → Lin` peeling soundness or direct Lean/Rocq mechanization of `FP` `CoreProofOp` handlers).
2. **Unified `SpecOp` (Refuter / Symbolic Checker / CEGIS Synthesizer):**
   - Define `SpecOp` (`Assume(pred)`, `Assert(pred)`, `SymFresh`, `Hole(in_pred, out_pred)`) with `max_mult = Multi` so one partial `Graph(SpecOp + ...)` at `Mode.FP` runs directly under **three handlers** with distinct checked `HandlerMult` contracts:
     1. **Proposer + CEGIS handler (`HandlerMult.Multi` — `TreeCopy`-only live frame):** fills typed `Hole`s via bottom-up enumeration over the `Op`/`Box` library, type-directed sketching, e-graph rewriting, and optional metered/logged external LLM proposals.
     2. **Concrete refuter handler (`HandlerMult.Affine01` — explicit `on_abort` cleanup on any linear resource):** runs the fast concrete evaluator on accumulated counterexample inputs, aborting on `Assert(false)` in microseconds.
     3. **Symbolic checker handler (`HandlerMult.Multi` — `TreeCopy`-only live frame):** splits on `Switch` with `Assume`, invokes `CoreProofOp` and derived theory handlers to prove the survivor for *all* inputs (requiring an explicit termination measure or step bound for total specs, or extracting a new concrete counterexample input to tighten step 2!).
     4. Feed verified solutions straight into the **Phase 4 hardware optimizer** to minimize $L$ for the target machine.
   - Always run a paired **zero-LLM evaluation** alongside any LLM-seeded run so pure symbolic search progress is measured honestly.

**Pass when:** Given only formal specifications (type predicates + refuters, no reference implementations) across a held-out suite of arithmetic, data-structure, bit-twiddling, and parser/transformer tasks, the synthesizer produces kernel-verified, hardware-scored `Graph`s (and lowered x86/GPU `Box`es) with 100% soundness and strictly higher solve rate than brute-force search at equal budgets.

---

### Phase 6 — Full Self-Improving Synthesis (Closing the Reflective Loop Safely)
**Goal:** Let the synthesizer/optimizer inspect, rewrite, compress, and upgrade *its own* search, scoring, and proof components inside the same verified calculus ([GOALS.md](GOALS.md)).

1. **Make the optimizer itself a collection of `Graph(FP/Eff)` components in linear `exec` slots:**
   - Express the **editable tower** as content-addressed `Code(FP)` / `Code(Eff)` graphs: candidate proposers, rewrite-rule miners, proof tactics, cost/latency predictors, search schedulers, and library extractors (generalizing [lib/flywheel/meta_outer.disp](lib/flywheel/meta_outer.disp)). Lower-layer targets (`Code(Eff)` for x86/GPU, `Code(Lin)`/`Code(Rev)` for bit-exact or reversible hardware) are modified **cross-layer** by `FP`/`Eff` passes and promoted with VDC 2-cells, collapsing interpreter towers at compile/JIT time rather than interpreting inside low layers.
   - Keep the **trusted floor strictly outside the editable `Graph`**: the verification kernel, external loss function, hardware timing harness, budget enforcer, and held-out exam streams cannot be edited by any successor. Policy/heuristic swaps never bypass the external judge.
2. **Idle practice, `Op`/`Box` library compression & theory/dialect discovery (between requests):**
   - When developer queues are empty (within an idle compute budget), mine recurring winning subgraphs into new content-addressed `Box` abstractions and **new derived `Op` definitions** — both custom IR ops/kernels (with verified x86/SPIR-V handlers) and fast derived type-theory decision procedures / tactics (whose `default_impl` peels into `CoreProofOp` or carries a kernel-checked soundness proof) — discover and verify new algebraic rewrite rules, and calibrate cost predictors where simulator rank disagrees with real silicon.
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
| **Wire-tree Rust evaluator is slower than Tree Calculus** (due to literal linear copying/dropping) | Phase 2 | Keep pure wires `TreeCopy` in `FP`/`Eff` (zero `copy_tree`/`Forget` bloat on CPU/GPU) + hash-consed 2-shape arena + O(1) `Box(copy_tree)`/`Box(tree_eq)` overrides in `Lin` + `EffLaw`-gated `(box_hash, inputs)` memoization; must beat or match `disp-boot` before starting Phase 3. |
| **Higher-order closures or reflective handlers pay interpreter / CPS overhead** | Phase 3–5 | Defunctionalize static calls to `Box`, use **evidence passing** (zero CPS) for all `Tail1` handlers, restrict `peel_cps` to local `Affine01`/`Multi` `FP` regions, and run **Tier 0→2 continuous JIT** (starting with static handler/evidence specialization, keyed by full semantic context, leaving logical `CodePkg` immutable) on hot `exec` slots. |
| **Resource opacity, closure capture, `Multi`/`Affine01` linear capture, or `MemBuf` CoW breaks** | Phase 2–5 | Explicit `PortKind` (`TreeCopy | TreeLin | ClosCopy | ClosLin | MemBuf | CodeSlot | ResToken`) checked by `check_mode`: opaque handles and closures cannot enter `Pair`/`Unpair`/`Switch`/`Box(Lin)`, `ClosCopy` forbids linear captures, whole live-across-suspension frames & handler envs are checked (`TreeCopy`/`ClosCopy`-only for `Multi`; `on_abort` cleanup for `Affine01`), instantiated `EffLaw`s are checked over handlers + child regions, `OrderedEffect` ops require explicit `ResToken`/`MemBuf`, and CoW refcounts cover registers, memo tables, frames, and snapshots. |
| **VDC proof checking stalls the continuous JIT or leaves lowering gaps** | Phase 3–4 | Prove the generic `RelVDC` graph congruence/substitution theorem once in `lib/wire/vdc.disp`, cache per-op/per-rewrite 2-cells, pair dedicated `Graph(Eff) → XPseudo` (`lib/wire/verify_x86.disp`) and `Graph(Eff) → GPU IR` (`lib/wire/verify_gpu.disp`) lowering validators with `x86_verify_pseudo_standalone` / `lib/gpu/proofs.disp` plus `x86_verify_emit` (or explicit emitter TCB), and keep fuzzing ahead of proving. |
| **Lean 4 / Rocq 9 metatheory bogs down in flat `WireEdge` graph invariants** | Phase 5 | Keep `core/kernel.disp` on Tree Calculus until proven otherwise; enforce convex acyclic `Box`es in `check_mode`, prove closed-floor metatheory on width-checked `Comb` + total `schedule : LinGraph -> Comb` + black-box `catalytic_exec` adequacy, and add a separate soundness proof for `FP`/`Eff` `CoreProofOp` handlers before any root-kernel migration. |
| **Combinatorial synthesis stalls on non-trivial algorithms** | Phase 5 | Combine typed hole decomposition, bottom-up `Box` library compression, CEGIS counterexamples, and metered LLM seeding (verified identically, always compared against zero-LLM). |
| **Self-modification overfits to past tasks or bloats archive state** | Phase 6 | Enforce retained-state cap `S`, evaluate on single-use held-out streams with exact-answer recall tests, bill discovery/config work into $L$, and keep the judge immutable. |

---

## 5. Immediate Next Action

Start **Phase 1** directly on `main` in [research/linear-effect-wiring/](research/linear-effect-wiring/): add `Box(catalytic_exec)`, the verified Reconfigurable Tile override (with hierarchical slot reset, `configBits`, `maxDepth`, and propagated payload `Work`/`Span`/`erasedBits`), parallel `Span`, the 4 self-modification presets (`exec_map`, `exec_self_upgrade`, `exec_hot_swap`, `exec_adaptive_repl`), and live tile visualization — settling the 8-vs-9 `Switch`/`dagger` & stripped-`notes` encoding decisions before freezing the ADT. Baseline reproduction scripts for existing local flywheel experiments remain at [scripts/optimizer-study.py](scripts/optimizer-study.py) and [research/LIFETIME_OPTIMIZATION.md](research/LIFETIME_OPTIMIZATION.md).
