# Boxed Wire-Tree Calculus — Design Outline & Editor Architecture

Status: **Design exploration** (read alongside [RVSDG_VDC_PLAN.md](../archive/research/RVSDG_VDC_PLAN.md), [SUBSTRATE_GOALS.md](../SUBSTRATE_GOALS.md), [REVERSIBLE_PIPELINE.md](../archive/research/REVERSIBLE_PIPELINE.md), and [SIGNAL_FABRIC.md](SIGNAL_FABRIC.md); interactive studio at [linear-effect-wiring/index.html](linear-effect-wiring/index.html)).

---

## 1. The Goal (for a general PL audience)

Programming languages usually split into two incompatible worlds:

- **Foundational reflective calculi** (lambda calculus, combinators, tree calculus): tiny closed rules, clean metatheory, programs can inspect and interpret programs — but slow to execute, hostile to hardware, and blind to physical costs like copying, allocation, and erasure.
- **Universal compiler IRs** (LLVM, MLIR, [RVSDG](https://arxiv.org/pdf/1912.05036#page=7), [HUGR](https://arxiv.org/pdf/2510.11420#page=2)): fast, extensible across CPUs/GPUs/FPGAs — but non-reflective (optimizations live outside the IR in C++/Rust), non-reversible, and built around trusted primitive ops with no closed ground-truth semantics.

This document outlines a **Closed Boxed Wire-Tree Calculus**: a small, unparameterized, physically-analogous wiring calculus (just one closed ADT + one evolution function, like Tree Calculus) that aims to serve simultaneously as:

1. a closed foundation with a reversible subset and explicit accounting for discarded trees,
2. a self-reflective program-as-data format (supporting both inspection `out` and synthesis `in`), and
3. a fast, universal compiler IR where named/hardware operations are content-addressed **`Box` subgraphs** that backends intercept via verified refinement overrides (Disp's `.opt.disp` model).

The key design split is **where physics puts it**: *code at rest* is immutable, first-order, content-addressed graph data; *execution* streams linear values ("signals") through fixed port wiring rather than dynamically rewriting code nodes on every step.

---

## 2. Core Design (Closed Binary-Tree Wires + `Box`)

### 2.1 Wire values, linearity, and tree $\leftrightarrow$ hardware isomorphisms

Every wire carries a single **binary tree** (`Leaf | Fork(l, r)` — two shapes, no labels) and obeys **strict linearity**: every source port connects to exactly one destination port (an exact port bijection). Nothing is implicitly copied or dropped.

Why binary trees on wires instead of separate `Bit` / `Tuple` / `Sum` / `Mu` types?

- **Fixed-shape types (static hardware) are a 1-to-1 bijection with flat bits/registers:**
  - `Bit`: `Leaf <-> 0`, `Fork(Leaf, Leaf) <-> 1` (1 bit-wire).
  - `U64`: balanced depth-6 tree of 64 `Bit` leaves $\leftrightarrow$ 64 parallel wires / one 64-bit hardware register.
  - On any subgraph whose input/output predicates guarantee fixed shapes, every `Pair`/`Unpair` compiles away to pure static wire grouping — zero heap, zero allocation.
- **Unbounded data (`Nat`, `List`, `Graph`) is denotationally isomorphic to bitstreams:**
  - Every finite binary tree has a unique self-delimiting bitstring encoding (`Leaf -> 0`, `Fork(l, r) -> 1 ++ enc(l) ++ enc(r)`).
  - In pointer/arena RAM, `Pair`/`Unpair` stays $O(1)$ so reflection on whole `Graph` values is cheap, while static regions unbox to flat registers or silicon wires with the exact same semantics.
- **Wire types are predicates (`Tree -> Bool`)**, matching Disp's kernel types — no separate `WireTy` enum is needed in the execution core.

### 2.2 The closed ADT in Disp (zero `Op` parameter)

With tensor wiring isos (`Id`, `SwapPair`, `AssocPair`, `UnitPair`) erased into flat port edges (`WireEdge`), named definitions / hardware ops / `Eval` internalized as content-addressed `Box` subgraphs, and `Alloc0`/`InjL`/`Fold`/`SwapSum` collapsed into binary-tree wires, the entire core is **2 records + 1 closed 8-constructor enum**:

```disp
// Node 0 = region boundary (src 0:i = region input i, dst 0:j = region output j).
// Node 1..n = interior nodes (`nodes[k - 1]`).
// Linearity <=> `edges` is a bijection from all source ports to all destination ports.
// Boundary arities are completely determined by `edges`.

export Record.new("WireEdge", {
	src_node : Nat,
	src_port : Nat,
	dst_node : Nat,
	dst_port : Nat,
})

export Enum.new("Node", Enum.fix({Self} => <
	// 4 reversible binary-tree primitives
	Leaf,   // 0 -> 1 : spawn blank Leaf
	Unleaf, // 1 -> 0 : reclaim proven Leaf (partial inverse of Leaf)
	Pair,   // 2 -> 1 : (l, r) -> Fork(l, r)
	Unpair, // 1 -> 2 : Fork(l, r) -> (l, r) (partial inverse of Pair)

	// 3 subgraph combinators (each child region is `(List(Node), List(WireEdge))`)
	Switch : [List(Self), List(WireEdge), List(Self), List(WireEdge)], // inspect port 0: Leaf vs Fork(l, r)
	Loop   : [List(Self), List(WireEdge)],                             // port 0 = Leaf exits, Fork loops
	Box    : [List(Self), List(WireEdge)],                             // shared subgraph (= op / def / fast-path hook)

	// 1 explicit erasure primitive
	Forget, // 1 -> 0 : discard a tree and record its encoded length
>))

export Record.new("Graph", {
	nodes : List(Node),
	edges : List(WireEdge),
})
```

**How each constructor behaves:**

1. **`Leaf` / `Unleaf` & `Pair` / `Unpair`:** reversible tree constructors and assertions. `Unleaf` succeeds only on `Leaf`; `Unpair` succeeds only on `Fork(l, r)`.
2. **`Switch(leaf_nodes, leaf_edges, fork_nodes, fork_edges)`:** inspects port 0 (`x`) while passing the remaining `k` linear context wires into whichever arm runs:
   - If `x = Leaf`: consumes `Leaf`, runs the leaf arm on the `k` context wires.
   - If `x = Fork(l, r)`: unpacks `(l, r)`, runs the fork arm on `(l, r, ...k context wires)`.
   - *(Reversible as a partial isomorphism if both arms are recursively injective and produce pairwise-disjoint output shapes; see §2.5 for the 9-constructor shape-preserving variant if purely blind syntactic `dagger` is preferred.)*
3. **`Loop(body_nodes, body_edges)`:** enters `body` with `(Leaf, ...inputs)`. Whenever `body` outputs `(Fork(_, _), ...state)`, feeds it back into `body`; when `body` outputs `(Leaf, ...outputs)`, exits with `outputs`. If `body` is a partial isomorphism (zero `Forget` and recursively injective `Switch` arms with pairwise-disjoint output images), `Loop(body)` is a **partial isomorphism** on its halting domain and **`Loop(body)⁻¹ = Loop(body⁻¹)`** on terminating runs with zero runtime history tape (upgrading to a total finite bijection in `Mode.Rev` once port types are fixed-shape finite, loops are bounded/terminating, and both `g` and `dagger(g)` are total on their declared finite domains — equivalently `|Dom| == |Cod|` on total injective finite maps).
4. **`Box(sub_nodes, sub_edges)`:** semantically identical to splicing `sub` inline (`eval(Box(sub), xs) = eval(sub, xs)`), physically shared in $O(1)$ by content hash, and the exact boundary where compiler backends substitute native ops (`U64Add`, `SIMD`, flat-array `MemLoad`/`MemStore`, GPU kernels, JIT).
5. **`Forget`** discards its input. The studio counts the length of its preorder encoding, one bit for each Leaf or Fork. A bit encoded as a Leaf costs one encoded bit, while a Fork of two leaves costs three. This measure says nothing about the distribution of inputs, physical energy or how much information the outputs retain.

### 2.3 Concrete examples in Disp (`c_not` and `c_cnot`)

With `0 = Leaf` and `1 = Fork(Leaf, Leaf)`:

```disp
// c_not : 1 -> 1  (Leaf <-> Fork(Leaf, Leaf)) — reversible, no Forget or Swap primitive needed
let not_on_leaf_nodes := [Node.Leaf, Node.Leaf, Node.Pair]
let not_on_leaf_edges := [
	WireEdge.new(1, 0, 3, 0), WireEdge.new(2, 0, 3, 1), WireEdge.new(3, 0, 0, 0)
]
let not_on_fork_nodes := [Node.Unleaf, Node.Unleaf, Node.Leaf]
let not_on_fork_edges := [
	WireEdge.new(0, 0, 1, 0), WireEdge.new(0, 1, 2, 0), WireEdge.new(3, 0, 0, 0)
]
let c_not := Graph.new(
	[Node.Switch(not_on_leaf_nodes, not_on_leaf_edges, not_on_fork_nodes, not_on_fork_edges)],
	[WireEdge.new(0, 0, 1, 0), WireEdge.new(1, 0, 0, 0)])

// c_cnot : 2 -> 2  — invokes `c_not` via `Node.Box` (no external Op enum!)
let cnot_arm0_nodes := [Node.Leaf]
let cnot_arm0_edges := [WireEdge.new(1, 0, 0, 0), WireEdge.new(0, 0, 0, 1)]

let cnot_arm1_nodes := [Node.Pair, Node.Box(c_not.nodes, c_not.edges)]
let cnot_arm1_edges := [
	WireEdge.new(0, 0, 1, 0), WireEdge.new(0, 1, 1, 1), WireEdge.new(1, 0, 0, 0),
	WireEdge.new(0, 2, 2, 0), WireEdge.new(2, 0, 0, 1),
]
let c_cnot := Graph.new(
	[Node.Switch(cnot_arm0_nodes, cnot_arm0_edges, cnot_arm1_nodes, cnot_arm1_edges)],
	[WireEdge.new(0, 0, 1, 0), WireEdge.new(0, 1, 1, 1),
	 WireEdge.new(1, 0, 0, 0), WireEdge.new(1, 1, 0, 1)])
```

### 2.4 How every paradigm lives inside the closed ADT

| Capability | How it is encoded (zero extra primitives) |
|---|---|
| **Reversible logic (`CNOT`, `Toffoli`, reversible adders)** | When there are no `Forget` nodes and the evaluator can distinguish the two output constructors of each switch, `dagger` reverses wires and exchanges constructors with their inverses. |
| **Bennett copy & uncompute** | `CopyBit` = `Leaf` + `Box(c_cnot)` ([copy onto a blank, then uncompute](https://mathweb.ucsd.edu/~sbuss/CourseWeb/Math268_2013W/Bennett_Reversibiity.pdf#page=1)); `Box(compute) ; copy_out ; Box(dagger(compute))` runs with 0 `Forget`. |
| **Discard accounting** | The evaluator sums the encoded sizes of the trees it observes entering `Node.Forget`. |
| **Native CPU/GPU/FPGA ops** | Standard `Box(u64_add)`, `Box(u64_mul)`, `Box(mem_load)` whose bit-level subgraphs are their ground-truth specs. Backends swap recognized `Box` hashes for native instructions verified by `enc ; native == sub ; enc` (no untrusted axioms as in [MimIR](https://arxiv.org/pdf/2411.07443#page=4)). |
| **Linear RAM / mutable arrays** | A linear binary-trie tree wire passed through `Box(mem_load)` / `Box(mem_store)`; native backend backs the linear wire with an in-place flat `u64[]` array safely in $O(1)$. |
| **Self-reflection, higher-order closures & JIT** | A `Graph` is serialized as an ordinary binary tree on a wire; `Box(dagger)` and optimizers are ordinary `Graph -> Graph` circuits; `Box(self_interp)` executes dynamic `(graph_tree, input_tree)` pairs (including closures `(graph_tree, env_tree)`) purely inside the calculus, and a JIT intercepts `Box(self_interp)` by hash. |
| **External effects (`IO`, `Clock`, `Quantum`, `Analog`)** | Linear coroutine protocol at the outer boundary (same idea as [core/eff.disp](../core/eff.disp)): a closed `Graph` returns `Fork(Leaf, answer)` (`Done`) or `Fork(Fork(Leaf, req_tree), saved_state)` (`Yield`), and the host resumes it with `(reply_tree, saved_state)`. |

### 2.5 Tradeoffs & design choices

- **8 vs. 9 constructors for `dagger`:** Keeping `Switch` consume `Leaf`/`Fork` yields 8 constructors (no `Swap` needed for `Not`), at the cost that reversing `Switch` requires disjoint arm output shapes. Adding 1 constructor (`Swap`: flips `Leaf <-> Fork(Leaf, Leaf)`) and having `Switch` preserve port 0's constructor makes `dagger` 100% blind and syntactic on every `Forget`-free graph.
- **No primitive β-reduction:** Higher-order closures are explicit `(graph_tree, env_tree)` pairs run through `Box(self_interp)`. In return, code stays read-only and shared by hash — eliminating the 97% code-copying overhead measured in disp's reflective interaction nets ([DESIGN.md](../archive/research/linear-ic-net/nets/DESIGN.md)) and the ~2,800x energy cost of matter-rewriting lattices ([SIGNAL_FABRIC.md](SIGNAL_FABRIC.md)).
- **Unified multimodal `Graph(Op)` IR (`Rev ≤ Lin ≤ Eff ≤ FP`):** Keeping the 8-constructor `Lin`/`Rev` floor strictly closed does not require duplicating the graph ADT or forcing CPU/GPU codegen through universal `copy_tree`/`Forget` plumbing. One flat `Graph(Op)` record with a region `Mode` (`FP | Eff | Lin | Rev`), explicit **`PortKind`** (`TreeCopy | TreeLin | ClosCopy | ClosLin | MemBuf | CodeSlot(Mode) | ResToken(Nat)`), and one predicate validator `check_mode` unifies all four layers via functorial `Box` nesting (`Rev` inside `Lin` inside `Eff` inside `FP`) and composable `Op` dialects (`OpSpec` separating checked handler multiplicity `HandlerMult`, verified instantiated `EffLaw` ordering/purity laws, definable region-parameterized `default_impl = Some(...)` ops, and abstract `None` effects). CPU/GPU targets compile directly from `Eff` (`TreeCopy` pure wires + opaque linear `MemBuf`/`CodeSlot`/`ResToken` handles, `Tail1` evidence passing, zero `copy_tree`/`Forget` clutter), while partial `Eff → Lin → Rev` passes lower discharged graphs to the closed 8-constructor floor (`Graph(Empty)`, with `strip_to_lin` preserving bit-identical nested-`Box` hashes) for bit-exact specs, erasure accounting, and total finite reversible hardware bijections. See [OPTIMIZATION_PLAN.md](../OPTIMIZATION_PLAN.md) Phases 2–6.
- **Dual flat-`WireEdge` / `Comb` view (working IR vs. proof & compiled execution view):** Flat `WireEdge` `Graph(Op)` stays the default working IR ($O(\text{arity})$ wiring, zero `Seq`/`Par`/`Swap` coherence noise in e-graphs and content hashing, direct producer→consumer edges for fusion and visual editing), with `check_mode` enforcing acyclicity and convex `Box`es so topological level scheduling (`schedule : LinGraph -> Comb`) is total and emits a width-checked free inductive series-parallel + permutation tree (`Seq | Par | Perm | Id(n) | ...`, preserving per-wire `readyAt` `Span`) for compact execution (`catalytic_exec`) and clean structural induction in Lean 4 / Rocq 9 proofs (see [OPTIMIZATION_PLAN.md](../OPTIMIZATION_PLAN.md) Phases 2 and 5).
- **Memoization as a graph transformation (`MemoOp` / `T_memo` / inline caching):** Memoization need not be a single global runtime table; wrapping `PureTotal` (or termination-preserving `PurePartial`) `Box`es and recursive `Loop` frames in a semantically invisible `PureCache` effect `MemoOp` (whose projection law justifies cache split/merge/drop without serializing `Span`, and DCE/LICM on total cache ops while `PureCache ⊔ PurePartial` retains partiality), specializing private compiled `exec` artifacts with inline `Switch` prefixes on hot misses (never mutating logical `CodePkg`), and static CSE/LICM/tabulation all live inside `Graph(Eff) -> Graph(Eff)` rewrites certified by one reusable VDC soundness square and scored under the same `S/B/H` budget (see [OPTIMIZATION_PLAN.md](../OPTIMIZATION_PLAN.md) Phase 4).
- **Timed / racy concurrency:** Order-independent linear wiring guarantees determinism; hardware races enter only at the outer coroutine boundary.

---

## 3. Comparison: Tree Calculus in Disp vs. Boxed Wire-Tree Calculus

| | Tree Calculus (current Disp) | Boxed Wire-Tree Calculus |
|---|---|---|
| **Core ADT** | 1 shape (`Leaf`/`Stem`/`Fork` in [core/primitives.disp](../core/primitives.disp)) | 2-shape wire value (`Leaf`/`Fork`) + 8-ctor `Node` + `WireEdge` |
| **Evolution** | 3-rule `apply` + `Machine`/`MFrame` ([lib/machine.disp](../lib/machine.disp)) | 1 `eval(graph, inputs)` streaming trees through fixed port edges |
| **Code vs. data** | Identical (normal forms *are* runnable) | Separate (`Graph` is inert data; `Box(self_interp)` runs it) |
| **Copy / drop / heat** | Implicit in `S`/`K`; effects via `Eff` ([core/eff.disp](../core/eff.disp)) | Explicit (`Leaf`+`c_cnot` for copy, `Forget` for erasure) |
| **Hardware IRs** | Separate per target (`lib/x86/isa.disp`, `lib/gpu/ir.disp`, `lib/wasm/eval.disp`) or mid-level RVSDG ([RVSDG_VDC_PLAN.md](../archive/research/RVSDG_VDC_PLAN.md)) | Same closed `Graph`; backends intercept `Box` hashes |
| **Confluence under reflection** | Normal forms only; unguarded reflection on live terms [breaks confluence](https://arxiv.org/pdf/1512.03861#page=6) | Guaranteed (graphs-as-data are always inert) |

---

## 4. Prior Work

- **[HUGR](https://arxiv.org/pdf/2510.11420#page=2) (Quantinuum, 2025):** hierarchical linear-wire dataflow graph with `Conditional`, [`TailLoop`](https://arxiv.org/pdf/2510.11420#page=3), and open dialect extensions ([linear types built in unlike MLIR](https://arxiv.org/pdf/2510.11420#page=5)). No reflection, proofs, or closed base semantics.
- **[Open Hypergraphs](https://arxiv.org/pdf/2305.01041#page=1) (Wilson & Zanasi, 2023):** flat integer-array representation of string diagrams with linear sequential / logarithmic parallel composition.
- **[Diagrammatic Digital Circuits](https://arxiv.org/pdf/1703.10247#page=1) (Ghica, Jung & Lopez, 2017), [`TOF`](https://arxiv.org/pdf/1804.10360#page=1) (Cockett & Comfort, 2018), and [Information Effects / Π](https://web.archive.org/web/20161007070937id_/http://www.cs.indiana.edu/~sabry/papers/information-effects.pdf#page=1) (James & Sabry, POPL 2012):** reversible monoidal wiring calculi with explicit creation/erasure effects.
- **[Compiling to Categories](https://conal.net/papers/compiling-to-categories/compiling-to-categories.pdf#page=1) (Conal Elliott, 2017):** point-free categorical wiring interpreted across hardware circuits, autodiff, and intervals.
- **[MimIR](https://arxiv.org/pdf/2411.07443#page=1) (Leißa et al., 2024/POPL 2025):** pure type system graph IR with plugin `axioms` ([rewrites outside in C++](https://arxiv.org/pdf/2411.07443#page=3), [axioms carry no internal implementation](https://arxiv.org/pdf/2411.07443#page=4)).
- **[Interaction Combinators](https://web.archive.org/web/20130509130326id_/http://citeseerx.ist.psu.edu/viewdoc/download?doi=10.1.1.57.5761&rep=rep1&type=pdf#page=1) (Lafont, 1997) & Vine / IVM ([awesome-langs/vine.md](awesome-langs/vine.md)):** linear-by-default local net runtime with read-only `graft` definitions; no reflection or proofs.
- **Limits of pure local graph rewriting:** local pairwise rules cannot see graph cycles/sharing beyond tree unrollings ([Boldi & Vigna](https://vigna.di.unimi.it/ftp/papers/FibrationsOfGraphs.pdf#page=16); [Klavins, Ghrist & Lipsky](https://www2.math.upenn.edu/~ghrist/preprints/icra2004.pdf#page=3)), and no universal history-free reversible interaction net is known ([Salikhmetov](https://arxiv.org/pdf/1806.07275#page=4)).

---

## 5. Using the [studio](linear-effect-wiring/index.html)

### 5.1 A program on a wire

1. Load `copy_bit` and press **End**. With the default input, the circuit produces two ones.
2. Choose **Use graph → Invert**. This loads the current circuit and its example values into the inverter. The Reflection pane shows the input and a preview of the result. Step through the inverter to see how it constructs the inverse.
3. Open **After → Wire to interpreter**. The editor creates an ordinary graph with two boxes. It pauses just after the first box fires, with the inverse on the middle wire. Open the wire to inspect that value, drag its diagram to the shelf, or press **→** to run the interpreter.
4. Try **Inputs** with two zeros, then with a zero and a one. The inverse recovers the original bit for matching copies. For unequal copies the scratch bit reaches `Unleaf` as a fork and the assertion fails.

**Dagger** builds an inverse directly in the host. The two-box example performs the transformation and interpretation in the graph evaluator. Scrubbing backward replays recorded states. A run can have a trace even when the program has no inverse.

### 5.2 Building and editing

Turn on **Live** (**L**) and try `cnot` with both bits set. The target output is zero. Tap the control input to clear it and the target output becomes one. The camera and your selection stay put. Live recomputes the current circuit on each input or wiring edit. Each wire shows its last value during the run, even after another node consumed it. An incomplete circuit shows the pins that need wiring and clears its old results.

Choose **Repeat** beside Live to replay the steps in a loop. **Pause** stops motion. To inspect one instant, scrub or step through the timeline. This leaves Live and shows just the packets present at that step. The interactive I/O examples wait for replies between turns, so Live and Repeat are disabled there.

Choose **Add** (**N**) to search primitives and boxes. Each row shows the input and output counts. Enter chooses the first available result. You can also double-click empty space to place a node there. On a selected wire, Add connects the first input and output automatically. Uncheck **Insert on wire** to place a separate node. Deleting a node keeps the circuit’s boundary pins available for a replacement.

Use the wheel or spread two fingers over a box, switch arm or loop body. The same drawing stays under the pointer as the breadcrumbs change. Once inside, click a neighboring circuit to edit it directly. Zoom out to return to the parent. **Fit** frames the current circuit. During playback, zoom keeps the running circuit selected. Pause to change which circuit you edit.

On a phone, drag the background to pan. You can also double-tap a box to open it and use the back arrow to return. Tap **Select** to pick several nodes. Join pins with a drag or tap each in turn. A red pin also offers **Fix wire…**. Tap a wire and choose **Insert on wire** to add a box. Drag the timeline to scrub, or tap the speed button (**1×** by default) to change speed and stepping mode.

- Drag a primitive or a box from **Build** onto a wire to insert it. The preview shows whether any pins will still need wiring. Connecting an occupied pin replaces the old connection. Click a red pin to repair it.
- Select several nodes with Shift and press **B** to extract a box, or select one box and press **U** to inline it. The shelf groups boxes by structural hash. Names and display annotations do not affect that hash.
- Double-click also opens a child circuit. Its arguments come from the selected execution. An untaken branch starts with blank values. Changing a child input is a temporary experiment. Changing the child graph updates that occurrence in its parent. The shelf definition stays intact.
- An edit to one call leaves other calls to the same definition alone. In step mode the parent and its ancestors restart at step zero. Undo restores the previous graph and execution step. In Live mode the parent shows the new result when you return. To try this, load `copy_bit`, press **End** and zoom into the `fork` arm inside `cnot`. Connect the third input directly to the second output and delete the inverter. Return to the root and press **End**. The second output changes from one to zero.
- Choose a graph from an input pad or drag a preset, shelf box or Reflection diagram onto a compatible input. **Edit copy** opens a separate workspace. Use **Back** to return to the suspended run, **Use edited graph** to replace the original program input, or **Pin to shelf** to keep the result in this browser.
- **Code → Disp function** accepts a linear subset with calls, tuples, local bindings, tree construction and simple conditionals over wires. Each wire must be consumed once. The first parameter group supplies operations when needed. The editor checks `@bind` comments against the definitions in scope. **Copy full graph** includes nested definitions and annotations for pasting into **Graph.new** on another canvas.

A dot on **Code** marks an unfinished draft. The tab keeps a separate draft for each call, along with its bindings and text selection. Switch presets and look for **Draft** to resume. Unsaved copies appear in **Presets → Unfinished copies**. If the graph changes under a draft, review it before allowing the draft to replace the graph. **Discard edits** reloads the current circuit. Drafts last until you close or reload the page.

### 5.3 Reading the four views

| View | What the display means |
|---|---|
| Signal | Step through the recorded wire values. Enter a box to see its internal execution. |
| Heat | Count encoded bits discarded at executed `Forget` nodes. Native overrides hide their internal work. The separate `meta_heat_audit` program counts static sites, including untaken arms. |
| Hardware | Inspect inferred shapes and potential register layouts. A tested override can replace a box. The displayed match count covers only the inputs checked. |
| Reflection | Inspect programs carried by wires. A preview uses the precomputed result. A live wire shows the value at the selected step. |

The [preset library](linear-effect-wiring/presets/index.js) has 25 examples across reversible logic, scratch space, arithmetic, hardware, recursive trees, reflection and coroutine I/O. Try the four-bit adder in reverse, compare the two adders' depths, or resume the echo program from the **I/O** tab.

### 5.4 Implementation boundaries

The [evaluator](linear-effect-wiring/core/eval.js) records steps for the [canvas](linear-effect-wiring/ui/canvas.js). [Graph values](linear-effect-wiring/core/tree.js) use the same tree representation as other data. The [program controls](linear-effect-wiring/ui/programs.js) recover display labels on an inverse only after checking the result against the host inversion. The [function editor](linear-effect-wiring/core/surface.js) and [graph editor](linear-effect-wiring/core/disp_codec.js) both update the same graph.

The browser runs JavaScript. Full Disp module elaboration, proofs of override equivalence, machine-code generation and measured hardware costs remain open. The [core checks](linear-effect-wiring/check.mjs) exercise every preset, and the [browser scenarios](linear-effect-wiring/check_ui.mjs) cover authoring, playback and touch input.

### 5.5 Running the checks

Use Node 24 in [the studio directory](linear-effect-wiring/). Run `npm ci --ignore-scripts` and `npx --no-install playwright-core install --with-deps chromium --only-shell` on a fresh Ubuntu runner. Run `CHROMIUM_PATH=bundled npm test` to exercise the engine and the browser. On machines with system Chromium, `npm test` uses `chromium` on the path. An absolute `CHROMIUM_PATH` selects a specific executable. The browser suite starts its own loopback server on a free port and closes it on exit.

The [workflow](../.github/workflows/linear-effect-wiring.yml) runs for changes to the studio or workflow in pull requests and on pushes to main. It can also run manually.
