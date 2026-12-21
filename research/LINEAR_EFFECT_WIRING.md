# Linear Effect-Wiring Calculus — Design Outline & Notes

Status: **Design exploration** (read alongside [RVSDG_VDC_PLAN.md](RVSDG_VDC_PLAN.md), [SUBSTRATE_GOALS.md](../SUBSTRATE_GOALS.md), [REVERSIBLE_PIPELINE.md](REVERSIBLE_PIPELINE.md), and [SIGNAL_FABRIC.md](SIGNAL_FABRIC.md)).

---

## 1. The Goal (for a general PL audience)

Programming languages usually split into two incompatible worlds:

- **Foundational reflective calculi** (lambda calculus, combinators, tree calculus): tiny rules, clean metatheory, programs can inspect and interpret programs — but slow to execute, hostile to hardware, and blind to physical costs like copying, allocation, and erasure.
- **Universal compiler IRs** (LLVM, MLIR, [RVSDG](https://arxiv.org/pdf/1912.05036#page=7), [HUGR](https://arxiv.org/pdf/2510.11420#page=2)): fast, extensible across CPUs/GPUs/FPGAs — but non-reflective (optimizations live outside the IR in C++/Rust), non-reversible, and built around trusted primitive ops with no closed ground-truth semantics.

This document outlines a **Linear Effect-Wiring Calculus**: a small, physically-analogous wiring language that aims to serve simultaneously as:

1. a closed, reversible foundation with explicit erasure accounting,
2. a self-reflective program-as-data format (both inspection and construction), and
3. a fast, extensible universal compiler IR whose primitive operations are ordinary effect enums handled at the backend boundary.

The key design split is **where physics puts it**: *code at rest* is immutable, first-order, inspectable data referenced by ID; *execution* streams linear values ("signals") through fixed wiring rather than rewriting code nodes on every step.

---

## 2. Core Design

### 2.1 Linear wire types

Values travel along **linear wires**: by default, every wire is used **exactly once** (no implicit duplication, no implicit dropping). Types are generated from five constructors:

| Type | Meaning | Hardware intuition |
|---|---|---|
| `0` | Empty / unreachable | Dead branch |
| `1` | Unit (zero information) | Empty bundle (0 wires) |
| `A ⊗ B` | Pair (both `A` and `B`) | Two wire bundles side-by-side |
| `A ⊕ B` | Disjoint choice (`inl A` or `inr B`) | 1 tag bit + payload |
| `μX. F(X)` | Recursive data (strictly positive `F`) | Dynamically-sized tree/list (arena/heap) |

From these we define `Bit = 1 ⊕ 1` (`0 = inl ()`, `1 = inr ()`), `U64 = Bit^64`, lists, trees, and the type `Circuit` of programs themselves.

- **Static fragment (no `μ`):** every wire has a fixed bit-width and compiles straight to registers, SIMD lanes, or FPGA pins with zero heap allocation or GC.
- **Dynamic / reflective fragment (with `μ`):** represents unbounded data structures and whole circuits as ordinary values.

### 2.2 The 4-construct core

A circuit `c : A ──[Σ]──▶ B` maps an input wire `A` to an output wire `B` using operations from an effect enum `Σ`:

1. **Wiring (`Wire`, `WireInv`, `Seq`, `Par`):** sequential (`f ; g`) and parallel (`f ⊗ g`) composition plus structural isomorphisms (`id`, `swap⊗`, `swap⊕`, associativity, unit laws, distributivity `(A ⊕ B) ⊗ C ↔ (A ⊗ C) ⊕ (B ⊗ C)`, and `fold`/`unfold` for `μ`).
2. **Branching (`Switch(f, g)`):** given `f : A₁ ──[Σ]──▶ B₁` and `g : A₂ ──[Σ]──▶ B₂`, forms `Switch(f, g) : A₁ ⊕ A₂ ──[Σ]──▶ B₁ ⊕ B₂`. Runs only the matching arm and **preserves the branch tag** on output so branching never silently drops information.
3. **Iteration (`Loop(body)`):** given `body : A ⊕ S ──[Σ]──▶ B ⊕ S`, forms `Loop(body) : A ──[Σ]──▶ B`. Enters as `inl a`, feeds any `inr s` output back to `body`, and exits on `inl b`.
4. **Effect / operation call (`Op(tag)`):** invokes an operation `tag : A -> B` from the signature enum `Σ` (plus read-only `Call(id)` references into a program's definition table so sub-circuits are shared, never copied at runtime).

### 2.3 Why the empty signature (`Σ = ∅`) is already universal reversible logic

With **zero** primitive ops (`Op` uninhabited), wiring + `Switch` + `Loop` already express all reversible computation:

- **`Not : Bit -> Bit`** is `swap⊕ : 1 ⊕ 1 -> 1 ⊕ 1`.
- **`CNOT : Bit ⊗ Bit -> Bit ⊗ Bit`** is `dist ; Switch(id, id ⊗ swap⊕) ; dist⁻¹`. Nesting one more `Switch` gives the Toffoli gate, and therefore every finite reversible Boolean circuit.
- **Free syntactic inverse (`dagger`):** every wiring iso is invertible, `Switch(f, g)⁻¹ = Switch(f⁻¹, g⁻¹)`, and **`Loop(body)⁻¹ = Loop(body⁻¹)`**. Because `body : A ⊕ S ↔ B ⊕ S` is a bijection, running `body⁻¹` from `inl b` traces the exact same loop trajectory in reverse back to the unique `inl a` entry — zero runtime history tape required.

### 2.4 Every other paradigm is just an effect enum `Σ`

| Signature `Σ` | Ops added | What you get |
|---|---|---|
| `∅` | *(none)* | Strictly reversible, zero-ancilla, zero-garbage circuits (`dagger` always exists). |
| `AncillaOp` | `InjL`, `InjR`, `AssertL`, `AssertR` | **Bennett-reversible computing** ([copy onto a blank, then uncompute](https://mathweb.ucsd.edu/~sbuss/CourseWeb/Math268_2013W/Bennett_Reversibiity.pdf#page=1)) plus sum/inductive constructors (`Alloc0 = InjL : 1 -> Bit`, `CopyBit = (id ⊗ Alloc0) ; CNOT`, `Succ = InjR ; Fold`). Still zero heat/erasure. |
| `AncillaOp + ForgetOp` | `+ ForgetBit : Bit -> 1` | **Standard irreversible computation.** An ordinary `if/else` that discards its condition bit is `dist ; Switch(f, g) ; merge`, where `merge : D ⊕ D -> D` spends exactly one `ForgetBit`. Landauer heat is literally the count of `ForgetBit` firings. |
| `CpuOp` / `GpuOp` | `Pack64`, `Unpack64`, `U64Add`, `U64Mul`, `MemLoad`, `MemStore`, … | **Fast universal compiler IR.** Pure ops carry a default reference circuit lowered to `AncillaOp + ForgetOp` (or `∅`); the backend overrides them with native instructions. |
| `+ MetaOp` | `Eval` | **Self-reflective / staged / higher-order language.** `Eval` runs a `Circuit` value dynamically; closures are explicit pairs `(circuit_id, env)`. |
| `+ WorldOp` | `ReadIO`, `WriteIO`, `Clock`, `QubitGate`, `AnalogOp`, … | **Open boundary effects** with no pure lowering, handled only by the outer runtime or physical hardware. |

Checking whether a program fits a hardware target (e.g. fixed FPGA netlist, strictly reversible adiabatic tile, no dynamic allocation) reduces to checking which types (`TMu`?) and which enum tags (`ForgetBit`? `Eval`? `MemLoad`?) appear in its signature.

### 2.5 Handlers, encoding boundaries, and fast execution

Because every op is an enum variant, every compiler pass and execution strategy is a **handler**:

- **Lowering handler (`Σ_high -> Σ_low`):** expands pure ops using their reference `Circuit` definitions (e.g. `U64Add` -> bit-level adder).
- **Boundary / hardware handler (open end):** bypasses bit-level expansion and maps `CpuOp` / `GpuOp` directly to x86, ARM, SPIR-V, or Verilog. Packing 64 individual `Bit` wires into an opaque register `TOpaque("U64")` is just a `Pack64`/`Unpack64` representation boundary.
- **Verified override vs. untrusted axiom:** unlike [MimIR's uninterpreted axioms](https://arxiv.org/pdf/2411.07443#page=4), every pure op carries `Some(ref_circuit)` as its default handler so a fast backend override can be verified against it. Only external effects (`IO`, sensors, quantum measurement) carry `None`.
- **Fast without matter-rewriting:** code stays read-only in `Program.defs` and signals stream through fixed wiring, avoiding both the 97% code-copying overhead measured in disp's reflective interaction nets ([DESIGN.md](linear-ic-net/nets/DESIGN.md)) and the ~2,800x energy penalty of rewriting bit-agents on a lattice ([SIGNAL_FABRIC.md](SIGNAL_FABRIC.md)).

### 2.6 Reflection without broken confluence

Because a `Program(Op)` is an inert, first-order algebraic value (no live reduction inside it, no hidden binder cycles):

- **Both reading (`out`) and synthesis (`in`) work inside the calculus:** `dagger`, constant folders, dead-wire eliminators, cost counters, and lowering passes are ordinary functions `Program(Op1) -> Program(Op2)`.
- **Confluence is preserved:** inspecting a circuit value never races live evaluation (unlike unguarded intensional operators on lambda terms, which [break confluence](https://arxiv.org/pdf/1512.03861#page=6)).
- **`Eval` has a closed self-interpreter as its default handler:** over a uniform dynamic wire value `WVal`, a small `Loop`-based interpreter handles `Eval` inside the calculus (forwarding each inner `Op(tag)` to its own `Op(tag)` effect); a runtime can override `Eval` with a JIT compiler or fabric configurator checked against that interpreter.

---

## 3. Concrete Data Structures in Disp

Using Disp's existing polymorphic-recursive enums (`Enum.fix`), schema merging (`Enum.merge`), subset lifting (`Enum.prism`) from [lib/enum.disp](../lib/enum.disp), and polymorphic records (`Record.poly`) from [lib/record.disp](../lib/record.disp):

```disp
// 1. Linear wire types (no `TMu` => static hardware fragment; with `TMu` => dynamic/reflective)
export Enum.new("WireTy", Enum.fix({Self} => <
	TZero,
	TOne,
	TPair   : [Self, Self],
	TSum    : [Self, Self],
	TMu     : [Self],
	TVar    : [Nat],
	TOpaque : [Tree],   // packed boundary reprs, e.g. "U64", "Qubit"
>))

// 2. Pure reversible wiring isomorphisms (zero effects; always invertible)
export Enum.new("Iso", <
	Id,
	SwapPair, AssocPairL, AssocPairR, UnitPairL, UnitPairR,
	SwapSum,  AssocSumL,  AssocSumR,  UnitSumL,  UnitSumR,
	Distrib,  Factor,   // (A + B) * C <-> (A * C) + (B * C)
	Fold,     Unfold,   // F(mu X. F X) <-> mu X. F X
>)

// 3. The 4-construct circuit, parameterized by an op/effect enum `Op`
export Enum.new("Circuit", {Op} => Enum.fix({Self} => <
	Wire    : [Iso],
	WireInv : [Iso],         // explicit inverse of any wiring iso
	Seq     : [Self, Self],
	Par     : [Self, Self],
	Switch  : [Self, Self],  // (A1 + A2) -> (B1 + B2), keeps tag
	Loop    : [Self],        // body : (A + S) -> (B + S)  =>  A -> B
	Call    : [Nat],         // read-only ref into `Program.defs` (no code copying)
	Op      : [Op],          // effect / primitive op from `Op`
>))

// 4. Universal runtime wire value (used by the reference self-interpreter for `Eval`)
export Enum.new("WVal", Enum.fix({Self} => <
	VUnit,
	VPair   : [Self, Self],
	VInl    : [Self],
	VInr    : [Self],
	VOpaque : [Tree],   // boundary-packed value (e.g. U64 word)
>))

// 5. Layered op/effect enums (composed via `Enum.merge`, lifted via `Enum.prism`)
export Enum.new("AncillaOp", < InjL, InjR, AssertL, AssertR >)
export Enum.new("ForgetOp",  < ForgetBit >)
export Enum.new("MetaOp",    < Eval >)
export Enum.new("CpuOp",     < Pack64, Unpack64, U64Add, U64Mul, MemLoad, MemStore >)

// 6. Program, op specifications, and boundary handlers
export Record.new("Sig", {
	in_ty  : WireTy,
	out_ty : WireTy,
})

export Record.poly("Program", {Op} => {
	defs  : List(Circuit(Op)),
	entry : Nat,
	sig   : Sig,
})

// Pure ops carry `Some(ref_circuit)` in a lower op set; true external effects carry `None`
export Record.poly("OpSpec", {Op, BaseOp} => {
	sig          : Op -> Sig,
	default_impl : Op -> Option(Circuit(BaseOp)),
})

export Record.poly("OpHandler", {Op, Res} => {
	run_op : Op -> WVal -> Res,
})
```

### Example programs (compared to Tree Calculus in Disp)

With `Bit = TSum(TOne, TOne)` (`0 = inl ()`, `1 = inr ()`) and `Nat = TMu(TSum(TOne, TVar(0)))`:

```disp
// --- Pure reversible (`Op = Empty`, zero ops) ---
let c_not := Circuit.Wire(Iso.SwapSum)

// CNOT : (Bit, Bit) -> (Bit, Bit) — self-inverse
let c_cnot :=
	Circuit.Seq(Circuit.Wire(Iso.Distrib),
	Circuit.Seq(Circuit.Switch(Circuit.Wire(Iso.Id), Circuit.Par(Circuit.Wire(Iso.Id), Circuit.Wire(Iso.SwapSum))),
	            Circuit.Wire(Iso.Factor)))

// --- Irreversible merge & branch (`Op = ForgetOp`) ---
// merge : (A + A) -> A — explicitly spends 1 ForgetBit on the discarded tag
let merge :=
	Circuit.Seq(Circuit.Switch(Circuit.WireInv(Iso.UnitPairL), Circuit.WireInv(Iso.UnitPairL)),
	Circuit.Seq(Circuit.Wire(Iso.Factor),
	Circuit.Seq(Circuit.Par(Circuit.Op(ForgetOp.ForgetBit), Circuit.Wire(Iso.Id)),
	            Circuit.Wire(Iso.UnitPairL))))

// if_bit(on_false, on_true) : (Bit, C) -> D — linear in C, forgets only the 1-bit condition
let if_bit := {on_false, on_true} =>
	Circuit.Seq(Circuit.Wire(Iso.Distrib),
	Circuit.Seq(Circuit.Switch(
	                Circuit.Seq(Circuit.Wire(Iso.UnitPairL), on_false),
	                Circuit.Seq(Circuit.Wire(Iso.UnitPairL), on_true)),
	            merge))

// --- Looping addition (`Op = AncillaOp + ForgetOp`) vs. hardware `CpuOp` ---
let c_succ := Circuit.Seq(Circuit.Op(AncillaOp.InjR), Circuit.Wire(Iso.Fold))

// O(1)-space tail loop, 1 ForgetBit per iteration (forgetting entry vs. back-edge)
let c_nat_add := Circuit.Loop(
	Circuit.Seq(merge,
	Circuit.Seq(Circuit.Par(Circuit.Wire(Iso.Unfold), Circuit.Wire(Iso.Id)),
	Circuit.Seq(Circuit.Wire(Iso.Distrib),
	            Circuit.Switch(
	                Circuit.Wire(Iso.UnitPairL),
	                Circuit.Par(Circuit.Wire(Iso.Id), c_succ))))))

// Same `Circuit` structure at the hardware layer (verified against bit-level `OpSpec.default_impl`)
let c_u64_add := Circuit.Op(CpuOp.U64Add)
```

---

## 4. Comparison: Tree Calculus in Disp vs. Linear Effect-Wiring

| | Tree Calculus (current Disp) | Linear Effect-Wiring |
|---|---|---|
| **Core data/code** | 1 shape (`Leaf`/`Stem`/`Fork` in [core/primitives.disp](../core/primitives.disp)) | 4 enums + 3 records (`WireTy`, `Iso`, `Circuit`, `WVal`; `Sig`, `Program`, `OpSpec`, `OpHandler`) |
| **Evaluator state** | 2 enums (`Machine`, `MFrame` in [lib/machine.disp](../lib/machine.disp)), + 4-variant `Val` for open terms ([core/sym_machine.disp](../core/sym_machine.disp)) | Streams `WVal` through fixed `Program.defs` (or lowers directly to native code / netlists) |
| **Copy / drop / effects** | Implicit in `S`/`K`; effects bolted on via `Eff` ([core/eff.disp](../core/eff.disp)) | Explicit op enums (`AncillaOp`, `ForgetOp`, `CpuOp`, …) |
| **Hardware IRs** | Separate per target (`lib/x86/isa.disp`, `lib/gpu/ir.disp`, `lib/wasm/eval.disp`) or mid-level RVSDG ([RVSDG_VDC_PLAN.md](RVSDG_VDC_PLAN.md)) | Same `Circuit(Op)` across all layers |
| **Code vs. data** | Unified (every normal form is directly runnable) | Explicit split (`Program` is inert data; `Eval` runs it) |

---

## 5. Prior Work & Positioning

- **[HUGR](https://arxiv.org/pdf/2510.11420#page=2) (Quantinuum, 2025):** closest production IR — hierarchical dataflow graph with first-class linear wires, `Conditional` and [`TailLoop`](https://arxiv.org/pdf/2510.11420#page=3), and extensible op dialects ([linear types built in unlike MLIR](https://arxiv.org/pdf/2510.11420#page=5)). No reflection, no proofs, no closed base semantics.
- **[Open Hypergraphs](https://arxiv.org/pdf/2305.01041#page=1) (Wilson & Zanasi, 2023):** flat integer-array representation of string diagrams with linear sequential / logarithmic parallel composition and tensor product.
- **[Diagrammatic Digital Circuits](https://arxiv.org/pdf/1703.10247#page=1) (Ghica, Jung & Lopez, 2017), [`TOF`](https://arxiv.org/pdf/1804.10360#page=1) (Cockett & Comfort, 2018), and [Information Effects / Π](https://web.archive.org/web/20161007070937id_/http://www.cs.indiana.edu/~sabry/papers/information-effects.pdf#page=1) (James & Sabry, POPL 2012):** reversible monoidal wiring calculi with explicit creation/erasure effects.
- **[Compiling to Categories](https://conal.net/papers/compiling-to-categories/compiling-to-categories.pdf#page=1) (Conal Elliott, 2017):** single point-free categorical wiring core interpreted across hardware circuits, autodiff, and intervals (Cartesian, non-reflective).
- **[MimIR](https://arxiv.org/pdf/2411.07443#page=1) (Leißa et al., 2024/POPL 2025):** pure type system graph IR with plugin `axioms`, though [rewrites live outside in C++](https://arxiv.org/pdf/2411.07443#page=3) and [axioms carry no internal implementation](https://arxiv.org/pdf/2411.07443#page=4).
- **[Interaction Combinators](https://web.archive.org/web/20130509130326id_/http://citeseerx.ist.psu.edu/viewdoc/download?doi=10.1.1.57.5761&rep=rep1&type=pdf#page=1) (Lafont, 1997) & Vine / IVM ([awesome-langs/vine.md](awesome-langs/vine.md)):** linear-by-default local net runtime using read-only `graft` definitions to avoid code copying; no reflection or proofs.
- **Limits of pure local graph rewriting:** local pairwise rules cannot see graph cycles/sharing beyond their tree unrolling ([Boldi & Vigna](https://vigna.di.unimi.it/ftp/papers/FibrationsOfGraphs.pdf#page=16); [Klavins, Ghrist & Lipsky](https://www2.math.upenn.edu/~ghrist/preprints/icra2004.pdf#page=3)), and no universal history-free reversible interaction net is known ([Salikhmetov](https://arxiv.org/pdf/1806.07275#page=4)).

---

## 6. Notes on Internalization (Shrinking the Core Further)

Several constructs in Section 3 can be collapsed into `Op` or flat wiring, exposing a clean spectrum between an **algebraic proof view** and a **minimal flat graph view**:

1. **`Call(Nat)` internalizes into `Op` immediately.** A program's defined functions are simply a local op enum (`DefId`) whose `OpSpec.default_impl` maps each ID to its body `Circuit`. Inlining becomes a standard lowering handler; separate compilation keeps the tag opaque; `.opt.disp` overrides swap the handler.
2. **All tensor `Iso`s (`Id`, `SwapPair`, `AssocPair`, `UnitPair`) vanish in a flat port graph.** Those constructors only exist because `Seq`/`Par` is a syntax tree. In an Open-Hypergraph / HUGR flat port graph (`WireEdge { src_node, src_port, dst_node, dst_port }`), wire permutations and re-bracketing are zero nodes — just port indices.
3. **`Fold`/`Unfold` internalize into `MuOp`**, keeping the static hardware fragment completely free of recursion machinery.
4. **`Switch` and `Loop` can optionally internalize as *scoped `Op`s* (ops carrying child regions).** Giving every node the single uniform shape `Node { op, ins, outs, regions }` — as in MLIR/HUGR — collapses the entire IR to one region type and one node type, and lets `WithAncilla` (Bennett compute–copy–uncompute), `GpuKernel`, `Controlled`, and `Try/Catch` all be ordinary scoped ops:
   ```disp
   export Record.new("WireEdge", {
   	src_node : Nat,
   	src_port : Nat,
   	dst_node : Nat,
   	dst_port : Nat,
   })

   export Enum.new("Graph", {Op} => Enum.fix({Self} => <
   	GRegion : [List(WireTy), List(WireTy), List(Pair(Op, List(Self))), List(WireEdge)]
   >))
   ```
   The tradeoff: keeping `Switch` and `Loop` fixed lets linearity checking and `dagger` stay hardcoded in ~10 lines; making them scoped `Op`s requires each scoped op to declare its wire-threading / inversion rule in `OpSpec`.
5. **`WVal` can reuse Disp's native `Tree`** as the untyped dynamic representation at the `Eval` boundary, with `WireTy` acting as a refinement predicate on `Tree`.

---

## 7. Tradeoffs & Open Questions

- **Higher-order functions:** not primitive; closures are explicit pairs `(circuit_id, captured_env)` run via `Eval`.
- **Self-interpretation vs. static typing:** a single generic `interp` runs over uniform dynamic `WVal`/`Tree` wires, erasing static `WireTy` at `Eval` (or indexing `Circuit` dependently).
- **Surface ergonomics:** writing `Distrib ; Switch ; merge` by hand is noisy; a surface frontend with ordinary variables, `if`, and `while` should elaborate into explicit wiring + `AncillaOp`/`ForgetOp`.
- **Timed / racy concurrency:** order-independent wiring guarantees determinism; races and physical timing enter as explicit effects in `Σ`.

---

## 8. Visualization Notes (JS Interactive Explorer)

Because circuits are strictly series-parallel nested boxes (or port graphs with structured `Switch`/`Loop` regions), a zero-dependency browser visualizer can give immediate physical intuition without force-directed layout chaos:

1. **Animated linear signal packets + heat tray:** render `Seq` horizontally, `Par` vertically, `Switch` as stacked arms (dimming the untaken arm), and `Loop` with a curved top back-edge. Values travel as single colored pills along wires (visually enforcing linearity: a wire never forks without an explicit copy box). Every `ForgetBit` sink emits a red "heat puff" into an **Entropy / Residue Tray**.
2. **Forward / Reverse scrubber:** on `Circuit(Empty)` (e.g. `c_cnot`), hitting Reverse flips every arrow and replays packets back to the inputs with zero history. On irreversible circuits (`c_nat_add`), trying to scrub backward highlights the exact residue bits from the Entropy Tray required to undo each `ForgetBit`.
3. **Semantic zoom on `Op`s (handler slider):** clicking `Op(CpuOp.U64Add)` smoothly expands it in-place into its `OpSpec.default_impl` bit-level circuit and collapses it back, updating a live cost meter (native ops vs. bit-wires vs. ancillas vs. heat puffs).
4. **Live reflection split-pane:** run a meta-circuit like `dagger` on the left whose input wire carries a miniature visual of a target circuit `C` on the right; as `dagger` walks `C`'s AST, nodes in `C` highlight and flip, and passing the result into an `Op(MetaOp.Eval)` box unfolds it into a live executable sub-canvas.
