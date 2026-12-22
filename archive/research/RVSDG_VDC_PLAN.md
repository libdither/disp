# Reflective RVSDG + Virtual Double Categories — Design Plan

Status: **Phase 0 complete** (PR [#216](https://github.com/libdither/disp/pull/216) merged at [`926a0c6e2c29`](https://github.com/libdither/disp/commit/926a0c6e2c29)). Ready to start **Phase 1** on `main`.

---

## 1. Motivation & Prerequisite Status

Hardening the flat x86 translation validator in [lib/x86/verify.disp](../lib/x86/verify.disp) (PR [#216](https://github.com/libdither/disp/pull/216)) closed every known soundness gap in both standalone and `X86TreeCtx`-ABI modes, and also confirmed the structural bottleneck of flat-IR optimization: the hardest bugs (`tv_scan_frame`, `TV_LBL_BODY`/`TV_LBL_TRAP` liveness, prologue hoist skipping, call-survival taint, and stack-frame bounds) all arise from trying to reverse-engineer structured frames, aliasing, and control flow out of flat x86 pseudo-instructions.

Moving mid-level optimization and lowering into a **Regionalized Value State Dependence Graph (RVSDG)** organized by a **Virtual Double Category (VDC)** puts those invariants directly into the IR, so `lib/x86/verify.disp` only has to validate simple, local machine-level peepholes (`x86_verify_pseudo_standalone`).

Building directly on current `main` also leverages recent core infrastructure from day one:
- Effect primitives in [core/eff.disp](../core/eff.disp) (`Eff`, `Prism`, `Handler.state`, `Handler.chain`),
- `Tree` / `Any` separation,
- Atomic `Cert` modules (PR [#221](https://github.com/libdither/disp/pull/221)),
- Erased `forall` elimination (`v_k_shaped`, PR [#219](https://github.com/libdither/disp/pull/219)),
- Separation-logic masks in [lib/presheaf/pcm.disp](../lib/presheaf/pcm.disp) (`MaskPCM`),
- Linear-memory union-find / array primitives in [lib/search/linmem.disp](../lib/search/linmem.disp).

---

## 2. Why Virtual Double Categories Fit RVSDG in Disp

Standard [RVSDG](https://arxiv.org/pdf/1912.05036#page=7) (Reissmann et al. 2019) gives an acyclic hierarchical multigraph with structured regions (`Gamma`, `Theta`, `Lambda`, `Phi`) and explicit value/state wires. What RVSDG implementations usually leave ad-hoc is **how passes, sub-region rewrites, cross-dialect lowerings, and memory-framing proofs compose**.

A [Virtual Double Category](https://arxiv.org/pdf/0907.2460#page=4) (Cruttwell & Shulman 2009) models this composition with exact precision — **with zero runtime overhead** if we enforce a strict two-layer split:

```mermaid
flowchart TD
    subgraph Proof["Typed Proof / Composition Shell (core/kernel.disp)"]
        VDC["lib/presheaf/vdc.disp + lib/ir/vdc.disp: Generic VDC + RelVDC + MaskPCM Restrictions"]
        CELL_OPT["Globular 2-Cell: RvRegion ===> RvRegion (CSE / DCE / LICM / aegraph)"]
        CELL_LOW["Square 2-Cell: RvRegion ===> XPseudo / GKernel (Lowering)"]
        CELL_X86["Globular 2-Cell: XPseudo ===> XPseudo (x86_verify_pseudo_standalone)"]
        VDC --> CELL_OPT
        VDC --> CELL_LOW
        VDC --> CELL_X86
    end
    subgraph Runtime["Untyped Fast Runtime Layer (raw Disp)"]
        IR["lib/ir/rvsdg.disp: Flat RvRegion / RvNode / RvDialect"]
        OPT["lib/ir/opt.disp: Passes + Acyclic E-Graph (linmem.disp)"]
        LOW["lib/ir/lower_x86.disp & bridge_{fo,gpu}.disp"]
        IR --> OPT --> LOW
    end
    CELL_OPT -. certifies .-> OPT
    CELL_LOW -. certifies .-> LOW
```

### The Exact Mapping

| VDC Concept | Compiler / Disp Meaning | Why It Earns Its Keep |
|---|---|---|
| **Objects `Obj`** | Value + resource interfaces (typed wire list + `MaskPCM` footprint, `X86State`, `GpuState`) | Uniform across `Tree`, `U64+Mem`, `XPseudo`, `GKernel` |
| **Tight arrows `f : A -> B`** | Pure, total structural maps (port remaps, `Tree <-> U64` unboxing, System V ABI encode/decode, `MaskPCM` projection lenses) | Strict associative category — zero coherence noise |
| **Loose arrows `p : A -\|-> B`** | Open computations (a single `RvNode`, an `RvRegion`, an `XPseudo` block, a `GKernel`), denoted by fuel-indexed relations `Nat -> A -> Status(B)` | **Virtuality:** no fake binary horizontal composite needed; a region's `nodes : List(RvNode)` is natively a *chain* `p_1, ..., p_k` |
| **2-cells `Cell(f, [p_1..p_k], q, g)`** | Verified simulation / refinement: running chain `p_1..p_k` on `a` simulates running `q` on `f(a)` up to `g` | **One object** represents region formation (`[nd_1..nd_k] => RvRegion`), same-IR optimization (`f = id, g = id`), and cross-IR lowering (`f = abi_in, g = abi_out`) |
| **Vertical pasting** | Pass pipeline composition (`CSE ; DCE ; LICM ; LowerX86 ; X86Opt`) | Proved **once** in `vdc.disp`; composes `rv_verify_equiv` with `x86_verify_pseudo_standalone` into one end-to-end simulation cell |
| **Horizontal pasting + congruence** | Optimizing a sub-region inside `Gamma`/`Theta`/`Lambda`/`Phi` | Rewrites inside a loop body lift automatically to whole-region 2-cells |
| **[Restrictions](https://arxiv.org/pdf/0907.2460#page=5) (cartesian 2-cells)** | Framing a region along disjoint `MaskPCM` heap masks ([lib/presheaf/pcm.disp](../lib/presheaf/pcm.disp)) | Makes `TokSplit` / `TokJoin` sound by construction |

**Hard engineering rule:** NEVER index the runtime `RvRegion` AST with dependent VDC proof terms. Keep `RvRegion` flat, raw, fast, and easy to mutate in search/e-graphs; keep `VDC` as the kernel-checked certificate shell (`RelVDC`) *over* raw IR programs — identical to how [lib/presheaf.disp](../lib/presheaf.disp) and [lib/presheaf/pcm.disp](../lib/presheaf/pcm.disp) work today.

---

## 3. Seven-Module Architecture (`lib/ir/` + `lib/presheaf/vdc.disp`)

### Module 1: `lib/presheaf/vdc.disp` + `lib/ir/vdc.disp` (~180 lines, kernel-verified by `core/kernel.disp`)
- Place the generic Virtual Double Category definition in `lib/presheaf/vdc.disp` (next to [lib/presheaf.disp](../lib/presheaf.disp) and [lib/presheaf/pcm.disp](../lib/presheaf/pcm.disp) so non-IR libraries can reuse it):
  - `VDC : Type_1` (matching `Cat` in `lib/presheaf.disp`): `(Obj, Tight, id_t, comp_t, Loose, Cell, id_c, vcomp)` + `VDC.IsLawful` (tight category laws + 2-cell vertical identity/associativity).
- Place the compiler specialization `RelVDC` in `lib/ir/vdc.disp`:
  - `Obj = Type_0`, `Tight(A, B) = A -> B`, `Loose(A, B) = A -> B -> Type_0` (or deterministic fuel-indexed partial evaluator `Nat -> A -> Option(B)`), and `Cell(f, ps, q, g)` as forward simulation across a chain `ps` of loose relations.
  - Proved once in `core/kernel.disp`:
    - `RelVDC.id_cell`, `RelVDC.vcomp` (pipeline composition), `RelVDC.hcomp` (sequential block pasting),
    - `RelVDC.globular_trans` (optimization pass chaining),
    - `RelVDC.restrict` (cartesian restriction along a `MaskPCM` heap lens from [lib/presheaf/pcm.disp](../lib/presheaf/pcm.disp), giving sound disjoint-memory framing).

### Module 2: `lib/ir/rvsdg.disp` (~450 lines, `raw` core)
- **Core types:** `RvPort(node, port)`, `RvNode` (`Op`, `Gamma`, `Theta`, `Lambda`, `Phi`, `Apply`), `RvRegion(in_arity, nodes, results)`, `RvStatus(Done | Trap | OutOfFuel)`.
- **Explicit effect lattice (`RvEffect`):**
  ```disp
  raw export Enum.new("RvEffect", <
  	PureTotal,
  	PurePartial,
  	MemRead  : [Tree],
  	MemWrite : [Tree],
  	Impure
  >)
  ```
  - DCE only drops `PureTotal` nodes (never silently drops potentially non-terminating `Theta`/`Apply` or trapping ops).
  - LICM only hoists `PureTotal` ops out of `Theta` (sound because `Theta` is a do-while loop that always executes `>= 1` time).
- **Structured `RvDialect` record** (aligning with [core/eff.disp](../core/eff.disp)):
  - `{ eval : (tag, args) -> Option(List(Tree)), sym_norm : (tag, sym_args) -> Option(List(Tree)), effect_of : tag -> RvEffect, cost_of : tag -> Nat }`
  - Composed cleanly via `rv_chain_dialect` (or `Handler.or` from `core/eff.disp`).
- **Sound `TokSplit(mask_l, mask_r)` / `TokJoin(mask_l, mask_r)`** backed by `MaskPCM`:
  - `TokSplit` checks `MaskPCM.disj(mask_l, mask_r)` and splits a linear heap into two masked views.
  - `TokJoin` merges updated cells from **both** disjoint halves (traps on overlap instead of silently discarding either branch).
- **`O(N)` evaluator (`rv_eval_region`):**
  - Uses a [lib/search/linmem.disp](../lib/search/linmem.disp)-shaped `Nat`-indexed value table (`lm_get`/`lm_set`) so evaluation stays simple in pure Disp and lowers to `O(1)` linear memory in Wasm/native builds (avoiding `O(N^2)` list reversals).
- **Static well-formedness checker (`rv_wf_region`):**
  - Checks port-in-bounds + DAG acyclicity (`node < cur_idx`), `Theta` condition/loop-carried arity, `Gamma` uniform arm output arities, and linear token single-use discipline.

### Module 3: `lib/ir/verify.disp` (~300 lines)
- Symbolic equivalence validator `rv_verify_equiv(orig, opt)`:
  - Canonicalizes pure ops (`U64` + `Tree` + `F32`/`Gpu` ops: constant folding, identities, idempotence, commutativity with deterministic term ordering).
  - **Sorted-map `SymMem`**: overwriting slot `idx` removes the stale `(idx, old_v)` entry and keeps entries sorted by `idx`, verifying **dead-store elimination** (`Store(0, x); Store(0, y) == Store(0, y)`), **store-to-load forwarding**, and **disjoint-slot store commutation** (`Store(0, a); Store(1, b) == Store(1, b); Store(0, a)`).
  - **Symbolic `TokSplit`/`TokJoin`** over `MaskPCM`: disjoint writes commute and merge; overlapping masks fail closed.
  - **`Theta` loop summary invariance**: invariant slots receive exact entry symbolic values; varying slots receive ordinal `SymLoopVar(depth, k)`, so LICM + inner CSE/DCE verify automatically.
  - **Fail-closed on unknown/impure ops** (records ordered effect trace `SymEff` rather than erasing them).

### Module 4: `lib/ir/opt.disp` (~350 lines)
- **Deterministic pass suite** (all effect-aware via `RvEffect`):
  1. `rv_opt_cse`: algebraic simplification + constant folding + local GVN.
  2. `rv_opt_dce`: backward liveness that preserves non-`PureTotal` nodes.
  3. `rv_opt_licm`: hoists `PureTotal` invariant ops out of `Theta` bodies.
  4. `rv_opt_dse`: static store-to-load forwarding + dead-store elimination on `MemOps`.
  5. `rv_opt_gamma_fold`: folds constant-scrutinee `Gamma` and collapses identical arms.
- **Acyclic E-Graph pass (`rv_opt_aegraph`, Phase 2):**
  - Because cycles live exclusively in `Theta`/`Phi`, every RVSDG region body is a pure DAG — ideal for Cranelift-style acyclic [equality saturation](https://arxiv.org/pdf/2004.03082#page=1) (Willsey et al. 2020) using [lib/search/linmem.disp](../lib/search/linmem.disp)'s `lm_uf_find`/`lm_uf_union` (`O(1)` under linear-memory lowering).
  - Extracts minimum-cost pure expressions using `RvDialect.cost_of`, then validates the rewritten region with `rv_verify_equiv` (keeping the e-graph outside the TCB).

### Module 5: `lib/ir/proofs.disp` (~120 lines, kernel-verified)
- Bridges `rv_verify_equiv` into `RelVDC`:
  - Core evaluator laws (`rv_eval_empty_id`, `rv_eval_single_op`, `rv_chain_dialect_left/right`, `rv_verify_arity_mismatch`).
  - Universal algebraic soundness laws for `rv_sym_norm_op` (`U64.add(x, 0) = x`, `U64.mul(x, 1) = x`, `U64.sub(x, 0) = x`, `U64.xor(x, x) = 0`, `MemStore -> MemLoad` read-after-write via `lm_law_get_set_same`/`other`).
  - `RelVDC` vertical composition theorem showing: if `Cell_rv : reg_orig ===> reg_opt`, `Cell_low : reg_opt ===> xps_opt`, and `Cell_x86 : xps_opt ===> xps_final`, then `reg_orig ===> xps_final` holds end-to-end.

### Modules 6 & 7: Frontend & Backend Bridges (Phases 2 & 3)
- **`lib/ir/bridge_fo.disp` (Phase 2):** `fo_to_rvsdg` (`Phi`+`Apply`) + `fo_tailrec_to_theta` (generalized to nested `If` base/step trees, not just a single top-level `If`) + `rvsdg_to_fo` (optional readback to existing Wasm/x86 compilers).
- **`lib/ir/lower_x86.disp` (Phase 2):**
  - **Spill-safe register allocator**: tracks live intervals via `last_uses`; when the 8-reg pool (`RV_TMP_REGS`) is full, either spills cleanly to `[RSP + slot*8]` with a balanced `SubImm32`/`AddImm32` frame (matching `verify.disp`'s `has_frame` rules) or returns `Result.Err("reg_exhausted")` in no-spill mode. Never silently aliases a reserved register.
  - Multi-output `Gamma`, `Theta` zero-copy invariant slots, optional `x86_opt_pseudo` post-pass, validated by `x86_verify_pseudo_standalone`.
- **`lib/ir/bridge_gpu.disp` (Phase 3):** maps [lib/gpu/ir.disp](../lib/gpu/ir.disp) (`GKernel`/`GStmt`/`GExpr`) to/from `RvRegion` (`GpuOps + LdsOps + Barrier` on a workgroup-uniform state token), reusing `rv_opt_cse`/`dce`/`licm`/`aegraph` + `rv_verify_equiv` as the GPU equivalence gate.

---

## 4. Phased Delivery Plan & Quality Gates

| Phase | Scope | Concrete Quality Gate |
|---|---|---|
| **Phase 0 (Done — PR [#216](https://github.com/libdither/disp/pull/216))** | Soundness hardening of [lib/x86/verify.disp](../lib/x86/verify.disp) + regression suite in [lib/x86/proofs_tv.disp](../lib/x86/proofs_tv.disp). | Merged at [`926a0c6e2c29`](https://github.com/libdither/disp/commit/926a0c6e2c29); 22/22 CI green; 10 rounds of adversarial soundness review passed. |
| **Phase 1 (RVSDG + VDC Core)** | `lib/presheaf/vdc.disp` (or reuse if landed on `main`) + `lib/ir/{vdc,rvsdg,verify,opt,proofs,rvsdg.test}.disp`. | Kernel-verified `vdc.disp` + `proofs.disp`; 0 lint warnings (`--strict --docs`); `O(N)` eval; sound `MaskPCM` `TokSplit`/`TokJoin`; positive + negative tamper tests for LICM/CSE/DCE/DSE/Gamma-fold. |
| **Phase 2 (Bridges, Spill-Safe x86, Acyclic E-Graph & Benchmarks)** | `lib/ir/{bridge_fo,lower_x86}.disp` + `rv_opt_aegraph` + 10–15 unboxed x86 kernels (dot product, prefix sum, CRC32, hot Disp loop) benchmarked against `gcc -O3`. | Dual-gate (`rv_verify_equiv` + `x86_verify_pseudo_standalone`) + `x86_exec` parity + real hardware execution via `x86_emit`; zero silent register clobbering under `>8` live values (explicit spill stress test). |
| **Phase 3 (GPU Bridge & Fast-Path Eval)** | `lib/ir/bridge_gpu.disp` (`GKernel` dialect + SPIR-V roundtrip) + optional native fast-path RVSDG interpreter benchmarked vs tree-calculus reduction. | `gpu.test.disp` parity on all kernels + measured wall-time/step speedup on RVSDG vs tree-calculus eval. |

### Open Design Decisions to Confirm at Start of Phase 1
1. **VDC placement:** Put the generic `VDC` in `lib/presheaf/vdc.disp` (check if a concurrent `lib/presheaf/vdc.disp` landed on `main` first!) and keep the compiler specialization `RelVDC` in `lib/ir/vdc.disp`.
2. **E-graph timing:** Keep Phase 1 focused on deterministic RVSDG + VDC (small, fast review) and land `rv_opt_aegraph` in Phase 2 alongside the x86 benchmark corpus.

---

## 5. Primary References

- Reissmann, Meyer, Bahmann, Själander (2019), *RVSDG: An Intermediate Representation for Optimizing Compilers*, [arXiv:1912.05036 (p. 7)](https://arxiv.org/pdf/1912.05036#page=7).
- Cruttwell & Shulman (2009), *A Unified Framework for Generalized Multicategories* (Virtual Double Categories & Restrictions), [arXiv:0907.2460 (p. 4)](https://arxiv.org/pdf/0907.2460#page=4), [Restrictions (p. 5)](https://arxiv.org/pdf/0907.2460#page=5).
- Willsey, Nandi, Wang, Flatt, Tatlock, Panchekha (2020), *egg: Fast and Extensible Equality Saturation*, [arXiv:2004.03082 (p. 1)](https://arxiv.org/pdf/2004.03082#page=1).
