# New Compiler Plan (`lib/compiler/`)

This document specifies the design, trust boundary, and staged migration plan for Disp's replacement compiler in `lib/compiler/`. The legacy first-order compiler (`FO_IR`) was quarantined into `lib/legacy_compiler/` behind `disp legacy` in PR [#276](https://github.com/libdither/disp/pull/276) ([`e2f581b9e77b`](https://github.com/libdither/disp/commit/e2f581b9e77b77e3eb8411702f11b77fb6d62b25)) and remains the bootstrap host until the new compiler reaches a verified self-hosted fixpoint.

---

## 1. Why Replace the Legacy Compiler?

Measured in a local baseline audit on `main` ([`70d01ccfcfd6`](https://github.com/libdither/disp/commit/70d01ccfcfd6105fbd9bc7b8bfff5d8eb1b8d44c), Linux x86-64, GCC 16.2 `-O2`, rustc 1.99 `-O2`, single-threaded matched reference runs via `scripts/bench-clbg.py` / `scripts/perf.py` — distinct from the checked-in multi-threaded GCC `-O3` snapshot in `website/static/benchmarks/native.json`):

- **Generated code is already competitive on specialized kernels:** all 10 Computer Language Benchmarks Game (CLBG) benchmarks match C and Rust byte-for-byte; single-threaded runtime is **2.24× C / 2.20× Rust** geomean, and scratch-allocated `binarytrees` beats C (**0.35×** at `N=12`, **0.21×** at `N=15`).
- **Compilation and validation are the main bottleneck:**
  - Median CLBG build takes **8.86 s**.
  - Symbolic whole-function x86 validation (`lib/x86/verify.disp`) takes **58.9 s** across the 10 builds (**42.9%** of total build time — e.g. `9.65 s` to validate an `nbody` binary that took `90 ms` to optimize and emit).
  - Even without x86 validation, median builds still take ~5.1 s because extraction and lowering are repeated per isolated view.
- **Native code duplication bloats the compiler binary:** `bin/disp-native` is **18.14 MB** (12.52 MB native views + 5.6 MB tree data + ~31 KB runtime), and **64–71%** of sampled 24/48-byte native code windows are duplicated across its 41 isolated compiled views. `disp self-build` takes **133 s** seeded / **254 s** uncached (while skipping x86 validation in `lib/frontend/cli.disp`).
- **Checking & tooling baseline:** `lib/std.disp` checks in 26.30 s cold / 2.22 s warm; `lint --strict --docs` takes 13.91 s across 545 files (`core/` 12 + `lib/` 533); static standalone ELF binaries have median size 133.7 KB and 0.96 ms startup.

### Scoreboard Targets

| Metric | Legacy Baseline (`main`) | Target for `lib/compiler/` | Enforced At |
|---|---|---|---|
| Single-threaded CLBG runtime | 2.24× C / 2.20× Rust | Within 5% at M3, then ≤1.5× C | M3+ |
| Median CLBG build time | 8.86 s | **<2.5 s** | M3 |
| Total validation across 10 CLBG builds | 58.9 s (42.9% of build) | **<10% of build time** | M1, M3 |
| `bin/disp-native` size | 18.14 MB (41 isolated views) | **<10 MB** (shared linked functions) | M2, M5 |
| Seeded self-build | 133 s (unvalidated) | **<60 s** (every function checked) | M5 |
| Peak RSS per CLBG build | — | **<1 GiB** | M3 |
| Warm module check (frontend/checker track) | 2.22–2.83 s | **<500 ms** (separate frontend track, aided by M4 native frontend) | M4+ |

---

## 2. Settled Design Decisions

1. **Composed verification instead of daily binary re-decoding (with honest TCB):**
   - Lowering rules, deterministic lowerings, and per-instruction byte encoders are proved once in `core/kernel.disp`; untrusted optimization passes are guarded by proved-sound fast validators (`ReflectSpec` + `try_pass` in `lib/virtual_double/reflect.disp` for same-type rewrites, and proposed `CheckSpec` in `lib/wire/` for hint-guided checks).
   - Daily byte-level disassembly is retired **only after** an independently checked final-artifact binding covers source extraction (`Tree ↔ CoreIR`), relocations, branch offsets, constants, call tables, and ELF layout (see Trust Boundary in Section 4).
   - Full symbolic byte-level validation remains available via `--audit-asm` for release audits and is **mandatory** for any untrusted raw-byte search/LLM proposal that bypasses the proved encoder.
   - Binary distribution uses compact replayable certificates / hash-linked receipts checked in linear time (zero-knowledge proofs are out of scope for the compiler itself).
2. **User-selectable refinement tiers (total by default, partial opt-in):**
   - **Source totality (`div` absent)** is the default for proved Disp code, giving guaranteed termination. **Partiality (`div` allowed)** is user opt-in for general recursion / unbounded loops — and even then, compiled code must **preserve source termination** and match observable IO prefixes (an always-diverging binary never refines a terminating run).
   - **Speculative pre-effect fallback (`trap` allowed)** is tracked separately: a native fast path may bail out to the safe source evaluator only at a clean replay boundary where no visible IO occurred and no caller-visible mutable state (`Buf(RW)`) was left modified. Freestanding / zero-fallback targets disallow `trap` as well (`ExactRefines` = empty `{div, trap}`).
3. **Shared IR home (`lib/wire/`):**
   - The new structured block container and generic `Refines` / `CheckSpec` definitions live in `lib/wire/` alongside `lib/wire/graph.disp` so `lib/compiler/` and search share one core representation.
4. **x86-64 first, target-neutral `mach`:**
   - M1–M5 target x86-64 because local Linux x86-64 development hosts, native Disp CI/benchmarks (`.github/workflows/bench-suite.yml` runs an ARM64 runner only for non-native benchmarks), the bootstrap binary (`bin/disp-native`), and the existing standalone ELF64 emitter (`lib/x86/elf64.disp`) are x86-64 (`lib/aarch64/` currently only has in-process JIT execution, no ELF64 emitter or SIMD/F64 ISA).
   - Keeping the `mach` virtual-register layer target-neutral lets AArch64 drop in cleanly once `mach` + ELF64 are proven out (earlier than M6 if ARM64 compute is prioritized).

---

## 3. Core Architecture

### 3.1 Compile, Check, Cache, and Link One Function at a Time

Instead of compiling each entry point ("view") as an isolated closed program that duplicates every helper it calls, `lib/compiler/` compiles **individual functions**:

- Shared helpers are lowered, checked, and emitted **once**, then linked via a call table.
- Editing one function only invalidates that function and callers whose signature, inlined body, or intensional-reflection dependencies changed.
- Per-function relinking removes the legacy fixed code-slot size limit for hot-swapping optimized code.

### 3.2 Structured Block IR (`lib/wire/`) & First-Order Bootstrap Strategy

The new IR directly extends the `Op`-parameterized wire-graph model in `lib/wire/graph.disp` (`Graph(Op)`), while resolving the tension between open polymorphism and `lib/legacy_compiler/`'s strictly first-order extraction (`lib/legacy_compiler/flywheel/core_extract.disp`):

- **Proof layer vs bootstrap runtime representation:**
  - In `lib/wire/` specs and theorems, the block container is parameterized by an `Op` family (wires, ports, topological order, nested `if`/loop/closure sub-blocks, lifetimes, linear tokens, memory regions) so generic laws and proofs apply across every dialect.
  - In the executable bootstrap compiler (compiled by `lib/legacy_compiler/` through M5), hot passes operate on a **closed tagged `AnyOp` sum paired with a dialect bitmask** checked at every pass boundary (e.g. a stage mask permitting only `{word, ctl}` or `{x86}`), and the pass pipeline dispatches over a **closed `PassId` enum** with plain first-order `match` functions — avoiding higher-order `run_pipeline(List(C -> C))` closures and `raw`-loader stripping (`lib/frontend/module.disp` `filter_raw_items`).
  - A checked correspondence connects the raw executable checker/dispatcher to its kernel-verified specification.
- **Fast layout + canonical `Graph` conversion:**
  - A function is a typed signature plus a **topologically ordered block** of statements `(op, arg_ids, result_types, sub_blocks)` using **64-bit word IDs and trie lookups** (replacing unary `Nat` IDs and $O(V^2)$ list scans in `lib/wire/eval.disp`).
  - `src < dst` checks acyclicity in $O(V+E)$; single-producer SSA and linear use/ownership are verified by a linear def-use and token pass.
  - A semantics-preserving canonical conversion maps structured blocks to and from the **canonical well-formed subset** of `Graph(Op)` (explicitly encoding boundary node `0` and child-region tables, rather than claiming a bijection with arbitrarily numbered graphs like `lib/wire/graph.test.disp:146`).

### 3.3 Orthogonal Axes: Mode × Mixable Dialects × Value Facts

Every function uses the same block container parameterized along three orthogonal axes:

1. **Mode** (`FP | Eff | Lin | Rev`, from `lib/wire/graph.disp`):
   - Ordinary native builds use `FP` (pure functional) and `Eff` (effectful).
   - `Lin` (linear) and `Rev` (reversible) remain optional for synthesis and hardware targets so they do not complicate normal codegen.
2. **Mixable dialects (tags in `AnyOp`, governed by per-pass stage masks):**
   - `core` (proposed `CoreIR` aligned with existing `PreCir` / `art_core_map` in `lib/frontend/cir.disp`, `lib/frontend/state.disp`) → `fun` (lambdas, recursion, effect perform/handle)
   - `data` (trees, records, sums, equality) + `eff` (IO and user effects, tagged by resumption multiplicity)
   - `word` / `float` (unboxed 64-bit integers and floats), `buf` (byte buffers), `scratch` (proposed `ScratchRegion` bump arenas), `ctl` (structured `if`/loops/switches), `simt` (GPU kernels)
   - `mach` (target-neutral virtual-register CFG) → `x86` / `a64` / `gpu`
3. **Four value facts + explicit memory/effect discipline:**
   - **Representation:** `tree | u64 | f64 | flat tuple | buf | clos`
   - **Place:** `heap | scratch(r) | reg`
   - **Use:** `copy | linear | borrowed`
   - **Stage:** `static | dynamic`
   - **Linear resource tokens:** `Tok(Io | Scratch(r) | Barrier)` threaded through effectful operations.
   - **Disjoint memory regions (`MemRegion`):** `PrivStack | TreeCtxImmut | TreeArena | Buf(id) | Scratch(id)`.
   - **Function effect rows:** `{alloc, read_buf, write_buf, io, trap, div, eval}`.

---

## 4. Verification, Trust Boundary & Linking

### 4.1 Trust Boundary & TCB Disclosure

| Layer | Trust Status | Mechanism & Audit Path |
|---|---|---|
| `core/kernel.disp` + `boot/disp-boot` evaluator | **Tier 1 TCB** | Pinned lockfile (`core/kernel.lock.json`), Lean/Rocq kernel specs |
| Source `Tree` ↔ `CoreIR` (`PreCir`) | **Must be certified** | Preserve `certify_extraction` handle/dependency binding (`lib/legacy_compiler/flywheel/certified_extract.disp`) in M3; certified `Tree ↔ CoreIR` bridge in M4 (never trust an uncertified `mod_cache` sidecar) |
| IR lowering passes & same-type optimizers | **Proved once / hint-checked** | Proved lowering templates + universal encoder theorems (for emitted ISA subset) in `core/kernel.disp`; same-type optimizers guarded by `ReflectSpec` + `try_pass`; hint-guided checks governed by proposed `CheckSpec` |
| ISA model (`lib/x86/eval.disp`) | **Tier 2 model (extended in M1–M3)** | Currently omits `CallMem`/`CallReg`/`Xmm`/`Avx`/`TreeCtx`, and `lib/x86/proofs.disp` currently proves finite sequences; M1–M3 extend the model and prove universal encode/decode theorems for the emitted subset |
| Linker (`rel32` call table, branch offsets, constants, ELF64 layout) | **Trusted until final-artifact binding lands** | Checked by a final-artifact relocation/layout validator before daily decoding is retired; audited via `--audit-asm` in M1–M5 |
| ~31 KB static runtime + moving Cheney GC (`lib/x86/elf64.disp`) | **Trusted runtime (Tier 1/audit)** | Audited separately; ABI contract explicitly models GC relocation at safepoints |
| Native compiler host (`bin/disp-native`) & disk cache | **Trusted during dev; rechecked in M5/releases** | Authenticated cache keys; independent proof replay + `--audit-asm` in M5 |
| Untrusted raw-byte search / LLM proposals | **Never trusted** | Mandatory `--audit-asm` byte-level validation |

### 4.2 Four Verification Tiers

1. **Proved once in `core/kernel.disp`:**
   - Op lowering templates, deterministic lowerings (without an untrusted pseudo-op gap), universal instruction byte encoders for the emitted subset, reflected checkers, and per-function linking.
   - Proofs use opaque `as(T, pf)` cuts (`core/kernel.disp:499`, `lib/virtual_double/reflect.disp:102`): the lemma is checked once when introduced and never unfolded at call sites.
2. **Linear $O(V+E)$ structural check per function:**
   - Checks topological order, types, stage dialect masks, representations, places/regions, linear use/ownership, lexical non-escape of `Scratch(r)`, and `{trap, div}` effect rows.
3. **Near-linear hint-guided checks (proposed `CheckSpec` in `lib/wire/`):**
   - **Same-type optimization rollback** (`ReflectSpec` + `try_pass`): `valid(c1, c2, hint) == true -> Refines(c1, c2)`. On check failure, `try_pass` rolls back to `c1`.
   - **Representation-changing lowering check**: `check_lower(src, dst, hint) == true -> Refines_R(src, dst)` where `R` is the source↔target representation relation. Failure aborts lowering explicitly (or falls back to an unoptimized proved lowerer), rather than attempting same-type rollback.
   - Hints include algebraic rewrite traces, concrete address-range non-aliasing (grounded in abstract exclusivity `PCM.no_alias` / `MaskPCM.no_alias_slot` / `MaskPCM.no_alias_star` in `lib/presheaf/pcm.disp` plus a concrete non-overlapping byte-range interpretation), loop bounds, and block-edge register maps.
4. **Opt-in / mandatory-for-raw-bytes heavy audit (`--audit-asm`):**
   - Full byte decoding + symbolic validation for releases, M5 self-host verification, and any untrusted raw-byte proposal.

### 4.3 Formal Safety Contract (`Refines`)

Execution outcomes are modeled over observable IO traces: `(Ok(val), trace)`, `(Trap, trace)`, or `(Div, trace_prefixes)`. For a source function `source` and compiled function `compiled` under input/output representation relations `(R_in, R_out)` and permission bits `(allow_div, allow_trap)`:

- **Exact / Total (`ExactRefines`, `allow_div = false`, `allow_trap = false` — default for total Disp code):**
  - `source(x) ⇓ (v, tr)  ==>  compiled(x) ⇓ (v', tr)` with `R_out(v, v')`.
  - No traps, no divergence. Buffer OOB must be statically discharged or return a total `Option`/default value (never UB).
- **Termination-preserving partiality (`allow_div = true`, user opt-in):**
  - Whenever `source(x)` terminates with `(v, tr)`, `compiled(x)` **must also terminate** with `(v', tr)` (or a valid `Trap` if `allow_trap = true`). An always-diverging binary **never** refines a terminating source run.
  - Whenever `source(x)` diverges, every finite IO trace prefix emitted by `compiled(x)` must be a prefix of `source(x)`'s IO trace.
- **Clean-boundary speculative fallback (`allow_trap = true`):**
  - `compiled(x)` may return `Trap` **only** when:
    1. Zero visible IO has been emitted since the replay boundary, **and**
    2. No caller-visible mutable state (`Buf(RW)`) has been modified without rollback (or consumed input is retained for replay, as in `lib/x86/elf64.disp:4463`), **and**
    3. Any callee-local `Scratch(r)` is unwound cleanly.
  - If a `trap`-bearing callee runs inside a caller that has already performed IO, fallback is **per-call** (re-entering the source callee on its unmutated inputs), never whole-program restart.
  - Because `Trap` hands off cleanly to `source`, a total source function with `allow_trap = true` preserves whole-system totality.
- **Compositionality:** `Refines` is indexed by `(R_in, R_out, allow_div, allow_trap)`, carries `Trap` explicitly through intermediate pass semantics, and requires proved heterogeneous transitivity and contextual replacement under compatible effect permissions.

### 4.4 Proof Composition: Virtual Inside, Direct ABI at the Boundary

1. **Curried multi-relation squares inside passes and `*.opt.disp` overlays ("virtual" composition):**
   Local proofs avoid existential composite relations $R_1 \odot R_2$ by currying witnesses directly, extending `RelCell` / `RelPaste` (`lib/virtual_double/cell.disp`) and `ReprCell2` (`lib/virtual_double/repr.disp`) with proposed multi-ary cells such as `RelCell2`:
   ```disp
   // Proposed multi-ary relation cell (extends `RelCell` in `lib/virtual_double/cell.disp`)
   RelCell2 : {A1 : Type_0, B1 : Type_0, A2 : Type_0, B2 : Type_0, C : Type_0, D : Type_0,
   	R1 : A1 -> B1 -> Type_0, R2 : A2 -> B2 -> Type_0, S : C -> D -> Type_0,
   	f : A1 -> A2 -> C, g : B1 -> B2 -> D} -> Type_0 :=>
   	{a1 : A1, b1 : B1} -> R1(a1, b1) -> {a2 : A2, b2 : B2} -> R2(a2, b2) -> S(f(a1, a2), g(b1, b2))
   ```
2. **Direct ABI collapse & GC-aware rely-guarantee at function boundaries:**
   Every compiled function collapses its internal pass chain into **one uniform `DirectABI` contract** relating source values directly to machine registers and memory (never exposing intermediate dialects), so functions compiled by different pipelines, handwritten runtime helpers, and `*.opt.disp` views link cleanly:
   - **Caller guarantee (= Callee rely):** passes a valid `TreeCtx`, valid non-overlapping `Buf` byte ranges, 16-byte stack alignment with stack-limit headroom, valid callee-saved registers, and valid GC root-slot bitmasks at call safepoints.
   - **Callee guarantee (= Caller rely):** preserves callee-saved registers, caller's stack frame, caller's private `Scratch(r)`, untouched disjoint `Buf` ranges, and **logical tree values across moving GC relocation**.
   - **Consistent GC model:** Because `lib/x86/elf64.disp:3220` uses a moving/compacting Cheney GC (`boot/disp-boot/src/tree_ctx.rs:48` refreshes live pointers), `TreeCtx` is **logically immutable, not physically append-only**. `DirectABI` models each call/allocation safepoint with a GC relocation morphism preserving logical trees (backed by static GC root-slot bitmasks for mixed boxed/unboxed frames). `Scratch(r)` is lexically scoped and bump-freed (never relocated by Cheney GC).
   - **Concrete ABI conventions (pinned in M1–M2):**
     - `Trap` return channel does **not** depend on `R15` (`TreeCtx`) when `R15` is freed in pure scalar/buffer leaf loops (uses an explicit status register/flag return convention).
     - Flat tuples with >2 scalars return via a caller-allocated stack return area (or multi-register internal convention).
     - Closures (`clos`) and `ApplyDyn` use a uniform indirect-call descriptor convention.

### 4.5 Per-Function Content-Addressed Cache

Aligned with `ArtifactKey` (`lib/wire/code_slot.disp:10`), each compiled function is keyed by:
`canonical_body + abi_id + repr_sig + callee_signatures + inlined_bodies + intensional_callee_bodies + handler_set + runtime_id + pass_list + target + compiler_checker_id + proof_policy`.

Cached artifacts are authenticated against the active key (or rechecked on load), and hot replacement updates call-table entries safely without clobbering active call frames.

---

## 5. Preserving Semantics, Runtime Wins & Search

### 5.1 Exact Disp Semantics

- **Demand / laziness:** Tree Calculus ignores discarded arguments (`lib/machine.disp`). Eager lowering wraps any discarded-candidate argument that may `div` **or** `trap` in an explicit delayed region so native code never diverges or traps where source Disp succeeds.
- **Intensional reflection:** Functions inspected as data preserve their exact original observable tree; caching tracks intensional callee-body dependencies explicitly.

### 5.2 Keeping and Generalizing Existing Speed Wins

- **Unboxed scalars & register allocation:**
  - Arbitrary flat scalar/buffer tuples in internal worker signatures (retiring legacy 2-scalar `U64PairRet`/`U64PairLet`/`U64PairBox` limits; directly helps big-int loops such as `pidigits`).
  - Linear-scan / graph-coloring register allocation across x86-64's 16 GPRs (`lib/x86/isa.disp:17-20`: reserving `RSP` + `R15` leaves **14** allocatable GPRs with `RBP` allocatable as in `lib/legacy_compiler/fo_x86.disp:16`, rising to **15** when `R15` is freed in pure scalar/buffer leaf loops) + 16 XMM/YMM registers, and AArch64's 27 X + 32 V registers (`V0..V31` / `F64` added to `lib/aarch64/isa.disp` in M6).
  - Static GC root-slot bitmasks for mixed boxed/unboxed stack frames at safepoints.
- **Zero-copy byte buffers (`BufIO`):**
  - General handler protocols for any combination of read-only `Buf(RO)` and linear read-write `Buf(RW)` ports (retiring the 3 hard-coded signature probes in `lib/frontend/cli.disp`).
  - Loop-hoisted bounds facts and consistent OOB semantics across evaluator and native emitters.
- **Lexical scratch arenas (proposed `ScratchRegion`):**
  - Nested lexical scopes threading linear `Tok(Scratch(r))`, with non-escape enforced structurally on both x86-64 and AArch64 (preserving the 0.21×–0.35× C speed on `binarytrees`).

### 5.3 Higher-Order Ladder & Tiered Effects

- **Higher-order calls** lower along a four-rung ladder (reporting which rung fired):
  1. Static specialization (known callee)
  2. Closed tagged switch (small finite set of callees)
  3. Flat native closure
  4. Proposed `ApplyDyn` evaluator fallback
- **Effects** lower by resumption tier:
  - `Tail1` (tail-resumptive, single-shot) → direct calls / evidence-passing (unlocks compiling `cli_main` natively).
  - `Affine01` (0- or 1-shot, e.g. early exit / exceptions) → tagged returns with `Release` cleanup.
  - `Multi` (multi-shot continuations) → isolated to `Mode.FP` / evaluator.

### 5.4 Search, Synthesis & External Solvers (`GOALS.md`)

- **Fault-order-safe sub-block extraction:** Arbitrary convex sub-block extraction can change the first fault or turn a fault into fuel exhaustion (`lib/wire/graph.test.disp:126-137, 198-212`). Extraction for search therefore requires `order_preserving_box` (or a checked commutation witness).
- **Adapter for existing search IRs:** Existing search tools (`lib/search/egraph.disp`, `lib/wire/synth_cert.disp`, `lib/wire/evolve.disp`) operate on `WExpr` / `BitExpr`; an explicit adapter connects them to structured blocks before migrating them.
- **Candidate verification:** Rewrite proposals either emit replayable hint traces checked by `CheckSpec`, or — for raw-byte proposals — pass mandatory `--audit-asm` validation.
- **Solvers stay outside core `Refines` IR:** Compile-time solvers (e.g. SAT for register coloring, bounds discharge, or finite proof search) act as **untrusted external hint/certificate producers** feeding `CheckSpec`, not executable compiler dialects. Note that `lib/search/sat.disp` currently hardcodes fuel 64, conflates conflict with timeout (`None`), and emits no UNSAT trace — any future SAT/SMT integration (post-M5) must separate `Sat(model)` / `Unsat(proof_trace)` / `Unknown` and prove CNF-encoding correspondence.

---

## 6. Staged Bootstrap & Migration Roadmap (M0 → M7)

| Milestone | Scope | Exit Gate |
|---|---|---|
| **M0 — Clean Boundary** | Split byte-decoding out of `lib/x86/verify.disp` so **all** `lib/wire/*.disp` files (including `x86_regalloc.disp`, `synth_cert.disp`, `x86_loop_proof.disp`, and the 7 `lib/wire/*.test.disp` files) have zero transitive import of `lib/legacy_compiler/`; add raw-compatible wire data layer (`lib/frontend/module.disp` `filter_raw_items`); add CI hygiene guard + register `COMPILER_PLAN.md` in `ACTIVE_DOCS` (`scripts/repo-hygiene.py`); record reproducible baseline commands and per-phase self-build timings. | `scripts/compiler-inputs.awk` reports zero `lib/wire/` → `lib/legacy_compiler/` imports across all `lib/wire/*.disp`; `repo-hygiene.py` passes; baseline script & phase timings recorded. |
| **M1 — Hard Go/No-Go Vertical Slice** | First-order `AnyOp` + stage-mask structured block container in `lib/wire/` + `word`/`ctl`/`mach`/`x86` + extended `lib/x86/eval.disp` + universal encoder proofs for emitted subset + real `Refines` / `CheckSpec` proofs on arithmetic kernels (`sum4`, `synth_cert`). | **Stop & redesign** if: (a) certificate checking exceeds **10%** of a full end-to-end build (source text to ELF file; also tracked as ms per block), (b) cold kernel check of M1 proofs exceeds **15 s** or **2 GiB RSS** (baseline reference: `arith_op_reflect` ~6.2 s cold), (c) corrupted-hint / unsound-pass negative controls are not rejected & rolled back, or (d) the first-order checker + pass driver fails native extraction under `lib/legacy_compiler/`. |
| **M2 — Trees, Linking & Cache** | `data` dialect + `DirectABI` (with GC relocation morphism & root bitmasks) + per-function linking + authenticated `ArtifactKey`-aligned function cache (`disp_lex`, `sha256_hex`). | Shared helpers emitted once (measurable dedup reduction); cross-function `DirectABI` call + GC relocation test passes; stale-cache negative tests (body/signature/guard/pass/ABI change) reject reuse; warm single-function edit rebuilds only affected functions. |
| **M3 — Benchmark Parity** | Flat multi-scalar tuples, `float`, `buf` (`BufIO`), `scratch` (`ScratchRegion`); temporary IO & certified extraction bridge (`certify_extraction`) until M4's frontend sidecar lands; final-artifact relocation/layout binding. | All 10 CLBG benchmarks byte-exact, within 5% of legacy runtime (push toward ≤1.5× C); median build **<2.5 s**; validation **<10%** of build; peak RSS **<1 GiB**; `BufIO` OOB parity + `Scratch` escape-rejection + post-IO/mutated-`Buf` trap-rejection tests pass. |
| **M4 — Higher-Order, Effects & Native CLI** | `fun` + `eff` (`Tail1`/`Affine01`/`Multi`), certified `Tree ↔ CoreIR` (`PreCir`) frontend sidecar (`mod_cache` V2 → V3). | Compile `lib/frontend/`, `lib/compiler/`, and `cli_main` natively; certified `Tree ↔ CoreIR` check passes; laziness (discarded `div`/`trap` arg) and intensional-reflection tests pass. |
| **M5 — Verified Self-Host Fixpoint** | Legacy builds A → A builds B → B builds C. | Uncached `SHA-256(B) == SHA-256(C)`, **plus** independent proof replay, `--audit-asm` green on B/C, `scripts/test-bootstrap-seed.sh` green, full native view coverage, `bin/disp-native` **<10 MB**, seeded self-build **<60 s**. |
| **M6 — AArch64 & GPU** | Shared `mach` → AArch64 (`V0..V31`/`F64` ISA, `Buf`, `Scratch`, AArch64 ELF64 emitter); `simt` → `GKernel`/SPIR-V (fixing `lib/gpu/eval.disp` OOB mismatch). AArch64 may be pulled ahead of M4/M5 if ARM64 compute is prioritized. | AArch64 standalone ELF64 binaries match x86-64 on CLBG/core tests; GPU kernels match CPU reference with consistent OOB semantics across evaluator and SPIR-V emitter. |
| **M7 — Cutover & Retirement** | Flip default `disp build` / `disp self-build`, update Stage-0 Rust bootstrap (`boot/disp-boot/src/lib.rs`), `scripts/compiler-key.sh`, `scripts/web-kernels.disp`, `scripts/native-view.disp`, CI workflows, and proof suites. | Clean Stage-0 rebuild green; zero remaining `lib/legacy_compiler/` imports anywhere in repo; retire `lib/legacy_compiler/` after one release window. |

---

## 7. Milestone Measurements

Local 16-core Linux x86-64, one process, memory-capped with `systemd-run --user --scope -p MemoryMax=…`. The machine was running other jobs, so wall times are upper bounds.

### M0

| Check | Command | Result |
|---|---|---|
| No `lib/wire/` or `lib/compiler/` file reaches `lib/legacy_compiler/` | `python scripts/repo-hygiene.py` | 0 of 45 files (10 before the split), 1.2 s for the whole script |
| The split leaves the compiler unchanged | `bin/disp-native self-build -o <out>` | 156 s wall, 1390 MB peak, output byte-identical to the previous `bin/disp-native` |
| Fixed cost of any cold proof run | `DISP_MOD_CACHE=0 bin/disp-native --verify <file importing only lib/surface.disp>` | 4.2–4.5 s CPU, ~120 MB |

### M1

**Verdict: the end-to-end theorem is proved, but gate (b) fails by a wide margin on time.** Gates (c) and (d) pass; gate (a) is an estimated pass (backend-only benchmark so far). "Cold" means every import is proved again; CPU and wall time agree within a few percent.

| Gate | Result | Measured |
|---|---|---|
| (a) Checking ≤ 10% of an end-to-end build | Estimated pass (backend-only benchmark so far) | about 0.002–0.005 ms per block; 0.18 ms for 41 blocks, compared against 1.3 s for a separate warm `examples/hello.disp` full build (pending a same-workload full build in M2/M3) |
| (b) Cold check of the M1 proofs ≤ 15 s and ≤ 2 GiB | **Fail on time**, passes on memory | 1,639.8 s CPU (1,651.7 s wall) and 1,119 MiB for everything up to `compile_ok.test.disp` (down from 1,686 s / 1,152 MiB, with in-process `edges` replay cut from 551 s → 0.00 s); 102.5 s and 392 MiB for `run_proofs.disp` alone |
| (c) Corrupted hints and wrong passes rejected and rolled back | Pass | `lib/compiler/compiler.test.disp`, 55/55 |
| (d) Checker and pass driver extract to native code | Pass | `scripts/test-compiler-native.disp`: the whole back end is 107 functions, 134,344 bytes; it agrees with the interpreted one, and `sum4`, `mix_loop`, `swap_loop` and `redundant` return the right words on the processor |

Gate (a) was first measured against the back end alone, where checking is 31–53% of the time. That is the wrong yardstick: the whole back end takes well under a millisecond, and a build is dominated by parsing, loading and linking. Decision: keep the symbolic check, which covers every pass and the lowering at once, and track its cost per block and as a share of full builds. It is worth revisiting only if a full build gets near the cost of its checks.

Native cycles at 3.8 GHz (`bin/disp-native run --raw --allow-all-io scripts/test-compiler-native.disp`):

| Program | All passes | Lowering | One check | Whole back end | Check per block |
|---|---:|---:|---:|---:|---:|
| `mix_loop`, 6 blocks | 16,188 | 31,426 | 40,964 | 91,504 | 0.0018 ms |
| `mix_chain(8)`, 41 blocks | 161,766 | 493,126 | 700,416 | 1,539,988 | 0.0045 ms |

The code is checked once, against the program that came in, which also covers every pass; passes are checked one by one only if that fails. Label lookups in association lists make lowering and check superlinear in the number of blocks.

Gate (b), before (`101edb38b7e6` on a compiler built from `b4b8c2d08fec`) and after the Step 1–2 runtime/loader/search fixes (`bin/disp-native` rebuilt via `self-build`), each file cold with all its imports (`DISP_MOD_CACHE=0 bin/disp-native test --verify <file>`, capped via `systemd-run --user --scope -p MemoryMax=4G -p MemorySwapMax=1G`):

| File | Before (`101edb38b7e6` on `b4b8c2d08fec`): CPU, RSS | After: CPU (Wall), Peak RSS |
|---|---:|---:|
| `lib/compiler/run_proofs.disp` | 111.8 s, 356 MiB | 102.5 s (103.8 s), 392 MiB |
| `lib/compiler/compile_ok.test.disp` (with step laws) | 1,686 s, 1,152 MiB | 1,639.8 s (1,651.7 s), 1,119 MiB |
| `lib/virtual_double/reflect.test.disp` | 21.2 s, 250 MiB | 23.6 s (23.9 s), 249 MiB |
| `lib/x86/proofs_fo.test.disp` | 63.9 s, 266 MiB | 62.2 s (62.8 s), 262 MiB |
| `lib/wire/x86_loop_proof.test.disp` | 114.9 s, 296 MiB | 114.6 s (116.0 s), 272 MiB |
| `lib/wire/bit_proof.test.disp` | 102.1 s, 361 MiB | 105.0 s (106.5 s), 336 MiB |
| `lib/x86/encoding_proofs.test.disp` (new universal byte/rel32/u64 proofs) | – | 68.1 s (68.6 s), 322 MiB |

Before/after comparison for the earlier proof-sharing work (`lib/wire/refines.disp` 18.2 s, `lib/wire/block_proofs.disp` 18.7 s, `lib/compiler/check.disp` 16.9 s, `lib/compiler/check_spec.disp` 22.0 s, `lib/compiler/check_proofs.disp` 54.6 s) remains unchanged in character; `bit_proof.test.disp` and `reflect.test.disp` vary by a few percent with host load (measured at load average ~7–8). About 4.5 s of every row is the fixed cost from the M0 table.

Profiling the 16× post-import trivial-declaration slowdown and the 1,686 s cold run exposed four distinct causes:

1. **Per-declaration $O(N)$ scans in `auto.disp` caused the 16× trivial-decl slowdown (~0.1 s → ~1.6–2.05 s after importing `x86_step_laws.disp`).** `clear_facts`, `ambiguous`, and `lemmas_in` scanned every imported `ENV_PI` fact and called `occurs` ~218 times per declaration. Fixed in `lib/theories/auto.disp` via incremental `AutoMeta` tracking plus a single-pass DAG `ValTrie` (`occurring_in_trie`), and hoisting repeated `DecEq` cuts (`ShareCuts`). Trivial declarations after importing `x86_step_laws.disp` dropped from 1.6–2.05 s to 0.00–0.06 s (35–50× faster: e.g., in `compile_ok.disp` `_code` is 0.03 s, `_holds` 0.07 s, `_ops64` 0.00 s; in `compile_ok.test.disp` `sum4_code` is 0.04 s, `_sum4` 0.00 s).
2. **`pack_elf_dag` wiped `APPLY_MEMO` and `ROOT_MEMO` on every cached module save, and `cert_walk(t)` was evicted across GC ticks.** In `lib/x86/elf64.disp`, `pack_elf_dag` reused `OFF_GC_EPOCH` for its forwarding table, invalidating all memo tables whenever a module cache entry was written, and the 2K-node `ROOT_MEMO` admission threshold (`ShrImm 11`) let small calls collision-evict expensive certificate replays. In `lib/frontend/loader.disp`, `cert_walk(t)` was rebuilt inside `checkpoint_cert` instead of pinned, so `(cert_walk(t), dep) -> true` missed `ROOT_MEMO`. Fixed with a dedicated `OFF_FWD_EPOCH` (`2728`), `ShrImm 16` (64K-node threshold reducing collision pressure on certificate replays), and `cert_walk_pinned`. In-process imported-certificate `edges` replay dropped across the board: `x86_acts.disp` 27.2 s → 0.2 s, `x86_writes.disp` 75.4 s → 0.3 s, `x86_step_laws.disp` 167.0 s → 9.4 s, `compile_ok.disp` ~350 s → 28.5 s, and `compile_ok.test.disp` 551 s → 0.00 s (total `edges` across all 17 modules: 39.7 s). Note: a fresh process loading a warm `mod_cache` still replays the imported certificate DAG once per process in `core/kernel.disp` (~350–413 s on `compile_ok.disp`).
3. **Silent loops on missing `_names` entries.** Fixed with `missing_names_hint` in `lib/frontend/loader.disp` (and an equation-fallback depth cap `eq_d = 4` in `lib/theories/auto.disp`), so omitting an imported typed helper reports `missing typing facts in scope — add to _names: <name>` instead of searching silently (`scripts/test-native-cli.py` regression test).
4. **Where the remaining 1,640 s cold time actually goes (data-driven Step 2.3 & Step 3 decisions).** In the cold `compile_ok.test.disp` profile, `compile_ok.disp` accounts for 826.0 s (482.3 s elaboration, 44.1 s `c1`, 271.0 s `c2`, 28.5 s `edges`), dominated by `runs` (162.3 s), `reaches` (231.2 s), `return_halts` (99.4 s), `exactly` (74.7 s), `accepted` (51.3 s), `x86_exact` (48.8 s), and `x86_refines` (30.0 s), all running interpreted in the pure-Disp `auto` searcher and `core/kernel.disp` `eff_engine`.
   - **Layer-2 Trie checker (Step 3) skipped:** profiling `SixBucketStore` (`Env` linear scans in `core/kernel.disp`) measured **0.015%** of `eff_engine(ret_law)` and **0.22%** of the full run. Linear `Env` lookups are not a bottleneck, so wiring a trie-backed Layer-2 checker would add complexity without moving cold time.
   - **Optional C dev fast-checker (`core/chk/disp_chk.c`, Step 2.3) deferred:** `disp_chk.c` implements all 17 `min_kernel.disp` rules (omitting production `StepGoal` tag 5 and `MemoEval` tag 12, and targeting `min_kernel.lock.json` over standalone `.dcert` files rather than `core/kernel.disp` in-process). Adding a parallel non-canonical production C checker carries drift risk and still wouldn't touch the ~482 s `auto.disp` elaboration phase. The cleaner native path to cut Gate (b) time is JIT-compiling `core/kernel.disp`'s `eff_engine` (and hot `auto.disp` paths) as `@x86` views in `CLI_SELF_JIT_TARGETS`, plus keeping `runs`/`reaches` from re-elaborating with 226–312 transitive deps.

Gate (b) honest status: **still fails the `≤ 15 s` cold target** (`1,639.8 s` / `27.3 min` cold, though the 16× trivial-decl slowdown and in-process `edges` replay regressions are fixed).

What is proved:

- `accept_ok` (`lib/compiler/run_proofs.disp`): if the check accepts, the code ends with whatever the source returns, for every target table and every relation closed under the target's four kinds of step.
- `op_law`, `jmp_law`, `br_law`, `ret_law` (`lib/compiler/x86_step_laws.disp`): the x86-64 evaluator `lib/x86/eval.disp` has those four steps, for every program made of emitted instructions and every ALU.
- `x86_refines`, `x86_exact` (`lib/compiler/compile_ok.disp`): if the check accepts code for a word program, then whatever the program does in `n` blocks on four argument words, `x86_exec` with some fuel ends in a status that `Refines` it. If the program returned, that is `ExactRefines`: the same value, and memory unchanged. The hypothesis `Accepts` is the part of `x86_checks` that compares the code with the program; the theorem does not need the program to be well formed. `lib/compiler/compile_ok.test.disp` checks the hypotheses for `sum4`, `mix_loop` and `swap_loop` and evaluates both sides on `sum4`.
- **Universal byte, signed `rel32`, and 64-bit immediate encoding roundtrips (`lib/x86/encoding_proofs.disp`, `lib/x86/encoding_proofs.test.disp`):** proved directly under `core/kernel.disp` (zero axioms, 68.1 s cold):
  - `u8_lt_256`, `u8_ge_256_false`, `u8_msb`, `u8_roundtrip`: every `U8` byte (all 256 values) encodes `< 256`, passes `tv_take_byte`, preserves its sign bit (`>= 128`), and decodes via `tv_byte_to_u8(u8_to_nat(u)) == u`.
  - `rel32_sext_roundtrip`: `tv_le4_to_rel32_sext` recovers the exact sign-extended 64-bit displacement from `x86_u64_le32` across all $2^{32}$ 32-bit displacements.
  - `u64_le64_roundtrip`: decoding the 8 little-endian bytes emitted by `x86_u64_le64(w)` recovers `w` across all $2^{64}$ 64-bit immediates.

What is not proved:

- **Remaining byte-encoder pieces.** `lib/x86/encoding_subset.test.disp` exhaustively checks every register pair, shift count, and condition code of the emitted instructions, while `lib/x86/encoding_proofs.disp` proves the `U8` byte, `rel32` sign-extension, and 64-bit immediate roundtrips universally. Unary `AddImm32`/`SubImm32`/`CmpImm32` immediates (`tv_le4_to_nat`), full instruction-stream `tv_decode_one` dispatch, and two-pass BST jump patching remain example-tested, and `compile_ok.disp` still proves refinement over `XInstr` rather than raw bytes.
- **Runs that never return.** `x86_refines` allows any fuel, so for a source that has not returned after `n` blocks it holds already at fuel 0. It does not say that the code also runs forever.
- **Typing of the code.** The theorem takes code of type `Code` (emitted instructions with well-formed operands). A given program is checked at that type by the kernel; that `x86_checks` implies it for all programs is not proved.
- **More than four arguments, stack slots, calls, memory access:** outside the emitted subset.
- **`synth_cert` as a kernel.** `sum4`, `mix_loop`, `mix_chain`, `swap_loop` and `redundant` are covered.

Before M2:

1. Cut Gate (b) cold time dramatically: JIT-compile `core/kernel.disp`'s `eff_engine` (and hot `auto.disp` loops) as `@x86` views in `CLI_SELF_JIT_TARGETS`, and eliminate the `retry=2` / 226–312 transitive-dep blowup on `runs`, `reaches`, `return_halts`, `accepted`, `exactly`, `x86_refines`, and `x86_exact` in `lib/compiler/compile_ok.disp`.
2. Close the remaining byte-encoder gap from `XInstr` to emitted bytes (`tv_decode_one` instruction dispatch + two-pass offset patching + unary `imm32`).
