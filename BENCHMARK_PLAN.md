# Benchmark Unification Plan (`BENCHMARK_PLAN.md`)

> Reorganizing Disp's 40-language benchmark suite (`bench/suite/`) and `/status` views around four plain evaluation axes — specifying strict evidence, identity, clock, statistical, and accelerator contracts first, then adding semantic proof-depth checks, budgeted boundary regressions, coherent views, and a guard-verified optimization loop aligned with `GOALS.md`.

### Glossary & Conventions

- **Core runtime tasks**: The 15 runtime tasks in `bench/suite/tasks/` with `optional = false` (10 `D1` numeric/systems tasks, 4 dynamic tasks, plus `helloworld` startup); 7 additional runtime tasks carry `optional = true` (`dpll_sat`, `graph_scc`, `vm_interp`, `sha256`, `http_loopback`, `deltablue`, `verify_lcp`).
- **Verification Tiers 0–6**: `T0` static policy / ELF shared libs / `strace`; `T1` public oracle vectors; `T2` holdout oracle vectors; `T3` seeded differential fuzzing; `T4` cross-profile equivalence & anti-shortcut scaling; `T5` sanitizers (ASan/UBSan); `T6` negative proof mutation.
- **Astra + Neon**: The dual AI code-audit panel (`gpt-6.3-astra` and `gemini-4-neon`, configured in `bench/suite/assurance/review.py`).
- **New planned identifiers (not yet in `schema.py`)**: `evidence-v1` (unified verification artifact), `bench-suite-gpu-snapshot-v2` (decomposed GPU snapshot), `obligations.toml` (task-owned semantic proof contracts), `proof_scope` (per-implementation obligation manifest), `max_supported_n` (optional per-implementation domain cap parsed by `load_impl` in `schema.py`), and `verified:kernel` / `verified:full` (optional paired partial-vs-full proof variants).

---

## 1. Motivation & Core Problem

`GOALS.md` defines Disp's evaluation target: write a specification in the type system, use the proof/reassignment checker as a hard `1 / 0` validity gate, and score valid programs on the resource axes that matter (speed, memory, program size, build/check speed, and accelerator cost) so humans and automated search can verify that a candidate program is genuinely better.

Today `bench/suite/` captures substantial empirical data across **40 languages** and **22 runtime tasks**, but six structural defects — confirmed against the live codebase — limit what can be concluded safely:

1. **Broken verification evidence, fail-open eligibility & proof-credit leaks**:
   - `score.py:229–233` expects top-level `results`, whereas `gate.py:413–421` nests results under `verification` and puts `T6` in a separate object. Missing `T1–T3` reports default to `passed = True` (`score.py:267–269`), `T4` omits `variant` (`verify.py:1458–1467`) while `score.py:305, 355` hardcodes `tier4_passed = not pspec.unsafe`, inapplicable `T5` sanitizers can report `passed: true` (`verify.py:1332–1336`), and profile summaries hardcode `tier1_3_passed = True` (`score.py:345–387`).
   - Winner eligibility fails open: `verify.py:1130–1141` normally checks one runnable profile for `T0–T3`, and `aggregate.py:763, 769` rejects only `verified is False`, allowing builds with absent/untested verification to compete. Furthermore, `runner.py:1403–1426, 1542–1577, 1749–1803` checks normal outputs and binary digests only on block 0, can skip JIT verification when ordinary `verified` is already set, and trusts stderr `ITER_NS` without independent workload reconciliation (while `gate.py:193–205` checks only positive values, count, and final output).
   - `score.py:105–112, 145–147` grants `formal-proof` credit (multiplying source hazard by `0.06 × 0.14 = 0.0084` before AI blending and additive compiler hazard, and lifting the 86-point cap) whenever `(track == "verified" or profile_requires_verified) and is_verified_source and dependent-verified and not has_unsafe`. Of **152** `is_formal_proof` cells, **98** are non-`verified` profiles (**45 `dev`, 45 `opt`, 8 `max`**): **44** skip proof checking entirely (`disp` 16 via `--raw` at `disp/lang.toml:43`, `bend2` 14 omitting `--verdict` at `build_bend2.py:24`, `dafny` 14 via `--no-verify` at `build_dafny.py:313`) and **54** omit strict verified-profile policy/validator flags (`lean4` 24 incl. `8 max` omitting `-DwarningAsError=true` at `build_lean.py:73,129–139`, `verus` 16 omitting `--no-cheating` at `verus/lang.toml:84–150`, `omega` 14 omitting `--validator` passes at `build_omega.py:193–199`).
   - Cache identities omit key inputs: exact AI review keys (`review.py:40–61`) omit `track` and effective compiler flags even though the prompt includes them (`review.py:74–98`), source-fallback audits (`review.py:293–317`) key only on `(source_sha256, model_id)`, and `runner.py:2773–2792` (`--skip-cached`) omits effective flags, dependencies, and execution conditions.
2. **Incoherent build & execution-class mixing**:
   - `/status` summaries (`build-lang-benchmarks.mts`) can pair a `verified` profile's assurance (Disp `96.4`, Lean 4 `89.2`, Rattle `88.9`) with an `opt` build's speed (whose own profile assurance is `79.4`, `73.9`, `78.6`) and the fastest rebuild across any profile, and `aggregate.py:780–791, 1595–1614` substitutes `verified` builds for missing `strict-algo` `opt` builds or carries forward stale JIT/PMU/compile-memory metrics across variant replacements.
   - `build-lang-benchmarks.mts:847–858, 1195–1223` selects the fastest variant per `(lang, task)` without filtering badges: across the Wave 9 snapshot, **117 `par` variants** drive the fastest pick in **47/643** full-matrix `(lang, task)` pairs (**111 `par` variants** and **46/400** pairs in the `D1` builder loop), running unpinned while the GCC baseline defaults to CPU 0 pinning when `taskset` is available (`runner.py:1588–1634, 2565–2569`).
3. **Incompatible clocks, cross-suite edit mixing & startup double-counting**:
   - `amortization.ts:207` computes $T(E, K, W) = C_{\text{cold}} + E \cdot C_{\text{edit}} + K \cdot (S_{\text{startup}} + W \cdot r_{\text{steady}})$, but `scaleFuncs`/`scaleGenerics`/`scaleTypes` export **`cpu_ms`** (`aggregate.py:1140–1145`), and `D6` (`build-lang-benchmarks.mts:2042–2077`) selects the fastest leaf per available stress suite and takes geometric means across suites. `amortization.ts:184–203` also substitutes `compileMs` for missing edits, can infer zero build cost from missing data, adds `S_startup` onto fresh-process speed ratios (`build-lang-benchmarks.mts:962–971`), and can use tail medians from `no-steady-state` / `slowdown` JIT runs (`stats.py:575–596`).
4. **Statistical & accelerator (GPU) measurement gaps**:
   - `stats.py:170–241` (`paired_ratio_bootstrap`) computes the point ratio from **all** observations while resampling matched `(block, round)` pairs (allowing a point estimate outside its own 95% CI), resamples shared blocks with no matching rounds independently (`stats.py:199–203`), and falls back to independent bootstrap when blocks do not overlap (`stats.py:228–236`). Campaign-level bootstrap geometric-mean CIs already exist in `stats.py:1462–1497`, but `/status` aggregate export drops them (`aggregate.py:898–913`), reports no worst-case ratios, and `stats.py:1289–1306` omits failed trials from timing denominators.
   - Wave 9 added opt-in CPU-pool and CUDA backends (`bend2_par`, `bend2_cuda`, `c:nvcc`) plus a reproducible GB10 snapshot (`bench/suite/gpu-cuda-snapshot.json`). On small `bench` tasks (`fannkuchredux`, `mandelbrot`, `merkletrees`), fresh-process `cold_wall_ms` is **175.0–183.8 ms** for `bend2_cuda` (**171.9–212.3 ms** on `heavy`, and **379.9 / 1,300.5 ms** on `spectralnorm`) and **296.3–303.3 ms** for `c:nvcc` (**303.4 ms** on `spectralnorm` `bench`; **296.5–338.0 ms** on `heavy`); initialization itself is not yet isolated. **`c:nvcc`-only** synchronized post-init workload iterations (`in_process_iter_ms`, including host prep/reduction with `cudaMallocManaged` allocated before the loop) run **0.058–37.6 ms**. The core harness still lacks enclosing-vs-nested GPU timing boundaries, device memory/counter fields, and `bend2_cuda` in-process iteration timing.
5. **Unmeasured tail & semantic proof-depth blind spots**:
   - Large slowdowns appear in **both** core tasks (Disp `strict-algo` `fannkuchredux` is **842×** GCC; verified `merkletrees` is **303×**) and the 6 optional tasks Disp implements (**339.0×–7,250.0×** GCC; Disp has no `http_loopback` implementation).
   - Most of the 29 existing `T6` proof mutations alter theorem/spec statements (e.g., `impls/lean4/lru/verified/impl.toml:7–10`) rather than implementation logic, the schema permits only one mutation per implementation (`schema.py:146–152, 377–391`), and only 2 of Disp's 9 verified implementations declare any `T6` mutation.
6. **Incremental wrapper asymmetry & doc drift**:
   - C cold builds invoke `gcc` directly while incremental builds invoke Python `bench/suite/langs/c/incr_build.py` (including wrapper startup, dependency scanning, and state management as unisolated overhead inside elapsed time at `runner.py:2230–2254`). `bench/suite/README.md` lags current `T0–T6` tiers and opt-in/GPU backends (`SCHEMA.md` already documents variants and cgroup fields).

---

## 2. Four-Corner Organizational Taxonomy & Time Accounting

Every benchmarked implementation starts from a specification and builds an executable artifact that runs on hardware. Rather than adding competing composite scores or pseudo-physical units, we organize the suite around **four plain navigation corners**, acknowledging that real metrics interact across corners (e.g., proof checking affects both assurance and build latency; allocation affects speed and memory):

| Axis | Model / Authoring Side (per edit) | Hardware / Artifact Side (per run) |
| --- | --- | --- |
| **Fidelity & Footprint** | **1. Source Footprint** — submission, local library, proof, and `.opt.disp` code authored and maintained | **2. Assurance & Conformance** — verifiable evidence that one specific build obeys its specification across its domain |
| **Latency & Resources** | **3. Build & Edit Cost** — elapsed time, CPU effort, and peak memory to check, prove, compile, and rebuild | **4. Execution Cost** — cold and steady-state latency, instructions, host & device memory, binary size, and cross-arch portability |

Existing `CapabilitiesView.svelte` (4 chart modes) and `CrossoverView.svelte` drill down beneath these four corners; `D1`–`D6` remain workload-category tags rather than top-level silos.

### Dimensional Honesty & Time Equations

- **Current website amortization equation** (`website/src/lib/status/amortization.ts:207`):
  $$T_{\text{web}}(E, K, W) = C_{\text{cold}} + E \cdot C_{\text{edit}} + K \cdot \big(S_{\text{startup}} + W \cdot r_{\text{steady}}\big)$$
  where $W$ is C-equivalent compute work in seconds.
- **Unified elapsed-time equation (covering fresh CPU runs, persistent/GPU jobs, and one-time optimization overhead)**:
  $$T(c;\; E, P, K) = C_{\text{cold}}(c) + C_{\text{overhead}}(c) + E \cdot C_{\text{edit}}(c) + P \cdot S_{\text{init}}(c) + K \cdot T_{\text{job}}(c)$$
  - For unmodified builds, $C_{\text{overhead}}(c) = 0$; for automated `.opt.disp` optimization (§5.2), $C_{\text{overhead}}(c)$ explicitly charges search + verification overhead (spread over $K$ deployed jobs by the equation itself).
  - For fresh CLI invocations where only enclosing fresh-process wall time is measured, set $P = 0$ and use that enclosing wall time directly as $T_{\text{job}}(c)$ (zero extra $S_{\text{init}}$ charge, preventing startup double-counting). Separate $P \cdot S_{\text{init}} + K \cdot T_{\text{job}}$ is used only when process/runtime init is independently measured and `jitClass` confirms steady state.
  - For GPU/persistent runtimes, $P$ counts context/process starts and $K$ counts synchronized post-init workload jobs (with nested device event timing separating GPU kernels from host prep/reduction). In v1 (`gpu-cuda-snapshot.json`), fresh-process GPU wall times remain descriptive until Phase 1 isolates initialization.
- **Strict unit discipline**:
  1. Every term in $T$ **must** be **elapsed wall-clock time** measured on the same coherent build $c$ (or explicitly tagged as a single-suite synthetic compiler-stress estimate when $C_{\text{edit}}$ comes from one declared `D6` suite). Because `scaleFuncs`/`scaleGenerics`/`scaleTypes` currently export `cpu_ms` and `D6` blends across suites, $T$ is **not** dimensionally consistent until Phase 1 exports wall-clock timings for all three stress suites, attributes `C_edit` coherently, and removes zero/compile-time fallbacks in `amortization.ts`.
  2. `cpu_ms`, source bytes, binary bytes, host/device MiB, and assurance scores are **never** summed into $T$; they act as separate axes, hard constraints, or explicit filters.
  3. **Correctness is conformance to a spec, not entropy**: a deterministic miscompilation has zero conditional entropy yet is wrong.
  4. **Explicit index vs. CI distinction**: `bench/suite/assurance/model.toml` is a versioned **assurance index** (`A = clamp(1, 99, 32 - 26.5 * log10(lambda_total))`, capped at 86 without audited formal proof), where only the dual AI layer is Platt-calibrated (50 constructed cases across 10 languages). Its `[lo, hi]` interval is a **heuristic uncertainty band** (to be renamed from "credible interval" in `score.py:4` and `model.toml:11`), visually distinct from bootstrap confidence intervals (`ratioCi95`). Existing website composites (e.g., 50/20/15/15 weights in `build-lang-benchmarks.mts:1063–1070`, renormalizing if startup is missing) are explicit preference weights; we add no new composite score.

---

## 3. Current Measurement Inventory (Wave 9 Verified Snapshot)

**Snapshot provenance** (`website/src/lib/status/bench-suite.json`, `bench/suite/assurance/scores.json`, `bench/suite/gpu-cuda-snapshot.json`, plus live manifest discovery):
- **Primary x86-64 + cross-arch snapshot (`bench-suite.json`)**: **66,965 trials**, **126 campaigns**, **2 machines** (`baremetal-x86_64` A/A half-width `2.615%`, `baremetal-aarch64` A/A half-width `0.225%`), **40 languages**, **22 runtime tasks** (15 core + 7 optional), **2,791 runtime variants** (**117 `par` variants** across the full matrix / **111** in `D1`), **0 GPU variants** in `runtimeMatrix`.
- **Separate GB10 CUDA + ARM64 snapshot (`bench/suite/gpu-cuda-snapshot.json`)**: **26 `bench` cells** and **18 `heavy` cells** across `gcc`, `bend2`, `bend2_par`, `bend2_cuda`, and `c:nvcc` on `baremetal-aarch64` (**ARM 20c: 10× Cortex-X925 + 10× Cortex-A725** + NVIDIA GB10 `sm_121`, 121 GiB unified memory, CUDA 13.0).
- **Assurance snapshot (`scores.json`)**: **3,622 scored cells** (**1,029** exact Astra+Neon pairs, **1,921** source-fallback pairs, **672** unaudited; **2,950** AI-reviewed total); **152** cells marked `is_formal_proof` (**98** on non-`verified` profiles: `45 dev`, `45 opt`, `8 max`); **54** verified implementations across 7 languages (**29** declare `T6` mutations); **40/40** languages have at least one `tuned` variant (`26` each for `fast` and `compact`); 3 opt-in backends exist (`bend2_par`: 5 impls, `bend2_cuda`: 4 impls, `c:nvcc`: 4 impls).

| Corner | Collected Raw Fields (`runner.py` / `schema.py`) | Exported Snapshot Fields (`bench-suite.json` / `scores.json`) | Verified Coverage & Known Limits |
| --- | --- | --- | --- |
| **1. Source Footprint** | `gz_bytes`, `loc`, `token_count` (`raw_bytes` computed in `schema.py`, omitted from runtime manifests; submission files only) | `gzBytes`, `loc` (`token_count` & `raw_bytes` not exported in runtime variants) | 40/40 langs (`strict-algo` & `tuned`); 7 langs (`verified`, 54 impls); local stdlib/proof imports not yet summed |
| **2. Assurance & Conformance** | `T0–T6` gate reports (unintegrated), cached Astra+Neon reviews | `assurance`, `[lo, hi]`, `evidence_class`, `is_formal_proof`; display subscore `verification` (4 discrete values supported; current exported profile snapshot populates only `62` and `100`) | 40/40 langs in `scores.json`; 1,029 exact / 1,921 fallback / 672 unaudited; 29/54 verified impls declare `T6` |
| **3. Build & Edit Cost** | `cold-build`, `cold-disk`, `check`, `incr-unchanged`, `incr-leaf`, `incr-shared`, `bad-edit` (`wall_ns`, `cpu_user_us`, `cpu_sys_us`, `cgroup_mem_peak_kib` / `peak_rss_kib` at `runner.py:900–904, 1213–1230`) | `compileMs` (wall ms), `compileRssMb` (cgroup peak / RSS fallback); `scaleFuncs`/`scaleGenerics`/`scaleTypes` (`coldMs`, `incrUnchangedMs`, `incrLeafMs`, `incrSharedMs` in **`cpu_ms`**; `checkMs` & `badEditMs` not exported) | `compileRssMb`: **786** variants (**615** `opt`, 33/33 compiled langs); `scaleFuncs`: **33/40** langs (**55/96** rows ≤2 sizes; missing Julia, Lua, Node, Perl, PHP, Python, Ruby); `scaleGenerics`/`scaleTypes`: **30/40** langs each (2 sizes) |
| **4. Execution Cost** | Paired `wall_ns`, `cpu_user_us`, `cpu_sys_us`, `peak_rss_kib`, `cgroup_mem_peak_kib`, split-PMU counters, `jit_iter` ns, stripped & unstripped binary bytes | `ms`, `ratio`, `ratioCi95`, `insRatio`, `rssMb`, `binaryBytes` (prefers stripped), `jitSteadyMs`, `jitClass`; `crossArch` (20 Rust/GCC tasks, 239 shared cells, $\rho = 0.9755, \tau = 0.8745$); separate `gpu-cuda-snapshot.json` | `insRatio`: **895** variants (**724** `opt`, 40/40 `opt` langs; ARM64 lacks HW PMU due to `perf_event_paranoid=4`); JIT: **336** variants across **20** `(lang, backend)` pairs / **14** langs (**83** slowdown or no-steady-state); Disp backend is x86-64 only |

*Note on seed hygiene*: Seed-invariant `--seed` / `DISP_STRESS_SEED` is already implemented across all 40 languages (Disp's emitter override is selected at `schema.py:281–284` -> `stress_funcs_emitter.py:12–31`). Existing regression test `test_all_stress_emitters_seed_support_and_isolation` (`test_suite.py:1865`) verifies seed support, determinism, and edit isolation; semantic multi-seed oracle checksum invariance is proposed Phase 0 work.

---

## 4. Core Contracts & Prioritized Additions

### Contract A — Verification Evidence, Three-Level Identity & Execution Classes (Phase 0)

1. **Versioned Evidence Artifact (`evidence-v1`), Derived Provenance & Credit/Eligibility Truth Table**:
   - Unify `gate.py`'s output and `score.py`'s input into `evidence-v1`, recording five-state outcomes (`passed | failed | untested | unsupported | stale`), checked input/oracle/spec digests, and verifier version. Normalize `T3`, `T4` (adding `variant` at `verify.py:1458–1467`), and `T6` into per-cell records; inapplicable `T5` sanitizers report `unsupported` (never `passed: true`).
   - **Direct vs. derived-artifact identities**: `T0–T4` bind directly to the measured **Build Identity**. Because `T5` sanitizers compile with extra flags into a different binary (`c/lang.toml:87–89`) and `T6` mutates source expecting build failure (`gate.py:287–321`), `T5` and `T6` carry their own **derived-artifact identities**, cryptographically linked to the measured build via `(source+dependency digest, toolchain digest, exact flag/mutation diff, and passing control-build digest)`.
   - **Mutation classification in Phase 0**: Upgrade `schema.py:146–152, 377–391` from a single mutation entry to a list keyed by `obligation_id`, classify all 29 existing mutations as `spec | proof | implementation`, and require `implementation` mutations to alter executable logic without syntax/name errors and trigger an expected theorem-level diagnostic.
   - **Remove hardcoded defaults & apply explicit eligibility/credit rules**: Remove hardcoded `T1–T3` (`score.py:267–269, 354`) and `T4` (`score.py:305, 355`) defaults and replace fail-open `verified is False` / `verified is not False` checks (`aggregate.py:763, 769`). Define mandatory tiers as **`T0–T3`**, plus **`T4`** whenever the task defines a cross-profile/scaling equivalence check (`verify.py:1458–1467`) and the build has a second runnable profile or scaling vector. Define optional tiers as **`T5`** (sanitizers) and **`T6`** (negative proof mutations; a missing `T6` only withholds formal-proof credit, while an observed `T6` failure acts as a veto removing empirical eligibility):

| Tier Class | `passed` | `untested` / `stale` / `unsupported` | `failed` |
| --- | --- | --- | --- |
| **Mandatory (`T0–T3`, applicable `T4`)** | Eligible + tier credit | **Ineligible** + zero credit | **Ineligible** + zero credit |
| **Optional (`T5` sanitizer)** | Eligible + `T5` credit | Eligible + zero `T5` credit | **Ineligible** (active sanitizer defect) |
| **Optional (`T6` mutation)** | Eligible + satisfies formal-proof check (only when `implementation`-class) | Eligible + zero formal-proof credit | **Ineligible** (broken mutation/proof check) |

   - **Formal-proof credit (86-point cap lift & proof multiplier)**: Granted **iff** the exact source+dependency digest passed its strict `verified` checker AND linked `T6` `implementation`-class mutation(s) passed (plus `obligations.toml` once Phase 2 lands). A non-`verified` (`dev`/`opt`/`max`) build inherits formal-proof credit **only** via a cryptographic link to that passing strict-checker artifact; without that link, it earns zero formal-proof credit while keeping any valid empirical `T1–T5` credit.
   - **Complete audit provenance**: Hash the **complete rendered audit prompt** (`review.py:74–98`, capturing `track` and effective compiler flags) for exact review cache keys (`review.py:40–61`). Require matching `(source_sha256, spec_sha256, oracle_sha256, model_id, prompt_version)` plus independent provenance validation for source-only fallback (`review.py:293–317`), restrict fallback credit to source-level hazards, surface `exact / fallback / unaudited` counts separately, and rename "credible interval" to "heuristic uncertainty band" (`score.py:4`, `model.toml:11`).
2. **Three-Level Identity, Per-Block / Iteration Verification & Merge Safety**:
   - **Configuration**: `(lang, backend, profile, track, variant)`
   - **Build**: Configuration + `(task, source+dependency digest, toolchain digest, effective flags, executable digest + optional sidecar .gpu digest when present)`
   - **Measurement Cache Key**: Build + `(workload/input digest, machine/device identity, execution_class, worker_count/affinity, protocol_version)` — used by `runner.py:2773–2792` (`--skip-cached`) and `aggregate.py` enrichment.
   - **Measurement Provenance**: Measurement Cache Key + `campaign_id` (default timestamped at `runner.py:2887`, kept as provenance rather than a cache key so cross-campaign reuse works).
   - Eliminate stale metric carry-forward (`aggregate.py:1595–1614`), verified-for-strict substitution (`aggregate.py:780–791`), and silent profile/language/memory/size fallbacks (`build-lang-benchmarks.mts:809–823, 962–976`).
   - **Per-block & anti-forgery `ITER_NS` integrity**: Record executable (+ sidecar when present) digests on **every** measured block (`runner.py:1403–1426`), verify timed outputs against the oracle hash outside the timed interval (`runner.py:1542–1577`), and validate JIT/steady-state mode independently (`runner.py:1749–1803`). Keep self-reported `ITER_NS` **diagnostic-only** unless backed by (a) externally timed multi-iteration batch reconciliation (`BENCH_ITERS = k_1` vs `k_2` external wall-clock slope matching reported `ITER_NS` within a calibrated tolerance bound) and (b) per-iteration input/checksum chaining confirming every iteration ran the workload.
   - Upgrade `check_suite_upgrade` from `(task, backend)` to full variant-level coverage and test partial/stale/idempotent merges alongside existing tests (`test_suite.py:963, 2831`).
3. **Execution-Class Partitioning**:
   - Tag every runtime cell with `execution_class ∈ {single-thread, cpu-parallel, gpu}` (`single-thread` = pinned 1-core CPU; `cpu-parallel` = `par`/`par:*` badge; `gpu` = `gpu` badge).
   - Never select a headline speed winner across execution classes (`build-lang-benchmarks.mts:1223`). Apply identical worker/pinning/device configuration to correctness verification, `jit_iter` runs, and timed runs (`runner.py:1542, 1621, 1752`).

### Contract B — Measurement, Statistical & Accelerator Protocol (Phase 1)

1. **Clock Purity, Coherent Edit Attribution & Wrapper Parity**:
   - Export **wall-clock ms** alongside `cpu_ms` for **all three** compile-stress suites (`scaleFuncs`, `scaleGenerics`, `scaleTypes`), attribute `C_edit` coherently to one explicit build/suite (never blending fastest-leaf picks across suites at `build-lang-benchmarks.mts:2042–2077`), and require wall-clock inputs exclusively in `amortization.ts`. Forbid substituting `compileMs` for missing edits or `0` for missing build times, forbid adding `S_startup` onto fresh-process speed ratios, and forbid using `jitSteadyMs` when `jitClass` is `slowdown` or `no-steady-state`.
   - Measure C cold and incremental builds through matched orchestration paths, publishing raw wrapper overhead separately rather than leaving it unisolated (`runner.py:2230–2254`).
2. **Statistical Rigor, Paired Bootstrap Fix & Equivalence-Band A/A Gate**:
   - **Repair `paired_ratio_bootstrap` (`stats.py:170–241`)**: Build one matched `(block, round)` analysis population for **both** the ratio-of-medians point estimate and hierarchical bootstrap CIs (resampling blocks, then matched round-pairs within blocks), reject incomplete pairs for promotion claims, disable both within-block unpaired resampling (`stats.py:199–203`) and cross-block independent-bootstrap fallback (`stats.py:228–236`) for paired claims, and add the adversarial fixture (`target=[1, 100, 100]` vs `base=[2]` across 5 blocks).
   - **Contemporaneous A/A equivalence gate (replacing `stats.py:665–679`)**: Replace the current containment-of-1 + width check with an equivalence-band check requiring the **entire contemporaneous A/A 95% CI** (matched on execution class, workload, and protocol) to lie strictly inside `[1 - δ, 1 + δ]` around `1.0` (e.g., `[0.975, 1.025]` for a `5%` margin). Size block/round budgets via a **calibration pilot** on the target host (noting historical `baremetal-x86_64` A/A half-width is `2.615%`, exceeding `2.5%`, and Disp's backend is x86-64 only), terminating as **`inconclusive: host-too-noisy`** if either the pilot (within `(B_max, R_max)`) or the held-out A/A check fails `[1 - δ, 1 + δ]`.
   - Preserve existing campaign-level bootstrap 95% geometric-mean CIs (`stats.py:1462–1497`) into `/status` aggregate export (`aggregate.py:898–913`), add worst-case ratio + CI and `n / N` coverage beside every aggregate (core + optional), and confirm any fastest-of-many variant winner on fresh held-out runs.
   - Require `>= 3` distinct sizes for residuals and `>= 4` sizes (`>= 5` blocks for exploratory scaling fits) to compare affine (`a + b·N`) vs. log-log power-law (`stats.py:712–750`) fits, reporting slope CIs and out-of-sample error.
   - Publish a per-task outcome denominator table (`ok`, `wrong_output`, `timeout`, `oom`, `build_fail`, `unsupported`, `unmeasured`) rather than dropping failed trials (`stats.py:1289–1306`).
3. **Contract B.3 — GPU & Parallel Accelerator Measurement Protocol** (emitting `bench-suite-gpu-snapshot-v2`):
   - **B.3.1 Hardware & limit metadata**: Record worker count, CPU affinity, GPU model, driver, CUDA version, and separate `--run-mem-max` vs compiler `--mem-max` limits (so host cgroups do not break managed GPU pools like Bend 2's `--gpu 4GB`). Mark GPU backends `unsupported` on CPU-only hosts.
   - **B.3.2 Enclosing timeline, non-overlapping host partition & nested device events (`c:nvcc`)**: Record **`fresh_process_wall_ms`** as the enclosing end-to-end measurement, partition its host timeline into four non-overlapping intervals — `(1) runtime/CUDA context init`, `(2) allocation & explicit host↔device transfer` (explicitly labeled `not separable` for `cudaMallocManaged` implementations such as `c/{spectralnorm,merkletrees}/tuned/gpu/main.cu` unless an explicit-copy variant is added), `(3) synchronized workload loop`, `(4) residual host setup/output/teardown` — and record independent GPU event timings (`cudaEventRecord`) **nested inside `(3)`** to isolate device kernel time from host prep/reduction. Report `bend2_cuda` in-process parts as `unsupported` until Bend 2 exposes a sub-ms monotonic clock.
   - **B.3.3 Crossover sizing & named baselines**: Size GPU workloads so nested device kernel time is `>= 10×` timer resolution/noise and publish break-even input sizes separately against **both** named CPU baselines (`single-thread GCC` and `cpu-parallel bend2_par`), or report `no-crossover-observed` within caps. In the v1 snapshot:
     - *Heavy `fannkuchredux` (`N=10`)*: `bend2_cuda` (`171.9 ms`) already beats single-thread GCC (`212.7 ms`) on fresh wall, while `c:nvcc` (`296.5 ms`) still trails single-thread GCC and both trail CPU-parallel `bend2_par` (`12.8 ms`); proposed probe size `N=12` tests crossover against both baselines.
     - *Heavy `mandelbrot` (`N=1600`)*: single-thread GCC (`187.2 ms`) and `bend2_par` (`62.5 ms`) both beat `bend2_cuda` (`212.3 ms`) and `c:nvcc` (`303.5 ms`) on fresh wall; proposed probe size `N=8000` tests crossover against both baselines.
     - *Heavy `merkletrees` (`D=16`) & `spectralnorm` (`N=1000`)*: single-thread GCC (`17.4 ms`, `162.0 ms`) still beats both `bend2_cuda` (`191.2 ms`, `1,300.5 ms`) and `c:nvcc` (`304.5 ms`, `338.0 ms`) on fresh wall (while `bend2_par` runs `5.45 ms` and `470.6 ms`); both require larger probes or `no-crossover-observed` reporting.
   - **B.3.4 Host vs. device attribution & sidecar digest**: Label host PMU/RSS strictly host-only, track device memory and counters separately, include optional `.gpu` sidecar size/digest in Build Identity whenever a sidecar exists (`runner.py:1399–1426`), and note GPU data-race checks use `compute-sanitizer --tool racecheck` rather than CPU TSan.
4. **Runtime-Only Memory Caps**:
   - Add `--run-mem-max` (distinct from compiler `--mem-max`, swap disabled, **fail-closed** when systemd cgroup enforcement is unavailable — fixing `runner.py:667–686`), recording enforced cgroup limits and OOM outcomes in the failure denominator table. Keep peak RSS and wall time as separate axes.

### Contract C — Semantic Proof-Depth Pilot & Budgeted Boundary Regressions (Phase 2)

1. **Scoped Proof-Depth Pilot (`lru` and `revcomp` across Disp, Lean 4, and Verus; `binarytrees` as expansion target)**:
   - Author `tasks/<task>/obligations.toml` defining task-owned obligation IDs with authoritative propositions, quantified input domains, required output relations, trusted boundaries, and per-prover evidence rules. Link each claimed obligation to at least one `implementation`-class mutation (using Phase 0's per-obligation list schema), adding implementation mutations for all Disp pilot tasks.
   - **Prover-specific footprint & verification-time protocol**:
     - **Bytes (raw + added)**: Sum submission files plus all project-specific imported proof/helper/`.opt.disp` files (comparing against `strict-algo`).
     - **Verification time (accurately attributed per prover)**:
       - *Disp*: Report both (a) **paired verification-enabled build delta** (identical `verified` source built with `verified` vs `--raw` `opt`, explicitly permitting identical `strict-algo`/`verified` source when verification modes differ) and (b) **instrumented pure checker phase time** via `scripts/proof_bench.py:117–130` (`search_ms`, `check_ms`).
       - *Verus*: First verify whether the pinned Verus toolchain accepts `--no-verify --compile` on identical `verified` source; if supported, report the **paired verification-enabled build delta** (`verified` `--no-cheating` vs `--no-verify`), explicitly noting it includes driver/codegen effects; if rejected, report `unsupported`.
       - *Lean 4*: Identical-source verification toggle is explicitly **`unsupported`** (`build_lean.py:129–139` always elaborates the file and `--verified` only adds `-DwarningAsError=true` at `:73`); report `strict-algo` vs `verified` build delta strictly labeled as a **confounded algorithm+proof build delta**.
   - Introduce optional paired `verified:kernel` and `verified:full` variants (`proof_scope`); draw directed links on charts only for declared, audited parent-child pairs.
2. **Budgeted Boundary Regressions (Fast Tier 2 + Direct Helper Probes + Budgeted Stress)**:
   - Keep fast, spec-valid boundary vectors inside Tier 2 (`oracle.py vectors --split holdout`, clarifying mixed CR/CRLF rules in `revcomp/spec.md`).
   - **Distinguish fixed regressions from still-live defects (never narrow shared `spec.md`)**: Omega's missing nonzero mismatch exit (`main.omg:830–848` vs `spec.md:20`) **must be remediated**. For the two large-N arithmetic limits still live below, either **remediate** the implementation (then run the reintroduction test) OR add a parsed `max_supported_n` field in `schema.py` (`load_impl`) and declare it per implementation in `impl.toml` (never narrowing shared `spec.md`!), having the harness report `unsupported` above `max_supported_n` and requiring the implementation to exit nonzero on out-of-range input (tested via max-supported oracle check + out-of-range nonzero exit + guard-removal failure). Budgeted large-stream stress jobs use Phase 1's `--run-mem-max` (`<= 300 s` wall, `<= 2 GiB` cgroup RAM) with pre-validated hashes; malformed-input robustness is tracked separately from spec conformance.

| Bug / Hazard | Status | Committed Audit Source | Verification Mechanism & Budget |
| --- | --- | --- | --- |
| Bend 2 `spectralnorm` 48-bit `Nat` reciprocal overflow (`N=1449`) | Fixed | `bench/suite/reviews/4e12221a0f36b32441798987.json` (L34) | Direct element/reciprocal helper probe (`<= 60 s` gate) |
| Bend 2 `spectralnorm` `U32` denominator wrap (`N=46342`, all 5 variants: `strict-algo/main.bend:12–16`, `tuned/{compact,fast,par,gpu}/main.bend`) | **Still live** | `bench/suite/reviews/4e12221a0f36b32441798987.json` (L19) | Remediate (reintroduction probe) OR per-impl `impl.toml` bound + nonzero out-of-range test (`<= 60 s`) |
| Disp `graph_scc` 32-bit packed heap key overflow (`N >= 2^29` / `dist >= 2^32`, `impls/disp/graph_scc/strict-algo/main.disp:177–190`) | **Still live** | `bench/suite/reviews/73666d53348e1724b711744c.json` (L19) | Remediate (reintroduction probe) OR per-impl `impl.toml` bound + nonzero out-of-range test (`<= 60 s`) |
| Node `deltablue` binary64 checksum precision loss (`N=13421424`) | Fixed | `bench/suite/reviews/cbab98d6d71ffe379c42c3d3.json` (L19) | Direct checksum accumulation probe (`<= 60 s` gate) |
| Omega `json_serde` roundtrip check & nonzero exit on mismatch (`impls/omega/json_serde/strict-algo/main.omg:830–848`) | **Exit still live** | `bench/suite/reviews/860f8a6c162b2551f64adbbd.json` (L19) | Remediate nonzero exit per `spec.md:20`, then controlled mismatch injection (`<= 60 s` gate) |
| Bend 2 `revcomp` 16 MiB single-read stdin truncation | Fixed | `bench/suite/reviews/2e8ab6082d807212b159918b.json` (L22) | Budgeted large-stream stress (`> 18 MiB`, `<= 300 s`, `<= 2 GiB`) |
| Omega `knucleotide` `2^24` hash-table saturation / silent drop | Fixed | `bench/suite/reviews/3e362ace6849f85157f9c29d.json` (L19) | Budgeted capacity stress (`<= 300 s`, `<= 2 GiB`) |

   - Keep task-specific feasible work sizes (`fannkuchredux/task.toml`, `binarytrees/task.toml`) alongside independent startup measurements.

### Deferred Pilots (Out of Core Gate)

- **Package energy (RAPL)**: Idle dedicated host, Intel/AMD domain discovery, batched runs `>= 1 s`, idle-power subtraction, wrap handling, package-level attribution.
- **Full thread-scaling sweeps & `scale_proofs`**: Multi-core worker-count scaling curves (`par` builds) and incremental leaf-lemma recheck scaling.
- **Comprehension & diagnostic studies**: Separate controlled experiments distinct from deterministic hardware metrics. IDE UX / ecosystem / hiring pool remain out of scope.

---

## 5. Coherent `/status` Presentation (Phase 3) & `GOALS.md` Optimizer Loop (Phase 4)

### 5.1 Focused `/status` Extensions (Only After Phases 0–2 Data Exists)

- **`build-lang-benchmarks.mts`**: Emit coherent per-build rows keyed by Build Identity and `execution_class`, keep `disp-ideal` excluded from empirical winners, and surface task coverage (`n/N`), geometric-mean CI, worst-case ratio + CI, and optional-task failure/tail summaries.
- **`CrossoverView.svelte`**: **Make** the assurance floor continuously adjustable (upgrading the fixed `>= 65` checkbox at `CrossoverView.svelte:316–323` and discrete `0/50/60/70/90` picker at `benchmarks.ts:114`), back the optional 2D `(edits, runs)` winner map strictly with pure wall-clock `amortization.ts` (verified against direct numerical ranking tests), and display absolute `incrLeafMs` alongside compiler-scaling CIs.
- **Task & variant detail views**: Display raw + added proof/tuning bytes and verification deltas (respecting `unsupported` / `confounded` labels), `obligations.toml` coverage badges, and enclosing-vs-nested GPU timing breakdowns consumed from **`bench-suite-gpu-snapshot-v2`**.

### 5.2 Grounding the Disp Optimizer Model in `scorer.disp`, `trial.disp` & `opt_loop.disp`

Disp already provides guard-derived scoring (`Scorer.of_guard` at `lib/search/scorer.disp:102`, `Scorer.of`, `Scorer.on`, `Scorer.under`, `Optimizer.best_of`), real reassignment guards (`path_guard(T)` from `lib/guards.disp`, used at `lib/search/scorer.test.disp:3, 80`), overflow-aware machine search (`Problem`, `Trial`, `Search.run`, saturating `Cost.add`/`Cost.scale`/`Cost.elapsed` returning `U64.max` on overflow, with `Cost.now` reading `IO.monotonic_ns` in `lib/search/trial.disp:30–147`), and an existing staged optimization driver (`OptLoop.run_round` at `lib/search/opt_loop.disp:402`).

**Reference `Nat` specification vs. executable `U64` scorer**: Unary `Nat` cannot evaluate realistic nanosecond durations or multi-megabyte byte ceilings at runtime without hitting the evaluator stack limit; therefore the `Nat` model below serves strictly as the **kernel-checked proof specification** (0 local `raw` escapes; verified `ACCEPTED` with 6/6 inline value tests passing via `scripts/probe.sh`), while the Phase 4 runtime driver will score candidates via a checked `U64` `budget_score` (covering **both** time and size/memory cap comparisons) that **will be proved equivalent** to the `Nat` reference below as a prerequisite for running the loop:

```disp
open use "lib/surface.disp"
open use "lib/nat.disp"
open use "lib/search/scorer.disp"

export Record.new("TimeCosts", {
	cold_ns : Nat,
	edit_ns : Nat,
	init_ns : Nat,
	job_ns : Nat,
	overhead_ns : Nat
})

export Record.new("SpaceUse", {
	size_bytes : Nat,
	peak_mem_bytes : Nat
})

export Record.new("ResourceBudget", {
	time : TimeCosts,
	space : SpaceUse
})

export Record.new("Workload", {
	edits : Nat,
	starts : Nat,
	jobs : Nat,
	limits : SpaceUse
})

let le_nat : Nat -> Nat -> Bool := nat_le

/// Componentwise weak dominance on wall-clock nanoseconds.
time_dominates : TimeCosts -> TimeCosts -> Bool := {a, b} =>
	and(le_nat(a.cold_ns, b.cold_ns),
	and(le_nat(a.edit_ns, b.edit_ns),
	and(le_nat(a.init_ns, b.init_ns),
	and(le_nat(a.job_ns, b.job_ns),
		le_nat(a.overhead_ns, b.overhead_ns)))))

/// Componentwise weak dominance on binary size and peak memory.
space_dominates : SpaceUse -> SpaceUse -> Bool := {a, b} =>
	and(le_nat(a.size_bytes, b.size_bytes),
		le_nat(a.peak_mem_bytes, b.peak_mem_bytes))

/// Componentwise weak dominance on a coherent build (time + size + peak RAM).
weakly_dominates : ResourceBudget -> ResourceBudget -> Bool := {a, b} =>
	and(time_dominates(a.time, b.time), space_dominates(a.space, b.space))

/// Wall-clock total time in nanoseconds (reference Nat spec matching `trial.disp` `Cost.now`):
/// cold + overhead + edits*edit + starts*init + jobs*job.
total_time_ns : Workload -> TimeCosts -> Nat := {w, c} =>
	Nat.add(Nat.add(c.cold_ns, c.overhead_ns),
		Nat.add(Nat.mul(w.edits, c.edit_ns),
			Nat.add(Nat.mul(w.starts, c.init_ns),
				Nat.mul(w.jobs, c.job_ns))))

/// Reference scorer under hard size and peak-memory ceilings (`Score.inf` if either exceeds cap).
budget_score : Workload -> (Tree -> ResourceBudget) -> Scorer := {w, measure} =>
	Scorer.of(
		{x} => space_dominates(measure(x).space, w.limits),
		{x} => total_time_ns(w, measure(x).time))

// Behavioral smoke checks on small values (not a substitute for the Phase 4 proofs below).
let w0 := Workload.new(2, 3, 4, SpaceUse.new(100, 200))
let b_fast := ResourceBudget.new(TimeCosts.new(10, 5, 2, 20, 3), SpaceUse.new(80, 150))
let b_slow := ResourceBudget.new(TimeCosts.new(10, 5, 2, 30, 3), SpaceUse.new(90, 160))
let b_big  := ResourceBudget.new(TimeCosts.new(1, 1, 1, 1, 0), SpaceUse.new(100, 201))

test total_time_ns(w0, b_fast.time) = 109
test weakly_dominates(b_fast, b_slow) = true
test weakly_dominates(b_slow, b_fast) = false
test budget_score(w0, {_} => b_fast)(0) = Score.ok(109)
test budget_score(w0, {_} => b_slow)(0) = Score.ok(149)
test budget_score(w0, {_} => b_big)(0) = Score.inf
```

**Trusted driver boundary (`OptLoop.run_round` extension)**:
- Phase 4 **extends** `OptLoop.run_round` (`lib/search/opt_loop.disp:402`) rather than replacing it:
  1. **Target-resolved guard (never caller-supplied)**: `OptTarget` (`lib/search/opt_loop.disp:24–33`) currently has no type field because Stage 3 rebinds under the target definition's own declared guard in its module. Phase 4 binds `Scorer.of_guard` strictly to the target's actual declared guard — `path_guard(T)` derived from the definition's declared type `T`, or the definition's own explicit `guard` for custom-guarded definitions — rejecting any external/caller-supplied stub guard.
  2. **Frozen Measurement Identity lookup**: Binds measurement lookup to a frozen Measurement Cache Key context `(workload/input digest, machine/device, execution_class, worker_count/affinity, protocol_version)` with exact candidate-to-build provenance, rejecting `missing`, `stale`, `ambiguous`, or failed-evidence measurements at the driver boundary **before** scoring.
  3. **Checked `U64` scoring**: Replaces uncalibrated step/ms scoring with the checked `U64` `budget_score` (both time and byte ceilings) to be proved equivalent to the `Nat` spec above.

**Target proofs & 6-step closed optimizer pipeline (Phase 4)**:
1. **Weak dominance**: For any candidate trees `x, y : Tree` and measurement provider `measure : Tree -> ResourceBudget`, `weakly_dominates(measure(x), measure(y)) == true` implies `Score.le(budget_score(w, measure)(x), budget_score(w, measure)(y)) == true` for every `Workload` `w`.
2. **Additive (subtraction-free) rewrite break-even**: For guard-accepted `cand` and baseline `old` within `w.limits` with `overhead_ns(old) = 0` and equal `edit_ns`/`init_ns` (avoiding saturating `Nat.sub` at `lib/nat.disp:23–26`), `total_time_ns(w, cand.time) < total_time_ns(w, old.time)` **iff**
   $$C_{\text{cold}}(\text{cand}) + C_{\text{overhead}}(\text{cand}) + K \cdot J(\text{cand}) \;<\; C_{\text{cold}}(\text{old}) + K \cdot J(\text{old}).$$
3. **Checked `U64` budget-scorer & complete arithmetic refinement**: Because `lib/wasm/u64.disp:130–205` and `Cost.parse` (`lib/search/trial.disp:53`) are currently `raw`, Phase 4 tracks two explicit steps:
   - *(3a — Local zero-`raw` budget & cost layer)*: Extract saturating `Cost` (`add`, `scale`, `elapsed`, checked `Nat -> U64` encoding mapping `n >= U64.max` to sentinel `U64.max`) and `U64` `budget_score` (covering **both** `total_time_ns` AND `size_bytes <= max_size_bytes` / `peak_mem_bytes <= max_mem_bytes` comparisons) into a local zero-`raw` module (keeping only `IO.monotonic_ns` and the I/O loop `raw`), proving against word-arithmetic specs: (i) *exact agreement* with `Nat` `budget_score` whenever every encoded workload count (`edits`, `starts`, `jobs` / `E, P, K`), time/space operand, and `total_time_ns` are strictly `< U64.max`, and (ii) *fail-closed saturation* to `U64.max` (`Score.inf` / rejection at `trial.disp:125–126`) whenever any count or operand is `>= U64.max`, any cap is exceeded, or `total_time_ns >= U64.max`.
   - *(3b — Transitive arithmetic refinement milestone)*: Prove the **complete reachable arithmetic dependency graph** of the checked scoring boundary — explicitly including `U64.add_carry`, `U64.sub` (`Cost.elapsed` at `trial.disp:64–65`), `U64.is_zero`, `U64.lt_u`/`le_u`, `U64.mul`, `U64.div_u`, `U64.try_from_nat`, and decimal `Cost.parse` (`trial.disp:53`) — before claiming transitive zero-`raw` soundness.
4. **Closed 6-step loop on one `bench/suite/` task (preregistered estimators, positive control, anti-p-hacking)**:
   - (1) **Calibration pilot & preregistration**: Run a pilot on `baremetal-x86_64` (capped at `(B_max, R_max)`) to size matched block/round counts `(B, R)` so that (a) contemporaneous A/A 95% CI lies inside `[0.975, 1.025]` and (b) bootstrap coverage simulation achieves empirical one-sided false-positive rate `<= 1.25×` nominal at the Bonferroni-adjusted one-sided level $1 - \alpha / M$ (for family-wise $\alpha = 0.05$; e.g., $98.75\%$ one-sided for $M = 4$). Terminate as `inconclusive: host-too-noisy` (`heldout_cis = not_collected: pilot_failed`) if the pilot fails `[0.975, 1.025]` within `(B_max, R_max)`, or `inconclusive: coverage_failed` (`heldout_cis = not_collected: coverage_failed`) if A/A passes but no `(B, R) <= (B_max, R_max)` meets the simulated coverage criterion. Preregister `w`, `(B, R)`, max candidate count `M`, and max noisy-host retries (`<= 2`, all logged).
   - (2) Run extended `OptLoop.run_round` with the target's actual declared guard against `old`, rejecting guard failures and builds exceeding `w.limits`.
   - (3) Score accepted candidates with the checked `U64` `budget_score` on training inputs; freeze `m` survivors (`0 <= m <= M`). If `m = 0`, terminate cleanly as `null` (`frozen_count = 0`).
   - (4) Run contemporaneous A/A calibration (`[0.975, 1.025]`). If it fails, terminate as `inconclusive: host-too-noisy` (`heldout_cis = not_collected: aa_failed`, counting against the `<= 2` retry cap without peeking at held-out candidate runs). Otherwise execute randomized paired held-out native runs (including once-per-block build/edit timings) on the frozen evaluation population. Any candidate that times out, OOMs, produces wrong output, or yields incomplete pairs is rejected with an explicit reason and `ci = not_collected: <reason>`.
   - (5) **Exact promotion estimands & hierarchical resampling**:
     - *Runtime ratio*: matched-population **ratio of medians** $\hat{r} = \operatorname{median}(J_{\text{cand}}) / \operatorname{median}(J_{\text{old}})$, resampled hierarchically by **block, then matched round-pair within block**.
     - *Full deployment-time difference*: **difference of medians** $\widehat{\Delta T}(w) = (\tilde{C}_{\text{cand}} + H_{\text{cand}} + E \cdot \tilde{C}_{\text{edit,cand}} + P \cdot \tilde{S}_{\text{init,cand}} + K \cdot \tilde{J}_{\text{cand}}) - (\tilde{C}_{\text{old}} + E \cdot \tilde{C}_{\text{edit,old}} + P \cdot \tilde{S}_{\text{init,old}} + K \cdot \tilde{J}_{\text{old}})$ — where $H_{\text{cand}}$ is the observed one-time search and verification overhead held fixed across bootstrap replicates when conditioning on the completed search, and $P = 0$ with $\tilde{J}$ = fresh wall when init is unseparated — resampled jointly at the **block level** for shared once-per-block build/edit timings and **(block → matched round-pair)** for runtime/init timings.
     - Promote **only** when BOTH one-sided Bonferroni-adjusted ($1 - 0.05/M$) upper bounds satisfy $\text{UCB}(\hat{r}) < 0.95$ (within `w.limits`) AND $\text{UCB}(\widehat{\Delta T}(w)) < 0$. GPU candidates require a separate accelerator cost model (`init_ns`, `job_ns`, device memory cap).
   - (6) **Planted positive control + separated discovery**: Validate pipeline sensitivity using a planted, guard-valid, known-faster rewrite that must reach `promoted` on a non-`inconclusive` run; on the real benchmark task, require a conclusive run (`promoted` or `null` across all `m` frozen candidates) while keeping optimization discovery distinct from pipeline validity.

---

## 6. Anti-Gaming Defenses

| Failure Mode | Enforced Defense (Contract Reference) |
| --- | --- |
| **Honor-system / fail-open verification** (`dev`/`opt` bypass, hardcoded `T1–T4`, missing-evidence winners, spec-only `T6`) | `evidence-v1` derived `T5`/`T6` provenance, eligibility truth table, strict checker link + Phase 0 `implementation` mutations (`Contract A.1`), `obligations.toml` (`Contract C.1`) |
| **Unchecked timed runs, forged `ITER_NS` & stale caches** (block-0-only checks, fake 1-ns lines, incomplete audit/`--skip-cached` keys) | Per-block digests, post-timing output checks, multi-batch wall reconciliation + input chaining (else diagnostic-only), full-prompt review hash (`Contract A.1–A.2`) |
| **Frankenstein / cross-class rows** (mixing `verified` assurance, `opt` speed, `par` winners, stale metrics) | 3-level identity joins (`Contract A.2`), strict `execution_class` partitioning (`Contract A.3`) |
| **Clock mixing, cross-suite edits & startup double-counting** (`cpu_ms` + wall ms, blended `D6` suites, `S_startup` + fresh ratio, uncalibrated JIT tails) | Wall-clock export across all 3 stress suites, coherent single-suite `C_edit`, $P=0$ fresh-wall rule, `jitClass` gating (`§2`, `Contract B.1`) |
| **Broken paired CI, systematic A/A bias, wrapper bias & cherry-picked means** (`paired_ratio_bootstrap` mismatch, shifted A/A CI, unisolated `incr_build.py`, hidden failures) | Matched-population ratio-of-medians bootstrap fix, `[1-δ, 1+δ]` A/A equivalence gate, failure denominators, CIs + held-out confirmation (`Contract B.1–B.2`) |
| **Misattributed GPU numbers** (unisolated init wall, overlapping intervals, `cudaMallocManaged` transfer conflation, host-only RSS/PMU) | Enclosing fresh wall + 4-part host partition + nested `cudaEventRecord`, named CPU baselines, explicit `not separable`/`unsupported` (`Contract B.3`) |
| **Gamed size, hidden live bugs & silent boundary overflows** (hidden proof imports, narrowing shared `spec.md`, `N=1449`/`46342` wraps, 16 MiB truncation) | Summed local proof/`.opt.disp` footprint (`Contract C.1`), remediate-or-per-impl-bound rules + enumerated helper/mismatch/stress probes (`Contract C.2`) |
| **Stub guards, reject-all pipelines, noise chasing & `U64` wrap** (accept-all guard, unlimited retries, `Nat` stack crashes, raw `U64`) | Target-resolved guard in `OptLoop.run_round`, frozen Measurement Cache Key, checked `U64` `budget_score` + transitive arithmetic refinement, planted positive control, full-$\Delta T$ bootstrap (`§5.2`) |

---

## 7. Phased Roadmap, Dependencies & Executable Exit Criteria

| Phase | Depends On | Primary Goal |
| --- | --- | --- |
| **Phase 0** | — | `evidence-v1` + derived `T5`/`T6` identities, credit/eligibility truth table, 3-level identity, anti-forgery `ITER_NS`, `execution_class`, mutation classification |
| **Phase 1** | Phase 0 | Wall-clock purity, `paired_ratio_bootstrap` fix, `[1-δ, 1+δ]` A/A gate, Contract B.3 (`v2` GPU snapshot), `--run-mem-max` |
| **Phase 2** | Phase 0 (contracts/mutations); Phase 1 (timings & capped stress) | Semantic proof-depth pilot (`lru`, `revcomp`), prover-specific verification-time protocol, live-bug remediation/bounds & boundaries |
| **Phase 3** | Phases 0–2 | Coherent `/status` views, continuous assurance floor, wall-clock 2D winner map, `v2` GPU & proof-delta details |
| **Phase 4** | Phases 1–2 | Kernel-checked `ResourceBudget` & `U64` `budget_score` proofs + transitive arithmetic refinement, `OptLoop.run_round` extension, planted control & preregistered 6-step loop |

### Phase 0 — Evidence, Identity & Execution Classes (`Depends On: —`)
Implement Contract A (`A.1–A.3`), multi-seed oracle checksum invariance, and `bench/suite/README.md` sync.
- **Exit 0.1 (Credit, derived provenance & eligibility truth-table fixtures)**: Fixture tests cover every cell of the Contract A.1 truth table (mandatory vs. optional `passed`, `untested`, `stale`, `unsupported`, `failed`, including a passing spec-only `T6` mutation earning zero formal-proof credit), verify derived `T5`/`T6` linkage, confirm builds without a valid strict-checker link earn zero **formal-proof** credit, and include a **positive control** where an ordinary C/Rust `opt` build with passing `T0–T4` and unrun `T5` earns empirical `T1–T4` credit and remains winner-eligible with zero formal-proof credit.
- **Exit 0.2 (Per-block & anti-forgery fixtures)**: Tampered per-block binaries fail digest checks; a forged 1-ns `ITER_NS` fixture fails multi-batch wall reconciliation and is quarantined diagnostic-only.
- **Exit 0.3 (Execution-class, `--skip-cached` & merge safety)**: No headline winner crosses `execution_class`; `--skip-cached` hits across campaigns on identical Measurement Cache Keys and misses on flag/affinity changes; repeated merges are idempotent; stale carry-forward is blocked; variant drop/replace regressions fail `check_suite_upgrade`.
- **Exit 0.4 (Seed invariance)**: Multi-seed stress emitter outputs match oracle checksums across distinct seeds.

### Phase 1 — Measurement, Statistical & Accelerator Protocol (`Depends On: Phase 0`)
Implement Contract B (`B.1–B.4`), emitting `bench-suite-gpu-snapshot-v2`.
- **Exit 1.1 (Clock, paired-bootstrap & A/A fixtures)**: `amortization.ts` rejects mixed clocks, cross-suite edit blends, missing-value zeros, and non-steady JIT tails; `paired_ratio_bootstrap` passes the `[1, 100, 100]` vs `[2]` matched-population fixture and rejects unpaired/independent fallback for paired claims; the equivalence A/A gate rejects `[0.89, 0.90]`.
- **Exit 1.2 (Memory caps & failure denominators)**: `runner.py` fails closed on `--run-mem-max` without cgroups and logs OOM/timeout/wrong-output outcomes in the failure denominator table.
- **Exit 1.3 (GB10 `c:nvcc` & CPU-only GPU checks)**: On GB10 (`c:nvcc`), `bench-suite-gpu-snapshot-v2` records `B.3.1` metadata, enclosing `fresh_process_wall_ms` + 4-part non-overlapping host partition (`cudaMallocManaged` transfer labeled `not separable`) + nested `cudaEventRecord` device timings (`B.3.2`), named-baseline crossover or `no-crossover-observed` (`B.3.3`), and host-only vs device counter separation (`B.3.4`, requiring `.gpu` digests only when a sidecar exists); `bend2_cuda` in-process parts report `unsupported` until Bend 2 adds a sub-ms clock; CPU-only hosts mark GPU backends `unsupported`.
- **Exit 1.4 (Scaling fits)**: Scaling fits report slope CIs and out-of-sample residuals across `>= 4` sizes (`>= 5` blocks).

### Phase 2 — Proof-Depth Pilot & Budgeted Boundaries (`Depends On: Phase 0 [contracts/mutations], Phase 1 [timings & capped stress]`)
Implement Contract C (`C.1–C.2`).
- **Exit 2.1 (Obligation mutations)**: Every claimed pilot obligation (`lru`, `revcomp` across Disp, Lean 4, Verus) has an `implementation`-class mutation rejected with a theorem-level diagnostic while its control builds cleanly.
- **Exit 2.2 (Fast gate & budgeted stress regressions)**:
  - *Omega `json_serde` (remediated)*: Nonzero mismatch exit implemented per `spec.md:20`; controlled mismatch injection exits nonzero and removing the comparison fails (`<= 60 s`).
  - *Fixed fast regressions (`<= 60 s`)*: Reintroducing `bend2/spectralnorm` `N=1449` or `node/deltablue` `N=13421424` fails its helper probe while its control passes.
  - *Live large-N bugs (`bend2/spectralnorm` `N=46342` across all 5 variants; `disp/graph_scc` packed heap key)*: Either **remediated** (green control + failing reintroduction probe `<= 60 s`) OR **bounded via parsed `max_supported_n` in `impl.toml`** (`schema.py` `load_impl` + harness reporting `unsupported` above it; max supported input matches oracle, out-of-range input exits nonzero, removing the bound guard fails rejection `<= 60 s`).
  - *Budgeted stress (`<= 300 s`, `--run-mem-max 2G`)*: Reintroducing `bend2/revcomp` 16 MiB truncation or `omega/knucleotide` `2^24` table cap fails its stress job while its control passes.
- **Exit 2.3 (Footprint & verification-time reporting)**: `lru` and `revcomp` publish raw + added footprint bytes for all 3 provers; Disp publishes paired verification-enabled build delta + `proof_bench.py` checker phase times; Verus publishes paired build delta (or `unsupported` if pinned Verus rejects `--no-verify --compile`); Lean 4 publishes `unsupported` identical-source toggle + labeled confounded build delta.

### Phase 3 — Coherent `/status` Views (`Depends On: Phases 0–2`)
Implement §5.1.
- **Exit 3.1 (Identity & clock coherence)**: Every constituent empirical observation resolves to one Build Identity, one clock, and one `execution_class`; every aggregate dot resolves to one declared `(Configuration, ExecutionClass, TaskPopulation)`.
- **Exit 3.2 (Winner map & GPU v2)**: 2D `(edits, runs)` winner-map cells match independent numerical ranking tests; GPU detail panels consume `bench-suite-gpu-snapshot-v2`.
- **Exit 3.3 (Build & UI gate)**: `build-lang-benchmarks.mts --check`, `status-inspector.test.mts`, `npm run build`, and headless Playwright verification pass with 0 console/page errors.

### Phase 4 — Verified Budget Model & Optimizer Loop (`Depends On: Phases 1–2`)
Implement §5.2 extending `OptLoop.run_round` (`lib/search/opt_loop.disp:402`).
- **Exit 4.1 (Kernel-checked model, full `U64` `budget_score` & transitive arithmetic refinement)**: Disp's kernel accepts the `Nat` reference model (with 6/6 value tests), weak-dominance proof, additive break-even proof, local zero-`raw` `U64` `budget_score` (time + byte ceilings) agreement/saturation proofs (§5.2.3a), and transitive refinement proofs for the complete reachable arithmetic dependency graph (§5.2.3b, keeping only `IO.monotonic_ns` and the I/O loop `raw`).
- **Exit 4.2 (Positive & negative controls)**:
  - *Negative controls*: Invalid-but-fast candidate rejected by target guard; external accept-all guard rejected by driver boundary; missing/stale/mismatched-Measurement-Cache-Key record rejected before scoring; equal-speed candidate not promoted; over-size or over-memory build scores `Score.inf`; any operand `>= U64.max` or overflow maps to `U64.max`.
  - *Positive control*: On a quiet run (A/A inside `[0.975, 1.025]`), a planted, guard-valid, known-faster synthetic rewrite passes the target guard, clears both Bonferroni-adjusted ratio and full-$\Delta T(w)$ gates, and reaches `promoted`.
- **Exit 4.3 (Preregistered real-task pipeline validation)**: Calibration pilot sizes `(B, R)` on `baremetal-x86_64` (capped at `(B_max, R_max)`); the 6-step run logs A/A CI against `[0.975, 1.025]`, `(B, R)`, actual frozen count `0 <= m <= M`, and retry count (`<= 2`), terminating cleanly in `promoted` (with both adjusted CIs), `null` (`m = 0`, or all `m` evaluated candidates rejected — each carrying either its logged CIs or an explicit failure reason with `ci = not_collected: <reason>`), `inconclusive: host-too-noisy` (`heldout_cis = not_collected: pilot_failed | aa_failed`), or `inconclusive: coverage_failed` (`heldout_cis = not_collected: coverage_failed`). Closing Phase 4 requires **both** the planted positive control (`Exit 4.2`) **and** a conclusive real-task run (`promoted` or `null`).
