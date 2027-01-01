# Benchmark Unification Plan (`BENCHMARK_PLAN.md`)

> Reorganizing Disp's 40-language benchmark suite (`bench/suite/`) and `/status` views around four plain, coherent evaluation axes — repairing evidence and build-identity integrity first, then adding real proof-depth measurement, boundary testing, and a verified optimization loop aligned with `GOALS.md`.

---

## 1. Motivation & Core Problem

`GOALS.md` asks for a way to specify a program in a type system, treat the checker as a hard `1 / 0` validity gate, and score valid programs on the resource axes that matter (execution speed, memory, size, check/build speed) so both humans and automated optimizers can tell whether one program is genuinely better than another.

Today `bench/suite/` collects rich empirical data — **40 languages**, **22 tasks**, **66,689 trials** across `x86_64` and `aarch64`, and **3,609 scored cells** — but it has three structural problems exposed during adversarial review:

1. **Siloed presentation**: Results are split across six ad-hoc domain labels (`D1` Numeric through `D6` Change Locality) and 10+ disconnected charts, obscuring how code size, correctness assurance, build/edit latency, and runtime cost trade off on a single build.
2. **Evidence & identity gaps in the current pipeline**:
   - `bench/suite/assurance/score.py` treats missing Tier 1–3 verification reports as passed (`passed = True`), infers Tier 4 from `not pspec.unsafe`, never reads Tier 6 proof-mutation results (which only cover 29 of 54 verified implementations), and grants a `0.06 × 0.14 = 0.0084` (~119×) hazard reduction plus an 86-point ceiling exemption purely from self-declared `track = "verified"`.
   - `/status` language summaries can pair the `verified` build's assurance (e.g., Disp `96.4`, Lean 4 `89.2`, Rattle `88.9`) with the `opt` build's speed (whose actual profile assurance is `79.4`, `73.9`, `78.6`) and the fastest rebuild across any profile — describing a hybrid build that does not exist.
   - Incremental C timings pass through `bench/suite/langs/c/incr_build.py` (~54 ms Python wrapper floor) while cold C builds invoke `gcc` directly, biasing cold-vs-incremental ratios.
   - `bench/suite/README.md` and `bench/suite/SCHEMA.md` lag behind current verification tiers, tuned variants, and PMU/cgroup fields.
3. **Unmeasured blind spots**: Partial helper proofs and end-to-end functional proofs sit in one binary bucket; large-input overflow/truncation bugs caught by static audits are not yet automated regression tests; and optional-task tail slowdowns (where Disp is 339–7,250× slower than GCC on `dpll_sat`, `graph_scc`, `sha256`, `vm_interp`, `deltablue`, and `verify_lcp`) are hidden outside the 15-task core average.

---

## 2. Four-Corner Organizational Taxonomy

When you use a programming language, you start with an intended input-output behavior (specification) and build an executable machine to run it on hardware. Rather than inventing pseudo-physical units or claiming information-theoretic identities that don't hold mathematically, we organize the benchmark suite around **four plain navigation corners** — acknowledging that real metrics have **many-to-many** interactions (for example, proof-checking affects both assurance and build latency; allocation affects speed, memory, and energy):

| Axis | Model / Developer Side (per edit) | Hardware / Artifact Side (per run) |
| --- | --- | --- |
| **Artifact Fidelity & Footprint** | **1. Source Footprint** — how much code, proof, and local library material must be authored and maintained | **2. Assurance & Conformance** — how strongly a specific build is backed to obey its specification across its input domain |
| **Latency & Resource Cost** | **3. Build & Edit Cost** — time and memory spent compiling, typechecking, proof-checking, and rebuilding after an edit | **4. Execution Cost** — runtime latency, retired instructions, peak memory, startup vs. steady-state, and cross-arch portability |

### Keeping Units and Preferences Honest

- **Dimensionally pure time accounting (seconds)**: Total workflow time for a *coherent build* $c$ under user-chosen edit count $E$ and run count $K$ is already modeled cleanly in `website/src/lib/status/amortization.ts`:
  $$T(c;\; E, K) = C_{\text{cold}}(c) + E \cdot C_{\text{edit}}(c) + K \cdot T_{\text{run}}(c)$$
  Every term is elapsed time in seconds. Source bytes, peak MiB, and assurance scores are **never** added into `T` with arbitrary conversion factors; they act as separate axes, constraints, or user-set filters. (Note: `E` models feature/maintenance edits and explicitly excludes bug-driven rework induced by low assurance.)
- **Correctness is conformance to a spec, not entropy**: A deterministic miscompiling compiler has zero conditional output entropy yet is wrong. Assurance must be defined relative to a task specification and input domain, separating formal proof obligations, language safety guarantees, empirical test coverage, and execution determinism.
- **No false "zero weights" or "calibrated failure probability" claims**:
  - `bench/suite/assurance/model.toml` is an explicit, versioned **assurance index** (`A = clamp(1, 99, 32 - 26.5 * log10(lambda_total))`, capped at 86 without formal proof), where only the dual-model AI reviewer layer is Platt-calibrated (on 50 constructed cases across 10 languages). Its `[lo, hi]` span is a **heuristic uncertainty band** (evidence-class base width plus reviewer disagreement), visually distinct from bootstrap confidence intervals (`ratioCi95`).
  - Existing website composites (e.g., 50%/20%/15%/15% weights in `website/scripts/build-lang-benchmarks.mts` and fixed-box hypervolume) represent explicit ranking preferences. We do not add a competing composite score (`artifactQuality` / `authoringErgonomics`); instead we preserve Pareto frontiers, explicit assurance-floor filters, and coherent per-build time amortization.

---

## 3. Current Measurement Inventory (Grounded in Wave 8 Data)

Current snapshot (`website/src/lib/status/bench-suite.json` + `bench/suite/assurance/scores.json`): **66,689 trials**, **125 campaigns**, **2 machines** (`baremetal-x86_64`, `baremetal-aarch64`), **2,786 runtime variants**, **3,609 scored assurance cells**.

| Corner | Existing Metrics & Fields | Units / Clock / Scope | Current Observed Coverage |
| --- | --- | --- | --- |
| **1. Source Footprint** | `gzBytes`, `loc`, `token_count` across `strict-algo`, `tuned:compact`, `tuned:fast`, `verified` | raw/gzip bytes, lines, regex tokens (submission files only; local stdlib/proof imports not yet summed) | 40/40 langs (`strict-algo`); 28+ langs (`tuned`); 7 langs (`verified`, 54 impls) |
| **2. Assurance & Conformance** | `assurance` index + heuristic `[lo, hi]` band (`lang`, `compiler` + `tcb_loc`, `verification` `T0–T6`, dual Astra+Neon `aiAudit` + `raterAgreement`) | 1–99 index (higher = lower modeled hazard) | 40/40 langs in `scores.json`; 2,937/3,609 cells audited (exact + source-fallback; provenance must be separated); 29/54 verified impls declare `T6` mutations |
| **3. Build & Edit Cost** | `compileMs` (elapsed wall ms on runtime tasks), `compileRssMb` (cgroup v2 `memory.peak`, fallback `wait4` RSS), `scaleFuncs` (`32,64,128`), `scaleGenerics`/`scaleTypes` (`32,64`) (`coldMs`, `checkMs`, `incrUnchangedMs`, `incrLeafMs`, `incrSharedMs`, `badEditMs` in CPU ms) | wall ms vs. CPU ms (must keep labeled separately), MiB | 33/33 compiled `opt` langs have `compileRssMb` (781/2,786 runtime variants); 40/40 langs have `scaleFuncs` |
| **4. Execution Cost** | Paired wall `ratio` vs. GCC `-O2` (per-cell `ratioCi95`), split-PMU `insRatio` & `insM`, `rssMb`, `binaryBytes`, `jitSteadyMs` & `jitClass`, plus **performance portability** (`crossArch` Rust/GCC across 20 tasks, `rankCorrelations` over 239 shared x86-64/ARM64 cells: $\rho = 0.9755, \tau = 0.8745$) | ratio vs. GCC, M-insns, MiB, bytes, ms | 40/40 `opt` langs have `insRatio` (890/2,786 runtime variants); 15+ JIT runtimes have `jitSteadyMs` (83/336 classified slowdown or no steady state); optional tasks cover 5–7 langs |

*Note*: `crossArch` and `rankCorrelations` measure **performance portability**, not semantic soundness (which requires explicit cross-architecture output parity checks). Existing `D1`–`D6` labels remain as workload drill-downs beneath these four headings.

---

## 4. What We Are Not Measuring Yet (Prioritized Gaps)

### Priority 0 — Integrity Repairs (Must Land Before New Views)

1. **Mandatory Verification Evidence (`score.py` / `gate.py`)**
   - Require an explicit verification artifact rather than defaulting missing Tier 1–3 checks to passed or inferring Tier 4 from `not pspec.unsafe`.
   - Distinguish five states per tier: `passed`, `failed`, `untested`, `unsupported`, `stale`.
   - Wire Tier 6 proof-mutation results directly into `score.py` and surface exact vs. source-fallback AI audit provenance (`model_id`, source/spec/oracle hashes).
   - Remove the unverified honor-system proof discount: no audited obligation evidence → no `verified_source_multiplier`, no `formal_proof_pass_mult`, and no 86-point ceiling exemption.
2. **Coherent Build Identity & Tail Visibility (`aggregate.py` / `build-lang-benchmarks.mts`)**
   - Join speed, memory, compile time, and assurance strictly at full `(lang, backend, profile, track, variant)` identity on a **matched task set** — never pairing a `verified` build's assurance with an `opt` build's speed or fastest-of-any-profile rebuild time.
   - Display observed task count (`n / N`) and **worst-case ratio** alongside every geometric mean, and include optional-task failure/slowdown summaries so extreme outliers (e.g., Disp 339–7,250× on optional tasks) remain visible.
   - Keep `measurementKind` (cgroup peak vs. process RSS; elapsed wall ms vs. CPU ms) explicit; never silently combine them.
   - Update `merge_status_suite` and `check_suite_upgrade` with regression tests covering partial merges, stale metrics, and schema changes.
3. **Incremental Wrapper Parity, Seed Hygiene & Doc Sync**
   - Measure cold and incremental builds through identical wrapper paths (or measure and subtract wrapper no-op overhead) so C's `incr_build.py` Python startup floor does not skew edit timings.
   - Ensure `bench/suite/langs/disp/stress_emitter.py` consumes `DISP_STRESS_SEED` and assert generated-source digest changes under seed variation in `test_suite.py`.
   - Refresh `bench/suite/README.md` and `bench/suite/SCHEMA.md` to document current verification tiers, tuned variants, PMU/cgroup telemetry, and merge rules.

### Priority 1 — High-Signal Additions (Targeted Pilots First)

4. **Shared Per-Task Proof Obligations & Real Proof Overhead (Pilot: 1–2 Tasks, 2–3 Provers)**
   - *Gap*: Self-declared `proof_scope` is still gameable, and comparing unrelated implementations conflates algorithm differences with proof overhead.
   - *Design*: Start with a focused pilot on `binarytrees`, `lru`, and `revcomp` across Disp, Lean 4, and Verus:
     - Define authoritative **task-owned obligation IDs** in `tasks/<task>/obligations.toml` (e.g., termination, core invariant, functional equivalence to spec, I/O framing).
     - Mechanically check: (a) a named top-level theorem references the function actually called by `main`, (b) zero proof escapes (`sorry`/`axiom`/`assume`/`raw`/`external_body`), and (c) one **well-formed code mutation** per claimed obligation (mutating the implementation logic without causing a syntax/name error, asserting the specific obligation theorem fails).
     - Report **raw bytes + added bytes** (counting submission files *and* project-specific imported proof/helper/optimization files, including `.opt.disp`) and **raw seconds + added seconds** (measuring proof-check overhead by toggling proof verification on identical source where supported).
     - Keep `verified:kernel` and `verified:full` side by side where both exist; draw directed links between variants **only** when a declared, audited parent-child relationship exists (otherwise plot as a grouped set of points).
5. **Adversarial & Boundary Regressions Inside Tier 2 (`oracle.py --split holdout`)**
   - Rather than creating a redundant Tier 7, expand Tier 2 holdout vectors with the concrete bug classes dual audits repeatedly caught: `N = 0, 1`, large-index arithmetic probes (`spectralnorm` `N = 1449` and `N = 32769`), multi-chunk `>18 MiB` stdin streams, mixed CR/CRLF/unterminated-EOF headers, stack-depth `coro` probes, and hash-collision keys.
   - *Exit criterion*: Reintroducing each historical bug fails Tier 2.
6. **Absolute Edit Latency & Scaling Fits (Replacing Headline `localityRatio`)**
   - `incrLeafMs / coldMs` rewards slow cold builds (e.g., a 10.7 s leaf edit can score better than a 73 ms leaf edit).
   - Report **absolute `incrLeafMs`** and a per-size scaling fit (`a + b·N`, extending selectively to `N = 512`), plus a pilot `scale_proofs` emitter measuring leaf-lemma recheck time inside an $N$-theorem file.

### Priority 2 — Selective Experimental Expansions (Scoped Hardware & Protocols)

7. **Task-Appropriate Input Scaling & Runtime-Only Memory Caps**
   - Replace naive `0.25× / 1× / 4×` multipliers (infeasible for $O(N!)$ `fannkuchredux` or $O(2^N)$ `binarytrees`) with task-specific feasible work sizes plus independent startup measurements and fit residuals.
   - Add a **runtime-only** memory limit (`--run-mem-max`, distinct from compiler `--mem-max`, with swap disabled and enforced cgroups) sweeping limits across allocation-heavy tasks while retaining OOM failures in survival denominators.
   - Keep peak RSS and wall time as separate axes (do not publish `spaceTimeMbMs` or `insMb`).
8. **Deferred Pilots (Separate Protocols, Not Core Suite Requirements)**
   - **Package energy (RAPL)**: Requires an idle dedicated host, AMD/Intel domain discovery, batched runs $\ge 1$ s, idle-power subtraction, wrap handling, and explicit package-level attribution labels.
   - **Multi-core scaling & race checks**: Select parallel implementations by `par` badge (not literal variant name `tuned:par`), require a controllable worker-count protocol with matching CPU affinity, and run TSan as a separate correctness audit.
   - **Comprehension, edit-distance & diagnostic quality**: Separate controlled studies with predefined sampling rules, kept strictly distinct from deterministic hardware metrics.
   - **Ecosystem / IDE UX / hiring pool**: Explicitly out of scope.

---

## 5. Extending Existing `/status` Views & `GOALS.md` Integration

### 5.1 Minimal UI Extensions (No Redundant Overview Tab)

`/status` already implements performance-vs-assurance frontiers (`CapabilitiesView.svelte`), an assurance floor and time-amortization calculator (`CrossoverView.svelte` + `amortization.ts`), and hypervolume tables. Rather than adding a duplicate `channelProfiles` schema or a competing overview tab:
- **Repair joins in `build-lang-benchmarks.mts`**: Emit coherent per-build rows (`lang:backend:profile:track[:variant]`), exclude unmeasured ideal targets (`disp-ideal`) from empirical winners, and surface task coverage (`n/N`) and worst-case ratio beside geometric means.
- **Upgrade `CrossoverView.svelte`**: Make the assurance floor continuously adjustable, add an optional **2D `(edits, runs)` winner map** backed directly by the existing `amortization.ts` time-in-seconds equation, and keep absolute leaf-edit latency visible.
- **Expose proof & tuning deltas on task detail views**: Show raw and added bytes/seconds (including imported proof and `.opt.disp` files) beside verified and tuned variants, plus obligation-check badges from the Tier 2/6 pilot.

### 5.2 Grounding the Disp Formalization in `lib/search/scorer.disp`

`GOALS.md` calls for scoring **candidate programs against a formal specification**, not optimizing a noisy cross-language leaderboard index. Disp already has the right foundation in `lib/search/scorer.disp`: `Score : Type := Option(Nat)` (the tropical semiring `(min, +)` where invalid = `None = +∞` and valid = `Some(cost)` — treating correctness as a hard gate rather than trading it against speed).

Once the empirical time accounting is validated, we extend `lib/search/scorer.disp` with a tiny, dimensionally consistent, kernel-checked time-budget module (all costs in integer microseconds, verified via `scripts/probe.sh` against `core/kernel.disp` with zero `raw` escapes):

```disp
open use "lib/surface.disp"
open use "lib/nat.disp"
open use "lib/search/scorer.disp"

export Record.new("TimeBudget", {
	cold_us : Nat,
	edit_us : Nat,
	run_us : Nat
})

export Record.new("Workload", {
	edits : Nat,
	runs : Nat
})

let le_nat : Nat -> Nat -> Bool := nat_le

/// Componentwise weak dominance on a coherent build (all terms in microseconds).
weakly_dominates : TimeBudget -> TimeBudget -> Bool := {a, b} =>
	and(le_nat(a.cold_us, b.cold_us),
	and(le_nat(a.edit_us, b.edit_us),
		le_nat(a.run_us, b.run_us)))

/// Dimensionally consistent total time in microseconds: cold + edits * edit + runs * run.
total_time_us : Workload -> TimeBudget -> Nat := {w, b} =>
	Nat.add(b.cold_us,
		Nat.add(Nat.mul(w.edits, b.edit_us),
			Nat.mul(w.runs, b.run_us)))

/// Gate total time behind formal/spec validity using `lib/search/scorer.disp`.
gated_score : Bool -> Workload -> TimeBudget -> Score := {valid, w, b} =>
	if (valid) { Score.ok(total_time_us(w, b)) } else { Score.inf }
```

Target proofs and real feedback loop (Phase 4):
1. **Weak dominance**: `weakly_dominates(a, b) == true` implies `le_nat(total_time_us(w, a), total_time_us(w, b)) == true` for every `Workload` `w`.
2. **Conditional rewrite promotion**: For an equivalence-proved `.opt.disp` rewrite saving `save_us > 0` per run at added one-time cost `overhead_us = search_us + verify_us + added_build_us` (with unchanged edit cost), total time strictly decreases iff `runs * save_us > overhead_us`.
3. **One closed optimizer loop**: Wire `lib/search/scorer.disp` to one `bench/suite/` task (spec as hard validity gate, metered native cost as score), generate or select one verified `.opt.disp` rewrite, and confirm faster execution on held-out native runs. (Because unary `Nat` multiplication is only for proofs/reference arithmetic, runtime evaluation uses machine `U64` proven equivalent to the reference model.)

---

## 6. Anti-Gaming Defenses

| Failure Mode | Concrete Defense |
| --- | --- |
| **Honor-system formal proofs** (`verified` flag without checking real theorems or mutations) | Mandatory verification artifact in `score.py`; task-owned obligation IDs; well-formed code mutations per obligation; untested/missing checks get zero credit |
| **Frankenstein language rows** (mixing `verified` assurance with `opt` speed) | Enforce coherent `(lang, backend, profile, track, variant)` joins on matched task sets; show `n/N` coverage and worst-case ratio beside every mean |
| **Incremental wrapper / clock distortion** (`incr_build.py` overhead; CPU ms vs. wall ms) | Match cold/incremental wrappers (or subtract measured no-op floor); tag clock & RSS scope (`measurementKind`) explicitly |
| **Gamed size & overhead ratios** (code golf, hidden stdlib/proof imports, bloated strict baselines) | Rename to Source Footprint; publish raw + added bytes including counted local proof/helper/`.opt.disp` files; verify `strict` and `verified` sources actually differ |
| **Gamed locality ratios** (`incrLeafMs / coldMs` rewarding slow cold builds) | Report absolute `incrLeafMs` + scaling slope `a + b·N` rather than ratio alone |
| **Silent large-input / edge-case bugs** (overflows, 16 MiB truncation, stack exhaustion) | Add concrete boundary regression vectors directly into Tier 2 holdouts |
| **Stress dead-code elimination & stale caches** | Verify `--seed` / `DISP_STRESS_SEED` mutates generated source digests (including Disp) while keeping exact oracle checksum invariance |

---

## 7. Phased Roadmap & Concrete Exit Criteria

1. **Phase 0 — Repair Evidence & Identity Integrity (First)**
   - Make verification reports mandatory in `score.py` (`passed`/`failed`/`untested`/`unsupported`/`stale`), ingest Tier 6 outcomes, expose exact vs. fallback audit provenance, and require audited proof evidence before granting proof discounts.
   - Fix coherent per-build joins in `build-lang-benchmarks.mts` / `/status`, show coverage `n/N` and worst-case ratios, fix C incremental wrapper parity, wire `DISP_STRESS_SEED` into Disp's `stress_emitter.py`, and update `bench/suite/README.md` + `SCHEMA.md`.
   - *Exit criteria*: Deleting a proof or failing a verification tier lowers the published score; every `/status` point traces to one real build on a matched task set; unit tests cover `merge_status_suite` and `check_suite_upgrade`.

2. **Phase 1 — Focused `/status` Extensions**
   - Make `CrossoverView.svelte`'s assurance floor continuously adjustable and add a 2D `(edits, runs)` winner map backed by `amortization.ts`.
   - Surface absolute `incrLeafMs`, matched time/memory frontiers, and raw + added proof/tuning bytes and seconds.
   - *Exit criteria*: Zero duplicate overview tabs or conflicting composite scores; Playwright visual check passes with zero console/page errors.

3. **Phase 2 — Proof-Depth Pilot & Tier 2 Boundary Regressions**
   - Author `obligations.toml` + code-level mutations for 3 tasks (`binarytrees`, `lru`, `revcomp`) across Disp, Lean 4, and Verus, comparing `verified:kernel` vs. `verified:full` with exact added bytes/seconds.
   - Fold known overflow, truncation, stack-depth, and empty-input bugs into Tier 2 holdout vectors across `CORE15`.
   - *Exit criteria*: Every claimed proof obligation has a well-formed code mutation that fails the target theorem; reintroducing each historical audit bug fails Tier 2.

4. **Phase 3 — Selective Physical Depth**
   - Add task-specific scaling sizes + startup intercepts, runtime-only `--run-mem-max` sweeps (swap off, OOMs counted in denominators), and a pilot `scale_proofs` emitter for provers.
   - Run energy (RAPL) and `par`-badge thread-scaling/TSan experiments only as isolated pilots on dedicated hardware.
   - *Exit criteria*: Scaling residuals and tight-RAM survival rates publish cleanly for pilot tasks without degrading core gate runtime.

5. **Phase 4 — Verified Time-Budget Model & Closed `GOALS.md` Optimizer Loop**
   - Land the kernel-checked `TimeBudget` / `gated_score` extension beside `lib/search/scorer.disp`, proving weak dominance and the conditional rewrite promotion rule.
   - Run one end-to-end closed optimizer loop on a `bench/suite/` task through `scorer.disp` and validate the accepted `.opt.disp` rewrite on held-out native runs.
   - *Exit criteria*: Zero `raw` escapes in the model proofs; at least one optimizer-accepted rewrite passes the spec gate and measures faster on held-out native runs.
