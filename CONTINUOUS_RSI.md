# Continuous Recursive Self-Improvement (`CONTINUOUS_RSI.md`)

> Architecture and phased rollout plan for continuous, kernel-verified recursive self-improvement across a private x86-64 control host and two shared ARM64 + GPU worker nodes — unifying Disp's scoring/duel logic in native Disp, keeping OS isolation and transport in a thin host shell, and replacing ad-hoc scripts with one append-only receipt format and one owner-pinned judge binary.
>
> *Revision 3 — supersedes Revision 2's completed Phase 0 / Wave 1 rollout and outdated ARM `disp-boot` assumptions, incorporating two rounds of independent architectural convergence.*

## 1. Current Baseline and What Blocks Next-Stage RSI

Disp already has both the formal verification foundations ([GOALS.md](GOALS.md), archived milestone baseline in [archive/docs/OPTIMIZATION_PLAN.md](archive/docs/OPTIMIZATION_PLAN.md)) and the initial multi-machine RSI infrastructure shipped on `main`:

- **Pinned trusted kernel:** [core/kernel.disp](core/kernel.disp) (locked by [core/kernel.lock.json](core/kernel.lock.json), exported and checked via [core/export.py](core/export.py)) rejects unsound rewrites automatically.
- **Native AArch64 backend and `disp-boot` runtime parity:** [lib/aarch64/](lib/aarch64/isa.disp) compiles first-order Disp views to AArch64 machine code, and [boot/disp-boot/](boot/disp-boot/src/aarch64.rs) now supports native AArch64 W^X JIT execution, `gc_tick` arena compaction ([boot/disp-boot/src/io.rs](boot/disp-boot/src/io.rs)), and module-cache file operations (`file_region`, `read_file_sha`, `load_elf_dag_sha`).
- **Wave 1 + Wave 2A speedups shipped:** Cold certificate-DAG deduplication and overlay guard lifting ([loader.disp](lib/frontend/loader.disp), [guards.disp](lib/guards.disp)), frontend metadata deduplication + six verified bucket overlays ([assoc_set.disp](lib/frontend/assoc_set.disp), [bench/assoc/README.md](bench/assoc/README.md)), cold proof-replay speedups ([auto.disp](lib/prover/auto.disp), [glue_core.disp](lib/presheaf/glue_core.disp): `TreeConv 15` down to `4.22 s` cold / `2.94 ms` kernel check, `NatConv 1,000` `7.85 s` cold), shift-safe proof-policy cohort gating ([evolve.py](archive/experiments/proof-policy/evolve.py)), and four reusable virtual-double-category refinement combinators ([dedup.disp](lib/virtual_double/dedup.disp), [fold.disp](lib/virtual_double/fold.disp), [memo.disp](lib/virtual_double/memo.disp), [repr.disp](lib/virtual_double/repr.disp)).
- **Live cluster plumbing:** Verified CAS hub, multi-core worker daemon, outbound SSH sync bridge, shared agent blackboard, 60-second watchdog, GET-only tailnet dashboard, and sandboxed acceptance gate ([scripts/rsi/hub.py](scripts/rsi/hub.py), [worker.py](scripts/rsi/worker.py), [hub_sync.py](scripts/rsi/hub_sync.py), [blackboard.py](scripts/rsi/blackboard.py), [watchdog.py](scripts/rsi/watchdog.py), [gate.py](scripts/rsi/gate.py)).

**What actually blocks autonomous, multi-machine hillclimbing right now (Phase 0 live defects):**

1. **The acceptance gate never runs timing benchmarks**, and its [sandbox wrapper](scripts/rsi/gate.py) silently falls back to running without a network namespace when `unshare -Urn` is unavailable.
2. **[scripts/rsi-pair-bench.py](scripts/rsi-pair-bench.py) runs both arms against the same `DISP_ROOT`**, so any library-only diff (such as [lib/prover/auto.disp](lib/prover/auto.disp)) compares the source tree against itself.
3. **Disconnected and leaky scoring:** Five separate copies of the alternating-pair loop exist in Disp ([meta_economics.disp](lib/legacy_compiler/flywheel/meta_economics.disp), [compiler.disp](lib/legacy_compiler/flywheel/compiler.disp), [transfer.disp](lib/legacy_compiler/flywheel/transfer.disp), [bench/assoc/measure.disp](bench/assoc/measure.disp), [test/generation-fixture.disp](test/generation-fixture.disp)), `generation_gain` collapses broken runs, no change, and slowdowns to `0`, `meta_u64_to_score_nat` in [meta_driver.disp](lib/legacy_compiler/flywheel/meta_driver.disp) saturates above ~131k cycles, and [meta_outer.disp](lib/legacy_compiler/flywheel/meta_outer.disp) repeatedly selects on `heldout_targets`, leaks held-out scores into LLM history, and compares cycle savings against nanosecond costs.
4. **Benchmark split leakage:** [bench/rsi-manifest.json](bench/rsi-manifest.json) is only read by a unit test, places `synth_cert_warm` in `train` and `synth_cert_cold` in `heldout` (same test file), has `warm_single_proof` preload held-out modules, and shares 32 transitive files across import closures. Meanwhile [hub_sync.py](scripts/rsi/hub_sync.py) pushes all missing artifacts and [watchdog.py](scripts/rsi/watchdog.py) merges train and held-out logs into summaries.
5. **ARM timing and replay bugs:** [boot/disp-boot/src/io.rs](boot/disp-boot/src/io.rs) returns raw ARM counter ticks instead of the `median_ns` already computed in [aarch64.rs](boot/disp-boot/src/aarch64.rs); [meta_economics.disp](lib/legacy_compiler/flywheel/meta_economics.disp) hardcodes x86 and pre-sums target cycles before comparing pairs; [Eff.handle_replay](lib/search/eff.disp) uses a non-consuming lookup so repeated clock reads return identical timestamps.
6. **Hub sync & quiet-timing races:** [hub_sync.py](scripts/rsi/hub_sync.py) acquires bridge leases after remote acceptance, dumps all pending work to the first remote, syncs remotes sequentially, and accepts some late completions after lease expiry. There is no physical-host quiet lock to pause worker slots during timing duels.

**Scope boundary:** This plan supersedes [archive/docs/OPTIMIZATION_PLAN.md](archive/docs/OPTIMIZATION_PLAN.md) as the active optimization roadmap. Lean 4 / Rocq 9 and kernel-store tracks in [CATEGORICAL_SOUNDNESS_PLAN.md](CATEGORICAL_SOUNDNESS_PLAN.md) remain separate human-gated PRs.

---

## 2. Split-Plane Architecture, ISA Boundaries, and Security

### 2.1 Control Host vs. Stateless Shared Workers

```mermaid
flowchart LR
    subgraph Control["Control Host (Private x86-64)"]
        Coord["Swarm Coordinator &<br/>Frontier LLM Agents"]
        Hub["RSI Hub + CAS +<br/>Outbound SSH Sync"]
        Gate["Serialized Gate (acceptance.lock)<br/>+ Owner-Pinned decide.disp ELF<br/>+ Private Held-Out Storage"]
        Watch["60s Watchdog +<br/>GET-Only Tailnet Webpage"]
    end

    subgraph Workers["2x Shared ARM64 + GB10 Nodes (Zero Secrets, rsi.slice <= 64 GiB)"]
        WA["Worker A (ARM64 JIT + GB10)<br/>Shared flock for verify/search"]
        WB["Worker B (ARM64 JIT + GB10)<br/>Exclusive flock for quiet duels"]
    end

    Coord -->|"candidates & tasks"| Hub
    Hub -->|"outbound SSH (no tokens)"| WA
    Hub -->|"outbound SSH (no tokens)"| WB
    Coord -->|"candidate branches"| Gate
    Gate -.->|"direct outbound SSH quiet duel<br/>(bypasses hub, pair lines on stdout)"| WB
    Gate -->|"sanitized aggregate verdicts"| Watch
    Hub -->|"telemetry"| Watch
```

### 2.2 Honest `aarch64`, `x86_64`, and GB10 Boundaries

Both worker nodes run `aarch64` Linux (20 ARM64 cores, **121 GiB unified CPU+GPU memory**, NVIDIA GB10 GPU with CUDA/PyTorch and `libvulkan.so.1` + NVIDIA ICD, `rustc`/`cargo`, user-scope `systemd-run`, no sudo/Docker, `earlyoom` active).

- **What runs natively on `aarch64` workers now:** Packed 40-view W^X JIT `disp-aarch64` executes cold verification workloads directly on ARM64 with arena compaction and module-cache IO enabled; native Rust/Python combinatorial search, PyTorch/CUDA proposal ranking ([bench/proposals/](bench/proposals/README.md)), and GB10 Vulkan SPIR-V 1.3 kernel verification and timing ([bench/wire/gpu.py](bench/wire/gpu.py) `--hosts`) all run on both workers.
- **Remaining ARM / GB10 constraints:**
  1. [boot/disp-boot/src/io.rs](boot/disp-boot/src/io.rs) returns raw ARM counter ticks for `bench_aarch64_tree` even though [aarch64.rs](boot/disp-boot/src/aarch64.rs) already computes frequency and `median_ns` — fix in Phase 0 so ARM and x86/wall timings never mix units.
  2. Outer self-evolution ([meta_standalone.disp](lib/legacy_compiler/flywheel/meta_standalone.disp), [meta_spec.disp](lib/legacy_compiler/flywheel/meta_spec.disp)) and the AArch64 simulator hook ([meta_tools.disp](lib/legacy_compiler/flywheel/meta_tools.disp)) are still x86-only. Keep ARM outer promotion disabled until emitter, verifier, and tool construction are genuinely arch-aware; start ARM/GB10 benchmark rows with verified inner snippets and GPU kernels, and re-calibrate whole-compiler ARM runs post-JIT before enabling them as gate rows.
  3. Cross-packing a 40-view `disp-aarch64` binary currently emits `--aarch64-dag` on x86-64 and packs via `disp-boot` on ARM64; defer new standalone AArch64 ELF emission until the native judge is live.

### 2.3 Security, Credential Isolation, and Co-Resident Limits

1. **Zero secrets on shared worker nodes:** No LLM API/OAuth tokens, GitHub tokens, SSH keys, or signing material ever touch worker nodes. Workers run loopback-only hubs with no auth; all sync and remote duels are initiated outbound from the control host over private SSH.
2. **Untrusted-candidate isolation (fail closed):**
   - Workers may submit **only** `lib/**/*.disp` patches (never Rust/Python/shell/gate edits).
   - Every gate verification and benchmark arm runs inside a networkless user namespace (`unshare -Urn`), scrubbed `$HOME`, and fresh per-candidate `DISP_MOD_CACHE_DIR`. If namespace isolation is unavailable on the control host, [gate.py](scripts/rsi/gate.py) **must fail closed** instead of continuing unsandboxed; if unavailable on an ARM worker, ARM timing results remain advisory only.
   - In-process `bench_x86_tree` / `bench_aarch64_tree` timing is permitted **only** for code emitted and verified by the incumbent toolchain. All other candidate code is timed as a separate isolated process.
   - Worker logs are rendered strictly as escaped plain text (`textContent`) on the webpage and passed to any LLM monitor only via parsed structured fields plus bounded sanitized tails.
3. **One combined `<= 64 GiB` CPU+GPU ceiling (`rsi.slice`):** Configure one persistent user slice `rsi.slice` per worker (`MemoryMax=64G`, `MemorySwapMax=0`, `CPUQuota=1400%`), launch jobs inside `rsi-<job_id>.scope` with `DISP_NO_CAP=1` so child scripts cannot escape `rsi.slice`, and check `/proc/meminfo` `MemAvailable` + per-process GPU memory before starting. Never kill by pattern (`pkill -f`); stop only recorded owned scopes.
4. **External config & state:** `$RSI_CONFIG_FILE` and `$RSI_STATE_DIR` live at absolute paths outside git checkouts and `.disp-cache/`.

---

## 3. Native-Disp Judge, Unified Receipts, and Anti-Leakage Gate

The clean boundary follows [GOALS.md](GOALS.md): **native Disp owns scoring algebra, alternating-pair schedules, receipt validation, and admission decisions; the thin host layer owns OS isolation, process supervision, SSH transport, and hardware drivers.**

### 3.1 Three-File Native Layout & Owner-Pinned Judge Binary

Moving a Disp source file out of `lib/` prevents policy edits from busting [scripts/compiler-key.sh](scripts/compiler-key.sh) or `disp evolve`'s `lib/` sweep, **not** from candidate tampering (since any Disp file still imports modules like [lib/wasm/u64.disp](lib/wasm/u64.disp)). Trust comes from compiling the judge into an **owner-pinned binary** executed from an isolated working directory and cache.

| File | Side & Tier | Responsibility (~LOC) |
|---|---|---|
| `lib/search/judge.disp` | Checked, **Tier 1a** | Pure boolean/small-`Nat` counting fold (`shown`) and 3-way admission (`Accept \| Reject \| Inconclusive`) over row outcomes, with 4 kernel-checked laws: a bad run never accepts, a floor failure never accepts, flipping a loss to a win never turns accept into reject, and too few pairs never accept. Zero 64-bit arithmetic in the kernel (~60–90 lines). |
| `lib/search/duel.disp` | Raw, **Tier 1a** | Exact overflow-safe `U64` margin checks (`faster`, `not_slower`) and one shared alternating-pair driver collapsing **all five** existing Disp loops ([meta_economics.disp](lib/legacy_compiler/flywheel/meta_economics.disp), [compiler.disp](lib/legacy_compiler/flywheel/compiler.disp), [transfer.disp](lib/legacy_compiler/flywheel/transfer.disp), [bench/assoc/measure.disp](bench/assoc/measure.disp), [test/generation-fixture.disp](test/generation-fixture.disp)) (~80 lines). |
| `scripts/rsi/decide.disp` | Raw entrypoint, **Tier 1a** | Pinned gate CLI outside `lib/` (already Tier 1a in [common.py](scripts/rsi/common.py) and covered by CI): parses plain-text receipts, checks workload plans and margins, and prints the recomputed admission verdict (~100 lines). |

- **Preserve checked `Score = Option(Nat)`** in [lib/search/scorer.disp](lib/search/scorer.disp) untouched for deterministic costs and `Below` proofs; delete `meta_u64_to_score_nat` in [meta_driver.disp](lib/legacy_compiler/flywheel/meta_driver.disp) and rank empirical timings directly on `U64`.
- **Owner-pinned binary:** Whenever judge policy changes (a human-reviewed Tier 1a commit), the owner compiles `scripts/rsi/decide.disp` to a native binary and records its path and SHA-256 alongside `incumbent_disp` in `$RSI_CONFIG_FILE`. [gate.py](scripts/rsi/gate.py) runs that pinned binary from an immutable cwd/cache — candidate diffs in `lib/` can never touch the judge.

### 3.2 One Append-Only Text Receipt Format (`bench/` Unification)

Follow the proof-checking pattern already established in [lib/legacy_compiler/flywheel/evidence.disp](lib/legacy_compiler/flywheel/evidence.disp): untrusted measurement log, tiny deterministic checker that always recomputes the verdict on load.

- **One append-only plain-text file per duel:**
  - **Header** (written before pair 1): schema version, run ID, frozen policy and manifest digests, base and candidate executable + source digests, host/arch/unit, preregistered primary row, and required floor rows.
  - **`pair` lines** (one per alternating measurement): workload row (namespaced by host/backend, e.g. `x86/std_load`, `aarch64/word_laws_cold`, `gb10/wire_add`), pair ordinal, execution order (`AB` or `BA`), raw `(base, cand)` decimal `U64` timings read via `Cost.parse` (avoiding [lib/data/json.disp](lib/data/json.disp)'s unary `Nat` numbers), status, and output/proof/checked-declaration fingerprints.
  - **Decision is derived, never authoritative:** `decide.disp` validates the header against the pinned plan, rejects missing/extra/reordered/bad-unit/bad-coverage rows, and recomputes the verdict. Large artifacts are referenced only by SHA-256 digest.
- **Specialist benchmark harnesses stay specialized:** [bench/clbg/](bench/clbg/README.md), [bench/antt/](bench/antt/README.md), [scripts/proof_bench.py](scripts/proof_bench.py), [bench/wire/gpu.py](bench/wire/gpu.py), [bench/assoc/measure.disp](bench/assoc/measure.disp), and [scripts/rsi-pair-bench.py](scripts/rsi-pair-bench.py) keep their own execution semantics (persistent sessions, edit replays, `measure-elf.c`, Vulkan dispatch) and emit `pair` lines so every suite feeds the single native judge.
- **Experimental Layer 2 checker-proposal profile (`--profile checker`):** [scripts/rsi/checker_gate.py](scripts/rsi/checker_gate.py) (wired into [gate.py](scripts/rsi/gate.py) via `--profile checker --checker-proposal <json>`, human-merge-only) validates `lib/checkers/**/*.disp`-only Layer 2 checker proposals against frozen Layer 0/1 (`core/min_kernel.disp` or `core/kernel.disp`), enforcing 3-phase incumbent verification (`DISP_MOD_CACHE=0` cold, clean cache-fill, true warm hit) with an ephemeral Tier-1a-inlined `gate_bind_check.disp` binding `refinement_theorem` to `candidate_checker`, pinned-baseline vs candidate AB/BA benchmarking via [scripts/bench-layer2-checker.py](scripts/bench-layer2-checker.py) (currently emitting structured integer-ns JSON; append-only `pair` receipt emission for `decide.disp` is planned), and an optional policy-gated existing-witness export smoke check via [core/export_witness.py](core/export_witness.py) (see [CATEGORICAL_SOUNDNESS_PLAN.md](CATEGORICAL_SOUNDNESS_PLAN.md) §6).
- **Keep `--replay-io` ([lib/frontend/program.disp](lib/frontend/program.disp)) for interactive Disp debugging and deterministic tests**, and fix [Eff.handle_replay](lib/search/eff.disp) to consume events in order rather than returning the first matching key repeatedly.

### 3.3 Minimal Lexicographic Admission & Early-Stopping Rule

**No weighted compensation across workloads or architectures.** A big `TreeConv 15` speedup cannot mask a `lib/std.disp` or `self_build` regression, and x86, ARM64, and GB10 rows are never pooled.

Admission proceeds strictly in order:

1. **Correctness & coverage:** Matching outputs, incumbent-verified proofs (closing `Scorer.of_guard`'s missing-settings gap), checked declaration count `>=` base, and complete protocol. Any correctness failure rejects immediately; missing measurements or host noise yield `Inconclusive`.
2. **One overflow-safe `U64` margin rule for both wins and regression floors** (verified in Disp; rejects zero or saturated `U64.max` timings first):
   ```disp
   raw faster := {part, a, b} =>
   	U64.lt_u(b, a) && U64.lt_u(U64.div_u(U64.sub(a, U64.one), part), U64.sub(a, b))
   raw not_slower := {part, a, b} =>
   	U64.le_u(b, a) || U64.le_u(U64.sub(b, a), U64.div_u(a, part))
   raw rec shown := {need, spare, hits} =>
   	if (is_zero(need)) { "shown" }
   	else if (hits.is_nil) { "more" }
   	else if (hits.head) { shown(nat_pred(need), spare, hits.tail) }
   	else if (is_zero(spare)) { "not shown" }
   	else { shown(need, nat_pred(spare), hits.tail) }
   ```
   - **9 of 10 alternating pairs (`need=9, spare=1`):** `1.07%` one-sided null false-positive rate under independent fair signs (vs `18.75%` for 4 of 5). Allowing at most 1 miss across 5 `AB` + 5 `BA` pairs guarantees both order medians clear the margin automatically.
   - **Built-in early stopping:** Stops as soon as `spare` hits `0` (2nd miss), cutting non-improving candidates at ~2 pairs (~404 s on a 101 s cold workload) with no separate screen-vs-confirmation protocol needed. (Run the primary row first, then floor rows cheapest-to-slowest.)
3. **Every floor row must be `"shown"`, then the preregistered primary row must be `"shown"`.**
4. **Noise calibration and drift detection use the exact same judge:** Base-vs-base A/A must pass the floor and fail the win (otherwise that workload is removed from the manifest); a weekly duel against a fixed older reference compiler catches slow compounding 2–4% regressions.
5. **Economic payback (`generation_profitable`):** Sums absolute nanoseconds *after* per-row checks pass, and gates only `disp evolve` compiler generations (not ordinary human/agent PRs).
6. **Per-pair watchdog heartbeat:** [gate.py](scripts/rsi/gate.py) updates `gate-status.json` after every pair so the 1,800 s watchdog checks per-pair liveness (with a separate draining stage and a 4,200 s total campaign cap for slow cold suites).

### 3.4 Two-Tier Protection and Private Held-Out Storage

| Tier | Protected Paths | Rule |
|---|---|---|
| **Tier 1a — Immutable TCB & Judge** | `core/**`, `boot/**`, `bin/disp`, `scripts/**`, `test/**`, `.github/workflows/**`, `lib/search/judge.disp`, `lib/search/duel.disp`, `bench/rsi-manifest.json` | Zero autonomous edits. Any diff touching Tier 1a (including renames or non-UTF-8 paths) is quarantined to `needs_human`. |
| **Tier 1b — Verifier Plumbing (Human-Merge Only)** | `lib/frontend/{loader,mod_cache,module,state,cli,rows}.disp`, `lib/guards.disp`, `lib/cert.disp`, `lib/tools/*` | Swarm may open PRs, never auto-merge. Gate cross-verifies every affected module with **both** incumbent `main` and candidate compilers, asserts identical checked-declaration counts, runs CI negative suites, and validates new `@x86` views against `self-build --no-x86-opt`. |

- **Split hygiene:** Keep [bench/rsi-manifest.json](bench/rsi-manifest.json) strictly **training-only** (explicitly allowing shared foundational imports such as `lib/prelude.disp` and `lib/data.disp` while prohibiting shared measured targets, fixture families, and preload targets).
- **Private held-out & shift storage:** Store held-out/shift workload definitions and raw transcripts in a private gate directory outside `hub_sync.py` artifact sync and `watchdog.py` summaries. Debit the daily query cap (`<= 3` queries/track/UTC day) in a durable ledger under `acceptance.lock` **before pair 1** so a crash still consumes the reservation; return only the aggregate verdict to proposers.

---

## 4. Parallelism, Quiet-Host Timing, and Trusted ARM/GB10 Duels

Keep [boot/disp-boot](boot/disp-boot/src/io.rs) single-threaded and deterministic, and separate parallelism cleanly by measurement sensitivity:

### 4.1 Two Execution Layers (No Closure Serialization)

1. **Local in-process search ([lib/search/trial.disp](lib/search/trial.disp)):** Keep `Search.run` for single-process search. Extract a leaf-proposal runner that reserves fuel in rank order, evaluates independent leaf proposals concurrently, breaks ties by proposal rank, charges **summed worker CPU/attempt time** (never wall time, which hides fan-out cost), and is tested for `seq == par` equality under a deterministic clock. Keep nested `Search.ask` sequential until fuel splitting is explicit.
2. **Multi-machine cluster ([scripts/rsi/hub.py](scripts/rsi/hub.py), [worker.py](scripts/rsi/worker.py), [hub_sync.py](scripts/rsi/hub_sync.py)):** Keep the existing plain-data hub/worker/SSH bridge as the durable state machine (avoiding `EvalBatch` or serializing Disp `Eff` closures across crashes/SSH). Fix four concrete bugs:
   - Acquire the bridge lease **before** pushing a task to a remote, releasing it if push fails.
   - Cap each push to the remote's free slots instead of dumping all pending tasks to the first remote.
   - Sync remotes concurrently instead of sequentially.
   - Lease a task only once its `input_artifacts` exist (free dependency DAG) and tag heartbeats/completions with an `attempt` epoch (never accept late timing results).
   - Defer moving cluster scheduling decisions into a pure Disp transition function (`step(State, Event) -> (State, List(Command))`) to V3 once the event vocabulary stabilizes.

### 4.2 Unbounded Screening vs. Host-Exclusive Quiet Duels

- **Unbounded parallel screening (noise-free):** Candidate generation, kernel/proof/lint soundness checks, and deterministic cost proxies (`Scorer.staged` + `Below`: sizes, op counts, simulator estimates, deterministic step counts) scale across every core on every node. Cache **deterministic facts only** in CAS keyed by `(compiler_sha, kernel_sha, source_closure_sha, mode)` — **never cache noisy timings**, which freezes luck.
- **Host-exclusive quiet timing via OS `flock`:** CPU affinity alone (`taskset -c 0`) fails because worker slots share memory bandwidth, caches, and unified CPU+GPU power budgets (and slot 0 defaults to CPU 0). Instead:
  - Ordinary worker slots and background GPU jobs take a **shared `flock`** *before* leasing work.
  - A quiet duel acquires a **turnstile lock** (stopping new work from starving the duel) and then an **exclusive host `flock`** (draining all local worker slots and GPU work cleanly; the kernel auto-releases both locks on crash).
  - Before each pair, verify external host load and GPU utilization (never discard a pair *after* seeing its timing). While one worker node runs a quiet duel, the other worker node and the control host keep running verification and search.

### 4.3 Trusted ARM64 & GB10 Timing Authority

The x86-64 control host's `acceptance.lock` gate is the sole admission authority; the owner-controlled ARM64 + GB10 nodes act as trusted measurement instruments running untrusted candidates (no signing keys or worker tokens required):

1. Under `acceptance.lock`, the control host freezes the candidate, checks correctness, and copies the base tree, candidate tree, and pinned runner to one worker over outbound SSH (`--no-sync`), verifying SHA-256 digests.
2. The pinned runner takes the host's quiet lock, runs each arm inside `unshare -Urn` (fail-closed; ARM stays advisory if unavailable), times from the parent process, checks outputs/decl counts, and streams `pair` lines back on stdout bound to the fresh run ID and host.
3. The control host passes those lines directly into its pinned `decide.disp` binary. Nothing flows through the untrusted hub. One worker node can screen while the other runs independent confirmation.

---

## 5. Phased Execution Roadmap & Open Decisions

### 5.1 Native Judge & Cluster Roadmap

| Phase | Concrete Deliverables | Exit Gate |
|---|---|---|
| **Phase 0 — Live Bug Fixes** *(failing-first tests)* | 1. [rsi-pair-bench.py](scripts/rsi-pair-bench.py): separate `DISP_ROOT`, cwd, and `DISP_MOD_CACHE_DIR` per arm (use AnTT's `--root`).<br>2. [gate.py](scripts/rsi/gate.py): fail closed when `unshare -Urn` is unavailable; wire mandatory correctness targets.<br>3. [meta_outer.disp](lib/legacy_compiler/flywheel/meta_outer.disp): select on train targets, stop leaking held-out scores into LLM history, fix cycles-vs-ns payback.<br>4. [meta_economics.disp](lib/legacy_compiler/flywheel/meta_economics.disp): arch-aware dispatch + per-target comparison instead of pre-summing.<br>5. [boot/disp-boot/src/io.rs](boot/disp-boot/src/io.rs): return `median_ns` computed in [aarch64.rs](boot/disp-boot/src/aarch64.rs) instead of raw ticks.<br>6. [lib/search/eff.disp](lib/search/eff.disp): make `Eff.handle_replay` consume events in order.<br>7. [watchdog.py](scripts/rsi/watchdog.py), [hub_sync.py](scripts/rsi/hub_sync.py), [bench/rsi-manifest.json](bench/rsi-manifest.json): keep held-out logs out of summaries/sync, fix the 4 hub sync/fencing bugs, remove manifest split overlaps. | Every fix backed by a failing-first unit test; `meta_outer.disp` no longer touches held-out data during selection; `rsi-pair-bench.py` detects a planted library-only slowdown. |
| **V1 — One Native Judge** | Add `lib/search/judge.disp` (checked), `lib/search/duel.disp` (raw), and `scripts/rsi/decide.disp` (owner-compiled pinned binary); protect all three plus `bench/rsi-manifest.json` as Tier 1a in [common.py](scripts/rsi/common.py); collapse all 5 Disp pair loops; delete `meta_u64_to_score_nat`; wire [gate.py](scripts/rsi/gate.py) to run duels, update per-pair heartbeats (and add `checker_verify`/`checker_bench`/`witness_export_smoke` deadlines to [watchdog.py](scripts/rsi/watchdog.py)), and enforce the private daily held-out query ledger; shrink [rsi-pair-bench.py](scripts/rsi-pair-bench.py) to process supervision emitting `pair` lines. | Base-vs-base A/A passes floor and never wins; a planted 10% slowdown is rejected; shadow-mode replays match live decisions identically. |
| **V2 — Quiet Cluster & ARM/GB10 Duels** | Add host-exclusive `flock` draining across [worker.py](scripts/rsi/worker.py) and worker job launchers; wire outbound SSH ARM64/GB10 duels from `gate.py`; emit `pair` lines from [bench/clbg/](bench/clbg/README.md), [bench/antt/](bench/antt/README.md), [scripts/proof_bench.py](scripts/proof_bench.py), and [bench/wire/gpu.py](bench/wire/gpu.py); add ranked leaf parallelism to [lib/search/trial.disp](lib/search/trial.disp) with `seq == par` tests. | A duel cleanly drains a busy worker and releases on `SIGKILL`; ARM64 snippet and GB10 shader duels produce verified verdicts on the control host. |
| **V3 — Compounding & Cleanup** | Draw fresh generated sizes (`treeconv:N`, `fan:N`) for held-out suites; add weekly fixed-reference drift duels; retire duplicate timing parsers in [evidence.disp](lib/legacy_compiler/flywheel/evidence.disp) (retaining semantic/artifact checks); optionally lift cluster scheduling policy into a pure Disp transition function once the event schema stabilizes. | Three promoted compiler generations hold or improve against the fixed reference after charging discovery + verification cost. |

### 5.2 Remaining Optimization Backlog (Waves 2B–4)

- **Wave 2B (Verified Runtime & x86):** Universal `U64` bridge in [rt_fork.disp](lib/wire/rt_fork.disp) enabling [rt_fork_asm.disp](lib/wire/rt_fork_asm.disp) in [elf64.disp](lib/x86/elf64.disp); bounded `U64` counter witness in [x86_loop_proof.disp](lib/wire/x86_loop_proof.disp); top `perf.py` `@x86` views cross-checked with `--no-x86-opt`; automated `--aarch64-seed` cross-packing in [scripts/bootstrap.sh](scripts/bootstrap.sh).
- **Wave 2C (Higher-Order Lowering) & 2D (GB10 Vulkan Optimization):** Extend [higher_order.disp](lib/wire/higher_order.disp) beyond flat loops; wire verified [lib/gpu/opt.disp](lib/gpu/opt.disp) / [lib/gpu/proofs.disp](lib/gpu/proofs.disp) rewrites to GB10 Vulkan `pair` duels via [bench/wire/gpu.py](bench/wire/gpu.py) `--hosts`.
- **Wave 3 (Closed Self-Acceleration):** Wrap `disp evolve --state-dir=DIR` ([lib/legacy_compiler/flywheel/compiler.disp](lib/legacy_compiler/flywheel/compiler.disp)) in a host-side hotspot-to-PR orchestrator; extend [grammar.disp](lib/legacy_compiler/flywheel/derive/grammar.disp) and [recursive.disp](lib/legacy_compiler/flywheel/recursive.disp) to search over Wave 2A's VDC combinators and cutoff thresholds ([assoc_plan.disp](lib/frontend/assoc_plan.disp)); add a self-play shift/collision task generator.
- **Wave 4 (Multi-Generation Distillation):** Distill recurring frontier-discovered diffs into zero-LLM deterministic rewrite rules and reusable VDC combinators.
- **Measurement follow-ups (folded from `archive/docs/OPTIMIZATION_PLAN.md`):**
  1. Time frontend processing vs. reuse separately on large edits (restoring all 258 Fan declarations still takes ~0.5 s with zero checks).
  2. Continue reducing cold conversion-proof discovery/replay cost on both true and altered goals while guarding real proof suites against regressions.
  3. Reuse the scan witnesses in [bench/assoc/README.md](bench/assoc/README.md) to evaluate stronger indexes on concentrated names across whole modules (including small inputs, keeping the readable scan as control).
  4. Freeze proposal orderings before adding independent operation families, requiring a net gain over native search and deterministic structural orderings after charging inference and checking.

### 5.3 Open Owner Decisions (Lock Before Starting V1)

1. **Exact win/floor margin rule:**
   - *Option A (simpler, single threshold):* **9/10 clearing a 3% win margin** + **9/10 within a 5% floor** (a steady 5% speedup rarely clears a strict 5% bar on 9 of 10 noisy pairs).
   - *Option B (stricter upper-median magnitude):* **9/10 strict wins AND `>= 6/10` clearing a 5% win margin** (upper-median `>= 5%`) + **`>= 6/10` within a 5% floor**.
2. **Owner-pinned judge binary rebuild:** Confirm that recompiling `scripts/rsi/decide.disp` into the pinned judge ELF is a manual owner step whenever judge policy changes (recommended: closes the self-judging loophole completely).
3. **Payback scope:** Confirm that economic payback (`generation_profitable`) gates only `disp evolve` compiler generations, not ordinary PRs in [gate.py](scripts/rsi/gate.py) (recommended).

---

## 6. Telemetry, Watchdog, and Failure-Mode Mitigations

### 6.1 Atomic State, Read-Only Webpage, and 60-Second Watchdog

All runtime state lives under an absolute `$RSI_STATE_DIR` outside git checkouts; permanent lockfiles under `$RSI_STATE_DIR/locks/*.lock` are **never unlinked**. Every JSON snapshot is written to a same-directory temp file and promoted via `os.replace()` under its lock.

- **Public vs. private split:** `perf-train.jsonl`, `swarm-runs.jsonl`, `queue.json`, `heartbeat.json`, `dashboard-summary.json`, and hub/sync/blackboard telemetry feed the strictly **GET/HEAD-only** tailnet dashboard (`Cache-Control: no-store`, `< 500 KB` summary payload, staleness checked against HTTP `Date`). Private held-out transcripts and the daily query ledger live in a separate gate-only directory never read by `hub_sync.py` or `watchdog.py`.
- **60-second deterministic watchdog ([watchdog.py](scripts/rsi/watchdog.py)):** Collects host/worker health, active `rsi-*.scope` units, per-pair gate stage heartbeats, hub/sync/blackboard status, and `perf.py report --json`. Enforces **per-stage / per-pair** deadlines (stopping `rsi-gate.service` cleanly rather than unlinking `flock`), reaps wedged owned worker scopes (`< 1%` CPU, `< 5%` GPU, zero log growth `> 20 min`), prunes `.disp-cache/mod-v1` LRU, and trips zero-LLM circuit breakers on incumbent `main` health failure, low disk (`< 15 GiB` control / `< 50 GiB` worker), repeated `earlyoom` kills, or `0` promotions across `15` completed frontier runs.
- **Periodic LLM monitor:** Runs only on watchdog anomalies or a low-frequency active cadence (`0` calls when idle), submitting typed requests via `monitor-actions.jsonl` (never editing Tier 1a/1b files, `queue.json`, or gate thresholds directly).

### 6.2 Key Failure Modes and Mitigations

| Failure Mode | Structural Mitigation |
|---|---|
| **Self-modifying verifier / judge tampering** | Tier 1a freeze (`core/`, `boot/`, `scripts/`, `lib/search/{judge,duel}.disp`, manifest); owner-pinned `decide.disp` ELF run from isolated cwd/cache; Tier 1b human-merge-only + incumbent cross-check with matching checked-declaration counts. |
| **Credential leak or sandbox escape** | Zero secrets on workers; `lib/**/*.disp`-only worker diffs; fail-closed `unshare -Urn` + scrubbed `$HOME` + fresh `DISP_MOD_CACHE_DIR` per arm; separate `DISP_ROOT` per arm. |
| **Noisy wins, held-out leakage, or slow drift** | Host-exclusive `flock` draining; pre-pair load/GPU check; never cache timings in CAS; 9/10 alternating pairs (`1.07%` FP, both order medians covered); private held-out dir + pre-debited 3/day query ledger; weekly fixed-reference drift duel. |
| **Unified memory OOM / cgroup escape** | Single combined `<= 64 GiB` `rsi.slice` (`MemorySwapMax=0`, `CPUQuota=1400%`) + `DISP_NO_CAP=1` inside jobs + `MemAvailable`/GPU check; never `pkill -f`. |
| **Hub dispatch races or stale ARM units** | Lease-before-push, per-remote free-slot caps, concurrent sync, `input_artifacts` gating, `attempt` epoch fencing; return `median_ns` from ARM `bench_aarch64_tree`; keep ARM outer evolution disabled until arch-aware. |
