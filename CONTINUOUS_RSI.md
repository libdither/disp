# Continuous Recursive Self-Improvement (`CONTINUOUS_RSI.md`)

> Architecture and phased rollout plan for running a continuous, kernel-verified agent swarm across a private x86-64 control host and two shared ARM64 + GPU worker nodes, with a read-only monitoring webpage, a 60-second deterministic watchdog, and a bounded periodic LLM monitor.
>
> *Revision 2 — updated after parallel independent reviews against [REVIEW_RUBRIC.md](REVIEW_RUBRIC.md).*

## 1. Context and Scope

Disp already has the foundations for verifiable optimization without weakening soundness ([GOALS.md](GOALS.md), [OPTIMIZATION_PLAN.md](OPTIMIZATION_PLAN.md)):

- **Pinned trusted judge:** [core/kernel.disp](core/kernel.disp) (locked by [core/kernel.lock.json](core/kernel.lock.json), exported and checked via [core/export.py](core/export.py)) rejects unsound rewrites automatically.
- **Fast local iteration and telemetry:** Persistent checked/raw disk caching, subsecond warm same-file proof edits (`0.14 s–0.39 s` on three real modules), and JSONL profiling via [scripts/perf.py](scripts/perf.py).
- **Existing self-evolution loop:** `disp evolve --state-dir=DIR` ([lib/flywheel/compiler.disp](lib/flywheel/compiler.disp), [lib/flywheel/generation.disp](lib/flywheel/generation.disp)) already profiles the compiler, builds a successor, runs 5 alternating held-out pairs (requiring `>= 4/5` wins and `>= 5%` median speedup), checks discovery payback, and promotes or rolls back.
- **Proof reuse on the real compiler:** Shared relation combinators ([select.disp](lib/virtual_double/select.disp)) and disk-cached bucketing ([assoc_buckets.disp](lib/frontend/assoc_buckets.disp)) cut marginal proof cost on four new frontend scans to `1.30 s–3.56 s` (including 5-line proofs for `matching_records` and `exported_guards`, vs `21.59 s` for the original standalone export scan) and sped up unmodified standard-library loads by `12.3%–21.9%` ([bench/assoc/README.md](bench/assoc/README.md)).

**What still blocks continuous self-acceleration:**
1. **Cold verification and overlay-guard cost:** Un-deduplicated cold certificate DAGs ([binding_filter.opt.disp](lib/frontend/binding_filter.opt.disp) `~101 s` cold), heavy cold conversions (`TreeConv 15` `57 s`, `NatConv 1,000` `22 s`, [glue_core.disp](lib/presheaf/glue_core.disp) `113 s`), and multi-stage fixpoint builds (`scripts/bootstrap.sh`, exact wall time recorded in Phase 0).
2. **Narrow reusable optimization library:** Reusable relation proofs cover association-list scans/filters, not yet general deduplication, fusion, memoization, or representation transport.
3. **Manual orchestration across hardware:** `disp evolve` optimizes fixed compiler views locally; we lack a safe, continuous multi-node pipeline that pairs frontier LLM reasoning with 24/7 worker search, strict x86-64 gating, live observability, and self-healing supervision.

**Scope boundary:** This plan extends [OPTIMIZATION_PLAN.md](OPTIMIZATION_PLAN.md) (plus non-TCB proof-search items in [lib/theories/auto.disp](lib/theories/auto.disp)). Lean 4 / Rocq 9 and kernel-store tracks in [CATEGORICAL_SOUNDNESS_PLAN.md](CATEGORICAL_SOUNDNESS_PLAN.md) remain separate human-gated PRs.

---

## 2. Split-Plane Architecture, ISA Realities, and Security

### 2.1 Private Control Host vs. Stateless Shared Workers

```mermaid
flowchart LR
    subgraph Control["Control Host (Private x86-64)"]
        Coord["Swarm Coordinator &<br/>Frontier LLM Agents (PR Queue)"]
        Gate["Sandboxed Serialized Gate<br/>(no network, no $HOME, fresh cache,<br/>rebase + cross-check + CPU-0 pairs)"]
        Watch["60s Deterministic Watchdog<br/>(collector, summary.json, circuit breakers)"]
        Web["GET-Only Static Webpage<br/>(Tailnet, Cache-Control: no-store)"]
        Mon["Periodic LLM Monitor<br/>(anomaly + low-freq active check)"]
    end

    subgraph Workers["2x Shared ARM64 GPU Nodes (Zero Secrets, rsi.slice <= 64 GiB)"]
        WA["Worker A (20 ARM64 cores, 121 GiB unified, GB10)"]
        WB["Worker B (20 ARM64 cores, 121 GiB unified, GB10)"]
    end

    Coord -->|"read-only source sync (no tokens)"| WA
    Coord -->|"read-only source sync (no tokens)"| WB
    WA -->|"lib/**/*.disp patches & metrics only"| Gate
    WB -->|"lib/**/*.disp patches & metrics only"| Gate
    Coord -->|"candidate branches"| Gate
    Gate -->|"PRs + telemetry"| Watch
    WA -.->|"non-blocking SSH poll"| Watch
    WB -.->|"non-blocking SSH poll"| Watch
    Watch --> Web
    Watch -->|"anomaly / cadence"| Mon
    Mon -->|"append requests -> monitor-actions.jsonl"| Coord
```

### 2.2 Honest `aarch64` vs `x86_64` Execution Boundaries

Both worker nodes run `aarch64` Linux (20 ARM64 cores, **121 GiB unified CPU+GPU memory**, NVIDIA GB10 GPU with CUDA/PyTorch and `libvulkan.so.1` + NVIDIA ICD, `rustc`/`cargo`, user-scope `systemd-run`, no sudo/Docker, `earlyoom` active).

- **Exact `disp-boot` capabilities and current limits on `aarch64`:**
  - [boot/disp-boot/src/main.rs](boot/disp-boot/src/main.rs) compiles natively on `aarch64` (native x86-64 execution in [boot/disp-boot/src/x86.rs](boot/disp-boot/src/x86.rs) is gated by `#[cfg(all(target_arch = "x86_64", unix))]`).
  - Packing the Disp CLI requires explicit flags because `pack` defaults to non-raw `--entry=main` with stdio-only IO (`main.rs:48-71, 265-289`), while [lib/frontend/cli.disp](lib/frontend/cli.disp) is `raw` and exports `cli_main`:
    ```bash
    disp-boot pack --raw --entry=cli_main --allow-all-io lib/frontend/cli.disp -o "$OUT"
    ```
  - **Three known `disp-boot` constraints today** (must be respected until resolved by a small human-reviewed Tier 1 PR):
    1. *Disk cache disabled:* [boot/disp-boot/src/io.rs](boot/disp-boot/src/io.rs) (`1696–1701`) returns errors for `FS/file_region`, `FS/read_file_sha`, and `Runtime/load_elf_dag_sha`, so [lib/frontend/mod_cache.disp](lib/frontend/mod_cache.disp) (`138–143`) silently disables disk caching; every fresh `disp-boot` process runs cold.
    2. *No GC & shared step cap:* `Runtime/gc_tick` is a no-op (`io.rs:1848`), and the `100B`-step budget (`main.rs:72`) is cumulative across the whole process. Long `--stdin` sessions on `disp-boot` grow memory monotonically.
    3. *Interpreter timing bias & CLI traps:* `disp-boot` lacks all `@x86` JIT views (so interpreter timings do **not** reliably rank proof policies or runtime code for x86-64 native `disp`), `disp-boot test` never invokes `core/kernel.disp` (test equations only), and invoking `bin/disp` without `DISP_NATIVE` tries to bootstrap an x86-64 binary.
- **Resulting workload split (grounded in Phase 0 measurement):**
  - *Phase 0 empirical finding:* Running packed `cli.disp` on `aarch64` `disp-boot` timed out at `> 90 s` and hit `8.8 GiB` RSS on `lib/verdict.disp` (vs `3.99 s` cold on native `x86_64`), and OOM-killed at `8 GiB` on `loader.test.disp` and `word_laws.test.disp` because `disp-boot` currently lacks `gc_tick` reclamation, disk caching, and `@x86` JIT views. By contrast, native `aarch64` Rust builds (`6.4 s`) and GB10 Vulkan SPIR-V 1.3 verification (`7/7` shaders bit-exact in `~15.7 ms` via [bench/wire/gpu.py](bench/wire/gpu.py) `--hosts`) ran cleanly on both workers.
  - **On `aarch64` workers today:** Native Rust/Python combinatorial & superoptimizer search (`archive/experiments/wire/`, e-graph/schedule search), PyTorch/CUDA proposal ranking & embedding retrieval (`bench/proposals/{rank,propose}.py`), and GB10 Vulkan SPIR-V 1.3 kernel verification & timing via [bench/wire/gpu.py](bench/wire/gpu.py) `--hosts` (emitting SPIR-V on the control host; note [scripts/test-gpu-vulkan.py](scripts/test-gpu-vulkan.py) hardcodes discrete AMD RADV and is **not** used on GB10).
  - **Exclusively on the `x86_64` control host today:** All Disp `cli.disp` compilation and kernel verification (`disp test --verify`), `scripts/bootstrap.sh --verify-fixpoint`, all policy/runtime timing rankings, and CPU-0 paired benchmarks.
  - **Prerequisite before routing Disp verification to `aarch64` workers:** A small, human-reviewed Tier 1 PR adding scoped `gc_tick` reclamation and `file_region`/`read_file_sha`/`load_elf_dag_sha` to `boot/disp-boot` (re-calibrated under Phase 0 before enabling worker verification).

### 2.3 Security, Credential Isolation, and Co-Resident Limits

1. **Zero secrets on shared worker nodes:** No LLM API/OAuth tokens, GitHub tokens, SSH keys, or signing material ever touch worker nodes. Workers never push to git or call paid APIs.
2. **Untrusted-patch sandbox on the control host:**
   - Workers may submit **only** `lib/**/*.disp` patches (never Rust/Python/shell edits or arbitrary executables).
   - The Acceptance Gate runs in a dedicated unprivileged user/namespace sandbox with **no outbound network**, **no access to `$HOME` credentials**, and a **fresh per-candidate `DISP_MOD_CACHE_DIR`** (preventing module-cache poisoning via unkeyed SHA-256 digests).
   - Worker logs are treated as hostile untrusted data: rendered strictly as escaped plain text (`textContent`) on the webpage and passed to the LLM monitor only via parsed structured fields plus bounded sanitized tails.
3. **One combined CPU+GPU memory ceiling (`rsi.slice`):**
   - Because CPU and GB10 GPU share a **single 121 GiB unified pool** (and global `nvidia-smi` memory usage is unsupported on GB10 while `cudaMalloc` is weakly accounted by cgroups), enforce **one combined <= 64 GiB CPU+GPU budget per worker** (leaving >= 50 GiB free for OS, page cache, and co-residents), checked via `/proc/meminfo` `MemAvailable` + per-process GPU memory. Defer local GB10 model hosting until after Phase 1.
   - To prevent cgroup escape — [scripts/capped.sh](scripts/capped.sh) (`24–26`) and [scripts/bootstrap.sh](scripts/bootstrap.sh) (`34–36`) skip wrapping inside `/run-*.scope$`, and [bench/wire/gpu.py](bench/wire/gpu.py) (`524–529`) spawns its own scope with `MemorySwapMax=256M` — configure one persistent user slice **`rsi.slice`** per worker (`MemoryMax=64G`, `MemorySwapMax=0`, `CPUQuota=1400%`), launch every job with `systemd-run --user --slice=rsi.slice --scope --unit=rsi-<job_id>.scope -p MemoryMax=<job_cap> -p MemorySwapMax=0 -- nice -n 10 timeout <sec> ...`, and export `DISP_NO_CAP=1` inside jobs so child scripts never escape `rsi.slice`.
   - Never run `pkill -f` or touch any non-owned UID/process; stop only recorded `rsi-<job_id>.scope` units.
4. **Public-repo & config hygiene:** `$RSI_CONFIG_FILE` and `$RSI_STATE_DIR` MUST live at **absolute paths outside the repository and `.disp-cache/`** (e.g. `~/.config/disp-rsi/config.json` and `~/.local/state/disp-rsi/`) so [scripts/dev-server.sh](scripts/dev-server.sh) never exposes them.

---

## 3. Trust Boundary, Acceptance Gate, and Non-Leaking Benchmarks

All promotion rules enforce [REVIEW_RUBRIC.md](REVIEW_RUBRIC.md) and `AGENTS.md` (defaulting to a **PR queue with human merge** unless the owner later grants explicit standing permission for scoped Tier 2/3 `.opt.disp` overlays).

### 3.1 Two-Tier Protection Against Self-Modifying Verifier Loopholes

| Tier | Protected Paths | Rule |
|---|---|---|
| **Tier 1a — Immutable TCB & Gate** | `core/{kernel,primitives,eff,store_buckets,store_flat,power_kernels,sym_machine}.disp`, `core/*.lock.json`, `core/{export.py,lift.py,tiers.json,flat.sh,verify*.sh}`, `core/lean/*`, `core/rocq/*`, `boot/`, `bin/disp`, `scripts/{perf,native-check,test-native-cli,repo-hygiene,web-compiler,sync-examples}.py`, `scripts/{bootstrap,capped,compiler-key}.sh`, `test/*`, `.github/workflows/*` | Zero autonomous edits. Any diff touching Tier 1a is immediately quarantined to `needs_human`. |
| **Tier 1b — Verifier Plumbing (Human-Merge Only)** | `lib/frontend/{loader,mod_cache,module,state,cli,rows}.disp`, `lib/guards.disp`, `lib/cert.disp`, `lib/tools/*` | Swarm may open PRs (e.g. Wave 1A/1B/1C), **never** auto-merge. Gate must cross-verify every affected module with **both** the incumbent `main` compiler and the candidate compiler, assert **identical checked-declaration counts**, run the full CI rejection suite (`scripts/native-check.py`, `scripts/test-native-cli.py`, `test/{trust,guards,checked}.cases`), and for new `@x86` views validate against `self-build --no-x86-opt`. |

### 3.2 Sandboxed Serialized Gate (Rebase-Under-Lock + Three Profiles)

Only one gate runs at a time via a dedicated `rsi-gate.service` (or `flock` on a permanent, never-unlinked `$RSI_STATE_DIR/locks/acceptance.lock`). **LLM rubric review runs outside the lock** so heavy compute isn't blocked on API latency.

1. **Rebase & Scope (under lock):** Rebase candidate onto latest `main` in an isolated scratch worktree; enforce Tier 1a/1b classification, `scripts/repo-hygiene.py`, and privacy regex sweep.
2. **Full CI Verification Parity (under lock, fresh `DISP_MOD_CACHE_DIR`):**
   - Cold (`DISP_MOD_CACHE=0`) and warm `disp test --verify` on affected suites + incumbent `main` cross-check with matching checked-declaration counts.
   - `core/export.py --compiler <cand> --check` AND `core/export.py --compiler <cand> --check --ext`.
   - Both strict lint passes (`--strict --docs core lib` and `--strict --rules=no-nested-pair-ctor,prefer-tuple,no-pair-chain,prefer-try core lib`), `scripts/sync-examples.py --check`, `scripts/test-compiler-key.sh`.
   - `scripts/native-check.py` (fixtures + affected/full shards), `scripts/test-native-cli.py`, and `test/{trust,guards,checked}.cases` whenever Tier 1b or runtime code changes.
3. **Fixpoint & Snapshot Verification (under lock):** When compiler/runtime sources change, run `scripts/bootstrap.sh --verify-fixpoint` (`Stage-2 == Stage-3`). `website/static/kernel.snap` is gitignored and auto-provisioned via `scripts/web-compiler.py --ensure` (published on `seed-latest` from `main`), eliminating cross-PR binary merge conflicts while verifying local generation (`scripts/web-compiler.py --ensure --no-download --compiler <cand>`) and bit-for-bit reproduction (`scripts/web-compiler.py --check --compiler <cand>`).
4. **Track-Typed Paired Benchmark Gate (under lock, pinned `taskset -c 0`, refuse run if `host_load1 > 2.0`):**
   Every candidate declares one profile and **one pre-registered primary metric** before running:
   - **`runtime` profile:** Screen on 5 alternating pairs (`>= 4/5` wins, `>= 5%` median gain, matching [lib/flywheel/generation.disp](lib/flywheel/generation.disp)); confirm finalists on **`>= 10` fresh alternating pairs** plus an A/A same-binary control run. Whole-compiler and small-input (`N <= 16`) regressions must stay `<= 5%`; adversarial worst-case microbenchmarks are logged and checked against explicit per-track bounds (so real `-21.9%` wins with known worst-case hash collisions, like [bench/assoc/README.md](bench/assoc/README.md), aren't falsely rejected).
   - **`proof_cost` profile:** Require `>= 10%` median cold or warm verification speedup across `>= 5` alternating pairs with equal checked-declaration counts and zero regression `> 5%` on the other mode.
   - **`library` profile (foundational combinators / bridge theorems):** Require `>= 2` real verified clients showing lower marginal proof cost, cold verification time within budget, and zero `> 5%` regression on core suites.
5. **Payback Accounting:** Record one-time discovery + verification CPU seconds alongside per-run savings ([meta_economics.disp](lib/flywheel/meta_economics.disp)).
6. **PR Open, Dual Rubric Review & CI (outside lock):** Push branch only if `main` has not moved (otherwise re-queue rebase), run two independent reviewers per [REVIEW_RUBRIC.md](REVIEW_RUBRIC.md) (max 3 rounds, `>= 9.0`, zero Hard Fails/Caps), require green GitHub Actions CI, and hand off for merge.

### 3.3 Non-Leaking Benchmark Manifest

Phase 0 publishes one explicit, zero-overlap benchmark manifest (`bench/rsi-manifest.json` or untracked held-out config outside agent-readable checkouts):

| Split | Visibility | Contents (Strictly Disjoint) |
|---|---|---|
| **`train`** | Proposer-visible (`perf-train.jsonl`) | Synthetic microbenchmarks, `bench/assoc/` training fixtures (excluding `lib/std.disp`), `bench/proposals/` train targets, and `evolve.py` `fold0`/`fold1` (decoupled from `proof_bench.py` edit targets). |
| **`heldout`** | Gate-only (`perf-heldout.jsonl`, outside worker checkouts; rate-limited to `<= 3` evaluations/track/day returning pass/fail + aggregate delta only) | Unmodified stdlib loads (`lib/std.disp`, `lib/domain.test.disp`, `lib/verdict.disp`), `warm_file_edit` ([scripts/proof_bench.py](scripts/proof_bench.py)), `bench/antt/` cold/edit suites, and frozen held-out kernels. |
| **`shift` / `adversarial`** | Gate-only regression guard | Concentrated suffix/hash collisions, tiny inputs (`N <= 16`), `DISP_MOD_CACHE=0` cold checks, split-module certs, and newly added shift modules. |

---

## 4. Phased Rollout and Staged RSI Work Queue

Start minimal (Phase 0 + Wave 1) and unlock later waves only after each exit gate passes.

### 4.1 Rollout Phases

| Phase | Concrete Deliverables | Go / No-Go Exit Gate |
|---|---|---|
| **Phase 0: Baseline, Telemetry & Sandboxed Gate** | 1. Patch [scripts/perf.py](scripts/perf.py) to record `arch`, `host_role`, `run_id`, `generation`, flush each workload incrementally, reject cross-arch/dirty/high-load comparisons in `comparable()`, and add a paired CPU-0 whole-compiler runner (`scripts/rsi-pair-bench.py`) covering `lib/std.disp`, `lib/domain.test.disp`, `lib/verdict.disp`, `TreeConv 15`, `Fan 1024`, and `binding_filter.opt` cold.<br>2. Publish the disjoint `train`/`heldout`/`shift` manifest.<br>3. Configure `rsi.slice` (`MemoryMax=64G`, `MemorySwapMax=0`, `CPUQuota=1400%`) on both workers; build `boot/disp-boot` (`--release`) and pack `cli_main`; benchmark packed `disp-boot` (`aarch64`) vs x86 native `disp` (wall time, peak RSS, completion rate); patch [bench/wire/gpu.py](bench/wire/gpu.py) `--hosts` (`--remote-dir`, `--skip-cpu`, slice-safe caps) and smoke-test GB10 Vulkan.<br>4. Stand up `$RSI_STATE_DIR` (absolute path outside repo), the 60 s deterministic watchdog/collector (emitting compact `dashboard-summary.json`), the GET-only tailnet webpage, and the sandboxed Gate script.<br>5. Run a clean baseline (`perf.py`, fixpoint timing, and `fs_rec_meta` row counts) so all later targets cite measured baselines. | Dashboard live over tailnet with zero blank charts; 60 s watchdog updates cleanly; sandboxed Gate passes a dry-run PR against current `main`; real `aarch64` vs `x86_64` ratio and GB10 Vulkan smoke check logged; zero secrets on workers. |
| **Phase 1: Supervised Wave 1 + Monitor Drill** | Execute Wave 1 tracks (`1A–1D`) via PR queue (human merge on Tier 1b) with 2–3-way competitive candidate racing on hotspots; verify the 60 s watchdog + anomaly-triggered LLM monitor on a synthetic stuck-job drill. | `>= 2` verified Wave 1 PRs merged with measured `>= 5%` paired gains; watchdog reaps the synthetic stuck `rsi-*.scope` cleanly without touching unrelated jobs. |
| **Phase 2: Continuous Multi-Wave + Quota Fallback** | Enable continuous scheduling over Wave 2–3 tracks built on top of `disp evolve --state-dir=DIR`, with weekly frontier quota pacing (15% reserved for reviews/monitor) and automatic fallback to zero-quota worker search (e-graph/wire/cutoff/policy sweeps and optional GB10 local ranking within the unified 64 GiB budget). | 24-hour unattended run with zero `earlyoom` kills, zero cgroup escapes, zero TCB drift, and accurate dashboard history. |
| **Phase 3: Multi-Generation Compounding & Distillation** | Run continuous `Gen N -> N+1` cycles tracking both **Target** and **Discovery** curves on frozen `heldout` workloads; distill recurring frontier-discovered diffs into deterministic P0 rules and VDC combinators. | Downward trend on both curves across `>= 3` promoted compiler generations after charging discovery and verification cost. |

### 4.2 Wave 1 (Active Immediate Focus)

| Track | Key Files & Tier | Target |
|---|---|---|
| **1A. Cert-DAG Dedup & Guard Lifting** | [loader.disp](lib/frontend/loader.disp), [guards.disp](lib/guards.disp), [binding_filter.opt.disp](lib/frontend/binding_filter.opt.disp) *(Tier 1b — human merge)* | Hash-cons in-memory certificate DAGs across cold imports and fast-path exact-claim guard lifting; cold `binding_filter.opt.disp` `~101 s -> < 15 s`. |
| **1B. Metadata Dedup & Frontend Scans** | [state.disp](lib/frontend/state.disp), [module.disp](lib/frontend/module.disp), [assoc_buckets.disp](lib/frontend/assoc_buckets.disp) *(Tier 1b — human merge)* | Deduplicate `fs_rec_meta` (`172,939` rows on `std_list` in [bench/assoc/README.md](bench/assoc/README.md); record additional stdlib baselines in Phase 0) and optimize hottest remaining linear scans (`open_metadata`, `exported_meta`, `replace_fields`, `adopt_guards`). |
| **1C. Cold Conversion & Large-File Edits** | [auto.disp](lib/theories/auto.disp), [glue_core.disp](lib/presheaf/glue_core.disp), [loader.disp](lib/frontend/loader.disp) *(Tier 1b/2)* | Cut cold `TreeConv 15` (`57 s`), `NatConv 1,000` (`22 s`), and `GlueCore.glue_lawful` (`113 s`); isolate frontend elaboration so `Fan 256` restore drops from `~0.5 s` to `< 0.1 s`. |
| **1D. Shift-Safe Proof Policy** | [evolve.py](archive/experiments/proof-policy/evolve.py), [proof_bench.py](scripts/proof_bench.py) *(Tier 3 -> Tier 1b default update)* | Update `evolve.py` to sweep tighter stage-1 fuel caps (`256–512`), enforce strict `shift` improvement (`<= 0%` regression, fixing `evolve.py:414`), decouple cohorts from `proof_bench.py`, and confirm final ranking on x86-64 native `disp`. |

### 4.3 Staged Backlog (Waves 2–4, Unlocked After Wave 1)

- **Wave 2 (Reusable Proof & Backend Toolbox):**
  - *2A. VDC Combinators (`library` gate):* Disk-cacheable `DedupCell`, `FoldCell`/`MapCell`, `MemoCell`, and `ReprCell` ([lib/virtual_double/](lib/virtual_double/optimization.disp), [repr_transport.disp](lib/search/repr_transport.disp)), each with `>= 2` real verified clients.
  - *2B. Verified Runtime, x86 & `disp-boot` Parity:* Universal `U64` bridge in [rt_fork.disp](lib/wire/rt_fork.disp) enabling [rt_fork_asm.disp](lib/wire/rt_fork_asm.disp) in [elf64.disp](lib/x86/elf64.disp); bounded `U64` counter witness in [x86_loop_proof.disp](lib/wire/x86_loop_proof.disp); `perf.py`-top `@x86` views (cross-checked with `--no-x86-opt`); and human-reviewed Tier 1 `disp-boot` cache/GC IO ops for fast `aarch64` verification.
  - *2C. Higher-Order Lowering & 2D. GB10 Vulkan Optimization:* Extend [higher_order.disp](lib/wire/higher_order.disp) beyond flat loops and wire verified [lib/gpu/opt.disp](lib/gpu/opt.disp) / [lib/gpu/proofs.disp](lib/gpu/proofs.disp) rewrites to real GB10 Vulkan timing via `bench/wire/gpu.py --hosts`.
- **Wave 3 (Closed Self-Acceleration Loop):** Wrap `disp evolve --state-dir=DIR` ([lib/flywheel/compiler.disp](lib/flywheel/compiler.disp)) in a host-side hotspot-to-PR orchestrator (kept distinct from in-language [lib/flywheel/meta_outer.disp](lib/flywheel/meta_outer.disp)); extend [grammar.disp](lib/flywheel/derive/grammar.disp) and [recursive.disp](lib/flywheel/recursive.disp) to search over Wave 2's VDC adapters and cutoff thresholds ([assoc_plan.disp](lib/frontend/assoc_plan.disp)); add a self-play shift/collision task generator.
- **Wave 4 (Multi-Generation Compounding):** Continuous `Gen N -> N+1` cycles distilling frontier-discovered diffs into zero-LLM deterministic P0 rules and VDC combinators.

---

## 5. Telemetry Contract and Read-Only Monitoring Webpage

### 5.1 Atomic Storage, Single Writers, and Bounded Growth

All runtime state lives under an **absolute** `$RSI_STATE_DIR` (outside git checkouts). Lockfiles live permanently under `$RSI_STATE_DIR/locks/*.lock` and are **never unlinked or replaced**. Every JSON snapshot is written to a temp file in the same directory and promoted with `os.replace()` under its dedicated lockfile.

| File | Single Writer | Purpose & Retention |
|---|---|---|
| `perf-train.jsonl` / `perf-heldout.jsonl` | Gate / [scripts/perf.py](scripts/perf.py) | Exact `perf.py` fields (`ts`, `commit`, `compiler_sha256`, `label`, `workload`, `ok`, `wall_s`, `other_s`, `verify` [`search_s`, `check_s`, `top_decls`, `by_module`], `peak_rss_mb`, `runtime` [`gc_sweeps`, `gc_copies`, `jit_traps`, `jit_views`, `top_views`, `trapping_views`], `proof_warm`, `proof_edit`, `host_load1`) + Phase 0 `arch`, `host_role`, `run_id`, `generation`. Daily/monthly rotation. |
| `swarm-runs.jsonl` | Coordinator (Gate appends only via `gate-events.jsonl` or `runs.lock`) | Event-sourced run transitions (`run_id`, `generation`, `wave`, `track`, `profile`, `worker`, `quota_bucket`, `branch`, `base_commit`, `ts`, `stage`, `status`, `cold_verify_s`, `warm_verify_s`, `paired_delta_pct`, `reject_reason`, `log_relpath`). Reduced strictly by **latest event per `run_id`**; readers ignore truncated trailing lines. |
| `queue.json` | Coordinator **only** | Current `queued`, `running`, `awaiting_gate`, `promoted`, `rejected`, `needs_human` items + `scheduler_config`. Monitor never writes `queue.json` directly — it appends typed requests to `monitor-actions.jsonl`. |
| `heartbeat.json` & `dashboard-summary.json` | 60 s Deterministic Watchdog | Compact pre-aggregated payload for the browser (last 200 runs, downsampled time-series curves, latest `perf.py report --json` Pareto tables, per-producer timestamps for `watchdog`, `coordinator`, `gate`, `monitor`, and each worker, plus circuit-breaker state). Keeps browser memory and fetch size constant (`< 500 KB`) regardless of run history. |
| `monitor-log.jsonl` | Periodic LLM Monitor | Chronological high-level diagnoses, strategy shifts, and requested queue/config adjustments. |

Also prune `.disp-cache/mod-v1` (which grows per compiler hash) via a weekly LRU cap (e.g. keep last 5 compiler hashes / `<= 2 GiB`) inside the watchdog.

### 5.2 Webpage Serving and Views

Serve the static dashboard (`index.html` + vanilla JS/SVG/Canvas, zero build step, `Cache-Control: no-store`) via a **strictly GET/HEAD-only** tailnet server (never public, and never with `do_PUT` / `.inbox` enabled). Compare staleness against the HTTP `Date` header (avoiding client clock skew) and alert **per producer** (stale watchdog, stale coordinator, unreachable worker, or tripped circuit breaker).

Panels rendered from `dashboard-summary.json`:
1. **Cluster & Producer Health:** Control host + both workers (CPU%, combined RAM+GPU vs 64 GiB `rsi.slice` cap, `MemAvailable`, GPU util, disk free, active `rsi-*.scope` jobs, Gate stage & elapsed time, per-producer age, circuit-breaker status).
2. **Last Swarm Run & Run Feed:** Latest completed and in-flight runs (track, gate profile, cold/warm verify delta, CPU-0 paired delta, promotion/PR link or rejection code, sanitized log tail) + failure-taxonomy breakdown.
3. **All Benchmarks Over Time:**
   - *Target Curve:* `loader_test`, `lib/std.disp`, `lib/domain.test.disp`, `lib/verdict.disp`, `warm_file_edit`, `self_build`, x86 & GB10 Vulkan kernels across generations (with promotion markers).
   - *Discovery / Verification Curve:* `word_laws_cold`, `synth_cert_cold`, `bit_cert_warm`, `warm_single_proof`, `TreeConv 15`, `Fan 1024`, `binding_filter.opt` cold — directly measuring whether Gen `N+1` accelerates verifying Gen `N+2`.
4. **Pareto Bottlenecks (`perf.py report --json`):** `verify.search_s` vs `verify.check_s`, slowest declarations (`top_decls`), top `@x86` views (`top_views`/`trapping_views`), and computed cliff flags.
5. **Watchdog & Periodic Monitor Timeline:** Worker utilization, Gate queue wait time, quarantined tracks, and monitor interventions.

---

## 6. Two-Layer Supervision: 60s Deterministic Watchdog + Periodic LLM Monitor

Separating mechanical safety (deterministic, zero-quota, every 60 s) from strategic diagnosis (LLM, anomaly-triggered or low-frequency active cadence) prevents both slow reactions and idle frontier-token burn.

### 6.1 Layer 1: 60-Second Deterministic Watchdog (`systemd` User Timer)

Runs with a self-lock (`watchdog.lock`, non-blocking skip on overlap) and bounded SSH timeouts (`BatchMode=yes -o ConnectTimeout=5`, `timeout 15s` per worker):

- **Collect & Materialize:** Gather host/worker stats, `rsi-*.scope` status, Gate stage heartbeat, and `perf.py report --json`; atomically publish `heartbeat.json` and `dashboard-summary.json`.
- **Unstick Safely (Never Unlink `flock`):**
  - Check **per-stage** Gate deadlines (e.g. 20 min verify, 45 min fixpoint, 20 min paired bench — NOT one flat timeout). If a stage misses its deadline or progress heartbeat, stop the named unit (`systemctl --user stop rsi-gate.service`) so the kernel releases `flock` cleanly without inode races.
  - Detect wedged worker jobs only when `< 1%` CPU **AND** `< 5%` GPU utilization **AND** zero log growth for `> 20 min` (with `PYTHONUNBUFFERED=1` enforced on all Python jobs); stop only the exact owned `rsi-<job_id>.scope`.
- **Hard Circuit Breakers (Instant, Zero-LLM):** Pause new dispatch (keeping webpage live and emitting an alert) if:
  1. **Incumbent `main` fails** a periodic/pre-gate control health check (never triggered by ordinary rejected candidates).
  2. **Infrastructure fault:** free disk `< 15 GiB` (control) or `< 50 GiB` (worker), repeated `earlyoom` kills, or host load watchdog alert.
  3. **Zero yield:** `0` promotions across `15` consecutive completed frontier runs (counted by deduplicated `run_id`).
- **Retry / Quarantine Guard:** Track retries in Coordinator state keyed by `(track, target_symbol_or_file, error_signature, base_commit)` with `max_retries = 2` -> automatic `needs_human` quarantine + cooldown (cannot be bypassed by renaming a task).

### 6.2 Layer 2: Periodic LLM Monitor Agent (Fresh-Session Scheduled Task)

Invoked **only when the watchdog raises an anomaly** (quarantine spike, Gate backlog `> 3`, idle workers while queue non-empty, yield drop, circuit breaker tripped) **or on a low-frequency active cadence** (e.g., every 3–4 hours while runs are active; **0 invocations** when idle or paused).

- **Reads:** `dashboard-summary.json`, `monitor-log.jsonl`, and sanitized tails of failed runs.
- **Allowed Actions (submitted via `monitor-actions.jsonl` for the Coordinator to apply atomically):**
  1. Rebalance worker concurrency (`1..6` per worker inside `rsi.slice`) or shift idle workers from new candidate generation to deeper pre-screening / proof-shrinking when the x86 Gate is backlogged.
  2. Switch dispatch to zero-quota local tracks when frontier quota nears its daily envelope (measured from locally logged coordinator token/run accounting until a provider usage API is wired).
  3. Diagnose recurring track failures, refine prompts/constraints, or escalate concise root causes to the human.
- **Prohibited Actions:** Never touch Tier 1a/1b files, weaken gates/assertions, bypass `REVIEW_RUBRIC.md`, force-push `main`, kill non-owned processes, or place credentials on workers.

---

## 7. Key Failure Modes and Mitigations

| Failure Mode | Structural Mitigation |
|---|---|
| **Self-modifying verifier / Gate tampering** | Tier 1a hard freeze; Tier 1b human-merge-only + incumbent `main` cross-check with matching checked-declaration counts + full CI negative suites + `--no-x86-opt` check for `@x86` views. |
| **Credential leak or cache poisoning from shared workers** | Zero secrets on workers; workers return `lib/**/*.disp` diffs only; sandboxed Gate (no network, no `$HOME`, fresh per-candidate `DISP_MOD_CACHE_DIR`); escaped webpage + sanitized monitor inputs. |
| **Unified memory OOM / cgroup escape on workers** | Single combined `<= 64 GiB` `rsi.slice` (`MemorySwapMax=0`, `CPUQuota=1400%`) with `DISP_NO_CAP=1` inside jobs + `MemAvailable`/per-process GPU check; defer local GB10 LLM hosting until after Phase 1. |
| **`aarch64` `disp-boot` limits & false timings** | Pack with `--raw --entry=cli_main --allow-all-io`; treat `disp-boot` as cold short-lived triage until `disp-boot` cache/GC PR lands; run all timing/policy rankings on x86-64 native `disp`. |
| **Noisy wins, benchmark leakage, or `kernel.snap` conflicts** | Pre-registered primary metric, 10-pair CPU-0 confirmation (`>= 5%` median, `host_load1 <= 2.0`), A/A control, disjoint manifest outside worker checkouts, and gitignored `kernel.snap` provisioned via `scripts/web-compiler.py --ensure` / `seed-latest`. |
| **Monitor deadlocks, lock races, or idle quota burn** | Never unlink `flock` files (stop named systemd units); single-writer `queue.json` via `monitor-actions.jsonl`; 60 s deterministic watchdog handles all mechanical safety; LLM monitor runs on anomalies or 3–4 h active cadence only. |
