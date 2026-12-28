# Disp Cross-Language Benchmark Suite (`bench/suite/`)

Cross-language compiler and runtime benchmark harness for Disp and comparison languages (C, Rust, Zig, D, Go, OCaml, Lean 4, Node.js, and future plugins). Every manifest and shard follows the v1 schema in [SCHEMA.md](SCHEMA.md).

## Architecture Overview

### 5-Axis Cell Model

Each benchmark measurement is keyed by `task:lang:backend:profile:track`:

| Axis | Meaning | Examples |
| --- | --- | --- |
| `task` | Problem spec + deterministic oracle (`tasks/<task>/`) | `helloworld`, all 10 CLBG tasks (`fannkuchredux`, `binarytrees`, `mandelbrot`, `nbody`, `spectralnorm`, `fasta`, `revcomp`, `knucleotide`, `regexredux`, `pidigits`), 3 real-world D3 tasks (`lru`, `merkletrees`, `json_serde`), and 3 compile-stress tasks (`scale_funcs`, `scale_generics`, `scale_types`) |
| `lang` | Language plugin & safety tier (`T0` manual/UB to `T4` formally verified) | `disp`, `c`, `rust`, `zig`, `d`, `go`, `ocaml`, `lean4`, `node` |
| `backend` | Concrete compiler or runtime from `langs/<lang>/lang.toml` | `disp`, `gcc`, `clang`, `tcc`, `rustc`, `zig`, `ldc2`, `dmd`, `go`, `ocamlopt`, `ocamlc`, `lean`, `node` |
| `profile` | Build/execution mode | `check`, `dev`, `opt`, `max`, `verified`, `unsafe` |
| `track` | Fairness and constraint tier | `strict-algo`, `idiomatic-safe`, `verified`, `tuned` |

### 4 Compilation Scenarios

1. **Cold build (`cold-build` / `cold-disk`)** — fresh isolated application `{build_dir}` per trial with local caches disabled (global toolchain caches such as `GOCACHE` and `ZIG_GLOBAL_CACHE_DIR` are primed outside measurement so cold builds time application compilation rather than one-time stdlib builds); measures full from-scratch compile wall time, CPU time, peak RSS, hardware counters, and output binary size.
2. **Incremental edits (`incr-unchanged`, `incr-leaf`, `incr-shared`, `bad-edit`)** — reuses `{build_dir}` across controlled single-file edits (no-op, leaf function edit, shared helper edit, and intentional compile error) to measure incremental rebuild and error-reporting latency.
3. **Check-only (`check`)** — syntax/type checking without codegen (e.g. `gcc -fsyntax-only`, `rustc --emit=metadata`, `zig ast-check`).
4. **Parametric compile-stress (`scale_funcs`, `scale_generics`, `scale_types`)** — each language's `[stress_emitters]` generators emit `N` functions, generic/functor/typeclass instantiations, or chained nominal types (plus kernel-checked proof leaves on T4 `disp` and `lean4`) across `M` modules into an exact 64-bit wrapping checksum (defeating dead-code elimination) to measure `µs/unit`, `LOC/s`, bytes/unit, and scaling exponent `O(N^alpha)`.

### 4 Constraint Tracks

- **`strict-algo`** — identical core algorithm, single-threaded, no `unsafe`, no SIMD intrinsics, no external C-FFI libraries (no GMP/PCRE2), no FMA contraction (`-ffp-contract=off`), no extra badges.
- **`idiomatic-safe`** — idiomatic safe code in the target language, single-threaded, no external C-FFI.
- **`verified`** — checked by the language's formal verifier (`T4`) with no unsafe escapes.
- **`tuned`** — opt-in optimizations (parallelism, SIMD, unsafe, custom allocators), explicitly tagged with `badges` in `impl.toml`.

### Zero-Trust 4-Tier Verification (`verify.py`)

Before benchmarking, `bench/suite/harness/verify.py` gates every implementation through Tiers 0–4 (supports `--jobs N` for parallel verification):

- **Tier 0 (Static policy & binary/syscall audit)** — strips comments and checks track ban regexes (`strict_algo_ban` / `idiomatic_safe_ban`), checks `badges` policy, audits ELF `NEEDED` shared libraries (`readelf -d`), and verifies zero unexpected subprocesses or network syscalls (`strace`).
- **Tier 1 (Canonical & public parity)** — verifies exact stdout bytes (or configured `float_lines` tolerance) against `tasks/<task>/oracle.py --split public` and `task.toml` smoke hashes.
- **Tier 2 (Holdout edge cases)** — tests unseen boundary inputs from `oracle.py --split holdout`.
- **Tier 3 (Seeded differential fuzzing)** — runs unseen seeded fuzz vectors and asserts cross-language agreement across all verified implementations.
- **Tier 4 (Cross-profile equivalence & anti-shortcut scaling)** — builds every runnable profile (`dev`, `opt`, `max`, `verified`) and asserts identical output across optimization levels and `[scaling]` inputs (`min_output_distinct`).

### Hardware Counters & Measurement Ambiguity Budget

`measure.c` and `runner.py` capture both raw timings and the underlying sources of measurement uncertainty so noisy results are diagnosed instead of hidden:

- **Randomized Complete Block Design (RCBD)** — outer blocks vary Mytkowicz environment padding (`BENCH_PAD`) and rebuild in fresh directories; inner rounds Fisher-Yates permute cell order with an embedded A/A control twin (`is_aa_twin`).
- **Hardware PMU counters (`--pmu`, `--pmu-extended`)** — `instructions`, `cycles`, `branch_instructions`, `branch_misses`, `cache_references`, `cache_misses` (plus optional `ref_cycles`, `l1d_load_misses`, `dtlb_load_misses`, `itlb_load_misses`), software `page_faults`/`context_switches`/`cpu_migrations`, and `pmu_min_coverage` (`time_running / time_enabled`) to quantify PMU multiplexing error. Preflight verifies live HW counter readings and records `pmu_hw_ok` / `pmu_reason` (e.g. `perf_event_paranoid=4`).
- **OS & host interference telemetry** — `wait4` `rusage` (`min_flt`, `maj_flt`, `nvcsw`, `nivcsw`), pre/post pinned-core frequency (`cpufreq/scaling_cur_freq`), CPU temperature and thermal throttle counters, and `/proc/stat` hypervisor steal percentage.
- **Per-cell Ambiguity Budget (`stats.py` & `report.html`)** — separates deterministic work (`ins_cv`) from microarch/cache jitter (`cycles_cv`), DVFS clock jitter (`effective_ghz_cv`, `freq_spread_pct`), OS preemptions (`preemption_rate`), hidden background threads (`cpu_wall_ratio > 1.08` on single-threaded tracks), memory-layout sensitivity (`env_pad_eta2`), thermal drift (`drift_spearman`), and spawn granularity (`median_ms < 2.0`).

---

## Quickstart

### Nix Flake (Primary)

[flake.nix](flake.nix) provides reproducible toolchains for both `x86_64-linux` and `aarch64-linux` (DMD is included on `x86_64-linux` only; LDC is included on both):

```bash
# Enter the full toolchain shell (harness + C + Rust + Zig + D + Go + OCaml + Lean 4 + Node)
nix develop ./bench/suite

# Or pick a single modular shell: harness | c | rust | zig | d | go | ocaml | lean4 | node
nix develop ./bench/suite#c
nix develop ./bench/suite#rust

# Verify in parallel and run a compressed smoke benchmark
python bench/suite/harness/verify.py --jobs 4
python bench/suite/harness/runner.py --workload smoke --blocks 3 --rounds 5 --compress-raw
```

When evaluating locally on a NixOS host without hitting the network, override `nixpkgs` with the system registry entry:

```bash
nix flake check --no-write-lock-file --override-input nixpkgs flake:nixpkgs ./bench/suite
```

### OCI Container (Optional, Podman or Docker)

[Dockerfile](Dockerfile) builds a multi-arch (`amd64` + `arm64`) Ubuntu 24.04 image with Python, GCC, Clang, TCC, LDC, Go, OCaml, Node.js, Rust (`rustup` minimal stable), Zig (arch-aware tarball), and harness tools (`binutils`, `strace`, `util-linux`) running as a non-root `bench` user at `/workspace`:

```bash
# Build with podman (or replace `podman` with `docker`)
podman build -t disp-bench bench/suite

# Run interactively with the repo mounted
podman run --rm -it -v "$PWD:/workspace" disp-bench \
  python bench/suite/harness/verify.py --jobs 4
```

---

## Running Across Machines & Shard Storage

Shards are stored locally under `bench/suite/runs/<machine_slug>/<campaign_id>/` (`manifest.json`, `raw.jsonl` or `raw.jsonl.gz`, `summary.json`). `bench/suite/runs/` is gitignored in `main` so accumulating multi-machine shards never bloats repository history or hits tracked-file size caps; pass `--compress-raw` to store gzipped `raw.jsonl.gz` (~10× smaller).

### Local Bare-Metal Linux

Run inside the Nix shell (with `bin/disp` or `DISP_NATIVE` built for Disp runs):

```bash
nix develop ./bench/suite -c python bench/suite/harness/verify.py --jobs 4
nix develop ./bench/suite -c python bench/suite/harness/runner.py \
  --workload bench --blocks 5 --rounds 5 --compress-raw
```

### Remote Linux / ARM64 Nodes

Use `remote.py run` to execute on a remote SSH host and pull the validated shard back into `bench/suite/runs/`:

```bash
python bench/suite/harness/remote.py run <remote-host> --workload bench --compress-raw
```

### GitHub Actions CI & Orphan `bench-data` Branch Accumulation

[.github/workflows/bench-suite.yml](../../.github/workflows/bench-suite.yml) runs weekly (Sunday 08:00 UTC) and on manual `workflow_dispatch` across `ubuntu-latest` (`x86_64`) and `ubuntu-24.04-arm` (`aarch64`).

- Inputs: `workload` (`smoke`/`bench`/`heavy`), `langs` (default `c,rust,zig,d,go,ocaml,node,disp`), `blocks` (default `2`), `rounds` (default `5`, with `--compile-rounds 1`), `profiles` (default `check,dev,opt,verified`; `verify.py` always checks all profiles including `max` LTO), `tracks` (default `strict-algo,verified`), `scale_sizes` (default `32,64`), `run_disp` (default `true`, x86_64 only), `publish_data` (default `true`).
- Each arch job runs `verify.py --jobs 4` and `runner.py --machine-slug github-ci-<arch> --allow-noisy --compress-raw`, uploading `bench-shard-<arch>`.
- The `aggregate` job checks out (or initializes) the orphan `bench-data` branch (keeping `main` history lean without Git LFS), imports the new compressed shards via `remote.py import --compress --max-file-bytes 2097152`, regenerates `merged/merged.json` + `merged/report.html` across all accumulated historical shards, uploads the report artifact, and commits the update to `bench-data`.
- External contributors can submit shards from their own hardware via a PR targeting `bench-data` adding only `runs/<machine_slug>/<campaign_id>/{manifest.json,raw.jsonl.gz,summary.json}`; the branch's `.github/workflows/validate-shard.yml` validates append-only paths, the 2 MiB file limit, gzip compression, SCHEMA v1 compliance, and clean aggregation using `main`'s trusted harness.

Import downloaded CI artifact directories, archives, or fetched `bench-data` shards into your local `bench/suite/runs/` tree with `remote.py import`:

```bash
python bench/suite/harness/remote.py import --compress path/to/bench-shard-x86_64.zip path/to/bench-shard-aarch64.zip
```

---

## Aggregating Shards, Viewing `report.html` & `/status` Export

Combine all local and imported shards under `bench/suite/runs/` into `merged.json` and an interactive standalone `report.html`:

```bash
python bench/suite/harness/aggregate.py
```

To export a `/status`-compatible paired Disp-vs-C `NativeRun` v2 JSON (validated by `website/src/lib/status/native-measurements.ts`), a multi-language bridge JSON, or the compact privacy-safe `/status` Cross-Compiler Suite payload (`bench-suite-status-v1`):

```bash
python bench/suite/harness/aggregate.py \
  --export-status-json bench/suite/runs/merged/status-bridge.json \
  --export-status-native bench/suite/runs/merged/native-v2.json \
  --export-status-suite website/src/lib/status/bench-suite.json
```

To inspect `report.html` in a browser locally, start the repo's file server ([scripts/dev-server.sh](../../scripts/dev-server.sh)) and open `bench/suite/runs/merged/report.html`.

---

## Onboarding a New Language (LLM Swarm Workflow)

The suite is plugin-driven so new languages can be added in parallel without touching harness code:

1. **Add the toolchain** to [flake.nix](flake.nix) as a new `devShells.<system>.<lang>` (and include it in `default`), plus [Dockerfile](Dockerfile) / [.github/workflows/bench-suite.yml](../../.github/workflows/bench-suite.yml) if it should run in containers or CI.
2. **Generate a self-contained zero-holdout prompt bundle** per worker:
   ```bash
   python bench/suite/harness/swarm.py prompt-bundle --lang <lang> --task <task> --track strict-algo
   ```
   This packages `spec.md`, `lang.toml`, track rules, and ONLY `--split public` vectors into a single worker brief (holdout and fuzz vectors stay sealed).
3. **Implement the plugin files** (workers can write tasks in parallel with disjoint paths):
   - `bench/suite/langs/<lang>/lang.toml` — language metadata (`safety_tier`, `nix_shell`), track policy bans, `[stress_emitters]` (`scale_funcs`, `scale_generics`, `scale_types`), and compiler backend profiles (`check`, `dev`, `opt`, `max`).
   - `bench/suite/langs/<lang>/stress_*emitter.py` — parametric compile-stress generators (`stress_emitter.py`, `stress_generics_emitter.py`, `stress_types_emitter.py`) supporting `--funcs`, `--modules`, `--out-dir`, and `--edit none|leaf|shared|bad`.
   - `bench/suite/impls/<lang>/<task>/<track>/impl.toml` + source files for each runtime task.
4. **Run the swarm gate** to verify all 4 tiers and `scale_funcs` edit modes before landing:
   ```bash
   nix develop ./bench/suite#<lang> -c python bench/suite/harness/swarm.py gate --lang <lang>
   ```
