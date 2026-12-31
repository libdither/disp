# Bench Suite Schema Contract (v1)

Every component of `bench/suite/` reads and writes against these exact schemas so
language plugins, task specs, parallel LLM workers, remote machines (bare-metal Linux,
ARM64 workstations, GitHub CI), and the aggregator stay strictly decoupled.

## 1. Cell Identity

A benchmark cell is uniquely keyed by:
`cell_id = f"{task}:{lang}:{backend}:{profile}:{track}"` (canonical single-variant), or
`cell_id = f"{task}:{lang}:{backend}:{profile}:{track}:{variant}"` (multi-variant `tuned` submission under `impls/<lang>/<task>/<track>/<variant>/`).

- `task`: directory under `tasks/<task>/`
- `lang`: directory under `langs/<lang>/`
- `backend`: compiler/runtime backend declared in `langs/<lang>/lang.toml`
- `profile`: one of `check`, `dev`, `opt`, `max`, `verified`, `unsafe`
- `track`: one of `strict-algo`, `idiomatic-safe`, `verified`, `tuned`
- `variant` (optional): slug matching `^[a-z0-9][a-z0-9._-]*$` identifying one submission among multiple `tuned` variants (e.g. `clbg-gcc-6`, `plb-1`)

## 2. Language Manifest (`langs/<lang>/lang.toml`)

```toml
id = "c"
label = "C"
family = "systems"            # disp | verified | systems | functional | compiled-gc | jit | scripting
runtime_kind = "aot"          # aot | jit | interp
source_extensions = [".c", ".h"]
nix_shell = "c"               # auto-discovered from langs/<lang>/shell.nix by flake.nix
stress_emitter = "stress_emitter.py"

[assurance]
memory_model = "manual-ub"          # manual-ub | manual-checked | gc | ownership-affine | verified-kernel
type_soundness = "weak-static"      # dynamic | weak-static | sound-static | dependent-verified
null_safety = "nullable-ub"         # nullable-ub | nullable-runtime | option-typed
int_overflow = "signed-ub"          # signed-ub | wrapping | checked-trap | arbitrary-precision
race_freedom = "unchecked"          # unchecked | gc-safe-races | static-send-sync | pure-or-verified

[stress_emitters]             # per-task compile-stress emitters (falls back to stress_emitter for scale_funcs)
scale_funcs = "stress_emitter.py"
scale_generics = "stress_generics_emitter.py"
scale_types = "stress_types_emitter.py"

[policy]
# Regex patterns banned per track (checked line-by-line against non-comment code)
strict_algo_ban = ["__asm__", "asm\\s*\\(", "immintrin", "omp\\.h", "pthread"]
idiomatic_safe_ban = ["__asm__", "asm\\s*\\(", "immintrin", "gmp\\.h", "pcre2"]
allowed_shared_libs_strict = ["libc\\.so", "libm\\.so", "ld-linux", "linux-vdso"]

[backends.gcc]
label = "GCC"
binary = "gcc"
arches = ["x86_64", "aarch64"]
version_cmd = ["gcc", "--version"]
cache_env = { CCACHE_DISABLE = "1" }

[backends.gcc.assurance]
compiler_verified = "mature-audited"  # mechanized | small-kernel | mature-audited | experimental-or-jit
tcb_loc = 2500000
speculative_jit = false
known_miscompile_class = "low"        # verified | minimal | low | moderate | elevated

[backends.gcc.profiles.check]
kind = "check"
build_cmd = ["gcc", "-fsyntax-only", "-std=gnu17", "{src}"]

[backends.gcc.profiles.dev]
kind = "compile"
build_cmd = ["gcc", "-O0", "-std=gnu17", "{src}", "-o", "{out}", "-lm"]
run_cmd = ["{out}"]

[backends.gcc.profiles.opt]
kind = "compile"
sanitizer_build_cmd = ["gcc", "-O1", "-g", "-fstrict-overflow", "-fsanitize=address,undefined", "-fno-omit-frame-pointer", "-fno-sanitize-recover=all", "-std=gnu17", "{src}", "-o", "{out}", "-lm", "{extra_flags}"]
build_cmd = ["gcc", "-O2", "-ffp-contract=off", "-std=gnu17", "{src}", "-o", "{out}", "-lm"]
run_cmd = ["{out}"]

[backends.gcc.profiles.max]
kind = "compile"
aggressive_opt = true
build_cmd = ["gcc", "-O3", "-march=native", "-flto", "-ffp-contract=off", "-std=gnu17", "{src}", "-o", "{out}", "-lm"]
run_cmd = ["{out}"]
```

### Pluggable Per-Language Nix Shells (`langs/<lang>/shell.nix`)
Each language directory provides a self-contained `shell.nix` returning `{ pkgs, isX86 }: [...]`.
`bench/suite/flake.nix` auto-discovers every `langs/<lang>/shell.nix` and merges `harnessPkgs` into each per-language devShell so parallel onboarding and compiler workers never edit `flake.nix`.

### Worker Acceptance Gate & Serialized Measurement Queue
- `python bench/suite/harness/gate.py --lang <L>`: validates manifests/assurance metadata, `shell.nix`, zero-trust Tiers 0–5 (including Tier 5 dynamic ASan+UBSan and single-file leaf-edit isolation), `BENCH_ITERS` JIT protocol, and optional git ownership prefixes.
- `python bench/suite/harness/measure_queue.py --max-load 1.0 --wait-quiet-s 600 -- python bench/suite/harness/runner.py ...`: serializes timed campaigns via `flock` and waits for a quiet host with sufficient free RAM.

### Template Placeholders for `build_cmd` / `run_cmd` / `multi_build_cmd`
- `{src}`: primary source file path (entry file)
- `{src_dir}`: directory containing source files (copied into fresh work dir during builds)
- `{srcs}`: expanded as multiple argv items (all source files in sorted order) when written as a standalone token `"{srcs}"`
- `{out}`: output binary/artifact path inside the build temp directory
- `{build_dir}`: isolated build/cache directory (fresh per cold trial; persistent across incremental edits)
- `{global_cache_dir}`: shared cross-trial compiler cache directory (e.g. Zig global cache)
- `{repo_root}`: repository root path
- `{disp_bin}`: resolved Disp native compiler path (for `disp` backend)
- `{extra_flags}`: optional impl-specific flags (expanded only if allowed by track)

### Incremental, Interpreter & Verification Support
Backends and profiles may optionally specify:
- `multi_build_cmd`: command used when a task or `scale_funcs` has multiple source files (defaults to `build_cmd` with `{srcs}`).
- `incr_build_cmd`: command used for incremental builds keeping `{build_dir}` intact (defaults to `multi_build_cmd` / `build_cmd`).
- `incr_cache_env`: environment overrides applied only to incremental builds (e.g. enabling module/artifact caches).
- `kind = "interp"`: profile kind for interpreted runtimes (e.g. Node) alongside `"check"` and `"compile"`.
- `requires_verified_source = true`: profile guard requiring implementations to declare `is_verified_source = true` (used by Disp's `verified` profile).
- `run_jit_warmup_cmd`: optional in-process multi-iteration command for JIT steady-state analysis (receives `{iters}` and `{task_args}`).

## 3. Task Spec (`tasks/<task>/task.toml`)

```toml
id = "fannkuchredux"
name = "fannkuch-redux"
category = "numeric"          # startup | numeric | allocation | text-io | realworld | compile-stress
kind = "runtime"              # runtime | compile-stress
compare_mode = "exact"        # exact | float_lines
default_arg = "7"

[workloads]
smoke = { arg = "7", expected_sha256 = "2dc0a3cd..." }
bench = { arg = "9" }
heavy = { arg = "10" }

[scaling]
# Unseen sizes run by verify.py Tier 4 to catch lookup tables / closed-form cheating
args = ["4", "6", "8"]
min_output_distinct = 3
```

Tasks consuming stdin (e.g. `knucleotide`, `revcomp`, `regexredux`) may specify either:
- `stdin_file`: path relative to `tasks/<task>/`, or
- `stdin_generator` (at task level or per workload, e.g. `"fasta"`) + `stdin_arg` (per workload, e.g. `"25000"`), with optional `stdin_sha256`: `runner.py` invokes `python tasks/<stdin_generator>/oracle.py run <stdin_arg>` once per `(generator, arg)` per campaign, caches the generated input, verifies `stdin_sha256` if set, and records the input digest on each cell manifest entry.

Every `tasks/<task>/oracle.py` exposes a uniform CLI:
- `python oracle.py run <arg>` -> writes exact expected stdout bytes (reads stdin if applicable)
- `python oracle.py vectors --split public|holdout|fuzz [--seed 42] [--count 50]` -> prints JSON list of `{"arg": str, "stdin_b64": str, "expected_sha256": str, "expected_b64": str | null, "desc": str}`

## 4. Implementation Manifest (`impls/<lang>/<task>/<track>/[variant/]impl.toml`)

```toml
entry = "main.c"              # relative to impl dir (or omit when source_ref is set)
# source_ref = "../../../../../../bench/clbg/fannkuchredux.disp"  # optional pointer to canonical repo source
sources = ["main.c"]          # optional list if multi-file
tracks = ["strict-algo"]      # track(s) this implementation satisfies
# variant = "clbg-gcc-6"      # optional slug (defaults to parent dir name under <track>/<variant>/)
badges = []                   # e.g. ["par", "simd", "unsafe", "ffi:gmp"] (must be empty for strict-algo)
# backends = ["gcc", "clang"] # optional backend allowlist for compiler-specific tuned submissions
# profiles = ["opt"]          # optional profile allowlist (e.g. opt-only for tuned variants)
# extra_flags = ["-fopenmp"]  # optional build flags (expanded only for non-strict-algo tracks)
jit_harness = false           # true if binary/script supports BENCH_ITERS=<M> in-process timing protocol
# is_verified_source = true   # optional: marks verified-source Disp impls for `requires_verified_source` profiles
# raw_disp_mode = false       # optional: marks raw (unverified) Disp impls
```

## 5. Run Shard Format (`runs/<machine_slug>/<campaign_id>/`)

- `manifest.json`:
  - `schema_version`: `1`
  - `campaign_id`, `recorded_at`, `git_rev`, `harness_sha256`, `seed`
  - `machine`: `{slug, hostname, arch, cpu_model, physical_cores, logical_cpus, mem_total_mb, kernel, os_pretty, governor, turbo_enabled, smt_active, perf_event_paranoid, pmu_hw_ok, pmu_reason, env_class}` (`env_class`: `baremetal` | `ci-vm` | `arm64-baremetal` | `laptop`; `pmu_hw_ok` reflects an actual preflight probe of `measure --pmu`, with `pmu_reason` recording `"ok"`, `"disabled"`, or `perf_event_paranoid=...,errno=...`)
  - `config`: `{blocks, rounds_per_block, compile_rounds?, warmups, workload_profile, pin_cpus, env_pad_max, disk_cold, mem_max, swap_max, timeout_s, aa_control, jit_iters, jit_max_iters?, target_ci_pct?, max_rounds?, wait_quiet_s?, pmu_mode?, pmu_extended, compress_raw, compile_scenarios, scale_sizes}` (`compile_rounds`, `jit_max_iters`, `target_ci_pct`, `max_rounds`, `wait_quiet_s`, `pmu_mode` are optional on older shards)
  - `toolchains`: map of `lang:backend -> {version, binary_path, binary_sha256, nix_store_path}`
  - `cells`: map of `cell_id -> {source_file, source_sha256, gz_bytes, loc, token_count, binary_sha256, binary_bytes, stripped_bytes, verified, stdout_sha256, stdin_sha256, sample_output, badges, by_scale_n?}` (`source_file` is repo-relative POSIX path or filename; `stdout_sha256`, `stdin_sha256`, and `sample_output` capture block-0 verification provenance, with binary outputs like PBM formatted as `"<N> B"`; for multi-size compile-stress cells, `by_scale_n` maps `str(scale_n)` to per-size `{source_sha256, gz_bytes, loc, token_count, binary_sha256?, binary_bytes?, stripped_bytes?, stdout_sha256?, sample_output?}` where binary/output fields are present when a runnable binary was built or executed)
- `raw.jsonl` or `raw.jsonl.gz` (when `--compress-raw` is passed; tools discover and stream both transparently via `schema.find_raw_jsonl` / `schema.iter_raw_jsonl`): one JSON object per measured trial:
  - `kind`: `"compile"` | `"runtime"` | `"jit_iter"` | `"aa_control"`
  - `phase`: `"cold-build"` | `"cold-disk"` | `"incr-unchanged"` | `"incr-leaf"` | `"incr-shared"` | `"check"` | `"bad-edit"` | `"exec"`
  - `cell_id`, `task`, `lang`, `backend`, `profile`, `track`, `workload`, `scale_n` (nullable)
  - `block`, `round`, `order_in_round`, `env_pad_bytes`, `is_aa_twin` (bool)
  - `wall_ns`, `cpu_user_us`, `cpu_sys_us`, `peak_rss_kib`, `cgroup_mem_peak_kib` (nullable)
  - `rusage` fault and context-switch counters (nullable ints): `min_flt`, `maj_flt`, `nvcsw`, `nivcsw`
  - `pmu`:
    - Core 6 hardware counters (`--pmu`): `instructions`, `cycles`, `branch_instructions`, `branch_misses`, `cache_references`, `cache_misses`
    - Extended 4 microarchitectural hardware counters (`--pmu-extended`): `ref_cycles`, `l1d_load_misses`, `dtlb_load_misses`, `itlb_load_misses`
    - 3 software counters: `page_faults`, `context_switches`, `cpu_migrations`
    - Multiplexing & status metadata: `pmu_min_coverage` (float in `(0, 1]` or null), `pmu_hw_active` (int active HW counter count), `pmu_errno` (int errno if `pmu_hw_active == 0`, else null)
  - `exit_code`, `host_load1` (nullable)
  - Per-trial host ambiguity / stability telemetry (nullable): `cpu_freq_before_khz`, `cpu_freq_after_khz`, `cpu_temp_before_c`, `cpu_temp_after_c`, `cpu_temp_c` (backwards-compatible alias of `cpu_temp_after_c`), `thermal_throttle_delta`, `host_steal_pct`
- `summary.json`: computed by `stats.py` from `manifest.json` + `raw.jsonl` (or `raw.jsonl.gz`) (bootstrap CIs, A/A noise verdict, drift slope, Pareto points).
