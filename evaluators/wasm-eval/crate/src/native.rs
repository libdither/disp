//! The native N-API Session backend: `#[napi]` class `WasmSession`, rust-eager's
//! `EagerSession` ABI method for method (so the host drives it like any Session), plus
//! `recognizeWasmExec` and the measurement hooks the flywheel reads: `wasmEmitBytes` (a `.wasm`
//! module for V8/browsers), `wasmMeasure` (graded vs Cranelift, with timings), `wasmRunJit`
//! and `wasmJitRunTrees` (native runs without fuel or grade), `wasmMeasureTree` (the same over
//! tree handles, for `WTFunc`s), and `registerWasmMorphism` (wasm/morphism.rs).
//!
//! One class instance owns one `Arena`; napi's finalizer drops it. Handles are `u32`; the
//! eager-apply exhaustion sentinel is `u32::MAX`, a certain loop `u32::MAX - 1`. 64-bit words
//! cross as decimal strings, which never lose precision past 2^53.

use crate::arena::{Arena, Halt, Node, SaveOutcome, LEAF_ID};
use crate::wasm::{egraph, Measure, TreeMeasure};
use napi::bindgen_prelude::Buffer;
use napi_derive::napi;

/// `wasmMeasure`'s report. Words are decimal strings; times are mean ns per run.
#[napi(object)]
pub struct WasmMeasureResult {
    /// Graded status (`"Done"`, `"Fuel"`, `"DivZero"`, `"OOB"`, `"Trap"`, `"Underflow"`, `"BadLocal"`).
    pub status: String,
    pub value: String,
    pub ops: f64,
    pub misses: f64,
    pub mem_out: Vec<String>,
    pub grade_ns: f64,
    /// Native timing, absent when the JIT did not run (see `jit_error`).
    pub jit_ns: Option<f64>,
    pub jit_status: Option<String>,
    /// The native run matched the graded one (status, value, memory).
    pub agree: Option<bool>,
    pub jit_error: Option<String>,
    pub wasm_bytes_len: Option<u32>,
}

/// `wasmMeasureTree`'s report: values are tree handles; times are mean ns per run.
#[napi(object)]
pub struct WasmTreeMeasureResult {
    pub status: String,
    pub value_handle: u32,
    pub mem_handles: Vec<u32>,
    pub ops: f64,
    pub misses: f64,
    pub grade_ns: f64,
    pub jit_ns: Option<f64>,
    pub jit_status: Option<String>,
    pub jit_value_handle: Option<u32>,
    pub agree: Option<bool>,
    pub jit_error: Option<String>,
}

impl From<TreeMeasure> for WasmTreeMeasureResult {
    fn from(m: TreeMeasure) -> Self {
        let (jit_ns, jit_status, jit_value_handle, agree, jit_error) = match &m.jit {
            Ok(j) => (Some(j.ns), Some(j.status.name().to_string()), Some(j.value), Some(j.agree), None),
            Err(e) => (None, None, None, None, Some(e.clone())),
        };
        WasmTreeMeasureResult {
            status: m.status.name().to_string(),
            value_handle: m.value,
            mem_handles: m.mem,
            ops: m.ops as f64,
            misses: m.misses as f64,
            grade_ns: m.grade_ns,
            jit_ns,
            jit_status,
            jit_value_handle,
            agree,
            jit_error,
        }
    }
}

/// `wasmRunJit`'s result.
#[napi(object)]
pub struct WasmRunResult {
    pub status: String,
    pub value: String,
    pub mem_out: Vec<String>,
}

/// Native x86-64 `mmap` + `mprotect` runner result (`x86ExecBytes` / `x86ExecDispBytes`).
#[napi(object)]
pub struct X86RunResult {
    pub value: String,
    pub mem_out: Vec<String>,
    pub exec_ns: f64,
}

/// Native x86-64 tree-arena runner result (`x86ExecTreeBytes` / `x86ExecDispTree`).
#[napi(object)]
pub struct X86TreeRunResult {
    pub status: u32,
    pub value_handle: u32,
    pub exec_ns: f64,
}

/// Hardware cycle-accurate tree-domain benchmark report (`x86BenchTreeCycles`).
#[napi(object)]
pub struct X86TreeBenchRunResult {
    pub status: u32,
    pub value_handle: u32,
    pub median_cycles: f64,
    pub min_cycles: f64,
    pub iqr_cycles: f64,
    pub median_ns: f64,
    pub counter_kind: String,
    pub cpu_id: String,
    pub samples_collected: u32,
}

/// Host CPUID identity & cycle-counter capabilities (`x86CpuInfo`).
#[napi(object)]
pub struct X86CpuInfoResult {
    pub supported: bool,
    pub vendor: String,
    pub brand: String,
    pub family: u32,
    pub model: u32,
    pub stepping: u32,
    pub cpu_id: String,
    pub has_rdpru: bool,
    pub has_rdtscp: bool,
    pub has_avx2: bool,
    pub has_bmi1: bool,
    pub has_bmi2: bool,
    pub is_hypervisor: bool,
    pub counter_kind: String,
}

/// Options for hardware cycle-accurate microbenchmarking (`x86BenchCycles` / `x86BenchDispCycles`).
#[napi(object)]
pub struct X86BenchOptsInput {
    pub warmup: Option<u32>,
    pub samples: Option<u32>,
    pub inner_reps: Option<u32>,
    pub align_offsets: Option<Vec<u32>>,
    pub pin_core: Option<i32>,
    pub sandbox_timeout_ms: Option<u32>,
}

/// Hardware cycle-accurate microbenchmark report (`x86BenchCycles` / `x86BenchDispCycles`).
#[napi(object)]
pub struct X86BenchRunResult {
    pub value: String,
    pub mem_out: Vec<String>,
    pub median_cycles: f64,
    pub overhead_cycles: f64,
    pub net_cycles: f64,
    pub iqr_cycles: f64,
    pub min_cycles: f64,
    pub align_medians: Vec<f64>,
    pub align_spread_cycles: f64,
    pub counter_kind: String,
    pub cpu_id: String,
    pub samples_collected: u32,
}

/// `wasmRunParallel`'s result: per-thread return values + final shared memory.
#[napi(object)]
pub struct WasmParallelResult {
    pub status: String,
    pub values: Vec<String>,
    pub mem_out: Vec<String>,
}

/// `wasmMeasureParallel`'s report: multi-core timing, optional 1-thread baseline, and agreement.
#[napi(object)]
pub struct WasmParallelMeasureResult {
    pub status: String,
    pub values: Vec<String>,
    pub mem_out: Vec<String>,
    pub num_threads: u32,
    pub parallel_ns: f64,
    pub serial_ns: Option<f64>,
    pub agree: Option<bool>,
}

/// One dynamic rewrite rule passed into `wasmEgraphOptimize` (from `rules.json`).
#[napi(object)]
pub struct WasmEgraphRule {
    pub name: String,
    pub lhs: String,
    pub rhs: String,
    pub certified: bool,
}

/// Options for `wasmEgraphOptimize`. All fields optional; defaults match `EgraphOpts::default()`.
#[napi(object)]
pub struct WasmEgraphOpts {
    pub certified_only: Option<bool>,
    pub iter_limit: Option<u32>,
    pub node_limit: Option<u32>,
    pub extra_rules: Option<Vec<WasmEgraphRule>>,
    pub op_weight: Option<u32>,
    pub mul_weight: Option<u32>,
    pub div_weight: Option<u32>,
    pub if_weight: Option<u32>,
    pub tree_alloc_weight: Option<u32>,
    pub tree_eq_weight: Option<u32>,
}

/// Report returned by `wasmEvalBatchParallel`.
#[napi(object)]
pub struct WasmBatchEvalResult {
    pub statuses: Vec<String>,
    pub values: Vec<String>,
    pub elapsed_ns: f64,
}

/// One trace step captured or replayed by the native Rust IO executor.
#[napi(object)]
pub struct WasmIoTraceEntry {
    pub op: String,
    pub arg: String,
    pub response: String,
}

/// Options for executing a Disp `Eff` computation tree natively inside Rust's `Arena`.
#[napi(object)]
pub struct WasmDispIoOpts {
    pub platform: Option<String>,
    pub cwd: Option<String>,
    pub stdin_lines: Option<Vec<String>>,
    pub file_paths: Option<Vec<String>>,
    pub file_contents: Option<Vec<String>>,
    pub env_keys: Option<Vec<String>>,
    pub env_values: Option<Vec<String>>,
    pub now_ms: Option<String>,
    pub seed: Option<String>,
    pub fs_read_roots: Option<Vec<String>>,
    pub fs_write_roots: Option<Vec<String>>,
    pub allow_all_read: Option<bool>,
    pub allow_all_write: Option<bool>,
    pub allow_env_vars: Option<Vec<String>>,
    pub allow_all_env: Option<bool>,
    pub allow_random: Option<bool>,
    pub capture_stdio: Option<bool>,
    pub record_trace: Option<bool>,
    pub replay_trace: Option<Vec<WasmIoTraceEntry>>,
    pub max_ops: Option<u32>,
}

/// Outcome of executing a Disp `Eff` tree natively inside Rust (`wasmExecDispIo*`).
#[napi(object)]
pub struct WasmDispIoResult {
    pub performed: u32,
    pub exit_tree: u32,
    pub exit_code: i32,
    pub stdout: String,
    pub stderr: String,
    pub trace: Vec<WasmIoTraceEntry>,
}

/// Report returned by `wasmEgraphOptimize`.
#[napi(object)]
pub struct WasmEgraphResult {
    pub prog_handle: u32,
    pub changed: bool,
    pub ops_before: u32,
    pub ops_after: u32,
    pub eclasses: u32,
    pub enodes: u32,
    pub iterations: u32,
    pub saturated: bool,
    pub explanations: Vec<String>,
    pub rules_used: Vec<String>,
    pub skipped_rules: Vec<String>,
}

fn words(v: &[String]) -> napi::Result<Vec<u64>> {
    v.iter().map(|s| s.trim().parse::<u64>().map_err(|e| napi::Error::from_reason(format!("bad u64 {s:?}: {e}")))).collect()
}

fn strings(v: &[u64]) -> Vec<String> {
    v.iter().map(u64::to_string).collect()
}

impl From<Measure> for WasmMeasureResult {
    fn from(m: Measure) -> Self {
        let g = &m.graded;
        let (jit_ns, jit_status, agree, jit_error) = match &m.jit {
            Ok(j) => (Some(j.ns), Some(j.status.name().to_string()), Some(j.agree), None),
            Err(e) => (None, None, None, Some(e.clone())),
        };
        WasmMeasureResult {
            status: g.status.name().to_string(),
            value: g.value.to_string(),
            ops: g.ops as f64,
            misses: g.misses as f64,
            mem_out: strings(&g.mem),
            grade_ns: m.grade_ns,
            jit_ns,
            jit_status,
            agree,
            jit_error,
            wasm_bytes_len: m.wasm_bytes_len.map(|n| n as u32),
        }
    }
}

/// One session = one owned hash-consed arena.
#[napi]
pub struct WasmSession {
    arena: Arena,
}

#[napi]
impl WasmSession {
    #[napi(constructor)]
    #[allow(clippy::new_without_default)]
    pub fn new() -> Self {
        WasmSession { arena: Arena::new() }
    }

    // ── term algebra (Session.leaf / stem / fork) ──
    #[napi]
    pub fn leaf(&self) -> u32 {
        LEAF_ID
    }
    #[napi]
    pub fn stem(&mut self, child: u32) -> u32 {
        self.arena.stem(child)
    }
    #[napi]
    pub fn fork(&mut self, left: u32, right: u32) -> u32 {
        self.arena.fork(left, right)
    }

    // ── computation (Session.apply) ──
    /// EAGER apply — fully normalize `apply(f, x)`. Returns `u32::MAX` (JS 4294967295) on
    /// budget exhaustion (the host treats it as the sentinel, like the wasm `-1`) and
    /// `u32::MAX - 1` when an application re-entered itself (a certain loop).
    #[napi]
    pub fn apply(&mut self, f: u32, x: u32, budget: u32) -> u32 {
        let mut b = budget as i64;
        match self.arena.reduce(f, x, &mut b) {
            Ok(h) => h,
            Err(Halt::Budget) => u32::MAX,
            Err(Halt::Loop) => u32::MAX - 1,
        }
    }
    /// M1 lazy apply: build `Susp(f, x)` in O(1), forced on demand by the next observation.
    #[napi]
    pub fn apply_lazy(&mut self, f: u32, x: u32) -> u32 {
        self.arena.susp(f, x)
    }
    /// Register the `tree_eq` definition's handle (Session.recognizeNative) for the O(1)
    /// hash-cons fast-path.
    #[napi]
    pub fn recognize_tree_eq(&mut self, handle: u32) {
        self.arena.tree_eq_id = handle;
    }
    /// Register `m_advance`'s handle (lib/machine.disp) for the native stepper (machine.rs).
    #[napi]
    pub fn recognize_machine(&mut self, handle: u32) {
        self.arena.recognize_machine(handle);
    }
    /// Register `wasm_exec`'s handle (lib/wasm/eval.disp) for the graded interpreter.
    #[napi]
    pub fn recognize_wasm_exec(&mut self, handle: u32) {
        self.arena.recognize_wasm_exec(handle);
    }

    // ── Wasm-0/1 measurement (the flywheel's scorer; see FLYWHEEL_DESIGN.md) ──
    /// The `.wasm` module for the `WFunc` at `prog` (`null`: not a WFunc, or its stack
    /// heights are not static).
    #[napi]
    pub fn wasm_emit_bytes(&mut self, prog: u32) -> Option<Buffer> {
        self.arena.wasm_emit(prog).ok().map(Buffer::from)
    }
    /// Emit a WebAssembly Threads (`0xfe` + imported shared `env.memory`) binary for `prog`.
    #[napi]
    pub fn wasm_emit_shared_bytes(&mut self, prog: u32, max_pages: Option<u32>) -> Option<Buffer> {
        self.arena.wasm_emit_shared(prog, max_pages).ok().map(Buffer::from)
    }
    /// Run the compiled word/SIMD/atomic program at `prog` across `num_threads` OS threads
    /// sharing one linear memory (`args = [tid, num_threads, ...extra_args]`).
    #[napi]
    pub fn wasm_run_parallel(
        &mut self,
        prog: u32,
        num_threads: u32,
        extra_args: Vec<String>,
        mem_init: Vec<String>,
    ) -> napi::Result<Option<WasmParallelResult>> {
        let (extra, mem) = (words(&extra_args)?, words(&mem_init)?);
        Ok(self.arena.wasm_run_parallel(prog, num_threads as usize, &extra, &mem).ok().map(|r| {
            WasmParallelResult {
                status: r.status.name().to_string(),
                values: strings(&r.values),
                mem_out: strings(&r.mem),
            }
        }))
    }
    /// Time `reps` parallel runs of `prog` across `num_threads` OS threads over shared memory,
    /// optionally comparing bit-for-bit against 1-thread serial execution.
    #[napi]
    pub fn wasm_measure_parallel(
        &mut self,
        prog: u32,
        num_threads: u32,
        extra_args: Vec<String>,
        mem_init: Vec<String>,
        reps: u32,
        compare_serial: Option<bool>,
    ) -> napi::Result<Option<WasmParallelMeasureResult>> {
        let (extra, mem) = (words(&extra_args)?, words(&mem_init)?);
        Ok(self
            .arena
            .wasm_measure_parallel(prog, num_threads as usize, &extra, &mem, reps as usize, compare_serial.unwrap_or(true))
            .ok()
            .map(|r| WasmParallelMeasureResult {
                status: r.status.name().to_string(),
                values: strings(&r.values),
                mem_out: strings(&r.mem),
                num_threads: r.num_threads as u32,
                parallel_ns: r.parallel_ns,
                serial_ns: r.serial_ns,
                agree: r.agree,
            }))
    }
    /// Evaluate a batch of independent argument vectors against `prog` across `num_threads` OS threads.
    #[napi]
    pub fn wasm_eval_batch_parallel(
        &mut self,
        prog: u32,
        arg_batches: Vec<Vec<String>>,
        mem_init: Vec<String>,
        num_threads: u32,
    ) -> napi::Result<Option<WasmBatchEvalResult>> {
        let mut parsed_batches = Vec::with_capacity(arg_batches.len());
        for batch in &arg_batches {
            parsed_batches.push(words(batch)?);
        }
        let mem = words(&mem_init)?;
        Ok(self
            .arena
            .wasm_eval_batch_parallel(prog, &parsed_batches, &mem, num_threads as usize)
            .ok()
            .map(|r| WasmBatchEvalResult {
                statuses: r.statuses.iter().map(|s| s.name().to_string()).collect(),
                values: strings(&r.values),
                elapsed_ns: r.elapsed_ns,
            }))
    }
    /// Execute a Disp `Eff` tree directly inside Rust's `Arena` against a deterministic
    /// capability-guarded in-memory (or replay) host — zero JS↔Rust tree round-trips per IO op.
    #[napi]
    pub fn wasm_exec_disp_io_memory(
        &mut self,
        root_tree: u32,
        opts: Option<WasmDispIoOpts>,
    ) -> napi::Result<WasmDispIoResult> {
        use crate::io::{
            CapabilityGuardedHost, IoCapabilities, IoTraceRecord, MemoryIoHost, RecordingIoHost,
            ReplayIoHost,
        };
        let o = opts.unwrap_or(WasmDispIoOpts {
            platform: None,
            cwd: None,
            stdin_lines: None,
            file_paths: None,
            file_contents: None,
            env_keys: None,
            env_values: None,
            now_ms: None,
            seed: None,
            fs_read_roots: None,
            fs_write_roots: None,
            allow_all_read: None,
            allow_all_write: None,
            allow_env_vars: None,
            allow_all_env: None,
            allow_random: None,
            capture_stdio: None,
            record_trace: None,
            replay_trace: None,
            max_ops: None,
        });
        let max_ops = o.max_ops.unwrap_or(1_000_000) as u64;
        let budget = 2_000_000_000i64;

        if let Some(replay_entries) = o.replay_trace {
            let records: Vec<IoTraceRecord> = replay_entries
                .into_iter()
                .map(|e| IoTraceRecord { op: e.op, arg: e.arg, response: e.response })
                .collect();
            let plat: &'static str = match o.platform.as_deref() {
                Some("linux") => "linux",
                Some("darwin") => "darwin",
                Some("win32") => "win32",
                Some("browser") => "browser",
                _ => "memory",
            };
            let mut host = ReplayIoHost::new(records, plat);
            let res = self
                .arena
                .exec_disp_io(root_tree, &mut host, max_ops, budget)
                .map_err(|e| napi::Error::from_reason(e.to_string()))?;
            return Ok(WasmDispIoResult {
                performed: res.performed as u32,
                exit_tree: res.exit_tree,
                exit_code: res.exit_code,
                stdout: String::new(),
                stderr: String::new(),
                trace: Vec::new(),
            });
        }

        let mut mem = MemoryIoHost::default();
        if let Some(p) = o.platform.as_deref() {
            mem.platform = match p {
                "linux" => "linux",
                "darwin" => "darwin",
                "win32" => "win32",
                "browser" => "browser",
                "wasi" => "wasi",
                _ => "memory",
            };
        }
        if let Some(cwd) = o.cwd.clone() {
            mem.cwd = cwd;
        }
        if let Some(lines) = o.stdin_lines {
            mem.stdin_lines = lines;
        }
        if let (Some(paths), Some(contents)) = (o.file_paths, o.file_contents) {
            for (p, c) in paths.into_iter().zip(contents.into_iter()) {
                let _ = crate::io::IoHost::write_file(&mut mem, &p, &c);
            }
        }
        if let (Some(ks), Some(vs)) = (o.env_keys, o.env_values) {
            for (k, v) in ks.into_iter().zip(vs.into_iter()) {
                mem.env.insert(k, v);
            }
        }
        if let Some(ms) = o.now_ms.and_then(|s| s.parse::<u64>().ok()) {
            mem.now_ms = ms;
        }
        if let Some(seed) = o.seed.and_then(|s| s.parse::<u64>().ok()) {
            mem = mem.with_seed(seed);
        }

        let mut caps = IoCapabilities::default_stdio();
        if let Some(r) = o.fs_read_roots { caps.fs_read_roots = r; }
        if let Some(w) = o.fs_write_roots { caps.fs_write_roots = w; }
        if let Some(b) = o.allow_all_read { caps.allow_all_read = b; }
        if let Some(b) = o.allow_all_write { caps.allow_all_write = b; }
        if let Some(v) = o.allow_env_vars { caps.allow_env_vars = v; }
        if let Some(b) = o.allow_all_env { caps.allow_all_env = b; }
        if let Some(b) = o.allow_random { caps.allow_random = b; }

        let cwd_hint = mem.cwd.clone();
        let guarded = CapabilityGuardedHost::new(mem, caps, cwd_hint);
        if o.record_trace.unwrap_or(false) {
            let mut rec = RecordingIoHost::new(guarded);
            let res = self
                .arena
                .exec_disp_io(root_tree, &mut rec, max_ops, budget)
                .map_err(|e| napi::Error::from_reason(e.to_string()))?;
            let trace = rec
                .trace
                .into_iter()
                .map(|r| WasmIoTraceEntry { op: r.op, arg: r.arg, response: r.response })
                .collect();
            Ok(WasmDispIoResult {
                performed: res.performed as u32,
                exit_tree: res.exit_tree,
                exit_code: res.exit_code,
                stdout: rec.inner.inner.stdout_text(),
                stderr: rec.inner.inner.stderr_text(),
                trace,
            })
        } else {
            let mut guarded = guarded;
            let res = self
                .arena
                .exec_disp_io(root_tree, &mut guarded, max_ops, budget)
                .map_err(|e| napi::Error::from_reason(e.to_string()))?;
            Ok(WasmDispIoResult {
                performed: res.performed as u32,
                exit_tree: res.exit_tree,
                exit_code: res.exit_code,
                stdout: guarded.inner.stdout_text(),
                stderr: guarded.inner.stderr_text(),
                trace: Vec::new(),
            })
        }
    }
    /// Execute a Disp `Eff` tree directly inside Rust's `Arena` against the native OS host
    /// (Linux / macOS / Windows) with capability sandboxing and optional trace recording.
    #[napi]
    pub fn wasm_exec_disp_io_os(
        &mut self,
        root_tree: u32,
        opts: Option<WasmDispIoOpts>,
    ) -> napi::Result<WasmDispIoResult> {
        use crate::io::{CapabilityGuardedHost, IoCapabilities, OsIoHost, RecordingIoHost};
        let o = opts.unwrap_or(WasmDispIoOpts {
            platform: None,
            cwd: None,
            stdin_lines: None,
            file_paths: None,
            file_contents: None,
            env_keys: None,
            env_values: None,
            now_ms: None,
            seed: None,
            fs_read_roots: None,
            fs_write_roots: None,
            allow_all_read: None,
            allow_all_write: None,
            allow_env_vars: None,
            allow_all_env: None,
            allow_random: None,
            capture_stdio: None,
            record_trace: None,
            replay_trace: None,
            max_ops: None,
        });
        let cwd_pb = o.cwd.as_deref().map(std::path::PathBuf::from);
        let cwd_str = cwd_pb
            .as_ref()
            .map(|p| p.to_string_lossy().into_owned())
            .unwrap_or_else(|| {
                std::env::current_dir()
                    .map(|p| p.to_string_lossy().into_owned())
                    .unwrap_or_else(|_| ".".into())
            });
        let os_host = OsIoHost::new(cwd_pb, o.capture_stdio.unwrap_or(false), o.stdin_lines);
        let mut caps = IoCapabilities::default_stdio();
        if let Some(r) = o.fs_read_roots { caps.fs_read_roots = r; }
        if let Some(w) = o.fs_write_roots { caps.fs_write_roots = w; }
        if let Some(b) = o.allow_all_read { caps.allow_all_read = b; }
        if let Some(b) = o.allow_all_write { caps.allow_all_write = b; }
        if let Some(v) = o.allow_env_vars { caps.allow_env_vars = v; }
        if let Some(b) = o.allow_all_env { caps.allow_all_env = b; }
        if let Some(b) = o.allow_random { caps.allow_random = b; }

        let max_ops = o.max_ops.unwrap_or(1_000_000) as u64;
        let budget = 2_000_000_000i64;
        let guarded = CapabilityGuardedHost::new(os_host, caps, cwd_str);
        if o.record_trace.unwrap_or(false) {
            let mut rec = RecordingIoHost::new(guarded);
            let res = self
                .arena
                .exec_disp_io(root_tree, &mut rec, max_ops, budget)
                .map_err(|e| napi::Error::from_reason(e.to_string()))?;
            let stdout = rec
                .inner
                .inner
                .captured_stdout
                .as_deref()
                .map(|b| String::from_utf8_lossy(b).into_owned())
                .unwrap_or_default();
            let stderr = rec
                .inner
                .inner
                .captured_stderr
                .as_deref()
                .map(|b| String::from_utf8_lossy(b).into_owned())
                .unwrap_or_default();
            let trace = rec
                .trace
                .into_iter()
                .map(|r| WasmIoTraceEntry { op: r.op, arg: r.arg, response: r.response })
                .collect();
            Ok(WasmDispIoResult {
                performed: res.performed as u32,
                exit_tree: res.exit_tree,
                exit_code: res.exit_code,
                stdout,
                stderr,
                trace,
            })
        } else {
            let mut guarded = guarded;
            let res = self
                .arena
                .exec_disp_io(root_tree, &mut guarded, max_ops, budget)
                .map_err(|e| napi::Error::from_reason(e.to_string()))?;
            let stdout = guarded
                .inner
                .captured_stdout
                .as_deref()
                .map(|b| String::from_utf8_lossy(b).into_owned())
                .unwrap_or_default();
            let stderr = guarded
                .inner
                .captured_stderr
                .as_deref()
                .map(|b| String::from_utf8_lossy(b).into_owned())
                .unwrap_or_default();
            Ok(WasmDispIoResult {
                performed: res.performed as u32,
                exit_tree: res.exit_tree,
                exit_code: res.exit_code,
                stdout,
                stderr,
                trace: Vec::new(),
            })
        }
    }
    /// Export a live Disp program tree + optional `(spec, prog, arity)` morphisms as a standalone
    /// `DISP_DAG_V1` image executable directly by `wasm-cli disp-io` with zero Node.js/TypeScript.
    #[napi]
    pub fn wasm_dump_dag_image(
        &mut self,
        root_tree: u32,
        morphism_specs: Option<Vec<u32>>,
        morphism_progs: Option<Vec<u32>>,
        morphism_arities: Option<Vec<u32>>,
    ) -> String {
        let mut morphs = Vec::new();
        if let (Some(ss), Some(ps), Some(as_)) = (morphism_specs, morphism_progs, morphism_arities) {
            for ((s, p), a) in ss.into_iter().zip(ps).zip(as_) {
                morphs.push((s, p, a as u8));
            }
        }
        crate::dump_disp_dag_image(&mut self.arena, root_tree, &morphs)
    }
    /// Run the `WFunc` at `prog` `reps` times graded and natively, checking they agree.
    /// `null` when `prog` is not a WFunc.
    #[napi]
    pub fn wasm_measure(&mut self, prog: u32, args: Vec<String>, mem_init: Vec<String>, fuel: String, reps: u32) -> napi::Result<Option<WasmMeasureResult>> {
        let (args, mem) = (words(&args)?, words(&mem_init)?);
        let fuel = words(&[fuel])?[0];
        Ok(self.arena.wasm_measure(prog, &args, &mem, fuel, reps).map(Into::into))
    }
    /// Run the `WFunc` at `prog` natively: no fuel (it may not terminate) and no grade.
    #[napi]
    pub fn wasm_run_jit(&mut self, prog: u32, args: Vec<String>, mem_init: Vec<String>) -> napi::Result<Option<WasmRunResult>> {
        let (args, mem) = (words(&args)?, words(&mem_init)?);
        Ok(self.arena.wasm_run_jit(prog, &args, &mem).ok().map(|(s, v, m)| WasmRunResult {
            status: s.name().to_string(),
            value: v.to_string(),
            mem_out: strings(&m),
        }))
    }
    /// `wasmRunJit` over trees: `args` and `mem` are U64 lists; the result is
    /// `pair(status, pair(result, mem_out))`. `null` on a malformed argument.
    #[napi]
    pub fn wasm_jit_run_trees(&mut self, prog: u32, args_list: u32, mem_list: u32) -> Option<u32> {
        self.arena.wasm_jit_run_trees(prog, args_list, mem_list)
    }
    /// Run any program at `prog` graded (over this arena) and natively, on tree handles: a
    /// `WTFunc`'s raw trees, a `WFunc`'s U64 trees. `null`: not a program, a handle that is not
    /// live, or a `WFunc` argument that is no U64.
    #[napi]
    pub fn wasm_measure_tree(&mut self, prog: u32, args: Vec<u32>, mem: Vec<u32>, fuel: String, reps: u32) -> napi::Result<Option<WasmTreeMeasureResult>> {
        let fuel = words(&[fuel])?[0];
        let n = self.arena.node_count();
        if args.iter().chain(&mem).any(|&h| h == 0 || h >= n) {
            return Ok(None);
        }
        Ok(self.arena.wasm_measure_tree(prog, &args, &mem, fuel, reps).map(Into::into))
    }
    /// Like `wasm_measure_tree`, with per-call `CallMemo` enabled on the native JIT run.
    #[napi]
    pub fn wasm_measure_tree_memo(&mut self, prog: u32, args: Vec<u32>, mem: Vec<u32>, fuel: String, reps: u32) -> napi::Result<Option<WasmTreeMeasureResult>> {
        let fuel = words(&[fuel])?[0];
        let n = self.arena.node_count();
        if args.iter().chain(&mem).any(|&h| h == 0 || h >= n) {
            return Ok(None);
        }
        Ok(self.arena.wasm_measure_tree_memo(prog, &args, &mem, fuel, reps).map(Into::into))
    }
    /// Answer `spec`'s saturated applications with the program at `prog` (a `WFunc`/`WTFunc`
    /// of `arity` 1..=8), leaving `spec`'s tree untouched. `false`: not such a program.
    #[napi]
    pub fn register_wasm_morphism(&mut self, spec: u32, prog: u32, arity: u32) -> bool {
        self.arena.register_wasm_morphism(spec, prog, arity)
    }
    /// Answer `spec`'s saturated applications with native x86-64 machine code (zero Cranelift/Wasm),
    /// leaving `spec`'s tree untouched for reflection.
    #[napi]
    pub fn register_x86_morphism(
        &mut self,
        spec: u32,
        code: Buffer,
        tconsts: Vec<u32>,
        arity: u32,
        is_tree: Option<bool>,
        mem_words: Option<u32>,
        use_memo: Option<bool>,
    ) -> bool {
        let tc64: Vec<u64> = tconsts.into_iter().map(u64::from).collect();
        self.arena.register_x86_morphism_bytes(
            spec,
            &code,
            &tc64,
            arity,
            is_tree.unwrap_or(true),
            mem_words.unwrap_or(0),
            use_memo.unwrap_or(false),
        )
    }
    /// Decode pure-Disp `(bytes_handle, tconsts_handle)` from `lib/x86/fo_x86.disp` and register
    /// directly as `spec`'s native x86-64 morphism.
    #[napi]
    pub fn register_x86_morphism_disp(
        &mut self,
        spec: u32,
        bytes_handle: u32,
        tconsts_handle: u32,
        arity: u32,
        use_memo: Option<bool>,
    ) -> bool {
        self.arena.register_x86_morphism_disp(
            spec,
            bytes_handle,
            tconsts_handle,
            arity,
            use_memo.unwrap_or(false),
        )
    }
    #[napi]
    pub fn clear_wasm_morphisms(&mut self) {
        self.arena.clear_wasm_morphisms();
    }
    /// Optimize the `WFunc`/`WTFunc` at `prog` via `egg 0.11` equality saturation + peepholes.
    #[napi]
    pub fn wasm_egraph_optimize(&mut self, prog: u32, opts: Option<WasmEgraphOpts>) -> Option<WasmEgraphResult> {
        let mut o = egraph::EgraphOpts::default();
        if let Some(in_o) = opts {
            if let Some(c) = in_o.certified_only { o.certified_only = c; }
            if let Some(n) = in_o.iter_limit { o.iter_limit = n as usize; }
            if let Some(n) = in_o.node_limit { o.node_limit = n as usize; }
            if let Some(rs) = in_o.extra_rules {
                o.extra_rules = rs
                    .into_iter()
                    .map(|r| egraph::ExtraRule { name: r.name, lhs: r.lhs, rhs: r.rhs, certified: r.certified })
                    .collect();
            }
            if let Some(w) = in_o.op_weight { o.weights.op = w as usize; }
            if let Some(w) = in_o.mul_weight { o.weights.mul = w as usize; }
            if let Some(w) = in_o.div_weight { o.weights.div = w as usize; }
            if let Some(w) = in_o.if_weight { o.weights.if_op = w as usize; }
            if let Some(w) = in_o.tree_alloc_weight { o.weights.tree_alloc = w as usize; }
            if let Some(w) = in_o.tree_eq_weight { o.weights.tree_eq = w as usize; }
        }
        let (handle, r) = self.arena.wasm_egraph_optimize(prog, &o)?;
        Some(WasmEgraphResult {
            prog_handle: handle,
            changed: r.changed,
            ops_before: r.ops_before as u32,
            ops_after: r.ops_after as u32,
            eclasses: r.eclasses as u32,
            enodes: r.enodes as u32,
            iterations: r.iterations as u32,
            saturated: r.saturated,
            explanations: r.explanations,
            rules_used: r.rules_used,
            skipped_rules: r.skipped_rules,
        })
    }
    /// `[wasm_exec answered natively, fell back to the definition, programs cached, morphism
    /// hits, morphism fallbacks, morphisms registered]`.
    #[napi]
    pub fn wasm_counters(&self) -> Vec<f64> {
        let w = &self.arena.wasm;
        let m = &self.arena.morphisms;
        vec![w.execs as f64, w.fallbacks as f64, w.cached_programs() as f64, m.hits as f64, m.fallbacks as f64, m.len() as f64]
    }

    // ── minimal W^X x86-64 machine-code runner (`lib/x86/emit.disp` -> `src/x86.rs`) ──
    /// True when this host can execute emitted x86-64 bytes natively (`x86_64` Unix).
    #[napi]
    pub fn x86_supported(&self) -> bool {
        crate::x86::x86_supported()
    }
    /// Execute raw x86-64 machine-code bytes via W^X `mmap`/`mprotect` under the System V AMD64 ABI.
    #[napi]
    pub fn x86_exec_bytes(
        &self,
        code: Buffer,
        args: Vec<String>,
        mem_init: Vec<String>,
        reps: Option<u32>,
    ) -> napi::Result<X86RunResult> {
        let (args, mem) = (words(&args)?, words(&mem_init)?);
        let res = crate::x86::exec_x86_64(&code, &args, &mem, reps.unwrap_or(1))
            .map_err(napi::Error::from_reason)?;
        Ok(X86RunResult {
            value: res.value.to_string(),
            mem_out: strings(&res.mem_out),
            exec_ns: res.exec_ns,
        })
    }
    /// Decode a Disp `List(Nat)` of bytes (as emitted by `lib/x86/emit.disp`) and execute natively.
    #[napi]
    pub fn x86_exec_disp_bytes(
        &mut self,
        bytes_handle: u32,
        args: Vec<String>,
        mem_init: Vec<String>,
        reps: Option<u32>,
    ) -> napi::Result<X86RunResult> {
        let code = self
            .arena
            .decode_x86_byte_list(bytes_handle)
            .ok_or_else(|| napi::Error::from_reason("x86ExecDispBytes: expected Disp List(Nat) of bytes 0..=255"))?;
        let (args, mem) = (words(&args)?, words(&mem_init)?);
        let res = crate::x86::exec_x86_64(&code, &args, &mem, reps.unwrap_or(1))
            .map_err(napi::Error::from_reason)?;
        Ok(X86RunResult {
            value: res.value.to_string(),
            mem_out: strings(&res.mem_out),
            exec_ns: res.exec_ns,
        })
    }
    /// Query host x86-64 CPUID identity and available hardware cycle counters.
    #[napi]
    pub fn x86_cpu_info(&self) -> X86CpuInfoResult {
        let i = crate::x86::cpu_info();
        X86CpuInfoResult {
            supported: i.supported,
            vendor: i.vendor,
            brand: i.brand,
            family: i.family,
            model: i.model,
            stepping: i.stepping,
            cpu_id: i.cpu_id,
            has_rdpru: i.has_rdpru,
            has_rdtscp: i.has_rdtscp,
            has_avx2: i.has_avx2,
            has_bmi1: i.has_bmi1,
            has_bmi2: i.has_bmi2,
            is_hypervisor: i.is_hypervisor,
            counter_kind: i.counter_kind,
        }
    }
    /// Decode a Disp `List(Nat)` of bytes (`0..=255`) directly into a `Buffer` inside Rust.
    #[napi]
    pub fn x86_decode_disp_bytes(&mut self, bytes_handle: u32) -> napi::Result<Buffer> {
        let code = self
            .arena
            .decode_x86_byte_list(bytes_handle)
            .ok_or_else(|| napi::Error::from_reason("x86DecodeDispBytes: expected Disp List(Nat) of bytes 0..=255"))?;
        Ok(Buffer::from(code))
    }
    /// Execute raw x86-64 machine code against this session's live Disp `Arena` (`X86TreeCtx` ABI).
    #[napi]
    pub fn x86_exec_tree_bytes(
        &mut self,
        code: Buffer,
        tconsts: Vec<u32>,
        args: Vec<u32>,
        reps: Option<u32>,
        use_memo: Option<bool>,
    ) -> napi::Result<X86TreeRunResult> {
        let tc64: Vec<u64> = tconsts.into_iter().map(u64::from).collect();
        let a64: Vec<u64> = args.into_iter().map(u64::from).collect();
        let res = crate::x86::exec_x86_tree_fn(
            &mut self.arena,
            &code,
            &tc64,
            &a64,
            &mut [],
            reps.unwrap_or(1),
            use_memo.unwrap_or(false),
        )
        .map_err(napi::Error::from_reason)?;
        Ok(X86TreeRunResult {
            status: res.status as u32,
            value_handle: res.value_handle,
            exec_ns: res.exec_ns,
        })
    }
    /// Decode a Disp `List(Nat)` code buffer + `List(Tree)` `tconsts` (from `lib/x86/fo_x86.disp`)
    /// and execute directly on hardware against this session's live `Arena` (zero Cranelift/Wasm).
    #[napi]
    pub fn x86_exec_disp_tree(
        &mut self,
        bytes_handle: u32,
        tconsts_handle: u32,
        args: Vec<u32>,
        reps: Option<u32>,
        use_memo: Option<bool>,
    ) -> napi::Result<X86TreeRunResult> {
        let code = self
            .arena
            .decode_x86_byte_list(bytes_handle)
            .ok_or_else(|| napi::Error::from_reason("x86ExecDispTree: expected Disp List(Nat) of bytes 0..=255"))?;
        let tc64 = self
            .arena
            .decode_x86_handle_list(tconsts_handle)
            .ok_or_else(|| napi::Error::from_reason("x86ExecDispTree: expected Disp List(Tree) for tconsts"))?;
        let a64: Vec<u64> = args.into_iter().map(u64::from).collect();
        let res = crate::x86::exec_x86_tree_fn(
            &mut self.arena,
            &code,
            &tc64,
            &a64,
            &mut [],
            reps.unwrap_or(1),
            use_memo.unwrap_or(false),
        )
        .map_err(napi::Error::from_reason)?;
        Ok(X86TreeRunResult {
            status: res.status as u32,
            value_handle: res.value_handle,
            exec_ns: res.exec_ns,
        })
    }
    /// Measure tree-domain x86-64 machine code (`X86TreeCtx` ABI) using hardware cycle counters
    /// (`RDPRU` APERF / `RDTSCP`) over a single persistent W^X mapping.
    #[napi]
    pub fn x86_bench_tree_cycles(
        &mut self,
        code: Buffer,
        tconsts: Vec<u32>,
        args: Vec<u32>,
        mem_words: Option<u32>,
        use_memo: Option<bool>,
        warmup: Option<u32>,
        samples: Option<u32>,
    ) -> napi::Result<X86TreeBenchRunResult> {
        let tc64: Vec<u64> = tconsts.into_iter().map(u64::from).collect();
        let a64: Vec<u64> = args.into_iter().map(u64::from).collect();
        let res = crate::x86::bench_x86_tree_cycles(
            &mut self.arena,
            &code,
            &tc64,
            &a64,
            mem_words.unwrap_or(0),
            use_memo.unwrap_or(false),
            warmup.unwrap_or(3),
            samples.unwrap_or(9),
        )
        .map_err(napi::Error::from_reason)?;
        Ok(X86TreeBenchRunResult {
            status: res.status as u32,
            value_handle: res.value_handle,
            median_cycles: res.median_cycles,
            min_cycles: res.min_cycles,
            iqr_cycles: res.iqr_cycles,
            median_ns: res.median_ns,
            counter_kind: res.counter_kind,
            cpu_id: res.cpu_id,
            samples_collected: res.samples_collected,
        })
    }
    /// Measure raw x86-64 machine code using hardware cycle counters (`RDPRU`/`RDTSCP`),
    /// core pinning, alignment sweep, and optional forked timeout sandbox.
    #[napi]
    pub fn x86_bench_cycles(
        &self,
        code: Buffer,
        args: Vec<String>,
        mem_init: Vec<String>,
        opts: Option<X86BenchOptsInput>,
    ) -> napi::Result<X86BenchRunResult> {
        let (args, mem) = (words(&args)?, words(&mem_init)?);
        let mut o = crate::x86::X86BenchOpts::default();
        if let Some(in_o) = opts {
            if let Some(v) = in_o.warmup { o.warmup = v; }
            if let Some(v) = in_o.samples { o.samples = v; }
            if let Some(v) = in_o.inner_reps { o.inner_reps = v; }
            if let Some(v) = in_o.align_offsets {
                o.align_offsets = v.into_iter().map(|x| (x & 31) as u8).collect();
            }
            if let Some(v) = in_o.pin_core { o.pin_core = Some(v); }
            if let Some(v) = in_o.sandbox_timeout_ms { o.sandbox_timeout_ms = Some(v); }
        }
        let r = crate::x86::bench_x86_cycles(&code, &args, &mem, &o)
            .map_err(napi::Error::from_reason)?;
        Ok(X86BenchRunResult {
            value: r.value.to_string(),
            mem_out: strings(&r.mem_out),
            median_cycles: r.median_cycles,
            overhead_cycles: r.overhead_cycles,
            net_cycles: r.net_cycles,
            iqr_cycles: r.iqr_cycles,
            min_cycles: r.min_cycles,
            align_medians: r.align_medians,
            align_spread_cycles: r.align_spread_cycles,
            counter_kind: r.counter_kind,
            cpu_id: r.cpu_id,
            samples_collected: r.samples_collected,
        })
    }
    /// Decode a Disp `List(Nat)` of x86-64 bytes and measure with hardware cycle counters.
    #[napi]
    pub fn x86_bench_disp_cycles(
        &mut self,
        bytes_handle: u32,
        args: Vec<String>,
        mem_init: Vec<String>,
        opts: Option<X86BenchOptsInput>,
    ) -> napi::Result<X86BenchRunResult> {
        let code = self
            .arena
            .decode_x86_byte_list(bytes_handle)
            .ok_or_else(|| napi::Error::from_reason("x86BenchDispCycles: expected Disp List(Nat) of bytes 0..=255"))?;
        self.x86_bench_cycles(Buffer::from(code), args, mem_init, opts)
    }

    // ── cost centres (run.ts --stats-defs; see profile.rs) ──
    /// Label a definition's handle as centre `centre` (≥ 1) taking `arity` arguments.
    #[napi]
    pub fn profile_label(&mut self, handle: u32, centre: u32, arity: u32) {
        self.arena.profile_label(handle, centre, arity);
    }
    /// `[inclusive, self, memo hits, memo misses]` per centre, flattened; centre 0 is the
    /// steps under no label. Empty when nothing was labelled.
    #[napi]
    pub fn profile_report(&mut self) -> Vec<f64> {
        let now = self.arena.interactions;
        self.arena.profile.as_mut().map_or_else(Vec::new, |p| p.report(now))
    }

    // ── memory knobs ──
    /// Size the eager apply memo's cache to about `n` slots (0 = default; see memo.rs).
    #[napi]
    pub fn set_memo_limit(&mut self, n: u32) {
        self.arena.memo.set_limit(n as usize);
    }
    /// Keep each memo entry's cold cost and parent, which `save_snapshot` needs. Call it
    /// before reducing anything; without it the memo stores results only.
    #[napi]
    pub fn record_costs(&mut self) {
        self.arena.memo.record_costs();
    }
    /// Drop the re-derivable caches (apply memo + susp WHNF memo); live trees untouched.
    #[napi]
    pub fn clear_caches(&mut self) {
        let node_hw = self.arena.node_count();
        self.arena.memo.clear(node_hw);
        self.arena.forced.clear();
        self.arena.forced.shrink_to_fit();
    }

    // ── persistent reduction cache (Session.loadSnapshot / saveSnapshot) ──
    /// Adopt a snapshot file as the frozen base tier (pristine sessions only; `stamp`
    /// mismatch — a different evaluator build — is a clean refusal). 1 = loaded.
    #[napi]
    pub fn load_snapshot(&mut self, path: String, stamp: String) -> bool {
        self.arena.load_snapshot(&path, stamp.as_bytes()).is_ok()
    }
    /// Persist the arena + memo (frozen ∪ live), compacted, keeping entries costing
    /// ≥ `min_cost` fork-dispatches. 1 = saved, 0 = skipped (nothing durable added
    /// — the converged fixed point), -1 = error.
    #[napi]
    pub fn save_snapshot(&mut self, path: String, stamp: String, min_cost: u32) -> i32 {
        match self.arena.save_snapshot(&path, stamp.as_bytes(), min_cost) {
            Ok(SaveOutcome::Saved(..)) => 1,
            Ok(SaveOutcome::Unchanged) => 0,
            Err(_) => -1,
        }
    }
    /// Frozen-memo hits this session (the snapshot's realized value; f64 for JS).
    #[napi]
    pub fn frozen_hits(&self) -> f64 {
        self.arena.frozen_hits as f64
    }
    /// Distinct frozen facts hit this session (telemetry).
    #[napi]
    pub fn first_hits(&self) -> f64 {
        self.arena.first_hits as f64
    }
    /// INCLUSIVE cold add-on: every hit fact's cost summed (double-counts nested facts).
    /// Kept for telemetry; `predicted_cold_add` is the exact figure.
    #[napi]
    pub fn hit_cost(&self) -> f64 {
        self.arena.hit_cost as f64
    }
    /// EXACT cold add-on: `interactions() + predicted_cold_add()` is what this warm run
    /// would have cost with no snapshot (maximal-hit accounting; see arena.rs).
    #[napi]
    pub fn predicted_cold_add(&self) -> f64 {
        self.arena.predicted_cold_add() as f64
    }

    // ── interchange (Session.loadTernary / dumpTernary) — native strings, no ptr/len
    //    marshalling: napi copies the JS string in and the result String out directly. ──
    #[napi]
    pub fn load_ternary(&mut self, s: String) -> u32 {
        let mut i = 0usize;
        self.arena.parse(s.as_bytes(), &mut i)
    }
    /// Force full NF, serialize to ternary. `null` (None) on budget exhaustion.
    #[napi]
    pub fn dump_ternary(&mut self, h: u32, budget: u32) -> Option<String> {
        let mut b = budget as i64;
        let mut out: Vec<u8> = Vec::new();
        if self.arena.dump_emit(h, &mut out, &mut b).is_err() {
            return None;
        }
        // ternary output is ASCII '0'/'1'/'2' — always valid UTF-8.
        Some(String::from_utf8(out).unwrap_or_default())
    }

    // ── observations ──
    /// WHNF classify: `0`=leaf `1`=stem `2`=fork; `-1` on exhaustion (or a stuck susp).
    #[napi]
    pub fn classify(&mut self, h: u32, budget: u32) -> i32 {
        let mut b = budget as i64;
        match self.arena.whnf(h, &mut b) {
            Ok(w) => match self.arena.node(w) {
                Node::Leaf => 0,
                Node::Stem(_) => 1,
                Node::Fork(..) => 2,
                Node::Susp(..) => -1,
            },
            Err(_) => -1,
        }
    }
    /// Left child of a WHNF node (stem child / fork left); assumes a preceding `classify`.
    #[napi]
    pub fn child0(&mut self, h: u32) -> u32 {
        match self.whnf_node(h) {
            Node::Stem(c) => c,
            Node::Fork(l, _) => l,
            _ => LEAF_ID,
        }
    }
    /// Right child of a WHNF fork (else leaf).
    #[napi]
    pub fn child1(&mut self, h: u32) -> u32 {
        match self.whnf_node(h) {
            Node::Fork(_, r) => r,
            _ => LEAF_ID,
        }
    }
    /// NF equality: `0`=false `1`=true `2`=budget exhausted (host checks `> 1`).
    #[napi]
    pub fn equal(&mut self, a: u32, b: u32, budget: u32) -> u32 {
        let mut bud = budget as i64;
        match self.arena.equal(a, b, &mut bud) {
            Ok(true) => 1,
            Ok(false) => 0,
            Err(_) => 2,
        }
    }
    /// Total interactions this session (the backend budget unit). `f64` ⇒ a plain JS number.
    #[napi]
    pub fn interactions(&self) -> f64 {
        self.arena.interactions as f64
    }
    /// `--stats` counters, in order: calls, maxStack, leaf, stem, K, S, triage leaf/stem/fork,
    /// treeEq, memo hits, memo misses, memo writes, live memo entries.
    #[napi]
    pub fn counters(&self) -> Vec<f64> {
        let c = &self.arena.counters;
        [c.calls, c.max_stack, c.leaf, c.stem, c.k, c.s, c.triage_leaf, c.triage_stem, c.triage_fork,
         c.tree_eq, c.memo_hits, c.memo_misses, c.memo_writes, self.arena.memo.len() as u64]
            .iter()
            .map(|&n| n as f64)
            .collect()
    }
    /// Live node high-water (for observing reclamation / memory pressure).
    #[napi]
    pub fn node_count(&self) -> u32 {
        self.arena.node_count()
    }
    /// Reusable holes freed by `endScope` (live nodes = nodeCount − freeCount).
    #[napi]
    pub fn free_count(&self) -> u32 {
        self.arena.free_count()
    }

    // ── scoped reclamation (Session.beginScope / endScope) ──
    /// Mark a reclamation point: nodes allocated after this are reclaimable by the matching
    /// `endScope` unless reachable from its `keep` set.
    #[napi]
    pub fn begin_scope(&mut self) {
        self.arena.begin_scope();
    }
    /// Close the innermost scope: free every node allocated in it that is NOT reachable from
    /// `keep` (the handles to preserve). Survivors keep their ids; freed slots are reused.
    #[napi]
    pub fn end_scope(&mut self, keep: Vec<u32>) {
        self.arena.end_scope(&keep);
    }
}

impl WasmSession {
    /// WHNF `h`, then read its node (the host calls `classify` first, so usually a cache hit).
    fn whnf_node(&mut self, h: u32) -> Node {
        let mut b = i64::MAX;
        let w = self.arena.whnf(h, &mut b).unwrap_or(LEAF_ID);
        self.arena.node(w)
    }
}
