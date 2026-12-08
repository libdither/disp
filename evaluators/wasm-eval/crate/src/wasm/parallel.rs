//! Multi-core fork-join shared-memory Wasm execution via `std::thread::scope`.
//!
//! Each worker thread `tid in 0..num_threads` executes the same Cranelift-compiled word/SIMD/atomic
//! `WModule` concurrently over a single shared linear memory buffer (`*mut u64`) with arguments
//! `[tid, num_threads, ...extra_args]`.
//!
//! Because Cranelift lowers `AtomicLoad` / `AtomicStore` / `AtomicRmw` / `AtomicCmpxchg` /
//! `AtomicFence` to real hardware atomic instructions (x86-64 `LOCK XADD`/`LOCK CMPXCHG`/`MFENCE`
//! or AArch64 LSE/LL-SC) and disjoint slices use uncontended `Load`/`Store`/`VLoad`/`VStore`,
//! parallel CLBG benchmarks scale directly across CPU cores with zero extra crate dependencies.

use super::jit::{call_shared_raw, FnInfo, WasmJit};
use super::{WModule, WStatus};
use std::time::Instant;

/// Result of a parallel multi-threaded Wasm execution.
#[derive(Clone, Debug)]
pub struct ParallelRun {
    /// First non-`Done` status across worker threads, or `WStatus::Done` if every worker succeeded.
    pub status: WStatus,
    /// Per-thread return values, indexed by `tid in 0..num_threads`.
    pub values: Vec<u64>,
    /// Final contents of shared linear memory after all threads join.
    pub mem: Vec<u64>,
}

/// Timed parallel measurement report (optionally verified against 1-thread execution).
#[derive(Clone, Debug)]
pub struct ParallelMeasure {
    pub status: WStatus,
    pub values: Vec<u64>,
    pub mem: Vec<u64>,
    pub num_threads: usize,
    pub parallel_ns: f64,
    pub serial_ns: Option<f64>,
    pub agree: Option<bool>,
}

/// Wrapper passing a raw shared `*mut u64` pointer across `std::thread::scope` safely.
#[derive(Clone, Copy)]
struct SharedMemPtr(*mut u64);
unsafe impl Send for SharedMemPtr {}
unsafe impl Sync for SharedMemPtr {}
impl SharedMemPtr {
    #[inline]
    fn as_ptr(self) -> *mut u64 {
        self.0
    }
}

/// Execute a compiled word-only `FnInfo` across `num_threads` OS threads sharing `mem`.
/// Worker `tid` receives `[tid as u64, num_threads as u64, ...extra_args]`.
pub fn run_parallel_jit(
    info: FnInfo,
    num_threads: usize,
    extra_args: &[u64],
    mem: &mut [u64],
) -> Result<(WStatus, Vec<u64>), String> {
    if info.tree_ops || info.is_tree {
        return Err("parallel Wasm execution supports word/SIMD/atomic modules only".into());
    }
    let n = num_threads.max(1);
    if mem.len() != info.mem_words as usize {
        return Err(format!("memory length {} != mem_words {}", mem.len(), info.mem_words));
    }
    if n == 1 {
        let mut args = Vec::with_capacity(2 + extra_args.len());
        args.push(0);
        args.push(1);
        args.extend_from_slice(extra_args);
        let (st, v) = unsafe { call_shared_raw(info, &args, mem.as_mut_ptr()) };
        return Ok((st, vec![v]));
    }

    let shared = SharedMemPtr(mem.as_mut_ptr());
    let mut results = vec![(WStatus::Done, 0u64); n];

    std::thread::scope(|s| {
        for (tid, slot) in results.iter_mut().enumerate() {
            s.spawn(move || {
                let mut args = Vec::with_capacity(2 + extra_args.len());
                args.push(tid as u64);
                args.push(n as u64);
                args.extend_from_slice(extra_args);
                // SAFETY: `mem` stays pinned & live for the entire `std::thread::scope`;
                // `info` is an immutable compiled word-only Cranelift function; sibling threads
                // synchronize shared slots via atomic ops and partition disjoint output slices.
                *slot = unsafe { call_shared_raw(info, &args, shared.as_ptr()) };
            });
        }
    });

    let mut worst = WStatus::Done;
    let mut values = Vec::with_capacity(n);
    for (st, v) in results {
        if worst == WStatus::Done && st != WStatus::Done {
            worst = st;
        }
        values.push(v);
    }
    Ok((worst, values))
}

/// Compile `m` once and run it across `num_threads` OS threads over shared linear memory.
pub fn run_parallel_module(
    m: &WModule,
    num_threads: usize,
    extra_args: &[u64],
    mem_init: &[u64],
) -> Result<ParallelRun, String> {
    let mut jit = WasmJit::new()?;
    let id = jit.compile_module(m)?;
    let info = jit.info(id);
    let mut mem = vec![0u64; info.mem_words as usize];
    let copy_len = mem_init.len().min(mem.len());
    mem[..copy_len].copy_from_slice(&mem_init[..copy_len]);
    let (status, values) = run_parallel_jit(info, num_threads, extra_args, &mut mem)?;
    Ok(ParallelRun { status, values, mem })
}

/// Compile `m` once, measure `reps` parallel iterations across `num_threads` OS threads,
/// and optionally compare final memory against 1-thread serial execution.
pub fn measure_parallel_module(
    m: &WModule,
    num_threads: usize,
    extra_args: &[u64],
    mem_init: &[u64],
    reps: usize,
    compare_serial: bool,
) -> Result<ParallelMeasure, String> {
    let n = num_threads.max(1);
    let reps = reps.max(1);
    let mut jit = WasmJit::new()?;
    let id = jit.compile_module(m)?;
    let info = jit.info(id);
    let mem_words = info.mem_words as usize;

    let mut base_mem = vec![0u64; mem_words];
    let copy_len = mem_init.len().min(mem_words);
    base_mem[..copy_len].copy_from_slice(&mem_init[..copy_len]);

    let mut mem = base_mem.clone();
    // Warmup run (also captures status, values, and final memory)
    let (status, values) = run_parallel_jit(info, n, extra_args, &mut mem)?;
    let final_mem = mem.clone();

    let t0 = Instant::now();
    for _ in 0..reps {
        mem.copy_from_slice(&base_mem);
        let _ = run_parallel_jit(info, n, extra_args, &mut mem)?;
    }
    let parallel_ns = t0.elapsed().as_nanos() as f64 / reps as f64;

    let (serial_ns, agree) = if compare_serial {
        let mut smem = base_mem.clone();
        let (sst, _) = run_parallel_jit(info, 1, extra_args, &mut smem)?;
        let s_final = smem.clone();
        let ts0 = Instant::now();
        for _ in 0..reps {
            smem.copy_from_slice(&base_mem);
            let _ = run_parallel_jit(info, 1, extra_args, &mut smem)?;
        }
        let s_ns = ts0.elapsed().as_nanos() as f64 / reps as f64;
        (Some(s_ns), Some(sst == status && s_final == final_mem))
    } else {
        (None, None)
    };

    Ok(ParallelMeasure {
        status,
        values,
        mem: final_mem,
        num_threads: n,
        parallel_ns,
        serial_ns,
        agree,
    })
}

/// Outcome of evaluating a batch of independent `(args)` test inputs in parallel across cores.
#[derive(Clone, Debug)]
pub struct BatchEvalResult {
    pub statuses: Vec<WStatus>,
    pub values: Vec<u64>,
    pub elapsed_ns: f64,
}

/// Evaluate `arg_batches` against one compiled word-only `FnInfo` across `num_threads` OS threads.
/// Each thread owns an independent scratch memory initialized from `mem_init`, enabling lock-free
/// parallel candidate refutation (`L0`/`L1`) and corpus screening across CPU cores.
pub fn eval_batch_parallel_jit(
    info: FnInfo,
    arg_batches: &[Vec<u64>],
    mem_init: &[u64],
    num_threads: usize,
) -> Result<BatchEvalResult, String> {
    if info.tree_ops || info.is_tree {
        return Err("parallel batch eval supports word/SIMD/atomic modules only".into());
    }
    let total = arg_batches.len();
    if total == 0 {
        return Ok(BatchEvalResult { statuses: Vec::new(), values: Vec::new(), elapsed_ns: 0.0 });
    }
    let mem_words = info.mem_words as usize;
    let mut base_mem = vec![0u64; mem_words];
    let copy_len = mem_init.len().min(mem_words);
    base_mem[..copy_len].copy_from_slice(&mem_init[..copy_len]);

    let threads = num_threads.max(1).min(total);
    let chunk_size = total.div_ceil(threads);
    let mut results = vec![(WStatus::Done, 0u64); total];

    let t0 = Instant::now();
    if threads == 1 {
        let mut scratch = base_mem.clone();
        for (i, args) in arg_batches.iter().enumerate() {
            scratch.copy_from_slice(&base_mem);
            results[i] = unsafe { call_shared_raw(info, args, scratch.as_mut_ptr()) };
        }
    } else {
        std::thread::scope(|s| {
            let base_ref = &base_mem;
            for (chunk_idx, out_chunk) in results.chunks_mut(chunk_size).enumerate() {
                let start = chunk_idx * chunk_size;
                let in_chunk = &arg_batches[start..start + out_chunk.len()];
                s.spawn(move || {
                    let mut scratch = base_ref.clone();
                    for (slot, args) in out_chunk.iter_mut().zip(in_chunk.iter()) {
                        scratch.copy_from_slice(base_ref);
                        *slot = unsafe { call_shared_raw(info, args, scratch.as_mut_ptr()) };
                    }
                });
            }
        });
    }
    let elapsed_ns = t0.elapsed().as_nanos() as f64;
    let mut statuses = Vec::with_capacity(total);
    let mut values = Vec::with_capacity(total);
    for (st, v) in results {
        statuses.push(st);
        values.push(v);
    }
    Ok(BatchEvalResult { statuses, values, elapsed_ns })
}
