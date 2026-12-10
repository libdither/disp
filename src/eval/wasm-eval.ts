// wasm-eval Session backend — rust-eager's hash-consed eager reducer plus a native `wasm_exec`
// (lib/wasm/eval.disp) answered by a graded Wasm-0/1 interpreter, as an in-process Node N-API
// addon. Same Session shape as rust-eager-native (src/eval/rust-eager-native.ts): one
// `WasmSession` napi object per Session owning its own arena, string interchange, unsigned u32
// sentinels for exhausted / looped applies. See evaluators/wasm-eval/README.md.
//
// Beyond the Session ABI it exposes the flywheel's measurement hooks (`wasmEmitBytes`,
// `wasmMeasure`, `wasmMeasureTree`, `wasmRunJit`, `wasmJitRunTrees`, `wasmCounters`) and the
// verified-morphism table (`registerWasmMorphism`) on `WasmEvalSession`. 64-bit words cross
// as decimal strings; trees as session handles.
//
// The backend registers ONLY when evaluators/wasm-eval/build-native.sh has produced the
// artifact, so `npm test` and the default loop never need a native toolchain.

import { createRequire } from "node:module"
import { existsSync } from "node:fs"
import { fileURLToPath } from "node:url"
import { dirname, join } from "node:path"
import type { Session, EvalBackend, SessionOpts, Budget, EvalStats, Classification } from "./types.js"
import { resolveRepoArtifact } from "./worktree.js"

export const DEFAULT_ARTIFACT =
  join(dirname(fileURLToPath(import.meta.url)), "..", "..", "evaluators", "wasm-eval", "artifacts", "wasm_eval.node")
/// WASM_EVAL_ARTIFACT points at another build (A/B runs without a second checkout);
/// in a git worktree without a local build, falls back to the main checkout's artifact.
const ARTIFACT = resolveRepoArtifact(
  join("evaluators", "wasm-eval", "artifacts", "wasm_eval.node"),
  process.env.WASM_EVAL_ARTIFACT,
)

export function wasmEvalArtifactPath(): string { return ARTIFACT }
export function wasmEvalAvailable(): boolean { return existsSync(ARTIFACT) }

/// A Wasm-0/1 run's status, as lib/wasm/eval.disp names it.
export type WasmStatus = "Done" | "Fuel" | "DivZero" | "OOB" | "Trap" | "Underflow" | "BadLocal"

import { isKernelTrusted, trustTierOfCertKind, type CertKind } from "../core/provenance.js"

/// Provenance tier for a registered Wasm morphism. Under `--strict-kernel` / `DISP_STRICT_KERNEL=1`,
/// only kernel-trusted (`"kernel-certified"` -> `"t1-certified"`) morphisms are accepted;
/// `"ts-validated"` and `"bounded-exhaustive"` are refused.
export type MorphismCertKind = CertKind

/// `wasmMeasure`'s report: the graded run (status, value, ops, misses, memory) and, when the
/// graded run finished, the native one beside it. Words are decimal strings; times are mean ns.
export interface WasmMeasureResult {
  status: WasmStatus
  value: string
  ops: number
  misses: number
  memOut: string[]
  gradeNs: number
  jitNs?: number | null
  jitStatus?: WasmStatus | null
  agree?: boolean | null
  jitError?: string | null
  wasmBytesLen?: number | null
}

/// `wasmMeasureTree`'s report: like `WasmMeasureResult`, with tree handles for values (a
/// `WFunc`'s words as their U64 trees).
export interface WasmTreeMeasureResult {
  status: WasmStatus
  valueHandle: number
  memHandles: number[]
  ops: number
  misses: number
  gradeNs: number
  jitNs?: number | null
  jitStatus?: WasmStatus | null
  jitValueHandle?: number | null
  agree?: boolean | null
  jitError?: string | null
}

/// `wasmRunJit`'s result: a native run, no fuel and no grade.
export interface WasmRunResult {
  status: WasmStatus
  value: string
  memOut: string[]
}

/// Native x86-64 W^X `mmap` runner result (`x86ExecBytes` / `x86ExecDispBytes`).
export interface X86RunResult {
  value: string
  memOut: string[]
  execNs: number
}

/// Native x86-64 tree-arena runner result (`x86ExecTreeBytes` / `x86ExecDispTree`).
export interface X86TreeRunResult {
  status: number
  valueHandle: number
  execNs: number
}

/// Hardware cycle-accurate tree-domain benchmark report (`x86BenchTreeCycles`).
export interface X86TreeBenchResult {
  status: number
  valueHandle: number
  medianCycles: number
  minCycles: number
  iqrCycles: number
  medianNs: number
  counterKind: string
  cpuId: string
  samplesCollected: number
}

/// Host CPUID identity & cycle-counter capabilities (`x86CpuInfo`).
export interface X86CpuInfo {
  supported: boolean
  vendor: string
  brand: string
  family: number
  model: number
  stepping: number
  cpuId: string
  hasRdpru: boolean
  hasRdtscp: boolean
  hasAvx2: boolean
  hasBmi1: boolean
  hasBmi2: boolean
  isHypervisor: boolean
  counterKind: string
}

/// Options for hardware cycle-accurate microbenchmarking (`x86BenchCycles` / `x86BenchDispCycles`).
export interface X86BenchOpts {
  warmup?: number
  samples?: number
  innerReps?: number
  alignOffsets?: number[]
  pinCore?: number
  sandboxTimeoutMs?: number
}

/// Hardware cycle-accurate microbenchmark report (`x86BenchCycles` / `x86BenchDispCycles`).
export interface X86BenchResult {
  value: string
  memOut: string[]
  medianCycles: number
  overheadCycles: number
  netCycles: number
  iqrCycles: number
  minCycles: number
  alignMedians: number[]
  alignSpreadCycles: number
  counterKind: string
  cpuId: string
  samplesCollected: number
}

/// `wasmRunParallel`'s result: per-thread return values + final shared memory.
export interface WasmParallelResult {
  status: WasmStatus
  values: string[]
  memOut: string[]
}

/// `wasmMeasureParallel`'s report: multi-core timing, optional 1-thread baseline, and agreement.
export interface WasmParallelMeasureResult {
  status: WasmStatus
  values: string[]
  memOut: string[]
  numThreads: number
  parallelNs: number
  serialNs?: number | null
  agree?: boolean | null
}

/// Outcome of `wasmEvalBatchParallel`: parallel candidate/vector screening across CPU cores.
export interface WasmBatchEvalResult {
  statuses: WasmStatus[]
  values: string[]
  elapsedNs: number
}

/// One trace step captured or replayed by the native Rust IO executor.
export interface WasmIoTraceEntry {
  op: string
  arg: string
  response: string
}

/// Options for executing a Disp `Eff` tree natively inside Rust's `Arena`.
export interface WasmDispIoOpts {
  platform?: string
  cwd?: string
  stdinLines?: string[]
  filePaths?: string[]
  fileContents?: string[]
  envKeys?: string[]
  envValues?: string[]
  nowMs?: string
  seed?: string
  fsReadRoots?: string[]
  fsWriteRoots?: string[]
  allowAllRead?: boolean
  allowAllWrite?: boolean
  allowEnvVars?: string[]
  allowAllEnv?: boolean
  allowRandom?: boolean
  captureStdio?: boolean
  recordTrace?: boolean
  replayTrace?: WasmIoTraceEntry[]
  maxOps?: number
}

/// Outcome of executing a Disp `Eff` tree natively inside Rust's `Arena`.
export interface WasmDispIoResult {
  performed: number
  exitTree: number
  exitCode: number
  stdout: string
  stderr: string
  trace: WasmIoTraceEntry[]
}

/// One dynamic rewrite rule for `wasmEgraphOptimize` (two-tier: `certified` vs speculative).
export interface WasmEgraphRule {
  name: string
  lhs: string
  rhs: string
  certified: boolean
}

/// Options for `wasmEgraphOptimize`.
export interface WasmEgraphOpts {
  certifiedOnly?: boolean
  iterLimit?: number
  nodeLimit?: number
  extraRules?: WasmEgraphRule[]
  opWeight?: number
  mulWeight?: number
  divWeight?: number
  ifWeight?: number
  treeAllocWeight?: number
  treeEqWeight?: number
}

/// Report returned by `wasmEgraphOptimize`.
export interface WasmEgraphResult {
  progHandle: number
  changed: boolean
  opsBefore: number
  opsAfter: number
  eclasses: number
  enodes: number
  iterations: number
  saturated: boolean
  explanations: string[]
  rulesUsed: string[]
  skippedRules: string[]
}

/// `wasmCounters()`: how often `wasm_exec` was answered natively, how often it fell back to the
/// definition, how many decoded programs the session holds, and the morphism table's hits
/// (saturated applications answered natively), fallbacks (runs that did not finish, so the
/// definition was reduced) and size.
export interface WasmCounters {
  execs: number
  fallbacks: number
  cachedPrograms: number
  morphismHits: number
  morphismFallbacks: number
  morphisms: number
}

/// A word as the addon takes it: a decimal string, or a number / bigint turned into one.
export type Word = string | number | bigint

// The napi class the addon exports (evaluators/wasm-eval/crate/src/native.rs). rust-eager's
// EagerSession methods plus the Wasm ones; napi-derive turns snake_case into camelCase.
interface WasmSessionNative {
  leaf(): number
  stem(child: number): number
  fork(left: number, right: number): number
  apply(f: number, x: number, budget: number): number       // u32::MAX ⇒ exhausted, u32::MAX - 1 ⇒ loop
  applyLazy(f: number, x: number): number
  loadTernary(s: string): number
  dumpTernary(h: number, budget: number): string | null     // null ⇒ exhausted
  classify(h: number, budget: number): number               // 0=leaf 1=stem 2=fork, -1 exhausted
  child0(h: number): number
  child1(h: number): number
  equal(a: number, b: number, budget: number): number       // 0=false 1=true 2=exhausted
  interactions(): number
  counters(): number[]
  nodeCount(): number
  freeCount(): number
  beginScope(): void
  endScope(keep: number[]): void
  recognizeTreeEq(handle: number): void
  recognizeMachine(handle: number): void
  recognizeWasmExec(handle: number): void
  wasmEmitBytes(prog: number): Buffer | null
  wasmEmitSharedBytes?(prog: number, maxPages?: number | null): Buffer | null
  wasmRunParallel?(prog: number, numThreads: number, extraArgs: string[], memInit: string[]): WasmParallelResult | null
  wasmMeasureParallel?(prog: number, numThreads: number, extraArgs: string[], memInit: string[], reps: number, compareSerial?: boolean | null): WasmParallelMeasureResult | null
  wasmEvalBatchParallel?(prog: number, argBatches: string[][], memInit: string[], numThreads: number): WasmBatchEvalResult | null
  wasmExecDispIoMemory?(rootTree: number, opts?: WasmDispIoOpts | null): WasmDispIoResult
  wasmExecDispIoOs?(rootTree: number, opts?: WasmDispIoOpts | null): WasmDispIoResult
  wasmDumpDagImage?(rootTree: number, morphismSpecs?: number[] | null, morphismProgs?: number[] | null, morphismArities?: number[] | null): string
  wasmMeasure(prog: number, args: string[], memInit: string[], fuel: string, reps: number): WasmMeasureResult | null
  wasmRunJit(prog: number, args: string[], memInit: string[]): WasmRunResult | null
  wasmJitRunTrees(prog: number, argsList: number, memList: number): number | null
  wasmMeasureTree(prog: number, args: number[], mem: number[], fuel: string, reps: number): WasmTreeMeasureResult | null
  wasmMeasureTreeMemo?(prog: number, args: number[], mem: number[], fuel: string, reps: number): WasmTreeMeasureResult | null
  registerWasmMorphism(spec: number, prog: number, arity: number): boolean
  registerX86Morphism?(spec: number, code: Buffer, tconsts: number[], arity: number, isTree?: boolean | null, memWords?: number | null, useMemo?: boolean | null): boolean
  registerX86MorphismDisp?(spec: number, bytesHandle: number, tconstsHandle: number, arity: number, useMemo?: boolean | null): boolean
  clearWasmMorphisms(): void
  wasmEgraphOptimize(prog: number, opts?: WasmEgraphOpts | null): WasmEgraphResult | null
  wasmCounters(): number[]
  x86Supported?(): boolean
  x86CpuInfo?(): X86CpuInfo
  x86DecodeDispBytes?(bytesHandle: number): Buffer
  x86ExecBytes?(code: Buffer, args: string[], memInit: string[], reps?: number | null): X86RunResult
  x86ExecDispBytes?(bytesHandle: number, args: string[], memInit: string[], reps?: number | null): X86RunResult
  x86ExecTreeBytes?(code: Buffer, tconsts: number[], args: number[], reps?: number | null, useMemo?: boolean | null): X86TreeRunResult
  x86ExecDispTree?(bytesHandle: number, tconstsHandle: number, args: number[], reps?: number | null, useMemo?: boolean | null): X86TreeRunResult
  x86BenchTreeCycles?(code: Buffer, tconsts: number[], args: number[], memWords?: number | null, useMemo?: boolean | null, warmup?: number | null, samples?: number | null): X86TreeBenchResult
  x86BenchCycles?(code: Buffer, args: string[], memInit: string[], opts?: X86BenchOpts | null): X86BenchResult
  x86BenchDispCycles?(bytesHandle: number, args: string[], memInit: string[], opts?: X86BenchOpts | null): X86BenchResult
  setMemoLimit(n: number): void
  recordCosts(): void
  clearCaches(): void
  loadSnapshot(path: string, stamp: string): boolean
  saveSnapshot(path: string, stamp: string, minCost: number): number  // 1 saved, 0 unchanged, -1 error
  frozenHits(): number
  firstHits(): number
  hitCost(): number
  predictedColdAdd(): number
  profileLabel(handle: number, centre: number, arity: number): void
  profileReport(): number[]
}
interface WasmEvalAddon {
  WasmSession: new () => WasmSessionNative
}

/// A wasm-eval Session plus the Wasm measurement hooks. `prog` is a `WFunc` or `WTFunc` handle
/// (lib/wasm/isa.disp); a `null` answer means it is not one (or, for the JIT and the emitter,
/// its stack heights or slot types are not static).
export interface WasmEvalSession extends Session<number> {
  /// The `.wasm` module (exports `run`, `status` and, with memory, `memory`). A program with
  /// tree ops imports `env.t_tag`, `t_child0`, `t_child1`, `t_mk_stem`, `t_mk_fork`, `t_eq`.
  wasmEmitBytes(prog: number): Uint8Array<ArrayBuffer> | null
  /// Emit a WebAssembly Threads (`0xfe` + imported shared `env.memory`) binary for Node `worker_threads` / Web Workers.
  wasmEmitSharedBytes?(prog: number, maxPages?: number): Uint8Array<ArrayBuffer> | null
  /// Execute `prog` across `numThreads` OS threads sharing one linear memory (`args = [tid, numThreads, ...extraArgs]`).
  wasmRunParallel?(prog: number, numThreads: number, extraArgs: Word[], mem: Word[]): WasmParallelResult | null
  /// Time `reps` parallel runs of `prog` across `numThreads` OS threads, optionally comparing against 1-thread serial.
  wasmMeasureParallel?(prog: number, numThreads: number, extraArgs: Word[], mem: Word[], reps?: number, compareSerial?: boolean): WasmParallelMeasureResult | null
  /// Evaluate a batch of independent argument vectors against `prog` across `numThreads` OS threads.
  wasmEvalBatchParallel?(prog: number, argBatches: Word[][], mem: Word[], numThreads?: number): WasmBatchEvalResult | null
  /// Execute a Disp `Eff` tree directly inside Rust's `Arena` against a capability-guarded in-memory / replay host.
  wasmExecDispIoMemory?(rootTree: number, opts?: WasmDispIoOpts): WasmDispIoResult | null
  /// Execute a Disp `Eff` tree directly inside Rust's `Arena` against a capability-guarded native OS host.
  wasmExecDispIoOs?(rootTree: number, opts?: WasmDispIoOpts): WasmDispIoResult | null
  /// Export a live Disp `Eff` program tree + morphisms as a standalone `DISP_DAG_V1` image
  /// executable directly by `wasm-cli disp-io` with zero Node.js/TypeScript.
  wasmDumpDagImage?(rootTree: number, morphisms?: { spec: number; prog: number; arity: number }[]): string | null
  /// Run word program `prog` `reps` times graded and natively, and check they agree (`null`
  /// for a `WTFunc` or a program with tree ops: use `wasmMeasureTree`).
  wasmMeasure(prog: number, args: Word[], mem: Word[], fuel: Word, reps?: number): WasmMeasureResult | null
  /// Run any program `reps` times graded (over this session's arena) and natively, on tree
  /// handles: a `WTFunc`'s raw trees, a `WFunc`'s U64 trees.
  wasmMeasureTree(prog: number, args: number[], mem: number[], fuel: Word, reps?: number): WasmTreeMeasureResult | null
  /// Like `wasmMeasureTree`, with per-call `CallMemo` enabled on the native JIT run.
  /// Pass `fuel = 0` to time the memoized JIT directly without running the un-memoized graded interpreter.
  wasmMeasureTreeMemo?(prog: number, args: number[], mem: number[], fuel: Word, reps?: number): WasmTreeMeasureResult | null
  /// Run word program `prog` natively: no fuel (it may not terminate) and no grade.
  wasmRunJit(prog: number, args: Word[], mem: Word[]): WasmRunResult | null
  /// A native run over trees: `argsList` and `memList` are lists (of U64 trees for a `WFunc`,
  /// of any trees for a `WTFunc`); the answer is `pair(status, pair(result, mem_out))`.
  wasmJitRunTrees(prog: number, argsList: number, memList: number): number | null
  /// True when `--strict-kernel` / `DISP_STRICT_KERNEL=1` is active (refuses uncertified morphisms).
  readonly strictKernel: boolean
  /// Answer `spec`'s saturated applications (`arity` 1..=4) with `prog` natively, leaving
  /// `spec`'s tree as it is for reflection; a run that does not finish reduces `spec` instead.
  /// Under `strictKernel`, returns `false` unless `certKind === "kernel-certified"`.
  registerWasmMorphism(spec: number, prog: number, arity: number, certKind?: MorphismCertKind): boolean
  /// Answer `spec`'s saturated applications (`arity` 1..=8) with native x86-64 machine code
  /// (zero Cranelift/Wasm), leaving `spec`'s tree untouched for reflection. Enforces `strictKernel`.
  registerX86Morphism?(
    spec: number,
    code: Uint8Array,
    tconsts: number[],
    arity: number,
    opts?: { isTree?: boolean; memWords?: number; useMemo?: boolean; certKind?: MorphismCertKind },
  ): boolean
  /// Decode Disp `(bytesHandle, tconstsHandle)` from `lib/x86/fo_x86.disp` and register directly as `spec`'s x86 morphism.
  registerX86MorphismDisp?(
    spec: number,
    bytesHandle: number,
    tconstsHandle: number,
    arity: number,
    opts?: { useMemo?: boolean; certKind?: MorphismCertKind },
  ): boolean
  clearWasmMorphisms(): void
  /// Optimize `prog` via `egg 0.11` equality saturation + stack peepholes; returns optimized handle & proof explanations.
  wasmEgraphOptimize(prog: number, opts?: WasmEgraphOpts): WasmEgraphResult | null
  wasmCounters(): WasmCounters
  /// True when this host can natively execute emitted x86-64 machine code (`x86_64` Unix).
  x86Supported?(): boolean
  /// Query host x86-64 CPUID identity and available cycle counters (`RDPRU`/`RDTSCP`).
  x86CpuInfo?(): X86CpuInfo
  /// Decode a Disp `List(Nat)` of bytes (`0..=255`) straight into a `Uint8Array`.
  x86DecodeDispBytes?(bytesHandle: number): Uint8Array<ArrayBuffer>
  /// Execute raw x86-64 bytes via W^X `mmap`/`mprotect` under the System V AMD64 ABI.
  x86ExecBytes?(code: Uint8Array, args: Word[], mem: Word[], reps?: number): X86RunResult
  /// Decode a Disp `List(Nat)` byte list (from `lib/x86/emit.disp`) and execute natively on x86-64.
  x86ExecDispBytes?(bytesHandle: number, args: Word[], mem: Word[], reps?: number): X86RunResult
  /// Execute raw x86-64 machine code against this session's live Disp `Arena` (`X86TreeCtx` ABI).
  x86ExecTreeBytes?(code: Uint8Array, tconsts: number[], args: number[], reps?: number, useMemo?: boolean): X86TreeRunResult
  /// Decode Disp `(bytes, tconsts)` from `lib/x86/fo_x86.disp` and run natively on the live `Arena`.
  x86ExecDispTree?(bytesHandle: number, tconstsHandle: number, args: number[], reps?: number, useMemo?: boolean): X86TreeRunResult
  /// Measure tree-domain x86-64 machine code (`X86TreeCtx` ABI) with hardware cycle counters (`RDPRU`/`RDTSCP`).
  x86BenchTreeCycles?(
    code: Uint8Array,
    tconsts: number[],
    args: number[],
    opts?: { memWords?: number; useMemo?: boolean; warmup?: number; samples?: number },
  ): X86TreeBenchResult
  /// Measure raw x86-64 bytes with hardware cycle counters (`RDPRU`/`RDTSCP`), core pinning, and alignment sweep.
  x86BenchCycles?(code: Uint8Array, args: Word[], mem: Word[], opts?: X86BenchOpts): X86BenchResult
  /// Decode Disp `List(Nat)` bytes and measure with hardware cycle counters.
  x86BenchDispCycles?(bytesHandle: number, args: Word[], mem: Word[], opts?: X86BenchOpts): X86BenchResult
  clearCaches?(): void
}

const DEFAULT_BUDGET = 5_000_000_000
const EXHAUSTED = 0xffff_ffff
const LOOPED = 0xffff_fffe
const U32_MAX = 0xffff_ffff
const clampBudget = (n: number): number => (n > U32_MAX ? U32_MAX : n)
const MIN_BUDGET = 4_000_000_000
const words = (ws: Word[]): string[] => ws.map(w => w.toString())

// One process-wide dylib, loaded lazily on the first session.
let addon: WasmEvalAddon | undefined
function loadAddon(): WasmEvalAddon {
  if (!addon) addon = createRequire(import.meta.url)(ARTIFACT) as WasmEvalAddon
  return addon
}

class WasmEvalSessionImpl implements WasmEvalSession {
  readonly backendName = "wasm-eval"
  readonly canonicalHandles = false
  readonly strictKernel: boolean
  #s: WasmSessionNative
  #budget: number
  #noNativeIntercept: boolean

  constructor(opts?: SessionOpts) {
    this.#s = new (loadAddon().WasmSession)()
    this.#budget = opts?.defaultBudget ?? DEFAULT_BUDGET
    this.#noNativeIntercept = opts?.noNativeIntercept === true
    this.strictKernel = opts?.strictKernel === true || process.env.DISP_STRICT_KERNEL === "1"
    const lim = Number(process.env.WASM_EVAL_MEMO_LIMIT ?? 0)
    if (Number.isFinite(lim) && lim > 0) this.#s.setMemoLimit(lim >>> 0)
  }

  clearCaches(): void { this.#s.clearCaches() }

  loadSnapshot(path: string, stamp: string): boolean { return this.#s.loadSnapshot(path, stamp) }
  saveSnapshot(path: string, stamp: string, minCost = 0): number { return this.#s.saveSnapshot(path, stamp, minCost) }
  recordCosts(): void { this.#s.recordCosts() }
  frozenHits(): number { return this.#s.frozenHits() }
  firstHits(): number { return this.#s.firstHits() }
  coldEquiv(): number { return this.#s.interactions() + this.#s.predictedColdAdd() }

  profileLabel(handle: number, centre: number, arity: number): void { this.#s.profileLabel(handle, centre, arity) }
  profileReport(): number[] { return this.#s.profileReport() }

  leaf(): number { return this.#s.leaf() }
  stem(child: number): number { return this.#s.stem(child) }
  fork(left: number, right: number): number { return this.#s.fork(left, right) }

  #bud(budget?: Budget): number {
    return clampBudget(Math.max(budget?.remaining ?? this.#budget, MIN_BUDGET))
  }

  apply(f: number, x: number, budget?: Budget): number {
    const h = this.#s.apply(f, x, this.#bud(budget))
    if (h === EXHAUSTED) throw new Error("wasm-eval: evaluation budget exhausted")
    if (h === LOOPED) throw new Error("wasm-eval: loop detected: an application re-entered itself")
    return h
  }

  applyLazy(f: number, x: number): number { return this.#s.applyLazy(f, x) }

  loadTernary(s: string): number { return this.#s.loadTernary(s) }

  dumpTernary(h: number, budget?: Budget): string {
    const out = this.#s.dumpTernary(h, this.#bud(budget))
    if (out === null) throw new Error("wasm-eval: evaluation budget exhausted (dump)")
    return out
  }

  equal(a: number, b: number, budget?: Budget): boolean {
    const r = this.#s.equal(a, b, this.#bud(budget))
    if (r > 1) throw new Error("wasm-eval: evaluation budget exhausted (equal)")
    return r === 1
  }

  classify(h: number, budget?: Budget): Classification<number> {
    const tag = this.#s.classify(h, this.#bud(budget))
    if (tag === 0) return { tag: "leaf" }
    if (tag === 1) return { tag: "stem", child: this.#s.child0(h) }
    if (tag === 2) return { tag: "fork", left: this.#s.child0(h), right: this.#s.child1(h) }
    throw new Error("wasm-eval: classify failed (budget exhausted?)")
  }

  stats(): EvalStats {
    const nodes = this.#s.nodeCount()
    const [calls, maxStack, leafRules, stemRules, kRules, sRules, triageLeafRules, triageStemRules,
      triageForkRules, treeEqRules, memoHits, memoMisses, memoWrites, cacheEntries] = this.#s.counters()
    const w = this.wasmCounters()
    return {
      steps: this.#s.interactions(), nodes, free: this.#s.freeCount(),
      frozenHits: this.#s.frozenHits(), firstHits: this.#s.firstHits(), hitCost: this.#s.hitCost(),
      calls, maxStack, leafRules, stemRules, kRules, sRules, triageLeafRules, triageStemRules,
      triageForkRules, treeEqRules, memoHits, memoMisses, memoWrites, cacheEntries, uniqueNodes: nodes,
      wasmExecs: w.execs, wasmFallbacks: w.fallbacks, wasmCachedPrograms: w.cachedPrograms,
    }
  }

  // endScope also drops cached decoded / compiled programs for freed handles.
  beginScope(): void { this.#s.beginScope() }
  endScope(keep: number[]): void { this.#s.endScope(keep) }

  recognizeNative(name: string, handle: number): void {
    if (this.#noNativeIntercept) return
    if (name === "tree_eq") this.#s.recognizeTreeEq(handle)
    else if (name === "m_advance") this.#s.recognizeMachine(handle)
    else if (name === "wasm_exec") this.#s.recognizeWasmExec(handle)
  }

  wasmEmitBytes(prog: number): Uint8Array<ArrayBuffer> | null {
    const b = this.#s.wasmEmitBytes(prog)
    return b === null ? null : new Uint8Array(b)
  }
  wasmEmitSharedBytes(prog: number, maxPages?: number): Uint8Array<ArrayBuffer> | null {
    if (!this.#s.wasmEmitSharedBytes) return null
    const b = this.#s.wasmEmitSharedBytes(prog, maxPages ?? null)
    return b === null ? null : new Uint8Array(b)
  }
  wasmRunParallel(prog: number, numThreads: number, extraArgs: Word[], mem: Word[]): WasmParallelResult | null {
    if (!this.#s.wasmRunParallel) return null
    return this.#s.wasmRunParallel(prog, numThreads, words(extraArgs), words(mem))
  }
  wasmMeasureParallel(
    prog: number,
    numThreads: number,
    extraArgs: Word[],
    mem: Word[],
    reps = 1,
    compareSerial = true,
  ): WasmParallelMeasureResult | null {
    if (!this.#s.wasmMeasureParallel) return null
    return this.#s.wasmMeasureParallel(prog, numThreads, words(extraArgs), words(mem), reps, compareSerial)
  }
  wasmEvalBatchParallel(
    prog: number,
    argBatches: Word[][],
    mem: Word[],
    numThreads = 4,
  ): WasmBatchEvalResult | null {
    if (!this.#s.wasmEvalBatchParallel) return null
    return this.#s.wasmEvalBatchParallel(prog, argBatches.map(words), words(mem), numThreads)
  }
  wasmExecDispIoMemory(rootTree: number, opts?: WasmDispIoOpts): WasmDispIoResult | null {
    if (!this.#s.wasmExecDispIoMemory) return null
    return this.#s.wasmExecDispIoMemory(rootTree, opts ?? null)
  }
  wasmExecDispIoOs(rootTree: number, opts?: WasmDispIoOpts): WasmDispIoResult | null {
    if (!this.#s.wasmExecDispIoOs) return null
    return this.#s.wasmExecDispIoOs(rootTree, opts ?? null)
  }
  wasmDumpDagImage(
    rootTree: number,
    morphisms?: { spec: number; prog: number; arity: number }[],
  ): string | null {
    if (!this.#s.wasmDumpDagImage) return null
    if (!morphisms || morphisms.length === 0) {
      return this.#s.wasmDumpDagImage(rootTree, null, null, null)
    }
    return this.#s.wasmDumpDagImage(
      rootTree,
      morphisms.map(m => m.spec),
      morphisms.map(m => m.prog),
      morphisms.map(m => m.arity),
    )
  }
  wasmMeasure(prog: number, args: Word[], mem: Word[], fuel: Word, reps = 1): WasmMeasureResult | null {
    return this.#s.wasmMeasure(prog, words(args), words(mem), fuel.toString(), reps)
  }
  wasmRunJit(prog: number, args: Word[], mem: Word[]): WasmRunResult | null {
    return this.#s.wasmRunJit(prog, words(args), words(mem))
  }
  wasmJitRunTrees(prog: number, argsList: number, memList: number): number | null {
    return this.#s.wasmJitRunTrees(prog, argsList, memList)
  }
  wasmMeasureTree(prog: number, args: number[], mem: number[], fuel: Word, reps = 1): WasmTreeMeasureResult | null {
    return this.#s.wasmMeasureTree(prog, args, mem, fuel.toString(), reps)
  }
  wasmMeasureTreeMemo(prog: number, args: number[], mem: number[], fuel: Word, reps = 1): WasmTreeMeasureResult | null {
    if (this.#s.wasmMeasureTreeMemo) {
      return this.#s.wasmMeasureTreeMemo(prog, args, mem, fuel.toString(), reps)
    }
    return this.#s.wasmMeasureTree(prog, args, mem, fuel.toString(), reps)
  }
  registerWasmMorphism(spec: number, prog: number, arity: number, certKind: MorphismCertKind = "bounded-exhaustive"): boolean {
    if (this.strictKernel && !isKernelTrusted(trustTierOfCertKind(certKind, true))) return false
    return this.#s.registerWasmMorphism(spec, prog, arity)
  }
  registerX86Morphism(
    spec: number,
    code: Uint8Array,
    tconsts: number[],
    arity: number,
    opts?: { isTree?: boolean; memWords?: number; useMemo?: boolean; certKind?: MorphismCertKind },
  ): boolean {
    if (!this.#s.registerX86Morphism) return false
    const certKind = opts?.certKind ?? "bounded-exhaustive"
    if (this.strictKernel && !isKernelTrusted(trustTierOfCertKind(certKind, true))) return false
    return this.#s.registerX86Morphism(
      spec,
      Buffer.from(code),
      tconsts,
      arity,
      opts?.isTree ?? true,
      opts?.memWords ?? 0,
      opts?.useMemo ?? false,
    )
  }
  registerX86MorphismDisp(
    spec: number,
    bytesHandle: number,
    tconstsHandle: number,
    arity: number,
    opts?: { useMemo?: boolean; certKind?: MorphismCertKind },
  ): boolean {
    if (!this.#s.registerX86MorphismDisp) return false
    const certKind = opts?.certKind ?? "bounded-exhaustive"
    if (this.strictKernel && !isKernelTrusted(trustTierOfCertKind(certKind, true))) return false
    return this.#s.registerX86MorphismDisp(spec, bytesHandle, tconstsHandle, arity, opts?.useMemo ?? false)
  }
  clearWasmMorphisms(): void { this.#s.clearWasmMorphisms() }
  wasmEgraphOptimize(prog: number, opts?: WasmEgraphOpts): WasmEgraphResult | null {
    return this.#s.wasmEgraphOptimize(prog, opts ?? null)
  }
  wasmCounters(): WasmCounters {
    const [execs, fallbacks, cachedPrograms, morphismHits, morphismFallbacks, morphisms] = this.#s.wasmCounters()
    return { execs, fallbacks, cachedPrograms, morphismHits, morphismFallbacks, morphisms }
  }
  x86Supported(): boolean {
    return this.#s.x86Supported ? this.#s.x86Supported() : false
  }
  x86CpuInfo(): X86CpuInfo {
    if (!this.#s.x86CpuInfo) {
      throw new Error("wasm-eval artifact missing x86CpuInfo (rebuild evaluators/wasm-eval/build-native.sh)")
    }
    return this.#s.x86CpuInfo()
  }
  x86DecodeDispBytes(bytesHandle: number): Uint8Array<ArrayBuffer> {
    if (!this.#s.x86DecodeDispBytes) {
      throw new Error("wasm-eval artifact missing x86DecodeDispBytes (rebuild evaluators/wasm-eval/build-native.sh)")
    }
    return new Uint8Array(this.#s.x86DecodeDispBytes(bytesHandle))
  }
  x86ExecBytes(code: Uint8Array, args: Word[], mem: Word[], reps = 1): X86RunResult {
    if (!this.#s.x86ExecBytes) {
      throw new Error("wasm-eval artifact missing x86ExecBytes (rebuild evaluators/wasm-eval/build-native.sh)")
    }
    return this.#s.x86ExecBytes(Buffer.from(code), words(args), words(mem), reps)
  }
  x86ExecDispBytes(bytesHandle: number, args: Word[], mem: Word[], reps = 1): X86RunResult {
    if (!this.#s.x86ExecDispBytes) {
      throw new Error("wasm-eval artifact missing x86ExecDispBytes (rebuild evaluators/wasm-eval/build-native.sh)")
    }
    return this.#s.x86ExecDispBytes(bytesHandle, words(args), words(mem), reps)
  }
  x86ExecTreeBytes(code: Uint8Array, tconsts: number[], args: number[], reps = 1, useMemo = false): X86TreeRunResult {
    if (!this.#s.x86ExecTreeBytes) {
      throw new Error("wasm-eval artifact missing x86ExecTreeBytes (rebuild evaluators/wasm-eval/build-native.sh)")
    }
    return this.#s.x86ExecTreeBytes(Buffer.from(code), tconsts, args, reps, useMemo)
  }
  x86ExecDispTree(bytesHandle: number, tconstsHandle: number, args: number[], reps = 1, useMemo = false): X86TreeRunResult {
    if (!this.#s.x86ExecDispTree) {
      throw new Error("wasm-eval artifact missing x86ExecDispTree (rebuild evaluators/wasm-eval/build-native.sh)")
    }
    return this.#s.x86ExecDispTree(bytesHandle, tconstsHandle, args, reps, useMemo)
  }
  x86BenchTreeCycles(
    code: Uint8Array,
    tconsts: number[],
    args: number[],
    opts?: { memWords?: number; useMemo?: boolean; warmup?: number; samples?: number },
  ): X86TreeBenchResult {
    if (!this.#s.x86BenchTreeCycles) {
      throw new Error("wasm-eval artifact missing x86BenchTreeCycles (rebuild evaluators/wasm-eval/build-native.sh)")
    }
    return this.#s.x86BenchTreeCycles(
      Buffer.from(code),
      tconsts,
      args,
      opts?.memWords ?? 0,
      opts?.useMemo ?? false,
      opts?.warmup ?? 3,
      opts?.samples ?? 9,
    )
  }
  x86BenchCycles(code: Uint8Array, args: Word[], mem: Word[], opts?: X86BenchOpts): X86BenchResult {
    if (!this.#s.x86BenchCycles) {
      throw new Error("wasm-eval artifact missing x86BenchCycles (rebuild evaluators/wasm-eval/build-native.sh)")
    }
    return this.#s.x86BenchCycles(Buffer.from(code), words(args), words(mem), opts ?? null)
  }
  x86BenchDispCycles(bytesHandle: number, args: Word[], mem: Word[], opts?: X86BenchOpts): X86BenchResult {
    if (!this.#s.x86BenchDispCycles) {
      throw new Error("wasm-eval artifact missing x86BenchDispCycles (rebuild evaluators/wasm-eval/build-native.sh)")
    }
    return this.#s.x86BenchDispCycles(bytesHandle, words(args), words(mem), opts ?? null)
  }

  // Drop the only reference to the napi object; its finalizer then frees the owned arena.
  dispose(): void { this.#s = undefined as unknown as WasmSessionNative }
}

/// The backend; its sessions are `WasmEvalSession`s.
export interface WasmEvalBackend extends EvalBackend<number> {
  createSession(opts?: SessionOpts): WasmEvalSession
}

export const wasmEvalBackend: WasmEvalBackend = {
  name: "wasm-eval",
  natives(): ReadonlyMap<string, readonly string[]> { return new Map() },
  createSession(opts?: SessionOpts): WasmEvalSession {
    if (!wasmEvalAvailable())
      throw new Error(`wasm-eval artifact missing: ${ARTIFACT} (run evaluators/wasm-eval/build-native.sh)`)
    return new WasmEvalSessionImpl(opts)
  },
}
