#!/usr/bin/env tsx
/// Reproducible multi-domain language benchmark builder (`website/scripts/build-lang-benchmarks.mts`).
///
/// Computes fixed-box, dimension-invariant Dominated Hypervolume (`HV_d^(1/d)`),
/// per-quality rankings, per-benchmark breakdowns, and verifiable provenance links across 5 active domains
/// (with Domain 6 explicitly tracked as deferred):
///   D1 · Numeric & Systems       — Debian Salsa CLBG `data.csv` (10 tasks, multi-submission 3D HV)
///   D2 · Concurrent Web & Tail   — TechEmpower Round 23 `ph.json` (`approach == "realistic"`, 3 tasks, 3D HV)
///   D3 · Dynamic & Parsing       — Programming Language Benchmarks 2025 (`lru`, `merkletrees`,
///                                  `coro-prime-sieve`, `json-serde`) + Disp 4-task pilot (2D HV + safe audit)
///   D4 · Startup & Footprint     — PLB 2025 `helloworld` (pure cold startup × min RSS RAM, 2D HV)
///   D5 · Formal Verification     — Vericoding (arXiv:2509.22908 Table 3) + TCB LOC + verified speed (3D HV)
///                                  + Disp 12-task kernel-verified pilot (`lib/bench/verify_pilot.disp`)
///   D6 · Change Locality         — Deferred (planned next; zero synthetic estimates)
///
/// Writes:
///   - `website/src/lib/status/lang-hypervolume.json` (summary, qualities, Pareto curves, per-task links for `/status`)
///   - `website/src/lib/status/status-numbers.json`   (full self-run tables + external snapshots for the Status ledger)

import { matchedResults, type NativeRun } from "../../scripts/native-measurements.js"
import { readFileSync, writeFileSync } from "node:fs"
import { dirname, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { gzipSync } from "node:zlib"
import { wasmEvalAvailable, wasmEvalBackend } from "../../src/eval/wasm-eval.js"
import { runDomain3Benchmarks, type Domain3BenchRow } from "../../evaluators/wasm-eval/flywheel/domain3-bench.js"
import type {
  BenchmarkTaskMeta,
  BenchmarkVariantRow,
  BenchmarkVariantsPayload,
  BenchmarkWinner,
  DispClbgRun,
  DispD3Run,
  DispD4Run,
  DispD5Theorem,
  DispNativeElfRun,
  DomainMeta,
  ExternalClbgSnapshotRow,
  ExternalD5SnapshotRow,
  ExternalPlbSnapshotRow,
  ExternalTfbSnapshotRow,
  FamilyId,
  HvLangRow,
  QualityDef,
  QualityId,
  QualityScore,
  StatusNumbersPayload,
  StatusSummaryPayload,
  TaskEntry,
} from "../src/lib/status/benchmarks.js"

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO = resolve(HERE, "..", "..")
const DISP_SELF_RUNS_PATH = resolve(HERE, "..", "src", "lib", "status", "disp-self-runs.json")
const OUT_SUMMARY_PATH = resolve(HERE, "..", "src", "lib", "status", "lang-hypervolume.json")
const OUT_NUMBERS_PATH = resolve(HERE, "..", "src", "lib", "status", "status-numbers.json")
const OUT_VARIANTS_PATH = resolve(HERE, "..", "src", "lib", "status", "benchmark-variants.json")

const DISP_GITHUB_BLOB = "https://github.com/libdither/disp/blob/main"
const TFB_GITHUB_TREE = "https://github.com/TechEmpower/FrameworkBenchmarks/tree/master/frameworks"
const TFB_GITHUB_DIR: Record<string, string> = {
  c: "C",
  cpp: "C++",
  zig: "Zig",
  rust: "Rust",
  go: "Go",
  csharp: "CSharp",
  java: "Java",
  kotlin: "Kotlin",
  ocaml: "OCaml",
  haskell: "Haskell",
  fsharp: "FSharp",
  swift: "Swift",
  dart: "Dart",
  nim: "Nim",
  crystal: "Crystal",
  d: "D",
  julia: "Julia",
  elixir: "Elixir",
  javascript: "JavaScript",
  typescript: "TypeScript",
  lua: "Lua",
  php: "PHP",
  perl: "Perl",
  python: "Python",
  ruby: "Ruby",
}

const CLBG_URL = "https://salsa.debian.org/benchmarksgame-team/benchmarksgame/-/raw/master/public/data/data.csv"
const CLBG_SITE = "https://benchmarksgame-team.pages.debian.net/benchmarksgame"
const TFB_URL = "https://www.techempower.com/benchmarks/results/round23/ph.json"
const TFB_WEB = "https://www.techempower.com/benchmarks/"
const PLB_BASE = "https://programming-language-benchmarks.vercel.app/problem"
const VERICODING_URL = "https://arxiv.org/pdf/2509.22908#page=9"

const REUSE_DISP_FLAG = process.argv.includes("--reuse-disp")

// ─── Exact Fixed-Box Dominated Hypervolume Primitives ────────────────────────

function normMinLog(v: number, lo: number, hi: number): number {
  if (!Number.isFinite(v) || v <= 0) return 0
  const l = Math.log10(lo)
  const h = Math.log10(hi)
  const x = Math.log10(Math.max(lo, v))
  return Math.max(0, Math.min(1, (h - x) / (h - l)))
}

function normMaxLog(v: number, lo: number, hi: number): number {
  if (!Number.isFinite(v) || v <= 0) return 0
  const l = Math.log10(lo)
  const h = Math.log10(hi)
  const x = Math.log10(Math.max(lo, v))
  return Math.max(0, Math.min(1, (x - l) / (h - l)))
}

function normMaxLin(v: number, lo: number, hi: number): number {
  if (!Number.isFinite(v)) return 0
  return Math.max(0, Math.min(1, (v - lo) / (hi - lo)))
}

/// Exact 2D dominated hypervolume over points in [0, 1]^2 (origin reference = (0, 0)).
function hv2d(pts: [number, number][]): number {
  if (pts.length === 0) return 0
  const sorted = [...pts].sort((a, b) => b[0] - a[0] || b[1] - a[1])
  let area = 0
  let maxY = 0
  for (let i = 0; i < sorted.length; i++) {
    const [x, y] = sorted[i]!
    if (y > maxY) {
      area += x * (y - maxY)
      maxY = y
    }
  }
  return area
}

/// Exact 3D dominated hypervolume over points in [0, 1]^3 via Z-slice integration.
function hv3d(pts: [number, number, number][]): number {
  if (pts.length === 0) return 0
  const sorted = [...pts].sort((a, b) => b[2] - a[2])
  const zs = Array.from(new Set(sorted.map(p => p[2]))).sort((a, b) => b - a)
  let vol = 0
  const active: [number, number][] = []
  let idx = 0
  for (let i = 0; i < zs.length; i++) {
    const zCur = zs[i]!
    const zNext = i + 1 < zs.length ? zs[i + 1]! : 0
    while (idx < sorted.length && sorted[idx]![2] >= zCur) {
      active.push([sorted[idx]![0], sorted[idx]![1]])
      idx++
    }
    vol += (zCur - zNext) * hv2d(active)
  }
  return vol
}

const rootPct = (hv: number, d: number): number => +(100 * Math.pow(Math.max(0, hv), 1 / d)).toFixed(1)
const geoMean = (xs: number[]): number => Math.exp(xs.reduce((s, x) => s + Math.log(Math.max(1e-9, x)), 0) / xs.length)

function paretoMin2d(pts: [number, number][]): [number, number][] {
  const sorted = [...pts].sort((a, b) => a[0] - b[0] || a[1] - b[1])
  const out: [number, number][] = []
  let bestY = Infinity
  for (const p of sorted) {
    if (p[1] < bestY - 1e-9) {
      out.push(p)
      bestY = p[1]
    }
  }
  return out
}

function paretoMinXMaxY(pts: [number, number][]): [number, number][] {
  const sorted = [...pts].sort((a, b) => a[0] - b[0] || b[1] - a[1])
  const out: [number, number][] = []
  let bestY = -Infinity
  for (const p of sorted) {
    if (p[1] > bestY + 1e-9) {
      out.push(p)
      bestY = p[1]
    }
  }
  return out
}

function fmtRps(rps: number): string {
  if (rps >= 1_000_000) return `${(rps / 1_000_000).toFixed(2)}M/s`
  if (rps >= 10_000) return `${Math.round(rps / 1000)}k/s`
  if (rps >= 1_000) return `${(rps / 1000).toFixed(1)}k/s`
  return `${Math.round(rps)}/s`
}

function fmtSec(sec: number): string {
  if (sec < 0.1) return `${(sec * 1000).toFixed(0)} ms`
  if (sec < 10) return `${sec.toFixed(2)} s`
  return `${sec.toFixed(1)} s`
}

function fmtMs(ms: number): string {
  if (ms < 10) return `${ms.toFixed(1)} ms`
  if (ms < 1000) return `${Math.round(ms)} ms`
  return `${(ms / 1000).toFixed(2)} s`
}

function fmtMb(mb: number): string {
  if (mb < 10) return `${mb.toFixed(1)} MB`
  return `${Math.round(mb)} MB`
}

function fmtLoc(loc: number): string {
  if (loc >= 1_000_000) return `${(loc / 1_000_000).toFixed(1)}M LOC`
  if (loc >= 1_000) return `${Math.round(loc / 1000)}k LOC`
  return `${loc} LOC`
}

// ─── Declarative Quality & Domain Registries ─────────────────────────────────

const QUALITIES: QualityDef[] = [
  {
    id: "balance",
    label: "Overall Balance",
    short: "Overall",
    question: "Which languages balance speed, memory, code size, web latency, and startup without collapsing on any one axis?",
    why: "Most languages win one benchmark by sacrificing another — fast C takes verbose unsafe code, short Python runs 30–100× slower, and provers rarely ship fast binaries. Overall Balance summarizes how close a language gets to the ideal corner across all measured execution trade-offs.",
    measures: "Mean 0–100 Fixed-Box Dominated Hypervolume across measured execution suites (higher = better across coupled dimensions).",
    coMeasured: "Each underlying benchmark co-measures 2–3 physical dimensions at once (e.g. Speed × Memory × Code Size) so you can't game one metric by blowing up another.",
    unitHint: "0–100 composite (higher = closer to ideal corner across trade-offs)",
    explainer:
      "Average of each language's Fixed-Box Dominated Hypervolume scores across its measured execution suites (Numeric, Web, Dynamic, Startup). Fixed reference bounds mean adding or removing a language never changes anyone else's score.",
    defaultPlot: "overall",
    feeds: "Mean of measured execution suites (Numeric, Web, Dynamic, Startup)",
  },
  {
    id: "speed",
    label: "Runtime Speed",
    short: "Speed",
    question: "Which languages run CPU-heavy loops, data structures, and parsers fastest?",
    why: "Disp's core bet is that you shouldn't have to rewrite clean specifications in C or Rust just to get native execution speed. We measure wall-clock slowdown against the fastest language on both tight numeric loops and pointer-heavy dynamic workloads.",
    measures: "Geometric mean slowdown vs. the fastest language per task (1.00× = fastest; lower is better).",
    coMeasured: "Those same benchmarks also co-measure Memory (14/14 tasks) and Code Size (10/14 Numeric tasks).",
    unitHint: "lower × = faster (1.00× = fastest language per task)",
    explainer:
      "Geometric mean slowdown relative to the fastest language on every measured task across Numeric loops (10 CLBG tasks) and Dynamic & parsing (4 PLB tasks). Normalized on a 1×–100× log scale to 0–100.",
    defaultPlot: "speed-all",
    feeds: "Numeric loops (10 CLBG tasks) + Dynamic & parsing (4 PLB tasks)",
    scopes: [
      {
        id: "all",
        label: "All (14)",
        domains: ["d1", "d3"],
        note: "Geometric mean across all measured Numeric + Dynamic tasks; some languages only appear in one corpus.",
      },
      {
        id: "d1",
        label: "Numeric (10)",
        domains: ["d1"],
        note: "CLBG 10 CPU/SIMD tasks — apples-to-apples across C, C++, Rust, Go, Java, Python, and Disp.",
      },
      {
        id: "d3",
        label: "Dynamic (4)",
        domains: ["d3"],
        note: "PLB 4 pointer/allocator/parser tasks (LRU, Merkle trees, Coroutine sieve, JSON) — includes Nim, Zig, Rust, Go, and Disp.",
      },
    ],
  },
  {
    id: "memory",
    label: "Memory Footprint",
    short: "Memory",
    question: "Which languages use the least working-set RAM under load and at idle?",
    why: "Garbage-collected and JIT runtimes often buy speed with 3–10× memory bloat, hurting cloud density and edge/embedded deployment. Disp aims for zero-GC, value-oriented memory layouts that stay lean without manual free().",
    measures: "Working-set RAM in MB and idle RSS. Only normalized scores add 16 MB for Numeric or 8 MB for Dynamic to reduce sensitivity to small processes.",
    coMeasured: "Co-measured alongside Runtime Speed (14 tasks), Code Size (10 Numeric tasks), and Cold Startup (1 task).",
    unitHint: "lower MB = leaner working-set RAM",
    explainer:
      "The MB readout uses the geometric mean of the leanest submissions. The score also accounts for idle RSS and uses offsets of 16 MB for Numeric and 8 MB for Dynamic.",
    defaultPlot: "d1-sm",
    feeds: "Numeric (10) + Dynamic (4) + Cold Startup RSS (1)",
    scopes: [
      {
        id: "all",
        label: "All (15)",
        domains: ["d1", "d3", "d4"],
        note: "Normalized memory efficiency across Numeric, Dynamic, and Startup RSS (ranked by 0–100 efficiency score).",
      },
      {
        id: "d1",
        label: "Numeric (10)",
        domains: ["d1"],
        note: "CLBG leanest working-set RAM across 10 numeric tasks.",
      },
      {
        id: "d3",
        label: "Dynamic (4)",
        domains: ["d3"],
        note: "PLB working-set RAM across LRU, Merkle trees, Coroutine sieve, and JSON.",
      },
      {
        id: "d4",
        label: "Idle RSS (1)",
        domains: ["d4"],
        note: "Minimum resident memory to start a fresh process and print hello world.",
      },
    ],
  },
  {
    id: "conciseness",
    label: "Code Size",
    short: "Code Size",
    question: "Which languages express the same algorithms in the smallest gzipped source?",
    why: "Disp exists to make complex systems small enough to hold in your head. Measuring gzipped source size on the exact same algorithms shows the real tax between short, readable specs and hand-tuned low-level code.",
    measures: "Geometric mean of the shortest passing gzipped source per task in bytes (100 B – 4,000 B log box; lower is better), alongside the fastest version's size.",
    coMeasured: "Measured on the same 10 Numeric CLBG benchmarks as Speed and Memory — see the Speed × Code Size trade-off plot.",
    unitHint: "lower B = shorter gzipped source (subline shows fastest version)",
    explainer:
      "Geometric mean of the most compact passing submission per CLBG task (gzipped source bytes, standard CLBG size metric). Subline shows the fastest submission's size so you can see the speed-vs-brevity tax.",
    defaultPlot: "d1-ss",
    feeds: "Numeric loops (10 CLBG tasks: shortest & fastest gzipped source)",
  },
  {
    id: "startup",
    label: "Cold Startup",
    short: "Startup",
    question: "Which languages start a fresh process fastest with the smallest idle footprint?",
    why: "CLI tools, serverless functions, and compiler passes feel sluggish if the runtime takes 50–300 ms just to boot. We track pure cold startup latency alongside minimal boot RAM.",
    measures: "Cold process startup time in milliseconds (0.5–500 ms log box) paired with minimal RSS memory (0.5–200 MB log box); lower is better.",
    coMeasured: "Measured on PLB 2025 helloworld, co-measuring Cold Startup time and Idle RSS Memory.",
    unitHint: "lower ms + lower idle MB",
    explainer:
      "2D Dominated Hypervolume on Programming Language Benchmarks 2025 helloworld: pure cold process startup time (0.5–500 ms log box) × minimal RSS memory (0.5–200 MB log box).",
    defaultPlot: "d4-start",
    feeds: "PLB 2025 helloworld (cold startup ms × idle RSS MB)",
  },
  {
    id: "web",
    label: "Web Throughput & Tail",
    short: "Web Tail",
    question: "Which languages sustain high concurrent HTTP throughput without tail-latency spikes?",
    why: "Real services care as much about worst-case tail latency (GC pauses, scheduler stalls) as peak throughput. Tracking throughput, average latency, and max tail together catches runtimes that look fast on average but spike under load.",
    measures: "Peak realistic HTTP throughput (req/s, higher is better) coupled with average and worst-case max tail latency (ms, lower is better) across JSON, Fortunes, and DB query tasks.",
    coMeasured: "Each TechEmpower Round 23 task co-measures Throughput, Avg Latency, and Max Tail Latency on realistic frameworks only.",
    unitHint: "higher req/s + lower max tail ms",
    explainer:
      "3D Dominated Hypervolume over realistic TechEmpower Round 23 web frameworks (json, fortune, db) balancing peak throughput (req/s), average latency, and worst-case max tail latency.",
    defaultPlot: "d2-web",
    feeds: "TechEmpower R23 realistic frameworks (json, fortune, db)",
  },
  {
    id: "trust",
    label: "Formal Proofs & Trust",
    short: "Proofs",
    question: "Which languages can machine-check functional correctness proofs with a tiny trusted kernel?",
    why: "Tests only catch bugs you think to test; Disp's 471-LOC verified kernel lets proofs guarantee behavior end-to-end. We measure automated spec reach alongside how small the trusted kernel is to audit.",
    measures: "Automated Vericoding spec pass rate (% of 12,504 specs, higher is better) coupled with auditable trusted kernel size (LOC, smaller is better) and verified runtime speed.",
    coMeasured: "Co-measures Spec Pass Rate, Trusted Kernel Size (LOC), and Verified Speed (T0–T3 languages have no formal verifier and score None).",
    unitHint: "higher spec reach % + smaller trusted kernel LOC",
    explainer:
      "Tier-4 formal verification hypervolume balancing automated Vericoding spec pass rate (12,504 specs), auditable trusted computing base size (TCB LOC), and verified execution speed. T0–T3 languages score 0.",
    defaultPlot: "d5-ver",
    feeds: "Vericoding Table 3 (12,504 specs) + audited kernel LOC + Disp 12-theorem pilot",
  },
]

// ─── Language Metadata Registry ──────────────────────────────────────────────

interface LangMeta {
  id: string
  label: string
  family: FamilyId
  tier: 0 | 1 | 2 | 3 | 4
  tierNote: string
  isDisp?: boolean
  isIdeal?: boolean
  clbgIds?: string[]
  tfbLangs?: string[]
  plbLangs?: string[]
}

const LANG_META: LangMeta[] = [
  { id: "c", label: "C (gcc/clang)", family: "systems", tier: 0, tierNote: "Manual memory, UB allowed", clbgIds: ["gcc", "clang"], tfbLangs: ["C"], plbLangs: ["c"] },
  { id: "cpp", label: "C++ (g++)", family: "systems", tier: 0, tierNote: "Manual/RAII memory, UB allowed", clbgIds: ["gpp"], tfbLangs: ["C++"], plbLangs: ["cpp"] },
  { id: "zig", label: "Zig", family: "systems", tier: 0, tierNote: "Manual memory, debug safety checks, comptime", tfbLangs: ["Zig"], plbLangs: ["zig"] },
  { id: "rust", label: "Rust", family: "systems", tier: 3, tierNote: "Ownership + data-race safe (unsafe entries audited as T0)", clbgIds: ["rust"], tfbLangs: ["Rust"], plbLangs: ["rust"] },
  { id: "go", label: "Go", family: "compiled-gc", tier: 2, tierNote: "Memory-safe GC, static types, goroutines", clbgIds: ["go"], tfbLangs: ["Go"], plbLangs: ["go"] },
  { id: "chapel", label: "Chapel", family: "systems", tier: 2, tierNote: "Memory-safe parallel/HPC static types", clbgIds: ["chapel"], plbLangs: ["chapel"] },
  { id: "csharp", label: "C# (.NET / AOT)", family: "compiled-gc", tier: 2, tierNote: "Memory-safe GC, static types, JIT + NativeAOT", clbgIds: ["csharpcore", "csharpaot"], tfbLangs: ["C#"], plbLangs: ["csharp"] },
  { id: "java", label: "Java (JVM/Graal)", family: "jit", tier: 2, tierNote: "Memory-safe GC, static types, HotSpot + Graal AOT", clbgIds: ["java", "graalvmaot"], tfbLangs: ["Java"], plbLangs: ["java"] },
  { id: "kotlin", label: "Kotlin", family: "jit", tier: 2, tierNote: "Memory-safe GC, null-safe static types (JVM/Native)", tfbLangs: ["Kotlin"], plbLangs: ["kotlin"] },
  { id: "ocaml", label: "OCaml", family: "functional", tier: 2, tierNote: "Memory-safe GC, ML static types + ADTs", clbgIds: ["ocaml"], tfbLangs: ["OCaml"], plbLangs: ["ocaml"] },
  { id: "haskell", label: "Haskell (GHC)", family: "functional", tier: 2, tierNote: "Memory-safe GC, pure static types + typeclasses", clbgIds: ["ghc"], tfbLangs: ["Haskell"], plbLangs: ["haskell"] },
  { id: "fsharp", label: "F# (.NET)", family: "functional", tier: 2, tierNote: "Memory-safe GC, ML static types on .NET", clbgIds: ["fsharpcore"], tfbLangs: ["F#"], plbLangs: ["fsharp"] },
  { id: "swift", label: "Swift", family: "compiled-gc", tier: 2, tierNote: "ARC memory-safe, static types", clbgIds: ["swift"], tfbLangs: ["Swift"], plbLangs: ["swift"] },
  { id: "dart", label: "Dart (AOT/JIT)", family: "compiled-gc", tier: 2, tierNote: "Memory-safe GC, sound null-safe static types", clbgIds: ["dartexe", "dartjit"], tfbLangs: ["Dart"], plbLangs: ["dart"] },
  { id: "nim", label: "Nim", family: "systems", tier: 2, tierNote: "ARC/ORC memory-safe compiled static types", tfbLangs: ["Nim"], plbLangs: ["nim"] },
  { id: "crystal", label: "Crystal", family: "compiled-gc", tier: 2, tierNote: "Memory-safe GC, Ruby-like static types (LLVM)", tfbLangs: ["Crystal"], plbLangs: ["crystal"] },
  { id: "d", label: "D (LDC)", family: "systems", tier: 1, tierNote: "Optional GC + @safe subset (manual/unsafe allowed)", tfbLangs: ["D"], plbLangs: ["d"] },
  { id: "ada", label: "Ada (GNAT)", family: "systems", tier: 2, tierNote: "Strong static bounds checks (SPARK subset reaches T4)", clbgIds: ["gnat"] },
  { id: "julia", label: "Julia", family: "jit", tier: 1, tierNote: "Memory-safe GC, dynamic dispatch + LLVM JIT", clbgIds: ["julia"], tfbLangs: ["Julia"], plbLangs: ["julia"] },
  { id: "lisp", label: "Common Lisp", family: "functional", tier: 1, tierNote: "Memory-safe GC, dynamic + optional type decls", clbgIds: ["sbcl"], plbLangs: ["lisp"] },
  { id: "racket", label: "Racket", family: "functional", tier: 1, tierNote: "Memory-safe GC, dynamic + hygienic macros", clbgIds: ["racket"], plbLangs: ["racket"] },
  { id: "elixir", label: "Elixir (BEAM)", family: "functional", tier: 1, tierNote: "Memory-safe isolated actors, preemptive BEAM", tfbLangs: ["Elixir"], plbLangs: ["elixir"] },
  { id: "erlang", label: "Erlang (BEAM)", family: "functional", tier: 1, tierNote: "Memory-safe isolated actors, fault-tolerant BEAM", clbgIds: ["erlang"], plbLangs: ["erlang"] },
  { id: "javascript", label: "JavaScript (V8)", family: "jit", tier: 1, tierNote: "Memory-safe GC, dynamic JS + V8/Bun JIT", clbgIds: ["node"], tfbLangs: ["JavaScript"], plbLangs: ["javascript"] },
  { id: "typescript", label: "TypeScript", family: "jit", tier: 1, tierNote: "Erased static types over JS/Deno/Bun runtime", tfbLangs: ["TypeScript"], plbLangs: ["typescript"] },
  { id: "lua", label: "Lua / LuaJIT", family: "scripting", tier: 1, tierNote: "Memory-safe GC, tiny embeddable interpreter/JIT", clbgIds: ["lua"], tfbLangs: ["Lua"], plbLangs: ["lua"] },
  { id: "php", label: "PHP", family: "scripting", tier: 1, tierNote: "Memory-safe, dynamic scripting + OPcache JIT", clbgIds: ["php"], tfbLangs: ["PHP"], plbLangs: ["php"] },
  { id: "perl", label: "Perl", family: "scripting", tier: 1, tierNote: "Memory-safe, dynamic scripting", clbgIds: ["perl"], tfbLangs: ["Perl"], plbLangs: ["perl"] },
  { id: "python", label: "Python 3", family: "scripting", tier: 1, tierNote: "Memory-safe GC, dynamic scripting", clbgIds: ["python3"], tfbLangs: ["Python"], plbLangs: ["python"] },
  { id: "ruby", label: "Ruby", family: "scripting", tier: 1, tierNote: "Memory-safe GC, dynamic scripting + YJIT", clbgIds: ["ruby"], tfbLangs: ["Ruby"], plbLangs: ["ruby"] },
  { id: "dafny", label: "Dafny (Z3)", family: "verified", tier: 4, tierNote: "SMT-verified language; 82.2% Vericoding pass rate, ~500k LOC Z3+Boogie TCB" },
  { id: "verus", label: "Verus (Rust+Z3)", family: "verified", tier: 4, tierNote: "Linear-ghost SMT verifier over Rust; native Rust speed, ~500k+ LOC Z3+rustc TCB" },
  { id: "lean4", label: "Lean 4", family: "verified", tier: 4, tierNote: "Dependent-type prover + C/LLVM compiler; ~6k LOC auditable C++ kernel" },
  { id: "disp-today", label: "Disp (today)", family: "disp", tier: 4, tierNote: "471-LOC Lean/Rocq-proved kernel + 12/12 proof pilot + checked-IO ELF64 Startup + 10/10 CLBG compiled from .disp (raw x86-64 surface DSL) to zero-libc ELF64, calibrated onto CLBG via same-workload / same-thread gcc -O3 -fopenmp C", isDisp: true, isIdeal: false },
  { id: "disp-ideal", label: "Disp (goal)", family: "disp", tier: 4, tierNote: "Unmeasured north-star goal: 471-LOC verified kernel + clean specs auto-compiling to native AOT matching/beating C and Rust", isDisp: true, isIdeal: true },
]

const langLabelById = new Map(LANG_META.map(m => [m.id, m.label]))
const langMetaById = new Map(LANG_META.map(m => [m.id, m]))

// ─── Self-Run Input Loader ───────────────────────────────────────────────────

interface DispSelfRunsFile {
  recordedAt: string
  note: string
  dispClbg: DispClbgRun[]
  dispD3: (Omit<DispD3Run, "dispSpecGzBytes" | "sourceFile"> & { dispSpecFile: string })[]
  dispD5Summary: { tcbLoc: number; verifSpeed: number | null; pilotFile: string; kernelFile: string }
  dispD5Pilot: DispD5Theorem[]
}

const selfRuns = JSON.parse(readFileSync(DISP_SELF_RUNS_PATH, "utf8")) as DispSelfRunsFile
const nativeRun = JSON.parse(readFileSync(resolve(HERE, "../static/benchmarks/native.json"), "utf8")) as NativeRun
const nativeRows = matchedResults(nativeRun)
const startup = nativeRows.find(r => r.key === "helloworld")!
const dispD4: DispD4Run[] = [{
  key: startup.key, mode: "x86-64 ELF64 (kernel-checked IO)",
  startupMs: startup.medianMs, minRamMb: startup.maxRssMb, elfBytes: startup.elfBytes,
  dispGzBytes: startup.dispGzBytes, sourceFile: startup.sourceFile,
  note: `Median of ${startup.reps} fresh processes, peak RSS from wait4. Checked hello world, compiled by scripts/disp.ts.`,
}]

// ─── Fetch Helpers ───────────────────────────────────────────────────────────

async function fetchText(url: string): Promise<string> {
  const res = await fetch(url, { headers: { "User-Agent": "disp-benchmark-builder/1.0" } })
  if (!res.ok) throw new Error(`HTTP ${res.status} fetching ${url}`)
  return res.text()
}

function parseUnitMs(s: string | null | undefined): number | null {
  if (!s) return null
  const m = s.trim().match(/^([\d.]+)\s*(us|µs|ms|s)$/i)
  if (!m) return null
  const v = Number(m[1])
  const u = m[2]!.toLowerCase()
  if (u === "us" || u === "µs") return v / 1000
  if (u === "s") return v * 1000
  return v
}

function parseUnitMb(s: string | null | undefined): number | null {
  if (!s) return null
  const m = s.trim().match(/^([\d.]+)\s*(kb|mb|gb|b)$/i)
  if (!m) return null
  const v = Number(m[1])
  const u = m[2]!.toLowerCase()
  if (u === "kb") return v / 1024
  if (u === "gb") return v * 1024
  if (u === "b") return v / (1024 * 1024)
  return v
}

// ─── D1: Debian Salsa CLBG multi-submission CSV ──────────────────────────────

const CLBG_TASKS: { key: string; name: string; summary: string }[] = [
  { key: "binarytrees", name: "binary-trees", summary: "Allocate, traverse, and free millions of binary tree nodes (allocator & GC stress)." },
  { key: "fannkuchredux", name: "fannkuch-redux", summary: "Indexed array prefix-reversals across all permutations (tight integer loops)." },
  { key: "fasta", name: "fasta", summary: "Generate and write weighted random DNA sequences (streaming I/O + PRNG)." },
  { key: "knucleotide", name: "k-nucleotide", summary: "Count DNA k-mer frequencies with hash tables over large byte streams." },
  { key: "mandelbrot", name: "mandelbrot", summary: "Compute a 16,000×16,000 Mandelbrot bitmap (floating-point + SIMD throughput)." },
  { key: "nbody", name: "n-body", summary: "50M-step symplectic N-body planetary orbit integration (double-precision FP)." },
  { key: "pidigits", name: "pidigits", summary: "Stream 10,000 digits of pi using arbitrary-precision integer arithmetic." },
  { key: "regexredux", name: "regex-redux", summary: "Match DNA patterns and apply substitutions over a 5 MB sequence." },
  { key: "revcomp", name: "reverse-complement", summary: "Read DNA sequences from stdin and output reverse-complement lines (memory bandwidth)." },
  { key: "spectralnorm", name: "spectral-norm", summary: "Eigenvalue approximation via dense matrix-vector products (FP loops + SIMD)." },
]
const CLBG_TASK_KEYS = new Set(CLBG_TASKS.map(t => t.key))

interface ClbgSub {
  task: string
  lang: string
  clbgLang: string
  progId: string
  elapsedSec: number
  memMb: number
  gzBytes: number
  isDisp?: boolean
  cellCol?: string
  nativeRun?: DispNativeElfRun
}

async function loadD1Clbg() {
  console.log("Fetching D1 CLBG data.csv...")
  const csv = await fetchText(CLBG_URL)
  const lines = csv.trim().split(/\r?\n/)
  const hdr = lines[0]!.split(",")
  const idx = (k: string) => hdr.indexOf(k)
  const iName = idx("name")
  const iLang = idx("lang")
  const iId = idx("id")
  const iN = idx("n")
  const iSize = idx("size(B)")
  const iMem = idx("mem(KB)")
  const iStatus = idx("status")
  const iElapsed = idx("elapsed-time(s)")

  const rawRows: { task: string; clbgLang: string; progId: string; n: number; gz: number; memMb: number; elapsed: number }[] = []
  const maxNByTask = new Map<string, number>()

  for (let i = 1; i < lines.length; i++) {
    const cols = lines[i]!.split(",")
    const task = cols[iName]?.trim() ?? ""
    if (!CLBG_TASK_KEYS.has(task)) continue
    const status = Number(cols[iStatus])
    const n = Number(cols[iN])
    const gz = Number(cols[iSize])
    const memRaw = Number(cols[iMem])
    const elapsed = Number(cols[iElapsed])
    const progId = (cols[iId] ?? "1").trim()
    if (status !== 0 || !Number.isFinite(n) || elapsed <= 0 || gz <= 0) continue
    const prevMax = maxNByTask.get(task) ?? 0
    if (n > prevMax) maxNByTask.set(task, n)
    // Debian Salsa `data.csv` labels this column `mem(KB)` but stores RSS bytes (e.g. 2351104 = 2.24 MB).
    const memMb = memRaw / (1024 * 1024)
    rawRows.push({ task, clbgLang: cols[iLang]!.trim(), progId, n, gz, memMb: Math.max(0.1, memMb), elapsed })
  }

  const clbgToCanonical = new Map<string, string>()
  for (const m of LANG_META) for (const cid of m.clbgIds ?? []) clbgToCanonical.set(cid, m.id)

  const subsByLangTask = new Map<string, Map<string, ClbgSub[]>>()
  const bestTimeByTask = new Map<string, number>()
  const bestMemByTask = new Map<string, number>()
  const nodeTimeByTask = new Map<string, number>()

  for (const r of rawRows) {
    if (r.n !== maxNByTask.get(r.task)) continue
    const curBest = bestTimeByTask.get(r.task) ?? Infinity
    if (r.elapsed < curBest) bestTimeByTask.set(r.task, r.elapsed)
    const curMem = bestMemByTask.get(r.task) ?? Infinity
    if (r.memMb < curMem) bestMemByTask.set(r.task, r.memMb)
    if (r.clbgLang === "node") {
      const curNode = nodeTimeByTask.get(r.task) ?? Infinity
      if (r.elapsed < curNode) nodeTimeByTask.set(r.task, r.elapsed)
    }
    const canon = clbgToCanonical.get(r.clbgLang)
    if (!canon) continue
    let byTask = subsByLangTask.get(canon)
    if (!byTask) {
      byTask = new Map()
      subsByLangTask.set(canon, byTask)
    }
    let arr = byTask.get(r.task)
    if (!arr) {
      arr = []
      byTask.set(r.task, arr)
    }
    arr.push({
      task: r.task,
      lang: canon,
      clbgLang: r.clbgLang,
      progId: r.progId,
      elapsedSec: r.elapsed,
      memMb: r.memMb,
      gzBytes: r.gz,
    })
  }

  const dispTodayMap = new Map<string, ClbgSub[]>()
  const dispIdealMap = new Map<string, ClbgSub[]>()
  const dispClbgEnriched: DispClbgRun[] = selfRuns.dispClbg.map(d => ({
    ...d,
    sourceFile: "evaluators/wasm-eval/flywheel/clbg-bench.ts",
  }))

  // Disp (today) in D1 CLBG: calibrated from real standalone zero-libc x86-64 ELF64 binaries
  // compiled from `.disp` (`raw` x86-64 surface DSL) using same-CPU same-workload /
  // same-thread `gcc -O3 -march=native -fopenmp` C baselines (`scripts/bench-x86-elf.ts --compare-c`).
  // Code size is the direct uncalibrated gzipped `.disp` source size.
  const nativeByKey = new Map(nativeRows.filter(r => r.isClbg).map(r => [r.key, r]))
  const cByTask = subsByLangTask.get("c")
  for (const t of CLBG_TASKS) {
    const nr = nativeByKey.get(t.key)
    const cSubs = cByTask?.get(t.key)
    if (!nr || nr.ratioVsC == null || !cSubs || cSubs.length === 0) continue
    const cFast = cSubs.reduce((a, b) => (a.elapsedSec <= b.elapsedSec ? a : b))
    const estSec = Math.max(0.01, cFast.elapsedSec * nr.ratioVsC)
    const rssRatio = nr.maxRssMb / Math.max(0.5, nr.cMaxRssMb ?? nr.maxRssMb)
    const estMemMb = Math.max(nr.maxRssMb, cFast.memMb * rssRatio)
    dispTodayMap.set(t.key, [
      {
        task: t.key,
        lang: "disp-today",
        clbgLang: "disp-native-elf",
        progId: nr.key,
        elapsedSec: estSec,
        memMb: estMemMb,
        gzBytes: nr.dispGzBytes,
        isDisp: true,
        nativeRun: nr,
      },
    ])
  }
  if (dispTodayMap.size === CLBG_TASKS.length) {
    subsByLangTask.set("disp-today", dispTodayMap)
  }

  // Disp (goal) models the unmeasured north-star target against corpus-best bounds.
  const GOAL_SPEC_GZ_B = 250
  for (const t of CLBG_TASKS) {
    const goalSec = bestTimeByTask.get(t.key) ?? 1.0
    const goalMem = bestMemByTask.get(t.key) ?? 16
    dispIdealMap.set(t.key, [
      { task: t.key, lang: "disp-ideal", clbgLang: "disp-goal", progId: "goal", elapsedSec: goalSec, memMb: goalMem, gzBytes: GOAL_SPEC_GZ_B, isDisp: true },
    ])
  }
  subsByLangTask.set("disp-ideal", dispIdealMap)

  // Offsets stabilize normalized scores only. Physical axes and readouts use actual MB.
  const D1_MEM_FLOOR = 16
  const D1_MEM_MAX = 1600
  const D1_GZ_MIN = 100
  const D1_GZ_MAX = 4000

  const externalSnapshot: ExternalClbgSnapshotRow[] = []

  function scoreLangD1(langId: string) {
    const byTask = subsByLangTask.get(langId)
    if (!byTask || byTask.size < CLBG_TASKS.length) return null

    const taskHvs: number[] = []
    const taskHv1pts: number[] = []
    let totalSubs = 0
    const fastestSpeeds: number[] = []
    const compactGzs: number[] = []
    const fastestGzs: number[] = []
    const leanestMems: number[] = []
    const fastestMems: number[] = []
    const taskEntries: Record<string, TaskEntry> = {}
    const speedRatios: number[] = []
    const memNorms: number[] = []

    for (const t of CLBG_TASKS) {
      const subs = byTask.get(t.key)!
      totalSubs += subs.length
      const tBest = bestTimeByTask.get(t.key)!
      const pts3: [number, number, number][] = subs.map(s => [
        normMinLog(s.elapsedSec, tBest, tBest * 100),
        normMinLog(s.memMb + D1_MEM_FLOOR, D1_MEM_FLOOR, D1_MEM_MAX),
        normMinLog(s.gzBytes, D1_GZ_MIN, D1_GZ_MAX),
      ])
      const taskHv = rootPct(hv3d(pts3), 3)
      taskHvs.push(taskHv)

      const fastest = subs.reduce((a, b) => (a.elapsedSec <= b.elapsedSec ? a : b))
      const compact = subs.reduce((a, b) => (a.gzBytes < b.gzBytes || (a.gzBytes === b.gzBytes && a.elapsedSec < b.elapsedSec) ? a : b))
      const leanestMem = Math.min(...subs.map(s => s.memMb))

      const pt1: [number, number, number] = [
        normMinLog(fastest.elapsedSec, tBest, tBest * 100),
        normMinLog(fastest.memMb + D1_MEM_FLOOR, D1_MEM_FLOOR, D1_MEM_MAX),
        normMinLog(fastest.gzBytes, D1_GZ_MIN, D1_GZ_MAX),
      ]
      taskHv1pts.push(rootPct(hv3d([pt1]), 3))

      const ratio = Math.max(1.0, fastest.elapsedSec / tBest)
      fastestSpeeds.push(ratio)
      speedRatios.push(ratio)
      fastestGzs.push(fastest.gzBytes)
      fastestMems.push(fastest.memMb)
      compactGzs.push(compact.gzBytes)
      leanestMems.push(leanestMem)
      memNorms.push(normMinLog(leanestMem + D1_MEM_FLOOR, D1_MEM_FLOOR, D1_MEM_MAX) * 100)

      const taskUrl = `${CLBG_SITE}/performance/${t.key}.html`
      if (fastest.nativeRun) {
        const nr = fastest.nativeRun
        taskEntries[`d1:${t.key}`] = {
          benchmarkId: `d1:${t.key}`,
          hv: taskHv,
          primaryVal: +fastest.elapsedSec.toFixed(3),
          primaryDisplay: fmtSec(fastest.elapsedSec),
          secondaryDisplay: `${fmtMb(fastest.memMb)} · ${fastest.gzBytes} B`,
          speedRatio: +ratio.toFixed(2),
          memMb: +fastest.memMb.toFixed(1),
          gzBytes: fastest.gzBytes,
          calibrated: true,
          variant: `Native ELF64 (${nr.ratioVsC!.toFixed(2)}× vs matched C -O3 -fopenmp)`,
          provenance: {
            kind: "local",
            label: "Native timings",
            cellId: `disp-native-elf:${nr.key}:medianMs`,
            sourceFile: nr.sourceFile,
          },
          compactGzBytes: compact.gzBytes,
        }
      } else if (fastest.isDisp) {
        taskEntries[`d1:${t.key}`] = {
          benchmarkId: `d1:${t.key}`,
          hv: taskHv,
          primaryVal: +fastest.elapsedSec.toFixed(3),
          primaryDisplay: fmtSec(fastest.elapsedSec),
          secondaryDisplay: `${fmtMb(fastest.memMb)} · ~${fastest.gzBytes} B target`,
          speedRatio: +ratio.toFixed(2),
          memMb: +fastest.memMb.toFixed(1),
          gzBytes: fastest.gzBytes,
          variant: "Goal target (native AOT from clean spec)",
          provenance: {
            kind: "local",
            label: "Reference bounds",
            cellId: "bounds-ref:d1",
          },
          compactGzBytes: compact.gzBytes,
        }
      } else {
        const fastestUrl = `${CLBG_SITE}/program/${t.key}-${fastest.clbgLang}-${fastest.progId}.html`
        const compactUrl = `${CLBG_SITE}/program/${t.key}-${compact.clbgLang}-${compact.progId}.html`
        taskEntries[`d1:${t.key}`] = {
          benchmarkId: `d1:${t.key}`,
          hv: taskHv,
          primaryVal: +fastest.elapsedSec.toFixed(3),
          primaryDisplay: fmtSec(fastest.elapsedSec),
          secondaryDisplay: `${fmtMb(fastest.memMb)} · ${fastest.gzBytes} B`,
          speedRatio: +ratio.toFixed(2),
          memMb: +fastest.memMb.toFixed(1),
          gzBytes: fastest.gzBytes,
          variant: `${fastest.clbgLang} #${fastest.progId}`,
          provenance: {
            kind: "external",
            label: `CLBG ${fastest.clbgLang} #${fastest.progId}`,
            url: fastestUrl,
          },
          compactProvenance: {
            kind: "external",
            label: `CLBG ${compact.clbgLang} #${compact.progId}`,
            url: compactUrl,
          },
          compactGzBytes: compact.gzBytes,
        }
        externalSnapshot.push({
          task: t.key,
          langId,
          langLabel: langLabelById.get(langId) ?? langId,
          clbgLang: fastest.clbgLang,
          fastestId: fastest.progId,
          fastestSec: +fastest.elapsedSec.toFixed(3),
          fastestMemMb: +fastest.memMb.toFixed(1),
          fastestGzBytes: fastest.gzBytes,
          fastestUrl,
          compactId: compact.progId,
          compactSec: +compact.elapsedSec.toFixed(3),
          compactGzBytes: compact.gzBytes,
          compactUrl,
          subsCount: subs.length,
        })
      }
    }

    const lambdas = [0, 0.06, 0.12, 0.2, 0.3, 0.42, 0.55, 0.68, 0.8, 0.9, 0.96, 1]
    const rawSS: [number, number][] = []
    const rawSM: [number, number][] = []
    for (const lam of lambdas) {
      const ssGzs: number[] = []
      const ssSpds: number[] = []
      const smMems: number[] = []
      const smSpds: number[] = []
      for (const t of CLBG_TASKS) {
        const subs = byTask.get(t.key)!
        const tBest = bestTimeByTask.get(t.key)!
        let bestSS = subs[0]!
        let bestSSObj = Infinity
        let bestSM = subs[0]!
        let bestSMObj = Infinity
        for (const s of subs) {
          const lt = Math.log10(Math.max(1, s.elapsedSec / tBest))
          const lg = Math.log10(Math.max(100, s.gzBytes) / 100)
          const lm = Math.log10(Math.max(D1_MEM_FLOOR, s.memMb + D1_MEM_FLOOR) / D1_MEM_FLOOR)
          const objSS = lam * lt + (1 - lam) * lg * 1.4
          if (objSS < bestSSObj) {
            bestSSObj = objSS
            bestSS = s
          }
          const objSM = lam * lt + (1 - lam) * lm * 1.2
          if (objSM < bestSMObj) {
            bestSMObj = objSM
            bestSM = s
          }
        }
        ssGzs.push(bestSS.gzBytes)
        ssSpds.push(Math.max(1.0, bestSS.elapsedSec / tBest))
        smMems.push(bestSM.memMb)
        smSpds.push(Math.max(1.0, bestSM.elapsedSec / tBest))
      }
      rawSS.push([Math.round(geoMean(ssGzs)), +geoMean(ssSpds).toFixed(2)])
      rawSM.push([+geoMean(smMems).toFixed(1), +geoMean(smSpds).toFixed(2)])
    }

    const frontierSS = paretoMin2d(rawSS)
    const frontierSM = paretoMin2d(rawSM)
    const mean = (xs: number[]) => +(xs.reduce((a, b) => a + b, 0) / xs.length).toFixed(1)

    return {
      stats: {
        hv: mean(taskHvs),
        hv1pt: mean(taskHv1pts),
        subs: totalSubs,
        fastestSpeed: +geoMean(fastestSpeeds).toFixed(2),
        compactGz: Math.round(geoMean(compactGzs)),
        fastestGz: Math.round(geoMean(fastestGzs)),
        leanestMemMb: +geoMean(leanestMems).toFixed(1),
        geoMemMb: +geoMean(fastestMems).toFixed(1),
        frontierSS,
        frontierSM,
      },
      taskEntries,
      speedRatios,
      memNorm: mean(memNorms),
    }
  }

  // Build full per-benchmark variant list & category winners (excluding unmeasured disp-ideal).
  const variantsByBenchmark: Record<string, BenchmarkVariantRow[]> = {}
  const winnersByTask = new Map<string, BenchmarkWinner[]>()
  const langCountByTask = new Map<string, number>()

  for (const t of CLBG_TASKS) {
    const tBest = bestTimeByTask.get(t.key) ?? 1.0
    const rows: BenchmarkVariantRow[] = []
    const seenLangs = new Set<string>()
    for (const [langId, byTask] of subsByLangTask.entries()) {
      if (langId === "disp-ideal") continue
      const meta = langMetaById.get(langId)
      const subs = byTask.get(t.key)
      if (!meta || !subs || subs.length === 0) continue
      seenLangs.add(langId)
      const bestSub = subs.reduce((a, b) => (a.elapsedSec <= b.elapsedSec ? a : b))
      for (const s of subs) {
        const pt: [number, number, number] = [
          normMinLog(s.elapsedSec, tBest, tBest * 100),
          normMinLog(s.memMb + D1_MEM_FLOOR, D1_MEM_FLOOR, D1_MEM_MAX),
          normMinLog(s.gzBytes, D1_GZ_MIN, D1_GZ_MAX),
        ]
        const hv = rootPct(hv3d([pt]), 3)
        const ratio = Math.max(1.0, s.elapsedSec / tBest)
        const isNative = Boolean(s.nativeRun)
        rows.push({
          id: `${langId}:${s.clbgLang}:${s.progId}`,
          langId,
          langLabel: meta.label,
          family: meta.family,
          tier: meta.tier,
          ...(meta.isDisp ? { isDisp: true } : {}),
          ...(s === bestSub ? { isBestForLang: true } : {}),
          variant: isNative ? `Native ELF64 (${s.nativeRun!.ratioVsC!.toFixed(2)}× vs C)` : `${s.clbgLang} #${s.progId}`,
          ...(isNative ? { calibrated: true } : {}),
          elapsedSec: +s.elapsedSec.toFixed(3),
          memMb: +s.memMb.toFixed(1),
          gzBytes: s.gzBytes,
          speedRatio: +ratio.toFixed(2),
          hv,
          codeUrl: isNative
            ? `${DISP_GITHUB_BLOB}/${s.nativeRun!.sourceFile}`
            : `${CLBG_SITE}/program/${t.key}-${s.clbgLang}-${s.progId}.html`,
          ...(isNative ? { sourceFile: s.nativeRun!.sourceFile } : {}),
          provenance: isNative
            ? {
                kind: "local",
                label: "Native timings",
                cellId: `disp-native-elf:${s.nativeRun!.key}:medianMs`,
                sourceFile: s.nativeRun!.sourceFile,
              }
            : {
                kind: "external",
                label: `${s.clbgLang} #${s.progId}`,
                url: `${CLBG_SITE}/program/${t.key}-${s.clbgLang}-${s.progId}.html`,
              },
        })
      }
    }
    rows.sort((a, b) => (a.elapsedSec ?? Infinity) - (b.elapsedSec ?? Infinity))
    variantsByBenchmark[`d1:${t.key}`] = rows
    langCountByTask.set(t.key, seenLangs.size)

    const measured = rows.filter(r => !r.calibrated)
    const winPool = measured.length > 0 ? measured : rows
    const fastest = winPool.reduce((a, b) => ((a.elapsedSec ?? Infinity) <= (b.elapsedSec ?? Infinity) ? a : b))
    const leanest = winPool.reduce((a, b) => ((a.memMb ?? Infinity) <= (b.memMb ?? Infinity) ? a : b))
    const shortest = winPool.reduce((a, b) => ((a.gzBytes ?? Infinity) <= (b.gzBytes ?? Infinity) ? a : b))
    winnersByTask.set(t.key, [
      { category: "Fastest", langId: fastest.langId, langLabel: fastest.langLabel, valueDisplay: fmtSec(fastest.elapsedSec!), variant: fastest.variant },
      { category: "Leanest RAM", langId: leanest.langId, langLabel: leanest.langLabel, valueDisplay: fmtMb(leanest.memMb!), variant: leanest.variant },
      { category: "Shortest Code", langId: shortest.langId, langLabel: shortest.langLabel, valueDisplay: `${shortest.gzBytes} B`, variant: shortest.variant },
    ])
  }

  const taskMetas: BenchmarkTaskMeta[] = CLBG_TASKS.map(t => ({
    id: `d1:${t.key}`,
    domain: "d1",
    key: t.key,
    name: t.name,
    summary: t.summary,
    qualities: ["balance", "speed", "memory", "conciseness"],
    measuredDims: ["Speed", "Memory", "Code Size"],
    externalUrl: `${CLBG_SITE}/performance/${t.key}.html`,
    baselineLabel: `Best: ${fmtSec(bestTimeByTask.get(t.key) ?? 0)}`,
    primaryMetric: { key: "elapsedSec", label: "Wall Time", unit: "s", lowerBetter: true },
    winners: winnersByTask.get(t.key) ?? [],
    variantCount: variantsByBenchmark[`d1:${t.key}`]?.length ?? 0,
    langCount: langCountByTask.get(t.key) ?? 0,
  }))

  return {
    scoreLangD1,
    bestTimeByTask: Object.fromEntries(CLBG_TASKS.map(t => [t.key, +(bestTimeByTask.get(t.key) ?? 0).toFixed(3)])),
    dispClbgDetail: dispClbgEnriched,
    taskMetas,
    externalSnapshot,
    variantsByBenchmark,
  }
}

// ─── D2: TechEmpower Round 23 `ph.json` (approach == "realistic") ────────────

const TFB_TASKS: { key: "json" | "fortune" | "db"; name: string; summary: string }[] = [
  { key: "json", name: "TFB JSON Serialization", summary: "Serialize a tiny JSON payload over high-concurrency HTTP (router + JSON overhead)." },
  { key: "fortune", name: "TFB Fortunes", summary: "Query DB rows, sort in-memory, HTML-escape, and render server templates (full web stack)." },
  { key: "db", name: "TFB Single DB Query", summary: "Fetch one random row from PostgreSQL/MySQL and return JSON under heavy concurrency." },
]

interface TfbEntry {
  framework: string
  lang: string
  task: string
  rps: number
  latAvgMs: number
  latMaxMs: number
}

async function loadD2TechEmpower() {
  console.log("Fetching D2 TechEmpower R23 ph.json...")
  const raw = JSON.parse(await fetchText(TFB_URL)) as {
    duration?: number
    testMetadata: { name: string; project_name?: string; language?: string; approach?: string }[]
    rawData: Record<
      string,
      Record<
        string,
        {
          totalRequests?: number
          latencyAvg?: string
          latencyMax?: string
          startTime?: number
          endTime?: number
        }[]
      >
    >
  }

  const tfbToCanonical = new Map<string, string>()
  for (const m of LANG_META) for (const tl of m.tfbLangs ?? []) tfbToCanonical.set(tl.toLowerCase(), m.id)

  const realisticLang = new Map<string, string>()
  const fwProjectName = new Map<string, string>()
  for (const meta of raw.testMetadata ?? []) {
    if ((meta.approach ?? "").toLowerCase() !== "realistic") continue
    const canon = tfbToCanonical.get((meta.language ?? "").toLowerCase())
    if (canon) {
      realisticLang.set(meta.name, canon)
      if (meta.project_name) fwProjectName.set(meta.name, meta.project_name)
    }
  }

  const entriesByLangTask = new Map<string, Map<string, TfbEntry[]>>()
  const bestRpsByTask = new Map<string, number>()

  for (const t of TFB_TASKS) {
    const taskMap = raw.rawData?.[t.key] ?? {}
    for (const [fw, runs] of Object.entries(taskMap)) {
      const canon = realisticLang.get(fw)
      if (!canon || !Array.isArray(runs) || runs.length === 0) continue
      let best: TfbEntry | null = null
      for (const r of runs) {
        const reqs = Number(r.totalRequests ?? 0)
        const dur = r.startTime && r.endTime && r.endTime > r.startTime ? r.endTime - r.startTime : raw.duration ?? 15
        if (reqs <= 0 || dur <= 0) continue
        const rps = reqs / dur
        const avg = parseUnitMs(r.latencyAvg)
        const max = parseUnitMs(r.latencyMax)
        if (avg == null || max == null || avg <= 0 || max <= 0) continue
        if (!best || rps > best.rps) {
          best = { framework: fw, lang: canon, task: t.key, rps, latAvgMs: avg, latMaxMs: max }
        }
      }
      if (!best) continue
      const curBest = bestRpsByTask.get(t.key) ?? 0
      if (best.rps > curBest) bestRpsByTask.set(t.key, best.rps)
      let byTask = entriesByLangTask.get(canon)
      if (!byTask) {
        byTask = new Map()
        entriesByLangTask.set(canon, byTask)
      }
      let arr = byTask.get(t.key)
      if (!arr) {
        arr = []
        byTask.set(t.key, arr)
      }
      arr.push(best)
    }
  }

  const externalSnapshot: ExternalTfbSnapshotRow[] = []

  function scoreLangD2(langId: string) {
    if (langId === "disp-ideal") {
      // Disp (goal): unmeasured north-star target — zero-alloc native HTTP matching top realistic RPS with tight tail latency
      const taskHvs: number[] = []
      const taskEntries: Record<string, TaskEntry> = {}
      const goalAvgMs = 0.25
      const goalMaxMs = 2.0
      for (const t of TFB_TASKS) {
        const rBest = bestRpsByTask.get(t.key) ?? 1_000_000
        const taskHv = rootPct(
          hv3d([[normMaxLog(rBest, rBest * 0.005, rBest), normMinLog(goalAvgMs, 0.2, 100), normMinLog(goalMaxMs, 1.0, 500)]]),
          3,
        )
        taskHvs.push(taskHv)
        taskEntries[`d2:${t.key}`] = {
          benchmarkId: `d2:${t.key}`,
          hv: taskHv,
          primaryVal: Math.round(rBest),
          primaryDisplay: `${fmtRps(rBest)} goal`,
          secondaryDisplay: `${goalAvgMs} ms avg · ${goalMaxMs} ms max · zero-alloc native HTTP target`,
          latAvgMs: goalAvgMs,
          latMaxMs: goalMaxMs,
          variant: "Goal target (unmeasured)",
          provenance: {
            kind: "local",
            label: "Reference bounds",
            cellId: "bounds-ref:d2",
          },
        }
      }
      const fortuneRps = Math.round(bestRpsByTask.get("fortune") ?? 1_300_000)
      return {
        stats: {
          hv: +(taskHvs.reduce((a, b) => a + b, 0) / taskHvs.length).toFixed(1),
          tasksCovered: taskHvs.length,
          fws: 1,
          bestFortuneFw: "disp-http (goal)",
          fortuneRps,
          fortuneBestTailMs: goalMaxMs,
          frontierWeb: [[goalMaxMs, fortuneRps]] as [number, number][],
        },
        taskEntries,
      }
    }
    const byTask = entriesByLangTask.get(langId)
    if (!byTask || byTask.size === 0) return null

    const taskHvs: number[] = []
    const fwSet = new Set<string>()
    const taskEntries: Record<string, TaskEntry> = {}

    for (const t of TFB_TASKS) {
      const arr = byTask.get(t.key)
      if (!arr || arr.length === 0) continue
      for (const e of arr) fwSet.add(e.framework)
      const rBest = bestRpsByTask.get(t.key) ?? 1_000_000
      const pts3: [number, number, number][] = arr.map(e => [
        normMaxLog(e.rps, rBest * 0.005, rBest),
        normMinLog(e.latAvgMs, 0.2, 100),
        normMinLog(e.latMaxMs, 1.0, 500),
      ])
      const taskHv = rootPct(hv3d(pts3), 3)
      taskHvs.push(taskHv)

      const best = arr.reduce((a, b) => (a.rps >= b.rps ? a : b))
      const taskUrl = `${TFB_WEB}#section=data-r23&test=${t.key}`
      taskEntries[`d2:${t.key}`] = {
        benchmarkId: `d2:${t.key}`,
        hv: taskHv,
        primaryVal: Math.round(best.rps),
        primaryDisplay: fmtRps(best.rps),
        secondaryDisplay: `${best.latAvgMs.toFixed(1)} ms avg · ${best.latMaxMs.toFixed(1)} ms max · ${best.framework}`,
        latAvgMs: +best.latAvgMs.toFixed(1),
        latMaxMs: +best.latMaxMs.toFixed(1),
        variant: best.framework,
        provenance: {
          kind: "external",
          label: `TFB R23 · ${best.framework}`,
          url: taskUrl,
          taskUrl,
        },
      }
      externalSnapshot.push({
        task: t.key,
        langId,
        langLabel: langLabelById.get(langId) ?? langId,
        framework: best.framework,
        rps: Math.round(best.rps),
        latAvgMs: +best.latAvgMs.toFixed(2),
        latMaxMs: +best.latMaxMs.toFixed(2),
        taskUrl,
      })
    }

    const fortunes = byTask.get("fortune") ?? []
    let bestFortune: TfbEntry | null = null
    for (const e of fortunes) if (!bestFortune || e.rps > bestFortune.rps) bestFortune = e
    const frontierWeb = paretoMinXMaxY(fortunes.map(e => [+e.latMaxMs.toFixed(2), Math.round(e.rps)]))

    return {
      stats: {
        hv: +(taskHvs.reduce((a, b) => a + b, 0) / taskHvs.length).toFixed(1),
        tasksCovered: taskHvs.length,
        fws: fwSet.size,
        bestFortuneFw: bestFortune?.framework ?? null,
        fortuneRps: bestFortune ? Math.round(bestFortune.rps) : 0,
        fortuneBestTailMs: frontierWeb.length > 0 ? frontierWeb[0]![0] : null,
        frontierWeb,
      },
      taskEntries,
    }
  }

  const variantsByBenchmark: Record<string, BenchmarkVariantRow[]> = {}
  const winnersByTask = new Map<string, BenchmarkWinner[]>()
  const langCountByTask = new Map<string, number>()

  for (const t of TFB_TASKS) {
    const rBest = bestRpsByTask.get(t.key) ?? 1_000_000
    const taskUrl = `${TFB_WEB}#section=data-r23&test=${t.key}`
    const rows: BenchmarkVariantRow[] = []
    const seenLangs = new Set<string>()
    for (const [langId, byTask] of entriesByLangTask.entries()) {
      const meta = langMetaById.get(langId)
      const arr = byTask.get(t.key)
      if (!meta || !arr || arr.length === 0) continue
      seenLangs.add(langId)
      const bestFw = arr.reduce((a, b) => (a.rps >= b.rps ? a : b))
      for (const e of arr) {
        const pt: [number, number, number] = [
          normMaxLog(e.rps, rBest * 0.005, rBest),
          normMinLog(e.latAvgMs, 0.2, 100),
          normMinLog(e.latMaxMs, 1.0, 500),
        ]
        const hv = rootPct(hv3d([pt]), 3)
        const ghDir = TFB_GITHUB_DIR[langId]
        const proj = fwProjectName.get(e.framework) ?? e.framework.split("-")[0]
        const codeUrl = ghDir && proj ? `${TFB_GITHUB_TREE}/${encodeURIComponent(ghDir)}/${encodeURIComponent(proj)}` : taskUrl
        rows.push({
          id: `${langId}:${e.framework}`,
          langId,
          langLabel: meta.label,
          family: meta.family,
          tier: meta.tier,
          ...(e === bestFw ? { isBestForLang: true } : {}),
          variant: e.framework,
          rps: Math.round(e.rps),
          latAvgMs: +e.latAvgMs.toFixed(2),
          latMaxMs: +e.latMaxMs.toFixed(2),
          hv,
          codeUrl,
          provenance: {
            kind: "external",
            label: `TFB · ${e.framework}`,
            url: taskUrl,
            taskUrl,
          },
        })
      }
    }
    rows.sort((a, b) => (b.rps ?? 0) - (a.rps ?? 0))
    variantsByBenchmark[`d2:${t.key}`] = rows
    langCountByTask.set(t.key, seenLangs.size)

    if (rows.length > 0) {
      const topRps = rows[0]!
      // Tightest tail among frameworks achieving at least 25% of top RPS (avoids idle slow servers trivially winning low latency).
      const fastPool = rows.filter(r => (r.rps ?? 0) >= (topRps.rps ?? 1) * 0.25)
      const tightPool = fastPool.length > 0 ? fastPool : rows
      const tightTail = tightPool.reduce((a, b) => ((a.latMaxMs ?? Infinity) <= (b.latMaxMs ?? Infinity) ? a : b))
      winnersByTask.set(t.key, [
        { category: "Highest RPS", langId: topRps.langId, langLabel: topRps.langLabel, valueDisplay: fmtRps(topRps.rps!), variant: topRps.variant },
        { category: "Tightest Tail", langId: tightTail.langId, langLabel: tightTail.langLabel, valueDisplay: `${tightTail.latMaxMs!.toFixed(1)} ms`, variant: tightTail.variant },
      ])
    }
  }

  const taskMetas: BenchmarkTaskMeta[] = TFB_TASKS.map(t => ({
    id: `d2:${t.key}`,
    domain: "d2",
    key: t.key,
    name: t.name,
    summary: t.summary,
    qualities: ["balance", "web"],
    measuredDims: ["Web Throughput", "Avg Latency", "Max Tail"],
    externalUrl: `${TFB_WEB}#section=data-r23&test=${t.key}`,
    baselineLabel: `Best: ${fmtRps(bestRpsByTask.get(t.key) ?? 0)}`,
    primaryMetric: { key: "rps", label: "Throughput", unit: "req/s", lowerBetter: false },
    winners: winnersByTask.get(t.key) ?? [],
    variantCount: variantsByBenchmark[`d2:${t.key}`]?.length ?? 0,
    langCount: langCountByTask.get(t.key) ?? 0,
  }))

  return {
    scoreLangD2,
    bestRpsByTask: Object.fromEntries(TFB_TASKS.map(t => [t.key, Math.round(bestRpsByTask.get(t.key) ?? 0)])),
    realisticFrameworkCount: realisticLang.size,
    taskMetas,
    externalSnapshot,
    variantsByBenchmark,
  }
}

// ─── D3 & D4: Programming Language Benchmarks 2025 ───────────────────────────

interface PlbRow {
  lang: string
  code: string
  compiler: string
  url: string
  timeMs: number
  memMb: number
  safe: boolean
}

function parsePlbTable(html: string, tableIndex: number, fallbackUrl: string): PlbRow[] {
  const tables = html.match(/<table[\s\S]*?<\/table>/g) ?? []
  const tbl = tables[tableIndex]
  if (!tbl) return []
  const rows = tbl.match(/<tr[\s\S]*?<\/tr>/g) ?? []
  const out: PlbRow[] = []
  for (let i = 1; i < rows.length; i++) {
    const rawCells = rows[i]!.match(/<t[hd][\s\S]*?<\/t[hd]>/g) ?? []
    if (rawCells.length < 5) continue
    const hrefMatch = rawCells[1]!.match(/href="([^"]+)"/i)
    const rawHref = hrefMatch?.[1] ?? ""
    const url = rawHref.startsWith("http") ? rawHref : rawHref.startsWith("/") ? `https://programming-language-benchmarks.vercel.app${rawHref}` : fallbackUrl
    const cells = rawCells.map(c => c.replace(/<[^>]+>/g, " ").replace(/\s+/g, " ").trim())
    const lang = cells[0]!.toLowerCase()
    const code = cells[1]!
    const compiler = (cells[7] ?? "").trim()
    const timeMs = parseUnitMs(cells[2])
    const memMb = parseUnitMb(cells[4])
    if (timeMs == null || memMb == null || timeMs <= 0) continue
    const lower = code.toLowerCase()
    const safe = !lower.includes("unsafe") && !lower.includes("-ffi")
    out.push({ lang, code, compiler, url, timeMs, memMb, safe })
  }
  return out
}

const D3_SPECS: {
  key: "lru" | "merkletrees" | "coro" | "json_serde"
  slug: string
  name: string
  summary: string
  tableIdx: number
}[] = [
  { key: "lru", slug: "lru", name: "LRU Cache", summary: "O(1) hash-map + doubly-linked list cache under random LCG hits & evictions.", tableIdx: 1 },
  { key: "merkletrees", slug: "merkletrees", name: "Merkle Trees", summary: "Build, hash, and verify dynamic binary trees with mixed long-lived and transient lifetimes.", tableIdx: 0 },
  { key: "coro", slug: "coro-prime-sieve", name: "Coroutine Prime Sieve", summary: "McIlroy daisy-chained coroutine/generator filter pipeline producing prime numbers.", tableIdx: 0 },
  { key: "json_serde", slug: "json-serde", name: "JSON Parse & Serialize", summary: "Parse a structured JSON document into an AST and serialize it back to text.", tableIdx: 1 },
]

async function loadD3D4Plb() {
  console.log("Fetching D3/D4 PLB 2025 tables...")
  const plbToCanonical = new Map<string, string>()
  for (const m of LANG_META) for (const pl of m.plbLangs ?? []) plbToCanonical.set(pl.toLowerCase(), m.id)

  const d3ByTask = new Map<string, PlbRow[]>()
  const d3BestMs = new Map<string, number>()
  const d3BestMem = new Map<string, number>()
  const plbNodeMs: Record<string, number> = {}

  for (const spec of D3_SPECS) {
    const taskUrl = `${PLB_BASE}/${spec.slug}`
    const html = await fetchText(taskUrl)
    const rows = parsePlbTable(html, spec.tableIdx, taskUrl)
    d3ByTask.set(spec.key, rows)
    const minMs = Math.min(...rows.map(r => r.timeMs))
    d3BestMs.set(spec.key, minMs)
    d3BestMem.set(spec.key, Math.min(...rows.map(r => r.memMb)))
    const jsRows = rows.filter(r => r.lang === "javascript")
    if (jsRows.length > 0) plbNodeMs[spec.key] = Math.min(...jsRows.map(r => r.timeMs))
  }

  const dispSpecFiles: Record<Domain3BenchRow["key"], string> = {
    lru: "lib/lru.disp",
    merkletrees: "lib/merkle.disp",
    coro: "lib/sieve.disp",
    json_serde: "lib/json.disp",
  }

  let dispD3Base: (Domain3BenchRow & { dispSpecFile: string })[]
  if (!REUSE_DISP_FLAG && wasmEvalAvailable()) {
    console.log("Running live wasm-eval Domain 3 microbenchmarks (Cranelift + V8 Wasm)...")
    const sess = wasmEvalBackend.createSession()
    try {
      const liveRows = runDomain3Benchmarks(sess)
      dispD3Base = liveRows.map(r => ({
        ...r,
        dispSpecFile: dispSpecFiles[r.key],
      }))
      const updatedSelfRuns: DispSelfRunsFile = {
        ...selfRuns,
        recordedAt: new Date().toISOString(),
        dispD3: dispD3Base,
      }
      writeFileSync(DISP_SELF_RUNS_PATH, JSON.stringify(updatedSelfRuns, null, 2) + "\n")
    } finally {
      sess.dispose()
    }
  } else {
    console.log("Reusing recorded wasm-eval D3 microbenchmark timings from disp-self-runs.json...")
    dispD3Base = selfRuns.dispD3
  }

  const dispD3Detail: DispD3Run[] = dispD3Base.map(r => {
    const specRel = r.dispSpecFile ?? dispSpecFiles[r.key]
    const specGz = gzipSync(readFileSync(resolve(REPO, specRel)), { level: 9 }).length
    return {
      ...r,
      dispSpecFile: specRel,
      dispSpecGzBytes: specGz,
      sourceFile: "evaluators/wasm-eval/flywheel/domain3-bench.ts",
    }
  })

  const D3_MEM_FLOOR = 8
  const D3_MEM_MAX = 800
  const externalSnapshot: ExternalPlbSnapshotRow[] = []

  function scoreLangD3(langId: string, strictSafe: boolean) {
    // Disp (today) is intentionally NOT scored in D3 Dynamic: `domain3-bench.ts` runs
    // hand-built TypeScript Wasm-AST microbenchmarks on reduced inputs with no measured RSS.
    if (langId === "disp-today") return null
    if (langId === "disp-ideal") {
      const taskEntries: Record<string, TaskEntry> = {}
      const hvs: number[] = []
      const speedRatios: number[] = []
      const memNorms: number[] = []
      const memMbs: number[] = []

      for (const r of dispD3Detail) {
        const tBest = d3BestMs.get(r.key) ?? 100
        const useMs = tBest
        const useMb = d3BestMem.get(r.key) ?? 8
        const hv = rootPct(
          hv2d([[normMinLog(useMs, tBest, tBest * 100), normMinLog(useMb + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX)]]),
          2,
        )
        const ratio = 1.0
        speedRatios.push(ratio)
        memMbs.push(useMb)
        memNorms.push(normMinLog(useMb + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX) * 100)
        taskEntries[`d3:${r.key}`] = {
          benchmarkId: `d3:${r.key}`,
          hv,
          primaryVal: +useMs.toFixed(1),
          primaryDisplay: `${fmtMs(useMs)} goal`,
          secondaryDisplay: `${fmtMb(useMb)} · native AOT from ${r.dispSpecFile}`,
          speedRatio: ratio,
          memMb: +useMb.toFixed(1),
          variant: `Goal target (${r.dispSpecFile})`,
          safe: true,
          provenance: {
            kind: "local",
            label: "Reference bounds",
            cellId: "bounds-ref:d3",
            sourceFile: r.dispSpecFile,
          },
        }
        hvs.push(hv)
      }
      return {
        stats: {
          hv: +(hvs.reduce((a, b) => a + b, 0) / hvs.length).toFixed(1),
          tasksCovered: hvs.length,
          unsafePresent: false,
          geoMemMb: +geoMean(memMbs).toFixed(1),
        },
        taskEntries,
        speedRatios,
        memNorm: +(memNorms.reduce((a, b) => a + b, 0) / memNorms.length).toFixed(1),
      }
    }
    const taskEntries: Record<string, TaskEntry> = {}
    const hvs: number[] = []
    const speedRatios: number[] = []
    const memNorms: number[] = []
    const memMbs: number[] = []
    let unsafePresent = false

    for (const spec of D3_SPECS) {
      const taskUrl = `${PLB_BASE}/${spec.slug}`
      const allLangRows = (d3ByTask.get(spec.key) ?? []).filter(r => plbToCanonical.get(r.lang) === langId)
      if (allLangRows.some(r => !r.safe)) unsafePresent = true
      const rows = strictSafe ? allLangRows.filter(r => r.safe) : allLangRows
      if (rows.length === 0) continue
      const tBest = d3BestMs.get(spec.key)!
      const pts2: [number, number][] = rows.map(r => [
        normMinLog(r.timeMs, tBest, tBest * 100),
        normMinLog(r.memMb + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX),
      ])
      const hv = rootPct(hv2d(pts2), 2)
      const bestRow = rows.reduce((a, b) => (a.timeMs <= b.timeMs ? a : b))
      const leanMem = Math.min(...rows.map(r => r.memMb))
      const ratio = Math.max(1.0, bestRow.timeMs / tBest)
      speedRatios.push(ratio)
      memMbs.push(leanMem)
      memNorms.push(normMinLog(leanMem + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX) * 100)
      taskEntries[`d3:${spec.key}`] = {
        benchmarkId: `d3:${spec.key}`,
        hv,
        primaryVal: +bestRow.timeMs.toFixed(1),
        primaryDisplay: fmtMs(bestRow.timeMs),
        secondaryDisplay: `${fmtMb(bestRow.memMb)} · ${bestRow.code}${bestRow.safe ? "" : " (unsafe/FFI)"}`,
        speedRatio: +ratio.toFixed(2),
        memMb: +bestRow.memMb.toFixed(1),
        variant: bestRow.code,
        safe: bestRow.safe,
        provenance: {
          kind: "external",
          label: `PLB ${bestRow.code}`,
          url: bestRow.url,
          taskUrl,
        },
      }
      if (!strictSafe) {
        externalSnapshot.push({
          domain: "d3",
          task: spec.key,
          langId,
          langLabel: langLabelById.get(langId) ?? langId,
          code: bestRow.code,
          timeMs: +bestRow.timeMs.toFixed(1),
          memMb: +bestRow.memMb.toFixed(1),
          safe: bestRow.safe,
          url: bestRow.url,
        })
      }
      hvs.push(hv)
    }
    if (hvs.length === 0) return null
    return {
      stats: {
        hv: +(hvs.reduce((a, b) => a + b, 0) / hvs.length).toFixed(1),
        tasksCovered: hvs.length,
        unsafePresent,
        geoMemMb: +geoMean(memMbs).toFixed(1),
      },
      taskEntries,
      speedRatios,
      memNorm: +(memNorms.reduce((a, b) => a + b, 0) / memNorms.length).toFixed(1),
    }
  }

  // D4: Pure PLB 2025 helloworld (Cold Startup ms × Min RSS MB)
  const hwUrl = `${PLB_BASE}/helloworld`
  const hwHtml = await fetchText(hwUrl)
  const hwRows = parsePlbTable(hwHtml, 0, hwUrl)
  const hwBestMs = Math.min(...hwRows.map(r => r.timeMs))
  const D4_TIME_LO = 0.5
  const D4_TIME_HI = 500
  const D4_MEM_LO = 0.5
  const D4_MEM_HI = 200

  function scoreLangD4(langId: string) {
    if (langId === "disp-ideal") {
      // Disp (goal): unmeasured north-star target — minimal native AOT static binary matching fastest startup & RSS
      const goalMs = 0.5
      const goalMb = 0.6
      const hv = rootPct(hv2d([[normMinLog(goalMs, D4_TIME_LO, D4_TIME_HI), normMinLog(goalMb, D4_MEM_LO, D4_MEM_HI)]]), 2)
      const entry: TaskEntry = {
        benchmarkId: "d4:helloworld",
        hv,
        primaryVal: goalMs,
        primaryDisplay: `${fmtMs(goalMs)} goal`,
        secondaryDisplay: `${fmtMb(goalMb)} RSS · native AOT static binary target`,
        memMb: goalMb,
        variant: "Goal target (native AOT)",
        provenance: {
          kind: "local",
          label: "Reference bounds",
          cellId: "bounds-ref:d4",
        },
      }
      return {
        stats: { hv, startupMs: goalMs, minRamMb: goalMb },
        taskEntry: entry,
        memNorm: +(normMinLog(goalMb, D4_MEM_LO, D4_MEM_HI) * 100).toFixed(1),
      }
    }
    if (langId === "disp-today") {
      if (dispD4.length === 0) return null
      const pts: [number, number][] = dispD4.map(m => [
        normMinLog(m.startupMs, D4_TIME_LO, D4_TIME_HI),
        normMinLog(m.minRamMb, D4_MEM_LO, D4_MEM_HI),
      ])
      const hv = rootPct(hv2d(pts), 2)
      const best = dispD4.reduce((a, b) => (a.startupMs <= b.startupMs ? a : b))
      const entry: TaskEntry = {
        benchmarkId: "d4:helloworld",
        hv,
        primaryVal: best.startupMs,
        primaryDisplay: fmtMs(best.startupMs),
        secondaryDisplay: `${fmtMb(best.minRamMb)} RSS · ${best.mode}`,
        memMb: +best.minRamMb.toFixed(1),
        variant: best.mode,
        provenance: {
          kind: "local",
          label: "Startup timings",
          cellId: `disp-d4:${best.key}:startupMs`,
          sourceFile: best.sourceFile,
        },
      }
      return {
        stats: { hv, startupMs: best.startupMs, minRamMb: best.minRamMb },
        taskEntry: entry,
        memNorm: +(normMinLog(best.minRamMb, D4_MEM_LO, D4_MEM_HI) * 100).toFixed(1),
      }
    }
    const rows = hwRows.filter(r => plbToCanonical.get(r.lang) === langId)
    if (rows.length === 0) return null
    const pts: [number, number][] = rows.map(r => [
      normMinLog(r.timeMs, D4_TIME_LO, D4_TIME_HI),
      normMinLog(r.memMb, D4_MEM_LO, D4_MEM_HI),
    ])
    const hv = rootPct(hv2d(pts), 2)
    const fastest = rows.reduce((a, b) => (a.timeMs <= b.timeMs ? a : b))
    const leanest = rows.reduce((a, b) => (a.memMb <= b.memMb ? a : b))
    const entry: TaskEntry = {
      benchmarkId: "d4:helloworld",
      hv,
      primaryVal: +fastest.timeMs.toFixed(1),
      primaryDisplay: fmtMs(fastest.timeMs),
      secondaryDisplay: `${fmtMb(leanest.memMb)} RSS · ${fastest.code}`,
      memMb: +leanest.memMb.toFixed(1),
      variant: fastest.code,
      provenance: {
        kind: "external",
        label: `PLB ${fastest.code}`,
        url: fastest.url,
        taskUrl: hwUrl,
      },
    }
    externalSnapshot.push({
      domain: "d4",
      task: "helloworld",
      langId,
      langLabel: langLabelById.get(langId) ?? langId,
      code: fastest.code,
      timeMs: +fastest.timeMs.toFixed(1),
      memMb: +leanest.memMb.toFixed(1),
      safe: fastest.safe,
      url: fastest.url,
    })
    return {
      stats: {
        hv,
        startupMs: +fastest.timeMs.toFixed(1),
        minRamMb: +leanest.memMb.toFixed(1),
        code: fastest.code,
        url: fastest.url,
      },
      taskEntry: entry,
      memNorm: +(normMinLog(leanest.memMb, D4_MEM_LO, D4_MEM_HI) * 100).toFixed(1),
    }
  }

  const variantsByBenchmark: Record<string, BenchmarkVariantRow[]> = {}
  const winnersByTask = new Map<string, BenchmarkWinner[]>()
  const langCountByTask = new Map<string, number>()

  for (const spec of D3_SPECS) {
    const taskUrl = `${PLB_BASE}/${spec.slug}`
    const tBest = d3BestMs.get(spec.key) ?? 100
    const raw = d3ByTask.get(spec.key) ?? []
    const byLang = new Map<string, PlbRow[]>()
    for (const r of raw) {
      const langId = plbToCanonical.get(r.lang)
      if (!langId) continue
      const arr = byLang.get(langId) ?? []
      arr.push(r)
      byLang.set(langId, arr)
    }
    const rows: BenchmarkVariantRow[] = []
    for (const [langId, arr] of byLang.entries()) {
      const meta = langMetaById.get(langId)
      if (!meta) continue
      const bestRow = arr.reduce((a, b) => (a.timeMs <= b.timeMs ? a : b))
      for (let ri = 0; ri < arr.length; ri++) {
        const r = arr[ri]!
        const hv = rootPct(
          hv2d([[normMinLog(r.timeMs, tBest, tBest * 100), normMinLog(r.memMb + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX)]]),
          2,
        )
        const varLabel = r.compiler ? `${r.code} (${r.compiler})` : r.code
        rows.push({
          id: `${langId}:${r.code}:${r.compiler || ri}:${ri}`,
          langId,
          langLabel: meta.label,
          family: meta.family,
          tier: meta.tier,
          ...(r === bestRow ? { isBestForLang: true } : {}),
          variant: varLabel,
          safe: r.safe,
          timeMs: +r.timeMs.toFixed(1),
          memMb: +r.memMb.toFixed(1),
          speedRatio: +Math.max(1.0, r.timeMs / tBest).toFixed(2),
          hv,
          codeUrl: r.url,
          provenance: { kind: "external", label: `PLB ${r.code}`, url: r.url, taskUrl },
        })
      }
    }
    rows.sort((a, b) => (a.timeMs ?? Infinity) - (b.timeMs ?? Infinity))
    variantsByBenchmark[`d3:${spec.key}`] = rows
    langCountByTask.set(`d3:${spec.key}`, byLang.size)
    if (rows.length > 0) {
      const fastest = rows[0]!
      const leanest = rows.reduce((a, b) => ((a.memMb ?? Infinity) <= (b.memMb ?? Infinity) ? a : b))
      winnersByTask.set(`d3:${spec.key}`, [
        { category: "Fastest", langId: fastest.langId, langLabel: fastest.langLabel, valueDisplay: fmtMs(fastest.timeMs!), variant: fastest.variant },
        { category: "Leanest RAM", langId: leanest.langId, langLabel: leanest.langLabel, valueDisplay: fmtMb(leanest.memMb!), variant: leanest.variant },
      ])
    }
  }

  // D4: helloworld startup variants (PLB + Disp today)
  {
    const byLang = new Map<string, PlbRow[]>()
    for (const r of hwRows) {
      const langId = plbToCanonical.get(r.lang)
      if (!langId) continue
      const arr = byLang.get(langId) ?? []
      arr.push(r)
      byLang.set(langId, arr)
    }
    const rows: BenchmarkVariantRow[] = []
    for (const [langId, arr] of byLang.entries()) {
      const meta = langMetaById.get(langId)
      if (!meta) continue
      const bestRow = arr.reduce((a, b) => (a.timeMs <= b.timeMs ? a : b))
      for (let ri = 0; ri < arr.length; ri++) {
        const r = arr[ri]!
        const hv = rootPct(hv2d([[normMinLog(r.timeMs, D4_TIME_LO, D4_TIME_HI), normMinLog(r.memMb, D4_MEM_LO, D4_MEM_HI)]]), 2)
        const varLabel = r.compiler ? `${r.code} (${r.compiler})` : r.code
        rows.push({
          id: `${langId}:${r.code}:${r.compiler || ri}:${ri}`,
          langId,
          langLabel: meta.label,
          family: meta.family,
          tier: meta.tier,
          ...(r === bestRow ? { isBestForLang: true } : {}),
          variant: varLabel,
          safe: r.safe,
          timeMs: +r.timeMs.toFixed(2),
          memMb: +r.memMb.toFixed(2),
          speedRatio: +Math.max(1.0, r.timeMs / hwBestMs).toFixed(2),
          hv,
          codeUrl: r.url,
          provenance: { kind: "external", label: `PLB ${r.code}`, url: r.url, taskUrl: hwUrl },
        })
      }
    }
    for (const d4 of dispD4) {
      const meta = langMetaById.get("disp-today")!
      const hv = rootPct(hv2d([[normMinLog(d4.startupMs, D4_TIME_LO, D4_TIME_HI), normMinLog(d4.minRamMb, D4_MEM_LO, D4_MEM_HI)]]), 2)
      rows.push({
        id: `disp-today:${d4.key}`,
        langId: "disp-today",
        langLabel: meta.label,
        family: meta.family,
        tier: meta.tier,
        isDisp: true,
        isBestForLang: true,
        variant: d4.mode,
        safe: true,
        timeMs: +d4.startupMs.toFixed(2),
        memMb: +d4.minRamMb.toFixed(2),
        speedRatio: +Math.max(1.0, d4.startupMs / hwBestMs).toFixed(2),
        hv,
        codeUrl: `${DISP_GITHUB_BLOB}/${d4.sourceFile}`,
        sourceFile: d4.sourceFile,
        provenance: { kind: "local", label: "Startup timings", cellId: `disp-d4:${d4.key}:startupMs`, sourceFile: d4.sourceFile },
      })
    }
    rows.sort((a, b) => (a.timeMs ?? Infinity) - (b.timeMs ?? Infinity))
    variantsByBenchmark["d4:helloworld"] = rows
    langCountByTask.set("d4:helloworld", new Set(rows.map(r => r.langId)).size)
    if (rows.length > 0) {
      const fastest = rows[0]!
      const leanest = rows.reduce((a, b) => ((a.memMb ?? Infinity) <= (b.memMb ?? Infinity) ? a : b))
      winnersByTask.set("d4:helloworld", [
        { category: "Fastest", langId: fastest.langId, langLabel: fastest.langLabel, valueDisplay: fmtMs(fastest.timeMs!), variant: fastest.variant },
        { category: "Leanest RAM", langId: leanest.langId, langLabel: leanest.langLabel, valueDisplay: fmtMb(leanest.memMb!), variant: leanest.variant },
      ])
    }
  }

  const taskMetas: BenchmarkTaskMeta[] = [
    ...D3_SPECS.map(s => ({
      id: `d3:${s.key}`,
      domain: "d3" as const,
      key: s.key,
      name: s.name,
      summary: s.summary,
      qualities: ["balance", "speed", "memory"] as QualityId[],
      measuredDims: ["Speed", "Memory"],
      externalUrl: `${PLB_BASE}/${s.slug}`,
      baselineLabel: `Best: ${fmtMs(d3BestMs.get(s.key) ?? 0)}`,
      primaryMetric: { key: "ms", label: "Wall Time", unit: "ms", lowerBetter: true },
      winners: winnersByTask.get(`d3:${s.key}`) ?? [],
      variantCount: variantsByBenchmark[`d3:${s.key}`]?.length ?? 0,
      langCount: langCountByTask.get(`d3:${s.key}`) ?? 0,
    })),
    {
      id: "d4:helloworld",
      domain: "d4" as const,
      key: "helloworld",
      name: "Hello World Startup",
      summary: "Pure cold process startup latency and minimum resident set size (RSS).",
      qualities: ["balance", "startup", "memory"] as QualityId[],
      measuredDims: ["Cold Startup", "Idle RAM"],
      externalUrl: hwUrl,
      baselineLabel: `Best: ${fmtMs(hwBestMs)}`,
      primaryMetric: { key: "startupMs", label: "Cold Startup", unit: "ms", lowerBetter: true },
      winners: winnersByTask.get("d4:helloworld") ?? [],
      variantCount: variantsByBenchmark["d4:helloworld"]?.length ?? 0,
      langCount: langCountByTask.get("d4:helloworld") ?? 0,
    },
  ]

  return {
    scoreLangD3,
    scoreLangD4,
    dispD3Detail,
    d3BestMs: Object.fromEntries(D3_SPECS.map(s => [s.key, +(d3BestMs.get(s.key) ?? 0).toFixed(1)])),
    plbNodeMs,
    taskMetas,
    externalSnapshot,
    variantsByBenchmark,
  }
}

// ─── D5: Tier-4 Formal Spec Verification & Auditable Trust ───────────────────

const D5_TCB_LO = 200
const D5_TCB_HI = 5_000_000
const D5_SPD_LO = 1.0
const D5_SPD_HI = 50.0

function scoreD5Triple(passPct: number, tcbLoc: number, verifSpeed: number): number {
  return rootPct(
    hv3d([
      [
        normMaxLin(passPct, 0, 100),
        normMinLog(tcbLoc, D5_TCB_LO, D5_TCB_HI),
        normMinLog(verifSpeed, D5_SPD_LO, D5_SPD_HI),
      ],
    ]),
    3,
  )
}

function buildD5(langId: string) {
  const pilot = selfRuns.dispD5Pilot
  const d5Sum = selfRuns.dispD5Summary
  if (langId === "dafny") {
    const hv = scoreD5Triple(82.2, 500_000, 3.5)
    return {
      stats: {
        hv,
        passPct: 82.2,
        tcbLoc: 500_000,
        verifSpeed: 3.5,
        src: "Vericoding arXiv:2509.22908 Table 3 (2,161 tasks); ~500k LOC Z3+Boogie TCB",
      },
      taskEntry: {
        benchmarkId: "d5:vericoding",
        hv,
        primaryVal: 82.2,
        primaryDisplay: "82.2% pass",
        secondaryDisplay: "~500k LOC TCB · ~3.5× speed",
        speedRatio: 3.5,
        tcbLoc: 500_000,
        variant: "Z3 + Boogie",
        provenance: { kind: "external", label: "Vericoding Table 3", url: VERICODING_URL },
      } satisfies TaskEntry,
    }
  }
  if (langId === "verus") {
    const hv = scoreD5Triple(44.3, 500_000, 1.25)
    return {
      stats: {
        hv,
        passPct: 44.3,
        tcbLoc: 500_000,
        verifSpeed: 1.25,
        src: "Vericoding arXiv:2509.22908 Table 3 (2,166 tasks) + SOSP '24; ~500k+ LOC Z3+rustc TCB",
      },
      taskEntry: {
        benchmarkId: "d5:vericoding",
        hv,
        primaryVal: 44.3,
        primaryDisplay: "44.3% pass",
        secondaryDisplay: "~500k LOC TCB · ~1.25× speed",
        speedRatio: 1.25,
        tcbLoc: 500_000,
        variant: "Rust + Z3",
        provenance: { kind: "external", label: "Vericoding Table 3", url: VERICODING_URL },
      } satisfies TaskEntry,
    }
  }
  if (langId === "lean4") {
    const hv = scoreD5Triple(26.8, 6_000, 5.0)
    return {
      stats: {
        hv,
        passPct: 26.8,
        tcbLoc: 6_000,
        verifSpeed: 5.0,
        src: "Vericoding arXiv:2509.22908 Table 3 (2,361 core tasks; 41.8% FVAPPS); ~6k LOC C++ kernel",
      },
      taskEntry: {
        benchmarkId: "d5:vericoding",
        hv,
        primaryVal: 26.8,
        primaryDisplay: "26.8% pass",
        secondaryDisplay: "~6k LOC C++ kernel · ~5× speed",
        speedRatio: 5.0,
        tcbLoc: 6_000,
        variant: "Lean 4 kernel",
        provenance: { kind: "external", label: "Vericoding Table 3", url: VERICODING_URL },
      } satisfies TaskEntry,
    }
  }
  if (langId === "disp-today") {
    return {
      stats: {
        hv: null as number | null,
        passPct: null as number | null,
        tcbLoc: d5Sum.tcbLoc,
        verifSpeed: d5Sum.verifSpeed,
        pilotPassed: pilot.length,
        pilotTotal: pilot.length,
        pilotFile: d5Sum.pilotFile,
        src: `${d5Sum.tcbLoc}-LOC kernel proved in Lean 4 & Rocq 9; ${pilot.length}/${pilot.length} VerifyThis/Vericoding-style pilot theorems pass. 12,504-spec automated Vericoding suite not yet run (kept unmeasured, not conflated with pilot).`,
      },
      taskEntry: {
        benchmarkId: "d5:vericoding",
        hv: null,
        primaryVal: null,
        primaryDisplay: `${pilot.length}/${pilot.length} pilot`,
        secondaryDisplay: `${d5Sum.tcbLoc} LOC kernel · 12k suite unmeasured`,
        tcbLoc: d5Sum.tcbLoc,
        variant: "471-LOC kernel pilot",
        provenance: {
          kind: "local",
          label: `Proof pilot (${pilot.length}/${pilot.length})`,
          cellId: "disp-d5:summary:pilotPassed",
          sourceFile: d5Sum.pilotFile,
        },
      } satisfies TaskEntry,
    }
  }
  if (langId === "disp-ideal") {
    const hv = scoreD5Triple(95.0, d5Sum.tcbLoc, 1.0)
    return {
      stats: {
        hv,
        passPct: 95.0,
        tcbLoc: d5Sum.tcbLoc,
        verifSpeed: 1.0,
        src: `${d5Sum.tcbLoc}-LOC Lean/Rocq-proved kernel + automated proof/synthesis flywheel matching native speed (unmeasured goal target)`,
      },
      taskEntry: {
        benchmarkId: "d5:vericoding",
        hv,
        primaryVal: 95.0,
        primaryDisplay: "95% goal",
        secondaryDisplay: `${d5Sum.tcbLoc} LOC kernel · 1.0× native speed target`,
        speedRatio: 1.0,
        tcbLoc: d5Sum.tcbLoc,
        variant: "Goal target (proof flywheel)",
        provenance: {
          kind: "local",
          label: "Kernel size",
          cellId: "disp-d5:summary:tcbLoc",
          sourceFile: d5Sum.kernelFile,
        },
      } satisfies TaskEntry,
    }
  }
  return {
    stats: {
      hv: 0.0,
      passPct: 0.0,
      tcbLoc: null as number | null,
      verifSpeed: null as number | null,
      src: "No built-in formal functional spec verifier (T0–T3)",
    },
    taskEntry: null,
  }
}

// ─── Quality Computation Helper ──────────────────────────────────────────────

function buildQualityScores(params: {
  execHv: number | null
  execDomsCount: number
  d1: ReturnType<Awaited<ReturnType<typeof loadD1Clbg>>["scoreLangD1"]>
  d2: ReturnType<Awaited<ReturnType<typeof loadD2TechEmpower>>["scoreLangD2"]>
  d3: ReturnType<Awaited<ReturnType<typeof loadD3D4Plb>>["scoreLangD3"]>
  d4: ReturnType<Awaited<ReturnType<typeof loadD3D4Plb>>["scoreLangD4"]>
  d5: ReturnType<typeof buildD5>
  tier: number
}): Record<QualityId, QualityScore> {
  const { execHv, execDomsCount, d1, d2, d3, d4, d5, tier } = params

  // 1. Overall Balance
  const balance: QualityScore = {
    score: execHv,
    rawValue: execHv,
    headline: execHv != null ? `${execHv.toFixed(1)}` : "—",
    subline:
      execHv != null
        ? `${execDomsCount}/4 exec suites`
        : d4 != null
          ? `Startup only · 1/4 exec suites`
          : d5.stats.pilotPassed != null
            ? `${d5.stats.pilotPassed}/${d5.stats.pilotTotal} proofs · exec unmeasured`
            : "prover only",
    tasksCount: execDomsCount,
    lowerBetter: false,
  }

  // 2. Compute Speed (geoMean slowdown across D1 + D3 tasks)
  const speedRatios = [...(d1?.speedRatios ?? []), ...(d3?.speedRatios ?? [])]
  let speed: QualityScore
  if (speedRatios.length > 0) {
    const gm = geoMean(speedRatios)
    speed = {
      score: +(normMinLog(gm, 1, 100) * 100).toFixed(1),
      rawValue: +gm.toFixed(2),
      headline: `${gm < 10 ? gm.toFixed(2) : gm.toFixed(1)}×`,
      subline: `${speedRatios.length} tasks`,
      tasksCount: speedRatios.length,
      lowerBetter: true,
    }
  } else {
    speed = { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: true }
  }

  // 3. Memory Efficiency (average normalized memory across D1, D3, D4; requires at least one workload suite D1/D3)
  const memNorms = [d1?.memNorm, d3?.memNorm, d4?.memNorm].filter((x): x is number => typeof x === "number")
  let memory: QualityScore
  if ((d1 || d3) && memNorms.length > 0) {
    const score = +(memNorms.reduce((a, b) => a + b, 0) / memNorms.length).toFixed(1)
    const headlineMb = d1 ? d1.stats.leanestMemMb : d3?.stats.geoMemMb ?? (d4 ? d4.stats.minRamMb : null)
    const subline = d1
      ? `Numeric · ${d4 ? `${fmtMb(d4.stats.minRamMb)} idle` : `${memNorms.length} suites`}`
      : `Dynamic · ${d4 ? `${fmtMb(d4.stats.minRamMb)} idle` : `${d3!.stats.tasksCovered} tasks`}`
    memory = {
      score,
      rawValue: headlineMb ?? null,
      headline: headlineMb != null ? fmtMb(headlineMb) : `${score.toFixed(0)}/100`,
      subline,
      tasksCount: memNorms.length,
      lowerBetter: true,
    }
  } else {
    memory = {
      score: null,
      rawValue: null,
      headline: "—",
      subline: d4 ? `${fmtMb(d4.stats.minRamMb)} idle · workloads unmeasured` : undefined,
      tasksCount: 0,
      lowerBetter: true,
    }
  }

  // 4. Code Conciseness (D1 CLBG compact gzipped source size)
  let conciseness: QualityScore
  if (d1) {
    const gz = d1.stats.compactGz
    conciseness = {
      score: +(normMinLog(gz, 100, 4000) * 100).toFixed(1),
      rawValue: gz,
      headline: `${gz} B`,
      subline: d1.stats.fastestGz !== gz ? `fastest: ${d1.stats.fastestGz} B` : "same as fastest",
      tasksCount: 10,
      lowerBetter: true,
    }
  } else {
    conciseness = { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: true }
  }

  // 5. Web Throughput & Tail Latency (D2)
  let web: QualityScore
  if (d2) {
    const fallbackTask = d2.taskEntries["d2:db"] ?? d2.taskEntries["d2:json"] ?? null
    const fallbackKey = d2.taskEntries["d2:db"] ? "db" : d2.taskEntries["d2:json"] ? "json" : null
    const rps = d2.stats.fortuneRps > 0 ? d2.stats.fortuneRps : fallbackTask?.primaryVal ?? null
    const subline =
      d2.stats.fortuneRps > 0
        ? d2.stats.fortuneBestTailMs != null
          ? `${d2.stats.fortuneBestTailMs} ms tail · ${d2.stats.fws} fws`
          : `${d2.stats.fws} fws`
        : fallbackTask && fallbackKey
          ? `${fallbackKey} only${fallbackTask.latMaxMs != null ? ` · ${fallbackTask.latMaxMs} ms tail` : ""} · ${d2.stats.fws} fws`
          : `${d2.stats.fws} fws`
    web = {
      score: d2.stats.hv,
      rawValue: rps,
      headline: rps != null ? fmtRps(rps) : `${d2.stats.hv.toFixed(1)}`,
      subline,
      tasksCount: d2.stats.tasksCovered,
      lowerBetter: false,
    }
  } else {
    web = { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: false }
  }

  // 6. Cold Startup (D4)
  let startup: QualityScore
  if (d4) {
    startup = {
      score: d4.stats.hv,
      rawValue: d4.stats.startupMs,
      headline: fmtMs(d4.stats.startupMs),
      subline: `${fmtMb(d4.stats.minRamMb)} RSS`,
      tasksCount: 1,
      lowerBetter: true,
    }
  } else {
    startup = { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: true }
  }

  // 7. Formal Verification & Trust (D5)
  let trust: QualityScore
  if (d5.stats.hv != null && d5.stats.hv > 0) {
    trust = {
      score: d5.stats.hv,
      rawValue: d5.stats.passPct,
      headline: `${d5.stats.passPct?.toFixed(1)}%`,
      subline: d5.stats.tcbLoc != null ? `${fmtLoc(d5.stats.tcbLoc)} TCB` : undefined,
      tasksCount: 1,
      lowerBetter: false,
    }
  } else if (d5.stats.pilotPassed != null) {
    trust = {
      score: null,
      rawValue: null,
      headline: `${d5.stats.pilotPassed}/${d5.stats.pilotTotal} pilot`,
      subline: d5.stats.tcbLoc != null ? `${fmtLoc(d5.stats.tcbLoc)} TCB` : undefined,
      tasksCount: d5.stats.pilotTotal ?? 0,
      lowerBetter: false,
    }
  } else {
    trust = {
      score: 0,
      rawValue: 0,
      headline: "None",
      subline: `Tier T${tier}`,
      tasksCount: 0,
      lowerBetter: false,
    }
  }

  return { balance, speed, memory, conciseness, web, startup, trust }
}

// ─── Main Assembly ───────────────────────────────────────────────────────────

async function main() {
  const [d1Pack, d2Pack, d34Pack] = await Promise.all([loadD1Clbg(), loadD2TechEmpower(), loadD3D4Plb()])

  const externalD5: ExternalD5SnapshotRow[] = []

  const languages: HvLangRow[] = LANG_META.map(meta => {
    const d1Res = d1Pack.scoreLangD1(meta.id)
    const d2Res = d2Pack.scoreLangD2(meta.id)
    const d3Res = d34Pack.scoreLangD3(meta.id, false)
    const d3SafeRes = d34Pack.scoreLangD3(meta.id, true)
    const d4Res = d34Pack.scoreLangD4(meta.id)
    const d5Res = buildD5(meta.id)

    if (meta.tier === 4 && !meta.isDisp) {
      externalD5.push({
        langId: meta.id,
        langLabel: meta.label,
        passPct: d5Res.stats.passPct,
        tcbLoc: d5Res.stats.tcbLoc,
        verifSpeed: d5Res.stats.verifSpeed,
        hv: d5Res.stats.hv,
        src: d5Res.stats.src,
        url: VERICODING_URL,
      })
    }

    const execVals = [d1Res?.stats.hv, d2Res?.stats.hv, d3Res?.stats.hv, d4Res?.stats.hv].filter((v): v is number => typeof v === "number")
    const execSafeVals = [d1Res?.stats.hv, d2Res?.stats.hv, d3SafeRes?.stats.hv, d4Res?.stats.hv].filter((v): v is number => typeof v === "number")
    // Require at least one compute/web suite (D1, D2, or D3) before assigning a composite Overall Balance score
    // so a startup-only `helloworld` measurement does not produce a misleading aggregate rank.
    const hasWorkloadSuite = Boolean(d1Res || d2Res || d3Res)
    const hasSafeWorkloadSuite = Boolean(d1Res || d2Res || d3SafeRes)
    const execHv = hasWorkloadSuite && execVals.length > 0 ? +(execVals.reduce((a, b) => a + b, 0) / execVals.length).toFixed(1) : null
    const execSafeHv =
      hasSafeWorkloadSuite && execSafeVals.length > 0 ? +(execSafeVals.reduce((a, b) => a + b, 0) / execSafeVals.length).toFixed(1) : null

    const univHv = execHv != null && d5Res.stats.hv != null ? +((execHv * 4 + d5Res.stats.hv) / 5).toFixed(1) : null
    const univSafeHv =
      execSafeHv != null && d5Res.stats.hv != null ? +((execSafeHv * 4 + d5Res.stats.hv) / 5).toFixed(1) : null

    const qualities = buildQualityScores({
      execHv,
      execDomsCount: execVals.length,
      d1: d1Res,
      d2: d2Res,
      d3: d3Res,
      d4: d4Res,
      d5: d5Res,
      tier: meta.tier,
    })

    let qualitiesSafe: Partial<Record<QualityId, QualityScore>> | undefined
    if (d3Res?.stats.unsafePresent) {
      const qs = buildQualityScores({
        execHv: execSafeHv,
        execDomsCount: execSafeVals.length,
        d1: d1Res,
        d2: d2Res,
        d3: d3SafeRes,
        d4: d4Res,
        d5: d5Res,
        tier: meta.tier,
      })
      qualitiesSafe = { balance: qs.balance, speed: qs.speed, memory: qs.memory }
    }

    const tasks: Record<string, TaskEntry> = {
      ...(d1Res?.taskEntries ?? {}),
      ...(d2Res?.taskEntries ?? {}),
      ...(d3Res?.taskEntries ?? {}),
      ...(d4Res ? { "d4:helloworld": d4Res.taskEntry } : {}),
      ...(d5Res.taskEntry ? { "d5:vericoding": d5Res.taskEntry } : {}),
    }

    let tasksSafe: Record<string, TaskEntry> | undefined
    if (d3Res?.stats.unsafePresent) {
      const safeEntries: Record<string, TaskEntry> = {}
      for (const spec of D3_SPECS) {
        const key = `d3:${spec.key}`
        const orig = d3Res.taskEntries[key]
        const safe = d3SafeRes?.taskEntries[key]
        if (orig && (!safe || safe.variant !== orig.variant || safe.hv !== orig.hv)) {
          if (safe) safeEntries[key] = safe
        }
      }
      if (Object.keys(safeEntries).length > 0) tasksSafe = safeEntries
    }

    return {
      id: meta.id,
      label: meta.label,
      family: meta.family,
      tier: meta.tier,
      tierNote: meta.tierNote,
      isDisp: Boolean(meta.isDisp),
      isIdeal: Boolean(meta.isIdeal),
      execDomsCount: execVals.length,
      execHv,
      execSafeHv,
      univHv,
      univSafeHv,
      qualities,
      ...(qualitiesSafe ? { qualitiesSafe } : {}),
      d1: d1Res?.stats ?? null,
      d2: d2Res?.stats ?? null,
      d3: d3Res?.stats ?? null,
      d3Safe: d3SafeRes?.stats ?? null,
      d4: d4Res?.stats ?? null,
      d5: d5Res.stats,
      tasks,
      ...(tasksSafe ? { tasksSafe } : {}),
    }
  })

  const generatedAt = new Date().toISOString()

  const domains: DomainMeta[] = [
    {
      id: "d1",
      short: "Numeric",
      label: "Numeric & Systems",
      status: "active",
      dims: 3,
      axes: "Wall Time × Working-Set RAM × Gzipped Code Size",
      plain: "10 classic CPU & memory algorithms from the Benchmarks Game (mandelbrot, n-body, binary-trees, regex, etc.).",
      source: "Debian Salsa CLBG data.csv (10 tasks)",
      sourceUrl: `${CLBG_SITE}/`,
    },
    {
      id: "d2",
      short: "Web",
      label: "Web I/O & Tail",
      status: "active",
      dims: 3,
      axes: "Throughput (req/s) × Avg Latency × Max Tail Latency",
      plain: "High-concurrency HTTP servers and database queries under load, measuring both throughput and worst-case latency spikes.",
      source: `TechEmpower Round 23 ph.json (${d2Pack.realisticFrameworkCount} realistic frameworks · json, fortune, db)`,
      sourceUrl: `${TFB_WEB}#section=data-r23`,
    },
    {
      id: "d3",
      short: "Dynamic",
      label: "Dynamic & Parsing",
      status: "active",
      dims: 2,
      axes: "Wall Time × Working-Set RAM, safe/no-FFI audited",
      plain: "Pointer-heavy data structures, coroutines, and JSON parsing where allocators, GC, and ownership rules really matter.",
      source: "Programming Language Benchmarks 2025 (lru, merkletrees, coro-prime-sieve, json-serde) + Disp 4-task pilot",
      sourceUrl: `${PLB_BASE}/lru`,
    },
    {
      id: "d4",
      short: "Startup",
      label: "Cold Startup",
      status: "active",
      dims: 2,
      axes: "Cold Startup (ms) × Minimal RSS Memory (MB)",
      plain: "How fast a fresh process starts and prints hello world, and how much RAM it takes just to boot.",
      source: "PLB 2025 helloworld (pure startup + RAM)",
      sourceUrl: `${PLB_BASE}/helloworld`,
    },
    {
      id: "d5",
      short: "Proofs",
      label: "Formal Proofs",
      status: "active",
      dims: 3,
      axes: "Automated Spec Reach × Auditable TCB LOC × Verified Native Speed",
      plain: "Machine-checked functional proofs: how many specs can be proved automatically and how tiny the trusted verifier kernel is.",
      source: `Vericoding (arXiv:2509.22908 Table 3, 12,504 specs) + kernel TCB audits + Disp ${selfRuns.dispD5Pilot.length}-task pilot`,
      sourceUrl: VERICODING_URL,
    },
    {
      id: "d6",
      short: "Locality",
      label: "Change Locality",
      status: "deferred",
      dims: null,
      axes: "Planned: cross-language representation-swap & API evolution diff locality",
      plain: "How localized edits stay when swapping data representations or evolving APIs (deferred until a real corpus exists).",
      source: "Deferred — no standardized 25-language corpus yet (zero synthetic estimates)",
    },
  ]

  const d5VariantRows: BenchmarkVariantRow[] = languages
    .filter(l => l.tier === 4 && !l.isIdeal && l.tasks["d5:vericoding"])
    .map(l => {
      const te = l.tasks["d5:vericoding"]!
      return {
        id: `${l.id}:vericoding`,
        langId: l.id,
        langLabel: l.label,
        family: l.family,
        tier: l.tier,
        ...(l.isDisp ? { isDisp: true } : {}),
        isBestForLang: true,
        variant: te.variant ?? l.label,
        ...(l.d5.passPct != null ? { passPct: l.d5.passPct } : {}),
        ...(l.d5.tcbLoc != null ? { tcbLoc: l.d5.tcbLoc } : {}),
        ...(l.d5.verifSpeed != null ? { verifSpeed: l.d5.verifSpeed } : {}),
        hv: l.d5.hv,
        ...(l.isDisp ? { codeUrl: `${DISP_GITHUB_BLOB}/${selfRuns.dispD5Summary.pilotFile}`, sourceFile: selfRuns.dispD5Summary.pilotFile } : { codeUrl: VERICODING_URL }),
        provenance: te.provenance,
      }
    })
    .sort((a, b) => (b.passPct ?? -1) - (a.passPct ?? -1))

  const d5Winners: BenchmarkWinner[] = []
  const d5TopPass = d5VariantRows.find(r => r.passPct != null)
  if (d5TopPass) {
    d5Winners.push({ category: "Highest Reach", langId: d5TopPass.langId, langLabel: d5TopPass.langLabel, valueDisplay: `${d5TopPass.passPct!.toFixed(1)}%`, variant: d5TopPass.variant })
  }
  const d5MinTcb = d5VariantRows.filter(r => r.tcbLoc != null).reduce<BenchmarkVariantRow | null>((a, b) => (!a || b.tcbLoc! < a.tcbLoc! ? b : a), null)
  if (d5MinTcb) {
    d5Winners.push({ category: "Smallest Kernel", langId: d5MinTcb.langId, langLabel: d5MinTcb.langLabel, valueDisplay: `${d5MinTcb.tcbLoc!.toLocaleString()} LOC`, variant: d5MinTcb.variant })
  }

  const benchmarks: BenchmarkTaskMeta[] = [
    ...d1Pack.taskMetas,
    ...d2Pack.taskMetas,
    ...d34Pack.taskMetas,
    {
      id: "d5:vericoding",
      domain: "d5",
      key: "vericoding",
      name: "Vericoding & Kernel TCB",
      summary: "Automated specification verification pass rate (12,504 tasks) paired with trusted verifier kernel size (LOC).",
      qualities: ["trust"],
      measuredDims: ["Spec Reach", "Kernel TCB", "Verified Speed"],
      externalUrl: VERICODING_URL,
      baselineLabel: "Best pass: 82.2% (Dafny) · Smallest TCB: 471 LOC (Disp)",
      primaryMetric: { key: "passPct", label: "Pass Rate", unit: "%", lowerBetter: false },
      winners: d5Winners,
      variantCount: d5VariantRows.length,
      langCount: d5VariantRows.length,
    },
  ]

  const variantsPayload: BenchmarkVariantsPayload = {
    generatedAt,
    byBenchmark: {
      ...d1Pack.variantsByBenchmark,
      ...d2Pack.variantsByBenchmark,
      ...d34Pack.variantsByBenchmark,
      "d5:vericoding": d5VariantRows,
    },
  }

  const bounds: StatusSummaryPayload["bounds"] = {
    d1: { memFloorMb: 16, memMaxMb: 1600, gzMinB: 100, gzMaxB: 4000, timeSpanX: 100, taskBestSec: d1Pack.bestTimeByTask },
    d2: { rpsFloorFrac: 0.005, latAvgMs: [0.2, 100], latMaxMs: [1.0, 500], taskBestRps: d2Pack.bestRpsByTask },
    d3: { memFloorMb: 8, memMaxMb: 800, timeSpanX: 100, taskBestMs: d34Pack.d3BestMs, plbNodeMs: d34Pack.plbNodeMs },
    d4: { startupMs: [0.5, 500], minRamMb: [0.5, 200] },
    d5: { passPct: [0, 100], tcbLoc: [D5_TCB_LO, D5_TCB_HI], verifSpeed: [D5_SPD_LO, D5_SPD_HI] },
  }

  const nativeClbg = nativeRows.filter(r => r.isClbg)
  const nativeRatios = nativeClbg.map(r => r.ratioVsC).filter((x): x is number => typeof x === "number" && x > 0)
  const nativeHw = nativeRows.find(r => r.key === "helloworld")
  const dispNativeSummary = nativeRows.length > 0
    ? {
        recordedAt: nativeRun.recordedAt,
        revision: nativeRun.revision,
        machine: nativeRun.machine,
        warmups: nativeRun.warmups,
        totalCount: nativeRows.length,
        clbgCount: nativeClbg.length,
        clbgGeoRatioVsC: nativeRatios.length > 0 ? +geoMean(nativeRatios).toFixed(2) : null,
        clbgGeoGzBytes: nativeClbg.length > 0 ? Math.round(geoMean(nativeClbg.map(r => r.dispGzBytes))) : 0,
        startupMs: nativeHw ? nativeHw.medianMs : null,
        startupRssMb: nativeHw ? nativeHw.maxRssMb : null,
        rows: nativeRows,
      }
    : undefined

  const summaryPayload: StatusSummaryPayload = {
    generatedAt,
    metric: {
      name: "Fixed-Box Dominated Hypervolume",
      symbol: "HV_d^(1/d)",
      properties: [
        "Strictly Pareto-compliant (Auger, Bader, Brockhoff & Zitzler, TCS 2012)",
        "Independence of Irrelevant Alternatives (fixed per-task reference boxes)",
        "Dimension-invariant 0–100% equivalent hypercube side length via d-th root",
        "Multi-point intra-language Pareto frontiers (captures idiomatic-to-optimized curves)",
      ],
    },
    qualities: QUALITIES,
    domains,
    benchmarks,
    bounds,
    sources: [
      { domain: "Metric", name: "Auger, Bader, Brockhoff & Zitzler (TCS 2012)", url: "https://inria.hal.science/inria-00638989/document#page=3" },
      { domain: "Numeric", name: "Debian Salsa Computer Language Benchmarks Game (data.csv)", url: CLBG_URL },
      { domain: "Web", name: "TechEmpower Framework Benchmarks Round 23 (ph.json, realistic)", url: TFB_URL },
      { domain: "Dynamic & Startup", name: "Programming Language Benchmarks 2025", url: `${PLB_BASE}/lru` },
      { domain: "Proofs", name: "Vericoding Benchmark (Bursuc et al., Sep 2025, Table 3)", url: VERICODING_URL },
      { domain: "Safety", name: "Chromium Memory Safety (~70% high-severity bugs)", url: "https://www.chromium.org/Home/chromium-security/memory-safety/" },
    ],
    languages,
    selfRunCounts: {
      dispClbg: d1Pack.dispClbgDetail.length,
      dispD3: d34Pack.dispD3Detail.length,
      dispD4: dispD4.length,
      dispD5Pilot: selfRuns.dispD5Pilot.length,
      dispNativeElf: nativeRows.length,
    },
    ...(dispNativeSummary ? { dispNativeSummary } : {}),
  }

  const numbersPayload: StatusNumbersPayload = {
    generatedAt,
    calibrationNote:
      "Disp (today) on /status Numeric (CLBG 10/10) is compiled directly from .disp (raw x86-64 surface DSL) to standalone zero-libc ELF64 binaries and calibrated onto CLBG hardware via same-CPU same-workload / same-thread gcc -O3 -march=native -fopenmp C ratios (code size is direct uncalibrated gzipped .disp bytes). Startup is direct fresh-process vfork+execv+wait4 timing of kernel-checked helloworld.disp. The archived Wasm-AST tables below are NOT compiled from .disp and stay excluded from /status rankings.",
    bounds,
    dispClbg: d1Pack.dispClbgDetail,
    dispD3: d34Pack.dispD3Detail,
    dispD4,
    dispNativeElf: nativeRows,
    dispD5Pilot: selfRuns.dispD5Pilot,
    dispD5Summary: {
      tcbLoc: selfRuns.dispD5Summary.tcbLoc,
      verifSpeed: selfRuns.dispD5Summary.verifSpeed,
      pilotPassed: selfRuns.dispD5Pilot.length,
      pilotTotal: selfRuns.dispD5Pilot.length,
      pilotFile: selfRuns.dispD5Summary.pilotFile,
      kernelFile: selfRuns.dispD5Summary.kernelFile,
    },
    external: {
      clbg: d1Pack.externalSnapshot,
      tfb: d2Pack.externalSnapshot,
      plb: d34Pack.externalSnapshot,
      d5: externalD5,
    },
  }

  writeFileSync(OUT_SUMMARY_PATH, JSON.stringify(summaryPayload, null, 2) + "\n")
  writeFileSync(OUT_NUMBERS_PATH, JSON.stringify(numbersPayload, null, 2) + "\n")
  writeFileSync(OUT_VARIANTS_PATH, JSON.stringify(variantsPayload) + "\n")
  const totalVariants = Object.values(variantsPayload.byBenchmark).reduce((s, arr) => s + arr.length, 0)
  console.log(`Wrote ${OUT_SUMMARY_PATH} (${languages.length} languages, ${benchmarks.length} benchmarks)`)
  console.log(`Wrote ${OUT_VARIANTS_PATH} (${totalVariants} variants across ${Object.keys(variantsPayload.byBenchmark).length} benchmarks)`)
  console.log(
    `Wrote ${OUT_NUMBERS_PATH} (CLBG=${d1Pack.externalSnapshot.length}, TFB=${d2Pack.externalSnapshot.length}, PLB=${d34Pack.externalSnapshot.length}, D5=${externalD5.length})`,
  )
  for (const l of languages.filter(x => ["rust", "go", "c", "cpp", "python", "disp-today", "disp-ideal", "dafny", "verus", "lean4"].includes(x.id))) {
    console.log(
      `  ${l.label.padEnd(18)} T${l.tier} | Spd=${l.qualities.speed.headline.padStart(6)} Mem=${l.qualities.memory.headline.padStart(6)} Sz=${l.qualities.conciseness.headline.padStart(6)} | Exec=${String(l.execHv ?? "—").padStart(4)}`,
    )
  }
}

main().catch(err => {
  console.error(err)
  process.exit(1)
})
