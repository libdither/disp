#!/usr/bin/env tsx
/// Reproducible multi-domain language benchmark builder (`website/scripts/build-lang-benchmarks.mts`).
///
/// Unified heterogeneous capabilities pipeline:
///   D1 · Numeric & Systems       — Local `bench/suite/` same-hardware runs (10 numeric tasks, 3D HV)
///   D2 · Concurrent Web & Tail   — TechEmpower Round 23 `ph.json` (`approach == "realistic"`, 3 tasks, 3D HV)
///   D3 · Dynamic & Parsing       — Local `bench/suite/` same-hardware runs (`lru`, `merkletrees`, `json_serde`, ...)
///   D4 · Startup & Footprint     — Local `bench/suite/` `helloworld` (cold startup × idle RSS, 2D HV)
///   D5 · Formal Verification     — Vericoding (arXiv:2509.22908 Table 3) + TCB LOC + verified speed (3D HV)
///                                  + Disp 12-task kernel-verified pilot (`lib/bench/verify_pilot.disp`)
///   D6 · Change Locality         — Local `bench/suite/` incremental rebuild scaling (`scale_funcs`,
///                                  `scale_generics`, `scale_types`; cold vs. single-leaf edit CPU ms, 2D HV)
///
/// Writes:
///   - `website/src/lib/status/lang-hypervolume.json` (summary, qualities, Pareto curves, per-task links for `/status`)
///   - `website/src/lib/status/status-numbers.json`   (full self-run tables + external snapshots for the Status ledger)
///   - `website/src/lib/status/variants/d{1..6}.json` (per-domain variant rows for single-task drilldowns)

import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs"
import { dirname, relative, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import type {
  AssuranceBreakdown,
  AssuranceEvidenceClass,
  AssuranceMeta,
  BenchmarkTaskMeta,
  BenchmarkVariantRow,
  BenchmarkVariantsPayload,
  BenchmarkWinner,
  D1Stats,
  D2Stats,
  D3Stats,
  D4Stats,
  D6Stats,
  DispClbgRun,
  DispD3Run,
  DispD4Run,
  DispD5Theorem,
  DispNativeElfRun,
  DispNativeSummary,
  DomainId,
  DomainMeta,
  ExternalClbgSnapshotRow,
  ExternalD5SnapshotRow,
  ExternalPlbSnapshotRow,
  ExternalTfbSnapshotRow,
  FamilyId,
  FrontierDetailsPayload,
  FrontierDotDetail,
  FrontierTaskPick,
  HvLangRow,
  LangFrontierDetails,
  LangWebPicks,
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
const BENCH_SUITE_PATH = resolve(HERE, "..", "src", "lib", "status", "bench-suite.json")
const ASSURANCE_SCORES_PATH = resolve(REPO, "bench", "suite", "assurance", "scores.json")
const OUT_SUMMARY_PATH = resolve(HERE, "..", "src", "lib", "status", "lang-hypervolume.json")
const OUT_NUMBERS_PATH = resolve(HERE, "..", "src", "lib", "status", "status-numbers.json")
const OUT_VARIANTS_DIR = resolve(HERE, "..", "src", "lib", "status", "variants")
const OUT_FRONTIER_DETAILS_PATH = resolve(HERE, "..", "src", "lib", "status", "frontier-details.json")
const LEGACY_VARIANTS_PATH = resolve(HERE, "..", "src", "lib", "status", "benchmark-variants.json")
const DOMAIN_IDS: DomainId[] = ["d1", "d2", "d3", "d4", "d5", "d6"]

const CHECK = process.argv.includes("--check")
const OFFLINE = process.argv.includes("--offline") || CHECK

interface DispSelfRunsFile {
  recordedAt: string
  note: string
  dispClbg: DispClbgRun[]
  dispD3: (Omit<DispD3Run, "sourceFile"> & { dispSpecFile: string })[]
  dispD5Summary: { tcbLoc: number; verifSpeed: number | null; pilotFile: string; kernelFile: string }
  dispD5Pilot: DispD5Theorem[]
}

interface SuiteVariant {
  id: string
  lang: string
  backend: string
  backendLabel: string
  profile: string
  track: string
  variant?: string
  badges: string[]
  ms: number
  ratio: number
  ratioCi95: [number, number] | null
  compileMs: number | null
  rssMb: number | null
  gzBytes: number | null
  loc: number | null
  binaryBytes: number | null
  sourceFile: string | null
  jitSteadyMs?: number | null
  jitClass?: string | null
  insRatio?: number | null
  compileRssMb?: number | null
}

interface SuiteMatrixRow {
  task: string
  name: string
  category: string
  gccMs: number | null
  cells: Record<string, {
    ms: number
    ratio: number | null
    ratioCi95: [number, number] | null
    pairedBaselineMs: number | null
    compileMs: number | null
    rssMb: number | null
    gzBytes?: number | null
    loc?: number | null
    binaryBytes?: number | null
    track?: string
    badges?: string[]
    sourceFile?: string | null
    jitSteadyMs?: number | null
    jitClass?: string | null
    insRatio?: number | null
    compileRssMb?: number | null
  }>
  variants?: SuiteVariant[]
}

interface SuiteParetoRow {
  id: string
  lang: string
  backend: string
  label: string
  mode: "opt" | "dev"
  safetyTier: number | null
  nTasks: number
  verifiedTasks: number
  geomeanRatio: number
  medianCompileMs: number | null
  medianRssMb: number | null
  insRatio?: number | null
  medianInsRatio?: number | null
  compileRssMb?: number | null
  medianCompileRssMb?: number | null
  isParetoOptimal: boolean
}

interface SuiteScaleBlock {
  sizes: number[]
  minTrials: number | null
  metric: "cpu_ms" | "wall_ms"
  rows: {
    label: string
    lang: string
    backend: string
    profile: string
    sizes: Record<string, {
      coldMs: number | null
      incrUnchangedMs: number | null
      incrLeafMs: number | null
      incrSharedMs: number | null
      compileRssMb?: number | null
      n: number | null
    }>
  }[]
}

interface BenchSuiteJson {
  schema: string
  workload: string
  generatedAt: string
  latestRecordedAt: string
  gitRev: string
  totalTrials: number
  nMachines: number
  nCampaigns: number
  primaryMachine: string
  machineScorecard: {
    machine: string
    arch: string
    cpuModel: string
    envClass: string
    noiseVerdict: string
    aaHalfWidthPct: number | null
  }[]
  pareto: SuiteParetoRow[]
  runtimeMatrix: SuiteMatrixRow[]
  scaleFuncs?: SuiteScaleBlock
  scaleGenerics?: SuiteScaleBlock
  scaleTypes?: SuiteScaleBlock
}

interface AssuranceScoresFile {
  schema_version: number
  model_version: string
  calibration_present: boolean
  calibration_summary?: {
    n_cases?: number
    models?: Record<string, { brier_raw?: number | null; brier_cal?: number | null; ece_cal?: number | null; roc_auc?: number | null; accuracy?: number | null }>
    panel?: { brier_cal?: number | null; ece_cal?: number | null; roc_auc?: number | null; accuracy?: number | null; agreement_rate?: number | null; mean_abs_disagreement?: number | null } | null
  } | null
  languages: Record<string, {
    lang: string
    label: string
    family: string
    assurance: number
    assurance_lo: number
    assurance_hi: number
    range_lo: number
    range_hi: number
    best_profile: string
    evidence_class: AssuranceEvidenceClass
    is_formal_proof: boolean
    breakdown: {
      lang: number
      compiler: number
      verification: number
      ai_audit: number | null
      rater_agreement: number | null
    }
  }>
  profiles: Record<string, {
    lang: string
    backend: string
    profile: string
    assurance: number
    assurance_lo: number
    assurance_hi: number
    evidence_class: AssuranceEvidenceClass
    is_formal_proof: boolean
  }>
  cells?: Record<string, {
    assurance: number
    lo: number
    hi: number
    evidence_class: AssuranceEvidenceClass
    is_formal_proof: boolean
  }>
  n_cells_scored: number
  n_ai_reviewed_cells: number
}

const selfRuns = JSON.parse(readFileSync(DISP_SELF_RUNS_PATH, "utf8")) as DispSelfRunsFile
const suiteJson = JSON.parse(readFileSync(BENCH_SUITE_PATH, "utf8")) as BenchSuiteJson
const assuranceScores: AssuranceScoresFile | null = existsSync(ASSURANCE_SCORES_PATH)
  ? (JSON.parse(readFileSync(ASSURANCE_SCORES_PATH, "utf8")) as AssuranceScoresFile)
  : null
const KERNEL_TCB_LOC = selfRuns.dispD5Summary.tcbLoc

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

const TFB_URL = "https://www.techempower.com/benchmarks/results/round23/ph.json"
const TFB_WEB = "https://www.techempower.com/benchmarks/"
const VERICODING_URL = "https://arxiv.org/pdf/2509.22908#page=9"
const SUITE_README_URL = `${DISP_GITHUB_BLOB}/bench/suite/README.md`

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
const medianNum = (xs: number[]): number => {
  const s = [...xs].sort((a, b) => a - b)
  const mid = Math.floor(s.length / 2)
  return s.length % 2 === 1 ? s[mid]! : (s[mid - 1]! + s[mid]!) / 2
}

function paretoMin2dBy<T>(items: T[], getX: (item: T) => number, getY: (item: T) => number): T[] {
  const sorted = [...items].sort((a, b) => getX(a) - getX(b) || getY(a) - getY(b))
  const out: T[] = []
  let bestY = Infinity
  for (const item of sorted) {
    const y = getY(item)
    if (y < bestY - 1e-9) {
      out.push(item)
      bestY = y
    }
  }
  return out
}

function paretoMinXMaxYBy<T>(items: T[], getX: (item: T) => number, getY: (item: T) => number): T[] {
  const sorted = [...items].sort((a, b) => getX(a) - getX(b) || getY(b) - getY(a))
  const out: T[] = []
  let bestY = -Infinity
  for (const item of sorted) {
    const y = getY(item)
    if (y > bestY + 1e-9) {
      out.push(item)
      bestY = y
    }
  }
  return out
}

function paretoMax2dBy<T>(items: T[], getX: (item: T) => number, getY: (item: T) => number): T[] {
  // Upper-right Pareto frontier (maximize both X and Y), returned ascending in X (descending in Y).
  const sorted = [...items].sort((a, b) => getX(b) - getX(a) || getY(b) - getY(a))
  const rev: T[] = []
  let bestY = -Infinity
  for (const item of sorted) {
    const y = getY(item)
    if (y > bestY + 1e-9) {
      rev.push(item)
      bestY = y
    }
  }
  return rev.reverse()
}

function paretoMin2d(pts: [number, number][]): [number, number][] {
  return paretoMin2dBy(pts, p => p[0], p => p[1])
}

function normalizeSourceFile(raw?: string | null): string | undefined {
  if (!raw) return undefined
  return raw === "bench/helloworld.disp" ? "lib/bench/helloworld.disp" : raw
}

function fmtRps(rps: number): string {
  if (rps >= 1_000_000) return `${(rps / 1_000_000).toFixed(2)}M/s`
  if (rps >= 10_000) return `${Math.round(rps / 1000)}k/s`
  if (rps >= 1_000) return `${(rps / 1000).toFixed(1)}k/s`
  return `${Math.round(rps)}/s`
}

function fmtSec(sec: number): string {
  if (sec < 0.01) return `${(sec * 1000).toFixed(2)} ms`
  if (sec < 0.1) return `${(sec * 1000).toFixed(1)} ms`
  if (sec < 1) return `${Math.round(sec * 1000)} ms`
  if (sec < 10) return `${sec.toFixed(2)} s`
  return `${sec.toFixed(1)} s`
}

function fmtMs(ms: number): string {
  if (ms < 10) return `${ms.toFixed(2)} ms`
  if (ms < 100) return `${ms.toFixed(1)} ms`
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

const suiteD1Count = ["binarytrees", "fannkuchredux", "fasta", "knucleotide", "mandelbrot", "nbody", "pidigits", "regexredux", "revcomp", "spectralnorm"].filter(
  k => suiteJson.runtimeMatrix.some(r => r.task === k),
).length
const suiteD3Count = ["lru", "merkletrees", "coro", "json_serde"].filter(
  k => suiteJson.runtimeMatrix.some(r => r.task === k),
).length
const suiteRtCount = suiteJson.runtimeMatrix.length

const QUALITIES: QualityDef[] = [
  {
    id: "balance",
    label: "Overall Balance",
    short: "Overall",
    question: "Which languages balance speed, memory, code size, startup, change locality, and web latency without collapsing on any axis?",
    why: "Most languages win one benchmark by sacrificing another — fast C takes verbose unsafe code, short scripts run orders of magnitude slower, and provers rarely ship fast binaries. Overall Balance summarizes how close a language gets to the ideal corner across all measured suites.",
    measures: "Mean 0–100 Fixed-Box Dominated Hypervolume across measured execution & build suites (higher = better across coupled dimensions).",
    coMeasured: "Each underlying suite co-measures 2–3 physical dimensions at once (e.g. Speed × Memory × Code Size, Cold × Incremental Rebuild) so you can't game one metric by blowing up another.",
    unitHint: "0–100 composite (higher = closer to ideal corner across trade-offs)",
    explainer:
      "Average of each language's Fixed-Box Dominated Hypervolume scores across its measured suites (Numeric, Web, Dynamic, Startup, Change Locality). Fixed reference bounds mean adding or removing a language never changes anyone else's score.",
    defaultPlot: "overall",
    feeds: "Mean of measured suites (Numeric, Web, Dynamic, Startup, Change Locality)",
  },
  {
    id: "speed",
    label: "Runtime Speed",
    short: "Speed",
    question: "Which languages run CPU-heavy loops, data structures, and parsers fastest on identical hardware?",
    why: "Disp's core bet is that you shouldn't have to rewrite clean specifications in C or Rust just to get native execution speed. Every Numeric and Dynamic task is measured on the same bare-metal host with same-campaign paired GCC -O2 controls.",
    measures: "Geometric mean slowdown vs. the fastest local language per task (1.00× = fastest; lower is better).",
    coMeasured: "Those same local runs co-measure Memory, Gzipped Code Size, and Cold Compile Time.",
    unitHint: "lower × = faster (1.00× = fastest language per task)",
    explainer:
      "Geometric mean slowdown relative to the fastest language on every measured task across local Numeric (10 tasks) and Dynamic & parsing (3–4 tasks), computed from same-campaign paired ratios on identical hardware.",
    defaultPlot: "speed-all",
    feeds: `Local bench/suite Numeric (${suiteD1Count} tasks) + Dynamic & parsing (${suiteD3Count} tasks)`,
    scopes: [
      { id: "all", label: `All (${suiteD1Count + suiteD3Count})`, domains: ["d1", "d3"], note: "Geometric mean across all locally measured Numeric + Dynamic tasks on the same host." },
      { id: "d1", label: `Numeric (${suiteD1Count})`, domains: ["d1"], note: `${suiteD1Count} CPU/memory tasks run locally through bench/suite with identical inputs and oracle checks.` },
      { id: "d3", label: `Dynamic (${suiteD3Count})`, domains: ["d3"], note: "Pointer/allocator/coroutine/parser tasks (LRU, Merkle trees, Coroutine sieve, JSON) run locally through bench/suite." },
    ],
  },
  {
    id: "memory",
    label: "Memory Footprint",
    short: "Memory",
    question: "Which languages use the least working-set RAM under load and at idle?",
    why: "Garbage-collected and JIT runtimes often buy speed with 3–10× memory bloat, hurting cloud density and edge deployment. Disp aims for zero-GC, value-oriented memory layouts that stay lean without manual free().",
    measures: "Peak working-set RAM (wait4 RSS in MB) and idle startup RSS measured directly by bench/suite.",
    coMeasured: "Co-measured alongside Runtime Speed, Code Size, and Cold Startup on the same host.",
    unitHint: "lower MB = leaner working-set RAM",
    explainer:
      "Geometric mean of leanest peak RSS across local Numeric, Dynamic, and Startup workloads. Normalized scores use offsets of 16 MB (Numeric) and 8 MB (Dynamic) to avoid tiny-process noise.",
    defaultPlot: "d1-sm",
    feeds: `Local bench/suite Numeric (${suiteD1Count}) + Dynamic (${suiteD3Count}) + Startup RSS (1)`,
  },
  {
    id: "conciseness",
    label: "Code Size",
    short: "Code Size",
    question: "Which languages express the same algorithms in the smallest gzipped source?",
    why: "Disp exists to make complex systems small enough to hold in your head. Measuring gzipped source size on the exact same implementations shows the real tax between readable specs and low-level code.",
    measures: "Geometric mean of gzipped source bytes across the 10 local Numeric tasks (100 B – 4,000 B log box; lower is better).",
    coMeasured: "Measured directly on the exact source files timed for Speed and Memory in bench/suite.",
    unitHint: "lower B = shorter gzipped source",
    explainer:
      "Geometric mean of the most compact verified implementation per Numeric task in bench/suite (gzipped source bytes).",
    defaultPlot: "d1-ss",
    feeds: "Local bench/suite Numeric tasks (10 tasks: gzipped source bytes)",
  },
  {
    id: "compile",
    label: "Compile Time",
    short: "Compile",
    question: "Which compilers build native code fastest for the runtime speed they deliver?",
    why: "Fast runtime is much less useful if every build takes half a minute. Co-measuring cold compilation alongside execution exposes the real compiler-vs-runtime Pareto frontier.",
    measures: `Paired cold compile latency (ms, 10 ms – 30 s log box; lower is better) across the ${suiteRtCount} local runtime tasks.`,
    coMeasured: "Paired against GCC -O2 in the same campaign alongside runtime speed and RSS.",
    unitHint: "lower ms = faster cold compilation",
    explainer:
      `Geometric mean cold compile time (paired against GCC -O2 on the primary machine) across the ${suiteRtCount} local runtime tasks.`,
    defaultPlot: "speed-compile",
    feeds: `Local bench/suite cold compile times across ${suiteRtCount} tasks`,
  },
  {
    id: "locality",
    label: "Change Locality",
    short: "Locality",
    question: "How fast does each compiler rebuild after a single-file leaf edit as codebases scale?",
    why: "Interactive development depends on incremental edit-rebuild latency across functions, generic instantiations, and nominal type chains — not just tiny single-file benchmarks.",
    measures: "Incremental single-leaf edit rebuild CPU time (ms, 10 ms – 10 s log box) paired with cold build CPU time across scale_funcs, scale_generics, and scale_types.",
    coMeasured: "Co-measures cold rebuild and incremental leaf edit CPU time across multi-module generated suites (D6).",
    unitHint: "lower CPU ms = faster incremental leaf rebuild",
    explainer:
      "2D Dominated Hypervolume over local compile-scaling suites (scale_funcs, scale_generics, scale_types): cold build CPU time × single-leaf incremental edit CPU time.",
    defaultPlot: "d6-loc",
    feeds: "Local bench/suite D6 scaling suites (scale_funcs, scale_generics, scale_types)",
  },
  {
    id: "startup",
    label: "Cold Startup",
    short: "Startup",
    question: "Which languages start a fresh process fastest with the smallest idle footprint?",
    why: "CLI tools, serverless functions, and compiler passes feel sluggish if the runtime takes 50–300 ms just to boot. We track pure cold startup latency alongside minimal boot RSS on the same machine.",
    measures: "Cold process startup time in ms (0.5–500 ms log box) paired with peak RSS (0.5–200 MB log box); lower is better.",
    coMeasured: "Measured directly on local bench/suite helloworld (cold startup ms × idle RSS MB).",
    unitHint: "lower ms + lower idle MB",
    explainer:
      "2D Dominated Hypervolume on local bench/suite helloworld: pure cold process startup time (0.5–500 ms log box) × peak RSS memory (0.5–200 MB log box).",
    defaultPlot: "d4-start",
    feeds: "Local bench/suite helloworld (cold startup ms × idle RSS MB)",
  },
  {
    id: "web",
    label: "Web Throughput & Tail",
    short: "Web Tail",
    question: "Which languages sustain high concurrent HTTP throughput without tail-latency spikes?",
    why: "Real services care as much about worst-case tail latency (GC pauses, scheduler stalls) as peak throughput. Tracking throughput, average latency, and max tail together catches runtimes that look fast on average but spike under load.",
    measures: "Peak realistic HTTP throughput (req/s, higher is better) coupled with average and worst-case max tail latency (ms, lower is better) across JSON, Fortunes, and DB query tasks.",
    coMeasured: "Each TechEmpower Round 23 task co-measures Throughput, Avg Latency, and Max Tail Latency on realistic frameworks only (external 28-core cluster domain).",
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
    why: `Tests only catch bugs you think to test; Disp's ${KERNEL_TCB_LOC}-LOC verified kernel lets proofs guarantee behavior end-to-end. We measure automated spec reach alongside how small the trusted kernel is to audit.`,
    measures: "Automated Vericoding spec pass rate (% of 12,504 specs, higher is better) coupled with auditable trusted kernel size (LOC, smaller is better) and verified runtime speed.",
    coMeasured: "Co-measures Spec Pass Rate, Trusted Kernel Size (LOC), and Verified Speed (languages without a formal verifier score None).",
    unitHint: "higher spec reach % + smaller trusted kernel LOC",
    explainer:
      "Formal verification hypervolume balancing automated Vericoding spec pass rate (12,504 specs), auditable trusted computing base size (TCB LOC), and verified execution speed. Languages without a built-in formal verifier score 0.",
    defaultPlot: "d5-ver",
    feeds: "Vericoding Table 3 (12,504 specs) + audited kernel LOC + Disp 12-theorem pilot",
  },
]

// ─── Language Metadata Registry ──────────────────────────────────────────────

interface LangMeta {
  id: string
  label: string
  family: FamilyId
  hasFormalVerifier?: boolean
  assuranceNote: string
  isDisp?: boolean
  isIdeal?: boolean
  suiteLang?: string
  tfbLangs?: string[]
}

const VALID_FAMILIES = new Set<FamilyId>(["disp", "verified", "systems", "functional", "compiled-gc", "jit", "scripting"])

const LANG_META: LangMeta[] = [
  { id: "c", label: "C (gcc/clang/zig)", family: "systems", assuranceNote: "Manual memory, signed-int & pointer UB allowed (GCC/Clang/Zig cc/TCC)", suiteLang: "c", tfbLangs: ["C"] },
  { id: "cpp", label: "C++ (g++/clang++)", family: "systems", assuranceNote: "Manual/RAII memory, UB allowed (G++/Clang++/Zig c++)", suiteLang: "cpp", tfbLangs: ["C++"] },
  { id: "zig", label: "Zig", family: "systems", assuranceNote: "Manual memory with optional ReleaseSafe bounds/overflow traps vs. ReleaseFast", suiteLang: "zig", tfbLangs: ["Zig"] },
  { id: "rust", label: "Rust", family: "systems", assuranceNote: "Ownership + data-race safe (unsafe blocks & FFI variants scored lower)", suiteLang: "rust", tfbLangs: ["Rust"] },
  { id: "go", label: "Go", family: "compiled-gc", assuranceNote: "Memory-safe GC, static types, goroutines (data races unchecked)", suiteLang: "go", tfbLangs: ["Go"] },
  { id: "csharp", label: "C# (.NET / AOT)", family: "compiled-gc", assuranceNote: "Memory-safe GC, static types, JIT + NativeAOT", suiteLang: "csharp", tfbLangs: ["C#"] },
  { id: "java", label: "Java (JVM/Graal)", family: "jit", assuranceNote: "Memory-safe GC, static types, HotSpot + Graal AOT", suiteLang: "java", tfbLangs: ["Java"] },
  { id: "kotlin", label: "Kotlin", family: "jit", assuranceNote: "Memory-safe GC, null-safe static types (JVM/Native)", suiteLang: "kotlin", tfbLangs: ["Kotlin"] },
  { id: "ocaml", label: "OCaml", family: "functional", assuranceNote: "Memory-safe GC, sound ML static types + ADTs", suiteLang: "ocaml", tfbLangs: ["OCaml"] },
  { id: "haskell", label: "Haskell (GHC)", family: "functional", assuranceNote: "Memory-safe GC, pure static types + typeclasses", suiteLang: "haskell", tfbLangs: ["Haskell"] },
  { id: "fsharp", label: "F# (.NET)", family: "functional", assuranceNote: "Memory-safe GC, ML static types on .NET", suiteLang: "fsharp", tfbLangs: ["F#"] },
  { id: "swift", label: "Swift", family: "compiled-gc", assuranceNote: "ARC memory-safe, sound static types + optionals", suiteLang: "swift", tfbLangs: ["Swift"] },
  { id: "dart", label: "Dart (AOT/JIT)", family: "compiled-gc", assuranceNote: "Memory-safe GC, sound null-safe static types", suiteLang: "dart", tfbLangs: ["Dart"] },
  { id: "nim", label: "Nim", family: "systems", assuranceNote: "ARC/ORC memory-safe compiled static types", suiteLang: "nim", tfbLangs: ["Nim"] },
  { id: "crystal", label: "Crystal", family: "compiled-gc", assuranceNote: "Memory-safe GC, Ruby-like static types (LLVM)", suiteLang: "crystal", tfbLangs: ["Crystal"] },
  { id: "d", label: "D (LDC/DMD)", family: "systems", assuranceNote: "Optional GC + @safe subset (manual/unsafe profiles scored lower)", suiteLang: "d", tfbLangs: ["D"] },
  { id: "julia", label: "Julia", family: "jit", assuranceNote: "Memory-safe GC, dynamic dispatch + LLVM JIT", suiteLang: "julia", tfbLangs: ["Julia"] },
  { id: "elixir", label: "Elixir (BEAM)", family: "functional", assuranceNote: "Memory-safe isolated actors, preemptive BEAM VM", suiteLang: "elixir", tfbLangs: ["Elixir"] },
  { id: "javascript", label: "JavaScript (V8/Bun)", family: "jit", assuranceNote: "Memory-safe GC, dynamic JS + V8/Bun/Deno/QuickJS runtimes", suiteLang: "node", tfbLangs: ["JavaScript"] },
  { id: "typescript", label: "TypeScript", family: "jit", assuranceNote: "Erased static types over JS/Deno/Bun runtime", suiteLang: "typescript", tfbLangs: ["TypeScript"] },
  { id: "lua", label: "Lua / LuaJIT", family: "scripting", assuranceNote: "Memory-safe GC, small embeddable interpreter / tracing JIT", suiteLang: "lua", tfbLangs: ["Lua"] },
  { id: "php", label: "PHP", family: "scripting", assuranceNote: "Memory-safe, dynamic scripting + OPcache JIT", suiteLang: "php", tfbLangs: ["PHP"] },
  { id: "perl", label: "Perl", family: "scripting", assuranceNote: "Memory-safe, dynamic scripting", suiteLang: "perl", tfbLangs: ["Perl"] },
  { id: "python", label: "Python 3", family: "scripting", assuranceNote: "Memory-safe GC, dynamic scripting (CPython/PyPy)", suiteLang: "python", tfbLangs: ["Python"] },
  { id: "ruby", label: "Ruby", family: "scripting", assuranceNote: "Memory-safe GC, dynamic scripting + YJIT", suiteLang: "ruby", tfbLangs: ["Ruby"] },
  { id: "dafny", label: "Dafny (Z3)", family: "verified", hasFormalVerifier: true, assuranceNote: "SMT-verified language; local strict-algo + Z3-verified tracks, ~500k LOC Z3+Boogie TCB", suiteLang: "dafny" },
  { id: "verus", label: "Verus (Rust+Z3)", family: "verified", hasFormalVerifier: true, assuranceNote: "Linear-ghost SMT verifier over Rust; native Rust speed, ~500k+ LOC Z3+rustc TCB", suiteLang: "verus" },
  { id: "lean4", label: "Lean 4", family: "verified", hasFormalVerifier: true, assuranceNote: "Dependent-type prover + C/LLVM compiler; ~6k LOC auditable C++ kernel", suiteLang: "lean4" },
  { id: "blood", label: "Blood", family: "systems", assuranceNote: "Generational-reference memory safety without GC + algebraic effects (LLVM AOT)", suiteLang: "blood" },
  { id: "cakeml", label: "CakeML", family: "verified", hasFormalVerifier: true, assuranceNote: "HOL4 mechanized ML compiler with end-to-end verified machine-code extraction", suiteLang: "cakeml" },
  { id: "omega", label: "Omega", family: "verified", hasFormalVerifier: true, assuranceNote: "sMLTT linear dependent-type native compiler", suiteLang: "omega" },
  { id: "rattle", label: "Rattle", family: "verified", hasFormalVerifier: true, assuranceNote: "AnTT proved Rust dialect combining ownership safety with mechanized type-theory proofs", suiteLang: "rattle" },
  { id: "bend2", label: "Bend 2", family: "verified", hasFormalVerifier: true, assuranceNote: "Dependent-type functional language with Lean-checked BendTT proof kernel (`--verdict`) and native BendRT/C compilation", suiteLang: "bend2" },
  {
    id: "disp-today",
    label: "Disp (today)",
    family: "disp",
    hasFormalVerifier: true,
    assuranceNote: `${KERNEL_TCB_LOC}-LOC Lean/Rocq-proved kernel + 12/12 proof pilot; directly measured via local bench/suite across Numeric (${suiteD1Count}), Dynamic (${suiteD3Count}), Startup, Compile Time, and Change Locality (D6) on shared bare-metal hardware`,
    suiteLang: "disp",
    isDisp: true,
    isIdeal: false,
  },
  {
    id: "disp-ideal",
    label: "Disp (goal)",
    family: "disp",
    hasFormalVerifier: true,
    assuranceNote: `Unmeasured north-star goal: ${KERNEL_TCB_LOC}-LOC verified kernel + clean specs auto-compiling to native AOT matching/beating C and Rust`,
    isDisp: true,
    isIdeal: true,
  },
]

// Auto-discover any newly added local bench/suite/langs/* languages from scores.json
// so onboarding new languages needs zero manual edits here.
if (assuranceScores) {
  const knownSuiteLangs = new Set(LANG_META.map(m => m.suiteLang).filter(Boolean))
  const knownIds = new Set(LANG_META.map(m => m.id))
  for (const [lid, entry] of Object.entries(assuranceScores.languages)) {
    if (knownSuiteLangs.has(lid) || knownIds.has(lid)) continue
    const fam: FamilyId = VALID_FAMILIES.has(entry.family as FamilyId) ? (entry.family as FamilyId) : "systems"
    LANG_META.push({
      id: lid,
      label: entry.label,
      family: fam,
      hasFormalVerifier: entry.is_formal_proof,
      assuranceNote: `Local bench/suite language (${entry.evidence_class}, best profile ${entry.best_profile})`,
      suiteLang: lid,
    })
  }
}

const langMetaById = new Map(LANG_META.map(m => [m.id, m]))
const suiteLangToCanonical = new Map<string, string>()
for (const m of LANG_META) {
  if (m.suiteLang) suiteLangToCanonical.set(m.suiteLang, m.id)
}

interface ResolvedAssurance {
  assurance: number
  assuranceLo: number
  assuranceHi: number
  rangeLo?: number
  rangeHi?: number
  evidenceClass: AssuranceEvidenceClass
  breakdown: AssuranceBreakdown
}

// Model-matched priors for external-only languages not yet onboarded under bench/suite/langs/.
const EXTERNAL_ASSURANCE_PRIORS: Record<string, ResolvedAssurance> = {
  dafny: {
    assurance: 74.5, assuranceLo: 72.9, assuranceHi: 76.1, evidenceClass: "formal-proof",
    breakdown: { lang: 99.0, compiler: 74.5, verification: 100.0, aiAudit: null, raterAgreement: null },
  },
  verus: {
    assurance: 74.5, assuranceLo: 72.9, assuranceHi: 76.1, evidenceClass: "formal-proof",
    breakdown: { lang: 99.0, compiler: 74.5, verification: 100.0, aiAudit: null, raterAgreement: null },
  },
  blood: {
    assurance: 66.0, assuranceLo: 59.0, assuranceHi: 73.0, evidenceClass: "prior-only",
    breakdown: { lang: 72.0, compiler: 66.0, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  cakeml: {
    assurance: 86.0, assuranceLo: 80.0, assuranceHi: 92.0, evidenceClass: "formal-proof",
    breakdown: { lang: 84.0, compiler: 96.0, verification: 85.0, aiAudit: null, raterAgreement: null },
  },
  omega: {
    assurance: 84.0, assuranceLo: 77.0, assuranceHi: 91.0, evidenceClass: "formal-proof",
    breakdown: { lang: 90.0, compiler: 82.0, verification: 80.0, aiAudit: null, raterAgreement: null },
  },
  rattle: {
    assurance: 83.0, assuranceLo: 76.0, assuranceHi: 90.0, evidenceClass: "formal-proof",
    breakdown: { lang: 90.0, compiler: 80.0, verification: 80.0, aiAudit: null, raterAgreement: null },
  },
  bend2: {
    assurance: 76.0, assuranceLo: 68.0, assuranceHi: 84.0, evidenceClass: "formal-proof",
    breakdown: { lang: 96.0, compiler: 76.0, verification: 85.0, aiAudit: null, raterAgreement: null },
  },
  swift: {
    assurance: 63.0, assuranceLo: 56.0, assuranceHi: 70.0, evidenceClass: "prior-only",
    breakdown: { lang: 66.0, compiler: 72.0, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  fsharp: {
    assurance: 60.5, assuranceLo: 53.5, assuranceHi: 67.5, evidenceClass: "prior-only",
    breakdown: { lang: 64.5, compiler: 63.3, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  nim: {
    assurance: 59.5, assuranceLo: 52.5, assuranceHi: 66.5, evidenceClass: "prior-only",
    breakdown: { lang: 61.5, compiler: 71.0, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  kotlin: {
    assurance: 58.0, assuranceLo: 51.0, assuranceHi: 65.0, evidenceClass: "prior-only",
    breakdown: { lang: 64.0, compiler: 63.3, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  dart: {
    assurance: 58.0, assuranceLo: 51.0, assuranceHi: 65.0, evidenceClass: "prior-only",
    breakdown: { lang: 64.0, compiler: 64.0, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  crystal: {
    assurance: 57.5, assuranceLo: 50.5, assuranceHi: 64.5, evidenceClass: "prior-only",
    breakdown: { lang: 62.0, compiler: 71.0, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  elixir: {
    assurance: 55.5, assuranceLo: 48.5, assuranceHi: 62.5, evidenceClass: "prior-only",
    breakdown: { lang: 56.5, compiler: 70.0, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  typescript: {
    assurance: 52.0, assuranceLo: 45.0, assuranceHi: 59.0, evidenceClass: "prior-only",
    breakdown: { lang: 54.0, compiler: 63.3, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  php: {
    assurance: 48.5, assuranceLo: 41.5, assuranceHi: 55.5, evidenceClass: "prior-only",
    breakdown: { lang: 50.5, compiler: 62.0, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  perl: {
    assurance: 49.0, assuranceLo: 42.0, assuranceHi: 56.0, evidenceClass: "prior-only",
    breakdown: { lang: 50.5, compiler: 68.0, verification: 30.0, aiAudit: null, raterAgreement: null },
  },
  "disp-ideal": {
    assurance: 98.5, assuranceLo: 97.5, assuranceHi: 99.0, evidenceClass: "formal-proof",
    breakdown: { lang: 99.0, compiler: 98.5, verification: 100.0, aiAudit: null, raterAgreement: null },
  },
}

function getLangAssurance(langId: string): ResolvedAssurance {
  const meta = langMetaById.get(langId)
  const localRec = meta?.suiteLang ? assuranceScores?.languages[meta.suiteLang] : undefined
  if (localRec) {
    return {
      assurance: localRec.assurance,
      assuranceLo: localRec.assurance_lo,
      assuranceHi: localRec.assurance_hi,
      rangeLo: localRec.range_lo,
      rangeHi: localRec.range_hi,
      evidenceClass: localRec.evidence_class,
      breakdown: {
        lang: localRec.breakdown.lang,
        compiler: localRec.breakdown.compiler,
        verification: localRec.breakdown.verification,
        aiAudit: localRec.breakdown.ai_audit,
        raterAgreement: localRec.breakdown.rater_agreement,
      },
    }
  }
  return (
    EXTERNAL_ASSURANCE_PRIORS[langId] ?? {
      assurance: 50.0,
      assuranceLo: 43.0,
      assuranceHi: 57.0,
      evidenceClass: "prior-only",
      breakdown: { lang: 50.0, compiler: 65.0, verification: 30.0, aiAudit: null, raterAgreement: null },
    }
  )
}

function getCellAssurance(
  langId: string,
  suiteLang: string,
  backend: string,
  profile: string,
  cellId: string,
  badges: string[] = [],
): { assurance: number; lo: number; hi: number; evidenceClass: AssuranceEvidenceClass } {
  const exact = assuranceScores?.cells?.[cellId]
  if (exact) return { assurance: exact.assurance, lo: exact.lo, hi: exact.hi, evidenceClass: exact.evidence_class }
  const prof = assuranceScores?.profiles?.[`${suiteLang}:${backend}:${profile}`]
  if (prof) {
    // Adjust if variant carries unsafe/ffi badges not already reflected in profile.
    const penalty = badges.includes("unsafe") || badges.some(b => b.startsWith("ffi:")) ? 12.0 : 0.0
    return {
      assurance: +(Math.max(10, prof.assurance - penalty)).toFixed(1),
      lo: +(Math.max(5, prof.assurance_lo - penalty)).toFixed(1),
      hi: +(Math.max(15, prof.assurance_hi - penalty)).toFixed(1),
      evidenceClass: prof.evidence_class,
    }
  }
  const lg = getLangAssurance(langId)
  return { assurance: lg.assurance, lo: lg.assuranceLo, hi: lg.assuranceHi, evidenceClass: lg.evidenceClass }
}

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

// ─── Local Bench Suite Loader (D1 Numeric, D3 Dynamic, D4 Startup, D6 Locality, Compile Time) ───

const D1_TASKS: { key: string; name: string; summary: string }[] = [
  { key: "binarytrees", name: "binary-trees", summary: "Allocate, traverse, and free binary tree nodes (allocator & GC stress)." },
  { key: "fannkuchredux", name: "fannkuch-redux", summary: "Indexed array prefix-reversals across permutations (tight integer loops)." },
  { key: "fasta", name: "fasta", summary: "Generate and write weighted random DNA sequences (streaming I/O + PRNG)." },
  { key: "knucleotide", name: "k-nucleotide", summary: "Count DNA k-mer frequencies with hash tables over byte streams." },
  { key: "mandelbrot", name: "mandelbrot", summary: "Compute a Mandelbrot bitmap (floating-point throughput)." },
  { key: "nbody", name: "n-body", summary: "Symplectic N-body planetary orbit integration (double-precision FP)." },
  { key: "pidigits", name: "pidigits", summary: "Stream digits of pi using arbitrary-precision integer arithmetic." },
  { key: "regexredux", name: "regex-redux", summary: "Match DNA patterns and apply substitutions over a sequence." },
  { key: "revcomp", name: "reverse-complement", summary: "Read DNA sequences from stdin and output reverse-complement lines." },
  { key: "spectralnorm", name: "spectral-norm", summary: "Eigenvalue approximation via dense matrix-vector products (FP loops)." },
]

const D3_SPECS: { key: "lru" | "merkletrees" | "coro" | "json_serde"; name: string; summary: string }[] = [
  { key: "lru", name: "LRU Cache", summary: "O(1) hash-map + doubly-linked list cache under random LCG hits & evictions." },
  { key: "merkletrees", name: "Merkle Trees", summary: "Build, hash, and verify dynamic binary trees with mixed long-lived and transient lifetimes." },
  { key: "coro", name: "Coroutine Prime Sieve", summary: "McIlroy daisy-chained coroutine/generator filter pipeline producing prime numbers." },
  { key: "json_serde", name: "JSON Parse & Serialize", summary: "Parse a structured JSON document into an AST and serialize it back to text." },
]

const D6_SPECS: { key: "scale_funcs" | "scale_generics" | "scale_types"; field: "scaleFuncs" | "scaleGenerics" | "scaleTypes"; name: string; summary: string }[] = [
  { key: "scale_funcs", field: "scaleFuncs", name: "Function Scaling (Cold & Leaf Edit)", summary: "Multi-module N-function cold compile and single-leaf incremental rebuild CPU time." },
  { key: "scale_generics", field: "scaleGenerics", name: "Generics Scaling (Cold & Leaf Edit)", summary: "Parametric generic/functor instantiation cold build and single-leaf rebuild CPU time." },
  { key: "scale_types", field: "scaleTypes", name: "Nominal Types + Kernel Proofs Scaling", summary: "Chained nominal wrapper types (plus kernel-checked proof leaves on Disp & Lean 4) cold and leaf rebuild CPU time." },
]

const D1_MEM_FLOOR = 16
const D1_MEM_MAX = 1600
const D1_GZ_MIN = 100
const D1_GZ_MAX = 4000
const D3_MEM_FLOOR = 8
const D3_MEM_MAX = 800
const D4_TIME_LO = 0.5
const D4_TIME_HI = 500
const D4_MEM_LO = 0.5
const D4_MEM_HI = 200
const D6_COLD_LO = 10
const D6_COLD_HI = 30_000
const D6_LEAF_LO = 10
const D6_LEAF_HI = 10_000
const COMP_LO = 10
const COMP_HI = 30_000

interface LocalSub {
  task: string
  langId: string
  id: string
  backend: string
  backendLabel: string
  profile: string
  track: string
  variant?: string
  badges: string[]
  safe: boolean
  assurance: number
  assuranceLo: number
  assuranceHi: number
  assuranceClass: AssuranceEvidenceClass
  effMs: number
  elapsedSec: number
  jitSteadyMs: number | null
  jitClass: string | null
  warmMs: number
  warmElapsedSec: number
  memMb: number
  gzBytes: number
  compileMs: number | null
  compileRssMb: number | null
  insRatio: number | null
  binaryBytes: number | null
  sourceFile: string | null
}

function loadLocalSuite() {
  const matrixByTask = new Map(suiteJson.runtimeMatrix.map(r => [r.task, r]))
  const primaryCard = suiteJson.machineScorecard.find(m => m.machine === suiteJson.primaryMachine) ?? suiteJson.machineScorecard[0]
  const suiteNoisy = (primaryCard?.noiseVerdict ?? "NO_DATA") === "NOISY"

  function extractSubs(taskKey: string): LocalSub[] {
    const row = matrixByTask.get(taskKey)
    if (!row || !row.gccMs || row.gccMs <= 0) return []
    const gccBaseMs = row.gccMs
    const rawVars: SuiteVariant[] =
      row.variants && row.variants.length > 0
        ? row.variants
        : Object.entries(row.cells).map(([bkd, c]) => {
            const pMatch = suiteJson.pareto.find(p => p.backend === bkd)
            return {
              id: `${taskKey}:${pMatch?.lang ?? bkd}:${bkd}:opt:${c.track ?? "strict-algo"}`,
              lang: pMatch?.lang ?? bkd,
              backend: bkd,
              backendLabel: pMatch?.label ?? bkd,
              profile: "opt",
              track: c.track ?? "strict-algo",
              badges: c.badges ?? [],
              ms: c.ms,
              ratio: c.ratio ?? 0,
              ratioCi95: c.ratioCi95,
              compileMs: c.compileMs,
              rssMb: c.rssMb,
              gzBytes: c.gzBytes ?? null,
              loc: c.loc ?? null,
              binaryBytes: c.binaryBytes ?? null,
              sourceFile: c.sourceFile ?? null,
              jitSteadyMs: c.jitSteadyMs ?? null,
              jitClass: c.jitClass ?? null,
              insRatio: c.insRatio ?? null,
              compileRssMb: c.compileRssMb ?? null,
            }
          })
    const out: LocalSub[] = []
    for (const v of rawVars) {
      const langId = suiteLangToCanonical.get(v.lang)
      if (!langId) continue
      if (!Number.isFinite(v.ratio) || v.ratio <= 0) continue
      const effMs = gccBaseMs * v.ratio
      const cellFallback = v.track === "strict-algo" && v.profile === "opt" ? row.cells[v.backend] : undefined
      const rawJit = v.jitSteadyMs ?? cellFallback?.jitSteadyMs ?? null
      const jitSteadyMs = typeof rawJit === "number" && Number.isFinite(rawJit) && rawJit > 0 ? rawJit : null
      const jitClass = jitSteadyMs != null ? (v.jitClass ?? cellFallback?.jitClass ?? null) : null
      const rawIns = v.insRatio ?? cellFallback?.insRatio ?? null
      const insRatio = typeof rawIns === "number" && Number.isFinite(rawIns) && rawIns > 0 ? rawIns : null
      const rawCompRss = v.compileRssMb ?? cellFallback?.compileRssMb ?? null
      const compileRssMb = typeof rawCompRss === "number" && Number.isFinite(rawCompRss) && rawCompRss > 0 ? rawCompRss : null
      const warmMs = jitSteadyMs ?? effMs
      const memMb = Math.max(0.2, v.rssMb ?? 1.0)
      const gzBytes = Math.max(100, v.gzBytes ?? 400)
      const badges = v.badges ?? []
      const safe = !badges.includes("unsafe") && !badges.some(b => b.startsWith("ffi:"))
      const cellAssur = getCellAssurance(langId, v.lang, v.backend, v.profile, v.id, badges)
      out.push({
        task: taskKey,
        langId,
        id: v.id,
        backend: v.backend,
        backendLabel: v.backendLabel,
        profile: v.profile,
        track: v.track,
        ...(v.variant ? { variant: v.variant } : {}),
        badges,
        safe,
        assurance: cellAssur.assurance,
        assuranceLo: cellAssur.lo,
        assuranceHi: cellAssur.hi,
        assuranceClass: cellAssur.evidenceClass,
        effMs,
        elapsedSec: effMs / 1000,
        jitSteadyMs,
        jitClass,
        warmMs,
        warmElapsedSec: warmMs / 1000,
        memMb,
        gzBytes,
        compileMs: v.compileMs,
        compileRssMb,
        insRatio,
        binaryBytes: v.binaryBytes,
        sourceFile: normalizeSourceFile(v.sourceFile) ?? null,
      })
    }
    return out
  }

  // Startup & paired compile lookups per (langId, backend, profile) for co-measured Performance frontiers
  const hwSubsAll = extractSubs("helloworld")
  const hwStartByLbp = new Map<string, number>()
  const hwStartByLb = new Map<string, number>()
  const hwStartByLang = new Map<string, number>()
  for (const s of hwSubsAll) {
    hwStartByLbp.set(`${s.langId}:${s.backend}:${s.profile}`, s.effMs)
    const lbk = `${s.langId}:${s.backend}`
    if (!hwStartByLb.has(lbk) || s.effMs < hwStartByLb.get(lbk)!) hwStartByLb.set(lbk, s.effMs)
    const prev = hwStartByLang.get(s.langId)
    if (prev == null || s.effMs < prev) hwStartByLang.set(s.langId, s.effMs)
  }
  hwStartByLang.set("disp-ideal", 0.5)

  const paretoCompByLbp = new Map<string, number>()
  for (const p of suiteJson.pareto) {
    const lid = suiteLangToCanonical.get(p.lang)
    if (lid && p.medianCompileMs != null && p.medianCompileMs > 0) {
      paretoCompByLbp.set(`${lid}:${p.backend}:${p.mode}`, p.medianCompileMs)
    }
  }

  interface SubPerfDetail {
    perf: number
    spdN: number
    memN: number
    stN: number | null
    cmpN: number
    stMs: number | null
    compMs: number
    sec: number
    speedRatio: number
    warmMeasured: boolean
  }
  const subPerfDetail = (s: LocalSub, tBest: number, useWarm: boolean, fallbackCompMs?: number | null): SubPerfDetail => {
    const warmMeasured = useWarm && s.jitSteadyMs != null
    const sec = warmMeasured ? s.warmElapsedSec : s.elapsedSec
    const speedRatio = Math.max(1.0, sec / Math.max(1e-9, tBest))
    const spdN = normMinLog(speedRatio, 1, 100) * 100
    const memN = normMinLog(s.memMb + D1_MEM_FLOOR, D1_MEM_FLOOR, D1_MEM_MAX) * 100
    const stMs =
      hwStartByLbp.get(`${s.langId}:${s.backend}:${s.profile}`) ??
      hwStartByLb.get(`${s.langId}:${s.backend}`) ??
      hwStartByLang.get(s.langId) ??
      null
    const stN = stMs != null ? normMinLog(stMs, D4_TIME_LO, D4_TIME_HI) * 100 : null
    let compMs = s.compileMs ?? paretoCompByLbp.get(`${s.langId}:${s.backend}:${s.profile}`) ?? fallbackCompMs ?? null
    if (compMs == null) {
      // Non-AOT runtime: price JIT warmup overhead (cold - steady) or cold startup latency.
      const jitDelta = s.jitSteadyMs != null ? Math.max(0, s.effMs - s.jitSteadyMs) : 0
      compMs = Math.max(stMs ?? 10, jitDelta)
    }
    const cmpN = normMinLog(compMs, COMP_LO, COMP_HI) * 100
    const parts: [number, number][] = [
      [spdN, 0.5],
      [memN, 0.2],
      ...(stN != null ? [[stN, 0.15] as [number, number]] : []),
      [cmpN, 0.15],
    ]
    const wSum = parts.reduce((acc, [, w]) => acc + w, 0)
    const perf = parts.reduce((acc, [v, w]) => acc + v * w, 0) / wSum
    return { perf, spdN, memN, stN, cmpN, stMs, compMs, sec, speedRatio, warmMeasured }
  }

  const toTaskPick = (s: LocalSub, d: SubPerfDetail): FrontierTaskPick => ({
    task: s.task,
    variantId: s.id,
    backendLabel: s.backendLabel,
    variant: s.variant ? `${s.variant} (${s.track})` : `${s.profile} (${s.track})`,
    track: s.track,
    elapsedSec: +d.sec.toFixed(4),
    speedRatio: +d.speedRatio.toFixed(2),
    ...(d.warmMeasured ? { warmMeasured: true } : {}),
    memMb: +s.memMb.toFixed(2),
    gzBytes: s.gzBytes,
    compileMs: d.compMs != null ? +d.compMs.toFixed(1) : null,
    startupMs: d.stMs != null ? +d.stMs.toFixed(2) : null,
    assurance: s.assurance,
    assuranceLo: s.assuranceLo,
    assuranceHi: s.assuranceHi,
    assuranceClass: s.assuranceClass,
    perfScore: +d.perf.toFixed(1),
    speedScore: +d.spdN.toFixed(1),
    ramScore: +d.memN.toFixed(1),
    startupScore: d.stN != null ? +d.stN.toFixed(1) : null,
    compileScore: +d.cmpN.toFixed(1),
    ...(s.sourceFile ? { sourceFile: s.sourceFile } : {}),
  })

  // ── D1: Numeric & Systems (10 tasks) ───────────────────────────────────────
  const d1SubsByLangTask = new Map<string, Map<string, LocalSub[]>>()
  const d1BestSecByTask = new Map<string, number>()
  const activeD1Tasks = D1_TASKS.filter(t => matrixByTask.has(t.key))

  for (const t of activeD1Tasks) {
    const subs = extractSubs(t.key)
    for (const s of subs) {
      const prev = d1BestSecByTask.get(t.key) ?? Infinity
      if (s.elapsedSec < prev) d1BestSecByTask.set(t.key, s.elapsedSec)
      let byTask = d1SubsByLangTask.get(s.langId)
      if (!byTask) {
        byTask = new Map()
        d1SubsByLangTask.set(s.langId, byTask)
      }
      let arr = byTask.get(t.key)
      if (!arr) {
        arr = []
        byTask.set(t.key, arr)
      }
      arr.push(s)
    }
  }

  // Disp (goal) north-star target on D1
  const dispIdealD1 = new Map<string, LocalSub[]>()
  for (const t of activeD1Tasks) {
    const tBest = d1BestSecByTask.get(t.key) ?? 0.01
    dispIdealD1.set(t.key, [
      {
        task: t.key,
        langId: "disp-ideal",
        id: `${t.key}:disp-ideal:goal`,
        backend: "disp-goal",
        backendLabel: "Disp (goal)",
        profile: "opt",
        track: "verified",
        badges: [],
        safe: true,
        assurance: 98.5,
        assuranceLo: 97.5,
        assuranceHi: 99.0,
        assuranceClass: "formal-proof",
        effMs: tBest * 1000,
        elapsedSec: tBest,
        jitSteadyMs: null,
        jitClass: null,
        warmMs: tBest * 1000,
        warmElapsedSec: tBest,
        memMb: 2.0,
        gzBytes: 520,
        compileMs: 150,
        compileRssMb: null,
        insRatio: null,
        binaryBytes: null,
        sourceFile: null,
      },
    ])
  }
  d1SubsByLangTask.set("disp-ideal", dispIdealD1)

  function scoreLangD1(langId: string): {
    stats: D1Stats
    taskEntries: Record<string, TaskEntry>
    speedRatios: number[]
    warmSpeedRatios: number[] | null
    memNorm: number
    frontierDetails: LangFrontierDetails["frontiers"]
    fastestPicks: FrontierTaskPick[]
    warmFastestPicks: FrontierTaskPick[] | null
    compactPicks: FrontierTaskPick[]
    leanestPicks: FrontierTaskPick[]
  } | null {
    const byTask = d1SubsByLangTask.get(langId)
    if (!byTask || byTask.size < activeD1Tasks.length) return null

    const hasJit = activeD1Tasks.some(t => (byTask.get(t.key) ?? []).some(s => s.jitSteadyMs != null))
    const taskHvs: number[] = []
    const taskWarmHvs: number[] = []
    const taskHv1pts: number[] = []
    const fastestSpeeds: number[] = []
    const warmFastestSpeeds: number[] = []
    const compactGzs: number[] = []
    const fastestGzs: number[] = []
    const leanestMems: number[] = []
    const fastestMems: number[] = []
    const memNorms: number[] = []
    const speedRatios: number[] = []
    const warmSpeedRatios: number[] = []
    const fastestPicks: FrontierTaskPick[] = []
    const warmFastestPicks: FrontierTaskPick[] = []
    const compactPicks: FrontierTaskPick[] = []
    const leanestPicks: FrontierTaskPick[] = []
    const taskEntries: Record<string, TaskEntry> = {}
    let totalSubs = 0

    for (const t of activeD1Tasks) {
      const subs = byTask.get(t.key)!
      const tBest = d1BestSecByTask.get(t.key)!
      totalSubs += subs.length
      const pts: [number, number, number][] = subs.map(s => [
        normMinLog(s.elapsedSec, tBest, tBest * 100),
        normMinLog(s.memMb + D1_MEM_FLOOR, D1_MEM_FLOOR, D1_MEM_MAX),
        normMinLog(s.gzBytes, D1_GZ_MIN, D1_GZ_MAX),
      ])
      const taskHv = rootPct(hv3d(pts), 3)
      const bestSingle = Math.max(...pts.map(p => rootPct(hv3d([p]), 3)))
      taskHvs.push(taskHv)
      taskHv1pts.push(bestSingle)

      if (hasJit) {
        const wPts: [number, number, number][] = subs.map(s => [
          normMinLog(s.warmElapsedSec, tBest, tBest * 100),
          normMinLog(s.memMb + D1_MEM_FLOOR, D1_MEM_FLOOR, D1_MEM_MAX),
          normMinLog(s.gzBytes, D1_GZ_MIN, D1_GZ_MAX),
        ])
        taskWarmHvs.push(rootPct(hv3d(wPts), 3))
        const wFastest = subs.reduce((a, b) => (a.warmElapsedSec <= b.warmElapsedSec ? a : b))
        const wRatio = Math.max(1.0, wFastest.warmElapsedSec / tBest)
        warmFastestSpeeds.push(wRatio)
        warmSpeedRatios.push(wRatio)
        if (langId !== "disp-ideal") warmFastestPicks.push(toTaskPick(wFastest, subPerfDetail(wFastest, tBest, true)))
      }

      const fastest = subs.reduce((a, b) => (a.elapsedSec <= b.elapsedSec ? a : b))
      const compact = subs.reduce((a, b) => (a.gzBytes <= b.gzBytes ? a : b))
      const leanest = subs.reduce((a, b) => (a.memMb <= b.memMb ? a : b))
      if (langId !== "disp-ideal") {
        fastestPicks.push(toTaskPick(fastest, subPerfDetail(fastest, tBest, false)))
        compactPicks.push(toTaskPick(compact, subPerfDetail(compact, tBest, false)))
        leanestPicks.push(toTaskPick(leanest, subPerfDetail(leanest, tBest, false)))
      }
      const spdRatio = Math.max(1.0, fastest.elapsedSec / tBest)
      fastestSpeeds.push(spdRatio)
      speedRatios.push(spdRatio)
      compactGzs.push(compact.gzBytes)
      fastestGzs.push(fastest.gzBytes)
      leanestMems.push(leanest.memMb)
      fastestMems.push(fastest.memMb)
      memNorms.push(normMinLog(leanest.memMb + D1_MEM_FLOOR, D1_MEM_FLOOR, D1_MEM_MAX) * 100)

      if (langId === "disp-ideal") {
        taskEntries[`d1:${t.key}`] = {
          benchmarkId: `d1:${t.key}`,
          hv: taskHv,
          primaryVal: +fastest.elapsedSec.toFixed(4),
          primaryDisplay: `${fmtSec(fastest.elapsedSec)} goal`,
          secondaryDisplay: `1.00× target · ${fastest.gzBytes} B`,
          speedRatio: 1.0,
          memMb: fastest.memMb,
          gzBytes: fastest.gzBytes,
          variant: "Goal target (unmeasured)",
          provenance: { kind: "local", label: "Unmeasured goal target", cellId: `disp-ideal:d1:${t.key}` },
        }
      } else {
        const varLabel = fastest.variant
          ? `${fastest.backendLabel} · ${fastest.variant} (${fastest.track})`
          : `${fastest.backendLabel} (${fastest.profile}, ${fastest.track})`
        taskEntries[`d1:${t.key}`] = {
          benchmarkId: `d1:${t.key}`,
          hv: taskHv,
          primaryVal: +fastest.elapsedSec.toFixed(4),
          primaryDisplay: fmtSec(fastest.elapsedSec),
          secondaryDisplay: `${spdRatio < 10 ? spdRatio.toFixed(2) : spdRatio.toFixed(1)}× · ${fmtMb(fastest.memMb)} · ${fastest.gzBytes} B`,
          speedRatio: +spdRatio.toFixed(2),
          memMb: +fastest.memMb.toFixed(1),
          gzBytes: fastest.gzBytes,
          compileMs: fastest.compileMs ?? undefined,
          variant: varLabel,
          calibrated: false,
          provenance: {
            kind: "local",
            label: `${fastest.backendLabel} · ${fastest.track}`,
            cellId: fastest.id,
            ...(fastest.sourceFile ? { sourceFile: fastest.sourceFile } : {}),
          },
          compactGzBytes: compact.gzBytes,
        }
      }
    }

    const lambdas = [0, 0.1, 0.25, 0.45, 0.65, 0.85, 1]
    const psLambdas = [0, 0.05, 0.12, 0.22, 0.35, 0.5, 0.65, 0.8, 0.92, 1]

    const summarizeDot = (
      x: number,
      y: number,
      lambda: number,
      picks: { s: LocalSub; d: SubPerfDetail }[],
      includeAssur = false,
    ): FrontierDotDetail => {
      const n = picks.length || 1
      const avg = (xs: number[]) => +(xs.reduce((a, b) => a + b, 0) / xs.length).toFixed(1)
      const stScores = picks.map(p => p.d.stN).filter((v): v is number => v != null)
      const stMsVals = picks.map(p => p.d.stMs).filter((v): v is number => v != null && v > 0)
      const cmpMsVals = picks.map(p => p.d.compMs).filter(v => v > 0)
      const gmGz = Math.round(geoMean(picks.map(p => p.s.gzBytes)))
      return {
        x,
        y,
        lambda,
        perf: avg(picks.map(p => p.d.perf)),
        speedScore: avg(picks.map(p => p.d.spdN)),
        ramScore: avg(picks.map(p => p.d.memN)),
        startupScore: stScores.length ? avg(stScores) : null,
        compileScore: avg(picks.map(p => p.d.cmpN)),
        sizeScore: +(normMinLog(gmGz, D1_GZ_MIN, D1_GZ_MAX) * 100).toFixed(1),
        speedRatio: +geoMean(picks.map(p => p.d.speedRatio)).toFixed(2),
        memMb: +geoMean(picks.map(p => p.s.memMb)).toFixed(1),
        gzBytes: gmGz,
        startupMs: stMsVals.length ? +geoMean(stMsVals).toFixed(2) : null,
        compileMs: cmpMsVals.length ? +geoMean(cmpMsVals).toFixed(1) : null,
        ...(includeAssur
          ? {
              assurance: +(picks.reduce((a, p) => a + p.s.assurance, 0) / n).toFixed(1),
              assuranceLo: +(picks.reduce((a, p) => a + p.s.assuranceLo, 0) / n).toFixed(1),
              assuranceHi: +(picks.reduce((a, p) => a + p.s.assuranceHi, 0) / n).toFixed(1),
            }
          : {}),
        tasks: picks.map(p => toTaskPick(p.s, p.d)),
      }
    }

    const buildFrontiers = (useWarm: boolean): {
      ss: FrontierDotDetail[]
      sm: FrontierDotDetail[]
      ps: FrontierDotDetail[]
      pa: FrontierDotDetail[]
    } => {
      const rawSS: FrontierDotDetail[] = []
      const rawSM: FrontierDotDetail[] = []
      for (const lam of lambdas) {
        const ssPicks: { s: LocalSub; d: SubPerfDetail }[] = []
        const smPicks: { s: LocalSub; d: SubPerfDetail }[] = []
        for (const t of activeD1Tasks) {
          const subs = byTask.get(t.key)!
          const tBest = d1BestSecByTask.get(t.key)!
          let bestSS = subs[0]!
          let bestSSObj = Infinity
          let bestSM = subs[0]!
          let bestSMObj = Infinity
          for (const s of subs) {
            const sec = useWarm ? s.warmElapsedSec : s.elapsedSec
            const lt = Math.log10(Math.max(1, sec / tBest))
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
          ssPicks.push({ s: bestSS, d: subPerfDetail(bestSS, tBest, useWarm) })
          smPicks.push({ s: bestSM, d: subPerfDetail(bestSM, tBest, useWarm) })
        }
        const ssX = Math.round(geoMean(ssPicks.map(p => p.s.gzBytes)))
        const ssY = +geoMean(ssPicks.map(p => p.d.speedRatio)).toFixed(2)
        const smX = +geoMean(smPicks.map(p => p.s.memMb)).toFixed(1)
        const smY = +geoMean(smPicks.map(p => p.d.speedRatio)).toFixed(2)
        rawSS.push(summarizeDot(ssX, ssY, lam, ssPicks))
        rawSM.push(summarizeDot(smX, smY, lam, smPicks))
      }
      const rawPS: FrontierDotDetail[] = []
      const rawPA: FrontierDotDetail[] = []
      for (const lam of psLambdas) {
        const psPicks: { s: LocalSub; d: SubPerfDetail }[] = []
        const paPicks: { s: LocalSub; d: SubPerfDetail }[] = []
        for (const t of activeD1Tasks) {
          const subs = byTask.get(t.key)!
          const tBest = d1BestSecByTask.get(t.key)!
          let bestSub = subs[0]!
          let bestDetail = subPerfDetail(bestSub, tBest, useWarm)
          let bestObj = Infinity
          let bestPaSub = subs[0]!
          let bestPaDetail = bestDetail
          let bestPaObj = -Infinity
          for (const s of subs) {
            const det = subPerfDetail(s, tBest, useWarm)
            const p = det.perf
            const gzBad = Math.log10(Math.max(100, s.gzBytes) / 100) / Math.log10(40)
            const obj = lam * ((100 - p) / 100) + (1 - lam) * gzBad
            if (obj < bestObj) {
              bestObj = obj
              bestSub = s
              bestDetail = det
            }
            const paObj = lam * p + (1 - lam) * s.assurance
            if (paObj > bestPaObj) {
              bestPaObj = paObj
              bestPaSub = s
              bestPaDetail = det
            }
          }
          psPicks.push({ s: bestSub, d: bestDetail })
          paPicks.push({ s: bestPaSub, d: bestPaDetail })
        }
        const psX = Math.round(geoMean(psPicks.map(p => p.s.gzBytes)))
        const psY = +(psPicks.reduce((a, p) => a + p.d.perf, 0) / psPicks.length).toFixed(1)
        const paX = +(paPicks.reduce((a, p) => a + p.s.assurance, 0) / paPicks.length).toFixed(1)
        const paY = +(paPicks.reduce((a, p) => a + p.d.perf, 0) / paPicks.length).toFixed(1)
        rawPS.push(summarizeDot(psX, psY, lam, psPicks))
        rawPA.push(summarizeDot(paX, paY, lam, paPicks, true))
      }
      return {
        ss: paretoMin2dBy(rawSS, p => p.x, p => p.y),
        sm: paretoMin2dBy(rawSM, p => p.x, p => p.y),
        ps: paretoMinXMaxYBy(rawPS, p => p.x, p => p.y),
        pa: paretoMax2dBy(rawPA, p => p.x, p => p.y),
      }
    }
    const coldFront = buildFrontiers(false)
    const warmFront = hasJit ? buildFrontiers(true) : null
    const toPairs = (dots: FrontierDotDetail[]): [number, number][] => dots.map(d => [d.x, d.y])
    const bestPerfCold = coldFront.ps.length > 0 ? coldFront.ps[coldFront.ps.length - 1]!.y : undefined
    const bestPerfWarm = warmFront && warmFront.ps.length > 0 ? warmFront.ps[warmFront.ps.length - 1]!.y : undefined

    const frontierDetails: LangFrontierDetails["frontiers"] = {
      ps: coldFront.ps,
      pa: coldFront.pa,
      ss: coldFront.ss,
      sm: coldFront.sm,
      ...(hasJit && warmFront
        ? {
            psWarm: warmFront.ps,
            paWarm: warmFront.pa,
            ssWarm: warmFront.ss,
            smWarm: warmFront.sm,
          }
        : {}),
    }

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
        frontierSS: toPairs(coldFront.ss),
        frontierSM: toPairs(coldFront.sm),
        frontierPS: toPairs(coldFront.ps),
        frontierPA: toPairs(coldFront.pa),
        ...(bestPerfCold != null ? { bestPerf: bestPerfCold } : {}),
        ...(hasJit && warmFront
          ? {
              warmFastestSpeed: +geoMean(warmFastestSpeeds).toFixed(2),
              warmHv: mean(taskWarmHvs),
              frontierSSWarm: toPairs(warmFront.ss),
              frontierSMWarm: toPairs(warmFront.sm),
              frontierPSWarm: toPairs(warmFront.ps),
              frontierPAWarm: toPairs(warmFront.pa),
              ...(bestPerfWarm != null ? { bestPerfWarm } : {}),
            }
          : {}),
      },
      taskEntries,
      speedRatios,
      warmSpeedRatios: hasJit ? warmSpeedRatios : null,
      memNorm: mean(memNorms),
      frontierDetails,
      fastestPicks,
      warmFastestPicks: hasJit ? warmFastestPicks : null,
      compactPicks,
      leanestPicks,
    }
  }

  const variantsByBenchmark: Record<string, BenchmarkVariantRow[]> = {}
  const d1TaskMetas: BenchmarkTaskMeta[] = []
  for (const t of activeD1Tasks) {
    const tBest = d1BestSecByTask.get(t.key) ?? 0.01
    const rows: BenchmarkVariantRow[] = []
    const seenLangs = new Set<string>()
    for (const [langId, byTask] of d1SubsByLangTask.entries()) {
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
        rows.push({
          id: s.id,
          langId,
          langLabel: meta.label,
          family: meta.family,
          assurance: s.assurance,
          assuranceLo: s.assuranceLo,
          assuranceHi: s.assuranceHi,
          assuranceClass: s.assuranceClass,
          ...(meta.isDisp ? { isDisp: true } : {}),
          ...(s === bestSub ? { isBestForLang: true } : {}),
          variant: s.variant
            ? `${s.backendLabel} · ${s.variant} (${s.track})`
            : `${s.backendLabel} · ${s.profile} (${s.track})`,
          track: s.track,
          ...(s.badges.length > 0 ? { badges: s.badges } : {}),
          safe: s.safe,
          elapsedSec: +s.elapsedSec.toFixed(4),
          memMb: +s.memMb.toFixed(2),
          gzBytes: s.gzBytes,
          ...(s.compileMs != null ? { compileMs: s.compileMs } : {}),
          ...(s.compileRssMb != null ? { compileRssMb: +s.compileRssMb.toFixed(1) } : {}),
          ...(s.insRatio != null ? { insRatio: +s.insRatio.toFixed(2) } : {}),
          ...(s.binaryBytes != null ? { binaryBytes: s.binaryBytes } : {}),
          speedRatio: +ratio.toFixed(2),
          ...(s.jitSteadyMs != null
            ? {
                jitSteadyMs: +s.jitSteadyMs.toFixed(2),
                ...(s.jitClass ? { jitClass: s.jitClass } : {}),
                warmElapsedSec: +s.warmElapsedSec.toFixed(4),
                warmSpeedRatio: +Math.max(1.0, s.warmElapsedSec / tBest).toFixed(2),
              }
            : {}),
          hv,
          ...(s.sourceFile ? { sourceFile: s.sourceFile } : {}),
          provenance: {
            kind: "local",
            label: `${s.backendLabel} (${s.profile})`,
          },
        })
      }
    }
    rows.sort((a, b) => (a.elapsedSec ?? Infinity) - (b.elapsedSec ?? Infinity))
    variantsByBenchmark[`d1:${t.key}`] = rows
    const winners: BenchmarkWinner[] = []
    if (rows.length > 0) {
      const fastest = rows[0]!
      const leanest = rows.reduce((a, b) => ((a.memMb ?? Infinity) <= (b.memMb ?? Infinity) ? a : b))
      const shortest = rows.reduce((a, b) => ((a.gzBytes ?? Infinity) <= (b.gzBytes ?? Infinity) ? a : b))
      winners.push(
        { category: "Fastest", langId: fastest.langId, langLabel: fastest.langLabel, valueDisplay: fmtSec(fastest.elapsedSec!), variant: fastest.variant },
        { category: "Leanest RAM", langId: leanest.langId, langLabel: leanest.langLabel, valueDisplay: fmtMb(leanest.memMb!), variant: leanest.variant },
        { category: "Shortest Code", langId: shortest.langId, langLabel: shortest.langLabel, valueDisplay: `${shortest.gzBytes} B`, variant: shortest.variant },
      )
    }
    d1TaskMetas.push({
      id: `d1:${t.key}`,
      domain: "d1",
      key: t.key,
      name: t.name,
      summary: t.summary,
      qualities: ["balance", "speed", "memory", "conciseness", "compile"],
      measuredDims: ["Speed", "Memory", "Code Size", "Compile"],
      externalUrl: `${DISP_GITHUB_BLOB}/bench/suite/tasks/${t.key}/task.toml`,
      baselineLabel: `Best: ${fmtSec(tBest)} (${suiteJson.workload})`,
      primaryMetric: { key: "elapsedSec", label: "Wall Time", unit: "s", lowerBetter: true },
      winners,
      variantCount: rows.length,
      langCount: seenLangs.size,
    })
  }

  // ── D3: Dynamic & Parsing (all local D3 tasks present in bench-suite.json) ─
  const activeD3Specs = D3_SPECS.filter(s => matrixByTask.has(s.key))
  const d3SubsByLangTask = new Map<string, Map<string, LocalSub[]>>()
  const d3BestMsByTask = new Map<string, number>()

  for (const spec of activeD3Specs) {
    const subs = extractSubs(spec.key)
    for (const s of subs) {
      const prev = d3BestMsByTask.get(spec.key) ?? Infinity
      if (s.effMs < prev) d3BestMsByTask.set(spec.key, s.effMs)
      let byTask = d3SubsByLangTask.get(s.langId)
      if (!byTask) {
        byTask = new Map()
        d3SubsByLangTask.set(s.langId, byTask)
      }
      let arr = byTask.get(spec.key)
      if (!arr) {
        arr = []
        byTask.set(spec.key, arr)
      }
      arr.push(s)
    }
  }

  function scoreLangD3(langId: string, safeOnly: boolean): {
    stats: D3Stats
    taskEntries: Record<string, TaskEntry>
    speedRatios: number[]
    warmSpeedRatios: number[] | null
    memNorm: number
    fastestPicks: FrontierTaskPick[]
    warmFastestPicks: FrontierTaskPick[] | null
    leanestPicks: FrontierTaskPick[]
  } | null {
    if (langId === "disp-ideal") {
      const taskEntries: Record<string, TaskEntry> = {}
      const taskHvs: number[] = []
      const memNorms: number[] = []
      for (const spec of activeD3Specs) {
        const tBest = d3BestMsByTask.get(spec.key) ?? 10
        const hv = rootPct(hv2d([[normMinLog(tBest, tBest, tBest * 100), normMinLog(2 + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX)]]), 2)
        taskHvs.push(hv)
        memNorms.push(normMinLog(2 + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX) * 100)
        taskEntries[`d3:${spec.key}`] = {
          benchmarkId: `d3:${spec.key}`,
          hv,
          primaryVal: +tBest.toFixed(1),
          primaryDisplay: `${fmtMs(tBest)} goal`,
          secondaryDisplay: "1.00× target · 2.0 MB",
          speedRatio: 1.0,
          memMb: 2.0,
          variant: "Goal target (unmeasured)",
          provenance: { kind: "local", label: "Unmeasured goal target", cellId: `disp-ideal:d3:${spec.key}` },
        }
      }
      const mean = (xs: number[]) => +(xs.reduce((a, b) => a + b, 0) / xs.length).toFixed(1)
      return {
        stats: { hv: mean(taskHvs), tasksCovered: activeD3Specs.length, unsafePresent: false, geoMemMb: 2.0 },
        taskEntries,
        speedRatios: activeD3Specs.map(() => 1.0),
        warmSpeedRatios: null,
        memNorm: mean(memNorms),
        fastestPicks: [],
        warmFastestPicks: null,
        leanestPicks: [],
      }
    }

    const byTask = d3SubsByLangTask.get(langId)
    if (!byTask || byTask.size === 0) return null
    const hasJit = activeD3Specs.some(spec => {
      const allSubs = byTask.get(spec.key) ?? []
      const subs = safeOnly ? allSubs.filter(s => s.safe) : allSubs
      return subs.some(s => s.jitSteadyMs != null)
    })
    const taskHvs: number[] = []
    const memNorms: number[] = []
    const mems: number[] = []
    const speedRatios: number[] = []
    const warmSpeedRatios: number[] = []
    const fastestPicks: FrontierTaskPick[] = []
    const warmFastestPicks: FrontierTaskPick[] = []
    const leanestPicks: FrontierTaskPick[] = []
    const taskEntries: Record<string, TaskEntry> = {}
    let unsafePresent = false

    for (const spec of activeD3Specs) {
      const allSubs = byTask.get(spec.key) ?? []
      if (allSubs.some(s => !s.safe)) unsafePresent = true
      const subs = safeOnly ? allSubs.filter(s => s.safe) : allSubs
      if (subs.length === 0) continue
      const tBest = d3BestMsByTask.get(spec.key) ?? 1
      const pts: [number, number][] = subs.map(s => [
        normMinLog(s.effMs, tBest, tBest * 100),
        normMinLog(s.memMb + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX),
      ])
      const hv = rootPct(hv2d(pts), 2)
      const fastest = subs.reduce((a, b) => (a.effMs <= b.effMs ? a : b))
      const leanest = subs.reduce((a, b) => (a.memMb <= b.memMb ? a : b))
      const spd = Math.max(1.0, fastest.effMs / tBest)
      taskHvs.push(hv)
      speedRatios.push(spd)
      fastestPicks.push(toTaskPick(fastest, subPerfDetail(fastest, tBest / 1000, false)))
      leanestPicks.push(toTaskPick(leanest, subPerfDetail(leanest, tBest / 1000, false)))
      if (hasJit) {
        const wFastest = subs.reduce((a, b) => (a.warmMs <= b.warmMs ? a : b))
        warmSpeedRatios.push(Math.max(1.0, wFastest.warmMs / tBest))
        warmFastestPicks.push(toTaskPick(wFastest, subPerfDetail(wFastest, tBest / 1000, true)))
      }
      mems.push(leanest.memMb)
      memNorms.push(normMinLog(leanest.memMb + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX) * 100)
      taskEntries[`d3:${spec.key}`] = {
        benchmarkId: `d3:${spec.key}`,
        hv,
        primaryVal: +fastest.effMs.toFixed(2),
        primaryDisplay: fmtMs(fastest.effMs),
        secondaryDisplay: `${spd < 10 ? spd.toFixed(2) : spd.toFixed(1)}× · ${fmtMb(fastest.memMb)}`,
        speedRatio: +spd.toFixed(2),
        memMb: +fastest.memMb.toFixed(2),
        gzBytes: fastest.gzBytes,
        compileMs: fastest.compileMs ?? undefined,
        variant: fastest.variant
          ? `${fastest.backendLabel} · ${fastest.variant} (${fastest.track})`
          : `${fastest.backendLabel} (${fastest.profile}, ${fastest.track})`,
        safe: fastest.safe,
        calibrated: false,
        provenance: {
          kind: "local",
          label: `${fastest.backendLabel} · ${fastest.track}`,
          cellId: fastest.id,
          ...(fastest.sourceFile ? { sourceFile: fastest.sourceFile } : {}),
        },
      }
    }
    if (taskHvs.length === 0) return null
    const mean = (xs: number[]) => +(xs.reduce((a, b) => a + b, 0) / xs.length).toFixed(1)
    return {
      stats: {
        hv: mean(taskHvs),
        tasksCovered: taskHvs.length,
        unsafePresent,
        geoMemMb: +geoMean(mems).toFixed(1),
      },
      taskEntries,
      speedRatios,
      warmSpeedRatios: hasJit ? warmSpeedRatios : null,
      memNorm: mean(memNorms),
      fastestPicks,
      warmFastestPicks: hasJit ? warmFastestPicks : null,
      leanestPicks,
    }
  }

  const d3TaskMetas: BenchmarkTaskMeta[] = []
  for (const spec of activeD3Specs) {
    const tBest = d3BestMsByTask.get(spec.key) ?? 1
    const rows: BenchmarkVariantRow[] = []
    const seenLangs = new Set<string>()
    for (const [langId, byTask] of d3SubsByLangTask.entries()) {
      const meta = langMetaById.get(langId)
      const subs = byTask.get(spec.key)
      if (!meta || !subs || subs.length === 0) continue
      seenLangs.add(langId)
      const bestSub = subs.reduce((a, b) => (a.effMs <= b.effMs ? a : b))
      for (const s of subs) {
        const hv = rootPct(
          hv2d([[normMinLog(s.effMs, tBest, tBest * 100), normMinLog(s.memMb + D3_MEM_FLOOR, D3_MEM_FLOOR, D3_MEM_MAX)]]),
          2,
        )
        rows.push({
          id: s.id,
          langId,
          langLabel: meta.label,
          family: meta.family,
          assurance: s.assurance,
          assuranceLo: s.assuranceLo,
          assuranceHi: s.assuranceHi,
          assuranceClass: s.assuranceClass,
          ...(meta.isDisp ? { isDisp: true } : {}),
          ...(s === bestSub ? { isBestForLang: true } : {}),
          variant: s.variant
            ? `${s.backendLabel} · ${s.variant} (${s.track})`
            : `${s.backendLabel} · ${s.profile} (${s.track})`,
          track: s.track,
          ...(s.badges.length > 0 ? { badges: s.badges } : {}),
          safe: s.safe,
          timeMs: +s.effMs.toFixed(2),
          memMb: +s.memMb.toFixed(2),
          gzBytes: s.gzBytes,
          ...(s.compileMs != null ? { compileMs: s.compileMs } : {}),
          ...(s.compileRssMb != null ? { compileRssMb: +s.compileRssMb.toFixed(1) } : {}),
          ...(s.insRatio != null ? { insRatio: +s.insRatio.toFixed(2) } : {}),
          speedRatio: +Math.max(1.0, s.effMs / tBest).toFixed(2),
          ...(s.jitSteadyMs != null
            ? {
                jitSteadyMs: +s.jitSteadyMs.toFixed(2),
                ...(s.jitClass ? { jitClass: s.jitClass } : {}),
                warmTimeMs: +s.warmMs.toFixed(2),
                warmSpeedRatio: +Math.max(1.0, s.warmMs / tBest).toFixed(2),
              }
            : {}),
          hv,
          ...(s.sourceFile ? { sourceFile: s.sourceFile } : {}),
          provenance: {
            kind: "local",
            label: `${s.backendLabel} (${s.profile})`,
          },
        })
      }
    }
    rows.sort((a, b) => (a.timeMs ?? Infinity) - (b.timeMs ?? Infinity))
    variantsByBenchmark[`d3:${spec.key}`] = rows
    const winners: BenchmarkWinner[] = []
    if (rows.length > 0) {
      const fastest = rows[0]!
      const leanest = rows.reduce((a, b) => ((a.memMb ?? Infinity) <= (b.memMb ?? Infinity) ? a : b))
      winners.push(
        { category: "Fastest", langId: fastest.langId, langLabel: fastest.langLabel, valueDisplay: fmtMs(fastest.timeMs!), variant: fastest.variant },
        { category: "Leanest RAM", langId: leanest.langId, langLabel: leanest.langLabel, valueDisplay: fmtMb(leanest.memMb!), variant: leanest.variant },
      )
    }
    d3TaskMetas.push({
      id: `d3:${spec.key}`,
      domain: "d3",
      key: spec.key,
      name: spec.name,
      summary: spec.summary,
      qualities: ["balance", "speed", "memory", "compile"],
      measuredDims: ["Speed", "Memory", "Compile"],
      externalUrl: `${DISP_GITHUB_BLOB}/bench/suite/tasks/${spec.key}/task.toml`,
      baselineLabel: `Best: ${fmtMs(tBest)} (${suiteJson.workload})`,
      primaryMetric: { key: "ms", label: "Wall Time", unit: "ms", lowerBetter: true },
      winners,
      variantCount: rows.length,
      langCount: seenLangs.size,
    })
  }

  // ── D4: Cold Startup (`helloworld`) ────────────────────────────────────────
  const hwSubs = extractSubs("helloworld")
  const hwByLang = new Map<string, LocalSub[]>()
  for (const s of hwSubs) {
    const arr = hwByLang.get(s.langId) ?? []
    arr.push(s)
    hwByLang.set(s.langId, arr)
  }
  const hwBestMs = hwSubs.length > 0 ? Math.min(...hwSubs.map(s => s.effMs)) : 0.8

  function scoreLangD4(langId: string): { stats: D4Stats; taskEntry: TaskEntry; memNorm: number; startupPick: FrontierTaskPick | null } | null {
    if (langId === "disp-ideal") {
      const ms = 0.5
      const mb = 0.6
      const hv = rootPct(hv2d([[normMinLog(ms, D4_TIME_LO, D4_TIME_HI), normMinLog(mb, D4_MEM_LO, D4_MEM_HI)]]), 2)
      return {
        stats: { hv, startupMs: ms, minRamMb: mb },
        taskEntry: {
          benchmarkId: "d4:helloworld",
          hv,
          primaryVal: ms,
          primaryDisplay: `${fmtMs(ms)} goal`,
          secondaryDisplay: `${fmtMb(mb)} RSS target`,
          memMb: mb,
          variant: "Goal target (unmeasured)",
          provenance: { kind: "local", label: "Unmeasured goal target", cellId: "disp-ideal:d4:helloworld" },
        },
        memNorm: normMinLog(mb, D4_MEM_LO, D4_MEM_HI) * 100,
        startupPick: null,
      }
    }
    const subs = hwByLang.get(langId)
    if (!subs || subs.length === 0) return null
    const best = subs.reduce((a, b) => (a.effMs <= b.effMs ? a : b))
    const hv = rootPct(hv2d([[normMinLog(best.effMs, D4_TIME_LO, D4_TIME_HI), normMinLog(best.memMb, D4_MEM_LO, D4_MEM_HI)]]), 2)
    return {
      stats: {
        hv,
        startupMs: +best.effMs.toFixed(2),
        minRamMb: +best.memMb.toFixed(2),
        code: `${best.backendLabel} (${best.profile})`,
        ...(best.sourceFile ? { url: `${DISP_GITHUB_BLOB}/${best.sourceFile}` } : {}),
      },
      taskEntry: {
        benchmarkId: "d4:helloworld",
        hv,
        primaryVal: +best.effMs.toFixed(2),
        primaryDisplay: fmtMs(best.effMs),
        secondaryDisplay: `${fmtMb(best.memMb)} RSS`,
        speedRatio: +Math.max(1.0, best.effMs / hwBestMs).toFixed(2),
        memMb: +best.memMb.toFixed(2),
        gzBytes: best.gzBytes,
        variant: `${best.backendLabel} · ${best.profile} (${best.track})`,
        calibrated: false,
        provenance: {
          kind: "local",
          label: `${best.backendLabel} (${best.profile})`,
          cellId: best.id,
          ...(best.sourceFile ? { sourceFile: best.sourceFile } : {}),
        },
      },
      memNorm: normMinLog(best.memMb, D4_MEM_LO, D4_MEM_HI) * 100,
      startupPick: toTaskPick(best, subPerfDetail(best, hwBestMs / 1000, false)),
    }
  }

  const hwRows: BenchmarkVariantRow[] = []
  for (const [langId, subs] of hwByLang.entries()) {
    const meta = langMetaById.get(langId)
    if (!meta) continue
    const bestSub = subs.reduce((a, b) => (a.effMs <= b.effMs ? a : b))
    for (const s of subs) {
      const hv = rootPct(hv2d([[normMinLog(s.effMs, D4_TIME_LO, D4_TIME_HI), normMinLog(s.memMb, D4_MEM_LO, D4_MEM_HI)]]), 2)
      hwRows.push({
        id: s.id,
        langId,
        langLabel: meta.label,
        family: meta.family,
        assurance: s.assurance,
        assuranceLo: s.assuranceLo,
        assuranceHi: s.assuranceHi,
        assuranceClass: s.assuranceClass,
        ...(meta.isDisp ? { isDisp: true } : {}),
        ...(s === bestSub ? { isBestForLang: true } : {}),
        variant: `${s.backendLabel} · ${s.profile} (${s.track})`,
        track: s.track,
        safe: s.safe,
        timeMs: +s.effMs.toFixed(2),
        memMb: +s.memMb.toFixed(2),
        gzBytes: s.gzBytes,
        speedRatio: +Math.max(1.0, s.effMs / hwBestMs).toFixed(2),
        hv,
        ...(s.sourceFile ? { sourceFile: s.sourceFile } : {}),
        provenance: {
          kind: "local",
          label: `${s.backendLabel} (${s.profile})`,
        },
      })
    }
  }
  hwRows.sort((a, b) => (a.timeMs ?? Infinity) - (b.timeMs ?? Infinity))
  variantsByBenchmark["d4:helloworld"] = hwRows
  const hwWinners: BenchmarkWinner[] = []
  if (hwRows.length > 0) {
    const fastest = hwRows[0]!
    const leanest = hwRows.reduce((a, b) => ((a.memMb ?? Infinity) <= (b.memMb ?? Infinity) ? a : b))
    hwWinners.push(
      { category: "Fastest", langId: fastest.langId, langLabel: fastest.langLabel, valueDisplay: fmtMs(fastest.timeMs!), variant: fastest.variant },
      { category: "Leanest RAM", langId: leanest.langId, langLabel: leanest.langLabel, valueDisplay: fmtMb(leanest.memMb!), variant: leanest.variant },
    )
  }
  const d4TaskMeta: BenchmarkTaskMeta = {
    id: "d4:helloworld",
    domain: "d4",
    key: "helloworld",
    name: "Hello World Startup",
    summary: "Pure cold process startup latency and minimum resident set size (RSS) on the local host.",
    qualities: ["balance", "startup", "memory"],
    measuredDims: ["Cold Startup", "Idle RAM"],
    externalUrl: `${DISP_GITHUB_BLOB}/bench/suite/tasks/helloworld/task.toml`,
    baselineLabel: `Best: ${fmtMs(hwBestMs)}`,
    primaryMetric: { key: "startupMs", label: "Cold Startup", unit: "ms", lowerBetter: true },
    winners: hwWinners,
    variantCount: hwRows.length,
    langCount: hwByLang.size,
  }

  // ── D6: Change Locality (`scale_funcs`, `scale_generics`, `scale_types`) ───
  const d6TaskMetas: BenchmarkTaskMeta[] = []
  const d6ByLangSuite = new Map<string, Map<string, { coldMs: number; incrLeafMs: number; hv: number; variant: string; minTrials: number | null; metric: "cpu_ms" | "wall_ms" }[]>>()

  for (const spec of D6_SPECS) {
    const block = suiteJson[spec.field]
    if (!block || !block.sizes.length || !block.rows.length) continue
    const maxN = String(Math.max(...block.sizes))
    const rows: BenchmarkVariantRow[] = []
    const seenLangs = new Set<string>()
    for (const r of block.rows) {
      const langId = suiteLangToCanonical.get(r.lang)
      if (!langId) continue
      const meta = langMetaById.get(langId)
      const pt = r.sizes[maxN]
      if (!meta || !pt || pt.coldMs == null || pt.incrLeafMs == null || pt.coldMs <= 0 || pt.incrLeafMs <= 0) continue
      seenLangs.add(langId)
      const hv = rootPct(
        hv2d([[normMinLog(pt.coldMs, D6_COLD_LO, D6_COLD_HI), normMinLog(pt.incrLeafMs, D6_LEAF_LO, D6_LEAF_HI)]]),
        2,
      )
      let bySuite = d6ByLangSuite.get(langId)
      if (!bySuite) {
        bySuite = new Map()
        d6ByLangSuite.set(langId, bySuite)
      }
      const arr = bySuite.get(spec.key) ?? []
      arr.push({ coldMs: pt.coldMs, incrLeafMs: pt.incrLeafMs, hv, variant: r.label, minTrials: pt.n ?? block.minTrials, metric: block.metric })
      bySuite.set(spec.key, arr)

      const cellAssur = getCellAssurance(langId, r.lang, r.backend, r.profile, `${spec.key}:${r.lang}:${r.backend}:${r.profile}`)
      rows.push({
        id: `${spec.key}:${r.lang}:${r.backend}:${r.profile}`,
        langId,
        langLabel: meta.label,
        family: meta.family,
        assurance: cellAssur.assurance,
        assuranceLo: cellAssur.lo,
        assuranceHi: cellAssur.hi,
        assuranceClass: cellAssur.evidenceClass,
        ...(meta.isDisp ? { isDisp: true } : {}),
        variant: `${r.label} · N=${maxN}`,
        timeMs: +pt.incrLeafMs.toFixed(1),
        coldMs: +pt.coldMs.toFixed(1),
        incrLeafMs: +pt.incrLeafMs.toFixed(1),
        hv,
        codeUrl: `${DISP_GITHUB_BLOB}/bench/suite/tasks/${spec.key}/spec.md`,
        provenance: {
          kind: "local",
          label: `${r.label} (${block.metric === "cpu_ms" ? "CPU ms" : "wall ms"})`,
        },
      })
    }
    rows.sort((a, b) => (a.incrLeafMs ?? Infinity) - (b.incrLeafMs ?? Infinity))
    // Mark best per language
    const bestSeen = new Set<string>()
    for (const r of rows) {
      if (!bestSeen.has(r.langId)) {
        r.isBestForLang = true
        bestSeen.add(r.langId)
      }
    }
    variantsByBenchmark[`d6:${spec.key}`] = rows
    const winners: BenchmarkWinner[] = []
    if (rows.length > 0) {
      const fastLeaf = rows[0]!
      const fastCold = rows.reduce((a, b) => ((a.coldMs ?? Infinity) <= (b.coldMs ?? Infinity) ? a : b))
      winners.push(
        { category: "Fastest Leaf Edit", langId: fastLeaf.langId, langLabel: fastLeaf.langLabel, valueDisplay: fmtMs(fastLeaf.incrLeafMs!), variant: fastLeaf.variant },
        { category: "Fastest Cold Build", langId: fastCold.langId, langLabel: fastCold.langLabel, valueDisplay: fmtMs(fastCold.coldMs!), variant: fastCold.variant },
      )
    }
    d6TaskMetas.push({
      id: `d6:${spec.key}`,
      domain: "d6",
      key: spec.key,
      name: `${spec.name} (N=${maxN})`,
      summary: `${spec.summary} (${block.metric === "cpu_ms" ? "CPU time" : "wall time"}, min ${block.minTrials ?? 1} trials${suiteNoisy ? ", shared-host NOISY caveat" : ""}).`,
      qualities: ["balance", "locality", "compile"],
      measuredDims: ["Leaf Edit CPU ms", "Cold Build CPU ms"],
      externalUrl: `${DISP_GITHUB_BLOB}/bench/suite/tasks/${spec.key}/spec.md`,
      baselineLabel: rows[0] ? `Best leaf: ${fmtMs(rows[0].incrLeafMs!)}` : "No data",
      primaryMetric: { key: "incrLeafMs", label: "Leaf Edit CPU", unit: "ms", lowerBetter: true },
      winners,
      variantCount: rows.length,
      langCount: seenLangs.size,
    })
  }

  function scoreLangD6(langId: string): { stats: D6Stats; taskEntries: Record<string, TaskEntry> } | null {
    if (langId === "disp-ideal") {
      const coldMs = 80
      const incrLeafMs = 20
      const hv = rootPct(hv2d([[normMinLog(coldMs, D6_COLD_LO, D6_COLD_HI), normMinLog(incrLeafMs, D6_LEAF_LO, D6_LEAF_HI)]]), 2)
      return {
        stats: { hv, suitesCovered: 3, coldMs, incrLeafMs, localityRatio: +(incrLeafMs / coldMs).toFixed(2), metric: "cpu_ms", minTrials: null, noisy: false, frontierCL: [[coldMs, incrLeafMs]] },
        taskEntries: {},
      }
    }
    const bySuite = d6ByLangSuite.get(langId)
    if (!bySuite || bySuite.size === 0) return null
    const coldVals: number[] = []
    const leafVals: number[] = []
    const hvs: number[] = []
    const frontierPts: [number, number][] = []
    const taskEntries: Record<string, TaskEntry> = {}
    let minTrials: number | null = null
    let metric: "cpu_ms" | "wall_ms" = "cpu_ms"

    for (const spec of D6_SPECS) {
      const arr = bySuite.get(spec.key)
      if (!arr || arr.length === 0) continue
      const best = arr.reduce((a, b) => (a.incrLeafMs <= b.incrLeafMs ? a : b))
      coldVals.push(best.coldMs)
      leafVals.push(best.incrLeafMs)
      hvs.push(best.hv)
      for (const e of arr) {
        frontierPts.push([+e.coldMs.toFixed(1), +e.incrLeafMs.toFixed(1)])
        if (e.minTrials != null && (minTrials == null || e.minTrials < minTrials)) minTrials = e.minTrials
        metric = e.metric
      }
      taskEntries[`d6:${spec.key}`] = {
        benchmarkId: `d6:${spec.key}`,
        hv: best.hv,
        primaryVal: +best.incrLeafMs.toFixed(1),
        primaryDisplay: `${fmtMs(best.incrLeafMs)} leaf`,
        secondaryDisplay: `${fmtMs(best.coldMs)} cold · ${(best.incrLeafMs / best.coldMs).toFixed(2)}×${suiteNoisy ? " · NOISY host" : ""}`,
        coldMs: +best.coldMs.toFixed(1),
        incrLeafMs: +best.incrLeafMs.toFixed(1),
        variant: best.variant,
        calibrated: false,
        provenance: { kind: "local", label: `${best.variant} (${metric === "cpu_ms" ? "CPU ms" : "wall ms"})`, cellId: `d6:${spec.key}:${langId}` },
      }
    }
    if (hvs.length === 0) return null
    const gmCold = +geoMean(coldVals).toFixed(1)
    const gmLeaf = +geoMean(leafVals).toFixed(1)
    return {
      stats: {
        hv: +(hvs.reduce((a, b) => a + b, 0) / hvs.length).toFixed(1),
        suitesCovered: hvs.length,
        coldMs: gmCold,
        incrLeafMs: gmLeaf,
        localityRatio: +(gmLeaf / Math.max(0.1, gmCold)).toFixed(2),
        metric,
        minTrials,
        noisy: suiteNoisy,
        frontierCL: paretoMin2d(frontierPts),
      },
      taskEntries,
    }
  }

  // ── Compile Time, Compile Peak RSS & Retired Instructions ──────────────────
  // Mirror `bench/suite/harness/aggregate.py` (`_select_suite_cell`) across the exact core suite tasks
  // (10 D1 numeric + 4 D3 dynamic + helloworld = 15 tasks) so every compile-time dot lists only the
  // cells that actually contributed to its measured `geomeanRatio` and `medianCompileMs`.
  const VERIFIED_FALLBACK_SUITE_LANGS = new Set(["disp", "lean4", "dafny"])
  const coreCompileTasks: { key: string; bestSec: number; subsByLang: Map<string, LocalSub[]> }[] = []
  for (const t of activeD1Tasks) {
    const subsByLang = new Map<string, LocalSub[]>()
    for (const [lid, byTask] of d1SubsByLangTask.entries()) {
      const arr = byTask.get(t.key)
      if (arr?.length) subsByLang.set(lid, arr)
    }
    coreCompileTasks.push({ key: t.key, bestSec: d1BestSecByTask.get(t.key) ?? 0.01, subsByLang })
  }
  for (const spec of activeD3Specs) {
    const subsByLang = new Map<string, LocalSub[]>()
    for (const [lid, byTask] of d3SubsByLangTask.entries()) {
      const arr = byTask.get(spec.key)
      if (arr?.length) subsByLang.set(lid, arr)
    }
    coreCompileTasks.push({ key: spec.key, bestSec: (d3BestMsByTask.get(spec.key) ?? 1) / 1000, subsByLang })
  }
  if (hwSubs.length > 0) {
    coreCompileTasks.push({ key: "helloworld", bestSec: hwBestMs / 1000, subsByLang: hwByLang })
  }

  const minOptRatio = Math.min(
    ...suiteJson.pareto.filter(p => p.mode === "opt" && p.geomeanRatio > 0).map(p => p.geomeanRatio),
  )
  const compileByLang = new Map<
    string,
    { compileMs: number; compilePicks: FrontierTaskPick[]; frontierSC: [number, number][]; frontierSCDetails: FrontierDotDetail[] }
  >()
  const insRatioByLang = new Map<string, number>()
  const compileRssByLang = new Map<string, number>()
  for (const m of LANG_META) {
    if (!m.suiteLang) continue
    const allPareto = suiteJson.pareto.filter(p => p.lang === m.suiteLang)
    const entries = allPareto.filter(p => p.medianCompileMs != null && p.medianCompileMs > 0)
    if (entries.length > 0) {
      const optEntries = entries.filter(p => p.mode === "opt")
      const primaryPool = optEntries.length > 0 ? optEntries : entries
      const fastestRt = primaryPool.reduce((a, b) => (a.geomeanRatio <= b.geomeanRatio ? a : b))
      const scDots: FrontierDotDetail[] = entries.map(e => {
        const compMs = +e.medianCompileMs!.toFixed(1)
        const spdRatio = +Math.max(1.0, e.geomeanRatio / Math.max(0.01, minOptRatio)).toFixed(2)
        const tasks: FrontierTaskPick[] = []
        for (const ct of coreCompileTasks) {
          const subs = ct.subsByLang.get(m.id)
          if (!subs || subs.length === 0) continue
          const matched =
            subs.find(s => s.backend === e.backend && s.profile === e.mode && s.track === "strict-algo") ??
            (VERIFIED_FALLBACK_SUITE_LANGS.has(m.suiteLang!) && e.mode === "opt"
              ? subs.find(s => s.backend === e.backend && s.profile === "verified" && s.track === "verified")
              : undefined)
          if (!matched) continue
          tasks.push(toTaskPick(matched, subPerfDetail(matched, ct.bestSec, false, compMs)))
        }
        return {
          x: compMs,
          y: spdRatio,
          compileMs: compMs,
          compileScore: +(normMinLog(compMs, COMP_LO, COMP_HI) * 100).toFixed(1),
          speedRatio: spdRatio,
          speedScore: +(normMinLog(spdRatio, 1, 100) * 100).toFixed(1),
          memMb: e.medianRssMb != null ? +e.medianRssMb.toFixed(1) : undefined,
          backend: e.backend,
          backendLabel: e.label,
          mode: e.mode,
          nTasks: e.nTasks,
          verifiedTasks: e.verifiedTasks,
          ...(tasks.length ? { tasks } : {}),
        }
      })
      const fastestRtDot = scDots[entries.indexOf(fastestRt)]
      const scFront = paretoMin2dBy(scDots, d => d.x, d => d.y)
      compileByLang.set(m.id, {
        compileMs: +fastestRt.medianCompileMs!.toFixed(1),
        compilePicks: fastestRtDot?.tasks ?? [],
        frontierSC: scFront.map(d => [d.x, d.y]),
        frontierSCDetails: scFront,
      })
    }

    const optPareto = allPareto.filter(p => p.mode === "opt")
    const pPool = optPareto.length > 0 ? optPareto : allPareto
    const bestPareto = pPool.length > 0 ? pPool.reduce((a, b) => (a.geomeanRatio <= b.geomeanRatio ? a : b)) : null

    const paretoIns = bestPareto?.insRatio ?? bestPareto?.medianInsRatio ?? null
    if (typeof paretoIns === "number" && Number.isFinite(paretoIns) && paretoIns > 0) {
      insRatioByLang.set(m.id, +paretoIns.toFixed(2))
    } else {
      const insVals: number[] = []
      for (const map of [d1SubsByLangTask.get(m.id), d3SubsByLangTask.get(m.id)]) {
        if (!map) continue
        for (const subs of map.values()) {
          const withIns = subs.filter(s => s.insRatio != null && s.insRatio > 0)
          if (withIns.length > 0) {
            const best = withIns.reduce((a, b) => (a.effMs <= b.effMs ? a : b))
            insVals.push(best.insRatio!)
          }
        }
      }
      if (insVals.length > 0) insRatioByLang.set(m.id, +medianNum(insVals).toFixed(2))
    }

    const paretoCompRss = bestPareto?.compileRssMb ?? bestPareto?.medianCompileRssMb ?? null
    if (typeof paretoCompRss === "number" && Number.isFinite(paretoCompRss) && paretoCompRss > 0) {
      compileRssByLang.set(m.id, +paretoCompRss.toFixed(1))
    } else {
      const rssVals: number[] = []
      for (const map of [d1SubsByLangTask.get(m.id), d3SubsByLangTask.get(m.id)]) {
        if (!map) continue
        for (const subs of map.values()) {
          for (const s of subs) {
            if (s.compileRssMb != null && s.compileRssMb > 0) rssVals.push(s.compileRssMb)
          }
        }
      }
      for (const spec of D6_SPECS) {
        const block = suiteJson[spec.field]
        if (!block) continue
        for (const r of block.rows) {
          if (r.lang !== m.suiteLang) continue
          for (const pt of Object.values(r.sizes)) {
            if (typeof pt.compileRssMb === "number" && Number.isFinite(pt.compileRssMb) && pt.compileRssMb > 0) {
              rssVals.push(pt.compileRssMb)
            }
          }
        }
      }
      if (rssVals.length > 0) compileRssByLang.set(m.id, +medianNum(rssVals).toFixed(1))
    }
  }
  compileByLang.set("disp-ideal", {
    compileMs: 120,
    compilePicks: [],
    frontierSC: [[120, 1.0]],
    frontierSCDetails: [
      {
        x: 120,
        y: 1.0,
        compileMs: 120,
        compileScore: +(normMinLog(120, COMP_LO, COMP_HI) * 100).toFixed(1),
        speedRatio: 1.0,
        speedScore: 100,
        backendLabel: "Disp (goal target)",
        mode: "opt",
      },
    ],
  })

  const localMeasuredLangs = new Set<string>([
    ...d1SubsByLangTask.keys(),
    ...d3SubsByLangTask.keys(),
    ...hwByLang.keys(),
    ...d6ByLangSuite.keys(),
  ])
  localMeasuredLangs.delete("disp-ideal")

  const dispClbgDetail: DispClbgRun[] = selfRuns.dispClbg.map(d => ({
    ...d,
    sourceFile: "website/src/lib/status/disp-self-runs.json",
  }))
  const dispD3Detail: DispD3Run[] = selfRuns.dispD3.map(d => ({
    ...d,
    sourceFile: "website/src/lib/status/disp-self-runs.json",
  }))
  const dispHw = scoreLangD4("disp-today")
  const dispD4: DispD4Run[] = dispHw
    ? [
        {
          key: "helloworld",
          mode: "x86-64 ELF64 (bench/suite verified)",
          startupMs: dispHw.stats.startupMs,
          minRamMb: dispHw.stats.minRamMb,
          sourceFile: "lib/bench/helloworld.disp",
          note: `Direct local bench/suite measurement on ${suiteJson.primaryMachine} (${suiteJson.totalTrials.toLocaleString("en-US")} total suite trials).`,
        },
      ]
    : []

  // Disp Native ELF64 rows sourced directly from bench-suite.json (retiring static/benchmarks/native.json)
  const d1KeySet = new Set(D1_TASKS.map(t => t.key))
  const dispNativeRows: DispNativeElfRun[] = []
  const dispRowOrder = ["helloworld", ...D1_TASKS.map(t => t.key), ...D3_SPECS.map(s => s.key)]
  for (const key of dispRowOrder) {
    const row = matrixByTask.get(key)
    const dc = row?.cells["disp"]
    if (!row || !dc) continue
    dispNativeRows.push({
      key,
      name: row.name,
      category: row.category,
      isClbg: d1KeySet.has(key),
      sourceFile: normalizeSourceFile(dc.sourceFile) ?? `bench/suite/impls/disp/${key}/strict-algo/main.disp`,
      medianMs: +dc.ms.toFixed(3),
      cMedianMs: dc.pairedBaselineMs ?? row.gccMs ?? null,
      ratioVsC: dc.ratio != null ? +dc.ratio.toFixed(3) : null,
      ratio95: dc.ratioCi95 ?? null,
      compileMs: dc.compileMs ?? null,
      maxRssMb: dc.rssMb != null ? +dc.rssMb.toFixed(2) : null,
      dispGzBytes: dc.gzBytes ?? null,
      elfBytes: dc.binaryBytes ?? null,
      track: dc.track ?? "strict-algo",
    })
  }

  const jitOverheadByLang = new Map<string, number>()
  for (const [langId, byTask] of d1SubsByLangTask.entries()) {
    if (langId === "disp-ideal" || compileByLang.has(langId)) continue
    const stMs = hwStartByLang.get(langId) ?? 10
    const deltas: number[] = []
    for (const subs of byTask.values()) {
      for (const s of subs) {
        if (s.jitSteadyMs != null) deltas.push(Math.max(stMs, s.effMs - s.jitSteadyMs))
      }
    }
    jitOverheadByLang.set(langId, +(deltas.length > 0 ? geoMean(deltas) : stMs).toFixed(1))
  }

  return {
    scoreLangD1,
    scoreLangD3,
    scoreLangD4,
    scoreLangD6,
    compileByLang,
    insRatioByLang,
    compileRssByLang,
    jitOverheadByLang,
    localMeasuredLangs,
    bestTimeByTask: Object.fromEntries(activeD1Tasks.map(t => [t.key, +(d1BestSecByTask.get(t.key) ?? 0).toFixed(4)])),
    d3BestMs: Object.fromEntries(activeD3Specs.map(s => [s.key, +(d3BestMsByTask.get(s.key) ?? 0).toFixed(2)])),
    d1TaskMetas,
    d3TaskMetas,
    d4TaskMeta,
    d6TaskMetas,
    variantsByBenchmark,
    dispClbgDetail,
    dispD3Detail,
    dispD4,
    dispNativeRows,
    primaryCpuModel: primaryCard?.cpuModel ?? "local bare-metal host",
    suiteNoisy,
    primaryNoiseVerdict: primaryCard?.noiseVerdict ?? "NO_DATA",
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
  codeUrl?: string
}

async function loadD2TechEmpower() {
  const entriesByLangTask = new Map<string, Map<string, TfbEntry[]>>()
  const bestRpsByTask = new Map<string, number>()
  const fwProjectName = new Map<string, string>()
  let realisticFrameworkCount = 0

  let loadedFromNetwork = false
  if (!OFFLINE) {
    try {
      console.log("Fetching D2 TechEmpower R23 ph.json...")
      const raw = JSON.parse(await fetchText(TFB_URL)) as {
        duration?: number
        testMetadata: { name: string; project_name?: string; language?: string; approach?: string }[]
        rawData: Record<
          string,
          Record<string, { totalRequests?: number; latencyAvg?: string; latencyMax?: string; startTime?: number; endTime?: number }[]>
        >
      }
      const tfbToCanonical = new Map<string, string>()
      for (const m of LANG_META) for (const tl of m.tfbLangs ?? []) tfbToCanonical.set(tl.toLowerCase(), m.id)

      const realisticLang = new Map<string, string>()
      for (const meta of raw.testMetadata ?? []) {
        if ((meta.approach ?? "").toLowerCase() !== "realistic") continue
        const canon = tfbToCanonical.get((meta.language ?? "").toLowerCase())
        if (canon) {
          realisticLang.set(meta.name, canon)
          if (meta.project_name) fwProjectName.set(meta.name, meta.project_name)
        }
      }
      realisticFrameworkCount = realisticLang.size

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
          if (best.rps > (bestRpsByTask.get(t.key) ?? 0)) bestRpsByTask.set(t.key, best.rps)
          let byTask = entriesByLangTask.get(canon)
          if (!byTask) {
            byTask = new Map()
            entriesByLangTask.set(canon, byTask)
          }
          const arr = byTask.get(t.key) ?? []
          arr.push(best)
          byTask.set(t.key, arr)
        }
      }
      loadedFromNetwork = true
    } catch (err) {
      console.warn(`D2 TechEmpower live fetch failed (${err instanceof Error ? err.message : String(err)}); falling back to committed D2 snapshot.`)
    }
  }

  if (!loadedFromNetwork) {
    const d2SnapPath = resolve(OUT_VARIANTS_DIR, "d2.json")
    const snapPath = existsSync(d2SnapPath)
      ? d2SnapPath
      : existsSync(LEGACY_VARIANTS_PATH)
        ? LEGACY_VARIANTS_PATH
        : null
    if (snapPath) {
      console.log(`Loading D2 TechEmpower R23 from committed ${snapPath.endsWith("d2.json") ? "variants/d2.json" : "benchmark-variants.json"} snapshot...`)
      const existing = JSON.parse(readFileSync(snapPath, "utf8")) as BenchmarkVariantsPayload
      const fws = new Set<string>()
      for (const t of TFB_TASKS) {
        for (const r of existing.byBenchmark[`d2:${t.key}`] ?? []) {
          if (!langMetaById.has(r.langId) || r.rps == null || r.latAvgMs == null || r.latMaxMs == null) continue
          fws.add(r.variant)
          if (r.rps > (bestRpsByTask.get(t.key) ?? 0)) bestRpsByTask.set(t.key, r.rps)
          let byTask = entriesByLangTask.get(r.langId)
          if (!byTask) {
            byTask = new Map()
            entriesByLangTask.set(r.langId, byTask)
          }
          const arr = byTask.get(t.key) ?? []
          arr.push({
            framework: r.variant,
            lang: r.langId,
            task: t.key,
            rps: r.rps,
            latAvgMs: r.latAvgMs,
            latMaxMs: r.latMaxMs,
            codeUrl: r.codeUrl,
          })
          byTask.set(t.key, arr)
        }
      }
      realisticFrameworkCount = fws.size
    } else {
      console.warn("No committed variants/d2.json snapshot found; continuing with empty D2 data.")
    }
  }

  const externalSnapshot: ExternalTfbSnapshotRow[] = []

  function scoreLangD2(langId: string): {
    stats: D2Stats
    taskEntries: Record<string, TaskEntry>
    frontierWebDetails?: FrontierDotDetail[]
    webPicks?: LangWebPicks
  } | null {
    if (langId === "disp-ideal") {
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
          provenance: { kind: "local", label: "Unmeasured goal target", cellId: `disp-ideal:d2:${t.key}` },
        }
      }
      const bestF = Math.round(bestRpsByTask.get("fortune") ?? 1_000_000)
      const goalWebPt: [number, number, number] = [
        normMaxLog(bestF, bestF * 0.005, bestF),
        normMinLog(goalAvgMs, 0.2, 100),
        normMinLog(goalMaxMs, 1.0, 500),
      ]
      return {
        stats: {
          hv: +(taskHvs.reduce((a, b) => a + b, 0) / taskHvs.length).toFixed(1),
          tasksCovered: TFB_TASKS.length,
          fws: 1,
          bestFortuneFw: "Disp zero-alloc target",
          fortuneRps: bestF,
          fortuneBestTailMs: goalMaxMs,
          frontierWeb: [[goalMaxMs, bestF]],
        },
        taskEntries,
        frontierWebDetails: [
          {
            x: goalMaxMs,
            y: bestF,
            rps: bestF,
            rpsScore: +(goalWebPt[0] * 100).toFixed(1),
            latAvgMs: goalAvgMs,
            latAvgScore: +(goalWebPt[1] * 100).toFixed(1),
            latMaxMs: goalMaxMs,
            latMaxScore: +(goalWebPt[2] * 100).toFixed(1),
            hv: rootPct(hv3d([goalWebPt]), 3),
            framework: "Disp zero-alloc target",
          },
        ] as FrontierDotDetail[],
      }
    }

    const byTask = entriesByLangTask.get(langId)
    if (!byTask || byTask.size === 0) return null
    const meta = langMetaById.get(langId)
    const taskHvs: number[] = []
    const taskEntries: Record<string, TaskEntry> = {}
    const fwsSeen = new Set<string>()
    let fortuneRps = 0
    let bestFortuneFw: string | null = null
    let fortuneBestTailMs: number | null = null
    let webRpsPick: FrontierDotDetail | undefined
    let webTailPick: FrontierDotDetail | undefined
    const fortuneDots: FrontierDotDetail[] = []

    for (const t of TFB_TASKS) {
      const arr = byTask.get(t.key)
      if (!arr || arr.length === 0) continue
      const rBest = bestRpsByTask.get(t.key) ?? 1
      const pts: [number, number, number][] = arr.map(e => {
        fwsSeen.add(e.framework)
        return [normMaxLog(e.rps, rBest * 0.005, rBest), normMinLog(e.latAvgMs, 0.2, 100), normMinLog(e.latMaxMs, 1.0, 500)]
      })
      const hv = rootPct(hv3d(pts), 3)
      taskHvs.push(hv)
      const best = arr.reduce((a, b) => (a.rps >= b.rps ? a : b))
      const taskUrl = `${TFB_WEB}#section=data-r23&test=${t.key}`
      taskEntries[`d2:${t.key}`] = {
        benchmarkId: `d2:${t.key}`,
        hv,
        primaryVal: Math.round(best.rps),
        primaryDisplay: fmtRps(best.rps),
        secondaryDisplay: `${best.latAvgMs.toFixed(1)} ms avg · ${best.latMaxMs.toFixed(1)} ms tail`,
        latAvgMs: +best.latAvgMs.toFixed(2),
        latMaxMs: +best.latMaxMs.toFixed(2),
        variant: best.framework,
        provenance: { kind: "external", label: `TFB · ${best.framework}`, url: taskUrl, taskUrl },
      }
      externalSnapshot.push({
        task: t.key,
        langId,
        langLabel: meta?.label ?? langId,
        framework: best.framework,
        rps: Math.round(best.rps),
        latAvgMs: +best.latAvgMs.toFixed(2),
        latMaxMs: +best.latMaxMs.toFixed(2),
        taskUrl,
      })
      if (t.key === "fortune") {
        fortuneRps = Math.round(best.rps)
        bestFortuneFw = best.framework
        const fast = arr.filter(e => e.rps >= best.rps * 0.25)
        const bestTailEntry = (fast.length ? fast : arr).reduce((a, b) => (a.latMaxMs <= b.latMaxMs ? a : b))
        fortuneBestTailMs = +bestTailEntry.latMaxMs.toFixed(1)
        const ghDir = TFB_GITHUB_DIR[langId]
        for (const e of arr) {
          const proj = fwProjectName.get(e.framework) ?? e.framework.split("-")[0]
          const codeUrl = e.codeUrl ?? (ghDir && proj ? `${TFB_GITHUB_TREE}/${encodeURIComponent(ghDir)}/${encodeURIComponent(proj)}` : taskUrl)
          const pt3: [number, number, number] = [
            normMaxLog(e.rps, rBest * 0.005, rBest),
            normMinLog(e.latAvgMs, 0.2, 100),
            normMinLog(e.latMaxMs, 1.0, 500),
          ]
          const dot: FrontierDotDetail = {
            x: +e.latMaxMs.toFixed(2),
            y: Math.round(e.rps),
            rps: Math.round(e.rps),
            rpsScore: +(pt3[0] * 100).toFixed(1),
            latAvgMs: +e.latAvgMs.toFixed(2),
            latAvgScore: +(pt3[1] * 100).toFixed(1),
            latMaxMs: +e.latMaxMs.toFixed(2),
            latMaxScore: +(pt3[2] * 100).toFixed(1),
            hv: rootPct(hv3d([pt3]), 3),
            framework: e.framework,
            codeUrl,
          }
          fortuneDots.push(dot)
          if (e === best) webRpsPick = dot
          if (e === bestTailEntry) webTailPick = dot
        }
      }
    }
    if (taskHvs.length === 0) return null
    const webFront = paretoMinXMaxYBy(fortuneDots, d => d.x, d => d.y)
    return {
      stats: {
        hv: +(taskHvs.reduce((a, b) => a + b, 0) / taskHvs.length).toFixed(1),
        tasksCovered: taskHvs.length,
        fws: fwsSeen.size,
        bestFortuneFw,
        fortuneRps,
        fortuneBestTailMs,
        frontierWeb: webFront.map(d => [d.x, d.y] as [number, number]),
      },
      taskEntries,
      frontierWebDetails: webFront,
      webPicks: webRpsPick || webTailPick ? { ...(webRpsPick ? { rps: webRpsPick } : {}), ...(webTailPick ? { tail: webTailPick } : {}) } : undefined,
    }
  }

  const variantsByBenchmark: Record<string, BenchmarkVariantRow[]> = {}
  const winnersByTask = new Map<string, BenchmarkWinner[]>()
  const langCountByTask = new Map<string, number>()

  for (const t of TFB_TASKS) {
    const rBest = bestRpsByTask.get(t.key) ?? 1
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
        const codeUrl = e.codeUrl ?? (ghDir && proj ? `${TFB_GITHUB_TREE}/${encodeURIComponent(ghDir)}/${encodeURIComponent(proj)}` : taskUrl)
        const langAssur = getLangAssurance(langId)
        rows.push({
          id: `${langId}:${e.framework}`,
          langId,
          langLabel: meta.label,
          family: meta.family,
          assurance: langAssur.assurance,
          assuranceLo: langAssur.assuranceLo,
          assuranceHi: langAssur.assuranceHi,
          assuranceClass: langAssur.evidenceClass,
          ...(e === bestFw ? { isBestForLang: true } : {}),
          variant: e.framework,
          rps: Math.round(e.rps),
          latAvgMs: +e.latAvgMs.toFixed(2),
          latMaxMs: +e.latMaxMs.toFixed(2),
          hv,
          codeUrl,
          provenance: { kind: "external", label: `TFB · ${e.framework}`, url: taskUrl },
        })
      }
    }
    rows.sort((a, b) => (b.rps ?? 0) - (a.rps ?? 0))
    variantsByBenchmark[`d2:${t.key}`] = rows
    langCountByTask.set(t.key, seenLangs.size)
    if (rows.length > 0) {
      const topRps = rows[0]!
      const fastPool = rows.filter(r => (r.rps ?? 0) >= (topRps.rps ?? 1) * 0.25)
      const tightTail = (fastPool.length ? fastPool : rows).reduce((a, b) => ((a.latMaxMs ?? Infinity) <= (b.latMaxMs ?? Infinity) ? a : b))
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
    realisticFrameworkCount,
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
      stats: { hv, passPct: 82.2, tcbLoc: 500_000, verifSpeed: 3.5, src: "Vericoding arXiv:2509.22908 Table 3 (2,161 tasks); ~500k LOC Z3+Boogie TCB" },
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
      stats: { hv, passPct: 44.3, tcbLoc: 500_000, verifSpeed: 1.25, src: "Vericoding arXiv:2509.22908 Table 3 (2,166 tasks) + SOSP '24; ~500k+ LOC Z3+rustc TCB" },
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
      stats: { hv, passPct: 26.8, tcbLoc: 6_000, verifSpeed: 5.0, src: "Vericoding arXiv:2509.22908 Table 3 (2,361 core tasks; 41.8% FVAPPS); ~6k LOC C++ kernel" },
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
        variant: `${d5Sum.tcbLoc}-LOC kernel pilot`,
        provenance: { kind: "local", label: `Proof pilot (${pilot.length}/${pilot.length})`, cellId: "disp-d5:summary:pilotPassed", sourceFile: d5Sum.pilotFile },
      } satisfies TaskEntry,
    }
  }
  if (langId === "disp-ideal") {
    const hv = scoreD5Triple(95.0, d5Sum.tcbLoc, 1.0)
    return {
      stats: { hv, passPct: 95.0, tcbLoc: d5Sum.tcbLoc, verifSpeed: 1.0, src: `${d5Sum.tcbLoc}-LOC Lean/Rocq-proved kernel + automated proof/synthesis flywheel matching native speed (unmeasured goal target)` },
      taskEntry: {
        benchmarkId: "d5:vericoding",
        hv,
        primaryVal: 95.0,
        primaryDisplay: "95% goal",
        secondaryDisplay: `${d5Sum.tcbLoc} LOC kernel · 1.0× native speed target`,
        speedRatio: 1.0,
        tcbLoc: d5Sum.tcbLoc,
        variant: "Goal target (proof flywheel)",
        provenance: { kind: "local", label: "Kernel size", cellId: "disp-d5:summary:tcbLoc", sourceFile: d5Sum.kernelFile },
      } satisfies TaskEntry,
    }
  }
  if (langId === "cakeml") {
    return {
      stats: { hv: null as number | null, passPct: null as number | null, tcbLoc: null as number | null, verifSpeed: null as number | null, src: "HOL4 mechanized ML compiler (Vericoding 12k suite unmeasured)" },
      taskEntry: null,
    }
  }
  if (langId === "omega") {
    return {
      stats: { hv: null as number | null, passPct: null as number | null, tcbLoc: null as number | null, verifSpeed: null as number | null, src: "sMLTT linear dependent-type native compiler (Vericoding 12k suite unmeasured)" },
      taskEntry: null,
    }
  }
  if (langId === "rattle") {
    return {
      stats: { hv: null as number | null, passPct: null as number | null, tcbLoc: null as number | null, verifSpeed: null as number | null, src: "AnTT formally proved Rust dialect (Vericoding 12k suite unmeasured)" },
      taskEntry: null,
    }
  }
  if (langId === "bend2") {
    return {
      stats: { hv: null as number | null, passPct: null as number | null, tcbLoc: null as number | null, verifSpeed: null as number | null, src: "BendTT dependent-type prover with Lean-verified kernel rechecker (Vericoding 12k suite unmeasured)" },
      taskEntry: null,
    }
  }
  return {
    stats: { hv: 0.0, passPct: 0.0, tcbLoc: null as number | null, verifSpeed: null as number | null, src: "No built-in formal functional spec verifier" },
    taskEntry: null,
  }
}

// ─── Quality Computation Helper ──────────────────────────────────────────────

function buildQualityScores(params: {
  execHv: number | null
  execDomsCount: number
  d1: ReturnType<ReturnType<typeof loadLocalSuite>["scoreLangD1"]>
  d2: ReturnType<Awaited<ReturnType<typeof loadD2TechEmpower>>["scoreLangD2"]>
  d3: ReturnType<ReturnType<typeof loadLocalSuite>["scoreLangD3"]>
  d4: ReturnType<ReturnType<typeof loadLocalSuite>["scoreLangD4"]>
  d5: ReturnType<typeof buildD5>
  d6: ReturnType<ReturnType<typeof loadLocalSuite>["scoreLangD6"]>
  compileMs: number | null
  assurance: number
}): Record<QualityId, QualityScore> {
  const { execHv, execDomsCount, d1, d2, d3, d4, d5, d6, compileMs, assurance } = params

  const balance: QualityScore = {
    score: execHv,
    rawValue: execHv,
    headline: execHv != null ? `${execHv.toFixed(1)}` : "—",
    subline:
      execHv != null
        ? `${execDomsCount}/5 suites`
        : d4 != null
          ? "Startup only · 1/5 suites"
          : d5.stats.pilotPassed != null
            ? `${d5.stats.pilotPassed}/${d5.stats.pilotTotal} proofs · exec unmeasured`
            : "prover only",
    tasksCount: execDomsCount,
    lowerBetter: false,
  }

  const speedRatios = [...(d1?.speedRatios ?? []), ...(d3?.speedRatios ?? [])]
  const speed: QualityScore =
    speedRatios.length > 0
      ? (() => {
          const gm = geoMean(speedRatios)
          return {
            score: +(normMinLog(gm, 1, 100) * 100).toFixed(1),
            rawValue: +gm.toFixed(2),
            headline: `${gm < 10 ? gm.toFixed(2) : gm.toFixed(1)}×`,
            subline: `${speedRatios.length} local tasks`,
            tasksCount: speedRatios.length,
            lowerBetter: true,
          }
        })()
      : { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: true }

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
    memory = { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: true }
  }

  const conciseness: QualityScore = d1
    ? {
        score: +(normMinLog(d1.stats.compactGz, 100, 4000) * 100).toFixed(1),
        rawValue: d1.stats.compactGz,
        headline: `${d1.stats.compactGz} B`,
        subline: d1.stats.fastestGz !== d1.stats.compactGz ? `fastest: ${d1.stats.fastestGz} B` : "same as fastest",
        tasksCount: 10,
        lowerBetter: true,
      }
    : { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: true }

  const compile: QualityScore =
    compileMs != null && compileMs > 0
      ? {
          score: +(normMinLog(compileMs, COMP_LO, COMP_HI) * 100).toFixed(1),
          rawValue: compileMs,
          headline: fmtMs(compileMs),
          subline: "14 local tasks (paired)",
          tasksCount: 14,
          lowerBetter: true,
        }
      : { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: true }

  const locality: QualityScore = d6
    ? {
        score: d6.stats.hv,
        rawValue: d6.stats.incrLeafMs,
        headline: fmtMs(d6.stats.incrLeafMs),
        subline: `${fmtMs(d6.stats.coldMs)} cold · ${d6.stats.suitesCovered} suites${d6.stats.noisy ? " · NOISY" : ""}`,
        tasksCount: d6.stats.suitesCovered,
        lowerBetter: true,
      }
    : { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: true }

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

  const startup: QualityScore = d4
    ? {
        score: d4.stats.hv,
        rawValue: d4.stats.startupMs,
        headline: fmtMs(d4.stats.startupMs),
        subline: `${fmtMb(d4.stats.minRamMb)} RSS`,
        tasksCount: 1,
        lowerBetter: true,
      }
    : { score: null, rawValue: null, headline: "—", tasksCount: 0, lowerBetter: true }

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
    trust = { score: 0, rawValue: 0, headline: "None", subline: `Assurance ${assurance.toFixed(0)}`, tasksCount: 0, lowerBetter: false }
  }

  return { balance, speed, memory, conciseness, compile, locality, web, startup, trust }
}

// ─── Main Assembly ───────────────────────────────────────────────────────────

async function main() {
  const localPack = loadLocalSuite()
  const d2Pack = await loadD2TechEmpower()

  const externalD5: ExternalD5SnapshotRow[] = []
  const frontierDetailsByLang: Record<string, LangFrontierDetails> = {}

  const allLanguages: HvLangRow[] = LANG_META.map(meta => {
    const d1Res = localPack.scoreLangD1(meta.id)
    const d2Res = d2Pack.scoreLangD2(meta.id)
    const d3Res = localPack.scoreLangD3(meta.id, false)
    const d3SafeRes = localPack.scoreLangD3(meta.id, true)
    const d4Res = localPack.scoreLangD4(meta.id)
    const d5Res = buildD5(meta.id)
    const d6Res = localPack.scoreLangD6(meta.id)
    const compInfo = localPack.compileByLang.get(meta.id) ?? null
    const assur = getLangAssurance(meta.id)

    const rawFrontiers: LangFrontierDetails["frontiers"] = {
      ...(d1Res?.frontierDetails ?? {}),
      ...(compInfo?.frontierSCDetails?.length ? { sc: compInfo.frontierSCDetails } : {}),
      ...(d2Res?.frontierWebDetails?.length ? { web: d2Res.frontierWebDetails } : {}),
    }
    const rawMetricPicks = meta.isIdeal
      ? {}
      : {
          speed: [...(d1Res?.fastestPicks ?? []), ...(d3Res?.fastestPicks ?? [])],
          speedSafe: d3Res?.stats.unsafePresent ? [...(d1Res?.fastestPicks ?? []), ...(d3SafeRes?.fastestPicks ?? [])] : [],
          speedWarm:
            d1Res?.warmFastestPicks || d3Res?.warmFastestPicks
              ? [...(d1Res?.warmFastestPicks ?? d1Res?.fastestPicks ?? []), ...(d3Res?.warmFastestPicks ?? d3Res?.fastestPicks ?? [])]
              : [],
          memory: [...(d1Res?.leanestPicks ?? []), ...(d3Res?.leanestPicks ?? []), ...(d4Res?.startupPick ? [d4Res.startupPick] : [])],
          memorySafe: d3Res?.stats.unsafePresent
            ? [...(d1Res?.leanestPicks ?? []), ...(d3SafeRes?.leanestPicks ?? []), ...(d4Res?.startupPick ? [d4Res.startupPick] : [])]
            : [],
          size: d1Res?.compactPicks ?? [],
          compile: compInfo?.compilePicks ?? [],
          startup: d4Res?.startupPick ? [d4Res.startupPick] : [],
        }
    const hasAnyMetricPicks = Object.values(rawMetricPicks).some(arr => arr && arr.length > 0)
    if (Object.keys(rawFrontiers).length > 0 || hasAnyMetricPicks || d2Res?.webPicks) {
      const picks: FrontierTaskPick[] = []
      const pickMap = new Map<string, number>()
      const internPick = (p: FrontierTaskPick): number => {
        const k = `${p.variantId}|${p.elapsedSec}|${p.warmMeasured ? 1 : 0}|${p.perfScore}|${p.compileMs ?? ''}`
        const existing = pickMap.get(k)
        if (existing != null) return existing
        const idx = picks.length
        picks.push(p)
        pickMap.set(k, idx)
        return idx
      }
      const compactFrontiers: LangFrontierDetails["frontiers"] = {}
      for (const [fk, dots] of Object.entries(rawFrontiers) as [keyof LangFrontierDetails["frontiers"], FrontierDotDetail[] | undefined][]) {
        if (!dots) continue
        compactFrontiers[fk] = dots.map(dot => {
          const { tasks, ...rest } = dot
          return tasks?.length ? { ...rest, pickIdx: tasks.map(internPick) } : rest
        })
      }
      const metricPicks: NonNullable<LangFrontierDetails["metricPicks"]> = {}
      for (const [mk, arr] of Object.entries(rawMetricPicks) as [keyof NonNullable<LangFrontierDetails["metricPicks"]>, FrontierTaskPick[] | undefined][]) {
        if (arr && arr.length > 0) metricPicks[mk] = arr.map(internPick)
      }
      frontierDetailsByLang[meta.id] = {
        picks,
        ...(Object.keys(metricPicks).length > 0 ? { metricPicks } : {}),
        ...(d2Res?.webPicks ? { webPicks: d2Res.webPicks } : {}),
        frontiers: compactFrontiers,
      }
    }

    if (meta.hasFormalVerifier && !meta.isDisp && d5Res.taskEntry != null) {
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

    const execVals = [d1Res?.stats.hv, d2Res?.stats.hv, d3Res?.stats.hv, d4Res?.stats.hv, d6Res?.stats.hv].filter(
      (v): v is number => typeof v === "number",
    )
    const execSafeVals = [d1Res?.stats.hv, d2Res?.stats.hv, d3SafeRes?.stats.hv, d4Res?.stats.hv, d6Res?.stats.hv].filter(
      (v): v is number => typeof v === "number",
    )
    const hasWorkloadSuite = Boolean(d1Res || d2Res || d3Res || d6Res)
    const hasSafeWorkloadSuite = Boolean(d1Res || d2Res || d3SafeRes || d6Res)
    const execHv = hasWorkloadSuite && execVals.length > 0 ? +(execVals.reduce((a, b) => a + b, 0) / execVals.length).toFixed(1) : null
    const execSafeHv =
      hasSafeWorkloadSuite && execSafeVals.length > 0 ? +(execSafeVals.reduce((a, b) => a + b, 0) / execSafeVals.length).toFixed(1) : null

    const univHv = execHv != null && d5Res.stats.hv != null ? +((execHv * 5 + d5Res.stats.hv) / 6).toFixed(1) : null
    const univSafeHv =
      execSafeHv != null && d5Res.stats.hv != null ? +((execSafeHv * 5 + d5Res.stats.hv) / 6).toFixed(1) : null

    const qualities = buildQualityScores({
      execHv,
      execDomsCount: execVals.length,
      d1: d1Res,
      d2: d2Res,
      d3: d3Res,
      d4: d4Res,
      d5: d5Res,
      d6: d6Res,
      compileMs: compInfo?.compileMs ?? null,
      assurance: assur.assurance,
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
        d6: d6Res,
        compileMs: compInfo?.compileMs ?? null,
        assurance: assur.assurance,
      })
      qualitiesSafe = { balance: qs.balance, speed: qs.speed, memory: qs.memory }
    }

    const tasks: Record<string, TaskEntry> = {
      ...(d1Res?.taskEntries ?? {}),
      ...(d2Res?.taskEntries ?? {}),
      ...(d3Res?.taskEntries ?? {}),
      ...(d4Res ? { "d4:helloworld": d4Res.taskEntry } : {}),
      ...(d5Res.taskEntry ? { "d5:vericoding": d5Res.taskEntry } : {}),
      ...(d6Res?.taskEntries ?? {}),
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

    const hasWarmJit = Boolean(d1Res?.warmSpeedRatios || d3Res?.warmSpeedRatios)
    const warmRatios = hasWarmJit
      ? [...(d1Res?.warmSpeedRatios ?? d1Res?.speedRatios ?? []), ...(d3Res?.warmSpeedRatios ?? d3Res?.speedRatios ?? [])]
      : []
    const warmSpeed: QualityScore | undefined =
      hasWarmJit && warmRatios.length > 0
        ? (() => {
            const gm = geoMean(warmRatios)
            return {
              score: +(normMinLog(gm, 1, 100) * 100).toFixed(1),
              rawValue: +gm.toFixed(2),
              headline: `${gm < 10 ? gm.toFixed(2) : gm.toFixed(1)}×`,
              subline: `${warmRatios.length} tasks (JIT steady)`,
              tasksCount: warmRatios.length,
              lowerBetter: true,
            }
          })()
        : undefined

    return {
      id: meta.id,
      label: meta.label,
      family: meta.family,
      assurance: assur.assurance,
      assuranceLo: assur.assuranceLo,
      assuranceHi: assur.assuranceHi,
      ...(assur.rangeLo != null ? { assuranceRangeLo: assur.rangeLo } : {}),
      ...(assur.rangeHi != null ? { assuranceRangeHi: assur.rangeHi } : {}),
      assuranceClass: assur.evidenceClass,
      assuranceNote: meta.assuranceNote,
      assuranceBreakdown: assur.breakdown,
      ...(meta.hasFormalVerifier ? { hasFormalVerifier: true } : {}),
      isDisp: Boolean(meta.isDisp),
      isIdeal: Boolean(meta.isIdeal),
      localMeasured: localPack.localMeasuredLangs.has(meta.id),
      compileMs: compInfo?.compileMs ?? null,
      ...(localPack.compileRssByLang.has(meta.id) ? { compileRssMb: localPack.compileRssByLang.get(meta.id) } : {}),
      ...(localPack.insRatioByLang.has(meta.id) ? { insRatio: localPack.insRatioByLang.get(meta.id) } : {}),
      ...(localPack.jitOverheadByLang.has(meta.id) ? { jitOverheadMs: localPack.jitOverheadByLang.get(meta.id) } : {}),
      ...(compInfo?.frontierSC ? { frontierSC: compInfo.frontierSC } : {}),
      execDomsCount: execVals.length,
      execHv,
      execSafeHv,
      univHv,
      univSafeHv,
      qualities,
      ...(qualitiesSafe ? { qualitiesSafe } : {}),
      ...(warmSpeed ? { warmSpeed, jitMeasured: true } : {}),
      d1: d1Res?.stats ?? null,
      d2: d2Res?.stats ?? null,
      d3: d3Res?.stats ?? null,
      d3Safe: d3SafeRes?.stats ?? null,
      d4: d4Res?.stats ?? null,
      d5: d5Res.stats,
      d6: d6Res?.stats ?? null,
      tasks,
      ...(tasksSafe ? { tasksSafe } : {}),
    }
  })

  // Keep every language with at least one measured domain (local or D2/D5) plus Disp goal target.
  const languages = allLanguages.filter(
    l => l.isIdeal || l.d1 || l.d2 || l.d3 || l.d4 || l.d6 || (l.d5.hv != null && l.d5.hv > 0) || l.d5.pilotPassed != null,
  )

  const generatedAt = new Date().toISOString()

  const domains: DomainMeta[] = [
    {
      id: "d1",
      short: "Numeric",
      label: "Numeric & Systems",
      status: "active",
      dims: 3,
      axes: "Wall Time × Peak RSS × Gzipped Code Size (same hardware)",
      plain: `10 CPU & memory algorithms run locally through bench/suite (${suiteJson.workload} workload, ${localPack.localMeasuredLangs.size} languages, paired against GCC -O2 on ${suiteJson.primaryMachine}).`,
      source: `Local bench/suite (${localPack.localMeasuredLangs.size} languages · ${suiteJson.workload} · ${suiteJson.totalTrials.toLocaleString("en-US")} suite trials)`,
      sourceUrl: SUITE_README_URL,
    },
    {
      id: "d2",
      short: "Web",
      label: "Web I/O & Tail",
      status: "active",
      dims: 3,
      axes: "Throughput (req/s) × Avg Latency × Max Tail Latency",
      plain: "High-concurrency HTTP servers and database queries under load on TechEmpower's 28-core cluster (external domain).",
      source: `TechEmpower Round 23 ph.json (${d2Pack.realisticFrameworkCount} realistic frameworks · json, fortune, db)`,
      sourceUrl: `${TFB_WEB}#section=data-r23`,
    },
    {
      id: "d3",
      short: "Dynamic",
      label: "Dynamic & Parsing",
      status: "active",
      dims: 2,
      axes: "Wall Time × Peak RSS (same hardware, safe/no-FFI audited)",
      plain: "Pointer-heavy data structures and JSON parsing (LRU, Merkle trees, JSON) measured locally through bench/suite.",
      source: `Local bench/suite (${localPack.d3TaskMetas.length} dynamic tasks · ${localPack.localMeasuredLangs.size} languages)`,
      sourceUrl: SUITE_README_URL,
    },
    {
      id: "d4",
      short: "Startup",
      label: "Cold Startup",
      status: "active",
      dims: 2,
      axes: "Cold Startup (ms) × Peak RSS Memory (MB)",
      plain: "How fast a fresh process starts and prints hello world, and how much RAM it takes just to boot, measured locally.",
      source: `Local bench/suite helloworld (${localPack.localMeasuredLangs.size} languages)`,
      sourceUrl: SUITE_README_URL,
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
      status: "active",
      dims: 2,
      axes: "Cold Build CPU ms × Single-Leaf Incremental Edit CPU ms",
      plain: `Multi-module compilation scaling (functions, generics, nominal types + kernel proof leaves) measuring cold builds and single-leaf incremental rebuilds${localPack.suiteNoisy ? " (measured on shared host — NOISY caveat applies)" : ""}.`,
      source: `Local bench/suite D6 (${localPack.d6TaskMetas.length} compile-scaling suites · CPU time)`,
      sourceUrl: SUITE_README_URL,
    },
  ]

  const d5VariantRows: BenchmarkVariantRow[] = languages
    .filter(l => l.hasFormalVerifier && !l.isIdeal && l.tasks["d5:vericoding"])
    .map(l => {
      const te = l.tasks["d5:vericoding"]!
      return {
        id: `${l.id}:vericoding`,
        langId: l.id,
        langLabel: l.label,
        family: l.family,
        assurance: l.assurance,
        assuranceLo: l.assuranceLo,
        assuranceHi: l.assuranceHi,
        assuranceClass: l.assuranceClass,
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
    d5Winners.push({ category: "Smallest Kernel", langId: d5MinTcb.langId, langLabel: d5MinTcb.langLabel, valueDisplay: `${d5MinTcb.tcbLoc!.toLocaleString("en-US")} LOC`, variant: d5MinTcb.variant })
  }

  const benchmarks: BenchmarkTaskMeta[] = [
    ...localPack.d1TaskMetas,
    ...d2Pack.taskMetas,
    ...localPack.d3TaskMetas,
    localPack.d4TaskMeta,
    {
      id: "d5:vericoding",
      domain: "d5",
      key: "vericoding",
      name: "Vericoding & Kernel TCB",
      summary: "Automated specification verification pass rate (12,504 tasks) paired with trusted verifier kernel size (LOC).",
      qualities: ["trust"],
      measuredDims: ["Spec Reach", "Kernel TCB", "Verified Speed"],
      externalUrl: VERICODING_URL,
      baselineLabel: `Best pass: 82.2% (Dafny) · Smallest TCB: ${KERNEL_TCB_LOC} LOC (Disp)`,
      primaryMetric: { key: "passPct", label: "Pass Rate", unit: "%", lowerBetter: false },
      winners: d5Winners,
      variantCount: d5VariantRows.length,
      langCount: d5VariantRows.length,
    },
    ...localPack.d6TaskMetas,
  ]

  const variantsPayload: BenchmarkVariantsPayload = {
    generatedAt,
    byBenchmark: {
      ...localPack.variantsByBenchmark,
      ...d2Pack.variantsByBenchmark,
      "d5:vericoding": d5VariantRows,
    },
  }

  const bounds: StatusSummaryPayload["bounds"] = {
    d1: { memFloorMb: D1_MEM_FLOOR, memMaxMb: D1_MEM_MAX, gzMinB: D1_GZ_MIN, gzMaxB: D1_GZ_MAX, timeSpanX: 100, taskBestSec: localPack.bestTimeByTask },
    d2: { rpsFloorFrac: 0.005, latAvgMs: [0.2, 100], latMaxMs: [1.0, 500], taskBestRps: d2Pack.bestRpsByTask },
    d3: { memFloorMb: D3_MEM_FLOOR, memMaxMb: D3_MEM_MAX, timeSpanX: 100, taskBestMs: localPack.d3BestMs, plbNodeMs: {} },
    d4: { startupMs: [D4_TIME_LO, D4_TIME_HI], minRamMb: [D4_MEM_LO, D4_MEM_HI] },
    d5: { passPct: [0, 100], tcbLoc: [D5_TCB_LO, D5_TCB_HI], verifSpeed: [D5_SPD_LO, D5_SPD_HI] },
    d6: { coldMs: [D6_COLD_LO, D6_COLD_HI], incrLeafMs: [D6_LEAF_LO, D6_LEAF_HI] },
  }

  const nativeRows = localPack.dispNativeRows
  const nativeClbg = nativeRows.filter(r => r.isClbg)
  const nativeRatios = nativeClbg.map(r => r.ratioVsC).filter((x): x is number => typeof x === "number" && x > 0)
  const nativeGzs = nativeClbg.map(r => r.dispGzBytes).filter((x): x is number => typeof x === "number" && x > 0)
  const nativeHw = nativeRows.find(r => r.key === "helloworld")
  const dispNativeSummary: DispNativeSummary | undefined = nativeRows.length > 0
    ? {
        recordedAt: suiteJson.latestRecordedAt || suiteJson.generatedAt,
        revision: suiteJson.gitRev,
        machine: suiteJson.primaryMachine,
        cpuModel: localPack.primaryCpuModel,
        workload: suiteJson.workload,
        totalTrials: suiteJson.totalTrials,
        totalCount: nativeRows.length,
        clbgCount: nativeClbg.length,
        clbgGeoRatioVsC: nativeRatios.length > 0 ? +geoMean(nativeRatios).toFixed(2) : null,
        clbgGeoGzBytes: nativeGzs.length > 0 ? Math.round(geoMean(nativeGzs)) : 0,
        startupMs: nativeHw ? nativeHw.medianMs : null,
        startupRssMb: nativeHw ? nativeHw.maxRssMb : null,
        rows: nativeRows,
      }
    : undefined

  const assuranceMeta: AssuranceMeta | undefined = assuranceScores
    ? {
        modelVersion: assuranceScores.model_version,
        calibrationPresent: assuranceScores.calibration_present,
        nCellsScored: assuranceScores.n_cells_scored,
        nAiReviewedCells: assuranceScores.n_ai_reviewed_cells,
        calibration: assuranceScores.calibration_summary
          ? {
              nCases: assuranceScores.calibration_summary.n_cases ?? 0,
              panelBrierCal: assuranceScores.calibration_summary.panel?.brier_cal ?? null,
              panelEceCal: assuranceScores.calibration_summary.panel?.ece_cal ?? null,
              panelRocAuc: assuranceScores.calibration_summary.panel?.roc_auc ?? null,
              panelAccuracy: assuranceScores.calibration_summary.panel?.accuracy ?? null,
              agreementRate: assuranceScores.calibration_summary.panel?.agreement_rate ?? null,
              meanAbsDisagreement: assuranceScores.calibration_summary.panel?.mean_abs_disagreement ?? null,
              models: assuranceScores.calibration_summary.models
                ? Object.fromEntries(
                    Object.entries(assuranceScores.calibration_summary.models).map(([m, v]) => [
                      m,
                      {
                        brierRaw: v.brier_raw ?? null,
                        brierCal: v.brier_cal ?? null,
                        eceCal: v.ece_cal ?? null,
                        rocAuc: v.roc_auc ?? null,
                        accuracy: v.accuracy ?? null,
                      },
                    ]),
                  )
                : undefined,
            }
          : null,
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
        "Same-hardware local D1/D3/D4/D6 measurements unified with heterogeneous D2 Web and D5 Proofs",
      ],
    },
    qualities: QUALITIES,
    domains,
    benchmarks,
    bounds,
    suiteMeta: {
      primaryMachine: suiteJson.primaryMachine,
      workload: suiteJson.workload,
      totalTrials: suiteJson.totalTrials,
      nMachines: suiteJson.nMachines,
      noiseVerdict: localPack.primaryNoiseVerdict,
      recordedAt: suiteJson.latestRecordedAt,
      localLangCount: localPack.localMeasuredLangs.size,
    },
    ...(assuranceMeta ? { assuranceMeta } : {}),
    sources: [
      { domain: "Metric", name: "Auger, Bader, Brockhoff & Zitzler (TCS 2012)", url: "https://inria.hal.science/inria-00638989/document#page=3" },
      { domain: "Numeric, Dynamic, Startup & Locality (D1/D3/D4/D6)", name: `Local bench/suite (${localPack.localMeasuredLangs.size} languages, ${suiteJson.totalTrials.toLocaleString("en-US")} trials)`, url: SUITE_README_URL },
      { domain: "Web (D2)", name: "TechEmpower Framework Benchmarks Round 23 (ph.json, realistic)", url: TFB_URL },
      { domain: "Proofs (D5)", name: "Vericoding Benchmark (Bursuc et al., Sep 2025, Table 3)", url: VERICODING_URL },
      { domain: "Safety", name: "Chromium Memory Safety (~70% high-severity bugs)", url: "https://www.chromium.org/Home/chromium-security/memory-safety/" },
    ],
    languages,
    selfRunCounts: {
      dispClbg: localPack.dispClbgDetail.length,
      dispD3: localPack.dispD3Detail.length,
      dispD4: localPack.dispD4.length,
      dispD5Pilot: selfRuns.dispD5Pilot.length,
      dispNativeElf: nativeRows.length,
    },
    ...(dispNativeSummary ? { dispNativeSummary } : {}),
  }

  const numbersPayload: StatusNumbersPayload = {
    generatedAt,
    calibrationNote:
      `D1 Numeric (10 tasks), D3 Dynamic (${localPack.d3TaskMetas.length} tasks), D4 Startup (helloworld), Compile Time, and D6 Change Locality (${localPack.d6TaskMetas.length} compile-scaling suites) are measured directly on the same bare-metal hardware via bench/suite/ (${localPack.localMeasuredLangs.size} languages, ${suiteJson.totalTrials.toLocaleString("en-US")} total trials, paired against GCC -O2 in-campaign — zero cross-hardware calibration). External corpora are restricted to non-local domains: D2 TechEmpower R23 Web and D5 Vericoding Proofs.`,
    bounds,
    dispClbg: localPack.dispClbgDetail,
    dispD3: localPack.dispD3Detail,
    dispD4: localPack.dispD4,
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
      clbg: [] as ExternalClbgSnapshotRow[],
      tfb: d2Pack.externalSnapshot,
      plb: [] as ExternalPlbSnapshotRow[],
      d5: externalD5,
    },
  }

  const frontierDetailsPayload: FrontierDetailsPayload = {
    generatedAt,
    byLang: Object.fromEntries(languages.filter(l => frontierDetailsByLang[l.id]).map(l => [l.id, frontierDetailsByLang[l.id]!])),
  }

  let totalVariants = 0
  let totalBenchmarks = 0
  const domainOutputs: { dom: DomainId; path: string; payload: BenchmarkVariantsPayload; nBench: number; nVars: number }[] = []
  for (const dom of DOMAIN_IDS) {
    const byBenchmark: Record<string, BenchmarkVariantRow[]> = {}
    for (const [k, rows] of Object.entries(variantsPayload.byBenchmark)) {
      if (k.startsWith(`${dom}:`)) {
        byBenchmark[k] = rows
        totalVariants += rows.length
        totalBenchmarks++
      }
    }
    const nBench = Object.keys(byBenchmark).length
    const nVars = Object.values(byBenchmark).reduce((s, a) => s + a.length, 0)
    domainOutputs.push({
      dom,
      path: resolve(OUT_VARIANTS_DIR, `${dom}.json`),
      payload: { generatedAt, byBenchmark },
      nBench,
      nVars,
    })
  }

  const allOutputs: StatusOutputSpec[] = [
    { path: OUT_SUMMARY_PATH, payload: summaryPayload, pretty: true },
    { path: OUT_NUMBERS_PATH, payload: numbersPayload, pretty: true },
    { path: OUT_FRONTIER_DETAILS_PATH, payload: frontierDetailsPayload, pretty: false },
    ...domainOutputs.map(d => ({ path: d.path, payload: d.payload, pretty: false })),
  ]

  // Offline consistency check across all 9 generated status JSON files against the committed
  // local bench-suite, disp-self-runs, assurance scores, and D2 TechEmpower snapshot (`variants/d2.json`).
  if (CHECK) {
    const drifted = checkStatusOutputs(allOutputs, REPO)
    if (drifted.length > 0) {
      console.error(`lang-benchmarks check failed: ${drifted.length} stale status JSON file(s):`)
      for (const rel of drifted) console.error(`  - ${rel}`)
      console.error("Run `cd website && npm run lang-benchmarks -- --offline` to regenerate them.")
      process.exit(1)
    }
    console.log(
      `lang-benchmarks check ok: ${allOutputs.length} status JSON files up to date ` +
      `(${languages.length} languages, ${totalBenchmarks} benchmarks, ${totalVariants} variants)`,
    )
    return
  }

  writeFileSync(OUT_SUMMARY_PATH, JSON.stringify(summaryPayload, null, 2) + "\n")
  writeFileSync(OUT_NUMBERS_PATH, JSON.stringify(numbersPayload, null, 2) + "\n")
  const frontierText = JSON.stringify(frontierDetailsPayload) + "\n"
  writeFileSync(OUT_FRONTIER_DETAILS_PATH, frontierText)
  console.log(`Wrote ${OUT_FRONTIER_DETAILS_PATH} (${Object.keys(frontierDetailsPayload.byLang).length} languages, ${(Buffer.byteLength(frontierText, "utf8") / 1024).toFixed(1)} KiB)`)
  mkdirSync(OUT_VARIANTS_DIR, { recursive: true })
  for (const d of domainOutputs) {
    const text = JSON.stringify(d.payload) + "\n"
    writeFileSync(d.path, text)
    const kb = (Buffer.byteLength(text, "utf8") / 1024).toFixed(1)
    console.log(`Wrote ${d.path} (${d.nBench} benchmarks, ${d.nVars} variants, ${kb} KiB)`)
  }
  console.log(`Wrote ${OUT_SUMMARY_PATH} (${languages.length} languages: ${localPack.localMeasuredLangs.size} local + external D2/D5, ${benchmarks.length} benchmarks)`)
  console.log(`Wrote ${OUT_VARIANTS_DIR}/d{1..6}.json (${totalVariants} variants across ${totalBenchmarks} benchmarks)`)
  console.log(`Wrote ${OUT_NUMBERS_PATH} (TFB=${d2Pack.externalSnapshot.length}, D5=${externalD5.length}, external CLBG/PLB removed)`)
  for (const l of languages.filter(x => x.localMeasured || x.isDisp || x.hasFormalVerifier)) {
    console.log(
      `  ${l.label.padEnd(20)} A=${l.assurance.toFixed(1).padStart(4)} | Spd=${l.qualities.speed.headline.padStart(6)} Mem=${l.qualities.memory.headline.padStart(6)} Sz=${l.qualities.conciseness.headline.padStart(6)} Cmp=${l.qualities.compile.headline.padStart(7)} Loc=${l.qualities.locality.headline.padStart(7)} | Exec=${String(l.execHv ?? "—").padStart(4)}`,
    )
  }
}

export interface StatusOutputSpec {
  path: string
  payload: { generatedAt: string }
  pretty: boolean
}

/// Compare generated status payloads against files on disk, ignoring only top-level `generatedAt`.
export function checkStatusOutputs(outputs: StatusOutputSpec[], repoRoot = REPO): string[] {
  const drifted: string[] = []
  for (const { path, payload, pretty } of outputs) {
    const rel = relative(repoRoot, path)
    if (!existsSync(path)) {
      drifted.push(`${rel} (missing)`)
      continue
    }
    const diskText = readFileSync(path, "utf8")
    let diskGeneratedAt = payload.generatedAt
    try {
      const parsed = JSON.parse(diskText) as { generatedAt?: unknown }
      if (typeof parsed.generatedAt === "string") diskGeneratedAt = parsed.generatedAt
    } catch {
      drifted.push(`${rel} (invalid JSON)`)
      continue
    }
    const expectedText = JSON.stringify({ ...payload, generatedAt: diskGeneratedAt }, null, pretty ? 2 : undefined) + "\n"
    if (diskText !== expectedText) {
      drifted.push(rel)
    }
  }
  return drifted
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  main().catch(err => {
    console.error(err)
    process.exit(1)
  })
}
