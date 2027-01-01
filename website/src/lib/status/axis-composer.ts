/// Composable metric definitions, axis set evaluation, and presets for `/status`.
/// Any axis holds 1 metric (real physical units + automatic Pareto curves on co-measured pairs)
/// or 2+ metrics (auto-averaged 0–100 capability index).

import type { HvLangRow } from '$lib/status/benchmarks'

export type MetricId =
  | 'speed'
  | 'memory'
  | 'size'
  | 'startup'
  | 'idleRam'
  | 'compileTime'
  | 'compileRssMb'
  | 'insRatio'
  | 'changeLocality'
  | 'webRps'
  | 'webTail'
  | 'proofs'
  | 'tcbLoc'
  | 'assurance'

export type PlotViewMode = '2d' | 'profile' | '3d' | 'crossover'

export interface MetricDef {
  id: MetricId
  label: string
  short: string
  scale: 'log' | 'linear'
  min: number
  max: number
  lowerBetter: boolean
  ticks: number[]
  unitHint: string
  fmt: (v: number) => string
  fmtTick: (v: number) => string
}

export interface AxisPreset {
  id: string
  label: string
  y: MetricId[]
  x: MetricId[]
  note: string
}

export interface AxisEval {
  val: number
  norm: number
  text: string
  isIndex: boolean
  covCount: number
  covTotal: number
}

export interface AxisSpec {
  title: string
  scale: 'log' | 'linear'
  min: number
  max: number
  ticks: number[]
  fmtTick: (v: number) => string
  betterHigh: boolean
  axisLabel: string
  isIndex: boolean
}

export const ALL_METRIC_IDS: MetricId[] = [
  'speed',
  'memory',
  'size',
  'startup',
  'idleRam',
  'compileTime',
  'compileRssMb',
  'insRatio',
  'changeLocality',
  'webRps',
  'webTail',
  'proofs',
  'tcbLoc',
  'assurance',
]

export const VALID_METRIC_SET = new Set<string>(ALL_METRIC_IDS)

export const PERF_Y_SET: MetricId[] = ['startup', 'compileTime', 'speed', 'memory']
export const OVERALL_Y_SET: MetricId[] = ['speed', 'memory', 'size', 'startup', 'webRps']
export const DEFAULT_Y_SET: MetricId[] = PERF_Y_SET
export const DEFAULT_X_SET: MetricId[] = ['size']
export const DEFAULT_PROFILE_ORDER: MetricId[] = ['assurance', 'speed', 'memory', 'size', 'startup', 'compileTime', 'changeLocality', 'webRps', 'proofs']

export const METRIC_DEFS: Record<MetricId, MetricDef> = {
  speed: {
    id: 'speed',
    label: 'Speed',
    short: 'Speed',
    scale: 'log',
    min: 0.9,
    max: 500,
    lowerBetter: true,
    ticks: [1, 3, 10, 30, 100, 300],
    unitHint: 'lower × = faster (1.00× = fastest per task)',
    fmt: v => `${v < 10 ? v.toFixed(2) : v.toFixed(1)}×`,
    fmtTick: v => `${v < 10 && !Number.isInteger(v) ? +v.toFixed(2) : Math.round(v)}×`,
  },
  memory: {
    id: 'memory',
    label: 'Memory',
    short: 'RAM',
    scale: 'log',
    min: 0.5,
    max: 700,
    lowerBetter: true,
    ticks: [0.5, 2, 8, 32, 125, 500],
    unitHint: 'lower MB = leaner working-set RAM',
    fmt: v => (v < 10 ? `${v.toFixed(1)} MB` : `${Math.round(v)} MB`),
    fmtTick: v => `${v < 10 && !Number.isInteger(v) ? +v.toFixed(1) : Math.round(v)}MB`,
  },
  size: {
    id: 'size',
    label: 'Code Size',
    short: 'Size',
    scale: 'log',
    min: 200,
    max: 3000,
    lowerBetter: true,
    ticks: [250, 500, 1000, 2000],
    unitHint: 'lower B = shorter gzipped source',
    fmt: v => `${Math.round(v)} B`,
    fmtTick: v => `${Math.round(v)}B`,
  },
  startup: {
    id: 'startup',
    label: 'Startup',
    short: 'Start',
    scale: 'log',
    min: 0.45,
    max: 450,
    lowerBetter: true,
    ticks: [0.5, 1, 2, 5, 15, 50, 200],
    unitHint: 'lower ms = faster cold process boot',
    fmt: v => (v < 10 ? `${v.toFixed(1)} ms` : `${Math.round(v)} ms`),
    fmtTick: v => `${v < 10 && !Number.isInteger(v) ? +v.toFixed(1) : Math.round(v)}ms`,
  },
  idleRam: {
    id: 'idleRam',
    label: 'Idle RAM',
    short: 'Idle',
    scale: 'log',
    min: 0.25,
    max: 220,
    lowerBetter: true,
    ticks: [0.5, 1, 2, 5, 15, 50, 150],
    unitHint: 'lower MB = smaller hello-world idle RSS',
    fmt: v => (v < 10 ? `${v.toFixed(1)} MB` : `${Math.round(v)} MB`),
    fmtTick: v => `${v < 10 && !Number.isInteger(v) ? +v.toFixed(1) : Math.round(v)}MB`,
  },
  compileTime: {
    id: 'compileTime',
    label: 'Compile Time',
    short: 'Compile',
    scale: 'log',
    min: 5,
    max: 40_000,
    lowerBetter: true,
    ticks: [10, 50, 250, 1_000, 5_000, 25_000],
    unitHint: 'lower ms = faster cold compilation across 15 local runtime tasks',
    fmt: v => (v < 1000 ? `${Math.round(v)} ms` : `${(v / 1000).toFixed(2)} s`),
    fmtTick: v => (v >= 1000 ? `${+(v / 1000).toFixed(1)}s` : `${Math.round(v)}ms`),
  },
  compileRssMb: {
    id: 'compileRssMb',
    label: 'Compile Peak RSS',
    short: 'Comp RAM',
    scale: 'log',
    min: 10,
    max: 8_000,
    lowerBetter: true,
    ticks: [16, 64, 256, 1024, 4096],
    unitHint: 'lower MB = smaller peak compiler process-tree RSS',
    fmt: v => (v < 10 ? `${v.toFixed(1)} MB` : v >= 1024 ? `${(v / 1024).toFixed(2)} GB` : `${Math.round(v)} MB`),
    fmtTick: v => (v >= 1024 ? `${+(v / 1024).toFixed(1)}GB` : `${Math.round(v)}MB`),
  },
  insRatio: {
    id: 'insRatio',
    label: 'Retired Instructions',
    short: 'Instr',
    scale: 'log',
    min: 0.5,
    max: 500,
    lowerBetter: true,
    ticks: [0.5, 1, 3, 10, 30, 100, 300],
    unitHint: 'lower × = fewer retired CPU instructions vs. GCC -O2 (hardware PMU)',
    fmt: v => `${v < 10 ? v.toFixed(2) : v.toFixed(1)}×`,
    fmtTick: v => `${v < 10 && !Number.isInteger(v) ? +v.toFixed(2) : Math.round(v)}×`,
  },
  changeLocality: {
    id: 'changeLocality',
    label: 'Change Locality',
    short: 'Locality',
    scale: 'log',
    min: 5,
    max: 20_000,
    lowerBetter: true,
    ticks: [10, 50, 250, 1_000, 5_000, 15_000],
    unitHint: 'lower CPU ms = faster single-leaf incremental rebuild (D6)',
    fmt: v => (v < 1000 ? `${Math.round(v)} ms` : `${(v / 1000).toFixed(2)} s`),
    fmtTick: v => (v >= 1000 ? `${+(v / 1000).toFixed(1)}s` : `${Math.round(v)}ms`),
  },
  webRps: {
    id: 'webRps',
    label: 'Web RPS',
    short: 'Web',
    scale: 'log',
    min: 4_000,
    max: 3_200_000,
    lowerBetter: false,
    ticks: [10_000, 50_000, 200_000, 600_000, 2_000_000],
    unitHint: 'higher req/s = faster TechEmpower HTTP throughput',
    fmt: v => (v >= 1_000_000 ? `${(v / 1_000_000).toFixed(2)}M/s` : `${Math.round(v / 1000)}k/s`),
    fmtTick: v => (v >= 1_000_000 ? `${+(v / 1_000_000).toFixed(1)}M` : `${Math.round(v / 1000)}k`),
  },
  webTail: {
    id: 'webTail',
    label: 'Web Tail',
    short: 'Tail',
    scale: 'log',
    min: 2,
    max: 350,
    lowerBetter: true,
    ticks: [3, 6, 15, 40, 100, 250],
    unitHint: 'lower ms = tighter worst-case max latency',
    fmt: v => (v < 10 ? `${v.toFixed(2)} ms` : `${v.toFixed(1)} ms`),
    fmtTick: v => `${v < 10 && !Number.isInteger(v) ? +v.toFixed(1) : Math.round(v)}ms`,
  },
  proofs: {
    id: 'proofs',
    label: 'Proofs',
    short: 'Proofs',
    scale: 'linear',
    min: 0,
    max: 100,
    lowerBetter: false,
    ticks: [0, 25, 50, 75, 100],
    unitHint: 'higher % = broader automated Vericoding proof reach',
    fmt: v => `${v.toFixed(1)}%`,
    fmtTick: v => `${+v.toFixed(1)}%`,
  },
  tcbLoc: {
    id: 'tcbLoc',
    label: 'Kernel LOC',
    short: 'TCB',
    scale: 'log',
    min: 250,
    max: 1_200_000,
    lowerBetter: true,
    ticks: [471, 6_000, 50_000, 500_000],
    unitHint: 'lower LOC = smaller auditable trusted verification kernel',
    fmt: v => (v >= 1_000_000 ? `${(v / 1_000_000).toFixed(1)}M` : v >= 1_000 ? `${Math.round(v / 1000)}k` : `${Math.round(v)}`),
    fmtTick: v => (v >= 1_000_000 ? `${+(v / 1_000_000).toFixed(1)}M` : v >= 1_000 ? `${+(v / 1000).toFixed(v < 10_000 ? 1 : 0)}k` : `${Math.round(v)}`),
  },
  assurance: {
    id: 'assurance',
    label: 'Assurance',
    short: 'Assurance',
    scale: 'linear',
    min: 0,
    max: 100,
    lowerBetter: false,
    ticks: [0, 25, 50, 75, 100],
    unitHint: '0–100 continuous assurance combining language safety, compiler TCB, verification evidence, and calibrated AI audits',
    fmt: v => v.toFixed(1),
    fmtTick: v => `${Math.round(v)}`,
  },
}

export const AXIS_PRESETS: AxisPreset[] = [
  {
    id: 'perf-size',
    label: 'Perf vs size',
    y: PERF_Y_SET,
    x: ['size'],
    note: 'Lines connect each language’s best trade-offs between Performance (50% speed · 20% RAM · 15% startup · 15% compile/JIT) and compressed code size.',
  },
  {
    id: 'perf-assurance',
    label: 'Perf vs assurance',
    y: PERF_Y_SET,
    x: ['assurance'],
    note: 'Lines connect each language’s trade-offs between Performance and continuous 0–100 Assurance across compiler profiles and tracks; whiskers show credible intervals.',
  },
  {
    id: 'overall',
    label: 'Overall vs assurance',
    y: OVERALL_Y_SET,
    x: ['assurance'],
    note: 'Overall averages available scores for speed, memory, code size, startup and web throughput against continuous 0–100 Assurance (with credible intervals).',
  },
  {
    id: 'speed-size',
    label: 'Speed vs size',
    y: ['speed'],
    x: ['size'],
    note: 'Lines connect the best trade-offs between speed and compressed code size across 10 numeric tasks.',
  },
  {
    id: 'speed-ram',
    label: 'Speed vs RAM',
    y: ['speed'],
    x: ['memory'],
    note: 'Lines show the best speed and memory trade-offs on numeric tasks. Points include dynamic workloads.',
  },
  {
    id: 'startup-idle',
    label: 'Startup vs idle RAM',
    y: ['startup'],
    x: ['idleRam'],
    note: 'Time to start a Hello World program and the memory it uses while idle on the local suite.',
  },
  {
    id: 'speed-compile',
    label: 'Speed vs compile',
    y: ['speed'],
    x: ['compileTime'],
    note: 'Runtime slowdown vs. cold compile time measured on the same machine across 15 local runtime tasks.',
  },
  {
    id: 'compile-locality',
    label: 'Locality vs compile',
    y: ['changeLocality'],
    x: ['compileTime'],
    note: 'Incremental single-leaf rebuild CPU time (D6) vs. cold compile time across local scaling suites.',
  },
  {
    id: 'one-off-cli',
    label: 'One-off CLI',
    y: ['startup', 'idleRam'],
    x: ['compileTime'],
    note: 'Short-lived commands where cold startup, idle RAM, and build time dominate steady-state execution.',
  },
  {
    id: 'edit-test',
    label: 'Edit-Test Loop',
    y: ['changeLocality', 'compileTime'],
    x: ['speed'],
    note: 'Interactive dev loop balancing single-leaf incremental rebuild and cold compile latency against runtime speed.',
  },
  {
    id: 'hot-batch',
    label: 'Hot Batch Loop',
    y: ['speed', 'memory'],
    x: ['size'],
    note: 'Long-running compute workloads where steady-state execution speed and working-set RAM dominate code size.',
  },
  {
    id: 'verified-critical',
    label: 'High Assurance',
    y: ['proofs', 'speed'],
    x: ['assurance'],
    note: 'High-assurance systems combining automated verification reach, native execution speed, and continuous Assurance.',
  },
  {
    id: 'web-tail',
    label: 'Web vs latency',
    y: ['webRps'],
    x: ['webTail'],
    note: 'Peak requests per second and worst response time in the TechEmpower Fortunes test.',
  },
  {
    id: 'proofs-tcb',
    label: 'Proofs vs kernel',
    y: ['proofs'],
    x: ['tcbLoc'],
    note: 'Share of Vericoding tasks proved automatically and lines of code in the trusted kernel.',
  },
]

function normMinLog(v: number | null | undefined, lo: number, hi: number): number | null {
  if (v == null || !Number.isFinite(v) || v <= 0) return null
  const t = (Math.log10(hi) - Math.log10(Math.max(lo, v))) / (Math.log10(hi) - Math.log10(lo))
  return +(Math.max(0, Math.min(1, t)) * 100).toFixed(1)
}

function normMaxLog(v: number | null | undefined, lo: number, hi: number): number | null {
  if (v == null || !Number.isFinite(v) || v <= 0) return null
  const t = (Math.log10(Math.max(lo, v)) - Math.log10(lo)) / (Math.log10(hi) - Math.log10(lo))
  return +(Math.max(0, Math.min(1, t)) * 100).toFixed(1)
}

/// Which speed quality/pick bucket is active for a language under `(strictSafe, warmJit)`.
export function selectSpeedKey(
  l: HvLangRow,
  strictSafe: boolean,
  warmJit = false,
): 'speedWarm' | 'speedSafe' | 'speed' {
  if (warmJit && l.warmSpeed) return 'speedWarm'
  if (strictSafe && l.qualitiesSafe?.speed) return 'speedSafe'
  return 'speed'
}

/// Which memory quality/pick bucket is active for a language under `strictSafe`.
export function selectMemoryKey(l: HvLangRow, strictSafe: boolean): 'memorySafe' | 'memory' {
  return strictSafe && l.qualitiesSafe?.memory ? 'memorySafe' : 'memory'
}

export function readLangMetric(
  l: HvLangRow,
  id: MetricId,
  strictSafe: boolean,
  warmJit = false,
): { raw: number | null; norm: number | null } {
  const q = (qid: keyof HvLangRow['qualities']) => (strictSafe && l.qualitiesSafe?.[qid]) || l.qualities[qid]
  switch (id) {
    case 'speed': {
      const sk = selectSpeedKey(l, strictSafe, warmJit)
      const qs = sk === 'speedWarm' ? l.warmSpeed! : sk === 'speedSafe' ? l.qualitiesSafe!.speed! : l.qualities.speed
      return { raw: qs.rawValue, norm: qs.score }
    }
    case 'memory': {
      const mk = selectMemoryKey(l, strictSafe)
      const qm = mk === 'memorySafe' ? l.qualitiesSafe!.memory! : l.qualities.memory
      return { raw: qm.rawValue, norm: qm.score }
    }
    case 'size': {
      const qc = q('conciseness')
      return { raw: qc.rawValue, norm: qc.score }
    }
    case 'startup': {
      const v = l.d4?.startupMs ?? null
      return { raw: v, norm: normMinLog(v, 0.5, 500) }
    }
    case 'idleRam': {
      const v = l.d4?.minRamMb ?? null
      return { raw: v, norm: normMinLog(v, 0.5, 200) }
    }
    case 'compileTime': {
      const v = l.compileMs ?? l.qualities.compile?.rawValue ?? null
      return { raw: v, norm: normMinLog(v, 10, 30_000) }
    }
    case 'compileRssMb': {
      const v = l.compileRssMb ?? null
      return { raw: v, norm: normMinLog(v, 16, 4_096) }
    }
    case 'insRatio': {
      const v = l.insRatio ?? null
      return { raw: v, norm: normMinLog(v, 0.5, 100) }
    }
    case 'changeLocality': {
      const v = l.d6?.incrLeafMs ?? l.qualities.locality?.rawValue ?? null
      return { raw: v, norm: normMinLog(v, 10, 10_000) }
    }
    case 'webRps': {
      const v = l.d2?.fortuneRps ?? null
      return { raw: v, norm: normMaxLog(v, 4_000, 3_200_000) }
    }
    case 'webTail': {
      const v = l.d2?.fortuneBestTailMs ?? null
      return { raw: v, norm: normMinLog(v, 2, 350) }
    }
    case 'proofs': {
      const pct = l.hasFormalVerifier && l.d5.passPct != null ? l.d5.passPct : null
      return { raw: pct, norm: l.qualities.trust.score }
    }
    case 'tcbLoc': {
      const v = l.hasFormalVerifier ? l.d5.tcbLoc : null
      return { raw: v, norm: normMinLog(v, 200, 5_000_000) }
    }
    case 'assurance':
      return { raw: l.assurance, norm: l.assurance }
  }
}

export function evalAxisSet(
  set: MetricId[],
  l: HvLangRow,
  strictSafe: boolean,
  requireAll = false,
  warmJit = false,
): AxisEval | null {
  if (set.length === 0) return null
  if (set.length === 1) {
    const def = METRIC_DEFS[set[0]!]
    const cell = readLangMetric(l, def.id, strictSafe, warmJit)
    if (cell.raw == null) return null
    return {
      val: cell.raw,
      norm: cell.norm ?? 0,
      text: def.fmt(cell.raw),
      isIndex: false,
      covCount: 1,
      covTotal: 1,
    }
  }
  if (sameMetricSet(set, PERF_Y_SET)) {
    // Co-measured weighted Performance composite (50% speed, 20% RAM, 15% startup, 15% compile/JIT)
    const precomputed = warmJit && l.d1?.bestPerfWarm != null ? l.d1.bestPerfWarm : l.d1?.bestPerf
    if (precomputed != null) {
      return {
        val: precomputed,
        norm: precomputed,
        text: precomputed.toFixed(1),
        isIndex: true,
        covCount: 4,
        covTotal: 4,
      }
    }
    const spd = readLangMetric(l, 'speed', strictSafe, warmJit).norm
    const mem = readLangMetric(l, 'memory', strictSafe, warmJit).norm
    const st = readLangMetric(l, 'startup', strictSafe, warmJit).norm
    const cmp = readLangMetric(l, 'compileTime', strictSafe, warmJit).norm ??
      (l.jitOverheadMs != null ? normMinLog(l.jitOverheadMs, 10, 30_000) : null)
    const parts: [number, number][] = []
    if (spd != null) parts.push([spd, 0.5])
    if (mem != null) parts.push([mem, 0.2])
    if (st != null) parts.push([st, 0.15])
    if (cmp != null) parts.push([cmp, 0.15])
    if (parts.length === 0) return null
    if (requireAll && parts.length < 4) return null
    const wSum = parts.reduce((s, [, w]) => s + w, 0)
    const avg = parts.reduce((s, [v, w]) => s + v * w, 0) / wSum
    return {
      val: +avg.toFixed(1),
      norm: +avg.toFixed(1),
      text: avg.toFixed(1),
      isIndex: true,
      covCount: parts.length,
      covTotal: 4,
    }
  }
  const vals: number[] = []
  for (const id of set) {
    const cell = readLangMetric(l, id, strictSafe, warmJit)
    if (cell.norm != null) vals.push(cell.norm)
  }
  if (vals.length === 0) return null
  if (requireAll && vals.length < set.length) return null
  const avg = vals.reduce((s, x) => s + x, 0) / vals.length
  return {
    val: +avg.toFixed(1),
    norm: +avg.toFixed(1),
    text: avg.toFixed(1),
    isIndex: true,
    covCount: vals.length,
    covTotal: set.length,
  }
}

export function sameMetricSet(a: MetricId[], b: MetricId[]): boolean {
  return a.length === b.length && a.every(v => b.includes(v))
}

export function buildAxisSpec(set: MetricId[], isX: boolean): AxisSpec {
  if (set.length === 1) {
    const d = METRIC_DEFS[set[0]!]
    const betterHigh = !d.lowerBetter
    const dirHint = isX
      ? betterHigh
        ? 'HIGHER RIGHT'
        : 'BETTER LEFT'
      : betterHigh
        ? 'HIGHER UP'
        : 'BETTER UP'
    return {
      title: d.label,
      scale: d.scale,
      min: d.min,
      max: d.max,
      ticks: d.ticks,
      fmtTick: d.fmtTick,
      betterHigh,
      axisLabel: `${d.label.toUpperCase()} (${d.scale === 'log' ? 'LOG · ' : ''}${dirHint}) →`,
      isIndex: false,
    }
  }
  const isPerf = sameMetricSet(set, PERF_Y_SET)
  const isOverall = sameMetricSet(set, OVERALL_Y_SET)
  const shortNames = isPerf
    ? 'Performance'
    : isOverall
      ? 'Overall Capabilities'
      : set.map(id => METRIC_DEFS[id].short).join(' + ')
  return {
    title: isPerf ? 'Performance' : isOverall ? 'Overall Capabilities' : `${shortNames} Index`,
    scale: 'linear',
    min: 0,
    max: 100,
    ticks: [0, 25, 50, 75, 100],
    fmtTick: v => `${v}`,
    betterHigh: true,
    axisLabel: `${shortNames.toUpperCase()} INDEX (0–100 · ${isX ? 'HIGHER RIGHT' : 'HIGHER UP'}) →`,
    isIndex: true,
  }
}

export function mapAxisCoord(
  val: number,
  spec: AxisSpec,
  loPx: number,
  hiPx: number,
  isY: boolean,
  clamp = true,
): number {
  let t: number
  if (spec.scale === 'log') {
    const lo = Math.max(1e-9, spec.min)
    const hi = Math.max(lo * 1.0001, spec.max)
    const v = clamp ? Math.max(lo, Math.min(hi, val)) : Math.max(1e-9, val)
    t = (Math.log10(v) - Math.log10(lo)) / (Math.log10(hi) - Math.log10(lo))
  } else {
    const span = spec.max - spec.min || 1
    const raw = (val - spec.min) / span
    t = clamp ? Math.max(0, Math.min(1, raw)) : raw
  }
  if (isY) {
    return spec.betterHigh ? hiPx - t * (hiPx - loPx) : loPx + t * (hiPx - loPx)
  }
  return loPx + t * (hiPx - loPx)
}

export function niceLinearTicks(min: number, max: number, targetCount = 5): number[] {
  const span = max - min
  if (!Number.isFinite(span) || span <= 0) return [min]
  const rawStep = span / Math.max(2, targetCount)
  const mag = Math.pow(10, Math.floor(Math.log10(rawStep)))
  const norm = rawStep / mag
  const step = (norm <= 1.2 ? 1 : norm <= 2.2 ? 2 : norm <= 3.5 ? 2.5 : norm <= 7 ? 5 : 10) * mag
  const first = Math.ceil(min / step - 1e-9) * step
  const out: number[] = []
  for (let v = first; v <= max + step * 1e-6 && out.length < 16; v += step) {
    const rounded = +v.toFixed(6)
    if (rounded >= min - 1e-9 && rounded <= max + 1e-9) out.push(rounded)
  }
  return out.length > 0 ? out : [+min.toFixed(1), +max.toFixed(1)]
}

export function niceLogTicks(min: number, max: number, targetCount = 6): number[] {
  const lo = Math.max(1e-6, min)
  const hi = Math.max(lo * 1.05, max)
  const span = Math.log10(hi) - Math.log10(lo)
  if (span < 0.35) {
    return niceLinearTicks(lo, hi, Math.min(5, targetCount)).filter(v => v >= lo * 1.001 && v <= hi * 0.999)
  }
  const mults = span < 0.75 ? [1, 1.5, 2, 3, 4, 5, 6, 8] : span < 1.7 ? [1, 2, 3, 5] : [1, 2, 5]
  const e0 = Math.floor(Math.log10(lo))
  const e1 = Math.ceil(Math.log10(hi))
  const out: number[] = []
  for (let e = e0; e <= e1; e++) {
    const base10 = Math.pow(10, e)
    for (const m of mults) {
      const v = +(m * base10).toPrecision(3)
      if (v >= lo * 1.005 && v <= hi * 0.995) out.push(v)
    }
  }
  if (out.length <= targetCount) return out
  const stride = Math.ceil(out.length / targetCount)
  return out.filter((_, i) => i % stride === 0)
}

export function autoFitDomain(
  vals: number[],
  scale: 'log' | 'linear',
  fallbackMin: number,
  fallbackMax: number,
  clampBounds?: [number, number],
  padFrac = 0.11,
): [number, number] {
  const clean = vals.filter(v => Number.isFinite(v) && (scale !== 'log' || v > 0))
  if (clean.length === 0) return [fallbackMin, fallbackMax]
  const dMin = Math.min(...clean)
  const dMax = Math.max(...clean)
  if (scale === 'log') {
    const l0 = Math.log10(dMin)
    const l1 = Math.log10(dMax)
    const span = l1 - l0
    const pad = span < 1e-6 ? 0.18 : Math.max(0.045, span * padFrac)
    let lo = Math.pow(10, l0 - pad)
    let hi = Math.pow(10, l1 + pad)
    if (clampBounds) {
      lo = Math.max(clampBounds[0], lo)
      hi = Math.min(clampBounds[1], hi)
    }
    return [lo, Math.max(lo * 1.1, hi)]
  }
  const span = dMax - dMin
  const pad = span < 1e-6 ? 8 : Math.max(3, span * padFrac)
  let lo = dMin - pad
  let hi = dMax + pad
  const snap = span > 25 ? 5 : span > 8 ? 2 : 1
  lo = Math.floor(lo / snap) * snap
  hi = Math.ceil(hi / snap) * snap
  if (clampBounds) {
    lo = Math.max(clampBounds[0], lo)
    hi = Math.min(clampBounds[1], hi)
  }
  return [lo, Math.max(lo + 1, hi)]
}

export function applyZoomWindow(
  min: number,
  max: number,
  scale: 'log' | 'linear',
  t0: number,
  t1: number,
): [number, number] {
  const a = Math.max(0, Math.min(1, t0))
  const b = Math.max(a + 1e-4, Math.min(1, t1))
  if (scale === 'log') {
    const l0 = Math.log10(Math.max(1e-9, min))
    const l1 = Math.log10(Math.max(1e-9, max))
    return [Math.pow(10, l0 + a * (l1 - l0)), Math.pow(10, l0 + b * (l1 - l0))]
  }
  return [min + a * (max - min), min + b * (max - min)]
}

export type ParetoPairKind = 'suite-ps' | 'suite-pa' | 'clbg-ss' | 'clbg-sm' | 'tfb-web' | 'suite-sc' | null

/// Detects when X and Y match a co-measured multi-point Pareto frontier pair
/// (in either normal or swapped orientation).
export function detectParetoPair(xSet: MetricId[], ySet: MetricId[]): { kind: ParetoPairKind; swapped: boolean } {
  if (xSet.length === 1 && xSet[0] === 'size' && sameMetricSet(ySet, PERF_Y_SET)) {
    return { kind: 'suite-ps', swapped: false }
  }
  if (ySet.length === 1 && ySet[0] === 'size' && sameMetricSet(xSet, PERF_Y_SET)) {
    return { kind: 'suite-ps', swapped: true }
  }
  if (xSet.length === 1 && xSet[0] === 'assurance' && sameMetricSet(ySet, PERF_Y_SET)) {
    return { kind: 'suite-pa', swapped: false }
  }
  if (ySet.length === 1 && ySet[0] === 'assurance' && sameMetricSet(xSet, PERF_Y_SET)) {
    return { kind: 'suite-pa', swapped: true }
  }
  if (xSet.length !== 1 || ySet.length !== 1) return { kind: null, swapped: false }
  const x = xSet[0]!
  const y = ySet[0]!
  if (x === 'size' && y === 'speed') return { kind: 'clbg-ss', swapped: false }
  if (x === 'speed' && y === 'size') return { kind: 'clbg-ss', swapped: true }
  if (x === 'memory' && y === 'speed') return { kind: 'clbg-sm', swapped: false }
  if (x === 'speed' && y === 'memory') return { kind: 'clbg-sm', swapped: true }
  if (x === 'compileTime' && y === 'speed') return { kind: 'suite-sc', swapped: false }
  if (x === 'speed' && y === 'compileTime') return { kind: 'suite-sc', swapped: true }
  if (x === 'webTail' && y === 'webRps') return { kind: 'tfb-web', swapped: false }
  if (x === 'webRps' && y === 'webTail') return { kind: 'tfb-web', swapped: true }
  return { kind: null, swapped: false }
}

export function parseMetricList(raw: string | null, fallback: MetricId[], minLen = 1): MetricId[] {
  if (!raw) return [...fallback]
  const out: MetricId[] = []
  for (const part of raw.split(',')) {
    const rawId = part.trim()
    const id = rawId === 'safety' ? 'assurance' : rawId
    if (VALID_METRIC_SET.has(id) && !out.includes(id as MetricId)) {
      out.push(id as MetricId)
    }
  }
  return out.length >= minLen ? out : [...fallback]
}
