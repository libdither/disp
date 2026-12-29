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
  | 'changeLocality'
  | 'webRps'
  | 'webTail'
  | 'proofs'
  | 'tcbLoc'
  | 'safety'

export type PlotViewMode = '2d' | 'profile' | '3d'

export interface MetricDef {
  id: MetricId
  label: string
  short: string
  scale: 'log' | 'linear' | 'tier'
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
  scale: 'log' | 'linear' | 'tier'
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
  'changeLocality',
  'webRps',
  'webTail',
  'proofs',
  'tcbLoc',
  'safety',
]

export const VALID_METRIC_SET = new Set<string>(ALL_METRIC_IDS)

export const PERF_Y_SET: MetricId[] = ['startup', 'compileTime', 'speed', 'memory']
export const OVERALL_Y_SET: MetricId[] = ['speed', 'memory', 'size', 'startup', 'webRps']
export const DEFAULT_Y_SET: MetricId[] = PERF_Y_SET
export const DEFAULT_X_SET: MetricId[] = ['size']
export const DEFAULT_PROFILE_ORDER: MetricId[] = ['safety', 'speed', 'memory', 'size', 'startup', 'compileTime', 'changeLocality', 'webRps', 'proofs']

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
    fmtTick: v => `${v}×`,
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
    fmtTick: v => `${v}MB`,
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
    fmtTick: v => `${v}B`,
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
    fmtTick: v => `${v}ms`,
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
    fmtTick: v => `${v}MB`,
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
    fmtTick: v => (v >= 1000 ? `${v / 1000}s` : `${v}ms`),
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
    fmtTick: v => (v >= 1000 ? `${v / 1000}s` : `${v}ms`),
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
    fmtTick: v => (v >= 1_000_000 ? `${(v / 1_000_000).toFixed(1)}M` : `${Math.round(v / 1000)}k`),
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
    fmtTick: v => `${v}ms`,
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
    fmtTick: v => `${v}%`,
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
    fmtTick: v => (v >= 1_000 ? `${Math.round(v / 1000)}k` : `${v}`),
  },
  safety: {
    id: 'safety',
    label: 'Safety Tier',
    short: 'Safety',
    scale: 'tier',
    min: 0,
    max: 4,
    lowerBetter: false,
    ticks: [0, 1, 2, 3, 4],
    unitHint: 'T0 manual → T1 mem-safe → T2 static → T3 zero-GC → T4 verified',
    fmt: v => `T${Math.round(v)}`,
    fmtTick: v => ['T0 Manual', 'T1 Mem-Safe', 'T2 Static', 'T3 Zero-GC', 'T4 Verified'][Math.round(v)] ?? `T${v}`,
  },
}

export const AXIS_PRESETS: AxisPreset[] = [
  {
    id: 'perf-size',
    label: 'Perf vs size',
    y: PERF_Y_SET,
    x: ['size'],
    note: 'Performance averages available scores for startup, compile time, speed, and memory (0–100) against compressed code size.',
  },
  {
    id: 'overall',
    label: 'Overall vs safety',
    y: OVERALL_Y_SET,
    x: ['safety'],
    note: 'Overall averages available scores for speed, memory, code size, startup and web throughput.',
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
    label: 'Verified Critical',
    y: ['proofs', 'speed'],
    x: ['safety'],
    note: 'High-assurance systems combining automated verification reach, native execution speed, and safety tier.',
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

export function readLangMetric(
  l: HvLangRow,
  id: MetricId,
  strictSafe: boolean,
  warmJit = false,
): { raw: number | null; norm: number | null } {
  const q = (qid: keyof HvLangRow['qualities']) => (strictSafe && l.qualitiesSafe?.[qid]) || l.qualities[qid]
  switch (id) {
    case 'speed': {
      const qs = warmJit && l.warmSpeed ? l.warmSpeed : q('speed')
      return { raw: qs.rawValue, norm: qs.score }
    }
    case 'memory': {
      const qm = q('memory')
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
      const pct = l.tier === 4 && l.d5.passPct != null ? l.d5.passPct : null
      return { raw: pct, norm: l.qualities.trust.score }
    }
    case 'tcbLoc': {
      const v = l.tier === 4 ? l.d5.tcbLoc : null
      return { raw: v, norm: normMinLog(v, 200, 5_000_000) }
    }
    case 'safety':
      return { raw: l.tier, norm: +((l.tier / 4) * 100).toFixed(1) }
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
      axisLabel:
        d.scale === 'tier'
          ? 'SAFETY / ASSURANCE TIER (T0 MANUAL → T4 VERIFIED)'
          : `${d.label.toUpperCase()} (${d.scale === 'log' ? 'LOG · ' : ''}${dirHint}) →`,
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

export function mapAxisCoord(val: number, spec: AxisSpec, loPx: number, hiPx: number, isY: boolean): number {
  let t: number
  if (spec.scale === 'log') {
    const clamped = Math.max(spec.min, Math.min(spec.max, val))
    t = (Math.log10(clamped) - Math.log10(spec.min)) / (Math.log10(spec.max) - Math.log10(spec.min))
  } else {
    t = Math.max(0, Math.min(1, (val - spec.min) / (spec.max - spec.min)))
  }
  if (isY) {
    return spec.betterHigh ? hiPx - t * (hiPx - loPx) : loPx + t * (hiPx - loPx)
  }
  return loPx + t * (hiPx - loPx)
}

export type ParetoPairKind = 'clbg-ss' | 'clbg-sm' | 'tfb-web' | 'suite-sc' | null

/// Detects when standalone X and Y match a co-measured multi-point Pareto frontier pair
/// (in either normal or swapped orientation).
export function detectParetoPair(xSet: MetricId[], ySet: MetricId[]): { kind: ParetoPairKind; swapped: boolean } {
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
    const id = part.trim()
    if (VALID_METRIC_SET.has(id) && !out.includes(id as MetricId)) {
      out.push(id as MetricId)
    }
  }
  return out.length >= minLen ? out : [...fallback]
}
