/// Pure use-case amortization & break-even crossover model for `/status`.
///
/// Total time for a developer/runtime scenario (E edits, N runs, W C-equivalent compute seconds/run):
///   TotalTime(E, N, W) = T_cold + E * T_incr + N * (T_startup + W * T_steady)
///
/// All internal quantities are stored in seconds (`coldSec`, `incrSec`, `startupSec`, `workSec`)
/// and dimensionless C-equivalent slowdown (`steadyRatio`, where C = 1.00×).

import type { FamilyId, HvLangRow } from './benchmarks'

export interface AmortizationParams {
  /// Number of incremental edit-rebuild cycles.
  edits: number
  /// Number of fresh process invocations.
  runs: number
  /// C-equivalent steady-state compute work per invocation (seconds).
  workSec: number
}

export type AmortizationPresetId = 'one-off-cli' | 'edit-test' | 'hot-batch' | 'high-assurance'
export type CrossoverSweepAxis = 'workSec' | 'runs'

export interface AmortizationPreset {
  id: AmortizationPresetId
  label: string
  short: string
  description: string
  params: AmortizationParams
  minAssurance: number
  defaultSweep: CrossoverSweepAxis
}

export interface AmortizationProfile {
  id: string
  label: string
  family: FamilyId
  assurance: number
  isDisp: boolean
  isIdeal: boolean
  isCompiled: boolean
  coldSec: number
  incrSec: number
  startupSec: number
  steadyRatio: number
}

export type CostComponent = 'cold' | 'edits' | 'startup' | 'compute'

export interface AmortizationBreakdown {
  totalSec: number
  coldSec: number
  editsSec: number
  startupSec: number
  computeSec: number
  dominant: CostComponent
  shares: Record<CostComponent, number>
}

export interface RankedAmortizedLang {
  profile: AmortizationProfile
  breakdown: AmortizationBreakdown
  ratioToBest: number
}

export interface CrossoverPoint {
  x: number
  y: number
}

export interface CrossoverCurve {
  profile: AmortizationProfile
  points: CrossoverPoint[]
  atCurrent: AmortizationBreakdown
}

export interface CrossoverIntersection {
  sweepAxis: CrossoverSweepAxis
  x: number
  y: number
  langA: string
  langB: string
  labelA: string
  labelB: string
  fasterBefore: string
  fasterAfter: string
}

export interface CrossoverChartData {
  sweepAxis: CrossoverSweepAxis
  minX: number
  maxX: number
  xValues: number[]
  curves: CrossoverCurve[]
  intersections: CrossoverIntersection[]
}

export const AMORTIZATION_PRESETS: AmortizationPreset[] = [
  {
    id: 'one-off-cli',
    label: 'One-off CLI',
    short: 'One-off CLI',
    description: 'Single short invocation (E=0, N=1, W=0.05s) where cold build and process startup dominate.',
    params: { edits: 0, runs: 1, workSec: 0.05 },
    minAssurance: 0,
    defaultSweep: 'workSec',
  },
  {
    id: 'edit-test',
    label: 'Edit–Test Loop',
    short: 'Edit–Test',
    description: 'Interactive inner dev loop (E=50, N=50, W=0.1s) where incremental rebuilds and startup dominate.',
    params: { edits: 50, runs: 50, workSec: 0.1 },
    minAssurance: 0,
    defaultSweep: 'workSec',
  },
  {
    id: 'hot-batch',
    label: 'Hot Batch',
    short: 'Hot Batch',
    description: 'Heavy compute batch (E=5, N=100, W=10s) where steady-state throughput dominates compile cost.',
    params: { edits: 5, runs: 100, workSec: 10 },
    minAssurance: 0,
    defaultSweep: 'workSec',
  },
  {
    id: 'high-assurance',
    label: 'High-Assurance Systems',
    short: 'High Assurance',
    description: 'Production systems with Assurance ≥ 65 (E=30, N=500, W=5s): amortized speed among verified and memory-safe toolchains.',
    params: { edits: 30, runs: 500, workSec: 5 },
    minAssurance: 65,
    defaultSweep: 'workSec',
  },
]

export interface ExtractOptions {
  baselineSpeed?: number
  strictSafe?: boolean
  warmJit?: boolean
}

function readEffectiveSpeedRaw(l: HvLangRow, strictSafe: boolean, warmJit: boolean): number | null {
  if (warmJit && l.warmSpeed?.rawValue != null && Number.isFinite(l.warmSpeed.rawValue) && l.warmSpeed.rawValue > 0) {
    return l.warmSpeed.rawValue
  }
  const q = (strictSafe && l.qualitiesSafe?.speed) || l.qualities.speed
  return q?.rawValue != null && Number.isFinite(q.rawValue) && q.rawValue > 0 ? q.rawValue : null
}

/// Resolves the C baseline slowdown multiplier so `steadyRatio` is normalized to C = 1.00×.
export function resolveBaselineSpeed(
  langs: HvLangRow[],
  opts?: { strictSafe?: boolean; warmJit?: boolean },
): number {
  const strictSafe = Boolean(opts?.strictSafe)
  const warmJit = Boolean(opts?.warmJit)
  const cRow = langs.find(l => l.id === 'c')
  if (!cRow) return 1.0
  const v = readEffectiveSpeedRaw(cRow, strictSafe, warmJit)
  return v != null && v > 0 ? v : 1.0
}

function isProfile(x: HvLangRow | AmortizationProfile): x is AmortizationProfile {
  return 'steadyRatio' in x && 'coldSec' in x && 'startupSec' in x
}

/// Extracts an `AmortizationProfile` from a status summary row, returning `null` if required
/// runtime speed or startup measurements are missing. Interpreted/JIT languages without a build
/// step get exact `coldSec = 0, incrSec = 0`.
export function extractAmortizationProfile(
  l: HvLangRow,
  opts?: ExtractOptions,
): AmortizationProfile | null {
  const strictSafe = Boolean(opts?.strictSafe)
  const warmJit = Boolean(opts?.warmJit)
  const baseline = opts?.baselineSpeed && opts.baselineSpeed > 0 ? opts.baselineSpeed : 1.0

  const speedRaw = readEffectiveSpeedRaw(l, strictSafe, warmJit)
  const startupMs = l.d4?.startupMs
  if (speedRaw == null || startupMs == null || !Number.isFinite(startupMs) || startupMs < 0) {
    return null
  }

  const d6Cold = l.d6?.coldMs != null && Number.isFinite(l.d6.coldMs) && l.d6.coldMs > 0 ? l.d6.coldMs : null
  const d6Incr = l.d6?.incrLeafMs != null && Number.isFinite(l.d6.incrLeafMs) && l.d6.incrLeafMs > 0 ? l.d6.incrLeafMs : null
  const compMs = l.compileMs != null && Number.isFinite(l.compileMs) && l.compileMs > 0 ? l.compileMs : null
  const isCompiled = compMs != null || d6Cold != null || d6Incr != null

  const coldMs = isCompiled ? (d6Cold ?? compMs ?? 0) : 0
  const incrMs = isCompiled ? (d6Incr ?? compMs ?? coldMs) : 0

  return {
    id: l.id,
    label: l.label,
    family: l.family,
    assurance: l.assurance,
    isDisp: l.isDisp,
    isIdeal: l.isIdeal,
    isCompiled,
    coldSec: coldMs / 1000,
    incrSec: incrMs / 1000,
    startupSec: startupMs / 1000,
    steadyRatio: speedRaw / baseline,
  }
}

/// Evaluates `TotalTime(E, N, W) = T_cold + E * T_incr + N * (T_startup + W * T_steady)`.
export function computeAmortizedTime(
  profile: Pick<AmortizationProfile, 'coldSec' | 'incrSec' | 'startupSec' | 'steadyRatio'>,
  params: AmortizationParams,
): AmortizationBreakdown {
  const edits = Math.max(0, Number.isFinite(params.edits) ? params.edits : 0)
  const runs = Math.max(0, Number.isFinite(params.runs) ? params.runs : 0)
  const workSec = Math.max(0, Number.isFinite(params.workSec) ? params.workSec : 0)

  const coldSec = Math.max(0, profile.coldSec)
  const editsSec = edits * Math.max(0, profile.incrSec)
  const startupSec = runs * Math.max(0, profile.startupSec)
  const computeSec = runs * workSec * Math.max(0, profile.steadyRatio)
  const totalSec = coldSec + editsSec + startupSec + computeSec

  const denom = totalSec > 0 ? totalSec : 1
  const shares: Record<CostComponent, number> = {
    cold: coldSec / denom,
    edits: editsSec / denom,
    startup: startupSec / denom,
    compute: computeSec / denom,
  }

  let dominant: CostComponent = 'compute'
  let maxVal = computeSec
  if (startupSec > maxVal) { dominant = 'startup'; maxVal = startupSec }
  if (editsSec > maxVal) { dominant = 'edits'; maxVal = editsSec }
  if (coldSec > maxVal) { dominant = 'cold'; maxVal = coldSec }

  return { totalSec, coldSec, editsSec, startupSec, computeSec, dominant, shares }
}

export interface RankAmortizedOptions extends ExtractOptions {
  minAssurance?: number
  includeIdeal?: boolean
}

/// Ranks eligible languages by lowest amortized total time for `(E, N, W)`.
export function rankLanguagesAmortized(
  items: (HvLangRow | AmortizationProfile)[],
  params: AmortizationParams,
  opts?: RankAmortizedOptions,
): RankedAmortizedLang[] {
  const minAssurance = opts?.minAssurance ?? 0
  const includeIdeal = Boolean(opts?.includeIdeal)

  const rawRows = items.filter((x): x is HvLangRow => !isProfile(x))
  const baselineSpeed =
    opts?.baselineSpeed && opts.baselineSpeed > 0
      ? opts.baselineSpeed
      : rawRows.length > 0
        ? resolveBaselineSpeed(rawRows, opts)
        : 1.0

  const profiles: AmortizationProfile[] = []
  for (const item of items) {
    const prof = isProfile(item) ? item : extractAmortizationProfile(item, { ...opts, baselineSpeed })
    if (!prof) continue
    if (!includeIdeal && prof.isIdeal) continue
    if (prof.assurance < minAssurance) continue
    profiles.push(prof)
  }

  const scored = profiles.map(profile => ({
    profile,
    breakdown: computeAmortizedTime(profile, params),
    ratioToBest: 1,
  }))

  scored.sort((a, b) => {
    if (a.breakdown.totalSec !== b.breakdown.totalSec) return a.breakdown.totalSec - b.breakdown.totalSec
    if (a.profile.assurance !== b.profile.assurance) return b.profile.assurance - a.profile.assurance
    return a.profile.id.localeCompare(b.profile.id)
  })

  const bestTotal = scored.find(s => !s.profile.isIdeal)?.breakdown.totalSec ?? scored[0]?.breakdown.totalSec ?? 0
  for (const row of scored) {
    row.ratioToBest = bestTotal > 0 ? row.breakdown.totalSec / bestTotal : 1
  }
  return scored
}

/// Solves for the exact positive break-even crossover point between two profiles along `sweepAxis`.
/// Returns `null` if their slopes are equal or they never cross at a positive sweep coordinate.
export function findExactCrossover(
  a: AmortizationProfile,
  b: AmortizationProfile,
  params: AmortizationParams,
  sweepAxis: CrossoverSweepAxis = 'workSec',
): CrossoverIntersection | null {
  const edits = Math.max(0, params.edits)
  const runs = Math.max(0, params.runs)
  const workSec = Math.max(0, params.workSec)

  let fA: number
  let sA: number
  let fB: number
  let sB: number

  if (sweepAxis === 'workSec') {
    if (runs <= 0) return null
    fA = a.coldSec + edits * a.incrSec + runs * a.startupSec
    sA = runs * a.steadyRatio
    fB = b.coldSec + edits * b.incrSec + runs * b.startupSec
    sB = runs * b.steadyRatio
  } else {
    fA = a.coldSec + edits * a.incrSec
    sA = a.startupSec + workSec * a.steadyRatio
    fB = b.coldSec + edits * b.incrSec
    sB = b.startupSec + workSec * b.steadyRatio
  }

  const ds = sA - sB
  if (Math.abs(ds) < 1e-12) return null
  const x = (fB - fA) / ds
  if (!Number.isFinite(x) || x <= 0) return null
  const y = fA + sA * x
  if (!Number.isFinite(y) || y <= 0) return null

  const fasterBefore = fA < fB ? a.id : b.id
  const fasterAfter = sA < sB ? a.id : b.id

  return {
    sweepAxis,
    x,
    y,
    langA: a.id,
    langB: b.id,
    labelA: a.label,
    labelB: b.label,
    fasterBefore,
    fasterAfter,
  }
}

export interface CrossoverCurveOptions {
  sweepAxis?: CrossoverSweepAxis
  minX?: number
  maxX?: number
  steps?: number
}

/// Evaluates log-spaced `TotalTime` curves and exact pairwise crossover intersections
/// across `workSec` (W) or `runs` (N) for the supplied language profiles.
export function computeCrossoverCurves(
  profiles: AmortizationProfile[],
  params: AmortizationParams,
  opts?: CrossoverCurveOptions,
): CrossoverChartData {
  const sweepAxis: CrossoverSweepAxis = opts?.sweepAxis ?? 'workSec'
  const defaultMin = sweepAxis === 'workSec' ? 0.001 : 1
  const defaultMax = sweepAxis === 'workSec' ? 100 : 10_000
  const minX = Math.max(1e-6, opts?.minX ?? defaultMin)
  const maxX = Math.max(minX * 10, opts?.maxX ?? defaultMax)
  const steps = Math.max(4, Math.round(opts?.steps ?? 60))

  const logMin = Math.log10(minX)
  const logMax = Math.log10(maxX)
  const xValues: number[] = []
  for (let i = 0; i < steps; i++) {
    const t = i / (steps - 1)
    xValues.push(Math.pow(10, logMin + t * (logMax - logMin)))
  }

  const curves: CrossoverCurve[] = profiles.map(profile => {
    const points: CrossoverPoint[] = xValues.map(x => {
      const p: AmortizationParams =
        sweepAxis === 'workSec' ? { ...params, workSec: x } : { ...params, runs: x }
      const y = computeAmortizedTime(profile, p).totalSec
      return { x, y }
    })
    return {
      profile,
      points,
      atCurrent: computeAmortizedTime(profile, params),
    }
  })

  const intersections: CrossoverIntersection[] = []
  for (let i = 0; i < profiles.length; i++) {
    for (let j = i + 1; j < profiles.length; j++) {
      const hit = findExactCrossover(profiles[i]!, profiles[j]!, params, sweepAxis)
      if (hit && hit.x >= minX && hit.x <= maxX) {
        intersections.push(hit)
      }
    }
  }
  intersections.sort((a, b) => a.x - b.x)

  return { sweepAxis, minX, maxX, xValues, curves, intersections }
}

/// Formats a duration in seconds for compact chart labels and tables.
export function fmtDurationSec(sec: number): string {
  if (!Number.isFinite(sec) || sec < 0) return '—'
  if (sec === 0) return '0 ms'
  if (sec < 0.001) return `${(sec * 1e6).toFixed(0)} µs`
  if (sec < 0.01) return `${(sec * 1000).toFixed(2)} ms`
  if (sec < 0.1) return `${(sec * 1000).toFixed(1)} ms`
  if (sec < 1) return `${Math.round(sec * 1000)} ms`
  if (sec < 10) return `${sec.toFixed(2)} s`
  if (sec < 60) return `${sec.toFixed(1)} s`
  if (sec < 3600) {
    const m = Math.floor(sec / 60)
    const s = Math.round(sec % 60)
    return s > 0 ? `${m}m ${s}s` : `${m}m`
  }
  return `${(sec / 3600).toFixed(2)} h`
}

/// Formats a compact tick label for the crossover sweep axis (`workSec` or `runs`).
export function fmtSweepTick(x: number, sweepAxis: CrossoverSweepAxis): string {
  if (sweepAxis === 'runs') {
    if (x >= 1000) return `${+(x / 1000).toFixed(x < 10_000 && x % 1000 !== 0 ? 1 : 0)}k`
    return `${Math.round(x)}`
  }
  if (x < 1) {
    const ms = x * 1000
    return ms < 10 && !Number.isInteger(ms) ? `${+ms.toFixed(1)}ms` : `${Math.round(ms)}ms`
  }
  return `${x < 10 && !Number.isInteger(x) ? +x.toFixed(1) : Math.round(x)}s`
}
