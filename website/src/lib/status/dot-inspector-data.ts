/// Pure data builders for `DotInspectorModal`: turns any clicked 2D scatter dot
/// (aggregate Pareto frontier, single-benchmark variant, or custom-axis language point)
/// into its exact score makeup and clickable source code list.
import {
  METRIC_DEFS,
  PERF_Y_SET,
  buildAxisSpec,
  evalAxisSet,
  readLangMetric,
  sameMetricSet,
  selectMemoryKey,
  selectSpeedKey,
  type MetricId,
  type ParetoPairKind,
} from './axis-composer'
import type {
  AssuranceEvidenceClass,
  BenchmarkTaskMeta,
  BenchmarkVariantRow,
  FrontierDetailsPayload,
  FrontierDotDetail,
  FrontierKey,
  FrontierTaskPick,
  HvLangRow,
  StatusSummaryPayload,
} from './benchmarks'
import type { AxisBreakdown, DotCodeItem, DotInspectorDot, DotInspectorState, ScoreComponent } from './DotInspectorModal.svelte'

const DISP_GITHUB_BLOB = 'https://github.com/libdither/disp/blob/main'

let frontierDetailsPromise: Promise<FrontierDetailsPayload> | null = null

export function resetFrontierDetailsCache(): void {
  frontierDetailsPromise = null
}

/// Lazy-load `frontier-details.json` on demand (0 bytes on initial `/status` load; warmed on
/// chart interaction or post-load idle unless `saveData` is enabled). Evicts failed loads so
/// a subsequent click or Retry recovers cleanly.
export function loadFrontierDetails(
  importer: () => Promise<{ default: unknown }> = () => import('./frontier-details.json'),
): Promise<FrontierDetailsPayload> {
  if (!frontierDetailsPromise) {
    frontierDetailsPromise = importer()
      .then(m => m.default as unknown as FrontierDetailsPayload)
      .catch(err => {
        frontierDetailsPromise = null
        throw err
      })
  }
  return frontierDetailsPromise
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
  return mb < 10 ? `${mb.toFixed(1)} MB` : `${Math.round(mb)} MB`
}

function fmtRps(rps: number): string {
  if (rps >= 1_000_000) return `${(rps / 1_000_000).toFixed(2)}M/s`
  if (rps >= 10_000) return `${Math.round(rps / 1000)}k/s`
  return `${(rps / 1000).toFixed(1)}k/s`
}

function normMinLog01(v: number, lo: number, hi: number): number {
  if (!Number.isFinite(v) || v <= 0) return 0
  const t = (Math.log10(hi) - Math.log10(Math.max(lo, v))) / (Math.log10(hi) - Math.log10(lo))
  return Math.max(0, Math.min(1, t))
}

function normMaxLog01(v: number, lo: number, hi: number): number {
  if (!Number.isFinite(v) || v <= 0) return 0
  const t = (Math.log10(Math.max(lo, v)) - Math.log10(lo)) / (Math.log10(hi) - Math.log10(lo))
  return Math.max(0, Math.min(1, t))
}

function normMinLog100(v: number, lo: number, hi: number): number {
  return +(normMinLog01(v, lo, hi) * 100).toFixed(1)
}

function normMaxLog100(v: number, lo: number, hi: number): number {
  return +(normMaxLog01(v, lo, hi) * 100).toFixed(1)
}

function githubUrlForSource(sourceFile?: string): string | undefined {
  if (!sourceFile) return undefined
  return `${DISP_GITHUB_BLOB}/${sourceFile === 'bench/helloworld.disp' ? 'lib/bench/helloworld.disp' : sourceFile}`
}

function summarizePickEvidence(picks: FrontierTaskPick[]): string | undefined {
  const counts = new Map<AssuranceEvidenceClass, number>()
  for (const p of picks) {
    if (p.assuranceClass) counts.set(p.assuranceClass, (counts.get(p.assuranceClass) ?? 0) + 1)
  }
  if (counts.size === 0) return undefined
  return [...counts.entries()]
    .sort((a, b) => b[1] - a[1] || a[0].localeCompare(b[0]))
    .map(([cls, n]) => `${n} ${cls}`)
    .join(' · ')
}

function taskDisplayName(taskKey: string, benchmarkById: Map<string, BenchmarkTaskMeta>): string {
  return (
    benchmarkById.get(`d1:${taskKey}`)?.name ??
    benchmarkById.get(`d3:${taskKey}`)?.name ??
    benchmarkById.get(`d4:${taskKey}`)?.name ??
    taskKey
  )
}

function formatPickMetrics(p: FrontierTaskPick, includeCompile = false): string {
  const ratio = p.speedRatio < 10 ? p.speedRatio.toFixed(2) : p.speedRatio.toFixed(1)
  const parts = [
    `${ratio}× (${fmtSec(p.elapsedSec)}${p.warmMeasured ? ' warm' : ''})`,
    fmtMb(p.memMb),
    `${p.gzBytes} B`,
  ]
  if (includeCompile && p.compileMs != null) parts.push(`${fmtMs(p.compileMs)} compile`)
  return parts.join(' · ')
}

function picksToCodeItems(
  picks: FrontierTaskPick[],
  benchmarkById: Map<string, BenchmarkTaskMeta>,
  includeCompile = false,
): DotCodeItem[] {
  return picks.map(p => ({
    id: p.task,
    label: taskDisplayName(p.task, benchmarkById),
    sublabel: `${p.backendLabel} · ${p.variant}`,
    metrics: formatPickMetrics(p, includeCompile),
    score: p.perfScore,
    scoreLabel: 'Perf',
    assurance: p.assurance,
    track: p.track,
    sourceFile: p.sourceFile,
    codeUrl: githubUrlForSource(p.sourceFile),
  }))
}

function perfComponentsFromDot(dot: FrontierDotDetail, hasWarmMeasured: boolean): ScoreComponent[] {
  const comps: ScoreComponent[] = []
  const hasSt = dot.startupScore != null
  const wSum = 0.5 + 0.2 + (hasSt ? 0.15 : 0) + 0.15
  if (dot.speedScore != null) {
    const w = 0.5 / wSum
    comps.push({
      label: hasWarmMeasured ? 'Speed (Warm JIT)' : 'Speed',
      weight: w,
      score: dot.speedScore,
      contribution: +(dot.speedScore * w).toFixed(1),
      rawText: dot.speedRatio != null ? `${dot.speedRatio < 10 ? dot.speedRatio.toFixed(2) : dot.speedRatio.toFixed(1)}× vs fastest` : '—',
      color: '#10b981',
    })
  }
  if (dot.ramScore != null) {
    const w = 0.2 / wSum
    comps.push({
      label: 'Working-set RAM',
      weight: w,
      score: dot.ramScore,
      contribution: +(dot.ramScore * w).toFixed(1),
      rawText: dot.memMb != null ? fmtMb(dot.memMb) : '—',
      color: '#3b82f6',
    })
  }
  if (dot.startupScore != null) {
    const w = 0.15 / wSum
    comps.push({
      label: 'Cold Startup',
      weight: w,
      score: dot.startupScore,
      contribution: +(dot.startupScore * w).toFixed(1),
      rawText: dot.startupMs != null ? fmtMs(dot.startupMs) : '—',
      color: '#06b6d4',
    })
  }
  if (dot.compileScore != null) {
    const w = 0.15 / wSum
    comps.push({
      label: 'Compile / JIT',
      weight: w,
      score: dot.compileScore,
      contribution: +(dot.compileScore * w).toFixed(1),
      rawText: dot.compileMs != null ? fmtMs(dot.compileMs) : '—',
      color: '#f59e0b',
    })
  }
  return comps
}

function tradeOffBadge(idx: number, total: number, kind: ParetoPairKind, dot: FrontierDotDetail): string | undefined {
  if (kind === 'suite-sc') {
    const mode = dot.mode === 'dev' ? 'Dev build' : 'Opt build'
    return dot.backendLabel ? `${dot.backendLabel} · ${mode}` : mode
  }
  if (kind === 'tfb-web') return dot.framework
  if (total <= 1) return undefined
  if (kind === 'suite-pa') {
    if (idx === 0) return 'Fastest profile'
    if (idx === total - 1) return 'Highest assurance'
    return `Trade-off ${idx + 1}/${total}`
  }
  if (kind === 'clbg-sm') {
    if (idx === 0) return 'Leanest RAM'
    if (idx === total - 1) return 'Fastest'
    return `Trade-off ${idx + 1}/${total}`
  }
  if (idx === 0) return 'Most compact'
  if (idx === total - 1) return 'Highest perf'
  return `Trade-off ${idx + 1}/${total}`
}

export function resolveFrontierKey(kind: ParetoPairKind, lang: HvLangRow, warmJit: boolean): FrontierKey | null {
  switch (kind) {
    case 'suite-ps':
      return warmJit && lang.d1?.frontierPSWarm?.length ? 'psWarm' : 'ps'
    case 'suite-pa':
      return warmJit && lang.d1?.frontierPAWarm?.length ? 'paWarm' : 'pa'
    case 'clbg-ss':
      return warmJit && lang.d1?.frontierSSWarm?.length ? 'ssWarm' : 'ss'
    case 'clbg-sm':
      return warmJit && lang.d1?.frontierSMWarm?.length ? 'smWarm' : 'sm'
    case 'suite-sc':
      return 'sc'
    case 'tfb-web':
      return 'web'
    default:
      return null
  }
}

/// Build the Dot Inspector state for an aggregate Pareto frontier curve (Perf vs Size, etc.).
export function buildFrontierInspectorState(opts: {
  lang: HvLangRow
  dotIdx: number
  plotTitle: string
  pairKind: Exclude<ParetoPairKind, null>
  swapped: boolean
  warmJit: boolean
  xLabel: string
  yLabel: string
  fmtX: (v: number) => string
  fmtY: (v: number) => string
  rawPts: [number, number][]
  payload: FrontierDetailsPayload | null
  loadError?: string | null
  bounds?: StatusSummaryPayload['bounds']
  benchmarkById: Map<string, BenchmarkTaskMeta>
}): DotInspectorState {
  const { lang, dotIdx, plotTitle, pairKind, swapped, warmJit, xLabel, yLabel, fmtX, fmtY, rawPts, payload, loadError, bounds, benchmarkById } = opts
  const fKey = resolveFrontierKey(pairKind, lang, warmJit)
  const langEntry = payload?.byLang[lang.id]
  const details = fKey && langEntry ? langEntry.frontiers[fKey] : undefined
  const picksPool = langEntry?.picks ?? []

  if (!details) {
    // Loading or recoverable error placeholder with exact plotted coordinates
    const dots: DotInspectorDot[] = rawPts.map(([rx, ry], i) => ({
      dotIdx: i,
      dotTotal: rawPts.length,
      chipLabel: `${fmtX(rx)} · ${fmtY(ry)}`,
      xLabel,
      xText: fmtX(rx),
      yLabel,
      yText: fmtY(ry),
      components: [],
      codeItems: [],
    }))
    return {
      lang,
      plotTitle,
      dots,
      activeDotIdx: Math.max(0, Math.min(dots.length - 1, dotIdx)),
      loading: payload == null && !loadError,
      loadError: loadError ?? null,
    }
  }

  const dots: DotInspectorDot[] = details.map((det, i) => {
    const plotX = swapped ? det.y : det.x
    const plotY = swapped ? det.x : det.y
    const picks: FrontierTaskPick[] = det.pickIdx
      ? det.pickIdx.map(idx => picksPool[idx]).filter((p): p is FrontierTaskPick => p != null)
      : det.tasks ?? []
    const hasWarmMeasured = picks.some(p => p.warmMeasured)

    let components: ScoreComponent[] = []
    let formulaNote: string | undefined
    let totalLabel: string | undefined
    let totalScore: number | null = null
    const secondaryStats: { label: string; value: string }[] = []
    let assuranceBreakdown: DotInspectorDot['assuranceBreakdown']
    let codeItems: DotCodeItem[] = []
    let emptyCodeNote: string | undefined

    if (pairKind === 'suite-ps' || pairKind === 'suite-pa') {
      components = perfComponentsFromDot(det, hasWarmMeasured)
      totalLabel = 'Performance'
      totalScore = det.perf ?? null
      formulaNote =
        'Weighted mean across 10 numeric tasks: 50% speed · 20% RAM · 15% cold startup · 15% compile/JIT overhead.'
      if (det.gzBytes != null) {
        secondaryStats.push({
          label: 'Geomean code size',
          value: `${det.gzBytes.toLocaleString()} B${det.sizeScore != null ? ` (${det.sizeScore.toFixed(1)}/100)` : ''}`,
        })
      }
      if (det.lambda != null) {
        secondaryStats.push({
          label: pairKind === 'suite-pa' ? 'Perf vs Assurance weight' : 'Perf vs Size weight',
          value: `λ = ${det.lambda.toFixed(2)}`,
        })
      }
      if (pairKind === 'suite-pa') {
        assuranceBreakdown = {
          total: det.assurance ?? lang.assurance,
          lo: det.assuranceLo ?? lang.assuranceLo,
          hi: det.assuranceHi ?? lang.assuranceHi,
          cls: lang.assuranceClass,
          langTotal: lang.assurance,
          isDotSpecific: true,
          dotEvidenceSummary: summarizePickEvidence(picks),
          lang: lang.assuranceBreakdown.lang,
          compiler: lang.assuranceBreakdown.compiler,
          verification: lang.assuranceBreakdown.verification,
          aiAudit: lang.assuranceBreakdown.aiAudit,
        }
      }
      codeItems = picksToCodeItems(picks, benchmarkById)
      if (lang.isIdeal) {
        emptyCodeNote = 'Disp (goal) is an unmeasured north-star compiler target — no source code yet.'
      }
    } else if (pairKind === 'clbg-ss' || pairKind === 'clbg-sm') {
      if (det.speedScore != null) {
        components.push({
          label: hasWarmMeasured ? 'Speed (Warm JIT)' : 'Speed',
          score: det.speedScore,
          rawText: det.speedRatio != null ? `${det.speedRatio.toFixed(2)}× vs fastest` : '—',
          color: '#10b981',
        })
      }
      if (pairKind === 'clbg-ss' && det.sizeScore != null) {
        components.push({
          label: 'Code Size',
          score: det.sizeScore,
          rawText: det.gzBytes != null ? `${det.gzBytes.toLocaleString()} B gzipped` : '—',
          color: '#3b82f6',
        })
      }
      if (pairKind === 'clbg-sm' && det.ramScore != null) {
        components.push({
          label: 'Working-set RAM',
          score: det.ramScore,
          rawText: det.memMb != null ? fmtMb(det.memMb) : '—',
          color: '#3b82f6',
        })
      }
      if (det.perf != null) {
        secondaryStats.push({ label: 'Performance index', value: `${det.perf.toFixed(1)} / 100` })
      }
      if (det.compileMs != null) {
        secondaryStats.push({ label: 'Compile / JIT', value: fmtMs(det.compileMs) })
      }
      formulaNote =
        pairKind === 'clbg-ss'
          ? 'Geomean wall-time slowdown and gzipped source size across the 10 chosen numeric task variants.'
          : 'Geomean wall-time slowdown and peak working-set RAM across the 10 chosen numeric task variants.'
      codeItems = picksToCodeItems(picks, benchmarkById)
    } else if (pairKind === 'suite-sc') {
      if (det.speedScore != null) {
        components.push({
          label: 'Runtime Speed',
          score: det.speedScore,
          rawText: det.speedRatio != null ? `${det.speedRatio.toFixed(2)}× vs fastest` : '—',
          color: '#10b981',
        })
      }
      if (det.compileScore != null) {
        components.push({
          label: 'Cold Compile Time',
          score: det.compileScore,
          rawText: det.compileMs != null ? fmtMs(det.compileMs) : '—',
          color: '#f59e0b',
        })
      }
      if (det.backendLabel) secondaryStats.push({ label: 'Compiler profile', value: `${det.backendLabel} (${det.mode ?? 'opt'})` })
      if (det.nTasks != null) secondaryStats.push({ label: 'Tasks measured', value: `${det.nTasks} (${det.verifiedTasks ?? 0} verified)` })
      if (det.memMb != null) secondaryStats.push({ label: 'Median RAM', value: fmtMb(det.memMb) })
      formulaNote = 'Strict-algorithm cells (with verified fallback for opt formal provers) measured across the core local suite tasks.'
      codeItems = picksToCodeItems(picks, benchmarkById, true)
    } else if (pairKind === 'tfb-web') {
      const rBest = bounds?.d2.taskBestRps.fortune ?? 1_000_000
      const rFloorFrac = bounds?.d2.rpsFloorFrac ?? 0.005
      const rpsScore = det.rpsScore ?? (det.rps != null ? normMaxLog100(det.rps, rBest * rFloorFrac, rBest) : null)
      const tailScore = det.latMaxScore ?? (det.latMaxMs != null ? normMinLog100(det.latMaxMs, bounds?.d2.latMaxMs[0] ?? 1.0, bounds?.d2.latMaxMs[1] ?? 500) : null)
      const avgScore = det.latAvgScore ?? (det.latAvgMs != null ? normMinLog100(det.latAvgMs, bounds?.d2.latAvgMs[0] ?? 0.2, bounds?.d2.latAvgMs[1] ?? 100) : null)
      if (rpsScore != null) {
        components.push({ label: 'Throughput', score: rpsScore, rawText: fmtRps(det.rps!), color: '#10b981' })
      }
      if (avgScore != null) {
        components.push({ label: 'Avg Latency', score: avgScore, rawText: `${det.latAvgMs!.toFixed(2)} ms`, color: '#06b6d4' })
      }
      if (tailScore != null) {
        components.push({ label: 'Max Tail Latency', score: tailScore, rawText: `${det.latMaxMs!.toFixed(1)} ms`, color: '#3b82f6' })
      }
      totalLabel = '3D Web HV'
      totalScore = det.hv ?? null
      formulaNote = 'TechEmpower Round 23 Fortunes (realistic approach): 3D geometric mean of throughput, avg latency, and max tail latency.'
      if (det.framework) {
        codeItems = [
          {
            id: det.framework,
            label: det.framework,
            sublabel: 'TechEmpower Round 23 · Fortunes',
            metrics: `${det.rps != null ? fmtRps(det.rps) : '—'} · ${det.latAvgMs != null ? `${det.latAvgMs.toFixed(2)} ms avg` : ''} · ${det.latMaxMs != null ? `${det.latMaxMs.toFixed(1)} ms tail` : ''}`,
            score: det.hv ?? null,
            scoreLabel: 'HV',
            codeUrl: det.codeUrl,
          },
        ]
      }
    }

    const chipLabel =
      pairKind === 'tfb-web' && det.framework
        ? det.framework
        : pairKind === 'suite-sc' && det.mode
          ? `${det.mode} · ${fmtX(plotX)}`
          : `${fmtX(plotX)} · ${fmtY(plotY)}`

    return {
      dotIdx: i,
      dotTotal: details.length,
      chipLabel,
      xLabel,
      xText: fmtX(plotX),
      yLabel,
      yText: fmtY(plotY),
      badge: tradeOffBadge(i, details.length, pairKind, det),
      formulaNote,
      totalLabel,
      totalScore,
      components,
      secondaryStats: secondaryStats.length ? secondaryStats : undefined,
      assuranceBreakdown,
      codeItems,
      emptyCodeNote,
    }
  })

  return {
    lang,
    plotTitle,
    dots,
    activeDotIdx: Math.max(0, Math.min(dots.length - 1, dotIdx)),
    loading: false,
  }
}

/// Build the Dot Inspector state for a single-benchmark scatter dot (exact BenchmarkVariantRow).
export function buildSingleBenchmarkInspectorState(opts: {
  lang: HvLangRow
  bm: BenchmarkTaskMeta
  rows: BenchmarkVariantRow[]
  dotIdx: number
  plotTitle: string
  xLabel: string
  yLabel: string
  fmtX: (v: number) => string
  fmtY: (v: number) => string
  rawPts: [number, number][]
  warmJit: boolean
  bounds: StatusSummaryPayload['bounds']
}): DotInspectorState {
  const { lang, bm, rows, dotIdx, plotTitle, xLabel, yLabel, fmtX, fmtY, rawPts, warmJit, bounds } = opts

  const dots: DotInspectorDot[] = rawPts.map(([rx, ry], i) => {
    const r = rows[i]
    const components: ScoreComponent[] = []
    const secondaryStats: { label: string; value: string }[] = []
    let totalLabel = 'Task HV'
    let totalScore: number | null = r?.hv ?? null

    if (r) {
      if (bm.domain === 'd1') {
        const tBest = bounds.d1.taskBestSec[bm.key] ?? 0.01
        const useWarm = warmJit && (r.warmSpeedRatio != null || r.warmElapsedSec != null)
        const sec = useWarm ? (r.warmElapsedSec ?? r.elapsedSec) : r.elapsedSec
        const ratio = useWarm
          ? (r.warmSpeedRatio ?? (sec != null ? Math.max(1, sec / tBest) : null))
          : (r.speedRatio ?? (sec != null ? Math.max(1, sec / tBest) : null))
        const spd01 = ratio != null ? normMinLog01(ratio, 1, bounds.d1.timeSpanX) : null
        const mem01 = r.memMb != null ? normMinLog01(r.memMb + bounds.d1.memFloorMb, bounds.d1.memFloorMb, bounds.d1.memMaxMb) : null
        const gz01 = r.gzBytes != null ? normMinLog01(r.gzBytes, bounds.d1.gzMinB, bounds.d1.gzMaxB) : null
        if (spd01 != null && ratio != null) {
          components.push({
            label: useWarm ? 'Speed (Warm JIT)' : 'Wall Speed',
            score: +(spd01 * 100).toFixed(1),
            rawText: `${sec != null ? fmtSec(sec) : '—'} (${ratio.toFixed(2)}×)`,
            color: '#10b981',
          })
        }
        if (mem01 != null && r.memMb != null) {
          components.push({
            label: 'Peak Memory',
            score: +(mem01 * 100).toFixed(1),
            rawText: fmtMb(r.memMb),
            color: '#3b82f6',
          })
        }
        if (gz01 != null && r.gzBytes != null) {
          components.push({
            label: 'Gzipped Code Size',
            score: +(gz01 * 100).toFixed(1),
            rawText: `${r.gzBytes.toLocaleString()} B`,
            color: '#06b6d4',
          })
        }
        if (r.compileMs != null) {
          secondaryStats.push({ label: 'Cold Compile', value: fmtMs(r.compileMs) })
        }
        if (useWarm && spd01 != null && mem01 != null && gz01 != null) {
          totalLabel = 'Warm Task HV'
          totalScore = +(Math.cbrt(spd01 * mem01 * gz01) * 100).toFixed(1)
        }
      } else if (bm.domain === 'd2') {
        const rBest = bounds.d2.taskBestRps[bm.key] ?? 1_000_000
        if (r.rps != null) {
          components.push({
            label: 'Throughput',
            score: normMaxLog100(r.rps, rBest * bounds.d2.rpsFloorFrac, rBest),
            rawText: fmtRps(r.rps),
            color: '#10b981',
          })
        }
        if (r.latAvgMs != null) {
          components.push({
            label: 'Avg Latency',
            score: normMinLog100(r.latAvgMs, bounds.d2.latAvgMs[0], bounds.d2.latAvgMs[1]),
            rawText: `${r.latAvgMs.toFixed(2)} ms`,
            color: '#06b6d4',
          })
        }
        if (r.latMaxMs != null) {
          components.push({
            label: 'Max Tail Latency',
            score: normMinLog100(r.latMaxMs, bounds.d2.latMaxMs[0], bounds.d2.latMaxMs[1]),
            rawText: `${r.latMaxMs.toFixed(1)} ms`,
            color: '#3b82f6',
          })
        }
      } else if (bm.domain === 'd3') {
        const bestMs = bounds.d3.taskBestMs[bm.key] ?? 1
        const useWarm = warmJit && (r.warmSpeedRatio != null || r.warmTimeMs != null)
        const ms = useWarm ? (r.warmTimeMs ?? r.timeMs) : r.timeMs
        const ratio = useWarm
          ? (r.warmSpeedRatio ?? (ms != null ? Math.max(1, ms / bestMs) : null))
          : (r.speedRatio ?? (ms != null ? Math.max(1, ms / bestMs) : null))
        const spd01 = ratio != null ? normMinLog01(ratio, 1, bounds.d3.timeSpanX) : null
        const mem01 = r.memMb != null ? normMinLog01(r.memMb + bounds.d3.memFloorMb, bounds.d3.memFloorMb, bounds.d3.memMaxMb) : null
        if (spd01 != null && ratio != null) {
          components.push({
            label: useWarm ? 'Speed (Warm JIT)' : 'Wall Speed',
            score: +(spd01 * 100).toFixed(1),
            rawText: `${ms != null ? fmtMs(ms) : '—'} (${ratio.toFixed(2)}×)`,
            color: '#10b981',
          })
        }
        if (mem01 != null && r.memMb != null) {
          components.push({
            label: 'Peak Memory',
            score: +(mem01 * 100).toFixed(1),
            rawText: fmtMb(r.memMb),
            color: '#3b82f6',
          })
        }
        if (useWarm && spd01 != null && mem01 != null) {
          totalLabel = 'Warm Task HV'
          totalScore = +(Math.sqrt(spd01 * mem01) * 100).toFixed(1)
        }
      } else if (bm.domain === 'd4') {
        if (r.timeMs != null) {
          components.push({
            label: 'Cold Startup',
            score: normMinLog100(r.timeMs, bounds.d4.startupMs[0], bounds.d4.startupMs[1]),
            rawText: fmtMs(r.timeMs),
            color: '#10b981',
          })
        }
        if (r.memMb != null) {
          components.push({
            label: 'Idle RSS',
            score: normMinLog100(r.memMb, bounds.d4.minRamMb[0], bounds.d4.minRamMb[1]),
            rawText: fmtMb(r.memMb),
            color: '#3b82f6',
          })
        }
      } else if (bm.domain === 'd6' && bounds.d6) {
        if (r.incrLeafMs != null) {
          components.push({
            label: 'Leaf Edit CPU',
            score: normMinLog100(r.incrLeafMs, bounds.d6.incrLeafMs[0], bounds.d6.incrLeafMs[1]),
            rawText: fmtMs(r.incrLeafMs),
            color: '#10b981',
          })
        }
        if (r.coldMs != null) {
          components.push({
            label: 'Cold Build CPU',
            score: normMinLog100(r.coldMs, bounds.d6.coldMs[0], bounds.d6.coldMs[1]),
            rawText: fmtMs(r.coldMs),
            color: '#3b82f6',
          })
        }
      }

      if (r.binaryBytes != null) secondaryStats.push({ label: 'Binary size', value: `${(r.binaryBytes / 1024).toFixed(1)} KiB` })
      if (r.insRatio != null) secondaryStats.push({ label: 'Retired instrs', value: `${r.insRatio.toFixed(2)}× vs GCC` })
      if (r.compileRssMb != null) secondaryStats.push({ label: 'Compile RSS', value: fmtMb(r.compileRssMb) })
      if (r.badges?.length) secondaryStats.push({ label: 'Badges', value: r.badges.join(', ') })
    }

    const codeUrl =
      r?.codeUrl ??
      (r?.sourceFile
        ? githubUrlForSource(r.sourceFile)
        : r?.provenance.kind === 'external'
          ? r.provenance.url
          : undefined)

    return {
      dotIdx: i,
      dotTotal: rawPts.length,
      chipLabel: r ? r.variant.split(' · ').slice(-1)[0]! : `${fmtX(rx)} · ${fmtY(ry)}`,
      xLabel,
      xText: fmtX(rx),
      yLabel,
      yText: fmtY(ry),
      badge: r?.track,
      formulaNote: `${bm.name}: ${bm.summary}`,
      totalLabel,
      totalScore,
      components,
      secondaryStats: secondaryStats.length ? secondaryStats : undefined,
      assuranceBreakdown: r
        ? {
            total: r.assurance,
            lo: r.assuranceLo ?? lang.assuranceLo,
            hi: r.assuranceHi ?? lang.assuranceHi,
            cls: lang.assuranceClass,
            langTotal: lang.assurance,
            isDotSpecific: true,
            dotEvidenceSummary: r.assuranceClass ?? lang.assuranceClass,
            lang: lang.assuranceBreakdown.lang,
            compiler: lang.assuranceBreakdown.compiler,
            verification: lang.assuranceBreakdown.verification,
            aiAudit: lang.assuranceBreakdown.aiAudit,
          }
        : undefined,
      codeItems: r
        ? [
            {
              id: r.id,
              label: bm.name,
              sublabel: r.variant,
              metrics: `${fmtY(ry)} · ${fmtX(rx)}`,
              score: totalScore,
              scoreLabel: totalLabel === 'Warm Task HV' ? 'Warm HV' : 'HV',
              assurance: r.assurance,
              track: r.track,
              sourceFile: r.sourceFile,
              codeUrl,
            },
          ]
        : [],
    }
  })

  return {
    lang,
    plotTitle,
    dots,
    activeDotIdx: Math.max(0, Math.min(dots.length - 1, dotIdx)),
    loading: false,
  }
}

const METRICS_USING_FRONTIER_DETAILS = new Set<MetricId>([
  'speed',
  'memory',
  'size',
  'startup',
  'idleRam',
  'compileTime',
  'compileRssMb',
  'insRatio',
  'webRps',
  'webTail',
])

/// Whether a single-point axis pair needs `frontier-details.json` for authoritative provenance/scores.
export function singlePointNeedsFrontierDetails(lang: HvLangRow, chartX: MetricId[], chartY: MetricId[]): boolean {
  if (lang.isIdeal) return false
  for (const m of [...chartY, ...chartX]) {
    if (METRICS_USING_FRONTIER_DETAILS.has(m)) return true
  }
  return false
}

/// Build the Dot Inspector state for any non-frontier single-point 2D scatter plot
/// (Startup vs idle RAM, Overall vs assurance, Proofs vs kernel, or custom user-composed axes).
export function buildSinglePointInspectorState(opts: {
  lang: HvLangRow
  plotTitle: string
  chartX: MetricId[]
  chartY: MetricId[]
  strictSafe: boolean
  warmJit: boolean
  xText: string
  yText: string
  payload?: FrontierDetailsPayload | null
  loadError?: string | null
  benchmarkById: Map<string, BenchmarkTaskMeta>
}): DotInspectorState {
  const { lang, plotTitle, chartX, chartY, strictSafe, warmJit, xText, yText, payload = null, loadError = null, benchmarkById } = opts
  const xSpec = buildAxisSpec(chartX, true)
  const ySpec = buildAxisSpec(chartY, false)
  const isYPerf = sameMetricSet(chartY, PERF_Y_SET)
  const isXPerf = sameMetricSet(chartX, PERF_Y_SET)

  const precomputedPerf = warmJit && lang.d1?.bestPerfWarm != null ? lang.d1.bestPerfWarm : lang.d1?.bestPerf
  const psKey: FrontierKey = warmJit && lang.d1?.frontierPSWarm?.length ? 'psWarm' : 'ps'
  const langEntry = payload?.byLang[lang.id]
  const picksPool = langEntry?.picks ?? []
  const mp = langEntry?.metricPicks
  const wp = langEntry?.webPicks
  const resolveIdx = (indices?: number[]): FrontierTaskPick[] =>
    indices ? indices.map(i => picksPool[i]).filter((p): p is FrontierTaskPick => p != null) : []

  const psDots = langEntry?.frontiers[psKey]
  const bestPerfDot = psDots && psDots.length > 0 ? psDots[psDots.length - 1]! : null
  const bestPerfPicks = bestPerfDot ? (bestPerfDot.pickIdx ? resolveIdx(bestPerfDot.pickIdx) : bestPerfDot.tasks ?? []) : []
  const bestPerfHasWarm = bestPerfPicks.some(p => p.warmMeasured)

  const buildAxisBreakdown = (
    set: MetricId[],
    axisTitle: string,
    axisTag: 'Y' | 'X',
    isPerf: boolean,
  ): AxisBreakdown => {
    const ev = evalAxisSet(set, lang, strictSafe, false, warmJit)
    if (isPerf) {
      if (precomputedPerf != null && bestPerfDot) {
        return {
          title: `${axisTitle} (${axisTag})`,
          totalText: `${precomputedPerf.toFixed(1)}/100`,
          totalScore: bestPerfDot.perf ?? precomputedPerf,
          components: perfComponentsFromDot(bestPerfDot, bestPerfHasWarm),
        }
      }
      if (precomputedPerf != null && !bestPerfDot) {
        return {
          title: `${axisTitle} (${axisTag})`,
          totalText: `${precomputedPerf.toFixed(1)}/100`,
          totalScore: precomputedPerf,
          components: [],
        }
      }
      // Mirror `axis-composer.ts` fallback exactly (including `jitOverheadMs` for compileTime)
      const isWarmSpeed = warmJit && Boolean(lang.warmSpeed)
      const spd = readLangMetric(lang, 'speed', strictSafe, warmJit)
      const mem = readLangMetric(lang, 'memory', strictSafe, warmJit)
      const st = readLangMetric(lang, 'startup', strictSafe, warmJit)
      const cmpBase = readLangMetric(lang, 'compileTime', strictSafe, warmJit)
      const cmpNorm =
        cmpBase.norm ?? (lang.jitOverheadMs != null ? normMinLog100(lang.jitOverheadMs, 10, 30_000) : null)
      const cmpRaw = cmpBase.raw ?? lang.jitOverheadMs ?? null
      const rows: { label: string; w: number; score: number; rawText: string; color: string }[] = []
      if (spd.norm != null) rows.push({ label: isWarmSpeed ? 'Speed (Warm JIT)' : 'Speed', w: 0.5, score: spd.norm, rawText: spd.raw != null ? METRIC_DEFS.speed.fmt(spd.raw) : '—', color: '#10b981' })
      if (mem.norm != null) rows.push({ label: 'Memory', w: 0.2, score: mem.norm, rawText: mem.raw != null ? METRIC_DEFS.memory.fmt(mem.raw) : '—', color: '#3b82f6' })
      if (st.norm != null) rows.push({ label: 'Startup', w: 0.15, score: st.norm, rawText: st.raw != null ? METRIC_DEFS.startup.fmt(st.raw) : '—', color: '#06b6d4' })
      if (cmpNorm != null) rows.push({ label: 'Compile / JIT', w: 0.15, score: cmpNorm, rawText: cmpRaw != null ? METRIC_DEFS.compileTime.fmt(cmpRaw) : '—', color: '#f59e0b' })
      const wSum = rows.reduce((s, r) => s + r.w, 0)
      return {
        title: `${axisTitle} (${axisTag})`,
        totalText: ev ? `${ev.norm.toFixed(1)}/100` : undefined,
        totalScore: ev?.norm ?? null,
        components: rows.map(r => {
          const w = r.w / Math.max(1e-6, wSum)
          return {
            label: r.label,
            weight: w,
            score: r.score,
            contribution: +(r.score * w).toFixed(1),
            rawText: r.rawText,
            color: r.color,
          }
        }),
      }
    }

    const avail = set.filter(id => readLangMetric(lang, id, strictSafe, warmJit).norm != null)
    const components: ScoreComponent[] = []
    for (const id of avail) {
      const def = METRIC_DEFS[id]
      const cell = readLangMetric(lang, id, strictSafe, warmJit)
      if (cell.norm == null) continue
      const w = set.length > 1 ? 1 / Math.max(1, avail.length) : undefined
      components.push({
        label: def.label,
        ...(w != null ? { weight: w, contribution: +(cell.norm * w).toFixed(1) } : {}),
        score: cell.norm,
        rawText: cell.raw != null ? def.fmt(cell.raw) : `${cell.norm.toFixed(1)}/100`,
      })
    }
    return {
      title: `${axisTitle} (${axisTag})`,
      totalText: ev ? (ev.isIndex ? `${ev.norm.toFixed(1)}/100` : ev.text) : undefined,
      totalScore: ev?.isIndex ? ev.norm : null,
      components,
    }
  }

  const yBreakdown = buildAxisBreakdown(chartY, ySpec.title, 'Y', isYPerf)
  const xBreakdown = buildAxisBreakdown(chartX, xSpec.title, 'X', isXPerf)
  const axisBreakdowns = [yBreakdown, xBreakdown].filter(ab => ab.components.length > 0 || ab.totalScore != null)

  // Key every contributing source by (task, variantId) so distinct variants across axes
  // (e.g. fastest vs compact vs leanest vs strict-algo) are never dropped, while identical
  // variants shared across metrics merge their role tags cleanly.
  const entries = new Map<string, { item: DotCodeItem; baseSub: string; roles: string[] }>()
  const upsertEntry = (key: string, item: DotCodeItem, role: string) => {
    const existing = entries.get(key)
    if (existing) {
      if (!existing.roles.includes(role)) existing.roles.push(role)
      return
    }
    entries.set(key, { item: { ...item, id: key }, baseSub: item.sublabel ?? '', roles: [role] })
  }
  const allMetrics = [...chartY, ...chartX]
  const showCompileOnPicks = allMetrics.some(m => m === 'compileTime' || m === 'compileRssMb' || m === 'insRatio')
  const addPicks = (picks: FrontierTaskPick[], role: string) => {
    for (const p of picks) {
      const key = `${p.task}::${p.variantId}${p.warmMeasured ? '::warm' : ''}`
      upsertEntry(
        key,
        {
          id: key,
          label: taskDisplayName(p.task, benchmarkById),
          sublabel: `${p.backendLabel} · ${p.variant}`,
          metrics: formatPickMetrics(p, showCompileOnPicks),
          score: p.perfScore,
          scoreLabel: 'Perf',
          assurance: p.assurance,
          track: p.track,
          sourceFile: p.sourceFile,
          codeUrl: githubUrlForSource(p.sourceFile),
        },
        role,
      )
    }
  }
  const addWebDot = (dot: FrontierDotDetail | undefined, role: string) => {
    if (!dot?.framework) return
    const key = `d2:fortune::${dot.framework}`
    upsertEntry(
      key,
      {
        id: key,
        label: `Fortunes · ${dot.framework}`,
        sublabel: 'TechEmpower Round 23',
        metrics: `${dot.rps != null ? fmtRps(dot.rps) : '—'} · ${dot.latAvgMs != null ? `${dot.latAvgMs.toFixed(2)} ms avg` : ''} · ${dot.latMaxMs != null ? `${dot.latMaxMs.toFixed(1)} ms tail` : ''}`,
        score: dot.hv ?? null,
        scoreLabel: 'HV',
        codeUrl: dot.codeUrl,
      },
      role,
    )
  }
  const addTaskEntry = (bmId: string, role: string) => {
    const te = (strictSafe && lang.tasksSafe?.[bmId]) || lang.tasks[bmId]
    if (!te) return
    const bm = benchmarkById.get(bmId)
    const sf = te.provenance.kind === 'local' ? te.provenance.sourceFile : undefined
    const extUrl = te.provenance.kind === 'external' ? te.provenance.url : undefined
    if (!sf && !extUrl) return
    upsertEntry(
      bmId,
      {
        id: bmId,
        label: bm?.name ?? bmId,
        sublabel: te.variant ?? te.provenance.label,
        metrics: [te.primaryDisplay, te.secondaryDisplay].filter(Boolean).join(' · '),
        score: te.hv,
        scoreLabel: 'HV',
        sourceFile: sf,
        codeUrl: sf ? githubUrlForSource(sf) : extUrl,
      },
      role,
    )
  }

  const addAxisContributors = (set: MetricId[], isPerf: boolean) => {
    if (isPerf && precomputedPerf != null) {
      addPicks(bestPerfPicks, 'Performance')
      if (bestPerfDot?.startupScore != null) {
        addPicks(resolveIdx(mp?.startup), 'Performance')
      }
      return
    }
    for (const m of set) {
      switch (m) {
        case 'speed':
          addPicks(resolveIdx(mp?.[selectSpeedKey(lang, strictSafe, warmJit)]), 'Speed')
          break
        case 'memory':
          addPicks(resolveIdx(mp?.[selectMemoryKey(lang, strictSafe)]), 'Memory')
          break
        case 'size':
          addPicks(resolveIdx(mp?.size), 'Code Size')
          break
        case 'startup':
          addPicks(resolveIdx(mp?.startup), 'Startup')
          break
        case 'idleRam':
          addPicks(resolveIdx(mp?.startup), 'Idle RAM')
          break
        case 'compileTime':
        case 'compileRssMb':
        case 'insRatio':
          addPicks(resolveIdx(mp?.compile), METRIC_DEFS[m].label)
          break
        case 'webRps':
          addWebDot(wp?.rps, 'Web RPS')
          break
        case 'webTail':
          addWebDot(wp?.tail, 'Web Tail')
          break
        case 'changeLocality':
          for (const bmId of Object.keys(lang.tasks).sort()) {
            if (bmId.startsWith('d6:')) addTaskEntry(bmId, 'Locality')
          }
          break
        case 'proofs':
        case 'tcbLoc':
          addTaskEntry('d5:vericoding', METRIC_DEFS[m].label)
          break
        case 'assurance':
          break
      }
    }
  }
  addAxisContributors(chartY, isYPerf)
  addAxisContributors(chartX, isXPerf)

  const showRoleTags = entries.size > 0 && (chartY.length + chartX.length > 1 || isYPerf || isXPerf)
  const codeItems: DotCodeItem[] = [...entries.values()].map(({ item, baseSub, roles }) => ({
    ...item,
    sublabel: showRoleTags ? [baseSub, roles.join(', ')].filter(Boolean).join(' · ') : baseSub,
  }))

  const showAssur = allMetrics.includes('assurance') || allMetrics.includes('proofs')
  const needsPayload = singlePointNeedsFrontierDetails(lang, chartX, chartY)
  const loadingDetails = needsPayload && payload == null && !loadError
  const dot: DotInspectorDot = {
    dotIdx: 0,
    dotTotal: 1,
    chipLabel: `${xText} · ${yText}`,
    xLabel: xSpec.title,
    xText,
    yLabel: ySpec.title,
    yText,
    formulaNote:
      isYPerf || isXPerf
        ? 'Performance plots the language’s best co-measured frontier score (50% speed · 20% RAM · 15% startup · 15% compile/JIT).'
        : chartY.length > 1 || chartX.length > 1
          ? 'Each multi-metric axis averages its own available 0–100 normalized scores independently.'
          : 'Each axis plots the language’s measured value on this dimension.',
    components: [],
    axisBreakdowns,
    assuranceBreakdown: showAssur
      ? {
          total: lang.assurance,
          lo: lang.assuranceLo,
          hi: lang.assuranceHi,
          cls: lang.assuranceClass,
          langTotal: lang.assurance,
          isDotSpecific: false,
          lang: lang.assuranceBreakdown.lang,
          compiler: lang.assuranceBreakdown.compiler,
          verification: lang.assuranceBreakdown.verification,
          aiAudit: lang.assuranceBreakdown.aiAudit,
        }
      : undefined,
    codeItems,
    emptyCodeNote: lang.isIdeal
      ? 'Disp (goal) is an unmeasured compiler target — no source code yet.'
      : 'No implementation source file directly feeds this axis combination.',
  }

  return {
    lang,
    plotTitle,
    dots: [dot],
    activeDotIdx: 0,
    loading: loadingDetails,
    loadError: needsPayload ? loadError : null,
  }
}
