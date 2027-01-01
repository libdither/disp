/// Pure data builders for `DotInspectorModal`: turns any clicked 2D scatter dot
/// (aggregate Pareto frontier, single-benchmark variant, or custom-axis language point)
/// into its exact score makeup and clickable source code list.
import {
  METRIC_DEFS,
  PERF_Y_SET,
  buildAxisSpec,
  readLangMetric,
  sameMetricSet,
  type MetricId,
  type ParetoPairKind,
} from './axis-composer'
import type {
  BenchmarkTaskMeta,
  BenchmarkVariantRow,
  FrontierDetailsPayload,
  FrontierDotDetail,
  FrontierKey,
  FrontierTaskPick,
  HvLangRow,
  StatusSummaryPayload,
} from './benchmarks'
import type { DotCodeItem, DotInspectorDot, DotInspectorState, ScoreComponent } from './DotInspectorModal.svelte'

const DISP_GITHUB_BLOB = 'https://github.com/libdither/disp/blob/main'

let frontierDetailsPromise: Promise<FrontierDetailsPayload> | null = null

/// Lazy-load `frontier-details.json` on first dot click (0 bytes on initial `/status` load).
export function loadFrontierDetails(): Promise<FrontierDetailsPayload> {
  if (!frontierDetailsPromise) {
    frontierDetailsPromise = import('./frontier-details.json').then(m => m.default as unknown as FrontierDetailsPayload)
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

function normMinLog100(v: number, lo: number, hi: number): number {
  if (!Number.isFinite(v) || v <= 0) return 0
  const t = (Math.log10(hi) - Math.log10(Math.max(lo, v))) / (Math.log10(hi) - Math.log10(lo))
  return +(Math.max(0, Math.min(1, t)) * 100).toFixed(1)
}

function normMaxLog100(v: number, lo: number, hi: number): number {
  if (!Number.isFinite(v) || v <= 0) return 0
  const t = (Math.log10(Math.max(lo, v)) - Math.log10(lo)) / (Math.log10(hi) - Math.log10(lo))
  return +(Math.max(0, Math.min(1, t)) * 100).toFixed(1)
}

function githubUrlForSource(sourceFile?: string): string | undefined {
  if (!sourceFile) return undefined
  const mapped = sourceFile === 'bench/helloworld.disp' ? 'lib/bench/helloworld.disp' : sourceFile
  return `${DISP_GITHUB_BLOB}/${mapped}`
}

function taskDisplayName(taskKey: string, benchmarkById: Map<string, BenchmarkTaskMeta>): string {
  return (
    benchmarkById.get(`d1:${taskKey}`)?.name ??
    benchmarkById.get(`d3:${taskKey}`)?.name ??
    benchmarkById.get(`d4:${taskKey}`)?.name ??
    taskKey
  )
}

function picksToCodeItems(
  picks: FrontierTaskPick[],
  benchmarkById: Map<string, BenchmarkTaskMeta>,
  warmJit: boolean,
): DotCodeItem[] {
  return picks.map(p => ({
    id: p.task,
    label: taskDisplayName(p.task, benchmarkById),
    sublabel: `${p.backendLabel} · ${p.variant}`,
    metrics: `${p.speedRatio < 10 ? p.speedRatio.toFixed(2) : p.speedRatio.toFixed(1)}× (${fmtSec(p.elapsedSec)}${warmJit ? ' warm' : ''}) · ${fmtMb(p.memMb)} · ${p.gzBytes} B`,
    score: p.perfScore,
    scoreLabel: 'Perf',
    assurance: p.assurance,
    track: p.track,
    sourceFile: p.sourceFile,
    codeUrl: githubUrlForSource(p.sourceFile),
  }))
}

function perfComponentsFromDot(dot: FrontierDotDetail, warmJit: boolean): ScoreComponent[] {
  const comps: ScoreComponent[] = []
  const hasSt = dot.startupScore != null
  const wSum = 0.5 + 0.2 + (hasSt ? 0.15 : 0) + 0.15
  if (dot.speedScore != null) {
    const w = 0.5 / wSum
    comps.push({
      label: warmJit ? 'Speed (Warm JIT)' : 'Speed',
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
  benchmarkById: Map<string, BenchmarkTaskMeta>
}): DotInspectorState {
  const { lang, dotIdx, plotTitle, pairKind, swapped, warmJit, xLabel, yLabel, fmtX, fmtY, rawPts, payload, benchmarkById } = opts
  const fKey = resolveFrontierKey(pairKind, lang, warmJit)
  const langEntry = payload?.byLang[lang.id]
  const details = fKey && langEntry ? langEntry.frontiers[fKey] : undefined
  const picksPool = langEntry?.picks ?? []

  if (!details) {
    // Loading placeholder with exact plotted coordinates while lazy chunk arrives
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
      loading: payload == null,
    }
  }

  const dots: DotInspectorDot[] = details.map((det, i) => {
    const plotX = swapped ? det.y : det.x
    const plotY = swapped ? det.x : det.y
    const picks: FrontierTaskPick[] = det.pickIdx
      ? det.pickIdx.map(idx => picksPool[idx]).filter((p): p is FrontierTaskPick => p != null)
      : det.tasks ?? []

    let components: ScoreComponent[] = []
    let formulaNote: string | undefined
    let totalLabel: string | undefined
    let totalScore: number | null = null
    const secondaryStats: { label: string; value: string }[] = []
    let assuranceBreakdown: DotInspectorDot['assuranceBreakdown']
    let codeItems: DotCodeItem[] = []
    let emptyCodeNote: string | undefined

    if (pairKind === 'suite-ps' || pairKind === 'suite-pa') {
      components = perfComponentsFromDot(det, warmJit)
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
          lang: lang.assuranceBreakdown.lang,
          compiler: lang.assuranceBreakdown.compiler,
          verification: lang.assuranceBreakdown.verification,
          aiAudit: lang.assuranceBreakdown.aiAudit,
        }
      }
      codeItems = picksToCodeItems(picks, benchmarkById, warmJit)
      if (lang.isIdeal) {
        emptyCodeNote = 'Disp (goal) is an unmeasured north-star compiler target — no source code yet.'
      }
    } else if (pairKind === 'clbg-ss' || pairKind === 'clbg-sm') {
      if (det.speedScore != null) {
        components.push({
          label: warmJit ? 'Speed (Warm JIT)' : 'Speed',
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
      codeItems = picksToCodeItems(picks, benchmarkById, warmJit)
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
      formulaNote = 'Each dot is one compiler backend + optimization mode measured across local suite tasks.'
      codeItems = picksToCodeItems(picks, benchmarkById, warmJit)
    } else if (pairKind === 'tfb-web') {
      const rpsScore = det.rps != null ? normMaxLog100(det.rps, 4_000, 3_200_000) : null
      const tailScore = det.latMaxMs != null ? normMinLog100(det.latMaxMs, 1.0, 500) : null
      const avgScore = det.latAvgMs != null ? normMinLog100(det.latAvgMs, 0.2, 100) : null
      if (rpsScore != null) {
        components.push({ label: 'Throughput', score: rpsScore, rawText: fmtRps(det.rps!), color: '#10b981' })
      }
      if (tailScore != null) {
        components.push({ label: 'Max Tail Latency', score: tailScore, rawText: `${det.latMaxMs!.toFixed(1)} ms`, color: '#3b82f6' })
      }
      if (avgScore != null) {
        components.push({ label: 'Avg Latency', score: avgScore, rawText: `${det.latAvgMs!.toFixed(2)} ms`, color: '#06b6d4' })
      }
      totalLabel = '3D Web HV'
      totalScore = det.hv ?? null
      formulaNote = 'TechEmpower Round 23 Fortunes (realistic approach): throughput, avg latency, and max tail latency.'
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

    if (r) {
      if (bm.domain === 'd1') {
        const tBest = bounds.d1.taskBestSec[bm.key] ?? 0.01
        const sec = warmJit && r.warmElapsedSec != null ? r.warmElapsedSec : r.elapsedSec
        if (sec != null) {
          const ratio = Math.max(1, sec / tBest)
          components.push({
            label: warmJit && r.warmElapsedSec != null ? 'Speed (Warm JIT)' : 'Wall Speed',
            score: normMinLog100(ratio, 1, bounds.d1.timeSpanX),
            rawText: `${fmtSec(sec)} (${ratio.toFixed(2)}×)`,
            color: '#10b981',
          })
        }
        if (r.memMb != null) {
          components.push({
            label: 'Peak Memory',
            score: normMinLog100(r.memMb + bounds.d1.memFloorMb, bounds.d1.memFloorMb, bounds.d1.memMaxMb),
            rawText: fmtMb(r.memMb),
            color: '#3b82f6',
          })
        }
        if (r.gzBytes != null) {
          components.push({
            label: 'Gzipped Code Size',
            score: normMinLog100(r.gzBytes, bounds.d1.gzMinB, bounds.d1.gzMaxB),
            rawText: `${r.gzBytes.toLocaleString()} B`,
            color: '#06b6d4',
          })
        }
        if (r.compileMs != null) {
          components.push({
            label: 'Cold Compile',
            score: normMinLog100(r.compileMs, 10, 30_000),
            rawText: fmtMs(r.compileMs),
            color: '#f59e0b',
          })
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
        const ms = warmJit && r.warmTimeMs != null ? r.warmTimeMs : r.timeMs
        if (ms != null) {
          const ratio = Math.max(1, ms / bestMs)
          components.push({
            label: 'Wall Speed',
            score: normMinLog100(ratio, 1, bounds.d3.timeSpanX),
            rawText: `${fmtMs(ms)} (${ratio.toFixed(2)}×)`,
            color: '#10b981',
          })
        }
        if (r.memMb != null) {
          components.push({
            label: 'Peak Memory',
            score: normMinLog100(r.memMb + bounds.d3.memFloorMb, bounds.d3.memFloorMb, bounds.d3.memMaxMb),
            rawText: fmtMb(r.memMb),
            color: '#3b82f6',
          })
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
      totalLabel: 'Task HV',
      totalScore: r?.hv ?? null,
      components,
      secondaryStats: secondaryStats.length ? secondaryStats : undefined,
      assuranceBreakdown: r
        ? {
            total: r.assurance,
            lo: r.assuranceLo ?? lang.assuranceLo,
            hi: r.assuranceHi ?? lang.assuranceHi,
            cls: r.assuranceClass ?? lang.assuranceClass,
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
              score: r.hv,
              scoreLabel: 'HV',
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
  benchmarkById: Map<string, BenchmarkTaskMeta>
}): DotInspectorState {
  const { lang, plotTitle, chartX, chartY, strictSafe, warmJit, xText, yText, benchmarkById } = opts
  const xSpec = buildAxisSpec(chartX, true)
  const ySpec = buildAxisSpec(chartY, false)
  const isYPerf = sameMetricSet(chartY, PERF_Y_SET)
  const isXPerf = sameMetricSet(chartX, PERF_Y_SET)

  const perfWeights: Record<string, number> = { speed: 0.5, memory: 0.2, startup: 0.15, compileTime: 0.15 }
  const components: ScoreComponent[] = []
  const seen = new Set<MetricId>()
  const addAxisMetrics = (set: MetricId[], axisTag: 'Y' | 'X', weighted: boolean) => {
    const avail = set.filter(id => readLangMetric(lang, id, strictSafe, warmJit).norm != null)
    const wSum = weighted ? avail.reduce((s, id) => s + (perfWeights[id] ?? 0.25), 0) : avail.length
    for (const id of set) {
      if (seen.has(id)) continue
      seen.add(id)
      const def = METRIC_DEFS[id]
      const cell = readLangMetric(lang, id, strictSafe, warmJit)
      if (cell.norm == null) continue
      const w = set.length > 1 ? (weighted ? (perfWeights[id] ?? 0.25) / Math.max(1e-6, wSum) : 1 / Math.max(1, avail.length)) : undefined
      components.push({
        label: `${def.label} (${axisTag})`,
        ...(w != null ? { weight: w, contribution: +(cell.norm * w).toFixed(1) } : {}),
        score: cell.norm,
        rawText: cell.raw != null ? def.fmt(cell.raw) : `${cell.norm.toFixed(1)}/100`,
      })
    }
  }
  addAxisMetrics(chartY, 'Y', isYPerf)
  addAxisMetrics(chartX, 'X', isXPerf)

  // Pick relevant benchmark tasks with source files for the active axes
  const allMetrics = [...chartY, ...chartX]
  const wantsStartup = allMetrics.includes('startup') || allMetrics.includes('idleRam')
  const wantsWeb = allMetrics.includes('webRps') || allMetrics.includes('webTail')
  const wantsProofs = allMetrics.includes('proofs') || allMetrics.includes('tcbLoc')

  const orderedBmIds = Object.keys(lang.tasks).sort((a, b) => {
    const scoreBm = (id: string) => {
      if (wantsStartup && id.startsWith('d4:')) return 0
      if (wantsWeb && id.startsWith('d2:')) return 0
      if (wantsProofs && id.startsWith('d5:')) return 0
      if (id.startsWith('d1:')) return 1
      if (id.startsWith('d3:')) return 2
      if (id.startsWith('d4:')) return 3
      if (id.startsWith('d2:')) return 4
      return 5
    }
    return scoreBm(a) - scoreBm(b) || a.localeCompare(b)
  })

  const codeItems: DotCodeItem[] = []
  for (const bmId of orderedBmIds) {
    const te = (strictSafe && lang.tasksSafe?.[bmId]) || lang.tasks[bmId]
    if (!te) continue
    const bm = benchmarkById.get(bmId)
    const sf = te.provenance.kind === 'local' ? te.provenance.sourceFile : undefined
    const extUrl = te.provenance.kind === 'external' ? te.provenance.url : undefined
    if (!sf && !extUrl) continue
    codeItems.push({
      id: bmId,
      label: bm?.name ?? bmId,
      sublabel: te.variant ?? te.provenance.label,
      metrics: [te.primaryDisplay, te.secondaryDisplay].filter(Boolean).join(' · '),
      score: te.hv,
      scoreLabel: 'HV',
      sourceFile: sf,
      codeUrl: sf ? githubUrlForSource(sf) : extUrl,
    })
  }

  const showAssur = allMetrics.includes('assurance') || allMetrics.includes('proofs')
  const dot: DotInspectorDot = {
    dotIdx: 0,
    dotTotal: 1,
    chipLabel: `${xText} · ${yText}`,
    xLabel: xSpec.title,
    xText,
    yLabel: ySpec.title,
    yText,
    formulaNote:
      chartY.length > 1 || chartX.length > 1
        ? 'Multi-metric axes combine each available 0–100 normalized score.'
        : 'Each axis plots the language’s measured value on this dimension.',
    components,
    assuranceBreakdown: showAssur
      ? {
          total: lang.assurance,
          lo: lang.assuranceLo,
          hi: lang.assuranceHi,
          cls: lang.assuranceClass,
          lang: lang.assuranceBreakdown.lang,
          compiler: lang.assuranceBreakdown.compiler,
          verification: lang.assuranceBreakdown.verification,
          aiAudit: lang.assuranceBreakdown.aiAudit,
        }
      : undefined,
    codeItems,
    emptyCodeNote: lang.isIdeal
      ? 'Disp (goal) is an unmeasured compiler target — no source code yet.'
      : 'No local implementation source file is attached to this axis combination.',
  }

  return {
    lang,
    plotTitle,
    dots: [dot],
    activeDotIdx: 0,
    loading: false,
  }
}
