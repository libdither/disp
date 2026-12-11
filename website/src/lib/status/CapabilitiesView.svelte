<script lang="ts">
  import { base } from '$app/paths'
  import rawSummary from '$lib/status/lang-hypervolume.json'
  import InfoTip from '$lib/status/InfoTip.svelte'
  import {
    TIER_EXPLAINERS,
    numbersCellHref,
    type BenchmarkTaskMeta,
    type DomainId,
    type EvidenceRef,
    type FamilyId,
    type FrontierPlotId,
    type HvLangRow,
    type MeasurementScope,
    type QualityId,
    type QualityScore,
    type StatusSummaryPayload,
    type TaskEntry,
  } from '$lib/status/benchmarks'

  interface Props {
    belowFoldReady?: boolean
  }
  let { belowFoldReady = true }: Props = $props()

  const summary = rawSummary as unknown as StatusSummaryPayload
  const nativeSummary = summary.dispNativeSummary ?? null
  const allLangs = summary.languages
  const qualities = summary.qualities
  const domains = summary.domains
  const benchmarks = summary.benchmarks
  const domainById = new Map(domains.map(d => [d.id, d]))
  const benchmarkById = new Map(benchmarks.map(b => [b.id, b]))
  const qualityById = new Map(qualities.map(q => [q.id, q]))
  const d3BenchmarkIds = benchmarks.filter(b => b.domain === 'd3').map(b => b.id)

  const FAMILIES: { id: FamilyId; label: string; color: string }[] = [
    { id: 'disp', label: 'Disp', color: '#10b981' },
    { id: 'verified', label: 'Tier-4 Provers', color: '#14b8a6' },
    { id: 'systems', label: 'Systems', color: '#3b82f6' },
    { id: 'functional', label: 'Functional', color: '#8b5cf6' },
    { id: 'compiled-gc', label: 'Compiled GC', color: '#06b6d4' },
    { id: 'jit', label: 'JIT / VM', color: '#f59e0b' },
    { id: 'scripting', label: 'Scripting', color: '#ec4899' },
  ]
  const familyColor = (fam: string) => FAMILIES.find(f => f.id === fam)?.color ?? '#64748b'

  const TIER_LEVELS: (0 | 1 | 2 | 3 | 4)[] = [0, 1, 2, 3, 4]

  // ── Primary Lens State: Measurement (+ optional workload scope) OR Single Benchmark ──
  let activeQuality = $state<QualityId>('balance')
  let activeScopeId = $state<string>('all')
  let activeBenchmarkId = $state<string>('') // empty = Measurement mode; e.g. "d1:mandelbrot" = Single-Benchmark mode
  let showGuide = $state(false)
  let showFilters = $state(false)
  let showNativeTable = $state(false)

  // ── Filter & View State ────────────────────────────────────────────────────
  let minTier = $state<0 | 1 | 2 | 3 | 4>(0)
  let strictSafe = $state(false)
  let showIdeal = $state(false)
  let covMin3 = $state(false)
  let showTopOnly = $state(false)
  let chartDim = $state<'2d' | '3d'>('2d')
  let frontier2d = $state<FrontierPlotId>('d1-ss')

  let enabledFams = $state<Record<FamilyId, boolean>>({
    disp: true,
    verified: true,
    systems: true,
    functional: true,
    'compiled-gc': true,
    jit: true,
    scripting: true,
  })
  function toggleFamily(id: FamilyId) {
    enabledFams[id] = !enabledFams[id]
  }

  // Measurement-first scorecard sort & display mode
  type ScorecardSortCol = 'balance' | 'speed' | 'memory' | 'conciseness' | 'startup' | 'web' | 'trust' | 'label'
  let scorecardSortCol = $state<ScorecardSortCol>('balance')
  let scorecardSortDir = $state<1 | -1>(-1)
  let scorecardMode = $state<'units' | 'scores'>('units')
  function setScorecardSort(col: ScorecardSortCol) {
    if (scorecardSortCol === col) scorecardSortDir = scorecardSortDir === 1 ? -1 : 1
    else {
      scorecardSortCol = col
      scorecardSortDir = col === 'label' ? 1 : -1
    }
  }

  let pinnedLangId = $state<string>('rust')
  let hoveredLangId = $state<string | null>('c')
  let breakdownDomain = $state<'all' | DomainId>('all')

  const activeQualityDef = $derived(qualityById.get(activeQuality) ?? qualities[0]!)
  const activeScopes = $derived<MeasurementScope[]>(activeQualityDef.scopes ?? [])
  const activeScope = $derived<MeasurementScope | null>(
    activeScopes.find(s => s.id === activeScopeId) ?? activeScopes[0] ?? null,
  )
  const activeBenchmark = $derived<BenchmarkTaskMeta | null>(
    activeBenchmarkId ? benchmarkById.get(activeBenchmarkId) ?? null : null,
  )

  function pickQuality(q: QualityId) {
    activeQuality = q
    activeScopeId = 'all'
    activeBenchmarkId = ''
    chartDim = '2d'
    const def = qualityById.get(q)
    if (def) frontier2d = def.defaultPlot
  }

  function pickScope(scopeId: string) {
    activeScopeId = scopeId
    activeBenchmarkId = ''
  }

  function pickBenchmark(id: string) {
    activeBenchmarkId = id
    chartDim = '2d'
    const bm = benchmarkById.get(id)
    if (!bm) return
    if (bm.domain === 'd1') frontier2d = 'd1-ss'
    else if (bm.domain === 'd2') frontier2d = 'd2-web'
    else if (bm.domain === 'd5') frontier2d = 'd5-ver'
    else frontier2d = 'd1-sm'
  }

  const activeFiltersCount = $derived.by(() => {
    let n = 0
    if (showIdeal) n++
    if (strictSafe) n++
    if (covMin3) n++
    if (showTopOnly) n++
    if (Object.values(enabledFams).some(v => !v)) n++
    return n
  })

  // ── Numeric Normalization & Formatting Helpers ─────────────────────────────
  function normMinLog(v: number, lo: number, hi: number): number {
    if (!Number.isFinite(v) || v <= 0) return 0
    const l = Math.log10(lo)
    const h = Math.log10(hi)
    const x = Math.log10(Math.max(lo, v))
    return Math.max(0, Math.min(1, (h - x) / (h - l)))
  }

  function geoMean(xs: number[]): number {
    return Math.exp(xs.reduce((s, x) => s + Math.log(Math.max(1e-9, x)), 0) / xs.length)
  }

  function fmtSlowdown(x: number): string {
    return `${x < 10 ? x.toFixed(2) : x.toFixed(1)}×`
  }

  function fmtMb(mb: number): string {
    return mb < 10 ? `${mb.toFixed(1)} MB` : `${Math.round(mb)} MB`
  }

  function fmtMs(ms: number): string {
    if (ms < 10) return `${ms.toFixed(1)} ms`
    if (ms < 1000) return `${Math.round(ms)} ms`
    return `${(ms / 1000).toFixed(2)} s`
  }

  function fmtLoc(loc: number): string {
    if (loc >= 1_000_000) return `${(loc / 1_000_000).toFixed(1)}M LOC`
    if (loc >= 1_000) return `${Math.round(loc / 1000)}k LOC`
    return `${loc} LOC`
  }

  // ── Effective Metrics (respecting strictSafe & workload scope) ─────────────
  const effD3 = (l: HvLangRow) => (strictSafe ? l.d3Safe : l.d3)
  const effExec = (l: HvLangRow) => (strictSafe ? l.execSafeHv : l.execHv)
  const effQuality = (l: HvLangRow, q: QualityId): QualityScore =>
    (strictSafe && l.qualitiesSafe?.[q]) || l.qualities[q]
  const effTask = (l: HvLangRow, bmId: string): TaskEntry | null =>
    (strictSafe && l.tasksSafe?.[bmId]) || l.tasks[bmId] || null

  function scopedQuality(l: HvLangRow, q: QualityId, scopeId: string): QualityScore {
    if (scopeId === 'all') return effQuality(l, q)
    if (q === 'speed') {
      if (scopeId === 'd1') {
        if (!l.d1) return { score: null, rawValue: null, headline: '—', tasksCount: 0, lowerBetter: true }
        const gm = l.d1.fastestSpeed
        return {
          score: +(normMinLog(gm, 1, 100) * 100).toFixed(1),
          rawValue: gm,
          headline: fmtSlowdown(gm),
          subline: '10/10 Numeric loops',
          tasksCount: 10,
          lowerBetter: true,
        }
      }
      if (scopeId === 'd3') {
        const ratios: number[] = []
        for (const id of d3BenchmarkIds) {
          const t = effTask(l, id)
          if (t?.speedRatio != null) ratios.push(t.speedRatio)
        }
        if (ratios.length === 0) return { score: null, rawValue: null, headline: '—', tasksCount: 0, lowerBetter: true }
        const gm = geoMean(ratios)
        return {
          score: +(normMinLog(gm, 1, 100) * 100).toFixed(1),
          rawValue: +gm.toFixed(2),
          headline: fmtSlowdown(gm),
          subline: `${ratios.length}/4 Dynamic tasks`,
          tasksCount: ratios.length,
          lowerBetter: true,
        }
      }
    }
    if (q === 'memory') {
      if (scopeId === 'd1') {
        if (!l.d1) return { score: null, rawValue: null, headline: '—', tasksCount: 0, lowerBetter: true }
        const mb = l.d1.leanestMemMb
        return {
          score: +(normMinLog(mb, 16, 1600) * 100).toFixed(1),
          rawValue: mb,
          headline: fmtMb(mb),
          subline: '10/10 Numeric (+16 MB floor)',
          tasksCount: 10,
          lowerBetter: true,
        }
      }
      if (scopeId === 'd3') {
        const d3 = effD3(l)
        if (!d3 || d3.geoMemMb == null) return { score: null, rawValue: null, headline: '—', tasksCount: 0, lowerBetter: true }
        const mb = d3.geoMemMb
        return {
          score: +(normMinLog(mb, 8, 800) * 100).toFixed(1),
          rawValue: mb,
          headline: fmtMb(mb),
          subline: `${d3.tasksCovered}/4 Dynamic (+8 MB floor)`,
          tasksCount: d3.tasksCovered,
          lowerBetter: true,
        }
      }
      if (scopeId === 'd4') {
        if (!l.d4) return { score: null, rawValue: null, headline: '—', tasksCount: 0, lowerBetter: true }
        const mb = l.d4.minRamMb
        return {
          score: +(normMinLog(mb, 0.5, 200) * 100).toFixed(1),
          rawValue: mb,
          headline: fmtMb(mb),
          subline: `${fmtMs(l.d4.startupMs)} cold start`,
          tasksCount: 1,
          lowerBetter: true,
        }
      }
    }
    return effQuality(l, q)
  }

  const visibleLangs = $derived.by(() =>
    allLangs.filter(l => {
      if (!showIdeal && l.isIdeal) return false
      if (l.tier < minTier) return false
      if (!enabledFams[l.family]) return false
      if (covMin3 && l.execDomsCount < 3) return false
      return true
    }),
  )

  // Ranking order for sidebar & headline leader (driven by active Measurement + Scope OR Single Benchmark)
  const lensRankedLangs = $derived.by(() => {
    const bm = activeBenchmark
    if (bm) {
      return [...visibleLangs].sort((a, b) => {
        const ta = effTask(a, bm.id)
        const tb = effTask(b, bm.id)
        const va = ta?.primaryVal ?? null
        const vb = tb?.primaryVal ?? null
        if (va == null && vb == null) return (ta?.hv ?? -1) > (tb?.hv ?? -1) ? -1 : a.label.localeCompare(b.label)
        if (va == null) return 1
        if (vb == null) return -1
        return bm.primaryMetric.lowerBetter ? va - vb : vb - va
      })
    }
    const scope = activeScope?.id ?? 'all'
    return [...visibleLangs].sort((a, b) => {
      const qa = scopedQuality(a, activeQuality, scope)
      const qb = scopedQuality(b, activeQuality, scope)
      const sa = qa.score
      const sb = qb.score
      if (sa == null && sb == null) return (effExec(b) ?? -1) - (effExec(a) ?? -1) || a.label.localeCompare(b.label)
      if (sa == null) return 1
      if (sb == null) return -1
      if (sb !== sa) return sb - sa
      if (qa.rawValue != null && qb.rawValue != null && qa.rawValue !== qb.rawValue) {
        return qa.lowerBetter ? qa.rawValue - qb.rawValue : qb.rawValue - qa.rawValue
      }
      return (effExec(b) ?? -1) - (effExec(a) ?? -1)
    })
  })

  const scorecardLangs = $derived.by(() =>
    [...visibleLangs].sort((a, b) => {
      if (scorecardSortCol === 'label') return a.label.localeCompare(b.label) * scorecardSortDir
      const qa = effQuality(a, scorecardSortCol)
      const qb = effQuality(b, scorecardSortCol)
      const av = qa.score
      const bv = qb.score
      if (av == null && bv == null) return (effExec(b) ?? -1) - (effExec(a) ?? -1) || a.label.localeCompare(b.label)
      if (av == null) return 1
      if (bv == null) return -1
      if (av !== bv) return (av - bv) * scorecardSortDir
      if (qa.rawValue != null && qb.rawValue != null && qa.rawValue !== qb.rawValue) {
        const cmp = qa.lowerBetter ? qb.rawValue - qa.rawValue : qa.rawValue - qb.rawValue
        return cmp * scorecardSortDir
      }
      return (effExec(b) ?? -1) - (effExec(a) ?? -1)
    }),
  )

  const lensLeader = $derived.by(() => {
    const pool = lensRankedLangs.filter(l => !l.isIdeal)
    if (activeBenchmark) {
      return pool.find(l => effTask(l, activeBenchmark.id)?.primaryVal != null) ?? null
    }
    const scope = activeScope?.id ?? 'all'
    return (
      pool.find(l => {
        const q = scopedQuality(l, activeQuality, scope)
        return q.score != null && (activeQuality !== 'trust' || q.score > 0)
      }) ?? null
    )
  })

  const dispTodayRow = $derived(allLangs.find(l => l.id === 'disp-today') ?? null)
  const dispIdealRow = $derived(allLangs.find(l => l.id === 'disp-ideal') ?? null)

  const pinnedLang = $derived(visibleLangs.find(l => l.id === pinnedLangId) ?? lensRankedLangs[0] ?? null)
  const hoveredLang = $derived(
    (hoveredLangId ? visibleLangs.find(l => l.id === hoveredLangId) : null) ??
      visibleLangs.find(l => l.id !== pinnedLang?.id) ??
      pinnedLang,
  )

  // Benchmarks grouped by suite for `<optgroup>` dropdown
  const BENCHMARKS_BY_DOMAIN = $derived.by(() => {
    const order: DomainId[] = ['d1', 'd2', 'd3', 'd4', 'd5']
    return order.map(did => ({
      domain: domainById.get(did)!,
      tasks: benchmarks.filter(b => b.domain === did),
    }))
  })

  // Breakdown rows for the currently pinned language
  const pinnedBreakdownRows = $derived.by(() => {
    if (!pinnedLang) return []
    const out: { meta: BenchmarkTaskMeta; entry: TaskEntry; dispEntry: TaskEntry | null }[] = []
    for (const bm of benchmarks) {
      if (breakdownDomain !== 'all' && bm.domain !== breakdownDomain) continue
      const entry = effTask(pinnedLang, bm.id)
      if (!entry) continue
      const dispEntry = dispTodayRow && pinnedLang.id !== 'disp-today' ? effTask(dispTodayRow, bm.id) : null
      out.push({ meta: bm, entry, dispEntry })
    }
    return out
  })

  // Direct jump anchor on `/status/numbers` for Disp (today) in the active measurement
  const dispNumbersJump = $derived.by(() => {
    if (activeBenchmark) {
      const dt = dispTodayRow ? effTask(dispTodayRow, activeBenchmark.id) : null
      if (dt) return { href: evidenceHref(dt.provenance), label: 'Inspect cell ⊞' }
      return { href: `${base}/status/numbers/#disp-native-elf`, label: '12 ELF64 runs ⊞' }
    }
    if (activeQuality === 'startup') {
      return { href: numbersCellHref(base, 'disp-d4:helloworld:startupMs'), label: 'ELF64 run ⊞' }
    }
    if (activeQuality === 'trust') return { href: `${base}/status/numbers/#disp-d5`, label: '471 LOC & 12 proofs ⊞' }
    return { href: `${base}/status/numbers/#disp-native-elf`, label: `${nativeSummary?.totalCount ?? 12} ELF64 runs ⊞` }
  })

  const dispRibbonMetric = $derived.by(() => {
    if (!dispTodayRow) return null
    const dh = formatLensHeadline(dispTodayRow)
    if (dh.primary !== '—') return { primary: dh.primary, isOk: true, note: '' }
    if (nativeSummary && !activeBenchmark) {
      if (activeQuality === 'conciseness' && nativeSummary.clbgGeoGzBytes > 0) {
        return { primary: `${nativeSummary.clbgGeoGzBytes.toLocaleString()} B gz`, isOk: true, note: '10/10 CLBG' }
      }
      if (
        (activeQuality === 'balance' || activeQuality === 'speed' || activeQuality === 'memory') &&
        nativeSummary.clbgGeoRatioVsC != null
      ) {
        return { primary: `${nativeSummary.clbgGeoRatioVsC.toFixed(2)}× vs C`, isOk: true, note: '10/10 CLBG' }
      }
    }
    return { primary: 'unmeasured', isOk: false, note: '' }
  })

  // ── 2D Multi-Curve Frontier Geometry (SVG 660 × 340) ──────────────────────
  const W2 = 660
  const H2 = 340
  const PAD2 = { l: 58, r: 24, t: 22, b: 40 }

  const f2Meta = $derived.by(() => {
    if (frontier2d === 'd1-ss') {
      return {
        title: 'Speed vs. Code Size · 10 Numeric benchmarks',
        why: 'Disp’s bet: short, readable specs without sacrificing native speed (10 benchmarks that measure both).',
        xLabel: 'GZIPPED CODE SIZE (B, LOG · SHORTER LEFT) →',
        yLabel: 'SLOWDOWN VS FASTEST (×, LOG · FASTER UP) →',
        idealText: '↖ GOAL: SHORT SPECS + NATIVE SPEED',
        trNote: 'FAST, VERBOSE (C / RUST) ↗',
        blNote: '↙ SHORT, SLOW (SCRIPTING)',
        brNote: 'each line: shortest → fastest program',
        xMin: 220,
        xMax: 2800,
        yMin: 0.9,
        yMax: 160,
        xTicks: [300, 500, 800, 1200, 2000],
        yTicks: [1, 2, 5, 10, 30, 100],
        invertY: false,
        fmtX: (v: number) => `${v}B`,
        fmtY: (v: number) => `${v}×`,
      }
    }
    if (frontier2d === 'd1-sm') {
      return {
        title: 'Speed vs. Memory · 10 Numeric benchmarks',
        why: 'Zero-GC layouts should stay fast without 3–10× memory bloat (+16 MB floor).',
        xLabel: 'WORKING-SET RAM (MB, LOG · LEANER LEFT) →',
        yLabel: 'SLOWDOWN VS FASTEST (×, LOG · FASTER UP) →',
        idealText: '↖ GOAL: FAST + LEAN MEMORY',
        trNote: 'FAST, RAM-HEAVY (GC / JIT) ↗',
        blNote: '↙ LEAN RAM, SLOW',
        brNote: '10 benchmarks measuring Speed + RAM',
        xMin: 16,
        xMax: 650,
        yMin: 0.9,
        yMax: 160,
        xTicks: [20, 40, 80, 160, 320, 600],
        yTicks: [1, 2, 5, 10, 30, 100],
        invertY: false,
        fmtX: (v: number) => `${v}MB`,
        fmtY: (v: number) => `${v}×`,
      }
    }
    if (frontier2d === 'd2-web') {
      return {
        title: 'Web Throughput vs. Max Tail Latency · TechEmpower Fortune',
        why: 'Services care as much about worst-case latency spikes as peak req/s (realistic frameworks only).',
        xLabel: 'MAX TAIL LATENCY (MS, LOG · TIGHTER LEFT) →',
        yLabel: 'THROUGHPUT (REQ/S, LOG · HIGHER UP) →',
        idealText: '↖ GOAL: HIGH RPS + NO TAIL SPIKES',
        trNote: 'HIGH RPS, LATENCY SPIKES ↗',
        blNote: '',
        brNote: 'LOW RPS + TAIL SPIKES ↘',
        xMin: 2,
        xMax: 350,
        yMin: 4_000,
        yMax: 1_800_000,
        xTicks: [3, 6, 15, 40, 100, 250],
        yTicks: [10_000, 50_000, 200_000, 600_000, 1_500_000],
        invertY: true,
        fmtX: (v: number) => `${v}ms`,
        fmtY: (v: number) => (v >= 1_000_000 ? `${(v / 1_000_000).toFixed(1)}M` : `${Math.round(v / 1000)}k`),
      }
    }
    return {
      title: 'Trusted Kernel Size vs. Automated Proof Reach · Tier 4',
      why: 'Machine-checked proofs should be broad without trusting a 500k-LOC solver stack.',
      xLabel: 'TRUSTED KERNEL SIZE (LOC, LOG · SMALLER LEFT) →',
      yLabel: 'VERICODING PASS RATE (%, HIGHER UP) →',
      idealText: '↖ GOAL: TINY KERNEL + HIGH REACH',
      trNote: 'LARGE SMT TCB (Z3) ↗',
      blNote: '',
      brNote: '12,504 automated Vericoding specs',
      xMin: 250,
      xMax: 1_200_000,
      yMin: 0,
      yMax: 100,
      xTicks: [471, 6000, 50000, 500000],
      yTicks: [0, 25, 50, 75, 100],
      invertY: true,
      fmtX: (v: number) => (v >= 1000 ? `${Math.round(v / 1000)}k` : `${v}`),
      fmtY: (v: number) => `${v}%`,
    }
  })

  function sx2(v: number) {
    const m = f2Meta
    const lo = Math.log10(m.xMin)
    const hi = Math.log10(m.xMax)
    const t = (Math.log10(Math.max(m.xMin, Math.min(m.xMax, v))) - lo) / (hi - lo)
    return PAD2.l + t * (W2 - PAD2.l - PAD2.r)
  }

  function sy2(v: number) {
    const m = f2Meta
    if (frontier2d === 'd5-ver') {
      const t = Math.max(0, Math.min(1, (v - m.yMin) / (m.yMax - m.yMin)))
      return H2 - PAD2.b - t * (H2 - PAD2.t - PAD2.b)
    }
    const lo = Math.log10(m.yMin)
    const hi = Math.log10(m.yMax)
    const t = (Math.log10(Math.max(m.yMin, Math.min(m.yMax, v))) - lo) / (hi - lo)
    return m.invertY ? H2 - PAD2.b - t * (H2 - PAD2.t - PAD2.b) : PAD2.t + t * (H2 - PAD2.t - PAD2.b)
  }

  interface Curve2D {
    lang: HvLangRow
    pts: { x: number; y: number; rawX: number; rawY: number }[]
    isKey: boolean
    score: number | null
  }

  const KEY_CURVES = new Set(['disp-today', 'disp-ideal', 'c', 'rust', 'go', 'csharp', 'java', 'ocaml', 'haskell', 'julia', 'python', 'ruby', 'javascript'])

  const curves2d = $derived.by<Curve2D[]>(() => {
    if (frontier2d === 'd5-ver') {
      return visibleLangs
        .filter(l => l.tier === 4 && l.d5.tcbLoc != null && l.d5.passPct != null)
        .map(l => ({
          lang: l,
          pts: [{ x: sx2(l.d5.tcbLoc!), y: sy2(l.d5.passPct!), rawX: l.d5.tcbLoc!, rawY: l.d5.passPct! }],
          isKey: true,
          score: l.d5.hv,
        }))
    }
    const out: Curve2D[] = []
    for (const l of visibleLangs) {
      let rawPts: [number, number][] = []
      let score: number | null = null
      if (frontier2d === 'd1-ss' && l.d1) {
        rawPts = l.d1.frontierSS
        score = l.d1.hv
      } else if (frontier2d === 'd1-sm' && l.d1) {
        rawPts = l.d1.frontierSM
        score = l.d1.hv
      } else if (frontier2d === 'd2-web' && l.d2 && l.d2.frontierWeb.length > 0) {
        rawPts = l.d2.frontierWeb
        score = l.d2.hv
      }
      if (rawPts.length === 0) continue
      const isKey = l.isDisp || KEY_CURVES.has(l.id) || pinnedLang?.id === l.id || hoveredLang?.id === l.id
      if (showTopOnly && !isKey) continue
      out.push({
        lang: l,
        pts: rawPts.map(([rx, ry]) => ({ x: sx2(rx), y: sy2(ry), rawX: rx, rawY: ry })),
        isKey,
        score,
      })
    }
    return out.sort((a, b) => {
      const pa = a.lang.id === pinnedLang?.id ? 4 : a.lang.id === hoveredLang?.id ? 3 : a.lang.isDisp ? 2 : a.isKey ? 1 : 0
      const pb = b.lang.id === pinnedLang?.id ? 4 : b.lang.id === hoveredLang?.id ? 3 : b.lang.isDisp ? 2 : b.isKey ? 1 : 0
      return pa - pb
    })
  })

  const labelOffsets2d = $derived.by(() => {
    const out = new Map<string, { x: number; y: number; dx: number; dy: number; anchor: 'start' | 'end' }>()
    // Reserve the top-left IDEAL caption box so Disp (goal) never overlaps it.
    const placed: { x: number; y: number; w: number }[] = [
      { x: PAD2.l + 2, y: PAD2.t + 12, w: 220 },
      { x: W2 - PAD2.r - 175, y: PAD2.t + 12, w: 175 },
      { x: PAD2.l + 2, y: H2 - PAD2.b - 7, w: 170 },
      { x: W2 - PAD2.r - 190, y: H2 - PAD2.b - 7, w: 190 },
    ]
    const prio = [...curves2d]
      .filter(c => c.isKey || c.lang.isDisp || c.lang.id === pinnedLang?.id || c.lang.id === hoveredLang?.id)
      .sort((a, b) => {
        const pa = a.lang.id === pinnedLang?.id ? 4 : a.lang.id === hoveredLang?.id ? 3 : a.lang.isDisp ? 2 : 1
        const pb = b.lang.id === pinnedLang?.id ? 4 : b.lang.id === hoveredLang?.id ? 3 : b.lang.isDisp ? 2 : 1
        return pb - pa || (b.score ?? 0) - (a.score ?? 0)
      })
    const tries: [number, number, 'start' | 'end'][] = [
      [8, 3.5, 'start'],
      [-8, -8, 'end'],
      [8, -10, 'start'],
      [8, 15, 'start'],
      [-8, 3.5, 'end'],
      [-8, 15, 'end'],
      [8, -22, 'start'],
      [-8, -22, 'end'],
      [8, 26, 'start'],
      [-8, 26, 'end'],
    ]
    for (const c of prio) {
      const pt = c.pts[c.pts.length - 1]!
      const estW = (c.lang.label.length + 6) * 6.0
      const preferEnd = pt.x > W2 - 150 || c.lang.id === 'disp-today'
      const ordered = preferEnd ? [...tries.filter(t => t[2] === 'end'), ...tries.filter(t => t[2] === 'start')] : tries
      let pick = ordered[0]!
      for (const cand of ordered) {
        const lx = cand[2] === 'start' ? pt.x + cand[0] : pt.x + cand[0] - estW
        const ly = pt.y + cand[1]
        if (lx < PAD2.l + 2 || lx + estW > W2 - 4 || ly < PAD2.t + 10 || ly > H2 - PAD2.b - 3) continue
        const hits = placed.some(p => lx < p.x + p.w + 6 && lx + estW + 6 > p.x && Math.abs(ly - p.y) < 14)
        if (!hits) {
          pick = cand
          break
        }
      }
      const lx = pick[2] === 'start' ? pt.x + pick[0] : pt.x + pick[0] - estW
      placed.push({ x: lx, y: pt.y + pick[1], w: estW })
      out.set(c.lang.id, { x: pt.x, y: pt.y, dx: pick[0], dy: pick[1], anchor: pick[2] })
    }
    return out
  })

  // ── Optional Full 3D Orbiting Pareto Cube (CLBG: Size × RAM × Speed) ───────
  let yaw = $state(-0.62)
  let pitch = $state(0.46)
  let dragging3d = $state(false)
  let drag3dX = 0
  let drag3dY = 0

  function setCamera3d(y: number, p: number) {
    yaw = y
    pitch = p
  }
  function on3dDown(ev: PointerEvent) {
    dragging3d = true
    drag3dX = ev.clientX
    drag3dY = ev.clientY
    ;(ev.currentTarget as Element).setPointerCapture(ev.pointerId)
  }
  function on3dMove(ev: PointerEvent) {
    if (!dragging3d) return
    const dx = ev.clientX - drag3dX
    const dy = ev.clientY - drag3dY
    drag3dX = ev.clientX
    drag3dY = ev.clientY
    yaw += dx * 0.009
    pitch = Math.max(-1.1, Math.min(1.25, pitch + dy * 0.008))
  }
  function on3dUp() {
    dragging3d = false
  }

  function proj3d(u: number, v: number, w: number) {
    const cy = Math.cos(yaw)
    const sy = Math.sin(yaw)
    const cp = Math.cos(pitch)
    const sp = Math.sin(pitch)
    const rx = u * cy - v * sy
    const ry = u * sy + v * cy
    const rz = w * cp - ry * sp
    const depth = w * sp + ry * cp
    const scale = 126 / (1 + depth * 0.14)
    return { x: 330 + rx * scale, y: 192 - rz * scale, depth }
  }

  function normLogCube(val: number, lo: number, hi: number): number {
    const t = (Math.log10(Math.max(lo, val)) - Math.log10(lo)) / (Math.log10(hi) - Math.log10(lo))
    return Math.max(-1, Math.min(1, t * 2 - 1))
  }

  const d1CubeLangs = $derived(visibleLangs.filter(l => l.d1 != null))
  const pareto3dIds = $derived.by(() => {
    const set = new Set<string>()
    for (const a of d1CubeLangs) {
      const ad = a.d1!
      const dominated = d1CubeLangs.some(b => {
        if (b.id === a.id || b.isIdeal) return false
        const bd = b.d1!
        return (
          bd.fastestGz <= ad.fastestGz &&
          bd.geoMemMb <= ad.geoMemMb &&
          bd.fastestSpeed <= ad.fastestSpeed &&
          (bd.fastestGz < ad.fastestGz || bd.geoMemMb < ad.geoMemMb || bd.fastestSpeed < ad.fastestSpeed)
        )
      })
      if (!dominated) set.add(a.id)
    }
    return set
  })

  const points3d = $derived.by(() =>
    d1CubeLangs
      .map(l => {
        const d1 = l.d1!
        const u = normLogCube(d1.fastestGz, 220, 2600)
        const v = normLogCube(d1.geoMemMb, 16, 600)
        const w = -normLogCube(d1.fastestSpeed, 1, 80)
        const pt = proj3d(u, v, w)
        const floor = proj3d(u, v, -1)
        return { lang: l, pareto3d: pareto3dIds.has(l.id), x: pt.x, y: pt.y, depth: pt.depth, fx: floor.x, fy: floor.y }
      })
      .sort((a, b) => b.depth - a.depth),
  )

  const CUBE_CORNERS = [
    [-1, -1, -1], [1, -1, -1], [1, 1, -1], [-1, 1, -1],
    [-1, -1, 1], [1, -1, 1], [1, 1, 1], [-1, 1, 1],
  ] as const
  const CUBE_EDGES = [
    [0, 1], [1, 2], [2, 3], [3, 0],
    [4, 5], [5, 6], [6, 7], [7, 4],
    [0, 4], [1, 5], [2, 6], [3, 7],
  ] as const

  const projectedCube = $derived.by(() => {
    const pts = CUBE_CORNERS.map(([u, v, w]) => proj3d(u, v, w))
    return {
      edges: CUBE_EDGES.map(([a, b]) => ({ x1: pts[a]!.x, y1: pts[a]!.y, x2: pts[b]!.x, y2: pts[b]!.y })),
      axSize: proj3d(0, -1.22, -1.06),
      axMem: proj3d(-1.26, 0, -1.06),
      axSpeed: proj3d(-1.22, -1.16, 0.2),
      bestCorner: proj3d(-1, -1, 1),
    }
  })

  function heatLevel(v: number | null): number {
    if (v == null || v <= 0) return 0
    if (v >= 80) return 4
    if (v >= 65) return 3
    if (v >= 45) return 2
    return 1
  }

  function fmtHv(v: number | null): string {
    return v == null ? '—' : v.toFixed(1)
  }

  function evidenceHref(ev: EvidenceRef): string {
    return ev.kind === 'external' ? ev.url : numbersCellHref(base, ev.cellId)
  }

  function formatLensHeadline(l: HvLangRow): { primary: string; sub: string; barPct: number } {
    if (activeBenchmark) {
      const t = effTask(l, activeBenchmark.id)
      if (!t) return { primary: '—', sub: 'not in dataset', barPct: 0 }
      return {
        primary: t.primaryDisplay,
        sub: t.variant ?? t.secondaryDisplay ?? '',
        barPct: t.hv ?? 0,
      }
    }
    const q = scopedQuality(l, activeQuality, activeScope?.id ?? 'all')
    return {
      primary: q.headline,
      sub: q.subline ?? (q.score != null ? `${q.score.toFixed(0)}/100` : ''),
      barPct: q.score ?? 0,
    }
  }

  function formatCoMeasured(meta: BenchmarkTaskMeta, entry: TaskEntry): string {
    if (meta.domain === 'd1') {
      const parts: string[] = []
      if (entry.speedRatio != null) parts.push(`${fmtSlowdown(entry.speedRatio)} vs fastest`)
      if (entry.memMb != null) parts.push(fmtMb(entry.memMb))
      if (entry.gzBytes != null) {
        const minTxt = entry.compactGzBytes != null && entry.compactGzBytes < entry.gzBytes ? ` (min ${entry.compactGzBytes} B)` : ''
        parts.push(`${entry.gzBytes} B${minTxt}`)
      }
      return parts.join(' · ') || entry.secondaryDisplay || '—'
    }
    if (meta.domain === 'd2') {
      const parts: string[] = []
      if (entry.latAvgMs != null) parts.push(`${entry.latAvgMs} ms avg`)
      if (entry.latMaxMs != null) parts.push(`${entry.latMaxMs} ms max tail`)
      if (entry.variant) parts.push(entry.variant)
      return parts.join(' · ') || entry.secondaryDisplay || '—'
    }
    if (meta.domain === 'd3') {
      const parts: string[] = []
      if (entry.speedRatio != null) parts.push(`${fmtSlowdown(entry.speedRatio)} vs fastest`)
      if (entry.memMb != null) parts.push(fmtMb(entry.memMb))
      if (entry.variant) parts.push(`${entry.variant}${entry.safe === false ? ' (unsafe/FFI)' : ''}`)
      return parts.join(' · ') || entry.secondaryDisplay || '—'
    }
    if (meta.domain === 'd4') {
      const parts: string[] = []
      if (entry.memMb != null) parts.push(`${fmtMb(entry.memMb)} idle RSS`)
      if (entry.variant) parts.push(entry.variant)
      return parts.join(' · ') || entry.secondaryDisplay || '—'
    }
    if (meta.domain === 'd5') {
      const parts: string[] = []
      if (entry.tcbLoc != null) parts.push(`${fmtLoc(entry.tcbLoc)} kernel`)
      if (entry.speedRatio != null) parts.push(`~${entry.speedRatio}× verified speed`)
      else if (entry.variant) parts.push(entry.variant)
      return parts.join(' · ') || entry.secondaryDisplay || '—'
    }
    return entry.secondaryDisplay ?? entry.variant ?? '—'
  }

  function scorecardCellDisplay(l: HvLangRow, qid: QualityId): string {
    const q = effQuality(l, qid)
    if (scorecardMode === 'scores') {
      if (qid === 'trust' && l.d5.pilotPassed != null && q.score == null) return `${l.d5.pilotPassed}/${l.d5.pilotTotal} pilot`
      return fmtHv(q.score)
    }
    return q.headline
  }

  function scorecardCellTitle(l: HvLangRow, qid: QualityId): string {
    const q = effQuality(l, qid)
    const parts: string[] = []
    if (q.headline !== '—') parts.push(q.headline)
    if (q.subline) parts.push(q.subline)
    if (q.score != null) parts.push(`${q.score.toFixed(1)}/100 score`)
    return parts.join(' · ') || 'Not measured in this corpus'
  }

  function inspectLanguage(id: string, dom?: 'all' | DomainId) {
    pinnedLangId = id
    if (dom) breakdownDomain = dom
  }
</script>

<section class="view-body">
  <!-- 1. Compact 2-Row Control Bar (Measurements + Safety + Inline Scope/Benchmark + Guide) -->
  <div class="control-bar">
    <div class="ctrl-row">
      <div class="sw-group" role="tablist" aria-label="Choose a physical measurement">
        <span class="kicker">MEASURE:</span>
        {#each qualities as q (q.id)}
          <button
            type="button"
            class="sw-btn"
            class:active={!activeBenchmark && activeQuality === q.id}
            title={q.why}
            onclick={() => pickQuality(q.id)}
          >{q.short}</button>
        {/each}
      </div>

      <div class="ctrl-right">
        <label class="bm-picker">
          <span class="kicker">BENCHMARK:</span>
          <select
            class="bm-select mono"
            value={activeBenchmarkId}
            onchange={ev => pickBenchmark((ev.currentTarget as HTMLSelectElement).value)}
          >
            <option value="">All benchmarks</option>
            {#each BENCHMARKS_BY_DOMAIN as grp (grp.domain.id)}
              <optgroup label={grp.domain.label}>
                {#each grp.tasks as t (t.id)}
                  <option value={t.id}>{t.name} ({t.measuredDims.join(' · ')})</option>
                {/each}
              </optgroup>
            {/each}
          </select>
        </label>
        <button type="button" class="guide-btn mono" onclick={() => (showGuide = !showGuide)}>
          {showGuide ? 'Guide ▴' : 'Guide ▾'}
        </button>
      </div>
    </div>

    <div class="ctrl-row ctrl-row-sub">
      <div class="sw-group">
        <span class="kicker">
          SAFETY:
          <InfoTip
            align="left"
            title="Assurance Floor (T0–T4)"
            text="Filter languages by minimum memory/type/formal-verification guarantee. T0 includes manual-memory C/C++/Zig; T2 requires static memory safety; T3 requires zero-GC ownership; T4 requires machine-checked functional proofs."
          />
        </span>
        {#each TIER_LEVELS as lvl}
          <button
            type="button"
            class="sw-btn"
            class:active={minTier === lvl}
            title={TIER_EXPLAINERS[lvl].desc}
            onclick={() => (minTier = lvl)}
          >{TIER_EXPLAINERS[lvl].label}</button>
        {/each}
      </div>

      <div class="ctrl-right">
        {#if activeBenchmark}
          <div class="inline-bm-bar">
            <span class="dim-pills">
              {#each activeBenchmark.measuredDims as dim}
                <span class="dim-pill mono">{dim}</span>
              {/each}
            </span>
            <a class="ext-chip" href={activeBenchmark.externalUrl} target="_blank" rel="noreferrer">
              Official table
            </a>
            <button type="button" class="ext-chip quiet" onclick={() => (activeBenchmarkId = '')}>✕</button>
          </div>
        {:else if activeScopes.length > 0}
          <div class="scope-inline" role="tablist" aria-label="Workload scope">
            <span class="kicker">SCOPE:</span>
            {#each activeScopes as sc (sc.id)}
              <button
                type="button"
                class="scope-chip mono"
                class:active={activeScope?.id === sc.id}
                title={sc.note}
                onclick={() => pickScope(sc.id)}
              >{sc.label}</button>
            {/each}
          </div>
        {/if}

        <button
          type="button"
          class="filter-toggle"
          class:open={showFilters}
          onclick={() => (showFilters = !showFilters)}
        >
          Filters{activeFiltersCount > 0 ? ` (${activeFiltersCount})` : ''} {showFilters ? '▴' : '▾'}
        </button>
      </div>
    </div>

    {#if showFilters}
      <div class="filter-drawer">
        <div class="filter-group">
          <span class="kicker">FAMILIES:</span>
          {#each FAMILIES as f (f.id)}
            <button type="button" class="sq-toggle" class:on={enabledFams[f.id]} onclick={() => toggleFamily(f.id)}>
              <span class="sq" style={enabledFams[f.id] ? `background:${f.color};border-color:${f.color};color:#fff` : ''}>
                {enabledFams[f.id] ? '✓' : ''}
              </span>
              {f.label}
            </button>
          {/each}
        </div>
        <div class="filter-group">
          <span class="kicker">OPTIONS:</span>
          <button type="button" class="sq-toggle" class:on={showIdeal} onclick={() => (showIdeal = !showIdeal)}>
            <span class="sq">{showIdeal ? '✓' : ''}</span>
            Show Disp (goal) target
          </button>
          <button type="button" class="sq-toggle" class:on={strictSafe} onclick={() => (strictSafe = !strictSafe)}>
            <span class="sq">{strictSafe ? '✓' : ''}</span>
            Strict safe / no-FFI in Dynamic
          </button>
          <button type="button" class="sq-toggle" class:on={covMin3} onclick={() => (covMin3 = !covMin3)}>
            <span class="sq">{covMin3 ? '✓' : ''}</span>
            ≥3/4 exec suites only
          </button>
          <button type="button" class="sq-toggle" class:on={showTopOnly} onclick={() => (showTopOnly = !showTopOnly)}>
            <span class="sq">{showTopOnly ? '✓' : ''}</span>
            Key languages only on plot
          </button>
        </div>
      </div>
    {/if}
  </div>

  {#if showGuide}
    <div class="guide-box">
      <div>
        <div class="kicker">WHY WE MEASURE &amp; HOW BENCHMARKS MAP (1 BENCHMARK → N DIMENSIONS)</div>
        <p style="margin-bottom:0.3rem">
          Disp’s bet: <strong>short specs</strong>, <strong>native speed &amp; lean memory</strong>, and <strong>machine-checked proofs</strong> in one language.
        </p>
        <ul class="map-list">
          <li><strong>Numeric loops</strong> (CLBG · 10 tasks) → <code>Speed · Memory · Code Size</code></li>
          <li><strong>Dynamic &amp; parsing</strong> (PLB · 4 tasks) → <code>Speed · Memory</code></li>
          <li><strong>Cold Startup</strong> (PLB · helloworld) → <code>Startup · Idle RAM</code></li>
          <li><strong>Web I/O</strong> (TechEmpower R23 · 3 tasks) → <code>Throughput · Avg · Max Tail</code></li>
          <li><strong>Formal Proofs</strong> (Vericoding + TCB) → <code>Spec Reach · Kernel LOC · Speed</code></li>
          <li class="muted"><strong>Change Locality</strong> → Deferred (planned once a cross-language corpus exists)</li>
        </ul>
      </div>
      <div>
        <div class="kicker">REAL UNITS VS. 0–100 BALANCE SCORE</div>
        <p>
          Every ranking leads with <strong>physical units</strong> (<code>×</code> slowdown, <code>MB</code> RAM, <code>B</code> source, <code>ms</code> latency, <code>req/s</code>, <code>%</code> proved).
          The <strong>0–100</strong> score (<code>100 · HV<sub>d</sub><sup>1/d</sup></code>) measures the coupled trade-off box inside fixed bounds,
          so a language can’t cheat Speed by blowing up Memory or Code Size, and adding a language never shifts another’s score.
        </p>
      </div>
      <div>
        <div class="kicker">SAFETY TIERS (T0–T4) &amp; EVIDENCE LINKS</div>
        <ul class="tier-legend">
          {#each TIER_LEVELS as lvl}
            <li><span class="tmark" class:t4={lvl === 4}>T{lvl}</span> {TIER_EXPLAINERS[lvl].desc}</li>
          {/each}
        </ul>
        <p style="margin-top:0.35rem">
          <code>↗</code> opens the exact external program/result page; <code>⊞</code> highlights the exact self-run cell on
          <a href={`${base}/status/numbers/`}>/status/numbers</a>. Disp (today) Numeric scores come from standalone zero-libc x86-64 ELF64 binaries compiled from <code>.disp</code> (<code>raw</code> x86-64 DSL), calibrated via matched-algorithm / matched-thread <code>gcc -O3 -fopenmp</code> C; Web and Dynamic stay <code>—</code> until compiled from <code>.disp</code>.
        </p>
      </div>
    </div>
  {/if}

  <!-- 2. Front-and-Center Studio Grid: Trade-Off Plot (with on-graph explainers) + Reactive Ranking Sidebar -->
  <div class="studio-grid">
    <div class="plot-panel">
      <div class="plot-head">
        <div class="plot-head-text">
          <div class="plot-title mono">
            {chartDim === '2d' ? f2Meta.title : '3D Pareto Cube · Code Size × RAM × Speed (10 Numeric tasks)'}
            <InfoTip
              align="left"
              title={activeBenchmark ? activeBenchmark.name : activeQualityDef.label}
              text={activeBenchmark
                ? `${activeBenchmark.summary} Measures: ${activeBenchmark.measuredDims.join(', ')}.`
                : `${activeQualityDef.why} — ${activeQualityDef.measures} ${activeQualityDef.coMeasured}`}
            />
          </div>
          <div class="plot-hint">
            {chartDim === '2d'
              ? f2Meta.why
              : 'Drag to orbit the 10 benchmarks that co-measure Speed, RAM, and Code Size simultaneously.'}
          </div>
        </div>
        <div class="plot-quick">
          <button
            type="button"
            class="mini-btn"
            class:active={chartDim === '2d' && frontier2d === 'd1-ss'}
            onclick={() => { chartDim = '2d'; frontier2d = 'd1-ss' }}
          >Speed×Size</button>
          <button
            type="button"
            class="mini-btn"
            class:active={chartDim === '2d' && frontier2d === 'd1-sm'}
            onclick={() => { chartDim = '2d'; frontier2d = 'd1-sm' }}
          >Speed×RAM</button>
          <button
            type="button"
            class="mini-btn"
            class:active={chartDim === '2d' && frontier2d === 'd2-web'}
            onclick={() => { chartDim = '2d'; frontier2d = 'd2-web' }}
          >Web Tail</button>
          <button
            type="button"
            class="mini-btn"
            class:active={chartDim === '2d' && frontier2d === 'd5-ver'}
            onclick={() => { chartDim = '2d'; frontier2d = 'd5-ver' }}
          >Proofs</button>
          <button
            type="button"
            class="mini-btn"
            class:active={chartDim === '3d'}
            onclick={() => (chartDim = chartDim === '3d' ? '2d' : '3d')}
          >3D</button>
        </div>
      </div>

      {#if chartDim === '2d'}
        <svg class="plot-svg" viewBox={`0 0 ${W2} ${H2}`} role="img" aria-label={f2Meta.title}>
          {#each f2Meta.yTicks as t}
            {@const y = sy2(t)}
            <line x1={PAD2.l} y1={y} x2={W2 - PAD2.r} y2={y} class="gridline" />
            <text x={PAD2.l - 8} y={y + 3.5} text-anchor="end" class="ax-tick">{f2Meta.fmtY(t)}</text>
          {/each}
          {#each f2Meta.xTicks as t}
            {@const x = sx2(t)}
            <line x1={x} y1={PAD2.t} x2={x} y2={H2 - PAD2.b} class="gridline" />
            <text x={x} y={H2 - PAD2.b + 15} text-anchor="middle" class="ax-tick">{f2Meta.fmtX(t)}</text>
          {/each}

          <text x={W2 / 2} y={H2 - 6} text-anchor="middle" class="ax-title">{f2Meta.xLabel}</text>
          <text x={14} y={H2 / 2} transform={`rotate(-90 14 ${H2 / 2})`} text-anchor="middle" class="ax-title">{f2Meta.yLabel}</text>

          <!-- Direct-on-graph quadrant explainers -->
          <text x={PAD2.l + 6} y={PAD2.t + 12} class="ax-ideal">{f2Meta.idealText}</text>
          {#if f2Meta.trNote}
            <text x={W2 - PAD2.r - 4} y={PAD2.t + 12} text-anchor="end" class="ax-zone">{f2Meta.trNote}</text>
          {/if}
          {#if f2Meta.blNote}
            <text x={PAD2.l + 6} y={H2 - PAD2.b - 6} text-anchor="start" class="ax-zone">{f2Meta.blNote}</text>
          {/if}
          {#if f2Meta.brNote}
            <text x={W2 - PAD2.r - 4} y={H2 - PAD2.b - 6} text-anchor="end" class="ax-zone">{f2Meta.brNote}</text>
          {/if}

          {#if frontier2d === 'd5-ver' && dispTodayRow?.d5.tcbLoc}
            {@const xDisp = sx2(dispTodayRow.d5.tcbLoc)}
            <line x1={xDisp} y1={PAD2.t + 18} x2={xDisp} y2={H2 - PAD2.b} stroke="var(--ok)" stroke-width="1.4" stroke-dasharray="4 3" opacity="0.7" />
            <text x={xDisp + 6} y={H2 - PAD2.b - 18} class="ax-ideal">
              Disp (today): 471 LOC TCB · {summary.selfRunCounts.dispD5Pilot}/{summary.selfRunCounts.dispD5Pilot} pilot (12k Vericoding unmeasured)
            </text>
          {/if}

          {#each curves2d as c (c.lang.id)}
            {@const col = familyColor(c.lang.family)}
            {@const isPin = pinnedLang?.id === c.lang.id}
            {@const isHov = hoveredLang?.id === c.lang.id}
            {@const active = isPin || isHov}
            {@const opacity = active ? 1 : c.lang.isDisp ? 0.95 : c.isKey ? 0.62 : 0.22}
            <g
              class="pt-g"
              role="button"
              tabindex="0"
              aria-label={`Inspect ${c.lang.label}`}
              {opacity}
              onmouseenter={() => (hoveredLangId = c.lang.id)}
              onclick={() => (pinnedLangId = c.lang.id)}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pinnedLangId = c.lang.id } }}
            >
              {#if c.pts.length > 1}
                <polyline
                  points={c.pts.map(p => `${p.x.toFixed(1)},${p.y.toFixed(1)}`).join(' ')}
                  fill="none"
                  stroke={col}
                  stroke-width={active ? 2.6 : c.lang.isDisp ? 2.1 : 1.35}
                  stroke-dasharray={c.lang.isIdeal ? '5 3' : undefined}
                  stroke-linecap="round"
                  stroke-linejoin="round"
                />
              {/if}
              {#each c.pts as p, pi}
                {@const isEnd = pi === 0 || pi === c.pts.length - 1}
                {#if c.lang.isDisp}
                  <rect
                    x={p.x - (active ? 5 : 4.2)}
                    y={p.y - (active ? 5 : 4.2)}
                    width={active ? 10 : 8.4}
                    height={active ? 10 : 8.4}
                    fill={c.lang.isIdeal ? 'var(--bg)' : col}
                    stroke={c.lang.isIdeal ? col : isPin ? 'var(--fg)' : 'var(--bg)'}
                    stroke-width={c.lang.isIdeal ? 2 : isPin ? 1.8 : 1.1}
                  />
                {:else if isEnd || active}
                  <circle
                    cx={p.x}
                    cy={p.y}
                    r={active ? 4.4 : isEnd ? 3.2 : 2.3}
                    fill={col}
                    stroke={isPin ? 'var(--fg)' : 'none'}
                    stroke-width={isPin ? 1.7 : 0}
                  />
                {/if}
              {/each}
            </g>
          {/each}
          <g class="plot-labels">
            {#each curves2d as c (c.lang.id)}
              {#if labelOffsets2d.has(c.lang.id)}
                {@const lo = labelOffsets2d.get(c.lang.id)!}
                {@const active = pinnedLang?.id === c.lang.id || hoveredLang?.id === c.lang.id}
                <text
                  x={lo.x + lo.dx}
                  y={lo.y + lo.dy}
                  text-anchor={lo.anchor}
                  class="pt-lbl"
                  class:bold={c.lang.isDisp || active}
                  class:disp-lbl={c.lang.isDisp}
                  opacity={active || c.lang.isDisp ? 1 : c.isKey ? 0.85 : 0.4}
                >
                  {c.lang.label}{c.score != null ? ` (${c.score.toFixed(0)})` : ''}
                </text>
              {/if}
            {/each}
          </g>
        </svg>
      {:else}
        <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
        <svg
          class="plot-svg plot-3d"
          class:grabbing={dragging3d}
          viewBox="0 0 660 365"
          role="application"
          aria-label="Interactive 3D Pareto cube of Numeric Gzipped Code Size, Working-Set RAM, and Speed"
          onpointerdown={on3dDown}
          onpointermove={on3dMove}
          onpointerup={on3dUp}
          onpointercancel={on3dUp}
        >
          {#each projectedCube.edges as ce}
            <line x1={ce.x1} y1={ce.y1} x2={ce.x2} y2={ce.y2} class="cube-edge" />
          {/each}
          <text x={projectedCube.axSize.x} y={projectedCube.axSize.y} text-anchor="middle" class="ax-title">CODE SIZE (B) →</text>
          <text x={projectedCube.axMem.x} y={projectedCube.axMem.y} text-anchor="middle" class="ax-title">RAM (MB) →</text>
          <text x={projectedCube.axSpeed.x} y={projectedCube.axSpeed.y} text-anchor="middle" class="ax-title">↑ SPEED</text>
          <circle cx={projectedCube.bestCorner.x} cy={projectedCube.bestCorner.y} r="4" fill="none" stroke="var(--ok)" stroke-width="1.5" />
          <text x={projectedCube.bestCorner.x + 7} y={projectedCube.bestCorner.y + 3} class="ax-ideal">IDEAL (FAST·LEAN·SHORT)</text>

          {#each points3d.filter(p => p.pareto3d) as fp, i}
            {@const next = points3d.filter(p => p.pareto3d)[i + 1]}
            {#if next}
              <line x1={fp.x} y1={fp.y} x2={next.x} y2={next.y} stroke="var(--ok)" stroke-width="1.2" stroke-dasharray="3 3" opacity="0.55" />
            {/if}
          {/each}

          {#each points3d as p (p.lang.id)}
            {@const isPin = pinnedLang?.id === p.lang.id}
            {@const isHov = hoveredLang?.id === p.lang.id}
            <g
              class="pt-g"
              role="button"
              tabindex="0"
              aria-label={`Pin ${p.lang.label}`}
              onmouseenter={() => (hoveredLangId = p.lang.id)}
              onclick={ev => { ev.stopPropagation(); pinnedLangId = p.lang.id }}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pinnedLangId = p.lang.id } }}
            >
              <line
                x1={p.x}
                y1={p.y}
                x2={p.fx}
                y2={p.fy}
                stroke={p.pareto3d ? familyColor(p.lang.family) : 'var(--border-strong)'}
                stroke-width={p.lang.isDisp || isPin ? 1.4 : 0.8}
                stroke-dasharray="2 3"
                opacity={p.pareto3d || isPin ? 0.7 : 0.3}
              />
              <circle cx={p.fx} cy={p.fy} r="1.8" fill="var(--fg-faint)" opacity="0.5" />
              {#if p.lang.isDisp}
                <rect
                  x={p.x - 5.5}
                  y={p.y - 5.5}
                  width="11"
                  height="11"
                  fill={p.lang.isIdeal ? 'var(--bg)' : familyColor(p.lang.family)}
                  stroke={p.lang.isIdeal ? familyColor(p.lang.family) : isPin ? 'var(--fg)' : 'var(--bg)'}
                  stroke-width={isPin || p.lang.isIdeal ? 2 : 1.2}
                />
              {:else}
                <circle
                  cx={p.x}
                  cy={p.y}
                  r={p.pareto3d || isPin || isHov ? 5 : 3.6}
                  fill={familyColor(p.lang.family)}
                  stroke={isPin ? 'var(--fg)' : p.pareto3d ? 'var(--ok)' : 'none'}
                  stroke-width={isPin ? 2 : 1.2}
                />
              {/if}
              {#if p.pareto3d || p.lang.isDisp || isPin || isHov}
                <text x={p.x + 7} y={p.y + 3} class="pt-lbl" class:bold={p.lang.isDisp || isPin || isHov}>
                  {p.lang.label}
                </text>
              {/if}
            </g>
          {/each}
          <text x="12" y="357" class="ax-tick">drag to rotate 3D cube · click any point to inspect its benchmarks</text>
        </svg>
      {/if}

      <!-- Compact 1-Line Headline Ribbon right beneath the plot (Top · Disp today · Disp goal) -->
      <div class="stat-ribbon">
        <div class="rib-item">
          <span class="kicker">TOP ({TIER_EXPLAINERS[minTier].short}+)</span>
          {#if lensLeader}
            {@const h = formatLensHeadline(lensLeader)}
            <strong class="mono">{h.primary}</strong>
            <span>{lensLeader.label}</span>
          {:else}
            <strong class="mono muted">—</strong>
          {/if}
        </div>
        {#if dispTodayRow && dispRibbonMetric}
          <div class="rib-item">
            <span class="kicker">
              DISP TODAY
              <InfoTip
                title="Disp (today) — Honest Measurement Policy"
                text="Compiled end-to-end from .disp to standalone zero-libc Linux x86-64 ELF64 binaries: 10/10 CLBG Numeric tasks (raw x86-64 surface DSL, calibrated onto CLBG via same-CPU matched-algorithm / matched-thread gcc -O3 -fopenmp C; direct gzipped .disp code size), kernel-checked IO Startup, and the 471-LOC Lean/Rocq-proved kernel (12/12 proof pilot)."
              />
            </span>
            <strong class="mono" class:ok={dispRibbonMetric.isOk} class:muted={!dispRibbonMetric.isOk}>
              {dispRibbonMetric.primary}
            </strong>
            {#if dispRibbonMetric.note}
              <span class="mono muted">{dispRibbonMetric.note}</span>
            {/if}
            {#if dispNumbersJump}
              <a class="inline-ev" href={dispNumbersJump.href}>{dispNumbersJump.label}</a>
            {/if}
          </div>
        {/if}
        {#if dispIdealRow}
          {@const gh = formatLensHeadline(dispIdealRow)}
          <div class="rib-item">
            <span class="kicker">
              GOAL
              <InfoTip
                align="right"
                title="Disp (goal) — Unmeasured Target"
                text="Unmeasured north-star target: clean Disp specs compiling to native AOT matching/beating C and Rust with proofs on the 471-LOC kernel. Hidden from rankings by default."
              />
            </span>
            <strong class="mono info">{gh.primary}</strong>
            <button type="button" class="inline-ev-btn" onclick={() => (showIdeal = !showIdeal)}>
              {showIdeal ? 'Hide' : 'Show on plot'}
            </button>
          </div>
        {/if}
      </div>

      <!-- Compact Pinned vs Hovered Real-Units Strip -->
      {#if pinnedLang && hoveredLang}
        {@const pSpd = scopedQuality(pinnedLang, 'speed', activeQuality === 'speed' ? (activeScope?.id ?? 'all') : 'all')}
        {@const hSpd = scopedQuality(hoveredLang, 'speed', activeQuality === 'speed' ? (activeScope?.id ?? 'all') : 'all')}
        {@const pExec = effExec(pinnedLang)}
        {@const hExec = effExec(hoveredLang)}
        {@const dExec = pExec != null && hExec != null ? pExec - hExec : null}
        <div class="compare-strip">
          <div>
            <span class="kicker">PINNED · T{pinnedLang.tier}</span>
            <strong class="mono">{pinnedLang.label}</strong>
            <div class="cmp-sub mono">
              Speed {pSpd.headline} · Mem {effQuality(pinnedLang, 'memory').headline} · Size {effQuality(pinnedLang, 'conciseness').headline}
            </div>
          </div>
          <div>
            <span class="kicker">HOVERED · T{hoveredLang.tier}</span>
            <strong class="mono">{hoveredLang.label}</strong>
            <div class="cmp-sub mono">
              Speed {hSpd.headline} · Mem {effQuality(hoveredLang, 'memory').headline} · Size {effQuality(hoveredLang, 'conciseness').headline}
            </div>
          </div>
          <div>
            <span class="kicker">DELTA</span>
            <strong class="mono" class:ok={dExec != null && dExec >= 0} class:warn={dExec != null && dExec < 0}>
              {dExec == null ? 'Disjoint suites' : `${dExec >= 0 ? '+' : ''}${dExec.toFixed(1)} pts Balance`}
            </strong>
            <div class="cmp-sub mono">
              {#if pSpd.rawValue != null && hSpd.rawValue != null}
                Speed: {pSpd.rawValue <= hSpd.rawValue ? `${(hSpd.rawValue / pSpd.rawValue).toFixed(2)}× faster` : `${(pSpd.rawValue / hSpd.rawValue).toFixed(2)}× slower`}
              {:else}
                Tier T{pinnedLang.tier} vs T{hoveredLang.tier}
              {/if}
            </div>
          </div>
        </div>
      {/if}
    </div>

    <!-- Reactive Measurement / Benchmark Ranking Sidebar -->
    <aside class="rank-panel">
      <div class="rank-top">
        <span class="mono bold">
          {activeBenchmark ? activeBenchmark.name : activeScope && activeScope.id !== 'all' ? `${activeQualityDef.short} · ${activeScope.label}` : activeQualityDef.label}
          <InfoTip
            align="right"
            title={activeBenchmark ? activeBenchmark.name : activeQualityDef.label}
            text={activeBenchmark
              ? `${activeBenchmark.summary} Co-measures: ${activeBenchmark.measuredDims.join(', ')}.`
              : `${activeQualityDef.why} — ${activeQualityDef.measures}`}
          />
        </span>
        <span class="mono muted rank-unit">{activeBenchmark ? activeBenchmark.primaryMetric.label : activeQualityDef.short}</span>
      </div>
      <div class="rank-why">
        {activeBenchmark
          ? activeBenchmark.summary
          : activeScope && activeScope.id !== 'all'
            ? activeScope.note
            : activeQualityDef.question}
      </div>
      <div class="rank-sub muted">
        {activeBenchmark ? activeBenchmark.baselineLabel : activeQualityDef.unitHint}
      </div>

      <div class="rank-list">
        {#each (belowFoldReady ? lensRankedLangs : lensRankedLangs.slice(0, 10)) as l, idx (l.id)}
          {@const h = formatLensHeadline(l)}
          {@const bmTask = activeBenchmark ? effTask(l, activeBenchmark.id) : null}
          <div
            class="rank-row"
            class:pinned={pinnedLang?.id === l.id}
            role="button"
            tabindex="0"
            onmouseenter={() => (hoveredLangId = l.id)}
            onclick={() => (pinnedLangId = l.id)}
            onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pinnedLangId = l.id } }}
          >
            <span class="mono muted">{idx + 1}</span>
            <div class="rank-mid">
              <div class="rank-name">
                <i class="fam-sq" style={`background:${familyColor(l.family)}`}></i>
                <span class:disp-bold={l.isDisp}>{l.label}</span>
                <span class="tmark" class:t4={l.tier === 4}>T{l.tier}</span>
              </div>
              {#if bmTask}
                <div class="rank-ev-line">
                  <a
                    class="ev-link mono"
                    class:local={bmTask.provenance.kind === 'local'}
                    href={evidenceHref(bmTask.provenance)}
                    target={bmTask.provenance.kind === 'external' ? '_blank' : undefined}
                    rel={bmTask.provenance.kind === 'external' ? 'noreferrer' : undefined}
                    onclick={ev => ev.stopPropagation()}
                  >
                    {bmTask.provenance.label}{bmTask.provenance.kind === 'local' ? ' ⊞' : ''}
                  </a>
                </div>
              {:else if h.sub}
                <div class="rank-subline muted">{h.sub}</div>
              {/if}
            </div>
            <span class="mono r rank-val" class:ok={l.isDisp}>{h.primary}</span>
            {#if h.barPct > 0}
              <span class="rank-bar" style={`width:${Math.min(100, h.barPct)}%;background:${familyColor(l.family)}`}></span>
            {/if}
          </div>
        {/each}
      </div>
    </aside>
  </div>

  <!-- 5. Disp Native x86-64 Today Strip (real self-run ELF64 numbers backing Disp (today) on the Numeric plot) -->
  {#if belowFoldReady && nativeSummary}
    <div class="native-today-card">
      <div class="native-head">
        <div class="native-head-left">
          <i class="fam-sq" style={`background:${familyColor('disp')}`}></i>
          <span class="mono bold" style="color:var(--fg)">DISP NATIVE x86-64 TODAY</span>
          <span class="tmark t4">T4 KERNEL</span>
          <span class="muted">
            {nativeSummary.totalCount} verified zero-libc Linux ELF64 binaries compiled from <code>.disp</code>
          </span>
          <InfoTip
            align="left"
            title="How Disp (today) is calibrated onto the Numeric graph"
            text="All 10 CLBG tasks compile end-to-end from .disp (raw x86-64 surface DSL) to standalone zero-libc Linux ELF64 binaries and match exact reference outputs. Each binary is timed against a matched-algorithm, matched-thread gcc -O3 -march=native -fopenmp C baseline on the same CPU (scripts/bench-x86-elf.ts --compare-c), and that same-CPU Disp/C ratio calibrates Disp (today) onto the CLBG Speed × Code Size and Speed × RAM plots above (code size is direct uncalibrated gzipped .disp bytes)."
          />
        </div>
        <div class="native-head-actions mono">
          <button type="button" class="mini-btn" onclick={() => (showNativeTable = !showNativeTable)}>
            {showNativeTable ? `Hide ${nativeSummary.totalCount} binaries ▴` : `Inspect all ${nativeSummary.totalCount} binaries ▾`}
          </button>
          <a class="inline-ev" href={`${base}/status/numbers/#disp-native-elf`}>Full ledger ⊞</a>
        </div>
      </div>

      <div class="native-metrics">
        <div class="native-stat">
          <span class="kicker">10/10 CLBG SPEED (VS MATCHED C)</span>
          <strong class="mono ok">
            {nativeSummary.clbgGeoRatioVsC != null ? `${nativeSummary.clbgGeoRatioVsC.toFixed(2)}×` : '—'}
          </strong>
          <span class="muted">
            {nativeSummary.clbgGeoRatioVsC != null
              ? nativeSummary.clbgGeoRatioVsC <= 1
                ? `${(1 / nativeSummary.clbgGeoRatioVsC).toFixed(2)}× faster vs matched OpenMP/AVX2 C`
                : `geoMean vs matched OpenMP/AVX2 C -O3`
              : 'same-CPU verified'}
          </span>
        </div>
        <div class="native-stat">
          <span class="kicker">10/10 CLBG CODE SIZE</span>
          <strong class="mono">{nativeSummary.clbgGeoGzBytes.toLocaleString()} B gz</strong>
          <span class="muted">direct .disp source (raw x86 DSL)</span>
        </div>
        <div class="native-stat">
          <span class="kicker">COLD STARTUP (CHECKED IO)</span>
          <strong class="mono ok">
            {nativeSummary.startupMs != null ? `${nativeSummary.startupMs.toFixed(2)} ms` : '—'}
          </strong>
          <span class="muted">
            {nativeSummary.startupRssMb != null ? `${nativeSummary.startupRssMb.toFixed(2)} MB kernel RSS · 16 KB ELF` : 'zero-libc'}
          </span>
        </div>
        <div class="native-stat">
          <span class="kicker">TRUSTED KERNEL &amp; PROOFS</span>
          <strong class="mono ok">471 LOC · {summary.selfRunCounts.dispD5Pilot}/{summary.selfRunCounts.dispD5Pilot}</strong>
          <span class="muted">proved sound in Lean 4 &amp; Rocq 9</span>
        </div>
      </div>

      {#if showNativeTable}
        <div class="tbl-wrap native-tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Benchmark</th>
                <th>Workload</th>
                <th class="r">.disp gz</th>
                <th class="r">Disp ms</th>
                <th class="r">Matched C -O3</th>
                <th class="r">Disp / C</th>
                <th class="r">Peak RSS</th>
                <th class="r">Raw Cell</th>
              </tr>
            </thead>
            <tbody>
              {#each nativeSummary.rows as nr (nr.key)}
                {@const tbl = nr.key === 'helloworld' ? 'disp-d4' : 'disp-native-elf'}
                {@const col = nr.key === 'helloworld' ? 'startupMs' : 'medianMs'}
                <tr>
                  <td class="mono bold">{nr.name}</td>
                  <td class="mono muted">{nr.params}</td>
                  <td class="r mono muted">{nr.dispGzBytes.toLocaleString()} B</td>
                  <td class="r mono ok">{nr.medianMs.toFixed(2)} ms</td>
                  <td class="r mono muted">{nr.cMedianMs != null ? `${nr.cMedianMs.toFixed(2)} ms` : '—'}</td>
                  <td class="r mono" class:ok={nr.ratioVsC != null && nr.ratioVsC <= 1}>
                    {nr.ratioVsC != null ? `${nr.ratioVsC.toFixed(2)}×` : '—'}
                  </td>
                  <td class="r mono muted">{nr.maxRssMb.toFixed(2)} MB</td>
                  <td class="r mono">
                    <a class="ev-link local" href={numbersCellHref(base, `${tbl}:${nr.key}:${col}`)}>Inspect ⊞</a>
                  </td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      {/if}
    </div>
  {/if}

  <!-- 6. Per-Benchmark Breakdown for the Pinned Language (showing all co-measured dimensions) -->
  {#if belowFoldReady && pinnedLang}
    <div class="sec-block breakdown-block">
      <div class="sec-head">
        <div class="bd-head-left">
          <i class="fam-sq" style={`background:${familyColor(pinnedLang.family)}`}></i>
          <span class="bold" style="color:var(--fg)">{pinnedLang.label.toUpperCase()} · EVIDENCE BY BENCHMARK</span>
          <span class="tmark" class:t4={pinnedLang.tier === 4}>T{pinnedLang.tier}</span>
          <span class="muted">({pinnedBreakdownRows.length} benchmarks · each row shows every dimension that benchmark co-measures)</span>
        </div>
        <div class="bd-dom-tabs">
          {#each [['all', 'All'], ['d1', 'Numeric'], ['d2', 'Web'], ['d3', 'Dynamic'], ['d4', 'Startup'], ['d5', 'Proofs']] as [did, lbl]}
            <button
              type="button"
              class="sw-btn"
              class:active={breakdownDomain === did}
              onclick={() => (breakdownDomain = did as 'all' | DomainId)}
            >{lbl}</button>
          {/each}
        </div>
      </div>

      <!-- Measurement summary chips for pinned language -->
      <div class="qual-strip">
        {#each qualities as q (q.id)}
          {@const qs = effQuality(pinnedLang, q.id)}
          <button
            type="button"
            class="qual-chip"
            class:active={!activeBenchmark && activeQuality === q.id}
            onclick={() => pickQuality(q.id)}
          >
            <span class="kicker">{q.short}</span>
            <strong class="mono">{qs.headline}</strong>
            {#if qs.score != null}
              <span class="mono muted">{qs.score.toFixed(0)}/100</span>
            {/if}
          </button>
        {/each}
      </div>

      {#if pinnedBreakdownRows.length > 0}
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Benchmark</th>
                <th>Measures</th>
                <th class="r">Primary</th>
                <th>Co-Measured Dimensions</th>
                <th class="r">
                  Score
                  <InfoTip align="right" title="Per-Benchmark Balance Score" text="0–100 trade-off balance score across every dimension measured by this single benchmark (higher = closer to ideal on all axes)." />
                </th>
                {#if pinnedLang.id !== 'disp-today' && dispTodayRow}
                  <th class="r">Disp (today)</th>
                {/if}
                <th class="r">Evidence / Source</th>
              </tr>
            </thead>
            <tbody>
              {#each pinnedBreakdownRows as row (row.meta.id)}
                <tr class:sel-row={activeBenchmarkId === row.meta.id}>
                  <td>
                    <button
                      type="button"
                      class="bm-row-btn mono"
                      title={`Rank all languages on ${row.meta.name}`}
                      onclick={() => pickBenchmark(row.meta.id)}
                    >
                      {row.meta.name}
                    </button>
                    <span class="suite-tag mono muted">{domainById.get(row.meta.domain)?.short ?? row.meta.domain}</span>
                  </td>
                  <td class="mono muted dims-cell">{row.meta.measuredDims.join(' · ')}</td>
                  <td class="r mono bold">
                    {row.entry.primaryDisplay}
                    {#if row.entry.calibrated}
                      <InfoTip
                        title="Calibrated Disp native ELF64 run"
                        text="Compiled from .disp (raw x86-64 surface DSL) to standalone zero-libc ELF64 and calibrated onto external CLBG hardware using the same-CPU matched-algorithm / matched-thread Disp / gcc -O3 -fopenmp ratio. Code size is direct uncalibrated gzipped .disp bytes."
                      />
                    {/if}
                  </td>
                  <td class="mono muted">{formatCoMeasured(row.meta, row.entry)}</td>
                  <td class="r mono" data-heat={heatLevel(row.entry.hv)}>{fmtHv(row.entry.hv)}</td>
                  {#if pinnedLang.id !== 'disp-today' && dispTodayRow}
                    <td class="r mono muted">
                      {#if row.dispEntry}
                        <a class="ev-link local" href={evidenceHref(row.dispEntry.provenance)}>
                          {row.dispEntry.primaryDisplay} ⊞
                        </a>
                      {:else}
                        —
                      {/if}
                    </td>
                  {/if}
                  <td class="r mono ev-cell">
                    <a
                      class="ev-link"
                      class:local={row.entry.provenance.kind === 'local'}
                      href={evidenceHref(row.entry.provenance)}
                      target={row.entry.provenance.kind === 'external' ? '_blank' : undefined}
                      rel={row.entry.provenance.kind === 'external' ? 'noreferrer' : undefined}
                    >
                      {row.entry.provenance.label}{row.entry.provenance.kind === 'local' ? ' ⊞' : ''}
                    </a>
                    {#if row.entry.compactProvenance && row.entry.compactProvenance.label !== row.entry.provenance.label}
                      <a
                        class="ev-link sub-ev"
                        class:local={row.entry.compactProvenance.kind === 'local'}
                        href={evidenceHref(row.entry.compactProvenance)}
                        target={row.entry.compactProvenance.kind === 'external' ? '_blank' : undefined}
                        rel={row.entry.compactProvenance.kind === 'external' ? 'noreferrer' : undefined}
                        title="Most compact submission on this benchmark"
                      >
                        compact ({row.entry.compactGzBytes} B){row.entry.compactProvenance.kind === 'local' ? ' ⊞' : ''}
                      </a>
                    {/if}
                  </td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      {:else}
        <p class="muted" style="margin:0.5rem 0">No measured benchmarks in this external suite for {pinnedLang.label}.{pinnedLang.id === 'disp-today' ? ' Disp’s 12 standalone native x86-64 ELF64 benchmarks (all 10 CLBG tasks + Startup) are summarized above and on /status/numbers/#disp-native-elf.' : ''}</p>
      {/if}
    </div>

    <!-- 7. Measurement-First Master Scorecard (Real Units by Default, 1-Click Toggle to 0-100 Scores) -->
    <div class="sec-block scorecard-block">
      <div class="sec-head">
        <span>MEASUREMENT SCORECARD · 6 PHYSICAL QUANTITIES (CLICK ANY ROW TO INSPECT BENCHMARKS)</span>
        <div class="sc-head-right">
          <span class="mono muted">{scorecardLangs.length} languages</span>
          <div class="mode-switch" role="group" aria-label="Scorecard cell display">
            <button
              type="button"
              class="mini-btn"
              class:active={scorecardMode === 'units'}
              onclick={() => (scorecardMode = 'units')}
            >Real units</button>
            <button
              type="button"
              class="mini-btn"
              class:active={scorecardMode === 'scores'}
              onclick={() => (scorecardMode = 'scores')}
            >0–100 scores</button>
          </div>
        </div>
      </div>
      <div class="tbl-wrap">
        <table class="data-tbl">
          <thead>
            <tr>
              <th onclick={() => setScorecardSort('label')}>Language</th>
              <th>
                Tier
                <InfoTip align="left" title="Safety Tier (T0–T4)" text="T0 manual/UB · T1 memory-safe dynamic · T2 static memory-safe · T3 zero-GC ownership · T4 formally verified." />
              </th>
              <th class="r" onclick={() => setScorecardSort('speed')}>
                Speed
                <InfoTip title="Runtime Speed (× slowdown)" text={qualityById.get('speed')?.why ?? ''} />
              </th>
              <th class="r" onclick={() => setScorecardSort('memory')}>
                Memory
                <InfoTip title="Memory Footprint (MB)" text={qualityById.get('memory')?.why ?? ''} />
              </th>
              <th class="r" onclick={() => setScorecardSort('conciseness')}>
                Code Size
                <InfoTip title="Code Size (gzipped B)" text={qualityById.get('conciseness')?.why ?? ''} />
              </th>
              <th class="r" onclick={() => setScorecardSort('startup')}>
                Startup
                <InfoTip title="Cold Startup (ms)" text={qualityById.get('startup')?.why ?? ''} />
              </th>
              <th class="r" onclick={() => setScorecardSort('web')}>
                Web
                <InfoTip title="Web Throughput & Tail (req/s)" text={qualityById.get('web')?.why ?? ''} />
              </th>
              <th class="r" onclick={() => setScorecardSort('trust')}>
                Proofs
                <InfoTip title="Formal Proofs & Trust (%)" text={qualityById.get('trust')?.why ?? ''} />
              </th>
              <th class="r" onclick={() => setScorecardSort('balance')}>
                Balance
                <InfoTip align="right" title="Overall Balance (0–100)" text="Mean 0–100 trade-off balance score across measured execution suites (higher = closer to ideal across coupled dimensions)." />
              </th>
            </tr>
          </thead>
          <tbody>
            {#each scorecardLangs as l (l.id)}
              {@const qSpd = effQuality(l, 'speed')}
              {@const qMem = effQuality(l, 'memory')}
              {@const qSz = effQuality(l, 'conciseness')}
              {@const qSt = effQuality(l, 'startup')}
              {@const qWeb = effQuality(l, 'web')}
              {@const qTr = effQuality(l, 'trust')}
              {@const qBal = effQuality(l, 'balance')}
              {@const d3 = effD3(l)}
              <tr
                class:disp-row={l.isDisp}
                class:ideal-row={l.isIdeal}
                class:sel-row={pinnedLang?.id === l.id}
                onmouseenter={() => (hoveredLangId = l.id)}
                onclick={() => inspectLanguage(l.id, 'all')}
              >
                <td>
                  <i class="fam-sq" style={`background:${familyColor(l.family)}`}></i>
                  <span class="mono" class:disp-bold={l.isDisp}>{l.label}</span>
                </td>
                <td class="mono"><span class="tmark" class:t4={l.tier === 4}>T{l.tier}</span></td>

                <!-- Speed -->
                <td class="r mono" data-heat={heatLevel(qSpd.score)} title={scorecardCellTitle(l, 'speed')}>
                  {#if l.isDisp && qSpd.score != null}
                    <a class="cell-jump" href={`${base}/status/numbers/#disp-native-elf`} onclick={ev => ev.stopPropagation()}>
                      {scorecardCellDisplay(l, 'speed')}
                    </a>
                  {:else}
                    {scorecardCellDisplay(l, 'speed')}{#if d3?.unsafePresent}<span class="audit-star" title={strictSafe ? 'Unsafe/FFI entries excluded' : 'Includes unsafe/FFI entry in Dynamic; toggle Strict safe in Filters to audit'}>*</span>{/if}
                  {/if}
                </td>

                <!-- Memory -->
                <td class="r mono" data-heat={heatLevel(qMem.score)} title={scorecardCellTitle(l, 'memory')}>
                  {#if l.isDisp && qMem.score != null}
                    <a class="cell-jump" href={`${base}/status/numbers/#disp-native-elf`} onclick={ev => ev.stopPropagation()}>
                      {scorecardCellDisplay(l, 'memory')}
                    </a>
                  {:else}
                    {scorecardCellDisplay(l, 'memory')}
                  {/if}
                </td>

                <!-- Code Size -->
                <td class="r mono" data-heat={heatLevel(qSz.score)} title={scorecardCellTitle(l, 'conciseness')}>
                  {#if l.isDisp && qSz.score != null}
                    <a class="cell-jump" href={`${base}/status/numbers/#disp-native-elf`} onclick={ev => ev.stopPropagation()}>
                      {scorecardCellDisplay(l, 'conciseness')}
                    </a>
                  {:else}
                    {scorecardCellDisplay(l, 'conciseness')}
                  {/if}
                </td>

                <!-- Startup -->
                <td class="r mono" data-heat={heatLevel(qSt.score)} title={scorecardCellTitle(l, 'startup')}>
                  {#if l.isDisp && qSt.score != null}
                    <a class="cell-jump" href={`${base}/status/numbers/#disp-d4`} onclick={ev => ev.stopPropagation()}>
                      {scorecardCellDisplay(l, 'startup')}
                    </a>
                  {:else}
                    {scorecardCellDisplay(l, 'startup')}
                  {/if}
                </td>

                <!-- Web -->
                <td class="r mono" data-heat={heatLevel(qWeb.score)} title={scorecardCellTitle(l, 'web')}>
                  {scorecardCellDisplay(l, 'web')}
                </td>

                <!-- Formal Proofs -->
                <td class="r mono" data-heat={heatLevel(qTr.score)} title={scorecardCellTitle(l, 'trust')}>
                  {#if l.d5.hv != null && l.d5.hv > 0}
                    {#if l.isDisp}
                      <a class="cell-jump" href={numbersCellHref(base, 'disp-d5:summary:tcbLoc')} onclick={ev => ev.stopPropagation()}>
                        {scorecardCellDisplay(l, 'trust')}
                      </a>
                    {:else}
                      {scorecardCellDisplay(l, 'trust')}
                    {/if}
                  {:else if l.d5.pilotPassed != null}
                    <a class="cell-jump ok" href={numbersCellHref(base, 'disp-d5:summary:pilotPassed')} onclick={ev => ev.stopPropagation()} title={l.d5.src}>
                      {l.d5.pilotPassed}/{l.d5.pilotTotal} pilot ⊞
                    </a>
                  {:else}
                    <span class="muted">{scorecardCellDisplay(l, 'trust')}</span>
                  {/if}
                </td>

                <!-- Overall Balance -->
                <td class="r mono bold" title={`${l.execDomsCount}/4 execution suites measured`}>
                  {fmtHv(qBal.score)}
                  {#if l.execDomsCount > 0 && l.execDomsCount < 4}
                    <span class="cov-sup muted">{l.execDomsCount}/4</span>
                  {/if}
                </td>
              </tr>
            {/each}
          </tbody>
        </table>
      </div>
      <div class="matrix-foot">
        Cell tint shows each measurement's <strong>0–100</strong> normalized score (darker green = closer to ideal); hover any cell for exact sub-details or flip to <strong>0–100 scores</strong>.
        <code>—</code> = unmeasured in that external corpus (fractional badge like <code>3/4</code> on <strong>Balance</strong> flags partial coverage);
        <code>*</code> = includes an <code>unsafe</code>/FFI Dynamic entry (toggle <strong>Strict safe</strong> in Filters).
        Change Locality is deferred until a standardized cross-language corpus exists.
      </div>
    </div>

    <!-- 8. Clean Footer Link Card to /status/numbers -->
    <div class="ledger-card">
      <div>
        <div class="kicker">SELF-RUN DISP DATA &amp; AUDITABLE RAW SNAPSHOTS</div>
        <div class="ledger-title">Every native x86-64 ELF64 timing vs <code>gcc -O3</code> C, kernel RSS, <code>.disp gz</code> size, and formal theorem lives on the Numbers ledger.</div>
      </div>
      <div class="ledger-links mono">
        <a href={`${base}/status/numbers/#disp-native-elf`}>Native x86-64 ELF64 ({nativeSummary?.totalCount ?? 12}) ⊞</a>
        <a href={`${base}/status/numbers/#disp-d5`}>Formal Proofs ({summary.selfRunCounts.dispD5Pilot}) ⊞</a>
        <a href={`${base}/status/numbers/#disp-internal`}>Runtime &amp; Evaluators ⊞</a>
        <a href={`${base}/status/numbers/#bounds-ref`}>Reference Bounds ⊞</a>
      </div>
    </div>
  {/if}
</section>

<style>
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .muted { color: var(--fg-muted); }
  .bold { font-weight: 600; }
  .r { text-align: right; }
  .ok { color: var(--ok); }
  .warn { color: var(--warn); }
  .info { color: var(--accent-2); }
  .kicker {
    font-family: var(--font-mono);
    font-size: 0.66rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
  }

  button {
    font: inherit;
    color: inherit;
    background: none;
    border: none;
    padding: 0;
    cursor: pointer;
  }

  /* 1. Compact Control Bar & Collapsible Guide */
  .control-bar {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.48rem 0.8rem;
    margin-bottom: 0.65rem;
  }
  .ctrl-row {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.45rem 1rem;
  }
  .ctrl-row-sub {
    margin-top: 0.42rem;
    padding-top: 0.42rem;
    border-top: 1px solid var(--border);
  }
  .ctrl-right {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.45rem 0.65rem;
    max-width: 100%;
    min-width: 0;
  }
  .sw-group { display: flex; flex-wrap: wrap; align-items: center; gap: 0.65rem; }
  .sw-btn {
    color: var(--fg-muted);
    border-bottom: 1.5px solid transparent;
    padding: 0.08rem 0;
    font-size: 0.78rem;
  }
  .sw-btn:hover { color: var(--fg); }
  .sw-btn.active { color: var(--fg); border-bottom-color: var(--accent); font-weight: 600; }

  .bm-picker {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.3rem 0.4rem;
    max-width: 100%;
    min-width: 0;
  }
  .bm-select {
    font-size: 0.74rem;
    padding: 0.18rem 0.4rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    color: var(--fg);
    max-width: 230px;
  }
  @media (max-width: 520px) {
    .bm-select { width: 100%; max-width: 100%; }
  }

  .guide-btn {
    font-size: 0.73rem;
    color: var(--accent-2);
    border-bottom: 1px dotted var(--accent-2);
    padding-bottom: 1px;
  }
  .guide-btn:hover { color: var(--accent); border-bottom-color: var(--accent); }

  .scope-inline,
  .inline-bm-bar {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.3rem;
  }
  .scope-chip {
    font-size: 0.69rem;
    padding: 0.12rem 0.42rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    color: var(--fg-muted);
  }
  .scope-chip:hover { color: var(--fg); border-color: var(--accent); }
  .scope-chip.active {
    background: var(--accent);
    border-color: var(--accent);
    color: #fff;
    font-weight: 600;
  }

  .dim-pills { display: inline-flex; flex-wrap: wrap; gap: 0.22rem; }
  .dim-pill {
    font-size: 0.64rem;
    padding: 0.06rem 0.34rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    color: var(--fg-muted);
  }
  .ext-chip {
    display: inline-flex;
    align-items: center;
    padding: 0.14rem 0.45rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    color: var(--accent-2);
    font-family: var(--font-mono);
    font-size: 0.69rem;
    text-decoration: none;
  }
  .ext-chip:hover { border-color: var(--accent); color: var(--accent); }
  .ext-chip.quiet { color: var(--fg-muted); }

  .filter-toggle {
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg-muted);
    padding: 0.14rem 0.48rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
  }
  .filter-toggle:hover, .filter-toggle.open { border-color: var(--accent); color: var(--fg); }

  .filter-drawer {
    margin-top: 0.5rem;
    padding-top: 0.5rem;
    border-top: 1px dashed var(--border-strong);
    display: flex;
    flex-direction: column;
    gap: 0.45rem;
  }
  .filter-group {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.5rem 0.85rem;
  }
  .sq-toggle {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    font-size: 0.75rem;
    color: var(--fg-muted);
  }
  .sq-toggle:hover, .sq-toggle.on { color: var(--fg); }
  .sq {
    width: 12px;
    height: 12px;
    flex-shrink: 0;
    border: 1px solid var(--border-strong);
    display: inline-flex;
    align-items: center;
    justify-content: center;
    font-size: 9px;
    line-height: 1;
  }
  .sq-toggle.on .sq { background: var(--accent); border-color: var(--accent); color: #fff; }

  .guide-box {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.85rem 1.15rem;
    padding: 0.75rem 0.95rem;
    margin-bottom: 0.7rem;
    border: 1px solid var(--border);
    border-left: 3px solid var(--accent-2);
    background: color-mix(in oklab, var(--g3) 5%, var(--bg-elev));
    font-size: 0.76rem;
    line-height: 1.48;
  }
  @media (max-width: 820px) { .guide-box { grid-template-columns: minmax(0, 1fr); } }
  .guide-box p { margin: 0.22rem 0 0; color: var(--fg-muted); }
  .guide-box a { color: var(--accent); }
  .map-list,
  .tier-legend {
    list-style: none;
    padding: 0;
    margin: 0.24rem 0 0;
    color: var(--fg-muted);
    display: flex;
    flex-direction: column;
    gap: 0.2rem;
  }
  .map-list strong { color: var(--fg); }

  /* 2. Front-and-Center Studio Grid */
  .studio-grid {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 304px;
    gap: 1rem;
    align-items: start;
    margin-bottom: 1.35rem;
  }
  @media (max-width: 920px) { .studio-grid { grid-template-columns: minmax(0, 1fr); } }

  .plot-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.65rem 0.85rem;
  }
  .plot-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: flex-start;
    gap: 0.4rem 0.75rem;
    margin-bottom: 0.3rem;
  }
  .plot-head-text { min-width: 0; flex: 1 1 280px; }
  .plot-title { font-size: 0.77rem; font-weight: 600; color: var(--fg); display: flex; align-items: center; flex-wrap: wrap; }
  .plot-hint { font-size: 0.73rem; color: var(--fg-muted); margin-top: 0.1rem; line-height: 1.35; }
  .plot-quick { display: inline-flex; flex-wrap: wrap; gap: 0.22rem; flex-shrink: 0; }
  .mini-btn {
    padding: 0.14rem 0.42rem;
    font-family: var(--font-mono);
    font-size: 0.68rem;
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg-muted);
  }
  .mini-btn:hover { color: var(--fg); border-color: var(--border-strong); }
  .mini-btn.active { color: var(--fg); border-color: var(--accent); font-weight: 600; }

  .plot-svg { display: block; width: 100%; height: auto; }
  .plot-3d { cursor: grab; touch-action: none; user-select: none; }
  .plot-3d.grabbing { cursor: grabbing; }
  .gridline { stroke: var(--border); stroke-dasharray: 3 4; }
  .cube-edge { stroke: var(--border-strong); stroke-width: 0.9; opacity: 0.55; }
  .ax-tick { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 9.5px; }
  .ax-title { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.2px; letter-spacing: 0.04em; }
  .ax-ideal { fill: var(--ok); font-family: var(--font-mono); font-size: 8.8px; font-weight: 600; letter-spacing: 0.04em; }
  .ax-zone { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 8.2px; letter-spacing: 0.04em; opacity: 0.78; pointer-events: none; }
  .pt-g { cursor: pointer; transition: opacity 0.12s; }
  .pt-lbl { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; pointer-events: none; paint-order: stroke; stroke: var(--bg-elev); stroke-width: 3.2px; stroke-linejoin: round; }
  .pt-lbl.bold { fill: var(--fg); font-weight: 600; }
  .pt-lbl.disp-lbl { fill: var(--ok); font-weight: 700; }

  /* Compact 1-Line Stat Ribbon right beneath the plot */
  .stat-ribbon {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.4rem 1rem;
    border-top: 1px solid var(--border-strong);
    margin-top: 0.45rem;
    padding-top: 0.45rem;
    font-size: 0.76rem;
  }
  .rib-item {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.35rem;
  }
  .rib-item strong { font-size: 0.86rem; }
  .inline-ev,
  .inline-ev-btn {
    font-family: var(--font-mono);
    font-size: 0.71rem;
    color: var(--accent);
    text-decoration: none;
    border-bottom: 1px dotted var(--accent);
  }
  .inline-ev:hover,
  .inline-ev-btn:hover { border-bottom-style: solid; }

  .compare-strip {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.7rem;
    border-top: 1px solid var(--border);
    margin-top: 0.45rem;
    padding-top: 0.45rem;
  }
  @media (max-width: 680px) { .compare-strip { grid-template-columns: minmax(0, 1fr); } }
  .compare-strip strong { display: block; font-size: 0.8rem; margin-top: 0.08rem; }
  .cmp-sub { font-size: 0.7rem; color: var(--fg-muted); margin-top: 0.1rem; }

  /* Reactive Ranking Sidebar */
  .rank-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.6rem 0.78rem;
    max-height: 558px;
    overflow-y: auto;
    contain: layout paint;
  }
  .rank-top {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.4rem;
    font-size: 0.78rem;
  }
  .rank-unit { font-size: 0.68rem; text-transform: uppercase; }
  .rank-why {
    font-size: 0.72rem;
    color: var(--fg-muted);
    line-height: 1.36;
    margin-top: 0.22rem;
  }
  .rank-sub {
    font-size: 0.68rem;
    padding-bottom: 0.4rem;
    margin-top: 0.18rem;
    margin-bottom: 0.18rem;
    border-bottom: 1px solid var(--border-strong);
  }
  .rank-row {
    display: grid;
    grid-template-columns: 20px 1fr auto;
    align-items: start;
    gap: 0.4rem;
    width: 100%;
    text-align: left;
    padding: 0.4rem 0.22rem 0.46rem;
    border-bottom: 1px solid var(--border);
    font-size: 0.77rem;
    position: relative;
    cursor: pointer;
  }
  .rank-row:hover, .rank-row.pinned { background: var(--bg-panel); }
  .rank-row.pinned { box-shadow: inset 2.5px 0 0 var(--accent); }
  .rank-mid { min-width: 0; }
  .rank-name {
    display: flex;
    align-items: center;
    gap: 0.28rem;
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .rank-subline { font-size: 0.68rem; margin-top: 0.06rem; }
  .rank-ev-line { margin-top: 0.1rem; }
  .rank-val { font-weight: 600; white-space: nowrap; }
  .disp-bold { font-weight: 600; color: var(--ok); }
  .fam-sq { display: inline-block; width: 7px; height: 7px; flex-shrink: 0; vertical-align: middle; margin-right: 2px; }
  .tmark { font-family: var(--font-mono); font-size: 0.62rem; color: var(--fg-faint); margin-left: 2px; }
  .tmark.t4 { color: var(--ok); font-weight: 600; }
  .rank-bar { position: absolute; left: 0; bottom: 0; height: 2px; opacity: 0.65; }

  /* 6 & 7. Breakdown & Measurement Scorecard */
  .sec-block { margin-top: 1.45rem; content-visibility: auto; contain-intrinsic-size: 560px; }
  .sec-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.5rem;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    letter-spacing: 0.05em;
    color: var(--fg-muted);
    border-bottom: 1px solid var(--border-strong);
    padding-bottom: 0.45rem;
    margin-bottom: 0.55rem;
  }
  .bd-head-left { display: inline-flex; flex-wrap: wrap; align-items: center; gap: 0.35rem; }
  .bd-dom-tabs { display: inline-flex; flex-wrap: wrap; gap: 0.65rem; }
  .sc-head-right { display: inline-flex; flex-wrap: wrap; align-items: center; gap: 0.65rem; }
  .mode-switch { display: inline-flex; gap: 0.22rem; }

  .qual-strip {
    display: grid;
    grid-template-columns: repeat(7, minmax(0, 1fr));
    gap: 0.4rem;
    margin-bottom: 0.65rem;
  }
  @media (max-width: 820px) { .qual-strip { grid-template-columns: repeat(4, minmax(0, 1fr)); } }
  @media (max-width: 520px) { .qual-strip { grid-template-columns: repeat(2, minmax(0, 1fr)); } }
  .qual-chip {
    display: flex;
    flex-direction: column;
    gap: 0.1rem;
    text-align: left;
    padding: 0.45rem 0.55rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    font-size: 0.72rem;
  }
  .qual-chip:hover { border-color: var(--border-strong); }
  .qual-chip.active { border-color: var(--accent); background: color-mix(in oklab, var(--accent) 6%, var(--bg-elev)); }
  .qual-chip strong { font-size: 0.85rem; }

  .bm-row-btn {
    color: var(--fg);
    border-bottom: 1px dotted var(--border-strong);
    text-align: left;
    white-space: nowrap;
  }
  .bm-row-btn:hover { color: var(--accent); border-bottom-color: var(--accent); }
  .suite-tag { font-size: 0.65rem; margin-left: 0.4rem; opacity: 0.8; white-space: nowrap; }
  .dims-cell { font-size: 0.71rem; }
  .breakdown-block table.data-tbl td,
  .breakdown-block table.data-tbl th { padding: 0.42rem 0.48rem; }

  .ev-cell { white-space: nowrap; }
  .ev-link {
    display: inline-block;
    color: var(--accent-2);
    text-decoration: none;
    font-size: 0.72rem;
  }
  .ev-link:hover { text-decoration: underline; }
  .ev-link.local { color: var(--ok); }
  .sub-ev { margin-left: 0.5rem; color: var(--fg-muted); }

  /* Tables */
  .tbl-wrap { overflow-x: auto; border: 1px solid var(--border); }
  table.data-tbl { width: 100%; border-collapse: collapse; font-size: 0.79rem; }
  table.data-tbl th {
    text-align: left;
    padding: 0.52rem 0.62rem;
    font-family: var(--font-mono);
    font-size: 0.68rem;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
    border-bottom: 1px solid var(--border-strong);
    white-space: nowrap;
    cursor: pointer;
  }
  table.data-tbl th.r { text-align: right; }
  table.data-tbl th:hover { color: var(--fg); }
  table.data-tbl td {
    padding: 0.46rem 0.62rem;
    border-bottom: 1px solid var(--border);
  }
  table.data-tbl tbody tr:last-child td { border-bottom: none; }
  table.data-tbl tbody tr:hover td { background: var(--bg-panel); }
  table.data-tbl tbody tr.disp-row td { background: color-mix(in oklab, var(--ok) 6%, transparent); }
  table.data-tbl tbody tr.sel-row td { box-shadow: inset 0 -1.5px 0 var(--accent); }
  .cell-jump { color: inherit; text-decoration: none; border-bottom: 1px dotted var(--ok); }
  .cell-jump:hover { color: var(--accent); border-bottom-color: var(--accent); }
  .audit-star { color: var(--warn); font-weight: 600; margin-left: 1px; }
  .cov-sup { font-size: 0.64rem; font-weight: 400; margin-left: 0.25rem; }
  .ideal-row td { border-top: 1px dashed var(--border-strong); }

  /* 5. Disp Native x86-64 Today strip */
  .native-today-card {
    margin-top: 1.1rem;
    padding: 0.72rem 0.9rem;
    border: 1px solid color-mix(in oklab, var(--ok) 45%, var(--border));
    background: color-mix(in oklab, var(--ok) 3.5%, var(--bg-elev));
  }
  .native-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.45rem 0.85rem;
    font-size: 0.75rem;
    padding-bottom: 0.55rem;
    border-bottom: 1px solid var(--border);
  }
  .native-head-left {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.35rem;
  }
  .native-head-actions {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.65rem;
    font-size: 0.72rem;
  }
  .native-metrics {
    display: grid;
    grid-template-columns: repeat(4, minmax(0, 1fr));
    gap: 0.75rem;
    padding-top: 0.55rem;
  }
  @media (max-width: 820px) { .native-metrics { grid-template-columns: repeat(2, minmax(0, 1fr)); } }
  @media (max-width: 480px) { .native-metrics { grid-template-columns: minmax(0, 1fr); } }
  .native-stat {
    display: flex;
    flex-direction: column;
    gap: 0.1rem;
    font-size: 0.71rem;
  }
  .native-stat strong { font-size: 0.94rem; }
  .native-tbl-wrap { margin-top: 0.7rem; background: var(--bg-elev); }
  .matrix-foot { margin-top: 0.5rem; font-size: 0.74rem; color: var(--fg-muted); line-height: 1.5; }
  td[data-heat='1'] { background: rgba(58, 157, 99, 0.05); }
  td[data-heat='2'] { background: rgba(58, 157, 99, 0.11); }
  td[data-heat='3'] { background: rgba(58, 157, 99, 0.17); }
  td[data-heat='4'] { background: rgba(58, 157, 99, 0.24); }

  /* 8. Bottom ledger footer card */
  .ledger-card {
    margin-top: 1.35rem;
    padding: 0.85rem 1rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.65rem 1rem;
  }
  .ledger-title { font-size: 0.84rem; margin-top: 0.15rem; color: var(--fg); }
  .ledger-links { display: flex; flex-wrap: wrap; gap: 0.6rem 0.95rem; font-size: 0.74rem; }
  .ledger-links a { color: var(--accent); text-decoration: none; border-bottom: 1px dotted var(--accent); }
  .ledger-links a:hover { border-bottom-style: solid; }
</style>
