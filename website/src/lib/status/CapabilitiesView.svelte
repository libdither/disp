<script lang="ts">
  import { onMount, tick } from 'svelte'
  import { pushState } from '$app/navigation'
  import { isInViewTransition } from '$lib/afterTransition'
  import rawSummary from '$lib/status/lang-hypervolume.json'
  import InfoTip from '$lib/status/InfoTip.svelte'
  import LangLogo from '$lib/status/LangLogo.svelte'
  import BenchmarkExplorer from '$lib/status/BenchmarkExplorer.svelte'
  import CodeModal, { type CodeModalTarget } from '$lib/status/CodeModal.svelte'
  import DispLedgerSection, { type LedgerTab } from '$lib/status/DispLedgerSection.svelte'
  import {
    TIER_EXPLAINERS,
    type BenchmarkTaskMeta,
    type BenchmarkVariantRow,
    type BenchmarkVariantsPayload,
    type DomainId,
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

  // Split below-the-fold hydration across two macrotasks during in-app transitions so no single LongTask spikes > 500 ms.
  let scorecardReady = $state(!isInViewTransition())
  $effect(() => {
    if (!belowFoldReady) {
      scorecardReady = false
      return
    }
    if (scorecardReady) return
    const id = setTimeout(() => {
      scorecardReady = true
    }, 0)
    return () => clearTimeout(id)
  })
  const showScorecard = $derived(belowFoldReady && scorecardReady)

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
  let codeModalTarget = $state<CodeModalTarget | null>(null)
  let openLedgerTab = $state<LedgerTab | null>(null)
  let plotPanelEl = $state<HTMLDivElement | null>(null)

  async function openLedger(tab: LedgerTab) {
    openLedgerTab = tab
    await tick()
    if (typeof document !== 'undefined') {
      document.getElementById('disp-ledger')?.scrollIntoView({ behavior: 'smooth', block: 'start' })
    }
  }

  function scrollToPlot() {
    plotPanelEl?.scrollIntoView({ behavior: 'smooth', block: 'start' })
  }

  // Lazy-loaded full per-benchmark variants (zero parse cost on initial /status load)
  let variantsByBm = $state<Record<string, BenchmarkVariantRow[]> | null>(null)
  let variantsLoading = $state(false)

  async function ensureVariantsLoaded() {
    if (variantsByBm || variantsLoading) return
    variantsLoading = true
    try {
      const mod = (await import('$lib/status/benchmark-variants.json')) as { default: BenchmarkVariantsPayload }
      variantsByBm = mod.default.byBenchmark
    } finally {
      variantsLoading = false
    }
  }

  $effect(() => {
    if (activeBenchmarkId) {
      void ensureVariantsLoaded()
    }
  })

  const activeVariants = $derived<BenchmarkVariantRow[] | null>(
    activeBenchmarkId && variantsByBm ? (variantsByBm[activeBenchmarkId] ?? []) : null,
  )

  // ── Filter & View State ────────────────────────────────────────────────────
  let minTier = $state<0 | 1 | 2 | 3 | 4>(0)
  let strictSafe = $state(false)
  let showIdeal = $state(false)
  let covMin3 = $state(false)
  let showTopOnly = $state(false)
  let chartDim = $state<'2d' | '3d'>('2d')
  let frontier2d = $state<FrontierPlotId>('overall')

  const VALID_QUALITIES = new Set<QualityId>(['balance', 'speed', 'memory', 'conciseness', 'startup', 'web', 'trust'])
  const VALID_PLOTS = new Set<FrontierPlotId>(['overall', 'speed-all', 'd1-ss', 'd1-sm', 'd3-sm', 'd2-web', 'd4-start', 'd5-ver'])

  let urlReady = $state(false)

  function applySearchParams(sp: URLSearchParams) {
    const qParam = sp.get('m') as QualityId | null
    const nextQ: QualityId = qParam && VALID_QUALITIES.has(qParam) ? qParam : 'balance'
    const nextScope = sp.get('s') || 'all'
    const bmParam = sp.get('bm') || ''
    const nextBm = bmParam && benchmarkById.has(bmParam) ? bmParam : ''
    const plotParam = sp.get('plot')

    activeQuality = nextQ
    activeScopeId = nextScope
    activeBenchmarkId = nextBm
    if (nextBm) void ensureVariantsLoaded()

    if (plotParam === '3d' && !nextBm) {
      chartDim = '3d'
    } else if (plotParam && VALID_PLOTS.has(plotParam as FrontierPlotId)) {
      chartDim = '2d'
      frontier2d = plotParam as FrontierPlotId
    } else {
      chartDim = '2d'
      if (nextBm) {
        const bm = benchmarkById.get(nextBm)!
        frontier2d = bm.domain === 'd1' ? 'd1-ss' : bm.domain === 'd2' ? 'd2-web' : bm.domain === 'd4' ? 'd4-start' : bm.domain === 'd5' ? 'd5-ver' : 'd1-sm'
      } else {
        frontier2d = plotForQualityScope(nextQ, nextScope)
      }
    }
  }

  function plotForQualityScope(q: QualityId, scopeId: string): FrontierPlotId {
    if (q === 'speed') {
      if (scopeId === 'd1') return 'd1-ss'
      if (scopeId === 'd3') return 'd3-sm'
      return 'speed-all'
    }
    if (q === 'memory') {
      if (scopeId === 'd1') return 'd1-sm'
      if (scopeId === 'd3') return 'd3-sm'
      if (scopeId === 'd4') return 'd4-start'
      return 'speed-all'
    }
    return qualityById.get(q)?.defaultPlot ?? 'overall'
  }

  function pushUrlState() {
    if (!urlReady || typeof window === 'undefined') return
    const url = new URL(window.location.href)
    const sp = url.searchParams
    if (activeQuality !== 'balance') sp.set('m', activeQuality)
    else sp.delete('m')
    if (activeScopeId !== 'all') sp.set('s', activeScopeId)
    else sp.delete('s')
    if (activeBenchmarkId) sp.set('bm', activeBenchmarkId)
    else sp.delete('bm')

    const defPlot = activeBenchmarkId
      ? (() => {
          const bm = benchmarkById.get(activeBenchmarkId)
          return bm?.domain === 'd1' ? 'd1-ss' : bm?.domain === 'd2' ? 'd2-web' : bm?.domain === 'd4' ? 'd4-start' : bm?.domain === 'd5' ? 'd5-ver' : 'd1-sm'
        })()
      : plotForQualityScope(activeQuality, activeScopeId)

    if (chartDim === '3d') sp.set('plot', '3d')
    else if (frontier2d !== defPlot) sp.set('plot', frontier2d)
    else sp.delete('plot')

    const next = `${url.pathname}${sp.toString() ? `?${sp.toString()}` : ''}${url.hash}`
    const cur = `${window.location.pathname}${window.location.search}${window.location.hash}`
    if (next !== cur) {
      pushState(next, {})
    }
  }

  onMount(() => {
    applySearchParams(new URLSearchParams(window.location.search))
    const hash = window.location.hash
    if (hash === '#disp-native-elf' || hash === '#disp-d4' || hash === '#disp-ledger' || hash.startsWith('#cell=disp-d1') || hash.startsWith('#cell=disp-d4')) {
      openLedgerTab = 'elf'
    } else if (hash === '#disp-d5' || hash.startsWith('#cell=disp-d5')) {
      openLedgerTab = 'proofs'
    } else if (hash === '#disp-internal') {
      openLedgerTab = 'runtime'
    } else if (hash === '#bounds-ref') {
      openLedgerTab = 'bounds'
    }
    urlReady = true
    const onPop = () => {
      applySearchParams(new URLSearchParams(window.location.search))
    }
    window.addEventListener('popstate', onPop)
    return () => {
      window.removeEventListener('popstate', onPop)
      if (plotAnimRaf) cancelAnimationFrame(plotAnimRaf)
    }
  })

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
  let hoveredLangId = $state<string | null>(null)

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
    frontier2d = plotForQualityScope(q, 'all')
    pushUrlState()
  }

  function pickSubView(scopeId: string, plot: FrontierPlotId) {
    activeScopeId = scopeId
    activeBenchmarkId = ''
    chartDim = '2d'
    frontier2d = plot
    pushUrlState()
  }

  function pickBenchmark(id: string) {
    activeBenchmarkId = id
    chartDim = '2d'
    if (id) void ensureVariantsLoaded()
    const bm = benchmarkById.get(id)
    if (bm) {
      if (bm.domain === 'd1') frontier2d = frontier2d === 'd1-sm' ? 'd1-sm' : 'd1-ss'
      else if (bm.domain === 'd2') frontier2d = 'd2-web'
      else if (bm.domain === 'd4') frontier2d = 'd4-start'
      else if (bm.domain === 'd5') frontier2d = 'd5-ver'
      else frontier2d = 'd1-sm'
    } else {
      frontier2d = plotForQualityScope(activeQuality, activeScopeId)
    }
    pushUrlState()
  }

  function selectPlot(p: FrontierPlotId | '3d') {
    if (p === '3d') {
      chartDim = chartDim === '3d' ? '2d' : '3d'
    } else {
      chartDim = '2d'
      frontier2d = p
    }
    pushUrlState()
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

  // Direct jump to the integrated Disp self-run ledger below
  const dispNumbersJump = $derived.by((): { tab: LedgerTab; label: string } => {
    if (activeBenchmark) {
      if (activeBenchmark.domain === 'd5') return { tab: 'proofs', label: '12 proofs ⊞' }
      return { tab: 'elf', label: `${nativeSummary?.totalCount ?? 12} ELF64 ⊞` }
    }
    if (activeQuality === 'startup') return { tab: 'elf', label: 'ELF64 ⊞' }
    if (activeQuality === 'trust') return { tab: 'proofs', label: '12 proofs ⊞' }
    return { tab: 'elf', label: `${nativeSummary?.totalCount ?? 12} ELF64 ⊞` }
  })

  const dispRibbonMetric = $derived.by(() => {
    if (!dispTodayRow) return null
    const dh = formatLensHeadline(dispTodayRow)
    if (dh.primary !== '—') return { primary: dh.primary, isOk: true, note: '' }
    return { primary: 'unmeasured', isOk: false, note: '' }
  })

  // ── 2D Multi-Curve Frontier Geometry (SVG 660 × 340) ──────────────────────
  const W2 = 660
  const H2 = 340
  const PAD2 = { l: 58, r: 24, t: 22, b: 40 }

  function paretoMinPts(pts: [number, number][]): [number, number][] {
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

  function paretoMinXMaxYPts(pts: [number, number][]): [number, number][] {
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

  function niceLogTicks(min: number, max: number): number[] {
    const lo = Math.max(1e-6, min)
    const hi = Math.max(lo * 1.5, max)
    const e0 = Math.floor(Math.log10(lo))
    const e1 = Math.ceil(Math.log10(hi))
    const out: number[] = []
    for (let e = e0; e <= e1; e++) {
      const base10 = Math.pow(10, e)
      for (const m of [1, 2, 5]) {
        const v = +(m * base10).toPrecision(2)
        if (v >= lo * 1.01 && v <= hi * 0.99) out.push(v)
      }
    }
    if (out.length <= 6) return out
    const step = Math.ceil(out.length / 6)
    return out.filter((_, i) => i % step === 0)
  }

  // Per-benchmark raw curves (computed whenever a single benchmark is selected)
  const singleBmData = $derived.by(() => {
    const bm = activeBenchmark
    if (!bm || bm.domain === 'd5') return null

    const mode: 'd1-ss' | 'd1-sm' | 'd2-web' | 'd3-sm' | 'd4-start' =
      bm.domain === 'd1'
        ? frontier2d === 'd1-sm'
          ? 'd1-sm'
          : 'd1-ss'
        : bm.domain === 'd2'
          ? 'd2-web'
          : bm.domain === 'd4'
            ? 'd4-start'
            : 'd3-sm'

    const visibleSet = new Map(visibleLangs.map(l => [l.id, l]))
    const rawByLang = new Map<string, [number, number][]>()

    if (activeVariants && activeVariants.length > 0) {
      for (const v of activeVariants) {
        if (!visibleSet.has(v.langId)) continue
        if (strictSafe && v.safe === false) continue
        let pt: [number, number] | null = null
        if (mode === 'd1-ss' && v.gzBytes != null && v.elapsedSec != null) pt = [v.gzBytes, v.elapsedSec]
        else if (mode === 'd1-sm' && v.memMb != null && v.elapsedSec != null) pt = [Math.max(0.5, v.memMb), v.elapsedSec]
        else if (mode === 'd2-web' && v.latMaxMs != null && v.rps != null) pt = [Math.max(0.2, v.latMaxMs), v.rps]
        else if ((mode === 'd3-sm' || mode === 'd4-start') && v.memMb != null && v.timeMs != null) {
          pt = [Math.max(0.2, v.memMb), Math.max(0.2, v.timeMs)]
        }
        if (!pt) continue
        const arr = rawByLang.get(v.langId) ?? []
        arr.push(pt)
        rawByLang.set(v.langId, arr)
      }
    }

    // Immediate fallback from `effTask` (also supplies `disp-ideal` when `showIdeal` is enabled)
    for (const l of visibleLangs) {
      if (rawByLang.has(l.id)) continue
      const te = effTask(l, bm.id)
      if (!te || te.primaryVal == null) continue
      let pt: [number, number] | null = null
      if (mode === 'd1-ss' && te.gzBytes != null) pt = [te.gzBytes, te.primaryVal]
      else if (mode === 'd1-sm' && te.memMb != null) pt = [Math.max(0.5, te.memMb), te.primaryVal]
      else if (mode === 'd2-web' && te.latMaxMs != null) pt = [Math.max(0.2, te.latMaxMs), te.primaryVal]
      else if ((mode === 'd3-sm' || mode === 'd4-start') && te.memMb != null) pt = [Math.max(0.2, te.memMb), Math.max(0.2, te.primaryVal)]
      if (pt) rawByLang.set(l.id, [pt])
    }

    const curves = new Map<string, [number, number][]>()
    let minX = Infinity
    let maxX = -Infinity
    let minY = Infinity
    let maxY = -Infinity

    for (const [lid, pts] of rawByLang.entries()) {
      const frontier = mode === 'd2-web' ? paretoMinXMaxYPts(pts) : paretoMinPts(pts)
      if (frontier.length === 0) continue
      curves.set(lid, frontier)
      for (const [x, y] of frontier) {
        if (x < minX) minX = x
        if (x > maxX) maxX = x
        if (y < minY) minY = y
        if (y > maxY) maxY = y
      }
    }

    if (!Number.isFinite(minX)) return null
    return {
      mode,
      curves,
      xMin: Math.max(0.2, minX * 0.8),
      xMax: maxX * 1.25,
      yMin: Math.max(0.05, minY * 0.8),
      yMax: maxY * 1.35,
    }
  })

  const f2Meta = $derived.by(() => {
    const bm = activeBenchmark
    const sb = singleBmData
    if (bm && sb) {
      const xTicks = niceLogTicks(sb.xMin, sb.xMax)
      const yTicks = niceLogTicks(sb.yMin, sb.yMax)
      const fmtSecAxis = (v: number) => (v < 1 ? `${v.toFixed(2)}s` : v < 10 ? `${v.toFixed(1)}s` : `${Math.round(v)}s`)
      const fmtMsAxis = (v: number) => (v < 1 ? `${v.toFixed(1)}ms` : v < 1000 ? `${Math.round(v)}ms` : `${(v / 1000).toFixed(1)}s`)
      const fmtMbAxis = (v: number) => (v < 10 ? `${v.toFixed(1)}MB` : `${Math.round(v)}MB`)
      const fmtRpsAxis = (v: number) => (v >= 1_000_000 ? `${(v / 1_000_000).toFixed(1)}M` : `${Math.round(v / 1000)}k`)
      const varCountNote = activeVariants ? `${activeVariants.length} variants across ${sb.curves.size} languages` : `${sb.curves.size} languages`

      if (sb.mode === 'd1-ss') {
        return {
          title: `${bm.name} · Wall Time vs. Code Size`,
          why: `${bm.summary} Each line connects a language’s shortest-to-fastest passing variants (${varCountNote}).`,
          xLabel: 'GZIPPED CODE SIZE (B, LOG · SHORTER LEFT) →',
          yLabel: 'WALL TIME (S, LOG · FASTER UP) →',
          idealText: '↖ FASTER + SHORTER CODE',
          trNote: 'FAST, VERBOSE ↗',
          blNote: '↙ SHORT, SLOWER',
          brNote: varCountNote,
          xMin: sb.xMin,
          xMax: sb.xMax,
          yMin: sb.yMin,
          yMax: sb.yMax,
          xTicks,
          yTicks,
          invertY: false,
          fmtX: (v: number) => `${Math.round(v)}B`,
          fmtY: fmtSecAxis,
        }
      }
      if (sb.mode === 'd1-sm') {
        return {
          title: `${bm.name} · Wall Time vs. Peak RAM`,
          why: `${bm.summary} Pareto frontier from leanest RAM to fastest time per language (${varCountNote}).`,
          xLabel: 'PEAK RAM (MB, LOG · LEANER LEFT) →',
          yLabel: 'WALL TIME (S, LOG · FASTER UP) →',
          idealText: '↖ FASTER + LEANER RAM',
          trNote: 'FAST, RAM-HEAVY ↗',
          blNote: '↙ LEAN RAM, SLOWER',
          brNote: varCountNote,
          xMin: sb.xMin,
          xMax: sb.xMax,
          yMin: sb.yMin,
          yMax: sb.yMax,
          xTicks,
          yTicks,
          invertY: false,
          fmtX: fmtMbAxis,
          fmtY: fmtSecAxis,
        }
      }
      if (sb.mode === 'd2-web') {
        return {
          title: `${bm.name} · Throughput vs. Max Tail Latency`,
          why: `${bm.summary} Realistic frameworks only (${varCountNote}).`,
          xLabel: 'MAX TAIL LATENCY (MS, LOG · TIGHTER LEFT) →',
          yLabel: 'THROUGHPUT (REQ/S, LOG · HIGHER UP) →',
          idealText: '↖ HIGH RPS + TIGHT TAIL',
          trNote: 'HIGH RPS, TAIL SPIKES ↗',
          blNote: '',
          brNote: varCountNote,
          xMin: sb.xMin,
          xMax: sb.xMax,
          yMin: sb.yMin,
          yMax: sb.yMax,
          xTicks,
          yTicks,
          invertY: true,
          fmtX: (v: number) => `${v < 10 ? v.toFixed(1) : Math.round(v)}ms`,
          fmtY: fmtRpsAxis,
        }
      }
      return {
        title: `${bm.name} · ${sb.mode === 'd4-start' ? 'Cold Startup vs. Idle RAM' : 'Wall Time vs. Peak RAM'}`,
        why: `${bm.summary} (${varCountNote}).`,
        xLabel: sb.mode === 'd4-start' ? 'IDLE RSS RAM (MB, LOG · LEANER LEFT) →' : 'PEAK RAM (MB, LOG · LEANER LEFT) →',
        yLabel: sb.mode === 'd4-start' ? 'COLD STARTUP (MS, LOG · FASTER UP) →' : 'WALL TIME (MS, LOG · FASTER UP) →',
        idealText: sb.mode === 'd4-start' ? '↖ INSTANT START + TINY RAM' : '↖ FASTER + LEANER RAM',
        trNote: 'FAST, HIGHER RAM ↗',
        blNote: '↙ LEAN RAM, SLOWER',
        brNote: varCountNote,
        xMin: sb.xMin,
        xMax: sb.xMax,
        yMin: sb.yMin,
        yMax: sb.yMax,
        xTicks,
        yTicks,
        invertY: false,
        fmtX: fmtMbAxis,
        fmtY: fmtMsAxis,
      }
    }

    if (frontier2d === 'overall') {
      return {
        title: 'Overall Balance vs. Compute Speed · All Measured Languages',
        why: 'Every execution language plotted together (Nim, Zig, Crystal, Rust, C, Go, Python, Disp).',
        xLabel: 'COMPUTE SLOWDOWN VS FASTEST (×, LOG · FASTER LEFT) →',
        yLabel: 'OVERALL BALANCE SCORE (0–100, HIGHER UP) →',
        idealText: '↖ FAST + HIGH OVERALL BALANCE',
        trNote: 'HIGH BALANCE, SLOWER COMPUTE ↗',
        blNote: '↙ FAST, LOWER BALANCE',
        brNote: 'Numeric + Web + Dynamic + Startup',
        xMin: 0.9,
        xMax: 120,
        yMin: 25,
        yMax: 100,
        xTicks: [1, 2, 5, 10, 30, 100],
        yTicks: [30, 50, 70, 85, 100],
        invertY: true,
        linearY: true,
        fmtX: (v: number) => `${v}×`,
        fmtY: (v: number) => `${v}`,
      }
    }
    if (frontier2d === 'speed-all') {
      return {
        title:
          activeQuality === 'memory'
            ? 'Working-Set RAM vs. Speed · All Suites'
            : 'Speed vs. Memory · All Compute (14)',
        why: 'Geometric mean slowdown vs. working-set RAM across Numeric + Dynamic tasks (Nim, Zig, Crystal, Rust, C, Disp).',
        xLabel: 'WORKING-SET RAM (MB, LOG · LEANER LEFT) →',
        yLabel: 'SLOWDOWN VS FASTEST (×, LOG · FASTER UP) →',
        idealText: '↖ FASTEST + LEANEST RAM',
        trNote: 'FAST, RAM-HEAVY ↗',
        blNote: '↙ LEAN RAM, SLOWER',
        brNote: '10 Numeric + 4 Dynamic tasks',
        xMin: 12,
        xMax: 500,
        yMin: 0.9,
        yMax: 140,
        xTicks: [15, 30, 60, 120, 250, 500],
        yTicks: [1, 2, 5, 10, 30, 100],
        invertY: false,
        linearY: false,
        fmtX: (v: number) => `${v}MB`,
        fmtY: (v: number) => `${v}×`,
      }
    }
    if (frontier2d === 'd3-sm') {
      return {
        title: 'Dynamic & Parsing · Speed vs. Memory (4 PLB tasks)',
        why: 'Pointer-heavy allocator, coroutine, and parser workloads (LRU, Merkle trees, Coroutine sieve, JSON) — includes Nim, Zig, Crystal, Rust, Go.',
        xLabel: 'WORKING-SET RAM (MB, LOG · LEANER LEFT) →',
        yLabel: 'SLOWDOWN VS FASTEST (×, LOG · FASTER UP) →',
        idealText: '↖ FAST DYNAMIC + LEAN RAM',
        trNote: 'FAST, RAM-HEAVY ↗',
        blNote: '↙ LEAN RAM, SLOWER',
        brNote: '4 PLB 2025 benchmarks',
        xMin: 8,
        xMax: 500,
        yMin: 0.9,
        yMax: 120,
        xTicks: [10, 20, 40, 80, 160, 320],
        yTicks: [1, 2, 5, 10, 30, 100],
        invertY: false,
        linearY: false,
        fmtX: (v: number) => `${v}MB`,
        fmtY: (v: number) => `${v}×`,
      }
    }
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
    if (frontier2d === 'd4-start') {
      return {
        title: 'Cold Startup vs. Idle RAM · Hello World',
        why: 'CLI tools and compiler passes should boot in ~1 ms without hauling a 30–100 MB VM.',
        xLabel: 'IDLE RSS RAM (MB, LOG · LEANER LEFT) →',
        yLabel: 'COLD STARTUP (MS, LOG · FASTER UP) →',
        idealText: '↖ INSTANT BOOT + TINY IDLE RAM',
        trNote: 'FAST BOOT, LARGER RSS ↗',
        blNote: '',
        brNote: 'SLOW VM BOOT + HEAVY RAM ↘',
        xMin: 0.25,
        xMax: 220,
        yMin: 0.45,
        yMax: 450,
        xTicks: [0.5, 1, 2, 5, 15, 50, 150],
        yTicks: [0.5, 1, 2, 5, 15, 50, 200],
        invertY: false,
        fmtX: (v: number) => (v < 1 ? `${v}MB` : `${v}MB`),
        fmtY: (v: number) => `${v}ms`,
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
    const isLinear = (!activeBenchmark && (frontier2d === 'overall' || frontier2d === 'd5-ver')) || (activeBenchmark?.domain === 'd5')
    if (isLinear) {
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

  const KEY_CURVES = new Set(['disp-today', 'disp-ideal', 'nim', 'zig', 'crystal', 'c', 'rust', 'go', 'csharp', 'java', 'ocaml', 'haskell', 'julia', 'python', 'ruby', 'javascript', 'typescript'])

  const curves2d = $derived.by<Curve2D[]>(() => {
    const bm = activeBenchmark
    const sb = singleBmData
    if (bm && sb) {
      const out: Curve2D[] = []
      for (const l of visibleLangs) {
        const rawPts = sb.curves.get(l.id)
        if (!rawPts || rawPts.length === 0) continue
        const te = effTask(l, bm.id)
        const isKey = l.isDisp || KEY_CURVES.has(l.id) || pinnedLang?.id === l.id || hoveredLang?.id === l.id
        if (showTopOnly && !isKey) continue
        out.push({
          lang: l,
          pts: rawPts.map(([rx, ry]) => ({ x: sx2(rx), y: sy2(ry), rawX: rx, rawY: ry })),
          isKey,
          score: te?.hv ?? null,
        })
      }
      return out.sort((a, b) => {
        const pa = a.lang.id === pinnedLang?.id ? 4 : a.lang.id === hoveredLang?.id ? 3 : a.lang.isDisp ? 2 : a.isKey ? 1 : 0
        const pb = b.lang.id === pinnedLang?.id ? 4 : b.lang.id === hoveredLang?.id ? 3 : b.lang.isDisp ? 2 : b.isKey ? 1 : 0
        return pa - pb
      })
    }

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
      if (frontier2d === 'overall') {
        const bal = effExec(l)
        const spd = effQuality(l, 'speed').rawValue
        if (bal != null && spd != null) {
          rawPts = [[Math.max(0.95, spd), bal]]
          score = bal
        }
      } else if (frontier2d === 'speed-all') {
        const spd = effQuality(l, 'speed').rawValue
        const mem = effQuality(l, 'memory').rawValue
        if (spd != null && mem != null) {
          rawPts = [[Math.max(12, mem), Math.max(0.95, spd)]]
          score = effQuality(l, 'speed').score
        }
      } else if (frontier2d === 'd3-sm') {
        const d3 = effD3(l)
        const spd = scopedQuality(l, 'speed', 'd3').rawValue
        if (d3 && d3.geoMemMb != null && spd != null) {
          rawPts = [[Math.max(8, d3.geoMemMb), Math.max(0.95, spd)]]
          score = d3.hv
        }
      } else if (frontier2d === 'd1-ss' && l.d1) {
        rawPts = l.d1.frontierSS
        score = l.d1.hv
      } else if (frontier2d === 'd1-sm' && l.d1) {
        rawPts = l.d1.frontierSM
        score = l.d1.hv
      } else if (frontier2d === 'd4-start' && l.d4) {
        rawPts = [[Math.max(0.25, l.d4.minRamMb), Math.max(0.45, l.d4.startupMs)]]
        score = l.d4.hv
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

  const plottedLangIds = $derived(new Set(curves2d.map(c => c.lang.id)))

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

  // ── Smooth 2D SVG Graph Interpolation (morph curves, points & labels on view switch) ──
  interface AnimPoint {
    x: number
    y: number
  }
  interface AnimCurve {
    lang: HvLangRow
    pts: AnimPoint[]
    isKey: boolean
    score: number | null
    alpha: number
    exiting?: boolean
  }
  interface AnimLabel {
    lang: HvLangRow
    x: number
    y: number
    anchor: 'start' | 'end'
    score: number | null
    isKey: boolean
    alpha: number
  }

  let animCurves = $state<AnimCurve[] | null>(null)
  let animLabels = $state<AnimLabel[] | null>(null)
  let plotAnimRaf = 0
  let prevPlotGeomKey = ''
  let prevSnapCurves: AnimCurve[] = []
  let prevSnapLabels: AnimLabel[] = []

  function resamplePts(pts: AnimPoint[], count: number): AnimPoint[] {
    if (pts.length === count) return pts
    if (pts.length <= 1 || count <= 1) {
      const p = pts[0] ?? { x: PAD2.l, y: H2 - PAD2.b }
      return Array.from({ length: Math.max(1, count) }, () => ({ x: p.x, y: p.y }))
    }
    const out: AnimPoint[] = []
    const maxSeg = pts.length - 1
    for (let i = 0; i < count; i++) {
      const pos = (i / (count - 1)) * maxSeg
      const idx = Math.min(maxSeg - 1, Math.floor(pos))
      const frac = pos - idx
      const a = pts[idx]!
      const b = pts[idx + 1]!
      out.push({ x: a.x + (b.x - a.x) * frac, y: a.y + (b.y - a.y) * frac })
    }
    return out
  }

  $effect(() => {
    if (!belowFoldReady) return
    const dim = chartDim
    const cur = curves2d
    const lbls = labelOffsets2d
    const targetCurves: AnimCurve[] = cur.map(c => ({
      lang: c.lang,
      pts: c.pts.map(p => ({ x: p.x, y: p.y })),
      isKey: c.isKey,
      score: c.score,
      alpha: 1,
    }))
    const targetLabels: AnimLabel[] = cur
      .filter(c => lbls.has(c.lang.id))
      .map(c => {
        const lo = lbls.get(c.lang.id)!
        return {
          lang: c.lang,
          x: lo.x + lo.dx,
          y: lo.y + lo.dy,
          anchor: lo.anchor,
          score: c.score,
          isKey: c.isKey,
          alpha: 1,
        }
      })

    const geomKey = cur
      .map(c => `${c.lang.id}:${c.pts.map(p => `${p.x.toFixed(1)},${p.y.toFixed(1)}`).join(';')}`)
      .sort()
      .join('|')

    const reducedMotion =
      typeof window === 'undefined' ||
      window.matchMedia?.('(prefers-reduced-motion: reduce)').matches

    if (!prevPlotGeomKey || dim !== '2d' || reducedMotion) {
      if (plotAnimRaf) {
        cancelAnimationFrame(plotAnimRaf)
        plotAnimRaf = 0
      }
      prevPlotGeomKey = geomKey
      prevSnapCurves = targetCurves
      prevSnapLabels = targetLabels
      animCurves = null
      animLabels = null
      return
    }

    if (geomKey === prevPlotGeomKey) {
      if (!plotAnimRaf) {
        prevSnapCurves = targetCurves
        prevSnapLabels = targetLabels
      }
      return
    }

    if (plotAnimRaf) {
      cancelAnimationFrame(plotAnimRaf)
      plotAnimRaf = 0
    }

    const startCurveMap = new Map(prevSnapCurves.map(c => [c.lang.id, c]))
    const startLabelMap = new Map(prevSnapLabels.map(l => [l.lang.id, l]))
    const targetIds = new Set(targetCurves.map(c => c.lang.id))
    const targetLabelIds = new Set(targetLabels.map(l => l.lang.id))
    prevPlotGeomKey = geomKey

    interface CurveTrack {
      lang: HvLangRow
      fromPts: AnimPoint[]
      toPts: AnimPoint[]
      fromAlpha: number
      toAlpha: number
      isKey: boolean
      score: number | null
      exiting?: boolean
    }
    interface LabelTrack {
      lang: HvLangRow
      fromX: number
      fromY: number
      toX: number
      toY: number
      anchor: 'start' | 'end'
      fromAlpha: number
      toAlpha: number
      isKey: boolean
      score: number | null
    }

    const curveTracks: CurveTrack[] = []
    for (const sc of prevSnapCurves) {
      if (!targetIds.has(sc.lang.id) && sc.alpha > 0.02) {
        curveTracks.push({
          lang: sc.lang,
          fromPts: sc.pts,
          toPts: sc.pts,
          fromAlpha: sc.alpha,
          toAlpha: 0,
          isKey: sc.isKey,
          score: sc.score,
          exiting: true,
        })
      }
    }
    for (const tc of targetCurves) {
      const sc = startCurveMap.get(tc.lang.id)
      if (sc) {
        const n = Math.max(sc.pts.length, tc.pts.length)
        curveTracks.push({
          lang: tc.lang,
          fromPts: resamplePts(sc.pts, n),
          toPts: resamplePts(tc.pts, n),
          fromAlpha: sc.alpha,
          toAlpha: 1,
          isKey: tc.isKey,
          score: tc.score,
        })
      } else {
        curveTracks.push({
          lang: tc.lang,
          fromPts: tc.pts,
          toPts: tc.pts,
          fromAlpha: 0,
          toAlpha: 1,
          isKey: tc.isKey,
          score: tc.score,
        })
      }
    }

    const labelTracks: LabelTrack[] = []
    for (const sl of prevSnapLabels) {
      if (!targetLabelIds.has(sl.lang.id) && sl.alpha > 0.02) {
        labelTracks.push({
          lang: sl.lang,
          fromX: sl.x,
          fromY: sl.y,
          toX: sl.x,
          toY: sl.y,
          anchor: sl.anchor,
          fromAlpha: sl.alpha,
          toAlpha: 0,
          isKey: sl.isKey,
          score: sl.score,
        })
      }
    }
    for (const tl of targetLabels) {
      const sl = startLabelMap.get(tl.lang.id)
      if (sl) {
        labelTracks.push({
          lang: tl.lang,
          fromX: sl.x,
          fromY: sl.y,
          toX: tl.x,
          toY: tl.y,
          anchor: tl.anchor,
          fromAlpha: sl.alpha,
          toAlpha: 1,
          isKey: tl.isKey,
          score: tl.score,
        })
      } else {
        labelTracks.push({
          lang: tl.lang,
          fromX: tl.x,
          fromY: tl.y,
          toX: tl.x,
          toY: tl.y,
          anchor: tl.anchor,
          fromAlpha: 0,
          toAlpha: 1,
          isKey: tl.isKey,
          score: tl.score,
        })
      }
    }

    const DURATION = 340
    const startTs = performance.now()
    const step = (now: number) => {
      const rawT = Math.min(1, (now - startTs) / DURATION)
      const e = 1 - Math.pow(1 - rawT, 3)

      if (rawT >= 1) {
        plotAnimRaf = 0
        prevSnapCurves = targetCurves
        prevSnapLabels = targetLabels
        animCurves = null
        animLabels = null
        return
      }

      const frameCurves: AnimCurve[] = curveTracks.map(tr => ({
        lang: tr.lang,
        pts: tr.fromPts.map((fp, i) => {
          const tp = tr.toPts[i]!
          return { x: fp.x + (tp.x - fp.x) * e, y: fp.y + (tp.y - fp.y) * e }
        }),
        isKey: tr.isKey,
        score: tr.score,
        alpha: tr.fromAlpha + (tr.toAlpha - tr.fromAlpha) * e,
        exiting: tr.exiting,
      }))
      const frameLabels: AnimLabel[] = labelTracks.map(tr => ({
        lang: tr.lang,
        x: tr.fromX + (tr.toX - tr.fromX) * e,
        y: tr.fromY + (tr.toY - tr.fromY) * e,
        anchor: tr.anchor,
        score: tr.score,
        isKey: tr.isKey,
        alpha: tr.fromAlpha + (tr.toAlpha - tr.fromAlpha) * e,
      }))
      prevSnapCurves = frameCurves
      prevSnapLabels = frameLabels
      animCurves = frameCurves
      animLabels = frameLabels
      plotAnimRaf = requestAnimationFrame(step)
    }
    plotAnimRaf = requestAnimationFrame(step)
  })

  const displayCurves2d = $derived<AnimCurve[]>(
    animCurves ??
      curves2d.map(c => ({
        lang: c.lang,
        pts: c.pts,
        isKey: c.isKey,
        score: c.score,
        alpha: 1,
      })),
  )

  const displayLabels2d = $derived<AnimLabel[]>(
    animLabels ??
      curves2d
        .filter(c => labelOffsets2d.has(c.lang.id))
        .map(c => {
          const lo = labelOffsets2d.get(c.lang.id)!
          return {
            lang: c.lang,
            x: lo.x + lo.dx,
            y: lo.y + lo.dy,
            anchor: lo.anchor,
            score: c.score,
            isKey: c.isKey,
            alpha: 1,
          }
        }),
  )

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

  function inspectLanguage(id: string) {
    pinnedLangId = id
  }

  const focusLang = $derived(
    (hoveredLangId ? visibleLangs.find(l => l.id === hoveredLangId) : null) ?? pinnedLang,
  )

  function focusReadout(l: HvLangRow): string {
    if (activeBenchmark) {
      const te = effTask(l, activeBenchmark.id)
      if (!te) return 'not measured on this benchmark'
      return `${te.primaryDisplay}${te.secondaryDisplay ? ` · ${te.secondaryDisplay}` : ''}`
    }
    const spd = scopedQuality(l, 'speed', activeQuality === 'speed' ? (activeScope?.id ?? 'all') : 'all')
    const parts: string[] = []
    if (spd.headline !== '—') parts.push(`Speed ${spd.headline}`)
    const mem = effQuality(l, 'memory')
    if (mem.headline !== '—') parts.push(`Mem ${mem.headline}`)
    const sz = effQuality(l, 'conciseness')
    if (sz.headline !== '—') parts.push(`Size ${sz.headline}`)
    const st = effQuality(l, 'startup')
    if (st.headline !== '—') parts.push(`Start ${st.headline}`)
    return parts.join(' · ') || l.tierNote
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
            <button type="button" class="ext-chip quiet" onclick={() => pickBenchmark('')}>
              ✕ {activeBenchmark.name}
            </button>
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
          Click any row in a benchmark table to view its source code inline; <code>⊞</code> jumps to Disp’s
          <button type="button" class="inline-ev-btn" onclick={() => openLedger('elf')}>Self-Run Ledger</button>
          below. Disp (today) Numeric scores come from standalone zero-libc x86-64 ELF64 binaries compiled from <code>.disp</code> (<code>raw</code> x86-64 DSL), calibrated via matched-algorithm / matched-thread <code>gcc -O3 -fopenmp</code> C; Web and Dynamic stay <code>—</code> until compiled from <code>.disp</code>.
        </p>
      </div>
    </div>
  {/if}

  <!-- 2. Front-and-Center Studio Grid: Trade-Off Plot (with on-graph explainers) + Reactive Ranking Sidebar -->
  <div class="studio-grid">
    <div class="plot-panel" bind:this={plotPanelEl}>
      <div class="plot-head">
        <div class="plot-head-top">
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
          <div class="plot-quick">
            {#if activeBenchmark}
              <button
                type="button"
                class="mini-btn back-chip"
                onclick={() => pickBenchmark('')}
              >← All</button>
              {#if activeBenchmark.domain === 'd1'}
                <button
                  type="button"
                  class="mini-btn"
                  class:active={chartDim === '2d' && frontier2d === 'd1-ss'}
                  onclick={() => selectPlot('d1-ss')}
                >Speed×Size</button>
                <button
                  type="button"
                  class="mini-btn"
                  class:active={chartDim === '2d' && frontier2d === 'd1-sm'}
                  onclick={() => selectPlot('d1-sm')}
                >Speed×RAM</button>
              {/if}
            {:else if activeQuality === 'balance'}
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d'}
                onclick={() => selectPlot('overall')}
              >2D</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '3d'}
                onclick={() => selectPlot('3d')}
              >3D Cube</button>
            {:else if activeQuality === 'speed'}
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d' && frontier2d === 'speed-all'}
                onclick={() => pickSubView('all', 'speed-all')}
              >All (14)</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d' && frontier2d === 'd1-ss'}
                onclick={() => pickSubView('d1', 'd1-ss')}
              >Num×Size</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d' && frontier2d === 'd1-sm'}
                onclick={() => pickSubView('d1', 'd1-sm')}
              >Num×RAM</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d' && frontier2d === 'd3-sm'}
                onclick={() => pickSubView('d3', 'd3-sm')}
              >Dynamic (4)</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '3d'}
                onclick={() => selectPlot('3d')}
              >3D</button>
            {:else if activeQuality === 'memory'}
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d' && frontier2d === 'speed-all'}
                onclick={() => pickSubView('all', 'speed-all')}
              >All (15)</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d' && frontier2d === 'd1-sm'}
                onclick={() => pickSubView('d1', 'd1-sm')}
              >Numeric (10)</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d' && frontier2d === 'd3-sm'}
                onclick={() => pickSubView('d3', 'd3-sm')}
              >Dynamic (4)</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d' && frontier2d === 'd4-start'}
                onclick={() => pickSubView('d4', 'd4-start')}
              >Idle RSS</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '3d'}
                onclick={() => selectPlot('3d')}
              >3D</button>
            {:else if activeQuality === 'conciseness'}
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '2d'}
                onclick={() => selectPlot('d1-ss')}
              >2D</button>
              <button
                type="button"
                class="mini-btn"
                class:active={chartDim === '3d'}
                onclick={() => selectPlot('3d')}
              >3D Cube</button>
            {/if}
          </div>
        </div>
        <div class="plot-hint">
          {chartDim === '2d'
            ? f2Meta.why
            : 'Drag to orbit the 10 benchmarks that co-measure Speed, RAM, and Code Size simultaneously.'}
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

          {#each displayCurves2d as c (c.lang.id)}
            {@const col = familyColor(c.lang.family)}
            {@const isPin = !c.exiting && pinnedLang?.id === c.lang.id}
            {@const isHov = !c.exiting && hoveredLang?.id === c.lang.id}
            {@const active = isPin || isHov}
            {@const baseOpacity = active ? 1 : c.lang.isDisp ? 0.95 : c.isKey ? 0.62 : 0.22}
            {@const opacity = baseOpacity * c.alpha}
            <g
              class="pt-g"
              class:exiting={c.exiting}
              role="button"
              tabindex={c.exiting ? -1 : 0}
              aria-label={`Inspect ${c.lang.label}`}
              {opacity}
              onmouseenter={() => { if (!c.exiting) hoveredLangId = c.lang.id }}
              onclick={() => { if (!c.exiting) pinnedLangId = c.lang.id }}
              onkeydown={ev => { if (!c.exiting && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); pinnedLangId = c.lang.id } }}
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
                {:else if isEnd || (active && !animCurves)}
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
            {#each displayLabels2d as lb (lb.lang.id)}
              {@const active = pinnedLang?.id === lb.lang.id || hoveredLang?.id === lb.lang.id}
              <text
                x={lb.x}
                y={lb.y}
                text-anchor={lb.anchor}
                class="pt-lbl"
                class:bold={lb.lang.isDisp || active}
                class:disp-lbl={lb.lang.isDisp}
                opacity={(active || lb.lang.isDisp ? 1 : lb.isKey ? 0.85 : 0.4) * lb.alpha}
              >
                {lb.lang.label}{lb.score != null ? ` (${lb.score.toFixed(0)})` : ''}
              </text>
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
            <LangLogo id={lensLeader.id} size={15} />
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
            <LangLogo id="disp-today" size={15} />
            <strong class="mono" class:ok={dispRibbonMetric.isOk} class:muted={!dispRibbonMetric.isOk}>
              {dispRibbonMetric.primary}
            </strong>
            {#if dispNumbersJump}
              <button type="button" class="inline-ev-btn" onclick={() => openLedger(dispNumbersJump.tab)}>
                {dispNumbersJump.label}
              </button>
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
            <button
              type="button"
              class="inline-ev-btn"
              title="Toggle Disp (goal) target on the plot and scorecard"
              onclick={() => (showIdeal = !showIdeal)}
            >
              {showIdeal ? 'Hide' : 'Show'}
            </button>
          </div>
        {/if}
      </div>

      <!-- Subtle 1-Line Focus Readout (hovered or pinned language) -->
      {#if focusLang}
        <div class="focus-bar mono">
          <span class="kicker">{hoveredLangId ? 'HOVER' : 'SELECTED'}</span>
          <LangLogo id={focusLang.id} size={14} />
          <strong class:ok={focusLang.isDisp}>{focusLang.label}</strong>
          <span class="tmark" class:t4={focusLang.tier === 4}>T{focusLang.tier}</span>
          <span class="muted focus-vals">{focusReadout(focusLang)}</span>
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
                <LangLogo id={l.id} size={15} />
                <span class:disp-bold={l.isDisp}>{l.label}</span>
                <span class="tmark" class:t4={l.tier === 4}>T{l.tier}</span>
              </div>
              {#if bmTask}
                <div class="rank-ev-line">
                  {#if bmTask.provenance.kind === 'external'}
                    <a
                      class="ev-link mono"
                      href={bmTask.provenance.url}
                      target="_blank"
                      rel="noreferrer"
                      onclick={ev => ev.stopPropagation()}
                    >
                      {bmTask.provenance.label}
                    </a>
                  {:else}
                    <button
                      type="button"
                      class="ev-link local mono"
                      onclick={ev => {
                        ev.stopPropagation()
                        openLedger(activeBenchmark?.domain === 'd5' ? 'proofs' : 'elf')
                      }}
                    >
                      {bmTask.provenance.label} ⊞
                    </button>
                  {/if}
                </div>
              {:else if h.sub}
                <div class="rank-subline muted">
                  {h.sub}{#if chartDim === '2d' && !plottedLangIds.has(l.id)}<span class="off-plot" title={`${l.label} has no entries in this plot's benchmark corpus`}> · not on plot</span>{/if}
                </div>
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

  <!-- 5. Benchmarks & Category Winners -> Click any benchmark for full sortable ranking + all variants -->
  {#if belowFoldReady}
    <BenchmarkExplorer
      {benchmarks}
      {domains}
      {activeBenchmark}
      variants={activeVariants}
      {variantsLoading}
      {dispTodayRow}
      {strictSafe}
      onSelectBenchmark={pickBenchmark}
      onClearBenchmark={() => pickBenchmark('')}
      onHoverLang={id => (hoveredLangId = id)}
      onPinLang={id => (pinnedLangId = id)}
      onOpenCode={t => (codeModalTarget = t)}
      onScrollToPlot={scrollToPlot}
    />

    <!-- 6. Measurement-First Master Scorecard (Real Units by Default, 1-Click Toggle to 0-100 Scores) -->
    {#if showScorecard}
    <div class="sec-block scorecard-block">
      <div class="sec-head">
        <span>MEASUREMENT SCORECARD · 6 PHYSICAL QUANTITIES (CLICK ANY ROW TO HIGHLIGHT ON PLOT)</span>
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
                onclick={() => inspectLanguage(l.id)}
              >
                <td>
                  <span class="sc-lang-cell">
                    <LangLogo id={l.id} size={16} />
                    <span class="mono" class:disp-bold={l.isDisp}>{l.label}</span>
                  </span>
                </td>
                <td class="mono"><span class="tmark" class:t4={l.tier === 4}>T{l.tier}</span></td>

                <!-- Speed -->
                <td class="r mono" data-heat={heatLevel(qSpd.score)} title={scorecardCellTitle(l, 'speed')}>
                  {#if l.isDisp && qSpd.score != null}
                    <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('elf') }}>
                      {scorecardCellDisplay(l, 'speed')}
                    </button>
                  {:else}
                    {scorecardCellDisplay(l, 'speed')}{#if d3?.unsafePresent}<span class="audit-star" title={strictSafe ? 'Unsafe/FFI entries excluded' : 'Includes unsafe/FFI entry in Dynamic; toggle Strict safe in Filters to audit'}>*</span>{/if}
                  {/if}
                </td>

                <!-- Memory -->
                <td class="r mono" data-heat={heatLevel(qMem.score)} title={scorecardCellTitle(l, 'memory')}>
                  {#if l.isDisp && qMem.score != null}
                    <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('elf') }}>
                      {scorecardCellDisplay(l, 'memory')}
                    </button>
                  {:else}
                    {scorecardCellDisplay(l, 'memory')}
                  {/if}
                </td>

                <!-- Code Size -->
                <td class="r mono" data-heat={heatLevel(qSz.score)} title={scorecardCellTitle(l, 'conciseness')}>
                  {#if l.isDisp && qSz.score != null}
                    <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('elf') }}>
                      {scorecardCellDisplay(l, 'conciseness')}
                    </button>
                  {:else}
                    {scorecardCellDisplay(l, 'conciseness')}
                  {/if}
                </td>

                <!-- Startup -->
                <td class="r mono" data-heat={heatLevel(qSt.score)} title={scorecardCellTitle(l, 'startup')}>
                  {#if l.isDisp && qSt.score != null}
                    <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('elf') }}>
                      {scorecardCellDisplay(l, 'startup')}
                    </button>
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
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('proofs') }}>
                        {scorecardCellDisplay(l, 'trust')}
                      </button>
                    {:else}
                      {scorecardCellDisplay(l, 'trust')}
                    {/if}
                  {:else if l.d5.pilotPassed != null}
                    <button type="button" class="cell-jump ok" onclick={ev => { ev.stopPropagation(); openLedger('proofs') }} title={l.d5.src}>
                      {l.d5.pilotPassed}/{l.d5.pilotTotal} pilot ⊞
                    </button>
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

    <!-- 7. Integrated Disp Self-Run Ledger & Methodology (lazy-loaded on click) -->
    <DispLedgerSection
      {summary}
      openTab={openLedgerTab}
      onSelectTab={t => (openLedgerTab = t)}
      onOpenCode={t => (codeModalTarget = t)}
    />
    {/if}
  {/if}

  <CodeModal target={codeModalTarget} onClose={() => (codeModalTarget = null)} />
</section>

<style>
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .muted { color: var(--fg-muted); }
  .bold { font-weight: 600; }
  .r { text-align: right; }
  .ok { color: var(--ok); }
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

  .inline-bm-bar {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.3rem;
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
    min-width: 0;
  }
  .plot-head {
    display: flex;
    flex-direction: column;
    gap: 0.18rem;
    margin-bottom: 0.32rem;
    min-height: 60px;
  }
  .plot-head-top {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.3rem 0.65rem;
    min-height: 24px;
  }
  .plot-title { font-size: 0.77rem; font-weight: 600; color: var(--fg); display: flex; align-items: center; flex-wrap: wrap; }
  .plot-hint {
    font-size: 0.73rem;
    color: var(--fg-muted);
    line-height: 1.35;
    display: -webkit-box;
    -webkit-line-clamp: 2;
    line-clamp: 2;
    -webkit-box-orient: vertical;
    overflow: hidden;
  }
  .plot-quick { display: flex; flex-wrap: wrap; gap: 0.22rem; max-width: 100%; }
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
  .mini-btn.back-chip { color: var(--accent); border-color: var(--accent); font-weight: 600; }

  .plot-svg { display: block; width: 100%; height: auto; }
  .plot-3d { cursor: grab; touch-action: none; user-select: none; }
  .plot-3d.grabbing { cursor: grabbing; }
  .gridline { stroke: var(--border); stroke-dasharray: 3 4; }
  .cube-edge { stroke: var(--border-strong); stroke-width: 0.9; opacity: 0.55; }
  .ax-tick { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 9.5px; }
  .ax-title { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.2px; letter-spacing: 0.04em; }
  .ax-ideal { fill: var(--ok); font-family: var(--font-mono); font-size: 8.8px; font-weight: 600; letter-spacing: 0.04em; }
  .ax-zone { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 8.2px; letter-spacing: 0.04em; opacity: 0.78; pointer-events: none; }
  .pt-g { cursor: pointer; }
  .pt-g.exiting { pointer-events: none; }
  .pt-lbl { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; pointer-events: none; paint-order: stroke; stroke: var(--bg-elev); stroke-width: 3.2px; stroke-linejoin: round; }
  .pt-lbl.bold { fill: var(--fg); font-weight: 600; }
  .pt-lbl.disp-lbl { fill: var(--ok); font-weight: 700; }

  /* Compact 1-Line Stat Ribbon right beneath the plot */
  .stat-ribbon {
    display: flex;
    flex-wrap: nowrap;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.35rem 0.65rem;
    border-top: 1px solid var(--border-strong);
    margin-top: 0.45rem;
    padding-top: 0.45rem;
    font-size: 0.73rem;
    overflow: hidden;
  }
  .rib-item {
    display: inline-flex;
    flex-wrap: nowrap;
    align-items: baseline;
    gap: 0.28rem;
    white-space: nowrap;
    min-width: 0;
  }
  .rib-item strong { font-size: 0.81rem; }
  @media (max-width: 820px) {
    .stat-ribbon { flex-wrap: wrap; }
    .rib-item { flex-wrap: wrap; white-space: normal; }
  }
  .inline-ev-btn {
    font-family: var(--font-mono);
    font-size: 0.7rem;
    color: var(--accent);
    text-decoration: none;
    border-bottom: 1px dotted var(--accent);
  }
  .inline-ev-btn:hover { border-bottom-style: solid; }

  .focus-bar {
    display: flex;
    flex-wrap: nowrap;
    align-items: center;
    gap: 0.4rem;
    border-top: 1px solid var(--border);
    margin-top: 0.4rem;
    padding-top: 0.38rem;
    font-size: 0.72rem;
    overflow: hidden;
  }
  .focus-vals {
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .sc-lang-cell {
    display: inline-flex;
    align-items: center;
    gap: 0.42rem;
    white-space: nowrap;
  }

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
  .off-plot { color: var(--fg-faint); font-style: italic; }
  .rank-ev-line { margin-top: 0.1rem; }
  .rank-val { font-weight: 600; white-space: nowrap; }
  .disp-bold { font-weight: 600; color: var(--ok); }
  .tmark { font-family: var(--font-mono); font-size: 0.62rem; color: var(--fg-faint); margin-left: 2px; }
  .tmark.t4 { color: var(--ok); font-weight: 600; }
  .rank-bar {
    position: absolute;
    left: 0;
    bottom: 0;
    height: 2px;
    opacity: 0.65;
    transition: width 0.32s cubic-bezier(0.22, 1, 0.36, 1);
  }

  /* 6. Measurement Scorecard */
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
  .sc-head-right { display: inline-flex; flex-wrap: wrap; align-items: center; gap: 0.65rem; }
  .mode-switch { display: inline-flex; gap: 0.22rem; }

  .ev-link {
    display: inline-block;
    color: var(--accent-2);
    text-decoration: none;
    font-size: 0.72rem;
  }
  .ev-link:hover { text-decoration: underline; }
  .ev-link.local { color: var(--ok); }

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

  .matrix-foot { margin-top: 0.5rem; font-size: 0.74rem; color: var(--fg-muted); line-height: 1.5; }
  td[data-heat='1'] { background: rgba(58, 157, 99, 0.05); }
  td[data-heat='2'] { background: rgba(58, 157, 99, 0.11); }
  td[data-heat='3'] { background: rgba(58, 157, 99, 0.17); }
  td[data-heat='4'] { background: rgba(58, 157, 99, 0.24); }
</style>
