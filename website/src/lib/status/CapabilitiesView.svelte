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
    ALL_METRIC_IDS,
    AXIS_PRESETS,
    DEFAULT_PROFILE_ORDER,
    DEFAULT_X_SET,
    DEFAULT_Y_SET,
    METRIC_DEFS,
    buildAxisSpec,
    detectParetoPair,
    evalAxisSet,
    mapAxisCoord,
    parseMetricList,
    readLangMetric,
    sameMetricSet,
    type MetricId,
    type PlotViewMode,
  } from '$lib/status/axis-composer'
  import {
    TIER_EXPLAINERS,
    type BenchmarkTaskMeta,
    type BenchmarkVariantRow,
    type BenchmarkVariantsPayload,
    type DomainId,
    type FamilyId,
    type HvLangRow,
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
  const KEY_CURVES = new Set([
    'disp-today', 'disp-ideal', 'nim', 'zig', 'crystal', 'c', 'rust', 'go',
    'csharp', 'java', 'ocaml', 'haskell', 'julia', 'python', 'ruby', 'javascript', 'typescript',
    'lean4', 'dafny', 'verus',
  ])

  // ── Composable Plot State: 2D (Y set vs X set) · Multi-Axis Profile · 3D Cube · Single Benchmark ──
  let plotMode = $state<PlotViewMode>('2d')
  let ySet = $state<MetricId[]>([...DEFAULT_Y_SET])
  let xSet = $state<MetricId[]>([...DEFAULT_X_SET])
  let profileOrder = $state<MetricId[]>([...DEFAULT_PROFILE_ORDER])
  let activeBenchmarkId = $state<string>('')
  let singleBmAxis = $state<'ss' | 'sm'>('ss')
  let rankSortMode = $state<'auto' | 'y' | 'x' | 'combined'>('auto')

  let showComposer = $state(typeof window === 'undefined' ? true : window.innerWidth >= 760)
  let showGuide = $state(false)
  let showFilters = $state(false)
  let codeModalTarget = $state<CodeModalTarget | null>(null)
  let openLedgerTab = $state<LedgerTab | null>(null)
  let plotPanelEl = $state<HTMLDivElement | null>(null)

  // Drag-and-drop state for axis composer & profile reordering
  let dragMetric = $state<MetricId | null>(null)
  let dragSource = $state<'y' | 'x' | 'pool' | 'profile' | null>(null)
  let dragOverSlot = $state<'y' | 'x' | null>(null)

  // Filter state
  let minTier = $state<0 | 1 | 2 | 3 | 4>(0)
  let strictSafe = $state(false)
  let showIdeal = $state(false)
  let requireFullCov = $state(false)
  let showTopOnly = $state(false)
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

  let pinnedLangId = $state<string>('rust')
  let hoveredLangId = $state<string | null>(null)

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
    if (activeBenchmarkId) void ensureVariantsLoaded()
  })

  const activeBenchmark = $derived<BenchmarkTaskMeta | null>(
    activeBenchmarkId ? benchmarkById.get(activeBenchmarkId) ?? null : null,
  )
  const activeVariants = $derived<BenchmarkVariantRow[] | null>(
    activeBenchmarkId && variantsByBm ? (variantsByBm[activeBenchmarkId] ?? []) : null,
  )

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

  // ── URL Sync & Browser Back/Forward History ────────────────────────────────
  let urlReady = $state(false)

  function applySearchParams(sp: URLSearchParams) {
    const bmParam = sp.get('bm') || ''
    const nextBm = bmParam && benchmarkById.has(bmParam) ? bmParam : ''
    activeBenchmarkId = nextBm
    if (nextBm) void ensureVariantsLoaded()

    const modeParam = sp.get('mode')
    if (!nextBm && (modeParam === 'profile' || modeParam === '3d')) {
      plotMode = modeParam
    } else {
      plotMode = '2d'
    }

    if (sp.has('y') || sp.has('x')) {
      ySet = parseMetricList(sp.get('y'), DEFAULT_Y_SET, 1)
      xSet = parseMetricList(sp.get('x'), DEFAULT_X_SET, 1)
      // Keep sets disjoint
      xSet = xSet.filter(id => !ySet.includes(id))
      if (xSet.length === 0) xSet = [ALL_METRIC_IDS.find(id => !ySet.includes(id)) ?? 'safety']
    } else if (!nextBm) {
      // Back-compat with legacy `?m=` links
      const legacyM = sp.get('m')
      if (legacyM === 'speed') { ySet = ['speed']; xSet = ['memory'] }
      else if (legacyM === 'memory') { ySet = ['memory']; xSet = ['speed'] }
      else if (legacyM === 'conciseness') { ySet = ['speed']; xSet = ['size'] }
      else if (legacyM === 'startup') { ySet = ['startup']; xSet = ['idleRam'] }
      else if (legacyM === 'web') { ySet = ['webRps']; xSet = ['webTail'] }
      else if (legacyM === 'trust') { ySet = ['proofs']; xSet = ['tcbLoc'] }
      else { ySet = [...DEFAULT_Y_SET]; xSet = [...DEFAULT_X_SET] }
    }

    if (sp.has('axes')) {
      profileOrder = parseMetricList(sp.get('axes'), DEFAULT_PROFILE_ORDER, 2)
    }
    if (sp.get('bmAxis') === 'sm') singleBmAxis = 'sm'
    else singleBmAxis = 'ss'
  }

  function pushUrlState() {
    if (!urlReady || typeof window === 'undefined') return
    const url = new URL(window.location.href)
    const sp = url.searchParams
    sp.delete('m')
    sp.delete('s')
    sp.delete('plot')

    if (activeBenchmarkId) {
      sp.set('bm', activeBenchmarkId)
      if (singleBmAxis === 'sm') sp.set('bmAxis', 'sm')
      else sp.delete('bmAxis')
      sp.delete('mode')
      sp.delete('y')
      sp.delete('x')
      sp.delete('axes')
    } else {
      sp.delete('bm')
      sp.delete('bmAxis')
      if (plotMode !== '2d') sp.set('mode', plotMode)
      else sp.delete('mode')

      const isDefault2d = sameMetricSet(ySet, DEFAULT_Y_SET) && sameMetricSet(xSet, DEFAULT_X_SET)
      if (plotMode === '2d' && !isDefault2d) {
        sp.set('y', ySet.join(','))
        sp.set('x', xSet.join(','))
      } else {
        sp.delete('y')
        sp.delete('x')
      }

      const isDefaultProfile =
        profileOrder.length === DEFAULT_PROFILE_ORDER.length &&
        profileOrder.every((v, i) => v === DEFAULT_PROFILE_ORDER[i])
      if (plotMode === 'profile' && !isDefaultProfile) {
        sp.set('axes', profileOrder.join(','))
      } else {
        sp.delete('axes')
      }
    }

    const next = `${url.pathname}${sp.toString() ? `?${sp.toString()}` : ''}${url.hash}`
    const cur = `${window.location.pathname}${window.location.search}${window.location.hash}`
    if (next !== cur) pushState(next, {})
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
    const onPop = () => applySearchParams(new URLSearchParams(window.location.search))
    window.addEventListener('popstate', onPop)
    return () => {
      window.removeEventListener('popstate', onPop)
      if (plotAnimRaf) cancelAnimationFrame(plotAnimRaf)
      if (profAnimRaf) cancelAnimationFrame(profAnimRaf)
    }
  })

  // ── User Actions for Composable Axes & Profile ─────────────────────────────
  function setMode(m: PlotViewMode) {
    activeBenchmarkId = ''
    plotMode = m
    rankSortMode = 'auto'
    pushUrlState()
  }

  function applyPreset(presetId: string) {
    const p = AXIS_PRESETS.find(x => x.id === presetId)
    if (!p) return
    activeBenchmarkId = ''
    plotMode = '2d'
    ySet = [...p.y]
    xSet = [...p.x]
    rankSortMode = 'auto'
    pushUrlState()
  }

  function swapAxes() {
    activeBenchmarkId = ''
    plotMode = '2d'
    const prevY = ySet
    ySet = xSet
    xSet = prevY
    pushUrlState()
  }

  function addMetricTo(axis: 'y' | 'x', id: MetricId) {
    activeBenchmarkId = ''
    plotMode = '2d'
    const nextY = ySet.filter(m => m !== id)
    const nextX = xSet.filter(m => m !== id)
    if (axis === 'y') {
      if (nextX.length === 0) {
        // Moving sole X item into Y: swap instead of emptying X
        swapAxes()
        return
      }
      ySet = [...nextY, id]
      xSet = nextX
    } else {
      if (nextY.length === 0) {
        swapAxes()
        return
      }
      xSet = [...nextX, id]
      ySet = nextY
    }
    pushUrlState()
  }

  function removeMetricFrom(axis: 'y' | 'x', id: MetricId) {
    activeBenchmarkId = ''
    if (axis === 'y' && ySet.length > 1) {
      ySet = ySet.filter(m => m !== id)
      pushUrlState()
    } else if (axis === 'x' && xSet.length > 1) {
      xSet = xSet.filter(m => m !== id)
      pushUrlState()
    }
  }

  function toggleProfileAxis(id: MetricId) {
    activeBenchmarkId = ''
    plotMode = 'profile'
    if (profileOrder.includes(id)) {
      if (profileOrder.length > 2) profileOrder = profileOrder.filter(m => m !== id)
    } else {
      profileOrder = [...profileOrder, id]
    }
    pushUrlState()
  }

  function moveProfileAxis(idx: number, dir: -1 | 1) {
    const j = idx + dir
    if (j < 0 || j >= profileOrder.length) return
    const copy = [...profileOrder]
    ;[copy[idx], copy[j]] = [copy[j]!, copy[idx]!]
    profileOrder = copy
    pushUrlState()
  }

  function pickBenchmark(id: string) {
    activeBenchmarkId = id
    if (id) {
      plotMode = '2d'
      void ensureVariantsLoaded()
    }
    pushUrlState()
  }

  function onDragStart(ev: DragEvent, id: MetricId, src: 'y' | 'x' | 'pool' | 'profile') {
    dragMetric = id
    dragSource = src
    if (ev.dataTransfer) {
      ev.dataTransfer.effectAllowed = 'move'
      ev.dataTransfer.setData('text/plain', id)
    }
  }

  function onDragEnd() {
    dragMetric = null
    dragSource = null
    dragOverSlot = null
  }

  function onDropSlot(ev: DragEvent, target: 'y' | 'x') {
    ev.preventDefault()
    dragOverSlot = null
    const id = dragMetric
    if (!id) return
    addMetricTo(target, id)
    onDragEnd()
  }

  function onDropProfileChip(ev: DragEvent, targetIdx: number) {
    ev.preventDefault()
    const id = dragMetric
    if (!id || dragSource !== 'profile') return
    const fromIdx = profileOrder.indexOf(id)
    if (fromIdx < 0 || fromIdx === targetIdx) return
    const copy = [...profileOrder]
    const [moved] = copy.splice(fromIdx, 1)
    copy.splice(targetIdx, 0, moved!)
    profileOrder = copy
    onDragEnd()
    pushUrlState()
  }

  // ── Effective Language Helpers & Filtering ─────────────────────────────────
  const effD3 = (l: HvLangRow) => (strictSafe ? l.d3Safe : l.d3)
  const effExec = (l: HvLangRow) => (strictSafe ? l.execSafeHv : l.execHv)
  const effQuality = (l: HvLangRow, q: QualityId): QualityScore =>
    (strictSafe && l.qualitiesSafe?.[q]) || l.qualities[q]
  const effTask = (l: HvLangRow, bmId: string): TaskEntry | null =>
    (strictSafe && l.tasksSafe?.[bmId]) || l.tasks[bmId] || null

  const activeFiltersCount = $derived.by(() => {
    let n = 0
    if (showIdeal) n++
    if (strictSafe) n++
    if (requireFullCov) n++
    if (showTopOnly) n++
    if (Object.values(enabledFams).some(v => !v)) n++
    return n
  })

  const visibleLangs = $derived.by(() =>
    allLangs.filter(l => {
      if (!showIdeal && l.isIdeal) return false
      if (l.tier < minTier) return false
      if (!enabledFams[l.family]) return false
      return true
    }),
  )

  const dispTodayRow = $derived(allLangs.find(l => l.id === 'disp-today') ?? null)
  const dispIdealRow = $derived(allLangs.find(l => l.id === 'disp-ideal') ?? null)

  const BENCHMARKS_BY_DOMAIN = $derived.by(() => {
    const order: DomainId[] = ['d1', 'd2', 'd3', 'd4', 'd5']
    return order.map(did => ({
      domain: domainById.get(did)!,
      tasks: benchmarks.filter(b => b.domain === did),
    }))
  })

  // ── Axis Specs & Active Preset Detection ───────────────────────────────────
  const ySpec = $derived(buildAxisSpec(ySet, false))
  const xSpec = $derived(buildAxisSpec(xSet, true))
  const paretoPair = $derived(detectParetoPair(xSet, ySet))
  const activePreset = $derived(
    !activeBenchmark && plotMode === '2d'
      ? AXIS_PRESETS.find(p => sameMetricSet(p.y, ySet) && sameMetricSet(p.x, xSet)) ?? null
      : null,
  )
  const unusedMetrics = $derived(ALL_METRIC_IDS.filter(id => !ySet.includes(id) && !xSet.includes(id)))
  const inactiveProfileMetrics = $derived(ALL_METRIC_IDS.filter(id => !profileOrder.includes(id)))

  const effRankSort = $derived<'y' | 'x' | 'combined'>(
    rankSortMode !== 'auto'
      ? rankSortMode
      : xSpec.scale === 'tier'
        ? 'y'
        : ySpec.scale === 'tier'
          ? 'x'
          : 'combined',
  )

  // ── 2D Geometry (SVG 660 × 340) ────────────────────────────────────────────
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

  // Per-benchmark raw curves when a single benchmark is selected
  const singleBmData = $derived.by(() => {
    const bm = activeBenchmark
    if (!bm || bm.domain === 'd5') return null
    const mode: 'd1-ss' | 'd1-sm' | 'd2-web' | 'd3-sm' | 'd4-start' =
      bm.domain === 'd1'
        ? singleBmAxis === 'sm'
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

  // Unified 2D axis frame metadata (covers single-benchmark AND any composed Y-set vs X-set!)
  const plot2dMeta = $derived.by(() => {
    const bm = activeBenchmark
    const sb = singleBmData
    if (bm && sb) {
      const xTicks = niceLogTicks(sb.xMin, sb.xMax)
      const yTicks = niceLogTicks(sb.yMin, sb.yMax)
      const fmtSecAxis = (v: number) => (v < 1 ? `${v.toFixed(2)}s` : v < 10 ? `${v.toFixed(1)}s` : `${Math.round(v)}s`)
      const fmtMsAxis = (v: number) => (v < 1 ? `${v.toFixed(1)}ms` : v < 1000 ? `${Math.round(v)}ms` : `${(v / 1000).toFixed(1)}s`)
      const fmtMbAxis = (v: number) => (v < 10 ? `${v.toFixed(1)}MB` : `${Math.round(v)}MB`)
      const fmtRpsAxis = (v: number) => (v >= 1_000_000 ? `${(v / 1_000_000).toFixed(1)}M` : `${Math.round(v / 1000)}k`)
      const varNote = activeVariants ? `${activeVariants.length} variants across ${sb.curves.size} languages` : `${sb.curves.size} languages`
      const isWeb = sb.mode === 'd2-web'
      const isSS = sb.mode === 'd1-ss'
      return {
        title: isSS
          ? `${bm.name} · Wall Time vs. Code Size`
          : isWeb
            ? `${bm.name} · Throughput vs. Max Tail Latency`
            : `${bm.name} · ${bm.domain === 'd4' ? 'Cold Startup vs. Idle RAM' : 'Wall Time vs. Memory'}`,
        why: `${bm.summary} (${varNote}).`,
        xLabel: isSS
          ? 'GZIPPED CODE SIZE (B, LOG · SHORTER LEFT) →'
          : isWeb
            ? 'MAX TAIL LATENCY (MS, LOG · TIGHTER LEFT) →'
            : 'PEAK MEMORY (MB, LOG · LEANER LEFT) →',
        yLabel: isWeb ? 'THROUGHPUT (REQ/S, LOG · HIGHER UP) →' : 'WALL TIME (LOG · FASTER UP) →',
        idealRight: false,
        idealText: isSS ? '↖ FASTEST + SHORTEST' : isWeb ? '↖ HIGH RPS + TIGHT TAIL' : '↖ FASTEST + LEANEST RAM',
        xScale: 'log' as const,
        yScale: 'log' as const,
        xMin: sb.xMin,
        xMax: sb.xMax,
        yMin: sb.yMin,
        yMax: sb.yMax,
        xTicks,
        yTicks,
        yBetterHigh: isWeb,
        fmtX: isSS ? (v: number) => `${Math.round(v)}B` : isWeb ? fmtMsAxis : fmtMbAxis,
        fmtY: isSS || sb.mode === 'd1-sm' ? fmtSecAxis : isWeb ? fmtRpsAxis : fmtMsAxis,
        xPadInset: 0,
        showDispTcbLine: false,
      }
    }

    const xs = xSpec
    const ys = ySpec
    const showTcbLine =
      (xSet.length === 1 && xSet[0] === 'tcbLoc' && ySet.length === 1 && ySet[0] === 'proofs') ||
      (bm?.domain === 'd5')

    const note = activePreset
      ? activePreset.note
      : ySet.length > 1 || xSet.length > 1
        ? `Multi-metric slots auto-average into a 0–100 capability index; single-metric slots plot real physical units.`
        : `Direct physical trade-off in real units${paretoPair.kind ? ' (multi-point Pareto frontiers)' : ''}. Drag another metric onto X or Y to compose an index.`

    return {
      title: `${ys.title} vs. ${xs.title}`,
      why: note,
      xLabel: xs.axisLabel,
      yLabel: ys.axisLabel,
      idealRight: xs.betterHigh,
      idealText: xs.betterHigh ? `IDEAL: HIGH ${ys.title.toUpperCase()} + ${xs.title.toUpperCase()} ↗` : `↖ IDEAL: BEST ${ys.title.toUpperCase()} + ${xs.title.toUpperCase()}`,
      xScale: xs.scale,
      yScale: ys.scale,
      xMin: xs.min,
      xMax: xs.max,
      yMin: ys.min,
      yMax: ys.max,
      xTicks: xs.ticks,
      yTicks: ys.ticks,
      yBetterHigh: ys.betterHigh,
      fmtX: xs.fmtTick,
      fmtY: ys.fmtTick,
      xPadInset: xs.scale === 'tier' ? 36 : 0,
      showDispTcbLine: showTcbLine,
    }
  })

  function px2X(val: number): number {
    const m = plot2dMeta
    return mapAxisCoord(
      val,
      { title: '', scale: m.xScale, min: m.xMin, max: m.xMax, ticks: [], fmtTick: m.fmtX, betterHigh: m.idealRight, axisLabel: '', isIndex: false },
      PAD2.l + m.xPadInset,
      W2 - PAD2.r - m.xPadInset,
      false,
    )
  }

  function px2Y(val: number): number {
    const m = plot2dMeta
    return mapAxisCoord(
      val,
      { title: '', scale: m.yScale, min: m.yMin, max: m.yMax, ticks: [], fmtTick: m.fmtY, betterHigh: m.yBetterHigh, axisLabel: '', isIndex: false },
      PAD2.t,
      H2 - PAD2.b,
      true,
    )
  }

  // ── Per-Language 2D Evaluation & Curves ────────────────────────────────────
  interface Curve2D {
    lang: HvLangRow
    pts: { x: number; y: number }[]
    isKey: boolean
    score: number | null
  }

  const composedEvalByLang = $derived.by(() => {
    const map = new Map<string, { x: ReturnType<typeof evalAxisSet>; y: ReturnType<typeof evalAxisSet> }>()
    for (const l of allLangs) {
      map.set(l.id, {
        x: evalAxisSet(xSet, l, strictSafe, requireFullCov),
        y: evalAxisSet(ySet, l, strictSafe, requireFullCov),
      })
    }
    return map
  })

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
          pts: rawPts.map(([rx, ry]) => ({ x: px2X(rx), y: px2Y(ry) })),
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

    const out: Curve2D[] = []
    const tierBuckets: Curve2D[][] = [[], [], [], [], []]
    const pair = paretoPair

    for (const l of visibleLangs) {
      const ev = composedEvalByLang.get(l.id)
      const isKey = l.isDisp || KEY_CURVES.has(l.id) || pinnedLang?.id === l.id || hoveredLang?.id === l.id
      if (showTopOnly && !isKey) continue

      let rawPts: [number, number][] = []
      if (pair.kind === 'clbg-ss' && l.d1 && l.d1.frontierSS.length > 0) {
        rawPts = pair.swapped ? l.d1.frontierSS.map(([a, b]) => [b, a]) : l.d1.frontierSS
      } else if (pair.kind === 'clbg-sm' && l.d1 && l.d1.frontierSM.length > 0) {
        rawPts = pair.swapped ? l.d1.frontierSM.map(([a, b]) => [b, a]) : l.d1.frontierSM
      } else if (pair.kind === 'tfb-web' && l.d2 && l.d2.frontierWeb.length > 0) {
        rawPts = pair.swapped ? l.d2.frontierWeb.map(([a, b]) => [b, a]) : l.d2.frontierWeb
      } else if (ev?.x && ev?.y) {
        rawPts = [[ev.x.val, ev.y.val]]
      }
      if (rawPts.length === 0) continue

      const score =
        effRankSort === 'y'
          ? (ev?.y?.norm ?? null)
          : effRankSort === 'x'
            ? (ev?.x?.norm ?? null)
            : ev?.x && ev?.y
              ? +((ev.x.norm + ev.y.norm) / 2).toFixed(1)
              : null

      const rec: Curve2D = {
        lang: l,
        pts: rawPts.map(([rx, ry]) => ({ x: px2X(rx), y: px2Y(ry) })),
        isKey,
        score,
      }
      out.push(rec)
      if (plot2dMeta.xScale === 'tier') tierBuckets[l.tier]?.push(rec)
    }

    // Spread points gently within each Safety Tier column so dots never stack invisibly
    if (plot2dMeta.xScale === 'tier') {
      for (const bucket of tierBuckets) {
        bucket.sort((a, b) => (b.score ?? 0) - (a.score ?? 0))
        bucket.forEach((rec, i) => {
          if (bucket.length <= 1) return
          const offset = ((i % 3) - 1) * 11 + (i % 2 ? 3 : -3)
          rec.pts = rec.pts.map(p => ({ x: p.x + offset, y: p.y }))
        })
      }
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
    const placed: { x: number; y: number; w: number }[] = [
      { x: PAD2.l + 2, y: PAD2.t + 12, w: 230 },
      { x: W2 - PAD2.r - 230, y: PAD2.t + 12, w: 230 },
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
      [-8, 3.5, 'end'],
      [8, -10, 'start'],
      [-8, -10, 'end'],
      [8, 15, 'start'],
      [-8, 15, 'end'],
      [8, -22, 'start'],
      [-8, -22, 'end'],
    ]
    for (const c of prio) {
      const pt = c.pts[c.pts.length - 1]!
      const estW = (c.lang.label.length + 6) * 6.0
      const preferEnd = pt.x > W2 - 150 || c.lang.id === 'disp-today'
      const ordered = preferEnd ? [...tries.filter(t => t[2] === 'end'), ...tries.filter(t => t[2] === 'start')] : tries
      const mustShow = c.lang.isDisp || c.lang.id === pinnedLang?.id || c.lang.id === hoveredLang?.id
      let pick: [number, number, 'start' | 'end'] | null = null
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
      if (!pick) {
        if (!mustShow) continue
        pick = ordered[0]!
      }
      const lx = pick[2] === 'start' ? pt.x + pick[0] : pt.x + pick[0] - estW
      placed.push({ x: lx, y: pt.y + pick[1], w: estW })
      out.set(c.lang.id, { x: pt.x, y: pt.y, dx: pick[0], dy: pick[1], anchor: pick[2] })
    }
    return out
  })

  // ── Smooth 340 ms 2D SVG Interpolator ──────────────────────────────────────
  interface AnimPoint { x: number; y: number }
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
    const modeNow = plotMode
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

    if (!prevPlotGeomKey || modeNow !== '2d' || reducedMotion) {
      if (plotAnimRaf) {
        cancelAnimationFrame(plotAnimRaf)
        plotAnimRaf = 0
      }
      prevPlotGeomKey = modeNow === '2d' ? geomKey : ''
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

    const curveTracks = [
      ...prevSnapCurves
        .filter(sc => !targetIds.has(sc.lang.id) && sc.alpha > 0.02)
        .map(sc => ({
          lang: sc.lang,
          fromPts: sc.pts,
          toPts: sc.pts,
          fromAlpha: sc.alpha,
          toAlpha: 0,
          isKey: sc.isKey,
          score: sc.score,
          exiting: true,
        })),
      ...targetCurves.map(tc => {
        const sc = startCurveMap.get(tc.lang.id)
        if (sc) {
          const n = Math.max(sc.pts.length, tc.pts.length)
          return {
            lang: tc.lang,
            fromPts: resamplePts(sc.pts, n),
            toPts: resamplePts(tc.pts, n),
            fromAlpha: sc.alpha,
            toAlpha: 1,
            isKey: tc.isKey,
            score: tc.score,
            exiting: false,
          }
        }
        return {
          lang: tc.lang,
          fromPts: tc.pts,
          toPts: tc.pts,
          fromAlpha: 0,
          toAlpha: 1,
          isKey: tc.isKey,
          score: tc.score,
          exiting: false,
        }
      }),
    ]

    const labelTracks = [
      ...prevSnapLabels
        .filter(sl => !targetLabelIds.has(sl.lang.id) && sl.alpha > 0.02)
        .map(sl => ({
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
        })),
      ...targetLabels.map(tl => {
        const sl = startLabelMap.get(tl.lang.id)
        return sl
          ? { lang: tl.lang, fromX: sl.x, fromY: sl.y, toX: tl.x, toY: tl.y, anchor: tl.anchor, fromAlpha: sl.alpha, toAlpha: 1, isKey: tl.isKey, score: tl.score }
          : { lang: tl.lang, fromX: tl.x, fromY: tl.y, toX: tl.x, toY: tl.y, anchor: tl.anchor, fromAlpha: 0, toAlpha: 1, isKey: tl.isKey, score: tl.score }
      }),
    ]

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
    animCurves ?? curves2d.map(c => ({ lang: c.lang, pts: c.pts, isKey: c.isKey, score: c.score, alpha: 1 })),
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

  // ── Multi-Axis Profile (Parallel Coordinates with Reorder Animation) ───────
  interface ProfileAxisPos {
    id: MetricId
    x: number
    label: string
  }
  interface ProfileNode {
    metricId: MetricId
    x: number
    y: number
    rawText: string
  }
  interface ProfileTrace {
    lang: HvLangRow
    segments: ProfileNode[][]
    avg: number
    covCount: number
    isKey: boolean
  }

  const profileAxisXMap = $derived.by(() => {
    const map = new Map<MetricId, number>()
    const n = Math.max(2, profileOrder.length)
    profileOrder.forEach((id, i) => {
      const x = PAD2.l + 26 + (i / (n - 1)) * (W2 - PAD2.l - PAD2.r - 52)
      map.set(id, x)
    })
    return map
  })

  const profY = (norm: number) => H2 - PAD2.b - (Math.max(0, Math.min(100, norm)) / 100) * (H2 - PAD2.t - PAD2.b)

  const profileTraces = $derived.by<ProfileTrace[]>(() => {
    const out: ProfileTrace[] = []
    for (const l of visibleLangs) {
      const isKey = l.isDisp || KEY_CURVES.has(l.id) || pinnedLang?.id === l.id || hoveredLang?.id === l.id
      if (showTopOnly && !isKey) continue
      const segments: ProfileNode[][] = []
      let curSeg: ProfileNode[] = []
      let sum = 0
      let count = 0
      for (const mid of profileOrder) {
        const cell = readLangMetric(l, mid, strictSafe)
        if (cell.norm != null) {
          const def = METRIC_DEFS[mid]
          curSeg.push({
            metricId: mid,
            x: profileAxisXMap.get(mid) ?? PAD2.l,
            y: profY(cell.norm),
            rawText: cell.raw != null ? def.fmt(cell.raw) : `${cell.norm.toFixed(0)}`,
          })
          sum += cell.norm
          count++
        } else if (curSeg.length > 0) {
          segments.push(curSeg)
          curSeg = []
        }
      }
      if (curSeg.length > 0) segments.push(curSeg)
      if (count === 0) continue
      if (requireFullCov && count < profileOrder.length) continue
      out.push({
        lang: l,
        segments,
        avg: +(sum / count).toFixed(1),
        covCount: count,
        isKey,
      })
    }
    return out.sort((a, b) => {
      const pa = a.lang.id === pinnedLang?.id ? 4 : a.lang.id === hoveredLang?.id ? 3 : a.lang.isDisp ? 2 : a.isKey ? 1 : 0
      const pb = b.lang.id === pinnedLang?.id ? 4 : b.lang.id === hoveredLang?.id ? 3 : b.lang.isDisp ? 2 : b.isKey ? 1 : 0
      return pa - pb
    })
  })

  // Smooth horizontal slide when reordering or adding/removing Profile axes
  let animProfAxisX = $state<Map<MetricId, number> | null>(null)
  let profAnimRaf = 0
  let prevProfKey = ''
  let prevProfAxisSnap = new Map<MetricId, number>()

  $effect(() => {
    if (!belowFoldReady) return
    const modeNow = plotMode
    const order = profileOrder
    const targetX = profileAxisXMap
    const key = order.join(',')
    const reducedMotion =
      typeof window === 'undefined' ||
      window.matchMedia?.('(prefers-reduced-motion: reduce)').matches

    if (modeNow !== 'profile' || !prevProfKey || reducedMotion) {
      if (profAnimRaf) {
        cancelAnimationFrame(profAnimRaf)
        profAnimRaf = 0
      }
      prevProfKey = modeNow === 'profile' ? key : ''
      prevProfAxisSnap = new Map(targetX)
      animProfAxisX = null
      return
    }
    if (key === prevProfKey) return

    if (profAnimRaf) cancelAnimationFrame(profAnimRaf)
    const startSnap = new Map(prevProfAxisSnap)
    prevProfKey = key
    const DURATION = 320
    const t0 = performance.now()
    const step = (now: number) => {
      const rawT = Math.min(1, (now - t0) / DURATION)
      const e = 1 - Math.pow(1 - rawT, 3)
      if (rawT >= 1) {
        profAnimRaf = 0
        prevProfAxisSnap = new Map(targetX)
        animProfAxisX = null
        return
      }
      const frame = new Map<MetricId, number>()
      for (const [id, tx] of targetX.entries()) {
        const sx = startSnap.get(id) ?? tx
        frame.set(id, sx + (tx - sx) * e)
      }
      prevProfAxisSnap = frame
      animProfAxisX = frame
      profAnimRaf = requestAnimationFrame(step)
    }
    profAnimRaf = requestAnimationFrame(step)
  })

  const displayProfileAxes = $derived<ProfileAxisPos[]>(
    profileOrder.map(id => ({
      id,
      x: (animProfAxisX ?? profileAxisXMap).get(id) ?? PAD2.l,
      label: METRIC_DEFS[id].short,
    })),
  )

  const displayProfileTraces = $derived.by(() => {
    const xMap = animProfAxisX
    if (!xMap) return profileTraces
    return profileTraces.map(tr => ({
      ...tr,
      segments: tr.segments.map(seg =>
        seg.map(nd => ({ ...nd, x: xMap.get(nd.metricId) ?? nd.x })),
      ),
    }))
  })

  // ── 3D Orbiting Pareto Cube (CLBG: Size × RAM × Speed) ─────────────────────
  let yaw = $state(-0.62)
  let pitch = $state(0.46)
  let dragging3d = $state(false)
  let drag3dX = 0
  let drag3dY = 0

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

  // ── Ranking Sidebar & Stat Ribbon Computations ─────────────────────────────
  interface RankedEntry {
    lang: HvLangRow
    primary: string
    sub: string
    barPct: number
    sortKey: number | null
  }

  function rankEntryFor(l: HvLangRow): RankedEntry {
    if (activeBenchmark) {
      const t = effTask(l, activeBenchmark.id)
      if (!t) return { lang: l, primary: '—', sub: 'not in dataset', barPct: 0, sortKey: null }
      const rawKey =
        t.primaryVal == null
          ? null
          : activeBenchmark.primaryMetric.lowerBetter
            ? -t.primaryVal
            : t.primaryVal
      return {
        lang: l,
        primary: t.primaryDisplay,
        sub: t.variant ?? t.secondaryDisplay ?? '',
        barPct: t.hv ?? 0,
        sortKey: rawKey,
      }
    }

    if (plotMode === 'profile') {
      let sum = 0
      let cnt = 0
      for (const mid of profileOrder) {
        const c = readLangMetric(l, mid, strictSafe)
        if (c.norm != null) {
          sum += c.norm
          cnt++
        }
      }
      if (cnt === 0 || (requireFullCov && cnt < profileOrder.length)) {
        return { lang: l, primary: '—', sub: 'missing axes', barPct: 0, sortKey: null }
      }
      const avg = +(sum / cnt).toFixed(1)
      return {
        lang: l,
        primary: avg.toFixed(1),
        sub: `${cnt}/${profileOrder.length} axes`,
        barPct: avg,
        sortKey: avg,
      }
    }

    if (plotMode === '3d') {
      if (!l.d1) return { lang: l, primary: '—', sub: 'no Numeric CLBG data', barPct: 0, sortKey: null }
      return {
        lang: l,
        primary: l.d1.hv.toFixed(1),
        sub: `${l.d1.fastestSpeed.toFixed(2)}× · ${Math.round(l.d1.geoMemMb)} MB · ${Math.round(l.d1.fastestGz)} B`,
        barPct: l.d1.hv,
        sortKey: l.d1.hv,
      }
    }

    const ev = composedEvalByLang.get(l.id)
    const rx = ev?.x ?? null
    const ry = ev?.y ?? null
    if (effRankSort === 'y') {
      if (!ry) return { lang: l, primary: '—', sub: 'not measured on Y', barPct: 0, sortKey: null }
      const covNote = ry.isIndex && ry.covCount < ry.covTotal ? `${ry.covCount}/${ry.covTotal} metrics` : ''
      const xNote = rx ? `${xSpec.title}: ${rx.text}` : ''
      return {
        lang: l,
        primary: ry.text,
        sub: [covNote, xNote].filter(Boolean).join(' · '),
        barPct: ry.norm,
        sortKey: ry.norm,
      }
    }
    if (effRankSort === 'x') {
      if (!rx) return { lang: l, primary: '—', sub: 'not measured on X', barPct: 0, sortKey: null }
      const covNote = rx.isIndex && rx.covCount < rx.covTotal ? `${rx.covCount}/${rx.covTotal} metrics` : ''
      const yNote = ry ? `${ySpec.title}: ${ry.text}` : ''
      return {
        lang: l,
        primary: rx.text,
        sub: [covNote, yNote].filter(Boolean).join(' · '),
        barPct: rx.norm,
        sortKey: rx.norm,
      }
    }
    if (!rx || !ry) return { lang: l, primary: '—', sub: 'missing X or Y', barPct: 0, sortKey: null }
    const comb = +((rx.norm + ry.norm) / 2).toFixed(1)
    return {
      lang: l,
      primary: `${ry.text}`,
      sub: `${xSpec.title}: ${rx.text} · ${comb.toFixed(0)}/100`,
      barPct: comb,
      sortKey: comb,
    }
  }

  const rankedEntries = $derived.by<RankedEntry[]>(() =>
    visibleLangs
      .map(rankEntryFor)
      .sort((a, b) => {
        if (a.sortKey == null && b.sortKey == null) return a.lang.label.localeCompare(b.lang.label)
        if (a.sortKey == null) return 1
        if (b.sortKey == null) return -1
        if (b.sortKey !== a.sortKey) return b.sortKey - a.sortKey
        return (effExec(b.lang) ?? -1) - (effExec(a.lang) ?? -1)
      }),
  )

  const lensLeader = $derived(rankedEntries.find(r => !r.lang.isIdeal && r.sortKey != null) ?? null)
  const dispRibbonEntry = $derived(dispTodayRow ? rankEntryFor(dispTodayRow) : null)
  const goalRibbonEntry = $derived(dispIdealRow ? rankEntryFor(dispIdealRow) : null)

  const pinnedLang = $derived(visibleLangs.find(l => l.id === pinnedLangId) ?? rankedEntries[0]?.lang ?? null)
  const hoveredLang = $derived(hoveredLangId ? visibleLangs.find(l => l.id === hoveredLangId) ?? null : null)
  const focusLang = $derived(hoveredLang ?? pinnedLang)

  const dispNumbersJump = $derived.by((): { tab: LedgerTab; label: string } => {
    if (activeBenchmark?.domain === 'd5') return { tab: 'proofs', label: '12 proofs ⊞' }
    if (ySet.includes('proofs') || xSet.includes('proofs') || xSet.includes('tcbLoc') || ySet.includes('tcbLoc')) {
      return { tab: 'proofs', label: '12 proofs ⊞' }
    }
    return { tab: 'elf', label: `${nativeSummary?.totalCount ?? 12} ELF64 ⊞` }
  })

  function focusReadout(l: HvLangRow): string {
    if (activeBenchmark) {
      const te = effTask(l, activeBenchmark.id)
      if (!te) return 'not measured on this benchmark'
      return `${te.primaryDisplay}${te.secondaryDisplay ? ` · ${te.secondaryDisplay}` : ''}`
    }
    if (plotMode === 'profile') {
      return profileOrder
        .map(mid => {
          const c = readLangMetric(l, mid, strictSafe)
          return c.raw != null ? `${METRIC_DEFS[mid].short} ${METRIC_DEFS[mid].fmt(c.raw)}` : null
        })
        .filter(Boolean)
        .join(' · ')
    }
    const ev = composedEvalByLang.get(l.id)
    const parts: string[] = []
    if (ev?.y) parts.push(`Y ${ySpec.title}: ${ev.y.text}`)
    if (ev?.x) parts.push(`X ${xSpec.title}: ${ev.x.text}`)
    return parts.join(' · ') || l.tierNote
  }

  // ── Master Scorecard State & Helpers ───────────────────────────────────────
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

  function heatLevel(v: number | null): number {
    if (v == null) return 0
    if (v >= 85) return 4
    if (v >= 72) return 3
    if (v >= 55) return 2
    return 1
  }
  function fmtHv(v: number | null): string {
    return v == null ? '—' : v.toFixed(1)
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
</script>

<section class="view-body">
  <!-- 1. Unified Control Bar: View Mode + 1-Click Presets + Safety Filter + Composable Axis / Profile Builder -->
  <div class="control-bar">
    <div class="ctrl-row">
      <div class="sw-group" role="tablist" aria-label="Choose plot visualization mode">
        <span class="kicker">PLOT:</span>
        <button
          type="button"
          class="sw-btn"
          class:active={!activeBenchmark && plotMode === '2d'}
          onclick={() => setMode('2d')}
        >2D Plot (X vs Y)</button>
        <button
          type="button"
          class="sw-btn"
          class:active={!activeBenchmark && plotMode === 'profile'}
          onclick={() => setMode('profile')}
        >Multi-Axis Profile</button>
        <button
          type="button"
          class="sw-btn"
          class:active={!activeBenchmark && plotMode === '3d'}
          onclick={() => setMode('3d')}
        >3D Cube</button>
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
          <button type="button" class="ext-chip quiet" onclick={() => pickBenchmark('')}>
            ✕ {activeBenchmark.name}
          </button>
        {:else if plotMode !== '3d'}
          <button
            type="button"
            class="filter-toggle"
            class:open={showComposer}
            onclick={() => (showComposer = !showComposer)}
          >
            {plotMode === 'profile' ? 'Axes' : 'Compose axes'} {showComposer ? '▴' : '▾'}
          </button>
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

    <!-- Composable Axis Tray (2D presets + drag/click X/Y sets, OR Profile custom axis order) -->
    {#if showComposer && plotMode !== '3d'}
      <div class="composer-tray">
        {#if plotMode === '2d'}
          <div class="preset-row">
            <span class="kicker">PRESETS:</span>
            {#each AXIS_PRESETS as p (p.id)}
              <button
                type="button"
                class="preset-btn mono"
                class:active={activePreset?.id === p.id}
                title={p.note}
                onclick={() => applyPreset(p.id)}
              >{p.label}</button>
            {/each}
          </div>

          <div class="axis-slots-row">
            <!-- Y axis drop slot -->
            <!-- svelte-ignore a11y_no_static_element_interactions -->
            <div
              class="axis-slot"
              class:over={dragOverSlot === 'y'}
              ondragover={ev => { ev.preventDefault(); dragOverSlot = 'y' }}
              ondragleave={() => { if (dragOverSlot === 'y') dragOverSlot = null }}
              ondrop={ev => onDropSlot(ev, 'y')}
            >
              <span class="slot-tag mono">Y:</span>
              {#each ySet as mid (mid)}
                <span
                  class="metric-pill mono"
                  draggable="true"
                  role="listitem"
                  ondragstart={ev => onDragStart(ev, mid, 'y')}
                  ondragend={onDragEnd}
                >
                  {METRIC_DEFS[mid].label}
                  {#if ySet.length > 1}
                    <button
                      type="button"
                      class="pill-rm"
                      aria-label={`Remove ${METRIC_DEFS[mid].label} from Y axis`}
                      onclick={() => removeMetricFrom('y', mid)}
                    >×</button>
                  {/if}
                </span>
              {/each}
              <span class="slot-kind mono">{ySet.length > 1 ? '0–100 index' : 'physical'}</span>
            </div>

            <!-- X axis drop slot -->
            <!-- svelte-ignore a11y_no_static_element_interactions -->
            <div
              class="axis-slot"
              class:over={dragOverSlot === 'x'}
              ondragover={ev => { ev.preventDefault(); dragOverSlot = 'x' }}
              ondragleave={() => { if (dragOverSlot === 'x') dragOverSlot = null }}
              ondrop={ev => onDropSlot(ev, 'x')}
            >
              <span class="slot-tag mono">X:</span>
              {#each xSet as mid (mid)}
                <span
                  class="metric-pill mono"
                  draggable="true"
                  role="listitem"
                  ondragstart={ev => onDragStart(ev, mid, 'x')}
                  ondragend={onDragEnd}
                >
                  {METRIC_DEFS[mid].label}
                  {#if xSet.length > 1}
                    <button
                      type="button"
                      class="pill-rm"
                      aria-label={`Remove ${METRIC_DEFS[mid].label} from X axis`}
                      onclick={() => removeMetricFrom('x', mid)}
                    >×</button>
                  {/if}
                </span>
              {/each}
              <span class="slot-kind mono">{xSet.length > 1 ? '0–100 index' : 'physical'}</span>
            </div>

            <button type="button" class="swap-btn mono" title="Swap X and Y axes" onclick={swapAxes}>⇄</button>
          </div>

          <div class="pool-row">
            <span class="kicker">ADD METRIC (DRAG OR CLICK Y/X):</span>
            {#if unusedMetrics.length === 0}
              <span class="mono muted" style="font-size:0.69rem">All 10 metrics assigned</span>
            {:else}
              {#each unusedMetrics as mid (mid)}
                <span
                  class="pool-pill mono"
                  draggable="true"
                  role="listitem"
                  ondragstart={ev => onDragStart(ev, mid, 'pool')}
                  ondragend={onDragEnd}
                >
                  <span>{METRIC_DEFS[mid].label}</span>
                  <button type="button" class="add-yx" title={`Add ${METRIC_DEFS[mid].label} to Y`} onclick={() => addMetricTo('y', mid)}>Y</button>
                  <button type="button" class="add-yx" title={`Add ${METRIC_DEFS[mid].label} to X`} onclick={() => addMetricTo('x', mid)}>X</button>
                </span>
              {/each}
            {/if}
          </div>
        {:else if plotMode === 'profile'}
          <div class="prof-row">
            <span class="kicker">AXIS ORDER (DRAG OR ‹ ›):</span>
            {#each profileOrder as mid, i (mid)}
              <!-- svelte-ignore a11y_no_static_element_interactions -->
              <span
                class="metric-pill mono"
                draggable="true"
                ondragstart={ev => onDragStart(ev, mid, 'profile')}
                ondragend={onDragEnd}
                ondragover={ev => ev.preventDefault()}
                ondrop={ev => onDropProfileChip(ev, i)}
              >
                {#if i > 0}
                  <button type="button" class="ord-arrow" aria-label={`Move ${METRIC_DEFS[mid].label} left`} onclick={() => moveProfileAxis(i, -1)}>‹</button>
                {/if}
                <span>{METRIC_DEFS[mid].label}</span>
                {#if i < profileOrder.length - 1}
                  <button type="button" class="ord-arrow" aria-label={`Move ${METRIC_DEFS[mid].label} right`} onclick={() => moveProfileAxis(i, 1)}>›</button>
                {/if}
                {#if profileOrder.length > 2}
                  <button type="button" class="pill-rm" aria-label={`Remove ${METRIC_DEFS[mid].label}`} onclick={() => toggleProfileAxis(mid)}>×</button>
                {/if}
              </span>
            {/each}
          </div>
          {#if inactiveProfileMetrics.length > 0}
            <div class="pool-row">
              <span class="kicker">ADD AXIS:</span>
              {#each inactiveProfileMetrics as mid (mid)}
                <button type="button" class="preset-btn mono" onclick={() => toggleProfileAxis(mid)}>
                  + {METRIC_DEFS[mid].label}
                </button>
              {/each}
            </div>
          {/if}
        {/if}
      </div>
    {/if}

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
          <button type="button" class="sq-toggle" class:on={requireFullCov} onclick={() => (requireFullCov = !requireFullCov)}>
            <span class="sq">{requireFullCov ? '✓' : ''}</span>
            Require all metrics in index
          </button>
          <button type="button" class="sq-toggle" class:on={strictSafe} onclick={() => (strictSafe = !strictSafe)}>
            <span class="sq">{strictSafe ? '✓' : ''}</span>
            Strict safe / no-FFI in Dynamic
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
        <div class="kicker">COMPOSABLE AXES (1 METRIC = PHYSICAL · 2+ = INDEX)</div>
        <p style="margin-bottom:0.3rem">
          Place any single metric on <strong>X</strong> or <strong>Y</strong> to plot real physical units (<code>×</code>, <code>MB</code>, <code>B</code>, <code>ms</code>, <code>req/s</code>, <code>%</code>, <code>T0–T4</code>) with automatic multi-point Pareto curves on co-measured pairs. Drop 2+ metrics on an axis to auto-compose a <strong>0–100 capability index</strong>.
        </p>
      </div>
      <div>
        <div class="kicker">BENCHMARKS → METRICS</div>
        <ul class="map-list">
          <li><strong>Numeric loops</strong> (CLBG · 10 tasks) → <code>Speed · Memory · Code Size</code></li>
          <li><strong>Dynamic &amp; parsing</strong> (PLB · 4 tasks) → <code>Speed · Memory</code></li>
          <li><strong>Cold Startup</strong> (PLB · helloworld) → <code>Startup · Idle RAM</code></li>
          <li><strong>Web I/O</strong> (TechEmpower R23 · 3 tasks) → <code>Web RPS · Web Tail</code></li>
          <li><strong>Formal Proofs</strong> (Vericoding + TCB) → <code>Proofs · Kernel LOC</code></li>
        </ul>
      </div>
      <div>
        <div class="kicker">SAFETY TIERS (T0–T4) &amp; DISP DATA</div>
        <ul class="tier-legend">
          {#each TIER_LEVELS as lvl}
            <li><span class="tmark" class:t4={lvl === 4}>T{lvl}</span> {TIER_EXPLAINERS[lvl].desc}</li>
          {/each}
        </ul>
        <p style="margin-top:0.3rem">
          Click any row in a benchmark table to view its source code inline; <code>⊞</code> jumps to Disp’s
          <button type="button" class="inline-ev-btn" onclick={() => openLedger('elf')}>Self-Run Ledger</button>
          below.
        </p>
      </div>
    </div>
  {/if}

  <!-- 2. Studio Grid: Interactive Plot (2D Composable / Multi-Axis Profile / 3D Cube) + Reactive Ranking Sidebar -->
  <div class="studio-grid">
    <div class="plot-panel" bind:this={plotPanelEl}>
      <div class="plot-head">
        <div class="plot-head-top">
          <div class="plot-title mono">
            {#if plotMode === '2d' || activeBenchmark}
              {plot2dMeta.title}
              <InfoTip
                align="left"
                title={activeBenchmark ? activeBenchmark.name : plot2dMeta.title}
                text={activeBenchmark
                  ? `${activeBenchmark.summary} Measures: ${activeBenchmark.measuredDims.join(', ')}.`
                  : plot2dMeta.why}
              />
            {:else if plotMode === 'profile'}
              Multi-Axis Capability Profile ({profileOrder.length} axes · custom order)
              <InfoTip
                align="left"
                title="Multi-Axis Profile"
                text="Each vertical bar is one metric normalized 0–100 (higher = better). Reorder axes in the bar above to place any two dimensions side by side and inspect their correlation."
              />
            {:else}
              3D Pareto Cube · Code Size × RAM × Speed (10 Numeric tasks)
            {/if}
          </div>
          <div class="plot-quick">
            {#if activeBenchmark}
              <button type="button" class="mini-btn back-chip" onclick={() => pickBenchmark('')}>← Back to composer</button>
              {#if activeBenchmark.domain === 'd1'}
                <button
                  type="button"
                  class="mini-btn"
                  class:active={singleBmAxis === 'ss'}
                  onclick={() => { singleBmAxis = 'ss'; pushUrlState() }}
                >Speed×Size</button>
                <button
                  type="button"
                  class="mini-btn"
                  class:active={singleBmAxis === 'sm'}
                  onclick={() => { singleBmAxis = 'sm'; pushUrlState() }}
                >Speed×RAM</button>
              {/if}
            {/if}
          </div>
        </div>
        <div class="plot-hint">
          {#if plotMode === '2d' || activeBenchmark}
            {plot2dMeta.why}
          {:else if plotMode === 'profile'}
            Every axis is normalized 0–100 (higher = better). Hover or click any language to inspect its exact physical values across all {profileOrder.length} axes.
          {:else}
            Drag to orbit the 10 Numeric benchmarks that co-measure Speed, RAM, and Code Size simultaneously.
          {/if}
        </div>
      </div>

      {#if plotMode === '2d' || activeBenchmark}
        <svg class="plot-svg" viewBox={`0 0 ${W2} ${H2}`} role="img" aria-label={plot2dMeta.title}>
          {#each plot2dMeta.yTicks as t}
            {@const y = px2Y(t)}
            <line x1={PAD2.l} y1={y} x2={W2 - PAD2.r} y2={y} class="gridline" />
            <text x={PAD2.l - 8} y={y + 3.5} text-anchor="end" class="ax-tick">{plot2dMeta.fmtY(t)}</text>
          {/each}
          {#each plot2dMeta.xTicks as t}
            {@const x = px2X(t)}
            <line x1={x} y1={PAD2.t} x2={x} y2={H2 - PAD2.b} class="gridline" />
            <text x={x} y={H2 - PAD2.b + 15} text-anchor="middle" class="ax-tick">{plot2dMeta.fmtX(t)}</text>
          {/each}

          <text x={W2 / 2} y={H2 - 6} text-anchor="middle" class="ax-title">{plot2dMeta.xLabel}</text>
          <text x={14} y={H2 / 2} transform={`rotate(-90 14 ${H2 / 2})`} text-anchor="middle" class="ax-title">{plot2dMeta.yLabel}</text>

          <text
            x={plot2dMeta.idealRight ? W2 - PAD2.r - 4 : PAD2.l + 6}
            y={PAD2.t + 12}
            text-anchor={plot2dMeta.idealRight ? 'end' : 'start'}
            class="ax-ideal"
          >{plot2dMeta.idealText}</text>

          {#if plot2dMeta.showDispTcbLine && dispTodayRow?.d5.tcbLoc}
            {@const xDisp = px2X(dispTodayRow.d5.tcbLoc)}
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
            {@const baseOpacity = active ? 1 : c.lang.isDisp ? 0.96 : c.isKey ? 0.68 : 0.24}
            {@const opacity = baseOpacity * c.alpha}
            <g
              class="pt-g"
              class:exiting={c.exiting}
              role="button"
              tabindex={c.exiting ? -1 : 0}
              aria-label={`Inspect ${c.lang.label}`}
              {opacity}
              onmouseenter={() => { if (!c.exiting) hoveredLangId = c.lang.id }}
              onmouseleave={() => { if (hoveredLangId === c.lang.id) hoveredLangId = null }}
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
                    r={active ? 4.5 : isEnd ? 3.4 : 2.3}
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

      {:else if plotMode === 'profile'}
        <svg class="plot-svg" viewBox={`0 0 ${W2} ${H2}`} role="img" aria-label="Multi-Axis Capability Profile">
          {#each [0, 25, 50, 75, 100] as yv}
            {@const y = profY(yv)}
            <line x1={PAD2.l} y1={y} x2={W2 - PAD2.r} y2={y} class="gridline" />
            <text x={PAD2.l - 8} y={y + 3.5} text-anchor="end" class="ax-tick">{yv}</text>
          {/each}

          {#each displayProfileAxes as ax (ax.id)}
            <line x1={ax.x} y1={PAD2.t} x2={ax.x} y2={H2 - PAD2.b} class="prof-axis" />
            <text x={ax.x} y={H2 - PAD2.b + 16} text-anchor="middle" class="ax-title">{ax.label}</text>
          {/each}

          <text x={W2 - PAD2.r} y={11} text-anchor="end" class="ax-ideal">↑ HIGHER = BETTER ON EVERY AXIS (0–100)</text>

          {#each displayProfileTraces as tr (tr.lang.id)}
            {@const col = familyColor(tr.lang.family)}
            {@const isPin = pinnedLang?.id === tr.lang.id}
            {@const isHov = hoveredLang?.id === tr.lang.id}
            {@const active = isPin || isHov}
            {@const op = active ? 1 : tr.lang.isDisp ? 0.96 : tr.isKey ? 0.34 : 0.09}
            <g
              class="pt-g"
              role="button"
              tabindex="0"
              aria-label={`Inspect ${tr.lang.label}`}
              opacity={op}
              onmouseenter={() => (hoveredLangId = tr.lang.id)}
              onmouseleave={() => { if (hoveredLangId === tr.lang.id) hoveredLangId = null }}
              onclick={() => (pinnedLangId = tr.lang.id)}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pinnedLangId = tr.lang.id } }}
            >
              {#each tr.segments as seg}
                {#if seg.length > 1}
                  <polyline
                    points={seg.map(nd => `${nd.x.toFixed(1)},${nd.y.toFixed(1)}`).join(' ')}
                    fill="none"
                    stroke={col}
                    stroke-width={active ? 2.8 : tr.lang.isDisp ? 2.4 : 1.25}
                    stroke-dasharray={tr.lang.isIdeal ? '5 3' : undefined}
                    stroke-linecap="round"
                    stroke-linejoin="round"
                  />
                {/if}
                {#each seg as nd}
                  {#if tr.lang.isDisp}
                    <rect
                      x={nd.x - (active ? 4.5 : 3.6)}
                      y={nd.y - (active ? 4.5 : 3.6)}
                      width={active ? 9 : 7.2}
                      height={active ? 9 : 7.2}
                      fill={tr.lang.isIdeal ? 'var(--bg)' : col}
                      stroke={tr.lang.isIdeal ? col : isPin ? 'var(--fg)' : 'var(--bg)'}
                      stroke-width="1.4"
                    />
                  {:else}
                    <circle
                      cx={nd.x}
                      cy={nd.y}
                      r={active ? 4.2 : tr.isKey ? 2.5 : 1.8}
                      fill={col}
                      stroke={isPin ? 'var(--fg)' : 'none'}
                      stroke-width="1.4"
                    />
                  {/if}
                  {#if active}
                    <text x={nd.x} y={nd.y - 8} text-anchor="middle" class="pt-lbl bold">{nd.rawText}</text>
                  {/if}
                {/each}
              {/each}
            </g>
          {/each}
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
              onmouseleave={() => { if (hoveredLangId === p.lang.id) hoveredLangId = null }}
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

      <!-- Compact 1-Line Headline Ribbon -->
      <div class="stat-ribbon">
        <div class="rib-item">
          <span class="kicker">TOP ({TIER_EXPLAINERS[minTier].short}+)</span>
          {#if lensLeader}
            <LangLogo id={lensLeader.lang.id} size={15} />
            <strong class="mono">{lensLeader.primary}</strong>
            <span>{lensLeader.lang.label}</span>
          {:else}
            <strong class="mono muted">—</strong>
          {/if}
        </div>
        {#if dispTodayRow && dispRibbonEntry}
          <div class="rib-item">
            <span class="kicker">
              DISP TODAY
              <InfoTip
                title="Disp (today) — Honest Measurement Policy"
                text="Compiled end-to-end from .disp to standalone zero-libc Linux x86-64 ELF64 binaries: 10/10 CLBG Numeric tasks (calibrated via matched-algorithm / matched-thread gcc -O3 -fopenmp C; direct gzipped .disp code size), kernel-checked IO Startup, and the 471-LOC Lean/Rocq-proved kernel (12/12 proof pilot)."
              />
            </span>
            <LangLogo id="disp-today" size={15} />
            <strong class="mono" class:ok={dispRibbonEntry.primary !== '—'} class:muted={dispRibbonEntry.primary === '—'}>
              {dispRibbonEntry.primary === '—' ? 'unmeasured' : dispRibbonEntry.primary}
            </strong>
            <button type="button" class="inline-ev-btn" onclick={() => openLedger(dispNumbersJump.tab)}>
              {dispNumbersJump.label}
            </button>
          </div>
        {/if}
        {#if dispIdealRow && goalRibbonEntry}
          <div class="rib-item">
            <span class="kicker">
              GOAL
              <InfoTip
                align="right"
                title="Disp (goal) — Unmeasured Target"
                text="Unmeasured north-star target: clean Disp specs compiling to native AOT matching/beating C and Rust with proofs on the 471-LOC kernel. Hidden from rankings by default."
              />
            </span>
            <strong class="mono info">{goalRibbonEntry.primary}</strong>
            <button
              type="button"
              class="inline-ev-btn"
              title="Toggle Disp (goal) target on the plot and scorecard"
              onclick={() => (showIdeal = !showIdeal)}
            >{showIdeal ? 'Hide' : 'Show'}</button>
          </div>
        {/if}
      </div>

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

    <!-- Reactive Ranking Sidebar -->
    <aside class="rank-panel">
      <div class="rank-top">
        <span class="mono bold">
          {#if activeBenchmark}
            {activeBenchmark.name}
          {:else if plotMode === 'profile'}
            Profile Average
          {:else if plotMode === '3d'}
            3D Numeric Balance
          {:else}
            {effRankSort === 'y' ? ySpec.title : effRankSort === 'x' ? xSpec.title : '2D Combined'}
          {/if}
        </span>
        {#if !activeBenchmark && plotMode === '2d'}
          <div class="sort-pills mono" role="group" aria-label="Sort sidebar by">
            <button type="button" class="sp-btn" class:on={effRankSort === 'y'} onclick={() => (rankSortMode = 'y')}>Y</button>
            <button type="button" class="sp-btn" class:on={effRankSort === 'combined'} onclick={() => (rankSortMode = 'combined')}>Y+X</button>
            <button type="button" class="sp-btn" class:on={effRankSort === 'x'} onclick={() => (rankSortMode = 'x')}>X</button>
          </div>
        {:else}
          <span class="mono muted rank-unit">{activeBenchmark ? activeBenchmark.primaryMetric.label : '0–100'}</span>
        {/if}
      </div>
      <div class="rank-sub muted">
        {#if activeBenchmark}
          {activeBenchmark.baselineLabel}
        {:else if plotMode === 'profile'}
          Mean across {profileOrder.length} active profile axes
        {:else if plotMode === '3d'}
          Size × RAM × Speed (10 Numeric tasks)
        {:else}
          {effRankSort === 'y'
            ? `Ranked by Y: ${ySpec.title}`
            : effRankSort === 'x'
              ? `Ranked by X: ${xSpec.title}`
              : `Combined normalized Y (${ySpec.title}) + X (${xSpec.title})`}
        {/if}
      </div>

      <div class="rank-list">
        {#each (belowFoldReady ? rankedEntries : rankedEntries.slice(0, 10)) as entry, idx (entry.lang.id)}
          {@const l = entry.lang}
          {@const bmTask = activeBenchmark ? effTask(l, activeBenchmark.id) : null}
          <div
            class="rank-row"
            class:pinned={pinnedLang?.id === l.id}
            role="button"
            tabindex="0"
            onmouseenter={() => (hoveredLangId = l.id)}
            onmouseleave={() => { if (hoveredLangId === l.id) hoveredLangId = null }}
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
                    >{bmTask.provenance.label}</a>
                  {:else}
                    <button
                      type="button"
                      class="ev-link local mono"
                      onclick={ev => {
                        ev.stopPropagation()
                        openLedger(activeBenchmark?.domain === 'd5' ? 'proofs' : 'elf')
                      }}
                    >{bmTask.provenance.label} ⊞</button>
                  {/if}
                </div>
              {:else if entry.sub}
                <div class="rank-subline muted">
                  {entry.sub}{#if plotMode === '2d' && !plottedLangIds.has(l.id)}<span class="off-plot"> · not on plot</span>{/if}
                </div>
              {/if}
            </div>
            <span class="mono r rank-val" class:ok={l.isDisp}>{entry.primary}</span>
            {#if entry.barPct > 0}
              <span class="rank-bar" style={`width:${Math.min(100, entry.barPct)}%;background:${familyColor(l.family)}`}></span>
            {/if}
          </div>
        {/each}
      </div>
    </aside>
  </div>

  <!-- 3. Benchmarks & Category Winners (Inline Animated Accordion) -->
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

    <!-- 4. Measurement-First Master Scorecard (Chunked on 2nd Macrotask During View Transitions) -->
    {#if showScorecard}
      <div class="sec-block scorecard-block">
        <div class="sec-head">
          <span>MEASUREMENT SCORECARD · 6 PHYSICAL QUANTITIES (CLICK ANY ROW TO HIGHLIGHT ON PLOT)</span>
          <div class="sc-head-right">
            <span class="mono muted">{scorecardLangs.length} languages</span>
            <div class="mode-switch" role="group" aria-label="Scorecard cell display">
              <button type="button" class="mini-btn" class:active={scorecardMode === 'units'} onclick={() => (scorecardMode = 'units')}>Real units</button>
              <button type="button" class="mini-btn" class:active={scorecardMode === 'scores'} onclick={() => (scorecardMode = 'scores')}>0–100 scores</button>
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
                  onclick={() => (pinnedLangId = l.id)}
                >
                  <td>
                    <span class="sc-lang-cell">
                      <LangLogo id={l.id} size={16} />
                      <span class="mono" class:disp-bold={l.isDisp}>{l.label}</span>
                    </span>
                  </td>
                  <td class="mono"><span class="tmark" class:t4={l.tier === 4}>T{l.tier}</span></td>
                  <td class="r mono" data-heat={heatLevel(qSpd.score)} title={scorecardCellTitle(l, 'speed')}>
                    {#if l.isDisp && qSpd.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('elf') }}>{scorecardCellDisplay(l, 'speed')}</button>
                    {:else}
                      {scorecardCellDisplay(l, 'speed')}{#if d3?.unsafePresent}<span class="audit-star" title={strictSafe ? 'Unsafe/FFI entries excluded' : 'Includes unsafe/FFI entry in Dynamic; toggle Strict safe in Filters to audit'}>*</span>{/if}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qMem.score)} title={scorecardCellTitle(l, 'memory')}>
                    {#if l.isDisp && qMem.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('elf') }}>{scorecardCellDisplay(l, 'memory')}</button>
                    {:else}
                      {scorecardCellDisplay(l, 'memory')}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qSz.score)} title={scorecardCellTitle(l, 'conciseness')}>
                    {#if l.isDisp && qSz.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('elf') }}>{scorecardCellDisplay(l, 'conciseness')}</button>
                    {:else}
                      {scorecardCellDisplay(l, 'conciseness')}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qSt.score)} title={scorecardCellTitle(l, 'startup')}>
                    {#if l.isDisp && qSt.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('elf') }}>{scorecardCellDisplay(l, 'startup')}</button>
                    {:else}
                      {scorecardCellDisplay(l, 'startup')}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qWeb.score)} title={scorecardCellTitle(l, 'web')}>
                    {scorecardCellDisplay(l, 'web')}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qTr.score)} title={scorecardCellTitle(l, 'trust')}>
                    {#if l.d5.hv != null && l.d5.hv > 0}
                      {#if l.isDisp}
                        <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('proofs') }}>{scorecardCellDisplay(l, 'trust')}</button>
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
          Cell tint shows each measurement's <strong>0–100</strong> normalized score (darker green = closer to ideal); hover any cell for sub-details or flip to <strong>0–100 scores</strong>.
          <code>—</code> = unmeasured in that external corpus; <code>*</code> = includes an <code>unsafe</code>/FFI Dynamic entry.
        </div>
      </div>

      <!-- 5. Integrated Disp Self-Run Ledger & Methodology -->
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

  /* 1. Control Bar & Composable Axis Tray */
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
    gap: 0.45rem 0.6rem;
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
    max-width: 225px;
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

  .ext-chip {
    display: inline-flex;
    align-items: center;
    padding: 0.14rem 0.45rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.69rem;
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

  /* Composable Axis Tray */
  .composer-tray {
    margin-top: 0.46rem;
    padding-top: 0.48rem;
    border-top: 1px dashed var(--border-strong);
    display: flex;
    flex-direction: column;
    gap: 0.42rem;
  }
  .preset-row,
  .pool-row,
  .prof-row {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.3rem 0.4rem;
  }
  .preset-btn {
    font-size: 0.68rem;
    padding: 0.14rem 0.46rem;
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg-muted);
  }
  .preset-btn:hover { color: var(--fg); border-color: var(--border-strong); }
  .preset-btn.active {
    border-color: var(--accent);
    color: var(--fg);
    background: color-mix(in oklab, var(--accent) 10%, var(--bg));
    font-weight: 600;
  }

  .axis-slots-row {
    display: grid;
    grid-template-columns: minmax(0, 1.35fr) minmax(0, 1fr) auto;
    gap: 0.45rem;
    align-items: stretch;
  }
  @media (max-width: 820px) {
    .axis-slots-row { grid-template-columns: minmax(0, 1fr); }
  }
  .axis-slot {
    border: 1px dashed var(--border-strong);
    background: var(--bg);
    padding: 0.28rem 0.48rem;
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.28rem;
    min-height: 30px;
    transition: border-color 0.12s, background 0.12s;
  }
  .axis-slot.over {
    border-style: solid;
    border-color: var(--accent);
    background: color-mix(in oklab, var(--accent) 8%, var(--bg));
  }
  .slot-tag { font-size: 0.68rem; font-weight: 700; color: var(--fg-faint); margin-right: 0.15rem; }
  .slot-kind { font-size: 0.63rem; color: var(--accent); margin-left: auto; opacity: 0.85; }

  .metric-pill {
    display: inline-flex;
    align-items: center;
    gap: 0.24rem;
    padding: 0.08rem 0.38rem;
    border: 1px solid var(--accent);
    background: color-mix(in oklab, var(--accent) 8%, var(--bg-elev));
    color: var(--fg);
    font-size: 0.69rem;
    cursor: grab;
    user-select: none;
  }
  .pill-rm {
    font-size: 0.78rem;
    line-height: 1;
    color: var(--fg-muted);
    padding: 0 0.08rem;
  }
  .pill-rm:hover { color: var(--warn, #e11d48); }
  .ord-arrow {
    font-size: 0.78rem;
    line-height: 1;
    color: var(--fg-muted);
    padding: 0 0.1rem;
  }
  .ord-arrow:hover { color: var(--accent); }

  .swap-btn {
    border: 1px solid var(--border-strong);
    background: var(--bg);
    color: var(--fg-muted);
    padding: 0 0.55rem;
    font-size: 0.82rem;
    min-height: 30px;
  }
  .swap-btn:hover { border-color: var(--accent); color: var(--accent); }

  .pool-pill {
    display: inline-flex;
    align-items: center;
    gap: 0.22rem;
    padding: 0.08rem 0.34rem;
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg-muted);
    font-size: 0.68rem;
    cursor: grab;
    user-select: none;
  }
  .add-yx {
    font-size: 0.61rem;
    font-weight: 700;
    padding: 0.02rem 0.26rem;
    border: 1px solid var(--border-strong);
    background: var(--bg-elev);
    color: var(--fg-muted);
  }
  .add-yx:hover {
    border-color: var(--accent);
    background: var(--accent);
    color: #fff;
  }

  .filter-drawer {
    margin-top: 0.5rem;
    padding-top: 0.5rem;
    border-top: 1px dashed var(--border-strong);
    display: flex;
    flex-direction: column;
    gap: 0.45rem;
  }
  .filter-group { display: flex; flex-wrap: wrap; align-items: center; gap: 0.5rem 0.85rem; }
  .sq-toggle { display: inline-flex; align-items: center; gap: 0.35rem; font-size: 0.75rem; color: var(--fg-muted); }
  .sq-toggle:hover, .sq-toggle.on { color: var(--fg); }
  .sq {
    width: 12px; height: 12px; flex-shrink: 0; border: 1px solid var(--border-strong);
    display: inline-flex; align-items: center; justify-content: center; font-size: 9px; line-height: 1;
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
  .map-list, .tier-legend {
    list-style: none; padding: 0; margin: 0.24rem 0 0; color: var(--fg-muted);
    display: flex; flex-direction: column; gap: 0.2rem;
  }
  .map-list strong { color: var(--fg); }

  /* 2. Studio Grid */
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
  .prof-axis { stroke: var(--border-strong); stroke-width: 1.3; }
  .cube-edge { stroke: var(--border-strong); stroke-width: 0.9; opacity: 0.55; }
  .ax-tick { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 9.5px; }
  .ax-title { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.2px; letter-spacing: 0.04em; }
  .ax-ideal { fill: var(--ok); font-family: var(--font-mono); font-size: 8.8px; font-weight: 600; letter-spacing: 0.04em; }
  .pt-g { cursor: pointer; }
  .pt-g.exiting { pointer-events: none; }
  .pt-lbl { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; pointer-events: none; paint-order: stroke; stroke: var(--bg-elev); stroke-width: 3.2px; stroke-linejoin: round; }
  .pt-lbl.bold { fill: var(--fg); font-weight: 600; }
  .pt-lbl.disp-lbl { fill: var(--ok); font-weight: 700; }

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
  .rib-item { display: inline-flex; flex-wrap: nowrap; align-items: baseline; gap: 0.28rem; white-space: nowrap; min-width: 0; }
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
  .focus-vals { min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .sc-lang-cell { display: inline-flex; align-items: center; gap: 0.42rem; white-space: nowrap; }

  /* Reactive Sidebar */
  .rank-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.6rem 0.78rem;
    max-height: 558px;
    overflow-y: auto;
    contain: layout paint;
  }
  .rank-top { display: flex; justify-content: space-between; align-items: center; gap: 0.4rem; font-size: 0.78rem; }
  .rank-unit { font-size: 0.68rem; text-transform: uppercase; }
  .sort-pills { display: inline-flex; gap: 0.16rem; }
  .sp-btn {
    font-size: 0.64rem;
    padding: 0.06rem 0.32rem;
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg-muted);
  }
  .sp-btn.on { border-color: var(--accent); color: var(--fg); font-weight: 600; }
  .rank-sub {
    font-size: 0.68rem;
    padding-bottom: 0.4rem;
    margin-top: 0.2rem;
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
  .rank-name { display: flex; align-items: center; gap: 0.28rem; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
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

  /* Scorecard */
  .sec-block { margin-top: 1.45rem; content-visibility: auto; contain-intrinsic-size: 560px; }
  .sec-head {
    display: flex; flex-wrap: wrap; justify-content: space-between; align-items: baseline; gap: 0.5rem;
    font-family: var(--font-mono); font-size: 0.72rem; letter-spacing: 0.05em; color: var(--fg-muted);
    border-bottom: 1px solid var(--border-strong); padding-bottom: 0.45rem; margin-bottom: 0.55rem;
  }
  .sc-head-right { display: inline-flex; flex-wrap: wrap; align-items: center; gap: 0.65rem; }
  .mode-switch { display: inline-flex; gap: 0.22rem; }
  .ev-link { display: inline-block; color: var(--accent-2); text-decoration: none; font-size: 0.72rem; }
  .ev-link:hover { text-decoration: underline; }
  .ev-link.local { color: var(--ok); }

  .tbl-wrap { overflow-x: auto; border: 1px solid var(--border); }
  table.data-tbl { width: 100%; border-collapse: collapse; font-size: 0.79rem; }
  table.data-tbl th {
    text-align: left; padding: 0.52rem 0.62rem; font-family: var(--font-mono); font-size: 0.68rem;
    font-weight: 600; text-transform: uppercase; letter-spacing: 0.04em; color: var(--fg-faint);
    border-bottom: 1px solid var(--border-strong); white-space: nowrap; cursor: pointer;
  }
  table.data-tbl th.r { text-align: right; }
  table.data-tbl th:hover { color: var(--fg); }
  table.data-tbl td { padding: 0.46rem 0.62rem; border-bottom: 1px solid var(--border); }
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
