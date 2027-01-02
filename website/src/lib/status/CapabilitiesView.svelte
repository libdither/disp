<script lang="ts">
  import WheelPicker from '$lib/components/WheelPicker.svelte'
  import Evidence from './Evidence.svelte'
  import { onMount, tick, untrack } from 'svelte'
  import { MediaQuery } from 'svelte/reactivity'
  import { pushState } from '$app/navigation'
  import { isInViewTransition } from '$lib/afterTransition'
  import rawSummary from '$lib/status/lang-hypervolume.json'
  import ComparisonLink from './ComparisonLink.svelte'
  import NearbyLanguages from './NearbyLanguages.svelte'
  import { nearbyLanguages } from './chart-picking'
  import InfoTip from '$lib/status/InfoTip.svelte'
  import LangLogo from '$lib/status/LangLogo.svelte'
  import BenchmarkExplorer from '$lib/status/BenchmarkExplorer.svelte'
  import CrossoverView from '$lib/status/CrossoverView.svelte'
  import CodeModal, { type CodeModalTarget } from '$lib/status/CodeModal.svelte'
  import DotInspectorModal, { type DotInspectorState } from '$lib/status/DotInspectorModal.svelte'
  import { prefetchLangBundle } from '$lib/status/bench-source-loader'
  import {
    buildFrontierInspectorState,
    buildSingleBenchmarkInspectorState,
    buildSinglePointInspectorState,
    loadFrontierDetails,
    singlePointNeedsFrontierDetails,
  } from '$lib/status/dot-inspector-data'
  import {
    DEEMPHASIS_WEIGHTS,
    createCurvedLayoutCache,
    smoothCurvePath,
    type CurvedPlotLayout,
    type CurvedPlotLayoutOptions,
    type LangVisualMeta,
  } from '$lib/status/curved-labels'
  import {
    UNIT_ZOOM,
    acceptsPointerPreview,
    buildCurveAnimTracks,
    clampZoomWindow,
    computeReversibleDuration,
    computeSheetTransform,
    createPointerPreviewState,
    easeOutCubic,
    evalCurveAnimTracks,
    isUnitZoom,
    maxTrackDisplacement,
    panZoomWindow,
    polylinePathD,
    recordPointerMove,
    resolveActiveDotIdx,
    stepPlotSelectionDot,
    suppressPointerPreview,
    toCommittedZoom,
    zoomFactorOf,
    zoomWindowAt,
    type AnimCurveLike,
    type PlotSelection,
    type ZoomWindow,
  } from '$lib/status/zoom-state'
  import DispLedgerSection, { type LedgerTab } from '$lib/status/DispLedgerSection.svelte'
  import {
    AMORTIZATION_PRESETS,
    computeAmortizedTime,
    extractAmortizationProfile,
    fmtDurationSec,
    rankLanguagesAmortized,
    resolveBaselineSpeed,
    type AmortizationParams,
    type AmortizationPreset,
    type AmortizationPresetId,
    type AmortizationProfile,
    type CrossoverSweepAxis,
  } from '$lib/status/amortization'
  import {
    ALL_METRIC_IDS,
    AXIS_PRESETS,
    DEFAULT_PROFILE_ORDER,
    DEFAULT_X_SET,
    DEFAULT_Y_SET,
    METRIC_DEFS,
    applyZoomWindow,
    autoFitDomain,
    buildAxisSpec,
    detectParetoPair,
    evalAxisSet,
    mapAxisCoord,
    niceLinearTicks,
    niceLogTicks,
    parseMetricList,
    readLangMetric,
    sameMetricSet,
    type MetricId,
    type PlotViewMode,
  } from '$lib/status/axis-composer'
  import {
    ASSURANCE_THRESHOLDS,
    ASSURANCE_THRESHOLD_LABELS,
    type AssuranceThreshold,
    type BenchmarkTaskMeta,
    type BenchmarkVariantRow,
    type BenchmarkVariantsPayload,
    type DomainId,
    type FamilyId,
    type FrontierDetailsPayload,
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

  // Split below-the-fold hydration across macrotasks during in-app transitions so no single LongTask spikes > 500 ms.
  let labelsReady = $state(!isInViewTransition())
  let scorecardReady = $state(!isInViewTransition())
  $effect(() => {
    if (!belowFoldReady) {
      labelsReady = false
      scorecardReady = false
      return
    }
    if (labelsReady && scorecardReady) return
    const id1 = setTimeout(() => {
      labelsReady = true
    }, 0)
    const id2 = setTimeout(() => {
      scorecardReady = true
    }, 40)
    return () => {
      clearTimeout(id1)
      clearTimeout(id2)
    }
  })
  const showCurvedLabels = $derived(belowFoldReady && labelsReady)
  const showScorecard = $derived(belowFoldReady && scorecardReady)

  const summary = rawSummary as unknown as StatusSummaryPayload
  const allLangs = summary.languages
  const qualities = summary.qualities
  const domains = summary.domains
  const benchmarks = summary.benchmarks
  const domainById = new Map(domains.map(d => [d.id, d]))
  const benchmarkById = new Map(benchmarks.map(b => [b.id, b]))
  const qualityById = new Map(qualities.map(q => [q.id, q]))

  const FAMILIES: { id: FamilyId; label: string; color: string }[] = [
    { id: 'disp', label: 'Disp', color: '#10b981' },
    { id: 'verified', label: 'Formal Provers', color: '#14b8a6' },
    { id: 'systems', label: 'Systems', color: '#3b82f6' },
    { id: 'functional', label: 'Functional', color: '#8b5cf6' },
    { id: 'compiled-gc', label: 'Compiled GC', color: '#06b6d4' },
    { id: 'jit', label: 'JIT / VM', color: '#f59e0b' },
    { id: 'scripting', label: 'Scripting', color: '#ec4899' },
  ]
  const familyColor = (fam: string) => FAMILIES.find(f => f.id === fam)?.color ?? '#64748b'
  const KEY_CURVES = new Set([
    'disp-today', 'disp-ideal', 'nim', 'zig', 'crystal', 'c', 'rust', 'go',
    'csharp', 'java', 'ocaml', 'haskell', 'julia', 'python', 'ruby', 'javascript', 'typescript',
    'lean4', 'dafny', 'verus', 'blood', 'cakeml', 'omega', 'rattle', 'bend2',
  ])

  // ── Composable Plot State: 2D (Y set vs X set) · Multi-Axis Profile · 3D Cube · Single Benchmark ──
  let plotMode = $state<PlotViewMode>('2d')
  let ySet = $state<MetricId[]>([...DEFAULT_Y_SET])
  let xSet = $state<MetricId[]>([...DEFAULT_X_SET])
  let profileOrder = $state<MetricId[]>([...DEFAULT_PROFILE_ORDER])
  let activeBenchmarkId = $state<string>('')
  let singleBmAxis = $state<'ss' | 'sm'>('ss')
  let rankSortMode = $state<'auto' | 'y' | 'x' | 'combined'>('auto')

  const chartTypes = [
    { id: '2d', label: 'Scatter', path: 'M3 3v14h14M7 11h.5v.5H7zM10 7h.5v.5H10zM14 9h.5v.5H14zM16 4h.5v.5H16z' },
    { id: 'profile', label: 'Profile', path: 'M3 3v14m7-14v14m7-14v14M3 12l7-6 7 3M3 7l7 7 7-2' },
    { id: '3d', label: '3D', path: 'M10 2l7 4v8l-7 4-7-4V6zM3 6l7 4 7-4m-7 4v8' },
    { id: 'crossover', label: 'Crossover', path: 'M3 16L17 4M3 11L17 12' },
  ] as const

  // Crossover amortization state
  let crossoverPresetId = $state<AmortizationPresetId | null>(AMORTIZATION_PRESETS[0]!.id)
  let crossoverParams = $state<AmortizationParams>({ ...AMORTIZATION_PRESETS[0]!.params })
  let crossoverSweep = $state<CrossoverSweepAxis>(AMORTIZATION_PRESETS[0]!.defaultSweep)
  let crossoverAssuranceFloor = $state<boolean>(false)

  function selectCrossoverPreset(preset: AmortizationPreset) {
    crossoverPresetId = preset.id
    crossoverParams = { ...preset.params }
    crossoverSweep = preset.defaultSweep
    crossoverAssuranceFloor = preset.minAssurance >= 65
  }

  function updateCrossoverParams(next: AmortizationParams) {
    crossoverParams = next
    const matched = AMORTIZATION_PRESETS.find(
      p =>
        p.params.edits === next.edits &&
        p.params.runs === next.runs &&
        Math.abs(p.params.workSec - next.workSec) < 1e-6 &&
        (p.minAssurance >= 65) === crossoverAssuranceFloor,
    )
    crossoverPresetId = matched?.id ?? null
  }
  type Drawer = 'axes' | 'filters' | 'guide' | 'rankings'
  let drawer = $state<Drawer | null>(null)
  let rankingsSearch = $state('')
  let rankingsSearchEl = $state<HTMLInputElement | null>(null)
  let rankingsDialogEl = $state<HTMLDialogElement | null>(null)
  function closeRankingsDrawer() {
    if (drawer === 'rankings') drawer = null
    rankingsSearch = ''
    pointerPreview = suppressPointerPreview(pointerPreview)
    pointerHover = null
  }
  function toggleDrawer(next: Drawer) {
    if (drawer === 'rankings' && next === 'rankings') {
      closeRankingsDrawer()
      return
    }
    drawer = drawer === next ? null : next
  }

  $effect(() => {
    const dlg = rankingsDialogEl
    if (!dlg) return
    if (drawer === 'rankings') {
      if (!dlg.open) dlg.showModal()
      void tick().then(() => rankingsSearchEl?.focus({ preventScroll: true }))
    } else if (dlg.open) {
      pointerHover = null
      dlg.close()
    }
  })

  let codeModalTarget = $state<CodeModalTarget | null>(null)
  let inspectedDot = $state<{ langId: string; dotIdx: number } | null>(null)
  let frontierDetails = $state<FrontierDetailsPayload | null>(null)
  let frontierDetailsError = $state<string | null>(null)
  let frontierDetailsLoading = false
  let urlSyncRaf = 0
  let urlSyncTimer: ReturnType<typeof setTimeout> | null = null
  let hoverPrefetchTimer: ReturnType<typeof setTimeout> | null = null
  let openLedgerTab = $state<LedgerTab | null>(null)
  let pendingLedgerScroll = $state(false)
  let pendingSuiteReadyScroll = $state(false)
  let plotPanelEl = $state<HTMLDivElement | null>(null)

  function scrollLedgerIntoView() {
    void tick().then(() => {
      requestAnimationFrame(() => {
        document.getElementById('disp-ledger')?.scrollIntoView({ behavior: 'auto', block: 'start' })
      })
    })
  }

  $effect(() => {
    if (!pendingLedgerScroll || !showScorecard) return
    pendingLedgerScroll = false
    scrollLedgerIntoView()
  })

  // Drag-and-drop state for axis composer & profile reordering
  let dragMetric = $state<MetricId | null>(null)
  let dragSource = $state<'y' | 'x' | 'profile' | null>(null)
  let dragOverSlot = $state<'y' | 'x' | null>(null)

  // Filter state
  let minAssurance = $state<AssuranceThreshold>(0)
  let strictSafe = $state(false)
  let warmJit = $state(false)
  // Sync below-the-fold scorecard & explorer after 2D curve morphs settle so toggling Cold/Warm never blocks the click frame on 400+ table cells.
  let belowFoldWarmJit = $state(false)
  $effect(() => {
    const target = warmJit
    if (plotMode !== '2d' || animCurves === null) {
      belowFoldWarmJit = target
    }
  })
  let showIdeal = $state(false)
  let requireFullCov = $state(false)
  let showTopOnly = $state(false)
  let localOnly = $state(false)
  let smartFade = $state(true)
  let showLabelScores = $state(true)
  let enabledFams = $state<Record<FamilyId, boolean>>({
    disp: true,
    verified: true,
    systems: true,
    functional: true,
    'compiled-gc': true,
    jit: true,
    scripting: true,
  })
  function resetFilters() {
    minAssurance = 0
    strictSafe = false
    showIdeal = false
    requireFullCov = false
    showTopOnly = false
    localOnly = false
    smartFade = true
    showLabelScores = true
    for (const f of FAMILIES) enabledFams[f.id] = true
    pushUrlState()
  }

  const defaultLanguage = 'rust'
  // Atomic committed selection (language + optional dot index) kept strictly separate from transient pointer hover
  let selection = $state<PlotSelection>({ langId: defaultLanguage, dotIdx: null })
  let pointerHover = $state<PlotSelection | null>(null)
  const pinnedLangId = $derived(selection.langId)
  const hoveredLangId = $derived(pointerHover?.langId ?? null)
  const hoveredDot = $derived(
    pointerHover && pointerHover.dotIdx != null
      ? { langId: pointerHover.langId, dotIdx: pointerHover.dotIdx }
      : null,
  )
  let pointerPreview = createPointerPreviewState()
  let liveNotice = $state('')

  function commitSelection(
    langId: string,
    dotIdx: number | null = null,
    opts?: { suppressPointer?: boolean; pushUrl?: boolean },
  ) {
    if (opts?.suppressPointer) {
      pointerPreview = suppressPointerPreview(pointerPreview)
    }
    selection = { langId, dotIdx }
    pointerHover = null
    if (opts?.pushUrl !== false) pushUrlState()
  }

  function cancelHoverPrefetch() {
    if (hoverPrefetchTimer != null) {
      clearTimeout(hoverPrefetchTimer)
      hoverPrefetchTimer = null
    }
  }

  function clearHoverFor(langId?: string, dotIdx?: number) {
    cancelHoverPrefetch()
    if (!pointerHover) return
    if (langId == null) {
      pointerHover = null
      return
    }
    if (pointerHover.langId !== langId) return
    if (dotIdx != null && pointerHover.dotIdx !== dotIdx) return
    pointerHover = null
  }

  function setExternalHover(langId: string | null) {
    pointerHover = langId ? { langId, dotIdx: null } : null
  }

  function isSaveDataEnabled(): boolean {
    if (typeof navigator === 'undefined') return false
    return Boolean((navigator as Navigator & { connection?: { saveData?: boolean } }).connection?.saveData)
  }

  function scheduleHoverPrefetch(langId: string) {
    if (isSaveDataEnabled()) return
    prefetchDotInspectorData()
    cancelHoverPrefetch()
    hoverPrefetchTimer = setTimeout(() => {
      hoverPrefetchTimer = null
      prefetchLangBundle(langId)
    }, 75)
  }

  function onStagePointerMove(ev: PointerEvent) {
    pointerPreview = recordPointerMove(pointerPreview, ev.clientX, ev.clientY)
    if (!isSaveDataEnabled() && !activeBenchmark && !frontierDetails && !frontierDetailsLoading && !frontierDetailsError) {
      ensureFrontierDetailsLoaded()
    }
  }

  function previewCurveHover(langId: string, ev?: MouseEvent) {
    if (ev) pointerPreview = recordPointerMove(pointerPreview, ev.clientX, ev.clientY)
    if (!acceptsPointerPreview(pointerPreview)) return
    pointerHover = { langId, dotIdx: null }
    scheduleHoverPrefetch(langId)
  }

  function previewDotHover(langId: string, dotIdx: number, ev?: MouseEvent) {
    if (ev) pointerPreview = recordPointerMove(pointerPreview, ev.clientX, ev.clientY)
    if (!acceptsPointerPreview(pointerPreview)) return
    pointerHover = { langId, dotIdx }
    scheduleHoverPrefetch(langId)
  }

  // Per-domain lazy-loaded benchmark variants (splits ~2 MiB monolithic JSON into 6 chunks)
  const domainVariantCache = new Map<DomainId, Promise<BenchmarkVariantsPayload>>()
  const inFlightVariantDomains = new Set<DomainId>()
  let variantsByBm = $state<Record<string, BenchmarkVariantRow[]>>({})
  let loadedVariantDomains = $state<Record<string, boolean>>({})
  let activeVariantLoads = $state(0)
  const variantsLoading = $derived(activeVariantLoads > 0)

  function loadDomainVariants(domain: DomainId): Promise<BenchmarkVariantsPayload> {
    const cached = domainVariantCache.get(domain)
    if (cached) return cached
    let loader: Promise<{ default: BenchmarkVariantsPayload }>
    switch (domain) {
      case 'd1':
        loader = import('./variants/d1.json') as Promise<{ default: BenchmarkVariantsPayload }>
        break
      case 'd2':
        loader = import('./variants/d2.json') as Promise<{ default: BenchmarkVariantsPayload }>
        break
      case 'd3':
        loader = import('./variants/d3.json') as Promise<{ default: BenchmarkVariantsPayload }>
        break
      case 'd4':
        loader = import('./variants/d4.json') as Promise<{ default: BenchmarkVariantsPayload }>
        break
      case 'd5':
        loader = import('./variants/d5.json') as Promise<{ default: BenchmarkVariantsPayload }>
        break
      case 'd6':
        loader = import('./variants/d6.json') as Promise<{ default: BenchmarkVariantsPayload }>
        break
    }
    const promise = loader.then(mod => mod.default)
    domainVariantCache.set(domain, promise)
    return promise
  }

  async function ensureVariantsLoadedFor(bmId: string) {
    const dom = (benchmarkById.get(bmId)?.domain ?? bmId.split(':')[0]) as DomainId | undefined
    if (!dom || !(dom === 'd1' || dom === 'd2' || dom === 'd3' || dom === 'd4' || dom === 'd5' || dom === 'd6')) return
    if (loadedVariantDomains[dom] || inFlightVariantDomains.has(dom)) return
    inFlightVariantDomains.add(dom)
    activeVariantLoads += 1
    try {
      const payload = await loadDomainVariants(dom)
      variantsByBm = { ...variantsByBm, ...payload.byBenchmark }
      loadedVariantDomains = { ...loadedVariantDomains, [dom]: true }
    } finally {
      inFlightVariantDomains.delete(dom)
      activeVariantLoads = Math.max(0, activeVariantLoads - 1)
    }
  }

  $effect(() => {
    const bmId = activeBenchmarkId
    if (bmId) {
      untrack(() => {
        void ensureVariantsLoadedFor(bmId)
      })
    }
  })

  const activeBenchmark = $derived<BenchmarkTaskMeta | null>(
    activeBenchmarkId ? benchmarkById.get(activeBenchmarkId) ?? null : null,
  )
  const activeVariants = $derived<BenchmarkVariantRow[] | null>(
    activeBenchmarkId && activeBenchmark && loadedVariantDomains[activeBenchmark.domain]
      ? (variantsByBm[activeBenchmarkId] ?? [])
      : null,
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
    const filters = sp.get('filters')?.split(',') ?? []
    const hidden = sp.get('hide')?.split(',') ?? []
    const minAssurRaw = sp.get('minAssur')
    if (minAssurRaw != null) {
      minAssurance = ASSURANCE_THRESHOLDS.find(v => String(v) === minAssurRaw) ?? 0
    } else {
      // Back-compat with legacy `?tier=` bookmarks
      const legacyTier = sp.get('tier')
      minAssurance = legacyTier === '4' ? 70 : legacyTier === '3' || legacyTier === '2' ? 60 : legacyTier === '1' ? 50 : 0
    }
    strictSafe = filters.includes('safe')
    warmJit = sp.get('jit') === 'warm'
    showIdeal = filters.includes('target')
    requireFullCov = filters.includes('full')
    showTopOnly = filters.includes('key')
    localOnly = filters.includes('local')
    for (const f of FAMILIES) enabledFams[f.id] = !hidden.includes(f.id)
    const rank = sp.get('rank')
    rankSortMode = rank === 'x' || rank === 'y' || rank === 'combined' ? rank : 'auto'
    selection = { langId: allLangs.find(l => l.id === sp.get('lang'))?.id ?? defaultLanguage, dotIdx: null }
    pointerHover = null
    nearby = []

    const bmParam = sp.get('bm') || ''
    const nextBm = bmParam && benchmarkById.has(bmParam) ? bmParam : ''
    activeBenchmarkId = nextBm
    if (nextBm) void ensureVariantsLoadedFor(nextBm)

    const modeParam = sp.get('mode')
    if (!nextBm && (modeParam === 'profile' || modeParam === '3d' || modeParam === 'crossover')) {
      plotMode = modeParam
    } else {
      plotMode = '2d'
    }

    if (sp.has('y') || sp.has('x')) {
      ySet = parseMetricList(sp.get('y'), DEFAULT_Y_SET, 1).slice(0, ALL_METRIC_IDS.length - 1)
      xSet = parseMetricList(sp.get('x'), DEFAULT_X_SET, 1)
      // Keep sets disjoint
      xSet = xSet.filter(id => !ySet.includes(id))
      if (xSet.length === 0) xSet = [ALL_METRIC_IDS.find(id => !ySet.includes(id)) ?? 'assurance']
    } else if (!nextBm && plotMode === '2d') {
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

    if (plotMode === 'profile') profileOrder = parseMetricList(sp.get('axes'), DEFAULT_PROFILE_ORDER, 2)
    if (drawer === 'axes' && (nextBm || plotMode === '3d' || plotMode === 'crossover')) drawer = null
    if (sp.get('bmAxis') === 'sm') singleBmAxis = 'sm'
    else singleBmAxis = 'ss'
  }

  function writeComparison(sp: URLSearchParams) {
    function param(key: string, value: string | false) {
      if (value) sp.set(key, value)
      else sp.delete(key)
    }

    const filters = [strictSafe && 'safe', showIdeal && 'target', requireFullCov && 'full', showTopOnly && 'key', localOnly && 'local']
    param('minAssur', minAssurance > 0 && String(minAssurance))
    sp.delete('tier')
    param('filters', filters.filter(Boolean).join(','))
    param('jit', warmJit && 'warm')
    param('hide', FAMILIES.filter(f => !enabledFams[f.id]).map(f => f.id).join(','))
    param('lang', pinnedLangId !== defaultLanguage && pinnedLangId)
    param('bm', activeBenchmarkId)
    param('bmAxis', activeBenchmark?.domain === 'd1' && singleBmAxis === 'sm' && 'sm')
    param('mode', plotMode !== '2d' && plotMode)

    const scatter = plotMode === '2d' && !activeBenchmarkId
    const custom = scatter && (!sameMetricSet(ySet, DEFAULT_Y_SET) || !sameMetricSet(xSet, DEFAULT_X_SET))
    param('rank', scatter && rankSortMode !== 'auto' && rankSortMode)
    param('y', custom && ySet.join(','))
    param('x', custom && xSet.join(','))
    const axes = profileOrder.join(',')
    param('axes', plotMode === 'profile' && axes !== DEFAULT_PROFILE_ORDER.join(',') && axes)
  }

  function comparisonLink() {
    const url = new URL(window.location.pathname, window.location.origin)
    writeComparison(url.searchParams)
    return url.href
  }

  function cancelScheduledUrlSync() {
    if (urlSyncRaf) {
      cancelAnimationFrame(urlSyncRaf)
      urlSyncRaf = 0
    }
    if (urlSyncTimer != null) {
      clearTimeout(urlSyncTimer)
      urlSyncTimer = null
    }
  }

  function pushUrlState() {
    if (!urlReady) return
    cancelScheduledUrlSync()
    const url = new URL(window.location.href)
    for (const key of ['m', 's', 'plot']) url.searchParams.delete(key)
    writeComparison(url.searchParams)
    if (url.href !== window.location.href) pushState(url, {})
  }

  /// Defer URL history sync past the click-to-paint frame (rAF -> macrotask) so SvelteKit navigation state updates never delay animations or modals.
  function scheduleUrlSync() {
    if (!urlReady) return
    cancelScheduledUrlSync()
    urlSyncRaf = requestAnimationFrame(() => {
      urlSyncRaf = 0
      urlSyncTimer = setTimeout(() => {
        urlSyncTimer = null
        pushUrlState()
      }, 0)
    })
  }

  function pinLanguage(id: string, dotIdx?: number) {
    commitSelection(id, dotIdx ?? null)
  }

  onMount(() => {
    const sp = window.location.search ? new URLSearchParams(window.location.search) : null
    const viewParam = sp?.get('view')
    if (viewParam === 'checkers' || viewParam === 'codebase') return
    if (sp) {
      suppressPlotAnim = true
      applySearchParams(sp)
    }
    const syncHash = (scrollToLedger = false) => {
      const hash = window.location.hash
      if (hash === '#disp-native-elf' || hash === '#disp-d4' || hash === '#disp-ledger' || hash.startsWith('#cell=disp-d1') || hash.startsWith('#cell=disp-d4')) {
        openLedgerTab = 'elf'
      } else if (hash === '#bench-suite' || hash === '#disp-suite') {
        openLedgerTab = 'suite'
        if (scrollToLedger) {
          pendingLedgerScroll = true
          pendingSuiteReadyScroll = true
        }
      } else if (hash === '#disp-d5' || hash.startsWith('#cell=disp-d5')) {
        openLedgerTab = 'proofs'
      } else if (hash === '#disp-internal') {
        openLedgerTab = 'runtime'
      } else if (hash === '#bounds-ref') {
        openLedgerTab = 'bounds'
      }
    }
    syncHash(true)
    urlReady = true
    const onPop = () => applySearchParams(new URLSearchParams(window.location.search))
    const onHash = () => syncHash(true)
    window.addEventListener('popstate', onPop)
    window.addEventListener('hashchange', onHash)
    return () => {
      window.removeEventListener('popstate', onPop)
      window.removeEventListener('hashchange', onHash)
      cancelScheduledUrlSync()
      cancelHoverPrefetch()
      if (plotAnimRaf) cancelAnimationFrame(plotAnimRaf)
      if (profAnimRaf) cancelAnimationFrame(profAnimRaf)
    }
  })

  // ── User Actions for Composable Axes & Profile ─────────────────────────────
  function setMode(m: PlotViewMode) {
    activeBenchmarkId = ''
    plotMode = m
    if (drawer === 'axes') drawer = null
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
      if (drawer === 'axes') drawer = null
      plotMode = '2d'
      void ensureVariantsLoadedFor(id)
    }
    pushUrlState()
  }

  function onDragStart(ev: DragEvent, id: MetricId, src: 'y' | 'x' | 'profile') {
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
    if (!id || dragSource === target) return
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
  const effQuality = (l: HvLangRow, q: QualityId): QualityScore => {
    if (q === 'speed' && belowFoldWarmJit && l.warmSpeed) return l.warmSpeed
    return (strictSafe && l.qualitiesSafe?.[q]) || l.qualities[q]
  }
  const effTask = (l: HvLangRow, bmId: string): TaskEntry | null =>
    (strictSafe && l.tasksSafe?.[bmId]) || l.tasks[bmId] || null
  const hasAnyWarmJit = $derived(allLangs.some(l => Boolean(l.warmSpeed)))

  const activeFiltersCount = $derived.by(() => {
    let n = minAssurance > 0 ? 1 : 0
    if (showIdeal) n++
    if (strictSafe) n++
    if (requireFullCov) n++
    if (showTopOnly) n++
    if (localOnly) n++
    if (!smartFade) n++
    if (!showLabelScores) n++
    n += Object.values(enabledFams).filter(v => !v).length
    return n
  })

  const visibleLangs = $derived.by(() =>
    allLangs.filter(l => {
      if (!showIdeal && l.isIdeal) return false
      if (localOnly && !l.localMeasured && !l.isIdeal) return false
      if (l.assurance < minAssurance) return false
      if (!enabledFams[l.family]) return false
      return true
    }),
  )

  const dispTodayRow = $derived(allLangs.find(l => l.id === 'disp-today') ?? null)
  const dispIdealRow = $derived(allLangs.find(l => l.id === 'disp-ideal') ?? null)

  // Crossover amortization derived rankings and eligible profiles
  const crossoverBaselineSpeed = $derived(resolveBaselineSpeed(allLangs, { strictSafe, warmJit }))
  const crossoverEffectiveMinAssur = $derived(Math.max(minAssurance, crossoverAssuranceFloor ? 65 : 0))
  const crossoverAllProfiles = $derived.by<AmortizationProfile[]>(() => {
    const out: AmortizationProfile[] = []
    for (const l of visibleLangs) {
      if (l.assurance < crossoverEffectiveMinAssur) continue
      const prof = extractAmortizationProfile(l, {
        baselineSpeed: crossoverBaselineSpeed,
        strictSafe,
        warmJit,
      })
      if (prof) out.push(prof)
    }
    return out
  })
  const crossoverRanked = $derived(
    rankLanguagesAmortized(crossoverAllProfiles, crossoverParams, {
      minAssurance: crossoverEffectiveMinAssur,
      includeIdeal: false,
    }),
  )
  const crossoverRankById = $derived(new Map(crossoverRanked.map(r => [r.profile.id, r])))
  const crossoverBestSec = $derived(crossoverRanked[0]?.breakdown.totalSec ?? 0)

  const domainOrder: DomainId[] = ['d1', 'd2', 'd3', 'd4', 'd5', 'd6']
  const benchmarkOptions = $derived([
    { id: '', label: plotMode === '3d' ? 'Numeric suite' : 'All benchmarks' },
    ...domainOrder.flatMap(group => {
      const domain = domainById.get(group)!
      return benchmarks.filter(b => b.domain === group).map(b => ({
        id: b.id, label: b.name, summary: b.summary, group, hint: domain.short,
      }))
    }),
  ])

  // ── Axis Specs & Active Preset Detection ───────────────────────────────────
  const chartY = $derived<MetricId[]>(activeBenchmark?.domain === 'd5' ? ['proofs'] : ySet)
  const chartX = $derived<MetricId[]>(activeBenchmark?.domain === 'd5' ? ['tcbLoc'] : xSet)
  const ySpec = $derived(buildAxisSpec(chartY, false))
  const xSpec = $derived(buildAxisSpec(chartX, true))
  const paretoPair = $derived(detectParetoPair(chartX, chartY))
  const activePreset = $derived(
    !activeBenchmark && plotMode === '2d'
      ? AXIS_PRESETS.find(p => sameMetricSet(p.y, ySet) && sameMetricSet(p.x, xSet)) ?? null
      : null,
  )
  const plotAxes = ['y', 'x'] as const
  const populatedMetricIds = $derived(
    ALL_METRIC_IDS.filter(id => allLangs.some(l => readLangMetric(l, id, strictSafe, warmJit).raw != null)),
  )
  const unusedMetrics = $derived(populatedMetricIds.filter(id => !ySet.includes(id) && !xSet.includes(id)))
  const inactiveProfileMetrics = $derived(populatedMetricIds.filter(id => !profileOrder.includes(id)))

  const effRankSort = $derived<'y' | 'x' | 'combined'>(
    rankSortMode !== 'auto' ? rankSortMode : 'combined',
  )

  const phone = new MediaQuery('(max-width: 620px)')
  let stageEl = $state<HTMLDivElement | null>(null)
  let stageSize = $state<{ w: number; h: number } | null>(null)
  const W2 = $derived(stageSize ? Math.max(300, Math.round(stageSize.w)) : (phone.current ? 360 : 1120))
  const H2 = $derived(stageSize ? Math.max(320, Math.round(stageSize.h)) : (phone.current ? 440 : 580))
  const PAD2 = $derived(phone.current ? { l: 44, r: 14, t: 22, b: 36 } : { l: 54, r: 22, t: 24, b: 40 })

  $effect(() => {
    const el = stageEl
    if (!el || typeof ResizeObserver === 'undefined') return
    const measure = () => {
      const r = el.getBoundingClientRect()
      const nw = Math.round(r.width)
      const nh = Math.round(r.height)
      if (nw < 240 || nh < 240) return
      if (!stageSize || Math.abs(stageSize.w - nw) >= 4 || Math.abs(stageSize.h - nh) >= 4) {
        stageSize = { w: nw, h: nh }
      }
    }
    measure()
    const ro = new ResizeObserver(measure)
    ro.observe(el)
    return () => ro.disconnect()
  })

  function paretoMinBy<T>(items: T[], getPt: (item: T) => [number, number]): T[] {
    const sorted = [...items].sort((a, b) => {
      const pa = getPt(a)
      const pb = getPt(b)
      return pa[0] - pb[0] || pa[1] - pb[1]
    })
    const out: T[] = []
    let bestY = Infinity
    for (const item of sorted) {
      const y = getPt(item)[1]
      if (y < bestY - 1e-9) {
        out.push(item)
        bestY = y
      }
    }
    return out
  }

  function paretoMinXMaxYBy<T>(items: T[], getPt: (item: T) => [number, number]): T[] {
    const sorted = [...items].sort((a, b) => {
      const pa = getPt(a)
      const pb = getPt(b)
      return pa[0] - pb[0] || pb[1] - pa[1]
    })
    const out: T[] = []
    let bestY = -Infinity
    for (const item of sorted) {
      const y = getPt(item)[1]
      if (y > bestY + 1e-9) {
        out.push(item)
        bestY = y
      }
    }
    return out
  }

  // Per-benchmark raw curves when a single benchmark is selected
  const singleBmData = $derived.by(() => {
    const bm = activeBenchmark
    if (!bm || bm.domain === 'd5') return null
    const mode: 'd1-ss' | 'd1-sm' | 'd2-web' | 'd3-sm' | 'd4-start' | 'd6-loc' =
      bm.domain === 'd1'
        ? singleBmAxis === 'sm'
          ? 'd1-sm'
          : 'd1-ss'
        : bm.domain === 'd2'
          ? 'd2-web'
          : bm.domain === 'd4'
            ? 'd4-start'
            : bm.domain === 'd6'
              ? 'd6-loc'
              : 'd3-sm'

    const visibleSet = new Map(visibleLangs.map(l => [l.id, l]))
    const rawByLang = new Map<string, { pt: [number, number]; row?: BenchmarkVariantRow }[]>()

    if (activeVariants && activeVariants.length > 0) {
      for (const v of activeVariants) {
        if (!visibleSet.has(v.langId)) continue
        if (strictSafe && v.safe === false) continue
        let pt: [number, number] | null = null
        const effSec = warmJit && v.warmElapsedSec != null ? v.warmElapsedSec : v.elapsedSec
        const effMs = warmJit && v.warmTimeMs != null ? v.warmTimeMs : v.timeMs
        if (mode === 'd1-ss' && v.gzBytes != null && effSec != null) pt = [v.gzBytes, effSec]
        else if (mode === 'd1-sm' && v.memMb != null && effSec != null) pt = [Math.max(0.5, v.memMb), effSec]
        else if (mode === 'd2-web' && v.latMaxMs != null && v.rps != null) pt = [Math.max(0.2, v.latMaxMs), v.rps]
        else if (mode === 'd6-loc' && v.coldMs != null && v.incrLeafMs != null) pt = [Math.max(1, v.coldMs), Math.max(1, v.incrLeafMs)]
        else if ((mode === 'd3-sm' || mode === 'd4-start') && v.memMb != null && effMs != null) {
          pt = [Math.max(0.2, v.memMb), Math.max(0.2, effMs)]
        }
        if (!pt) continue
        const arr = rawByLang.get(v.langId) ?? []
        arr.push({ pt, row: v })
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
      else if (mode === 'd6-loc' && te.coldMs != null && te.incrLeafMs != null) pt = [Math.max(1, te.coldMs), Math.max(1, te.incrLeafMs)]
      else if ((mode === 'd3-sm' || mode === 'd4-start') && te.memMb != null) pt = [Math.max(0.2, te.memMb), Math.max(0.2, te.primaryVal)]
      if (pt) rawByLang.set(l.id, [{ pt }])
    }

    const curves = new Map<string, [number, number][]>()
    const rowsByLang = new Map<string, BenchmarkVariantRow[]>()
    const allXs: number[] = []
    const allYs: number[] = []

    for (const [lid, items] of rawByLang.entries()) {
      const frontier = mode === 'd2-web' ? paretoMinXMaxYBy(items, it => it.pt) : paretoMinBy(items, it => it.pt)
      if (frontier.length === 0) continue
      curves.set(lid, frontier.map(it => it.pt))
      const rows = frontier.map(it => it.row).filter((r): r is BenchmarkVariantRow => r != null)
      if (rows.length === frontier.length) rowsByLang.set(lid, rows)
      for (const { pt: [x, y] } of frontier) {
        allXs.push(x)
        allYs.push(y)
      }
    }
    if (allXs.length === 0) return null
    const [xMin, xMax] = autoFitDomain(allXs, 'log', 0.2, 1000, [0.2, 1e9], 0.08)
    const [yMin, yMax] = autoFitDomain(allYs, 'log', 0.0005, 1000, [0.0001, 1e9], 0.1)
    return { mode, curves, rowsByLang, xMin, xMax, yMin, yMax }
  })

  // ── Per-Language 2D Raw Curves, Auto-Fitted Domains & Interactive Zoom/Pan ──
  interface RawCurve2D {
    lang: HvLangRow
    rawPts: [number, number][]
    isKey: boolean
    score: number | null
  }
  interface Curve2D {
    lang: HvLangRow
    pts: { x: number; y: number }[]
    rawPts: [number, number][]
    ciBar?: { x1: number; y1: number; x2: number; y2: number; horiz: boolean }
    isKey: boolean
    score: number | null
  }
  let zoomView = $state<ZoomWindow | null>(null)
  // Live zoom state during an active gesture; null strictly means "no gesture active"
  // (a live return to 1x fit is represented explicitly by UNIT_ZOOM until commit).
  let liveZoomView = $state<ZoomWindow | null>(null)
  let pendingLiveZoom: ZoomWindow | null = null
  let liveZoomRaf = 0
  let liveZoomSettleTimer: ReturnType<typeof setTimeout> | null = null
  let svg2dEl = $state<SVGSVGElement | null>(null)
  let zoomSheetEl = $state<SVGGElement | null>(null)
  let chartFocused = $state(false)
  let brushRect = $state<{ x0: number; y0: number; x1: number; y1: number } | null>(null)
  let panActive = $state(false)
  let suppressPlotAnim = false
  let justDragged2d = false
  let drag2d: {
    mode: 'brush' | 'pan'
    pointerId: number
    startClientX: number
    startClientY: number
    startSvgX: number
    startSvgY: number
    startView: ZoomWindow
    moved: boolean
  } | null = null
  let touchGesture2d:
    | { kind: 'pinch'; startDist: number; startMid: { x: number; y: number }; startView: ZoomWindow }
    | { kind: 'pan'; startClientX: number; startClientY: number; startView: ZoomWindow; moved: boolean }
    | null = null

  function clearLiveZoomTimers() {
    if (liveZoomRaf) {
      cancelAnimationFrame(liveZoomRaf)
      liveZoomRaf = 0
    }
    if (liveZoomSettleTimer != null) {
      clearTimeout(liveZoomSettleTimer)
      liveZoomSettleTimer = null
    }
  }

  function currentGestureZoom(): ZoomWindow {
    return pendingLiveZoom ?? liveZoomView ?? zoomView ?? UNIT_ZOOM
  }

  function applySheetTransform(target: ZoomWindow) {
    const sheet = zoomSheetEl
    if (!sheet) return
    const innerW = Math.max(1, W2 - PAD2.l - PAD2.r - 2 * plot2dMeta.xPadInset)
    const innerH = Math.max(1, H2 - PAD2.t - PAD2.b)
    sheet.style.transform = computeSheetTransform(
      zoomView ?? UNIT_ZOOM,
      target,
      innerW,
      innerH,
      plot2dMeta.yBetterHigh,
    ).css
  }

  function commitLiveZoom() {
    clearLiveZoomTimers()
    const next = toCommittedZoom(pendingLiveZoom)
    pendingLiveZoom = null
    liveZoomView = null
    if (zoomSheetEl) zoomSheetEl.style.transform = ''
    suppressPlotAnim = true
    zoomView = next
  }

  function scheduleLiveZoom(next: ZoomWindow, settleDelayMs = 115) {
    pendingLiveZoom = next
    if (settleDelayMs <= 0) {
      commitLiveZoom()
      return
    }
    if (!liveZoomRaf) {
      liveZoomRaf = requestAnimationFrame(() => {
        liveZoomRaf = 0
        if (!pendingLiveZoom) return
        liveZoomView = pendingLiveZoom
        applySheetTransform(pendingLiveZoom)
      })
    }
    if (liveZoomSettleTimer != null) clearTimeout(liveZoomSettleTimer)
    liveZoomSettleTimer = setTimeout(commitLiveZoom, settleDelayMs)
  }

  const zoomContextKey = $derived(
    `${plotMode}|${activeBenchmarkId}|${singleBmAxis}|${chartX.join(',')}|${chartY.join(',')}`,
  )
  let lastZoomContextKey = ''
  $effect(() => {
    const k = zoomContextKey
    if (lastZoomContextKey && k !== lastZoomContextKey) {
      clearLiveZoomTimers()
      pendingLiveZoom = null
      liveZoomView = null
      if (zoomSheetEl) zoomSheetEl.style.transform = ''
      if (zoomView) {
        suppressPlotAnim = true
        zoomView = null
      }
      inspectedDot = null
      pointerHover = null
      selection = { langId: selection.langId, dotIdx: null }
    }
    lastZoomContextKey = k
  })

  const composedEvalByLang = $derived.by(() => {
    const map = new Map<string, { x: ReturnType<typeof evalAxisSet>; y: ReturnType<typeof evalAxisSet> }>()
    const pair = paretoPair
    for (const l of allLangs) {
      let x = evalAxisSet(chartX, l, strictSafe, requireFullCov, warmJit)
      let y = evalAxisSet(chartY, l, strictSafe, requireFullCov, warmJit)
      if (pair.kind === 'suite-pa') {
        const paPts = warmJit && l.d1?.frontierPAWarm?.length ? l.d1.frontierPAWarm : l.d1?.frontierPA
        if (paPts && paPts.length > 0) {
          const topAssur = paPts[paPts.length - 1]![0]
          const paEval = { val: topAssur, norm: topAssur, text: topAssur.toFixed(1), isIndex: false, covCount: 1, covTotal: 1 }
          if (pair.swapped) y = paEval
          else x = paEval
        }
      }
      map.set(l.id, { x, y })
    }
    return map
  })

  const rawCurves2d = $derived.by<RawCurve2D[]>(() => {
    const bm = activeBenchmark
    const sb = singleBmData
    if (bm && !sb && bm.domain !== 'd5') return []
    if (bm && sb) {
      const out: RawCurve2D[] = []
      for (const l of visibleLangs) {
        const rawPts = sb.curves.get(l.id)
        if (!rawPts || rawPts.length === 0) continue
        const isKey = l.isDisp || KEY_CURVES.has(l.id) || (showTopOnly && (pinnedLang?.id === l.id || hoveredLang?.id === l.id))
        if (showTopOnly && !isKey) continue
        out.push({ lang: l, rawPts, isKey, score: effTask(l, bm.id)?.hv ?? null })
      }
      return out
    }

    const out: RawCurve2D[] = []
    const pair = paretoPair
    for (const l of visibleLangs) {
      const ev = composedEvalByLang.get(l.id)
      const isKey = l.isDisp || KEY_CURVES.has(l.id) || (showTopOnly && (pinnedLang?.id === l.id || hoveredLang?.id === l.id))
      if (showTopOnly && !isKey) continue

      let rawPts: [number, number][] = []
      const psPts = warmJit && l.d1?.frontierPSWarm?.length ? l.d1.frontierPSWarm : l.d1?.frontierPS
      const paPts = warmJit && l.d1?.frontierPAWarm?.length ? l.d1.frontierPAWarm : l.d1?.frontierPA
      const ssPts = warmJit && l.d1?.frontierSSWarm?.length ? l.d1.frontierSSWarm : l.d1?.frontierSS
      const smPts = warmJit && l.d1?.frontierSMWarm?.length ? l.d1.frontierSMWarm : l.d1?.frontierSM
      if (pair.kind === 'suite-ps' && psPts && psPts.length > 0) {
        rawPts = pair.swapped ? psPts.map(([a, b]) => [b, a]) : psPts
      } else if (pair.kind === 'suite-pa' && paPts && paPts.length > 0) {
        rawPts = pair.swapped ? paPts.map(([a, b]) => [b, a]) : paPts
      } else if (pair.kind === 'clbg-ss' && ssPts && ssPts.length > 0) {
        rawPts = pair.swapped ? ssPts.map(([a, b]) => [b, a]) : ssPts
      } else if (pair.kind === 'clbg-sm' && smPts && smPts.length > 0) {
        rawPts = pair.swapped ? smPts.map(([a, b]) => [b, a]) : smPts
      } else if (pair.kind === 'suite-sc' && l.frontierSC && l.frontierSC.length > 0) {
        rawPts = pair.swapped ? l.frontierSC.map(([a, b]) => [b, a]) : l.frontierSC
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

      out.push({ lang: l, rawPts, isKey, score: bm ? (effTask(l, bm.id)?.hv ?? null) : score })
    }
    return out
  })

  // Base (unzoomed) 2D frame with domains auto-fitted tightly to visible points
  const basePlot2d = $derived.by(() => {
    const bm = activeBenchmark
    const sb = singleBmData
    if (bm && sb) {
      const fmtSecAxis = (v: number) =>
        v < 0.01 ? `${(v * 1000).toFixed(1)}ms` : v < 0.1 ? `${Math.round(v * 1000)}ms` : v < 1 ? `${v.toFixed(2)}s` : v < 10 ? `${v.toFixed(1)}s` : `${Math.round(v)}s`
      const fmtMsAxis = (v: number) => (v < 1 ? `${v.toFixed(1)}ms` : v < 1000 ? `${Math.round(v)}ms` : `${(v / 1000).toFixed(1)}s`)
      const fmtMbAxis = (v: number) => (v < 10 ? `${v.toFixed(1)}MB` : `${Math.round(v)}MB`)
      const fmtRpsAxis = (v: number) => (v >= 1_000_000 ? `${(v / 1_000_000).toFixed(1)}M` : `${Math.round(v / 1000)}k`)
      const varNote = activeVariants ? `${activeVariants.length} variants across ${sb.curves.size} languages` : `${sb.curves.size} languages`
      const isWeb = sb.mode === 'd2-web'
      const isSS = sb.mode === 'd1-ss'
      const isD6 = sb.mode === 'd6-loc'
      return {
        title: isSS
          ? `${bm.name} · Wall Time vs. Code Size`
          : isWeb
            ? `${bm.name} · Throughput vs. Max Tail Latency`
            : isD6
              ? `${bm.name} · Leaf Edit vs. Cold Build`
              : `${bm.name} · ${bm.domain === 'd4' ? 'Cold Startup vs. Idle RAM' : 'Wall Time vs. Memory'}`,
        why: `${bm.summary} (${varNote}).`,
        xLabel: isSS
          ? 'GZIPPED CODE SIZE (B, LOG · SHORTER LEFT) →'
          : isWeb
            ? 'MAX TAIL LATENCY (MS, LOG · TIGHTER LEFT) →'
            : isD6
              ? 'COLD BUILD CPU TIME (MS, LOG · FASTER LEFT) →'
              : 'PEAK MEMORY (MB, LOG · LEANER LEFT) →',
        yLabel: isWeb ? 'THROUGHPUT (REQ/S, LOG · HIGHER UP) →' : isD6 ? 'LEAF EDIT CPU TIME (MS, LOG · FASTER UP) →' : 'WALL TIME (LOG · FASTER UP) →',
        idealRight: false,
        idealText: isSS ? '↖ FASTEST + SHORTEST' : isWeb ? '↖ HIGH RPS + TIGHT TAIL' : isD6 ? '↖ FASTEST COLD + LEAF' : '↖ FASTEST + LEANEST RAM',
        xScale: 'log' as const,
        yScale: 'log' as const,
        xMin: sb.xMin,
        xMax: sb.xMax,
        yMin: sb.yMin,
        yMax: sb.yMax,
        baseXTicks: null as number[] | null,
        baseYTicks: null as number[] | null,
        yBetterHigh: isWeb,
        fmtX: isSS ? (v: number) => `${Math.round(v)}B` : (isWeb || isD6) ? fmtMsAxis : fmtMbAxis,
        fmtY: isSS || sb.mode === 'd1-sm' ? fmtSecAxis : isWeb ? fmtRpsAxis : fmtMsAxis,
        xPadInset: 0,
        showDispTcbLine: false,
      }
    }

    const xs = xSpec
    const ys = ySpec
    const showTcbLine = chartX.length === 1 && chartX[0] === 'tcbLoc' && chartY.length === 1 && chartY[0] === 'proofs'
    const note = bm?.summary ?? activePreset?.note ?? (ys.isIndex || xs.isIndex
      ? 'Each index combines the available scores out of 100.'
      : `Each point represents a language${paretoPair.kind ? ' and lines connect its best trade-offs' : ''}.`)

    // Exclude hover-only sidebar additions when showTopOnly is on so hovering never shifts axes
    const stableCurves = showTopOnly
      ? rawCurves2d.filter(c => c.lang.isDisp || KEY_CURVES.has(c.lang.id))
      : rawCurves2d
    const domainCurves = stableCurves.length > 0 ? stableCurves : rawCurves2d
    const rawXs = domainCurves.flatMap(c => c.rawPts.map(p => p[0]))
    const rawYs = domainCurves.flatMap(c => c.rawPts.map(p => p[1]))
    const xIsAssur = chartX.length === 1 && chartX[0] === 'assurance'
    const yIsAssur = chartY.length === 1 && chartY[0] === 'assurance'
    if (xIsAssur) {
      for (const c of domainCurves) {
        const hw = Math.max(0, (c.lang.assuranceHi - c.lang.assuranceLo) / 2)
        const rx = c.rawPts[c.rawPts.length - 1]?.[0]
        if (rx != null) rawXs.push(Math.max(0, rx - hw), Math.min(100, rx + hw))
      }
    }
    if (yIsAssur) {
      for (const c of domainCurves) {
        const hw = Math.max(0, (c.lang.assuranceHi - c.lang.assuranceLo) / 2)
        const ry = c.rawPts[c.rawPts.length - 1]?.[1]
        if (ry != null) rawYs.push(Math.max(0, ry - hw), Math.min(100, ry + hw))
      }
    }
    if (showTcbLine && dispTodayRow?.d5.tcbLoc) rawXs.push(dispTodayRow.d5.tcbLoc)

    const [fitXMin, fitXMax] = autoFitDomain(
      rawXs,
      xs.scale,
      xs.min,
      xs.max,
      xs.scale === 'linear' ? [0, 100] : undefined,
      0.08,
    )
    const [fitYMin, fitYMax] = autoFitDomain(
      rawYs,
      ys.scale,
      ys.min,
      ys.max,
      ys.scale === 'linear' ? [0, 100] : undefined,
      0.09,
    )

    return {
      title: bm?.name ?? `${ys.title} vs. ${xs.title}`,
      why: note,
      xLabel: xs.axisLabel,
      yLabel: ys.axisLabel,
      idealRight: xs.betterHigh,
      idealText: xs.betterHigh ? 'BETTER ↗' : '↖ BETTER',
      xScale: xs.scale,
      yScale: ys.scale,
      xMin: fitXMin,
      xMax: fitXMax,
      yMin: fitYMin,
      yMax: fitYMax,
      baseXTicks: null as number[] | null,
      baseYTicks: null as number[] | null,
      yBetterHigh: ys.betterHigh,
      fmtX: xs.fmtTick,
      fmtY: ys.fmtTick,
      xPadInset: 0,
      showDispTcbLine: showTcbLine,
    }
  })

  const canZoom2d = true

  // Committed 2D frame used for curve geometry & curved-label layout
  const plot2dMeta = $derived.by(() => {
    const b = basePlot2d
    const z = zoomView
    const [xMin, xMax] = z ? applyZoomWindow(b.xMin, b.xMax, b.xScale, z.x0, z.x1) : [b.xMin, b.xMax]
    const [yMin, yMax] = z ? applyZoomWindow(b.yMin, b.yMax, b.yScale, z.y0, z.y1) : [b.yMin, b.yMax]
    return { ...b, xMin, xMax, yMin, yMax }
  })

  // Effective live zoom window (UNIT_ZOOM at 1x fit; never ambiguous with null)
  const activeZoomWindow = $derived<ZoomWindow>(liveZoomView ?? zoomView ?? UNIT_ZOOM)
  const isZoomed2d = $derived(!isUnitZoom(activeZoomWindow))

  // Lightweight live axis frame updated smoothly during wheel/pinch/pan without triggering curved-label layout
  const liveAxisMeta2d = $derived.by(() => {
    const b = basePlot2d
    const z = activeZoomWindow
    const [xMin, xMax] = isUnitZoom(z) ? [b.xMin, b.xMax] : applyZoomWindow(b.xMin, b.xMax, b.xScale, z.x0, z.x1)
    const [yMin, yMax] = isUnitZoom(z) ? [b.yMin, b.yMax] : applyZoomWindow(b.yMin, b.yMax, b.yScale, z.y0, z.y1)
    const xTicks =
      b.baseXTicks ??
      (b.xScale === 'log'
        ? niceLogTicks(xMin, xMax, phone.current ? 5 : 7)
        : niceLinearTicks(xMin, xMax, phone.current ? 4 : 7))
    const yTicks =
      b.baseYTicks ??
      (b.yScale === 'log'
        ? niceLogTicks(yMin, yMax, 5)
        : niceLinearTicks(yMin, yMax, 6))
    return { ...b, xMin, xMax, yMin, yMax, xTicks, yTicks }
  })

  const zoomFactor2d = $derived(zoomView ? zoomFactorOf(zoomView) : 1)
  const liveZoomFactor2d = $derived(zoomFactorOf(activeZoomWindow))

  function axisCaption(label: string, spec: ReturnType<typeof buildAxisSpec>) {
    if (spec.isIndex && label.length > 45 && !singleBmData) return 'AVERAGE SCORE (0–100)'
    return label
  }

  function mapXCoord(val: number, m: typeof plot2dMeta): number {
    return mapAxisCoord(
      val,
      { title: '', scale: m.xScale, min: m.xMin, max: m.xMax, ticks: [], fmtTick: m.fmtX, betterHigh: m.idealRight, axisLabel: '', isIndex: false },
      PAD2.l + m.xPadInset,
      W2 - PAD2.r - m.xPadInset,
      false,
      false,
    )
  }

  function mapYCoord(val: number, m: typeof plot2dMeta): number {
    return mapAxisCoord(
      val,
      { title: '', scale: m.yScale, min: m.yMin, max: m.yMax, ticks: [], fmtTick: m.fmtY, betterHigh: m.yBetterHigh, axisLabel: '', isIndex: false },
      PAD2.t,
      H2 - PAD2.b,
      true,
      false,
    )
  }

  const px2X = (val: number) => mapXCoord(val, plot2dMeta)
  const px2Y = (val: number) => mapYCoord(val, plot2dMeta)
  const px2XAxis = (val: number) => mapXCoord(val, liveAxisMeta2d)
  const px2YAxis = (val: number) => mapYCoord(val, liveAxisMeta2d)

  const visibleXTicks = $derived.by(() => {
    const { xTicks, fmtX } = liveAxisMeta2d
    let edge = -Infinity
    const cw = phone.current ? 4.2 : 3.6
    const gap = phone.current ? 8 : 14
    return xTicks.filter(t => {
      const x = px2XAxis(t)
      if (x < PAD2.l - 2 || x > W2 - PAD2.r + 2) return false
      const half = fmtX(t).length * cw
      if (x - half < edge) return false
      edge = x + half + gap
      return true
    })
  })

  const visibleYTicks = $derived.by(() => {
    const { yTicks } = liveAxisMeta2d
    const kept: { t: number; y: number }[] = []
    for (const t of yTicks) {
      const y = px2YAxis(t)
      if (y < PAD2.t - 2 || y > H2 - PAD2.b + 2) continue
      if (kept.some(k => Math.abs(k.y - y) < 22)) continue
      kept.push({ t, y })
    }
    return kept.map(k => k.t)
  })

  // ── 2D Zoom & Pan Helpers ──────────────────────────────────────────────────
  function clientToSvg2d(clientX: number, clientY: number): { x: number; y: number } | null {
    if (!svg2dEl) return null
    const rect = svg2dEl.getBoundingClientRect()
    if (rect.width <= 0 || rect.height <= 0) return null
    return {
      x: ((clientX - rect.left) / rect.width) * W2,
      y: ((clientY - rect.top) / rect.height) * H2,
    }
  }

  function svgToNormalized2d(svgX?: number, svgY?: number): { fx: number; fy: number } {
    const xLo = PAD2.l + plot2dMeta.xPadInset
    const xHi = W2 - PAD2.r - plot2dMeta.xPadInset
    const yLo = PAD2.t
    const yHi = H2 - PAD2.b
    const fx = svgX != null ? Math.max(0, Math.min(1, (svgX - xLo) / Math.max(1, xHi - xLo))) : 0.5
    const fyScreen = svgY != null ? Math.max(0, Math.min(1, (svgY - yLo) / Math.max(1, yHi - yLo))) : 0.5
    return { fx, fy: plot2dMeta.yBetterHigh ? 1 - fyScreen : fyScreen }
  }

  function zoom2dAt(factor: number, svgX?: number, svgY?: number, settleDelayMs = 115, baseView?: ZoomWindow) {
    if (!canZoom2d) return
    const cur = baseView ?? currentGestureZoom()
    const { fx, fy } = svgToNormalized2d(svgX, svgY)
    const next = zoomWindowAt(cur, factor, fx, fy)
    scheduleLiveZoom(next, settleDelayMs)
  }

  function zoom2dBy(factor: number) {
    const fc = focusLang ? curveByLangId.get(focusLang.id) : undefined
    const pt = fc && fc.pts.length > 0 ? fc.pts[Math.min(activeDotIdx, fc.pts.length - 1)] : undefined
    const inView = pt && pt.x >= PAD2.l && pt.x <= W2 - PAD2.r && pt.y >= PAD2.t && pt.y <= H2 - PAD2.b
    zoom2dAt(factor, inView ? pt.x : undefined, inView ? pt.y : undefined, 95)
  }

  function resetZoom2d() {
    clearLiveZoomTimers()
    pendingLiveZoom = null
    liveZoomView = null
    if (zoomSheetEl) zoomSheetEl.style.transform = ''
    if (!zoomView) return
    suppressPlotAnim = true
    zoomView = null
  }

  function pan2dFrom(startView: ZoomWindow, dxSvg: number, dySvg: number, settleDelayMs = 140) {
    const plotW = Math.max(1, W2 - PAD2.r - PAD2.l - 2 * plot2dMeta.xPadInset)
    const plotH = Math.max(1, H2 - PAD2.b - PAD2.t)
    const next = panZoomWindow(startView, dxSvg / plotW, dySvg / plotH, plot2dMeta.yBetterHigh)
    scheduleLiveZoom(next, settleDelayMs)
  }

  function on2dPointerDown(ev: PointerEvent) {
    if (ev.pointerType !== 'mouse' || ev.button !== 0 || !canZoom2d) return
    const pt = clientToSvg2d(ev.clientX, ev.clientY)
    if (!pt) return
    if (pt.x < PAD2.l || pt.x > W2 - PAD2.r || pt.y < PAD2.t || pt.y > H2 - PAD2.b) return
    const activeZ = currentGestureZoom()
    const mode: 'brush' | 'pan' = !isUnitZoom(activeZ) && !ev.shiftKey ? 'pan' : 'brush'
    drag2d = {
      mode,
      pointerId: ev.pointerId,
      startClientX: ev.clientX,
      startClientY: ev.clientY,
      startSvgX: pt.x,
      startSvgY: pt.y,
      startView: { ...activeZ },
      moved: false,
    }
  }

  function on2dPointerMove(ev: PointerEvent) {
    if (!drag2d || ev.pointerId !== drag2d.pointerId) return
    const dist = Math.hypot(ev.clientX - drag2d.startClientX, ev.clientY - drag2d.startClientY)
    if (!drag2d.moved) {
      if (dist < 5) return
      drag2d.moved = true
      try { svg2dEl?.setPointerCapture(ev.pointerId) } catch { /* ignore */ }
    }
    const pt = clientToSvg2d(ev.clientX, ev.clientY)
    if (!pt) return
    if (drag2d.mode === 'pan') {
      panActive = true
      pan2dFrom(drag2d.startView, pt.x - drag2d.startSvgX, pt.y - drag2d.startSvgY, 180)
    } else {
      const cx = Math.max(PAD2.l, Math.min(W2 - PAD2.r, pt.x))
      const cy = Math.max(PAD2.t, Math.min(H2 - PAD2.b, pt.y))
      brushRect = { x0: drag2d.startSvgX, y0: drag2d.startSvgY, x1: cx, y1: cy }
    }
  }

  function on2dPointerUp(ev: PointerEvent) {
    if (!drag2d || ev.pointerId !== drag2d.pointerId) return
    const d = drag2d
    drag2d = null
    panActive = false
    if (svg2dEl?.hasPointerCapture(ev.pointerId)) {
      try { svg2dEl.releasePointerCapture(ev.pointerId) } catch { /* ignore */ }
    }
    const br = brushRect
    brushRect = null
    if (!d.moved) return
    justDragged2d = true
    setTimeout(() => { justDragged2d = false }, 50)
    if (d.mode === 'pan') {
      if (pendingLiveZoom !== null || liveZoomView !== null) commitLiveZoom()
      return
    }
    if (d.mode === 'brush' && br) {
      const bw = Math.abs(br.x1 - br.x0)
      const bh = Math.abs(br.y1 - br.y0)
      if (bw < 10 && bh < 10) return
      const xLo = PAD2.l + plot2dMeta.xPadInset
      const xHi = W2 - PAD2.r - plot2dMeta.xPadInset
      const yLo = PAD2.t
      const yHi = H2 - PAD2.b
      const plotW = Math.max(1, xHi - xLo)
      const plotH = Math.max(1, yHi - yLo)
      const fx0 = Math.max(0, Math.min(1, (Math.min(br.x0, br.x1) - xLo) / plotW))
      const fx1 = Math.max(0, Math.min(1, (Math.max(br.x0, br.x1) - xLo) / plotW))
      const fyS0 = Math.max(0, Math.min(1, (Math.min(br.y0, br.y1) - yLo) / plotH))
      const fyS1 = Math.max(0, Math.min(1, (Math.max(br.y0, br.y1) - yLo) / plotH))
      const fy0 = plot2dMeta.yBetterHigh ? 1 - fyS1 : fyS0
      const fy1 = plot2dMeta.yBetterHigh ? 1 - fyS0 : fyS1
      const sv = d.startView
      const nx0 = sv.x0 + fx0 * (sv.x1 - sv.x0)
      const nx1 = sv.x0 + fx1 * (sv.x1 - sv.x0)
      const ny0 = sv.y0 + fy0 * (sv.y1 - sv.y0)
      const ny1 = sv.y0 + fy1 * (sv.y1 - sv.y0)
      clearLiveZoomTimers()
      pendingLiveZoom = null
      liveZoomView = null
      if (zoomSheetEl) zoomSheetEl.style.transform = ''
      suppressPlotAnim = true
      zoomView = toCommittedZoom(clampZoomWindow({
        x0: bw >= 10 ? nx0 : sv.x0,
        x1: bw >= 10 ? nx1 : sv.x1,
        y0: bh >= 10 ? ny0 : sv.y0,
        y1: bh >= 10 ? ny1 : sv.y1,
      }))
    }
  }

  function on2dDblClick(ev: MouseEvent) {
    if (!canZoom2d) return
    const pt = clientToSvg2d(ev.clientX, ev.clientY)
    if (!pt || pt.x < PAD2.l || pt.x > W2 - PAD2.r || pt.y < PAD2.t || pt.y > H2 - PAD2.b) return
    zoom2dAt(ev.shiftKey ? 2 : 0.5, pt.x, pt.y, 0)
  }

  $effect(() => {
    const el = svg2dEl
    if (!el) return
    const onWheel = (ev: WheelEvent) => {
      if (!canZoom2d) return
      const activeZ = currentGestureZoom()
      const atFullFit = isUnitZoom(activeZ)
      // At 1x fit without Ctrl/Cmd, always let downward scroll move to the scorecard below
      // and let upward scroll return to the top of the page when scrolled past the header.
      if (!ev.ctrlKey && !ev.metaKey && atFullFit) {
        if (ev.deltaY >= 0 || window.scrollY > 24) return
      }
      const pt = clientToSvg2d(ev.clientX, ev.clientY)
      if (!pt || pt.x < PAD2.l || pt.x > W2 - PAD2.r || pt.y < PAD2.t || pt.y > H2 - PAD2.b) return
      ev.preventDefault()
      const factor = Math.max(0.75, Math.min(1.35, Math.exp(ev.deltaY * 0.004)))
      zoom2dAt(factor, pt.x, pt.y, 115)
    }
    const onTouchStart = (ev: TouchEvent) => {
      if (!canZoom2d) return
      const activeZ = currentGestureZoom()
      if (ev.touches.length === 2) {
        const a = ev.touches[0]!
        const b = ev.touches[1]!
        const mid = clientToSvg2d((a.clientX + b.clientX) / 2, (a.clientY + b.clientY) / 2)
        const dist = Math.hypot(b.clientX - a.clientX, b.clientY - a.clientY)
        if (mid && dist > 10) {
          ev.preventDefault()
          touchGesture2d = {
            kind: 'pinch',
            startDist: dist,
            startMid: mid,
            startView: { ...activeZ },
          }
        }
      } else if (ev.touches.length === 1 && !isUnitZoom(activeZ)) {
        const t = ev.touches[0]!
        touchGesture2d = {
          kind: 'pan',
          startClientX: t.clientX,
          startClientY: t.clientY,
          startView: { ...activeZ },
          moved: false,
        }
      }
    }
    const onTouchMove = (ev: TouchEvent) => {
      if (!touchGesture2d) return
      if (touchGesture2d.kind === 'pinch' && ev.touches.length === 2) {
        ev.preventDefault()
        const a = ev.touches[0]!
        const b = ev.touches[1]!
        const dist = Math.hypot(b.clientX - a.clientX, b.clientY - a.clientY)
        if (dist < 10) return
        const factor = touchGesture2d.startDist / dist
        zoom2dAt(factor, touchGesture2d.startMid.x, touchGesture2d.startMid.y, 180, touchGesture2d.startView)
        justDragged2d = true
      } else if (touchGesture2d.kind === 'pan' && ev.touches.length === 1) {
        const t = ev.touches[0]!
        const rect = el.getBoundingClientRect()
        if (!touchGesture2d.moved && Math.hypot(t.clientX - touchGesture2d.startClientX, t.clientY - touchGesture2d.startClientY) < 6) return
        touchGesture2d.moved = true
        ev.preventDefault()
        const dxSvg = ((t.clientX - touchGesture2d.startClientX) / Math.max(1, rect.width)) * W2
        const dySvg = ((t.clientY - touchGesture2d.startClientY) / Math.max(1, rect.height)) * H2
        pan2dFrom(touchGesture2d.startView, dxSvg, dySvg, 180)
        justDragged2d = true
      }
    }
    const onTouchEnd = () => {
      if (touchGesture2d && (touchGesture2d.kind === 'pinch' || touchGesture2d.moved)) {
        if (pendingLiveZoom !== null || liveZoomView !== null) commitLiveZoom()
        setTimeout(() => { justDragged2d = false }, 60)
      }
      touchGesture2d = null
    }
    const onKeyDown = (ev: KeyboardEvent) => {
      if (ev.defaultPrevented) return
      if (ev.key === 'Escape' && isZoomed2d && !codeModalTarget && !inspectedDot && !nearby.length && drawer !== 'rankings') {
        resetZoom2d()
      }
    }
    el.addEventListener('wheel', onWheel, { passive: false })
    el.addEventListener('touchstart', onTouchStart, { passive: false })
    el.addEventListener('touchmove', onTouchMove, { passive: false })
    el.addEventListener('touchend', onTouchEnd)
    el.addEventListener('touchcancel', onTouchEnd)
    window.addEventListener('keydown', onKeyDown)
    return () => {
      clearLiveZoomTimers()
      el.removeEventListener('wheel', onWheel)
      el.removeEventListener('touchstart', onTouchStart)
      el.removeEventListener('touchmove', onTouchMove)
      el.removeEventListener('touchend', onTouchEnd)
      el.removeEventListener('touchcancel', onTouchEnd)
      window.removeEventListener('keydown', onKeyDown)
    }
  })

  // Hover/pin-free geometry so moving the pointer across the plot never re-runs curved label layout
  const stableCurves2d = $derived.by<Curve2D[]>(() => {
    const out: Curve2D[] = []
    const xIsAssur = !activeBenchmark && chartX.length === 1 && chartX[0] === 'assurance'
    const yIsAssur = !activeBenchmark && chartY.length === 1 && chartY[0] === 'assurance'
    for (const rc of rawCurves2d) {
      const pts = rc.rawPts.map(([rx, ry]) => ({ x: px2X(rx), y: px2Y(ry) }))
      let ciBar: Curve2D['ciBar']
      const lastRaw = rc.rawPts[rc.rawPts.length - 1]
      const lastPt = pts[pts.length - 1]
      if (lastRaw && lastPt && (xIsAssur || yIsAssur)) {
        const hw = Math.max(0, (rc.lang.assuranceHi - rc.lang.assuranceLo) / 2)
        if (hw > 0.25) {
          if (xIsAssur) {
            const lo = Math.abs(lastRaw[0] - rc.lang.assurance) < 0.2 ? rc.lang.assuranceLo : Math.max(0, lastRaw[0] - hw)
            const hi = Math.abs(lastRaw[0] - rc.lang.assurance) < 0.2 ? rc.lang.assuranceHi : Math.min(100, lastRaw[0] + hw)
            ciBar = { x1: px2X(lo), y1: lastPt.y, x2: px2X(hi), y2: lastPt.y, horiz: true }
          } else {
            const lo = Math.abs(lastRaw[1] - rc.lang.assurance) < 0.2 ? rc.lang.assuranceLo : Math.max(0, lastRaw[1] - hw)
            const hi = Math.abs(lastRaw[1] - rc.lang.assurance) < 0.2 ? rc.lang.assuranceHi : Math.min(100, lastRaw[1] + hw)
            ciBar = { x1: lastPt.x, y1: px2Y(lo), x2: lastPt.x, y2: px2Y(hi), horiz: false }
          }
        }
      }
      out.push({
        lang: rc.lang,
        pts,
        rawPts: rc.rawPts,
        ...(ciBar ? { ciBar } : {}),
        isKey: rc.isKey,
        score: rc.score,
      })
    }
    return out
  })

  const curves2d = $derived.by<Curve2D[]>(() =>
    [...stableCurves2d].sort((a, b) => {
      const pa = a.lang.id === pinnedLang?.id ? 4 : a.lang.id === hoveredLang?.id ? 3 : a.lang.isDisp ? 2 : a.isKey ? 1 : 0
      const pb = b.lang.id === pinnedLang?.id ? 4 : b.lang.id === hoveredLang?.id ? 3 : b.lang.isDisp ? 2 : b.isKey ? 1 : 0
      return pa - pb
    }),
  )

  const plottedLangIds = $derived(new Set(stableCurves2d.map(c => c.lang.id)))
  const curveByLangId = $derived(new Map(stableCurves2d.map(c => [c.lang.id, c])))

  function plotName(lang: HvLangRow) {
    return phone.current && !lang.isIdeal ? lang.label.split(' (')[0]! : lang.label
  }

  function ensureFrontierDetailsLoaded() {
    if (frontierDetails || frontierDetailsLoading) return
    frontierDetailsLoading = true
    frontierDetailsError = null
    void loadFrontierDetails()
      .then(payload => {
        frontierDetails = payload
        frontierDetailsError = null
      })
      .catch(err => {
        frontierDetailsError = err instanceof Error ? err.message : 'Network error'
      })
      .finally(() => {
        frontierDetailsLoading = false
      })
  }

  function prefetchDotInspectorData(langId?: string) {
    if (isSaveDataEnabled()) return
    if (!activeBenchmark && !frontierDetails && !frontierDetailsLoading && !frontierDetailsError) {
      ensureFrontierDetailsLoaded()
    }
    if (langId) prefetchLangBundle(langId)
  }

  // Silently warm frontier details + pinned language source bundle during idle time well after initial paint / view transitions.
  $effect(() => {
    if (!showScorecard || typeof window === 'undefined' || isSaveDataEnabled()) return
    let idleId: number | null = null
    const ric = (window as Window & {
      requestIdleCallback?: (cb: () => void, opts?: { timeout: number }) => number
      cancelIdleCallback?: (id: number) => void
    }).requestIdleCallback
    const cancelRic = (window as Window & { cancelIdleCallback?: (id: number) => void }).cancelIdleCallback
    const timer = setTimeout(() => {
      const warm = () => {
        prefetchDotInspectorData(untrack(() => pinnedLangId))
      }
      if (ric) idleId = ric(warm, { timeout: 2000 })
      else warm()
    }, 1500)
    return () => {
      clearTimeout(timer)
      if (idleId != null && cancelRic) cancelRic(idleId)
    }
  })

  function openDotInspector(lang: HvLangRow, dotIdx: number) {
    commitSelection(lang.id, dotIdx, { suppressPointer: true, pushUrl: false })
    inspectedDot = { langId: lang.id, dotIdx }
    prefetchLangBundle(lang.id)
    const needsFrontier =
      !activeBenchmark && (Boolean(paretoPair.kind) || singlePointNeedsFrontierDetails(lang, chartX, chartY))
    if (needsFrontier && !frontierDetails) {
      ensureFrontierDetailsLoaded()
    }
    scheduleUrlSync()
  }

  const dotInspectorState = $derived.by<DotInspectorState | null>(() => {
    const sel = inspectedDot
    if (!sel) return null
    const c = curveByLangId.get(sel.langId)
    if (!c) return null
    const bm = activeBenchmark
    const sb = singleBmData
    if (bm && sb) {
      const rows = sb.rowsByLang.get(c.lang.id) ?? []
      return buildSingleBenchmarkInspectorState({
        lang: c.lang,
        bm,
        rows,
        dotIdx: sel.dotIdx,
        plotTitle: plot2dMeta.title,
        xLabel: sb.mode === 'd1-ss' ? 'Code Size' : sb.mode === 'd2-web' ? 'Max Tail' : sb.mode === 'd6-loc' ? 'Cold Build' : 'Memory',
        yLabel: sb.mode === 'd2-web' ? 'Throughput' : sb.mode === 'd6-loc' ? 'Leaf Edit' : 'Wall Time',
        fmtX: plot2dMeta.fmtX,
        fmtY: plot2dMeta.fmtY,
        rawPts: c.rawPts,
        warmJit,
        bounds: summary.bounds,
      })
    }
    if (!bm && paretoPair.kind && c.rawPts.length > 0) {
      const hasFrontier =
        (paretoPair.kind === 'suite-ps' && Boolean(c.lang.d1?.frontierPS?.length)) ||
        (paretoPair.kind === 'suite-pa' && Boolean(c.lang.d1?.frontierPA?.length)) ||
        (paretoPair.kind === 'clbg-ss' && Boolean(c.lang.d1?.frontierSS?.length)) ||
        (paretoPair.kind === 'clbg-sm' && Boolean(c.lang.d1?.frontierSM?.length)) ||
        (paretoPair.kind === 'suite-sc' && Boolean(c.lang.frontierSC?.length)) ||
        (paretoPair.kind === 'tfb-web' && Boolean(c.lang.d2?.frontierWeb?.length))
      if (hasFrontier) {
        return buildFrontierInspectorState({
          lang: c.lang,
          dotIdx: sel.dotIdx,
          plotTitle: plot2dMeta.title,
          pairKind: paretoPair.kind,
          swapped: paretoPair.swapped,
          warmJit,
          xLabel: xSpec.title,
          yLabel: ySpec.title,
          fmtX: plot2dMeta.fmtX,
          fmtY: plot2dMeta.fmtY,
          rawPts: c.rawPts,
          payload: frontierDetails,
          loadError: frontierDetailsError,
          bounds: summary.bounds,
          benchmarkById,
        })
      }
    }
    const ev = composedEvalByLang.get(c.lang.id)
    const rawPt = c.rawPts[sel.dotIdx] ?? c.rawPts[0]
    return buildSinglePointInspectorState({
      lang: c.lang,
      plotTitle: plot2dMeta.title,
      chartX,
      chartY,
      strictSafe,
      warmJit,
      xText: ev?.x?.text ?? (rawPt ? plot2dMeta.fmtX(rawPt[0]) : '—'),
      yText: ev?.y?.text ?? (rawPt ? plot2dMeta.fmtY(rawPt[1]) : '—'),
      payload: frontierDetails,
      loadError: frontierDetailsError,
      benchmarkById,
    })
  })

  // Curved, line-embedded, prominence-prioritized layout for EVERY visible language (strictly decoupled from hover)
  const curvedLayoutCache = createCurvedLayoutCache(12)
  let lastSettledCurvedLayout: CurvedPlotLayout = {
    curvePaths: new Map<string, string>(),
    prominenceByLang: new Map<string, LangVisualMeta>(),
    labels: [],
  }

  const curvedLayout2d = $derived.by(() => {
    if (!showCurvedLabels) {
      return {
        curvePaths: new Map<string, string>(),
        prominenceByLang: new Map<string, LangVisualMeta>(),
        labels: [],
      }
    }
    const opts: CurvedPlotLayoutOptions = {
      curves: stableCurves2d.map(c => ({ lang: c.lang, pts: c.pts, rawPts: c.rawPts, score: c.score })),
      bounds: { xMin: PAD2.l, xMax: W2 - PAD2.r, yMin: PAD2.t, yMax: H2 - PAD2.b },
      phone: phone.current,
      xBetterHigh: plot2dMeta.idealRight,
      yBetterHigh: plot2dMeta.yBetterHigh,
      zoomFactor: zoomFactor2d,
      showIdeal,
      includeScore: showLabelScores,
    }
    // During an active curve morph (e.g., Cold CLI <-> Warm JIT), labels are hidden with opacity: 0,
    // so hold the settled layout until animation completes (0 ms click cost and 0 hidden SVG churn).
    if (animCurves != null && lastSettledCurvedLayout.labels.length > 0) {
      return lastSettledCurvedLayout
    }
    const layout = curvedLayoutCache.get(opts)
    lastSettledCurvedLayout = layout
    return layout
  })

  function langStrokeColor(col: string, greyMix: number, active: boolean, hasHov: boolean, isDisp: boolean): string {
    if (isDisp || active) return col
    const mix = hasHov ? Math.max(greyMix, 0.78) : smartFade ? greyMix : 0
    if (mix <= 0.02) return col
    const pct = Math.max(6, Math.round((1 - mix) * 100))
    return `color-mix(in oklab, ${col} ${pct}%, var(--fg-faint))`
  }

  function langLabelColor(col: string, greyMix: number, effProm: number, active: boolean, hasHov: boolean, isDisp: boolean): string {
    if (isDisp) return 'var(--ok)'
    if (active) return `color-mix(in oklab, ${col} 78%, var(--fg))`
    const mix = hasHov ? Math.max(greyMix, 0.82) : smartFade ? greyMix : 0
    if (mix > 0.02) {
      const colPct = Math.max(8, Math.round((1 - mix) * 78))
      return `color-mix(in oklab, ${col} ${colPct}%, var(--fg-muted))`
    }
    return `color-mix(in oklab, ${col} ${Math.round(64 + effProm * 14)}%, var(--fg))`
  }

  const orderedLabels2d = $derived.by(() =>
    [...curvedLayout2d.labels].sort((a, b) => {
      const p = (id: string, isDisp: boolean, prom: number) =>
        id === hoveredLang?.id ? 40 : id === pinnedLang?.id ? 30 : isDisp ? 20 : prom * 10
      return p(a.lang.id, a.lang.isDisp, a.prominence) - p(b.lang.id, b.lang.isDisp, b.prominence)
    }),
  )

  // ── Reversible 2D SVG Interpolator (pre-paint to prevent frame-0 destination flashes) ──
  type AnimCurve = AnimCurveLike<HvLangRow> & {
    ciBar?: { x1: number; y1: number; x2: number; y2: number; horiz: boolean }
  }

  let animCurves = $state.raw<AnimCurve[] | null>(null)
  let plotAnimRaf = 0
  let prevPlotGeomKey = ''
  let prevSnapCurves: AnimCurve[] = []
  let animRefMaxDisp = 0

  $effect.pre(() => {
    if (!belowFoldReady) {
      if (plotAnimRaf) {
        cancelAnimationFrame(plotAnimRaf)
        plotAnimRaf = 0
      }
      prevPlotGeomKey = ''
      animRefMaxDisp = 0
      animCurves = null
      return
    }
    const modeNow = plotMode
    const cur = stableCurves2d
    const targetCurves: AnimCurve[] = cur.map(c => {
      const pts = c.pts.map(p => ({ x: p.x, y: p.y }))
      return {
        id: c.lang.id,
        lang: c.lang,
        pts,
        dotPts: pts,
        rawPts: c.rawPts,
        isKey: c.isKey,
        score: c.score,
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

    const skipAnim = suppressPlotAnim
    suppressPlotAnim = false
    if (!prevPlotGeomKey || modeNow !== '2d' || reducedMotion || skipAnim) {
      if (plotAnimRaf) {
        cancelAnimationFrame(plotAnimRaf)
        plotAnimRaf = 0
      }
      prevPlotGeomKey = modeNow === '2d' ? geomKey : ''
      prevSnapCurves = targetCurves
      animRefMaxDisp = 0
      animCurves = null
      return
    }

    if (geomKey === prevPlotGeomKey) {
      if (!plotAnimRaf) {
        prevSnapCurves = targetCurves
      }
      return
    }

    const wasAnimating = plotAnimRaf !== 0
    if (plotAnimRaf) {
      cancelAnimationFrame(plotAnimRaf)
      plotAnimRaf = 0
    }

    prevPlotGeomKey = geomKey
    const curveTracks = buildCurveAnimTracks(prevSnapCurves, targetCurves, { x: PAD2.l, y: H2 - PAD2.b })
    const { maxPx, maxAlpha } = maxTrackDisplacement(curveTracks)
    if (!wasAnimating) {
      animRefMaxDisp = maxPx
    } else if (maxPx > animRefMaxDisp) {
      animRefMaxDisp = maxPx
    }

    const duration = computeReversibleDuration(maxPx, maxAlpha, animRefMaxDisp, wasAnimating)
    if (duration <= 0) {
      prevSnapCurves = targetCurves
      animRefMaxDisp = 0
      animCurves = null
      return
    }

    // Paint frame 0 from exact starting positions synchronously so curves never flash to the destination.
    const startFrame = evalCurveAnimTracks(curveTracks, 0)
    prevSnapCurves = startFrame
    animCurves = startFrame

    const startTs = performance.now()
    const step = (now: number) => {
      const rawT = Math.max(0, Math.min(1, (now - startTs) / duration))
      if (rawT >= 1) {
        plotAnimRaf = 0
        prevSnapCurves = targetCurves
        animRefMaxDisp = 0
        animCurves = null
        return
      }
      const frameCurves = evalCurveAnimTracks(curveTracks, easeOutCubic(rawT))
      prevSnapCurves = frameCurves
      animCurves = frameCurves
      plotAnimRaf = requestAnimationFrame(step)
    }
    plotAnimRaf = requestAnimationFrame(step)
  })

  const displayCurves2d = $derived.by<AnimCurve[]>(() => {
    const list: AnimCurve[] =
      animCurves ??
      curves2d.map(c => ({
        id: c.lang.id,
        lang: c.lang,
        pts: c.pts,
        dotPts: c.pts,
        rawPts: c.rawPts,
        ...(c.ciBar ? { ciBar: c.ciBar } : {}),
        isKey: c.isKey,
        score: c.score,
        alpha: 1,
      }))
    const promMap = curvedLayout2d.prominenceByLang
    return [...list].sort((a, b) => {
      const score = (c: AnimCurve) =>
        c.lang.id === hoveredLang?.id
          ? 40
          : c.lang.id === pinnedLang?.id
            ? 30
            : c.lang.isDisp
              ? 20
              : (promMap.get(c.lang.id)?.prominence ?? 0.4) * 10
      return score(a) - score(b)
    })
  })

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
    const left = phone.current ? 46 : PAD2.l + 26
    const right = phone.current ? 30 : PAD2.r + 26
    profileOrder.forEach((id, i) => {
      const x = left + (i / (n - 1)) * (W2 - left - right)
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
        const cell = readLangMetric(l, mid, strictSafe, warmJit)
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
    const key = W2 + ':' + order.join(',')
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
  let moved3d = false
  let drag3dX = 0
  let drag3dY = 0

  function on3dDown(ev: PointerEvent) {
    dragging3d = true
    moved3d = false
    drag3dX = ev.clientX
    drag3dY = ev.clientY
    ;(ev.target as Element).setPointerCapture(ev.pointerId)
  }
  function on3dMove(ev: PointerEvent) {
    if (!dragging3d) return
    const dx = ev.clientX - drag3dX
    const dy = ev.clientY - drag3dY
    if (!moved3d && Math.hypot(dx, dy) < 6) return
    moved3d = true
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
  const d1CubeLangs = $derived(visibleLangs.filter(l =>
    l.d1 != null && (!showTopOnly || l.isDisp || KEY_CURVES.has(l.id) || l.id === pinnedLang?.id || l.id === hoveredLangId),
  ))
  const pareto3dIds = $derived.by(() => {
    const set = new Set<string>()
    for (const a of d1CubeLangs) {
      const ad = a.d1!
      const aSpd = warmJit && ad.warmFastestSpeed != null ? ad.warmFastestSpeed : ad.fastestSpeed
      const dominated = d1CubeLangs.some(b => {
        if (b.id === a.id || b.isIdeal) return false
        const bd = b.d1!
        const bSpd = warmJit && bd.warmFastestSpeed != null ? bd.warmFastestSpeed : bd.fastestSpeed
        return (
          bd.fastestGz <= ad.fastestGz &&
          bd.geoMemMb <= ad.geoMemMb &&
          bSpd <= aSpd &&
          (bd.fastestGz < ad.fastestGz || bd.geoMemMb < ad.geoMemMb || bSpd < aSpd)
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
        const spd = warmJit && d1.warmFastestSpeed != null ? d1.warmFastestSpeed : d1.fastestSpeed
        const u = normLogCube(d1.fastestGz, 220, 2600)
        const v = normLogCube(d1.geoMemMb, 0.5, 600)
        const w = -normLogCube(spd, 1, 80)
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

  let nearby = $state.raw<HvLangRow[]>([])

  function inspectTap(ev: MouseEvent & { currentTarget: SVGSVGElement }) {
    if (!ev.detail) return
    if (plotMode === '3d' && moved3d) {
      ev.stopPropagation()
      return
    }
    if ((plotMode === '2d' || activeBenchmark) && justDragged2d) {
      ev.stopPropagation()
      return
    }
    if (!phone.current && !('pointerType' in ev && ev.pointerType === 'touch')) return
    const traces = plotMode === 'profile' ? displayProfileTraces
      : plotMode === '3d' ? points3d.map(p => ({ lang: p.lang, segments: [[p]] }))
      : displayCurves2d.filter(c => !c.exiting).map(c => ({ lang: c.lang, segments: [c.pts] }))
    const hits = nearbyLanguages(ev.currentTarget, ev, traces)
    if (!hits.length) return
    ev.stopPropagation()
    pointerHover = null
    if (hits.length === 1) {
      const dotEl = (ev.target as Element | null)?.closest?.('.dot-hit')
      const dotIdxAttr = dotEl?.getAttribute('data-dot-idx')
      if (dotIdxAttr != null && (plotMode === '2d' || activeBenchmark)) {
        openDotInspector(hits[0]!, Number(dotIdxAttr))
      } else {
        pinLanguage(hits[0]!.id)
      }
    } else {
      nearby = hits
    }
  }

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
        const c = readLangMetric(l, mid, strictSafe, warmJit)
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

    if (plotMode === 'crossover') {
      const hit = crossoverRankById.get(l.id)
      const prof =
        hit?.profile ??
        extractAmortizationProfile(l, {
          baselineSpeed: crossoverBaselineSpeed,
          strictSafe,
          warmJit,
        })
      if (!prof || (!l.isIdeal && prof.assurance < crossoverEffectiveMinAssur)) {
        return { lang: l, primary: '—', sub: !prof ? 'missing startup or speed' : `assurance < ${crossoverEffectiveMinAssur}`, barPct: 0, sortKey: null }
      }
      const b = hit?.breakdown ?? computeAmortizedTime(prof, crossoverParams)
      const domLabel =
        b.dominant === 'compute'
          ? 'compute'
          : b.dominant === 'edits'
            ? 'edits'
            : b.dominant === 'cold'
              ? 'cold build'
              : 'startup'
      const domPct = Math.round(b.shares[b.dominant] * 100)
      const relBar = crossoverBestSec > 0 && b.totalSec > 0 ? Math.max(8, Math.min(100, (crossoverBestSec / b.totalSec) * 100)) : 50
      return {
        lang: l,
        primary: fmtDurationSec(b.totalSec),
        sub: `${domPct}% ${domLabel} · ${prof.isCompiled ? 'compiled' : 'zero-build'}`,
        barPct: +relBar.toFixed(1),
        sortKey: -b.totalSec,
      }
    }

    if (plotMode === '3d') {
      if (!l.d1) return { lang: l, primary: '—', sub: 'no local Numeric data', barPct: 0, sortKey: null }
      const hv3 = warmJit && l.d1.warmHv != null ? l.d1.warmHv : l.d1.hv
      const spd3 = warmJit && l.d1.warmFastestSpeed != null ? l.d1.warmFastestSpeed : l.d1.fastestSpeed
      return {
        lang: l,
        primary: hv3.toFixed(1),
        sub: `${spd3.toFixed(2)}× · ${Math.round(l.d1.geoMemMb)} MB · ${Math.round(l.d1.fastestGz)} B`,
        barPct: hv3,
        sortKey: hv3,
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
      primary: comb.toFixed(1),
      sub: `${ySpec.title} ${ry.text} · ${xSpec.title} ${rx.text}`,
      barPct: comb,
      sortKey: comb,
    }
  }

  function dispEvidence(lang: HvLangRow, ranking = false) {
    if (lang.isIdeal) return 'Projected'
    if (!lang.isDisp) return null
    if (activeBenchmark) {
      const task = effTask(lang, activeBenchmark.id)
      return task ? (task.calibrated ? 'Calibrated' : 'Direct') : null
    }
    if (plotMode === '3d' || plotMode === 'crossover') return 'Direct'
    const metrics = plotMode === 'profile' ? profileOrder
      : ranking && effRankSort === 'y' ? ySet
      : ranking && effRankSort === 'x' ? xSet
      : [...ySet, ...xSet]
    const available = metrics.filter(id => id !== 'assurance' && readLangMetric(lang, id, strictSafe, warmJit).norm != null)
    if (!available.length) return null
    return 'Direct'
  }

  const rankedEntries = $derived.by<RankedEntry[]>(() =>
    visibleLangs
      .filter(l => !l.isIdeal)
      .map(rankEntryFor)
      .sort((a, b) => {
        if (a.sortKey == null && b.sortKey == null) return a.lang.label.localeCompare(b.lang.label)
        if (a.sortKey == null) return 1
        if (b.sortKey == null) return -1
        if (b.sortKey !== a.sortKey) return b.sortKey - a.sortKey
        return (effExec(b.lang) ?? -1) - (effExec(a.lang) ?? -1)
      }),
  )

  const lensLeader = $derived(rankedEntries.find(r => r.sortKey != null) ?? null)
  const dispRibbonEntry = $derived(dispTodayRow ? rankEntryFor(dispTodayRow) : null)
  const goalRibbonEntry = $derived(dispIdealRow ? rankEntryFor(dispIdealRow) : null)

  const pinnedLang = $derived(visibleLangs.find(l => l.id === pinnedLangId) ?? rankedEntries[0]?.lang ?? null)
  const hoveredLang = $derived(hoveredLangId ? visibleLangs.find(l => l.id === hoveredLangId) ?? null : null)
  const focusLang = $derived(hoveredLang ?? pinnedLang)

  const activeFocusCurve = $derived((plotMode === '2d' || activeBenchmark) && focusLang ? curveByLangId.get(focusLang.id) ?? null : null)
  const activeDotIdx = $derived.by(() => {
    const pts = activeFocusCurve?.pts
    if (!pts || pts.length === 0 || !focusLang) return 0
    return resolveActiveDotIdx(focusLang.id, pts.length, selection, pointerHover)
  })

  const activeSelectedRawPt = $derived<[number, number] | null>(
    activeFocusCurve?.rawPts?.[activeDotIdx] ?? null,
  )

  const filteredRankEntries = $derived.by(() => {
    const indexed = rankedEntries.map((entry, i) => ({ entry, rank: i + 1 }))
    const q = rankingsSearch.trim().toLowerCase()
    if (!q) return indexed
    const scoreMatch = (l: HvLangRow) => {
      const short = plotName(l).toLowerCase()
      const full = l.label.toLowerCase()
      if (short === q || full === q) return 0
      if (short.startsWith(q) || full.startsWith(q)) return 1
      return 2
    }
    return indexed
      .filter(({ entry }) => entry.lang.label.toLowerCase().includes(q) || plotName(entry.lang).toLowerCase().includes(q))
      .sort((a, b) => scoreMatch(a.entry.lang) - scoreMatch(b.entry.lang) || a.rank - b.rank)
  })

  const selectableLangs = $derived.by(() => {
    const list = rankedEntries.map(e => e.lang)
    return list.length > 0 ? list : visibleLangs
  })

  function stepSelectedLanguage(delta: number) {
    const list = selectableLangs
    if (!list.length) return
    const curIdx = list.findIndex(l => l.id === (focusLang?.id ?? pinnedLang?.id))
    const next = list[((curIdx < 0 ? 0 : curIdx) + delta + list.length) % list.length]!
    commitSelection(next.id, null, { suppressPointer: true })
    liveNotice = `${next.label} selected`
  }

  function stepSelectedDot(delta: number) {
    const targetLang = focusLang
    const curve = activeFocusCurve
    if (!targetLang || !curve) return
    const nextSel = stepPlotSelectionDot(targetLang.id, curve.pts.length, activeDotIdx, delta)
    if (!nextSel || nextSel.dotIdx == null) return
    commitSelection(nextSel.langId, nextSel.dotIdx, { suppressPointer: true })
    const rawPt = curve.rawPts[nextSel.dotIdx]
    if (rawPt) {
      liveNotice = `${targetLang.label}, point ${nextSel.dotIdx + 1} of ${curve.pts.length}: ${plot2dMeta.fmtY(rawPt[1])}, ${plot2dMeta.fmtX(rawPt[0])}`
    }
  }

  function onStageKeyDown(ev: KeyboardEvent) {
    if (plotMode !== '2d' && !activeBenchmark) return
    if (ev.target instanceof HTMLInputElement || ev.target instanceof HTMLSelectElement || ev.target instanceof HTMLTextAreaElement) return
    if (ev.shiftKey && (ev.key === 'ArrowLeft' || ev.key === 'ArrowRight' || ev.key === 'ArrowUp' || ev.key === 'ArrowDown')) {
      const z = currentGestureZoom()
      if (isUnitZoom(z)) return
      ev.preventDefault()
      const stepX = (z.x1 - z.x0) * 0.14
      const stepY = (z.y1 - z.y0) * 0.14
      const dx = ev.key === 'ArrowLeft' ? -stepX : ev.key === 'ArrowRight' ? stepX : 0
      const dySign = plot2dMeta.yBetterHigh ? 1 : -1
      const dy = ev.key === 'ArrowUp' ? stepY * dySign : ev.key === 'ArrowDown' ? -stepY * dySign : 0
      const next = clampZoomWindow({ x0: z.x0 + dx, x1: z.x1 + dx, y0: z.y0 + dy, y1: z.y1 + dy })
      scheduleLiveZoom(next, 110)
      return
    }
    if (ev.key === 'ArrowDown') {
      ev.preventDefault()
      stepSelectedLanguage(1)
    } else if (ev.key === 'ArrowUp') {
      ev.preventDefault()
      stepSelectedLanguage(-1)
    } else if (ev.key === 'ArrowRight') {
      ev.preventDefault()
      stepSelectedDot(1)
    } else if (ev.key === 'ArrowLeft') {
      ev.preventDefault()
      stepSelectedDot(-1)
    } else if (ev.key === '+' || ev.key === '=') {
      ev.preventDefault()
      zoom2dBy(1 / 1.5)
    } else if (ev.key === '-' || ev.key === '_') {
      ev.preventDefault()
      zoom2dBy(1.5)
    } else if (ev.key === '0') {
      ev.preventDefault()
      resetZoom2d()
    } else if ((ev.key === 'Enter' || ev.key === ' ') && focusLang && activeFocusCurve && activeFocusCurve.pts.length > 0) {
      ev.preventDefault()
      openDotInspector(focusLang, activeDotIdx)
    }
  }

  const dispNumbersJump = $derived.by((): { tab: LedgerTab; label: string } => {
    if (activeBenchmark?.domain === 'd5') return { tab: 'proofs', label: '12 proofs ⊞' }
    if (!activeBenchmark && plotMode === '2d' && (ySet.includes('proofs') || xSet.includes('proofs') || xSet.includes('tcbLoc') || ySet.includes('tcbLoc'))) {
      return { tab: 'proofs', label: '12 proofs ⊞' }
    }
    return { tab: 'suite', label: 'Suite data ↓' }
  })

  function assuranceTip(l: HvLangRow): string {
    const b = l.assuranceBreakdown
    const parts = [
      `Assurance ${l.assurance.toFixed(1)} [${l.assuranceLo.toFixed(1)}–${l.assuranceHi.toFixed(1)}] (${l.assuranceClass})`,
      `Lang ${b.lang.toFixed(0)} · Compiler ${b.compiler.toFixed(0)} · Verif ${b.verification.toFixed(0)}${b.aiAudit != null ? ` · AI ${b.aiAudit.toFixed(0)}` : ''}`,
    ]
    if (l.assuranceRangeLo != null && l.assuranceRangeHi != null && l.assuranceRangeHi - l.assuranceRangeLo > 1) {
      parts.push(`Profile span ${l.assuranceRangeLo.toFixed(0)}–${l.assuranceRangeHi.toFixed(0)}`)
    }
    if (l.assuranceNote) parts.push(l.assuranceNote)
    return parts.join(' · ')
  }

  function focusReadout(l: HvLangRow): string {
    if (hoveredDot && hoveredDot.langId === l.id && (plotMode === '2d' || activeBenchmark)) {
      const c = curveByLangId.get(l.id)
      const pt = c?.rawPts[hoveredDot.dotIdx]
      if (c && pt) {
        const dotTag = c.rawPts.length > 1 ? `Dot ${hoveredDot.dotIdx + 1}/${c.rawPts.length} · ` : ''
        const yTitle = activeBenchmark ? (singleBmData?.mode === 'd2-web' ? 'Throughput' : singleBmData?.mode === 'd6-loc' ? 'Leaf Edit' : 'Wall Time') : ySpec.title
        const xTitle = activeBenchmark ? (singleBmData?.mode === 'd1-ss' ? 'Code Size' : singleBmData?.mode === 'd2-web' ? 'Max Tail' : singleBmData?.mode === 'd6-loc' ? 'Cold Build' : 'Memory') : xSpec.title
        return `${dotTag}${yTitle} ${plot2dMeta.fmtY(pt[1])} · ${xTitle} ${plot2dMeta.fmtX(pt[0])} · click dot for score makeup & code`
      }
    }
    if (activeBenchmark) {
      const te = effTask(l, activeBenchmark.id)
      if (!te) return 'not measured on this benchmark'
      return `${te.primaryDisplay}${te.secondaryDisplay ? ` · ${te.secondaryDisplay}` : ''}${te.calibrated ? ' · code size direct' : ''}`
    }
    if (plotMode === 'profile') {
      return profileOrder
        .map(mid => {
          const c = readLangMetric(l, mid, strictSafe, warmJit)
          return c.raw != null ? `${METRIC_DEFS[mid].short} ${METRIC_DEFS[mid].fmt(c.raw)}` : null
        })
        .filter(Boolean)
        .join(' · ')
    }
    if (plotMode === '3d') return rankEntryFor(l).sub
    if (plotMode === 'crossover') {
      const hit = crossoverRankById.get(l.id)
      if (!hit) return 'excluded by filters or missing startup/speed'
      const b = hit.breakdown
      return `${fmtDurationSec(b.totalSec)} total · Cold ${fmtDurationSec(b.coldSec)} + Edits ${fmtDurationSec(b.editsSec)} + Startup ${fmtDurationSec(b.startupSec)} + Compute ${fmtDurationSec(b.computeSec)}`
    }
    const ev = composedEvalByLang.get(l.id)
    const parts: string[] = []
    if (ev?.y) parts.push(`${ySpec.title} ${ev.y.text}`)
    if (ev?.x) parts.push(`${xSpec.title} ${ev.x.text}`)
    if ((chartX.includes('assurance') || chartY.includes('assurance')) && l.assuranceLo != null && l.assuranceHi != null) {
      parts.push(`[${l.assuranceLo.toFixed(1)}–${l.assuranceHi.toFixed(1)}]`)
    }
    return parts.join(' · ') || l.assuranceNote
  }

  // ── Master Scorecard State & Helpers ───────────────────────────────────────
  type ScorecardSortCol = 'balance' | 'assurance' | 'speed' | 'memory' | 'conciseness' | 'compile' | 'locality' | 'startup' | 'web' | 'trust' | 'label'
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
      if (a.isIdeal !== b.isIdeal) return a.isIdeal ? 1 : -1
      if (scorecardSortCol === 'label') return a.label.localeCompare(b.label) * scorecardSortDir
      if (scorecardSortCol === 'assurance') {
        if (a.assurance !== b.assurance) return (a.assurance - b.assurance) * scorecardSortDir
        return (effExec(b) ?? -1) - (effExec(a) ?? -1)
      }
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
  <div class="control-bar">
    <div class="toolbar">
      <div class="modes" role="group" aria-label="Chart type">
        {#each chartTypes as mode}
          <button
            type="button"
            aria-pressed={plotMode === mode.id}
            onclick={() => { if (plotMode !== mode.id) setMode(mode.id) }}
          >
            <svg viewBox="0 0 20 20" aria-hidden="true"><path d={mode.path} /></svg>
            {mode.label}
          </button>
        {/each}
      </div>

      <div class="comparison" class:profile={plotMode === 'profile'}>
        {#if activeBenchmark}
          {#if activeBenchmark.domain === 'd1'}
            <WheelPicker ariaLabel="Compare benchmark results" value={singleBmAxis}
              items={[{ id: 'ss', label: 'Time vs size' }, { id: 'sm', label: 'Time vs RAM' }] as const}
              onSelect={id => { singleBmAxis = id; pushUrlState() }} />
          {/if}
          <button type="button" class="action" onclick={() => pickBenchmark('')}>← All<span class="wide">benchmarks</span></button>
        {:else if plotMode !== '3d' && plotMode !== 'crossover'}
          {#if plotMode === '2d'}
            <WheelPicker ariaLabel="Comparison" value={activePreset?.id} placeholder="Custom axes"
              items={AXIS_PRESETS} onSelect={applyPreset} />
          {/if}
          <button type="button" class="action" aria-label="Edit axes" aria-expanded={drawer === 'axes'}
            onclick={() => toggleDrawer('axes')}>
            <svg viewBox="0 0 20 20" aria-hidden="true"><path d="M3 6h5m4 0h5M3 14h8m4 0h2M8 4v4m4 4v4"/></svg>
            <span><span class="wide">Edit&nbsp;</span>axes</span>
          </button>
        {/if}
      </div>

      <div class="bm-select">
        <WheelPicker ariaLabel="Benchmark" value={activeBenchmarkId} items={benchmarkOptions}
          onSelect={pickBenchmark} />
      </div>
      <div class="tools">
        <button type="button" class="action" aria-expanded={drawer === 'rankings'} onclick={() => toggleDrawer('rankings')}>
          <svg viewBox="0 0 20 20" aria-hidden="true"><path d="M3 5h1M3 10h1M3 15h1M8 5h9M8 10h7M8 15h5"/></svg>
          Rankings<span class="count">{rankedEntries.length}</span>
        </button>
        <button type="button" class="action" aria-expanded={drawer === 'filters'} onclick={() => toggleDrawer('filters')}>
          <svg viewBox="0 0 20 20" aria-hidden="true"><path d="M2 4h16l-6.5 7v5l-3 1v-6Z"/></svg>
          Filters{#if activeFiltersCount}<span class="count">{activeFiltersCount}</span>{/if}
        </button>
        <button type="button" class="action" aria-label="Guide" aria-expanded={drawer === 'guide'} onclick={() => toggleDrawer('guide')}>
          <svg viewBox="0 0 20 20" aria-hidden="true"><circle cx="10" cy="10" r="8"/><path d="M7.5 7.5a2.5 2.5 0 1 1 4 2C10.5 10 10 10.6 10 11.5M10 14h.01"/></svg>
          <span class="wide">Guide</span>
        </button>
      </div>
    </div>

    {#if drawer === 'axes' && !activeBenchmark && plotMode === '2d'}
      <div class="drawer">
        {#each plotAxes as axis}
          {@const vertical = axis === 'y'}
          {@const metrics = vertical ? ySet : xSet}
          {@const name = vertical ? 'Vertical (Y)' : 'Horizontal (X)'}
          <!-- svelte-ignore a11y_no_static_element_interactions -->
          <div class="axis-row" class:over={dragOverSlot === axis}
            ondragover={ev => { ev.preventDefault(); dragOverSlot = axis }}
            ondragleave={() => (dragOverSlot = null)}
            ondrop={ev => onDropSlot(ev, axis)}>
            <strong>{name}</strong>
            <div class="metrics">
              {#each metrics as mid (mid)}
                <span class="metric" draggable="true" role="group"
                  ondragstart={ev => onDragStart(ev, mid, axis)} ondragend={onDragEnd}>
                  {METRIC_DEFS[mid].label}
                  {#if metrics.length > 1}
                    <button type="button" aria-label={`Remove ${METRIC_DEFS[mid].label} from ${name}`}
                      onclick={() => removeMetricFrom(axis, mid)}>×</button>
                  {/if}
                </span>
              {/each}
            </div>
            <WheelPicker ariaLabel={`Add metric to ${name}`} placeholder="+ Add metric"
              items={unusedMetrics.map(id => METRIC_DEFS[id])} onSelect={id => addMetricTo(axis, id)} />
          </div>
        {/each}
        <div class="drawer-footer">
          <span>One metric uses its own units. Multiple metrics average to a score out of 100.</span>
          <button type="button" class="action" onclick={swapAxes}>⇄ Swap axes</button>
        </div>
      </div>
    {:else if drawer === 'axes' && plotMode === 'profile'}
      <div class="drawer">
        <div class="drawer-footer">
          <strong>Axis order</strong>
          <WheelPicker ariaLabel="Add profile axis" placeholder="+ Add axis"
            items={inactiveProfileMetrics.map(id => METRIC_DEFS[id])} onSelect={toggleProfileAxis} />
        </div>
        <div class="metrics profile-order">
          {#each profileOrder as mid, i (mid)}
            {@const label = METRIC_DEFS[mid].label}
            <span class="metric" draggable="true" role="group"
              ondragstart={ev => onDragStart(ev, mid, 'profile')} ondragend={onDragEnd}
              ondragover={ev => ev.preventDefault()} ondrop={ev => onDropProfileChip(ev, i)}>
              {#if i > 0}
                <button type="button" aria-label={`Move ${label} left`} onclick={() => moveProfileAxis(i, -1)}>‹</button>
              {/if}
              <span>{label}</span>
              {#if i < profileOrder.length - 1}
                <button type="button" aria-label={`Move ${label} right`} onclick={() => moveProfileAxis(i, 1)}>›</button>
              {/if}
              {#if profileOrder.length > 2}
                <button type="button" aria-label={`Remove ${label}`} onclick={() => toggleProfileAxis(mid)}>×</button>
              {/if}
            </span>
          {/each}
        </div>
      </div>
    {:else if drawer === 'filters'}
      <div class="drawer" onchange={pushUrlState}>
        <div class="drawer-footer">
          <label>Minimum assurance
            <WheelPicker ariaLabel="Minimum assurance" value={minAssurance}
              items={ASSURANCE_THRESHOLDS.map(id => ({ id, label: ASSURANCE_THRESHOLD_LABELS[id] }))}
              onSelect={id => { minAssurance = id; pushUrlState() }} />
          </label>
          <button type="button" class="action" disabled={!activeFiltersCount} onclick={resetFilters}>Reset</button>
        </div>
        <div class="filter-group">
          {#each FAMILIES as f}
            <label><input type="checkbox" style:accent-color={f.color} bind:checked={enabledFams[f.id]} />{f.label}</label>
          {/each}
        </div>
        <div class="filter-group options">
          <label>
            <input type="checkbox" bind:checked={smartFade} />
            Variably grey out older, cluttered &amp; background languages
            <InfoTip
              align="left"
              title="Variable greying-out"
              text={`Blends curves and labels toward muted ink by mainstream unimportance (${Math.round(DEEMPHASIS_WEIGHTS.unimportance * 100)}%), language age before ${DEEMPHASIS_WEIGHTS.ageRefYear} (${Math.round(DEEMPHASIS_WEIGHTS.age * 100)}%), and local spatial crowding (${Math.round(DEEMPHASIS_WEIGHTS.clutter * 100)}%). Pareto-front curves stay ~2× brighter, Disp stays full color, hovering spotlights any curve, and zooming in automatically lifts greying.`}
            />
          </label>
          <label><input type="checkbox" bind:checked={showLabelScores} />Show ranking scores on curve labels</label>
          <label><input type="checkbox" bind:checked={localOnly} />Local bench/suite languages only (same hardware)</label>
          <label><input type="checkbox" bind:checked={showIdeal} />Show Disp’s target</label>
          <label><input type="checkbox" bind:checked={requireFullCov} />Require all metrics in an average</label>
          <label><input type="checkbox" bind:checked={strictSafe} />Exclude unsafe and FFI runs in Dynamic</label>
          <label><input type="checkbox" bind:checked={showTopOnly} />Show key languages only on the chart</label>
        </div>
        {#if smartFade && (plotMode === '2d' || activeBenchmark)}
          {@const fm = focusLang ? curvedLayout2d.prominenceByLang.get(focusLang.id) : undefined}
          <div class="fade-cue mono muted">
            <span>
              Fade mix: {Math.round(DEEMPHASIS_WEIGHTS.unimportance * 100)}% unimportance · {Math.round(DEEMPHASIS_WEIGHTS.age * 100)}% age (&lt;{DEEMPHASIS_WEIGHTS.ageRefYear}) · {Math.round(DEEMPHASIS_WEIGHTS.clutter * 100)}% local clutter (lifts on zoom)
            </span>
            {#if focusLang && fm}
              <span class="fade-cue-sel">
                {plotName(focusLang)}{#if !focusLang.isDisp}{' '}({fm.year}){/if}:
                {#if focusLang.isDisp}
                  <strong>0% muted</strong> (always highlighted)
                {:else}
                  background fade <strong>{Math.round(fm.greyMix * 100)}%</strong> (highlighted while selected) · age {Math.round(fm.ageFactor * 100)}% · clutter {Math.round(fm.clutter * 100)}%{fm.isParetoFront ? ' · Pareto front' : ` · front layer ${fm.frontLayer}`}
                {/if}
              </span>
            {/if}
          </div>
        {/if}
      </div>
    {/if}
  </div>

  {#if drawer === 'guide'}
    <div class="guide-box">
      <div>
        <div class="kicker">Reading the charts</div>
        <p><strong>Scatter</strong> compares two axes, auto-fitted to visible points. Focus the chart and scroll, pinch, Ctrl+scroll, double-click, or press <kbd>+</kbd>/<kbd>−</kbd> to zoom; drag or <kbd>Shift</kbd>+arrows to pan; <kbd>↑</kbd>/<kbd>↓</kbd> cycles languages, <kbd>←</kbd>/<kbd>→</kbd> steps points, <kbd>Enter</kbd> opens score &amp; code, and <kbd>0</kbd>/<kbd>Esc</kbd> fits all.</p>
        <p><strong>Profile</strong> compares each metric on a 0–100 scale. Drag the axes or use the arrows to reorder them.</p>
        <p><strong>3D</strong> compares speed, memory and code size. Choose an individual benchmark to see its scatter plot.</p>
        <p><strong>Crossover</strong> plots total amortized time <code>T_cold + E·T_incr + N·(T_startup + W·T_steady)</code> on a log-log scale to expose exact break-even points between scripting/JIT and compiled languages.</p>
        <p>Averages use available scores. In Filters, toggle <em>Local bench/suite languages only</em> or <em>Require all metrics</em> to compare strictly complete results.</p>
      </div>
      <div>
        <div class="kicker">BENCHMARKS → METRICS</div>
        <ul class="map-list">
          <li><strong>Numeric loops</strong> (Local suite · 10 tasks) → <code>Speed · Memory · Code Size · Compile</code></li>
          <li><strong>Dynamic &amp; parsing</strong> (Local suite · 4 tasks) → <code>Speed · Memory · Compile</code></li>
          <li><strong>Cold Startup</strong> (Local suite · helloworld) → <code>Startup · Idle RAM</code></li>
          <li><strong>Change Locality (D6)</strong> (Local suite · 3 scaling suites) → <code>Leaf Edit · Cold Build</code></li>
          <li><strong>JIT Mode</strong> (Cold CLI vs. Warm JIT) → <code>Fresh process vs. in-process steady-state (BENCH_ITERS=10)</code></li>
          <li><strong>Web I/O</strong> (TechEmpower R23 · 3 tasks) → <code>Web RPS · Web Tail</code></li>
          <li><strong>Formal Proofs</strong> (Vericoding + TCB) → <code>Proofs · Kernel LOC</code></li>
        </ul>
      </div>
      <div>
        <div class="kicker">CONTINUOUS ASSURANCE (0–100) &amp; DISP DATA</div>
        <ul class="assur-legend">
          <li><strong>Language &amp; profile safety</strong> — memory model, type soundness, null/overflow &amp; race checks, unsafe/FFI flags.</li>
          <li><strong>Compiler &amp; TCB</strong> — verification status, known miscompile class, and log trusted-codebase size (751 LOC Disp vs. 6k Lean 4 vs. 500k+ Z3/LLVM).</li>
          <li><strong>Deterministic &amp; formal checks</strong> — oracle parity, dynamic ASan+UBSan / ReleaseSafe audits, and machine-checked proofs.</li>
          <li>
            <strong>Calibrated AI audit</strong> — dual frontier reviewers (Astra + Neon){#if summary.assuranceMeta?.calibration} calibrated blind on {summary.assuranceMeta.calibration.nCases} cases (panel ROC-AUC {summary.assuranceMeta.calibration.panelRocAuc?.toFixed(2) ?? '—'}, Brier {summary.assuranceMeta.calibration.panelBrierCal?.toFixed(3) ?? '—'}, {Math.round((summary.assuranceMeta.calibration.agreementRate ?? 0) * 100)}% agreement){/if}. Whiskers show credible intervals.
          </li>
        </ul>
        <p><Evidence kind="Direct" /> All Numeric, Dynamic, Startup, Compile Time, and Change Locality measurements run directly on the same bare-metal host via <code>bench/suite/</code> with paired GCC -O2 controls.</p>
        <p><Evidence kind="Projected" /> shows the Disp goal as a hollow point. It never affects rankings.</p>
      </div>
    </div>
  {/if}

  <!-- 2. Fullscreen Graph Stage (Rankings opens on demand as a searchable slide-over drawer) -->
  <div class="graph-stage-wrap">
    <div class="plot-panel fullscreen-panel" bind:this={plotPanelEl}>
      <div class="plot-head">
        <div class="plot-heading">
          <div class="plot-title-group">
            <h2 class="plot-title">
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
                Language profiles · {profileOrder.length} metrics
                <InfoTip
                  align="left"
                  title="Multi-Axis Profile"
                  text="Each vertical bar is one metric normalized 0–100 (higher = better). Reorder axes in the bar above to place any two dimensions side by side and inspect their correlation."
                />
              {:else if plotMode === 'crossover'}
                Amortized total time · Break-even crossover
                <InfoTip
                  align="left"
                  title="Use-Case Amortization & Crossover"
                  text="Models total developer + runtime wall time across E incremental edits, N process runs, and W C-equivalent compute seconds per run. Lower curves are faster; diamonds mark exact algebraic break-even crossovers."
                />
              {:else}
                Speed, memory and code size
              {/if}
            </h2>
            <div class="plot-meta-inline">
              {#if plotMode === '2d' || activeBenchmark}
                <span class="mono muted">{stableCurves2d.length} languages</span>
                <span class="meta-dot" aria-hidden="true">·</span>
              {/if}
              {#if hasAnyWarmJit}
                <div class="jit-switch mono" role="group" aria-label="Execution mode for JIT runtimes">
                  <button
                    type="button"
                    class="mini-btn"
                    class:active={!warmJit}
                    aria-pressed={!warmJit}
                    title="Fresh CLI process execution including startup and JIT compilation"
                    onclick={() => { if (warmJit) { warmJit = false; scheduleUrlSync() } }}
                  >Cold CLI</button>
                  <button
                    type="button"
                    class="mini-btn"
                    class:active={warmJit}
                    aria-pressed={warmJit}
                    title="In-process steady-state medians (BENCH_ITERS=10) for JIT runtimes; AOT languages unchanged"
                    onclick={() => { if (!warmJit) { warmJit = true; scheduleUrlSync() } }}
                  >Warm JIT</button>
                </div>
              {/if}
              <ComparisonLink getLink={comparisonLink} />
            </div>
          </div>
          <div class="plot-actions">
            {#if (plotMode === '2d' || activeBenchmark) && canZoom2d}
              <div class="zoom-pill mono" role="group" aria-label="Chart zoom">
                <button
                  type="button"
                  class="zoom-btn"
                  aria-label="Zoom out"
                  title="Zoom out (−)"
                  disabled={!isZoomed2d}
                  onclick={() => zoom2dBy(1.5)}
                >−</button>
                <output class="zoom-factor" aria-label="Zoom level" aria-live="off">
                  {liveZoomFactor2d < 1.05 ? '1×' : `${liveZoomFactor2d.toFixed(liveZoomFactor2d >= 10 ? 0 : 1)}×`}
                </output>
                <button
                  type="button"
                  class="zoom-btn"
                  aria-label="Zoom in"
                  title="Zoom in (+)"
                  onclick={() => zoom2dBy(1 / 1.5)}
                >+</button>
                <span class="zoom-sep" aria-hidden="true"></span>
                <button
                  type="button"
                  class="zoom-btn zoom-fit"
                  aria-label="Reset zoom"
                  title="Fit all languages (0 or Esc)"
                  disabled={!isZoomed2d}
                  onclick={resetZoom2d}
                >Fit</button>
              </div>
            {/if}
          </div>
        </div>
      </div>

      {#if plotMode === '2d' || activeBenchmark}
        <!-- svelte-ignore a11y_no_noninteractive_tabindex -->
        <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
        <div
          class="plot-stage"
          class:focused={chartFocused}
          bind:this={stageEl}
          role="application"
          tabindex="0"
          aria-label={`${plot2dMeta.title}. Interactive chart.`}
          aria-describedby="plot-keys-hint"
          onfocus={() => (chartFocused = true)}
          onblur={() => (chartFocused = false)}
          onpointermove={onStagePointerMove}
          onkeydown={onStageKeyDown}
        >
          <span id="plot-keys-hint" class="sr-only">
            Up and down arrows change language. Left and right arrows change point along the curve. Enter opens score and code. Plus and minus zoom. Shift plus arrows pan when zoomed. Zero or Escape fits all languages.
          </span>
          <span class="sr-only" aria-live="polite">{liveNotice}</span>
          <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
          <svg
            bind:this={svg2dEl}
            class="plot-svg plot-2d"
            class:zoomable={canZoom2d}
            class:zoomed={isZoomed2d}
            class:panning={panActive}
            class:brushing={!!brushRect}
            onclickcapture={inspectTap}
            onpointerdown={on2dPointerDown}
            onpointermove={on2dPointerMove}
            onpointerup={on2dPointerUp}
            onpointercancel={on2dPointerUp}
            ondblclick={on2dDblClick}
            viewBox={`0 0 ${W2} ${H2}`}
            role="img"
            aria-label={plot2dMeta.title}
          >
          <defs>
            <clipPath id="plot-2d-clip">
              <rect x={PAD2.l - 6} y={PAD2.t - 6} width={W2 - PAD2.l - PAD2.r + 12} height={H2 - PAD2.t - PAD2.b + 12} />
            </clipPath>
            {#if showCurvedLabels}
              {#each orderedLabels2d as lb (lb.lang.id)}
                {#if lb.mode === 'curved'}
                  <path id={lb.pathId} d={lb.pathD} />
                {/if}
              {/each}
            {/if}
          </defs>
          {#each visibleYTicks as t}
            {@const y = px2YAxis(t)}
            <line x1={PAD2.l} y1={y} x2={W2 - PAD2.r} y2={y} class="gridline" />
            <text x={PAD2.l - 8} y={y + 3.5} text-anchor="end" class="ax-tick">{liveAxisMeta2d.fmtY(t)}</text>
          {/each}
          {#each visibleXTicks as t}
            {@const x = px2XAxis(t)}
            <line x1={x} y1={PAD2.t} x2={x} y2={H2 - PAD2.b} class="gridline" />
            <text x={x} y={H2 - PAD2.b + 16} text-anchor="middle" class="ax-tick">{liveAxisMeta2d.fmtX(t)}</text>
          {/each}

          <text x={W2 / 2} y={H2 - 4} text-anchor="middle" class="ax-title">{axisCaption(plot2dMeta.xLabel, xSpec)}</text>
          <text x={14} y={H2 / 2} transform={`rotate(-90 14 ${H2 / 2})`} text-anchor="middle" class="ax-title">{axisCaption(plot2dMeta.yLabel, ySpec)}</text>

          <text
            x={plot2dMeta.idealRight ? W2 - PAD2.r - 4 : PAD2.l + 6}
            y={13}
            text-anchor={plot2dMeta.idealRight ? 'end' : 'start'}
            class="ax-ideal"
          >{plot2dMeta.idealText}</text>

          {#if !displayCurves2d.length}
            <text x={W2 / 2} y={H2 / 2} text-anchor="middle" class="pt-lbl bold">
              {variantsLoading ? 'Loading results…' : 'No matching data for these axes and filters'}
            </text>
          {/if}

          <g clip-path="url(#plot-2d-clip)">
            <g transform={`translate(${PAD2.l + plot2dMeta.xPadInset} ${PAD2.t})`}>
              <g class="plot-zoom-sheet" bind:this={zoomSheetEl}>
                <g transform={`translate(${-(PAD2.l + plot2dMeta.xPadInset)} ${-PAD2.t})`}>
            {#if plot2dMeta.showDispTcbLine && dispTodayRow?.d5.tcbLoc}
              {@const xDisp = px2X(dispTodayRow.d5.tcbLoc)}
              <line x1={xDisp} y1={PAD2.t + 18} x2={xDisp} y2={H2 - PAD2.b} stroke="var(--ok)" stroke-width="1.4" stroke-dasharray="4 3" opacity="0.7" />
              <text x={xDisp + 6} y={H2 - PAD2.b - 18} class="ax-ideal">
                Disp · {dispTodayRow.d5.tcbLoc} LOC (pilot only)
              </text>
            {/if}

            <!-- Layer 1: Smooth monotone Pareto curves + CI whiskers -->
            <g class="plot-curves">
              {#each displayCurves2d as c (c.lang.id)}
                {@const col = familyColor(c.lang.family)}
                {@const promInfo = curvedLayout2d.prominenceByLang.get(c.lang.id)}
                {@const effProm = Math.min(1, (promInfo?.prominence ?? (c.isKey ? 0.72 : 0.32)) + (zoomView ? 0.24 : 0))}
                {@const greyMix = promInfo?.greyMix ?? 0}
                {@const isFront = promInfo?.isParetoFront ?? false}
                {@const isPin = !c.exiting && pinnedLang?.id === c.lang.id}
                {@const isHov = !c.exiting && hoveredLang?.id === c.lang.id}
                {@const active = isPin || isHov}
                {@const hasHov = hoveredLang != null}
                {@const inkCol = langStrokeColor(col, greyMix, active, hasHov, Boolean(c.lang.isDisp))}
                {@const baseOpacity = isHov ? 1 : hasHov ? (c.lang.isDisp ? 0.76 : isPin ? 0.78 : 0.18) : active ? 1 : c.lang.isDisp ? 0.98 : smartFade ? 0.26 + (1 - greyMix) * 0.70 : 0.24 + effProm * 0.7}
                {@const opacity = baseOpacity * c.alpha}
                {@const curveD = c.pts.length > 1 ? (animCurves ? polylinePathD(c.pts) : showCurvedLabels ? (curvedLayout2d.curvePaths.get(c.lang.id) ?? smoothCurvePath(c.pts)) : polylinePathD(c.pts)) : ''}
                <g
                  class="curve-g"
                  class:exiting={c.exiting}
                  role="button"
                  tabindex={-1}
                  aria-label={`Select ${c.lang.label} curve`}
                  {opacity}
                  onmouseenter={ev => { if (!c.exiting) previewCurveHover(c.lang.id, ev) }}
                  onmouseleave={() => clearHoverFor(c.lang.id)}
                  onclick={() => { if (!c.exiting && !justDragged2d) pinLanguage(c.lang.id) }}
                  onkeydown={ev => { if (!c.exiting && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); pinLanguage(c.lang.id) } }}
                >
                  {#if c.ciBar && !animCurves}
                    {@const cb = c.ciBar}
                    <g class="ci-whisker" opacity={active ? 0.85 : c.lang.isDisp ? 0.65 : 0.25 + (1 - greyMix) * 0.3}>
                      <line x1={cb.x1} y1={cb.y1} x2={cb.x2} y2={cb.y2} stroke={inkCol} stroke-width={active ? 1.5 : 1.05} />
                      {#if cb.horiz}
                        <line x1={cb.x1} y1={cb.y1 - 2.6} x2={cb.x1} y2={cb.y1 + 2.6} stroke={inkCol} stroke-width="1" />
                        <line x1={cb.x2} y1={cb.y2 - 2.6} x2={cb.x2} y2={cb.y2 + 2.6} stroke={inkCol} stroke-width="1" />
                      {:else}
                        <line x1={cb.x1 - 2.6} y1={cb.y1} x2={cb.x1 + 2.6} y2={cb.y1} stroke={inkCol} stroke-width="1" />
                        <line x1={cb.x2 - 2.6} y1={cb.y2} x2={cb.x2 + 2.6} y2={cb.y2} stroke={inkCol} stroke-width="1" />
                      {/if}
                    </g>
                  {/if}
                  {#if curveD}
                    <path
                      d={curveD}
                      fill="none"
                      stroke={inkCol}
                      stroke-width={isHov ? 2.7 : isPin || c.lang.isDisp ? 2.3 : isFront ? 1.95 : +(1.05 + (1 - greyMix) * 0.8).toFixed(2)}
                      stroke-dasharray={c.lang.isIdeal ? '5 3' : undefined}
                      stroke-linecap="round"
                      stroke-linejoin="round"
                    />
                  {/if}
                </g>
              {/each}
            </g>

            <!-- Layer 2: Curved, line-embedded, prominence-prioritized language labels for EVERY visible language -->
            {#if showCurvedLabels}
              <g class="plot-labels" class:animating={animCurves != null}>
                {#each orderedLabels2d as lb (lb.lang.id)}
                  {@const col = familyColor(lb.lang.family)}
                  {@const promInfo = curvedLayout2d.prominenceByLang.get(lb.lang.id)}
                  {@const effProm = Math.min(1, lb.prominence + (zoomView ? 0.24 : 0))}
                  {@const greyMix = promInfo?.greyMix ?? 0}
                  {@const isPin = pinnedLang?.id === lb.lang.id}
                  {@const isHov = hoveredLang?.id === lb.lang.id}
                  {@const active = isPin || isHov}
                  {@const hasHov = hoveredLang != null}
                  {@const lblOpacity = isHov ? 1 : hasHov ? (lb.lang.isDisp || isPin ? 0.88 : 0.24) : active || lb.lang.isDisp ? 1 : smartFade ? 0.58 + (1 - greyMix) * 0.40 : 0.56 + effProm * 0.42}
                  {@const lblFill = langLabelColor(col, greyMix, effProm, active, hasHov, Boolean(lb.lang.isDisp))}
                  {@const fs = isHov ? Math.min(14, Math.max(lb.fontSize * 1.1, 10)) : lb.fontSize}
                  {@const haloW = +(fs * 0.44).toFixed(2)}
                  {#if lb.mode === 'curved'}
                    <!-- svelte-ignore a11y_click_events_have_key_events -->
                    <!-- svelte-ignore a11y_no_static_element_interactions -->
                    <text
                      class="curved-lbl"
                      class:bold={lb.lang.isDisp || active || lb.isParetoFront}
                      class:semi={!lb.isParetoFront && !lb.lang.isDisp && !active && lb.prominence >= 0.65}
                      class:disp-lbl={lb.lang.isDisp}
                      font-size={fs}
                      dy="0.33em"
                      style:fill={lblFill}
                      style:stroke-width={`${haloW}px`}
                      opacity={lblOpacity}
                      onmouseenter={ev => previewCurveHover(lb.lang.id, ev)}
                      onmouseleave={() => clearHoverFor(lb.lang.id)}
                      onclick={ev => { ev.stopPropagation(); if (!justDragged2d) pinLanguage(lb.lang.id) }}
                    >
                      <textPath
                        href={`#${lb.pathId}`}
                        startOffset={`${lb.startOffsetPct.toFixed(2)}%`}
                        text-anchor="middle"
                      >{`\u2009${lb.text}\u2009`}</textPath>
                    </text>
                  {:else}
                    <!-- svelte-ignore a11y_click_events_have_key_events -->
                    <!-- svelte-ignore a11y_no_static_element_interactions -->
                    <text
                      x={lb.x}
                      y={lb.y}
                      text-anchor={lb.anchor}
                      class="curved-lbl"
                      class:bold={lb.lang.isDisp || active || lb.isParetoFront}
                      class:semi={!lb.isParetoFront && !lb.lang.isDisp && !active && lb.prominence >= 0.65}
                      class:disp-lbl={lb.lang.isDisp}
                      font-size={fs}
                      style:fill={lblFill}
                      style:stroke-width={`${haloW}px`}
                      opacity={lblOpacity}
                      onmouseenter={ev => previewCurveHover(lb.lang.id, ev)}
                      onmouseleave={() => clearHoverFor(lb.lang.id)}
                      onclick={ev => { ev.stopPropagation(); if (!justDragged2d) pinLanguage(lb.lang.id) }}
                    >{lb.text}</text>
                  {/if}
                {/each}
              </g>
            {/if}

            <!-- Layer 3: Clickable dots on top of curves & embedded labels -->
            <g class="plot-dots">
              {#each displayCurves2d as c (c.lang.id)}
                {@const col = familyColor(c.lang.family)}
                {@const promInfo = curvedLayout2d.prominenceByLang.get(c.lang.id)}
                {@const effProm = Math.min(1, (promInfo?.prominence ?? (c.isKey ? 0.72 : 0.32)) + (zoomView ? 0.24 : 0))}
                {@const greyMix = promInfo?.greyMix ?? 0}
                {@const isPin = !c.exiting && pinnedLang?.id === c.lang.id}
                {@const isHov = !c.exiting && hoveredLang?.id === c.lang.id}
                {@const active = isPin || isHov}
                {@const hasHov = hoveredLang != null}
                {@const inkCol = langStrokeColor(col, greyMix, active, hasHov, Boolean(c.lang.isDisp))}
                {@const dotGroupOp = (isHov ? 1 : hasHov ? (c.lang.isDisp || isPin ? 0.84 : 0.2) : active || c.lang.isDisp ? 1 : smartFade ? 0.30 + (1 - greyMix) * 0.68 : 0.42 + effProm * 0.56) * c.alpha}
                <g class="pt-g" aria-label={`Inspect ${c.lang.label}`} opacity={dotGroupOp} class:exiting={c.exiting}>
                  {#if c.mergingPts}
                    {#each c.mergingPts as mp}
                      {#if c.lang.isDisp}
                        <rect
                          x={mp.x - 3.8}
                          y={mp.y - 3.8}
                          width="7.6"
                          height="7.6"
                          fill={c.lang.isIdeal ? 'var(--bg-elev)' : inkCol}
                          stroke={c.lang.isIdeal ? inkCol : 'var(--bg-elev)'}
                          stroke-width={c.lang.isIdeal ? 1.8 : 1}
                          pointer-events="none"
                        />
                      {:else}
                        <circle
                          cx={mp.x}
                          cy={mp.y}
                          r={+(1.9 + (1 - greyMix) * 0.85).toFixed(2)}
                          fill={inkCol}
                          stroke="var(--bg-elev)"
                          stroke-width="0.9"
                          pointer-events="none"
                        />
                      {/if}
                    {/each}
                  {/if}
                  {#each c.dotPts as p, pi}
                    {@const isEnd = pi === 0 || pi === c.dotPts.length - 1}
                    {#if showCurvedLabels || isEnd || c.lang.isDisp}
                      {@const isDotHov = hoveredDot?.langId === c.lang.id && hoveredDot?.dotIdx === pi}
                      {@const isDotSel = (inspectedDot?.langId === c.lang.id && inspectedDot?.dotIdx === pi) || (isPin && pi === resolveActiveDotIdx(c.lang.id, c.dotPts.length, selection, pointerHover))}
                      {@const dotHot = isDotHov || isDotSel}
                      {@const rawPt = c.rawPts[pi]}
                      {#if dotHot}
                        <circle cx={p.x} cy={p.y} r={c.lang.isDisp ? 9 : 7.8} fill="none" stroke={inkCol} stroke-width="1.6" opacity="0.72" pointer-events="none" />
                      {/if}
                      {#if c.lang.isDisp}
                        {@const half = dotHot ? 5.2 : active ? 4.5 : 3.8}
                        <rect
                          class="dot-hit"
                          data-dot-idx={pi}
                          role="button"
                          tabindex={-1}
                          aria-label={`Inspect ${c.lang.label} dot ${pi + 1} of ${c.dotPts.length}${rawPt ? ` (${plot2dMeta.fmtY(rawPt[1])}, ${plot2dMeta.fmtX(rawPt[0])})` : ''}`}
                          x={p.x - half}
                          y={p.y - half}
                          width={half * 2}
                          height={half * 2}
                          fill={c.lang.isIdeal ? 'var(--bg-elev)' : inkCol}
                          stroke={c.lang.isIdeal ? inkCol : dotHot || isPin ? 'var(--fg)' : 'var(--bg-elev)'}
                          stroke-width={c.lang.isIdeal ? 1.8 : dotHot ? 1.8 : isPin ? 1.4 : 1}
                          onpointerdown={() => { if (!c.exiting) prefetchDotInspectorData(c.lang.id) }}
                          onmouseenter={ev => {
                            if (!c.exiting) previewDotHover(c.lang.id, pi, ev)
                          }}
                          onmouseleave={() => clearHoverFor(c.lang.id, pi)}
                          onclick={ev => {
                            ev.stopPropagation()
                            if (!c.exiting && !justDragged2d) {
                              openDotInspector(c.lang, pi)
                            }
                          }}
                          onkeydown={ev => {
                            if (!c.exiting && (ev.key === 'Enter' || ev.key === ' ')) {
                              ev.preventDefault()
                              openDotInspector(c.lang, pi)
                            }
                          }}
                        />
                      {:else}
                        <circle
                          class="dot-hit"
                          data-dot-idx={pi}
                          role="button"
                          tabindex={-1}
                          aria-label={`Inspect ${c.lang.label} dot ${pi + 1} of ${c.dotPts.length}${rawPt ? ` (${plot2dMeta.fmtY(rawPt[1])}, ${plot2dMeta.fmtX(rawPt[0])})` : ''}`}
                          cx={p.x}
                          cy={p.y}
                          r={dotHot ? 4.8 : active ? (isEnd ? 4.1 : 3.4) : isEnd ? +(2.5 + (1 - greyMix) * 1.1).toFixed(2) : +(1.9 + (1 - greyMix) * 0.85).toFixed(2)}
                          fill={inkCol}
                          stroke={dotHot ? 'var(--fg)' : isPin ? 'var(--fg)' : 'var(--bg-elev)'}
                          stroke-width={dotHot ? 1.8 : isPin ? 1.3 : 0.9}
                          onpointerdown={() => { if (!c.exiting) prefetchDotInspectorData(c.lang.id) }}
                          onmouseenter={ev => {
                            if (!c.exiting) previewDotHover(c.lang.id, pi, ev)
                          }}
                          onmouseleave={() => clearHoverFor(c.lang.id, pi)}
                          onclick={ev => {
                            ev.stopPropagation()
                            if (!c.exiting && !justDragged2d) {
                              openDotInspector(c.lang, pi)
                            }
                          }}
                          onkeydown={ev => {
                            if (!c.exiting && (ev.key === 'Enter' || ev.key === ' ')) {
                              ev.preventDefault()
                              openDotInspector(c.lang, pi)
                            }
                          }}
                        />
                      {/if}
                    {/if}
                  {/each}
                </g>
              {/each}
            </g>
                </g>
              </g>
            </g>
          </g>

          {#if brushRect}
            <rect
              class="zoom-brush"
              x={Math.min(brushRect.x0, brushRect.x1)}
              y={Math.min(brushRect.y0, brushRect.y1)}
              width={Math.abs(brushRect.x1 - brushRect.x0)}
              height={Math.abs(brushRect.y1 - brushRect.y0)}
            />
          {/if}
        </svg>
        </div>

      {:else if plotMode === 'profile'}
        <div class="plot-stage plot-stage-profile" bind:this={stageEl}>
        <svg class="plot-svg plot-2d" onclickcapture={inspectTap} viewBox={`0 0 ${W2} ${H2}`} role="img" aria-label="Multi-Axis Capability Profile">
          {#each [0, 25, 50, 75, 100] as yv}
            {@const y = profY(yv)}
            <line x1={phone.current ? 31 : PAD2.l} y1={y} x2={W2 - PAD2.r} y2={y} class="gridline" />
            <text x={phone.current ? 23 : PAD2.l - 8} y={y + 3.5} text-anchor="end" class="ax-tick">{yv}</text>
          {/each}

          {#each displayProfileAxes as ax, i (ax.id)}
            <line x1={ax.x} y1={PAD2.t} x2={ax.x} y2={H2 - PAD2.b} class="prof-axis" />
            <text x={ax.x} y={H2 - PAD2.b + 16 + (phone.current && i % 2 ? 14 : 0)} text-anchor="middle" class="ax-title">{ax.label}</text>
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
              onmouseenter={() => setExternalHover(tr.lang.id)}
              onmouseleave={() => clearHoverFor(tr.lang.id)}
              onclick={() => pinLanguage(tr.lang.id)}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pinLanguage(tr.lang.id) } }}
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
                  {#if active && !phone.current}
                    <text x={nd.x} y={nd.y - 8} text-anchor="middle" class="pt-lbl bold">{nd.rawText}</text>
                  {/if}
                {/each}
              {/each}
            </g>
          {/each}
        </svg>
        </div>

      {:else if plotMode === 'crossover'}
        <CrossoverView
          ranked={crossoverRanked}
          allEligibleProfiles={crossoverAllProfiles}
          params={crossoverParams}
          activePresetId={crossoverPresetId}
          sweepAxis={crossoverSweep}
          assuranceFloorOn={crossoverAssuranceFloor}
          pinnedLangId={pinnedLang?.id ?? null}
          hoveredLangId={hoveredLang?.id ?? null}
          {familyColor}
          compactPhone={phone.current}
          onSelectPreset={selectCrossoverPreset}
          onChangeParams={updateCrossoverParams}
          onChangeSweep={axis => (crossoverSweep = axis)}
          onToggleAssuranceFloor={on => {
            crossoverAssuranceFloor = on
            const matched = AMORTIZATION_PRESETS.find(
              p =>
                p.params.edits === crossoverParams.edits &&
                p.params.runs === crossoverParams.runs &&
                Math.abs(p.params.workSec - crossoverParams.workSec) < 1e-6 &&
                (p.minAssurance >= 65) === on,
            )
            crossoverPresetId = matched?.id ?? null
          }}
          onHoverLang={setExternalHover}
          onPinLang={pinLanguage}
        />

      {:else}
        <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
        <svg
          class="plot-svg plot-3d"
          class:grabbing={dragging3d}
          viewBox={phone.current ? "72 -62 516 505" : "0 -44 660 465"}
          role="application"
          aria-label="Interactive 3D Pareto cube of Numeric Gzipped Code Size, Working-Set RAM, and Speed"
          onclickcapture={inspectTap}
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
          <text x={projectedCube.bestCorner.x + 7} y={projectedCube.bestCorner.y + 3} class="ax-ideal">IDEAL</text>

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
              onmouseenter={() => setExternalHover(p.lang.id)}
              onmouseleave={() => clearHoverFor(p.lang.id)}
              onclick={ev => { ev.stopPropagation(); pinLanguage(p.lang.id) }}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pinLanguage(p.lang.id) } }}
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
              {#if (p.pareto3d && !phone.current) || p.lang.isDisp || isPin || isHov}
                <text x={p.x + 7} y={p.y + 3} class="pt-lbl" class:bold={p.lang.isDisp || isPin || isHov}>
                  {plotName(p.lang)}
                </text>
              {/if}
            </g>
          {/each}

        </svg>
      {/if}

      {#if nearby.length}
        <NearbyLanguages languages={nearby} selected={pinnedLang?.id} readout={focusReadout}
          onPick={pinLanguage} onDismiss={() => (nearby = [])} />
      {/if}

      <!-- Persistent Accessible Selected-Point Footer Bar -->
      {#if focusLang}
        {@const evidence = dispEvidence(focusLang)}
        {@const focusFront = (plotMode === '2d' || activeBenchmark) ? curvedLayout2d.prominenceByLang.get(focusLang.id)?.isParetoFront : false}
        {@const focusMeta = (plotMode === '2d' || activeBenchmark) ? curvedLayout2d.prominenceByLang.get(focusLang.id) : undefined}
        <footer class="selection-foot focus-bar">
          <div class="foot-chosen">
            <label class="lang-picker" title="Choose language">
              <span class="lang-swatch" style:background={familyColor(focusLang.family)}></span>
              <LangLogo id={focusLang.id} size={15} />
              <strong class="lang-picker-name" class:ok={focusLang.isDisp}>{focusLang.label}</strong>
              <svg class="chev" viewBox="0 0 16 16" aria-hidden="true"><path d="M4 6l4 4 4-4"/></svg>
              <select
                aria-label="Select language"
                value={pinnedLang?.id ?? focusLang.id}
                onchange={ev => pinLanguage((ev.currentTarget as HTMLSelectElement).value)}
              >
                {#each selectableLangs as l (l.id)}
                  <option value={l.id}>{l.label}</option>
                {/each}
              </select>
            </label>
            {#if activeFocusCurve && activeFocusCurve.pts.length > 1}
              <div class="dot-stepper mono" role="group" aria-label="Step points along curve">
                <button
                  type="button"
                  class="step-btn"
                  aria-label="Previous point"
                  disabled={activeDotIdx <= 0}
                  onclick={() => stepSelectedDot(-1)}
                >‹</button>
                <span class="step-pos">{activeDotIdx + 1} of {activeFocusCurve.pts.length}</span>
                <button
                  type="button"
                  class="step-btn"
                  aria-label="Next point"
                  disabled={activeDotIdx >= activeFocusCurve.pts.length - 1}
                  onclick={() => stepSelectedDot(1)}
                >›</button>
              </div>
            {/if}
          </div>

          <div class="foot-values mono">
            {#if (plotMode === '2d' || activeBenchmark) && activeSelectedRawPt}
              <span class="foot-metric">
                <span class="muted">{activeBenchmark ? plot2dMeta.yLabel.replace(/\s*\(.*?\)/g, '').replace(/[→↑←↓]/g, '').trim() : ySpec.title}</span>
                <span class="foot-val">{plot2dMeta.fmtY(activeSelectedRawPt[1])}</span>
              </span>
              <span class="foot-metric">
                <span class="muted">{activeBenchmark ? plot2dMeta.xLabel.replace(/\s*\(.*?\)/g, '').replace(/[→↑←↓]/g, '').trim() : xSpec.title}</span>
                <span class="foot-val">{plot2dMeta.fmtX(activeSelectedRawPt[0])}</span>
              </span>
            {:else}
              <span class="muted foot-readout">{focusReadout(focusLang)}</span>
            {/if}
            <span class="amark" class:hi={focusLang.assurance >= 85} class:mid={focusLang.assurance >= 60 && focusLang.assurance < 85} title={assuranceTip(focusLang)}>
              A {focusLang.assurance.toFixed(1)}
            </span>
            {#if focusMeta?.year && !focusLang.isDisp}
              <span class="muted foot-year" title={`First appeared ${focusMeta.year}`}>{focusMeta.year}</span>
            {/if}
            {#if focusFront}<span class="pareto-tag" title="Pareto-undominated on the current axes">Pareto front</span>{/if}
            {#if evidence}<Evidence kind={evidence} />{/if}
          </div>

          <div class="foot-actions">
            {#if activeFocusCurve && activeFocusCurve.pts.length > 0}
              <button
                type="button"
                class="inspect-cta"
                onmouseenter={() => prefetchDotInspectorData(focusLang.id)}
                onpointerdown={() => prefetchDotInspectorData(focusLang.id)}
                onfocus={() => prefetchDotInspectorData(focusLang.id)}
                onclick={() => openDotInspector(focusLang, activeDotIdx)}
              >Score &amp; code →</button>
            {/if}
          </div>
        </footer>
      {/if}
    </div>
  </div>

  <!-- Slide-Over Searchable Rankings Drawer -->
  <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
  <dialog
    bind:this={rankingsDialogEl}
    class="rank-dialog"
    aria-label="Language rankings"
    onclose={closeRankingsDrawer}
    oncancel={ev => { ev.preventDefault(); closeRankingsDrawer() }}
    onkeydown={ev => {
      if (ev.key === 'Escape') {
        ev.preventDefault()
        ev.stopPropagation()
        closeRankingsDrawer()
      }
    }}
    onclick={ev => { if (ev.target === rankingsDialogEl) closeRankingsDrawer() }}
  >
    {#if drawer === 'rankings'}
      <div class="rank-drawer-inner">
        <header class="rank-drawer-head">
          <h2>Rankings</h2>
          <button type="button" class="rank-close" aria-label="Close rankings" onclick={closeRankingsDrawer}>✕</button>
        </header>

        <div class="rank-drawer-summary mono">
          {#if lensLeader}
            <div class="rs-chip">
              <span class="kicker">TOP</span>
              <LangLogo id={lensLeader.lang.id} size={14} />
              <strong>{lensLeader.primary}</strong>
              <span>{plotName(lensLeader.lang)}</span>
            </div>
          {/if}
          {#if dispTodayRow && dispRibbonEntry}
            <div class="rs-chip">
              <span class="kicker">DISP</span>
              <strong class:ok={dispRibbonEntry.primary !== '—'}>{dispRibbonEntry.primary === '—' ? 'unmeasured' : dispRibbonEntry.primary}</strong>
              <button type="button" class="inline-ev-btn" onclick={() => { closeRankingsDrawer(); openLedger(dispNumbersJump.tab) }}>
                {dispNumbersJump.label}
              </button>
            </div>
          {/if}
          {#if dispIdealRow && goalRibbonEntry}
            <div class="rs-chip">
              <span class="kicker">GOAL</span>
              <strong class="info">{goalRibbonEntry.primary}</strong>
              <button type="button" class="inline-ev-btn" onclick={() => { showIdeal = !showIdeal; pushUrlState() }}>
                {showIdeal ? 'Hide' : 'Show'}
              </button>
            </div>
          {/if}
        </div>

        <div class="rank-drawer-controls">
          <input
            bind:this={rankingsSearchEl}
            type="search"
            class="rank-search"
            placeholder="Find a language…"
            aria-label="Filter languages"
            bind:value={rankingsSearch}
            onkeydown={ev => {
              if (ev.key === 'Escape') {
                ev.preventDefault()
                ev.stopPropagation()
                closeRankingsDrawer()
              } else if (ev.key === 'Enter' && filteredRankEntries.length > 0) {
                ev.preventDefault()
                pinLanguage(filteredRankEntries[0]!.entry.lang.id)
                closeRankingsDrawer()
              }
            }}
          />
          <div class="rank-top">
            {#if !activeBenchmark && plotMode === '2d'}
              <label>Rank by
                <select
                  class="rank-sort-select"
                  aria-label="Rank by"
                  value={effRankSort}
                  onchange={ev => {
                    rankSortMode = (ev.currentTarget as HTMLSelectElement).value as 'y' | 'x' | 'combined'
                    pushUrlState()
                  }}
                >
                  <option value="y">{ySpec.title}</option>
                  <option value="combined">Both axes · average</option>
                  <option value="x">{xSpec.title}</option>
                </select>
              </label>
            {:else}
              <strong>{activeBenchmark?.name ?? (plotMode === 'profile' ? 'Profile average' : plotMode === 'crossover' ? 'Amortized total time' : '3D numeric balance')}</strong>
              <span class="mono muted rank-unit">{activeBenchmark ? activeBenchmark.primaryMetric.label : plotMode === 'crossover' ? 'lower = faster' : '0–100'}</span>
            {/if}
          </div>
          {#if activeBenchmark}
            <div class="rank-sub muted">{activeBenchmark.baselineLabel}</div>
          {/if}
        </div>

        <div class="rank-list">
          {#each filteredRankEntries as { entry, rank } (entry.lang.id)}
            {@const l = entry.lang}
            {@const bmTask = activeBenchmark ? effTask(l, activeBenchmark.id) : null}
            {@const evidence = dispEvidence(l, true)}
            <div
              class="rank-row"
              class:pinned={pinnedLang?.id === l.id}
              role="button"
              tabindex="0"
              onmouseenter={() => setExternalHover(l.id)}
              onmouseleave={() => clearHoverFor(l.id)}
              onclick={() => { pinLanguage(l.id); closeRankingsDrawer() }}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pinLanguage(l.id); closeRankingsDrawer() } }}
            >
              <span class="mono muted">{rank}</span>
              <div class="rank-mid">
                <div class="rank-name">
                  <LangLogo id={l.id} size={15} />
                  <span class:disp-bold={l.isDisp}>{l.label}</span>
                  <span class="amark" class:hi={l.assurance >= 85} class:mid={l.assurance >= 60 && l.assurance < 85} title={assuranceTip(l)}>{Math.round(l.assurance)}</span>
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
                          closeRankingsDrawer()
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
              <span class="mono r rank-val" class:ok={l.isDisp}>
                {entry.primary}
                {#if evidence && entry.sortKey != null}<Evidence kind={evidence} />{/if}
              </span>
              {#if entry.barPct > 0}
                <span class="rank-bar" style={`width:${Math.min(100, entry.barPct)}%;background:${familyColor(l.family)}`}></span>
              {/if}
            </div>
          {/each}
          {#if !filteredRankEntries.length}
            <p class="muted" style="padding: 1rem 0.25rem; font-size: 0.8rem;">No matching languages.</p>
          {/if}
        </div>
      </div>
    {/if}
  </dialog>

  <!-- 3. Below-the-fold Explorers, Master Scorecard & Disp Self-Run Ledger -->
  <div class="below-fold">
  {#if belowFoldReady}
    <BenchmarkExplorer
      {benchmarks}
      {domains}
      {activeBenchmark}
      variants={activeVariants}
      {variantsLoading}
      {dispTodayRow}
      {strictSafe}
      warmJit={belowFoldWarmJit}
      onSelectBenchmark={pickBenchmark}
      onClearBenchmark={() => pickBenchmark('')}
      onHoverLang={setExternalHover}
      onPinLang={pinLanguage}
      onOpenCode={t => (codeModalTarget = t)}
      onScrollToPlot={scrollToPlot}
    />

    <!-- 4. Measurement-First Master Scorecard (Chunked on 2nd Macrotask During View Transitions) -->
    {#if showScorecard}
      <div class="sec-block scorecard-block" class:cv-visible={openLedgerTab !== null || pendingLedgerScroll || pendingSuiteReadyScroll}>
        <div class="sec-head">
          <span>MEASUREMENT SCORECARD · 8 PHYSICAL QUANTITIES (CLICK ANY ROW TO HIGHLIGHT ON PLOT)</span>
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
                <th class="r" onclick={() => setScorecardSort('assurance')}>
                  Assurance
                  <InfoTip align="left" title="Continuous Assurance (0–100)" text="4-layer continuous score combining language safety, compiler TCB/miscompile class, deterministic & formal verification, and calibrated Astra+Neon AI audits. Hover any score for credible interval & factor breakdown." />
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
                <th class="r" onclick={() => setScorecardSort('compile')}>
                  Compile
                  <InfoTip title="Cold Compile Time (ms)" text={qualityById.get('compile')?.why ?? ''} />
                </th>
                <th class="r" onclick={() => setScorecardSort('locality')}>
                  Locality
                  <InfoTip title="Change Locality · D6 (Leaf Edit CPU ms)" text={qualityById.get('locality')?.why ?? ''} />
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
                  <InfoTip align="right" title="Overall Balance (0–100)" text="Mean 0–100 trade-off balance score across measured suites (higher = closer to ideal across coupled dimensions)." />
                </th>
              </tr>
            </thead>
            <tbody>
              {#each scorecardLangs as l (l.id)}
                {@const qSpd = effQuality(l, 'speed')}
                {@const qMem = effQuality(l, 'memory')}
                {@const qSz = effQuality(l, 'conciseness')}
                {@const qCmp = effQuality(l, 'compile')}
                {@const qLoc = effQuality(l, 'locality')}
                {@const qSt = effQuality(l, 'startup')}
                {@const qWeb = effQuality(l, 'web')}
                {@const qTr = effQuality(l, 'trust')}
                {@const qBal = effQuality(l, 'balance')}
                {@const d3 = effD3(l)}
                <tr
                  class:disp-row={l.isDisp}
                  class:ideal-row={l.isIdeal}
                  class:sel-row={pinnedLang?.id === l.id}
                  onmouseenter={() => setExternalHover(l.id)}
                  onclick={() => pinLanguage(l.id)}
                >
                  <td>
                    <span class="sc-lang-cell">
                      <LangLogo id={l.id} size={16} />
                      <span class="mono" class:disp-bold={l.isDisp}>{l.label}</span>
                      {#if l.isIdeal}<Evidence kind="Projected" />{/if}
                    </span>
                  </td>
                  <td class="r mono" data-heat={heatLevel(l.assurance)} title={assuranceTip(l)}>
                    <span class="assur-val" class:ok={l.assurance >= 85}>{l.assurance.toFixed(1)}</span>
                    <span class="cov-sup muted">±{((l.assuranceHi - l.assuranceLo) / 2).toFixed(1)}</span>
                  </td>
                  <td class="r mono" data-heat={heatLevel(qSpd.score)} title={scorecardCellTitle(l, 'speed')}>
                    {#if l.isDisp && !l.isIdeal && qSpd.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('suite') }}>{scorecardCellDisplay(l, 'speed')}</button>
                      <div><Evidence kind="Direct" /></div>
                    {:else}
                      {scorecardCellDisplay(l, 'speed')}{#if d3?.unsafePresent}<span class="audit-star" title={strictSafe ? 'Unsafe/FFI entries excluded' : 'Includes unsafe/FFI entry in Dynamic; toggle Strict safe in Filters to audit'}>*</span>{/if}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qMem.score)} title={scorecardCellTitle(l, 'memory')}>
                    {#if l.isDisp && !l.isIdeal && qMem.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('suite') }}>{scorecardCellDisplay(l, 'memory')}</button>
                      <div><Evidence kind="Direct" /></div>
                    {:else}
                      {scorecardCellDisplay(l, 'memory')}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qSz.score)} title={scorecardCellTitle(l, 'conciseness')}>
                    {#if l.isDisp && !l.isIdeal && qSz.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('suite') }}>{scorecardCellDisplay(l, 'conciseness')}</button>
                      <div><Evidence kind="Direct" /></div>
                    {:else}
                      {scorecardCellDisplay(l, 'conciseness')}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qCmp.score)} title={scorecardCellTitle(l, 'compile')}>
                    {#if l.isDisp && !l.isIdeal && qCmp.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('suite') }}>{scorecardCellDisplay(l, 'compile')}</button>
                    {:else}
                      {scorecardCellDisplay(l, 'compile')}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qLoc.score)} title={scorecardCellTitle(l, 'locality')}>
                    {#if l.isDisp && !l.isIdeal && qLoc.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('suite') }}>{scorecardCellDisplay(l, 'locality')}</button>
                    {:else}
                      {scorecardCellDisplay(l, 'locality')}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qSt.score)} title={scorecardCellTitle(l, 'startup')}>
                    {#if l.isDisp && !l.isIdeal && qSt.score != null}
                      <button type="button" class="cell-jump" onclick={ev => { ev.stopPropagation(); openLedger('suite') }}>{scorecardCellDisplay(l, 'startup')}</button>
                      <div><Evidence kind="Direct" /></div>
                    {:else}
                      {scorecardCellDisplay(l, 'startup')}
                    {/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qWeb.score)} title={scorecardCellTitle(l, 'web')}>
                    {scorecardCellDisplay(l, 'web')}
                  </td>
                  <td class="r mono" data-heat={heatLevel(qTr.score)} title={scorecardCellTitle(l, 'trust')}>
                    {#if l.d5.hv != null && l.d5.hv > 0}
                      {#if l.isDisp && !l.isIdeal}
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
                  <td class="r mono bold" title={`${l.execDomsCount}/5 suites measured`}>
                    {fmtHv(qBal.score)}
                    {#if l.execDomsCount > 0 && l.execDomsCount < 5}
                      <span class="cov-sup muted">{l.execDomsCount}/5</span>
                    {/if}
                    {#if l.isDisp && !l.isIdeal}<div><Evidence kind="Direct" /></div>{/if}
                  </td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
        <div class="matrix-foot">
          Cell tint shows each measurement's <strong>0–100</strong> normalized score (darker green = closer to ideal); hover any cell for sub-details or flip to <strong>0–100 scores</strong>.
          <code>—</code> = unmeasured in that domain; D1/D3/D4/D6 and Compile Time run locally via <code>bench/suite/</code> on one host (D2 Web &amp; D5 Proofs are external domains).
        </div>
      </div>

      <!-- 5. Integrated Disp Self-Run Ledger & Methodology -->
      <DispLedgerSection
        {summary}
        openTab={openLedgerTab}
        onSelectTab={t => (openLedgerTab = t)}
        onOpenCode={t => (codeModalTarget = t)}
        onSuiteReady={() => {
          if (!pendingSuiteReadyScroll) return
          pendingSuiteReadyScroll = false
          scrollLedgerIntoView()
        }}
      />
    {/if}
  {/if}
  </div>

  <CodeModal target={codeModalTarget} onClose={() => (codeModalTarget = null)} />
  {#if dotInspectorState}
    <DotInspectorModal
      state={dotInspectorState}
      onSelectDotIdx={idx => {
        if (inspectedDot) {
          commitSelection(inspectedDot.langId, idx, { suppressPointer: true, pushUrl: false })
          inspectedDot = { ...inspectedDot, dotIdx: idx }
        }
      }}
      onRetryLoad={ensureFrontierDetailsLoaded}
      onClose={() => {
        pointerPreview = suppressPointerPreview(pointerPreview)
        pointerHover = null
        inspectedDot = null
      }}
    />
  {/if}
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

  .control-bar { --picker-height: 34px; margin-bottom: 0.7rem; font-size: 0.8rem; }
  .toolbar, .modes, .tools, .action, .modes button, .comparison {
    display: flex;
    align-items: center;
  }
  .toolbar { gap: 0.65rem; }
  .toolbar svg {
    width: 1rem;
    height: 1rem;
    fill: none;
    stroke: currentColor;
    stroke-width: 1.65;
    stroke-linecap: round;
    stroke-linejoin: round;
  }
  .modes {
    border: 1px solid var(--border-strong);
    background: var(--bg-elev);
    border-radius: 6px;
  }
  .modes button, .action {
    min-height: 34px;
    padding: 0 0.65rem;
    gap: 0.34rem;
    border-radius: 5px;
    color: var(--fg-muted);
    white-space: nowrap;
  }
  .modes button:hover, .action:hover { background: var(--bg-panel); color: var(--fg); }
  .modes button[aria-pressed="true"], .action[aria-expanded="true"] {
    background: color-mix(in oklab, var(--accent) 12%, var(--bg-elev));
    color: var(--fg);
    box-shadow: 0 0 0 1px var(--accent);
    font-weight: 600;
  }
  .modes button[aria-pressed="true"] svg, .action[aria-expanded="true"] svg { color: var(--ok); }
  .count { color: var(--ok); font-weight: 700; }
  .comparison { min-width: 0; gap: 0.3rem; }
  .bm-select :global(.schip-wrap) { width: 100%; }
  .bm-select { margin-left: auto; width: 12rem; }
  .comparison :global(.schip-wrap) { font-weight: 550; width: 11rem; }
  .comparison .action { color: var(--accent-2); }
  .toolbar button { -webkit-tap-highlight-color: transparent; }
  .toolbar button:active { background: var(--bg-panel); }
  :disabled { opacity: 0.55; cursor: default; }
  .drawer {
    margin-top: 0.65rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.6rem 0.85rem;
    display: grid;
    gap: 0.45rem;
  }
  .drawer strong { font-weight: 600; }
  .drawer-footer, .filter-group, .drawer label, .metrics, .metric {
    display: flex;
    align-items: center;
    gap: 0.4rem;
  }
  .drawer-footer { justify-content: space-between; color: var(--fg-muted); }
  .drawer-footer .action { font-weight: 550; color: var(--accent-2); }
  .filter-group, .axis-row + .axis-row {
    border-top: 1px solid var(--border);
    padding-top: 0.45rem;
  }
  .filter-group { flex-wrap: wrap; gap: 0.25rem 1.2rem; }
  .drawer label { min-height: 32px; cursor: pointer; }
  .drawer input { accent-color: var(--accent); width: 16px; height: 16px; margin: 0; }
  .fade-cue {
    border-top: 1px solid var(--border);
    padding-top: 0.45rem;
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    gap: 0.25rem 0.8rem;
    font-size: 0.7rem;
  }
  .fade-cue-sel strong { color: var(--fg); font-weight: 600; }
  .axis-row {
    display: grid;
    grid-template-columns: 7rem minmax(0, 1fr) auto;
    align-items: center;
    gap: 0.35rem;
  }
  .axis-row.over { outline: 1px dashed var(--accent); outline-offset: 3px; }
  .metrics { flex-wrap: wrap; }
  .metric {
    border-radius: 4px;
    background: color-mix(in oklab, var(--accent) 9%, var(--bg-elev));
    padding-inline: 0.5rem;
    min-height: 32px;
    cursor: grab;
    user-select: none;
  }
  .metric button { color: var(--fg-muted); font-size: 1rem; line-height: 1; min-width: 28px; min-height: 32px; }
  .metric button:hover { background: var(--bg-panel); color: var(--fg); }
  .metric button:first-child:not(:only-child) { margin-left: -0.4rem; }
  .metric button:last-child { margin-right: -0.4rem; }

  @media (max-width: 1080px) {
    .toolbar { display: grid; grid-template-columns: 1fr auto; gap: 0.45rem 0.55rem; }
    .modes { justify-self: start; }
    .tools { grid-area: 1 / 2; justify-self: end; }
    .comparison { grid-area: 2 / 1; }
    .bm-select { grid-area: 2 / 2; width: 100%; max-width: 12rem; }
    .modes button, .action { min-height: 38px; }
    .metric, .metric button { min-height: 38px; }
    .metric button { min-width: 34px; }
    .filter-group { display: grid; grid-template-columns: 1fr 1fr; }
    .drawer label { min-height: 38px; }
  }
  @media (max-width: 700px) {
    .control-bar { --picker-height: 38px; font-size: 0.77rem; margin-bottom: 0.5rem; }
    .toolbar { grid-template-columns: minmax(0, 1fr) auto; gap: 0.4rem 0.3rem; }
    .modes { grid-area: 1 / 1 / 2 / -1; width: 100%; justify-self: stretch; }
    .modes button { flex: 1; justify-content: center; padding-inline: 0.35rem; gap: 0.25rem; min-height: 36px; }
    .comparison { grid-area: 2 / 1; }
    .bm-select { grid-area: 2 / 2; width: 8.6rem; }
    .tools { grid-area: 3 / 1 / 4 / -1; justify-self: stretch; justify-content: flex-start; gap: 0.35rem; flex-wrap: wrap; }
    .tools .action { min-height: 34px; padding-inline: 0.55rem; border: 1px solid var(--border); background: var(--bg-elev); }
    .action { padding-inline: 0.45rem; gap: 0.25rem; min-height: 38px; }
    .wide, .comparison svg { display: none; }
    .comparison .action { text-transform: capitalize; font-weight: 550; }
    .comparison.profile .wide, .comparison.profile svg { display: inline; }
    .comparison.profile .action { text-transform: none; }
    .comparison:empty + .bm-select { grid-column: 1 / -1; width: 100%; max-width: none; }
    .comparison :global(.schip-wrap) { flex: 1; }
    .drawer { padding: 0.5rem 0.6rem; }
    .axis-row { grid-template-columns: 1fr auto; }
    .profile-order { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); }
    .profile-order .metric { gap: 0; padding-inline: 0.4rem; line-height: 1.25; }
    .profile-order .metric span { flex: 1; text-align: center; }
    .profile-order .metric button { min-width: clamp(26px, 8vw, 36px); }
    .axis-row .metrics { grid-area: 2 / 1 / 3 / 3; }
    .drawer-footer { font-size: 0.75rem; }
    .filter-group { column-gap: 0.4rem; }
    .filter-group.options { grid-template-columns: 1fr; }
    .drawer label { flex-wrap: wrap; }
  }
  @media (max-width: 440px) {
    .modes svg { display: none; }
    .bm-select { width: 7.8rem; }
    .toolbar { font-size: 0.73rem; }
  }
  @media (max-width: 355px) {
    .toolbar .bm-select { width: 7.1rem; }
    .profile-order .metric { font-size: 0.7rem; }
    .toolbar .action { padding-inline: 0.35rem; }
  }

  .sr-only {
    position: absolute;
    width: 1px;
    height: 1px;
    padding: 0;
    margin: -1px;
    overflow: hidden;
    clip: rect(0, 0, 0, 0);
    white-space: nowrap;
    border: 0;
  }

  .guide-box {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.85rem 1.15rem;
    padding: 0.75rem 0.95rem;
    margin-bottom: 0.65rem;
    border: 1px solid var(--border);
    border-left: 3px solid var(--accent-2);
    background: color-mix(in oklab, var(--g3) 5%, var(--bg-elev));
    font-size: 0.76rem;
    line-height: 1.48;
  }
  @media (max-width: 820px) { .guide-box { grid-template-columns: minmax(0, 1fr); } }
  .guide-box p { margin: 0.22rem 0 0; color: var(--fg-muted); }
  .map-list, .assur-legend {
    list-style: none; padding: 0; margin: 0.24rem 0 0; color: var(--fg-muted);
    display: flex; flex-direction: column; gap: 0.2rem;
  }
  .map-list strong, .assur-legend strong { color: var(--fg); }

  /* 2. Fullscreen Graph Stage */
  .graph-stage-wrap {
    margin-bottom: 1.25rem;
  }
  .plot-panel.fullscreen-panel {
    border: 1px solid var(--border);
    border-radius: 10px;
    background: var(--bg-elev);
    padding: 0.6rem 0.95rem 0.7rem;
    min-width: 0;
    box-shadow: var(--shadow-soft);
  }
  .plot-head {
    margin-bottom: 0.25rem;
  }
  .plot-heading {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    gap: 0.35rem 0.85rem;
    align-items: center;
  }
  .plot-title-group {
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.3rem 0.85rem;
    min-width: 0;
  }
  .plot-title {
    margin: 0;
    font-family: var(--font-display);
    font-size: clamp(1.12rem, 1.75vw, 1.45rem);
    letter-spacing: -0.02em;
    font-weight: 500;
    color: var(--fg);
    display: inline-flex;
    align-items: center;
    gap: 0.2rem;
    flex-wrap: wrap;
  }
  .plot-meta-inline {
    display: inline-flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 0.45rem;
    font-size: 0.74rem;
  }
  .meta-dot { color: var(--fg-faint); }
  .plot-actions {
    display: inline-flex;
    align-items: center;
    gap: 0.45rem;
    flex-wrap: wrap;
  }
  .jit-switch { display: inline-flex; gap: 0; }
  .jit-switch .mini-btn + .mini-btn { margin-left: -1px; }
  .mini-btn {
    padding: 0.16rem 0.46rem;
    font-family: var(--font-mono);
    font-size: 0.69rem;
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg-muted);
  }
  .mini-btn:hover { color: var(--fg); border-color: var(--border-strong); }
  .mini-btn.active { color: var(--fg); border-color: var(--accent); font-weight: 600; }

  .zoom-pill {
    display: inline-flex;
    align-items: center;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    border-radius: 999px;
    padding: 2px;
    gap: 1px;
  }
  .zoom-btn {
    min-width: 30px;
    min-height: 28px;
    padding: 0 0.42rem;
    border-radius: 999px;
    font-size: 0.82rem;
    line-height: 1;
    color: var(--fg-muted);
    display: inline-flex;
    align-items: center;
    justify-content: center;
  }
  .zoom-btn:hover:not(:disabled) { background: var(--bg-panel); color: var(--fg); }
  .zoom-factor {
    min-width: 2.35rem;
    text-align: center;
    font-size: 0.72rem;
    color: var(--fg-muted);
    user-select: none;
  }
  .zoom-sep {
    width: 1px;
    height: 15px;
    background: var(--border);
    margin: 0 2px;
  }
  .zoom-fit {
    font-size: 0.72rem;
    color: var(--accent-2);
    padding: 0 0.55rem;
  }

  .plot-stage {
    position: relative;
    width: 100%;
    height: clamp(420px, calc(100dvh - 280px), 760px);
    min-height: 360px;
    border-radius: 6px;
    outline: none;
  }
  .plot-stage.focused:focus-visible {
    box-shadow: 0 0 0 2px color-mix(in oklab, var(--accent) 55%, transparent);
  }
  .plot-zoom-sheet {
    transform-origin: 0 0;
    will-change: transform;
  }

  .plot-svg { display: block; width: 100%; height: auto; -webkit-tap-highlight-color: transparent; }
  .plot-2d { height: 100%; touch-action: pan-y; user-select: none; }
  .plot-2d.zoomable { cursor: crosshair; }
  .plot-2d.zoomed { touch-action: none; cursor: grab; }
  .plot-2d.panning { cursor: grabbing; }
  .plot-2d.brushing { cursor: crosshair; }
  .zoom-brush { fill: color-mix(in oklab, var(--accent) 14%, transparent); stroke: var(--accent); stroke-width: 1.2; stroke-dasharray: 4 3; pointer-events: none; }
  .plot-3d { max-height: min(640px, calc(100dvh - 245px)); cursor: grab; touch-action: none; user-select: none; }
  .plot-3d.grabbing { cursor: grabbing; }
  .gridline { stroke: var(--border); stroke-dasharray: 3 4; }
  .prof-axis { stroke: var(--border-strong); stroke-width: 1.3; }
  .cube-edge { stroke: var(--border-strong); stroke-width: 0.9; opacity: 0.55; }
  .ax-tick { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 10.5px; }
  .ax-title { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 10px; letter-spacing: 0.04em; }
  .ax-ideal { fill: var(--ok); font-family: var(--font-mono); font-size: 9.5px; font-weight: 600; letter-spacing: 0.04em; }
  .pt-g, .curve-g { cursor: pointer; }
  .pt-g.exiting, .curve-g.exiting, .exiting { pointer-events: none; }
  .plot-labels { transition: opacity 110ms ease-out; }
  .plot-labels.animating { opacity: 0; pointer-events: none; transition: none; }
  .dot-hit { cursor: pointer; }
  .dot-hit:focus { outline: none; }
  .dot-hit:focus-visible { stroke: var(--accent); stroke-width: 2; }
  .curved-lbl {
    font-family: var(--font-mono);
    font-weight: 500;
    letter-spacing: 0.015em;
    paint-order: stroke;
    stroke: var(--bg-elev);
    stroke-linejoin: round;
    stroke-linecap: round;
    cursor: pointer;
    user-select: none;
  }
  .curved-lbl.semi { font-weight: 600; }
  .curved-lbl.bold { font-weight: 700; }
  .curved-lbl.disp-lbl { font-weight: 700; }
  .pareto-tag {
    font-family: var(--font-mono);
    font-size: 0.64rem;
    padding: 0.05rem 0.36rem;
    border: 1px solid color-mix(in oklab, var(--ok) 45%, var(--border));
    color: var(--ok);
    border-radius: 999px;
    white-space: nowrap;
  }
  .pt-lbl { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 10px; pointer-events: none; paint-order: stroke; stroke: var(--bg-elev); stroke-width: 3.2px; stroke-linejoin: round; }
  .pt-lbl.bold { fill: var(--fg); font-weight: 600; }

  .inline-ev-btn {
    font-family: var(--font-mono);
    font-size: 0.7rem;
    color: var(--accent);
    text-decoration: none;
    border-bottom: 1px dotted var(--accent);
  }
  .inline-ev-btn:hover { border-bottom-style: solid; }

  /* Persistent Accessible Selected-Point Footer Bar */
  .selection-foot {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.5rem 0.9rem;
    border-top: 1px solid var(--border);
    margin-top: 0.45rem;
    padding-top: 0.55rem;
    font-size: 0.78rem;
  }
  .foot-chosen {
    display: inline-flex;
    align-items: center;
    gap: 0.55rem;
    flex-wrap: wrap;
  }
  .lang-picker {
    position: relative;
    display: inline-flex;
    align-items: center;
    gap: 0.38rem;
    min-height: 34px;
    padding: 0 0.65rem 0 0.5rem;
    border: 1px solid var(--border-strong);
    border-radius: 6px;
    background: var(--bg);
    cursor: pointer;
    font-weight: 600;
  }
  .lang-picker:hover { border-color: var(--accent); background: var(--bg-panel); }
  .lang-picker:focus-within { box-shadow: 0 0 0 2px color-mix(in oklab, var(--accent) 45%, transparent); }
  .lang-picker select {
    position: absolute;
    inset: 0;
    width: 100%;
    height: 100%;
    opacity: 0;
    cursor: pointer;
    font-size: 16px;
  }
  .lang-swatch {
    width: 8px;
    height: 8px;
    border-radius: 999px;
    flex-shrink: 0;
  }
  .lang-picker-name {
    max-width: 14rem;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .lang-picker .chev {
    width: 13px;
    height: 13px;
    fill: none;
    stroke: var(--fg-muted);
    stroke-width: 1.8;
    stroke-linecap: round;
    stroke-linejoin: round;
    flex-shrink: 0;
  }
  .dot-stepper {
    display: inline-flex;
    align-items: center;
    border: 1px solid var(--border);
    border-radius: 6px;
    background: var(--bg);
    font-size: 0.72rem;
  }
  .step-btn {
    min-width: 28px;
    min-height: 32px;
    display: inline-flex;
    align-items: center;
    justify-content: center;
    font-size: 1rem;
    color: var(--fg-muted);
  }
  .step-btn:hover:not(:disabled) { background: var(--bg-panel); color: var(--fg); }
  .step-pos {
    padding: 0 0.35rem;
    color: var(--fg-muted);
    white-space: nowrap;
  }
  .foot-values {
    display: inline-flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 0.35rem 0.85rem;
    flex: 1 1 auto;
    font-size: 0.75rem;
  }
  .foot-metric {
    display: inline-flex;
    align-items: baseline;
    gap: 0.32rem;
    white-space: nowrap;
  }
  .foot-metric .foot-val { color: var(--fg); font-weight: 650; }
  .foot-readout { font-size: 0.74rem; }
  .foot-year {
    font-size: 0.69rem;
    padding: 0.04rem 0.34rem;
    border-radius: 4px;
    background: var(--bg-panel);
  }
  .foot-actions {
    margin-left: auto;
    display: inline-flex;
    align-items: center;
    gap: 0.45rem;
  }
  .inspect-cta {
    min-height: 34px;
    padding: 0 0.85rem;
    border-radius: 7px;
    background: var(--accent);
    color: #fff;
    font-size: 0.78rem;
    font-weight: 600;
    white-space: nowrap;
    transition: filter 0.14s ease;
  }
  :global([data-theme='dark']) .inspect-cta { color: #0e1610; }
  .inspect-cta:hover { filter: brightness(1.07); }
  .sc-lang-cell { display: inline-flex; align-items: center; gap: 0.42rem; white-space: nowrap; }

  @media (max-width: 700px) {
    .plot-panel.fullscreen-panel { padding: 0.5rem 0.6rem 0.6rem; border-radius: 8px; }
    .plot-title { font-size: 1.05rem; }
    .plot-stage { height: clamp(336px, calc(100dvh - 410px), 434px); min-height: 330px; }
    .ax-tick, .pt-lbl { font-size: 10px; }
    .ax-title, .ax-ideal { font-size: 9.5px; }
    .plot-3d :is(.pt-lbl, .ax-title, .ax-ideal) { font-size: 14px; }
    .zoom-btn { min-width: 34px; min-height: 32px; }
    .selection-foot { gap: 0.45rem; }
    .foot-chosen { width: 100%; justify-content: space-between; }
    .lang-picker { flex: 1; min-height: 38px; }
    .foot-values { flex-basis: 100%; gap: 0.3rem 0.65rem; }
    .foot-actions { width: 100%; margin-left: 0; }
    .inspect-cta { width: 100%; min-height: 40px; }
  }

  /* Slide-Over Searchable Rankings Drawer */
  .rank-dialog {
    margin: 0 0 0 auto;
    padding: 0;
    width: min(420px, 100vw);
    height: 100dvh;
    max-width: 100vw;
    max-height: 100dvh;
    border: none;
    border-left: 1px solid var(--border-strong);
    background: var(--bg-elev);
    color: var(--fg);
    box-shadow: var(--shadow-lift);
  }
  .rank-dialog::backdrop {
    background: rgba(15, 24, 18, 0.38);
    backdrop-filter: blur(2px);
  }
  .rank-drawer-inner {
    display: flex;
    flex-direction: column;
    height: 100%;
    overflow: hidden;
  }
  .rank-drawer-head {
    display: flex;
    align-items: center;
    justify-content: space-between;
    padding: 0.8rem 1rem 0.65rem;
    border-bottom: 1px solid var(--border);
  }
  .rank-drawer-head h2 {
    margin: 0;
    font-family: var(--font-display);
    font-size: 1.15rem;
    font-weight: 500;
  }
  .rank-close {
    min-width: 34px;
    min-height: 34px;
    border-radius: 6px;
    color: var(--fg-muted);
    font-size: 1rem;
    display: inline-flex;
    align-items: center;
    justify-content: center;
  }
  .rank-close:hover { background: var(--bg-panel); color: var(--fg); }
  .rank-drawer-summary {
    display: flex;
    flex-wrap: wrap;
    gap: 0.4rem 0.75rem;
    padding: 0.55rem 1rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.72rem;
  }
  .rs-chip {
    display: inline-flex;
    align-items: center;
    gap: 0.32rem;
    white-space: nowrap;
  }
  .rank-drawer-controls {
    padding: 0.65rem 1rem 0.5rem;
    border-bottom: 1px solid var(--border-strong);
    display: grid;
    gap: 0.5rem;
  }
  .rank-search {
    width: 100%;
    min-height: 36px;
    padding: 0.35rem 0.65rem;
    border: 1px solid var(--border-strong);
    border-radius: 6px;
    background: var(--bg);
    color: var(--fg);
    font: inherit;
    font-size: 0.82rem;
  }
  .rank-search:focus {
    outline: none;
    border-color: var(--accent);
    box-shadow: 0 0 0 2px color-mix(in oklab, var(--accent) 30%, transparent);
  }
  .rank-list {
    flex: 1 1 auto;
    overflow-y: auto;
    padding: 0.25rem 0.85rem 1.25rem;
    contain: layout paint;
  }
  .rank-top { display: flex; justify-content: space-between; align-items: center; gap: 0.4rem; font-size: 0.78rem; }
  .rank-unit { font-size: 0.68rem; text-transform: uppercase; }
  .rank-top label { display: flex; align-items: center; gap: 0.5rem; width: 100%; font-weight: 600; }
  .rank-sort-select {
    flex: 1;
    min-height: 34px;
    padding: 0.25rem 0.55rem;
    border: 1px solid var(--border-strong);
    border-radius: 6px;
    background: var(--bg);
    color: var(--fg);
    font: inherit;
    font-weight: 500;
    cursor: pointer;
  }
  .rank-sort-select:focus {
    outline: none;
    border-color: var(--accent);
    box-shadow: 0 0 0 2px color-mix(in oklab, var(--accent) 30%, transparent);
  }
  .rank-sub {
    font-size: 0.68rem;
  }

  .below-fold {
    max-width: 1280px;
    margin: 1.4rem auto 0;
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
  .rank-val { display: grid; justify-items: end; gap: 0.16rem; font-weight: 600; white-space: nowrap; }
  .disp-bold { font-weight: 600; color: var(--ok); }
  .amark { font-family: var(--font-mono); font-size: 0.62rem; color: var(--fg-faint); margin-left: 2px; padding: 0 3px; border: 1px solid var(--border); border-radius: 3px; }
  .amark.mid { color: var(--fg-muted); border-color: var(--border-strong); }
  .amark.hi { color: var(--ok); border-color: color-mix(in oklab, var(--ok) 45%, var(--border)); font-weight: 600; }
  .assur-val { font-weight: 600; }
  .ci-whisker { pointer-events: none; }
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
  .sec-block.cv-visible { content-visibility: visible; }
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
