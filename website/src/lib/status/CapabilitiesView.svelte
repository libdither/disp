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

  // ── Primary Lens State: Quality OR Specific Benchmark ──────────────────────
  let activeQuality = $state<QualityId>('balance')
  let activeBenchmarkId = $state<string>('') // empty = Quality mode; e.g. "d1:mandelbrot" = Benchmark mode
  let showGuide = $state(false)
  let showFilters = $state(false)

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

  // Matrix sort state (independent of top lens when user clicks matrix headers)
  type MatrixSortCol = 'exec' | 'univ' | 'd1' | 'd2' | 'd3' | 'd4' | 'd5' | 'label'
  let matrixSortCol = $state<MatrixSortCol>('exec')
  let matrixSortDir = $state<1 | -1>(-1)
  function setMatrixSort(col: MatrixSortCol) {
    if (matrixSortCol === col) matrixSortDir = matrixSortDir === 1 ? -1 : 1
    else {
      matrixSortCol = col
      matrixSortDir = col === 'label' ? 1 : -1
    }
  }

  let pinnedLangId = $state<string>('disp-today')
  let hoveredLangId = $state<string | null>('rust')
  let breakdownDomain = $state<'all' | DomainId>('all')

  const activeQualityDef = $derived(qualityById.get(activeQuality) ?? qualities[0]!)
  const activeBenchmark = $derived<BenchmarkTaskMeta | null>(
    activeBenchmarkId ? benchmarkById.get(activeBenchmarkId) ?? null : null,
  )

  function pickQuality(q: QualityId) {
    activeQuality = q
    activeBenchmarkId = ''
    const def = qualityById.get(q)
    if (def) frontier2d = def.defaultPlot
  }

  function pickBenchmark(id: string) {
    activeBenchmarkId = id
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
    if (chartDim === '3d') n++
    if (Object.values(enabledFams).some(v => !v)) n++
    return n
  })

  // ── Effective Metrics (respecting strictSafe) ──────────────────────────────
  const effD3 = (l: HvLangRow) => (strictSafe ? l.d3Safe : l.d3)
  const effExec = (l: HvLangRow) => (strictSafe ? l.execSafeHv : l.execHv)
  const effUniv = (l: HvLangRow) => (strictSafe ? l.univSafeHv : l.univHv)
  const effQuality = (l: HvLangRow, q: QualityId): QualityScore =>
    (strictSafe && l.qualitiesSafe?.[q]) || l.qualities[q]
  const effTask = (l: HvLangRow, bmId: string): TaskEntry | null =>
    (strictSafe && l.tasksSafe?.[bmId]) || l.tasks[bmId] || null

  const visibleLangs = $derived.by(() =>
    allLangs.filter(l => {
      if (!showIdeal && l.isIdeal) return false
      if (l.tier < minTier) return false
      if (!enabledFams[l.family]) return false
      if (covMin3 && l.execDomsCount < 3) return false
      return true
    }),
  )

  // Ranking order for the sidebar & headline leader (driven by active Quality OR active Benchmark)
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
    return [...visibleLangs].sort((a, b) => {
      const qa = effQuality(a, activeQuality)
      const qb = effQuality(b, activeQuality)
      const sa = qa.score
      const sb = qb.score
      if (sa == null && sb == null) return (effExec(b) ?? -1) - (effExec(a) ?? -1) || a.label.localeCompare(b.label)
      if (sa == null) return 1
      if (sb == null) return -1
      if (sb !== sa) return sb - sa
      // Tie-break on raw value when scores tie (e.g. clamped at 100)
      if (qa.rawValue != null && qb.rawValue != null && qa.rawValue !== qb.rawValue) {
        return qa.lowerBetter ? qa.rawValue - qb.rawValue : qb.rawValue - qa.rawValue
      }
      return (effExec(b) ?? -1) - (effExec(a) ?? -1)
    })
  })

  function matrixMetricVal(l: HvLangRow, col: MatrixSortCol): number | null {
    if (col === 'exec') return effExec(l)
    if (col === 'univ') return effUniv(l)
    if (col === 'd1') return l.d1?.hv ?? null
    if (col === 'd2') return l.d2?.hv ?? null
    if (col === 'd3') return effD3(l)?.hv ?? null
    if (col === 'd4') return l.d4?.hv ?? null
    if (col === 'd5') return l.d5.hv
    return null
  }

  const matrixLangs = $derived.by(() =>
    [...visibleLangs].sort((a, b) => {
      if (matrixSortCol === 'label') return a.label.localeCompare(b.label) * matrixSortDir
      const av = matrixMetricVal(a, matrixSortCol)
      const bv = matrixMetricVal(b, matrixSortCol)
      if (av == null && bv == null) return (effExec(b) ?? -1) - (effExec(a) ?? -1) || a.label.localeCompare(b.label)
      if (av == null) return 1
      if (bv == null) return -1
      return (av - bv) * matrixSortDir || (effExec(b) ?? -1) - (effExec(a) ?? -1)
    }),
  )

  const lensLeader = $derived.by(() => {
    const pool = lensRankedLangs.filter(l => !l.isIdeal)
    if (activeBenchmark) {
      return pool.find(l => effTask(l, activeBenchmark.id)?.primaryVal != null) ?? null
    }
    return pool.find(l => {
      const q = effQuality(l, activeQuality)
      return q.score != null && (activeQuality !== 'trust' || q.score > 0)
    }) ?? null
  })

  const dispTodayRow = $derived(allLangs.find(l => l.id === 'disp-today') ?? null)
  const dispIdealRow = $derived(allLangs.find(l => l.id === 'disp-ideal') ?? null)

  const pinnedLang = $derived(visibleLangs.find(l => l.id === pinnedLangId) ?? lensRankedLangs[0] ?? null)
  const hoveredLang = $derived(
    (hoveredLangId ? visibleLangs.find(l => l.id === hoveredLangId) : null) ??
      visibleLangs.find(l => l.id !== pinnedLang?.id) ??
      pinnedLang,
  )

  // Benchmarks grouped by domain for `<optgroup>` dropdown and breakdown drawer
  const BENCHMARKS_BY_DOMAIN = $derived.by(() => {
    const order: DomainId[] = ['d1', 'd2', 'd3', 'd4', 'd5']
    return order.map(did => ({
      domain: domainById.get(did)!,
      tasks: benchmarks.filter(b => b.domain === did),
    }))
  })

  // Breakdown tasks for the currently pinned language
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

  // ── 2D Multi-Curve Frontier Geometry (SVG 660 × 340) ──────────────────────
  const W2 = 660
  const H2 = 340
  const PAD2 = { l: 58, r: 24, t: 22, b: 40 }

  const f2Meta = $derived.by(() => {
    if (frontier2d === 'd1-ss') {
      return {
        title: 'Numeric & Systems · Speed vs Code Size (CLBG 10 tasks)',
        hint: 'Each line runs from a language’s shortest solution (left) to its fastest (right). Closer to the top-left = shorter and faster.',
        xLabel: 'GZIPPED CODE SIZE (B, LOG · SHORTER LEFT) →',
        yLabel: 'SLOWDOWN VS FASTEST (×, LOG · FASTER UP) →',
        idealText: '↖ IDEAL (SHORT + FAST)',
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
        title: 'Numeric & Systems · Speed vs Working-Set Memory (CLBG +16 MB floor)',
        hint: 'Shows the trade-off between working-set RAM (left) and compute speed (up). Top-left = leaner and faster.',
        xLabel: 'WORKING-SET RAM (MB, LOG · LEANER LEFT) →',
        yLabel: 'SLOWDOWN VS FASTEST (×, LOG · FASTER UP) →',
        idealText: '↖ IDEAL (LEAN RAM + FAST)',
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
        title: 'Web I/O & Tail · Throughput vs Max Tail Latency (TechEmpower R23 Fortune)',
        hint: 'Each curve traces realistic web frameworks from tightest tail latency (left) to highest throughput (up). Top-left is best.',
        xLabel: 'MAX TAIL LATENCY (MS, LOG · TIGHTER LEFT) →',
        yLabel: 'THROUGHPUT (REQ/S, LOG · HIGHER UP) →',
        idealText: '↖ IDEAL (LOW TAIL + HIGH RPS)',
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
      title: 'Formal Proofs · Auditable Kernel Size vs Automated Spec Reach (Tier 4)',
      hint: 'Left = smaller trusted kernel to audit. Up = higher % of 12,504 Vericoding specs automatically proved.',
      xLabel: 'TRUSTED KERNEL SIZE (LOC, LOG · SMALLER LEFT) →',
      yLabel: 'VERICODING PASS RATE (%, HIGHER UP) →',
      idealText: '↖ IDEAL (TINY KERNEL + HIGH REACH)',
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
    // Reserve the top-left IDEAL caption box so Disp (ideal) never overlaps it.
    const placed: { x: number; y: number; w: number }[] = [{ x: PAD2.l + 2, y: PAD2.t + 12, w: 165 }]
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

  // ── Optional Full 3D Orbiting Pareto Cube (D1 CLBG: Size × RAM × Speed) ───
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
    const q = effQuality(l, activeQuality)
    return {
      primary: q.headline,
      sub: q.subline ?? (q.score != null ? `${q.score.toFixed(0)}/100` : ''),
      barPct: q.score ?? 0,
    }
  }

  function inspectLanguage(id: string, dom?: 'all' | DomainId) {
    pinnedLangId = id
    if (dom) breakdownDomain = dom
  }
</script>

<section class="view-body">
  <!-- Plain-English Orientation Line + Collapsible Guide -->
  <div class="intro-row">
    <p class="intro-text">
      How Disp compares to 33 languages across speed, memory, code size, web latency, startup, and formal proofs —
      scored <strong>0–100</strong> against fixed targets (100 = ideal corner). Click any language or benchmark to verify the exact source.
    </p>
    <div class="intro-actions">
      <button type="button" class="guide-btn" onclick={() => (showGuide = !showGuide)}>
        {showGuide ? 'Hide guide ▴' : 'How scoring & tiers work ▾'}
      </button>
    </div>
  </div>

  {#if showGuide}
    <div class="guide-box">
      <div>
        <div class="kicker">WHAT THE 0–100 SCORE MEANS</div>
        <p>
          Each domain computes exact <strong>Fixed-Box Dominated Hypervolume</strong> (<code>100 · HV<sub>d</sub><sup>1/d</sup></code>),
          the side length of the trade-off box a language covers inside fixed log bounds. <strong>Higher is always better</strong>,
          and adding or removing a language never shifts another language's score.
        </p>
      </div>
      <div>
        <div class="kicker">SAFETY TIERS (T0–T4)</div>
        <ul class="tier-legend">
          {#each TIER_LEVELS as lvl}
            <li><span class="tmark" class:t4={lvl === 4}>T{lvl}</span> {TIER_EXPLAINERS[lvl].desc}</li>
          {/each}
        </ul>
      </div>
      <div>
        <div class="kicker">VERIFIABLE EVIDENCE &amp; HONESTY</div>
        <p>
          External scores carry a <code>↗</code> link straight to the exact CLBG program page, TechEmpower R23 task, or PLB GitHub file.
          Self-run Disp numbers carry a <code>⊞</code> link that opens <a href={`${base}/status/numbers/`}>/status/numbers</a> and highlights that exact cell.
          <code>cal.</code> marks Disp runs scaled to external hardware via same-machine <code>Disp / Node.js</code> ratios.
        </p>
      </div>
    </div>
  {/if}

  <!-- Clean 3-Card Reactive Summary Strip -->
  <div class="summary-strip">
    <div class="sum-card">
      <div class="sum-k">
        Top · {activeBenchmark ? activeBenchmark.name : activeQualityDef.short} · {TIER_EXPLAINERS[minTier].label}
        <InfoTip
          align="left"
          title={activeBenchmark ? activeBenchmark.name : activeQualityDef.label}
          text={activeBenchmark ? activeBenchmark.summary : activeQualityDef.explainer}
        />
      </div>
      {#if lensLeader}
        {@const h = formatLensHeadline(lensLeader)}
        <div class="sum-v">
          {h.primary}
          <span class="sum-who">{lensLeader.label}</span>
        </div>
        <div class="sum-sub">
          <span class="tmark" class:t4={lensLeader.tier === 4}>T{lensLeader.tier}</span>
          {#if h.sub}<span>· {h.sub}</span>{/if}
          {#if !activeBenchmark && activeQuality === 'balance' && lensLeader.execDomsCount < 4}
            <span class="muted">· missing {!lensLeader.d1 ? 'Numeric' : !lensLeader.d2 ? 'Web' : !lensLeader.d3 ? 'Dynamic' : 'Startup'}; pick a quality for 1-to-1 rank</span>
          {/if}
        </div>
      {:else}
        <div class="sum-v muted">—</div>
        <div class="sum-sub">No language matches the current filters</div>
      {/if}
    </div>

    <div class="sum-card">
      <div class="sum-k">
        Disp (today) · Measured
        <InfoTip
          title="Disp (today)"
          text="Live self-run Disp benchmarks across Numeric & Systems (10 CLBG tasks), Dynamic & Parsing (4 PLB tasks, 3-way verified), Cold Startup, and a 12-theorem kernel proof pilot. Web HTTP server is not yet built."
        />
      </div>
      {#if dispTodayRow}
        {@const h = formatLensHeadline(dispTodayRow)}
        <div class="sum-v ok">
          {h.primary}
          {#if !activeBenchmark && activeQuality === 'balance'}
            <span class="sum-unit">/ 100</span>
          {/if}
        </div>
        <div class="sum-sub">
          {#if activeBenchmark}
            {@const dt = effTask(dispTodayRow, activeBenchmark.id)}
            {#if dt}
              <span>{dt.secondaryDisplay ?? dt.variant ?? ''}</span>
              <a class="inline-ev" href={evidenceHref(dt.provenance)}>Inspect cell ⊞</a>
            {:else}
              <span>Not yet implemented in this domain</span>
            {/if}
          {:else}
            <span>Numeric {fmtHv(dispTodayRow.d1?.hv ?? null)} · Dynamic {fmtHv(dispTodayRow.d3?.hv ?? null)} · Startup {fmtHv(dispTodayRow.d4?.hv ?? null)} · Proofs {summary.selfRunCounts.dispD5Pilot}/{summary.selfRunCounts.dispD5Pilot} pilot</span>
          {/if}
        </div>
      {/if}
    </div>

    <div class="sum-card">
      {#if dispIdealRow}
        {@const h = formatLensHeadline(dispIdealRow)}
        <div class="sum-k">
          Disp (goal) · Unmeasured Target
          <InfoTip
            align="right"
            title="Disp (goal) — North-Star Target"
            text="Unmeasured end-state goal: clean Disp specs auto-compiling to native AOT matching/beating C and Rust across Numeric, Web, Dynamic, and Cold Startup, with automated proofs on the 471-LOC kernel. Hidden from the leaderboard by default so rankings show only real measurements."
          />
        </div>
        <div class="sum-v info">
          {h.primary}
          {#if !activeBenchmark && activeQuality === 'balance'}
            <span class="sum-unit">/ 100</span>
          {/if}
        </div>
        <div class="sum-sub">
          <span>Exec {fmtHv(effExec(dispIdealRow))} · Univ {fmtHv(effUniv(dispIdealRow))} · Proofs {fmtHv(dispIdealRow.d5.hv)}</span>
          <button type="button" class="inline-ev-btn" onclick={() => (showIdeal = !showIdeal)}>
            {showIdeal ? 'Hide from table & plot' : 'Show on table & plot'}
          </button>
        </div>
      {/if}
    </div>
  </div>

  <!-- Streamlined 2-Row Control Bar (Rank Lens + Safety Floor + Filters Disclosure) -->
  <div class="control-bar">
    <div class="ctrl-row">
      <div class="sw-group" role="tablist" aria-label="Rank by quality">
        <span class="kicker">RANK BY:</span>
        {#each qualities as q (q.id)}
          <button
            type="button"
            class="sw-btn"
            class:active={!activeBenchmark && activeQuality === q.id}
            title={q.question}
            onclick={() => pickQuality(q.id)}
          >{q.short}</button>
        {/each}
      </div>

      <label class="bm-picker">
        <span class="kicker">BENCHMARK:</span>
        <select
          class="bm-select mono"
          value={activeBenchmarkId}
          onchange={ev => pickBenchmark((ev.currentTarget as HTMLSelectElement).value)}
        >
          <option value="">All benchmarks (quality view)</option>
          {#each BENCHMARKS_BY_DOMAIN as grp (grp.domain.id)}
            <optgroup label={grp.domain.label}>
              {#each grp.tasks as t (t.id)}
                <option value={t.id}>{t.name} ({t.baselineLabel})</option>
              {/each}
            </optgroup>
          {/each}
        </select>
      </label>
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

      <button
        type="button"
        class="filter-toggle"
        class:open={showFilters}
        onclick={() => (showFilters = !showFilters)}
      >
        Filters &amp; plot{activeFiltersCount > 0 ? ` (${activeFiltersCount})` : ''} {showFilters ? '▴' : '▾'}
      </button>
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
            ≥3/4 exec domains only
          </button>
          <button type="button" class="sq-toggle" class:on={showTopOnly} onclick={() => (showTopOnly = !showTopOnly)}>
            <span class="sq">{showTopOnly ? '✓' : ''}</span>
            Key languages only on plot
          </button>
        </div>
        <div class="filter-group">
          <span class="kicker">PLOT:</span>
          <button type="button" class="sw-btn" class:active={chartDim === '2d'} onclick={() => (chartDim = '2d')}>2D Frontier</button>
          <button type="button" class="sw-btn" class:active={chartDim === '3d'} onclick={() => (chartDim = '3d')}>3D Pareto Cube</button>
          {#if chartDim === '2d'}
            <span class="muted">·</span>
            <button type="button" class="sw-btn" class:active={frontier2d === 'd1-ss'} onclick={() => (frontier2d = 'd1-ss')}>Numeric Speed×Size</button>
            <button type="button" class="sw-btn" class:active={frontier2d === 'd1-sm'} onclick={() => (frontier2d = 'd1-sm')}>Numeric Speed×RAM</button>
            <button type="button" class="sw-btn" class:active={frontier2d === 'd2-web'} onclick={() => (frontier2d = 'd2-web')}>Web RPS×Tail</button>
            <button type="button" class="sw-btn" class:active={frontier2d === 'd5-ver'} onclick={() => (frontier2d = 'd5-ver')}>Formal Proofs</button>
          {:else}
            <span class="muted">·</span>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(-0.62, 0.46)}>Iso</button>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(0, 0.05)}>Speed×Size</button>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(-1.55, 0.05)}>Speed×RAM</button>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(-0.78, 1.22)}>RAM×Size</button>
          {/if}
        </div>
      </div>
    {/if}
  </div>

  <!-- Active Single-Benchmark Banner (when a specific benchmark is selected) -->
  {#if activeBenchmark}
    <div class="bm-banner">
      <div>
        <span class="kicker">{(domainById.get(activeBenchmark.domain)?.label ?? activeBenchmark.domain).toUpperCase()} · {activeBenchmark.baselineLabel}</span>
        <div class="bm-title">{activeBenchmark.name}</div>
        <div class="muted">{activeBenchmark.summary}</div>
      </div>
      <div class="bm-banner-actions">
        <a class="ext-chip" href={activeBenchmark.externalUrl} target="_blank" rel="noreferrer">
          Official {activeBenchmark.domain === 'd1' ? 'CLBG' : activeBenchmark.domain === 'd2' ? 'TechEmpower' : activeBenchmark.domain === 'd5' ? 'Vericoding' : 'PLB'} table ↗
        </a>
        <button type="button" class="ext-chip quiet" onclick={() => (activeBenchmarkId = '')}>
          Back to quality view
        </button>
      </div>
    </div>
  {/if}

  <!-- Main Studio Grid: Plot + Reactive Ranking Sidebar -->
  <div class="studio-grid">
    <div class="plot-panel">
      <div class="plot-head">
        <div>
          <div class="plot-title mono">
            {chartDim === '2d' ? f2Meta.title : 'Numeric & Systems · 3D Pareto Cube (Code Size × Working-Set RAM × Speed)'}
          </div>
          <div class="plot-hint">
            {chartDim === '2d'
              ? f2Meta.hint
              : 'Drag to orbit the 3D trade-off cube. Top-front-left corner = fast, lean RAM, and compact code.'}
          </div>
        </div>
        <div class="plot-quick">
          <button
            type="button"
            class="mini-btn"
            class:active={chartDim === '2d' && frontier2d === 'd1-ss'}
            onclick={() => { chartDim = '2d'; frontier2d = 'd1-ss' }}
          >Size</button>
          <button
            type="button"
            class="mini-btn"
            class:active={chartDim === '2d' && frontier2d === 'd1-sm'}
            onclick={() => { chartDim = '2d'; frontier2d = 'd1-sm' }}
          >RAM</button>
          <button
            type="button"
            class="mini-btn"
            class:active={chartDim === '2d' && frontier2d === 'd2-web'}
            onclick={() => { chartDim = '2d'; frontier2d = 'd2-web' }}
          >Web</button>
          <button
            type="button"
            class="mini-btn"
            class:active={chartDim === '2d' && frontier2d === 'd5-ver'}
            onclick={() => { chartDim = '2d'; frontier2d = 'd5-ver' }}
          >Trust</button>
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
          <text x={PAD2.l + 6} y={PAD2.t + 12} class="ax-ideal">{f2Meta.idealText}</text>

          {#if frontier2d === 'd5-ver' && dispTodayRow?.d5.tcbLoc}
            {@const xDisp = sx2(dispTodayRow.d5.tcbLoc)}
            <line x1={xDisp} y1={PAD2.t + 18} x2={xDisp} y2={H2 - PAD2.b} stroke="var(--ok)" stroke-width="1.4" stroke-dasharray="4 3" opacity="0.7" />
            <text x={xDisp + 6} y={H2 - PAD2.b - 10} class="ax-ideal">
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
              {#if labelOffsets2d.has(c.lang.id)}
                {@const lo = labelOffsets2d.get(c.lang.id)!}
                <text
                  x={lo.x + lo.dx}
                  y={lo.y + lo.dy}
                  text-anchor={lo.anchor}
                  class="pt-lbl"
                  class:bold={c.lang.isDisp || active}
                >
                  {c.lang.label}{c.score != null ? ` (${c.score.toFixed(0)})` : ''}
                </text>
              {/if}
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
          aria-label="Interactive 3D Pareto cube of D1 Gzipped Code Size, Working-Set RAM, and Speed"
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

      <!-- Compact Pinned vs Hovered Real-Units Strip -->
      {#if pinnedLang && hoveredLang}
        {@const pSpd = effQuality(pinnedLang, 'speed')}
        {@const hSpd = effQuality(hoveredLang, 'speed')}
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
            <div class="cmp-note">{pinnedLang.tierNote}</div>
          </div>
          <div>
            <span class="kicker">HOVERED · T{hoveredLang.tier}</span>
            <strong class="mono">{hoveredLang.label}</strong>
            <div class="cmp-sub mono">
              Speed {hSpd.headline} · Mem {effQuality(hoveredLang, 'memory').headline} · Size {effQuality(hoveredLang, 'conciseness').headline}
            </div>
            <div class="cmp-note">{hoveredLang.tierNote}</div>
          </div>
          <div>
            <span class="kicker">DELTA (PINNED VS HOVERED)</span>
            <strong class="mono" class:ok={dExec != null && dExec >= 0} class:warn={dExec != null && dExec < 0}>
              {dExec == null ? 'Disjoint domains' : `${dExec >= 0 ? '+' : ''}${dExec.toFixed(1)} pts Overall`}
            </strong>
            <div class="cmp-sub mono">
              {#if pSpd.rawValue != null && hSpd.rawValue != null}
                Speed: {pSpd.rawValue <= hSpd.rawValue ? `${(hSpd.rawValue / pSpd.rawValue).toFixed(2)}× faster` : `${(pSpd.rawValue / hSpd.rawValue).toFixed(2)}× slower`}
              {:else}
                Tier T{pinnedLang.tier} vs T{hoveredLang.tier}
              {/if}
            </div>
            <div class="cmp-note">Click any language to see its per-benchmark breakdown below ↓</div>
          </div>
        </div>
      {/if}
    </div>

    <!-- Reactive Quality / Benchmark Ranking Sidebar -->
    <aside class="rank-panel">
      <div class="rank-top">
        <span class="mono bold">{activeBenchmark ? activeBenchmark.name : activeQualityDef.label}</span>
        <span class="mono muted rank-unit">{activeBenchmark ? activeBenchmark.primaryMetric.label : activeQualityDef.short}</span>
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
                    {bmTask.provenance.label} {bmTask.provenance.kind === 'external' ? '↗' : '⊞'}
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

  <!-- Per-Benchmark Breakdown Panel for the Pinned Language -->
  {#if belowFoldReady && pinnedLang}
    <div class="sec-block breakdown-block">
      <div class="sec-head">
        <div class="bd-head-left">
          <i class="fam-sq" style={`background:${familyColor(pinnedLang.family)}`}></i>
          <span class="bold" style="color:var(--fg)">{pinnedLang.label.toUpperCase()} · PER-BENCHMARK BREAKDOWN</span>
          <span class="tmark" class:t4={pinnedLang.tier === 4}>T{pinnedLang.tier}</span>
          <span class="muted">({pinnedBreakdownRows.length} measured tasks)</span>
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

      <!-- Quality badges for pinned language -->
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
                <th>Domain</th>
                <th>Benchmark</th>
                <th class="r">Result</th>
                <th>Details</th>
                <th class="r">
                  Score
                  <InfoTip align="right" title="Per-task Hypervolume" text="0–100 score for this single benchmark against the fixed log reference box." />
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
                  <td class="mono muted">{domainById.get(row.meta.domain)?.short ?? row.meta.domain}</td>
                  <td>
                    <button
                      type="button"
                      class="bm-row-btn mono"
                      title={`Rank all languages on ${row.meta.name}`}
                      onclick={() => pickBenchmark(row.meta.id)}
                    >
                      {row.meta.name}
                    </button>
                  </td>
                  <td class="r mono bold">
                    {row.entry.primaryDisplay}
                    {#if row.entry.calibrated}
                      <InfoTip
                        title="Calibrated Disp run"
                        text="Measured live on Cranelift/V8 and calibrated onto external CLBG/PLB hardware using the same-machine Disp / Node.js ratio."
                      />
                    {/if}
                  </td>
                  <td class="muted">{row.entry.secondaryDisplay ?? row.entry.variant ?? '—'}</td>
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
                      {row.entry.provenance.label} {row.entry.provenance.kind === 'external' ? '↗' : '⊞'}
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
                        compact ({row.entry.compactGzBytes} B) {row.entry.compactProvenance.kind === 'external' ? '↗' : '⊞'}
                      </a>
                    {/if}
                  </td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      {:else}
        <p class="muted" style="margin:0.5rem 0">No measured benchmarks in this domain for {pinnedLang.label}.</p>
      {/if}
    </div>

    <!-- Full 5-Domain Matrix (with InfoTips on every column header) -->
    <div class="sec-block">
      <div class="sec-head">
        <span>5-DOMAIN SCORE MATRIX · 0–100 HYPERVOLUME (CLICK ANY ROW TO INSPECT BENCHMARKS)</span>
        <span class="mono muted">{matrixLangs.length} languages · Change Locality deferred</span>
      </div>
      <div class="tbl-wrap">
        <table class="data-tbl">
          <thead>
            <tr>
              <th onclick={() => setMatrixSort('label')}>Language</th>
              <th>
                Tier
                <InfoTip align="left" title="Safety Tier (T0–T4)" text="T0 manual/UB · T1 memory-safe dynamic · T2 static memory-safe · T3 zero-GC ownership · T4 formally verified." />
              </th>
              <th class="r" onclick={() => setMatrixSort('d1')}>
                Numeric
                <InfoTip title="Numeric & Systems" text={domainById.get('d1')?.plain ?? ''} />
              </th>
              <th class="r" onclick={() => setMatrixSort('d2')}>
                Web
                <InfoTip title="Web I/O & Tail" text={domainById.get('d2')?.plain ?? ''} />
              </th>
              <th class="r" onclick={() => setMatrixSort('d3')}>
                Dynamic
                <InfoTip title="Dynamic & Parsing" text={domainById.get('d3')?.plain ?? ''} />
              </th>
              <th class="r" onclick={() => setMatrixSort('d4')}>
                Startup
                <InfoTip title="Cold Startup" text={domainById.get('d4')?.plain ?? ''} />
              </th>
              <th class="r" onclick={() => setMatrixSort('d5')}>
                Proofs
                <InfoTip title="Formal Proofs (Tier 4)" text={domainById.get('d5')?.plain ?? ''} />
              </th>
              <th class="r deferred-th">
                Locality
                <InfoTip align="right" title="Change Locality (Deferred)" text={domainById.get('d6')?.plain ?? ''} />
              </th>
              <th class="r" onclick={() => setMatrixSort('exec')}>
                Exec
                <InfoTip align="right" title="Execution Average" text="Mean of measured execution domains (Numeric, Web, Dynamic, Startup). Missing external datasets are excluded, shown in Cov." />
              </th>
              <th class="r" onclick={() => setMatrixSort('univ')}>
                Univ
                <InfoTip align="right" title="Universal 5-Domain Score" text="Weighted average across all 4 execution domains plus Formal Proofs (80% exec + 20% proofs)." />
              </th>
              <th class="r">Cov</th>
            </tr>
          </thead>
          <tbody>
            {#each matrixLangs as l (l.id)}
              {@const d3 = effD3(l)}
              {@const ex = effExec(l)}
              {@const un = effUniv(l)}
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
                <td class="r mono" data-heat={heatLevel(l.d1?.hv ?? null)}>
                  {#if l.isDisp && l.d1}
                    <a class="cell-jump" href={`${base}/status/numbers/#disp-d1`} onclick={ev => ev.stopPropagation()} title="Open Disp D1 CLBG numbers">
                      {fmtHv(l.d1.hv)}
                    </a>
                  {:else}
                    {fmtHv(l.d1?.hv ?? null)}
                  {/if}
                </td>
                <td class="r mono" data-heat={heatLevel(l.d2?.hv ?? null)}>{fmtHv(l.d2?.hv ?? null)}</td>
                <td class="r mono" data-heat={heatLevel(d3?.hv ?? null)}>
                  {#if l.isDisp && d3}
                    <a class="cell-jump" href={`${base}/status/numbers/#disp-d3`} onclick={ev => ev.stopPropagation()} title="Open Disp D3 dynamic numbers">
                      {fmtHv(d3.hv)}
                    </a>
                  {:else}
                    {fmtHv(d3?.hv ?? null)}{#if d3?.unsafePresent}<span class="audit-star" title={strictSafe ? 'Unsafe/FFI entries excluded' : 'Includes unsafe or C-FFI entry; enable Strict safe in Filters to audit'}>*</span>{/if}
                  {/if}
                </td>
                <td class="r mono" data-heat={heatLevel(l.d4?.hv ?? null)}>
                  {#if l.isDisp && l.d4}
                    <a class="cell-jump" href={`${base}/status/numbers/#disp-d4`} onclick={ev => ev.stopPropagation()} title="Open Disp D4 startup numbers">
                      {fmtHv(l.d4.hv)}
                    </a>
                  {:else}
                    {fmtHv(l.d4?.hv ?? null)}
                  {/if}
                </td>
                <td class="r mono" data-heat={heatLevel(l.d5.hv)}>
                  {#if l.d5.hv != null}
                    {#if l.isDisp}
                      <a class="cell-jump" href={numbersCellHref(base, 'disp-d5:summary:tcbLoc')} onclick={ev => ev.stopPropagation()}>
                        {l.d5.hv.toFixed(1)}
                      </a>
                    {:else}
                      {l.d5.hv.toFixed(1)}
                    {/if}
                  {:else if l.d5.pilotPassed != null}
                    <a class="cell-jump ok" href={numbersCellHref(base, 'disp-d5:summary:pilotPassed')} onclick={ev => ev.stopPropagation()} title={l.d5.src}>
                      {l.d5.pilotPassed}/{l.d5.pilotTotal} pilot ⊞
                    </a>
                  {:else}
                    —
                  {/if}
                </td>
                <td class="r mono muted deferred-cell">def.</td>
                <td class="r mono bold">{fmtHv(ex)}</td>
                <td class="r mono">{fmtHv(un)}</td>
                <td class="r mono muted">{l.execDomsCount}/4</td>
              </tr>
            {/each}
          </tbody>
        </table>
      </div>
      <div class="matrix-foot">
        <code>—</code> = unmeasured in that external corpus (excluded from <strong>Exec</strong>, tracked in <strong>Cov</strong>);
        <code>0.0</code> in Proofs = no built-in functional spec verifier;
        <code>*</code> in Dynamic = includes an <code>unsafe</code>/FFI submission (toggle <strong>Strict safe</strong> in Filters to audit).
      </div>
    </div>

    <!-- Clean Footer Link Card to /status/numbers -->
    <div class="ledger-card">
      <div>
        <div class="kicker">SELF-RUN DISP DATA &amp; AUDITABLE RAW SNAPSHOTS</div>
        <div class="ledger-title">Every raw timing, <code>.wasm</code> size, 3-way parity check, and kernel theorem lives on the Numbers ledger.</div>
      </div>
      <div class="ledger-links mono">
        <a href={`${base}/status/numbers/#disp-d1`}>Numeric CLBG ({summary.selfRunCounts.dispClbg}) ⊞</a>
        <a href={`${base}/status/numbers/#disp-d3`}>Dynamic ({summary.selfRunCounts.dispD3}) ⊞</a>
        <a href={`${base}/status/numbers/#disp-d4`}>Startup &amp; Runtime ⊞</a>
        <a href={`${base}/status/numbers/#disp-d5`}>Formal Proofs ({summary.selfRunCounts.dispD5Pilot}) ⊞</a>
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
    font-size: 0.67rem;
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

  /* Orientation line & guide */
  .intro-row {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.5rem 1rem;
    margin-bottom: 0.75rem;
  }
  .intro-text {
    margin: 0;
    color: var(--fg-muted);
    font-size: 0.84rem;
    line-height: 1.45;
    max-width: 72ch;
  }
  .intro-text strong { color: var(--fg); }
  .intro-actions {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.85rem;
    font-size: 0.78rem;
  }
  .guide-btn {
    color: var(--accent-2);
    border-bottom: 1px dotted var(--accent-2);
    padding-bottom: 1px;
  }
  .guide-btn:hover { color: var(--accent); border-bottom-color: var(--accent); }

  .guide-box {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.9rem 1.2rem;
    padding: 0.8rem 1rem;
    margin-bottom: 0.9rem;
    border: 1px solid var(--border);
    border-left: 3px solid var(--accent-2);
    background: color-mix(in oklab, var(--g3) 5%, var(--bg-elev));
    font-size: 0.78rem;
    line-height: 1.5;
  }
  @media (max-width: 820px) { .guide-box { grid-template-columns: minmax(0, 1fr); } }
  .guide-box p { margin: 0.25rem 0 0; color: var(--fg-muted); }
  .guide-box a { color: var(--accent); }
  .tier-legend {
    list-style: none;
    padding: 0;
    margin: 0.25rem 0 0;
    color: var(--fg-muted);
    display: flex;
    flex-direction: column;
    gap: 0.18rem;
  }

  /* 3-card reactive summary strip */
  .summary-strip {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    border-top: 1px solid var(--border-strong);
    border-bottom: 1px solid var(--border-strong);
    margin-bottom: 0.85rem;
  }
  @media (max-width: 760px) {
    .summary-strip { grid-template-columns: minmax(0, 1fr); }
    .sum-card { border-right: none; border-bottom: 1px solid var(--border); }
    .sum-card:last-child { border-bottom: none; }
  }
  .sum-card {
    padding: 0.75rem 0.95rem;
    border-right: 1px solid var(--border);
    min-width: 0;
  }
  .sum-card:last-child { border-right: none; }
  .sum-k {
    font-family: var(--font-mono);
    font-size: 0.67rem;
    text-transform: uppercase;
    letter-spacing: 0.05em;
    color: var(--fg-faint);
    display: flex;
    align-items: center;
  }
  .sum-v {
    font-family: var(--font-mono);
    font-size: 1.45rem;
    font-weight: 600;
    letter-spacing: -0.03em;
    margin: 0.18rem 0 0.15rem;
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.45rem;
  }
  .sum-who { font-family: var(--font-body); font-size: 0.9rem; font-weight: 600; color: var(--fg); letter-spacing: normal; }
  .sum-unit { font-size: 0.82rem; font-weight: 400; color: var(--fg-muted); }
  .sum-sub {
    font-size: 0.74rem;
    color: var(--fg-muted);
    display: flex;
    flex-wrap: wrap;
    gap: 0.35rem;
    align-items: baseline;
  }
  .inline-ev,
  .inline-ev-btn {
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--accent);
    text-decoration: none;
    border-bottom: 1px dotted var(--accent);
  }
  .inline-ev:hover,
  .inline-ev-btn:hover { border-bottom-style: solid; }

  /* Streamlined 2-row control bar */
  .control-bar {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.6rem 0.9rem;
    margin-bottom: 0.9rem;
  }
  .ctrl-row {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.6rem 1.2rem;
  }
  .ctrl-row-sub {
    margin-top: 0.55rem;
    padding-top: 0.55rem;
    border-top: 1px solid var(--border);
  }
  .sw-group { display: flex; flex-wrap: wrap; align-items: center; gap: 0.75rem; }
  .sw-btn {
    color: var(--fg-muted);
    border-bottom: 1.5px solid transparent;
    padding: 0.12rem 0;
    font-size: 0.79rem;
  }
  .sw-btn:hover { color: var(--fg); }
  .sw-btn.active { color: var(--fg); border-bottom-color: var(--accent); font-weight: 600; }

  .bm-picker {
    display: inline-flex;
    align-items: center;
    gap: 0.45rem;
    max-width: 100%;
  }
  .bm-select {
    font-size: 0.76rem;
    padding: 0.25rem 0.45rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    color: var(--fg);
    max-width: 260px;
  }

  .filter-toggle {
    font-family: var(--font-mono);
    font-size: 0.74rem;
    color: var(--fg-muted);
    padding: 0.2rem 0.55rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
  }
  .filter-toggle:hover, .filter-toggle.open { border-color: var(--accent); color: var(--fg); }

  .filter-drawer {
    margin-top: 0.6rem;
    padding-top: 0.6rem;
    border-top: 1px dashed var(--border-strong);
    display: flex;
    flex-direction: column;
    gap: 0.5rem;
  }
  .filter-group {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.55rem 0.9rem;
  }
  .sq-toggle {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    font-size: 0.76rem;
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

  /* Single-benchmark banner */
  .bm-banner {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.65rem 1rem;
    padding: 0.7rem 0.95rem;
    margin-bottom: 0.9rem;
    border: 1px solid var(--border-strong);
    border-left: 3px solid var(--accent);
    background: var(--bg-elev);
    font-size: 0.8rem;
  }
  .bm-title { font-weight: 650; font-size: 0.92rem; margin: 0.1rem 0; }
  .bm-banner-actions { display: flex; flex-wrap: wrap; gap: 0.45rem; }
  .ext-chip {
    display: inline-flex;
    align-items: center;
    padding: 0.25rem 0.6rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    color: var(--accent-2);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    text-decoration: none;
  }
  .ext-chip:hover { border-color: var(--accent); color: var(--accent); }
  .ext-chip.quiet { color: var(--fg-muted); }

  /* Studio Grid */
  .studio-grid {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 304px;
    gap: 1.1rem;
    align-items: start;
    margin-bottom: 1.35rem;
  }
  @media (max-width: 920px) { .studio-grid { grid-template-columns: minmax(0, 1fr); } }

  .plot-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.75rem 0.9rem;
  }
  .plot-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: flex-start;
    gap: 0.5rem 0.85rem;
    margin-bottom: 0.45rem;
  }
  .plot-title { font-size: 0.77rem; font-weight: 600; color: var(--fg); }
  .plot-hint { font-size: 0.74rem; color: var(--fg-muted); margin-top: 0.12rem; line-height: 1.38; }
  .plot-quick { display: inline-flex; gap: 0.25rem; flex-shrink: 0; }
  .mini-btn {
    padding: 0.16rem 0.45rem;
    font-family: var(--font-mono);
    font-size: 0.69rem;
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
  .ax-ideal { fill: var(--ok); font-family: var(--font-mono); font-size: 9px; letter-spacing: 0.05em; }
  .pt-g { cursor: pointer; transition: opacity 0.12s; }
  .pt-lbl { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; pointer-events: none; paint-order: stroke; stroke: var(--bg-elev); stroke-width: 3px; stroke-linejoin: round; }
  .pt-lbl.bold { fill: var(--fg); font-weight: 600; }

  .compare-strip {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.8rem;
    border-top: 1px solid var(--border);
    margin-top: 0.65rem;
    padding-top: 0.65rem;
  }
  @media (max-width: 680px) { .compare-strip { grid-template-columns: minmax(0, 1fr); } }
  .compare-strip strong { display: block; font-size: 0.83rem; margin-top: 0.12rem; }
  .cmp-sub { font-size: 0.72rem; color: var(--fg-muted); margin-top: 0.14rem; }
  .cmp-note { font-size: 0.71rem; color: var(--fg-faint); margin-top: 0.18rem; line-height: 1.35; }

  /* Reactive Ranking Sidebar */
  .rank-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.65rem 0.8rem;
    max-height: 515px;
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
  .rank-unit { font-size: 0.69rem; text-transform: uppercase; }
  .rank-sub {
    font-size: 0.7rem;
    padding-bottom: 0.45rem;
    margin-top: 0.1rem;
    margin-bottom: 0.2rem;
    border-bottom: 1px solid var(--border-strong);
  }
  .rank-row {
    display: grid;
    grid-template-columns: 20px 1fr auto;
    align-items: start;
    gap: 0.4rem;
    width: 100%;
    text-align: left;
    padding: 0.42rem 0.25rem 0.5rem;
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
  .rank-subline { font-size: 0.68rem; margin-top: 0.08rem; }
  .rank-ev-line { margin-top: 0.12rem; }
  .rank-val { font-weight: 600; white-space: nowrap; }
  .disp-bold { font-weight: 600; color: var(--ok); }
  .fam-sq { display: inline-block; width: 7px; height: 7px; flex-shrink: 0; vertical-align: middle; margin-right: 2px; }
  .tmark { font-family: var(--font-mono); font-size: 0.62rem; color: var(--fg-faint); margin-left: 2px; }
  .tmark.t4 { color: var(--ok); font-weight: 600; }
  .rank-bar { position: absolute; left: 0; bottom: 0; height: 2px; opacity: 0.65; }

  /* Per-benchmark breakdown */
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
  }
  .bm-row-btn:hover { color: var(--accent); border-bottom-color: var(--accent); }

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

  /* Matrix table */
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
  .deferred-th { opacity: 0.6; cursor: default !important; }
  .deferred-cell { font-size: 0.72rem; opacity: 0.55; }
  .ideal-row td { border-top: 1px dashed var(--border-strong); }
  .matrix-foot { margin-top: 0.5rem; font-size: 0.74rem; color: var(--fg-muted); line-height: 1.5; }
  td[data-heat='1'] { background: rgba(58, 157, 99, 0.05); }
  td[data-heat='2'] { background: rgba(58, 157, 99, 0.11); }
  td[data-heat='3'] { background: rgba(58, 157, 99, 0.17); }
  td[data-heat='4'] { background: rgba(58, 157, 99, 0.24); }

  /* Bottom ledger footer card */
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
