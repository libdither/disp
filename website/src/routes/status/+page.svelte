<script lang="ts">
  import graphData from '$lib/status/graph-data.json'
  import clbgData from '$lib/status/clbg-eci.json'

  // ── Types ──────────────────────────────────────────────────────────────────
  interface NodeData {
    id: string
    shortId: string
    kind: string
    label: string
    sound: boolean
    logicalAnchors: string[]
    executionAnchors: string[]
    implTag?: string
    blobFormat?: string
    gzipped?: boolean
    byteLen?: number
    target?: string
    tier?: number
  }
  interface EdgeData {
    id: string
    kind: string
    src: string
    dst: string
    statusTag: 'proved_by' | 'refuted' | 'open' | 'anchor'
    certKind?: string
    note?: string
    codecId?: string
    metrics?: Record<string, number | string>
  }
  interface GraphPayload {
    generatedAt: string
    kernelHash: string
    audit: {
      acyclic: boolean
      cycles: string[][]
      totalNodes: number
      totalEdges: number
      statusCounts: Record<string, number>
    }
    nodes: NodeData[]
    edges: EdgeData[]
    benchmarks: {
      unisonRawStdlib: { coldMs: number; hydrateMs: number; speedup: number }
      unisonCheckedNat: { coldMs: number; hydrateMs: number; speedup: number; dagBlobs: number }
      kernelHydration: { compileMs: number; hydrateBlobMs: number; speedup: number }
      materialize: { natAddMs: number; lines: number }
    }
  }
  interface LangRow {
    id: string
    label: string
    family: string
    isDisp: boolean
    speedRatio: number
    memRatio: number
    sizeRatio: number
    speedIndex: number
    memIndex: number
    sizeIndex: number
    avgGzBytes: number
    geoMemMb: number
  }
  interface DispBenchRow {
    key: string
    name: string
    jsRefMs: number
    craneliftScalarMs: number
    craneliftSimdMs: number
    v8WasmMs: number
    scalarWasmBytes: number
    simdWasmBytes: number
    dispGzBytes: number
    hasSimd: boolean
    simdSpeedup: number | null
    speedupVsJs: number
  }

  const gData = graphData as unknown as GraphPayload
  const nodeById = new Map(gData.nodes.map(n => [n.id, n]))
  const allLangs = clbgData.languages as LangRow[]
  const dispDetail = clbgData.dispDetail as DispBenchRow[]

  // ── Top-level view state ───────────────────────────────────────────────────
  let activeView = $state<'capabilities' | 'checkers' | 'codebase'>('capabilities')

  // ── View 1: CLBG Capabilities Index & 2D/3D Pareto Curve ───────────────────
  let wSpeed = $state(50)
  let wMem = $state(25)
  let wSize = $state(25)

  function applyWeightPreset(s: number, m: number, c: number) {
    wSpeed = s
    wMem = m
    wSize = c
  }

  const wSum = $derived(Math.max(1, wSpeed + wMem + wSize))
  const normWs = $derived(wSpeed / wSum)
  const normWm = $derived(wMem / wSum)
  const normWc = $derived(wSize / wSum)

  const FAMILIES: { id: string; label: string; color: string }[] = [
    { id: 'disp', label: 'Disp', color: '#10b981' },
    { id: 'systems', label: 'Systems', color: '#3b82f6' },
    { id: 'functional', label: 'Functional', color: '#8b5cf6' },
    { id: 'compiled-gc', label: 'Compiled GC', color: '#06b6d4' },
    { id: 'jit', label: 'JIT / VM', color: '#f59e0b' },
    { id: 'scripting', label: 'Scripting', color: '#ec4899' },
  ]
  const familyColor = (fam: string) => FAMILIES.find(f => f.id === fam)?.color ?? '#64748b'

  let enabledFams = $state<Record<string, boolean>>({
    disp: true,
    systems: true,
    functional: true,
    'compiled-gc': true,
    jit: true,
    scripting: true,
  })
  function toggleFamily(id: string) {
    enabledFams[id] = !enabledFams[id]
  }

  type ScoredLang = LangRow & { eci: number; pareto3d: boolean }

  // 3D non-dominated Pareto set minimizing (avgGzBytes, geoMemMb, speedRatio)
  const pareto3dIds = $derived.by(() => {
    const vis = allLangs.filter(l => enabledFams[l.family])
    const set = new Set<string>()
    for (const a of vis) {
      const dominated = vis.some(
        b =>
          b.id !== a.id &&
          b.avgGzBytes <= a.avgGzBytes &&
          b.geoMemMb <= a.geoMemMb &&
          b.speedRatio <= a.speedRatio &&
          (b.avgGzBytes < a.avgGzBytes || b.geoMemMb < a.geoMemMb || b.speedRatio < a.speedRatio),
      )
      if (!dominated) set.add(a.id)
    }
    return set
  })

  const scoredLangs = $derived.by<ScoredLang[]>(() =>
    allLangs
      .filter(l => enabledFams[l.family])
      .map(l => ({
        ...l,
        eci: +(normWs * l.speedIndex + normWm * l.memIndex + normWc * l.sizeIndex).toFixed(1),
        pareto3d: pareto3dIds.has(l.id),
      })),
  )

  const rankedByEci = $derived([...scoredLangs].sort((a, b) => b.eci - a.eci))
  const topLeader = $derived(rankedByEci[0] ?? null)
  const dispBest = $derived(rankedByEci.find(l => l.isDisp) ?? null)
  const dispBestRank = $derived(dispBest ? rankedByEci.findIndex(l => l.id === dispBest.id) + 1 : 0)

  // Pareto chart mode: 2D slice vs Full 3D
  let chartDim = $state<'2d' | '3d'>('2d')
  let slice2d = $state<'speed-size' | 'speed-mem' | 'mem-size'>('speed-size')
  let showFrontierOnly = $state(false)
  let pinnedLangId = $state<string>('disp-cranelift-simd')
  let hoveredLangId = $state<string | null>('gcc')

  const pinnedLang = $derived(scoredLangs.find(l => l.id === pinnedLangId) ?? scoredLangs[0] ?? null)
  const hoveredLang = $derived(
    (hoveredLangId ? scoredLangs.find(l => l.id === hoveredLangId) : null) ??
      scoredLangs.find(l => l.id !== pinnedLang?.id) ??
      pinnedLang,
  )

  // 2D slice geometry (SVG 660 × 360)
  const W2 = 660
  const H2 = 360
  const PAD2 = { l: 58, r: 24, t: 20, b: 42 }

  const sliceMeta = $derived.by(() => {
    if (slice2d === 'speed-size') {
      return {
        xLabel: 'RAW GZIPPED CODE SIZE (B, LOG · LOWER = COMPACT) →',
        yLabel: 'SPEED SLOWDOWN VS BEST (×, LOG · LOWER = FASTER) →',
        xVal: (l: ScoredLang) => l.avgGzBytes,
        yVal: (l: ScoredLang) => l.speedRatio,
        xMin: 220,
        xMax: 2400,
        yMin: 0.9,
        yMax: 80,
        xTicks: [300, 500, 800, 1200, 1800],
        yTicks: [1, 2, 5, 10, 25, 60],
        fmtX: (v: number) => `${v}B`,
        fmtY: (v: number) => `${v}×`,
      }
    }
    if (slice2d === 'speed-mem') {
      return {
        xLabel: 'MAX MEMORY USAGE (MB, LOG · LOWER = LEANER) →',
        yLabel: 'SPEED SLOWDOWN VS BEST (×, LOG · LOWER = FASTER) →',
        xVal: (l: ScoredLang) => l.geoMemMb,
        yVal: (l: ScoredLang) => l.speedRatio,
        xMin: 14,
        xMax: 550,
        yMin: 0.9,
        yMax: 80,
        xTicks: [20, 40, 80, 160, 320],
        yTicks: [1, 2, 5, 10, 25, 60],
        fmtX: (v: number) => `${v}MB`,
        fmtY: (v: number) => `${v}×`,
      }
    }
    return {
      xLabel: 'RAW GZIPPED CODE SIZE (B, LOG · LOWER = COMPACT) →',
      yLabel: 'MAX MEMORY USAGE (MB, LOG · LOWER = LEANER) →',
      xVal: (l: ScoredLang) => l.avgGzBytes,
      yVal: (l: ScoredLang) => l.geoMemMb,
      xMin: 220,
      xMax: 2400,
      yMin: 14,
      yMax: 550,
      xTicks: [300, 500, 800, 1200, 1800],
      yTicks: [20, 40, 80, 160, 320],
      fmtX: (v: number) => `${v}B`,
      fmtY: (v: number) => `${v}MB`,
    }
  })

  function sx2(v: number) {
    const m = sliceMeta
    const t = (Math.log10(Math.max(m.xMin, v)) - Math.log10(m.xMin)) / (Math.log10(m.xMax) - Math.log10(m.xMin))
    return PAD2.l + t * (W2 - PAD2.l - PAD2.r)
  }
  function sy2(v: number) {
    // Invert Y so "better" (LOWER slowdown / LOWER memory) sits toward TOP-LEFT!
    const m = sliceMeta
    const t = (Math.log10(Math.max(m.yMin, v)) - Math.log10(m.yMin)) / (Math.log10(m.yMax) - Math.log10(m.yMin))
    return PAD2.t + t * (H2 - PAD2.t - PAD2.b)
  }

  // 2D Pareto frontier minimizing BOTH xVal and yVal (top-left envelope!)
  const pareto2d = $derived.by(() => {
    const m = sliceMeta
    const sorted = [...scoredLangs].sort((a, b) => m.xVal(a) - m.xVal(b) || m.yVal(a) - m.yVal(b))
    const out: ScoredLang[] = []
    let bestY = Infinity
    for (const l of sorted) {
      const y = m.yVal(l)
      if (y < bestY) {
        out.push(l)
        bestY = y
      }
    }
    return out
  })
  const pareto2dIds = $derived(new Set(pareto2d.map(l => l.id)))

  const LABEL_CANDIDATES = new Set(['rust', 'go', 'python3', 'node', 'ghc', 'ocaml', 'javavm', 'lua'])
  const labelOffsets2d = $derived.by(() => {
    const out = new Map<string, { dx: number; dy: number; anchor: 'start' | 'end' }>()
    const placed: { x: number; y: number; w: number }[] = []
    const prio = [...scoredLangs]
      .filter(l => pareto2dIds.has(l.id) || l.isDisp || pinnedLang?.id === l.id || hoveredLang?.id === l.id || LABEL_CANDIDATES.has(l.id))
      .sort((a, b) => (b.isDisp ? 2 : 0) - (a.isDisp ? 2 : 0) || b.eci - a.eci)
    const tries: [number, number, 'start' | 'end'][] = [
      [8, 3.5, 'start'],
      [8, -8, 'start'],
      [8, 14, 'start'],
      [-8, 3.5, 'end'],
      [-8, -8, 'end'],
      [-8, 14, 'end'],
      [8, -19, 'start'],
      [8, 25, 'start'],
    ]
    for (const l of prio) {
      const cx = sx2(sliceMeta.xVal(l))
      const cy = sy2(sliceMeta.yVal(l))
      const estW = (l.label.length + 5) * 5.6
      const preferEnd = cx > W2 - 135
      const ordered = preferEnd ? [...tries.filter(t => t[2] === 'end'), ...tries.filter(t => t[2] === 'start')] : tries
      let pick = ordered[0]
      for (const cand of ordered) {
        const lx = cand[2] === 'start' ? cx + cand[0] : cx + cand[0] - estW
        const ly = cy + cand[1]
        if (lx < PAD2.l + 2 || lx + estW > W2 - 4 || ly < PAD2.t + 8 || ly > H2 - PAD2.b - 2) continue
        const hits = placed.some(p => lx < p.x + p.w + 4 && lx + estW + 4 > p.x && Math.abs(ly - p.y) < 12)
        if (!hits) {
          pick = cand
          break
        }
      }
      const lx = pick[2] === 'start' ? cx + pick[0] : cx + pick[0] - estW
      placed.push({ x: lx, y: cy + pick[1], w: estW })
      out.set(l.id, { dx: pick[0], dy: pick[1], anchor: pick[2] })
    }
    return out
  })

  // ── Full 3D Orbiting Pareto Projection (SVG 660 × 390) ────────────────────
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

  // Map normalized cube coords u,v,w in [-1, +1] -> 2D SVG (x, y, depth)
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
    return { x: 330 + rx * scale, y: 202 - rz * scale, depth }
  }

  function normLog(val: number, lo: number, hi: number): number {
    const t = (Math.log10(Math.max(lo, val)) - Math.log10(lo)) / (Math.log10(hi) - Math.log10(lo))
    return Math.max(-1, Math.min(1, t * 2 - 1))
  }

  // Cube coordinates: X = Code Size (higher = bigger), Y = Memory (higher = more RAM), Z = Speed (+1 = fastest 1x, -1 = slowest 80x)
  const points3d = $derived.by(() =>
    scoredLangs
      .map(l => {
        const u = normLog(l.avgGzBytes, 220, 2200)
        const v = normLog(l.geoMemMb, 15, 500)
        const w = -normLog(l.speedRatio, 1, 70) // +1 = 1x fastest (top!), -1 = slowest (bottom)
        const pt = proj3d(u, v, w)
        const floor = proj3d(u, v, -1)
        return { lang: l, u, v, w, x: pt.x, y: pt.y, depth: pt.depth, fx: floor.x, fy: floor.y }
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

  // Sortable ECI table
  let tableSort = $state<{ col: keyof ScoredLang; dir: 1 | -1 }>({ col: 'eci', dir: -1 })
  function setSort(col: keyof ScoredLang) {
    if (tableSort.col === col) tableSort = { col, dir: tableSort.dir === 1 ? -1 : 1 }
    else tableSort = { col, dir: col === 'label' || col === 'speedRatio' || col === 'avgGzBytes' || col === 'geoMemMb' ? 1 : -1 }
  }
  const sortedTable = $derived.by(() =>
    [...scoredLangs].sort((a, b) => {
      const av = a[tableSort.col]
      const bv = b[tableSort.col]
      if (typeof av === 'string' && typeof bv === 'string') return av.localeCompare(bv) * tableSort.dir
      return (Number(av) - Number(bv)) * tableSort.dir
    }),
  )

  // ── View 2: ALL Checkers (Proved + Open + Rejected/Refuted) & Machines List ─
  const checkerNodes = $derived(gData.nodes.filter(n => n.kind === 'checker'))
  const anchorCheckers = $derived(checkerNodes.filter(n => n.implTag === 'external' && !n.label.startsWith('disp-kernel:')))
  const soundCheckers = $derived(checkerNodes.filter(n => n.sound && !anchorCheckers.includes(n)))
  const rejectedCheckers = $derived(checkerNodes.filter(n => !n.sound))
  const machineNodes = $derived(gData.nodes.filter(n => n.kind === 'machine'))

  let selectedCheckerId = $state<string | null>(
    gData.nodes.find(n => n.label === 'H_FULL')?.id ?? gData.nodes.find(n => n.kind === 'checker')?.id ?? null,
  )
  const selectedChecker = $derived(selectedCheckerId ? nodeById.get(selectedCheckerId) ?? null : null)

  // Deterministic 3-column checker hierarchy layout (Anchors -> Sound Checkers -> Rejected/Refuted Checkers)
  interface PlacedNode {
    node: NodeData
    col: number
    x: number
    y: number
    w: number
    h: number
    status: 'anchor' | 'proved' | 'refuted' | 'open'
  }
  const checkerLayout = $derived.by(() => {
    const placed: PlacedNode[] = []
    const colX = [18, 224, 486]
    const colW = [152, 206, 174]
    const rowH = 44
    const gapY = 12

    const placeCol = (list: NodeData[], col: number, statusOverride?: PlacedNode['status']) => {
      list.forEach((node, idx) => {
        const st: PlacedNode['status'] =
          statusOverride ?? (!node.sound ? 'refuted' : node.logicalAnchors.length > 0 ? 'proved' : 'open')
        placed.push({
          node,
          col,
          x: colX[col]!,
          y: 44 + idx * (rowH + gapY),
          w: colW[col]!,
          h: rowH,
          status: st,
        })
      })
    }
    placeCol(anchorCheckers, 0, 'anchor')
    placeCol(soundCheckers, 1)
    placeCol(rejectedCheckers, 2, 'refuted')

    const byId = new Map(placed.map(p => [p.node.id, p]))
    const maxRows = Math.max(anchorCheckers.length, soundCheckers.length, rejectedCheckers.length, 3)
    const svgH = Math.max(320, 62 + maxRows * (rowH + gapY))

    const edges = gData.edges
      .filter(e => byId.has(e.src) && byId.has(e.dst))
      .map(e => {
        const a = byId.get(e.src)!
        const b = byId.get(e.dst)!
        let d: string
        if (a.col === b.col) {
          const rx = a.x + a.w + 18
          d = `M ${a.x + a.w} ${a.y + a.h / 2} C ${rx} ${a.y + a.h / 2}, ${rx} ${b.y + b.h / 2}, ${b.x + b.w + 2} ${b.y + b.h / 2}`
        } else {
          const goLeft = b.col < a.col
          const x1 = goLeft ? a.x : a.x + a.w
          const y1 = a.y + a.h / 2
          const x2 = goLeft ? b.x + b.w + 2 : b.x - 2
          const y2 = b.y + b.h / 2
          const mx = (x1 + x2) / 2
          d = `M ${x1} ${y1} C ${mx} ${y1}, ${mx} ${y2}, ${x2} ${y2}`
        }
        return { edge: e, d }
      })

    return { placed, edges, svgH, colX }
  })

  function edgeStatusColor(tag: string) {
    if (tag === 'proved_by' || tag === 'proved') return 'var(--ok)'
    if (tag === 'refuted') return 'var(--err)'
    if (tag === 'open') return 'var(--warn)'
    return 'var(--accent-2)'
  }

  // ── View 3: Codebase & Equivalent Optimizations ────────────────────────────
  const codebaseTerms = $derived(gData.nodes.filter(n => n.kind === 'term' || n.kind === 'source' || n.kind === 'elab'))
  const optViews = $derived(gData.nodes.filter(n => n.kind === 'view_code' || n.kind === 'codec'))
  const refineEdges = $derived(gData.edges.filter(e => e.kind === 'refines' || e.kind === 'elaborates_to'))

  interface OptCatalogRow {
    module: string
    spec: string
    optimization: string
    bridge: string
    status: 'proved' | 'open'
    measuredGain: string
  }
  const OPT_CATALOG: OptCatalogRow[] = [
    { module: 'core/kernel.disp', spec: 'check_module_eff · row_has', optimization: 'Cranelift WTModule (auto-compiled)', bridge: 'Tree handle ABI', status: 'open', measuredGain: '1.16× uncached check' },
    { module: 'core/sym_machine.disp', spec: 'm_step_env · eval_goal · eval_conc', optimization: 'Cranelift WTModule (CallMemo)', bridge: 'Tree handle ABI', status: 'open', measuredGain: '−23% reducer steps' },
    { module: 'lib/nat.disp', spec: 'Nat.add · mul · sub · min · max', optimization: 'Unboxed U64 Wasm-0 + overflow trap', bridge: 'Nat ↔ U64 codec', status: 'proved', measuredGain: '7,500×–1.6M× (6 ns)' },
    { module: 'lib/list.disp', spec: 'List.reverse · List.len', optimization: 'DiffList e-graph + WTModule loop', bridge: 'List ↔ DiffList', status: 'proved', measuredGain: '11.8×–581× over spec' },
    { module: 'lib/nat.disp (module)', spec: 'Checked elaboration record', optimization: 'Unison GraphStore .dag.gz snapshot', bridge: 'Merkle SHA-256 + lock', status: 'proved', measuredGain: `${gData.benchmarks.unisonCheckedNat.speedup.toFixed(1)}× (${gData.benchmarks.unisonCheckedNat.coldMs.toFixed(0)}ms → ${gData.benchmarks.unisonCheckedNat.hydrateMs.toFixed(1)}ms)` },
    { module: 'lib/traits/algebra.disp', spec: 'Lawful Monoid / Monad checks', optimization: 'GraphStore .dag.gz + verify-cache', bridge: 'Merkle SHA-256 + lock', status: 'proved', measuredGain: '>1,000× (45.1s → ~40ms)' },
    { module: 'test/std_traits.test.ts', spec: 'Stdlib traits + dot dispatch', optimization: 'Shared GraphStore across Vitest', bridge: 'fieldMethods + .dag.gz', status: 'proved', measuredGain: '10.5× (11.8s → 1.13s)' },
    { module: 'flywheel/clbg-bench.ts', spec: '10 CLBG algorithms', optimization: 'Wasm f64 + v128 SIMD (f64x2, swizzle)', bridge: 'Linear mem + v128', status: 'open', measuredGain: '1.4×–336× vs JS (6.1× SIMD)' },
  ]

  // Interactive Flywheel break-even slider
  let callsExp = $state(2.0)
  const callsN = $derived(Math.round(Math.pow(10, callsExp)))
  const breakEvenTiers = $derived.by(() => {
    const raw = [
      { name: 'Pure Cold Disp (0s opt)', setupMs: 0, runMs: 52.0, col: 'var(--fg-faint)' },
      { name: 'GraphStore Snapshot (.dag.gz)', setupMs: 34, runMs: 0.5, col: 'var(--accent-2)' },
      { name: 'Fast Flywheel (3.1s opt:build)', setupMs: 3100, runMs: 0.08, col: 'var(--warn)' },
      { name: 'Kernel-Certified (strict)', setupMs: 12000, runMs: 0.006, col: 'var(--ok)' },
      { name: 'Offline SIMD (v128 frontier)', setupMs: 30000, runMs: 0.003, col: '#8b5cf6' },
    ]
    const scored = raw.map(t => ({ ...t, amort: t.setupMs / callsN + t.runMs }))
    const minA = Math.min(...scored.map(s => s.amort))
    const maxLog = Math.log10(Math.max(...scored.map(s => s.amort)) * 1000 + 1)
    return scored.map(s => ({
      ...s,
      isBest: s.amort === minA,
      pct: Math.max(4, (Math.log10(s.amort * 1000 + 1) / maxLog) * 100),
      fmt:
        s.amort >= 1000
          ? `${(s.amort / 1000).toFixed(2)} s`
          : s.amort >= 1
            ? `${s.amort.toFixed(1)} ms`
            : `${(s.amort * 1000).toFixed(1)} µs`,
    }))
  })
</script>

<svelte:head>
  <title>Status &amp; Capabilities · disp</title>
  <meta
    name="description"
    content="Disp Capabilities Index (CLBG speed, memory, gzipped code size 2D/3D Pareto frontier), Checker Soundness Hierarchy, and Codebase Optimizations."
  />
</svelte:head>

<div class="status-shell">
  <!-- Top underline navigation (strictly ZERO pills!) -->
  <header class="view-header">
    <nav class="view-tabs" aria-label="Status sections">
      <button type="button" class="vtab" class:active={activeView === 'capabilities'} onclick={() => (activeView = 'capabilities')}>
        <span class="vnum">01</span>Capabilities &amp; Pareto
      </button>
      <button type="button" class="vtab" class:active={activeView === 'checkers'} onclick={() => (activeView = 'checkers')}>
        <span class="vnum">02</span>Checkers &amp; Trust
        <span class="vcnt">{checkerNodes.length}</span>
      </button>
      <button type="button" class="vtab" class:active={activeView === 'codebase'} onclick={() => (activeView = 'codebase')}>
        <span class="vnum">03</span>Codebase &amp; Optimizations
        <span class="vcnt">{OPT_CATALOG.length}</span>
      </button>
    </nav>
    <div class="header-meta mono">
      <span>{gData.audit.acyclic ? 'ACYCLIC' : 'CYCLE!'}</span>
      <span>·</span>
      <span>KERNEL {gData.kernelHash.slice(0, 8)}</span>
      <span>·</span>
      <span>{allLangs.length} LANGUAGES</span>
    </div>
  </header>

  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  <!-- VIEW 01: CAPABILITIES INDEX & 2D/3D PARETO CURVE                        -->
  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  {#if activeView === 'capabilities'}
    <section class="view-body">
      <!-- Live 4-column headline scorecard -->
      <div class="kpi-strip">
        <div class="kpi">
          <div class="kpi-k">Top ECI Leader</div>
          <div class="kpi-v">{topLeader ? topLeader.eci.toFixed(1) : '—'}</div>
          <div class="kpi-sub">{topLeader?.label ?? '—'}</div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Disp Best ECI (Rank #{dispBestRank})</div>
          <div class="kpi-v ok">{dispBest ? dispBest.eci.toFixed(1) : '—'}</div>
          <div class="kpi-sub">{dispBest?.label ?? '—'}</div>
        </div>
        <div class="kpi">
          <div class="kpi-k">3D Pareto Frontier</div>
          <div class="kpi-v info">{pareto3dIds.size} / {scoredLangs.length}</div>
          <div class="kpi-sub">non-dominated (gz · mem · speed)</div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Disp Raw Gz Source</div>
          <div class="kpi-v">275 B</div>
          <div class="kpi-sub">mean across 10 CLBG tasks · 100 idx</div>
        </div>
      </div>

      <!-- Explicit Weighting Controls & Formula -->
      <div class="weight-bar">
        <div class="weight-top">
          <div>
            <span class="kicker">CAPABILITIES INDEX WEIGHTING (CLBG 10 BENCHMARKS)</span>
            <div class="formula mono">
              ECI = {(normWs * 100).toFixed(0)}%·Speed + {(normWm * 100).toFixed(0)}%·Memory + {(normWc * 100).toFixed(0)}%·CodeSize
              <span class="muted"> · per-metric index = 100 / (1 + 0.55·ln(geom_mean_ratio))</span>
            </div>
          </div>
          <div class="preset-row">
            <span class="kicker">PRESETS:</span>
            <button type="button" class="sw-btn" class:active={wSpeed === 50 && wMem === 25 && wSize === 25} onclick={() => applyWeightPreset(50, 25, 25)}>Speed-first</button>
            <button type="button" class="sw-btn" class:active={wSpeed === 34 && wMem === 33 && wSize === 33} onclick={() => applyWeightPreset(34, 33, 33)}>Balanced</button>
            <button type="button" class="sw-btn" class:active={wSpeed === 20 && wMem === 60 && wSize === 20} onclick={() => applyWeightPreset(20, 60, 20)}>Low-Mem</button>
            <button type="button" class="sw-btn" class:active={wSpeed === 20 && wMem === 20 && wSize === 60} onclick={() => applyWeightPreset(20, 20, 60)}>Compact-Code</button>
          </div>
        </div>
        <div class="weight-sliders">
          <label class="wslider">
            <span>Speed <strong class="mono">{(normWs * 100).toFixed(0)}%</strong></span>
            <input type="range" min="0" max="100" step="1" bind:value={wSpeed} />
          </label>
          <label class="wslider">
            <span>Max Memory <strong class="mono">{(normWm * 100).toFixed(0)}%</strong></span>
            <input type="range" min="0" max="100" step="1" bind:value={wMem} />
          </label>
          <label class="wslider">
            <span>Gzipped Code Size <strong class="mono">{(normWc * 100).toFixed(0)}%</strong></span>
            <input type="range" min="0" max="100" step="1" bind:value={wSize} />
          </label>
        </div>
      </div>

      <!-- Pareto Plot Toolbar (2D Slice vs Full 3D + Family Checkboxes) -->
      <div class="plot-toolbar">
        <div class="sw-group">
          <span class="kicker">VIEW:</span>
          <button type="button" class="sw-btn" class:active={chartDim === '2d'} onclick={() => (chartDim = '2d')}>2D Slice</button>
          <button type="button" class="sw-btn" class:active={chartDim === '3d'} onclick={() => (chartDim = '3d')}>Full 3D Pareto</button>
        </div>

        {#if chartDim === '2d'}
          <div class="sw-group">
            <span class="kicker">SLICE:</span>
            <button type="button" class="sw-btn" class:active={slice2d === 'speed-size'} onclick={() => (slice2d = 'speed-size')}>Speed × Code Size</button>
            <button type="button" class="sw-btn" class:active={slice2d === 'speed-mem'} onclick={() => (slice2d = 'speed-mem')}>Speed × Memory</button>
            <button type="button" class="sw-btn" class:active={slice2d === 'mem-size'} onclick={() => (slice2d = 'mem-size')}>Memory × Code Size</button>
          </div>
        {:else}
          <div class="sw-group">
            <span class="kicker">CAMERA:</span>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(-0.62, 0.46)}>Iso</button>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(0, 0.05)}>Front (Speed×Size)</button>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(-1.55, 0.05)}>Side (Speed×Mem)</button>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(-0.78, 1.22)}>Top (Mem×Size)</button>
          </div>
        {/if}

        <button type="button" class="sq-toggle" class:on={showFrontierOnly} onclick={() => (showFrontierOnly = !showFrontierOnly)}>
          <span class="sq">{showFrontierOnly ? '✓' : ''}</span>
          Highlight frontier only
        </button>
      </div>

      <!-- Main Plot + Slopalytics-style Ranked ECI Sidebar -->
      <div class="studio-grid">
        <div class="plot-panel">
          <!-- Family filter strip -->
          <div class="fam-strip">
            {#each FAMILIES as f}
              <button type="button" class="sq-toggle" class:on={enabledFams[f.id]} onclick={() => toggleFamily(f.id)}>
                <span class="sq" style={enabledFams[f.id] ? `background:${f.color};border-color:${f.color};color:#fff` : ''}>
                  {enabledFams[f.id] ? '✓' : ''}
                </span>
                {f.label}
              </button>
            {/each}
          </div>

          {#if chartDim === '2d'}
            <svg class="plot-svg" viewBox={`0 0 ${W2} ${H2}`} role="img" aria-label="2D CLBG Pareto slice">
              <!-- Gridlines -->
              {#each sliceMeta.yTicks as t}
                {@const y = sy2(t)}
                <line x1={PAD2.l} y1={y} x2={W2 - PAD2.r} y2={y} class="gridline" />
                <text x={PAD2.l - 8} y={y + 3.5} text-anchor="end" class="ax-tick">{sliceMeta.fmtY(t)}</text>
              {/each}
              {#each sliceMeta.xTicks as t}
                {@const x = sx2(t)}
                <line x1={x} y1={PAD2.t} x2={x} y2={H2 - PAD2.b} class="gridline" />
                <text x={x} y={H2 - PAD2.b + 15} text-anchor="middle" class="ax-tick">{sliceMeta.fmtX(t)}</text>
              {/each}
              <!-- Axis captions -->
              <text x={W2 / 2} y={H2 - 6} text-anchor="middle" class="ax-title">{sliceMeta.xLabel}</text>
              <text x={14} y={H2 / 2} transform={`rotate(-90 14 ${H2 / 2})`} text-anchor="middle" class="ax-title">{sliceMeta.yLabel}</text>
              <text x={PAD2.l + 6} y={PAD2.t + 12} class="ax-ideal">↖ IDEAL (PARETO FRONTIER)</text>

              <!-- 2D Pareto frontier curve -->
              {#if pareto2d.length > 1}
                <polyline
                  points={pareto2d.map(l => `${sx2(sliceMeta.xVal(l)).toFixed(1)},${sy2(sliceMeta.yVal(l)).toFixed(1)}`).join(' ')}
                  fill="none"
                  stroke="var(--ok)"
                  stroke-width="1.6"
                  stroke-dasharray="5 3"
                  opacity="0.85"
                />
              {/if}

              <!-- Language ECI points -->
              {#each scoredLangs as l (l.id)}
                {@const cx = sx2(sliceMeta.xVal(l))}
                {@const cy = sy2(sliceMeta.yVal(l))}
                {@const onF = pareto2dIds.has(l.id)}
                {@const isPin = pinnedLang?.id === l.id}
                {@const isHov = hoveredLang?.id === l.id}
                {@const dim = showFrontierOnly && !onF && !isPin && !isHov}
                <g
                  class="pt-g"
                  role="button"
                  tabindex="0"
                  aria-label={`Pin ${l.label}`}
                  opacity={dim ? 0.16 : onF || l.isDisp || isPin || isHov ? 1 : 0.72}
                  onmouseenter={() => (hoveredLangId = l.id)}
                  onclick={() => (pinnedLangId = l.id)}
                  onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pinnedLangId = l.id } }}
                >
                  {#if l.isDisp}
                    <rect
                      x={cx - 5.5}
                      y={cy - 5.5}
                      width="11"
                      height="11"
                      fill={familyColor(l.family)}
                      stroke={isPin ? 'var(--fg)' : 'var(--bg)'}
                      stroke-width={isPin ? 2 : 1.2}
                    />
                  {:else}
                    <circle
                      cx={cx}
                      cy={cy}
                      r={onF || isPin || isHov ? 5 : 3.8}
                      fill={familyColor(l.family)}
                      stroke={isPin ? 'var(--fg)' : onF ? 'var(--ok)' : 'none'}
                      stroke-width={isPin ? 2 : 1.3}
                    />
                  {/if}
                  {#if labelOffsets2d.has(l.id)}
                    {@const lo = labelOffsets2d.get(l.id)!}
                    <text
                      x={cx + lo.dx}
                      y={cy + lo.dy}
                      text-anchor={lo.anchor}
                      class="pt-lbl"
                      class:bold={l.isDisp || isPin || isHov}
                    >
                      {l.label} ({l.eci.toFixed(0)})
                    </text>
                  {/if}
                </g>
              {/each}
            </svg>
          {:else}
            <!-- Interactive Full 3D Orbiting Pareto Cube -->
            <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
            <svg
              class="plot-svg plot-3d"
              class:grabbing={dragging3d}
              viewBox="0 0 660 390"
              role="application"
              aria-label="Interactive 3D Pareto plot of Gzipped Code Size, Max Memory, and Speed"
              onpointerdown={on3dDown}
              onpointermove={on3dMove}
              onpointerup={on3dUp}
              onpointercancel={on3dUp}
            >
              <!-- 3D bounding cube wireframe -->
              {#each projectedCube.edges as ce}
                <line x1={ce.x1} y1={ce.y1} x2={ce.x2} y2={ce.y2} class="cube-edge" />
              {/each}
              <!-- Axis labels & ideal corner marker -->
              <text x={projectedCube.axSize.x} y={projectedCube.axSize.y} text-anchor="middle" class="ax-title">GZIPPED CODE SIZE (B) →</text>
              <text x={projectedCube.axMem.x} y={projectedCube.axMem.y} text-anchor="middle" class="ax-title">MAX MEMORY (MB) →</text>
              <text x={projectedCube.axSpeed.x} y={projectedCube.axSpeed.y} text-anchor="middle" class="ax-title">↑ SPEED (FASTER)</text>
              <circle cx={projectedCube.bestCorner.x} cy={projectedCube.bestCorner.y} r="4" fill="none" stroke="var(--ok)" stroke-width="1.5" />
              <text x={projectedCube.bestCorner.x + 7} y={projectedCube.bestCorner.y + 3} class="ax-ideal">IDEAL (FAST·LEAN·TINY)</text>

              <!-- 3D Pareto frontier ribs connecting non-dominated languages -->
              {#each points3d.filter(p => p.lang.pareto3d) as fp, i}
                {@const next = points3d.filter(p => p.lang.pareto3d)[i + 1]}
                {#if next}
                  <line x1={fp.x} y1={fp.y} x2={next.x} y2={next.y} stroke="var(--ok)" stroke-width="1.2" stroke-dasharray="3 3" opacity="0.55" />
                {/if}
              {/each}

              <!-- Depth-sorted 3D points with floor drop-lines -->
              {#each points3d as p (p.lang.id)}
                {@const isPin = pinnedLang?.id === p.lang.id}
                {@const isHov = hoveredLang?.id === p.lang.id}
                {@const dim = showFrontierOnly && !p.lang.pareto3d && !isPin && !isHov}
                <g
                  class="pt-g"
                  role="button"
                  tabindex="0"
                  aria-label={`Pin ${p.lang.label}`}
                  opacity={dim ? 0.14 : 1}
                  onmouseenter={() => (hoveredLangId = p.lang.id)}
                  onclick={ev => { ev.stopPropagation(); pinnedLangId = p.lang.id }}
                  onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pinnedLangId = p.lang.id } }}
                >
                  <line
                    x1={p.x}
                    y1={p.y}
                    x2={p.fx}
                    y2={p.fy}
                    stroke={p.lang.pareto3d ? familyColor(p.lang.family) : 'var(--border-strong)'}
                    stroke-width={p.lang.isDisp || isPin ? 1.4 : 0.8}
                    stroke-dasharray="2 3"
                    opacity={p.lang.pareto3d || isPin ? 0.7 : 0.3}
                  />
                  <circle cx={p.fx} cy={p.fy} r="1.8" fill="var(--fg-faint)" opacity="0.5" />
                  {#if p.lang.isDisp}
                    <rect
                      x={p.x - 5.5}
                      y={p.y - 5.5}
                      width="11"
                      height="11"
                      fill={familyColor(p.lang.family)}
                      stroke={isPin ? 'var(--fg)' : 'var(--bg)'}
                      stroke-width={isPin ? 2 : 1.2}
                    />
                  {:else}
                    <circle
                      cx={p.x}
                      cy={p.y}
                      r={p.lang.pareto3d || isPin || isHov ? 5 : 3.6}
                      fill={familyColor(p.lang.family)}
                      stroke={isPin ? 'var(--fg)' : p.lang.pareto3d ? 'var(--ok)' : 'none'}
                      stroke-width={isPin ? 2 : 1.2}
                    />
                  {/if}
                  {#if p.lang.pareto3d || p.lang.isDisp || isPin || isHov}
                    <text x={p.x + 7} y={p.y + 3} class="pt-lbl" class:bold={p.lang.isDisp || isPin || isHov}>
                      {p.lang.label}
                    </text>
                  {/if}
                </g>
              {/each}
              <text x="12" y="382" class="ax-tick">drag to rotate 3D Pareto cube · click any language point to pin</text>
            </svg>
          {/if}

          <!-- Pinned vs Hovered Comparison Strip -->
          {#if pinnedLang && hoveredLang}
            {@const spdMul = hoveredLang.speedRatio / pinnedLang.speedRatio}
            {@const memMul = hoveredLang.geoMemMb / pinnedLang.geoMemMb}
            {@const szMul = hoveredLang.avgGzBytes / pinnedLang.avgGzBytes}
            <div class="compare-strip">
              <div>
                <span class="kicker">PINNED</span>
                <strong class="mono">{pinnedLang.label}</strong>
                <div class="cmp-sub mono">ECI {pinnedLang.eci.toFixed(1)} · {pinnedLang.speedRatio}× · {pinnedLang.geoMemMb}MB · {pinnedLang.avgGzBytes}B</div>
              </div>
              <div>
                <span class="kicker">HOVERED</span>
                <strong class="mono">{hoveredLang.label}</strong>
                <div class="cmp-sub mono">ECI {hoveredLang.eci.toFixed(1)} · {hoveredLang.speedRatio}× · {hoveredLang.geoMemMb}MB · {hoveredLang.avgGzBytes}B</div>
              </div>
              <div>
                <span class="kicker">PINNED VS HOVERED</span>
                <strong class="mono ok">
                  {spdMul >= 1 ? `${spdMul.toFixed(2)}× faster` : `${(1 / spdMul).toFixed(2)}× slower`}
                </strong>
                <div class="cmp-sub mono">
                  {memMul >= 1 ? `${memMul.toFixed(2)}× less RAM` : `${(1 / memMul).toFixed(2)}× more RAM`} ·
                  {szMul >= 1 ? `${szMul.toFixed(2)}× smaller gz` : `${(1 / szMul).toFixed(2)}× larger gz`}
                </div>
              </div>
            </div>
          {/if}
        </div>

        <!-- Slopalytics-style Live ECI Ranking Sidebar -->
        <aside class="rank-panel">
          <div class="rank-head">
            <span>#</span>
            <span>Language</span>
            <span class="r">ECI</span>
          </div>
          <div class="rank-list">
            {#each rankedByEci as l, idx (l.id)}
              <button
                type="button"
                class="rank-row"
                class:pinned={pinnedLang?.id === l.id}
                onmouseenter={() => (hoveredLangId = l.id)}
                onclick={() => (pinnedLangId = l.id)}
              >
                <span class="mono muted">{idx + 1}</span>
                <span class="rank-name">
                  <i class="fam-sq" style={`background:${familyColor(l.family)}`}></i>
                  <span class:disp-bold={l.isDisp}>{l.label}</span>
                  {#if l.pareto3d}<span class="fmark" title="On 3D Pareto frontier">P3</span>{/if}
                </span>
                <span class="mono r" class:ok={l.isDisp}>{l.eci.toFixed(1)}</span>
                <span class="rank-bar" style={`width:${l.eci}%;background:${familyColor(l.family)}`}></span>
              </button>
            {/each}
          </div>
        </aside>
      </div>

      <!-- Full Sortable 27-Language ECI Table -->
      <div class="sec-block">
        <div class="sec-head">
          <span>ALL LANGUAGES · CAPABILITIES INDEX BREAKDOWN (CLICK HEADER TO SORT)</span>
          <span class="mono muted">{sortedTable.length} rows · weights {(normWs * 100).toFixed(0)}/{(normWm * 100).toFixed(0)}/{(normWc * 100).toFixed(0)}</span>
        </div>
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th onclick={() => setSort('label')}>Language</th>
                <th class="r" onclick={() => setSort('eci')}>ECI</th>
                <th class="r" onclick={() => setSort('speedIndex')}>Speed Idx</th>
                <th class="r" onclick={() => setSort('memIndex')}>Mem Idx</th>
                <th class="r" onclick={() => setSort('sizeIndex')}>Size Idx</th>
                <th class="r" onclick={() => setSort('speedRatio')}>Speed ×</th>
                <th class="r" onclick={() => setSort('geoMemMb')}>Max Mem</th>
                <th class="r" onclick={() => setSort('avgGzBytes')}>Raw Gz</th>
                <th class="r">3D Pareto</th>
              </tr>
            </thead>
            <tbody>
              {#each sortedTable as l (l.id)}
                <tr class:disp-row={l.isDisp} class:sel-row={pinnedLang?.id === l.id} onclick={() => (pinnedLangId = l.id)}>
                  <td>
                    <i class="fam-sq" style={`background:${familyColor(l.family)}`}></i>
                    <span class="mono">{l.label}</span>
                  </td>
                  <td class="r mono bold">{l.eci.toFixed(1)}</td>
                  <td class="r mono">{l.speedIndex.toFixed(1)}</td>
                  <td class="r mono">{l.memIndex.toFixed(1)}</td>
                  <td class="r mono">{l.sizeIndex.toFixed(1)}</td>
                  <td class="r mono muted">{l.speedRatio.toFixed(2)}×</td>
                  <td class="r mono muted">{l.geoMemMb.toFixed(1)} MB</td>
                  <td class="r mono muted">{l.avgGzBytes.toLocaleString()} B</td>
                  <td class="r mono">{l.pareto3d ? 'FRONTIER' : '—'}</td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      </div>

      <!-- Disp Live-Measured 10-Benchmark CLBG Detail -->
      <div class="sec-block">
        <div class="sec-head">
          <span>DISP LIVE-MEASURED CLBG SUITE (ALL 10 SINGLE-THREADED BENCHMARKS)</span>
          <span class="mono muted">3-way parity: Graded ↔ Cranelift JIT ↔ V8 Wasm SIMD</span>
        </div>
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Benchmark</th>
                <th class="r">Disp Gz B</th>
                <th class="r">JS Ref (ms)</th>
                <th class="r">Cranelift Scalar</th>
                <th class="r">Cranelift SIMD</th>
                <th class="r">V8 Wasm</th>
                <th class="r">.wasm B</th>
                <th class="r">SIMD Gain</th>
                <th class="r">vs JS</th>
              </tr>
            </thead>
            <tbody>
              {#each dispDetail as r (r.key)}
                <tr>
                  <td class="mono">{r.name}</td>
                  <td class="r mono">{r.dispGzBytes} B</td>
                  <td class="r mono muted">{r.jsRefMs.toFixed(2)}</td>
                  <td class="r mono">{r.craneliftScalarMs < 0.1 ? r.craneliftScalarMs.toFixed(3) : r.craneliftScalarMs.toFixed(2)}</td>
                  <td class="r mono" class:ok={r.hasSimd}>{r.craneliftSimdMs < 0.01 ? r.craneliftSimdMs.toFixed(3) : r.craneliftSimdMs.toFixed(2)}</td>
                  <td class="r mono">{r.v8WasmMs < 0.1 ? r.v8WasmMs.toFixed(3) : r.v8WasmMs.toFixed(2)}</td>
                  <td class="r mono muted">{r.simdWasmBytes.toLocaleString()} B</td>
                  <td class="r mono ok">{r.simdSpeedup ? `${r.simdSpeedup.toFixed(2)}×` : '—'}</td>
                  <td class="r mono" class:ok={r.speedupVsJs >= 2}>{r.speedupVsJs.toFixed(r.speedupVsJs >= 10 ? 1 : 2)}×</td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
        <details class="method-note">
          <summary>Methodology &amp; Calibration Notes</summary>
          <p>
            All 24 comparison languages come directly from the official Debian Salsa Computer Language Benchmarks Game
            (<code>ndata.csv</code>, fastest passing entry at max <code>n</code> per benchmark across all 10 tasks).
            Each per-metric index normalizes the 10-benchmark geometric mean ratio against the best performer via
            <code>100 / (1 + 0.55 · ln(max(1, ratio)))</code>. Disp's speed is calibrated onto the CLBG scale using
            same-machine <code>Disp / Node.js</code> ratios anchored to Node.js's official CLBG timings; raw Disp
            code size is gzip level-9 of clean Disp source for each benchmark; Disp memory models native Cranelift/V8
            linear-memory runtime plus C-class buffers. Disp's CLBG Wasm/SIMD kernels are currently hand-authored
            <code>wasm-ast</code> views verified 3-way against JS oracles and V8 Wasm SIMD while the auto-vectorizing
            flywheel is expanded.
          </p>
        </details>
      </div>
    </section>

  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  <!-- VIEW 02: ALL CHECKERS (PROVED + OPEN + REJECTED) & TRUST HIERARCHY      -->
  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  {:else if activeView === 'checkers'}
    <section class="view-body">
      <div class="kpi-strip">
        <div class="kpi">
          <div class="kpi-k">Logical Anchors</div>
          <div class="kpi-v info">{anchorCheckers.length}</div>
          <div class="kpi-sub">{anchorCheckers.map(a => a.label).join(' · ')}</div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Sound Checkers</div>
          <div class="kpi-v ok">{soundCheckers.length}</div>
          <div class="kpi-sub">anchored via Gödel–Löb DAG</div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Rejected / Refuted</div>
          <div class="kpi-v err">{rejectedCheckers.length}</div>
          <div class="kpi-sub">explicit counterexamples pinned</div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Acyclicity Audit</div>
          <div class="kpi-v" class:ok={gData.audit.acyclic} class:err={!gData.audit.acyclic}>
            {gData.audit.acyclic ? 'PASS' : 'FAIL'}
          </div>
          <div class="kpi-sub">{gData.audit.cycles.length} circular trust chains</div>
        </div>
      </div>

      <!-- Deterministic 3-Column Checker Graph + Side Inspector -->
      <div class="checker-grid">
        <div class="checker-stage">
          <svg class="checker-svg" viewBox={`0 0 680 ${checkerLayout.svgH}`} role="img" aria-label="Disp checker power hierarchy">
            <defs>
              {#each [['proved_by', 'var(--ok)'], ['refuted', 'var(--err)'], ['open', 'var(--warn)'], ['anchor', 'var(--accent-2)']] as [tag, col]}
                <marker id={`chk-arr-${tag}`} viewBox="0 0 10 10" refX="8" refY="5" markerWidth="6" markerHeight="6" orient="auto">
                  <path d="M 0 1 L 9 5 L 0 9 L 2.5 5 z" fill={col} />
                </marker>
              {/each}
            </defs>

            <!-- Column headers & guides -->
            <text x="18" y="24" class="col-head">01 EXTERNAL ANCHORS ({anchorCheckers.length})</text>
            <line x1="196" y1="10" x2="196" y2={checkerLayout.svgH - 10} class="col-div" />
            <text x="224" y="24" class="col-head">02 SOUND CHECKER HIERARCHY ({soundCheckers.length})</text>
            <line x1="458" y1="10" x2="458" y2={checkerLayout.svgH - 10} class="col-div" />
            <text x="486" y="24" class="col-head err">03 REJECTED / REFUTED ({rejectedCheckers.length})</text>

            <!-- Directed reduction / refutation edges -->
            {#each checkerLayout.edges as item (item.edge.id)}
              {@const isHi = !selectedCheckerId || item.edge.src === selectedCheckerId || item.edge.dst === selectedCheckerId}
              <path
                d={item.d}
                fill="none"
                stroke={edgeStatusColor(item.edge.statusTag)}
                stroke-width={isHi ? 1.8 : 1.0}
                stroke-dasharray={item.edge.statusTag === 'refuted' ? '5 3' : item.edge.statusTag === 'open' ? '2 3' : undefined}
                opacity={isHi ? 0.92 : 0.16}
                marker-end={`url(#chk-arr-${item.edge.statusTag})`}
              />
            {/each}

            <!-- Checker cards -->
            {#each checkerLayout.placed as p (p.node.id)}
              {@const isSel = selectedCheckerId === p.node.id}
              {@const isRel =
                !selectedCheckerId ||
                isSel ||
                gData.edges.some(e => (e.src === selectedCheckerId && e.dst === p.node.id) || (e.dst === selectedCheckerId && e.src === p.node.id))}
              <g
                class="chk-node"
                role="button"
                tabindex="0"
                aria-label={`Inspect checker ${p.node.label}`}
                opacity={isRel ? 1 : 0.3}
                onclick={() => (selectedCheckerId = isSel ? null : p.node.id)}
                onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectedCheckerId = isSel ? null : p.node.id } }}
              >
                <rect
                  x={p.x}
                  y={p.y}
                  width={p.w}
                  height={p.h}
                  class="chk-rect"
                  class:sel={isSel}
                  stroke={isSel ? edgeStatusColor(p.status) : 'var(--border-strong)'}
                />
                <rect x={p.x} y={p.y} width="3.5" height={p.h} fill={edgeStatusColor(p.status)} />
                <text x={p.x + 10} y={p.y + 18} class="chk-name">{p.node.label}</text>
                <text x={p.x + 10} y={p.y + 33} class="chk-sub">
                  {p.status === 'refuted'
                    ? 'REFUTED · counterexample'
                    : p.status === 'anchor'
                      ? 'external proof anchor'
                      : `${p.node.shortId} · ${p.node.logicalAnchors.length} anchor(s)`}
                </text>
              </g>
            {/each}
          </svg>
        </div>

        <!-- Side Checker Inspector -->
        <aside class="side-insp">
          {#if selectedChecker}
            <div class="kicker">SELECTED CHECKER</div>
            <h3 class="mono">{selectedChecker.label}</h3>
            <div class="status-line mono" style={`color:${edgeStatusColor(selectedChecker.sound ? 'proved' : 'refuted')}`}>
              {selectedChecker.sound ? '■ SOUND' : '× REJECTED / REFUTED'}
              · {selectedChecker.implTag ?? 'term'} · {selectedChecker.shortId}…
            </div>
            <div class="insp-kv">
              <div class="kv-row">
                <span class="muted">Logical Anchor Cut</span>
                <span class="mono">
                  {selectedChecker.logicalAnchors.length > 0
                    ? selectedChecker.logicalAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ')
                    : 'None (external root or refuted)'}
                </span>
              </div>
              <div class="kv-row">
                <span class="muted">Incident Edges</span>
                <span class="mono">{gData.edges.filter(e => e.src === selectedChecker.id || e.dst === selectedChecker.id).length}</span>
              </div>
            </div>
            <div class="kicker" style="margin-top:12px">CONNECTED PROOFS &amp; REFUTATIONS</div>
            <ul class="edge-ul">
              {#each gData.edges.filter(e => e.src === selectedChecker.id || e.dst === selectedChecker.id) as e (e.id)}
                {@const isOut = e.src === selectedChecker.id}
                {@const other = nodeById.get(isOut ? e.dst : e.src)}
                <li>
                  <button
                    type="button"
                    class="edge-jump"
                    onclick={() => { if (other?.kind === 'checker') selectedCheckerId = other.id }}
                  >
                    <i class="fam-sq" style={`background:${edgeStatusColor(e.statusTag)}`}></i>
                    <span class="mono">{isOut ? '→' : '←'} {e.kind}</span>
                    <span class="muted">{other?.label ?? e.dst.slice(0, 8)}</span>
                    <span class="mono status-mini" style={`color:${edgeStatusColor(e.statusTag)}`}>{e.statusTag}</span>
                  </button>
                  {#if e.note}<div class="edge-note">{e.note}</div>{/if}
                </li>
              {/each}
            </ul>
          {:else}
            <div class="kicker">CHECKER INSPECTOR</div>
            <p class="muted">Click any anchor, sound checker, or rejected checker to inspect its Merkle hash, proof cut, and refutation notes.</p>
          {/if}
        </aside>
      </div>

      <!-- Compact Evaluators / Machines List (unobtrusive ledger below checkers) -->
      <div class="sec-block">
        <div class="sec-head">
          <span>EVALUATORS &amp; EXECUTION MACHINES ({machineNodes.length})</span>
          <span class="mono muted">execution TCB · differentially tested against disp:Machine &amp; disp:Wasm.exec</span>
        </div>
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Machine / Evaluator</th>
                <th>Implementation</th>
                <th>Status</th>
                <th>Simulates / Notes</th>
              </tr>
            </thead>
            <tbody>
              {#each machineNodes as m (m.id)}
                {@const simEdges = gData.edges.filter(e => e.src === m.id || e.dst === m.id)}
                {@const hasRefuted = simEdges.some(e => e.statusTag === 'refuted')}
                <tr>
                  <td class="mono">{m.label}</td>
                  <td class="mono muted">{m.implTag ?? 'external'}</td>
                  <td class="mono" class:ok={m.sound && !hasRefuted} class:err={!m.sound || hasRefuted}>
                    {!m.sound || hasRefuted ? 'REFUTED' : 'SOUND'}
                  </td>
                  <td class="muted">
                    {simEdges
                      .map(e => {
                        const other = nodeById.get(e.src === m.id ? e.dst : e.src)?.label ?? ''
                        return `${e.kind} ${other}${e.note ? ` (${e.note})` : ''}`
                      })
                      .join(' · ') || 'reference machine'}
                  </td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      </div>
    </section>

  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  <!-- VIEW 03: CODEBASE MODULES & EQUIVALENT OPTIMIZATIONS                    -->
  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  {:else}
    <section class="view-body">
      <div class="kpi-strip">
        <div class="kpi">
          <div class="kpi-k">Checked Snapshot Gain</div>
          <div class="kpi-v ok">{gData.benchmarks.unisonCheckedNat.speedup.toFixed(0)}×</div>
          <div class="kpi-sub">lib/nat {gData.benchmarks.unisonCheckedNat.coldMs.toFixed(0)}ms → {gData.benchmarks.unisonCheckedNat.hydrateMs.toFixed(1)}ms</div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Kernel Hydration</div>
          <div class="kpi-v info">{gData.benchmarks.kernelHydration.speedup.toLocaleString()}×</div>
          <div class="kpi-sub">{gData.benchmarks.kernelHydration.compileMs.toFixed(0)}ms → {gData.benchmarks.kernelHydration.hydrateBlobMs}ms ({gData.benchmarks.unisonCheckedNat.dagBlobs} .dag.gz blobs)</div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Graph Terms &amp; Views</div>
          <div class="kpi-v">{codebaseTerms.length} / {optViews.length}</div>
          <div class="kpi-sub">terms &amp; snapshots / compiled views</div>
        </div>
        <div class="kpi">
          <div class="kpi-k">opt:build Fast Pass</div>
          <div class="kpi-v">20 views</div>
          <div class="kpi-sub">compiled in 3.1s (core + stdlib + F2)</div>
        </div>
      </div>

      <!-- Codebase Specs & Equivalent Optimizations Table -->
      <div class="sec-block">
        <div class="sec-head">
          <span>CODEBASE SPECIFICATIONS &amp; EQUIVALENT OPTIMIZATIONS</span>
          <span class="mono muted">refinement bridges &amp; verified representation codecs</span>
        </div>
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Module</th>
                <th>Specification / Entry</th>
                <th>Equivalent Optimization</th>
                <th>Bridge / Codec</th>
                <th>Trust</th>
                <th class="r">Measured Speedup</th>
              </tr>
            </thead>
            <tbody>
              {#each OPT_CATALOG as row}
                <tr>
                  <td class="mono">{row.module}</td>
                  <td class="mono muted">{row.spec}</td>
                  <td>{row.optimization}</td>
                  <td class="mono muted">{row.bridge}</td>
                  <td class="mono" class:ok={row.status === 'proved'} class:warn={row.status === 'open'}>
                    {row.status === 'proved' ? 'PROVED' : 'TESTED'}
                  </td>
                  <td class="r mono ok">{row.measuredGain}</td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      </div>

      <!-- Live Refinement & Elaboration Edges in GraphStore -->
      <div class="sec-block">
        <div class="sec-head">
          <span>GRAPHSTORE REFINEMENT &amp; ELABORATION EDGES ({refineEdges.length})</span>
          <span class="mono muted">content-addressed Merkle links</span>
        </div>
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Edge</th>
                <th>Source (View / Source)</th>
                <th>Target (Spec / Snapshot)</th>
                <th>Codec</th>
                <th>Status</th>
              </tr>
            </thead>
            <tbody>
              {#each refineEdges as e (e.id)}
                <tr>
                  <td class="mono muted">{e.kind}</td>
                  <td class="mono">{nodeById.get(e.src)?.label ?? e.src.slice(0, 10)}</td>
                  <td class="mono">{nodeById.get(e.dst)?.label ?? e.dst.slice(0, 10)}</td>
                  <td class="mono muted">{e.codecId ? (nodeById.get(e.codecId)?.label ?? e.codecId.slice(0, 8)) : '—'}</td>
                  <td class="mono" style={`color:${edgeStatusColor(e.statusTag)}`}>{e.statusTag.toUpperCase()}</td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      </div>

      <!-- Interactive Flywheel Compute Allocation & Break-Even Explorer -->
      <div class="sec-block">
        <div class="sec-head">
          <span>FLYWHEEL COMPUTE ALLOCATION &amp; BREAK-EVEN EXPLORER</span>
          <span class="mono">amortized = (T_search + T_verify) / N + T_run</span>
        </div>
        <div class="breakeven-box">
          <div class="be-head">
            <span class="muted">Slide expected call volume <code>N</code> to see which optimization tier wins on amortized latency:</span>
            <label class="be-slider">
              <span class="mono">Calls N = <strong>{callsN.toLocaleString()}</strong></span>
              <input type="range" min="0" max="5" step="0.05" bind:value={callsExp} />
            </label>
          </div>
          <div class="be-rows">
            {#each breakEvenTiers as t}
              <div class="be-row">
                <span class="be-name">
                  {t.name}
                  {#if t.isBest}<strong class="mono ok"> · BEST</strong>{/if}
                </span>
                <div class="be-track"><div class="be-fill" style={`width:${t.pct.toFixed(0)}%;background:${t.col}`}></div></div>
                <span class="mono r" class:ok={t.isBest}>{t.fmt}</span>
              </div>
            {/each}
          </div>
        </div>
      </div>
    </section>
  {/if}
</div>

<style>
  .status-shell {
    max-width: 1180px;
    margin: 0 auto;
    padding: 1.1rem 1.25rem 3.5rem;
    font-size: 0.86rem;
    color: var(--fg);
  }
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .muted { color: var(--fg-muted); }
  .bold { font-weight: 600; }
  .r { text-align: right; }
  .ok { color: var(--ok); }
  .err { color: var(--err); }
  .warn { color: var(--warn); }
  .info { color: var(--accent-2); }

  button {
    font: inherit;
    color: inherit;
    background: none;
    border: none;
    padding: 0;
    cursor: pointer;
  }

  /* Header underline tabs — ZERO pills */
  .view-header {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.75rem 1.5rem;
    border-bottom: 1px solid var(--border-strong);
    margin-bottom: 1.25rem;
  }
  .view-tabs {
    display: flex;
    flex-wrap: wrap;
    gap: 1.5rem;
  }
  .vtab {
    padding: 0.6rem 0 0.7rem;
    font-size: 0.9rem;
    font-weight: 500;
    color: var(--fg-muted);
    border-bottom: 2px solid transparent;
    margin-bottom: -1px;
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
    transition: color 0.12s, border-color 0.12s;
  }
  .vtab:hover { color: var(--fg); }
  .vtab.active {
    color: var(--fg);
    border-bottom-color: var(--accent);
    font-weight: 600;
  }
  .vnum { font-family: var(--font-mono); font-size: 0.72rem; color: var(--fg-faint); }
  .vcnt { font-family: var(--font-mono); font-size: 0.72rem; color: var(--fg-faint); }
  .header-meta {
    display: flex;
    align-items: center;
    gap: 0.5rem;
    font-size: 0.72rem;
    color: var(--fg-faint);
    letter-spacing: 0.03em;
  }

  /* 4-column headline KPI strip */
  .kpi-strip {
    display: grid;
    grid-template-columns: repeat(4, 1fr);
    border-top: 1px solid var(--border-strong);
    border-bottom: 1px solid var(--border-strong);
    margin-bottom: 1.15rem;
  }
  @media (max-width: 760px) {
    .kpi-strip { grid-template-columns: repeat(2, 1fr); }
  }
  .kpi {
    padding: 0.85rem 1rem;
    border-right: 1px solid var(--border);
  }
  .kpi:last-child { border-right: none; }
  .kpi-k, .kicker {
    font-family: var(--font-mono);
    font-size: 0.68rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
  }
  .kpi-v {
    font-family: var(--font-mono);
    font-size: 1.65rem;
    font-weight: 600;
    letter-spacing: -0.03em;
    margin: 0.15rem 0;
  }
  .kpi-sub { font-size: 0.76rem; color: var(--fg-muted); }

  /* Weighting control bar */
  .weight-bar {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.85rem 1rem;
    margin-bottom: 1rem;
  }
  .weight-top {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: flex-start;
    gap: 0.6rem 1.2rem;
    margin-bottom: 0.75rem;
  }
  .formula { font-size: 0.78rem; margin-top: 0.2rem; }
  .preset-row { display: flex; flex-wrap: wrap; align-items: center; gap: 0.8rem; }
  .weight-sliders {
    display: grid;
    grid-template-columns: repeat(3, 1fr);
    gap: 1.1rem;
    border-top: 1px solid var(--border);
    padding-top: 0.7rem;
  }
  @media (max-width: 680px) { .weight-sliders { grid-template-columns: 1fr; } }
  .wslider {
    display: flex;
    flex-direction: column;
    gap: 0.3rem;
    font-size: 0.78rem;
  }
  .wslider span { display: flex; justify-content: space-between; }
  .wslider input[type="range"], .be-slider input[type="range"] {
    width: 100%;
    accent-color: var(--accent);
  }

  /* Toolbar (underline switches + square checkboxes, ZERO pills) */
  .plot-toolbar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.8rem 1.5rem;
    padding: 0.45rem 0 0.7rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 0.9rem;
    font-size: 0.8rem;
  }
  .sw-group { display: flex; flex-wrap: wrap; align-items: center; gap: 0.85rem; }
  .sw-btn {
    color: var(--fg-muted);
    border-bottom: 1.5px solid transparent;
    padding: 0.15rem 0;
    font-size: 0.8rem;
  }
  .sw-btn:hover { color: var(--fg); }
  .sw-btn.active { color: var(--fg); border-bottom-color: var(--accent); font-weight: 600; }

  .sq-toggle {
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
    font-size: 0.76rem;
    color: var(--fg-muted);
  }
  .sq-toggle:hover, .sq-toggle.on { color: var(--fg); }
  .plot-toolbar > .sq-toggle { margin-left: auto; }
  .sq {
    width: 12px;
    height: 12px;
    border: 1px solid var(--border-strong);
    display: inline-flex;
    align-items: center;
    justify-content: center;
    font-size: 9px;
    line-height: 1;
  }
  .sq-toggle.on .sq { background: var(--accent); border-color: var(--accent); color: #fff; }

  /* Studio Grid: Plot + Ranked ECI Sidebar */
  .studio-grid {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 280px;
    gap: 1.25rem;
    align-items: start;
    margin-bottom: 1.5rem;
  }
  @media (max-width: 900px) { .studio-grid { grid-template-columns: 1fr; } }

  .plot-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.8rem 0.95rem;
  }
  .fam-strip {
    display: flex;
    flex-wrap: wrap;
    gap: 0.65rem 1rem;
    padding-bottom: 0.6rem;
    margin-bottom: 0.5rem;
    border-bottom: 1px solid var(--border);
  }
  .plot-svg { display: block; width: 100%; height: auto; }
  .plot-3d { cursor: grab; touch-action: none; user-select: none; }
  .plot-3d.grabbing { cursor: grabbing; }
  .gridline { stroke: var(--border); stroke-dasharray: 3 4; }
  .cube-edge { stroke: var(--border-strong); stroke-width: 0.9; opacity: 0.55; }
  .ax-tick { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 9.5px; }
  .ax-title { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; letter-spacing: 0.04em; }
  .ax-ideal { fill: var(--ok); font-family: var(--font-mono); font-size: 9px; letter-spacing: 0.05em; }
  .pt-g { cursor: pointer; transition: opacity 0.12s; }
  .pt-lbl { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; pointer-events: none; }
  .pt-lbl.bold { fill: var(--fg); font-weight: 600; }

  .compare-strip {
    display: grid;
    grid-template-columns: repeat(3, 1fr);
    gap: 0.85rem;
    border-top: 1px solid var(--border);
    margin-top: 0.7rem;
    padding-top: 0.7rem;
  }
  @media (max-width: 640px) { .compare-strip { grid-template-columns: 1fr; } }
  .compare-strip strong { display: block; font-size: 0.86rem; margin-top: 0.15rem; }
  .cmp-sub { font-size: 0.72rem; color: var(--fg-muted); margin-top: 0.15rem; }

  /* Ranked ECI Sidebar (Slopalytics style) */
  .rank-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.7rem 0.85rem;
    max-height: 500px;
    overflow-y: auto;
  }
  .rank-head {
    display: grid;
    grid-template-columns: 20px 1fr 44px;
    gap: 0.4rem;
    padding-bottom: 0.45rem;
    border-bottom: 1px solid var(--border-strong);
    font-family: var(--font-mono);
    font-size: 0.68rem;
    text-transform: uppercase;
    color: var(--fg-faint);
  }
  .rank-row {
    display: grid;
    grid-template-columns: 20px 1fr 44px;
    align-items: center;
    gap: 0.4rem;
    width: 100%;
    text-align: left;
    padding: 0.45rem 0.2rem 0.55rem;
    border-bottom: 1px solid var(--border);
    font-size: 0.78rem;
    position: relative;
  }
  .rank-row:hover, .rank-row.pinned { background: var(--bg-panel); }
  .rank-row.pinned { box-shadow: inset 2.5px 0 0 var(--accent); }
  .rank-name {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .disp-bold { font-weight: 600; color: var(--ok); }
  .fam-sq { display: inline-block; width: 7px; height: 7px; flex-shrink: 0; vertical-align: middle; margin-right: 4px; }
  .fmark {
    font-family: var(--font-mono);
    font-size: 0.62rem;
    color: var(--ok);
    border-bottom: 1px solid var(--ok);
    margin-left: 2px;
  }
  .rank-bar { position: absolute; left: 0; bottom: 0; height: 2px; opacity: 0.65; }

  /* Data tables */
  .sec-block { margin-top: 1.5rem; }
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
    margin-bottom: 0.5rem;
  }
  .tbl-wrap { overflow-x: auto; border: 1px solid var(--border); }
  table.data-tbl {
    width: 100%;
    border-collapse: collapse;
    font-size: 0.8rem;
  }
  table.data-tbl th {
    text-align: left;
    padding: 0.55rem 0.65rem;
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
    padding: 0.48rem 0.65rem;
    border-bottom: 1px solid var(--border);
  }
  table.data-tbl tbody tr:last-child td { border-bottom: none; }
  table.data-tbl tbody tr:hover td { background: var(--bg-panel); }
  table.data-tbl tbody tr.disp-row td { background: color-mix(in oklab, var(--ok) 6%, transparent); }
  table.data-tbl tbody tr.sel-row td { box-shadow: inset 0 -1px 0 var(--accent); }

  .method-note {
    margin-top: 0.85rem;
    border-top: 1px solid var(--border);
    padding-top: 0.65rem;
    font-size: 0.78rem;
    color: var(--fg-muted);
  }
  .method-note summary { cursor: pointer; font-family: var(--font-mono); font-size: 0.74rem; color: var(--fg); }
  .method-note p { margin: 0.55rem 0 0; line-height: 1.65; }

  /* View 02: Checker Hierarchy */
  .checker-grid {
    display: grid;
    grid-template-columns: minmax(0, 1.55fr) 310px;
    gap: 1.2rem;
    align-items: start;
  }
  @media (max-width: 920px) { .checker-grid { grid-template-columns: 1fr; } }
  .checker-stage {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.75rem;
    overflow-x: auto;
  }
  .checker-svg { display: block; width: 100%; min-width: 620px; height: auto; }
  .col-head { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 9.5px; letter-spacing: 0.06em; }
  .col-head.err { fill: var(--err); }
  .col-div { stroke: var(--border); stroke-dasharray: 2 4; }
  .chk-node { cursor: pointer; transition: opacity 0.14s; }
  .chk-rect { fill: var(--bg); stroke-width: 1; }
  .chk-rect.sel { fill: var(--bg-panel); stroke-width: 1.6; }
  .chk-name { fill: var(--fg); font-family: var(--font-mono); font-size: 10.5px; font-weight: 600; }
  .chk-sub { fill: var(--fg-muted); font-size: 9.5px; }

  .side-insp {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.95rem 1rem;
  }
  .side-insp h3 { margin: 0.25rem 0 0.3rem; font-size: 1rem; word-break: break-word; }
  .status-line { font-size: 0.75rem; margin-bottom: 0.8rem; }
  .insp-kv { border-top: 1px solid var(--border); padding-top: 0.6rem; }
  .kv-row {
    display: flex;
    justify-content: space-between;
    gap: 0.5rem;
    padding: 0.3rem 0;
    border-bottom: 1px dotted var(--border);
    font-size: 0.78rem;
  }
  .edge-ul { list-style: none; padding: 0; margin: 0.45rem 0 0; }
  .edge-ul li { border-bottom: 1px solid var(--border); padding: 0.35rem 0; }
  .edge-jump {
    display: flex;
    align-items: center;
    gap: 0.4rem;
    width: 100%;
    text-align: left;
    font-size: 0.76rem;
  }
  .edge-jump:hover { color: var(--accent); }
  .status-mini { margin-left: auto; font-size: 0.68rem; }
  .edge-note { font-size: 0.72rem; color: var(--fg-muted); margin-top: 0.2rem; padding-left: 0.9rem; }

  /* View 03: Break-even box */
  .breakeven-box {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.95rem 1rem;
  }
  .be-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.75rem;
    margin-bottom: 0.85rem;
    font-size: 0.8rem;
  }
  .be-slider { display: flex; align-items: center; gap: 0.75rem; min-width: 260px; }
  .be-rows { display: flex; flex-direction: column; gap: 0.55rem; }
  .be-row {
    display: grid;
    grid-template-columns: 240px 1fr 82px;
    align-items: center;
    gap: 0.75rem;
    font-size: 0.8rem;
  }
  @media (max-width: 640px) { .be-row { grid-template-columns: 1fr 70px; } .be-track { display: none; } }
  .be-track { height: 10px; background: var(--border); }
  .be-fill { height: 100%; }
</style>
