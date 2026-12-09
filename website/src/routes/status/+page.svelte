<script lang="ts">
  import { onMount } from 'svelte'
  import { afterViewTransition, isInViewTransition } from '$lib/afterTransition'
  import graphData from '$lib/status/graph-data.json'
  import hvData from '$lib/status/lang-hypervolume.json'
  import categoryData from '$lib/status/category-data.json'
  import {
    layoutTrustPoset,
    layoutTwoCategory,
    type TrustNodeIn,
    type TrustEdgeIn,
    type TrustEdgeKind,
  } from '$lib/status/cat-layout'
  import PowerTower from '$lib/status/PowerTower.svelte'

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
    strength?: string
    rankLabel?: string
    powerTier?: 'core' | 'unconditional' | 'relative' | 'anchor' | 'axiom-anchor'
    proverBase?: 'lean4' | 'rocq9'
    axiom?: string
    axiomLabel?: string
    modelInterface?: string
    citation?: string
    summary?: string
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
    relationKind?: 'encoded' | 'encoded-relative' | 'implication'
    axiom?: string
    citation?: string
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
  type FamilyId = 'disp' | 'verified' | 'systems' | 'functional' | 'compiled-gc' | 'jit' | 'scripting'
  interface D1Stats {
    hv: number
    hv1pt: number
    subs: number
    fastestSpeed: number
    compactGz: number
    fastestGz: number
    leanestMemMb: number
    geoMemMb: number
    frontierSS: [number, number][]
    frontierSM: [number, number][]
  }
  interface D2Stats {
    hv: number
    tasksCovered: number
    fws: number
    bestFortuneFw: string | null
    fortuneRps: number
    fortuneBestTailMs: number | null
    frontierWeb: [number, number][]
  }
  interface D3Stats {
    hv: number
    tasksCovered: number
    unsafePresent: boolean
    details: Record<string, { ms: number; mb: number; hv: number; code: string; safe: boolean }>
  }
  interface D4Stats {
    hv: number
    startupMs: number
    minRamMb: number
  }
  interface D5Stats {
    hv: number | null
    passPct: number | null
    tcbLoc: number | null
    verifSpeed: number | null
    pilotPassed?: number
    pilotTotal?: number
    pilotFile?: string
    src: string
  }
  interface HvLangRow {
    id: string
    label: string
    family: FamilyId
    tier: 0 | 1 | 2 | 3 | 4
    tierNote: string
    isDisp: boolean
    isIdeal: boolean
    execDomsCount: number
    execHv: number | null
    execSafeHv: number | null
    univHv: number | null
    univSafeHv: number | null
    d1: D1Stats | null
    d2: D2Stats | null
    d3: D3Stats | null
    d3Safe: D3Stats | null
    d4: D4Stats | null
    d5: D5Stats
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
  interface DispD3Row {
    key: string
    name: string
    variant: string
    params: string
    verified: boolean
    jsRefMs: number
    craneliftMs: number
    v8WasmMs: number
    wasmBytes: number
    speedupVsJs: number
    dispSpecFile: string
    dispSpecGzBytes: number
    plbNodeMs: number
    calibratedPlbMs: number
    estMemMb: number
  }
  interface DispD5Row {
    id: number
    name: string
    category: string
    statement: string
    file: string
  }

  const gData = graphData as unknown as GraphPayload
  const nodeById = new Map(gData.nodes.map(n => [n.id, n]))
  const allLangs = hvData.languages as unknown as HvLangRow[]
  const dispClbgDetail = hvData.dispClbgDetail as unknown as DispBenchRow[]
  const dispD3Detail = hvData.dispD3Detail as unknown as DispD3Row[]
  const dispD5Pilot = hvData.dispD5Pilot as unknown as DispD5Row[]

  // ── Top-level view state ───────────────────────────────────────────────────
  let activeView = $state<'capabilities' | 'checkers' | 'codebase'>('capabilities')
  // Defer below-the-fold matrix & secondary suites during in-app View Transitions (SSR/direct loads render immediately).
  let belowFoldReady = $state(!isInViewTransition())
  onMount(() => {
    if (!belowFoldReady) {
      return afterViewTransition(() => {
        belowFoldReady = true
      })
    }
  })

  // ── View 1: Multi-Domain Dominated Hypervolume & 2D/3D Pareto Frontiers ────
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

  const TIERS: { level: 0 | 1 | 2 | 3 | 4; label: string; short: string }[] = [
    { level: 0, label: 'All (T0+)', short: 'T0' },
    { level: 1, label: 'Mem-Safe (T1+)', short: 'T1' },
    { level: 2, label: 'Static Safe (T2+)', short: 'T2' },
    { level: 3, label: 'Zero-GC (T3+)', short: 'T3' },
    { level: 4, label: 'Verified (T4)', short: 'T4' },
  ]

  let minTier = $state<0 | 1 | 2 | 3 | 4>(0)
  let strictSafe = $state(false)
  let showIdeal = $state(true)
  let covMin3 = $state(false)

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

  type SortCol = 'exec' | 'univ' | 'd1' | 'd2' | 'd3' | 'd4' | 'd5' | 'label'
  let sortCol = $state<SortCol>('exec')
  let sortDir = $state<1 | -1>(-1)

  function setSort(col: SortCol) {
    if (sortCol === col) sortDir = sortDir === 1 ? -1 : 1
    else {
      sortCol = col
      sortDir = col === 'label' ? 1 : -1
    }
  }

  const effD3 = (l: HvLangRow) => (strictSafe ? l.d3Safe : l.d3)
  const effExec = (l: HvLangRow) => (strictSafe ? l.execSafeHv : l.execHv)
  const effUniv = (l: HvLangRow) => (strictSafe ? l.univSafeHv : l.univHv)

  function metricVal(l: HvLangRow, col: SortCol): number | null {
    if (col === 'exec') return effExec(l)
    if (col === 'univ') return effUniv(l)
    if (col === 'd1') return l.d1?.hv ?? null
    if (col === 'd2') return l.d2?.hv ?? null
    if (col === 'd3') return effD3(l)?.hv ?? null
    if (col === 'd4') return l.d4?.hv ?? null
    if (col === 'd5') return l.d5.hv
    return null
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

  const rankedLangs = $derived.by(() =>
    [...visibleLangs].sort((a, b) => {
      if (sortCol === 'label') return a.label.localeCompare(b.label) * sortDir
      const av = metricVal(a, sortCol)
      const bv = metricVal(b, sortCol)
      if (av == null && bv == null) return (effExec(b) ?? -1) - (effExec(a) ?? -1) || a.label.localeCompare(b.label)
      if (av == null) return 1
      if (bv == null) return -1
      return (av - bv) * sortDir || (effExec(b) ?? -1) - (effExec(a) ?? -1)
    }),
  )

  const execLeader = $derived.by(() => {
    const pool = visibleLangs.filter(l => !l.isIdeal && effExec(l) != null && (l.execDomsCount >= 3 || visibleLangs.every(x => x.execDomsCount < 3)))
    return pool.sort((a, b) => (effExec(b) ?? 0) - (effExec(a) ?? 0))[0] ?? null
  })
  const dispTodayRow = $derived(allLangs.find(l => l.id === 'disp-today') ?? null)
  const dispIdealRow = $derived(allLangs.find(l => l.id === 'disp-ideal') ?? null)

  // View dimension: 2D multi-curve frontiers (front-and-center default) vs Full 3D Pareto Cube (optional)
  let chartDim = $state<'2d' | '3d'>('2d')
  let frontier2d = $state<'d1-ss' | 'd1-sm' | 'd2-web' | 'd5-ver'>('d1-ss')
  let showTopOnly = $state(false)
  let pinnedLangId = $state<string>('disp-today')
  let hoveredLangId = $state<string | null>('rust')
  let dispPilotTab = $state<'d3' | 'd5' | 'd1'>('d3')

  const pinnedLang = $derived(visibleLangs.find(l => l.id === pinnedLangId) ?? rankedLangs[0] ?? null)
  const hoveredLang = $derived(
    (hoveredLangId ? visibleLangs.find(l => l.id === hoveredLangId) : null) ??
      visibleLangs.find(l => l.id !== pinnedLang?.id) ??
      pinnedLang,
  )

  // ── 2D Multi-Curve Frontier Geometry (SVG 660 × 360) ──────────────────────
  const W2 = 660
  const H2 = 360
  const PAD2 = { l: 58, r: 24, t: 22, b: 42 }

  const f2Meta = $derived.by(() => {
    if (frontier2d === 'd1-ss') {
      return {
        title: 'D1 · Numeric & Systems — Intra-Language Speed × Code Size Frontiers (CLBG 10 tasks)',
        xLabel: 'GZIPPED CODE SIZE (B, LOG · LOWER = COMPACT) →',
        yLabel: 'SPEED SLOWDOWN VS BEST (×, LOG · LOWER = FASTER) →',
        idealText: '↖ IDEAL (COMPACT + FAST)',
        xMin: 220,
        xMax: 2800,
        yMin: 0.9,
        yMax: 160,
        xTicks: [300, 500, 800, 1200, 2000],
        yTicks: [1, 2, 5, 10, 30, 100],
        invertY: false, // lower Y = top (better!)
        fmtX: (v: number) => `${v}B`,
        fmtY: (v: number) => `${v}×`,
      }
    }
    if (frontier2d === 'd1-sm') {
      return {
        title: 'D1 · Numeric & Systems — Speed × Working-Set Memory Frontiers (CLBG +16MB floor)',
        xLabel: 'WORKING-SET MEMORY (MB, LOG · LOWER = LEANER) →',
        yLabel: 'SPEED SLOWDOWN VS BEST (×, LOG · LOWER = FASTER) →',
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
        title: 'D2 · Concurrent Web I/O — Throughput × Max Tail Latency (TechEmpower R23 Realistic Fortune)',
        xLabel: 'MAX TAIL LATENCY (MS, LOG · LOWER = TIGHTER TAIL) →',
        yLabel: 'THROUGHPUT (REQ/S, LOG · HIGHER = FASTER) →',
        idealText: '↖ IDEAL (LOW TAIL + HIGH RPS)',
        xMin: 2,
        xMax: 350,
        yMin: 4_000,
        yMax: 1_800_000,
        xTicks: [3, 6, 15, 40, 100, 250],
        yTicks: [10_000, 50_000, 200_000, 600_000, 1_500_000],
        invertY: true, // higher Y = top (better!)
        fmtX: (v: number) => `${v}ms`,
        fmtY: (v: number) => (v >= 1_000_000 ? `${(v / 1_000_000).toFixed(1)}M` : `${Math.round(v / 1000)}k`),
      }
    }
    return {
      title: 'D5 · Formal Verification (Tier 4) — Auditable Kernel TCB vs Automated Spec Reach',
      xLabel: 'TRUSTED COMPUTING BASE (LOC, LOG · LOWER = MORE AUDITABLE) →',
      yLabel: 'VERICODING PASS RATE (%, 12,504 SPECS · HIGHER = BETTER) →',
      idealText: '↖ IDEAL (TINY TCB + HIGH REACH)',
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
    // Paint background curves first, active/Disp curves on top
    return out.sort((a, b) => {
      const pa = a.lang.id === pinnedLang?.id ? 4 : a.lang.id === hoveredLang?.id ? 3 : a.lang.isDisp ? 2 : a.isKey ? 1 : 0
      const pb = b.lang.id === pinnedLang?.id ? 4 : b.lang.id === hoveredLang?.id ? 3 : b.lang.isDisp ? 2 : b.isKey ? 1 : 0
      return pa - pb
    })
  })

  // Anti-collision label placement for 2D frontier endpoints
  const labelOffsets2d = $derived.by(() => {
    const out = new Map<string, { x: number; y: number; dx: number; dy: number; anchor: 'start' | 'end' }>()
    const placed: { x: number; y: number; w: number }[] = []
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
      // Anchor label at the fastest / top-most point of each curve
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
    return { x: 330 + rx * scale, y: 202 - rz * scale, depth }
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

  // ── View 2: Trust Poset (Kernel Power Hierarchy + Proof vs Implication) ──
  const checkerNodes = $derived(gData.nodes.filter(n => n.kind === 'checker'))
  const anchorCheckers = $derived(checkerNodes.filter(n => n.implTag === 'external' && !n.label.startsWith('disp-kernel:')))
  const bareAnchorCheckers = $derived(anchorCheckers.filter(n => n.powerTier !== 'axiom-anchor'))
  const axiomAnchorCheckers = $derived(anchorCheckers.filter(n => n.powerTier === 'axiom-anchor'))
  const soundCheckers = $derived(checkerNodes.filter(n => n.sound && !anchorCheckers.includes(n)))
  const rejectedCheckers = $derived(checkerNodes.filter(n => !n.sound))
  const machineNodes = $derived(gData.nodes.filter(n => n.kind === 'machine'))

  let trustSubView = $state<'tower' | 'graph'>('tower')

  let selectedCheckerId = $state<string | null>(
    gData.nodes.find(n => n.label === 'H_FULL')?.id ??
      gData.nodes.find(n => n.label === 'H_TG')?.id ??
      gData.nodes.find(n => n.kind === 'checker')?.id ??
      null,
  )
  const selectedChecker = $derived(selectedCheckerId ? nodeById.get(selectedCheckerId) ?? null : null)

  // Relation-kind filters (transitive hidden by default so the Hasse spine stays legible)
  let showTransitive = $state(false)
  let showEdgeKinds = $state<Record<'encoded' | 'encoded-relative' | 'implication' | 'refuted', boolean>>({
    encoded: true,
    'encoded-relative': true,
    implication: true,
    refuted: true,
  })
  function toggleEdgeKind(k: 'encoded' | 'encoded-relative' | 'implication' | 'refuted') {
    showEdgeKinds[k] = !showEdgeKinds[k]
  }

  // Pan & zoom state for Trust Poset canvas
  let trustTx = $state(0)
  let trustTy = $state(0)
  let trustSc = $state(1)
  let trustDragging = $state(false)
  let trustDragStart = { x: 0, y: 0 }

  function onTrustDown(ev: PointerEvent) {
    if ((ev.target as Element).closest('[data-hit]')) return
    trustDragging = true
    trustDragStart = { x: ev.clientX - trustTx, y: ev.clientY - trustTy }
    ;(ev.currentTarget as Element).setPointerCapture(ev.pointerId)
  }
  function onTrustMove(ev: PointerEvent) {
    if (!trustDragging) return
    trustTx = ev.clientX - trustDragStart.x
    trustTy = ev.clientY - trustDragStart.y
  }
  function onTrustUp() {
    trustDragging = false
  }
  function onTrustWheel(ev: WheelEvent) {
    ev.preventDefault()
    const svg = ev.currentTarget as SVGSVGElement
    const rect = svg.getBoundingClientRect()
    const mx = ((ev.clientX - rect.left) / rect.width) * trustPoset.width
    const my = ((ev.clientY - rect.top) / rect.height) * trustPoset.height
    const factor = ev.deltaY < 0 ? 1.12 : 0.89
    const next = Math.max(0.55, Math.min(2.6, trustSc * factor))
    trustTx = mx - (mx - trustTx) * (next / trustSc)
    trustTy = my - (my - trustTy) * (next / trustSc)
    trustSc = next
  }
  function zoomTrust(factor: number) {
    const next = Math.max(0.55, Math.min(2.6, trustSc * factor))
    const cx = trustPoset.width / 2
    const cy = trustPoset.height / 2
    trustTx = cx - (cx - trustTx) * (next / trustSc)
    trustTy = cy - (cy - trustTy) * (next / trustSc)
    trustSc = next
  }
  function resetTrustView() {
    trustTx = 0
    trustTy = 0
    trustSc = 1
  }

  // Detect mutual-simulation pairs & compute 3-lane power-hierarchy Hasse layout
  const trustGraph = $derived.by(() => {
    const anchorSet = new Set(anchorCheckers.map(a => a.id))
    const checkerSet = new Set(checkerNodes.map(c => c.id))
    const shortLbl = (lbl: string) => (lbl.startsWith('disp-kernel:') ? 'disp-kernel' : lbl === 'check_module_eff' ? 'check_mod' : lbl)
    const nodesIn: TrustNodeIn[] = checkerNodes.map(n => ({
      id: n.id,
      label: shortLbl(n.label),
      kind:
        n.powerTier === 'axiom-anchor'
          ? 'axiom-anchor'
          : anchorSet.has(n.id)
            ? 'anchor'
            : n.powerTier === 'relative'
              ? 'sound-relative'
              : n.sound
                ? 'sound'
                : 'refuted',
      shortId: n.shortId,
      anchors: n.logicalAnchors,
      equivGroup:
        n.label === 'H_FULL' || n.label === 'check_module_eff' || n.label.startsWith('disp-kernel:')
          ? 'core-kernel'
          : undefined,
      strength: n.strength,
      rankLabel: n.rankLabel,
      proverBase: n.proverBase,
      axiom: n.axiom,
    }))

    const rawEdges = gData.edges.filter(
      e => checkerSet.has(e.src) && checkerSet.has(e.dst) && (e.kind === 'reduces' || e.kind === 'implies'),
    )
    const pairKey = (a: string, b: string) => (a < b ? `${a}|${b}` : `${b}|${a}`)
    // Only non-refuted `reduces` edges can form a mutual-simulation equivalence!
    const soundDirSet = new Set(
      rawEdges.filter(e => e.kind === 'reduces' && e.statusTag !== 'refuted').map(e => `${e.src}->${e.dst}`),
    )
    const seenMutual = new Set<string>()
    const edgesIn: TrustEdgeIn[] = []

    for (const e of rawEdges) {
      const isSoundReduces = e.kind === 'reduces' && e.statusTag !== 'refuted'
      const rev = isSoundReduces && soundDirSet.has(`${e.dst}->${e.src}`)
      const srcN = nodeById.get(e.src)
      const dstN = nodeById.get(e.dst)
      const sameCoreEquiv =
        isSoundReduces &&
        srcN &&
        dstN &&
        (srcN.label === 'H_FULL' || srcN.label === 'check_module_eff' || srcN.label.startsWith('disp-kernel:')) &&
        (dstN.label === 'H_FULL' || dstN.label === 'check_module_eff' || dstN.label.startsWith('disp-kernel:'))
      if (rev || sameCoreEquiv) {
        const pk = pairKey(e.src, e.dst)
        if (seenMutual.has(pk)) continue
        seenMutual.add(pk)
        edgesIn.push({ id: e.id, source: e.src, target: e.dst, kind: 'mutual', label: 'mutual sim ⇔' })
      } else {
        const k: TrustEdgeKind =
          e.statusTag === 'refuted'
            ? 'refuted'
            : e.kind === 'implies' || e.relationKind === 'implication'
              ? 'implication'
              : e.relationKind === 'encoded-relative'
                ? 'encoded-relative'
                : 'encoded'
        edgesIn.push({
          id: e.id,
          source: e.src,
          target: e.dst,
          kind: k,
          label: e.note || e.kind,
          citation: e.citation,
          axiom: e.axiom,
        })
      }
    }
    return { nodesIn, edgesIn }
  })

  const trustPoset = $derived(layoutTrustPoset(trustGraph.nodesIn, trustGraph.edgesIn))
  const trustPosById = $derived(new Map(trustPoset.nodes.map(n => [n.id, n])))

  const directEdgeCounts = $derived.by(() => {
    const counts = { encoded: 0, 'encoded-relative': 0, implication: 0, refuted: 0 }
    for (const e of trustGraph.edgesIn) {
      if (e.kind === 'encoded' || e.kind === 'mutual') counts.encoded++
      else if (e.kind === 'encoded-relative') counts['encoded-relative']++
      else if (e.kind === 'implication') counts.implication++
      else if (e.kind === 'refuted') counts.refuted++
    }
    return counts
  })

  const visibleDirectEdges = $derived(
    trustGraph.edgesIn.filter(e => {
      if (e.kind === 'mutual') return showEdgeKinds.encoded
      if (e.kind === 'encoded') return showEdgeKinds.encoded
      if (e.kind === 'encoded-relative') return showEdgeKinds['encoded-relative']
      if (e.kind === 'implication') return showEdgeKinds.implication
      if (e.kind === 'refuted') return showEdgeKinds.refuted
      return true
    }),
  )

  const visibleTransitiveEdges = $derived(showTransitive ? trustPoset.transitiveEdges : [])

  const selectedTransitiveEdges = $derived.by(() => {
    if (!selectedCheckerId) return []
    return trustPoset.transitiveEdges.filter(e => e.source === selectedCheckerId || e.target === selectedCheckerId)
  })

  // Clip ray from capsule center to rounded-pill boundary so arrowheads land cleanly at edges
  function pillAnchor(cx: number, cy: number, w: number, h: number, ux: number, uy: number, pad: number) {
    const hw = w / 2 + pad
    const hh = h / 2 + pad
    const tx = Math.abs(ux) > 1e-6 ? hw / Math.abs(ux) : 1e9
    const ty = Math.abs(uy) > 1e-6 ? hh / Math.abs(uy) : 1e9
    const t = Math.min(tx, ty)
    return { x: cx + ux * t, y: cy + uy * t }
  }

  function trustEdgePath(e: TrustEdgeIn): string {
    const a = trustPosById.get(e.source)
    const b = trustPosById.get(e.target)
    if (!a || !b) return ''
    const dx = b.x - a.x
    const dy = b.y - a.y
    const dist = Math.hypot(dx, dy) || 1
    const ux = dx / dist
    const uy = dy / dist
    const p1 = pillAnchor(a.x, a.y, a.w, a.h, ux, uy, 2)
    const p2 = pillAnchor(b.x, b.y, b.w, b.h, -ux, -uy, 4)

    const sameCol = Math.abs(dx) < 8
    const rankGap = Math.abs(b.rank - a.rank)

    if (e.kind === 'transitive') {
      // Fan transitive arcs outward away from the spine based on lane & span
      const span = Math.min(130, 26 + rankGap * 11)
      const side =
        sameCol
          ? (a.x < 400 ? -1 : a.x > 720 ? 1 : a.rank % 2 === 0 ? -1 : 1)
          : (dx > 0 ? -1 : 1)
      const mx = (p1.x + p2.x) / 2 - uy * span * side
      const my = (p1.y + p2.y) / 2 + ux * span * side
      return `M ${p1.x.toFixed(1)} ${p1.y.toFixed(1)} Q ${mx.toFixed(1)} ${my.toFixed(1)} ${p2.x.toFixed(1)} ${p2.y.toFixed(1)}`
    }

    // Adjacent-rank vertical edges in the same column stay crisp straight lines
    if (sameCol && rankGap === 1) {
      return `M ${p1.x.toFixed(1)} ${p1.y.toFixed(1)} L ${p2.x.toFixed(1)} ${p2.y.toFixed(1)}`
    }

    // Same-rank horizontal encoded-relative edges (H_CLASSICAL -> Lean 4 + κ_ω, etc.) stay straight
    if (Math.abs(dy) < 4 && e.kind === 'encoded-relative') {
      return `M ${p1.x.toFixed(1)} ${p1.y.toFixed(1)} L ${p2.x.toFixed(1)} ${p2.y.toFixed(1)}`
    }

    let bend = 16
    if (e.kind === 'mutual') bend = -14
    else if (e.kind === 'refuted') bend = -18
    else if (e.kind === 'implication') {
      // Lean 4 (left) -> H_TG (center) bows gently left/up; Rocq 9 (right) -> H_TG bows gently right/up
      bend = dx > 0 ? -36 : 36
    } else if (e.kind === 'encoded' && rankGap >= 3 && Math.abs(dx) > 40) {
      // H_FULL -> Lean 4 / Rocq 9 arcs gracefully around intermediate spine tiers
      bend = dx < 0 ? 58 : -58
    } else if (e.kind === 'encoded' && Math.abs(dx) > 40) {
      // H_IMPRED -> Lean 4 / Rocq 9
      bend = dx < 0 ? 22 : -22
    }

    const mx = (p1.x + p2.x) / 2 - uy * bend
    const my = (p1.y + p2.y) / 2 + ux * bend
    return `M ${p1.x.toFixed(1)} ${p1.y.toFixed(1)} Q ${mx.toFixed(1)} ${my.toFixed(1)} ${p2.x.toFixed(1)} ${p2.y.toFixed(1)}`
  }

  function trustNodeColor(kind: TrustNodeIn['kind']): string {
    if (kind === 'anchor') return 'var(--accent-2)'
    if (kind === 'axiom-anchor') return '#8b5cf6'
    if (kind === 'sound-relative') return '#0ea5e9'
    if (kind === 'refuted') return 'var(--err)'
    return 'var(--ok)'
  }

  function trustEdgeColor(kind: TrustEdgeKind | string): string {
    if (kind === 'encoded' || kind === 'mutual' || kind === 'proved_by' || kind === 'proved' || kind === 'reduces')
      return 'var(--ok)'
    if (kind === 'encoded-relative') return '#0ea5e9'
    if (kind === 'implication' || kind === 'implies' || kind === 'open') return '#f59e0b'
    if (kind === 'transitive') return '#94a3b8'
    if (kind === 'refuted') return 'var(--err)'
    return 'var(--accent-2)'
  }

  function edgeKindBadge(e: EdgeData): { text: string; color: string } {
    if (e.statusTag === 'refuted') return { text: 'REFUTED', color: 'var(--err)' }
    if (e.kind === 'implies' || e.relationKind === 'implication')
      return { text: 'IMPLICATION (UNENCODED)', color: '#f59e0b' }
    if (e.relationKind === 'encoded-relative')
      return { text: `ENCODED RELATIVE${e.axiom ? ` · mod ${e.axiom}` : ''}`, color: '#0ea5e9' }
    return { text: 'ENCODED PROOF', color: 'var(--ok)' }
  }

  function edgeStatusColor(tag: string) {
    return trustEdgeColor(tag)
  }

  // ── View 3: Category of Disp (2-Category Graph + Commutative Squares + Matrix) ─
  interface CatObject {
    id: string
    kind: string
    stratum: number
    file: string
    equivClass: string | null
    degree: number
    inCore: boolean
  }
  interface CatHomBundle {
    id: string
    dom: string
    cod: string
    kind: 'equiv' | 'opt' | 'functor' | 'fn'
    count: number
    label: string
    morphisms: { name: string; file: string; typeSig: string }[]
    twoCellIds: string[]
  }
  interface CatTwoCell {
    id: string
    name: string
    category: string
    dom: string
    cod: string
    trust: 'PROVED' | 'TESTED'
    speedup: string
    witness: string
    file: string
    square: { tl: string; tr: string; bl: string; br: string; top: string; bot: string; left: string; right: string }
    specCode: string
    optCode: string
  }
  const cData = categoryData as unknown as {
    stats: {
      filesParsed: number
      totalObjects: number
      coreObjects: number
      totalMorphisms: number
      homBundles: number
      optRewrites: number
      optProofs: number
      eqProofs: number
      twoCells: number
    }
    objects: CatObject[]
    homBundles: CatHomBundle[]
    twoCells: CatTwoCell[]
  }
  const twoCellById = new Map(cData.twoCells.map(t => [t.id, t]))

  let catSubView = $state<'graph' | 'matrix'>('graph')
  let catFilters = $state<Record<'equiv' | 'opt' | 'functor' | 'fn', boolean>>({
    equiv: true,
    opt: true,
    functor: true,
    fn: false,
  })
  let catCoreOnly = $state(true)
  let catHideTree = $state(true)
  let selectedBundleId = $state<string | null>('hom:Nat:U64:equiv')
  let selectedTwoCellId = $state<string>('tc:nat-u64')
  let selectedObjId = $state<string | null>(null)

  function toggleCatFilter(k: 'equiv' | 'opt' | 'functor' | 'fn') {
    catFilters = { ...catFilters, [k]: !catFilters[k] }
  }

  // Pan & zoom state for 2-Category canvas
  let catTx = $state(0)
  let catTy = $state(0)
  let catSc = $state(1)
  let catDragging = $state(false)
  let catDragStart = { x: 0, y: 0 }

  function onCatDown(ev: PointerEvent) {
    if ((ev.target as Element).closest('[data-hit]')) return
    catDragging = true
    catDragStart = { x: ev.clientX - catTx, y: ev.clientY - catTy }
    ;(ev.currentTarget as Element).setPointerCapture(ev.pointerId)
  }
  function onCatMove(ev: PointerEvent) {
    if (!catDragging) return
    catTx = ev.clientX - catDragStart.x
    catTy = ev.clientY - catDragStart.y
  }
  function onCatUp() {
    catDragging = false
  }
  function onCatWheel(ev: WheelEvent) {
    ev.preventDefault()
    const svg = ev.currentTarget as SVGSVGElement
    const rect = svg.getBoundingClientRect()
    const mx = ((ev.clientX - rect.left) / rect.width) * catLayout.width
    const my = ((ev.clientY - rect.top) / rect.height) * catLayout.height
    const factor = ev.deltaY < 0 ? 1.12 : 0.89
    const next = Math.max(0.55, Math.min(2.6, catSc * factor))
    catTx = mx - (mx - catTx) * (next / catSc)
    catTy = my - (my - catTy) * (next / catSc)
    catSc = next
  }
  function zoomCat(factor: number) {
    const next = Math.max(0.55, Math.min(2.6, catSc * factor))
    const cx = catLayout.width / 2
    const cy = catLayout.height / 2
    catTx = cx - (cx - catTx) * (next / catSc)
    catTy = cy - (cy - catTy) * (next / catSc)
    catSc = next
  }
  function resetCatView() {
    catTx = 0
    catTy = 0
    catSc = 1
  }

  // Filtered 2-Category subgraph — dynamically reflows via `layoutTwoCategory`!
  const visibleCatBundles = $derived.by(() => {
    const allowedObjs = new Set(
      cData.objects
        .filter(o => (!catCoreOnly || o.inCore) && !(catHideTree && o.id === 'Tree'))
        .map(o => o.id),
    )
    return cData.homBundles.filter(
      b => catFilters[b.kind] && allowedObjs.has(b.dom) && allowedObjs.has(b.cod),
    )
  })

  const visibleCatObjects = $derived.by(() => {
    const touched = new Set<string>()
    for (const b of visibleCatBundles) {
      touched.add(b.dom)
      touched.add(b.cod)
    }
    return cData.objects.filter(
      o => (!catCoreOnly || o.inCore) && !(catHideTree && o.id === 'Tree') && (touched.has(o.id) || (catCoreOnly && o.degree >= 20)),
    )
  })

  const catLayout = $derived(layoutTwoCategory(visibleCatObjects, visibleCatBundles))
  const catPosById = $derived(new Map(catLayout.nodes.map(n => [n.id, n])))

  function catKindColor(k: 'equiv' | 'opt' | 'functor' | 'fn'): string {
    if (k === 'equiv') return 'var(--accent-2)'
    if (k === 'opt') return 'var(--ok)'
    if (k === 'functor') return 'var(--warn)'
    return 'var(--fg-muted)'
  }

  function catObjColor(kind: string): string {
    if (kind === 'repr') return 'var(--accent-2)'
    if (kind === 'functor') return 'var(--warn)'
    if (kind === 'effect' || kind === 'machine') return 'var(--ok)'
    return 'var(--fg)'
  }

  function catEdgeGeom(b: CatHomBundle): { d: string; lx: number; ly: number } | null {
    const s = catPosById.get(b.dom)
    const t = catPosById.get(b.cod)
    if (!s || !t) return null
    if (b.dom === b.cod) {
      // Self-loop above object (e.g., Nat.opt, List.opt)
      const top = s.y - s.r
      const d = `M ${(s.x - 9).toFixed(1)} ${(top - 1).toFixed(1)} C ${(s.x - 36).toFixed(1)} ${(top - 46).toFixed(1)}, ${(s.x + 36).toFixed(1)} ${(top - 46).toFixed(1)}, ${(s.x + 9).toFixed(1)} ${(top - 3).toFixed(1)}`
      return { d, lx: s.x, ly: top - 38 }
    }
    const dx = t.x - s.x
    const dy = t.y - s.y
    const dist = Math.hypot(dx, dy) || 1
    const ux = dx / dist
    const uy = dy / dist
    const x1 = s.x + ux * (s.r + 3)
    const y1 = s.y + uy * (s.r + 3)
    const x2 = t.x - ux * (t.r + 5)
    const y2 = t.y - uy * (t.r + 5)
    const bend = catLayout.edgeBends.get(b.id) ?? 16
    const mx = (x1 + x2) / 2 - uy * bend
    const my = (y1 + y2) / 2 + ux * bend
    return {
      d: `M ${x1.toFixed(1)} ${y1.toFixed(1)} Q ${mx.toFixed(1)} ${my.toFixed(1)} ${x2.toFixed(1)} ${y2.toFixed(1)}`,
      lx: mx,
      ly: my - 5,
    }
  }

  function selectBundle(b: CatHomBundle) {
    selectedBundleId = b.id
    selectedObjId = null
    if (b.twoCellIds.length > 0) selectedTwoCellId = b.twoCellIds[0]!
  }

  function selectTwoCell(tc: CatTwoCell) {
    selectedTwoCellId = tc.id
    const match = cData.homBundles.find(b => b.twoCellIds.includes(tc.id))
    if (match) selectedBundleId = match.id
  }

  const activeBundle = $derived(
    (selectedBundleId ? cData.homBundles.find(b => b.id === selectedBundleId) : null) ??
      visibleCatBundles[0] ??
      cData.homBundles[0] ??
      null,
  )
  const activeTwoCell = $derived(
    twoCellById.get(selectedTwoCellId) ??
      (activeBundle?.twoCellIds[0] ? twoCellById.get(activeBundle.twoCellIds[0]) : null) ??
      cData.twoCells[0]!,
  )

  // Hom-Set Matrix (View C): compact Domain × Codomain grid over active objects
  const matrixObjects = $derived.by(() => {
    const pool = cData.objects.filter(o => o.inCore && !(catHideTree && o.id === 'Tree'))
    return pool.slice(0, 12)
  })
  const matrixCellMap = $derived.by(() => {
    const map = new Map<string, { count: number; bundles: CatHomBundle[]; hasEquiv: boolean; hasOpt: boolean }>()
    for (const b of cData.homBundles) {
      const k = `${b.dom}->${b.cod}`
      let cur = map.get(k)
      if (!cur) {
        cur = { count: 0, bundles: [], hasEquiv: false, hasOpt: false }
        map.set(k, cur)
      }
      cur.count += b.count
      cur.bundles.push(b)
      if (b.kind === 'equiv') cur.hasEquiv = true
      if (b.kind === 'opt' || b.twoCellIds.length > 0) cur.hasOpt = true
    }
    return map
  })
  let selectedMatrixKey = $state<string>('List->List')
  const selectedMatrixCell = $derived(matrixCellMap.get(selectedMatrixKey) ?? null)

  // Interactive Flywheel break-even slider
  let callsExp = $state(2.0)
  const callsN = $derived(Math.round(Math.pow(10, callsExp)))
  const breakEvenTiers = $derived.by(() => {
    const hydrateMs = Math.round(gData.benchmarks?.unisonCheckedNat?.hydrateMs ?? 34)
    const raw = [
      { name: 'Pure Cold Disp (0s opt)', setupMs: 0, runMs: 52.0, col: 'var(--fg-faint)' },
      { name: 'GraphStore Snapshot (.dag.gz)', setupMs: hydrateMs, runMs: 0.5, col: 'var(--accent-2)' },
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
    content="Multi-Domain Fixed-Box Dominated Hypervolume (HV_d^(1/d)) scorecard and 2D/3D per-language Pareto frontiers across numeric, web, dynamic/parsing, startup, and formal verification domains."
  />
</svelte:head>

<div class="status-shell">
  <!-- Quiet inline view switcher (no heavy header bar, strictly zero pills) -->
  <nav class="view-tabs" aria-label="Status sections">
    <button type="button" class="vtab" class:active={activeView === 'capabilities'} onclick={() => (activeView = 'capabilities')}>
      <span class="vnum">01</span>Capabilities &amp; Pareto
    </button>
    <button type="button" class="vtab" class:active={activeView === 'checkers'} onclick={() => (activeView = 'checkers')}>
      <span class="vnum">02</span>Trust Poset
      <span class="vcnt">{checkerNodes.length}</span>
    </button>
    <button type="button" class="vtab" class:active={activeView === 'codebase'} onclick={() => (activeView = 'codebase')}>
      <span class="vnum">03</span>Category &amp; Optimizations
      <span class="vcnt">{cData.stats.totalObjects}</span>
    </button>
  </nav>

  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  <!-- VIEW 01: MULTI-DOMAIN DOMINATED HYPERVOLUME & 2D/3D PARETO FRONTIERS    -->
  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  {#if activeView === 'capabilities'}
    <section class="view-body">
      <!-- Live 4-column headline scorecard -->
      <div class="kpi-strip">
        <div class="kpi">
          <div class="kpi-k">Exec HV Leader (D1–D4)</div>
          <div class="kpi-v">{execLeader ? fmtHv(effExec(execLeader)) : '—'}</div>
          <div class="kpi-sub">
            {execLeader ? `${execLeader.label} · T${execLeader.tier} · ${execLeader.execDomsCount}/4 doms` : 'no match under filters'}
          </div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Disp (today) · Exec HV</div>
          <div class="kpi-v ok">{dispTodayRow ? fmtHv(effExec(dispTodayRow)) : '—'}</div>
          <div class="kpi-sub">
            D1 {fmtHv(dispTodayRow?.d1?.hv ?? null)} · D3 {fmtHv(dispTodayRow?.d3?.hv ?? null)} · D4 {fmtHv(dispTodayRow?.d4?.hv ?? null)} · D5 {dispD5Pilot.length}/{dispD5Pilot.length} pilot
          </div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Disp (ideal) · Univ HV</div>
          <div class="kpi-v info">{dispIdealRow ? fmtHv(effUniv(dispIdealRow)) : '—'}</div>
          <div class="kpi-sub">
            Exec {dispIdealRow ? fmtHv(effExec(dispIdealRow)) : '—'} · D5 {fmtHv(dispIdealRow?.d5.hv ?? null)} · 471 LOC TCB
          </div>
        </div>
        <div class="kpi">
          <div class="kpi-k">Active Benchmark Domains</div>
          <div class="kpi-v">5 / 6</div>
          <div class="kpi-sub">D1–D5 live · D6 change locality deferred</div>
        </div>
      </div>

      <!-- Principled Metric Header & Assurance Filters -->
      <div class="hv-bar">
        <div class="hv-top">
          <div>
            <span class="kicker">FIXED-BOX DOMINATED HYPERVOLUME (HV_d^(1/d) · STRICTLY PARETO-COMPLIANT &amp; IIA)</span>
            <div class="formula mono">
              Score = 100 · HV<sub>d</sub>(P<sub>L</sub>)<sup>1/d</sup>
              <span class="muted"> · equivalent hypercube side length across fixed per-task log bounds · multi-point intra-language frontiers</span>
            </div>
          </div>
          <div class="tier-row">
            <span class="kicker">ASSURANCE FLOOR:</span>
            {#each TIERS as t}
              <button
                type="button"
                class="sw-btn"
                class:active={minTier === t.level}
                onclick={() => (minTier = t.level)}
              >{t.label}</button>
            {/each}
          </div>
        </div>
        <div class="hv-checks">
          <button type="button" class="sq-toggle" class:on={showIdeal} onclick={() => (showIdeal = !showIdeal)}>
            <span class="sq">{showIdeal ? '✓' : ''}</span>
            Show Disp (ideal)
          </button>
          <button type="button" class="sq-toggle" class:on={strictSafe} onclick={() => (strictSafe = !strictSafe)}>
            <span class="sq">{strictSafe ? '✓' : ''}</span>
            Strict safe / no-FFI in D3 (audits Rust, Go, Crystal)
          </button>
          <button type="button" class="sq-toggle" class:on={covMin3} onclick={() => (covMin3 = !covMin3)}>
            <span class="sq">{covMin3 ? '✓' : ''}</span>
            ≥3/4 exec domains only
          </button>
          <span class="mono muted deferred-note">D6 Change Locality: deferred (zero synthetic numbers)</span>
        </div>
      </div>

      <!-- Frontier Studio Toolbar: 2D Multi-Curve Front-and-Center + Optional Full 3D Cube -->
      <div class="plot-toolbar">
        <div class="sw-group">
          <span class="kicker">VIEW:</span>
          <button type="button" class="sw-btn" class:active={chartDim === '2d'} onclick={() => (chartDim = '2d')}>2D Frontier</button>
          <button type="button" class="sw-btn" class:active={chartDim === '3d'} onclick={() => (chartDim = '3d')}>Full 3D Pareto</button>
        </div>

        {#if chartDim === '2d'}
          <div class="sw-group">
            <span class="kicker">FRONTIER:</span>
            <button type="button" class="sw-btn" class:active={frontier2d === 'd1-ss'} onclick={() => (frontier2d = 'd1-ss')}>D1 Speed × Size</button>
            <button type="button" class="sw-btn" class:active={frontier2d === 'd1-sm'} onclick={() => (frontier2d = 'd1-sm')}>D1 Speed × RAM</button>
            <button type="button" class="sw-btn" class:active={frontier2d === 'd2-web'} onclick={() => (frontier2d = 'd2-web')}>D2 Web RPS × Tail</button>
            <button type="button" class="sw-btn" class:active={frontier2d === 'd5-ver'} onclick={() => (frontier2d = 'd5-ver')}>D5 Tier-4 Trust</button>
          </div>
          <button type="button" class="sq-toggle" class:on={showTopOnly} onclick={() => (showTopOnly = !showTopOnly)}>
            <span class="sq">{showTopOnly ? '✓' : ''}</span>
            Key languages only
          </button>
        {:else}
          <div class="sw-group">
            <span class="kicker">CAMERA (D1 CLBG 3D):</span>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(-0.62, 0.46)}>Iso</button>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(0, 0.05)}>Front (Speed×Size)</button>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(-1.55, 0.05)}>Side (Speed×RAM)</button>
            <button type="button" class="sw-btn" onclick={() => setCamera3d(-0.78, 1.22)}>Top (RAM×Size)</button>
          </div>
        {/if}
      </div>

      <!-- Main Studio Grid: 2D/3D Frontier Plot + Live Ranked Hypervolume Sidebar -->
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
            <div class="plot-subhead mono muted">{f2Meta.title}</div>
            <svg class="plot-svg" viewBox={`0 0 ${W2} ${H2}`} role="img" aria-label={f2Meta.title}>
              <!-- Gridlines -->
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

              <!-- Axis captions -->
              <text x={W2 / 2} y={H2 - 6} text-anchor="middle" class="ax-title">{f2Meta.xLabel}</text>
              <text x={14} y={H2 / 2} transform={`rotate(-90 14 ${H2 / 2})`} text-anchor="middle" class="ax-title">{f2Meta.yLabel}</text>
              <text x={PAD2.l + 6} y={PAD2.t + 12} class="ax-ideal">{f2Meta.idealText}</text>

              <!-- On D5 chart, show Disp (today)'s verified 471-LOC TCB column honestly (pilot, 12k suite unmeasured) -->
              {#if frontier2d === 'd5-ver' && dispTodayRow?.d5.tcbLoc}
                {@const xDisp = sx2(dispTodayRow.d5.tcbLoc)}
                <line x1={xDisp} y1={PAD2.t + 18} x2={xDisp} y2={H2 - PAD2.b} stroke="var(--ok)" stroke-width="1.4" stroke-dasharray="4 3" opacity="0.7" />
                <text x={xDisp + 6} y={H2 - PAD2.b - 10} class="ax-ideal">Disp (today): 471 LOC TCB · {dispD5Pilot.length}/{dispD5Pilot.length} pilot (12k Vericoding unmeasured)</text>
              {/if}

              <!-- Per-language multi-point Pareto curves -->
              {#each curves2d as c (c.lang.id)}
                {@const col = familyColor(c.lang.family)}
                {@const isPin = pinnedLang?.id === c.lang.id}
                {@const isHov = hoveredLang?.id === c.lang.id}
                {@const active = isPin || isHov}
                {@const opacity = active ? 1 : c.lang.isDisp ? 0.95 : c.isKey ? 0.62 : 0.25}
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
            <!-- Interactive Full 3D Orbiting Pareto Cube (D1 CLBG) -->
            <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
            <svg
              class="plot-svg plot-3d"
              class:grabbing={dragging3d}
              viewBox="0 0 660 390"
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
              <text x={projectedCube.axSize.x} y={projectedCube.axSize.y} text-anchor="middle" class="ax-title">GZIPPED CODE SIZE (B) →</text>
              <text x={projectedCube.axMem.x} y={projectedCube.axMem.y} text-anchor="middle" class="ax-title">WORKING-SET RAM (MB) →</text>
              <text x={projectedCube.axSpeed.x} y={projectedCube.axSpeed.y} text-anchor="middle" class="ax-title">↑ SPEED (FASTER)</text>
              <circle cx={projectedCube.bestCorner.x} cy={projectedCube.bestCorner.y} r="4" fill="none" stroke="var(--ok)" stroke-width="1.5" />
              <text x={projectedCube.bestCorner.x + 7} y={projectedCube.bestCorner.y + 3} class="ax-ideal">IDEAL (FAST·LEAN·TINY)</text>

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
              <text x="12" y="382" class="ax-tick">drag to rotate 3D Pareto cube · click any language point to pin</text>
            </svg>
          {/if}

          <!-- Pinned vs Hovered Comparison Inspector -->
          {#if pinnedLang && hoveredLang}
            {@const pExec = effExec(pinnedLang)}
            {@const hExec = effExec(hoveredLang)}
            {@const dExec = pExec != null && hExec != null ? pExec - hExec : null}
            <div class="compare-strip">
              <div>
                <span class="kicker">PINNED · T{pinnedLang.tier}</span>
                <strong class="mono">{pinnedLang.label}</strong>
                <div class="cmp-sub mono">
                  Exec {fmtHv(pExec)} · D1 {fmtHv(pinnedLang.d1?.hv ?? null)} · D2 {fmtHv(pinnedLang.d2?.hv ?? null)} · D3 {fmtHv(effD3(pinnedLang)?.hv ?? null)} · D4 {fmtHv(pinnedLang.d4?.hv ?? null)}
                </div>
                <div class="cmp-note">{pinnedLang.tierNote}</div>
              </div>
              <div>
                <span class="kicker">HOVERED · T{hoveredLang.tier}</span>
                <strong class="mono">{hoveredLang.label}</strong>
                <div class="cmp-sub mono">
                  Exec {fmtHv(hExec)} · D1 {fmtHv(hoveredLang.d1?.hv ?? null)} · D2 {fmtHv(hoveredLang.d2?.hv ?? null)} · D3 {fmtHv(effD3(hoveredLang)?.hv ?? null)} · D4 {fmtHv(hoveredLang.d4?.hv ?? null)}
                </div>
                <div class="cmp-note">{hoveredLang.tierNote}</div>
              </div>
              <div>
                <span class="kicker">PINNED VS HOVERED</span>
                <strong class="mono" class:ok={dExec != null && dExec >= 0} class:warn={dExec != null && dExec < 0}>
                  {dExec == null ? 'Disjoint domains' : `${dExec >= 0 ? '+' : ''}${dExec.toFixed(1)} pts Exec HV`}
                </strong>
                <div class="cmp-sub mono">
                  Tier T{pinnedLang.tier} vs T{hoveredLang.tier} ·
                  D5 {pinnedLang.d5.hv != null ? `${pinnedLang.d5.hv.toFixed(1)}` : pinnedLang.d5.pilotPassed ? `${pinnedLang.d5.pilotPassed}/${pinnedLang.d5.pilotTotal} pilot` : '—'}
                  vs {hoveredLang.d5.hv != null ? `${hoveredLang.d5.hv.toFixed(1)}` : hoveredLang.d5.pilotPassed ? `${hoveredLang.d5.pilotPassed}/${hoveredLang.d5.pilotTotal} pilot` : '—'}
                </div>
              </div>
            </div>
          {/if}
        </div>

        <!-- Live Ranked Hypervolume Sidebar -->
        <aside class="rank-panel">
          <div class="rank-tabs">
            {#each [['exec', 'Exec'], ['univ', 'Univ'], ['d1', 'D1'], ['d2', 'D2'], ['d3', 'D3'], ['d4', 'D4'], ['d5', 'D5']] as [col, lbl]}
              <button
                type="button"
                class="rtab mono"
                class:active={sortCol === col}
                onclick={() => setSort(col as SortCol)}
              >{lbl}</button>
            {/each}
          </div>
          <div class="rank-head">
            <span>#</span>
            <span>Language</span>
            <span class="r">HV</span>
          </div>
          <div class="rank-list">
            {#each (belowFoldReady ? rankedLangs : rankedLangs.slice(0, 10)) as l, idx (l.id)}
              {@const val = metricVal(l, sortCol === 'label' ? 'exec' : sortCol)}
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
                  <span class="tmark" class:t4={l.tier === 4}>T{l.tier}</span>
                </span>
                <span class="mono r" class:ok={l.isDisp}>
                  {val != null ? val.toFixed(1) : sortCol === 'd5' && l.d5.pilotPassed ? `${l.d5.pilotPassed}/${l.d5.pilotTotal}p` : '—'}
                </span>
                {#if val != null && val > 0}
                  <span class="rank-bar" style={`width:${Math.min(100, val)}%;background:${familyColor(l.family)}`}></span>
                {/if}
              </button>
            {/each}
          </div>
        </aside>
      </div>

      <!-- Full 5-Domain Dominated Hypervolume Heatmap Matrix (+ Domain 6 Deferred) -->
      {#if belowFoldReady}
      <div class="sec-block">
        <div class="sec-head">
          <span>5-DOMAIN DOMINATED HYPERVOLUME MATRIX · HV<sub>d</sub><sup>1/d</sup> (CLICK HEADER TO SORT)</span>
          <span class="mono muted">{rankedLangs.length} languages · D6 Change Locality deferred</span>
        </div>
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th onclick={() => setSort('label')}>Language</th>
                <th>Tier</th>
                <th class="r" title="CLBG 10 numeric tasks: Time × Working-Set RAM (+16MB) × Gzipped Size" onclick={() => setSort('d1')}>D1 Num</th>
                <th class="r" title="TechEmpower R23 realistic: JSON + Fortune + DB (Throughput × Avg × Max Tail)" onclick={() => setSort('d2')}>D2 Web</th>
                <th class="r" title="PLB 2025: LRU + MerkleTrees + Coroutines + JSON-Serde (safe/no-FFI audited)" onclick={() => setSort('d3')}>D3 Dyn</th>
                <th class="r" title="PLB 2025 helloworld: pure Cold Startup × Min RSS RAM" onclick={() => setSort('d4')}>D4 Start</th>
                <th class="r" title="Vericoding 2025 + TCB LOC + Verified Native Speed (T0–T3 = 0%)" onclick={() => setSort('d5')}>D5 Ver</th>
                <th class="r deferred-th" title="Deferred: cross-language refactoring / representation-swap locality corpus">D6 Chg</th>
                <th class="r" onclick={() => setSort('exec')}>Exec HV</th>
                <th class="r" onclick={() => setSort('univ')}>Univ HV</th>
                <th class="r">Cov</th>
              </tr>
            </thead>
            <tbody>
              {#each rankedLangs as l (l.id)}
                {@const d3 = effD3(l)}
                {@const ex = effExec(l)}
                {@const un = effUniv(l)}
                <tr
                  class:disp-row={l.isDisp}
                  class:ideal-row={l.isIdeal}
                  class:sel-row={pinnedLang?.id === l.id}
                  onmouseenter={() => (hoveredLangId = l.id)}
                  onclick={() => (pinnedLangId = l.id)}
                >
                  <td>
                    <i class="fam-sq" style={`background:${familyColor(l.family)}`}></i>
                    <span class="mono" class:disp-bold={l.isDisp}>{l.label}</span>
                  </td>
                  <td class="mono"><span class="tmark" class:t4={l.tier === 4}>T{l.tier}</span></td>
                  <td class="r mono" data-heat={heatLevel(l.d1?.hv ?? null)}>{fmtHv(l.d1?.hv ?? null)}</td>
                  <td class="r mono" data-heat={heatLevel(l.d2?.hv ?? null)}>{fmtHv(l.d2?.hv ?? null)}</td>
                  <td class="r mono" data-heat={heatLevel(d3?.hv ?? null)}>
                    {fmtHv(d3?.hv ?? null)}{#if d3?.unsafePresent}<span class="audit-star" title={strictSafe ? 'Unsafe/FFI entries excluded' : 'Includes unsafe or C-FFI entry; toggle Strict safe to audit'}>*</span>{/if}
                  </td>
                  <td class="r mono" data-heat={heatLevel(l.d4?.hv ?? null)}>{fmtHv(l.d4?.hv ?? null)}</td>
                  <td class="r mono" data-heat={heatLevel(l.d5.hv)}>
                    {#if l.d5.hv != null}
                      {l.d5.hv.toFixed(1)}
                    {:else if l.d5.pilotPassed != null}
                      <span class="ok" title={l.d5.src}>{l.d5.pilotPassed}/{l.d5.pilotTotal} pilot</span>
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
          <strong>Scale &amp; honesty note:</strong> Every domain reports equivalent hypercube side length <code>HV<sub>d</sub><sup>1/d</sup> ∈ [0, 100]</code>
          (strictly monotonic in <code>HV<sub>d</sub></code>, preserving Pareto compliance and IIA across 2D and 3D domains).
          <code>—</code> = unmeasured in that external dataset (excluded from <strong>Exec HV</strong>, shown in <strong>Cov</strong>);
          <code>0.0</code> in D5 = structurally no machine-checked functional spec verifier.
          <strong>Disp (today)</strong> shows its <code>{dispD5Pilot.length}/{dispD5Pilot.length} pilot</code> separately from Vericoding's 12,504-spec automated benchmark rather than conflating the two.
          <strong>Domain 6 (Change &amp; Refactoring Locality)</strong> is explicitly deferred until a cross-language representation-swap corpus exists.
        </div>
      </div>

      <!-- Disp Live-Measured Suites (D3 Pilot · D5 Proofs · D1 CLBG) -->
      <div class="sec-block">
        <div class="sec-head">
          <div class="pilot-tabs">
            <span class="kicker" style="margin-right:0.4rem">DISP LIVE SUITES:</span>
            <button type="button" class="sw-btn" class:active={dispPilotTab === 'd3'} onclick={() => (dispPilotTab = 'd3')}>
              D3 Dynamic Pilot ({dispD3Detail.length}/4)
            </button>
            <button type="button" class="sw-btn" class:active={dispPilotTab === 'd5'} onclick={() => (dispPilotTab = 'd5')}>
              D5 Verified Pilot ({dispD5Pilot.length}/{dispD5Pilot.length})
            </button>
            <button type="button" class="sw-btn" class:active={dispPilotTab === 'd1'} onclick={() => (dispPilotTab = 'd1')}>
              D1 CLBG Suite ({dispClbgDetail.length}/10)
            </button>
          </div>
          <span class="mono muted">
            {#if dispPilotTab === 'd3'}
              3-way parity: Cranelift JIT ↔ V8 Wasm ↔ JS oracle · zero C-FFI
            {:else if dispPilotTab === 'd5'}
              all {dispD5Pilot.length} theorems checked by 471-LOC Lean/Rocq-proved core/kernel.disp
            {:else}
              3-way parity: Graded ↔ Cranelift JIT ↔ V8 Wasm SIMD
            {/if}
          </span>
        </div>

        {#if dispPilotTab === 'd3'}
          <div class="tbl-wrap">
            <table class="data-tbl">
              <thead>
                <tr>
                  <th>Benchmark</th>
                  <th>Core Spec</th>
                  <th class="r">Spec Gz</th>
                  <th class="r">JS Ref (ms)</th>
                  <th class="r">Cranelift (ms)</th>
                  <th class="r">V8 Wasm (ms)</th>
                  <th class="r">.wasm B</th>
                  <th class="r">vs JS</th>
                  <th class="r">PLB Cal (ms)</th>
                  <th class="r">Parity</th>
                </tr>
              </thead>
              <tbody>
                {#each dispD3Detail as r (r.key)}
                  <tr>
                    <td class="mono">{r.name} <span class="muted">({r.params})</span></td>
                    <td class="mono muted">{r.dispSpecFile}</td>
                    <td class="r mono">{r.dispSpecGzBytes} B</td>
                    <td class="r mono muted">{r.jsRefMs.toFixed(2)}</td>
                    <td class="r mono ok">{r.craneliftMs.toFixed(2)}</td>
                    <td class="r mono">{r.v8WasmMs.toFixed(2)}</td>
                    <td class="r mono muted">{r.wasmBytes.toLocaleString()} B</td>
                    <td class="r mono ok">{r.speedupVsJs.toFixed(2)}×</td>
                    <td class="r mono">{r.calibratedPlbMs.toFixed(1)}</td>
                    <td class="r mono ok">{r.verified ? '3-WAY ✓' : 'FAIL'}</td>
                  </tr>
                {/each}
              </tbody>
            </table>
          </div>
        {:else if dispPilotTab === 'd5'}
          <div class="tbl-wrap">
            <table class="data-tbl">
              <thead>
                <tr>
                  <th>#</th>
                  <th>Certificate</th>
                  <th>Category</th>
                  <th>Universally Quantified Specification</th>
                  <th class="r">Kernel</th>
                </tr>
              </thead>
              <tbody>
                {#each dispD5Pilot as t (t.id)}
                  <tr>
                    <td class="mono muted">{t.id}</td>
                    <td class="mono">{t.name}</td>
                    <td class="muted">{t.category}</td>
                    <td class="mono">{t.statement}</td>
                    <td class="r mono ok">PROVED ✓</td>
                  </tr>
                {/each}
              </tbody>
            </table>
          </div>
        {:else}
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
                {#each dispClbgDetail as r (r.key)}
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
        {/if}

        <details class="method-note">
          <summary>Methodology, Primary Sources &amp; Calibration Notes</summary>
          <p>
            <strong>Metric:</strong> Each domain computes exact fixed-box <em>Dominated Hypervolume</em>
            <code>HV<sub>d</sub></code> over a language's multi-submission Pareto frontier and reports its
            <code>d</code>-th root <code>100 · HV<sub>d</sub><sup>1/d</sup></code> (equivalent hypercube side length).
            Hypervolume is the unique indicator proved strictly Pareto-compliant
            (<a href="https://inria.hal.science/inria-00638989/document#page=3" target="_blank" rel="noreferrer">Auger et al., TCS 2012</a>),
            and fixing per-task log reference boxes guarantees Independence of Irrelevant Alternatives (adding or removing Disp never shifts another language's score).
          </p>
          <p>
            <strong>External corpora:</strong>
            <strong>D1</strong> parses all passing multi-submission runs in Debian Salsa CLBG
            <a href="https://salsa.debian.org/benchmarksgame-team/benchmarksgame/-/raw/master/public/data/data.csv" target="_blank" rel="noreferrer"><code>data.csv</code></a>
            (10 tasks, +16 MB working-set floor to separate memory scaling from cold process overhead).
            <strong>D2</strong> parses official <a href="https://www.techempower.com/benchmarks/results/round23/ph.json" target="_blank" rel="noreferrer">TechEmpower Round 23 <code>ph.json</code></a>
            filtered strictly to <code>approach == "realistic"</code> across <code>json</code>, <code>fortune</code>, and <code>db</code>.
            <strong>D3 &amp; D4</strong> parse live <a href="https://programming-language-benchmarks.vercel.app/problem/lru" target="_blank" rel="noreferrer">Programming Language Benchmarks 2025</a>
            tables (<code>lru</code>, <code>merkletrees</code>, <code>coro-prime-sieve</code>, <code>json-serde</code>, and pure <code>helloworld</code> startup × min RSS; incremental vs. release compile time is planned as a future D4 sub-axis).
            <strong>D5</strong> uses <a href="https://arxiv.org/pdf/2509.22908#page=9" target="_blank" rel="noreferrer">Vericoding (arXiv:2509.22908 Table 3, 12,504 specs)</a>
            paired with audited TCB LOC and verified runtime speed.
            <strong>D6 (Change Locality)</strong> is explicitly deferred until a standardized cross-language refactoring corpus exists.
          </p>
          <p>
            <strong>Disp calibration &amp; honesty:</strong>
            Disp's D1 and D3 timings are calibrated onto external hardware via warmed same-machine <code>Disp / Node.js</code> ratios
            anchored to official Node.js timings in CLBG and PLB 2025 (note that Disp's <code>json-serde</code> pilot parses a 15 KiB integer-coordinate GeoJSON document vs. PLB's 2.2 MiB float <code>canada.json</code>).
            <strong>Disp (today)</strong> charges full combined spec + hand-authored Wasm-AST size on D1, leaves D2 as <code>N/A</code> (no HTTP server runtime yet), measures all {dispD3Detail.length}/4 D3 tasks live (<code>lru</code>, <code>merkletrees</code>, <code>coro-prime-sieve</code>, <code>json-serde</code>), and keeps its {dispD5Pilot.length}-task kernel proof pilot (<code>lib/bench/verify_pilot.disp</code>) distinct from Vericoding's 12,504-spec automated suite.
            <strong>Disp (ideal)</strong> models clean Disp specs auto-synthesizing verified native/SIMD frontiers across the measured domains.
          </p>
        </details>
      </div>
      {/if}
    </section>

  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  <!-- VIEW 02: TRUST POSET (POWER HIERARCHY · ENCODED vs IMPLICATION)         -->
  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  {:else if activeView === 'checkers'}
    <section class="view-body">
      <div class="plot-toolbar" style="margin-bottom:0.75rem">
        <div class="sw-group">
          <span class="kicker">VIEW:</span>
          <button
            type="button"
            class="sw-btn"
            class:active={trustSubView === 'tower'}
            data-testid="trust-view-tower"
            onclick={() => (trustSubView = 'tower')}
          >
            Power Tower &amp; Bounds
          </button>
          <button
            type="button"
            class="sw-btn"
            class:active={trustSubView === 'graph'}
            data-testid="trust-view-graph"
            onclick={() => (trustSubView = 'graph')}
          >
            Full Poset Graph ({checkerNodes.length})
          </button>
        </div>
        <span class="mono muted" style="font-size:0.72rem">
          {soundCheckers.length} kernels · {bareAnchorCheckers.length}+{axiomAnchorCheckers.length} anchors · {rejectedCheckers.length} refuted
        </span>
      </div>

      {#if trustSubView === 'tower'}
        <PowerTower
          {checkerNodes}
          {nodeById}
          bind:selectedCheckerId
          kernelHash={gData.kernelHash}
          acyclic={gData.audit.acyclic}
        />
      {:else}
      <div class="poset-stage">
        <div class="poset-topbar">
          <div class="poset-stats mono">
            <span>↑ STRONGER PROOF POWER</span>
            <span>·</span>
            <span class={gData.audit.acyclic ? 'ok' : 'err'}>
              {gData.audit.acyclic ? 'ACYCLIC' : 'CYCLE'}
            </span>
            <span>·</span>
            <span>{soundCheckers.length} KERNELS · {bareAnchorCheckers.length}+{axiomAnchorCheckers.length} ANCHORS · {rejectedCheckers.length} REFUTED</span>
          </div>
          <div class="poset-controls">
            <button
              type="button"
              class="hud-btn hud-pill"
              class:on={showEdgeKinds.encoded}
              onclick={() => toggleEdgeKind('encoded')}
              title="Toggle machine-checked unconditional soundness and monotonicity proofs"
            >
              <i class="swatch-line solid-ok"></i>
              Encoded ({directEdgeCounts.encoded})
            </button>
            <button
              type="button"
              class="hud-btn hud-pill"
              class:on={showEdgeKinds['encoded-relative']}
              onclick={() => toggleEdgeKind('encoded-relative')}
              title="Toggle machine-checked relative soundness proofs parameterized by explicit model interfaces"
            >
              <i class="swatch-line dash-rel"></i>
              Relative ({directEdgeCounts['encoded-relative']})
            </button>
            <button
              type="button"
              class="hud-btn hud-pill"
              class:on={showEdgeKinds.implication}
              onclick={() => toggleEdgeKind('implication')}
              title="Toggle literature implications not yet formally encoded as proofs in disp"
            >
              <i class="swatch-line dot-imp"></i>
              Implication ({directEdgeCounts.implication})
            </button>
            <button
              type="button"
              class="hud-btn hud-pill"
              class:on={showTransitive}
              data-testid="toggle-transitive"
              onclick={() => (showTransitive = !showTransitive)}
              title="Show or hide derived ≥2-hop transitive implications"
            >
              <i class="swatch-line dot-trans"></i>
              {showTransitive ? 'Hide' : 'Show'} transitive ({trustPoset.transitiveEdges.length})
            </button>
            <span class="hud-sep"></span>
            <button type="button" class="hud-btn" onclick={() => zoomTrust(1.2)} aria-label="Zoom in">+</button>
            <button type="button" class="hud-btn" onclick={() => zoomTrust(0.83)} aria-label="Zoom out">−</button>
            <button type="button" class="hud-btn" onclick={resetTrustView}>Reset</button>
          </div>
        </div>

        <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
        <svg
          class="pan-svg"
          class:grabbing={trustDragging}
          viewBox={`0 0 ${trustPoset.width} ${trustPoset.height}`}
          role="application"
          aria-label="Pannable kernel proof-power partial order"
          onpointerdown={onTrustDown}
          onpointermove={onTrustMove}
          onpointerup={onTrustUp}
          onpointercancel={onTrustUp}
          onwheel={onTrustWheel}
        >
          <defs>
            <!-- Filled arrowheads for formally encoded proofs (solid & relative) and refutations -->
            {#each [['encoded', 'var(--ok)'], ['encoded-relative', '#0ea5e9'], ['mutual', 'var(--ok)'], ['refuted', 'var(--err)']] as [tag, col]}
              <marker id={`tp-arr-${tag}`} viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
                <path d="M 1 1 L 7 4 L 1 7 z" fill={col} />
              </marker>
            {/each}
            <!-- Hollow/open chevron arrowheads for unencoded literature & transitive implications -->
            <marker id="tp-arr-implication" viewBox="0 0 9 9" refX="7.5" refY="4.5" markerWidth="7" markerHeight="7" orient="auto-start-reverse">
              <path d="M 1.5 1.5 L 7.5 4.5 L 1.5 7.5" fill="none" stroke="#f59e0b" stroke-width="1.5" stroke-linecap="round" stroke-linejoin="round" />
            </marker>
            <marker id="tp-arr-transitive" viewBox="0 0 9 9" refX="7.5" refY="4.5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
              <path d="M 1.5 1.8 L 7.2 4.5 L 1.5 7.2" fill="none" stroke="#94a3b8" stroke-width="1.3" stroke-linecap="round" stroke-linejoin="round" />
            </marker>
          </defs>

          <g transform={`translate(${trustTx.toFixed(1)}, ${trustTy.toFixed(1)}) scale(${trustSc.toFixed(3)})`}>
            <!-- Subtle partial-order rank guides -->
            {#each trustPoset.rankLines as rl}
              <line x1="20" y1={rl.y} x2={trustPoset.width - 18} y2={rl.y} class="rank-line" class:ceiling-rank={rl.isCeiling} />
              <text x="24" y={rl.y - 5} class="rank-lbl">{rl.label}</text>
            {/each}

            <!-- Gödel Ceiling line separating unconditional vs axiom-relative soundness -->
            {#if trustPoset.ceilingY !== null}
              <line
                x1="20"
                y1={trustPoset.ceilingY}
                x2={trustPoset.width - 18}
                y2={trustPoset.ceilingY}
                class="godel-ceiling-line"
              />
            {/if}

            <!-- Dashed mutual-simulation equivalence-class capsules -->
            {#each trustPoset.hulls as hull (hull.id)}
              <rect x={hull.x} y={hull.y} width={hull.w} height={hull.h} rx={hull.h / 2} class="eq-hull" />
              <text x={hull.x + hull.w / 2} y={hull.y - 6} text-anchor="middle" class="hull-lbl">
                {hull.label}
              </text>
            {/each}

            <!-- Derived transitive implication arcs (hidden by default; rendered behind direct edges) -->
            {#each visibleTransitiveEdges as te (te.id)}
              {@const isHi = !selectedCheckerId || te.source === selectedCheckerId || te.target === selectedCheckerId}
              <path
                d={trustEdgePath(te)}
                fill="none"
                class="trust-edge-transitive"
                data-edge-kind="transitive"
                stroke="#94a3b8"
                stroke-width={selectedCheckerId && isHi ? 1.55 : 0.95}
                stroke-dasharray="1.5 4.2"
                opacity={selectedCheckerId ? (isHi ? 0.85 : 0.07) : 0.34}
                marker-end="url(#tp-arr-transitive)"
              >
                <title>{te.label}</title>
              </path>
            {/each}

            <!-- Direct encoded proofs, relative proofs, unencoded literature implications, mutual sims, refutations -->
            {#each visibleDirectEdges as e (e.id)}
              {@const isHi = !selectedCheckerId || e.source === selectedCheckerId || e.target === selectedCheckerId}
              <path
                d={trustEdgePath(e)}
                fill="none"
                data-edge-kind={e.kind}
                stroke={trustEdgeColor(e.kind)}
                stroke-width={isHi ? (e.kind === 'encoded' ? 2.2 : 2.0) : 1.3}
                stroke-dasharray={
                  e.kind === 'encoded-relative'
                    ? '6 3.2'
                    : e.kind === 'implication'
                      ? '2.2 3.5'
                      : e.kind === 'refuted'
                        ? '5 3'
                        : undefined
                }
                stroke-linecap={e.kind === 'implication' ? 'round' : undefined}
                opacity={isHi ? 0.98 : 0.44}
                marker-end={`url(#tp-arr-${e.kind})`}
                marker-start={e.kind === 'mutual' ? 'url(#tp-arr-mutual)' : undefined}
              >
                <title>{`${e.kind.toUpperCase()}: ${e.label}${e.citation ? ` [${e.citation}]` : ''}`}</title>
              </path>
            {/each}

            <!-- Gödel Ceiling label pill above edges so curves never obscure its text -->
            {#if trustPoset.ceilingY !== null}
              <rect
                x={trustPoset.width / 2 - 275}
                y={trustPoset.ceilingY - 10}
                width="550"
                height="20"
                rx="10"
                class="godel-ceiling-pill"
              />
              <text
                x={trustPoset.width / 2}
                y={trustPoset.ceilingY + 3.3}
                text-anchor="middle"
                class="godel-ceiling-lbl"
              >
                GÖDEL CEILING · BELOW: UNCONDITIONAL (0 AXIOMS) · ABOVE: RELATIVE MODULO MODEL
              </text>
            {/if}

            <!-- Capsule checker & prover-anchor nodes -->
            {#each trustPoset.nodes as n (n.id)}
              {@const isSel = selectedCheckerId === n.id}
              {@const isRelDirect =
                !selectedCheckerId ||
                isSel ||
                visibleDirectEdges.some(e => (e.source === selectedCheckerId && e.target === n.id) || (e.target === selectedCheckerId && e.source === n.id))}
              {@const isRelTrans =
                showTransitive &&
                selectedCheckerId !== null &&
                visibleTransitiveEdges.some(e => (e.source === selectedCheckerId && e.target === n.id) || (e.target === selectedCheckerId && e.source === n.id))}
              {@const col = trustNodeColor(n.kind)}
              <g
                class="round-node"
                data-hit="1"
                data-node-label={n.label}
                role="button"
                tabindex="0"
                aria-label={`Inspect checker ${n.label}`}
                opacity={isRelDirect ? 1 : isRelTrans ? 0.85 : 0.58}
                onclick={() => (selectedCheckerId = isSel ? null : n.id)}
                onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectedCheckerId = isSel ? null : n.id } }}
              >
                {#if isSel}
                  <rect
                    x={n.x - n.w / 2 - 4}
                    y={n.y - n.h / 2 - 4}
                    width={n.w + 8}
                    height={n.h + 8}
                    rx={(n.h + 8) / 2}
                    fill="none"
                    stroke={col}
                    stroke-width="1.5"
                    stroke-dasharray="3 2"
                  />
                {/if}
                <rect
                  x={n.x - n.w / 2}
                  y={n.y - n.h / 2}
                  width={n.w}
                  height={n.h}
                  rx={n.h / 2}
                  class="node-disc"
                  class:node-anchor={n.kind === 'anchor'}
                  class:node-axiom={n.kind === 'axiom-anchor'}
                  class:node-relative={n.kind === 'sound-relative'}
                  stroke={col}
                  stroke-width={isSel ? 2.4 : 1.75}
                  stroke-dasharray={n.kind === 'axiom-anchor' ? '4 2.2' : n.kind === 'refuted' ? '3 2.5' : undefined}
                />
                <text x={n.x} y={n.y + 3.5} text-anchor="middle" class="node-lbl" class:bold={isSel}>
                  {n.label}
                </text>
              </g>
            {/each}
          </g>
        </svg>

        <div class="hud-bl">
          <div class="legend-inline">
            <span><i class="swatch-line solid-ok"></i>Encoded soundness proof</span>
            <span><i class="swatch-line dash-rel"></i>Encoded relative (mod axiom)</span>
            <span><i class="swatch-line dot-imp"></i>Literature implication (unencoded)</span>
            <span><i class="swatch-line dot-trans"></i>Transitive implication ({showTransitive ? 'shown' : 'hidden'})</span>
            <span><i class="dot-k" style="background:var(--accent-2)"></i>Bare Prover</span>
            <span><i class="dot-k" style="background:#8b5cf6"></i>Prover + Axiom</span>
            <span><i class="dot-k" style="background:var(--ok)"></i>Unconditional Kernel</span>
            <span><i class="dot-k" style="background:#0ea5e9"></i>Relative Kernel</span>
            <span><i class="dot-k" style="background:var(--err)"></i>Refuted</span>
          </div>
          <span class="mono muted">drag to pan · scroll to zoom · {Math.round(trustSc * 100)}%</span>
        </div>
      </div>

      <!-- Compact Selected Checker Inspector Strip -->
      {#if selectedChecker}
        {@const selKind =
          selectedChecker.powerTier === 'axiom-anchor'
            ? 'AXIOM ANCHOR'
            : selectedChecker.powerTier === 'anchor'
              ? 'EXTERNAL PROVER ANCHOR'
              : selectedChecker.powerTier === 'relative'
                ? 'SOUND (RELATIVE)'
                : selectedChecker.sound
                  ? 'SOUND (UNCONDITIONAL)'
                  : 'REJECTED / REFUTED'}
        {@const selCol =
          selectedChecker.powerTier === 'axiom-anchor'
            ? '#8b5cf6'
            : selectedChecker.powerTier === 'anchor'
              ? 'var(--accent-2)'
              : selectedChecker.powerTier === 'relative'
                ? '#0ea5e9'
                : selectedChecker.sound
                  ? 'var(--ok)'
                  : 'var(--err)'}
        <div class="insp-strip">
          <div class="insp-left">
            <div class="insp-head">
              <span class="mono bold">{selectedChecker.label}</span>
              <span class="mono" style={`color:${selCol}`}>{selKind}</span>
              <span class="mono muted">· {selectedChecker.implTag ?? 'term'} · {selectedChecker.shortId}…</span>
            </div>
            {#if selectedChecker.strength}
              <div class="insp-meta mono">
                Strength: <strong>{selectedChecker.strength}</strong>
                {#if selectedChecker.modelInterface}
                  <span> · model hypothesis: <strong>{selectedChecker.modelInterface}</strong></span>
                {/if}
              </div>
            {/if}
            {#if selectedChecker.summary}
              <div class="insp-summary muted">{selectedChecker.summary}</div>
            {/if}
            {#if selectedChecker.citation}
              <div class="insp-cite muted">Ref: {selectedChecker.citation}</div>
            {/if}
            <div class="muted" style="font-size:0.78rem;margin-top:0.35rem">
              Minimal logical anchor cut:
              <span class="mono">
                {selectedChecker.logicalAnchors.length > 0
                  ? selectedChecker.logicalAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ')
                  : 'None (external root or refuted)'}
              </span>
            </div>
          </div>
          <div class="insp-right">
            <div class="insp-edges-grid">
              {#each gData.edges.filter(e => e.src === selectedChecker.id || e.dst === selectedChecker.id) as e (e.id)}
                {@const isOut = e.src === selectedChecker.id}
                {@const other = nodeById.get(isOut ? e.dst : e.src)}
                {@const badge = edgeKindBadge(e)}
                <button
                  type="button"
                  class="edge-chip"
                  title={e.note ?? e.citation ?? e.kind}
                  onclick={() => { if (other?.kind === 'checker') selectedCheckerId = other.id }}
                >
                  <i class="fam-sq" style={`background:${badge.color}`}></i>
                  <span class="mono">{isOut ? '→' : '←'}</span>
                  <span>{other?.label ?? e.dst.slice(0, 8)}</span>
                  <span class="mono" style={`color:${badge.color};font-size:0.66rem`}>{badge.text}</span>
                </button>
              {/each}
            </div>
            {#if showTransitive && selectedTransitiveEdges.length > 0}
              <div class="insp-trans-box">
                <div class="mono muted" style="font-size:0.68rem;margin-bottom:0.25rem">
                  TRANSITIVE IMPLICATIONS ({selectedTransitiveEdges.length})
                </div>
                <div class="insp-edges-grid">
                  {#each selectedTransitiveEdges.slice(0, 12) as te (te.id)}
                    {@const isOut = te.source === selectedChecker.id}
                    {@const other = nodeById.get(isOut ? te.target : te.source)}
                    <button
                      type="button"
                      class="edge-chip edge-chip-trans"
                      onclick={() => { if (other?.kind === 'checker') selectedCheckerId = other.id }}
                    >
                      <span class="mono muted">{isOut ? '⤏' : '⤎'}</span>
                      <span>{other?.label ?? ''}</span>
                      <span class="mono muted" style="font-size:0.65rem">via {te.via}</span>
                    </button>
                  {/each}
                  {#if selectedTransitiveEdges.length > 12}
                    <span class="mono muted" style="font-size:0.7rem;align-self:center">
                      +{selectedTransitiveEdges.length - 12} more
                    </span>
                  {/if}
                </div>
              </div>
            {/if}
          </div>
        </div>
      {/if}
      {/if}

      <!-- Compact Evaluators / Machines Ledger -->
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
  <!-- VIEW 03: CATEGORY OF DISP (2-CAT GRAPH + COMMUTATIVE SQUARES + MATRIX)  -->
  <!-- ═══════════════════════════════════════════════════════════════════════ -->
  {:else}
    <section class="view-body">
      <!-- Filter & View Toolbar -->
      <div class="plot-toolbar">
        <div class="sw-group">
          <span class="kicker">VIEW:</span>
          <button type="button" class="sw-btn" class:active={catSubView === 'graph'} onclick={() => (catSubView = 'graph')}>2-Cat Graph</button>
          <button type="button" class="sw-btn" class:active={catSubView === 'matrix'} onclick={() => (catSubView = 'matrix')}>Hom-Set Matrix</button>
        </div>

        {#if catSubView === 'graph'}
          <div class="sw-group">
            <span class="kicker">MORPHISMS:</span>
            <button type="button" class="sq-toggle" class:on={catFilters.equiv} onclick={() => toggleCatFilter('equiv')}>
              <span class="sq" style={catFilters.equiv ? 'background:var(--accent-2);border-color:var(--accent-2);color:#fff' : ''}>{catFilters.equiv ? '✓' : ''}</span>
              Equiv / Codec (≃)
            </button>
            <button type="button" class="sq-toggle" class:on={catFilters.opt} onclick={() => toggleCatFilter('opt')}>
              <span class="sq" style={catFilters.opt ? 'background:var(--ok);border-color:var(--ok);color:#fff' : ''}>{catFilters.opt ? '✓' : ''}</span>
              Opt 2-Cells (.opt / Wasm)
            </button>
            <button type="button" class="sq-toggle" class:on={catFilters.functor} onclick={() => toggleCatFilter('functor')}>
              <span class="sq" style={catFilters.functor ? 'background:var(--warn);border-color:var(--warn);color:#fff' : ''}>{catFilters.functor ? '✓' : ''}</span>
              Functors / Effects
            </button>
            <button type="button" class="sq-toggle" class:on={catFilters.fn} onclick={() => toggleCatFilter('fn')}>
              <span class="sq" style={catFilters.fn ? 'background:var(--fg-muted);border-color:var(--fg-muted);color:#fff' : ''}>{catFilters.fn ? '✓' : ''}</span>
              Pure Functions
            </button>
          </div>
          <div class="sw-group">
            <button type="button" class="sq-toggle" class:on={!catCoreOnly} onclick={() => (catCoreOnly = !catCoreOnly)}>
              <span class="sq" style={!catCoreOnly ? 'background:var(--fg);border-color:var(--fg);color:var(--bg)' : ''}>{!catCoreOnly ? '✓' : ''}</span>
              All {cData.stats.totalObjects} objects
            </button>
            <button type="button" class="sq-toggle" class:on={catHideTree} onclick={() => (catHideTree = !catHideTree)}>
              <span class="sq" style={catHideTree ? 'background:var(--fg);border-color:var(--fg);color:var(--bg)' : ''}>{catHideTree ? '✓' : ''}</span>
              Hide Tree hub
            </button>
          </div>
        {:else}
          <div class="sw-group">
            <button type="button" class="sq-toggle" class:on={catHideTree} onclick={() => (catHideTree = !catHideTree)}>
              <span class="sq" style={catHideTree ? 'background:var(--fg);border-color:var(--fg);color:var(--bg)' : ''}>{catHideTree ? '✓' : ''}</span>
              Hide Tree hub
            </button>
            <span class="mono muted" style="font-size:0.74rem">
              {cData.stats.filesParsed} .disp files · {cData.stats.totalObjects} objects · {cData.stats.totalMorphisms} morphisms · {cData.stats.optRewrites} .opt rewrites
            </span>
          </div>
        {/if}
      </div>

      {#if catSubView === 'graph'}
        <!-- Intelligent 2-Category Pannable Canvas (Equivalence Orbits + Barycenter Sugiyama Reflow) -->
        <div class="poset-stage">
          <div class="hud-tl mono">
            <span>2-CATEGORY OF DISP ({catLayout.nodes.length} OBJECTS · {visibleCatBundles.length} HOM-BUNDLES)</span>
            <span>·</span>
            <span>CLICK ANY ARROW OR OBJECT FOR 2-CELLS</span>
          </div>
          <div class="hud-tr">
            <button type="button" class="hud-btn" onclick={() => zoomCat(1.2)} aria-label="Zoom in">+</button>
            <button type="button" class="hud-btn" onclick={() => zoomCat(0.83)} aria-label="Zoom out">−</button>
            <button type="button" class="hud-btn" onclick={resetCatView}>Reset</button>
          </div>

          <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
          <svg
            class="pan-svg"
            class:grabbing={catDragging}
            viewBox={`0 0 ${catLayout.width} ${catLayout.height}`}
            role="application"
            aria-label="Interactive 2-Category graph of Disp types, morphisms, and optimizations"
            onpointerdown={onCatDown}
            onpointermove={onCatMove}
            onpointerup={onCatUp}
            onpointercancel={onCatUp}
            onwheel={onCatWheel}
          >
            <defs>
              {#each [['equiv', 'var(--accent-2)'], ['opt', 'var(--ok)'], ['functor', 'var(--warn)'], ['fn', 'var(--fg-muted)']] as [tag, col]}
                <marker id={`cat-arr-${tag}`} viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
                  <path d="M 1 1 L 7 4 L 1 7 z" fill={col} />
                </marker>
              {/each}
            </defs>

            <g transform={`translate(${catTx.toFixed(1)}, ${catTy.toFixed(1)}) scale(${catSc.toFixed(3)})`}>
              <!-- Compressed semantic strata dividers -->
              {#each catLayout.strataBands as sb, idx}
                {#if idx > 0}
                  <line x1={sb.x} y1="36" x2={sb.x} y2={catLayout.height - 28} class="rank-line" />
                {/if}
                <text x={sb.x + sb.w / 2} y="44" text-anchor="middle" class="rank-lbl">{sb.label}</text>
              {/each}

              <!-- Equivalence-orbit dashed hulls (Nat ≃ BinNat ≃ U64, List ≃ SnocList ≃ DiffList) -->
              {#each catLayout.hulls as h (h.id)}
                <rect x={h.x} y={h.y} width={h.w} height={h.h} rx="18" class="orbit-hull" />
                <text x={h.x + h.w / 2} y={h.y - 5} text-anchor="middle" class="orbit-lbl">{h.label}</text>
              {/each}

              <!-- Bundled Hom(A, B) arrows -->
              {#each visibleCatBundles as b (b.id)}
                {@const g = catEdgeGeom(b)}
                {#if g}
                  {@const isSel = activeBundle?.id === b.id}
                  {@const touchesObj = !selectedObjId || b.dom === selectedObjId || b.cod === selectedObjId}
                  {@const col = catKindColor(b.kind)}
                  <g
                    class="cat-edge"
                    data-hit="1"
                    role="button"
                    tabindex="0"
                    aria-label={`Inspect ${b.dom} to ${b.cod}: ${b.label}`}
                    opacity={isSel ? 1 : touchesObj ? (b.kind === 'fn' ? 0.55 : 0.88) : 0.16}
                    onclick={() => selectBundle(b)}
                    onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectBundle(b) } }}
                  >
                    <path
                      d={g.d}
                      fill="none"
                      stroke={col}
                      stroke-width={isSel ? 2.6 : b.kind === 'equiv' || b.kind === 'opt' ? 1.7 : 1.15}
                      stroke-dasharray={b.kind === 'opt' ? '5 3' : undefined}
                      marker-end={`url(#cat-arr-${b.kind})`}
                      marker-start={b.kind === 'equiv' ? `url(#cat-arr-${b.kind})` : undefined}
                    />
                    {#if isSel || (b.dom === b.cod ? b.kind === 'opt' || b.kind === 'equiv' : b.kind !== 'fn' || visibleCatBundles.length <= 24)}
                      <text x={g.lx} y={g.ly} text-anchor="middle" class="edge-lbl" class:bold={isSel} fill={col}>
                        {b.label}
                      </text>
                    {/if}
                  </g>
                {/if}
              {/each}

              <!-- Round object nodes -->
              {#each catLayout.nodes as o (o.id)}
                {@const isObjSel = selectedObjId === o.id || activeBundle?.dom === o.id || activeBundle?.cod === o.id}
                {@const col = catObjColor(o.kind)}
                <g
                  class="round-node"
                  data-hit="1"
                  role="button"
                  tabindex="0"
                  aria-label={`Filter object ${o.id}`}
                  opacity={!selectedObjId || isObjSel ? 1 : 0.35}
                  onclick={() => (selectedObjId = selectedObjId === o.id ? null : o.id)}
                  onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectedObjId = selectedObjId === o.id ? null : o.id } }}
                >
                  {#if selectedObjId === o.id}
                    <circle cx={o.x} cy={o.y} r={o.r + 5} fill="none" stroke={col} stroke-width="1.4" stroke-dasharray="3 2" />
                  {/if}
                  <circle
                    cx={o.x}
                    cy={o.y}
                    r={o.r}
                    class="node-disc"
                    stroke={col}
                    stroke-width={isObjSel ? 2.1 : 1.45}
                    stroke-dasharray={o.kind === 'repr' ? '3 2' : undefined}
                  />
                  <text x={o.x} y={o.y + 3.5} text-anchor="middle" class="node-lbl" class:bold={isObjSel}>
                    {o.id}
                  </text>
                </g>
              {/each}
            </g>
          </svg>

          <div class="hud-bl">
            <div class="legend-inline">
              <span><i class="dot-k" style="background:var(--accent-2)"></i>≃ Isomorphism / Codec</span>
              <span><i class="dot-k" style="background:var(--ok)"></i>.opt / Wasm 2-Cell</span>
              <span><i class="dot-k" style="background:var(--warn)"></i>Functor / Effect</span>
              <span class="mono">dashed circle = alt representation</span>
            </div>
            <span class="mono muted">{Math.round(catSc * 100)}%</span>
          </div>
        </div>
      {:else}
        <!-- View C: Dense Zero-Crossing Hom-Set Matrix Atlas -->
        <div class="matrix-grid">
          <div class="tbl-wrap">
            <table class="mat-tbl">
              <thead>
                <tr>
                  <th class="corner">dom \ cod</th>
                  {#each matrixObjects as col (col.id)}
                    <th>{col.id}</th>
                  {/each}
                </tr>
              </thead>
              <tbody>
                {#each matrixObjects as row (row.id)}
                  <tr>
                    <th class="row-h">{row.id}</th>
                    {#each matrixObjects as col (col.id)}
                      {@const k = `${row.id}->${col.id}`}
                      {@const cell = matrixCellMap.get(k)}
                      {#if cell}
                        <td
                          class="mat-cell"
                          class:sel={selectedMatrixKey === k}
                          class:has-opt={cell.hasOpt}
                          class:has-eq={cell.hasEquiv && !cell.hasOpt}
                          onclick={() => {
                            selectedMatrixKey = k
                            if (cell.bundles[0]) selectBundle(cell.bundles[0])
                          }}
                        >
                          <span class="mono">{cell.count}</span>
                          {#if cell.hasEquiv}<span class="info">≃</span>{/if}
                          {#if cell.hasOpt}<span class="ok">★</span>{/if}
                        </td>
                      {:else}
                        <td class="mat-empty">·</td>
                      {/if}
                    {/each}
                  </tr>
                {/each}
              </tbody>
            </table>
          </div>

          <aside class="mat-drawer">
            <div class="kicker">HOM-SET INSPECTOR</div>
            <div class="mono bold" style="margin:0.25rem 0 0.5rem">Hom({selectedMatrixKey.replace('->', ', ')})</div>
            {#if selectedMatrixCell}
              {#each selectedMatrixCell.bundles as b (b.id)}
                <div class="mat-bundle">
                  <div class="mat-bhead">
                    <span class="mono" style={`color:${catKindColor(b.kind)}`}>{b.kind.toUpperCase()} · {b.count}</span>
                    {#if b.twoCellIds.length > 0}
                      <button type="button" class="sw-btn active" onclick={() => selectBundle(b)}>Inspect 2-cell ↓</button>
                    {/if}
                  </div>
                  {#each b.morphisms.slice(0, 8) as m}
                    <div class="mat-mrow">
                      <span class="mono">{m.name}</span>
                      <span class="mono muted" style="font-size:0.7rem">{m.file}</span>
                    </div>
                  {/each}
                </div>
              {/each}
            {:else}
              <p class="muted">Click any non-empty cell to inspect its morphisms and 2-cells.</p>
            {/if}
          </aside>
        </div>
      {/if}

      <!-- View B: Commutative-Square Transformation Workbench (always synced with clicked morphism / 2-cell!) -->
      <div class="sec-block">
        <div class="sec-head">
          <span>2-CELL TRANSFORMATION &amp; COMMUTATIVE SQUARE WORKBENCH ({cData.twoCells.length})</span>
          <span class="mono muted">verified .opt.disp rewrites · Equiv transport · Cranelift JIT refinements</span>
        </div>

        <div class="wb-grid">
          <div class="wb-list">
            {#each cData.twoCells as tc (tc.id)}
              <button
                type="button"
                class="wb-item"
                class:active={activeTwoCell.id === tc.id}
                onclick={() => selectTwoCell(tc)}
              >
                <div class="wb-name mono">{tc.name}</div>
                <div class="wb-sub">
                  <span class={tc.trust === 'PROVED' ? 'ok' : 'warn'}>{tc.trust}</span>
                  <span>·</span>
                  <span>{tc.speedup}</span>
                </div>
              </button>
            {/each}
          </div>

          <div class="wb-stage">
            <div class="wb-head">
              <div>
                <div class="mono bold">{activeTwoCell.name}</div>
                <div class="mono muted" style="font-size:0.74rem">{activeTwoCell.file} · witness: {activeTwoCell.witness}</div>
              </div>
              <div class="mono" class:ok={activeTwoCell.trust === 'PROVED'} class:warn={activeTwoCell.trust !== 'PROVED'}>
                {activeTwoCell.trust} · {activeTwoCell.speedup}
              </div>
            </div>

            <svg class="sq-svg" viewBox="0 0 540 196" role="img" aria-label={`Commutative square for ${activeTwoCell.name}`}>
              <defs>
                <marker id="sq-fg" viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
                  <path d="M 1 1 L 7 4 L 1 7 z" fill="var(--fg)" />
                </marker>
                <marker id="sq-ok" viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
                  <path d="M 1 1 L 7 4 L 1 7 z" fill="var(--ok)" />
                </marker>
                <marker id="sq-info" viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
                  <path d="M 1 1 L 7 4 L 1 7 z" fill="var(--accent-2)" />
                </marker>
              </defs>

              <!-- Top arrow (Spec) -->
              <line x1="168" y1="44" x2="368" y2="44" stroke="var(--fg)" stroke-width="1.6" marker-end="url(#sq-fg)" />
              <text x="270" y="30" text-anchor="middle" class="sq-lbl">{activeTwoCell.square.top}</text>

              <!-- Bottom arrow (Optimized / Compiled) -->
              <line x1="168" y1="152" x2="368" y2="152" stroke="var(--ok)" stroke-width="2.1" marker-end="url(#sq-ok)" />
              <text x="270" y="175" text-anchor="middle" class="sq-lbl ok">{activeTwoCell.square.bot}</text>

              <!-- Left & right vertical representation codecs -->
              <line x1="98" y1="62" x2="98" y2="132" stroke="var(--accent-2)" stroke-width="1.5" marker-start="url(#sq-info)" marker-end="url(#sq-info)" />
              <text x="88" y="101" text-anchor="end" class="sq-side">{activeTwoCell.square.left}</text>

              <line x1="442" y1="62" x2="442" y2="132" stroke="var(--accent-2)" stroke-width="1.5" marker-start="url(#sq-info)" marker-end="url(#sq-info)" />
              <text x="452" y="101" text-anchor="start" class="sq-side">{activeTwoCell.square.right}</text>

              <!-- 2-cell center proof indicator -->
              <text x="270" y="96" text-anchor="middle" class="sq-2cell">⇓</text>
              <text x="270" y="114" text-anchor="middle" class="sq-wit">{activeTwoCell.witness}</text>

              <!-- Four corner objects -->
              {#each [
                [98, 44, activeTwoCell.square.tl],
                [442, 44, activeTwoCell.square.tr],
                [98, 152, activeTwoCell.square.bl],
                [442, 152, activeTwoCell.square.br],
              ] as [cx, cy, label]}
                <rect x={Number(cx) - 66} y={Number(cy) - 16} width="132" height="32" class="sq-box" />
                <text x={cx} y={Number(cy) + 4} text-anchor="middle" class="sq-obj">{label}</text>
              {/each}
            </svg>

            <div class="sq-codes mono">
              <div><span class="muted">SPEC:</span> {activeTwoCell.specCode}</div>
              <div><span class="ok">OPT: </span> {activeTwoCell.optCode}</div>
            </div>

            {#if activeBundle}
              <div class="bundle-list">
                <div class="kicker" style="margin-bottom:0.35rem">
                  ACTIVE HOM-BUNDLE: {activeBundle.dom} → {activeBundle.cod} ({activeBundle.count} morphisms)
                </div>
                <div class="bundle-chips">
                  {#each activeBundle.morphisms.slice(0, 12) as m}
                    <span class="m-item mono" title={`${m.typeSig} (${m.file})`}>{m.name}</span>
                  {/each}
                </div>
              </div>
            {/if}
          </div>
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
    width: 100%;
    min-width: 0;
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

  /* Quiet inline underline tabs — ZERO pills, no heavy top bar */
  .view-tabs {
    display: flex;
    flex-wrap: wrap;
    gap: 1.5rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 1rem;
  }
  .vtab {
    padding: 0.45rem 0 0.55rem;
    font-size: 0.88rem;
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

  /* 4-column headline KPI strip */
  .kpi-strip {
    display: grid;
    grid-template-columns: repeat(4, minmax(0, 1fr));
    border-top: 1px solid var(--border-strong);
    border-bottom: 1px solid var(--border-strong);
    margin-bottom: 1.15rem;
  }
  @media (max-width: 760px) {
    .kpi-strip { grid-template-columns: repeat(2, minmax(0, 1fr)); }
    .kpi:nth-child(2n) { border-right: none; }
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

  /* Hypervolume metric & assurance filter bar */
  .hv-bar {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.75rem 1rem;
    margin-bottom: 0.9rem;
  }
  .hv-top {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: flex-start;
    gap: 0.6rem 1.2rem;
    margin-bottom: 0.6rem;
  }
  .formula { font-size: 0.78rem; margin-top: 0.2rem; }
  .tier-row { display: flex; flex-wrap: wrap; align-items: center; gap: 0.75rem; }
  .hv-checks {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.6rem 1.2rem;
    border-top: 1px solid var(--border);
    padding-top: 0.55rem;
  }
  .deferred-note { margin-left: auto; font-size: 0.72rem; }
  @media (max-width: 780px) { .deferred-note { margin-left: 0; } }
  .be-slider input[type="range"] {
    width: 100%;
    accent-color: var(--accent);
  }

  /* Toolbar (underline switches + square checkboxes, ZERO pills) */
  .plot-toolbar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.8rem 1.4rem;
    padding: 0.45rem 0 0.7rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 0.9rem;
    font-size: 0.8rem;
  }
  .sw-group { display: flex; flex-wrap: wrap; align-items: center; gap: 0.8rem; }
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
    align-items: flex-start;
    gap: 0.4rem;
    font-size: 0.76rem;
    color: var(--fg-muted);
    text-align: left;
  }
  .sq-toggle:hover, .sq-toggle.on { color: var(--fg); }
  .plot-toolbar > .sq-toggle { margin-left: auto; }
  .sq {
    width: 12px;
    height: 12px;
    margin-top: 2px;
    flex-shrink: 0;
    border: 1px solid var(--border-strong);
    display: inline-flex;
    align-items: center;
    justify-content: center;
    font-size: 9px;
    line-height: 1;
  }
  .sq-toggle.on .sq { background: var(--accent); border-color: var(--accent); color: #fff; }

  /* Studio Grid: Plot + Ranked HV Sidebar */
  .studio-grid {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 288px;
    gap: 1.2rem;
    align-items: start;
    margin-bottom: 1.5rem;
  }
  @media (max-width: 900px) { .studio-grid { grid-template-columns: minmax(0, 1fr); } }

  .plot-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.8rem 0.95rem;
  }
  .plot-subhead { font-size: 0.72rem; margin-bottom: 0.35rem; }
  .fam-strip {
    display: flex;
    flex-wrap: wrap;
    gap: 0.55rem 0.9rem;
    padding-bottom: 0.55rem;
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
  .pt-lbl { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; pointer-events: none; paint-order: stroke; stroke: var(--bg-elev); stroke-width: 3px; stroke-linejoin: round; }
  .pt-lbl.bold { fill: var(--fg); font-weight: 600; }

  .compare-strip {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.85rem;
    border-top: 1px solid var(--border);
    margin-top: 0.7rem;
    padding-top: 0.7rem;
  }
  @media (max-width: 680px) { .compare-strip { grid-template-columns: minmax(0, 1fr); } }
  .compare-strip strong { display: block; font-size: 0.84rem; margin-top: 0.15rem; }
  .cmp-sub { font-size: 0.72rem; color: var(--fg-muted); margin-top: 0.15rem; }
  .cmp-note { font-size: 0.71rem; color: var(--fg-faint); margin-top: 0.2rem; line-height: 1.35; }

  /* Ranked Hypervolume Sidebar */
  .rank-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.65rem 0.8rem;
    max-height: 525px;
    overflow-y: auto;
    contain: layout paint;
  }
  .rank-tabs {
    display: flex;
    flex-wrap: wrap;
    gap: 0.45rem;
    padding-bottom: 0.45rem;
    margin-bottom: 0.45rem;
    border-bottom: 1px solid var(--border);
  }
  .rtab {
    font-size: 0.7rem;
    color: var(--fg-muted);
    border-bottom: 1.5px solid transparent;
    padding-bottom: 0.1rem;
  }
  .rtab:hover { color: var(--fg); }
  .rtab.active { color: var(--fg); border-bottom-color: var(--accent); font-weight: 600; }
  .rank-head {
    display: grid;
    grid-template-columns: 20px 1fr 48px;
    gap: 0.4rem;
    padding-bottom: 0.4rem;
    border-bottom: 1px solid var(--border-strong);
    font-family: var(--font-mono);
    font-size: 0.68rem;
    text-transform: uppercase;
    color: var(--fg-faint);
  }
  .rank-row {
    display: grid;
    grid-template-columns: 20px 1fr 48px;
    align-items: center;
    gap: 0.4rem;
    width: 100%;
    text-align: left;
    padding: 0.42rem 0.2rem 0.5rem;
    border-bottom: 1px solid var(--border);
    font-size: 0.77rem;
    position: relative;
  }
  .rank-row:hover, .rank-row.pinned { background: var(--bg-panel); }
  .rank-row.pinned { box-shadow: inset 2.5px 0 0 var(--accent); }
  .rank-name {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .disp-bold { font-weight: 600; color: var(--ok); }
  .fam-sq { display: inline-block; width: 7px; height: 7px; flex-shrink: 0; vertical-align: middle; margin-right: 3px; }
  .tmark {
    font-family: var(--font-mono);
    font-size: 0.62rem;
    color: var(--fg-faint);
    margin-left: 2px;
  }
  .tmark.t4 { color: var(--ok); font-weight: 600; }
  .rank-bar { position: absolute; left: 0; bottom: 0; height: 2px; opacity: 0.65; }
  .audit-star { color: var(--warn); font-weight: 600; margin-left: 1px; }
  .deferred-th { opacity: 0.6; cursor: default !important; }
  .deferred-cell { font-size: 0.72rem; opacity: 0.55; }
  .ideal-row td { border-top: 1px dashed var(--border-strong); }
  .matrix-foot {
    margin-top: 0.55rem;
    font-size: 0.75rem;
    color: var(--fg-muted);
    line-height: 1.5;
  }
  .pilot-tabs { display: flex; flex-wrap: wrap; align-items: baseline; gap: 0.7rem; }
  td[data-heat='1'] { background: rgba(58, 157, 99, 0.05); }
  td[data-heat='2'] { background: rgba(58, 157, 99, 0.11); }
  td[data-heat='3'] { background: rgba(58, 157, 99, 0.17); }
  td[data-heat='4'] { background: rgba(58, 157, 99, 0.24); }

  /* Data tables */
  .sec-block { margin-top: 1.5rem; content-visibility: auto; contain-intrinsic-size: 640px; }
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

  /* View 02 & 03: Pannable Round-Node Poset & 2-Category Stage */
  .poset-stage {
    position: relative;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    overflow: hidden;
  }
  .pan-svg {
    display: block;
    width: 100%;
    height: auto;
    cursor: grab;
    user-select: none;
    touch-action: none;
  }
  .pan-svg.grabbing { cursor: grabbing; }
  .hud-tl {
    position: absolute;
    top: 0.6rem;
    left: 0.85rem;
    display: flex;
    flex-wrap: wrap;
    gap: 0.45rem;
    font-size: 0.68rem;
    color: var(--fg-faint);
    letter-spacing: 0.04em;
    pointer-events: none;
    z-index: 2;
  }
  .hud-tr {
    position: absolute;
    top: 0.55rem;
    right: 0.65rem;
    display: flex;
    gap: 0.3rem;
    z-index: 2;
  }
  .hud-btn {
    padding: 0.2rem 0.55rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg);
  }
  .hud-btn:hover { border-color: var(--accent); color: var(--accent); }
  .poset-topbar {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.45rem 0.75rem;
    padding: 0.5rem 0.8rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg-panel);
  }
  .poset-stats {
    display: flex;
    flex-wrap: wrap;
    gap: 0.45rem;
    font-size: 0.68rem;
    color: var(--fg-faint);
    letter-spacing: 0.04em;
  }
  .poset-controls {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.3rem;
  }
  .hud-pill {
    display: inline-flex;
    align-items: center;
    gap: 0.38rem;
    opacity: 0.58;
  }
  .hud-pill.on {
    opacity: 1;
    border-color: var(--border-strong);
    background: var(--bg-elev);
  }
  .hud-sep {
    display: inline-block;
    width: 1px;
    height: 16px;
    background: var(--border);
    margin: 0 0.15rem;
  }
  .swatch-line {
    display: inline-block;
    width: 16px;
    height: 0;
    vertical-align: middle;
    margin-right: 0.25rem;
  }
  .swatch-line.solid-ok { border-top: 2px solid var(--ok); }
  .swatch-line.dash-rel { border-top: 2px dashed #0ea5e9; }
  .swatch-line.dot-imp { border-top: 2px dotted #f59e0b; }
  .swatch-line.dot-trans { border-top: 1.5px dotted #94a3b8; }

  .hud-bl {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.5rem 1rem;
    padding: 0.45rem 0.85rem;
    border-top: 1px solid var(--border);
    font-size: 0.72rem;
    color: var(--fg-muted);
  }
  .legend-inline { display: flex; flex-wrap: wrap; gap: 0.65rem 0.9rem; align-items: center; }
  .dot-k { display: inline-block; width: 8px; height: 8px; border-radius: 50%; margin-right: 0.35rem; vertical-align: middle; }

  .rank-line { stroke: var(--border); stroke-dasharray: 2 5; opacity: 0.65; }
  .rank-line.ceiling-rank { opacity: 0.85; }
  .rank-lbl { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 8.2px; letter-spacing: 0.06em; }
  .godel-ceiling-line {
    stroke: #f59e0b;
    stroke-width: 1.3;
    stroke-dasharray: 6 4;
    opacity: 0.75;
  }
  .godel-ceiling-pill {
    fill: var(--bg);
    stroke: #f59e0b;
    stroke-width: 1;
  }
  .godel-ceiling-lbl {
    fill: #f59e0b;
    font-family: var(--font-mono);
    font-size: 8.4px;
    font-weight: 600;
    letter-spacing: 0.05em;
  }
  .eq-hull {
    fill: color-mix(in oklab, var(--ok) 6%, transparent);
    stroke: var(--ok);
    stroke-width: 1.25;
    stroke-dasharray: 5 4;
  }
  .hull-lbl { fill: var(--ok); font-family: var(--font-mono); font-size: 8.8px; font-weight: 600; letter-spacing: 0.04em; }
  .orbit-hull {
    fill: color-mix(in oklab, var(--accent-2) 6%, transparent);
    stroke: var(--accent-2);
    stroke-width: 1.15;
    stroke-dasharray: 4 3;
  }
  .orbit-lbl { fill: var(--accent-2); font-family: var(--font-mono); font-size: 8.5px; font-weight: 600; letter-spacing: 0.04em; }
  .round-node { cursor: pointer; transition: opacity 0.14s; }
  .node-disc { fill: var(--bg); }
  .node-disc.node-anchor { fill: color-mix(in oklab, var(--accent-2) 9%, var(--bg)); }
  .node-disc.node-axiom { fill: color-mix(in oklab, #8b5cf6 8%, var(--bg)); }
  .node-disc.node-relative { fill: color-mix(in oklab, #0ea5e9 7%, var(--bg)); }
  .node-lbl { fill: var(--fg); font-family: var(--font-mono); font-size: 9.8px; pointer-events: none; }
  .cat-edge { cursor: pointer; transition: opacity 0.14s; }
  .edge-lbl { font-family: var(--font-mono); font-size: 8.8px; paint-order: stroke; stroke: var(--bg-elev); stroke-width: 3px; stroke-linejoin: round; }

  /* Compact Trust Inspector Strip */
  .insp-strip {
    margin-top: 0.85rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.75rem 0.95rem;
    display: grid;
    grid-template-columns: minmax(260px, 1fr) minmax(280px, 1.35fr);
    gap: 0.85rem 1.25rem;
    align-items: start;
  }
  @media (max-width: 780px) { .insp-strip { grid-template-columns: minmax(0, 1fr); } }
  .insp-head { display: flex; flex-wrap: wrap; align-items: baseline; gap: 0.45rem; font-size: 0.84rem; }
  .insp-meta { font-size: 0.74rem; color: var(--fg); margin-top: 0.3rem; }
  .insp-summary { font-size: 0.77rem; margin-top: 0.25rem; line-height: 1.45; }
  .insp-cite { font-size: 0.72rem; margin-top: 0.2rem; font-style: italic; }
  .insp-right { display: flex; flex-direction: column; gap: 0.55rem; }
  .insp-trans-box { border-top: 1px dashed var(--border); padding-top: 0.45rem; }
  .insp-edges-grid { display: flex; flex-wrap: wrap; gap: 0.4rem; }
  .edge-chip {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    padding: 0.25rem 0.5rem;
    border: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.74rem;
  }
  .edge-chip-trans { border-style: dotted; opacity: 0.88; }
  .edge-chip:hover { border-color: var(--accent); }

  /* View 03C: Hom-Set Matrix Atlas */
  .matrix-grid {
    display: grid;
    grid-template-columns: minmax(0, 1.6fr) 310px;
    gap: 1rem;
    align-items: start;
  }
  @media (max-width: 960px) { .matrix-grid { grid-template-columns: minmax(0, 1fr); } }
  table.mat-tbl {
    width: 100%;
    border-collapse: collapse;
    font-family: var(--font-mono);
    font-size: 0.74rem;
  }
  table.mat-tbl th, table.mat-tbl td {
    border: 1px solid var(--border);
    padding: 0.36rem 0.4rem;
    text-align: center;
  }
  table.mat-tbl th {
    background: var(--bg-panel);
    color: var(--fg-muted);
    font-weight: 600;
    font-size: 0.68rem;
  }
  table.mat-tbl th.row-h { text-align: right; padding-right: 0.55rem; }
  table.mat-tbl th.corner { font-size: 0.64rem; color: var(--fg-faint); }
  table.mat-tbl td.mat-empty { color: var(--fg-faint); opacity: 0.45; }
  table.mat-tbl td.mat-cell { cursor: pointer; background: var(--bg-elev); white-space: nowrap; }
  table.mat-tbl td.mat-cell.has-opt { background: color-mix(in oklab, var(--ok) 11%, transparent); }
  table.mat-tbl td.mat-cell.has-eq { background: color-mix(in oklab, var(--accent-2) 11%, transparent); }
  table.mat-tbl td.mat-cell:hover { outline: 1.5px solid var(--accent); outline-offset: -1px; }
  table.mat-tbl td.mat-cell.sel { outline: 2px solid var(--fg); outline-offset: -2px; font-weight: 700; }
  .mat-drawer {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.85rem 0.95rem;
    font-size: 0.78rem;
  }
  .mat-bundle { border-top: 1px solid var(--border); padding-top: 0.55rem; margin-top: 0.55rem; }
  .mat-bhead { display: flex; justify-content: space-between; align-items: center; margin-bottom: 0.35rem; font-size: 0.72rem; }
  .mat-mrow { display: flex; justify-content: space-between; gap: 0.5rem; padding: 0.2rem 0; border-bottom: 1px dotted var(--border); font-size: 0.74rem; }

  /* View 03B: Commutative-Square Workbench */
  .wb-grid {
    display: grid;
    grid-template-columns: 280px minmax(0, 1fr);
    gap: 1rem;
    align-items: start;
  }
  @media (max-width: 860px) { .wb-grid { grid-template-columns: minmax(0, 1fr); } }
  .wb-list {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    max-height: 410px;
    overflow-y: auto;
  }
  .wb-item {
    display: block;
    width: 100%;
    text-align: left;
    padding: 0.6rem 0.75rem;
    border-bottom: 1px solid var(--border);
  }
  .wb-item:last-child { border-bottom: none; }
  .wb-item:hover { background: var(--bg-panel); }
  .wb-item.active {
    background: color-mix(in oklab, var(--ok) 8%, transparent);
    border-left: 2.5px solid var(--ok);
    padding-left: calc(0.75rem - 2.5px);
  }
  .wb-name { font-size: 0.78rem; font-weight: 600; }
  .wb-sub { display: flex; gap: 0.35rem; font-size: 0.7rem; color: var(--fg-muted); margin-top: 0.15rem; font-family: var(--font-mono); }
  .wb-stage {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.9rem 1rem;
  }
  .wb-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.5rem;
    padding-bottom: 0.65rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 0.65rem;
  }
  .sq-svg { display: block; width: 100%; max-width: 560px; margin: 0 auto; height: auto; }
  .sq-box { fill: var(--bg); stroke: var(--border-strong); stroke-width: 1.2; }
  .sq-obj { fill: var(--fg); font-family: var(--font-mono); font-size: 11px; font-weight: 600; }
  .sq-lbl { fill: var(--fg); font-family: var(--font-mono); font-size: 10.5px; font-weight: 600; }
  .sq-lbl.ok { fill: var(--ok); }
  .sq-side { fill: var(--accent-2); font-family: var(--font-mono); font-size: 10px; }
  .sq-2cell { fill: var(--ok); font-size: 18px; }
  .sq-wit { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; }
  .sq-codes {
    margin-top: 0.65rem;
    padding: 0.6rem 0.75rem;
    border: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.74rem;
    line-height: 1.65;
    overflow-x: auto;
  }
  .bundle-list { margin-top: 0.75rem; padding-top: 0.65rem; border-top: 1px solid var(--border); }
  .bundle-chips { display: flex; flex-wrap: wrap; gap: 0.35rem; }
  .m-item {
    padding: 0.18rem 0.45rem;
    border: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.72rem;
    color: var(--fg-muted);
  }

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
  .be-slider { display: flex; align-items: center; gap: 0.75rem; min-width: 0; flex: 1 1 220px; }
  .be-rows { display: flex; flex-direction: column; gap: 0.55rem; }
  .be-row {
    display: grid;
    grid-template-columns: 240px 1fr 82px;
    align-items: center;
    gap: 0.75rem;
    font-size: 0.8rem;
  }
  @media (max-width: 640px) { .be-row { grid-template-columns: minmax(0, 1fr) 70px; } .be-track { display: none; } }
  .be-track { height: 10px; background: var(--border); }
  .be-fill { height: 100%; }
</style>
