<script lang="ts">
  import { onMount } from 'svelte'
  import data from '$lib/status/graph-data.json'

  interface NodeData {
    id: string
    shortId: string
    kind: string
    label: string
    implTag?: string
    blobFormat?: string
    byteLen?: number
    gzipped?: boolean
    target?: string
    guardedOverflow?: boolean
    sound: boolean
    logicalAnchors: string[]
    executionAnchors: string[]
  }

  interface EdgeData {
    id: string
    kind: string
    src: string
    dst: string
    codecId?: string | null
    statusTag: string
    statusDetail: Record<string, unknown>
    metrics?: Record<string, unknown> | null
    sound: boolean
    logicalAnchors: string[]
    executionAnchors: string[]
  }

  interface SimNode extends NodeData {
    x: number
    y: number
    vx: number
    vy: number
    pinned: boolean
    r: number
    degree: number
    isAnchor: boolean
    isCore: boolean
  }

  const allNodes = data.nodes as NodeData[]
  const allEdges = data.edges as EdgeData[]

  // Semantic zone targets give the force layout clean reading order (Anchors -> Checkers -> Terms/Views -> Machines)
  // while still letting nodes move, repel, and cluster organically.
  const KIND_META: Record<string, { label: string; color: string; zoneX: number; zoneY: number; desc: string }> = {
    checker:   { label: 'checker',   color: '#2e8b57', zoneX: -230, zoneY: -20,  desc: 'A typechecker or logical soundness oracle (Disp handler stack or external proof assistant).' },
    machine:   { label: 'machine',   color: '#2563eb', zoneX: 300,  zoneY: 60,   desc: 'An evaluator or execution target (Disp reference spec, native Rust reducer, Cranelift JIT, etc.).' },
    term:      { label: 'term',      color: '#d97706', zoneX: 40,   zoneY: -40,  desc: 'A content-addressed Disp tree term (spec or pure Disp implementation), identified by Merkle hash.' },
    view_code: { label: 'view_code', color: '#9333ea', zoneX: 110,  zoneY: 160,  desc: 'Compiled alternative representation (e.g., Wasm-0/1 loop) linked to a Disp spec by a refinement edge.' },
    codec:     { label: 'codec',     color: '#0d9488', zoneX: 120,  zoneY: 75,   desc: 'Representation bridge between Disp data and machine words (with overflow fallback to Disp).' },
    source:    { label: 'source',    color: '#e11d48', zoneX: -10,  zoneY: -240, desc: 'A .disp source file snapshot stored by content hash for Unison-style module caching.' },
    elab:      { label: 'elab',      color: '#6366f1', zoneX: 25,   zoneY: -155, desc: 'Cached elaborator snapshot turning a .disp source file into Merkle-hashed exported terms.' },
  }
  const ALL_KINDS = Object.keys(KIND_META)
  const ALL_EDGE_KINDS = ['reduces', 'refines', 'simulates', 'elaborates_to', 'inhabits'] as const

  const EDGE_KIND_DESC: Record<string, string> = {
    reduces:       'Soundness reduction: if the destination checker is sound, then the source checker is sound.',
    refines:       'Behavioral refinement: the source implementation computes the same answers as the destination spec (up to codec/domain).',
    simulates:     'Execution simulation: the source external runner agrees with the destination machine semantics.',
    elaborates_to: 'Unison build step: elaborating this source or module snapshot produces the target snapshot or term.',
    inhabits:      'Type-checking claim: this Disp term was accepted by the destination checker.',
  }

  const STATUS_DESC: Record<string, string> = {
    proved_by: 'Machine-checked certificate accepted by a meta-checker without circular trust.',
    refuted:   'Disproved by a concrete counterexample found by Red-team CEGIS or differential testing.',
    open:      'Empirically tested on sampled inputs, not yet formally certified.',
    anchor:    'Explicit root trust assumption (logical proof assistant or host hardware/runtime).',
  }

  function describeNode(n: NodeData): string {
    const l = n.label
    if (l === 'Lean 4' || l === 'Rocq 9') return `External proof assistant acting as a logical trust anchor for Disp's kernel soundness theorems.`
    if (l === 'H_FULL') return 'Full algebraic-effect kernel handler stack (Pure + Pi + Univ + Ind + W), machine-checked in Lean 4 & Rocq 9.'
    if (l === 'H_IND') return 'Inductive-types handler stack (Pure + Pi + Univ + Ind), strictly weaker than H_FULL.'
    if (l === 'H_BASE') return 'Base dependent-type handler stack (Pure + Pi + Univ), reducing to H_IND.'
    if (l === 'H_PURE') return 'Minimal pure-equality handler stack, reducing to H_BASE.'
    if (l === 'check_module_eff') return 'Top-level module verification driver in core/kernel.disp that checks exported definitions against H_FULL.'
    if (l.startsWith('disp-kernel:')) return 'Merkle-locked kernel snapshot pinned in core/kernel.lock.json.'
    if (l === 'C_leaf' || l === 'C_stem') return 'Orthogonal toy checker forming a lattice diamond: sound under H_FULL, but neither implies the other.'
    if (l.startsWith('C_equiv')) return 'Mutually equivalent checker pair (A ⇔ B) grounded acyclically via Veltman OR-choice in H_FULL.'
    if (l === 'C_any' || l === 'C_bad_ind') return 'Deliberately unsound checker accepted nothing legitimately — caught and refuted with a concrete counterexample by Red-team CEGIS.'
    if (l === 'disp:Machine') return 'Disp reference tree-calculus reduction semantics.'
    if (l === 'disp:Wasm.exec') return 'Formal Wasm-0/1 interpreter defined inside Disp (lib/wasm/eval.disp).'
    if (l === 'ext:rust-eager') return 'Default native Rust hash-consed eager reducer (execution anchor).'
    if (l === 'ext:wasm-cranelift') return 'Native Cranelift JIT backend executing Wasm-0/1 functions on host hardware.'
    if (l === 'ext:eager-ts') return 'Reference TypeScript hash-consed eager reducer, cross-checked against disp:Machine.'
    if (l === 'ext:naive-ts') return 'Unmemoized TypeScript conformance oracle for tree-calculus reduction.'
    if (l === 'ext:spacetime') return 'Memo-free spatial wire/heat simulator backend.'
    if (l === 'ext:sabotaged') return 'Deliberately buggy evaluator returning 11 for 5+5 — caught and refuted by differential testing.'
    if (l === 'Wasm.add_checked') return 'Overflow-checked 64-bit Wasm-0 implementation refining Nat.add via the guarded Nat <-> U64 codec.'
    if (l === 'dbl (spec)') return 'Reference Disp specification `{n} => Nat.add(n, n)` targeted by the optimization flywheel.'
    if (l === 'fast_dbl') return 'Faster candidate implementation for `dbl`, proved equivalent and admitted by the Blue-team certifier.'
    if (l === 'buggy_dbl') return 'Off-by-one candidate `{n} => succ(Nat.add(n, n))` — caught and refuted by the Red-team tester.'
    if (n.kind === 'codec') return `Guarded representation bridge (${n.label}); automatically falls back to Disp evaluation on machine overflow.`
    if (n.kind === 'source') return `Source file ${l} stored by content hash so comments/renames preserve downstream term hashes.`
    if (n.kind === 'elab') return `Unison module elaborator snapshot (${l}) caching compiled exports for instant hydration.`
    return KIND_META[n.kind]?.desc ?? 'Content-addressed node in Disp GraphStore.'
  }

  const anchorIdSet = new Set<string>([
    ...data.audit.logicalAnchors,
    ...data.audit.executionAnchors,
  ])

  const degreeMap = new Map<string, number>()
  for (const e of allEdges) {
    degreeMap.set(e.src, (degreeMap.get(e.src) ?? 0) + 1)
    degreeMap.set(e.dst, (degreeMap.get(e.dst) ?? 0) + 1)
    if (e.codecId) degreeMap.set(e.codecId, (degreeMap.get(e.codecId) ?? 0) + 1)
  }

  // Prioritized view: start in "Core" mode (checkers, terms, views, codecs, machines)
  // so the trust & optimization backbone is crystal-clear immediately; toggle source/elab with one click.
  let query = $state('')
  let enabledKinds = $state<Record<string, boolean>>({
    checker: true,
    machine: true,
    term: true,
    view_code: true,
    codec: true,
    source: false,
    elab: false,
  })
  let statusFilter = $state<'all' | 'proved_by' | 'refuted' | 'open' | 'anchor'>('all')
  let edgeKindFilter = $state<'all' | (typeof ALL_EDGE_KINDS)[number]>('all')
  let showLabels = $state(true)
  let showHelp = $state(false)

  // Selection & hover
  let selectedNodeId = $state<string | null>(null)
  let selectedEdgeId = $state<string | null>(null)
  let hoveredNodeId = $state<string | null>(null)
  let hoveredEdgeId = $state<string | null>(null)

  // Camera transform: screen = (world + view) * zoom + center
  let viewX = $state(0)
  let viewY = $state(0)
  let zoom = $state(1)
  let svgW = $state(1280)
  let svgH = $state(780)

  function seededHash(s: string): number {
    let h = 2166136261
    for (let i = 0; i < s.length; i++) {
      h ^= s.charCodeAt(i)
      h = Math.imul(h, 16777619)
    }
    return (h >>> 0) / 4294967296
  }

  function makeInitialSimNodes(): SimNode[] {
    return allNodes.map((n, i) => {
      const km = KIND_META[n.kind] ?? { zoneX: 0, zoneY: 0, color: '#64748b', label: n.kind, desc: '' }
      const isLogicalAnchor = n.kind === 'checker' && n.implTag === 'external' && !n.label.startsWith('disp-kernel:')
      const baseX = isLogicalAnchor ? -410 : km.zoneX
      const baseY = isLogicalAnchor ? (n.label === 'Lean 4' ? -60 : 60) : km.zoneY
      const jitterX = (seededHash(n.id + ':x') - 0.5) * 160
      const jitterY = (seededHash(n.id + ':y') - 0.5) * 200
      const deg = degreeMap.get(n.id) ?? 0
      const isAnchor = anchorIdSet.has(n.id)
      const isHero = n.label === 'H_FULL' || n.label === 'disp:Machine' || isLogicalAnchor
      const r = isHero ? 18 : isAnchor ? 16 : Math.max(12.5, Math.min(16.5, 11.5 + Math.sqrt(deg) * 1.6))
      return {
        ...n,
        x: baseX + jitterX + (i % 2 === 0 ? 8 : -8),
        y: baseY + jitterY,
        vx: 0,
        vy: 0,
        pinned: false,
        r,
        degree: deg,
        isAnchor,
        isCore: n.kind !== 'source' && n.kind !== 'elab',
      }
    })
  }

  const simNodes: SimNode[] = makeInitialSimNodes()
  const simById = new Map<string, SimNode>(simNodes.map(n => [n.id, n]))
  let tick = $state(0)
  let alpha = 1.0
  let running = true
  let rafId = 0

  const codecLinks = allEdges
    .filter(e => e.codecId && simById.has(e.codecId))
    .flatMap(e => [
      { src: e.src, dst: e.codecId!, edgeId: e.id },
      { src: e.dst, dst: e.codecId!, edgeId: e.id },
    ])

  function stepPhysics(steps: number) {
    const repulsion = 12500
    const springK = 0.028
    const zoneK = 0.0085
    const damping = 0.82

    for (let s = 0; s < steps; s++) {
      // Pairwise charge repulsion + wide label-aware collision separation
      for (let i = 0; i < simNodes.length; i++) {
        const a = simNodes[i]!
        for (let j = i + 1; j < simNodes.length; j++) {
          const b = simNodes[j]!
          let dx = b.x - a.x
          let dy = b.y - a.y
          let d2 = dx * dx + dy * dy
          if (d2 < 1) { dx = 1; dy = 0.5; d2 = 1.25 }
          const d = Math.sqrt(d2)
          let f = (repulsion * alpha) / d2
          const minDist = a.r + b.r + 74
          if (d < minDist) f += (minDist - d) * 0.16
          // Extra vertical separation when nodes sit at similar X so horizontal labels don't collide
          if (Math.abs(dx) < 110 && Math.abs(dy) < 34) {
            const pushY = (34 - Math.abs(dy)) * 0.18 * (dy >= 0 ? 1 : -1)
            if (!a.pinned) a.vy -= pushY
            if (!b.pinned) b.vy += pushY
          }
          const fx = (dx / d) * f
          const fy = (dy / d) * f
          if (!a.pinned) { a.vx -= fx; a.vy -= fy }
          if (!b.pinned) { b.vx += fx; b.vy += fy }
        }
      }

      // Edge springs
      for (const e of allEdges) {
        const a = simById.get(e.src)
        const b = simById.get(e.dst)
        if (!a || !b) continue
        const dx = b.x - a.x
        const dy = b.y - a.y
        const d = Math.hypot(dx, dy) || 1
        const targetLen =
          e.kind === 'elaborates_to' ? 112 :
          e.kind === 'simulates' ? 155 :
          e.kind === 'refines' ? 150 : 148
        const f = (d - targetLen) * springK * alpha
        const fx = (dx / d) * f
        const fy = (dy / d) * f
        if (!a.pinned) { a.vx += fx; a.vy += fy }
        if (!b.pinned) { b.vx -= fx; b.vy -= fy }
      }

      // Codec tether springs
      for (const cl of codecLinks) {
        const a = simById.get(cl.src)
        const b = simById.get(cl.dst)
        if (!a || !b) continue
        const dx = b.x - a.x
        const dy = b.y - a.y
        const d = Math.hypot(dx, dy) || 1
        const f = (d - 95) * 0.024 * alpha
        const fx = (dx / d) * f
        const fy = (dy / d) * f
        if (!a.pinned) { a.vx += fx; a.vy += fy }
        if (!b.pinned) { b.vx -= fx; b.vy -= fy }
      }

      // Gentle semantic-zone gravity + integrate
      let energy = 0
      for (const n of simNodes) {
        if (n.pinned) { n.vx = 0; n.vy = 0; continue }
        const km = KIND_META[n.kind] ?? { zoneX: 0, zoneY: 0 }
        const isLogicalAnchor = n.kind === 'checker' && n.implTag === 'external' && !n.label.startsWith('disp-kernel:')
        const zx = isLogicalAnchor ? -420 : km.zoneX
        const zy = km.zoneY
        n.vx = (n.vx + (zx - n.x) * zoneK * alpha) * damping
        n.vy = (n.vy + (zy - n.y) * zoneK * alpha) * damping
        const speed = Math.hypot(n.vx, n.vy)
        if (speed > 20) {
          n.vx = (n.vx / speed) * 20
          n.vy = (n.vy / speed) * 20
        }
        n.x += n.vx
        n.y += n.vy
        energy += n.vx * n.vx + n.vy * n.vy
      }
      alpha = Math.max(0.015, alpha * 0.991)
      if (energy < 0.012 && alpha <= 0.025) {
        running = false
        break
      }
    }
  }

  // Warm-start layout synchronously so SSR + initial paint are cleanly spread out
  stepPhysics(180)
  alpha = 0.22

  function reheat(strength = 0.85) {
    alpha = Math.max(alpha, strength)
    if (!running) {
      running = true
      scheduleLoop()
    }
  }

  function scheduleLoop() {
    if (typeof window === 'undefined') return
    cancelAnimationFrame(rafId)
    const frame = () => {
      if (!running) return
      stepPhysics(1)
      tick++
      if (running) rafId = requestAnimationFrame(frame)
    }
    rafId = requestAnimationFrame(frame)
  }

  let svgEl = $state<SVGSVGElement | null>(null)

  onMount(() => {
    let fitted = false
    const ro = new ResizeObserver(entries => {
      for (const entry of entries) {
        svgW = Math.max(320, entry.contentRect.width)
        svgH = Math.max(420, entry.contentRect.height)
        if (!fitted) {
          fitted = true
          fitView()
        }
      }
    })
    if (svgEl) ro.observe(svgEl)
    scheduleLoop()
    return () => {
      running = false
      cancelAnimationFrame(rafId)
      ro.disconnect()
    }
  })

  // Filtered nodes & edges
  const matchingNodeIds = $derived.by(() => {
    const q = query.trim().toLowerCase()
    const s = new Set<string>()
    for (const n of allNodes) {
      if (!enabledKinds[n.kind]) continue
      const lbl = (n.label ?? '').toLowerCase()
      if (q && !lbl.includes(q) && !n.id.toLowerCase().includes(q) && !n.kind.toLowerCase().includes(q)) {
        continue
      }
      s.add(n.id)
    }
    return s
  })

  const visibleEdges = $derived(
    allEdges.filter(e => {
      if (statusFilter !== 'all' && e.statusTag !== statusFilter) return false
      if (edgeKindFilter !== 'all' && e.kind !== edgeKindFilter) return false
      return matchingNodeIds.has(e.src) && matchingNodeIds.has(e.dst)
    }),
  )

  const visibleNodeIds = $derived.by(() => {
    if (statusFilter === 'all' && edgeKindFilter === 'all') return matchingNodeIds
    const s = new Set<string>()
    for (const e of visibleEdges) {
      s.add(e.src)
      s.add(e.dst)
      if (e.codecId && matchingNodeIds.has(e.codecId)) s.add(e.codecId)
    }
    return s
  })

  const kindCounts = $derived.by(() => {
    const c: Record<string, number> = {}
    for (const k of ALL_KINDS) c[k] = 0
    for (const n of allNodes) c[n.kind] = (c[n.kind] ?? 0) + 1
    return c
  })

  const statusCounts = $derived({
    all: allEdges.length,
    proved_by: data.audit.provedEdges.length,
    refuted: data.audit.refutedEdges.length,
    open: data.audit.openEdges.length,
    anchor: data.audit.anchorEdges.length,
  })

  const isCorePreset = $derived(
    enabledKinds.checker && enabledKinds.machine && enabledKinds.term &&
    enabledKinds.view_code && enabledKinds.codec && !enabledKinds.source && !enabledKinds.elab,
  )
  const isAllPreset = $derived(ALL_KINDS.every(k => enabledKinds[k]))

  function applyPreset(mode: 'core' | 'all') {
    for (const k of ALL_KINDS) {
      enabledKinds[k] = mode === 'all' ? true : (k !== 'source' && k !== 'elab')
    }
    reheat(0.35)
    requestAnimationFrame(() => fitView())
  }

  // Parallel / bidirectional edge index
  const pairGroups = new Map<string, string[]>()
  for (const e of allEdges) {
    const key = e.src < e.dst ? `${e.src}|${e.dst}` : `${e.dst}|${e.src}`
    const arr = pairGroups.get(key) ?? []
    arr.push(e.id)
    pairGroups.set(key, arr)
  }

  interface EdgeGeom {
    d: string
    midX: number
    midY: number
  }

  function edgeGeom(e: EdgeData): EdgeGeom | null {
    const a = simById.get(e.src)
    const b = simById.get(e.dst)
    if (!a || !b) return null
    const dx = b.x - a.x
    const dy = b.y - a.y
    const dist = Math.hypot(dx, dy) || 1
    const ux = dx / dist
    const uy = dy / dist
    const startPad = a.r + 4
    const endPad = b.r + 10
    const x1 = a.x + ux * startPad
    const y1 = a.y + uy * startPad
    const x2 = b.x - ux * endPad
    const y2 = b.y - uy * endPad

    const key = e.src < e.dst ? `${e.src}|${e.dst}` : `${e.dst}|${e.src}`
    const group = pairGroups.get(key) ?? [e.id]
    const idx = group.indexOf(e.id)
    // Gentle curvature even for single edges so lines don't bisect intermediate nodes; wider separation for pairs
    const bend =
      group.length === 1
        ? Math.min(18, dist * 0.08) * (e.src < e.dst ? 1 : -1)
        : 28 * (Math.floor(idx / 2) + 1) * (idx % 2 === 0 ? 1 : -1)
    const cx = (x1 + x2) / 2 - uy * bend
    const cy = (y1 + y2) / 2 + ux * bend
    // Point at t = 0.5 on quadratic Bezier
    const midX = 0.25 * x1 + 0.5 * cx + 0.25 * x2
    const midY = 0.25 * y1 + 0.5 * cy + 0.25 * y2
    return { d: `M ${x1} ${y1} Q ${cx} ${cy} ${x2} ${y2}`, midX, midY }
  }

  // Pointer interactions: NEVER pin a node on click! Only hold while dragging, then release (unless Shift-dragged).
  let dragNodeId = $state<string | null>(null)
  let dragPrevPinned = false
  let dragMoved = false
  let dragStartClientX = 0
  let dragStartClientY = 0
  let panning = $state(false)
  let panStartX = 0
  let panStartY = 0
  let panOrigX = 0
  let panOrigY = 0

  function clientToWorld(clientX: number, clientY: number): { x: number; y: number } {
    const rect = svgEl?.getBoundingClientRect()
    if (!rect) return { x: 0, y: 0 }
    const sx = clientX - rect.left - svgW / 2
    const sy = clientY - rect.top - svgH / 2
    return { x: sx / zoom - viewX, y: sy / zoom - viewY }
  }

  function onNodePointerDown(ev: PointerEvent, id: string) {
    ev.stopPropagation()
    const n = simById.get(id)
    if (!n) return
    dragNodeId = id
    dragPrevPinned = n.pinned
    dragMoved = false
    dragStartClientX = ev.clientX
    dragStartClientY = ev.clientY
    ;(ev.currentTarget as Element).setPointerCapture(ev.pointerId)
  }

  function onSvgPointerDown(ev: PointerEvent) {
    if ((ev.target as Element).closest('.node-g, .edge-hit')) return
    panning = true
    dragMoved = false
    panStartX = ev.clientX
    panStartY = ev.clientY
    panOrigX = viewX
    panOrigY = viewY
    svgEl?.setPointerCapture(ev.pointerId)
  }

  function onSvgPointerMove(ev: PointerEvent) {
    if (dragNodeId) {
      const dist = Math.hypot(ev.clientX - dragStartClientX, ev.clientY - dragStartClientY)
      if (!dragMoved && dist < 4) return
      dragMoved = true
      const n = simById.get(dragNodeId)
      if (n) {
        n.pinned = true
        const w = clientToWorld(ev.clientX, ev.clientY)
        n.x = w.x
        n.y = w.y
        n.vx = 0
        n.vy = 0
        reheat(0.45)
        tick++
      }
      return
    }
    if (panning) {
      const dx = ev.clientX - panStartX
      const dy = ev.clientY - panStartY
      if (Math.hypot(dx, dy) > 3) dragMoved = true
      viewX = panOrigX + dx / zoom
      viewY = panOrigY + dy / zoom
    }
  }

  function onSvgPointerUp(ev: PointerEvent) {
    if (dragNodeId) {
      const id = dragNodeId
      const n = simById.get(id)
      dragNodeId = null
      if (!dragMoved) {
        // Pure click: NEVER pin the node; just select/inspect it!
        if (n) n.pinned = dragPrevPinned
        selectNode(id)
      } else if (n) {
        // Release after drag unless Shift is held (or it was already pinned)
        n.pinned = ev.shiftKey ? true : dragPrevPinned
        reheat(0.3)
        tick++
      }
    }
    if (panning) {
      panning = false
      if (!dragMoved) {
        selectedNodeId = null
        selectedEdgeId = null
      }
    }
  }

  // Cursor-anchored smooth zoom!
  function zoomAt(factor: number, clientX?: number, clientY?: number) {
    const nextZoom = Math.max(0.22, Math.min(4.0, +(zoom * factor).toFixed(4)))
    if (nextZoom === zoom) return
    if (clientX !== undefined && clientY !== undefined && svgEl) {
      const rect = svgEl.getBoundingClientRect()
      const sx = clientX - rect.left - svgW / 2
      const sy = clientY - rect.top - svgH / 2
      // Keep world point (wx, wy) pinned under the cursor
      const wx = sx / zoom - viewX
      const wy = sy / zoom - viewY
      zoom = nextZoom
      viewX = sx / zoom - wx
      viewY = sy / zoom - wy
    } else {
      zoom = nextZoom
    }
  }

  function onWheel(ev: WheelEvent) {
    ev.preventDefault()
    // Clamp deltaY so fast trackpad flings & mouse wheel clicks both feel silky
    const dy = Math.max(-160, Math.min(160, ev.deltaY))
    const factor = Math.exp(-dy * 0.0018)
    zoomAt(factor, ev.clientX, ev.clientY)
  }

  function fitView() {
    let minX = Infinity, maxX = -Infinity, minY = Infinity, maxY = -Infinity
    let count = 0
    for (const n of simNodes) {
      if (!visibleNodeIds.has(n.id)) continue
      minX = Math.min(minX, n.x)
      maxX = Math.max(maxX, n.x)
      minY = Math.min(minY, n.y)
      maxY = Math.max(maxY, n.y)
      count++
    }
    if (count === 0) { viewX = 0; viewY = 0; zoom = 1; return }
    const cx = (minX + maxX) / 2
    const cy = (minY + maxY) / 2
    const spanX = Math.max(320, maxX - minX + 280)
    const spanY = Math.max(260, maxY - minY + 290)
    zoom = Math.max(0.35, Math.min(1.45, Math.min(svgW / spanX, svgH / spanY)))
    viewX = -cx
    viewY = -cy + 30 / zoom
  }

  function focusNode(id: string) {
    const n = simById.get(id)
    if (!n) return
    selectedEdgeId = null
    selectedNodeId = id
    zoom = Math.max(zoom, 1.15)
    viewX = -n.x
    viewY = -n.y
  }

  function togglePinSelected() {
    if (!selectedNode) return
    selectedNode.pinned = !selectedNode.pinned
    if (!selectedNode.pinned) reheat(0.45)
    tick++
  }

  function selectNode(id: string) {
    selectedEdgeId = null
    selectedNodeId = selectedNodeId === id ? null : id
  }

  function selectEdge(id: string) {
    selectedNodeId = null
    selectedEdgeId = selectedEdgeId === id ? null : id
  }

  function toggleKind(k: string) {
    enabledKinds[k] = !enabledKinds[k]
    reheat(0.3)
  }

  function statusColor(tag: string): string {
    if (tag === 'proved_by') return 'var(--ok)'
    if (tag === 'refuted') return 'var(--err)'
    if (tag === 'open') return 'var(--warn)'
    return 'var(--accent-2)'
  }

  function statusLabel(tag: string): string {
    if (tag === 'proved_by') return 'ProvedBy'
    if (tag === 'refuted') return 'Refuted'
    if (tag === 'open') return 'Open'
    return 'Anchor'
  }

  const focusNodeId = $derived(hoveredNodeId ?? selectedNodeId)
  const focusEdgeId = $derived(hoveredEdgeId ?? selectedEdgeId)
  const isEdgeHighlighted = (e: EdgeData) =>
    focusEdgeId === e.id || (focusNodeId !== null && (e.src === focusNodeId || e.dst === focusNodeId))

  const selectedNode = $derived(selectedNodeId ? simById.get(selectedNodeId) ?? null : null)
  const selectedEdge = $derived(selectedEdgeId ? allEdges.find(e => e.id === selectedEdgeId) ?? null : null)
</script>

<svelte:head>
  <title>Status Graph · disp</title>
  <meta
    name="description"
    content="Interactive force-directed epistemic graph of Disp checkers, evaluators, terms, refinements, and trust anchors."
  />
</svelte:head>

<div class="graph-viewport">
  <!-- Full-bleed force-directed graph -->
  <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
  <svg
    bind:this={svgEl}
    class="graph-svg"
    class:grabbing={panning || dragNodeId !== null}
    role="application"
    aria-label="Force-directed Disp trust graph"
    onpointerdown={onSvgPointerDown}
    onpointermove={onSvgPointerMove}
    onpointerup={onSvgPointerUp}
    onpointercancel={onSvgPointerUp}
    onwheel={onWheel}
  >
    <defs>
      {#each [
        ['proved_by', 'var(--ok)'],
        ['refuted', 'var(--err)'],
        ['open', 'var(--warn)'],
        ['anchor', 'var(--accent-2)'],
      ] as [tag, col]}
        <marker
          id={`arrow-${tag}`}
          viewBox="0 0 12 12"
          refX="10"
          refY="6"
          markerWidth="8.5"
          markerHeight="8.5"
          markerUnits="userSpaceOnUse"
          orient="auto"
        >
          <path d="M 1 1.5 L 11 6 L 1 10.5 L 3.4 6 z" fill={col} />
        </marker>
      {/each}
    </defs>

    <!-- Reactive SVG world group (updates in-place via `tick` without remounting nodes) -->
    <g transform={`translate(${svgW / 2}, ${svgH / 2}) scale(${zoom}) translate(${viewX}, ${viewY})`}>
      <!-- Subtle codec tethers -->
      {#each codecLinks as cl}
        {#if visibleNodeIds.has(cl.src) && visibleNodeIds.has(cl.dst) && visibleEdges.some(e => e.id === cl.edgeId)}
          {@const a = simById.get(cl.src)}
          {@const b = simById.get(cl.dst)}
          {#if a && b}
            <line x1={a.x} y1={a.y} x2={b.x} y2={b.y} class="codec-link" />
          {/if}
        {/if}
      {/each}

      <!-- Directed epistemic edges -->
      {#each visibleEdges as e (e.id)}
        {@const g = tick >= 0 ? edgeGeom(e) : null}
        {@const hi = isEdgeHighlighted(e)}
        {@const dimmed = (focusNodeId !== null || focusEdgeId !== null) && !hi}
        {#if g}
          <g class="edge-g" class:dimmed>
            <path
              d={g.d}
              fill="none"
              stroke="transparent"
              stroke-width="16"
              class="edge-hit"
              role="button"
              tabindex="0"
              aria-label={`${e.kind} (${e.statusTag})`}
              onclick={ev => { ev.stopPropagation(); selectEdge(e.id) }}
              onmouseenter={() => { hoveredEdgeId = e.id }}
              onmouseleave={() => { if (hoveredEdgeId === e.id) hoveredEdgeId = null }}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectEdge(e.id) } }}
            />
            <!-- Subtle bg halo makes crossing arrows easy to read -->
            <path d={g.d} fill="none" class="edge-halo" stroke-width={hi ? 6 : 4.2} />
            <path
              d={g.d}
              fill="none"
              stroke={statusColor(e.statusTag)}
              stroke-width={hi ? 3.0 : 1.85}
              stroke-dasharray={e.statusTag === 'refuted' ? '6 4' : e.statusTag === 'open' ? '2.5 4.5' : undefined}
              marker-end={`url(#arrow-${e.statusTag})`}
              class="edge-line"
            />
            {#if hi}
              <g transform={`translate(${g.midX}, ${g.midY})`} class="edge-tag">
                <rect x="-34" y="-9" width="68" height="18" rx="9" class="edge-tag-bg" />
                <text y="3.5" text-anchor="middle" class="edge-tag-txt" fill={statusColor(e.statusTag)}>
                  {e.kind}
                </text>
              </g>
            {/if}
          </g>
        {/if}
      {/each}

      <!-- Force-directed nodes with per-kind icons -->
      {#each simNodes as n (n.id)}
        {#if visibleNodeIds.has(n.id)}
          {@const col = KIND_META[n.kind]?.color ?? '#64748b'}
          {@const sel = selectedNodeId === n.id}
          {@const isExtAnchor = n.kind === 'checker' && n.implTag === 'external' && !n.label.startsWith('disp-kernel:')}
          {@const connected =
            focusNodeId === null ||
            focusNodeId === n.id ||
            visibleEdges.some(e => (e.src === focusNodeId && e.dst === n.id) || (e.dst === focusNodeId && e.src === n.id))}
          {@const nx = tick >= 0 ? n.x : n.x}
          {@const ny = tick >= 0 ? n.y : n.y}
          <g
            class="node-g"
            class:selected={sel}
            class:dimmed={focusNodeId !== null && !connected}
            transform={`translate(${nx}, ${ny})`}
            role="button"
            tabindex="0"
            aria-label={`${n.label} (${n.kind})`}
            onpointerdown={ev => onNodePointerDown(ev, n.id)}
            onmouseenter={() => { hoveredNodeId = n.id }}
            onmouseleave={() => { if (hoveredNodeId === n.id) hoveredNodeId = null }}
            onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectNode(n.id) } }}
          >
            {#if !n.sound}
              <circle r={n.r + 5.5} class="unsound-ring" />
            {/if}
            {#if n.isAnchor}
              <circle r={n.r + 4.5} class="anchor-ring" stroke={col} />
            {/if}
            {#if sel}
              <circle r={n.r + 6.5} class="sel-ring" />
            {/if}
            <circle r={n.r} fill={col} class="node-dot" class:pinned={n.pinned} />

            <!-- Crisp minimal vector icon per kind -->
            <g class="node-icon" transform={`scale(${n.r / 15})`}>
              {#if isExtAnchor}
                <!-- Anchor glyph -->
                <circle cx="0" cy="-4.5" r="2" />
                <path d="M 0 -2.5 L 0 5.5 M -4.5 1.5 Q 0 6.5 4.5 1.5 M -3 -1 L 3 -1" />
              {:else if n.kind === 'checker'}
                <!-- Shield + check glyph -->
                <path d="M 0 -6 L 5 -3.8 L 4.4 1.5 Q 3.6 4.8 0 6.3 Q -3.6 4.8 -4.4 1.5 L -5 -3.8 Z" />
                <path d="M -2.2 0.2 L -0.4 2.1 L 2.8 -1.6" />
              {:else if n.kind === 'machine'}
                <!-- CPU chip glyph -->
                <rect x="-4" y="-4" width="8" height="8" rx="1.4" />
                <path d="M -2 -6.2 L -2 -4 M 2 -6.2 L 2 -4 M -2 4 L -2 6.2 M 2 4 L 2 6.2 M -6.2 -2 L -4 -2 M -6.2 2 L -4 2 M 4 -2 L 6.2 -2 M 4 2 L 6.2 2" />
              {:else if n.kind === 'term'}
                <!-- Tree calculus fork glyph -->
                <path d="M 0 5.5 L 0 0.5 M 0 0.5 L -4.2 -4.2 M 0 0.5 L 4.2 -4.2" />
                <circle cx="-4.2" cy="-4.2" r="1.4" fill="currentColor" stroke="none" />
                <circle cx="4.2" cy="-4.2" r="1.4" fill="currentColor" stroke="none" />
              {:else if n.kind === 'view_code'}
                <!-- Lightning bolt (compiled fast view) -->
                <path d="M 1.2 -5.8 L -3.8 0.5 L 0.2 0.5 L -1.2 5.8 L 3.8 -0.5 L -0.2 -0.5 Z" />
              {:else if n.kind === 'codec'}
                <!-- Bidirectional bridge arrows -->
                <path d="M -5 -2 L 5 -2 M 2.5 -4.4 L 5 -2 L 2.5 0.4 M 5 2 L -5 2 M -2.5 -0.4 L -5 2 L -2.5 4.4" />
              {:else if n.kind === 'source'}
                <!-- Document glyph -->
                <path d="M -3.8 -5.5 L 1.4 -5.5 L 4 -2.8 L 4 5.5 L -3.8 5.5 Z M -1.8 0 L 2 0 M -1.8 2.6 L 1.2 2.6" />
              {:else}
                <!-- Layered snapshot glyph (elab) -->
                <path d="M 0 -5 L 5 -2.2 L 0 0.6 L -5 -2.2 Z M -5 1 L 0 3.8 L 5 1 M -5 3.6 L 0 6.2 L 5 3.6" />
              {/if}
            </g>

            {#if showLabels || sel || hoveredNodeId === n.id}
              <text
                x={n.r + 7}
                y={4}
                class="node-label"
                class:strong={sel || hoveredNodeId === n.id || n.isAnchor || n.label === 'H_FULL' || n.label === 'disp:Machine'}
              >
                {n.label}
              </text>
            {/if}
          </g>
        {/if}
      {/each}
    </g>
  </svg>

  <!-- Floating top filter controls -->
  <div class="hud-top">
    <div class="hud-row">
      <input
        type="search"
        class="search"
        placeholder="Search nodes…"
        aria-label="Filter graph nodes"
        bind:value={query}
      />

      <div class="chip-group" role="group" aria-label="View scope">
        <button type="button" class="chip" class:active={isCorePreset} onclick={() => applyPreset('core')}>
          Core
        </button>
        <button type="button" class="chip" class:active={isAllPreset} onclick={() => applyPreset('all')}>
          All ({allNodes.length})
        </button>
      </div>

      <div class="chip-group" role="group" aria-label="Filter by edge status">
        <button type="button" class="chip" data-status="all" class:active={statusFilter === 'all'} onclick={() => (statusFilter = 'all')}>
          All ({statusCounts.all})
        </button>
        <button type="button" class="chip" data-status="proved_by" class:active={statusFilter === 'proved_by'} onclick={() => (statusFilter = 'proved_by')}>
          <span class="sw" style="background:var(--ok)"></span>Proved ({statusCounts.proved_by})
        </button>
        <button type="button" class="chip" data-status="refuted" class:active={statusFilter === 'refuted'} onclick={() => (statusFilter = 'refuted')}>
          <span class="sw" style="background:var(--err)"></span>Refuted ({statusCounts.refuted})
        </button>
        <button type="button" class="chip" data-status="open" class:active={statusFilter === 'open'} onclick={() => (statusFilter = 'open')}>
          <span class="sw" style="background:var(--warn)"></span>Open ({statusCounts.open})
        </button>
        <button type="button" class="chip" data-status="anchor" class:active={statusFilter === 'anchor'} onclick={() => (statusFilter = 'anchor')}>
          <span class="sw" style="background:var(--accent-2)"></span>Anchor ({statusCounts.anchor})
        </button>
      </div>
    </div>

    <div class="hud-row">
      <div class="chip-group" role="group" aria-label="Toggle node kinds">
        {#each ALL_KINDS as k}
          {@const meta = KIND_META[k]!}
          <button
            type="button"
            class="chip kind-chip"
            data-kind={k}
            class:active={enabledKinds[k]}
            title={meta.desc}
            onclick={() => toggleKind(k)}
          >
            <span class="sw" style={`background:${meta.color}`}></span>
            {meta.label}
            <span class="cnt">{kindCounts[k]}</span>
          </button>
        {/each}
      </div>

      <div class="chip-group" role="group" aria-label="Filter by edge kind">
        <button type="button" class="chip" class:active={edgeKindFilter === 'all'} onclick={() => (edgeKindFilter = 'all')}>
          all edges
        </button>
        {#each ALL_EDGE_KINDS as ek}
          <button type="button" class="chip" class:active={edgeKindFilter === ek} title={EDGE_KIND_DESC[ek]} onclick={() => (edgeKindFilter = ek)}>
            {ek}
          </button>
        {/each}
      </div>
    </div>
  </div>

  <!-- Floating bottom-left controls -->
  <div class="hud-bottom">
    <span class="audit-pill" class:ok={data.audit.acyclic} class:err={!data.audit.acyclic}>
      {data.audit.acyclic ? 'Acyclic' : 'Cycle!'} · {visibleNodeIds.size}/{allNodes.length}n · {visibleEdges.length}/{allEdges.length}e · {Math.round(zoom * 100)}%
    </span>
    <div class="ctrl-group">
      <button type="button" class="ctrl" onclick={() => zoomAt(1.25)} title="Zoom in">+</button>
      <button type="button" class="ctrl" onclick={() => zoomAt(0.8)} title="Zoom out">−</button>
      <button type="button" class="ctrl" onclick={fitView} title="Fit visible graph">Fit</button>
      <button type="button" class="ctrl" onclick={() => reheat(0.85)} title="Re-heat physics layout">Shake</button>
      <button type="button" class="ctrl" class:active={showLabels} onclick={() => (showLabels = !showLabels)} title="Toggle labels">Labels</button>
      <button type="button" class="ctrl" class:active={showHelp} onclick={() => (showHelp = !showHelp)} title="Legend & controls">?</button>
    </div>
    <span class="hint">click any node or arrow to inspect · scroll to zoom at cursor · shift-drag to pin</span>
  </div>

  <!-- Collapsible legend popover -->
  {#if showHelp}
    <div class="help-card" role="dialog" aria-label="Graph legend">
      <div class="help-head">
        <strong>Legend</strong>
        <button type="button" class="close-inline" onclick={() => (showHelp = false)}>×</button>
      </div>
      <div class="help-grid">
        <div>
          <div class="help-sub">Node types</div>
          {#each ALL_KINDS as k}
            <div class="help-item">
              <span class="sw" style={`background:${KIND_META[k]!.color}`}></span>
              <span class="mono">{k}</span> — {KIND_META[k]!.desc}
            </div>
          {/each}
        </div>
        <div>
          <div class="help-sub">Arrows</div>
          <div class="help-item"><span class="sw" style="background:var(--ok)"></span><strong>ProvedBy</strong> — {STATUS_DESC.proved_by}</div>
          <div class="help-item"><span class="sw" style="background:var(--err)"></span><strong>Refuted</strong> — {STATUS_DESC.refuted}</div>
          <div class="help-item"><span class="sw" style="background:var(--warn)"></span><strong>Open</strong> — {STATUS_DESC.open}</div>
          <div class="help-item"><span class="sw" style="background:var(--accent-2)"></span><strong>Anchor</strong> — {STATUS_DESC.anchor}</div>
        </div>
      </div>
    </div>
  {/if}

  <!-- Contextual floating inspector (opens on click of any node or edge) -->
  {#if selectedNode || selectedEdge}
    <aside class="inspector" aria-label="Selection inspector">
      <button
        type="button"
        class="close-btn"
        aria-label="Close inspector"
        onclick={() => { selectedNodeId = null; selectedEdgeId = null }}
      >×</button>

      {#if selectedNode}
        <div class="insp-head">
          <span class="tag">
            <span class="sw" style={`background:${KIND_META[selectedNode.kind]?.color ?? '#64748b'}`}></span>
            {selectedNode.kind}
          </span>
          <span class="badge" class:ok={selectedNode.sound} class:err={!selectedNode.sound}>
            {selectedNode.sound ? 'Sound' : 'Refuted / Unsound'}
          </span>
        </div>
        <h3>{selectedNode.label}</h3>
        <p class="insp-desc">{describeNode(selectedNode)}</p>

        <div class="insp-actions">
          <button type="button" class="mini-btn" onclick={() => focusNode(selectedNode.id)}>Center</button>
          <button type="button" class="mini-btn" onclick={togglePinSelected}>
            {selectedNode.pinned ? 'Unpin' : 'Pin position'}
          </button>
        </div>

        <dl class="kv">
          <dt>Merkle ID</dt>
          <dd class="mono">{selectedNode.shortId}…</dd>
          {#if selectedNode.implTag}
            <dt>Impl</dt>
            <dd class="mono">{selectedNode.implTag}</dd>
          {/if}
          {#if selectedNode.blobFormat}
            <dt>Blob</dt>
            <dd class="mono">
              .{selectedNode.blobFormat}{selectedNode.gzipped ? '.gz' : ''}
              {#if selectedNode.byteLen} ({selectedNode.byteLen.toLocaleString()} B){/if}
            </dd>
          {/if}
          {#if selectedNode.logicalAnchors.length > 0}
            <dt>Logical Anchors</dt>
            <dd>{selectedNode.logicalAnchors.map(id => simById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
          {/if}
          {#if selectedNode.executionAnchors.length > 0}
            <dt>Exec Anchors</dt>
            <dd>{selectedNode.executionAnchors.map(id => simById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
          {/if}
        </dl>

        <h4>Connected Edges ({allEdges.filter(e => e.src === selectedNode.id || e.dst === selectedNode.id).length})</h4>
        <ul class="edge-list">
          {#each allEdges.filter(e => e.src === selectedNode.id || e.dst === selectedNode.id) as ce}
            {@const isOut = ce.src === selectedNode.id}
            {@const other = simById.get(isOut ? ce.dst : ce.src)}
            <li class="edge-row">
              <button type="button" class="edge-btn" onclick={() => selectEdge(ce.id)} title="Inspect this arrow">
                <span class="sw" style={`background:${statusColor(ce.statusTag)}`}></span>
                <span class="mono">{isOut ? '→' : '←'} {ce.kind}</span>
                <span class="peer">{other?.label ?? 'unknown'}</span>
              </button>
              {#if other}
                <button type="button" class="jump-btn" onclick={() => focusNode(other.id)} title={`Jump to ${other.label}`}>↗</button>
              {/if}
            </li>
          {/each}
        </ul>
      {:else if selectedEdge}
        {@const srcNode = simById.get(selectedEdge.src)}
        {@const dstNode = simById.get(selectedEdge.dst)}
        <div class="insp-head">
          <span class="tag">{selectedEdge.kind}</span>
          <span class="badge" style={`color:${statusColor(selectedEdge.statusTag)}`}>
            {statusLabel(selectedEdge.statusTag)}
          </span>
        </div>
        <h3 class="edge-title">
          {srcNode?.label ?? selectedEdge.src.slice(0, 8)} → {dstNode?.label ?? selectedEdge.dst.slice(0, 8)}
        </h3>
        <p class="insp-desc">
          {EDGE_KIND_DESC[selectedEdge.kind] ?? ''} {STATUS_DESC[selectedEdge.statusTag] ?? ''}
        </p>

        <div class="insp-actions">
          {#if srcNode}
            <button type="button" class="mini-btn" onclick={() => focusNode(srcNode.id)}>From: {srcNode.label}</button>
          {/if}
          {#if dstNode}
            <button type="button" class="mini-btn" onclick={() => focusNode(dstNode.id)}>To: {dstNode.label}</button>
          {/if}
        </div>

        <dl class="kv">
          <dt>Edge ID</dt>
          <dd class="mono">{selectedEdge.id.slice(0, 12)}…</dd>
          <dt>Audit</dt>
          <dd>{selectedEdge.sound ? 'valid under Gödel–Löb audit' : 'blocked / refuted'}</dd>
          {#if 'certName' in selectedEdge.statusDetail && selectedEdge.statusDetail.certName}
            <dt>Certificate</dt>
            <dd class="mono">{selectedEdge.statusDetail.certName}</dd>
          {/if}
          {#if 'testsPassed' in selectedEdge.statusDetail}
            <dt>Tests Passed</dt>
            <dd class="mono">{selectedEdge.statusDetail.testsPassed}</dd>
          {/if}
          {#if 'note' in selectedEdge.statusDetail && selectedEdge.statusDetail.note}
            <dt>Note</dt>
            <dd>{selectedEdge.statusDetail.note}</dd>
          {/if}
          {#if selectedEdge.metrics}
            <dt>Metrics</dt>
            <dd class="mono">{Object.entries(selectedEdge.metrics).map(([k, v]) => `${k}=${v}`).join(', ')}</dd>
          {/if}
          {#if selectedEdge.logicalAnchors.length > 0}
            <dt>Logical Anchors</dt>
            <dd>{selectedEdge.logicalAnchors.map(id => simById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
          {/if}
          {#if selectedEdge.executionAnchors.length > 0}
            <dt>Exec Anchors</dt>
            <dd>{selectedEdge.executionAnchors.map(id => simById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
          {/if}
        </dl>
      {/if}
    </aside>
  {/if}
</div>

<style>
  .graph-viewport {
    position: relative;
    width: 100%;
    height: calc(100dvh - 58px);
    min-height: 580px;
    overflow: hidden;
    background:
      radial-gradient(circle at 1px 1px, color-mix(in oklab, var(--border-strong) 42%, transparent) 1px, transparent 0);
    background-size: 24px 24px;
    background-color: var(--bg);
  }

  .graph-svg {
    width: 100%;
    height: 100%;
    display: block;
    cursor: grab;
    touch-action: none;
    user-select: none;
  }
  .graph-svg.grabbing { cursor: grabbing; }

  .codec-link {
    stroke: var(--fg-faint);
    stroke-width: 1.2;
    stroke-dasharray: 2.5 4;
    opacity: 0.6;
    pointer-events: none;
  }

  .edge-g { transition: opacity 0.14s ease; }
  .edge-g.dimmed { opacity: 0.11; }
  .edge-hit { cursor: pointer; outline: none; }
  .edge-halo { stroke: var(--bg); opacity: 0.72; pointer-events: none; }
  .edge-line { pointer-events: none; }
  .edge-tag { pointer-events: none; }
  .edge-tag-bg { fill: var(--bg-elev); stroke: var(--border-strong); stroke-width: 1; }
  .edge-tag-txt { font-family: var(--font-mono); font-size: 9.5px; font-weight: 600; }

  .node-g { cursor: pointer; outline: none; transition: opacity 0.14s ease; }
  .node-g.dimmed { opacity: 0.16; }
  .node-dot { stroke: var(--bg); stroke-width: 2.2; }
  .node-dot.pinned { stroke: var(--fg); stroke-width: 2.6; }
  .node-icon {
    fill: none;
    stroke: #ffffff;
    stroke-width: 1.55;
    stroke-linecap: round;
    stroke-linejoin: round;
    color: #ffffff;
    pointer-events: none;
  }
  .anchor-ring { fill: none; stroke-width: 1.7; opacity: 0.55; }
  .unsound-ring { fill: none; stroke: var(--err); stroke-width: 2; stroke-dasharray: 3.5 2.5; }
  .sel-ring { fill: none; stroke: var(--fg); stroke-width: 2.2; opacity: 0.85; }
  .node-label {
    fill: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 11.2px;
    paint-order: stroke;
    stroke: var(--bg);
    stroke-width: 4px;
    stroke-linejoin: round;
    cursor: pointer;
  }
  .node-label.strong { fill: var(--fg); font-weight: 600; font-size: 11.8px; }

  /* Floating HUD */
  .hud-top {
    position: absolute;
    top: 0.75rem;
    left: 0.85rem;
    right: 0.85rem;
    display: flex;
    flex-direction: column;
    gap: 0.42rem;
    pointer-events: none;
  }
  .hud-row { display: flex; flex-wrap: wrap; align-items: center; gap: 0.42rem; }
  .hud-row > * { pointer-events: auto; }

  .search {
    width: 11.5rem;
    padding: 0.34rem 0.68rem;
    border-radius: 999px;
    border: 1px solid var(--border-strong);
    background: color-mix(in oklab, var(--bg-elev) 90%, transparent);
    backdrop-filter: blur(8px);
    color: var(--fg);
    font: inherit;
    font-size: 0.8rem;
    outline: none;
  }
  .search:focus { border-color: var(--accent); }

  .chip-group {
    display: flex;
    flex-wrap: wrap;
    gap: 0.2rem;
    padding: 0.2rem;
    border-radius: 999px;
    border: 1px solid var(--border);
    background: color-mix(in oklab, var(--bg-elev) 88%, transparent);
    backdrop-filter: blur(8px);
  }
  .chip {
    display: inline-flex;
    align-items: center;
    gap: 0.32rem;
    border: none;
    background: transparent;
    color: var(--fg-muted);
    font: inherit;
    font-size: 0.76rem;
    padding: 0.22rem 0.56rem;
    border-radius: 999px;
    cursor: pointer;
    transition: background 0.12s ease, color 0.12s ease, opacity 0.12s ease;
  }
  .chip:hover { color: var(--fg); }
  .chip.active { background: var(--bg-panel); color: var(--fg); font-weight: 600; }
  .kind-chip:not(.active) { opacity: 0.42; }
  .cnt { font-family: var(--font-mono); font-size: 0.68rem; color: var(--fg-faint); }
  .sw { display: inline-block; width: 8px; height: 8px; border-radius: 50%; flex-shrink: 0; }

  .hud-bottom {
    position: absolute;
    left: 0.85rem;
    bottom: 0.85rem;
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.48rem;
    pointer-events: none;
  }
  .hud-bottom > * { pointer-events: auto; }

  .audit-pill {
    font-family: var(--font-mono);
    font-size: 0.74rem;
    padding: 0.28rem 0.65rem;
    border-radius: 999px;
    border: 1px solid var(--border);
    background: color-mix(in oklab, var(--bg-elev) 90%, transparent);
    backdrop-filter: blur(8px);
  }
  .ok { color: var(--ok); }
  .err { color: var(--err); }

  .ctrl-group {
    display: flex;
    gap: 0.2rem;
    padding: 0.18rem;
    border-radius: 999px;
    border: 1px solid var(--border);
    background: color-mix(in oklab, var(--bg-elev) 90%, transparent);
    backdrop-filter: blur(8px);
  }
  .ctrl {
    border: none;
    background: transparent;
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.74rem;
    padding: 0.22rem 0.55rem;
    border-radius: 999px;
    cursor: pointer;
  }
  .ctrl:hover, .ctrl.active { color: var(--fg); background: var(--bg-panel); }
  .hint { font-size: 0.73rem; color: var(--fg-faint); pointer-events: none; }

  /* Legend popover */
  .help-card {
    position: absolute;
    left: 0.85rem;
    bottom: 3.3rem;
    width: min(36rem, calc(100vw - 1.7rem));
    border: 1px solid var(--border-strong);
    border-radius: var(--radius);
    background: color-mix(in oklab, var(--bg-elev) 96%, transparent);
    backdrop-filter: blur(10px);
    padding: 0.85rem 1rem;
    box-shadow: 0 8px 28px rgba(0, 0, 0, 0.14);
    font-size: 0.78rem;
  }
  .help-head { display: flex; justify-content: space-between; align-items: center; margin-bottom: 0.55rem; }
  .close-inline { border: none; background: transparent; color: var(--fg-muted); font-size: 1.1rem; cursor: pointer; }
  .help-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 0.9rem; }
  @media (max-width: 680px) { .help-grid { grid-template-columns: 1fr; } }
  .help-sub { font-size: 0.7rem; text-transform: uppercase; letter-spacing: 0.04em; color: var(--fg-faint); margin-bottom: 0.35rem; }
  .help-item { display: flex; align-items: baseline; gap: 0.4rem; margin-bottom: 0.28rem; color: var(--fg-muted); line-height: 1.35; }

  /* Contextual Inspector Drawer */
  .inspector {
    position: absolute;
    right: 0.9rem;
    bottom: 0.9rem;
    width: min(22.5rem, calc(100vw - 1.8rem));
    max-height: calc(100% - 7.5rem);
    overflow-y: auto;
    border: 1px solid var(--border-strong);
    border-radius: var(--radius);
    background: color-mix(in oklab, var(--bg-elev) 95%, transparent);
    backdrop-filter: blur(10px);
    padding: 0.95rem 1.05rem;
    box-shadow: 0 10px 30px rgba(0, 0, 0, 0.14);
  }
  .close-btn {
    position: absolute;
    top: 0.55rem;
    right: 0.6rem;
    border: none;
    background: transparent;
    color: var(--fg-muted);
    font-size: 1.15rem;
    line-height: 1;
    cursor: pointer;
    padding: 0.15rem 0.35rem;
    border-radius: 6px;
  }
  .close-btn:hover { color: var(--fg); background: var(--bg-panel); }

  .insp-head { display: flex; align-items: center; gap: 0.55rem; margin-bottom: 0.4rem; padding-right: 1.5rem; }
  .tag {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    padding: 0.14rem 0.5rem;
    border-radius: 999px;
    background: var(--bg-panel);
    border: 1px solid var(--border);
    color: var(--fg-muted);
  }
  .badge { font-size: 0.76rem; font-weight: 600; }
  .inspector h3 { margin: 0.1rem 0 0.35rem; font-size: 1rem; word-break: break-word; }
  .insp-desc { margin: 0 0 0.65rem; font-size: 0.81rem; line-height: 1.42; color: var(--fg-muted); }
  .insp-actions { display: flex; flex-wrap: wrap; gap: 0.35rem; margin-bottom: 0.7rem; }
  .mini-btn {
    border: 1px solid var(--border);
    background: var(--bg-panel);
    color: var(--fg);
    font: inherit;
    font-size: 0.74rem;
    padding: 0.2rem 0.55rem;
    border-radius: 7px;
    cursor: pointer;
  }
  .mini-btn:hover { border-color: var(--accent); background: var(--bg-panel-hover); }

  .inspector h4 { margin: 0.85rem 0 0.4rem; font-size: 0.73rem; text-transform: uppercase; letter-spacing: 0.04em; color: var(--fg-faint); }
  .kv { display: grid; grid-template-columns: auto 1fr; gap: 0.28rem 0.65rem; margin: 0; font-size: 0.8rem; }
  .kv dt { color: var(--fg-faint); white-space: nowrap; }
  .kv dd { margin: 0; color: var(--fg); word-break: break-word; }
  .mono { font-family: var(--font-mono); }

  .edge-list { list-style: none; padding: 0; margin: 0; display: flex; flex-direction: column; gap: 0.28rem; }
  .edge-row { display: flex; gap: 0.25rem; align-items: stretch; }
  .edge-btn {
    flex: 1;
    min-width: 0;
    display: flex;
    align-items: center;
    gap: 0.4rem;
    padding: 0.32rem 0.5rem;
    border: 1px solid var(--border);
    border-radius: 7px;
    background: var(--bg-panel);
    color: var(--fg);
    font: inherit;
    font-size: 0.77rem;
    cursor: pointer;
    text-align: left;
  }
  .edge-btn:hover { border-color: var(--accent); background: var(--bg-panel-hover); }
  .edge-btn .mono { white-space: nowrap; flex-shrink: 0; }
  .peer { color: var(--fg-muted); overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .jump-btn {
    border: 1px solid var(--border);
    background: var(--bg-panel);
    color: var(--fg-muted);
    border-radius: 7px;
    padding: 0 0.45rem;
    cursor: pointer;
    font-size: 0.8rem;
  }
  .jump-btn:hover { border-color: var(--accent); color: var(--fg); }
</style>
