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
  }

  const allNodes = data.nodes as NodeData[]
  const allEdges = data.edges as EdgeData[]

  const KIND_META: Record<string, { label: string; color: string; angle: number }> = {
    checker:   { label: 'checker',   color: '#2e8b57', angle: -2.5 },
    machine:   { label: 'machine',   color: '#3b82f6', angle: 0.4 },
    term:      { label: 'term',      color: '#d97706', angle: -0.6 },
    view_code: { label: 'view_code', color: '#9333ea', angle: 1.2 },
    codec:     { label: 'codec',     color: '#0d9488', angle: 1.8 },
    source:    { label: 'source',    color: '#e11d48', angle: -1.5 },
    elab:      { label: 'elab',      color: '#6366f1', angle: -1.1 },
  }
  const ALL_KINDS = Object.keys(KIND_META)
  const ALL_EDGE_KINDS = ['reduces', 'refines', 'simulates', 'elaborates_to', 'inhabits'] as const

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

  // Filter state
  let query = $state('')
  let enabledKinds = $state<Record<string, boolean>>(
    Object.fromEntries(ALL_KINDS.map(k => [k, true])),
  )
  let statusFilter = $state<'all' | 'proved_by' | 'refuted' | 'open' | 'anchor'>('all')
  let edgeKindFilter = $state<'all' | (typeof ALL_EDGE_KINDS)[number]>('all')
  let showLabels = $state(true)

  // Selection & hover
  let selectedNodeId = $state<string | null>(null)
  let selectedEdgeId = $state<string | null>(null)
  let hoveredNodeId = $state<string | null>(null)

  // Pan & zoom (world space centered at 0,0)
  let viewX = $state(0)
  let viewY = $state(0)
  let zoom = $state(1)
  let svgW = $state(1200)
  let svgH = $state(760)

  // Deterministic initial placement around kind sectors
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
      const km = KIND_META[n.kind] ?? { angle: 0, color: '#64748b', label: n.kind }
      const jitterA = (seededHash(n.id) - 0.5) * 1.15
      const radius = 120 + seededHash(n.id + ':r') * 170 + (i % 3) * 24
      const deg = degreeMap.get(n.id) ?? 0
      const isAnchor = anchorIdSet.has(n.id)
      const r = isAnchor ? 13 : Math.max(8, Math.min(15, 7.5 + Math.sqrt(deg) * 2.1))
      return {
        ...n,
        x: Math.cos(km.angle + jitterA) * radius,
        y: Math.sin(km.angle + jitterA) * radius,
        vx: 0,
        vy: 0,
        pinned: false,
        r,
        degree: deg,
        isAnchor,
      }
    })
  }

  // Mutable simulation array + reactive render tick counter
  const simNodes: SimNode[] = makeInitialSimNodes()
  const simById = new Map<string, SimNode>(simNodes.map(n => [n.id, n]))
  let tick = $state(0)
  let alpha = 1.0
  let running = true
  let rafId = 0

  // Helper links for codec references so codec nodes stay attached to their refinement edges
  const codecLinks = allEdges
    .filter(e => e.codecId && simById.has(e.codecId))
    .flatMap(e => [
      { src: e.src, dst: e.codecId!, edgeId: e.id },
      { src: e.dst, dst: e.codecId!, edgeId: e.id },
    ])

  // Warm-start layout synchronously so SSR & initial paint already look settled!
  function stepPhysics(steps: number) {
    const repulsion = 7800
    const springLen = 136
    const springK = 0.03
    const centerK = 0.007
    const damping = 0.84

    for (let s = 0; s < steps; s++) {
      // Pairwise charge repulsion + soft collision
      for (let i = 0; i < simNodes.length; i++) {
        const a = simNodes[i]!
        for (let j = i + 1; j < simNodes.length; j++) {
          const b = simNodes[j]!
          let dx = b.x - a.x
          let dy = b.y - a.y
          let d2 = dx * dx + dy * dy
          if (d2 < 1) { dx = 0.5; dy = 0.5; d2 = 0.5 }
          const d = Math.sqrt(d2)
          let f = (repulsion * alpha) / d2
          const minDist = a.r + b.r + 50
          if (d < minDist) f += (minDist - d) * 0.14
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
        const targetLen = e.kind === 'elaborates_to' ? 92 : e.kind === 'simulates' ? 128 : springLen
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
        const f = (d - 78) * 0.025 * alpha
        const fx = (dx / d) * f
        const fy = (dy / d) * f
        if (!a.pinned) { a.vx += fx; a.vy += fy }
        if (!b.pinned) { b.vx -= fx; b.vy -= fy }
      }

      // Gentle pull toward origin + integrate
      let energy = 0
      for (const n of simNodes) {
        if (n.pinned) { n.vx = 0; n.vy = 0; continue }
        n.vx = (n.vx - n.x * centerK * alpha) * damping
        n.vy = (n.vy - n.y * centerK * alpha) * damping
        const speed = Math.hypot(n.vx, n.vy)
        if (speed > 18) {
          n.vx = (n.vx / speed) * 18
          n.vy = (n.vy / speed) * 18
        }
        n.x += n.vx
        n.y += n.vy
        energy += n.vx * n.vx + n.vy * n.vy
      }
      alpha = Math.max(0.02, alpha * 0.992)
      if (energy < 0.015 && alpha <= 0.03) {
        running = false
        break
      }
    }
  }

  // Run 140 synchronous ticks so SSR + first frame is already cleanly spread out
  stepPhysics(140)
  alpha = 0.25

  function reheat(strength = 0.9) {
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

  // Detect parallel/bidirectional edges so curves don't overlap each other
  const pairCounts = new Map<string, string[]>()
  for (const e of allEdges) {
    const key = e.src < e.dst ? `${e.src}|${e.dst}` : `${e.dst}|${e.src}`
    const arr = pairCounts.get(key) ?? []
    arr.push(e.id)
    pairCounts.set(key, arr)
  }

  function edgePath(e: EdgeData): string {
    const a = simById.get(e.src)
    const b = simById.get(e.dst)
    if (!a || !b) return ''
    const dx = b.x - a.x
    const dy = b.y - a.y
    const dist = Math.hypot(dx, dy) || 1
    const ux = dx / dist
    const uy = dy / dist
    const x1 = a.x + ux * (a.r + 3)
    const y1 = a.y + uy * (a.r + 3)
    const x2 = b.x - ux * (b.r + 7)
    const y2 = b.y - uy * (b.r + 7)

    const key = e.src < e.dst ? `${e.src}|${e.dst}` : `${e.dst}|${e.src}`
    const group = pairCounts.get(key) ?? [e.id]
    if (group.length === 1) {
      return `M ${x1} ${y1} L ${x2} ${y2}`
    }
    const idx = group.indexOf(e.id)
    const sign = idx % 2 === 0 ? 1 : -1
    const mag = 22 * (Math.floor(idx / 2) + 1)
    const mx = (x1 + x2) / 2 - uy * mag * sign
    const my = (y1 + y2) / 2 + ux * mag * sign
    return `M ${x1} ${y1} Q ${mx} ${my} ${x2} ${y2}`
  }

  // Pointer interactions: drag node or pan background
  let dragNodeId = $state<string | null>(null)
  let dragMoved = false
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
    dragNodeId = id
    dragMoved = false
    const n = simById.get(id)
    if (n) n.pinned = true
    ;(ev.currentTarget as Element).setPointerCapture(ev.pointerId)
    reheat(0.45)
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
      dragMoved = true
      const n = simById.get(dragNodeId)
      if (n) {
        const w = clientToWorld(ev.clientX, ev.clientY)
        n.x = w.x
        n.y = w.y
        n.vx = 0
        n.vy = 0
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

  function onSvgPointerUp() {
    if (dragNodeId) {
      const id = dragNodeId
      dragNodeId = null
      if (!dragMoved) {
        selectNode(id)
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

  function onWheel(ev: WheelEvent) {
    ev.preventDefault()
    const factor = ev.deltaY < 0 ? 1.12 : 0.89
    zoom = Math.max(0.32, Math.min(2.8, +(zoom * factor).toFixed(3)))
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
    const spanX = Math.max(260, maxX - minX + 240)
    const spanY = Math.max(240, maxY - minY + 290)
    zoom = Math.max(0.4, Math.min(1.5, Math.min(svgW / spanX, svgH / spanY)))
    viewX = -cx
    viewY = -cy + 34 / zoom
  }

  function unpinAll() {
    for (const n of simNodes) n.pinned = false
    reheat(0.85)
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
  const isEdgeHighlighted = (e: EdgeData) =>
    selectedEdgeId === e.id || (focusNodeId !== null && (e.src === focusNodeId || e.dst === focusNodeId))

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
          viewBox="0 0 10 10"
          refX="8.5"
          refY="5"
          markerWidth="6"
          markerHeight="6"
          orient="auto-start-reverse"
        >
          <path d="M 0 1.5 L 9 5 L 0 8.5 z" fill={col} />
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
              <line
                x1={a.x}
                y1={a.y}
                x2={b.x}
                y2={b.y}
                class="codec-link"
              />
            {/if}
          {/if}
        {/each}

        <!-- Directed epistemic edges -->
        {#each visibleEdges as e (e.id)}
          {@const d = tick >= 0 ? edgePath(e) : ''}
          {@const hi = isEdgeHighlighted(e)}
          {@const dimmed = (focusNodeId !== null || selectedEdgeId !== null) && !hi}
          {#if d}
            <g class="edge-g" class:dimmed>
              <path
                {d}
                fill="none"
                stroke="transparent"
                stroke-width="14"
                class="edge-hit"
                role="button"
                tabindex="0"
                aria-label={`${e.kind} (${e.statusTag})`}
                onclick={ev => { ev.stopPropagation(); selectEdge(e.id) }}
                onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectEdge(e.id) } }}
              />
              <path
                {d}
                fill="none"
                stroke={statusColor(e.statusTag)}
                stroke-width={hi ? 2.6 : 1.45}
                stroke-dasharray={e.statusTag === 'refuted' ? '5 4' : e.statusTag === 'open' ? '2 4' : undefined}
                marker-end={`url(#arrow-${e.statusTag})`}
                class="edge-line"
              />
            </g>
          {/if}
        {/each}

        <!-- Force-directed nodes -->
        {#each simNodes as n (n.id)}
          {#if visibleNodeIds.has(n.id)}
            {@const col = KIND_META[n.kind]?.color ?? '#64748b'}
            {@const sel = selectedNodeId === n.id}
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
              ondblclick={ev => { ev.stopPropagation(); n.pinned = false; reheat(0.5) }}
              onmouseenter={() => { hoveredNodeId = n.id }}
              onmouseleave={() => { if (hoveredNodeId === n.id) hoveredNodeId = null }}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectNode(n.id) } }}
            >
              {#if !n.sound}
                <circle r={n.r + 5} class="unsound-ring" />
              {/if}
              {#if n.isAnchor}
                <circle r={n.r + 4} class="anchor-ring" stroke={col} />
              {/if}
              {#if sel}
                <circle r={n.r + 6} class="sel-ring" />
              {/if}
              <circle
                r={n.r}
                fill={col}
                class="node-dot"
                class:pinned={n.pinned}
              />
              {#if showLabels || sel || hoveredNodeId === n.id}
                <text
                  x={n.r + 6}
                  y={4}
                  class="node-label"
                  class:strong={sel || hoveredNodeId === n.id || n.isAnchor}
                >
                  {n.label}
                </text>
              {/if}
            </g>
          {/if}
        {/each}
    </g>
  </svg>

  <!-- Floating top-left filter controls -->
  <div class="hud-top">
    <div class="hud-row">
      <input
        type="search"
        class="search"
        placeholder="Filter nodes…"
        aria-label="Filter graph nodes"
        bind:value={query}
      />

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
          <button type="button" class="chip" class:active={edgeKindFilter === ek} onclick={() => (edgeKindFilter = ek)}>
            {ek}
          </button>
        {/each}
      </div>
    </div>
  </div>

  <!-- Floating bottom-left physics & zoom controls -->
  <div class="hud-bottom">
    <span class="audit-pill" class:ok={data.audit.acyclic} class:err={!data.audit.acyclic}>
      {data.audit.acyclic ? 'Acyclic' : 'Cycle!'} · {visibleNodeIds.size}/{allNodes.length}n · {visibleEdges.length}/{allEdges.length}e · {data.audit.auditMs}ms
    </span>
    <div class="ctrl-group">
      <button type="button" class="ctrl" onclick={() => (zoom = Math.min(2.8, +(zoom * 1.2).toFixed(3)))} title="Zoom in">+</button>
      <button type="button" class="ctrl" onclick={() => (zoom = Math.max(0.32, +(zoom * 0.82).toFixed(3)))} title="Zoom out">−</button>
      <button type="button" class="ctrl" onclick={fitView} title="Fit visible graph">Fit</button>
      <button type="button" class="ctrl" onclick={() => reheat(0.9)} title="Re-heat layout">Shake</button>
      <button type="button" class="ctrl" onclick={unpinAll} title="Unpin dragged nodes">Unpin</button>
      <button type="button" class="ctrl" class:active={showLabels} onclick={() => (showLabels = !showLabels)} title="Toggle labels">Labels</button>
    </div>
    <span class="hint">drag nodes · scroll to zoom · click to inspect</span>
  </div>

  <!-- Contextual floating inspector (only shown when a node or edge is selected) -->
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

        <h4>Edges</h4>
        <ul class="edge-list">
          {#each allEdges.filter(e => e.src === selectedNode.id || e.dst === selectedNode.id) as ce}
            {@const isOut = ce.src === selectedNode.id}
            {@const other = simById.get(isOut ? ce.dst : ce.src)}
            <li>
              <button type="button" class="edge-btn" onclick={() => selectEdge(ce.id)}>
                <span class="sw" style={`background:${statusColor(ce.statusTag)}`}></span>
                <span class="mono">{isOut ? '→' : '←'} {ce.kind}</span>
                <span class="peer">{other?.label ?? 'unknown'}</span>
              </button>
            </li>
          {/each}
        </ul>
      {:else if selectedEdge}
        <div class="insp-head">
          <span class="tag">{selectedEdge.kind}</span>
          <span class="badge" style={`color:${statusColor(selectedEdge.statusTag)}`}>
            {statusLabel(selectedEdge.statusTag)}
          </span>
        </div>
        <h3 class="edge-title">
          {simById.get(selectedEdge.src)?.label ?? selectedEdge.src.slice(0, 8)}
          →
          {simById.get(selectedEdge.dst)?.label ?? selectedEdge.dst.slice(0, 8)}
        </h3>
        <dl class="kv">
          <dt>Edge ID</dt>
          <dd class="mono">{selectedEdge.id.slice(0, 12)}…</dd>
          <dt>Audit</dt>
          <dd>{selectedEdge.sound ? 'valid under audit' : 'blocked by audit'}</dd>
          {#if 'certName' in selectedEdge.statusDetail && selectedEdge.statusDetail.certName}
            <dt>Cert</dt>
            <dd class="mono">{selectedEdge.statusDetail.certName}</dd>
          {/if}
          {#if 'testsPassed' in selectedEdge.statusDetail}
            <dt>Tests</dt>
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
      radial-gradient(circle at 1px 1px, color-mix(in oklab, var(--border-strong) 45%, transparent) 1px, transparent 0);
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
    stroke-width: 1;
    stroke-dasharray: 2 4;
    opacity: 0.55;
    pointer-events: none;
  }

  .edge-g { transition: opacity 0.14s ease; }
  .edge-g.dimmed { opacity: 0.12; }
  .edge-hit { cursor: pointer; outline: none; }
  .edge-line { pointer-events: none; }

  .node-g { cursor: pointer; outline: none; transition: opacity 0.14s ease; }
  .node-g.dimmed { opacity: 0.18; }
  .node-dot {
    stroke: var(--bg);
    stroke-width: 2;
    transition: r 0.12s ease;
  }
  .node-dot.pinned {
    stroke: var(--fg);
    stroke-width: 2.2;
  }
  .anchor-ring {
    fill: none;
    stroke-width: 1.5;
    opacity: 0.55;
  }
  .unsound-ring {
    fill: none;
    stroke: var(--err);
    stroke-width: 1.8;
    stroke-dasharray: 3 2.5;
  }
  .sel-ring {
    fill: none;
    stroke: var(--fg);
    stroke-width: 2;
    opacity: 0.85;
  }
  .node-label {
    fill: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 11px;
    paint-order: stroke;
    stroke: var(--bg);
    stroke-width: 3.5px;
    stroke-linejoin: round;
    cursor: pointer;
  }
  .node-label.strong {
    fill: var(--fg);
    font-weight: 600;
    font-size: 11.5px;
  }

  /* Floating HUD */
  .hud-top {
    position: absolute;
    top: 0.75rem;
    left: 0.85rem;
    right: 0.85rem;
    display: flex;
    flex-direction: column;
    gap: 0.45rem;
    pointer-events: none;
  }
  .hud-row {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.45rem;
  }
  .hud-row > * { pointer-events: auto; }

  .search {
    width: 11.5rem;
    padding: 0.34rem 0.65rem;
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
    gap: 0.22rem;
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
  .chip.active {
    background: var(--bg-panel);
    color: var(--fg);
    font-weight: 600;
  }
  .kind-chip:not(.active) { opacity: 0.42; }
  .cnt {
    font-family: var(--font-mono);
    font-size: 0.68rem;
    color: var(--fg-faint);
  }
  .sw {
    display: inline-block;
    width: 8px;
    height: 8px;
    border-radius: 50%;
    flex-shrink: 0;
  }

  .hud-bottom {
    position: absolute;
    left: 0.85rem;
    bottom: 0.85rem;
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.5rem;
    pointer-events: none;
  }
  .hud-bottom > * { pointer-events: auto; }

  .audit-pill {
    font-family: var(--font-mono);
    font-size: 0.75rem;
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

  .hint {
    font-size: 0.73rem;
    color: var(--fg-faint);
    pointer-events: none;
  }

  /* Contextual Inspector Drawer */
  .inspector {
    position: absolute;
    right: 0.9rem;
    bottom: 0.9rem;
    width: min(21rem, calc(100vw - 1.8rem));
    max-height: calc(100% - 7.5rem);
    overflow-y: auto;
    border: 1px solid var(--border-strong);
    border-radius: var(--radius);
    background: color-mix(in oklab, var(--bg-elev) 94%, transparent);
    backdrop-filter: blur(10px);
    padding: 0.9rem 1rem;
    box-shadow: 0 8px 28px rgba(0, 0, 0, 0.12);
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

  .insp-head {
    display: flex;
    align-items: center;
    gap: 0.55rem;
    margin-bottom: 0.45rem;
    padding-right: 1.5rem;
  }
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
  .inspector h3 { margin: 0.1rem 0 0.6rem; font-size: 0.98rem; word-break: break-word; }
  .inspector h4 { margin: 0.85rem 0 0.4rem; font-size: 0.74rem; text-transform: uppercase; letter-spacing: 0.04em; color: var(--fg-faint); }

  .kv { display: grid; grid-template-columns: auto 1fr; gap: 0.28rem 0.65rem; margin: 0; font-size: 0.8rem; }
  .kv dt { color: var(--fg-faint); white-space: nowrap; }
  .kv dd { margin: 0; color: var(--fg); word-break: break-word; }
  .mono { font-family: var(--font-mono); }

  .edge-list { list-style: none; padding: 0; margin: 0; display: flex; flex-direction: column; gap: 0.28rem; }
  .edge-btn {
    width: 100%;
    display: flex;
    align-items: center;
    gap: 0.42rem;
    padding: 0.32rem 0.5rem;
    border: 1px solid var(--border);
    border-radius: 7px;
    background: var(--bg-panel);
    color: var(--fg);
    font: inherit;
    font-size: 0.78rem;
    cursor: pointer;
    text-align: left;
  }
  .edge-btn:hover { border-color: var(--accent); background: var(--bg-panel-hover); }
  .edge-btn .mono { white-space: nowrap; flex-shrink: 0; }
  .peer { color: var(--fg-muted); overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
</style>
