<script lang="ts">
  import { onMount } from 'svelte'
  import { Tween, prefersReducedMotion } from 'svelte/motion'
  import { cubicOut } from 'svelte/easing'
  import { theme } from '$lib/theme.svelte'
  import { fmtCompact, type CredenceModelKey } from './credence'
  import {
    ARROW_TYPES,
    ARROW_TYPE_BY_KIND,
    CANOPY_DISP_CODE,
    CANOPY_INCOMPS,
    CANOPY_PROVERS,
    CANOPY_REFUTED,
    CANOPY_TIERS,
    MODEL_CONFIGS,
    MODEL_LANDMARKS,
    QUICK_JUMP_IDS,
    TIER_BANDS,
    buildCanopyCatalog,
    buildCanopyEdges,
    computeSoundnessAssumptions,
    getNodeConnections,
    kindLabel,
    tierCredenceInfo,
    type CanopyEdge,
    type CanopyEdgeKind,
    type CanopyKind,
    type CanopyLayerKey,
    type CanopyNodeMeta,
    type RawGraphSnapshot,
  } from './canopy-data'

  interface GraphCheckerLike {
    id: string
    label: string
    sound: boolean
    logicalAnchors?: string[]
    strength?: string
  }

  let {
    checkerNodes = [],
    selectedCheckerId = $bindable<string | null>(null),
    kernelHash = '',
    graphSnapshot,
  }: {
    checkerNodes?: GraphCheckerLike[]
    selectedCheckerId?: string | null
    kernelHash?: string
    graphSnapshot: RawGraphSnapshot
  } = $props()

  // ── Reactive UI State ──────────────────────────────────────────────────────
  let targetView = $state<'A' | 'B'>('A')
  const morph = new Tween(0, { duration: 0, easing: cubicOut })
  let modelKey = $state<CredenceModelKey>('tm')
  let detail = $state<number>(54)
  let earlyW = $state<number>(0.5)
  let stalledK = $state<number>(0)
  let selectedId = $state<string | null>(null)
  let hoveredId = $state<string | null>(null)

  // Interactive arrow-type & direct-arrow highlighting
  let pinnedArrowKind = $state<CanopyEdgeKind | null>(null)
  let hoveredArrowKind = $state<CanopyEdgeKind | null>(null)
  let hoveredEdgeKey = $state<string | null>(null)
  let selectedEdgeKey = $state<string | null>(null)

  // Smooth rAF-driven camera state (plain vars for 60/120fps pan/zoom with zero Svelte churn)
  const MIN_ZOOM = 0.85
  const MAX_ZOOM = 8.0
  let curZ = 1
  let curX = 0
  let curY = 0
  let targetZ = 1
  let targetX = 0
  let targetY = 0
  let velX = 0
  let velY = 0
  let smoothRate = 18
  let rafId = 0
  let lastFrameTs = 0
  let needsDraw = true

  // Lightweight reactive projections of camera state for UI controls
  let displayZoomPct = $state<number>(100)
  let isZoomedOrPanned = $state<boolean>(false)
  let showMinimap = $state<boolean>(false)
  let canTouchPan = $state<boolean>(false)
  let wheelZoomLocked = $state<boolean>(false)
  let isDragging = $state<boolean>(false)

  // Fullscreen state (native Fullscreen API with fixed-viewport fallback)
  let isFullscreen = $state<boolean>(false)
  let isPseudoFullscreen = $state<boolean>(false)
  let showFsControls = $state<boolean>(true)
  let showFsSidebar = $state<boolean>(true)

  let labeledCount = $state<number>(0)
  let totalCount = $state<number>(0)
  let canvasWidth = $state<number>(760)
  let canvasHeight = $state<number>(500)

  let layers = $state<Record<CanopyLayerKey, boolean>>({
    code: true,
    provers: true,
    incomp: true,
    math: true,
    hunters: true,
    arrows: true,
  })

  let workspaceEl: HTMLDivElement | undefined = $state()
  let viewportEl: HTMLDivElement | undefined = $state()
  let canvasEl: HTMLCanvasElement | undefined = $state()
  let minimapEl: HTMLCanvasElement | undefined = $state()
  let minimapDragging = false

  function edgeKey(e: CanopyEdge): string {
    return `${e.kind}:${e.from}:${e.to}`
  }

  // Derived domain data
  const cfg = $derived(MODEL_CONFIGS[modelKey])
  const catalog = $derived(buildCanopyCatalog(modelKey))
  const allEdges = $derived(buildCanopyEdges(modelKey, graphSnapshot))
  const edgeByKey = $derived(new Map(allEdges.map(e => [edgeKey(e), e])))
  const visibleNodeIds = $derived.by(() => {
    const ids = new Set<string>(CANOPY_TIERS.map(tr => tr.id))
    if (layers.provers) CANOPY_PROVERS.forEach(p => ids.add(p.id))
    if (layers.incomp) CANOPY_INCOMPS.forEach(i => ids.add(i.id))
    if (layers.code) CANOPY_DISP_CODE.forEach(c => ids.add(c.id))
    if (layers.math) MODEL_LANDMARKS[modelKey].math.forEach(m => ids.add(m.id))
    if (layers.hunters) {
      MODEL_LANDMARKS[modelKey].hunters.forEach(h => ids.add(h.id))
      ids.add('P_OMEGA')
      CANOPY_REFUTED.forEach(r => ids.add(r.id))
    }
    return ids
  })
  const soundnessAssumptions = $derived(computeSoundnessAssumptions(allEdges, visibleNodeIds))
  const tierBuckets = $derived.by(() => {
    const byU = new Map<number, { tr: (typeof CANOPY_TIERS)[number]; idx: number }[]>()
    CANOPY_TIERS.forEach((tr, idx) => {
      const U = tr[modelKey]
      if (!U) return
      const arr = byU.get(U) ?? []
      arr.push({ tr, idx })
      byU.set(U, arr)
    })
    const descUs = [...byU.keys()].sort((a, b) => b - a)
    const ascUs = [...byU.keys()].sort((a, b) => a - b)
    return { byU, descUs, ascUs }
  })
  const modeTag = $derived(
    targetView === 'A'
      ? `Empirical Horizon · ${tierBuckets.ascUs.length} verified U* rims on ${modelKey.toUpperCase()}`
      : `Logical Canopy · 14 nested Disp checker tiers`,
  )
  const arrowCounts = $derived.by(() => {
    const counts: Record<CanopyEdgeKind, number> = {
      proves_sound: 0,
      stronger: 0,
      equiv: 0,
      incomp: 0,
      certifies: 0,
      blocks: 0,
      refutes: 0,
    }
    for (const e of allEdges) counts[e.kind]++
    return counts
  })
  const activeArrowKind = $derived<CanopyEdgeKind | null>(hoveredArrowKind ?? pinnedArrowKind)
  const activeEdgeKey = $derived<string | null>(hoveredEdgeKey ?? selectedEdgeKey)
  const activeEdge = $derived<CanopyEdge | null>(
    activeEdgeKey ? (edgeByKey.get(activeEdgeKey) ?? null) : null,
  )
  const pinnedArrowEdges = $derived.by(() => {
    if (!pinnedArrowKind) return []
    return allEdges.filter(e => e.kind === pinnedArrowKind)
  })

  const hoveredMeta = $derived<CanopyNodeMeta | null>(
    hoveredId ? (catalog.get(hoveredId) ?? null) : null,
  )
  const selectedMeta = $derived<CanopyNodeMeta | null>(
    selectedId ? (catalog.get(selectedId) ?? null) : null,
  )
  const selectedConnections = $derived(
    selectedId ? getNodeConnections(selectedId, modelKey, catalog, allEdges) : [],
  )
  const selectedCredence = $derived.by(() => {
    const t = selectedMeta?.tierDef
    if (!t) return null
    const U = t[modelKey]
    if (!U) return null
    return tierCredenceInfo(U, modelKey, earlyW, stalledK)
  })
  const matchedGraphNode = $derived.by(() => {
    const gl = selectedMeta?.graphLabel
    if (!gl) return null
    return checkerNodes.find(c => c.label === gl) ?? null
  })
  const matchedAnchorNames = $derived.by(() => {
    if (!matchedGraphNode?.logicalAnchors?.length) return []
    const byId = new Map(checkerNodes.map(c => [c.id, c.label]))
    return matchedGraphNode.logicalAnchors.map(aid => byId.get(aid) ?? aid.slice(0, 10))
  })

  // Keep selectedCheckerId synced outward when a real Disp checker is picked
  $effect(() => {
    if (matchedGraphNode) {
      selectedCheckerId = matchedGraphNode.id
    }
  })

  function setView(v: 'A' | 'B') {
    targetView = v
    const dur = prefersReducedMotion.current ? 0 : 540
    morph.set(v === 'A' ? 0 : 1, { duration: dur, easing: cubicOut })
  }

  function ensureLayerVisibleFor(id: string) {
    const m = catalog.get(id)
    if (!m) return
    if (m.kind === 'prover') layers.provers = true
    else if (m.kind === 'incomp') layers.incomp = true
    else if (m.kind === 'code' || m.kind === 'caught') layers.code = true
    else if (m.kind === 'math' || m.kind === 'open') layers.math = true
    else if (m.kind === 'hunter' || m.kind === 'loop' || m.kind === 'refuted') layers.hunters = true
  }

  function selectLandmark(id: string | null) {
    selectedId = id
    selectedEdgeKey = null
    if (id) ensureLayerVisibleFor(id)
  }

  function toggleArrowKind(kind: CanopyEdgeKind) {
    if (pinnedArrowKind === kind) {
      pinnedArrowKind = null
      return
    }
    pinnedArrowKind = kind
    selectedEdgeKey = null
    layers.arrows = true
    // Ensure layers that participate in this arrow type are visible
    if (kind === 'incomp') layers.incomp = true
    else if (kind === 'blocks') layers.hunters = true
    else if (kind === 'refutes') {
      layers.hunters = true
      layers.code = true
    } else if (kind === 'proves_sound' || kind === 'equiv') {
      layers.provers = true
    } else if (kind === 'certifies') {
      layers.code = true
      layers.math = true
    }
  }

  function selectEdgeFromList(e: CanopyEdge) {
    selectedEdgeKey = edgeKey(e)
    selectedId = null
    layers.arrows = true
    ensureLayerVisibleFor(e.from)
    ensureLayerVisibleFor(e.to)
  }

  // ── Smooth rAF Camera Engine (0.85× .. 8×, Inertia, Pivot-Exact Damping) ───
  function syncCameraUI() {
    const pct = Math.round(curZ * 100)
    if (pct !== displayZoomPct) displayZoomPct = pct
    const moved =
      Math.abs(curZ - 1) > 0.01 ||
      Math.abs(curX) > 2 ||
      Math.abs(curY) > 2 ||
      Math.abs(targetZ - 1) > 0.01 ||
      Math.abs(targetX) > 2 ||
      Math.abs(targetY) > 2
    if (moved !== isZoomedOrPanned) isZoomedOrPanned = moved
    const mm = curZ > 1.25 && canvasWidth >= 360
    if (mm !== showMinimap) showMinimap = mm
    const touchPan = curZ > 1.01 || isFullscreen
    if (touchPan !== canTouchPan) canTouchPan = touchPan
  }

  function clampCamera(z: number, x: number, y: number): { z: number; x: number; y: number } {
    const cz = Math.max(MIN_ZOOM, Math.min(MAX_ZOOM, z))
    // Keep at least 25% of the world bounds reachable so the user can never lose the map
    const marginX = canvasWidth * 0.65
    const marginY = canvasHeight * 0.65
    const minX = canvasWidth - canvasWidth * cz - marginX
    const maxX = marginX
    const minY = canvasHeight - canvasHeight * cz - marginY
    const maxY = marginY
    return {
      z: cz,
      x: Math.max(minX, Math.min(maxX, x)),
      y: Math.max(minY, Math.min(maxY, y)),
    }
  }

  function scheduleRender() {
    needsDraw = true
    if (rafId || typeof window === 'undefined') return
    lastFrameTs = 0
    rafId = requestAnimationFrame(tickFrame)
  }

  function tickFrame(ts: number) {
    rafId = 0
    const dt = lastFrameTs ? Math.min(0.05, Math.max(0.001, (ts - lastFrameTs) / 1000)) : 1 / 60
    lastFrameTs = ts

    let moving = false

    // Apply pointer-release pan inertia when not dragging
    if (!isDragging && (Math.abs(velX) > 6 || Math.abs(velY) > 6)) {
      const next = clampCamera(targetZ, targetX + velX * dt, targetY + velY * dt)
      if (next.x === targetX) velX = 0
      if (next.y === targetY) velY = 0
      targetX = next.x
      targetY = next.y
      curX = next.x
      curY = next.y
      const decay = Math.exp(-dt * 8.5)
      velX *= decay
      velY *= decay
      if (Math.hypot(velX, velY) < 8) {
        velX = 0
        velY = 0
      } else {
        moving = true
      }
      needsDraw = true
    }

    // Exponentially damp cur -> target with one shared scalar so zoom pivot stays pixel-exact
    const dz = targetZ - curZ
    const dx = targetX - curX
    const dy = targetY - curY
    if (Math.abs(dz) > 0.0004 || Math.abs(dx) > 0.15 || Math.abs(dy) > 0.15) {
      if (prefersReducedMotion.current) {
        curZ = targetZ
        curX = targetX
        curY = targetY
      } else {
        const alpha = 1 - Math.exp(-dt * smoothRate)
        curZ += dz * alpha
        curX += dx * alpha
        curY += dy * alpha
        moving = true
      }
      needsDraw = true
    } else if (dz !== 0 || dx !== 0 || dy !== 0) {
      curZ = targetZ
      curX = targetX
      curY = targetY
      needsDraw = true
    }

    syncCameraUI()

    if (needsDraw) {
      needsDraw = false
      drawScene()
    }

    if (moving) {
      rafId = requestAnimationFrame(tickFrame)
    } else {
      lastFrameTs = 0
    }
  }

  function setCamera(z: number, x: number, y: number, animate = false, rate = 13) {
    velX = 0
    velY = 0
    const c = clampCamera(z, x, y)
    targetZ = c.z
    targetX = c.x
    targetY = c.y
    if (!animate || prefersReducedMotion.current) {
      curZ = c.z
      curX = c.x
      curY = c.y
    } else {
      smoothRate = rate
    }
    syncCameraUI()
    scheduleRender()
  }

  function setZoom(next: number, pivotX?: number, pivotY?: number, animate = false, rate = 14) {
    velX = 0
    velY = 0
    const clamped = Math.max(MIN_ZOOM, Math.min(MAX_ZOOM, next))
    const px = pivotX ?? canvasWidth / 2
    const py = pivotY ?? canvasHeight / 2
    // Compute against target state so rapid wheel ticks / clicks accumulate seamlessly
    const ratio = clamped / targetZ
    const nx = px - (px - targetX) * ratio
    const ny = py - (py - targetY) * ratio
    setCamera(clamped, nx, ny, animate, rate)
  }

  function resetCamera(animate = true) {
    setCamera(1, 0, 0, animate, 13)
  }

  function focusOnLandmark(id: string, focusZ = 2.6) {
    const wp = worldPositions.get(id)
    if (!wp) return
    const z = Math.max(focusZ, targetZ)
    const nx = canvasWidth * 0.5 - wp.px * z
    const ny = canvasHeight * 0.52 - wp.py * z
    setCamera(z, nx, ny, true, 11)
  }

  function focusOnEdge(e: CanopyEdge) {
    const a = worldPositions.get(e.from)
    const b = worldPositions.get(e.to)
    if (!a || !b) return
    const mx = (a.px + b.px) * 0.5
    const my = (a.py + b.py) * 0.5
    const span = Math.hypot(a.px - b.px, a.py - b.py)
    const desired = Math.max(1.8, Math.min(3.8, (Math.min(canvasWidth, canvasHeight) * 0.52) / Math.max(40, span)))
    setCamera(desired, canvasWidth * 0.5 - mx * desired, canvasHeight * 0.52 - my * desired, true, 11)
  }

  function panFromMinimap(ev: PointerEvent, animate: boolean) {
    if (!minimapEl) return
    const rect = minimapEl.getBoundingClientRect()
    if (rect.width <= 0 || rect.height <= 0) return
    const fx = Math.max(0, Math.min(1, (ev.clientX - rect.left) / rect.width))
    const fy = Math.max(0, Math.min(1, (ev.clientY - rect.top) / rect.height))
    const wx = fx * canvasWidth
    const wy = fy * canvasHeight
    setCamera(targetZ, canvasWidth * 0.5 - wx * targetZ, canvasHeight * 0.5 - wy * targetZ, animate, 16)
  }

  function onMinimapDown(ev: PointerEvent) {
    if (!minimapEl) return
    ev.stopPropagation()
    minimapDragging = true
    minimapEl.setPointerCapture(ev.pointerId)
    panFromMinimap(ev, true)
  }

  function onMinimapMove(ev: PointerEvent) {
    if (!minimapDragging) return
    ev.stopPropagation()
    panFromMinimap(ev, false)
  }

  function onMinimapUp(ev: PointerEvent) {
    if (!minimapDragging) return
    ev.stopPropagation()
    minimapDragging = false
  }

  // ── Fullscreen Toggle (Native Fullscreen API + Fixed-Viewport Fallback) ────
  async function toggleFullscreen() {
    if (isFullscreen) {
      if (document.fullscreenElement) {
        try {
          await document.exitFullscreen()
        } catch {
          // ignore
        }
      }
      isPseudoFullscreen = false
      isFullscreen = false
      syncCameraUI()
      return
    }
    if (workspaceEl && typeof workspaceEl.requestFullscreen === 'function') {
      try {
        await workspaceEl.requestFullscreen()
        isFullscreen = true
        isPseudoFullscreen = false
        syncCameraUI()
        return
      } catch {
        // Fall through to viewport-fixed fullscreen
      }
    }
    isPseudoFullscreen = true
    isFullscreen = true
    syncCameraUI()
  }

  // ── Canvas Hit Registries (Nodes + Quadratic Bézier Arrows + Multi-touch) ──
  interface HitEntry {
    id: string
    sx: number
    sy: number
    imp: number
  }
  interface DrawnArrowHit {
    key: string
    edge: CanopyEdge
    p0x: number
    p0y: number
    cx: number
    cy: number
    p1x: number
    p1y: number
  }
  let hitEntries: HitEntry[] = []
  let drawnArrows: DrawnArrowHit[] = []
  let worldPositions = new Map<string, { px: number; py: number }>()

  const activePointers = new Map<number, { x: number; y: number }>()
  let dragStartX = 0
  let dragStartY = 0
  let panStartX = 0
  let panStartY = 0
  let lastDragClientX = 0
  let lastDragClientY = 0
  let lastDragTs = 0
  let pointerMoved = false
  let pinchStartDist = 0
  let pinchStartZoom = 1
  let pinchStartPanX = 0
  let pinchStartPanY = 0
  let pinchStartMidX = 0
  let pinchStartMidY = 0

  function findHit(mx: number, my: number, isTouch: boolean): string | null {
    const maxR = isTouch ? 28 : 19
    let best: string | null = null
    let bestScore = Infinity
    for (const h of hitEntries) {
      const d = Math.hypot(mx - h.sx, my - h.sy)
      if (d < maxR) {
        const score = d - h.imp * 0.045
        if (score < bestScore) {
          bestScore = score
          best = h.id
        }
      }
    }
    return best
  }

  function distToQuadBezier(
    mx: number,
    my: number,
    a: DrawnArrowHit,
  ): number {
    let best = Infinity
    const steps = 12
    for (let i = 0; i <= steps; i++) {
      const u = i / steps
      const inv = 1 - u
      const bx = inv * inv * a.p0x + 2 * inv * u * a.cx + u * u * a.p1x
      const by = inv * inv * a.p0y + 2 * inv * u * a.cy + u * u * a.p1y
      const d = Math.hypot(mx - bx, my - by)
      if (d < best) best = d
    }
    return best
  }

  function findArrowHit(mx: number, my: number): string | null {
    let bestKey: string | null = null
    let bestDist = 9
    for (const a of drawnArrows) {
      const d = distToQuadBezier(mx, my, a)
      if (d < bestDist) {
        bestDist = d
        bestKey = a.key
      }
    }
    return bestKey
  }

  function onPointerDown(ev: PointerEvent) {
    if (!canvasEl) return
    if (ev.button !== 0 && ev.pointerType === 'mouse') return
    velX = 0
    velY = 0
    // Snap any ongoing ease to current position so drag starts cleanly right under cursor
    targetZ = curZ
    targetX = curX
    targetY = curY
    const rect = canvasEl.getBoundingClientRect()
    const lx = ev.clientX - rect.left
    const ly = ev.clientY - rect.top
    activePointers.set(ev.pointerId, { x: lx, y: ly })
    canvasEl.setPointerCapture(ev.pointerId)

    if (activePointers.size === 2) {
      const pts = [...activePointers.values()]
      pinchStartDist = Math.max(10, Math.hypot(pts[0]!.x - pts[1]!.x, pts[0]!.y - pts[1]!.y))
      pinchStartMidX = (pts[0]!.x + pts[1]!.x) * 0.5
      pinchStartMidY = (pts[0]!.y + pts[1]!.y) * 0.5
      pinchStartZoom = curZ
      pinchStartPanX = curX
      pinchStartPanY = curY
      pointerMoved = true
      isDragging = true
      return
    }

    pointerMoved = false
    dragStartX = ev.clientX
    dragStartY = ev.clientY
    lastDragClientX = ev.clientX
    lastDragClientY = ev.clientY
    lastDragTs = performance.now()
    panStartX = curX
    panStartY = curY
  }

  function onPointerMove(ev: PointerEvent) {
    if (!canvasEl) return
    const rect = canvasEl.getBoundingClientRect()
    const mx = ev.clientX - rect.left
    const my = ev.clientY - rect.top

    if (activePointers.has(ev.pointerId)) {
      activePointers.set(ev.pointerId, { x: mx, y: my })
    }

    // Two-finger pinch-to-zoom + pan
    if (activePointers.size === 2) {
      const pts = [...activePointers.values()]
      const dist = Math.max(10, Math.hypot(pts[0]!.x - pts[1]!.x, pts[0]!.y - pts[1]!.y))
      const midX = (pts[0]!.x + pts[1]!.x) * 0.5
      const midY = (pts[0]!.y + pts[1]!.y) * 0.5
      const nextZ = Math.max(MIN_ZOOM, Math.min(MAX_ZOOM, pinchStartZoom * (dist / pinchStartDist)))
      const ratio = nextZ / pinchStartZoom
      const nx = midX - (pinchStartMidX - pinchStartPanX) * ratio
      const ny = midY - (pinchStartMidY - pinchStartPanY) * ratio
      setCamera(nextZ, nx, ny, false)
      return
    }

    // Single-pointer drag-to-pan (mouse at any zoom; touch when zoomed or fullscreen)
    const allowSingleDrag = ev.pointerType !== 'touch' || curZ > 1.01 || isFullscreen
    if (activePointers.size === 1 && allowSingleDrag) {
      const dx = ev.clientX - dragStartX
      const dy = ev.clientY - dragStartY
      if (!pointerMoved && Math.hypot(dx, dy) > 4) {
        pointerMoved = true
        isDragging = true
        // Rebase start to current point to eliminate the 4px deadzone snap
        dragStartX = ev.clientX
        dragStartY = ev.clientY
        panStartX = curX
        panStartY = curY
        lastDragClientX = ev.clientX
        lastDragClientY = ev.clientY
        lastDragTs = performance.now()
        return
      }
      if (pointerMoved) {
        const now = performance.now()
        const dt = Math.max(0.004, (now - lastDragTs) / 1000)
        const instVx = (ev.clientX - lastDragClientX) / dt
        const instVy = (ev.clientY - lastDragClientY) / dt
        velX = velX * 0.55 + instVx * 0.45
        velY = velY * 0.55 + instVy * 0.45
        lastDragClientX = ev.clientX
        lastDragClientY = ev.clientY
        lastDragTs = now

        const next = clampCamera(curZ, panStartX + (ev.clientX - dragStartX), panStartY + (ev.clientY - dragStartY))
        curX = next.x
        curY = next.y
        targetX = next.x
        targetY = next.y
        syncCameraUI()
        scheduleRender()
        return
      }
    }

    if (ev.pointerType !== 'touch') {
      const hit = findHit(mx, my, false)
      if (hit) {
        if (hit !== hoveredId) hoveredId = hit
        if (hoveredEdgeKey) hoveredEdgeKey = null
      } else {
        if (hoveredId) hoveredId = null
        const eHit = layers.arrows ? findArrowHit(mx, my) : null
        if (eHit !== hoveredEdgeKey) hoveredEdgeKey = eHit
      }
    }
  }

  function onPointerUp(ev: PointerEvent) {
    if (!canvasEl) return
    const wasTracked = activePointers.delete(ev.pointerId)

    // Smoothly rebase if dropping from 2-finger pinch to 1 finger
    if (activePointers.size === 1) {
      const rem = [...activePointers.values()][0]!
      const rect = canvasEl.getBoundingClientRect()
      dragStartX = rect.left + rem.x
      dragStartY = rect.top + rem.y
      panStartX = curX
      panStartY = curY
      velX = 0
      velY = 0
      return
    }

    if (activePointers.size === 0) {
      const wasDragging = isDragging
      isDragging = false
      if (wasDragging) {
        // Drop stale velocity if finger/mouse paused before release
        if (performance.now() - lastDragTs > 75 || prefersReducedMotion.current) {
          velX = 0
          velY = 0
        } else {
          const speed = Math.hypot(velX, velY)
          if (speed > 2600) {
            velX = (velX / speed) * 2600
            velY = (velY / speed) * 2600
          }
          if (speed > 35) scheduleRender()
          else {
            velX = 0
            velY = 0
          }
        }
      }
    }
    if (!wasTracked || pointerMoved || activePointers.size > 0) return

    const rect = canvasEl.getBoundingClientRect()
    const mx = ev.clientX - rect.left
    const my = ev.clientY - rect.top
    const hit = findHit(mx, my, ev.pointerType === 'touch')
    if (hit) {
      selectedEdgeKey = null
      selectedId = hit === selectedId ? null : hit
      return
    }
    const eHit = layers.arrows ? findArrowHit(mx, my) : null
    if (eHit) {
      selectedId = null
      selectedEdgeKey = eHit === selectedEdgeKey ? null : eHit
      return
    }
    if (ev.pointerType !== 'touch' || curZ <= 1.01) {
      selectedId = null
      selectedEdgeKey = null
    }
  }

  function onPointerCancel(ev: PointerEvent) {
    activePointers.delete(ev.pointerId)
    if (activePointers.size === 0) {
      isDragging = false
      velX = 0
      velY = 0
    }
  }

  function onPointerLeave() {
    if (hoveredId) hoveredId = null
    if (hoveredEdgeKey) hoveredEdgeKey = null
  }

  function onDblClick(ev: MouseEvent) {
    if (!canvasEl) return
    const rect = canvasEl.getBoundingClientRect()
    const mx = ev.clientX - rect.left
    const my = ev.clientY - rect.top
    if (ev.shiftKey) {
      setZoom(targetZ / 1.85, mx, my, true, 12)
    } else if (targetZ >= 5.5) {
      resetCamera(true)
    } else {
      setZoom(targetZ * 1.9, mx, my, true, 12)
    }
  }

  function onWheel(ev: WheelEvent) {
    if (!canvasEl) return
    const isPinch = ev.ctrlKey || ev.metaKey
    const active = isPinch || wheelZoomLocked || isFullscreen || targetZ > 1.01
    if (!active) return
    ev.preventDefault()

    const scale = ev.deltaMode === 1 ? 16 : ev.deltaMode === 2 ? 400 : 1
    const dx = ev.deltaX * scale
    const dy = ev.deltaY * scale

    // Shift+scroll or horizontal trackpad swipe pans smoothly
    if (!isPinch && (ev.shiftKey || (Math.abs(dx) > 0 && Math.abs(dx) > Math.abs(dy) * 1.15))) {
      const panDx = ev.shiftKey && Math.abs(dx) < 1 ? -dy : -dx
      const panDy = ev.shiftKey ? 0 : -dy
      setCamera(targetZ, targetX + panDx, targetY + panDy, true, 22)
      return
    }

    const rect = canvasEl.getBoundingClientRect()
    const mx = ev.clientX - rect.left
    const my = ev.clientY - rect.top
    const clampedDy = Math.max(-220, Math.min(220, dy))
    const sensitivity = isPinch ? 0.0085 : 0.0024
    const factor = Math.exp(-clampedDy * sensitivity)
    setZoom(targetZ * factor, mx, my, true, isPinch ? 28 : 18)
  }

  function onKeyDown(ev: KeyboardEvent) {
    if (ev.target instanceof HTMLInputElement || ev.target instanceof HTMLTextAreaElement) return
    if (ev.key === 'Escape') {
      if (isPseudoFullscreen) {
        isPseudoFullscreen = false
        isFullscreen = false
        syncCameraUI()
      } else if (!document.fullscreenElement) {
        selectedId = null
        selectedEdgeKey = null
        pinnedArrowKind = null
      }
    } else if ((ev.key === 'f' || ev.key === 'F') && !ev.ctrlKey && !ev.metaKey && !ev.altKey) {
      ev.preventDefault()
      toggleFullscreen()
    } else if (ev.key === '+' || ev.key === '=') {
      setZoom(targetZ * 1.35, undefined, undefined, true, 13)
    } else if (ev.key === '-') {
      setZoom(targetZ / 1.35, undefined, undefined, true, 13)
    } else if (ev.key === '0') {
      resetCamera(true)
    } else {
      const step = 64
      if (ev.key === 'ArrowLeft') {
        ev.preventDefault()
        setCamera(targetZ, targetX + step, targetY, true, 16)
      } else if (ev.key === 'ArrowRight') {
        ev.preventDefault()
        setCamera(targetZ, targetX - step, targetY, true, 16)
      } else if (ev.key === 'ArrowUp') {
        ev.preventDefault()
        setCamera(targetZ, targetX, targetY + step, true, 16)
      } else if (ev.key === 'ArrowDown') {
        ev.preventDefault()
        setCamera(targetZ, targetX, targetY - step, true, 16)
      }
    }
  }

  // ── ResizeObserver + Fullscreen Sync (Preserves Focused Region) ────────────
  onMount(() => {
    if (!viewportEl) return
    const updateSize = () => {
      if (!viewportEl) return
      const prevW = canvasWidth
      const prevH = canvasHeight
      const w = Math.max(280, Math.round(viewportEl.clientWidth))
      let h: number
      if (isFullscreen) {
        h = Math.max(280, Math.round(viewportEl.clientHeight))
      } else {
        h = w < 520 ? Math.max(270, Math.round(w * 0.64 + 54)) : w < 720 ? 430 : 520
      }
      if (w === prevW && h === prevH) return

      // Keep the same fractional viewport center anchored across resize / fullscreen
      if (prevW > 0 && prevH > 0 && (Math.abs(curZ - 1) > 0.01 || Math.abs(curX) > 1 || Math.abs(curY) > 1)) {
        const fx = (prevW * 0.5 - targetX) / (prevW * targetZ)
        const fy = (prevH * 0.5 - targetY) / (prevH * targetZ)
        canvasWidth = w
        canvasHeight = h
        const c = clampCamera(targetZ, w * 0.5 - fx * w * targetZ, h * 0.5 - fy * h * targetZ)
        curZ = targetZ = c.z
        curX = targetX = c.x
        curY = targetY = c.y
      } else {
        canvasWidth = w
        canvasHeight = h
      }
      syncCameraUI()
      scheduleRender()
    }

    const onFsChange = () => {
      const nativeFs = document.fullscreenElement === workspaceEl
      if (!nativeFs && !isPseudoFullscreen) {
        isFullscreen = false
      } else if (nativeFs) {
        isFullscreen = true
      }
      syncCameraUI()
      requestAnimationFrame(updateSize)
    }

    const onWindowKeyDown = (ev: KeyboardEvent) => {
      if (isFullscreen && ev.key === 'Escape' && isPseudoFullscreen) {
        isPseudoFullscreen = false
        isFullscreen = false
        syncCameraUI()
        requestAnimationFrame(updateSize)
      }
    }

    updateSize()
    if (viewportEl.clientWidth < 520 && detail === 54) {
      detail = 42
    }
    const ro = new ResizeObserver(updateSize)
    ro.observe(viewportEl)
    const cv = canvasEl
    cv?.addEventListener('wheel', onWheel, { passive: false })
    document.addEventListener('fullscreenchange', onFsChange)
    window.addEventListener('keydown', onWindowKeyDown)
    return () => {
      ro.disconnect()
      cv?.removeEventListener('wheel', onWheel)
      document.removeEventListener('fullscreenchange', onFsChange)
      window.removeEventListener('keydown', onWindowKeyDown)
      if (rafId) cancelAnimationFrame(rafId)
    }
  })

  // Lock page scroll only during pseudo-fullscreen fallback
  $effect(() => {
    if (typeof document === 'undefined') return
    if (isPseudoFullscreen) {
      const prev = document.body.style.overflow
      document.body.style.overflow = 'hidden'
      return () => {
        document.body.style.overflow = prev
      }
    }
  })

  // ── Pure Drawing Helpers ───────────────────────────────────────────────────
  function hexRgba(hex: string, a: number): string {
    const h = hex.replace('#', '')
    const r = parseInt(h.slice(0, 2), 16)
    const g = parseInt(h.slice(2, 4), 16)
    const b = parseInt(h.slice(4, 6), 16)
    return `rgba(${r},${g},${b},${Math.max(0, Math.min(1, a)).toFixed(3)})`
  }
  const lerp = (a: number, b: number, t: number) => a + (b - a) * t

  function drawArcArrow(
    ctx: CanvasRenderingContext2D,
    a: { px: number; py: number },
    b: { px: number; py: number },
    opts: {
      color: string
      width?: number
      dash?: number[]
      bend?: number
      double?: boolean
      arrow?: boolean
      arrowSize?: number
      trimA?: number
      trimB?: number
      glow?: boolean
    },
  ): { p0x: number; p0y: number; cx: number; cy: number; p1x: number; p1y: number } | null {
    const dx = b.px - a.px
    const dy = b.py - a.py
    const d = Math.hypot(dx, dy)
    if (d < 6) return null
    const bend = opts.bend ?? 0.14
    const mx = (a.px + b.px) / 2 - dy * bend
    const my = (a.py + b.py) / 2 + dx * bend
    const t0 = Math.min(0.24, (opts.trimA ?? 8) / d)
    const t1 = Math.max(0.76, 1 - (opts.trimB ?? 10) / d)
    const pt = (u: number) => ({
      x: (1 - u) * (1 - u) * a.px + 2 * (1 - u) * u * mx + u * u * b.px,
      y: (1 - u) * (1 - u) * a.py + 2 * (1 - u) * u * my + u * u * b.py,
    })
    const p0 = pt(t0)
    const p1 = pt(t1)
    ctx.save()
    if (opts.glow) {
      ctx.shadowColor = opts.color
      ctx.shadowBlur = 7
    }
    ctx.strokeStyle = opts.color
    ctx.lineWidth = opts.width ?? 1.1
    ctx.setLineDash(opts.dash ?? [])
    ctx.beginPath()
    ctx.moveTo(p0.x, p0.y)
    ctx.quadraticCurveTo(mx, my, p1.x, p1.y)
    ctx.stroke()
    if (opts.double) {
      const nx = (-dy / d) * 2.1
      const ny = (dx / d) * 2.1
      ctx.beginPath()
      ctx.moveTo(p0.x + nx, p0.y + ny)
      ctx.quadraticCurveTo(mx + nx, my + ny, p1.x + nx, p1.y + ny)
      ctx.stroke()
    }
    if (opts.arrow) {
      const prev = pt(Math.max(t0, t1 - 0.1))
      const ang = Math.atan2(p1.y - prev.y, p1.x - prev.x)
      const sz = opts.arrowSize ?? 4.3
      ctx.setLineDash([])
      ctx.fillStyle = opts.color
      ctx.beginPath()
      ctx.moveTo(p1.x, p1.y)
      ctx.lineTo(p1.x - sz * Math.cos(ang - 0.45), p1.y - sz * Math.sin(ang - 0.45))
      ctx.lineTo(p1.x - sz * Math.cos(ang + 0.45), p1.y - sz * Math.sin(ang + 0.45))
      ctx.closePath()
      ctx.fill()
    }
    ctx.restore()
    return { p0x: p0.x, p0y: p0.y, cx: mx, cy: my, p1x: p1.x, p1y: p1.y }
  }

  function drawDiamond(
    ctx: CanvasRenderingContext2D,
    x: number,
    y: number,
    s: number,
    col: string,
    dark: boolean,
  ) {
    ctx.save()
    ctx.translate(x, y)
    ctx.rotate(Math.PI / 4)
    ctx.fillStyle = col
    ctx.fillRect(-s, -s, s * 2, s * 2)
    ctx.strokeStyle = dark ? '#11160f' : '#fbfcf8'
    ctx.lineWidth = 1.1
    ctx.strokeRect(-s, -s, s * 2, s * 2)
    ctx.restore()
  }

  // ── Main Canvas Renderer (Driven by rAF Loop; Reactive State Schedules Draw) ─
  $effect(() => {
    // Subscribe to every non-camera reactive dependency and schedule one rAF draw
    void canvasEl
    void theme.resolved
    void theme.mix
    void canvasWidth
    void canvasHeight
    void morph.current
    void modelKey
    void detail
    void earlyW
    void stalledK
    void selectedId
    void hoveredId
    void activeArrowKind
    void activeEdgeKey
    void activeEdge
    void layers.code
    void layers.provers
    void layers.incomp
    void layers.math
    void layers.hunters
    void layers.arrows
    void allEdges
    void soundnessAssumptions
    void tierBuckets
    void minimapEl
    void showMinimap
    scheduleRender()
  })

  function drawScene() {
    const cv = canvasEl
    if (!cv) return
    const ctx = cv.getContext('2d')
    if (!ctx) return

    const dark = theme.resolved === 'dark'
    const W = canvasWidth
    const H = canvasHeight
    const t = morph.current
    const mk = modelKey
    const det = detail
    const wVal = earlyW
    const kVal = stalledK
    const sel = selectedId
    const hov = hoveredId
    const focus = hov || sel
    const hiArrowKind = activeArrowKind
    const hiEdgeKey = activeEdgeKey
    const hiEdge = activeEdge
    const zm = curZ
    const pxOff = curX
    const pyOff = curY
    const showCode = layers.code
    const showProvers = layers.provers
    const showIncomp = layers.incomp
    const showMath = layers.math
    const showHunters = layers.hunters
    const showArrows = layers.arrows
    const M = MODEL_CONFIGS[mk]
    const ml = MODEL_LANDMARKS[mk]
    const edges = allEdges
    const assumptions = soundnessAssumptions
    const { byU, descUs, ascUs } = tierBuckets
    const mmCv = minimapEl
    const showMm = showMinimap

    const dpr = Math.min(window.devicePixelRatio || 1, 2)
    if (cv.width !== Math.round(W * dpr) || cv.height !== Math.round(H * dpr)) {
      cv.width = Math.round(W * dpr)
      cv.height = Math.round(H * dpr)
    }

    // Disp theme palette
    const fg = dark ? '#edf3eb' : '#253829'
    const faintFg = dark ? '#8fa292' : '#7f927f'
    const warnCol = dark ? '#e6b555' : '#d99a2b'
    const assumeCol = dark ? '#f59b42' : '#e07a24'
    const errCol = dark ? '#e8899a' : '#c95f6d'
    const okCol = dark ? '#78be8c' : '#3a9d63'
    const tealCol = dark ? '#5fc8d8' : '#1d7f8a'
    const irisCol = dark ? '#b79df0' : '#7c5cbf'
    const blossomCol = dark ? '#e8a7b6' : '#d48297'
    const mono = "'JetBrains Mono Variable', 'JetBrains Mono', ui-monospace, monospace"

    ctx.setTransform(dpr, 0, 0, dpr, 0, 0)
    ctx.clearRect(0, 0, W, H)

    const isNarrow = W < 520
    const cx = W * 0.5
    const cy = H - (isNarrow ? 18 : 24)
    const Rmax = Math.min(H - (isNarrow ? 26 : 32), W * (isNarrow ? 0.58 : 0.51))
    const arcDeg = isNarrow ? 156 : 163
    const arcL = (-arcDeg * Math.PI) / 180
    const arcR = (-(180 - arcDeg) * Math.PI) / 180
    const logMin = Math.log(M.minX)
    const logMax = Math.log(M.maxX)
    const rMin = isNarrow ? 14 : 18
    const xToR = (x: number) =>
      rMin +
      Math.max(0, Math.min(1.02, (Math.log(Math.max(x, M.minX)) - logMin) / (logMax - logMin))) *
        (Rmax - rMin)
    const rL = xToR(M.L)
    const tierRB = (idx: number) =>
      idx === 0 ? 0 : (isNarrow ? 26 : 34) + (idx / (CANOPY_TIERS.length - 1)) * (Rmax - (isNarrow ? 26 : 34))

    const toScreen = (wx: number, wy: number) => ({
      sx: wx * zm + pxOff,
      sy: wy * zm + pyOff,
    })

    // ── 1. Disp Grove Backdrop ──────────────────────────────────────────────
    const sky = ctx.createRadialGradient(cx, cy, 4, cx, cy, Math.max(W, H))
    if (dark) {
      sky.addColorStop(0.0, '#1e3222')
      sky.addColorStop(0.24, '#16241b')
      sky.addColorStop(0.62, '#131b17')
      sky.addColorStop(1.0, '#11160f')
    } else {
      sky.addColorStop(0.0, '#e3f3e1')
      sky.addColorStop(0.24, '#edf6ea')
      sky.addColorStop(0.62, '#f3f7ef')
      sky.addColorStop(1.0, '#f5f8f0')
    }
    ctx.fillStyle = sky
    ctx.fillRect(0, 0, W, H)

    ctx.save()
    ctx.translate(pxOff, pyOff)
    ctx.scale(zm, zm)

    const dimContext = !!focus || !!hiArrowKind || !!hiEdgeKey

    // ── 2A. Empirical Survival Nested Gradients (View A) ────────────────────
    if (t < 0.98) {
      ctx.save()
      ctx.globalAlpha = 1 - t
      descUs.forEach((U, uIdx) => {
        const grp = byU.get(U)!
        const rep = grp[grp.length - 1]!.tr
        const col = dark ? rep.dCol : rep.lCol
        const info = tierCredenceInfo(U, mk, wVal, kVal)
        const rU = xToR(U)
        const hi =
          !!focus &&
          (grp.some(g => g.tr.id === focus) ||
            ((focus === 'Lean4' || focus === 'Rocq9') && grp.some(g => g.tr.id === 'H_CLASSICAL')))
        const dim = dimContext && !hi

        const grad = ctx.createRadialGradient(cx, cy, 0, cx, cy, Math.max(20, rU))
        const maxA = hi ? (dark ? 0.3 : 0.25) : dim ? 0.032 : dark ? 0.14 : 0.13
        for (let i = 0; i <= 22; i++) {
          const f = i / 22
          const r = f * rU
          const xv = Math.exp(logMin + Math.max(0, (r - rMin) / (Rmax - rMin)) * (logMax - logMin))
          const s = r <= rL ? 1.0 : info.surv(xv)
          grad.addColorStop(f, hexRgba(col, maxA * Math.pow(s, 0.85)))
        }
        ctx.beginPath()
        ctx.moveTo(cx, cy)
        ctx.arc(cx, cy, rU, arcL, arcR)
        ctx.closePath()
        ctx.fillStyle = grad
        ctx.fill()

        ctx.beginPath()
        ctx.arc(cx, cy, rU, arcL, arcR)
        ctx.strokeStyle = hexRgba(col, hi ? 0.88 : dim ? 0.12 : 0.44)
        ctx.lineWidth = (hi ? 1.8 : 1.0) / Math.sqrt(zm)
        ctx.setLineDash([4 / zm, 3 / zm])
        ctx.stroke()
        ctx.setLineDash([])

        const la = (-(arcDeg + 1.5) + uIdx * 5.6) * (Math.PI / 180)
        const lx = cx + rU * Math.cos(la)
        const ly = cy + rU * Math.sin(la)
        if (lx > 4 && ly > 14) {
          ctx.font = `600 ${(isNarrow ? 7.8 : 8.6) / Math.sqrt(zm)}px ${mono}`
          ctx.textAlign = 'left'
          ctx.fillStyle = col
          ctx.fillText(`≤${fmtCompact(U)}`, Math.max(6, lx), ly + 2)
        }
      })

      ctx.beginPath()
      ctx.arc(cx, cy, rL, arcL, arcR)
      ctx.strokeStyle = hexRgba(okCol, 0.62)
      ctx.lineWidth = 1.4 / Math.sqrt(zm)
      ctx.setLineDash([5 / zm, 3 / zm])
      ctx.stroke()
      ctx.setLineDash([])
      const la = (-(arcDeg - 4) * Math.PI) / 180
      ctx.font = `bold ${(isNarrow ? 8 : 8.8) / Math.sqrt(zm)}px ${mono}`
      ctx.textAlign = 'left'
      ctx.fillStyle = okCol
      ctx.fillText(`L=${fmtCompact(M.L)} solved`, cx + rL * Math.cos(la) + 4, cy + rL * Math.sin(la) - 4)
      ctx.restore()
    }

    // ── 2B. Logical Canopy 14 Concentric Halos + 3 Band Boundaries (View B) ─
    if (t > 0.02) {
      ctx.save()
      ctx.globalAlpha = t
      for (let i = CANOPY_TIERS.length - 1; i >= 1; i--) {
        const tr = CANOPY_TIERS[i]!
        const col = dark ? tr.dCol : tr.lCol
        const rOut = tierRB(i)
        const rIn = tierRB(i - 1)
        const hi =
          focus === tr.id || ((focus === 'Lean4' || focus === 'Rocq9') && tr.id === 'H_CLASSICAL')
        const dim = dimContext && !hi

        const g = ctx.createRadialGradient(cx, cy, Math.max(0, rIn * 0.65), cx, cy, rOut)
        const peak = hi ? (dark ? 0.3 : 0.25) : dim ? 0.028 : dark ? 0.115 : 0.11
        g.addColorStop(0.0, hexRgba(col, peak * 0.18))
        g.addColorStop(0.78, hexRgba(col, peak * 0.62))
        g.addColorStop(0.97, hexRgba(col, peak))
        g.addColorStop(1.0, hexRgba(col, 0))

        ctx.beginPath()
        ctx.moveTo(cx, cy)
        ctx.arc(cx, cy, rOut, arcL, arcR)
        ctx.closePath()
        ctx.fillStyle = g
        ctx.fill()

        const isBandBorder = tr.id === 'H_FULL' || tr.ceiling
        ctx.beginPath()
        ctx.arc(cx, cy, rOut, arcL, arcR)
        ctx.strokeStyle = tr.ceiling
          ? hexRgba(warnCol, 0.8)
          : tr.id === 'H_FULL'
            ? hexRgba(okCol, hi ? 0.9 : 0.65)
            : hexRgba(col, hi ? 0.88 : dim ? 0.12 : 0.34)
        ctx.lineWidth = (hi ? 1.8 : isBandBorder ? 1.45 : 0.85) / Math.sqrt(zm)
        ctx.setLineDash(tr.ceiling ? [5 / zm, 3 / zm] : [])
        ctx.stroke()
        ctx.setLineDash([])
      }

      if (!isNarrow) {
        // Left-side 3-band architectural labels (Live core / 0-axiom extensions / Relative axioms)
        const bandMarkers: { idx: number; deg: number; label: string; col: string }[] = [
          { idx: 3, deg: -158, label: 'live core · kernel.disp', col: okCol },
          { idx: 7, deg: -152, label: '0-axiom ext · power_kernels', col: tealCol },
          { idx: 12, deg: -144, label: 'relative axioms · model hyp.', col: irisCol },
        ]
        ctx.font = `600 ${8.0 / Math.sqrt(zm)}px ${mono}`
        ctx.textAlign = 'right'
        for (const bm of bandMarkers) {
          const rB = tierRB(bm.idx) - 4
          const aBand = (bm.deg * Math.PI) / 180
          const tw = ctx.measureText(bm.label).width
          const bx = Math.max(tw + 10, cx + rB * Math.cos(aBand) - 6)
          const by = cy + rB * Math.sin(aBand)
          if (by > 20) {
            ctx.fillStyle = hexRgba(bm.col, dimContext ? 0.35 : 0.8)
            ctx.fillText(bm.label, bx, by)
          }
        }

        // Right-side U* brackets shifted clear of bug-hunters with strict monotonic Y spacing
        const aBr = (-24 * Math.PI) / 180
        let lastBrY = Infinity
        const minGap = 12.5 / Math.sqrt(zm)
        const sortedEntries = [...byU.entries()].sort((a, b) => a[0] - b[0])
        for (const [U, grp] of sortedEntries) {
          const r0 = tierRB(grp[0]!.idx) - 10
          const r1 = tierRB(grp[grp.length - 1]!.idx) - 2
          const info = tierCredenceInfo(U, mk, wVal, kVal)
          const x0 = cx + r0 * Math.cos(aBr)
          const y0 = cy + r0 * Math.sin(aBr)
          const x1 = cx + r1 * Math.cos(aBr)
          const y1 = cy + r1 * Math.sin(aBr)
          const nx = -Math.sin(aBr) * 4.5
          const ny = Math.cos(aBr) * 4.5
          ctx.beginPath()
          ctx.moveTo(x0 - nx, y0 - ny)
          ctx.lineTo(x0, y0)
          ctx.lineTo(x1, y1)
          ctx.lineTo(x1 - nx, y1 - ny)
          ctx.strokeStyle = hexRgba(warnCol, dimContext ? 0.28 : 0.7)
          ctx.lineWidth = 1.5 / Math.sqrt(zm)
          ctx.stroke()

          const rMid = 0.5 * (r0 + r1)
          let ty = cy + rMid * Math.sin(aBr) + 3
          if (ty > lastBrY - minGap) {
            ty = lastBrY - minGap
          }
          lastBrY = ty

          const medStr = info.q50 < 100 ? String(info.q50) : info.q50Text
          const brTxt = `≤${fmtCompact(U)} (med ${medStr})`
          ctx.font = `600 ${8.0 / Math.sqrt(zm)}px ${mono}`
          ctx.textAlign = 'left'
          ctx.fillStyle = hexRgba(warnCol, dimContext ? 0.35 : 0.9)
          const tw = ctx.measureText(brTxt).width
          const tx = Math.min(W - tw - 8, cx + rMid * Math.cos(aBr) + 7)
          ctx.fillText(brTxt, tx, ty)
        }
      }
      ctx.restore()
    }

    // ── 3. Compute World Positions for All Active Landmarks ─────────────────
    interface DrawNode {
      id: string
      name: string
      kind: CanopyKind
      imp: number
      px: number
      py: number
      r: number
      col: string
      ceiling?: boolean
      workhorse?: boolean
      prefAlign: CanvasTextAlign
      prefDy: number
    }
    const pos: Record<string, DrawNode> = {}
    const nextWorldPos = new Map<string, { px: number; py: number }>()

    const posA: Record<string, { r: number; ang: number }> = {
      H_PURE: { r: 0, ang: -90 },
      H_BASE: { r: rL * 0.62, ang: -90 },
    }
    let lastR = rL + (isNarrow ? 12 : 16)
    ascUs.forEach(U => {
      const grp = byU.get(U)!
      const info = tierCredenceInfo(U, mk, wVal, kVal)
      const rU = xToR(U)
      const rMed = xToR(info.q50)
      const n = grp.length
      if (n >= 4) {
        const rOuter = Math.min(rU - (isNarrow ? 16 : 22), Math.max(lastR + 28, rMed * 0.38 + rU * 0.62))
        const rInner = Math.max(rL + 16, rOuter - (isNarrow ? 22 : 28))
        lastR = rOuter
        const span = isNarrow ? 48 : 54
        grp.forEach((g, idx) => {
          const ang = -90 - span / 2 + (idx / (n - 1)) * span
          posA[g.tr.id] = { r: idx % 2 === 0 ? rInner : rOuter, ang }
        })
      } else {
        const rCenter = Math.min(rU - 2, Math.max(lastR + (isNarrow ? 24 : 32), rMed * 0.35 + rU * 0.65))
        lastR = rCenter
        const span = Math.min(isNarrow ? 42 : 48, (n - 1) * 23)
        grp.forEach((g, idx) => {
          const ang = n === 1 ? -90 : -90 - span / 2 + (idx / (n - 1)) * span
          posA[g.tr.id] = { r: rCenter + (idx === 1 && n === 3 ? 6 : 0), ang }
        })
      }
    })

    CANOPY_TIERS.forEach((tr, i) => {
      const a = posA[tr.id]!
      const rB = i === 0 ? 0 : tierRB(i) - (isNarrow ? 7 : 9)
      const r = lerp(a.r, rB, t)
      const ang = lerp(a.ang, -90, t)
      const rad = (ang * Math.PI) / 180
      const px = cx + r * Math.cos(rad)
      const py = cy + r * Math.sin(rad)
      pos[tr.id] = {
        id: tr.id,
        name: tr.name,
        kind: 'tier',
        imp: tr.imp,
        px,
        py,
        r,
        col: dark ? tr.dCol : tr.lCol,
        ceiling: tr.ceiling,
        workhorse: tr.workhorse,
        prefAlign: 'center',
        prefDy: tr.id === 'H_PURE' ? 13 : t > 0.5 ? 3 : tr.id === 'H_FULL' ? 12 : -6,
      }
      nextWorldPos.set(tr.id, { px, py })
    })

    if (showProvers) {
      for (const p of CANOPY_PROVERS) {
        const host = pos[p.tier]!
        const hostIdx = CANOPY_TIERS.findIndex(tr => tr.id === p.tier)
        const rA = host.r + p.rOff
        const rB = tierRB(hostIdx) - 7 + p.rOff * 0.4
        const r = lerp(rA, rB, t)
        const ang = lerp(p.angA, p.angB, t)
        const rad = (ang * Math.PI) / 180
        const px = cx + r * Math.cos(rad)
        const py = cy + r * Math.sin(rad)
        pos[p.id] = {
          id: p.id,
          name: p.name,
          kind: 'prover',
          imp: p.imp,
          px,
          py,
          r,
          col: tealCol,
          prefAlign: 'center',
          prefDy: -6,
        }
        nextWorldPos.set(p.id, { px, py })
      }
    }

    if (showIncomp) {
      for (const inc of CANOPY_INCOMPS) {
        const host = pos[inc.tier]!
        const rA = inc.rFracA ? rL * inc.rFracA : host.r
        const rB = tierRB(Math.floor(inc.rIdxB)) + (inc.rIdxB % 1) * 20 - 12
        const r = lerp(rA, rB, t)
        const ang = lerp(inc.angA, inc.angB, t)
        const rad = (ang * Math.PI) / 180
        const px = cx + r * Math.cos(rad)
        const py = cy + r * Math.sin(rad)
        pos[inc.id] = {
          id: inc.id,
          name: inc.name,
          kind: 'incomp',
          imp: inc.imp,
          px,
          py,
          r,
          col: blossomCol,
          prefAlign: 'center',
          prefDy: -6,
        }
        nextWorldPos.set(inc.id, { px, py })
        if (inc.rFracA) {
          const hi = focus === inc.id
          ctx.save()
          ctx.translate(px, py)
          ctx.rotate(rad + Math.PI / 2)
          const lg = ctx.createRadialGradient(0, 0, 2, 0, 0, 24)
          lg.addColorStop(0, hexRgba(blossomCol, hi ? 0.34 : 0.18))
          lg.addColorStop(1, hexRgba(blossomCol, 0))
          ctx.fillStyle = lg
          ctx.beginPath()
          ctx.ellipse(0, 0, 24, 12, 0, 0, Math.PI * 2)
          ctx.fill()
          ctx.strokeStyle = hexRgba(blossomCol, hi ? 0.85 : 0.42)
          ctx.lineWidth = (hi ? 1.4 : 0.9) / Math.sqrt(zm)
          ctx.setLineDash([3 / zm, 2.5 / zm])
          ctx.stroke()
          ctx.restore()
        }
      }
    }

    if (showCode) {
      for (const d of CANOPY_DISP_CODE) {
        const xVal = mk === 'tm' ? d.xTm : mk === 'bt' ? d.xBt : d.xBlc
        const tIdx = CANOPY_TIERS.findIndex(tr => tr.id === d.tier)
        const rA = xToR(xVal)
        const rB = tIdx === 0 ? (d.kind === 'caught' ? 54 : 30) : tierRB(tIdx) - 10
        const r = lerp(rA, rB, t)
        const ang = lerp(d.angA, d.angB, t)
        const rad = (ang * Math.PI) / 180
        const px = cx + r * Math.cos(rad)
        const py = cy + r * Math.sin(rad)
        pos[d.id] = {
          id: d.id,
          name: d.name,
          kind: d.kind,
          imp: d.imp,
          px,
          py,
          r,
          col: d.kind === 'caught' ? errCol : okCol,
          prefAlign: px < cx ? 'right' : 'left',
          prefDy: 3,
        }
        nextWorldPos.set(d.id, { px, py })
      }
    }

    if (showMath) {
      for (const p of ml.math) {
        const tIdx = CANOPY_TIERS.findIndex(tr => tr.id === p.tier)
        const rA = xToR(p.x)
        const rB = p.id === 'P_LAVER' ? Rmax + 8 : tIdx === 0 ? 40 : tierRB(tIdx) - 10
        const r = lerp(rA, rB, t)
        const ang = lerp(p.angA, p.angB, t)
        const rad = (ang * Math.PI) / 180
        const px = cx + r * Math.cos(rad)
        const py = cy + r * Math.sin(rad)
        pos[p.id] = {
          id: p.id,
          name: p.name,
          kind: p.open ? 'open' : 'math',
          imp: p.imp,
          px,
          py,
          r,
          col: warnCol,
          prefAlign: 'left',
          prefDy: 3,
        }
        nextWorldPos.set(p.id, { px, py })
      }
    }

    if (showHunters) {
      for (const h of ml.hunters) {
        const bIdx = CANOPY_TIERS.findIndex(tr => tr.id === h.blocks)
        const rA = xToR(h.x)
        const rB = tierRB(bIdx) + 5
        const r = lerp(rA, rB, t)
        const ang = lerp(h.angA, -42, t)
        const rad = (ang * Math.PI) / 180
        const px = cx + r * Math.cos(rad)
        const py = cy + r * Math.sin(rad)
        pos[h.id] = {
          id: h.id,
          name: h.name,
          kind: 'hunter',
          imp: h.imp,
          px,
          py,
          r,
          col: irisCol,
          prefAlign: t > 0.5 ? 'right' : 'left',
          prefDy: 3,
        }
        nextWorldPos.set(h.id, { px, py })
      }
      const rOm = lerp(rL * 0.72, 92, t)
      const aOm = (-22 * Math.PI) / 180
      const omX = cx + rOm * Math.cos(aOm)
      const omY = cy + rOm * Math.sin(aOm)
      pos['P_OMEGA'] = {
        id: 'P_OMEGA',
        name: 'Ω (loop)',
        kind: 'loop',
        imp: 81,
        px: omX,
        py: omY,
        r: rOm,
        col: errCol,
        prefAlign: 'left',
        prefDy: 3,
      }
      nextWorldPos.set('P_OMEGA', { px: omX, py: omY })
      for (const rf of CANOPY_REFUTED) {
        const r = lerp(Rmax * rf.rFrac, Rmax * (rf.rFrac + 0.04), t)
        const ang = (lerp(rf.angA, rf.angB, t) * Math.PI) / 180
        const px = cx + r * Math.cos(ang)
        const py = cy + r * Math.sin(ang)
        pos[rf.id] = {
          id: rf.id,
          name: rf.name,
          kind: 'refuted',
          imp: rf.imp,
          px,
          py,
          r,
          col: errCol,
          prefAlign: 'center',
          prefDy: -6,
        }
        nextWorldPos.set(rf.id, { px, py })
        const ug = ctx.createRadialGradient(px, py, 3, px, py, 30)
        ug.addColorStop(0, hexRgba(errCol, 0.26))
        ug.addColorStop(1, hexRgba(errCol, 0))
        ctx.fillStyle = ug
        ctx.beginPath()
        ctx.arc(px, py, 30, 0, Math.PI * 2)
        ctx.fill()
      }
    }
    worldPositions = nextWorldPos

    // ── 4. Connected Set & Constellation Arrows (with Kind + Single-Edge Highlight) ──
    const connectedToFocus = new Set<string>()
    if (focus) {
      for (const e of edges) {
        if (e.from === focus && pos[e.to]) connectedToFocus.add(e.to)
        else if (e.to === focus && pos[e.from]) connectedToFocus.add(e.from)
      }
    }
    if (hiEdge) {
      if (pos[hiEdge.from]) connectedToFocus.add(hiEdge.from)
      if (pos[hiEdge.to]) connectedToFocus.add(hiEdge.to)
    }
    if (hiArrowKind) {
      for (const e of edges) {
        if (e.kind === hiArrowKind && pos[e.from] && pos[e.to]) {
          connectedToFocus.add(e.from)
          connectedToFocus.add(e.to)
        }
      }
    }

    const nextDrawnArrows: DrawnArrowHit[] = []
    if (showArrows) {
      const lwScale = 1 / Math.sqrt(zm)
      const edgeColor = (kind: CanopyEdgeKind, alpha: number) => {
        if (kind === 'proves_sound') return hexRgba(tealCol, alpha)
        if (kind === 'stronger') return hexRgba(okCol, alpha)
        if (kind === 'equiv') return hexRgba(tealCol, alpha)
        if (kind === 'incomp') return hexRgba(blossomCol, alpha)
        if (kind === 'certifies') return hexRgba(warnCol, alpha)
        if (kind === 'blocks') return hexRgba(irisCol, alpha)
        return hexRgba(errCol, alpha)
      }

      for (const e of edges) {
        const a = pos[e.from]
        const b = pos[e.to]
        if (!a || !b) continue
        const ek = edgeKey(e)
        const isExactEdge = hiEdgeKey === ek
        const isKindMatch = hiArrowKind === e.kind
        const isNodeHit = focus === e.from || focus === e.to
        const isHighlighted = isExactEdge || isKindMatch || isNodeHit

        // Decide resting visibility when not specifically highlighted
        if (!isHighlighted) {
          if (hiArrowKind || hiEdgeKey) {
            // While an arrow kind or single arrow is spotlighted, dim unrelated resting arrows
            if (e.kind === 'stronger' && (a.kind !== 'tier' || b.kind !== 'tier')) continue
            if (e.kind === 'certifies' && b.kind !== 'hunter') continue
            if (e.kind === 'proves_sound') continue
            if (e.kind === 'blocks' && a.imp < 75) continue
            if (e.kind === 'equiv' && e.from !== 'Lean4' && e.from !== 'Rocq9') continue
            if (e.kind === 'refutes' && e.from !== 'P_OMEGA') continue
          } else {
            if (e.kind === 'proves_sound') {
              // By default, display ALL soundness proof arrows in the sky!
            } else if (e.kind === 'stronger') {
              if (a.kind !== 'tier' || b.kind !== 'tier' || t > 0.72) continue
            } else if (e.kind === 'equiv') {
              const major =
                (e.from === 'Rocq9' && e.to === 'Lean4') ||
                (e.from === 'Lean4' && e.to === 'H_CLASSICAL')
              if (!major) continue
            } else if (e.kind === 'certifies') {
              if (b.kind !== 'hunter') continue
            } else if (e.kind === 'blocks') {
              if (t > 0.75 || a.imp < 75 || b.kind !== 'tier') continue
            } else if (e.kind === 'refutes') {
              if (e.from !== 'P_OMEGA') continue
            }
          }
        }

        const baseA =
          e.kind === 'proves_sound'
            ? t > 0.5
              ? 0.56
              : 0.64
            : e.kind === 'equiv' || e.kind === 'incomp'
              ? 0.68
              : e.kind === 'refutes'
                ? 0.72
                : e.kind === 'certifies'
                  ? 0.48
                  : e.kind === 'stronger'
                    ? 0.24
                    : 0.36

        let alpha: number
        if (isExactEdge) {
          alpha = 1.0
        } else if (hiEdgeKey) {
          alpha = isNodeHit || isKindMatch ? 0.42 : 0.1
        } else if (hiArrowKind) {
          alpha = isKindMatch ? 0.95 : 0.08
        } else if (focus) {
          alpha = isNodeHit ? 0.96 : baseA * 0.14
        } else {
          alpha = e.kind === 'stronger' ? baseA * (1 - t / 0.72) : baseA
        }

        const width =
          (isExactEdge
            ? 2.7
            : isKindMatch || isNodeHit
              ? 1.9
              : e.kind === 'proves_sound'
                ? 1.4
                : e.kind === 'refutes'
                  ? 1.3
                  : 1.0) * lwScale

        const isVerticalSpineSound = e.kind === 'proves_sound' && Math.abs(a.px - b.px) < 14
        const bend =
          e.kind === 'proves_sound'
            ? isVerticalSpineSound
              ? 0.44
              : 0.18
            : e.kind === 'certifies' || e.kind === 'equiv' || e.kind === 'incomp'
              ? -0.12
              : 0.1

        const geom = drawArcArrow(ctx, a, b, {
          color: edgeColor(e.kind, alpha),
          width,
          double: e.kind === 'equiv',
          dash:
            e.kind === 'incomp'
              ? [3 * lwScale, 2.5 * lwScale]
              : e.kind === 'certifies'
                ? [2 * lwScale, 2.5 * lwScale]
                : e.kind === 'blocks'
                  ? [5.5 * lwScale, 2.8 * lwScale]
                  : e.kind === 'refutes'
                    ? [4 * lwScale, 2.2 * lwScale]
                    : undefined,
          arrow: e.kind !== 'equiv' && e.kind !== 'incomp',
          arrowSize: (isExactEdge ? 6.4 : isKindMatch || isNodeHit ? 5.2 : 4.2) * lwScale,
          bend,
          trimA: 6 / zm,
          trimB: 9 / zm,
          glow: isExactEdge,
        })

        if (geom && alpha >= 0.15) {
          const sp0 = toScreen(geom.p0x, geom.p0y)
          const sc = toScreen(geom.cx, geom.cy)
          const sp1 = toScreen(geom.p1x, geom.p1y)
          nextDrawnArrows.push({
            key: ek,
            edge: e,
            p0x: sp0.sx,
            p0y: sp0.sy,
            cx: sc.sx,
            cy: sc.sy,
            p1x: sp1.sx,
            p1y: sp1.sy,
          })
        }
      }
    }
    drawnArrows = nextDrawnArrows

    // Orange assumption halos at the unproved ends of soundness proof chains
    if (showArrows) {
      for (const aid of assumptions) {
        const an = pos[aid]
        if (!an) continue
        const haloDim = dimContext && focus !== aid && !connectedToFocus.has(aid) && hiArrowKind !== 'proves_sound'
        const haloR = (focus === aid || hiArrowKind === 'proves_sound' ? 30 : 25) / Math.sqrt(zm)
        const og = ctx.createRadialGradient(an.px, an.py, 2 / Math.sqrt(zm), an.px, an.py, haloR)
        og.addColorStop(0.0, hexRgba(assumeCol, haloDim ? 0.14 : dark ? 0.46 : 0.38))
        og.addColorStop(0.48, hexRgba(assumeCol, haloDim ? 0.06 : dark ? 0.2 : 0.17))
        og.addColorStop(1.0, hexRgba(assumeCol, 0))
        ctx.fillStyle = og
        ctx.beginPath()
        ctx.arc(an.px, an.py, haloR, 0, Math.PI * 2)
        ctx.fill()
      }
    }

    // Focal glow at Concrete Eval
    const fglow = ctx.createRadialGradient(cx, cy, 1, cx, cy, 20)
    fglow.addColorStop(0, hexRgba(okCol, dark ? 0.88 : 0.7))
    fglow.addColorStop(1, hexRgba(okCol, 0))
    ctx.fillStyle = fglow
    ctx.beginPath()
    ctx.arc(cx, cy, 20, 0, Math.PI * 2)
    ctx.fill()

    ctx.restore() // Crisp 1:1 screen pixels for stars, rings & typography

    // ── 5. Screen-Space Stars + Importance-Ordered Clutter Packing ──────────
    const allNodes = Object.values(pos)
    const screenPts = new Map<string, { sx: number; sy: number }>()
    for (const n of allNodes) {
      screenPts.set(n.id, toScreen(n.px, n.py))
    }

    const localCrowd = new Map<string, number>()
    for (const a of allNodes) {
      const sa = screenPts.get(a.id)!
      let crowd = 0
      for (const b of allNodes) {
        if (a.id === b.id) continue
        const sb = screenPts.get(b.id)!
        if (Math.hypot(sa.sx - sb.sx, sa.sy - sb.sy) < 54) crowd++
      }
      localCrowd.set(a.id, crowd)
    }

    const nextHits: HitEntry[] = []
    for (const n of allNodes) {
      const { sx, sy } = screenPts.get(n.id)!
      if (sx < -24 || sx > W + 24 || sy < -24 || sy > H + 24) continue
      nextHits.push({ id: n.id, sx, sy, imp: n.imp })

      const isSel = sel === n.id
      const isHov = hov === n.id
      const isEdgeEnd = !!hiEdge && (hiEdge.from === n.id || hiEdge.to === n.id)
      const isAssumption = showArrows && assumptions.has(n.id)
      const hi = isSel || isHov || isEdgeEnd
      const isDimNode = dimContext && !hi && !connectedToFocus.has(n.id)
      const scale = 0.65 + 0.55 * ((n.imp - 40) / 60)

      ctx.save()
      if (isDimNode) ctx.globalAlpha = 0.35

      if (isAssumption) {
        ctx.beginPath()
        ctx.arc(sx, sy, hi ? 10.5 : 7.6, 0, Math.PI * 2)
        ctx.fillStyle = hexRgba(assumeCol, dark ? 0.22 : 0.16)
        ctx.fill()
        ctx.strokeStyle = hexRgba(assumeCol, hi ? 0.98 : 0.86)
        ctx.lineWidth = hi ? 2.0 : 1.5
        ctx.stroke()
      }

      if (isSel || isEdgeEnd) {
        ctx.beginPath()
        ctx.arc(sx, sy, isSel ? 9.5 : 8.0, 0, Math.PI * 2)
        ctx.fillStyle = hexRgba(n.col, dark ? 0.25 : 0.2)
        ctx.fill()
        ctx.strokeStyle = n.col
        ctx.lineWidth = 1.6
        ctx.stroke()
      }

      if (n.kind === 'hunter') {
        drawDiamond(ctx, sx, sy, hi ? 4.6 : 3.2 * scale, irisCol, dark)
      } else if (n.kind === 'code' || n.kind === 'caught') {
        const s = hi ? 3.8 : 2.7 * scale
        ctx.fillStyle = n.col
        ctx.fillRect(sx - s, sy - s, s * 2, s * 2)
      } else if (n.kind === 'math' || n.kind === 'open') {
        ctx.beginPath()
        ctx.arc(sx, sy, hi ? 4.0 : 2.6 * scale, 0, Math.PI * 2)
        if (n.kind === 'open') {
          ctx.fillStyle = dark ? '#191f18' : '#fbfcf8'
          ctx.fill()
          ctx.strokeStyle = warnCol
          ctx.lineWidth = 1.5
          ctx.stroke()
        } else {
          ctx.fillStyle = warnCol
          ctx.fill()
        }
      } else if (n.kind === 'loop' || n.kind === 'refuted') {
        ctx.beginPath()
        ctx.arc(sx, sy, hi ? 3.8 : 2.5 * scale, 0, Math.PI * 2)
        ctx.fillStyle = errCol
        ctx.fill()
      } else if (n.kind === 'prover') {
        ctx.beginPath()
        ctx.arc(sx, sy, hi ? 3.8 : 2.5 * scale, 0, Math.PI * 2)
        ctx.fillStyle = tealCol
        ctx.fill()
      } else if (n.kind === 'incomp') {
        ctx.beginPath()
        ctx.arc(sx, sy, hi ? 3.5 : 2.4 * scale, 0, Math.PI * 2)
        ctx.fillStyle = blossomCol
        ctx.fill()
      } else {
        if (t < 0.65 || hi || isAssumption) {
          ctx.beginPath()
          ctx.arc(sx, sy, hi ? 4.0 : isAssumption ? 3.0 : 2.3 * scale, 0, Math.PI * 2)
          ctx.fillStyle = n.col
          ctx.fill()
        }
      }
      ctx.restore()
    }
    hitEntries = nextHits

    // Detail slider + generous zoom-in clutter relaxation!
    const dNorm = Math.min(1, det / 100 + (zm - 1) * 0.32)
    const minImp = 92 - dNorm * 60
    const padX = lerp(isNarrow ? 16 : 22, 2.0, dNorm)
    const padY = lerp(isNarrow ? 11 : 14, 1.5, dNorm)

    const sorted = [...allNodes].sort((a, b) => {
      const pa =
        (a.id === focus || (hiEdge && (hiEdge.from === a.id || hiEdge.to === a.id)) ? 2000 : 0) +
        (connectedToFocus.has(a.id) ? 350 : 0) +
        a.imp
      const pb =
        (b.id === focus || (hiEdge && (hiEdge.from === b.id || hiEdge.to === b.id)) ? 2000 : 0) +
        (connectedToFocus.has(b.id) ? 350 : 0) +
        b.imp
      return pb - pa
    })

    const placedBoxes: { x0: number; x1: number; y0: number; y1: number }[] = []
    let labeled = 0
    const overlaps = (box: { x0: number; x1: number; y0: number; y1: number }) =>
      placedBoxes.some(
        b => box.x0 < b.x1 + padX && box.x1 + padX > b.x0 && box.y0 < b.y1 + padY && box.y1 + padY > b.y0,
      )

    const clampLabelsToEdge = zm <= 1.02 && Math.abs(pxOff) < 2 && Math.abs(pyOff) < 2

    for (const n of sorted) {
      const { sx, sy } = screenPts.get(n.id)!
      if (sx < -60 || sx > W + 60 || sy < -20 || sy > H + 20) continue
      const isEdgeEnd = !!hiEdge && (hiEdge.from === n.id || hiEdge.to === n.id)
      const hi = focus === n.id || isEdgeEnd
      const isConn = connectedToFocus.has(n.id)
      const crowd = localCrowd.get(n.id) ?? 0
      const effMin = minImp - (crowd <= 1 ? 8 * dNorm : 0) + (crowd >= 4 ? 5 : 0)
      if (!hi && !isConn && n.imp < effMin) continue

      const impT = Math.max(0, Math.min(1, (n.imp - 42) / 58))
      const crowdShrink = crowd >= 4 ? -0.6 : 0
      const baseSize = isNarrow ? 7.4 : 8.0
      const fSize = hi ? 11.0 : Math.max(7.4, Math.min(10.8, baseSize + impT * 2.5 + crowdShrink))
      const weight = hi || n.imp >= 90 || n.ceiling || n.workhorse ? 'bold' : n.imp >= 70 ? '600' : '500'
      const txt = n.workhorse && t > 0.5 ? `★ ${n.name}` : n.name

      ctx.font = `${weight} ${fSize.toFixed(1)}px ${mono}`
      const tw = ctx.measureText(txt).width
      const th = fSize + 2

      const candidates: { align: CanvasTextAlign; dx: number; dy: number }[] =
        n.prefAlign === 'center'
          ? [
              { align: 'center', dx: 0, dy: n.prefDy },
              { align: 'center', dx: 0, dy: n.prefDy < 0 ? 12 : -6 },
              { align: 'left', dx: 6, dy: 3 },
              { align: 'right', dx: -6, dy: 3 },
            ]
          : n.prefAlign === 'left'
            ? [
                { align: 'left', dx: 6, dy: 3 },
                { align: 'right', dx: -6, dy: 3 },
                { align: 'center', dx: 0, dy: -6 },
              ]
            : [
                { align: 'right', dx: -6, dy: 3 },
                { align: 'left', dx: 6, dy: 3 },
                { align: 'center', dx: 0, dy: -6 },
              ]

      let chosen: {
        tx: number
        ty: number
        align: CanvasTextAlign
        box: { x0: number; x1: number; y0: number; y1: number }
      } | null = null
      for (const c of candidates) {
        let tx = sx + c.dx
        const ty = sy + c.dy
        let x0: number
        let x1: number
        if (c.align === 'center') {
          if (clampLabelsToEdge) tx = Math.max(tw / 2 + 5, Math.min(W - tw / 2 - 5, tx))
          x0 = tx - tw / 2
          x1 = tx + tw / 2
        } else if (c.align === 'left') {
          if (clampLabelsToEdge) tx = Math.min(W - tw - 5, tx)
          x0 = tx
          x1 = tx + tw
        } else {
          if (clampLabelsToEdge) tx = Math.max(tw + 5, tx)
          x0 = tx - tw
          x1 = tx
        }
        const box = { x0, x1, y0: ty - th + 1, y1: ty + 2 }
        if (clampLabelsToEdge && (box.y0 < 8 || box.y1 > H - 3)) continue
        if (hi || !overlaps(box)) {
          chosen = { tx, ty, align: c.align, box }
          break
        }
      }
      if (!chosen) continue

      placedBoxes.push(chosen.box)
      if (chosen.box.x1 >= 0 && chosen.box.x0 <= W && chosen.box.y1 >= 0 && chosen.box.y0 <= H) {
        labeled++
      }

      const alpha = hi ? 1.0 : dimContext && !isConn ? 0.3 : 0.72 + 0.28 * impT
      const textCol =
        n.kind === 'tier' ? (n.ceiling ? warnCol : n.workhorse ? okCol : fg) : n.kind === 'incomp' ? fg : n.col

      ctx.save()
      ctx.globalAlpha = alpha
      ctx.font = `${weight} ${fSize.toFixed(1)}px ${mono}`
      ctx.textAlign = chosen.align
      ctx.lineWidth = 3.0
      ctx.strokeStyle = dark ? 'rgba(17,22,15,0.90)' : 'rgba(251,252,248,0.94)'
      ctx.strokeText(txt, chosen.tx, chosen.ty)
      ctx.fillStyle = textCol
      ctx.fillText(txt, chosen.tx, chosen.ty)
      ctx.restore()
    }

    if (labeled !== labeledCount) labeledCount = labeled
    if (allNodes.length !== totalCount) totalCount = allNodes.length

    // ── 6. Docked Zoom Overview Mini-Map (rendered in sidebar, never overlayed) ──
    if (showMm && mmCv) {
      const mW = Math.max(160, Math.round(mmCv.clientWidth || 280))
      const mH = Math.max(84, Math.min(170, Math.round((H / W) * mW)))
      if (mmCv.width !== Math.round(mW * dpr) || mmCv.height !== Math.round(mH * dpr)) {
        mmCv.width = Math.round(mW * dpr)
        mmCv.height = Math.round(mH * dpr)
      }
      const mctx = mmCv.getContext('2d')
      if (mctx) {
        const sxM = mW / W
        const syM = mH / H
        mctx.setTransform(dpr, 0, 0, dpr, 0, 0)
        mctx.clearRect(0, 0, mW, mH)

        // Subtle canopy silhouette
        mctx.fillStyle = dark ? '#141c16' : '#f1f6ec'
        mctx.fillRect(0, 0, mW, mH)
        mctx.beginPath()
        mctx.moveTo(cx * sxM, cy * syM)
        mctx.arc(cx * sxM, cy * syM, Rmax * Math.min(sxM, syM), arcL, arcR)
        mctx.closePath()
        mctx.fillStyle = hexRgba(okCol, dark ? 0.12 : 0.14)
        mctx.fill()
        mctx.strokeStyle = hexRgba(faintFg, 0.38)
        mctx.lineWidth = 0.8
        mctx.stroke()

        // Mini soundness chains
        if (showArrows) {
          mctx.strokeStyle = hexRgba(tealCol, 0.45)
          mctx.lineWidth = 0.8
          for (const e of edges) {
            if (e.kind !== 'proves_sound') continue
            const a = pos[e.from]
            const b = pos[e.to]
            if (!a || !b) continue
            mctx.beginPath()
            mctx.moveTo(a.px * sxM, a.py * syM)
            mctx.lineTo(b.px * sxM, b.py * syM)
            mctx.stroke()
          }
        }

        // Mini landmarks + orange assumption halos + selected ring
        for (const n of allNodes) {
          const mx = n.px * sxM
          const my = n.py * syM
          const isAssm = showArrows && assumptions.has(n.id)
          if (isAssm) {
            mctx.beginPath()
            mctx.arc(mx, my, 4.5, 0, Math.PI * 2)
            mctx.fillStyle = hexRgba(assumeCol, 0.34)
            mctx.fill()
            mctx.strokeStyle = assumeCol
            mctx.lineWidth = 0.9
            mctx.stroke()
          }
          mctx.beginPath()
          mctx.arc(mx, my, n.id === sel ? 2.8 : n.kind === 'tier' ? 1.8 : 1.3, 0, Math.PI * 2)
          mctx.fillStyle = n.id === sel ? fg : isAssm ? assumeCol : n.col
          mctx.fill()
        }

        // Live viewport rectangle
        const vx = (-pxOff / zm) * sxM
        const vy = (-pyOff / zm) * syM
        const vw = (W / zm) * sxM
        const vh = (H / zm) * syM
        mctx.fillStyle = hexRgba(okCol, dark ? 0.14 : 0.12)
        mctx.fillRect(vx, vy, vw, vh)
        mctx.strokeStyle = okCol
        mctx.lineWidth = 1.4
        mctx.strokeRect(vx + 0.5, vy + 0.5, Math.max(4, vw - 1), Math.max(4, vh - 1))
      }
    }
  }
</script>

<div class="canopy-wrap" data-testid="canopy-horizon">
  <!-- Compact 1-line intro + expandable full reading guide so the map opens above the fold -->
  <div class="canopy-intro">
    <p class="canopy-summary">
      <strong>14 runnable Disp checker layers</strong> mapped against Gödel bug-hunter horizons (<code>U*</code>)
      and Lean 4 / Rocq 9 soundness arrows (<code>⊢s</code>).
    </p>
    <details class="canopy-guide">
      <summary>How to read the map &amp; 14 layers</summary>
      <div class="canopy-lede">
        <p>
          In disp, a type is any <strong>property</strong> of a program—a return shape, an equivalence
          (<code>fast_dbl ≡ dbl</code>), a safety invariant, termination, or even a guaranteed infinite loop—and a
          type checker is an ordinary program that verifies proofs of those properties without letting broken ones
          slip through. Every universal safety property ("no input breaks this spec", including a checker's own
          soundness) reduces to proving that a counterexample-searcher (<strong>bug-hunter</strong>) loops forever.
          By Gödel, no sound checker can settle its own bug-hunter, so every checker hits a
          <strong>property-checking horizon</strong> where tiny programs exist that it can never decide.
        </p>
        <p>
          Each ring or spine dot is one of disp's <strong>14 runnable checker layers</strong>: rungs 1–4
          (<code>Concrete Eval</code> → <code>W-tree Kernel</code> in <code>core/kernel.disp</code>) are the live
          everyday stack; rungs 5–8 (<code>Universe Factory</code> → <code>Impredicative (Fω)</code> in
          <code>core/power_kernels.disp</code>) add constructive power while staying proved sound in bare Lean 4
          and Rocq 9 with zero extra axioms; rungs 9–14 (<code>Classical ZFC</code> → <code>Vopěnka</code>) cross
          that ceiling under explicit set-theory model assumptions. The green and red <strong>squares</strong> near
          the origin are concrete disp programs and proofs (<code>Nat.add</code>, <code>List.reverse</code>,
          <code>Wasm.add_checked</code>, <code>fast_dbl ≡ dbl</code>, and caught bugs like <code>buggy_dbl</code>)
          well inside the live kernel's reach.
        </p>
        <p class="lede-note">
          <strong>Empirical Horizon</strong> maps radius to program size (TM states, tree nodes, or BLC bits) past
          the solved frontier <code>L</code>: each gradient fades with our estimated chance that a checker settles
          every program up to that size, hitting zero at a verified bug-hunter diamond (<code>U*</code>).
          <strong>Logical Canopy</strong> spaces all 14 tiers evenly to show the ladder and incomparable branches.
          Teal <strong>soundness arrows</strong> (<code>⊢s</code>) trace which systems prove which others sound,
          ending at unproved <strong>trust assumptions</strong> (<code>Lean 4</code>, <code>Rocq 9</code>,
          <code>Vopěnka</code>) in an <strong>orange halo</strong>.
        </p>
      </div>
    </details>
  </div>

  <!-- Fullscreenable Atlas Workspace: Unobstructed Canvas + Docked Info/Controls Underneath -->
  <div
    class="canopy-workspace"
    class:is-fullscreen={isFullscreen}
    class:is-pseudo-fs={isPseudoFullscreen}
    bind:this={workspaceEl}
    data-testid="canopy-workspace"
  >
    <!-- Main Responsive Split: Canvas Stage + Click-to-Inspect Sidebar -->
    <div class="canopy-grid" class:fs-no-side={isFullscreen && !showFsSidebar}>
      <div class="canopy-stage">
        <div class="canvas-viewport" bind:this={viewportEl}>
          <!-- svelte-ignore a11y_no_noninteractive_tabindex -->
          <canvas
            bind:this={canvasEl}
            tabindex="0"
            aria-label="Interactive proof-power canopy and Empirical Horizon map. Drag to pan, Ctrl+scroll or pinch to zoom, click any landmark or arrow to inspect it, press F for fullscreen."
            class:can-pan={true}
            class:is-panning={isDragging}
            class:is-pointer={!!hoveredId || !!hoveredEdgeKey}
            style:height={isFullscreen ? '100%' : `${canvasHeight}px`}
            style:touch-action={canTouchPan ? 'none' : 'pan-y'}
            onpointerdown={onPointerDown}
            onpointermove={onPointerMove}
            onpointerup={onPointerUp}
            onpointercancel={onPointerCancel}
            onpointerleave={onPointerLeave}
            ondblclick={onDblClick}
            onkeydown={onKeyDown}
          ></canvas>
        </div>

        <!-- Docked Status Info + Zoom & Fullscreen Bar Underneath Canvas (Zero Overlays) -->
        <div class="stage-bar" data-testid="canopy-stage-bar">
          <div class="stage-info" aria-live="polite">
            {#if activeEdge}
              {@const fromNode = catalog.get(activeEdge.from)}
              {@const toNode = catalog.get(activeEdge.to)}
              {@const aMeta = ARROW_TYPE_BY_KIND[activeEdge.kind]}
              {#if fromNode && toNode}
                <div
                  class="edge-readout"
                  data-color={aMeta.colorToken}
                  data-testid="canopy-edge-toast"
                >
                  <span class="edge-readout-kind">{aMeta.symbol} {aMeta.shortLabel}</span>
                  <span class="edge-readout-pair">{fromNode.name} → {toNode.name}</span>
                  {#if activeEdge.note}<span class="edge-readout-note">· {activeEdge.note}</span>{/if}
                </div>
              {/if}
            {:else if hoveredMeta}
              <div class="hover-readout" data-testid="canopy-hover-info">
                <span class="kind-pill" data-kind={hoveredMeta.kind}>{kindLabel(hoveredMeta.kind)}</span>
                <span class="hover-name">{hoveredMeta.name}</span>
                {#if hoveredMeta.subtitle}<span class="hover-sub">· {hoveredMeta.subtitle}</span>{/if}
              </div>
            {:else}
              <div class="mode-readout">
                <span class="mode-tag" data-testid="canopy-mode-tag">{modeTag}</span>
                <span class="mode-hint">
                  {isFullscreen
                    ? 'Drag to pan · scroll or pinch to zoom · dbl-click to zoom · Esc to exit'
                    : 'Drag to pan · Ctrl+scroll or pinch to zoom · dbl-click to zoom'}
                </span>
              </div>
            {/if}
          </div>

          <div class="stage-controls">
            <div class="zoom-bar" aria-label="Zoom and viewport controls" data-testid="canopy-zoom-bar">
              <button
                type="button"
                title="Zoom out (−)"
                aria-label="Zoom out"
                data-testid="canopy-zoom-out"
                onclick={() => setZoom(targetZ / 1.4, undefined, undefined, true, 13)}
              >
                −
              </button>
              <span class="zoom-val" data-testid="canopy-zoom-val">{displayZoomPct}%</span>
              <button
                type="button"
                title="Zoom in (+)"
                aria-label="Zoom in"
                data-testid="canopy-zoom-in"
                onclick={() => setZoom(targetZ * 1.4, undefined, undefined, true, 13)}
              >
                +
              </button>
              {#if selectedId}
                <button
                  type="button"
                  class="z-pill z-focus"
                  title="Zoom and center on selected landmark"
                  data-testid="canopy-zoom-focus"
                  onclick={() => selectedId && focusOnLandmark(selectedId, 2.6)}
                >
                  Focus
                </button>
              {:else if activeEdge}
                <button
                  type="button"
                  class="z-pill z-focus"
                  title="Zoom and center on this arrow"
                  onclick={() => activeEdge && focusOnEdge(activeEdge)}
                >
                  Focus
                </button>
              {/if}
              {#if !isFullscreen}
                <button
                  type="button"
                  class="z-pill z-wheel"
                  class:on={wheelZoomLocked}
                  title={wheelZoomLocked ? 'Disable direct mouse-wheel zoom' : 'Enable direct mouse-wheel zoom without Ctrl'}
                  aria-pressed={wheelZoomLocked}
                  data-testid="canopy-wheel-toggle"
                  onclick={() => (wheelZoomLocked = !wheelZoomLocked)}
                >
                  Scroll
                </button>
              {/if}
              {#if isZoomedOrPanned}
                <button
                  type="button"
                  class="z-pill"
                  title="Reset view (0)"
                  data-testid="canopy-zoom-reset"
                  onclick={() => resetCamera(true)}
                >
                  Reset
                </button>
              {/if}
            </div>

            {#if isFullscreen}
              <button
                type="button"
                class="fs-toggle-btn"
                class:on={showFsControls}
                title={showFsControls ? 'Hide bottom filters' : 'Show bottom filters'}
                aria-pressed={showFsControls}
                onclick={() => (showFsControls = !showFsControls)}
              >
                Filters
              </button>
              <button
                type="button"
                class="fs-toggle-btn"
                class:on={showFsSidebar}
                title={showFsSidebar ? 'Hide inspector sidebar' : 'Show inspector sidebar'}
                aria-pressed={showFsSidebar}
                onclick={() => (showFsSidebar = !showFsSidebar)}
              >
                Info
              </button>
            {/if}

            <button
              type="button"
              class="fs-btn"
              class:on={isFullscreen}
              title={isFullscreen ? 'Exit fullscreen (F or Esc)' : 'Fullscreen map (F)'}
              aria-label={isFullscreen ? 'Exit fullscreen' : 'Enter fullscreen'}
              aria-pressed={isFullscreen}
              data-testid="canopy-fullscreen-btn"
              onclick={toggleFullscreen}
            >
              {#if isFullscreen}
                <svg viewBox="0 0 16 16" width="13" height="13" aria-hidden="true">
                  <path
                    d="M6 2v4H2M10 2v4h4M6 14v-4H2M10 14v-4h4"
                    fill="none"
                    stroke="currentColor"
                    stroke-width="1.5"
                    stroke-linecap="round"
                    stroke-linejoin="round"
                  />
                </svg>
                <span>Exit</span>
              {:else}
                <svg viewBox="0 0 16 16" width="13" height="13" aria-hidden="true">
                  <path
                    d="M2 6V2h4M14 6V2h-4M2 10v4h4M14 10v4h-4"
                    fill="none"
                    stroke="currentColor"
                    stroke-width="1.5"
                    stroke-linecap="round"
                    stroke-linejoin="round"
                  />
                </svg>
                <span>Fullscreen</span>
              {/if}
            </button>
          </div>
        </div>
      </div>

      <!-- Detail Sidebar (desktop right rail / mobile card below canvas) -->
      {#if !isFullscreen || showFsSidebar}
        <aside class="canopy-side" aria-label="Landmark and arrow details" data-testid="canopy-sidebar">
          {#if showMinimap}
            <div class="minimap-card" data-testid="canopy-minimap" aria-label="Zoom overview mini-map">
              <div class="minimap-head">
                <span class="box-k">Overview · drag to pan</span>
                <span class="minimap-z">{displayZoomPct}%</span>
              </div>
              <canvas
                bind:this={minimapEl}
                class="minimap-canvas"
                style:height={`${Math.max(84, Math.min(165, Math.round((canvasHeight / canvasWidth) * 290)))}px`}
                onpointerdown={onMinimapDown}
                onpointermove={onMinimapMove}
                onpointerup={onMinimapUp}
                onpointercancel={onMinimapUp}
              ></canvas>
            </div>
          {/if}

          {#if pinnedArrowKind && selectedMeta}
            {@const am = ARROW_TYPE_BY_KIND[pinnedArrowKind]}
            <div class="pin-banner" data-color={am.colorToken}>
              <span>Highlighting <strong>{am.symbol} {am.label}</strong></span>
              <button type="button" onclick={() => (pinnedArrowKind = null)}>×</button>
            </div>
          {/if}

      {#if selectedMeta}
        <div class="side-head">
          <div class="side-title-col">
            <div class="pill-row">
              <span class="kind-pill" data-kind={selectedMeta.kind}>{kindLabel(selectedMeta.kind)}</span>
              {#if selectedMeta.tierDef}
                {@const bMeta = TIER_BANDS[selectedMeta.tierDef.band]}
                <span class="band-pill" data-band={selectedMeta.tierDef.band}>{bMeta.badge}</span>
              {/if}
              {#if soundnessAssumptions.has(selectedMeta.id)}
                <span class="assume-pill" data-testid="canopy-assumption-badge">Assumption · chain end</span>
              {/if}
            </div>
            <h3 data-testid="canopy-selected-title">{selectedMeta.name}</h3>
            {#if selectedMeta.subtitle}
              <div class="side-sub">{selectedMeta.subtitle}</div>
            {/if}
            <div class="side-tags">
              {#if selectedMeta.tag}<span class="tag-pill">{selectedMeta.tag}</span>{/if}
              {#if selectedMeta.raw && selectedMeta.raw !== selectedMeta.name}
                <span class="tag-pill mono">{selectedMeta.raw}</span>
              {/if}
            </div>
          </div>
          <div class="head-actions">
            <button
              type="button"
              class="icon-btn"
              title="Zoom in on this landmark"
              aria-label="Zoom in on this landmark"
              onclick={() => selectedId && focusOnLandmark(selectedId, 2.5)}
            >
              ⌖
            </button>
            <button
              type="button"
              class="icon-btn"
              aria-label="Clear selection"
              onclick={() => (selectedId = null)}
            >
              ×
            </button>
          </div>
        </div>

        <p class="side-desc">{selectedMeta.desc}</p>

        {#if soundnessAssumptions.has(selectedMeta.id)}
          <div class="assume-note">
            <strong>Orange halo — unproved assumption:</strong> End of a soundness proof chain. Nothing stronger
            on this map proves {selectedMeta.name} sound, so every checker below it rests on trusting this root.
          </div>
        {/if}

        {#if selectedMeta.tierDef}
          {@const td = selectedMeta.tierDef}
          <div class="side-box">
            <div class="box-k">Busy Horizon ({cfg.shortLabel})</div>
            {#if selectedCredence}
              <div class="cred-row">
                <span>10–50–90%</span>
                <code>{selectedCredence.q10Text} – {selectedCredence.q50Text} – {selectedCredence.q90Text}</code>
              </div>
              <div class="cred-row">
                <span>Verified cliff U*</span>
                <code>≤ {selectedCredence.uText} {cfg.unit}</code>
              </div>
            {:else}
              <div class="cred-row">
                <span>Status</span>
                <code>Inside solved frontier L = {fmtCompact(cfg.L)}</code>
              </div>
            {/if}
            <div class="bounds-mini">
              <div><span class="bk">TM</span><span>{td.tm ? `≤ ${fmtCompact(td.tm)}` : '—'}</span></div>
              <div><span class="bk">Tree</span><span>{td.bt ? `≤ ${fmtCompact(td.bt)}` : '—'}</span></div>
              <div><span class="bk">BLC</span><span>{td.blc ? `≤ ${fmtCompact(td.blc)}` : '—'}</span></div>
            </div>
          </div>

          {#if selectedMeta.stratum}
            <div class="side-box">
              <div class="box-k ok">Unlocks</div>
              <div class="box-v">{selectedMeta.stratum.unlockShort}</div>
              <div class="box-k err" style="margin-top:0.45rem">Still blind to</div>
              <div class="box-v">{selectedMeta.stratum.blindShort}</div>
            </div>
          {/if}
        {:else if selectedMeta.x !== undefined}
          <div class="side-box">
            <div class="box-k">
              {selectedMeta.kind === 'code' || selectedMeta.kind === 'caught'
                ? 'Checked program placement'
                : `Size on ${cfg.shortLabel}`}
            </div>
            <div class="cred-row">
              <span>{selectedMeta.kind === 'hunter' ? 'Verified size' : 'Plotted at'}</span>
              <code>{fmtCompact(selectedMeta.x)} {cfg.unit}</code>
            </div>
            {#if selectedMeta.tier}
              {@const host = catalog.get(selectedMeta.tier)}
              {#if host}
                <div class="cred-row">
                  <span>{selectedMeta.kind === 'code' ? 'Minimal checker' : 'Proof band'}</span>
                  <button type="button" class="inline-jump" onclick={() => selectLandmark(host.id)}>
                    {host.name} →
                  </button>
                </div>
              {/if}
            {/if}
          </div>
        {/if}

        {#if matchedGraphNode}
          <div class="side-box">
            <div class="box-k">Live Graph Audit</div>
            <div class="cred-row">
              <span>Status</span>
              <code class:ok={matchedGraphNode.sound} class:err={!matchedGraphNode.sound}>
                {matchedGraphNode.sound ? 'SOUND' : 'REFUTED'}
              </code>
            </div>
            {#if matchedAnchorNames.length}
              <div class="cred-row">
                <span>Anchors</span>
                <code>{matchedAnchorNames.join(', ')}</code>
              </div>
            {/if}
            {#if kernelHash && matchedGraphNode.label === 'H_FULL'}
              <div class="cred-row">
                <span>Kernel hash</span>
                <code>{kernelHash.slice(0, 12)}</code>
              </div>
            {/if}
          </div>
        {/if}

        <div class="side-sec">
          <div class="box-k">Connects to ({selectedConnections.length}) · hover to light arrow</div>
          {#if selectedConnections.length > 0}
            <div class="conn-list" data-testid="canopy-connections">
              {#each selectedConnections as conn (`${conn.edgeKind}-${conn.otherId}-${conn.direction}`)}
                {@const matchEdge = allEdges.find(
                  e =>
                    e.kind === conn.edgeKind &&
                    ((e.from === selectedId && e.to === conn.otherId) ||
                      (e.to === selectedId && e.from === conn.otherId)),
                )}
                <button
                  type="button"
                  class="conn-item"
                  data-edge={conn.edgeKind}
                  onmouseenter={() => {
                    if (matchEdge) hoveredEdgeKey = edgeKey(matchEdge)
                  }}
                  onmouseleave={() => {
                    if (matchEdge && hoveredEdgeKey === edgeKey(matchEdge)) hoveredEdgeKey = null
                  }}
                  onclick={() => selectLandmark(conn.otherId)}
                >
                  <span class="conn-badge" data-edge={conn.edgeKind}>{conn.badge}</span>
                  <span class="conn-name">{conn.otherName}</span>
                  {#if conn.note}<span class="conn-note">{conn.note}</span>{/if}
                </button>
              {/each}
            </div>
          {:else}
            <p class="empty-hint">Open landmark—no hard edges pinned yet on this model.</p>
          {/if}
        </div>
      {:else if selectedEdgeKey && activeEdge}
        {@const aMeta = ARROW_TYPE_BY_KIND[activeEdge.kind]}
        {@const srcNode = catalog.get(activeEdge.from)}
        {@const dstNode = catalog.get(activeEdge.to)}
        <div class="side-head">
          <div class="side-title-col">
            <span class="kind-pill" data-color={aMeta.colorToken}>{aMeta.symbol} {aMeta.label}</span>
            <h3 data-testid="canopy-selected-title">
              {srcNode?.name ?? activeEdge.from} → {dstNode?.name ?? activeEdge.to}
            </h3>
          </div>
          <div class="head-actions">
            <button
              type="button"
              class="icon-btn"
              title="Zoom to this arrow"
              onclick={() => focusOnEdge(activeEdge)}
            >
              ⌖
            </button>
            <button
              type="button"
              class="icon-btn"
              aria-label="Clear arrow selection"
              onclick={() => (selectedEdgeKey = null)}
            >
              ×
            </button>
          </div>
        </div>
        {#if activeEdge.note || activeEdge.source === 'graph'}
          <div class="side-box">
            <div class="box-k">
              Evidence / witness
              {#if activeEdge.source === 'graph'}
                <span class="src-tag">graph-data.json</span>
              {/if}
            </div>
            {#if activeEdge.note}<div class="box-v">{activeEdge.note}</div>{/if}
          </div>
        {/if}
        <p class="side-desc">{aMeta.desc}</p>
        <div class="side-sec">
          <div class="box-k">Jump to endpoints</div>
          <div class="conn-list">
            {#if srcNode}
              <button type="button" class="conn-item" onclick={() => selectLandmark(srcNode.id)}>
                <span class="conn-badge" data-edge={activeEdge.kind}>From</span>
                <span class="conn-name">{srcNode.name}</span>
              </button>
            {/if}
            {#if dstNode}
              <button type="button" class="conn-item" onclick={() => selectLandmark(dstNode.id)}>
                <span class="conn-badge" data-edge={activeEdge.kind}>To</span>
                <span class="conn-name">{dstNode.name}</span>
              </button>
            {/if}
          </div>
        </div>
      {:else if pinnedArrowKind}
        {@const am = ARROW_TYPE_BY_KIND[pinnedArrowKind]}
        <div class="side-head">
          <div class="side-title-col">
            <span class="kind-pill" data-color={am.colorToken}>Arrow filter · {am.symbol}</span>
            <h3 data-testid="canopy-selected-title">{am.label}</h3>
          </div>
          <button
            type="button"
            class="icon-btn"
            aria-label="Clear arrow highlight"
            onclick={() => (pinnedArrowKind = null)}
          >
            ×
          </button>
        </div>
        <p class="side-desc">{am.desc}</p>
        <div class="side-sec">
          <div class="box-k">All {pinnedArrowEdges.length} relations · hover to spotlight</div>
          <div class="conn-list" data-testid="canopy-arrow-list">
            {#each pinnedArrowEdges as e (edgeKey(e))}
              {@const fn = catalog.get(e.from)}
              {@const tn = catalog.get(e.to)}
              {#if fn && tn}
                <button
                  type="button"
                  class="conn-item"
                  data-edge={e.kind}
                  onmouseenter={() => (hoveredEdgeKey = edgeKey(e))}
                  onmouseleave={() => {
                    if (hoveredEdgeKey === edgeKey(e)) hoveredEdgeKey = null
                  }}
                  onclick={() => selectEdgeFromList(e)}
                >
                  <span class="conn-name">{fn.name}</span>
                  <span class="conn-badge" data-edge={e.kind}>{am.symbol}</span>
                  <span class="conn-name">{tn.name}</span>
                  {#if e.note}<span class="conn-note">{e.note}</span>{/if}
                </button>
              {/if}
            {/each}
          </div>
        </div>
      {:else}
        <div class="side-empty">
          <div class="box-k">Inspect any landmark or arrow</div>
          <p class="side-desc">
            Click any dot or arrow on the map—or click an arrow type below to spotlight all relations of that
            kind across the canopy.
          </p>

          <div class="box-k" style="margin-top:0.55rem">Good starting points</div>
          <div class="jump-grid">
            {#each QUICK_JUMP_IDS as jid (jid)}
              {@const item = catalog.get(jid)}
              {#if item}
                <button
                  type="button"
                  class="jump-chip"
                  data-testid={`canopy-jump-${jid}`}
                  onclick={() => selectLandmark(jid)}
                >
                  {item.name}
                </button>
              {/if}
            {/each}
          </div>

          <div class="key-box">
            <div class="box-k">The 3 Disp checker bands (14 runnable layers)</div>
            <div class="band-key-row">
              <span class="band-pill" data-band="core">Rungs 1–4</span>
              <span>Live everyday kernel (<code>core/kernel.disp</code>)</span>
            </div>
            <div class="band-key-row">
              <span class="band-pill" data-band="comp">Rungs 5–8</span>
              <span>Computational extensions (0 extra axioms)</span>
            </div>
            <div class="band-key-row">
              <span class="band-pill" data-band="rel">Rungs 9–14</span>
              <span>Classical &amp; large-cardinal (relative axioms)</span>
            </div>
          </div>

          <div class="key-box">
            <div class="box-k">Shapes on the map</div>
            <div class="key-row"><span class="kshape halo-s"></span><span>Unproved assumption (end of soundness chain)</span></div>
            <div class="key-row"><span class="kshape dot-s ok-bg"></span><span>Disp checker tier (14 runnable layers)</span></div>
            <div class="key-row"><span class="kshape sq-s ok-bg"></span><span>Checked Disp program (red = caught bug)</span></div>
            <div class="key-row"><span class="kshape dot-s teal-bg"></span><span>Sibling proof assistant (Lean 4, Rocq 9…)</span></div>
            <div class="key-row"><span class="kshape dot-s blossom-bg"></span><span>Incomparable branch (∥)</span></div>
            <div class="key-row"><span class="kshape ring-s"></span><span>Open math problem (solid = proved)</span></div>
            <div class="key-row"><span class="kshape dia-s"></span><span>Verified bug-hunter diamond (U*)</span></div>
            <div class="key-row"><span class="kshape dot-s err-bg"></span><span>Refuted checker / Ω counterexample</span></div>
          </div>
        </div>
      {/if}
    </aside>
      {/if}
    </div>

    <!-- All Filter, View, Layer & Arrow Controls Docked Underneath the Map -->
    {#if !isFullscreen || showFsControls}
      <div class="canopy-controls" data-testid="canopy-controls">
        <div class="canopy-bar">
          <div class="bar-grp">
            <span class="kicker">View</span>
            <div class="seg" role="tablist" aria-label="Canopy projection mode">
              <button
                type="button"
                role="tab"
                aria-selected={targetView === 'A'}
                class:on={targetView === 'A'}
                data-testid="canopy-view-empirical"
                onclick={() => setView('A')}
              >
                Empirical Horizon
              </button>
              <button
                type="button"
                role="tab"
                aria-selected={targetView === 'B'}
                class:on={targetView === 'B'}
                data-testid="canopy-view-logical"
                onclick={() => setView('B')}
              >
                Logical Canopy
              </button>
            </div>
          </div>

          <div class="bar-grp">
            <span class="kicker">Model</span>
            <div class="seg" role="group" aria-label="Computation model">
              {#each ['tm', 'bt', 'blc'] as m (m)}
                <button
                  type="button"
                  class:on={modelKey === m}
                  data-testid={`canopy-model-${m}`}
                  onclick={() => (modelKey = m as CredenceModelKey)}
                >
                  {MODEL_CONFIGS[m as CredenceModelKey].shortLabel}
                </button>
              {/each}
            </div>
          </div>

          <label class="bar-grp kicker">
            Detail
            <input
              type="range"
              min="0"
              max="100"
              step="1"
              aria-label="Landmark detail and clutter threshold"
              data-testid="canopy-detail-slider"
              bind:value={detail}
            />
            <span class="val">{detail}</span>
          </label>

          <div class="bar-grp">
            <span class="kicker">Prior</span>
            <div class="seg" role="group" aria-label="Early-takeoff prior weight">
              <button type="button" class:on={earlyW === 0.2} onclick={() => (earlyW = 0.2)}>Golf</button>
              <button type="button" class:on={earlyW === 0.5} onclick={() => (earlyW = 0.5)}>Balanced</button>
              <button type="button" class:on={earlyW === 0.8} onclick={() => (earlyW = 0.8)}>Early</button>
            </div>
          </div>

          <label class="bar-grp kicker">
            Stalled
            <input
              type="range"
              min="0"
              max="8"
              step="1"
              aria-label="Failed golf attempts since record"
              class="short-range"
              bind:value={stalledK}
            />
            <span class="val">{stalledK}</span>
          </label>
        </div>

        <div class="canopy-chips">
          <span class="kicker chip-kicker">Layers</span>
          <button type="button" class="lchip" class:on={layers.code} onclick={() => (layers.code = !layers.code)}>
            <i class="sw sw-sq sw-ok"></i>Disp programs
          </button>
          <button type="button" class="lchip" class:on={layers.provers} onclick={() => (layers.provers = !layers.provers)}>
            <i class="sw sw-teal"></i>Provers
          </button>
          <button type="button" class="lchip" class:on={layers.incomp} onclick={() => (layers.incomp = !layers.incomp)}>
            <i class="sw sw-blossom"></i>Incomparables
          </button>
          <button type="button" class="lchip" class:on={layers.math} onclick={() => (layers.math = !layers.math)}>
            <i class="sw sw-warn"></i>Math &amp; open
          </button>
          <button type="button" class="lchip" class:on={layers.hunters} onclick={() => (layers.hunters = !layers.hunters)}>
            <i class="sw sw-dia sw-iris"></i>Bug-hunters &amp; refuted
          </button>
          <button type="button" class="lchip" class:on={layers.arrows} onclick={() => (layers.arrows = !layers.arrows)}>
            <i class="sw sw-muted"></i>Arrows
          </button>
          <span class="density-pill" data-testid="canopy-density-stat">
            {labeledCount} / {totalCount} labeled
          </span>
        </div>

        <div class="canopy-arrows" role="group" aria-label="Highlight arrows by relation type" data-testid="canopy-arrow-bar">
          <span class="kicker chip-kicker">Arrows</span>
          {#each ARROW_TYPES as at (at.kind)}
            <button
              type="button"
              class="achip"
              class:pinned={pinnedArrowKind === at.kind}
              class:lit={activeArrowKind === at.kind}
              data-color={at.colorToken}
              data-testid={`canopy-arrow-${at.kind}`}
              title={at.desc}
              onmouseenter={() => (hoveredArrowKind = at.kind)}
              onmouseleave={() => {
                if (hoveredArrowKind === at.kind) hoveredArrowKind = null
              }}
              onclick={() => toggleArrowKind(at.kind)}
            >
              <svg class="aswatch" viewBox="0 0 24 10" width="22" height="10" aria-hidden="true">
                {#if at.strokeStyle === 'double'}
                  <line x1="1" y1="3.4" x2="23" y2="3.4" stroke="currentColor" stroke-width="1.35" />
                  <line x1="1" y1="6.8" x2="23" y2="6.8" stroke="currentColor" stroke-width="1.35" />
                {:else if at.strokeStyle === 'short-dash'}
                  <line x1="1" y1="5" x2="23" y2="5" stroke="currentColor" stroke-width="1.6" stroke-dasharray="3.2 2.4" />
                {:else}
                  <line
                    x1="1"
                    y1="5"
                    x2="18.5"
                    y2="5"
                    stroke="currentColor"
                    stroke-width="1.6"
                    stroke-dasharray={at.strokeStyle === 'dot-arrow'
                      ? '2 2.4'
                      : at.strokeStyle === 'long-dash-arrow'
                        ? '5 2.4'
                        : at.strokeStyle === 'err-dash-arrow'
                          ? '3.6 2'
                          : undefined}
                  />
                  <polygon points="23.5,5 17.5,2 17.5,8" fill="currentColor" />
                {/if}
              </svg>
              <span class="achip-lbl">{at.shortLabel}</span>
              <span class="achip-cnt">{arrowCounts[at.kind]}</span>
            </button>
          {/each}
          {#if pinnedArrowKind}
            <button
              type="button"
              class="aclear"
              data-testid="canopy-arrow-clear"
              onclick={() => (pinnedArrowKind = null)}
            >
              Clear ×
            </button>
          {/if}
        </div>
      </div>
    {/if}
  </div>
</div>

<style>
  .canopy-wrap {
    display: flex;
    flex-direction: column;
    gap: 0.6rem;
    min-width: 0;
  }

  /* Compact intro bar + collapsible full reading guide */
  .canopy-intro {
    display: flex;
    flex-direction: column;
    gap: 0.25rem;
    min-width: 0;
  }
  .canopy-summary {
    margin: 0;
    font-size: 0.86rem;
    line-height: 1.45;
    color: var(--fg-muted);
  }
  .canopy-summary strong {
    color: var(--fg);
    font-weight: 600;
  }
  .canopy-summary code,
  .canopy-lede code {
    font-family: var(--font-mono);
    font-size: 0.82em;
    color: var(--fg);
    background: var(--bg-code);
    border: 1px solid var(--border);
    padding: 0.05rem 0.3rem;
    border-radius: 4px;
  }
  .canopy-guide summary {
    cursor: pointer;
    font-size: 0.8rem;
    font-weight: 500;
    color: var(--accent);
    user-select: none;
    list-style: none;
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
  }
  .canopy-guide summary::-webkit-details-marker {
    display: none;
  }
  .canopy-guide summary::before {
    content: '▸';
    font-size: 0.72em;
    transition: transform 0.14s ease;
  }
  .canopy-guide[open] > summary::before {
    transform: rotate(90deg);
  }
  .canopy-guide summary:hover {
    text-decoration: underline;
  }
  .canopy-lede {
    color: var(--fg-muted);
    max-width: 66rem;
    font-size: 0.86rem;
    line-height: 1.5;
    margin-top: 0.45rem;
    padding: 0.65rem 0.85rem;
    border: 1px solid var(--border);
    border-radius: 8px;
    background: var(--bg-elev);
  }
  .canopy-lede p {
    margin: 0 0 0.5rem;
  }
  .canopy-lede p:last-child {
    margin-bottom: 0;
  }
  .canopy-lede strong {
    color: var(--fg);
    font-weight: 600;
  }
  .canopy-lede .lede-note {
    font-size: 0.82rem;
  }

  /* Fullscreenable Workspace Container */
  .canopy-workspace {
    display: flex;
    flex-direction: column;
    gap: 0.55rem;
    min-width: 0;
  }
  .canopy-workspace:fullscreen,
  .canopy-workspace.is-pseudo-fs {
    position: fixed;
    inset: 0;
    z-index: 1000;
    width: 100vw;
    height: 100vh;
    background: var(--bg);
    padding: 0.7rem;
    box-sizing: border-box;
    overflow: hidden;
    gap: 0.5rem;
  }
  .canopy-workspace:fullscreen {
    position: relative;
    inset: auto;
    z-index: auto;
  }
  .canopy-workspace.is-fullscreen .canopy-grid {
    flex: 1;
    min-height: 0;
    align-items: stretch;
  }
  .canopy-workspace.is-fullscreen .canopy-grid.fs-no-side {
    grid-template-columns: minmax(0, 1fr);
  }
  .canopy-workspace.is-fullscreen .canopy-stage {
    height: 100%;
    min-height: 0;
  }
  .canopy-workspace.is-fullscreen .canvas-viewport {
    flex: 1;
    min-height: 0;
  }
  .canopy-workspace.is-fullscreen .canopy-side {
    max-height: none;
    height: 100%;
    min-height: 0;
    overflow-y: auto;
  }

  /* Controls Tray Docked Underneath */
  .canopy-controls {
    display: flex;
    flex-direction: column;
    gap: 0.45rem;
    min-width: 0;
  }
  .canopy-bar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.35rem 0.55rem;
    padding: 0.44rem 0.62rem;
    border: 1px solid var(--border);
    border-radius: 10px;
    background: var(--bg-elev);
  }
  .bar-grp {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    min-width: 0;
  }
  .kicker {
    font-family: var(--font-mono);
    font-size: 0.65rem;
    letter-spacing: 0.04em;
    text-transform: uppercase;
    color: var(--fg-faint);
  }
  .chip-kicker {
    margin-right: 0.15rem;
  }
  .val {
    color: var(--fg);
    font-weight: 600;
    min-width: 1.2rem;
    display: inline-block;
  }
  .seg {
    display: inline-flex;
    border: 1px solid var(--border);
    border-radius: 7px;
    overflow: hidden;
    background: var(--bg-panel);
  }
  .seg button {
    border: none;
    border-right: 1px solid var(--border);
    background: transparent;
    color: var(--fg-muted);
    padding: 0.23rem 0.44rem;
    font-size: 0.69rem;
    font-family: var(--font-mono);
    cursor: pointer;
    white-space: nowrap;
    transition: background 0.14s, color 0.14s;
  }
  .seg button:last-child {
    border-right: none;
  }
  .seg button.on {
    background: var(--accent);
    color: #fff;
    font-weight: 600;
  }
  :global(:root[data-theme='dark']) .seg button.on {
    color: #11160f;
  }
  .seg button:hover:not(.on) {
    background: var(--bg-panel-hover);
    color: var(--fg);
  }
  input[type='range'] {
    width: 54px;
    accent-color: var(--accent);
    cursor: pointer;
    vertical-align: middle;
  }
  input[type='range'].short-range {
    width: 38px;
  }

  /* Layer filter chips */
  .canopy-chips,
  .canopy-arrows {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.3rem 0.4rem;
    padding: 0.38rem 0.62rem;
    border: 1px solid var(--border);
    border-radius: 9px;
    background: var(--bg-elev);
  }
  .lchip {
    border: 1px solid var(--border);
    border-radius: 999px;
    background: var(--bg-panel);
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.7rem;
    padding: 0.18rem 0.54rem;
    display: inline-flex;
    align-items: center;
    gap: 0.34rem;
    cursor: pointer;
    transition: border-color 0.14s, background 0.14s, color 0.14s;
  }
  .lchip.on {
    border-color: var(--accent);
    background: var(--bg-code);
    color: var(--fg);
    font-weight: 600;
  }
  .lchip:hover {
    color: var(--fg);
  }
  .sw {
    width: 6.5px;
    height: 6.5px;
    border-radius: 50%;
    display: inline-block;
  }
  .sw-sq { border-radius: 1.5px; }
  .sw-dia { border-radius: 0; transform: rotate(45deg); width: 6px; height: 6px; }
  .sw-ok { background: var(--ok); }
  .sw-teal { background: var(--hl-number); }
  .sw-blossom { background: var(--blossom); }
  .sw-warn { background: var(--warn); }
  .sw-iris { background: var(--hl-kw); }
  .sw-muted { background: var(--fg-faint); }

  .density-pill {
    margin-left: auto;
    font-family: var(--font-mono);
    font-size: 0.68rem;
    color: var(--fg-muted);
    background: var(--bg-code);
    border: 1px solid var(--border);
    padding: 0.14rem 0.45rem;
    border-radius: 5px;
  }

  /* Interactive Arrow Highlight Chips */
  .achip {
    border: 1px solid var(--border);
    border-radius: 999px;
    background: var(--bg-panel);
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.69rem;
    padding: 0.17rem 0.48rem;
    display: inline-flex;
    align-items: center;
    gap: 0.32rem;
    cursor: pointer;
    transition: border-color 0.14s, background 0.14s, color 0.14s, transform 0.1s;
  }
  .achip:hover,
  .achip.lit {
    color: var(--fg);
    background: var(--bg-code);
    border-color: var(--arrow-c, var(--accent));
  }
  .achip.pinned {
    color: var(--fg);
    font-weight: 600;
    background: color-mix(in oklab, var(--arrow-c, var(--accent)) 14%, var(--bg-panel));
    border-color: var(--arrow-c, var(--accent));
  }
  .achip[data-color='teal'] { --arrow-c: var(--hl-number); }
  .achip[data-color='ok'] { --arrow-c: var(--ok); }
  .achip[data-color='blossom'] { --arrow-c: var(--blossom); }
  .achip[data-color='warn'] { --arrow-c: var(--warn); }
  .achip[data-color='iris'] { --arrow-c: var(--hl-kw); }
  .achip[data-color='err'] { --arrow-c: var(--err); }
  .aswatch {
    color: var(--arrow-c, var(--fg-muted));
    flex: none;
    overflow: visible;
  }
  .achip-cnt {
    font-size: 0.63rem;
    color: var(--fg-faint);
  }
  .aclear {
    border: 1px solid var(--border);
    border-radius: 999px;
    background: var(--bg-code);
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.67rem;
    padding: 0.15rem 0.45rem;
    cursor: pointer;
    margin-left: auto;
  }
  .aclear:hover {
    color: var(--fg);
    border-color: var(--accent);
  }

  /* Main two-column desktop / stacked mobile split */
  .canopy-grid {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 346px;
    gap: 0.75rem;
    align-items: start;
    min-width: 0;
  }
  @media (max-width: 920px) {
    .canopy-grid {
      grid-template-columns: minmax(0, 1fr);
    }
  }

  .canopy-stage {
    display: flex;
    flex-direction: column;
    border: 1px solid var(--border);
    border-radius: 11px;
    background: var(--bg-elev);
    overflow: hidden;
    min-width: 0;
  }
  .canvas-viewport {
    position: relative;
    width: 100%;
    min-width: 0;
    overflow: hidden;
  }
  canvas {
    display: block;
    width: 100%;
    cursor: crosshair;
  }
  canvas.can-pan {
    cursor: grab;
  }
  canvas.is-panning {
    cursor: grabbing;
  }
  canvas.is-pointer {
    cursor: pointer;
  }
  canvas:focus-visible {
    outline: 2px solid var(--accent);
    outline-offset: -2px;
  }

  /* Docked Info + Zoom & Fullscreen Footer Underneath Canvas (Zero Overlays) */
  .stage-bar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.38rem 0.65rem;
    padding: 0.42rem 0.6rem;
    border-top: 1px solid var(--border);
    background: var(--bg-elev);
    min-height: 36px;
  }
  .stage-info {
    flex: 1 1 260px;
    min-width: 0;
    display: flex;
    align-items: center;
  }
  .mode-readout {
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.18rem 0.6rem;
    min-width: 0;
    font-family: var(--font-mono);
  }
  .mode-tag {
    font-size: 0.68rem;
    font-weight: 600;
    color: var(--fg);
    white-space: nowrap;
  }
  .mode-hint {
    font-size: 0.63rem;
    color: var(--fg-faint);
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .hover-readout {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.34rem;
    min-width: 0;
    font-family: var(--font-mono);
    font-size: 0.68rem;
  }
  .hover-name {
    color: var(--fg);
    font-weight: 600;
  }
  .hover-sub {
    color: var(--fg-muted);
    font-size: 0.65rem;
  }
  .edge-readout {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.28rem;
    padding: 0.12rem 0.45rem;
    border: 1px solid var(--toast-c, var(--border));
    border-radius: 6px;
    background: color-mix(in oklab, var(--toast-c, var(--accent)) 10%, var(--bg-code));
    font-family: var(--font-mono);
    font-size: 0.67rem;
  }
  .edge-readout[data-color='teal'] { --toast-c: var(--hl-number); }
  .edge-readout[data-color='ok'] { --toast-c: var(--ok); }
  .edge-readout[data-color='blossom'] { --toast-c: var(--blossom); }
  .edge-readout[data-color='warn'] { --toast-c: var(--warn); }
  .edge-readout[data-color='iris'] { --toast-c: var(--hl-kw); }
  .edge-readout[data-color='err'] { --toast-c: var(--err); }
  .edge-readout-kind {
    color: var(--toast-c, var(--accent));
    font-weight: 700;
  }
  .edge-readout-pair {
    color: var(--fg);
    font-weight: 600;
  }
  .edge-readout-note {
    color: var(--fg-muted);
  }

  .stage-controls {
    display: inline-flex;
    align-items: center;
    gap: 0.36rem;
    flex-wrap: wrap;
    margin-left: auto;
  }
  .zoom-bar {
    display: inline-flex;
    align-items: center;
    gap: 2px;
    padding: 2px 4px;
    border: 1px solid var(--border);
    border-radius: 7px;
    background: var(--bg-panel);
    font-family: var(--font-mono);
    font-size: 0.68rem;
  }
  .zoom-bar button {
    border: none;
    background: transparent;
    color: var(--fg-muted);
    padding: 0.15rem 0.36rem;
    border-radius: 4px;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    cursor: pointer;
    transition: background 0.14s, color 0.14s;
  }
  .zoom-bar button:hover {
    background: var(--bg-panel-hover);
    color: var(--fg);
  }
  .zoom-bar button.z-pill {
    font-size: 0.64rem;
    border-left: 1px solid var(--border);
    border-radius: 3px;
    padding: 0.15rem 0.4rem;
  }
  .zoom-bar button.z-pill.on {
    background: var(--accent);
    color: #fff;
    font-weight: 600;
  }
  :global(:root[data-theme='dark']) .zoom-bar button.z-pill.on {
    color: #11160f;
  }
  .zoom-val {
    color: var(--fg);
    padding: 0 0.22rem;
    font-size: 0.66rem;
    min-width: 2.35rem;
    text-align: center;
    font-variant-numeric: tabular-nums;
  }

  .fs-btn,
  .fs-toggle-btn {
    display: inline-flex;
    align-items: center;
    gap: 0.32rem;
    padding: 0.22rem 0.5rem;
    border: 1px solid var(--border);
    border-radius: 7px;
    background: var(--bg-panel);
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.66rem;
    cursor: pointer;
    white-space: nowrap;
    transition: border-color 0.14s, background 0.14s, color 0.14s;
  }
  .fs-btn:hover,
  .fs-toggle-btn:hover {
    color: var(--fg);
    background: var(--bg-panel-hover);
    border-color: var(--accent);
  }
  .fs-btn.on,
  .fs-toggle-btn.on {
    color: var(--fg);
    border-color: var(--accent);
    background: var(--bg-code);
    font-weight: 600;
  }

  /* Docked Zoom Overview Mini-Map Card (in Sidebar, Never Overlayed) */
  .minimap-card {
    display: flex;
    flex-direction: column;
    gap: 0.3rem;
    padding: 0.45rem;
    border: 1px solid var(--border);
    border-radius: 8px;
    background: var(--bg-code);
  }
  .minimap-head {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem;
  }
  .minimap-z {
    font-family: var(--font-mono);
    font-size: 0.63rem;
    color: var(--fg-muted);
    font-variant-numeric: tabular-nums;
  }
  .minimap-canvas {
    display: block;
    width: 100%;
    border-radius: 5px;
    border: 1px solid var(--border);
    cursor: move;
    touch-action: none;
  }

  /* Detail Sidebar */
  .canopy-side {
    border: 1px solid var(--border);
    border-radius: 11px;
    background: var(--bg-elev);
    padding: 0.85rem;
    display: flex;
    flex-direction: column;
    gap: 0.62rem;
    min-width: 0;
  }
  @media (min-width: 921px) {
    .canopy-side {
      max-height: 576px;
      overflow-y: auto;
    }
  }
  .pin-banner {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem;
    padding: 0.3rem 0.5rem;
    border-radius: 6px;
    border: 1px solid var(--ban-c, var(--accent));
    background: color-mix(in oklab, var(--ban-c, var(--accent)) 12%, var(--bg-code));
    font-family: var(--font-mono);
    font-size: 0.68rem;
    color: var(--fg);
  }
  .pin-banner[data-color='teal'] { --ban-c: var(--hl-number); }
  .pin-banner[data-color='ok'] { --ban-c: var(--ok); }
  .pin-banner[data-color='blossom'] { --ban-c: var(--blossom); }
  .pin-banner[data-color='warn'] { --ban-c: var(--warn); }
  .pin-banner[data-color='iris'] { --ban-c: var(--hl-kw); }
  .pin-banner[data-color='err'] { --ban-c: var(--err); }
  .pin-banner button {
    border: none;
    background: transparent;
    color: var(--fg-muted);
    cursor: pointer;
    font-size: 0.9rem;
    line-height: 1;
    padding: 0 0.15rem;
  }
  .pin-banner button:hover { color: var(--fg); }

  .side-head {
    display: flex;
    align-items: flex-start;
    justify-content: space-between;
    gap: 0.45rem;
  }
  .side-title-col {
    display: flex;
    flex-direction: column;
    gap: 0.24rem;
    min-width: 0;
  }
  .pill-row {
    display: flex;
    flex-wrap: wrap;
    gap: 0.28rem;
  }
  .side-title-col h3 {
    margin: 0;
    font-family: var(--font-display);
    font-size: 1.12rem;
    font-weight: 600;
    line-height: 1.2;
    color: var(--fg);
  }
  .side-sub {
    font-size: 0.72rem;
    color: var(--fg-faint);
    line-height: 1.35;
  }
  .kind-pill,
  .band-pill {
    font-family: var(--font-mono);
    font-size: 0.62rem;
    text-transform: uppercase;
    letter-spacing: 0.035em;
    padding: 0.08rem 0.38rem;
    border-radius: 4px;
    background: var(--bg-code);
    color: var(--accent);
    border: 1px solid var(--border);
    white-space: nowrap;
  }
  .band-pill[data-band='core'] {
    color: var(--ok);
    border-color: color-mix(in oklab, var(--ok) 45%, var(--border));
  }
  .band-pill[data-band='comp'] {
    color: var(--hl-number);
    border-color: color-mix(in oklab, var(--hl-number) 45%, var(--border));
  }
  .band-pill[data-band='rel'] {
    color: var(--hl-kw);
    border-color: color-mix(in oklab, var(--hl-kw) 45%, var(--border));
  }
  .assume-pill {
    font-family: var(--font-mono);
    font-size: 0.62rem;
    text-transform: uppercase;
    letter-spacing: 0.035em;
    padding: 0.08rem 0.38rem;
    border-radius: 4px;
    color: #c86414;
    background: color-mix(in oklab, #e07a24 14%, var(--bg-code));
    border: 1px solid color-mix(in oklab, #e07a24 55%, var(--border));
    white-space: nowrap;
  }
  :global(:root[data-theme='dark']) .assume-pill {
    color: #f59b42;
    background: color-mix(in oklab, #f59b42 15%, var(--bg-code));
    border-color: color-mix(in oklab, #f59b42 55%, var(--border));
  }
  .assume-note {
    font-size: 0.74rem;
    line-height: 1.42;
    color: var(--fg);
    padding: 0.45rem 0.58rem;
    border-radius: 7px;
    border: 1px solid color-mix(in oklab, #e07a24 50%, var(--border));
    background: color-mix(in oklab, #e07a24 10%, var(--bg-code));
  }
  :global(:root[data-theme='dark']) .assume-note {
    border-color: color-mix(in oklab, #f59b42 45%, var(--border));
    background: color-mix(in oklab, #f59b42 11%, var(--bg-code));
  }
  .src-tag {
    margin-left: 0.35rem;
    font-size: 0.58rem;
    text-transform: none;
    letter-spacing: 0;
    color: var(--ok);
    background: color-mix(in oklab, var(--ok) 12%, var(--bg-panel));
    border: 1px solid color-mix(in oklab, var(--ok) 40%, var(--border));
    padding: 0.03rem 0.3rem;
    border-radius: 4px;
  }
  .kind-pill[data-kind='refuted'],
  .kind-pill[data-kind='loop'],
  .kind-pill[data-kind='caught'],
  .kind-pill[data-color='err'] {
    color: var(--err);
  }
  .kind-pill[data-kind='hunter'],
  .kind-pill[data-color='iris'] {
    color: var(--hl-kw);
  }
  .kind-pill[data-kind='math'],
  .kind-pill[data-kind='open'],
  .kind-pill[data-color='warn'] {
    color: var(--warn);
  }
  .kind-pill[data-kind='prover'],
  .kind-pill[data-color='teal'] {
    color: var(--hl-number);
  }
  .kind-pill[data-color='blossom'] {
    color: var(--blossom);
  }
  .side-tags {
    display: flex;
    flex-wrap: wrap;
    gap: 0.28rem;
  }
  .tag-pill {
    font-size: 0.66rem;
    color: var(--fg-muted);
    background: var(--bg-code);
    border: 1px solid var(--border);
    padding: 0.06rem 0.35rem;
    border-radius: 4px;
  }
  .head-actions {
    display: inline-flex;
    gap: 0.25rem;
    flex: none;
  }
  .icon-btn {
    border: 1px solid var(--border);
    background: var(--bg-panel);
    color: var(--fg-muted);
    border-radius: 6px;
    width: 24px;
    height: 24px;
    line-height: 1;
    font-size: 0.92rem;
    cursor: pointer;
    flex: none;
    display: inline-flex;
    align-items: center;
    justify-content: center;
  }
  .icon-btn:hover {
    color: var(--fg);
    background: var(--bg-panel-hover);
    border-color: var(--accent);
  }
  .side-desc {
    margin: 0;
    font-size: 0.79rem;
    line-height: 1.48;
    color: var(--fg-muted);
  }

  .side-box {
    background: var(--bg-code);
    border: 1px solid var(--border);
    border-radius: 8px;
    padding: 0.52rem 0.62rem;
    display: flex;
    flex-direction: column;
    gap: 0.24rem;
  }
  .box-k {
    font-family: var(--font-mono);
    font-size: 0.64rem;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
    font-weight: 600;
  }
  .box-k.ok { color: var(--ok); }
  .box-k.err { color: var(--err); }
  .box-v {
    font-size: 0.76rem;
    line-height: 1.4;
    color: var(--fg);
  }
  .cred-row {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.5rem;
    font-size: 0.74rem;
    color: var(--fg-muted);
  }
  .cred-row code {
    font-family: var(--font-mono);
    font-size: 0.71rem;
    color: var(--fg);
  }
  .cred-row code.ok { color: var(--ok); font-weight: 600; }
  .cred-row code.err { color: var(--err); font-weight: 600; }

  .bounds-mini {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.35rem;
    margin-top: 0.28rem;
    padding-top: 0.32rem;
    border-top: 1px solid var(--border);
    font-family: var(--font-mono);
    font-size: 0.69rem;
    color: var(--fg);
  }
  .bounds-mini > div {
    display: flex;
    flex-direction: column;
    gap: 1px;
  }
  .bk {
    font-size: 0.61rem;
    color: var(--fg-faint);
  }

  .inline-jump {
    border: none;
    background: none;
    padding: 0;
    color: var(--accent);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    font-weight: 600;
    cursor: pointer;
  }
  .inline-jump:hover {
    text-decoration: underline;
  }

  /* Connections list */
  .side-sec {
    display: flex;
    flex-direction: column;
    gap: 0.34rem;
  }
  .conn-list {
    display: flex;
    flex-direction: column;
    gap: 0.28rem;
  }
  .conn-item {
    border: 1px solid var(--border);
    border-radius: 7px;
    background: var(--bg-panel);
    padding: 0.34rem 0.48rem;
    text-align: left;
    cursor: pointer;
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.22rem 0.42rem;
    transition: border-color 0.14s, background 0.14s;
  }
  .conn-item:hover {
    border-color: var(--accent);
    background: var(--bg-panel-hover);
  }
  .conn-badge {
    font-family: var(--font-mono);
    font-size: 0.64rem;
    font-weight: 600;
    color: var(--ok);
    white-space: nowrap;
  }
  .conn-badge[data-edge='proves_sound'] { color: var(--hl-number); }
  .conn-badge[data-edge='equiv'] { color: var(--hl-number); }
  .conn-badge[data-edge='incomp'] { color: var(--blossom); }
  .conn-badge[data-edge='certifies'] { color: var(--warn); }
  .conn-badge[data-edge='blocks'] { color: var(--hl-kw); }
  .conn-badge[data-edge='refutes'] { color: var(--err); }
  .conn-name {
    font-family: var(--font-mono);
    font-size: 0.73rem;
    font-weight: 600;
    color: var(--fg);
  }
  .conn-note {
    width: 100%;
    font-size: 0.68rem;
    color: var(--fg-faint);
  }
  .empty-hint {
    margin: 0;
    font-size: 0.74rem;
    color: var(--fg-faint);
  }

  /* Sidebar empty state */
  .side-empty {
    display: flex;
    flex-direction: column;
    gap: 0.38rem;
  }
  .jump-grid {
    display: flex;
    flex-wrap: wrap;
    gap: 0.3rem;
  }
  .jump-chip {
    border: 1px solid var(--border);
    border-radius: 6px;
    background: var(--bg-code);
    color: var(--fg);
    font-family: var(--font-mono);
    font-size: 0.69rem;
    padding: 0.22rem 0.46rem;
    cursor: pointer;
    transition: border-color 0.14s, background 0.14s;
  }
  .jump-chip:hover {
    border-color: var(--accent);
    background: var(--bg-panel-hover);
  }
  .key-box {
    margin-top: 0.45rem;
    padding-top: 0.48rem;
    border-top: 1px solid var(--border);
    display: flex;
    flex-direction: column;
    gap: 0.26rem;
  }
  .band-key-row {
    display: flex;
    align-items: center;
    gap: 0.4rem;
    font-size: 0.71rem;
    color: var(--fg-muted);
  }
  .band-key-row code {
    font-family: var(--font-mono);
    font-size: 0.67rem;
    color: var(--fg);
  }
  .key-row {
    display: flex;
    align-items: center;
    gap: 0.45rem;
    font-size: 0.71rem;
    color: var(--fg-muted);
  }
  .kshape {
    width: 8px;
    height: 8px;
    flex: none;
    display: inline-block;
  }
  .dot-s { border-radius: 50%; }
  .halo-s {
    border-radius: 50%;
    background: #e07a24;
    box-shadow: 0 0 0 2.2px rgba(224, 122, 36, 0.32), 0 0 5px rgba(224, 122, 36, 0.65);
  }
  :global(:root[data-theme='dark']) .halo-s {
    background: #f59b42;
    box-shadow: 0 0 0 2.2px rgba(245, 155, 66, 0.34), 0 0 6px rgba(245, 155, 66, 0.72);
  }
  .sq-s { border-radius: 1.5px; }
  .dia-s { background: var(--hl-kw); transform: rotate(45deg); width: 7px; height: 7px; }
  .ring-s { border-radius: 50%; border: 1.8px solid var(--warn); background: transparent; }
  .ok-bg { background: var(--ok); }
  .teal-bg { background: var(--hl-number); }
  .blossom-bg { background: var(--blossom); }
  .err-bg { background: var(--err); }

  /* Mobile ergonomics */
  @media (max-width: 600px) {
    .canopy-bar {
      padding: 0.45rem 0.52rem;
      gap: 0.4rem 0.5rem;
    }
    .seg button {
      padding: 0.26rem 0.44rem;
      font-size: 0.67rem;
    }
    .canopy-chips,
    .canopy-arrows {
      padding: 0.36rem 0.5rem;
    }
    .density-pill {
      margin-left: 0;
    }
    .stage-bar {
      padding: 0.38rem 0.48rem;
    }
    .mode-hint {
      display: none;
    }
    .zoom-bar {
      padding: 1px 3px;
    }
    .zoom-bar .z-wheel,
    .zoom-bar .z-focus {
      display: none;
    }
    .fs-btn span {
      display: none;
    }
  }
</style>
