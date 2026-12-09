<script lang="ts">
  import { onMount } from 'svelte'
  import { Tween, prefersReducedMotion } from 'svelte/motion'
  import { cubicOut } from 'svelte/easing'
  import { theme } from '$lib/theme.svelte'
  import { fmtCompact, type CredenceModelKey } from './credence'
  import {
    CANOPY_DISP_CODE,
    CANOPY_INCOMPS,
    CANOPY_PROVERS,
    CANOPY_REFUTED,
    CANOPY_TIERS,
    MODEL_CONFIGS,
    MODEL_LANDMARKS,
    QUICK_JUMP_IDS,
    buildCanopyCatalog,
    buildCanopyEdges,
    getNodeConnections,
    kindLabel,
    tierCredenceInfo,
    type CanopyEdgeKind,
    type CanopyKind,
    type CanopyLayerKey,
    type CanopyNodeMeta,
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
  }: {
    checkerNodes?: GraphCheckerLike[]
    selectedCheckerId?: string | null
    kernelHash?: string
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
  let zoomLevel = $state<number>(1)
  let panX = $state<number>(0)
  let panY = $state<number>(0)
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

  let canvasEl: HTMLCanvasElement | undefined = $state()
  let stageEl: HTMLDivElement | undefined = $state()

  // Derived domain data
  const cfg = $derived(MODEL_CONFIGS[modelKey])
  const catalog = $derived(buildCanopyCatalog(modelKey))
  const allEdges = $derived(buildCanopyEdges(modelKey))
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

  function selectLandmark(id: string | null) {
    selectedId = id
    // If the user clicked a hidden layer's node from a quick-jump or connection, ensure its layer is visible
    if (id) {
      const m = catalog.get(id)
      if (m) {
        if (m.kind === 'prover') layers.provers = true
        else if (m.kind === 'incomp') layers.incomp = true
        else if (m.kind === 'code' || m.kind === 'caught') layers.code = true
        else if (m.kind === 'math' || m.kind === 'open') layers.math = true
        else if (m.kind === 'hunter' || m.kind === 'loop' || m.kind === 'refuted') layers.hunters = true
      }
    }
  }

  function setZoom(next: number, pivotX?: number, pivotY?: number) {
    const clamped = Math.max(1, Math.min(3.2, next))
    if (clamped <= 1.001) {
      zoomLevel = 1
      panX = 0
      panY = 0
      return
    }
    const px = pivotX ?? canvasWidth / 2
    const py = pivotY ?? canvasHeight / 2
    const ratio = clamped / zoomLevel
    panX = px - (px - panX) * ratio
    panY = py - (py - panY) * ratio
    zoomLevel = clamped
    clampPan()
  }

  function clampPan() {
    const maxPanX = (canvasWidth * (zoomLevel - 1)) * 0.65 + 40
    const maxPanY = (canvasHeight * (zoomLevel - 1)) * 0.65 + 40
    panX = Math.max(-maxPanX, Math.min(maxPanX, panX))
    panY = Math.max(-maxPanY, Math.min(maxPanY, panY))
  }

  // ── Canvas Hit Registry & Pointer State ────────────────────────────────────
  interface HitEntry {
    id: string
    sx: number
    sy: number
    imp: number
  }
  let hitEntries: HitEntry[] = []

  let pointerActive = false
  let pointerMoved = false
  let pointerStartX = 0
  let pointerStartY = 0
  let panStartX = 0
  let panStartY = 0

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

  function onPointerDown(ev: PointerEvent) {
    if (!canvasEl) return
    pointerActive = true
    pointerMoved = false
    pointerStartX = ev.clientX
    pointerStartY = ev.clientY
    panStartX = panX
    panStartY = panY
    canvasEl.setPointerCapture(ev.pointerId)
  }

  function onPointerMove(ev: PointerEvent) {
    if (!canvasEl) return
    const rect = canvasEl.getBoundingClientRect()
    const mx = ev.clientX - rect.left
    const my = ev.clientY - rect.top
    if (pointerActive && zoomLevel > 1.01) {
      const dx = ev.clientX - pointerStartX
      const dy = ev.clientY - pointerStartY
      if (Math.hypot(dx, dy) > 6) {
        pointerMoved = true
        panX = panStartX + dx
        panY = panStartY + dy
        clampPan()
        return
      }
    }
    if (ev.pointerType !== 'touch') {
      const hit = findHit(mx, my, false)
      if (hit !== hoveredId) hoveredId = hit
    }
  }

  function onPointerUp(ev: PointerEvent) {
    if (!canvasEl || !pointerActive) return
    pointerActive = false
    if (pointerMoved) return
    const rect = canvasEl.getBoundingClientRect()
    const mx = ev.clientX - rect.left
    const my = ev.clientY - rect.top
    const hit = findHit(mx, my, ev.pointerType === 'touch')
    if (hit) {
      selectedId = hit === selectedId ? null : hit
    } else if (ev.pointerType !== 'touch' || zoomLevel <= 1.01) {
      selectedId = null
    }
  }

  function onPointerLeave() {
    if (hoveredId) hoveredId = null
  }

  function onWheel(ev: WheelEvent) {
    if (!canvasEl) return
    // Only hijack scroll wheel if user is already zoomed or holds ctrl/meta; otherwise let page scroll naturally!
    if (zoomLevel <= 1.01 && !ev.ctrlKey && !ev.metaKey && ev.deltaY > 0) return
    if (!ev.ctrlKey && !ev.metaKey && zoomLevel <= 1.01) return
    ev.preventDefault()
    const rect = canvasEl.getBoundingClientRect()
    const mx = ev.clientX - rect.left
    const my = ev.clientY - rect.top
    setZoom(zoomLevel * (ev.deltaY < 0 ? 1.18 : 0.85), mx, my)
  }

  function onKeyDown(ev: KeyboardEvent) {
    if (ev.key === 'Escape') selectedId = null
    else if (ev.key === '+' || ev.key === '=') setZoom(zoomLevel * 1.25)
    else if (ev.key === '-') setZoom(zoomLevel / 1.25)
    else if (ev.key === '0') setZoom(1)
  }

  // ── ResizeObserver for Fluid Desktop & Mobile Canvas Sizing ────────────────
  onMount(() => {
    if (!stageEl) return
    const updateSize = () => {
      if (!stageEl) return
      const w = Math.max(280, Math.round(stageEl.clientWidth))
      canvasWidth = w
      // Match canvas height tightly to the dome radius so narrow mobile screens have zero dead sky above the canopy
      canvasHeight = w < 520 ? Math.max(255, Math.round(w * 0.62 + 54)) : w < 720 ? 420 : 500
    }
    updateSize()
    if (stageEl.clientWidth < 520 && detail === 54) {
      detail = 42
    }
    const ro = new ResizeObserver(updateSize)
    ro.observe(stageEl)
    return () => ro.disconnect()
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
    },
  ) {
    const dx = b.px - a.px
    const dy = b.py - a.py
    const d = Math.hypot(dx, dy)
    if (d < 6) return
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

  // ── Main Reactive Canvas Renderer ──────────────────────────────────────────
  $effect(() => {
    const cv = canvasEl
    if (!cv) return
    const ctx = cv.getContext('2d')
    if (!ctx) return

    // Explicitly read all reactive dependencies so Svelte 5 tracks every change
    const dark = theme.resolved === 'dark'
    const _mix = theme.mix
    void _mix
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
    const zm = zoomLevel
    const pxOff = panX
    const pyOff = panY
    const showCode = layers.code
    const showProvers = layers.provers
    const showIncomp = layers.incomp
    const showMath = layers.math
    const showHunters = layers.hunters
    const showArrows = layers.arrows
    const M = MODEL_CONFIGS[mk]
    const ml = MODEL_LANDMARKS[mk]
    const edges = allEdges

    const dpr = Math.min(window.devicePixelRatio || 1, 2)
    if (cv.width !== Math.round(W * dpr) || cv.height !== Math.round(H * dpr)) {
      cv.width = Math.round(W * dpr)
      cv.height = Math.round(H * dpr)
    }

    // Resolve Disp theme palette directly from app.css tokens
    const fg = dark ? '#edf3eb' : '#253829'
    const faintFg = dark ? '#8fa292' : '#7f927f'
    const warnCol = dark ? '#e6b555' : '#d99a2b'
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
    const Rmax = Math.min(H - (isNarrow ? 30 : 38), W * (isNarrow ? 0.58 : 0.51))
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

    // World -> Screen coordinate mapping (for zoom & pan!)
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

    // Apply zoom/pan transform for geometric canopy layers & arrows
    ctx.save()
    ctx.translate(pxOff, pyOff)
    ctx.scale(zm, zm)

    // Group bounded tiers by empirical U*
    const byU = new Map<number, { tr: (typeof CANOPY_TIERS)[number]; idx: number }[]>()
    CANOPY_TIERS.forEach((tr, idx) => {
      const U = tr[mk]
      if (!U) return
      const arr = byU.get(U) ?? []
      arr.push({ tr, idx })
      byU.set(U, arr)
    })
    const descUs = [...byU.keys()].sort((a, b) => b - a)
    const ascUs = [...byU.keys()].sort((a, b) => a - b)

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
        const dim = !!focus && !hi

        const grad = ctx.createRadialGradient(cx, cy, 0, cx, cy, Math.max(20, rU))
        const maxA = hi ? (dark ? 0.3 : 0.25) : dim ? 0.035 : dark ? 0.14 : 0.13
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
        ctx.strokeStyle = hexRgba(col, hi ? 0.88 : dim ? 0.14 : 0.44)
        ctx.lineWidth = (hi ? 1.8 : 1.0) / Math.sqrt(zm)
        ctx.setLineDash([4 / zm, 3 / zm])
        ctx.stroke()
        ctx.setLineDash([])

        const la = (-(arcDeg - 2) + uIdx * 6.4) * (Math.PI / 180)
        const lx = cx + rU * Math.cos(la)
        const ly = cy + rU * Math.sin(la)
        if (lx > 4 && ly > 14) {
          ctx.font = `600 ${(isNarrow ? 7.8 : 8.6) / Math.sqrt(zm)}px ${mono}`
          ctx.textAlign = 'left'
          ctx.fillStyle = col
          ctx.fillText(`≤${fmtCompact(U)}`, Math.max(6, lx), ly - 3)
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

    // ── 2B. Logical Canopy 14 Concentric Halos (View B) ─────────────────────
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
        const dim = !!focus && !hi

        const g = ctx.createRadialGradient(cx, cy, Math.max(0, rIn * 0.65), cx, cy, rOut)
        const peak = hi ? (dark ? 0.3 : 0.25) : dim ? 0.03 : dark ? 0.115 : 0.11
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

        ctx.beginPath()
        ctx.arc(cx, cy, rOut, arcL, arcR)
        ctx.strokeStyle = tr.ceiling ? hexRgba(warnCol, 0.78) : hexRgba(col, hi ? 0.88 : dim ? 0.12 : 0.34)
        ctx.lineWidth = (hi ? 1.8 : tr.ceiling ? 1.5 : 0.85) / Math.sqrt(zm)
        ctx.setLineDash(tr.ceiling ? [5 / zm, 3 / zm] : [])
        ctx.stroke()
        ctx.setLineDash([])
      }

      if (!isNarrow) {
        const aBr = (-36 * Math.PI) / 180
        for (const [U, grp] of byU.entries()) {
          const r0 = tierRB(grp[0]!.idx) - 12
          const r1 = tierRB(grp[grp.length - 1]!.idx) - 2
          const info = tierCredenceInfo(U, mk, wVal, kVal)
          const x0 = cx + r0 * Math.cos(aBr)
          const y0 = cy + r0 * Math.sin(aBr)
          const x1 = cx + r1 * Math.cos(aBr)
          const y1 = cy + r1 * Math.sin(aBr)
          const nx = -Math.sin(aBr) * 5
          const ny = Math.cos(aBr) * 5
          ctx.beginPath()
          ctx.moveTo(x0 - nx, y0 - ny)
          ctx.lineTo(x0, y0)
          ctx.lineTo(x1, y1)
          ctx.lineTo(x1 - nx, y1 - ny)
          ctx.strokeStyle = hexRgba(warnCol, 0.72)
          ctx.lineWidth = 1.6 / Math.sqrt(zm)
          ctx.stroke()

          const rMid = 0.5 * (r0 + r1)
          const medStr = info.q50 < 100 ? String(info.q50) : info.q50Text
          const brTxt = `≤${fmtCompact(U)} (med ${medStr})`
          ctx.font = `600 ${8.3 / Math.sqrt(zm)}px ${mono}`
          ctx.textAlign = 'left'
          ctx.fillStyle = warnCol
          const tw = ctx.measureText(brTxt).width
          const tx = Math.min(W - tw - 8, cx + rMid * Math.cos(aBr) + 8)
          ctx.fillText(brTxt, tx, cy + rMid * Math.sin(aBr) + 3)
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
      pos[tr.id] = {
        id: tr.id,
        name: tr.name,
        kind: 'tier',
        imp: tr.imp,
        px: cx + r * Math.cos(rad),
        py: cy + r * Math.sin(rad),
        r,
        col: dark ? tr.dCol : tr.lCol,
        ceiling: tr.ceiling,
        workhorse: tr.workhorse,
        prefAlign: 'center',
        prefDy: tr.id === 'H_PURE' ? 13 : t > 0.5 ? 3 : tr.id === 'H_FULL' ? 12 : -6,
      }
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
        pos[p.id] = {
          id: p.id,
          name: p.name,
          kind: 'prover',
          imp: p.imp,
          px: cx + r * Math.cos(rad),
          py: cy + r * Math.sin(rad),
          r,
          col: tealCol,
          prefAlign: 'center',
          prefDy: -6,
        }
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
        pos[p.id] = {
          id: p.id,
          name: p.name,
          kind: p.open ? 'open' : 'math',
          imp: p.imp,
          px: cx + r * Math.cos(rad),
          py: cy + r * Math.sin(rad),
          r,
          col: warnCol,
          prefAlign: 'left',
          prefDy: 3,
        }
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
        pos[h.id] = {
          id: h.id,
          name: h.name,
          kind: 'hunter',
          imp: h.imp,
          px: cx + r * Math.cos(rad),
          py: cy + r * Math.sin(rad),
          r,
          col: irisCol,
          prefAlign: t > 0.5 ? 'right' : 'left',
          prefDy: 3,
        }
      }
      const rOm = lerp(rL * 0.72, 92, t)
      const aOm = (-22 * Math.PI) / 180
      pos['P_OMEGA'] = {
        id: 'P_OMEGA',
        name: 'Ω (loop)',
        kind: 'loop',
        imp: 81,
        px: cx + rOm * Math.cos(aOm),
        py: cy + rOm * Math.sin(aOm),
        r: rOm,
        col: errCol,
        prefAlign: 'left',
        prefDy: 3,
      }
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
        const ug = ctx.createRadialGradient(px, py, 3, px, py, 30)
        ug.addColorStop(0, hexRgba(errCol, 0.26))
        ug.addColorStop(1, hexRgba(errCol, 0))
        ctx.fillStyle = ug
        ctx.beginPath()
        ctx.arc(px, py, 30, 0, Math.PI * 2)
        ctx.fill()
      }
    }

    // ── 4. Connected Set & Constellation Arrows ─────────────────────────────
    const connectedToFocus = new Set<string>()
    if (focus) {
      for (const e of edges) {
        if (e.from === focus && pos[e.to]) connectedToFocus.add(e.to)
        else if (e.to === focus && pos[e.from]) connectedToFocus.add(e.from)
      }
    }

    if (showArrows) {
      const lwScale = 1 / Math.sqrt(zm)
      const edgeColor = (kind: CanopyEdgeKind, alpha: number) => {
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
        const isHit = focus === e.from || focus === e.to

        // At rest (not focused), keep arrows restrained so the canopy breathes;
        // when a node is selected/hovered, illuminate ALL its real connections!
        if (!isHit) {
          if (e.kind === 'stronger') {
            if (a.kind !== 'tier' || b.kind !== 'tier' || t > 0.72) continue
          } else if (e.kind === 'equiv') {
            const major = (e.from === 'Rocq9' && e.to === 'Lean4') || (e.from === 'Lean4' && e.to === 'H_CLASSICAL')
            if (!major) continue
          } else if (e.kind === 'certifies') {
            // At rest, show only the flagship H_TG -> M_ZF and H_FULL -> M_PA / H_SUPER -> M_FULL arcs
            if (b.kind !== 'hunter') continue
          } else if (e.kind === 'blocks') {
            if (t > 0.75 || a.imp < 75 || b.kind !== 'tier') continue
          } else if (e.kind === 'refutes') {
            if (e.from !== 'P_OMEGA') continue
          }
        }

        const baseA =
          e.kind === 'equiv' || e.kind === 'incomp'
            ? 0.78
            : e.kind === 'refutes'
              ? 0.74
              : e.kind === 'certifies'
                ? 0.58
                : 0.42
        const alpha = !focus
          ? e.kind === 'stronger'
            ? baseA * (1 - t / 0.72)
            : baseA
          : isHit
            ? 0.96
            : baseA * 0.16

        drawArcArrow(ctx, a, b, {
          color: edgeColor(e.kind, alpha),
          width: (isHit ? 1.85 : e.kind === 'refutes' ? 1.3 : 1.0) * lwScale,
          double: e.kind === 'equiv',
          dash:
            e.kind === 'incomp'
              ? [3 * lwScale, 2.5 * lwScale]
              : e.kind === 'certifies'
                ? [2 * lwScale, 2.5 * lwScale]
                : e.kind === 'blocks' || e.kind === 'refutes'
                  ? [4 * lwScale, 2.5 * lwScale]
                  : undefined,
          arrow: e.kind !== 'equiv' && e.kind !== 'incomp',
          arrowSize: (isHit ? 5.2 : 4.0) * lwScale,
          bend: e.kind === 'certifies' || e.kind === 'equiv' || e.kind === 'incomp' ? -0.12 : 0.1,
          trimA: 6 / zm,
          trimB: 9 / zm,
        })
      }
    }

    // Focal glow at Concrete
    const fglow = ctx.createRadialGradient(cx, cy, 1, cx, cy, 20)
    fglow.addColorStop(0, hexRgba(okCol, dark ? 0.88 : 0.7))
    fglow.addColorStop(1, hexRgba(okCol, 0))
    ctx.fillStyle = fglow
    ctx.beginPath()
    ctx.arc(cx, cy, 20, 0, Math.PI * 2)
    ctx.fill()

    ctx.restore() // Back to crisp 1:1 screen pixels for stars, selection rings & decluttered typography!

    // ── 5. Screen-Space Stars + Importance-Ordered Clutter Packing ──────────
    const allNodes = Object.values(pos)
    const screenPts = new Map<string, { sx: number; sy: number }>()
    for (const n of allNodes) {
      screenPts.set(n.id, toScreen(n.px, n.py))
    }

    // Local crowd density computed in SCREEN space (so zooming in naturally declutters!)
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

    // Draw every marker dot first + build hit registry
    const nextHits: HitEntry[] = []
    for (const n of allNodes) {
      const { sx, sy } = screenPts.get(n.id)!
      if (sx < -24 || sx > W + 24 || sy < -24 || sy > H + 24) continue
      nextHits.push({ id: n.id, sx, sy, imp: n.imp })

      const isSel = sel === n.id
      const isHov = hov === n.id
      const hi = isSel || isHov
      const scale = 0.65 + 0.55 * ((n.imp - 40) / 60)

      if (isSel) {
        ctx.beginPath()
        ctx.arc(sx, sy, 9.5, 0, Math.PI * 2)
        ctx.fillStyle = hexRgba(n.col, dark ? 0.25 : 0.2)
        ctx.fill()
        ctx.strokeStyle = n.col
        ctx.lineWidth = 1.6
        ctx.stroke()
      }

      if (n.kind === 'hunter') {
        drawDiamond(ctx, sx, sy, hi ? 4.6 : 3.2 * scale, irisCol, dark)
      } else if (n.kind === 'code' || n.kind === 'caught') {
        const s = hi ? 3.8 : 2.6 * scale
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
        if (t < 0.65 || hi) {
          ctx.beginPath()
          ctx.arc(sx, sy, hi ? 3.8 : 2.2 * scale, 0, Math.PI * 2)
          ctx.fillStyle = n.col
          ctx.fill()
        }
      }
    }
    hitEntries = nextHits

    // Detail slider + zoom-in bonus control threshold & clearance!
    const dNorm = Math.min(1, det / 100 + (zm - 1) * 0.25)
    const minImp = 92 - dNorm * 58
    const padX = lerp(isNarrow ? 16 : 22, 2.5, dNorm)
    const padY = lerp(isNarrow ? 11 : 14, 1.5, dNorm)

    const sorted = [...allNodes].sort((a, b) => {
      const pa = (a.id === focus ? 2000 : 0) + (connectedToFocus.has(a.id) ? 350 : 0) + a.imp
      const pb = (b.id === focus ? 2000 : 0) + (connectedToFocus.has(b.id) ? 350 : 0) + b.imp
      return pb - pa
    })

    const placedBoxes: { x0: number; x1: number; y0: number; y1: number }[] = []
    let labeled = 0
    const overlaps = (box: { x0: number; x1: number; y0: number; y1: number }) =>
      placedBoxes.some(
        b => box.x0 < b.x1 + padX && box.x1 + padX > b.x0 && box.y0 < b.y1 + padY && box.y1 + padY > b.y0,
      )

    for (const n of sorted) {
      const { sx, sy } = screenPts.get(n.id)!
      if (sx < 4 || sx > W - 4 || sy < 10 || sy > H - 4) continue
      const hi = focus === n.id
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

      let chosen: { tx: number; ty: number; align: CanvasTextAlign; box: { x0: number; x1: number; y0: number; y1: number } } | null = null
      for (const c of candidates) {
        let tx = sx + c.dx
        const ty = sy + c.dy
        let x0: number
        let x1: number
        if (c.align === 'center') {
          tx = Math.max(tw / 2 + 5, Math.min(W - tw / 2 - 5, tx))
          x0 = tx - tw / 2
          x1 = tx + tw / 2
        } else if (c.align === 'left') {
          tx = Math.min(W - tw - 5, tx)
          x0 = tx
          x1 = tx + tw
        } else {
          tx = Math.max(tw + 5, tx)
          x0 = tx - tw
          x1 = tx
        }
        const box = { x0, x1, y0: ty - th + 1, y1: ty + 2 }
        if (box.y0 < 12 || box.y1 > H - 3) continue
        if (hi || !overlaps(box)) {
          chosen = { tx, ty, align: c.align, box }
          break
        }
      }
      if (!chosen) continue

      placedBoxes.push(chosen.box)
      labeled++

      const alpha = hi ? 1.0 : focus && !isConn ? 0.36 : 0.7 + 0.3 * impT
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

    labeledCount = labeled
    totalCount = allNodes.length

    // Corner mode whisper
    const modeTag =
      t < 0.5
        ? `Empirical radius · ${ascUs.length} verified U* rims on ${mk.toUpperCase()}`
        : `Logical canopy · 14 nested tiers`
    ctx.font = `500 9px ${mono}`
    ctx.textAlign = 'left'
    ctx.fillStyle = faintFg
    ctx.fillText(modeTag, 10, 16)
  })
</script>

<div class="canopy-wrap" data-testid="canopy-horizon">
  <!-- Human-written introductory context (disp / dither.link voice — no AI card grid) -->
  <div class="canopy-lede">
    <p>
      In disp, a type checker is just an ordinary program that checks other programs—confirming that
      halting ones finish and looping ones don't sneak through as proofs. Stronger checkers can certify
      more programs (general recursion, W-trees, impredicative polymorphism), at the cost of trusting
      stronger math or a bigger kernel. Because a sound checker cannot prove its own consistency (Gödel),
      every checker eventually runs into programs it cannot settle, no matter how long you wait.
    </p>
    <p>
      This map puts disp's checkers and landmark programs in one space radiating out from concrete checks
      (<code>2 + 2 = 4</code>) at the bottom. Distance from the center is program size (Turing states,
      tree-calculus nodes, or BLC bits), past the solved frontier <code>L</code> where every tiny program
      is already decided. Each nested gradient fades with our estimated chance that a checker still decides
      every program up to that size, hitting zero at a concrete <em>bug-hunter</em> (<code>U*</code>)—a
      program that loops forever iff that theory is consistent, so the checker itself can't prove it loops.
      Left shows sibling proof assistants and incomparable axiom branches (<code>∥</code>); right shows
      real disp code, classic and open math problems, bug-hunters, and broken checkers refuted on
      <code>Ω</code>.
    </p>
    <p class="lede-note">
      <strong>Empirical Horizon</strong> (default) uses true program size, which honestly lumps several
      tiers onto the same rim on Turing machines until better golf records separate them (switch to
      <em>Tree · BT(n)</em> to watch them spread out). <strong>Logical Canopy</strong> spaces all 14
      nested tiers evenly so you can read the hierarchy without bunching. <em>Bounds (<code>L</code>,
      <code>U*</code>) are machine-verified; the fade curves are a two-hump credence model, not a theorem,
      and conceptual landmarks like Collatz or external provers are placed roughly by proof strength.
      Click or tap any dot—even a faint unlabeled star—to inspect its bounds and connections.</em>
    </p>
  </div>

  <!-- Primary Controls -->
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

  <!-- Layer Chips + Live Density Count -->
  <div class="canopy-chips">
    <button type="button" class="lchip" class:on={layers.code} onclick={() => (layers.code = !layers.code)}>
      <i class="sw sw-ok"></i>Disp code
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
      <i class="sw sw-iris"></i>Bug-hunters &amp; refuted
    </button>
    <button type="button" class="lchip" class:on={layers.arrows} onclick={() => (layers.arrows = !layers.arrows)}>
      <i class="sw sw-muted"></i>Arrows
    </button>
    <span class="density-pill" data-testid="canopy-density-stat">
      {labeledCount} / {totalCount} labeled
    </span>
  </div>

  <!-- Main Responsive Split: Canvas + Click-to-Inspect Sidebar -->
  <div class="canopy-grid">
    <div class="canopy-stage" bind:this={stageEl}>
      <!-- svelte-ignore a11y_no_noninteractive_tabindex -->
      <canvas
        bind:this={canvasEl}
        tabindex="0"
        aria-label="Interactive proof-power canopy and Busy Horizon map. Click or tap any landmark dot to inspect its bounds and connections."
        style:height={`${canvasHeight}px`}
        onpointerdown={onPointerDown}
        onpointermove={onPointerMove}
        onpointerup={onPointerUp}
        onpointerleave={onPointerLeave}
        onwheel={onWheel}
        onkeydown={onKeyDown}
      ></canvas>

      <!-- Subtle zoom controls (great on mobile & for inspecting dense rims) -->
      <div class="zoom-bar" aria-label="Zoom controls">
        <button type="button" title="Zoom out" aria-label="Zoom out" onclick={() => setZoom(zoomLevel / 1.3)}>−</button>
        <span class="zoom-val">{Math.round(zoomLevel * 100)}%</span>
        <button type="button" title="Zoom in" aria-label="Zoom in" onclick={() => setZoom(zoomLevel * 1.3)}>+</button>
        {#if zoomLevel > 1.01}
          <button type="button" title="Reset view" onclick={() => setZoom(1)}>Reset</button>
        {/if}
      </div>
    </div>

    <!-- Detail Sidebar (desktop right rail / mobile card below canvas) -->
    <aside class="canopy-side" aria-label="Landmark details" data-testid="canopy-sidebar">
      {#if selectedMeta}
        <div class="side-head">
          <div class="side-title-col">
            <span class="kind-pill" data-kind={selectedMeta.kind}>{kindLabel(selectedMeta.kind)}</span>
            <h3 data-testid="canopy-selected-title">{selectedMeta.name}</h3>
            <div class="side-tags">
              {#if selectedMeta.tag}<span class="tag-pill">{selectedMeta.tag}</span>{/if}
              {#if selectedMeta.raw && selectedMeta.raw !== selectedMeta.name}
                <span class="tag-pill mono">{selectedMeta.raw}</span>
              {/if}
              <span class="tag-pill mono">imp {selectedMeta.imp}</span>
            </div>
          </div>
          <button
            type="button"
            class="close-btn"
            aria-label="Clear selection"
            onclick={() => (selectedId = null)}
          >
            ×
          </button>
        </div>

        <p class="side-desc">{selectedMeta.desc}</p>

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
            <div class="box-k">Size on {cfg.shortLabel}</div>
            <div class="cred-row">
              <span>{selectedMeta.kind === 'hunter' ? 'Verified size' : 'Plotted at'}</span>
              <code>{fmtCompact(selectedMeta.x)} {cfg.unit}</code>
            </div>
            {#if selectedMeta.tier}
              {@const host = catalog.get(selectedMeta.tier)}
              {#if host}
                <div class="cred-row">
                  <span>Proof band</span>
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
          <div class="box-k">Connects to ({selectedConnections.length})</div>
          {#if selectedConnections.length > 0}
            <div class="conn-list" data-testid="canopy-connections">
              {#each selectedConnections as conn (`${conn.edgeKind}-${conn.otherId}-${conn.direction}`)}
                <button
                  type="button"
                  class="conn-item"
                  data-edge={conn.edgeKind}
                  onclick={() => selectLandmark(conn.otherId)}
                >
                  <span class="conn-badge" data-edge={conn.edgeKind}>{conn.badge}</span>
                  <span class="conn-name">{conn.otherName}</span>
                  {#if conn.note}<span class="conn-note">{conn.note}</span>{/if}
                </button>
              {/each}
            </div>
          {:else}
            <p class="empty-hint">Open landmark — no hard edges pinned yet on this model.</p>
          {/if}
        </div>
      {:else}
        <div class="side-empty">
          <div class="box-k">Inspect any landmark</div>
          <p class="side-desc">
            Click or tap any dot on the map—including faint unlabeled stars—to see its bounds,
            what it unlocks or blocks, and jump across its connections.
          </p>

          <div class="box-k" style="margin-top:0.65rem">Good starting points</div>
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
            <div class="box-k">Map key</div>
            <div class="key-row"><span class="kshape dot-s ok-bg"></span><span>Disp proof-strength tier</span></div>
            <div class="key-row"><span class="kshape sq-s ok-bg"></span><span>Real Disp code / caught bug</span></div>
            <div class="key-row"><span class="kshape dot-s teal-bg"></span><span>Sibling proof assistant</span></div>
            <div class="key-row"><span class="kshape dot-s blossom-bg"></span><span>Incomparable branch (∥)</span></div>
            <div class="key-row"><span class="kshape ring-s"></span><span>Open math problem (solid = proved)</span></div>
            <div class="key-row"><span class="kshape dia-s"></span><span>Verified bug-hunter (U*)</span></div>
            <div class="key-row"><span class="kshape dot-s err-bg"></span><span>Refuted checker / Ω loop</span></div>
          </div>
        </div>
      {/if}
    </aside>
  </div>
</div>

<style>
  .canopy-wrap {
    display: flex;
    flex-direction: column;
    gap: 0.7rem;
    min-width: 0;
  }

  /* Author-voice intro prose matching /compare .lede */
  .canopy-lede {
    color: var(--fg-muted);
    max-width: 66rem;
    font-size: 0.9rem;
    line-height: 1.52;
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
  .canopy-lede em {
    color: var(--fg);
  }
  .canopy-lede .lede-note {
    font-size: 0.85rem;
  }
  .canopy-lede code {
    font-family: var(--font-mono);
    font-size: 0.82em;
    color: var(--fg);
    background: var(--bg-code);
    border: 1px solid var(--border);
    padding: 0.05rem 0.3rem;
    border-radius: 4px;
  }

  /* Controls */
  .canopy-bar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.4rem 0.65rem;
    padding: 0.5rem 0.68rem;
    border: 1px solid var(--border);
    border-radius: 10px;
    background: var(--bg-elev);
  }
  .bar-grp {
    display: inline-flex;
    align-items: center;
    gap: 0.32rem;
    min-width: 0;
  }
  .kicker {
    font-family: var(--font-mono);
    font-size: 0.66rem;
    letter-spacing: 0.04em;
    text-transform: uppercase;
    color: var(--fg-faint);
  }
  .val {
    color: var(--fg);
    font-weight: 600;
    min-width: 1.25rem;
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
    padding: 0.25rem 0.5rem;
    font-size: 0.7rem;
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
    width: 60px;
    accent-color: var(--accent);
    cursor: pointer;
    vertical-align: middle;
  }
  input[type='range'].short-range {
    width: 40px;
  }

  /* Layer filter chips */
  .canopy-chips {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.35rem 0.45rem;
    padding: 0.45rem 0.7rem;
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
    padding: 0.18rem 0.55rem;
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

  /* Main two-column desktop / stacked mobile split */
  .canopy-grid {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 336px;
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
    position: relative;
    border: 1px solid var(--border);
    border-radius: 11px;
    background: var(--bg-elev);
    overflow: hidden;
    min-width: 0;
  }
  canvas {
    display: block;
    width: 100%;
    cursor: crosshair;
    touch-action: manipulation;
  }
  canvas:focus-visible {
    outline: 2px solid var(--accent);
    outline-offset: -2px;
  }

  .zoom-bar {
    position: absolute;
    right: 8px;
    bottom: 8px;
    display: inline-flex;
    align-items: center;
    gap: 2px;
    padding: 2px 4px;
    border: 1px solid var(--border);
    border-radius: 7px;
    background: color-mix(in oklab, var(--bg-elev) 88%, transparent);
    backdrop-filter: blur(4px);
    font-family: var(--font-mono);
    font-size: 0.68rem;
  }
  .zoom-bar button {
    border: none;
    background: transparent;
    color: var(--fg-muted);
    padding: 0.15rem 0.38rem;
    border-radius: 4px;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    cursor: pointer;
  }
  .zoom-bar button:hover {
    background: var(--bg-panel-hover);
    color: var(--fg);
  }
  .zoom-val {
    color: var(--fg-faint);
    padding: 0 0.25rem;
    font-size: 0.66rem;
  }

  /* Detail Sidebar */
  .canopy-side {
    border: 1px solid var(--border);
    border-radius: 11px;
    background: var(--bg-elev);
    padding: 0.85rem;
    display: flex;
    flex-direction: column;
    gap: 0.65rem;
    min-width: 0;
  }
  @media (min-width: 921px) {
    .canopy-side {
      max-height: 517px;
      overflow-y: auto;
    }
  }
  .side-head {
    display: flex;
    align-items: flex-start;
    justify-content: space-between;
    gap: 0.5rem;
  }
  .side-title-col {
    display: flex;
    flex-direction: column;
    gap: 0.25rem;
    min-width: 0;
  }
  .side-title-col h3 {
    margin: 0;
    font-family: var(--font-display);
    font-size: 1.15rem;
    font-weight: 600;
    line-height: 1.2;
    color: var(--fg);
  }
  .kind-pill {
    align-self: flex-start;
    font-family: var(--font-mono);
    font-size: 0.64rem;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    padding: 0.08rem 0.42rem;
    border-radius: 4px;
    background: var(--bg-code);
    color: var(--accent);
    border: 1px solid var(--border);
  }
  .kind-pill[data-kind='refuted'],
  .kind-pill[data-kind='loop'],
  .kind-pill[data-kind='caught'] {
    color: var(--err);
  }
  .kind-pill[data-kind='hunter'] {
    color: var(--hl-kw);
  }
  .kind-pill[data-kind='math'],
  .kind-pill[data-kind='open'] {
    color: var(--warn);
  }
  .kind-pill[data-kind='prover'] {
    color: var(--hl-number);
  }
  .side-tags {
    display: flex;
    flex-wrap: wrap;
    gap: 0.3rem;
  }
  .tag-pill {
    font-size: 0.67rem;
    color: var(--fg-muted);
    background: var(--bg-code);
    border: 1px solid var(--border);
    padding: 0.06rem 0.36rem;
    border-radius: 4px;
  }
  .close-btn {
    border: 1px solid var(--border);
    background: var(--bg-panel);
    color: var(--fg-muted);
    border-radius: 6px;
    width: 24px;
    height: 24px;
    line-height: 1;
    font-size: 1rem;
    cursor: pointer;
    flex: none;
  }
  .close-btn:hover {
    color: var(--fg);
    background: var(--bg-panel-hover);
  }
  .side-desc {
    margin: 0;
    font-size: 0.8rem;
    line-height: 1.48;
    color: var(--fg-muted);
  }

  .side-box {
    background: var(--bg-code);
    border: 1px solid var(--border);
    border-radius: 8px;
    padding: 0.55rem 0.65rem;
    display: flex;
    flex-direction: column;
    gap: 0.25rem;
  }
  .box-k {
    font-family: var(--font-mono);
    font-size: 0.65rem;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
    font-weight: 600;
  }
  .box-k.ok { color: var(--ok); }
  .box-k.err { color: var(--err); }
  .box-v {
    font-size: 0.77rem;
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
    font-size: 0.72rem;
    color: var(--fg);
  }
  .cred-row code.ok { color: var(--ok); font-weight: 600; }
  .cred-row code.err { color: var(--err); font-weight: 600; }

  .bounds-mini {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.35rem;
    margin-top: 0.3rem;
    padding-top: 0.35rem;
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
    font-size: 0.62rem;
    color: var(--fg-faint);
  }

  .inline-jump {
    border: none;
    background: none;
    padding: 0;
    color: var(--accent);
    font-family: var(--font-mono);
    font-size: 0.73rem;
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
    gap: 0.35rem;
  }
  .conn-list {
    display: flex;
    flex-direction: column;
    gap: 0.3rem;
  }
  .conn-item {
    border: 1px solid var(--border);
    border-radius: 7px;
    background: var(--bg-panel);
    padding: 0.36rem 0.5rem;
    text-align: left;
    cursor: pointer;
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.25rem 0.45rem;
    transition: border-color 0.14s, background 0.14s;
  }
  .conn-item:hover {
    border-color: var(--accent);
    background: var(--bg-panel-hover);
  }
  .conn-badge {
    font-family: var(--font-mono);
    font-size: 0.65rem;
    font-weight: 600;
    color: var(--ok);
    white-space: nowrap;
  }
  .conn-badge[data-edge='equiv'] { color: var(--hl-number); }
  .conn-badge[data-edge='incomp'] { color: var(--blossom); }
  .conn-badge[data-edge='certifies'] { color: var(--warn); }
  .conn-badge[data-edge='blocks'] { color: var(--hl-kw); }
  .conn-badge[data-edge='refutes'] { color: var(--err); }
  .conn-name {
    font-family: var(--font-mono);
    font-size: 0.74rem;
    font-weight: 600;
    color: var(--fg);
  }
  .conn-note {
    width: 100%;
    font-size: 0.69rem;
    color: var(--fg-faint);
  }
  .empty-hint {
    margin: 0;
    font-size: 0.75rem;
    color: var(--fg-faint);
  }

  /* Sidebar empty state */
  .side-empty {
    display: flex;
    flex-direction: column;
    gap: 0.4rem;
  }
  .jump-grid {
    display: flex;
    flex-wrap: wrap;
    gap: 0.32rem;
  }
  .jump-chip {
    border: 1px solid var(--border);
    border-radius: 6px;
    background: var(--bg-code);
    color: var(--fg);
    font-family: var(--font-mono);
    font-size: 0.7rem;
    padding: 0.24rem 0.48rem;
    cursor: pointer;
    transition: border-color 0.14s, background 0.14s;
  }
  .jump-chip:hover {
    border-color: var(--accent);
    background: var(--bg-panel-hover);
  }
  .key-box {
    margin-top: 0.55rem;
    padding-top: 0.55rem;
    border-top: 1px solid var(--border);
    display: flex;
    flex-direction: column;
    gap: 0.28rem;
  }
  .key-row {
    display: flex;
    align-items: center;
    gap: 0.45rem;
    font-size: 0.72rem;
    color: var(--fg-muted);
  }
  .kshape {
    width: 8px;
    height: 8px;
    flex: none;
    display: inline-block;
  }
  .dot-s { border-radius: 50%; }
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
      padding: 0.5rem 0.55rem;
      gap: 0.45rem 0.55rem;
    }
    .seg button {
      padding: 0.28rem 0.46rem;
      font-size: 0.68rem;
    }
    .canopy-chips {
      padding: 0.4rem 0.55rem;
    }
    .density-pill {
      margin-left: 0;
    }
  }
</style>
