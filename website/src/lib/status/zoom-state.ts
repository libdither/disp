export interface ZoomWindow {
  x0: number
  x1: number
  y0: number
  y1: number
}

export const MIN_ZOOM_SPAN = 0.04
export const UNIT_ZOOM: ZoomWindow = { x0: 0, x1: 1, y0: 0, y1: 1 }

export function isUnitZoom(w: ZoomWindow): boolean {
  return w.x1 - w.x0 > 0.995 && w.y1 - w.y0 > 0.995
}

/// Clamp a normalized zoom window into [0, 1]^2, returning UNIT_ZOOM (never null) at full fit.
export function clampZoomWindow(w: ZoomWindow): ZoomWindow {
  let { x0, x1, y0, y1 } = w
  const sx = Math.max(MIN_ZOOM_SPAN, Math.min(1, x1 - x0))
  x0 = Math.max(0, Math.min(1 - sx, x0))
  x1 = x0 + sx
  const sy = Math.max(MIN_ZOOM_SPAN, Math.min(1, y1 - y0))
  y0 = Math.max(0, Math.min(1 - sy, y0))
  y1 = y0 + sy
  if (x1 - x0 > 0.995 && y1 - y0 > 0.995) return { ...UNIT_ZOOM }
  return { x0, x1, y0, y1 }
}

/// Convert a live zoom window to committed state (null represents full 1x fit).
export function toCommittedZoom(w: ZoomWindow | null): ZoomWindow | null {
  if (!w || isUnitZoom(w)) return null
  return w
}

/// Zoom `cur` around normalized anchor `(fx, fy)` in data space (both in 0..1).
export function zoomWindowAt(cur: ZoomWindow, factor: number, fx: number, fy: number): ZoomWindow {
  const cfx = Math.max(0, Math.min(1, fx))
  const cfy = Math.max(0, Math.min(1, fy))
  const ax = cur.x0 + cfx * (cur.x1 - cur.x0)
  const ay = cur.y0 + cfy * (cur.y1 - cur.y0)
  const nxSpan = Math.max(MIN_ZOOM_SPAN, Math.min(1, (cur.x1 - cur.x0) * factor))
  const nySpan = Math.max(MIN_ZOOM_SPAN, Math.min(1, (cur.y1 - cur.y0) * factor))
  const nx0 = ax - cfx * nxSpan
  const ny0 = ay - cfy * nySpan
  return clampZoomWindow({ x0: nx0, x1: nx0 + nxSpan, y0: ny0, y1: ny0 + nySpan })
}

/// Pan `start` by normalized screen deltas `(dxNorm, dyNorm)` where positive moves right/down.
export function panZoomWindow(
  start: ZoomWindow,
  dxNorm: number,
  dyNorm: number,
  yBetterHigh: boolean,
): ZoomWindow {
  const dxData = -dxNorm * (start.x1 - start.x0)
  const dyData = (yBetterHigh ? dyNorm : -dyNorm) * (start.y1 - start.y0)
  return clampZoomWindow({
    x0: start.x0 + dxData,
    x1: start.x1 + dxData,
    y0: start.y0 + dyData,
    y1: start.y1 + dyData,
  })
}

export function zoomFactorOf(w: ZoomWindow): number {
  if (isUnitZoom(w)) return 1
  const zx = 1 / Math.max(0.01, w.x1 - w.x0)
  const zy = 1 / Math.max(0.01, w.y1 - w.y0)
  return Math.max(zx, zy)
}

/// Exact affine transform mapping geometry laid out in `base` into the live `target` window.
export function computeSheetTransform(
  base: ZoomWindow,
  target: ZoomWindow,
  innerW: number,
  innerH: number,
  yBetterHigh: boolean,
): { sx: number; sy: number; tx: number; ty: number; css: string } {
  const bSpanX = Math.max(1e-6, base.x1 - base.x0)
  const bSpanY = Math.max(1e-6, base.y1 - base.y0)
  const tSpanX = Math.max(1e-6, target.x1 - target.x0)
  const tSpanY = Math.max(1e-6, target.y1 - target.y0)
  const sx = bSpanX / tSpanX
  const sy = bSpanY / tSpanY
  const tx = ((base.x0 - target.x0) / tSpanX) * Math.max(1, innerW)
  const ty = yBetterHigh
    ? ((target.y1 - base.y1) / tSpanY) * Math.max(1, innerH)
    : ((base.y0 - target.y0) / tSpanY) * Math.max(1, innerH)
  const isIdentity =
    Math.abs(sx - 1) < 1e-4 &&
    Math.abs(sy - 1) < 1e-4 &&
    Math.abs(tx) < 0.05 &&
    Math.abs(ty) < 0.05
  const css = isIdentity
    ? ''
    : `translate3d(${tx.toFixed(2)}px, ${ty.toFixed(2)}px, 0) scale(${sx.toFixed(5)}, ${sy.toFixed(5)})`
  return { sx, sy, tx, ty, css }
}

export interface PointerPreviewState {
  /// 'pointer' accepts hover previews; 'keyboard' ignores stationary hover until real pointer motion.
  source: 'pointer' | 'keyboard'
  lastPos: { x: number; y: number } | null
  suppressedAt: { x: number; y: number } | null
}

export function createPointerPreviewState(): PointerPreviewState {
  return { source: 'pointer', lastPos: null, suppressedAt: null }
}

/// Suppress pointer hover preview after keyboard navigation or modal dismissal so a browser's
/// synthetic mouseenter over a stationary cursor cannot overwrite explicit keyboard/modal selection.
export function suppressPointerPreview(state: PointerPreviewState): PointerPreviewState {
  return { source: 'keyboard', lastPos: state.lastPos, suppressedAt: state.lastPos }
}

/// Record real pointer motion; restores pointer preview once the pointer moves >= 2 px away.
export function recordPointerMove(state: PointerPreviewState, x: number, y: number): PointerPreviewState {
  const pos = { x, y }
  if (state.source === 'pointer') {
    return { source: 'pointer', lastPos: pos, suppressedAt: null }
  }
  const anchor = state.suppressedAt
  if (!anchor || Math.hypot(x - anchor.x, y - anchor.y) >= 2) {
    return { source: 'pointer', lastPos: pos, suppressedAt: null }
  }
  return { source: 'keyboard', lastPos: pos, suppressedAt: anchor }
}

export function acceptsPointerPreview(state: PointerPreviewState): boolean {
  return state.source === 'pointer'
}

export interface PlotSelection {
  langId: string
  dotIdx: number | null
}

/// Resolve the active dot index for `focusLangId` without ever bleeding a different pinned
/// language's dot index onto a transiently hovered curve.
export function resolveActiveDotIdx(
  focusLangId: string,
  dotCount: number,
  selection: PlotSelection,
  pointerHover: PlotSelection | null,
): number {
  if (dotCount <= 0) return 0
  const clampIdx = (i: number) => Math.max(0, Math.min(dotCount - 1, i))
  if (pointerHover && pointerHover.langId === focusLangId) {
    if (pointerHover.dotIdx != null) return clampIdx(pointerHover.dotIdx)
    if (selection.langId === focusLangId && selection.dotIdx != null) return clampIdx(selection.dotIdx)
    return dotCount - 1
  }
  if (selection.langId === focusLangId && selection.dotIdx != null) {
    return clampIdx(selection.dotIdx)
  }
  return dotCount - 1
}

/// Atomically step the focused curve's dot by `delta`, committing both language and dot index
/// together so clearing transient hover can never land the stepped index on another language.
export function stepPlotSelectionDot(
  focusLangId: string,
  dotCount: number,
  currentDotIdx: number,
  delta: number,
): PlotSelection | null {
  if (dotCount <= 1) return null
  const next = Math.max(0, Math.min(dotCount - 1, currentDotIdx + delta))
  return { langId: focusLangId, dotIdx: next }
}

export interface AnimPoint {
  x: number
  y: number
}

export interface AnimCurveLike<TLang = unknown> {
  id: string
  lang: TLang
  pts: AnimPoint[]
  rawPts: [number, number][]
  isKey: boolean
  score: number | null
  alpha: number
  exiting?: boolean
}

export interface CurveAnimTrack<TLang = unknown> {
  id: string
  lang: TLang
  fromPts: AnimPoint[]
  toPts: AnimPoint[]
  rawPts: [number, number][]
  fromAlpha: number
  toAlpha: number
  isKey: boolean
  score: number | null
  exiting: boolean
  staticSnap: AnimCurveLike<TLang> | null
}

export function easeOutCubic(t: number): number {
  const u = Math.max(0, Math.min(1, t))
  return 1 - Math.pow(1 - u, 3)
}

export function resampleAnimPts(
  pts: AnimPoint[],
  count: number,
  fallback: AnimPoint = { x: 0, y: 0 },
): AnimPoint[] {
  if (pts.length === count) return pts
  if (pts.length <= 1 || count <= 1) {
    const p = pts[0] ?? fallback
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

/// Build entering, exiting, and morphing curve tracks from the exact current on-screen curves.
export function buildCurveAnimTracks<TLang>(
  fromCurves: AnimCurveLike<TLang>[],
  toCurves: AnimCurveLike<TLang>[],
  fallbackPt: AnimPoint = { x: 0, y: 0 },
): CurveAnimTrack<TLang>[] {
  const startById = new Map(fromCurves.map(c => [c.id, c]))
  const targetIds = new Set(toCurves.map(c => c.id))
  const tracks: CurveAnimTrack<TLang>[] = []

  for (const sc of fromCurves) {
    if (!targetIds.has(sc.id) && sc.alpha > 0.02) {
      tracks.push({
        id: sc.id,
        lang: sc.lang,
        fromPts: sc.pts,
        toPts: sc.pts,
        rawPts: sc.rawPts,
        fromAlpha: sc.alpha,
        toAlpha: 0,
        isKey: sc.isKey,
        score: sc.score,
        exiting: true,
        staticSnap: null,
      })
    }
  }

  for (const tc of toCurves) {
    const sc = startById.get(tc.id)
    if (sc) {
      const n = Math.max(sc.pts.length, tc.pts.length)
      const fromPts = resampleAnimPts(sc.pts, n, fallbackPt)
      const toPts = resampleAnimPts(tc.pts, n, fallbackPt)
      let stationary = Math.abs(sc.alpha - 1) < 0.005 && sc.pts.length === tc.pts.length
      if (stationary) {
        for (let i = 0; i < n; i++) {
          if (Math.hypot(toPts[i]!.x - fromPts[i]!.x, toPts[i]!.y - fromPts[i]!.y) > 0.05) {
            stationary = false
            break
          }
        }
      }
      tracks.push({
        id: tc.id,
        lang: tc.lang,
        fromPts,
        toPts,
        rawPts: tc.rawPts,
        fromAlpha: sc.alpha,
        toAlpha: 1,
        isKey: tc.isKey,
        score: tc.score,
        exiting: false,
        staticSnap: stationary ? tc : null,
      })
    } else {
      tracks.push({
        id: tc.id,
        lang: tc.lang,
        fromPts: tc.pts,
        toPts: tc.pts,
        rawPts: tc.rawPts,
        fromAlpha: 0,
        toAlpha: 1,
        isKey: tc.isKey,
        score: tc.score,
        exiting: false,
        staticSnap: null,
      })
    }
  }
  return tracks
}

/// Measure maximum point displacement (in SVG px) and alpha delta across a set of tracks.
export function maxTrackDisplacement<TLang>(tracks: CurveAnimTrack<TLang>[]): {
  maxPx: number
  maxAlpha: number
} {
  let maxPx = 0
  let maxAlpha = 0
  for (const tr of tracks) {
    maxAlpha = Math.max(maxAlpha, Math.abs(tr.toAlpha - tr.fromAlpha))
    for (let i = 0; i < tr.fromPts.length; i++) {
      const a = tr.fromPts[i]!
      const b = tr.toPts[i]!
      const d = Math.hypot(b.x - a.x, b.y - a.y)
      if (d > maxPx) maxPx = d
    }
  }
  return { maxPx, maxAlpha }
}

/// Compute a crisp duration that scales down proportionally when reversing an in-flight animation.
export function computeReversibleDuration(
  maxPx: number,
  maxAlpha: number,
  refFullPx: number,
  wasAnimating: boolean,
  baseMs = 240,
  minMs = 85,
): number {
  if (maxPx < 0.5 && maxAlpha < 0.01) return 0
  if (!wasAnimating || refFullPx <= 1) return baseMs
  const frac = Math.max(0, Math.min(1, maxPx / refFullPx))
  const alphaFrac = Math.max(0, Math.min(1, maxAlpha))
  const scale = Math.max(Math.sqrt(frac), alphaFrac)
  return Math.round(minMs + (baseMs - minMs) * scale)
}

export function evalCurveAnimTracks<TLang>(
  tracks: CurveAnimTrack<TLang>[],
  easedT: number,
): AnimCurveLike<TLang>[] {
  const e = Math.max(0, Math.min(1, easedT))
  return tracks.map(tr => {
    if (tr.staticSnap) return tr.staticSnap
    return {
      id: tr.id,
      lang: tr.lang,
      pts: tr.fromPts.map((fp, i) => {
        const tp = tr.toPts[i]!
        return { x: fp.x + (tp.x - fp.x) * e, y: fp.y + (tp.y - fp.y) * e }
      }),
      rawPts: tr.rawPts,
      isKey: tr.isKey,
      score: tr.score,
      alpha: tr.fromAlpha + (tr.toAlpha - tr.fromAlpha) * e,
      exiting: tr.exiting,
    }
  })
}

/// Build an SVG path `d` string for straight segments so `<path>` stays mounted during animation.
export function polylinePathD(pts: AnimPoint[]): string {
  if (pts.length < 2) return ''
  let d = `M${pts[0]!.x.toFixed(1)},${pts[0]!.y.toFixed(1)}`
  for (let i = 1; i < pts.length; i++) {
    d += `L${pts[i]!.x.toFixed(1)},${pts[i]!.y.toFixed(1)}`
  }
  return d
}
