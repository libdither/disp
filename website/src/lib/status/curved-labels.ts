/// Smooth monotone cubic spline paths and curved, line-embedded, auto-scaled
/// label placement for every language on the 2D scatter plot.
import type { HvLangRow } from './benchmarks'

export interface Vec2 {
  x: number
  y: number
}

export interface PlotBounds {
  xMin: number
  xMax: number
  yMin: number
  yMax: number
}

export interface CurveInput {
  lang: HvLangRow
  pts: Vec2[]
  rawPts: [number, number][]
  score: number | null
}

export interface LabelSample {
  x: number
  y: number
  r: number
}

export interface CurvedLabelLayout {
  lang: HvLangRow
  text: string
  score: number | null
  prominence: number
  frontLayer: number
  isParetoFront: boolean
  mode: 'curved' | 'point'
  pathId: string
  pathD: string
  startOffsetPct: number
  x: number
  y: number
  anchor: 'start' | 'middle' | 'end'
  fontSize: number
  normalOffset: number
  samples: LabelSample[]
  collided: boolean
}

export interface LangVisualMeta {
  prominence: number
  frontLayer: number
  isParetoFront: boolean
  /// 0 = full vivid family color, up to ~0.86 = heavily greyed-out background context
  greyMix: number
  /// 0..1 local spatial crowding on the active plot viewport
  clutter: number
  /// 0..1 age-based de-emphasis (modulated by mainstream importance)
  ageFactor: number
  year: number
}

export interface CurvedPlotLayout {
  curvePaths: Map<string, string>
  prominenceByLang: Map<string, LangVisualMeta>
  labels: CurvedLabelLayout[]
}

export interface CurvedPlotLayoutOptions {
  curves: CurveInput[]
  bounds: PlotBounds
  phone: boolean
  xBetterHigh: boolean
  yBetterHigh: boolean
  zoomFactor?: number
  showIdeal?: boolean
  includeScore?: boolean
}

export function curvedPlotLayoutKey(opts: CurvedPlotLayoutOptions): string {
  const { curves, bounds, phone, xBetterHigh, yBetterHigh, zoomFactor = 1, showIdeal = false, includeScore = true } = opts
  const head = [
    phone ? '1' : '0',
    xBetterHigh ? '1' : '0',
    yBetterHigh ? '1' : '0',
    showIdeal ? '1' : '0',
    includeScore ? '1' : '0',
    zoomFactor.toFixed(3),
    bounds.xMin.toFixed(1),
    bounds.xMax.toFixed(1),
    bounds.yMin.toFixed(1),
    bounds.yMax.toFixed(1),
  ].join(',')
  const body = curves
    .map(
      c =>
        `${c.lang.id}:${c.score == null ? '' : c.score.toFixed(2)}:${c.pts.map(p => `${p.x.toFixed(1)},${p.y.toFixed(1)}`).join(';')}:${c.rawPts.map(r => `${r[0].toFixed(4)},${r[1].toFixed(4)}`).join(';')}`,
    )
    .join('|')
  return `${head}#${body}`
}

/// Bounded LRU cache for `computeCurvedPlotLayout` so rapid Cold/Warm toggles and preset
/// revisits reuse exact collision layouts in O(1) without recomputing spline placement.
export function createCurvedLayoutCache(maxEntries = 12): {
  peek: (opts: CurvedPlotLayoutOptions) => CurvedPlotLayout | null
  get: (opts: CurvedPlotLayoutOptions) => CurvedPlotLayout
  size: () => number
} {
  const cache = new Map<string, CurvedPlotLayout>()
  const touch = (key: string, val: CurvedPlotLayout) => {
    cache.delete(key)
    cache.set(key, val)
    if (cache.size > maxEntries) {
      const oldest = cache.keys().next().value
      if (oldest !== undefined) cache.delete(oldest)
    }
  }
  return {
    peek(opts) {
      const key = curvedPlotLayoutKey(opts)
      const hit = cache.get(key)
      if (!hit) return null
      touch(key, hit)
      return hit
    },
    get(opts) {
      const key = curvedPlotLayoutKey(opts)
      const hit = cache.get(key)
      if (hit) {
        touch(key, hit)
        return hit
      }
      const computed = computeCurvedPlotLayout(opts)
      touch(key, computed)
      return computed
    },
    size: () => cache.size,
  }
}

/// Real-world familiarity prior (0..1) used alongside active-chart Pareto non-domination
/// to build a clear visual hierarchy without hiding any language.
const LANG_POPULARITY: Record<string, number> = {
  // Tier A: ubiquitous mainstream anchors
  c: 1.0,
  cpp: 0.96,
  python: 1.0,
  javascript: 1.0,
  typescript: 0.94,
  java: 0.96,
  csharp: 0.92,
  go: 0.95,
  rust: 0.96,
  swift: 0.84,
  // Tier B: widely known systems, scripting, FP & prover landmarks
  zig: 0.78,
  kotlin: 0.76,
  php: 0.74,
  ruby: 0.74,
  dart: 0.68,
  lua: 0.66,
  julia: 0.64,
  haskell: 0.64,
  ocaml: 0.6,
  nim: 0.62,
  elixir: 0.6,
  perl: 0.56,
  lean4: 0.68,
  dafny: 0.56,
  verus: 0.54,
  // Tier C: specialist / historical / research languages
  fsharp: 0.44,
  fortran: 0.44,
  ada: 0.4,
  d: 0.38,
  crystal: 0.38,
  odin: 0.42,
  commonlisp: 0.42,
  scheme: 0.38,
  gleam: 0.42,
  cakeml: 0.28,
  blood: 0.26,
  omega: 0.24,
  rattle: 0.24,
  bend2: 0.26,
}

/// First-appearance year for each language, used alongside mainstream importance and local
/// plot crowding to variably grey out older/cluttered/less-prominent background languages.
export const LANG_YEAR: Record<string, number> = {
  fortran: 1957,
  commonlisp: 1984,
  c: 1972,
  scheme: 1975,
  ada: 1980,
  cpp: 1985,
  erlang: 1986,
  perl: 1987,
  haskell: 1990,
  python: 1991,
  lua: 1993,
  java: 1995,
  javascript: 1995,
  php: 1995,
  ruby: 1995,
  ocaml: 1996,
  csharp: 2000,
  d: 2001,
  fsharp: 2005,
  nim: 2008,
  go: 2009,
  dafny: 2009,
  rust: 2010,
  kotlin: 2011,
  dart: 2011,
  elixir: 2011,
  julia: 2012,
  typescript: 2012,
  lean4: 2021,
  swift: 2014,
  crystal: 2014,
  cakeml: 2014,
  odin: 2016,
  zig: 2016,
  gleam: 2016,
  verus: 2022,
  blood: 2023,
  omega: 2024,
  rattle: 2024,
  bend2: 2025,
  'disp-today': 2025,
  'disp-ideal': 2025,
}

/// NSGA-II non-dominated sorting over plotted curves in raw data coordinates.
/// Front 0 = strictly Pareto-undominated on the currently displayed axes.
export function computeParetoLayers(
  curves: { lang: HvLangRow; rawPts: [number, number][] }[],
  xBetterHigh: boolean,
  yBetterHigh: boolean,
): Map<string, number> {
  const layers = new Map<string, number>()
  const active = curves.filter(c => !c.lang.isIdeal && c.rawPts.length > 0)
  const dom = (a: [number, number], b: [number, number]): boolean => {
    const bx = xBetterHigh ? a[0] >= b[0] : a[0] <= b[0]
    const by = yBetterHigh ? a[1] >= b[1] : a[1] <= b[1]
    if (!bx || !by) return false
    const sx = xBetterHigh ? a[0] > b[0] : a[0] < b[0]
    const sy = yBetterHigh ? a[1] > b[1] : a[1] < b[1]
    return sx || sy
  }

  let remaining = active
  let layer = 0
  while (remaining.length > 0) {
    const front: typeof remaining = []
    const next: typeof remaining = []
    for (let i = 0; i < remaining.length; i++) {
      const ci = remaining[i]!
      // Undominated if at least one point on ci is not dominated by any point of any other remaining language
      let undominated = false
      for (const p of ci.rawPts) {
        let pDom = false
        for (let j = 0; j < remaining.length; j++) {
          if (i === j) continue
          const cj = remaining[j]!
          for (const q of cj.rawPts) {
            if (dom(q, p)) {
              pDom = true
              break
            }
          }
          if (pDom) break
        }
        if (!pDom) {
          undominated = true
          break
        }
      }
      if (undominated) front.push(ci)
      else next.push(ci)
    }
    if (front.length === 0) {
      for (const c of remaining) layers.set(c.lang.id, layer)
      break
    }
    for (const c of front) layers.set(c.lang.id, layer)
    remaining = next
    layer++
  }
  return layers
}

/// Compute 0..1 local spatial crowding per language in normalized plot coordinates.
/// Curves packed tightly inside a dense cluster score near 1; isolated curves in open
/// whitespace score near 0. Zooming spreads points apart, naturally lowering clutter.
export function computeLocalClutter(curves: CurveInput[], bounds: PlotBounds): Map<string, number> {
  const out = new Map<string, number>()
  const w = Math.max(1, bounds.xMax - bounds.xMin)
  const h = Math.max(1, bounds.yMax - bounds.yMin)
  const inBounds = (p: Vec2) =>
    p.x >= bounds.xMin - 8 && p.x <= bounds.xMax + 8 && p.y >= bounds.yMin - 8 && p.y <= bounds.yMax + 8

  // Normalized visible points per curve (subsample to <= 7 points per curve for fast O(N^2) with N<=40)
  const normPts: { id: string; pts: [number, number][] }[] = []
  for (const c of curves) {
    if (c.lang.isIdeal || c.pts.length === 0) continue
    const vis = c.pts.filter(inBounds)
    const src = vis.length > 0 ? vis : c.pts
    const step = Math.max(1, Math.floor(src.length / 7))
    const pts: [number, number][] = []
    for (let i = 0; i < src.length; i += step) {
      pts.push([(src[i]!.x - bounds.xMin) / w, (src[i]!.y - bounds.yMin) / h])
    }
    if (src.length > 1) {
      const last = src[src.length - 1]!
      pts.push([(last.x - bounds.xMin) / w, (last.y - bounds.yMin) / h])
    }
    normPts.push({ id: c.lang.id, pts })
  }

  const sigmaSq = 0.095 * 0.095
  for (let i = 0; i < normPts.length; i++) {
    const a = normPts[i]!
    let density = 0
    for (let j = 0; j < normPts.length; j++) {
      if (i === j) continue
      const b = normPts[j]!
      let minD2 = Infinity
      for (let pi = 0; pi < a.pts.length; pi++) {
        const [ax, ay] = a.pts[pi]!
        for (let pj = 0; pj < b.pts.length; pj++) {
          const [bx, by] = b.pts[pj]!
          const dx = ax - bx
          const dy = ay - by
          const d2 = dx * dx + dy * dy
          if (d2 < minD2) minD2 = d2
        }
      }
      density += Math.exp(-minD2 / sigmaSq)
    }
    out.set(a.id, clamp(density / 5.5, 0, 1))
  }
  return out
}

export const DEEMPHASIS_WEIGHTS = {
  unimportance: 0.42,
  age: 0.34,
  clutter: 0.24,
  ageRefYear: 2014,
  paretoScale: 0.52,
} as const

/// Compute visual prominence and variable greying-out (`greyMix` in 0..0.94) from
/// mainstream unimportance, Pareto front standing, language age, and local plot crowding.
export function computeLanguageDeemphasis(opts: {
  lang: HvLangRow
  frontLayer: number
  clutter: number
  zoomFactor?: number
}): LangVisualMeta {
  const { lang, frontLayer, clutter, zoomFactor = 1 } = opts
  const year = LANG_YEAR[lang.id] ?? 2005
  const isParetoFront = !lang.isIdeal && frontLayer === 0
  if (lang.isDisp) {
    return { prominence: 1.0, frontLayer, isParetoFront, greyMix: 0, clutter, ageFactor: 0, year }
  }
  const pop = LANG_POPULARITY[lang.id] ?? 0.25
  const pareto = Math.exp(-frontLayer * 0.46)
  const blended = 0.56 * pop + 0.44 * pareto
  const frontBoost = frontLayer === 0 ? 0.88 : frontLayer === 1 ? 0.64 : 0
  const prominence = clamp(Math.max(blended, frontBoost), 0.18, 0.98)

  const unimportance = 1 - pop
  // Older languages ramp up smoothly before ~2014, modulated by mainstream importance so
  // iconic anchors (C, C++, Python, JS) keep a light patina while legacy niche languages fade clearly.
  const rawAge = clamp((DEEMPHASIS_WEIGHTS.ageRefYear - year) / 42, 0, 1)
  const ageFactor = rawAge * (1 - 0.55 * pop)

  // Weighted greying-out: unimportance + age + local spatial crowding (crowded niche curves fade most;
  // isolated curves in open whitespace remain clearer).
  let desatRaw =
    DEEMPHASIS_WEIGHTS.unimportance * unimportance +
    DEEMPHASIS_WEIGHTS.age * ageFactor +
    DEEMPHASIS_WEIGHTS.clutter * clutter * (0.35 + 0.65 * unimportance)
  if (isParetoFront) desatRaw *= DEEMPHASIS_WEIGHTS.paretoScale
  // Zooming in spreads clusters apart and lifts background greying so inspected regions come alive.
  const zoomLift = clamp(Math.log2(Math.max(1, zoomFactor)) * 0.26, 0, 0.72)
  const greyMix = clamp(desatRaw * 1.15 * (1 - zoomLift), 0, 0.94)

  return { prominence, frontLayer, isParetoFront, greyMix, clutter, ageFactor, year }
}

interface CubicSeg {
  p0: Vec2
  c1: Vec2
  c2: Vec2
  p1: Vec2
}

interface SplineSample {
  s: number
  x: number
  y: number
  tx: number
  ty: number
}

interface SampledSpline {
  pts: Vec2[]
  segs: CubicSeg[]
  d: string
  samples: SplineSample[]
  dotS: number[]
  totalLen: number
  firstClampedDir: Vec2
  lastClampedDir: Vec2
  minX: number
  maxX: number
  minY: number
  maxY: number
}

/// Concise, unmistakable language name (with ranking score) for line-embedded labels.
export function curveLabelName(
  lang: HvLangRow,
  score: number | null,
  compact = false,
  showIdeal = false,
  includeScore = true,
): string {
  let base: string
  if (lang.id === 'disp-today') base = compact || !showIdeal ? 'Disp' : 'Disp (today)'
  else if (lang.id === 'disp-ideal') base = compact ? 'Disp goal' : 'Disp (goal)'
  else if (lang.id === 'lua') base = 'Lua'
  else if (lang.id === 'python') base = 'Python'
  else if (lang.id === 'scheme') base = 'Scheme'
  else if (lang.id === 'javascript') base = compact ? 'JS' : 'JavaScript'
  else if (lang.id === 'typescript') base = compact ? 'TS' : 'TypeScript'
  else if (lang.id === 'commonlisp') base = compact ? 'CLisp' : 'Common Lisp'
  else base = lang.label.replace(/\s*\([^)]*\)\s*$/, '').trim() || lang.label

  if (includeScore && score != null && Number.isFinite(score)) {
    return `${base} (${score.toFixed(0)})`
  }
  return base
}

function dedupePts(pts: Vec2[]): Vec2[] {
  const out: Vec2[] = []
  for (const p of pts) {
    const prev = out[out.length - 1]
    if (!prev || Math.hypot(p.x - prev.x, p.y - prev.y) > 0.25) {
      out.push(p)
    }
  }
  return out
}

function clamp(v: number, lo: number, hi: number): number {
  return Math.max(lo, Math.min(hi, v))
}

function fmtN(v: number): string {
  return v.toFixed(1)
}

/// Build a smooth monotone-clamped cubic Bezier spline that passes exactly through
/// every vertex without overshoot.
function buildSmoothSpline(rawPts: Vec2[]): SampledSpline {
  const pts = dedupePts(rawPts)
  const n = pts.length
  if (n === 0) {
    return {
      pts: [], segs: [], d: '', samples: [], dotS: [], totalLen: 0,
      firstClampedDir: { x: 1, y: 0 }, lastClampedDir: { x: 1, y: 0 },
      minX: 0, maxX: 0, minY: 0, maxY: 0,
    }
  }
  if (n === 1) {
    const p = pts[0]!
    return {
      pts,
      segs: [],
      d: `M ${fmtN(p.x)} ${fmtN(p.y)}`,
      samples: [{ s: 0, x: p.x, y: p.y, tx: 1, ty: 0 }],
      dotS: [0],
      totalLen: 0,
      firstClampedDir: { x: 1, y: 0 },
      lastClampedDir: { x: 1, y: 0 },
      minX: p.x, maxX: p.x, minY: p.y, maxY: p.y,
    }
  }

  const segs: CubicSeg[] = []
  const chordU: Vec2[] = []
  const chordH: number[] = []
  for (let i = 0; i < n - 1; i++) {
    const a = pts[i]!
    const b = pts[i + 1]!
    const dx = b.x - a.x
    const dy = b.y - a.y
    const h = Math.max(1e-6, Math.hypot(dx, dy))
    chordH.push(h)
    chordU.push({ x: dx / h, y: dy / h })
  }

  const tangents: Vec2[] = new Array(n)
  tangents[0] = chordU[0]!
  tangents[n - 1] = chordU[n - 2]!
  for (let i = 1; i < n - 1; i++) {
    const u0 = chordU[i - 1]!
    const u1 = chordU[i]!
    const vx = u0.x + u1.x
    const vy = u0.y + u1.y
    const m = Math.hypot(vx, vy)
    tangents[i] = m > 1e-6 ? { x: vx / m, y: vy / m } : u1
  }

  for (let i = 0; i < n - 1; i++) {
    const p0 = pts[i]!
    const p1 = pts[i + 1]!
    const h = chordH[i]!
    const handle = h * 0.32
    const t0 = tangents[i]!
    const t1 = tangents[i + 1]!
    const minX = Math.min(p0.x, p1.x)
    const maxX = Math.max(p0.x, p1.x)
    const minY = Math.min(p0.y, p1.y)
    const maxY = Math.max(p0.y, p1.y)
    const c1: Vec2 = {
      x: clamp(p0.x + t0.x * handle, minX, maxX),
      y: clamp(p0.y + t0.y * handle, minY, maxY),
    }
    const c2: Vec2 = {
      x: clamp(p1.x - t1.x * handle, minX, maxX),
      y: clamp(p1.y - t1.y * handle, minY, maxY),
    }
    segs.push({ p0, c1, c2, p1 })
  }

  const dParts: string[] = [`M ${fmtN(pts[0]!.x)} ${fmtN(pts[0]!.y)}`]
  for (const s of segs) {
    dParts.push(`C ${fmtN(s.c1.x)} ${fmtN(s.c1.y)} ${fmtN(s.c2.x)} ${fmtN(s.c2.y)} ${fmtN(s.p1.x)} ${fmtN(s.p1.y)}`)
  }
  const d = dParts.join(' ')

  const SUBS = 14
  const samples: SplineSample[] = []
  const dotS: number[] = [0]
  let accS = 0

  for (let si = 0; si < segs.length; si++) {
    const seg = segs[si]!
    const startK = si === 0 ? 0 : 1
    for (let k = startK; k <= SUBS; k++) {
      const t = k / SUBS
      const mt = 1 - t
      const x = mt * mt * mt * seg.p0.x + 3 * mt * mt * t * seg.c1.x + 3 * mt * t * t * seg.c2.x + t * t * t * seg.p1.x
      const y = mt * mt * mt * seg.p0.y + 3 * mt * mt * t * seg.c1.y + 3 * mt * t * t * seg.c2.y + t * t * t * seg.p1.y
      let dx =
        3 * mt * mt * (seg.c1.x - seg.p0.x) +
        6 * mt * t * (seg.c2.x - seg.c1.x) +
        3 * t * t * (seg.p1.x - seg.c2.x)
      let dy =
        3 * mt * mt * (seg.c1.y - seg.p0.y) +
        6 * mt * t * (seg.c2.y - seg.c1.y) +
        3 * t * t * (seg.p1.y - seg.c2.y)
      const dm = Math.hypot(dx, dy)
      if (dm > 1e-6) {
        dx /= dm
        dy /= dm
      } else {
        dx = chordU[si]!.x
        dy = chordU[si]!.y
      }
      const prev = samples[samples.length - 1]
      if (prev) accS += Math.hypot(x - prev.x, y - prev.y)
      samples.push({ s: accS, x, y, tx: dx, ty: dy })
    }
    dotS.push(accS)
  }

  let minX = Infinity
  let maxX = -Infinity
  let minY = Infinity
  let maxY = -Infinity
  for (let i = 0; i < samples.length; i++) {
    const sm = samples[i]!
    if (sm.x < minX) minX = sm.x
    if (sm.x > maxX) maxX = sm.x
    if (sm.y < minY) minY = sm.y
    if (sm.y > maxY) maxY = sm.y
  }
  const f0 = samples[0]!
  const f1 = samples[samples.length - 1]!
  const fc = clampTangentAngle(f0.tx, f0.ty, 0.36)
  const lc = clampTangentAngle(f1.tx, f1.ty, 0.36)
  return {
    pts, segs, d, samples, dotS, totalLen: accS,
    firstClampedDir: { x: fc.tx, y: fc.ty },
    lastClampedDir: { x: lc.tx, y: lc.ty },
    minX, maxX, minY, maxY,
  }
}

/// Public helper for rendering smooth monotone cubic curves on the 2D scatter SVG.
export function smoothCurvePath(pts: Vec2[]): string {
  return buildSmoothSpline(pts).d
}

function clampTangentAngle(tx: number, ty: number, maxRad: number): { tx: number; ty: number } {
  const ang = Math.atan2(ty, tx)
  const clamped = clamp(ang, -maxRad, maxRad)
  return { tx: Math.cos(clamped), ty: Math.sin(clamped) }
}

function evalSplineAt(sp: SampledSpline, s: number, clampExtAngle = false): SplineSample {
  const arr = sp.samples
  if (arr.length === 0) return { s: 0, x: 0, y: 0, tx: 1, ty: 0 }
  if (arr.length === 1) return arr[0]!
  const first = arr[0]!
  const last = arr[arr.length - 1]!
  const shouldClamp = clampExtAngle || sp.totalLen < 16
  if (s <= 0) {
    const dirX = shouldClamp ? sp.firstClampedDir.x : first.tx
    const dirY = shouldClamp ? sp.firstClampedDir.y : first.ty
    return {
      s,
      x: first.x + dirX * s,
      y: first.y + dirY * s,
      tx: dirX,
      ty: dirY,
    }
  }
  if (s >= sp.totalLen) {
    const extra = s - sp.totalLen
    const dirX = shouldClamp ? sp.lastClampedDir.x : last.tx
    const dirY = shouldClamp ? sp.lastClampedDir.y : last.ty
    return {
      s,
      x: last.x + dirX * extra,
      y: last.y + dirY * extra,
      tx: dirX,
      ty: dirY,
    }
  }
  // Binary search in monotonic arc-length table
  let lo = 0
  let hi = arr.length - 1
  while (lo + 1 < hi) {
    const mid = (lo + hi) >> 1
    if (arr[mid]!.s <= s) lo = mid
    else hi = mid
  }
  const a = arr[lo]!
  const b = arr[hi]!
  const span = Math.max(1e-6, b.s - a.s)
  const frac = (s - a.s) / span
  let tx = a.tx + (b.tx - a.tx) * frac
  let ty = a.ty + (b.ty - a.ty) * frac
  const tm = Math.hypot(tx, ty)
  if (tm > 1e-6) {
    tx /= tm
    ty /= tm
  } else {
    tx = a.tx
    ty = a.ty
  }
  return {
    s,
    x: a.x + (b.x - a.x) * frac,
    y: a.y + (b.y - a.y) * frac,
    tx,
    ty,
  }
}

/// Build an SVG path for `<textPath>` that follows `sp`, optionally extending tangentially
/// at the ends for ultra-short curves and/or shifting smoothly along the curve normal.
function buildCarrierPath(
  sp: SampledSpline,
  sStart: number,
  sEnd: number,
  normalOffset: number,
): { pathD: string; pathLen: number; startS: number } {
  const needsExtLeft = sStart < -0.5
  const needsExtRight = sEnd > sp.totalLen + 0.5

  if (Math.abs(normalOffset) < 0.1 && !needsExtLeft && !needsExtRight) {
    return { pathD: sp.d, pathLen: sp.totalLen, startS: 0 }
  }

  if (Math.abs(normalOffset) < 0.1) {
    // Exact Bezier curve in the middle, smooth angle-clamped tangent extensions at ends
    const leftExt = needsExtLeft ? evalSplineAt(sp, sStart, true) : null
    const rightExt = needsExtRight ? evalSplineAt(sp, sEnd, true) : null
    const parts: string[] = []
    if (leftExt) {
      parts.push(`M ${fmtN(leftExt.x)} ${fmtN(leftExt.y)} L ${fmtN(sp.pts[0]!.x)} ${fmtN(sp.pts[0]!.y)}`)
    } else {
      parts.push(`M ${fmtN(sp.pts[0]!.x)} ${fmtN(sp.pts[0]!.y)}`)
    }
    for (const seg of sp.segs) {
      parts.push(`C ${fmtN(seg.c1.x)} ${fmtN(seg.c1.y)} ${fmtN(seg.c2.x)} ${fmtN(seg.c2.y)} ${fmtN(seg.p1.x)} ${fmtN(seg.p1.y)}`)
    }
    if (rightExt) {
      parts.push(`L ${fmtN(rightExt.x)} ${fmtN(rightExt.y)}`)
    }
    const startS = needsExtLeft ? sStart : 0
    const endS = needsExtRight ? sEnd : sp.totalLen
    return { pathD: parts.join(' '), pathLen: Math.max(1e-3, endS - startS), startS }
  }

  // Smoothly offset curve along unit normal (-ty, tx)
  const startS = Math.min(0, sStart)
  const endS = Math.max(sp.totalLen, sEnd)
  const span = Math.max(1, endS - startS)
  const steps = clamp(Math.ceil(span / 8), 4, 32)
  const shifted: Vec2[] = []
  for (let i = 0; i <= steps; i++) {
    const s = startS + (span * i) / steps
    const ev = evalSplineAt(sp, s, true)
    shifted.push({
      x: ev.x - ev.ty * normalOffset,
      y: ev.y + ev.tx * normalOffset,
    })
  }
  const offsetSpline = buildSmoothSpline(shifted)
  return { pathD: offsetSpline.d, pathLen: Math.max(1e-3, offsetSpline.totalLen), startS }
}

function orientLeftToRight(pts: Vec2[]): Vec2[] {
  if (pts.length < 2) return pts
  const first = pts[0]!
  const last = pts[pts.length - 1]!
  const dx = last.x - first.x
  if (dx < -0.5 || (Math.abs(dx) <= 0.5 && last.y > first.y)) {
    return [...pts].reverse()
  }
  return pts
}

function clipSegmentToBox(
  x0: number,
  y0: number,
  x1: number,
  y1: number,
  minX: number,
  maxX: number,
  minY: number,
  maxY: number,
): [number, number] | null {
  let t0 = 0
  let t1 = 1
  const dx = x1 - x0
  const dy = y1 - y0
  const checks: [number, number][] = [
    [-dx, x0 - minX],
    [dx, maxX - x0],
    [-dy, y0 - minY],
    [dy, maxY - y0],
  ]
  for (const [p, q] of checks) {
    if (Math.abs(p) < 1e-12) {
      if (q < 0) return null
    } else {
      const r = q / p
      if (p < 0) {
        if (r > t1) return null
        if (r > t0) t0 = r
      } else {
        if (r < t0) return null
        if (r < t1) t1 = r
      }
    }
  }
  return t0 <= t1 ? [t0, t1] : null
}

function visibleArcInterval(sp: SampledSpline, b: PlotBounds): [number, number] | null {
  const pad = 2
  const minX = b.xMin - pad
  const maxX = b.xMax + pad
  const minY = b.yMin - pad
  const maxY = b.yMax + pad
  let firstS: number | null = null
  let lastS: number | null = null

  if (sp.samples.length === 1) {
    const sm = sp.samples[0]!
    if (sm.x >= minX && sm.x <= maxX && sm.y >= minY && sm.y <= maxY) return [sm.s, sm.s]
    return null
  }
  for (let i = 1; i < sp.samples.length; i++) {
    const a = sp.samples[i - 1]!
    const c = sp.samples[i]!
    const clipped = clipSegmentToBox(a.x, a.y, c.x, c.y, minX, maxX, minY, maxY)
    if (!clipped) continue
    const s0 = a.s + clipped[0] * (c.s - a.s)
    const s1 = a.s + clipped[1] * (c.s - a.s)
    if (firstS == null || s0 < firstS) firstS = s0
    if (lastS == null || s1 > lastS) lastS = s1
  }
  if (firstS == null || lastS == null) return null
  return [firstS, lastS]
}

function estimateLabelWidth(text: string, fontSize: number): number {
  // JetBrains Mono glyph advance (~0.60em) + slight letter-spacing + thin padding around ends
  return (text.length + 0.9) * fontSize * 0.625
}

function sampleCurvedCandidate(
  sp: SampledSpline,
  centerS: number,
  labelW: number,
  fontSize: number,
  normalOffset: number,
): LabelSample[] {
  const r = fontSize * 0.52
  const k = clamp(Math.ceil(labelW / Math.max(4.5, fontSize * 0.9)) + 1, 3, 9)
  const half = Math.max(0, labelW * 0.5 - r * 0.45)
  const out: LabelSample[] = []
  for (let i = 0; i < k; i++) {
    const frac = k === 1 ? 0.5 : i / (k - 1)
    const s = centerS - half + frac * 2 * half
    const ev = evalSplineAt(sp, s, true)
    out.push({
      x: ev.x - ev.ty * normalOffset,
      y: ev.y + ev.tx * normalOffset,
      r,
    })
  }
  return out
}

function samplePointCandidate(
  x: number,
  y: number,
  anchor: 'start' | 'middle' | 'end',
  labelW: number,
  fontSize: number,
): LabelSample[] {
  const r = fontSize * 0.52
  const x0 = anchor === 'start' ? x : anchor === 'end' ? x - labelW : x - labelW / 2
  const k = clamp(Math.ceil(labelW / Math.max(3.5, fontSize * 0.72)) + 1, 3, 12)
  const pad = Math.min(labelW * 0.25, r * 0.55)
  const span = Math.max(0, labelW - 2 * pad)
  const out: LabelSample[] = []
  for (let i = 0; i < k; i++) {
    const frac = k === 1 ? 0.5 : i / (k - 1)
    out.push({ x: x0 + pad + frac * span, y: y - fontSize * 0.12, r })
  }
  return out
}

interface PlacedEntry {
  minX: number
  maxX: number
  minY: number
  maxY: number
  samples: LabelSample[]
}

function makePlacedEntry(samples: LabelSample[]): PlacedEntry {
  let minX = Infinity
  let maxX = -Infinity
  let minY = Infinity
  let maxY = -Infinity
  for (let i = 0; i < samples.length; i++) {
    const s = samples[i]!
    const pad = s.r + 1.5
    if (s.x - pad < minX) minX = s.x - pad
    if (s.x + pad > maxX) maxX = s.x + pad
    if (s.y - pad < minY) minY = s.y - pad
    if (s.y + pad > maxY) maxY = s.y + pad
  }
  return { minX, maxX, minY, maxY, samples }
}

function boundsPenalty(samples: LabelSample[], b: PlotBounds): number {
  let pen = 0
  for (let i = 0; i < samples.length; i++) {
    const s = samples[i]!
    if (s.x - s.r < b.xMin + 1) pen += (b.xMin + 1 - (s.x - s.r)) * 900
    if (s.x + s.r > b.xMax - 1) pen += (s.x + s.r - (b.xMax - 1)) * 900
    if (s.y - s.r < b.yMin + 1) pen += (b.yMin + 1 - (s.y - s.r)) * 900
    if (s.y + s.r > b.yMax - 1) pen += (s.y + s.r - (b.yMax - 1)) * 900
  }
  return pen
}

function labelOverlapPenalty(
  samples: LabelSample[],
  cMinX: number,
  cMaxX: number,
  cMinY: number,
  cMaxY: number,
  placed: PlacedEntry[],
): { penalty: number; collided: boolean } {
  let pen = 0
  let collided = false
  for (let pIdx = 0; pIdx < placed.length; pIdx++) {
    const other = placed[pIdx]!
    if (cMaxX < other.minX || cMinX > other.maxX || cMaxY < other.minY || cMinY > other.maxY) continue
    const oSamples = other.samples
    for (let i = 0; i < samples.length; i++) {
      const a = samples[i]!
      for (let j = 0; j < oSamples.length; j++) {
        const b = oSamples[j]!
        const dx = a.x - b.x
        const dy = a.y - b.y
        const need = a.r + b.r + 1.35
        const dSq = dx * dx + dy * dy
        if (dSq < need * need) {
          const d = Math.sqrt(dSq)
          const ov = need - d
          pen += 420 * ov * ov + 90 * ov
          if (d < a.r + b.r + 0.3) collided = true
        }
      }
    }
  }
  return { penalty: pen, collided }
}

function dotPenalty(
  samples: LabelSample[],
  cMinX: number,
  cMaxX: number,
  cMinY: number,
  cMaxY: number,
  ownDots: Vec2[],
  otherDots: Vec2[],
): { penalty: number; dotHit: boolean } {
  let pen = 0
  let dotHit = false
  const padOwn = 4.5
  for (let dIdx = 0; dIdx < ownDots.length; dIdx++) {
    const d = ownDots[dIdx]!
    if (d.x < cMinX - padOwn || d.x > cMaxX + padOwn || d.y < cMinY - padOwn || d.y > cMaxY + padOwn) continue
    for (let i = 0; i < samples.length; i++) {
      const s = samples[i]!
      const need = s.r + 2.7
      const dx = s.x - d.x
      const dy = s.y - d.y
      const dSq = dx * dx + dy * dy
      if (dSq < need * need) {
        const dist = Math.sqrt(dSq)
        const ov = need - dist
        pen += 220 * ov * ov + 110 * ov
        if (dist < s.r + 1.8) dotHit = true
      }
    }
  }
  const padOther = 4.2
  for (let dIdx = 0; dIdx < otherDots.length; dIdx++) {
    const d = otherDots[dIdx]!
    if (d.x < cMinX - padOther || d.x > cMaxX + padOther || d.y < cMinY - padOther || d.y > cMaxY + padOther) continue
    for (let i = 0; i < samples.length; i++) {
      const s = samples[i]!
      const need = s.r + 2.5
      const dx = s.x - d.x
      const dy = s.y - d.y
      const dSq = dx * dx + dy * dy
      if (dSq < need * need) {
        const dist = Math.sqrt(dSq)
        const ov = need - dist
        pen += 190 * ov * ov + 95 * ov
        if (dist < s.r + 1.6) dotHit = true
      }
    }
  }
  return { penalty: pen, dotHit }
}

function otherCurvesPenalty(
  samples: LabelSample[],
  cMinX: number,
  cMaxX: number,
  cMinY: number,
  cMaxY: number,
  otherCurvePts: Vec2[],
): number {
  let pen = 0
  const pad = 2.0
  for (let pIdx = 0; pIdx < otherCurvePts.length; pIdx++) {
    const p = otherCurvePts[pIdx]!
    if (p.x < cMinX - pad || p.x > cMaxX + pad || p.y < cMinY - pad || p.y > cMaxY + pad) continue
    for (let i = 0; i < samples.length; i++) {
      const s = samples[i]!
      const need = s.r + 1.6
      const dx = s.x - p.x
      const dy = s.y - p.y
      if (dx * dx + dy * dy < need * need) pen += 3.2
    }
  }
  return pen
}

function sampleBounds(samples: LabelSample[]): [number, number, number, number] {
  let minX = Infinity
  let maxX = -Infinity
  let minY = Infinity
  let maxY = -Infinity
  for (let i = 0; i < samples.length; i++) {
    const s = samples[i]!
    const pad = s.r + 1.5
    if (s.x - pad < minX) minX = s.x - pad
    if (s.x + pad > maxX) maxX = s.x + pad
    if (s.y - pad < minY) minY = s.y - pad
    if (s.y + pad > maxY) maxY = s.y + pad
  }
  return [minX, maxX, minY, maxY]
}

interface PreparedCurve {
  idx: number
  curve: CurveInput
  text: string
  spline: SampledSpline
  visInterval: [number, number] | null
  isMulti: boolean
  isFocus: boolean
  prominence: number
  frontLayer: number
  isParetoFront: boolean
  idealFs: number
  minFs: number
  constraintRatio: number
}

/// Compute smooth curve paths + curved, line-embedded, prominence-prioritized label layout
/// for all visible languages.
export function computeCurvedPlotLayout(opts: CurvedPlotLayoutOptions): CurvedPlotLayout {
  const { curves, bounds, phone, xBetterHigh, yBetterHigh, zoomFactor = 1, showIdeal = false, includeScore = true } = opts
  const curvePaths = new Map<string, string>()
  const prominenceByLang = new Map<string, LangVisualMeta>()

  const frontLayers = computeParetoLayers(curves, xBetterHigh, yBetterHigh)
  const localClutter = computeLocalClutter(curves, bounds)
  const zoomBoost = Math.min(1.22, 1 + Math.max(0, zoomFactor - 1) * 0.08)
  const plotW = Math.max(1, bounds.xMax - bounds.xMin)
  // Smoothly scale font targets when rendering on wide fullscreen canvases (~1300px) while
  // preserving compact sizing on 700px layouts and mobile screens.
  const canvasScale = phone ? 1.0 : clamp(plotW / 740, 1.0, 1.34)

  const prepared: PreparedCurve[] = []
  const allDotsByLang = new Map<string, Vec2[]>()
  const coarsePtsByLang = new Map<string, Vec2[]>()

  for (let ci = 0; ci < curves.length; ci++) {
    const c = curves[ci]!
    const visibleCurveSpline = buildSmoothSpline(c.pts)
    if (c.pts.length >= 2) {
      curvePaths.set(c.lang.id, visibleCurveSpline.d)
    }

    const frontLayer = frontLayers.get(c.lang.id) ?? 99
    const clutter = localClutter.get(c.lang.id) ?? 0
    const meta = computeLanguageDeemphasis({ lang: c.lang, frontLayer, clutter, zoomFactor })
    const { prominence, isParetoFront } = meta
    prominenceByLang.set(c.lang.id, meta)

    const isFocus = c.lang.isDisp
    const text = curveLabelName(c.lang, c.score, phone, showIdeal, includeScore)
    const oriented = orientLeftToRight(c.pts)
    const spline = oriented === c.pts ? visibleCurveSpline : buildSmoothSpline(oriented)
    const isMulti = spline.pts.length >= 2 && spline.totalLen > 0.5
    const visInterval = isMulti ? visibleArcInterval(spline, bounds) : null

    const inViewSingle =
      !isMulti &&
      c.pts.length > 0 &&
      c.pts[0]!.x >= bounds.xMin - 2 &&
      c.pts[0]!.x <= bounds.xMax + 2 &&
      c.pts[0]!.y >= bounds.yMin - 2 &&
      c.pts[0]!.y <= bounds.yMax + 2

    if ((isMulti && !visInterval) || (!isMulti && !inViewSingle)) continue

    allDotsByLang.set(
      c.lang.id,
      c.pts.filter(p => p.x >= bounds.xMin - 4 && p.x <= bounds.xMax + 4 && p.y >= bounds.yMin - 4 && p.y <= bounds.yMax + 4),
    )

    // Coarse curve samples for soft crossing avoidance
    const coarse: Vec2[] = []
    if (isMulti && spline.totalLen > 1) {
      const step = 12
      for (let s = 0; s <= spline.totalLen; s += step) {
        const ev = evalSplineAt(spline, s)
        if (ev.x >= bounds.xMin && ev.x <= bounds.xMax && ev.y >= bounds.yMin && ev.y <= bounds.yMax) {
          coarse.push({ x: ev.x, y: ev.y })
        }
      }
    }
    coarsePtsByLang.set(c.lang.id, coarse)

    // Scale font target smoothly by visual prominence (Pareto front + popularity + Disp) and canvas width
    const baseMax = (phone ? 6.8 + prominence * 3.1 : 5.9 + prominence * 3.2) * canvasScale
    const baseMin = (phone ? 5.2 + prominence * 1.4 : 4.8 + prominence * 1.8) * Math.min(1.36, canvasScale)
    const maxFs = (isFocus ? (phone ? 10.2 : 9.8 * canvasScale) : baseMax) * zoomBoost
    const minFs = isFocus ? (phone ? 7.2 : 7.2 * Math.min(1.36, canvasScale)) : baseMin

    const visLen = visInterval ? Math.max(0, visInterval[1] - visInterval[0]) : 0
    const maxW = estimateLabelWidth(text, maxFs)
    const minW = estimateLabelWidth(text, minFs)

    let idealFs = maxFs
    if (isMulti) {
      if (visLen >= maxW * 1.1) {
        idealFs = maxFs
      } else if (visLen >= minW * 1.0) {
        idealFs = clamp(visLen / ((text.length + 0.9) * 0.625 * 1.04), minFs, maxFs)
      } else {
        idealFs = clamp(minFs + 0.6, minFs, maxFs)
      }
    } else {
      idealFs = maxFs * 0.95
    }

    const constraintRatio = isMulti ? visLen / Math.max(1, minW) : 0.25
    prepared.push({
      idx: ci,
      curve: c,
      text,
      spline,
      visInterval,
      isMulti,
      isFocus,
      prominence,
      frontLayer,
      isParetoFront,
      idealFs,
      minFs,
      constraintRatio,
    })
  }

  // Placement priority: Disp hero -> high prominence (Pareto front & mainstream anchors, constrained-first)
  // -> mid-tier -> background context.
  prepared.sort((a, b) => {
    const tier = (p: PreparedCurve) =>
      p.curve.lang.isDisp ? 0 : p.prominence >= 0.78 ? 1 : p.prominence >= 0.52 ? 2 : 3
    const ta = tier(a)
    const tb = tier(b)
    if (ta !== tb) return ta - tb
    return a.constraintRatio - b.constraintRatio || b.prominence - a.prominence || a.curve.lang.id.localeCompare(b.curve.lang.id)
  })

  const placedByLang = new Map<string, CurvedLabelLayout>()
  const placedEntriesByLang = new Map<string, PlacedEntry>()

  function chooseBestFor(item: PreparedCurve, placedOthers: PlacedEntry[]): CurvedLabelLayout {
    const lid = item.curve.lang.id
    // Pre-filter other dots & coarse curve points to this curve's local neighborhood
    const ownDots = allDotsByLang.get(lid) ?? []
    const padX = Math.max(96, estimateLabelWidth(item.text, item.idealFs) + 28)
    const padY = 56
    const nMinX = item.spline.minX - padX
    const nMaxX = item.spline.maxX + padX
    const nMinY = item.spline.minY - padY
    const nMaxY = item.spline.maxY + padY
    const otherDots: Vec2[] = []
    const otherCurvePts: Vec2[] = []
    for (const [k, pts] of allDotsByLang.entries()) {
      if (k !== lid) {
        for (let i = 0; i < pts.length; i++) {
          const p = pts[i]!
          if (p.x >= nMinX && p.x <= nMaxX && p.y >= nMinY && p.y <= nMaxY) otherDots.push(p)
        }
      }
    }
    for (const [k, pts] of coarsePtsByLang.entries()) {
      if (k !== lid) {
        for (let i = 0; i < pts.length; i++) {
          const p = pts[i]!
          if (p.x >= nMinX && p.x <= nMaxX && p.y >= nMinY && p.y <= nMaxY) otherCurvePts.push(p)
        }
      }
    }
    const nearPlaced: PlacedEntry[] = []
    for (let i = 0; i < placedOthers.length; i++) {
      const pe = placedOthers[i]!
      if (pe.maxX >= nMinX && pe.minX <= nMaxX && pe.maxY >= nMinY && pe.minY <= nMaxY) nearPlaced.push(pe)
    }

    const pathId = `clbl-${item.idx}-${lid.replace(/[^a-zA-Z0-9_-]/g, '_')}`

    if (!item.isMulti) {
      const pt = item.curve.pts[0]!
      const fsLevels = Array.from(
        new Set([+item.idealFs.toFixed(2), +Math.max(item.minFs, item.idealFs * 0.85).toFixed(2), +item.minFs.toFixed(2), +Math.max(4.8, item.minFs - 0.7).toFixed(2)]),
      )
      const offsets: [number, number, 'start' | 'middle' | 'end'][] = [
        [7, 3, 'start'],
        [-7, 3, 'end'],
        [0, -7, 'middle'],
        [0, 12, 'middle'],
        [7, -6, 'start'],
        [-7, -6, 'end'],
        [7, 11, 'start'],
        [-7, 11, 'end'],
        [14, 3, 'start'],
        [-14, 3, 'end'],
        [0, -15, 'middle'],
        [0, 20, 'middle'],
        [14, -10, 'start'],
        [-14, -10, 'end'],
        [14, 15, 'start'],
        [-14, 15, 'end'],
        [0, -23, 'middle'],
        [0, 28, 'middle'],
      ]
      let bestCost = Infinity
      let bestLayout: CurvedLabelLayout | null = null
      for (const fs of fsLevels) {
        const w = estimateLabelWidth(item.text, fs)
        for (const [dx, dy, anchor] of offsets) {
          const lx = pt.x + dx
          const ly = pt.y + dy
          const samples = samplePointCandidate(lx, ly, anchor, w, fs)
          const [cMinX, cMaxX, cMinY, cMaxY] = sampleBounds(samples)
          const bPen = boundsPenalty(samples, bounds)
          const ov = labelOverlapPenalty(samples, cMinX, cMaxX, cMinY, cMaxY, nearPlaced)
          const dPen = dotPenalty(samples, cMinX, cMaxX, cMinY, cMaxY, [], otherDots).penalty
          const shrinkPen = (item.idealFs - fs) * 22
          const distPen = Math.hypot(dx, dy) * 0.45
          const cost = bPen + ov.penalty + dPen + shrinkPen + distPen
          if (cost < bestCost) {
            bestCost = cost
            bestLayout = {
              lang: item.curve.lang,
              text: item.text,
              score: item.curve.score,
              prominence: item.prominence,
              frontLayer: item.frontLayer,
              isParetoFront: item.isParetoFront,
              mode: 'point',
              pathId,
              pathD: '',
              startOffsetPct: 50,
              x: lx,
              y: ly,
              anchor,
              fontSize: fs,
              normalOffset: 0,
              samples,
              collided: ov.collided,
            }
          }
        }
      }
      return bestLayout!
    }

    const sp = item.spline
    const [vis0, vis1] = item.visInterval!
    const visLen = Math.max(0, vis1 - vis0)
    const visMid = (vis0 + vis1) * 0.5

    // Pick the single largest open inter-dot gap fit size so we don't multiply candidate count
    const charWFactor = (item.text.length + 0.9) * 0.625
    let bestGapFit: number | null = null
    for (let k = 0; k < sp.dotS.length - 1; k++) {
      const a = sp.dotS[k]!
      const b = sp.dotS[k + 1]!
      if (b < vis0 || a > vis1) continue
      const gap = Math.min(b, vis1) - Math.max(a, vis0)
      if (gap > 12) {
        const fit = (gap - 7.5) / charWFactor
        if (fit >= item.minFs && fit <= item.idealFs && (bestGapFit == null || fit > bestGapFit)) {
          bestGapFit = +fit.toFixed(2)
        }
      }
    }

    const fsSet = new Set<number>([
      +item.idealFs.toFixed(2),
      +Math.max(item.minFs, item.idealFs * 0.82).toFixed(2),
      +item.minFs.toFixed(2),
      ...(bestGapFit != null ? [bestGapFit] : []),
    ])
    const primaryFsLevels = [...fsSet].sort((a, b) => b - a)

    interface CandResult {
      cost: number
      collided: boolean
      dotHit: boolean
      centerS: number
      fontSize: number
      normalOffset: number
      labelW: number
      samples: LabelSample[]
    }

    const evalPass = (fsLevels: number[], normalOffsets: number[], allowEndContinue: boolean): CandResult => {
      let best: CandResult | null = null
      for (const fs of fsLevels) {
        const labelW = estimateLabelWidth(item.text, fs)
        const halfW = labelW * 0.5
        const centers: number[] = []
        if (visLen >= labelW + 4) {
          const sLo = vis0 + halfW + 2
          const sHi = vis1 - halfW - 2
          const steps = 6
          for (let i = 0; i <= steps; i++) {
            centers.push(sLo + ((sHi - sLo) * i) / steps)
          }
          // Midpoints between consecutive dots nest cleanly with zero dot overlap
          for (let k = 0; k < sp.dotS.length - 1; k++) {
            const mid = (sp.dotS[k]! + sp.dotS[k + 1]!) * 0.5
            if (mid >= sLo && mid <= sHi) centers.push(mid)
          }
        }
        // Always include clean tangential continuation right past endpoints for dense-dot/short curves
        if (allowEndContinue || visLen < labelW + 4) {
          centers.push(
            vis1 + halfW + 5.5,
            vis0 - halfW - 5.5,
            visMid,
          )
        }

        for (const nOff of normalOffsets) {
          const offLinePen = Math.abs(nOff) * 32
          const shrinkPen = Math.max(0, item.idealFs - fs) * 14
          if (best && shrinkPen + offLinePen >= best.cost) continue
          for (const centerS of centers) {
            // Strongly prefer embedding strictly INSIDE the curve whenever an open inter-dot stretch fits;
            // fall back to smooth tangential tip continuation only for packed/ultra-short curves.
            const overLeft = Math.max(0, vis0 - (centerS - halfW))
            const overRight = Math.max(0, centerS + halfW - vis1)
            const spillPen = overLeft > 0.5 || overRight > 0.5 ? 240 + (overLeft + overRight) * 9 : 0
            const centerBias = visLen > 1 ? Math.abs(centerS - visMid) / visLen * 2.5 : 0
            const baseCost = shrinkPen + offLinePen + spillPen + centerBias
            if (best && baseCost >= best.cost) continue

            const samples = sampleCurvedCandidate(sp, centerS, labelW, fs, nOff)
            const bPen = boundsPenalty(samples, bounds)
            if (best && baseCost + bPen >= best.cost) continue

            const [cMinX, cMaxX, cMinY, cMaxY] = sampleBounds(samples)
            const ov = labelOverlapPenalty(samples, cMinX, cMaxX, cMinY, cMaxY, nearPlaced)
            if (best && baseCost + bPen + ov.penalty >= best.cost) continue

            const dRes = dotPenalty(samples, cMinX, cMaxX, cMinY, cMaxY, ownDots, otherDots)
            if (best && baseCost + bPen + ov.penalty + dRes.penalty >= best.cost) continue

            const cPen = otherCurvesPenalty(samples, cMinX, cMaxX, cMinY, cMaxY, otherCurvePts)
            const cost = baseCost + bPen + ov.penalty + dRes.penalty + cPen
            if (!best || cost < best.cost) {
              best = { cost, collided: ov.collided, dotHit: dRes.dotHit, centerS, fontSize: fs, normalOffset: nOff, labelW, samples }
            }
          }
        }
        // Early exit once we already have a clean, full-size, strictly embedded placement
        if (best && !best.collided && !best.dotHit && best.cost < 20) break
      }
      return best!
    }

    // 1. Try strictly embedded ON the line (normalOffset = 0), including dot-free tip continuations
    let chosen = evalPass(primaryFsLevels, [0], true)

    // 2. If strictly on-line still collides with another label or dot, allow smaller scale and/or slight parallel curve offset
    if (chosen.collided || chosen.dotHit) {
      const emergencyMinFs = Math.max(phone ? 5.2 : 4.7, item.minFs - 0.6)
      const fallbackFs = [item.minFs, emergencyMinFs]
      const step1 = item.minFs * 1.05
      const step2 = item.minFs * 1.75
      const alt = evalPass(fallbackFs, [0, -step1, step1, -step2, step2], true)
      if (alt.cost < chosen.cost) {
        chosen = alt
      }
    }

    const padArc = Math.max(4, chosen.fontSize * 0.65)
    const sStart = Math.min(0, chosen.centerS - chosen.labelW * 0.55 - padArc)
    const sEnd = Math.max(sp.totalLen, chosen.centerS + chosen.labelW * 0.55 + padArc)
    const carrier = buildCarrierPath(sp, sStart, sEnd, chosen.normalOffset)
    const startOffsetPct = clamp(((chosen.centerS - carrier.startS) / carrier.pathLen) * 100, 2, 98)

    return {
      lang: item.curve.lang,
      text: item.text,
      score: item.curve.score,
      prominence: item.prominence,
      frontLayer: item.frontLayer,
      isParetoFront: item.isParetoFront,
      mode: 'curved',
      pathId,
      pathD: carrier.pathD,
      startOffsetPct,
      x: 0,
      y: 0,
      anchor: 'middle',
      fontSize: chosen.fontSize,
      normalOffset: chosen.normalOffset,
      samples: chosen.samples,
      collided: chosen.collided,
    }
  }

  // Pass 1: greedy constrained-first placement
  for (const item of prepared) {
    const others = [...placedEntriesByLang.values()]
    const layout = chooseBestFor(item, others)
    placedByLang.set(item.curve.lang.id, layout)
    placedEntriesByLang.set(item.curve.lang.id, makePlacedEntry(layout.samples))
  }

  // Pass 2: quick relaxation for any label that collided or had to step off-line
  for (const item of prepared) {
    const cur = placedByLang.get(item.curve.lang.id)
    if (!cur || (!cur.collided && Math.abs(cur.normalOffset) < 0.1)) continue
    const others: PlacedEntry[] = []
    for (const [k, entry] of placedEntriesByLang.entries()) {
      if (k !== item.curve.lang.id) others.push(entry)
    }
    const layout = chooseBestFor(item, others)
    placedByLang.set(item.curve.lang.id, layout)
    placedEntriesByLang.set(item.curve.lang.id, makePlacedEntry(layout.samples))
  }

  // Base draw order: lower prominence first, higher prominence + Disp on top
  const labels = [...placedByLang.values()].sort((a, b) => {
    if (a.lang.isDisp !== b.lang.isDisp) return a.lang.isDisp ? 1 : -1
    return a.prominence - b.prominence || a.lang.id.localeCompare(b.lang.id)
  })

  return { curvePaths, prominenceByLang, labels }
}
