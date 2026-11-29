// The tree drawing's motion as plain functions: where each node starts a step,
// where it is a moment into the step, where the ghosts of what the step removed
// go, and where the camera is. TreeCanvas draws with these, and
// scripts/motion-check.mts runs them without a browser to check the motion's rules.

import type { Id } from './store.ts'
import type { Scene, VNode } from './layout.ts'

export interface View {
  w: number
  h: number
  /// the tree look: it grows up out of the ground
  up: boolean
}
/// screen = world * k + (x, y)
export interface Cam {
  x: number
  y: number
  k: number
}
/// while stepping, the base of the trunk stays at (sx, sy) on screen, and the view zooms about it from k0 to k
export interface Pin {
  sx: number
  sy: number
  k0: number
  k: number
  root: number
  /// when the new root descended from higher in the canopy (K, F(leaf), I, eta at root),
  /// hold the ground line y=0 stationary and smoothly slide x from prevRoot -> nextRoot
  fixedGround?: { x0: number; y0: number; x1: number; y1: number }
}

/// A node the step removed, fading on its way to `to` (a new node's index), in place, or dropping.
/// `aim`: the ghost a binder flies into to knock it off; `hit`: the binder that knocks this one off the tree.
export interface Ghost {
  n: VNode
  x: number
  y: number
  to: number
  drop: boolean
  quick: boolean
  /// intermediate joint absorbed silently along an unbending morphed branch (no ghost edges)
  absorb: boolean
  parent: number
  aim: number
  hit: number
  /// root ghost index of this dropped subtree (-1 if not dropped)
  dropTop: number
  /// outward tilt/fall direction (-1 left, +1 right) for a dropped subtree
  dropDir: number
  /// lowest y (closest to ground in up mode) among all nodes in this dropped subtree
  dropMaxY: number
  /// a knocked-off ghost that has been handed over to a Fall
  launched?: boolean
}

export const MORPH_N = 16

/// A solid branch in `next` (or root trunk for `parent < 0`) that morphs continuously from an old parent
/// (optionally sliding along a V-fork through `slideIdx`) and/or unbends from an exact ridged multi-segment `before` path (`dx`/`dy`).
export interface MorphEdge {
  p0x?: number
  p0y?: number
  /// optional node index in `next` that the sliding base glides along (e.g. shared parent `r0` so a branch never detaches into mid-air)
  slideIdx?: number
  /// exact 17-sample displacement (`beforeChain(s) - afterBase(s)`) so `Q_cur(s) + (1 - mk) * (dx, dy)` matches the ridged `before` branches at t=0 and the single curve at t=1 with zero snap
  dx?: Float64Array
  dy?: Float64Array
}

/// A step's motion: where each node of the new scene starts, and what fades out.
export interface Tween {
  fromX: Float64Array
  fromY: Float64Array
  /// 1 for a node that wasn't there before
  fresh: Uint8Array
  ghosts: Ghost[]
  /// edges between a dissolving old joint (ghost) and a surviving node (next) so no branch vanishes mid-step
  bridgeEdges: { ghost: number; node: number }[]
  /// solid edges in `next` (keyed by child node index; root index morphs the ground trunk) that morph/unbend continuously instead of cross-fading
  morphEdges: Map<number, MorphEdge>
  /// moved nodes whose visual appearance changes (e.g. S/F knot -> @ bud, redex badge -> waiting bud), cross-faded cleanly with zero snap
  morphNodes: Map<number, VNode>
  /// in a binder step, 1 for the nodes of the part that changes
  acts: Uint8Array | null
  /// for a node of that part, the nearest node above it that isn't: it moves relative to that one, so the change happens in place while the tree carries it
  anchor: Int32Array
  /// -1 (left) or +1 (right) for binder-split nodes that climb straight up the trunk first and peel apart at the fork
  climb: Int8Array | null
  /// true on binder-knock steps (`eta`, `id`): hold the tree still and intact until `{x}` impacts `x`, then unbend/settle
  waitKnock: boolean
  /// the new scene's root when it has just one, which the camera holds still; -1 otherwise
  root: number
}

/// how far through a step a binder reaches the variable it knocks off
export const HIT = 0.3
/// the top of the ground in the tree look, where a knocked-off variable lands
export const GROUND = 26
/// how far from the trunk a knocked-off variable lands at most: the ground is at least 120 either side of it
export const LANDS = 100
/// a knocked-off variable falls under this, in world units a second squared
export const GRAVITY = 2400
/// how much of its speed it keeps when it bounces off the ground
const BOUNCE = 0.28
/// how fast the binder's knock sends it up, in world units a second
const KICK = 300
/// a variable's radius, for how far it turns as it rolls
const RADIUS = 10
/// how long a knocked-off variable lies still on the ground before it fades, and how long it fades for, in ms
export const REST_MS = 450
export const FADE_MS = 550

/// A knocked-off variable in flight: where it was knocked from, how fast, and the ground it falls to.
export interface Fall {
  x: number
  y: number
  vx: number
  vy: number
  ground: number
  /// on the ground in the tree look it bounces; elsewhere it falls out of sight
  bounces: boolean
}

/// The knock: a little up, and sideways so it lands on the ground under the tree, within LANDS of the trunk.
export function knock(x: number, y: number, trunk: number, up: boolean): Fall {
  const ground = up ? GROUND : y + 260
  const vy = -KICK
  const land = trunk + Math.max(-LANDS * 0.8, Math.min(LANDS * 0.8, x - trunk))
  // aimed at where it comes to rest, bounces included: how far it would go at one unit a second
  const reach = fallAt({ x: 0, y, vx: 1, vy, ground, bounces: up }, 1000).x
  // even right over its resting spot it goes a little sideways, so it reads as knocked rather than dropped
  const vx = Math.abs(land - x) < 8 ? (x >= trunk ? -30 : 30) : (land - x) / reach
  return { x, y, vx, vy, ground, bounces: up }
}

/// Where a knocked-off variable is `s` seconds after the knock: flying, bouncing (twice at most, losing most of its
/// speed each time), then still on the ground. `angle` is how far it has rolled; `still` is how long it has been at
/// rest, or -1 while it moves.
export function fallAt(f: Fall, s: number): { x: number; y: number; angle: number; still: number } {
  let { x, y, vx, vy } = f
  for (let bounce = 0; ; bounce++) {
    const flight = (-vy + Math.sqrt(vy * vy + 2 * GRAVITY * Math.max(0, f.ground - y))) / GRAVITY
    if (s < flight) {
      const px = x + vx * s
      return { x: px, y: y + vy * s + (GRAVITY * s * s) / 2, angle: (px - f.x) / RADIUS, still: -1 }
    }
    s -= flight
    x += vx * flight
    y = f.ground
    vy = -(vy + GRAVITY * flight) * BOUNCE
    vx *= 0.5
    if (!f.bounces || bounce >= 2 || -vy < 90) return { x, y, angle: (x - f.x) / RADIUS, still: s }
  }
}
/// seconds from the knock until it lies still
export const restsAt = (f: Fall) => 1000 - fallAt(f, 1000).still
/// how opaque a knocked-off variable is `s` seconds after the knock: whole until it has lain still a moment, then fading
export function fallAlpha(f: Fall, s: number): number {
  const rest = restsAt(f)
  if (!f.bounces) return 0.9 * Math.max(0, 1 - s / rest)
  return 0.9 * Math.max(0, Math.min(1, 1 - (s - rest - REST_MS / 1000) / (FADE_MS / 1000)))
}
/// seconds from the knock until it is gone
export const fallLife = (f: Fall) => restsAt(f) + (f.bounces ? (REST_MS + FADE_MS) / 1000 : 0)
const PAD = 34
/// the hover bar along the bottom gets its own strip, so it never covers the lowest nodes
const BAR = 26

export const ease = (t: number) => 1 - (1 - t) * (1 - t) * (1 - t)
/// in a binder step the part that changes is done by 70% of the way, while the rest of the tree takes the whole step
export const actT = (t: number) => Math.min(1, t / 0.7)
const smooth = (t: number) => t * t * (3 - 2 * t)
/// Time-symmetric S-curve with brisk start & soft landing: stepEase(1-t) === 1 - stepEase(t), zero dead zone at t=0
export const stepEase = (t: number) => 0.35 * t + 0.65 * smooth(t)

/// The scene as drawn: in the tree look y grows upward.
export const orient = (s: Scene, up: boolean): Scene => (up ? { ...s, nodes: s.nodes.map((n) => ({ ...n, y: -n.y })) } : s)
export const yRange = (s: Scene, up: boolean): [number, number] => (up ? [-s.maxY - 24, s.titles.length ? 76 : 56] : [0, s.maxY])
const roots = (s: Scene) => s.nodes.flatMap((n, i) => (n.parent < 0 ? [i] : []))
const soleRoot = (s: Scene) => {
  const rs = roots(s)
  return rs.length === 1 ? rs[0] : -1
}

/// How far a run's frames reach from their root, left, right and down (as laid out); undefined when a frame is empty.
export function reachOf(scenes: Iterable<Scene>): Scene['reach'] {
  const out = { left: 0, right: 0, depth: 0 }
  for (const sc of scenes) {
    const r = sc.nodes.find((n) => n.parent < 0)
    if (!r) return undefined
    out.left = Math.max(out.left, r.x - sc.minX)
    out.right = Math.max(out.right, sc.maxX - r.x)
    out.depth = Math.max(out.depth, sc.maxY - r.y)
  }
  return out
}

/// No motion: every node starts where it ends.
export function stillTween(next: Scene): Tween {
  const n = next.nodes.length
  return { fromX: Float64Array.from(next.nodes, (v) => v.x), fromY: Float64Array.from(next.nodes, (v) => v.y), fresh: new Uint8Array(n), ghosts: [], bridgeEdges: [], morphEdges: new Map(), morphNodes: new Map(), acts: null, anchor: new Int32Array(n).fill(-1), climb: null, waitKnock: false, root: soleRoot(next) }
}

const evalQuad = (x0: number, y0: number, cx: number, cy: number, x1: number, y1: number, s: number): [number, number] => {
  const t = 1 - s
  return [t * t * x0 + 2 * t * s * cx + s * s * x1, t * t * y0 + 2 * t * s * cy + s * s * y1]
}

const evalSeg = (x0: number, y0: number, x1: number, y1: number, s: number, trunk: boolean): [number, number] =>
  trunk ? evalQuad(x0, y0, x0, y1 + 14, x1, y1, s) : evalQuad(x0, y0, x0 + (x1 - x0) * 0.5, y0 + (y1 - y0) * 0.62, x1, y1, s)

/// Precompute the exact 17-sample displacement between a multi-segment ridged `before` path and a single quadratic curve.
function chainDelta(pts: { x: number; y: number }[], isTrunk: boolean): { dx: Float64Array; dy: Float64Array } | null {
  const clean: { x: number; y: number }[] = [pts[0]]
  for (let i = 1; i < pts.length; i++) {
    const last = clean[clean.length - 1]
    if (Math.hypot(pts[i].x - last.x, pts[i].y - last.y) > 0.5) clean.push(pts[i])
  }
  if (clean.length < 3) return null
  const m = clean.length - 1
  const cum = new Float64Array(m + 1)
  for (let j = 0; j < m; j++) cum[j + 1] = cum[j] + Math.hypot(clean[j + 1].x - clean[j].x, clean[j + 1].y - clean[j].y)
  const total = cum[m]
  if (total < 0.5) return null
  const dx = new Float64Array(MORPH_N + 1)
  const dy = new Float64Array(MORPH_N + 1)
  const p0 = clean[0]
  const pm = clean[m]
  for (let k = 1; k < MORPH_N; k++) {
    const s = k / MORPH_N
    const d = s * total
    let seg = 0
    while (seg < m - 1 && cum[seg + 1] < d) seg++
    const segLen = cum[seg + 1] - cum[seg]
    const tau = segLen > 1e-6 ? (d - cum[seg]) / segLen : 0
    const [bx, by] = evalSeg(clean[seg].x, clean[seg].y, clean[seg + 1].x, clean[seg + 1].y, tau, isTrunk && seg === 0)
    const [ax, ay] = evalSeg(p0.x, p0.y, pm.x, pm.y, s, isTrunk)
    dx[k] = bx - ax
    dy[k] = by - ay
  }
  return { dx, dy }
}

/// Where each node of `next` comes from in `prev`, whose nodes are now at (curX, curY), and what of `prev` is left to fade.
export function planTween(prev: Scene, next: Scene, curX: ArrayLike<number>, curY: ArrayLike<number>, falling: boolean): Tween {
  const n = next.nodes.length
  const nx = new Float64Array(n)
  const ny = new Float64Array(n)
  const fresh = new Uint8Array(n)
  const ghosts: Ghost[] = []
  const byKey = new Map<string, number>()
  const byId = new Map<Id, number[]>()
  prev.nodes.forEach((p, i) => {
    byKey.set(p.key, i)
    const list = byId.get(p.id)
    if (!list) byId.set(p.id, [i])
    else if (list.length < 64) list.push(i)
  })
  const guide = next.guide
  const sites = guide?.sinks.map(([key]) => key)
  const dropped = guide?.sinks.flatMap(([key, to]) => (to === 'drop' ? [key] : [])) ?? []
  // an old node carries on when something takes its place or its subtree; anything else is a ghost
  const used = new Uint8Array(prev.nodes.length)
  const usedBy = new Int32Array(prev.nodes.length).fill(-1)
  const src = new Int32Array(n).fill(-1)
  const morphNodes = new Map<number, VNode>()
  /// where a node may have come from: under its own key, or under the top of the new part it sits in
  const scope: string[] = []
  for (let i = 0; i < n; i++) {
    const v = next.nodes[i]
    const k = byKey.get(v.key)
    const par = v.parent
    scope.push(par >= 0 && fresh[par] ? scope[par] : v.key)
    let from = -1
    // an old node the step explicitly carries to a new place (binder split/eta, S/K/F moves)
    const moved = guide?.moves?.get(v.key)
    if (moved !== undefined) from = byKey.get(moved) ?? -1
    // a node of a subtree that moved comes along with it
    if (from < 0 && par >= 0 && src[par] >= 0) {
      const c = byKey.get(prev.nodes[src[par]].key + v.key.slice(next.nodes[par].key.length))
      if (c !== undefined && prev.nodes[c].id === v.id) from = c
    }
    // the same spot holding the same thing (the spine above a step changes ids, not looks)
    if (from < 0 && k !== undefined) {
      const p = prev.nodes[k]
      if (p.id === v.id || (p.kind === v.kind && p.text === v.text && p.comb === v.comb)) from = k
    }
    if (from < 0) {
      const o = guide?.origin.get(v.key)?.flatMap((key) => byKey.get(key) ?? [])
      if (o?.length) {
        nx[i] = o.reduce((a, j) => a + curX[j], 0) / o.length
        ny[i] = o.reduce((a, j) => a + curY[j], 0) / o.length
        fresh[i] = 1
        continue
      }
      // a kept subtree that moved: the same tree from where the step happened, never one the step threw away
      const cands = (byId.get(v.id) ?? []).filter((j) => {
        const key = prev.nodes[j].key
        return !dropped.some((d) => key.startsWith(d)) && (key.startsWith(scope[i]) || sites?.some((s) => key.startsWith(s)))
      })
      from = cands.find((j) => !used[j] && prev.nodes[j].key.startsWith(scope[i])) ?? cands.find((j) => !used[j]) ?? cands[0] ?? -1
    }
    if (from >= 0) {
      src[i] = from
      used[from] = 1
      if (usedBy[from] < 0) usedBy[from] = i
      const p = prev.nodes[from]
      if (p.kind !== v.kind || p.comb !== v.comb || p.rule !== v.rule || p.next !== v.next || p.text !== v.text || p.tag !== v.tag) {
        morphNodes.set(i, p)
      }
      nx[i] = curX[from] ?? v.x
      ny[i] = curY[from] ?? v.y
      continue
    }
    // something new takes over the spot of what was there (the spine a step rebuilds), or grows out of its parent
    fresh[i] = 1
    if (k !== undefined && (!used[k] || par < 0)) {
      nx[i] = curX[k] ?? v.x
      ny[i] = curY[k] ?? v.y
    } else if (par >= 0) {
      nx[i] = nx[par]
      ny[i] = ny[par]
    } else {
      nx[i] = v.x
      ny[i] = v.y
    }
  }
  const nextKey = new Map<string, number>()
  next.nodes.forEach((v, i) => nextKey.set(v.key, i))
  const morphEdges = new Map<number, MorphEdge>()
  const isUp = prev.nodes.some((p) => p.y < -1) || next.nodes.some((v) => v.y < -1)
  const prevRootIdx = soleRoot(prev)
  if (guide?.morphs) {
    for (const [childKey, spec] of guide.morphs) {
      const ci = nextKey.get(childKey)
      if (ci === undefined) continue
      const v = next.nodes[ci]
      const isRoot = v.parent < 0
      const p0 = spec.fromParent !== undefined ? byKey.get(spec.fromParent) : undefined
      const sIdx = spec.slideVia !== undefined ? nextKey.get(spec.slideVia) : undefined
      const viaList = spec.via === undefined ? [] : Array.isArray(spec.via) ? spec.via : [spec.via]
      const viaPts: { x: number; y: number }[] = []
      for (const vk of viaList) {
        const vi = byKey.get(vk)
        if (vi !== undefined) viaPts.push({ x: curX[vi], y: curY[vi] })
      }
      if (isRoot) {
        if (!isUp || !viaPts.length) continue
        const rx = prevRootIdx >= 0 ? curX[prevRootIdx] : 0
        const delta = chainDelta([{ x: rx - 16, y: 34 }, ...viaPts, { x: nx[ci], y: ny[ci] }], true)
        if (delta) morphEdges.set(ci, { dx: delta.dx, dy: delta.dy })
        continue
      }
      if (p0 !== undefined || viaPts.length > 0 || spec.via !== undefined) {
        const startPt = p0 !== undefined ? { x: curX[p0], y: curY[p0] } : { x: nx[v.parent], y: ny[v.parent] }
        const delta = viaPts.length ? chainDelta([startPt, ...viaPts, { x: nx[ci], y: ny[ci] }], false) : null
        morphEdges.set(ci, {
          p0x: p0 !== undefined ? curX[p0] : undefined,
          p0y: p0 !== undefined ? curY[p0] : undefined,
          slideIdx: sIdx,
          dx: delta?.dx,
          dy: delta?.dy,
        })
      }
    }
  }
  const bridgeEdges: { ghost: number; node: number }[] = []
  if (falling && prev.nodes.length < 1500) {
    const sinks = [...(guide?.sinks ?? [])].sort((a, b) => b[0].length - a[0].length)
    const ghostOf = new Map<number, number>()
    prev.nodes.forEach((p, j) => {
      if (used[j] || ghosts.length >= 400) return
      const sink = sinks.find(([pre]) => p.key.startsWith(pre))?.[1] ?? 'stay'
      let to = -1
      if (sink !== 'stay' && sink !== 'drop' && sink !== 'fade' && sink !== 'absorb') {
        // the spot it was sent to may have folded away: the nearest one above it
        for (let key = sink; key.length >= 2 && to < 0; key = key.slice(0, -1)) to = nextKey.get(key) ?? -1
      }
      ghostOf.set(j, ghosts.length)
      ghosts.push({ n: p, x: curX[j], y: curY[j], to, drop: sink === 'drop', quick: sink === 'fade', absorb: sink === 'absorb', parent: ghostOf.get(p.parent) ?? -1, aim: -1, hit: -1, dropTop: -1, dropDir: 1, dropMaxY: curY[j] })
    })
    for (const [binder, apple] of guide?.knock ?? []) {
      const b = ghosts.findIndex((g) => g.n.key === binder)
      const a = ghosts.findIndex((g) => g.n.key === apple)
      if (b < 0 || a < 0) continue
      ghosts[b].aim = a
      ghosts.forEach((g) => {
        if (g.n.key.startsWith(apple)) g.hit = b
      })
    }
    // Keep edges between dissolving scaffolding joints and surviving nodes (skipping absorbed joints, flying binders & morphed branches)
    for (let j = 0; j < prev.nodes.length; j++) {
      const ni = usedBy[j]
      if (ni >= 0) {
        if (morphEdges.has(ni)) continue
        const gp = ghostOf.get(prev.nodes[j].parent)
        if (gp !== undefined && !ghosts[gp].drop && !ghosts[gp].absorb && ghosts[gp].aim < 0) bridgeEdges.push({ ghost: gp, node: ni })
      } else {
        const gj = ghostOf.get(j)
        const p = prev.nodes[j].parent
        if (gj !== undefined && !ghosts[gj].drop && !ghosts[gj].absorb && ghosts[gj].aim < 0 && p >= 0 && usedBy[p] >= 0) {
          bridgeEdges.push({ ghost: gj, node: usedBy[p] })
        }
      }
    }
    // Compute rigid drop-subtree root, outward direction, and bottom-most y once per drop group
    const prevRoot = soleRoot(prev)
    const trunkX = prevRoot >= 0 ? curX[prevRoot] : 0
    for (let j = 0; j < ghosts.length; j++) {
      const g = ghosts[j]
      if (!g.drop || g.to >= 0) continue
      let top = j
      while (ghosts[top].parent >= 0 && ghosts[ghosts[top].parent].drop) top = ghosts[top].parent
      g.dropTop = top
      if (top === j) {
        const refX = g.parent >= 0 ? ghosts[g.parent].x : trunkX
        g.dropDir = g.x < refX - 1 ? -1 : g.x > refX + 1 ? 1 : g.n.side === 0 ? -1 : 1
        g.dropMaxY = g.y
      } else {
        if (g.y > ghosts[top].dropMaxY) ghosts[top].dropMaxY = g.y
      }
    }
    for (const g of ghosts) {
      if (g.dropTop >= 0) {
        g.dropDir = ghosts[g.dropTop].dropDir
        g.dropMaxY = ghosts[g.dropTop].dropMaxY
      }
    }
  }
  const stage = guide?.stage
  const acts = stage?.length ? Uint8Array.from(next.nodes, (v) => (stage.some((key) => v.key.startsWith(key)) ? 1 : 0)) : null
  const anchor = new Int32Array(n).fill(-1)
  if (acts)
    next.nodes.forEach((v, i) => {
      const p = v.parent
      if (acts[i] && p >= 0 && p < i) anchor[i] = acts[p] ? anchor[p] : p
    })
  const climb = guide?.climb?.size
    ? Int8Array.from(next.nodes, (v) => {
        const c = guide.climb!.get(v.key)
        return c === 'left' ? -1 : c === 'right' ? 1 : 0
      })
    : null
  const waitKnock = ghosts.some((g) => g.aim >= 0)
  return { fromX: nx, fromY: ny, fresh, ghosts, bridgeEdges, morphEdges, morphNodes, acts, anchor, climb, waitKnock, root: soleRoot(next) }
}

const smoothWin = (t: number, t0: number, t1: number) => {
  const q = Math.max(0, Math.min(1, (t - t0) / (t1 - t0)))
  return q * q * (3 - 2 * q)
}

/// Normalized [0, 1] clock for node/branch motion (holds at 0 until impact on binder-knock steps).
export const morphClock = (tw: Tween, i: number, u: number) => {
  if (tw.waitKnock) {
    if (tw.acts?.[i]) return Math.max(0, (actT(u) - HIT) / (1 - HIT))
    const kt = knockTime(tw)
    return Math.max(0, (u - kt) / (1 - kt))
  }
  return tw.acts?.[i] ? actT(u) : u
}

/// Every node's place `t` (0 to 1) of the way through the step, into (curX, curY).
export function nodesAt(tw: Tween, next: Scene, t: number, curX: Float64Array, curY: Float64Array) {
  const { fromX, fromY, acts, anchor, climb, waitKnock, root } = tw
  const nodes = next.nodes
  // Brisk, time-symmetric S-curve: immediate response + soft landing in BOTH forward (0->1) and reverse (1->0)
  const kt = knockTime(tw)
  const treeT = waitKnock ? Math.max(0, (t - kt) / (1 - kt)) : t
  const k = stepEase(treeT)
  const pt = actT(t)
  const actClock = waitKnock ? Math.max(0, (pt - HIT) / (1 - HIT)) : pt
  const ka = stepEase(actClock)
  /// how far the anchor moves against the still trunk, and how far the node moves from its anchor
  const along = (from: ArrayLike<number>, to: (j: number) => number, i: number, a: number, ownK: number) => {
    const drift = to(a) - from[a] - (root >= 0 ? to(root) - from[root] : 0)
    const own = to(i) - to(a) - (from[i] - from[a])
    // both ways at once on different clocks could turn the node back, so then it keeps the tree's clock
    return drift * own < 0 ? k : ownK
  }
  for (let i = 0; i < nodes.length; i++) {
    const c = climb ? climb[i] : 0
    const ct = acts?.[i] ? actClock : treeT
    const ownKx = c === -1 ? smoothWin(ct, 0.22, 0.95) : c === 1 ? smoothWin(ct, 0.24, 0.96) : acts?.[i] ? ka : k
    const ownKy = c === -1 ? stepEase(ct) : c === 1 ? smoothWin(ct, 0.0, 0.72) : acts?.[i] ? ka : k
    const a = acts?.[i] ? anchor[i] : -1
    if (a >= 0) {
      // where it sits from its anchor goes from old to new early; the anchor brings it along as the tree settles
      const kx = along(fromX, (j) => nodes[j].x, i, a, ownKx)
      const ky = along(fromY, (j) => nodes[j].y, i, a, ownKy)
      curX[i] = curX[a] + fromX[i] - fromX[a] + (nodes[i].x - nodes[a].x - fromX[i] + fromX[a]) * kx
      curY[i] = curY[a] + fromY[i] - fromY[a] + (nodes[i].y - nodes[a].y - fromY[i] + fromY[a]) * ky
      continue
    }
    curX[i] = fromX[i] + (nodes[i].x - fromX[i]) * ownKx
    curY[i] = fromY[i] + (nodes[i].y - fromY[i]) * ownKy
  }
}

/// Where ghost `j` is `t` of the way through the step, how opaque, how big, and its rigid rotation angle.
export function ghostAt(tw: Tween, j: number, t: number, curX: ArrayLike<number>, curY: ArrayLike<number>, up: boolean): { x: number; y: number; a: number; scale: number; angle: number } {
  const ghosts = tw.ghosts
  const g = ghosts[j]
  const p = tw.acts ? actT(t) : t
  const e = ease(p)
  const after = Math.max(0, (p - HIT) / (1 - HIT))
  if (g.aim >= 0) {
    // a binder speeds up into the variable it cancels with, and is gone once it has knocked it off
    const q = Math.min(1, p / HIT)
    const top = ghosts[g.aim]
    return { x: g.x + (top.x - g.x) * q * q, y: g.y + (top.y - g.y) * q * q, a: Math.max(0, 1 - after / 0.35), scale: 1, angle: 0 }
  }
  // waiting to be knocked off; from the knock on it falls on its own clock (see knockedOff and fallAt)
  if (g.hit >= 0) return { x: g.x, y: g.y, a: 1, scale: 1, angle: 0 }
  if (g.drop && g.to < 0) {
    // Severed subtree physically tips outward and falls rigidly as one intact piece under gravity,
    // landing softly on the ground in tree look — closed-form in `p` so reverse (1 -> 0) is exact.
    const top = g.dropTop >= 0 ? ghosts[g.dropTop] : g
    const dir = g.dropDir
    let dx: number
    let dy: number
    let theta: number
    if (up) {
      const fallDist = Math.max(52, Math.min(220, GROUND - g.dropMaxY))
      const tLand = 0.72
      if (p <= tLand) {
        const q = p / tLand
        // Crisp initial detach velocity + gravity acceleration so the branch visibly breaks free right away
        const dropFrac = 0.24 * q + 0.76 * q * q
        dy = fallDist * dropFrac
        theta = dir * 0.34 * dropFrac
      } else {
        const b = (p - tLand) / (1 - tLand)
        dy = fallDist - fallDist * 0.075 * Math.sin(Math.min(1, b * 1.45) * Math.PI) * (1 - b)
        theta = dir * (0.34 + 0.05 * Math.min(1, b * 1.5))
      }
      dx = dir * (18 * Math.min(1, p / tLand) + 6 * p)
    } else {
      const dropFrac = 0.24 * p + 0.76 * p * p
      dy = 175 * dropFrac
      dx = dir * 24 * p
      theta = dir * 0.28 * dropFrac
    }
    const rx = g.x - top.x
    const ry = g.y - top.y
    const c = Math.cos(theta)
    const sn = Math.sin(theta)
    const a = p < 0.7 ? 1 : Math.max(0, 1 - (p - 0.7) / 0.3)
    return { x: top.x + dx + rx * c - ry * sn, y: top.y + dy + rx * sn + ry * c, a, scale: 1, angle: theta }
  }
  const tx = g.to >= 0 ? curX[g.to] : g.x
  const ty = g.to >= 0 ? curY[g.to] : g.y
  // what merges into a new node stays visible until it gets there; absorbed joints hold solid until impact on knock steps, then dissolve smoothly
  const a = g.absorb ? (tw.waitKnock ? Math.max(0, 1 - after / 0.35) : Math.max(0, 1 - p / 0.28)) : g.quick ? Math.max(0, 1 - p / 0.34) : g.to >= 0 ? (p < 0.5 ? 1 : 1 - (p - 0.5) / 0.5) : 1 - e
  return { x: g.x + (tx - g.x) * e, y: g.y + (ty - g.y) * e, a, scale: g.to >= 0 ? 1 - 0.3 * e : 1, angle: 0 }
}

/// how far through the step the binder knocks its variable off, as the step's own time
export const knockTime = (tw: Tween) => (tw.acts ? HIT * 0.7 : HIT)

/// The falls of what a binder knocks off, from where it hangs, aimed under the tree. They are measured from the trunk
/// (whose place at the moment of the knock `curX`, `curY` hold): the view holds the trunk still, so a fall measured from
/// it is a true fall on screen however the tree moves meanwhile.
export function knockedOff(tw: Tween, curX: ArrayLike<number>, curY: ArrayLike<number>, up: boolean): { ghost: number; fall: Fall }[] {
  const out: { ghost: number; fall: Fall }[] = []
  const tx = tw.root >= 0 ? curX[tw.root] : 0
  const ty = tw.root >= 0 ? curY[tw.root] : 0
  tw.ghosts.forEach((g, j) => {
    if (g.hit < 0) return
    const top = tw.ghosts[tw.ghosts[g.hit].aim]
    const f = knock(top.x - tx, top.y - ty, 0, up)
    // a variable that is a bigger tree falls as one piece
    out.push({ ghost: j, fall: { ...f, x: g.x - tx, y: g.y - ty, ground: f.ground + (g.y - top.y) } })
  })
  return out
}

/// The view that fits a box of the scene (by default all of it).
export function fitCam(view: View, s: Scene, minX = s.minX, maxX = s.maxX, top = yRange(s, view.up)[0], bottom = yRange(s, view.up)[1]): Cam {
  const titled = s.titles.length && !view.up ? 18 : 0
  const sw = Math.max(1, maxX - minX)
  const sh = Math.max(1, bottom - top)
  const k = Math.max(0.02, Math.min(1.5, (view.w - PAD * 2) / sw, (view.h - PAD * 2 - BAR - titled) / sh))
  return { k, x: view.w / 2 - ((minX + maxX) / 2) * k, y: Math.max(PAD + titled, (view.h - BAR - sh * k) / 2 - 8) - top * k }
}

/// The view that fits the box every frame of the run fits in, placed at this frame's root, so the zoom and the trunk's
/// place on screen are the same for every frame; null without a reach, or with several trees.
export function reachCam(view: View, next: Scene): Cam | null {
  const rs = roots(next)
  const reach = next.reach
  if (!reach || rs.length !== 1) return null
  const r = next.nodes[rs[0]]
  return view.up ? fitCam(view, next, r.x - reach.left, r.x + reach.right, r.y - reach.depth - 24, yRange(next, true)[1]) : fitCam(view, next, r.x - reach.left, r.x + reach.right, r.y, r.y + reach.depth)
}

/// The trunk of `next`, held where the view `cam` shows it.
export function pinAt(cam: Cam, now: Cam, next: Scene, prev?: Scene, tw?: Tween): Pin | null {
  const rs = roots(next)
  if (rs.length !== 1) return null
  const r = next.nodes[rs[0]]
  let fixedGround: Pin['fixedGround']
  if (prev && tw && tw.root >= 0 && Math.abs(tw.fromY[tw.root] - r.y) > 0.5) {
    const pr = soleRoot(prev)
    if (pr >= 0) fixedGround = { x0: prev.nodes[pr].x, y0: prev.nodes[pr].y, x1: r.x, y1: r.y }
  }
  return { sx: cam.x + r.x * cam.k, sy: cam.y + r.y * cam.k, k0: now.k, k: cam.k, root: rs[0], fixedGround }
}

/// Keep the base of the trunk where the settled view showed it for the step from `prev` to `next`, zooming about it only
/// as far as the tree needs; null when the view should refit instead (several trees, the trunk out of view, or a tree
/// left far too small).
export function trunkCam(view: View, settled: Cam, prev: Scene, next: Scene): Cam | null {
  const a = roots(prev)
  const b = roots(next)
  if (a.length !== 1 || b.length !== 1) return null
  const { w, h } = view
  const sx = settled.x + prev.nodes[a[0]].x * settled.k
  const sy = settled.y + prev.nodes[a[0]].y * settled.k
  if (sx < PAD || sx > w - PAD || sy < PAD || sy > h - PAD) return null
  const r = next.nodes[b[0]]
  const fit = fitCam(view, next).k
  const [top, bottom] = yRange(next, view.up)
  const room = (space: number, need: number) => (need > 1e-6 ? space / need : Infinity)
  const most = Math.min(1.5, room(sx - PAD, r.x - next.minX), room(w - PAD - sx, next.maxX - r.x), room(sy - PAD, r.y - top), room(h - PAD - BAR - sy, bottom - r.y))
  // the zoom changes rarely: out with room to grow, so the next steps fit too, and in only once the tree is well inside the view
  const k = settled.k <= most && fit < settled.k * 1.8 ? settled.k : settled.k > most ? Math.max(most * 0.85, fit * 0.6) : Math.min(most, fit) * 0.9
  if (k < fit * 0.6 || k > most) return null
  return { k, x: sx - r.x * k, y: sy - r.y * k }
}

/// The camera `t` of the way through a pinned step: the zoom eases in and out, and the ground/trunk stays put.
export function camAt(pin: Pin, t: number, curX: ArrayLike<number>, curY: ArrayLike<number>): Cam {
  const k = pin.k0 + (pin.k - pin.k0) * smooth(t)
  if (pin.fixedGround) {
    const e = stepEase(t)
    const ax = pin.fixedGround.x0 + (pin.fixedGround.x1 - pin.fixedGround.x0) * e
    const ay = pin.fixedGround.y0 + (pin.fixedGround.y1 - pin.fixedGround.y0) * e
    return { k, x: pin.sx - ax * k, y: pin.sy - ay * k }
  }
  return { k, x: pin.sx - curX[pin.root] * k, y: pin.sy - curY[pin.root] * k }
}
