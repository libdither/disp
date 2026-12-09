/// Pure deterministic layout engines for:
/// 1. `layoutTrustPoset`: round-node Gödel-Löb partial-order Hasse diagram with
///    mutual-simulation equivalence capsules and right-flank refutations.
/// 2. `layoutTwoCategory`: equivalence-orbit contraction + stratum compression +
///    Sugiyama barycenter crossing minimization + collision-free relaxation for
///    Disp's 2-Category (reflows cleanly on any morphism filter!).

export interface TrustNodeIn {
  id: string
  label: string
  kind: 'anchor' | 'axiom-anchor' | 'sound' | 'sound-relative' | 'refuted'
  shortId: string
  anchors: string[]
  equivGroup?: string
  strength?: string
  rankLabel?: string
  proverBase?: 'lean4' | 'rocq9'
  axiom?: string
}

export type TrustEdgeKind =
  | 'encoded'
  | 'encoded-relative'
  | 'implication'
  | 'transitive'
  | 'mutual'
  | 'refuted'

export interface TrustEdgeIn {
  id: string
  source: string
  target: string
  kind: TrustEdgeKind
  label: string
  citation?: string
  axiom?: string
  via?: string
}

export interface PositionedTrustNode extends TrustNodeIn {
  x: number
  y: number
  r: number
  w: number
  h: number
  rank: number
}

export interface TrustHull {
  id: string
  label: string
  x: number
  y: number
  w: number
  h: number
}

export interface TrustLayoutResult {
  width: number
  height: number
  nodes: PositionedTrustNode[]
  hulls: TrustHull[]
  rankLines: { y: number; label: string; isCeiling?: boolean }[]
  ceilingY: number | null
  transitiveEdges: TrustEdgeIn[]
}

const SPINE_RANK: Record<string, number> = {
  H_PURE: 0,
  C_leaf: 0,
  C_stem: 0,
  C_equiv_a: 0,
  C_equiv_b: 0,
  H_BASE: 1,
  H_IND: 2,
  H_FULL: 3,
  check_mod: 3,
  'disp-kernel': 3,
  H_SUPER: 4,
  H_MAHLO: 5,
  H_PI3: 6,
  H_IMPRED: 7,
  'Lean 4': 8,
  'Rocq 9': 8,
  H_CLASSICAL: 9,
  'Lean 4 + κ_ω': 9,
  'Rocq 9 + κ_ω': 9,
  H_TG: 10,
  'Lean 4 + TG': 10,
  'Rocq 9 + TG': 10,
  H_LC_MAHLO: 11,
  'Lean 4 + Mahlo': 11,
  'Rocq 9 + Mahlo': 11,
  H_MEAS: 12,
  'Lean 4 + Meas': 12,
  'Rocq 9 + Meas': 12,
  H_WOODIN: 13,
  'Lean 4 + Woodin': 13,
  'Rocq 9 + Woodin': 13,
  H_VOPENKA: 14,
  'Lean 4 + VP': 14,
  'Rocq 9 + VP': 14,
}

const RANK_BAND_LABELS: string[] = [
  'BASE / MICRO',
  'Π + Σ + ω-UNIV',
  'STRUCT. IND',
  'FULL CORE (MLTT_W)',
  'SUPER-UNIV (MLS)',
  'PRED. MAHLO (KPM)',
  'Π₃-REFLECT',
  'IMPRED. PROP (Z₂)',
  'BARE PROVERS (GÖDEL CEILING)',
  'CLASSICAL (ZFC+{Iₙ})',
  'TARSKI-GROTH. (TG)',
  'CLASSICAL MAHLO',
  'MEASURABLE',
  'WOODIN',
  'VOPĚNKA (VP)',
]

export function layoutTrustPoset(nodes: TrustNodeIn[], edges: TrustEdgeIn[]): TrustLayoutResult {
  const hasPowerLadder = nodes.some(n => n.label === 'H_SUPER' || n.label === 'H_TG')
  const width = hasPowerLadder ? 1140 : 940
  const height = hasPowerLadder ? 980 : 540

  const refuted = nodes.filter(n => n.kind === 'refuted')
  const active = nodes.filter(n => n.kind !== 'refuted')

  // Group mutual-simulation equivalence classes so members share the exact same rank!
  const eqParent = new Map<string, string>()
  const find = (x: string): string => {
    let r = x
    while (eqParent.has(r) && eqParent.get(r) !== r) r = eqParent.get(r)!
    return r
  }
  const union = (a: string, b: string) => {
    const ra = find(a), rb = find(b)
    if (ra !== rb) eqParent.set(rb, ra)
  }
  for (const s of active) eqParent.set(s.id, s.id)
  for (const e of edges) {
    if (e.kind === 'mutual' && eqParent.has(e.source) && eqParent.has(e.target)) {
      union(e.source, e.target)
    }
  }
  for (const s of active) {
    if (s.equivGroup) {
      const peer = active.find(o => o.equivGroup === s.equivGroup && o.id !== s.id)
      if (peer) union(s.id, peer.id)
    }
  }

  // Assign vertical proof-power ranks (0 = weakest at bottom -> maxRank = strongest at top)
  const rank = new Map<string, number>()
  for (const n of active) {
    if (hasPowerLadder && n.label in SPINE_RANK) {
      rank.set(n.id, SPINE_RANK[n.label]!)
    } else {
      rank.set(n.id, n.kind === 'anchor' ? 0 : 1)
    }
  }

  if (!hasPowerLadder) {
    for (let iter = 0; iter < 12; iter++) {
      let changed = false
      for (const e of edges) {
        if (e.kind !== 'encoded' && e.kind !== 'encoded-relative' && e.kind !== 'implication') continue
        if (!eqParent.has(e.source) || !eqParent.has(e.target)) continue
        if (find(e.source) === find(e.target)) continue
        const sr = rank.get(e.source) ?? 1
        const tr = rank.get(e.target) ?? 1
        const next = sr + 1
        if (next > tr) {
          rank.set(e.target, next)
          changed = true
        }
      }
      if (!changed) break
    }
  }

  const maxRank = Math.max(2, ...[...rank.values()])
  const topY = 66
  const botY = height - 62
  const rankY = (r: number) => botY - (r / maxRank) * (botY - topY)

  const nodeBox = (node: TrustNodeIn): { w: number; h: number; r: number } => {
    const h = node.label === 'H_FULL' || node.kind === 'anchor' ? 32 : 28
    const w = Math.max(66, Math.min(138, node.label.length * 7.2 + 24))
    return { w, h, r: h / 2 }
  }

  const positioned: PositionedTrustNode[] = []
  const posMap = new Map<string, PositionedTrustNode>()

  if (hasPowerLadder) {
    // 3-lane symmetric Hasse layout:
    //   Left lane  (x = 245): Lean 4 + compound Lean 4 axioms
    //   Center     (x = 560): Disp kernel spine (`H_PURE .. H_VOPENKA`) + mutual-sim peers
    //   Right lane (x = 875): Rocq 9 + compound Rocq 9 axioms
    //   Far right  (x = 1045): Refuted checkers (`C_any`, `C_bad_ind`)
    const leanX = 245
    const spineX = 560
    const rocqX = 875

    const rankBuckets = new Map<number, TrustNodeIn[]>()
    for (let r = 0; r <= maxRank; r++) rankBuckets.set(r, [])
    for (const n of active) rankBuckets.get(rank.get(n.id) ?? 0)!.push(n)

    for (let r = 0; r <= maxRank; r++) {
      const y = rankY(r)
      const bucket = rankBuckets.get(r)!
      const leanNodes = bucket.filter(n => n.proverBase === 'lean4' || n.label.startsWith('Lean 4'))
      const rocqNodes = bucket.filter(n => n.proverBase === 'rocq9' || n.label.startsWith('Rocq 9'))
      const midNodes = bucket.filter(n => !leanNodes.includes(n) && !rocqNodes.includes(n))

      for (const n of leanNodes) {
        const box = nodeBox(n)
        const pn: PositionedTrustNode = { ...n, x: leanX, y, ...box, rank: r }
        positioned.push(pn); posMap.set(n.id, pn)
      }
      for (const n of rocqNodes) {
        const box = nodeBox(n)
        const pn: PositionedTrustNode = { ...n, x: rocqX, y, ...box, rank: r }
        positioned.push(pn); posMap.set(n.id, pn)
      }

      // Sort center nodes cleanly so H_FULL sits on the center spine and micro-checkers stay grouped
      midNodes.sort((a, b) => {
        const order = (lbl: string) =>
          lbl === 'H_PURE' ? 0 :
          lbl === 'C_equiv_b' ? 1 :
          lbl === 'C_leaf' ? 2 :
          lbl === 'C_stem' ? 3 :
          lbl === 'check_mod' ? 0 :
          lbl === 'disp-kernel' ? 1 :
          lbl === 'H_FULL' ? 2 : 5
        return order(a.label) - order(b.label) || a.label.localeCompare(b.label)
      })

      if (midNodes.length === 1) {
        const n = midNodes[0]!
        const box = nodeBox(n)
        const pn: PositionedTrustNode = { ...n, x: spineX, y, ...box, rank: r }
        positioned.push(pn); posMap.set(n.id, pn)
      } else if (midNodes.length > 1) {
        // Place H_FULL (or H_PURE) cleanly and spread peers horizontally without overlapping left/right lanes
        if (r === 3) {
          // Mutual-sim capsule: check_mod (left), disp-kernel (mid-left), H_FULL (center spine!)
          const xs = [300, 428, spineX]
          midNodes.forEach((n, i) => {
            const box = nodeBox(n)
            const x = xs[i] ?? (spineX + (i - 1) * 124)
            const pn: PositionedTrustNode = { ...n, x, y, ...box, rank: r }
            positioned.push(pn); posMap.set(n.id, pn)
          })
        } else if (r === 0) {
          // Rank 0: H_PURE on center spine, C_equiv_b / C_leaf / C_stem to its right!
          const xs = [spineX, 705, 815, 920]
          midNodes.forEach((n, i) => {
            const box = nodeBox(n)
            const x = xs[i] ?? (spineX + i * 110)
            const pn: PositionedTrustNode = { ...n, x, y, ...box, rank: r }
            positioned.push(pn); posMap.set(n.id, pn)
          })
        } else {
          const span = Math.min(420, (midNodes.length - 1) * 124)
          midNodes.forEach((n, i) => {
            const box = nodeBox(n)
            const x = spineX - span / 2 + (i / (midNodes.length - 1)) * span
            const pn: PositionedTrustNode = { ...n, x, y, ...box, rank: r }
            positioned.push(pn); posMap.set(n.id, pn)
          })
        }
      }
    }
  } else {
    const rankBuckets = new Map<number, TrustNodeIn[]>()
    for (let r = 0; r <= maxRank; r++) rankBuckets.set(r, [])
    for (const s of active) rankBuckets.get(rank.get(s.id) ?? 1)!.push(s)
    const leftPad = 140
    const soundRight = refuted.length > 0 ? 730 : 860
    for (let r = 0; r <= maxRank; r++) {
      const bucket = rankBuckets.get(r)!
      const y = rankY(r)
      const n = bucket.length
      bucket.forEach((node, i) => {
        const frac = n === 1 ? 0.5 : (i + 0.5) / n
        const x = leftPad + frac * (soundRight - leftPad)
        const box = nodeBox(node)
        const pn: PositionedTrustNode = { ...node, x, y, ...box, rank: r }
        positioned.push(pn); posMap.set(node.id, pn)
      })
    }
  }

  // Position refuted/rejected checkers on the far-right flank near Rank 0-2
  const refX = hasPowerLadder ? 1052 : 842
  refuted.forEach((node, idx) => {
    const box = nodeBox(node)
    const y = rankY(1) - idx * 62
    const pn: PositionedTrustNode = { ...node, x: refX, y, ...box, rank: -1 }
    positioned.push(pn); posMap.set(node.id, pn)
  })

  // Build dashed mutual-simulation capsules around equivalence classes with >= 2 members
  const classMembers = new Map<string, PositionedTrustNode[]>()
  for (const p of positioned) {
    if (p.kind === 'refuted' || p.kind === 'anchor' || p.kind === 'axiom-anchor') continue
    const c = find(p.id)
    if (!classMembers.has(c)) classMembers.set(c, [])
    classMembers.get(c)!.push(p)
  }
  const hulls: TrustHull[] = []
  for (const [cid, members] of classMembers) {
    if (members.length < 2) continue
    const minX = Math.min(...members.map(m => m.x - m.w / 2)) - 12
    const maxX = Math.max(...members.map(m => m.x + m.w / 2)) + 12
    const minY = Math.min(...members.map(m => m.y - m.h / 2)) - 10
    const maxY = Math.max(...members.map(m => m.y + m.h / 2)) + 10
    hulls.push({
      id: `hull:${cid}`,
      label: `MUTUAL SIM (${members.map(m => m.label).join(' ⇔ ')})`,
      x: minX,
      y: minY,
      w: maxX - minX,
      h: maxY - minY,
    })
  }

  // Compute derived transitive implications (all directed pairs reachable in >= 2 hops
  // along encoded / encoded-relative / implication edges with no direct edge).
  const directPairs = new Set<string>()
  const adj = new Map<string, { to: string; kind: TrustEdgeKind }[]>()
  for (const e of edges) {
    if (e.kind === 'refuted' || e.kind === 'mutual') continue
    if (!posMap.has(e.source) || !posMap.has(e.target)) continue
    directPairs.add(`${e.source}->${e.target}`)
    if (!adj.has(e.source)) adj.set(e.source, [])
    adj.get(e.source)!.push({ to: e.target, kind: e.kind })
  }

  const transitiveEdges: TrustEdgeIn[] = []
  const seenTrans = new Set<string>()
  for (const start of active) {
    // BFS keeping track of path length and first intermediate hop
    const visited = new Map<string, { dist: number; via: string }>()
    const queue: { id: string; dist: number; firstHop: string }[] = []
    for (const nb of adj.get(start.id) ?? []) {
      queue.push({ id: nb.to, dist: 1, firstHop: nb.to })
      visited.set(nb.to, { dist: 1, via: nb.to })
    }
    while (queue.length > 0) {
      const cur = queue.shift()!
      for (const nb of adj.get(cur.id) ?? []) {
        if (nb.to === start.id) continue
        if (!visited.has(nb.to)) {
          visited.set(nb.to, { dist: cur.dist + 1, via: cur.firstHop })
          queue.push({ id: nb.to, dist: cur.dist + 1, firstHop: cur.firstHop })
        }
      }
    }
    for (const [dstId, info] of visited) {
      if (info.dist < 2) continue
      const key = `${start.id}->${dstId}`
      if (directPairs.has(key) || seenTrans.has(key)) continue
      // Skip noise from mutual-sim non-canonical peers (check_mod / disp-kernel / C_equiv_b)
      if (start.label === 'check_mod' || start.label === 'disp-kernel' || start.label === 'C_equiv_b') continue
      seenTrans.add(key)
      const viaLabel = posMap.get(info.via)?.label ?? info.via.slice(0, 8)
      transitiveEdges.push({
        id: `trans:${start.id}->${dstId}`,
        source: start.id,
        target: dstId,
        kind: 'transitive',
        label: `transitive (${info.dist} hops via ${viaLabel})`,
        via: viaLabel,
      })
    }
  }

  const ceilingY = hasPowerLadder ? (rankY(7) + rankY(8)) / 2 : null
  const rankLines = Array.from({ length: maxRank + 1 }, (_, r) => ({
    y: rankY(r),
    label: hasPowerLadder
      ? (RANK_BAND_LABELS[r] ?? `RANK ${r}`)
      : (['EXTERNAL ANCHORS', 'BASE TIERS', 'INDUCTIVE / CORE', 'FULL KERNEL ⇔', 'EXTENDED'][Math.min(r, 4)]!),
    isCeiling: hasPowerLadder && r === 8,
  }))

  return { width, height, nodes: positioned, hulls, rankLines, ceilingY, transitiveEdges }
}

// ── 2. Dual-View Animated Poset <-> Main-Line Morph Engine (pure geometry) ──

export type TrustMorphRole = 'spine' | 'prover' | 'lane' | 'fold' | 'refuted'

export interface RectBox {
  x: number
  y: number
  w: number
  h: number
}

export interface TrustMorphNodeTarget {
  node: PositionedTrustNode
  role: TrustMorphRole
  lane: 'lean' | 'mid' | 'rocq'
  x0: number
  y0: number
  w0: number
  h0: number
  x1: number
  y1: number
  w1: number
  h1: number
  shortChip?: 'L' | 'R'
}

export interface TrustMorphHullTarget {
  id: string
  label: string
  badge: string
  r0: RectBox
  r1: RectBox
}

export interface TrustMorphEdgeTarget {
  edge: TrustEdgeIn
  bend: number
  elbow: boolean
  fade: number
}

export interface TrustMorphSpec {
  width: number
  height: number
  ceilingY: number | null
  rankLines: { y: number; label: string; isCeiling?: boolean }[]
  nodes: TrustMorphNodeTarget[]
  hulls: TrustMorphHullTarget[]
  edges: TrustMorphEdgeTarget[]
  barsStartX: number
}

export interface MorphNodeFrame {
  id: string
  label: string
  kind: TrustNodeIn['kind']
  role: TrustMorphRole
  x: number
  y: number
  w: number
  h: number
  scale: number
  opacity: number
  labelOpacity: number
  chipOpacity: number
  shortChip?: 'L' | 'R'
}

export interface MorphHullFrame {
  id: string
  label: string
  badge: string
  x: number
  y: number
  w: number
  h: number
  dasharray: string
  labelOpacity: number
  badgeOpacity: number
}

export interface MorphEdgeFrame {
  id: string
  source: string
  target: string
  kind: TrustEdgeKind
  label: string
  citation?: string
  d: string
  opacity: number
}

export interface TrustMorphFrame {
  t: number
  declutter: number
  move: number
  route: number
  unfold: number
  nodes: MorphNodeFrame[]
  hulls: MorphHullFrame[]
  edges: MorphEdgeFrame[]
}

const lerp = (a: number, b: number, t: number) => a + (b - a) * t
const clamp01 = (v: number) => Math.max(0, Math.min(1, v))
const smoothstep = (v: number) => v * v * (3 - 2 * v)

/** Staged smoothstep channel over [a, b]. */
export function morphChannel(t: number, a: number, b: number): number {
  return smoothstep(clamp01((t - a) / (b - a)))
}

const FOLD_HOST: Record<string, string> = {
  check_mod: 'H_FULL',
  'disp-kernel': 'H_FULL',
  C_equiv_b: 'H_PURE',
  C_leaf: 'H_PURE',
  C_stem: 'H_PURE',
}

/**
 * Computes deterministic `t = 0` (full 35-node Hasse poset) and `t = 1` (compact symmetric
 * 3-lane main-line spine — or density-seated coordinates along the horizontal Busy Horizon
 * landscape when `spineXByRank` is provided) morph targets.
 */
export function layoutTrustSpine(
  poset: TrustLayoutResult,
  edges: TrustEdgeIn[],
  spineXByRank?: Record<number, number>,
): TrustMorphSpec {
  const width = Math.max(1160, poset.width)
  const height = poset.height
  const X1 = { lean: 238, mid: 330, rocq: 422 } as const

  const byLabel = new Map(poset.nodes.map(n => [n.label, n]))
  const midXForRank = (rank: number): number =>
    spineXByRank && spineXByRank[rank] != null ? spineXByRank[rank]! : X1.mid

  const laneXForNode = (n: PositionedTrustNode, lane: 'lean' | 'mid' | 'rocq', _role: TrustMorphRole): number => {
    if (!spineXByRank) return X1[lane]
    const cx = midXForRank(n.rank)
    if (lane === 'mid') return cx
    // Uniform ±82px flank keeps Lean 4 -> L and Rocq 9 -> R aligned in crisp parallel tracks
    return cx + (lane === 'lean' ? -82 : 82)
  }

  const badgeAt = (host: PositionedTrustNode) => ({
    x: midXForRank(host.rank) + host.w / 2 + 1,
    y: host.y - host.h / 2 - 1,
  })

  const nodeTargets: TrustMorphNodeTarget[] = poset.nodes.map(n => {
    const lane: 'lean' | 'mid' | 'rocq' =
      n.proverBase === 'lean4' || n.label.startsWith('Lean 4')
        ? 'lean'
        : n.proverBase === 'rocq9' || n.label.startsWith('Rocq 9')
          ? 'rocq'
          : 'mid'

    if (n.kind === 'refuted') {
      return {
        node: n,
        role: 'refuted',
        lane,
        x0: n.x,
        y0: n.y,
        w0: n.w,
        h0: n.h,
        x1: n.x + 30,
        y1: n.y,
        w1: n.w,
        h1: n.h,
      }
    }

    const hostLabel = FOLD_HOST[n.label]
    if (hostLabel && byLabel.has(hostLabel)) {
      const b = badgeAt(byLabel.get(hostLabel)!)
      return {
        node: n,
        role: 'fold',
        lane,
        x0: n.x,
        y0: n.y,
        w0: n.w,
        h0: n.h,
        x1: b.x,
        y1: b.y,
        w1: n.w,
        h1: n.h,
      }
    }

    const role: TrustMorphRole = lane === 'mid' ? 'spine' : n.kind === 'anchor' ? 'prover' : 'lane'
    const isLane = role === 'lane'
    return {
      node: n,
      role,
      lane,
      x0: n.x,
      y0: n.y,
      w0: n.w,
      h0: n.h,
      x1: laneXForNode(n, lane, role),
      y1: n.y,
      w1: isLane ? 24 : n.w,
      h1: isLane ? 24 : n.h,
      shortChip: isLane ? (lane === 'lean' ? 'L' : 'R') : undefined,
    }
  })

  const targetById = new Map(nodeTargets.map(nt => [nt.node.id, nt]))

  const hullTargets: TrustMorphHullTarget[] = poset.hulls.map(hl => {
    const isCore = hl.label.includes('H_FULL') || hl.label.includes('check_mod')
    const host = byLabel.get(isCore ? 'H_FULL' : 'H_PURE')
    const badge = isCore ? '≃ 2' : '+ 3'
    const b = host ? badgeAt(host) : { x: hl.x + hl.w / 2, y: hl.y + hl.h / 2 }
    return {
      id: hl.id,
      label: hl.label,
      badge,
      r0: { x: hl.x, y: hl.y, w: hl.w, h: hl.h },
      r1: { x: b.x - 15, y: b.y - 7, w: 30, h: 14 },
    }
  })

  const edgeTargets: TrustMorphEdgeTarget[] = []
  for (const edge of edges) {
    const a = targetById.get(edge.source)
    const b = targetById.get(edge.target)
    if (!a || !b) continue
    const dx = b.x0 - a.x0
    const dy = b.y0 - a.y0
    const gap = Math.abs(b.node.rank - a.node.rank)
    const sameCol = Math.abs(dx) < 8

    let bend = 16
    if ((sameCol && gap === 1) || (Math.abs(dy) < 4 && edge.kind === 'encoded-relative')) bend = 0
    else if (edge.kind === 'mutual') bend = -14
    else if (edge.kind === 'refuted') bend = -18
    else if (edge.kind === 'implication') bend = dx > 0 ? -36 : 36
    else if (edge.kind === 'encoded' && gap >= 3 && Math.abs(dx) > 40) bend = dx < 0 ? 58 : -58
    else if (edge.kind === 'encoded' && Math.abs(dx) > 40) bend = dx < 0 ? 22 : -22

    const elbow = edge.kind === 'encoded' && a.role === 'spine' && b.role === 'prover'
    const fade =
      edge.kind === 'refuted' ||
      edge.kind === 'mutual' ||
      a.role === 'fold' ||
      b.role === 'fold' ||
      a.role === 'refuted' ||
      b.role === 'refuted'
        ? 0
        : edge.kind === 'implication' && a.role === 'prover' && b.role === 'spine'
          ? 0.16
          : 1

    edgeTargets.push({ edge, bend, elbow, fade })
  }

  return {
    width,
    height,
    ceilingY: poset.ceilingY,
    rankLines: poset.rankLines,
    nodes: nodeTargets,
    hulls: hullTargets,
    edges: edgeTargets,
    barsStartX: 514,
  }
}

type Pt = [number, number]

function pillAnchorByAngle(cx: number, cy: number, w: number, h: number, ang: number, pad: number): Pt {
  const ux = Math.cos(ang)
  const uy = Math.sin(ang)
  const hw = w / 2 + pad
  const hh = h / 2 + pad
  const tx = Math.abs(ux) > 1e-6 ? hw / Math.abs(ux) : 1e9
  const ty = Math.abs(uy) > 1e-6 ? hh / Math.abs(uy) : 1e9
  const s = Math.min(tx, ty)
  return [cx + ux * s, cy + uy * s]
}

const angLerp = (a: number, b: number, t: number) =>
  a + ((((b - a + Math.PI * 3) % (Math.PI * 2)) - Math.PI) * t)

/** Subdivides a single cubic Bezier into 3 cubics (10 control points) via polar blossoming. */
function splitCubic3(p0: Pt, c1: Pt, c2: Pt, p3: Pt): Pt[] {
  const blossom = (r: number, s: number, t: number): Pt => {
    const f = (a: number, b: number, c: number, d: number) => {
      const ab = lerp(a, b, r)
      const bc = lerp(b, c, r)
      const cd = lerp(c, d, r)
      return lerp(lerp(ab, bc, s), lerp(bc, cd, s), t)
    }
    return [f(p0[0], c1[0], c2[0], p3[0]), f(p0[1], c1[1], c2[1], p3[1])]
  }
  const sub = (u: number, v: number): [Pt, Pt, Pt, Pt] => [
    blossom(u, u, u),
    blossom(u, u, v),
    blossom(u, v, v),
    blossom(v, v, v),
  ]
  const s1 = sub(0, 1 / 3)
  const s2 = sub(1 / 3, 2 / 3)
  const s3 = sub(2 / 3, 1)
  return [s1[0], s1[1], s1[2], s1[3], s2[1], s2[2], s2[3], s3[1], s3[2], s3[3]]
}

function lineAsCubic3(p: Pt, q: Pt): Pt[] {
  return splitCubic3(
    p,
    [lerp(p[0], q[0], 1 / 3), lerp(p[1], q[1], 1 / 3)],
    [lerp(p[0], q[0], 2 / 3), lerp(p[1], q[1], 2 / 3)],
    q,
  )
}

function fmtPt(p: Pt): string {
  return `${p[0].toFixed(1)} ${p[1].toFixed(1)}`
}

/** Evaluates node boxes, folded capsules, and kink-free 3-cubic SVG edge paths at morph progress `t ∈ [0, 1]`. */
export function evaluateTrustMorph(spec: TrustMorphSpec, rawT: number): TrustMorphFrame {
  const t = clamp01(rawT)
  const declutter = morphChannel(t, 0, 0.3)
  const move = morphChannel(t, 0.15, 0.75)
  const route = morphChannel(t, 0.3, 0.8)
  const unfold = morphChannel(t, 0.6, 1)

  const boxMap = new Map<string, { x: number; y: number; w: number; h: number }>()
  const nodes: MorphNodeFrame[] = spec.nodes.map(nt => {
    const x = lerp(nt.x0, nt.x1, move)
    const y = lerp(nt.y0, nt.y1, move)
    const w = lerp(nt.w0, nt.w1, move)
    const h = lerp(nt.h0, nt.h1, move)
    boxMap.set(nt.node.id, { x, y, w, h })
    const gone = nt.role === 'fold' ? morphChannel(t, 0.3, 0.7) : nt.role === 'refuted' ? declutter : 0
    const scale = nt.role === 'fold' ? lerp(1, 0.25, move) : 1
    const labelOpacity = nt.shortChip ? 1 - morphChannel(t, 0.12, 0.36) : 1
    const chipOpacity = nt.shortChip ? morphChannel(t, 0.5, 0.75) : 0
    return {
      id: nt.node.id,
      label: nt.node.label,
      kind: nt.node.kind,
      role: nt.role,
      x,
      y,
      w,
      h,
      scale,
      opacity: 1 - gone,
      labelOpacity,
      chipOpacity,
      shortChip: nt.shortChip,
    }
  })

  const hulls: MorphHullFrame[] = spec.hulls.map(hl => {
    const x = lerp(hl.r0.x, hl.r1.x, move)
    const y = lerp(hl.r0.y, hl.r1.y, move)
    const w = lerp(hl.r0.w, hl.r1.w, move)
    const h = lerp(hl.r0.h, hl.r1.h, move)
    return {
      id: hl.id,
      label: hl.label,
      badge: hl.badge,
      x,
      y,
      w,
      h,
      dasharray: `${lerp(4, 40, move).toFixed(1)} ${lerp(3, 0, move).toFixed(1)}`,
      labelOpacity: 1 - declutter,
      badgeOpacity: morphChannel(t, 0.65, 0.9),
    }
  })

  const edges: MorphEdgeFrame[] = []
  for (const et of spec.edges) {
    const A = boxMap.get(et.edge.source)
    const B = boxMap.get(et.edge.target)
    if (!A || !B) continue

    const dx = B.x - A.x
    const dy = B.y - A.y
    const dist = Math.hypot(dx, dy) || 1
    const ux = dx / dist
    const uy = dy / dist
    let a0 = Math.atan2(uy, ux)
    let a1 = Math.atan2(-uy, -ux)
    if (et.elbow) {
      a0 = angLerp(a0, dx < 0 ? Math.PI : 0, route)
      a1 = angLerp(a1, Math.PI / 2, route)
    }

    const p0 = pillAnchorByAngle(A.x, A.y, A.w, A.h, a0, 2)
    const p3 = pillAnchorByAngle(B.x, B.y, B.w, B.h, a1, 4)
    const bend = et.bend * (et.elbow ? 1 : 1 - route)
    const q: Pt = [(p0[0] + p3[0]) / 2 - uy * bend, (p0[1] + p3[1]) / 2 + ux * bend]
    let pts = splitCubic3(
      p0,
      [lerp(p0[0], q[0], 2 / 3), lerp(p0[1], q[1], 2 / 3)],
      [lerp(p3[0], q[0], 2 / 3), lerp(p3[1], q[1], 2 / 3)],
      p3,
    )

    if (et.elbow && route > 0) {
      const sx = Math.sign(p3[0] - p0[0]) || 1
      const sy = Math.sign(p3[1] - p0[1]) || -1
      const k = 0.5523
      const rad = Math.min(18, Math.abs(p3[0] - p0[0]) / 2, Math.abs(p3[1] - p0[1]) / 2)
      const corner: Pt = [p3[0], p0[1]]
      const elbowA: Pt = [corner[0] - sx * rad, corner[1]]
      const elbowB: Pt = [corner[0], corner[1] + sy * rad]
      const l1 = lineAsCubic3(p0, elbowA)
      const l3 = lineAsCubic3(elbowB, p3)
      // Symmetric handles at both joints avoid mid-morph curvature kinks
      const lanePts: Pt[] = [
        p0,
        l1[1]!,
        [elbowA[0] - sx * k * rad, elbowA[1]],
        elbowA,
        [elbowA[0] + sx * k * rad, elbowA[1]],
        [elbowB[0], elbowB[1] - sy * k * rad],
        elbowB,
        [elbowB[0], elbowB[1] + sy * k * rad],
        l3[8]!,
        p3,
      ]
      pts = pts.map((pt, i) => [lerp(pt[0], lanePts[i]![0], route), lerp(pt[1], lanePts[i]![1], route)])
    }

    const d = `M ${fmtPt(pts[0]!)} C ${fmtPt(pts[1]!)} ${fmtPt(pts[2]!)} ${fmtPt(pts[3]!)} C ${fmtPt(pts[4]!)} ${fmtPt(pts[5]!)} ${fmtPt(pts[6]!)} C ${fmtPt(pts[7]!)} ${fmtPt(pts[8]!)} ${fmtPt(pts[9]!)}`
    const opacity = lerp(0.95, 0.95 * et.fade, et.fade === 0 ? morphChannel(t, 0.1, 0.5) : declutter)
    edges.push({
      id: et.edge.id,
      source: et.edge.source,
      target: et.edge.target,
      kind: et.edge.kind,
      label: et.edge.label,
      citation: et.edge.citation,
      d,
      opacity,
    })
  }

  return { t, declutter, move, route, unfold, nodes, hulls, edges }
}
