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
