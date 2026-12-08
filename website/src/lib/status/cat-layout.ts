/// Pure deterministic layout engines for:
/// 1. `layoutTrustPoset`: round-node Gödel-Löb partial-order Hasse diagram with
///    mutual-simulation equivalence capsules and right-flank refutations.
/// 2. `layoutTwoCategory`: equivalence-orbit contraction + stratum compression +
///    Sugiyama barycenter crossing minimization + collision-free relaxation for
///    Disp's 2-Category (reflows cleanly on any morphism filter!).

export interface TrustNodeIn {
  id: string
  label: string
  kind: 'anchor' | 'sound' | 'refuted'
  shortId: string
  anchors: string[]
  equivGroup?: string
}

export interface TrustEdgeIn {
  id: string
  source: string
  target: string
  kind: 'anchor' | 'reduces' | 'mutual' | 'refuted'
  label: string
}

export interface PositionedTrustNode extends TrustNodeIn {
  x: number
  y: number
  r: number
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
  rankLines: { y: number; label: string }[]
}

export function layoutTrustPoset(nodes: TrustNodeIn[], edges: TrustEdgeIn[]): TrustLayoutResult {
  const width = 940
  const height = 540

  // Separate anchors (rank 0 bedrock), sound checkers (rank 1 = weakest H_PURE -> top = strongest H_FULL), refuted (right flank)
  const anchors = nodes.filter(n => n.kind === 'anchor')
  const refuted = nodes.filter(n => n.kind === 'refuted')
  const sounds = nodes.filter(n => n.kind === 'sound')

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
  for (const s of sounds) eqParent.set(s.id, s.id)
  for (const e of edges) {
    if (e.kind === 'mutual' && eqParent.has(e.source) && eqParent.has(e.target)) {
      union(e.source, e.target)
    }
  }
  for (const s of sounds) {
    if (s.equivGroup) {
      const peer = sounds.find(o => o.equivGroup === s.equivGroup && o.id !== s.id)
      if (peer) union(s.id, peer.id)
    }
  }

  // `reduces` points from weaker checker (source) -> stronger checker (target)
  // so target sits HIGHER in proof power than source (H_PURE=1 < H_BASE=2 < H_IND=3 < H_FULL=4)!
  const rank = new Map<string, number>()
  for (const a of anchors) rank.set(a.id, 0)
  for (const s of sounds) rank.set(s.id, 1)

  for (let iter = 0; iter < 12; iter++) {
    let changed = false
    for (const e of edges) {
      if (e.kind !== 'reduces') continue
      if (!eqParent.has(e.source) || !eqParent.has(e.target)) continue
      if (find(e.source) === find(e.target)) continue
      const sr = rank.get(e.source) ?? 1
      const tr = rank.get(e.target) ?? 1
      const next = Math.min(4, sr + 1)
      if (next > tr) {
        rank.set(e.target, next)
        changed = true
      }
    }
    // Sync rank across mutual-simulation equivalence classes
    const maxByClass = new Map<string, number>()
    for (const s of sounds) {
      const c = find(s.id)
      maxByClass.set(c, Math.max(maxByClass.get(c) ?? 1, rank.get(s.id) ?? 1))
    }
    for (const s of sounds) {
      const nr = maxByClass.get(find(s.id)) ?? 1
      if (nr !== rank.get(s.id)) {
        rank.set(s.id, nr)
        changed = true
      }
    }
    if (!changed) break
  }

  // Group nodes by rank (0 = bottom anchors, 1 = H_PURE ... maxRank = H_FULL mutual-sim class at top!)
  const maxRank = Math.max(2, ...[...rank.values()])
  const rankBuckets = new Map<number, TrustNodeIn[]>()
  for (let r = 0; r <= maxRank; r++) rankBuckets.set(r, [])
  for (const a of anchors) rankBuckets.get(0)!.push(a)
  for (const s of sounds) rankBuckets.get(rank.get(s.id) ?? 1)!.push(s)

  // Keep mutual-simulation peers adjacent within their rank bucket!
  for (const [, bucket] of rankBuckets) {
    bucket.sort((a, b) => {
      const ca = eqParent.has(a.id) ? find(a.id) : a.id
      const cb = eqParent.has(b.id) ? find(b.id) : b.id
      return ca.localeCompare(cb) || a.label.localeCompare(b.label)
    })
  }

  const leftPad = 128
  const soundRight = refuted.length > 0 ? 730 : 860
  const topY = 106
  const botY = height - 60
  const rankY = (r: number) => botY - (r / maxRank) * (botY - topY)

  const positioned: PositionedTrustNode[] = []
  const posMap = new Map<string, PositionedTrustNode>()

  for (let r = 0; r <= maxRank; r++) {
    const bucket = rankBuckets.get(r)!
    const y = rankY(r)
    const n = bucket.length
    bucket.forEach((node, i) => {
      const frac = n === 1 ? 0.5 : (i + 0.5) / n
      const x = leftPad + frac * (soundRight - leftPad)
      // Gentle vertical stagger on wide ranks so horizontal edges curve visibly
      const yOff = n >= 3 && i % 2 === 1 ? -14 : 0
      const rad = node.kind === 'anchor' ? 27 : node.label === 'H_FULL' ? 28 : 24
      const pn: PositionedTrustNode = { ...node, x, y: y + yOff, r: rad, rank: r }
      positioned.push(pn)
      posMap.set(node.id, pn)
    })
  }

  // Position refuted/rejected checkers on the right flank near their refutation target
  const refX = 842
  refuted.forEach((node, idx) => {
    const edge = edges.find(e => e.source === node.id || e.target === node.id)
    const peerId = edge ? (edge.source === node.id ? edge.target : edge.source) : null
    const peer = peerId ? posMap.get(peerId) : null
    const baseY = peer ? peer.y : topY + 70 + idx * 115
    const y = Math.max(96, Math.min(height - 96, baseY + (idx % 2 === 0 ? -18 : 26)))
    const pn: PositionedTrustNode = { ...node, x: refX, y, r: 24, rank: -1 }
    positioned.push(pn)
    posMap.set(node.id, pn)
  })
  // Prevent refuted nodes from colliding with each other
  const refNodes = positioned.filter(p => p.kind === 'refuted').sort((a, b) => a.y - b.y)
  for (let i = 1; i < refNodes.length; i++) {
    if (refNodes[i]!.y - refNodes[i - 1]!.y < 86) {
      refNodes[i]!.y = refNodes[i - 1]!.y + 86
    }
  }

  // Build dashed mutual-simulation capsules around equivalence classes with >= 2 members
  const classMembers = new Map<string, PositionedTrustNode[]>()
  for (const p of positioned) {
    if (p.kind !== 'sound') continue
    const c = find(p.id)
    if (!classMembers.has(c)) classMembers.set(c, [])
    classMembers.get(c)!.push(p)
  }
  const hulls: TrustHull[] = []
  for (const [cid, members] of classMembers) {
    if (members.length < 2) continue
    const minX = Math.min(...members.map(m => m.x - m.r)) - 18
    const maxX = Math.max(...members.map(m => m.x + m.r)) + 18
    const minY = Math.min(...members.map(m => m.y - m.r)) - 16
    const maxY = Math.max(...members.map(m => m.y + m.r)) + 16
    hulls.push({
      id: `hull:${cid}`,
      label: `MUTUAL SIMULATION CLASS (${members.map(m => m.label).join(' ⇔ ')})`,
      x: minX,
      y: minY,
      w: maxX - minX,
      h: maxY - minY,
    })
  }

  const rankLabels = ['EXTERNAL ANCHORS', 'BASE TIERS', 'INDUCTIVE / CORE', 'FULL KERNEL ⇔', 'EXTENDED']
  const rankLines = Array.from({ length: maxRank + 1 }, (_, r) => ({
    y: rankY(r),
    label: rankLabels[Math.min(r, rankLabels.length - 1)]!,
  }))

  return { width, height, nodes: positioned, hulls, rankLines }
}

// ── 2. Intelligent 2-Category Layout (Equivalence Orbits + Barycenter Sugiyama + Relaxation) ──

export interface CatObjIn {
  id: string
  kind: string
  stratum: number
  equivClass: string | null
  degree: number
}

export interface CatEdgeIn {
  id: string
  dom: string
  cod: string
  kind: 'equiv' | 'opt' | 'functor' | 'fn'
  count: number
}

export interface PositionedCatNode extends CatObjIn {
  x: number
  y: number
  r: number
}

export interface CatOrbitHull {
  id: string
  label: string
  x: number
  y: number
  w: number
  h: number
}

export interface CatEdgeCurve {
  id: string
  bend: number
}

export interface CatLayoutResult {
  width: number
  height: number
  nodes: PositionedCatNode[]
  hulls: CatOrbitHull[]
  strataBands: { x: number; w: number; label: string }[]
  edgeBends: Map<string, number>
}

const STRATUM_NAMES = ['0 · GROUND & REPRS', '1 · FUNCTORS & CONTAINERS', '2 · EFFECTS & ALGEBRA', '3 · MACHINES & SYNTAX']

export function layoutTwoCategory(objects: CatObjIn[], edges: CatEdgeIn[]): CatLayoutResult {
  const width = 940
  const height = 480
  if (objects.length === 0) {
    return { width, height, nodes: [], hulls: [], strataBands: [], edgeBends: new Map() }
  }

  const objById = new Map(objects.map(o => [o.id, o]))

  // Stage 1: Contract equivalence-class orbits (`Nat ≃ BinNat ≃ U64`, `List ≃ SnocList ≃ DiffList`)
  // Only contract when at least 2 members of that equivClass are currently visible!
  const eqGroups = new Map<string, CatObjIn[]>()
  for (const o of objects) {
    if (o.equivClass) {
      if (!eqGroups.has(o.equivClass)) eqGroups.set(o.equivClass, [])
      eqGroups.get(o.equivClass)!.push(o)
    }
  }

  interface SuperNode {
    id: string
    members: CatObjIn[]
    stratum: number
    weight: number
    x: number
    y: number
    w: number
    h: number
  }

  const superByObj = new Map<string, string>()
  const superNodes: SuperNode[] = []
  const handled = new Set<string>()

  for (const o of objects) {
    if (handled.has(o.id)) continue
    const grp = o.equivClass ? eqGroups.get(o.equivClass) : undefined
    if (grp && grp.length > 1) {
      // Canonical member first (non-repr, highest degree) — orbit inherits canonical member's stratum!
      const sorted = [...grp].sort((a, b) => (a.kind === 'repr' ? 1 : 0) - (b.kind === 'repr' ? 1 : 0) || b.degree - a.degree)
      const sid = `orbit:${o.equivClass}`
      const strat = sorted[0]!.stratum
      const sn: SuperNode = {
        id: sid,
        members: sorted,
        stratum: strat,
        weight: sorted.reduce((acc, m) => acc + m.degree, 0),
        x: 0,
        y: 0,
        w: 175,
        h: Math.max(118, (sorted.length - 1) * 72 + 54),
      }
      superNodes.push(sn)
      for (const m of sorted) {
        superByObj.set(m.id, sid)
        handled.add(m.id)
      }
    } else {
      const sid = `single:${o.id}`
      superNodes.push({
        id: sid,
        members: [o],
        stratum: o.stratum,
        weight: o.degree,
        x: 0,
        y: 0,
        w: 64,
        h: 64,
      })
      superByObj.set(o.id, sid)
      handled.add(o.id)
    }
  }

  // Stage 2: Compress active horizontal strata so sparse filter subsets use the full width!
  const activeStrata = [...new Set(superNodes.map(s => s.stratum))].sort((a, b) => a - b)
  const colOfStratum = new Map(activeStrata.map((st, idx) => [st, idx]))
  const cols: SuperNode[][] = activeStrata.map(() => [])
  for (const sn of superNodes) cols[colOfStratum.get(sn.stratum)!]!.push(sn)

  // Build super-graph adjacency for barycenter crossing minimization
  const adj = new Map<string, { peer: string; w: number }[]>()
  for (const sn of superNodes) adj.set(sn.id, [])
  for (const e of edges) {
    const a = superByObj.get(e.dom)
    const b = superByObj.get(e.cod)
    if (!a || !b || a === b) continue
    const w = e.kind === 'equiv' ? 8 : e.kind === 'opt' ? 5 : e.kind === 'functor' ? 3 : 1 + Math.log2(e.count + 1)
    adj.get(a)!.push({ peer: b, w })
    adj.get(b)!.push({ peer: a, w })
  }

  // Initial deterministic sort by total degree within each column
  for (const col of cols) {
    col.sort((a, b) => b.weight - a.weight || a.id.localeCompare(b.id))
  }

  // Stage 3: 4 forward + backward Sugiyama barycenter sweeps to minimize edge crossings!
  const indexOfSuper = new Map<string, number>()
  const refreshIdx = () => {
    for (const col of cols) col.forEach((sn, i) => indexOfSuper.set(sn.id, (i + 0.5) / Math.max(1, col.length)))
  }
  refreshIdx()
  for (let sweep = 0; sweep < 4; sweep++) {
    for (let c = 1; c < cols.length; c++) {
      cols[c]!.sort((a, b) => barycenter(a.id, cols[c - 1]!) - barycenter(b.id, cols[c - 1]!))
      refreshIdx()
    }
    for (let c = cols.length - 2; c >= 0; c--) {
      cols[c]!.sort((a, b) => barycenter(a.id, cols[c + 1]!) - barycenter(b.id, cols[c + 1]!))
      refreshIdx()
    }
  }
  function barycenter(sid: string, neighborCol: SuperNode[]): number {
    const allowed = new Set(neighborCol.map(n => n.id))
    let num = 0
    let den = 0
    for (const nb of adj.get(sid) ?? []) {
      if (!allowed.has(nb.peer)) continue
      num += (indexOfSuper.get(nb.peer) ?? 0.5) * nb.w
      den += nb.w
    }
    return den > 0 ? num / den : indexOfSuper.get(sid) ?? 0.5
  }

  // Stage 4: Place super-nodes in columns + expand equivalence orbits + relax overlaps!
  const padX = 48
  const padTop = 76
  const padBot = 54
  const maxColNeed = Math.max(...cols.map(col => col.reduce((s, sn) => s + sn.h, 0) + (col.length + 1) * 32))
  const finalHeight = Math.max(height, maxColNeed + padTop + padBot)
  const usableW = width - padX * 2
  const usableH = finalHeight - padTop - padBot
  const colW = usableW / Math.max(1, cols.length)

  const strataBands = activeStrata.map((st, idx) => ({
    x: padX + idx * colW,
    w: colW,
    label: STRATUM_NAMES[st] ?? `STRATUM ${st}`,
  }))

  const nodes: PositionedCatNode[] = []
  const hulls: CatOrbitHull[] = []

  cols.forEach((col, cIdx) => {
    const cx = padX + (cIdx + 0.5) * colW
    const totalH = col.reduce((s, sn) => s + sn.h, 0)
    const gap = Math.max(20, (usableH - totalH) / (col.length + 1))
    let cursorY = padTop + gap

    for (const sn of col) {
      sn.x = cx
      sn.y = cursorY + sn.h / 2
      cursorY += sn.h + gap

      if (sn.members.length === 1) {
        const m = sn.members[0]!
        const r = m.degree >= 25 ? 25 : m.degree >= 10 ? 22 : 19
        nodes.push({ ...m, x: sn.x, y: sn.y, r })
      } else {
        // Expand equivalence orbit: canonical type on left, isomorphic reprs stacked on right!
        const canon = sn.members[0]!
        const reprs = sn.members.slice(1)
        const leftX = sn.x - 46
        const rightX = sn.x + 54
        const canonR = 24
        nodes.push({ ...canon, x: leftX, y: sn.y, r: canonR })
        const span = (reprs.length - 1) * 66
        reprs.forEach((rep, i) => {
          const ry = sn.y - span / 2 + i * 66
          nodes.push({ ...rep, x: rightX, y: ry, r: 21 })
        })
        const orbitMembers = nodes.slice(nodes.length - sn.members.length)
        const minX = Math.min(...orbitMembers.map(m => m.x - m.r)) - 14
        const maxX = Math.max(...orbitMembers.map(m => m.x + m.r)) + 14
        const minY = Math.min(...orbitMembers.map(m => m.y - m.r)) - 14
        const maxY = Math.max(...orbitMembers.map(m => m.y + m.r)) + 14
        hulls.push({
          id: sn.id,
          label: `${canon.id} ≃ ORBIT`,
          x: minX,
          y: minY,
          w: maxX - minX,
          h: maxY - minY,
        })
      }
    }
  })

  // Gentle collision-free pairwise repulsion (keeping orbit members rigid)
  const inOrbit = new Set<string>()
  for (const sn of superNodes) {
    if (sn.members.length > 1) sn.members.forEach(m => inOrbit.add(m.id))
  }
  for (let step = 0; step < 18; step++) {
    for (let i = 0; i < nodes.length; i++) {
      for (let j = i + 1; j < nodes.length; j++) {
        const a = nodes[i]!, b = nodes[j]!
        if (inOrbit.has(a.id) && inOrbit.has(b.id) && a.equivClass === b.equivClass) continue
        const dx = b.x - a.x
        const dy = b.y - a.y
        const dist = Math.hypot(dx, dy) || 0.1
        const minDist = a.r + b.r + 30
        if (dist < minDist) {
          const push = (minDist - dist) * 0.35
          const ux = dx / dist
          const uy = dy / dist
          if (!inOrbit.has(a.id)) {
            a.x = Math.max(46, Math.min(width - 46, a.x - ux * push * 0.35))
            a.y = Math.max(padTop, Math.min(finalHeight - padBot, a.y - uy * push))
          }
          if (!inOrbit.has(b.id)) {
            b.x = Math.max(46, Math.min(width - 46, b.x + ux * push * 0.35))
            b.y = Math.max(padTop, Math.min(finalHeight - padBot, b.y + uy * push))
          }
        }
      }
    }
  }

  // Stage 5: Assign distinct Bézier bends to parallel/bidirectional bundles so edges never collide
  const edgeBends = new Map<string, number>()
  const pairGroups = new Map<string, CatEdgeIn[]>()
  for (const e of edges) {
    if (e.dom === e.cod) continue
    if (!objById.has(e.dom) || !objById.has(e.cod)) continue
    const k = e.dom < e.cod ? `${e.dom}|${e.cod}` : `${e.cod}|${e.dom}`
    if (!pairGroups.has(k)) pairGroups.set(k, [])
    pairGroups.get(k)!.push(e)
  }
  for (const grp of pairGroups.values()) {
    if (grp.length === 1) {
      const e = grp[0]!
      edgeBends.set(e.id, e.kind === 'equiv' ? -14 : 16)
    } else {
      grp.forEach((e, i) => {
        const sign = e.dom < e.cod ? 1 : -1
        const offset = (i - (grp.length - 1) / 2) * 28
        edgeBends.set(e.id, (offset === 0 ? 18 : offset) * sign)
      })
    }
  }

  return { width, height: finalHeight, nodes, hulls, strataBands, edgeBends }
}
