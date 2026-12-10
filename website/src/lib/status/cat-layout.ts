/// Pure deterministic layout engines for:
/// 1. `layoutTrustPoset`: re-exported from `src/graph/trust-layout.ts`
/// 2. `layoutTwoCategory`: equivalence-orbit contraction + stratum compression +
///    Sugiyama barycenter crossing minimization + collision-free relaxation for
///    Disp's 2-Category (reflows cleanly on any morphism filter!).

export {
  layoutTrustPoset,
  layoutTrustSpine,
  evaluateTrustMorph,
  morphChannel,
  type TrustNodeIn,
  type TrustEdgeKind,
  type TrustEdgeIn,
  type PositionedTrustNode,
  type TrustHull,
  type TrustLayoutResult,
  type TrustMorphRole,
  type TrustMorphSpec,
  type TrustMorphFrame,
  type MorphNodeFrame,
  type MorphHullFrame,
  type MorphEdgeFrame,
} from '../../../../src/graph/trust-layout.ts'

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
