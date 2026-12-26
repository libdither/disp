/// Pure deterministic layout engines for:
/// 1. `layoutTrustPoset`: re-exported from `trust-layout.ts`
/// 2. `layoutTwoCategory`: equivalence-orbit contraction + stratum compression +
///    Sugiyama barycenter crossing minimization + collision-free node & edge-label
///    relaxation for Disp's 2-Category (reflows cleanly on any morphism filter!).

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
} from './trust-layout.ts'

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
  label?: string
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

export interface CatEdgeGeom {
  id: string
  d: string
  mx: number
  my: number
  lx: number
  ly: number
  leader: boolean
  showLabel: boolean
}

export interface CatLayoutResult {
  width: number
  height: number
  nodes: PositionedCatNode[]
  hulls: CatOrbitHull[]
  strataBands: { x: number; w: number; label: string }[]
  edgeBends: Map<string, number>
  edgeGeoms: Map<string, CatEdgeGeom>
}

const STRATUM_NAMES = ['0 · GROUND & REPRS', '1 · FUNCTORS & CONTAINERS', '2 · EFFECTS & ALGEBRA', '3 · MACHINES & SYNTAX']

function nodeRadius(m: CatObjIn, inOrbitCanon = false): number {
  const baseR = inOrbitCanon ? 25 : m.degree >= 25 ? 25 : m.degree >= 10 ? 22 : 20
  // Fit mono label inside disc (9.2px JetBrains Mono ≈ 5.5px/char)
  const charHalf = m.id.length >= 8 ? 2.9 : 3.05
  return Math.max(baseR, Math.ceil(m.id.length * charHalf + 6))
}

export function layoutTwoCategory(objects: CatObjIn[], edges: CatEdgeIn[]): CatLayoutResult {
  const width = 1180
  const height = 540
  if (objects.length === 0) {
    return { width, height, nodes: [], hulls: [], strataBands: [], edgeBends: new Map(), edgeGeoms: new Map() }
  }

  const objById = new Map(objects.map(o => [o.id, o]))
  const selfLoopIds = new Set(edges.filter(e => e.dom === e.cod).map(e => e.dom))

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
      const hasLoop = sorted.some(m => selfLoopIds.has(m.id))
      const sn: SuperNode = {
        id: sid,
        members: sorted,
        stratum: strat,
        weight: sorted.reduce((acc, m) => acc + m.degree, 0),
        x: 0,
        y: 0,
        w: 248,
        h: Math.max(hasLoop ? 186 : 162, (sorted.length - 1) * 92 + (hasLoop ? 106 : 86)),
      }
      superNodes.push(sn)
      for (const m of sorted) {
        superByObj.set(m.id, sid)
        handled.add(m.id)
      }
    } else {
      const sid = `single:${o.id}`
      const r = nodeRadius(o)
      const extraTop = selfLoopIds.has(o.id) ? 44 : 0
      superNodes.push({
        id: sid,
        members: [o],
        stratum: o.stratum,
        weight: o.degree,
        x: 0,
        y: 0,
        w: r * 2 + 24,
        h: r * 2 + 28 + extraTop,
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
  const padX = 56
  const padTop = 58
  const padBot = 46
  const maxColNeed = Math.max(...cols.map(col => col.reduce((s, sn) => s + sn.h, 0) + (col.length + 1) * 34))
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
    const gap = Math.max(24, (usableH - totalH) / (col.length + 1))
    let cursorY = padTop + gap

    for (const sn of col) {
      sn.x = cx
      sn.y = cursorY + sn.h / 2
      cursorY += sn.h + gap

      if (sn.members.length === 1) {
        const m = sn.members[0]!
        const r = nodeRadius(m)
        const loopShift = selfLoopIds.has(m.id) ? 16 : 0
        nodes.push({ ...m, x: sn.x, y: sn.y + loopShift, r })
      } else {
        // Expand equivalence orbit: canonical type on left, isomorphic reprs stacked on right
        const canon = sn.members[0]!
        const reprs = sn.members.slice(1)
        const maxSpan = Math.min(82, colW * 0.32)
        const leftX = sn.x - maxSpan
        const rightX = sn.x + maxSpan
        const canonR = nodeRadius(canon, true)
        const canonLoopShift = selfLoopIds.has(canon.id) ? 14 : 0
        const cy = sn.y + canonLoopShift
        nodes.push({ ...canon, x: leftX, y: cy, r: canonR })
        const stepY = 92
        const span = (reprs.length - 1) * stepY
        reprs.forEach((rep, i) => {
          const ry = cy - span / 2 + i * stepY
          nodes.push({ ...rep, x: rightX, y: ry, r: nodeRadius(rep) })
        })
        const orbitMembers = nodes.slice(nodes.length - sn.members.length)
        const minX = Math.min(...orbitMembers.map(m => m.x - m.r)) - 18
        const maxX = Math.max(...orbitMembers.map(m => m.x + m.r)) + 18
        const minY = Math.min(...orbitMembers.map(m => m.y - m.r - (selfLoopIds.has(m.id) ? 46 : 0))) - 18
        const maxY = Math.max(...orbitMembers.map(m => m.y + m.r)) + 18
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

  // Pairwise repulsion between nodes + keep non-orbit nodes outside orbit hulls
  const inOrbit = new Set<string>()
  for (const sn of superNodes) {
    if (sn.members.length > 1) sn.members.forEach(m => inOrbit.add(m.id))
  }
  for (let step = 0; step < 24; step++) {
    for (let i = 0; i < nodes.length; i++) {
      for (let j = i + 1; j < nodes.length; j++) {
        const a = nodes[i]!, b = nodes[j]!
        if (inOrbit.has(a.id) && inOrbit.has(b.id) && a.equivClass === b.equivClass) continue
        const dx = b.x - a.x
        const dy = b.y - a.y
        const dist = Math.hypot(dx, dy) || 0.1
        const minDist = a.r + b.r + 44
        if (dist < minDist) {
          const push = (minDist - dist) * 0.38
          const ux = dx / dist
          const uy = dy / dist
          if (!inOrbit.has(a.id)) {
            a.x = Math.max(a.r + 18, Math.min(width - a.r - 18, a.x - ux * push * 0.3))
            a.y = Math.max(padTop + a.r, Math.min(finalHeight - padBot - a.r, a.y - uy * push))
          }
          if (!inOrbit.has(b.id)) {
            b.x = Math.max(b.r + 18, Math.min(width - b.r - 18, b.x + ux * push * 0.3))
            b.y = Math.max(padTop + b.r, Math.min(finalHeight - padBot - b.r, b.y + uy * push))
          }
        }
      }
    }
    for (const n of nodes) {
      if (inOrbit.has(n.id)) continue
      for (const h of hulls) {
        const pad = n.r + 22
        const cx = Math.max(h.x, Math.min(h.x + h.w, n.x))
        const cy = Math.max(h.y, Math.min(h.y + h.h, n.y))
        const dx = n.x - cx
        const dy = n.y - cy
        const dist = Math.hypot(dx, dy)
        if (dist < pad) {
          const push = (pad - dist) * 0.5
          const uy = dist > 0.1 ? dy / dist : (n.y < h.y + h.h / 2 ? -1 : 1)
          n.y = Math.max(padTop + n.r, Math.min(finalHeight - padBot - n.r, n.y + uy * push))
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
      edgeBends.set(e.id, e.kind === 'equiv' ? -14 : 20)
    } else {
      grp.forEach((e, i) => {
        const sign = e.dom < e.cod ? 1 : -1
        const offset = (i - (grp.length - 1) / 2) * 36
        edgeBends.set(e.id, (offset === 0 ? 22 : offset) * sign)
      })
    }
  }

  // Stage 6: Build exact Bézier curves & run deterministic 2D label collision relaxation
  const posById = new Map(nodes.map(n => [n.id, n]))
  const edgeGeoms = new Map<string, CatEdgeGeom>()
  interface LabelBox {
    id: string
    ax: number
    ay: number
    x: number
    y: number
    hw: number
    hh: number
    locked: boolean
  }
  const boxes: LabelBox[] = []
  const showFnLabels = edges.length <= 24

  for (const e of edges) {
    const s = posById.get(e.dom)
    const t = posById.get(e.cod)
    if (!s || !t) continue
    const showLabel = e.dom === e.cod ? e.kind === 'opt' || e.kind === 'equiv' : e.kind !== 'fn' || showFnLabels

    if (e.dom === e.cod) {
      const top = s.y - s.r
      const d = `M ${(s.x - 9).toFixed(1)} ${(top - 1).toFixed(1)} C ${(s.x - 32).toFixed(1)} ${(top - 42).toFixed(1)}, ${(s.x + 32).toFixed(1)} ${(top - 42).toFixed(1)}, ${(s.x + 9).toFixed(1)} ${(top - 3).toFixed(1)}`
      const mx = s.x
      const my = top - 32
      const ly = top - 37
      edgeGeoms.set(e.id, { id: e.id, d, mx, my, lx: mx, ly, leader: false, showLabel })
      if (showLabel && e.label) {
        boxes.push({ id: e.id, ax: mx, ay: ly, x: mx, y: ly, hw: (e.label.length * 5.3 + 12) / 2, hh: 8, locked: true })
      }
      continue
    }

    const dx = t.x - s.x
    const dy = t.y - s.y
    const dist = Math.hypot(dx, dy) || 1
    const ux = dx / dist
    const uy = dy / dist
    const x1 = s.x + ux * (s.r + 3)
    const y1 = s.y + uy * (s.r + 3)
    const x2 = t.x - ux * (t.r + 6)
    const y2 = t.y - uy * (t.r + 6)
    const bend = edgeBends.get(e.id) ?? 20
    const cx = (x1 + x2) / 2 - uy * bend
    const cy = (y1 + y2) / 2 + ux * bend
    // True quadratic Bézier midpoint at t = 0.5
    const mx = 0.25 * x1 + 0.5 * cx + 0.25 * x2
    const my = 0.25 * y1 + 0.5 * cy + 0.25 * y2
    const ly = my - 6
    const d = `M ${x1.toFixed(1)} ${y1.toFixed(1)} Q ${cx.toFixed(1)} ${cy.toFixed(1)} ${x2.toFixed(1)} ${y2.toFixed(1)}`
    edgeGeoms.set(e.id, { id: e.id, d, mx, my, lx: mx, ly, leader: false, showLabel })
    if (showLabel && e.label) {
      boxes.push({ id: e.id, ax: mx, ay: ly, x: mx, y: ly, hw: (e.label.length * 5.3 + 12) / 2, hh: 8.5, locked: false })
    }
  }

  // 36 deterministic passes: separate label-label, label-node, and label-orbit-header overlaps
  for (let iter = 0; iter < 36; iter++) {
    for (let i = 0; i < boxes.length; i++) {
      const a = boxes[i]!
      for (let j = i + 1; j < boxes.length; j++) {
        const b = boxes[j]!
        const dx = b.x - a.x
        const dy = b.y - a.y
        const ox = a.hw + b.hw - Math.abs(dx)
        const oy = a.hh + b.hh - Math.abs(dy)
        if (ox > 0 && oy > 0) {
          // Prefer vertical push (labels are short & wide)
          if (oy <= ox * 0.9) {
            const dir = dy >= 0 ? 1 : -1
            const step = (oy + 1) * 0.55
            if (!a.locked && !b.locked) {
              a.y -= dir * step
              b.y += dir * step
            } else if (!a.locked) {
              a.y -= dir * step * 1.8
            } else if (!b.locked) {
              b.y += dir * step * 1.8
            }
          } else {
            const dir = dx >= 0 ? 1 : -1
            const step = (ox + 1) * 0.35
            if (!a.locked && !b.locked) {
              a.x -= dir * step
              b.x += dir * step
            } else if (!a.locked) {
              a.x -= dir * step * 1.6
            } else if (!b.locked) {
              b.x += dir * step * 1.6
            }
          }
        }
      }
    }

    for (const b of boxes) {
      if (b.locked) continue
      // Push label box away from every node circle
      for (const o of nodes) {
        const padR = o.r + 8
        const nearX = Math.max(b.x - b.hw, Math.min(b.x + b.hw, o.x))
        const nearY = Math.max(b.y - b.hh, Math.min(b.y + b.hh, o.y))
        const dx = nearX - o.x
        const dy = nearY - o.y
        const dist = Math.hypot(dx, dy)
        if (dist < padR) {
          const push = (padR - dist) * 0.65
          if (dist > 0.1) {
            b.x += (dx / dist) * push * 0.6
            b.y += (dy / dist) * push
          } else {
            b.y += (b.y >= o.y ? 1 : -1) * push
          }
        }
      }
      // Keep clear of orbit hull top labels
      for (const h of hulls) {
        const lblTop = h.y - 16
        const lblBot = h.y + 4
        if (b.x + b.hw > h.x && b.x - b.hw < h.x + h.w && b.y + b.hh > lblTop && b.y - b.hh < lblBot) {
          b.y = b.y < h.y - 6 ? lblTop - b.hh - 2 : lblBot + b.hh + 2
        }
      }
      // Gentle tether toward edge midpoint + canvas clamp
      b.x += (b.ax - b.x) * 0.04
      b.y += (b.ay - b.y) * 0.04
      b.x = Math.max(b.hw + 8, Math.min(width - b.hw - 8, b.x))
      b.y = Math.max(54, Math.min(finalHeight - 14, b.y))
    }
  }

  for (const b of boxes) {
    const g = edgeGeoms.get(b.id)
    if (!g) continue
    g.lx = b.x
    g.ly = b.y
    g.leader = Math.hypot(b.x - g.mx, b.y - g.my) > 22
  }

  return { width, height: finalHeight, nodes, hulls, strataBands, edgeBends, edgeGeoms }
}
