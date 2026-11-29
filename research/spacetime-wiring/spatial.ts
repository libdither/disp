/// 2D spatial layout, fault-aware BFS wire router, and tick-by-tick physical cell-grid simulator
/// (with explicit wire-hop delay, local reconfiguration waves, drop heat vents, and † reverse mode).

import type { Box, CostVec, PrimOp, Val, Wire, WireKind } from './calculus.js'
import { analyzeReversibility, boxBoundary, vBit, vQubit } from './calculus.js'
import type { PhysicsParams } from './physics.js'
import { cellFaultProb, gateDelayNs, gateSwitchFJ, landauerFJ, wireHopFJ, zeroCost } from './physics.js'

export type NodeKind = 'in' | 'out' | 'prim' | 'seal' | 'run' | 'init' | 'drop' | 'quote' | 'loop-head' | 'codec'

export interface GridNode {
  readonly id: string
  readonly boxId: string
  readonly kind: NodeKind
  readonly label: string
  readonly sublabel?: string
  readonly op?: PrimOp
  readonly reversible: boolean
  readonly box?: Box
  col: number
  row: number
  readonly inCount: number
  readonly outCount: number
  // Live visual state
  lastVal?: string
  heatFlash: number
  reconfigFlash: number
  errorFlag: boolean
}

export interface GridWire {
  readonly id: string
  readonly fromNode: number
  readonly fromPort: number
  readonly toNode: number
  readonly toPort: number
  readonly wire: Wire
  readonly isFeedback: boolean
  readonly isConfig: boolean
  path: [number, number][]
  broken: boolean
}

export interface SignalPulse {
  readonly wireIdx: number
  step: number // index along wire.path (0..path.length-1)
  readonly dir: 1 | -1 // +1 forward, -1 backward († inverse)
  readonly val: Val
  readonly bitVal: 0 | 1
  readonly glitched: boolean
  delay: number
}

export interface HeatPuff {
  readonly col: number
  readonly row: number
  age: number // 0..1
  readonly fJ: number
  readonly label: string
}

export interface SpatialGraph {
  cols: number
  rows: number
  nodes: GridNode[]
  wires: GridWire[]
  hasConfigRail: boolean
  configLabel: string
  reversible: boolean
  baseHops: number
}

// ── Primitive operational semantics (deterministic + optional physical noise) ──

export function valBit(v: Val | undefined): 0 | 1 {
  if (!v) return 0
  if (v.tag === 'bit') return v.v
  if (v.tag === 'qubit') return v.errX ? (1 - v.basis) as 0 | 1 : v.basis
  if (v.tag === 'analog') return v.v >= 0.5 ? 1 : 0
  return 0
}

export function formatVal(v: Val | undefined): string {
  if (!v) return '?'
  if (v.tag === 'bit') return String(v.v)
  if (v.tag === 'qubit') return `|${v.basis}⟩${v.errX ? 'X' : ''}${v.errZ ? 'Z' : ''}`
  if (v.tag === 'analog') return v.v.toFixed(2)
  if (v.tag === 'code') return `⌈${v.box.tag}⌉`
  if (v.tag === 'bus') return `bus:${v.load}`
  return '△'
}

export function evalPrimOp(
  op: PrimOp,
  ins: Val[],
  params: Record<string, number | string> | undefined,
  rng: () => number,
  noiseP: number,
  thickness: number
): { outs: Val[]; droppedBits: number; errorsCaught: number; logicalErr: boolean } {
  const b = (i: number): 0 | 1 => valBit(ins[i])
  const noisy = (ideal: 0 | 1): { v: 0 | 1; caught: number; err: boolean } => {
    if (noiseP <= 0) return { v: ideal, caught: 0, err: false }
    let ones = 0, flips = 0
    for (let k = 0; k < thickness; k++) {
      const flip = rng() < noiseP
      if (flip) flips++
      ones += flip ? 1 - ideal : ideal
    }
    const maj = (ones > thickness / 2 ? 1 : 0) as 0 | 1
    const err = maj !== ideal
    const caught = flips > 0 && !err ? flips : 0
    return { v: maj, caught, err }
  }

  let caught = 0
  let logErr = false
  const emit = (ideal: 0 | 1): Val => {
    const r = noisy(ideal)
    caught += r.caught
    if (r.err) logErr = true
    return vBit(r.v)
  }

  switch (op) {
    case 'ID': return { outs: [ins[0] ?? vBit(0)], droppedBits: 0, errorsCaught: 0, logicalErr: false }
    case 'NOT': return { outs: [emit((1 - b(0)) as 0 | 1)], droppedBits: 0, errorsCaught: caught, logicalErr: logErr }
    case 'CNOT': {
      const x = b(0), y = b(1)
      return { outs: [emit(x), emit((x ^ y) as 0 | 1)], droppedBits: 0, errorsCaught: caught, logicalErr: logErr }
    }
    case 'TOFFOLI': {
      const x = b(0), y = b(1), z = b(2)
      return { outs: [emit(x), emit(y), emit((z ^ (x & y)) as 0 | 1)], droppedBits: 0, errorsCaught: caught, logicalErr: logErr }
    }
    case 'FREDKIN': {
      const c = b(0), x = b(1), y = b(2)
      return { outs: [emit(c), emit(c ? y : x), emit(c ? x : y)], droppedBits: 0, errorsCaught: caught, logicalErr: logErr }
    }
    case 'XOR': return { outs: [emit((b(0) ^ b(1)) as 0 | 1)], droppedBits: 1, errorsCaught: caught, logicalErr: logErr }
    case 'AND': return { outs: [emit((b(0) & b(1)) as 0 | 1)], droppedBits: 1, errorsCaught: caught, logicalErr: logErr }
    case 'OR': return { outs: [emit((b(0) | b(1)) as 0 | 1)], droppedBits: 1, errorsCaught: caught, logicalErr: logErr }
    case 'MAJ': {
      const s = b(0) + b(1) + b(2)
      return { outs: [emit((s >= 2 ? 1 : 0) as 0 | 1)], droppedBits: 2, errorsCaught: caught, logicalErr: logErr }
    }
    case 'HALF_ADD': {
      const x = b(0), y = b(1)
      return { outs: [emit((x ^ y) as 0 | 1), emit((x & y) as 0 | 1)], droppedBits: 0, errorsCaught: caught, logicalErr: logErr }
    }
    case 'FULL_ADD': {
      const x = b(0), y = b(1), cin = b(2)
      const sum = (x ^ y ^ cin) as 0 | 1
      const cout = ((x & y) | (cin & (x ^ y))) as 0 | 1
      return { outs: [emit(sum), emit(cout)], droppedBits: 1, errorsCaught: caught, logicalErr: logErr }
    }
    case 'REV_FULL_ADD': {
      // Cuccaro-style 4-wire reversible full adder: (a, b, cin, 0) <-> (a, a^b^cin, cout, a^b)
      const inv = Boolean(params?.inverse)
      const x = b(0), y = b(1), z = b(2), w = b(3)
      if (!inv) {
        const ab = (x ^ y) as 0 | 1
        const sum = (ab ^ z) as 0 | 1
        const cout = ((x & y) | (z & ab)) as 0 | 1
        return { outs: [emit(x), emit(sum), emit(cout), emit(ab)], droppedBits: 0, errorsCaught: caught, logicalErr: logErr }
      } else {
        // Inverse: from (x, sum, cout, ab) recover (x, y = x^ab, cin = sum^ab, anc = cout ^ maj(x, y, cin))
        const ab = w
        const yOrig = (x ^ ab) as 0 | 1
        const cinOrig = (y ^ ab) as 0 | 1
        const expectedCout = ((x & yOrig) | (cinOrig & ab)) as 0 | 1
        const anc = (z ^ expectedCout) as 0 | 1
        return { outs: [emit(x), emit(yOrig), emit(cinOrig), emit(anc)], droppedBits: 0, errorsCaught: caught, logicalErr: logErr }
      }
    }
    case 'DUP': {
      const v = ins[0] ?? vBit(0)
      return { outs: [v, v], droppedBits: 0, errorsCaught: 0, logicalErr: false }
    }
    case 'RESTORE': {
      const ideal = b(0)
      const r = noisy(ideal)
      return { outs: [vBit(r.v)], droppedBits: 1, errorsCaught: r.caught, logicalErr: r.err }
    }
    case 'Q_X': {
      const q = ins[0]?.tag === 'qubit' ? ins[0] : vQubit(0)
      const flip = rng() < noiseP
      return { outs: [vQubit((1 - q.basis) as 0 | 1, q.phase, q.errX !== flip, q.errZ)], droppedBits: 0, errorsCaught: 0, logicalErr: flip }
    }
    case 'Q_Z': {
      const q = ins[0]?.tag === 'qubit' ? ins[0] : vQubit(0)
      const flip = rng() < noiseP
      return { outs: [vQubit(q.basis, (q.phase * -1) as 1 | -1, q.errX, q.errZ !== flip)], droppedBits: 0, errorsCaught: 0, logicalErr: flip }
    }
    case 'Q_H': {
      const q = ins[0]?.tag === 'qubit' ? ins[0] : vQubit(0)
      const flip = rng() < noiseP
      // Hadamard swaps X and Z Pauli errors
      return { outs: [vQubit(q.basis, q.phase, q.errZ !== flip, q.errX)], droppedBits: 0, errorsCaught: 0, logicalErr: flip }
    }
    case 'Q_CNOT': {
      const c = ins[0]?.tag === 'qubit' ? ins[0] : vQubit(0)
      const t = ins[1]?.tag === 'qubit' ? ins[1] : vQubit(0)
      const flip = rng() < noiseP
      const nextTBasis = (t.basis ^ c.basis) as 0 | 1
      return {
        outs: [
          vQubit(c.basis, c.phase, c.errX, c.errZ !== t.errZ),
          vQubit(nextTBasis, t.phase, (t.errX !== c.errX) !== flip, t.errZ)
        ],
        droppedBits: 0, errorsCaught: 0, logicalErr: flip
      }
    }
    case 'Q_SYNDROME': {
      // Surface-code distance-N syndrome check + classical syndrome bit (entropies vented via drop)
      const q = ins[0]?.tag === 'qubit' ? ins[0] : vQubit(0)
      const d = Math.max(1, thickness)
      // Simulate d physical syndrome votes against physical error rate
      let errVotes = 0
      for (let k = 0; k < d; k++) {
        const physFlip = rng() < noiseP
        if (q.errX ? !physFlip : physFlip) errVotes++
      }
      const detected = (errVotes > d / 2 ? 1 : 0) as 0 | 1
      return { outs: [q, vBit(detected)], droppedBits: 1, errorsCaught: detected && q.errX ? 1 : 0, logicalErr: false }
    }
    case 'Q_FIX': {
      const q = ins[0]?.tag === 'qubit' ? ins[0] : vQubit(0)
      const syn = b(1)
      const fixedX = syn ? !q.errX : q.errX
      return { outs: [vQubit(q.basis, q.phase, fixedX, q.errZ)], droppedBits: 0, errorsCaught: syn && q.errX ? 1 : 0, logicalErr: fixedX }
    }
    case 'ANALOG_MAC': {
      const a = ins[0]?.tag === 'analog' ? ins[0].v : b(0)
      const x = ins[1]?.tag === 'analog' ? ins[1].v : b(1)
      const w = Number(params?.weight ?? 0.5)
      const sigma = noiseP * 0.4 / Math.sqrt(Math.max(1, thickness))
      const jitter = (rng() - 0.5) * 2 * sigma
      return { outs: [{ tag: 'analog', v: a + w * x + jitter, sigma }], droppedBits: 0, errorsCaught: 0, logicalErr: Math.abs(jitter) > 0.25 }
    }
    case 'ALU': {
      const mode = String(params?.mode ?? 'ADD')
      const x = b(0), y = b(1), cin = b(2)
      if (mode === 'XOR') return { outs: [emit((x ^ y) as 0 | 1), vBit(0)], droppedBits: 1, errorsCaught: caught, logicalErr: logErr }
      if (mode === 'AND') return { outs: [emit((x & y) as 0 | 1), vBit(0)], droppedBits: 2, errorsCaught: caught, logicalErr: logErr }
      const sum = (x ^ y ^ cin) as 0 | 1
      const cout = ((x & y) | (cin & (x ^ y))) as 0 | 1
      return { outs: [emit(sum), emit(cout)], droppedBits: 1, errorsCaught: caught, logicalErr: logErr }
    }
    case 'MEM_CELL': {
      // (writeVal, writeEn, stored) -> (readVal, nextStored)
      const wv = ins[0] ?? vBit(0), we = b(1), st = ins[2] ?? vBit(0)
      return { outs: [st, we ? wv : st], droppedBits: we ? 1 : 0, errorsCaught: 0, logicalErr: false }
    }
    case 'BUS_ARBITER':
      return { outs: ins, droppedBits: 0, errorsCaught: 0, logicalErr: false }
  }
}

// ── Compile any Box into a 2D SpatialGraph (honoring current seal/unseal zoom) ──

interface PortRef { nodeIdx: number; portIdx: number; wire: Wire }

export function compileToSpatialGraph(rootBox: Box, expandSeals = false): SpatialGraph {
  const nodes: GridNode[] = []
  const wires: GridWire[] = []
  let hasConfigRail = false
  let configLabel = 'static'
  let wireSeq = 0

  const addNode = (n: Omit<GridNode, 'col' | 'row' | 'heatFlash' | 'reconfigFlash' | 'errorFlag'>): number => {
    const idx = nodes.length
    nodes.push({ ...n, col: 0, row: 0, heatFlash: 0, reconfigFlash: 0, errorFlag: false })
    return idx
  }

  const addWire = (from: PortRef, to: PortRef, isFeedback = false, isConfig = false): void => {
    wires.push({
      id: `w_${wireSeq++}`,
      fromNode: from.nodeIdx,
      fromPort: from.portIdx,
      toNode: to.nodeIdx,
      toPort: to.portIdx,
      wire: from.wire,
      isFeedback,
      isConfig,
      path: [],
      broken: false
    })
  }

  const rootB = boxBoundary(rootBox)
  const inPorts: PortRef[] = rootB.ins.map((w, i) => {
    const idx = addNode({
      id: `in_${i}`, boxId: rootBox.id, kind: 'in', label: w.name,
      reversible: true, inCount: 0, outCount: 1
    })
    return { nodeIdx: idx, portIdx: 0, wire: w }
  })

  // Recursively lower a Box from given input PortRefs to output PortRefs.
  // expandDepth: 0 = keep all seals opaque, 1 = open top-level seal only (so child seals stay clickable!), Infinity = expand all.
  const maxExpandDepth = expandSeals ? 1 : 0
  const build = (b: Box, inputs: PortRef[], sealDepth: number): PortRef[] => {
    switch (b.tag) {
      case 'prim': {
        // Pure identity wires pass straight through without spawning clutter nodes
        if (b.op === 'ID') return inputs.slice(0, b.outs.length)
        const idx = addNode({
          id: `n_${b.id}`, boxId: b.id, kind: 'prim', label: b.label, sublabel: b.op,
          op: b.op, reversible: b.reversible, box: b, inCount: b.ins.length, outCount: b.outs.length
        })
        for (let i = 0; i < Math.min(inputs.length, b.ins.length); i++) {
          addWire(inputs[i], { nodeIdx: idx, portIdx: i, wire: b.ins[i] })
        }
        return b.outs.map((w, i) => ({ nodeIdx: idx, portIdx: i, wire: w }))
      }
      case 'route': {
        return b.perm.map(i => inputs[i] ?? inputs[0])
      }
      case 'seq': {
        const mid = build(b.a, inputs, sealDepth)
        return build(b.b, mid, sealDepth)
      }
      case 'par': {
        const aInCount = boxBoundary(b.a).ins.length
        const outA = build(b.a, inputs.slice(0, aInCount), sealDepth)
        const outB = build(b.b, inputs.slice(aInCount), sealDepth)
        return [...outA, ...outB]
      }
      case 'init': {
        const idx = addNode({
          id: `n_${b.id}`, boxId: b.id, kind: 'init', label: `|${formatVal(b.val)}⟩`, sublabel: 'init',
          reversible: false, box: b, inCount: 0, outCount: 1
        })
        return [{ nodeIdx: idx, portIdx: 0, wire: b.wire }]
      }
      case 'drop': {
        const idx = addNode({
          id: `n_${b.id}`, boxId: b.id, kind: 'drop', label: '⏚', sublabel: 'drop',
          reversible: false, box: b, inCount: 1, outCount: 0
        })
        if (inputs[0]) addWire(inputs[0], { nodeIdx: idx, portIdx: 0, wire: b.wire })
        return []
      }
      case 'quote': {
        if (b.kind === 'cls') { hasConfigRail = true; configLabel = `⌈${b.box.label ?? b.box.tag}⌉` }
        const bb = boxBoundary(b.box)
        const cw = { name: `⌈${b.box.label ?? b.box.tag}⌉`, kind: b.kind as WireKind, carrier: { tag: 'code' as const, ins: bb.ins, outs: bb.outs } }
        const idx = addNode({
          id: `n_${b.id}`, boxId: b.id, kind: 'quote', label: `⌈${b.box.label ?? b.box.tag}⌉`, sublabel: b.kind,
          reversible: true, box: b, inCount: 0, outCount: 1
        })
        return [{ nodeIdx: idx, portIdx: 0, wire: cw }]
      }
      case 'run': {
        hasConfigRail = true
        const idx = addNode({
          id: `n_${b.id}`, boxId: b.id, kind: 'run', label: b.label, sublabel: `run (${b.configKind})`,
          reversible: true, box: b, inCount: 1 + b.inWires.length, outCount: 1 + b.outWires.length
        })
        const cw = { name: 'cfg', kind: b.configKind as WireKind, carrier: { tag: 'code' as const, ins: b.inWires, outs: b.outWires } }
        if (inputs[0]) addWire(inputs[0], { nodeIdx: idx, portIdx: 0, wire: cw }, false, true)
        for (let i = 0; i < b.inWires.length; i++) {
          if (inputs[i + 1]) addWire(inputs[i + 1], { nodeIdx: idx, portIdx: i + 1, wire: b.inWires[i] })
        }
        return [
          { nodeIdx: idx, portIdx: 0, wire: cw },
          ...b.outWires.map((w, i) => ({ nodeIdx: idx, portIdx: i + 1, wire: w }))
        ]
      }
      case 'loop': {
        const headIdx = addNode({
          id: `n_${b.id}_head`, boxId: b.id, kind: 'loop-head', label: `${b.label} z⁻¹`, sublabel: 'loop state',
          reversible: true, box: b, inCount: b.stateWires.length, outCount: b.stateWires.length
        })
        const stateInPorts: PortRef[] = b.stateWires.map((w, i) => ({ nodeIdx: headIdx, portIdx: i, wire: w }))
        const bodyOuts = build(b.body, [...inputs, ...stateInPorts], sealDepth)
        const dataOutCount = bodyOuts.length - b.stateWires.length
        const dataOuts = bodyOuts.slice(0, dataOutCount)
        const stateOuts = bodyOuts.slice(dataOutCount)
        for (let i = 0; i < b.stateWires.length; i++) {
          if (stateOuts[i]) addWire(stateOuts[i], { nodeIdx: headIdx, portIdx: i, wire: b.stateWires[i] }, true, b.stateWires[i].carrier.tag === 'code')
        }
        return dataOuts
      }
      case 'seal': {
        if (sealDepth >= maxExpandDepth) {
          const idx = addNode({
            id: `n_${b.id}`, boxId: b.id, kind: 'seal', label: b.label, sublabel: 'seal (click ⊕)',
            reversible: analyzeReversibility(b.fine).reversible, box: b,
            inCount: b.encode.inWires.length, outCount: b.decode.outWires.length
          })
          for (let i = 0; i < Math.min(inputs.length, b.encode.inWires.length); i++) {
            addWire(inputs[i], { nodeIdx: idx, portIdx: i, wire: b.encode.inWires[i] })
          }
          return b.decode.outWires.map((w, i) => ({ nodeIdx: idx, portIdx: i, wire: w }))
        }
        const eIdx = addNode({
          id: `n_${b.id}_E`, boxId: b.id, kind: 'codec', label: `E`, sublabel: b.encode.label,
          reversible: true, box: b, inCount: b.encode.inWires.length, outCount: b.encode.outWires.length
        })
        for (let i = 0; i < Math.min(inputs.length, b.encode.inWires.length); i++) {
          addWire(inputs[i], { nodeIdx: eIdx, portIdx: i, wire: b.encode.inWires[i] })
        }
        const eOuts = b.encode.outWires.map((w, i) => ({ nodeIdx: eIdx, portIdx: i, wire: w }))
        const fineOuts = build(b.fine, eOuts, sealDepth + 1)
        const dIdx = addNode({
          id: `n_${b.id}_D`, boxId: b.id, kind: 'codec', label: `D`, sublabel: b.decode.label,
          reversible: true, box: b, inCount: b.decode.inWires.length, outCount: b.decode.outWires.length
        })
        for (let i = 0; i < Math.min(fineOuts.length, b.decode.inWires.length); i++) {
          addWire(fineOuts[i], { nodeIdx: dIdx, portIdx: i, wire: b.decode.inWires[i] })
        }
        return b.decode.outWires.map((w, i) => ({ nodeIdx: dIdx, portIdx: i, wire: w }))
      }
    }
  }

  const finalOuts = build(rootBox, inPorts, 0)
  for (let i = 0; i < finalOuts.length; i++) {
    const outIdx = addNode({
      id: `out_${i}`, boxId: rootBox.id, kind: 'out', label: rootB.outs[i]?.name ?? `o${i}`,
      reversible: true, inCount: 1, outCount: 0
    })
    addWire(finalOuts[i], { nodeIdx: outIdx, portIdx: 0, wire: finalOuts[i].wire })
  }

  // Topological level assignment (ignoring feedback wires)
  const level = new Array<number>(nodes.length).fill(0)
  for (let pass = 0; pass < nodes.length + 2; pass++) {
    let changed = false
    for (const w of wires) {
      if (w.isFeedback) continue
      const targetLvl = level[w.fromNode] + 1
      if (targetLvl > level[w.toNode]) {
        level[w.toNode] = targetLvl
        changed = true
      }
    }
    if (!changed) break
  }
  const maxLvl = Math.max(1, ...level)
  // Force outputs onto rightmost column
  for (let i = 0; i < nodes.length; i++) {
    if (nodes[i].kind === 'out') level[i] = maxLvl
  }

  // Group nodes by level and assign generous grid spacing (leaving routing alleys between every gate!)
  const byLvl = new Map<number, number[]>()
  for (let i = 0; i < nodes.length; i++) {
    const l = level[i]
    if (!byLvl.has(l)) byLvl.set(l, [])
    byLvl.get(l)!.push(i)
  }

  const maxPerLvl = Math.max(2, ...[...byLvl.values()].map(v => v.length))
  const colStep = maxLvl <= 4 ? 4 : maxLvl <= 7 ? 3 : 2
  const rowStep = maxPerLvl <= 4 ? 2 : 1
  const topOffset = hasConfigRail ? 2 : 1
  const cols = Math.max(14, maxLvl * colStep + 3)
  const rows = Math.max(8, topOffset + maxPerLvl * rowStep + 2)

  for (const [l, list] of byLvl) {
    const col = 1 + l * colStep
    const span = (list.length - 1) * rowStep
    const usableH = rows - topOffset - 1
    const startRow = topOffset + Math.max(0, Math.floor((usableH - span) / 2))
    list.forEach((nIdx, k) => {
      nodes[nIdx].col = Math.min(cols - 2, col)
      nodes[nIdx].row = Math.min(rows - 2, startRow + k * rowStep)
    })
  }

  const g: SpatialGraph = {
    cols,
    rows,
    nodes,
    wires,
    hasConfigRail,
    configLabel,
    reversible: analyzeReversibility(rootBox).reversible,
    baseHops: 0
  }
  routeSpatialGraph(g, new Set())
  g.baseHops = g.wires.reduce((acc, w) => acc + Math.max(0, w.path.length - 1), 0)
  return g
}

// ── Fault-aware BFS shortest-path router with soft congestion penalty ──

export function routeSpatialGraph(g: SpatialGraph, faults: ReadonlySet<string>): { totalHops: number; brokenCount: number } {
  const occupied = new Map<string, number>()
  const gateCells = new Set<string>()
  for (const n of g.nodes) gateCells.add(`${n.col},${n.row}`)

  let totalHops = 0
  let brokenCount = 0

  for (const w of g.wires) {
    const a = g.nodes[w.fromNode]
    const b = g.nodes[w.toNode]
    const path = findRoutedPath(g.cols, g.rows, a.col, a.row, b.col, b.row, faults, occupied, gateCells, w.isFeedback)
    if (!path) {
      w.broken = true
      w.path = [[a.col, a.row], [b.col, b.row]]
      brokenCount++
    } else {
      w.broken = false
      w.path = path
      totalHops += Math.max(0, path.length - 1)
      for (let i = 1; i < path.length - 1; i++) {
        const k = `${path[i][0]},${path[i][1]}`
        occupied.set(k, (occupied.get(k) ?? 0) + 1)
      }
    }
  }
  return { totalHops, brokenCount }
}

function findRoutedPath(
  cols: number,
  rows: number,
  sc: number,
  sr: number,
  ec: number,
  er: number,
  faults: ReadonlySet<string>,
  occupied: Map<string, number>,
  gateCells: Set<string>,
  preferTop: boolean
): [number, number][] | null {
  // Dijkstra over small 2D grid (tiny: <= 400 cells) preferring uncongested cells & avoiding faults
  const key = (c: number, r: number) => r * cols + c
  const startK = key(sc, sr), endK = key(ec, er)
  const dist = new Float64Array(cols * rows).fill(Infinity)
  const prev = new Int32Array(cols * rows).fill(-1)
  dist[startK] = 0
  const open: number[] = [startK]
  const dirs = preferTop ? [[0, -1], [-1, 0], [1, 0], [0, 1]] : [[1, 0], [0, 1], [0, -1], [-1, 0]]

  while (open.length) {
    let bestI = 0
    for (let i = 1; i < open.length; i++) if (dist[open[i]] < dist[open[bestI]]) bestI = i
    const cur = open.splice(bestI, 1)[0]
    if (cur === endK) {
      const path: [number, number][] = []
      let p = cur
      while (p !== -1) {
        path.push([p % cols, Math.floor(p / cols)])
        p = prev[p]
      }
      return path.reverse()
    }
    const c = cur % cols, r = Math.floor(cur / cols)
    for (const [dc, dr] of dirs) {
      const nc = c + dc, nr = r + dr
      if (nc < 0 || nc >= cols || nr < 0 || nr >= rows) continue
      const nk = key(nc, nr)
      const sk = `${nc},${nr}`
      if (nk !== endK && faults.has(sk)) continue
      // Softly avoid crossing unrelated gate cells or congested tracks
      let stepCost = 1.0
      if (nk !== endK && gateCells.has(sk)) stepCost += 6.0
      const occ = occupied.get(sk) ?? 0
      if (occ > 0) stepCost += occ * 1.4
      if (preferTop && nr <= 1) stepCost -= 0.15
      const nd = dist[cur] + stepCost
      if (nd < dist[nk]) {
        dist[nk] = nd
        prev[nk] = cur
        open.push(nk)
      }
    }
  }
  return null
}

/// Deterministic PRNG (LCG) for bit-reproducible chip mismatch & thermal noise.
export function makeRng(seed: number): () => number {
  let s = (seed >>> 0) || 1
  return () => {
    s = (Math.imul(s, 1664525) + 1013904223) >>> 0
    return s / 4294967296
  }
}

/// Seed static cell faults from supply voltage `vdd` (Pelgrom threshold mismatch), never breaking fixed I/O pads.
export function generateMismatchFaults(g: SpatialGraph, vdd: number, seed: number): Set<string> {
  const p = cellFaultProb(vdd)
  const rng = makeRng(seed * 9973 + Math.round(vdd * 1000))
  const protectedCells = new Set<string>()
  for (const n of g.nodes) protectedCells.add(`${n.col},${n.row}`)
  const out = new Set<string>()
  for (let c = 1; c < g.cols - 1; c++) {
    for (let r = (g.hasConfigRail ? 1 : 0); r < g.rows - 1; r++) {
      const k = `${c},${r}`
      if (protectedCells.has(k)) continue
      if (rng() < p) out.add(k)
    }
  }
  return out
}

/// Measure one spatial transaction's physical CostVec directly from the routed graph & physics.
export function measureSpatialCost(
  g: SpatialGraph,
  phys: PhysicsParams,
  wireMult = 1,
  extraDrops = 0,
  reconfigFJ = 0
): CostVec {
  const cost = zeroCost()
  const sw = gateSwitchFJ(phys.vdd)
  const wh = wireHopFJ(phys.vdd) * wireMult
  const d = gateDelayNs(phys.vdd)
  const adiaLoss = phys.adiabatic ? Math.max(0.05, Math.min(1, (2 * d) / Math.max(0.05, phys.rampNs))) : 1

  let maxCol = 0
  for (const n of g.nodes) {
    maxCol = Math.max(maxCol, n.col)
    if (n.kind === 'prim' || n.kind === 'seal' || n.kind === 'run') {
      cost.areaCells += Math.max(1, phys.thickness)
      const gFJ = 2 * sw * (n.reversible && phys.adiabatic ? adiaLoss : 1) * (n.op === 'RESTORE' ? phys.thickness : 1)
      cost.logicFJ += gFJ
      if (!n.reversible) {
        cost.drops += 1
        cost.heatFJ += 0.5 * sw + landauerFJ(phys.temperatureK)
      }
      if (!phys.adiabatic || !n.reversible) cost.heatFJ += gFJ
    } else if (n.kind === 'drop') {
      cost.drops += 1
      cost.heatFJ += 0.5 * sw + landauerFJ(phys.temperatureK)
    }
  }

  for (const w of g.wires) {
    const hops = Math.max(0, w.path.length - 1)
    cost.hops += hops
    const wFJ = hops * wh * (g.reversible && phys.adiabatic ? adiaLoss : 1)
    cost.wireFJ += wFJ
    cost.heatFJ += wFJ
    cost.areaCells += Math.max(0, hops - 1)
  }

  cost.drops += extraDrops
  cost.heatFJ += extraDrops * (0.5 * sw + landauerFJ(phys.temperatureK))
  cost.reconfigFJ = reconfigFJ
  cost.latencyNs = (maxCol * 0.45 + g.nodes.length * 0.2) * (phys.adiabatic && g.reversible ? phys.rampNs : d)
  return cost
}
