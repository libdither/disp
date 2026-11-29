/// Core AST, linear/classical/static kind checker, syntactic inverse (†), structural diff,
/// static specialization, and binary-tree codec for the Spacetime Wiring Calculus.

export type WireKind = 'lin' | 'cls' | 'sta'

export type Carrier =
  | { tag: 'bit' }
  | { tag: 'qubit' }
  | { tag: 'analog' }
  | { tag: 'tree' }
  | { tag: 'bus'; name: string }
  | { tag: 'code'; ins: Wire[]; outs: Wire[] }

export interface Wire {
  readonly name: string
  readonly kind: WireKind
  readonly carrier: Carrier
}

export type DispTree =
  | { readonly tag: 'L' }
  | { readonly tag: 'S'; readonly c: DispTree }
  | { readonly tag: 'F'; readonly l: DispTree; readonly r: DispTree }

export type Val =
  | { readonly tag: 'bit'; readonly v: 0 | 1 }
  | { readonly tag: 'qubit'; readonly basis: 0 | 1; readonly phase: 1 | -1; readonly errX: boolean; readonly errZ: boolean }
  | { readonly tag: 'analog'; readonly v: number; readonly sigma: number }
  | { readonly tag: 'tree'; readonly t: DispTree }
  | { readonly tag: 'code'; readonly box: Box }
  | { readonly tag: 'bus'; readonly load: number }

export interface CostVec {
  latencyNs: number
  areaCells: number
  logicFJ: number
  wireFJ: number
  heatFJ: number
  reconfigFJ: number
  hops: number
  drops: number
  errorRate: number
}

export interface CostInterval {
  readonly lo: CostVec
  readonly hi: CostVec
}

export type PrimOp =
  | 'ID'
  | 'NOT'
  | 'CNOT'
  | 'TOFFOLI'
  | 'FREDKIN'
  | 'XOR'
  | 'AND'
  | 'OR'
  | 'MAJ'
  | 'HALF_ADD'
  | 'FULL_ADD'
  | 'REV_FULL_ADD'
  | 'DUP'
  | 'RESTORE'
  | 'Q_X'
  | 'Q_Z'
  | 'Q_H'
  | 'Q_CNOT'
  | 'Q_SYNDROME'
  | 'Q_FIX'
  | 'ANALOG_MAC'
  | 'ALU'
  | 'MEM_CELL'
  | 'BUS_ARBITER'

export interface CodecSpec {
  readonly label: string
  readonly inWires: Wire[]
  readonly outWires: Wire[]
  readonly fn: (vals: Val[]) => Val[]
}

export type Box =
  | {
      readonly tag: 'prim'
      readonly id: string
      readonly label: string
      readonly op: PrimOp
      readonly ins: Wire[]
      readonly outs: Wire[]
      readonly reversible: boolean
      readonly params?: Record<string, number | string>
    }
  | {
      readonly tag: 'route'
      readonly id: string
      readonly label: string
      readonly ins: Wire[]
      readonly perm: number[] // output i gets input perm[i]
      readonly hops: number
      readonly crossings: number
    }
  | {
      readonly tag: 'seq'
      readonly id: string
      readonly label?: string
      readonly a: Box
      readonly b: Box
    }
  | {
      readonly tag: 'par'
      readonly id: string
      readonly label?: string
      readonly a: Box
      readonly b: Box
    }
  | {
      readonly tag: 'loop'
      readonly id: string
      readonly label: string
      readonly stateWires: Wire[]
      readonly initState: Val[]
      readonly body: Box // (A ⊗ S) -> (B ⊗ S)
    }
  | {
      readonly tag: 'init'
      readonly id: string
      readonly wire: Wire
      readonly val: Val
    }
  | {
      readonly tag: 'drop'
      readonly id: string
      readonly wire: Wire
      readonly reason?: string
    }
  | {
      readonly tag: 'quote'
      readonly id: string
      readonly box: Box
      readonly kind: 'cls' | 'sta'
    }
  | {
      readonly tag: 'run'
      readonly id: string
      readonly label: string
      readonly inWires: Wire[]
      readonly outWires: Wire[]
      readonly configKind: 'cls' | 'sta'
    }
  | {
      readonly tag: 'seal'
      readonly id: string
      readonly label: string
      readonly summary: Box
      readonly encode: CodecSpec
      readonly decode: CodecSpec
      readonly fine: Box
      readonly costBound: CostInterval
      readonly errBound: number
    }

// ── Constructors ──

let _uid = 1
export function resetIds(): void { _uid = 1 }
export const uid = (prefix = 'b'): string => `${prefix}_${_uid++}`

export const wBit = (name: string, kind: WireKind = 'cls'): Wire => ({ name, kind, carrier: { tag: 'bit' } })
export const wQubit = (name: string): Wire => ({ name, kind: 'lin', carrier: { tag: 'qubit' } })
export const wAnalog = (name: string): Wire => ({ name, kind: 'lin', carrier: { tag: 'analog' } })
export const wTree = (name: string, kind: WireKind = 'cls'): Wire => ({ name, kind, carrier: { tag: 'tree' } })
export const wBus = (name: string): Wire => ({ name, kind: 'lin', carrier: { tag: 'bus', name } })
export const wCode = (name: string, ins: Wire[], outs: Wire[], kind: 'cls' | 'sta' = 'cls'): Wire => ({
  name, kind, carrier: { tag: 'code', ins, outs }
})

export const vBit = (v: 0 | 1): Val => ({ tag: 'bit', v })
export const vQubit = (basis: 0 | 1, phase: 1 | -1 = 1, errX = false, errZ = false): Val => ({
  tag: 'qubit', basis, phase, errX, errZ
})
export const vAnalog = (v: number, sigma = 0): Val => ({ tag: 'analog', v, sigma })
export const vCode = (box: Box): Val => ({ tag: 'code', box })
export const vBus = (load = 0): Val => ({ tag: 'bus', load })

export const T_L: DispTree = { tag: 'L' }
export const T_S = (c: DispTree): DispTree => ({ tag: 'S', c })
export const T_F = (l: DispTree, r: DispTree): DispTree => ({ tag: 'F', l, r })

export function carrierEq(a: Carrier, b: Carrier): boolean {
  if (a.tag !== b.tag) return false
  if (a.tag === 'bus' && b.tag === 'bus') return a.name === b.name
  if (a.tag === 'code' && b.tag === 'code') {
    return a.ins.length === b.ins.length && a.outs.length === b.outs.length
      && a.ins.every((w, i) => carrierEq(w.carrier, b.ins[i].carrier))
      && a.outs.every((w, i) => carrierEq(w.carrier, b.outs[i].carrier))
  }
  return true
}

export function wireCompatible(from: Wire, to: Wire): boolean {
  if (!carrierEq(from.carrier, to.carrier)) return false
  // Kind subtyping: sta <: cls <: lin (a static/classical value can feed a linear port, never vice-versa)
  if (from.kind === to.kind) return true
  if (from.kind === 'sta') return true
  if (from.kind === 'cls' && to.kind === 'lin') return true
  return false
}

// ── Boundary inference ──

export function boxBoundary(b: Box): { ins: Wire[]; outs: Wire[] } {
  switch (b.tag) {
    case 'prim': return { ins: b.ins, outs: b.outs }
    case 'route': return { ins: b.ins, outs: b.perm.map(i => b.ins[i]) }
    case 'seq': return { ins: boxBoundary(b.a).ins, outs: boxBoundary(b.b).outs }
    case 'par': {
      const ba = boxBoundary(b.a), bb = boxBoundary(b.b)
      return { ins: [...ba.ins, ...bb.ins], outs: [...ba.outs, ...bb.outs] }
    }
    case 'loop': {
      const bb = boxBoundary(b.body)
      const s = b.stateWires.length
      return { ins: bb.ins.slice(0, bb.ins.length - s), outs: bb.outs.slice(0, bb.outs.length - s) }
    }
    case 'init': return { ins: [], outs: [b.wire] }
    case 'drop': return { ins: [b.wire], outs: [] }
    case 'quote': {
      const bb = boxBoundary(b.box)
      return { ins: [], outs: [wCode(`⌈${b.box.tag}⌉`, bb.ins, bb.outs, b.kind)] }
    }
    case 'run': {
      const cw = wCode('cfg', b.inWires, b.outWires, b.configKind)
      return { ins: [cw, ...b.inWires], outs: [cw, ...b.outWires] }
    }
    case 'seal': return { ins: b.encode.inWires, outs: b.decode.outWires }
  }
}

// ── Static Type, Kind & Linearity Checker ──

export interface TypeError {
  readonly boxId: string
  readonly message: string
}

export function typecheckBox(b: Box): TypeError[] {
  const errs: TypeError[] = []
  const check = (node: Box): void => {
    switch (node.tag) {
      case 'prim': {
        if (node.op === 'DUP') {
          const w = node.ins[0]
          if (!w || w.kind === 'lin') errs.push({ boxId: node.id, message: `DUP illegal on linear wire '${w?.name ?? '?'}' (no-cloning)` })
        }
        if (node.op === 'Q_H' || node.op === 'Q_X' || node.op === 'Q_Z' || node.op === 'Q_CNOT') {
          for (const w of node.ins) {
            if (w.carrier.tag !== 'qubit' || w.kind !== 'lin') {
              errs.push({ boxId: node.id, message: `quantum gate ${node.op} requires lin qubit wire` })
            }
          }
        }
        break
      }
      case 'route': {
        const seen = new Set<number>()
        for (const p of node.perm) {
          if (p < 0 || p >= node.ins.length || seen.has(p)) {
            errs.push({ boxId: node.id, message: `route perm [${node.perm.join(',')}] is not a bijection of 0..${node.ins.length - 1}` })
            break
          }
          seen.add(p)
        }
        if (node.perm.length !== node.ins.length) {
          errs.push({ boxId: node.id, message: `route arity mismatch (${node.perm.length} vs ${node.ins.length})` })
        }
        break
      }
      case 'seq': {
        check(node.a); check(node.b)
        const oa = boxBoundary(node.a).outs
        const ib = boxBoundary(node.b).ins
        if (oa.length !== ib.length) {
          errs.push({ boxId: node.id, message: `seq arity mismatch: ${oa.length} outs -> ${ib.length} ins` })
        } else {
          for (let i = 0; i < oa.length; i++) {
            if (!wireCompatible(oa[i], ib[i])) {
              errs.push({ boxId: node.id, message: `seq wire ${i} incompatible: ${oa[i].kind}:${oa[i].carrier.tag} -> ${ib[i].kind}:${ib[i].carrier.tag}` })
            }
          }
        }
        break
      }
      case 'par':
        check(node.a); check(node.b)
        break
      case 'loop': {
        check(node.body)
        const bb = boxBoundary(node.body)
        const s = node.stateWires.length
        if (bb.ins.length < s || bb.outs.length < s) {
          errs.push({ boxId: node.id, message: `loop state width ${s} exceeds body boundary` })
        } else {
          const inS = bb.ins.slice(bb.ins.length - s)
          const outS = bb.outs.slice(bb.outs.length - s)
          for (let i = 0; i < s; i++) {
            if (!wireCompatible(outS[i], inS[i])) {
              errs.push({ boxId: node.id, message: `loop feedback wire ${i} incompatible` })
            }
          }
        }
        if (node.initState.length !== s) {
          errs.push({ boxId: node.id, message: `loop initState length ${node.initState.length} != ${s}` })
        }
        break
      }
      case 'init':
      case 'drop':
        break
      case 'quote':
        check(node.box)
        break
      case 'run':
        break
      case 'seal': {
        check(node.summary)
        check(node.fine)
        const bs = boxBoundary(node.summary)
        const bf = boxBoundary(node.fine)
        if (bs.ins.length !== node.encode.inWires.length || bs.outs.length !== node.decode.outWires.length) {
          errs.push({ boxId: node.id, message: `seal '${node.label}' summary boundary disagrees with codecs` })
        }
        if (bf.ins.length !== node.encode.outWires.length || bf.outs.length !== node.decode.inWires.length) {
          errs.push({ boxId: node.id, message: `seal '${node.label}' fine boundary disagrees with codecs` })
        }
        break
      }
    }
  }
  check(b)
  return errs
}

// ── Reversibility check & Syntactic Inverse (†) ──

export interface ReversibilityReport {
  readonly reversible: boolean
  readonly irreversibleNodes: { id: string; label: string; reason: string }[]
}

export function analyzeReversibility(b: Box): ReversibilityReport {
  const bad: { id: string; label: string; reason: string }[] = []
  const walk = (n: Box): void => {
    switch (n.tag) {
      case 'prim':
        if (!n.reversible) bad.push({ id: n.id, label: n.label, reason: `primitive ${n.op} is many-to-one` })
        break
      case 'route': break
      case 'seq': walk(n.a); walk(n.b); break
      case 'par': walk(n.a); walk(n.b); break
      case 'loop': walk(n.body); break
      case 'init': bad.push({ id: n.id, label: `init ${n.wire.name}`, reason: 'unmatched constant creation' }); break
      case 'drop': bad.push({ id: n.id, label: `drop ${n.wire.name}`, reason: n.reason ?? 'discards wire to heat bath' }); break
      case 'quote': break
      case 'run': break
      case 'seal': walk(n.fine); break
    }
  }
  walk(b)
  return { reversible: bad.length === 0, irreversibleNodes: bad }
}

/// Exact syntactic adjoint M† for any reversible (drop-free) box. Returns null if irreversible.
export function dagger(b: Box): Box | null {
  if (!analyzeReversibility(b).reversible) return null
  const inv = (n: Box): Box => {
    switch (n.tag) {
      case 'prim': {
        // Self-inverse gates: ID, NOT, CNOT, TOFFOLI, FREDKIN, Q_X, Q_Z, Q_H, Q_CNOT
        // REV_FULL_ADD flips its direction flag
        const params = n.op === 'REV_FULL_ADD'
          ? { ...(n.params ?? {}), inverse: (n.params?.inverse ? 0 : 1) }
          : n.params
        return { ...n, id: `${n.id}_dag`, label: `${n.label}†`, ins: n.outs, outs: n.ins, params }
      }
      case 'route': {
        const invPerm = new Array<number>(n.perm.length)
        for (let i = 0; i < n.perm.length; i++) invPerm[n.perm[i]] = i
        return {
          tag: 'route',
          id: `${n.id}_dag`,
          label: `${n.label}†`,
          ins: n.perm.map(i => n.ins[i]),
          perm: invPerm,
          hops: n.hops,
          crossings: n.crossings
        }
      }
      case 'seq':
        return { tag: 'seq', id: `${n.id}_dag`, label: n.label ? `${n.label}†` : undefined, a: inv(n.b), b: inv(n.a) }
      case 'par':
        return { tag: 'par', id: `${n.id}_dag`, label: n.label ? `${n.label}†` : undefined, a: inv(n.a), b: inv(n.b) }
      case 'loop':
        return { tag: 'loop', id: `${n.id}_dag`, label: `${n.label}†`, stateWires: n.stateWires, initState: n.initState, body: inv(n.body) }
      case 'run':
        return { tag: 'run', id: `${n.id}_dag`, label: `${n.label}†`, inWires: n.outWires, outWires: n.inWires, configKind: n.configKind }
      case 'seal': {
        const invFine = inv(n.fine)
        const invSum = inv(n.summary)
        return {
          ...n,
          id: `${n.id}_dag`,
          label: `${n.label}†`,
          summary: invSum,
          fine: invFine,
          encode: { label: `${n.decode.label}†`, inWires: n.decode.outWires, outWires: n.decode.inWires, fn: n.encode.fn },
          decode: { label: `${n.encode.label}†`, inWires: n.encode.outWires, outWires: n.encode.inWires, fn: n.decode.fn }
        }
      }
      case 'quote': {
        const invInner = dagger(n.box)
        return { ...n, id: `${n.id}_dag`, box: invInner ?? n.box }
      }
      default:
        return n
    }
  }
  return inv(b)
}

// ── Staging Law: Static Specialization run(⌈M⌉_sta, a) ≡ (⌈M⌉_sta, M(a)) ──

export function specializeStatic(b: Box): { box: Box; eliminatedSockets: number } {
  let eliminatedSockets = 0
  const go = (n: Box): Box => {
    if (n.tag === 'seq') {
      const a = go(n.a), b2 = go(n.b)
      // Match (quote_sta(M) ⊗ id) ; run_sta  ==>  quote_sta(M) ⊗ M
      if (b2.tag === 'run' && b2.configKind === 'sta' && a.tag === 'par' && a.a.tag === 'quote' && a.a.kind === 'sta') {
        eliminatedSockets++
        return {
          tag: 'par',
          id: `${b2.id}_spec`,
          label: `${b2.label} [frozen sta]`,
          a: a.a,
          b: { tag: 'seq', id: `${b2.id}_body`, a: a.b, b: go(a.a.box) }
        }
      }
      return { ...n, a, b: b2 }
    }
    if (n.tag === 'par') return { ...n, a: go(n.a), b: go(n.b) }
    if (n.tag === 'loop') return { ...n, body: go(n.body) }
    if (n.tag === 'seal') return { ...n, summary: go(n.summary), fine: go(n.fine) }
    return n
  }
  return { box: go(b), eliminatedSockets }
}

// ── Structural Diff (honest reconfiguration cost metric) ──

export function boxSize(b: Box): number {
  switch (b.tag) {
    case 'prim': return 1
    case 'route': return 1 + b.hops
    case 'seq':
    case 'par': return 1 + boxSize(b.a) + boxSize(b.b)
    case 'loop': return 1 + boxSize(b.body)
    case 'init':
    case 'drop': return 1
    case 'quote': return 1 + boxSize(b.box)
    case 'run': return 2
    case 'seal': return boxSize(b.fine)
  }
}

export function codeDiff(a: Box, b: Box): number {
  if (a.tag !== b.tag) return boxSize(a) + boxSize(b)
  switch (a.tag) {
    case 'prim': {
      const bp = b as Extract<Box, { tag: 'prim' }>
      return a.op === bp.op && JSON.stringify(a.params ?? {}) === JSON.stringify(bp.params ?? {}) ? 0 : 2
    }
    case 'route': {
      const br = b as Extract<Box, { tag: 'route' }>
      return a.perm.join(',') === br.perm.join(',') && a.hops === br.hops ? 0 : Math.abs(a.hops - br.hops) + 1
    }
    case 'seq':
    case 'par': {
      const bs = b as Extract<Box, { tag: 'seq' | 'par' }>
      return codeDiff(a.a, bs.a) + codeDiff(a.b, bs.b)
    }
    case 'loop': {
      const bl = b as Extract<Box, { tag: 'loop' }>
      return codeDiff(a.body, bl.body)
    }
    case 'seal': {
      const bs = b as Extract<Box, { tag: 'seal' }>
      return a.label === bs.label ? codeDiff(a.fine, bs.fine) : boxSize(a.fine) + boxSize(bs.fine)
    }
    case 'quote': {
      const bq = b as Extract<Box, { tag: 'quote' }>
      return codeDiff(a.box, bq.box)
    }
    default:
      return a.id === b.id ? 0 : 1
  }
}

// ── Binary-Tree Codec (⌈M⌉ <-> Disp binary tree L/S/F) ──

function natToTree(n: number): DispTree {
  let t: DispTree = T_L
  for (let i = 0; i < n; i++) t = T_S(t)
  return t
}

function treeToNat(t: DispTree): number {
  let n = 0, cur = t
  while (cur.tag === 'S') { n++; cur = cur.c }
  return n
}

const OP_LIST: PrimOp[] = [
  'ID', 'NOT', 'CNOT', 'TOFFOLI', 'FREDKIN', 'XOR', 'AND', 'OR', 'MAJ',
  'HALF_ADD', 'FULL_ADD', 'REV_FULL_ADD', 'DUP', 'RESTORE',
  'Q_X', 'Q_Z', 'Q_H', 'Q_CNOT', 'Q_SYNDROME', 'Q_FIX', 'ANALOG_MAC',
  'ALU', 'MEM_CELL', 'BUS_ARBITER'
]

export function boxToTree(b: Box): DispTree {
  switch (b.tag) {
    case 'prim': return T_F(natToTree(0), T_F(natToTree(OP_LIST.indexOf(b.op)), natToTree(b.ins.length)))
    case 'route': return T_F(natToTree(1), T_F(natToTree(b.hops), natToTree(b.perm.length)))
    case 'seq': return T_F(natToTree(2), T_F(boxToTree(b.a), boxToTree(b.b)))
    case 'par': return T_F(natToTree(3), T_F(boxToTree(b.a), boxToTree(b.b)))
    case 'loop': return T_F(natToTree(4), T_F(natToTree(b.stateWires.length), boxToTree(b.body)))
    case 'init': return T_F(natToTree(5), natToTree(b.val.tag === 'bit' ? b.val.v : 0))
    case 'drop': return T_F(natToTree(6), T_L)
    case 'quote': return T_F(natToTree(7), boxToTree(b.box))
    case 'run': return T_F(natToTree(8), natToTree(b.inWires.length))
    case 'seal': return T_F(natToTree(9), T_F(boxToTree(b.summary), boxToTree(b.fine)))
  }
}

export function treeNodeCount(t: DispTree): number {
  if (t.tag === 'L') return 1
  if (t.tag === 'S') return 1 + treeNodeCount(t.c)
  return 1 + treeNodeCount(t.l) + treeNodeCount(t.r)
}

export function treeToTernary(t: DispTree): string {
  const out: string[] = []
  const stack: DispTree[] = [t]
  while (stack.length) {
    const n = stack.pop()!
    if (n.tag === 'L') out.push('0')
    else if (n.tag === 'S') { out.push('1'); stack.push(n.c) }
    else { out.push('2'); stack.push(n.r, n.l) }
  }
  return out.join('')
}

export function ternaryToTree(s: string): DispTree {
  let i = 0
  function parse(): DispTree {
    if (i >= s.length) throw new Error('truncated ternary')
    const ch = s[i++]
    if (ch === '0') return T_L
    if (ch === '1') return T_S(parse())
    if (ch === '2') { const l = parse(); const r = parse(); return T_F(l, r) }
    throw new Error(`bad ternary char '${ch}'`)
  }
  const r = parse()
  if (i !== s.length) throw new Error('trailing ternary chars')
  return r
}

export function describeTagFromTree(t: DispTree): string {
  if (t.tag !== 'F') return 'leaf'
  const tags = ['prim', 'route', 'seq', 'par', 'loop', 'init', 'drop', 'quote', 'run', 'seal']
  return tags[treeToNat(t.l)] ?? 'unknown'
}
