/// THE REAL 2D LATTICE MACHINE (Honest Physics — zero decorative pulses!):
///
/// - Every cell on the 2D grid holds finite local state (pad, gate, wire-junction, code-cell,
///   reg-cell, forget-vent, or fault).
/// - Signals ACTUALLY travel 1 cell per tick along routed wire paths (hard lane cap = 2 lanes/cell).
/// - A gate cell fires ONLY when all of its input signals have physically arrived at its cell!
/// - Three firing regimes outside the reversible local gate rule (SUBSTRATE_GOALS Check 1 & 7):
///     1. 'clocked'  : all ready sites fire each tick (deterministic clean run)
///     2. 'async'    : random subset of ready sites fires each tick (proves order-independence!)
///     3. 'thermal'  : Brownian push + thermal noise (Metropolis acceptance; heat = accepted energy drop)
/// - Every cost (ticks, cells, wireHops, heatKT, bitsForgotten, errorBits) is summed directly
///   from actual cell events — no gate or chip invents its own cost!
/// - True physical time-reversal (†): flipping a forget-free grid reverses every signal along its
///   wire and fires each gate's exact inverse rule, returning bit-for-bit to initial inputs!

import type { CodeCell, FlatOp, OpTag } from './lang.js'
import { invertOpTag } from './lang.js'

export type FiringRegime = 'clocked' | 'async' | 'thermal'

export interface LatticeSettings {
  regime: FiringRegime
  pushKT: number        // forward drive bias in kT (thermal regime)
  noiseRate: number     // probability of thermal glitch / bit-flip (0..0.25)
  seed: number
}

export const DEFAULT_SETTINGS: LatticeSettings = {
  regime: 'clocked',
  pushKT: 3.0,
  noiseRate: 0.0,
  seed: 7
}

export type CellRole = 'empty' | 'in' | 'out' | 'gate' | 'forget' | 'code' | 'reg' | 'alu' | 'bus' | 'sync' | 'fault'

export interface Site {
  readonly id: number
  readonly col: number
  readonly row: number
  readonly role: CellRole
  label: string
  sub?: string
  op?: OpTag
  opIdx?: number
  readonly sealPath: string[]
  wireNames: string[] // input/output wire names for gates/pads
  readonly codeBit?: 0 | 1     // for `read` reflection or code memory cells
  readonly dataInCount: number // leading input ports consumed by applyLocalRule (rest are control/fetch)
  readonly dataOutCount: number // leading output ports produced by applyLocalRule (rest are control/sync)
  readonly codeFetchPort?: number // optional input port physically carrying the code cell bit for `read`
  readonly isKeepPad?: boolean // right-edge wire-conservation pad for non-primary live wires
  // Live physical state at this cell!
  inReady: boolean[]
  inVal: (0 | 1)[]
  outReady: boolean[]
  outVal: (0 | 1)[]
  fired: boolean
  revFired: boolean
  faulted: boolean             // partial precondition failed (e.g., assert0 on 1 or set on non-blank!)
  faultReason?: string
  heatGlow: number
  lastFireTick: number
}

/// Optional configuration for a True Single-ALU Stored-Program CPU running on the 2D lattice.
export interface CpuConfig {
  readonly ops: FlatOp[]
  readonly codeSiteIds: number[]
  readonly regSiteByWire: Record<string, number>
  readonly aluSiteId: number
  readonly pcSiteId: number
  readonly forgetSiteId: number
  readonly busCells: [number, number][] // permanent shared Instruction/Data bus spine cells
}

export interface WireTrack {
  readonly id: number
  readonly wireName: string
  readonly fromSite: number
  readonly fromPort: number
  readonly toSite: number
  readonly toPort: number
  readonly isCodeBus: boolean
  readonly isControl: boolean
  path: [number, number][]     // explicit 1-cell-step Manhattan path through grid cells
  broken: boolean
  // Live physical signal state on this wire!
  active: boolean
  pos: number                  // current cell index along path (0..path.length-1)
  dir: 1 | -1                  // +1 forward, -1 backward (†)
  val: 0 | 1
  delivered: boolean
  glitched: boolean
}

export interface CellBill {
  ticks: number
  activeCells: number
  gateFirings: number
  wireHops: number
  heatKT: number               // summed strictly from cell events (push + clock + forgotten bits)
  bitsForgotten: number        // exact count of bits vented through `forget`
  blanksAllocated: number
  blanksReclaimed: number
  codeReads: number
  preconditionErrors: number
}

export function zeroBill(): CellBill {
  return {
    ticks: 0, activeCells: 0, gateFirings: 0, wireHops: 0,
    heatKT: 0, bitsForgotten: 0, blanksAllocated: 0, blanksReclaimed: 0,
    codeReads: 0, preconditionErrors: 0
  }
}

export function makeRng(seed: number): () => number {
  let s = (seed >>> 0) || 1
  return () => {
    s = (Math.imul(s, 1664525) + 1013904223) >>> 0
    return s / 4294967296
  }
}

/// Evaluate ONE local gate cell's exact partial-bijection rule (or `forget`).
export function applyLocalRule(
  op: OpTag,
  ins: (0 | 1)[],
  codeBit: 0 | 1 = 0
): { outs: (0 | 1)[]; forgotten: number; blankDelta: number; codeRead: number; fault?: string } {
  const b = (i: number): 0 | 1 => (ins[i] ?? 0) as 0 | 1
  switch (op) {
    case 'not': return { outs: [(1 - b(0)) as 0 | 1], forgotten: 0, blankDelta: 0, codeRead: 0 }
    case 'cnot': return { outs: [b(0), (b(0) ^ b(1)) as 0 | 1], forgotten: 0, blankDelta: 0, codeRead: 0 }
    case 'toff': return { outs: [b(0), b(1), (b(2) ^ (b(0) & b(1))) as 0 | 1], forgotten: 0, blankDelta: 0, codeRead: 0 }
    case 'fred': {
      const c = b(0), x = b(1), y = b(2)
      return { outs: [c, c ? y : x, c ? x : y], forgotten: 0, blankDelta: 0, codeRead: 0 }
    }
    case 'swap': return { outs: [b(1), b(0)], forgotten: 0, blankDelta: 0, codeRead: 0 }
    case 'set_and': {
      if (b(2) !== 0) return { outs: ins, forgotten: 0, blankDelta: 0, codeRead: 0, fault: 'set_and requires target wire == 0 (blank)' }
      return { outs: [b(0), b(1), (b(0) & b(1)) as 0 | 1], forgotten: 0, blankDelta: 0, codeRead: 0 }
    }
    case 'clr_and': {
      const want = (b(0) & b(1)) as 0 | 1
      if (b(2) !== want) return { outs: ins, forgotten: 0, blankDelta: 0, codeRead: 0, fault: `clr_and expected target == ${want}, got ${b(2)}` }
      return { outs: [b(0), b(1), 0], forgotten: 0, blankDelta: 0, codeRead: 0 }
    }
    case 'set_xor': {
      if (b(2) !== 0) return { outs: ins, forgotten: 0, blankDelta: 0, codeRead: 0, fault: 'set_xor requires target wire == 0 (blank)' }
      return { outs: [b(0), b(1), (b(0) ^ b(1)) as 0 | 1], forgotten: 0, blankDelta: 0, codeRead: 0 }
    }
    case 'clr_xor': {
      const want = (b(0) ^ b(1)) as 0 | 1
      if (b(2) !== want) return { outs: ins, forgotten: 0, blankDelta: 0, codeRead: 0, fault: `clr_xor expected target == ${want}, got ${b(2)}` }
      return { outs: [b(0), b(1), 0], forgotten: 0, blankDelta: 0, codeRead: 0 }
    }
    case 'set_maj': {
      if (b(3) !== 0) return { outs: ins, forgotten: 0, blankDelta: 0, codeRead: 0, fault: 'set_maj requires target wire == 0 (blank)' }
      const m = (b(0) + b(1) + b(2) >= 2 ? 1 : 0) as 0 | 1
      return { outs: [b(0), b(1), b(2), m], forgotten: 0, blankDelta: 0, codeRead: 0 }
    }
    case 'clr_maj': {
      const m = (b(0) + b(1) + b(2) >= 2 ? 1 : 0) as 0 | 1
      if (b(3) !== m) return { outs: ins, forgotten: 0, blankDelta: 0, codeRead: 0, fault: `clr_maj expected target == ${m}, got ${b(3)}` }
      return { outs: [b(0), b(1), b(2), 0], forgotten: 0, blankDelta: 0, codeRead: 0 }
    }
    case 'blank': return { outs: [0], forgotten: 0, blankDelta: 1, codeRead: 0 }
    case 'assert0': {
      if (b(0) !== 0) return { outs: [], forgotten: 0, blankDelta: 0, codeRead: 0, fault: 'assert0 failed: wire held 1 instead of blank 0' }
      return { outs: [], forgotten: 0, blankDelta: -1, codeRead: 0 }
    }
    case 'forget': {
      // The ONLY irreversible rule: vents 1 bit off the grid!
      return { outs: [], forgotten: 1, blankDelta: 0, codeRead: 0 }
    }
    case 'read': {
      // Copies bit from code cell at rest onto target wire (XOR onto known-0 blank; self-inverse!).
      // If a physical wire from the code cell delivered port 1, use that live signal directly.
      const bit = ins.length >= 2 ? b(1) : codeBit
      return { outs: [(b(0) ^ bit) as 0 | 1], forgotten: 0, blankDelta: 0, codeRead: 1 }
    }
  }
}

// ── Hard-Capacity 2D Grid Router (max 3 metal layers per cell, zero cheating!) ──

export const MAX_LANES_PER_CELL = 3

export function routeLatticeWires(
  cols: number,
  rows: number,
  sites: Site[],
  wires: WireTrack[],
  faults: ReadonlySet<string>
): { broken: number; totalHops: number } {
  const laneCount = new Int8Array(cols * rows)
  const siteCells = new Set<number>()
  for (const s of sites) siteCells.add(s.row * cols + s.col)

  let broken = 0
  let totalHops = 0

  for (const w of wires) {
    const a = sites[w.fromSite], b = sites[w.toSite]
    const path = routeOneWire(cols, rows, a.col, a.row, b.col, b.row, faults, laneCount, siteCells, w.isCodeBus)
    if (!path) {
      w.broken = true
      w.path = [[a.col, a.row], [b.col, b.row]]
      broken++
    } else {
      w.broken = false
      w.path = path
      totalHops += Math.max(0, path.length - 1)
      for (let i = 1; i < path.length - 1; i++) {
        laneCount[path[i][1] * cols + path[i][0]]++
      }
    }
  }
  return { broken, totalHops }
}

function routeOneWire(
  cols: number,
  rows: number,
  sc: number,
  sr: number,
  ec: number,
  er: number,
  faults: ReadonlySet<string>,
  laneCount: Int8Array,
  siteCells: Set<number>,
  preferTop: boolean
): [number, number][] | null {
  const N = cols * rows
  const dist = new Float64Array(N).fill(Infinity)
  const prev = new Int32Array(N).fill(-1)
  const start = sr * cols + sc
  const end = er * cols + ec
  dist[start] = 0
  const heap: number[] = [start]
  const dirs = preferTop ? [[0, -1], [1, 0], [-1, 0], [0, 1]] : [[1, 0], [0, 1], [0, -1], [-1, 0]]

  while (heap.length) {
    let bi = 0
    for (let i = 1; i < heap.length; i++) if (dist[heap[i]] < dist[heap[bi]]) bi = i
    const cur = heap.splice(bi, 1)[0]
    if (cur === end) {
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
      const nk = nr * cols + nc
      if (nk !== end && faults.has(`${nc},${nr}`)) continue
      // Hard lane capacity on empty routing cells!
      if (nk !== end && laneCount[nk] >= MAX_LANES_PER_CELL) continue
      let cost = 1.0
      if (nk !== end && siteCells.has(nk)) cost += 8.0
      if (laneCount[nk] > 0) cost += 2.2
      if (preferTop && nr <= 1) cost -= 0.1
      const nd = dist[cur] + cost
      if (nd < dist[nk]) {
        dist[nk] = nd
        prev[nk] = cur
        heap.push(nk)
      }
    }
  }
  return null
}

// ── Spatial Compiler: FlatOps + CodeCells -> Live 2D Lattice ──

export interface LatticeLayoutOpts {
  readonly extraCodeRow: boolean     // FPGA/Fabric config row or CPU code memory row
  readonly areaOverheadPerGate: number // e.g. ASIC=1, FPGA=2 (LUT+switchbox)
  readonly targetLabel: string
}

export class LatticeMachine {
  readonly cols: number
  readonly rows: number
  readonly sites: Site[]
  readonly wires: WireTrack[]
  readonly codeCells: CodeCell[]
  readonly inputNames: string[]
  readonly outputNames: string[]
  readonly initBits: Record<string, 0 | 1>
  readonly reversible: boolean
  readonly targetLabel: string
  readonly areaOverhead: number
  readonly cpu?: CpuConfig

  faults = new Set<string>()
  settings: LatticeSettings
  bill: CellBill = zeroBill()
  direction: 1 | -1 = 1
  done = false
  haltedFault: string | null = null
  brokenWires = 0
  routedHops = 0
  cpuPc = 0
  cpuPhase: 'idle' | 'fetch' | 'writeback' | 'done' = 'idle'
  private cpuCurWireArgs: string[] = []
  private cpuCurOp: OpTag = 'not'
  private rng: () => number

  constructor(
    cols: number,
    rows: number,
    sites: Site[],
    wires: WireTrack[],
    codeCells: CodeCell[],
    inputNames: string[],
    outputNames: string[],
    initBits: Record<string, 0 | 1>,
    reversible: boolean,
    targetLabel: string,
    areaOverhead = 1,
    settings: LatticeSettings = DEFAULT_SETTINGS,
    cpu?: CpuConfig
  ) {
    this.cols = cols
    this.rows = rows
    this.sites = sites
    this.wires = wires
    this.codeCells = codeCells
    this.inputNames = inputNames
    this.outputNames = outputNames
    this.initBits = { ...initBits }
    this.reversible = reversible
    this.targetLabel = targetLabel
    this.areaOverhead = areaOverhead
    this.settings = { ...settings }
    this.cpu = cpu
    this.rng = makeRng(settings.seed)
    this.reroute()
    this.reset()
  }

  reroute(): void {
    if (this.cpu) {
      // Check if existing live CPU bus tracks can route cleanly around faults
      const r = routeLatticeWires(this.cols, this.rows, this.sites, this.wires, this.faults)
      this.brokenWires = r.broken
      this.routedHops = r.totalHops
      this.recomputeActiveCells()
      return
    }
    const r = routeLatticeWires(this.cols, this.rows, this.sites, this.wires, this.faults)
    this.brokenWires = r.broken
    this.routedHops = r.totalHops
    this.recomputeActiveCells()
  }

  private recomputeActiveCells(): void {
    const used = new Set<number>()
    for (const s of this.sites) used.add(s.row * this.cols + s.col)
    if (this.cpu) {
      for (const [c, r] of this.cpu.busCells) used.add(r * this.cols + c)
      this.bill.activeCells = used.size
      return
    }
    for (const w of this.wires) {
      if (w.broken) continue
      for (const [c, r] of w.path) used.add(r * this.cols + c)
    }
    const gateCount = this.sites.filter(s => s.role === 'gate' || s.role === 'alu').length
    this.bill.activeCells = used.size + gateCount * Math.max(0, this.areaOverhead - 1)
  }

  reset(newBits?: Record<string, 0 | 1>): void {
    if (newBits) Object.assign(this.initBits, newBits)
    this.bill = zeroBill()
    this.recomputeActiveCells()
    this.direction = 1
    this.done = false
    this.haltedFault = null
    this.brokenWires = 0
    this.rng = makeRng(this.settings.seed)

    for (const s of this.sites) {
      s.inReady.fill(false)
      s.inVal.fill(0)
      s.outReady.fill(false)
      s.outVal.fill(0)
      s.fired = false
      s.revFired = false
      s.faulted = false
      s.faultReason = undefined
      s.heatGlow = 0
      s.lastFireTick = -1
    }

    if (this.cpu) {
      // Seed Register File with initial input bits (0 for blank-allocatable registers)
      for (const [w, sid] of Object.entries(this.cpu.regSiteByWire)) {
        const reg = this.sites[sid]
        const v = (this.initBits[w] ?? 0) as 0 | 1
        reg.outVal[0] = v
        reg.inVal[0] = v
        reg.outReady[0] = true
        reg.inReady[0] = true
      }
      for (const cSid of this.cpu.codeSiteIds) {
        const cs = this.sites[cSid]
        cs.outVal[0] = cs.codeBit ?? 0
        cs.outReady[0] = true
      }
      this.cpuPc = 0
      this.wires.length = 0
      if (this.cpu.ops.length === 0) {
        this.cpuPhase = 'done'
        this.done = true
      } else {
        this.launchCpuCycle(0, 1)
      }
      return
    }

    for (const w of this.wires) {
      w.active = false
      w.pos = 0
      w.dir = 1
      w.val = 0
      w.delivered = false
      w.glitched = false
    }

    // Seed real input bits on input pads and unconditional blank/code sources!
    for (const s of this.sites) {
      if (s.role === 'in') {
        const v = (this.initBits[s.label] ?? (s.sub === 'ctrl' ? 1 : 0)) as 0 | 1
        s.outReady[0] = true
        s.outVal[0] = v
        s.fired = true
        this.launchOutgoing(s.id, 0, v, 1)
      } else if ((s.role === 'gate' || s.role === 'alu') && s.op === 'blank' && s.inReady.length === 0) {
        s.outReady[0] = true
        s.outVal[0] = 0
        s.fired = true
        this.bill.blanksAllocated++
        this.launchOutgoing(s.id, 0, 0, 1)
      } else if (s.role === 'code') {
        s.outReady[0] = true
        s.outVal[0] = s.codeBit ?? 0
        s.fired = true
        this.launchOutgoing(s.id, 0, s.codeBit ?? 0, 1)
      }
    }
  }

  /// Launch one physical fetch-operands cycle on the single-ALU CPU!
  private launchCpuCycle(pc: number, dir: 1 | -1): void {
    const cpu = this.cpu!
    const op = cpu.ops[pc]
    const effectiveOp = dir === 1 ? op.op : invertOpTag(op.op)
    if (!effectiveOp) {
      this.haltedFault = `CPU †: cannot invert ${op.op} at pc=${pc}`
      return
    }
    const wireArgs = op.op === 'read' ? [op.args[1]] : op.args
    this.cpuCurOp = effectiveOp
    this.cpuCurWireArgs = wireArgs
    this.cpuPhase = 'fetch'

    const alu = this.sites[cpu.aluSiteId]
    const pcSite = this.sites[cpu.pcSiteId]
    const codeSite = this.sites[cpu.codeSiteIds[pc]]
    alu.label = dir === 1 ? `ALU:${effectiveOp}` : `ALU†:${effectiveOp}`
    alu.sub = `pc=${pc}`
    alu.op = effectiveOp
    alu.opIdx = pc
    alu.wireNames = wireArgs
    alu.fired = false
    alu.revFired = false
    pcSite.sub = `pc=${pc}`
    pcSite.heatGlow = 0.6
    codeSite.heatGlow = 0.9

    this.wires.length = 0
    let wid = 0
    const pushTrack = (wireName: string, fromSite: number, toSite: number, toPort: number, val: 0 | 1, isCodeBus: boolean, isControl: boolean) => {
      this.wires.push({
        id: wid++, wireName, fromSite, fromPort: 0, toSite, toPort,
        isCodeBus, isControl, path: [], broken: false,
        active: true, pos: 0, dir: 1, val, delivered: false, glitched: false
      })
    }

    // 1. Instruction fetch pulse: Row-0 ROM M[pc] -> ALU
    pushTrack(`fetch[${pc}]`, cpu.codeSiteIds[pc], cpu.aluSiteId, 100, codeSite.codeBit ?? 0, true, true)
    // 2. PC step pulse: PC -> ALU
    pushTrack(`pc=${pc}`, cpu.pcSiteId, cpu.aluSiteId, 101, 1, false, true)
    // 3. Optional `read(cAddr -> out)` physical ROM read pulse: M[cAddr] -> ALU
    if (effectiveOp === 'read') {
      const cAddr = Number(op.args[0]) % Math.max(1, this.codeCells.length)
      const targetCodeSite = this.sites[cpu.codeSiteIds[cAddr]]
      targetCodeSite.heatGlow = 1.0
      pushTrack(`read_M[${cAddr}]`, cpu.codeSiteIds[cAddr], cpu.aluSiteId, 102, targetCodeSite.codeBit ?? 0, true, false)
    }
    // 4. Data operand pulses: Register File -> ALU (unless `blank` which creates a new 0!)
    if (effectiveOp !== 'blank') {
      wireArgs.forEach((w, pIdx) => {
        const regSid = cpu.regSiteByWire[w]
        const regVal = this.sites[regSid].outVal[0]
        this.sites[regSid].heatGlow = 0.55
        pushTrack(w, regSid, cpu.aluSiteId, pIdx, regVal, false, false)
      })
    }

    const r = routeLatticeWires(this.cols, this.rows, this.sites, this.wires, this.faults)
    this.brokenWires = r.broken
    this.routedHops += r.totalHops
    for (const w of this.wires) {
      if (!w.broken && w.path.length <= 1) { w.delivered = true; w.active = false }
    }
  }

  private stepCpu(): void {
    const cpu = this.cpu!
    const alu = this.sites[cpu.aluSiteId]

    // 1. Advance every active physical bus pulse 1 cell along its routed path
    for (const w of this.wires) {
      if (!w.active || w.delivered || w.broken) continue
      const dec = this.shouldFire()
      if (!dec.fire) continue
      w.pos++
      this.bill.wireHops++
      this.bill.heatKT += dec.heatKT * 0.15
      if (dec.flipNoise && !w.isControl) {
        w.val = (1 - w.val) as 0 | 1
        w.glitched = true
      }
      if (w.pos >= w.path.length - 1) {
        w.delivered = true
        w.active = false
        if (this.cpuPhase === 'writeback' && !w.isControl) {
          const dst = this.sites[w.toSite]
          if (dst.role === 'reg') {
            dst.outVal[0] = w.val
            dst.inVal[0] = w.val
            dst.inReady[0] = true
            dst.heatGlow = 0.75
          } else if (dst.role === 'forget') {
            dst.heatGlow = 1.0
          }
        }
      }
    }

    const allDelivered = this.wires.every(w => w.delivered)
    if (!allDelivered) return

    if (this.cpuPhase === 'fetch') {
      // Fire the ONE physical ALU cell!
      const dec = this.shouldFire()
      if (!dec.fire) return

      const op = this.cpuCurOp
      const wireArgs = this.cpuCurWireArgs
      const dataIns: (0 | 1)[] = []
      if (op !== 'blank') {
        for (let i = 0; i < wireArgs.length; i++) {
          const tr = this.wires.find(w => w.toPort === i)
          dataIns.push(tr ? tr.val : 0)
        }
      }
      const readTrack = this.wires.find(w => w.toPort === 102)
      const liveCodeBit = readTrack ? readTrack.val : 0

      const res = applyLocalRule(op, dataIns, liveCodeBit)
      alu.fired = true
      alu.heatGlow = 0.85
      alu.lastFireTick = this.bill.ticks
      this.bill.gateFirings++
      this.bill.heatKT += dec.heatKT * 0.4

      if (res.fault) {
        alu.faulted = true
        alu.faultReason = this.direction === -1 ? `† inverse caught error: ${res.fault}` : res.fault
        this.bill.preconditionErrors++
        this.haltedFault = `${alu.label}: ${alu.faultReason}`
        return
      }
      if (res.forgotten > 0) {
        this.bill.bitsForgotten += res.forgotten
        this.bill.heatKT += res.forgotten * (Math.LN2 + 2.0)
      }
      if (res.blankDelta > 0) this.bill.blanksAllocated += res.blankDelta
      if (res.blankDelta < 0) this.bill.blanksReclaimed += -res.blankDelta
      if (res.codeRead > 0) this.bill.codeReads += res.codeRead

      // Launch real physical writeback pulses: ALU -> Register File (+ VENT if forget, + PC ack)
      this.cpuPhase = 'writeback'
      this.wires.length = 0
      let wid = 0
      const pushWB = (wireName: string, toSite: number, val: 0 | 1, isControl: boolean) => {
        this.wires.push({
          id: wid++, wireName, fromSite: cpu.aluSiteId, fromPort: 0, toSite, toPort: 0,
          isCodeBus: false, isControl, path: [], broken: false,
          active: true, pos: 0, dir: 1, val, delivered: false, glitched: false
        })
      }

      for (let i = 0; i < res.outs.length; i++) {
        let outBit = res.outs[i]
        if (dec.flipNoise && i === res.outs.length - 1) outBit = (1 - outBit) as 0 | 1
        const wName = wireArgs[i]
        pushWB(wName, cpu.regSiteByWire[wName], outBit, false)
      }
      if (res.forgotten > 0) {
        pushWB(`vent:${wireArgs[0]}`, cpu.forgetSiteId, dataIns[0] ?? 0, false)
      }
      pushWB('pc_next', cpu.pcSiteId, 1, true)

      const r = routeLatticeWires(this.cols, this.rows, this.sites, this.wires, this.faults)
      this.brokenWires = r.broken
      this.routedHops += r.totalHops
      for (const w of this.wires) {
        if (!w.broken && w.path.length <= 1) {
          w.delivered = true; w.active = false
          const dst = this.sites[w.toSite]
          if (dst.role === 'reg') { dst.outVal[0] = w.val; dst.inVal[0] = w.val; dst.inReady[0] = true }
        }
      }
      return
    }

    if (this.cpuPhase === 'writeback') {
      this.cpuPc += this.direction
      if (this.direction === 1 && this.cpuPc >= cpu.ops.length) {
        this.cpuPhase = 'done'
        this.done = true
        this.sites[cpu.pcSiteId].sub = 'HALT'
        this.wires.length = 0
      } else if (this.direction === -1 && this.cpuPc < 0) {
        this.cpuPhase = 'done'
        this.done = true
        this.sites[cpu.pcSiteId].sub = 'pc=0†'
        this.wires.length = 0
      } else {
        this.launchCpuCycle(this.cpuPc, this.direction)
      }
    }
  }

  toggleFault(col: number, row: number): boolean {
    for (const s of this.sites) if (s.col === col && s.row === row) return false
    const k = `${col},${row}`
    if (this.faults.has(k)) this.faults.delete(k)
    else this.faults.add(k)
    this.reroute()
    this.reset()
    return true
  }

  /// Inject a real bit flip into a live in-flight data wire (to test error propagation & † detection!).
  zapLiveWire(): boolean {
    const activeWires = this.wires.filter(w => w.active && !w.delivered && !w.isControl && !w.isCodeBus)
    const deliveredData = this.wires.filter(w => w.delivered && !w.isControl && !w.isCodeBus)
    const target = activeWires[0] ?? deliveredData[deliveredData.length - 1] ?? this.wires.find(w => w.active || w.delivered)
    if (!target) return false
    target.val = (1 - target.val) as 0 | 1
    target.glitched = true
    if (target.delivered) {
      const dst = this.sites[target.toSite]
      if (dst && target.toPort < dst.inVal.length) dst.inVal[target.toPort] = target.val
    }
    return true
  }

  /// Physically flip execution direction (†) on the grid!
  flipDirection(): { ok: boolean; reason?: string } {
    if (!this.reversible && this.direction === 1) {
      return { ok: false, reason: 'Program uses forget(): bits left the grid, so exact physical † reversal is impossible.' }
    }
    this.direction = this.direction === 1 ? -1 : 1
    this.done = false
    this.haltedFault = null

    if (this.cpu) {
      if (this.direction === -1) {
        // Flush any in-flight writebacks of the current instruction before reversing it
        if (this.cpuPhase === 'writeback') {
          for (const w of this.wires) {
            if (!w.delivered && !w.isControl) {
              const dst = this.sites[w.toSite]
              if (dst?.role === 'reg') { dst.outVal[0] = w.val; dst.inVal[0] = w.val }
            }
          }
          // Current cpuPc finished executing, so start reversing FROM cpuPc
          this.launchCpuCycle(this.cpuPc, -1)
        } else if (this.cpuPhase === 'done') {
          this.cpuPc = this.cpu.ops.length - 1
          if (this.cpuPc < 0) { this.done = true; return { ok: true } }
          this.launchCpuCycle(this.cpuPc, -1)
        } else {
          // Was fetching instruction cpuPc (not executed yet): reverse from cpuPc - 1
          this.cpuPc = this.cpuPc - 1
          if (this.cpuPc < 0) { this.cpuPhase = 'done'; this.done = true; this.wires.length = 0; return { ok: true } }
          this.launchCpuCycle(this.cpuPc, -1)
        }
      } else {
        this.reset()
      }
      return { ok: true }
    }

    if (this.direction === -1) {
      // Prepare sites for genuine wave-by-wave reverse propagation right-to-left!
      for (const s of this.sites) {
        if (s.role === 'in') {
          s.outReady.fill(false)
          s.revFired = false
        } else if (s.role === 'gate' || s.role === 'alu' || s.role === 'sync') {
          if (!s.fired) {
            s.revFired = true // never fired forward, so ignore on reverse
          } else {
            s.revFired = false
            s.outReady.fill(false)
          }
        } else if (s.role === 'out') {
          s.revFired = false
        }
      }

      // 1. Reverse mid-flight non-code wires in place, and bounce wires sitting at unfired sites
      for (const w of this.wires) {
        if (w.broken || w.isCodeBus) continue
        if (w.active && !w.delivered) {
          w.dir = -1
        } else if (w.delivered) {
          const dst = this.sites[w.toSite]
          if (dst && dst.role !== 'out' && !dst.fired) {
            w.active = true
            w.delivered = false
            w.dir = -1
            w.pos = Math.max(0, w.path.length - 1)
            if (w.path.length <= 1) this.deliverBackward(w)
          }
        }
      }

      // 2. Launch reverse pulses from every reached output pad (including keep/HALT/WARP_END) & terminal assert0!
      for (const s of this.sites) {
        if (s.role === 'out' && s.inReady[0]) {
          s.revFired = true
          this.launchIncomingReverse(s.id, 0, s.inVal[0])
        } else if ((s.role === 'gate' || s.role === 'alu') && s.op === 'assert0' && s.fired && s.outVal.length === 0) {
          s.revFired = true
          this.launchIncomingReverse(s.id, 0, 0)
          for (let k = s.dataInCount; k < s.inVal.length; k++) {
            this.launchIncomingReverse(s.id, k, 1)
          }
        }
      }
    } else {
      // Flipping back to forward: restart cleanly from current input bits
      this.reset()
    }
    return { ok: true }
  }

  private launchOutgoing(siteId: number, port: number, val: 0 | 1, dir: 1 | -1): void {
    for (const w of this.wires) {
      if (w.fromSite === siteId && w.fromPort === port && !w.broken) {
        w.active = true
        w.delivered = false
        w.dir = dir
        w.pos = 0
        w.val = val
        w.glitched = false
        if (w.path.length <= 1) this.deliverForward(w)
      }
    }
  }

  private launchIncomingReverse(siteId: number, inPort: number, val: 0 | 1): void {
    for (const w of this.wires) {
      if (w.toSite === siteId && w.toPort === inPort && !w.broken && !w.isCodeBus) {
        w.active = true
        w.delivered = false
        w.dir = -1
        w.pos = Math.max(0, w.path.length - 1)
        w.val = val
        if (w.path.length <= 1) this.deliverBackward(w)
      }
    }
  }

  private deliverForward(w: WireTrack): void {
    w.delivered = true
    w.active = false
    const dst = this.sites[w.toSite]
    if (!dst) return
    if (w.toPort < dst.inReady.length) {
      dst.inReady[w.toPort] = true
      dst.inVal[w.toPort] = w.val
    }
  }

  private deliverBackward(w: WireTrack): void {
    w.delivered = true
    w.active = false
    const src = this.sites[w.fromSite]
    if (!src) return
    if (w.fromPort < src.outReady.length) {
      src.outReady[w.fromPort] = true
      src.outVal[w.fromPort] = w.val
    }
  }

  /// Decide whether a ready site/wire fires on this tick under the active physical regime!
  private shouldFire(): { fire: boolean; heatKT: number; flipNoise: boolean } {
    const { regime, pushKT, noiseRate } = this.settings
    if (regime === 'clocked') {
      const flip = noiseRate > 0 && this.rng() < noiseRate
      // Clocked CMOS-like jump: ~2.2 kT per switching cell (from SUBSTRATE_DYNAMICS.md)
      return { fire: true, heatKT: 2.2, flipNoise: flip }
    }
    if (regime === 'async') {
      // Random asynchronous firing order (~55% chance per ready site per tick) — order never changes answer!
      if (this.rng() > 0.55) return { fire: false, heatKT: 0, flipNoise: false }
      const flip = noiseRate > 0 && this.rng() < noiseRate
      return { fire: true, heatKT: 1.4, flipNoise: flip }
    }
    // Thermal / Brownian regime with forward push ε (pushKT):
    // Acceptance rate scales with push/(1+push), heat given up per accepted forward step = pushKT * 0.35
    const pAccept = 1 / (1 + Math.exp(-Math.max(-4, pushKT - 0.8)))
    if (this.rng() > pAccept) return { fire: false, heatKT: 0, flipNoise: false }
    const flip = noiseRate > 0 && this.rng() < noiseRate
    return { fire: true, heatKT: Math.max(0.15, pushKT * 0.35), flipNoise: flip }
  }

  /// Advance the REAL 2D cell lattice by 1 tick!
  step(): void {
    if (this.done || this.haltedFault || this.brokenWires > 0) return
    this.bill.ticks++

    for (const s of this.sites) s.heatGlow = Math.max(0, s.heatGlow - 0.14)

    if (this.cpu) {
      this.stepCpu()
      return
    }

    if (this.direction === 1) {
      this.stepForward()
    } else {
      this.stepBackward()
    }
  }

  private stepForward(): void {
    // 1. Advance every active wire pulse by 1 grid cell along its routed path
    for (const w of this.wires) {
      if (!w.active || w.delivered || w.broken) continue
      const dec = this.shouldFire()
      if (!dec.fire) continue
      w.pos++
      this.bill.wireHops++
      this.bill.heatKT += dec.heatKT * 0.15
      if (dec.flipNoise) {
        w.val = (1 - w.val) as 0 | 1
        w.glitched = true
      }
      if (w.pos >= w.path.length - 1) {
        this.deliverForward(w)
      }
    }

    // 2. Fire every gate / alu / forget / sync site whose physical inputs have ALL arrived!
    for (const s of this.sites) {
      if (s.fired) continue
      if (s.role === 'sync') {
        if (s.inReady.length === 0 || !s.inReady.every(Boolean)) continue
        const dec = this.shouldFire()
        if (!dec.fire) continue
        s.fired = true
        s.lastFireTick = this.bill.ticks
        this.bill.heatKT += dec.heatKT * 0.15
        for (let i = 0; i < s.outVal.length; i++) {
          s.outVal[i] = 1
          s.outReady[i] = true
          this.launchOutgoing(s.id, i, 1, 1)
        }
        continue
      }
      if (s.role !== 'gate' && s.role !== 'forget' && s.role !== 'alu') continue
      if (s.inReady.length === 0 || !s.inReady.every(Boolean)) continue
      const dec = this.shouldFire()
      if (!dec.fire) continue

      const op = s.op!
      const dataIns = s.inVal.slice(0, s.dataInCount)
      const liveCodeBit = s.codeFetchPort !== undefined ? s.inVal[s.codeFetchPort] : (s.codeBit ?? 0)
      const res = applyLocalRule(op, dataIns, liveCodeBit)
      s.fired = true
      s.lastFireTick = this.bill.ticks
      this.bill.gateFirings++
      this.bill.heatKT += dec.heatKT * 0.4
      if (res.fault) {
        s.faulted = true
        s.faultReason = res.fault
        this.bill.preconditionErrors++
        this.haltedFault = `${s.label}: ${res.fault}`
        return
      }
      if (res.forgotten > 0) {
        this.bill.bitsForgotten += res.forgotten
        // Landauer floor ln(2) kT + switching overhead per forgotten bit leaving the grid
        this.bill.heatKT += res.forgotten * (Math.LN2 + 2.0)
        s.heatGlow = 1
      }
      if (res.blankDelta > 0) this.bill.blanksAllocated += res.blankDelta
      if (res.blankDelta < 0) this.bill.blanksReclaimed += -res.blankDelta
      if (res.codeRead > 0) this.bill.codeReads += res.codeRead

      for (let i = 0; i < res.outs.length; i++) {
        let outBit = res.outs[i]
        if (dec.flipNoise && i === res.outs.length - 1) outBit = (1 - outBit) as 0 | 1
        s.outVal[i] = outBit
        s.outReady[i] = true
        this.launchOutgoing(s.id, i, outBit, 1)
      }
      // Propagate any extra control/PC/warp-sync output tokens!
      for (let k = s.dataOutCount; k < s.outVal.length; k++) {
        s.outVal[k] = 1
        s.outReady[k] = true
        this.launchOutgoing(s.id, k, 1, 1)
      }
    }

    // 3. Check termination: every output pad & active site reached, no active pulses left
    const anyActive = this.wires.some(w => w.active && !w.delivered)
    const allOuts = this.sites.every(s =>
      (s.role !== 'out' || s.inReady[0]) &&
      ((s.role !== 'gate' && s.role !== 'forget' && s.role !== 'alu' && s.role !== 'sync') || s.fired)
    )
    if (!anyActive && allOuts) this.done = true
  }

  private stepBackward(): void {
    // 1. Move backward pulses 1 cell right-to-left along their wires
    for (const w of this.wires) {
      if (!w.active || w.delivered || w.broken) continue
      const dec = this.shouldFire()
      if (!dec.fire) continue
      w.pos--
      this.bill.wireHops++
      this.bill.heatKT += dec.heatKT * 0.15
      if (w.pos <= 0) {
        this.deliverBackward(w)
      }
    }

    // 2. Fire each gate/alu/sync's exact inverse rule once all its outputs have arrived backward!
    for (const s of this.sites) {
      if (s.revFired) continue
      if (s.role === 'sync') {
        if (s.outReady.length === 0 || !s.outReady.every(Boolean)) continue
        const dec = this.shouldFire()
        if (!dec.fire) continue
        s.revFired = true
        s.lastFireTick = this.bill.ticks
        for (let i = 0; i < s.inVal.length; i++) {
          this.launchIncomingReverse(s.id, i, 1)
        }
        continue
      }
      if (s.role !== 'gate' && s.role !== 'alu') continue
      if (s.outReady.length === 0 || !s.outReady.every(Boolean)) continue
      const dec = this.shouldFire()
      if (!dec.fire) continue
      const invOp = invertOpTag(s.op!)
      if (!invOp) continue
      const dataOuts = s.outVal.slice(0, s.dataOutCount)
      const liveCodeBit = s.codeFetchPort !== undefined ? s.inVal[s.codeFetchPort] : (s.codeBit ?? 0)
      const res = applyLocalRule(invOp, dataOuts, liveCodeBit)
      s.revFired = true
      s.lastFireTick = this.bill.ticks
      this.bill.gateFirings++
      if (res.fault) {
        s.faulted = true
        s.faultReason = `† inverse caught error: ${res.fault}`
        this.haltedFault = s.faultReason
        return
      }
      for (let i = 0; i < res.outs.length; i++) {
        s.inVal[i] = res.outs[i]
        this.launchIncomingReverse(s.id, i, res.outs[i])
      }
      // Pass reverse control/PC/warp-sync token backward (isCodeBus tracks skipped automatically)
      for (let k = s.dataInCount; k < s.inVal.length; k++) {
        this.launchIncomingReverse(s.id, k, 1)
      }
    }

    const anyActive = this.wires.some(w => w.active && !w.delivered)
    const allInsBack = this.sites.every(s =>
      (s.role !== 'in' || s.outReady[0]) &&
      ((s.role !== 'gate' && s.role !== 'alu' && s.role !== 'sync') || !s.fired || s.revFired)
    )
    if (!anyActive && allInsBack) this.done = true
  }

  runToCompletion(maxTicks = 4000): boolean {
    while (!this.done && !this.haltedFault && this.brokenWires === 0 && this.bill.ticks < maxTicks) {
      this.step()
    }
    return this.done
  }

  readOutputs(): Record<string, 0 | 1 | null> {
    const out: Record<string, 0 | 1 | null> = {}
    for (const name of this.outputNames) out[name] = null
    if (this.cpu) {
      for (const name of this.outputNames) {
        const sid = this.cpu.regSiteByWire[name]
        if (sid !== undefined) out[name] = this.done ? this.sites[sid].outVal[0] : null
      }
      return out
    }
    for (const s of this.sites) {
      if (s.role === 'out' && !s.isKeepPad && s.label in out) {
        out[s.label] = s.inReady[0] ? s.inVal[0] : null
      }
    }
    return out
  }

  readRecoveredInputs(): Record<string, 0 | 1 | null> {
    const out: Record<string, 0 | 1 | null> = {}
    for (const name of this.inputNames) out[name] = null
    if (this.cpu) {
      for (const name of this.inputNames) {
        const sid = this.cpu.regSiteByWire[name]
        if (sid !== undefined) out[name] = this.sites[sid].outVal[0]
      }
      return out
    }
    for (const s of this.sites) {
      if (s.role === 'in' && s.label in out) {
        out[s.label] = s.outReady[0] ? s.outVal[0] : null
      }
    }
    return out
  }
}

/// Lay out a list of FlatOps spatially onto a real 2D LatticeMachine (used by Fabric, ASIC, FPGA, GPU).
export function buildSpatialLattice(
  ops: FlatOp[],
  wires: string[],
  codeCells: CodeCell[],
  inputs: string[],
  outputs: string[],
  initBits: Record<string, 0 | 1>,
  reversible: boolean,
  opts: LatticeLayoutOpts,
  settings: LatticeSettings = DEFAULT_SETTINGS
): LatticeMachine {
  const sites: Site[] = []
  const tracks: WireTrack[] = []
  const rowOfWire = new Map<string, number>()

  // Assign each wire its own horizontal lane (with 1 routing alley between lanes -> rowStep = 2!)
  const topRow = opts.extraCodeRow ? 2 : 1
  wires.forEach((w, i) => rowOfWire.set(w, topRow + i * 2))

  // Track the latest site+port driving each named wire
  const driver = new Map<string, { siteId: number; port: number }>()
  const wireCol = new Map<string, number>()

  const addSite = (
    s: Omit<Site, 'id' | 'dataInCount' | 'dataOutCount' | 'inReady' | 'inVal' | 'outReady' | 'outVal' | 'fired' | 'revFired' | 'faulted' | 'heatGlow' | 'lastFireTick'>,
    inN: number,
    outN: number,
    dataInCount = inN,
    dataOutCount = outN
  ): number => {
    const id = sites.length
    sites.push({
      ...s, id, dataInCount, dataOutCount,
      inReady: new Array(inN).fill(false),
      inVal: new Array(inN).fill(0),
      outReady: new Array(outN).fill(false),
      outVal: new Array(outN).fill(0),
      fired: false, revFired: false, faulted: false, heatGlow: 0, lastFireTick: -1
    })
    return id
  }

  const addTrack = (wireName: string, fromSite: number, fromPort: number, toSite: number, toPort: number, isCodeBus = false, isControl = false): void => {
    tracks.push({
      id: tracks.length, wireName, fromSite, fromPort, toSite, toPort,
      isCodeBus, isControl, path: [], broken: false,
      active: false, pos: 0, dir: 1, val: 0, delivered: false, glitched: false
    })
  }

  // Optional row 0: code cells sitting at rest on the grid (for `read` reflection / FPGA config!)
  const codeSiteByAddr = new Map<number, number>()
  if (opts.extraCodeRow) {
    codeCells.forEach((cc, idx) => {
      const sid = addSite({
        col: 2 + idx * 2, row: 0, role: 'code', label: `c${idx}:${cc.op.slice(0, 3)}`,
        sub: `0x${cc.bits.toString(16).padStart(2, '0')}`, sealPath: [], wireNames: [],
        codeBit: ((cc.bits >> 4) & 1) as 0 | 1
      }, 0, 1)
      codeSiteByAddr.set(idx, sid)
    })
  }

  // Input pads at col 1
  for (const w of inputs) {
    const r = rowOfWire.get(w)!
    const sid = addSite({ col: 1, row: r, role: 'in', label: w, sealPath: [], wireNames: [w] }, 0, 1)
    driver.set(w, { siteId: sid, port: 0 })
    wireCol.set(w, 1)
  }

  // Place each operation at topological depth (colStep = 3 for generous clean routing alleys!)
  const colStep = 3
  let maxGateCol = 1
  const usedCell = new Set<string>()
  for (const s of sites) usedCell.add(`${s.col},${s.row}`)

  ops.forEach((op, idx) => {
    const wireArgs = op.op === 'read' ? [op.args[1]] : op.args
    let earliestCol = 1 + colStep
    for (const w of wireArgs) {
      const prevC = wireCol.get(w) ?? 1
      earliestCol = Math.max(earliestCol, prevC + colStep)
    }

    // Place gate on the target wire's row (last arg), shifting down if occupied
    const targetWire = wireArgs[wireArgs.length - 1]
    let row = rowOfWire.get(targetWire) ?? topRow
    let col = earliestCol
    while (usedCell.has(`${col},${row}`)) row++
    usedCell.add(`${col},${row}`)
    maxGateCol = Math.max(maxGateCol, col)

    const isForget = op.op === 'forget'
    const isBlank = op.op === 'blank'
    const isSink = isForget || op.op === 'assert0'
    const hasPhysicalCodeRead = op.op === 'read' && opts.extraCodeRow
    const dataInN = isBlank ? 0 : wireArgs.length
    const inN = hasPhysicalCodeRead ? dataInN + 1 : dataInN
    const outN = isSink ? 0 : wireArgs.length

    let codeBit: 0 | 1 = 0
    if (op.op === 'read') {
      const cAddr = Number(op.args[0]) % Math.max(1, codeCells.length)
      codeBit = ((codeCells[cAddr]?.bits ?? 0) >> 4 & 1) as 0 | 1
    }

    const sid = addSite({
      col, row,
      role: isForget ? 'forget' : 'gate',
      label: op.op,
      sub: op.sealPath[op.sealPath.length - 1],
      op: op.op,
      opIdx: idx,
      sealPath: op.sealPath,
      wireNames: wireArgs,
      codeBit,
      codeFetchPort: hasPhysicalCodeRead ? dataInN : undefined
    }, inN, outN, dataInN, outN)

    if (!isBlank) {
      wireArgs.forEach((w, portIdx) => {
        const drv = driver.get(w)
        if (drv) addTrack(w, drv.siteId, drv.port, sid, portIdx, false, portIdx < wireArgs.length - 1 && wireArgs.length > 1)
      })
    }
    if (hasPhysicalCodeRead) {
      const cAddr = Number(op.args[0]) % Math.max(1, codeCells.length)
      const cSite = codeSiteByAddr.get(cAddr)
      if (cSite !== undefined) {
        addTrack(`code[${cAddr}]`, cSite, 0, sid, dataInN, true, true)
      }
    }
    if (!isSink) {
      wireArgs.forEach((w, portIdx) => {
        driver.set(w, { siteId: sid, port: portIdx })
        wireCol.set(w, col)
      })
    } else {
      driver.delete(wireArgs[0])
      wireCol.set(wireArgs[0], col)
    }
  })

  // Output pads on rightmost column: primary `out` pads PLUS `keep` boundary pads for every remaining live wire!
  const outCol = Math.max(maxGateCol + colStep, opts.extraCodeRow ? 2 + codeCells.length * 2 : 8)
  const declaredOut = new Set(outputs)
  for (const w of wires) {
    const drv = driver.get(w)
    if (!drv) continue
    const r = rowOfWire.get(w)!
    const isPrimary = declaredOut.has(w)
    const sid = addSite({
      col: outCol, row: r, role: 'out', label: w,
      sub: isPrimary ? 'out' : 'keep',
      sealPath: [], wireNames: [w], isKeepPad: !isPrimary
    }, 1, 0)
    addTrack(w, drv.siteId, drv.port, sid, 0)
  }

  const maxRow = Math.max(6, ...sites.map(s => s.row)) + 2
  const cols = outCol + 2
  const rows = maxRow

  return new LatticeMachine(
    cols, rows, sites, tracks, codeCells, inputs, outputs, initBits,
    reversible, opts.targetLabel, opts.areaOverheadPerGate, settings
  )
}
