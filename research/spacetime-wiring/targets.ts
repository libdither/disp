/// Chip Architectures as Formal Restrictions of ONE Lattice + Cross-Level Compilers:
///
/// Hierarchy of restrictions (SUBSTRATE_GOALS Checks 3 & 4):
///   Universal Fabric  ⊃  FPGA (frozen config row + LUT area)
///                     ⊃  GPU  (FPGA + lockstep SIMT broadcast across parallel lanes)
///                     ⊃  ASIC (frozen circuit, zero code cells, minimal area)
///                     ⊃  CPU  (1 active sequential ALU + passive code memory + bus)
///
/// Cross-level simulation in BOTH directions:
///   - Restriction + Predication (FPGA -> GPU): homogeneous parallel ops pass GPU natively;
///     divergent parallel ops compile into predicated lockstep SIMT waves with explicit barriers.
///   - Sequential Time-Multiplexing (FPGA/GPU -> CPU): compiles ANY spatial program into
///     code-memory cells + sequential fetch-decode-execute over a physical bus through ONE ALU!
/// Every single cost is summed directly from the stepped bottom-level cells (Check 2).

import type { CodeCell, FlatOp, Program } from './lang.js'
import { encodeCodeCells, flattenProgram } from './lang.js'
import type { CellBill, CpuConfig, LatticeSettings, Site, WireTrack } from './lattice.js'
import { buildSpatialLattice, DEFAULT_SETTINGS, LatticeMachine } from './lattice.js'

export type TargetId = 'fabric' | 'asic' | 'fpga' | 'gpu' | 'cpu'

export interface TargetSpec {
  readonly id: TargetId
  readonly name: string
  readonly short: string
  readonly relation: string
  readonly description: string
}

export const TARGET_SPECS: Record<TargetId, TargetSpec> = {
  fabric: {
    id: 'fabric',
    name: 'Universal Fabric',
    short: 'Fabric',
    relation: 'Base substrate (unrestricted)',
    description: 'Full 2D cell grid with code cells at rest, arbitrary local parallelism, and any firing regime (clocked, async, Brownian).'
  },
  asic: {
    id: 'asic',
    name: 'Fixed ASIC',
    short: 'ASIC',
    relation: 'Fabric restricted: no code cells (0 runtime read/reconfig)',
    description: 'All gates etched statically; no code-cell row and minimal 1-cell/gate area. Lowest wire hops and heat.'
  },
  fpga: {
    id: 'fpga',
    name: 'FPGA (LUT Grid)',
    short: 'FPGA',
    relation: 'Fabric restricted: config cells frozen after load, 2× LUT area',
    description: 'Spatial routing over reconfigurable LUT switchboxes; supports arbitrary heterogeneous parallel gates.'
  },
  gpu: {
    id: 'gpu',
    name: 'SIMT GPU (Warp)',
    short: 'GPU',
    relation: 'FPGA restricted: parallel lanes must share 1 broadcast opcode',
    description: 'Homogeneous parallel blocks run natively in lockstep. Divergent FPGA ops compile via wave-predication (masking & serializing mismatched ops).'
  },
  cpu: {
    id: 'cpu',
    name: 'Sequential CPU',
    short: 'CPU',
    relation: 'Fabric restricted: 1 sequential ALU + code memory + shared bus',
    description: 'Simulates any spatial FPGA/GPU program sequentially: PC token fetches each code cell from Row 0 over the bus into one single ALU pipeline.'
  }
}

export interface RestrictionReport {
  readonly target: TargetId
  readonly nativeOk: boolean
  readonly mode: 'native' | 'restriction-predicated' | 'sequential-emulated' | 'rejected'
  readonly violations: string[]
  readonly notes: string[]
}

export interface CompiledTarget {
  readonly target: TargetId
  readonly machine: LatticeMachine
  readonly report: RestrictionReport
  readonly compiledOps: FlatOp[]
}

// ── Formal Refuter Checks for Each Restriction (Check 4) ──

export function checkRestriction(ops: FlatOp[], target: TargetId): RestrictionReport {
  const violations: string[] = []
  const notes: string[] = []

  if (target === 'fabric') {
    notes.push('Base substrate: every valid calculus program runs natively.')
    return { target, nativeOk: true, mode: 'native', violations, notes }
  }

  if (target === 'asic') {
    for (const o of ops) {
      if (o.op === 'read') violations.push(`ASIC forbids runtime code read: read(${o.args.join(' -> ')})`)
    }
    if (violations.length === 0) notes.push('Zero runtime code reads: compiles cleanly to etched ASIC silicon (1 cell/gate).')
    return { target, nativeOk: violations.length === 0, mode: violations.length === 0 ? 'native' : 'rejected', violations, notes }
  }

  if (target === 'fpga') {
    notes.push('Spatial LUT layout with frozen Row-0 config cells (2× LUT area overhead).')
    return { target, nativeOk: true, mode: 'native', violations, notes }
  }

  if (target === 'gpu') {
    // Group ops by parGroup (>0) and check SIMT lockstep uniformity!
    const groups = new Map<number, FlatOp[]>()
    for (const o of ops) {
      if (o.parGroup > 0) {
        if (!groups.has(o.parGroup)) groups.set(o.parGroup, [])
        groups.get(o.parGroup)!.push(o)
      }
    }
    for (const [pg, list] of groups) {
      const distinctOps = new Set(list.map(x => x.op))
      if (distinctOps.size > 1) {
        violations.push(`SIMT divergence in parallel group #${pg}: {${[...distinctOps].join(' | ')}} cannot broadcast 1 opcode`)
      }
    }
    if (violations.length === 0) {
      notes.push('All parallel blocks are lane-uniform: satisfies GPU lockstep restriction natively!')
      return { target, nativeOk: true, mode: 'native', violations, notes }
    }
    notes.push(`Compiled FPGA → GPU via SIMT predication: split ${violations.length} divergent parallel group(s) into sequential broadcast waves.`)
    return { target, nativeOk: false, mode: 'restriction-predicated', violations, notes }
  }

  // CPU: always sequential-emulated unless program is already 0-parallel single-op chain
  const hasPar = ops.some(o => o.parGroup > 0)
  if (hasPar) {
    violations.push('Program has parallel `|` blocks; CPU has 1 sequential ALU and must time-multiplex them.')
  }
  notes.push(`Compiled ${hasPar ? 'FPGA/GPU' : 'program'} → CPU: ${ops.length} code cells in Row-0 ROM, fetched sequentially by PC token over physical bus.`)
  return { target, nativeOk: !hasPar, mode: 'sequential-emulated', violations, notes }
}

// ── Compiler 1: FPGA -> GPU (SIMT Lockstep Wave Predication on the 2D Grid!) ──

function compileFpgaToGpuLattice(
  ops: FlatOp[],
  wires: string[],
  codeCells: CodeCell[],
  inputs: string[],
  outputs: string[],
  initBits: Record<string, 0 | 1>,
  reversible: boolean,
  settings: LatticeSettings
): { machine: LatticeMachine; compiledOps: FlatOp[] } {
  // Architecture on the 2D grid:
  //   Row 0 : Warp opcode broadcast cells (`warp:<op>` native or `mask:<op>` predicated) + code ROM for `read`
  //   Row 1 : Real physical Warp Barrier chain (`WARP` -> `bcast` -> lanes -> `join` -> `bcast` -> ... -> `WARP_END`)
  //           so divergent FPGA ops split into predicated waves PHYSICALLY serialize even under `async` firing!
  //   Row 3+: Parallel SIMT data lanes (rowStep = 2)
  const sites: Site[] = []
  const tracks: WireTrack[] = []
  const rowOfWire = new Map<string, number>()
  wires.forEach((w, i) => rowOfWire.set(w, 3 + i * 2))

  const addSite = (
    s: Omit<Site, 'id' | 'dataInCount' | 'dataOutCount' | 'inReady' | 'inVal' | 'outReady' | 'outVal' | 'fired' | 'revFired' | 'faulted' | 'heatGlow' | 'lastFireTick'>,
    inN: number, outN: number, dataInCount = inN, dataOutCount = outN
  ): number => {
    const id = sites.length
    sites.push({
      ...s, id, dataInCount, dataOutCount,
      inReady: new Array(inN).fill(false), inVal: new Array(inN).fill(0),
      outReady: new Array(outN).fill(false), outVal: new Array(outN).fill(0),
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

  // Group ops into lockstep SIMT waves: ops in same parGroup with SAME OpTag fire in 1 wave;
  // ops in same parGroup with DIFFERENT OpTags split into consecutive predicated waves!
  const waves: { opTag: string; ops: FlatOp[]; predicated: boolean }[] = []
  let i = 0
  while (i < ops.length) {
    const pg = ops[i].parGroup
    if (pg === 0) {
      waves.push({ opTag: ops[i].op, ops: [ops[i]], predicated: false })
      i++
    } else {
      const bucket: FlatOp[] = []
      while (i < ops.length && ops[i].parGroup === pg) { bucket.push(ops[i]); i++ }
      const byTag = new Map<string, FlatOp[]>()
      for (const b of bucket) {
        if (!byTag.has(b.op)) byTag.set(b.op, [])
        byTag.get(b.op)!.push(b)
      }
      const divergent = byTag.size > 1
      for (const [tag, list] of byTag) {
        waves.push({ opTag: tag, ops: list, predicated: divergent })
      }
    }
  }

  // Row-0 code cells for any `read(idx -> out)` reflection ops
  const hasReads = ops.some(o => o.op === 'read')
  const codeSiteByAddr = new Map<number, number>()
  if (hasReads) {
    codeCells.forEach((cc, idx) => {
      const cSid = addSite({
        col: 2 + idx * 2, row: 0, role: 'code', label: `c${idx}:${cc.op.slice(0, 3)}`,
        sub: `0x${cc.bits.toString(16).padStart(2, '0')}`, sealPath: [], wireNames: [],
        codeBit: ((cc.bits >> 4) & 1) as 0 | 1
      }, 0, 1)
      codeSiteByAddr.set(idx, cSid)
    })
  }

  const driver = new Map<string, { siteId: number; port: number }>()
  for (const w of inputs) {
    const sid = addSite({ col: 1, row: rowOfWire.get(w)!, role: 'in', label: w, sealPath: [], wireNames: [w] }, 0, 1)
    driver.set(w, { siteId: sid, port: 0 })
  }

  // Physical WARP scheduler token pad at (1, 1)
  let prevSyncSite = addSite({ col: 1, row: 1, role: 'in', label: 'WARP', sub: 'ctrl', sealPath: [], wireNames: ['WARP'] }, 0, 1)
  let prevSyncPort = 0

  const colStep = 4
  let curCol = 4
  const compiledOps: FlatOp[] = []

  waves.forEach((wave, wIdx) => {
    // Row 0 warp broadcast opcode cell (skip if occupied by code ROM cell)
    if (!hasReads) {
      addSite({
        col: curCol, row: 0, role: 'code',
        label: wave.predicated ? `mask:${wave.opTag}` : `warp:${wave.opTag}`,
        sub: wave.predicated ? 'predicated' : 'SIMT',
        sealPath: [], wireNames: [], codeBit: 1
      }, 0, 0)
    }

    // Native homogeneous SIMT waves pipeline straight along Row 1 (no round-trip barrier stall!).
    // Divergent predicated waves MUST wait at a physical barrier `join` before issuing the next masked wave!
    const bcastOutN = wave.predicated ? wave.ops.length : wave.ops.length + 1
    const bcastSid = addSite({
      col: curCol, row: 1, role: 'sync',
      label: wave.predicated ? `M${wIdx}` : `W${wIdx}`,
      sub: wave.predicated ? 'mask' : 'bcast',
      sealPath: [], wireNames: []
    }, 1, bcastOutN, 0, 0)
    addTrack(`warp_bar_${wIdx}`, prevSyncSite, prevSyncPort, bcastSid, 0, false, true)

    let joinSid = -1
    if (wave.predicated) {
      joinSid = addSite({
        col: curCol + 2, row: 1, role: 'sync',
        label: `J${wIdx}`, sub: 'barrier',
        sealPath: [], wireNames: []
      }, wave.ops.length, 1, 0, 0)
    }

    const usedRow = new Set<number>()
    wave.ops.forEach((op, laneIdx) => {
      compiledOps.push({ ...op, predicate: wave.predicated ? `mask_${wIdx}` : undefined })
      const wireArgs = op.op === 'read' ? [op.args[1]] : op.args
      const targetWire = wireArgs[wireArgs.length - 1]
      let row = rowOfWire.get(targetWire) ?? 3
      while (usedRow.has(row)) row++
      usedRow.add(row)

      const isForget = op.op === 'forget'
      const isBlank = op.op === 'blank'
      const isSink = isForget || op.op === 'assert0'
      const dataInN = isBlank ? 0 : wireArgs.length
      const dataOutN = isSink ? 0 : wireArgs.length
      const hasPhysRead = op.op === 'read' && hasReads
      const totalInN = dataInN + 1 + (hasPhysRead ? 1 : 0)
      const totalOutN = wave.predicated ? dataOutN + 1 : dataOutN

      let codeBit: 0 | 1 = 0
      if (op.op === 'read') {
        const cAddr = Number(op.args[0]) % Math.max(1, codeCells.length)
        codeBit = (((codeCells[cAddr]?.bits ?? 0) >> 4) & 1) as 0 | 1
      }

      const sid = addSite({
        col: curCol, row,
        role: isForget ? 'forget' : 'gate',
        label: wave.predicated ? `${op.op}[m]` : op.op,
        sub: `warp${wIdx}`,
        op: op.op, opIdx: compiledOps.length - 1,
        sealPath: op.sealPath, wireNames: wireArgs, codeBit,
        codeFetchPort: hasPhysRead ? dataInN + 1 : undefined
      }, totalInN, totalOutN, dataInN, dataOutN)

      if (!isBlank) {
        wireArgs.forEach((w, pIdx) => {
          const drv = driver.get(w)
          if (drv) addTrack(w, drv.siteId, drv.port, sid, pIdx, false, pIdx < wireArgs.length - 1 && wireArgs.length > 1)
        })
      }
      addTrack(`wgo_${wIdx}_${laneIdx}`, bcastSid, laneIdx, sid, dataInN, false, true)
      if (wave.predicated) {
        addTrack(`wdn_${wIdx}_${laneIdx}`, sid, dataOutN, joinSid, laneIdx, false, true)
      }

      if (hasPhysRead) {
        const cAddr = Number(op.args[0]) % Math.max(1, codeCells.length)
        const cSite = codeSiteByAddr.get(cAddr)
        if (cSite !== undefined) addTrack(`code[${cAddr}]`, cSite, 0, sid, dataInN + 1, true, true)
      }

      if (!isSink) {
        wireArgs.forEach((w, pIdx) => driver.set(w, { siteId: sid, port: pIdx }))
      } else {
        driver.delete(wireArgs[0])
      }
    })

    if (wave.predicated) {
      prevSyncSite = joinSid
      prevSyncPort = 0
      curCol += colStep + 1
    } else {
      prevSyncSite = bcastSid
      prevSyncPort = wave.ops.length
      curCol += colStep
    }
  })

  const outCol = Math.max(curCol, hasReads ? 2 + codeCells.length * 2 + 2 : 8)
  const declaredOut = new Set(outputs)
  for (const w of wires) {
    const drv = driver.get(w)
    if (!drv) continue
    const isPrimary = declaredOut.has(w)
    const sid = addSite({
      col: outCol, row: rowOfWire.get(w)!, role: 'out', label: w,
      sub: isPrimary ? 'out' : 'keep',
      sealPath: [], wireNames: [w], isKeepPad: !isPrimary
    }, 1, 0)
    addTrack(w, drv.siteId, drv.port, sid, 0)
  }
  const warpEnd = addSite({ col: outCol, row: 1, role: 'out', label: 'DONE', sub: 'warp', sealPath: [], wireNames: ['DONE'], isKeepPad: true }, 1, 0)
  addTrack('warp_end', prevSyncSite, prevSyncPort, warpEnd, 0, false, true)

  const maxRow = Math.max(7, ...sites.map(s => s.row)) + 2
  const machine = new LatticeMachine(
    outCol + 2, maxRow, sites, tracks, codeCells, inputs, outputs, initBits,
    reversible, 'GPU (SIMT Warp)', 2, settings
  )
  return { machine, compiledOps }
}

// ── Compiler 2: FPGA/GPU -> CPU (True Single-ALU Stored-Program Machine on the 2D Grid!) ──

function compileToCpuLattice(
  ops: FlatOp[],
  wires: string[],
  codeCells: CodeCell[],
  inputs: string[],
  outputs: string[],
  initBits: Record<string, 0 | 1>,
  reversible: boolean,
  settings: LatticeSettings
): { machine: LatticeMachine; compiledOps: FlatOp[] } {
  // Compact physical stored-program architecture on the 2D grid:
  //   Row 0    : Passive Code Memory ROM (M[0]..M[K-1] sitting at rest, 1 cell/op)
  //   Row 1-2  : Instruction Fetch Bus (IBus)
  //   Row 3    : PC register  <-->  ONE SINGLE reusable physical ALU  -->  Forget Vent
  //   Row 4-5  : Shared Data Read/Writeback Bus (DBus)
  //   Row 6    : Register File (R[w], one stateful cell per wire!)
  const sites: Site[] = []
  const addSite = (
    s: Omit<Site, 'id' | 'dataInCount' | 'dataOutCount' | 'inReady' | 'inVal' | 'outReady' | 'outVal' | 'fired' | 'revFired' | 'faulted' | 'heatGlow' | 'lastFireTick'>,
    inN: number, outN: number
  ): number => {
    const id = sites.length
    sites.push({
      ...s, id, dataInCount: inN, dataOutCount: outN,
      inReady: new Array(inN).fill(false), inVal: new Array(inN).fill(0),
      outReady: new Array(outN).fill(false), outVal: new Array(outN).fill(0),
      fired: false, revFired: false, faulted: false, heatGlow: 0, lastFireTick: -1
    })
    return id
  }

  const romCols = Math.max(6, ops.length + 2)
  const regCols = Math.max(6, wires.length * 2 + 2)
  const cols = Math.max(12, romCols + 2, regCols + 2)
  const rows = 8
  const aluCol = Math.max(4, Math.min(cols - 5, Math.floor(cols / 2)))

  // Row 0: Dense passive Code Memory ROM cells M[0]..M[K-1]
  const codeSiteIds: number[] = []
  ops.forEach((op, idx) => {
    const cc = codeCells[idx]
    const sid = addSite({
      col: 2 + idx, row: 0, role: 'code',
      label: `M${idx}`, sub: op.op,
      sealPath: [], wireNames: [],
      codeBit: (((cc?.bits ?? 0) >> 4) & 1) as 0 | 1
    }, 0, 1)
    codeSiteIds.push(sid)
  })

  // Row 3: PC register, ONE SINGLE reusable ALU, and Forget Heat Vent
  const pcSiteId = addSite({
    col: aluCol - 3, row: 3, role: 'in', label: 'PC', sub: 'pc=0',
    sealPath: [], wireNames: ['PC']
  }, 1, 1)
  const aluSiteId = addSite({
    col: aluCol, row: 3, role: 'alu', label: 'ALU', sub: 'idle',
    sealPath: [], wireNames: []
  }, 4, 4)
  const forgetSiteId = addSite({
    col: aluCol + 3, row: 3, role: 'forget', label: 'VENT', sub: 'forget',
    sealPath: [], wireNames: []
  }, 1, 0)

  // Row 6: Register File cells (one per wire!)
  const regSiteByWire: Record<string, number> = {}
  const outSet = new Set(outputs)
  wires.forEach((w, idx) => {
    const sid = addSite({
      col: 2 + idx * 2, row: 6, role: 'reg', label: w,
      sub: outSet.has(w) ? 'out' : 'reg',
      sealPath: [], wireNames: [w]
    }, 1, 1)
    regSiteByWire[w] = sid
  })

  // Shared Instruction/Data bus backbone cells (counted honestly in activeCells!)
  const busCells: [number, number][] = []
  const maxRomCol = Math.max(aluCol, 2 + Math.max(0, ops.length - 1))
  for (let c = 2; c <= maxRomCol; c++) busCells.push([c, 1])
  busCells.push([aluCol, 2])
  const maxRegCol = Math.max(aluCol, 2 + Math.max(0, wires.length - 1) * 2)
  for (let c = 2; c <= maxRegCol; c++) busCells.push([c, 4])
  busCells.push([aluCol, 5])
  for (let c = aluCol - 2; c <= aluCol + 2; c++) if (c !== aluCol) busCells.push([c, 3])

  const cpuCfg: CpuConfig = {
    ops, codeSiteIds, regSiteByWire, aluSiteId, pcSiteId, forgetSiteId, busCells
  }

  const machine = new LatticeMachine(
    cols, rows, sites, [], codeCells, inputs, outputs, initBits,
    reversible, 'CPU (1-ALU Stored-Program)', 1, settings, cpuCfg
  )
  return { machine, compiledOps: ops }
}

// ── Unified Target Compiler Entrypoint ──

export function compileForTarget(
  prog: Program,
  target: TargetId,
  settings: LatticeSettings = DEFAULT_SETTINGS
): { ok: true; compiled: CompiledTarget } | { ok: false; error: string } {
  const flat = flattenProgram(prog)
  if (!flat.ok) return { ok: false, error: flat.error ?? 'flatten error' }
  const codeCells = encodeCodeCells(flat.ops, flat.wires)
  const report = checkRestriction(flat.ops, target)

  if (target === 'gpu') {
    const { machine, compiledOps } = compileFpgaToGpuLattice(
      flat.ops, flat.wires, codeCells, prog.inputs, prog.outputs, prog.initBits, flat.reversible, settings
    )
    return { ok: true, compiled: { target, machine, report, compiledOps } }
  }

  if (target === 'cpu') {
    const { machine, compiledOps } = compileToCpuLattice(
      flat.ops, flat.wires, codeCells, prog.inputs, prog.outputs, prog.initBits, flat.reversible, settings
    )
    return { ok: true, compiled: { target, machine, report, compiledOps } }
  }

  const opts = target === 'asic'
    ? { extraCodeRow: false, areaOverheadPerGate: 1, targetLabel: 'Fixed ASIC' }
    : target === 'fpga'
      ? { extraCodeRow: true, areaOverheadPerGate: 2, targetLabel: 'FPGA (LUT Grid)' }
      : { extraCodeRow: true, areaOverheadPerGate: 1, targetLabel: 'Universal Fabric' }

  const machine = buildSpatialLattice(
    flat.ops, flat.wires, codeCells, prog.inputs, prog.outputs, prog.initBits, flat.reversible, opts, settings
  )
  return { ok: true, compiled: { target, machine, report, compiledOps: flat.ops } }
}

// ── Cross-Level Simulation & Exchange-Rate Matrix (Check 3 & Check 7!) ──

export interface MatrixRow {
  readonly target: TargetId
  readonly name: string
  readonly mode: RestrictionReport['mode']
  readonly done: boolean
  readonly brokenWires: number
  readonly outputsMatch: boolean
  readonly outputsStr: string
  readonly bill: CellBill
  readonly tickRatio: number
  readonly cellRatio: number
  readonly heatRatio: number
  readonly violations: string[]
}

export interface CrossLevelMatrix {
  readonly rows: MatrixRow[]
  readonly asyncMatchesClocked: boolean
  readonly allTargetsAgree: boolean
  readonly referenceOutputs: Record<string, 0 | 1 | null>
}

export function runCrossLevelMatrix(prog: Program, baseSettings: LatticeSettings = DEFAULT_SETTINGS): CrossLevelMatrix {
  const cleanSettings: LatticeSettings = { ...baseSettings, regime: 'clocked', noiseRate: 0 }
  const targets: TargetId[] = ['asic', 'fabric', 'fpga', 'gpu', 'cpu']
  const raw: { target: TargetId; compiled: CompiledTarget; outs: Record<string, 0 | 1 | null> }[] = []

  for (const t of targets) {
    const res = compileForTarget(prog, t, cleanSettings)
    if (!res.ok) continue
    if (res.compiled.report.mode !== 'rejected') {
      res.compiled.machine.runToCompletion(8000)
    }
    raw.push({ target: t, compiled: res.compiled, outs: res.compiled.machine.readOutputs() })
  }

  const ref = raw.find(r => r.target === 'fabric') ?? raw[0]
  const refOuts = ref?.outs ?? {}
  const refBill = ref?.compiled.machine.bill

  const formatOuts = (o: Record<string, 0 | 1 | null>) =>
    prog.outputs.map(k => `${k}=${o[k] ?? '?'}`).join(' ')

  const outsEq = (a: Record<string, 0 | 1 | null>, b: Record<string, 0 | 1 | null>) =>
    prog.outputs.every(k => a[k] === b[k] && a[k] !== null)

  // Check 7: run Fabric in random async firing order and verify exact same outputs!
  let asyncMatchesClocked = true
  const asyncRes = compileForTarget(prog, 'fabric', { ...cleanSettings, regime: 'async', seed: 99 })
  if (asyncRes.ok) {
    asyncRes.compiled.machine.runToCompletion(16000)
    asyncMatchesClocked = asyncRes.compiled.machine.done && outsEq(asyncRes.compiled.machine.readOutputs(), refOuts)
  }

  const rows: MatrixRow[] = raw.map(({ target, compiled, outs }) => {
    const b = compiled.machine.bill
    const rejected = compiled.report.mode === 'rejected'
    const match = rejected ? false : outsEq(outs, refOuts)
    return {
      target,
      name: TARGET_SPECS[target].short,
      mode: compiled.report.mode,
      done: compiled.machine.done,
      brokenWires: compiled.machine.brokenWires,
      outputsMatch: match,
      outputsStr: rejected ? 'rejected' : formatOuts(outs),
      bill: { ...b },
      tickRatio: refBill && refBill.ticks > 0 && !rejected ? b.ticks / refBill.ticks : 0,
      cellRatio: refBill && refBill.activeCells > 0 && !rejected ? b.activeCells / refBill.activeCells : 0,
      heatRatio: refBill && refBill.heatKT > 0 && !rejected ? b.heatKT / refBill.heatKT : 0,
      violations: compiled.report.violations
    }
  })

  const allTargetsAgree = rows.every(r => r.mode === 'rejected' || (r.done && r.brokenWires === 0 && r.outputsMatch))
  return { rows, asyncMatchesClocked, allTargetsAgree, referenceOutputs: refOuts }
}
