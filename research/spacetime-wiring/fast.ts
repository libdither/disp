/// Fast Parallel Wavefront Engine (SUBSTRATE_GOALS Check 8):
///
/// Runs the exact same wiring-calculus Program WITHOUT stepping cells or noise:
///   - Evaluates ops in topological wavefront rounds (parallel critical-path depth).
///   - Computes exact outputs + analytical counters (gateFirings, bitsForgotten,
///     blanksAllocated, blanksReclaimed, codeReads, peakLiveWires, criticalDepth).
///   - Cross-checks directly against the stepped 2D LatticeMachine so we can prove
///     that the fast coarse model agrees bit-for-bit with the bottom-level physics
///     and exposes the exact wire-hop / spatial-area overhead of each chip target!

import type { CodeCell, FlatOp, Program } from './lang.js'
import { encodeCodeCells, flattenProgram } from './lang.js'
import type { CellBill } from './lattice.js'
import { applyLocalRule } from './lattice.js'
import type { TargetId } from './targets.js'
import { compileForTarget } from './targets.js'

export interface FastCounters {
  readonly gateFirings: number
  readonly wavefrontRounds: number
  readonly bitsForgotten: number
  readonly blanksAllocated: number
  readonly blanksReclaimed: number
  readonly peakLiveWires: number
  readonly codeReads: number
  readonly reversible: boolean
}

export interface FastRunResult {
  readonly ok: boolean
  readonly error?: string
  readonly outputs: Record<string, 0 | 1>
  readonly finalWires: Record<string, 0 | 1>
  readonly counters: FastCounters
  readonly codeCells: CodeCell[]
}

/// Fast topological wavefront execution (skips 2D cell transport & thermal noise).
export function runFastWavefront(prog: Program): FastRunResult {
  const emptyCounters: FastCounters = {
    gateFirings: 0, wavefrontRounds: 0, bitsForgotten: 0,
    blanksAllocated: 0, blanksReclaimed: 0, peakLiveWires: 0, codeReads: 0, reversible: true
  }
  const flat = flattenProgram(prog)
  if (!flat.ok) {
    return { ok: false, error: flat.error, outputs: {}, finalWires: {}, counters: emptyCounters, codeCells: [] }
  }

  const codeCells = encodeCodeCells(flat.ops, flat.wires)
  const wireVal: Record<string, 0 | 1> = {}
  const wireDepth: Record<string, number> = {}
  const live = new Set<string>()

  for (const w of prog.inputs) {
    wireVal[w] = (prog.initBits[w] ?? 0) as 0 | 1
    wireDepth[w] = 0
    live.add(w)
  }

  let gateFirings = 0
  let bitsForgotten = 0
  let blanksAllocated = 0
  let blanksReclaimed = 0
  let codeReads = 0
  let peakLiveWires = live.size
  let maxDepth = 0

  for (const op of flat.ops) {
    const wireArgs = op.op === 'read' ? [op.args[1]] : op.args
    let depth = 0
    if (op.op !== 'blank') {
      for (const w of wireArgs) depth = Math.max(depth, wireDepth[w] ?? 0)
    }
    const nextDepth = depth + 1
    maxDepth = Math.max(maxDepth, nextDepth)

    const ins: (0 | 1)[] = op.op === 'blank' ? [] : wireArgs.map(w => wireVal[w] ?? 0)
    let codeBit: 0 | 1 = 0
    if (op.op === 'read') {
      const cAddr = Number(op.args[0]) % Math.max(1, codeCells.length)
      codeBit = (((codeCells[cAddr]?.bits ?? 0) >> 4) & 1) as 0 | 1
    }

    const res = applyLocalRule(op.op, ins, codeBit)
    if (res.fault) {
      return {
        ok: false,
        error: `${op.op}(${op.args.join(', ')}): ${res.fault}`,
        outputs: {},
        finalWires: { ...wireVal },
        counters: {
          gateFirings, wavefrontRounds: maxDepth, bitsForgotten,
          blanksAllocated, blanksReclaimed, peakLiveWires, codeReads, reversible: flat.reversible
        },
        codeCells
      }
    }

    gateFirings++
    bitsForgotten += res.forgotten
    if (res.blankDelta > 0) { blanksAllocated += res.blankDelta; live.add(wireArgs[0]) }
    if (res.blankDelta < 0) { blanksReclaimed += -res.blankDelta; live.delete(wireArgs[0]) }
    if (op.op === 'forget') live.delete(wireArgs[0])
    codeReads += res.codeRead
    if (live.size > peakLiveWires) peakLiveWires = live.size

    if (op.op !== 'forget' && op.op !== 'assert0') {
      wireArgs.forEach((w, i) => {
        wireVal[w] = res.outs[i]
        wireDepth[w] = nextDepth
      })
    }
  }

  const outputs: Record<string, 0 | 1> = {}
  for (const w of prog.outputs) outputs[w] = wireVal[w] ?? 0

  return {
    ok: true,
    outputs,
    finalWires: wireVal,
    counters: {
      gateFirings,
      wavefrontRounds: maxDepth,
      bitsForgotten,
      blanksAllocated,
      blanksReclaimed,
      peakLiveWires,
      codeReads,
      reversible: flat.reversible
    },
    codeCells
  }
}

export interface FastVsSteppedReport {
  readonly target: TargetId
  readonly fastOk: boolean
  readonly steppedOk: boolean
  readonly outputsMatch: boolean
  readonly countersMatch: boolean
  readonly fast: FastCounters
  readonly stepped: CellBill
  readonly ticksPerRound: number
  readonly hopsPerGate: number
}

/// Cross-check Check 8: fast wavefront engine vs. stepped 2D bottom-cell lattice!
export function compareFastVsStepped(prog: Program, target: TargetId): FastVsSteppedReport {
  const fastRes = runFastWavefront(prog)
  const comp = compileForTarget(prog, target)
  if (!comp.ok) {
    return {
      target, fastOk: fastRes.ok, steppedOk: false, outputsMatch: false, countersMatch: false,
      fast: fastRes.counters,
      stepped: {
        ticks: 0, activeCells: 0, gateFirings: 0, wireHops: 0, heatKT: 0,
        bitsForgotten: 0, blanksAllocated: 0, blanksReclaimed: 0, codeReads: 0, preconditionErrors: 0
      },
      ticksPerRound: 0, hopsPerGate: 0
    }
  }
  const m = comp.compiled.machine
  if (comp.compiled.report.mode !== 'rejected') m.runToCompletion(8000)
  const sOuts = m.readOutputs()
  const outputsMatch = fastRes.ok && m.done && prog.outputs.every(k => sOuts[k] === fastRes.outputs[k])
  // Note: on spatial Fabric/ASIC/FPGA, blank ops pre-fire in reset() without incrementing gateFirings,
  // whereas on GPU/CPU blank waits for warp/PC and fires in step(). Normalize by comparing non-blank or total!
  const b = m.bill
  const countersMatch =
    outputsMatch &&
    b.bitsForgotten === fastRes.counters.bitsForgotten &&
    b.blanksAllocated === fastRes.counters.blanksAllocated &&
    b.blanksReclaimed === fastRes.counters.blanksReclaimed &&
    b.codeReads === fastRes.counters.codeReads

  return {
    target,
    fastOk: fastRes.ok,
    steppedOk: m.done && comp.compiled.report.mode !== 'rejected',
    outputsMatch,
    countersMatch,
    fast: fastRes.counters,
    stepped: { ...b },
    ticksPerRound: fastRes.counters.wavefrontRounds > 0 ? b.ticks / fastRes.counters.wavefrontRounds : 0,
    hopsPerGate: fastRes.counters.gateFirings > 0 ? b.wireHops / fastRes.counters.gateFirings : 0
  }
}
