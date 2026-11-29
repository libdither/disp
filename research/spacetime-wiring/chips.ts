/// Every chip architecture as a formal type/staging/resource restriction over the
/// Spacetime Wiring Calculus.

import type { Box } from './calculus.js'
import { analyzeReversibility, boxBoundary } from './calculus.js'

export type ChipId = 'fabric' | 'asic' | 'fpga' | 'cpu' | 'gpu' | 'reversible' | 'qec'

export interface ChipProfile {
  readonly id: ChipId
  readonly name: string
  readonly short: string
  readonly summary: string
  readonly reconfigMultiplier: number  // relative energy per config edit (1 = local wave, 20000 = off-chip FPGA)
  readonly wireCostMultiplier: number  // bus/mesh penalty
  readonly allowDynamicRun: boolean
  readonly allowLoopRun: boolean       // runtime reconfig inside inner loop
  readonly allowDrop: boolean
  readonly requireLinearData: boolean
  readonly maxActiveRunSockets: number // 1 for CPU, Infinity for fabric
  readonly lockstepParallel: boolean   // GPU SIMT broadcast restriction
}

export const CHIP_PROFILES: Record<ChipId, ChipProfile> = {
  fabric: {
    id: 'fabric',
    name: 'Self-Reconfiguring Fabric',
    short: 'Fabric',
    summary: 'Unrestricted local spacetime fabric: every tile may hold a cls config loop, self-test faulty cells, and rewrite neighbors locally.',
    reconfigMultiplier: 1,
    wireCostMultiplier: 1,
    allowDynamicRun: true,
    allowLoopRun: true,
    allowDrop: true,
    requireLinearData: false,
    maxActiveRunSockets: Infinity,
    lockstepParallel: false
  },
  asic: {
    id: 'asic',
    name: 'Fixed ASIC',
    short: 'ASIC',
    summary: 'All config wires must be static (sta). Zero runtime reconfiguration; every run socket collapses into fixed etched silicon.',
    reconfigMultiplier: Infinity,
    wireCostMultiplier: 0.7,
    allowDynamicRun: false,
    allowLoopRun: false,
    allowDrop: true,
    requireLinearData: false,
    maxActiveRunSockets: 0,
    lockstepParallel: false
  },
  fpga: {
    id: 'fpga',
    name: 'FPGA',
    short: 'FPGA',
    summary: 'Inner execution loops are frozen; reconfiguration is permitted only at the outer stage via a high-energy off-chip bitstream (~20,000× local wave).',
    reconfigMultiplier: 400, // scaled for readable fJ/pJ display while keeping huge amortization cliff
    wireCostMultiplier: 2.2,
    allowDynamicRun: true,
    allowLoopRun: false,
    allowDrop: true,
    requireLinearData: false,
    maxActiveRunSockets: Infinity,
    lockstepParallel: false
  },
  cpu: {
    id: 'cpu',
    name: 'Sequential CPU',
    short: 'CPU',
    summary: 'At most 1 active run socket (ALU/core) fetching instructions over a shared bus from passive looped memory.',
    reconfigMultiplier: 2.5,
    wireCostMultiplier: 3.5,
    allowDynamicRun: true,
    allowLoopRun: true,
    allowDrop: true,
    requireLinearData: false,
    maxActiveRunSockets: 1,
    lockstepParallel: false
  },
  gpu: {
    id: 'gpu',
    name: 'SIMT GPU',
    short: 'GPU',
    summary: 'Parallel run lanes must execute lockstep under one shared broadcast code wire; divergent parallel ops serialize.',
    reconfigMultiplier: 1.5,
    wireCostMultiplier: 1.8,
    allowDynamicRun: true,
    allowLoopRun: true,
    allowDrop: true,
    requireLinearData: false,
    maxActiveRunSockets: Infinity,
    lockstepParallel: true
  },
  reversible: {
    id: 'reversible',
    name: 'Reversible / Adiabatic',
    short: 'Reversible',
    summary: 'Forbids drop/erasure inside compute regions so every step has a physical inverse (†) and adiabatic energy recovery applies.',
    reconfigMultiplier: 1.2,
    wireCostMultiplier: 1.1,
    allowDynamicRun: true,
    allowLoopRun: true,
    allowDrop: false,
    requireLinearData: false,
    maxActiveRunSockets: Infinity,
    lockstepParallel: false
  },
  qec: {
    id: 'qec',
    name: 'Quantum (Fault-Tolerant QEC)',
    short: 'Quantum QEC',
    summary: 'Data wires must be strictly linear (lin, no cloning); init/drop permitted only inside classical-steered syndrome extraction.',
    reconfigMultiplier: 5,
    wireCostMultiplier: 2.0,
    allowDynamicRun: true,
    allowLoopRun: true,
    allowDrop: true,
    requireLinearData: true,
    maxActiveRunSockets: Infinity,
    lockstepParallel: false
  }
}

export interface ChipViolation {
  readonly boxId: string
  readonly rule: string
  readonly detail: string
}

export interface ChipCheckResult {
  readonly chip: ChipProfile
  readonly ok: boolean
  readonly violations: ChipViolation[]
  readonly activeSockets: number
  readonly dropCount: number
}

/// Formally checks whether a diagram satisfies a target chip's type restrictions.
export function checkChipRestriction(box: Box, chipId: ChipId): ChipCheckResult {
  const chip = CHIP_PROFILES[chipId]
  const violations: ChipViolation[] = []
  let activeSockets = 0
  let dropCount = 0

  const walk = (n: Box, inLoop: boolean): void => {
    switch (n.tag) {
      case 'run': {
        if (n.configKind === 'cls') {
          activeSockets++
          if (!chip.allowDynamicRun) {
            violations.push({ boxId: n.id, rule: 'static-only', detail: `${chip.short} forbids dynamic run socket '${n.label}' (must freeze to sta)` })
          }
          if (inLoop && !chip.allowLoopRun) {
            violations.push({ boxId: n.id, rule: 'no-inner-reconfig', detail: `${chip.short} forbids runtime reconfiguration inside loop at '${n.label}'` })
          }
        }
        break
      }
      case 'drop': {
        dropCount++
        if (!chip.allowDrop) {
          violations.push({ boxId: n.id, rule: 'no-drop', detail: `${chip.short} forbids irreversible drop '${n.wire.name}'` })
        }
        break
      }
      case 'prim': {
        if (!chip.allowDrop && !n.reversible) {
          violations.push({ boxId: n.id, rule: 'reversible-only', detail: `${chip.short} forbids irreversible gate ${n.op} ('${n.label}')` })
        }
        if (chip.requireLinearData) {
          if (n.op === 'DUP' && n.ins.some(w => w.kind === 'lin' || w.carrier.tag === 'qubit')) {
            violations.push({ boxId: n.id, rule: 'no-cloning', detail: `${chip.short} forbids cloning linear/qubit wire in DUP ('${n.label}')` })
          }
          const isClassicalControl = n.op === 'Q_SYNDROME' || n.op === 'Q_FIX' || (n.op === 'DUP' && n.ins.every(w => w.kind === 'cls'))
          if (!isClassicalControl) {
            for (const w of n.ins) {
              if (w.carrier.tag !== 'code' && w.kind !== 'lin') {
                violations.push({ boxId: n.id, rule: 'linear-data', detail: `${chip.short} requires lin carrier on '${w.name}' (got ${w.kind})` })
                break
              }
            }
          }
        }
        break
      }
      case 'seq':
        walk(n.a, inLoop); walk(n.b, inLoop); break
      case 'par': {
        walk(n.a, inLoop); walk(n.b, inLoop)
        if (chip.lockstepParallel) {
          // Flag heterogeneous parallel primitives (warp divergence)
          const opsA = collectPrimOps(n.a), opsB = collectPrimOps(n.b)
          if (opsA.size > 0 && opsB.size > 0 && !setsEqual(opsA, opsB)) {
            violations.push({
              boxId: n.id,
              rule: 'simt-lockstep',
              detail: `${chip.short} flags divergent parallel ops {${[...opsA].join(',')}} ⊗ {${[...opsB].join(',')}}`
            })
          }
        }
        break
      }
      case 'loop':
        walk(n.body, true); break
      case 'seal':
        walk(n.fine, inLoop); break
      case 'quote':
        if (!chip.allowDynamicRun && n.kind === 'cls') {
          violations.push({ boxId: n.id, rule: 'static-code', detail: `${chip.short} requires sta quote instead of cls` })
        }
        break
      case 'init':
        if (!chip.allowDrop) {
          violations.push({ boxId: n.id, rule: 'no-unmatched-init', detail: `${chip.short} forbids unmatched init '${n.wire.name}'` })
        }
        break
      case 'route':
        break
    }
  }

  walk(box, false)

  if (activeSockets > chip.maxActiveRunSockets) {
    violations.push({
      boxId: box.id,
      rule: 'socket-limit',
      detail: `${chip.short} permits at most ${chip.maxActiveRunSockets} active run socket (found ${activeSockets})`
    })
  }

  if (chip.id === 'reversible') {
    const rev = analyzeReversibility(box)
    if (!rev.reversible && violations.length === 0) {
      violations.push({ boxId: box.id, rule: 'reversible-only', detail: rev.irreversibleNodes[0].reason })
    }
  }

  // Silence unused import warning if needed
  void boxBoundary
  return { chip, ok: violations.length === 0, violations, activeSockets, dropCount }
}

function collectPrimOps(b: Box): Set<string> {
  const s = new Set<string>()
  const walk = (n: Box): void => {
    if (n.tag === 'prim') s.add(n.op)
    else if (n.tag === 'seq' || n.tag === 'par') { walk(n.a); walk(n.b) }
    else if (n.tag === 'loop') walk(n.body)
    else if (n.tag === 'seal') walk(n.fine)
  }
  walk(b)
  return s
}

function setsEqual(a: Set<string>, b: Set<string>): boolean {
  if (a.size !== b.size) return false
  for (const x of a) if (!b.has(x)) return false
  return true
}
