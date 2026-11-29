/// Physical cost, energy, heat (Landauer + switching + adiabatic recovery), wire transport,
/// subthreshold fault rate (Pelgrom mismatch), and QEC/restoration error-contraction models.
/// Anchored to Horowitz (45 nm, ~0.1 pJ/32b-add, ~0.16 fJ/bit/hop) and Signal Fabric's EKV model.

import type { Box, CostInterval, CostVec, PrimOp } from './calculus.js'
import { codeDiff } from './calculus.js'

export interface PhysicsParams {
  vdd: number           // supply voltage (0.25 .. 1.0 V)
  adiabatic: boolean    // adiabatic energy recovery on reversible (drop-free) ops
  rampNs: number        // adiabatic power-clock ramp duration (ns)
  physNoise: number     // per-minimal-gate transient flip / Pauli error probability p
  thickness: number     // parallel minimal lanes / code distance N (1, 3, 5, 7)
  temperatureK: number  // ambient temperature (default 300 K)
}

export const DEFAULT_PHYSICS: PhysicsParams = {
  vdd: 0.45,
  adiabatic: false,
  rampNs: 2.0,
  physNoise: 0.03,
  thickness: 3,
  temperatureK: 300
}

// Physical constants
const K_B = 1.380649e-23
export function landauerFJ(tempK = 300): number {
  return K_B * tempK * Math.LN2 * 1e15 // ~2.87e-6 fJ at 300 K
}

// Approximate complementary error function tail Q(z) = 0.5 * erfc(z / sqrt(2))
export function qTail(z: number): number {
  if (z <= 0) return 0.5
  const x = z / Math.SQRT2
  // Abramowitz & Stegun 7.1.26
  const t = 1 / (1 + 0.3275911 * x)
  const erfc = t * (0.254829592 + t * (-0.284496736 + t * (1.421413741 + t * (-1.453152027 + t * 1.061405429)))) * Math.exp(-x * x)
  return 0.5 * erfc
}

/// Static cell fault probability from transistor threshold mismatch at supply `vdd` (Pelgrom law).
export function cellFaultProb(vdd: number): number {
  const margin = Math.max(0.01, vdd / 2 - 0.065)
  const sigma = 0.025 // 25 mV at 1 fF cell
  return Math.min(0.4, 2 * qTail(margin / sigma))
}

/// Gate delay (ns) vs supply voltage: exponential subthreshold below 0.35 V, ~1/V above.
export function gateDelayNs(vdd: number): number {
  const vth = 0.35
  if (vdd >= vth) return 0.035 / Math.pow(vdd - 0.12, 1.3)
  return 0.035 / Math.pow(vth - 0.12, 1.3) * Math.exp((vth - vdd) / 0.036)
}

/// Switching energy of one minimal gate (fJ): C * V^2 (C = 1 fF -> 1 fJ at 1 V).
export function gateSwitchFJ(vdd: number): number {
  return 1.0 * vdd * vdd
}

/// Wire hop energy per bit per cell hop (fJ): 0.5 fF/hop * V^2.
export function wireHopFJ(vdd: number): number {
  return 0.5 * vdd * vdd
}

/// Logical error rate after majority / surface-code coupling of N parallel minimal noisy lanes.
export function thickErrorRate(p: number, n: number): number {
  if (p <= 0) return 0
  if (p >= 0.5) return 0.5
  const k = Math.floor(n / 2) + 1
  // Binomial tail: sum_{j=k}^n C(n,j) p^j (1-p)^(n-j)
  let sum = 0
  for (let j = k; j <= n; j++) {
    sum += comb(n, j) * Math.pow(p, j) * Math.pow(1 - p, n - j)
  }
  return Math.min(1, sum)
}

function comb(n: number, k: number): number {
  if (k < 0 || k > n) return 0
  let r = 1
  for (let i = 1; i <= Math.min(k, n - k); i++) r = (r * (n - i + 1)) / i
  return r
}

export function zeroCost(): CostVec {
  return { latencyNs: 0, areaCells: 0, logicFJ: 0, wireFJ: 0, heatFJ: 0, reconfigFJ: 0, hops: 0, drops: 0, errorRate: 0 }
}

export function cloneCost(c: CostVec): CostVec { return { ...c } }

export function addSeqCost(a: CostVec, b: CostVec): CostVec {
  return {
    latencyNs: a.latencyNs + b.latencyNs,
    areaCells: a.areaCells + b.areaCells,
    logicFJ: a.logicFJ + b.logicFJ,
    wireFJ: a.wireFJ + b.wireFJ,
    heatFJ: a.heatFJ + b.heatFJ,
    reconfigFJ: a.reconfigFJ + b.reconfigFJ,
    hops: a.hops + b.hops,
    drops: a.drops + b.drops,
    errorRate: Math.min(1, a.errorRate + b.errorRate)
  }
}

export function addParCost(a: CostVec, b: CostVec): CostVec {
  return {
    latencyNs: Math.max(a.latencyNs, b.latencyNs),
    areaCells: a.areaCells + b.areaCells,
    logicFJ: a.logicFJ + b.logicFJ,
    wireFJ: a.wireFJ + b.wireFJ,
    heatFJ: a.heatFJ + b.heatFJ,
    reconfigFJ: a.reconfigFJ + b.reconfigFJ,
    hops: a.hops + b.hops,
    drops: a.drops + b.drops,
    errorRate: Math.min(1, a.errorRate + b.errorRate)
  }
}

export function scaleInterval(c: CostVec, loFactor = 0.8, hiFactor = 1.35): CostInterval {
  const s = (f: number): CostVec => ({
    latencyNs: c.latencyNs * f,
    areaCells: Math.max(1, Math.round(c.areaCells * f)),
    logicFJ: c.logicFJ * f,
    wireFJ: c.wireFJ * f,
    heatFJ: c.heatFJ * f,
    reconfigFJ: c.reconfigFJ * f,
    hops: Math.round(c.hops * f),
    drops: Math.round(c.drops * f),
    errorRate: Math.min(1, c.errorRate * f)
  })
  return { lo: s(loFactor), hi: s(hiFactor) }
}

const PRIM_GATE_WEIGHT: Record<PrimOp, { gates: number; area: number; drops: number; errMult: number }> = {
  ID:           { gates: 0, area: 1, drops: 0, errMult: 0.05 },
  NOT:          { gates: 1, area: 1, drops: 0, errMult: 1 },
  CNOT:         { gates: 2, area: 2, drops: 0, errMult: 1.5 },
  TOFFOLI:      { gates: 4, area: 3, drops: 0, errMult: 2 },
  FREDKIN:      { gates: 4, area: 3, drops: 0, errMult: 2 },
  XOR:          { gates: 2, area: 2, drops: 1, errMult: 1 },
  AND:          { gates: 1, area: 1, drops: 1, errMult: 1 },
  OR:           { gates: 1, area: 1, drops: 1, errMult: 1 },
  MAJ:          { gates: 3, area: 2, drops: 2, errMult: 1.5 },
  HALF_ADD:     { gates: 3, area: 3, drops: 0, errMult: 1.5 },
  FULL_ADD:     { gates: 5, area: 4, drops: 1, errMult: 2 },
  REV_FULL_ADD: { gates: 5, area: 4, drops: 0, errMult: 2 },
  DUP:          { gates: 1, area: 1, drops: 0, errMult: 0.5 },
  RESTORE:      { gates: 2, area: 2, drops: 1, errMult: 0.05 },
  Q_X:          { gates: 1, area: 2, drops: 0, errMult: 1 },
  Q_Z:          { gates: 1, area: 2, drops: 0, errMult: 1 },
  Q_H:          { gates: 1, area: 2, drops: 0, errMult: 1 },
  Q_CNOT:       { gates: 2, area: 4, drops: 0, errMult: 2.5 },
  Q_SYNDROME:   { gates: 4, area: 6, drops: 1, errMult: 0.2 },
  Q_FIX:        { gates: 1, area: 2, drops: 0, errMult: 0.5 },
  ANALOG_MAC:   { gates: 2, area: 3, drops: 0, errMult: 3 },
  ALU:          { gates: 8, area: 6, drops: 2, errMult: 1.5 },
  MEM_CELL:     { gates: 1, area: 2, drops: 1, errMult: 0.5 },
  BUS_ARBITER:  { gates: 2, area: 2, drops: 1, errMult: 0.5 }
}

/// Static analytical cost estimate for any Box under given physics & chip multipliers.
export function estimateBoxCost(b: Box, phys: PhysicsParams, useSeals = true): CostVec {
  const sw = gateSwitchFJ(phys.vdd)
  const wh = wireHopFJ(phys.vdd)
  const delay = gateDelayNs(phys.vdd)
  const adiaLoss = phys.adiabatic ? Math.max(0.05, Math.min(1, (2 * delay) / Math.max(0.05, phys.rampNs))) : 1.0
  const n = Math.max(1, phys.thickness)

  switch (b.tag) {
    case 'prim': {
      const w = PRIM_GATE_WEIGHT[b.op]
      const isRestoring = b.op === 'RESTORE' || b.op === 'Q_SYNDROME'
      const lanes = isRestoring ? n : 1
      const logicFJ = w.gates * sw * lanes * (b.reversible && phys.adiabatic ? adiaLoss : 1)
      // Irreversible primitives dump half CV^2 per erased bit (+ Landauer floor)
      const heatFJ = b.reversible && phys.adiabatic
        ? logicFJ
        : w.drops * (0.5 * sw + landauerFJ(phys.temperatureK)) + (phys.adiabatic ? 0 : logicFJ)
      const latencyNs = phys.adiabatic && b.reversible ? phys.rampNs : delay * Math.max(1, w.gates * 0.6)
      const err = isRestoring
        ? thickErrorRate(phys.physNoise, n)
        : Math.min(1, phys.physNoise * w.errMult * (n > 1 ? thickErrorRate(phys.physNoise, n) / Math.max(1e-9, phys.physNoise) : 1))
      return {
        latencyNs,
        areaCells: w.area * lanes,
        logicFJ,
        wireFJ: 0,
        heatFJ,
        reconfigFJ: 0,
        hops: 0,
        drops: w.drops,
        errorRate: err
      }
    }
    case 'route': {
      const wireFJ = b.hops * wh * (phys.adiabatic ? adiaLoss : 1)
      return {
        latencyNs: b.hops * delay * 0.45,
        areaCells: Math.max(1, b.hops + b.crossings),
        logicFJ: 0,
        wireFJ,
        heatFJ: phys.adiabatic ? wireFJ : wireFJ,
        reconfigFJ: 0,
        hops: b.hops,
        drops: 0,
        errorRate: 0
      }
    }
    case 'seq':
      return addSeqCost(estimateBoxCost(b.a, phys, useSeals), estimateBoxCost(b.b, phys, useSeals))
    case 'par':
      return addParCost(estimateBoxCost(b.a, phys, useSeals), estimateBoxCost(b.b, phys, useSeals))
    case 'loop': {
      const bc = estimateBoxCost(b.body, phys, useSeals)
      // Single tick cost; loop reuses area in time
      return { ...bc, areaCells: bc.areaCells + b.stateWires.length, wireFJ: bc.wireFJ + b.stateWires.length * wh }
    }
    case 'init':
      return { ...zeroCost(), areaCells: 1, logicFJ: 0.25 * sw }
    case 'drop':
      return { ...zeroCost(), areaCells: 1, heatFJ: 0.5 * sw + landauerFJ(phys.temperatureK), drops: 1 }
    case 'quote':
      return { ...zeroCost(), areaCells: b.kind === 'sta' ? 0 : 1 }
    case 'run':
      return { ...zeroCost(), areaCells: b.configKind === 'sta' ? 1 : 3, latencyNs: b.configKind === 'sta' ? 0 : delay }
    case 'seal':
      if (useSeals) {
        // Midpoint of declared coarse seal bound
        return {
          latencyNs: (b.costBound.lo.latencyNs + b.costBound.hi.latencyNs) * 0.5,
          areaCells: Math.round((b.costBound.lo.areaCells + b.costBound.hi.areaCells) * 0.5),
          logicFJ: (b.costBound.lo.logicFJ + b.costBound.hi.logicFJ) * 0.5,
          wireFJ: (b.costBound.lo.wireFJ + b.costBound.hi.wireFJ) * 0.5,
          heatFJ: (b.costBound.lo.heatFJ + b.costBound.hi.heatFJ) * 0.5,
          reconfigFJ: (b.costBound.lo.reconfigFJ + b.costBound.hi.reconfigFJ) * 0.5,
          hops: Math.round((b.costBound.lo.hops + b.costBound.hi.hops) * 0.5),
          drops: Math.round((b.costBound.lo.drops + b.costBound.hi.drops) * 0.5),
          errorRate: b.errBound
        }
      }
      return estimateBoxCost(b.fine, phys, false)
  }
}

/// Local reconfiguration energy (fJ) to rewrite one frozen diagram into another on-chip.
export function reconfigEnergyFJ(from: Box, to: Box, vdd: number, multiplier = 1): number {
  const diff = codeDiff(from, to)
  // ~32 config bits per changed node * 0.5 fJ/bit * V^2 (Cell Matrix local wave)
  return diff * 16 * vdd * vdd * multiplier
}

export interface CalibrationVerdict {
  readonly ok: boolean
  readonly reasons: string[]
}

export function checkCalibration(measured: CostVec, bound: CostInterval, measuredErr: number, errBound: number): CalibrationVerdict {
  const reasons: string[] = []
  const tol = 1e-6
  if (measured.hops > bound.hi.hops + tol) {
    reasons.push(`wire hops ${measured.hops} > seal max ${bound.hi.hops}`)
  }
  const mEnergy = measured.logicFJ + measured.wireFJ + measured.heatFJ
  const hiEnergy = bound.hi.logicFJ + bound.hi.wireFJ + bound.hi.heatFJ
  if (hiEnergy > 0 && mEnergy > hiEnergy * 1.15 + 0.5) {
    reasons.push(`energy ${mEnergy.toFixed(1)} fJ > seal max ${hiEnergy.toFixed(1)} fJ`)
  }
  if (measured.latencyNs > bound.hi.latencyNs * 1.15 + 0.1) {
    reasons.push(`latency ${measured.latencyNs.toFixed(2)} ns > seal max ${bound.hi.latencyNs.toFixed(2)} ns`)
  }
  if (measuredErr > errBound + 1e-9) {
    reasons.push(`logical error ${(measuredErr * 100).toFixed(2)}% > seal ε ${(errBound * 100).toFixed(2)}%`)
  }
  return { ok: reasons.length === 0, reasons }
}
