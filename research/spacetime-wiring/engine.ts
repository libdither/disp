/// Multi-scale hierarchical executor, differential seal verifier, arbitrary-depth zoom stack,
/// true reverse-time (†) runner, and autonomous config-rail optimizer.

import type { Box, CostVec, Val } from './calculus.js'
import { analyzeReversibility, boxBoundary, codeDiff, dagger, specializeStatic, vBit } from './calculus.js'
import type { ChipId } from './chips.js'
import { CHIP_PROFILES, checkChipRestriction } from './chips.js'
import type { CalibrationVerdict, PhysicsParams } from './physics.js'
import {
  checkCalibration,
  cloneCost,
  DEFAULT_PHYSICS,
  estimateBoxCost,
  gateSwitchFJ,
  landauerFJ,
  reconfigEnergyFJ,
  wireHopFJ,
  zeroCost
} from './physics.js'
import type { HeatPuff, SignalPulse, SpatialGraph } from './spatial.js'
import {
  compileToSpatialGraph,
  evalPrimOp,
  formatVal,
  generateMismatchFaults,
  makeRng,
  measureSpatialCost,
  routeSpatialGraph,
  valBit
} from './spatial.js'

// ── Exact recursive behavioral + cost evaluator for ANY nested Box ──

export interface EvalTrace {
  readonly outs: Val[]
  readonly cost: CostVec
  readonly errorsCaught: number
  readonly logicalErrors: number
  readonly sealChecks: { sealId: string; label: string; behaviorOk: boolean; calibration: CalibrationVerdict }[]
}

export function evalBox(
  box: Box,
  inputs: Val[],
  phys: PhysicsParams,
  opts: {
    useSeals?: boolean
    checkSeals?: boolean
    loopState?: Map<string, Val[]>
    rng?: () => number
    wireMult?: number
  } = {}
): EvalTrace {
  const useSeals = opts.useSeals ?? false
  const checkSeals = opts.checkSeals ?? true
  const loopState = opts.loopState ?? new Map<string, Val[]>()
  const rng = opts.rng ?? makeRng(1337)
  const wireMult = opts.wireMult ?? 1
  const sw = gateSwitchFJ(phys.vdd)
  const wh = wireHopFJ(phys.vdd) * wireMult

  const sealChecks: EvalTrace['sealChecks'] = []
  let errorsCaught = 0
  let logicalErrors = 0
  const totalCost = zeroCost()

  const acc = (c: CostVec): void => {
    totalCost.latencyNs += c.latencyNs
    totalCost.areaCells = Math.max(totalCost.areaCells, c.areaCells)
    totalCost.logicFJ += c.logicFJ
    totalCost.wireFJ += c.wireFJ
    totalCost.heatFJ += c.heatFJ
    totalCost.reconfigFJ += c.reconfigFJ
    totalCost.hops += c.hops
    totalCost.drops += c.drops
    totalCost.errorRate = Math.min(1, totalCost.errorRate + c.errorRate)
  }

  const go = (b: Box, ins: Val[]): { outs: Val[]; cost: CostVec } => {
    switch (b.tag) {
      case 'prim': {
        const res = evalPrimOp(b.op, ins, b.params, rng, phys.physNoise, phys.thickness)
        errorsCaught += res.errorsCaught
        if (res.logicalErr) logicalErrors++
        const est = estimateBoxCost(b, phys, false)
        est.drops = res.droppedBits
        return { outs: res.outs, cost: est }
      }
      case 'route': {
        const c = zeroCost()
        c.hops = b.hops
        c.wireFJ = b.hops * wh
        c.heatFJ = c.wireFJ
        c.latencyNs = b.hops * 0.05
        return { outs: b.perm.map(i => ins[i] ?? vBit(0)), cost: c }
      }
      case 'seq': {
        const ra = go(b.a, ins)
        const rb = go(b.b, ra.outs)
        return {
          outs: rb.outs,
          cost: {
            latencyNs: ra.cost.latencyNs + rb.cost.latencyNs,
            areaCells: ra.cost.areaCells + rb.cost.areaCells,
            logicFJ: ra.cost.logicFJ + rb.cost.logicFJ,
            wireFJ: ra.cost.wireFJ + rb.cost.wireFJ,
            heatFJ: ra.cost.heatFJ + rb.cost.heatFJ,
            reconfigFJ: ra.cost.reconfigFJ + rb.cost.reconfigFJ,
            hops: ra.cost.hops + rb.cost.hops,
            drops: ra.cost.drops + rb.cost.drops,
            errorRate: Math.min(1, ra.cost.errorRate + rb.cost.errorRate)
          }
        }
      }
      case 'par': {
        const nA = boxBoundary(b.a).ins.length
        const ra = go(b.a, ins.slice(0, nA))
        const rb = go(b.b, ins.slice(nA))
        return {
          outs: [...ra.outs, ...rb.outs],
          cost: {
            latencyNs: Math.max(ra.cost.latencyNs, rb.cost.latencyNs),
            areaCells: ra.cost.areaCells + rb.cost.areaCells,
            logicFJ: ra.cost.logicFJ + rb.cost.logicFJ,
            wireFJ: ra.cost.wireFJ + rb.cost.wireFJ,
            heatFJ: ra.cost.heatFJ + rb.cost.heatFJ,
            reconfigFJ: ra.cost.reconfigFJ + rb.cost.reconfigFJ,
            hops: ra.cost.hops + rb.cost.hops,
            drops: ra.cost.drops + rb.cost.drops,
            errorRate: Math.min(1, ra.cost.errorRate + rb.cost.errorRate)
          }
        }
      }
      case 'init': {
        const c = zeroCost()
        c.areaCells = 1
        c.logicFJ = 0.25 * sw
        return { outs: [b.val], cost: c }
      }
      case 'drop': {
        const c = zeroCost()
        c.areaCells = 1
        c.drops = 1
        c.heatFJ = 0.5 * sw + landauerFJ(phys.temperatureK)
        return { outs: [], cost: c }
      }
      case 'quote':
        return { outs: [{ tag: 'code', box: b.box }], cost: zeroCost() }
      case 'run': {
        const cfg = ins[0]
        const data = ins.slice(1)
        if (cfg?.tag !== 'code') return { outs: [cfg ?? vBit(0), ...b.outWires.map(() => vBit(0))], cost: zeroCost() }
        const res = go(cfg.box, data)
        return { outs: [cfg, ...res.outs], cost: res.cost }
      }
      case 'loop': {
        const curState = loopState.get(b.id) ?? b.initState
        const res = go(b.body, [...ins, ...curState])
        const sLen = b.stateWires.length
        const dataOut = res.outs.slice(0, res.outs.length - sLen)
        const nextState = res.outs.slice(res.outs.length - sLen)
        loopState.set(b.id, nextState)
        return { outs: dataOut, cost: res.cost }
      }
      case 'seal': {
        if (useSeals && !checkSeals) {
          const sumRes = go(b.summary, ins)
          return { outs: sumRes.outs, cost: estimateBoxCost(b, phys, true) }
        }
        const fineIn = b.encode.fn(ins)
        const fineTrace = evalBox(b.fine, fineIn, phys, {
          useSeals: false, checkSeals: false, loopState, rng, wireMult
        })
        const fineOut = b.decode.fn(fineTrace.outs)
        errorsCaught += fineTrace.errorsCaught
        logicalErrors += fineTrace.logicalErrors

        if (checkSeals) {
          const idealPhys: PhysicsParams = { ...phys, physNoise: 0 }
          const sumTrace = evalBox(b.summary, ins, idealPhys, { useSeals: true, checkSeals: false, wireMult })
          const behaviorOk = valsEqual(fineOut, sumTrace.outs)
          const measuredErr = fineTrace.logicalErrors > 0 ? 1 : 0
          const cal = checkCalibration(fineTrace.cost, b.costBound, measuredErr, b.errBound)
          sealChecks.push({ sealId: b.id, label: b.label, behaviorOk, calibration: cal })
        }

        return { outs: fineOut, cost: useSeals ? estimateBoxCost(b, phys, true) : fineTrace.cost }
      }
    }
  }

  void acc
  const final = go(box, inputs)
  return { outs: final.outs, cost: final.cost, errorsCaught, logicalErrors, sealChecks }
}

export function valsEqual(a: Val[], b: Val[]): boolean {
  if (a.length !== b.length) return false
  for (let i = 0; i < a.length; i++) {
    const x = a[i], y = b[i]
    if (x.tag !== y.tag) return false
    if (x.tag === 'bit' && y.tag === 'bit' && x.v !== y.v) return false
    if (x.tag === 'qubit' && y.tag === 'qubit' && (x.basis !== y.basis || x.errX !== y.errX)) return false
    if (x.tag === 'analog' && y.tag === 'analog' && Math.abs(x.v - y.v) > 0.25) return false
  }
  return true
}

// ── Autonomous Config-Rail Optimizer ──

export interface CandidateSpec {
  readonly id: string
  readonly name: string
  readonly description: string
  readonly box: Box
  readonly prefers?: 'add' | 'xor' | 'const-b' | 'low-area' | 'high-reliability'
}

export interface OptimizerDecision {
  readonly tick: number
  readonly action: 'keep' | 'reconfig' | 'freeze'
  readonly fromName: string
  readonly toName: string
  readonly reconfigFJ: number
  readonly projectedSaveFJ: number
  readonly reason: string
}

export class AutoOptimizer {
  enabled = true
  horizon = 24 // lookahead calls to amortize reconfiguration diff cost
  windowCalls = 0
  stableWindows = 0
  frozen = false
  decisions: OptimizerDecision[] = []

  evaluate(
    tick: number,
    active: CandidateSpec,
    candidates: CandidateSpec[],
    phys: PhysicsParams,
    chipId: ChipId,
    workloadHint: 'add' | 'xor' | 'const-b' | 'high-noise'
  ): { next: CandidateSpec; decision: OptimizerDecision } | null {
    if (!this.enabled || candidates.length <= 1) return null
    const chip = CHIP_PROFILES[chipId]
    if (!chip.allowDynamicRun) return null

    const curCost = estimateBoxCost(active.box, phys, false)
    const curPerCall = curCost.logicFJ + curCost.wireFJ + curCost.heatFJ + curCost.errorRate * 800

    let best: CandidateSpec | null = null
    let bestNet = 0
    let bestReconf = 0

    for (const cand of candidates) {
      if (cand.id === active.id) continue
      // Only consider candidates matching the workload semantics or reliability goal
      const cCost = estimateBoxCost(cand.box, phys, false)
      let bonus = 0
      if (workloadHint === 'const-b' && cand.prefers === 'const-b') bonus = 14 * phys.vdd * phys.vdd
      if (workloadHint === 'high-noise' && cand.prefers === 'high-reliability') bonus = 40
      const candPerCall = Math.max(0.1, cCost.logicFJ + cCost.wireFJ + cCost.heatFJ + cCost.errorRate * 800 - bonus)
      const rcFJ = reconfigEnergyFJ(active.box, cand.box, phys.vdd, chip.reconfigMultiplier)
      const net = (curPerCall - candPerCall) * this.horizon - rcFJ
      if (net > bestNet + 1.5) {
        bestNet = net
        best = cand
        bestReconf = rcFJ
      }
    }

    if (best) {
      this.stableWindows = 0
      this.frozen = false
      const decision: OptimizerDecision = {
        tick,
        action: 'reconfig',
        fromName: active.name,
        toName: best.name,
        reconfigFJ: bestReconf,
        projectedSaveFJ: bestNet,
        reason: `amortized over ${this.horizon} calls: saves ${bestNet.toFixed(1)} fJ net after ${bestReconf.toFixed(1)} fJ diff`
      }
      this.decisions.unshift(decision)
      if (this.decisions.length > 14) this.decisions.pop()
      return { next: best, decision }
    }

    this.stableWindows++
    if (this.stableWindows === 4 && !this.frozen) {
      this.frozen = true
      const decision: OptimizerDecision = {
        tick,
        action: 'freeze',
        fromName: active.name,
        toName: `${active.name} [sta]`,
        reconfigFJ: 0,
        projectedSaveFJ: 0,
        reason: 'config stable across 4 windows — eligible to freeze cls → sta (zero socket tax)'
      }
      this.decisions.unshift(decision)
      if (this.decisions.length > 14) this.decisions.pop()
    }
    return null
  }
}

// ── Live Multi-Scale Simulator Controller (used by both UI and headless checks) ──

export interface ZoomEntry {
  readonly label: string
  readonly box: Box
  readonly expandSeals: boolean
}

export interface Snapshot {
  readonly tick: number
  readonly direction: 1 | -1
  readonly inputs: Val[]
  readonly outputs: Val[]
  readonly idealOutputs: Val[]
  readonly pulses: SignalPulse[]
  readonly cumCost: CostVec
  readonly errorsCaught: number
  readonly logicalErrors: number
  readonly totalRuns: number
}

export class SpacetimeSimulator {
  rootBox: Box
  zoomStack: ZoomEntry[]
  graph: SpatialGraph
  phys: PhysicsParams
  chipId: ChipId = 'fabric'
  faults = new Set<string>()
  autoMismatchFaults = false
  chipSeed = 1

  tick = 0
  direction: 1 | -1 = 1
  reconfigWaveCol = -1
  pendingCandidate: CandidateSpec | null = null
  candidates: CandidateSpec[] = []
  activeCandidateIdx = 0
  workloadHint: 'add' | 'xor' | 'const-b' | 'high-noise' = 'add'
  optimizer = new AutoOptimizer()

  pulses: SignalPulse[] = []
  heatPuffs: HeatPuff[] = []
  loopState = new Map<string, Val[]>()
  cumCost: CostVec = zeroCost()
  lastRunCost: CostVec = zeroCost()
  lastInputs: Val[] = []
  lastOutputs: Val[] = []
  lastIdeal: Val[] = []
  lastSealChecks: EvalTrace['sealChecks'] = []
  errorsCaught = 0
  logicalErrors = 0
  totalRuns = 0
  brokenWires = 0
  totalHops = 0
  lastFlipMismatch = false
  inputGen: (runIdx: number) => Val[]
  history: Snapshot[] = []
  private rng = makeRng(42)

  constructor(
    rootBox: Box,
    inputGen: (runIdx: number) => Val[],
    candidates: CandidateSpec[] = [],
    phys: PhysicsParams = { ...DEFAULT_PHYSICS }
  ) {
    this.rootBox = rootBox
    this.inputGen = inputGen
    this.candidates = candidates
    this.phys = { ...phys }
    this.zoomStack = [{ label: rootBox.tag === 'seal' ? rootBox.label : 'Root', box: rootBox, expandSeals: true }]
    this.graph = compileToSpatialGraph(this.currentBox(), this.currentExpand())
    this.reroute()
  }

  currentBox(): Box { return this.zoomStack[this.zoomStack.length - 1].box }
  currentExpand(): boolean { return this.zoomStack[this.zoomStack.length - 1].expandSeals }

  setExpandSeals(expand: boolean): void {
    const top = this.zoomStack[this.zoomStack.length - 1]
    this.zoomStack[this.zoomStack.length - 1] = { ...top, expandSeals: expand }
    this.rebuildGraph()
  }

  zoomIntoSeal(sealBox: Extract<Box, { tag: 'seal' }>): void {
    this.zoomStack.push({ label: sealBox.label, box: sealBox.fine, expandSeals: true })
    this.faults.clear()
    this.rebuildGraph()
  }

  zoomToDepth(idx: number): void {
    if (idx < 0 || idx >= this.zoomStack.length) return
    this.zoomStack = this.zoomStack.slice(0, idx + 1)
    this.faults.clear()
    this.rebuildGraph()
  }

  rebuildGraph(): void {
    this.graph = compileToSpatialGraph(this.currentBox(), this.currentExpand())
    if (this.autoMismatchFaults) {
      this.faults = generateMismatchFaults(this.graph, this.phys.vdd, this.chipSeed)
    }
    this.pulses = []
    this.reroute()
  }

  reroute(): void {
    const res = routeSpatialGraph(this.graph, this.faults)
    this.totalHops = res.totalHops
    this.brokenWires = res.brokenCount
  }

  toggleFault(col: number, row: number): boolean {
    for (const n of this.graph.nodes) if (n.col === col && n.row === row) return false
    if (this.graph.hasConfigRail && row === 0) return false
    const k = `${col},${row}`
    if (this.faults.has(k)) this.faults.delete(k)
    else this.faults.add(k)
    this.reroute()
    return true
  }

  setPhysics(patch: Partial<PhysicsParams>): void {
    const vddChanged = patch.vdd !== undefined && patch.vdd !== this.phys.vdd
    this.phys = { ...this.phys, ...patch }
    if (vddChanged && this.autoMismatchFaults) {
      this.faults = generateMismatchFaults(this.graph, this.phys.vdd, this.chipSeed)
      this.reroute()
    }
  }

  setChip(id: ChipId): void {
    this.chipId = id
    if (id === 'reversible') this.phys.adiabatic = true
  }

  freezeStatic(): number {
    const spec = specializeStatic(this.rootBox)
    if (spec.eliminatedSockets > 0) {
      this.rootBox = spec.box
      this.zoomStack = [{ label: 'Root [sta]', box: this.rootBox, expandSeals: true }]
      this.rebuildGraph()
    }
    return spec.eliminatedSockets
  }

  requestReconfig(candIdx: number): void {
    if (candIdx < 0 || candIdx >= this.candidates.length) return
    if (candIdx === this.activeCandidateIdx && !this.pendingCandidate) return
    this.pendingCandidate = this.candidates[candIdx]
    this.reconfigWaveCol = 0
  }

  /// Flip execution direction (†): on reversible circuits, runs true physical adjoint M†!
  toggleDirection(): { physicalInverse: boolean; reason?: string } {
    this.direction = this.direction === 1 ? -1 : 1
    const rev = analyzeReversibility(this.currentBox())
    if (this.direction === -1) {
      // Spawn backward waves along wires from outputs to inputs!
      this.pulses = []
      if (rev.reversible && this.lastOutputs.length > 0) {
        const inv = dagger(this.currentBox())
        if (inv) {
          const backTrace = evalBox(inv, this.lastOutputs, { ...this.phys, physNoise: 0 })
          this.lastFlipMismatch = !valsEqual(backTrace.outs, this.lastInputs)
        }
        for (let i = 0; i < this.graph.wires.length; i++) {
          const w = this.graph.wires[i]
          if (w.broken || w.path.length < 2) continue
          const toN = this.graph.nodes[w.toNode]
          this.pulses.push({
            wireIdx: i,
            step: w.path.length - 1,
            dir: -1,
            val: vBit(1),
            bitVal: 1,
            glitched: this.lastFlipMismatch,
            delay: Math.max(0, (this.graph.cols - toN.col) >> 1)
          })
        }
        return { physicalInverse: true }
      }
      return { physicalInverse: false, reason: rev.irreversibleNodes[0]?.reason ?? 'circuit has drop vents (scrubbing history)' }
    }
    this.lastFlipMismatch = false
    return { physicalInverse: true }
  }

  step(): void {
    this.tick++
    const chip = CHIP_PROFILES[this.chipId]

    // Fade flashes & heat puffs
    for (const n of this.graph.nodes) {
      n.heatFlash = Math.max(0, n.heatFlash - 0.12)
      n.reconfigFlash = Math.max(0, n.reconfigFlash - 0.14)
    }
    for (const p of this.heatPuffs) p.age += 0.08
    this.heatPuffs = this.heatPuffs.filter(p => p.age < 1)

    // Advance reconfiguration wave across columns
    if (this.reconfigWaveCol >= 0 && this.pendingCandidate) {
      this.reconfigWaveCol++
      for (const n of this.graph.nodes) {
        if (Math.abs(n.col - this.reconfigWaveCol) <= 1) n.reconfigFlash = 1
      }
      if (this.reconfigWaveCol >= this.graph.cols) {
        const prevBox = this.candidates[this.activeCandidateIdx]?.box ?? this.rootBox
        const rcFJ = reconfigEnergyFJ(prevBox, this.pendingCandidate.box, this.phys.vdd, chip.reconfigMultiplier)
        this.cumCost.reconfigFJ += rcFJ
        this.activeCandidateIdx = this.candidates.findIndex(c => c.id === this.pendingCandidate!.id)
        this.rootBox = this.pendingCandidate.box
        this.zoomStack = [{ label: this.pendingCandidate.name, box: this.rootBox, expandSeals: this.currentExpand() }]
        this.pendingCandidate = null
        this.reconfigWaveCol = -1
        this.rebuildGraph()
      }
    }

    // Advance pulses along routed grid wires
    if (this.direction === 1) {
      const next: SignalPulse[] = []
      for (const p of this.pulses) {
        if (p.delay > 0) { p.delay--; next.push(p); continue }
        p.step += 1
        const w = this.graph.wires[p.wireIdx]
        if (w && p.step < w.path.length) {
          next.push(p)
        } else if (w) {
          const dst = this.graph.nodes[w.toNode]
          if (dst && (dst.kind === 'drop' || !dst.reversible)) {
            dst.heatFlash = 1
            this.heatPuffs.push({
              col: dst.col, row: dst.row, age: 0,
              fJ: 0.5 * gateSwitchFJ(this.phys.vdd),
              label: dst.kind === 'drop' ? 'drop' : 'heat'
            })
          }
        }
      }
      this.pulses = next

      // Trigger a fresh transaction periodically
      if (this.tick % 16 === 1 || this.totalRuns === 0) {
        this.runTransaction()
      }
    } else {
      // Backward (†) stepping
      const next: SignalPulse[] = []
      for (const p of this.pulses) {
        if (p.delay > 0) { p.delay--; next.push(p); continue }
        p.step -= 1
        if (p.step >= 0) next.push(p)
      }
      this.pulses = next
      if (!this.graph.reversible && this.history.length > 1) {
        // Irreversible circuit: step back through recorded history snapshots
        const snap = this.history.pop()!
        this.lastInputs = snap.inputs
        this.lastOutputs = snap.outputs
        this.lastIdeal = snap.idealOutputs
      }
    }
  }

  private runTransaction(): void {
    const chip = CHIP_PROFILES[this.chipId]
    const b = this.currentBox()
    const ins = this.inputGen(this.totalRuns).slice(0, boxBoundary(b).ins.length)
    while (ins.length < boxBoundary(b).ins.length) ins.push(vBit(0))

    // Evaluate both noisy physical run and ideal reference
    const trace = evalBox(b, ins, this.phys, {
      useSeals: !this.currentExpand(),
      checkSeals: true,
      loopState: this.loopState,
      rng: this.rng,
      wireMult: chip.wireCostMultiplier
    })
    const idealTrace = evalBox(b, ins, { ...this.phys, physNoise: 0 }, {
      useSeals: false, checkSeals: false, wireMult: chip.wireCostMultiplier
    })

    // Add real spatial wire-routing cost (reflecting any active fault detours!)
    const spCost = measureSpatialCost(this.graph, this.phys, chip.wireCostMultiplier, trace.errorsCaught)
    const runCost = cloneCost(trace.cost)
    runCost.hops = this.totalHops
    runCost.wireFJ = spCost.wireFJ
    runCost.areaCells = Math.max(runCost.areaCells, spCost.areaCells)

    this.lastRunCost = runCost
    this.cumCost.logicFJ += runCost.logicFJ
    this.cumCost.wireFJ += runCost.wireFJ
    this.cumCost.heatFJ += runCost.heatFJ
    this.cumCost.hops += runCost.hops
    this.cumCost.drops += runCost.drops
    this.cumCost.latencyNs = runCost.latencyNs
    this.cumCost.areaCells = runCost.areaCells

    this.lastInputs = ins
    this.lastOutputs = this.brokenWires > 0 ? [] : trace.outs
    this.lastIdeal = idealTrace.outs
    this.lastSealChecks = trace.sealChecks
    this.errorsCaught += trace.errorsCaught
    const runHadErr = this.brokenWires > 0 || !valsEqual(trace.outs, idealTrace.outs)
    if (runHadErr) this.logicalErrors++
    this.totalRuns++

    // Annotate I/O nodes
    let inCursor = 0, outCursor = 0
    for (const n of this.graph.nodes) {
      if (n.kind === 'in') n.lastVal = formatVal(ins[inCursor++])
      if (n.kind === 'out') {
        n.lastVal = this.brokenWires > 0 ? '✗' : formatVal(trace.outs[outCursor++])
        n.errorFlag = runHadErr
      }
      if (n.kind === 'drop' && trace.errorsCaught > 0) n.heatFlash = 1
    }

    // Spawn real pulses along every routed wire staggered by column depth
    for (let i = 0; i < this.graph.wires.length; i++) {
      const w = this.graph.wires[i]
      if (w.broken || w.path.length < 2) continue
      const srcN = this.graph.nodes[w.fromNode]
      const val = srcN.kind === 'in' ? (ins[Number(srcN.id.split('_')[1])] ?? vBit(0))
        : vBit(((this.totalRuns + i) & 1) as 0 | 1)
      this.pulses.push({
        wireIdx: i,
        step: 0,
        dir: 1,
        val,
        bitVal: valBit(val),
        glitched: runHadErr && srcN.col >= this.graph.cols / 2,
        delay: Math.max(0, Math.floor(srcN.col * 0.6))
      })
    }

    // Save compact snapshot for scrubbing
    this.history.push({
      tick: this.tick,
      direction: this.direction,
      inputs: ins,
      outputs: this.lastOutputs,
      idealOutputs: idealTrace.outs,
      pulses: [],
      cumCost: cloneCost(this.cumCost),
      errorsCaught: this.errorsCaught,
      logicalErrors: this.logicalErrors,
      totalRuns: this.totalRuns
    })
    if (this.history.length > 64) this.history.shift()

    // Autonomous config-rail optimizer check every 4 transactions
    if (this.candidates.length > 1 && this.totalRuns % 4 === 0 && this.reconfigWaveCol < 0) {
      const active = this.candidates[this.activeCandidateIdx]
      const hint = this.phys.physNoise >= 0.08 ? 'high-noise' : this.workloadHint
      const res = this.optimizer.evaluate(this.tick, active, this.candidates, this.phys, this.chipId, hint)
      if (res) {
        const idx = this.candidates.findIndex(c => c.id === res.next.id)
        if (idx >= 0) this.requestReconfig(idx)
      }
    }
  }

  chipStatus() {
    return checkChipRestriction(this.currentBox(), this.chipId)
  }
}
