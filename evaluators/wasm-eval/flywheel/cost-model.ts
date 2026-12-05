// Hardware-Calibrated Cost Model & Multi-Size Asymptotic Profiler.
//
// Replaces static `ops * 4` placeholders with real Cranelift microbenchmark calibration on the
// host CPU, distinguishing cheap register ops from expensive arena allocations (`TMkFork`/`TMkStem`),
// structural equality (`TEq`), reducer callbacks (`TApply`), and unary `Nat` boundary codecs.

import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import type { ViewMetrics } from "../../../src/opt/store.js"
import type { EgraphWeightConfig } from "./archive.js"
import { W, buildWFunc, treeBuilder, type WFunc, type WInstr, type WModule } from "./ast.js"

export interface HardwareCostModel {
  /// Nanoseconds per simple word register op (`Add`, `Sub`, `And`, `Eq`, `LGet`, `Const`, etc.).
  wordOpNs: number
  /// Nanoseconds per `Mul` / `DivU` / `RemU`.
  mulDivNs: number
  /// Nanoseconds per Wasm-1 linear memory `Load` / `Store`.
  memOpNs: number
  /// Nanoseconds per inline arena read (`TTag`, `TChild0`, `TChild1`).
  treeInspectNs: number
  /// Nanoseconds per hash-consed arena allocation (`TMkStem`, `TMkFork`).
  treeAllocNs: number
  /// Nanoseconds per `TEq` structural equality check.
  treeEqNs: number
  /// Nanoseconds per `TApply` callback into the Rust eager reducer.
  tapplyNs: number
  /// Nanoseconds per step of unary `Nat` decode/encode boundary loop.
  natCodecPerStepNs: number
  /// Base call/trampoline overhead per native morphism invocation (ns).
  callOverheadNs: number
  /// Wall-clock ms spent calibrating.
  calibrationMs: number
}

/// Conservative fallback model when calibration hasn't been run yet.
export const DEFAULT_HARDWARE_COST_MODEL: HardwareCostModel = {
  wordOpNs: 0.6,
  mulDivNs: 2.5,
  memOpNs: 1.5,
  treeInspectNs: 1.8,
  treeAllocNs: 18.0,
  treeEqNs: 12.0,
  tapplyNs: 65.0,
  natCodecPerStepNs: 14.0,
  callOverheadNs: 8.0,
  calibrationMs: 0,
}

function clampPos(x: number, lo: number, hi: number): number {
  if (!Number.isFinite(x)) return lo
  return Math.max(lo, Math.min(hi, x))
}

/// Calibrate the hardware cost model directly on the live Cranelift JIT via 6 small microbenchmarks
/// (~15–40 ms total). Returns fitted nanosecond weights per operation class.
export function calibrateHardwareCostModel(
  session: WasmEvalSession,
  opts: { reps?: number } = {},
): HardwareCostModel {
  const t0 = performance.now()
  const reps = opts.reps ?? 400
  const tb = treeBuilder(session)

  // 1. Baseline trampoline overhead (empty identity function)
  const idFn = W.func(1, 0, 0, [W.lget(0)])
  const idH = buildWFunc(session, idFn)
  const idM = session.wasmMeasure(idH, [7n], [], 1000, reps)
  const callOverheadNs = clampPos(idM?.jitNs ?? 8, 1, 200)

  // 2. Register word ops: 64-iteration loop of `Add` / `Xor` (~320 word ops)
  const wordLoop = W.func(1, 1, 0, [
    W.const(0), W.lset(1),
    W.block([W.loop([
      W.lget(0), W.const(0), W.bin("Eq"), W.brIf(1),
      W.lget(1), W.lget(0), W.bin("Add"), W.const(1), W.bin("Xor"), W.lset(1),
      W.lget(0), W.const(1), W.bin("Sub"), W.lset(0),
      W.br(0),
    ])]),
    W.lget(1),
  ])
  const wordM = session.wasmMeasure(buildWFunc(session, wordLoop), [64n], [], 10000, reps)
  const wordOpNs = wordM && wordM.jitNs != null && wordM.ops > 0
    ? clampPos((wordM.jitNs - callOverheadNs) / wordM.ops, 0.2, 20)
    : DEFAULT_HARDWARE_COST_MODEL.wordOpNs

  // 3. Linear memory load/store: 64-iteration read-modify-write loop
  const memLoop = W.func(1, 0, 16, [
    W.block([W.loop([
      W.lget(0), W.const(0), W.bin("Eq"), W.brIf(1),
      W.const(0), W.const(0), W.load(0), W.const(1), W.bin("Add"), W.store(0),
      W.lget(0), W.const(1), W.bin("Sub"), W.lset(0),
      W.br(0),
    ])]),
    W.const(0), W.load(0),
  ])
  const memM = session.wasmMeasure(buildWFunc(session, memLoop), [64n], [], 10000, reps)
  const memOpNs = memM && memM.jitNs != null
    ? clampPos((memM.jitNs - callOverheadNs - 64 * 8 * wordOpNs) / 128, wordOpNs, 50)
    : DEFAULT_HARDWARE_COST_MODEL.memOpNs

  // 4. Tree inspection (`TTag` + `TChild1` walking a 64-element unary Nat)
  const n64 = tb.nat(64)
  const walkLoop = W.tfunc(1, 0, 0, [
    W.block([W.loop([
      W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
      W.lget(0), W.tchild1, W.lset(0),
      W.br(0),
    ])]),
    W.lget(0),
  ])
  const walkM = session.wasmMeasureTree(buildWFunc(session, walkLoop), [n64], [], 10000, reps)
  const treeInspectNs = walkM && walkM.jitNs != null
    ? clampPos((walkM.jitNs - callOverheadNs) / 128, 0.5, 50)
    : DEFAULT_HARDWARE_COST_MODEL.treeInspectNs

  // 5. Tree allocation (`TMkFork` building a 64-step Nat chain)
  const allocLoop = W.tfunc(1, 1, 0, [
    W.tleaf, W.lset(1),
    W.block([W.loop([
      W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
      W.tleaf, W.lget(1), W.tmkfork, W.lset(1),
      W.lget(0), W.tchild1, W.lset(0),
      W.br(0),
    ])]),
    W.lget(1),
  ])
  const allocM = session.wasmMeasureTree(buildWFunc(session, allocLoop), [n64], [], 10000, reps)
  const treeAllocNs = allocM && allocM.jitNs != null
    ? clampPos((allocM.jitNs - (walkM?.jitNs ?? callOverheadNs)) / 64, 2, 200)
    : DEFAULT_HARDWARE_COST_MODEL.treeAllocNs

  // 6. `TEq` on distinct forks + `TApply` calling the identity combinator `t(t(t), t)`
  const forkA = session.fork(session.leaf(), session.stem(session.leaf()))
  const forkB = session.fork(session.leaf(), session.stem(session.stem(session.leaf())))
  const eqFn = W.tfunc(2, 0, 0, [
    W.lget(0), W.lget(1), W.teq, W.if([W.tleaf], [W.tleaf, W.tmkstem]),
  ])
  const eqM = session.wasmMeasureTree(buildWFunc(session, eqFn), [forkA, forkB], [], 1000, reps)
  const treeEqNs = eqM && eqM.jitNs != null
    ? clampPos(eqM.jitNs - callOverheadNs, 2, 150)
    : DEFAULT_HARDWARE_COST_MODEL.treeEqNs

  // Identity combinator `I = t(t(t), t)` (`fork(stem(leaf), leaf)`) for `TApply` calibration
  const idComb = session.fork(session.stem(session.leaf()), session.leaf())
  const appFn = W.tfunc(2, 0, 0, [W.lget(0), W.lget(1), W.tapply])
  const appM = session.wasmMeasureTree(buildWFunc(session, appFn), [idComb, forkA], [], 1000, reps)
  const tapplyNs = appM && appM.jitNs != null
    ? clampPos(appM.jitNs - callOverheadNs, 5, 500)
    : DEFAULT_HARDWARE_COST_MODEL.tapplyNs

  const natCodecPerStepNs = clampPos(treeInspectNs * 2 + treeAllocNs * 0.5, 2, 200)

  return {
    wordOpNs: Number(wordOpNs.toFixed(2)),
    mulDivNs: Number(clampPos(wordOpNs * 3.5, 1, 50).toFixed(2)),
    memOpNs: Number(memOpNs.toFixed(2)),
    treeInspectNs: Number(treeInspectNs.toFixed(2)),
    treeAllocNs: Number(treeAllocNs.toFixed(2)),
    treeEqNs: Number(treeEqNs.toFixed(2)),
    tapplyNs: Number(tapplyNs.toFixed(2)),
    natCodecPerStepNs: Number(natCodecPerStepNs.toFixed(2)),
    callOverheadNs: Number(callOverheadNs.toFixed(2)),
    calibrationMs: Number((performance.now() - t0).toFixed(1)),
  }
}

/// Predict the expected single-call Cranelift latency (ns) of a `WFunc` or `WModule` using
/// hardware-calibrated per-op weights (weighting loop bodies by `loopFactor` and accounting for
/// expensive `TMkFork`/`TMkStem`/`TEq`/`TApply` calls instead of naive `ops * 4`).
export function predictModuleLatencyNs(
  prog: WFunc | WModule,
  model: HardwareCostModel = DEFAULT_HARDWARE_COST_MODEL,
  opts: { loopFactor?: number } = {},
): number {
  const loopFactor = opts.loopFactor ?? 6
  const costInstrs = (ins: readonly WInstr[], mult: number): number => {
    let total = 0
    for (const i of ins) {
      switch (i.op) {
        case "Const": case "LGet": case "LSet": case "LTee": case "Drop":
        case "Br": case "BrIf": case "Ret": case "Trap": case "TLeaf": case "TConst":
          total += model.wordOpNs * mult
          break
        case "Add": case "Sub": case "And": case "Or": case "Xor":
        case "Shl": case "ShrU": case "Eq": case "LtU": case "LeU":
          total += model.wordOpNs * mult
          break
        case "Mul": case "DivU": case "RemU":
          total += model.mulDivNs * mult
          break
        case "Load": case "Store":
          total += model.memOpNs * mult
          break
        case "TTag": case "TChild0": case "TChild1":
          total += model.treeInspectNs * mult
          break
        case "TMkStem": case "TMkFork":
          total += model.treeAllocNs * mult
          break
        case "TEq":
          total += model.treeEqNs * mult
          break
        case "TApply":
          total += model.tapplyNs * mult
          break
        case "Call":
          total += (model.callOverheadNs * 0.5) * mult
          break
        case "Block":
          total += costInstrs(i.body, mult)
          break
        case "Loop":
          total += costInstrs(i.body, mult * loopFactor)
          break
        case "If":
          total += model.wordOpNs * mult + 0.5 * (costInstrs(i.then, mult) + costInstrs(i.else, mult))
          break
      }
    }
    return total
  }

  const fns = "fns" in prog ? prog.fns : [prog]
  const entry = "fns" in prog ? prog.fns[prog.entry] : prog
  // Entry weighted 1.0, internal peers weighted 0.5 (amortized across calls)
  let sum = model.callOverheadNs + costInstrs(entry.body, 1)
  for (const f of fns) {
    if (f === entry) continue
    sum += costInstrs(f.body, 0.5)
  }
  return Math.max(1, Math.round(sum))
}

export interface MultiSizeProfile {
  sizes: number[]
  jitNsBySize: number[]
  opsBySize: number[]
  scalingOrder: NonNullable<ViewMetrics["scalingOrder"]>
  nsPerUnit: number
  medianJitNs: number
}

/// Measure a compiled `WFunc`/`WModule` across multiple input sizes (e.g. `n = 8, 32, 128`)
/// to obtain BOTH real Cranelift `jitNs` AND empirical asymptotic scaling (`O(1)` vs `O(log n)`
/// vs `O(n)` vs `O(n log n)` vs `O(n^2)` vs `O(2^n)`).
export function measureModuleMultiSize(
  session: WasmEvalSession,
  progHandle: number,
  makeArgs: (n: number) => number[],
  opts: { sizes?: readonly number[]; reps?: number; fuel?: number; memoize?: boolean } = {},
): MultiSizeProfile | null {
  const sizes = [...(opts.sizes ?? [8, 32, 128])]
  const reps = opts.reps ?? 50
  const memoize = opts.memoize ?? false
  const fuel = opts.fuel ?? (memoize ? 0 : 500_000)
  const jitNsBySize: number[] = []
  const opsBySize: number[] = []

  for (const n of sizes) {
    const args = makeArgs(n)
    const m = memoize && session.wasmMeasureTreeMemo
      ? session.wasmMeasureTreeMemo(progHandle, args, [], fuel, reps)
      : session.wasmMeasureTree(progHandle, args, [], fuel, reps)
    if (!m || m.status !== "Done" || m.jitNs == null) return null
    jitNsBySize.push(Number(m.jitNs.toFixed(1)))
    opsBySize.push(m.ops)
  }

  // Fit scaling order from exact deterministic `ops` growth ratio when available, else from `jitNs`.
  const useOps = opsBySize[0] > 0 && opsBySize[opsBySize.length - 1] > 0
  const vSmall = Math.max(1, useOps ? opsBySize[0] : jitNsBySize[0])
  const vLarge = Math.max(1, useOps ? opsBySize[opsBySize.length - 1] : jitNsBySize[jitNsBySize.length - 1])
  const sSmall = Math.max(1, sizes[0])
  const sLarge = sizes[sizes.length - 1]
  const sizeRatio = sLarge / sSmall
  const growth = vLarge / vSmall

  let scalingOrder: NonNullable<ViewMetrics["scalingOrder"]>
  if (growth < 1.35) {
    scalingOrder = "O(1)"
  } else if (growth < sizeRatio * 0.45) {
    scalingOrder = "O(log n)"
  } else if (growth < sizeRatio * 2.3) {
    scalingOrder = "O(n)"
  } else if (growth < sizeRatio * sizeRatio * 0.45) {
    scalingOrder = "O(n log n)"
  } else if (growth > sizeRatio * sizeRatio * 3.5 && (sLarge - sSmall) >= 4) {
    scalingOrder = "O(2^n)"
  } else {
    scalingOrder = "O(n^2)"
  }

  const dN = Math.max(1, sLarge - sizes[0])
  const dNs = Math.max(0, jitNsBySize[jitNsBySize.length - 1] - jitNsBySize[0])
  const mid = jitNsBySize[Math.floor(jitNsBySize.length / 2)]

  return {
    sizes,
    jitNsBySize,
    opsBySize,
    scalingOrder,
    nsPerUnit: Number((dNs / dN).toFixed(2)),
    medianJitNs: Math.max(1, Math.round(mid)),
  }
}

/// Derive a `DispEGraph` cost function directly from hardware-calibrated nanosecond weights.
export function makeCalibratedDispCost(
  model: HardwareCostModel,
): (op: string, childCosts: number[]) => number {
  const unit = Math.max(0.25, model.wordOpNs)
  const allocRatio = Math.max(4, Math.round(model.treeAllocNs / unit))
  const applyRatio = Math.max(10, Math.round(model.tapplyNs / unit))
  const codecCost = Math.max(3, Math.round(model.natCodecPerStepNs / unit))

  return (op: string, childCosts: number[]): number => {
    const sum = childCosts.reduce((a, b) => a + b, 0)
    if (op.startsWith("var:") || op.startsWith("const:") || op === "nil" || op === "zero") return 1
    switch (op) {
      case "succ": case "cons": return 1 + Math.round(allocRatio * 0.25) + sum
      case "dl_nil": case "dl_append": return 2 + sum
      case "snoc_rev": return 3 + sum
      case "u64_add": case "u64_sub": case "u64_dbl": return 2 + sum
      case "u64_mul": return 4 + sum
      case "to:U64": case "from:U64": return codecCost + sum
      case "to:DiffList": case "from:DiffList": return Math.round(codecCost * 0.8) + sum
      case "to:SnocList": case "from:SnocList": return Math.round(codecCost * 0.8) + sum
      case "to:BinNat": case "from:BinNat": return codecCost + sum
      case "comp": case "and_pred": return 2 + sum
      case "dbl": return allocRatio + sum
      case "add": case "sub": return allocRatio * 2 + sum
      case "mul": return allocRatio * 6 + sum
      case "append": return allocRatio * 3 + sum
      case "len": return allocRatio * 2 + sum
      case "rev": return allocRatio * 8 + sum
      case "map": case "filter": return applyRatio + sum
      default: return 5 + sum
    }
  }
}

/// Derive Rust `egg 0.11` extraction weights (`EgraphWeightConfig`) directly from hardware calibration.
export function makeCalibratedEgraphWeights(model: HardwareCostModel): EgraphWeightConfig {
  const base = Math.max(0.25, model.wordOpNs)
  return {
    opWeight: 1,
    mulWeight: Math.max(2, Math.round(model.mulDivNs / base)),
    divWeight: Math.max(4, Math.round((model.mulDivNs * 2) / base)),
    ifWeight: 2,
    treeAllocWeight: Math.max(2, Math.min(20, Math.round(model.treeAllocNs / base))),
    treeEqWeight: Math.max(2, Math.min(15, Math.round(model.treeEqNs / base))),
  }
}
