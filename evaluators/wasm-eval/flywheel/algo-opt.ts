// Scaling-Guided Algorithmic Complexity-Class Upgrades (`O(2^n) -> O(n)`, `O(n^2) -> O(n)`).
//
// Uses `measureModuleMultiSize` to detect empirical complexity classes and applies
// complexity-class-dropping `FO_IR` / runtime transforms rather than only peephole cleanups:
//   1. Exponential multi-branch recursion -> O(n) / O(n*k) memoized DP (`detectMultiBranchRecursion`
//      + unboxed `WFunc` worker promotion + Cranelift per-call `CallMemo`).
//   2. Quadratic left-nested `append` recursion (e.g. naive `rev(xs) = append(rev(tl), [h])`,
//      `rev_map`, etc.) -> O(n) tail-recursive accumulator (`rewriteQuadraticAppendToAccumulator`)
//      compiled via self-TCE into a zero-stack `W.loop`.
//   3. Quadratic associative-list scan loops -> O(1)-lookup Wasm-1 linear memory
//      (`lowerAssocListToLinearMem`, covering both 2-arg `get` and 3-arg `get_or`).

import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import type { ViewMetrics } from "../../../src/opt/store.js"
import { buildWModule, instrCount, type WModule } from "./ast.js"
import {
  lowerAssocListToLinearMem,
  lowerFoModuleToWasm,
  visitU64Callees,
  visitU64Trees,
  type FoExpr,
  type FoFunc,
  type FoModule,
} from "./auto-compile.js"
import { measureModuleMultiSize, type MultiSizeProfile } from "./cost-model.js"
import { lowerUnboxedNatRegions, promoteModuleUnboxedNat, resolveNatHandles } from "./fo-layer1.js"

export type ScalingOrder = NonNullable<ViewMetrics["scalingOrder"]>

export const SCALING_RANK: Readonly<Record<ScalingOrder, number>> = {
  "O(1)": 0,
  "O(log n)": 1,
  "O(n)": 2,
  "O(n log n)": 3,
  "O(n^2)": 4,
  "O(2^n)": 5,
}

// ---- 1. Multi-Branch Exponential Recursion Detector (for Cranelift `CallMemo`)

export interface MultiBranchInfo {
  hasMultiBranch: boolean
  memoCandidates: number[]
  maxBranchFactor: number
}

function countSelfCallsInExpr(e: FoExpr, fnIdx: number): number {
  switch (e.tag) {
    case "var": case "leaf": case "const": case "trap": return 0
    case "stem": return countSelfCallsInExpr(e.a, fnIdx)
    case "not": case "fst": case "snd": case "isTag": return countSelfCallsInExpr(e.x, fnIdx)
    case "memLoad": return countSelfCallsInExpr(e.idx, fnIdx)
    case "memStore": return countSelfCallsInExpr(e.idx, fnIdx) + countSelfCallsInExpr(e.val, fnIdx) + countSelfCallsInExpr(e.body, fnIdx)
    case "fork": return countSelfCallsInExpr(e.l, fnIdx) + countSelfCallsInExpr(e.r, fnIdx)
    case "eq": return countSelfCallsInExpr(e.a, fnIdx) + countSelfCallsInExpr(e.b, fnIdx)
    case "apply": return countSelfCallsInExpr(e.f, fnIdx) + countSelfCallsInExpr(e.x, fnIdx)
    case "let": return countSelfCallsInExpr(e.val, fnIdx) + countSelfCallsInExpr(e.body, fnIdx)
    case "if":
      // Take max across branches only for mutually exclusive arms? Actually sum inside each arm
      // and take max across arms so `if (c) f(x-1) else f(x-2)` isn't falsely counted as 2-branch!
      return (
        countSelfCallsInExpr(e.cond, fnIdx) +
        Math.max(countSelfCallsInExpr(e.then, fnIdx), countSelfCallsInExpr(e.els, fnIdx))
      )
    case "triage":
      return (
        countSelfCallsInExpr(e.scrut, fnIdx) +
        Math.max(
          countSelfCallsInExpr(e.onLeaf, fnIdx),
          countSelfCallsInExpr(e.onStem, fnIdx),
          countSelfCallsInExpr(e.onFork, fnIdx),
        )
      )
    case "call": {
      let c = e.fnIdx === fnIdx ? 1 : 0
      for (const a of e.args) c += countSelfCallsInExpr(a, fnIdx)
      return c
    }
    case "u64Nat":
    case "u64Word": {
      let c = 0
      visitU64Trees(e.expr, t => { c += countSelfCallsInExpr(t, fnIdx) })
      // Count every u64Call occurrence directly (visitU64Callees deduplicates via Set)
      const countU64 = (u: typeof e.expr): number => {
        switch (u.tag) {
          case "u64Const": case "u64Var": case "u64Decode": return 0
          case "u64Dbl": case "u64Halve": case "u64Log2": case "u64Succ": case "u64Pred":
            return countU64(u.a)
          case "u64Add": case "u64Sub": case "u64Mul": case "u64Dist": case "u64Min": case "u64Max":
            return countU64(u.a) + countU64(u.b)
          case "u64Call":
            return (u.fnIdx === fnIdx ? 1 : 0) + u.args.reduce((s, a) => s + countU64(a), 0)
        }
      }
      return c + countU64(e.expr)
    }
    case "u64Bool": {
      let c = 0
      visitU64Trees(e.expr.a, t => { c += countSelfCallsInExpr(t, fnIdx) })
      visitU64Trees(e.expr.b, t => { c += countSelfCallsInExpr(t, fnIdx) })
      const cs = new Set<number>()
      visitU64Callees(e.expr.a, cs)
      visitU64Callees(e.expr.b, cs)
      if (cs.has(fnIdx)) c += 1
      return c
    }
  }
}

/// Detect pure (`memWords == 0`) recursive functions with `>= 2` simultaneous recursive self-calls
/// on a single path (e.g. `fib`, `binom`, tree DP) and arity `<= 3` eligible for Cranelift `CallMemo`.
export function detectMultiBranchRecursion(mod: FoModule): MultiBranchInfo {
  if (mod.memWords && mod.memWords > 0) {
    return { hasMultiBranch: false, memoCandidates: [], maxBranchFactor: 0 }
  }
  const memoCandidates: number[] = []
  let maxBranchFactor = 0
  for (let i = 0; i < mod.fns.length; i++) {
    const fn = mod.fns[i]
    if (fn.params.length === 0 || fn.params.length > 3) continue
    const branches = countSelfCallsInExpr(fn.body, i)
    if (branches > maxBranchFactor) maxBranchFactor = branches
    if (branches >= 2) memoCandidates.push(i)
  }
  return {
    hasMultiBranch: memoCandidates.length > 0,
    memoCandidates,
    maxBranchFactor,
  }
}

// ---- 2. Quadratic Left-Nested `append` Recursion -> O(n) Tail-Recursive Accumulator

function isVarName(e: FoExpr, name: string): boolean {
  return e.tag === "var" && e.name === name
}

function isFstVar(e: FoExpr, name: string): boolean {
  return e.tag === "fst" && isVarName(e.x, name)
}

function isSndVar(e: FoExpr, name: string): boolean {
  return e.tag === "snd" && isVarName(e.x, name)
}

function isLeafExpr(e: FoExpr): boolean {
  return e.tag === "leaf" || (e.tag === "const" && !!e.dag && e.dag.length === 1 && e.dag[0] === 0)
}

function moduleInstrCount(m: WModule): number {
  return m.fns.reduce((sum, f) => sum + instrCount(f), 0)
}

function exprCallsFn(e: FoExpr, target: number): boolean {
  return countSelfCallsInExpr(e, target) > 0
}

function substVar(e: FoExpr, from: string, to: FoExpr): FoExpr {
  switch (e.tag) {
    case "var": return e.name === from ? to : e
    case "leaf": case "const": case "trap": return e
    case "stem": return { tag: "stem", a: substVar(e.a, from, to) }
    case "not": return { tag: "not", x: substVar(e.x, from, to) }
    case "fst": return { tag: "fst", x: substVar(e.x, from, to) }
    case "snd": return { tag: "snd", x: substVar(e.x, from, to) }
    case "isTag": return { tag: "isTag", target: e.target, x: substVar(e.x, from, to) }
    case "fork": return { tag: "fork", l: substVar(e.l, from, to), r: substVar(e.r, from, to) }
    case "eq": return { tag: "eq", a: substVar(e.a, from, to), b: substVar(e.b, from, to) }
    case "apply": return { tag: "apply", f: substVar(e.f, from, to), x: substVar(e.x, from, to) }
    case "call": return { tag: "call", fnIdx: e.fnIdx, args: e.args.map(a => substVar(a, from, to)) }
    case "if": return { tag: "if", cond: substVar(e.cond, from, to), then: substVar(e.then, from, to), els: substVar(e.els, from, to) }
    case "let":
      return { tag: "let", name: e.name, val: substVar(e.val, from, to), body: e.name === from ? e.body : substVar(e.body, from, to) }
    case "triage":
      return {
        ...e,
        scrut: substVar(e.scrut, from, to),
        onLeaf: substVar(e.onLeaf, from, to),
        onStem: e.stemVar === from ? e.onStem : substVar(e.onStem, from, to),
        onFork: (e.forkL === from || e.forkR === from) ? e.onFork : substVar(e.onFork, from, to),
      }
    case "memLoad": return { tag: "memLoad", idx: substVar(e.idx, from, to) }
    case "memStore": return { tag: "memStore", idx: substVar(e.idx, from, to), val: substVar(e.val, from, to), body: substVar(e.body, from, to) }
    case "u64Nat": case "u64Word": case "u64Bool": return e
  }
}

/// Detect an associative list-append peer function `app(a, b)`:
///   `if (isTag(0, a)) b else fork(fst(a), app(snd(a), b))`
/// or `triage(a, b, ..., {h, tl} => fork(h, app(tl, b)))`.
function isListAppendPeer(fn: FoFunc, fnIdx: number): boolean {
  if (fn.params.length !== 2) return false
  const [a, b] = fn.params
  const body = fn.body
  if (body.tag === "if") {
    if (body.cond.tag !== "isTag" || body.cond.target !== 0 || !isVarName(body.cond.x, a)) return false
    if (!isVarName(body.then, b)) return false
    if (body.els.tag !== "fork" || !isFstVar(body.els.l, a)) return false
    const rec = body.els.r
    return (
      rec.tag === "call" &&
      rec.fnIdx === fnIdx &&
      rec.args.length === 2 &&
      isSndVar(rec.args[0], a) &&
      isVarName(rec.args[1], b)
    )
  }
  if (body.tag === "triage") {
    if (!isVarName(body.scrut, a) || !isVarName(body.onLeaf, b)) return false
    if (body.onFork.tag !== "fork" || !isVarName(body.onFork.l, body.forkL)) return false
    const rec = body.onFork.r
    return (
      rec.tag === "call" &&
      rec.fnIdx === fnIdx &&
      rec.args.length === 2 &&
      isVarName(rec.args[0], body.forkR) &&
      isVarName(rec.args[1], b)
    )
  }
  return false
}

/// Rewrite quadratic left-nested `append` list recursion in `FO_IR`:
///   `f(nil) = nil; f(cons(h, tl)) = app(f(tl), rhs)`
/// into an O(n) tail-recursive accumulator:
///   `f(xs) = f_acc(xs, nil)`
///   `f_acc(nil, acc) = acc`
///   `f_acc(cons(h, tl), acc) = f_acc(tl, cons(elem, acc))`  (when `rhs = cons(elem, nil)`)
///                          or `f_acc(tl, app(rhs, acc))`    (general associative append).
/// Returns `null` if no function in `mod` matches the quadratic-append pattern.
export function rewriteQuadraticAppendToAccumulator(mod: FoModule): FoModule | null {
  const appendPeers = new Set<number>()
  for (let i = 0; i < mod.fns.length; i++) {
    if (isListAppendPeer(mod.fns[i], i)) appendPeers.add(i)
  }
  if (appendPeers.size === 0) return null

  const newFns: FoFunc[] = mod.fns.map(f => ({ ...f }))
  let changed = false

  for (let i = 0; i < mod.fns.length; i++) {
    if (appendPeers.has(i)) continue
    const fn = mod.fns[i]
    if (fn.params.length === 0 || fn.params.length > 3) continue
    const xs = fn.params[0]
    const restParams = fn.params.slice(1)

    // Helper: check if `step` is `call(appIdx, [call(i, [tlExpr, ...restParams]), rhs])`
    const matchStep = (
      step: FoExpr,
      isTl: (e: FoExpr) => boolean,
    ): { appIdx: number; rhs: FoExpr } | null => {
      if (step.tag !== "call" || !appendPeers.has(step.fnIdx) || step.args.length !== 2) return null
      const [lhs, rhs] = step.args
      if (lhs.tag !== "call" || lhs.fnIdx !== i || lhs.args.length !== fn.params.length) return null
      if (!isTl(lhs.args[0])) return null
      for (let k = 1; k < fn.params.length; k++) {
        if (!isVarName(lhs.args[k], fn.params[k])) return null
      }
      if (exprCallsFn(rhs, i)) return null
      return { appIdx: step.fnIdx, rhs }
    }

    const body = fn.body
    const accName = "__acc"
    const workerIdx = newFns.length

    // Case 1: `if (isTag(0, xs)) { leaf } else { app(f(snd(xs), ...), rhs) }`
    if (
      body.tag === "if" &&
      body.cond.tag === "isTag" &&
      body.cond.target === 0 &&
      isVarName(body.cond.x, xs) &&
      isLeafExpr(body.then)
    ) {
      const m = matchStep(body.els, e => isSndVar(e, xs))
      if (!m) continue
      const nextAcc: FoExpr =
        m.rhs.tag === "fork" && isLeafExpr(m.rhs.r)
          ? { tag: "fork", l: m.rhs.l, r: { tag: "var", name: accName } }
          : { tag: "call", fnIdx: m.appIdx, args: [m.rhs, { tag: "var", name: accName }] }
      const workerFn: FoFunc = {
        name: `${fn.name}_acc`,
        params: [...fn.params, accName],
        body: {
          tag: "if",
          cond: { tag: "isTag", target: 0, x: { tag: "var", name: xs } },
          then: { tag: "var", name: accName },
          els: {
            tag: "call",
            fnIdx: workerIdx,
            args: [
              { tag: "snd", x: { tag: "var", name: xs } },
              ...restParams.map(p => ({ tag: "var" as const, name: p })),
              nextAcc,
            ],
          },
        },
      }
      newFns.push(workerFn)
      newFns[i] = {
        ...fn,
        body: {
          tag: "call",
          fnIdx: workerIdx,
          args: [
            ...fn.params.map(p => ({ tag: "var" as const, name: p })),
            { tag: "leaf" },
          ],
        },
      }
      changed = true
      continue
    }

    // Case 2: `triage(xs, leaf, ..., {h, tl} => app(f(tl, ...), rhs))`
    if (body.tag === "triage" && isVarName(body.scrut, xs) && isLeafExpr(body.onLeaf)) {
      const m = matchStep(body.onFork, e => isVarName(e, body.forkR))
      if (!m) continue
      const rhsClean = substVar(m.rhs, body.forkL, { tag: "var", name: body.forkL })
      const nextAcc: FoExpr =
        rhsClean.tag === "fork" && isLeafExpr(rhsClean.r)
          ? { tag: "fork", l: rhsClean.l, r: { tag: "var", name: accName } }
          : { tag: "call", fnIdx: m.appIdx, args: [rhsClean, { tag: "var", name: accName }] }
      const workerFn: FoFunc = {
        name: `${fn.name}_acc`,
        params: [...fn.params, accName],
        body: {
          tag: "triage",
          scrut: { tag: "var", name: xs },
          onLeaf: { tag: "var", name: accName },
          stemVar: body.stemVar,
          onStem: { tag: "var", name: accName },
          forkL: body.forkL,
          forkR: body.forkR,
          onFork: {
            tag: "call",
            fnIdx: workerIdx,
            args: [
              { tag: "var", name: body.forkR },
              ...restParams.map(p => ({ tag: "var" as const, name: p })),
              nextAcc,
            ],
          },
        },
      }
      newFns.push(workerFn)
      newFns[i] = {
        ...fn,
        body: {
          tag: "call",
          fnIdx: workerIdx,
          args: [
            ...fn.params.map(p => ({ tag: "var" as const, name: p })),
            { tag: "leaf" },
          ],
        },
      }
      changed = true
    }
  }

  return changed ? { ...mod, fns: newFns } : null
}

// ---- 3. Unified Scaling-Guided Complexity-Class Optimizer

export type AlgoTransformKind =
  | "none"
  | "quadratic-append-accumulator"
  | "linear-memory-table"
  | "unboxed-memo-dp"
  | "memo-dp"

export interface AlgoOptReport {
  specName: string
  transformed: boolean
  transformKind: AlgoTransformKind
  before: MultiSizeProfile
  after: MultiSizeProfile
  complexityDropped: boolean
  speedupAtMaxSize: number
  foModule: FoModule
  wasmModule: WModule
  memoize: boolean
  opsBefore: number
  opsAfter: number
}

/// Measure baseline multi-size asymptotic scaling, try applicable complexity-class-dropping
/// transforms (quadratic-append -> O(n) accumulator, assoc-list -> O(1) linear memory,
/// multi-branch recursion -> unboxed + memoized O(n) DP), validate exact output parity,
/// and accept the best complexity-dropping candidate.
export function optimizeAlgorithmicComplexity(
  session: WasmEvalSession,
  specName: string,
  baseFo: FoModule,
  makeArgs: (n: number) => number[],
  opts: {
    sizes?: readonly number[]
    reps?: number
    fuel?: number
    allowUnbox?: boolean
  } = {},
): AlgoOptReport | null {
  const sizes = opts.sizes ?? [8, 24, 64]
  const reps = opts.reps ?? 15
  const fuel = opts.fuel ?? 2_000_000
  const baseWasm = lowerFoModuleToWasm(baseFo)
  const baseProg = buildWModule(session, baseWasm)
  const before = measureModuleMultiSize(session, baseProg, makeArgs, { sizes, reps, fuel })
  if (!before) return null

  const opsBefore = moduleInstrCount(baseWasm)
  // Sample exact reference answers at first two sizes for parity validation
  const refOutputs: number[] = []
  for (const n of sizes.slice(0, 2)) {
    const m = session.wasmMeasureTree(baseProg, makeArgs(n), [], fuel, 1)
    if (!m || m.status !== "Done") return null
    refOutputs.push(m.valueHandle)
  }

  const verifyParity = (prog: number, memoize: boolean): boolean => {
    for (let i = 0; i < refOutputs.length; i++) {
      const args = makeArgs(sizes[i])
      const m = memoize && session.wasmMeasureTreeMemo
        ? session.wasmMeasureTreeMemo(prog, args, [], 0, 1)
        : session.wasmMeasureTree(prog, args, [], fuel, 1)
      if (!m || m.status !== "Done" || m.valueHandle !== refOutputs[i]) return false
    }
    return true
  }

  interface Candidate {
    kind: AlgoTransformKind
    foModule: FoModule
    wasmModule: WModule
    memoize: boolean
    profile: MultiSizeProfile
  }
  const candidates: Candidate[] = []

  // Candidate 1: Quadratic left-append recursion -> O(n) tail-recursive accumulator
  const accFo = rewriteQuadraticAppendToAccumulator(baseFo)
  if (accFo) {
    const accWasm = lowerFoModuleToWasm(accFo)
    const accProg = buildWModule(session, accWasm)
    if (verifyParity(accProg, false)) {
      const prof = measureModuleMultiSize(session, accProg, makeArgs, { sizes, reps, fuel })
      if (prof) {
        candidates.push({
          kind: "quadratic-append-accumulator",
          foModule: accFo,
          wasmModule: accWasm,
          memoize: false,
          profile: prof,
        })
      }
    }
  }

  // Candidate 2: Assoc-list scan loop -> O(1)-lookup Wasm-1 linear memory
  const memFo = lowerAssocListToLinearMem(baseFo)
  if (memFo) {
    const memWasm = lowerFoModuleToWasm(memFo)
    const memProg = buildWModule(session, memWasm)
    if (verifyParity(memProg, false)) {
      const prof = measureModuleMultiSize(session, memProg, makeArgs, { sizes, reps, fuel })
      if (prof) {
        candidates.push({
          kind: "linear-memory-table",
          foModule: memFo,
          wasmModule: memWasm,
          memoize: false,
          profile: prof,
        })
      }
    }
  }

  // Candidate 3: Multi-branch recursion -> Cranelift CallMemo (optionally with unboxed WFunc worker!)
  const mb = detectMultiBranchRecursion(baseFo)
  if (mb.hasMultiBranch) {
    // 3a: Pure tree CallMemo
    if (verifyParity(baseProg, true)) {
      const prof = measureModuleMultiSize(session, baseProg, makeArgs, { sizes, reps, fuel: 0, memoize: true })
      if (prof) {
        candidates.push({
          kind: "memo-dp",
          foModule: baseFo,
          wasmModule: baseWasm,
          memoize: true,
          profile: prof,
        })
      }
    }
    // 3b: Unboxed WFunc worker + CallMemo
    if (opts.allowUnbox !== false) {
      const natHandles = resolveNatHandles(session)
      const u64Res = lowerUnboxedNatRegions(baseFo, { natHandles })
      const prom = promoteModuleUnboxedNat(u64Res.module)
      if (prom.promoted) {
        const uWasm = lowerFoModuleToWasm(prom.module)
        const uProg = buildWModule(session, uWasm)
        if (verifyParity(uProg, true)) {
          const prof = measureModuleMultiSize(session, uProg, makeArgs, { sizes, reps, fuel: 0, memoize: true })
          if (prof) {
            candidates.push({
              kind: "unboxed-memo-dp",
              foModule: prom.module,
              wasmModule: uWasm,
              memoize: true,
              profile: prof,
            })
          }
        }
      }
    }
  }

  // Pick the candidate with lowest complexity class, breaking ties by lowest max-size JIT latency
  const baseMaxNs = before.jitNsBySize[before.jitNsBySize.length - 1]
  let best: Candidate | null = null
  for (const c of candidates) {
    const cRank = SCALING_RANK[c.profile.scalingOrder]
    const bRank = SCALING_RANK[before.scalingOrder]
    const cMaxNs = c.profile.jitNsBySize[c.profile.jitNsBySize.length - 1]
    const beatsBase = cRank < bRank || (cRank === bRank && cMaxNs < baseMaxNs * 0.85)
    if (!beatsBase) continue
    if (!best) {
      best = c
    } else {
      const bestRank = SCALING_RANK[best.profile.scalingOrder]
      const bestMaxNs = best.profile.jitNsBySize[best.profile.jitNsBySize.length - 1]
      if (cRank < bestRank || (cRank === bestRank && cMaxNs < bestMaxNs)) {
        best = c
      }
    }
  }

  if (!best) {
    return {
      specName,
      transformed: false,
      transformKind: "none",
      before,
      after: before,
      complexityDropped: false,
      speedupAtMaxSize: 1,
      foModule: baseFo,
      wasmModule: baseWasm,
      memoize: false,
      opsBefore,
      opsAfter: opsBefore,
    }
  }

  const afterMaxNs = best.profile.jitNsBySize[best.profile.jitNsBySize.length - 1]
  return {
    specName,
    transformed: true,
    transformKind: best.kind,
    before,
    after: best.profile,
    complexityDropped: SCALING_RANK[best.profile.scalingOrder] < SCALING_RANK[before.scalingOrder],
    speedupAtMaxSize: baseMaxNs / Math.max(1e-6, afterMaxNs),
    foModule: best.foModule,
    wasmModule: best.wasmModule,
    memoize: best.memoize,
    opsBefore,
    opsAfter: moduleInstrCount(best.wasmModule),
  }
}
