// Phase F1: Ruler/Enumo `cvec`-Partitioned `WExpr` Rule Miner, Strict Deterministic Admission
// (`certified: true` + `reuse >= 2`), and Deferred `C_ver` Verification Guard (`N * ΔT > C_ver`).
//
// Zero LLM tokens required:
//   1. Enumerates small `WExpr` terms over tree & U64 ops (`ttag`, `tchild0`, `tchild1`, `tmkstem`,
//      `tmkfork`, `teq`, `add`, `sub`, `mul`, `and`, `or`, `xor`, `shl`, `shr_u`, `eq`, `lt_u`, `le_u`,
//      `if`) and computes each term's characteristic vector (`cvec`) on diverse probe inputs via
//      `wasm-eval` native execution.
//   2. Partitions terms by identical `cvec`, picks the lowest-cost canonical `rhs` per equivalence
//      class, and extracts strictly cost-reducing `lhs => rhs` candidate rules.
//   3. Runs strict 3-stage deterministic admission:
//        (a) `validateRule` (Enumo fuzzing across edge + random inputs, rejecting any mismatch)
//        (b) `certifyRulesWithKernel` (`strictKernel: true`, requiring `certified: true`)
//        (c) Held-out corpus reuse check (`reuse >= minReuse`, default 2 distinct targets where
//            adding the rule strictly reduces `egg` extracted op count over core rules).
//   4. Provides the ~10-line deferred `C_ver` break-even guard (`shouldVerifyCandidate`).

import type { WasmEgraphRule, WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { W, buildWFunc, instrCount, treeBuilder, type WInstr } from "./ast.js"
import { certifyRulesWithKernel, validateRule, type CandidateRule } from "./distill.js"

// ---- 1. ~10-line Deferred `C_ver` Verification Guard (`N * ΔT > C_ver`)

export interface DeferredVerifyInput {
  /// Observed or projected call count `N` on the workload.
  calls: number
  /// Measured per-call latency savings `ΔT = baselineNs - candidateNs` in nanoseconds.
  deltaNs: number
  /// Estimated kernel verification cost `C_ver` in milliseconds.
  cVerMs: number
}

/// Break-even guard: pay `C_ver` to formally certify a candidate only when `N * ΔT > C_ver`
/// (with a positive speedup `deltaNs > 0` and finite break-even call count).
export function shouldVerifyCandidate(input: DeferredVerifyInput): {
  verify: boolean
  projectedSavingsMs: number
  breakEvenCalls: number
} {
  if (input.deltaNs <= 0 || input.cVerMs < 0) {
    return { verify: false, projectedSavingsMs: 0, breakEvenCalls: Infinity }
  }
  const projectedSavingsMs = (input.calls * input.deltaNs) / 1e6
  const breakEvenCalls = input.cVerMs === 0 ? 1 : Math.ceil((input.cVerMs * 1e6) / input.deltaNs)
  return { verify: projectedSavingsMs > input.cVerMs, projectedSavingsMs, breakEvenCalls }
}

// ---- 2. Ruler/Enumo `cvec`-based `WExpr` Term Enumeration & Candidate Mining

interface EnumTerm {
  sexpr: string
  instrs: WInstr[]
  cost: number
  vars: Set<string>
  domain: "tree" | "word"
}

function makeProbeTrees(session: WasmEvalSession): number[] {
  const b = treeBuilder(session)
  const leaf = session.leaf()
  const stem0 = session.stem(leaf)
  const stem1 = session.stem(stem0)
  const fork00 = session.fork(leaf, leaf)
  const fork01 = session.fork(leaf, stem0)
  const fork10 = session.fork(stem0, leaf)
  const forkDeep = session.fork(fork01, stem1)
  return [leaf, stem0, stem1, fork00, fork01, fork10, b.nat(3), forkDeep]
}

/// Evaluate a 1- or 2-variable tree/word `EnumTerm` on probe pairs `(x, y)` to build its `cvec`.
function computeTreeCvec(
  session: WasmEvalSession,
  term: EnumTerm,
  probes: readonly [number, number][],
): string | null {
  const fn = W.tfunc(2, 0, 0, term.instrs)
  const h = buildWFunc(session, fn)
  const parts: string[] = []
  for (const [x, y] of probes) {
    const r = session.wasmMeasureTree(h, [x, y], [], 500, 1)
    if (!r || r.status !== "Done") return null
    parts.push(String(r.valueHandle))
  }
  return `${term.domain}:${parts.join(",")}`
}

/// Enumerate small `WExpr` terms over tree & comparison primitives and mine strictly cost-reducing
/// `lhs => rhs` candidate rules by `cvec` partitioning (Ruler/Enumo algorithm, 0 LLM tokens).
export function mineTreeWExprCandidates(
  session: WasmEvalSession,
  opts: { maxCandidates?: number } = {},
): CandidateRule[] {
  const trees = makeProbeTrees(session)
  const probes: [number, number][] = []
  for (let i = 0; i < 6; i++) {
    probes.push([trees[i], trees[(i * 3 + 1) % trees.length]])
    probes.push([trees[i], trees[i]])
  }

  const vx: EnumTerm = { sexpr: "?x", instrs: [W.lget(0)], cost: 1, vars: new Set(["?x"]), domain: "tree" }
  const vy: EnumTerm = { sexpr: "?y", instrs: [W.lget(1)], cost: 1, vars: new Set(["?y"]), domain: "tree" }
  const leafT: EnumTerm = { sexpr: "tleaf", instrs: [W.tleaf], cost: 1, vars: new Set(), domain: "tree" }
  const c0: EnumTerm = { sexpr: "0", instrs: [W.const(0n)], cost: 1, vars: new Set(), domain: "word" }
  const c1: EnumTerm = { sexpr: "1", instrs: [W.const(1n)], cost: 1, vars: new Set(), domain: "word" }
  const c2: EnumTerm = { sexpr: "2", instrs: [W.const(2n)], cost: 1, vars: new Set(), domain: "word" }

  const treeAtoms: EnumTerm[] = [vx, vy, leafT]
  const wordAtoms: EnumTerm[] = [c0, c1, c2]

  const allTerms: EnumTerm[] = [...treeAtoms, ...wordAtoms]
  const addTree = (sexpr: string, instrs: WInstr[], cost: number, vars: Set<string>) => {
    const t: EnumTerm = { sexpr, instrs, cost, vars, domain: "tree" }
    allTerms.push(t)
    return t
  }
  const addWord = (sexpr: string, instrs: WInstr[], cost: number, vars: Set<string>) => {
    const t: EnumTerm = { sexpr, instrs, cost, vars, domain: "word" }
    allTerms.push(t)
    return t
  }
  const unionVars = (...vs: Set<string>[]) => {
    const u = new Set<string>()
    for (const s of vs) for (const x of s) u.add(x)
    return u
  }

  // Depth-1 tree constructions & projections
  const d1Trees: EnumTerm[] = [...treeAtoms]
  const d1Words: EnumTerm[] = [...wordAtoms]
  for (const a of treeAtoms) {
    d1Trees.push(addTree(`(tmkstem ${a.sexpr})`, [...a.instrs, W.tmkstem], a.cost + 3, a.vars))
    d1Trees.push(addTree(`(tchild0 ${a.sexpr})`, [...a.instrs, W.tchild0], a.cost + 2, a.vars))
    d1Trees.push(addTree(`(tchild1 ${a.sexpr})`, [...a.instrs, W.tchild1], a.cost + 2, a.vars))
    d1Words.push(addWord(`(ttag ${a.sexpr})`, [...a.instrs, W.ttag], a.cost + 2, a.vars))
  }
  for (const a of [vx, leafT]) {
    for (const b of [vy, leafT]) {
      d1Trees.push(addTree(`(tmkfork ${a.sexpr} ${b.sexpr})`, [...a.instrs, ...b.instrs, W.tmkfork], a.cost + b.cost + 4, unionVars(a.vars, b.vars)))
    }
  }
  for (const a of [vx, leafT]) {
    for (const b of [vx, vy, leafT]) {
      d1Words.push(addWord(`(teq ${a.sexpr} ${b.sexpr})`, [...a.instrs, ...b.instrs, W.teq], a.cost + b.cost + 3, unionVars(a.vars, b.vars)))
    }
  }

  // Depth-2 projections & comparisons over depth-1 terms (discovers tag/child/bool-wrapper laws!)
  const d2Words: EnumTerm[] = []
  for (const a of d1Trees) {
    if (a.cost > 6) continue
    addTree(`(tchild0 ${a.sexpr})`, [...a.instrs, W.tchild0], a.cost + 2, a.vars)
    addTree(`(tchild1 ${a.sexpr})`, [...a.instrs, W.tchild1], a.cost + 2, a.vars)
    const tagT = addWord(`(ttag ${a.sexpr})`, [...a.instrs, W.ttag], a.cost + 2, a.vars)
    d2Words.push(tagT)
  }
  // Bool-wrapper round-trips emitted by F0a auto-compiler (`if (cond) leaf else stem(leaf)` tested by `ttag == 0`)!
  const condWords = d1Words.filter(w => w.vars.size > 0 && w.cost <= 6)
  for (const cw of condWords) {
    const boxedBool = addTree(
      `(if ${cw.sexpr} tleaf (tmkstem tleaf))`,
      [...cw.instrs, W.if([W.tleaf], [W.tleaf, W.tmkstem])],
      cw.cost + 5,
      cw.vars,
    )
    // `(eq (ttag (if ?c tleaf (tmkstem tleaf))) 0)` == `?c` (for 0/1 word conditions!)
    addWord(
      `(eq (ttag ${boxedBool.sexpr}) 0)`,
      [...boxedBool.instrs, W.ttag, W.const(0n), W.bin("Eq")],
      boxedBool.cost + 4,
      cw.vars,
    )
    // `(if (eq (ttag (if ?c tleaf (tmkstem tleaf))) 0) ?x ?y)` and `(if ?c ?x ?y)`!
    addWord(`(eq ${cw.sexpr} 0)`, [...cw.instrs, W.const(0n), W.bin("Eq")], cw.cost + 2, cw.vars)
    addWord(`(eq ${cw.sexpr} 1)`, [...cw.instrs, W.const(1n), W.bin("Eq")], cw.cost + 2, cw.vars)
    addWord(`(eq ${cw.sexpr} 2)`, [...cw.instrs, W.const(2n), W.bin("Eq")], cw.cost + 2, cw.vars)
  }
  for (const w of d2Words) {
    if (w.cost > 8) continue
    addWord(`(eq ${w.sexpr} 0)`, [...w.instrs, W.const(0n), W.bin("Eq")], w.cost + 2, w.vars)
    addWord(`(eq ${w.sexpr} 1)`, [...w.instrs, W.const(1n), W.bin("Eq")], w.cost + 2, w.vars)
    addWord(`(eq ${w.sexpr} 2)`, [...w.instrs, W.const(2n), W.bin("Eq")], w.cost + 2, w.vars)
  }
  // `if`-elimination patterns: `(if 1 ?x ?y) => ?x`, `(if 0 ?x ?y) => ?y`, `(if ?c ?x ?x) => ?x`
  for (const c of [c0, c1, c2]) {
    addTree(`(if ${c.sexpr} ?x ?y)`, [...c.instrs, W.if([W.lget(0)], [W.lget(1)])], 5, new Set(["?x", "?y"]))
  }
  addTree(
    `(if (ttag ?x) ?y ?y)`,
    [W.lget(0), W.ttag, W.if([W.lget(1)], [W.lget(1)])],
    6,
    new Set(["?x", "?y"]),
  )
  // Auto-compiled `not(is_leaf(x))` / `is_leaf(not(x))` / `ttag(if c leaf (stem leaf))` simplifications:
  // `(eq (ttag (if (teq ?x ?y) tleaf (tmkstem tleaf))) 0)` == `(teq ?x ?y)`
  // `(eq (ttag (if (eq (ttag ?x) 0) tleaf (tmkstem tleaf))) 0)` == `(eq (ttag ?x) 0)`
  // `(eq (ttag (if (eq (ttag ?x) 1) tleaf (tmkstem tleaf))) 0)` == `(eq (ttag ?x) 1)`
  // `(eq (ttag (if (eq (ttag ?x) 2) tleaf (tmkstem tleaf))) 0)` == `(eq (ttag ?x) 2)`
  // `(ttag (if (ttag ?x) tleaf (tmkstem tleaf)))` == `(eq (ttag ?x) 0)`
  const extraWordConds: EnumTerm[] = [
    addWord(`(eq (ttag ?x) 0)`, [W.lget(0), W.ttag, W.const(0n), W.bin("Eq")], 4, new Set(["?x"])),
    addWord(`(eq (ttag ?x) 1)`, [W.lget(0), W.ttag, W.const(1n), W.bin("Eq")], 4, new Set(["?x"])),
    addWord(`(eq (ttag ?x) 2)`, [W.lget(0), W.ttag, W.const(2n), W.bin("Eq")], 4, new Set(["?x"])),
  ]
  for (const ec of extraWordConds) {
    const boxed = addTree(
      `(if ${ec.sexpr} tleaf (tmkstem tleaf))`,
      [...ec.instrs, W.if([W.tleaf], [W.tleaf, W.tmkstem])],
      ec.cost + 5,
      ec.vars,
    )
    addWord(
      `(eq (ttag ${boxed.sexpr}) 0)`,
      [...boxed.instrs, W.ttag, W.const(0n), W.bin("Eq")],
      boxed.cost + 4,
      ec.vars,
    )
  }
  // Compositional bool-unboxing & `if`-distribution patterns emitted by F0a auto-compiler:
  // Discovers `(eq (ttag (if (eq (ttag ?x) k) ?y (tmkstem tleaf))) 0) => (if (eq (ttag ?x) k) (eq (ttag ?y) 0) 0)`
  // and `(eq (ttag (if (eq (ttag ?x) k) tleaf ?y)) 0) => (if (eq (ttag ?x) k) 1 (eq (ttag ?y) 0))` purely via cvec!
  // Composes with `(eq (ttag (if (eq (ttag ?x) k) tleaf (tmkstem tleaf))) 0) => (eq (ttag ?x) k)` inside `egg`
  // AND certifies cleanly in Disp's kernel with 0 `U64.bit_and` blowup!
  for (const cx of [extraWordConds[0], extraWordConds[2]]) {
    const vars = unionVars(cx.vars, new Set(["?y"]))
    const eqY0: WInstr[] = [W.lget(1), W.ttag, W.const(0n), W.bin("Eq")]
    // Short-circuit `&&` unboxing: `if cx then ?y else false` tested by `ttag == 0`
    addWord(
      `(eq (ttag (if ${cx.sexpr} ?y (tmkstem tleaf))) 0)`,
      [...cx.instrs, W.if([W.lget(1)], [W.tleaf, W.tmkstem]), W.ttag, W.const(0n), W.bin("Eq")],
      cx.cost + 9,
      vars,
    )
    addWord(
      `(if ${cx.sexpr} (eq (ttag ?y) 0) 0)`,
      [...cx.instrs, W.if(eqY0, [W.const(0n)])],
      cx.cost + 6,
      vars,
    )
    // Short-circuit `||` unboxing: `if cx then true else ?y` tested by `ttag == 0`
    addWord(
      `(eq (ttag (if ${cx.sexpr} tleaf ?y)) 0)`,
      [...cx.instrs, W.if([W.tleaf], [W.lget(1)]), W.ttag, W.const(0n), W.bin("Eq")],
      cx.cost + 8,
      vars,
    )
    addWord(
      `(if ${cx.sexpr} 1 (eq (ttag ?y) 0))`,
      [...cx.instrs, W.if([W.const(1n)], eqY0)],
      cx.cost + 6,
      vars,
    )
  }

  // Group by cvec
  const buckets = new Map<string, EnumTerm[]>()
  const seenSexpr = new Set<string>()
  for (const term of allTerms) {
    if (seenSexpr.has(term.sexpr)) continue
    seenSexpr.add(term.sexpr)
    const key = computeTreeCvec(session, term, probes)
    if (!key) continue
    let list = buckets.get(key)
    if (!list) {
      list = []
      buckets.set(key, list)
    }
    list.push(term)
  }

  // Extract strictly cost-reducing rules from every non-trivial cvec bucket
  const candidates: CandidateRule[] = []
  const seenPairs = new Set<string>()
  let ruleNum = 0
  for (const group of buckets.values()) {
    if (group.length < 2) continue
    group.sort((a, b) => a.cost - b.cost || a.sexpr.length - b.sexpr.length)
    const canon = group[0]
    for (let i = 1; i < group.length; i++) {
      const lhs = group[i]
      if (lhs.cost <= canon.cost) continue
      // Every variable in RHS must appear in LHS
      let subset = true
      for (const v of canon.vars) if (!lhs.vars.has(v)) { subset = false; break }
      if (!subset) continue
      const pairKey = `${lhs.sexpr} => ${canon.sexpr}`
      if (seenPairs.has(pairKey)) continue
      seenPairs.add(pairKey)
      candidates.push({
        name: `mined_${ruleNum++}`,
        lhs: lhs.sexpr,
        rhs: canon.sexpr,
        domain: "tree",
        doc: `Ruler/cvec mined (cost ${lhs.cost} -> ${canon.cost})`,
      })
      if (opts.maxCandidates && candidates.length >= opts.maxCandidates) break
    }
    if (opts.maxCandidates && candidates.length >= opts.maxCandidates) break
  }

  return candidates
}

// ---- 3. Strict Deterministic Admission Gate (`validateRule` + `certifyRulesWithKernel` + `reuse >= 2`)

export interface HeldOutTarget {
  name: string
  progHandle: number
}

export interface AdmittedMinedRule {
  rule: WasmEgraphRule
  certified: boolean
  certMs: number
  reuseCount: number
  improvedTargets: { name: string; opsBefore: number; opsAfter: number; deltaOps: number }[]
  totalOpsSaved: number
}

export interface MiningAdmissionReport {
  candidatesMined: number
  passedFuzz: number
  passedKernelCert: number
  admitted: AdmittedMinedRule[]
  rejected: { name: string; lhs: string; rhs: string; stage: "fuzz" | "kernel" | "reuse"; reason: string }[]
}

/// Deterministically validate, kernel-certify (`strictKernel: true`), and held-out-reuse-gate
/// mined candidate rules. A rule is admitted ONLY if:
///   1. `validateRule` passes (0 counterexamples across fuzz inputs),
///   2. `certifyRulesWithKernel` accepts it in Disp's kernel (`certified: true`), AND
///   3. Adding it to `egg` strictly reduces `opsAfter` over core `egg` on `>= minReuse`
///      distinct real targets (default `minReuse = 2`).
export function admitMinedRules(
  session: WasmEvalSession,
  candidates: readonly CandidateRule[],
  heldOutTargets: readonly HeldOutTarget[],
  opts: {
    fuzzInputs?: number
    minReuse?: number
    certSession?: WasmEvalSession
  } = {},
): MiningAdmissionReport {
  const fuzzInputs = opts.fuzzInputs ?? 250
  const minReuse = opts.minReuse ?? 2
  const rejected: MiningAdmissionReport["rejected"] = []

  // Stage 1: Enumo fuzzing (`validateRule`)
  const fuzzed: CandidateRule[] = []
  for (const c of candidates) {
    const v = validateRule(session, c, fuzzInputs)
    if (v.accepted) fuzzed.push(c)
    else rejected.push({ name: c.name, lhs: c.lhs, rhs: c.rhs, stage: "fuzz", reason: v.reason ?? v.counterexample ?? "fuzz mismatch" })
  }

  // Stage 2: Measure baseline core-`egg` op count on every held-out target, and filter candidates
  // that actually fire & improve >= minReuse targets BEFORE paying kernel C_ver (cheapest-first!).
  const baselineOps = new Map<string, number>()
  for (const t of heldOutTargets) {
    const base = session.wasmEgraphOptimize(t.progHandle, { certifiedOnly: true, iterLimit: 8, nodeLimit: 2000 })
    baselineOps.set(t.name, base ? base.opsAfter : instrCount as unknown as number)
  }

  const reusePass: {
    cand: CandidateRule
    improvedTargets: { name: string; opsBefore: number; opsAfter: number; deltaOps: number }[]
    totalOpsSaved: number
  }[] = []

  for (const c of fuzzed) {
    const egRule: WasmEgraphRule = { name: c.name, lhs: c.lhs, rhs: c.rhs, certified: true }
    const improvedTargets: { name: string; opsBefore: number; opsAfter: number; deltaOps: number }[] = []
    let totalOpsSaved = 0
    for (const t of heldOutTargets) {
      const baseOp = baselineOps.get(t.name)
      if (baseOp === undefined) continue
      const res = session.wasmEgraphOptimize(t.progHandle, {
        certifiedOnly: true,
        iterLimit: 8,
        nodeLimit: 2000,
        extraRules: [egRule],
      })
      if (res && res.opsAfter < baseOp) {
        const deltaOps = baseOp - res.opsAfter
        improvedTargets.push({ name: t.name, opsBefore: baseOp, opsAfter: res.opsAfter, deltaOps })
        totalOpsSaved += deltaOps
      }
    }
    if (improvedTargets.length >= minReuse) {
      reusePass.push({ cand: c, improvedTargets, totalOpsSaved })
    } else {
      rejected.push({
        name: c.name,
        lhs: c.lhs,
        rhs: c.rhs,
        stage: "reuse",
        reason: `reuse=${improvedTargets.length} < ${minReuse}`,
      })
    }
  }

  // Stage 3: Kernel certification (`certifyRulesWithKernel` under `strictKernel: true`)
  const ruleEntries = reusePass.map(r => ({
    name: r.cand.name,
    lhs: r.cand.lhs,
    rhs: r.cand.rhs,
    doc: r.cand.doc ?? "Ruler/Enumo mined rule",
    verifiedInputs: fuzzInputs,
    certified: false,
    source: "distilled" as const,
    uses: 0,
    domain: r.cand.domain ?? "tree",
  }))
  const certResults = ruleEntries.length > 0
    ? certifyRulesWithKernel(opts.certSession ?? session, ruleEntries)
    : []

  const admitted: AdmittedMinedRule[] = []
  let passedKernelCert = 0
  for (let i = 0; i < reusePass.length; i++) {
    const rp = reusePass[i]
    const cr = certResults[i]
    if (cr && cr.certified) {
      passedKernelCert++
      admitted.push({
        rule: { name: rp.cand.name, lhs: rp.cand.lhs, rhs: rp.cand.rhs, certified: true },
        certified: true,
        certMs: cr.ms,
        reuseCount: rp.improvedTargets.length,
        improvedTargets: rp.improvedTargets,
        totalOpsSaved: rp.totalOpsSaved,
      })
    } else {
      rejected.push({
        name: rp.cand.name,
        lhs: rp.cand.lhs,
        rhs: rp.cand.rhs,
        stage: "kernel",
        reason: cr?.reason ?? "kernel certification failed",
      })
    }
  }

  return {
    candidatesMined: candidates.length,
    passedFuzz: fuzzed.length,
    passedKernelCert,
    admitted,
    rejected,
  }
}
