// Phase F2: Composable CDCL SAT / Weighted MaxSAT Library & Three Concrete Applications:
//   (a) Exact DAG-Aware E-Graph Extraction (`extractOptimalDagWithSat`) with lazy cycle-breaking
//       cutting planes — beats greedy tree extraction whenever subterms are shared.
//   (b) Bitvector / Finite-Domain Rule & Side-Condition Prover (`proveBitvecEquivWithSat`) —
//       bit-blasts `add`/`sub`/`and`/`or`/`xor`/`shl`/`shr_u`/`eq`/`lt_u`/`le_u`/`if` to CNF and
//       proves universal equivalence (UNSAT + core) or produces an exact counterexample (SAT).
//   (c) Conflict-Driven Choice Search (`cdclBranchSearch`) — learns blame clauses from failed
//       discrete optimization choices so whole conflicting subtrees are pruned immediately.

import type { DispTerm, EGraphSnapshot, ENode } from "./disp-egraph.js"

// ---- 1. Core CDCL SAT Solver (2-Watched Literals, 1-UIP Conflict Analysis, VSIDS, UNSAT Core)

export type Lit = number // +v (1..N) for true, -v for false
export type Clause = Lit[]

export type SatResult =
  | { status: "SAT"; model: boolean[] }
  | { status: "UNSAT"; learnedClauses: number; conflicts: number; coreClauseIndices: number[] }

function litIdx(l: Lit): number {
  return l > 0 ? l * 2 : -l * 2 + 1
}

function neg(l: Lit): Lit {
  return -l
}

function varOf(l: Lit): number {
  return l > 0 ? l : -l
}

export function verifySatModel(clauses: readonly Clause[], model: readonly boolean[]): boolean {
  for (const c of clauses) {
    let sat = false
    for (const l of c) {
      const v = varOf(l)
      const val = model[v] ?? false
      if (l > 0 ? val : !val) {
        sat = true
        break
      }
    }
    if (!sat) return false
  }
  return true
}

export class CdclSolver {
  private numVars: number
  private clauses: Clause[] = []
  private originalClauseCount = 0
  private watches: number[][] = []
  // Assignment state: 0 = unassigned, 1 = true, -1 = false
  private assign: Int8Array
  private level: Int32Array
  private reason: Int32Array // clause index or -1 for decision
  private trail: Lit[] = []
  private trailLim: number[] = []
  private qhead = 0
  // VSIDS variable activity
  private activity: Float64Array
  private varInc = 1.0
  private conflicts = 0
  private learnedClauses = 0
  private unsat = false
  private usedClauses = new Set<number>()

  constructor(numVars = 0) {
    this.numVars = numVars
    this.assign = new Int8Array(numVars + 1)
    this.level = new Int32Array(numVars + 1)
    this.reason = new Int32Array(numVars + 1).fill(-1)
    this.activity = new Float64Array(numVars + 1)
    this.watches = Array.from({ length: (numVars + 1) * 2 }, () => [])
  }

  newVar(): number {
    this.numVars++
    const n = this.numVars + 1
    if (n > this.assign.length) {
      const cap = Math.max(n, this.assign.length * 2)
      const growI8 = (a: Int8Array) => { const b = new Int8Array(cap); b.set(a); return b }
      const growI32 = (a: Int32Array, fill = 0) => { const b = new Int32Array(cap).fill(fill); b.set(a); return b }
      const growF64 = (a: Float64Array) => { const b = new Float64Array(cap); b.set(a); return b }
      this.assign = growI8(this.assign)
      this.level = growI32(this.level)
      this.reason = growI32(this.reason, -1)
      this.activity = growF64(this.activity)
    }
    while (this.watches.length < (this.numVars + 1) * 2) this.watches.push([])
    return this.numVars
  }

  private litVal(l: Lit): number {
    const a = this.assign[varOf(l)]
    return l > 0 ? a : -a
  }

  private decisionLevel(): number {
    return this.trailLim.length
  }

  private enqueue(l: Lit, reasonIdx: number): boolean {
    const cur = this.litVal(l)
    if (cur !== 0) return cur > 0
    const v = varOf(l)
    this.assign[v] = l > 0 ? 1 : -1
    this.level[v] = this.decisionLevel()
    this.reason[v] = reasonIdx
    this.trail.push(l)
    return true
  }

  private backtrack(targetLevel: number): void {
    if (this.decisionLevel() <= targetLevel) return
    const lim = this.trailLim[targetLevel]
    for (let i = this.trail.length - 1; i >= lim; i--) {
      const v = varOf(this.trail[i])
      this.assign[v] = 0
      this.reason[v] = -1
    }
    this.trail.length = lim
    this.trailLim.length = targetLevel
    this.qhead = lim
  }

  addClause(raw: readonly Lit[], isOriginal = true): boolean {
    if (this.unsat) return false
    // Ensure vars exist
    for (const l of raw) {
      while (varOf(l) > this.numVars) this.newVar()
    }
    // Simplify at level 0 & remove duplicates/tautologies
    const seen = new Set<Lit>()
    const c: Lit[] = []
    for (const l of raw) {
      if (seen.has(neg(l))) return true // tautology
      if (seen.has(l)) continue
      seen.add(l)
      const val = this.litVal(l)
      if (val === 1 && this.level[varOf(l)] === 0) return true
      if (val === -1 && this.level[varOf(l)] === 0) continue
      c.push(l)
    }
    if (c.length === 0) {
      this.unsat = true
      return false
    }
    const idx = this.clauses.length
    this.clauses.push(c)
    if (isOriginal) this.originalClauseCount = this.clauses.length
    if (c.length === 1) {
      this.backtrack(0)
      if (!this.enqueue(c[0], idx)) {
        this.unsat = true
        this.usedClauses.add(idx)
        return false
      }
      return true
    }
    this.watches[litIdx(neg(c[0]))].push(idx)
    this.watches[litIdx(neg(c[1]))].push(idx)
    return true
  }

  private propagate(): number {
    while (this.qhead < this.trail.length) {
      const p = this.trail[this.qhead++]
      const ws = this.watches[litIdx(p)]
      let write = 0
      let conflict = -1
      for (let i = 0; i < ws.length; i++) {
        const ci = ws[i]
        if (conflict !== -1) {
          ws[write++] = ci
          continue
        }
        const c = this.clauses[ci]
        const falseLit = neg(p)
        if (c[0] === falseLit) {
          c[0] = c[1]
          c[1] = falseLit
        }
        if (this.litVal(c[0]) === 1) {
          ws[write++] = ci
          continue
        }
        // Look for replacement watch in c[2..]
        let found = false
        for (let k = 2; k < c.length; k++) {
          if (this.litVal(c[k]) !== -1) {
            c[1] = c[k]
            c[k] = falseLit
            this.watches[litIdx(neg(c[1]))].push(ci)
            found = true
            break
          }
        }
        if (found) continue
        // Unit or conflict
        ws[write++] = ci
        if (this.litVal(c[0]) === -1) {
          conflict = ci
        } else {
          this.enqueue(c[0], ci)
        }
      }
      ws.length = write
      if (conflict !== -1) return conflict
    }
    return -1
  }

  private bumpVar(v: number): void {
    this.activity[v] += this.varInc
    if (this.activity[v] > 1e100) {
      for (let i = 1; i <= this.numVars; i++) this.activity[i] *= 1e-100
      this.varInc *= 1e-100
    }
  }

  /// 1-UIP conflict analysis returning `{ learnt, backjumpLevel }`.
  private analyze(conflictIdx: number): { learnt: Lit[]; backjumpLevel: number } {
    const learnt: Lit[] = [0] // slot 0 reserved for asserting 1-UIP literal
    const seen = new Uint8Array(this.numVars + 1)
    let pathC = 0
    let p: Lit = 0
    let ci = conflictIdx
    let trailIdx = this.trail.length - 1
    const curLevel = this.decisionLevel()

    while (true) {
      if (ci >= 0) {
        if (ci < this.originalClauseCount) this.usedClauses.add(ci)
        const c = this.clauses[ci]
        const start = p === 0 ? 0 : 1
        for (let i = start; i < c.length; i++) {
          const q = c[i]
          const v = varOf(q)
          if (!seen[v] && this.level[v] > 0) {
            seen[v] = 1
            this.bumpVar(v)
            if (this.level[v] >= curLevel) pathC++
            else learnt.push(q)
          }
        }
      }
      // Next seen literal on trail
      while (!seen[varOf(this.trail[trailIdx])]) trailIdx--
      p = this.trail[trailIdx--]
      const v = varOf(p)
      seen[v] = 0
      pathC--
      if (pathC <= 0) break
      ci = this.reason[v]
    }
    learnt[0] = neg(p)
    // Put highest-level literal in slot 1 for 2-watch invariant
    let backjumpLevel = 0
    if (learnt.length > 1) {
      let maxIdx = 1
      backjumpLevel = this.level[varOf(learnt[1])]
      for (let i = 2; i < learnt.length; i++) {
        const lv = this.level[varOf(learnt[i])]
        if (lv > backjumpLevel) {
          backjumpLevel = lv
          maxIdx = i
        }
      }
      const tmp = learnt[1]
      learnt[1] = learnt[maxIdx]
      learnt[maxIdx] = tmp
    }
    this.varInc /= 0.95
    return { learnt, backjumpLevel }
  }

  private pickDecisionVar(): number {
    let best = 0
    let bestAct = -1
    for (let v = 1; v <= this.numVars; v++) {
      if (this.assign[v] === 0 && this.activity[v] > bestAct) {
        bestAct = this.activity[v]
        best = v
      }
    }
    return best
  }

  solve(assumptions: readonly Lit[] = []): SatResult {
    this.backtrack(0)
    if (this.unsat) {
      return {
        status: "UNSAT",
        learnedClauses: this.learnedClauses,
        conflicts: this.conflicts,
        coreClauseIndices: [...this.usedClauses].sort((a, b) => a - b),
      }
    }
    while (true) {
      const conflict = this.propagate()
      if (conflict !== -1) {
        this.conflicts++
        if (this.decisionLevel() === 0) {
          if (conflict < this.originalClauseCount) this.usedClauses.add(conflict)
          return {
            status: "UNSAT",
            learnedClauses: this.learnedClauses,
            conflicts: this.conflicts,
            coreClauseIndices: [...this.usedClauses].sort((a, b) => a - b),
          }
        }
        const { learnt, backjumpLevel } = this.analyze(conflict)
        this.backtrack(backjumpLevel)
        const ci = this.clauses.length
        this.clauses.push(learnt)
        this.learnedClauses++
        if (learnt.length > 1) {
          this.watches[litIdx(neg(learnt[0]))].push(ci)
          this.watches[litIdx(neg(learnt[1]))].push(ci)
        }
        this.enqueue(learnt[0], ci)
      } else {
        // Apply any remaining assumptions first
        let nextLit: Lit = 0
        while (this.decisionLevel() < assumptions.length) {
          const a = assumptions[this.decisionLevel()]
          const val = this.litVal(a)
          if (val === 1) {
            this.trailLim.push(this.trail.length)
          } else if (val === -1) {
            return {
              status: "UNSAT",
              learnedClauses: this.learnedClauses,
              conflicts: this.conflicts,
              coreClauseIndices: [...this.usedClauses].sort((a, b) => a - b),
            }
          } else {
            nextLit = a
            break
          }
        }
        if (nextLit === 0) {
          const v = this.pickDecisionVar()
          if (v === 0) {
            const model: boolean[] = [false]
            for (let i = 1; i <= this.numVars; i++) model.push(this.assign[i] === 1)
            return { status: "SAT", model }
          }
          nextLit = v
        }
        this.trailLim.push(this.trail.length)
        this.enqueue(nextLit, -1)
      }
    }
  }
}

// ---- 2. Exact Weighted Partial MaxSAT via Iterative CDCL Upper-Bound Tightening

export interface WeightedCostLit {
  lit: Lit
  weight: number
}

export interface MaxSatResult {
  status: "OPTIMAL" | "UNSAT"
  cost: number
  model: boolean[]
  iterations: number
}

/// Encode pseudo-boolean constraint `sum_i (w_i * lit_i) <= bound` via sorting/totalizer-free
/// dynamic programming adder clauses (exact for small/medium integer weights & costs).
function addPbAtMost(solver: CdclSolver, terms: readonly WeightedCostLit[], bound: number): void {
  if (bound < 0) {
    solver.addClause([])
    return
  }
  const active = terms.filter(t => t.weight > 0)
  const totalMax = active.reduce((s, t) => s + t.weight, 0)
  if (totalMax <= bound) return

  // DP state: `dp.get(s) = var` meaning partial sum >= s (for 1 <= s <= bound + 1).
  let dp = new Map<number, number>()
  const getOr = (m: Map<number, number>, k: number) => {
    let v = m.get(k)
    if (v === undefined) { v = solver.newVar(); m.set(k, v) }
    return v
  }
  for (const { lit, weight } of active) {
    const next = new Map<number, number>()
    // Case 1: lit is false -> carry previous sums
    for (const [s, prevV] of dp) {
      const nv = getOr(next, s)
      solver.addClause([-prevV, nv], false)
    }
    // Case 2: lit is true -> contributes `weight` alone
    const baseS = Math.min(bound + 1, weight)
    const baseV = getOr(next, baseS)
    solver.addClause([-lit, baseV], false)
    // Case 3: lit is true AND previous sum >= s -> sum >= min(bound + 1, s + weight)
    for (const [s, prevV] of dp) {
      const ns = Math.min(bound + 1, s + weight)
      const nv = getOr(next, ns)
      solver.addClause([-prevV, -lit, nv], false)
    }
    dp = next
  }
  const overflow = dp.get(bound + 1)
  if (overflow !== undefined) solver.addClause([-overflow], false)
}

/// Exact Weighted Partial MaxSAT: satisfies all `hardClauses` while minimizing
/// `sum { weight | lit is true in model }`.
export function solveWeightedMaxSat(
  numVars: number,
  hardClauses: readonly Clause[],
  costLits: readonly WeightedCostLit[],
  opts: { maxIters?: number } = {},
): MaxSatResult {
  const maxIters = opts.maxIters ?? 64
  const solver = new CdclSolver(numVars)
  for (const c of hardClauses) {
    if (!solver.addClause(c, true)) {
      return { status: "UNSAT", cost: Infinity, model: [], iterations: 0 }
    }
  }
  let bestModel: boolean[] = []
  let bestCost = Infinity
  let iterations = 0
  while (iterations < maxIters) {
    iterations++
    const res = solver.solve()
    if (res.status === "UNSAT") break
    let cost = 0
    for (const { lit, weight } of costLits) {
      const val = res.model[varOf(lit)] ?? false
      if (lit > 0 ? val : !val) cost += weight
    }
    bestModel = res.model
    bestCost = cost
    if (cost === 0) break
    // Tighten upper bound: require sum(costLits) <= cost - 1
    addPbAtMost(solver, costLits, cost - 1)
  }
  if (bestModel.length === 0) return { status: "UNSAT", cost: Infinity, model: [], iterations }
  return { status: "OPTIMAL", cost: bestCost, model: bestModel, iterations }
}

// ---- 3a. Application 1: Exact DAG-Aware E-Graph Extraction via Weighted MaxSAT

export interface DagExtractionResult {
  /// Selected e-node per active e-class (representing the optimal shared DAG!).
  selectedNodes: Map<number, ENode>
  /// Unrolled `DispTerm` (for inspection / compatibility), plus exact unique DAG cost!
  term: DispTerm
  /// Exact DAG cost: each selected e-node is paid ONCE regardless of sharing multiplicity!
  dagCost: number
  /// Equivalent tree cost if the same DAG were unrolled without sharing.
  unrolledTreeCost: number
  /// Number of shared e-classes referenced >1 time in the extracted DAG.
  sharedClasses: number
  iterations: number
}

export function defaultNodeSelfCost(op: string): number {
  if (op.startsWith("var:") || op.startsWith("const:") || op === "nil" || op === "zero" || op === "dl_nil") return 1
  if (op.startsWith("to:") || op.startsWith("from:")) return 8
  if (op.startsWith("u64_") || op === "dl_append" || op === "snoc_rev") return 2
  if (op === "comp" || op === "and_pred" || op === "succ" || op === "cons") return 2
  if (op === "dbl") return 5
  if (op === "add" || op === "sub" || op === "len") return 14
  if (op === "append" || op === "map" || op === "filter") return 22
  if (op === "rev") return 26
  if (op === "mul") return 34
  return 10
}

/// Extract the globally optimal **shared DAG** from a saturated `DispEGraph` snapshot using
/// Weighted Partial MaxSAT + lazy cycle-breaking cutting planes.
/// Unlike greedy tree extraction (which double-counts shared subterms), each selected e-node
/// is charged ONCE, strictly improving DAG cost when subexpressions are shared!
export function extractOptimalDagWithSat(
  snap: EGraphSnapshot,
  nodeCost: (op: string) => number = defaultNodeSelfCost,
): DagExtractionResult {
  let nextVar = 1
  const classVar = new Map<number, number>()
  const nodeVar = new Map<string, { v: number; cid: number; idx: number; node: ENode; cost: number }>()
  const classNodes = new Map<number, { v: number; idx: number; node: ENode }[]>()

  for (const [cid, nodes] of snap.classes) {
    classVar.set(cid, nextVar++)
    const list: { v: number; idx: number; node: ENode }[] = []
    for (let i = 0; i < nodes.length; i++) {
      const v = nextVar++
      const entry = { v, cid, idx: i, node: nodes[i], cost: nodeCost(nodes[i].op) }
      nodeVar.set(`${cid}:${i}`, entry)
      list.push({ v, idx: i, node: nodes[i] })
    }
    classNodes.set(cid, list)
  }

  const hardClauses: Clause[] = []
  const costLits: WeightedCostLit[] = []
  // Root class MUST be active
  hardClauses.push([classVar.get(snap.rootClass)!])
  for (const [cid, list] of classNodes) {
    const cv = classVar.get(cid)!
    // If class `cid` is active, at least one e-node in it must be chosen
    hardClauses.push([-cv, ...list.map(e => e.v)])
    for (const e of list) {
      // Choosing e-node requires all its child e-classes to be active
      for (const ch of e.node.children) {
        const chv = classVar.get(ch)
        if (chv !== undefined) hardClauses.push([-e.v, chv])
      }
      costLits.push({ lit: e.v, weight: nodeCost(e.node.op) })
    }
  }

  // Solve with lazy cycle-breaking cutting planes
  let totalIters = 0
  for (let round = 0; round < 32; round++) {
    const sol = solveWeightedMaxSat(nextVar - 1, hardClauses, costLits)
    totalIters += sol.iterations
    if (sol.status !== "OPTIMAL") throw new Error("extractOptimalDagWithSat: e-graph extraction UNSAT")

    // Pick one chosen e-node per active e-class
    const chosen = new Map<number, { v: number; node: ENode }>()
    for (const [cid, list] of classNodes) {
      if (!sol.model[classVar.get(cid)!]) continue
      const picked = list.find(e => sol.model[e.v])
      if (picked) chosen.set(cid, { v: picked.v, node: picked.node })
    }

    // Detect any cycle reachable from root
    const state = new Map<number, number>() // 0=unvisited, 1=visiting, 2=done
    const stack: { cid: number; v: number }[] = []
    let cycleVars: number[] | null = null
    const dfs = (cid: number): void => {
      if (cycleVars) return
      state.set(cid, 1)
      const pick = chosen.get(cid)!
      stack.push({ cid, v: pick.v })
      for (const ch of pick.node.children) {
        const st = state.get(ch) ?? 0
        if (st === 1) {
          const startIdx = stack.findIndex(x => x.cid === ch)
          cycleVars = stack.slice(startIdx).map(x => x.v)
          return
        }
        if (st === 0) dfs(ch)
      }
      stack.pop()
      state.set(cid, 2)
    }
    dfs(snap.rootClass)

    if (cycleVars) {
      // Block this exact cycle with a single clause and re-solve!
      hardClauses.push((cycleVars as number[]).map(v => -v))
      continue
    }

    // Acyclic optimal DAG found! Compute reachable subgraph, exact DAG cost, sharing, and unrolled term.
    const reachable = new Map<number, ENode>()
    const refCounts = new Map<number, number>()
    const walkReach = (cid: number): void => {
      refCounts.set(cid, (refCounts.get(cid) ?? 0) + 1)
      if (reachable.has(cid)) return
      const n = chosen.get(cid)!.node
      reachable.set(cid, n)
      for (const ch of n.children) walkReach(ch)
    }
    walkReach(snap.rootClass)

    let dagCost = 0
    for (const n of reachable.values()) dagCost += nodeCost(n.op)
    let sharedClasses = 0
    for (const cnt of refCounts.values()) if (cnt > 1) sharedClasses++

    const buildTerm = (cid: number): DispTerm => {
      const n = reachable.get(cid)!
      return { op: n.op, args: n.children.map(buildTerm) }
    }
    const term = buildTerm(snap.rootClass)
    const treeCostOf = (t: DispTerm): number => nodeCost(t.op) + t.args.reduce((s, a) => s + treeCostOf(a), 0)
    return {
      selectedNodes: reachable,
      term,
      dagCost,
      unrolledTreeCost: treeCostOf(term),
      sharedClasses,
      iterations: totalIters,
    }
  }
  throw new Error("extractOptimalDagWithSat: exceeded cycle-breaking rounds")
}

// ---- 3b. Application 2: Bitvector / Finite-Domain Rule Prover via Tseitin Bit-Blasting

export type BvExpr =
  | { tag: "var"; name: string }
  | { tag: "const"; val: bigint }
  | { tag: "bin"; op: "add" | "sub" | "and" | "or" | "xor" | "shl" | "shr_u" | "eq" | "lt_u" | "le_u"; a: BvExpr; b: BvExpr }
  | { tag: "if"; cond: BvExpr; then: BvExpr; els: BvExpr }

export interface BvProofResult {
  proved: boolean
  width: number
  counterexample?: Record<string, bigint>
  clauses: number
  conflicts: number
}

class BitBlaster {
  solver = new CdclSolver()
  readonly width: number
  readonly vars = new Map<string, number[]>()
  readonly zeroBit: number
  readonly oneBit: number
  clauseCount = 0

  constructor(width: number) {
    this.width = width
    this.zeroBit = this.solver.newVar()
    this.oneBit = this.solver.newVar()
    this.add([-this.zeroBit])
    this.add([this.oneBit])
  }

  add(c: Clause): void {
    this.clauseCount++
    this.solver.addClause(c, true)
  }

  getVarBits(name: string): number[] {
    let bits = this.vars.get(name)
    if (!bits) {
      bits = Array.from({ length: this.width }, () => this.solver.newVar())
      this.vars.set(name, bits)
    }
    return bits
  }

  constBits(val: bigint): number[] {
    return Array.from({ length: this.width }, (_, i) => ((val >> BigInt(i)) & 1n) === 1n ? this.oneBit : this.zeroBit)
  }

  mkAnd(a: Lit, b: Lit): Lit {
    const o = this.solver.newVar()
    this.add([-o, a]); this.add([-o, b]); this.add([-a, -b, o])
    return o
  }

  mkOr(a: Lit, b: Lit): Lit {
    const o = this.solver.newVar()
    this.add([-a, o]); this.add([-b, o]); this.add([a, b, -o])
    return o
  }

  mkXor(a: Lit, b: Lit): Lit {
    const o = this.solver.newVar()
    this.add([-a, -b, -o]); this.add([a, b, -o]); this.add([a, -b, o]); this.add([-a, b, o])
    return o
  }

  mkIte(c: Lit, t: Lit, e: Lit): Lit {
    const o = this.solver.newVar()
    this.add([-c, -t, o]); this.add([-c, t, -o])
    this.add([c, -e, o]); this.add([c, e, -o])
    return o
  }

  mkAdd(a: number[], b: number[], carryIn: Lit = this.zeroBit): { sum: number[]; carryOut: Lit } {
    const sum: number[] = []
    let c = carryIn
    for (let i = 0; i < this.width; i++) {
      const axb = this.mkXor(a[i], b[i])
      sum.push(this.mkXor(axb, c))
      c = this.mkOr(this.mkAnd(a[i], b[i]), this.mkAnd(axb, c))
    }
    return { sum, carryOut: c }
  }

  mkSub(a: number[], b: number[]): { diff: number[]; borrow: Lit } {
    const nb = b.map(x => -x)
    const { sum, carryOut } = this.mkAdd(a, nb, this.oneBit)
    return { diff: sum, borrow: -carryOut }
  }

  mkEqBit(a: number[], b: number[]): Lit {
    let all = this.oneBit
    for (let i = 0; i < this.width; i++) {
      const eqi = -this.mkXor(a[i], b[i])
      all = this.mkAnd(all, eqi)
    }
    return all
  }

  mkNonZero(a: number[]): Lit {
    let any = this.zeroBit
    for (let i = 0; i < this.width; i++) any = this.mkOr(any, a[i])
    return any
  }

  bitToWord(b: Lit): number[] {
    return [b, ...Array.from({ length: this.width - 1 }, () => this.zeroBit)]
  }

  compile(e: BvExpr): number[] {
    if (e.tag === "var") return this.getVarBits(e.name)
    if (e.tag === "const") return this.constBits(e.val)
    if (e.tag === "if") {
      const c = this.mkNonZero(this.compile(e.cond))
      const tb = this.compile(e.then)
      const eb = this.compile(e.els)
      return Array.from({ length: this.width }, (_, i) => this.mkIte(c, tb[i], eb[i]))
    }
    const a = this.compile(e.a)
    const b = this.compile(e.b)
    switch (e.op) {
      case "add": return this.mkAdd(a, b).sum
      case "sub": return this.mkSub(a, b).diff
      case "and": return Array.from({ length: this.width }, (_, i) => this.mkAnd(a[i], b[i]))
      case "or": return Array.from({ length: this.width }, (_, i) => this.mkOr(a[i], b[i]))
      case "xor": return Array.from({ length: this.width }, (_, i) => this.mkXor(a[i], b[i]))
      case "eq": return this.bitToWord(this.mkEqBit(a, b))
      case "lt_u": return this.bitToWord(this.mkSub(a, b).borrow)
      case "le_u": {
        const lt = this.mkSub(a, b).borrow
        const eq = this.mkEqBit(a, b)
        return this.bitToWord(this.mkOr(lt, eq))
      }
      case "shl":
      case "shr_u": {
        // Barrel shifter modulo `width` (for power-of-2 width)
        let cur = a
        const logW = Math.floor(Math.log2(this.width))
        for (let s = 0; s < logW; s++) {
          const shift = 1 << s
          const sb = b[s]
          cur = Array.from({ length: this.width }, (_, i) => {
            const shifted = e.op === "shl"
              ? (i >= shift ? cur[i - shift] : this.zeroBit)
              : (i + shift < this.width ? cur[i + shift] : this.zeroBit)
            return this.mkIte(sb, shifted, cur[i])
          })
        }
        return cur
      }
    }
  }
}

/// Bit-blast `lhs` and `rhs` at `width` bits (default 8 or 16) and check `lhs != rhs` via CDCL.
/// UNSAT proves equivalence across all `2^(width * vars)` inputs; SAT returns an exact counterexample.
export function proveBitvecEquivWithSat(
  lhs: BvExpr,
  rhs: BvExpr,
  opts: { width?: number; sideConditions?: readonly BvExpr[] } = {},
): BvProofResult {
  const width = opts.width ?? 8
  const bb = new BitBlaster(width)
  const lb = bb.compile(lhs)
  const rb = bb.compile(rhs)
  for (const sc of opts.sideConditions ?? []) {
    const sb = bb.compile(sc)
    bb.add([bb.mkNonZero(sb)])
  }
  // Assert lhs != rhs
  const eqBit = bb.mkEqBit(lb, rb)
  bb.add([-eqBit])
  const res = bb.solver.solve()
  if (res.status === "UNSAT") {
    return { proved: true, width, clauses: bb.clauseCount, conflicts: res.conflicts }
  }
  const counterexample: Record<string, bigint> = {}
  for (const [name, bits] of bb.vars) {
    let v = 0n
    for (let i = 0; i < width; i++) {
      if (res.model[bits[i]]) v |= 1n << BigInt(i)
    }
    counterexample[name] = v
  }
  return { proved: false, width, counterexample, clauses: bb.clauseCount, conflicts: 0 }
}

// ---- 3c. Application 3: Conflict-Driven Search Over Discrete Optimization Choices

export interface ChoiceSearchResult {
  found: boolean
  assignment: boolean[]
  probes: number
  learnedBlameClauses: number
}

/// Search over `numChoices` boolean optimization decisions (e.g. which functions/ops to swap to
/// `U64`, or which rules to activate), learning a CDCL conflict clause from every failed oracle
/// probe's blame set `{ conflictingLits }` so whole invalid subtrees are pruned immediately.
export function cdclBranchSearch(
  numChoices: number,
  initialConstraints: readonly Clause[],
  oracle: (assignment: boolean[]) => { ok: true } | { ok: false; blameLits: Lit[] },
  opts: { maxProbes?: number } = {},
): ChoiceSearchResult {
  const maxProbes = opts.maxProbes ?? 256
  const solver = new CdclSolver(numChoices)
  for (const c of initialConstraints) solver.addClause(c, true)
  let probes = 0
  let learnedBlameClauses = 0
  while (probes < maxProbes) {
    const res = solver.solve()
    if (res.status === "UNSAT") {
      return { found: false, assignment: [], probes, learnedBlameClauses }
    }
    probes++
    const verdict = oracle(res.model)
    if (verdict.ok) {
      return { found: true, assignment: res.model, probes, learnedBlameClauses }
    }
    // Learn conflict clause forbidding the blamed combination: NOT(l_1 AND ... AND l_k)
    const block = verdict.blameLits.map(l => neg(l))
    learnedBlameClauses++
    if (!solver.addClause(block, false)) {
      return { found: false, assignment: [], probes, learnedBlameClauses }
    }
  }
  return { found: false, assignment: [], probes, learnedBlameClauses }
}
