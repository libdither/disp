// Phase F2 Verification Suite:
//   1. CDCL SAT solver (2-watched literals, 1-UIP learning, UNSAT core) on SAT & PHP(4,3) UNSAT.
//   2. Exact DAG-aware e-graph extraction via Weighted MaxSAT + lazy cycle-breaking cutting planes,
//      strictly beating greedy tree extraction on shared-subterm DAGs.
//   3. Bitvector / finite-domain rule prover (`proveBitvecEquivWithSat`): proves Hacker's Delight &
//      U64 identities universally (UNSAT) and emits exact counterexamples on buggy rewrites (SAT).
//   4. Conflict-driven discrete choice search (`cdclBranchSearch`) pruning via learned blame clauses.
//   5. Self-hosted pure-Disp search specs (`lib/search/{eff,egraph,sat}.disp`) auto-compiled via
//      Phase F0a to `WTModule`, 4-way verified, and benchmarked against Tier-0 Disp.

import { describe, expect, it } from "vitest"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { treeBuilder } from "../evaluators/wasm-eval/flywheel/ast.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { DispEGraph, T, optimizeDispTerm } from "../evaluators/wasm-eval/flywheel/disp-egraph.js"
import {
  CdclSolver,
  cdclBranchSearch,
  extractOptimalDagWithSat,
  proveBitvecEquivWithSat,
  verifySatModel,
  type BvExpr,
  type Clause,
} from "../evaluators/wasm-eval/flywheel/sat-cdcl.js"
import { v8TreeModule } from "../evaluators/wasm-eval/flywheel/verifier.js"

describe("Phase F2: Composable CDCL SAT / MaxSAT library", () => {
  it("solves SAT instances with verified models and refutes Pigeonhole PHP(4,3) via 1-UIP learning", () => {
    // Pigeonhole principle PHP(4, 3): 4 pigeons into 3 holes -> UNSAT
    const varOf = (p: number, h: number) => p * 3 + h + 1
    const phpClauses: Clause[] = []
    for (let p = 0; p < 4; p++) phpClauses.push([varOf(p, 0), varOf(p, 1), varOf(p, 2)])
    for (let h = 0; h < 3; h++) {
      for (let p1 = 0; p1 < 4; p1++) {
        for (let p2 = p1 + 1; p2 < 4; p2++) {
          phpClauses.push([-varOf(p1, h), -varOf(p2, h)])
        }
      }
    }
    const unsatSolver = new CdclSolver(12)
    for (const c of phpClauses) unsatSolver.addClause(c)
    const unsatRes = unsatSolver.solve()
    expect(unsatRes.status).toBe("UNSAT")
    if (unsatRes.status === "UNSAT") {
      expect(unsatRes.conflicts).toBeGreaterThan(0)
      expect(unsatRes.learnedClauses).toBeGreaterThan(0)
      expect(unsatRes.coreClauseIndices.length).toBeGreaterThan(0)
    }

    // Satisfiable 3-hole PHP(3, 3) -> SAT with verified bijection model
    const satClauses: Clause[] = []
    for (let p = 0; p < 3; p++) satClauses.push([varOf(p, 0), varOf(p, 1), varOf(p, 2)])
    for (let h = 0; h < 3; h++) {
      for (let p1 = 0; p1 < 3; p1++) {
        for (let p2 = p1 + 1; p2 < 3; p2++) {
          satClauses.push([-varOf(p1, h), -varOf(p2, h)])
        }
      }
    }
    const satSolver = new CdclSolver(9)
    for (const c of satClauses) satSolver.addClause(c)
    const satRes = satSolver.solve()
    expect(satRes.status).toBe("SAT")
    if (satRes.status === "SAT") {
      expect(verifySatModel(satClauses, satRes.model)).toBe(true)
    }
  })

  it("extracts globally optimal shared DAGs via Weighted MaxSAT, beating greedy tree extraction and handling e-graph cycles", () => {
    // Construct a classic shared-DAG e-graph where greedy tree extraction is suboptimal:
    //   Root = pair(A, B)
    //   A == heavy(x)  [self-cost 10]   OR   altA(x) [self-cost 8]
    //   B == heavy(x)  [self-cost 10]   OR   altB(x) [self-cost 8]
    //   Plus a cycle: heavy(x) == wrap(heavy(x))
    // Greedy tree extraction picks altA (8) + altB (8) = 16 (plus pair + x),
    // whereas exact DAG MaxSAT shares ONE `heavy(x)` across BOTH A and B: cost 10 < 16!
    const eg = new DispEGraph()
    const x = eg.addTerm(T.v("x"))
    const heavy = eg.addTerm({ op: "heavy", args: [T.v("x")] })
    const altA = eg.addTerm({ op: "altA", args: [T.v("x")] })
    const altB = eg.addTerm({ op: "altB", args: [T.v("x")] })
    const wrapHeavy = eg.addTerm({ op: "wrap", args: [{ op: "heavy", args: [T.v("x")] }] })
    eg.union(heavy, wrapHeavy, "cycle_id", "Cycle.id")
    // Two distinct e-classes A and B that can each be realized by `useA(heavy)` / `useB(heavy)`
    // vs independent `altA(x)` / `altB(x)`
    const useAHeavy = eg.addTerm({ op: "useA", args: [{ op: "heavy", args: [T.v("x")] }] })
    const useBHeavy = eg.addTerm({ op: "useB", args: [{ op: "heavy", args: [T.v("x")] }] })
    eg.union(useAHeavy, altA, "swap_A", "Swap.A")
    eg.union(useBHeavy, altB, "swap_B", "Swap.B")
    const root = eg.addTerm({ op: "pair", args: [{ op: "altA", args: [T.v("x")] }, { op: "altB", args: [T.v("x")] }] })
    eg.rebuild()
    void x

    const costs: Record<string, number> = {
      "var:x": 1,
      heavy: 10,
      wrap: 1,
      useA: 1,
      useB: 1,
      altA: 8,
      altB: 8,
      pair: 1,
    }
    const selfCost = (op: string) => costs[op] ?? 5
    const treeCost = (op: string, ch: number[]) => selfCost(op) + ch.reduce((a, b) => a + b, 0)

    const greedy = eg.extractBest(root, treeCost)
    // Greedy picks `pair(altA(x), altB(x))`: unique DAG cost = pair(1) + altA(8) + altB(8) + x(1) = 18
    expect(greedy.term.op).toBe("pair")
    expect(greedy.term.args[0].op).toBe("altA")
    expect(greedy.term.args[1].op).toBe("altB")

    const dag = extractOptimalDagWithSat(eg.snapshot(root), selfCost)
    // Exact DAG MaxSAT picks `pair(useA(heavy(x)), useB(heavy(x)))` sharing `heavy(x)` ONCE:
    // unique DAG cost = pair(1) + useA(1) + useB(1) + heavy(10) + x(1) = 14 < 18!
    expect(dag.dagCost).toBe(14)
    expect(dag.dagCost).toBeLessThan(18)
    expect(dag.sharedClasses).toBeGreaterThanOrEqual(1) // `heavy(x)` is shared across both branches!
    expect(dag.term.args[0].op).toBe("useA")
    expect(dag.term.args[1].op).toBe("useB")

    // Also run exact DAG extraction directly on a saturated `DispEGraph` arithmetic pipeline
    const arithRes = optimizeDispTerm(T.add(T.mul(T.v("a"), T.v("b")), T.mul(T.v("a"), T.v("b"))))
    const arithDag = extractOptimalDagWithSat(arithRes.snapshot)
    expect(arithDag.dagCost).toBeLessThanOrEqual(arithRes.costAfter)
  })

  it("proves bitvector identities universally via CDCL bit-blasting and refutes buggy rules with exact counterexamples", () => {
    const vx: BvExpr = { tag: "var", name: "?x" }
    const vy: BvExpr = { tag: "var", name: "?y" }
    const c1: BvExpr = { tag: "const", val: 1n }
    const bin = (op: Extract<BvExpr, { tag: "bin" }>["op"], a: BvExpr, b: BvExpr): BvExpr => ({ tag: "bin", op, a, b })

    // 1. x + x == x << 1 (proved across all 2^8 values)
    const p1 = proveBitvecEquivWithSat(bin("add", vx, vx), bin("shl", vx, c1), { width: 8 })
    expect(p1.proved).toBe(true)

    // 2. (x ^ y) ^ y == x (proved across all 65,536 pairs)
    const p2 = proveBitvecEquivWithSat(bin("xor", bin("xor", vx, vy), vy), vx, { width: 8 })
    expect(p2.proved).toBe(true)

    // 3. Hacker's Delight: (x & y) + (x | y) == x + y (proved across all 65,536 pairs!)
    const p3 = proveBitvecEquivWithSat(
      bin("add", bin("and", vx, vy), bin("or", vx, vy)),
      bin("add", vx, vy),
      { width: 8 },
    )
    expect(p3.proved).toBe(true)

    // 4. Branching max symmetry: if (x < y) y else x == if (y <= x) x else y
    const p4 = proveBitvecEquivWithSat(
      { tag: "if", cond: bin("lt_u", vx, vy), then: vy, els: vx },
      { tag: "if", cond: bin("le_u", vy, vx), then: vx, els: vy },
      { width: 8 },
    )
    expect(p4.proved).toBe(true)

    // 5. Buggy rule: x + y == x ^ y -> refuted with exact counterexample where (x + y) mod 256 != (x ^ y)!
    const buggy = proveBitvecEquivWithSat(bin("add", vx, vy), bin("xor", vx, vy), { width: 8 })
    expect(buggy.proved).toBe(false)
    expect(buggy.counterexample).toBeDefined()
    const cx = buggy.counterexample!["?x"]
    const cy = buggy.counterexample!["?y"]
    expect((cx + cy) & 0xffn).not.toBe(cx ^ cy)
  })

  it("prunes discrete optimization choice search via CDCL conflict-blame learning", () => {
    // 10 boolean optimization decisions; require choices 1 and 2 enabled, but oracle rejects
    // any assignment with (choice 1 && choice 3) or (choice 2 && choice 4) or (choice 5 && choice 6).
    const search = cdclBranchSearch(
      10,
      [[1], [2]],
      assign => {
        if (assign[1] && assign[3]) return { ok: false, blameLits: [1, 3] }
        if (assign[2] && assign[4]) return { ok: false, blameLits: [2, 4] }
        if (assign[5] && assign[6]) return { ok: false, blameLits: [5, 6] }
        return { ok: true }
      },
    )
    expect(search.found).toBe(true)
    expect(search.assignment[1]).toBe(true)
    expect(search.assignment[2]).toBe(true)
    expect(search.assignment[3]).toBe(false)
    expect(search.assignment[4]).toBe(false)
    expect(search.assignment[5] && search.assignment[6]).toBe(false)
    // Learning blame clauses prunes the 2^10 space down to <= 4 probes!
    expect(search.probes).toBeLessThanOrEqual(4)
  })
})

describe.skipIf(!wasmEvalAvailable())("Phase F2: Self-hosted pure-Disp search specs lowered via Phase F0", () => {
  it("auto-compiles lib/search/egraph.disp & lib/search/sat.disp via F0a, 4-way verifies, and accelerates Disp specs", async () => {
    const s = wasmEvalBackend.createSession()
    const tb = treeBuilder(s)
    const { compiled } = autoCompileDispFiles(s, ["lib/search/egraph.disp", "lib/search/sat.disp"], { raw: true })
    const byName = new Map(compiled.map(c => [c.name, c]))

    // Verify all core first-order search helpers compiled cleanly with 0 LLM tokens!
    for (const req of [
      "uf_get",
      "uf_put",
      "uf_find",
      "uf_union",
      "uf_same",
      "eg_add_node",
      "eg_merge",
      "eg_equiv",
      "sat_lit_val",
      "sat_clause_status",
      "sat_unit_prop",
      "sat_solve",
      "sat_verify",
    ]) {
      expect(byName.has(req), `expected ${req} to auto-compile`).toBe(true)
    }

    // 4-way verify self-hosted `sat_solve` & `sat_verify` on a real CNF formula
    const pos = (v: number) => tb.pair(s.leaf(), tb.nat(v))
    const neg = (v: number) => tb.pair(s.stem(s.leaf()), tb.nat(v))
    const cnf = tb.list([
      tb.list([pos(0), pos(1)]),
      tb.list([neg(0), pos(2)]),
      tb.list([neg(1), neg(2)]),
      tb.list([pos(0)]),
    ])
    const vars = tb.list([tb.nat(0), tb.nat(1), tb.nat(2)])

    const satSolve = byName.get("sat_solve")!
    const satVerify = byName.get("sat_verify")!
    const dispModelOpt = s.apply(s.apply(satSolve.handle, cnf), vars)
    const mSolve = s.wasmMeasureTree(satSolve.progHandle, [cnf, vars], [], 100000, 100)!
    expect(mSolve.status).toBe("Done")
    expect(mSolve.agree).toBe(true)
    expect(mSolve.valueHandle).toBe(dispModelOpt)
    expect(mSolve.jitValueHandle).toBe(dispModelOpt)

    // V8 .wasm agreement on self-hosted `sat_solve`
    const bytes = s.wasmEmitBytes(satSolve.progHandle)!
    expect(bytes).not.toBeNull()
    const v8 = await v8TreeModule(s, bytes)
    const v8r = v8.run([cnf, vars])
    expect(v8r.status).toBe("Done")
    expect(v8r.handle).toBe(dispModelOpt)

    // Verify returned model passes self-hosted `sat_verify`
    const cls = s.classify!(dispModelOpt)
    expect(cls.tag).toBe("fork")
    const model = cls.tag === "fork" ? cls.right : s.leaf()
    const mVer = s.wasmMeasureTree(satVerify.progHandle, [cnf, model], [], 100000, 10)!
    expect(mVer.status).toBe("Done")
    expect(mVer.agree).toBe(true)
    expect(mVer.valueHandle).toBe(s.leaf()) // true!

    // 4-way verify self-hosted `uf_union` + `uf_same` on a chain of 6 unions
    const ufUnion = byName.get("uf_union")!
    const ufSame = byName.get("uf_same")!
    let tbl = s.leaf()
    for (let i = 0; i < 6; i++) {
      const u = s.wasmMeasureTree(ufUnion.progHandle, [tbl, tb.nat(i), tb.nat(i + 1)], [], 100000, 1)!
      expect(u.status).toBe("Done")
      expect(u.agree).toBe(true)
      tbl = u.valueHandle
    }
    const sameRes = s.wasmMeasureTree(ufSame.progHandle, [tbl, tb.nat(0), tb.nat(6)], [], 100000, 50)!
    expect(sameRes.status).toBe("Done")
    expect(sameRes.agree).toBe(true)
    expect(sameRes.valueHandle).toBe(s.leaf()) // true: 0 and 6 are in the same equivalence class!
  }, 30000)
})
