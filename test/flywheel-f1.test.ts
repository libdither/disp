// Phase F1 Verification Suite & Honest Held-Out Falsifier (LLM OFF):
//   1. Disp-level proof-producing e-graph (`disp-egraph.ts`):
//      - `Equiv` representation swaps (`U64`, `DiffList`) + automatic interior `to(from(x)) => x` fusion
//      - Deforestation & algebraic laws (`map . map`, `rev . rev`, `len . map`, `append_assoc`, `add(x, x) => dbl(x)`)
//      - Proof-forest explanation emission + live Disp kernel verification (`strictKernel: true`)
//      - Measured Cranelift JIT speedup of fused Disp pipeline over unfused baseline
//   2. Post-lowering Ruler/Enumo `cvec` `WExpr` rule miner (`rule-miner.ts`):
//      - Mines rules with 0 LLM tokens, validates via Enumo fuzzing, certifies in Disp's kernel
//        (`certified: true`), and gates admission on strict op reduction across `>= 2` distinct
//        real held-out auto-compiled `lib/` + checker targets!
//   3. ~10-line deferred `C_ver` guard (`N * ΔT > C_ver`).

import { describe, expect, it } from "vitest"
import { resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { treeBuilder } from "../evaluators/wasm-eval/flywheel/ast.js"
import { autoCompileDispFiles, extractFoModule, lowerFoModuleToWasm, resolvePreludeHandles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { buildWModule } from "../evaluators/wasm-eval/flywheel/ast.js"
import {
  T,
  formatDispTerm,
  optimizeDispTerm,
  verifyDispEquivInKernel,
} from "../evaluators/wasm-eval/flywheel/disp-egraph.js"
import {
  admitMinedRules,
  mineTreeWExprCandidates,
  shouldVerifyCandidate,
} from "../evaluators/wasm-eval/flywheel/rule-miner.js"

describe.skipIf(!wasmEvalAvailable())("Phase F1: Disp-level proof-producing e-graph, Ruler/Enumo rule mining, and deferred C_ver guard", () => {
  it("fuses multi-op U64 & DiffList Equiv pipelines by cancelling interior to(from(x)) boundaries and emits proof steps", () => {
    // 1. Multi-op Nat arithmetic pipeline: add(mul(a, b), dbl(c))
    const arith = T.add(T.mul(T.v("a"), T.v("b")), T.dbl(T.v("c")))
    const resArith = optimizeDispTerm(arith)
    expect(resArith.improved).toBe(true)
    expect(resArith.costAfter).toBeLessThan(resArith.costBefore)
    const fmt = formatDispTerm(resArith.optimized)
    // Must stay inside U64 across all 3 ops with ONLY ONE outer `from:U64` (0 interior `to:U64(from:U64 ...)`)
    expect(fmt).toContain("from:U64")
    expect(fmt).toContain("u64_add")
    expect(fmt).toContain("u64_mul")
    expect(fmt).toContain("u64_dbl")
    expect(fmt).not.toContain("to:U64 (from:U64")
    expect(resArith.proof.length).toBeGreaterThan(0)
    expect(resArith.lemmasUsed).toContain("U64.right_inv")

    // 2. Deforestation + involution: map(map(rev(rev(xs)), f), g) => map(xs, comp(g, f))
    const listPipe = T.map(T.map(T.rev(T.rev(T.v("xs"))), T.v("f")), T.v("g"))
    const resList = optimizeDispTerm(listPipe)
    expect(resList.improved).toBe(true)
    expect(formatDispTerm(resList.optimized)).toBe("(map xs (comp g f))")
    expect(resList.lemmasUsed).toContain("List.rev_involutive")
    expect(resList.lemmasUsed).toContain("List.map_fusion")

    // 3. Nested append right-association / DiffList fusion
    const appPipe = T.append(T.append(T.v("xs"), T.v("ys")), T.v("zs"))
    const resApp = optimizeDispTerm(appPipe)
    expect(resApp.improved).toBe(true)
    expect(resApp.costAfter).toBeLessThan(resApp.costBefore)
    const appFmt = formatDispTerm(resApp.optimized)
    expect(appFmt).toContain("dl_append")
    expect(appFmt).not.toContain("to:DiffList (from:DiffList")
  })

  it("verifies Disp e-graph algebraic/deforestation rewrites live in Disp's kernel (strictKernel: true) and measures JIT speedup", () => {
    const s = wasmEvalBackend.createSession({ strictKernel: true })

    // 1. Live kernel verification of `map(map(xs, f), g) == map(xs, comp(g, f))` by structural induction on `xs`
    const mapSrc = T.map(T.map(T.v("xs"), T.v("f")), T.v("g"))
    const mapOpt = optimizeDispTerm(mapSrc)
    expect(formatDispTerm(mapOpt.optimized)).toBe("(map xs (comp g f))")
    const mapCert = verifyDispEquivInKernel(
      s,
      mapSrc,
      mapOpt.optimized,
      [
        { name: "xs", type: "List(Tree)" },
        { name: "f", type: "Tree -> Tree" },
        { name: "g", type: "Tree -> Tree" },
      ],
      { inductOn: "xs" },
    )
    expect(mapCert.ok).toBe(true)

    // 2. Live kernel verification of `len(map(xs, f)) == len(xs)`
    const lenMapSrc = T.len(T.map(T.v("xs"), T.v("f")))
    const lenMapOpt = optimizeDispTerm(lenMapSrc)
    expect(formatDispTerm(lenMapOpt.optimized)).toBe("(len xs)")
    const lenCert = verifyDispEquivInKernel(
      s,
      lenMapSrc,
      lenMapOpt.optimized,
      [
        { name: "xs", type: "List(Tree)" },
        { name: "f", type: "Tree -> Tree" },
      ],
      { inductOn: "xs" },
    )
    expect(lenCert.ok).toBe(true)

    // 3. Live kernel verification of `append(append(xs, ys), zs) == append(xs, append(ys, zs))`
    const appAssocL = T.append(T.append(T.v("xs"), T.v("ys")), T.v("zs"))
    const appAssocR = T.append(T.v("xs"), T.append(T.v("ys"), T.v("zs")))
    const assocCert = verifyDispEquivInKernel(
      s,
      appAssocL,
      appAssocR,
      [
        { name: "xs", type: "List(Tree)" },
        { name: "ys", type: "List(Tree)" },
        { name: "zs", type: "List(Tree)" },
      ],
      { inductOn: "xs" },
    )
    expect(assocCert.ok).toBe(true)

    // 4. Measure actual Cranelift JIT & op-count win of fused `map(xs, comp(g, f))` vs unfused `map(map(xs, f), g)`
    const sBench = wasmEvalBackend.createSession()
    const tb = treeBuilder(sBench)
    const coreByHandle = new Map<number, { name: string; cir: import("../src/compile.js").CoreExpr }>()
    const captured = new Map<string, { cir: import("../src/compile.js").CoreExpr; handle: number }>()
    const decls = parseProgram(
      `
open use raw "lib/prelude.disp"
open use raw "lib/list.disp"
unfused := {xs, f, g} => map(map(xs, f), g)
fused := {xs, f, g} => map(xs, {x} => g(f(x)))
_succ := succ
`,
      resolve("_f1_fusion_bench.disp"),
      {
        session: sBench as unknown as Session<Tree>,
        onCoreExpr: info => {
          const h = info.tree as unknown as number
          if (!coreByHandle.has(h)) coreByHandle.set(h, { name: info.name, cir: info.cir })
          if (info.name === "unfused" || info.name === "fused") {
            captured.set(info.name, { cir: info.cir, handle: h })
          }
        },
      },
    )
    const prelude = resolvePreludeHandles(sBench)
    const unfusedFo = extractFoModule(sBench, captured.get("unfused")!.cir, prelude, { name: "unfused", coreByHandle })!
    const fusedFo = extractFoModule(sBench, captured.get("fused")!.cir, prelude, { name: "fused", coreByHandle })!
    const unfusedProg = buildWModule(sBench, lowerFoModuleToWasm(unfusedFo))
    const fusedProg = buildWModule(sBench, lowerFoModuleToWasm(fusedFo))
    const succH = decls.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_succ")!.tree as unknown as number
    const xs = tb.list(Array.from({ length: 16 }, (_, i) => tb.nat(i)))
    const mUnfused = sBench.wasmMeasureTree(unfusedProg, [xs, succH, succH], [], 100000, 1000)!
    const mFused = sBench.wasmMeasureTree(fusedProg, [xs, succH, succH], [], 100000, 1000)!
    expect(mUnfused.agree).toBe(true)
    expect(mFused.agree).toBe(true)
    expect(mFused.valueHandle).toBe(mUnfused.valueHandle)
    // Deforestation eliminates the entire intermediate list pass!
    expect(mFused.ops).toBeLessThan(mUnfused.ops)
  }, 60000)

  it("F1 honest falsifier (0 LLM): mines WExpr rules, kernel-certifies them, and strictly reduces ops on >=2 real held-out targets", () => {
    const s = wasmEvalBackend.createSession()
    const { compiled } = autoCompileDispFiles(
      s,
      ["lib/nat.disp", "lib/list.disp", "lib/kernel/engine/val.disp", "lib/kernel/engine/eval.disp"],
      { raw: true },
    )
    const byName = new Map(compiled.map(c => [c.name, c]))

    // Real held-out corpus of auto-compiled `lib/` + checker functions
    const heldOutNames = [
      "Nat.is_zero",
      "Nat.is_succ",
      "Nat.le",
      "Nat.lt",
      "Nat.min",
      "Nat.max",
      "is_nil",
      "all",
      "any",
      "raw_occurs",
      "ext_get",
      "app_lookup",
    ]
    const heldOutTargets = heldOutNames
      .filter(n => byName.has(n))
      .map(n => ({ name: n, progHandle: byName.get(n)!.progHandle }))
    expect(heldOutTargets.length).toBeGreaterThanOrEqual(8)

    // Mine candidate WExpr rules purely via Ruler/Enumo cvec enumeration (0 LLM tokens!)
    const candidates = mineTreeWExprCandidates(s)
    expect(candidates.length).toBeGreaterThan(10)

    // Admit ONLY rules passing Enumo fuzzing + Disp kernel certification (`certified: true`) + `reuse >= 2`
    const certSession = wasmEvalBackend.createSession({ strictKernel: true })
    const report = admitMinedRules(s, candidates, heldOutTargets, {
      fuzzInputs: 120,
      minReuse: 2,
      certSession,
    })

    expect(report.passedFuzz).toBeGreaterThan(0)
    // Non-vacuous falsifier: at least one 0-LLM mined rule must pass BOTH kernel certification
    // (`certified: true`) AND strict op reduction on `>= 2` distinct real held-out targets!
    expect(report.admitted.length).toBeGreaterThan(0)
    for (const r of report.admitted) {
      expect(r.certified).toBe(true)
      expect(r.reuseCount).toBeGreaterThanOrEqual(2)
      expect(r.totalOpsSaved).toBeGreaterThan(0)
    }

    // Also test deferred `C_ver` break-even guard (`N * ΔT > C_ver`)
    const coldCheck = shouldVerifyCandidate({ calls: 100, deltaNs: 500, cVerMs: 50 }) // 0.05 ms < 50 ms
    expect(coldCheck.verify).toBe(false)
    expect(coldCheck.breakEvenCalls).toBe(100_000)

    const hotCheck = shouldVerifyCandidate({ calls: 200_000, deltaNs: 500, cVerMs: 50 }) // 100 ms > 50 ms
    expect(hotCheck.verify).toBe(true)
    expect(hotCheck.projectedSavingsMs).toBeCloseTo(100)

    const slowerCheck = shouldVerifyCandidate({ calls: 1_000_000, deltaNs: -10, cVerMs: 10 })
    expect(slowerCheck.verify).toBe(false)
    expect(slowerCheck.breakEvenCalls).toBe(Infinity)
  }, 90000)
})
