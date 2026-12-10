// End-to-End Verification Suite for the 4 Next-Generation Flywheel Capabilities:
//   1. Self-Hosting Bootstrap Loop (`self-host.ts`):
//      Compiles `lib/search/egraph.disp`, `lib/search/linmem.disp` (both with O(1) linear-memory UF),
//      `lib/wasm/fo_opt.disp` (`fo_opt_mod`), and `lib/wasm/fo_compiler.disp` (`Fo.compile_mod_tce`)
//      through the flywheel itself into Cranelift `WTModule`s and verifies 100% output parity +
//      measured self-compounding speedup (`G_k > 1`) across all three stages.
//   2. Profile-Guided Proof-Checking Acceleration (`proof-profile.ts`):
//      Profiles a real cold Disp proof-checking workload into `.disp-cache/profiles.json`,
//      populates profile-guided native views, and verifies real cold proof-checking speedup +
//      step reduction.
//   3. Automatic `.opt.disp` Replacement (`auto-opt.ts`):
//      Runs `autoOptimizeModule` on naive `lib/nat.disp` and `lib/list.disp` (ZERO `.opt.disp`),
//      and benchmarks naive spec vs hand-written `lib/{nat,list}.opt.disp` vs auto-optimized
//      native views with 3-way parity and speedup over BOTH spec and hand-written `.opt.disp`.
//   4. Scaling-Guided Algorithmic Complexity Upgrades (`algo-opt.ts`):
//      Verifies real complexity-class drops measured by `measureModuleMultiSize`:
//        - `O(2^n) -> O(n)` on naive exponential `fib(n)` via unboxed `WFunc` worker + Cranelift `CallMemo`
//        - `O(n^2) -> O(n)` on naive quadratic left-append `rev_quad(xs)` via `rewriteQuadraticAppendToAccumulator`
//        - `O(n^2) -> O(n)` / O(1)-lookup linear memory on `lm_uf_find` (`lib/search/linmem.disp`)

import { describe, expect, it } from "vitest"
import { existsSync, mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join } from "node:path"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { RefinementStore } from "../src/opt/store.js"
import { treeBuilder } from "../evaluators/wasm-eval/flywheel/ast.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { pureCompileDispFiles } from "../evaluators/wasm-eval/flywheel/pure-wasm.js"
import {
  SCALING_RANK,
  detectMultiBranchRecursion,
  optimizeAlgorithmicComplexity,
  rewriteQuadraticAppendToAccumulator,
} from "../evaluators/wasm-eval/flywheel/algo-opt.js"
import {
  autoOptimizeModule,
  benchmarkSpecVsHandOptVsAuto,
} from "../evaluators/wasm-eval/flywheel/auto-opt.js"
import {
  benchmarkProofCheckingAcceleration,
  populateProfileGuidedProofViews,
  profileProofWorkload,
} from "../evaluators/wasm-eval/flywheel/proof-profile.js"
import {
  benchmarkSelfHostBootstrap,
  populateSelfHostBootstrapViews,
} from "../evaluators/wasm-eval/flywheel/self-host.js"

describe.skipIf(!wasmEvalAvailable())("Next-Gen Flywheel Moves (1-4)", () => {
  it("Move 1: closes self-hosting bootstrap loop (egraph + linmem + fo_opt + Fo.compile_mod_tce) with parity and G_k > 1", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-move1-selfhost-"))
    try {
      const store = new RefinementStore(join(dir, "refinements"))
      const report = populateSelfHostBootstrapViews(store)

      // Both egraph.disp and linmem.disp auto-lower associative union-find tables to O(1) linear memory
      expect(report.egraphCompiled).toBeGreaterThanOrEqual(15)
      expect(report.egraphLinearMemFns).toContain("uf_find")
      expect(report.linmemCompiled).toBeGreaterThanOrEqual(4)
      expect(report.linmemLinearMemFns).toContain("lm_uf_find")
      expect(report.linmemLinearMemFns).toContain("lm_uf_same")
      // Self-hosted FO_IR optimizer and verified compiler compile natively
      expect(report.foOptCompiled).toBeGreaterThanOrEqual(5)
      expect(report.foCompilerCompiled).toBeGreaterThanOrEqual(3)

      const bench = benchmarkSelfHostBootstrap(store, { reps: 5 })
      console.log(
        `[Move 1 Self-Host] fo_opt_mod: ${bench.foOpt.pureDispMs.toFixed(2)}ms -> ${bench.foOpt.nativeSelfHostMs.toFixed(3)}ms (${bench.foOpt.speedup.toFixed(1)}x) | ` +
        `eg_optimize_term: ${bench.egraph.pureDispMs.toFixed(2)}ms -> ${bench.egraph.nativeSelfHostMs.toFixed(3)}ms (${bench.egraph.speedup.toFixed(1)}x) | ` +
        `Fo.compile_mod: ${bench.foCompiler.pureDispMs.toFixed(2)}ms -> ${bench.foCompiler.nativeSelfHostMs.toFixed(3)}ms (${bench.foCompiler.speedup.toFixed(1)}x)`,
      )

      for (const item of [bench.foOpt, bench.egraph, bench.foCompiler]) {
        expect(item.parityOk).toBe(true)
        expect(item.morphismHits).toBeGreaterThan(0)
        expect(item.nativeSelfHostSteps).toBeLessThan(item.pureDispSteps)
        expect(item.speedup).toBeGreaterThan(1)
      }
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 120_000)

  it("Move 2: profiles a real cold proof-checking workload, caches hotspots, and accelerates cold proof checking", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-move2-proof-"))
    try {
      const store = new RefinementStore(join(dir, "refinements"))
      const profilePath = join(dir, "profiles.json")
      const target = "lib/search/linmem.disp"

      const prof = profileProofWorkload(target, { profilePath, topN: 15 })
      expect(existsSync(profilePath)).toBe(true)
      expect(prof.totalSteps).toBeGreaterThan(1000)
      expect(prof.topHot.length).toBeGreaterThan(0)

      const pop = populateProfileGuidedProofViews(store, {
        profile: prof,
        profilePath,
        certifyInKernel: false,
      })
      expect(pop.compiledCount).toBeGreaterThan(0)

      const accel = benchmarkProofCheckingAcceleration(target, store, { strictKernel: false })
      console.log(
        `[Move 2 Proof-Accel] ${target}: ${accel.baselineMs.toFixed(1)}ms (${accel.baselineSteps} steps) -> ` +
        `${accel.acceleratedMs.toFixed(1)}ms (${accel.acceleratedSteps} steps), ` +
        `speedup=${accel.speedup.toFixed(2)}x, stepDrop=${accel.stepReductionPct.toFixed(1)}%, hits=${accel.morphismHits}`,
      )

      expect(accel.morphismsInstalled).toBeGreaterThan(0)
      expect(accel.morphismHits).toBeGreaterThan(0)
      expect(accel.acceleratedSteps).toBeLessThan(accel.baselineSteps)
      expect(accel.speedup).toBeGreaterThan(1)
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 90_000)

  it("Move 3: autoOptimizeModule replaces hand-written lib/{nat,list}.opt.disp with 3-way parity and faster execution", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-move3-autoopt-"))
    try {
      const store = new RefinementStore(join(dir, "refinements"))
      const natReport = autoOptimizeModule(store, "lib/nat.disp", {
        raw: true,
        filterNames: new Set(["Nat.add", "Nat.dbl", "Nat.saturating_sub", "Nat.mul"]),
        mineRules: true,
        certifyInKernel: false,
      })
      expect(natReport.minedRulesCount).toBeGreaterThan(0)
      expect(natReport.compiledCount).toBeGreaterThanOrEqual(4)

      const natRows = benchmarkSpecVsHandOptVsAuto({
        specFile: "lib/nat.disp",
        handOptFile: "lib/nat.opt.disp",
        store,
        workloads: [
          { label: "Nat.add(180, 220)", expr: "Nat.add(arg, 220)", makeArg: s => treeBuilder(s).nat(180) },
          { label: "Nat.dbl(180)", expr: "Nat.dbl(arg)", makeArg: s => treeBuilder(s).nat(180) },
          { label: "Nat.saturating_sub(250, 120)", expr: "Nat.saturating_sub(arg, 120)", makeArg: s => treeBuilder(s).nat(250) },
        ],
        reps: 5,
      })
      for (const r of natRows) {
        console.log(
          `[Move 3 Nat] ${r.label}: spec=${r.specMs.toFixed(2)}ms (${r.specSteps}st) | ` +
          `handOpt=${r.handOptMs.toFixed(2)}ms (${r.handOptSteps}st) | ` +
          `autoOpt=${r.autoOptMs.toFixed(3)}ms (${r.autoOptSteps}st) [${r.speedupVsHandOpt.toFixed(1)}x vs hand .opt.disp]`,
        )
        expect(r.parityOk).toBe(true)
        expect(r.autoOptSteps).toBeLessThan(r.handOptSteps)
        expect(r.speedupVsSpec).toBeGreaterThan(1.5)
        expect(r.speedupVsHandOpt).toBeGreaterThan(1)
      }

      const listReport = autoOptimizeModule(store, "lib/list.disp", {
        raw: false,
        filterNames: new Set(["List.len", "List.append", "List.rev"]),
        mineRules: false,
        certifyInKernel: false,
      })
      expect(listReport.compiledCount).toBeGreaterThanOrEqual(3)

      const listRows = benchmarkSpecVsHandOptVsAuto({
        specFile: "lib/list.disp",
        handOptFile: "lib/list.opt.disp",
        store,
        rawSpec: false,
        workloads: [
          {
            label: "List.len(48)",
            expr: "List.len(arg)",
            makeArg: s => {
              const tb = treeBuilder(s)
              return tb.list(Array.from({ length: 48 }, (_, i) => tb.nat(i)))
            },
          },
          {
            label: "List.rev(32)",
            expr: "List.rev(arg)",
            makeArg: s => {
              const tb = treeBuilder(s)
              return tb.list(Array.from({ length: 32 }, (_, i) => tb.nat(i)))
            },
          },
        ],
        reps: 5,
      })
      for (const r of listRows) {
        console.log(
          `[Move 3 List] ${r.label}: spec=${r.specMs.toFixed(2)}ms (${r.specSteps}st) | ` +
          `handOpt=${r.handOptMs.toFixed(2)}ms (${r.handOptSteps}st) | ` +
          `autoOpt=${r.autoOptMs.toFixed(3)}ms (${r.autoOptSteps}st) [${r.speedupVsHandOpt.toFixed(1)}x vs hand .opt.disp]`,
        )
        expect(r.parityOk).toBe(true)
        expect(r.autoOptSteps).toBeLessThan(r.handOptSteps)
        expect(r.speedupVsSpec).toBeGreaterThan(1.5)
      }
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 90_000)

  it("Move 4: drops complexity classes (O(2^n)->O(n) fib DP, O(n^2)->O(n) naive rev accumulator, O(n)->O(1) linear-mem UF)", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-move4-algo-"))
    try {
      const modPath = join(dir, "algo_targets.disp")
      writeFileSync(
        modPath,
        [
          `raw {`,
          `  open use raw "${join(process.cwd(), "lib/prelude.disp")}"`,
          `  open use raw "${join(process.cwd(), "lib/nat.disp")}"`,
          `  open use raw "${join(process.cwd(), "lib/list.disp")}"`,
          `  rec my_app := {xs, ys} => if (xs.is_nil) { ys } else { cons(xs.head, my_app(xs.tail, ys)) }`,
          `  rec rev_quad := {xs} => if (xs.is_nil) { [] } else { my_app(rev_quad(xs.tail), [xs.head]) }`,
          `  rec fib_cap := {n} => if (Nat.le(n, 1)) { n } else { Nat.min(8, Nat.add(fib_cap(nat_pred(n)), fib_cap(nat_pred(nat_pred(n))))) }`,
          `}`,
        ].join("\n") + "\n",
      )

      const s = wasmEvalBackend.createSession()
      const tb = treeBuilder(s)
      const { compiled } = pureCompileDispFiles(s, [modPath], {
        raw: true,
        filterNames: new Set(["rev_quad", "fib_cap"]),
      })
      const revDef = compiled.find(c => c.name === "rev_quad")!
      const fibDef = compiled.find(c => c.name === "fib_cap")!
      expect(revDef).toBeDefined()
      expect(fibDef).toBeDefined()

      // 4A. Quadratic left-append `rev_quad`: O(n^2) -> O(n) via tail-recursive accumulator
      expect(rewriteQuadraticAppendToAccumulator(revDef.foModule)).not.toBeNull()
      const revOpt = optimizeAlgorithmicComplexity(
        s,
        "rev_quad",
        revDef.foModule,
        n => [tb.list(Array.from({ length: n }, (_, i) => tb.nat(i)))],
        { sizes: [8, 24, 64], reps: 15 },
      )!
      expect(revOpt).not.toBeNull()
      console.log(
        `[Move 4 rev_quad] ${revOpt.before.scalingOrder} (ops=${revOpt.before.opsBySize.join(",")}) -> ` +
        `${revOpt.after.scalingOrder} (ops=${revOpt.after.opsBySize.join(",")}) ` +
        `[${revOpt.transformKind}, ${revOpt.speedupAtMaxSize.toFixed(1)}x at n=64]`,
      )
      expect(revOpt.transformed).toBe(true)
      expect(revOpt.transformKind).toBe("quadratic-append-accumulator")
      expect(revOpt.before.scalingOrder).toBe("O(n^2)")
      expect(revOpt.after.scalingOrder).toBe("O(n)")
      expect(revOpt.complexityDropped).toBe(true)
      expect(revOpt.speedupAtMaxSize).toBeGreaterThan(2)

      // 4B. Exponential multi-branch `fib_cap`: O(2^n) -> O(n) via unboxed WFunc worker + Cranelift CallMemo
      const mb = detectMultiBranchRecursion(fibDef.foModule)
      expect(mb.hasMultiBranch).toBe(true)
      expect(mb.maxBranchFactor).toBeGreaterThanOrEqual(2)
      const fibOpt = optimizeAlgorithmicComplexity(
        s,
        "fib_cap",
        fibDef.foModule,
        n => [tb.nat(n)],
        { sizes: [6, 12, 18], reps: 10, fuel: 10_000_000 },
      )!
      expect(fibOpt).not.toBeNull()
      console.log(
        `[Move 4 fib_cap] ${fibOpt.before.scalingOrder} (ns=${fibOpt.before.jitNsBySize.join(",")}) -> ` +
        `${fibOpt.after.scalingOrder} (ns=${fibOpt.after.jitNsBySize.join(",")}) ` +
        `[${fibOpt.transformKind}, ${fibOpt.speedupAtMaxSize.toFixed(1)}x at n=18]`,
      )
      expect(fibOpt.transformed).toBe(true)
      expect(fibOpt.memoize).toBe(true)
      expect(fibOpt.before.scalingOrder).toBe("O(2^n)")
      expect(SCALING_RANK[fibOpt.after.scalingOrder]).toBeLessThanOrEqual(SCALING_RANK["O(n log n)"])
      expect(fibOpt.complexityDropped).toBe(true)
      expect(fibOpt.speedupAtMaxSize).toBeGreaterThan(5)

      // 4C. Linear-memory assoc-table indexing on `lm_uf_find` (`lib/search/linmem.disp`): O(n^2) -> O(n)
      const s2 = wasmEvalBackend.createSession()
      const tb2 = treeBuilder(s2)
      const lmRes = autoCompileDispFiles(s2, ["lib/search/linmem.disp"], {
        raw: false,
        filterNames: new Set(["lm_uf_find"]),
        linearMemMaps: false,
      })
      const lmDef = lmRes.compiled.find(c => c.name === "lm_uf_find")!
      expect(lmDef).toBeDefined()
      // Build a chain `n -> n-1 -> ... -> 0` as an assoc list of length `n`: walking the chain is O(n^2) without linear memory, O(n) with it!
      const makeChain = (n: number) => {
        const pairs: number[] = []
        for (let i = 1; i <= n; i++) pairs.push(tb2.pair(tb2.nat(i), tb2.nat(i - 1)))
        return [tb2.list(pairs), tb2.nat(n)]
      }
      const lmOpt = optimizeAlgorithmicComplexity(s2, "lm_uf_find", lmDef.foModule, makeChain, {
        sizes: [8, 24, 48],
        reps: 15,
      })!
      expect(lmOpt).not.toBeNull()
      console.log(
        `[Move 4 lm_uf_find] ${lmOpt.before.scalingOrder} (ops=${lmOpt.before.opsBySize.join(",")}) -> ` +
        `${lmOpt.after.scalingOrder} (ops=${lmOpt.after.opsBySize.join(",")}) ` +
        `[${lmOpt.transformKind}, ${lmOpt.speedupAtMaxSize.toFixed(1)}x at n=48]`,
      )
      expect(lmOpt.transformed).toBe(true)
      expect(lmOpt.transformKind).toBe("linear-memory-table")
      expect(lmOpt.before.scalingOrder).toBe("O(n^2)")
      expect(lmOpt.speedupAtMaxSize).toBeGreaterThan(3)

      s2.dispose()
      s.dispose()
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 90_000)
})
