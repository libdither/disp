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

import { execFileSync } from "node:child_process"
import { describe, expect, it } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { RefinementStore, computeKernelHash } from "../src/opt/store.js"
import { createOptInstaller } from "../src/run.js"
import { treeBuilder, buildWModule } from "../evaluators/wasm-eval/flywheel/ast.js"
import {
  autoCompileDispFiles,
  extractFoModule,
  loadFoKernelCertHarness,
  lowerFoModuleToWasm,
  resolvePreludeHandles,
} from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import {
  T,
  formatDispTerm,
  optimizeDispTerm,
  verifyDispEquivInKernel,
} from "../evaluators/wasm-eval/flywheel/disp-egraph.js"
import {
  CERTIFIED_EGRAPH_LEMMAS,
  ensureLayer1EgraphLawsCertified,
  ensureLayer1U64Certified,
  populateLayer1StdlibViews,
  verifyLayer1AutoCompiledDef,
} from "../evaluators/wasm-eval/flywheel/kernel-accel.js"
import {
  admitMinedRules,
  mineTreeWExprCandidates,
  shouldVerifyCandidate,
} from "../evaluators/wasm-eval/flywheel/rule-miner.js"
import { v8TreeModule } from "../evaluators/wasm-eval/flywheel/verifier.js"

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
    sBench.dispose()
    s.dispose()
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
    certSession.dispose()
    s.dispose()
  }, 90000)

  it("Layer 1 FO_IR pipeline: automatic guarded unboxed U64 lowering + proof-producing Disp e-graph achieves 4-way parity, traps on non-Nat, and speeds up real Disp pipelines", async () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-fo-layer1-"))
    try {
      const sampleFile = join(dir, "layer1_sample.disp")
      writeFileSync(
        sampleFile,
        [
          `raw {`,
          `  open use raw "${resolve("lib/prelude.disp")}"`,
          `  open use raw "${resolve("lib/nat.disp")}"`,
          `  open use raw "${resolve("lib/list.disp")}"`,
          `  poly_nat := {a, b} => Nat.add(Nat.mul(a, b), Nat.dbl(Nat.saturating_sub(a, b)))`,
          `  in_bounds := {x, y} => if (Nat.le(Nat.mul(x, x), Nat.add(y, 10))) { Nat.dbl(x) } else { Nat.saturating_sub(y, x) }`,
          `  double_map := {xs, f, g} => map(map(xs, f), g)`,
          `  double_filter := {xs, p, q} => filter(filter(xs, p), q)`,
          `  len_map_rev := {xs, f} => length(map(reverse(append(xs, [])), f))`,
          `  left_appends := {a, b, c} => append(append(a, b), c)`,
          `  nat_egraph_u64 := {a, b} => Nat.add(Nat.mul(Nat.add(a, zero), b), Nat.add(b, b))`,
          `}`,
        ].join("\n") + "\n",
      )

      const targets = new Set([
        "poly_nat", "in_bounds", "double_map", "double_filter",
        "len_map_rev", "left_appends", "nat_egraph_u64",
        "Nat.mul", "Nat.log2", "Nat.dist", "Nat.min", "Nat.max", "reverse",
      ])
      const sBase = wasmEvalBackend.createSession()
      const baseRes = autoCompileDispFiles(sBase, [sampleFile, "lib/nat.disp", "lib/list.disp"], {
        raw: true,
        filterNames: targets,
      })
      const sOpt = wasmEvalBackend.createSession()
      const optRes = autoCompileDispFiles(sOpt, [sampleFile, "lib/nat.disp", "lib/list.disp"], {
        raw: true,
        filterNames: targets,
        egraphOpt: true,
        unboxedNat: true,
      })

      const baseBy = new Map(baseRes.compiled.map(c => [c.name, c]))
      const optBy = new Map(optRes.compiled.map(c => [c.name, c]))
      const tb = treeBuilder(sOpt)
      const n = (k: number) => tb.nat(k)
      const lst = (xs: number[]) => tb.list(xs.map(n))
      const add1 = optRes.prelude.succ!
      const isSucc = optRes.prelude.isFork!
      const list80 = lst(Array.from({ length: 80 }, (_, i) => i % 7))

      const cases: [string, number[], number][] = [
        ["poly_nat", [n(40), n(25)], 200],
        ["in_bounds", [n(20), n(350)], 200],
        ["in_bounds", [n(20), n(500)], 200],
        ["Nat.mul", [n(35), n(30)], 200],
        ["Nat.log2", [n(256)], 200],
        ["Nat.dist", [n(80), n(25)], 200],
        ["Nat.min", [n(12), n(40)], 200],
        ["Nat.max", [n(12), n(40)], 200],
        ["reverse", [list80], 100],
        ["double_map", [list80, add1, add1], 100],
        ["double_filter", [list80, isSucc, isSucc], 100],
        ["len_map_rev", [list80, add1], 100],
        ["left_appends", [list80, list80, list80], 100],
        ["nat_egraph_u64", [n(30), n(20)], 200],
      ]

      const opReductions = new Map<string, number>()
      const speedups = new Map<string, number>()
      for (const [name, args, iters] of cases) {
        const b = baseBy.get(name)!
        const o = optBy.get(name)!
        expect(b, `missing base ${name}`).toBeDefined()
        expect(o, `missing opt ${name}`).toBeDefined()
        let dispOut = o.handle
        for (const a of args) dispOut = sOpt.apply(dispOut, a)
        const mo = sOpt.wasmMeasureTree(o.progHandle, args, [], 5_000_000n, iters)!
        expect(mo.status, `${name} status`).toBe("Done")
        expect(mo.agree, `${name} graded==JIT`).toBe(true)
        expect(mo.valueHandle, `${name} == Disp`).toBe(dispOut)
        expect(mo.jitValueHandle, `${name} JIT == Disp`).toBe(dispOut)
        const bytes = sOpt.wasmEmitBytes(o.progHandle)!
        const v8 = await v8TreeModule(sOpt, bytes)
        const v8r = v8.run(args)
        expect(v8r.status, `${name} V8 status`).toBe("Done")
        expect(v8r.handle, `${name} V8 == Disp`).toBe(dispOut)

        const bArgs = args.map(a => sBase.loadTernary!(sOpt.dumpTernary!(a)))
        const mb = sBase.wasmMeasureTree(b.progHandle, bArgs, [], 5_000_000n, iters)!
        opReductions.set(name, mb.ops / Math.max(1, mo.ops))
        speedups.set(name, (mb.jitNs ?? 0) / Math.max(1, mo.jitNs ?? 1))
      }

      // Verify automatic Layer 1 transforms actually fired and produced real deterministic op reductions + JIT wins!
      expect(optBy.get("poly_nat")!.unboxedNatReport?.applied).toBe(true)
      expect(optBy.get("poly_nat")!.unboxedNatReport?.opsLowered).toEqual(expect.arrayContaining(["add", "mul", "dbl", "sub"]))
      expect(optBy.get("in_bounds")!.unboxedNatReport?.applied).toBe(true)
      expect(optBy.get("nat_egraph_u64")!.egraphReport?.improved).toBe(true)
      expect(optBy.get("nat_egraph_u64")!.egraphReport?.rulesUsed).toEqual(expect.arrayContaining(["add_zero_r", "add_self_dbl"]))
      expect(optBy.get("nat_egraph_u64")!.unboxedNatReport?.opsLowered).toEqual(expect.arrayContaining(["add", "mul", "dbl"]))
      expect(optBy.get("double_map")!.egraphReport?.rulesUsed).toContain("map_map_fuse")
      expect(optBy.get("double_filter")!.egraphReport?.rulesUsed).toContain("filter_filter_fuse")
      expect(optBy.get("len_map_rev")!.egraphReport?.lemmasUsed).toEqual(expect.arrayContaining(["List.len_map", "List.len_rev"]))
      expect(optBy.get("left_appends")!.egraphReport?.rulesUsed).toContain("equiv_to_from_DiffList")
      expect(optBy.get("reverse")!.egraphReport?.rulesUsed).toContain("diff_list_reverse_acc")

      expect(opReductions.get("reverse")!).toBeGreaterThan(20)
      expect(opReductions.get("len_map_rev")!).toBeGreaterThan(20)
      expect(opReductions.get("in_bounds")!).toBeGreaterThan(2)
      expect(opReductions.get("Nat.log2")!).toBeGreaterThan(1.1)
      expect(speedups.get("reverse")!).toBeGreaterThan(2)
      expect(speedups.get("len_map_rev")!).toBeGreaterThan(2)
      expect(speedups.get("Nat.log2")!).toBeGreaterThan(1.5)

      // Guard safety: non-Nat input traps cleanly for automatic Tier-0 Disp fallback!
      const mTrap = sOpt.wasmMeasureTree(optBy.get("poly_nat")!.progHandle, [sOpt.stem(sOpt.leaf()), n(5)], [], 100_000, 1)!
      expect(mTrap.status).toBe("Trap")
      expect(mTrap.agree).toBe(true)

      // `populateLayer1StdlibViews` persists all 11 unboxed U64 `Nat.*` views + DiffList `reverse`
      const store = new RefinementStore(join(dir, "store"))
      const l1 = populateLayer1StdlibViews(store)
      expect(l1.filter(e => e.pass === "unboxed-u64").length).toBe(11)
      expect(l1.some(e => e.specName === "reverse" && e.pass === "egraph-difflist")).toBe(true)

      sBase.dispose()
      sOpt.dispose()
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 60000)

  it("Layer 1 kernel certification (--strict-kernel): certifies U64 + e-graph views, rejects tampering, and runs via build:wasm --certify", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-layer1-cert-"))
    try {
      const storeDir = join(dir, "store")
      const store = new RefinementStore(storeDir)

      // 1. Live `strictKernel: true` verification of all 24 Layer 1 e-graph laws (`lib/search/laws.disp` + `repr_difflist.disp`)
      const lawsRes = ensureLayer1EgraphLawsCertified(storeDir, { forceRecertify: true })
      expect(lawsRes.ok).toBe(true)
      expect(lawsRes.lemmas.size).toBe(Object.keys(CERTIFIED_EGRAPH_LEMMAS).length)
      // Second call hits SHA-256 digest receipt cleanly
      const lawsCached = ensureLayer1EgraphLawsCertified(storeDir)
      expect(lawsCached.ok).toBe(true)
      expect(lawsCached.certMs).toBe(0)

      // 2. Live `strictKernel: true` verification of guarded U64 codec + `log2` loop theorem in `lib/wasm/proofs.disp`
      const u64Res = ensureLayer1U64Certified(storeDir, ["log2"], { forceRecertify: true })
      expect(u64Res.ok).toBe(true)
      expect(u64Res.certifiedOps.has("log2")).toBe(true)

      // 3. Certify all 11 `lib/nat.disp` U64 views + `lib/list.disp` DiffList `reverse` into `RefinementStore`
      const certSess = wasmEvalBackend.createSession({ strictKernel: true })
      const harness = loadFoKernelCertHarness(certSess)
      const l1Cert = populateLayer1StdlibViews(store, {
        certifyInKernel: true,
        verifyCompilerTheorem: false,
        verifyU64Theorems: false,
        verifyEgraphLaws: false,
        certHarness: { session: certSess, harness },
      })
      expect(l1Cert.length).toBe(12)
      for (const e of l1Cert) {
        expect(e.proofKind, `${e.specName} must be kernel-certified`).toBe("kernel-certified")
        const best = store.bestFor(e.specHash, "x86-latency", { target: "wasm-0", tier: 2, strictKernel: true })
        expect(best, `${e.specName} accepted under strictKernel`).not.toBeNull()
        expect(best!.view.proof.kind).toBe("kernel-certified")
        expect(best!.view.proof.verifiedByKernelHash).toBe(computeKernelHash())
      }

      // 4. Execute `Nat.log2(256)` and `reverse` live via `createOptInstaller` under `strictKernel: true`!
      const sRun = wasmEvalBackend.createSession({ strictKernel: true })
      const installer = createOptInstaller(sRun as unknown as Session<Tree>, {
        objective: "x86-latency",
        storeDir,
      })!
      const runDecls = parseProgram(
        [
          `open use raw "${resolve("lib/prelude.disp")}"`,
          `open use raw "${resolve("lib/nat.disp")}"`,
          `open use raw "${resolve("lib/list.disp")}"`,
          `res_log2 := Nat.log2(256)`,
          `res_rev := reverse([1, 2, 3, 4, 5])`,
          `exp_log2 := 8`,
          `exp_rev := [5, 4, 3, 2, 1]`,
        ].join("\n") + "\n",
        join(dir, "strict_run.disp"),
        { session: sRun as unknown as Session<Tree>, onItem: installer.onParseItem },
      )
      const byRun = new Map(
        runDecls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
      )
      expect(byRun.get("res_log2")).toBe(byRun.get("exp_log2"))
      expect(byRun.get("res_rev")).toBe(byRun.get("exp_rev"))
      expect(installer.installed.length).toBeGreaterThanOrEqual(2)
      expect(installer.skippedStrict.length).toBe(0)
      sRun.dispose()

      // 5. Combined `egraphOpt + unboxedNat` certification + tamper-rejection tests!
      const sampleFile = join(dir, "combined.disp")
      writeFileSync(
        sampleFile,
        [
          `raw {`,
          `  open use raw "${resolve("lib/prelude.disp")}"`,
          `  open use raw "${resolve("lib/nat.disp")}"`,
          `  open use raw "${resolve("lib/list.disp")}"`,
          `  double_map := {xs, f, g} => map(map(xs, f), g)`,
          `  len_map_rev := {xs, f} => length(map(reverse(append(xs, [])), f))`,
          `  nat_egraph_u64 := {a, b} => Nat.add(Nat.mul(Nat.add(a, zero), b), Nat.add(b, b))`,
          `}`,
        ].join("\n") + "\n",
      )
      const sComp = wasmEvalBackend.createSession()
      const { compiled, coreByHandle } = autoCompileDispFiles(sComp, [sampleFile], {
        raw: true,
        filterNames: new Set(["double_map", "len_map_rev", "nat_egraph_u64"]),
        egraphOpt: true,
        unboxedNat: true,
      })
      const byName = new Map(compiled.map(c => [c.name, c]))
      for (const name of ["double_map", "len_map_rev", "nat_egraph_u64"]) {
        const def = byName.get(name)!
        const cv = verifyLayer1AutoCompiledDef(sComp, certSess, harness, def, coreByHandle)
        expect(cv.ok, `${name} failed at ${cv.stage}`).toBe(true)
      }

      // Tamper test A: forged unproved e-graph lemma is REJECTED
      const dm = byName.get("double_map")!
      const forgedLemma = {
        ...dm,
        egraphReport: { ...dm.egraphReport!, lemmasUsed: [...dm.egraphReport!.lemmasUsed, "Bogus.unproved_law"] },
      }
      const rForged = verifyLayer1AutoCompiledDef(sComp, certSess, harness, forgedLemma, coreByHandle)
      expect(rForged.ok).toBe(false)
      expect(rForged.stage).toBe("unproved-egraph-lemma")

      // Tamper test B: altered `wasmModule` on pure e-graph def is REJECTED by `Fo.compile_mod_tce`
      const badWasm = {
        ...dm,
        wasmModule: { ...dm.wasmModule, fns: dm.wasmModule.fns.map((f, i) => (i === 0 ? { ...f, body: [] } : f)) },
      }
      const rBadWasm = verifyLayer1AutoCompiledDef(sComp, certSess, harness, badWasm, coreByHandle)
      expect(rBadWasm.ok).toBe(false)
      expect(rBadWasm.stage).toBe("compile-mod-tce-mismatch")

      // Tamper test C: altered `wasmModule` on U64 def is REJECTED
      const nu = byName.get("nat_egraph_u64")!
      const badU64Wasm = {
        ...nu,
        wasmModule: { ...nu.wasmModule, fns: nu.wasmModule.fns.map((f, i) => (i === 0 ? { ...f, body: [] } : f)) },
      }
      const rBadU64 = verifyLayer1AutoCompiledDef(sComp, certSess, harness, badU64Wasm, coreByHandle)
      expect(rBadU64.ok).toBe(false)
      expect(rBadU64.stage).toBe("u64-wasm-mismatch")

      certSess.dispose()
      sComp.dispose()

      // 6. End-to-end `scripts/build-wasm.ts --raw --egraph --unboxed-nat --certify --skip-universal --store=...`
      const cliStoreDir = join(dir, "cli-store")
      const out = execFileSync(
        "npx",
        [
          "tsx",
          "scripts/build-wasm.ts",
          sampleFile,
          "--raw",
          "--egraph",
          "--unboxed-nat",
          "--certify",
          "--skip-universal",
          `--store=${cliStoreDir}`,
        ],
        { encoding: "utf-8" },
      )
      expect(out).toContain("[kernel-certified")
      const cliStore = new RefinementStore(cliStoreDir)
      expect(cliStore.stats().specs).toBe(3)
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 240000)
})
