// Comprehensive verification suite for the 4 fundamental flywheel upgrades:
//   1. Certification soundness boundary (InnerFix closure, pure-Disp U64 compilation,
//      universal/parametric compiler certs, `ts-validated` tier, `requireKernelHash` enforcement)
//   2. FO_IR unification (arity 5..8 morphisms, cross-function U64 fusion, recursive unboxed
//      `WFunc` worker/wrapper promotion, MaxSAT DAG-to-Let extraction, high-level `DispTerm` rule mining)
//   3. Calibrated hardware cost model + multi-size asymptotic profiler + persistent profile cache
//   4. Self-hosted Disp e-graph saturation/extraction (`lib/search/egraph.disp`), self-hosted `FO_IR`
//      optimizer (`lib/wasm/fo_opt.disp`), and verified linear-memory structures (`lib/search/linmem.disp`)
//      compiled to native `WTModule` with measured `G_k > 1` self-compounding speedup.

import { describe, expect, it } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { RefinementStore, computeKernelHash, hashTreeHandle } from "../src/opt/store.js"
import { loadProfileCache, mergeProfileSnapshot, rankHotDefsFromProfile } from "../src/opt/profile-cache.js"
import { createOptInstaller } from "../src/run.js"
import { W, buildWModule, treeBuilder } from "../evaluators/wasm-eval/flywheel/ast.js"
import {
  autoCompileDispFiles,
  checkExtraction,
  verifyBaseFoProvenance,
  encodeFoModuleToDisp,
  loadFoKernelCertHarness,
  lowerFoModuleToWasm,
} from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { pureCompileDispFiles } from "../evaluators/wasm-eval/flywheel/pure-wasm.js"
import {
  lowerUnboxedNatRegions,
  optimizeFoWithEgraph,
  promoteModuleUnboxedNat,
  resolveListHandles,
  resolveNatHandles,
} from "../evaluators/wasm-eval/flywheel/fo-layer1.js"
import {
  calibrateHardwareCostModel,
  makeCalibratedDispCost,
  makeCalibratedEgraphWeights,
  measureModuleMultiSize,
  predictModuleLatencyNs,
} from "../evaluators/wasm-eval/flywheel/cost-model.js"
import { mineDispTermRules } from "../evaluators/wasm-eval/flywheel/rule-miner.js"

describe.skipIf(!wasmEvalAvailable())("Fundamental Flywheel Upgrades (Pillars 1-4)", () => {
  it("checks changed evidence even when the source handle has already been transferred", () => {
    const source = wasmEvalBackend.createSession()
    const verifier = wasmEvalBackend.createSession({ strictKernel: true })
    try {
      const harness = loadFoKernelCertHarness(verifier)
      const { compiled, coreByHandle } = autoCompileDispFiles(source, ["lib/nat.disp"], {
        raw: true, filterNames: new Set(["Nat.add"]),
      })
      const def = compiled.find(d => d.name === "Nat.add")!
      const memo = new Map<number, number>()
      const check = (candidate: typeof def) =>
        verifyBaseFoProvenance(source, verifier, harness, candidate, def.foModule, coreByHandle, memo)
      const checked = check(def)
      expect(checked.ok).toBe(true)
      const provenance = def.provenance!
      const fnSpecs = [...provenance.fnSpecs]
      fnSpecs[0] = { kind: "top", cir: { tag: "lit", t: source.leaf() as unknown as Tree } }
      expect(check({ ...def, provenance: { ...provenance, fnSpecs } })).toMatchObject({
        ok: false, stage: "coreToTree-mismatch",
      })
      const mod = checked.baseFoModH!
      expect(checkExtraction(verifier, harness.certifyExtractionFn, memo.get(def.handle)!, mod, mod, verifier.leaf()))
        .toEqual({ ok: false, stage: "malformed-provenance" })
    } finally {
      source.dispose()
      verifier.dispose()
    }
  }, 120_000)

  it("Pillar 1: closes InnerFix entry/peer bypass and enforces strictKernel + requireKernelHash + ts-validated tier", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-p1-sound-"))
    try {
      // 1. `Fo.verify_core_mod` rejects an adversarial `"InnerFix"` entry spec!
      const s = wasmEvalBackend.createSession({ strictKernel: true })
      const harness = loadFoKernelCertHarness(s)
      const tb = treeBuilder(s)
      const leaf = s.leaf()
      const noneH = tb.pair(tb.str("None"), leaf)
      const bogusMod = tb.pair(
        tb.str("FoMod"),
        tb.pair(
          tb.list([tb.pair(tb.str("FoFn"), tb.pair(tb.pair(tb.nat(1), tb.nat(0)), tb.pair(tb.str("Leaf"), leaf)))]),
          tb.nat(0),
        ),
      )
      const bogusSpecs = tb.list([tb.pair(tb.str("InnerFix"), leaf)])
      let vc = s.apply(harness.verifyCoreModFn, tb.list([]))
      vc = s.apply(vc, tb.list([]))
      vc = s.apply(vc, tb.list([]))
      vc = s.apply(vc, noneH)
      vc = s.apply(vc, bogusSpecs)
      vc = s.apply(vc, bogusMod)
      // Must return `false` (`stem(leaf)`), NOT `true` (`leaf`)!
      expect(vc).toBe(s.stem(leaf))

      // 2. `createOptInstaller` under `strictKernel: true` rejects `"ts-validated"` views AND stale `kernelHash` views!
      const store = new RefinementStore(dir)
      const decls = parseProgram(
        `open use raw "${resolve("lib/prelude.disp")}"\nmy_dup := {x} => pair(x, t(x))\n`,
        join(dir, "id.disp"),
        { session: s as unknown as Session<Tree> },
      )
      const idDef = decls.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "my_dup")!
      const idH = idDef.tree as unknown as number
      const specHash = hashTreeHandle(s, idH)
      const idProg = W.tmodule([W.tfunc(1, 0, 0, [W.lget(0), W.lget(0), W.tmkstem, W.tmkfork])], 0)

      // Store a `"ts-validated"` view + a stale `"kernel-certified"` view
      store.put({
        specName: "my_dup",
        specHash,
        tier: 2,
        target: "wasm-0",
        arity: 1,
        code: idProg,
        proof: { kind: "ts-validated", certName: "ts-only", verifiedByKernelHash: computeKernelHash() },
        metrics: { jitNs: 10, wasmOps: 4 },
      })
      store.put({
        specName: "my_dup",
        specHash,
        tier: 2,
        target: "wasm-0",
        arity: 1,
        code: W.tmodule([W.tfunc(1, 0, 0, [W.lget(0), W.lset(0), W.lget(0), W.lget(0), W.tmkstem, W.tmkfork])], 0),
        proof: { kind: "kernel-certified", certName: "stale", verifiedByKernelHash: "000000000000000000000000" },
        metrics: { jitNs: 12, wasmOps: 6 },
      })

      const sStrict = wasmEvalBackend.createSession({ strictKernel: true })
      const inst = createOptInstaller(sStrict as unknown as Session<Tree>, {
        objective: "x86-latency",
        storeDir: dir,
      })!
      parseProgram(`open use raw "${resolve("lib/prelude.disp")}"\nmy_dup := {x} => pair(x, t(x))\n`, join(dir, "run_strict.disp"), {
        session: sStrict as unknown as Session<Tree>,
        onItem: inst.onParseItem,
      })
      // Neither ts-validated nor stale kernel-hash view may be installed under strictKernel!
      expect(inst.installed.length).toBe(0)
      expect(inst.skippedStrict).toContain("my_dup")
      expect(sStrict.registerWasmMorphism(idH, buildWModule(sStrict, idProg), 1, "ts-validated")).toBe(false)

      sStrict.dispose()
      s.dispose()
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 60000)

  it("Pillar 2: supports arity-6 morphisms, cross-fn U64 fusion, recursive unboxed WFunc workers, DAG-to-Let extraction, and high-level DispTerm rule mining", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-p2-unify-"))
    try {
      const s = wasmEvalBackend.createSession()
      const tb = treeBuilder(s)
      const n = (k: number) => tb.nat(k)
      const lst = (xs: number[]) => tb.list(xs.map(n))

      const srcFile = join(dir, "p2_sample.disp")
      writeFileSync(
        srcFile,
        [
          `raw {`,
          `  open use raw "${resolve("lib/prelude.disp")}"`,
          `  open use raw "${resolve("lib/nat.disp")}"`,
          `  open use raw "${resolve("lib/list.disp")}"`,
          `  pack6 := {a, b, c, d, e, f} => pair(pair(a, b), pair(pair(c, d), pair(e, f)))`,
          `  sq := {x} => Nat.mul(x, x)`,
          `  dist2 := {a, b} => Nat.add(sq(a), sq(b))`,
          `  rec sum_to := {k} => if (is_zero(k)) { zero } else { Nat.add(k, sum_to(nat_pred(k))) }`,
          `  rec fib_n := {k} => if (Nat.le(k, 1)) { k } else { Nat.add(fib_n(nat_pred(k)), fib_n(nat_pred(nat_pred(k)))) }`,
          `  shared_len := {xs, ys} => Nat.add(length(append(xs, ys)), length(append(xs, ys)))`,
          `}`,
        ].join("\n") + "\n",
      )

      // 1. Arity-6 morphism registration & live dispatch (`MAX_ARITY = 8`)
      const { compiled: baseCompiled } = autoCompileDispFiles(s, [srcFile], {
        raw: true,
        filterNames: new Set(["pack6", "sum_to", "fib_n", "shared_len"]),
      })
      const pack6 = baseCompiled.find(d => d.name === "pack6")!
      expect(pack6.arity).toBe(6)
      let expected6 = pack6.handle
      const sixArgs = [n(1), n(2), n(3), n(4), n(5), n(6)]
      for (const a of sixArgs) expected6 = s.apply(expected6, a)
      expect(s.registerWasmMorphism(pack6.handle, pack6.progHandle, 6)).toBe(true)
      const beforeHits = s.wasmCounters().morphismHits
      let got6 = pack6.handle
      for (const a of sixArgs) got6 = s.apply(got6, a)
      expect(got6).toBe(expected6)
      expect(s.wasmCounters().morphismHits).toBeGreaterThan(beforeHits)

      // 2. Cross-function U64 region fusion (`dist2(a, b) = Nat.add(sq(a), sq(b))` -> 1 single fused `u64Nat` fn!)
      const sFused = wasmEvalBackend.createSession()
      const tbFused = treeBuilder(sFused)
      const { compiled: fusedCompiled } = autoCompileDispFiles(sFused, [srcFile], {
        raw: true,
        filterNames: new Set(["dist2"]),
        unboxedNat: true,
      })
      const dist2 = fusedCompiled.find(d => d.name === "dist2")!
      expect(dist2.foModule.fns.length).toBe(1) // `sq` fused straight into `dist2`'s single `u64Nat` region!
      const mDist = sFused.wasmMeasureTree(dist2.progHandle, [tbFused.nat(30), tbFused.nat(40)], [], 500_000, 10)!
      expect(mDist.status).toBe("Done")
      expect(mDist.agree).toBe(true)
      expect(mDist.valueHandle).toBe(tbFused.nat(2500))
      sFused.dispose()

      // 3. Inter-procedural recursive unboxed `WFunc` worker/wrapper promotion (`sum_to` & `fib_n`)
      const sumDef = baseCompiled.find(d => d.name === "sum_to")!
      const natH = resolveNatHandles(s)
      const sumU64 = lowerUnboxedNatRegions(sumDef.foModule, { natHandles: natH, provenance: sumDef.provenance })
      const promoted = promoteModuleUnboxedNat(sumU64.module)
      expect(promoted.promoted).toBe(true)
      expect(promoted.workerNames.some(w => w.includes("sum_to"))).toBe(true)
      expect(promoted.module.fns.some(f => f.isWordFn === true)).toBe(true)
      const promotedProgH = buildWModule(s, lowerFoModuleToWasm(promoted.module))
      const mBaseSum = s.wasmMeasureTree(sumDef.progHandle, [n(80)], [], 2_000_000, 10)!
      const mPromSum = s.wasmMeasureTree(promotedProgH, [n(80)], [], 2_000_000, 10)!
      expect(mPromSum.status).toBe("Done")
      expect(mPromSum.agree).toBe(true)
      expect(mPromSum.valueHandle).toBe(mBaseSum.valueHandle) // 80 * 81 / 2 = 3240
      expect(mPromSum.ops).toBeLessThan(mBaseSum.ops) // strictly fewer ops even with 3240-step unary output encoding!

      // On `fib_n(14) = 377`, internal work dominates boundary encoding -> massive op & ns reduction!
      const fibDef = baseCompiled.find(d => d.name === "fib_n")!
      const fibU64 = lowerUnboxedNatRegions(fibDef.foModule, { natHandles: natH, provenance: fibDef.provenance })
      const promFib = promoteModuleUnboxedNat(fibU64.module)
      expect(promFib.promoted).toBe(true)
      const promFibProgH = buildWModule(s, lowerFoModuleToWasm(promFib.module))
      const mBaseFib = s.wasmMeasureTree(fibDef.progHandle, [n(14)], [], 2_000_000, 10)!
      const mPromFib = s.wasmMeasureTree(promFibProgH, [n(14)], [], 2_000_000, 10)!
      expect(mPromFib.status).toBe("Done")
      expect(mPromFib.agree).toBe(true)
      expect(mPromFib.valueHandle).toBe(mBaseFib.valueHandle)
      expect(mPromFib.ops).toBeLessThan(mBaseFib.ops / 4)
      expect(mPromFib.jitNs ?? 0).toBeLessThan((mBaseFib.jitNs ?? Infinity) / 2)

      // Guard safety: non-Nat input traps cleanly for Tier-0 Disp fallback
      const mTrapSum = s.wasmMeasureTree(promotedProgH, [s.stem(s.leaf())], [], 100_000, 1)!
      expect(mTrapSum.status).toBe("Trap")
      expect(mTrapSum.agree).toBe(true)

      // 4. DAG-aware MaxSAT extraction inside `optimizeFoWithEgraph` (`shared_len`)
      const sharedDef = baseCompiled.find(d => d.name === "shared_len")!
      const listH = resolveListHandles(s)
      const egShared = optimizeFoWithEgraph(sharedDef.foModule, {
        listHandles: listH,
        natHandles: natH,
        provenance: sharedDef.provenance,
        dagExtract: true,
      })
      expect(egShared.improved).toBe(true)
      const sharedProgH = buildWModule(s, lowerFoModuleToWasm(egShared.module))
      const mShOrig = s.wasmMeasureTree(sharedDef.progHandle, [lst([1, 2, 3]), lst([4, 5])], [], 200_000, 5)!
      const mShOpt = s.wasmMeasureTree(sharedProgH, [lst([1, 2, 3]), lst([4, 5])], [], 200_000, 5)!
      expect(mShOpt.status).toBe("Done")
      expect(mShOpt.agree).toBe(true)
      expect(mShOpt.valueHandle).toBe(mShOrig.valueHandle)
      expect(mShOpt.ops).toBeLessThan(mShOrig.ops)

      // 5. High-level `DispTerm` cvec rule miner (0 LLM tokens, live strictKernel certified!)
      const sCert = wasmEvalBackend.createSession({ strictKernel: true })
      const mined = mineDispTermRules(s, { domain: "both", certSession: sCert, certifyInKernel: true, maxRules: 8 })
      expect(mined.termsEnumerated).toBeGreaterThan(20)
      expect(mined.admitted.length).toBeGreaterThanOrEqual(4)
      for (const r of mined.admitted) {
        expect(r.certified).toBe(true)
        expect(r.costAfter).toBeLessThan(r.costBefore)
      }
      sCert.dispose()
      s.dispose()
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 120000)

  it("Pillar 3: calibrates real hardware cost weights, fits multi-size scaling orders, and persists profile cache rankings", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-p3-cost-"))
    try {
      const s = wasmEvalBackend.createSession()
      const tb = treeBuilder(s)

      // 1. Live Cranelift hardware cost model calibration
      const model = calibrateHardwareCostModel(s, { reps: 150 })
      expect(model.wordOpNs).toBeGreaterThan(0)
      expect(model.treeAllocNs).toBeGreaterThan(model.wordOpNs)
      expect(model.tapplyNs).toBeGreaterThan(model.wordOpNs)
      const egW = makeCalibratedEgraphWeights(model)
      expect(egW.treeAllocWeight).toBeGreaterThanOrEqual(2)
      const dispCost = makeCalibratedDispCost(model)
      expect(dispCost("rev", [1])).toBeGreaterThan(dispCost("dbl", [1]))

      // 2. Calibrated latency prediction distinguishes word-only vs tree-allocating modules
      const wordMod = W.module([W.func(2, 0, 0, [W.lget(0), W.lget(1), W.bin("Add")])], 0)
      const allocMod = W.tmodule([W.tfunc(2, 0, 0, [W.lget(0), W.lget(1), W.tmkfork, W.lget(0), W.tapply])], 0)
      expect(predictModuleLatencyNs(allocMod, model)).toBeGreaterThan(predictModuleLatencyNs(wordMod, model))

      // 3. Multi-size asymptotic scaling profiler distinguishes O(n^2) `reverse` vs O(n) DiffList `reverse`!
      const { compiled: baseRev } = pureCompileDispFiles(s, ["lib/list.disp"], {
        raw: true,
        filterNames: new Set(["reverse"]),
      })
      const sOptRev = wasmEvalBackend.createSession()
      const tbOptRev = treeBuilder(sOptRev)
      const { compiled: optRev } = autoCompileDispFiles(sOptRev, ["lib/list.disp"], {
        raw: true,
        filterNames: new Set(["reverse"]),
        egraphOpt: true,
      })
      const mkList = (k: number) => [tb.list(Array.from({ length: k }, (_, i) => tb.nat(i & 7)))]
      const mkListOpt = (k: number) => [tbOptRev.list(Array.from({ length: k }, (_, i) => tbOptRev.nat(i & 7)))]
      const profQuad = measureModuleMultiSize(s, baseRev[0].progHandle, mkList, { sizes: [8, 24, 64], reps: 15 })!
      const profLin = measureModuleMultiSize(sOptRev, optRev[0].progHandle, mkListOpt, { sizes: [8, 24, 64], reps: 15 })!
      expect(profQuad.scalingOrder).toBe("O(n^2)")
      expect(profLin.scalingOrder).toBe("O(n)")
      expect(profLin.medianJitNs).toBeLessThan(profQuad.medianJitNs)
      sOptRev.dispose()

      // 4. Persistent profile cache round-trip & hot-def ranking
      const profPath = join(dir, "profiles.json")
      mergeProfileSnapshot(
        "test-suite",
        new Map([
          ["cold_helper", { calls: 3, inclusiveSteps: 30, selfSteps: 30 }],
          ["hot_engine", { calls: 400, inclusiveSteps: 800_000, selfSteps: 500_000 }],
        ]),
        profPath,
      )
      const loaded = loadProfileCache(profPath)
      const ranked = rankHotDefsFromProfile(loaded)
      expect(ranked[0].name).toBe("hot_engine")
      expect(ranked[0].estTotalSavingsMs).toBeGreaterThan(ranked[1].estTotalSavingsMs)

      s.dispose()
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 60000)

  it("Pillar 4: self-hosts verified linear-memory structures, Disp e-graph saturation/extraction, and Disp FO_IR optimizer with measured G_k > 1 speedup", () => {
    // 1. `lib/search/linmem.disp` kernel-verifies under `strictKernel: true` (read-after-write laws!)
    const sStrict = wasmEvalBackend.createSession({ strictKernel: true })
    const lmDecls = parseProgram(
      `open use "${resolve("lib/search/linmem.disp")}"\n_ok_same := lm_law_get_set_same\n_ok_other := lm_law_get_set_other\n`,
      resolve("_p4_linmem_check.disp"),
      { session: sStrict as unknown as Session<Tree> },
    )
    expect(lmDecls.some(d => d.kind === "Def" && d.name === "_ok_same")).toBe(true)
    expect(lmDecls.some(d => d.kind === "Def" && d.name === "_ok_other")).toBe(true)
    sStrict.dispose()

    // 2. Self-hosted Disp e-graph saturation + extraction (`eg_optimize_term` in `lib/search/egraph.disp`):
    //    auto-compiles to native `WTModule`, saturates `rev(rev(x)) => x` + `append(x, nil) => x`,
    //    matches pure Disp bit-for-bit, and runs >3x faster natively (`G_k > 1`)!
    const s = wasmEvalBackend.createSession()
    const tb = treeBuilder(s)
    const { compiled: egCompiled, frontend: p4Frontend } = pureCompileDispFiles(s, ["lib/search/egraph.disp"], {
      raw: true,
      filterNames: new Set(["eg_optimize_term"]),
    })
    const egOptDef = egCompiled.find(d => d.name === "eg_optimize_term")!
    expect(egOptDef).toBeDefined()

    const term = (op: string, args: number[]) => tb.pair(tb.str(op), tb.list(args))
    const pvar = (nm: string) => tb.pair(tb.str("PVar"), tb.str(nm))
    const pnode = (op: string, args: number[]) => tb.pair(tb.str("PNode"), tb.pair(tb.str(op), tb.list(args)))
    const rule = (l: number, r: number) => tb.pair(l, r)

    // Term: `rev(rev(append(xs, nil)))` -> should extract to `xs`!
    const inputTerm = term("rev", [term("rev", [term("append", [term("xs", []), term("nil", [])])])])
    const expectedTerm = term("xs", [])
    const rulesList = tb.list([
      rule(pnode("rev", [pnode("rev", [pvar("x")])]), pvar("x")),
      rule(pnode("append", [pvar("x"), pnode("nil", [])]), pvar("x")),
    ])
    const fuelH = tb.nat(4)

    const tEgDisp0 = performance.now()
    const dispEgOut = s.apply(s.apply(s.apply(egOptDef.handle, inputTerm), rulesList), fuelH)
    const dispEgMs = performance.now() - tEgDisp0
    expect(dispEgOut).toBe(expectedTerm)

    const mEg = s.wasmMeasureTree(egOptDef.progHandle, [inputTerm, rulesList, fuelH], [], 5_000_000, 10)!
    expect(mEg.status).toBe("Done")
    expect(mEg.agree).toBe(true)
    expect(mEg.valueHandle).toBe(expectedTerm)
    expect((mEg.jitNs ?? 0) / 1e6).toBeLessThan(dispEgMs) // native compiled e-graph beats pure Disp (`G_k > 1`)!

    // 3. Self-hosted Disp `FO_IR` optimizer (`fo_opt_mod` in `lib/wasm/fo_opt.disp`):
    //    auto-compiles ITSELF to native `WTModule`, optimizes a messy `FoMod` (copy-prop + dead-let +
    //    `Fst(Fork)` + `If(Leaf)` + `Triage(Fork)`), matches pure Disp bit-for-bit, and achieves `G_k > 1`!
    const { compiled: foOptCompiled } = pureCompileDispFiles(s, ["lib/wasm/fo_opt.disp"], {
      raw: true,
      frontend: p4Frontend,
      filterNames: new Set(["fo_opt_mod"]),
    })
    const foOptDef = foOptCompiled.find(d => d.name === "fo_opt_mod")!
    expect(foOptDef).toBeDefined()

    // Build a messy `FoMod` AST:
    //   let s1 := var(0); let dead := fork(var(0), var(1));
    //   if (is_tag(0, leaf)) { fst(fork(var(s1), leaf)) } else { var(1) }
    // Should collapse all the way down to `Var(0)`!
    const messyMod = encodeFoModuleToDisp(s, {
      fns: [
        {
          name: "messy",
          params: ["a", "b"],
          body: {
            tag: "let",
            name: "s1",
            val: { tag: "var", name: "a" },
            body: {
              tag: "let",
              name: "dead",
              val: { tag: "fork", l: { tag: "var", name: "a" }, r: { tag: "var", name: "b" } },
              body: {
                tag: "if",
                cond: { tag: "isTag", target: 0, x: { tag: "leaf" } },
                then: { tag: "fst", x: { tag: "fork", l: { tag: "var", name: "s1" }, r: { tag: "leaf" } } },
                els: { tag: "var", name: "b" },
              },
            },
          },
        },
      ],
      entry: 0,
    }).modHandle
    const expectedCleanMod = tb.pair(
      tb.str("FoMod"),
      tb.pair(
        tb.list([
          tb.pair(
            tb.str("FoFn"),
            tb.pair(tb.pair(tb.nat(2), tb.nat(2)), tb.pair(tb.str("Var"), tb.nat(0))),
          ),
        ]),
        tb.nat(0),
      ),
    )

    // Benchmark pure Disp `fo_opt_mod` (cold) vs self-compiled Cranelift `fo_opt_mod`!
    s.clearCaches?.()
    const tFoDisp0 = performance.now()
    const dispFoOut = s.apply(foOptDef.handle, messyMod)
    const dispFoMs = performance.now() - tFoDisp0
    expect(dispFoOut).toBe(expectedCleanMod)

    const mFoOpt = s.wasmMeasureTree(foOptDef.progHandle, [messyMod], [], 2_000_000, 50)!
    expect(mFoOpt.status).toBe("Done")
    expect(mFoOpt.agree).toBe(true)
    expect(mFoOpt.valueHandle).toBe(expectedCleanMod)
    expect((mFoOpt.jitNs ?? 0) / 1e6).toBeLessThan(dispFoMs) // self-compounding `G_k > 1` on the compiler itself!

    s.dispose()
  }, 120000)
})
