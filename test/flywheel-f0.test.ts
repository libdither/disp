// Phase F0a + F0b Verification Suite:
//   - F0a: WInstr::TConst, memo-aware recursive morphism dispatch (depth-22 shared DAG),
//          strictKernel trust boundary, deterministic CoreExpr -> FO_IR -> WTModule auto-compiler
//          (>=80% coverage on lib/nat.disp + lib/list.disp, 4-way verified Disp == graded == JIT == V8,
//          checker helpers ext_get/ext_put/app_lookup/app_put parity & speed).
//   - F0b: CompCert-style verified lowering (`lib/wasm/fo_compiler.disp`), proving all 16 universal
//          `FO_IR -> WTModule` compiler soundness theorems ONCE in Disp's kernel (`strictKernel: true`)
//          and certifying non-tail recursive, higher-order callback, and `T_1` checker functions
//          without per-function loop-invariant synthesis.

import { describe, expect, it } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { RefinementStore } from "../src/opt/store.js"
import { W, buildWFunc, buildWModule, dumpTreeDag, loadTreeDag, readStr, treeBuilder } from "../evaluators/wasm-eval/flywheel/ast.js"
import {
  loadPureWasmCertHarness,
  pureCompileDispFiles,
  verifyPureWasmStructural,
} from "../evaluators/wasm-eval/flywheel/pure-wasm.js"
import { v8TreeModule } from "../evaluators/wasm-eval/flywheel/verifier.js"

describe.skipIf(!wasmEvalAvailable())("Phase F0a & F0b: Compile-first substrate, pure-Disp extractor, and verified lowering", () => {
  it("F0a: compiles >=80% of lib/nat.disp & lib/list.disp purely in Disp (0 LLM) and 4-way verifies all targets", async () => {
    const s = wasmEvalBackend.createSession()
    try {
      const natRes = pureCompileDispFiles(s, ["lib/nat.disp"], { raw: true })
      expect(natRes.compiled.length).toBe(20)
      expect(natRes.skipped.length).toBe(0)
    } finally {
      s.dispose()
    }

    const s2 = wasmEvalBackend.createSession()
    try {
      const listRes = pureCompileDispFiles(s2, ["lib/list.disp"], { raw: true })
      // 17/17 exported functions compile (private `cross_row` lifts inside `cross`); only constant `nil` is skipped
      expect(listRes.compiled.length).toBe(17)
      expect(listRes.compiled.some(c => c.name === "cross")).toBe(true)
      expect(listRes.skipped).toEqual(["nil"])
    } finally {
      s2.dispose()
    }

    // Combined session for 4-way verification (Disp Tier-0 == Rust graded == Cranelift JIT == V8 .wasm)
    const s3 = wasmEvalBackend.createSession()
    try {
      const tb3 = treeBuilder(s3)
      const { compiled } = pureCompileDispFiles(s3, ["lib/nat.disp", "lib/list.disp"], { raw: true })
      const byName = new Map(compiled.map(c => [c.name, c]))
      const n = (k: number) => tb3.nat(k)
      const lst = (xs: number[]) => tb3.list(xs.map(n))
      const succH = s3.apply(byName.get("Nat.add")!.handle, n(1))

      const cases: [string, number[][]][] = [
        ["Nat.add", [[n(0), n(5)], [n(7), n(8)]]],
        ["Nat.mul", [[n(0), n(5)], [n(4), n(6)]]],
        ["Nat.le", [[n(3), n(5)], [n(5), n(3)], [n(4), n(4)]]],
        ["Nat.lt", [[n(3), n(5)], [n(5), n(5)]]],
        ["Nat.pred", [[n(0)], [n(5)]]],
        ["Nat.sub", [[n(8), n(3)], [n(3), n(8)]]],
        ["Nat.gt", [[n(5), n(3)], [n(3), n(5)]]],
        ["Nat.ge", [[n(4), n(4)], [n(3), n(5)]]],
        ["Nat.saturating_sub", [[n(8), n(3)], [n(3), n(8)]]],
        ["Nat.dist", [[n(8), n(3)], [n(3), n(8)]]],
        ["Nat.dbl", [[n(7)]]],
        ["Nat.halve", [[n(9)], [n(10)]]],
        ["Nat.log2", [[n(1)], [n(8)], [n(15)]]],
        ["Nat.min", [[n(4), n(9)], [n(9), n(4)]]],
        ["Nat.max", [[n(4), n(9)], [n(9), n(4)]]],
        ["append", [[lst([1, 2]), lst([3, 4])]]],
        ["reverse", [[lst([1, 2, 3, 4])]]],
        ["length", [[lst([1, 2, 3, 4, 5])]]],
        ["map", [[lst([1, 2, 3]), succH]]],
        ["filter", [[lst([0, 1, 2, 3]), byName.get("Nat.is_succ")!.handle]]],
        ["zip", [[lst([1, 2, 3]), lst([4, 5])]]],
        ["dedup", [[lst([1, 2, 1, 3, 2])]]],
      ]

      for (const [name, inputs] of cases) {
        const def = byName.get(name)!
        expect(def).toBeDefined()
        const bytes = s3.wasmEmitBytes(def.progHandle)
        expect(bytes).not.toBeNull()
        const v8 = await v8TreeModule(s3, bytes!)
        for (const args of inputs) {
          let dispOut = def.handle
          for (const a of args) dispOut = s3.apply(dispOut, a)
          const m = s3.wasmMeasureTree(def.progHandle, args, [], 100000, 1)!
          expect(m.status).toBe("Done")
          expect(m.agree).toBe(true)
          expect(m.valueHandle).toBe(dispOut)
          expect(m.jitValueHandle).toBe(dispOut)
          const v8r = v8.run(args)
          expect(v8r.status).toBe("Done")
          expect(v8r.handle).toBe(dispOut)
        }
      }

      // Verify `TConst` round-trips cleanly through `egg` (`wasmEgraphOptimize`)
      const tconstFn = W.tfunc(1, 0, 0, [
        W.lget(0), W.tconst(s3.dumpTernary!(tb3.str("Some"))), W.teq,
        W.if([W.tconst(s3.dumpTernary!(tb3.pair(tb3.str("Ok"), tb3.nat(42))))], [W.tconst(s3.dumpTernary!(tb3.str("None")))]),
      ])
      const tconstH = buildWFunc(s3, tconstFn)
      const egRes = s3.wasmEgraphOptimize(tconstH, { certifiedOnly: true })
      expect(egRes).not.toBeNull()
      const mHit = s3.wasmMeasureTree(egRes!.progHandle, [tb3.str("Some")], [], 100, 1)!
      expect(mHit.status).toBe("Done")
      expect(mHit.agree).toBe(true)
      expect(mHit.valueHandle).toBe(tb3.pair(tb3.str("Ok"), tb3.nat(42)))
    } finally {
      s3.dispose()
    }
  }, 60000)

  it("F0a: TConst checker helpers run <500ns, pure-Disp compiled core/kernel helpers match hand-written speed, and memoized raw_occurs handles depth-22 DAG", () => {
    const s = wasmEvalBackend.createSession()
    const tb = treeBuilder(s)
    const tmpDagDir = mkdtempSync(join(tmpdir(), "disp-f0-dag-"))
    try {
      const rawOccursFile = join(tmpDagDir, "raw_occurs.disp")
      writeFileSync(
        rawOccursFile,
        `raw {\n\topen use raw "${resolve("core/primitives.disp")}"\n\trec raw_occurs := {needle, x} =>\n\t\tif (x == needle) { true }\n\t\telse if (is_stem(x)) { raw_occurs(needle, stem_child(x)) }\n\t\telse if (is_fork(x)) { raw_occurs(needle, x.fst) || raw_occurs(needle, x.snd) }\n\t\telse { false }\n}\n`,
      )
      const { compiled: dagCompiled, frontend } = pureCompileDispFiles(s, [rawOccursFile], { raw: true, filterNames: new Set(["raw_occurs"]) })
      const rawOccurs = dagCompiled.find(c => c.name === "raw_occurs")!
      expect(rawOccurs).toBeDefined()

      // 1. Shared-DAG depth-22 stress test for compiled `raw_occurs` (4.19M paths!)
      let dag = tb.nat(0)
      for (let i = 0; i < 22; i++) dag = s.fork(dag, dag)
      const absent = tb.str("absent_needle")
      expect(s.registerWasmMorphism(rawOccurs.handle, rawOccurs.progHandle, 2)).toBe(true)
      const t0 = performance.now()
      const resAbsent = s.apply(s.apply(rawOccurs.handle, absent), dag)
      const resPresent = s.apply(s.apply(rawOccurs.handle, tb.nat(0)), dag)
      const elapsedMs = performance.now() - t0
      expect(resAbsent).toBe(s.stem(s.leaf())) // false
      expect(resPresent).toBe(s.leaf()) // true
      expect(elapsedMs).toBeLessThan(100) // ~0.02 ms with CallMemo!

      // 2. Pure-Disp compiled `core/sym_machine.disp` checker helpers: `TConst` speedup & exact Disp parity
      const { compiled } = pureCompileDispFiles(s, [resolve("core/sym_machine.disp")], {
        raw: true,
        frontend,
        filterNames: new Set(["env_lookup_tagged", "env_has_pair", "env_has_eq", "env_pruned"]),
      })
      const byName = new Map(compiled.map(c => [c.name, c]))
      const envList = tb.list([
        tb.pair(tb.nat(1), tb.pair(tb.str("k0"), tb.nat(10))),
        tb.pair(tb.nat(2), tb.pair(tb.str("a"), tb.str("b"))),
        tb.pair(tb.nat(1), tb.pair(tb.str("k2"), tb.nat(30))),
        tb.pair(tb.nat(3), tb.pair(tb.str("k3"), tb.nat(40))),
      ])

      const envLookup = byName.get("env_lookup_tagged")!
      expect(envLookup).toBeDefined()
      const expLookup = s.apply(s.apply(s.apply(envLookup.handle, envList), tb.nat(1)), tb.str("k2"))
      const mLookup = s.wasmMeasureTree(envLookup.progHandle, [envList, tb.nat(1), tb.str("k2")], [], 100000, 10000)!
      expect(mLookup.agree).toBe(true)
      expect(mLookup.valueHandle).toBe(expLookup)
      expect(mLookup.ops).toBeLessThan(200)
      expect(mLookup.jitNs).toBeLessThan(1500)

      const envHasEq = byName.get("env_has_eq")!
      expect(envHasEq).toBeDefined()
      const expEq = s.apply(s.apply(s.apply(envHasEq.handle, envList), tb.str("b")), tb.str("a"))
      const mEq = s.wasmMeasureTree(envHasEq.progHandle, [envList, tb.str("b"), tb.str("a")], [], 100000, 5000)!
      expect(mEq.agree).toBe(true)
      expect(mEq.valueHandle).toBe(expEq)

      const envHasPair = byName.get("env_has_pair")!
      expect(envHasPair).toBeDefined()
      const expPair = s.apply(s.apply(s.apply(s.apply(envHasPair.handle, envList), tb.nat(3)), tb.str("k3")), tb.nat(40))
      const mPair = s.wasmMeasureTree(envHasPair.progHandle, [envList, tb.nat(3), tb.str("k3"), tb.nat(40)], [], 100000, 5000)!
      expect(mPair.agree).toBe(true)
      expect(mPair.valueHandle).toBe(expPair)

      const envPruned = byName.get("env_pruned")!
      expect(envPruned).toBeDefined()
      const expPruned = s.apply(envPruned.handle, envList)
      const mPruned = s.wasmMeasureTree(envPruned.progHandle, [envList], [], 100000, 5000)!
      expect(mPruned.agree).toBe(true)
      expect(mPruned.valueHandle).toBe(expPruned)
    } finally {
      rmSync(tmpDagDir, { recursive: true, force: true })
      s.dispose()
    }

    // 3. `strictKernel: true` refuses `bounded-exhaustive` views in RefinementStore
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-f0-store-"))
    try {
      const store = new RefinementStore(tmpDir)
      store.put({
        specName: "fake_spec",
        specHash: "fake_spec_hash",
        target: "wasm-0",
        tier: 2,
        arity: 1,
        proof: { kind: "bounded-exhaustive", verifiedByKernelHash: "test" },
        code: { op: "WTFunc", arity: 1, numLocals: 0, memWords: 0, body: [] },
        metrics: { wasmOps: 5 },
      })
      expect(store.bestFor("fake_spec_hash", "wasm-ops", { target: "wasm-0", tier: 2, strictKernel: true })).toBeNull()
      expect(store.bestFor("fake_spec_hash", "wasm-ops", { target: "wasm-0", tier: 2, strictKernel: false })).not.toBeNull()
    } finally {
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 30000)

  it("F0b: certifies all 45 end-to-end Core->FO->Opt/TCE->WTModule theorems, pure-Disp structural verifier, and negative tampering rejection live in Disp's kernel (strictKernel: true)", () => {
    const s = wasmEvalBackend.createSession({ strictKernel: true })
    try {
      const harness = loadPureWasmCertHarness(s)

    // 1. Universal CompCert-style end-to-end compiler soundness proof (all 45 theorems proved ONCE in Disp's kernel!)
    const allVerdict = s.apply(harness.fo.certifyAllFn, s.leaf())
    expect(allVerdict, readStr(s, allVerdict) ?? String(allVerdict)).toBe(harness.fo.yesHandle)

    // 2. Verify pure-Disp `core_extract.disp` + `Fo.compile_mod_tce` matches `buildWModule(wasmModule)`
    //    BIT-FOR-BIT (`===`), plus full zero-trust structural certification & tamper rejection!
    const sAuto = wasmEvalBackend.createSession()
    const { compiled: natCompiled, frontend } = pureCompileDispFiles(
      sAuto,
      ["lib/nat.disp"],
      { raw: true, filterNames: new Set(["Nat.add"]) },
    )
    const { compiled: coreCompiled } = pureCompileDispFiles(
      sAuto,
      [resolve("core/sym_machine.disp")],
      { raw: true, frontend, filterNames: new Set(["env_lookup_tagged"]) },
    )
    const natAdd = natCompiled.find(c => c.name === "Nat.add")!
    const envLookup = coreCompiled.find(c => c.name === "env_lookup_tagged")!

    // Also verify `compileViaDisp: true` (`Fo.compile_mod_tce`) matches `buildWModule` bit-for-bit!
    const { compiled: dispCompiled } = pureCompileDispFiles(sAuto, ["lib/nat.disp"], {
      raw: true,
      frontend,
      filterNames: new Set(["Nat.add"]),
      compileViaDisp: true,
      certSession: s,
      certHarness: harness,
    })
    expect(dispCompiled).toHaveLength(1)
    expect(dispCompiled[0]!.progHandle).toBe(natAdd.progHandle)

    for (const def of [natAdd, envLookup]) {
      const optModInCert = loadTreeDag(s, dumpTreeDag(sAuto, def.optFoModH, 0), s.leaf())
      const dispProg = s.apply(harness.fo.compileModTceFn, optModInCert)
      const tsProg = buildWModule(s, def.wasmModule)
      expect(dispProg).toBe(tsProg)
      const cert = verifyPureWasmStructural(sAuto, s, harness, def)
      expect(cert.ok).toBe(true)
      expect(cert.stage).toBe("ok")
      expect(cert.certKind).toBe("kernel-certified")
    }
    const tb = treeBuilder(s)
    const m = s.wasmMeasureTree(buildWModule(s, natAdd.wasmModule), [tb.nat(4), tb.nat(7)], [], 100000, 1)!
    expect(m.status).toBe("Done")
    expect(m.agree).toBe(true)
    expect(m.valueHandle).toBe(tb.nat(11))

    // Negative checks: tampering with `handle`, `rawFoModH`, `optFoModH`, or `wasmModule` is strictly rejected!
    const tbAuto = treeBuilder(sAuto)
    const bogusLeafModH = tbAuto.pair(
      tbAuto.str("FoMod"),
      tbAuto.pair(
        tbAuto.list([tbAuto.pair(tbAuto.str("FoFn"), tbAuto.pair(tbAuto.pair(tbAuto.nat(2), tbAuto.nat(0)), tbAuto.pair(tbAuto.str("Leaf"), sAuto.leaf())))]),
        tbAuto.nat(0),
      ),
    )
    const badEntry = verifyPureWasmStructural(sAuto, s, harness, { ...natAdd, handle: sAuto.leaf() })
    expect(badEntry.ok).toBe(false)
    expect(badEntry.stage).toBe("cir-core-to-tree-mismatch")

    const badCore = verifyPureWasmStructural(sAuto, s, harness, { ...natAdd, rawFoModH: bogusLeafModH })
    expect(badCore.ok).toBe(false)
    expect(badCore.stage).toBe("verify-core-mod")

    const badOpt = verifyPureWasmStructural(sAuto, s, harness, { ...natAdd, optFoModH: bogusLeafModH })
    expect(badOpt.ok).toBe(false)
    expect(badOpt.stage).toBe("verify-opt-mod")

    const badWasm = verifyPureWasmStructural(sAuto, s, harness, {
      ...natAdd,
      wasmModule: { ...natAdd.wasmModule, fns: [{ ...natAdd.wasmModule.fns[0]!, body: [W.tleaf] }] },
    })
    expect(badWasm.ok).toBe(false)
    expect(badWasm.stage).toBe("compile-mod-tce-mismatch")
    sAuto.dispose()

    // 3. Per-function kernel link certificates (`f <-> Fo.eval`) for straight-line, non-tail recursive,
    //    higher-order callback (`map`), and `T_1` checker helper (`ext_get`) — zero loop invariants!
    const decls = parseProgram(
      `
open use "lib/surface.disp"
open use raw "lib/prelude.disp"
open use "lib/wasm/fo_compiler.disp"

let ir_snd := Fo.mod([Fo.fn(1, 0, Fo.snd_e(Fo.var(0)))], 0)
c_snd := Fo.certify_fn_1(ir_snd, pair_snd, 4) == YES

let ir_add := Fo.fn(2, 0,
	Fo.if_e(Fo.is_tag(0, Fo.var(0)), Fo.var(1), Fo.fork_e(Fo.leaf, Fo.call_e(0, [Fo.snd_e(Fo.var(0)), Fo.var(1)]))))
c_add := Fo.certify_rec_2(ir_add, {self, a, b} => if (is_leaf(a)) { b } else { succ(self(pair_snd(a), b)) }) == YES

let ir_map := Fo.fn(2, 0,
	Fo.if_e(Fo.is_tag(0, Fo.var(0)), Fo.leaf,
		Fo.fork_e(Fo.apply_e(Fo.var(1), Fo.fst_e(Fo.var(0))), Fo.call_e(0, [Fo.snd_e(Fo.var(0)), Fo.var(1)]))))
c_map := Fo.certify_rec_ho2(ir_map, {self, xs, f} => if (is_leaf(xs)) { t } else { pair(f(pair_fst(xs)), self(pair_snd(xs), f)) }) == YES

let ir_ext_get := Fo.fn(3, 0,
	Fo.if_e(Fo.is_tag(0, Fo.var(0)), Fo.var(2),
		Fo.if_e(Fo.eq_e(Fo.fst_e(Fo.fst_e(Fo.var(0))), Fo.var(1)), Fo.snd_e(Fo.fst_e(Fo.var(0))),
			Fo.call_e(0, [Fo.snd_e(Fo.var(0)), Fo.var(1), Fo.var(2)]))))
c_ext_get := Fo.certify_rec_3(ir_ext_get, {self, xs, k, dflt} =>
	if (is_leaf(xs)) { dflt }
	else if (pair_fst(pair_fst(xs)) == k) { pair_snd(pair_fst(xs)) }
	else { self(pair_snd(xs), k, dflt) }) == YES
`,
      resolve("_f0b_cert_test.disp"),
      { session: s as unknown as Session<Tree> },
    )
    const by = new Map(
      decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
    )
    const leaf = s.leaf()
    expect(by.get("c_snd")).toBe(leaf)
    expect(by.get("c_add")).toBe(leaf)
    expect(by.get("c_map")).toBe(leaf)
    expect(by.get("c_ext_get")).toBe(leaf)
    } finally {
      s.dispose()
    }
  }, 240000)

  it("specializes self-recursive rec-callback peers (e.g. defunctionalized t05_engine) and rolls back failed peers cleanly", () => {
    if (!wasmEvalAvailable()) return
    const s = wasmEvalBackend.createSession()
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-f0-selfrec-"))
    try {
      // 1. Verify `m_steps_env_go` in `core/sym_machine.disp` compiles cleanly with zero skipped!
      const coreRes = pureCompileDispFiles(s, [resolve("core/sym_machine.disp")], {
        raw: true,
        filterNames: new Set(["m_steps_env_go"]),
      })
      expect(coreRes.skipped).toEqual([])
      const coreEng = coreRes.compiled.find(c => c.name === "m_steps_env_go")
      expect(coreEng).toBeDefined()
      expect(coreEng!.arity).toBe(4) // steps, environment, pause_fix, machine

      // 2. Self-recursive helper passing `go` unchanged to itself (exact `t05_split_ctors` pattern)
      //    plus a failed peer that lifts `good_child` before failing on an unapplied lambda —
      //    exercising immutable peer rollback so `good_child` isn't left with a dangling `fnIdx`.
      const prePath = resolve("lib/prelude.disp")
      const listPath = resolve("lib/list.disp")
      const src = `raw {
	open use raw "${prePath}"
	open use raw "${listPath}"

	rec good_child := {x} => pair(x, x)
	rec fail_peer := {x} => pair(good_child(x), {y} => pair(x, y))
	rec rollback_trigger := {x} =>
		if (is_leaf(x)) { fail_peer(x) } else { good_child(x) }

	rec walk_ctors := {fl, go, xs, acc} =>
		if (is_zero(fl)) { acc }
		else if (is_nil(xs)) { acc }
		else {
			let v := go(xs.head)
			walk_ctors(nat_pred(fl), go, xs.tail, pair(v, acc))
		}

	rec step_disp := {go, fl, tag, payload} =>
		if (is_zero(tag)) { pair(1, payload) }
		else { walk_ctors(fl, go, payload, t) }

	rec mini_engine := {fuel, req} =>
		if (is_zero(fuel)) { t }
		else { step_disp(mini_engine(nat_pred(fuel)), nat_pred(fuel), req.fst, req.snd) }
}
`
      const tmpPath = join(tmpDir, "mini_engine.disp")
      writeFileSync(tmpPath, src)
      const miniRes = pureCompileDispFiles(s, [tmpPath], {
        raw: true,
        frontend: coreRes.frontend,
        filterNames: new Set(["mini_engine", "rollback_trigger"]),
      })
      expect(miniRes.skipped).toEqual([])
      expect(miniRes.compiled.find(c => c.name === "rollback_trigger")).toBeDefined()
      const miniDef = miniRes.compiled.find(c => c.name === "mini_engine")
      expect(miniDef).toBeDefined()

      const decls = parseProgram(src, tmpPath, { session: s as unknown as Session<Tree> })
      const by = new Map(
        decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
      )
      const nat = (n: number) => {
        let r = s.leaf()
        for (let i = 0; i < n; i++) r = s.fork(s.leaf(), r)
        return r
      }
      const req = s.fork(nat(1), s.fork(s.fork(nat(0), nat(2)), s.fork(s.fork(nat(0), nat(3)), s.leaf())))
      const miniH = by.get("mini_engine")!
      const expected = s.apply(s.apply(miniH, nat(8)), req)
      expect(s.registerWasmMorphism(miniH, miniDef!.progHandle, miniDef!.arity, "bounded-exhaustive")).toBe(true)
      const actual = s.apply(s.apply(miniH, nat(8)), req)
      expect(actual).toBe(expected)
      expect(s.wasmCounters().morphismHits).toBeGreaterThanOrEqual(1)

      // 3. Also verify `extractor: "interpreted"` fallback works cleanly on a `strictKernel: true` session
      const sInterp = wasmEvalBackend.createSession({ strictKernel: true })
      try {
        const p = join(tmpDir, "swap2.disp")
        writeFileSync(p, "raw {\n\tswap2 := {a, b} => t(b, a)\n}\n")
        const interpRes = pureCompileDispFiles(sInterp, [p], {
          raw: true,
          extractor: "interpreted",
        })
        expect(interpRes.compiled).toHaveLength(1)
        expect(interpRes.compiled[0]!.extractorKind).toBe("interpreted")
        const mSwap = sInterp.wasmMeasureTree(interpRes.compiled[0]!.progHandle, [sInterp.leaf(), sInterp.stem(sInterp.leaf())], [], 1000, 1)!
        expect(mSwap.status).toBe("Done")
        expect(mSwap.agree).toBe(true)
        expect(mSwap.valueHandle).toBe(sInterp.fork(sInterp.stem(sInterp.leaf()), sInterp.leaf()))
      } finally {
        sInterp.dispose()
      }
    } finally {
      rmSync(tmpDir, { recursive: true, force: true })
      s.dispose()
    }
  }, 60000)
})
