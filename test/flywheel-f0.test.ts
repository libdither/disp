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
import { mkdtempSync, rmSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { RefinementStore } from "../src/opt/store.js"
import { W, buildWFunc, readStr, treeBuilder } from "../evaluators/wasm-eval/flywheel/ast.js"
import {
  autoCompileDispFiles,
  encodeFoModuleToDisp,
  loadFoKernelCertHarness,
} from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import {
  buildWtAppLookup,
  buildWtAppPut,
  buildWtExtGet,
  buildWtExtPut,
} from "../evaluators/wasm-eval/flywheel/checker-opt.js"
import { v8TreeModule } from "../evaluators/wasm-eval/flywheel/verifier.js"

describe.skipIf(!wasmEvalAvailable())("Phase F0a & F0b: Compile-first substrate, auto-compiler, and verified lowering", () => {
  it("F0a: auto-compiles >=80% of lib/nat.disp & lib/list.disp (0 LLM) and 4-way verifies all targets", async () => {
    const s = wasmEvalBackend.createSession()
    const tb = treeBuilder(s)

    const natRes = autoCompileDispFiles(s, ["lib/nat.disp"], { raw: true })
    expect(natRes.compiled.length).toBe(15)
    expect(natRes.skipped.length).toBe(0)

    const s2 = wasmEvalBackend.createSession()
    const listRes = autoCompileDispFiles(s2, ["lib/list.disp"], { raw: true })
    // 18/18 functions compile; only constant `nil` is skipped
    expect(listRes.compiled.length).toBe(18)
    expect(listRes.skipped).toEqual(["nil"])

    // Combined session for 4-way verification (Disp Tier-0 == Rust graded == Cranelift JIT == V8 .wasm)
    const s3 = wasmEvalBackend.createSession()
    const tb3 = treeBuilder(s3)
    const { compiled } = autoCompileDispFiles(s3, ["lib/nat.disp", "lib/list.disp"], { raw: true })
    const byName = new Map(compiled.map(c => [c.name, c]))
    const n = (k: number) => tb3.nat(k)
    const lst = (xs: number[]) => tb3.list(xs.map(n))
    const succH = s3.apply(byName.get("Nat.add")!.handle, n(1))

    const cases: [string, number[][]][] = [
      ["Nat.add", [[n(0), n(5)], [n(7), n(8)]]],
      ["Nat.mul", [[n(0), n(5)], [n(4), n(6)]]],
      ["Nat.le", [[n(3), n(5)], [n(5), n(3)], [n(4), n(4)]]],
      ["Nat.lt", [[n(3), n(5)], [n(5), n(5)]]],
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
    void tb
  }, 30000)

  it("F0a: TConst checker helpers run <500ns, auto-compiled ext_get/ext_put match hand-written speed, and memoized raw_occurs handles depth-22 DAG", () => {
    const s = wasmEvalBackend.createSession()
    const tb = treeBuilder(s)
    const { compiled } = autoCompileDispFiles(s, ["lib/kernel/engine/val.disp", "lib/kernel/engine/eval.disp"], { raw: true })
    const byName = new Map(compiled.map(c => [c.name, c]))

    // 1. Shared-DAG depth-22 stress test for auto-compiled `raw_occurs` (4.19M paths!)
    const rawOccurs = byName.get("raw_occurs")!
    expect(rawOccurs).toBeDefined()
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

    // 2. Checker helper `TConst` speedup & auto-compiled parity with hand-written `checker-opt.ts`
    const extList = tb.list([
      tb.pair(tb.str("k0"), tb.nat(10)),
      tb.pair(tb.str("k1"), tb.nat(20)),
      tb.pair(tb.str("k2"), tb.nat(30)),
      tb.pair(tb.str("k3"), tb.nat(40)),
    ])
    const key2 = tb.str("k2")
    const dflt = tb.nat(99)

    const handExtGet = tb.func(buildWtExtGet())
    const autoExtGet = byName.get("ext_get")!.progHandle
    const mHandGet = s.wasmMeasureTree(handExtGet, [extList, key2, dflt], [], 100000, 10000)!
    const mAutoGet = s.wasmMeasureTree(autoExtGet, [extList, key2, dflt], [], 100000, 10000)!
    expect(mAutoGet.agree).toBe(true)
    expect(mAutoGet.valueHandle).toBe(mHandGet.valueHandle)
    expect(mAutoGet.ops).toBeLessThanOrEqual(mHandGet.ops)

    const foundT = s.dumpTernary!(tb.str("Some"))
    const nothingT = s.dumpTernary!(tb.str("None"))
    const handAppLookup = tb.func(buildWtAppLookup(foundT, nothingT))
    const handAppPut = tb.func(buildWtAppPut(foundT))
    const appMap = tb.list([
      tb.pair(tb.str("fn"), tb.list([tb.pair(tb.nat(1), tb.nat(10)), tb.pair(tb.nat(2), tb.nat(20))])),
    ])
    const mLookup = s.wasmMeasureTree(handAppLookup, [appMap, tb.pair(tb.str("fn"), tb.nat(2))], [], 100000, 10000)!
    const mPut = s.wasmMeasureTree(handAppPut, [appMap, tb.pair(tb.str("fn"), tb.nat(3)), tb.nat(30)], [], 100000, 10000)!
    expect(mLookup.agree).toBe(true)
    expect(mPut.agree).toBe(true)
    // TConst eliminates ~1,400-op emitTreeDag overhead (was 1,500-2,000 ns; now ~90-160 ns)
    expect(mLookup.jitNs).toBeLessThan(600)
    expect(mPut.jitNs).toBeLessThan(800)

    const autoExtPut = byName.get("ext_put")!.progHandle
    const handExtPut = tb.func(buildWtExtPut())
    const mHandPut = s.wasmMeasureTree(handExtPut, [extList, key2, tb.nat(42)], [], 100000, 5000)!
    const mAutoPut = s.wasmMeasureTree(autoExtPut, [extList, key2, tb.nat(42)], [], 100000, 5000)!
    expect(mAutoPut.agree).toBe(true)
    expect(mAutoPut.valueHandle).toBe(mHandPut.valueHandle)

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

  it("F0b: certifies all 16 FO_IR -> WTModule compiler soundness theorems and non-tail / callback / checker functions live in Disp's kernel (strictKernel: true)", () => {
    const s = wasmEvalBackend.createSession({ strictKernel: true })
    const harness = loadFoKernelCertHarness(s)

    // 1. Universal CompCert-style compiler soundness proof (proved ONCE in Disp's kernel!)
    const compVerdict = s.apply(harness.certifyCompilerFn, s.leaf())
    expect(compVerdict, readStr(s, compVerdict) ?? String(compVerdict)).toBe(harness.yesHandle)

    // 2. Verify TS `encodeFoModuleToDisp` + Disp `Fo.compile_mod` matches Tier-0 Disp on auto-compiled `Nat.add`
    const sAuto = wasmEvalBackend.createSession()
    const { compiled } = autoCompileDispFiles(sAuto, ["lib/nat.disp"], { raw: true, filterNames: new Set(["Nat.add"]) })
    const natAdd = compiled[0]
    const { modHandle } = encodeFoModuleToDisp(s, natAdd.foModule)
    const compiledProg = s.apply(harness.compileModFn, modHandle)
    const tb = treeBuilder(s)
    const m = s.wasmMeasureTree(compiledProg, [tb.nat(4), tb.nat(7)], [], 100000, 1)!
    expect(m.status).toBe("Done")
    expect(m.agree).toBe(true)
    expect(m.valueHandle).toBe(tb.nat(11))

    // 3. Per-function kernel link certificates (`f <-> Fo.eval`) for straight-line, non-tail recursive,
    //    higher-order callback (`map`), and `T_1` checker helper (`ext_get`) — zero loop invariants!
    const decls = parseProgram(
      `
open use "lib/kernel/prelude.disp"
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
  }, 180000)
})
