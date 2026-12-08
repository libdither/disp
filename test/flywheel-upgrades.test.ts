/// End-to-end tests for all 4 Flywheel Architectural Upgrades:
///   1. Unified `GraphStore` storage for rewrite rules (`RuleNode`) & learned libraries
///      (`LibraryEntryNode`) governed by `auditGraph` (`store-bridge.ts`).
///   2. `auto-compile-ext.ts`: Higher-order closure specialization (eliminating `TApply`
///      callbacks) + `f64` / byte-memory / `v128` SIMD / multi-core numeric kernel lowering.
///   3. Multi-core parallel candidate screening (`parallel-search.ts` + Rust `wasmEvalBatchParallel`)
///      and bounded-concurrency corpus execution (`parallelRunTargets`).
///   4. Compositional `egg` proof assembly + persistent `CertProofCache` (`cert-cache.ts`).

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { mkdtempSync, rmSync } from "node:fs"
import { join } from "node:path"
import { tmpdir } from "node:os"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { GraphStore, computeNodeId } from "../src/graph/store.js"
import { auditGraph } from "../src/graph/audit.js"
import type { TermNode, ViewCodeNode } from "../src/graph/types.js"
import { W, buildWFunc, buildWModule, f64ToBits, bitsToF64 } from "../evaluators/wasm-eval/flywheel/ast.js"
import { lowerFoModuleToWasm, type FoModule } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import {
  specializeHigherOrderFoModule,
  compileNumericKernel,
} from "../evaluators/wasm-eval/flywheel/auto-compile-ext.js"
import {
  syncRulesToGraph,
  loadRulesFromGraph,
  certifyRuleInGraph,
  syncLibraryToGraph,
  loadLibraryFromGraph,
} from "../evaluators/wasm-eval/flywheel/store-bridge.js"
import {
  buildCompositionalEquivProof,
  CertProofCache,
} from "../evaluators/wasm-eval/flywheel/cert-cache.js"
import {
  parallelScreenCandidates,
  parallelRunTargets,
  type OracleTestCase,
} from "../evaluators/wasm-eval/flywheel/parallel-search.js"

const HAS_WASM = wasmEvalAvailable()

describe("Flywheel upgrades (GraphStore unification, closure spec, numeric SIMD/MT, parallel search, cert cache)", () => {
  let tmpDir: string

  beforeAll(() => {
    tmpDir = mkdtempSync(join(tmpdir(), "disp-flywheel-upg-"))
  })

  afterAll(() => {
    if (tmpDir) rmSync(tmpDir, { recursive: true, force: true })
  })

  it("Rec #1: unifies rewrite rules and learned libraries in GraphStore under auditGraph", () => {
    const store = new GraphStore(join(tmpDir, "store1"))
    const savedRules = syncRulesToGraph(
      store,
      [
        {
          name: "add-zero-r",
          lhs: "(add ?x 0)",
          rhs: "?x",
          domain: "u64",
          certified: true,
          origin: "core",
        },
        {
          name: "llm-speculative-shift",
          lhs: "(mul ?x 8)",
          rhs: "(shl ?x 3)",
          domain: "u64",
          certified: false,
          origin: "llm-distill",
          testedInputs: 1000,
        },
      ],
      "kernel-hash-v1",
    )
    expect(savedRules.length).toBe(2)

    // Certified-only loading excludes speculative rules
    expect(loadRulesFromGraph(store, { certifiedOnly: true }).map(r => r.name)).toEqual(["add-zero-r"])
    expect(loadRulesFromGraph(store).length).toBe(2)

    // Gödel–Löb auditor tracks certified vs uncertified rules
    const report1 = auditGraph(store)
    expect(report1.certifiedRules?.length).toBe(1)
    expect(report1.uncertifiedRules?.length).toBe(1)

    // Promote the speculative rule once proved
    const specId = savedRules[1]!.id
    const promoted = certifyRuleInGraph(store, specId, "Equiv.refl", "kernel-hash-v1")
    expect(promoted?.certified).toBe(true)
    const report2 = auditGraph(store)
    expect(report2.certifiedRules?.length).toBe(2)
    expect(report2.uncertifiedRules?.length).toBe(0)

    // Sync and reload a compressed library
    syncLibraryToGraph(store, {
      skeletons: [
        { id: "sk0", numLocals: 1, memWords: 0, body: [{ op: "Slot" }], slots: 1, uses: 4 },
      ],
      fragments: [
        { id: "fr0", expr: { t: "const", v: 1n }, uses: 7 },
      ],
      report: { winners: 4, rawNodes: 40, templateNodes: 10, encodingNodes: 8, compressedNodes: 18, ratio: 2.2 },
    })
    const loadedLib = loadLibraryFromGraph(store)
    expect(loadedLib.skeletons.length).toBe(1)
    expect(loadedLib.fragments.length).toBe(1)
    expect(loadedLib.skeletons[0]!.id).toBe("sk0")
  })

  it("Rec #3 (corpus runner): parallelRunTargets preserves order under bounded concurrency", async () => {
    const inputs = Array.from({ length: 16 }, (_, i) => i + 1)
    const out = await parallelRunTargets(
      inputs,
      async x => {
        await new Promise(r => setTimeout(r, (17 - x) % 5))
        return x * x
      },
      4,
    )
    expect(out).toEqual(inputs.map(x => x * x))
  })

  describe.skipIf(!HAS_WASM)("native wasm-eval flywheel upgrades", () => {
    let session: WasmEvalSession

    beforeAll(() => {
      session = wasmEvalBackend.createSession()
    })

    afterAll(() => {
      session?.dispose()
    })

    it("Rec #2a: specializes higher-order List.map FoModule to eliminate 100% of TApply callbacks", () => {
      // Higher-order `list_map(f, xs)` in FO_IR:
      //   if xs is leaf -> leaf
      //   else fork(apply(f, head), list_map(f, tail))
      const hoMap: FoModule = {
        entry: 0,
        fns: [
          {
            name: "list_map",
            params: ["f", "xs"],
            body: {
              tag: "triage",
              scrut: { tag: "var", name: "xs" },
              onLeaf: { tag: "leaf" },
              stemVar: "v",
              onStem: { tag: "leaf" },
              forkL: "h",
              forkR: "t",
              onFork: {
                tag: "fork",
                l: { tag: "apply", f: { tag: "var", name: "f" }, x: { tag: "var", name: "h" } },
                r: { tag: "call", fnIdx: 0, args: [{ tag: "var", name: "f" }, { tag: "var", name: "t" }] },
              },
            },
          },
        ],
      }

      // Concrete callback `succ(n) = fork(leaf, n)`
      const succCb = {
        name: "succ",
        params: ["n"],
        body: { tag: "fork" as const, l: { tag: "leaf" as const }, r: { tag: "var" as const, name: "n" } },
      }

      const spec = specializeHigherOrderFoModule(hoMap, 0, succCb)
      expect(spec.appliesBefore).toBe(1)
      expect(spec.appliesAfter).toBe(0)
      expect(spec.eliminated).toBe(1)

      // Lower specialized FO_IR to WTModule and verify on Cranelift JIT!
      const wtMod = lowerFoModuleToWasm(spec.module)
      const h = buildWModule(session, wtMod)

      // Build list [0, 1, 2] as unary Nats
      const leaf = session.leaf()
      const nat = (n: number) => {
        let c = leaf
        for (let i = 0; i < n; i++) c = session.fork(leaf, c)
        return c
      }
      const listOf = (xs: number[]) => {
        let c = leaf
        for (let i = xs.length - 1; i >= 0; i--) c = session.fork(nat(xs[i]!), c)
        return c
      }
      const inp = listOf([0, 1, 2])
      const want = listOf([1, 2, 3])

      const m = session.wasmMeasureTree(h, [inp], [], 50_000n, 3)
      expect(m).not.toBeNull()
      expect(m!.status).toBe("Done")
      expect(m!.agree).toBe(true)
      expect(session.equal!(m!.valueHandle, want)).toBe(true)
    })

    it("Rec #2b: auto-compiles f64 zip (scalar/SIMD/MT-SIMD), f64 dot, and byte_xor kernels", () => {
      const N = 64
      const aOff = 0
      const bOff = N
      const outOff = 2 * N
      const memInit = new Array<bigint>(3 * N + 4).fill(0n)
      const aArr: number[] = []
      const bArr: number[] = []
      for (let i = 0; i < N; i++) {
        aArr.push(i * 0.5 + 1.0)
        bArr.push((N - i) * 0.25)
        memInit[aOff + i] = f64ToBits(aArr[i]!)
        memInit[bOff + i] = f64ToBits(bArr[i]!)
      }

      // f64_zip: scalar vs SIMD vs 4-thread MT-SIMD
      const fZipScalar = buildWFunc(session, compileNumericKernel({ kind: "f64_zip", op: "mul", len: N, aOff, bOff, outOff }, "scalar"))
      const fZipSimd = buildWFunc(session, compileNumericKernel({ kind: "f64_zip", op: "mul", len: N, aOff, bOff, outOff }, "simd"))
      const fZipMt = buildWFunc(session, compileNumericKernel({ kind: "f64_zip", op: "mul", len: N, aOff, bOff, outOff }, "mt_simd"))

      const rScalar = session.wasmRunJit(fZipScalar, [BigInt(N)], memInit)!
      const rSimd = session.wasmRunJit(fZipSimd, [BigInt(N)], memInit)!
      const rMt = session.wasmRunParallel!(fZipMt, 4, [BigInt(N)], memInit)!
      expect(rScalar.status).toBe("Done")
      expect(rSimd.status).toBe("Done")
      expect(rMt.status).toBe("Done")
      for (let i = 0; i < N; i++) {
        const want = aArr[i]! * bArr[i]!
        expect(bitsToF64(BigInt(rScalar.memOut[outOff + i]!))).toBeCloseTo(want, 12)
        expect(bitsToF64(BigInt(rSimd.memOut[outOff + i]!))).toBeCloseTo(want, 12)
        expect(bitsToF64(BigInt(rMt.memOut[outOff + i]!))).toBeCloseTo(want, 12)
      }

      // f64_dot: SIMD matches exact dot product
      const fDot = buildWFunc(session, compileNumericKernel({ kind: "f64_dot", len: N, aOff, bOff }, "simd"))
      const rDot = session.wasmRunJit(fDot, [BigInt(N)], memInit)!
      const wantDot = aArr.reduce((s, x, i) => s + x * bArr[i]!, 0)
      expect(bitsToF64(BigInt(rDot.value))).toBeCloseTo(wantDot, 10)

      // byte_xor: Load8U / Store8 transform
      const fXor = buildWFunc(session, compileNumericKernel({ kind: "byte_xor", lenBytes: 16, inByteOff: 0, outByteOff: 16, xorMask: 0x5a }))
      const bInit = [0x0706050403020100n, 0x0f0e0d0c0b0a0908n, 0n, 0n, 0n, 0n]
      const rXor = session.wasmRunJit(fXor, [16n], bInit)!
      expect(rXor.status).toBe("Done")
      expect(BigInt(rXor.memOut[2]!)).toBe(0x0706050403020100n ^ 0x5a5a5a5a5a5a5a5an)
      expect(BigInt(rXor.memOut[3]!)).toBe(0x0f0e0d0c0b0a0908n ^ 0x5a5a5a5a5a5a5a5an)
    })

    it("Rec #3: parallelScreenCandidates refutes bad candidates and keeps exact winners across OS threads", () => {
      // Spec: f(x, y) = (x + y) * 2
      const cases: OracleTestCase[] = Array.from({ length: 400 }, (_, i) => {
        const x = BigInt(i)
        const y = BigInt(i * 3 + 7)
        return { args: [x, y], expected: (x + y) * 2n }
      })

      const good = buildWFunc(session, W.func(2, 0, 0, [W.lget(0), W.lget(1), W.bin("Add"), W.const(1), W.bin("Shl")]))
      const bad1 = buildWFunc(session, W.func(2, 0, 0, [W.lget(0), W.lget(1), W.bin("Add"), W.const(3), W.bin("Mul")]))
      const bad2 = buildWFunc(session, W.func(2, 0, 0, [W.lget(0), W.lget(1), W.bin("Mul")]))

      const screen = parallelScreenCandidates(
        session,
        [
          { name: "shift-winner", progHandle: good },
          { name: "wrong-mul3", progHandle: bad1 },
          { name: "wrong-mul", progHandle: bad2 },
        ],
        cases,
        { numThreads: 4 },
      )
      expect(screen.survivors.map(s => s.name)).toEqual(["shift-winner"])
      expect(screen.refuted.length).toBe(2)
      expect(screen.refuted[0]!.outcome.counterexample).toBeDefined()
    })

    it("Rec #4: assembles compositional Equiv proofs from egg traces and caches Stage-3 certs in GraphStore", () => {
      // Redundant expression: ((x + 0) * 1) + (x ^ x) -> x
      const rawProg = buildWFunc(
        session,
        W.func(1, 0, 0, [
          W.lget(0), W.const(0), W.bin("Add"),
          W.const(1), W.bin("Mul"),
          W.lget(0), W.lget(0), W.bin("Xor"),
          W.bin("Add"),
        ]),
      )

      const opt = session.wasmEgraphOptimize(rawProg, { certifiedOnly: true })!
      expect(opt.changed).toBe(true)
      expect(opt.opsAfter).toBeLessThan(opt.opsBefore)

      const store = new GraphStore(join(tmpDir, "store-cert"))
      const proof = buildCompositionalEquivProof(opt, store)
      expect(proof.certified).toBe(true)
      expect(proof.steps.length).toBeGreaterThan(0)
      expect(proof.dispProofExpr).toContain("lemma_")

      // Record into CertProofCache and verify cache hit on repeat lookup
      const cache = new CertProofCache(store, "kernel-hash-v1")
      const specId = computeNodeId("term:spec", { name: "id_redundant" })
      const viewId = computeNodeId("view_code:opt", { handle: opt.progHandle })
      store.putNode<TermNode>({ kind: "term", id: specId, blobRef: specId, byteLen: 0, label: "id_redundant" })
      store.putNode<ViewCodeNode>({ kind: "view_code", id: viewId, target: "wasm-0", tier: 1, arity: 1, code: {} })
      const checker = store.ensureExternalChecker("ext:egg-compositional", "egg-compositional", "0.11")
      const mach = store.ensureExternalMachine("ext:wasm-cranelift", "wasm-cranelift")

      const first = cache.getOrCertify(specId, viewId, () =>
        cache.recordEgraphCert({
          specId,
          specName: "id_redundant",
          viewId,
          srcMachineId: mach.id,
          dstMachineId: mach.id,
          metaCheckerId: checker.id,
          proof,
        }),
      )
      expect(first.fromCache).toBe(false)
      expect(first.edge.status.tag).toBe("proved_by")

      const second = cache.getOrCertify(specId, viewId, () => {
        throw new Error("should have hit CertProofCache without re-certifying!")
      })
      expect(second.fromCache).toBe(true)
      expect(cache.hits).toBe(1)
    })
  })
})
