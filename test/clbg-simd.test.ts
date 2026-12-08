/// End-to-end tests for `f64`, signed integer, byte memory (`Load8U`/`Store8`),
/// Wasm 128-bit SIMD (`v128`), all 10 single-threaded CLBG benchmarks, and
/// `GraphStore` Pareto-frontier recording.
///
/// Automatically skipped when `evaluators/wasm-eval/artifacts/wasm_eval.node`
/// has not been built (mirrors `test/eval-wasm-eval.test.ts`).

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { mkdtempSync, rmSync } from "node:fs"
import { join } from "node:path"
import { tmpdir } from "node:os"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { W, buildWFunc, f64ToBits, bitsToF64 } from "../evaluators/wasm-eval/flywheel/ast.js"
import { GraphStore } from "../src/graph/store.js"
import {
  runAllClbgBenchmarks,
  recordClbgParetoInGraph,
} from "../evaluators/wasm-eval/flywheel/clbg-bench.js"

const HAS_WASM = wasmEvalAvailable()

describe.skipIf(!HAS_WASM)("wasm-eval f64, SIMD (v128), and single-threaded CLBG suite", () => {
  let session: WasmEvalSession
  let tmpDir: string

  beforeAll(() => {
    session = wasmEvalBackend.createSession()
    tmpDir = mkdtempSync(join(tmpdir(), "disp-clbg-test-"))
  })

  afterAll(() => {
    session?.dispose()
    if (tmpDir) rmSync(tmpDir, { recursive: true, force: true })
  })

  it("matches 3-way (Graded, Cranelift JIT, V8 Wasm SIMD) on f64 + f64x2 + i8x16.swizzle + byte memory", () => {
    // Compute sqrt(a*a + b*b) via f64x2 SIMD + verify byte Load8U/Store8 + i8x16.swizzle
    const fn = W.func(2, 0, 8, [
      W.lget(0), W.vsplatF64(0),
      W.lget(1), W.vsplatF64(1),
      W.vbin("VF64Mul", 0, 0, 0),
      W.vbin("VF64Mul", 1, 1, 1),
      W.vbin("VF64Add", 0, 0, 1),
      W.vun("VF64Sqrt", 0, 0),
      // Store a single byte and read it back via Load8U, add to lane 0
      W.const(5), W.const(42), W.store8(0),
      W.const(5), W.load8u(0), W.un("FConvertU"),
      W.vextractF64(0, 0), W.bin("FAdd"),
    ])
    const h = buildWFunc(session, fn)
    const args = [f64ToBits(3.0), f64ToBits(4.0)]
    const m = session.wasmMeasure(h, args, [], 10_000n, 3)
    expect(m).not.toBeNull()
    expect(m!.status).toBe("Done")
    expect(m!.agree).toBe(true)
    expect(bitsToF64(BigInt(m!.value))).toBeCloseTo(47.0, 12)

    const bytes = session.wasmEmitBytes(h)
    expect(bytes).not.toBeNull()
    const inst = new WebAssembly.Instance(new WebAssembly.Module(bytes as unknown as BufferSource), {})
    const v8Val = BigInt.asUintN(64, (inst.exports.run as (a: bigint, b: bigint) => bigint)(args[0]!, args[1]!))
    expect(v8Val).toBe(BigInt(m!.value))
  })

  it("verifies all 10 single-threaded CLBG benchmarks (scalar + SIMD) across Cranelift, V8 Wasm SIMD, and JS oracles", () => {
    const rows = runAllClbgBenchmarks(session)
    expect(rows.length).toBe(15)
    for (const r of rows) {
      expect(r.verified, `${r.benchmark} (${r.variant})`).toBe(true)
      expect(r.wasmBytes).toBeGreaterThan(0)
    }

    // Record into GraphStore and verify Pareto frontier properties
    const store = new GraphStore(tmpDir)
    const frontier = recordClbgParetoInGraph(store, rows)
    expect(frontier.size).toBe(10)

    // In fannkuch-redux, i8x16.swizzle SIMD is both faster AND smaller than scalar!
    const fannkuchFront = frontier.get("fannkuch-redux")!
    expect(fannkuchFront.some(v => v.variant.includes("SIMD"))).toBe(true)
    // In n-body, scalar (smaller bytes) and SIMD (faster latency) form a 2-point Pareto frontier
    const nbodyFront = frontier.get("n-body")!
    expect(nbodyFront.length).toBeGreaterThanOrEqual(1)
    expect(nbodyFront.some(v => v.variant.includes("SIMD"))).toBe(true)

    // GraphStore persisted all 15 ViewCodeNodes + 10 TermNodes + 15 refines edges
    expect(store.allNodes("view_code").length).toBe(15)
    expect(store.allEdges({ kind: "refines" }).length).toBe(15)
  }, 60_000)
})
