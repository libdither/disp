/// End-to-end 3-way verification and timing tests for Disp's Domain 3 benchmark pilot
/// (`lru`, `merkletrees`, `coro-prime-sieve`, `json-serde`) across Cranelift JIT, V8 Wasm, and JS reference oracles.

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { runDomain3Benchmarks } from "../evaluators/wasm-eval/flywheel/domain3-bench.js"

const HAS_WASM = wasmEvalAvailable()

describe.skipIf(!HAS_WASM)("Domain 3 pilot benchmarks (lru, merkletrees, coro-prime-sieve, json-serde)", () => {
  let session: WasmEvalSession

  beforeAll(() => {
    session = wasmEvalBackend.createSession()
  })

  afterAll(() => {
    session?.dispose()
  })

  it("verifies lru, merkletrees, coro-prime-sieve, and json-serde bit-for-bit across Cranelift, V8 Wasm, and JS oracles", () => {
    const rows = runDomain3Benchmarks(session)
    expect(rows.length).toBe(4)
    for (const r of rows) {
      expect(r.verified, `${r.name} (${r.variant})`).toBe(true)
      expect(r.wasmBytes).toBeGreaterThan(0)
      expect(r.craneliftMs).toBeGreaterThan(0)
      expect(r.v8WasmMs).toBeGreaterThan(0)
    }
  }, 60_000)
})
