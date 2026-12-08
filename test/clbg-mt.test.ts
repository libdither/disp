/// End-to-end tests for WebAssembly Threads (`0xfe` atomics + shared linear memory),
/// Cranelift OS-thread parallel execution (`std::thread::scope`), V8 `worker_threads`
/// `SharedArrayBuffer` parity, all 8 parallelizable CLBG benchmarks, and `GraphStore`
/// recording.
///
/// Automatically skipped when `evaluators/wasm-eval/artifacts/wasm_eval.node`
/// has not been built (mirrors `test/clbg-simd.test.ts`).

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { mkdtempSync, rmSync } from "node:fs"
import { join } from "node:path"
import { tmpdir } from "node:os"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { W, buildWFunc } from "../evaluators/wasm-eval/flywheel/ast.js"
import { GraphStore } from "../src/graph/store.js"
import {
  runWasmSharedInWorkers,
  runAllClbgMtBenchmarks,
  recordClbgMtInGraph,
} from "../evaluators/wasm-eval/flywheel/clbg-mt-bench.js"

const HAS_WASM = wasmEvalAvailable()

describe.skipIf(!HAS_WASM)("wasm-eval Threads (0xfe atomics) and multithreaded CLBG suite", () => {
  let session: WasmEvalSession
  let tmpDir: string

  beforeAll(() => {
    session = wasmEvalBackend.createSession()
    tmpDir = mkdtempSync(join(tmpdir(), "disp-clbg-mt-test-"))
  })

  afterAll(() => {
    session?.dispose()
    if (tmpDir) rmSync(tmpDir, { recursive: true, force: true })
  })

  it("matches 3-way (Graded, Cranelift MT, V8 worker_threads SharedArrayBuffer) on all atomic ops under contention", async () => {
    // Args: (tid=0, numThreads=1, iters=2)
    // Shared memory:
    //   word 0 = atomic counter (each thread does `iters` atomicAdd(+1))
    //   word 1 = atomic bitmask (each thread does atomicOr(1 << tid))
    //   word 2 = atomic CAS max (each thread updates max with (tid + 1) * 100)
    //   word 3 = atomic exchange scratch
    // Locals: 3=i, 4=cur, 5=cand
    const fn = W.func(3, 3, 8, [
      W.const(0), W.lset(3),
      W.block([
        W.loop([
          W.lget(3), W.lget(2), W.bin("LtU"),
          W.if([], [W.br(2)]),
          W.const(0), W.const(1), W.atomicAdd(0), W.drop,
          W.lget(3), W.const(1), W.bin("Add"), W.lset(3),
          W.br(0),
        ]),
      ]),
      // word 1 |= 1 << tid
      W.const(1), W.const(1), W.lget(0), W.bin("Shl"), W.atomicOr(0), W.drop,
      // word 2 = max(word 2, (tid + 1) * 100) via CAS loop
      W.lget(0), W.const(1), W.bin("Add"), W.const(100), W.bin("Mul"), W.lset(5),
      W.block([
        W.loop([
          W.const(2), W.atomicLoad(0), W.lset(4),
          W.lget(5), W.lget(4), W.bin("LeU"),
          W.if([W.br(2)], []),
          W.const(2), W.lget(4), W.lget(5), W.atomicCmpxchg(0),
          W.lget(4), W.bin("Eq"),
          W.if([W.br(2)], []),
          W.br(0),
        ]),
      ]),
      W.atomicFence,
      // Exercise atomicStore on word 3 and return word 0 via atomicLoad
      W.const(3), W.const(7), W.atomicStore(0),
      W.const(0), W.atomicLoad(0),
    ])

    const h = buildWFunc(session, fn)
    const threads = 4
    const iters = 2500n
    const memInit = [0n, 0n, 0n, 0n, 0n, 0n, 0n, 0n]

    // 1. Cranelift multi-threaded OS execution + serial baseline check
    const par = session.wasmRunParallel!(h, threads, [iters], memInit)
    expect(par).not.toBeNull()
    expect(par!.status).toBe("Done")
    expect(par!.memOut[0]).toBe((BigInt(threads) * iters).toString())
    expect(par!.memOut[1]).toBe(((1n << BigInt(threads)) - 1n).toString())
    expect(par!.memOut[2]).toBe((BigInt(threads) * 100n).toString())
    expect(par!.memOut[3]).toBe("7")

    // 2. Single-thread Graded ↔ Cranelift parity check
    const single = session.wasmMeasure(h, [0n, 1n, 200n], memInit, 50_000n, 2)
    expect(single).not.toBeNull()
    expect(single!.status).toBe("Done")
    expect(single!.agree).toBe(true)
    expect(BigInt(single!.value)).toBe(200n)

    // 3. Emitted WebAssembly Threads (`0xfe` + shared memory) running across real Node `worker_threads`
    const sharedBytes = session.wasmEmitSharedBytes!(h, 16)
    expect(sharedBytes).not.toBeNull()
    expect(sharedBytes!.length).toBeGreaterThan(20)
    const v8 = await runWasmSharedInWorkers(sharedBytes!, 8, threads, [iters], memInit)
    expect(v8.status).toBe(0)
    expect(v8.memOut[0]).toBe(BigInt(threads) * iters)
    expect(v8.memOut[1]).toBe((1n << BigInt(threads)) - 1n)
    expect(v8.memOut[2]).toBe(BigInt(threads) * 100n)
    expect(v8.memOut[3]).toBe(7n)
  }, 30_000)

  it("verifies all 8 multithreaded CLBG benchmarks across Cranelift MT, serial baseline, V8 workers, and JS oracles", async () => {
    const rows = await runAllClbgMtBenchmarks(session)
    expect(rows.length).toBe(8)

    // Print concise measured table so CI / test runs report real MT speedups
    const lines = rows.map(
      r =>
        `${r.benchmark.padEnd(19)} ${r.variant.padEnd(36)} ` +
        `ok=${r.verified} ser=${r.agreeSerial} ` +
        `1T=${r.serialMs.toFixed(2)}ms ${r.threads}T=${r.parallelMs.toFixed(2)}ms ` +
        `MT=${r.mtSpeedup}x vsJS=${r.speedupVsJs}x bytes=${r.wasmSharedBytes}` +
        (r.v8WorkersVerified !== undefined ? ` v8Ok=${r.v8WorkersVerified}(${r.v8WorkersMs}ms)` : ""),
    )
    console.log("\n[CLBG Multithreaded Benchmarks]\n" + lines.join("\n"))

    for (const r of rows) {
      expect(r.verified, `${r.benchmark} (${r.variant}) oracle`).toBe(true)
      expect(r.agreeSerial, `${r.benchmark} (${r.variant}) agreeSerial`).toBe(true)
      expect(r.wasmSharedBytes).toBeGreaterThan(0)
      if (r.v8WorkersVerified !== undefined) {
        expect(r.v8WorkersVerified, `${r.benchmark} V8 worker_threads SharedArrayBuffer`).toBe(true)
      }
    }

    // Record all 8 MT CLBG implementations into GraphStore
    const store = new GraphStore(tmpDir)
    recordClbgMtInGraph(store, rows)
    expect(store.allNodes("view_code").length).toBe(8)
    expect(store.allEdges({ kind: "refines" }).length).toBe(8)
  }, 90_000)
})
