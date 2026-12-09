/// Multi-Core Parallel Search, Refutation, and Corpus Evaluation (`parallel-search.ts`).
///
/// Fans out:
///   1. **Candidate L0/L1 refutation (`parallelRefuteCandidate`, `parallelScreenCandidates`)**:
///      evaluates hundreds/thousands of test vectors across OS threads via Rust's lock-free
///      `wasmEvalBatchParallel` (`std::thread::scope`), stopping on the first counterexample.
///   2. **Parallel corpus optimization (`parallelRunTargets`)**: runs independent flywheel targets
///      with bounded concurrency across workers instead of serially on one core.

import { availableParallelism } from "node:os"
import type { WasmEvalSession, Word } from "../../../src/eval/wasm-eval.js"

export interface OracleTestCase {
  args: Word[]
  expected: bigint
}

export interface RefutationOutcome {
  passed: boolean
  tested: number
  elapsedNs: number
  counterexample?: {
    index: number
    args: Word[]
    expected: bigint
    gotStatus: string
    gotValue: bigint
  }
}

/// Evaluate a candidate word/SIMD `WFunc` handle against all `cases` in parallel across CPU cores
/// via Rust `wasmEvalBatchParallel`, returning the first counterexample (if any).
export function parallelRefuteCandidate(
  session: WasmEvalSession,
  progHandle: number,
  cases: readonly OracleTestCase[],
  opts: { memInit?: Word[]; numThreads?: number } = {},
): RefutationOutcome {
  const numThreads = opts.numThreads ?? Math.min(8, Math.max(2, availableParallelism()))
  const argBatches = cases.map(c => c.args)
  const batch = session.wasmEvalBatchParallel?.(progHandle, argBatches, opts.memInit ?? [], numThreads)
  if (!batch) {
    // Fallback to single-threaded JIT if native batch hook is absent
    let tested = 0
    const t0 = performance.now()
    for (let i = 0; i < cases.length; i++) {
      const c = cases[i]!
      const r = session.wasmRunJit(progHandle, c.args, opts.memInit ?? [])
      tested++
      const gotVal = r ? BigInt(r.value) : 0n
      if (!r || r.status !== "Done" || gotVal !== c.expected) {
        return {
          passed: false,
          tested,
          elapsedNs: (performance.now() - t0) * 1e6,
          counterexample: {
            index: i,
            args: c.args,
            expected: c.expected,
            gotStatus: r?.status ?? "Error",
            gotValue: gotVal,
          },
        }
      }
    }
    return { passed: true, tested, elapsedNs: (performance.now() - t0) * 1e6 }
  }

  for (let i = 0; i < cases.length; i++) {
    const st = batch.statuses[i] ?? "Error"
    const val = BigInt(batch.values[i] ?? "0")
    const want = cases[i]!.expected
    if (st !== "Done" || val !== want) {
      return {
        passed: false,
        tested: cases.length,
        elapsedNs: batch.elapsedNs,
        counterexample: {
          index: i,
          args: cases[i]!.args,
          expected: want,
          gotStatus: st,
          gotValue: val,
        },
      }
    }
  }
  return { passed: true, tested: cases.length, elapsedNs: batch.elapsedNs }
}

/// Screen a pool of candidate `progHandle`s against one oracle suite in parallel, returning
/// surviving candidates and total refutation telemetry.
export function parallelScreenCandidates<T extends { progHandle: number }>(
  session: WasmEvalSession,
  candidates: readonly T[],
  cases: readonly OracleTestCase[],
  opts: { memInit?: Word[]; numThreads?: number } = {},
): {
  survivors: T[]
  refuted: { candidate: T; outcome: RefutationOutcome }[]
  totalEvalNs: number
} {
  const survivors: T[] = []
  const refuted: { candidate: T; outcome: RefutationOutcome }[] = []
  let totalEvalNs = 0
  for (const c of candidates) {
    const outcome = parallelRefuteCandidate(session, c.progHandle, cases, opts)
    totalEvalNs += outcome.elapsedNs
    if (outcome.passed) survivors.push(c)
    else refuted.push({ candidate: c, outcome })
  }
  return { survivors, refuted, totalEvalNs }
}

/// Execute an async per-target optimization function across a corpus with bounded concurrency.
export async function parallelRunTargets<T, R>(
  targets: readonly T[],
  worker: (target: T, index: number) => Promise<R> | R,
  concurrency = Math.min(8, Math.max(2, availableParallelism())),
): Promise<R[]> {
  if (targets.length === 0) return []
  const limit = Math.max(1, Math.min(concurrency, targets.length))
  const results = new Array<R>(targets.length)
  let nextIdx = 0

  const runWorker = async (): Promise<void> => {
    for (;;) {
      const idx = nextIdx++
      if (idx >= targets.length) return
      results[idx] = await worker(targets[idx]!, idx)
    }
  }

  await Promise.all(Array.from({ length: limit }, () => runWorker()))
  return results
}
