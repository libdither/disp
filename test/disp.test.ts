// Disp language tests: runs all *.test.disp files through the parser/driver.

import { afterAll, describe, it, expect } from "vitest"
import { readdirSync } from "node:fs"
import { join } from "node:path"
import { createOptInstaller, runFile } from "../src/run.js"
import { collectSessionRoots } from "../src/compile.js"
import { getBackend, defaultBackendName } from "../src/eval/registry.js"
import { GraphStore, DEFAULT_GRAPH_DIR } from "../src/graph/store.js"
import { loadMemoCache, memoCacheEnabled, memoCacheStamp, primaryMemoCacheDir, saveMemoCache } from "../src/eval/memo-cache.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"

const testsDir = join(import.meta.dirname, "..", "lib")

// One session shared across ALL test files: the kernel (`use`d by every file)
// is interned + apply-memoized ONCE for the whole suite instead of re-elaborated
// cold per file — the hash-cons arena and apply memo are session state, so a
// shared session turns 36× redundant kernel reduction into 1× + memo hits. Scope
// is per-runFile-call (a fresh Map stack), so there is no cross-file name bleed;
// only the immutable hash-cons arena / memo / global verifiedModules are shared,
// all of which are sound to share (identical trees → identical ids by design).
// Opt out with DISP_INDEPENDENT_SESSIONS=1 for an isolated arena per file (bounds
// peak memory at one file's worth, at the cost of re-elaborating the kernel each).
const SHARE_SESSIONS = process.env.DISP_INDEPENDENT_SESSIONS !== "1"
// Backend override for the shared session: DISP_EVALUATOR=<name> (e.g. rust-eager-native)
// runs the whole suite on that backend without changing the global default.
const backendName = process.env.DISP_EVALUATOR ?? defaultBackendName
const sharedSession = SHARE_SESSIONS
  ? (getBackend(backendName).createSession({ noNativeIntercept: process.env.DISP_NO_NATIVE_INTERCEPT === "1" }) as unknown as Session<Tree>)
  : undefined
// Install any matching cached Tier-2 views from `.disp-cache/refinements/` on `wasm-eval`,
// and hydrate/persist module snapshots in `GraphStore` unless explicitly opted out for soundness auditing.
const verifyReplay = process.env.DISP_VERIFY_REPLAY === "1"
const optObjective = !verifyReplay && process.env.DISP_NO_NATIVE_INTERCEPT !== "1" && process.env.DISP_OPT_OBJECTIVE !== "none"
  ? (process.env.DISP_OPT_OBJECTIVE ?? "x86-latency")
  : undefined
const optInstaller = createOptInstaller(sharedSession, { objective: optObjective, requireExisting: true })
const graphStore = !verifyReplay && process.env.DISP_GRAPH_CACHE !== "0"
  ? new GraphStore(process.env.DISP_GRAPH_DIR ?? DEFAULT_GRAPH_DIR)
  : undefined

// Per-file scoped reclamation (rust-eager native + the eager TS backend): open a scope
// before each file, close it after keeping only the module cache's cross-file roots — so
// the file's elaboration + auto-verify garbage is freed instead of leaking into the
// grow-only arena. DISP_NO_SCOPE=1 falls back to the prior memo-shed-only behavior (for
// A/B measurement). The scope methods are absent on wasm, which keeps using clearCaches.
const USE_SCOPE = process.env.DISP_NO_SCOPE !== "1"
const scoped = sharedSession as unknown as
  | { beginScope?(): void; endScope?(keep: Tree[]): void; clearCaches?(): void; stats?(): { nodes?: number; free?: number; steps?: number; firstHits?: number }; coldEquiv?(): number }
  | undefined
let peakNodes = 0
let finalNodes = 0
let finalFree = 0

// Recursively find all .test.disp files under lib/ (lib/kernel/, lib/tests/, ...).
function findTestFiles(dir: string, rel = ""): string[] {
  const entries = readdirSync(dir, { withFileTypes: true })
  const out: string[] = []
  for (const e of entries) {
    const p = rel ? `${rel}/${e.name}` : e.name
    if (e.isDirectory()) out.push(...findTestFiles(join(dir, e.name), p))
    else if (e.name.endsWith(".test.disp")) out.push(p)
  }
  return out
}
// Relative runtime weights (measured CI cold seconds) for LPT sharding so CI shards
// finish evenly instead of stacking heavy proof files onto one shard.
const FILE_WEIGHTS: Record<string, number> = {
  "tests/x86_pcm_proofs.test.disp": 1400,
  "tests/presheaf_ext.test.disp": 545,
  "search/repr_binnat.test.disp": 490,
  "x86/proofs.test.disp": 430,
  "tests/cubical.test.disp": 350,
  "wasm/proofs_loops.test.disp": 305,
  "x86/proofs_fo.test.disp": 290,
  "tests/presheaf.test.disp": 280,
  "wasm/proofs.test.disp": 275,
  "tests/presheaf_laws.test.disp": 150,
  "search/repr_difflist.test.disp": 110,
  "bench/verify_pilot.test.disp": 110,
  "domain.test.disp": 100,
  "search/refine.test.disp": 95,
  "search/scorer.test.disp": 70,
  "std.test.disp": 70,
  "tests/contextual_worlds.test.disp": 55,
  "x86/proofs_opt.test.disp": 50,
  "tests/posthoc_check.test.disp": 45,
  "tests/core_stack.test.disp": 35,
  "tests/path.test.disp": 30,
  "wasm/wasm.test.disp": 15,
  "theories/theories.test.disp": 10,
  "syntax/lens_proofs.test.disp": 10,
}

function lptShard(files: string[], idx1: number, count: number): string[] {
  if (count <= 1) return files
  const buckets: string[][] = Array.from({ length: count }, () => [])
  const loads = new Array<number>(count).fill(0)
  const weighted = [...files].sort((a, b) => (FILE_WEIGHTS[b] ?? 5) - (FILE_WEIGHTS[a] ?? 5) || a.localeCompare(b))
  for (const f of weighted) {
    let best = 0
    for (let i = 1; i < count; i++) if (loads[i]! < loads[best]!) best = i
    buckets[best]!.push(f)
    loads[best]! += FILE_WEIGHTS[f] ?? 5
  }
  return buckets[idx1 - 1]!.sort()
}

// DISP_TEST_SHARD=i/n (1-based): run the i-th balanced slice of the sorted file list.
const shardSpec = process.env.DISP_TEST_SHARD
const shardMatch = shardSpec?.match(/^(\d+)\/(\d+)$/)
if (shardSpec && !shardMatch) throw new Error(`DISP_TEST_SHARD must be i/n (got '${shardSpec}')`)
const [shardIdx, shardCount] = shardMatch ? [Number(shardMatch[1]), Number(shardMatch[2])] : [1, 1]
if (shardIdx < 1 || shardIdx > shardCount) throw new Error(`DISP_TEST_SHARD(out, of) range: ${shardSpec}`)
const testFiles = lptShard(findTestFiles(testsDir).sort(), shardIdx, shardCount)

// --- Persistent reduction cache (rust-eager-native snapshots). ---
// Every test always RUNS; what persists across runs is the evaluator's arena +
// apply memo. Memo entries are calculus-level facts (`apply(f,x) = r` under the
// fixed tree-calculus rules), so kernel/library/elaborator changes never
// invalidate them — they just stop being hit. Only an evaluator change matters,
// which the stamp encodes (a hash of the addon binary): a stale or foreign
// snapshot is refused and the run proceeds cold. Per-shard snapshot files (the
// shards run disjoint suites); DISP_MEMO_CACHE=0 disables.
const shardName = `memo-${shardIdx}of${shardCount}.bin`
const memoPath = join(primaryMemoCacheDir(), shardName)
const memoStamp = memoCacheEnabled() && sharedSession?.loadSnapshot ? memoCacheStamp(backendName) : null
const cacheLoad = memoStamp
  ? loadMemoCache(sharedSession, { preferredName: shardName, recordCosts: true })
  : { loaded: false, staleCandidates: 0 }
if (cacheLoad.loaded) {
  console.log(`[disp] reduction cache warm (${cacheLoad.ms}ms load): ${cacheLoad.path}`)
} else if (cacheLoad.staleCandidates > 0) {
  console.log(`[disp] reduction cache stale — running cold: ${memoPath}`)
}

describe("disp", () => {
  // Files share one session by default (see sharedSession above) so the kernel is
  // elaborated once for the whole suite. Set DISP_INDEPENDENT_SESSIONS=1 to give
  // each file a fresh session (the prior behavior — clean per-file memo/stats).
  for (const file of testFiles) {
    it(file, () => {
      // Session 3: defense-in-depth temporarily disabled — the elaborator's assertTypeCheck
      // path applies the public guarded type to its tree, which now hits q_guard_fn's entry
      // scan; intermediate elaborator trees may contain certified-neutral hypotheses the scan
      // rejects. Re-enable once session 5 routes the elaborator through kernel-internal
      // checking that bypasses the public boundary.
      const t0 = Date.now()
      if (USE_SCOPE) scoped?.beginScope?.()
      let r: ReturnType<typeof runFile>
      try {
        r = runFile(
          join(testsDir, file),
          sharedSession
            ? {
                session: sharedSession,
                ...(optInstaller ? { onParseItem: optInstaller.onParseItem } : {}),
                ...(graphStore ? { graphStore } : {}),
                verifyReplay,
              }
            : { ...(graphStore ? { graphStore } : {}), verifyReplay },
        )
      } finally {
        const peak = scoped?.stats?.().nodes ?? 0
        if (peak > peakNodes) peakNodes = peak
        // Reclaim per-file garbage at the file boundary. endScope (rust-eager native / wasm-eval) frees
        // everything allocated this file EXCEPT the module cache's exported handles and any installed
        // Wasm morphism programs — the kernel and any `use`d modules stay; the auto-verify scratch
        // and this file's elaboration go. Backends without scoped reclamation (wasm/eager) fall
        // back to the memo shed (the prior behavior). Both are pure-cache / live-tree-safe.
        if (USE_SCOPE && scoped?.endScope) {
          const roots = collectSessionRoots(sharedSession as Session<Tree>)
          if (optInstaller) roots.push(...optInstaller.keepHandles())
          scoped.endScope(roots)
        }
        else scoped?.clearCaches?.()
        finalNodes = scoped?.stats?.().nodes ?? finalNodes
        finalFree = scoped?.stats?.().free ?? finalFree
      }
      // Live progress. Vitest end-loads ALL worker console output in non-TTY runs
      // (flushed when the whole suite FILE completes — and this one file wraps the
      // ~80-file serial suite), so a long run is indistinguishable from a hang.
      // Raw stderr writes bypass that: worker_threads forward the raw stream and
      // vitest patches console, not the fd.
      process.stderr.write(`[disp] ${((Date.now() - t0) / 1000).toFixed(1)}s ${file} (${r.passed}/${r.tests})${r.failed.length > 0 ? " FAILED" : ""}\n`)
      if (r.failed.length > 0) {
        // Each failure names its source line (stamped on the equation item by the
        // tokenizer's line tracking); file:line is clickable in most terminals.
        const msgs = r.failed.map(f =>
          `[${f.line != null ? `${join(testsDir, file)}:${f.line}` : `test ${f.i}`}] ${f.msg}`).join("\n")
        throw new Error(`${file}:\n${msgs}`)
      }
      expect(r.passed).toBe(r.tests)
      expect(r.passed).toBeGreaterThan(0)
    })
  }

  // Report the arena footprint: with scoping, per-file peak stays bounded (kernel + one
  // file); without it, the grow-only arena accumulates the whole suite. Then persist the
  // reduction cache (frozen ∪ live union) — a quiet point: every scope is closed, so the
  // memo is already pruned to the durable module-level facts.
  afterAll(() => {
    if (scoped?.stats) {
      const s = scoped.stats()
      const len = s.nodes ?? finalNodes
      const free = s.free ?? finalFree
      console.log(`[scope] peakLen=${peakNodes} finalLen=${len} finalLive=${len - free} finalHoles=${free} scoping=${USE_SCOPE} backend=${backendName}`)
    }
    if (memoStamp && sharedSession?.saveSnapshot) {
      const hits = sharedSession.frozenHits?.() ?? 0
      const saved = saveMemoCache(sharedSession, memoPath)
      const word = saved.outcome === 1 ? `saved (${saved.ms}ms)` : saved.outcome === 0 ? "unchanged (save skipped)" : "SAVE FAILED"
      const st = scoped?.stats?.()
      console.log(`[disp] reduction cache ${word}, ${hits.toLocaleString()} frozen hits this run (${(st?.firstHits ?? 0).toLocaleString()} distinct): ${memoPath}`)
    }
    // Always, cache or not: this run's warm steps and its predicted-cold equivalent
    // (steps + the exact cold cost of the run's hits; equal on a cold run). Compare
    // cold_equiv across kernel edits, never warm steps.
    const st = scoped?.stats?.()
    if (st?.steps !== undefined) console.log(`[disp] steps=${st.steps} cold_equiv=${scoped?.coldEquiv?.() ?? st.steps}`)
  })
})
