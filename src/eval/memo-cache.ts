// Shared persistent reduction-cache helpers for `test/disp.test.ts`, host Vitest suites, and `src/run.ts`.
// Handles stamp computation, git-worktree read fallback to the main checkout's `.disp-test-cache`,
// optional `DISP_MEMO_CACHE_DIR` override, and PID-safe atomic writes.

import { createHash } from "node:crypto"
import { existsSync, mkdirSync, readdirSync, readFileSync, renameSync, statSync, unlinkSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { rustEagerNativeArtifactPath } from "./rust-eager-native.js"
import { wasmEvalArtifactPath } from "./wasm-eval.js"
import { findMainCheckoutRoot, repoRoot } from "./worktree.js"

export interface SnapshotSession {
  readonly backendName?: string
  loadSnapshot?(path: string, stamp: string): boolean
  saveSnapshot?(path: string, stamp: string, minCost?: number): number
  recordCosts?(minCost?: number): void
  frozenHits?(): number
}

const DEFAULT_MIN_COST = 1000
const SHARD_RE = /^memo-\d+of\d+\.bin$/

const cachedStamps = new Map<string, string | null>()

/// Whether persistent reduction caching is enabled (opt out with `DISP_MEMO_CACHE=0`).
export function memoCacheEnabled(): boolean {
  return process.env.DISP_MEMO_CACHE !== "0"
}

/// Minimum fork-dispatch cost per persisted memo entry (`DISP_MEMO_MIN_COST`, default 1000).
export function memoMinCost(): number {
  const n = Number(process.env.DISP_MEMO_MIN_COST ?? DEFAULT_MIN_COST)
  return Number.isFinite(n) && n >= 0 ? n : DEFAULT_MIN_COST
}

/// Snapshot stamp pinning the active native addon binary (`wasm_eval.node`, or legacy `rust_eager.node`).
export function memoCacheStamp(backendName?: string): string | null {
  if (!memoCacheEnabled()) return null
  const isLegacyRustEager = backendName === "rust-eager-native"
  const artifact = isLegacyRustEager
    ? rustEagerNativeArtifactPath()
    : wasmEvalArtifactPath()
  if (cachedStamps.has(artifact)) return cachedStamps.get(artifact)!
  if (!existsSync(artifact)) {
    cachedStamps.set(artifact, null)
    return null
  }
  try {
    const tag = isLegacyRustEager ? "v3" : "wasm-eval-v3"
    const stamp = `${tag}:${createHash("sha256").update(readFileSync(artifact)).digest("hex")}`
    cachedStamps.set(artifact, stamp)
    return stamp
  } catch {
    cachedStamps.set(artifact, null)
    return null
  }
}

/// Primary (write-target) cache directory: `DISP_MEMO_CACHE_DIR` or `<repo>/.disp-test-cache`.
export function primaryMemoCacheDir(root = repoRoot()): string {
  return process.env.DISP_MEMO_CACHE_DIR
    ? resolve(process.env.DISP_MEMO_CACHE_DIR)
    : join(root, ".disp-test-cache")
}

/// Ordered read directories: primary dir first, then the main checkout's `.disp-test-cache` in a worktree.
export function readMemoCacheDirs(root = repoRoot()): string[] {
  const primary = primaryMemoCacheDir(root)
  const dirs = [primary]
  const main = findMainCheckoutRoot(root)
  if (main) {
    const mainCache = join(main, ".disp-test-cache")
    if (mainCache !== primary) dirs.push(mainCache)
  }
  return dirs
}

export interface FindSnapshotOpts {
  root?: string
  /// Exact filename only (e.g. `memo-archive.bin`); never falls back to shard snapshots.
  exactName?: string
  /// Preferred filename (e.g. `memo-1of3.bin`); falls back to newest `memo-*of*.bin`.
  preferredName?: string
}

/// Return candidate snapshot paths in priority order (local preferred -> local newest -> main preferred -> main newest).
export function findMemoSnapshots(opts: FindSnapshotOpts = {}): string[] {
  const dirs = readMemoCacheDirs(opts.root)
  const out: string[] = []
  const seen = new Set<string>()
  const add = (p: string) => {
    if (!seen.has(p) && existsSync(p)) {
      seen.add(p)
      out.push(p)
    }
  }
  for (const dir of dirs) {
    if (!existsSync(dir)) continue
    if (opts.exactName) {
      add(join(dir, opts.exactName))
      continue
    }
    if (opts.preferredName) add(join(dir, opts.preferredName))
    try {
      const shards = readdirSync(dir)
        .filter(f => SHARD_RE.test(f))
        .map(f => join(dir, f))
        .sort((a, b) => statSync(b).mtimeMs - statSync(a).mtimeMs)
      for (const s of shards) add(s)
    } catch {
      // Ignore unreadable cache dirs and fall back to the next candidate.
    }
  }
  return out
}

export interface LoadMemoOpts extends FindSnapshotOpts {
  /// Enable cost/parent recording before load (required if this session will call `saveMemoCache`).
  recordCosts?: boolean
}

export interface LoadMemoResult {
  loaded: boolean
  path?: string
  ms?: number
  staleCandidates: number
}

/// Adopt the first valid reduction snapshot for `session`. Safe no-op when disabled or unsupported.
export function loadMemoCache(session: SnapshotSession | undefined, opts: LoadMemoOpts = {}): LoadMemoResult {
  const stamp = memoCacheStamp(session?.backendName)
  if (!stamp || !session?.loadSnapshot) return { loaded: false, staleCandidates: 0 }
  if (opts.recordCosts) session.recordCosts?.(memoMinCost())
  const candidates = findMemoSnapshots(opts)
  let staleCandidates = 0
  for (const path of candidates) {
    const t0 = Date.now()
    if (session.loadSnapshot(path, stamp)) {
      return { loaded: true, path, ms: Date.now() - t0, staleCandidates }
    }
    staleCandidates++
  }
  return { loaded: false, staleCandidates }
}

export interface SaveMemoResult {
  outcome: number // 1 saved, 0 unchanged, -1 error / disabled
  path: string
  ms: number
}

/// Persist a session snapshot atomically using a PID-unique staging path so concurrent test workers
/// writing the same snapshot filename cannot race on Rust's fixed `<path>.tmp` staging file.
export function saveMemoCache(
  session: SnapshotSession | undefined,
  targetPath: string,
  minCost = memoMinCost(),
): SaveMemoResult {
  const stamp = memoCacheStamp(session?.backendName)
  if (!stamp || !session?.saveSnapshot) return { outcome: -1, path: targetPath, ms: 0 }
  mkdirSync(dirname(targetPath), { recursive: true })
  const t0 = Date.now()
  const staged = `${targetPath}.${process.pid}.${t0}.part`
  const outcome = session.saveSnapshot(staged, stamp, minCost)
  if (outcome === 1) {
    try {
      renameSync(staged, targetPath)
    } catch {
      try { unlinkSync(staged) } catch {}
      return { outcome: -1, path: targetPath, ms: Date.now() - t0 }
    }
  } else {
    try { if (existsSync(staged)) unlinkSync(staged) } catch {}
  }
  return { outcome, path: targetPath, ms: Date.now() - t0 }
}
