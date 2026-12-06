// Content-addressed persistent module verification cache & T_0 provenance tracking.
//
// Soundness invariant: a cached verification hit applies ONLY when the exact
// Merkle SHA-256 of `(checkerTree, typListTree, recordValTree, okTTTree)` matches.
// Editing any definition body, type annotation, or byte of the checker changes
// the Merkle hash and forces a full re-verification.
//
// Provenance invariant: `"t0-root"` is granted ONLY when the executed checker
// tree's Merkle SHA-256 matches `core/kernel.lock.json`'s pinned `rootSha256`.
// `"t0-grounded"` is granted ONLY when `cert-chain.json` holds a verified
// certificate chain linking `checkerHash` back to `T_0`. Everything else is
// `"unverified"`.

import { createHash } from "node:crypto"
import { existsSync, mkdirSync, readFileSync, renameSync, unlinkSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import type { Session } from "../eval/types.js"
import { findMainCheckoutRoot, repoRoot } from "../eval/worktree.js"
import { hashTreeHandle } from "../opt/store.js"

export type ProvenanceTier = "t0-root" | "t0-grounded" | "unverified"

export interface ModuleProvenance {
  label: string
  tier: ProvenanceTier
  checkerHash: string
  verifyKey: string
  fromCache: boolean
  certChain?: string[]
}

export interface VerifyCacheEntry {
  checkerHash: string
  typListHash: string
  recordValHash: string
  okTTHash: string
  tier: ProvenanceTier
  verifiedAt: string
}

export interface CertChainEntry {
  checkerHash: string
  checkedByHash: string
  certVerifyKey: string
  groundedInT0: boolean
  label?: string
  verifiedAt: string
}

interface VerifyCacheFile {
  schemaVersion: 1
  entries: Record<string, VerifyCacheEntry>
}

interface CertChainFile {
  schemaVersion: 1
  certs: Record<string, CertChainEntry>
}

const VERIFY_CACHE_FILENAME = "verify-cache.json"
const CERT_CHAIN_FILENAME = "cert-chain.json"

const seedHashCache = new Map<string, string | null>()
const sessionProvenance = new WeakMap<object, ModuleProvenance[]>()
// Per-session Merkle hash memo (identical tree handles hash once per session).
const sessionHashMemo = new WeakMap<object, Map<unknown, string>>()

function sha256(s: string): string {
  return createHash("sha256").update(s).digest("hex")
}

/// Whether persistent module verification caching is enabled (opt out with `DISP_VERIFY_CACHE=0`).
export function verifyCacheEnabled(): boolean {
  return process.env.DISP_VERIFY_CACHE !== "0"
}

/// Primary write-target cache directory (`DISP_VERIFY_CACHE_DIR` or `<repo>/.disp-cache`).
export function primaryVerifyCacheDir(root = repoRoot()): string {
  return process.env.DISP_VERIFY_CACHE_DIR
    ? resolve(process.env.DISP_VERIFY_CACHE_DIR)
    : join(root, ".disp-cache")
}

/// Ordered read directories: primary dir first, then main checkout's `.disp-cache` in a worktree
/// (skipped when `DISP_VERIFY_CACHE_DIR` is explicitly set so tests/runs stay isolated).
export function readVerifyCacheDirs(root = repoRoot()): string[] {
  const primary = primaryVerifyCacheDir(root)
  const dirs = [primary]
  if (!process.env.DISP_VERIFY_CACHE_DIR) {
    const main = findMainCheckoutRoot(root)
    if (main) {
      const mainCache = join(main, ".disp-cache")
      if (mainCache !== primary) dirs.push(mainCache)
    }
  }
  return dirs
}

/// Pinned SHA-256 of the verified core root (`core/kernel.lock.json`), or `null` if absent.
export function trustedSeedRootHash(root = repoRoot()): string | null {
  if (seedHashCache.has(root)) return seedHashCache.get(root)!
  const lockPath = join(root, "core", "kernel.lock.json")
  let hash: string | null = null
  if (existsSync(lockPath)) {
    try {
      const parsed = JSON.parse(readFileSync(lockPath, "utf-8")) as { rootSha256?: unknown }
      if (typeof parsed.rootSha256 === "string" && /^[0-9a-f]{64}$/.test(parsed.rootSha256)) {
        hash = parsed.rootSha256
      }
    } catch {
      hash = null
    }
  }
  seedHashCache.set(root, hash)
  return hash
}

/// Drop per-session Merkle hash memo (call before `endScope`, which may recycle arena handle IDs).
export function clearSessionHashMemo(session: object): void {
  sessionHashMemo.delete(session)
}

/// DAG-memoized Merkle SHA-256 of a tree handle (bit-identical to `core/export.ts` and `src/opt/store.ts`).
export function sessionHashTree<H>(session: Session<H>, handle: H): string | null {
  if (!session.classify) return null
  let memo = sessionHashMemo.get(session as unknown as object)
  if (!memo) {
    memo = new Map()
    sessionHashMemo.set(session as unknown as object, memo)
  }
  return hashTreeHandle(session as Session<H> & { classify: NonNullable<Session<H>["classify"]> }, handle, memo as Map<H, string>)
}

/// DAG-memoized structural containment check: does `needle` appear anywhere inside `haystack`?
export function sessionTreeContains<H>(session: Session<H>, haystack: H, needle: H): boolean {
  if (!session.classify || !session.equal) return false
  const needleHash = sessionHashTree(session, needle)
  if (!needleHash) return false
  const visited = new Set<H>()
  const stack: H[] = [haystack]
  while (stack.length > 0) {
    const cur = stack.pop()!
    if (visited.has(cur)) continue
    visited.add(cur)
    if (session.equal(cur, needle)) return true
    if (sessionHashTree(session, cur) === needleHash) return true
    const c = session.classify(cur)
    if (c.tag === "stem") stack.push(c.child)
    else if (c.tag === "fork") {
      stack.push(c.left, c.right)
    }
  }
  return false
}

/// Decode a Disp Peano Nat tree (`leaf = 0`, `fork(leaf, n) = n + 1`) bounded by `max`.
export function decodeSmallNat<H>(session: Session<H>, handle: H, fallback: number, max = 100_000): number {
  if (!session.classify) return fallback
  let cur = handle
  let n = 0
  while (n <= max) {
    const c = session.classify(cur)
    if (c.tag === "leaf") return n
    if (c.tag === "fork" && session.classify(c.left).tag === "leaf") {
      cur = c.right
      n++
      continue
    }
    return fallback
  }
  return fallback
}

/// Encode a JS non-negative integer as a Disp Peano Nat tree (`0 = leaf`, `n+1 = fork(leaf, n)`).
export function encodeSmallNat<H>(session: Session<H>, n: number): H {
  let acc = session.leaf()
  const leaf = session.leaf()
  for (let i = 0; i < n; i++) acc = session.fork(leaf, acc)
  return acc
}

export interface ComputedVerifyKey {
  verifyKey: string
  checkerHash: string
  typListHash: string
  recordValHash: string
  okTTHash: string
}

/// Compute the content-addressed verification key for a `(checker, typList, recordVal, okTT)` check.
export function computeVerifyKey<H>(
  session: Session<H>,
  checker: H,
  typList: H,
  recordVal: H,
  okTT: H,
): ComputedVerifyKey | null {
  const checkerHash = sessionHashTree(session, checker)
  const typListHash = sessionHashTree(session, typList)
  const recordValHash = sessionHashTree(session, recordVal)
  const okTTHash = sessionHashTree(session, okTT)
  if (!checkerHash || !typListHash || !recordValHash || !okTTHash) return null
  const verifyKey = sha256(`vc1:${checkerHash}:${typListHash}:${recordValHash}:${okTTHash}`)
  return { verifyKey, checkerHash, typListHash, recordValHash, okTTHash }
}

function readJsonFile<T>(path: string): T | null {
  if (!existsSync(path)) return null
  try {
    return JSON.parse(readFileSync(path, "utf-8")) as T
  } catch {
    return null
  }
}

function writeJsonAtomic(path: string, value: unknown): void {
  const dir = dirname(path)
  mkdirSync(dir, { recursive: true })
  const staged = `${path}.tmp.${process.pid}.${Math.random().toString(36).slice(2, 8)}`
  try {
    writeFileSync(staged, JSON.stringify(value, null, 2) + "\n", "utf-8")
    renameSync(staged, path)
  } catch {
    try { if (existsSync(staged)) unlinkSync(staged) } catch {}
  }
}

/// Look up a cached verification pass across primary + main-checkout `.disp-cache` directories.
export function lookupVerifyCache(verifyKey: string, root = repoRoot()): VerifyCacheEntry | null {
  if (!verifyCacheEnabled()) return null
  for (const dir of readVerifyCacheDirs(root)) {
    const file = readJsonFile<VerifyCacheFile>(join(dir, VERIFY_CACHE_FILENAME))
    const hit = file?.schemaVersion === 1 ? file.entries?.[verifyKey] : undefined
    if (hit) return hit
  }
  return null
}

/// Persist a verified module check atomically under the primary `.disp-cache` directory.
export function recordVerifyCache(verifyKey: string, entry: VerifyCacheEntry, root = repoRoot()): void {
  if (!verifyCacheEnabled()) return
  const target = join(primaryVerifyCacheDir(root), VERIFY_CACHE_FILENAME)
  const existing = readJsonFile<VerifyCacheFile>(target)
  const data: VerifyCacheFile = existing?.schemaVersion === 1 && existing.entries
    ? existing
    : { schemaVersion: 1, entries: {} }
  data.entries[verifyKey] = entry
  writeJsonAtomic(target, data)
}

/// Look up a certified checker in `cert-chain.json` across primary + main-checkout cache dirs.
export function lookupCertChain(checkerHash: string, root = repoRoot()): CertChainEntry | null {
  for (const dir of readVerifyCacheDirs(root)) {
    const file = readJsonFile<CertChainFile>(join(dir, CERT_CHAIN_FILENAME))
    const hit = file?.schemaVersion === 1 ? file.certs?.[checkerHash] : undefined
    if (hit) return hit
  }
  return null
}

/// Record a verified checker certificate (e.g. `T_0.5` certified by `T_0`, or `T_1` certified by `T_0.5`).
export function recordCertChain(entry: CertChainEntry, root = repoRoot()): void {
  const target = join(primaryVerifyCacheDir(root), CERT_CHAIN_FILENAME)
  const existing = readJsonFile<CertChainFile>(target)
  const data: CertChainFile = existing?.schemaVersion === 1 && existing.certs
    ? existing
    : { schemaVersion: 1, certs: {} }
  data.certs[entry.checkerHash] = entry
  writeJsonAtomic(target, data)
}

/// Resolve a checker's provenance tier and chain back to `T_0` (`core/kernel.lock.json`).
export function classifyProvenance(
  checkerHash: string,
  root = repoRoot(),
): { tier: ProvenanceTier; certChain?: string[] } {
  const t0 = trustedSeedRootHash(root)
  if (t0 && checkerHash === t0) {
    return { tier: "t0-root", certChain: [t0] }
  }
  // Walk certificate chain (cycle-guarded) back to `T_0`.
  const chain: string[] = [checkerHash]
  const seen = new Set<string>([checkerHash])
  let cur = checkerHash
  while (chain.length <= 16) {
    const cert = lookupCertChain(cur, root)
    if (!cert || !cert.groundedInT0) break
    if (seen.has(cert.checkedByHash)) break
    chain.push(cert.checkedByHash)
    seen.add(cert.checkedByHash)
    if (t0 && cert.checkedByHash === t0) {
      return { tier: "t0-grounded", certChain: chain }
    }
    cur = cert.checkedByHash
  }
  return { tier: "unverified" }
}

/// Append a module verification provenance record to `session`.
export function recordSessionProvenance(session: object, info: ModuleProvenance): void {
  let list = sessionProvenance.get(session)
  if (!list) {
    list = []
    sessionProvenance.set(session, list)
  }
  list.push(info)
}

/// Read all module provenance records collected for `session`.
export function getSessionProvenance(session: object): readonly ModuleProvenance[] {
  return sessionProvenance.get(session) ?? []
}
