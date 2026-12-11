// Content-addressed persistent module verification receipts & T_0/T_1 provenance tracking.
//
// Soundness invariant: a cached verification hit applies ONLY when:
//   1. The exact Merkle SHA-256 of `(checkerTree, argsTree, entriesTree, okTTTree)` matches.
//   2. The receipt's own integrity digest (`receiptDigest`) verifies.
//   3. For kernel-trusted tiers (`t0-root` / `t1-certified`), `rootLockHash` and
//      `certChain[0]` still match a currently pinned hash in `core/kernel.lock.json`.
//   4. Zero-trust replay (`--verify-replay` / `DISP_VERIFY_REPLAY=1`) is not active.
//
// Provenance invariant:
//   - `"t0-root"` is granted ONLY when the executed checker tree's Merkle SHA-256 matches
//     `core/kernel.lock.json`'s pinned `rootSha256` (`b_check_module`) or
//     `defs.b_check_module_row`.
//   - `"t1-certified"` is granted ONLY when the executed checker was certified via an
//     unforgeable `T_0`-checked soundness proof chain anchored in `core/kernel.lock.json`.
//   - Everything else is `"unverified"` (rejected by default unless opted out).

import { createHash } from "node:crypto"
import { existsSync, mkdirSync, readFileSync, renameSync, unlinkSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import type { Session } from "../eval/types.js"
import { findMainCheckoutRoot, repoRoot } from "../eval/worktree.js"
import { hashTreeHandle } from "../opt/store.js"
import {
  isKernelTrusted,
  type HandlerEntry,
  type HandlerStackProvenance,
  type ModuleProvenanceTier,
  type ProvenanceRecord,
} from "../core/provenance.js"

export type ProvenanceTier = ModuleProvenanceTier
export type { HandlerEntry, HandlerStackProvenance, ProvenanceRecord }

export interface ModuleProvenance {
  label: string
  tier: ProvenanceTier
  checkerHash: string
  verifyKey: string
  fromCache: boolean
  certChain?: string[]
  handlerStack?: HandlerStackProvenance
  certGeneratorHash?: string
  provenance: ProvenanceRecord
}

export interface ReceiptReplayMeta {
  kind: "t0-eff" | "t0-direct" | "t0-row" | "t1-certified" | "unverified"
  depth?: number
  fuel?: number
  row?: { pi: boolean; univ: boolean; w: boolean }
  handlerStack?: HandlerStackProvenance
  certGeneratorHash?: string
  certChain?: string[]
}

export interface VerificationReceipt {
  schemaVersion: 2
  verifyKey: string
  checkerHash: string
  typListHash: string
  recordValHash: string
  okTTHash: string
  tier: ProvenanceTier
  rootLockHash?: string
  certChain: string[]
  handlerStack?: HandlerStackProvenance
  certGeneratorHash?: string
  provenance: ProvenanceRecord
  replay?: ReceiptReplayMeta
  receiptDigest: string
  verifiedAt: string
}

/// Alias kept for callers importing the previous name.
export type VerifyCacheEntry = VerificationReceipt

interface VerifyCacheFile {
  schemaVersion: 2
  entries: Record<string, VerificationReceipt>
}

export interface PinnedStackLock {
  sha256: string
  handlers: string[]
}

export interface TrustedKernelLocks {
  rootSha256: string
  rowRootSha256: string | null
  handlers: Record<string, string>
  stacks: Record<string, PinnedStackLock>
  defs: Record<string, string>
}

const VERIFY_CACHE_FILENAME = "verify-cache.json"
const HEX64 = /^[0-9a-f]{64}$/

const kernelLocksCache = new Map<string, TrustedKernelLocks | null>()
const sessionProvenance = new WeakMap<object, ModuleProvenance[]>()
// Per-session Merkle hash & small-Nat Peano memos (identical tree handles hash/encode/decode once per session).
const sessionHashMemo = new WeakMap<object, Map<unknown, string>>()
const sessionNatEncodeMemo = new WeakMap<object, Map<number, unknown>>()
const sessionNatDecodeMemo = new WeakMap<object, Map<unknown, number>>()

function sha256(s: string): string {
  return createHash("sha256").update(s).digest("hex")
}

/// Whether persistent module verification caching is enabled (opt out with `DISP_VERIFY_CACHE=0`).
export function verifyCacheEnabled(): boolean {
  return process.env.DISP_VERIFY_CACHE !== "0"
}

/// Whether zero-trust receipt replay is active (`DISP_VERIFY_REPLAY=1`).
export function verifyReplayEnabled(): boolean {
  return process.env.DISP_VERIFY_REPLAY === "1"
}

/// Whether unverified custom checkers are permitted via env opt-out (`DISP_ALLOW_UNVERIFIED=1`).
export function allowUnverifiedEnabled(): boolean {
  return process.env.DISP_ALLOW_UNVERIFIED === "1"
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

/// Read all pinned SHA-256 hashes (root, individual handlers, composed stacks, defs) from `core/kernel.lock.json`.
export function trustedKernelLocks(root = repoRoot()): TrustedKernelLocks | null {
  if (kernelLocksCache.has(root)) return kernelLocksCache.get(root)!
  const lockPath = join(root, "core", "kernel.lock.json")
  let locks: TrustedKernelLocks | null = null
  if (existsSync(lockPath)) {
    try {
      const parsed = JSON.parse(readFileSync(lockPath, "utf-8")) as {
        rootSha256?: unknown
        handlers?: Record<string, unknown>
        stacks?: Record<string, { sha256?: unknown; handlers?: unknown }>
        defs?: Record<string, unknown>
      }
      if (typeof parsed.rootSha256 === "string" && HEX64.test(parsed.rootSha256)) {
        const defs: Record<string, string> = {}
        if (parsed.defs && typeof parsed.defs === "object") {
          for (const [k, v] of Object.entries(parsed.defs)) {
            if (typeof v === "string" && HEX64.test(v)) defs[k] = v
          }
        }
        const handlers: Record<string, string> = {}
        if (parsed.handlers && typeof parsed.handlers === "object") {
          for (const [k, v] of Object.entries(parsed.handlers)) {
            if (typeof v === "string" && HEX64.test(v)) handlers[k] = v
          }
        }
        const stacks: Record<string, PinnedStackLock> = {}
        if (parsed.stacks && typeof parsed.stacks === "object") {
          for (const [k, v] of Object.entries(parsed.stacks)) {
            if (v && typeof v.sha256 === "string" && HEX64.test(v.sha256) && Array.isArray(v.handlers)) {
              const hs = v.handlers.filter((h): h is string => typeof h === "string")
              stacks[k] = { sha256: v.sha256, handlers: hs }
            }
          }
        }
        locks = {
          rootSha256: parsed.rootSha256,
          rowRootSha256: defs.b_check_module_row ?? defs.check_module_eff ?? null,
          handlers,
          stacks,
          defs,
        }
      }
    } catch {
      locks = null
    }
  }
  kernelLocksCache.set(root, locks)
  return locks
}

/// Clear the in-process lockfile cache (for tests or after regenerating `core/kernel.lock.json`).
export function clearKernelLocksCache(): void {
  kernelLocksCache.clear()
}

/// Pinned SHA-256 of the verified core root (`check_module_eff` in `core/kernel.lock.json`), or `null`.
export function trustedSeedRootHash(root = repoRoot()): string | null {
  return trustedKernelLocks(root)?.rootSha256 ?? null
}

/// Alias for `trustedSeedRootHash`: pinned SHA-256 of `check_module_eff`.
export function trustedEffRootHash(root = repoRoot()): string | null {
  return trustedKernelLocks(root)?.rootSha256 ?? null
}

/// Pinned SHA-256 of `b_check_module_row` / `check_module_eff` in `core/kernel.lock.json`, or `null`.
export function trustedSeedRowRootHash(root = repoRoot()): string | null {
  return trustedKernelLocks(root)?.rowRootSha256 ?? null
}

/// Resolve a composed handler-stack SHA-256 against `core/kernel.lock.json`'s pinned stacks & handlers.
/// Returns `null` if the stack or ANY of its constituent handlers is not pinned in `core/kernel.lock.json`.
export function resolvePinnedHandlerStack(
  stackHash: string,
  root = repoRoot(),
): HandlerStackProvenance | null {
  const locks = trustedKernelLocks(root)
  if (!locks) return null
  for (const [name, spec] of Object.entries(locks.stacks)) {
    if (spec.sha256 !== stackHash) continue
    const entries: HandlerEntry[] = []
    for (const hName of spec.handlers) {
      const hHash = locks.handlers[hName]
      if (!hHash) return null
      entries.push({ name: hName, hash: hHash })
    }
    return { name, stackHash, handlers: entries }
  }
  return null
}

const CAP_INDEX_TO_HANDLER: Record<number, string> = {
  0: "h_pi",
  1: "h_univ",
  2: "h_ind",
  3: "h_w",
}

/// Build a pinned `HandlerStackProvenance` for a custom `List(Cap)` row evaluated through pinned `stack_of_row`.
/// Soundness is guaranteed for EVERY row by Lean 4 + Rocq 9 `valid_stacks_proved`.
export function resolveCustomRowHandlerStack(
  stackHash: string,
  capIndices: number[],
  root = repoRoot(),
): HandlerStackProvenance | null {
  const locks = trustedKernelLocks(root)
  if (!locks?.defs.stack_of_row) return null
  const names: string[] = ["h_pure"]
  for (const idx of capIndices) {
    const hName = CAP_INDEX_TO_HANDLER[idx]
    if (hName) names.push(hName)
  }
  names.push("h_fail")
  const entries: HandlerEntry[] = []
  for (const hName of names) {
    const hHash = locks.handlers[hName]
    if (!hHash) return null
    entries.push({ name: hName, hash: hHash })
  }
  return { name: "custom", stackHash, handlers: entries, stackOfRowHash: locks.defs.stack_of_row }
}

/// True when `hash` matches a pinned T_0 root (`check_module_eff` / `b_check_module_row`).
export function isPinnedRootHash(hash: string, root = repoRoot()): boolean {
  const locks = trustedKernelLocks(root)
  if (!locks) return false
  return hash === locks.rootSha256 || (locks.rowRootSha256 != null && hash === locks.rowRootSha256)
}

/// Drop per-session Merkle hash & Nat memos (call before `endScope`, which may recycle arena handle IDs).
export function clearSessionHashMemo(session: object): void {
  sessionHashMemo.delete(session)
  sessionNatEncodeMemo.delete(session)
  sessionNatDecodeMemo.delete(session)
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

/// Decode a Disp Peano Nat tree (`leaf = 0`, `fork(leaf, n) = n + 1`) bounded by `max`.
/// Memoized per session so repeated `seed_fuel` (`16384`) decodes avoid 32k FFI calls per module.
export function decodeSmallNat<H>(session: Session<H>, handle: H, fallback: number, max = 100_000): number {
  if (!session.classify) return fallback
  const skey = session as unknown as object
  let memo = sessionNatDecodeMemo.get(skey)
  if (!memo) {
    memo = new Map()
    sessionNatDecodeMemo.set(skey, memo)
  }
  const hit = memo.get(handle)
  if (hit !== undefined) return hit <= max ? hit : fallback
  let cur = handle
  let n = 0
  while (n <= max) {
    const c = session.classify(cur)
    if (c.tag === "leaf") {
      memo.set(handle, n)
      return n
    }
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
/// Memoized per session so repeated `seed_fuel` (`16384`) encodes reuse one hash-consed spine.
export function encodeSmallNat<H>(session: Session<H>, n: number): H {
  const skey = session as unknown as object
  let memo = sessionNatEncodeMemo.get(skey)
  if (!memo) {
    memo = new Map()
    sessionNatEncodeMemo.set(skey, memo)
  }
  const hit = memo.get(n)
  if (hit !== undefined) return hit as H
  let acc = session.leaf()
  const leaf = session.leaf()
  for (let i = 0; i < n; i++) acc = session.fork(leaf, acc)
  memo.set(n, acc)
  return acc
}

export interface ComputedVerifyKey {
  verifyKey: string
  checkerHash: string
  typListHash: string
  recordValHash: string
  okTTHash: string
}

/// Compute the content-addressed verification key for a `(checker, args, entries, okTT)` check.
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
  const verifyKey = sha256(`vc2:${checkerHash}:${typListHash}:${recordValHash}:${okTTHash}`)
  return { verifyKey, checkerHash, typListHash, recordValHash, okTTHash }
}

/// Compute the integrity digest binding every cryptographic field of a `VerificationReceipt`.
export function computeReceiptDigest(r: Omit<VerificationReceipt, "receiptDigest" | "verifiedAt">): string {
  return sha256(JSON.stringify({
    v: r.schemaVersion,
    k: r.verifyKey,
    c: r.checkerHash,
    a: r.typListHash,
    e: r.recordValHash,
    o: r.okTTHash,
    t: r.tier,
    l: r.rootLockHash ?? null,
    ch: r.certChain,
    hs: r.handlerStack ?? null,
    cg: r.certGeneratorHash ?? null,
    rp: r.replay ?? null,
  }))
}

/// Construct a signed-digest `VerificationReceipt` ready to persist or audit.
export function buildVerificationReceipt(input: {
  verifyKey: string
  checkerHash: string
  typListHash: string
  recordValHash: string
  okTTHash: string
  tier: ProvenanceTier
  rootLockHash?: string
  certChain?: string[]
  handlerStack?: HandlerStackProvenance
  certGeneratorHash?: string
  replay?: ReceiptReplayMeta
}): VerificationReceipt {
  const certChain = input.certChain ? [...input.certChain] : []
  const provenance: ProvenanceRecord = {
    tier: input.tier,
    certChain,
    ...(input.rootLockHash ? { rootLockHash: input.rootLockHash } : {}),
    ...(input.handlerStack ? { handlerStack: input.handlerStack } : {}),
    ...(input.certGeneratorHash ? { certGeneratorHash: input.certGeneratorHash } : {}),
  }
  const base = {
    schemaVersion: 2 as const,
    verifyKey: input.verifyKey,
    checkerHash: input.checkerHash,
    typListHash: input.typListHash,
    recordValHash: input.recordValHash,
    okTTHash: input.okTTHash,
    tier: input.tier,
    ...(input.rootLockHash ? { rootLockHash: input.rootLockHash } : {}),
    certChain,
    ...(input.handlerStack ? { handlerStack: input.handlerStack } : {}),
    ...(input.certGeneratorHash ? { certGeneratorHash: input.certGeneratorHash } : {}),
    provenance,
    ...(input.replay ? { replay: input.replay } : {}),
  }
  return {
    ...base,
    receiptDigest: computeReceiptDigest(base),
    verifiedAt: new Date().toISOString(),
  }
}

/// Validate a `VerificationReceipt`'s internal digest, key consistency, and current lockfile anchor.
export function verifyReceiptIntegrity(
  receipt: VerificationReceipt,
  expectedKey?: string,
  root = repoRoot(),
): { ok: true } | { ok: false; reason: string } {
  if (!receipt || receipt.schemaVersion !== 2) return { ok: false, reason: "unsupported receipt schema" }
  if (expectedKey && receipt.verifyKey !== expectedKey) return { ok: false, reason: "verifyKey mismatch" }
  const recomputedKey = sha256(`vc2:${receipt.checkerHash}:${receipt.typListHash}:${receipt.recordValHash}:${receipt.okTTHash}`)
  if (recomputedKey !== receipt.verifyKey) return { ok: false, reason: "verifyKey does not match component hashes" }
  const expectedDigest = computeReceiptDigest(receipt)
  if (receipt.receiptDigest !== expectedDigest) return { ok: false, reason: "receiptDigest mismatch (tampered or corrupted)" }
  if (!receipt.provenance || receipt.provenance.tier !== receipt.tier) {
    return { ok: false, reason: "provenance tier mismatch" }
  }
  if (isKernelTrusted(receipt.tier)) {
    if (!receipt.rootLockHash || !isPinnedRootHash(receipt.rootLockHash, root)) {
      return { ok: false, reason: "stale or unpinned rootLockHash against core/kernel.lock.json" }
    }
    if (!Array.isArray(receipt.certChain) || receipt.certChain.length === 0 || !isPinnedRootHash(receipt.certChain[0]!, root)) {
      return { ok: false, reason: "certChain not anchored at pinned core/kernel.lock.json root" }
    }
    if (receipt.handlerStack) {
      if (receipt.handlerStack.name === "custom") {
        const locks = trustedKernelLocks(root)
        const ok =
          locks != null &&
          locks.defs.stack_of_row != null &&
          receipt.handlerStack.stackOfRowHash === locks.defs.stack_of_row &&
          receipt.handlerStack.handlers.length >= 2 &&
          receipt.handlerStack.handlers.every((h) => locks.handlers[h.name] === h.hash)
        if (!ok) {
          return { ok: false, reason: "stale or unpinned custom handlerStack against core/kernel.lock.json" }
        }
      } else {
        const pinned = resolvePinnedHandlerStack(receipt.handlerStack.stackHash, root)
        if (!pinned || pinned.name !== receipt.handlerStack.name) {
          return { ok: false, reason: "stale or unpinned handlerStack against core/kernel.lock.json" }
        }
      }
    }
  }
  return { ok: true }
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

/// Look up a cached verification receipt across primary + main-checkout `.disp-cache` directories.
/// Rejects tampered, corrupted, or stale-lockfile receipts (and always misses under `--verify-replay`).
export function lookupVerifyCache(
  verifyKey: string,
  root = repoRoot(),
  opts?: { replay?: boolean },
): VerificationReceipt | null {
  if (!verifyCacheEnabled() || opts?.replay || verifyReplayEnabled()) return null
  for (const dir of readVerifyCacheDirs(root)) {
    const file = readJsonFile<VerifyCacheFile>(join(dir, VERIFY_CACHE_FILENAME))
    const hit = file?.schemaVersion === 2 ? file.entries?.[verifyKey] : undefined
    if (hit && verifyReceiptIntegrity(hit, verifyKey, root).ok) return hit
  }
  return null
}

/// Persist a verified module receipt atomically under the primary `.disp-cache` directory.
export function recordVerifyCache(verifyKey: string, entry: VerificationReceipt, root = repoRoot()): void {
  if (!verifyCacheEnabled()) return
  const target = join(primaryVerifyCacheDir(root), VERIFY_CACHE_FILENAME)
  const existing = readJsonFile<VerifyCacheFile>(target)
  const data: VerifyCacheFile = existing?.schemaVersion === 2 && existing.entries
    ? existing
    : { schemaVersion: 2, entries: {} }
  data.entries[verifyKey] = entry
  writeJsonAtomic(target, data)
}

/// Resolve a checker's provenance tier against `T_0` (`core/kernel.lock.json`).
export function classifyProvenance(
  checkerHash: string,
  root = repoRoot(),
): { tier: ProvenanceTier; certChain?: string[]; rootLockHash?: string } {
  const locks = trustedKernelLocks(root)
  if (locks && (checkerHash === locks.rootSha256 || (locks.rowRootSha256 != null && checkerHash === locks.rowRootSha256))) {
    return { tier: "t0-root", certChain: [checkerHash], rootLockHash: checkerHash }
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
