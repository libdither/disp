/// Hash-linked, tamper-evident native x86-64 fast bundle for `core/kernel.disp` + `lib/theories/auto.disp`.
///
/// Trust & provenance design:
///   - `core/fast-cache.lock.json` (committed, ~4 KB, deterministic JSON, no timestamps) pins:
///       1. Live source SHA-256s of `core/kernel.lock.json`, `core/*.disp`, the x86 compiler/TV
///          pipeline, and `lib/theories/auto.disp`.
///       2. Soundness-proof source hashes (`lib/x86/verify_laws.disp`, `lib/x86/proofs.disp`,
///          and `core/kernel.lock.json:rootSha256`).
///       3. Every compiled x86-64 view's `{ specHash, rawFoModSha256, optFoModSha256,
///          x86BytesSha256, tconstsSha256, certChain, viewDigest }` and a smoke-parity check.
///       4. The bundle Merkle root `bundleSha256`.
///   - `.disp-cache/fast-bundle/<bundleSha256>.json` (cached binary payload) is NEVER trusted on
///     face value. Before a single byte of machine code is installed on a session, `verifyFastBundle`
///     runs fail-closed (<50ms) checks on lockfile integrity, live source freshness, `kernel.lock.json`
///     anchoring, binary + `tconsts` SHA-256 digests, and a <2ms runtime smoke-parity check.
///   - Any integrity/tamper failure ALWAYS throws (even in `"auto"` mode). Non-tamper misses
///     (missing payload file, stale local sources while editing) skip cleanly in `"auto"` mode and
///     throw in `"require"` mode (`DISP_FAST_BUNDLE=require`).

import { createHash } from "node:crypto"
import { existsSync, mkdirSync, readFileSync, renameSync, unlinkSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import type { ParseItemStats } from "../compile.js"
import type { CertKind } from "../core/provenance.js"
import { trustedKernelLocks, type TrustedKernelLocks } from "../elab/verify-cache.js"
import type { Tree } from "../eval/eager.js"
import type { WasmEvalSession } from "../eval/wasm-eval.js"
import { dumpTreeDag, loadTreeDag, type TreeConstPayload } from "../eval/wasm-ast.js"
import { findMainCheckoutRoot, repoRoot } from "../eval/worktree.js"
import { canonicalJson, hashTreeHandle } from "./store.js"

const HEX64 = /^[0-9a-f]{64}$/

export const FAST_CACHE_LOCK_REL = "core/fast-cache.lock.json"
export const FAST_BUNDLE_DIR_REL = ".disp-cache/fast-bundle"

/// Core source files hashed into `inputs.coreSourcesSha256`.
export const FAST_CACHE_CORE_FILES: readonly string[] = [
  "core/primitives.disp",
  "core/eff.disp",
  "core/sym_machine.disp",
  "core/kernel.disp",
]

/// x86 compiler, translation-validator, and FO extractor files hashed into `inputs.x86PipelineSha256`.
export const FAST_CACHE_X86_PIPELINE_FILES: readonly string[] = [
  "evaluators/wasm-eval/flywheel/auto-compile.ts",
  "lib/flywheel/accumulate.disp",
  "lib/flywheel/cert.disp",
  "lib/flywheel/certified_extract.disp",
  "lib/frontend/bracket.disp",
  "lib/frontend/cir.disp",
  "lib/flywheel/core_extract.disp",
  "lib/presheaf/pcm.disp",
  "lib/wasm/fo_compiler.disp",
  "lib/wasm/fo_opt.disp",
  "lib/wasm/u64.disp",
  "lib/x86/emit.disp",
  "lib/x86/eval.disp",
  "lib/x86/fo_x86.disp",
  "lib/x86/isa.disp",
  "lib/x86/lower.disp",
  "lib/x86/opt.disp",
  "lib/x86/proofs.disp",
  "lib/x86/proofs_tv.disp",
  "lib/x86/verify.disp",
  "lib/x86/verify_laws.disp",
  "src/opt/fast-bundle.ts",
  "src/x86/backend.ts",
]

/// Cert-generator source files hashed into `inputs.autoSourceSha256`.
export const FAST_CACHE_AUTO_FILES: readonly string[] = [
  "lib/theories/auto.disp",
  "lib/opt/env_kernel.disp",
  "lib/theories/tactics.disp",
]

export interface FastBundleTargetGroup {
  file: string
  raw: boolean
  names: readonly string[]
}

/// Ordered specification of views compiled, CompCert-certified, and sealed into the fast x86 bundle.
export const FAST_BUNDLE_TARGETS: readonly FastBundleTargetGroup[] = [
  {
    file: "core/sym_machine.disp",
    raw: true,
    names: [
      "env_lookup_tagged",
      "resolve_head",
      "check_eq_go",
      "env_lookup_memo",
      "m_steps_env",
      "eval_mach",
      "v_wf",
      "assume_eq_pair",
    ],
  },
  {
    file: "core/kernel.disp",
    raw: false,
    names: [
      "row_has",
      "h_pure",
      "h_pi",
      "h_univ",
      "h_ind",
      "h_w",
      "check_eff",
      "check_module_eff",
      "check_mod",
    ],
  },
  {
    file: "lib/opt/env_kernel.disp",
    raw: true,
    names: ["env_project", "bucket_lookup", "bucket_eq", "bucket_step", "bucket_steps", "K_env"],
  },
  {
    file: "lib/theories/auto.disp",
    raw: true,
    names: [
      "search_step_core",
      "search_run",
      "auto_cert_env",
      "auto_cert_row",
      "auto_cert_module_go",
      "auto_cert_module_row",
      "auto_cert_module",
    ],
  },
]

export interface FastCacheInputs {
  kernelLockSha256: string
  kernelRootSha256: string
  coreSourcesSha256: string
  x86PipelineSha256: string
  autoSourceSha256: string
  targetArch: string
}

export interface FastCacheSoundnessProofs {
  verifyLawsSourceSha256: string
  x86ProofsSourceSha256: string
  kernelRootSha256: string
}

export interface FastBundleSmokeCheck {
  viewName: string
  specHash: string
  cases: Array<{
    argTernaries: string[]
    expectedTernary: string
  }>
}

export interface FastBundleViewEntry {
  name: string
  sourceFile: string
  specHash: string
  inKernelLock: boolean
  arity: number
  memWords: number
  rawFoModSha256: string
  optFoModSha256: string
  x86BytesSha256: string
  x86BytesLen: number
  tconstsSha256: string
  tconstsCount: number
  certKind: CertKind
  certStage: string
  tvVerified: boolean
  certChain: string[]
  viewDigest: string
}

export interface FastCacheLockfile {
  schemaVersion: 1
  inputs: FastCacheInputs
  soundnessProofs: FastCacheSoundnessProofs
  smokeCheck: FastBundleSmokeCheck
  /// SHA-256 of the compact shared-DAG list of all view spec handles (`payload.specsDag`).
  specsDagSha256: string
  views: FastBundleViewEntry[]
  bundleSha256: string
}

export interface FastBundlePayloadView {
  name: string
  specHash: string
  arity: number
  memWords: number
  certKind: CertKind
  bytesB64: string
  /// Compact shared-DAG encoding of the view's tree-constant list (or `null` when `tconstsCount === 0`).
  tconstsDag: TreeConstPayload | null
  viewDigest: string
}

export interface FastBundlePayload {
  schemaVersion: 1
  bundleSha256: string
  inputs: FastCacheInputs
  /// Single shared-DAG encoding of all `views.length` spec tree handles so every view can be
  /// eagerly hash-consed & registered in the session's permanent base scope at startup (even when
  /// modules hydrate via `GraphStore` or `surface.disp` re-exports without firing per-`let` hooks).
  specsDag: TreeConstPayload
  views: FastBundlePayloadView[]
}

export interface VerifiedFastView {
  entry: FastBundleViewEntry
  bytes: Uint8Array
  tconstsDag: TreeConstPayload | null
}

export type FastBundleErrorCode =
  | "missing-lockfile"
  | "missing-payload"
  | "stale-inputs"
  | "arch-mismatch"
  | "x86-unsupported"
  | "malformed-lockfile"
  | "lockfile-digest-mismatch"
  | "view-digest-mismatch"
  | "kernel-lock-mismatch"
  | "cert-chain-invalid"
  | "unverified-view"
  | "malformed-payload"
  | "payload-bundle-mismatch"
  | "payload-view-mismatch"
  | "specs-dag-tampered"
  | "x86-bytes-tampered"
  | "tconsts-tampered"
  | "smoke-parity-failed"

export type FastBundleVerifyResult =
  | {
      ok: true
      lock: FastCacheLockfile
      payload: FastBundlePayload
      payloadPath: string
      viewsBySpecHash: Map<string, VerifiedFastView>
      viewsByName: Map<string, VerifiedFastView>
      ms: number
    }
  | {
      ok: false
      code: FastBundleErrorCode
      tamper: boolean
      reason: string
      ms: number
    }

export type FastBundleMode = "auto" | "require" | "off"

export interface FastBundleInstaller {
  bundleSha256: string
  viewsCount: number
  verifyMs: number
  onParseItem: (item: ParseItemStats) => void
  installed: string[]
  keepHandles: () => Tree[]
  hasSpecHash: (specHash: string) => boolean
}

function sha256Text(s: string): string {
  return createHash("sha256").update(s).digest("hex")
}

export function sha256Bytes(bytes: Uint8Array): string {
  return createHash("sha256").update(bytes).digest("hex")
}

function hashFileSet(root: string, relPaths: readonly string[]): string {
  const h = createHash("sha256")
  const sorted = [...relPaths].sort()
  for (const rel of sorted) {
    const abs = resolve(root, rel)
    const content = readFileSync(abs)
    h.update(`file:${rel}\0`)
    h.update(content)
    h.update("\0")
  }
  return h.digest("hex")
}

export function computeTconstsSha256(tconstsDag: TreeConstPayload | null): string {
  return sha256Text(`disp-fast-tconsts-dag-v1:${canonicalJson(tconstsDag)}`)
}

export function computeSpecsDagSha256(specsDag: TreeConstPayload): string {
  return sha256Text(`disp-fast-specs-dag-v1:${canonicalJson(specsDag)}`)
}

export function packHandlesListToDag(session: WasmEvalSession, hs: readonly number[]): TreeConstPayload {
  let acc = session.leaf()
  for (let i = hs.length - 1; i >= 0; i--) acc = session.fork(hs[i]!, acc)
  return dumpTreeDag(session, acc, 0)
}

export function packTconstsToDag(session: WasmEvalSession, hs: readonly number[]): TreeConstPayload | null {
  if (hs.length === 0) return null
  return packHandlesListToDag(session, hs)
}

export function unpackTconstsFromDag(
  session: WasmEvalSession,
  dag: TreeConstPayload | null,
  expectedCount: number,
): number[] {
  if (expectedCount === 0) return []
  if (!dag) throw new Error(`[fast-bundle] missing tconstsDag (expected ${expectedCount} constants)`)
  let cur = loadTreeDag(session, dag, session.leaf())
  const out: number[] = []
  while (true) {
    const c = session.classify!(cur)
    if (c.tag === "leaf") break
    if (c.tag !== "fork") throw new Error("[fast-bundle] malformed tconstsDag list")
    out.push(c.left)
    cur = c.right
  }
  if (out.length !== expectedCount) {
    throw new Error(`[fast-bundle] tconstsDag length mismatch: got ${out.length}, expected ${expectedCount}`)
  }
  return out
}

export function computeViewDigest(entry: Omit<FastBundleViewEntry, "viewDigest">): string {
  return sha256Text(`disp-fast-view-v1:${canonicalJson(entry)}`)
}

export function computeBundleSha256(lock: Omit<FastCacheLockfile, "bundleSha256">): string {
  return sha256Text(`disp-fast-bundle-v1:${canonicalJson(lock)}`)
}

export function currentTargetArch(): string {
  return `${process.platform}-${process.arch}`
}

export function computeFastCacheInputs(root = repoRoot()): FastCacheInputs {
  const kernelLockPath = join(root, "core", "kernel.lock.json")
  const kernelLockRaw = readFileSync(kernelLockPath)
  const kernelLockSha256 = sha256Bytes(kernelLockRaw)
  const parsed = JSON.parse(kernelLockRaw.toString("utf-8")) as { rootSha256?: unknown }
  if (typeof parsed.rootSha256 !== "string" || !HEX64.test(parsed.rootSha256)) {
    throw new Error(`Invalid rootSha256 in ${kernelLockPath}`)
  }
  return {
    kernelLockSha256,
    kernelRootSha256: parsed.rootSha256,
    coreSourcesSha256: hashFileSet(root, FAST_CACHE_CORE_FILES),
    x86PipelineSha256: hashFileSet(root, FAST_CACHE_X86_PIPELINE_FILES),
    autoSourceSha256: hashFileSet(root, FAST_CACHE_AUTO_FILES),
    targetArch: currentTargetArch(),
  }
}

export function computeSoundnessProofs(root = repoRoot(), kernelRootSha256: string): FastCacheSoundnessProofs {
  return {
    verifyLawsSourceSha256: sha256Bytes(readFileSync(join(root, "lib", "x86", "verify_laws.disp"))),
    x86ProofsSourceSha256: sha256Bytes(readFileSync(join(root, "lib", "x86", "proofs.disp"))),
    kernelRootSha256,
  }
}

export function primaryFastBundleDir(root = repoRoot()): string {
  return process.env.DISP_FAST_BUNDLE_DIR
    ? resolve(process.env.DISP_FAST_BUNDLE_DIR)
    : join(root, FAST_BUNDLE_DIR_REL)
}

export function readFastBundleDirs(root = repoRoot()): string[] {
  const primary = primaryFastBundleDir(root)
  const dirs = [primary]
  if (!process.env.DISP_FAST_BUNDLE_DIR) {
    const main = findMainCheckoutRoot(root)
    if (main) {
      const mainDir = join(main, FAST_BUNDLE_DIR_REL)
      if (mainDir !== primary) dirs.push(mainDir)
    }
  }
  return dirs
}

export function fastBundlePayloadPath(bundleSha256: string, bundleDir: string): string {
  return join(bundleDir, `${bundleSha256}.json`)
}

export function resolveFastBundleMode(override?: FastBundleMode): FastBundleMode {
  if (override) return override
  const raw = (process.env.DISP_FAST_BUNDLE ?? "auto").trim().toLowerCase()
  if (raw === "0" || raw === "off" || raw === "false" || raw === "none") return "off"
  if (raw === "require" || raw === "strict") return "require"
  return "auto"
}

export function pinnedHashInKernelLocks(locks: TrustedKernelLocks, name: string): string | null {
  if (name === "check_module_eff") return locks.rootSha256
  if (typeof locks.handlers[name] === "string") return locks.handlers[name]!
  if (typeof locks.defs[name] === "string") return locks.defs[name]!
  return null
}

function fail(code: FastBundleErrorCode, tamper: boolean, reason: string, t0: number): FastBundleVerifyResult {
  return { ok: false, code, tamper, reason, ms: performance.now() - t0 }
}

/// Fail-closed verifier for `core/fast-cache.lock.json` + `.disp-cache/fast-bundle/<bundleSha256>.json`.
/// Checks:
///   1. Lockfile JSON schema, per-view `viewDigest`, and bundle Merkle root `bundleSha256`.
///   2. Live repository source hashes (`core/kernel.lock.json`, `core/*.disp`, x86 pipeline, `auto.disp`).
///   3. `core/kernel.lock.json` anchoring for `rootSha256`, every kernel-pinned view's `specHash`,
///      `certChain` continuity, and `tvVerified === true`.
///   4. Cached payload existence, `bundleSha256` match, per-view metadata match, raw x86 machine-code
///      SHA-256 + length, and `tconstsTernary` canonical SHA-256 + count.
export function verifyFastBundle(opts: {
  root?: string
  lockPath?: string
  bundleDir?: string
  expectedArch?: string
} = {}): FastBundleVerifyResult {
  const t0 = performance.now()
  const root = opts.root ? resolve(opts.root) : repoRoot()
  const lockPath = opts.lockPath ? resolve(opts.lockPath) : join(root, FAST_CACHE_LOCK_REL)
  if (!existsSync(lockPath)) {
    return fail("missing-lockfile", false, `Lockfile not found: ${lockPath}`, t0)
  }

  let lock: FastCacheLockfile
  try {
    lock = JSON.parse(readFileSync(lockPath, "utf-8")) as FastCacheLockfile
  } catch (err) {
    return fail("malformed-lockfile", true, `Failed to parse ${lockPath}: ${(err as Error).message}`, t0)
  }
  if (
    !lock ||
    lock.schemaVersion !== 1 ||
    !lock.inputs ||
    !lock.soundnessProofs ||
    !lock.smokeCheck ||
    typeof lock.specsDagSha256 !== "string" ||
    !HEX64.test(lock.specsDagSha256) ||
    !Array.isArray(lock.views) ||
    typeof lock.bundleSha256 !== "string" ||
    !HEX64.test(lock.bundleSha256)
  ) {
    return fail("malformed-lockfile", true, `Lockfile schema invalid: ${lockPath}`, t0)
  }

  // 1. Verify every viewDigest and bundleSha256 before trusting any field
  for (const v of lock.views) {
    if (!v || typeof v.viewDigest !== "string" || !HEX64.test(v.viewDigest)) {
      return fail("malformed-lockfile", true, `Missing or invalid viewDigest in ${lockPath}`, t0)
    }
    const { viewDigest, ...rest } = v
    const expectedDigest = computeViewDigest(rest)
    if (expectedDigest !== viewDigest) {
      return fail(
        "view-digest-mismatch",
        true,
        `View '${v.name}' viewDigest mismatch (expected ${expectedDigest.slice(0, 12)}, got ${viewDigest.slice(0, 12)})`,
        t0,
      )
    }
  }
  const { bundleSha256, ...lockBody } = lock
  const expectedBundleSha = computeBundleSha256(lockBody)
  if (expectedBundleSha !== bundleSha256) {
    return fail(
      "lockfile-digest-mismatch",
      true,
      `Lockfile bundleSha256 mismatch (expected ${expectedBundleSha.slice(0, 12)}, got ${bundleSha256.slice(0, 12)})`,
      t0,
    )
  }

  // 2. Check arch and live source freshness
  const arch = opts.expectedArch ?? currentTargetArch()
  if (lock.inputs.targetArch !== arch) {
    return fail("arch-mismatch", false, `Lockfile targets ${lock.inputs.targetArch}, host is ${arch}`, t0)
  }
  const liveInputs = computeFastCacheInputs(root)
  const liveProofs = computeSoundnessProofs(root, liveInputs.kernelRootSha256)
  if (
    lock.inputs.kernelLockSha256 !== liveInputs.kernelLockSha256 ||
    lock.inputs.kernelRootSha256 !== liveInputs.kernelRootSha256 ||
    lock.inputs.coreSourcesSha256 !== liveInputs.coreSourcesSha256 ||
    lock.inputs.x86PipelineSha256 !== liveInputs.x86PipelineSha256 ||
    lock.inputs.autoSourceSha256 !== liveInputs.autoSourceSha256 ||
    lock.soundnessProofs.verifyLawsSourceSha256 !== liveProofs.verifyLawsSourceSha256 ||
    lock.soundnessProofs.x86ProofsSourceSha256 !== liveProofs.x86ProofsSourceSha256 ||
    lock.soundnessProofs.kernelRootSha256 !== liveProofs.kernelRootSha256
  ) {
    return fail(
      "stale-inputs",
      false,
      "Fast-cache lockfile inputs do not match live core/x86/auto sources (run `npm run opt:fast-cache -- --write-lock`)",
      t0,
    )
  }

  // 3. Verify kernel.lock.json anchoring & certChain on every view
  const kernelLocks = trustedKernelLocks(root)
  if (!kernelLocks) {
    return fail("kernel-lock-mismatch", true, `Unable to read core/kernel.lock.json under ${root}`, t0)
  }
  if (lock.inputs.kernelRootSha256 !== kernelLocks.rootSha256) {
    return fail("kernel-lock-mismatch", true, "Fast-cache kernelRootSha256 does not match core/kernel.lock.json", t0)
  }
  for (const v of lock.views) {
    if (!v.tvVerified || v.certStage !== "ok") {
      return fail("unverified-view", true, `View '${v.name}' is not translation-validated (tvVerified=${v.tvVerified}, stage=${v.certStage})`, t0)
    }
    const expectedChain = [
      kernelLocks.rootSha256,
      v.specHash,
      v.rawFoModSha256,
      v.optFoModSha256,
      v.x86BytesSha256,
      v.tconstsSha256,
    ]
    if (
      !Array.isArray(v.certChain) ||
      v.certChain.length !== expectedChain.length ||
      v.certChain.some((h, i) => h !== expectedChain[i])
    ) {
      return fail("cert-chain-invalid", true, `View '${v.name}' certChain continuity check failed`, t0)
    }
    const pinned = pinnedHashInKernelLocks(kernelLocks, v.name)
    if (v.inKernelLock) {
      if (!pinned || pinned !== v.specHash) {
        return fail(
          "kernel-lock-mismatch",
          true,
          `Kernel-pinned view '${v.name}' specHash (${v.specHash.slice(0, 12)}) does not match core/kernel.lock.json`,
          t0,
        )
      }
    } else if (pinned && pinned !== v.specHash) {
      return fail(
        "kernel-lock-mismatch",
        true,
        `View '${v.name}' conflicts with core/kernel.lock.json hash`,
        t0,
      )
    }
  }

  // 4. Locate and strictly verify the binary payload file
  const candidateDirs = opts.bundleDir ? [resolve(opts.bundleDir)] : readFastBundleDirs(root)
  let payloadPath: string | null = null
  for (const dir of candidateDirs) {
    const p = fastBundlePayloadPath(lock.bundleSha256, dir)
    if (existsSync(p)) {
      payloadPath = p
      break
    }
  }
  if (!payloadPath) {
    return fail(
      "missing-payload",
      false,
      `Fast-cache payload ${lock.bundleSha256.slice(0, 16)}.json not found in ${candidateDirs.join(", ")}`,
      t0,
    )
  }

  let payload: FastBundlePayload
  try {
    payload = JSON.parse(readFileSync(payloadPath, "utf-8")) as FastBundlePayload
  } catch (err) {
    return fail("malformed-payload", true, `Failed to parse payload ${payloadPath}: ${(err as Error).message}`, t0)
  }
  if (!payload || payload.schemaVersion !== 1 || !payload.specsDag || !Array.isArray(payload.views)) {
    return fail("malformed-payload", true, `Malformed payload schema in ${payloadPath}`, t0)
  }
  if (payload.bundleSha256 !== lock.bundleSha256) {
    return fail(
      "payload-bundle-mismatch",
      true,
      `Payload bundleSha256 (${String(payload.bundleSha256).slice(0, 12)}) != lockfile (${lock.bundleSha256.slice(0, 12)})`,
      t0,
    )
  }
  if (computeSpecsDagSha256(payload.specsDag) !== lock.specsDagSha256) {
    return fail(
      "specs-dag-tampered",
      true,
      `Payload specsDag SHA-256 mismatch (tampered or corrupted spec handles)`,
      t0,
    )
  }
  if (payload.views.length !== lock.views.length) {
    return fail(
      "payload-view-mismatch",
      true,
      `Payload view count (${payload.views.length}) != lockfile (${lock.views.length})`,
      t0,
    )
  }

  const viewsBySpecHash = new Map<string, VerifiedFastView>()
  const viewsByName = new Map<string, VerifiedFastView>()
  for (let i = 0; i < lock.views.length; i++) {
    const lv = lock.views[i]!
    const pv = payload.views[i]
    if (
      !pv ||
      pv.name !== lv.name ||
      pv.specHash !== lv.specHash ||
      pv.arity !== lv.arity ||
      pv.memWords !== lv.memWords ||
      pv.certKind !== lv.certKind ||
      pv.viewDigest !== lv.viewDigest ||
      typeof pv.bytesB64 !== "string" ||
      (lv.tconstsCount === 0 ? pv.tconstsDag !== null : pv.tconstsDag === null || typeof pv.tconstsDag !== "object")
    ) {
      return fail("payload-view-mismatch", true, `Payload view #${i} ('${lv.name}') metadata mismatch`, t0)
    }
    const bytes = new Uint8Array(Buffer.from(pv.bytesB64, "base64"))
    if (bytes.length !== lv.x86BytesLen || sha256Bytes(bytes) !== lv.x86BytesSha256) {
      return fail(
        "x86-bytes-tampered",
        true,
        `x86-64 machine code SHA-256 mismatch for '${lv.name}' (tampered or corrupted payload)`,
        t0,
      )
    }
    if (computeTconstsSha256(pv.tconstsDag) !== lv.tconstsSha256) {
      return fail(
        "tconsts-tampered",
        true,
        `tconsts DAG SHA-256 mismatch for '${lv.name}' (tampered or corrupted payload)`,
        t0,
      )
    }
    const verified: VerifiedFastView = { entry: lv, bytes, tconstsDag: pv.tconstsDag }
    viewsBySpecHash.set(lv.specHash, verified)
    viewsByName.set(lv.name, verified)
  }

  return {
    ok: true,
    lock,
    payload,
    payloadPath,
    viewsBySpecHash,
    viewsByName,
    ms: performance.now() - t0,
  }
}

/// <2ms live RWX execution smoke-parity check on a verified bundle view inside `session`.
/// Installs the smoke view onto an ephemeral synthetic marker handle so it cannot collide with real
/// program trees, invokes it on every pinned test vector, and verifies exact ternary equality.
export function verifyFastBundleRuntimeSmoke(
  session: WasmEvalSession,
  verified: Extract<FastBundleVerifyResult, { ok: true }>,
): { ok: true; ms: number } | { ok: false; reason: string; ms: number } {
  const t0 = performance.now()
  if (!session.x86Supported?.() || !session.registerX86Morphism) {
    return { ok: false, reason: "Session does not support native x86-64 morphisms", ms: performance.now() - t0 }
  }
  const sc = verified.lock.smokeCheck
  const view = verified.viewsByName.get(sc.viewName)
  if (!view || view.entry.specHash !== sc.specHash) {
    return { ok: false, reason: `Smoke-check view '${sc.viewName}' missing or specHash mismatch`, ms: performance.now() - t0 }
  }
  if (!sc.cases || sc.cases.length === 0) {
    return { ok: false, reason: "Smoke-check has zero test cases", ms: performance.now() - t0 }
  }
  const leaf = session.leaf()
  const marker = session.fork(session.stem(leaf), session.stem(session.stem(leaf)))
  const tconsts = unpackTconstsFromDag(session, view.tconstsDag, view.entry.tconstsCount)
  const okReg = session.registerX86Morphism(marker, view.bytes, tconsts, view.entry.arity, {
    isTree: true,
    memWords: view.entry.memWords,
    certKind: view.entry.certKind,
  })
  if (!okReg) {
    return { ok: false, reason: `Failed to register smoke-check x86 view '${sc.viewName}'`, ms: performance.now() - t0 }
  }
  for (let i = 0; i < sc.cases.length; i++) {
    const tc = sc.cases[i]!
    let cur = marker
    for (const argT of tc.argTernaries) {
      cur = session.apply(cur, session.loadTernary(argT))
    }
    const got = session.dumpTernary(cur)
    if (got !== tc.expectedTernary) {
      return {
        ok: false,
        reason: `Smoke parity failed on '${sc.viewName}' case #${i}: expected '${tc.expectedTernary}', got '${got}'`,
        ms: performance.now() - t0,
      }
    }
  }
  return { ok: true, ms: performance.now() - t0 }
}

/// Atomically write a JSON file (temp file + rename) so concurrent readers never observe partial JSON.
export function writeJsonAtomic(path: string, data: unknown, pretty = false): void {
  mkdirSync(dirname(path), { recursive: true })
  const tmp = `${path}.${process.pid}.${Date.now()}.tmp`
  const text = pretty ? JSON.stringify(data, null, 2) + "\n" : JSON.stringify(data)
  writeFileSync(tmp, text, "utf-8")
  try {
    renameSync(tmp, path)
  } catch (err) {
    try { unlinkSync(tmp) } catch { /* ignore */ }
    throw err
  }
}

/// Build an `onParseItem` installer from the verified fast x86 bundle.
/// Throws immediately on any tamper/integrity error (even in `"auto"` mode) and on any error in `"require"` mode.
export function createFastBundleInstaller(
  session: WasmEvalSession,
  opts: {
    mode?: FastBundleMode
    root?: string
    lockPath?: string
    bundleDir?: string
    skipSmoke?: boolean
  } = {},
): FastBundleInstaller | null {
  const mode = resolveFastBundleMode(opts.mode)
  if (mode === "off") return null
  if (!session.x86Supported?.() || !session.registerX86Morphism) {
    if (mode === "require") {
      throw new Error("[fast-bundle] DISP_FAST_BUNDLE=require set, but native x86-64 JIT is unavailable on this session")
    }
    return null
  }
  const verified = verifyFastBundle({
    root: opts.root,
    lockPath: opts.lockPath,
    bundleDir: opts.bundleDir,
  })
  if (!verified.ok) {
    if (verified.tamper || mode === "require") {
      throw new Error(`[fast-bundle] ${verified.code}: ${verified.reason}`)
    }
    if (verified.code === "stale-inputs" && !process.env.DISP_QUIET) {
      process.stderr.write(`[fast-bundle] skipped (${verified.code}): ${verified.reason}\n`)
    }
    return null
  }
  if (!opts.skipSmoke) {
    const smoke = verifyFastBundleRuntimeSmoke(session, verified)
    if (!smoke.ok) {
      throw new Error(`[fast-bundle] smoke-parity-failed: ${smoke.reason}`)
    }
  }

  const hashMemo = new Map<number, string>()
  const seen = new Set<number>()
  const installed: string[] = []
  const keep: number[] = []

  // Eagerly hydrate all 23 verified spec tree handles from `payload.specsDag`, verify each live
  // tree's Merkle SHA-256 matches `entry.specHash`, and register every native x86-64 morphism right
  // at session startup (permanent base scope). Because `wasm-eval` is content-addressed (hash-consed),
  // any later `open use`, `surface.disp` re-export, or `GraphStore` snapshot hit interns to the exact
  // same arena handle and immediately dispatches through the certified x86-64 morphism.
  const specHandles = unpackTconstsFromDag(session, verified.payload.specsDag, verified.lock.views.length)
  for (let i = 0; i < verified.lock.views.length; i++) {
    const lv = verified.lock.views[i]!
    const specH = specHandles[i]!
    const liveHash = hashTreeHandle(session, specH, hashMemo)
    if (liveHash !== lv.specHash) {
      throw new Error(
        `[fast-bundle] specs-dag-tampered: hydrated spec #${i} ('${lv.name}') Merkle hash ${liveHash.slice(0, 12)} != locked ${lv.specHash.slice(0, 12)}`,
      )
    }
    const view = verified.viewsBySpecHash.get(lv.specHash)!
    const tconsts = unpackTconstsFromDag(session, view.tconstsDag, lv.tconstsCount)
    if (
      session.registerX86Morphism!(specH, view.bytes, tconsts, lv.arity, {
        isTree: true,
        memWords: lv.memWords,
        certKind: lv.certKind,
      })
    ) {
      seen.add(specH)
      keep.push(specH, ...tconsts)
      installed.push(`${lv.name}(${lv.viewDigest.slice(0, 8)}@fast-x86)`)
    }
  }

  const onParseItem = (item: ParseItemStats) => {
    if ((item.kind !== "let" && item.kind !== "field") || !item.name || item.tree === undefined) return
    const handle = item.tree as unknown as number
    if (seen.has(handle)) return
    seen.add(handle)
    const specHash = hashTreeHandle(session, handle, hashMemo)
    const view = verified.viewsBySpecHash.get(specHash)
    if (!view) return
    const tconsts = unpackTconstsFromDag(session, view.tconstsDag, view.entry.tconstsCount)
    if (
      session.registerX86Morphism!(handle, view.bytes, tconsts, view.entry.arity, {
        isTree: true,
        memWords: view.entry.memWords,
        certKind: view.entry.certKind,
      })
    ) {
      keep.push(handle, ...tconsts)
      installed.push(`${item.name}(${view.entry.viewDigest.slice(0, 8)}@fast-x86)`)
    }
  }

  return {
    bundleSha256: verified.lock.bundleSha256,
    viewsCount: verified.lock.views.length,
    verifyMs: verified.ms,
    onParseItem,
    installed,
    keepHandles: () => keep as unknown as Tree[],
    hasSpecHash: (specHash: string) => verified.viewsBySpecHash.has(specHash),
  }
}
