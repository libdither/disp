/// Practical Native x86-64 Compiler Driver, Bootstrap Cache, Structural Certifier, & Self-Improvement Bridge
/// (`src/x86/backend.ts`).
///
/// Compiles Disp source files and `FoMod`s to native x86-64 machine code via Disp's own:
///   - `lib/frontend/frontend.disp` (`ModArt` + `art_core_map`)
///   - `lib/flywheel/core_extract.disp` (`core_extract_from_art` -> `(rawFoMod, optFoMod, provenance)`)
///   - `lib/x86/fo_x86.disp` (`x86_emit_fo_mod` and `x86_emit_fo_mod_opt` with `x86_opt_pseudo`)
///   - `lib/wasm/fo_compiler.disp` (`Fo.verify_core_mod` + `Fo.verify_opt_mod` structural certifier)
///   - `lib/flywheel/tactics.disp` (`fw_propose_fo_candidates`)
///
/// Stage-1 native binaries for `x86_emit_fo_mod`, `x86_emit_fo_mod_opt`, and `core_extract_from_art`
/// are bootstrapped once per process and executed directly on silicon with zero Cranelift/Wasm.

import { createHash } from "node:crypto"
import { existsSync, mkdirSync, readdirSync, readFileSync, renameSync, rmSync, statSync, writeFileSync } from "node:fs"
import { basename, dirname, join, relative, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../compile.js"
import type { CertKind } from "../core/provenance.js"
import type { Session } from "../eval/types.js"
import type { Tree } from "../eval/eager.js"
import { wasmEvalBackend, type WasmEvalSession } from "../eval/wasm-eval.js"
import { dumpTreeDag, loadTreeDag, type TreeConstPayload } from "../eval/wasm-ast.js"
import {
  decodeNat,
  encodeStr,
  loadNativeFrontend,
  runNativeFile,
  type NativeFrontendRuntime,
} from "../frontend/native_driver.js"
import {
  computeNodeId,
  decodeNatHandle,
  encodeNatHandle,
  GraphStore,
  hashTreeHandle,
  type HostRegistry,
  type OptimizeTermReport,
  type SeededRepoNodes,
} from "../graph/index.js"
import type { CodecNode, ViewMetrics, X86ViewCode } from "../graph/types.js"
import { buildDispCpuModelExpr } from "./calibrate.js"
import type { ProofReceipt, RefinementStore, RepresentationInfo, StoredView } from "../opt/store.js"
import {
  autoCompileDispFiles,
  encodeFoModuleToDisp,
  type FoModule,
} from "../../evaluators/wasm-eval/flywheel/auto-compile.js"
import { runX86CandidatesIntoGraph, type X86BridgeCandidate } from "../../evaluators/wasm-eval/flywheel/graph-bridge.js"

const DEFAULT_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..", "..")

function decodeHandleList(session: WasmEvalSession, h: number): number[] {
  const out: number[] = []
  let cur = h
  while (true) {
    const c = session.classify!(cur)
    if (c.tag === "leaf") break
    if (c.tag !== "fork") throw new Error(`decodeHandleList: expected list, got ${c.tag}`)
    out.push(c.left)
    cur = c.right
  }
  return out
}

function decodeDispString(session: WasmEvalSession, h: number): string {
  const cps = decodeHandleList(session, h).map(ch => decodeNat(session as unknown as Session<Tree>, ch as unknown as Tree))
  return String.fromCodePoint(...cps)
}

function decodeFoModEntryArity(session: WasmEvalSession, foModH: number): number {
  const modPair = session.classify!(foModH)
  if (modPair.tag !== "fork") throw new Error("decodeFoModEntryArity: expected FoMod pair")
  const inner = session.classify!(modPair.right)
  if (inner.tag !== "fork") throw new Error("decodeFoModEntryArity: expected (fns, entry)")
  const fns = decodeHandleList(session, inner.left)
  const entryIdx = decodeNat(session as unknown as Session<Tree>, inner.right as unknown as Tree)
  const entryFn = fns[entryIdx]
  if (entryFn === undefined) throw new Error(`decodeFoModEntryArity: missing entry fn ${entryIdx}`)
  const fnPair = session.classify!(entryFn)
  if (fnPair.tag !== "fork") throw new Error("decodeFoModEntryArity: expected FoFn pair")
  const fnInner = session.classify!(fnPair.right)
  if (fnInner.tag !== "fork") throw new Error("decodeFoModEntryArity: expected ((arity, locals), body)")
  const sigPair = session.classify!(fnInner.left)
  if (sigPair.tag !== "fork") throw new Error("decodeFoModEntryArity: expected (arity, locals)")
  return decodeNat(session as unknown as Session<Tree>, sigPair.left as unknown as Tree)
}

// ---- X86ViewCode codecs ----

/// Encode native x86-64 bytes and arena `tconsts` handles into a portable `X86ViewCode` payload.
export function encodeX86ViewCode(
  session: Pick<WasmEvalSession, "dumpTernary">,
  bytes: Uint8Array,
  tconsts: readonly number[] = [],
  opts: {
    kind?: "x86-64-tree" | "x86-64-word"
    memWords?: number
    tactic?: string
    cpuId?: string
  } = {},
): X86ViewCode {
  const kind = opts.kind ?? "x86-64-tree"
  const tconstsTernary = tconsts.length > 0 ? tconsts.map(h => session.dumpTernary(h)) : undefined
  return {
    kind,
    bytesB64: Buffer.from(bytes).toString("base64"),
    ...(tconstsTernary ? { tconstsTernary } : {}),
    ...(opts.memWords ? { memWords: opts.memWords } : {}),
    ...(opts.tactic ? { tactic: opts.tactic } : {}),
    ...(opts.cpuId ? { cpuId: opts.cpuId } : {}),
  }
}

/// Decode a portable `X86ViewCode` payload into raw machine-code bytes and hydrated arena `tconsts`.
export function decodeX86ViewCode(
  session: Pick<WasmEvalSession, "loadTernary">,
  code: X86ViewCode,
): { bytes: Uint8Array; tconsts: number[] } {
  const bytes = new Uint8Array(Buffer.from(code.bytesB64, "base64"))
  const tconsts = (code.tconstsTernary ?? []).map(t => session.loadTernary(t))
  return { bytes, tconsts }
}

// ---- Bootstrapped Native x86-64 Compiler ----

interface CachedBootstrap {
  mode: "emit_fo_mod" | "two_pass"
  emitFoBytes?: Uint8Array
  emitFoTconstsTernary?: string[]
  emitFoOptBytes?: Uint8Array
  emitFoOptTconstsTernary?: string[]
  emitFoMemoBytes?: Uint8Array
  emitFoMemoTconstsTernary?: string[]
  selfOptReport?: {
    rawBytes: number
    stage2Bytes: number
    stage3Bytes: number
    fixpoint: boolean
  }
  coreExtractBytes?: Uint8Array
  coreExtractTconstsTernary?: string[]
  compBytes?: Uint8Array
  compTconstsTernary?: string[]
  emitBytes?: Uint8Array
  emitTconstsTernary?: string[]
  bootstrapMs: number
}

const BOOTSTRAP_CACHE = new Map<string, CachedBootstrap>()

// Per-session hydrated `tconsts` handle cache (avoids re-running `loadTernary` on every compile/extract call).
const SESSION_TCONSTS_CACHE = new WeakMap<WasmEvalSession, Map<string, number[]>>()

function hydrateTconstsCached(
  session: WasmEvalSession,
  cacheKey: string,
  ternaries: readonly string[],
): number[] {
  if (ternaries.length === 0) return []
  let byKey = SESSION_TCONSTS_CACHE.get(session)
  if (!byKey) {
    byKey = new Map()
    SESSION_TCONSTS_CACHE.set(session, byKey)
  }
  const hit = byKey.get(cacheKey)
  if (hit) return hit
  const loaded = ternaries.map(t => session.loadTernary(t))
  byKey.set(cacheKey, loaded)
  return loaded
}

interface SerializedX86View {
  name: string
  specDag: TreeConstPayload
  bytesB64: string
  tconstsDag?: TreeConstPayload
  arity: number
  memWords?: number
}

interface CachedCertHarness {
  bundleDag: TreeConstPayload
  views: SerializedX86View[]
}

const CERT_HARNESS_CACHE = new Map<string, CachedCertHarness>()

interface CachedElf64Emitter {
  bundleDag: TreeConstPayload
  views: SerializedX86View[]
}

const ELF64_EMITTER_CACHE = new Map<string, CachedElf64Emitter>()

interface CachedWordLowerer {
  bundleDag: TreeConstPayload
}

const WORD_LOWERER_CACHE = new Map<string, CachedWordLowerer>()

// ---- Content-Hashed Persistent Disk Cache (`.disp-cache/x86-bootstrap/`) ----

const X86_CACHE_SCHEMA_VERSION = "v1"

const X86_BOOTSTRAP_SEED_FILES = [
  "lib/x86/isa.disp",
  "lib/x86/emit.disp",
  "lib/x86/fo_x86.disp",
  "lib/wasm/u64.disp",
  "lib/enum.disp",
  "lib/prelude.disp",
  "lib/list.disp",
  "lib/raw_util.disp",
  "core/primitives.disp",
  "lib/option.disp",
] as const

const CORE_EXTRACT_SEED_FILES = [
  "lib/flywheel/core_extract.disp",
  "lib/frontend/cir.disp",
  "lib/frontend/bracket.disp",
  "lib/frontend/state.disp",
  "lib/frontend/module.disp",
] as const

const CERT_HARNESS_SEED_FILES = [
  "core/kernel.lock.json",
  "lib/wasm/fo_compiler.disp",
  "lib/frontend/cir.disp",
  "lib/frontend/bracket.disp",
  "lib/flywheel/tactics.disp",
  "lib/wasm/fo_opt.disp",
  "lib/search/egraph.disp",
  "lib/wasm/isa.disp",
  "lib/wasm/eval.disp",
  "lib/wasm/u64.disp",
  "lib/x86/sim.disp",
  "lib/x86/fo_x86.disp",
  "lib/x86/verify.disp",
] as const

const ELF64_EMITTER_SEED_FILES = [
  "lib/x86/elf64.disp",
  "lib/x86/isa.disp",
  "lib/x86/emit.disp",
  "lib/wasm/u64.disp",
  "lib/prelude.disp",
  "lib/list.disp",
  "lib/raw_util.disp",
] as const

const WORD_LOWERER_SEED_FILES = [
  "lib/x86/lower.disp",
  "lib/x86/opt.disp",
  "lib/x86/emit.disp",
  "lib/x86/isa.disp",
  "lib/wasm/u64.disp",
] as const

/// Current disk-cache schema version tag (hoisted function for cyclic ESM safety).
export function x86CacheSchemaVersion(): string {
  return X86_CACHE_SCHEMA_VERSION
}

/// Return true unless `DISP_X86_CACHE=0` explicitly disables persistent x86/frontend/pure-wasm disk caching.
export function x86DiskCacheEnabled(): boolean {
  return process.env.DISP_X86_CACHE !== "0"
}

/// Directory storing content-hashed x86 bootstrap, cert-harness, frontend, and pure-wasm cache artifacts.
export function x86CacheDir(repoRoot: string = DEFAULT_ROOT): string {
  return join(resolve(repoRoot), ".disp-cache", "x86-bootstrap")
}

function collectDispTransitiveDeps(repoRoot: string, seedRelPaths: readonly string[]): Array<{ rel: string; abs: string }> {
  const root = resolve(repoRoot)
  const visited = new Set<string>()
  const entries: Array<{ rel: string; abs: string }> = []
  const stack: string[] = seedRelPaths.map(p => resolve(root, p))

  while (stack.length > 0) {
    const abs = stack.pop()!
    if (visited.has(abs)) continue
    visited.add(abs)
    const rel = relative(root, abs).replace(/\\/g, "/")
    entries.push({ rel, abs })

    if (!abs.endsWith(".disp") || !existsSync(abs)) continue
    let text: string
    try {
      text = readFileSync(abs, "utf8")
    } catch {
      continue
    }
    const stripped = text.replace(/\/\/[^\n]*/g, "")
    const re = /\buse\s+(?:raw\s+)?"([^"]+)"/g
    let m: RegExpExecArray | null
    while ((m = re.exec(stripped)) !== null) {
      const req = m[1]!
      let depAbs = resolve(dirname(abs), req)
      if (!existsSync(depAbs) && /^(lib|core|std)\//.test(req)) {
        const stdlib = resolve(root, req)
        if (existsSync(stdlib)) depAbs = stdlib
      }
      if (!visited.has(depAbs) && existsSync(depAbs)) {
        stack.push(depAbs)
      }
    }
  }

  entries.sort((a, b) => (a.rel < b.rel ? -1 : a.rel > b.rel ? 1 : 0))
  return entries
}

/// Compute a deterministic SHA-256 hex digest over schema version, platform/arch, `extraParts`,
/// and the transitive `.disp` closure of `seedRelPaths` under `repoRoot`.
export function hashDispCacheKey(
  repoRoot: string,
  namespace: string,
  seedRelPaths: readonly string[],
  extraParts: readonly string[] = [],
): string {
  const h = createHash("sha256")
  h.update(namespace).update("\0")
  h.update(X86_CACHE_SCHEMA_VERSION).update("\0")
  h.update(process.platform).update("\0")
  h.update(process.arch).update("\0")
  for (const extra of extraParts) {
    h.update(extra).update("\0")
  }
  for (const { rel, abs } of collectDispTransitiveDeps(repoRoot, seedRelPaths)) {
    h.update(rel).update("\0")
    try {
      h.update(readFileSync(abs))
    } catch {
      h.update("<MISSING>")
    }
    h.update("\0")
  }
  return h.digest("hex").slice(0, 32)
}

/// Read and parse a JSON disk cache artifact, returning `null` on missing/corrupt/unreadable files.
export function readX86DiskCacheJson<T>(
  filePath: string,
  reviver?: (key: string, value: unknown) => unknown,
): T | null {
  try {
    if (!existsSync(filePath)) return null
    const raw = readFileSync(filePath, "utf8")
    return JSON.parse(raw, reviver) as T
  } catch {
    return null
  }
}

/// Atomically write a JSON disk cache artifact via `<file>.tmp.<pid>` + `renameSync`,
/// and prune stale entries of the same `<prefix>-<sha>.json` family beyond 2 newest files.
export function writeX86DiskCacheJson(
  filePath: string,
  data: unknown,
  replacer?: (key: string, value: unknown) => unknown,
): void {
  const tmpPath = `${filePath}.tmp.${process.pid}`
  try {
    const dir = dirname(filePath)
    mkdirSync(dir, { recursive: true })
    writeFileSync(tmpPath, JSON.stringify(data, replacer), "utf8")
    renameSync(tmpPath, filePath)
    const name = basename(filePath)
    const m = /^([a-z0-9_-]+)-[0-9a-f]{32}\.json$/.exec(name)
    if (m) {
      const prefix = `${m[1]}-`
      const siblings = readdirSync(dir)
        .filter(f => f.startsWith(prefix) && f.endsWith(".json") && f !== name)
        .map(f => {
          const full = join(dir, f)
          try {
            return { full, mtimeMs: statSync(full).mtimeMs }
          } catch {
            return { full, mtimeMs: 0 }
          }
        })
        .sort((a, b) => b.mtimeMs - a.mtimeMs)
      for (const stale of siblings.slice(1)) {
        try {
          rmSync(stale.full, { force: true })
        } catch {
          // ignore
        }
      }
    }
  } catch {
    try {
      rmSync(tmpPath, { force: true })
    } catch {
      // ignore cleanup error
    }
  }
}

/// Deterministic SHA-256 key for the Stage-1/2 x86-64 bootstrap compiler (`bootstrap-<sha>.json`).
export function getX86BootstrapCacheKey(repoRoot: string = DEFAULT_ROOT): string {
  return hashDispCacheKey(repoRoot, "bootstrap", X86_BOOTSTRAP_SEED_FILES)
}

function getCoreExtractCacheKey(repoRoot: string): string {
  return hashDispCacheKey(repoRoot, "core-extract", CORE_EXTRACT_SEED_FILES, [
    getX86BootstrapCacheKey(repoRoot),
    "core_extract_from_art_arity",
  ])
}

function getCertHarnessCacheKey(repoRoot: string): string {
  return hashDispCacheKey(repoRoot, "cert-harness-v6", CERT_HARNESS_SEED_FILES, [
    getX86BootstrapCacheKey(repoRoot),
  ])
}

function getElf64EmitterCacheKey(repoRoot: string): string {
  return hashDispCacheKey(repoRoot, "elf64-x86-v4", ELF64_EMITTER_SEED_FILES, [
    getX86BootstrapCacheKey(repoRoot),
  ])
}

function getWordLowererCacheKey(repoRoot: string): string {
  return hashDispCacheKey(repoRoot, "word-lower-v1", WORD_LOWERER_SEED_FILES)
}

interface DiskBootstrapCache {
  version: string
  key: string
  mode: "emit_fo_mod" | "two_pass"
  emitFoBytes?: string
  emitFoTconstsTernary?: string[]
  emitFoOptBytes?: string
  emitFoOptTconstsTernary?: string[]
  emitFoMemoBytes?: string
  emitFoMemoTconstsTernary?: string[]
  selfOptReport?: {
    rawBytes: number
    stage2Bytes: number
    stage3Bytes: number
    fixpoint: boolean
  }
  compBytes?: string
  compTconstsTernary?: string[]
  emitBytes?: string
  emitTconstsTernary?: string[]
}

interface DiskCoreExtractCache {
  version: string
  key: string
  entrypoint: "core_extract_from_art_arity"
  coreExtractBytes: string
  coreExtractTconstsTernary: string[]
}

interface DiskCertHarnessCache {
  version: string
  key: string
  bundleDag: TreeConstPayload
  views: SerializedX86View[]
}

interface DiskElf64EmitterCache {
  version: string
  key: string
  bundleDag: TreeConstPayload
  views: SerializedX86View[]
}

interface DiskWordLowererCache {
  version: string
  key: string
  bundleDag: TreeConstPayload
}

function isStringArray(v: unknown): v is string[] {
  return Array.isArray(v) && v.every(x => typeof x === "string")
}

function decodeBase64NonEmpty(b64: unknown): Uint8Array | null {
  if (typeof b64 !== "string" || b64.length === 0) return null
  const buf = Buffer.from(b64, "base64")
  if (buf.length === 0) return null
  return new Uint8Array(buf.buffer, buf.byteOffset, buf.byteLength)
}

function loadStage1BootstrapFromDisk(repoRoot: string): CachedBootstrap | null {
  const t0 = performance.now()
  const key = getX86BootstrapCacheKey(repoRoot)
  const filePath = join(x86CacheDir(repoRoot), `bootstrap-${key}.json`)
  const parsed = readX86DiskCacheJson<DiskBootstrapCache>(filePath)
  if (!parsed || parsed.version !== X86_CACHE_SCHEMA_VERSION || parsed.key !== key) return null

  if (parsed.mode === "emit_fo_mod") {
    const emitFoBytes = decodeBase64NonEmpty(parsed.emitFoBytes)
    if (!emitFoBytes || !isStringArray(parsed.emitFoTconstsTernary)) return null
    let emitFoOptBytes: Uint8Array | undefined
    let emitFoOptTconstsTernary: string[] | undefined
    if (parsed.emitFoOptBytes !== undefined || parsed.emitFoOptTconstsTernary !== undefined) {
      const optBytes = decodeBase64NonEmpty(parsed.emitFoOptBytes)
      if (!optBytes || !isStringArray(parsed.emitFoOptTconstsTernary)) return null
      emitFoOptBytes = optBytes
      emitFoOptTconstsTernary = parsed.emitFoOptTconstsTernary
    }
    let emitFoMemoBytes: Uint8Array | undefined
    let emitFoMemoTconstsTernary: string[] | undefined
    if (parsed.emitFoMemoBytes !== undefined || parsed.emitFoMemoTconstsTernary !== undefined) {
      const memoBytes = decodeBase64NonEmpty(parsed.emitFoMemoBytes)
      if (!memoBytes || !isStringArray(parsed.emitFoMemoTconstsTernary)) return null
      emitFoMemoBytes = memoBytes
      emitFoMemoTconstsTernary = parsed.emitFoMemoTconstsTernary
    }
    return {
      mode: "emit_fo_mod",
      emitFoBytes,
      emitFoTconstsTernary: parsed.emitFoTconstsTernary,
      emitFoOptBytes,
      emitFoOptTconstsTernary,
      emitFoMemoBytes,
      emitFoMemoTconstsTernary,
      selfOptReport: parsed.selfOptReport,
      bootstrapMs: performance.now() - t0,
    }
  }

  if (parsed.mode === "two_pass") {
    const compBytes = decodeBase64NonEmpty(parsed.compBytes)
    const emitBytes = decodeBase64NonEmpty(parsed.emitBytes)
    if (!compBytes || !emitBytes || !isStringArray(parsed.compTconstsTernary) || !isStringArray(parsed.emitTconstsTernary)) {
      return null
    }
    return {
      mode: "two_pass",
      compBytes,
      compTconstsTernary: parsed.compTconstsTernary,
      emitBytes,
      emitTconstsTernary: parsed.emitTconstsTernary,
      bootstrapMs: performance.now() - t0,
    }
  }

  return null
}

function saveStage1BootstrapToDisk(repoRoot: string, cached: CachedBootstrap): void {
  const key = getX86BootstrapCacheKey(repoRoot)
  const filePath = join(x86CacheDir(repoRoot), `bootstrap-${key}.json`)
  const payload: DiskBootstrapCache = {
    version: X86_CACHE_SCHEMA_VERSION,
    key,
    mode: cached.mode,
    ...(cached.emitFoBytes ? { emitFoBytes: Buffer.from(cached.emitFoBytes).toString("base64") } : {}),
    ...(cached.emitFoTconstsTernary ? { emitFoTconstsTernary: cached.emitFoTconstsTernary } : {}),
    ...(cached.emitFoOptBytes ? { emitFoOptBytes: Buffer.from(cached.emitFoOptBytes).toString("base64") } : {}),
    ...(cached.emitFoOptTconstsTernary ? { emitFoOptTconstsTernary: cached.emitFoOptTconstsTernary } : {}),
    ...(cached.emitFoMemoBytes ? { emitFoMemoBytes: Buffer.from(cached.emitFoMemoBytes).toString("base64") } : {}),
    ...(cached.emitFoMemoTconstsTernary ? { emitFoMemoTconstsTernary: cached.emitFoMemoTconstsTernary } : {}),
    ...(cached.selfOptReport ? { selfOptReport: cached.selfOptReport } : {}),
    ...(cached.compBytes ? { compBytes: Buffer.from(cached.compBytes).toString("base64") } : {}),
    ...(cached.compTconstsTernary ? { compTconstsTernary: cached.compTconstsTernary } : {}),
    ...(cached.emitBytes ? { emitBytes: Buffer.from(cached.emitBytes).toString("base64") } : {}),
    ...(cached.emitTconstsTernary ? { emitTconstsTernary: cached.emitTconstsTernary } : {}),
  }
  writeX86DiskCacheJson(filePath, payload)
}

function loadCoreExtractFromDisk(repoRoot: string): { bytes: Uint8Array; tconstsTernary: string[] } | null {
  const key = getCoreExtractCacheKey(repoRoot)
  const filePath = join(x86CacheDir(repoRoot), `core-extract-${key}.json`)
  const parsed = readX86DiskCacheJson<DiskCoreExtractCache>(filePath)
  if (
    !parsed
    || parsed.version !== X86_CACHE_SCHEMA_VERSION
    || parsed.key !== key
    || parsed.entrypoint !== "core_extract_from_art_arity"
  ) {
    return null
  }
  const bytes = decodeBase64NonEmpty(parsed.coreExtractBytes)
  if (!bytes || !isStringArray(parsed.coreExtractTconstsTernary)) return null
  return { bytes, tconstsTernary: parsed.coreExtractTconstsTernary }
}

function saveCoreExtractToDisk(repoRoot: string, bytes: Uint8Array, tconstsTernary: string[]): void {
  const key = getCoreExtractCacheKey(repoRoot)
  const filePath = join(x86CacheDir(repoRoot), `core-extract-${key}.json`)
  const payload: DiskCoreExtractCache = {
    version: X86_CACHE_SCHEMA_VERSION,
    key,
    entrypoint: "core_extract_from_art_arity",
    coreExtractBytes: Buffer.from(bytes).toString("base64"),
    coreExtractTconstsTernary: tconstsTernary,
  }
  writeX86DiskCacheJson(filePath, payload)
}

/// Clear the in-process Stage-1 native compiler & cert-harness caches (and optionally `.disp-cache/x86-bootstrap/`).
export function clearX86BootstrapCache(opts?: { clearDisk?: boolean; repoRoot?: string }): void {
  BOOTSTRAP_CACHE.clear()
  CERT_HARNESS_CACHE.clear()
  ELF64_EMITTER_CACHE.clear()
  WORD_LOWERER_CACHE.clear()
  if (opts?.clearDisk) {
    try {
      rmSync(x86CacheDir(opts.repoRoot ?? DEFAULT_ROOT), { recursive: true, force: true })
    } catch {
      // ignore
    }
  }
}

/// Return true if Stage-1 x86-64 bootstrap artifacts are already warm in this process for `repoRoot`.
export function hasCachedX86Bootstrap(repoRoot: string = DEFAULT_ROOT): boolean {
  return BOOTSTRAP_CACHE.has(resolve(repoRoot))
}

function buildStage1Bootstrap(repoRoot: string): CachedBootstrap {
  const t0 = performance.now()
  const boot = wasmEvalBackend.createSession()
  try {
    const foX86Path = join(repoRoot, "lib", "x86", "fo_x86.disp")
    const emitPath = join(repoRoot, "lib", "x86", "emit.disp")

    // Try direct O(N) `x86_emit_fo_mod` + `x86_emit_fo_mod_opt` in one single parse of `fo_x86.disp`
    const { compiled: directC } = autoCompileDispFiles(boot, [foX86Path], {
      raw: true,
      filterNames: new Set(["x86_emit_fo_mod", "x86_emit_fo_mod_opt"]),
    })
    const directDef = directC.find(c => c.name === "x86_emit_fo_mod")
    const optDef = directC.find(c => c.name === "x86_emit_fo_mod_opt")

    if (directDef) {
      const { modHandle } = encodeFoModuleToDisp(boot, directDef.foModule)
      const pairH = boot.apply(directDef.handle, modHandle)
      const pc = boot.classify!(pairH)
      if (pc.tag !== "fork") throw new Error("Stage-0 x86_emit_fo_mod did not return (bytes, tconsts)")
      const emitFoBytes = boot.x86DecodeDispBytes!(pc.left)
      const emitFoTconsts = decodeHandleList(boot, pc.right)
      const emitFoTconstsTernary = emitFoTconsts.map(h => boot.dumpTernary(h))

      let emitFoOptBytes: Uint8Array | undefined
      let emitFoOptTconstsTernary: string[] | undefined
      let selfOptReport: CachedBootstrap["selfOptReport"]
      if (optDef) {
        const { modHandle: optModH } = encodeFoModuleToDisp(boot, optDef.foModule)
        const r1 = boot.x86ExecTreeBytes!(emitFoBytes, emitFoTconsts, [optModH])
        if (r1.status === 0) {
          const p1 = boot.classify!(r1.valueHandle)
          if (p1.tag === "fork") {
            const s1OptBytes = boot.x86DecodeDispBytes!(p1.left)
            const s1OptTconsts = decodeHandleList(boot, p1.right)
            // Stage-2: self-compile `x86_emit_fo_mod_opt` with ITSELF (`x86_opt_pseudo`-optimized)
            const r2 = boot.x86ExecTreeBytes!(s1OptBytes, s1OptTconsts, [optModH])
            const p2 = r2.status === 0 ? boot.classify!(r2.valueHandle) : null
            if (p2 && p2.tag === "fork") {
              const s2OptBytes = boot.x86DecodeDispBytes!(p2.left)
              const s2OptTconsts = decodeHandleList(boot, p2.right)
              emitFoOptBytes = s2OptBytes
              emitFoOptTconstsTernary = s2OptTconsts.map(h => boot.dumpTernary(h))
              // Stage-3: verify bit-for-bit self-optimization fixpoint (`Stage-2 === Stage-3`)
              const r3 = boot.x86ExecTreeBytes!(s2OptBytes, s2OptTconsts, [optModH])
              const p3 = r3.status === 0 ? boot.classify!(r3.valueHandle) : null
              if (p3 && p3.tag === "fork") {
                const s3OptBytes = boot.x86DecodeDispBytes!(p3.left)
                selfOptReport = {
                  rawBytes: s1OptBytes.length,
                  stage2Bytes: s2OptBytes.length,
                  stage3Bytes: s3OptBytes.length,
                  fixpoint: Buffer.from(s2OptBytes).equals(Buffer.from(s3OptBytes)),
                }
              }
            } else {
              emitFoOptBytes = s1OptBytes
              emitFoOptTconstsTernary = s1OptTconsts.map(h => boot.dumpTernary(h))
            }
          }
        }
      }

      return {
        mode: "emit_fo_mod",
        emitFoBytes,
        emitFoTconstsTernary,
        emitFoOptBytes,
        emitFoOptTconstsTernary,
        selfOptReport,
        bootstrapMs: performance.now() - t0,
      }
    }

    // Fallback: two-pass Stage-1 (`x86_compile_fo_mod` + `x86_emit`)
    const boot2 = wasmEvalBackend.createSession()
    try {
      const { compiled: emitC } = autoCompileDispFiles(boot2, [emitPath], {
        raw: true,
        filterNames: new Set(["x86_emit"]),
      })
      const { compiled: compC } = autoCompileDispFiles(boot2, [foX86Path], {
        raw: true,
        filterNames: new Set(["x86_compile_fo_mod"]),
      })
      const emitDef = emitC[0]
      const compDef = compC[0]
      if (!emitDef || !compDef) throw new Error("failed to extract FO_IR for x86_emit / x86_compile_fo_mod")

      const { modHandle: emitModH } = encodeFoModuleToDisp(boot2, emitDef.foModule)
      const emitPair = boot2.classify!(boot2.apply(compDef.handle, emitModH))
      if (emitPair.tag !== "fork") throw new Error("Stage-0 x86_compile_fo_mod(emit) failed")
      const emitTconsts = decodeHandleList(boot2, emitPair.right)
      const emitBytes = boot2.x86DecodeDispBytes!(boot2.apply(emitDef.handle, emitPair.left))

      const { modHandle: compModH } = encodeFoModuleToDisp(boot2, compDef.foModule)
      const compPair = boot2.classify!(boot2.apply(compDef.handle, compModH))
      if (compPair.tag !== "fork") throw new Error("Stage-0 x86_compile_fo_mod(comp) failed")
      const compTconsts = decodeHandleList(boot2, compPair.right)
      const compEmit = boot2.x86ExecTreeBytes!(emitBytes, emitTconsts, [compPair.left])
      if (compEmit.status !== 0) throw new Error(`Stage-1 x86_emit(comp) trapped status=${compEmit.status}`)
      const compBytes = boot2.x86DecodeDispBytes!(compEmit.valueHandle)

      return {
        mode: "two_pass",
        compBytes,
        compTconstsTernary: compTconsts.map(h => boot2.dumpTernary(h)),
        emitBytes,
        emitTconstsTernary: emitTconsts.map(h => boot2.dumpTernary(h)),
        bootstrapMs: performance.now() - t0,
      }
    } finally {
      boot2.dispose()
    }
  } finally {
    boot.dispose()
  }
}

/// Lazily bootstrap Stage-1 native x86-64 for `x86_emit_fo_mod_opt` using Stage-1 `x86_emit_fo_mod`
/// (and immediately self-optimize it once into Stage-2 optimized machine code!).
function ensureStage1EmitFoOpt(repoRoot: string, cached: CachedBootstrap): { bytes: Uint8Array; tconstsTernary: string[] } | null {
  if (cached.emitFoOptBytes && cached.emitFoOptTconstsTernary) {
    return { bytes: cached.emitFoOptBytes, tconstsTernary: cached.emitFoOptTconstsTernary }
  }
  if (!cached.emitFoBytes || !cached.emitFoTconstsTernary) return null
  const boot = wasmEvalBackend.createSession()
  try {
    const foX86Path = join(repoRoot, "lib", "x86", "fo_x86.disp")
    const { compiled } = autoCompileDispFiles(boot, [foX86Path], {
      raw: true,
      filterNames: new Set(["x86_emit_fo_mod_opt"]),
    })
    const optDef = compiled.find(c => c.name === "x86_emit_fo_mod_opt")
    if (!optDef) return null
    const { modHandle } = encodeFoModuleToDisp(boot, optDef.foModule)
    const s1Tconsts = cached.emitFoTconstsTernary.map(t => boot.loadTernary(t))
    // Stage-1: compile `x86_emit_fo_mod_opt` via Stage-1 `x86_emit_fo_mod`
    const r1 = boot.x86ExecTreeBytes!(cached.emitFoBytes, s1Tconsts, [modHandle])
    if (r1.status !== 0) return null
    const p1 = boot.classify!(r1.valueHandle)
    if (p1.tag !== "fork") return null
    const s1OptBytes = boot.x86DecodeDispBytes!(p1.left)
    const s1OptTconsts = decodeHandleList(boot, p1.right)
    // Stage-2: self-compile `x86_emit_fo_mod_opt` with ITSELF so the cached compiler is itself x86_opt_pseudo-optimized!
    const r2 = boot.x86ExecTreeBytes!(s1OptBytes, s1OptTconsts, [modHandle])
    if (r2.status !== 0) {
      cached.emitFoOptBytes = s1OptBytes
      cached.emitFoOptTconstsTernary = s1OptTconsts.map(h => boot.dumpTernary(h))
      return { bytes: cached.emitFoOptBytes, tconstsTernary: cached.emitFoOptTconstsTernary }
    }
    const p2 = boot.classify!(r2.valueHandle)
    if (p2.tag !== "fork") {
      cached.emitFoOptBytes = s1OptBytes
      cached.emitFoOptTconstsTernary = s1OptTconsts.map(h => boot.dumpTernary(h))
      return { bytes: cached.emitFoOptBytes, tconstsTernary: cached.emitFoOptTconstsTernary }
    }
    cached.emitFoOptBytes = boot.x86DecodeDispBytes!(p2.left)
    cached.emitFoOptTconstsTernary = decodeHandleList(boot, p2.right).map(h => boot.dumpTernary(h))
    if (x86DiskCacheEnabled()) saveStage1BootstrapToDisk(repoRoot, cached)
    return { bytes: cached.emitFoOptBytes, tconstsTernary: cached.emitFoOptTconstsTernary }
  } finally {
    boot.dispose()
  }
}

/// Lazily bootstrap Stage-2 native x86-64 for `x86_emit_fo_mod_memo` (`CallMemo` DP instrumentation)
/// using Stage-2 `x86_emit_fo_mod_opt` and persist it into the bootstrap disk cache.
function ensureStage1EmitFoMemo(repoRoot: string, cached: CachedBootstrap): { bytes: Uint8Array; tconstsTernary: string[] } | null {
  if (cached.emitFoMemoBytes && cached.emitFoMemoTconstsTernary) {
    return { bytes: cached.emitFoMemoBytes, tconstsTernary: cached.emitFoMemoTconstsTernary }
  }
  const emitter = ensureStage1EmitFoOpt(repoRoot, cached)
    ?? (cached.emitFoBytes && cached.emitFoTconstsTernary
      ? { bytes: cached.emitFoBytes, tconstsTernary: cached.emitFoTconstsTernary }
      : null)
  if (!emitter) return null
  const boot = wasmEvalBackend.createSession()
  try {
    const foX86Path = join(repoRoot, "lib", "x86", "fo_x86.disp")
    const { compiled } = autoCompileDispFiles(boot, [foX86Path], {
      raw: true,
      filterNames: new Set(["x86_emit_fo_mod_memo"]),
    })
    const memoDef = compiled.find(c => c.name === "x86_emit_fo_mod_memo")
    if (!memoDef) return null
    const { modHandle } = encodeFoModuleToDisp(boot, memoDef.foModule)
    const eTconsts = emitter.tconstsTernary.map(t => boot.loadTernary(t))
    const r = boot.x86ExecTreeBytes!(emitter.bytes, eTconsts, [modHandle])
    if (r.status !== 0) return null
    const p = boot.classify!(r.valueHandle)
    if (p.tag !== "fork") return null
    cached.emitFoMemoBytes = boot.x86DecodeDispBytes!(p.left)
    cached.emitFoMemoTconstsTernary = decodeHandleList(boot, p.right).map(h => boot.dumpTernary(h))
    if (x86DiskCacheEnabled()) saveStage1BootstrapToDisk(repoRoot, cached)
    return { bytes: cached.emitFoMemoBytes, tconstsTernary: cached.emitFoMemoTconstsTernary }
  } finally {
    boot.dispose()
  }
}

/// Lazily bootstrap Stage-1 native x86-64 for `lib/flywheel/core_extract.disp:core_extract_from_art_arity`
/// so pure-Disp multi-file `CoreExpr -> FO_IR` extraction runs natively on silicon!
function ensureStage1CoreExtract(
  repoRoot: string,
  cached: CachedBootstrap,
  forceCold = false,
): { bytes: Uint8Array; tconstsTernary: string[] } | null {
  if (!forceCold && cached.coreExtractBytes && cached.coreExtractTconstsTernary) {
    return { bytes: cached.coreExtractBytes, tconstsTernary: cached.coreExtractTconstsTernary }
  }
  if (!forceCold && x86DiskCacheEnabled()) {
    const diskHit = loadCoreExtractFromDisk(repoRoot)
    if (diskHit) {
      cached.coreExtractBytes = diskHit.bytes
      cached.coreExtractTconstsTernary = diskHit.tconstsTernary
      return diskHit
    }
  }
  const emitter = ensureStage1EmitFoOpt(repoRoot, cached)
    ?? (cached.emitFoBytes && cached.emitFoTconstsTernary
      ? { bytes: cached.emitFoBytes, tconstsTernary: cached.emitFoTconstsTernary }
      : null)
  if (!emitter) return null
  const boot = wasmEvalBackend.createSession()
  try {
    const extPath = join(repoRoot, "lib", "flywheel", "core_extract.disp")
    const { compiled } = autoCompileDispFiles(boot, [extPath], {
      raw: true,
      filterNames: new Set(["core_extract_from_art_arity"]),
    })
    const extDef = compiled.find(c => c.name === "core_extract_from_art_arity")
    if (!extDef) return null
    const { modHandle } = encodeFoModuleToDisp(boot, extDef.foModule)
    const eTconsts = emitter.tconstsTernary.map(t => boot.loadTernary(t))
    const r = boot.x86ExecTreeBytes!(emitter.bytes, eTconsts, [modHandle])
    if (r.status !== 0) return null
    const p = boot.classify!(r.valueHandle)
    if (p.tag !== "fork") return null
    cached.coreExtractBytes = boot.x86DecodeDispBytes!(p.left)
    cached.coreExtractTconstsTernary = decodeHandleList(boot, p.right).map(h => boot.dumpTernary(h))
    if (x86DiskCacheEnabled()) {
      saveCoreExtractToDisk(repoRoot, cached.coreExtractBytes, cached.coreExtractTconstsTernary)
    }
    return { bytes: cached.coreExtractBytes, tconstsTernary: cached.coreExtractTconstsTernary }
  } finally {
    boot.dispose()
  }
}

export interface X86CompiledArtifact {
  bytes: Uint8Array
  tconsts: number[]
  viewCode: X86ViewCode
  compileMs: number
  bootstrapped: boolean
  optimized: boolean
  memo?: boolean
}

export interface X86StaticJitView {
  name: string
  fnHandle: number
  arity: number
  tconsts: number[]
  bytes: Uint8Array
}

export interface X86NativeCompiler {
  readonly bootstrapped: boolean
  readonly bootstrapMode: "emit_fo_mod" | "two_pass" | "interpreted"
  readonly bootstrapMs: number
  readonly stage1Bytes?: Uint8Array
  readonly selfOptReport?: {
    rawBytes: number
    stage2Bytes: number
    stage3Bytes: number
    fixpoint: boolean
  }
  readonly repoRoot: string
  compileFoModHandle(
    targetSession: WasmEvalSession,
    foModHandle: number,
    opts?: { optimize?: boolean; memo?: boolean; memWords?: number; tactic?: string; cpuId?: string },
  ): X86CompiledArtifact
  compileFoModule(
    targetSession: WasmEvalSession,
    foMod: FoModule,
    opts?: { optimize?: boolean; memo?: boolean; tactic?: string; cpuId?: string },
  ): X86CompiledArtifact
  /// Run pure-Disp `lib/flywheel/core_extract.disp:core_extract_from_art_arity(art, fnName, optArity)` natively on x86-64.
  extractFromModArt(
    targetSession: WasmEvalSession,
    modArtHandle: number,
    fnName: string,
    arity?: number,
  ): { ok: true; rawFoModH: number; optFoModH: number; provenanceH: number; extractMs: number } | { ok: false; error: string }
  /// Bind bootstrapped native x86-64 `x86_emit_fo_mod`, `x86_emit_fo_mod_opt`, & `x86_emit_fo_mod_memo`
  /// directly as callable Disp handles in `targetSession` so pure-Disp drivers invoke them natively.
  bindEmitHandles(
    targetSession: WasmEvalSession,
  ): {
    emitFoModFn: number
    emitFoModOptFn: number
    emitFoModMemoFn?: number
    keepHandles: number[]
    jitViews: X86StaticJitView[]
  } | null
  dispose(): void
}

/// Create a reusable native x86-64 compiler backed by Disp's `lib/x86/fo_x86.disp` and
/// `lib/flywheel/core_extract.disp`. When `bootstrap` is true (default) and the host supports
/// native x86-64 execution, Stage-1 machine code is bootstrapped once per process and executed
/// directly in `targetSession` with zero Cranelift/Wasm involvement.
export function createX86Compiler(opts: {
  bootstrap?: boolean
  repoRoot?: string
  forceCold?: boolean
} = {}): X86NativeCompiler {
  const repoRoot = resolve(opts.repoRoot ?? DEFAULT_ROOT)
  const wantBootstrap = opts.bootstrap ?? true

  let cached: CachedBootstrap | null = null
  let forceColdCoreExtract = Boolean(opts.forceCold)
  if (wantBootstrap) {
    const probe = wasmEvalBackend.createSession()
    const supported = Boolean(probe.x86Supported?.())
    probe.dispose()
    if (supported) {
      if (!opts.forceCold && BOOTSTRAP_CACHE.has(repoRoot)) {
        cached = BOOTSTRAP_CACHE.get(repoRoot)!
      } else if (!opts.forceCold && x86DiskCacheEnabled()) {
        const diskHit = loadStage1BootstrapFromDisk(repoRoot)
        if (diskHit) {
          cached = diskHit
          BOOTSTRAP_CACHE.set(repoRoot, cached)
        } else {
          cached = buildStage1Bootstrap(repoRoot)
          BOOTSTRAP_CACHE.set(repoRoot, cached)
          saveStage1BootstrapToDisk(repoRoot, cached)
        }
      } else {
        cached = buildStage1Bootstrap(repoRoot)
        BOOTSTRAP_CACHE.set(repoRoot, cached)
        if (x86DiskCacheEnabled()) saveStage1BootstrapToDisk(repoRoot, cached)
      }
    }
  }

  // Lazy isolated interpreter session used only when `bootstrap: false` or non-x86 host
  let interpSession: WasmEvalSession | null = null
  let interpEmitFoFn: number | null = null
  let interpEmitFoOptFn: number | null = null
  let interpEmitFoMemoFn: number | null = null
  let interpCompFn: number | null = null
  let interpEmitFn: number | null = null
  let interpCoreExtractFn: number | null = null

  const ensureInterp = () => {
    if (interpSession) return
    interpSession = wasmEvalBackend.createSession()
    const foX86Path = join(repoRoot, "lib", "x86", "fo_x86.disp")
    const emitPath = join(repoRoot, "lib", "x86", "emit.disp")
    const items = parseProgram(
      [
        `open use raw "${emitPath}"`,
        `open use raw "${foX86Path}"`,
        `_emit_fo := x86_emit_fo_mod`,
        `_emit_fo_opt := x86_emit_fo_mod_opt`,
        `_emit_fo_memo := x86_emit_fo_mod_memo`,
        `_comp := x86_compile_fo_mod`,
        `_emit := x86_emit`,
      ].join("\n") + "\n",
      join(repoRoot, "_x86_interp_compiler.disp"),
      { session: interpSession as unknown as Session<Tree> },
    ) as unknown as Array<{ kind: string; name: string; tree: number }>
    interpEmitFoFn = items.find(i => i.kind === "Def" && i.name === "_emit_fo")?.tree ?? null
    interpEmitFoOptFn = items.find(i => i.kind === "Def" && i.name === "_emit_fo_opt")?.tree ?? null
    interpEmitFoMemoFn = items.find(i => i.kind === "Def" && i.name === "_emit_fo_memo")?.tree ?? null
    interpCompFn = items.find(i => i.kind === "Def" && i.name === "_comp")?.tree ?? null
    interpEmitFn = items.find(i => i.kind === "Def" && i.name === "_emit")?.tree ?? null
  }

  const ensureInterpCoreExtract = () => {
    ensureInterp()
    if (interpCoreExtractFn !== null) return
    const extPath = join(repoRoot, "lib", "flywheel", "core_extract.disp")
    const items = parseProgram(
      `open use raw "${extPath}"\n_core_ext := core_extract_from_art_arity\n`,
      join(repoRoot, "_x86_interp_core_ext.disp"),
      { session: interpSession as unknown as Session<Tree> },
    ) as unknown as Array<{ kind: string; name: string; tree: number }>
    interpCoreExtractFn = items.find(i => i.kind === "Def" && i.name === "_core_ext")?.tree ?? null
  }

  const compileFoModHandle = (
    targetSession: WasmEvalSession,
    modHandle: number,
    compOpts: { optimize?: boolean; memo?: boolean; memWords?: number; tactic?: string; cpuId?: string } = {},
  ): X86CompiledArtifact => {
    const t0 = performance.now()
    const wantMemo = Boolean(compOpts.memo)
    const wantOpt = Boolean(compOpts.optimize) || wantMemo
    const cpuId = compOpts.cpuId ?? targetSession.x86CpuInfo?.()?.cpuId
    const effMemWords = compOpts.memWords !== undefined
      ? compOpts.memWords
      : (foModUsesLinearMem(targetSession, modHandle) ? 256 : 0)

    if (cached && targetSession.x86Supported?.()) {
      if (wantMemo) {
        const memoBin = ensureStage1EmitFoMemo(repoRoot, cached)
        if (memoBin) {
          const s1Tconsts = hydrateTconstsCached(targetSession, `emit_fo_memo:${repoRoot}`, memoBin.tconstsTernary)
          const res = targetSession.x86ExecTreeBytes!(memoBin.bytes, s1Tconsts, [modHandle])
          if (res.status !== 0) {
            throw new Error(`native Stage-2 x86_emit_fo_mod_memo trapped (status=${res.status})`)
          }
          const pc = targetSession.classify!(res.valueHandle)
          if (pc.tag !== "fork") {
            throw new Error("native Stage-2 x86_emit_fo_mod_memo did not return (bytes, tconsts)")
          }
          const bytes = targetSession.x86DecodeDispBytes!(pc.left)
          const tconsts = decodeHandleList(targetSession, pc.right)
          const viewCode = encodeX86ViewCode(targetSession, bytes, tconsts, {
            kind: "x86-64-tree",
            memWords: effMemWords,
            tactic: compOpts.tactic ?? "fo_x86:emit_fo_mod_memo",
            cpuId,
          })
          return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: true, optimized: true, memo: true }
        }
      }
      if (wantOpt) {
        const optBin = ensureStage1EmitFoOpt(repoRoot, cached)
        if (optBin) {
          const s1Tconsts = hydrateTconstsCached(targetSession, `emit_fo_opt:${repoRoot}`, optBin.tconstsTernary)
          const res = targetSession.x86ExecTreeBytes!(optBin.bytes, s1Tconsts, [modHandle])
          if (res.status !== 0) {
            throw new Error(`native Stage-2 x86_emit_fo_mod_opt trapped (status=${res.status})`)
          }
          const pc = targetSession.classify!(res.valueHandle)
          if (pc.tag !== "fork") {
            throw new Error("native Stage-2 x86_emit_fo_mod_opt did not return (bytes, tconsts)")
          }
          const bytes = targetSession.x86DecodeDispBytes!(pc.left)
          const tconsts = decodeHandleList(targetSession, pc.right)
          const viewCode = encodeX86ViewCode(targetSession, bytes, tconsts, {
            kind: "x86-64-tree",
            memWords: effMemWords,
            tactic: compOpts.tactic ?? "fo_x86:emit_fo_mod_opt",
            cpuId,
          })
          return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: true, optimized: true }
        }
      }

      if (cached.mode === "emit_fo_mod" && cached.emitFoBytes && cached.emitFoTconstsTernary) {
        const s1Tconsts = hydrateTconstsCached(targetSession, `emit_fo:${repoRoot}`, cached.emitFoTconstsTernary)
        const res = targetSession.x86ExecTreeBytes!(cached.emitFoBytes, s1Tconsts, [modHandle])
        if (res.status !== 0) {
          throw new Error(`native Stage-1 x86_emit_fo_mod trapped (status=${res.status})`)
        }
        const pc = targetSession.classify!(res.valueHandle)
        if (pc.tag !== "fork") {
          throw new Error("native Stage-1 x86_emit_fo_mod did not return (bytes, tconsts)")
        }
        const bytes = targetSession.x86DecodeDispBytes!(pc.left)
        const tconsts = decodeHandleList(targetSession, pc.right)
        const viewCode = encodeX86ViewCode(targetSession, bytes, tconsts, {
          kind: "x86-64-tree",
          memWords: effMemWords,
          tactic: compOpts.tactic ?? "fo_x86:emit_fo_mod",
          cpuId,
        })
        return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: true, optimized: false }
      }

      if (cached.compBytes && cached.compTconstsTernary && cached.emitBytes && cached.emitTconstsTernary) {
        const cTconsts = hydrateTconstsCached(targetSession, `comp:${repoRoot}`, cached.compTconstsTernary)
        const eTconsts = hydrateTconstsCached(targetSession, `emit:${repoRoot}`, cached.emitTconstsTernary)
        const cr = targetSession.x86ExecTreeBytes!(cached.compBytes, cTconsts, [modHandle])
        if (cr.status !== 0) throw new Error(`native Stage-1 x86_compile_fo_mod trapped (status=${cr.status})`)
        const pc = targetSession.classify!(cr.valueHandle)
        if (pc.tag !== "fork") throw new Error("native Stage-1 x86_compile_fo_mod did not return pair")
        const er = targetSession.x86ExecTreeBytes!(cached.emitBytes, eTconsts, [pc.left])
        if (er.status !== 0) throw new Error(`native Stage-1 x86_emit trapped (status=${er.status})`)
        const bytes = targetSession.x86DecodeDispBytes!(er.valueHandle)
        const tconsts = decodeHandleList(targetSession, pc.right)
        const viewCode = encodeX86ViewCode(targetSession, bytes, tconsts, {
          kind: "x86-64-tree",
          memWords: effMemWords,
          tactic: compOpts.tactic ?? "fo_x86:two_pass",
          cpuId,
        })
        return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: true, optimized: false }
      }
    }

    // Interpreted Disp fallback (non-x86 host or `bootstrap: false`)
    ensureInterp()
    const s = interpSession!
    const modHInterp = s.loadTernary(targetSession.dumpTernary(modHandle))
    let bytes: Uint8Array
    let tconstsInterp: number[]
    let didOpt = false
    let didMemo = false
    if (wantMemo && interpEmitFoMemoFn !== null) {
      const pairH = s.apply(interpEmitFoMemoFn, modHInterp)
      const pc = s.classify!(pairH)
      if (pc.tag !== "fork") throw new Error("interpreted x86_emit_fo_mod_memo did not return pair")
      bytes = s.x86DecodeDispBytes!(pc.left)
      tconstsInterp = decodeHandleList(s, pc.right)
      didOpt = true
      didMemo = true
    } else if (wantOpt && interpEmitFoOptFn !== null) {
      const pairH = s.apply(interpEmitFoOptFn, modHInterp)
      const pc = s.classify!(pairH)
      if (pc.tag !== "fork") throw new Error("interpreted x86_emit_fo_mod_opt did not return pair")
      bytes = s.x86DecodeDispBytes!(pc.left)
      tconstsInterp = decodeHandleList(s, pc.right)
      didOpt = true
    } else if (interpEmitFoFn !== null) {
      const pairH = s.apply(interpEmitFoFn, modHInterp)
      const pc = s.classify!(pairH)
      if (pc.tag !== "fork") throw new Error("interpreted x86_emit_fo_mod did not return pair")
      bytes = s.x86DecodeDispBytes!(pc.left)
      tconstsInterp = decodeHandleList(s, pc.right)
    } else {
      const pairH = s.apply(interpCompFn!, modHInterp)
      const pc = s.classify!(pairH)
      if (pc.tag !== "fork") throw new Error("interpreted x86_compile_fo_mod did not return pair")
      bytes = s.x86DecodeDispBytes!(s.apply(interpEmitFn!, pc.left))
      tconstsInterp = decodeHandleList(s, pc.right)
    }
    const tconsts = tconstsInterp.map(h => targetSession.loadTernary(s.dumpTernary(h)))
    const viewCode = encodeX86ViewCode(targetSession, bytes, tconsts, {
      kind: "x86-64-tree",
      memWords: effMemWords,
      tactic: compOpts.tactic ?? (didMemo ? "fo_x86:emit_fo_mod_memo:interp" : didOpt ? "fo_x86:emit_fo_mod_opt:interp" : "fo_x86:interpreted"),
      cpuId,
    })
    return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: false, optimized: didOpt, ...(didMemo ? { memo: true } : {}) }
  }

  return {
    bootstrapped: cached !== null,
    bootstrapMode: cached ? cached.mode : "interpreted",
    bootstrapMs: cached?.bootstrapMs ?? 0,
    stage1Bytes: cached?.emitFoBytes ?? cached?.compBytes,
    selfOptReport: cached?.selfOptReport,
    repoRoot,

    compileFoModHandle,

    compileFoModule(targetSession, foMod, compOpts = {}): X86CompiledArtifact {
      const { modHandle } = encodeFoModuleToDisp(targetSession, foMod)
      return compileFoModHandle(targetSession, modHandle, {
        optimize: compOpts.optimize,
        memo: compOpts.memo,
        memWords: foMod.memWords,
        tactic: compOpts.tactic,
        cpuId: compOpts.cpuId,
      })
    },

    extractFromModArt(targetSession, modArtHandle, fnName, arity) {
      const t0 = performance.now()
      const encodeOptArity = (s: WasmEvalSession, ar?: number): number => {
        if (ar === undefined) {
          return s.fork(encodeStr(s as unknown as Session<Tree>, "None") as unknown as number, s.leaf())
        }
        let n = s.leaf()
        for (let i = 0; i < ar; i++) n = s.fork(s.leaf(), n)
        return s.fork(encodeStr(s as unknown as Session<Tree>, "Some") as unknown as number, n)
      }
      const fnNameH = encodeStr(targetSession as unknown as Session<Tree>, fnName) as unknown as number
      const optArityH = encodeOptArity(targetSession, arity)
      let resH: number
      if (cached && targetSession.x86Supported?.()) {
        const extBin = ensureStage1CoreExtract(repoRoot, cached, forceColdCoreExtract)
        forceColdCoreExtract = false
        if (extBin) {
          const tconsts = hydrateTconstsCached(targetSession, `core_ext:${repoRoot}`, extBin.tconstsTernary)
          const exec = targetSession.x86ExecTreeBytes!(extBin.bytes, tconsts, [modArtHandle, fnNameH, optArityH])
          if (exec.status !== 0) {
            return { ok: false, error: `native core_extract_from_art_arity trapped (status=${exec.status})` }
          }
          resH = exec.valueHandle
        } else {
          ensureInterpCoreExtract()
          const s = interpSession!
          const artI = s.loadTernary(targetSession.dumpTernary(modArtHandle))
          const nmI = encodeStr(s as unknown as Session<Tree>, fnName) as unknown as number
          const arI = encodeOptArity(s, arity)
          const outI = s.apply(s.apply(s.apply(interpCoreExtractFn!, artI), nmI), arI)
          resH = targetSession.loadTernary(s.dumpTernary(outI))
        }
      } else {
        ensureInterpCoreExtract()
        const s = interpSession!
        const artI = s.loadTernary(targetSession.dumpTernary(modArtHandle))
        const nmI = encodeStr(s as unknown as Session<Tree>, fnName) as unknown as number
        const arI = encodeOptArity(s, arity)
        const outI = s.apply(s.apply(s.apply(interpCoreExtractFn!, artI), nmI), arI)
        resH = targetSession.loadTernary(s.dumpTernary(outI))
      }

      const top = targetSession.classify!(resH)
      if (top.tag !== "fork") return { ok: false, error: "core_extract_from_art did not return Ok/Err pair" }
      const tag = decodeDispString(targetSession, top.left)
      if (tag !== "Ok") {
        return { ok: false, error: decodeDispString(targetSession, top.right) }
      }
      const p1 = targetSession.classify!(top.right)
      if (p1.tag !== "fork") return { ok: false, error: "malformed Ok payload from core_extract_from_art" }
      const p2 = targetSession.classify!(p1.right)
      if (p2.tag !== "fork") return { ok: false, error: "malformed (optFoMod, prov) payload" }
      return {
        ok: true,
        rawFoModH: p1.left,
        optFoModH: p2.left,
        provenanceH: p2.right,
        extractMs: performance.now() - t0,
      }
    },

    bindEmitHandles(targetSession) {
      if (!cached || !targetSession.x86Supported?.() || !targetSession.registerX86Morphism) return null
      if (cached.mode !== "emit_fo_mod" || !cached.emitFoBytes || !cached.emitFoTconstsTernary) return null
      const optBin = ensureStage1EmitFoOpt(repoRoot, cached)
      if (!optBin) return null
      const rawTconsts = hydrateTconstsCached(targetSession, `emit_fo:${repoRoot}`, cached.emitFoTconstsTernary)
      const optTconsts = hydrateTconstsCached(targetSession, `emit_fo_opt:${repoRoot}`, optBin.tconstsTernary)
      const tag = targetSession.stem(targetSession.leaf())
      const emitFoModFn = targetSession.fork(
        tag,
        encodeStr(targetSession as unknown as Session<Tree>, "__native_x86_emit_fo_mod") as unknown as number,
      )
      const emitFoModOptFn = targetSession.fork(
        tag,
        encodeStr(targetSession as unknown as Session<Tree>, "__native_x86_emit_fo_mod_opt") as unknown as number,
      )
      const ok1 = targetSession.registerX86Morphism(emitFoModFn, cached.emitFoBytes, rawTconsts, 1, {
        isTree: true,
        certKind: "kernel-certified",
      })
      const ok2 = targetSession.registerX86Morphism(emitFoModOptFn, optBin.bytes, optTconsts, 1, {
        isTree: true,
        certKind: "kernel-certified",
      })
      if (!ok1 || !ok2) return null
      const keepHandles = [emitFoModFn, emitFoModOptFn, ...rawTconsts, ...optTconsts]
      const jitViews: X86StaticJitView[] = [
        { name: "x86_emit_fo_mod", fnHandle: emitFoModFn, arity: 1, tconsts: rawTconsts, bytes: cached.emitFoBytes },
        { name: "x86_emit_fo_mod_opt", fnHandle: emitFoModOptFn, arity: 1, tconsts: optTconsts, bytes: optBin.bytes },
      ]
      let emitFoModMemoFn: number | undefined
      const memoBin = ensureStage1EmitFoMemo(repoRoot, cached)
      if (memoBin) {
        const memoTconsts = hydrateTconstsCached(targetSession, `emit_fo_memo:${repoRoot}`, memoBin.tconstsTernary)
        const candMemoFn = targetSession.fork(
          tag,
          encodeStr(targetSession as unknown as Session<Tree>, "__native_x86_emit_fo_mod_memo") as unknown as number,
        )
        if (targetSession.registerX86Morphism(candMemoFn, memoBin.bytes, memoTconsts, 1, {
          isTree: true,
          certKind: "kernel-certified",
        })) {
          emitFoModMemoFn = candMemoFn
          keepHandles.push(candMemoFn, ...memoTconsts)
          jitViews.push({
            name: "x86_emit_fo_mod_memo",
            fnHandle: candMemoFn,
            arity: 1,
            tconsts: memoTconsts,
            bytes: memoBin.bytes,
          })
        }
      }
      return {
        emitFoModFn,
        emitFoModOptFn,
        ...(emitFoModMemoFn !== undefined ? { emitFoModMemoFn } : {}),
        keepHandles,
        jitViews,
      }
    },

    dispose() {
      interpSession?.dispose()
      interpSession = null
    },
  }
}

function foModUsesLinearMem(session: WasmEvalSession, foModH: number): boolean {
  const seen = new Set<number>()
  const stack: number[] = [foModH]
  const memLoadH = encodeStr(session as unknown as Session<Tree>, "MemLoad") as unknown as number
  const memStoreH = encodeStr(session as unknown as Session<Tree>, "MemStore") as unknown as number
  const constH = encodeStr(session as unknown as Session<Tree>, "Const") as unknown as number
  while (stack.length > 0) {
    const h = stack.pop()!
    if (seen.has(h)) continue
    seen.add(h)
    const c = session.classify!(h)
    if (c.tag === "fork") {
      if (c.left === memLoadH || c.left === memStoreH) return true
      if (c.left === constH) continue
      stack.push(c.left, c.right)
    } else if (c.tag === "stem") {
      stack.push(c.child)
    }
  }
  return false
}

// ---- CompCert-Style Zero-Trust Structural Certification for `FO_IR -> x86-64` ----

export interface X86CertHarness {
  verifyCoreModFn: number
  verifyOptModFn: number
  cirCoreToTreeFn: number
  proposeFoCandsFn: number
  simFoModX4Fn: number
  defaultCpuModelH: number
  verifyX86OptEmitFn: number
  verifyX86OptEmitMemoFn: number
  verifyX86LowerModFn: number
  verifyX86PseudoOptFn: number
  optFoModPseudosFn: number
  assemblePseudosFn: number
  optFoModPseudosMemoFn: number
  verifyX86LowerModMemoFn: number
  lowerLinmemModFn: number
  acceleratedTools: string[]
  jitViews: X86StaticJitView[]
}

function encodeHandleList(session: WasmEvalSession, hs: readonly number[]): number {
  let acc = session.leaf()
  for (let i = hs.length - 1; i >= 0; i--) acc = session.fork(hs[i]!, acc)
  return acc
}

function packHandlesToDag(session: WasmEvalSession, hs: readonly number[]): TreeConstPayload {
  return dumpTreeDag(session, encodeHandleList(session, hs), 0)
}

function unpackHandlesFromDag(session: WasmEvalSession, dag: TreeConstPayload, expectedLen: number): number[] | null {
  try {
    const listH = loadTreeDag(session, dag, session.leaf())
    const hs = decodeHandleList(session, listH)
    return hs.length === expectedLen ? hs : null
  } catch {
    return null
  }
}

function serializeX86CompiledViews(
  session: WasmEvalSession,
  defs: readonly X86CompiledDef[],
): SerializedX86View[] {
  return defs.map(fn => ({
    name: fn.name,
    specDag: dumpTreeDag(session, fn.handle, 0),
    bytesB64: fn.viewCode.bytesB64,
    ...(fn.tconsts.length > 0 ? { tconstsDag: packHandlesToDag(session, fn.tconsts) } : {}),
    arity: fn.arity,
    ...(fn.viewCode.memWords ? { memWords: fn.viewCode.memWords } : {}),
  }))
}

function registerSerializedX86Views(
  session: WasmEvalSession,
  views: readonly SerializedX86View[],
  outViews?: X86StaticJitView[],
): string[] {
  if (session.strictKernel || !session.registerX86Morphism || !session.x86Supported?.()) return []
  const registered: string[] = []
  for (const v of views) {
    try {
      const bytes = decodeBase64NonEmpty(v.bytesB64)
      if (!bytes) continue
      const specH = loadTreeDag(session, v.specDag, session.leaf())
      const tconsts = v.tconstsDag
        ? decodeHandleList(session, loadTreeDag(session, v.tconstsDag, session.leaf()))
        : []
      const ok = session.registerX86Morphism(specH, bytes, tconsts, v.arity, {
        isTree: true,
        memWords: v.memWords ?? 0,
        certKind: "bounded-exhaustive",
      })
      if (ok) {
        registered.push(`${v.name}@x86`)
        outViews?.push({ name: v.name, fnHandle: specH, arity: v.arity, tconsts, bytes })
      }
    } catch {
      // Skip malformed cached view cleanly
    }
  }
  return registered
}

/// Load the kernel-checked structural verifiers (`Fo.verify_core_mod`, `Fo.verify_opt_mod`),
/// pure-Disp `cir_core_to_tree`, `fw_propose_fo_candidates`, and calibrated OOO simulator
/// `x86_sim_fo_mod_x4` into `session` (cached per process and on disk under
/// `.disp-cache/x86-bootstrap/cert-harness-<sha>.json`, with compiled `@x86` tool views
/// registered on non-`strictKernel` sessions unless `opts.forceCold`, `opts.verifyReplay`,
/// `DISP_VERIFY_REPLAY=1`, or `DISP_X86_CACHE=0`).
export function loadX86CertHarness(
  session: WasmEvalSession,
  repoRoot: string = DEFAULT_ROOT,
  opts: { forceCold?: boolean; verifyReplay?: boolean; accelerateTools?: boolean } = {},
): X86CertHarness {
  const key = resolve(repoRoot)
  const replay = Boolean(opts.verifyReplay) || process.env.DISP_VERIFY_REPLAY === "1"
  const allowMemRead = !opts.forceCold && !replay
  const allowDiskRead = !opts.forceCold && !replay && x86DiskCacheEnabled()
  const allowDiskWrite = !replay && x86DiskCacheEnabled()
  const wantAccel = opts.accelerateTools !== false && !replay && !session.strictKernel && Boolean(session.x86Supported?.())

  const hydrateFromCached = (cached: CachedCertHarness): X86CertHarness | null => {
    const hs = unpackHandlesFromDag(session, cached.bundleDag, 15)
    if (!hs) return null
    const jitViews: X86StaticJitView[] = []
    const acceleratedTools = wantAccel ? registerSerializedX86Views(session, cached.views, jitViews) : []
    return {
      verifyCoreModFn: hs[0]!,
      verifyOptModFn: hs[1]!,
      cirCoreToTreeFn: hs[2]!,
      proposeFoCandsFn: hs[3]!,
      simFoModX4Fn: hs[4]!,
      defaultCpuModelH: hs[5]!,
      verifyX86OptEmitFn: hs[6]!,
      verifyX86OptEmitMemoFn: hs[7]!,
      verifyX86LowerModFn: hs[8]!,
      verifyX86PseudoOptFn: hs[9]!,
      optFoModPseudosFn: hs[10]!,
      assemblePseudosFn: hs[11]!,
      optFoModPseudosMemoFn: hs[12]!,
      verifyX86LowerModMemoFn: hs[13]!,
      lowerLinmemModFn: hs[14]!,
      acceleratedTools,
      jitViews,
    }
  }

  if (allowMemRead) {
    const hit = CERT_HARNESS_CACHE.get(key)
    if (hit) {
      const h = hydrateFromCached(hit)
      if (h) return h
    }
  }

  const diskKey = (allowDiskRead || allowDiskWrite) ? getCertHarnessCacheKey(key) : ""
  const diskPath = diskKey ? join(x86CacheDir(key), `cert-harness-${diskKey}.json`) : ""

  if (allowDiskRead && diskPath) {
    const parsed = readX86DiskCacheJson<DiskCertHarnessCache>(diskPath)
    if (
      parsed
      && parsed.version === X86_CACHE_SCHEMA_VERSION
      && parsed.key === diskKey
      && parsed.bundleDag
      && Array.isArray(parsed.views)
    ) {
      const h = hydrateFromCached(parsed)
      if (h) {
        CERT_HARNESS_CACHE.set(key, { bundleDag: parsed.bundleDag, views: parsed.views })
        return h
      }
    }
  }

  const harnessGraphStore = !replay && x86DiskCacheEnabled()
    ? new GraphStore(join(key, ".disp-cache", "refinements"))
    : undefined
  const decls = parseProgram(
    [
      `open use "${join(key, "lib/wasm/fo_compiler.disp")}"`,
      `open use raw "${join(key, "lib/frontend/bracket.disp")}"`,
      `open use raw "${join(key, "lib/flywheel/tactics.disp")}"`,
      `open use raw "${join(key, "lib/x86/sim.disp")}"`,
      `open use raw "${join(key, "lib/x86/fo_x86.disp")}"`,
      `open use raw "${join(key, "lib/x86/verify.disp")}"`,
      `_verify_core_mod := Fo.verify_core_mod`,
      `_verify_opt_mod := Fo.verify_opt_mod`,
      `_cir_core_to_tree := cir_core_to_tree`,
      `_propose_fo_cands := fw_propose_fo_candidates`,
      `_sim_fo_mod_x4 := x86_sim_fo_mod_x4`,
      `_default_cpu_model := X86CpuModel.zen3_prior`,
      `_verify_x86_opt_emit := x86_verify_opt_emit`,
      `_verify_x86_opt_emit_memo := x86_verify_opt_emit_memo`,
      `_verify_x86_lower_mod := x86_verify_lower_mod`,
      `_verify_x86_pseudo_opt := x86_verify_pseudo_opt`,
      `_opt_fo_mod_pseudos := x86_opt_fo_mod_pseudos`,
      `_assemble_pseudos := x86_assemble_pseudos`,
      `_opt_fo_mod_pseudos_memo := x86_opt_fo_mod_pseudos_memo`,
      `_verify_x86_lower_mod_memo := x86_verify_lower_mod_memo`,
      `_lower_linmem_mod := fw_lower_linmem_mod`,
    ].join("\n") + "\n",
    join(key, "_x86_cert_harness.disp"),
    {
      session: session as unknown as Session<Tree>,
      verifyReplay: replay,
      ...(harnessGraphStore ? { graphStore: harnessGraphStore } : {}),
    },
  ) as unknown as Array<{ kind: string; name: string; tree: number }>
  const by = new Map(decls.filter(d => d.kind === "Def").map(d => [d.name, d.tree]))
  const handles = [
    by.get("_verify_core_mod")!,
    by.get("_verify_opt_mod")!,
    by.get("_cir_core_to_tree")!,
    by.get("_propose_fo_cands")!,
    by.get("_sim_fo_mod_x4")!,
    by.get("_default_cpu_model")!,
    by.get("_verify_x86_opt_emit")!,
    by.get("_verify_x86_opt_emit_memo")!,
    by.get("_verify_x86_lower_mod")!,
    by.get("_verify_x86_pseudo_opt")!,
    by.get("_opt_fo_mod_pseudos")!,
    by.get("_assemble_pseudos")!,
    by.get("_opt_fo_mod_pseudos_memo")!,
    by.get("_verify_x86_lower_mod_memo")!,
    by.get("_lower_linmem_mod")!,
  ]

  // Compile shared FO & x86 translation-validator core helpers to native `@x86` views in ONE batched
  // pass (with `GraphStore` so checked transitive imports hit cache, and compiling the shared
  // `x86_opt_fo_mod_pseudos_with` / `x86_verify_lower_mod_with` cores once instead of 4-6×).
  const views: SerializedX86View[] = []
  if (!replay && session.x86Supported?.()) {
    const scratch = wasmEvalBackend.createSession()
    const comp = createX86Compiler({ bootstrap: true, repoRoot: key })
    try {
      const built = compileDispFilesToX86Store(
        scratch,
        [
          join(key, "lib/x86/fo_x86.disp"),
          join(key, "lib/frontend/bracket.disp"),
          join(key, "lib/flywheel/tactics.disp"),
          join(key, "lib/x86/sim.disp"),
          join(key, "lib/x86/verify.disp"),
        ],
        {
          compiler: comp,
          graphStore: harnessGraphStore,
          raw: true,
          filterNames: new Set([
            "x86_opt_fo_mod_pseudos_core",
            "x86_assemble_pseudos_core",
            "cir_core_to_tree",
            "fw_propose_fo_candidates",
            "fw_lower_linmem_mod",
            "x86_sim_fo_mod_x4_core",
            "x86_verify_pseudo_opt_core",
            "x86_verify_lower_mod_core",
          ]),
          // `optimize: false` builds the 8 shared internal harness tools ~4x faster cold (~2% larger code,
          // identical semantics); user optimization targets still compile and race with `optimize: true`.
          optimize: false,
          register: false,
          repoRoot: key,
        },
      )
      views.push(...serializeX86CompiledViews(scratch, built.compiled))
    } catch {
      // Best-effort acceleration: harness still works via Disp evaluation if any tool fails to lift
    } finally {
      comp.dispose()
      scratch.dispose()
    }
  }

  const jitViews: X86StaticJitView[] = []
  const acceleratedTools = wantAccel ? registerSerializedX86Views(session, views, jitViews) : []
  const serialized: CachedCertHarness = {
    bundleDag: packHandlesToDag(session, handles),
    views,
  }
  if (!replay) {
    CERT_HARNESS_CACHE.set(key, serialized)
  }
  // Only persist AFTER `parseProgram` succeeded (verified by kernel).
  if (allowDiskWrite && diskPath) {
    const payload: DiskCertHarnessCache = {
      version: X86_CACHE_SCHEMA_VERSION,
      key: diskKey,
      ...serialized,
    }
    writeX86DiskCacheJson(diskPath, payload)
  }
  return {
    verifyCoreModFn: handles[0]!,
    verifyOptModFn: handles[1]!,
    cirCoreToTreeFn: handles[2]!,
    proposeFoCandsFn: handles[3]!,
    simFoModX4Fn: handles[4]!,
    defaultCpuModelH: handles[5]!,
    verifyX86OptEmitFn: handles[6]!,
    verifyX86OptEmitMemoFn: handles[7]!,
    verifyX86LowerModFn: handles[8]!,
    verifyX86PseudoOptFn: handles[9]!,
    optFoModPseudosFn: handles[10]!,
    assemblePseudosFn: handles[11]!,
    optFoModPseudosMemoFn: handles[12]!,
    verifyX86LowerModMemoFn: handles[13]!,
    lowerLinmemModFn: handles[14]!,
    acceleratedTools,
    jitViews,
  }
}

export interface X86Elf64Emitter {
  emitIo: number
  emitIoJit: number
  emitIoJitSplit: number
  emitTreeStr: number
  emitTreeNat: number
  emitWord: number
  packTreesDag: number
  accelerated: string[]
}

/// Load `lib/x86/elf64.disp` standalone ELF64 emitters (`x86_emit_elf64_io`, `x86_emit_elf64_io_jit`,
/// `x86_emit_elf64_io_jit_split`, `x86_emit_elf64_tree_str`, `x86_emit_elf64_tree_nat`,
/// `x86_emit_elf64`, `elf64_pack_trees_dag`) with persistent DAG & native `@x86` disk caching under
/// `.disp-cache/x86-bootstrap/elf64-x86-<sha>.json`.
export function loadX86Elf64Emitter(
  session: WasmEvalSession,
  repoRoot: string = DEFAULT_ROOT,
  opts: { forceCold?: boolean } = {},
): X86Elf64Emitter {
  const key = resolve(repoRoot)
  const replay = process.env.DISP_VERIFY_REPLAY === "1"
  const allowMemRead = !opts.forceCold && !replay
  const allowDiskRead = !opts.forceCold && !replay && x86DiskCacheEnabled()
  const allowDiskWrite = !replay && x86DiskCacheEnabled()
  const wantAccel = !replay && !session.strictKernel && Boolean(session.x86Supported?.())

  const hydrate = (cached: CachedElf64Emitter): X86Elf64Emitter | null => {
    const hs = unpackHandlesFromDag(session, cached.bundleDag, 7)
    if (!hs) return null
    const accelerated = wantAccel ? registerSerializedX86Views(session, cached.views) : []
    return {
      emitIo: hs[0]!,
      emitIoJit: hs[1]!,
      emitIoJitSplit: hs[2]!,
      emitTreeStr: hs[3]!,
      emitTreeNat: hs[4]!,
      emitWord: hs[5]!,
      packTreesDag: hs[6]!,
      accelerated,
    }
  }

  if (allowMemRead) {
    const hit = ELF64_EMITTER_CACHE.get(key)
    if (hit) {
      const h = hydrate(hit)
      if (h) return h
    }
  }

  const diskKey = (allowDiskRead || allowDiskWrite) ? getElf64EmitterCacheKey(key) : ""
  const diskPath = diskKey ? join(x86CacheDir(key), `elf64-x86-${diskKey}.json`) : ""

  if (allowDiskRead && diskPath) {
    const parsed = readX86DiskCacheJson<DiskElf64EmitterCache>(diskPath)
    if (
      parsed
      && parsed.version === X86_CACHE_SCHEMA_VERSION
      && parsed.key === diskKey
      && parsed.bundleDag
      && Array.isArray(parsed.views)
    ) {
      const h = hydrate(parsed)
      if (h) {
        ELF64_EMITTER_CACHE.set(key, { bundleDag: parsed.bundleDag, views: parsed.views })
        return h
      }
    }
  }

  const elfFile = join(key, "lib/x86/elf64.disp")
  const decls = parseProgram(
    [
      `open use raw "${join(key, "lib/prelude.disp")}"`,
      `open use raw "${elfFile}"`,
      `_emit_io := x86_emit_elf64_io`,
      `_emit_io_jit := x86_emit_elf64_io_jit`,
      `_emit_io_jit_split := x86_emit_elf64_io_jit_split`,
      `_emit_str := x86_emit_elf64_tree_str`,
      `_emit_nat := x86_emit_elf64_tree_nat`,
      `_emit_word := x86_emit_elf64`,
      `_pack_dag := elf64_pack_trees_dag`,
    ].join("\n") + "\n",
    join(key, "_x86_elf64_emitter.disp"),
    { session: session as unknown as Session<Tree> },
  ) as unknown as Array<{ kind: string; name: string; tree: number }>
  const by = new Map(decls.filter(d => d.kind === "Def").map(d => [d.name, d.tree]))
  const handles = [
    by.get("_emit_io")!,
    by.get("_emit_io_jit")!,
    by.get("_emit_io_jit_split")!,
    by.get("_emit_str")!,
    by.get("_emit_nat")!,
    by.get("_emit_word")!,
    by.get("_pack_dag")!,
  ]

  const views: SerializedX86View[] = []
  if (!replay && session.x86Supported?.()) {
    const scratch = wasmEvalBackend.createSession()
    const comp = createX86Compiler({ bootstrap: true, repoRoot: key })
    try {
      const built = compileDispFilesToX86Store(scratch, [elfFile], {
        compiler: comp,
        raw: true,
        filterNames: new Set([
          "x86_emit_elf64",
          "x86_emit_elf64_prog",
          "elf64_pack_trees_dag",
          "elf64_emit_tree_packed_core",
        ]),
        optimize: true,
        register: false,
        repoRoot: key,
      })
      views.push(...serializeX86CompiledViews(scratch, built.compiled))
    } catch {
      // Fallback to hydrated Disp trees cleanly
    } finally {
      comp.dispose()
      scratch.dispose()
    }
  }

  const accelerated = wantAccel ? registerSerializedX86Views(session, views) : []
  const serialized: CachedElf64Emitter = {
    bundleDag: packHandlesToDag(session, handles),
    views,
  }
  if (!replay) ELF64_EMITTER_CACHE.set(key, serialized)
  if (allowDiskWrite && diskPath) {
    writeX86DiskCacheJson(diskPath, {
      version: X86_CACHE_SCHEMA_VERSION,
      key: diskKey,
      ...serialized,
    } satisfies DiskElf64EmitterCache)
  }
  return {
    emitIo: handles[0]!,
    emitIoJit: handles[1]!,
    emitIoJitSplit: handles[2]!,
    emitTreeStr: handles[3]!,
    emitTreeNat: handles[4]!,
    emitWord: handles[5]!,
    packTreesDag: handles[6]!,
    accelerated,
  }
}

/// 4-byte tree-ABI identity trampoline (`mov rax, [rsi]; ret`): returns `args[0]` as the initial `IO` `Eff` tree.
export const IDENTITY_TREE_FN_BYTES = new Uint8Array([0x48, 0x8b, 0x06, 0xc3])

function encodeU64Handle(session: WasmEvalSession, val: bigint, depth = 6): number {
  const leaf = session.leaf()
  const zero = session.stem(leaf)
  const go = (v: bigint, d: number): number => {
    if (d === 0) return (v & 1n) !== 0n ? leaf : zero
    const half = 1n << BigInt(d - 1)
    const mask = (1n << half) - 1n
    return session.fork(go(v & mask, d - 1), go(v >> half, d - 1))
  }
  return go(val, depth)
}

function encodeBytesHandle(session: WasmEvalSession, bytes: Uint8Array): number {
  const leaf = session.leaf()
  const natTbl = new Int32Array(256)
  natTbl[0] = leaf
  for (let i = 1; i < 256; i++) natTbl[i] = session.fork(leaf, natTbl[i - 1]!)
  let acc = leaf
  for (let i = bytes.length - 1; i >= 0; i--) acc = session.fork(natTbl[bytes[i]!]!, acc)
  return acc
}

/// O(N) iterative bottom-up DAG packer over `session`'s hash-consed arena.
/// Produces bit-for-bit identical packed node words and root IDs as `lib/x86/elf64.disp:elf64_pack_trees_dag_u64`.
function packTreesDagFast(
  session: WasmEvalSession,
  roots: readonly number[],
): { dagBytes: Uint8Array; rootIds: bigint[]; nodeCount: bigint } {
  const memo = new Map<number, bigint>()
  const words: bigint[] = []
  const rootIds: bigint[] = []
  const stkPhase: number[] = []
  const stkHandle: number[] = []
  const valStack: bigint[] = []

  for (const rootH of roots) {
    stkPhase.push(0)
    stkHandle.push(rootH)
    while (stkPhase.length > 0) {
      const phase = stkPhase.pop()!
      const h = stkHandle.pop()!
      if (phase === 0) {
        const hit = memo.get(h)
        if (hit !== undefined) {
          valStack.push(hit)
          continue
        }
        const cls = session.classify!(h)
        if (cls.tag === "leaf") {
          memo.set(h, 1n)
          valStack.push(1n)
        } else if (cls.tag === "stem") {
          if (session.classify!(cls.child).tag === "leaf") {
            memo.set(h, 2n)
            valStack.push(2n)
          } else {
            stkPhase.push(1)
            stkHandle.push(h)
            stkPhase.push(0)
            stkHandle.push(cls.child)
          }
        } else {
          stkPhase.push(2)
          stkHandle.push(h)
          stkPhase.push(0)
          stkHandle.push(cls.right)
          stkPhase.push(0)
          stkHandle.push(cls.left)
        }
      } else if (phase === 1) {
        const idC = valStack.pop()!
        const existing = memo.get(h)
        if (existing !== undefined) {
          valStack.push(existing)
        } else {
          const nid = 3n + BigInt(words.length)
          words.push((idC << 2n) | 1n)
          memo.set(h, nid)
          valStack.push(nid)
        }
      } else {
        const idR = valStack.pop()!
        const idL = valStack.pop()!
        const existing = memo.get(h)
        if (existing !== undefined) {
          valStack.push(existing)
        } else {
          const nid = 3n + BigInt(words.length)
          words.push((idR << 33n) | (idL << 2n) | 2n)
          memo.set(h, nid)
          valStack.push(nid)
        }
      }
    }
    rootIds.push(valStack.pop() ?? 1n)
  }

  const dagBytes = new Uint8Array(words.length * 8)
  const dv = new DataView(dagBytes.buffer)
  for (let i = 0; i < words.length; i++) {
    dv.setBigUint64(i * 8, words[i]!, true)
  }
  return { dagBytes, rootIds, nodeCount: BigInt(words.length) }
}

/// Emit a standalone zero-libc Linux ELF64 `lib/io.disp` executable embedding pre-compiled static native
/// `@x86` tool views (`jitViews`) directly in `.text` via `lib/x86/elf64.disp:x86_emit_elf64_io_jit_split`.
/// Bit-for-bit identical to `x86_emit_elf64_io_jit`, with O(N) DAG packing and zero boxing of multi-MB blobs.
export function emitStandaloneElf64IoWithJit(
  session: WasmEvalSession,
  elfEmitter: X86Elf64Emitter,
  opts: {
    fnBytes: Uint8Array
    tconsts?: readonly number[]
    args?: readonly number[]
    jitViews?: readonly X86StaticJitView[]
  },
): Uint8Array {
  const leaf = session.leaf()
  const tconsts = opts.tconsts ?? []
  const args = opts.args ?? []
  const jitViews = opts.jitViews ?? []

  // Deduplicate jitViews by fnHandle (last wins)
  const deduped: X86StaticJitView[] = []
  const seen = new Map<number, number>()
  for (const v of jitViews) {
    const idx = seen.get(v.fnHandle)
    if (idx !== undefined) {
      deduped[idx] = v
    } else {
      seen.set(v.fnHandle, deduped.length)
      deduped.push(v)
    }
  }

  // Pack all roots in exact `[...tconsts, ...args, ...(fnHandle, ...tool.tconsts)]` order (O(N))
  const allRoots: number[] = [...tconsts, ...args]
  for (const v of deduped) {
    allRoots.push(v.fnHandle)
    for (const tc of v.tconsts) allRoots.push(tc)
  }
  const { dagBytes, rootIds, nodeCount } = packTreesDagFast(session, allRoots)

  let cursor = 0
  const tcIdHandles = tconsts.map(() => encodeU64Handle(session, rootIds[cursor++]!))
  const argIdHandles = args.map(() => encodeU64Handle(session, rootIds[cursor++]!))

  const natSmall = (n: number): number => {
    let cur = leaf
    for (let i = 0; i < n; i++) cur = session.fork(leaf, cur)
    return cur
  }
  const jitPackedHandles = deduped.map(v => {
    const fnIdH = encodeU64Handle(session, rootIds[cursor++]!)
    const toolTcIdHs = v.tconsts.map(() => encodeU64Handle(session, rootIds[cursor++]!))
    return session.fork(
      fnIdH,
      session.fork(
        natSmall(v.arity),
        session.fork(encodeHandleList(session, toolTcIdHs), encodeU64Handle(session, BigInt(v.bytes.length))),
      ),
    )
  })

  const fnBytesH = encodeBytesHandle(session, opts.fnBytes)
  const tcIdsH = encodeHandleList(session, tcIdHandles)
  const argIdsH = encodeHandleList(session, argIdHandles)
  const jitPackedH = encodeHandleList(session, jitPackedHandles)
  const kU64H = encodeU64Handle(session, nodeCount)

  let res = session.apply(elfEmitter.emitIoJitSplit, fnBytesH)
  res = session.apply(res, tcIdsH)
  res = session.apply(res, argIdsH)
  res = session.apply(res, jitPackedH)
  res = session.apply(res, kU64H)

  const pairCls = session.classify!(res)
  if (pairCls.tag !== "fork") {
    throw new Error("emitStandaloneElf64IoWithJit: x86_emit_elf64_io_jit_split did not return (prefix, mid_suffix)")
  }
  const prefix = session.x86DecodeDispBytes!(pairCls.left)
  const midSuffix = session.x86DecodeDispBytes!(pairCls.right)

  let jitTotal = 0
  for (const v of deduped) jitTotal += v.bytes.length
  const out = new Uint8Array(prefix.length + jitTotal + midSuffix.length + dagBytes.length)
  let off = 0
  out.set(prefix, off)
  off += prefix.length
  for (const v of deduped) {
    out.set(v.bytes, off)
    off += v.bytes.length
  }
  out.set(midSuffix, off)
  off += midSuffix.length
  out.set(dagBytes, off)
  return out
}

export interface X86WordLowerer {
  lowerFoFn: number
  optFull: number
  emitBytes: number
}

/// Load Disp's word-subset `FO_IR -> List(XInstr) -> x86-64-word` lowerer (`lib/x86/{lower,opt,emit}.disp`)
/// with process & disk DAG caching under `.disp-cache/x86-bootstrap/word-lower-<sha>.json`.
export function loadX86WordLowerer(
  session: WasmEvalSession,
  repoRoot: string = DEFAULT_ROOT,
  opts: { forceCold?: boolean } = {},
): X86WordLowerer {
  const key = resolve(repoRoot)
  const replay = process.env.DISP_VERIFY_REPLAY === "1"
  const allowMemRead = !opts.forceCold && !replay
  const allowDiskRead = !opts.forceCold && !replay && x86DiskCacheEnabled()
  const allowDiskWrite = !replay && x86DiskCacheEnabled()

  const hydrate = (cached: CachedWordLowerer): X86WordLowerer | null => {
    const hs = unpackHandlesFromDag(session, cached.bundleDag, 3)
    if (!hs) return null
    return { lowerFoFn: hs[0]!, optFull: hs[1]!, emitBytes: hs[2]! }
  }

  if (allowMemRead) {
    const hit = WORD_LOWERER_CACHE.get(key)
    if (hit) {
      const h = hydrate(hit)
      if (h) return h
    }
  }

  const diskKey = (allowDiskRead || allowDiskWrite) ? getWordLowererCacheKey(key) : ""
  const diskPath = diskKey ? join(x86CacheDir(key), `word-lower-${diskKey}.json`) : ""

  if (allowDiskRead && diskPath) {
    const parsed = readX86DiskCacheJson<DiskWordLowererCache>(diskPath)
    if (parsed && parsed.version === X86_CACHE_SCHEMA_VERSION && parsed.key === diskKey && parsed.bundleDag) {
      const h = hydrate(parsed)
      if (h) {
        WORD_LOWERER_CACHE.set(key, { bundleDag: parsed.bundleDag })
        return h
      }
    }
  }

  const decls = parseProgram(
    [
      `open use raw "${join(key, "lib/x86/lower.disp")}"`,
      `open use raw "${join(key, "lib/x86/opt.disp")}"`,
      `open use raw "${join(key, "lib/x86/emit.disp")}"`,
      `_lower_fo_fn := x86_lower_fo_fn`,
      `_opt_full := x86_opt_full`,
      `_emit := x86_emit`,
    ].join("\n") + "\n",
    join(key, "_x86_word_lower.disp"),
    { session: session as unknown as Session<Tree> },
  ) as unknown as Array<{ kind: string; name: string; tree: number }>
  const by = new Map(decls.filter(d => d.kind === "Def").map(d => [d.name, d.tree]))
  const handles = [by.get("_lower_fo_fn")!, by.get("_opt_full")!, by.get("_emit")!]
  const serialized: CachedWordLowerer = { bundleDag: packHandlesToDag(session, handles) }
  if (!replay) WORD_LOWERER_CACHE.set(key, serialized)
  if (allowDiskWrite && diskPath) {
    writeX86DiskCacheJson(diskPath, {
      version: X86_CACHE_SCHEMA_VERSION,
      key: diskKey,
      ...serialized,
    } satisfies DiskWordLowererCache)
  }
  return { lowerFoFn: handles[0]!, optFull: handles[1]!, emitBytes: handles[2]! }
}

function encodeDispNatHandle(session: WasmEvalSession, n: number): number {
  let acc = session.leaf()
  for (let i = 0; i < n; i++) acc = session.fork(session.leaf(), acc)
  return acc
}

/// Lower a `U64*` word-arithmetic `FoFn` tree through pure-Disp `lib/x86/lower.disp:x86_lower_fo_fn`
/// -> `lib/x86/opt.disp:x86_opt_full` -> `lib/x86/emit.disp:x86_emit` into a zero-prologue
/// `"x86-64-word"` `X86BridgeCandidate` with guarded `Nat <-> U64` `CodecNode` provenance.
export function compileX86WordFromFoFn(
  session: WasmEvalSession,
  foFnH: number,
  opts: {
    label: string
    toType?: "U64" | "Bool"
    certName?: string
    repoRoot?: string
    optimize?: boolean
  },
): X86BridgeCandidate | null {
  const lowerer = loadX86WordLowerer(session, opts.repoRoot ?? DEFAULT_ROOT)
  const optInstrs = session.apply(lowerer.lowerFoFn, foFnH)
  const c = session.classify!(optInstrs)
  if (c.tag !== "fork" || decodeDispString(session, c.left) !== "Some") return null
  const instrsH = opts.optimize === false ? c.right : session.apply(lowerer.optFull, c.right)
  const bytesH = session.apply(lowerer.emitBytes, instrsH)
  const bytes = session.x86DecodeDispBytes!(bytesH)
  const cpuId = session.x86CpuInfo?.()?.cpuId
  const toType = opts.toType ?? "U64"
  const codec: CodecNode = {
    kind: "codec",
    id: computeNodeId("codec:u64-word", { fromType: "Nat", toType, equivName: "U64.guarded_nat_codec" }),
    fromType: "Nat",
    toType,
    equivName: "U64.guarded_nat_codec",
    guardedOverflow: true,
  }
  return {
    label: opts.label,
    code: encodeX86ViewCode(session, bytes, [], {
      kind: "x86-64-word",
      tactic: opts.label,
      cpuId,
    }),
    codec,
    ...(opts.certName ? { certName: opts.certName } : {}),
  }
}

/// Build the canonical guarded `U64` word-arithmetic `FoFn` for recognized `Nat` primitives
/// (`Nat.add`, `Nat.mul`, `Nat.le`, `Nat.lt`, `Nat.dbl`, `Nat.halve`) and lower it via `lib/x86/lower.disp`.
function tryBuildAutoWordU64Candidate(
  session: WasmEvalSession,
  fnName: string,
  repoRoot: string,
): X86BridgeCandidate | null {
  const s = session as unknown as Session<Tree>
  const tag = (name: string, payload: number) =>
    session.fork(encodeStr(s, name) as unknown as number, payload)
  const uVar = (i: number) => tag("U64Decode", tag("Var", encodeDispNatHandle(session, i)))
  const mkFn = (arity: number, body: number) =>
    tag("FoFn", session.fork(session.fork(encodeDispNatHandle(session, arity), session.leaf()), body))

  const binSpec: Record<string, { op: string; toType: "U64" | "Bool"; cert: string }> = {
    "Nat.add": { op: "U64Add", toType: "U64", cert: "lib/x86/proofs.disp:cert_x86_lower_add" },
    "Nat.mul": { op: "U64Mul", toType: "U64", cert: "lib/x86/proofs.disp:cert_x86_lower_mul" },
    "Nat.le": { op: "U64Le", toType: "Bool", cert: "lib/wasm/proofs.disp:certify_u64_repr_op" },
    "Nat.lt": { op: "U64Lt", toType: "Bool", cert: "lib/wasm/proofs.disp:certify_u64_repr_op" },
  }
  const unSpec: Record<string, { op: string; cert: string }> = {
    "Nat.dbl": { op: "U64Dbl", cert: "lib/wasm/proofs.disp:certify_u64_repr_op" },
    "Nat.halve": { op: "U64Halve", cert: "lib/wasm/proofs.disp:certify_u64_repr_op" },
  }
  const bs = binSpec[fnName]
  if (bs) {
    const body = bs.toType === "Bool"
      ? tag("U64Bool", session.fork(encodeStr(s, bs.op) as unknown as number, session.fork(uVar(0), uVar(1))))
      : tag("U64Nat", tag(bs.op, session.fork(uVar(0), uVar(1))))
    return compileX86WordFromFoFn(session, mkFn(2, body), {
      label: "u64-word+x86_opt",
      toType: bs.toType,
      certName: bs.cert,
      repoRoot,
      optimize: true,
    })
  }
  const us = unSpec[fnName]
  if (us) {
    const body = tag("U64Nat", tag(us.op, uVar(0)))
    return compileX86WordFromFoFn(session, mkFn(1, body), {
      label: "u64-word+x86_opt",
      toType: "U64",
      certName: us.cert,
      repoRoot,
      optimize: true,
    })
  }
  return null
}

function encodeDispByteListHandle(session: WasmEvalSession, bytes: Uint8Array): number {
  const leaf = session.leaf()
  const natCache = new Array<number>(256)
  natCache[0] = leaf
  const nat = (n: number): number => {
    const hit = natCache[n]
    if (hit !== undefined) return hit
    let cur = leaf
    let start = 0
    for (let k = n - 1; k >= 0; k--) {
      if (natCache[k] !== undefined) {
        cur = natCache[k]!
        start = k
        break
      }
    }
    for (let i = start; i < n; i++) {
      cur = session.fork(leaf, cur)
      natCache[i + 1] = cur
    }
    return cur
  }
  let acc = leaf
  for (let i = bytes.length - 1; i >= 0; i--) {
    acc = session.fork(nat(bytes[i]!), acc)
  }
  return acc
}

export interface X86StructuralCertResult {
  ok: boolean
  stage:
    | "ok"
    | "malformed-provenance"
    | "cir-core-to-tree-mismatch"
    | "verify-core-mod"
    | "verify-opt-mod"
    | "x86-tv-failed"
    | "x86-emit-mismatch"
  certKind?: CertKind
  certName?: string
  tvVerified?: boolean
  ms: number
}

/// CompCert-style O(|AST|) zero-trust structural & translation-validated certification for `FO_IR -> x86-64`:
///   1. Re-verifies `cir_core_to_tree(entryCir) === entryHandle` and every `(h, cir)` in `known_map`.
///   2. Runs kernel-proved `Fo.verify_core_mod` (19 proved extraction rules).
///   3. Runs kernel-proved `Fo.verify_opt_mod` (6 proved FO_IR optimization rules).
///   4. For optimized / memoized code: validates via pure-Disp `lib/x86/verify.disp` (`x86_verify_opt_emit`
///      / `x86_verify_opt_emit_memo`, `MaskPCM` symbolic block translation validator + exact re-assembly);
///      for raw unoptimized code: verifies bit-for-bit agreement with canonical `x86_emit_fo_mod`.
export function verifyX86StructuralDisp(
  session: WasmEvalSession,
  harness: X86CertHarness,
  compiler: X86NativeCompiler,
  opts: {
    entryHandle: number
    rawFoModH: number
    optFoModH: number
    provenanceH: number
    bytes: Uint8Array
    tconsts: readonly number[]
    optimized?: boolean
    memo?: boolean
    /** Skip re-running steps 1–3 when the caller already verified `(entryHandle, rawFoModH, optFoModH, provenanceH)`. */
    preverifiedCore?: boolean
    /** Verify only steps 1–3 (Core->FO extraction + optional FO opt proof) without re-emitting x86 bytes. */
    verifyCoreOnly?: boolean
    /** Skip step 3 (`Fo.verify_opt_mod(raw, opt, remap)`) when certifying `rawFoModH` directly. */
    skipOptVerify?: boolean
  },
): X86StructuralCertResult {
  const t0 = performance.now()
  const leaf = session.leaf()
  const eq = (a: number, b: number) =>
    session.equal ? session.equal(a, b) : session.dumpTernary(a) === session.dumpTernary(b)

  if (!opts.preverifiedCore) {
    // Unpack `provenance = (known_map, (peer_table, (spec_table, (as_opt, (fn_specs, remap)))))`
    const p0 = session.classify!(opts.provenanceH)
    if (p0.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
    const knownMapH = p0.left
    const p1 = session.classify!(p0.right)
    if (p1.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
    const peerTableH = p1.left
    const p2 = session.classify!(p1.right)
    if (p2.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
    const specTableH = p2.left
    const p3 = session.classify!(p2.right)
    if (p3.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
    const asOptH = p3.left
    const p4 = session.classify!(p3.right)
    if (p4.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
    const fnSpecsH = p4.left
    const remapH = p4.right

    // 1. Zero-trust grounding: verify `cir_core_to_tree(entryCir) === entryHandle` and all `known_map` entries
    const fnSpecsList = decodeHandleList(session, fnSpecsH)
    if (fnSpecsList.length === 0) return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
    const sp0 = session.classify!(fnSpecsList[0]!)
    if (sp0.tag !== "fork" || decodeDispString(session, sp0.left) !== "Top") {
      return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
    }
    const sp0Pay = session.classify!(sp0.right)
    if (sp0Pay.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
    const rebuiltEntry = session.apply(harness.cirCoreToTreeFn, sp0Pay.left)
    if (!eq(rebuiltEntry, opts.entryHandle)) {
      return { ok: false, stage: "cir-core-to-tree-mismatch", ms: performance.now() - t0 }
    }
    for (const kv of decodeHandleList(session, knownMapH)) {
      const kvc = session.classify!(kv)
      if (kvc.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
      const rebuilt = session.apply(harness.cirCoreToTreeFn, kvc.right)
      if (!eq(rebuilt, kvc.left)) {
        return { ok: false, stage: "cir-core-to-tree-mismatch", ms: performance.now() - t0 }
      }
    }

    // 2. Kernel-proved `Fo.verify_core_mod` (19 proved extraction rules)
    let vc = session.apply(harness.verifyCoreModFn, knownMapH)
    vc = session.apply(vc, peerTableH)
    vc = session.apply(vc, specTableH)
    vc = session.apply(vc, asOptH)
    vc = session.apply(vc, fnSpecsH)
    vc = session.apply(vc, opts.rawFoModH)
    if (!eq(vc, leaf)) {
      return { ok: false, stage: "verify-core-mod", ms: performance.now() - t0 }
    }

    // 3. Kernel-proved `Fo.verify_opt_mod` (6 proved FO_IR optimization rules)
    if (!opts.skipOptVerify) {
      let vo = session.apply(harness.verifyOptModFn, opts.rawFoModH)
      vo = session.apply(vo, opts.optFoModH)
      vo = session.apply(vo, remapH)
      if (!eq(vo, leaf)) {
        return { ok: false, stage: "verify-opt-mod", ms: performance.now() - t0 }
      }
    }
  }

  if (opts.verifyCoreOnly) {
    return {
      ok: true,
      stage: "ok",
      certName: "lib/x86/proofs.disp:x86_structural_core_v1",
      ms: performance.now() - t0,
    }
  }

  // 4. Certified x86-64 translation validation (`lib/x86/verify.disp`) for optimized/memo views,
  //    or canonical bit-for-bit agreement with `x86_emit_fo_mod` for unoptimized views.
  if (opts.optimized || opts.memo) {
    const bytesListH = encodeDispByteListHandle(session, opts.bytes)
    const tconstsListH = encodeHandleList(session, opts.tconsts)
    const tvFn = opts.memo ? harness.verifyX86OptEmitMemoFn : harness.verifyX86OptEmitFn
    let tv = session.apply(tvFn, opts.optFoModH)
    tv = session.apply(tv, bytesListH)
    tv = session.apply(tv, tconstsListH)
    if (!eq(tv, leaf)) {
      return { ok: false, stage: "x86-tv-failed", tvVerified: false, ms: performance.now() - t0 }
    }
    return {
      ok: true,
      stage: "ok",
      certKind: "kernel-certified",
      certName: opts.memo ? "lib/x86/verify.disp:x86_tv_memo_v1" : "lib/x86/verify.disp:x86_tv_opt_v1",
      tvVerified: true,
      ms: performance.now() - t0,
    }
  }

  const ref = compiler.compileFoModHandle(session, opts.optFoModH, { optimize: false })
  if (ref.bytes.length !== opts.bytes.length || !Buffer.from(ref.bytes).equals(Buffer.from(opts.bytes))) {
    return { ok: false, stage: "x86-emit-mismatch", ms: performance.now() - t0 }
  }
  if (ref.tconsts.length !== opts.tconsts.length) {
    return { ok: false, stage: "x86-emit-mismatch", ms: performance.now() - t0 }
  }
  for (let i = 0; i < ref.tconsts.length; i++) {
    if (!eq(ref.tconsts[i]!, opts.tconsts[i]!)) {
      return { ok: false, stage: "x86-emit-mismatch", ms: performance.now() - t0 }
    }
  }

  return {
    ok: true,
    stage: "ok",
    certKind: "kernel-certified",
    certName: "lib/x86/proofs.disp:x86_structural_v1",
    tvVerified: true,
    ms: performance.now() - t0,
  }
}

/// Zero-trust translation validator for arbitrary untrusted candidate x86-64 pseudo-IR passes
/// (including Stage 3 LLM-proposed peepholes): validates `(fo_mod -> opt_tramp, opt_fns -> bytes, tconsts)`
/// directly through pure-Disp `lib/x86/verify.disp:x86_verify_lower_mod`.
export function verifyX86CandidatePseudosDisp(
  session: WasmEvalSession,
  harness: X86CertHarness,
  opts: {
    foModH: number
    optTrampH: number
    optFnsH: number
    bytes: Uint8Array
    tconsts: readonly number[]
    memo?: boolean
  },
): { ok: boolean; certName?: string; ms: number } {
  const t0 = performance.now()
  const leaf = session.leaf()
  const eq = (a: number, b: number) =>
    session.equal ? session.equal(a, b) : session.dumpTernary(a) === session.dumpTernary(b)
  const bytesListH = encodeDispByteListHandle(session, opts.bytes)
  const tconstsListH = encodeHandleList(session, opts.tconsts)
  const verifierFn = opts.memo ? harness.verifyX86LowerModMemoFn : harness.verifyX86LowerModFn
  let tv = session.apply(verifierFn, opts.foModH)
  tv = session.apply(tv, opts.optTrampH)
  tv = session.apply(tv, opts.optFnsH)
  tv = session.apply(tv, bytesListH)
  tv = session.apply(tv, tconstsListH)
  const ok = eq(tv, leaf)
  return {
    ok,
    ...(ok ? { certName: opts.memo ? "lib/x86/verify.disp:x86_tv_lower_mod_memo_v1" : "lib/x86/verify.disp:x86_tv_lower_mod_v1" } : {}),
    ms: performance.now() - t0,
  }
}

// ---- RefinementStore Persistence & Batch Compilation ----

/// Verify optional parity tuples, measure `jitNs` & `x86Bytes`, and store a Tier-2 `x86-64` view
/// inside `RefinementStore` under `specHandle`'s Merkle SHA-256.
export function recordX86View(
  store: RefinementStore,
  session: WasmEvalSession,
  opts: {
    specName: string
    specHandle: number
    arity: number
    bytes: Uint8Array
    tconsts?: readonly number[]
    kind?: "x86-64-tree" | "x86-64-word"
    memWords?: number
    tactic?: string
    cpuId?: string
    proof: ProofReceipt
    metrics?: Partial<ViewMetrics>
    representation?: RepresentationInfo
    /** Optional concrete input tuples to verify parity against `specHandle` and time `jitNs`. */
    testTuples?: readonly (readonly number[])[]
  },
): StoredView<X86ViewCode> {
  const kind = opts.kind ?? "x86-64-tree"
  const tconsts = opts.tconsts ?? []
  const cpuId = opts.cpuId ?? session.x86CpuInfo?.()?.cpuId
  const specNode = store.graph.putTerm(session as unknown as Session<Tree>, opts.specHandle as unknown as Tree, {
    label: opts.specName,
  })
  const viewCode = encodeX86ViewCode(session, opts.bytes, tconsts, {
    kind,
    memWords: opts.memWords,
    tactic: opts.tactic,
    cpuId,
  })

  const measured: Partial<ViewMetrics> = {
    x86Bytes: opts.bytes.length,
    ...(cpuId ? { x86CpuId: cpuId } : {}),
  }

  if (opts.testTuples && opts.testTuples.length > 0 && session.x86Supported?.()) {
    let totalNs = 0
    for (let i = 0; i < opts.testTuples.length; i++) {
      const tuple = opts.testTuples[i]!
      let expected = opts.specHandle
      for (const arg of tuple) expected = session.apply(expected, arg)

      if (kind === "x86-64-tree") {
        const r = opts.memWords && opts.memWords > 0 && session.x86BenchTreeCycles
          ? session.x86BenchTreeCycles(opts.bytes, [...tconsts], [...tuple], { memWords: opts.memWords, warmup: 0, samples: 1 })
          : session.x86ExecTreeBytes!(opts.bytes, [...tconsts], [...tuple])
        if (r.status !== 0) {
          throw new Error(`recordX86View(${opts.specName}): x86 tree trapped on tuple #${i} (status=${r.status})`)
        }
        const eq = session.equal
          ? session.equal(r.valueHandle, expected)
          : session.dumpTernary(r.valueHandle) === session.dumpTernary(expected)
        if (!eq) {
          throw new Error(`recordX86View(${opts.specName}): x86 tree output mismatch on tuple #${i}`)
        }
        totalNs += "execNs" in r ? r.execNs : Math.max(1, Math.round(r.medianCycles))
      } else {
        const words = tuple.map(a => {
          const n = decodeNatHandle(session as unknown as Session<number>, a)
          if (n === null) throw new Error(`recordX86View(${opts.specName}): non-Nat arg on tuple #${i}`)
          return n
        })
        const memInit = opts.memWords && opts.memWords > 0 ? Array<bigint>(opts.memWords).fill(0n) : []
        const r = session.x86ExecBytes!(opts.bytes, words, memInit, 1)
        const outBig = BigInt(r.value)
        const actualH = opts.representation?.toType === "Bool"
          ? (outBig !== 0n ? session.leaf() : session.stem(session.leaf()))
          : encodeNatHandle(session as unknown as Session<number>, outBig)
        const eq = actualH !== null && (
          session.equal
            ? session.equal(actualH, expected)
            : session.dumpTernary(actualH) === session.dumpTernary(expected)
        )
        if (!eq) {
          throw new Error(`recordX86View(${opts.specName}): x86 word output mismatch on tuple #${i}`)
        }
        totalNs += r.execNs
      }
    }
    measured.jitNs = Math.max(1, Math.round(totalNs / opts.testTuples.length))
  }

  return store.put<X86ViewCode>({
    specName: opts.specName,
    specHash: specNode.id,
    tier: 2,
    target: "x86-64",
    arity: opts.arity,
    code: viewCode,
    proof: {
      ...opts.proof,
      verifiedByKernelHash: opts.proof.verifiedByKernelHash ?? store.kernelHash,
    },
    metrics: { ...measured, ...(opts.metrics ?? {}) },
    ...(opts.representation ? { representation: opts.representation } : {}),
  })
}

export interface X86NativeCompiledDef {
  name: string
  sourcePath: string
  handle: number
  arity: number
  rawFoModH: number
  optFoModH: number
  provenanceH: number
  bytes: Uint8Array
  tconsts: number[]
  viewCode: X86ViewCode
  extractMs: number
  compileMs: number
  certResult?: X86StructuralCertResult
  certKind: CertKind
  registered: boolean
  storedView?: StoredView<X86ViewCode>
}

/// 100% pure-Disp compilation pipeline (ZERO `auto-compile.ts`, ZERO Cranelift/Wasm):
///   `lib/frontend/frontend.disp` -> `lib/flywheel/core_extract.disp` -> `lib/x86/fo_x86.disp`
/// with optional zero-trust CompCert-style structural certification (`verifyX86StructuralDisp`)
/// that automatically earns `proof.kind = "kernel-certified"` under `--strict-kernel`!
export function compileDispFileNativeX86(
  session: WasmEvalSession,
  filePath: string,
  fnNames: readonly string[],
  opts: {
    store?: RefinementStore
    compiler?: X86NativeCompiler
    frontend?: NativeFrontendRuntime
    certHarness?: X86CertHarness
    raw?: boolean
    optimize?: boolean
    memo?: boolean
    certify?: boolean
    register?: boolean
    bootstrap?: boolean
    repoRoot?: string
  } = {},
): { compiled: X86NativeCompiledDef[]; skipped: Array<{ name: string; reason: string }>; modArtHandle: number } {
  const absPath = resolve(filePath)
  const ownCompiler = opts.compiler ? null : createX86Compiler({
    bootstrap: opts.bootstrap,
    repoRoot: opts.repoRoot,
  })
  const compiler = opts.compiler ?? ownCompiler!
  const fe = opts.frontend ?? loadNativeFrontend(session as unknown as Session<Tree>, {
    accelerateWasm: false,
    accelerateX86: !session.strictKernel && Boolean(session.x86Supported?.()),
  })
  const modRes = runNativeFile(fe, absPath, { raw: opts.raw ?? true })
  const modArtHandle = modRes.art as unknown as number
  const harness = opts.certify ? (opts.certHarness ?? loadX86CertHarness(session, compiler.repoRoot)) : null

  try {
    const compiled: X86NativeCompiledDef[] = []
    const skipped: Array<{ name: string; reason: string }> = []
    for (const name of fnNames) {
      const handleTree = modRes.exports.get(name)
      if (handleTree === undefined) {
        skipped.push({ name, reason: "export not found in ModArt" })
        continue
      }
      const handle = handleTree as unknown as number
      const ext = compiler.extractFromModArt(session, modArtHandle, name)
      if (!ext.ok) {
        skipped.push({ name, reason: ext.error })
        continue
      }
      const arity = decodeFoModEntryArity(session, ext.optFoModH)
      const art = compiler.compileFoModHandle(session, ext.optFoModH, {
        optimize: opts.optimize ?? true,
        memo: Boolean(opts.memo),
      })
      let certResult: X86StructuralCertResult | undefined
      let certKind: CertKind = "bounded-exhaustive"
      let certName: string | undefined
      if (harness) {
        certResult = verifyX86StructuralDisp(session, harness, compiler, {
          entryHandle: handle,
          rawFoModH: ext.rawFoModH,
          optFoModH: ext.optFoModH,
          provenanceH: ext.provenanceH,
          bytes: art.bytes,
          tconsts: art.tconsts,
          optimized: art.optimized,
          memo: Boolean(art.memo),
        })
        if (certResult.ok && certResult.certKind) {
          certKind = certResult.certKind
          certName = certResult.certName
        }
      }
      let storedView: StoredView<X86ViewCode> | undefined
      if (opts.store) {
        storedView = recordX86View(opts.store, session, {
          specName: name,
          specHandle: handle,
          arity,
          bytes: art.bytes,
          tconsts: art.tconsts,
          kind: "x86-64-tree",
          tactic: art.viewCode.tactic,
          cpuId: art.viewCode.cpuId,
          proof: {
            kind: certKind,
            ...(certName ? { certName } : {}),
            verifiedByKernelHash: opts.store.kernelHash,
          },
        })
      }
      let registered = false
      if (opts.register && session.registerX86Morphism) {
        registered = session.registerX86Morphism(handle, art.bytes, art.tconsts, arity, {
          isTree: true,
          useMemo: Boolean(art.memo),
          certKind,
        })
      }
      compiled.push({
        name,
        sourcePath: absPath,
        handle,
        arity,
        rawFoModH: ext.rawFoModH,
        optFoModH: ext.optFoModH,
        provenanceH: ext.provenanceH,
        bytes: art.bytes,
        tconsts: art.tconsts,
        viewCode: art.viewCode,
        extractMs: ext.extractMs,
        compileMs: art.compileMs,
        certResult,
        certKind,
        registered,
        storedView,
      })
    }
    return { compiled, skipped, modArtHandle }
  } finally {
    ownCompiler?.dispose()
  }
}

// ---- Big-Graph Self-Improvement Driver (`FO tactics × x86_opt_pseudo × hardware cycles`) ----

export interface X86ReprViewProposal {
  label: string
  /** `.disp` module exporting `implFnName` (and optionally `equivExportName` for hash pinning). */
  viewFilePath: string
  /** Exported conjugated / representation-changed implementation name (e.g. `"mul_binnat_fast"`, `"rev_difflist"`). */
  implFnName: string
  /** Optional exported `Equiv` witness name in `viewFilePath` to hash into `codec.equivHash`. */
  equivExportName?: string
  /** Load `viewFilePath` in raw mode (default: `false`, kernel-checked). */
  raw?: boolean
  /** Representation codec metadata (`fromType`, `toType`, `equivName`, `fused`, `guardedOverflow`). */
  codec: {
    fromType: string
    toType: string
    equivName: string
    fused?: boolean
    guardedOverflow?: boolean
  }
  /** Kernel-checked `Equiv`/`View` theorem name composed with `verifyX86StructuralDisp`. */
  certName?: string
}

export interface X86SelfImproveReport {
  specName: string
  specHandle: number
  arity: number
  graphReport: OptimizeTermReport
  candidates: Array<{
    label: string
    kind: "x86-64-tree" | "x86-64-word"
    bytes: number
    x86Cycles?: number
    x86SimCycles?: number
    jitNs?: number
    certified: boolean
    equivName?: string
  }>
  bestLabel: string | null
  bestBytes: number | null
  bestCycles: number | null
  simPreFilteredCount: number
}

function buildIdentityRemap(session: WasmEvalSession, foModH: number): number {
  const modPair = session.classify!(foModH)
  if (modPair.tag !== "fork") return session.leaf()
  const inner = session.classify!(modPair.right)
  if (inner.tag !== "fork") return session.leaf()
  const fns = decodeHandleList(session, inner.left)
  const idList: number[] = []
  for (let i = 0; i < fns.length; i++) {
    const n = encodeDispNatHandle(session, i)
    idList.push(session.fork(n, n))
  }
  return encodeHandleList(session, idList)
}

function resolveSimCpuModel(
  session: WasmEvalSession,
  harness: X86CertHarness,
  store: GraphStore,
  repoRoot: string,
): number {
  const cpuId = session.x86CpuInfo?.()?.cpuId
  if (!cpuId) return harness.defaultCpuModelH
  const namedId = store.getName(`cpu_cost_model:${cpuId}`)
  const node = namedId ? store.getNode(namedId) : undefined
  if (!node || node.kind !== "cpu_cost_model") return harness.defaultCpuModelH
  const dispModelExpr = buildDispCpuModelExpr(node)
  try {
    const decls = parseProgram(
      `open use raw "${join(repoRoot, "lib/x86/sim.disp")}"\n_cal_model := ${dispModelExpr}\n`,
      join(repoRoot, "_x86_cal_model.disp"),
      { session: session as unknown as Session<Tree> },
    ) as unknown as Array<{ kind: string; name: string; tree: number }>
    return decls.find(d => d.kind === "Def" && d.name === "_cal_model")?.tree ?? harness.defaultCpuModelH
  } catch {
    return harness.defaultCpuModelH
  }
}

/// Run an end-to-end pure-Disp self-improvement tournament for `fnName` in `filePath`:
///   1. Extract `FoMod` + provenance purely in Disp (`frontend.disp` -> `core_extract.disp`).
///   2. Propose FO_IR tactics via `lib/flywheel/tactics.disp:fw_propose_fo_candidates`.
///   3. Compile each unique FO candidate with BOTH `x86_emit_fo_mod` and `x86_emit_fo_mod_opt`.
///   4. Score hot-body OOO cycles via calibrated `lib/x86/sim.disp:x86_sim_fo_mod_x4` (and optionally
///      pre-filter non-base candidates to top-K before hardware benchmarking).
///   5. Optionally compile representation-changed `Equiv`/`Transport.coe`/`DiffList`/`BinNat` views
///      (`extraReprViews`) and guarded `Nat <-> U64` `"x86-64-word"` views (`tryWordU64`).
///   6. Structurally certify (`verifyX86StructuralDisp` + `Fo.verify_opt_mod`) and race every candidate
///      in `GraphStore` via `runX86CandidatesIntoGraph` on real silicon.
export function selfImproveX86Target(opts: {
  store: GraphStore
  registry: HostRegistry
  seeded: SeededRepoNodes
  session: WasmEvalSession
  filePath: string
  fnName: string
  testTuples: readonly (readonly number[])[]
  compiler?: X86NativeCompiler
  frontend?: NativeFrontendRuntime
  certHarness?: X86CertHarness
  raw?: boolean
  certify?: boolean
  extraBuggyCandidate?: X86BridgeCandidate
  /** Verified `Equiv` / `Transport.coe` / `DiffList` / `BinNat` representation-changing views to race. */
  extraReprViews?: readonly X86ReprViewProposal[]
  /** Propose guarded `Nat <-> U64` `"x86-64-word"` candidate lowered via `lib/x86/lower.disp` (default: false). */
  tryWordU64?: boolean
  /** Optional explicit `"x86-64-word"` or custom `X86BridgeCandidate`s to include in the race. */
  extraCandidates?: readonly X86BridgeCandidate[]
  /** Run calibrated OOO `x86_sim_fo_mod_x4` scoring on FO×x86 candidates (default: true). */
  simulateOoo?: boolean
  /** Keep only the top-K simulated FO×x86 candidates before hardware bench (always preserves certified base). */
  simPreFilterTopK?: number
}): X86SelfImproveReport {
  const { store, registry, seeded, session } = opts
  const ownCompiler = opts.compiler ? null : createX86Compiler({ bootstrap: true })
  const compiler = opts.compiler ?? ownCompiler!
  const fe = opts.frontend ?? loadNativeFrontend(session as unknown as Session<Tree>, {
    accelerateWasm: false,
    accelerateX86: !session.strictKernel && Boolean(session.x86Supported?.()),
  })
  const harness = opts.certHarness ?? loadX86CertHarness(session, compiler.repoRoot)
  const leaf = session.leaf()
  const eq = (a: number, b: number) =>
    session.equal ? session.equal(a, b) : session.dumpTernary(a) === session.dumpTernary(b)

  try {
    const modRes = runNativeFile(fe, resolve(opts.filePath), { raw: opts.raw ?? true })
    const modArtHandle = modRes.art as unknown as number
    const handleTree = modRes.exports.get(opts.fnName)
    if (handleTree === undefined) throw new Error(`selfImproveX86Target: export '${opts.fnName}' not found in ${opts.filePath}`)
    const specHandle = handleTree as unknown as number

    const ext = compiler.extractFromModArt(session, modArtHandle, opts.fnName)
    if (!ext.ok) throw new Error(`selfImproveX86Target: extraction failed: ${ext.error}`)
    const arity = decodeFoModEntryArity(session, ext.optFoModH)

    // Propose high-level FO tactics via `lib/flywheel/tactics.disp:fw_propose_fo_candidates`
    const candListH = session.apply(harness.proposeFoCandsFn, ext.optFoModH)
    const foCands: Array<{ name: string; modH: number; isCertifiedBase: boolean }> = []
    const seenModTernary = new Set<string>()
    for (const pairH of decodeHandleList(session, candListH)) {
      const pc = session.classify!(pairH)
      if (pc.tag !== "fork") continue
      const tacName = decodeDispString(session, pc.left)
      const modH = pc.right
      const key = session.dumpTernary(modH)
      if (seenModTernary.has(key)) continue
      seenModTernary.add(key)
      foCands.push({ name: tacName, modH, isCertifiedBase: tacName === "base" })
    }

    const wantSim = opts.simulateOoo !== false && harness.simFoModX4Fn !== undefined
    const cpuModelH = wantSim ? resolveSimCpuModel(session, harness, store, compiler.repoRoot) : 0
    const scoreSim = (modH: number, optimize: boolean): number | undefined => {
      if (!wantSim) return undefined
      try {
        const optFlag = optimize ? leaf : session.stem(leaf)
        const s1 = session.apply(harness.simFoModX4Fn, cpuModelH)
        const s2 = session.apply(s1, modH)
        const s3 = session.apply(s2, optFlag)
        const x4 = decodeNat(session as unknown as Session<Tree>, s3 as unknown as Tree)
        return x4 > 0 ? Math.round((x4 / 4) * 100) / 100 : undefined
      } catch {
        return undefined
      }
    }

    // Deduplicate steps 1–3 of structural verification across `optimize = false` and `optimize = true` on `base`
    let baseCoreVerified = false
    const idRemapH = buildIdentityRemap(session, ext.optFoModH)
    const foBridgeCands: Array<{ cand: X86BridgeCandidate; isBase: boolean; simCycles: number }> = []

    for (const fc of foCands) {
      let tacticFoCertified = false
      if (opts.certify !== false && !fc.isCertifiedBase) {
        let vo = session.apply(harness.verifyOptModFn, ext.optFoModH)
        vo = session.apply(vo, fc.modH)
        vo = session.apply(vo, idRemapH)
        if (eq(vo, leaf)) tacticFoCertified = true
      }

      for (const optimize of [false, true] as const) {
        const label = `${fc.name}+${optimize ? "x86_opt" : "x86_raw"}`
        const art = compiler.compileFoModHandle(session, fc.modH, { optimize, tactic: label })
        const simCycles = scoreSim(fc.modH, optimize)
        let certName: string | undefined
        if (opts.certify !== false && fc.isCertifiedBase) {
          const cert = verifyX86StructuralDisp(session, harness, compiler, {
            entryHandle: specHandle,
            rawFoModH: ext.rawFoModH,
            optFoModH: ext.optFoModH,
            provenanceH: ext.provenanceH,
            bytes: art.bytes,
            tconsts: art.tconsts,
            optimized: optimize,
            preverifiedCore: baseCoreVerified,
          })
          if (cert.ok) {
            baseCoreVerified = true
            certName = cert.certName
          }
        } else if (opts.certify !== false && tacticFoCertified && baseCoreVerified) {
          const tvCert = verifyX86StructuralDisp(session, harness, compiler, {
            entryHandle: specHandle,
            rawFoModH: ext.rawFoModH,
            optFoModH: fc.modH,
            provenanceH: ext.provenanceH,
            bytes: art.bytes,
            tconsts: art.tconsts,
            optimized: optimize,
            preverifiedCore: true,
          })
          if (tvCert.ok) {
            certName = tvCert.certName
          }
        }
        foBridgeCands.push({
          cand: {
            label,
            code: art.viewCode,
            ...(certName ? { certName } : {}),
            ...(simCycles !== undefined ? { metrics: { x86SimCycles: simCycles } } : {}),
          },
          isBase: fc.isCertifiedBase,
          simCycles: simCycles ?? Number.POSITIVE_INFINITY,
        })
      }
    }

    // Optional calibrated OOO pre-filtering (keeps top-K by simulated cycles, always preserving certified base)
    let simPreFilteredCount = 0
    let selectedFoCands = foBridgeCands
    if (opts.simPreFilterTopK !== undefined && opts.simPreFilterTopK > 0 && foBridgeCands.length > opts.simPreFilterTopK) {
      const sorted = [...foBridgeCands].sort((a, b) => a.simCycles - b.simCycles)
      const keep = new Set(sorted.slice(0, opts.simPreFilterTopK))
      for (const item of foBridgeCands) {
        if (item.isBase && item.cand.certName) keep.add(item)
      }
      selectedFoCands = foBridgeCands.filter(x => keep.has(x))
      simPreFilteredCount = foBridgeCands.length - selectedFoCands.length
    }

    const bridgeCandidates: X86BridgeCandidate[] = selectedFoCands.map(x => x.cand)
    if (opts.extraBuggyCandidate) bridgeCandidates.push(opts.extraBuggyCandidate)
    if (opts.extraCandidates) bridgeCandidates.push(...opts.extraCandidates)

    // Representation-changing `Equiv` / `Transport.coe` / `DiffList` / `BinNat` views
    if (opts.extraReprViews && opts.extraReprViews.length > 0) {
      for (const rv of opts.extraReprViews) {
        const rvAbs = resolve(rv.viewFilePath)
        const rvMod = runNativeFile(fe, rvAbs, { raw: rv.raw ?? false })
        const rvArtH = rvMod.art as unknown as number
        const implTree = rvMod.exports.get(rv.implFnName)
        if (implTree === undefined) continue
        const implHandle = implTree as unknown as number
        const rvExt = compiler.extractFromModArt(session, rvArtH, rv.implFnName)
        if (!rvExt.ok) continue
        const rvArt = compiler.compileFoModHandle(session, rvExt.optFoModH, {
          optimize: true,
          tactic: rv.label,
        })
        const simCycles = scoreSim(rvExt.optFoModH, true)

        let equivHash: string | undefined
        if (rv.equivExportName) {
          const eqTree = rvMod.exports.get(rv.equivExportName)
          if (eqTree !== undefined) {
            equivHash = hashTreeHandle(session as unknown as Session<Tree>, eqTree)
          }
        }
        const codecNode: CodecNode = {
          kind: "codec",
          id: computeNodeId("codec:equiv", {
            fromType: rv.codec.fromType,
            toType: rv.codec.toType,
            equivName: rv.codec.equivName,
            ...(equivHash ? { equivHash } : {}),
            ...(rv.codec.fused ? { fused: true } : {}),
            ...(rv.codec.guardedOverflow ? { guardedOverflow: true } : {}),
          }),
          fromType: rv.codec.fromType,
          toType: rv.codec.toType,
          equivName: rv.codec.equivName,
          ...(equivHash ? { equivHash } : {}),
          ...(rv.codec.fused ? { fused: true } : {}),
          ...(rv.codec.guardedOverflow ? { guardedOverflow: true } : {}),
        }

        let certName: string | undefined
        if (opts.certify !== false) {
          const rvCert = verifyX86StructuralDisp(session, harness, compiler, {
            entryHandle: implHandle,
            rawFoModH: rvExt.rawFoModH,
            optFoModH: rvExt.optFoModH,
            provenanceH: rvExt.provenanceH,
            bytes: rvArt.bytes,
            tconsts: rvArt.tconsts,
            optimized: true,
          })
          if (rvCert.ok) {
            certName = rv.certName ? `${rv.certName}+${rvCert.certName}` : rvCert.certName
          }
        }
        bridgeCandidates.push({
          label: rv.label,
          code: rvArt.viewCode,
          codec: codecNode,
          ...(certName ? { certName } : {}),
          ...(simCycles !== undefined ? { metrics: { x86SimCycles: simCycles } } : {}),
        })
      }
    }

    // Guarded `Nat <-> U64` `"x86-64-word"` promotion lowered via `lib/x86/lower.disp`
    if (opts.tryWordU64) {
      const wordCand = tryBuildAutoWordU64Candidate(session, opts.fnName, compiler.repoRoot)
      if (wordCand) bridgeCandidates.push(wordCand)
    }

    const specNode = store.putTerm(session as unknown as Session<Tree>, specHandle as unknown as Tree, {
      label: opts.fnName,
    })

    const graphReport = runX86CandidatesIntoGraph(store, registry, session, {
      specName: opts.fnName,
      specNodeId: specNode.id,
      specMachineId: seeded.machines.dispMachine.id,
      x86MachineId: seeded.machines.dispX86Exec.id,
      execMachineId: seeded.machines.extX86Native.id,
      metaCheckerId: seeded.checkers.H_FULL.id,
      arity,
      candidates: bridgeCandidates,
      testTuples: opts.testTuples as unknown as readonly (readonly Tree[])[],
    })

    const certSet = new Set(graphReport.certifiedEdges)
    const summary: X86SelfImproveReport["candidates"] = []
    let bestLabel: string | null = null
    let bestBytes: number | null = null
    let bestCycles: number | null = null

    for (const edgeId of graphReport.survivingEdges) {
      const edge = store.getEdge(edgeId)
      if (!edge) continue
      const label = typeof edge.meta?.candidateLabel === "string" ? edge.meta.candidateLabel : edgeId.slice(0, 8)
      const viewNode = store.getNode(edge.src)
      const kind: "x86-64-tree" | "x86-64-word" =
        viewNode?.kind === "view_code" && (viewNode.code as { kind?: string })?.kind === "x86-64-word"
          ? "x86-64-word"
          : "x86-64-tree"
      const codecNode = edge.codecId ? store.getNode(edge.codecId) : undefined
      const equivName = codecNode?.kind === "codec" ? codecNode.equivName : undefined
      const bytes = edge.metrics?.x86Bytes ?? 0
      const x86Cycles = edge.metrics?.x86Cycles
      const x86SimCycles = edge.metrics?.x86SimCycles
      const jitNs = edge.metrics?.jitNs
      const certified = certSet.has(edgeId)
      summary.push({
        label,
        kind,
        bytes,
        x86Cycles,
        ...(x86SimCycles !== undefined ? { x86SimCycles } : {}),
        jitNs,
        certified,
        ...(equivName ? { equivName } : {}),
      })
      if (edgeId === graphReport.bestEdgeId) {
        bestLabel = label
        bestBytes = bytes
        bestCycles = x86Cycles ?? null
      }
    }

    return {
      specName: opts.fnName,
      specHandle,
      arity,
      graphReport,
      candidates: summary,
      bestLabel,
      bestBytes,
      bestCycles,
      simPreFilteredCount,
    }
  } finally {
    ownCompiler?.dispose()
  }
}

export interface X86CompiledDef {
  name: string
  sourcePath: string
  handle: number
  arity: number
  foModule: FoModule
  bytes: Uint8Array
  tconsts: number[]
  viewCode: X86ViewCode
  compileMs: number
  registered: boolean
  storedView?: StoredView<X86ViewCode>
}

/// Lift eligible first-order Disp definitions in `moduleFiles` to `FoModule`s, compile them to
/// native x86-64 via `createX86Compiler`, optionally persist them to `RefinementStore`, and
/// optionally register them as persistent native x86-64 morphisms on `session`.
export function compileDispFilesToX86Store(
  session: WasmEvalSession,
  moduleFiles: readonly string[],
  opts: {
    store?: RefinementStore
    graphStore?: GraphStore
    compiler?: X86NativeCompiler
    filterNames?: ReadonlySet<string>
    arities?: ReadonlyMap<string, number>
    raw?: boolean
    optimize?: boolean
    register?: boolean
    certKind?: CertKind
    certName?: string
    bootstrap?: boolean
    repoRoot?: string
  } = {},
): { compiled: X86CompiledDef[]; skipped: string[] } {
  const { compiled: foDefs, skipped } = autoCompileDispFiles(session, moduleFiles, {
    raw: opts.raw,
    filterNames: opts.filterNames,
    arities: opts.arities,
    graphStore: opts.graphStore,
  })

  const ownCompiler = opts.compiler ? null : createX86Compiler({
    bootstrap: opts.bootstrap,
    repoRoot: opts.repoRoot,
  })
  const compiler = opts.compiler ?? ownCompiler!
  const certKind: CertKind = opts.certKind ?? "bounded-exhaustive"

  try {
    const out: X86CompiledDef[] = []
    for (const def of foDefs) {
      const art = compiler.compileFoModule(session, def.foModule, { optimize: opts.optimize })
      let storedView: StoredView<X86ViewCode> | undefined
      if (opts.store) {
        storedView = recordX86View(opts.store, session, {
          specName: def.name,
          specHandle: def.handle,
          arity: def.arity,
          bytes: art.bytes,
          tconsts: art.tconsts,
          kind: "x86-64-tree",
          memWords: def.foModule.memWords,
          tactic: art.viewCode.tactic,
          cpuId: art.viewCode.cpuId,
          proof: {
            kind: certKind,
            ...(opts.certName ? { certName: opts.certName } : {}),
            verifiedByKernelHash: opts.store.kernelHash,
          },
        })
      }
      let registered = false
      if (opts.register && session.registerX86Morphism) {
        registered = session.registerX86Morphism(def.handle, art.bytes, art.tconsts, def.arity, {
          isTree: true,
          memWords: def.foModule.memWords ?? 0,
          certKind,
        })
      }
      out.push({
        name: def.name,
        sourcePath: def.sourcePath,
        handle: def.handle,
        arity: def.arity,
        foModule: def.foModule,
        bytes: art.bytes,
        tconsts: art.tconsts,
        viewCode: art.viewCode,
        compileMs: art.compileMs,
        registered,
        storedView,
      })
    }
    return { compiled: out, skipped }
  } finally {
    ownCompiler?.dispose()
  }
}
