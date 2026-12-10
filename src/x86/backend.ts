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
import {
  decodeNat,
  encodeStr,
  loadNativeFrontend,
  runNativeFile,
  type NativeFrontendRuntime,
} from "../frontend/native_driver.js"
import {
  decodeNatHandle,
  encodeNatHandle,
  type GraphStore,
  type HostRegistry,
  type OptimizeTermReport,
  type SeededRepoNodes,
} from "../graph/index.js"
import type { ViewMetrics, X86ViewCode } from "../graph/types.js"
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

interface CachedCertHarness {
  verifyCoreModTernary: string
  verifyOptModTernary: string
  cirCoreToTreeTernary: string
  proposeFoCandsTernary: string
}

const CERT_HARNESS_CACHE = new Map<string, CachedCertHarness>()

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
      const depAbs = resolve(dirname(abs), m[1]!)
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
  return hashDispCacheKey(repoRoot, "cert-harness", CERT_HARNESS_SEED_FILES)
}

interface DiskBootstrapCache {
  version: string
  key: string
  mode: "emit_fo_mod" | "two_pass"
  emitFoBytes?: string
  emitFoTconstsTernary?: string[]
  emitFoOptBytes?: string
  emitFoOptTconstsTernary?: string[]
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
  verifyCoreModTernary: string
  verifyOptModTernary: string
  cirCoreToTreeTernary: string
  proposeFoCandsTernary: string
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
    return {
      mode: "emit_fo_mod",
      emitFoBytes,
      emitFoTconstsTernary: parsed.emitFoTconstsTernary,
      emitFoOptBytes,
      emitFoOptTconstsTernary,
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
    opts?: { optimize?: boolean; memWords?: number; tactic?: string; cpuId?: string },
  ): X86CompiledArtifact
  compileFoModule(
    targetSession: WasmEvalSession,
    foMod: FoModule,
    opts?: { optimize?: boolean; tactic?: string; cpuId?: string },
  ): X86CompiledArtifact
  /// Run pure-Disp `lib/flywheel/core_extract.disp:core_extract_from_art_arity(art, fnName, optArity)` natively on x86-64.
  extractFromModArt(
    targetSession: WasmEvalSession,
    modArtHandle: number,
    fnName: string,
    arity?: number,
  ): { ok: true; rawFoModH: number; optFoModH: number; provenanceH: number; extractMs: number } | { ok: false; error: string }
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
        `_comp := x86_compile_fo_mod`,
        `_emit := x86_emit`,
      ].join("\n") + "\n",
      join(repoRoot, "_x86_interp_compiler.disp"),
      { session: interpSession as unknown as Session<Tree> },
    ) as unknown as Array<{ kind: string; name: string; tree: number }>
    interpEmitFoFn = items.find(i => i.kind === "Def" && i.name === "_emit_fo")?.tree ?? null
    interpEmitFoOptFn = items.find(i => i.kind === "Def" && i.name === "_emit_fo_opt")?.tree ?? null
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
    compOpts: { optimize?: boolean; memWords?: number; tactic?: string; cpuId?: string } = {},
  ): X86CompiledArtifact => {
    const t0 = performance.now()
    const wantOpt = Boolean(compOpts.optimize)
    const cpuId = compOpts.cpuId ?? targetSession.x86CpuInfo?.()?.cpuId

    if (cached && targetSession.x86Supported?.()) {
      if (wantOpt) {
        const optBin = ensureStage1EmitFoOpt(repoRoot, cached)
        if (optBin) {
          const s1Tconsts = optBin.tconstsTernary.map(t => targetSession.loadTernary(t))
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
            memWords: compOpts.memWords,
            tactic: compOpts.tactic ?? "fo_x86:emit_fo_mod_opt",
            cpuId,
          })
          return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: true, optimized: true }
        }
      }

      if (cached.mode === "emit_fo_mod" && cached.emitFoBytes && cached.emitFoTconstsTernary) {
        const s1Tconsts = cached.emitFoTconstsTernary.map(t => targetSession.loadTernary(t))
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
          memWords: compOpts.memWords,
          tactic: compOpts.tactic ?? "fo_x86:emit_fo_mod",
          cpuId,
        })
        return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: true, optimized: false }
      }

      if (cached.compBytes && cached.compTconstsTernary && cached.emitBytes && cached.emitTconstsTernary) {
        const cTconsts = cached.compTconstsTernary.map(t => targetSession.loadTernary(t))
        const eTconsts = cached.emitTconstsTernary.map(t => targetSession.loadTernary(t))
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
          memWords: compOpts.memWords,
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
    if (wantOpt && interpEmitFoOptFn !== null) {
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
      memWords: compOpts.memWords,
      tactic: compOpts.tactic ?? (didOpt ? "fo_x86:emit_fo_mod_opt:interp" : "fo_x86:interpreted"),
      cpuId,
    })
    return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: false, optimized: didOpt }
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
          const tconsts = extBin.tconstsTernary.map(t => targetSession.loadTernary(t))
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

    dispose() {
      interpSession?.dispose()
      interpSession = null
    },
  }
}

// ---- CompCert-Style Zero-Trust Structural Certification for `FO_IR -> x86-64` ----

export interface X86CertHarness {
  verifyCoreModFn: number
  verifyOptModFn: number
  cirCoreToTreeFn: number
  proposeFoCandsFn: number
}

/// Load the kernel-checked structural verifiers (`Fo.verify_core_mod`, `Fo.verify_opt_mod`),
/// pure-Disp `cir_core_to_tree`, and `fw_propose_fo_candidates` into `session`
/// (cached per process and on disk under `.disp-cache/x86-bootstrap/cert-harness-<sha>.json`
/// unless `opts.forceCold`, `opts.verifyReplay`, `DISP_VERIFY_REPLAY=1`, or `DISP_X86_CACHE=0`).
export function loadX86CertHarness(
  session: WasmEvalSession,
  repoRoot: string = DEFAULT_ROOT,
  opts: { forceCold?: boolean; verifyReplay?: boolean } = {},
): X86CertHarness {
  const key = resolve(repoRoot)
  const replay = Boolean(opts.verifyReplay) || process.env.DISP_VERIFY_REPLAY === "1"
  const allowMemRead = !opts.forceCold && !replay
  const allowDiskRead = !opts.forceCold && !replay && x86DiskCacheEnabled()
  const allowDiskWrite = !replay && x86DiskCacheEnabled()

  if (allowMemRead) {
    const hit = CERT_HARNESS_CACHE.get(key)
    if (hit) {
      return {
        verifyCoreModFn: session.loadTernary(hit.verifyCoreModTernary),
        verifyOptModFn: session.loadTernary(hit.verifyOptModTernary),
        cirCoreToTreeFn: session.loadTernary(hit.cirCoreToTreeTernary),
        proposeFoCandsFn: session.loadTernary(hit.proposeFoCandsTernary),
      }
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
      && typeof parsed.verifyCoreModTernary === "string" && parsed.verifyCoreModTernary.length > 0
      && typeof parsed.verifyOptModTernary === "string" && parsed.verifyOptModTernary.length > 0
      && typeof parsed.cirCoreToTreeTernary === "string" && parsed.cirCoreToTreeTernary.length > 0
      && typeof parsed.proposeFoCandsTernary === "string" && parsed.proposeFoCandsTernary.length > 0
    ) {
      try {
        const harness: X86CertHarness = {
          verifyCoreModFn: session.loadTernary(parsed.verifyCoreModTernary),
          verifyOptModFn: session.loadTernary(parsed.verifyOptModTernary),
          cirCoreToTreeFn: session.loadTernary(parsed.cirCoreToTreeTernary),
          proposeFoCandsFn: session.loadTernary(parsed.proposeFoCandsTernary),
        }
        CERT_HARNESS_CACHE.set(key, {
          verifyCoreModTernary: parsed.verifyCoreModTernary,
          verifyOptModTernary: parsed.verifyOptModTernary,
          cirCoreToTreeTernary: parsed.cirCoreToTreeTernary,
          proposeFoCandsTernary: parsed.proposeFoCandsTernary,
        })
        return harness
      } catch {
        // Corrupt ternary payload on disk — fall through and rebuild via kernel-checked `parseProgram`
      }
    }
  }

  const decls = parseProgram(
    [
      `open use "${join(key, "lib/wasm/fo_compiler.disp")}"`,
      `open use raw "${join(key, "lib/frontend/bracket.disp")}"`,
      `open use raw "${join(key, "lib/flywheel/tactics.disp")}"`,
      `_verify_core_mod := Fo.verify_core_mod`,
      `_verify_opt_mod := Fo.verify_opt_mod`,
      `_cir_core_to_tree := cir_core_to_tree`,
      `_propose_fo_cands := fw_propose_fo_candidates`,
    ].join("\n") + "\n",
    join(key, "_x86_cert_harness.disp"),
    { session: session as unknown as Session<Tree>, verifyReplay: replay },
  ) as unknown as Array<{ kind: string; name: string; tree: number }>
  const by = new Map(decls.filter(d => d.kind === "Def").map(d => [d.name, d.tree]))
  const harness: X86CertHarness = {
    verifyCoreModFn: by.get("_verify_core_mod")!,
    verifyOptModFn: by.get("_verify_opt_mod")!,
    cirCoreToTreeFn: by.get("_cir_core_to_tree")!,
    proposeFoCandsFn: by.get("_propose_fo_cands")!,
  }
  const serialized: CachedCertHarness = {
    verifyCoreModTernary: session.dumpTernary(harness.verifyCoreModFn),
    verifyOptModTernary: session.dumpTernary(harness.verifyOptModFn),
    cirCoreToTreeTernary: session.dumpTernary(harness.cirCoreToTreeFn),
    proposeFoCandsTernary: session.dumpTernary(harness.proposeFoCandsFn),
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
  return harness
}

export interface X86StructuralCertResult {
  ok: boolean
  stage:
    | "ok"
    | "malformed-provenance"
    | "cir-core-to-tree-mismatch"
    | "verify-core-mod"
    | "verify-opt-mod"
    | "x86-emit-mismatch"
  certKind?: CertKind
  certName?: string
  ms: number
}

/// CompCert-style O(|AST|) zero-trust structural certification for any x86-64 view derived from
/// pure-Disp `core_extract_from_art`:
///   1. Re-verifies `cir_core_to_tree(entryCir) === entryHandle` and every `(h, cir)` in `known_map`.
///   2. Runs kernel-proved `Fo.verify_core_mod` (19 proved extraction rules).
///   3. Runs kernel-proved `Fo.verify_opt_mod` (6 proved FO_IR optimization rules).
///   4. Re-emits `(bytes, tconsts)` via `x86_emit_fo_mod` / `x86_emit_fo_mod_opt` and verifies
///      exact bit-for-bit machine-code & `tconsts` identity!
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
  },
): X86StructuralCertResult {
  const t0 = performance.now()
  const leaf = session.leaf()
  const eq = (a: number, b: number) =>
    session.equal ? session.equal(a, b) : session.dumpTernary(a) === session.dumpTernary(b)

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
  let vo = session.apply(harness.verifyOptModFn, opts.rawFoModH)
  vo = session.apply(vo, opts.optFoModH)
  vo = session.apply(vo, remapH)
  if (!eq(vo, leaf)) {
    return { ok: false, stage: "verify-opt-mod", ms: performance.now() - t0 }
  }

  // 4. Exact bit-for-bit agreement with pure-Disp `x86_emit_fo_mod` / `x86_emit_fo_mod_opt`
  const ref = compiler.compileFoModHandle(session, opts.optFoModH, { optimize: Boolean(opts.optimized) })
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
    certName: opts.optimized ? "lib/x86/proofs.disp:x86_structural_opt_v1" : "lib/x86/proofs.disp:x86_structural_v1",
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
        const r = session.x86ExecTreeBytes!(opts.bytes, [...tconsts], [...tuple])
        if (r.status !== 0) {
          throw new Error(`recordX86View(${opts.specName}): x86 tree trapped on tuple #${i} (status=${r.status})`)
        }
        const eq = session.equal
          ? session.equal(r.valueHandle, expected)
          : session.dumpTernary(r.valueHandle) === session.dumpTernary(expected)
        if (!eq) {
          throw new Error(`recordX86View(${opts.specName}): x86 tree output mismatch on tuple #${i}`)
        }
        totalNs += r.execNs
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
  const fe = opts.frontend ?? loadNativeFrontend(session as unknown as Session<Tree>, { accelerateWasm: false, accelerateX86: false })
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
      const art = compiler.compileFoModHandle(session, ext.optFoModH, { optimize: opts.optimize ?? true })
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

export interface X86SelfImproveReport {
  specName: string
  specHandle: number
  arity: number
  graphReport: OptimizeTermReport
  candidates: Array<{
    label: string
    bytes: number
    x86Cycles?: number
    jitNs?: number
    certified: boolean
  }>
  bestLabel: string | null
  bestBytes: number | null
  bestCycles: number | null
}

/// Run an end-to-end pure-Disp self-improvement tournament for `fnName` in `filePath`:
///   1. Extract `FoMod` + provenance purely in Disp (`frontend.disp` -> `core_extract.disp`).
///   2. Propose FO_IR tactics via `lib/flywheel/tactics.disp:fw_propose_fo_candidates`.
///   3. Compile each unique FO candidate with BOTH `x86_emit_fo_mod` and `x86_emit_fo_mod_opt`.
///   4. Structurally certify (`verifyX86StructuralDisp`) and race every candidate in `GraphStore`
///      via `runX86CandidatesIntoGraph` (Red-team falsification + Blue-team certification +
///      real hardware `x86BenchTreeCycles` cycle measurements on silicon).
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
}): X86SelfImproveReport {
  const { store, registry, seeded, session } = opts
  const ownCompiler = opts.compiler ? null : createX86Compiler({ bootstrap: true })
  const compiler = opts.compiler ?? ownCompiler!
  const fe = opts.frontend ?? loadNativeFrontend(session as unknown as Session<Tree>, { accelerateWasm: false, accelerateX86: false })
  const harness = opts.certHarness ?? loadX86CertHarness(session, compiler.repoRoot)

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

    const bridgeCandidates: X86BridgeCandidate[] = []
    if (opts.extraBuggyCandidate) bridgeCandidates.push(opts.extraBuggyCandidate)

    for (const fc of foCands) {
      for (const optimize of [false, true] as const) {
        const label = `${fc.name}+${optimize ? "x86_opt" : "x86_raw"}`
        const art = compiler.compileFoModHandle(session, fc.modH, { optimize, tactic: label })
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
          })
          if (cert.ok) certName = cert.certName
        }
        bridgeCandidates.push({
          label,
          code: art.viewCode,
          ...(certName ? { certName } : {}),
        })
      }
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
      const bytes = edge.metrics?.x86Bytes ?? 0
      const x86Cycles = edge.metrics?.x86Cycles
      const jitNs = edge.metrics?.jitNs
      const certified = certSet.has(edgeId)
      summary.push({ label, bytes, x86Cycles, jitNs, certified })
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
