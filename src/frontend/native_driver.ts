// Phase D-3: Thin Host I/O Trampoline for the Native Disp Frontend (`lib/frontend/frontend.disp`).
//
// Zero parsing, zero expression elaboration, zero bracket abstraction, and zero scope/guard
// logic live here — ALL of that runs natively inside Disp (`lib/frontend/{cir,bracket,readback,
// expr,parse,state,module}.disp`), optionally accelerated by kernel-certified WebAssembly views
// on `wasm-eval`.
//
// This module only bridges host filesystem I/O (`NeedFile`), optional kernel verification
// batches (`NeedVerify`), and handle-to-JS decoding for `src/run.ts --frontend=native` and
// `scripts/bootstrap-frontend.ts`.

import { existsSync, readFileSync } from "node:fs"
import { dirname, join, resolve as pathResolve } from "node:path"
import { fileURLToPath } from "node:url"
import type { Tree } from "../eval/eager.js"
import type { Session, Budget } from "../eval/types.js"
import type { Decl } from "../elab/driver.js"
import { parseProgram } from "../compile.js"
import { B } from "../elab/state.js"
import { dumpTreeDag, loadTreeDag, type TreeConstPayload } from "../eval/wasm-ast.js"
import type { WasmEvalSession } from "../eval/wasm-eval.js"
import {
  compileDispFilesToX86Store,
  getX86BootstrapCacheKey,
  hashDispCacheKey,
  readX86DiskCacheJson,
  writeX86DiskCacheJson,
  x86CacheDir,
  x86CacheSchemaVersion,
  x86DiskCacheEnabled,
} from "../x86/backend.js"
import { autoCompileDispFiles } from "../../evaluators/wasm-eval/flywheel/auto-compile.js"
import { decodeDispCst, type CstGreenNode, type CstGreenTok } from "../graph/cst_codec.js"

const DEFAULT_ROOT = pathResolve(dirname(fileURLToPath(import.meta.url)), "..", "..")
const FRONTEND_BARREL = join(DEFAULT_ROOT, "lib", "frontend", "frontend.disp")
const HOT_WASM_FNS = [
  "cir_core_to_tree",
  "abstract_face",
  "elab_expr_to_tree",
  "disp_lex",
  "parse_disp_tokens",
  "parse_disp_source",
  "pretty_front_items",
  "front_start_items",
  "front_start_source",
  "front_step",
  "front_supply_module",
]
const FRONTEND_X86_SEED_FILES = [
  "lib/frontend/cir.disp",
  "lib/frontend/bracket.disp",
  "lib/frontend/readback.disp",
  "lib/frontend/expr.disp",
  "lib/frontend/pretty.disp",
  "lib/frontend/parse.disp",
  "lib/frontend/state.disp",
  "lib/frontend/module.disp",
  "lib/frontend/desugar.disp",
  "lib/frontend/desugar_mutual.disp",
  "lib/frontend/frontend.disp",
] as const

interface DiskFrontendX86Entry {
  name: string
  specTernary?: string
  specDag?: TreeConstPayload
  bytesB64: string
  tconstsTernary?: string[]
  tconstsDag?: TreeConstPayload
  arity: number
  memWords?: number
}

interface DiskFrontendX86Cache {
  version: string
  key: string
  views: DiskFrontendX86Entry[]
  frontendExportNames?: string[]
  exportsDag?: TreeConstPayload
}

interface DiskFrontendBarrelCache {
  version: string
  key: string
  frontendExportNames: string[]
  exportsDag: TreeConstPayload
}

const FRONTEND_X86_MEM_CACHE = new Map<string, DiskFrontendX86Cache>()
const FRONTEND_BARREL_MEM_CACHE = new Map<string, DiskFrontendBarrelCache>()

/// Clear in-process native frontend x86/barrel hydration caches.
export function clearNativeFrontendCache(): void {
  FRONTEND_X86_MEM_CACHE.clear()
  FRONTEND_BARREL_MEM_CACHE.clear()
}

// ---- 1. Backend-independent Session tree codecs (works on wasm-eval, rust-eager, and JS eager)

const stepBudget = (): Budget => B()

function classifyTree(S: Session<Tree>, h: Tree) {
  if (S.classify) return S.classify(h)
  const t = h as unknown as { tag: string; child?: Tree; a?: Tree; b?: Tree }
  if (t.tag === "leaf") return { tag: "leaf" as const }
  if (t.tag === "stem") return { tag: "stem" as const, child: t.child! }
  return { tag: "fork" as const, left: t.a!, right: t.b! }
}

function treeEq(S: Session<Tree>, a: Tree, b: Tree): boolean {
  if (S.equal) return S.equal(a, b)
  return S.dumpTernary(a) === S.dumpTernary(b)
}

export function encodeNat(S: Session<Tree>, n: number): Tree {
  const leaf = S.leaf()
  let acc = leaf
  for (let i = 0; i < n; i++) acc = S.fork(leaf, acc)
  return acc
}

export function decodeNat(S: Session<Tree>, h: Tree): number {
  let n = 0
  let cur = h
  while (true) {
    const c = classifyTree(S, cur)
    if (c.tag === "leaf") return n
    if (c.tag === "fork") { n++; cur = c.right; continue }
    throw new Error(`decodeNat: expected Disp Nat (leaf/fork), got ${c.tag}`)
  }
}

export function encodeBool(S: Session<Tree>, b: boolean): Tree {
  // Disp Bool polarity (`lib/prelude.disp`): true = leaf, false = stem(leaf).
  return b ? S.leaf() : S.stem(S.leaf())
}

export function decodeBool(S: Session<Tree>, h: Tree): boolean {
  const c = classifyTree(S, h)
  return c.tag === "leaf"
}

export function encodePair(S: Session<Tree>, a: Tree, b: Tree): Tree {
  return S.fork(a, b)
}

export function decodePair(S: Session<Tree>, h: Tree): [Tree, Tree] {
  const c = classifyTree(S, h)
  if (c.tag !== "fork") throw new Error(`decodePair: expected fork, got ${c.tag}`)
  return [c.left, c.right]
}

export function encodeList(S: Session<Tree>, items: Tree[]): Tree {
  let acc = S.leaf()
  for (let i = items.length - 1; i >= 0; i--) acc = S.fork(items[i], acc)
  return acc
}

export function decodeList(S: Session<Tree>, h: Tree): Tree[] {
  const out: Tree[] = []
  let cur = h
  while (true) {
    const c = classifyTree(S, cur)
    if (c.tag === "leaf") return out
    if (c.tag === "fork") { out.push(c.left); cur = c.right; continue }
    throw new Error(`decodeList: expected nil/cons, got ${c.tag}`)
  }
}

export function encodeStr(S: Session<Tree>, s: string): Tree {
  const cps: Tree[] = []
  for (const ch of s) cps.push(encodeNat(S, ch.codePointAt(0)!))
  return encodeList(S, cps)
}

export function decodeStr(S: Session<Tree>, h: Tree): string {
  const cps = decodeList(S, h).map(ch => decodeNat(S, ch))
  return String.fromCodePoint(...cps)
}

function app1(S: Session<Tree>, f: Tree, a: Tree): Tree {
  return S.apply(f, a, stepBudget())
}

function app2(S: Session<Tree>, f: Tree, a: Tree, b: Tree): Tree {
  return S.apply(S.apply(f, a, stepBudget()), b, stepBudget())
}

function app3(S: Session<Tree>, f: Tree, a: Tree, b: Tree, c: Tree): Tree {
  return S.apply(S.apply(S.apply(f, a, stepBudget()), b, stepBudget()), c, stepBudget())
}

function app5(S: Session<Tree>, f: Tree, a: Tree, b: Tree, c: Tree, d: Tree, e: Tree): Tree {
  return app2(S, app3(S, f, a, b, c), d, e)
}

// ---- 2. Native Frontend Runtime (Stage-0 loaded or Stage-N self-hosted!)

export interface NativeFrontendHandles {
  mk_front_config: Tree
  front_start_items: Tree
  front_start_source: Tree
  front_step: Tree
  front_supply_module: Tree
  front_verify_ok: Tree
  art_exports: Tree
  art_tests: Tree
  art_deltas: Tree
  art_core_map?: Tree
  parse_disp_tokens: Tree
  parse_disp_surface_tokens: Tree
  parse_disp_surface: Tree
  parse_disp_source: Tree
  desugar_front_items: Tree
  pretty_front_items: Tree
  elab_expr_to_tree: Tree
  cir_core_to_tree: Tree
  abstract_face: Tree
  scan_givens: Tree
}

export interface NativeFrontendRuntime {
  session: Session<Tree>
  handles: NativeFrontendHandles
  /** All exported definitions from `lib/frontend/frontend.disp` (or Stage-N equivalent). */
  exports: Map<string, Tree>
  /** Names of functions accelerated via Wasm morphisms (when `accelerateWasm` is enabled). */
  accelerated: string[]
  /** Shared per-runtime host module artifact cache keyed by `(absPath, raw, fillsKey)`. */
  moduleCache: Map<string, Tree>
}

const REQUIRED_EXPORTS: Exclude<keyof NativeFrontendHandles, "art_core_map">[] = [
  "mk_front_config",
  "front_start_items",
  "front_start_source",
  "front_step",
  "front_supply_module",
  "front_verify_ok",
  "art_exports",
  "art_tests",
  "art_deltas",
  "parse_disp_tokens",
  "parse_disp_surface_tokens",
  "parse_disp_surface",
  "parse_disp_source",
  "desugar_front_items",
  "pretty_front_items",
  "elab_expr_to_tree",
  "cir_core_to_tree",
  "abstract_face",
  "scan_givens",
]

export function createNativeFrontendFromExports(
  session: Session<Tree>,
  exportsMap: Map<string, Tree>,
  accelerated: string[] = [],
): NativeFrontendRuntime {
  const handles = {} as NativeFrontendHandles
  for (const k of REQUIRED_EXPORTS) {
    const h = exportsMap.get(k)
    if (h === undefined) throw new Error(`native frontend missing required export '${k}'`)
    handles[k] = h
  }
  const coreMapH = exportsMap.get("art_core_map")
  if (coreMapH !== undefined) handles.art_core_map = coreMapH
  return { session, handles, exports: new Map(exportsMap), accelerated, moduleCache: new Map() }
}

export interface LoadNativeFrontendOptions {
  /** Compile hot `lib/frontend/` exports to Wasm-0/1 morphisms when running on `wasm-eval` (default: `!accelerateX86`). */
  accelerateWasm?: boolean
  /** Compile hot `lib/frontend/` exports directly to native x86-64 morphisms via `lib/x86/fo_x86.disp` (zero Cranelift). */
  accelerateX86?: boolean
  /** Path to `lib/frontend/frontend.disp` (defaults to repo barrel). */
  barrelPath?: string
  /** Bypass in-memory & disk caches for fresh compilation (still updates disk cache unless `DISP_X86_CACHE=0`). */
  forceCold?: boolean
}

function hydrateExportsFromDag(
  session: Session<Tree>,
  names: readonly string[],
  dag: TreeConstPayload,
): Map<string, Tree> | null {
  try {
    const listT = loadTreeDag(session, dag, session.leaf())
    const items = decodeList(session, listT)
    if (items.length !== names.length) return null
    const exportsMap = new Map<string, Tree>()
    for (let i = 0; i < names.length; i++) {
      exportsMap.set(names[i]!, items[i]!)
    }
    return exportsMap
  } catch {
    return null
  }
}

function dumpExportsToDag(
  session: Session<Tree>,
  exportsMap: Map<string, Tree>,
): { frontendExportNames: string[]; exportsDag: TreeConstPayload } | null {
  if (typeof session.classify !== "function") return null
  try {
    const frontendExportNames = [...exportsMap.keys()]
    const listT = encodeList(session, frontendExportNames.map(nm => exportsMap.get(nm)!))
    const exportsDag = dumpTreeDag(session, listT, 0)
    return { frontendExportNames, exportsDag }
  } catch {
    return null
  }
}

const MAX_INLINE_TERNARY_CHARS = 65_536

function isValidFrontendX86Cache(v: DiskFrontendX86Cache | null, expectedKey: string): v is DiskFrontendX86Cache {
  if (!v || v.version !== x86CacheSchemaVersion() || v.key !== expectedKey || !Array.isArray(v.views) || v.views.length === 0) {
    return false
  }
  return v.views.every(
    entry =>
      entry
      && typeof entry.name === "string"
      && (typeof entry.specTernary === "string" || (entry.specDag !== undefined && typeof entry.specDag === "object"))
      && typeof entry.bytesB64 === "string"
      && entry.bytesB64.length > 0
      && (
        (Array.isArray(entry.tconstsTernary) && entry.tconstsTernary.every(t => typeof t === "string"))
        || (entry.tconstsDag !== undefined && typeof entry.tconstsDag === "object")
      )
      && typeof entry.arity === "number",
  )
}

/**
 * Load Stage-0 of the native Disp frontend (`lib/frontend/frontend.disp`) into `session`.
 * When `session` is a `wasm-eval` session and `accelerateX86` or `accelerateWasm` is enabled,
 * compiles the hot first-order frontend entrypoints and registers them as persistent native
 * x86-64 or Wasm morphisms so Stage-1 / Stage-2 self-compilation runs at native speed.
 */
export function loadNativeFrontend(
  session: Session<Tree>,
  opts: LoadNativeFrontendOptions = {},
): NativeFrontendRuntime {
  const barrel = opts.barrelPath ? pathResolve(opts.barrelPath) : FRONTEND_BARREL
  const isDefaultBarrel = barrel === FRONTEND_BARREL
  const accelerated: string[] = []
  const wantX86 = opts.accelerateX86 ?? false
  const wantWasm = opts.accelerateWasm ?? !wantX86
  const forceCold = opts.forceCold ?? false
  const allowDisk = x86DiskCacheEnabled() && process.env.DISP_VERIFY_REPLAY !== "1"
  const allowCacheRead = !forceCold && allowDisk
  const hotFiles = [
    "lib/frontend/cir.disp",
    "lib/frontend/bracket.disp",
    "lib/frontend/readback.disp",
    "lib/frontend/expr.disp",
    "lib/frontend/pretty.disp",
    "lib/frontend/parse.disp",
    "lib/frontend/module.disp",
  ].map(f => join(DEFAULT_ROOT, f))

  // Compile hot first-order entrypoints FIRST (before `parseProgram(barrel)` populates
  // the session module cache, which would otherwise skip `onItem` callbacks).
  if (wantX86 && "registerX86Morphism" in session) {
    const wasmSess = session as unknown as WasmEvalSession
    if (!wasmSess.strictKernel && wasmSess.x86Supported?.()) {
      const feX86Key = hashDispCacheKey(DEFAULT_ROOT, "frontend-x86", FRONTEND_X86_SEED_FILES, [
        getX86BootstrapCacheKey(DEFAULT_ROOT),
        HOT_WASM_FNS.join(","),
      ])
      const cachePath = join(x86CacheDir(DEFAULT_ROOT), `frontend-x86-${feX86Key}.json`)

      let hydratedFromCache = false
      if (allowCacheRead) {
        const memHit = FRONTEND_X86_MEM_CACHE.get(feX86Key) ?? null
        const candidate = memHit ?? readX86DiskCacheJson<DiskFrontendX86Cache>(cachePath)
        if (isValidFrontendX86Cache(candidate, feX86Key)) {
          try {
            const regNames: string[] = []
            for (const view of candidate.views) {
              const specHandle = view.specTernary !== undefined
                ? wasmSess.loadTernary(view.specTernary)
                : loadTreeDag(wasmSess, view.specDag!, wasmSess.leaf())
              const buf = Buffer.from(view.bytesB64, "base64")
              const bytes = new Uint8Array(buf.buffer, buf.byteOffset, buf.byteLength)
              const tconsts = view.tconstsDag
                ? decodeList(session, loadTreeDag(wasmSess, view.tconstsDag, wasmSess.leaf()) as unknown as Tree).map(
                    t => t as unknown as number,
                  )
                : (view.tconstsTernary ?? []).map(t => wasmSess.loadTernary(t))
              const ok = wasmSess.registerX86Morphism!(specHandle, bytes, tconsts, view.arity, {
                isTree: true,
                memWords: view.memWords ?? 0,
                certKind: "bounded-exhaustive",
              })
              if (ok) regNames.push(`${view.name}@x86`)
            }
            if (regNames.length > 0) {
              accelerated.push(...regNames)
              hydratedFromCache = true
              if (!memHit) FRONTEND_X86_MEM_CACHE.set(feX86Key, candidate)
              if (isDefaultBarrel && candidate.frontendExportNames && candidate.exportsDag) {
                const exportsMap = hydrateExportsFromDag(session, candidate.frontendExportNames, candidate.exportsDag)
                if (exportsMap) {
                  return createNativeFrontendFromExports(session, exportsMap, accelerated)
                }
              }
            }
          } catch {
            // Corrupt cache entry — fall back to fresh compilation
            accelerated.length = 0
            hydratedFromCache = false
          }
        }
      }

      if (!hydratedFromCache) {
        const compiled = compileDispFilesToX86Store(wasmSess, hotFiles, {
          raw: true,
          filterNames: new Set(HOT_WASM_FNS),
          register: true,
          certKind: "bounded-exhaustive",
          repoRoot: DEFAULT_ROOT,
        })
        const views: DiskFrontendX86Entry[] = []
        for (const fn of compiled.compiled) {
          if (!fn.registered) continue
          accelerated.push(`${fn.name}@x86`)
          const specPacked = dumpTreeDag(wasmSess, fn.handle, MAX_INLINE_TERNARY_CHARS)
          const rawTconstsTernary = fn.viewCode.tconstsTernary ?? []
          let tconstsLen = 0
          for (const s of rawTconstsTernary) tconstsLen += s.length
          const useTconstsDag = fn.tconsts.length > 0 && tconstsLen > MAX_INLINE_TERNARY_CHARS
          const tconstsDag = useTconstsDag
            ? dumpTreeDag(
                wasmSess,
                encodeList(session, fn.tconsts as unknown as Tree[]) as unknown as number,
                0,
              )
            : undefined
          views.push({
            name: fn.name,
            ...(specPacked.ternary !== undefined ? { specTernary: specPacked.ternary } : { specDag: specPacked }),
            bytesB64: fn.viewCode.bytesB64,
            ...(tconstsDag ? { tconstsDag } : { tconstsTernary: rawTconstsTernary }),
            arity: fn.arity,
            ...(fn.viewCode.memWords ? { memWords: fn.viewCode.memWords } : {}),
          })
        }

        const src = readFileSync(barrel, "utf-8")
        const decls = parseProgram(src, barrel, { session })
        const exportsMap = new Map<string, Tree>()
        for (const d of decls) {
          if (d.kind === "Def") exportsMap.set(d.name, d.tree)
        }
        if (allowDisk && views.length > 0) {
          const packed = isDefaultBarrel ? dumpExportsToDag(session, exportsMap) : null
          const payload: DiskFrontendX86Cache = {
            version: x86CacheSchemaVersion(),
            key: feX86Key,
            views,
            ...(packed ? { frontendExportNames: packed.frontendExportNames, exportsDag: packed.exportsDag } : {}),
          }
          FRONTEND_X86_MEM_CACHE.set(feX86Key, payload)
          writeX86DiskCacheJson(cachePath, payload)
        }
        return createNativeFrontendFromExports(session, exportsMap, accelerated)
      }
    }
  } else if (wantWasm && "registerWasmMorphism" in session) {
    const wasmSess = session as unknown as WasmEvalSession
    if (!wasmSess.strictKernel) {
      const compiled = autoCompileDispFiles(
        wasmSess,
        hotFiles,
        {
          raw: true,
          filterNames: new Set(HOT_WASM_FNS),
        },
      )
      for (const fn of compiled.compiled) {
        const ok = wasmSess.registerWasmMorphism(
          fn.handle,
          fn.progHandle,
          fn.arity,
          "bounded-exhaustive",
        )
        if (ok) accelerated.push(fn.name)
      }
    }
  } else if (isDefaultBarrel && !wantX86 && !wantWasm) {
    const barrelKey = hashDispCacheKey(DEFAULT_ROOT, "frontend-barrel", FRONTEND_X86_SEED_FILES)
    const barrelCachePath = join(x86CacheDir(DEFAULT_ROOT), `frontend-barrel-${barrelKey}.json`)
    if (allowCacheRead) {
      const memHit = FRONTEND_BARREL_MEM_CACHE.get(barrelKey) ?? null
      const candidate = memHit ?? readX86DiskCacheJson<DiskFrontendBarrelCache>(barrelCachePath)
      if (
        candidate
        && candidate.version === x86CacheSchemaVersion()
        && candidate.key === barrelKey
        && Array.isArray(candidate.frontendExportNames)
        && candidate.exportsDag
      ) {
        const exportsMap = hydrateExportsFromDag(session, candidate.frontendExportNames, candidate.exportsDag)
        if (exportsMap) {
          if (!memHit) FRONTEND_BARREL_MEM_CACHE.set(barrelKey, candidate)
          return createNativeFrontendFromExports(session, exportsMap, accelerated)
        }
      }
    }
    const src = readFileSync(barrel, "utf-8")
    const decls = parseProgram(src, barrel, { session })
    const exportsMap = new Map<string, Tree>()
    for (const d of decls) {
      if (d.kind === "Def") exportsMap.set(d.name, d.tree)
    }
    if (allowDisk) {
      const packed = dumpExportsToDag(session, exportsMap)
      if (packed) {
        const payload: DiskFrontendBarrelCache = {
          version: x86CacheSchemaVersion(),
          key: barrelKey,
          frontendExportNames: packed.frontendExportNames,
          exportsDag: packed.exportsDag,
        }
        FRONTEND_BARREL_MEM_CACHE.set(barrelKey, payload)
        writeX86DiskCacheJson(barrelCachePath, payload)
      }
    }
    return createNativeFrontendFromExports(session, exportsMap, accelerated)
  }

  const src = readFileSync(barrel, "utf-8")
  const decls = parseProgram(src, barrel, { session })
  const exportsMap = new Map<string, Tree>()
  for (const d of decls) {
    if (d.kind === "Def") exportsMap.set(d.name, d.tree)
  }

  return createNativeFrontendFromExports(session, exportsMap, accelerated)
}

// ---- 3. Pull-Driven Host Trampoline (`runNativeSource` / `runNativeFile`)

export interface NativeRunOptions {
  raw?: boolean
  /** Optional explicit functor fills as a pre-encoded Disp `List(Pair(String, Tree))`. */
  fillsTree?: Tree
  /** Optional explicit functor fills as a JS Map. */
  fills?: Map<string, Tree>
  /** Functor abstract face mode (bare `use` on a given-bearing module). */
  isAbstract?: boolean
  /** Active import stack (canonical paths) for cycle detection. */
  importStack?: string[]
  /** Optional verification callback invoked on `NeedVerify(batch)`. */
  onVerify?: (batch: Array<{ name: string; value: Tree; type: Tree }>) => void
  /** Optional progress callback invoked on each `EmitItem`. */
  onStep?: (tag: string, detail: Tree) => void
  /** Bypass the runtime's shared module cache for the root file (default: false). */
  bypassCache?: boolean
  /** Optional `DISPCST1` binary loader hook; when returning bytes for `absPath`, skips reading/re-lexing `.disp` text. */
  readDispCst?: (absPath: string) => Uint8Array | undefined
  /** Skip Stream 4 trivia decoding when loading via `readDispCst` (default: false to preserve newline guards). */
  skipCstTrivia?: boolean
}

export interface NativeModuleResult {
  /** Raw `ModArt` Disp tree handle (suitable for `front_supply_module`). */
  art: Tree
  /** Exported bindings in declaration order (deduplicated, latest wins). */
  exports: Map<string, Tree>
  /** Evaluated `(lhs, rhs)` test pairs. */
  tests: Array<{ lhs: Tree; rhs: Tree }>
  /** Converted `Decl[]` matching `src/elab/driver.ts` (`Def` + `Test`). */
  decls: Decl[]
  /** Number of `front_step` transitions executed. */
  steps: number
  /** Number of `NeedVerify` batches satisfied. */
  verifyBatches: number
}

function encodeFillsMap(S: Session<Tree>, fills?: Map<string, Tree>): Tree {
  if (!fills || fills.size === 0) return S.leaf()
  const items: Tree[] = []
  for (const [k, v] of fills) items.push(encodePair(S, encodeStr(S, k), v))
  return encodeList(S, items)
}

function decodeModArt(
  rt: NativeFrontendRuntime,
  art: Tree,
): { exports: Map<string, Tree>; tests: Array<{ lhs: Tree; rhs: Tree }>; decls: Decl[] } {
  const S = rt.session
  const expsTree = app1(S, rt.handles.art_exports, art)
  const testsTree = app1(S, rt.handles.art_tests, art)
  const exports = new Map<string, Tree>()
  const decls: Decl[] = []
  for (const entry of decodeList(S, expsTree)) {
    const [nmT, valT] = decodePair(S, entry)
    const name = decodeStr(S, nmT)
    exports.set(name, valT)
    decls.push({ kind: "Def", name, tree: valT })
  }
  const tests: Array<{ lhs: Tree; rhs: Tree }> = []
  for (const pairT of decodeList(S, testsTree)) {
    const [lhs, rhs] = decodePair(S, pairT)
    tests.push({ lhs, rhs })
    decls.push({ kind: "Test", lhs, rhs })
  }
  return { exports, tests, decls }
}

function collectCstTokens(node: CstGreenNode, out: CstGreenTok[]): void {
  if (node.tag === "GLeaf") {
    if (node.tok.kind !== "eof" && node.tok.kind !== "escape") out.push(node.tok)
    return
  }
  if (node.tag === "GNode") {
    for (let i = 0; i < node.children.length; i++) collectCstTokens(node.children[i]!, out)
  } else if (node.tag === "GError") {
    for (let i = 0; i < node.toks.length; i++) {
      const tk = node.toks[i]!
      if (tk.kind !== "eof" && tk.kind !== "escape") out.push(tk)
    }
  }
}

function tokLeadingHasNewline(tok: CstGreenTok): boolean {
  for (let i = 0; i < tok.leading.length; i++) {
    const piece = tok.leading[i]!
    if (piece.kind === "LineCmt" || piece.text.includes("\n")) return true
  }
  return false
}

function decodeCharLitCodepoint(raw: string): number | null {
  if (raw.length === 3 && raw[0] === "'" && raw[2] === "'") return raw.codePointAt(1)!
  if (raw.length === 4 && raw[0] === "'" && raw[1] === "\\" && raw[3] === "'") {
    const esc = raw[2]
    if (esc === "n") return 10
    if (esc === "t") return 9
    if (esc === "r") return 13
    if (esc === "0") return 0
    return esc.codePointAt(0)!
  }
  return null
}

/**
 * Encode a decoded `DISPCST1` `CstGreenNode` directly into a Disp `List(GTok)` token stream
 * consumable by `parse_disp_tokens` / `parse_disp_surface_tokens`, bypassing `disp_lex`.
 */
export function encodeCstGreenTokens(S: Session<Tree>, root: CstGreenNode): Tree {
  const toks: CstGreenTok[] = []
  collectCstTokens(root, toks)
  const leaf = S.leaf()
  const gtokTag = encodeStr(S, "GTok")
  const nlLead = encodeList(S, [encodePair(S, encodeStr(S, "Ws"), encodeStr(S, "\n"))])
  const kindCache = new Map<string, Tree>()
  const encodeKind = (k: string): Tree => {
    let h = kindCache.get(k)
    if (h === undefined) {
      h = encodeStr(S, k)
      kindCache.set(k, h)
    }
    return h
  }
  const encoded: Tree[] = new Array(toks.length)
  for (let i = 0; i < toks.length; i++) {
    const tk = toks[i]!
    const lead = tokLeadingHasNewline(tk) ? nlLead : leaf
    const cp = tk.kind === "str" && tk.text.startsWith("'") ? decodeCharLitCodepoint(tk.text) : null
    const kind = cp !== null ? "num" : tk.kind
    const text = cp !== null ? String(cp) : tk.text
    const fields = encodeList(S, [lead, encodeKind(kind), encodeStr(S, text), leaf, leaf, leaf])
    encoded[i] = encodePair(S, gtokTag, fields)
  }
  return encodeList(S, encoded)
}

/**
 * Decode a `DISPCST1` binary payload and parse it directly via the native Disp frontend
 * (`parse_disp_tokens` or `parse_disp_surface_tokens`), skipping text re-lexing (`disp_lex`).
 */
export function parseNativeDispCst(
  rt: NativeFrontendRuntime,
  cstBytes: Uint8Array,
  opts: { skipTrivia?: boolean; surface?: boolean } = {},
): Tree {
  const S = rt.session
  const root = decodeDispCst(cstBytes, { skipTrivia: opts.skipTrivia ?? false })
  const toksTree = encodeCstGreenTokens(S, root)
  const parserFn = opts.surface ? rt.handles.parse_disp_surface_tokens : rt.handles.parse_disp_tokens
  const res = app1(S, parserFn, toksTree)
  const [tagT, pay] = decodePair(S, res)
  if (decodeStr(S, tagT) !== "Ok") {
    throw new Error(`native frontend DISPCST parse error: ${decodeStr(S, pay)}`)
  }
  return pay
}

function makeFrontConfig(
  rt: NativeFrontendRuntime,
  opts: NativeRunOptions,
): Tree {
  const S = rt.session
  const rawMode = opts.raw ?? false
  const isAbstract = opts.isAbstract ?? false
  const fillsTree = opts.fillsTree ?? encodeFillsMap(S, opts.fills)
  const importStack = opts.importStack ?? []
  const stackTree = encodeList(S, importStack.map(p => encodeStr(S, p)))
  const emptyCache = S.leaf()
  return app5(
    S,
    rt.handles.mk_front_config,
    encodeBool(S, rawMode),
    fillsTree,
    encodeBool(S, isAbstract),
    stackTree,
    emptyCache,
  )
}

function driveNativeFrontLoop(
  rt: NativeFrontendRuntime,
  initialState: Tree,
  absPath: string,
  opts: NativeRunOptions,
): NativeModuleResult {
  const S = rt.session
  const importStack = opts.importStack ?? []
  let state = initialState
  let steps = 0
  let verifyBatches = 0

  while (true) {
    steps++
    const stepRes = app1(S, rt.handles.front_step, state)
    const [tagT, pay] = decodePair(S, stepRes)
    const tag = decodeStr(S, tagT)

    if (tag === "EmitItem") {
      const [info, nextSt] = decodePair(S, pay)
      opts.onStep?.(tag, info)
      state = nextSt
      continue
    }

    if (tag === "NeedFile") {
      const [reqT, nextSt] = decodePair(S, pay)
      const [, reqFieldsT] = decodePair(S, reqT)
      const reqFields = decodeList(S, reqFieldsT)
      const relPath = decodeStr(S, reqFields[0])
      const depRaw = decodeBool(S, reqFields[1])
      const depFillsTree = reqFields[2]
      let depAbs = pathResolve(dirname(absPath), relPath)
      if (!existsSync(depAbs) && /^(lib|core|std)\//.test(relPath)) {
        const stdlib = pathResolve(DEFAULT_ROOT, relPath)
        if (existsSync(stdlib)) depAbs = stdlib
      }
      const cacheKey = `${depAbs}\0${depRaw ? "1" : "0"}\0${S.dumpTernary(depFillsTree)}`
      const selfStackKey = `${absPath}\0${opts.raw ? "1" : "0"}`
      const depStackKey = `${depAbs}\0${depRaw ? "1" : "0"}`

      let depArt = rt.moduleCache.get(cacheKey)
      if (depArt === undefined) {
        if (importStack.includes(depStackKey) || depStackKey === selfStackKey) {
          throw new Error(`native frontend import cycle: ${[...importStack, absPath, depAbs].join(" -> ")}`)
        }
        const depRes = runNativeFile(rt, depAbs, {
          raw: depRaw,
          fillsTree: depFillsTree,
          importStack: [...importStack, selfStackKey],
          onVerify: opts.onVerify,
          readDispCst: opts.readDispCst,
          skipCstTrivia: opts.skipCstTrivia,
        })
        depArt = depRes.art
        rt.moduleCache.set(cacheKey, depArt)
      }

      const supRes = app3(S, rt.handles.front_supply_module, nextSt, encodeStr(S, depStackKey), depArt)
      const [supTagT, supPay] = decodePair(S, supRes)
      if (decodeStr(S, supTagT) !== "Ok") {
        throw new Error(`native frontend supply error (${absPath} -> ${relPath}): ${decodeStr(S, supPay)}`)
      }
      state = supPay
      continue
    }

    if (tag === "NeedVerify") {
      const [batchT, nextSt] = decodePair(S, pay)
      verifyBatches++
      if (opts.onVerify) {
        const batch = decodeList(S, batchT).map(itemT => {
          const [nmT, vtT] = decodePair(S, itemT)
          const [valT, tyT] = decodePair(S, vtT)
          return { name: decodeStr(S, nmT), value: valT, type: tyT }
        })
        opts.onVerify(batch)
      }
      state = app1(S, rt.handles.front_verify_ok, nextSt)
      continue
    }

    if (tag === "Done") {
      const { exports, tests, decls } = decodeModArt(rt, pay)
      return { art: pay, exports, tests, decls, steps, verifyBatches }
    }

    if (tag === "Failed") {
      throw new Error(`native frontend error (${absPath}): ${decodeStr(S, pay)}`)
    }

    throw new Error(`native frontend unknown step tag '${tag}' (${absPath})`)
  }
}

/**
 * Run the native Disp frontend (`front_start_source` -> `front_step` pull loop) on `src`.
 * Dependencies requested via `NeedFile` are resolved relative to `absPath` and recursively
 * compiled through the SAME `NativeFrontendRuntime`!
 */
export function runNativeSource(
  rt: NativeFrontendRuntime,
  src: string,
  absPath: string,
  opts: NativeRunOptions = {},
): NativeModuleResult {
  const S = rt.session
  const cfg = makeFrontConfig(rt, opts)
  const startRes = app2(S, rt.handles.front_start_source, cfg, encodeStr(S, src))
  const [startTagT, startPay] = decodePair(S, startRes)
  const startTag = decodeStr(S, startTagT)
  if (startTag !== "Ok") {
    throw new Error(`native frontend parse error (${absPath}): ${decodeStr(S, startPay)}`)
  }
  return driveNativeFrontLoop(rt, startPay, absPath, opts)
}

/**
 * Run the native Disp frontend directly from a `DISPCST1` binary payload (`parse_disp_tokens`
 * -> `front_start_items` -> `front_step`), skipping text re-lexing (`disp_lex`).
 */
export function runNativeDispCst(
  rt: NativeFrontendRuntime,
  cstBytes: Uint8Array,
  absPath: string,
  opts: NativeRunOptions & { skipTrivia?: boolean } = {},
): NativeModuleResult {
  const S = rt.session
  const items = parseNativeDispCst(rt, cstBytes, {
    skipTrivia: opts.skipTrivia ?? opts.skipCstTrivia ?? false,
  })
  const cfg = makeFrontConfig(rt, opts)
  const state = app2(S, rt.handles.front_start_items, cfg, items)
  return driveNativeFrontLoop(rt, state, absPath, opts)
}

export function runNativeFile(
  rt: NativeFrontendRuntime,
  filePath: string,
  opts: NativeRunOptions = {},
): NativeModuleResult {
  const abs = pathResolve(filePath)
  const cstBytes = opts.readDispCst?.(abs)
  const res =
    cstBytes !== undefined
      ? runNativeDispCst(rt, cstBytes, abs, opts)
      : runNativeSource(rt, readFileSync(abs, "utf-8"), abs, opts)
  const fillsTree = opts.fillsTree ?? encodeFillsMap(rt.session, opts.fills)
  const cacheKey = `${abs}\0${opts.raw ? "1" : "0"}\0${rt.session.dumpTernary(fillsTree)}`
  rt.moduleCache.set(cacheKey, res.art)
  return res
}

/**
 * Convenience helper for `src/run.ts --frontend=native`: loads Stage-0 into `session`
 * and executes `filePath` through the native Disp frontend, returning `Decl[]`.
 */
export function parseProgramNative(
  filePath: string,
  session: Session<Tree>,
  opts: LoadNativeFrontendOptions & NativeRunOptions = {},
): Decl[] {
  const rt = loadNativeFrontend(session, opts)
  return runNativeFile(rt, filePath, opts).decls
}

export { treeEq }
