// Build standalone zero-Node / zero-TypeScript `DISP_DAG_V1` executable images
// for Disp's self-hosted CLI compiler (`lib/frontend/cli.disp`) and pure-Disp
// outer flywheel driver (`lib/flywheel/driver.disp`).
//
// Execute the emitted `.dag` images directly with the standalone Rust binary:
//   ./evaluators/wasm-eval/artifacts/wasm-cli disp-io <out>/disp-cli.dag --allow-read=. -- <file.disp>
//   ./evaluators/wasm-eval/artifacts/wasm-cli disp-io <out>/disp-flywheel.dag --allow-read=<dir> --allow-write=<dir> -- <dir>

import { mkdirSync, readFileSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath, pathToFileURL } from "node:url"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { dumpTreeDag, loadTreeDag, type TreeConstPayload } from "../src/eval/wasm-ast.js"
import { wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { findMainCheckoutRoot } from "../src/eval/worktree.js"
import { decodeList, encodeList, loadNativeFrontend, runNativeFile } from "../src/frontend/native_driver.js"
import {
  hashDispCacheKey,
  readX86DiskCacheJson,
  writeX86DiskCacheJson,
  x86CacheDir,
  x86CacheSchemaVersion,
  x86DiskCacheEnabled,
} from "../src/x86/backend.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"

const DEFAULT_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

const CLI_HOT_FNS = new Set([
  "cir_core_to_tree",
  "abstract_face",
  "elab_expr_to_tree",
  "disp_lex",
  "parse_disp_source",
  "front_start_source",
  "front_step",
  "front_supply_module",
])

const CLI_FRONTEND_FILES = [
  "lib/frontend/cir.disp",
  "lib/frontend/bracket.disp",
  "lib/frontend/readback.disp",
  "lib/frontend/expr.disp",
  "lib/frontend/parse.disp",
  "lib/frontend/module.disp",
]

export interface BuiltDagImage {
  dag: string
  morphismCount: number
  morphismNames: string[]
}

interface DiskDagImageCache extends BuiltDagImage {
  version: string
  key: string
  morphisms?: Array<{ name: string; arity: number }>
  morphismsDag?: TreeConstPayload
}

const CLI_DAG_MEM_CACHE = new Map<string, BuiltDagImage>()
const FLYWHEEL_DAG_MEM_CACHE = new Map<string, DiskDagImageCache>()

function readDagCacheWithMainFallback(fileName: string): DiskDagImageCache | null {
  const local = readX86DiskCacheJson<DiskDagImageCache>(join(x86CacheDir(DEFAULT_ROOT), fileName))
  if (local !== null) return local
  const mainRoot = findMainCheckoutRoot(DEFAULT_ROOT)
  if (mainRoot) {
    return readX86DiskCacheJson<DiskDagImageCache>(join(x86CacheDir(mainRoot), fileName))
  }
  return null
}

function isValidDagImageCache(v: DiskDagImageCache | null, expectedKey: string): v is DiskDagImageCache {
  return Boolean(
    v
    && v.version === x86CacheSchemaVersion()
    && v.key === expectedKey
    && typeof v.dag === "string"
    && v.dag.length > 0
    && typeof v.morphismCount === "number"
    && Array.isArray(v.morphismNames),
  )
}

/**
 * Compile `lib/frontend/cli.disp` (`cli_main`) + accelerated frontend `WTModule` morphisms
 * into a standalone `DISP_DAG_V1` image executable directly by `wasm-cli disp-io`.
 */
export function buildCliDagImage(session?: WasmEvalSession): BuiltDagImage {
  const allowDisk = x86DiskCacheEnabled() && process.env.DISP_VERIFY_REPLAY !== "1"
  const cacheKey = hashDispCacheKey(
    DEFAULT_ROOT,
    "cli-dag-image-v2",
    [...CLI_FRONTEND_FILES, "lib/frontend/cli.disp", "core/kernel.disp"],
    [[...CLI_HOT_FNS].sort().join(",")],
  )
  const cacheFileName = `cli-dag-image-${cacheKey}.json`
  if (allowDisk) {
    const memHit = CLI_DAG_MEM_CACHE.get(cacheKey)
    if (memHit) return memHit
    const diskHit = readDagCacheWithMainFallback(cacheFileName)
    if (isValidDagImageCache(diskHit, cacheKey)) {
      const built: BuiltDagImage = {
        dag: diskHit.dag,
        morphismCount: diskHit.morphismCount,
        morphismNames: diskHit.morphismNames,
      }
      CLI_DAG_MEM_CACHE.set(cacheKey, built)
      return built
    }
  }

  const owns = !session
  const s = session ?? (wasmEvalBackend.createSession() as unknown as WasmEvalSession)
  try {
    const compiled = autoCompileDispFiles(
      s,
      CLI_FRONTEND_FILES.map(f => resolve(DEFAULT_ROOT, f)),
      {
        raw: true,
        filterNames: CLI_HOT_FNS,
      },
    )
    const morphisms = compiled.compiled.map(fn => ({
      spec: fn.handle,
      prog: fn.progHandle,
      arity: fn.arity,
    }))
    const cliPath = resolve(DEFAULT_ROOT, "lib/frontend/cli.disp")
    const decls = parseProgram(readFileSync(cliPath, "utf8"), cliPath, {
      session: s as unknown as Session<Tree>,
      raw: true,
    })
    const mainPinned = decls.find(d => d.kind === "Def" && d.name === "cli_main_pinned")
    const mainDecl = decls.find(d => d.kind === "Def" && d.name === "cli_main")
    if (!mainDecl || mainDecl.kind !== "Def") {
      throw new Error("lib/frontend/cli.disp missing required export 'cli_main'")
    }
    let entryTree = mainDecl.tree
    if (mainPinned && mainPinned.kind === "Def") {
      // Pin the authentic native-frontend-compiled `core/kernel.disp` checker & handler stacks
      // at image build time so standalone `wasm-cli --verify` accepts real `lib/surface.disp`
      // files while still rejecting any tampered/shadowed `seed_eff_root` or `seed_handler_stack`.
      const fe = loadNativeFrontend(s as unknown as Session<Tree>, {
        accelerateWasm: false,
        accelerateX86: false,
      })
      const natKern = runNativeFile(fe, resolve(DEFAULT_ROOT, "core/kernel.disp"))
      const natCme = natKern.exports.get("check_module_eff")
      const natFull = natKern.exports.get("H_FULL")
      const natInd = natKern.exports.get("H_IND")
      const natBase = natKern.exports.get("H_BASE")
      const natPure = natKern.exports.get("H_PURE")
      if (!natCme || !natFull || !natInd || !natBase || !natPure) {
        throw new Error("core/kernel.disp native compile missing check_module_eff / H_* exports")
      }
      const sess = s as unknown as Session<Tree>
      const B = { remaining: 100_000_000 }
      let app = sess.apply(mainPinned.tree, natCme, B)
      app = sess.apply(app, natFull, B)
      app = sess.apply(app, natInd, B)
      app = sess.apply(app, natBase, B)
      entryTree = sess.apply(app, natPure, B)
    }
    const dag = s.wasmDumpDagImage?.(entryTree as unknown as number, morphisms)
    if (!dag) throw new Error("wasmDumpDagImage unavailable on session")
    const built: BuiltDagImage = {
      dag,
      morphismCount: morphisms.length,
      morphismNames: compiled.compiled.map(fn => fn.name),
    }
    if (allowDisk) {
      CLI_DAG_MEM_CACHE.set(cacheKey, built)
      const payload: DiskDagImageCache = {
        version: x86CacheSchemaVersion(),
        key: cacheKey,
        ...built,
      }
      writeX86DiskCacheJson(join(x86CacheDir(DEFAULT_ROOT), cacheFileName), payload)
    }
    return built
  } finally {
    if (owns) s.dispose()
  }
}

const FLYWHEEL_HOT_FNS = new Set([
  "fo_opt_mod",
  "eg_optimize_term",
  "disp_lex",
  "parse_disp_source",
  "extract_fo_mod",
  "fw_search_best_mod",
  "fw_inline_and_opt_mod",
  "fw_egraph_opt_mod",
])

const FLYWHEEL_FILES = [
  "lib/wasm/fo_opt.disp",
  "lib/search/egraph.disp",
  "lib/frontend/parse.disp",
  "lib/flywheel/extract.disp",
  "lib/flywheel/tactics.disp",
]

function registerCachedFlywheelMorphisms(session: WasmEvalSession, cached: DiskDagImageCache): void {
  if (session.strictKernel || !cached.morphisms || cached.morphisms.length === 0 || !cached.morphismsDag) return
  try {
    const sess = session as unknown as Session<Tree>
    const items = decodeList(sess, loadTreeDag(session, cached.morphismsDag, session.leaf()) as unknown as Tree)
    const count = cached.morphisms.length
    if (items.length !== count * 2) return
    for (let i = 0; i < count; i++) {
      session.registerWasmMorphism(
        items[i]! as unknown as number,
        items[count + i]! as unknown as number,
        cached.morphisms[i]!.arity,
        "bounded-exhaustive",
      )
    }
  } catch {
    // Non-fatal: continue without pre-registered cached morphisms
  }
}

/**
 * Compile `lib/flywheel/driver.disp` (`flywheel_main`) + accelerated `fo_opt` & `egraph`
 * `WTModule` morphisms into a standalone `DISP_DAG_V1` image executable directly by `wasm-cli disp-io`.
 */
export function buildFlywheelDagImage(session?: WasmEvalSession): BuiltDagImage {
  const allowDisk = x86DiskCacheEnabled() && process.env.DISP_VERIFY_REPLAY !== "1"
  const cacheKey = hashDispCacheKey(
    DEFAULT_ROOT,
    "flywheel-dag-image",
    [...FLYWHEEL_FILES, "lib/flywheel/driver.disp"],
    [[...FLYWHEEL_HOT_FNS].sort().join(",")],
  )
  const cacheFileName = `flywheel-dag-image-${cacheKey}.json`
  if (allowDisk) {
    const memHit = FLYWHEEL_DAG_MEM_CACHE.get(cacheKey) ?? null
    const candidate = memHit ?? readDagCacheWithMainFallback(cacheFileName)
    if (isValidDagImageCache(candidate, cacheKey)) {
      if (!memHit) FLYWHEEL_DAG_MEM_CACHE.set(cacheKey, candidate)
      if (session && !session.strictKernel) {
        registerCachedFlywheelMorphisms(session, candidate)
      }
      return {
        dag: candidate.dag,
        morphismCount: candidate.morphismCount,
        morphismNames: candidate.morphismNames,
      }
    }
  }

  const owns = !session
  const s = session ?? (wasmEvalBackend.createSession() as unknown as WasmEvalSession)
  try {
    const compiled = autoCompileDispFiles(
      s,
      FLYWHEEL_FILES.map(f => resolve(DEFAULT_ROOT, f)),
      { raw: true, filterNames: FLYWHEEL_HOT_FNS },
    )
    const morphisms = compiled.compiled.map(fn => ({
      spec: fn.handle,
      prog: fn.progHandle,
      arity: fn.arity,
    }))
    if (session && !session.strictKernel) {
      for (const fn of compiled.compiled) {
        session.registerWasmMorphism(fn.handle, fn.progHandle, fn.arity, "bounded-exhaustive")
      }
    }
    const fwPath = resolve(DEFAULT_ROOT, "lib/flywheel/driver.disp")
    const decls = parseProgram(readFileSync(fwPath, "utf8"), fwPath, {
      session: s as unknown as Session<Tree>,
    })
    const mainDecl = decls.find(d => d.kind === "Def" && d.name === "flywheel_main")
    if (!mainDecl || mainDecl.kind !== "Def") {
      throw new Error("lib/flywheel/driver.disp missing required export 'flywheel_main'")
    }
    const dag = s.wasmDumpDagImage?.(mainDecl.tree as unknown as number, morphisms)
    if (!dag) throw new Error("wasmDumpDagImage unavailable on session")
    const built: BuiltDagImage = {
      dag,
      morphismCount: morphisms.length,
      morphismNames: compiled.compiled.map(fn => fn.name),
    }
    if (allowDisk) {
      let packedMorphisms: { morphisms: Array<{ name: string; arity: number }>; morphismsDag: TreeConstPayload } | undefined
      if (compiled.compiled.length > 0 && typeof s.classify === "function") {
        try {
          const sess = s as unknown as Session<Tree>
          const allHandles: Tree[] = [
            ...compiled.compiled.map(fn => fn.handle as unknown as Tree),
            ...compiled.compiled.map(fn => fn.progHandle as unknown as Tree),
          ]
          packedMorphisms = {
            morphisms: compiled.compiled.map(fn => ({ name: fn.name, arity: fn.arity })),
            morphismsDag: dumpTreeDag(s, encodeList(sess, allHandles) as unknown as number, 0),
          }
        } catch {
          packedMorphisms = undefined
        }
      }
      const payload: DiskDagImageCache = {
        version: x86CacheSchemaVersion(),
        key: cacheKey,
        ...built,
        ...(packedMorphisms ?? {}),
      }
      FLYWHEEL_DAG_MEM_CACHE.set(cacheKey, payload)
      writeX86DiskCacheJson(join(x86CacheDir(DEFAULT_ROOT), cacheFileName), payload)
    }
    return built
  } finally {
    if (owns) s.dispose()
  }
}

if (import.meta.url === pathToFileURL(process.argv[1] ?? "").href) {
  let outDir = resolve("evaluators/wasm-eval/artifacts")
  for (const arg of process.argv.slice(2)) {
    if (arg.startsWith("--out=")) outDir = resolve(arg.slice("--out=".length))
  }
  mkdirSync(outDir, { recursive: true })

  const cli = buildCliDagImage()
  const cliOut = join(outDir, "disp-cli.dag")
  writeFileSync(cliOut, cli.dag, "utf8")
  console.log(
    `wrote ${cliOut} (${(cli.dag.length / 1024).toFixed(1)} KiB, ${cli.morphismCount} morphisms)`,
  )

  const fw = buildFlywheelDagImage()
  const fwOut = join(outDir, "disp-flywheel.dag")
  writeFileSync(fwOut, fw.dag, "utf8")
  console.log(
    `wrote ${fwOut} (${(fw.dag.length / 1024).toFixed(1)} KiB, ${fw.morphismCount} morphisms)`,
  )
}
