// Build standalone zero-Node / zero-TypeScript `DISP_DAG_V1` executable images
// for Disp's self-hosted CLI compiler (`lib/frontend/cli.disp`) and pure-Disp
// outer flywheel driver (`lib/flywheel/driver.disp`).
//
// Execute the emitted `.dag` images directly with the standalone Rust binary:
//   ./evaluators/wasm-eval/artifacts/wasm-cli disp-io <out>/disp-cli.dag --allow-read=. -- <file.disp>
//   ./evaluators/wasm-eval/artifacts/wasm-cli disp-io <out>/disp-flywheel.dag --allow-read=<dir> --allow-write=<dir> -- <dir>

import { mkdirSync, readFileSync, writeFileSync } from "node:fs"
import { join, resolve } from "node:path"
import { pathToFileURL } from "node:url"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"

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

/**
 * Compile `lib/frontend/cli.disp` (`cli_main`) + accelerated frontend `WTModule` morphisms
 * into a standalone `DISP_DAG_V1` image executable directly by `wasm-cli disp-io`.
 */
export function buildCliDagImage(session?: WasmEvalSession): BuiltDagImage {
  const owns = !session
  const s = session ?? (wasmEvalBackend.createSession() as unknown as WasmEvalSession)
  try {
    const compiled = autoCompileDispFiles(
      s,
      CLI_FRONTEND_FILES.map(f => resolve(f)),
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
    const cliPath = resolve("lib/frontend/cli.disp")
    const decls = parseProgram(readFileSync(cliPath, "utf8"), cliPath, {
      session: s as unknown as Session<Tree>,
      raw: true,
    })
    const mainDecl = decls.find(d => d.kind === "Def" && d.name === "cli_main")
    if (!mainDecl || mainDecl.kind !== "Def") {
      throw new Error("lib/frontend/cli.disp missing required export 'cli_main'")
    }
    const dag = s.wasmDumpDagImage?.(mainDecl.tree as unknown as number, morphisms)
    if (!dag) throw new Error("wasmDumpDagImage unavailable on session")
    return {
      dag,
      morphismCount: morphisms.length,
      morphismNames: compiled.compiled.map(fn => fn.name),
    }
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

/**
 * Compile `lib/flywheel/driver.disp` (`flywheel_main`) + accelerated `fo_opt` & `egraph`
 * `WTModule` morphisms into a standalone `DISP_DAG_V1` image executable directly by `wasm-cli disp-io`.
 */
export function buildFlywheelDagImage(session?: WasmEvalSession): BuiltDagImage {
  const owns = !session
  const s = session ?? (wasmEvalBackend.createSession() as unknown as WasmEvalSession)
  try {
    const compiled = autoCompileDispFiles(
      s,
      [
        resolve("lib/wasm/fo_opt.disp"),
        resolve("lib/search/egraph.disp"),
        resolve("lib/frontend/parse.disp"),
        resolve("lib/flywheel/extract.disp"),
        resolve("lib/flywheel/tactics.disp"),
      ],
      { raw: true, filterNames: FLYWHEEL_HOT_FNS },
    )
    const morphisms = compiled.compiled.map(fn => ({
      spec: fn.handle,
      prog: fn.progHandle,
      arity: fn.arity,
    }))
    const fwPath = resolve("lib/flywheel/driver.disp")
    const decls = parseProgram(readFileSync(fwPath, "utf8"), fwPath, {
      session: s as unknown as Session<Tree>,
    })
    const mainDecl = decls.find(d => d.kind === "Def" && d.name === "flywheel_main")
    if (!mainDecl || mainDecl.kind !== "Def") {
      throw new Error("lib/flywheel/driver.disp missing required export 'flywheel_main'")
    }
    const dag = s.wasmDumpDagImage?.(mainDecl.tree as unknown as number, morphisms)
    if (!dag) throw new Error("wasmDumpDagImage unavailable on session")
    return {
      dag,
      morphismCount: morphisms.length,
      morphismNames: compiled.compiled.map(fn => fn.name),
    }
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
