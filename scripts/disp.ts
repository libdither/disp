#!/usr/bin/env -S tsx
// Disp Build & Run CLI (`scripts/disp.ts`):
//
//   disp build <file.disp> [-o <out>] [--entry=main] [--raw] [--no-wasm-opt]
//                          [--opt-file=<path>] [--emit-dag]
//                          [--allow-read=PATH] [--allow-write=PATH] [--allow-env=KEY]
//                          [--allow-rand] [--allow-all-io]
//
//   disp run   <file.disp> [--entry=main] [--raw] [--no-wasm-opt]
//                          [--allow-read=PATH] [--allow-write=PATH] [--allow-env=KEY]
//                          [--allow-rand] [--allow-all-io]
//                          [--record-io=FILE] [--replay-io=FILE]
//                          [-- <program args...>]
//
// Compiles any `.disp` file with an exported `main` (an `IO` / `Eff` program over `lib/io.disp`)
// into either:
//   - a standalone self-contained native executable (`disp build`, zero Node.js/TypeScript at runtime),
//   - a portable `DISP_DAG_V1` executable image (`disp build --emit-dag`), or
//   - an immediate native Rust OS-IO run (`disp run`).

import { execFileSync, spawnSync } from "node:child_process"
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { basename, dirname, extname, join, resolve } from "node:path"
import { pathToFileURL } from "node:url"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"

const WASM_CLI_BIN = resolve(
  "evaluators/wasm-eval/artifacts",
  process.platform === "win32" ? "wasm-cli.exe" : "wasm-cli",
)

export interface DispIoFlags {
  allowAllIo?: boolean
  allowRead?: string[]
  allowWrite?: string[]
  allowEnv?: string[]
  allowRand?: boolean
  strictKernel?: boolean
}

export interface BuildDispBinaryOptions extends DispIoFlags {
  /** Exported IO entrypoint name (default: `"main"`). */
  entry?: string
  /** Output binary (or `.dag` when `emitDag` is true) path. */
  outPath?: string
  /** Elaborate `<file.disp>` in raw mode. */
  raw?: boolean
  /** Disable automatic Cranelift `WTModule` morphism compilation of first-order helpers. */
  noWasmOpt?: boolean
  /** Additional `.disp` modules whose first-order helpers should be compiled into morphisms. */
  optFiles?: string[]
  /** Optional filter of function names to compile into morphisms. */
  optFilterNames?: Set<string>
  /** Emit a `.dag` image instead of packing a standalone binary. */
  emitDag?: boolean
}

export interface BuildDispBinaryResult {
  outPath: string
  entry: string
  dagBytes: number
  morphismCount: number
  morphismNames: string[]
  packedBinary: boolean
}

export interface RunDispProgramOptions extends DispIoFlags {
  entry?: string
  raw?: boolean
  noWasmOpt?: boolean
  optFiles?: string[]
  recordIo?: string
  replayIo?: string
  args?: string[]
  captureOutput?: boolean
}

export interface RunDispProgramResult {
  exitCode: number
  stdout: string
  stderr: string
  morphismCount: number
}

function capFlagsToCliArgs(flags: DispIoFlags): string[] {
  const out: string[] = []
  if (flags.strictKernel) out.push("--strict-kernel")
  if (flags.allowAllIo) out.push("--allow-all-io")
  if (flags.allowRand) out.push("--allow-rand")
  for (const r of flags.allowRead ?? []) out.push(`--allow-read=${r}`)
  for (const w of flags.allowWrite ?? []) out.push(`--allow-write=${w}`)
  for (const e of flags.allowEnv ?? []) out.push(`--allow-env=${e}`)
  return out
}

function compileEntryToDag(
  filePath: string,
  opts: {
    entry?: string
    raw?: boolean
    noWasmOpt?: boolean
    optFiles?: string[]
    optFilterNames?: Set<string>
  },
): { dag: string; entry: string; morphismCount: number; morphismNames: string[] } {
  if (!wasmEvalAvailable()) {
    throw new Error(
      "wasm-eval native addon not built — run `./evaluators/wasm-eval/build-native.sh` first",
    )
  }
  const absFile = resolve(filePath)
  const entry = opts.entry ?? "main"
  const s = wasmEvalBackend.createSession() as unknown as WasmEvalSession
  try {
    const morphisms: { spec: number; prog: number; arity: number }[] = []
    const morphismNames: string[] = []

    if (!opts.noWasmOpt) {
      const targets = [
        ...(opts.optFiles ?? []).map(f => resolve(f)),
        absFile,
      ]
      const uniqueTargets = [...new Set(targets)]
      try {
        const compiled = autoCompileDispFiles(s, uniqueTargets, {
          raw: Boolean(opts.raw),
          filterNames: opts.optFilterNames,
        })
        for (const fn of compiled.compiled) {
          if (fn.name === entry) continue
          morphisms.push({ spec: fn.handle, prog: fn.progHandle, arity: fn.arity })
          morphismNames.push(fn.name)
        }
      } catch {
        // Best-effort acceleration: programs with checked-only syntax or no first-order helpers
        // still compile cleanly without morphisms.
      }
    }

    const src = readFileSync(absFile, "utf8")
    const decls = parseProgram(src, absFile, {
      session: s as unknown as Session<Tree>,
      raw: opts.raw,
    })
    const mainDecl = decls.find(d => d.kind === "Def" && d.name === entry)
    if (!mainDecl || mainDecl.kind !== "Def") {
      const exported = decls.filter(d => d.kind === "Def").map(d => d.name)
      throw new Error(
        `${filePath}: no exported '${entry}' definition found` +
          (exported.length > 0 ? ` (available exports: ${exported.slice(0, 12).join(", ")})` : ""),
      )
    }

    const dag = s.wasmDumpDagImage?.(mainDecl.tree as unknown as number, morphisms)
    if (!dag) throw new Error("wasmDumpDagImage unavailable on wasm-eval session")
    return { dag, entry, morphismCount: morphisms.length, morphismNames }
  } finally {
    s.dispose()
  }
}

/**
 * Compile a `.disp` file with an exported `main` (or `opts.entry`) IO program into
 * a self-contained native executable (or `.dag` image when `emitDag` is true).
 */
export function buildDispBinary(
  filePath: string,
  opts: BuildDispBinaryOptions = {},
): BuildDispBinaryResult {
  const absFile = resolve(filePath)
  const stem = basename(absFile, extname(absFile))
  const defaultOut = opts.emitDag
    ? resolve(`${stem}.dag`)
    : resolve(process.platform === "win32" ? `${stem}.exe` : stem)
  const outPath = resolve(opts.outPath ?? defaultOut)
  mkdirSync(dirname(outPath), { recursive: true })

  const { dag, entry, morphismCount, morphismNames } = compileEntryToDag(absFile, opts)

  if (opts.emitDag) {
    writeFileSync(outPath, dag, "utf8")
    return {
      outPath,
      entry,
      dagBytes: Buffer.byteLength(dag, "utf8"),
      morphismCount,
      morphismNames,
      packedBinary: false,
    }
  }

  if (!existsSync(WASM_CLI_BIN)) {
    throw new Error(
      `standalone runtime '${WASM_CLI_BIN}' not found — run \`./evaluators/wasm-eval/build-native.sh\` first`,
    )
  }

  const tmp = mkdtempSync(join(tmpdir(), "disp-build-"))
  try {
    const tmpDag = join(tmp, `${stem}.dag`)
    writeFileSync(tmpDag, dag, "utf8")
    execFileSync(
      WASM_CLI_BIN,
      ["pack", tmpDag, "-o", outPath, ...capFlagsToCliArgs(opts)],
      { encoding: "utf8" },
    )
  } finally {
    rmSync(tmp, { recursive: true, force: true })
  }

  return {
    outPath,
    entry,
    dagBytes: Buffer.byteLength(dag, "utf8"),
    morphismCount,
    morphismNames,
    packedBinary: true,
  }
}

/**
 * Compile and run a `.disp` file's exported `main` (or `opts.entry`) IO program natively via
 * the standalone Rust `wasm-cli disp-io` executor.
 */
export function runDispProgram(
  filePath: string,
  opts: RunDispProgramOptions = {},
): RunDispProgramResult {
  if (!existsSync(WASM_CLI_BIN)) {
    throw new Error(
      `standalone runtime '${WASM_CLI_BIN}' not found — run \`./evaluators/wasm-eval/build-native.sh\` first`,
    )
  }
  const absFile = resolve(filePath)
  const { dag, morphismCount } = compileEntryToDag(absFile, opts)
  const tmp = mkdtempSync(join(tmpdir(), "disp-run-"))
  try {
    const tmpDag = join(tmp, "prog.dag")
    writeFileSync(tmpDag, dag, "utf8")
    const cliArgs = ["disp-io", tmpDag, ...capFlagsToCliArgs(opts)]
    if (opts.recordIo) cliArgs.push(`--record-io=${opts.recordIo}`)
    if (opts.replayIo) cliArgs.push(`--replay-io=${opts.replayIo}`)
    if (opts.args && opts.args.length > 0) cliArgs.push("--", ...opts.args)

    const res = spawnSync(WASM_CLI_BIN, cliArgs, {
      encoding: "utf8",
      stdio: opts.captureOutput ? "pipe" : "inherit",
    })
    return {
      exitCode: res.status ?? 1,
      stdout: res.stdout ?? "",
      stderr: res.stderr ?? "",
      morphismCount,
    }
  } finally {
    rmSync(tmp, { recursive: true, force: true })
  }
}

function parseSharedFlags(argv: string[]) {
  const allowRead: string[] = []
  const allowWrite: string[] = []
  const allowEnv: string[] = []
  let allowAllIo = false
  let allowRand = false
  let strictKernel = false
  let raw = false
  let noWasmOpt = false
  let emitDag = false
  let entry: string | undefined
  let outPath: string | undefined
  let recordIo: string | undefined
  let replayIo: string | undefined
  const optFiles: string[] = []
  let filePath: string | undefined
  const progArgs: string[] = []
  let afterSep = false

  for (let i = 0; i < argv.length; i++) {
    const a = argv[i]
    if (afterSep) {
      progArgs.push(a)
      continue
    }
    if (a === "--") {
      afterSep = true
    } else if (a === "-o" || a === "--out") {
      outPath = argv[++i]
    } else if (a.startsWith("-o=")) {
      outPath = a.slice(3)
    } else if (a.startsWith("--out=")) {
      outPath = a.slice(6)
    } else if (a.startsWith("--entry=")) {
      entry = a.slice("--entry=".length)
    } else if (a === "--raw") {
      raw = true
    } else if (a === "--no-wasm-opt") {
      noWasmOpt = true
    } else if (a === "--emit-dag") {
      emitDag = true
    } else if (a.startsWith("--opt-file=")) {
      optFiles.push(a.slice("--opt-file=".length))
    } else if (a === "--strict-kernel") {
      strictKernel = true
    } else if (a === "--allow-all-io") {
      allowAllIo = true
    } else if (a === "--allow-rand") {
      allowRand = true
    } else if (a.startsWith("--allow-read=")) {
      allowRead.push(a.slice("--allow-read=".length))
    } else if (a.startsWith("--allow-write=")) {
      allowWrite.push(a.slice("--allow-write=".length))
    } else if (a.startsWith("--allow-env=")) {
      allowEnv.push(a.slice("--allow-env=".length))
    } else if (a.startsWith("--record-io=")) {
      recordIo = a.slice("--record-io=".length)
    } else if (a.startsWith("--replay-io=")) {
      replayIo = a.slice("--replay-io=".length)
    } else if (!filePath && !a.startsWith("-")) {
      filePath = a
    } else {
      progArgs.push(a)
    }
  }
  return {
    filePath,
    outPath,
    entry,
    raw,
    noWasmOpt,
    emitDag,
    optFiles,
    allowAllIo,
    allowRand,
    strictKernel,
    allowRead,
    allowWrite,
    allowEnv,
    recordIo,
    replayIo,
    progArgs,
  }
}

function usage(): never {
  console.error(
    [
      "usage:",
      "  disp build <file.disp> [-o <out>] [--entry=main] [--raw] [--emit-dag] [--allow-read=...] [--allow-write=...] [--allow-env=...] [--allow-rand] [--allow-all-io]",
      "  disp run   <file.disp> [--entry=main] [--raw] [--allow-read=...] [--allow-write=...] [--allow-env=...] [--allow-rand] [--allow-all-io] [--record-io=FILE] [--replay-io=FILE] [-- <args...>]",
    ].join("\n"),
  )
  process.exit(2)
}

if (import.meta.url === pathToFileURL(process.argv[1] ?? "").href) {
  const [cmd, ...rest] = process.argv.slice(2)
  if (cmd === "build") {
    const p = parseSharedFlags(rest)
    if (!p.filePath) usage()
    const r = buildDispBinary(p.filePath, {
      entry: p.entry,
      outPath: p.outPath,
      raw: p.raw,
      noWasmOpt: p.noWasmOpt,
      optFiles: p.optFiles,
      emitDag: p.emitDag,
      allowAllIo: p.allowAllIo,
      allowRand: p.allowRand,
      strictKernel: p.strictKernel,
      allowRead: p.allowRead,
      allowWrite: p.allowWrite,
      allowEnv: p.allowEnv,
    })
    console.log(
      `disp build: wrote ${r.outPath} (entry=${r.entry}, dag=${(r.dagBytes / 1024).toFixed(1)} KiB, morphisms=${r.morphismCount}, mode=${r.packedBinary ? "standalone-binary" : "dag-image"})`,
    )
  } else if (cmd === "run") {
    const p = parseSharedFlags(rest)
    if (!p.filePath) usage()
    const r = runDispProgram(p.filePath, {
      entry: p.entry,
      raw: p.raw,
      noWasmOpt: p.noWasmOpt,
      optFiles: p.optFiles,
      allowAllIo: p.allowAllIo,
      allowRand: p.allowRand,
      strictKernel: p.strictKernel,
      allowRead: p.allowRead,
      allowWrite: p.allowWrite,
      allowEnv: p.allowEnv,
      recordIo: p.recordIo,
      replayIo: p.replayIo,
      args: p.progArgs,
      captureOutput: false,
    })
    process.exit(r.exitCode)
  } else {
    usage()
  }
}
