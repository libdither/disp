#!/usr/bin/env -S tsx
// Disp Build & Run CLI (`scripts/disp.ts`):
//
//   disp build <file.disp> [-o <out>] [--entry=main] [--raw] [--no-wasm-opt]
//                          [--target=wasm-cli|x86-elf] [--mode=io|str|nat]
//                          [--certify] [--no-x86-opt] [--arg=<str>] [--nat-arg=<n>]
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
// Compiles any `.disp` file with an exported `main` (or `--entry=<fn>`) into:
//   - a zero-libc static Linux x86-64 ELF64 binary (`disp build --target=x86-elf`, ~3–25 KB),
//   - a standalone self-contained native executable (`disp build`, zero Node.js/TS at runtime),
//   - a portable `DISP_DAG_V1` executable image (`disp build --emit-dag`), or
//   - an immediate native Rust OS-IO run (`disp run`).

import { execFileSync, spawnSync } from "node:child_process"
import { chmodSync, existsSync, mkdirSync, mkdtempSync, readFileSync, realpathSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { basename, dirname, extname, join, resolve } from "node:path"
import { fileURLToPath, pathToFileURL } from "node:url"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { decodeStr, encodeNat, encodeStr, loadNativeFrontend } from "../src/frontend/native_driver.js"
import { compileDispFileNativeX86, createX86Compiler, loadX86CertHarness } from "../src/x86/backend.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"

const REPO_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")
const WASM_CLI_BIN = join(
  REPO_ROOT,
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
  /** Exported entrypoint name (default: `"main"`). */
  entry?: string
  /** Output binary (or `.dag` when `emitDag` is true) path. */
  outPath?: string
  /** Elaborate `<file.disp>` in raw mode. */
  raw?: boolean
  /** Build backend target: `"wasm-cli"` (default) or zero-libc Linux `"x86-elf"`. */
  target?: "wasm-cli" | "x86-elf"
  /** ELF64 output mode for `--target=x86-elf`: `"io"` (default), `"str"`, or `"nat"`. */
  mode?: "io" | "str" | "nat"
  /** Run zero-trust structural certification (`verifyX86StructuralDisp`) when compiling `--target=x86-elf`. */
  certify?: boolean
  /** Disable `x86_opt_pseudo` optimization for `--target=x86-elf`. */
  noX86Opt?: boolean
  /** Static arguments encoded into `--target=x86-elf` (`str` / `nat` modes). */
  elfArgs?: Array<{ kind: "str"; value: string } | { kind: "nat"; value: number }>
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
  target?: "wasm-cli" | "x86-elf"
  elfBytes?: number
  certified?: boolean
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

    const chkDriver = join(dirname(absFile), `._disp_dag_chk_${process.pid}.disp`)
    const decls = opts.raw
      ? parseProgram(readFileSync(absFile, "utf8"), absFile, {
          session: s as unknown as Session<Tree>,
          raw: true,
        })
      : parseProgram(
          `open use ${JSON.stringify(absFile)}\n__disp_cli_entry := ${entry}\n`,
          chkDriver,
          { session: s as unknown as Session<Tree>, raw: false },
        )
    const targetName = opts.raw ? entry : "__disp_cli_entry"
    const mainDecl = decls.find(d => d.kind === "Def" && d.name === targetName)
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

/// Emit a standalone zero-libc Linux x86-64 ELF64 binary directly via Disp's native x86-64 pipeline
/// (`lib/frontend/frontend.disp` -> `lib/flywheel/core_extract.disp` -> `lib/x86/fo_x86.disp` -> `lib/x86/elf64.disp`).
function buildX86ElfBinary(
  absFile: string,
  outPath: string,
  opts: BuildDispBinaryOptions,
): BuildDispBinaryResult {
  if (!wasmEvalAvailable()) {
    throw new Error("wasm-eval native addon not built — run `./evaluators/wasm-eval/build-native.sh` first")
  }
  if (process.platform !== "linux" || process.arch !== "x64") {
    throw new Error(`--target=x86-elf requires Linux x86_64 (current: ${process.platform}/${process.arch})`)
  }
  const entry = opts.entry ?? "main"
  const mode = opts.mode ?? "io"
  const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
  const s = ws as unknown as Session<Tree>
  const compiler = createX86Compiler({ bootstrap: true, repoRoot: REPO_ROOT })

  try {
    // 1. In checked mode (`!raw`), kernel-verify `<absFile>` via `open use` before codegen!
    const chkDriver = join(dirname(absFile), `._disp_x86_chk_${process.pid}.disp`)
    const checkedDecls = opts.raw
      ? parseProgram(readFileSync(absFile, "utf8"), absFile, { session: s, raw: true })
      : parseProgram(
          `open use ${JSON.stringify(absFile)}\n__disp_cli_entry := ${entry}\n`,
          chkDriver,
          { session: s, raw: false },
        )
    const targetName = opts.raw ? entry : "__disp_cli_entry"
    const entryDecl = checkedDecls.find(d => d.kind === "Def" && d.name === targetName)
    if (!entryDecl || entryDecl.kind !== "Def") {
      throw new Error(`${absFile}: no exported '${entry}' definition found`)
    }
    const entryHandle = entryDecl.tree as unknown as number

    // Detect 0-arg `IO` / `Eff` value (`pair("Op", ...)` or `pair("Pure", ...)`) vs function entrypoint
    let isZeroArgEffValue = false
    if (mode === "io") {
      const c = ws.classify!(entryHandle)
      if (c.tag === "fork") {
        try {
          const tag = decodeStr(s, c.left as unknown as Tree)
          if (tag === "Op" || tag === "Pure") isZeroArgEffValue = true
        } catch {
          // Not a string-tagged Eff pair — compile as a function below
        }
      }
    }

    let fnBytes: Uint8Array
    let tconsts: number[]
    let argHandles: number[]
    let certified = false

    if (isZeroArgEffValue) {
      // Trivial 4-byte identity tree-ABI function: `mov rax, [rsi]; ret` (returns `args[0] = entryHandle`)
      fnBytes = new Uint8Array([0x48, 0x8b, 0x06, 0xc3])
      tconsts = []
      argHandles = [entryHandle]
      certified = !opts.raw
    } else {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = opts.certify ? loadX86CertHarness(ws, REPO_ROOT) : undefined
      const built = compileDispFileNativeX86(ws, absFile, [entry], {
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: Boolean(opts.raw),
        optimize: !opts.noX86Opt,
        certify: Boolean(opts.certify),
        repoRoot: REPO_ROOT,
      })
      if (built.skipped.length > 0 || built.compiled.length === 0) {
        const why = built.skipped.map(x => `${x.name}: ${x.reason}`).join("; ")
        throw new Error(`--target=x86-elf failed to compile '${entry}': ${why}`)
      }
      const def = built.compiled[0]!
      if (opts.certify && !def.certResult?.ok) {
        throw new Error(`--target=x86-elf structural certification failed at stage '${def.certResult?.stage ?? "unknown"}'`)
      }
      fnBytes = def.bytes
      tconsts = def.tconsts
      certified = Boolean(def.certResult?.ok)
      const supplied = (opts.elfArgs ?? []).map(a =>
        a.kind === "nat"
          ? (encodeNat(s, a.value) as unknown as number)
          : (encodeStr(s, a.value) as unknown as number),
      )
      argHandles = supplied.length > 0 ? supplied : Array.from({ length: Math.max(1, def.arity) }, () => ws.leaf())
    }

    // Load `lib/x86/elf64.disp` emitter
    const emitterName =
      mode === "io" ? "x86_emit_elf64_io"
      : mode === "str" ? "x86_emit_elf64_tree_str"
      : "x86_emit_elf64_tree_nat"
    const elfDecls = parseProgram(
      `open use raw "${join(REPO_ROOT, "lib/prelude.disp")}"\nopen use raw "${join(REPO_ROOT, "lib/x86/elf64.disp")}"\n_emit := ${emitterName}\n`,
      join(REPO_ROOT, "_disp_elf_emit.disp"),
      { session: s },
    )
    const emitFn = elfDecls.find(d => d.kind === "Def" && d.name === "_emit")
    if (!emitFn || emitFn.kind !== "Def") throw new Error(`failed to load ${emitterName} from lib/x86/elf64.disp`)

    const encodeBytes = (bytes: Uint8Array): number => {
      let acc = ws.leaf()
      for (let i = bytes.length - 1; i >= 0; i--) {
        acc = ws.fork(encodeNat(s, bytes[i]!) as unknown as number, acc)
      }
      return acc
    }
    const encodeList = (hs: readonly number[]): number => {
      let acc = ws.leaf()
      for (let i = hs.length - 1; i >= 0; i--) acc = ws.fork(hs[i]!, acc)
      return acc
    }

    let elfTree = ws.apply(emitFn.tree as unknown as number, encodeBytes(fnBytes))
    elfTree = ws.apply(elfTree, encodeList(tconsts))
    elfTree = ws.apply(elfTree, encodeList(argHandles))
    const elfBytes = ws.x86DecodeDispBytes!(elfTree)

    writeFileSync(outPath, elfBytes)
    chmodSync(outPath, 0o755)
    return {
      outPath,
      entry,
      dagBytes: elfBytes.length,
      morphismCount: isZeroArgEffValue ? 0 : 1,
      morphismNames: isZeroArgEffValue ? [] : [`${entry}@x86`],
      packedBinary: true,
      target: "x86-elf",
      elfBytes: elfBytes.length,
      certified,
    }
  } finally {
    compiler.dispose()
    ws.dispose()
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

  if (opts.target === "x86-elf") {
    return buildX86ElfBinary(absFile, outPath, opts)
  }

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
  let target: "wasm-cli" | "x86-elf" | undefined
  let mode: "io" | "str" | "nat" | undefined
  let certify = false
  let noX86Opt = false
  const elfArgs: Array<{ kind: "str"; value: string } | { kind: "nat"; value: number }> = []
  let noWasmOpt = false
  let emitDag = false
  let entry: string | undefined
  let outPath: string | undefined
  let recordIo: string | undefined
  let replayIo: string | undefined
  const optFiles: string[] = []
  let filePath: string | undefined
  let evalSrc: string | undefined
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
    } else if (a === "-e" || a === "--eval") {
      evalSrc = argv[++i]
    } else if (a.startsWith("-e=")) {
      evalSrc = a.slice(3)
    } else if (a.startsWith("--eval=")) {
      evalSrc = a.slice("--eval=".length)
    } else if (a === "-o" || a === "--out") {
      outPath = argv[++i]
    } else if (a.startsWith("-o=")) {
      outPath = a.slice(3)
    } else if (a.startsWith("--out=")) {
      outPath = a.slice(6)
    } else if (a.startsWith("--entry=")) {
      entry = a.slice("--entry=".length)
    } else if (a.startsWith("--target=")) {
      const t = a.slice("--target=".length)
      if (t !== "wasm-cli" && t !== "x86-elf") throw new Error(`unknown --target=${t} (expected wasm-cli or x86-elf)`)
      target = t
    } else if (a.startsWith("--mode=")) {
      const m = a.slice("--mode=".length)
      if (m !== "io" && m !== "str" && m !== "nat") throw new Error(`unknown --mode=${m} (expected io, str, or nat)`)
      mode = m
    } else if (a === "--certify") {
      certify = true
    } else if (a === "--no-x86-opt") {
      noX86Opt = true
    } else if (a.startsWith("--arg=")) {
      elfArgs.push({ kind: "str", value: a.slice("--arg=".length) })
    } else if (a.startsWith("--nat-arg=")) {
      const n = Number(a.slice("--nat-arg=".length))
      if (!Number.isInteger(n) || n < 0) throw new Error(`invalid --nat-arg: ${a}`)
      elfArgs.push({ kind: "nat", value: n })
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
    evalSrc,
    outPath,
    entry,
    raw,
    target,
    mode,
    certify,
    noX86Opt,
    elfArgs,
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
      "  disp build (<file.disp> | -e '<src>') [-o <out>] [--entry=main] [--raw] [--target=wasm-cli|x86-elf] [--mode=io|str|nat] [--certify] [--arg=...] [--nat-arg=N] [--emit-dag] [--allow-read=...] [--allow-write=...] [--allow-env=...] [--allow-rand] [--allow-all-io]",
      "  disp run   (<file.disp> | -e '<src>') [--entry=main] [--raw] [--allow-read=...] [--allow-write=...] [--allow-env=...] [--allow-rand] [--allow-all-io] [--record-io=FILE] [--replay-io=FILE] [-- <args...>]",
    ].join("\n"),
  )
  process.exit(2)
}

function isMainEntry(): boolean {
  const arg1 = process.argv[1]
  if (!arg1) return false
  try {
    return fileURLToPath(import.meta.url) === realpathSync(arg1)
  } catch {
    return import.meta.url === pathToFileURL(arg1).href
  }
}

function withInputFile<T>(filePath: string | undefined, evalSrc: string | undefined, fn: (path: string) => T): T {
  if (evalSrc !== undefined) {
    const tmp = mkdtempSync(join(tmpdir(), "disp-eval-"))
    try {
      const f = join(tmp, "disp_eval.disp")
      writeFileSync(f, evalSrc, "utf8")
      return fn(f)
    } finally {
      rmSync(tmp, { recursive: true, force: true })
    }
  }
  if (!filePath) usage()
  return fn(filePath)
}

if (isMainEntry()) {
  const [cmd, ...rest] = process.argv.slice(2)
  if (cmd === "build") {
    const p = parseSharedFlags(rest)
    const r = withInputFile(p.filePath, p.evalSrc, inputPath =>
      buildDispBinary(inputPath, {
        entry: p.entry,
        outPath: p.outPath,
        raw: p.raw,
        target: p.target,
        mode: p.mode,
        certify: p.certify,
        noX86Opt: p.noX86Opt,
        elfArgs: p.elfArgs,
        noWasmOpt: p.noWasmOpt,
        optFiles: p.optFiles,
        emitDag: p.emitDag,
        allowAllIo: p.allowAllIo,
        allowRand: p.allowRand,
        strictKernel: p.strictKernel,
        allowRead: p.allowRead,
        allowWrite: p.allowWrite,
        allowEnv: p.allowEnv,
      }),
    )
    if (r.target === "x86-elf") {
      console.log(
        `disp build: wrote ${r.outPath} (entry=${r.entry}, target=x86-elf, size=${r.elfBytes} B, certified=${Boolean(r.certified)})`,
      )
    } else {
      console.log(
        `disp build: wrote ${r.outPath} (entry=${r.entry}, dag=${(r.dagBytes / 1024).toFixed(1)} KiB, morphisms=${r.morphismCount}, mode=${r.packedBinary ? "standalone-binary" : "dag-image"})`,
      )
    }
  } else if (cmd === "run") {
    const p = parseSharedFlags(rest)
    const r = withInputFile(p.filePath, p.evalSrc, inputPath =>
      runDispProgram(inputPath, {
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
      }),
    )
    process.exit(r.exitCode)
  } else {
    usage()
  }
}
