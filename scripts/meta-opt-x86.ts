#!/usr/bin/env tsx
// Stage 1 Thin Host Runner for Disp's Direct-to-x86 Meta-Optimizer (`lib/flywheel/meta_driver.disp`).
//
// Zero orchestration logic in TypeScript: this runner only hydrates the disk-cached `@x86`
// compiler + cert harness + native frontend, verifies extracted baseline provenance, binds a
// capability-guarded `IoHost` (or record/replay), and hands control to `meta_run_loop` in
// `lib/flywheel/meta_driver.disp` over `lib/io.disp`.
//
// Usage:
//   tsx scripts/meta-opt-x86.ts [--target=file.disp:fnName ...] [--rounds=2] \
//     [--state-dir=.disp-cache/meta] [--llm=claude --allow-exec=claude] [--strict-cert] \
//     [--record-io=trace.json | --replay-io=trace.json] [--profile=.disp-cache/profiles.json]

import { existsSync, readFileSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import {
  decodeBool,
  decodeList,
  decodeNat,
  decodePair,
  decodeStr,
  encodeBool,
  encodeList,
  encodeNat,
  encodeStr,
  loadNativeFrontend,
  runNativeFile,
  type NativeFrontendRuntime,
} from "../src/frontend/native_driver.js"
import {
  ALL_IO_CAPS,
  DEFAULT_STDIO_CAPS,
  RecordingIoHost,
  ReplayIoHost,
  executeDispEffTree,
  type IoCapabilities,
  type IoHost,
  type IoTraceEntry,
} from "../src/io/index.js"
import { createNodeIoHost } from "../src/io/node.js"
import { DEFAULT_PROFILE_CACHE_PATH, loadProfileCache, rankHotDefsFromProfile } from "../src/opt/profile-cache.js"
import {
  createX86Compiler,
  loadX86CertHarness,
  verifyX86StructuralDisp,
  type X86CertHarness,
  type X86NativeCompiler,
} from "../src/x86/backend.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

export interface DispMetaTargetSpec {
  filePath: string
  fnName: string
  raw?: boolean
  weight?: number
  /** Start from unoptimized `rawFoModH` instead of pre-optimized `optFoModH` (lets Disp local tactics compete from raw IR). */
  useRawBaseline?: boolean
  /** Concrete sample argument tuples (built per session). Defaults to arity-aware probes when omitted. */
  makeSamples?: (session: WasmEvalSession, arity: number) => number[][]
}

export interface DispMetaTargetOutcome {
  name: string
  winner: string
  baseCycles: bigint
  winCycles: bigint
  winBytes: number
  certified: boolean
  score: number | null
  llmCalls: number
  installed: boolean
  ceCount: number
}

export interface DispMetaRoundOutcome {
  round: number
  metaScore: number | null
  llmCalls: number
  installedCount: number
  targets: DispMetaTargetOutcome[]
}

export interface RunDispMetaOpts {
  targets: readonly DispMetaTargetSpec[]
  rounds?: number
  stateDir?: string
  llmCmd?: string
  llmArgs?: readonly string[]
  maxLlmRounds?: number
  simTopK?: number
  requireCert?: boolean
  installLive?: boolean
  targetSpeedupPct?: number
  skipUnextractable?: boolean
  maxTargets?: number
  profilePath?: string
  host?: IoHost
  capabilities?: IoCapabilities
  session?: WasmEvalSession
  compiler?: X86NativeCompiler
  frontend?: NativeFrontendRuntime
  certHarness?: X86CertHarness
  repoRoot?: string
}

export interface RunDispMetaResult {
  rounds: DispMetaRoundOutcome[]
  performedIoOps: number
  /** Defined only when caller passed `opts.session` (internally created sessions are disposed before return). */
  session?: WasmEvalSession
  targetHandles: Map<string, number>
}

function decodeU64Tree(session: Session<Tree>, t: Tree, depth = 6): bigint {
  const c = session.classify!(t)
  if (depth === 0) return c.tag === "leaf" ? 1n : 0n
  if (c.tag !== "fork") return 0n
  const shift = BigInt(1 << (depth - 1))
  return decodeU64Tree(session, c.left, depth - 1) | (decodeU64Tree(session, c.right, depth - 1) << shift)
}

function decodeDispScore(session: Session<Tree>, h: Tree): number | null {
  const [tagH, valH] = decodePair(session, h)
  const tag = decodeStr(session, tagH)
  if (tag !== "Some") return null
  return decodeNat(session, valH)
}

function decodeFoModEntryArity(session: WasmEvalSession, foModH: number): number {
  const top = session.classify!(foModH)
  if (top.tag !== "fork") return 1
  const pay = session.classify!(top.right)
  if (pay.tag !== "fork") return 1
  const fns = decodeList(session as unknown as Session<Tree>, pay.left as unknown as Tree)
  const entryIdx = decodeNat(session as unknown as Session<Tree>, pay.right as unknown as Tree)
  const fnH = fns[entryIdx] ?? fns[0]
  if (!fnH) return 1
  const f1 = session.classify!(fnH as unknown as number)
  if (f1.tag !== "fork") return 1
  const f2 = session.classify!(f1.right)
  if (f2.tag !== "fork") return 1
  const hdr = session.classify!(f2.left)
  if (hdr.tag !== "fork") return 1
  return decodeNat(session as unknown as Session<Tree>, hdr.left as unknown as Tree)
}

/// Extract a focused Disp source window around `fnName` (plus file imports) so large modules never truncate the target def.
export function extractTargetSourceSlice(srcText: string, fnName: string, maxChars = 2400): string {
  if (srcText.length <= maxChars) return srcText
  const lines = srcText.split("\n")
  const imports = lines.filter(l => /^\s*(raw\s+)?open\s+use\b/.test(l)).slice(0, 12)
  const bare = fnName.includes(".") ? fnName.slice(fnName.lastIndexOf(".") + 1) : fnName
  const esc = bare.replace(/[.*+?^${}()|[\]\\]/g, "\\$&")
  const defRe = new RegExp(`^\\s*(raw\\s+)?(let\\s+)?(rec\\s+)?${esc}\\s*(:=|::|:)`)
  const hitIdx = lines.findIndex(l => defRe.test(l))
  if (hitIdx < 0) return srcText.slice(0, maxChars)
  const start = Math.max(0, hitIdx - 18)
  const end = Math.min(lines.length, hitIdx + 45)
  const body = lines.slice(start, end).join("\n")
  const prefix = imports.length > 0 && start > 0 ? imports.join("\n") + "\n\n// ...\n" : ""
  return (prefix + body).slice(0, maxChars)
}

/// Generate deterministic arity-aware fallback probe tuples when a target has no captured profile traces yet.
export function makeArityDefaultProbes(ws: WasmEvalSession, arity: number): number[][] {
  const s = ws as unknown as Session<Tree>
  const leaf = ws.leaf()
  const poolA: number[] = [
    encodeStr(s, "") as unknown as number,
    encodeStr(s, "disp") as unknown as number,
    encodeStr(s, "disp-meta-stage1-probe") as unknown as number,
    encodeNat(s, 3) as unknown as number,
    encodeNat(s, 7) as unknown as number,
    ws.fork(encodeNat(s, 2) as unknown as number, ws.fork(encodeNat(s, 5) as unknown as number, leaf)),
  ]
  const poolB: number[] = [
    encodeNat(s, 0) as unknown as number,
    encodeNat(s, 4) as unknown as number,
    encodeStr(s, "xyz") as unknown as number,
    encodeNat(s, 6) as unknown as number,
    encodeNat(s, 2) as unknown as number,
    ws.fork(leaf, encodeNat(s, 1) as unknown as number),
  ]
  const k = Math.max(1, arity)
  const tups: number[][] = []
  const count = k === 1 ? 3 : 3
  for (let i = 0; i < count; i++) {
    const row: number[] = []
    for (let j = 0; j < k; j++) {
      const src = j % 2 === 0 ? poolA : poolB
      row.push(src[(i + j) % src.length]!)
    }
    tups.push(row)
  }
  return tups
}

function decodeMetaRounds(session: Session<Tree>, listH: Tree): DispMetaRoundOutcome[] {
  const out: DispMetaRoundOutcome[] = []
  for (const rH of decodeList(session, listH)) {
    const [roundH, r1] = decodePair(session, rH)
    const [scoreH, r2] = decodePair(session, r1)
    const [llmH, r3] = decodePair(session, r2)
    const [instH, tgtsH] = decodePair(session, r3)
    const targets: DispMetaTargetOutcome[] = []
    for (const tH of decodeList(session, tgtsH)) {
      const [nameH, t1] = decodePair(session, tH)
      const [winH, t2] = decodePair(session, t1)
      const [bCycH, t3] = decodePair(session, t2)
      const [wCycH, t4] = decodePair(session, t3)
      const [bytesH, t5] = decodePair(session, t4)
      const [certH, t6] = decodePair(session, t5)
      const [tScoreH, t7] = decodePair(session, t6)
      const [tLlmH, t8] = decodePair(session, t7)
      const [tInstH, ceH] = decodePair(session, t8)
      targets.push({
        name: decodeStr(session, nameH),
        winner: decodeStr(session, winH),
        baseCycles: decodeU64Tree(session, bCycH),
        winCycles: decodeU64Tree(session, wCycH),
        winBytes: decodeNat(session, bytesH),
        certified: decodeBool(session, certH),
        score: decodeDispScore(session, tScoreH),
        llmCalls: decodeNat(session, tLlmH),
        installed: decodeBool(session, tInstH),
        ceCount: decodeNat(session, ceH),
      })
    }
    out.push({
      round: decodeNat(session, roundH),
      metaScore: decodeDispScore(session, scoreH),
      llmCalls: decodeNat(session, llmH),
      installedCount: decodeNat(session, instH),
      targets,
    })
  }
  return out
}

/// Thin host launcher for `lib/flywheel/meta_driver.disp:meta_run_loop`.
/// All search, CEGIS retries, silicon racing, tropical scoring, hot-swapping, and atomic receipt
/// persistence execute purely inside Disp over `lib/io.disp`.
export async function runDispMetaOptimizer(opts: RunDispMetaOpts): Promise<RunDispMetaResult> {
  const repoRoot = resolve(opts.repoRoot ?? ROOT)
  const ownsSession = !opts.session
  const ws = opts.session ?? wasmEvalBackend.createSession()
  const s = ws as unknown as Session<Tree>
  const ownCompiler = opts.compiler ? null : createX86Compiler({ bootstrap: true, repoRoot })
  const compiler = opts.compiler ?? ownCompiler!
  try {
    const fe = opts.frontend ?? loadNativeFrontend(s, {
      accelerateWasm: false,
      accelerateX86: !ws.strictKernel && Boolean(ws.x86Supported?.()),
    })
    const harness = opts.certHarness ?? loadX86CertHarness(ws, repoRoot)
    const bound = compiler.bindEmitHandles(ws)
    if (!bound) throw new Error("meta-opt-x86: failed to bind bootstrapped x86_emit_fo_mod handles")

    // Load `lib/flywheel/meta_driver.disp` (fast — no fo_x86/fo_compiler re-elaboration needed!)
    const driverPath = join(repoRoot, "lib", "flywheel", "meta_driver.disp")
    const decls = parseProgram(
      [
        `open use raw "${driverPath}"`,
        `_meta_tools := meta_tools`,
        `_meta_config := meta_config`,
        `_meta_target := meta_target`,
        `_meta_run_loop := meta_run_loop`,
      ].join("\n") + "\n",
      join(repoRoot, "_meta_driver_entry.disp"),
      { session: s },
    )
    const defOf = (nm: string): Tree => {
      const d = decls.find((x): x is Extract<Decl, { kind: "Def" }> => x.kind === "Def" && x.name === nm)
      if (!d) throw new Error(`meta-opt-x86: missing export '${nm}'`)
      return d.tree
    }

    const applyN = (fn: Tree, args: readonly Tree[]): Tree => {
      let cur = fn
      for (const a of args) cur = s.apply(cur, a)
      return cur
    }

    // Build `MetaTools` from native `@x86`-accelerated handles (including certified `lib/x86/verify.disp` TV)
    const toolsH = applyN(defOf("_meta_tools"), [
      bound.emitFoModFn as unknown as Tree,
      bound.emitFoModOptFn as unknown as Tree,
      (bound.emitFoModMemoFn ?? bound.emitFoModOptFn) as unknown as Tree,
      harness.proposeFoCandsFn as unknown as Tree,
      harness.simFoModX4Fn as unknown as Tree,
      harness.verifyOptModFn as unknown as Tree,
      harness.verifyX86OptEmitFn as unknown as Tree,
      harness.verifyX86OptEmitMemoFn as unknown as Tree,
      harness.defaultCpuModelH as unknown as Tree,
    ])

    // Build `MetaConfig`
    const cfgH = applyN(defOf("_meta_config"), [
      encodeStr(s, opts.stateDir ?? ""),
      encodeStr(s, opts.llmCmd ?? ""),
      encodeList(s, (opts.llmArgs ?? []).map(a => encodeStr(s, a))),
      encodeNat(s, opts.maxLlmRounds ?? 2),
      encodeNat(s, opts.simTopK ?? 4),
      encodeBool(s, opts.requireCert ?? false),
      encodeBool(s, opts.installLive ?? true),
      encodeNat(s, opts.targetSpeedupPct ?? 110),
    ])

    // Extract & structurally verify each target's baseline via Disp's native frontend + `core_extract.disp`
    const targetHandles = new Map<string, number>()
    const targetTrees: Tree[] = []
    for (const spec of opts.targets) {
      if (opts.maxTargets !== undefined && targetTrees.length >= opts.maxTargets) break
      const absFile = resolve(repoRoot, spec.filePath)
      const modRes = runNativeFile(fe, absFile, { raw: spec.raw ?? true })
      const fnHandle = modRes.exports.get(spec.fnName) as unknown as number | undefined
      if (fnHandle === undefined) {
        if (opts.skipUnextractable) continue
        throw new Error(`meta-opt-x86: export '${spec.fnName}' not found in ${spec.filePath}`)
      }
      const ext = compiler.extractFromModArt(ws, modRes.art as unknown as number, spec.fnName)
      if (!ext.ok) {
        if (opts.skipUnextractable) continue
        throw new Error(`meta-opt-x86: extraction failed for ${spec.fnName}: ${ext.error}`)
      }
      targetHandles.set(spec.fnName, fnHandle)
      const baseFoModH = spec.useRawBaseline ? ext.rawFoModH : ext.optFoModH
      const coreCert = verifyX86StructuralDisp(ws, harness, compiler, {
        entryHandle: fnHandle,
        rawFoModH: ext.rawFoModH,
        optFoModH: ext.optFoModH,
        provenanceH: ext.provenanceH,
        bytes: new Uint8Array(0),
        tconsts: [],
        verifyCoreOnly: true,
        skipOptVerify: Boolean(spec.useRawBaseline),
      })
      const arity = decodeFoModEntryArity(ws, baseFoModH)
      const srcSlice = extractTargetSourceSlice(readFileSync(absFile, "utf8"), spec.fnName)
      const rawSamples = spec.makeSamples ? spec.makeSamples(ws, arity) : makeArityDefaultProbes(ws, arity)
      const samples = rawSamples.map(tup => encodeList(s, tup as unknown as Tree[]))
      const tgtH = applyN(defOf("_meta_target"), [
        encodeStr(s, spec.fnName),
        fnHandle as unknown as Tree,
        encodeNat(s, arity),
        baseFoModH as unknown as Tree,
        encodeStr(s, srcSlice),
        encodeList(s, samples),
        encodeNat(s, spec.weight ?? 1),
        encodeBool(s, coreCert.ok),
      ])
      targetTrees.push(tgtH)
    }

    const effTree = applyN(defOf("_meta_run_loop"), [
      toolsH,
      cfgH,
      encodeList(s, targetTrees),
      encodeNat(s, opts.rounds ?? 1),
    ])

    const host =
      opts.host ??
      createNodeIoHost(opts.capabilities ?? DEFAULT_STDIO_CAPS, {
        cwd: repoRoot,
        profilePath: opts.profilePath ?? DEFAULT_PROFILE_CACHE_PATH,
      })
    const execRes = await executeDispEffTree(s, effTree, host, { checkClosed: false })

    const rounds = decodeMetaRounds(s, execRes.exit)
    return {
      rounds,
      performedIoOps: execRes.performed,
      ...(ownsSession ? {} : { session: ws }),
      targetHandles,
    }
  } finally {
    ownCompiler?.dispose()
    if (ownsSession) ws.dispose()
  }
}

// ---- CLI entry point ----

async function main(): Promise<void> {
  if (!wasmEvalAvailable()) {
    console.error("meta-opt-x86 requires evaluators/wasm-eval/artifacts/wasm_eval.node")
    process.exit(1)
  }
  const args = process.argv.slice(2)
  const valsOf = (k: string): string[] => {
    const out: string[] = []
    const eqPref = `--${k}=`
    const flag = `--${k}`
    for (let i = 0; i < args.length; i++) {
      const a = args[i]!
      if (a.startsWith(eqPref)) out.push(a.slice(eqPref.length))
      else if (a === flag && i + 1 < args.length) out.push(args[++i]!)
    }
    return out
  }
  const valOf = (k: string): string | undefined => valsOf(k)[0]
  if (args.includes("--help") || args.includes("-h")) {
    console.log("usage: tsx scripts/meta-opt-x86.ts [--target=file.disp:fnName ...] [--max-targets=3] [--rounds=1] [--state-dir=.disp-cache/meta] [--profile=.disp-cache/profiles.json] [--llm=claude] [--llm-arg=...] [--llm-rounds=2] [--allow-exec=claude] [--strict-cert] [--record-io=trace.json | --replay-io=trace.json]")
    process.exit(0)
  }

  const profilePath = valOf("profile") ?? DEFAULT_PROFILE_CACHE_PATH
  const maxTargets = Math.max(1, Number(valOf("max-targets") ?? 3))
  let targetSpecsRaw = valsOf("target")
  let autoDiscovered = false
  if (targetSpecsRaw.length === 0 && existsSync(resolve(profilePath))) {
    const ranked = rankHotDefsFromProfile(loadProfileCache(profilePath))
    const auto: string[] = []
    for (const r of ranked) {
      if (auto.length >= maxTargets * 2) break
      if (!r.sourcePath) continue
      const abs = resolve(ROOT, r.sourcePath)
      if (!existsSync(abs)) continue
      auto.push(`${r.sourcePath}:${r.name}`)
    }
    if (auto.length > 0) {
      targetSpecsRaw = auto
      autoDiscovered = true
    }
  }
  if (targetSpecsRaw.length === 0) targetSpecsRaw = ["lib/raw_util.disp:raw_rev"]

  const targets: DispMetaTargetSpec[] = targetSpecsRaw.map(spec => {
    const idx = spec.lastIndexOf(":")
    if (idx <= 0) throw new Error(`invalid --target='${spec}' (expected file.disp:fnName)`)
    const filePath = spec.slice(0, idx)
    const fnName = spec.slice(idx + 1)
    return { filePath, fnName, raw: true }
  })

  const stateDir = resolve(ROOT, valOf("state-dir") ?? ".disp-cache/meta")
  const llmCmd = valOf("llm") ?? ""
  const llmArgs = valsOf("llm-arg")
  const allowExec = valOf("allow-exec")
  const recordIo = valOf("record-io")
  const replayIo = valOf("replay-io")
  const caps: IoCapabilities = args.includes("--allow-all-io")
    ? ALL_IO_CAPS
    : {
        ...DEFAULT_STDIO_CAPS,
        fs: { allowAllRead: true, writeRoots: [stateDir] },
        proc: allowExec ? { allowCommands: allowExec.split(",").filter(Boolean) } : undefined,
      }
  let host: IoHost = replayIo
    ? new ReplayIoHost(JSON.parse(readFileSync(resolve(replayIo), "utf8")) as IoTraceEntry[])
    : createNodeIoHost(caps, { cwd: ROOT, profilePath })
  const recorder = recordIo ? new RecordingIoHost(host) : null
  if (recorder) host = recorder

  const res = await runDispMetaOptimizer({
    targets,
    rounds: Number(valOf("rounds") ?? 1),
    stateDir,
    llmCmd,
    llmArgs,
    maxLlmRounds: Number(valOf("llm-rounds") ?? 2),
    simTopK: Number(valOf("sim-top-k") ?? 4),
    requireCert: args.includes("--strict-cert"),
    installLive: !args.includes("--no-install"),
    targetSpeedupPct: Number(valOf("target-speedup-pct") ?? 150),
    skipUnextractable: autoDiscovered,
    ...(autoDiscovered ? { maxTargets } : {}),
    profilePath,
    host,
  })
  if (recorder && recordIo) {
    writeFileSync(resolve(recordIo), JSON.stringify(recorder.trace, null, 2) + "\n")
  }
  for (const r of res.rounds) {
    console.log(`[meta-opt-x86] round=${r.round} metaScore=${r.metaScore ?? "+inf"} llmCalls=${r.llmCalls} installed=${r.installedCount}`)
  }
}

if (process.argv[1] && import.meta.url.endsWith(process.argv[1].split("/").pop()!)) {
  main().catch(err => {
    console.error(`meta-opt-x86 error: ${err instanceof Error ? err.message : String(err)}`)
    process.exit(1)
  })
}
