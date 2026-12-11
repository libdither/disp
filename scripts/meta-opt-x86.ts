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

import { chmodSync, existsSync, readFileSync, writeFileSync } from "node:fs"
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
  IDENTITY_TREE_FN_BYTES,
  createX86Compiler,
  emitStandaloneElf64IoWithJit,
  loadX86CertHarness,
  loadX86Elf64Emitter,
  verifyX86StructuralDisp,
  type X86CertHarness,
  type X86Elf64Emitter,
  type X86NativeCompiler,
  type X86StaticJitView,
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

export interface DispOuterRoundOutcome {
  round: number
  promoted: boolean
  winnerLabel: string
  specVersion: number
  heldoutScore: number | null
  heldoutCycles: bigint
  heldoutBytes: number
  allCertified: boolean
}

export interface RunDispOuterMetaOpts {
  trainTargets: readonly DispMetaTargetSpec[]
  heldoutTargets: readonly DispMetaTargetSpec[]
  outerRounds?: number
  initSpec?: "default" | "minimal"
  stateDir?: string
  llmCmd?: string
  llmArgs?: readonly string[]
  requireCert?: boolean
  installLive?: boolean
  enableZeroLlmProposals?: boolean
  /** Promotion hysteresis threshold percent (default `102` = >= 2% cycle reduction). */
  minImprovePct?: number
  skipUnextractable?: boolean
  profilePath?: string
  host?: IoHost
  capabilities?: IoCapabilities
  session?: WasmEvalSession
  compiler?: X86NativeCompiler
  frontend?: NativeFrontendRuntime
  certHarness?: X86CertHarness
  repoRoot?: string
}

export interface RunDispOuterMetaResult {
  finalSpecVersion: number
  finalSpecSummary: string
  finalSpecDisp: string
  heldoutScore: number | null
  heldoutCycles: bigint
  heldoutBytes: number
  allCertified: boolean
  promotedCount: number
  rollbackCount: number
  llmCalls: number
  installedCount: number
  rounds: DispOuterRoundOutcome[]
  performedIoOps: number
  /** Defined only when caller passed `opts.session` (internally created sessions are disposed before return). */
  session?: WasmEvalSession
  heldoutHandles: Map<string, number>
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

function applyN(s: Session<Tree>, fn: Tree, args: readonly Tree[]): Tree {
  let cur = fn
  for (const a of args) cur = s.apply(cur, a)
  return cur
}

function extractMetaTargets(
  ws: WasmEvalSession,
  fe: NativeFrontendRuntime,
  harness: X86CertHarness,
  compiler: X86NativeCompiler,
  metaTargetFn: Tree,
  specs: readonly DispMetaTargetSpec[],
  repoRoot: string,
  opts: { skipUnextractable?: boolean; maxTargets?: number } = {},
): { targetHandles: Map<string, number>; targetTrees: Tree[]; firstSamples: Map<string, number[]> } {
  const s = ws as unknown as Session<Tree>
  const targetHandles = new Map<string, number>()
  const targetTrees: Tree[] = []
  const firstSamples = new Map<string, number[]>()
  for (const spec of specs) {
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
    if (rawSamples.length > 0) firstSamples.set(spec.fnName, rawSamples[0]!)
    const samples = rawSamples.map(tup => encodeList(s, tup as unknown as Tree[]))
    const tgtH = applyN(s, metaTargetFn, [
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
  return { targetHandles, targetTrees, firstSamples }
}

function decodeOuterRounds(session: Session<Tree>, listH: Tree): DispOuterRoundOutcome[] {
  const out: DispOuterRoundOutcome[] = []
  for (const rH of decodeList(session, listH)) {
    const [roundH, r1] = decodePair(session, rH)
    const [promH, r2] = decodePair(session, r1)
    const [lblH, r3] = decodePair(session, r2)
    const [verH, r4] = decodePair(session, r3)
    const [scH, r5] = decodePair(session, r4)
    const [cycH, r6] = decodePair(session, r5)
    const [bytesH, certH] = decodePair(session, r6)
    out.push({
      round: decodeNat(session, roundH),
      promoted: decodeBool(session, promH),
      winnerLabel: decodeStr(session, lblH),
      specVersion: decodeNat(session, verH),
      heldoutScore: decodeDispScore(session, scH),
      heldoutCycles: decodeU64Tree(session, cycH),
      heldoutBytes: decodeNat(session, bytesH),
      allCertified: decodeBool(session, certH),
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

    // Build `MetaTools` from native `@x86`-accelerated handles (including certified `lib/x86/verify.disp` TV)
    const toolsH = applyN(s, defOf("_meta_tools"), [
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
    const cfgH = applyN(s, defOf("_meta_config"), [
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
    const { targetHandles, targetTrees } = extractMetaTargets(
      ws, fe, harness, compiler, defOf("_meta_target"), opts.targets, repoRoot,
      { skipUnextractable: opts.skipUnextractable, maxTargets: opts.maxTargets },
    )

    const effTree = applyN(s, defOf("_meta_run_loop"), [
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

/// Stage 3 thin host launcher for `lib/flywheel/meta_outer.disp:meta_outer_loop`.
/// All corpus rule mining, LLM Disp-patch parsing, held-out silicon evaluation, zero-trust
/// certification (`Fo.verify_opt_mod` + `x86_verify_lower_mod`), tropical `Score.total` promotion,
/// automatic rollback, and atomic `spec_active.disp` persistence run purely inside Disp over `lib/io.disp`.
export async function runDispOuterMetaOptimizer(opts: RunDispOuterMetaOpts): Promise<RunDispOuterMetaResult> {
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

    const driverPath = join(repoRoot, "lib", "flywheel", "meta_driver.disp")
    const specPath = join(repoRoot, "lib", "flywheel", "meta_spec.disp")
    const outerPath = join(repoRoot, "lib", "flywheel", "meta_outer.disp")
    const decls = parseProgram(
      [
        `open use raw "${driverPath}"`,
        `open use raw "${specPath}"`,
        `open use raw "${outerPath}"`,
        `_meta_base_handles := meta_base_handles`,
        `_meta_spec_default := meta_spec_default`,
        `_meta_spec_minimal := meta_spec_minimal`,
        `_meta_spec_summary := meta_spec_summary`,
        `_meta_spec_to_disp := meta_spec_to_disp`,
        `_meta_outer_config := meta_outer_config`,
        `_meta_outer_loop := meta_outer_loop`,
        `_meta_target := meta_target`,
      ].join("\n") + "\n",
      join(repoRoot, "_meta_outer_entry.disp"),
      { session: s },
    )
    const defOf = (nm: string): Tree => {
      const d = decls.find((x): x is Extract<Decl, { kind: "Def" }> => x.kind === "Def" && x.name === nm)
      if (!d) throw new Error(`meta-opt-x86: missing Stage 3 export '${nm}'`)
      return d.tree
    }

    const baseHandlesH = applyN(s, defOf("_meta_base_handles"), [
      bound.emitFoModFn as unknown as Tree,
      bound.emitFoModOptFn as unknown as Tree,
      (bound.emitFoModMemoFn ?? bound.emitFoModOptFn) as unknown as Tree,
      harness.optFoModPseudosFn as unknown as Tree,
      harness.optFoModPseudosMemoFn as unknown as Tree,
      harness.assemblePseudosFn as unknown as Tree,
      harness.proposeFoCandsFn as unknown as Tree,
      harness.lowerLinmemModFn as unknown as Tree,
      harness.simFoModX4Fn as unknown as Tree,
      harness.verifyOptModFn as unknown as Tree,
      harness.verifyX86OptEmitFn as unknown as Tree,
      harness.verifyX86OptEmitMemoFn as unknown as Tree,
      harness.verifyX86LowerModFn as unknown as Tree,
      harness.verifyX86LowerModMemoFn as unknown as Tree,
      harness.verifyX86PseudoOptFn as unknown as Tree,
    ])

    const initSpecFn = opts.initSpec === "minimal" ? defOf("_meta_spec_minimal") : defOf("_meta_spec_default")
    const initSpecH = s.apply(initSpecFn, harness.defaultCpuModelH as unknown as Tree)

    const ocfgH = applyN(s, defOf("_meta_outer_config"), [
      encodeStr(s, opts.stateDir ?? ""),
      encodeStr(s, opts.llmCmd ?? ""),
      encodeList(s, (opts.llmArgs ?? []).map(a => encodeStr(s, a))),
      encodeBool(s, opts.requireCert ?? true),
      encodeBool(s, opts.installLive ?? true),
      encodeBool(s, opts.enableZeroLlmProposals ?? true),
      encodeNat(s, opts.minImprovePct ?? 102),
    ])

    const trainExt = extractMetaTargets(
      ws, fe, harness, compiler, defOf("_meta_target"), opts.trainTargets, repoRoot,
      { skipUnextractable: opts.skipUnextractable },
    )
    const heldoutExt = extractMetaTargets(
      ws, fe, harness, compiler, defOf("_meta_target"), opts.heldoutTargets, repoRoot,
      { skipUnextractable: opts.skipUnextractable },
    )
    if (heldoutExt.targetTrees.length === 0) {
      throw new Error("meta-opt-x86: outer meta-optimization requires at least one extractable held-out target")
    }

    const effTree = applyN(s, defOf("_meta_outer_loop"), [
      baseHandlesH,
      ocfgH,
      initSpecH,
      encodeList(s, trainExt.targetTrees),
      encodeList(s, heldoutExt.targetTrees),
      encodeNat(s, opts.outerRounds ?? 2),
    ])

    const host =
      opts.host ??
      createNodeIoHost(opts.capabilities ?? DEFAULT_STDIO_CAPS, {
        cwd: repoRoot,
        profilePath: opts.profilePath ?? DEFAULT_PROFILE_CACHE_PATH,
      })
    const execRes = await executeDispEffTree(s, effTree, host, { checkClosed: false })

    // Decode `(final_spec, (final_eval, (promoted_cnt, (rollback_cnt, (llm_calls, (inst_cnt, reports))))))`
    const [finalSpecH, r1] = decodePair(s, execRes.exit)
    const [finalEvalH, r2] = decodePair(s, r1)
    const [promH, r3] = decodePair(s, r2)
    const [rollH, r4] = decodePair(s, r3)
    const [llmH, r5] = decodePair(s, r4)
    const [instH, repsH] = decodePair(s, r5)
    const [evScH, e1] = decodePair(s, finalEvalH)
    const [evCycH, e2] = decodePair(s, e1)
    const [evBytesH, e3] = decodePair(s, e2)
    const [evCertH] = decodePair(s, e3)
    const [verH] = decodePair(s, finalSpecH)

    return {
      finalSpecVersion: decodeNat(s, verH),
      finalSpecSummary: decodeStr(s, s.apply(defOf("_meta_spec_summary"), finalSpecH)),
      finalSpecDisp: decodeStr(s, s.apply(defOf("_meta_spec_to_disp"), finalSpecH)),
      heldoutScore: decodeDispScore(s, evScH),
      heldoutCycles: decodeU64Tree(s, evCycH),
      heldoutBytes: decodeNat(s, evBytesH),
      allCertified: decodeBool(s, evCertH),
      promotedCount: decodeNat(s, promH),
      rollbackCount: decodeNat(s, rollH),
      llmCalls: decodeNat(s, llmH),
      installedCount: decodeNat(s, instH),
      rounds: decodeOuterRounds(s, repsH),
      performedIoOps: execRes.performed,
      ...(ownsSession ? {} : { session: ws }),
      heldoutHandles: heldoutExt.targetHandles,
    }
  } finally {
    ownCompiler?.dispose()
    if (ownsSession) ws.dispose()
  }
}

export interface BuildStandaloneMetaOptElfOpts {
  outPath: string
  mode?: "outer" | "inner"
  trainTargets?: readonly DispMetaTargetSpec[]
  heldoutTargets?: readonly DispMetaTargetSpec[]
  targets?: readonly DispMetaTargetSpec[]
  outerRounds?: number
  rounds?: number
  initSpec?: "default" | "minimal"
  stateDir?: string
  llmCmd?: string
  llmArgs?: readonly string[]
  maxLlmRounds?: number
  simTopK?: number
  requireCert?: boolean
  installLive?: boolean
  enableZeroLlmProposals?: boolean
  minImprovePct?: number
  targetSpeedupPct?: number
  includePostProbes?: boolean
  skipUnextractable?: boolean
  session?: WasmEvalSession
  compiler?: X86NativeCompiler
  frontend?: NativeFrontendRuntime
  certHarness?: X86CertHarness
  elfEmitter?: X86Elf64Emitter
  repoRoot?: string
}

export interface BuildStandaloneMetaOptElfResult {
  outPath: string
  elfBytes: number
  embeddedJitViews: string[]
  buildMs: number
}

/// Stage 4: Compile the unchanged Stage 1-3 Disp meta-optimizer (`lib/flywheel/meta_standalone.disp`)
/// straight to a zero-libc, zero-Node, zero-Rust standalone Linux x86-64 ELF64 executable with all
/// pre-compiled native `@x86` compiler, translator-validator, and parser views embedded in `.text`.
export function buildStandaloneMetaOptElf64(opts: BuildStandaloneMetaOptElfOpts): BuildStandaloneMetaOptElfResult {
  const t0 = performance.now()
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
    const elfEmitter = opts.elfEmitter ?? loadX86Elf64Emitter(ws, repoRoot)
    const bound = compiler.bindEmitHandles(ws)
    if (!bound) throw new Error("buildStandaloneMetaOptElf64: failed to bind bootstrapped x86_emit_fo_mod handles")

    const driverPath = join(repoRoot, "lib", "flywheel", "meta_driver.disp")
    const specPath = join(repoRoot, "lib", "flywheel", "meta_spec.disp")
    const outerPath = join(repoRoot, "lib", "flywheel", "meta_outer.disp")
    const standalonePath = join(repoRoot, "lib", "flywheel", "meta_standalone.disp")
    const decls = parseProgram(
      [
        `open use raw "${driverPath}"`,
        `open use raw "${specPath}"`,
        `open use raw "${outerPath}"`,
        `open use raw "${standalonePath}"`,
        `_meta_tools := meta_tools`,
        `_meta_config := meta_config`,
        `_meta_target := meta_target`,
        `_meta_base_handles := meta_base_handles`,
        `_meta_spec_default := meta_spec_default`,
        `_meta_spec_minimal := meta_spec_minimal`,
        `_meta_outer_config := meta_outer_config`,
        `_meta_standalone_inner := meta_standalone_inner`,
        `_meta_standalone_outer := meta_standalone_outer`,
      ].join("\n") + "\n",
      join(repoRoot, "_meta_standalone_entry.disp"),
      { session: s },
    )
    const defOf = (nm: string): Tree => {
      const d = decls.find((x): x is Extract<Decl, { kind: "Def" }> => x.kind === "Def" && x.name === nm)
      if (!d) throw new Error(`buildStandaloneMetaOptElf64: missing export '${nm}'`)
      return d.tree
    }

    const buildPostProbes = (handles: Map<string, number>, firstSamples: Map<string, number[]>): Tree => {
      if (opts.includePostProbes === false) return encodeList(s, [])
      const probes: Tree[] = []
      for (const [name, fnH] of handles) {
        const samp = firstSamples.get(name)
        if (!samp || samp.length === 0) continue
        const expected = applyN(s, fnH as unknown as Tree, samp as unknown as Tree[])
        probes.push(
          s.fork(
            encodeStr(s, name),
            s.fork(
              fnH as unknown as Tree,
              s.fork(encodeList(s, samp as unknown as Tree[]), expected),
            ),
          ),
        )
      }
      return encodeList(s, probes)
    }

    const mode = opts.mode ?? "outer"
    let effTree: Tree
    if (mode === "inner") {
      const toolsH = applyN(s, defOf("_meta_tools"), [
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
      const cfgH = applyN(s, defOf("_meta_config"), [
        encodeStr(s, opts.stateDir ?? ""),
        encodeStr(s, opts.llmCmd ?? ""),
        encodeList(s, (opts.llmArgs ?? []).map(a => encodeStr(s, a))),
        encodeNat(s, opts.maxLlmRounds ?? 1),
        encodeNat(s, opts.simTopK ?? 4),
        encodeBool(s, opts.requireCert ?? true),
        encodeBool(s, opts.installLive ?? true),
        encodeNat(s, opts.targetSpeedupPct ?? 110),
      ])
      const ext = extractMetaTargets(
        ws, fe, harness, compiler, defOf("_meta_target"), opts.targets ?? [], repoRoot,
        { skipUnextractable: opts.skipUnextractable },
      )
      const probesH = buildPostProbes(ext.targetHandles, ext.firstSamples)
      const bundleH = s.fork(
        toolsH,
        s.fork(cfgH, s.fork(encodeList(s, ext.targetTrees), s.fork(encodeNat(s, opts.rounds ?? 1), probesH))),
      )
      effTree = s.apply(defOf("_meta_standalone_inner"), bundleH)
    } else {
      const baseHandlesH = applyN(s, defOf("_meta_base_handles"), [
        bound.emitFoModFn as unknown as Tree,
        bound.emitFoModOptFn as unknown as Tree,
        (bound.emitFoModMemoFn ?? bound.emitFoModOptFn) as unknown as Tree,
        harness.optFoModPseudosFn as unknown as Tree,
        harness.optFoModPseudosMemoFn as unknown as Tree,
        harness.assemblePseudosFn as unknown as Tree,
        harness.proposeFoCandsFn as unknown as Tree,
        harness.lowerLinmemModFn as unknown as Tree,
        harness.simFoModX4Fn as unknown as Tree,
        harness.verifyOptModFn as unknown as Tree,
        harness.verifyX86OptEmitFn as unknown as Tree,
        harness.verifyX86OptEmitMemoFn as unknown as Tree,
        harness.verifyX86LowerModFn as unknown as Tree,
        harness.verifyX86LowerModMemoFn as unknown as Tree,
        harness.verifyX86PseudoOptFn as unknown as Tree,
      ])
      const initSpecFn = opts.initSpec === "minimal" ? defOf("_meta_spec_minimal") : defOf("_meta_spec_default")
      const initSpecH = s.apply(initSpecFn, harness.defaultCpuModelH as unknown as Tree)
      const ocfgH = applyN(s, defOf("_meta_outer_config"), [
        encodeStr(s, opts.stateDir ?? ""),
        encodeStr(s, opts.llmCmd ?? ""),
        encodeList(s, (opts.llmArgs ?? []).map(a => encodeStr(s, a))),
        encodeBool(s, opts.requireCert ?? true),
        encodeBool(s, opts.installLive ?? true),
        encodeBool(s, opts.enableZeroLlmProposals ?? true),
        encodeNat(s, opts.minImprovePct ?? 102),
      ])
      const trainExt = extractMetaTargets(
        ws, fe, harness, compiler, defOf("_meta_target"), opts.trainTargets ?? [], repoRoot,
        { skipUnextractable: opts.skipUnextractable },
      )
      const heldoutExt = extractMetaTargets(
        ws, fe, harness, compiler, defOf("_meta_target"), opts.heldoutTargets ?? [], repoRoot,
        { skipUnextractable: opts.skipUnextractable },
      )
      if (heldoutExt.targetTrees.length === 0) {
        throw new Error("buildStandaloneMetaOptElf64: requires at least one extractable held-out target")
      }
      const probesH = buildPostProbes(heldoutExt.targetHandles, heldoutExt.firstSamples)
      const bundleH = s.fork(
        baseHandlesH,
        s.fork(
          ocfgH,
          s.fork(
            initSpecH,
            s.fork(
              encodeList(s, trainExt.targetTrees),
              s.fork(encodeList(s, heldoutExt.targetTrees), s.fork(encodeNat(s, opts.outerRounds ?? 1), probesH)),
            ),
          ),
        ),
      )
      effTree = s.apply(defOf("_meta_standalone_outer"), bundleH)
    }

    // Collect pre-compiled native `@x86` tools: compiler (3) + cert harness (8) + parser (`parse_disp_source`)
    const jitViews: X86StaticJitView[] = [...bound.jitViews, ...harness.jitViews]
    const parseView = fe.x86Views?.find(v => v.name === "parse_disp_source")
    if (parseView) jitViews.push(parseView)

    const elfBytes = emitStandaloneElf64IoWithJit(ws, elfEmitter, {
      fnBytes: IDENTITY_TREE_FN_BYTES,
      tconsts: [],
      args: [effTree as unknown as number],
      jitViews,
    })

    const absOut = resolve(repoRoot, opts.outPath)
    writeFileSync(absOut, elfBytes)
    chmodSync(absOut, 0o755)

    return {
      outPath: absOut,
      elfBytes: elfBytes.length,
      embeddedJitViews: jitViews.map(v => v.name),
      buildMs: performance.now() - t0,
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
    console.log(
      "usage: tsx scripts/meta-opt-x86.ts [--target=file.disp:fnName ...] [--max-targets=3] [--rounds=1] [--state-dir=.disp-cache/meta] [--profile=.disp-cache/profiles.json] [--llm=claude] [--llm-arg=...] [--llm-rounds=2] [--allow-exec=claude] [--strict-cert] [--record-io=trace.json | --replay-io=trace.json]\n" +
      "       tsx scripts/meta-opt-x86.ts --meta-outer [--outer-rounds=2] [--train-target=file.disp:fnName ...] [--heldout-target=file.disp:fnName ...] [--minimal-spec] [--no-zero-llm] [--emit-elf=/path/to/bin] [...]",
    )
    process.exit(0)
  }

  const parseTargetArg = (spec: string, flagName: string): DispMetaTargetSpec => {
    const idx = spec.lastIndexOf(":")
    if (idx <= 0) throw new Error(`invalid ${flagName}='${spec}' (expected file.disp:fnName)`)
    return { filePath: spec.slice(0, idx), fnName: spec.slice(idx + 1), raw: true }
  }

  const profilePath = valOf("profile") ?? DEFAULT_PROFILE_CACHE_PATH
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

  const emitElf = valOf("emit-elf")
  if (emitElf) {
    const isOuter = args.includes("--meta-outer")
    const trainRaw = valsOf("train-target")
    const heldoutRaw = valsOf("heldout-target")
    const targetRaw = valsOf("target")
    const built = buildStandaloneMetaOptElf64({
      outPath: emitElf,
      mode: isOuter ? "outer" : "inner",
      trainTargets: (trainRaw.length > 0 ? trainRaw : ["lib/raw_util.disp:raw_len"]).map(t => parseTargetArg(t, "--train-target")),
      heldoutTargets: (heldoutRaw.length > 0 ? heldoutRaw : ["lib/raw_util.disp:raw_rev"]).map(t => parseTargetArg(t, "--heldout-target")),
      targets: (targetRaw.length > 0 ? targetRaw : ["lib/raw_util.disp:raw_rev"]).map(t => parseTargetArg(t, "--target")),
      outerRounds: Number(valOf("outer-rounds") ?? 1),
      rounds: Number(valOf("rounds") ?? 1),
      initSpec: args.includes("--minimal-spec") ? "minimal" : "default",
      stateDir,
      llmCmd,
      llmArgs,
      maxLlmRounds: Number(valOf("llm-rounds") ?? 1),
      requireCert: !args.includes("--no-strict-cert"),
      installLive: !args.includes("--no-install"),
      enableZeroLlmProposals: !args.includes("--no-zero-llm"),
    })
    console.log(
      `[meta-opt-x86:elf64] emitted=${built.outPath} bytes=${built.elfBytes} ` +
      `jitViews=${built.embeddedJitViews.length} (${built.embeddedJitViews.join(",")}) buildMs=${Math.round(built.buildMs)}`,
    )
    return
  }

  if (args.includes("--meta-outer")) {
    const trainRaw = valsOf("train-target")
    const heldoutRaw = valsOf("heldout-target")
    const trainTargets = (trainRaw.length > 0 ? trainRaw : ["lib/raw_util.disp:raw_len"]).map(t => parseTargetArg(t, "--train-target"))
    const heldoutTargets = (heldoutRaw.length > 0 ? heldoutRaw : ["lib/raw_util.disp:raw_rev"]).map(t => parseTargetArg(t, "--heldout-target"))
    const res = await runDispOuterMetaOptimizer({
      trainTargets,
      heldoutTargets,
      outerRounds: Number(valOf("outer-rounds") ?? 2),
      initSpec: args.includes("--minimal-spec") ? "minimal" : "default",
      stateDir,
      llmCmd,
      llmArgs,
      requireCert: !args.includes("--no-strict-cert"),
      installLive: !args.includes("--no-install"),
      enableZeroLlmProposals: !args.includes("--no-zero-llm"),
      profilePath,
      host,
    })
    if (recorder && recordIo) {
      writeFileSync(resolve(recordIo), JSON.stringify(recorder.trace, null, 2) + "\n")
    }
    console.log(
      `[meta-opt-x86:outer] spec=${res.finalSpecSummary} heldoutScore=${res.heldoutScore ?? "+inf"} ` +
      `heldoutCycles=${res.heldoutCycles} heldoutBytes=${res.heldoutBytes} allCert=${res.allCertified} ` +
      `promoted=${res.promotedCount} rollbacks=${res.rollbackCount} llmCalls=${res.llmCalls} installed=${res.installedCount}`,
    )
    return
  }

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

  const targets: DispMetaTargetSpec[] = targetSpecsRaw.map(spec => parseTargetArg(spec, "--target"))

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
