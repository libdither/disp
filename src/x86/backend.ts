/// Practical Native x86-64 Compiler Driver, Bootstrap Cache, & Store Bridge (`src/x86/backend.ts`).
///
/// Compiles Disp `FoModule`s and `.disp` source files to native x86-64 machine code via Disp's own
/// `lib/x86/fo_x86.disp` (`x86_emit_fo_mod`), bootstrapped to Stage-1 native x86-64 once per process
/// so subsequent compilations run directly on silicon with zero Cranelift/Wasm involvement.
///
/// Provides first-class serialization (`X86ViewCode`), `RefinementStore` persistence (`recordX86View`),
/// and batch module compilation + morphism registration (`compileDispFilesToX86Store`).

import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../compile.js"
import type { CertKind } from "../core/provenance.js"
import type { Session } from "../eval/types.js"
import type { Tree } from "../eval/eager.js"
import { wasmEvalBackend, type WasmEvalSession } from "../eval/wasm-eval.js"
import { decodeNatHandle, encodeNatHandle } from "../graph/runtime.js"
import type { ViewMetrics, X86ViewCode } from "../graph/types.js"
import type { ProofReceipt, RefinementStore, RepresentationInfo, StoredView } from "../opt/store.js"
import {
  autoCompileDispFiles,
  encodeFoModuleToDisp,
  type FoModule,
} from "../../evaluators/wasm-eval/flywheel/auto-compile.js"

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
  compBytes?: Uint8Array
  compTconstsTernary?: string[]
  emitBytes?: Uint8Array
  emitTconstsTernary?: string[]
  bootstrapMs: number
}

const BOOTSTRAP_CACHE = new Map<string, CachedBootstrap>()

/// Clear the in-process Stage-1 native compiler cache (useful for cold bootstrap benchmarks).
export function clearX86BootstrapCache(): void {
  BOOTSTRAP_CACHE.clear()
}

function buildStage1Bootstrap(repoRoot: string): CachedBootstrap {
  const t0 = performance.now()
  const boot = wasmEvalBackend.createSession()
  try {
    const foX86Path = join(repoRoot, "lib", "x86", "fo_x86.disp")
    const emitPath = join(repoRoot, "lib", "x86", "emit.disp")

    // Try direct O(N) `x86_emit_fo_mod` first (single-pass compile + assemble)
    const { compiled: directC } = autoCompileDispFiles(boot, [foX86Path], {
      raw: true,
      filterNames: new Set(["x86_emit_fo_mod"]),
    })
    const directDef = directC.find(c => c.name === "x86_emit_fo_mod")

    if (directDef) {
      const { modHandle } = encodeFoModuleToDisp(boot, directDef.foModule)
      const pairH = boot.apply(directDef.handle, modHandle)
      const pc = boot.classify!(pairH)
      if (pc.tag !== "fork") throw new Error("Stage-0 x86_emit_fo_mod did not return (bytes, tconsts)")
      const emitFoBytes = boot.x86DecodeDispBytes!(pc.left)
      const emitFoTconstsTernary = decodeHandleList(boot, pc.right).map(h => boot.dumpTernary(h))
      return {
        mode: "emit_fo_mod",
        emitFoBytes,
        emitFoTconstsTernary,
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

export interface X86CompiledArtifact {
  bytes: Uint8Array
  tconsts: number[]
  viewCode: X86ViewCode
  compileMs: number
  bootstrapped: boolean
}

export interface X86NativeCompiler {
  readonly bootstrapped: boolean
  readonly bootstrapMode: "emit_fo_mod" | "two_pass" | "interpreted"
  readonly bootstrapMs: number
  readonly stage1Bytes?: Uint8Array
  compileFoModule(
    targetSession: WasmEvalSession,
    foMod: FoModule,
    opts?: { tactic?: string; cpuId?: string },
  ): X86CompiledArtifact
  dispose(): void
}

/// Create a reusable native x86-64 compiler backed by Disp's `lib/x86/fo_x86.disp`.
/// When `bootstrap` is true (default) and the host supports native x86-64 execution, Stage-1
/// machine code for `x86_emit_fo_mod` is bootstrapped once per process and executed directly in
/// `targetSession` with zero Cranelift/Wasm involvement and zero module-cache pollution.
export function createX86Compiler(opts: {
  bootstrap?: boolean
  repoRoot?: string
  forceCold?: boolean
} = {}): X86NativeCompiler {
  const repoRoot = resolve(opts.repoRoot ?? DEFAULT_ROOT)
  const wantBootstrap = opts.bootstrap ?? true

  let cached: CachedBootstrap | null = null
  if (wantBootstrap) {
    const probe = wasmEvalBackend.createSession()
    const supported = Boolean(probe.x86Supported?.())
    probe.dispose()
    if (supported) {
      if (opts.forceCold || !BOOTSTRAP_CACHE.has(repoRoot)) {
        cached = buildStage1Bootstrap(repoRoot)
        BOOTSTRAP_CACHE.set(repoRoot, cached)
      } else {
        cached = BOOTSTRAP_CACHE.get(repoRoot)!
      }
    }
  }

  // Lazy isolated interpreter session used only when `bootstrap: false` or non-x86 host
  let interpSession: WasmEvalSession | null = null
  let interpEmitFoFn: number | null = null
  let interpCompFn: number | null = null
  let interpEmitFn: number | null = null

  const ensureInterp = () => {
    if (interpSession) return
    interpSession = wasmEvalBackend.createSession()
    const foX86Path = join(repoRoot, "lib", "x86", "fo_x86.disp")
    const emitPath = join(repoRoot, "lib", "x86", "emit.disp")
    const items = parseProgram(
      `open use raw "${emitPath}"\nopen use raw "${foX86Path}"\n_emit_fo := x86_emit_fo_mod\n_comp := x86_compile_fo_mod\n_emit := x86_emit\n`,
      join(repoRoot, "_x86_interp_compiler.disp"),
      { session: interpSession as unknown as Session<Tree> },
    ) as unknown as Array<{ kind: string; name: string; tree: number }>
    interpEmitFoFn = items.find(i => i.kind === "Def" && i.name === "_emit_fo")?.tree ?? null
    interpCompFn = items.find(i => i.kind === "Def" && i.name === "_comp")?.tree ?? null
    interpEmitFn = items.find(i => i.kind === "Def" && i.name === "_emit")?.tree ?? null
  }

  return {
    bootstrapped: cached !== null,
    bootstrapMode: cached ? cached.mode : "interpreted",
    bootstrapMs: cached?.bootstrapMs ?? 0,
    stage1Bytes: cached?.emitFoBytes ?? cached?.compBytes,

    compileFoModule(targetSession, foMod, compOpts = {}): X86CompiledArtifact {
      const t0 = performance.now()
      const cpuId = compOpts.cpuId ?? targetSession.x86CpuInfo?.()?.cpuId

      if (cached && targetSession.x86Supported?.()) {
        const { modHandle } = encodeFoModuleToDisp(targetSession, foMod)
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
            memWords: foMod.memWords,
            tactic: compOpts.tactic ?? "fo_x86:emit_fo_mod",
            cpuId,
          })
          return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: true }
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
            memWords: foMod.memWords,
            tactic: compOpts.tactic ?? "fo_x86:two_pass",
            cpuId,
          })
          return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: true }
        }
      }

      // Interpreted Disp fallback (non-x86 host or `bootstrap: false`)
      ensureInterp()
      const s = interpSession!
      const { modHandle } = encodeFoModuleToDisp(s, foMod)
      let bytes: Uint8Array
      let tconstsInterp: number[]
      if (interpEmitFoFn !== null) {
        const pairH = s.apply(interpEmitFoFn, modHandle)
        const pc = s.classify!(pairH)
        if (pc.tag !== "fork") throw new Error("interpreted x86_emit_fo_mod did not return pair")
        bytes = s.x86DecodeDispBytes!(pc.left)
        tconstsInterp = decodeHandleList(s, pc.right)
      } else {
        const pairH = s.apply(interpCompFn!, modHandle)
        const pc = s.classify!(pairH)
        if (pc.tag !== "fork") throw new Error("interpreted x86_compile_fo_mod did not return pair")
        bytes = s.x86DecodeDispBytes!(s.apply(interpEmitFn!, pc.left))
        tconstsInterp = decodeHandleList(s, pc.right)
      }
      const tconsts = tconstsInterp.map(h => targetSession.loadTernary(s.dumpTernary(h)))
      const viewCode = encodeX86ViewCode(targetSession, bytes, tconsts, {
        kind: "x86-64-tree",
        memWords: foMod.memWords,
        tactic: compOpts.tactic ?? "fo_x86:interpreted",
        cpuId,
      })
      return { bytes, tconsts, viewCode, compileMs: performance.now() - t0, bootstrapped: false }
    },

    dispose() {
      interpSession?.dispose()
      interpSession = null
    },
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
      const art = compiler.compileFoModule(session, def.foModule)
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
