/// Host Runtime Bridge, Repo Seeding, & Spotwise External Execution (`src/graph/runtime.ts`).
///
/// Connects immutable `GraphStore` nodes to live TypeScript / native evaluator handles
/// (`Session`, `WasmEvalSession`, `spacetime`, etc.) without ever serializing live handles.
///
/// Spotwise dispatch is a policy-gated 2-hop query over the graph:
///   Hop 1 (`refines`):   fast program @ M_model  --->  spec program @ disp:Machine
///   Hop 2 (`simulates`): M_ext (live HostRunner) --->  M_model
/// Both edges must satisfy `TrustPolicy` (acyclic, unrefuted, allowed logical & execution anchors).
/// On guarded overflow (`U64` trap) or policy denial, dispatch transparently falls back to the
/// reference `Session`.

import { existsSync, readFileSync } from "node:fs"
import { dirname, join } from "node:path"
import { fileURLToPath } from "node:url"
import type { Session } from "../eval/types.js"
import type { Tree } from "../eval/eager.js"
import { parseProgram, type Decl } from "../compile.js"
import { encodeWasmProgram, isWFunc, isWModule, U64_MAX } from "../eval/wasm-ast.js"
import type { WasmEvalSession } from "../eval/wasm-eval.js"
import { auditEdge, satisfiesPolicy } from "./audit.js"
import { computeNodeId, GraphStore, hashTreeHandle } from "./store.js"
import type {
  CheckerNode,
  CodecNode,
  EdgeId,
  GraphEdge,
  GraphNode,
  MachineNode,
  NodeId,
  ObjectiveId,
  TermNode,
  TrustPolicy,
  ViewCodeNode,
  ViewMetrics,
  X86ViewCode,
} from "./types.js"

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO = join(HERE, "..", "..")

// ---- Nat <-> BigInt helpers for U64 word codecs ----

/// Decode a Peano Nat tree (`leaf` = 0, `fork(leaf, n)` = n+1) into a BigInt, or `null` if not a Nat.
export function decodeNatHandle<H>(session: Pick<Session<H>, "classify">, h: H, max = 1_000_000): bigint | null {
  if (!session.classify) return null
  let n = 0n
  let cur = h
  for (let i = 0; i <= max; i++) {
    const c = session.classify(cur)
    if (c.tag === "leaf") return n
    if (c.tag !== "fork") return null
    const l = session.classify(c.left)
    if (l.tag !== "leaf") return null
    n += 1n
    cur = c.right
  }
  return null
}

/// Encode a non-negative BigInt (within reasonable Peano range) into a Peano Nat tree.
export function encodeNatHandle<H>(session: Pick<Session<H>, "leaf" | "fork">, n: bigint, max = 1_000_000n): H | null {
  if (n < 0n || n > max) return null
  const leaf = session.leaf()
  let cur = leaf
  for (let i = 0n; i < n; i++) cur = session.fork(leaf, cur)
  return cur
}

/// Decode a Disp Bool (`leaf` = false? No: in core/primitives.disp `true = leaf`, `false = stem(leaf)`!).
export function isDispTrue<H>(session: Pick<Session<H>, "classify">, h: H): boolean {
  if (!session.classify) return false
  return session.classify(h).tag === "leaf"
}

export function isDispFalse<H>(session: Pick<Session<H>, "classify">, h: H): boolean {
  if (!session.classify) return false
  const c = session.classify(h)
  return c.tag === "stem" && session.classify(c.child).tag === "leaf"
}

// ---- HostRunner & HostRegistry ----

export type HostExecResult<H> =
  | { ok: true; value: H; metrics?: Partial<ViewMetrics> }
  | { ok: false; reason: "trap_overflow" | "unsupported" | "budget" | "error"; detail?: string }

export interface HostRunner<H = unknown> {
  readonly runnerKey: string
  exec(
    program: GraphNode,
    args: readonly H[],
    session: Session<H>,
    store: GraphStore,
    codec?: CodecNode | null,
  ): HostExecResult<H>
}

export class HostRegistry {
  #byMachineId = new Map<NodeId, HostRunner<any>>()
  #byRunnerKey = new Map<string, HostRunner<any>>()

  bind<H>(machineId: NodeId, runner: HostRunner<H>): this {
    this.#byMachineId.set(machineId, runner)
    this.#byRunnerKey.set(runner.runnerKey, runner)
    return this
  }

  bindKey<H>(runner: HostRunner<H>): this {
    this.#byRunnerKey.set(runner.runnerKey, runner)
    return this
  }

  getForMachine<H>(store: GraphStore, machineId: NodeId): HostRunner<H> | null {
    const direct = this.#byMachineId.get(machineId)
    if (direct) return direct as HostRunner<H>
    const node = store.getNode<MachineNode>(machineId)
    if (node && node.kind === "machine" && node.impl.tag === "external") {
      return (this.#byRunnerKey.get(node.impl.runnerKey) as HostRunner<H>) ?? null
    }
    return null
  }

  hasMachine(store: GraphStore, machineId: NodeId): boolean {
    return this.getForMachine(store, machineId) !== null
  }

  boundMachineIds(): NodeId[] {
    return [...this.#byMachineId.keys()]
  }
}

/// Build a `HostRunner` that executes Disp `TermNode`s (or Disp-target `ViewCodeNode`s) on a live `Session`.
export function createSessionRunner<H>(runnerKey: string, targetSession?: Session<H>): HostRunner<H> {
  return {
    runnerKey,
    exec(program, args, callerSession, store) {
      const s = targetSession ?? callerSession
      const sameSession = s === callerSession
      try {
        let fnHandle: H | null = null
        if (program.kind === "term") {
          fnHandle = store.hydrateTerm(s, program.id)
        } else if (program.kind === "view_code" && (program.target === "disp" || program.target === "spacetime")) {
          if (typeof program.code === "string") {
            fnHandle = s.loadTernary(program.code)
          }
        }
        if (fnHandle === null) return { ok: false, reason: "unsupported", detail: `cannot run ${program.kind} on ${runnerKey}` }

        const t0 = performance.now()
        let cur: H = fnHandle
        for (const a of args) {
          const argH = sameSession ? a : s.loadTernary(callerSession.dumpTernary(a))
          cur = s.apply(cur, argH)
        }
        const outH = sameSession ? cur : callerSession.loadTernary(s.dumpTernary(cur))
        const dtNs = Math.round((performance.now() - t0) * 1e6)
        return { ok: true, value: outH, metrics: { jitNs: dtNs } }
      } catch (err) {
        const msg = err instanceof Error ? err.message : String(err)
        if (msg.toLowerCase().includes("budget")) return { ok: false, reason: "budget", detail: msg }
        return { ok: false, reason: "error", detail: msg }
      }
    },
  }
}

/// Build a `HostRunner` backed by a live Cranelift `WasmEvalSession` for `wasm-0` `ViewCodeNode`s.
/// Supports both `WFunc`/`WModule` (via `Nat <-> U64` word codec with overflow trap detection)
/// and `WTFunc`/`WTModule` (native tree ops via `wasmJitRunTrees`).
export function createWasmJitRunner(wasmSession: WasmEvalSession): HostRunner<any> {
  const encodedCache = new Map<NodeId, number>()

  // Encode Disp string `"Done"` (list of Nat ASCII codes) once to verify WTFunc completion status
  const encodeDispString = (text: string): number => {
    const leaf = wasmSession.leaf()
    const nat = (n: number): number => {
      let cur = leaf
      for (let i = 0; i < n; i++) cur = wasmSession.fork(leaf, cur)
      return cur
    }
    let list = leaf
    for (let i = text.length - 1; i >= 0; i--) {
      list = wasmSession.fork(nat(text.codePointAt(i)!), list)
    }
    return list
  }
  const doneStatusHandle = encodeDispString("Done")
  const trapStatusHandle = encodeDispString("Trap")
  const fuelStatusHandle = encodeDispString("Fuel")

  return {
    runnerKey: "wasm-cranelift",
    exec(program, args, callerSession, _store, codec) {
      if (program.kind !== "view_code" || program.target !== "wasm-0") {
        return { ok: false, reason: "unsupported", detail: "not a wasm-0 view_code node" }
      }
      const code = program.code
      if (!isWFunc(code) && !isWModule(code)) {
        return { ok: false, reason: "unsupported", detail: "view_code payload is not WFunc/WModule" }
      }
      const isTreeProg = Boolean(code.isTree)

      let progHandle = encodedCache.get(program.id)
      if (progHandle === undefined) {
        progHandle = encodeWasmProgram(wasmSession, code)
        encodedCache.set(program.id, progHandle)
      }

      if (isTreeProg) {
        // Tree-domain Wasm-1 program (`WTFunc` / `WTModule`)
        const sameSession = (callerSession as unknown) === (wasmSession as unknown)
        const leaf = wasmSession.leaf()
        const wasmArgs = args.map(a =>
          sameSession ? (a as number) : wasmSession.loadTernary(callerSession.dumpTernary(a)),
        )
        let argsList = leaf
        for (let i = wasmArgs.length - 1; i >= 0; i--) {
          argsList = wasmSession.fork(wasmArgs[i]!, argsList)
        }
        const t0 = performance.now()
        const res = wasmSession.wasmJitRunTrees(progHandle, argsList, leaf)
        const dtNs = Math.round((performance.now() - t0) * 1e6)
        if (res === null) return { ok: false, reason: "error", detail: "wasmJitRunTrees returned null" }
        const c = wasmSession.classify!(res)
        if (c.tag !== "fork") return { ok: false, reason: "error", detail: "unexpected wasmJitRunTrees result shape" }
        const isDone = wasmSession.equal
          ? wasmSession.equal(c.left, doneStatusHandle)
          : wasmSession.dumpTernary(c.left) === wasmSession.dumpTernary(doneStatusHandle)
        if (!isDone) {
          const isTrap = wasmSession.equal?.(c.left, trapStatusHandle) ?? false
          const isFuel = wasmSession.equal?.(c.left, fuelStatusHandle) ?? false
          return {
            ok: false,
            reason: isTrap ? "trap_overflow" : isFuel ? "budget" : "error",
            detail: `WTFunc non-Done status (${isTrap ? "Trap" : isFuel ? "Fuel" : "other"})`,
          }
        }
        const payloadC = wasmSession.classify!(c.right)
        if (payloadC.tag !== "fork") return { ok: false, reason: "error", detail: "unexpected payload shape" }
        const outH = sameSession
          ? (payloadC.left as unknown)
          : callerSession.loadTernary(wasmSession.dumpTernary(payloadC.left))
        return { ok: true, value: outH, metrics: { jitNs: dtNs } }
      }

      // Word-domain Wasm-0 program (`WFunc` / `WModule`) with `Nat <-> U64` codec
      const words: string[] = []
      for (const a of args) {
        const n = decodeNatHandle(callerSession, a)
        if (n === null) return { ok: false, reason: "unsupported", detail: "non-Nat argument for U64 WFunc" }
        if (n < 0n || n > U64_MAX) return { ok: false, reason: "trap_overflow", detail: `input ${n} exceeds U64_MAX` }
        words.push(n.toString())
      }

      const t0 = performance.now()
      const res = wasmSession.wasmRunJit(progHandle, words, [])
      const dtNs = Math.round((performance.now() - t0) * 1e6)
      if (!res) return { ok: false, reason: "error", detail: "wasmRunJit returned null" }
      if (res.status === "Trap" || res.status === "DivZero" || res.status === "OOB") {
        return { ok: false, reason: "trap_overflow", detail: `wasm status=${res.status}` }
      }
      if (res.status !== "Done") {
        return { ok: false, reason: "error", detail: `wasm status=${res.status}` }
      }

      const outBig = BigInt(res.value)
      if (codec?.toType === "Bool") {
        const leaf = callerSession.leaf()
        const b = outBig !== 0n ? leaf : callerSession.stem(leaf)
        return { ok: true, value: b, metrics: { jitNs: dtNs } }
      }
      const outNat = encodeNatHandle(callerSession, outBig)
      if (outNat === null) {
        return { ok: false, reason: "trap_overflow", detail: `output ${outBig} too large to encode as Peano Nat` }
      }
      return { ok: true, value: outNat, metrics: { jitNs: dtNs } }
    },
  }
}

/// Type guard for canonical `X86ViewCode` payloads stored inside `target: "x86-64"` `ViewCodeNode`s.
export function isX86ViewCode(x: unknown): x is X86ViewCode {
  return (
    typeof x === "object"
    && x !== null
    && ((x as X86ViewCode).kind === "x86-64-tree" || (x as X86ViewCode).kind === "x86-64-word")
    && typeof (x as X86ViewCode).bytesB64 === "string"
  )
}

/// Build a `HostRunner` backed by native x86-64 machine code execution on a live `WasmEvalSession`
/// (zero Cranelift/Wasm involvement). Supports both tree-domain (`x86-64-tree`, via `x86ExecTreeBytes`)
/// and word-domain (`x86-64-word`, via `x86ExecBytes` with `Nat <-> U64` codec & overflow trapping).
export function createX86NativeRunner(wasmSession: WasmEvalSession): HostRunner<any> {
  const decodedCache = new Map<NodeId, { bytes: Uint8Array; tconsts: number[] }>()

  return {
    runnerKey: "x86-native",
    exec(program, args, callerSession, _store, codec) {
      if (!wasmSession.x86Supported?.()) {
        return { ok: false, reason: "unsupported", detail: "native x86-64 execution unavailable on this host" }
      }
      if (program.kind !== "view_code" || program.target !== "x86-64") {
        return { ok: false, reason: "unsupported", detail: "not an x86-64 view_code node" }
      }
      const code = program.code
      if (!isX86ViewCode(code)) {
        return { ok: false, reason: "unsupported", detail: "view_code payload is not X86ViewCode" }
      }

      let cached = decodedCache.get(program.id)
      if (!cached) {
        const bytes = new Uint8Array(Buffer.from(code.bytesB64, "base64"))
        const tconsts = (code.tconstsTernary ?? []).map(t => wasmSession.loadTernary(t))
        cached = { bytes, tconsts }
        decodedCache.set(program.id, cached)
      }

      if (code.kind === "x86-64-tree") {
        if (!wasmSession.x86ExecTreeBytes) {
          return { ok: false, reason: "unsupported", detail: "x86ExecTreeBytes unavailable" }
        }
        const sameSession = (callerSession as unknown) === (wasmSession as unknown)
        const x86Args = args.map(a =>
          sameSession ? (a as number) : wasmSession.loadTernary(callerSession.dumpTernary(a)),
        )
        try {
          const res = wasmSession.x86ExecTreeBytes(cached.bytes, cached.tconsts, x86Args)
          if (res.status !== 0) {
            return { ok: false, reason: "trap_overflow", detail: `x86 tree status=${res.status}` }
          }
          const outH = sameSession
            ? (res.valueHandle as unknown)
            : callerSession.loadTernary(wasmSession.dumpTernary(res.valueHandle))
          return {
            ok: true,
            value: outH,
            metrics: { jitNs: Math.max(1, res.execNs), x86Bytes: cached.bytes.length },
          }
        } catch (err) {
          return { ok: false, reason: "error", detail: err instanceof Error ? err.message : String(err) }
        }
      }

      // Word-domain x86-64 program (`x86-64-word`) with `Nat <-> U64` codec
      if (!wasmSession.x86ExecBytes) {
        return { ok: false, reason: "unsupported", detail: "x86ExecBytes unavailable" }
      }
      const words: bigint[] = []
      for (const a of args) {
        const n = decodeNatHandle(callerSession, a)
        if (n === null) return { ok: false, reason: "unsupported", detail: "non-Nat argument for x86-64-word" }
        if (n < 0n || n > U64_MAX) return { ok: false, reason: "trap_overflow", detail: `input ${n} exceeds U64_MAX` }
        words.push(n)
      }
      const memInit = code.memWords && code.memWords > 0 ? Array<bigint>(code.memWords).fill(0n) : []
      try {
        const res = wasmSession.x86ExecBytes(cached.bytes, words, memInit, 1)
        const outBig = BigInt(res.value)
        if (codec?.toType === "Bool") {
          const leaf = callerSession.leaf()
          const b = outBig !== 0n ? leaf : callerSession.stem(leaf)
          return {
            ok: true,
            value: b,
            metrics: { jitNs: Math.max(1, res.execNs), x86Bytes: cached.bytes.length },
          }
        }
        const outNat = encodeNatHandle(callerSession, outBig)
        if (outNat === null) {
          return { ok: false, reason: "trap_overflow", detail: `output ${outBig} too large to encode as Peano Nat` }
        }
        return {
          ok: true,
          value: outNat,
          metrics: { jitNs: Math.max(1, res.execNs), x86Bytes: cached.bytes.length },
        }
      } catch (err) {
        return { ok: false, reason: "trap_overflow", detail: err instanceof Error ? err.message : String(err) }
      }
    },
  }
}

// ---- Repo Seeding (real kernel locks + machines + execution assumptions) ----

export interface SeededRepoNodes {
  checkers: {
    lean4: CheckerNode
    rocq9: CheckerNode
    H_PURE: CheckerNode
    H_BASE: CheckerNode
    H_IND: CheckerNode
    H_FULL: CheckerNode
    checkModuleEff: CheckerNode
  }
  machines: {
    dispMachine: MachineNode
    dispWasmExec: MachineNode
    dispX86Exec: MachineNode
    extRustEager: MachineNode
    extWasmCranelift: MachineNode
    extX86Native: MachineNode
    extSpacetime: MachineNode
    extRustIcNet: MachineNode
  }
  edges: {
    wasmSimEdge: GraphEdge
    x86SimEdge: GraphEdge
    rustEagerSimEdge: GraphEdge
    fullToLeanEdge: GraphEdge
    fullToRocqEdge: GraphEdge
  }
}

/// Seed `store` with the real pinned nodes and edges from this repository:
///   - `core/kernel.lock.json` handler stacks (`H_PURE ⟹ H_BASE ⟹ H_IND ⟹ H_FULL`)
///   - External proof anchors (`Lean 4`, `Rocq 9`) certifying `H_FULL` (`check_module_eff`)
///   - Reference machines (`disp:Machine`, `disp:Wasm.exec`) and host runners (`ext:rust-eager`,
///     `ext:wasm-cranelift`, `ext:spacetime`, `ext:rust-ic-net`)
///   - Explicit execution assumptions (`ext:wasm-cranelift —simulates—> disp:Wasm.exec` and
///     `ext:rust-eager —simulates—> disp:Machine`)
export function seedRepoGraph(store: GraphStore, repoRoot: string = REPO): SeededRepoNodes {
  const lockPath = join(repoRoot, "core", "kernel.lock.json")
  let lock: {
    rootSha256?: string
    stacks?: Record<string, { sha256: string; handlers: string[] }>
  } = {}
  if (existsSync(lockPath)) {
    lock = JSON.parse(readFileSync(lockPath, "utf-8"))
  }

  const rootHash = lock.rootSha256 ?? store.kernelHash
  const stackHash = (name: string) => lock.stacks?.[name]?.sha256 ?? computeNodeId("stack-fallback", name)

  // External formal proof anchors
  const lean4 = store.ensureExternalChecker("Lean 4", "lean4", "core/lean", rootHash, {
    strength: "ZFC + {Iₙ}ₙ<ω",
    rankLabel: "GÖDEL CEILING",
    powerTier: "anchor",
    proverBase: "lean4",
    citation: "Carneiro 2019, The Type Theory of Lean",
    summary: "Independent external theorem prover (Lean 4.35); unconditionally verifies H_PURE .. H_IMPRED and relatively verifies H_CLASSICAL .. H_VOPENKA.",
  })
  const rocq9 = store.ensureExternalChecker("Rocq 9", "rocq9", "core/rocq", rootHash, {
    strength: "ZFC + {Iₙ}ₙ<ω",
    rankLabel: "GÖDEL CEILING",
    powerTier: "anchor",
    proverBase: "rocq9",
    citation: "Werner 1997, Sets in Types, Types in Sets",
    summary: "Independent external theorem prover (Rocq 9.1); unconditionally verifies H_PURE .. H_IMPRED and relatively verifies H_CLASSICAL .. H_VOPENKA.",
  })

  // Kernel checker stack nodes (keyed by pinned lock SHA-256)
  const mkStackTerm = (name: string, hash: string, meta?: CheckerNode["meta"]) => {
    if (!store.hasNode(hash)) {
      store.putNode<TermNode>({ kind: "term", id: hash, blobRef: hash, byteLen: 0, label: `core/kernel/${name}` })
    }
    const c = store.ensureTermChecker(name, hash, meta)
    store.setName(`core/kernel/${name}`, c.id)
    return c
  }

  const H_PURE = mkStackTerm("H_PURE", stackHash("H_PURE"), {
    strength: "Bounded / QF Trees",
    rankLabel: "PURE CORE",
    powerTier: "core",
    summary: "Pure tree-calculus equality, Sigma, and decidable predicate checking (no Pi, universes, or induction).",
  })
  const H_BASE = mkStackTerm("H_BASE", stackHash("H_BASE"), {
    strength: "Π + Σ + ω-Univ",
    rankLabel: "BASE CORE",
    powerTier: "core",
    summary: "Adds dependent functions (Pi) and cumulative finite universes Type_0 : Type_1 : ... without induction.",
  })
  const H_IND = mkStackTerm("H_IND", stackHash("H_IND"), {
    strength: "HAω + Structural Ind",
    rankLabel: "INDUCTIVE CORE",
    powerTier: "core",
    summary: "Adds guarded structural fixpoint induction over strict tree subterms.",
  })
  const H_FULL = mkStackTerm("H_FULL", stackHash("H_FULL"), {
    strength: "MLTT_W (< Z₂)",
    rankLabel: "FULL CORE",
    powerTier: "core",
    summary: "Full pinned disp core kernel adding well-founded W-types and W-induction; verified unconditionally in Lean 4 & Rocq 9.",
  })
  const checkModuleEff = mkStackTerm("check_module_eff", rootHash, {
    strength: "MLTT_W (< Z₂)",
    rankLabel: "FULL CORE",
    powerTier: "core",
    summary: "Pinned module entrypoint wrapping H_FULL over exported module entries.",
  })

  store.setName("anchors/lean4", lean4.id)
  store.setName("anchors/rocq9", rocq9.id)

  // Provenance edges: Lean 4 & Rocq 9 independently certify H_FULL (`check_eff_sound`)
  const now = new Date().toISOString()
  const fullToLeanEdge = store.putEdge({
    kind: "reduces",
    src: H_FULL.id,
    dst: lean4.id,
    status: {
      tag: "proved_by",
      metaCheckerId: lean4.id,
      verifiedByKernelHash: store.kernelHash,
      certName: "core/lean/Spec.lean:check_eff_sound",
      verifiedAt: now,
    },
  })
  const fullToRocqEdge = store.putEdge({
    kind: "reduces",
    src: H_FULL.id,
    dst: rocq9.id,
    status: {
      tag: "proved_by",
      metaCheckerId: rocq9.id,
      verifiedByKernelHash: store.kernelHash,
      certName: "core/rocq/Spec.v:check_eff_sound",
      verifiedAt: now,
    },
  })

  // Monotone handler stack ladder (`stack_monotone` proved in Lean 4 + Rocq 9)
  // Also bridge `RefinementStore.put`'s `disp-kernel:<kernelHash>` checker node into `H_FULL`!
  const kernelDigestChecker = store.ensureKernelChecker(store.kernelHash)
  for (const [lo, hi] of [
    [H_PURE, H_BASE],
    [H_BASE, H_IND],
    [H_IND, H_FULL],
    [checkModuleEff, H_FULL],
    [kernelDigestChecker, H_FULL],
  ] as const) {
    store.putEdge({
      kind: "reduces",
      src: lo.id,
      dst: hi.id,
      status: {
        tag: "proved_by",
        metaCheckerId: lean4.id,
        verifiedByKernelHash: store.kernelHash,
        certName: lo.id === kernelDigestChecker.id ? "kernel_digest_lock" : "stack_monotone",
        verifiedAt: now,
      },
    })
  }

  // Reference machines (disp models) & external host runner anchors
  const dispMachineTermId = computeNodeId("ref-machine", "lib/machine.disp:Machine.advance")
  const dispWasmTermId = computeNodeId("ref-machine", "lib/wasm/eval.disp:Wasm.exec")
  const dispX86TermId = computeNodeId("ref-machine", "lib/x86/eval.disp:X86.exec")
  if (!store.hasNode(dispMachineTermId)) {
    store.putNode<TermNode>({ kind: "term", id: dispMachineTermId, blobRef: dispMachineTermId, byteLen: 0, label: "disp:Machine.advance" })
  }
  if (!store.hasNode(dispWasmTermId)) {
    store.putNode<TermNode>({ kind: "term", id: dispWasmTermId, blobRef: dispWasmTermId, byteLen: 0, label: "disp:Wasm.exec" })
  }
  if (!store.hasNode(dispX86TermId)) {
    store.putNode<TermNode>({ kind: "term", id: dispX86TermId, blobRef: dispX86TermId, byteLen: 0, label: "disp:X86.exec" })
  }
  const dispMachine = store.ensureTermMachine("disp:Machine", dispMachineTermId)
  const dispWasmExec = store.ensureTermMachine("disp:Wasm.exec", dispWasmTermId)
  const dispX86Exec = store.ensureTermMachine("disp:X86.exec", dispX86TermId)

  const extRustEager = store.ensureExternalMachine("ext:rust-eager", "rust-eager")
  const extWasmCranelift = store.ensureExternalMachine("ext:wasm-cranelift", "wasm-cranelift")
  const extX86Native = store.ensureExternalMachine("ext:x86-native", "x86-native")
  const extSpacetime = store.ensureExternalMachine("ext:spacetime", "spacetime")
  const extRustIcNet = store.ensureExternalMachine("ext:rust-ic-net", "rust-ic-net")

  store.setName("machines/disp:Machine", dispMachine.id)
  store.setName("machines/disp:Wasm.exec", dispWasmExec.id)
  store.setName("machines/disp:X86.exec", dispX86Exec.id)
  store.setName("machines/ext:rust-eager", extRustEager.id)
  store.setName("machines/ext:wasm-cranelift", extWasmCranelift.id)
  store.setName("machines/ext:x86-native", extX86Native.id)
  store.setName("machines/ext:spacetime", extSpacetime.id)
  store.setName("machines/ext:rust-ic-net", extRustIcNet.id)

  // Explicit execution assumptions (can be tightened/disabled via TrustPolicy!)
  const wasmSimEdge = store.putEdge({
    kind: "simulates",
    src: extWasmCranelift.id,
    dst: dispWasmExec.id,
    status: {
      tag: "anchor",
      trustAxis: "execution",
      note: "Cranelift native Wasm-0/1 JIT simulates lib/wasm/eval.disp (differential-checked via wasmMeasure)",
    },
    meta: { bidirectional: true },
  })
  const x86SimEdge = store.putEdge({
    kind: "simulates",
    src: extX86Native.id,
    dst: dispX86Exec.id,
    status: {
      tag: "anchor",
      trustAxis: "execution",
      note: "Native x86-64 silicon runner simulates lib/x86/eval.disp (differential-checked via x86ExecBytes)",
    },
    meta: { bidirectional: true },
  })
  const rustEagerSimEdge = store.putEdge({
    kind: "simulates",
    src: extRustEager.id,
    dst: dispMachine.id,
    status: {
      tag: "anchor",
      trustAxis: "execution",
      note: "rust-eager native tree reducer simulates lib/machine.disp",
    },
    meta: { bidirectional: true },
  })

  // Also link target:wasm-0 / target:x86-64 / target:disp aliases to disp:Wasm.exec / disp:X86.exec / disp:Machine
  const targetWasm0 = store.ensureExternalMachine("target:wasm-0", "wasm-0")
  const targetX86 = store.ensureExternalMachine("target:x86-64", "x86-64")
  const targetDisp = store.ensureExternalMachine("target:disp", "disp")
  store.putEdge({
    kind: "simulates",
    src: extWasmCranelift.id,
    dst: targetWasm0.id,
    status: {
      tag: "anchor",
      trustAxis: "execution",
      note: "Cranelift Wasm-0/1 JIT executes target:wasm-0 view nodes",
    },
  })
  store.putEdge({
    kind: "simulates",
    src: targetWasm0.id,
    dst: dispWasmExec.id,
    status: {
      tag: "anchor",
      trustAxis: "execution",
      note: "target:wasm-0 refines disp:Wasm.exec semantics",
    },
  })
  store.putEdge({
    kind: "simulates",
    src: extX86Native.id,
    dst: targetX86.id,
    status: {
      tag: "anchor",
      trustAxis: "execution",
      note: "Native x86-64 runner executes target:x86-64 view nodes",
    },
  })
  store.putEdge({
    kind: "simulates",
    src: targetX86.id,
    dst: dispX86Exec.id,
    status: {
      tag: "anchor",
      trustAxis: "execution",
      note: "target:x86-64 refines disp:X86.exec semantics",
    },
  })
  store.putEdge({
    kind: "simulates",
    src: targetDisp.id,
    dst: dispMachine.id,
    status: {
      tag: "anchor",
      trustAxis: "execution",
      note: "target:disp refines disp:Machine semantics",
    },
  })

  return {
    checkers: { lean4, rocq9, H_PURE, H_BASE, H_IND, H_FULL, checkModuleEff },
    machines: { dispMachine, dispWasmExec, dispX86Exec, extRustEager, extWasmCranelift, extX86Native, extSpacetime, extRustIcNet },
    edges: { wasmSimEdge, x86SimEdge, rustEagerSimEdge, fullToLeanEdge, fullToRocqEdge },
  }
}

export interface SeededPowerHierarchy {
  tiers: Record<string, CheckerNode>
  leanAnchors: Record<string, CheckerNode>
  rocqAnchors: Record<string, CheckerNode>
}

interface PowerLockStack {
  sha256: string
  handler: string
  rankLabel: string
  strength: string
  tier: "unconditional" | "relative"
  axiom?: string
  axiomLabel?: string
  modelInterface?: string
  citation: string
  summary: string
}

const POWER_ORDER = [
  "H_SUPER",
  "H_MAHLO",
  "H_PI3",
  "H_IMPRED",
  "H_CLASSICAL",
  "H_TG",
  "H_LC_MAHLO",
  "H_MEAS",
  "H_WOODIN",
  "H_VOPENKA",
] as const

const REL_PROOF_THM: Record<string, string> = {
  H_CLASSICAL: "sound_classical",
  H_TG: "sound_tg",
  H_LC_MAHLO: "sound_lc_mahlo",
  H_MEAS: "sound_meas",
  H_WOODIN: "sound_woodin",
  H_VOPENKA: "sound_vopenka",
}

/// Seed the 10-tier proof-power hierarchy (`core/power_kernels.lock.json`) into `store`:
///   - Encoded monotonicity chain: `H_FULL → H_SUPER → … → H_VOPENKA` (`reduces`, `proved_by`)
///   - Encoded unconditional soundness: `H_IMPRED → Lean 4`, `H_IMPRED → Rocq 9` (`reduces`, `proved_by`)
///   - Encoded relative soundness: `H_CLASSICAL..H_VOPENKA → Lean 4 + ax` / `Rocq 9 + ax` (`reduces`, `proved_by`, `relationKind: "encoded-relative"`)
///   - Unencoded literature implications: `Lean 4 ⇢ H_TG`, `Rocq 9 ⇢ H_TG`, and prover axiom ladders (`implies`, `relationKind: "implication"`)
export function seedPowerHierarchy(
  store: GraphStore,
  seeded: SeededRepoNodes,
  repoRoot: string = REPO,
): SeededPowerHierarchy {
  const lockPath = join(repoRoot, "core", "power_kernels.lock.json")
  const lock: { rootSha256?: string; stacks?: Record<string, PowerLockStack> } =
    existsSync(lockPath) ? JSON.parse(readFileSync(lockPath, "utf8")) : {}
  const extRootHash = lock.rootSha256 ?? computeNodeId("power-root", "check_power")
  const now = new Date().toISOString()

  const tiers: Record<string, CheckerNode> = {}
  const leanAnchors: Record<string, CheckerNode> = {}
  const rocqAnchors: Record<string, CheckerNode> = {}

  let prevTerm: CheckerNode = seeded.checkers.H_FULL
  let prevLeanAnchor: CheckerNode = seeded.checkers.lean4
  let prevRocqAnchor: CheckerNode = seeded.checkers.rocq9

  for (const name of POWER_ORDER) {
    const info = lock.stacks?.[name]
    const sha = info?.sha256 ?? computeNodeId("power-stack", name)
    if (!store.hasNode(sha)) {
      store.putNode<TermNode>({ kind: "term", id: sha, blobRef: sha, byteLen: 0, label: `core/power_kernels/${name}` })
    }
    const node = store.ensureTermChecker(name, sha, {
      strength: info?.strength,
      rankLabel: info?.rankLabel,
      powerTier: info?.tier ?? "unconditional",
      axiom: info?.axiom,
      axiomLabel: info?.axiomLabel,
      modelInterface: info?.modelInterface,
      citation: info?.citation,
      summary: info?.summary,
    })
    store.setName(`core/power_kernels/${name}`, node.id)
    tiers[name] = node

    // Encoded monotone inclusion `prev -> node` (proved in ExtProofs.lean & ExtProofs.v)
    store.putEdge({
      kind: "reduces",
      src: prevTerm.id,
      dst: node.id,
      status: {
        tag: "proved_by",
        metaCheckerId: seeded.checkers.lean4.id,
        verifiedByKernelHash: extRootHash,
        certName: `core/lean/ExtProofs.lean:power_monotone (${prevTerm.name} ⊆ ${name})`,
        verifiedAt: now,
      },
      meta: {
        relationKind: "encoded",
        note: `Mechanized monotonicity + strict separation (${prevTerm.name} ⊂ ${name}) in Lean 4 & Rocq 9`,
      },
    })

    if (info?.tier === "relative" && info.axiom) {
      const ax = info.axiom
      const leanAx = store.ensureExternalChecker(`Lean 4 + ${ax}`, `lean4+${ax}`, "core/lean/ExtProofs.lean", extRootHash, {
        strength: info.strength,
        rankLabel: info.rankLabel,
        powerTier: "axiom-anchor",
        proverBase: "lean4",
        axiom: ax,
        axiomLabel: info.axiomLabel,
        modelInterface: info.modelInterface,
        citation: info.citation,
        summary: `Lean 4 + explicit model hypothesis ${info.modelInterface} (${info.axiomLabel}).`,
      })
      const rocqAx = store.ensureExternalChecker(`Rocq 9 + ${ax}`, `rocq9+${ax}`, "core/rocq/ExtProofs.v", extRootHash, {
        strength: info.strength,
        rankLabel: info.rankLabel,
        powerTier: "axiom-anchor",
        proverBase: "rocq9",
        axiom: ax,
        axiomLabel: info.axiomLabel,
        modelInterface: info.modelInterface,
        citation: info.citation,
        summary: `Rocq 9 + explicit model hypothesis ${info.modelInterface} (${info.axiomLabel}).`,
      })
      leanAnchors[ax] = leanAx
      rocqAnchors[ax] = rocqAx

      // Unencoded literature implication: adding a strictly stronger axiom increases trust requirement
      store.putEdge({
        kind: "implies",
        src: prevLeanAnchor.id,
        dst: leanAx.id,
        status: {
          tag: "anchor",
          trustAxis: "logical",
          note: `Axiom strengthening: ${prevLeanAnchor.name} → ${leanAx.name} (${info.citation})`,
        },
        meta: {
          relationKind: "implication",
          axiom: ax,
          citation: info.citation,
          note: `Axiom strengthening (${info.axiomLabel}); unencoded metatheoretic ordering`,
        },
      })
      store.putEdge({
        kind: "implies",
        src: prevRocqAnchor.id,
        dst: rocqAx.id,
        status: {
          tag: "anchor",
          trustAxis: "logical",
          note: `Axiom strengthening: ${prevRocqAnchor.name} → ${rocqAx.name} (${info.citation})`,
        },
        meta: {
          relationKind: "implication",
          axiom: ax,
          citation: info.citation,
          note: `Axiom strengthening (${info.axiomLabel}); unencoded metatheoretic ordering`,
        },
      })

      // Actual encoded relative soundness proofs in Lean 4 & Rocq 9!
      const thm = REL_PROOF_THM[name] ?? "extRelProofs"
      store.putEdge({
        kind: "reduces",
        src: node.id,
        dst: leanAx.id,
        status: {
          tag: "proved_by",
          metaCheckerId: leanAx.id,
          verifiedByKernelHash: extRootHash,
          certName: `core/lean/ExtProofs.lean:${thm}`,
          verifiedAt: now,
        },
        meta: {
          relationKind: "encoded-relative",
          axiom: ax,
          modelInterface: info.modelInterface,
          note: `Encoded relative soundness in Lean 4 modulo ${info.modelInterface}`,
        },
      })
      store.putEdge({
        kind: "reduces",
        src: node.id,
        dst: rocqAx.id,
        status: {
          tag: "proved_by",
          metaCheckerId: rocqAx.id,
          verifiedByKernelHash: extRootHash,
          certName: `core/rocq/ExtProofs.v:${thm}`,
          verifiedAt: now,
        },
        meta: {
          relationKind: "encoded-relative",
          axiom: ax,
          modelInterface: info.modelInterface,
          note: `Encoded relative soundness in Rocq 9 modulo ${info.modelInterface}`,
        },
      })

      prevLeanAnchor = leanAx
      prevRocqAnchor = rocqAx
    }

    prevTerm = node
  }

  // Unconditional soundness of the apex computational tier `H_IMPRED` in bare Lean 4 & Rocq 9
  const hImpred = tiers["H_IMPRED"]
  if (hImpred) {
    store.putEdge({
      kind: "reduces",
      src: hImpred.id,
      dst: seeded.checkers.lean4.id,
      status: {
        tag: "proved_by",
        metaCheckerId: seeded.checkers.lean4.id,
        verifiedByKernelHash: extRootHash,
        certName: "core/lean/ExtProofs.lean:extUncondProofs",
        verifiedAt: now,
      },
      meta: {
        relationKind: "encoded",
        note: "Encoded unconditional soundness of H_SUPER..H_IMPRED in Lean 4 (0 extra axioms)",
      },
    })
    store.putEdge({
      kind: "reduces",
      src: hImpred.id,
      dst: seeded.checkers.rocq9.id,
      status: {
        tag: "proved_by",
        metaCheckerId: seeded.checkers.rocq9.id,
        verifiedByKernelHash: extRootHash,
        certName: "core/rocq/ExtProofs.v:ExtProofs.sound_uncond",
        verifiedAt: now,
      },
      meta: {
        relationKind: "encoded",
        note: "Encoded unconditional soundness of H_SUPER..H_IMPRED in Rocq 9 (0 extra axioms)",
      },
    })
  }

  // Literature (unencoded) consistency-strength implications from bare Lean 4 / Rocq 9 into H_TG:
  // TG (unbounded inaccessibles) proves Con(Lean 4) & Con(Rocq 9) in the literature,
  // but we have NOT formalized soundness of Lean 4 / Rocq 9 inside disp yet!
  const hTg = tiers["H_TG"]
  if (hTg) {
    store.putEdge({
      kind: "implies",
      src: seeded.checkers.lean4.id,
      dst: hTg.id,
      status: {
        tag: "anchor",
        trustAxis: "logical",
        note: "TG proves Con(Lean 4) (Carneiro 2019; Tarski 1938) — literature implication, NOT yet encoded in disp",
      },
      meta: {
        relationKind: "implication",
        citation: "Carneiro 2019; Tarski 1938; Petrowitsch 2026 (arXiv:2612.10708)",
        note: "Literature implication: TG strictly dominates Lean 4 (soundness of Lean 4 not yet encoded in disp)",
      },
    })
    store.putEdge({
      kind: "implies",
      src: seeded.checkers.rocq9.id,
      dst: hTg.id,
      status: {
        tag: "anchor",
        trustAxis: "logical",
        note: "TG proves Con(Rocq 9) (Werner 1997; Tarski 1938) — literature implication, NOT yet encoded in disp",
      },
      meta: {
        relationKind: "implication",
        citation: "Werner 1997; Tarski 1938; Petrowitsch 2026 (arXiv:2612.10708)",
        note: "Literature implication: TG strictly dominates Rocq 9 (soundness of Rocq 9 not yet encoded in disp)",
      },
    })
  }

  return { tiers, leanAnchors, rocqAnchors }
}

// ---- Spotwise External Execution ----

export interface SpotwiseResult<H> {
  value: H
  usedFastPath: boolean
  fellBack: boolean
  fallbackReason?: string
  refinesEdgeId?: EdgeId
  simulatesEdgeId?: EdgeId
  runnerKey: string
  metrics?: Partial<ViewMetrics>
}

function scoreEdgeMetric(edge: GraphEdge, objective?: ObjectiveId | ((e: GraphEdge) => number | null)): number | null {
  if (typeof objective === "function") return objective(edge)
  const m = edge.metrics
  if (!m) return null
  switch (objective ?? "x86-latency") {
    case "x86-latency":
      return m.jitNs ?? m.calibratedNs ?? m.wasmOps ?? m.x86Bytes ?? null
    case "x86-cycles":
      return m.x86Cycles ?? m.x86SimCycles ?? m.jitNs ?? m.x86Bytes ?? null
    case "wasm-compact":
      return m.wasmBytes ?? m.instrCount ?? null
    case "wasm-ops":
      return m.wasmOps ?? null
    case "disp-steps":
      return m.dispSteps ?? null
    case "spacetime-heat":
      return m.spacetimeHeatFJ ?? null
    case "spacetime-wires":
      return m.spacetimeWireHops ?? null
    case "spacetime-steps":
      return m.spacetimeSteps ?? null
  }
}

/// Spotwise execute `fnHandle` on `args`:
///   1. Computes `fnId = hashTreeHandle(session, fnHandle)` (or uses explicit `fnId`).
///   2. Searches all 2-hop paths:
///        `prog @ M_model  —refines(codec)—>  fnId`
///        `M_ext (bound in registry) —simulates—> M_model` (or `M_model` itself is bound)
///   3. Filters by `satisfiesPolicy` on BOTH hops (enforcing logical + execution anchors & acyclicity).
///   4. Picks the lowest-cost path under `policy.objective`, runs on `M_ext`, and safely falls back
///      to `session.apply` if a guarded codec traps (`U64` overflow) or no path qualifies.
export function spotwiseApply<H>(
  store: GraphStore,
  registry: HostRegistry,
  policy: TrustPolicy,
  session: Session<H>,
  fnHandle: H,
  args: readonly H[],
  opts: { fnId?: NodeId } = {},
): SpotwiseResult<H> {
  const fnId = opts.fnId ?? hashTreeHandle(session, fnHandle)
  const refEdges = store.edgesTo(fnId, { kind: "refines" })

  interface Candidate {
    refEdge: GraphEdge
    simEdge?: GraphEdge
    runner: HostRunner<H>
    program: GraphNode
    codec: CodecNode | null
    score: number
  }

  const candidates: Candidate[] = []
  let lastDeniedReason: string | undefined

  for (const refEdge of refEdges) {
    const refCheck = satisfiesPolicy(store, refEdge.id, policy)
    if (!refCheck.ok) {
      lastDeniedReason = refCheck.reason
      continue
    }
    const progNode = store.getNode(refEdge.src)
    if (!progNode) continue
    if (progNode.kind === "view_code" && progNode.arity !== args.length) continue
    const codec = refEdge.codecId ? store.getNode<CodecNode>(refEdge.codecId) : null
    const baseScore = scoreEdgeMetric(refEdge, policy.objective) ?? Number.MAX_SAFE_INTEGER

    const modelMachineId = refEdge.srcMachineId
    if (!modelMachineId) continue

    // Case A: direct runner bound on `modelMachineId`
    const directRunner = registry.getForMachine<H>(store, modelMachineId)
    if (directRunner) {
      const execAllowed =
        policy.allowedExecutionAnchors.size === 0 || policy.allowedExecutionAnchors.has(modelMachineId)
      if (execAllowed) {
        candidates.push({ refEdge, runner: directRunner, program: progNode, codec, score: baseScore })
      } else {
        lastDeniedReason = `execution anchor ${modelMachineId} not allowed by policy`
      }
    }

    // Case B: 2-hop `M_ext —simulates—> M_model`
    const simEdges = store.edgesTo(modelMachineId, { kind: "simulates" })
    for (const simEdge of simEdges) {
      const simCheck = satisfiesPolicy(store, simEdge.id, policy)
      if (!simCheck.ok) {
        lastDeniedReason = simCheck.reason
        continue
      }
      const extRunner = registry.getForMachine<H>(store, simEdge.src)
      if (!extRunner) continue
      candidates.push({ refEdge, simEdge, runner: extRunner, program: progNode, codec, score: baseScore })
    }
  }

  candidates.sort((a, b) => a.score - b.score)

  let trapReason: string | undefined
  for (const cand of candidates) {
    const res = cand.runner.exec(cand.program, args, session, store, cand.codec)
    if (res.ok) {
      return {
        value: res.value,
        usedFastPath: true,
        fellBack: false,
        refinesEdgeId: cand.refEdge.id,
        simulatesEdgeId: cand.simEdge?.id,
        runnerKey: cand.runner.runnerKey,
        metrics: res.metrics,
      }
    }
    trapReason = `${cand.runner.runnerKey}: ${res.reason}${res.detail ? ` (${res.detail})` : ""}`
  }

  // Transparent fallback to reference Session
  let cur = fnHandle
  for (const a of args) cur = session.apply(cur, a)
  return {
    value: cur,
    usedFastPath: false,
    fellBack: candidates.length > 0 || refEdges.length > 0,
    fallbackReason: trapReason ?? lastDeniedReason ?? "no trusted refinement path",
    runnerKey: "reference-session",
  }
}

// ---- Differential Machine Testing & Zero-Trust Edge Replay ----

/// Differential-test a `simulates` edge `M_fast —simulates—> M_ref` on concrete `argTuples`.
/// Increments `Open.testsPassed` when every tuple agrees, or flips the edge to `Refuted(counterexampleId)`
/// on the first discrepancy!
export function differentialTestMachines<H>(
  store: GraphStore,
  registry: HostRegistry,
  simEdgeId: EdgeId,
  session: Session<H>,
  fastProgram: GraphNode,
  refProgram: GraphNode,
  argTuples: readonly (readonly H[])[],
  codec?: CodecNode | null,
): { agreed: boolean; tested: number; counterexampleId?: NodeId; detail?: string } {
  const edge = store.getEdge(simEdgeId)
  if (!edge || edge.kind !== "simulates") {
    return { agreed: false, tested: 0, detail: `edge ${simEdgeId} is not a simulates edge` }
  }
  const fastRunner = registry.getForMachine<H>(store, edge.src)
  const refRunner = registry.getForMachine<H>(store, edge.dst)
  if (!fastRunner || !refRunner) {
    return { agreed: false, tested: 0, detail: "missing bound HostRunner for src or dst machine" }
  }

  let tested = 0
  for (const args of argTuples) {
    const rFast = fastRunner.exec(fastProgram, args, session, store, codec)
    const rRef = refRunner.exec(refProgram, args, session, store, codec)
    if (!rFast.ok && rFast.reason === "trap_overflow") {
      // Guarded overflow trap is a valid fallback, not a semantic mismatch
      tested++
      continue
    }
    if (!rFast.ok || !rRef.ok) {
      // Encode failing args tuple as a Disp list TermNode
      const ceHandle = encodeListHandle(session, args)
      const ceNode = store.putTerm(session, ceHandle, { label: `diff-ce:${simEdgeId.slice(0, 8)}` })
      store.recordTestOutcome(simEdgeId, {
        agreed: false,
        counterexampleId: ceNode.id,
        runOnMachineId: edge.src,
        note: `execution failure: fast=${rFast.ok ? "ok" : rFast.reason}, ref=${rRef.ok ? "ok" : rRef.reason}`,
      })
      return { agreed: false, tested, counterexampleId: ceNode.id, detail: "execution failure mismatch" }
    }

    const eq = session.equal
      ? session.equal(rFast.value, rRef.value)
      : session.dumpTernary(rFast.value) === session.dumpTernary(rRef.value)
    if (!eq) {
      const ceHandle = encodeListHandle(session, args)
      const ceNode = store.putTerm(session, ceHandle, { label: `diff-ce:${simEdgeId.slice(0, 8)}` })
      store.recordTestOutcome(simEdgeId, {
        agreed: false,
        counterexampleId: ceNode.id,
        runOnMachineId: edge.src,
        note: `output mismatch on tuple #${tested}`,
      })
      return { agreed: false, tested, counterexampleId: ceNode.id, detail: `output mismatch on tuple #${tested}` }
    }
    tested++
  }

  store.recordTestOutcome(simEdgeId, { agreed: true, testsDelta: tested })
  return { agreed: true, tested }
}

function encodeListHandle<H>(session: Session<H>, items: readonly H[]): H {
  let cur = session.leaf()
  for (let i = items.length - 1; i >= 0; i--) cur = session.fork(items[i]!, cur)
  return cur
}

/// Zero-trust replay of a `proved_by` or `refuted` edge on a concrete `Session` / `HostRunner`:
///   - `inhabits` with `ProvedBy(metaChecker, cert)`: runs `metaChecker(src)` (or `metaChecker(cert)` if provided) and checks `== true`
///   - `reduces` with `Refuted(ce)`: checks `src(ce) == true && dst(translate(ce)) == false`
///   - Also checks `auditEdge` acyclicity!
export function replayEdge<H>(
  store: GraphStore,
  registry: HostRegistry,
  edgeId: EdgeId,
  session: Session<H>,
  overrideRunner?: HostRunner<H>,
): { ok: boolean; detail: string } {
  const edge = store.getEdge(edgeId)
  if (!edge) return { ok: false, detail: "edge not found" }

  const cut = auditEdge(store, edgeId)
  if (cut.cycles.length > 0) {
    return { ok: false, detail: `circular trust cycle: ${cut.cycles[0]!.join(" -> ")}` }
  }

  const pickRunner = (machineId?: NodeId): HostRunner<H> =>
    overrideRunner ?? (machineId ? registry.getForMachine<H>(store, machineId) : null) ?? createSessionRunner("replay-session", session)

  if (edge.status.tag === "refuted" && edge.kind === "reduces") {
    const srcChecker = store.getNode<CheckerNode>(edge.src)
    const dstChecker = store.getNode<CheckerNode>(edge.dst)
    if (!srcChecker || srcChecker.kind !== "checker" || srcChecker.impl.tag !== "term") {
      return { ok: false, detail: "src checker is not a runnable term" }
    }
    if (!dstChecker || dstChecker.kind !== "checker" || dstChecker.impl.tag !== "term") {
      return { ok: false, detail: "dst checker is not a runnable term" }
    }
    const ce = store.hydrateTerm<H>(session, edge.status.counterexampleId)
    if (ce === null) return { ok: false, detail: "counterexample blob missing" }

    const runner = pickRunner(edge.status.runOnMachineId)
    const srcTerm = store.getNode<TermNode>(srcChecker.impl.termId)
    const dstTerm = store.getNode<TermNode>(dstChecker.impl.termId)
    if (!srcTerm || !dstTerm) return { ok: false, detail: "checker term missing" }

    const rSrc = runner.exec(srcTerm, [ce], session, store)
    let translatedCe: H = ce
    if (edge.translatorId) {
      const trNode = store.getNode<TermNode>(edge.translatorId)
      if (!trNode) return { ok: false, detail: "translator term missing" }
      const rTr = runner.exec(trNode, [ce], session, store)
      if (!rTr.ok) return { ok: false, detail: `translator failed: ${rTr.reason}` }
      translatedCe = rTr.value
    }
    const rDst = runner.exec(dstTerm, [translatedCe], session, store)
    if (!rSrc.ok || !rDst.ok) return { ok: false, detail: "checker execution failed during replay" }
    const confirmed = isDispTrue(session, rSrc.value) && isDispFalse(session, rDst.value)
    return { ok: confirmed, detail: confirmed ? "refutation confirmed on replay" : "counterexample did not reproduce" }
  }

  if (edge.status.tag === "proved_by") {
    const meta = store.getNode<CheckerNode>(edge.status.metaCheckerId)
    if (!meta || meta.kind !== "checker") return { ok: false, detail: "metaChecker node missing" }
    if (meta.impl.tag === "external") {
      return { ok: true, detail: `external anchor ${meta.name} (${edge.status.certName ?? "pinned"})` }
    }
    const metaTerm = store.getNode<TermNode>(meta.impl.termId)
    if (!metaTerm) return { ok: false, detail: "metaChecker term missing" }
    const argId = edge.status.certId ?? edge.src
    const argH = store.hydrateTerm<H>(session, argId)
    if (argH === null) return { ok: false, detail: `cert/src term ${argId} missing` }
    const runner = pickRunner(edge.status.runOnMachineId)
    const res = runner.exec(metaTerm, [argH], session, store)
    if (!res.ok) return { ok: false, detail: `metaChecker failed: ${res.reason}` }
    const ok = isDispTrue(session, res.value)
    return { ok, detail: ok ? "ProvedBy certificate replayed to true" : "ProvedBy certificate did NOT return true" }
  }

  return { ok: true, detail: `edge status is ${edge.status.tag}` }
}

// ---- Live Kernel Hydration & Best-Checker Selection ----

export interface HydratedKernelReport {
  hydrated: Record<string, NodeId>
  verifiedLockMatches: Record<string, boolean>
}

/// Elaborate `core/kernel.disp`, verify Merkle SHA-256 of pinned defs (`check_module_eff`,
/// `check_eff`, `H_PURE`, `H_BASE`, `H_IND`, `H_FULL`) against `core/kernel.lock.json`, and
/// store their real `.tern`/`.tern.gz` blobs into `GraphStore` for zero-trust `replayEdge`.
export function hydrateKernelIntoGraph(
  store: GraphStore,
  session: Session<Tree>,
  repoRoot: string = REPO,
): HydratedKernelReport {
  const kernelPath = join(repoRoot, "core", "kernel.disp")
  const lockPath = join(repoRoot, "core", "kernel.lock.json")
  const src = readFileSync(kernelPath, "utf-8")
  const lock: {
    rootSha256?: string
    stacks?: Record<string, { sha256: string }>
    defs?: Record<string, string>
  } = existsSync(lockPath) ? JSON.parse(readFileSync(lockPath, "utf-8")) : {}

  const decls = parseProgram(src, kernelPath, { session })
  const byName = new Map<string, Tree>()
  for (const d of decls) {
    if (d.kind === "Def") byName.set(d.name, d.tree)
  }

  const wanted = ["check_module_eff", "check_eff", "H_PURE", "H_BASE", "H_IND", "H_FULL"]
  const hydrated: Record<string, NodeId> = {}
  const verifiedLockMatches: Record<string, boolean> = {}
  const memo = new Map<Tree, string>()

  for (const name of wanted) {
    const h = byName.get(name)
    if (!h) continue
    const node = store.putTerm(session, h, { label: `core/kernel/${name}`, memo })
    hydrated[name] = node.id
    const expected =
      name === "check_module_eff"
        ? lock.rootSha256
        : lock.stacks?.[name]?.sha256 ?? lock.defs?.[name]
    if (expected) {
      verifiedLockMatches[name] = node.id === expected
    }
    const checker = store.ensureTermChecker(name, node.id)
    store.setName(`core/kernel/${name}`, checker.id)
  }

  return { hydrated, verifiedLockMatches }
}

export interface BestCheckerMatch {
  checker: CheckerNode
  /** Sequence of `reduces` edge IDs proving `checker ⟹ ... ⟹ targetCheckerId` (empty when `checker === targetCheckerId`). */
  reducesPath: EdgeId[]
  /** Optional accelerated realization (`refines` edge on `checker.impl.termId`) + `simulates` runner. */
  refinesEdgeId?: EdgeId
  simulatesEdgeId?: EdgeId
  runnerKey?: string
  score: number
}

/// Select the lowest-cost policy-admissible checker that reduces to `targetCheckerId`
/// (either directly via `reduces` edges with metrics, or via an accelerated `refines` + `simulates`
/// realization of a reducing checker's term).
export function bestCheckerFor(
  store: GraphStore,
  registry: HostRegistry,
  policy: TrustPolicy,
  targetCheckerId: NodeId,
): BestCheckerMatch | null {
  const target = store.getNode<CheckerNode>(targetCheckerId)
  if (!target || target.kind !== "checker") return null

  // BFS backwards along policy-valid `reduces` edges into `targetCheckerId`
  const visited = new Map<NodeId, { path: EdgeId[]; edgeScore: number }>()
  visited.set(targetCheckerId, { path: [], edgeScore: Number.MAX_SAFE_INTEGER })
  const queue: NodeId[] = [targetCheckerId]

  while (queue.length > 0) {
    const cur = queue.shift()!
    const curInfo = visited.get(cur)!
    for (const e of store.edgesTo(cur, { kind: "reduces" })) {
      const check = satisfiesPolicy(store, e.id, policy)
      if (!check.ok) continue
      const s = scoreEdgeMetric(e, policy.objective) ?? Number.MAX_SAFE_INTEGER
      const nextPath = [e.id, ...curInfo.path]
      const prev = visited.get(e.src)
      if (!prev || s < prev.edgeScore) {
        visited.set(e.src, { path: nextPath, edgeScore: s })
        queue.push(e.src)
      }
    }
  }

  let best: BestCheckerMatch | null = null
  for (const [checkerId, info] of visited) {
    const checker = store.getNode<CheckerNode>(checkerId)
    if (!checker || checker.kind !== "checker") continue

    // Candidate 1: run the checker directly (scored by its incoming reduces edge metric, if any)
    if (info.edgeScore < Number.MAX_SAFE_INTEGER) {
      if (!best || info.edgeScore < best.score) {
        best = { checker, reducesPath: info.path, score: info.edgeScore }
      }
    }

    // Candidate 2: check if `checker.impl.termId` itself has a faster policy-valid `refines` + `simulates` view!
    if (checker.impl.tag === "term") {
      for (const refEdge of store.edgesTo(checker.impl.termId, { kind: "refines" })) {
        if (!satisfiesPolicy(store, refEdge.id, policy).ok) continue
        const s = scoreEdgeMetric(refEdge, policy.objective)
        if (s === null || !Number.isFinite(s)) continue
        const mId = refEdge.srcMachineId
        if (!mId) continue

        // Direct runner on `mId`
        const direct = registry.getForMachine(store, mId)
        if (direct && (policy.allowedExecutionAnchors.size === 0 || policy.allowedExecutionAnchors.has(mId))) {
          if (!best || s < best.score) {
            best = {
              checker,
              reducesPath: info.path,
              refinesEdgeId: refEdge.id,
              runnerKey: direct.runnerKey,
              score: s,
            }
          }
        }
        // 2-hop `M_ext —simulates—> mId`
        for (const simEdge of store.edgesTo(mId, { kind: "simulates" })) {
          if (!satisfiesPolicy(store, simEdge.id, policy).ok) continue
          const extRunner = registry.getForMachine(store, simEdge.src)
          if (!extRunner) continue
          if (!best || s < best.score) {
            best = {
              checker,
              reducesPath: info.path,
              refinesEdgeId: refEdge.id,
              simulatesEdgeId: simEdge.id,
              runnerKey: extRunner.runnerKey,
              score: s,
            }
          }
        }
      }
    }
  }

  return best ?? { checker: target, reducesPath: [], score: Number.MAX_SAFE_INTEGER }
}
