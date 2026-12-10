/// Flywheel -> GraphStore Bridge (`evaluators/wasm-eval/flywheel/graph-bridge.ts`).
///
/// Connects the proof-producing Disp e-graph (`disp-egraph.ts`) and Cranelift Wasm-0/1
/// candidates (`ast.ts`, `wasm-eval.ts`) directly into `optimizeTermInGraph` (`src/graph/flywheel.ts`)
/// so Red-team falsification, Blue-team acyclic certification, and Pareto frontier tracking
/// run uniformly over `GraphStore`.

import type { Session } from "../../../src/eval/types.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { WasmEvalSession, X86BenchOpts } from "../../../src/eval/wasm-eval.js"
import type { WFunc, WModule } from "./ast.js"
import {
  optimizeDispTerm,
  formatDispTerm,
  type DispOptResult,
  type DispTerm,
  type DispRewriteRule,
} from "./disp-egraph.js"
import {
  computeNodeId,
  createSessionRunner,
  createWasmJitRunner,
  createX86NativeRunner,
  decodeNatHandle,
  optimizeTermInGraph,
  type CodecNode,
  type GraphStore,
  type HostRegistry,
  type NodeId,
  type OptimizeTermReport,
  type ViewCodeNode,
  type ViewMetrics,
  type X86ViewCode,
} from "../../../src/graph/index.js"

export interface EgraphBridgeOpts<H> {
  specName: string
  specTerm: DispTerm
  specNodeId: NodeId
  specMachineId: NodeId
  metaCheckerId: NodeId
  /** Compile the e-graph's rewritten `DispTerm` back into a live Disp tree handle in `session`. */
  compileTerm: (term: DispTerm, session: Session<H>) => H
  testTuples: readonly (readonly H[])[]
  rules?: readonly DispRewriteRule[]
}

/// Run the proof-producing Disp e-graph on `specTerm`, compile the rewritten candidate, and
/// Red-team + Blue-team it directly into `GraphStore` via `optimizeTermInGraph`.
export function runEgraphIntoGraph<H>(
  store: GraphStore,
  registry: HostRegistry,
  session: Session<H>,
  opts: EgraphBridgeOpts<H>,
): { egraph: DispOptResult; graphReport: OptimizeTermReport | null } {
  const egraph = optimizeDispTerm(opts.specTerm, { rules: opts.rules })
  if (!egraph.improved) {
    return { egraph, graphReport: null }
  }

  const candHandle = opts.compileTerm(egraph.optimized, session)
  const candNode = store.putTerm(session, candHandle, {
    label: `${opts.specName}:egraph(${formatDispTerm(egraph.optimized).slice(0, 40)})`,
  })

  if (!registry.hasMachine(store, opts.specMachineId)) {
    registry.bind(opts.specMachineId, createSessionRunner("egraph-session", session))
  }

  const graphReport = optimizeTermInGraph(store, registry, session, {
    specName: opts.specName,
    specNodeId: opts.specNodeId,
    specMachineId: opts.specMachineId,
    testTuples: opts.testTuples,
    candidates: [
      {
        label: `egraph:${egraph.rulesUsed.join("+") || "opt"}`,
        node: candNode,
        machineId: opts.specMachineId,
        metrics: { dispSteps: egraph.costAfter },
      },
    ],
    certify: () => ({
      metaCheckerId: opts.metaCheckerId,
      verifiedByKernelHash: store.kernelHash,
      certName: egraph.lemmasUsed.join(" ; ") || "egraph_path",
      rulesUsed: egraph.rulesUsed,
      dispProof: egraph.proof.map(s => `${s.ruleName}:${s.lemma}`).join(" | "),
    }),
  })

  return { egraph, graphReport }
}

export interface WasmBridgeOpts {
  specName: string
  specNodeId: NodeId
  specMachineId: NodeId
  wasmMachineId: NodeId
  metaCheckerId: NodeId
  arity: number
  candidates: ReadonlyArray<{
    label: string
    code: WFunc | WModule
    codec?: CodecNode | null
    certName?: string
  }>
  testTuples: readonly (readonly Tree[])[]
}

/// Feed Wasm-0/1 candidate programs (e.g. from `proposer.ts` or `auto-compile.ts`) directly into
/// `optimizeTermInGraph` using a live Cranelift `WasmEvalSession`, recording refuted counterexamples
/// and certified winners straight into `GraphStore`.
export function runWasmCandidatesIntoGraph(
  store: GraphStore,
  registry: HostRegistry,
  wasmSession: WasmEvalSession,
  opts: WasmBridgeOpts,
): OptimizeTermReport {
  const session = wasmSession as unknown as Session<Tree>
  if (!registry.hasMachine(store, opts.wasmMachineId)) {
    registry.bind(opts.wasmMachineId, createWasmJitRunner(wasmSession))
  }
  if (!registry.hasMachine(store, opts.specMachineId)) {
    registry.bind(opts.specMachineId, createSessionRunner("wasm-ref-session", session))
  }

  const proposals = opts.candidates.map(c => {
    const viewNode: ViewCodeNode = store.putNode({
      kind: "view_code",
      id: computeNodeId("view:wasm", { specName: opts.specName, label: c.label, code: c.code }),
      target: "wasm-0",
      tier: 2,
      arity: opts.arity,
      code: c.code,
      label: `${opts.specName}@wasm(${c.label})`,
    })
    return {
      label: c.label,
      node: viewNode,
      machineId: opts.wasmMachineId,
      codec: c.codec ?? null,
    }
  })

  return optimizeTermInGraph(store, registry, session, {
    specName: opts.specName,
    specNodeId: opts.specNodeId,
    specMachineId: opts.specMachineId,
    testTuples: opts.testTuples,
    candidates: proposals,
    score: m => m.jitNs ?? m.wasmOps ?? null,
    certify: cand => {
      const orig = opts.candidates.find(c => c.label === cand.label)
      if (!orig?.certName) return null
      return {
        metaCheckerId: opts.metaCheckerId,
        verifiedByKernelHash: store.kernelHash,
        certName: orig.certName,
      }
    },
  })
}

export interface X86BridgeCandidate {
  label: string
  code: X86ViewCode
  codec?: CodecNode | null
  certName?: string
  metrics?: Partial<ViewMetrics>
  benchArgs?: readonly bigint[]
  benchMemInit?: readonly bigint[]
  benchOpts?: X86BenchOpts
}

export interface X86BridgeOpts {
  specName: string
  specNodeId: NodeId
  specMachineId: NodeId
  /** Model machine ID recorded on emitted `refines` edges (e.g. `seeded.machines.dispX86Exec.id`). */
  x86MachineId: NodeId
  /** Optional external execution anchor machine ID to bind in `registry` (e.g. `seeded.machines.extX86Native.id`). */
  execMachineId?: NodeId
  metaCheckerId: NodeId
  arity: number
  candidates: readonly X86BridgeCandidate[]
  testTuples: readonly (readonly Tree[])[]
  /** Measure real hardware cycles via `x86BenchCycles` on surviving `"x86-64-word"` candidates (default: true). */
  measureCycles?: boolean
}

/// Feed native x86-64 candidate programs (`X86ViewCode`, either `"x86-64-tree"` or `"x86-64-word"`)
/// directly into `optimizeTermInGraph` using `createX86NativeRunner`:
///   - Red-team falsifies buggy candidates on `testTuples` and persists counterexamples.
///   - Blue-team certifies surviving candidates with acyclic `ProvedBy` edges.
///   - Surviving `"x86-64-word"` candidates are optionally benchmarked on real silicon (`x86BenchCycles`)
///     and ranked by `x86Cycles ?? x86SimCycles ?? jitNs ?? x86Bytes`.
export function runX86CandidatesIntoGraph(
  store: GraphStore,
  registry: HostRegistry,
  wasmSession: WasmEvalSession,
  opts: X86BridgeOpts,
): OptimizeTermReport {
  const session = wasmSession as unknown as Session<Tree>
  const x86Runner = createX86NativeRunner(wasmSession)
  registry.bindKey(x86Runner)
  if (opts.execMachineId && !registry.hasMachine(store, opts.execMachineId)) {
    registry.bind(opts.execMachineId, x86Runner)
  }
  if (!registry.hasMachine(store, opts.specMachineId)) {
    registry.bind(opts.specMachineId, createSessionRunner("x86-ref-session", session))
  }

  const cpuId = wasmSession.x86CpuInfo?.()?.cpuId
  const candByViewId = new Map<NodeId, { cand: X86BridgeCandidate; bytes: Uint8Array }>()

  const proposals = opts.candidates.map(c => {
    const bytes = new Uint8Array(Buffer.from(c.code.bytesB64, "base64"))
    if (c.codec) store.putNode(c.codec)
    const viewNode: ViewCodeNode = store.putNode({
      kind: "view_code",
      id: computeNodeId("view:x86-64", { specName: opts.specName, label: c.label, code: c.code }),
      target: "x86-64",
      tier: 2,
      arity: opts.arity,
      code: c.code,
      label: `${opts.specName}@x86-64(${c.label})`,
    })
    candByViewId.set(viewNode.id, { cand: c, bytes })
    const metrics: ViewMetrics = {
      x86Bytes: bytes.length,
      ...(cpuId ? { x86CpuId: cpuId } : {}),
      ...(c.metrics ?? {}),
    }
    return {
      label: c.label,
      node: viewNode,
      machineId: opts.x86MachineId,
      codec: c.codec ?? null,
      metrics,
      evalArgs: (args: readonly Tree[]) => x86Runner.exec(viewNode, args, session, store, c.codec ?? null),
    }
  })

  const scoreFn = (m: ViewMetrics) => m.x86Cycles ?? m.x86SimCycles ?? m.jitNs ?? m.x86Bytes ?? null

  const report = optimizeTermInGraph(store, registry, session, {
    specName: opts.specName,
    specNodeId: opts.specNodeId,
    specMachineId: opts.specMachineId,
    testTuples: opts.testTuples,
    candidates: proposals,
    score: scoreFn,
    certify: cand => {
      const orig = opts.candidates.find(c => c.label === cand.label)
      if (!orig?.certName) return null
      return {
        metaCheckerId: opts.metaCheckerId,
        verifiedByKernelHash: store.kernelHash,
        certName: orig.certName,
      }
    },
  })

  // Measure real hardware cycles only on Red-team-verified surviving candidates (both word & tree!)
  if (opts.measureCycles !== false && wasmSession.x86Supported?.()) {
    let anyMeasured = false
    for (const edgeId of report.survivingEdges) {
      const edge = store.getEdge(edgeId)
      if (!edge) continue
      const entry = candByViewId.get(edge.src)
      if (!entry) continue

      if (entry.cand.code.kind === "x86-64-tree" && wasmSession.x86BenchTreeCycles && opts.testTuples.length > 0) {
        const lastTuple = opts.testTuples[opts.testTuples.length - 1]! as unknown as number[]
        const tconsts = (entry.cand.code.tconstsTernary ?? []).map(t => wasmSession.loadTernary(t))
        const bench = wasmSession.x86BenchTreeCycles(entry.bytes, tconsts, lastTuple, {
          memWords: entry.cand.code.memWords ?? 0,
          warmup: entry.cand.benchOpts?.warmup ?? 3,
          samples: entry.cand.benchOpts?.samples ?? 9,
        })
        if (bench.status === 0 && bench.samplesCollected > 0) {
          edge.metrics = {
            ...(edge.metrics ?? {}),
            x86Cycles: Math.round(bench.medianCycles * 100) / 100,
            jitNs: Math.max(1, Math.round(bench.medianNs)),
            x86CpuId: bench.cpuId,
          }
          store.putEdge(edge)
          anyMeasured = true
        }
        continue
      }

      if (entry.cand.code.kind !== "x86-64-word" || !wasmSession.x86BenchCycles) continue

      let benchWords: bigint[] | null = entry.cand.benchArgs ? [...entry.cand.benchArgs] : null
      if (!benchWords && opts.testTuples.length > 0) {
        const lastTuple = opts.testTuples[opts.testTuples.length - 1]!
        const decoded: bigint[] = []
        let allNat = true
        for (const a of lastTuple) {
          const n = decodeNatHandle(session, a)
          if (n === null) { allNat = false; break }
          decoded.push(n)
        }
        if (allNat) benchWords = decoded
      }
      if (!benchWords) continue

      const memInit = entry.cand.benchMemInit
        ? [...entry.cand.benchMemInit]
        : (entry.cand.code.memWords && entry.cand.code.memWords > 0
            ? Array<bigint>(entry.cand.code.memWords).fill(0n)
            : [])
      const bench = wasmSession.x86BenchCycles(
        entry.bytes,
        benchWords,
        memInit,
        entry.cand.benchOpts ?? { warmup: 8, samples: 11, alignOffsets: [0, 16] },
      )
      edge.metrics = {
        ...(edge.metrics ?? {}),
        x86Cycles: Math.round(bench.medianCycles * 100) / 100,
        x86CpuId: bench.cpuId,
      }
      store.putEdge(edge)
      anyMeasured = true
    }

    if (anyMeasured) {
      const certSet = new Set(report.certifiedEdges)
      const preferCert = certSet.size > 0
      let bestEdgeId: NodeId | null = null
      let bestScore: number | null = null
      for (const edgeId of report.survivingEdges) {
        if (preferCert && !certSet.has(edgeId)) continue
        const edge = store.getEdge(edgeId)
        if (!edge?.metrics) continue
        const sc = scoreFn(edge.metrics)
        if (sc !== null && Number.isFinite(sc) && (bestScore === null || sc < bestScore)) {
          bestScore = sc
          bestEdgeId = edgeId
        }
      }
      if (bestEdgeId !== null) {
        report.bestEdgeId = bestEdgeId
        report.bestScore = bestScore
      }
    }
  }

  return report
}
