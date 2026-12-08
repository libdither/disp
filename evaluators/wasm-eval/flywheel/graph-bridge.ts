/// Flywheel -> GraphStore Bridge (`evaluators/wasm-eval/flywheel/graph-bridge.ts`).
///
/// Connects the proof-producing Disp e-graph (`disp-egraph.ts`) and Cranelift Wasm-0/1
/// candidates (`ast.ts`, `wasm-eval.ts`) directly into `optimizeTermInGraph` (`src/graph/flywheel.ts`)
/// so Red-team falsification, Blue-team acyclic certification, and Pareto frontier tracking
/// run uniformly over `GraphStore`.

import type { Session } from "../../../src/eval/types.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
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
  optimizeTermInGraph,
  type CodecNode,
  type GraphStore,
  type HostRegistry,
  type NodeId,
  type OptimizeTermReport,
  type ViewCodeNode,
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
