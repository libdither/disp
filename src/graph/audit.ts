/// Graph Trust Auditor & Epistemic Analyzer (`src/graph/audit.ts`).
///
/// Enforces the Gödel–Löb / Veltman graph invariants over a `GraphStore`:
///   1. Acyclicity of the vertical trust-certification subgraph (`ProvedBy` / `Reduces` / `Simulates`
///      justification chains must never form a cycle — no checker may certify its own soundness).
///   2. Minimal anchor cut: computes the exact logical anchors (`Lean 4`, `Rocq 9`, `H_FULL`) and
///      execution anchors (`ext:rust-eager`, `ext:wasm-cranelift`) plus any `Open`/`Refuted`
///      dependencies underlying any edge.
///   3. Policy evaluation (`satisfiesPolicy`): gates spotwise execution and checker selection.

import type {
  AnchorCut,
  EdgeId,
  GraphAuditReport,
  GraphEdge,
  NodeId,
  TrustPolicy,
} from "./types.js"
import type { GraphStore } from "./store.js"

/// Extract directed trust-justification dependencies for one edge:
///   - `proved_by`: depends on `metaCheckerId` (logical) and optionally `runOnMachineId` (execution)
///   - `refines` / `reduces` / `simulates`: also inherits `srcMachineId` / `dstMachineId` when present
interface NodeJustification {
  logicalDeps: NodeId[]
  executionDeps: NodeId[]
  viaEdges: EdgeId[]
  isLogicalAnchor: boolean
  isExecutionAnchor: boolean
  openEdges: EdgeId[]
  refutedEdges: EdgeId[]
}

/// Inspect how a node `nodeId` is justified in `store` (as a checker or machine):
///   - A `checker` node is justified by outgoing `reduces` edges (e.g. `K -> H_FULL`) OR
///     incoming/outgoing `anchor` / `proved_by` edges (e.g. `H_FULL <- Lean 4`).
///   - A `machine` node is justified by outgoing `simulates` edges (e.g. `ext:wasm-cranelift -> disp:Wasm.exec`).
///   - If a checker/machine has no non-anchor justification edges, it is itself a root anchor on its axis!
function nodeJustification(store: GraphStore, nodeId: NodeId): NodeJustification {
  const out: NodeJustification = {
    logicalDeps: [],
    executionDeps: [],
    viaEdges: [],
    isLogicalAnchor: false,
    isExecutionAnchor: false,
    openEdges: [],
    refutedEdges: [],
  }
  const node = store.getNode(nodeId)
  if (!node) return out

  if (node.kind === "checker") {
    // External checkers (e.g. Lean 4, Rocq 9) with no outgoing reduces edges are logical anchors.
    const outReduces = store.edgesFrom(nodeId, { kind: "reduces" })
    if (outReduces.length === 0) {
      out.isLogicalAnchor = true
      return out
    }
    for (const e of outReduces) {
      out.viaEdges.push(e.id)
      if (e.status.tag === "refuted") {
        out.refutedEdges.push(e.id)
      } else if (e.status.tag === "anchor") {
        if (e.status.trustAxis === "logical") out.logicalDeps.push(e.dst)
        else out.executionDeps.push(e.dst)
      } else if (e.status.tag === "proved_by") {
        // Proving `nodeId reduces to e.dst` via `metaCheckerId` relies on BOTH `e.dst` and `metaCheckerId`!
        out.logicalDeps.push(e.dst)
        if (e.status.metaCheckerId !== e.dst) out.logicalDeps.push(e.status.metaCheckerId)
        if (e.status.runOnMachineId) out.executionDeps.push(e.status.runOnMachineId)
      } else if (e.status.tag === "open") {
        out.openEdges.push(e.id)
        out.logicalDeps.push(e.dst)
      }
    }
    return out
  }

  if (node.kind === "machine") {
    const outSims = store.edgesFrom(nodeId, { kind: "simulates" })
    if (outSims.length === 0) {
      out.isExecutionAnchor = true
      return out
    }
    for (const e of outSims) {
      out.viaEdges.push(e.id)
      if (e.status.tag === "refuted") {
        out.refutedEdges.push(e.id)
      } else if (e.status.tag === "anchor") {
        out.isExecutionAnchor = true
        out.executionDeps.push(e.dst)
      } else if (e.status.tag === "proved_by") {
        out.logicalDeps.push(e.status.metaCheckerId)
        out.executionDeps.push(e.dst)
        if (e.status.runOnMachineId) out.executionDeps.push(e.status.runOnMachineId)
      } else if (e.status.tag === "open") {
        out.openEdges.push(e.id)
        out.executionDeps.push(e.dst)
      }
    }
    return out
  }

  return out
}

/// Compute the minimal anchor cut and detect any circular-trust cycles reachable from `edgeId`.
export function auditEdge(store: GraphStore, edgeId: EdgeId): AnchorCut {
  const edge = store.getEdge(edgeId)
  if (!edge) {
    return {
      sound: false,
      cycles: [],
      logicalAnchors: [],
      executionAnchors: [],
      openEdges: [],
      refutedEdges: [],
      missingNodes: [edgeId],
    }
  }

  const logicalAnchors = new Set<NodeId>()
  const executionAnchors = new Set<NodeId>()
  const openEdges = new Set<EdgeId>()
  const refutedEdges = new Set<EdgeId>()
  const missingNodes = new Set<NodeId>()
  const cycles: NodeId[][] = []

  const visited = new Set<NodeId>()
  const onStack: NodeId[] = []
  const stackSet = new Set<NodeId>()

  const visitNode = (nodeId: NodeId, expectedAxis: "logical" | "execution") => {
    if (stackSet.has(nodeId)) {
      const idx = onStack.indexOf(nodeId)
      cycles.push([...onStack.slice(idx), nodeId])
      return
    }
    if (visited.has(nodeId)) return
    const node = store.getNode(nodeId)
    if (!node) {
      missingNodes.add(nodeId)
      return
    }

    onStack.push(nodeId)
    stackSet.add(nodeId)

    const just = nodeJustification(store, nodeId)
    for (const oe of just.openEdges) openEdges.add(oe)
    for (const re of just.refutedEdges) refutedEdges.add(re)

    if (just.isLogicalAnchor) logicalAnchors.add(nodeId)
    if (just.isExecutionAnchor) executionAnchors.add(nodeId)

    // External machine/checker anchor that still simulates/reduces to a ref machine counts as its own execution anchor
    if (node.kind === "machine" && node.impl.tag === "external") {
      executionAnchors.add(nodeId)
    }
    if (node.kind === "checker" && node.impl.tag === "external" && just.logicalDeps.length === 0) {
      logicalAnchors.add(nodeId)
    }

    for (const dep of just.logicalDeps) visitNode(dep, "logical")
    for (const dep of just.executionDeps) visitNode(dep, "execution")

    // If a non-checker/non-machine node was referenced as a trust dep, record it on expectedAxis
    if (node.kind !== "checker" && node.kind !== "machine") {
      if (expectedAxis === "logical") logicalAnchors.add(nodeId)
      else executionAnchors.add(nodeId)
    }

    onStack.pop()
    stackSet.delete(nodeId)
    visited.add(nodeId)
  }

  // Seed traversal from the edge itself.
  // Important Gödel–Löb check: if `edge` is `reduces(A -> B)` with `ProvedBy(M)`,
  // put `edge.src` (`A`) on the stack first so `M === A` (or `M` depending on `A`) is caught as a self-cycle!
  const seedSelfNode = edge.kind === "reduces" || edge.kind === "simulates" ? edge.src : null
  if (seedSelfNode) {
    onStack.push(seedSelfNode)
    stackSet.add(seedSelfNode)
  }

  if (edge.status.tag === "refuted") {
    refutedEdges.add(edge.id)
  } else if (edge.status.tag === "open") {
    openEdges.add(edge.id)
    if (edge.kind === "reduces") visitNode(edge.dst, "logical")
    if (edge.kind === "simulates") {
      if (store.getNode(edge.src)?.kind === "machine") executionAnchors.add(edge.src)
      visitNode(edge.dst, "execution")
    }
  } else if (edge.status.tag === "anchor") {
    if (edge.status.trustAxis === "logical") {
      logicalAnchors.add(edge.dst)
      visitNode(edge.dst, "logical")
    } else {
      executionAnchors.add(edge.src)
      visitNode(edge.dst, "execution")
    }
  } else if (edge.status.tag === "proved_by") {
    visitNode(edge.status.metaCheckerId, "logical")
    if (edge.status.runOnMachineId) visitNode(edge.status.runOnMachineId, "execution")
    if (edge.kind === "reduces") visitNode(edge.dst, "logical")
    if (edge.kind === "simulates") visitNode(edge.dst, "execution")
  }

  if (seedSelfNode) {
    onStack.pop()
    stackSet.delete(seedSelfNode)
  }

  const sound = cycles.length === 0 && refutedEdges.size === 0 && missingNodes.size === 0
  return {
    sound,
    cycles,
    logicalAnchors: [...logicalAnchors],
    executionAnchors: [...executionAnchors],
    openEdges: [...openEdges],
    refutedEdges: [...refutedEdges],
    missingNodes: [...missingNodes],
  }
}

/// Audit the entire `GraphStore`: detect all circular trust cycles across every checker & machine,
/// classify edge statuses, and compute the global minimal logical & execution anchor cuts.
export function auditGraph(store: GraphStore): GraphAuditReport {
  const edges = store.allEdges()
  const cycles: NodeId[][] = []
  const cycleKeys = new Set<string>()
  const refutedEdges: EdgeId[] = []
  const openEdges: EdgeId[] = []
  const provedEdges: EdgeId[] = []
  const anchorEdges: EdgeId[] = []
  const logicalAnchors = new Set<NodeId>()
  const executionAnchors = new Set<NodeId>()

  for (const e of edges) {
    if (e.status.tag === "refuted") refutedEdges.push(e.id)
    else if (e.status.tag === "open") openEdges.push(e.id)
    else if (e.status.tag === "proved_by") provedEdges.push(e.id)
    else if (e.status.tag === "anchor") anchorEdges.push(e.id)

    if (e.kind === "reduces" || e.kind === "simulates" || e.kind === "refines" || e.kind === "inhabits") {
      const cut = auditEdge(store, e.id)
      for (const c of cut.cycles) {
        const key = c.join("->")
        if (!cycleKeys.has(key)) {
          cycleKeys.add(key)
          cycles.push(c)
        }
      }
      for (const a of cut.logicalAnchors) logicalAnchors.add(a)
      for (const a of cut.executionAnchors) executionAnchors.add(a)
    }
  }

  return {
    nodes: store.stats().nodes,
    edges: edges.length,
    acyclic: cycles.length === 0,
    cycles,
    refutedEdges,
    openEdges,
    provedEdges,
    anchorEdges,
    logicalAnchors: [...logicalAnchors],
    executionAnchors: [...executionAnchors],
  }
}

/// Check whether `edgeId` is admissible under `policy`.
export function satisfiesPolicy(
  store: GraphStore,
  edgeId: EdgeId,
  policy: TrustPolicy,
): { ok: boolean; reason?: string; cut: AnchorCut } {
  const edge = store.getEdge(edgeId)
  const cut = auditEdge(store, edgeId)
  if (!edge) return { ok: false, reason: "edge not found", cut }
  if (cut.cycles.length > 0) return { ok: false, reason: `circular trust cycle: ${cut.cycles[0]!.join(" -> ")}`, cut }
  if (cut.refutedEdges.length > 0) return { ok: false, reason: `refuted dependency: ${cut.refutedEdges[0]}`, cut }
  if (cut.missingNodes.length > 0) return { ok: false, reason: `missing node: ${cut.missingNodes[0]}`, cut }

  // Kernel digest freshness gate
  if (policy.requireKernelHash && edge.status.tag === "proved_by") {
    if (edge.status.verifiedByKernelHash && edge.status.verifiedByKernelHash !== policy.requireKernelHash) {
      return { ok: false, reason: `stale kernel hash (${edge.status.verifiedByKernelHash} != ${policy.requireKernelHash})`, cut }
    }
  }

  // Open-edge gates
  if (cut.openEdges.length > 0) {
    for (const oeId of cut.openEdges) {
      const oe = store.getEdge(oeId)
      if (!oe || oe.status.tag !== "open") continue
      if (oe.kind === "simulates") {
        if (!policy.allowOpenSimulations || oe.status.testsPassed < policy.allowOpenSimulations.minTests) {
          return {
            ok: false,
            reason: `open simulation edge ${oeId} has ${oe.status.testsPassed} tests (policy requires ${policy.allowOpenSimulations?.minTests ?? "proved/anchor"})`,
            cut,
          }
        }
      } else if (oe.kind === "refines") {
        if (policy.strictKernel) {
          return { ok: false, reason: `strictKernel forbids open refinement ${oeId}`, cut }
        }
        const allow = policy.allowOpenRefinements
        if (!allow) {
          return { ok: false, reason: `policy forbids open refinement ${oeId}`, cut }
        }
        if (allow.minTests !== undefined && oe.status.testsPassed < allow.minTests) {
          return { ok: false, reason: `open refinement ${oeId} has ${oe.status.testsPassed} < ${allow.minTests} tests`, cut }
        }
        if (allow.allowedCertKinds && oe.status.certKind && !allow.allowedCertKinds.includes(oe.status.certKind)) {
          return { ok: false, reason: `open refinement ${oeId} certKind '${oe.status.certKind}' disallowed`, cut }
        }
      } else {
        return { ok: false, reason: `unproved open edge ${oeId} (${oe.kind})`, cut }
      }
    }
  }

  // Anchor allowlists
  for (const la of cut.logicalAnchors) {
    if (policy.allowedLogicalAnchors.size > 0 && !policy.allowedLogicalAnchors.has(la)) {
      return { ok: false, reason: `untrusted logical anchor ${la}`, cut }
    }
  }
  for (const ea of cut.executionAnchors) {
    if (policy.allowedExecutionAnchors.size > 0 && !policy.allowedExecutionAnchors.has(ea)) {
      return { ok: false, reason: `untrusted execution anchor ${ea}`, cut }
    }
  }

  return { ok: true, cut }
}
