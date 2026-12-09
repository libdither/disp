/// Graph Trust Auditor & Epistemic Analyzer (`src/graph/audit.ts`).
///
/// Enforces the Gödel–Löb / Veltman graph invariants over a `GraphStore`:
///   1. Acyclicity of vertical trust certification: a node is justified iff AT LEAST ONE
///      outgoing `reduces`/`simulates` path reaches trusted anchors acyclically (OR-choice
///      across outgoing edges, AND-requirement across `(dst, metaCheckerId, runOnMachineId)`
///      within one edge). This permits valid horizontal mutual equivalences (`A ⇔ B` both
///      proved by `H_FULL`) and strict separation witnesses (`stlc ⊄ H_PURE` refuted while
///      `stlc ⟹ H_BASE` is proved) while strictly rejecting circular trust (`C` certifying
///      itself or `A`/`B` certifying each other with no acyclic anchor).
///   2. Minimal anchor cut: computes separate logical (`Lean 4`, `Rocq 9`, `H_FULL`) and
///      execution (`ext:rust-eager`, `ext:wasm-cranelift`) anchors plus any `Open`/`Refuted`
///      dependencies underlying an edge.
///   3. Policy evaluation (`satisfiesPolicy`): gates spotwise execution and checker selection.

import type {
  AnchorCut,
  EdgeId,
  GraphAuditReport,
  NodeId,
  TrustPolicy,
} from "./types.js"
import type { GraphStore } from "./store.js"

interface EvalResult {
  valid: boolean
  isOpenOnly: boolean
  logicalAnchors: Set<NodeId>
  executionAnchors: Set<NodeId>
  openEdges: Set<EdgeId>
  refutedEdges: Set<EdgeId>
  missingNodes: Set<NodeId>
  cycles: NodeId[][]
}

function emptyResult(valid = true): EvalResult {
  return {
    valid,
    isOpenOnly: false,
    logicalAnchors: new Set(),
    executionAnchors: new Set(),
    openEdges: new Set(),
    refutedEdges: new Set(),
    missingNodes: new Set(),
    cycles: [],
  }
}

function mergeInto(dst: EvalResult, src: EvalResult): void {
  for (const x of src.logicalAnchors) dst.logicalAnchors.add(x)
  for (const x of src.executionAnchors) dst.executionAnchors.add(x)
  for (const x of src.openEdges) dst.openEdges.add(x)
  for (const x of src.refutedEdges) dst.refutedEdges.add(x)
  for (const x of src.missingNodes) dst.missingNodes.add(x)
  for (const c of src.cycles) dst.cycles.push(c)
}

function dedupCycles(cycles: NodeId[][]): NodeId[][] {
  const seen = new Set<string>()
  const out: NodeId[][] = []
  for (const c of cycles) {
    const k = c.join("->")
    if (!seen.has(k)) {
      seen.add(k)
      out.push(c)
    }
  }
  return out
}

const AXIOM_RANK: Record<string, number> = {
  "κ_ω": 1,
  TG: 2,
  Mahlo: 3,
  Meas: 4,
  Woodin: 5,
  VP: 6,
}

function branchAnchorRank(store: GraphStore, r: EvalResult): number {
  let maxRank = 0
  for (const id of r.logicalAnchors) {
    const n = store.getNode(id)
    if (n && n.kind === "checker" && n.meta?.powerTier === "axiom-anchor") {
      const rank = n.meta.axiom ? (AXIOM_RANK[n.meta.axiom] ?? 7) : 7
      if (rank > maxRank) maxRank = rank
    }
  }
  return maxRank
}

/// Evaluate whether `nodeId` has at least one acyclic justification path (OR over outgoing
/// `reduces`/`simulates` edges; AND over dependencies inside each edge).
function evalNode(
  store: GraphStore,
  nodeId: NodeId,
  expectedAxis: "logical" | "execution",
  onNodeStack: NodeId[],
  nodeStackSet: Set<NodeId>,
  usedEdgeIds: Set<EdgeId>,
): EvalResult {
  if (nodeStackSet.has(nodeId)) {
    const idx = onNodeStack.indexOf(nodeId)
    const r = emptyResult(false)
    r.cycles.push([...onNodeStack.slice(idx), nodeId])
    return r
  }

  const node = store.getNode(nodeId)
  if (!node) {
    const r = emptyResult(false)
    r.missingNodes.add(nodeId)
    return r
  }

  // Non-checker / non-machine nodes act as leaf anchors on the expected axis
  if (node.kind !== "checker" && node.kind !== "machine") {
    const r = emptyResult(true)
    if (expectedAxis === "logical") r.logicalAnchors.add(nodeId)
    else r.executionAnchors.add(nodeId)
    return r
  }

  const edgeKind = node.kind === "checker" ? "reduces" : "simulates"
  const outEdges = store.edgesFrom(nodeId, { kind: edgeKind })

  // Root anchor: no outgoing reduces/simulates edges
  if (outEdges.length === 0) {
    const r = emptyResult(true)
    if (node.kind === "checker") r.logicalAnchors.add(nodeId)
    else r.executionAnchors.add(nodeId)
    return r
  }

  onNodeStack.push(nodeId)
  nodeStackSet.add(nodeId)

  const strongBranches: EvalResult[] = [] // proved_by / anchor branches (no open edges introduced here)
  const openBranches: EvalResult[] = []   // valid acyclic branches that go through an open edge
  const failedBranches: EvalResult[] = []

  for (const e of outEdges) {
    if (usedEdgeIds.has(e.id)) {
      const cyc = emptyResult(false)
      cyc.cycles.push([nodeId, e.dst, nodeId])
      failedBranches.push(cyc)
      continue
    }
    const branch = evalEdgeBody(store, e.id, onNodeStack, nodeStackSet, usedEdgeIds, false)
    if (branch.valid) {
      // External machine nodes still count as execution anchors even when simulating a ref machine
      if (node.kind === "machine" && node.impl.tag === "external") {
        branch.executionAnchors.add(nodeId)
      }
      if (branch.openEdges.size === 0) strongBranches.push(branch)
      else openBranches.push(branch)
    } else {
      failedBranches.push(branch)
    }
  }

  onNodeStack.pop()
  nodeStackSet.delete(nodeId)

  // Prefer acyclic proved/anchor branches over open branches; among strong branches keep
  // only the minimal axiom-strength tier so multi-prover corroboration (Lean 4 + Rocq 9)
  // is preserved without leaking higher relative-axiom anchors down into lower tiers.
  const winners = strongBranches.length > 0 ? strongBranches : openBranches
  if (winners.length > 0) {
    const minRank = Math.min(...winners.map(w => branchAnchorRank(store, w)))
    const minimalWinners = winners.filter(w => branchAnchorRank(store, w) === minRank)
    const combined = emptyResult(true)
    combined.isOpenOnly = strongBranches.length === 0
    for (const w of minimalWinners) mergeInto(combined, w)
    return combined
  }

  // No valid branch survived: aggregate failure diagnostics (cycles / refuted / missing)
  const failed = emptyResult(false)
  for (const f of failedBranches) mergeInto(failed, f)
  failed.cycles = dedupCycles(failed.cycles)
  return failed
}

/// Evaluate one edge's AND-requirements (`metaCheckerId`, `runOnMachineId`, and `dst` for
/// `reduces`/`simulates`).
///   - Gödel–Löb rule: `metaCheckerId` is evaluated with `edge.src` on the node stack, so no
///     checker may certify its own soundness directly or transitively.
///   - Veltman rule: `dst` is evaluated with `edge.id` on `usedEdgeIds` (without blocking `edge.src`
///     at top level), so a valid mutual equivalence `A ⇔ B` grounded via `A ⟹ H_FULL` succeeds,
///     while an ungrounded `A ⇔ B` loop has no exit edge and fails as a cycle.
function evalEdgeBody(
  store: GraphStore,
  edgeId: EdgeId,
  onNodeStack: NodeId[],
  nodeStackSet: Set<NodeId>,
  usedEdgeIds: Set<EdgeId>,
  isTopEdge: boolean,
): EvalResult {
  const edge = store.getEdge(edgeId)
  if (!edge) {
    const r = emptyResult(false)
    r.missingNodes.add(edgeId)
    return r
  }

  if (edge.status.tag === "refuted") {
    const r = emptyResult(false)
    r.refutedEdges.add(edge.id)
    return r
  }

  usedEdgeIds.add(edge.id)
  const acc = emptyResult(true)

  const requireDep = (depId: NodeId, axis: "logical" | "execution", forbidSrc: boolean) => {
    const pushSrc = forbidSrc && (edge.kind === "reduces" || edge.kind === "simulates") && !nodeStackSet.has(edge.src)
    if (pushSrc) {
      onNodeStack.push(edge.src)
      nodeStackSet.add(edge.src)
    }
    const sub = evalNode(store, depId, axis, onNodeStack, nodeStackSet, usedEdgeIds)
    if (pushSrc) {
      onNodeStack.pop()
      nodeStackSet.delete(edge.src)
    }
    mergeInto(acc, sub)
    if (!sub.valid) acc.valid = false
  }

  if (edge.status.tag === "open") {
    acc.openEdges.add(edge.id)
    if (edge.kind === "reduces") {
      requireDep(edge.dst, "logical", !isTopEdge)
    } else if (edge.kind === "simulates") {
      if (store.getNode(edge.src)?.kind === "machine") acc.executionAnchors.add(edge.src)
      requireDep(edge.dst, "execution", !isTopEdge)
    }
  } else if (edge.status.tag === "anchor") {
    if (edge.status.trustAxis === "logical") {
      acc.logicalAnchors.add(edge.dst)
      requireDep(edge.dst, "logical", !isTopEdge)
    } else {
      acc.executionAnchors.add(edge.src)
      requireDep(edge.dst, "execution", !isTopEdge)
    }
  } else if (edge.status.tag === "proved_by") {
    // Gödel–Löb: metaChecker must NEVER depend on `edge.src`!
    requireDep(edge.status.metaCheckerId, "logical", true)
    if (edge.status.runOnMachineId) requireDep(edge.status.runOnMachineId, "execution", false)
    if (edge.kind === "reduces" && edge.dst !== edge.status.metaCheckerId) {
      // Veltman: `dst` may transit through `edge.src` only if an independent acyclic exit exists (not reusing `edge.id`)
      requireDep(edge.dst, "logical", !isTopEdge)
    } else if (edge.kind === "simulates") {
      requireDep(edge.dst, "execution", !isTopEdge)
    }
  }

  usedEdgeIds.delete(edge.id)

  acc.cycles = dedupCycles(acc.cycles)
  if (acc.cycles.length > 0 || acc.refutedEdges.size > 0 || acc.missingNodes.size > 0) {
    acc.valid = false
  }
  return acc
}

/// Compute the minimal anchor cut and detect circular-trust violations reachable from `edgeId`.
export function auditEdge(store: GraphStore, edgeId: EdgeId): AnchorCut {
  const res = evalEdgeBody(store, edgeId, [], new Set(), new Set(), true)
  return {
    sound: res.valid,
    cycles: res.cycles,
    logicalAnchors: [...res.logicalAnchors],
    executionAnchors: [...res.executionAnchors],
    openEdges: [...res.openEdges],
    refutedEdges: [...res.refutedEdges],
    missingNodes: [...res.missingNodes],
  }
}

/// Audit a specific checker or machine node directly (useful for verifying whether a node has
/// at least one acyclic justification path to anchors, even alongside separation witnesses).
export function auditNode(store: GraphStore, nodeId: NodeId): AnchorCut {
  const node = store.getNode(nodeId)
  const axis: "logical" | "execution" = node?.kind === "machine" ? "execution" : "logical"
  const res = evalNode(store, nodeId, axis, [], new Set(), new Set())
  return {
    sound: res.valid,
    cycles: res.cycles,
    logicalAnchors: [...res.logicalAnchors],
    executionAnchors: [...res.executionAnchors],
    openEdges: [...res.openEdges],
    refutedEdges: [...res.refutedEdges],
    missingNodes: [...res.missingNodes],
  }
}

/// Audit the entire `GraphStore`: detect all ungrounded circular-trust cycles across every
/// checker & machine, classify edge statuses, and compute the global logical & execution anchor cuts.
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
      if (cut.sound) {
        for (const a of cut.logicalAnchors) logicalAnchors.add(a)
        for (const a of cut.executionAnchors) executionAnchors.add(a)
      }
    }
  }

  const certifiedRules: NodeId[] = []
  const uncertifiedRules: NodeId[] = []
  for (const n of store.allNodes("rewrite_rule")) {
    if (n.kind === "rewrite_rule") {
      if (n.certified) certifiedRules.push(n.id)
      else uncertifiedRules.push(n.id)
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
    certifiedRules,
    uncertifiedRules,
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
