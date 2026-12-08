/// Principled Graph Flywheel: Red-Team (CEGIS Falsification) + Blue-Team (Relative Certification)
/// (`src/graph/flywheel.ts`).
///
/// Generalizes the Wasm-0/1 optimization flywheel from a single fixed spec to the entire
/// content-addressed graph's `Open` frontier (`refines`, `reduces`, `simulates`):
///   1. Prioritize `Open` edges by anchor-cut leverage and Pareto impact.
///   2. Red-team pass: probe `Open` checker reductions and machine simulations for concrete
///      counterexamples, flipping broken edges permanently to `Refuted(ce)` and feeding every
///      discovered counterexample back into the shared CEGIS pool.
///   3. Blue-team pass: certify surviving `Open` edges via a meta-checker (`ProvedBy`), gated
///      strictly by `auditEdge` acyclicity (Gödel–Löb check) and optional zero-trust replay.

import type { Session } from "../eval/types.js"
import { auditEdge, auditGraph } from "./audit.js"
import {
  createSessionRunner,
  differentialTestMachines,
  isDispFalse,
  isDispTrue,
  replayEdge,
  type HostRegistry,
} from "./runtime.js"
import { computeEdgeId, type GraphStore } from "./store.js"
import type {
  CheckerNode,
  CodecNode,
  EdgeId,
  EdgeKind,
  GraphAuditReport,
  GraphEdge,
  GraphNode,
  NodeId,
  TermNode,
  ViewCodeNode,
  ViewMetrics,
} from "./types.js"

export interface FrontierItem {
  edge: GraphEdge
  priority: number
  reason: string
}

/// Query and rank the graph's `Open` frontier so search spends compute where it shrinks
/// uncertainty and improves the Pareto frontier fastest.
export function queryOpenFrontier(
  store: GraphStore,
  opts: { kinds?: readonly EdgeKind[]; limit?: number } = {},
): FrontierItem[] {
  const kinds = new Set<EdgeKind>(opts.kinds ?? ["reduces", "simulates", "refines"])

  // Count how many edges rely on each Open edge (anchor-cut leverage)
  const dependents = new Map<EdgeId, number>()
  for (const e of store.allEdges()) {
    if (e.kind !== "refines" && e.kind !== "reduces" && e.kind !== "simulates" && e.kind !== "inhabits") continue
    const cut = auditEdge(store, e.id)
    for (const oe of cut.openEdges) {
      dependents.set(oe, (dependents.get(oe) ?? 0) + 1)
    }
  }

  const items: FrontierItem[] = []
  for (const e of store.allEdges({ status: "open" })) {
    if (!kinds.has(e.kind)) continue
    const leverage = dependents.get(e.id) ?? 1
    const tested = e.status.tag === "open" ? e.status.testsPassed : 0
    const kindWeight = e.kind === "reduces" ? 30 : e.kind === "simulates" ? 25 : 15
    // Prefer high leverage, lightly-tested edges first
    const priority = kindWeight + leverage * 10 - Math.min(tested, 20)
    items.push({
      edge: e,
      priority,
      reason: `${e.kind} (leverage=${leverage}, testsPassed=${tested})`,
    })
  }

  items.sort((a, b) => b.priority - a.priority)
  return opts.limit !== undefined ? items.slice(0, opts.limit) : items
}

/// Red-team an `Open` `reduces(A -> B)` edge between two runnable term-backed checkers over `probes`.
/// On the first concrete witness `x` where `A(x) == true && B(translate(x)) == false`, records `x`
/// as a `TermNode` and permanently flips the edge to `Refuted(x)`.
export function redTeamReducesEdge<H>(
  store: GraphStore,
  registry: HostRegistry,
  edgeId: EdgeId,
  session: Session<H>,
  probes: readonly H[],
  opts: { runOnMachineId?: NodeId } = {},
): { outcome: "refuted" | "survived" | "skipped"; tested: number; counterexample?: H; counterexampleId?: NodeId } {
  const edge = store.getEdge(edgeId)
  if (!edge || edge.kind !== "reduces" || edge.status.tag !== "open") {
    return { outcome: "skipped", tested: 0 }
  }
  const srcChecker = store.getNode<CheckerNode>(edge.src)
  const dstChecker = store.getNode<CheckerNode>(edge.dst)
  if (
    !srcChecker || srcChecker.kind !== "checker" || srcChecker.impl.tag !== "term" ||
    !dstChecker || dstChecker.kind !== "checker" || dstChecker.impl.tag !== "term"
  ) {
    return { outcome: "skipped", tested: 0 }
  }

  const srcTerm = store.getNode<TermNode>(srcChecker.impl.termId)
  const dstTerm = store.getNode<TermNode>(dstChecker.impl.termId)
  if (!srcTerm || !dstTerm) return { outcome: "skipped", tested: 0 }

  const runner =
    (opts.runOnMachineId ? registry.getForMachine<H>(store, opts.runOnMachineId) : null)
    ?? createSessionRunner("redteam-session", session)

  const trNode = edge.translatorId ? store.getNode<TermNode>(edge.translatorId) : null

  let tested = 0
  for (const probe of probes) {
    const rSrc = runner.exec(srcTerm, [probe], session, store)
    if (!rSrc.ok) continue
    if (!isDispTrue(session, rSrc.value)) {
      tested++
      continue
    }
    let dstArg = probe
    if (trNode) {
      const rTr = runner.exec(trNode, [probe], session, store)
      if (!rTr.ok) continue
      dstArg = rTr.value
    }
    const rDst = runner.exec(dstTerm, [dstArg], session, store)
    if (!rDst.ok) continue
    if (isDispFalse(session, rDst.value)) {
      const ceNode = store.putTerm(session, probe, { label: `ce:${srcChecker.name}-not-${dstChecker.name}` })
      store.recordTestOutcome(edgeId, {
        agreed: false,
        counterexampleId: ceNode.id,
        runOnMachineId: opts.runOnMachineId,
        note: `Red-team refuted ${srcChecker.name} => ${dstChecker.name}`,
      })
      return { outcome: "refuted", tested: tested + 1, counterexample: probe, counterexampleId: ceNode.id }
    }
    tested++
  }

  if (tested > 0) {
    store.recordTestOutcome(edgeId, { agreed: true, testsDelta: tested })
  }
  return { outcome: "survived", tested }
}

export interface ProposedProof {
  metaCheckerId: NodeId
  certId?: NodeId
  runOnMachineId?: NodeId
  verifiedByKernelHash?: string
  certName?: string
  dispProof?: string
  rulesUsed?: string[]
}

/// Blue-team certify a surviving `Open` edge with `proposal`.
/// Enforces two hard invariants before accepting:
///   1. Acyclicity (Gödel–Löb check via `auditEdge`): rejects any proposal that creates circular trust.
///   2. Optional zero-trust replay (`verifyReplay: true`): replays runnable `ProvedBy` certs via `replayEdge`.
export function blueTeamCertifyEdge<H>(
  store: GraphStore,
  registry: HostRegistry,
  edgeId: EdgeId,
  session: Session<H>,
  proposal: ProposedProof,
  opts: { verifyReplay?: boolean } = {},
): { ok: boolean; reason?: string } {
  const edge = store.getEdge(edgeId)
  if (!edge) return { ok: false, reason: "edge not found" }
  if (edge.status.tag === "refuted") return { ok: false, reason: "cannot certify a refuted edge" }

  const prevStatus = edge.status
  edge.status = {
    tag: "proved_by",
    metaCheckerId: proposal.metaCheckerId,
    ...(proposal.certId ? { certId: proposal.certId } : {}),
    ...(proposal.runOnMachineId ? { runOnMachineId: proposal.runOnMachineId } : {}),
    ...(proposal.verifiedByKernelHash ? { verifiedByKernelHash: proposal.verifiedByKernelHash } : {}),
    certKind: "kernel-certified",
    ...(proposal.certName ? { certName: proposal.certName } : {}),
    ...(proposal.dispProof ? { dispProof: proposal.dispProof } : {}),
    ...(proposal.rulesUsed ? { rulesUsed: proposal.rulesUsed } : {}),
    verifiedAt: new Date().toISOString(),
  }
  store.putEdge(edge)

  // Hard invariant 1: Gödel–Löb acyclicity check
  const cut = auditEdge(store, edgeId)
  if (cut.cycles.length > 0) {
    edge.status = prevStatus
    store.putEdge(edge)
    return { ok: false, reason: `rejected circular trust cycle: ${cut.cycles[0]!.join(" -> ")}` }
  }

  // Hard invariant 2: optional zero-trust replay
  if (opts.verifyReplay) {
    const rep = replayEdge(store, registry, edgeId, session)
    if (!rep.ok) {
      edge.status = prevStatus
      store.putEdge(edge)
      return { ok: false, reason: `replay failed: ${rep.detail}` }
    }
  }

  return { ok: true }
}

export interface MachineProbeSpec<H> {
  simEdgeId: EdgeId
  fastProgram: GraphNode
  refProgram: GraphNode
  argTuples: readonly (readonly H[])[]
  codec?: CodecNode | null
}

export interface GraphFlywheelRoundOpts<H> {
  /** Shared CEGIS pool of concrete goal probes for Red-team checker falsification. */
  checkerProbes?: readonly H[]
  /** Automatically prepend historical counterexamples from all `Refuted` edges in `store` (default: true). */
  usePersistentCounterexamples?: boolean
  /** Optional differential test suites for Open `simulates` edges. */
  machineProbes?: readonly MachineProbeSpec<H>[]
  /** Blue-team prover callback attempting to certify surviving Open edges. */
  prover?: (edge: GraphEdge, store: GraphStore, session: Session<H>) => ProposedProof | null
  /** Whether to zero-trust replay every Blue-team proof before accepting (default: true). */
  verifyReplay?: boolean
  /** Max frontier edges to process in this round. */
  maxEdges?: number
  /** Machine node ID to record on red-team/blue-team runs. */
  runOnMachineId?: NodeId
}

/// Collect and hydrate every persisted counterexample from `Refuted` edges in `store`
/// so Red-team falsification compounds permanently across rounds and sessions.
export function loadCounterexamplePool<H>(
  store: GraphStore,
  session: Session<H>,
  opts: { kinds?: readonly EdgeKind[] } = {},
): { handles: H[]; ids: NodeId[] } {
  const allowed = opts.kinds ? new Set<EdgeKind>(opts.kinds) : null
  const seen = new Set<NodeId>()
  const handles: H[] = []
  const ids: NodeId[] = []
  for (const e of store.allEdges({ status: "refuted" })) {
    if (allowed && !allowed.has(e.kind)) continue
    if (e.status.tag !== "refuted") continue
    const ceId = e.status.counterexampleId
    if (seen.has(ceId)) continue
    const h = store.hydrateTerm<H>(session, ceId)
    if (h === null) continue
    seen.add(ceId)
    handles.push(h)
    ids.push(ceId)
  }
  return { handles, ids }
}

export interface GraphFlywheelRoundReport {
  before: GraphAuditReport
  after: GraphAuditReport
  frontierChecked: number
  refuted: EdgeId[]
  proved: EdgeId[]
  rejectedCycles: { edgeId: EdgeId; reason: string }[]
  counterexamples: NodeId[]
}

/// Run one full Red-team / Blue-team flywheel round over the graph's `Open` frontier.
export function runGraphFlywheelRound<H>(
  store: GraphStore,
  registry: HostRegistry,
  session: Session<H>,
  opts: GraphFlywheelRoundOpts<H> = {},
): GraphFlywheelRoundReport {
  const before = auditGraph(store)
  const frontier = queryOpenFrontier(store, { limit: opts.maxEdges })
  const persisted =
    opts.usePersistentCounterexamples === false
      ? []
      : loadCounterexamplePool(store, session, { kinds: ["reduces"] }).handles
  const sharedPool: H[] = [...persisted, ...(opts.checkerProbes ?? [])]
  const machineProbeByEdge = new Map<EdgeId, MachineProbeSpec<H>>(
    (opts.machineProbes ?? []).map(m => [m.simEdgeId, m]),
  )

  const refuted: EdgeId[] = []
  const proved: EdgeId[] = []
  const rejectedCycles: { edgeId: EdgeId; reason: string }[] = []
  const counterexamples: NodeId[] = []

  // 1. Red-team pass (CEGIS falsification on Open reduces & simulates edges)
  for (const item of frontier) {
    const e = item.edge
    if (e.kind === "reduces" && sharedPool.length > 0) {
      const r = redTeamReducesEdge(store, registry, e.id, session, sharedPool, {
        runOnMachineId: opts.runOnMachineId,
      })
      if (r.outcome === "refuted" && r.counterexampleId) {
        refuted.push(e.id)
        counterexamples.push(r.counterexampleId)
        if (r.counterexample !== undefined) sharedPool.unshift(r.counterexample)
      }
    } else if (e.kind === "simulates") {
      const mp = machineProbeByEdge.get(e.id)
      if (mp) {
        const dr = differentialTestMachines(
          store,
          registry,
          e.id,
          session,
          mp.fastProgram,
          mp.refProgram,
          mp.argTuples,
          mp.codec,
        )
        if (!dr.agreed && dr.counterexampleId) {
          refuted.push(e.id)
          counterexamples.push(dr.counterexampleId)
        }
      }
    }
  }

  // 2. Blue-team pass (certify surviving Open edges, enforcing Gödel–Löb acyclicity + replay)
  if (opts.prover) {
    const verifyReplay = opts.verifyReplay ?? true
    for (const item of frontier) {
      const live = store.getEdge(item.edge.id)
      if (!live || live.status.tag !== "open") continue
      const proposal = opts.prover(live, store, session)
      if (!proposal) continue
      const res = blueTeamCertifyEdge(store, registry, live.id, session, proposal, { verifyReplay })
      if (res.ok) {
        proved.push(live.id)
      } else if (res.reason?.includes("circular trust")) {
        rejectedCycles.push({ edgeId: live.id, reason: res.reason })
      }
    }
  }

  const after = auditGraph(store)
  return {
    before,
    after,
    frontierChecked: frontier.length,
    refuted,
    proved,
    rejectedCycles,
    counterexamples,
  }
}

// ---- End-to-End Optimizer Loop Over Graph TermNodes ----

export interface CandidateProposal<H> {
  label: string
  node: TermNode | ViewCodeNode
  machineId: NodeId
  codec?: CodecNode | null
  /** Optional static or pre-measured metrics (merged with measured step/time metrics). */
  metrics?: ViewMetrics
  /** Optional custom evaluator for this candidate; defaults to `registry.getForMachine(machineId)`. */
  evalArgs?: (args: readonly H[]) => { ok: true; value: H; metrics?: Partial<ViewMetrics> } | { ok: false; reason: string }
}

export interface OptimizeTermOpts<H> {
  specName: string
  specNodeId: NodeId
  specMachineId: NodeId
  candidates: readonly CandidateProposal<H>[]
  /** Concrete input tuples used by the Red-team falsifier and benchmark scorer. */
  testTuples: readonly (readonly H[])[]
  /** Blue-team certifier callback for surviving candidates. */
  certify?: (cand: CandidateProposal<H>, edge: GraphEdge, store: GraphStore) => ProposedProof | null
  /** Cost selector (lower is better; defaults to `dispSteps ?? jitNs ?? wasmOps`). */
  score?: (metrics: ViewMetrics) => number | null
  verifyReplay?: boolean
}

export interface OptimizeTermReport {
  specNodeId: NodeId
  refutedEdges: EdgeId[]
  survivingEdges: EdgeId[]
  certifiedEdges: EdgeId[]
  bestEdgeId: EdgeId | null
  bestScore: number | null
}

function encodeArgList<H>(session: Session<H>, args: readonly H[]): H {
  let cur = session.leaf()
  for (let i = args.length - 1; i >= 0; i--) cur = session.fork(args[i]!, cur)
  return cur
}

/// Run a Red-team + Benchmark + Blue-team optimization round directly over a `TermNode` in `GraphStore`.
///   - Buggy candidates are immediately recorded as `Refuted(counterexampleId)` `refines` edges.
///   - Surviving candidates are stored with measured metrics and upgraded via `blueTeamCertifyEdge`.
///   - Returns the lowest-cost certified (or surviving) `refines` edge.
export function optimizeTermInGraph<H>(
  store: GraphStore,
  registry: HostRegistry,
  session: Session<H>,
  opts: OptimizeTermOpts<H>,
): OptimizeTermReport {
  const specNode = store.getNode<TermNode>(opts.specNodeId)
  if (!specNode || specNode.kind !== "term") {
    throw new Error(`optimizeTermInGraph: spec TermNode ${opts.specNodeId} not found`)
  }
  const refRunner = registry.getForMachine<H>(store, opts.specMachineId) ?? createSessionRunner("spec-ref", session)

  // Compute reference outputs on `testTuples` once
  const expectedOutputs: H[] = []
  for (const args of opts.testTuples) {
    const r = refRunner.exec(specNode, args, session, store)
    if (!r.ok) throw new Error(`optimizeTermInGraph: spec failed on test tuple (${r.reason})`)
    expectedOutputs.push(r.value)
  }

  const scoreFn =
    opts.score ??
    ((m: ViewMetrics) => m.dispSteps ?? m.jitNs ?? m.wasmOps ?? m.spacetimeHeatFJ ?? null)

  const refutedEdges: EdgeId[] = []
  const survivingEdges: EdgeId[] = []
  const certifiedEdges: EdgeId[] = []
  let bestEdgeId: EdgeId | null = null
  let bestScore: number | null = null

  for (const cand of opts.candidates) {
    const candRunner = registry.getForMachine<H>(store, cand.machineId) ?? createSessionRunner("cand-ref", session)
    let failedAt = -1
    let failReason = ""
    let totalSteps = 0
    let totalNs = 0

    for (let i = 0; i < opts.testTuples.length; i++) {
      const args = opts.testTuples[i]!
      const stepsBefore = session.stats?.().steps ?? 0
      const t0 = performance.now()
      const res = cand.evalArgs
        ? cand.evalArgs(args)
        : candRunner.exec(cand.node, args, session, store, cand.codec)
      const dtNs = Math.round((performance.now() - t0) * 1e6)
      const stepsAfter = session.stats?.().steps ?? stepsBefore
      totalSteps += Math.max(0, stepsAfter - stepsBefore)
      totalNs += dtNs

      if (!res.ok) {
        failedAt = i
        failReason = `candidate failed: ${res.reason}`
        break
      }
      const eq = session.equal
        ? session.equal(res.value, expectedOutputs[i]!)
        : session.dumpTernary(res.value) === session.dumpTernary(expectedOutputs[i]!)
      if (!eq) {
        failedAt = i
        failReason = `output mismatch on test tuple #${i}`
        break
      }
    }

    const edgeId = computeEdgeId({
      kind: "refines",
      src: cand.node.id,
      dst: opts.specNodeId,
      srcMachineId: cand.machineId,
      dstMachineId: opts.specMachineId,
      codecId: cand.codec?.id,
    })

    if (failedAt >= 0) {
      const ceHandle = encodeArgList(session, opts.testTuples[failedAt]!)
      const ceNode = store.putTerm(session, ceHandle, { label: `opt-ce:${cand.label}` })
      store.putEdge(
        {
          id: edgeId,
          kind: "refines",
          src: cand.node.id,
          dst: opts.specNodeId,
          srcMachineId: cand.machineId,
          dstMachineId: opts.specMachineId,
          ...(cand.codec ? { codecId: cand.codec.id } : {}),
          status: {
            tag: "refuted",
            counterexampleId: ceNode.id,
            runOnMachineId: cand.machineId,
            note: failReason,
            refutedAt: new Date().toISOString(),
          },
          meta: { specName: opts.specName, candidateLabel: cand.label },
        },
        opts.specName,
      )
      refutedEdges.push(edgeId)
      continue
    }

    const metrics: ViewMetrics = {
      ...(totalSteps > 0 ? { dispSteps: totalSteps } : {}),
      jitNs: Math.max(1, Math.round(totalNs / Math.max(1, opts.testTuples.length))),
      ...(cand.metrics ?? {}),
    }

    const edge = store.putEdge(
      {
        id: edgeId,
        kind: "refines",
        src: cand.node.id,
        dst: opts.specNodeId,
        srcMachineId: cand.machineId,
        dstMachineId: opts.specMachineId,
        ...(cand.codec ? { codecId: cand.codec.id } : {}),
        status: {
          tag: "open",
          testsPassed: opts.testTuples.length,
          certKind: "bounded-exhaustive",
          lastTestedAt: new Date().toISOString(),
        },
        metrics,
        meta: { specName: opts.specName, candidateLabel: cand.label },
      },
      opts.specName,
    )
    survivingEdges.push(edge.id)

    let isCertified = false
    if (opts.certify) {
      const prop = opts.certify(cand, edge, store)
      if (prop) {
        const res = blueTeamCertifyEdge(store, registry, edge.id, session, prop, {
          verifyReplay: opts.verifyReplay ?? false,
        })
        if (res.ok) {
          certifiedEdges.push(edge.id)
          isCertified = true
        }
      }
    }

    const sc = scoreFn(metrics)
    if (sc !== null && Number.isFinite(sc)) {
      const preferCert = certifiedEdges.length > 0
      if (!preferCert || isCertified) {
        if (bestScore === null || sc < bestScore) {
          bestScore = sc
          bestEdgeId = edge.id
        }
      }
    }
  }

  return {
    specNodeId: opts.specNodeId,
    refutedEdges,
    survivingEdges,
    certifiedEdges,
    bestEdgeId,
    bestScore,
  }
}
