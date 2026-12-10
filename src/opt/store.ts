/// Content-addressed refinement store backed directly by the unified `GraphStore` (`src/graph/`).
///
/// Preserves the full `RefinementStore` API (`put`, `getObject`, `viewsFor`, `bestFor`,
/// `paretoFrontier`, `pruneDominated`, `clearCheckCache`, `markVerified`, `installForBindings`,
/// `recordSpacetimeView`, `recordDispView`) while storing every spec, target view, codec, and
/// refinement edge inside `this.graph: GraphStore` alongside checkers, machines, simulations,
/// and Unison module snapshots.
///
/// Legacy v1 directories (`objects/<viewHash>.json` + v1 `index.json`) migrate transparently
/// on load via `GraphStore`.

import { resolve } from "node:path"
import type { Session } from "../eval/types.js"
import { spacetimeBackend } from "../eval/spacetime.js"
import {
  isKernelTrusted,
  provenanceFromCertKind,
  trustTierOfCertKind,
  type CertKind,
  type ProvenanceRecord,
  type TrustTier,
} from "../core/provenance.js"
import {
  canonicalJson,
  computeEdgeId,
  computeKernelHash,
  computeNodeId,
  DEFAULT_STORE_DIR,
  GraphStore,
  hashTreeHandle,
  hashViewCode,
  parseCanonicalJson,
  resolveReadStoreDir,
} from "../graph/store.js"
import type {
  CodecNode,
  CpuClassCost,
  CpuCostModelNode,
  EdgeStatus,
  GraphEdge,
  ObjectiveId,
  TargetId,
  TermNode,
  ViewCodeNode,
  ViewMetrics,
  ViewTier,
} from "../graph/types.js"

export type { CertKind, ProvenanceRecord, TrustTier }
export { isKernelTrusted }
export type { TargetId, ViewTier, ObjectiveId, ViewMetrics, CpuClassCost, CpuCostModelNode }
export {
  DEFAULT_STORE_DIR,
  resolveReadStoreDir,
  canonicalJson,
  parseCanonicalJson,
  hashTreeHandle,
  hashViewCode,
  computeKernelHash,
}

export interface ProofReceipt {
  kind: CertKind
  /// Disp proof term or theorem source (zero-trust re-verifiable from scratch)
  dispProof?: string
  /// Named certificate (e.g. in `lib/wasm/proofs.disp`)
  certName?: string
  /// Certified rewrite rules used during e-graph/lowering derivation
  rulesUsed?: string[]
  /// Kernel source digest under which this proof was last verified
  verifiedByKernelHash?: string
  /// Unified `T_0`-rooted provenance record (`src/core/provenance.ts`)
  provenance?: ProvenanceRecord
}

/// Resolve a stored view's unified `ProvenanceRecord` (even for older views without `proof.provenance`).
export function viewProvenance(v: StoredView, expectedKernelHash?: string): ProvenanceRecord {
  if (expectedKernelHash != null) {
    return provenanceFromCertKind(v.proof.kind, v.viewHash, v.proof.verifiedByKernelHash, expectedKernelHash)
  }
  if (v.proof.provenance) return v.proof.provenance
  const tier = trustTierOfCertKind(v.proof.kind, true)
  const kh = v.proof.verifiedByKernelHash
  return isKernelTrusted(tier) && kh
    ? { tier, certChain: [kh, v.viewHash], rootLockHash: kh }
    : { tier, certChain: [] }
}

export interface RepresentationInfo {
  /// Source (Tier-0) Disp type name, e.g. `"Nat"` or `"List(Nat)"`
  fromType: string
  /// Target (Tier-1/2) representation type name, e.g. `"BinNat"`, `"DiffList(Nat)"`, `"U64"`
  toType: string
  /// Named `Equiv` or guarded-codec witness justifying the swap
  equivName: string
  /// Optional Merkle SHA-256 of the `Equiv` tree handle (enables cross-view boundary fusion checks)
  equivHash?: string
  /// Whether intermediate `to`/`from` conversions were fused away
  fused?: boolean
  /// True when the representation is bounded (e.g. `U64`) and traps on overflow to fall back to Tier 0
  guardedOverflow?: boolean
}

export interface StoredView<TCode = unknown> {
  schemaVersion: 1
  viewHash: string
  specName: string
  specHash: string
  tier: ViewTier
  target: TargetId
  arity: number
  /// Tier 1: Disp/ternary source; Tier 2: target IR AST or serialized code
  code: TCode
  proof: ProofReceipt
  metrics: ViewMetrics
  /// Optional cubical/observational representation swap metadata (`Equiv(A, B)` or guarded `U64`)
  representation?: RepresentationInfo
  /// Optional pre-emitted target binary (e.g. `.wasm` bytes, base64-encoded)
  wasmBytesB64?: string
  createdAt: string
}

export interface StoreIndexEntry {
  specName: string
  views: string[]
}

export interface RefinementIndex {
  schemaVersion: 1
  kernelHash: string
  rulesHash?: string
  entries: Record<string, StoreIndexEntry>
}

export type ObjectiveFn = (view: StoredView) => number | null

export interface QueryOpts {
  target?: TargetId
  tier?: ViewTier
  /// When true, ignore `"bounded-exhaustive"` views (enforces `--strict-kernel` discipline)
  strictKernel?: boolean
  /// When set, ignore views whose `proof.verifiedByKernelHash` does not match this kernel digest
  requireKernelHash?: string
  /// When set, match only views produced via this representation equivalence name
  equivName?: string
}

export interface StoreInstallReport {
  hits: { name: string; specHash: string; viewHash: string; target: TargetId; score: number; certKind: CertKind }[]
  misses: string[]
  skippedStrict: string[]
  staleKernel: string[]
}

/// Built-in objective functions mapping a `StoredView` to a finite cost (`null` = inapplicable / +∞).
export function objectiveScorer(obj: ObjectiveId | ObjectiveFn): ObjectiveFn {
  if (typeof obj === "function") return obj
  switch (obj) {
    case "x86-latency":
      return v => (v.metrics.jitNs !== undefined ? v.metrics.jitNs : v.metrics.calibratedNs ?? v.metrics.wasmOps ?? v.metrics.x86Bytes ?? null)
    case "x86-cycles":
      return v => (v.metrics.x86Cycles !== undefined ? v.metrics.x86Cycles : v.metrics.x86SimCycles ?? v.metrics.jitNs ?? v.metrics.x86Bytes ?? null)
    case "wasm-compact":
      return v => (v.metrics.wasmBytes !== undefined ? v.metrics.wasmBytes : v.metrics.instrCount ?? null)
    case "wasm-ops":
      return v => v.metrics.wasmOps ?? null
    case "disp-steps":
      return v => v.metrics.dispSteps ?? null
    case "spacetime-heat":
      return v => v.metrics.spacetimeHeatFJ ?? null
    case "spacetime-wires":
      return v => v.metrics.spacetimeWireHops ?? null
    case "spacetime-steps":
      return v => v.metrics.spacetimeSteps ?? null
  }
}

/// Check whether `a` Pareto-dominates `b` across latency, code size, Disp steps, and Spacetime physical axes.
function dominates(a: ViewMetrics, b: ViewMetrics): boolean {
  const keys: (keyof ViewMetrics)[] = [
    "jitNs", "x86Cycles", "x86Bytes", "wasmBytes", "wasmOps", "dispSteps",
    "spacetimeHeatFJ", "spacetimeWireHops", "spacetimeSteps",
  ]
  let compared = 0
  let strictlyBetter = false
  for (const k of keys) {
    const va = a[k], vb = b[k]
    if (va === undefined && vb === undefined) continue
    if (va === undefined || vb === undefined) return false // incomparable axis
    compared++
    if (va > vb) return false
    if (va < vb) strictlyBetter = true
  }
  return compared > 0 && strictlyBetter
}

/// Measure a Disp function handle on the memo-free, spatially-priced Spacetime Wiring backend
/// across one or more argument tuples (transferred via canonical ternary text).
export function measureOnSpacetime<H>(
  session: Pick<Session<H>, "dumpTernary">,
  fnHandle: H,
  argTuples: readonly (readonly H[])[],
): {
  results: string[]
  metrics: Pick<ViewMetrics, "spacetimeSteps" | "spacetimeCopies" | "spacetimeWireHops" | "spacetimeHeatFJ" | "spacetimePeakNodes">
} {
  const fnTernary = session.dumpTernary(fnHandle)
  const sp = spacetimeBackend.createSession()
  try {
    const results: string[] = []
    for (const args of argTuples) {
      let cur = sp.loadTernary(fnTernary)
      for (const a of args) {
        cur = sp.apply(cur, sp.loadTernary(session.dumpTernary(a)))
      }
      results.push(sp.dumpTernary(cur))
    }
    const st = sp.stats!()
    return {
      results,
      metrics: {
        spacetimeSteps: st.steps,
        spacetimeCopies: st.copies ?? 0,
        spacetimeWireHops: st.wireHops ?? 0,
        spacetimeHeatFJ: st.heatFJ ?? 0,
        spacetimePeakNodes: st.peakNodes ?? 0,
      },
    }
  } finally {
    sp.dispose()
  }
}

/// Measure a Disp realization on Spacetime Wiring and record it in a `RefinementStore`
/// under `specHandle`'s Merkle SHA-256 (co-located with any other target views for the same spec).
export function recordSpacetimeView<H>(
  store: RefinementStore,
  session: Pick<Session<H>, "classify" | "dumpTernary">,
  opts: {
    specName: string
    specHandle: H
    implHandle: H
    arity: number
    argTuples: readonly (readonly H[])[]
    proof: ProofReceipt
    representation?: RepresentationInfo
    codeLabel?: string
  },
): { view: StoredView<string>; results: string[] } {
  const specNode = store.graph.putTerm(session, opts.specHandle, { label: opts.specName })
  const { results, metrics } = measureOnSpacetime(session, opts.implHandle, opts.argTuples)
  const code = opts.codeLabel ?? session.dumpTernary(opts.implHandle)
  const view = store.put({
    specName: opts.specName,
    specHash: specNode.id,
    tier: 1,
    target: "spacetime",
    arity: opts.arity,
    code,
    proof: {
      ...opts.proof,
      verifiedByKernelHash: opts.proof.verifiedByKernelHash ?? store.kernelHash,
    },
    metrics,
    ...(opts.representation ? { representation: opts.representation } : {}),
  }) as StoredView<string>
  return { view, results }
}

/// Record a Tier-1 pure-Disp realization (e.g. a cubical `Equiv` representation swap) in `RefinementStore`
/// under `specHandle`'s Merkle SHA-256, co-located with any Spacetime or Wasm views for the same spec.
export function recordDispView<H>(
  store: RefinementStore,
  session: Pick<Session<H>, "classify" | "dumpTernary">,
  opts: {
    specName: string
    specHandle: H
    implHandle: H
    arity: number
    proof: ProofReceipt
    metrics: ViewMetrics
    representation?: RepresentationInfo
    codeLabel?: string
  },
): StoredView<string> {
  const specNode = store.graph.putTerm(session, opts.specHandle, { label: opts.specName })
  const code = opts.codeLabel ?? session.dumpTernary(opts.implHandle)
  return store.put({
    specName: opts.specName,
    specHash: specNode.id,
    tier: 1,
    target: "disp",
    arity: opts.arity,
    code,
    proof: {
      ...opts.proof,
      verifiedByKernelHash: opts.proof.verifiedByKernelHash ?? store.kernelHash,
    },
    metrics: opts.metrics,
    ...(opts.representation ? { representation: opts.representation } : {}),
  }) as StoredView<string>
}

// ---- RefinementStore (GraphStore-backed projection) ----

export class RefinementStore {
  readonly dir: string
  readonly graph: GraphStore
  readonly indexPath: string

  constructor(dirOrGraph: string | GraphStore = DEFAULT_STORE_DIR, kernelHash: string = computeKernelHash()) {
    if (dirOrGraph instanceof GraphStore) {
      this.graph = dirOrGraph
      this.dir = dirOrGraph.dir
    } else {
      this.dir = resolve(dirOrGraph)
      this.graph = new GraphStore(this.dir, kernelHash)
    }
    this.indexPath = this.graph.indexPath
  }

  get kernelHash(): string { return this.graph.kernelHash }

  /// Reconstruct a `StoredView` projection from a `refines` `GraphEdge` + its `ViewCodeNode` & optional `CodecNode`.
  #edgeToView<TCode = unknown>(edge: GraphEdge): StoredView<TCode> | null {
    if (edge.status.tag === "refuted") return null
    const viewNode = this.graph.getNode<ViewCodeNode>(edge.src)
    if (!viewNode || viewNode.kind !== "view_code") return null

    const specName =
      typeof edge.meta?.specName === "string"
        ? edge.meta.specName
        : this.graph.getNode<TermNode>(edge.dst)?.label ?? edge.dst

    const st = edge.status
    const certKind: CertKind =
      (st.tag === "proved_by" || st.tag === "open") && st.certKind
        ? st.certKind
        : st.tag === "proved_by"
          ? "kernel-certified"
          : "bounded-exhaustive"

    const verifiedByKernelHash =
      st.tag === "proved_by" || st.tag === "open" ? st.verifiedByKernelHash : undefined
    const proof: ProofReceipt = {
      kind: certKind,
      ...(st.tag === "proved_by" || st.tag === "open"
        ? {
            ...(st.dispProof ? { dispProof: st.dispProof } : {}),
            ...(st.certName ? { certName: st.certName } : {}),
            ...(st.rulesUsed ? { rulesUsed: st.rulesUsed } : {}),
            ...(verifiedByKernelHash ? { verifiedByKernelHash } : {}),
            ...(st.provenance ? { provenance: st.provenance } : {}),
          }
        : {}),
    }

    let representation: RepresentationInfo | undefined
    if (edge.codecId) {
      const c = this.graph.getNode<CodecNode>(edge.codecId)
      if (c && c.kind === "codec") {
        representation = {
          fromType: c.fromType,
          toType: c.toType,
          equivName: c.equivName,
          ...(c.equivHash ? { equivHash: c.equivHash } : {}),
          ...(c.fused !== undefined ? { fused: c.fused } : {}),
          ...(c.guardedOverflow !== undefined ? { guardedOverflow: c.guardedOverflow } : {}),
        }
      }
    }

    let wasmBytesB64: string | undefined
    if (viewNode.wasmBlobRef) {
      const bytes = this.graph.getBlob(viewNode.wasmBlobRef, ".wasm")
      if (bytes) wasmBytesB64 = bytes.toString("base64")
    }

    return {
      schemaVersion: 1,
      viewHash: viewNode.id,
      specName,
      specHash: edge.dst,
      tier: viewNode.tier,
      target: viewNode.target,
      arity: viewNode.arity,
      code: viewNode.code as TCode,
      proof,
      metrics: { ...(edge.metrics ?? {}) },
      ...(representation ? { representation } : {}),
      ...(wasmBytesB64 ? { wasmBytesB64 } : {}),
      createdAt: edge.createdAt,
    }
  }

  /// Store a verified view as a `ViewCodeNode` + optional `CodecNode` + `refines` `GraphEdge`
  /// inside `this.graph`, without overwriting incomparable Pareto peers.
  put<TCode = unknown>(
    input: Omit<StoredView<TCode>, "schemaVersion" | "viewHash" | "createdAt"> & { viewHash?: string; createdAt?: string },
  ): StoredView<TCode> {
    const viewHash = input.viewHash ?? hashViewCode(input.target, input.code)
    const createdAt = input.createdAt ?? new Date().toISOString()

    // Ensure spec TermNode exists & register Unison name
    if (!this.graph.hasNode(input.specHash)) {
      this.graph.putNode<TermNode>({
        kind: "term",
        id: input.specHash,
        blobRef: input.specHash,
        byteLen: 0,
        label: input.specName,
      })
    }
    this.graph.setName(input.specName, input.specHash)

    // Store optional `.wasm` bytes in content-addressed blob store
    let wasmBlobRef: string | undefined
    if (input.wasmBytesB64) {
      wasmBlobRef = this.graph.putBlob(Buffer.from(input.wasmBytesB64, "base64"), ".wasm")
    }

    // Store ViewCodeNode
    const viewNode: ViewCodeNode = {
      kind: "view_code",
      id: viewHash,
      target: input.target,
      tier: input.tier,
      arity: input.arity,
      code: input.code,
      ...(wasmBlobRef ? { wasmBlobRef } : {}),
      label: `${input.specName}@${input.target}`,
    }
    this.graph.putNode(viewNode)

    // Store optional CodecNode
    let codecId: string | undefined
    if (input.representation) {
      codecId = computeNodeId("codec", input.representation)
      this.graph.putNode<CodecNode>({
        kind: "codec",
        id: codecId,
        fromType: input.representation.fromType,
        toType: input.representation.toType,
        equivName: input.representation.equivName,
        ...(input.representation.equivHash ? { equivHash: input.representation.equivHash } : {}),
        ...(input.representation.fused !== undefined ? { fused: input.representation.fused } : {}),
        ...(input.representation.guardedOverflow !== undefined ? { guardedOverflow: input.representation.guardedOverflow } : {}),
      })
    }

    const srcMachineId = this.graph.ensureExternalMachine(`target:${input.target}`, input.target).id
    const dstMachineId = this.graph.ensureExternalMachine("target:disp", "disp").id
    const kernelCheckerId = this.graph.ensureKernelChecker(
      input.proof.verifiedByKernelHash ?? this.graph.kernelHash,
    ).id

    const prov = input.proof.provenance ?? (
      input.proof.verifiedByKernelHash
        ? provenanceFromCertKind(input.proof.kind, viewHash, input.proof.verifiedByKernelHash)
        : { tier: trustTierOfCertKind(input.proof.kind, true), certChain: [] }
    )

    const status: EdgeStatus =
      input.proof.kind === "kernel-certified" && input.proof.verifiedByKernelHash
        ? {
            tag: "proved_by",
            metaCheckerId: kernelCheckerId,
            verifiedByKernelHash: input.proof.verifiedByKernelHash,
            certKind: input.proof.kind,
            ...(input.proof.certName ? { certName: input.proof.certName } : {}),
            ...(input.proof.dispProof ? { dispProof: input.proof.dispProof } : {}),
            ...(input.proof.rulesUsed ? { rulesUsed: input.proof.rulesUsed } : {}),
            provenance: prov,
            verifiedAt: createdAt,
          }
        : {
            tag: "open",
            testsPassed: input.proof.kind === "bounded-exhaustive" ? 1 : 0,
            certKind: input.proof.kind,
            ...(input.proof.certName ? { certName: input.proof.certName } : {}),
            ...(input.proof.dispProof ? { dispProof: input.proof.dispProof } : {}),
            ...(input.proof.rulesUsed ? { rulesUsed: input.proof.rulesUsed } : {}),
            ...(input.proof.verifiedByKernelHash ? { verifiedByKernelHash: input.proof.verifiedByKernelHash } : {}),
            provenance: prov,
            lastTestedAt: createdAt,
          }

    // If an older edge exists for the same `(viewHash, specHash)` with a different codecId, remove it so viewHash stays unique per spec.
    for (const prev of this.graph.edgesFrom(viewHash, { kind: "refines", dst: input.specHash })) {
      if (prev.codecId !== codecId) this.graph.deleteEdge(prev.id)
    }

    const edge = this.graph.putEdge(
      {
        id: computeEdgeId({
          kind: "refines",
          src: viewHash,
          dst: input.specHash,
          srcMachineId,
          dstMachineId,
          codecId,
        }),
        kind: "refines",
        src: viewHash,
        dst: input.specHash,
        srcMachineId,
        dstMachineId,
        ...(codecId ? { codecId } : {}),
        status,
        metrics: { ...input.metrics },
        createdAt,
        meta: {
          specName: input.specName,
          viewHash,
        },
      },
      input.specName,
    )

    return this.#edgeToView<TCode>(edge)!
  }

  /// Read one stored view object by its `viewHash`.
  getObject<TCode = unknown>(viewHash: string): StoredView<TCode> | null {
    const edges = this.graph.edgesFrom(viewHash, { kind: "refines" })
    if (edges.length === 0) return null
    return this.#edgeToView<TCode>(edges[0]!)
  }

  /// Return all stored (non-refuted) views for `specHash`.
  viewsFor(specHash: string, opts: QueryOpts = {}): StoredView[] {
    const edges = this.graph.edgesTo(specHash, { kind: "refines" })
    const out: StoredView[] = []
    for (const e of edges) {
      const v = this.#edgeToView(e)
      if (!v) continue
      if (opts.target && v.target !== opts.target) continue
      if (opts.tier && v.tier !== opts.tier) continue
      if (opts.strictKernel && !isKernelTrusted(viewProvenance(v, opts.requireKernelHash).tier)) continue
      if (opts.requireKernelHash && v.proof.verifiedByKernelHash !== opts.requireKernelHash) continue
      if (opts.equivName && v.representation?.equivName !== opts.equivName) continue
      out.push(v)
    }
    return out
  }

  /// Select the lowest-cost view for `specHash` under `objective` (`null` if none qualifies).
  bestFor(
    specHash: string,
    objective: ObjectiveId | ObjectiveFn,
    opts: QueryOpts = {},
  ): { view: StoredView; score: number } | null {
    const scoreFn = objectiveScorer(objective)
    let best: { view: StoredView; score: number } | null = null
    for (const v of this.viewsFor(specHash, opts)) {
      const s = scoreFn(v)
      if (s === null || !Number.isFinite(s)) continue
      if (!best || s < best.score) best = { view: v, score: s }
    }
    return best
  }

  /// Pareto frontier of views for `specHash` (drops strictly dominated peers of the same target & cert kind).
  paretoFrontier(specHash: string, opts: QueryOpts = {}): StoredView[] {
    const vs = this.viewsFor(specHash, opts)
    return vs.filter(cand =>
      !vs.some(other =>
        other.viewHash !== cand.viewHash
        && other.target === cand.target
        && other.proof.kind === cand.proof.kind
        && dominates(other.metrics, cand.metrics),
      ),
    )
  }

  /// Drop strictly dominated views from disk for `specHash` (compact storage without losing any objective winner).
  pruneDominated(specHash: string): number {
    const edges = this.graph.edgesTo(specHash, { kind: "refines" })
    if (edges.length === 0) return 0
    const keep = new Set(this.paretoFrontier(specHash).map(v => v.viewHash))
    let removed = 0
    for (const e of edges) {
      if (!keep.has(e.src)) {
        if (this.graph.deleteEdge(e.id)) removed++
      }
    }
    return removed
  }

  /// Clear cached check stamps (`verifiedByKernelHash`) and optional binary blobs — forces zero-trust re-verification.
  clearCheckCache(): number {
    let touched = 0
    for (const e of this.graph.allEdges({ kind: "refines" })) {
      const st = e.status
      if (st.tag === "proved_by") {
        e.status = {
          tag: "open",
          testsPassed: 0,
          certKind: st.certKind ?? "kernel-certified",
          ...(st.certName ? { certName: st.certName } : {}),
          ...(st.dispProof ? { dispProof: st.dispProof } : {}),
          ...(st.rulesUsed ? { rulesUsed: st.rulesUsed } : {}),
        }
      } else if (st.tag === "open") {
        const { verifiedByKernelHash: _drop, provenance: _dropP, ...rest } = st
        e.status = rest
      }
      this.graph.putEdge(e)
      const vn = this.graph.getNode<ViewCodeNode>(e.src)
      if (vn && vn.kind === "view_code" && vn.wasmBlobRef) {
        delete vn.wasmBlobRef
        this.graph.putNode(vn)
      }
      touched++
    }
    return touched
  }

  /// Stamp a view as verified under `kernelHash` (after running a real verifier).
  markVerified(viewHash: string, kernelHash: string, wasmBytes?: Uint8Array | null): StoredView | null {
    const edges = this.graph.edgesFrom(viewHash, { kind: "refines" })
    if (edges.length === 0) return null
    const vn = this.graph.getNode<ViewCodeNode>(viewHash)
    if (!vn || vn.kind !== "view_code") return null

    if (wasmBytes) {
      vn.wasmBlobRef = this.graph.putBlob(wasmBytes, ".wasm")
      this.graph.putNode(vn)
    }

    const kernelCheckerId = this.graph.ensureKernelChecker(kernelHash).id
    let firstView: StoredView | null = null
    for (const e of edges) {
      const st = e.status
      const certKind: CertKind =
        (st.tag === "proved_by" || st.tag === "open") && st.certKind ? st.certKind : "kernel-certified"
      const prov = provenanceFromCertKind(certKind, viewHash, kernelHash)
      if (certKind === "kernel-certified") {
        e.status = {
          tag: "proved_by",
          metaCheckerId: kernelCheckerId,
          verifiedByKernelHash: kernelHash,
          certKind,
          ...(st.tag === "proved_by" || st.tag === "open"
            ? {
                ...(st.certName ? { certName: st.certName } : {}),
                ...(st.dispProof ? { dispProof: st.dispProof } : {}),
                ...(st.rulesUsed ? { rulesUsed: st.rulesUsed } : {}),
              }
            : {}),
          provenance: prov,
          verifiedAt: new Date().toISOString(),
        }
      } else if (st.tag === "open") {
        e.status = {
          ...st,
          verifiedByKernelHash: kernelHash,
          provenance: prov,
        }
      }
      if (wasmBytes) {
        e.metrics = { ...(e.metrics ?? {}), wasmBytes: wasmBytes.length }
      }
      this.graph.putEdge(e)
      if (!firstView) firstView = this.#edgeToView(e)
    }
    this.graph.setKernelHash(kernelHash)
    return firstView
  }

  /// Match `(name, handle)` bindings against stored views for `objective` and invoke `install`
  /// for each qualifying winner (backend-agnostic; enforces `strictKernel` and `requireKernelHash`).
  installForBindings<H>(
    session: Pick<Session<H>, "classify">,
    bindings: readonly { name: string; handle: H }[],
    objective: ObjectiveId | ObjectiveFn,
    install: (handle: H, view: StoredView) => boolean,
    opts: QueryOpts = {},
  ): StoreInstallReport {
    const memo = new Map<H, string>()
    const report: StoreInstallReport = { hits: [], misses: [], skippedStrict: [], staleKernel: [] }

    for (const { name, handle } of bindings) {
      const specHash = hashTreeHandle(session, handle, memo)
      const allForTarget = this.viewsFor(specHash, { target: opts.target, tier: opts.tier })
      if (allForTarget.length === 0) {
        report.misses.push(name)
        continue
      }
      const best = this.bestFor(specHash, objective, opts)
      if (!best) {
        if (opts.strictKernel && !allForTarget.some(v => v.proof.kind === "kernel-certified")) {
          report.skippedStrict.push(name)
        } else {
          report.staleKernel.push(name)
        }
        continue
      }
      const { view, score } = best
      if (install(handle, view)) {
        report.hits.push({
          name,
          specHash,
          viewHash: view.viewHash,
          target: view.target,
          score,
          certKind: view.proof.kind,
        })
      } else {
        report.skippedStrict.push(name)
      }
    }
    return report
  }

  /// Store a calibrated empirical x86-64 CPU cost model keyed by `(cpuId, modelHash)`.
  /// Strictly empirical (`provenance: "empirical"`): never creates `proved_by` edges or enters `T_0` chains.
  putCpuCostModel(
    input: Omit<CpuCostModelNode, "kind" | "id" | "provenance" | "modelHash" | "calibratedAt"> & {
      modelHash?: string
      calibratedAt?: string
    },
  ): CpuCostModelNode {
    const payloadForHash = {
      cpuId: input.cpuId,
      modelVersion: input.modelVersion,
      issueWidth: input.issueWidth,
      retireWidth: input.retireWidth,
      robSize: input.robSize,
      zeroIdiom: input.zeroIdiom,
      macroFusion: input.macroFusion,
      classes: input.classes,
    }
    const modelHash = input.modelHash ?? computeNodeId("cpu_cost_model_payload", payloadForHash).slice(0, 24)
    const id = computeNodeId("cpu_cost_model", { cpuId: input.cpuId, modelHash })
    const node: CpuCostModelNode = {
      kind: "cpu_cost_model",
      id,
      provenance: "empirical",
      cpuId: input.cpuId,
      vendor: input.vendor,
      ...(input.brand ? { brand: input.brand } : {}),
      counterKind: input.counterKind,
      modelVersion: input.modelVersion,
      modelHash,
      issueWidth: input.issueWidth,
      retireWidth: input.retireWidth,
      robSize: input.robSize,
      zeroIdiom: input.zeroIdiom,
      macroFusion: input.macroFusion,
      classes: input.classes,
      ...(input.validation ? { validation: input.validation } : {}),
      calibratedAt: input.calibratedAt ?? new Date().toISOString(),
    }
    this.graph.putNode(node)
    this.graph.setName(`cpu_cost_model:${input.cpuId}`, id)
    return node
  }

  /// Fetch the latest (or specific `modelHash`) empirical CPU cost model for `cpuId`.
  getCpuCostModel(cpuId: string, modelHash?: string): CpuCostModelNode | null {
    if (modelHash) {
      const id = computeNodeId("cpu_cost_model", { cpuId, modelHash })
      const n = this.graph.getNode<CpuCostModelNode>(id)
      return n && n.kind === "cpu_cost_model" ? n : null
    }
    const namedId = this.graph.getName(`cpu_cost_model:${cpuId}`)
    if (namedId) {
      const n = this.graph.getNode<CpuCostModelNode>(namedId)
      if (n && n.kind === "cpu_cost_model") return n
    }
    const matches = this.listCpuCostModels(cpuId)
    return matches.length > 0 ? matches[matches.length - 1]! : null
  }

  /// List all stored empirical CPU cost models (optionally filtered to one `cpuId`).
  listCpuCostModels(cpuId?: string): CpuCostModelNode[] {
    const all = this.graph.allNodes("cpu_cost_model") as CpuCostModelNode[]
    const filtered = cpuId ? all.filter(m => m.cpuId === cpuId) : all
    return filtered.sort((a, b) => a.calibratedAt.localeCompare(b.calibratedAt))
  }

  stats(): { specs: number; objects: number; kernelHash: string; nodes: number; edges: number } {
    const bySpec = this.graph.refinesBySpecMap()
    const specs = Object.values(bySpec).filter(e => e.edgeIds.length > 0).length
    const objects = Object.values(bySpec).reduce((n, e) => n + e.edgeIds.length, 0)
    const gs = this.graph.stats()
    return { specs, objects, kernelHash: this.graph.kernelHash, nodes: gs.nodes, edges: gs.edges }
  }
}
