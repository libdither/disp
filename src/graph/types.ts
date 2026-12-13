/// Unified content-addressed Theory / Checker / Machine / Refinement Graph (`src/graph/types.ts`).
///
/// Unifies:
///   - Compiled disp terms (`TermNode`) and target IR views (`ViewCodeNode`)
///   - Checkers & refuters (`CheckerNode` — in-language like `H_FULL`/`stlc` or external like Lean 4/Rocq 9)
///   - Machines & interpreters (`MachineNode` — disp models like `Machine.advance`/`Wasm.exec` or external host runners)
///   - Data representation bridges (`CodecNode` — `Nat <-> U64`, `List <-> DiffList`)
///   - Unison-style source files & elaborated module records (`SourceNode`, `ElabSnapshotNode`)
///
/// Every node and edge is immutable and content-addressed by SHA-256; mutable human names
/// live strictly outside hashes in the `NameSpace` table.

import type { CertKind, ProvenanceRecord } from "../core/provenance.js"
import type { BundleMethodMeta, BundleVariantMeta } from "../core/frontend.js"
import type { Expr } from "../parse.js"

export type NodeId = string // 64-hex SHA-256 (or 24-hex legacy viewHash during v1 migration)
export type EdgeId = string

export type TargetId = "disp" | "wasm-0" | "x86-64" | "spacetime"
export type ViewTier = 1 | 2
export type ObjectiveId =
  | "x86-latency"
  | "x86-cycles"
  | "wasm-compact"
  | "wasm-ops"
  | "disp-steps"
  | "spacetime-heat"
  | "spacetime-wires"
  | "spacetime-steps"

export interface ViewMetrics {
  dispSteps?: number
  wasmOps?: number
  wasmBytes?: number
  jitNs?: number
  /// Measured median x86-64 hardware core cycles (via `RDPRU`/`RDTSCP`)
  x86Cycles?: number
  /// Emitted x86-64 machine-code size in bytes (`lib/x86/emit.disp`)
  x86Bytes?: number
  /// Simulated OOO cycles predicted by `lib/x86/sim.disp` for `x86CpuId`
  x86SimCycles?: number
  /// Host CPU stepping identifier for empirical x86 metrics
  x86CpuId?: string
  /// Hardware-calibrated predicted latency (ns) from fitted op/alloc/callback weights
  calibratedNs?: number
  /// Measured asymptotic scaling across multi-size inputs
  scalingOrder?: "O(1)" | "O(log n)" | "O(n)" | "O(n log n)" | "O(n^2)" | "O(2^n)"
  /// Observed latency slope (ns per unit input size) from multi-size probes
  nsPerUnit?: number
  instrCount?: number
  cacheMisses?: number
  spacetimeSteps?: number
  spacetimeCopies?: number
  spacetimeWireHops?: number
  spacetimeHeatFJ?: number
  spacetimePeakNodes?: number
}

// ---- Serialized Unison-style module export metadata (session-independent ScopeEntry) ----

export interface SerializedSigParam {
  name: string
  default: Expr | null
}

export interface SerializedLicenseCert {
  oldId: NodeId
  payloadId: NodeId
}

export interface SerializedVariantMeta {
  enumType: string
  tag: string
  fieldTypes: (Expr | null)[]
  tagId?: NodeId
}

export interface SerializedExport {
  checked?: { module: NodeId; index: number; uses?: number[] }
  name: string
  treeId: NodeId
  typeId?: NodeId | null
  typeExpr?: Expr | null
  verifiedBy?: string | null
  guardId?: NodeId | null
  cert?: SerializedLicenseCert | null
  params?: SerializedSigParam[]
  methodMeta?: BundleMethodMeta | null
  variantMeta?: SerializedVariantMeta | null
}

// ---- Nodes ----

export interface TermNode {
  kind: "term"
  id: NodeId
  blobRef: NodeId
  byteLen: number
  /** `"tern"` (default) stores preorder ternary text; `"dag"` stores O(|unique nodes|) shared TreeDagNode[]. */
  blobFormat?: "tern" | "dag"
  gzipped?: boolean
  label?: string
}

/// Canonical portable payload stored inside a `ViewCodeNode` with `target: "x86-64"`.
export interface X86ViewCode {
  kind: "x86-64-tree" | "x86-64-word"
  /** Base64-encoded x86-64 machine code emitted by `lib/x86/{emit,fo_x86}.disp`. */
  bytesB64: string
  /** Serialized Disp ternary strings for `tconsts` (hydrated into arena handles on load). */
  tconstsTernary?: string[]
  memWords?: number
  tactic?: string
  cpuId?: string
}

export interface ViewCodeNode {
  kind: "view_code"
  id: NodeId
  target: TargetId
  tier: ViewTier
  arity: number
  code: unknown
  wasmBlobRef?: NodeId
  label?: string
}

export interface CheckerPowerMeta {
  strength?: string
  rankLabel?: string
  powerTier?: "core" | "unconditional" | "relative" | "anchor" | "axiom-anchor"
  axiom?: string
  axiomLabel?: string
  modelInterface?: string
  citation?: string
  summary?: string
  proverBase?: "lean4" | "rocq9"
}

export interface CheckerNode {
  kind: "checker"
  id: NodeId
  name: string
  impl:
    | { tag: "term"; termId: NodeId }
    | { tag: "external"; system: string; version: string; lockHash?: string }
  meta?: CheckerPowerMeta
}

export interface MachineNode {
  kind: "machine"
  id: NodeId
  name: string
  impl:
    | { tag: "term"; termId: NodeId }
    | { tag: "external"; runnerKey: string; abiHash?: string }
}

export interface CodecNode {
  kind: "codec"
  id: NodeId
  fromType: string
  toType: string
  equivName: string
  equivHash?: string
  encodeId?: NodeId
  decodeId?: NodeId
  fused?: boolean
  guardedOverflow?: boolean
}

export interface SourceNode {
  kind: "source"
  id: NodeId
  textBlobRef: NodeId
  byteLen: number
  pathHint?: string
  imports: string[]
}

export interface CstNode {
  kind: "cst"
  id: NodeId
  exactHash: NodeId
  semanticHash: NodeId
  blobRef: NodeId
  byteLen: number
  gzipped: boolean
  sourcePath?: string
}

export interface ElabSnapshotNode {
  kind: "elab"
  id: NodeId
  sourceId: NodeId
  frontendName: string
  parserVersion: string
  raw: boolean
  fillSignature: string
  /** Merkle hash of the module's own record TermNode (modules are records/defs storing defs). */
  moduleRecordId?: NodeId
  /** Optional module-level type TermNode (e.g. functor face Pi-into-Record). */
  moduleTypeId?: NodeId | null
  exports: SerializedExport[]
  /** Import spec -> ElabSnapshotNode id used during elaboration (invalidates on transitive change). */
  importElabIds: Record<string, NodeId>
}

export interface RuleNode {
  kind: "rewrite_rule"
  id: NodeId
  name: string
  lhs: string
  rhs: string
  domain: "u64" | "tree" | "mixed" | "f64"
  certified: boolean
  doc?: string
  origin?: string
  testedInputs?: number
  proofWitness?: string
  verifiedByKernelHash?: string
  addedAt?: string
}

export interface LibraryEntryNode {
  kind: "library_entry"
  id: NodeId
  entryKind: "skeleton" | "fragment"
  name: string
  payload: unknown
  uses: number
  isTree?: boolean
}

export interface CpuClassCost {
  lat: number
  uops: number
  portMask: number
  measuredLatCycles?: number
  measuredTputCycles?: number
}

/// Empirical per-CPU microarchitectural cost model keyed by `(cpuId, modelHash)`.
/// Explicitly marked `provenance: "empirical"` and strictly separated from `T_0`-rooted proof chains.
export interface CpuCostModelNode {
  kind: "cpu_cost_model"
  id: NodeId
  provenance: "empirical"
  cpuId: string
  vendor: string
  brand?: string
  counterKind: string
  modelVersion: number
  modelHash: string
  issueWidth: number
  retireWidth: number
  robSize: number
  zeroIdiom: boolean
  macroFusion: boolean
  classes: Record<string, CpuClassCost>
  validation?: {
    kendallTau: number
    baselineKendallTau?: number
    kernelCount: number
  }
  calibratedAt: string
}

export type GraphNode =
  | TermNode
  | ViewCodeNode
  | CheckerNode
  | MachineNode
  | CodecNode
  | SourceNode
  | CstNode
  | ElabSnapshotNode
  | RuleNode
  | LibraryEntryNode
  | CpuCostModelNode

export type NodeKind = GraphNode["kind"]

// ---- Edges ----

export type EdgeKind =
  | "elaborates_to" // SourceNode -> ElabSnapshotNode (and ElabSnapshotNode -> TermNode)
  | "inhabits"      // TermNode v -> CheckerNode T
  | "refines"       // ViewCodeNode / TermNode (fast) -> TermNode (spec)
  | "reduces"       // CheckerNode A -> CheckerNode B (encoded soundness / trust reduction)
  | "implies"       // CheckerNode A -> CheckerNode B (literature consistency-strength implication, unencoded)
  | "simulates"     // MachineNode M_fast -> MachineNode M_ref (interpreter/compiler simulation)

export type TrustAxis = "logical" | "execution"

export type EdgeStatus =
  | {
      tag: "proved_by"
      metaCheckerId: NodeId
      certId?: NodeId
      runOnMachineId?: NodeId
      verifiedByKernelHash?: string
      certKind?: CertKind
      certName?: string
      dispProof?: string
      rulesUsed?: string[]
      provenance?: ProvenanceRecord
      verifiedAt: string
    }
  | {
      tag: "refuted"
      counterexampleId: NodeId
      runOnMachineId?: NodeId
      note?: string
      refutedAt: string
    }
  | {
      tag: "open"
      testsPassed: number
      certKind?: CertKind
      certName?: string
      dispProof?: string
      rulesUsed?: string[]
      verifiedByKernelHash?: string
      provenance?: ProvenanceRecord
      lastTestedAt?: string
      note?: string
    }
  | {
      tag: "anchor"
      trustAxis: TrustAxis
      note: string
    }

export type EdgeStatusTag = EdgeStatus["tag"]

export interface GraphEdge {
  id: EdgeId
  kind: EdgeKind
  src: NodeId
  dst: NodeId
  srcMachineId?: NodeId
  dstMachineId?: NodeId
  codecId?: NodeId
  translatorId?: NodeId
  status: EdgeStatus
  metrics?: ViewMetrics
  createdAt: string
  /** Optional freeform metadata (e.g. legacy `specName`, `viewHash`, bidirectional flag). */
  meta?: Record<string, unknown>
}

// ---- Trust policy & audit reports ----

export interface TrustPolicy {
  /** Logical anchor node IDs the caller trusts (e.g. Lean 4, Rocq 9, or H_FULL). */
  allowedLogicalAnchors: ReadonlySet<NodeId>
  /** Execution anchor node IDs the caller trusts (e.g. ext:rust-eager, ext:wasm-cranelift). */
  allowedExecutionAnchors: ReadonlySet<NodeId>
  /** Optional permission for empirically-tested Open edges (e.g. differential fuzzing). */
  allowOpenSimulations?: { minTests: number }
  /** Optional permission for Open refinements (e.g. bounded-exhaustive / ts-validated when not strict). */
  allowOpenRefinements?: { minTests?: number; allowedCertKinds?: readonly CertKind[] }
  /** When set, ProvedBy edges carrying a kernel hash must match this digest. */
  requireKernelHash?: string
  /** When true, require every logical justification to be ProvedBy/Anchor (no Open refinements). */
  strictKernel?: boolean
  /** Optimization objective when choosing among multiple valid paths. */
  objective?: ObjectiveId | ((edge: GraphEdge) => number | null)
}

export interface AnchorCut {
  /** True iff no trust cycles and no refuted dependencies were encountered. */
  sound: boolean
  /** Detected circular trust cycles (Gödel–Löb violations). Empty when acyclic. */
  cycles: NodeId[][]
  /** Minimal logical anchors relied upon. */
  logicalAnchors: NodeId[]
  /** Minimal execution anchors relied upon. */
  executionAnchors: NodeId[]
  /** Unproved Open edges relied upon. */
  openEdges: EdgeId[]
  /** Refuted edges encountered in the dependency closure (invalidates trust). */
  refutedEdges: EdgeId[]
  /** Missing node references encountered during traversal. */
  missingNodes: NodeId[]
}

export interface GraphAuditReport {
  nodes: number
  edges: number
  acyclic: boolean
  cycles: NodeId[][]
  refutedEdges: EdgeId[]
  openEdges: EdgeId[]
  provedEdges: EdgeId[]
  anchorEdges: EdgeId[]
  logicalAnchors: NodeId[]
  executionAnchors: NodeId[]
  certifiedRules?: NodeId[]
  uncertifiedRules?: NodeId[]
}

// ---- Mutable Unison namespace & derived index ----

export interface NameSpace {
  schemaVersion: 2
  /** Human name (e.g. "Nat.add", "core/kernel/H_FULL") -> immutable NodeId. */
  names: Record<string, NodeId>
  /** File path (repo-relative or abs) -> latest SourceNode id. */
  files: Record<string, NodeId>
}

export interface GraphIndex {
  schemaVersion: 2
  kernelHash: string
  rulesHash?: string
  nodesByKind: Record<NodeKind, NodeId[]>
  edgesBySrc: Record<NodeId, EdgeId[]>
  edgesByDst: Record<NodeId, EdgeId[]>
  edgesByKind: Record<EdgeKind, EdgeId[]>
  /** Fast lookup for RefinementStore compatibility: specHash -> refines EdgeIds. */
  refinesBySpec: Record<NodeId, { specName: string; edgeIds: EdgeId[] }>
}
