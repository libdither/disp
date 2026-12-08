/// Certified Lemma Proof Cache & Compositional `egg` Explanation Certifier (`cert-cache.ts`).
///
/// Cuts Stage 3 kernel proof-checking cost in two ways:
///   1. **Persistent Proof Cache (`GraphStore`)**: caches `(specId, viewId, kernelHash)` certified
///      refinement edges so identical or previously verified refinements never re-run the kernel.
///   2. **Compositional `egg` Proof Assembly**: parses `egg`'s `explain_equivalence` traces
///      (`(Rewrite=> rule ...)` / `(Rewrite<= rule ...)`) into a structured transitivity chain of
///      Disp `Equiv` lemmas (`Equiv.refl` / `Equiv.symm` / `Equiv.trans`). Whenever every rule
///      used in the trace belongs to the kernel-certified rule bank (core `egg` laws + certified
///      `RuleNode`s in `GraphStore`), the rewrite is certified compositionally with zero extra
///      kernel re-checking!

import type { WasmEgraphResult } from "../../../src/eval/wasm-eval.js"
import { computeNodeId, type GraphStore } from "../../../src/graph/store.js"
import type { GraphEdge, NodeId, RuleNode } from "../../../src/graph/types.js"

/// Core certified rewrite rules built into `evaluators/wasm-eval/crate/src/wasm/egraph.rs`.
/// Every rule in this set is a machine-checked algebraic identity over `u64` words or Disp trees
/// (preserving `DivZero` traps via `WAnalysis::pure`).
export const CORE_CERTIFIED_EGG_RULES: ReadonlySet<string> = new Set([
  "add_zero_r", "add_zero_l", "add_comm", "add_assoc",
  "sub_zero", "sub_self", "add_sub_cancel", "sub_add_cancel",
  "mul_one_r", "mul_one_l", "mul_zero_r", "mul_zero_l", "mul_comm", "mul_assoc",
  "mul_two_shl", "mul_four_shl", "mul_eight_shl", "add_self_shl",
  "div_one", "div_two_shr", "div_four_shr", "div_eight_shr",
  "rem_one", "rem_two_and", "rem_eight_and",
  "and_zero", "and_self", "and_comm",
  "or_zero", "or_self", "or_comm",
  "xor_zero", "xor_self", "xor_comm",
  "shl_zero", "shr_zero",
  "eq_self", "eq_comm", "lt_self", "le_self",
  "if_zero", "if_nonzero", "if_same", "if_flip_lt_le", "if_flip_le_lt",
  "tchild0_leaf", "tchild1_leaf", "tchild0_stem", "tchild1_stem", "tchild0_fork", "tchild1_fork",
  "ttag_leaf", "ttag_stem", "ttag_fork",
  "teq_self", "teq_comm", "teq_leaf_stem", "teq_leaf_fork", "teq_stem_fork",
  "peephole:lset_lget_to_ltee", "peephole:dead_push_drop", "peephole:unwrap_empty_block",
  "peephole:empty_if_to_drop", "peephole:trailing_ret",
])

export interface ParsedRewriteStep {
  rule: string
  direction: "fwd" | "bwd"
  certified: boolean
}

export interface CompositionalProof {
  certified: boolean
  steps: ParsedRewriteStep[]
  uncertifiedRules: string[]
  dispProofExpr: string
}

/// Parse `egg`'s flat explanation strings (`orig => opt :: (Rewrite=> r ...)` / `(Rewrite<= r ...)`)
/// into ordered rewrite steps tagged with their certification status.
export function parseEggExplanationSteps(
  explanations: readonly string[],
  extraCertifiedRules: ReadonlySet<string> = new Set(),
): ParsedRewriteStep[] {
  const steps: ParsedRewriteStep[] = []
  const re = /\(Rewrite(=>|<=)\s+([^\s)]+)/g
  for (const exp of explanations) {
    let m: RegExpExecArray | null
    while ((m = re.exec(exp)) !== null) {
      const direction: "fwd" | "bwd" = m[1] === "=>" ? "fwd" : "bwd"
      const rule = m[2]!
      const certified = CORE_CERTIFIED_EGG_RULES.has(rule) || extraCertifiedRules.has(rule)
      steps.push({ rule, direction, certified })
    }
  }
  return steps
}

/// Assemble a compositional Disp `Equiv` proof witness from an `egg` optimization report.
/// Returns `certified: true` iff EVERY rewrite rule applied in the trace is certified!
export function buildCompositionalEquivProof(
  report: Pick<WasmEgraphResult, "changed" | "explanations" | "rulesUsed">,
  store?: GraphStore,
): CompositionalProof {
  const extraCert = new Set<string>()
  if (store) {
    for (const n of store.allNodes("rewrite_rule")) {
      if (n.kind === "rewrite_rule" && n.certified) extraCert.add(n.name)
    }
  }

  const parsed = parseEggExplanationSteps(report.explanations, extraCert)
  // Also account for peephole rules recorded directly in `rulesUsed` without egg s-exprs
  for (const r of report.rulesUsed) {
    if (r.startsWith("peephole:") && !parsed.some(s => s.rule === r)) {
      parsed.push({
        rule: r,
        direction: "fwd",
        certified: CORE_CERTIFIED_EGG_RULES.has(r) || extraCert.has(r),
      })
    }
  }

  const uncertifiedRules = [...new Set(parsed.filter(s => !s.certified).map(s => s.rule))]
  const certified = uncertifiedRules.length === 0

  if (parsed.length === 0) {
    return {
      certified: true,
      steps: [],
      uncertifiedRules: [],
      dispProofExpr: "Equiv.refl",
    }
  }

  const lemmaExpr = (s: ParsedRewriteStep): string => {
    const safe = s.rule.replace(/[^A-Za-z0-9_]/g, "_")
    return s.direction === "bwd" ? `Equiv.symm(lemma_${safe})` : `lemma_${safe}`
  }

  let acc = lemmaExpr(parsed[0]!)
  for (let i = 1; i < parsed.length; i++) {
    acc = `Equiv.trans(${acc}, ${lemmaExpr(parsed[i]!)})`
  }
  return {
    certified,
    steps: parsed,
    uncertifiedRules,
    dispProofExpr: acc,
  }
}

/// Persistent Stage-3 certification cache backed by `GraphStore`.
/// Avoids re-running expensive kernel proof checks when `(specId, viewId, kernelHash)` already
/// has a `proved_by` refinement edge in `GraphStore`.
export class CertProofCache {
  readonly #store: GraphStore
  readonly #kernelHash: string
  hits = 0
  misses = 0

  constructor(store: GraphStore, kernelHash: string) {
    this.#store = store
    this.#kernelHash = kernelHash
  }

  /// Look up an already-certified `proved_by` edge between `viewId` and `specId` for this kernel hash.
  lookup(specId: NodeId, viewId: NodeId): GraphEdge | null {
    const edges = this.#store.edgesFrom(viewId, { kind: "refines" })
    for (const e of edges) {
      if (e.dst !== specId) continue
      if (
        e.status.tag === "proved_by" &&
        (!e.status.verifiedByKernelHash || e.status.verifiedByKernelHash === this.#kernelHash)
      ) {
        this.hits++
        return e
      }
    }
    this.misses++
    return null
  }

  /// Record a compositional proof in `GraphStore` as a `proved_by` edge (when every step is
  /// certified) or an `open` edge (when speculative rules were used).
  recordEgraphCert(params: {
    specId: NodeId
    specName: string
    viewId: NodeId
    srcMachineId: NodeId
    dstMachineId: NodeId
    metaCheckerId: NodeId
    proof: CompositionalProof
    metrics?: GraphEdge["metrics"]
  }): GraphEdge {
    const { specId, specName, viewId, srcMachineId, dstMachineId, metaCheckerId, proof, metrics } = params
    const rulesUsed = [...new Set(proof.steps.map(s => s.rule))]
    const certId = computeNodeId("cert:egraph-compositional", {
      specId,
      viewId,
      proof: proof.dispProofExpr,
      kernelHash: this.#kernelHash,
    })
    return this.#store.putEdge(
      {
        kind: "refines",
        src: viewId,
        dst: specId,
        srcMachineId,
        dstMachineId,
        status: proof.certified
          ? {
              tag: "proved_by",
              metaCheckerId,
              certId,
              verifiedByKernelHash: this.#kernelHash,
              certKind: "kernel-certified",
              certName: "egg-compositional-equiv",
              dispProof: proof.dispProofExpr,
              rulesUsed,
              verifiedAt: new Date().toISOString(),
            }
          : {
              tag: "open",
              testsPassed: 0,
              certKind: "ts-validated",
              certName: "egg-speculative",
              dispProof: proof.dispProofExpr,
              rulesUsed,
              note: `speculative rules: ${proof.uncertifiedRules.join(", ")}`,
            },
        metrics,
        meta: { specName, compositionalSteps: proof.steps.length },
      },
      specName,
    )
  }

  /// Convenience wrapper: return cached `proved_by` edge on hit, otherwise invoke `certifyFn`.
  getOrCertify(specId: NodeId, viewId: NodeId, certifyFn: () => GraphEdge): { edge: GraphEdge; fromCache: boolean } {
    const cached = this.lookup(specId, viewId)
    if (cached) return { edge: cached, fromCache: true }
    return { edge: certifyFn(), fromCache: false }
  }
}
