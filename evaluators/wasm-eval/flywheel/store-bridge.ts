/// Unified `GraphStore` bridge for flywheel rules and learned libraries (`store-bridge.ts`).
///
/// Replaces ad-hoc `rules.json` / `library.json` persistence silos with content-addressed
/// `RuleNode` and `LibraryEntryNode` entries inside `GraphStore`, so the Gödel–Löb auditor
/// (`auditGraph`) governs distilled rewrite rules alongside compiled `ViewCodeNode`s.

import type { WasmEgraphRule } from "../../../src/eval/wasm-eval.js"
import { computeNodeId, type GraphStore } from "../../../src/graph/store.js"
import type { LibraryEntryNode, RuleNode } from "../../../src/graph/types.js"
import type { RuleEntry } from "./archive.js"
import type { Fragment, Library, Skeleton } from "./library.js"

/// Persist distilled/curated rewrite rules into `GraphStore` as content-addressed `RuleNode`s.
/// Preserves trust separation (`certified: true` vs speculative `certified: false`).
export function syncRulesToGraph(
  store: GraphStore,
  rules: readonly (RuleEntry | Omit<RuleNode, "kind" | "id">)[],
  kernelHash?: string,
): RuleNode[] {
  const saved: RuleNode[] = []
  for (const r of rules) {
    const domain = (r.domain ?? "u64") as RuleNode["domain"]
    const id = computeNodeId("rewrite_rule", {
      name: r.name,
      lhs: r.lhs,
      rhs: r.rhs,
      domain,
    })
    const existing = store.getNode<RuleNode>(id)
    // Never downgrade an already-certified rule back to speculative.
    const certified = Boolean(r.certified || existing?.certified)
    const node: RuleNode = {
      kind: "rewrite_rule",
      id,
      name: r.name,
      lhs: r.lhs,
      rhs: r.rhs,
      domain,
      certified,
      doc: r.doc ?? existing?.doc,
      origin: "origin" in r ? r.origin : existing?.origin,
      testedInputs: "testedInputs" in r ? r.testedInputs : existing?.testedInputs,
      proofWitness: "proofWitness" in r ? (r.proofWitness ?? existing?.proofWitness) : existing?.proofWitness,
      verifiedByKernelHash: certified ? (kernelHash ?? existing?.verifiedByKernelHash) : existing?.verifiedByKernelHash,
      addedAt: ("addedAt" in r ? r.addedAt : undefined) ?? existing?.addedAt ?? new Date().toISOString(),
    }
    store.putNode(node)
    store.setName(`rule:${r.name}`, id)
    saved.push(node)
  }
  return saved
}

/// Load rewrite rules from `GraphStore` formatted for Rust `wasmEgraphOptimize`'s `extraRules`.
export function loadRulesFromGraph(
  store: GraphStore,
  opts: { certifiedOnly?: boolean; domain?: RuleNode["domain"] } = {},
): WasmEgraphRule[] {
  const out: WasmEgraphRule[] = []
  for (const n of store.allNodes("rewrite_rule")) {
    if (n.kind !== "rewrite_rule") continue
    if (opts.certifiedOnly && !n.certified) continue
    if (opts.domain && n.domain !== opts.domain) continue
    out.push({
      name: n.name,
      lhs: n.lhs,
      rhs: n.rhs,
      certified: n.certified,
    })
  }
  return out
}

/// Promote a rule in `GraphStore` from speculative (`certified: false`) to `certified: true`
/// once a formal proof witness / kernel check succeeds.
export function certifyRuleInGraph(
  store: GraphStore,
  ruleId: string,
  proofWitness: string,
  kernelHash: string,
): RuleNode | null {
  const existing = store.getNode<RuleNode>(ruleId)
  if (!existing || existing.kind !== "rewrite_rule") return null
  const updated: RuleNode = {
    ...existing,
    certified: true,
    proofWitness,
    verifiedByKernelHash: kernelHash,
  }
  return store.putNode(updated)
}

/// Persist a compressed flywheel `Library` (skeletons + anti-unified fragments) into `GraphStore`.
export function syncLibraryToGraph(store: GraphStore, lib: Library): LibraryEntryNode[] {
  const saved: LibraryEntryNode[] = []
  for (const sk of lib.skeletons) {
    const id = computeNodeId("library_entry:skeleton", { id: sk.id, body: sk.body, isTree: sk.isTree })
    const node: LibraryEntryNode = {
      kind: "library_entry",
      id,
      entryKind: "skeleton",
      name: sk.id,
      payload: sk,
      uses: sk.uses,
      isTree: sk.isTree,
    }
    store.putNode(node)
    store.setName(`lib:skeleton:${sk.id}`, id)
    saved.push(node)
  }
  for (const fr of lib.fragments) {
    const id = computeNodeId("library_entry:fragment", { id: fr.id, expr: fr.expr, role: fr.role })
    const node: LibraryEntryNode = {
      kind: "library_entry",
      id,
      entryKind: "fragment",
      name: fr.id,
      payload: fr,
      uses: fr.uses,
      isTree: fr.role !== undefined,
    }
    store.putNode(node)
    store.setName(`lib:fragment:${fr.id}`, id)
    saved.push(node)
  }
  return saved
}

/// Reconstruct skeletons and fragments stored inside `GraphStore`.
export function loadLibraryFromGraph(store: GraphStore): { skeletons: Skeleton[]; fragments: Fragment[] } {
  const skeletons: Skeleton[] = []
  const fragments: Fragment[] = []
  for (const n of store.allNodes("library_entry")) {
    if (n.kind !== "library_entry") continue
    if (n.entryKind === "skeleton") skeletons.push(n.payload as Skeleton)
    else fragments.push(n.payload as Fragment)
  }
  return { skeletons, fragments }
}
