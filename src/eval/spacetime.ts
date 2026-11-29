// Spacetime Wiring Calculus evaluator backend (`--evaluator=spacetime`).
//
// Runs disp tree-calculus programs on the memo-free, spatially-priced Spacetime
// Wiring machine (research/spacetime-wiring/tree-bridge.ts):
// - Non-canonical handles (no hash-consing, no cross-candidate memoization), so
//   every reported cost is a pure, attributable function of the program and input.
// - Explicit physical accounting: copies (DUP), drops (Landauer + switching heat),
//   spatial wire hops (H-tree bit-meters), peak spatial area, critical-path depth,
//   and calibrated energy/heat in femtojoules.

import type { Session, EvalBackend, SessionOpts, Budget, Classification, EvalStats } from "./types.js"
import { SpacetimeTreeMachine, type SpNode } from "../../research/spacetime-wiring/tree-bridge.js"

const DEFAULT_BUDGET = 20_000_000

class SpacetimeSession implements Session<SpNode> {
  readonly canonicalHandles = false
  #vm: SpacetimeTreeMachine
  #budget: number

  constructor(opts?: SessionOpts) {
    this.#vm = new SpacetimeTreeMachine()
    this.#budget = opts?.defaultBudget ?? DEFAULT_BUDGET
  }

  leaf(): SpNode { return this.#vm.leaf() }
  stem(child: SpNode): SpNode { return this.#vm.stem(child) }
  fork(left: SpNode, right: SpNode): SpNode { return this.#vm.fork(left, right) }

  apply(f: SpNode, x: SpNode, budget?: Budget): SpNode {
    const b = budget ?? { remaining: this.#budget, limit: this.#budget }
    return this.#vm.apply(f, x, b)
  }

  loadTernary(s: string): SpNode { return this.#vm.loadTernary(s) }
  dumpTernary(h: SpNode, _budget?: Budget): string { return this.#vm.dumpTernary(h) }
  equal(a: SpNode, b: SpNode, _budget?: Budget): boolean { return this.#vm.equal(a, b) }

  classify(h: SpNode, _budget?: Budget): Classification<SpNode> {
    if (h.tag === "L") return { tag: "leaf" }
    if (h.tag === "S") return { tag: "stem", child: h.child! }
    return { tag: "fork", left: h.left!, right: h.right! }
  }

  stats(): EvalStats {
    const m = this.#vm.metrics
    return {
      steps: m.steps,
      interactions: m.interactions,
      leaf: m.leafRules,
      stem: m.stemRules,
      K: m.kRules,
      S: m.sRules,
      triage: m.triageRules,
      uniqueNodes: m.peakNodes,
      copies: m.copies,
      drops: m.drops,
      wireHops: m.wireHops,
      peakNodes: m.peakNodes,
      maxDepth: m.maxDepth,
      logicFJ: Math.round(m.logicFJ * 100) / 100,
      wireFJ: Math.round(m.wireFJ * 100) / 100,
      heatFJ: Math.round(m.heatFJ * 100) / 100,
    }
  }

  dispose(): void {
    this.#vm = new SpacetimeTreeMachine()
  }
}

export const spacetimeBackend: EvalBackend<SpNode> = {
  name: "spacetime",
  natives(): ReadonlyMap<string, readonly string[]> { return new Map() },
  createSession(opts?: SessionOpts): SpacetimeSession {
    return new SpacetimeSession(opts)
  },
}
