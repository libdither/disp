// Phase F1: Disp-Level Proof-Producing E-Graph (Representation `Equiv` Swaps + Algebraic Laws).
//
// Operates at the Disp / typed-IR level BEFORE lowering to `WTModule`:
//   - Applies verified `Equiv` representation swaps (`DiffList`, `SnocList`, `U64`) and cancels
//     interior `to(from(x)) <=> x` / `from(to(x)) <=> x` boundaries automatically.
//   - Applies algebraic & deforestation laws (`map . map`, `filter . filter`, `rev . rev`,
//     `append` associativity / identities, `len` homomorphisms, `Nat` identities).
//   - Tracks a Nieuwenhuis-Oliveras proof forest across union-find merges so every discovered
//     equivalence `src == dst` emits an exact `ProofStep[]` explanation referencing Disp `Path`/`Equiv`
//     lemmas, which can be checked live in Disp's kernel (`strictKernel: true`).
//   - Exposes the saturated e-graph's e-class/e-node structure so Phase F2's exact DAG MaxSAT
//     extractor can extract shared-subterm optimal DAGs directly from the same e-graph.

import { resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"

// ---- 1. Typed Disp Term AST

export type ReprName = "DiffList" | "SnocList" | "BinNat" | "U64"

export interface DispTerm {
  op: string
  args: DispTerm[]
}

export const T = {
  v: (name: string): DispTerm => ({ op: `var:${name}`, args: [] }),
  c: (name: string): DispTerm => ({ op: `const:${name}`, args: [] }),
  nil: (): DispTerm => ({ op: "nil", args: [] }),
  zero: (): DispTerm => ({ op: "zero", args: [] }),
  succ: (n: DispTerm): DispTerm => ({ op: "succ", args: [n] }),
  cons: (h: DispTerm, tl: DispTerm): DispTerm => ({ op: "cons", args: [h, tl] }),
  map: (xs: DispTerm, f: DispTerm): DispTerm => ({ op: "map", args: [xs, f] }),
  filter: (xs: DispTerm, p: DispTerm): DispTerm => ({ op: "filter", args: [xs, p] }),
  rev: (xs: DispTerm): DispTerm => ({ op: "rev", args: [xs] }),
  append: (xs: DispTerm, ys: DispTerm): DispTerm => ({ op: "append", args: [xs, ys] }),
  len: (xs: DispTerm): DispTerm => ({ op: "len", args: [xs] }),
  add: (a: DispTerm, b: DispTerm): DispTerm => ({ op: "add", args: [a, b] }),
  mul: (a: DispTerm, b: DispTerm): DispTerm => ({ op: "mul", args: [a, b] }),
  dbl: (a: DispTerm): DispTerm => ({ op: "dbl", args: [a] }),
  sub: (a: DispTerm, b: DispTerm): DispTerm => ({ op: "sub", args: [a, b] }),
  comp: (g: DispTerm, f: DispTerm): DispTerm => ({ op: "comp", args: [g, f] }),
  andPred: (p: DispTerm, q: DispTerm): DispTerm => ({ op: "and_pred", args: [p, q] }),
  to: (rep: ReprName, x: DispTerm): DispTerm => ({ op: `to:${rep}`, args: [x] }),
  from: (rep: ReprName, x: DispTerm): DispTerm => ({ op: `from:${rep}`, args: [x] }),
  dlNil: (): DispTerm => ({ op: "dl_nil", args: [] }),
  dlAppend: (a: DispTerm, b: DispTerm): DispTerm => ({ op: "dl_append", args: [a, b] }),
  snocRev: (a: DispTerm): DispTerm => ({ op: "snoc_rev", args: [a] }),
  u64Add: (a: DispTerm, b: DispTerm): DispTerm => ({ op: "u64_add", args: [a, b] }),
  u64Mul: (a: DispTerm, b: DispTerm): DispTerm => ({ op: "u64_mul", args: [a, b] }),
  u64Dbl: (a: DispTerm): DispTerm => ({ op: "u64_dbl", args: [a] }),
  u64Sub: (a: DispTerm, b: DispTerm): DispTerm => ({ op: "u64_sub", args: [a, b] }),
}

export function formatDispTerm(t: DispTerm): string {
  if (t.args.length === 0) return t.op.startsWith("var:") || t.op.startsWith("const:") ? t.op.slice(t.op.indexOf(":") + 1) : t.op
  return `(${t.op} ${t.args.map(formatDispTerm).join(" ")})`
}

export function termEquals(a: DispTerm, b: DispTerm): boolean {
  if (a.op !== b.op || a.args.length !== b.args.length) return false
  for (let i = 0; i < a.args.length; i++) if (!termEquals(a.args[i], b.args[i])) return false
  return true
}

// ---- 2. Pattern Language & Verified Rewrite Rules

export type Pat =
  | { kind: "pvar"; name: string }
  | { kind: "node"; op: string; args: Pat[] }

const pv = (name: string): Pat => ({ kind: "pvar", name })
const pn = (op: string, ...args: Pat[]): Pat => ({ kind: "node", op, args })

export interface DispRewriteRule {
  name: string
  lemma: string
  category: "equiv-cancel" | "equiv-lift" | "deforestation" | "algebraic"
  lhs: Pat
  rhs: Pat
  bidirectional?: boolean
}

export const DISP_EQUIV_AND_LAW_RULES: readonly DispRewriteRule[] = [
  // Representation `Equiv` round-trip cancellation (`to(from(x)) <=> x`, `from(to(x)) <=> x`)
  ...(["DiffList", "SnocList", "BinNat", "U64"] as ReprName[]).flatMap((rep): DispRewriteRule[] => [
    {
      name: `equiv_from_to_${rep}`,
      lemma: `${rep}.left_inv`,
      category: "equiv-cancel",
      lhs: pn(`from:${rep}`, pn(`to:${rep}`, pv("x"))),
      rhs: pv("x"),
    },
    {
      name: `equiv_to_from_${rep}`,
      lemma: `${rep}.right_inv`,
      category: "equiv-cancel",
      lhs: pn(`to:${rep}`, pn(`from:${rep}`, pv("x"))),
      rhs: pv("x"),
    },
  ]),

  // Representation swaps (`Equiv` morphism lifts)
  {
    name: "dl_append_lift",
    lemma: "DiffList.append_equiv",
    category: "equiv-lift",
    lhs: pn("append", pv("xs"), pv("ys")),
    rhs: pn("from:DiffList", pn("dl_append", pn("to:DiffList", pv("xs")), pn("to:DiffList", pv("ys")))),
  },
  {
    name: "dl_nil_lift",
    lemma: "DiffList.nil_equiv",
    category: "equiv-lift",
    lhs: pn("to:DiffList", pn("nil")),
    rhs: pn("dl_nil"),
  },
  {
    name: "dl_append_assoc",
    lemma: "DiffList.assoc",
    category: "equiv-lift",
    lhs: pn("dl_append", pn("dl_append", pv("a"), pv("b")), pv("c")),
    rhs: pn("dl_append", pv("a"), pn("dl_append", pv("b"), pv("c"))),
  },
  {
    name: "snoc_rev_lift",
    lemma: "SnocList.rev_equiv",
    category: "equiv-lift",
    lhs: pn("rev", pv("xs")),
    rhs: pn("from:SnocList", pn("snoc_rev", pn("to:SnocList", pv("xs")))),
  },
  {
    name: "u64_add_lift",
    lemma: "U64.add_equiv",
    category: "equiv-lift",
    lhs: pn("add", pv("a"), pv("b")),
    rhs: pn("from:U64", pn("u64_add", pn("to:U64", pv("a")), pn("to:U64", pv("b")))),
  },
  {
    name: "u64_mul_lift",
    lemma: "U64.mul_equiv",
    category: "equiv-lift",
    lhs: pn("mul", pv("a"), pv("b")),
    rhs: pn("from:U64", pn("u64_mul", pn("to:U64", pv("a")), pn("to:U64", pv("b")))),
  },
  {
    name: "u64_dbl_lift",
    lemma: "U64.dbl_equiv",
    category: "equiv-lift",
    lhs: pn("dbl", pv("a")),
    rhs: pn("from:U64", pn("u64_dbl", pn("to:U64", pv("a")))),
  },
  {
    name: "u64_sub_lift",
    lemma: "U64.sub_equiv",
    category: "equiv-lift",
    lhs: pn("sub", pv("a"), pv("b")),
    rhs: pn("from:U64", pn("u64_sub", pn("to:U64", pv("a")), pn("to:U64", pv("b")))),
  },

  // Deforestation & list fusion laws (`Path` proofs)
  {
    name: "map_map_fuse",
    lemma: "List.map_fusion",
    category: "deforestation",
    lhs: pn("map", pn("map", pv("xs"), pv("f")), pv("g")),
    rhs: pn("map", pv("xs"), pn("comp", pv("g"), pv("f"))),
  },
  {
    name: "filter_filter_fuse",
    lemma: "List.filter_fusion",
    category: "deforestation",
    lhs: pn("filter", pn("filter", pv("xs"), pv("p")), pv("q")),
    rhs: pn("filter", pv("xs"), pn("and_pred", pv("p"), pv("q"))),
  },
  {
    name: "rev_rev_cancel",
    lemma: "List.rev_involutive",
    category: "deforestation",
    lhs: pn("rev", pn("rev", pv("xs"))),
    rhs: pv("xs"),
  },
  {
    name: "append_nil_r",
    lemma: "List.append_nil_r",
    category: "algebraic",
    lhs: pn("append", pv("xs"), pn("nil")),
    rhs: pv("xs"),
  },
  {
    name: "append_nil_l",
    lemma: "List.append_nil_l",
    category: "algebraic",
    lhs: pn("append", pn("nil"), pv("xs")),
    rhs: pv("xs"),
  },
  {
    name: "append_assoc",
    lemma: "List.append_assoc",
    category: "algebraic",
    lhs: pn("append", pn("append", pv("xs"), pv("ys")), pv("zs")),
    rhs: pn("append", pv("xs"), pn("append", pv("ys"), pv("zs"))),
  },
  {
    name: "len_map",
    lemma: "List.len_map",
    category: "deforestation",
    lhs: pn("len", pn("map", pv("xs"), pv("f"))),
    rhs: pn("len", pv("xs")),
  },
  {
    name: "len_rev",
    lemma: "List.len_rev",
    category: "deforestation",
    lhs: pn("len", pn("rev", pv("xs"))),
    rhs: pn("len", pv("xs")),
  },
  {
    name: "len_append",
    lemma: "List.len_append",
    category: "algebraic",
    lhs: pn("len", pn("append", pv("xs"), pv("ys"))),
    rhs: pn("add", pn("len", pv("xs")), pn("len", pv("ys"))),
  },

  // Nat algebraic laws
  {
    name: "add_zero_l",
    lemma: "Nat.add_zero_l",
    category: "algebraic",
    lhs: pn("add", pn("zero"), pv("x")),
    rhs: pv("x"),
  },
  {
    name: "add_zero_r",
    lemma: "Nat.add_zero_r",
    category: "algebraic",
    lhs: pn("add", pv("x"), pn("zero")),
    rhs: pv("x"),
  },
  {
    name: "add_self_dbl",
    lemma: "Nat.add_self_dbl",
    category: "algebraic",
    lhs: pn("add", pv("x"), pv("x")),
    rhs: pn("dbl", pv("x")),
  },
  {
    name: "mul_zero_r",
    lemma: "Nat.mul_zero_r",
    category: "algebraic",
    lhs: pn("mul", pv("x"), pn("zero")),
    rhs: pn("zero"),
  },
  {
    name: "mul_one_r",
    lemma: "Nat.mul_one_r",
    category: "algebraic",
    lhs: pn("mul", pv("x"), pn("succ", pn("zero"))),
    rhs: pv("x"),
  },
  {
    name: "mul_two_dbl",
    lemma: "Nat.mul_two_dbl",
    category: "algebraic",
    lhs: pn("mul", pv("x"), pn("succ", pn("succ", pn("zero")))),
    rhs: pn("dbl", pv("x")),
  },
]

// ---- 3. Proof-Producing E-Graph Engine

export interface ENode {
  op: string
  children: number[]
  /// Pre-merge origin id assigned when this e-node was first created (used for proof-forest lookup).
  originId?: number
}

export interface ProofEdge {
  from: number
  to: number
  ruleName: string
  lemma: string
  forward: boolean
}

export interface ProofStep {
  ruleName: string
  lemma: string
  forward: boolean
  fromClass: number
  toClass: number
}

export interface EGraphSnapshot {
  rootClass: number
  /// Canonical e-class id -> list of canonicalized e-nodes in that e-class.
  classes: Map<number, ENode[]>
}

export type CostFn = (op: string, childCosts: number[]) => number

/// Default cost model: penalizes representation boundaries (`to:*`/`from:*`) so pipelines stay
/// in fast representations once lifted, while rewarding fused loops & O(1)/word operations.
export function defaultDispCost(op: string, childCosts: number[]): number {
  const sum = childCosts.reduce((a, b) => a + b, 0)
  if (op.startsWith("var:") || op.startsWith("const:") || op === "nil" || op === "zero" || op === "dl_nil") return 1
  if (op.startsWith("to:") || op.startsWith("from:")) return 8 + sum
  if (op.startsWith("u64_") || op === "dl_append" || op === "snoc_rev") return 2 + sum
  if (op === "comp" || op === "and_pred" || op === "succ" || op === "cons") return 2 + sum
  if (op === "dbl") return 5 + sum
  if (op === "add" || op === "sub" || op === "len") return 14 + sum
  if (op === "append" || op === "map" || op === "filter") return 22 + sum
  if (op === "rev") return 26 + sum
  if (op === "mul") return 34 + sum
  return 10 + sum
}

export class DispEGraph {
  private parent: number[] = []
  private classes = new Map<number, ENode[]>()
  private hashcons = new Map<string, number>()
  private pending: number[] = []
  // Proof forest: adjacency list of original (pre-merge) node/class ids with justifying rules
  private proofAdj = new Map<number, ProofEdge[]>()
  private ruleApplications = 0

  private nodeKey(op: string, children: number[]): string {
    return children.length === 0 ? op : `${op}(${children.join(",")})`
  }

  find(id: number): number {
    let cur = id
    while (this.parent[cur] !== cur) {
      this.parent[cur] = this.parent[this.parent[cur]]
      cur = this.parent[cur]
    }
    return cur
  }

  private addNode(op: string, rawChildren: number[]): number {
    const children = rawChildren.map(c => this.find(c))
    const key = this.nodeKey(op, children)
    const existing = this.hashcons.get(key)
    if (existing !== undefined) return this.find(existing)
    const id = this.parent.length
    this.parent.push(id)
    const node: ENode = { op, children, originId: id }
    this.classes.set(id, [node])
    this.hashcons.set(key, id)
    return id
  }

  addTerm(t: DispTerm): number {
    const childIds = t.args.map(a => this.addTerm(a))
    return this.addNode(t.op, childIds)
  }

  union(a: number, b: number, ruleName: string, lemma: string): boolean {
    const ra = this.find(a)
    const rb = this.find(b)
    if (ra === rb) return false
    // Record proof edge between the actual pre-merge node ids `a` and `b` (acyclic spanning forest!)
    const adjA = this.proofAdj.get(a) ?? []
    adjA.push({ from: a, to: b, ruleName, lemma, forward: true })
    this.proofAdj.set(a, adjA)
    const adjB = this.proofAdj.get(b) ?? []
    adjB.push({ from: b, to: a, ruleName, lemma, forward: false })
    this.proofAdj.set(b, adjB)

    // Merge smaller class into larger
    const nodesA = this.classes.get(ra) ?? []
    const nodesB = this.classes.get(rb) ?? []
    const [keep, drop] = nodesA.length >= nodesB.length ? [ra, rb] : [rb, ra]
    this.parent[drop] = keep
    const keptNodes = this.classes.get(keep)!
    for (const n of this.classes.get(drop) ?? []) keptNodes.push(n)
    this.classes.delete(drop)
    this.pending.push(keep)
    return true
  }

  rebuild(): void {
    while (this.pending.length > 0) {
      this.pending.length = 0
      // Re-canonicalize hashcons and merge congruent e-nodes
      const newHash = new Map<string, number>()
      const merges: [number, number][] = []
      for (const [cid, nodes] of this.classes) {
        const dedup = new Map<string, ENode>()
        for (const n of nodes) {
          const canonChildren = n.children.map(c => this.find(c))
          const key = this.nodeKey(n.op, canonChildren)
          const cn: ENode = { op: n.op, children: canonChildren, originId: n.originId }
          if (!dedup.has(key)) dedup.set(key, cn)
          const prev = newHash.get(key)
          if (prev !== undefined && this.find(prev) !== this.find(cid)) {
            merges.push([prev, cid])
          } else {
            newHash.set(key, this.find(cid))
          }
        }
        this.classes.set(cid, [...dedup.values()])
      }
      this.hashcons = newHash
      for (const [x, y] of merges) {
        this.union(x, y, "congruence", "Path.cong")
      }
    }
  }

  /// Find all substitutions matching pattern `pat` at e-class `cid`.
  private matchPat(pat: Pat, cid: number, env: Map<string, number>): Map<string, number>[] {
    const canon = this.find(cid)
    if (pat.kind === "pvar") {
      const bound = env.get(pat.name)
      if (bound !== undefined) return this.find(bound) === canon ? [env] : []
      const next = new Map(env)
      next.set(pat.name, canon)
      return [next]
    }
    const nodes = this.classes.get(canon) ?? []
    const out: Map<string, number>[] = []
    for (const n of nodes) {
      if (n.op !== pat.op || n.children.length !== pat.args.length) continue
      let envs: Map<string, number>[] = [env]
      for (let i = 0; i < pat.args.length && envs.length > 0; i++) {
        const nextEnvs: Map<string, number>[] = []
        for (const e of envs) {
          nextEnvs.push(...this.matchPat(pat.args[i], n.children[i], e))
        }
        envs = nextEnvs
      }
      out.push(...envs)
    }
    return out
  }

  private instantiate(pat: Pat, env: Map<string, number>): number {
    if (pat.kind === "pvar") return this.find(env.get(pat.name)!)
    const children = pat.args.map(a => this.instantiate(a, env))
    return this.addNode(pat.op, children)
  }

  saturate(
    rules: readonly DispRewriteRule[] = DISP_EQUIV_AND_LAW_RULES,
    opts: { iterLimit?: number; nodeLimit?: number } = {},
  ): { iterations: number; saturated: boolean; eclasses: number; enodes: number; ruleApplications: number } {
    const iterLimit = opts.iterLimit ?? 12
    const nodeLimit = opts.nodeLimit ?? 1500
    let iterations = 0
    let saturated = false
    for (; iterations < iterLimit; iterations++) {
      const matches: { cid: number; rhs: Pat; env: Map<string, number>; rule: DispRewriteRule }[] = []
      const classIds = [...this.classes.keys()]
      for (const rule of rules) {
        for (const cid of classIds) {
          for (const env of this.matchPat(rule.lhs, cid, new Map())) {
            matches.push({ cid, rhs: rule.rhs, env, rule })
          }
          if (rule.bidirectional) {
            for (const env of this.matchPat(rule.rhs, cid, new Map())) {
              matches.push({ cid, rhs: rule.lhs, env, rule })
            }
          }
        }
      }
      let changed = false
      for (const m of matches) {
        if (this.parent.length >= nodeLimit) break
        const rhsId = this.instantiate(m.rhs, m.env)
        if (this.union(m.cid, rhsId, m.rule.name, m.rule.lemma)) {
          changed = true
          this.ruleApplications++
        }
      }
      this.rebuild()
      if (!changed) {
        saturated = true
        iterations++
        break
      }
      if (this.parent.length >= nodeLimit) {
        iterations++
        break
      }
    }
    let enodes = 0
    for (const ns of this.classes.values()) enodes += ns.length
    return {
      iterations,
      saturated,
      eclasses: this.classes.size,
      enodes,
      ruleApplications: this.ruleApplications,
    }
  }

  /// Greedy tree extraction (fixed-point Bellman-Ford over e-classes).
  extractBest(rootId: number, costFn: CostFn = defaultDispCost): { term: DispTerm; cost: number; bestNodeId: number; extractedOrigins: number[] } {
    const bestCost = new Map<number, number>()
    const bestNode = new Map<number, ENode>()
    let changed = true
    let rounds = 0
    while (changed && rounds < 64) {
      changed = false
      rounds++
      for (const [cid, nodes] of this.classes) {
        for (const n of nodes) {
          let ok = true
          const cCosts: number[] = []
          for (const c of n.children) {
            const cc = bestCost.get(this.find(c))
            if (cc === undefined) { ok = false; break }
            cCosts.push(cc)
          }
          if (!ok) continue
          const cost = costFn(n.op, cCosts)
          const cur = bestCost.get(cid)
          if (cur === undefined || cost < cur) {
            bestCost.set(cid, cost)
            bestNode.set(cid, n)
            changed = true
          }
        }
      }
    }
    const extractedOrigins: number[] = []
    const build = (cid: number, visiting: Set<number>): DispTerm => {
      const r = this.find(cid)
      if (visiting.has(r)) throw new Error(`DispEGraph.extractBest: cycle at e-class ${r}`)
      const n = bestNode.get(r)
      if (!n) throw new Error(`DispEGraph.extractBest: no finite term in e-class ${r}`)
      if (n.originId !== undefined) extractedOrigins.push(n.originId)
      visiting.add(r)
      const args = n.children.map(c => build(c, visiting))
      visiting.delete(r)
      return { op: n.op, args }
    }
    const rootCanon = this.find(rootId)
    const term = build(rootCanon, new Set())
    const bestNodeId = bestNode.get(rootCanon)?.originId ?? rootCanon
    return { term, cost: bestCost.get(rootCanon)!, bestNodeId, extractedOrigins }
  }

  /// Collect proof-forest steps across `rootId -> bestNodeId` AND every rewritten sub-e-class
  /// participating in the extracted term (capturing interior congruence & `Equiv` cancellations).
  explainSubtree(rootId: number, bestNodeId: number, extractedOrigins: readonly number[]): ProofStep[] {
    const steps: ProofStep[] = []
    const seenEdge = new Set<string>()
    const pushStep = (st: ProofStep) => {
      const k = `${Math.min(st.fromClass, st.toClass)}-${Math.max(st.fromClass, st.toClass)}:${st.ruleName}`
      if (seenEdge.has(k)) return
      seenEdge.add(k)
      steps.push(st)
    }
    for (const s of this.explain(rootId, bestNodeId) ?? []) pushStep(s)
    // Walk proof forest component of every extracted sub-node to capture interior rewrites
    // (e.g. `to:U64(from:U64(x)) => x` and child `u64_mul_lift` / `rev_rev_cancel`).
    const visited = new Set<number>()
    const queue = [...extractedOrigins]
    while (queue.length > 0) {
      const u = queue.shift()!
      if (visited.has(u)) continue
      visited.add(u)
      for (const edge of this.proofAdj.get(u) ?? []) {
        pushStep({
          ruleName: edge.ruleName,
          lemma: edge.lemma,
          forward: edge.forward,
          fromClass: edge.from,
          toClass: edge.to,
        })
        if (!visited.has(edge.to)) queue.push(edge.to)
      }
    }
    return steps
  }

  /// Return the proof-forest path justifying `a == b` (empty if `a === b`, null if not equivalent).
  explain(a: number, b: number): ProofStep[] | null {
    if (this.find(a) !== this.find(b)) return null
    if (a === b) return []
    const visited = new Set<number>([a])
    const prev = new Map<number, ProofEdge>()
    const queue: number[] = [a]
    while (queue.length > 0) {
      const cur = queue.shift()!
      if (cur === b) break
      for (const edge of this.proofAdj.get(cur) ?? []) {
        if (!visited.has(edge.to)) {
          visited.add(edge.to)
          prev.set(edge.to, edge)
          queue.push(edge.to)
        }
      }
    }
    if (!visited.has(b)) return []
    const steps: ProofStep[] = []
    let cur = b
    while (cur !== a) {
      const edge = prev.get(cur)!
      steps.push({
        ruleName: edge.ruleName,
        lemma: edge.lemma,
        forward: edge.forward,
        fromClass: edge.from,
        toClass: edge.to,
      })
      cur = edge.from
    }
    steps.reverse()
    return steps
  }

  /// Export snapshot of the saturated e-graph for Phase F2's exact DAG MaxSAT extractor.
  snapshot(rootId: number): EGraphSnapshot {
    const snap = new Map<number, ENode[]>()
    for (const [cid, nodes] of this.classes) {
      snap.set(cid, nodes.map(n => ({ op: n.op, children: n.children.map(c => this.find(c)) })))
    }
    return { rootClass: this.find(rootId), classes: snap }
  }
}

// ---- 4. High-level Optimizer & Kernel Proof Verification

export interface DispOptResult {
  original: DispTerm
  optimized: DispTerm
  costBefore: number
  costAfter: number
  improved: boolean
  proof: ProofStep[]
  rulesUsed: string[]
  lemmasUsed: string[]
  stats: { iterations: number; saturated: boolean; eclasses: number; enodes: number }
  snapshot: EGraphSnapshot
}

export function termTreeCost(t: DispTerm, costFn: CostFn = defaultDispCost): number {
  return costFn(t.op, t.args.map(a => termTreeCost(a, costFn)))
}

/// Optimize a Disp expression using the proof-producing e-graph, returning the optimal term,
/// its cost drop, and the equational proof chain referencing Disp `Path`/`Equiv` lemmas.
export function optimizeDispTerm(
  term: DispTerm,
  opts: {
    rules?: readonly DispRewriteRule[]
    costFn?: CostFn
    iterLimit?: number
    nodeLimit?: number
  } = {},
): DispOptResult {
  const costFn = opts.costFn ?? defaultDispCost
  const eg = new DispEGraph()
  const rootId = eg.addTerm(term)
  const costBefore = termTreeCost(term, costFn)
  const stats = eg.saturate(opts.rules ?? DISP_EQUIV_AND_LAW_RULES, {
    iterLimit: opts.iterLimit,
    nodeLimit: opts.nodeLimit,
  })
  const { term: optimized, cost: costAfter, bestNodeId, extractedOrigins } = eg.extractBest(rootId, costFn)
  const proof = termEquals(term, optimized) ? [] : eg.explainSubtree(rootId, bestNodeId, extractedOrigins)
  const rulesUsed = [...new Set(proof.map(s => s.ruleName).filter(r => r !== "congruence"))]
  const lemmasUsed = [...new Set(proof.map(s => s.lemma).filter(l => l !== "Path.cong"))]
  return {
    original: term,
    optimized,
    costBefore,
    costAfter,
    improved: costAfter < costBefore && !termEquals(term, optimized),
    proof,
    rulesUsed,
    lemmasUsed,
    stats: {
      iterations: stats.iterations,
      saturated: stats.saturated,
      eclasses: stats.eclasses,
      enodes: stats.enodes,
    },
    snapshot: eg.snapshot(rootId),
  }
}

/// Render a `DispTerm` into executable Disp source (using `lib/nat.disp` + `lib/list.disp` + identity
/// representation adapters for kernel-level semantic equivalence checking).
export function dispTermToSource(t: DispTerm): string {
  if (t.op.startsWith("var:") || t.op.startsWith("const:")) return t.op.slice(t.op.indexOf(":") + 1)
  const a = t.args.map(dispTermToSource)
  switch (t.op) {
    case "nil": return "[]"
    case "zero": return "zero"
    case "succ": return `succ(${a[0]})`
    case "cons": return `cons(${a[0]}, ${a[1]})`
    case "map": return `map(${a[0]}, ${a[1]})`
    case "filter": return `filter(${a[0]}, ${a[1]})`
    case "rev": return `reverse(${a[0]})`
    case "append": return `append(${a[0]}, ${a[1]})`
    case "len": return `length(${a[0]})`
    case "add": return `Nat.add(${a[0]}, ${a[1]})`
    case "mul": return `Nat.mul(${a[0]}, ${a[1]})`
    case "dbl": return `Nat.dbl(${a[0]})`
    case "sub": return `Nat.saturating_sub(${a[0]}, ${a[1]})`
    case "comp": return `{__x} => ${a[0]}(${a[1]}(__x))`
    case "and_pred": return `{__x} => ${a[0]}(__x) && ${a[1]}(__x)`
    case "to:DiffList": return `{__tl} => append(${a[0]}, __tl)`
    case "from:DiffList": return `(${a[0]})([])`
    case "dl_nil": return `{__tl} => __tl`
    case "dl_append": return `{__tl} => (${a[0]})((${a[1]})(__tl))`
    case "to:SnocList":
    case "from:SnocList":
    case "to:U64":
    case "from:U64":
    case "to:BinNat":
    case "from:BinNat":
      return a[0]
    case "snoc_rev": return `reverse(${a[0]})`
    case "u64_add": return `Nat.add(${a[0]}, ${a[1]})`
    case "u64_mul": return `Nat.mul(${a[0]}, ${a[1]})`
    case "u64_dbl": return `Nat.dbl(${a[0]})`
    case "u64_sub": return `Nat.saturating_sub(${a[0]}, ${a[1]})`
    case "true": return "true"
    case "false": return "false"
    case "not": return `not(${a[0]})`
    default:
      return a.length === 0 ? t.op : `${t.op}(${a.join(", ")})`
  }
}

/// Verify a Disp e-graph optimization `src == dst` directly in Disp's kernel (`strictKernel: true`)
/// over universally quantified typed inputs (e.g. `xs : List(Tree)` or `n : Nat`), using structural
/// induction when needed. Returns `{ ok, reason }`.
export function verifyDispEquivInKernel(
  session: WasmEvalSession,
  src: DispTerm,
  dst: DispTerm,
  binders: readonly { name: string; type: "Nat" | "List(Tree)" | "Tree" | "Tree -> Tree" | "Tree -> Bool" }[],
  opts: { inductOn?: string; fuel?: number } = {},
): { ok: boolean; reason: string } {
  const srcCode = dispTermToSource(src)
  const dstCode = dispTermToSource(dst)
  const piPrefix = binders.map(b => `{${b.name} : ${b.type}} -> `).join("")
  const argNames = binders.map(b => b.name)

  let proofExpr: string
  if (opts.inductOn) {
    const indBinder = binders.find(b => b.name === opts.inductOn)
    if (indBinder?.type === "Nat") {
      const recArgs = argNames.map(n => (n === opts.inductOn ? `nat_pred(${n})` : n)).join(", ")
      proofExpr = `fix({__pf, ${argNames.join(", ")}} => if (is_zero(${opts.inductOn})) { t } else { __pf(${recArgs}) })`
    } else if (indBinder?.type === "List(Tree)") {
      const recArgs = argNames.map(n => (n === opts.inductOn ? `${n}.tail` : n)).join(", ")
      proofExpr = `fix({__pf, ${argNames.join(", ")}} => if (${opts.inductOn}.is_nil) { t } else { __pf(${recArgs}) })`
    } else {
      proofExpr = `{${argNames.map(n => `_${n}`).join(", ")}} => t`
    }
  } else {
    proofExpr = `{${argNames.map(n => `_${n}`).join(", ")}} => t`
  }

  const prog = [
    `open use "lib/kernel/prelude.disp"`,
    `open use raw "lib/prelude.disp"`,
    `open use raw "lib/nat.disp"`,
    `open use raw "lib/list.disp"`,
    `let _res := why_at(6, ${opts.fuel ?? 250000}, ${piPrefix}Eq(${srcCode}, ${dstCode}), ${proofExpr})`,
    `_ok := _res == YES`,
  ].join("\n") + "\n"

  const decls = parseProgram(prog, resolve("_disp_egraph_cert.disp"), {
    session: session as unknown as Session<Tree>,
  })
  const okDef = decls.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_ok")
  const ok = okDef !== undefined && (okDef.tree as unknown as number) === session.leaf()
  return { ok, reason: ok ? "YES" : "kernel-rejected" }
}

export type DispBinderType = "Nat" | "List(Tree)" | "Tree" | "Tree -> Tree" | "Tree -> Bool"

/// Infer universal variable binders `(name, type)` and primary induction target from a `DispTerm` pair.
export function inferDispTermBinders(
  src: DispTerm,
  dst: DispTerm,
): { binders: { name: string; type: DispBinderType }[]; inductCandidates: string[] } {
  const types = new Map<string, DispBinderType>()
  const order: string[] = []
  const priority: Record<DispBinderType, number> = {
    Tree: 0,
    Nat: 1,
    "List(Tree)": 2,
    "Tree -> Tree": 3,
    "Tree -> Bool": 3,
  }
  const setTy = (name: string, ty: DispBinderType) => {
    if (!types.has(name)) order.push(name)
    const cur = types.get(name)
    if (!cur || priority[ty] > priority[cur]) types.set(name, ty)
  }
  const visit = (t: DispTerm, expected: DispBinderType) => {
    if (t.op.startsWith("var:") || t.op.startsWith("const:")) {
      const nm = t.op.slice(t.op.indexOf(":") + 1)
      setTy(nm, expected)
      return
    }
    switch (t.op) {
      case "map":
        visit(t.args[0], "List(Tree)")
        visit(t.args[1], "Tree -> Tree")
        return
      case "filter":
        visit(t.args[0], "List(Tree)")
        visit(t.args[1], "Tree -> Bool")
        return
      case "rev":
      case "len":
      case "to:DiffList":
      case "to:SnocList":
        visit(t.args[0], "List(Tree)")
        return
      case "append":
        visit(t.args[0], "List(Tree)")
        visit(t.args[1], "List(Tree)")
        return
      case "cons":
        visit(t.args[0], "Tree")
        visit(t.args[1], "List(Tree)")
        return
      case "add":
      case "mul":
      case "sub":
      case "u64_add":
      case "u64_mul":
      case "u64_sub":
        visit(t.args[0], "Nat")
        visit(t.args[1], "Nat")
        return
      case "succ":
      case "dbl":
      case "u64_dbl":
      case "to:U64":
      case "to:BinNat":
        visit(t.args[0], "Nat")
        return
      case "comp":
        visit(t.args[0], "Tree -> Tree")
        visit(t.args[1], "Tree -> Tree")
        return
      case "and_pred":
        visit(t.args[0], "Tree -> Bool")
        visit(t.args[1], "Tree -> Bool")
        return
      default:
        for (const a of t.args) visit(a, "Tree")
    }
  }
  visit(src, "Tree")
  visit(dst, "Tree")
  const binders = order.map(name => ({ name, type: types.get(name)! }))
  const inductCandidates = binders
    .filter(b => b.type === "List(Tree)" || b.type === "Nat")
    .map(b => b.name)
  return { binders, inductCandidates }
}

/// Live kernel-check an e-graph rewrite `src == dst` in Disp's `strictKernel: true` session,
/// automatically trying direct `why_at` and structural induction on each `List(Tree)` / `Nat` binder.
export function verifyEgraphRewriteInKernel(
  session: WasmEvalSession,
  src: DispTerm,
  dst: DispTerm,
  opts: { fuel?: number } = {},
): { ok: boolean; inductOn?: string; reason: string } {
  const { binders, inductCandidates } = inferDispTermBinders(src, dst)
  if (binders.length === 0) {
    const r = verifyDispEquivInKernel(session, src, dst, [], { fuel: opts.fuel })
    return { ok: r.ok, reason: r.reason }
  }
  // Try primary induction variable first (covers `map . map`, `len(map)`, `append_assoc`, `add(x, 0)`, etc.), then direct.
  for (const cand of inductCandidates) {
    const r = verifyDispEquivInKernel(session, src, dst, binders, { inductOn: cand, fuel: opts.fuel })
    if (r.ok) return { ok: true, inductOn: cand, reason: "YES" }
  }
  const direct = verifyDispEquivInKernel(session, src, dst, binders, { fuel: opts.fuel })
  return { ok: direct.ok, reason: direct.reason }
}
