/// Memo-free, spatially-priced Tree Calculus evaluator built directly on the Spacetime
/// Wiring Calculus cost model (no hidden hash-consing, explicit copy/drop/wire-hop accounting).
/// Powers both `--evaluator=spacetime` (Session ABI) and the interactive Disp Tree tab.

import type { DispTree } from './calculus.js'
import { T_F, T_L, T_S, ternaryToTree, treeToTernary } from './calculus.js'
import type { PhysicsParams } from './physics.js'
import { DEFAULT_PHYSICS, gateSwitchFJ, landauerFJ, wireHopFJ } from './physics.js'

export interface SpNode {
  readonly tag: 'L' | 'S' | 'F'
  readonly id: number
  readonly size: number       // total subtree nodes (for exact copy/drop & spatial radius pricing)
  readonly height: number     // tree depth (for H-tree wire-hop estimate)
  readonly child?: SpNode
  readonly left?: SpNode
  readonly right?: SpNode
}

export interface TreeStepEvent {
  readonly step: number
  readonly rule: 'L-stem' | 'S-fork' | 'K-drop' | 'S-split' | 'T-leaf' | 'T-stem' | 'T-fork'
  readonly copies: number
  readonly drops: number
  readonly hops: number
  readonly depth: number
  readonly liveNodes: number
}

export interface TreeEvalMetrics {
  steps: number
  interactions: number
  leafRules: number
  stemRules: number
  kRules: number
  sRules: number
  triageRules: number
  copies: number
  drops: number
  wireHops: number
  peakNodes: number
  maxDepth: number
  logicFJ: number
  wireFJ: number
  heatFJ: number
}

export class SpacetimeBudgetExhausted extends Error {
  constructor(limit?: number) {
    super(limit !== undefined ? `Evaluation budget exhausted (spacetime, limit=${limit})` : 'Evaluation budget exhausted (spacetime)')
  }
}

/// Honest, non-canonical spatial tree reducer with ZERO cross-occurrence memoization.
export class SpacetimeTreeMachine {
  private nextId = 1
  private liveNodes = 0
  readonly phys: PhysicsParams
  readonly metrics: TreeEvalMetrics = {
    steps: 0,
    interactions: 0,
    leafRules: 0,
    stemRules: 0,
    kRules: 0,
    sRules: 0,
    triageRules: 0,
    copies: 0,
    drops: 0,
    wireHops: 0,
    peakNodes: 0,
    maxDepth: 0,
    logicFJ: 0,
    wireFJ: 0,
    heatFJ: 0
  }
  readonly trace: TreeStepEvent[] = []
  recordTrace: boolean

  constructor(phys: PhysicsParams = DEFAULT_PHYSICS, recordTrace = false) {
    this.phys = { ...phys }
    this.recordTrace = recordTrace
  }

  private bumpLive(delta: number): void {
    this.liveNodes = Math.max(0, this.liveNodes + delta)
    if (this.liveNodes > this.metrics.peakNodes) this.metrics.peakNodes = this.liveNodes
  }

  leaf(): SpNode {
    this.bumpLive(1)
    return { tag: 'L', id: this.nextId++, size: 1, height: 0 }
  }

  stem(child: SpNode): SpNode {
    this.bumpLive(1)
    return { tag: 'S', id: this.nextId++, size: 1 + child.size, height: 1 + child.height, child }
  }

  fork(left: SpNode, right: SpNode): SpNode {
    this.bumpLive(1)
    return {
      tag: 'F',
      id: this.nextId++,
      size: 1 + left.size + right.size,
      height: 1 + Math.max(left.height, right.height),
      left,
      right
    }
  }

  /// Explicit physical duplication: copies `n` into fresh distinct nodes and bills every node & hop.
  private cloneExplicit(root: SpNode): SpNode {
    // Iterative copy to survive deep trees without call-stack overflow
    type Work = { tag: 'visit'; node: SpNode } | { tag: 'buildS' } | { tag: 'buildF' }
    const work: Work[] = [{ tag: 'visit', node: root }]
    const out: SpNode[] = []
    let copied = 0
    while (work.length) {
      const w = work.pop()!
      if (w.tag === 'visit') {
        copied++
        const n = w.node
        if (n.tag === 'L') {
          out.push(this.leaf())
        } else if (n.tag === 'S') {
          work.push({ tag: 'buildS' }, { tag: 'visit', node: n.child! })
        } else {
          work.push({ tag: 'buildF' }, { tag: 'visit', node: n.right! }, { tag: 'visit', node: n.left! })
        }
      } else if (w.tag === 'buildS') {
        out.push(this.stem(out.pop()!))
      } else {
        const r = out.pop()!, l = out.pop()!
        out.push(this.fork(l, r))
      }
    }
    const hops = Math.max(1, Math.ceil(Math.sqrt(copied)))
    const sw = gateSwitchFJ(this.phys.vdd)
    const wh = wireHopFJ(this.phys.vdd)
    this.metrics.copies += copied
    this.metrics.wireHops += hops
    this.metrics.logicFJ += copied * sw
    this.metrics.wireFJ += hops * wh
    return out[0]
  }

  /// Explicit erasure (`drop`): releases a subtree's cells and bills Landauer + switching heat.
  private dropExplicit(n: SpNode): number {
    const dropped = n.size
    this.bumpLive(-dropped)
    const sw = gateSwitchFJ(this.phys.vdd)
    const heat = dropped * (0.5 * sw + landauerFJ(this.phys.temperatureK))
    this.metrics.drops += dropped
    this.metrics.heatFJ += heat
    return dropped
  }

  /// H-tree spatial distance estimate (√area) for moving signal between interacting trees.
  private hopCost(a: SpNode, b: SpNode): number {
    return Math.max(1, Math.ceil(Math.sqrt(Math.min(10_000, a.size + b.size))))
  }

  /// Exact iterative tree-calculus application (matches src/eval/naive.ts & eager.ts bit-for-bit).
  apply(fInit: SpNode, xInit: SpNode, budget?: { remaining: number; limit?: number }): SpNode {
    type Frame =
      | { kind: 'ApplyTo'; arg: SpNode; depth: number }
      | { kind: 'ApplyResultTo'; func: SpNode; depth: number }
      | { kind: 'SAfterCx'; b: SpNode; origX: SpNode; depth: number }

    let curF = fInit
    let curX = xInit
    let curDepth = 1
    const stack: Frame[] = []

    const sw = gateSwitchFJ(this.phys.vdd)
    const wh = wireHopFJ(this.phys.vdd)

    const record = (rule: TreeStepEvent['rule'], copies: number, drops: number, hops: number): void => {
      this.metrics.steps++
      this.metrics.interactions++
      if (rule === 'L-stem') this.metrics.leafRules++
      else if (rule === 'S-fork') this.metrics.stemRules++
      else if (rule === 'K-drop') this.metrics.kRules++
      else if (rule === 'S-split') this.metrics.sRules++
      else this.metrics.triageRules++
      this.metrics.wireHops += hops
      this.metrics.logicFJ += 2 * sw
      this.metrics.wireFJ += hops * wh
      if (curDepth > this.metrics.maxDepth) this.metrics.maxDepth = curDepth
      if (this.recordTrace && this.trace.length < 400) {
        this.trace.push({
          step: this.metrics.steps,
          rule,
          copies,
          drops,
          hops,
          depth: curDepth,
          liveNodes: this.liveNodes
        })
      }
    }

    const deliver = (result: SpNode): SpNode | null => {
      while (stack.length) {
        const fr = stack.pop()!
        if (fr.kind === 'ApplyTo') {
          curF = result; curX = fr.arg; curDepth = fr.depth + 1; return null
        }
        if (fr.kind === 'ApplyResultTo') {
          curF = fr.func; curX = result; curDepth = fr.depth + 1; return null
        }
        // SAfterCx: result = x(z); now evaluate b(origX) and feed into result
        stack.push({ kind: 'ApplyResultTo', func: result, depth: fr.depth + 1 })
        curF = fr.b; curX = fr.origX; curDepth = fr.depth + 1; return null
      }
      return result
    }

    for (;;) {
      if (budget && --budget.remaining < 0) throw new SpacetimeBudgetExhausted(budget.limit)
      const hops = this.hopCost(curF, curX)

      // 1. apply(△, z) = △z
      if (curF.tag === 'L') {
        record('L-stem', 0, 0, hops)
        const done = deliver(this.stem(curX))
        if (done !== null) return done
        continue
      }

      // 2. apply(△a, z) = △ a z
      if (curF.tag === 'S') {
        record('S-fork', 0, 0, hops)
        const done = deliver(this.fork(curF.child!, curX))
        if (done !== null) return done
        continue
      }

      // curF is Fork(a, b)
      const a = curF.left!
      const b = curF.right!

      // 3. K: apply(△ △ b, z) = b  (explicitly drops z!)
      if (a.tag === 'L') {
        const d = this.dropExplicit(curX)
        record('K-drop', 0, d, hops)
        const done = deliver(b)
        if (done !== null) return done
        continue
      }

      // 4. S: apply(△ (△ c) b, z) = (c z)(b z)  (explicitly clones z — NO free sharing!)
      if (a.tag === 'S') {
        const c = a.child!
        const zCopy = this.cloneExplicit(curX)
        record('S-split', curX.size, 0, hops)
        stack.push({ kind: 'SAfterCx', b, origX: zCopy, depth: curDepth })
        curF = c
        curDepth++
        continue
      }

      // 5-7. Triage: curF = △ (△ w x) b, dispatch on curX, drop the two untaken arms!
      const w = a.left!
      const x = a.right!

      if (curX.tag === 'L') {
        const d = this.dropExplicit(x) + this.dropExplicit(b)
        record('T-leaf', 0, d, hops)
        const done = deliver(w)
        if (done !== null) return done
        continue
      }

      if (curX.tag === 'S') {
        const d = this.dropExplicit(w) + this.dropExplicit(b)
        record('T-stem', 0, d, hops)
        curF = x
        curX = curX.child!
        curDepth++
        continue
      }

      // curX is Fork(u, v): apply(apply(b, u), v), dropping w and x
      const d = this.dropExplicit(w) + this.dropExplicit(x)
      record('T-fork', 0, d, hops)
      stack.push({ kind: 'ApplyTo', arg: curX.right!, depth: curDepth })
      curF = b
      curX = curX.left!
      curDepth++
    }
  }

  equal(a: SpNode, b: SpNode): boolean {
    if (a === b) return true
    const stack: [SpNode, SpNode][] = [[a, b]]
    while (stack.length) {
      const [x, y] = stack.pop()!
      if (x === y) continue
      if (x.tag !== y.tag || x.size !== y.size) return false
      if (x.tag === 'S') stack.push([x.child!, y.child!])
      else if (x.tag === 'F') stack.push([x.left!, y.left!], [x.right!, y.right!])
    }
    return true
  }

  loadTernary(s: string): SpNode {
    // Iterative parser for deep ternary strings
    const frames: ({ tag: 'S' } | { tag: 'F'; left?: SpNode })[] = []
    let result: SpNode | null = null
    const push = (node: SpNode): void => {
      let cur = node
      while (frames.length) {
        const top = frames[frames.length - 1]
        if (top.tag === 'S') { frames.pop(); cur = this.stem(cur) }
        else if (top.left === undefined) { top.left = cur; return }
        else { frames.pop(); cur = this.fork(top.left, cur) }
      }
      result = cur
    }
    for (let i = 0; i < s.length; i++) {
      const ch = s[i]
      if (ch === '0') push(this.leaf())
      else if (ch === '1') frames.push({ tag: 'S' })
      else if (ch === '2') frames.push({ tag: 'F' })
      else throw new Error(`spacetime loadTernary: unexpected char '${ch}' at ${i}`)
    }
    if (!result || frames.length) throw new Error('spacetime loadTernary: incomplete ternary string')
    return result
  }

  dumpTernary(root: SpNode): string {
    const out: string[] = []
    const stack: SpNode[] = [root]
    while (stack.length) {
      const n = stack.pop()!
      if (n.tag === 'L') out.push('0')
      else if (n.tag === 'S') { out.push('1'); stack.push(n.child!) }
      else { out.push('2'); stack.push(n.right!, n.left!) }
    }
    return out.join('')
  }

  toDispTree(root: SpNode): DispTree {
    return ternaryToTree(this.dumpTernary(root))
  }

  fromDispTree(t: DispTree): SpNode {
    return this.loadTernary(treeToTernary(t))
  }
}

// ── Curated pure Tree-Calculus terms for the interactive player ──

export interface DispTreeExample {
  readonly id: string
  readonly name: string
  readonly description: string
  readonly terms: string[]   // folded left-to-right: ((t0 t1) t2)...
  readonly decodeAs: 'nat-unary' | 'bool' | 'ternary'
}

// Standard tree-calculus combinators in prefix ternary (0=L, 1=S, 2=F):
// K = F L = 20... applied to y: F L y = 20<y>
// I = F (S (F L L)) (F L L) = 21200200? Wait: check exact I!
// apply(F (S K) K, z) = apply(apply(K, z), apply(K, z))? No, K = S L (10) applied to x gives F L x!
// Wait: apply(S L, y) = F L y, and apply(F L y, z) = y.
// So K = 10 (= △△). Wait: let's verify!
// apply(△, △) = △△ (10). apply(△△, y) = △△y (20<y>). apply(△△y, z) = y!
// And I = F (S (S L)) (S L)? Check:
// apply(F (S (S L)) (S L), z) = apply(apply(S L, z), apply(S L, z)) = apply(F L z, F L z) = z!
// YES! S L = "10", so I = F (S "10") "10" = "211010" (or "21100": apply(F (S (S L)) L, z) = apply(F L z, S z) = z!).
// Check "21100": a = S (S L) = 110, b = L = 0.
// apply(21100, z) = apply(apply(S L, z), apply(L, z)) = apply(F L z, S z) = z! EXACTLY matches test/eval-ic-net.test.ts line 51!

const TC_I = '21100'            // identity: I z = z
const TC_K = '10'               // K y z = y
// True = 10 (K), False = 2021100 (K I) -> Wait: let's check K I x y = I y = y!
const TC_TRUE = '10'            // K: chooses first arg
const TC_FALSE = '20' + TC_I    // K I: chooses second arg
// Unary nat: 0 = L ("0"), n+1 = S n ("1...0")
const unary = (n: number): string => '1'.repeat(n) + '0'
// NOT on bool (True=10, False=2021100): not b = b False True -> wait: triage on unary/bool!
// Triage on L/S/F: F (F w x) y z:
//   isZero: F (F True (K False)) (K (K False))
const TC_IS_ZERO = `22${TC_TRUE}20${TC_FALSE}2020${TC_FALSE}`
// Pred on unary nat: F (F 0 I) (K (K 0))
const TC_PRED = `220${TC_I}20200`
// Succ on unary nat: L (0) -> apply(L, n) = S n!
const TC_SUCC = '0'
// Mirror top-level fork: F (F 0 (S I? no: on stem S u -> S u, on fork F u v -> F v u))
// flipFork = F (F 0 0) (swap): swap u v = F v u = C F u v
// Simpler: C = λf x y. f y x; let's build small exact terms verified by check.mts!
// Swap pair (F u v -> F v u): apply(F (F 0 0) (S (K (S (K F) I))?)) — actually let's construct
// swap via bracket-free small combinator:
// Given fork F u v, triage calls (y u) v. We want y u v = F v u = apply(apply(L, v), u).
// Wait: y u = S (K (S I (K u))) (K L)? Let's check:
// apply(F (S (F L u)) L, v) = apply(apply(F L u, v), apply(L, v)) = apply(u, S v) — no we want apply(S v, u).
// apply(F (S L) (F L u), v) = apply(apply(L, v), apply(F L u, v)) = apply(S v, u) = F v u!!
// CHECK THAT! Let g(u) = F (S L) (F L u) = "21020<u>".
// apply(g(u), v) = apply(apply(L, v), apply(F L u, v)) = apply(S v, u) = F v u!
// Now abstract u from F (S L) (F L u) = apply(apply(L, S L), apply(S L, u)):
// That's B (F (S L)) (S L) = F (S (F L (S (S L)))) (S L)? Wait:
// Let y = F (S (F L (S (S L)))) (S L)? Let's check apply(y, u):
//   a = S (F L (S (S L))), b = S L
//   apply(y, u) = apply(apply(F L (S (S L)), u), apply(S L, u))
//               = apply(S (S L), F L u)
//               = F (S L) (F L u) = g(u)!!
// YES!! Verify:
//   S (S L) = "110"
//   F L (S (S L)) = "20110"
//   S (F L (S (S L))) = "120110"
//   y = F (S (F L (S (S L)))) (S L) = "212011010"
//   apply(apply(y, u), v) = apply(F (S L) (F L u), v) = apply(S v, u) = F v u!
const TC_SWAP_PAIR = '2200212011010' // L -> L, S u -> S u, F u v -> F v u!

// Double unary nat using recursion (Y/Z combinator in tree calculus):
// Wait: build self-application ω = S I I = F (S I) I = "21" + TC_I + TC_I.
// Better: compose twice(f)(x) = f (f x):
//   twice f = S (K f) f = F (S (F L f)) f
//   twice = λf. F (S (F L f)) f = F (S (B F (B S K))) I
// Let's build add2(n) = succ(succ(n)) = apply(F (S (F L 0)) 0, n) = apply(L, apply(L, n)) = S(S n)!
// Check: F (S (F L 0)) 0 = "212000":
//   apply(212000, n) = apply(apply(F L 0, n), apply(0, n)) = apply(0, S n) = S (S n)!
const TC_ADD2 = '212000'
// add4 = compose add2 add2 = F (S (F L add2)) add2
const TC_ADD4 = `2120${TC_ADD2}${TC_ADD2}`
// add8 = compose add4 add4
const TC_ADD8 = `2120${TC_ADD4}${TC_ADD4}`

export const DISP_TREE_EXAMPLES: DispTreeExample[] = [
  {
    id: 'tc_add8',
    name: 'add8 (unary 5 → 13)',
    description: 'Nested S-composition in pure tree calculus — watch explicit DUP cloning & K drops.',
    terms: [TC_ADD8, unary(5)],
    decodeAs: 'nat-unary'
  },
  {
    id: 'tc_swap',
    name: 'swap_pair (F 3 7 → F 7 3)',
    description: 'Pure tree-calculus triage swapping the two branches of a fork (drops untaken L/S arms).',
    terms: [TC_SWAP_PAIR, '2' + unary(3) + unary(7)],
    decodeAs: 'ternary'
  },
  {
    id: 'tc_pred',
    name: 'pred (unary 6 → 5)',
    description: 'Triage inspects a stem and drops the unused leaf/fork arms (explicit Landauer heat).',
    terms: [TC_PRED, unary(6)],
    decodeAs: 'nat-unary'
  },
  {
    id: 'tc_iszero',
    name: 'is_zero (unary 0 → True)',
    description: 'Triage on a leaf returns K (True) and vents the two unused branches.',
    terms: [TC_IS_ZERO, unary(0)],
    decodeAs: 'bool'
  },
  {
    id: 'tc_kdrop',
    name: 'K 4 (huge dropped tree)',
    description: 'Demonstrates honest erasure cost: K drops a big argument tree and bills every node as heat.',
    terms: [TC_K, unary(4), '2' + unary(8) + '2' + unary(6) + unary(6)],
    decodeAs: 'nat-unary'
  },
  {
    id: 'tc_id',
    name: 'I (identity on tree)',
    description: 'S K L applied to a structured tree: copies once, drops once, returns identical tree.',
    terms: [TC_I, '2' + unary(2) + unary(3)],
    decodeAs: 'ternary'
  }
]

export function formatDecodedTree(ternary: string, mode: DispTreeExample['decodeAs']): string {
  const t = ternaryToTree(ternary)
  if (mode === 'nat-unary') {
    let n = 0, cur = t
    while (cur.tag === 'S') { n++; cur = cur.c }
    if (cur.tag === 'L') return `${n} (unary)`
  }
  if (mode === 'bool') {
    if (ternary === TC_TRUE) return 'True (K)'
    if (ternary === TC_FALSE) return 'False (K I)'
  }
  if (ternary.length <= 28) return ternary
  return ternary.slice(0, 24) + `… (${ternary.length} chars)`
}
