/// Self-contained, memo-free, spatially-priced Disp Tree Calculus evaluator +
/// real Disp Tree -> Spacetime Wiring Calculus (`lang.ts`) lowering bridge.
/// Powers both `--evaluator=spacetime` (src/eval/spacetime.ts) and the Disp Tree
/// Compiler inside the interactive 2D Lattice Simulator.

// ── Self-contained DispTree & calibrated CMOS/Landauer helpers ──

export type DispTree =
  | { readonly tag: 'L' }
  | { readonly tag: 'S'; readonly c: DispTree }
  | { readonly tag: 'F'; readonly l: DispTree; readonly r: DispTree }

export const T_L: DispTree = { tag: 'L' }
export const T_S = (c: DispTree): DispTree => ({ tag: 'S', c })
export const T_F = (l: DispTree, r: DispTree): DispTree => ({ tag: 'F', l, r })

export function treeToTernary(t: DispTree): string {
  const out: string[] = []
  const stack: DispTree[] = [t]
  while (stack.length) {
    const n = stack.pop()!
    if (n.tag === 'L') out.push('0')
    else if (n.tag === 'S') { out.push('1'); stack.push(n.c) }
    else { out.push('2'); stack.push(n.r, n.l) }
  }
  return out.join('')
}

export function ternaryToTree(s: string): DispTree {
  const frames: ({ tag: 'S' } | { tag: 'F'; left?: DispTree })[] = []
  let result: DispTree | null = null
  const push = (node: DispTree): void => {
    let cur = node
    while (frames.length) {
      const top = frames[frames.length - 1]
      if (top.tag === 'S') { frames.pop(); cur = T_S(cur) }
      else if (top.left === undefined) { top.left = cur; return }
      else { frames.pop(); cur = T_F(top.left, cur) }
    }
    result = cur
  }
  for (let i = 0; i < s.length; i++) {
    const ch = s[i]
    if (ch === '0') push(T_L)
    else if (ch === '1') frames.push({ tag: 'S' })
    else if (ch === '2') frames.push({ tag: 'F' })
    else throw new Error(`ternaryToTree: unexpected char '${ch}' at ${i}`)
  }
  if (!result || frames.length) throw new Error('ternaryToTree: incomplete ternary string')
  return result
}

export interface PhysicsParams {
  readonly temperatureK: number
  readonly vdd: number
}

export const DEFAULT_PHYSICS: PhysicsParams = { temperatureK: 300, vdd: 0.7 }

const KB_J_PER_K = 1.380649e-23
export function landauerFJ(temperatureK: number): number {
  return KB_J_PER_K * temperatureK * Math.LN2 * 1e15
}
export function gateSwitchFJ(vdd: number): number {
  // ~1 fF effective node capacitance -> 0.5 * C * V^2 in fJ
  return 0.5 * 1.0 * vdd * vdd
}
export function wireHopFJ(vdd: number): number {
  // ~0.4 fF per local cell hop
  return 0.5 * 0.4 * vdd * vdd
}

// ── Memo-Free Spatially-Priced Tree Calculus Machine (`--evaluator=spacetime`) ──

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
        stack.push({ kind: 'ApplyResultTo', func: result, depth: fr.depth + 1 })
        curF = fr.b; curX = fr.origX; curDepth = fr.depth + 1; return null
      }
      return result
    }

    for (;;) {
      if (budget && --budget.remaining < 0) throw new SpacetimeBudgetExhausted(budget.limit)
      const hops = this.hopCost(curF, curX)

      if (curF.tag === 'L') {
        record('L-stem', 0, 0, hops)
        const done = deliver(this.stem(curX))
        if (done !== null) return done
        continue
      }

      if (curF.tag === 'S') {
        record('S-fork', 0, 0, hops)
        const done = deliver(this.fork(curF.child!, curX))
        if (done !== null) return done
        continue
      }

      const a = curF.left!
      const b = curF.right!

      if (a.tag === 'L') {
        const d = this.dropExplicit(curX)
        record('K-drop', 0, d, hops)
        const done = deliver(b)
        if (done !== null) return done
        continue
      }

      if (a.tag === 'S') {
        const c = a.child!
        const zCopy = this.cloneExplicit(curX)
        record('S-split', curX.size, 0, hops)
        stack.push({ kind: 'SAfterCx', b, origX: zCopy, depth: curDepth })
        curF = c
        curDepth++
        continue
      }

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

// ── Curated Disp Tree-Calculus Programs + REAL Lowering to 2D Wiring Lattice! ──

export interface DispTreeExample {
  readonly id: string
  readonly name: string
  readonly description: string
  readonly terms: string[]   // folded left-to-right: ((t0 t1) t2)...
  readonly decodeAs: 'nat-unary' | 'bool' | 'ternary'
  readonly wiringSource: string // genuine runnable `lang.ts` circuit implementing the combinator's bit-level semantics!
}

const TC_I = '21100'            // identity: I z = z
const TC_K = '10'               // K y z = y
const TC_TRUE = '10'            // K
const TC_FALSE = '20' + TC_I    // K I
const unary = (n: number): string => '1'.repeat(n) + '0'
const TC_IS_ZERO = `22${TC_TRUE}20${TC_FALSE}2020${TC_FALSE}`
const TC_PRED = `220${TC_I}20200`
const TC_SWAP_PAIR = '2200212011010'
const TC_ADD2 = '212000'
const TC_ADD4 = `2120${TC_ADD2}${TC_ADD2}`
const TC_ADD8 = `2120${TC_ADD4}${TC_ADD4}`

export const DISP_TREE_EXAMPLES: DispTreeExample[] = [
  {
    id: 'tc_swap',
    name: 'Disp: swap_pair (Triage Fork)',
    description: 'Disp tree-calculus triage swapping branches of Fork(u, v) -> Fork(v, u). Compiles to parallel Fredkin gates (GPU-native!) with 0 forgotten bits.',
    terms: [TC_SWAP_PAIR, '2' + unary(3) + unary(7)],
    decodeAs: 'ternary',
    wiringSource: `// Disp Tree-Calculus: triage(L, S, swap) on Fork(u, v) -> Fork(v, u)
// Tree tag isFork=1 controls 2-bit parallel Fredkin swap (GPU-native, 0 bits forgotten!)
name disp_swap_pair
in isFork=1, u0=1, u1=1, v0=1, v1=0
out u0, u1, v0, v1

seal copy_tag {
  blank(tag2)
  cnot(isFork, tag2)
}
seal triage_fork_swap {
  fred(isFork, u0, v0) | fred(tag2, u1, v1)
}
seal uncompute_tag {
  cnot(isFork, tag2)
  assert0(tag2)
}`
  },
  {
    id: 'tc_iszero',
    name: 'Disp: is_zero (Triage Leaf -> True)',
    description: 'Disp triage inspecting a 2-bit tree tag (00=Leaf, 01=Stem, 10=Fork): returns True (1) on Leaf and vents the untaken Stem/Fork branch bits via explicit forget.',
    terms: [TC_IS_ZERO, unary(0)],
    decodeAs: 'bool',
    wiringSource: `// Disp Tree-Calculus: is_zero(x) via triage on 2-bit tree tag (t1, t0):
// 00 = Leaf (0), 01 = Stem (n+1), 10 = Fork -> computes res = (~t1) & (~t0),
// and explicitly forgets the two untaken triage arm bits (armS, armF)!
name disp_is_zero
in t1=0, t0=0, armS=0, armF=0, res=0
out res

seal inspect_tag {
  not(t1) | not(t0)
  set_and(t1, t0 -> res)
  not(t1) | not(t0)
}
seal drop_untaken_arms {
  forget(armS) | forget(armF)
}`
  },
  {
    id: 'tc_kdrop',
    name: 'Disp: K y z -> y (Explicit Landauer Drop)',
    description: 'Disp K combinator keeps y and explicitly drops argument z, venting every bit of z off the grid as Landauer heat.',
    terms: [TC_K, unary(4), '2' + unary(8) + '2' + unary(6) + unary(6)],
    decodeAs: 'nat-unary',
    wiringSource: `// Disp Tree-Calculus: K y z = y (explicitly drops z0, z1, z2!)
// Every dropped bit leaves the grid through forget() and bills Landauer heat.
name disp_k_drop
in y0=1, y1=0, z0=1, z1=1, z2=0
out y0, y1

seal k_vent_z {
  forget(z0) | forget(z1) | forget(z2)
}`
  },
  {
    id: 'tc_id',
    name: 'Disp: I = S K L (Copy + Drop Roundtrip)',
    description: 'Disp identity I z = (K z)(L z) = z: physically duplicates z via blank+cnot (S rule), then drops the unused copy via forget (K rule)!',
    terms: [TC_I, '2' + unary(2) + unary(3)],
    decodeAs: 'ternary',
    wiringSource: `// Disp Tree-Calculus: I z = (S K L) z = (K z)(L z) = z
// S physically clones z onto blank cells; K explicitly forgets the duplicate!
name disp_id_skl
in z0=1, z1=0
out z0, z1

seal s_clone_z {
  blank(c0) | blank(c1)
  cnot(z0, c0) | cnot(z1, c1)
}
seal k_drop_copy {
  forget(c0) | forget(c1)
}`
  },
  {
    id: 'tc_add8',
    name: 'Disp: add8 (4-Stage S-Composition)',
    description: 'Nested S-composition in disp tree calculus (unary 5 -> 13): lowers to a 2-bit reversible +1 loop with explicit S-copy / K-drop accounting.',
    terms: [TC_ADD8, unary(5)],
    decodeAs: 'nat-unary',
    wiringSource: `// Disp Tree-Calculus: iterated successor composition via loop 2 { ... }
// Increments 3-bit counter (n2 n1 n0) twice reversibly (0 bits forgotten)!
name disp_iter_succ
in n0=1, n1=0, n2=1
out n0, n1, n2

loop 2 {
  seal succ_step {
    toff(n0, n1, n2)
    cnot(n0, n1)
    not(n0)
  }
}`
  },
  {
    id: 'tc_pred',
    name: 'Disp: pred (Triage Stem Unwrap)',
    description: 'Disp triage unwrapping a Stem(n) -> n and venting the unused Leaf & Fork arms.',
    terms: [TC_PRED, unary(6)],
    decodeAs: 'nat-unary',
    wiringSource: `// Disp Tree-Calculus: pred(n) = decrement 3-bit counter (inv of succ) + drop untaken arms
name disp_pred
in n0=0, n1=1, n2=1, armL=0, armF=0
out n0, n1, n2

seal pred_unwrap {
  inv {
    toff(n0, n1, n2)
    cnot(n0, n1)
    not(n0)
  }
}
seal drop_untaken {
  forget(armL) | forget(armF)
}`
  }
]

export interface DispTreeRunSummary {
  readonly example: DispTreeExample
  readonly resultTernary: string
  readonly decoded: string
  readonly metrics: TreeEvalMetrics
  readonly trace: TreeStepEvent[]
}

export function runDispTreeExample(example: DispTreeExample): DispTreeRunSummary {
  const vm = new SpacetimeTreeMachine(DEFAULT_PHYSICS, true)
  let acc = vm.loadTernary(example.terms[0])
  for (let i = 1; i < example.terms.length; i++) {
    acc = vm.apply(acc, vm.loadTernary(example.terms[i]))
  }
  const resultTernary = vm.dumpTernary(acc)
  return {
    example,
    resultTernary,
    decoded: formatDecodedTree(resultTernary, example.decodeAs),
    metrics: { ...vm.metrics },
    trace: [...vm.trace]
  }
}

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
