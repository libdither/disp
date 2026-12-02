// Candidate generators, in size order (static instruction count).
//
// Round 0 (cold): a stack-typed enumerator over Wasm-0. Straight-line code is built bottom-up as
// expression trees, so every candidate leaves exactly one value (no underflow, no `lget i; drop`
// no-ops); on top of that come three skeleton families: `[cond, if [then] else [else]]`, a checked
// op `[e, ltee k, x, cmp, if [trap] else [], lget k]`, and a count-down accumulator loop.
// Candidates that behave the same on a fixed set of fingerprint inputs are proposed once
// (observational equivalence); fingerprints come from ast.ts's TS interpreter and never see a
// target's spec. Expressions that trap on a fingerprint input are dropped.
//
// Tree programs (WTFunc) have one cold family, "tree-loop": a peel loop
// `[loop [cond, if [actions…, br 1] []], lget r]` built from blocks — the condition is_fork(0) or
// is_fork(0) && is_fork(1), 1..3 actions out of step_tail(i), step_succ(i), cons_head(0, 1), the
// answer lget 0 or lget 1 — in size order, fingerprinted on fixed Nat and list trees with
// ast.ts's tree mirror.
//
// Round 1 (library-guided): the skeletons of a compressed library (library.ts), filled with the
// instances of its fragment templates, smallest first (word programs) or cheapest under the
// library first (tree programs: a fragment used u of U times costs log2(U / u) bits); then the
// cold search, sharing one fingerprint set so nothing is proposed twice.

import { BIN_OPS, CMP_OPS, J, U64_MAX, W, binop, evalWFunc, evalWTFunc, instrCount, type BinOp, type JsTree, type WFunc, type WInstr } from "./ast.js"
import { exprCode, fill, instances, treeInstances, type Fragment, type Library, type SNode, type Skeleton, type TExpr } from "./library.js"

export type Family = "straight" | "if" | "guard" | "loop" | "tree-loop" | "library"
export const RAW_FAMILIES: readonly Family[] = ["straight", "if", "guard", "loop"]
export const TREE_FAMILIES: readonly Family[] = ["tree-loop"]

export interface Candidate {
  fn: WFunc
  family: Family
  size: number
  template?: string
}

export interface ProposerOpts {
  arity: number
  consts?: readonly bigint[]
  ops?: readonly BinOp[]
  /// Largest straight-line program. Default 7 for one argument, 5 for two: the two-argument
  /// size-7 layer alone holds 74,092 distinct behaviours, more than the rest of the search.
  maxStraight?: number
  maxSize?: number
  families?: readonly Family[]
  /// propose WTFuncs (the tree-loop family) instead of word programs
  tree?: boolean
}

const M = U64_MAX
/// Fixed, spec-independent inputs the enumerator tells programs apart by.
export function fingerprintInputs(arity: number): bigint[][] {
  if (arity === 1) return [[0n], [1n], [2n], [3n], [7n], [10n], [255n], [123456789n], [M]]
  if (arity === 2) return [[0n, 0n], [1n, 0n], [0n, 1n], [2n, 3n], [7n, 5n], [10n, 10n], [M, 1n], [123456789n, 987654n], [5n, M]]
  throw new Error(`fingerprints for arity ${arity}`)
}
const FINGERPRINT_FUEL = 2000

interface Expr { e: TExpr; code: WInstr[]; vec: bigint[] }
const vecKey = (v: bigint[]) => v.map(x => "D" + x.toString(36)).join(",")
const runKey = (fn: WFunc, inputs: bigint[][]) =>
  inputs.map(a => {
    const r = evalWFunc(fn, a, [], FINGERPRINT_FUEL)
    return r.status === "Done" ? "D" + r.value.toString(36) : r.status
  }).join(",")

function evalExpr(e: TExpr, args: bigint[]): bigint | null {
  if (e.t === "lget") return args[e.i as number]
  if (e.t === "const") return e.v as bigint
  if (e.t !== "bin") return null
  const a = evalExpr(e.a, args), b = evalExpr(e.b, args)
  return a === null || b === null ? null : binop(e.op as BinOp, a, b)
}
function toExpr(e: TExpr, inputs: bigint[][]): Expr | null {
  const vec: bigint[] = []
  for (const a of inputs) {
    const v = evalExpr(e, a)
    if (v === null) return null
    vec.push(v)
  }
  return { e, code: exprCode(e), vec }
}

/// Distinct-behaviour expressions by size, built on demand from the smaller layers.
class ExprPool {
  #layers: Expr[][] = []
  #seen = new Set<string>()
  constructor(readonly arity: number, readonly consts: readonly bigint[], readonly ops: readonly BinOp[], readonly inputs: bigint[][]) {}

  #add(out: Expr[], x: Expr | null) {
    if (!x) return
    const k = vecKey(x.vec)
    if (this.#seen.has(k)) return
    this.#seen.add(k)
    out.push(x)
  }

  layer(size: number): Expr[] {
    if (size < 1 || size % 2 === 0) return []
    for (let s = 1; s <= size; s += 2) {
      if (this.#layers[s]) continue
      const out: Expr[] = []
      if (s === 1) {
        for (let i = 0; i < this.arity; i++) this.#add(out, toExpr({ t: "lget", i }, this.inputs))
        for (const v of this.consts) this.#add(out, toExpr({ t: "const", v }, this.inputs))
      }
      for (let ls = 1; ls <= s - 2; ls += 2) {
        const left = this.#layers[ls], right = this.#layers[s - 1 - ls]
        for (const a of left) for (const b of right) for (const op of this.ops) {
          const vec: bigint[] = []
          let ok = true
          for (let k = 0; k < a.vec.length && ok; k++) {
            const v = binop(op, a.vec[k], b.vec[k])
            if (v === null) ok = false
            else vec.push(v)
          }
          if (!ok) continue
          const key = vecKey(vec)
          if (this.#seen.has(key)) continue
          this.#seen.add(key)
          out.push({ e: { t: "bin", op, a: a.e, b: b.e }, code: [...a.code, ...b.code, { op }], vec })
        }
      }
      this.#layers[s] = out
    }
    return this.#layers[size]
  }

  leaves(): Expr[] { return this.layer(1) }
}

/// The count-down accumulator: acc := init; while n != 0 { acc := acc OP term; n := n - 1 }; acc.
export function loopSkeleton(init: bigint, op: BinOp, term: WInstr): WFunc {
  return W.func(1, 1, 0, [
    ...(init === 0n ? [] : [W.const(init), W.lset(1)]),
    W.block([W.loop([
      W.lget(0), W.const(0), W.bin("Eq"), W.brIf(1),
      W.lget(1), term, W.bin(op), W.lset(1),
      W.lget(0), W.const(1), W.bin("Sub"), W.lset(0),
      W.br(0),
    ])]),
    W.lget(1),
  ])
}

// ---- Tree programs

/// Fixed, spec-independent trees the tree enumerator tells programs apart by: Nats, lists, a stem.
export function treeFingerprintInputs(arity: number): JsTree[][] {
  const n = J.nat, l = J.list
  const ones: JsTree[] = [J.leaf, n(1), n(3), n(6), l([n(2), n(0), n(1)]), l([J.stem(J.leaf), n(4)]), J.stem(n(1))]
  if (arity === 1) return ones.map(x => [x])
  if (arity === 2) return [[n(0), n(0)], [n(3), n(1)], [n(1), n(4)], [n(5), n(5)], [n(2), n(0)], [l([n(1), n(2)]), n(2)], [l([n(7)]), l([n(8), n(9)])], [J.stem(J.leaf), n(2)]]
  throw new Error(`tree fingerprints for arity ${arity}`)
}
const treeRunKey = (fn: WFunc, inputs: JsTree[][]) =>
  inputs.map(a => {
    const r = evalWTFunc(fn, a, [], FINGERPRINT_FUEL)
    return r.status === "Done" ? "D" + r.value.id : r.status
  }).join(",")

/// pushes 1 when local i holds a fork (lib/wasm/morphism.disp's is_fork_at)
export const isForkAt = (i: number): WInstr[] => [W.lget(i), W.ttag, W.const(2), W.bin("Eq")]
/// local i := TChild1(local i): a list's tail, a Nat's predecessor
export const stepTail = (i: number): WInstr[] => [W.lget(i), W.tchild1, W.lset(i)]
/// local i := succ(local i)
export const stepSucc = (i: number): WInstr[] => [W.tleaf, W.lget(i), W.tmkfork, W.lset(i)]
/// local acc := cons(head of local src, local acc)
export const consHead = (src: number, acc: number): WInstr[] => [W.lget(src), W.tchild0, W.lget(acc), W.tmkfork, W.lset(acc)]
/// `[loop [cond, if [actions…, br 1] []], lget ret]` over max(2, arity) tree locals
export function peelLoop(arity: number, cond: WInstr[], actions: WInstr[][], ret: number): WFunc {
  return W.tfunc(arity, Math.max(0, 2 - arity), 0, [W.loop([...cond, W.if([...actions.flat(), W.br(1)], [])]), W.lget(ret)])
}

function* treeColdProposer(opts: ProposerOpts, seen: Set<string>): Generator<Candidate> {
  const { arity } = opts
  const inputs = treeFingerprintInputs(arity)
  const conds = [isForkAt(0), [...isForkAt(0), ...isForkAt(1), W.bin("And")]]
  const acts = [stepTail(0), stepTail(1), stepSucc(0), stepSucc(1), consHead(0, 1)]
  const all: Candidate[] = []
  const seqs = (n: number): WInstr[][][] => (n === 0 ? [[]] : seqs(n - 1).flatMap(s => acts.map(a => [...s, a])))
  for (let n = 1; n <= 3; n++) for (const c of conds) for (const as of seqs(n)) for (const r of [0, 1]) {
    const fn = peelLoop(arity, c, as, r)
    all.push({ fn, family: "tree-loop", size: instrCount(fn) })
  }
  all.sort((a, b) => a.size - b.size)
  for (const c of all) {
    const key = treeRunKey(c.fn, inputs)
    if (seen.has(key)) continue
    seen.add(key)
    yield c
  }
}

/// Round 1 for trees: every tree skeleton filled from its typed fragments, cheapest under the
/// library first, then the cold tree-loop search.
function* treeLibraryProposer(lib: Library, opts: ProposerOpts): Generator<Candidate> {
  const { arity } = opts
  const inputs = treeFingerprintInputs(arity)
  const seen = new Set<string>()
  const frags = lib.fragments.filter(f => f.role)
  const total = (role: Fragment["role"]) => frags.filter(f => f.role === role).reduce((n, f) => n + f.uses, 0)
  const bits = (f: Fragment) => Math.log2(total(f.role) / f.uses)
  type Opt = { code: WInstr[]; cost: number }
  const out: { fn: WFunc; cost: number; template: string }[] = []
  const skels = lib.skeletons.filter(s => s.isTree)
  const skelUses = skels.reduce((n, s) => n + s.uses, 0)
  for (const sk of skels) {
    const locals = Math.max(sk.locals ?? 2, arity)
    const opts1 = (role: Fragment["role"]): Opt[] =>
      frags.filter(f => f.role === role).flatMap(f => treeInstances(f, locals).map(code => ({ code, cost: bits(f) + Math.log2(locals) * code.filter(i => i.op === "LGet" || i.op === "LSet").length })))
    const condBase = opts1("cond")
    // a condition: one learned condition, or two joined by And (one bit more than both)
    const conds: Opt[] = [...condBase]
    for (let a = 0; a < condBase.length; a++) for (let b = a + 1; b < condBase.length; b++)
      conds.push({ code: [...condBase[a].code, ...condBase[b].code, W.bin("And")], cost: condBase[a].cost + condBase[b].cost + 1 })
    const pools: Record<string, Opt[]> = { cond: conds, value: opts1("value"), ret: opts1("ret"), action: opts1("action") }
    // each node's options, in skeleton order
    const nodes: Opt[][] = []
    const walk = (b: SNode[]) => {
      for (const i of b) {
        if (i.op === "Slot") nodes.push(pools[i.role ?? "value"])
        else if (i.op === "Actions") {
          const runs: Opt[] = []
          const span = Math.log2(i.max - i.min + 1)
          const grow = (n: number, acc: Opt) => {
            if (n >= i.min) runs.push({ code: acc.code, cost: acc.cost + span })
            if (n < i.max) for (const a of pools.action) grow(n + 1, { code: [...acc.code, ...a.code], cost: acc.cost + a.cost })
          }
          grow(0, { code: [], cost: 0 })
          nodes.push(runs)
        } else if (i.op === "If") { walk(i.then); walk(i.else) }
        else if (i.op === "Block" || i.op === "Loop") walk(i.body)
      }
    }
    walk(sk.body)
    const base = Math.log2(skelUses / sk.uses)
    const pick = (k: number, fills: WInstr[][], cost: number) => {
      if (k === nodes.length) {
        out.push({ fn: fill(sk as Skeleton, arity, fills), cost, template: sk.id })
        return
      }
      for (const o of nodes[k]) pick(k + 1, [...fills, o.code], cost + o.cost)
    }
    pick(0, [], base)
  }
  out.sort((a, b) => a.cost - b.cost || instrCount(a.fn) - instrCount(b.fn))
  for (const c of out) {
    const key = treeRunKey(c.fn, inputs)
    if (seen.has(key)) continue
    seen.add(key)
    yield { fn: c.fn, family: "library", size: instrCount(c.fn), template: c.template }
  }
  yield* treeColdProposer(opts, seen)
}

/// Round 0: the cold enumerator. `seen` holds fingerprints already proposed.
export function* coldProposer(opts: ProposerOpts, seen = new Set<string>()): Generator<Candidate> {
  if (opts.tree) {
    yield* treeColdProposer(opts, seen)
    return
  }
  const { arity } = opts
  const consts = opts.consts ?? [0n, 1n, 2n]
  const ops = opts.ops ?? BIN_OPS
  const maxStraight = opts.maxStraight ?? (arity === 1 ? 7 : 5)
  const maxSize = opts.maxSize ?? 18
  const families = opts.families ?? RAW_FAMILIES
  const inputs = fingerprintInputs(arity)
  const pool = new ExprPool(arity, consts, ops, inputs)
  const fresh = (key: string) => {
    if (seen.has(key)) return false
    seen.add(key)
    return true
  }

  // If conditions: a comparison of two leaves, one per truth pattern, never constant
  const conds: { code: WInstr[]; truth: boolean[] }[] = []
  const condSeen = new Set<string>()
  for (const a of pool.leaves()) for (const b of pool.leaves()) for (const op of CMP_OPS) {
    const truth = a.vec.map((x, k) => binop(op, x, b.vec[k]) !== 0n)
    const key = truth.map(Number).join("")
    if (truth.every(x => x) || truth.every(x => !x) || condSeen.has(key)) continue
    condSeen.add(key)
    conds.push({ code: [...a.code, ...b.code, { op }], truth })
  }

  for (let L = 1; L <= maxSize; L++) {
    if (families.includes("straight") && L <= maxStraight)
      for (const x of pool.layer(L))
        if (fresh(vecKey(x.vec))) yield { fn: W.func(arity, 0, 0, x.code), family: "straight", size: L }

    if (families.includes("if"))
      for (const [ts, es] of [[1, 1], [1, 3], [3, 1], [3, 3]])
        if (3 + 1 + ts + es === L)
          for (const c of conds) for (const t of pool.layer(ts)) for (const e of pool.layer(es)) {
            if (t === e) continue
            const vec = c.truth.map((on, k) => (on ? t.vec[k] : e.vec[k]))
            if (fresh(vecKey(vec))) yield { fn: W.func(arity, 0, 0, [...c.code, W.if(t.code, e.code)]), family: "if", size: L }
          }

    if (families.includes("guard") && L === 9)
      for (const e of pool.layer(3)) for (const x of pool.leaves()) for (const op of CMP_OPS) {
        const fn = W.func(arity, 1, 0, [...e.code, W.ltee(arity), ...x.code, W.bin(op), W.if([W.trap], []), W.lget(arity)])
        if (fresh(runKey(fn, inputs))) yield { fn, family: "guard", size: L }
      }

    if (families.includes("loop") && arity === 1)
      for (const init of [0n, 1n]) {
        if (L !== (init === 0n ? 16 : 18)) continue
        for (const op of ops) for (const term of [W.lget(0), W.const(1), W.const(2)]) {
          const fn = loopSkeleton(init, op, term)
          if (fresh(runKey(fn, inputs))) yield { fn, family: "loop", size: L }
        }
      }
  }
}

/// Round 1: the library's instantiations first (every skeleton filled with fragment instances,
/// smallest program first), then the cold search; both share one fingerprint set.
export function* libraryProposer(lib: Library, opts: ProposerOpts): Generator<Candidate> {
  if (opts.tree) {
    yield* treeLibraryProposer(lib, opts)
    return
  }
  // the word half of the library (a library may hold tree templates too)
  lib = { ...lib, skeletons: lib.skeletons.filter(s => !s.isTree), fragments: lib.fragments.filter(f => !f.role) }
  const { arity } = opts
  const consts = opts.consts ?? [0n, 1n, 2n]
  const maxSize = opts.maxSize ?? 18
  const inputs = fingerprintInputs(arity)
  const seen = new Set<string>()

  // fragment instances, one per behaviour, traps dropped, in library order then by size
  const inst: Expr[] = []
  const instSeen = new Set<string>()
  for (const f of lib.fragments) for (const e of instances(f.expr, arity, consts)) {
    const x = toExpr(e, inputs)
    if (!x || instSeen.has(vecKey(x.vec))) continue
    instSeen.add(vecKey(x.vec))
    inst.push(x)
  }
  const bySize: Expr[][] = []
  for (const x of inst) (bySize[x.code.length] ??= []).push(x)

  // fillings of every skeleton, lazily and smallest program first
  for (let L = 1; L <= maxSize; L++)
    for (const sk of lib.skeletons) {
      const fixed = instrCount(fill(sk, arity, Array(sk.slots).fill([]))) // the skeleton's own instructions
      if (fixed + sk.slots > L) continue
      const picks: Expr[] = []
      const go = function* (k: number, left: number): Generator<Candidate> {
        if (k === sk.slots) {
          if (left !== 0) return
          const fn = fill(sk, arity, picks.map(x => x.code))
          const key = runKey(fn, inputs)
          if (seen.has(key)) return
          seen.add(key)
          yield { fn, family: "library", size: L, template: sk.id }
          return
        }
        for (let n = 1; n <= left - (sk.slots - k - 1); n++)
          for (const x of bySize[n] ?? []) {
            picks.push(x)
            yield* go(k + 1, left - n)
            picks.pop()
          }
      }
      yield* go(0, L - fixed)
    }
  yield* coldProposer(opts, seen)
}
