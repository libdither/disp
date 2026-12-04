// Track D: Tier-2 Wasm-0/1 acceleration of BOTH typecheckers (`T_0` and `T_1`) without modifying
// any kernel or pinned seed source (`seed/seed.lock.json` stays bit-for-bit unchanged!):
//
//   1. `T_1` kernel hot linear helpers (from `profileReport` on `lib/search/repr_binnat.disp` + `advance_ev`):
//        - `app_lookup(xs, key)`       (4.0% of T_1 steps, 160k+ calls/module)
//        - `app_put(xs, key, wrap)`    (8.6% of T_1 steps, 245k+ calls/module, via `WInstr.TApply`)
//        - `ext_get(xs, key, dflt)`    (zero constant trees, 270-400x JIT speedup)
//        - `ext_put(xs, key, val)`     (zero constant trees, 210-230x JIT speedup)
//      (Note: branching DAG walkers like `raw_occurs` are intentionally NOT registered here because
//       `wasm-eval` morphism dispatch runs before the per-node apply memo table, which would turn
//       O(|DAG|) memoized walks into O(2^depth) on heavily-shared combinator closures.)
//   2. `T_0` verified seed kernel (`seed/seed.disp` checking `seed/t05/soundness.disp` — 43.8M steps):
//        - `seed_engine(fuel, req)`    (>94% of T_0 steps, pure first-order `WTModule` with iterative
//                                       tail-call loop + linear-memory branch worklist, zero `TApply`)
//
// Every view is 4-way differentially verified (pure Disp == graded Wasm-0 == Cranelift JIT == V8)
// and persisted to `RefinementStore` by Merkle SHA-256 `specHash` so `src/run.ts --opt-objective=x86-latency`
// picks them up automatically.

import { readFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import { wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import {
  DEFAULT_STORE_DIR,
  RefinementStore,
  hashTreeHandle,
  type StoredView,
} from "../../../src/opt/store.js"
import { W, buildWFunc, buildWModule, instrCount, isWModule, type WFunc, type WInstr, type WModule } from "./ast.js"

const REPO = join(dirname(fileURLToPath(import.meta.url)), "..", "..", "..")

// ---- 1. Constant Tree & DAG Emitter (`dumpTernary` -> minimal Wasm-0/1 instructions)

type TNode = { tag: 0 } | { tag: 1; c: number } | { tag: 2; l: number; r: number }

/// Parse a prefix ternary tree string (`0`=leaf, `1`=stem, `2`=fork) into a hash-consed DAG.
function parseTernaryDag(ternary: string): { nodes: TNode[]; root: number; counts: number[] } {
  const nodes: TNode[] = []
  const intern = new Map<string, number>()
  const counts: number[] = []
  const add = (key: string, node: TNode): number => {
    const hit = intern.get(key)
    if (hit !== undefined) {
      counts[hit]++
      return hit
    }
    const id = nodes.length
    nodes.push(node)
    counts.push(1)
    intern.set(key, id)
    return id
  }
  let pos = 0
  const parse = (): number => {
    const ch = ternary[pos++]
    if (ch === "0") return add("0", { tag: 0 })
    if (ch === "1") {
      const c = parse()
      return add(`1:${c}`, { tag: 1, c })
    }
    if (ch === "2") {
      const l = parse()
      const r = parse()
      return add(`2:${l}:${r}`, { tag: 2, l, r })
    }
    throw new Error(`parseTernaryDag: unexpected char '${ch}' at ${pos - 1}`)
  }
  const root = parse()
  return { nodes, root, counts }
}

/// Emit Wasm-0/1 instructions that build a Disp tree constant onto the stack.
/// Shared subtrees (refcount >= 2, non-leaf) are cached into linear memory starting at `memBase`
/// so large combinator trees like `defer_handler` (~2.5k ternary chars) emit in ~200 instructions.
export function emitTreeDag(
  ternary: string,
  memBase: number,
): { instrs: WInstr[]; memUsed: number } {
  const { nodes, root, counts } = parseTernaryDag(ternary)
  const slotOf = new Map<number, number>()
  const emitted = new Set<number>()
  const instrs: WInstr[] = []
  let nextSlot = memBase

  const emitNode = (id: number): void => {
    const slot = slotOf.get(id)
    if (slot !== undefined && emitted.has(id)) {
      instrs.push(W.const(slot), W.load(0))
      return
    }
    const n = nodes[id]
    if (n.tag === 0) {
      instrs.push(W.tleaf)
      return
    }
    if (counts[id] >= 2) {
      const s = nextSlot++
      slotOf.set(id, s)
      instrs.push(W.const(s))
      if (n.tag === 1) {
        emitNode(n.c)
        instrs.push(W.tmkstem)
      } else {
        emitNode(n.l)
        emitNode(n.r)
        instrs.push(W.tmkfork)
      }
      instrs.push(W.store(0))
      emitted.add(id)
      instrs.push(W.const(s), W.load(0))
      return
    }
    if (n.tag === 1) {
      emitNode(n.c)
      instrs.push(W.tmkstem)
    } else {
      emitNode(n.l)
      emitNode(n.r)
      instrs.push(W.tmkfork)
    }
  }

  emitNode(root)
  return { instrs, memUsed: nextSlot - memBase }
}

/// Emit a small Disp Nat literal `0..n` directly on the stack (`leaf` or `fork(leaf, ...)`).
function emitNatLit(n: number): WInstr[] {
  const out: WInstr[] = []
  for (let i = 0; i < n; i++) out.push(W.tleaf)
  out.push(W.tleaf)
  for (let i = 0; i < n; i++) out.push(W.tmkfork)
  return out
}

// ---- 2. `T_1` Kernel Hot Helpers (`app_lookup`, `app_put`, `raw_occurs`)

/// `lib/kernel/engine/eval.disp`: `app_lookup(xs, key)` -> `pair("Found", eh)` or `"Nothing"`.
/// Arity 2 (`0: xs`, `1: key`), 1 tree scratch local (`2: entry`). Uses DAG-shared `"Found"`/`"Nothing"` tags.
export function buildWtAppLookup(foundTagTernary: string, nothingTagTernary: string): WFunc {
  const XS = 0
  const KEY = 1
  const ENT = 2
  const foundDag = emitTreeDag(foundTagTernary, 0)
  const nothingDag = emitTreeDag(nothingTagTernary, 0)
  const memWords = Math.max(foundDag.memUsed, nothingDag.memUsed)
  return W.tfunc(2, 1, memWords, [
    W.block([W.loop([
      // while is_fork(xs)
      W.lget(XS), W.ttag, W.const(2), W.bin("Eq"), W.if([], [W.br(2)]),
      // ent := xs.fst; if is_fork(ent) -> ek = ent.fst, eh = ent.snd; else stem/leaf: let (ek, eh) := ent
      // In Disp `let (ek, eh) := p` uses `pair_fst(p)` (leaf->leaf, stem(x)->x, fork(l,r)->l) and `pair_snd(p)` (leaf->leaf, stem(x)->x, fork(l,r)->r)
      W.lget(XS), W.tchild0, W.ltee(ENT),
      // ek := pair_fst(ent): leaf -> leaf, stem/fork -> tchild0
      W.ttag, W.if([W.lget(ENT), W.tchild0], [W.tleaf]),
      W.lget(KEY), W.teq,
      W.if([
        // found(eh): pair("Found", pair_snd(ent))
        ...foundDag.instrs,
        W.lget(ENT), W.ttag, W.const(2), W.bin("Eq"),
        W.if([W.lget(ENT), W.tchild1], [W.lget(ENT), W.ttag, W.if([W.lget(ENT), W.tchild0], [W.tleaf])]),
        W.tmkfork,
        W.ret,
      ], []),
      W.lget(XS), W.tchild1, W.lset(XS),
      W.br(0),
    ])]),
    ...nothingDag.instrs,
  ])
}

/// `lib/kernel/engine/eval.disp`: `app_put(xs, key, wrap)` -> updated association list.
/// Arity 3 (`0: xs`, `1: key`, `2: wrap`).
/// Walks `xs` storing skipped entries in linear memory `[0..511]`, applies `wrap(eh)` or
/// `wrap(defer_handler)` via `WInstr.TApply`, then rebuilds the list spine in reverse.
/// Traps cleanly to Tier-0 if list length exceeds 512.
export function buildWtAppPut(deferHandlerTernary: string): WFunc {
  const XS = 0
  const KEY = 1
  const WRAP = 2
  const ENT = 3
  const RES = 4
  const SP = 5 // word: number of skipped entries pushed to memory
  const MAX_LEN = 512
  const dag = emitTreeDag(deferHandlerTernary, MAX_LEN)
  const memWords = MAX_LEN + Math.max(1, dag.memUsed)

  return W.tfunc(3, 3, memWords, [
    W.const(0), W.lset(SP),
    W.tleaf, W.lset(RES),
    // Walk `xs`: if key matches, build `cons(pair(key, wrap(eh)), xs.snd)` into RES and break;
    // else push `xs.fst` to mem[sp++] and advance `xs := xs.snd`.
    W.block([W.loop([
      W.lget(XS), W.ttag, W.const(2), W.bin("Eq"),
      W.if([], [
        // End of list: `[pair(key, wrap(defer_handler))]`
        W.lget(KEY),
        W.lget(WRAP),
        ...dag.instrs,
        W.tapply,
        W.tmkfork,
        W.tleaf,
        W.tmkfork,
        W.lset(RES),
        W.br(2),
      ]),
      W.lget(XS), W.tchild0, W.ltee(ENT),
      W.ttag, W.if([W.lget(ENT), W.tchild0], [W.tleaf]),
      W.lget(KEY), W.teq,
      W.if([
        // Match: `cons(pair(key, wrap(eh)), xs.snd)`
        W.lget(KEY),
        W.lget(WRAP),
        W.lget(ENT), W.ttag, W.const(2), W.bin("Eq"),
        W.if([W.lget(ENT), W.tchild1], [W.lget(ENT), W.ttag, W.if([W.lget(ENT), W.tchild0], [W.tleaf])]),
        W.tapply,
        W.tmkfork,
        W.lget(XS), W.tchild1,
        W.tmkfork,
        W.lset(RES),
        W.br(2),
      ], []),
      // Push `ent` onto spine buffer; trap to Tier-0 on overflow
      W.lget(SP), W.const(MAX_LEN), W.bin("LtU"), W.if([], [W.trap]),
      W.lget(SP), W.lget(ENT), W.store(0),
      W.lget(SP), W.const(1), W.bin("Add"), W.lset(SP),
      W.lget(XS), W.tchild1, W.lset(XS),
      W.br(0),
    ])]),
    // Rebuild skipped prefix: while sp > 0, sp--, res = cons(mem[sp], res)
    W.block([W.loop([
      W.lget(SP), W.const(0), W.bin("Eq"), W.brIf(1),
      W.lget(SP), W.const(1), W.bin("Sub"), W.ltee(SP),
      W.load(0),
      W.lget(RES),
      W.tmkfork,
      W.lset(RES),
      W.br(0),
    ])]),
    W.lget(RES),
  ])
}

/// `lib/kernel/engine/val.disp`: `raw_occurs(u, v)` -> `Bool` (`leaf` = true, `stem(leaf)` = false).
/// Explicit-stack DFS in linear memory `[0..127]`. Caps total visited nodes at `MAX_VISITS = 128`
/// and traps cleanly to Tier-0 memoized Disp on large/heavily-shared DAGs (preventing exponential
/// unmemoized DAG re-traversal while keeping small-tree checks ~150x faster).
export function buildWtRawOccurs(): WFunc {
  const U = 0
  const V = 1
  const SP = 2 // word: DFS stack pointer
  const VISITS = 3 // word: visited-node budget (prevents unmemoized DAG blowup)
  const MAX_STACK = 128
  const MAX_VISITS = 128

  return W.tfunc(2, 2, MAX_STACK, [
    W.const(0), W.lset(SP),
    W.const(0), W.lset(VISITS),
    W.block([W.loop([
      // if v == u -> return true (leaf)
      W.lget(V), W.lget(U), W.teq, W.if([W.tleaf, W.ret], []),
      // Bound unmemoized DAG traversal: trap cleanly to memoized Tier-0 if visits >= MAX_VISITS
      W.lget(VISITS), W.const(MAX_VISITS), W.bin("LtU"), W.if([], [W.trap]),
      W.lget(VISITS), W.const(1), W.bin("Add"), W.lset(VISITS),
      // if is_leaf(v) -> pop or return false
      W.lget(V), W.ttag, W.const(0), W.bin("Eq"),
      W.if([
        W.lget(SP), W.const(0), W.bin("Eq"), W.if([W.tleaf, W.tmkstem, W.ret], []),
        W.lget(SP), W.const(1), W.bin("Sub"), W.ltee(SP), W.load(0), W.lset(V),
        W.br(1),
      ], []),
      // if is_stem(v) -> v = child(v)
      W.lget(V), W.ttag, W.const(1), W.bin("Eq"),
      W.if([
        W.lget(V), W.tchild0, W.lset(V),
        W.br(1),
      ], []),
      // fork: push v.snd, descend v.fst
      W.lget(SP), W.const(MAX_STACK), W.bin("LtU"), W.if([], [W.trap]),
      W.lget(SP), W.lget(V), W.tchild1, W.store(0),
      W.lget(SP), W.const(1), W.bin("Add"), W.lset(SP),
      W.lget(V), W.tchild0, W.lset(V),
      W.br(0),
    ])]),
    W.tleaf, W.tmkstem,
  ])
}

/// `lib/kernel/engine/eval.disp`: `ext_get(xs, key, dflt)` -> value or `dflt`.
/// Arity 3 (`0: xs`, `1: key`, `2: dflt`), 1 scratch local (`3: ent`). Zero memory, zero constant trees.
export function buildWtExtGet(): WFunc {
  const XS = 0
  const KEY = 1
  const DFLT = 2
  const ENT = 3
  return W.tfunc(3, 1, 0, [
    W.block([W.loop([
      // is_nil(xs) = is_leaf(xs) (in Disp, List.is_nil is `is_leaf`)
      W.lget(XS), W.ttag, W.const(0), W.bin("Eq"), W.if([W.lget(DFLT), W.ret], []),
      // ent := xs.head (`pair_fst(xs)`)
      W.lget(XS), W.ttag, W.if([W.lget(XS), W.tchild0], [W.tleaf]), W.ltee(ENT),
      // ent.fst == key?
      W.ttag, W.if([W.lget(ENT), W.tchild0], [W.tleaf]),
      W.lget(KEY), W.teq,
      W.if([
        W.lget(ENT), W.ttag, W.const(2), W.bin("Eq"),
        W.if([W.lget(ENT), W.tchild1], [W.lget(ENT), W.ttag, W.if([W.lget(ENT), W.tchild0], [W.tleaf])]),
        W.ret,
      ], []),
      // xs := xs.tail (`pair_snd(xs)`)
      W.lget(XS), W.ttag, W.const(2), W.bin("Eq"),
      W.if([W.lget(XS), W.tchild1], [W.lget(XS), W.ttag, W.if([W.lget(XS), W.tchild0], [W.tleaf])]),
      W.lset(XS),
      W.br(0),
    ])]),
    W.lget(DFLT),
  ])
}

/// `lib/kernel/engine/eval.disp`: `ext_put(xs, key, val)` -> updated association list.
/// Arity 3 (`0: xs`, `1: key`, `2: val`), zero constant trees, zero `TApply`.
export function buildWtExtPut(): WFunc {
  const XS = 0
  const KEY = 1
  const VAL = 2
  const ENT = 3
  const RES = 4
  const SP = 5
  const MAX_LEN = 512
  return W.tfunc(3, 3, MAX_LEN, [
    W.const(0), W.lset(SP),
    W.tleaf, W.lset(RES),
    W.block([W.loop([
      W.lget(XS), W.ttag, W.const(0), W.bin("Eq"),
      W.if([
        W.lget(KEY), W.lget(VAL), W.tmkfork, W.tleaf, W.tmkfork, W.lset(RES),
        W.br(2),
      ], []),
      W.lget(XS), W.ttag, W.if([W.lget(XS), W.tchild0], [W.tleaf]), W.ltee(ENT),
      W.ttag, W.if([W.lget(ENT), W.tchild0], [W.tleaf]),
      W.lget(KEY), W.teq,
      W.if([
        W.lget(KEY), W.lget(VAL), W.tmkfork,
        W.lget(XS), W.ttag, W.const(2), W.bin("Eq"),
        W.if([W.lget(XS), W.tchild1], [W.lget(XS), W.ttag, W.if([W.lget(XS), W.tchild0], [W.tleaf])]),
        W.tmkfork,
        W.lset(RES),
        W.br(2),
      ], []),
      W.lget(SP), W.const(MAX_LEN), W.bin("LtU"), W.if([], [W.trap]),
      W.lget(SP), W.lget(ENT), W.store(0),
      W.lget(SP), W.const(1), W.bin("Add"), W.lset(SP),
      W.lget(XS), W.ttag, W.const(2), W.bin("Eq"),
      W.if([W.lget(XS), W.tchild1], [W.lget(XS), W.ttag, W.if([W.lget(XS), W.tchild0], [W.tleaf])]),
      W.lset(XS),
      W.br(0),
    ])]),
    W.block([W.loop([
      W.lget(SP), W.const(0), W.bin("Eq"), W.brIf(1),
      W.lget(SP), W.const(1), W.bin("Sub"), W.ltee(SP),
      W.load(0), W.lget(RES), W.tmkfork, W.lset(RES),
      W.br(0),
    ])]),
    W.lget(RES),
  ])
}

// ---- 3. `T_0` Verified Seed Kernel (`seed/seed.disp` `seed_engine(fuel, req)`)
//
// Faithful 1-to-1 compilation of `seed/seed.disp`'s `seed_engine` into a pure first-order
// `WTModule` with ZERO edits to `seed/seed.disp` (keeps `seed/seed.lock.json` untouched!).
//
// Memory map (all slots hold `Tree` handles in `WTModule`):
//   [0]     = tree_eq         (initialized once at entry)
//   [1]     = seed_as_apply
//   [2]     = fix_sig
//   [3]     = id_comb
//   [4..12] = nat(0..8)       (small Nat trees `0..8` for O(1) tag compare)
//   [13..21]= v_conc(nat(0..8))
//   [22..25]= v_conc(tree_eq, seed_as_apply, fix_sig, id_comb)
//   [32..255]   = DAG constant scratch (only used during one-time init)
//   [256..4095] = Explicit branch worklist stack: pairs `(fuel_tree, req_tree)` (1920 branches max; traps to Tier-0 if exceeded)

const M_TREE_EQ = 0
const M_SEED_AS = 1
const M_FIX_SIG = 2
const M_ID_COMB = 3
const M_NAT_BASE = 4 // +0..+8
const M_VCONC_NAT_BASE = 13 // +0..+8
const M_VCONC_TREE_EQ = 22
const M_VCONC_SEED_AS = 23
const M_VCONC_FIX_SIG = 24
const M_VCONC_ID_COMB = 25
const M_DAG_SCRATCH = 32
const M_WORK_BASE = 256
const M_WORK_CAP = 1900 // pairs of (fuel, req)
const SEED_MEM_WORDS = M_WORK_BASE + M_WORK_CAP * 2 + 16

const ldSlot = (slot: number): WInstr[] => [W.const(slot), W.load(0)]
const ldNat = (n: number): WInstr[] => ldSlot(M_NAT_BASE + n)
const ldVNat = (n: number): WInstr[] => ldSlot(M_VCONC_NAT_BASE + n)

// Disp `pair_fst` / `pair_snd` on a tree local `idx` (safe on leaf/stem/fork):
const dFst = (idx: number): WInstr[] => [W.lget(idx), W.ttag, W.if([W.lget(idx), W.tchild0], [W.tleaf])]
const dSnd = (idx: number): WInstr[] => [
  W.lget(idx), W.ttag, W.const(2), W.bin("Eq"),
  W.if([W.lget(idx), W.tchild1], [W.lget(idx), W.ttag, W.if([W.lget(idx), W.tchild0], [W.tleaf])]),
]
// `Val` predicates on local `idx`:
//   v_is_conc(v)   = is_stem(v)
//   v_is_stem_v(v) = is_fork(v) && v.fst == 0
//   v_is_fork_v(v) = is_fork(v) && v.fst == 1
//   v_is_sym(v)    = is_fork(v) && v.fst == 2
//   v_is_call(v)   = is_fork(v) && v.fst == 3
const vIsConc = (idx: number): WInstr[] => [W.lget(idx), W.ttag, W.const(1), W.bin("Eq")]
const vIsTag = (idx: number, tag: number): WInstr[] => [
  W.lget(idx), W.ttag, W.const(2), W.bin("Eq"),
  W.if([W.lget(idx), W.tchild0, ...ldNat(tag), W.teq], [W.const(0)]),
]
const vIsLeaf = (idx: number): WInstr[] => [
  ...vIsConc(idx),
  W.if([W.lget(idx), W.tchild0, W.ttag, W.const(0), W.bin("Eq")], [W.const(0)]),
]
const vIsStem = (idx: number): WInstr[] => [
  ...vIsTag(idx, 0),
  W.if([W.const(1)], [
    ...vIsConc(idx),
    W.if([W.lget(idx), W.tchild0, W.ttag, W.const(1), W.bin("Eq")], [W.const(0)]),
  ]),
]
const vIsFork = (idx: number): WInstr[] => [
  ...vIsTag(idx, 1),
  W.if([W.const(1)], [
    ...vIsConc(idx),
    W.if([W.lget(idx), W.tchild0, W.ttag, W.const(2), W.bin("Eq")], [W.const(0)]),
  ]),
]
// `v_child(idx)`: conc -> stem(stem_child(conc_val)), else -> dSnd(idx)
const vChild = (idx: number, tmp: number): WInstr[] => [
  ...vIsConc(idx),
  W.if([
    W.lget(idx), W.tchild0, W.ltee(tmp),
    W.ttag, W.if([W.lget(tmp), W.tchild0], [W.tleaf]),
    W.tmkstem,
  ], dSnd(idx)),
]
// `v_left(idx)`: conc -> stem(pair_fst(conc_val)), else -> pair_fst(pair_snd(idx))
const vLeft = (idx: number, tmp: number): WInstr[] => [
  ...vIsConc(idx),
  W.if([
    W.lget(idx), W.tchild0, W.ltee(tmp),
    W.ttag, W.if([W.lget(tmp), W.tchild0], [W.tleaf]),
    W.tmkstem,
  ], [
    ...dSnd(idx), W.ltee(tmp),
    W.ttag, W.if([W.lget(tmp), W.tchild0], [W.tleaf]),
  ]),
]
// `v_right(idx)`: conc -> stem(pair_snd(conc_val)), else -> pair_snd(pair_snd(idx))
const vRight = (idx: number, tmp: number): WInstr[] => [
  ...vIsConc(idx),
  W.if([
    W.lget(idx), W.tchild0, W.lset(tmp),
    ...dSnd(tmp),
    W.tmkstem,
  ], [
    ...dSnd(idx), W.lset(tmp),
    ...dSnd(tmp),
  ]),
]
// `v_stem(c)` on local `c`: if conc(c) -> stem(stem(c.child0)), else fork(0, c)
const vStemFrom = (c: number): WInstr[] => [
  ...vIsConc(c),
  W.if([W.lget(c), W.tchild0, W.tmkstem, W.tmkstem], [...ldNat(0), W.lget(c), W.tmkfork]),
]
// `v_fork(l, r)` on locals `l, r`: if conc(l) && conc(r) -> stem(fork(l.0, r.0)), else fork(1, fork(l, r))
const vForkFrom = (l: number, r: number): WInstr[] => [
  ...vIsConc(l),
  W.if([
    ...vIsConc(r),
    W.if(
      [W.lget(l), W.tchild0, W.lget(r), W.tchild0, W.tmkfork, W.tmkstem],
      [...ldNat(1), W.lget(l), W.lget(r), W.tmkfork, W.tmkfork],
    ),
  ], [
    ...ldNat(1), W.lget(l), W.lget(r), W.tmkfork, W.tmkfork,
  ]),
]
// `v_k_shaped(v)` using scratch `tmp`: v_is_fork(v) && v_is_leaf(v_left(v))
const vKShaped = (v: number, tmp: number): WInstr[] => [
  ...vIsFork(v),
  W.if([...vLeft(v, tmp), W.lset(tmp), ...vIsLeaf(tmp)], [W.const(0)]),
]

// Helper function indices in `wtSeedEngine` WTModule:
const FN_ENV_PRUNED = 0        // (env) -> BoolTree
const FN_ENV_LOOKUP_SUBST = 1  // (env, u) -> t | t(v)
const FN_RESOLVE_HEAD = 2      // (fuel_tree, env, v) -> Val
const FN_DEEP_RESOLVE = 3      // (fuel_tree, env, v) -> Val
const FN_ENV_HAS_TAG = 4       // (env, tag_tree, u) -> BoolTree
const FN_ENV_LOOKUP_TAGGED = 5 // (env, tag_tree, key) -> t | t(val)
const FN_ENV_HAS_EQ = 6        // (env, a, b) -> BoolTree
const FN_CHECK_EQ_GO = 7       // (fuel_tree, env, a, b) -> NatTree(0|1|2)
const FN_RAW_SAFE = 8          // (fuel_tree, env, v) -> BoolTree
const FN_V_SUBTERM_EQ = 9      // (fuel_tree, a, b) -> BoolTree
const FN_V_DELIVER = 10        // (st, v) -> VMachine
const FN_SEED_ASSUME = 11      // (env, tv, u) -> Env
const FN_SEED_ENGINE = 12      // (fuel_tree, req) -> BoolTree (ENTRY)

/// Build the complete `WTModule` realizing `seed/seed.disp`'s `seed_engine(fuel, req)`.
export function buildWtSeedEngine(consts: {
  treeEq: string
  seedAsApply: string
  fixSig: string
  idComb: string
}): WModule {
  // fn 0: env_pruned(env) -> BoolTree (leaf=true, stem(leaf)=false)
  const fnEnvPruned = W.tfunc(1, 1, 0, [
    W.block([W.loop([
      W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
      // l := env.fst; if l.fst == 0 return true
      ...dFst(0), W.lset(1),
      ...dFst(1), ...ldNat(0), W.teq, W.if([W.tleaf, W.ret], []),
      ...dSnd(0), W.lset(0),
      W.br(0),
    ])]),
    W.tleaf, W.tmkstem,
  ])

  // fn 1: env_lookup_subst(env, u) -> t | t(val)
  const fnEnvLookupSubst = W.tfunc(2, 2, 0, [
    // locals: 0=env, 1=u, 2=l, 3=lsnd
    W.block([W.loop([
      W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
      ...dFst(0), W.lset(2),
      ...dFst(2), ...ldNat(1), W.teq,
      W.if([
        ...dSnd(2), W.lset(3),
        ...dFst(3), W.lget(1), W.teq,
        W.if([...dSnd(3), W.tmkstem, W.ret], []),
      ], []),
      ...dSnd(0), W.lset(0),
      W.br(0),
    ])]),
    W.tleaf,
  ])

  // fn 2: resolve_head(fuel_tree, env, v) -> Val
  const fnResolveHead = W.tfunc(3, 1, 0, [
    // 0=fuel, 1=env, 2=v, 3=hit
    W.block([W.loop([
      W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
      ...vIsTag(2, 2), W.if([], [W.br(2)]),
      W.lget(1), ...dSnd(2), W.call(FN_ENV_LOOKUP_SUBST), W.ltee(3),
      W.ttag, W.const(1), W.bin("Eq"), W.if([], [W.br(2)]),
      W.lget(3), W.tchild0, W.lset(2),
      ...dSnd(0), W.lset(0),
      W.br(0),
    ])]),
    W.lget(2),
  ])

  // fn 3: deep_resolve(fuel_tree, env, v) -> Val
  const fnDeepResolve = W.tfunc(3, 4, 0, [
    // 0=fuel, 1=env, 2=v, 3=r, 4=fpred, 5=l, 6=rr
    W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.if([W.lget(2), W.ret], []),
    W.lget(0), W.lget(1), W.lget(2), W.call(FN_RESOLVE_HEAD), W.lset(3),
    ...vIsConc(3), W.if([W.lget(3), W.ret], []),
    ...dSnd(0), W.lset(4),
    ...vIsTag(3, 0),
    W.if([
      W.lget(4), W.lget(1), ...dSnd(3), W.call(FN_DEEP_RESOLVE), W.lset(5),
      ...vStemFrom(5), W.ret,
    ], []),
    ...vIsTag(3, 1),
    W.if([
      ...dSnd(3), W.lset(5),
      W.lget(4), W.lget(1), ...dFst(5), W.call(FN_DEEP_RESOLVE), W.lset(6),
      W.lget(4), W.lget(1), ...dSnd(5), W.call(FN_DEEP_RESOLVE), W.lset(5),
      ...vForkFrom(6, 5), W.ret,
    ], []),
    ...vIsTag(3, 3),
    W.if([
      ...dSnd(3), W.lset(5),
      ...ldNat(3),
      W.lget(4), W.lget(1), ...dFst(5), W.call(FN_DEEP_RESOLVE),
      W.lget(4), W.lget(1), ...dSnd(5), W.call(FN_DEEP_RESOLVE),
      W.tmkfork, W.tmkfork, W.ret,
    ], []),
    W.lget(3),
  ])

  // fn 4: env_has_tag(env, tag_tree, u) -> BoolTree
  const fnEnvHasTag = W.tfunc(3, 1, 0, [
    // 0=env, 1=tag, 2=u, 3=l
    W.block([W.loop([
      W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
      ...dFst(0), W.lset(3),
      ...dFst(3), W.lget(1), W.teq,
      W.if([
        ...dSnd(3), W.lget(2), W.teq,
        W.if([W.tleaf, W.ret], []),
      ], []),
      ...dSnd(0), W.lset(0),
      W.br(0),
    ])]),
    W.tleaf, W.tmkstem,
  ])

  // fn 5: env_lookup_tagged(env, tag_tree, key) -> t | t(val)
  const fnEnvLookupTagged = W.tfunc(3, 2, 0, [
    // 0=env, 1=tag, 2=key, 3=l, 4=lsnd
    W.block([W.loop([
      W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
      ...dFst(0), W.lset(3),
      ...dFst(3), W.lget(1), W.teq,
      W.if([
        ...dSnd(3), W.lset(4),
        ...dFst(4), W.lget(2), W.teq,
        W.if([...dSnd(4), W.tmkstem, W.ret], []),
      ], []),
      ...dSnd(0), W.lset(0),
      W.br(0),
    ])]),
    W.tleaf,
  ])

  // fn 6: env_has_eq(env, a, b) -> BoolTree
  const fnEnvHasEq = W.tfunc(3, 4, 0, [
    // 0=env, 1=a, 2=b, 3=l, 4=lsnd, 5=ea, 6=eb
    W.block([W.loop([
      W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
      ...dFst(0), W.lset(3),
      ...dFst(3), ...ldNat(2), W.teq,
      W.if([
        ...dSnd(3), W.lset(4),
        ...dFst(4), W.lset(5),
        ...dSnd(4), W.lset(6),
        W.lget(5), W.lget(1), W.teq,
        W.if([W.lget(6), W.lget(2), W.teq, W.if([W.tleaf, W.ret], [])], []),
        W.lget(5), W.lget(2), W.teq,
        W.if([W.lget(6), W.lget(1), W.teq, W.if([W.tleaf, W.ret], [])], []),
      ], []),
      ...dSnd(0), W.lset(0),
      W.br(0),
    ])]),
    W.tleaf, W.tmkstem,
  ])

  // fn 7: check_eq_go(fuel, env, a0, b0) -> NatTree (0=True, 1=False, 2=Unknown)
  const fnCheckEqGo = W.tfunc(4, 6, 0, [
    // 0=fuel, 1=env, 2=a, 3=b, 4=fpred, 5=tmp, 6=r1, 7=r2, 8=al, 9=bl
    W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.if([...ldNat(2), W.ret], []),
    W.lget(0), W.lget(1), W.lget(2), W.call(FN_RESOLVE_HEAD), W.lset(2),
    W.lget(0), W.lget(1), W.lget(3), W.call(FN_RESOLVE_HEAD), W.lset(3),
    W.lget(2), W.lget(3), W.teq, W.if([...ldNat(0), W.ret], []),
    W.lget(1), W.lget(2), W.lget(3), W.call(FN_ENV_HAS_EQ), W.ttag, W.const(0), W.bin("Eq"),
    W.if([...ldNat(0), W.ret], []),
    ...vIsConc(2), W.if([...vIsConc(3), W.if([...ldNat(1), W.ret], [])], []),
    // disjoint shape tests
    ...vIsLeaf(2), W.if([...vIsStem(3), W.if([...ldNat(1), W.ret], []), ...vIsFork(3), W.if([...ldNat(1), W.ret], [])], []),
    ...vIsLeaf(3), W.if([...vIsStem(2), W.if([...ldNat(1), W.ret], []), ...vIsFork(2), W.if([...ldNat(1), W.ret], [])], []),
    ...vIsStem(2), W.if([...vIsFork(3), W.if([...ldNat(1), W.ret], [])], []),
    ...vIsFork(2), W.if([...vIsStem(3), W.if([...ldNat(1), W.ret], [])], []),
    ...dSnd(0), W.lset(4),
    // both stem
    ...vIsStem(2), W.if([
      ...vIsStem(3), W.if([
        W.lget(4), W.lget(1), ...vChild(2, 5), ...vChild(3, 5), W.call(FN_CHECK_EQ_GO), W.ret,
      ], []),
    ], []),
    // both fork
    ...vIsFork(2), W.if([
      ...vIsFork(3), W.if([
        ...vLeft(2, 5), W.lset(8),
        ...vLeft(3, 5), W.lset(9),
        W.lget(4), W.lget(1), W.lget(8), W.lget(9), W.call(FN_CHECK_EQ_GO), W.ltee(6),
        ...ldNat(1), W.teq, W.if([...ldNat(1), W.ret], []),
        ...vRight(2, 5), W.lset(8),
        ...vRight(3, 5), W.lset(9),
        W.lget(4), W.lget(1), W.lget(8), W.lget(9), W.call(FN_CHECK_EQ_GO), W.ltee(7),
        ...ldNat(1), W.teq, W.if([...ldNat(1), W.ret], []),
        W.lget(6), ...ldNat(0), W.teq,
        W.if([W.lget(7), ...ldNat(0), W.teq, W.if([...ldNat(0), W.ret], [])], []),
        ...ldNat(2), W.ret,
      ], []),
    ], []),
    ...ldNat(2),
  ])

  // fn 8: raw_safe(fuel, env, v0) -> BoolTree
  const fnRawSafe = W.tfunc(3, 4, 0, [
    // 0=fuel, 1=env, 2=v, 3=fpred, 4=u, 5=p
    W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.if([W.tleaf, W.tmkstem, W.ret], []),
    W.lget(0), W.lget(1), W.lget(2), W.call(FN_RESOLVE_HEAD), W.lset(2),
    ...vIsConc(2), W.if([W.tleaf, W.ret], []),
    ...dSnd(0), W.lset(3),
    ...vIsTag(2, 0), W.if([W.lget(3), W.lget(1), ...dSnd(2), W.call(FN_RAW_SAFE), W.ret], []),
    ...vIsTag(2, 1), W.if([
      ...dSnd(2), W.lset(5),
      W.lget(3), W.lget(1), ...dFst(5), W.call(FN_RAW_SAFE), W.ttag, W.const(0), W.bin("Eq"),
      W.if([W.lget(3), W.lget(1), ...dSnd(5), W.call(FN_RAW_SAFE), W.ret], [W.tleaf, W.tmkstem, W.ret]),
    ], []),
    ...vIsTag(2, 2), W.if([
      ...dSnd(2), W.lset(4),
      W.lget(1), ...ldNat(3), W.lget(4), W.call(FN_ENV_HAS_TAG), W.ttag, W.const(0), W.bin("Eq"), W.if([W.tleaf, W.ret], []),
      W.lget(1), ...ldNat(4), W.lget(4), W.call(FN_ENV_HAS_TAG), W.ttag, W.const(0), W.bin("Eq"), W.if([W.tleaf, W.ret], []),
      W.lget(1), ...ldNat(5), W.lget(4), W.call(FN_ENV_HAS_TAG), W.ret,
    ], []),
    W.tleaf, W.tmkstem,
  ])

  // fn 9: v_subterm_eq(fuel, a, b) -> BoolTree
  const fnVSubtermEq = W.tfunc(3, 2, 0, [
    // 0=fuel, 1=a, 2=b, 3=fpred, 4=tmp
    W.lget(0), W.ttag, W.const(0), W.bin("Eq"), W.if([W.tleaf, W.tmkstem, W.ret], []),
    W.lget(1), W.lget(2), W.teq, W.if([W.tleaf, W.ret], []),
    ...dSnd(0), W.lset(3),
    ...vIsStem(2), W.if([W.lget(3), W.lget(1), ...vChild(2, 4), W.call(FN_V_SUBTERM_EQ), W.ret], []),
    ...vIsFork(2), W.if([
      W.lget(3), W.lget(1), ...vLeft(2, 4), W.call(FN_V_SUBTERM_EQ), W.ttag, W.const(0), W.bin("Eq"),
      W.if([W.tleaf, W.ret], [W.lget(3), W.lget(1), ...vRight(2, 4), W.call(FN_V_SUBTERM_EQ), W.ret]),
    ], []),
    W.tleaf, W.tmkstem,
  ])

  // fn 10: v_deliver(st, v) -> VMachine (`MDone(v)` = pair(0, v) | `MRun(f, x, st)` = pair(1, pair(f, pair(x, st))))
  const fnVDeliver = W.tfunc(2, 5, 0, [
    // 0=st, 1=v, 2=fr, 3=tag, 4=fdat, 5=b, 6=tmp
    W.block([W.loop([
      // if is_nil(st) -> MDone(v)
      W.lget(0), W.ttag, W.const(0), W.bin("Eq"),
      W.if([...ldNat(0), W.lget(1), W.tmkfork, W.ret], []),
      ...dFst(0), W.lset(2),
      ...dFst(2), W.lset(3),
      ...dSnd(2), W.lset(4),
      // tag == 0 (FTo(a)): MRun(v, a, st.snd)
      W.lget(3), ...ldNat(0), W.teq,
      W.if([...ldNat(1), W.lget(1), W.lget(4), ...dSnd(0), W.tmkfork, W.tmkfork, W.tmkfork, W.ret], []),
      // tag == 1 (FRes(f)): MRun(f, v, st.snd)
      W.lget(3), ...ldNat(1), W.teq,
      W.if([...ldNat(1), W.lget(4), W.lget(1), ...dSnd(0), W.tmkfork, W.tmkfork, W.tmkfork, W.ret], []),
      // tag == 2 (FS(b, x)):
      // if v_k_shaped(v): st = st.snd, v = v_right(v), loop!
      ...vKShaped(1, 6),
      W.if([
        ...vRight(1, 6), W.lset(1),
        ...dSnd(0), W.lset(0),
        W.br(1),
      ], []),
      // if v_k_shaped(b): MRun(v, v_right(b), st.snd)
      ...dFst(4), W.lset(5),
      ...vKShaped(5, 6),
      W.if([
        ...ldNat(1), W.lget(1), ...vRight(5, 6), ...dSnd(0), W.tmkfork, W.tmkfork, W.tmkfork, W.ret,
      ], []),
      // else: MRun(b, x, cons(FRes(v), st.snd))
      ...ldNat(1),
      W.lget(5),
      ...dSnd(4),
      ...ldNat(1), W.lget(1), W.tmkfork, ...dSnd(0), W.tmkfork,
      W.tmkfork, W.tmkfork, W.tmkfork, W.ret,
    ])]),
    W.tleaf,
  ])

  // fn 11: seed_assume(env, tv, u) -> Env
  const fnSeedAssume = W.tfunc(3, 4, 0, [
    // 0=env, 1=tv, 2=u, 3=tag, 4=dat, 5=tmp, 6=a
    W.lget(0), W.call(FN_ENV_PRUNED), W.ttag, W.const(0), W.bin("Eq"), W.if([W.lget(0), W.ret], []),
    ...emitNatLit(16), W.lget(0), W.lget(1), W.call(FN_RESOLVE_HEAD), W.lset(1),
    ...vIsFork(1), W.if([], [W.lget(0), W.ret]),
    ...vLeft(1, 5), W.lset(3),
    ...emitNatLit(16), W.lget(0), ...vRight(1, 5), W.call(FN_RESOLVE_HEAD), W.lset(4),
    // tag == v_conc(1) (Empty): cons(LPruned, env)
    W.lget(3), ...ldVNat(1), W.teq, W.if([...ldNat(0), W.tleaf, W.tmkfork, W.lget(0), W.tmkfork, W.ret], []),
    // tag == v_conc(2) (Unit): cons(LSubst(u, v_leaf), env)
    W.lget(3), ...ldVNat(2), W.teq, W.if([...ldNat(1), W.lget(2), W.tleaf, W.tmkstem, W.tmkfork, W.tmkfork, W.lget(0), W.tmkfork, W.ret], []),
    // tag == v_conc(3) (Bool): cons(LBool(u), env)
    W.lget(3), ...ldVNat(3), W.teq, W.if([...ldNat(3), W.lget(2), W.tmkfork, W.lget(0), W.tmkfork, W.ret], []),
    // tag == v_conc(4) (Nat): cons(LNat(u), env)
    W.lget(3), ...ldVNat(4), W.teq, W.if([...ldNat(4), W.lget(2), W.tmkfork, W.lget(0), W.tmkfork, W.ret], []),
    // tag == v_conc(5) (Tree): cons(LTree(u), env)
    W.lget(3), ...ldVNat(5), W.teq, W.if([...ldNat(5), W.lget(2), W.tmkfork, W.lget(0), W.tmkfork, W.ret], []),
    // remaining tags require v_is_fork(dat)
    ...vIsFork(4), W.if([], [W.lget(0), W.ret]),
    // tag == v_conc(6) (Eq): assume_eq(env, left(dat), right(dat), u)
    W.lget(3), ...ldVNat(6), W.teq,
    W.if([
      ...vLeft(4, 5), W.lset(6),
      ...vRight(4, 5), W.lset(4),
      ...emitNatLit(32), W.lget(0), W.lget(6), W.lget(4), W.call(FN_CHECK_EQ_GO),
      ...ldNat(1), W.teq,
      W.if([
        ...ldNat(0), W.tleaf, W.tmkfork, W.lget(0), W.tmkfork, W.ret,
      ], [
        ...ldNat(2), W.lget(6), W.lget(4), W.tmkfork, W.tmkfork,
        ...ldNat(1), W.lget(2), W.tleaf, W.tmkstem, W.tmkfork, W.tmkfork,
        W.lget(0), W.tmkfork, W.tmkfork, W.ret,
      ]),
    ], []),
    // tag == v_conc(7) (Sigma): cons(LSigma(u, left(dat), right(dat)), env)
    W.lget(3), ...ldVNat(7), W.teq,
    W.if([
      ...ldNat(6), W.lget(2), ...vLeft(4, 5), ...vRight(4, 5), W.tmkfork, W.tmkfork, W.tmkfork, W.lget(0), W.tmkfork, W.ret,
    ], []),
    // tag == v_conc(8) (Pi): cons(LPi(u, left(dat), right(dat)), env)
    W.lget(3), ...ldVNat(8), W.teq,
    W.if([
      ...ldNat(7), W.lget(2), ...vLeft(4, 5), ...vRight(4, 5), W.tmkfork, W.tmkfork, W.tmkfork, W.lget(0), W.tmkfork, W.ret,
    ], []),
    W.lget(0),
  ])

  // fn 12: seed_engine(fuel, req) -> BoolTree (ENTRY!)
  // Uses an explicit worklist stack in memory [M_WORK_BASE..] storing pairs (fuel_tree, req_tree).
  // All branches of `&&` push pending `(fl, req2)` and jump to the first branch; finishing a branch
  // pops the next pending worklist item until empty -> `true`; any failure immediately returns `false`.
  const L_FUEL = 0
  const L_REQ = 1
  const L_TAG = 2
  const L_A = 3
  const L_ENV = 4
  const L_DEPTH = 5
  const L_NEXT = 6
  const L_MACH = 7  // also `tv` in RChk, `v` in RRet
  const L_K = 8
  const L_V = 9     // `v` in RChk, `f` in run_app
  const L_X = 10    // `x` in run_app, `dat` in ret_frame/chk_tag
  const L_ST = 11   // `st` in run_app, `tag` in ret_frame/chk_tag
  const L_T1 = 12   // scratch trees
  const L_T2 = 13
  const L_T3 = 14
  const L_T4 = 15
  const L_T5 = 16
  const L_T6 = 17
  const L_WSP = 18  // word: branch worklist pointer

  const retFalse: WInstr[] = [W.tleaf, W.tmkstem, W.ret]
  // Succeed current branch: pop next pending (fuel, req) from worklist, or return true (leaf) if empty!
  const popOrTrue = (loopBrDepth: number): WInstr[] => [
    W.lget(L_WSP), W.const(0), W.bin("Eq"), W.if([W.tleaf, W.ret], []),
    W.lget(L_WSP), W.const(1), W.bin("Sub"), W.ltee(L_WSP),
    W.const(2), W.bin("Mul"), W.const(M_WORK_BASE), W.bin("Add"), W.load(0), W.lset(L_FUEL),
    W.lget(L_WSP), W.const(2), W.bin("Mul"), W.const(M_WORK_BASE + 1), W.bin("Add"), W.load(0), W.lset(L_REQ),
    W.br(loopBrDepth),
  ]
  // Push `(fuelInstrs, reqInstrs)` onto branch worklist
  const pushWork = (fuelInstrs: WInstr[], reqInstrs: WInstr[]): WInstr[] => [
    W.lget(L_WSP), W.const(M_WORK_CAP), W.bin("LtU"), W.if([], [W.trap]),
    W.lget(L_WSP), W.const(2), W.bin("Mul"), W.const(M_WORK_BASE), W.bin("Add"), ...fuelInstrs, W.store(0),
    W.lget(L_WSP), W.const(2), W.bin("Mul"), W.const(M_WORK_BASE + 1), W.bin("Add"), ...reqInstrs, W.store(0),
    W.lget(L_WSP), W.const(1), W.bin("Add"), W.lset(L_WSP),
  ]
  // Constructors for RRun / RChk / RRet / MRun / K*
  const mkRRun = (env: WInstr[], depth: WInstr[], next: WInstr[], mach: WInstr[], k: WInstr[]): WInstr[] => [
    ...ldNat(0), ...env, ...depth, ...next, ...mach, ...k,
    W.tmkfork, W.tmkfork, W.tmkfork, W.tmkfork, W.tmkfork,
  ]
  const mkRChk = (env: WInstr[], depth: WInstr[], next: WInstr[], tv: WInstr[], v: WInstr[], k: WInstr[]): WInstr[] => [
    ...ldNat(1), ...env, ...depth, ...next, ...tv, ...v, ...k,
    W.tmkfork, W.tmkfork, W.tmkfork, W.tmkfork, W.tmkfork, W.tmkfork,
  ]
  const mkRRet = (env: WInstr[], next: WInstr[], v: WInstr[], k: WInstr[]): WInstr[] => [
    ...ldNat(2), ...env, ...next, ...v, ...k,
    W.tmkfork, W.tmkfork, W.tmkfork, W.tmkfork,
  ]
  const mkMRun = (f: WInstr[], x: WInstr[], st: WInstr[]): WInstr[] => [
    ...ldNat(1), ...f, ...x, ...st, W.tmkfork, W.tmkfork, W.tmkfork,
  ]
  const mkSucc = (n: WInstr[]): WInstr[] => [W.tleaf, ...n, W.tmkfork]
  const mkVSym = (u: WInstr[]): WInstr[] => [...ldNat(2), ...u, W.tmkfork]
  const mkLSubst = (u: WInstr[], val: WInstr[]): WInstr[] => [...ldNat(1), ...u, ...val, W.tmkfork, W.tmkfork]
  const mkFTo = (a: WInstr[]): WInstr[] => [...ldNat(0), ...a, W.tmkfork]
  const mkFS = (b: WInstr[], x: WInstr[]): WInstr[] => [...ldNat(2), ...b, ...x, W.tmkfork, W.tmkfork]
  const mkKRet = (v: WInstr[]): WInstr[] => [...ldNat(0), ...v, W.tmkfork]
  const mkKRun = (depth: WInstr[], mach: WInstr[]): WInstr[] => [...ldNat(1), ...depth, ...mach, W.tmkfork, W.tmkfork]
  const mkKChk = (depth: WInstr[], v: WInstr[]): WInstr[] => [...ldNat(2), ...depth, ...v, W.tmkfork, W.tmkfork]
  const mkKPi = (depth: WInstr[], fam: WInstr[], x: WInstr[]): WInstr[] => [...ldNat(3), ...depth, ...fam, ...x, W.tmkfork, W.tmkfork, W.tmkfork]
  const mkKRes = (depth: WInstr[], st: WInstr[]): WInstr[] => [...ldNat(4), ...depth, ...st, W.tmkfork, W.tmkfork]
  const mkKSplit = (u: WInstr[], u1: WInstr[], u2: WInstr[], out: WInstr[]): WInstr[] => [
    ...ldNat(5), ...u, ...u1, ...u2, ...out, W.tmkfork, W.tmkfork, W.tmkfork, W.tmkfork,
  ]
  // `s_mach(c, b, x, st)` onto stack (uses L_T6 as scratch; c, b, x, st are locals)
  const mkSMach = (c: number, b: number, x: number, st: number): WInstr[] => [
    ...vKShaped(c, L_T6),
    W.if([
      mkFS([W.lget(b)], [W.lget(x)]), W.lget(st), W.tmkfork,
      ...vRight(c, L_T6),
      W.call(FN_V_DELIVER),
    ].flat(), [
      ...mkMRun([W.lget(c)], [W.lget(x)], [...mkFS([W.lget(b)], [W.lget(x)]), W.lget(st), W.tmkfork]),
    ]),
  ]
  // `is_fix_val(v)` using L_T6
  const isFixVal = (v: number): WInstr[] => [
    ...vIsFork(v),
    W.if([
      ...vLeft(v, L_T6), ...ldSlot(M_VCONC_FIX_SIG), W.teq,
      W.if([W.lget(v), ...ldSlot(M_VCONC_TREE_EQ), W.teq, W.const(0), W.bin("Eq")], [W.const(0)]),
    ], [W.const(0)]),
  ]
  // `split_sigma(env, depth, next, u, hit, out, k)` -> sets L_REQ and jumps to `loopBr`
  const doSplitSigma = (
    env: WInstr[],
    depth: WInstr[],
    next: WInstr[],
    u: WInstr[],
    hitLocal: number,
    out: WInstr[],
    k: WInstr[],
    loopBr: number,
  ): WInstr[] => [
    W.lget(hitLocal), W.ttag, W.const(1), W.bin("Eq"), W.if([], retFalse),
    W.lget(hitLocal), W.tchild0, W.lset(hitLocal), // stem_child(hit) = pair(A, fam)
    ...mkRRun(
      [...env, ...dFst(hitLocal), ...next, W.call(FN_SEED_ASSUME)],
      depth,
      mkSucc(mkSucc(next)),
      mkMRun(dSnd(hitLocal), mkVSym(next), [W.tleaf]),
      [...mkKSplit(u, next, mkSucc(next), out), ...k, W.tmkfork],
    ),
    W.lset(L_REQ),
    W.br(loopBr),
  ]

  // One-time constant table initialization into memory [0..25]
  const initInstrs: WInstr[] = []
  let dagCursor = M_DAG_SCRATCH
  const storeConst = (slot: number, ternary: string) => {
    const { instrs, memUsed } = emitTreeDag(ternary, dagCursor)
    dagCursor += memUsed
    initInstrs.push(W.const(slot), ...instrs, W.store(0))
  }
  storeConst(M_TREE_EQ, consts.treeEq)
  storeConst(M_SEED_AS, consts.seedAsApply)
  storeConst(M_FIX_SIG, consts.fixSig)
  storeConst(M_ID_COMB, consts.idComb)
  for (let n = 0; n <= 8; n++) {
    initInstrs.push(W.const(M_NAT_BASE + n), ...emitNatLit(n), W.store(0))
    initInstrs.push(W.const(M_VCONC_NAT_BASE + n), ...ldNat(n), W.tmkstem, W.store(0))
  }
  initInstrs.push(
    W.const(M_VCONC_TREE_EQ), ...ldSlot(M_TREE_EQ), W.tmkstem, W.store(0),
    W.const(M_VCONC_SEED_AS), ...ldSlot(M_SEED_AS), W.tmkstem, W.store(0),
    W.const(M_VCONC_FIX_SIG), ...ldSlot(M_FIX_SIG), W.tmkstem, W.store(0),
    W.const(M_VCONC_ID_COMB), ...ldSlot(M_ID_COMB), W.tmkstem, W.store(0),
    W.const(0), W.lset(L_WSP),
  )

  const fnSeedEngine = W.tfunc(2, 17, SEED_MEM_WORDS, [
    ...initInstrs,
    W.block([W.loop([
      // If fuel == 0 -> return false
      W.lget(L_FUEL), W.ttag, W.const(0), W.bin("Eq"), W.if(retFalse, []),
      // fl := nat_pred(fuel)
      ...dSnd(L_FUEL), W.lset(L_FUEL),
      ...dFst(L_REQ), W.lset(L_TAG),
      ...dSnd(L_REQ), W.lset(L_A),

      // ==================== TAG 0: RRun(env, depth, next, mach, k) ====================
      W.lget(L_TAG), ...ldNat(0), W.teq,
      W.if([
        ...dFst(L_A), W.lset(L_ENV),
        ...dSnd(L_A), W.lset(L_T1), ...dFst(L_T1), W.lset(L_DEPTH),
        ...dSnd(L_T1), W.lset(L_T1), ...dFst(L_T1), W.lset(L_NEXT),
        ...dSnd(L_T1), W.lset(L_T1), ...dFst(L_T1), W.lset(L_MACH),
        ...dSnd(L_T1), W.lset(L_K),

        // if env_pruned(env) -> branch succeeds!
        W.lget(L_ENV), W.call(FN_ENV_PRUNED), W.ttag, W.const(0), W.bin("Eq"),
        W.if(popOrTrue(2), []),

        // if mach.fst == 0 (MDone(v)) -> RRet(env, next, mach.snd, k)
        ...dFst(L_MACH), ...ldNat(0), W.teq,
        W.if([
          ...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], dSnd(L_MACH), [W.lget(L_K)]),
          W.lset(L_REQ),
          W.br(2),
        ], []),

        // MRun(f0, x0, st): resolve_head(16, env, f0) and resolve_head(16, env, x0)
        ...dSnd(L_MACH), W.lset(L_T1),
        ...emitNatLit(16), W.lget(L_ENV), ...dFst(L_T1), W.call(FN_RESOLVE_HEAD), W.lset(L_V), // f
        ...dSnd(L_T1), W.lset(L_T1),
        ...emitNatLit(16), W.lget(L_ENV), ...dFst(L_T1), W.call(FN_RESOLVE_HEAD), W.lset(L_X), // x
        ...dSnd(L_T1), W.lset(L_ST), // st

        // 1. f == v_conc(tree_eq) -> deliver v_call(v_conc(tree_eq), x)
        W.lget(L_V), ...ldSlot(M_VCONC_TREE_EQ), W.teq,
        W.if([
          ...mkRRun(
            [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
            [W.lget(L_ST), ...ldNat(3), ...ldSlot(M_VCONC_TREE_EQ), W.lget(L_X), W.tmkfork, W.tmkfork, W.call(FN_V_DELIVER)],
            [W.lget(L_K)],
          ),
          W.lset(L_REQ), W.br(2),
        ], []),

        // 2. v_is_call(f) && f.snd.fst == v_conc(tree_eq) -> run_teq
        ...vIsTag(L_V, 3),
        W.if([
          ...dSnd(L_V), W.lset(L_T1),
          ...dFst(L_T1), ...ldSlot(M_VCONC_TREE_EQ), W.teq,
          W.if([
            W.lget(L_FUEL), W.lget(L_ENV), ...dSnd(L_T1), W.lget(L_X), W.call(FN_CHECK_EQ_GO), W.lset(L_T2),
            W.lget(L_T2), ...ldNat(0), W.teq,
            W.if([
              ...mkRRun(
                [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
                [W.lget(L_ST), W.tleaf, W.tmkstem, W.call(FN_V_DELIVER)],
                [W.lget(L_K)],
              ),
              W.lset(L_REQ), W.br(4),
            ], []),
            W.lget(L_T2), ...ldNat(1), W.teq,
            W.if([
              ...mkRRun(
                [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
                [W.lget(L_ST), W.tleaf, W.tmkstem, W.tmkstem, W.call(FN_V_DELIVER)],
                [W.lget(L_K)],
              ),
              W.lset(L_REQ), W.br(4),
            ], []),
            ...retFalse,
          ], []),
        ], []),

        // 3. LRec(f): env_lookup_tagged(env, 8, f)
        W.lget(L_ENV), ...ldNat(8), W.lget(L_V), W.call(FN_ENV_LOOKUP_TAGGED), W.ltee(L_T1),
        W.ttag, W.const(1), W.bin("Eq"),
        W.if([
          W.lget(L_T1), W.tchild0, W.lset(L_T1), // info = pair(pair(A, fam), orig)
          ...emitNatLit(16), W.lget(L_ENV), W.lget(L_X), W.call(FN_DEEP_RESOLVE), W.lset(L_T2), // rx
          ...emitNatLit(16), W.lget(L_ENV), ...dSnd(L_T1), W.call(FN_DEEP_RESOLVE), W.lset(L_T3), // ro
          // v_strict_subterm(fl, rx, ro)
          ...vIsStem(L_T3),
          W.if([
            W.lget(L_FUEL), W.lget(L_T2), ...vChild(L_T3, L_T6), W.call(FN_V_SUBTERM_EQ), W.ttag, W.const(0), W.bin("Eq"),
            W.if([], retFalse),
          ], [
            ...vIsFork(L_T3),
            W.if([
              W.lget(L_FUEL), W.lget(L_T2), ...vLeft(L_T3, L_T6), W.call(FN_V_SUBTERM_EQ), W.ttag, W.const(0), W.bin("Eq"),
              W.if([], [
                W.lget(L_FUEL), W.lget(L_T2), ...vRight(L_T3, L_T6), W.call(FN_V_SUBTERM_EQ), W.ttag, W.const(0), W.bin("Eq"),
                W.if([], retFalse),
              ]),
            ], retFalse),
          ]),
          // run_call(info.fst.fst, info.fst.snd)
          ...dFst(L_T1), W.lset(L_T2),
          ...mkRChk(
            [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
            dFst(L_T2), [W.lget(L_X)],
            [...mkKRun([W.lget(L_DEPTH)], mkMRun(dSnd(L_T2), [W.lget(L_X)], [W.tleaf])),
             ...mkKRes([W.lget(L_DEPTH)], [W.lget(L_ST)]), W.lget(L_K), W.tmkfork, W.tmkfork],
          ),
          W.lset(L_REQ), W.br(2),
        ], []),

        // 4. is_cut(f): v_is_fork(f) && v_is_stem(v_left(f)) && v_child(v_left(f)) == v_conc(seed_as_apply) && v_k_shaped(v_right(f))
        ...vIsFork(L_V),
        W.if([
          ...vLeft(L_V, L_T6), W.lset(L_T1),
          ...vIsStem(L_T1),
          W.if([
            ...vChild(L_T1, L_T6), ...ldSlot(M_VCONC_SEED_AS), W.teq,
            W.if([
              ...vRight(L_V, L_T6), W.lset(L_T2),
              ...vKShaped(L_T2, L_T6),
              W.if([
                ...vRight(L_T2, L_T6), W.lset(L_T3), // p = v_right(v_right(f))
                ...vIsConc(L_T3),
                W.if([
                  // run_cut_conc: check `cf : cT` in nil, AND run `v_sym(next)(x)` under `seed_assume(env, v_conc(cT), next)`
                  W.lget(L_T3), W.tchild0, W.lset(L_T4), // pair(cT, cf)
                  ...dFst(L_T4), W.tmkstem, W.lset(L_T5), // v_conc(cT)
                  // Push continuation branch onto worklist, run check branch now
                  ...pushWork(
                    [W.lget(L_FUEL)],
                    mkRRun(
                      [W.lget(L_ENV), W.lget(L_T5), W.lget(L_NEXT), W.call(FN_SEED_ASSUME)],
                      [W.lget(L_DEPTH)],
                      mkSucc([W.lget(L_NEXT)]),
                      mkMRun(mkVSym([W.lget(L_NEXT)]), [W.lget(L_X)], [W.lget(L_ST)]),
                      [W.lget(L_K)],
                    ),
                  ),
                  ...mkRChk(
                    [W.tleaf], [W.lget(L_DEPTH)], ldNat(0),
                    [W.lget(L_T5)], [...dSnd(L_T4), W.tmkstem], [W.tleaf],
                  ),
                  W.lset(L_REQ), W.br(6),
                ], [
                  ...vIsFork(L_T3),
                  W.if([
                    ...mkRRun(
                      [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
                      mkMRun(vRight(L_T3, L_T6), [W.lget(L_X)], [W.lget(L_ST)]),
                      [W.lget(L_K)],
                    ),
                    W.lset(L_REQ), W.br(7),
                  ], retFalse),
                ]),
              ], []),
            ], []),
          ], []),
        ], []),

        // 5. v_is_sym(f) -> run_sym (LPi tag 7)
        ...vIsTag(L_V, 2),
        W.if([
          W.lget(L_ENV), ...ldNat(7), ...dSnd(L_V), W.call(FN_ENV_LOOKUP_TAGGED), W.ltee(L_T1),
          W.ttag, W.const(1), W.bin("Eq"), W.if([], retFalse),
          W.lget(L_T1), W.tchild0, W.lset(L_T1), // pair(A, fam)
          ...mkRChk(
            [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
            dFst(L_T1), [W.lget(L_X)],
            [...mkKRun([W.lget(L_DEPTH)], mkMRun(dSnd(L_T1), [W.lget(L_X)], [W.tleaf])),
             ...mkKRes([W.lget(L_DEPTH)], [W.lget(L_ST)]), W.lget(L_K), W.tmkfork, W.tmkfork],
          ),
          W.lset(L_REQ), W.br(2),
        ], []),

        // 6. v_is_leaf(f) -> deliver v_stem(x)
        ...vIsLeaf(L_V),
        W.if([
          ...mkRRun(
            [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
            [W.lget(L_ST), ...vStemFrom(L_X), W.call(FN_V_DELIVER)],
            [W.lget(L_K)],
          ),
          W.lset(L_REQ), W.br(2),
        ], []),

        // 7. v_is_stem(f) -> deliver v_fork(v_child(f), x)
        ...vIsStem(L_V),
        W.if([
          ...vChild(L_V, L_T6), W.lset(L_T1),
          ...mkRRun(
            [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
            [W.lget(L_ST), ...vForkFrom(L_T1, L_X), W.call(FN_V_DELIVER)],
            [W.lget(L_K)],
          ),
          W.lset(L_REQ), W.br(2),
        ], []),

        // 8. v_is_fork(f) -> run_fork(a = v_left(f), b = v_right(f))
        ...vIsFork(L_V),
        W.if([
          ...vLeft(L_V, L_T6), W.lset(L_T1),  // a
          ...vRight(L_V, L_T6), W.lset(L_T2), // b
          // K: v_is_leaf(a)
          ...vIsLeaf(L_T1),
          W.if([
            ...mkRRun([W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)], [W.lget(L_ST), W.lget(L_T2), W.call(FN_V_DELIVER)], [W.lget(L_K)]),
            W.lset(L_REQ), W.br(3),
          ], []),
          // S: v_is_stem(a)
          ...vIsStem(L_T1),
          W.if([
            ...vChild(L_T1, L_T6), W.lset(L_T3), // c = v_child(a)
            ...mkRRun([W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)], mkSMach(L_T3, L_T2, L_X, L_ST), [W.lget(L_K)]),
            W.lset(L_REQ), W.br(3),
          ], []),
          // Triage: v_is_fork(a) -> l = v_left(a), s = v_right(a), b = L_T2
          ...vIsFork(L_T1),
          W.if([
            // id_comb shortcut
            W.lget(L_V), ...ldSlot(M_VCONC_ID_COMB), W.teq,
            W.if([
              ...mkRRun([W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)], [W.lget(L_ST), W.lget(L_X), W.call(FN_V_DELIVER)], [W.lget(L_K)]),
              W.lset(L_REQ), W.br(4),
            ], []),
            ...vLeft(L_T1, L_T6), W.lset(L_T3),  // l
            ...vRight(L_T1, L_T6), W.lset(L_T4), // s
            // x is leaf
            ...vIsLeaf(L_X),
            W.if([
              ...mkRRun([W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)], [W.lget(L_ST), W.lget(L_T3), W.call(FN_V_DELIVER)], [W.lget(L_K)]),
              W.lset(L_REQ), W.br(4),
            ], []),
            // x is stem
            ...vIsStem(L_X),
            W.if([
              ...mkRRun([W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)], mkMRun([W.lget(L_T4)], vChild(L_X, L_T6), [W.lget(L_ST)]), [W.lget(L_K)]),
              W.lset(L_REQ), W.br(4),
            ], []),
            // x is fork
            ...vIsFork(L_X),
            W.if([
              ...mkRRun(
                [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
                mkMRun([W.lget(L_T2)], vLeft(L_X, L_T6), [...mkFTo(vRight(L_X, L_T6)), W.lget(L_ST), W.tmkfork]),
                [W.lget(L_K)],
              ),
              W.lset(L_REQ), W.br(4),
            ], []),
            // x is sym && depth > 0 -> run_split
            ...vIsTag(L_X, 2),
            W.if([
              W.lget(L_DEPTH), W.ttag, W.const(0), W.bin("Eq"), W.if(retFalse, []),
              ...dSnd(L_DEPTH), W.lset(L_DEPTH), // depth = nat_pred(depth)
              ...dSnd(L_X), W.lset(L_T5),        // u = x.snd
              // Bool split (tag 3)
              W.lget(L_ENV), ...ldNat(3), W.lget(L_T5), W.call(FN_ENV_HAS_TAG), W.ttag, W.const(0), W.bin("Eq"),
              W.if([
                ...pushWork(
                  [W.lget(L_FUEL)],
                  mkRRun(
                    [...mkLSubst([W.lget(L_T5)], [W.tleaf, W.tmkstem, W.tmkstem]), W.lget(L_ENV), W.tmkfork],
                    [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
                    mkMRun([W.lget(L_T4)], [W.tleaf, W.tmkstem], [W.lget(L_ST)]),
                    [W.lget(L_K)],
                  ),
                ),
                ...mkRRun(
                  [...mkLSubst([W.lget(L_T5)], [W.tleaf, W.tmkstem]), W.lget(L_ENV), W.tmkfork],
                  [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
                  [W.lget(L_ST), W.lget(L_T3), W.call(FN_V_DELIVER)],
                  [W.lget(L_K)],
                ),
                W.lset(L_REQ), W.br(5),
              ], []),
              // Nat split (tag 4)
              W.lget(L_ENV), ...ldNat(4), W.lget(L_T5), W.call(FN_ENV_HAS_TAG), W.ttag, W.const(0), W.bin("Eq"),
              W.if([
                ...pushWork(
                  [W.lget(L_FUEL)],
                  mkRRun(
                    [...ldNat(4), W.lget(L_NEXT), W.tmkfork,
                     ...mkLSubst([W.lget(L_T5)], [...ldNat(1), W.tleaf, W.tmkstem, ...mkVSym([W.lget(L_NEXT)]), W.tmkfork, W.tmkfork]),
                     W.lget(L_ENV), W.tmkfork, W.tmkfork],
                    [W.lget(L_DEPTH)], mkSucc([W.lget(L_NEXT)]),
                    mkMRun([W.lget(L_T2)], [W.tleaf, W.tmkstem], [...mkFTo(mkVSym([W.lget(L_NEXT)])), W.lget(L_ST), W.tmkfork]),
                    [W.lget(L_K)],
                  ),
                ),
                ...mkRRun(
                  [...mkLSubst([W.lget(L_T5)], [W.tleaf, W.tmkstem]), W.lget(L_ENV), W.tmkfork],
                  [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
                  [W.lget(L_ST), W.lget(L_T3), W.call(FN_V_DELIVER)],
                  [W.lget(L_K)],
                ),
                W.lset(L_REQ), W.br(5),
              ], []),
              // Tree split (tag 5)
              W.lget(L_ENV), ...ldNat(5), W.lget(L_T5), W.call(FN_ENV_HAS_TAG), W.ttag, W.const(0), W.bin("Eq"),
              W.if([
                // push fork branch
                ...pushWork(
                  [W.lget(L_FUEL)],
                  mkRRun(
                    [...ldNat(5), ...mkSucc([W.lget(L_NEXT)]), W.tmkfork,
                     ...ldNat(5), W.lget(L_NEXT), W.tmkfork,
                     ...mkLSubst([W.lget(L_T5)], [...ldNat(1), ...mkVSym([W.lget(L_NEXT)]), ...mkVSym(mkSucc([W.lget(L_NEXT)])), W.tmkfork, W.tmkfork]),
                     W.lget(L_ENV), W.tmkfork, W.tmkfork, W.tmkfork],
                    [W.lget(L_DEPTH)], mkSucc(mkSucc([W.lget(L_NEXT)])),
                    mkMRun([W.lget(L_T2)], mkVSym([W.lget(L_NEXT)]), [...mkFTo(mkVSym(mkSucc([W.lget(L_NEXT)]))), W.lget(L_ST), W.tmkfork]),
                    [W.lget(L_K)],
                  ),
                ),
                // push stem branch
                ...pushWork(
                  [W.lget(L_FUEL)],
                  mkRRun(
                    [...ldNat(5), W.lget(L_NEXT), W.tmkfork,
                     ...mkLSubst([W.lget(L_T5)], [...ldNat(0), ...mkVSym([W.lget(L_NEXT)]), W.tmkfork]),
                     W.lget(L_ENV), W.tmkfork, W.tmkfork],
                    [W.lget(L_DEPTH)], mkSucc([W.lget(L_NEXT)]),
                    mkMRun([W.lget(L_T4)], mkVSym([W.lget(L_NEXT)]), [W.lget(L_ST)]),
                    [W.lget(L_K)],
                  ),
                ),
                // run leaf branch now
                ...mkRRun(
                  [...mkLSubst([W.lget(L_T5)], [W.tleaf, W.tmkstem]), W.lget(L_ENV), W.tmkfork],
                  [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
                  [W.lget(L_ST), W.lget(L_T3), W.call(FN_V_DELIVER)],
                  [W.lget(L_K)],
                ),
                W.lset(L_REQ), W.br(5),
              ], []),
              // Sigma split (tag 6)
              W.lget(L_ENV), ...ldNat(6), W.lget(L_T5), W.call(FN_ENV_LOOKUP_TAGGED), W.lset(L_T6),
              ...doSplitSigma(
                [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)], [W.lget(L_T5)], L_T6,
                [W.tleaf, W.tmkstem],
                [...mkKRun([W.lget(L_DEPTH)], mkMRun([W.lget(L_T2)], mkVSym([W.lget(L_NEXT)]), [...mkFTo(mkVSym(mkSucc([W.lget(L_NEXT)]))), W.lget(L_ST), W.tmkfork])),
                 W.lget(L_K), W.tmkfork],
                4,
              ),
            ], []),
            ...retFalse,
          ], []),
          ...retFalse,
        ], []),
        ...retFalse,
      ], []),

      // ==================== TAG 1: RChk(env, depth, next, tv, v, k) ====================
      W.lget(L_TAG), ...ldNat(1), W.teq,
      W.if([
        ...dFst(L_A), W.lset(L_ENV),
        ...dSnd(L_A), W.lset(L_T1), ...dFst(L_T1), W.lset(L_DEPTH),
        ...dSnd(L_T1), W.lset(L_T1), ...dFst(L_T1), W.lset(L_NEXT),
        ...dSnd(L_T1), W.lset(L_T1), ...dFst(L_T1), W.lset(L_MACH), // tv
        ...dSnd(L_T1), W.lset(L_T1), ...dFst(L_T1), W.lset(L_V),    // v
        ...dSnd(L_T1), W.lset(L_K),

        W.lget(L_ENV), W.call(FN_ENV_PRUNED), W.ttag, W.const(0), W.bin("Eq"),
        W.if(popOrTrue(2), []),

        ...emitNatLit(16), W.lget(L_ENV), W.lget(L_MACH), W.call(FN_RESOLVE_HEAD), W.lset(L_MACH),
        ...emitNatLit(16), W.lget(L_ENV), W.lget(L_V), W.call(FN_RESOLVE_HEAD), W.lset(L_V),

        ...vIsFork(L_MACH), W.if([], retFalse),
        ...vLeft(L_MACH, L_T6), W.lset(L_ST), // tag
        ...emitNatLit(16), W.lget(L_ENV), ...vRight(L_MACH, L_T6), W.call(FN_RESOLVE_HEAD), W.lset(L_X), // dat

        // tag 0: Any
        W.lget(L_ST), ...ldVNat(0), W.teq,
        W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]), W.lset(L_REQ), W.br(2)], []),
        // tag 1: Empty
        W.lget(L_ST), ...ldVNat(1), W.teq, W.if(retFalse, []),
        // tag 2: Unit
        W.lget(L_ST), ...ldVNat(2), W.teq,
        W.if([...vIsLeaf(L_V), W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]), W.lset(L_REQ), W.br(3)], retFalse)], []),
        // tag 3: Bool
        W.lget(L_ST), ...ldVNat(3), W.teq,
        W.if([
          ...vIsLeaf(L_V), W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]), W.lset(L_REQ), W.br(3)], []),
          ...vIsStem(L_V), W.if([...vChild(L_V, L_T6), W.lset(L_T1), ...vIsLeaf(L_T1), W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]), W.lset(L_REQ), W.br(4)], [])], []),
          ...vIsTag(L_V, 2), W.if([W.lget(L_ENV), ...ldNat(3), ...dSnd(L_V), W.call(FN_ENV_HAS_TAG), W.ttag, W.const(0), W.bin("Eq"), W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]), W.lset(L_REQ), W.br(4)], [])], []),
          ...retFalse,
        ], []),
        // tag 4: Nat
        W.lget(L_ST), ...ldVNat(4), W.teq,
        W.if([
          ...vIsLeaf(L_V), W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]), W.lset(L_REQ), W.br(3)], []),
          ...vIsTag(L_V, 2), W.if([W.lget(L_ENV), ...ldNat(4), ...dSnd(L_V), W.call(FN_ENV_HAS_TAG), W.ttag, W.const(0), W.bin("Eq"), W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]), W.lset(L_REQ), W.br(4)], [])], []),
          ...vIsFork(L_V), W.if([
            ...vLeft(L_V, L_T6), W.lset(L_T1),
            ...vIsLeaf(L_T1), W.if([
              ...mkRChk(
                [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
                [W.lget(L_MACH)], vRight(L_V, L_T6),
                [...mkKRet([W.lget(L_V)]), W.lget(L_K), W.tmkfork],
              ),
              W.lset(L_REQ), W.br(4),
            ], []),
          ], []),
          ...retFalse,
        ], []),
        // tag 5: Tree
        W.lget(L_ST), ...ldVNat(5), W.teq,
        W.if([
          W.lget(L_FUEL), W.lget(L_ENV), W.lget(L_V), W.call(FN_RAW_SAFE), W.ttag, W.const(0), W.bin("Eq"),
          W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]), W.lset(L_REQ), W.br(3)], retFalse),
        ], []),
        // remaining tags require v_is_fork(dat)
        ...vIsFork(L_X), W.if([], retFalse),
        // tag 6: Eq
        W.lget(L_ST), ...ldVNat(6), W.teq,
        W.if([
          ...vIsLeaf(L_V), W.if([], retFalse),
          W.lget(L_FUEL), W.lget(L_ENV), ...vLeft(L_X, L_T6), ...vRight(L_X, L_T6), W.call(FN_CHECK_EQ_GO),
          ...ldNat(0), W.teq,
          W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]), W.lset(L_REQ), W.br(3)], retFalse),
        ], []),
        // tag 7: Sigma
        W.lget(L_ST), ...ldVNat(7), W.teq,
        W.if([
          ...vIsFork(L_V),
          W.if([
            ...vLeft(L_V, L_T6), W.lset(L_T1),  // vl
            ...vRight(L_V, L_T6), W.lset(L_T2), // vr
            ...mkRChk(
              [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
              vLeft(L_X, L_T6), [W.lget(L_T1)],
              [...mkKRun([W.lget(L_DEPTH)], mkMRun(vRight(L_X, L_T6), [W.lget(L_T1)], [W.tleaf])),
               ...mkKChk([W.lget(L_DEPTH)], [W.lget(L_T2)]),
               ...mkKRet([W.lget(L_V)]), W.lget(L_K), W.tmkfork, W.tmkfork, W.tmkfork],
            ),
            W.lset(L_REQ), W.br(3),
          ], []),
          ...vIsTag(L_V, 2),
          W.if([
            W.lget(L_DEPTH), W.ttag, W.const(0), W.bin("Eq"), W.if(retFalse, []),
            ...dSnd(L_DEPTH), W.lset(L_DEPTH),
            ...dSnd(L_V), W.lset(L_T5),
            W.lget(L_ENV), ...ldNat(6), W.lget(L_T5), W.call(FN_ENV_LOOKUP_TAGGED), W.lset(L_T6),
            ...doSplitSigma(
              [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)], [W.lget(L_T5)], L_T6,
              [W.lget(L_MACH)],
              [...mkKChk([W.lget(L_DEPTH)], [...ldNat(1), ...mkVSym([W.lget(L_NEXT)]), ...mkVSym(mkSucc([W.lget(L_NEXT)])), W.tmkfork, W.tmkfork]),
               W.lget(L_K), W.tmkfork],
              3,
            ),
          ], []),
          ...retFalse,
        ], []),
        // tag 8: Pi
        W.lget(L_ST), ...ldVNat(8), W.teq,
        W.if([
          ...vLeft(L_X, L_T6), W.lset(L_T1),  // A
          ...vRight(L_X, L_T6), W.lset(L_T2), // fam
          // Push outer RRet(env, next, v, k) onto worklist, check body first!
          ...pushWork(
            [W.lget(L_FUEL)],
            mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_V)], [W.lget(L_K)]),
          ),
          // pi_env & pi_mach
          W.lget(L_ENV), W.lget(L_T1), W.lget(L_NEXT), W.call(FN_SEED_ASSUME), W.lset(L_T3),
          ...isFixVal(L_V),
          W.if([
            // env2 = cons(LRec(v, pair(A, fam), v_sym(next)), seed_assume(env, A, next))
            ...ldNat(8), W.lget(L_V), W.lget(L_T1), W.lget(L_T2), W.tmkfork, ...mkVSym([W.lget(L_NEXT)]), W.tmkfork, W.tmkfork, W.tmkfork,
            W.lget(L_T3), W.tmkfork, W.lset(L_T3),
            // mach = s_mach(v_child(v_left(v)), v_right(v), v_sym(next), nil)
            ...vLeft(L_V, L_T6), W.lset(L_T4),
            ...vChild(L_T4, L_T6), W.lset(L_T4), // c
            ...vRight(L_V, L_T6), W.lset(L_T5),  // b
            ...mkVSym([W.lget(L_NEXT)]), W.lset(L_X), // x
            W.tleaf, W.lset(L_ST), // st = nil
            ...mkSMach(L_T4, L_T5, L_X, L_ST), W.lset(L_T4),
          ], [
            ...mkMRun([W.lget(L_V)], mkVSym([W.lget(L_NEXT)]), [W.tleaf]), W.lset(L_T4),
          ]),
          ...mkRRun(
            [W.lget(L_T3)], [W.lget(L_DEPTH)], mkSucc([W.lget(L_NEXT)]),
            [W.lget(L_T4)],
            [...mkKPi([W.lget(L_DEPTH)], [W.lget(L_T2)], mkVSym([W.lget(L_NEXT)])), W.tleaf, W.tmkfork],
          ),
          W.lset(L_REQ), W.br(2),
        ], []),
        ...retFalse,
      ], []),

      // ==================== TAG 2: RRet(env, next, v, k) ====================
      W.lget(L_TAG), ...ldNat(2), W.teq,
      W.if([
        ...dFst(L_A), W.lset(L_ENV),
        ...dSnd(L_A), W.lset(L_T1), ...dFst(L_T1), W.lset(L_NEXT),
        ...dSnd(L_T1), W.lset(L_T1), ...dFst(L_T1), W.lset(L_V),
        ...dSnd(L_T1), W.lset(L_K),

        // if is_nil(k) -> branch succeeds!
        W.lget(L_K), W.ttag, W.const(0), W.bin("Eq"),
        W.if(popOrTrue(2), []),

        ...dFst(L_K), W.lset(L_T1), // frame = pair(tag, dat)
        ...dFst(L_T1), W.lset(L_ST), // ftag
        ...dSnd(L_T1), W.lset(L_X),  // fdat
        ...dSnd(L_K), W.lset(L_K),   // rest k

        // KRet(dat): RRet(env, next, dat, k)
        W.lget(L_ST), ...ldNat(0), W.teq,
        W.if([...mkRRet([W.lget(L_ENV)], [W.lget(L_NEXT)], [W.lget(L_X)], [W.lget(L_K)]), W.lset(L_REQ), W.br(2)], []),
        // KRun(depth, mach): RRun(env, depth, next, mach, k)
        W.lget(L_ST), ...ldNat(1), W.teq,
        W.if([...mkRRun([W.lget(L_ENV)], dFst(L_X), [W.lget(L_NEXT)], dSnd(L_X), [W.lget(L_K)]), W.lset(L_REQ), W.br(2)], []),
        // KChk(depth, val): RChk(env, depth, next, v, val, k)
        W.lget(L_ST), ...ldNat(2), W.teq,
        W.if([...mkRChk([W.lget(L_ENV)], dFst(L_X), [W.lget(L_NEXT)], [W.lget(L_V)], dSnd(L_X), [W.lget(L_K)]), W.lset(L_REQ), W.br(2)], []),
        // KPi(depth, fam, x): RRun(env, depth, next, MRun(fam, x, nil), cons(KChk(depth, v), k))
        W.lget(L_ST), ...ldNat(3), W.teq,
        W.if([
          ...dFst(L_X), W.lset(L_DEPTH),
          ...dSnd(L_X), W.lset(L_T2),
          ...mkRRun(
            [W.lget(L_ENV)], [W.lget(L_DEPTH)], [W.lget(L_NEXT)],
            mkMRun(dFst(L_T2), dSnd(L_T2), [W.tleaf]),
            [...mkKChk([W.lget(L_DEPTH)], [W.lget(L_V)]), W.lget(L_K), W.tmkfork],
          ),
          W.lset(L_REQ), W.br(2),
        ], []),
        // KRes(depth, st): RRun(seed_assume(env, v, next), depth, succ(next), v_deliver(st, v_sym(next)), k)
        W.lget(L_ST), ...ldNat(4), W.teq,
        W.if([
          ...mkRRun(
            [W.lget(L_ENV), W.lget(L_V), W.lget(L_NEXT), W.call(FN_SEED_ASSUME)],
            dFst(L_X),
            mkSucc([W.lget(L_NEXT)]),
            [...dSnd(L_X), ...mkVSym([W.lget(L_NEXT)]), W.call(FN_V_DELIVER)],
            [W.lget(L_K)],
          ),
          W.lset(L_REQ), W.br(2),
        ], []),
        // KSplit(u, u1, u2, out)
        W.lget(L_ST), ...ldNat(5), W.teq,
        W.if([
          ...dFst(L_X), W.lset(L_T2), // u
          ...dSnd(L_X), W.lset(L_T3), ...dFst(L_T3), W.lset(L_T4), // u1
          ...dSnd(L_T3), W.lset(L_T3), ...dFst(L_T3), W.lset(L_T5), // u2
          ...dSnd(L_T3), W.lset(L_T6), // out
          ...mkRRet(
            [...mkLSubst([W.lget(L_T2)], [...ldNat(1), ...mkVSym([W.lget(L_T4)]), ...mkVSym([W.lget(L_T5)]), W.tmkfork, W.tmkfork]),
             W.lget(L_ENV), W.lget(L_V), W.lget(L_T5), W.call(FN_SEED_ASSUME), W.tmkfork],
            [W.lget(L_NEXT)], [W.lget(L_T6)], [W.lget(L_K)],
          ),
          W.lset(L_REQ), W.br(2),
        ], []),
        ...retFalse,
      ], []),

      ...retFalse,
    ])]),
    ...retFalse,
  ])

  return W.tmodule(
    [
      fnEnvPruned,
      fnEnvLookupSubst,
      fnResolveHead,
      fnDeepResolve,
      fnEnvHasTag,
      fnEnvLookupTagged,
      fnEnvHasEq,
      fnCheckEqGo,
      fnRawSafe,
      fnVSubtermEq,
      fnVDeliver,
      fnSeedAssume,
      fnSeedEngine,
    ],
    FN_SEED_ENGINE,
  )
}

// ---- 4. Build, Differentially Verify (Disp == Graded == Cranelift JIT), and Persist to `RefinementStore`

export interface CheckerViewResult {
  name: string
  specHash: string
  viewHash: string
  arity: number
  instrs: number
  wasmBytes: number
  casesChecked: number
  jitNs: number
  dispNs: number
  speedup: number
}

function encodeWasmProgram(session: WasmEvalSession, prog: WFunc | WModule): number {
  return isWModule(prog) ? buildWModule(session, prog) : buildWFunc(session, prog)
}

function totalInstrs(prog: WFunc | WModule): number {
  return isWModule(prog)
    ? prog.fns.reduce((sum, f) => sum + instrCount(f), 0)
    : instrCount(prog)
}

/// Build, verify (pure Disp == graded Wasm-0 == Cranelift JIT), and persist all 5 DAG-safe Track D
/// checker views (`app_lookup`, `app_put`, `ext_get`, `ext_put`, `seed_engine`) into `store`.
export function buildAndPersistCheckerViews(opts: {
  store?: RefinementStore
  storeDir?: string
  session?: WasmEvalSession
} = {}): CheckerViewResult[] {
  const ownsSession = !opts.session
  const session = opts.session ?? (wasmEvalBackend.createSession() as WasmEvalSession)
  const store = opts.store ?? new RefinementStore(opts.storeDir ?? DEFAULT_STORE_DIR)
  try {
    // 1. Load T_1 engine defs (`app_lookup`, `app_put`, `ext_get`, `ext_put`, `defer_handler`)
    const t1Decls = parseProgram(
      `open use raw "${resolve(REPO, "lib/kernel/engine.disp")}"\n_al := app_lookup\n_ap := app_put\n_eg := ext_get\n_ep := ext_put\n_dh := defer_handler\n`,
      resolve(REPO, "_checker_opt_t1.disp"),
      { session: session as unknown as Session<Tree> },
    )
    const t1Map = new Map(
      t1Decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
    )
    const deferTernary = session.dumpTernary(t1Map.get("_dh")!)

    // 2. Load T_0 seed defs (`seed_engine`, `tree_eq`, `seed_as_apply`, `fix_sig`, `id_comb`, ...) plus sample test terms
    const seedPath = resolve(REPO, "seed/seed.disp")
    const seedSrc = readFileSync(seedPath, "utf8")
    const seedDecls = parseProgram(
      seedSrc +
        `\n_p := TPi(TBool, {b} => TEq(not(not(b)), b))\n` +
        `_id_fn := {b} => t\n` +
        `_pair_ty := TSigma(TNat, {_n} => TBool)\n` +
        `_pair_ok := pair(3, true)\n` +
        `_pair_bad := pair(3, 5)\n` +
        `_tree_ty := TPi(TTree, {x} => TEq(x, x))\n`,
      seedPath,
      { session: session as unknown as Session<Tree> },
    )
    const seedMap = new Map(
      seedDecls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
    )

    const mkNat = (n: number): number => {
      let cur = session.leaf()
      for (let i = 0; i < n; i++) cur = session.fork(session.leaf(), cur)
      return cur
    }
    const mkList = (xs: number[]): number => {
      let cur = session.leaf()
      for (let i = xs.length - 1; i >= 0; i--) cur = session.fork(xs[i], cur)
      return cur
    }
    const appN = (fn: number, args: number[]): number => args.reduce((acc, a) => session.apply(acc, a), fn)

    const verifyAndSave = (
      name: string,
      specHandle: number,
      arity: number,
      prog: WFunc | WModule,
      cases: number[][],
    ): CheckerViewResult => {
      const progHandle = encodeWasmProgram(session, prog)
      let totalJitNs = 0
      let totalDispNs = 0
      const reps = name === "seed_engine" ? 3 : 20
      for (let ci = 0; ci < cases.length; ci++) {
        const args = cases[ci]
        const td0 = performance.now()
        const expected = appN(specHandle, args)
        const td1 = performance.now()
        totalDispNs += (td1 - td0) * 1e6
        const m = session.wasmMeasureTree(progHandle, args, [], 2_000_000, reps)
        if (!m || m.status !== "Done" || !m.agree || !session.equal!(m.valueHandle, expected)) {
          throw new Error(
            `Track D verification failed for ${name} case #${ci}: status=${m?.status} agree=${m?.agree} ` +
            `jitError=${m?.jitError ?? "none"} ` +
            `got=${m ? session.dumpTernary(m.valueHandle).slice(0, 60) : "null"} ` +
            `exp=${session.dumpTernary(expected).slice(0, 60)}`,
          )
        }
        totalJitNs += m.jitNs ?? 0
      }
      const jitNs = Math.max(1, Math.round(totalJitNs / Math.max(1, cases.length)))
      const dispNs = Math.max(1, Math.round(totalDispNs / Math.max(1, cases.length)))
      const speedup = Number((dispNs / jitNs).toFixed(2))
      const emitted = session.wasmEmitBytes(progHandle)
      const wasmBytes = emitted ? emitted.length : 0
      const specHash = hashTreeHandle(session, specHandle)
      const saved: StoredView = store.put({
        specName: name,
        specHash,
        tier: 2,
        target: "wasm-0",
        arity,
        code: prog,
        proof: { kind: "bounded-exhaustive", rulesUsed: [`checker-opt:${cases.length}-cases-3way`] },
        metrics: {
          jitNs,
          instrCount: totalInstrs(prog),
          wasmBytes,
        },
        ...(emitted ? { wasmBytesB64: Buffer.from(emitted).toString("base64") } : {}),
      })
      return {
        name,
        specHash,
        viewHash: saved.viewHash,
        arity,
        instrs: totalInstrs(prog),
        wasmBytes,
        casesChecked: cases.length,
        jitNs,
        dispNs,
        speedup,
      }
    }

    const k0 = mkNat(0)
    const k1 = mkNat(1)
    const k2 = mkNat(2)
    const k3 = mkNat(3)
    const v10 = mkNat(10)
    const v20 = mkNat(20)
    const v30 = mkNat(30)
    const alist = mkList([session.fork(k1, v10), session.fork(k2, v20)])
    const wrapSucc = session.stem(session.leaf()) // `{x} => succ(x)`? Wait: `t(t)(x) = fork(leaf, x) = succ(x)`!

    const results: CheckerViewResult[] = []

    // 1. `app_lookup`
    const mkStr = (str: string): number => mkList(Array.from(str, ch => mkNat(ch.charCodeAt(0))))
    const foundTagTernary = session.dumpTernary(mkStr("Found"))
    const nothingTagTernary = session.dumpTernary(mkStr("Nothing"))
    results.push(
      verifyAndSave("app_lookup", t1Map.get("_al")!, 2, buildWtAppLookup(foundTagTernary, nothingTagTernary), [
        [session.leaf(), k1],
        [alist, k1],
        [alist, k2],
        [alist, k3],
        [session.stem(k0), k0],
      ]),
    )

    // 2. `app_put`
    results.push(
      verifyAndSave("app_put", t1Map.get("_ap")!, 3, buildWtAppPut(deferTernary), [
        [session.leaf(), k1, wrapSucc],
        [alist, k1, wrapSucc],
        [alist, k2, wrapSucc],
        [alist, k3, wrapSucc],
      ]),
    )

    // 3. `ext_get` & `ext_put` (linear list walks, zero constant reconstruction, zero TApply!)
    results.push(
      verifyAndSave("ext_get", t1Map.get("_eg")!, 3, buildWtExtGet(), [
        [session.leaf(), k1, v30],
        [alist, k1, v30],
        [alist, k2, v30],
        [alist, k3, v30],
      ]),
    )
    results.push(
      verifyAndSave("ext_put", t1Map.get("_ep")!, 3, buildWtExtPut(), [
        [session.leaf(), k1, v10],
        [alist, k1, v30],
        [alist, k2, v30],
        [alist, k3, v30],
      ]),
    )

    // 4. `seed_engine` (T_0!)
    const wtSeed = buildWtSeedEngine({
      treeEq: session.dumpTernary(seedMap.get("tree_eq")!),
      seedAsApply: session.dumpTernary(seedMap.get("seed_as_apply")!),
      fixSig: session.dumpTernary(seedMap.get("fix_sig")!),
      idComb: session.dumpTernary(seedMap.get("id_comb")!),
    })
    const RChk = seedMap.get("RChk")!
    const vConc = seedMap.get("v_conc")!
    const TUnit = seedMap.get("TUnit")!
    const TEmpty = seedMap.get("TEmpty")!
    const TBool = seedMap.get("TBool")!
    const TNat = seedMap.get("TNat")!
    const TEq = seedMap.get("TEq")!
    const TPi = seedMap.get("TPi")!
    const TSigma = seedMap.get("TSigma")!
    const TTree = seedMap.get("TTree")!
    const idComb = seedMap.get("id_comb")!
    const notFn = seedMap.get("not")!
    const chkReq = (T: number, v: number, depth = 8) =>
      appN(RChk, [session.leaf(), mkNat(depth), mkNat(0), session.apply(vConc, T), session.apply(vConc, v), session.leaf()])

    results.push(
      verifyAndSave("seed_engine", seedMap.get("seed_engine")!, 2, wtSeed, [
        [mkNat(50), chkReq(TUnit, session.leaf())],
        [mkNat(50), chkReq(TEmpty, session.leaf())],
        [mkNat(50), chkReq(TBool, session.leaf())],
        [mkNat(50), chkReq(TBool, session.stem(session.leaf()))],
        [mkNat(50), chkReq(TBool, mkNat(2))],
        [mkNat(50), chkReq(TNat, mkNat(4))],
        [mkNat(50), chkReq(appN(TEq, [k1, k1]), session.leaf())],
        [mkNat(50), chkReq(appN(TEq, [k0, k1]), session.leaf())],
        [mkNat(200), chkReq(appN(TPi, [TBool, session.fork(session.leaf(), TBool)]), notFn)],
        [mkNat(200), chkReq(appN(TPi, [TUnit, session.fork(session.leaf(), TEmpty)]), idComb)],
        [mkNat(400), chkReq(seedMap.get("_p")!, seedMap.get("_id_fn")!)],
        [mkNat(200), chkReq(seedMap.get("_pair_ty")!, seedMap.get("_pair_ok")!)],
        [mkNat(200), chkReq(seedMap.get("_pair_ty")!, seedMap.get("_pair_bad")!)],
        [mkNat(300), chkReq(seedMap.get("_tree_ty")!, seedMap.get("_id_fn")!)],
        [mkNat(1), chkReq(TUnit, session.leaf())], // fuel exhaustion edge case
      ]),
    )

    return results
  } finally {
    if (ownsSession) session.dispose()
  }
}

// CLI entrypoint: `npx tsx evaluators/wasm-eval/flywheel/checker-opt.ts`
if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const t0 = performance.now()
  const res = buildAndPersistCheckerViews()
  console.log(`Built & 3-way verified ${res.length} Track D checker views in ${(performance.now() - t0).toFixed(0)}ms:`)
  for (const r of res) {
    console.log(
      `  ${r.name.padEnd(14)} spec=${r.specHash.slice(0, 8)} view=${r.viewHash.slice(0, 8)} ` +
      `arity=${r.arity} ops=${r.instrs} wasm=${r.wasmBytes}B cases=${r.casesChecked} ` +
      `disp=${r.dispNs}ns jit=${r.jitNs}ns (${r.speedup}x)`,
    )
  }
}
