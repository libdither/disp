// Layer 1 Pre-Lowering Optimization Passes over `FO_IR` (`FoModule`):
//   1. Automatic Guarded Unboxed `U64` Lowering (`lowerUnboxedNatRegions`):
//      Detects `Nat` arithmetic & comparison regions (`Nat.add`, `Nat.mul`, `Nat.saturating_sub`,
//      `Nat.dbl`, `Nat.halve`, `Nat.dist`, `Nat.min`, `Nat.max`, `Nat.log2`, `Nat.le`, `Nat.lt`,
//      plus `succ` and unary `Nat` literals), fuses maximal regions into guarded unboxed `U64`
//      (`FoU64Expr` / `FoU64BoolExpr` with overflow & non-Nat `Trap` fallback to Tier-0 Disp),
//      eliminating intermediate unary `Nat` tree allocations and dead unary `Nat` peer functions.
//   2. Proof-Producing Disp E-Graph Pass (`optimizeFoWithEgraph`):
//      Lifts eligible `FO_IR` subexpressions into `DispTerm`, saturates with `DispEGraph`
//      (`disp-egraph.ts`) over `Equiv` repr swaps (`DiffList` + `to(from(x)) => x` fusion) and
//      `lib/search/laws.disp` deforestation/algebraic laws (`map . map`, `filter . filter`,
//      `rev . rev`, `append` right-assoc & identities, `len(map)`, `len(rev)`, `Nat` identities,
//      plus O(n^2) `reverse` -> O(n) tail-recursive `DiffList` accumulator), lowers fused loops
//      back to zero-closure `FO_IR`, and emits exact `ProofStep[]` / `lemmasUsed` receipts.

import { resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import type { TreeDagNode } from "./ast.js"
import {
  mapU64Trees,
  visitU64Callees,
  visitU64Trees,
  type FoExpr,
  type FoExtractProvenance,
  type FoFunc,
  type FoModule,
  type FoU64BoolExpr,
  type FoU64Expr,
} from "./auto-compile.js"
import {
  DISP_EQUIV_AND_LAW_RULES,
  T,
  defaultDispCost,
  optimizeDispTerm,
  type DispRewriteRule,
  type DispTerm,
  type ProofStep,
} from "./disp-egraph.js"
import { extractOptimalDagWithSat } from "./sat-cdcl.js"

// ---- 1. Exact Hash-Cons Handle Registries for `lib/nat.disp` & `lib/list.disp`

export type NatOpKind =
  | "add"
  | "mul"
  | "sub"
  | "dbl"
  | "halve"
  | "dist"
  | "min"
  | "max"
  | "log2"
  | "le"
  | "lt"

export interface NatHandles {
  byHandle: Map<number, NatOpKind>
  byKind: Map<NatOpKind, number>
}

export type ListOpKind = "append" | "reverse" | "length" | "map" | "filter"

export interface ListHandles {
  byHandle: Map<number, ListOpKind>
  byKind: Map<ListOpKind, number>
}

/// Resolve exact hash-cons handles of `lib/nat.disp` arithmetic & comparison ops inside `session`.
export function resolveNatHandles(session: WasmEvalSession): NatHandles {
  const decls = parseProgram(
    [
      `open use raw "lib/prelude.disp"`,
      `open use raw "lib/nat.disp"`,
      `_add := Nat.add`,
      `_mul := Nat.mul`,
      `_sub := Nat.saturating_sub`,
      `_dbl := Nat.dbl`,
      `_halve := Nat.halve`,
      `_dist := Nat.dist`,
      `_min := Nat.min`,
      `_max := Nat.max`,
      `_log2 := Nat.log2`,
      `_le := Nat.le`,
      `_lt := Nat.lt`,
      `_nat_le := nat_le`,
      `_nat_lt := nat_lt`,
    ].join("\n") + "\n",
    resolve("_layer1_nat_handles.disp"),
    { session: session as unknown as Session<Tree> },
  )
  const byName = new Map(
    decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
  )
  const byHandle = new Map<number, NatOpKind>()
  const byKind = new Map<NatOpKind, number>()
  const reg = (name: string, kind: NatOpKind) => {
    const h = byName.get(name)
    if (h !== undefined) {
      byHandle.set(h, kind)
      if (!byKind.has(kind)) byKind.set(kind, h)
    }
  }
  reg("_add", "add")
  reg("_mul", "mul")
  reg("_sub", "sub")
  reg("_dbl", "dbl")
  reg("_halve", "halve")
  reg("_dist", "dist")
  reg("_min", "min")
  reg("_max", "max")
  reg("_log2", "log2")
  reg("_le", "le")
  reg("_lt", "lt")
  reg("_nat_le", "le")
  reg("_nat_lt", "lt")
  return { byHandle, byKind }
}

/// Resolve exact hash-cons handles of `lib/list.disp` combinators inside `session`.
export function resolveListHandles(session: WasmEvalSession): ListHandles {
  const decls = parseProgram(
    [
      `open use raw "lib/list.disp"`,
      `_append := append`,
      `_reverse := reverse`,
      `_length := length`,
      `_map := map`,
      `_filter := filter`,
    ].join("\n") + "\n",
    resolve("_layer1_list_handles.disp"),
    { session: session as unknown as Session<Tree> },
  )
  const byName = new Map(
    decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
  )
  const byHandle = new Map<number, ListOpKind>()
  const byKind = new Map<ListOpKind, number>()
  const reg = (name: string, kind: ListOpKind) => {
    const h = byName.get(name)
    if (h !== undefined) {
      byHandle.set(h, kind)
      byKind.set(kind, h)
    }
  }
  reg("_append", "append")
  reg("_reverse", "reverse")
  reg("_length", "length")
  reg("_map", "map")
  reg("_filter", "filter")
  return { byHandle, byKind }
}

// ---- 2. Shared Module Compaction Helper

function collectFoCallees(e: FoExpr, out: Set<number>): void {
  switch (e.tag) {
    case "var": case "leaf": case "const": case "trap": return
    case "stem": collectFoCallees(e.a, out); return
    case "memLoad": collectFoCallees(e.idx, out); return
    case "memStore": collectFoCallees(e.idx, out); collectFoCallees(e.val, out); collectFoCallees(e.body, out); return
    case "not": case "fst": case "snd": case "isTag": collectFoCallees(e.x, out); return
    case "fork": collectFoCallees(e.l, out); collectFoCallees(e.r, out); return
    case "eq": collectFoCallees(e.a, out); collectFoCallees(e.b, out); return
    case "apply": collectFoCallees(e.f, out); collectFoCallees(e.x, out); return
    case "let": collectFoCallees(e.val, out); collectFoCallees(e.body, out); return
    case "if": collectFoCallees(e.cond, out); collectFoCallees(e.then, out); collectFoCallees(e.els, out); return
    case "triage":
      collectFoCallees(e.scrut, out); collectFoCallees(e.onLeaf, out); collectFoCallees(e.onStem, out); collectFoCallees(e.onFork, out); return
    case "u64Nat": case "u64Word": visitU64Trees(e.expr, t => collectFoCallees(t, out)); visitU64Callees(e.expr, out); return
    case "u64Bool":
      visitU64Trees(e.expr.a, t => collectFoCallees(t, out))
      visitU64Trees(e.expr.b, t => collectFoCallees(t, out))
      visitU64Callees(e.expr.a, out)
      visitU64Callees(e.expr.b, out)
      return
    case "call":
      out.add(e.fnIdx)
      for (const a of e.args) collectFoCallees(a, out)
      return
  }
}

function compactReachableFoModule(
  mod: FoModule,
  onRemap?: (remap: ReadonlyMap<number, number>) => void,
): FoModule {
  const reachable = new Set<number>([mod.entry])
  const queue = [mod.entry]
  while (queue.length > 0) {
    const cur = queue.pop()!
    const cs = new Set<number>()
    collectFoCallees(mod.fns[cur].body, cs)
    for (const c of cs) {
      if (!reachable.has(c)) {
        reachable.add(c)
        queue.push(c)
      }
    }
  }
  const kept = [...reachable].sort((a, b) => a - b)
  const remap = new Map<number, number>(kept.map((oldIdx, newIdx) => [oldIdx, newIdx]))
  onRemap?.(remap)
  const remapExpr = (e: FoExpr): FoExpr => {
    switch (e.tag) {
      case "var": case "leaf": case "const": case "trap": return e
      case "stem": return { tag: "stem", a: remapExpr(e.a) }
      case "memLoad": return { tag: "memLoad", idx: remapExpr(e.idx) }
      case "memStore": return { tag: "memStore", idx: remapExpr(e.idx), val: remapExpr(e.val), body: remapExpr(e.body) }
      case "fork": return { tag: "fork", l: remapExpr(e.l), r: remapExpr(e.r) }
      case "eq": return { tag: "eq", a: remapExpr(e.a), b: remapExpr(e.b) }
      case "isTag": return { tag: "isTag", target: e.target, x: remapExpr(e.x) }
      case "not": return { tag: "not", x: remapExpr(e.x) }
      case "fst": return { tag: "fst", x: remapExpr(e.x) }
      case "snd": return { tag: "snd", x: remapExpr(e.x) }
      case "apply": return { tag: "apply", f: remapExpr(e.f), x: remapExpr(e.x) }
      case "let": return { tag: "let", name: e.name, val: remapExpr(e.val), body: remapExpr(e.body) }
      case "if": return { tag: "if", cond: remapExpr(e.cond), then: remapExpr(e.then), els: remapExpr(e.els) }
      case "triage":
        return {
          ...e,
          scrut: remapExpr(e.scrut),
          onLeaf: remapExpr(e.onLeaf),
          onStem: remapExpr(e.onStem),
          onFork: remapExpr(e.onFork),
        }
      case "u64Nat": return { tag: "u64Nat", expr: mapU64Trees(e.expr, remapExpr, idx => remap.get(idx) ?? idx) }
      case "u64Word": return { tag: "u64Word", expr: mapU64Trees(e.expr, remapExpr, idx => remap.get(idx) ?? idx) }
      case "u64Bool":
        return {
          tag: "u64Bool",
          expr: {
            tag: e.expr.tag,
            a: mapU64Trees(e.expr.a, remapExpr, idx => remap.get(idx) ?? idx),
            b: mapU64Trees(e.expr.b, remapExpr, idx => remap.get(idx) ?? idx),
          },
        }
      case "call": return { tag: "call", fnIdx: remap.get(e.fnIdx)!, args: e.args.map(remapExpr) }
    }
  }
  return {
    fns: kept.map(i => ({ ...mod.fns[i], body: remapExpr(mod.fns[i].body) })),
    entry: remap.get(mod.entry)!,
    memWords: mod.memWords,
  }
}

// ---- 3. Pillar 1: Automatic Guarded Unboxed `U64` Lowering Pass (`lowerUnboxedNatRegions`)

const NAT_OP_BY_NAME: Readonly<Record<string, NatOpKind>> = {
  "Nat.add": "add",
  "add_raw": "add",
  "Nat.mul": "mul",
  "mul_raw": "mul",
  "Nat.saturating_sub": "sub",
  "sub_raw": "sub",
  "Nat.dbl": "dbl",
  "dbl_raw": "dbl",
  "Nat.halve": "halve",
  "halve_raw": "halve",
  "Nat.dist": "dist",
  "dist_raw": "dist",
  "Nat.min": "min",
  "Nat.max": "max",
  "Nat.log2": "log2",
  "log2_raw": "log2",
  "Nat.le": "le",
  "Nat.lt": "lt",
  "nat_le": "le",
  "nat_lt": "lt",
}

const NAT_OP_ARITY: Readonly<Record<NatOpKind, number>> = {
  add: 2, mul: 2, sub: 2, dbl: 1, halve: 1, dist: 2, min: 2, max: 2, log2: 1, le: 2, lt: 2,
}

/// Try decoding a constant unary `Nat` from ternary (`0`, `200`, `20200`, ...) or a `TreeDagNode[]`.
function tryDecodeConstNat(e: FoExpr): bigint | null {
  if (e.tag === "leaf") return 0n
  if (e.tag === "fork" && e.l.tag === "leaf") {
    const r = tryDecodeConstNat(e.r)
    return r !== null ? r + 1n : null
  }
  if (e.tag === "const") {
    if (e.ternary !== undefined) {
      // Unary Nat `k` in prefix ternary is `k` copies of `"20"` followed by `"0"`
      const s = e.ternary
      if (s.length === 0 || s[s.length - 1] !== "0" || (s.length - 1) % 2 !== 0) return null
      for (let i = 0; i < s.length - 1; i += 2) {
        if (s[i] !== "2" || s[i + 1] !== "0") return null
      }
      return BigInt((s.length - 1) / 2)
    }
    if (e.dag && e.dag.length > 0) {
      const nodes: readonly TreeDagNode[] = e.dag
      const memo = new Map<number, bigint | null>()
      const evalIdx = (idx: number): bigint | null => {
        if (memo.has(idx)) return memo.get(idx)!
        const n = nodes[idx]
        if (n === undefined) return null
        let val: bigint | null = null
        if (n === 0) val = 0n
        else if (n[0] === 2) {
          const lv = evalIdx(n[1])
          if (lv === 0n) {
            const rv = evalIdx(n[2])
            if (rv !== null) val = rv + 1n
          }
        }
        memo.set(idx, val)
        return val
      }
      return evalIdx(nodes.length - 1)
    }
  }
  return null
}

function buildDirectU64Op(kind: NatOpKind, args: readonly FoU64Expr[]): FoExpr {
  switch (kind) {
    case "add": return { tag: "u64Nat", expr: { tag: "u64Add", a: args[0], b: args[1] } }
    case "mul": return { tag: "u64Nat", expr: { tag: "u64Mul", a: args[0], b: args[1] } }
    case "sub": return { tag: "u64Nat", expr: { tag: "u64Sub", a: args[0], b: args[1] } }
    case "dbl": return { tag: "u64Nat", expr: { tag: "u64Dbl", a: args[0] } }
    case "halve": return { tag: "u64Nat", expr: { tag: "u64Halve", a: args[0] } }
    case "dist": return { tag: "u64Nat", expr: { tag: "u64Dist", a: args[0], b: args[1] } }
    case "min": return { tag: "u64Nat", expr: { tag: "u64Min", a: args[0], b: args[1] } }
    case "max": return { tag: "u64Nat", expr: { tag: "u64Max", a: args[0], b: args[1] } }
    case "log2": return { tag: "u64Nat", expr: { tag: "u64Log2", a: args[0] } }
    case "le": return { tag: "u64Bool", expr: { tag: "u64Le", a: args[0], b: args[1] } }
    case "lt": return { tag: "u64Bool", expr: { tag: "u64Lt", a: args[0], b: args[1] } }
  }
}

function buildDirectU64Value(kind: Exclude<NatOpKind, "le" | "lt">, args: readonly FoU64Expr[]): FoU64Expr {
  switch (kind) {
    case "add": return { tag: "u64Add", a: args[0], b: args[1] }
    case "mul": return { tag: "u64Mul", a: args[0], b: args[1] }
    case "sub": return { tag: "u64Sub", a: args[0], b: args[1] }
    case "dbl": return { tag: "u64Dbl", a: args[0] }
    case "halve": return { tag: "u64Halve", a: args[0] }
    case "dist": return { tag: "u64Dist", a: args[0], b: args[1] }
    case "min": return { tag: "u64Min", a: args[0], b: args[1] }
    case "max": return { tag: "u64Max", a: args[0], b: args[1] }
    case "log2": return { tag: "u64Log2", a: args[0] }
  }
}

export interface UnboxedNatLoweringResult {
  module: FoModule
  applied: boolean
  opsLowered: NatOpKind[]
  fusedOps: number
}

/// Automatically detect `Nat` arithmetic & comparison regions inside any `FoModule` and lower
/// maximal connected regions to guarded unboxed `U64` (`u64Nat` / `u64Bool` with overflow & non-Nat
/// `Trap` fallback to Tier-0 Disp), eliminating intermediate unary `Nat` allocations & dead peers.
export function lowerUnboxedNatRegions(
  mod: FoModule,
  opts: {
    natHandles?: NatHandles
    entryHandle?: number
    provenance?: FoExtractProvenance
    /// Exact pre-resolved `fnIdx -> NatOpKind` map propagated from an earlier pass (e.g. `optimizeFoWithEgraph`).
    natOpsByFnIdx?: ReadonlyMap<number, NatOpKind>
  } = {},
): UnboxedNatLoweringResult {
  // 1. Identify which `fnIdx`s in `mod.fns` are exact `lib/nat.disp` operations
  const fnIdxToNatOp = new Map<number, NatOpKind>()
  if (opts.natOpsByFnIdx) {
    for (const [idx, kind] of opts.natOpsByFnIdx) {
      if (mod.fns[idx]?.params.length === NAT_OP_ARITY[kind]) fnIdxToNatOp.set(idx, kind)
    }
  }
  if (opts.natHandles && opts.provenance) {
    // Map raw peer indices -> compacted indices in `mod`
    const rawToOpt = new Map<number, number>(opts.provenance.remap)
    for (const p of opts.provenance.peerTable) {
      const kind = opts.natHandles.byHandle.get(p.handle)
      const optIdx = rawToOpt.get(p.fnIdx)
      if (kind && optIdx !== undefined && mod.fns[optIdx]?.params.length === NAT_OP_ARITY[kind]) {
        fnIdxToNatOp.set(optIdx, kind)
      }
    }
    if (opts.entryHandle !== undefined) {
      const entryKind = opts.natHandles.byHandle.get(opts.entryHandle)
      if (entryKind && mod.fns[mod.entry]?.params.length === NAT_OP_ARITY[entryKind]) {
        fnIdxToNatOp.set(mod.entry, entryKind)
      }
    }
  }
  // Fallback / name match when `natHandles` not supplied or peers were created without handle map
  for (let i = 0; i < mod.fns.length; i++) {
    if (fnIdxToNatOp.has(i)) continue
    const kind = NAT_OP_BY_NAME[mod.fns[i].name]
    if (kind && mod.fns[i].params.length === NAT_OP_ARITY[kind]) {
      if (!opts.natHandles) fnIdxToNatOp.set(i, kind)
    }
  }

  const opsLowered = new Set<NatOpKind>()
  let fusedOps = 0

  // Special case: the entry function ITSELF is one of the 11 kernel-certified `Nat` operations!
  const entryDirectKind = fnIdxToNatOp.get(mod.entry)
  if (entryDirectKind) {
    const entryFn = mod.fns[mod.entry]
    const argExprs: FoU64Expr[] = entryFn.params.map(p => ({ tag: "u64Decode", tree: { tag: "var", name: p } }))
    let newBody: FoExpr
    if (entryDirectKind === "min" || entryDirectKind === "max") {
      // Return winning original Nat tree in O(1) with zero re-encoding!
      const cond: FoExpr = {
        tag: "u64Bool",
        expr: { tag: "u64Le", a: argExprs[0], b: argExprs[1] },
      }
      newBody = entryDirectKind === "min"
        ? { tag: "if", cond, then: { tag: "var", name: entryFn.params[0] }, els: { tag: "var", name: entryFn.params[1] } }
        : { tag: "if", cond, then: { tag: "var", name: entryFn.params[1] }, els: { tag: "var", name: entryFn.params[0] } }
    } else {
      newBody = buildDirectU64Op(entryDirectKind, argExprs)
    }
    opsLowered.add(entryDirectKind)
    return {
      module: { fns: [{ ...entryFn, body: newBody }], entry: 0, memWords: mod.memWords },
      applied: true,
      opsLowered: [...opsLowered],
      fusedOps: 1,
    }
  }

  if (fnIdxToNatOp.size === 0) {
    return { module: mod, applied: false, opsLowered: [], fusedOps: 0 }
  }

  // 2. Lift maximal connected Nat arithmetic regions inside every non-Nat function body
  const toU64 = (e: FoExpr): FoU64Expr => {
    const k = tryDecodeConstNat(e)
    if (k !== null) return { tag: "u64Const", value: k }
    if (e.tag === "fork" && e.l.tag === "leaf") {
      fusedOps++
      return { tag: "u64Succ", a: toU64(e.r) }
    }
    if (e.tag === "snd") {
      // `nat_pred(n)` inside an already-typed Nat region lowers to saturating predecessor
      fusedOps++
      return { tag: "u64Pred", a: toU64(e.x) }
    }
    if (e.tag === "call") {
      const kind = fnIdxToNatOp.get(e.fnIdx)
      if (kind && kind !== "le" && kind !== "lt" && e.args.length === NAT_OP_ARITY[kind]) {
        opsLowered.add(kind)
        fusedOps++
        return buildDirectU64Value(kind, e.args.map(toU64))
      }
    }
    if (e.tag === "u64Nat") return e.expr
    return { tag: "u64Decode", tree: rewriteTree(e) }
  }

  const rewriteTree = (e: FoExpr): FoExpr => {
    switch (e.tag) {
      case "var": case "leaf": case "const": case "trap": case "u64Nat": case "u64Word": case "u64Bool": return e
      case "stem": return { tag: "stem", a: rewriteTree(e.a) }
      case "fork": return { tag: "fork", l: rewriteTree(e.l), r: rewriteTree(e.r) }
      case "fst": return { tag: "fst", x: rewriteTree(e.x) }
      case "snd": return { tag: "snd", x: rewriteTree(e.x) }
      case "not": return { tag: "not", x: rewriteTree(e.x) }
      case "isTag": return { tag: "isTag", target: e.target, x: rewriteTree(e.x) }
      case "eq": return { tag: "eq", a: rewriteTree(e.a), b: rewriteTree(e.b) }
      case "apply": return { tag: "apply", f: rewriteTree(e.f), x: rewriteTree(e.x) }
      case "memLoad": return { tag: "memLoad", idx: rewriteTree(e.idx) }
      case "memStore": return { tag: "memStore", idx: rewriteTree(e.idx), val: rewriteTree(e.val), body: rewriteTree(e.body) }
      case "let": return { tag: "let", name: e.name, val: rewriteTree(e.val), body: rewriteTree(e.body) }
      case "if": return { tag: "if", cond: rewriteTree(e.cond), then: rewriteTree(e.then), els: rewriteTree(e.els) }
      case "triage":
        return {
          ...e,
          scrut: rewriteTree(e.scrut),
          onLeaf: rewriteTree(e.onLeaf),
          onStem: rewriteTree(e.onStem),
          onFork: rewriteTree(e.onFork),
        }
      case "call": {
        const kind = fnIdxToNatOp.get(e.fnIdx)
        if (kind && e.args.length === NAT_OP_ARITY[kind]) {
          opsLowered.add(kind)
          fusedOps++
          return buildDirectU64Op(kind, e.args.map(toU64))
        }
        return { tag: "call", fnIdx: e.fnIdx, args: e.args.map(rewriteTree) }
      }
    }
  }

  const newFns = mod.fns.map((f, idx) => (fnIdxToNatOp.has(idx) ? f : { ...f, body: rewriteTree(f.body) }))
  if (opsLowered.size === 0) {
    return { module: mod, applied: false, opsLowered: [], fusedOps: 0 }
  }

  // 3. Inter-procedural cross-function U64 region fusion: inline pure non-recursive `u64Nat` peer calls
  //    directly into callers' `FoU64Expr` DAGs (`u64Decode(call(peer, args))` -> fused `FoU64Expr`),
  //    eliminating intermediate unary `Nat` tree allocations across helper boundaries!
  const pureU64Peers = new Map<number, { params: string[]; expr: FoU64Expr }>()
  for (let i = 0; i < newFns.length; i++) {
    if (i === mod.entry || fnIdxToNatOp.has(i)) continue
    const b = newFns[i].body
    if (b.tag === "u64Nat") {
      const callees = new Set<number>()
      collectFoCallees(b, callees)
      if (!callees.has(i)) {
        pureU64Peers.set(i, { params: newFns[i].params, expr: b.expr })
      }
    }
  }
  if (pureU64Peers.size > 0) {
    const substU64 = (u: FoU64Expr, env: Map<string, FoU64Expr>): FoU64Expr => {
      switch (u.tag) {
        case "u64Const": return u
        case "u64Var": return env.get(u.name) ?? u
        case "u64Decode":
          if (u.tree.tag === "var" && env.has(u.tree.name)) return env.get(u.tree.name)!
          return u
        case "u64Call": return { tag: "u64Call", fnIdx: u.fnIdx, args: u.args.map(a => substU64(a, env)) }
        case "u64Dbl": return { tag: "u64Dbl", a: substU64(u.a, env) }
        case "u64Halve": return { tag: "u64Halve", a: substU64(u.a, env) }
        case "u64Log2": return { tag: "u64Log2", a: substU64(u.a, env) }
        case "u64Succ": return { tag: "u64Succ", a: substU64(u.a, env) }
        case "u64Pred": return { tag: "u64Pred", a: substU64(u.a, env) }
        case "u64Add": return { tag: "u64Add", a: substU64(u.a, env), b: substU64(u.b, env) }
        case "u64Sub": return { tag: "u64Sub", a: substU64(u.a, env), b: substU64(u.b, env) }
        case "u64Mul": return { tag: "u64Mul", a: substU64(u.a, env), b: substU64(u.b, env) }
        case "u64Dist": return { tag: "u64Dist", a: substU64(u.a, env), b: substU64(u.b, env) }
        case "u64Min": return { tag: "u64Min", a: substU64(u.a, env), b: substU64(u.b, env) }
        case "u64Max": return { tag: "u64Max", a: substU64(u.a, env), b: substU64(u.b, env) }
      }
    }
    const fuseU64Calls = (u: FoU64Expr, depth: number): FoU64Expr => {
      if (depth > 8) return u
      if (u.tag === "u64Decode" && u.tree.tag === "call") {
        const peer = pureU64Peers.get(u.tree.fnIdx)
        if (peer && peer.params.length === u.tree.args.length) {
          const env = new Map<string, FoU64Expr>()
          for (let j = 0; j < peer.params.length; j++) {
            const argE = u.tree.args[j]
            const k = tryDecodeConstNat(argE)
            const argU64: FoU64Expr =
              k !== null ? { tag: "u64Const", value: k }
                : argE.tag === "u64Nat" ? argE.expr
                  : { tag: "u64Decode", tree: argE }
            env.set(peer.params[j], fuseU64Calls(argU64, depth + 1))
          }
          fusedOps++
          return fuseU64Calls(substU64(peer.expr, env), depth + 1)
        }
      }
      if (u.tag === "u64Decode" && u.tree.tag === "u64Nat") {
        return fuseU64Calls(u.tree.expr, depth + 1)
      }
      switch (u.tag) {
        case "u64Const": case "u64Var": case "u64Decode": return u
        case "u64Call": return { tag: "u64Call", fnIdx: u.fnIdx, args: u.args.map(a => fuseU64Calls(a, depth)) }
        case "u64Dbl": return { tag: "u64Dbl", a: fuseU64Calls(u.a, depth) }
        case "u64Halve": return { tag: "u64Halve", a: fuseU64Calls(u.a, depth) }
        case "u64Log2": return { tag: "u64Log2", a: fuseU64Calls(u.a, depth) }
        case "u64Succ": return { tag: "u64Succ", a: fuseU64Calls(u.a, depth) }
        case "u64Pred": return { tag: "u64Pred", a: fuseU64Calls(u.a, depth) }
        case "u64Add": return { tag: "u64Add", a: fuseU64Calls(u.a, depth), b: fuseU64Calls(u.b, depth) }
        case "u64Sub": return { tag: "u64Sub", a: fuseU64Calls(u.a, depth), b: fuseU64Calls(u.b, depth) }
        case "u64Mul": return { tag: "u64Mul", a: fuseU64Calls(u.a, depth), b: fuseU64Calls(u.b, depth) }
        case "u64Dist": return { tag: "u64Dist", a: fuseU64Calls(u.a, depth), b: fuseU64Calls(u.b, depth) }
        case "u64Min": return { tag: "u64Min", a: fuseU64Calls(u.a, depth), b: fuseU64Calls(u.b, depth) }
        case "u64Max": return { tag: "u64Max", a: fuseU64Calls(u.a, depth), b: fuseU64Calls(u.b, depth) }
      }
    }
    const fuseInExpr = (e: FoExpr): FoExpr => {
      switch (e.tag) {
        case "var": case "leaf": case "const": case "trap": return e
        case "u64Nat": return { tag: "u64Nat", expr: fuseU64Calls(e.expr, 0) }
        case "u64Word": return { tag: "u64Word", expr: fuseU64Calls(e.expr, 0) }
        case "u64Bool":
          return {
            tag: "u64Bool",
            expr: { tag: e.expr.tag, a: fuseU64Calls(e.expr.a, 0), b: fuseU64Calls(e.expr.b, 0) },
          }
        case "stem": return { tag: "stem", a: fuseInExpr(e.a) }
        case "fork": return { tag: "fork", l: fuseInExpr(e.l), r: fuseInExpr(e.r) }
        case "fst": return { tag: "fst", x: fuseInExpr(e.x) }
        case "snd": return { tag: "snd", x: fuseInExpr(e.x) }
        case "not": return { tag: "not", x: fuseInExpr(e.x) }
        case "isTag": return { tag: "isTag", target: e.target, x: fuseInExpr(e.x) }
        case "eq": return { tag: "eq", a: fuseInExpr(e.a), b: fuseInExpr(e.b) }
        case "apply": return { tag: "apply", f: fuseInExpr(e.f), x: fuseInExpr(e.x) }
        case "memLoad": return { tag: "memLoad", idx: fuseInExpr(e.idx) }
        case "memStore": return { tag: "memStore", idx: fuseInExpr(e.idx), val: fuseInExpr(e.val), body: fuseInExpr(e.body) }
        case "let": return { tag: "let", name: e.name, val: fuseInExpr(e.val), body: fuseInExpr(e.body) }
        case "if": return { tag: "if", cond: fuseInExpr(e.cond), then: fuseInExpr(e.then), els: fuseInExpr(e.els) }
        case "triage":
          return {
            ...e,
            scrut: fuseInExpr(e.scrut),
            onLeaf: fuseInExpr(e.onLeaf),
            onStem: fuseInExpr(e.onStem),
            onFork: fuseInExpr(e.onFork),
          }
        case "call": return { tag: "call", fnIdx: e.fnIdx, args: e.args.map(fuseInExpr) }
      }
    }
    for (let i = 0; i < newFns.length; i++) {
      if (fnIdxToNatOp.has(i)) continue
      newFns[i] = { ...newFns[i], body: fuseInExpr(newFns[i].body) }
    }
  }

  const compacted = compactReachableFoModule({ fns: newFns, entry: mod.entry, memWords: mod.memWords })
  return {
    module: compacted,
    applied: true,
    opsLowered: [...opsLowered],
    fusedOps,
  }
}

/// Inter-procedural recursive `Nat -> Nat` worker/wrapper promotion (`promoteModuleUnboxedNat`):
/// Detects self-recursive `Nat` functions (e.g. `sum_to_n`, `fact`, `fib`, tail-recursive `Nat` loops)
/// inside a `FoModule`, lifts the recursion into an internal pure unboxed `WFunc` (`isWordFn: true`)
/// worker running 100% in 64-bit registers with direct `WInstr.Call` / TCE loops, and wraps the outer
/// entry `WTFunc` with ONE unary-Nat decode at entry and ONE unary-Nat encode at exit (trapping cleanly
/// back to Tier-0 Disp on overflow or non-Nat input).
export function promoteModuleUnboxedNat(mod: FoModule): {
  module: FoModule
  promoted: boolean
  workerNames: string[]
} {
  const fns = mod.fns.map(f => ({ ...f }))
  const workerNames: string[] = []

  const tryPromoteSelfRec = (fnIdx: number): boolean => {
    const fn = fns[fnIdx]
    if (fn.isWordFn || fn.params.length === 0) return false
    const paramSet = new Set(fn.params)
    const workerIdx = fns.length
    let sawSelfCall = false

    const liftU64Arg = (e: FoExpr): FoU64Expr | null => {
      const k = tryDecodeConstNat(e)
      if (k !== null) return { tag: "u64Const", value: k }
      if (e.tag === "var" && paramSet.has(e.name)) return { tag: "u64Var", name: e.name }
      if (e.tag === "snd") {
        const inner = liftU64Arg(e.x)
        return inner ? { tag: "u64Pred", a: inner } : null
      }
      if (e.tag === "fork" && e.l.tag === "leaf") {
        const inner = liftU64Arg(e.r)
        return inner ? { tag: "u64Succ", a: inner } : null
      }
      if (e.tag === "call" && e.fnIdx === fnIdx && e.args.length === fn.params.length) {
        const liftedArgs: FoU64Expr[] = []
        for (const a of e.args) {
          const la = liftU64Arg(a)
          if (!la) return null
          liftedArgs.push(la)
        }
        sawSelfCall = true
        return { tag: "u64Call", fnIdx: workerIdx, args: liftedArgs }
      }
      if (e.tag === "u64Nat") return liftU64Expr(e.expr)
      return null
    }

    const liftU64Expr = (u: FoU64Expr): FoU64Expr | null => {
      switch (u.tag) {
        case "u64Const": return u
        case "u64Var": return paramSet.has(u.name) ? u : null
        case "u64Decode": return liftU64Arg(u.tree)
        case "u64Call": {
          const args = u.args.map(liftU64Expr)
          return args.every(Boolean) ? { tag: "u64Call", fnIdx: u.fnIdx, args: args as FoU64Expr[] } : null
        }
        case "u64Dbl": case "u64Halve": case "u64Log2": case "u64Succ": case "u64Pred": {
          const a = liftU64Expr(u.a)
          return a ? { tag: u.tag, a } : null
        }
        case "u64Add": case "u64Sub": case "u64Mul": case "u64Dist": case "u64Min": case "u64Max": {
          const a = liftU64Expr(u.a)
          const b = liftU64Expr(u.b)
          return a && b ? { tag: u.tag, a, b } : null
        }
      }
    }

    const liftCond = (c: FoExpr): FoExpr | null => {
      if (c.tag === "isTag" && c.target === 0) {
        const a = liftU64Arg(c.x)
        return a ? { tag: "u64Bool", expr: { tag: "u64Eq", a, b: { tag: "u64Const", value: 0n } } } : null
      }
      if (c.tag === "u64Bool") {
        const a = liftU64Expr(c.expr.a)
        const b = liftU64Expr(c.expr.b)
        return a && b ? { tag: "u64Bool", expr: { tag: c.expr.tag, a, b } } : null
      }
      if (c.tag === "eq") {
        const a = liftU64Arg(c.a)
        const b = liftU64Arg(c.b)
        return a && b ? { tag: "u64Bool", expr: { tag: "u64Eq", a, b } } : null
      }
      return null
    }

    const liftBody = (e: FoExpr): FoExpr | null => {
      if (e.tag === "if") {
        const c = liftCond(e.cond)
        const th = liftBody(e.then)
        const el = liftBody(e.els)
        return c && th && el ? { tag: "if", cond: c, then: th, els: el } : null
      }
      const w = liftU64Arg(e)
      return w ? { tag: "u64Word", expr: w } : null
    }

    const workerBody = liftBody(fn.body)
    if (!workerBody || !sawSelfCall) return false

    const workerName = `${fn.name}__u64_worker`
    fns.push({
      name: workerName,
      params: [...fn.params],
      body: workerBody,
      isWordFn: true,
    })
    fns[fnIdx] = {
      ...fn,
      body: {
        tag: "u64Nat",
        expr: {
          tag: "u64Call",
          fnIdx: workerIdx,
          args: fn.params.map(p => ({ tag: "u64Decode", tree: { tag: "var", name: p } })),
        },
      },
    }
    workerNames.push(workerName)
    return true
  }

  const origLen = fns.length
  for (let i = 0; i < origLen; i++) {
    tryPromoteSelfRec(i)
  }
  if (workerNames.length === 0) return { module: mod, promoted: false, workerNames: [] }
  return {
    module: compactReachableFoModule({ fns, entry: mod.entry, memWords: mod.memWords }),
    promoted: true,
    workerNames,
  }
}

// ---- 4. Pillar 2: Layer 1 Proof-Producing Disp E-Graph Pass (`optimizeFoWithEgraph`)

/// Pre-lowering algebraic, deforestation, and `DiffList`/`SnocList` `Equiv` rule subset
/// (excludes `u64_*` lifts so `optimizeFoWithEgraph` composes cleanly BEFORE `lowerUnboxedNatRegions`).
export const FO_EGRAPH_RULES: readonly DispRewriteRule[] = DISP_EQUIV_AND_LAW_RULES.filter(
  r => !r.name.startsWith("u64_") && !r.name.endsWith("_U64") && !r.name.endsWith("_BinNat"),
)

const LIST_OP_BY_NAME: Readonly<Record<string, ListOpKind>> = {
  append: "append",
  reverse: "reverse",
  length: "length",
  map: "map",
  filter: "filter",
}

const LIST_OP_ARITY: Readonly<Record<ListOpKind, number>> = {
  append: 2, reverse: 1, length: 1, map: 2, filter: 2,
}

export interface FoEgraphRewriteRecord {
  fnName: string
  costBefore: number
  costAfter: number
  rulesUsed: string[]
  lemmasUsed: string[]
  proofSteps: ProofStep[]
  /// Exact lifted source & extracted target `DispTerm`s for live Disp kernel proof verification.
  beforeTerm?: DispTerm
  afterTerm?: DispTerm
  /// True when exact MaxSAT DAG extraction emitted `Let`-shared subterms.
  dagSharedBindings?: number
}

export interface FoEgraphOptResult {
  module: FoModule
  improved: boolean
  rulesUsed: string[]
  lemmasUsed: string[]
  rewrites: FoEgraphRewriteRecord[]
  /// Exact `fnIdx -> NatOpKind` map after compaction, for downstream `lowerUnboxedNatRegions`.
  natOpsByFnIdx: Map<number, NatOpKind>
}

/// Optimize a `FoModule` using the Layer 1 proof-producing Disp e-graph (`DispEGraph`):
///   - Applies `Equiv` repr swaps (`DiffList` + `to(from(x)) => x` fusion, O(n^2) `reverse` -> O(n)
///     tail-recursive `rev_append` accumulator) and `lib/search/laws.disp` deforestation/algebraic
///     laws (`map . map`, `filter . filter`, `rev . rev`, `append([], xs)`, `append(xs, [])`,
///     `length(map(xs, f))`, `length(reverse(xs))`, `Nat` identities).
///   - Lowers fused `comp`/`and_pred` pipelines into zero-closure native `FO_IR` peers and compacts dead peers.
///   - Emits exact `ProofStep[]` & `lemmasUsed` receipts referencing Disp `Path`/`Equiv` laws.
export function optimizeFoWithEgraph(
  mod: FoModule,
  opts: {
    listHandles?: ListHandles
    natHandles?: NatHandles
    entryHandle?: number
    provenance?: FoExtractProvenance
    /// Rewrite O(n^2) `reverse` into O(n) tail-recursive `DiffList` accumulator (`rev_append`, default: true).
    rewriteReverseToDiffList?: boolean
    /// Enable exact MaxSAT DAG extraction (`extractOptimalDagWithSat`) for shared subterm `Let` sharing (default: true).
    dagExtract?: boolean
    /// Optional custom `DispRewriteRule[]` (e.g. rules mined via `mineDispTermRules`).
    extraRules?: readonly DispRewriteRule[]
    /// Optional calibrated cost function for e-graph extraction.
    costFn?: (op: string, childCosts: number[]) => number
  } = {},
): FoEgraphOptResult {
  const fnIdxToListOp = new Map<number, ListOpKind>()
  const listOpToFnIdx = new Map<ListOpKind, number>()
  const fnIdxToNatOp = new Map<number, NatOpKind>()
  const natOpToFnIdx = new Map<NatOpKind, number>()

  const regList = (idx: number, kind: ListOpKind) => {
    fnIdxToListOp.set(idx, kind)
    if (!listOpToFnIdx.has(kind)) listOpToFnIdx.set(kind, idx)
  }
  const regNat = (idx: number, kind: NatOpKind) => {
    fnIdxToNatOp.set(idx, kind)
    if (!natOpToFnIdx.has(kind)) natOpToFnIdx.set(kind, idx)
  }

  if (opts.provenance) {
    const rawToOpt = new Map<number, number>(opts.provenance.remap)
    for (const p of opts.provenance.peerTable) {
      const optIdx = rawToOpt.get(p.fnIdx)
      if (optIdx === undefined || !mod.fns[optIdx]) continue
      const lk = opts.listHandles?.byHandle.get(p.handle)
      if (lk && mod.fns[optIdx].params.length === LIST_OP_ARITY[lk]) regList(optIdx, lk)
      const nk = opts.natHandles?.byHandle.get(p.handle)
      if (nk && mod.fns[optIdx].params.length === NAT_OP_ARITY[nk]) regNat(optIdx, nk)
    }
    if (opts.entryHandle !== undefined) {
      const lk = opts.listHandles?.byHandle.get(opts.entryHandle)
      if (lk && mod.fns[mod.entry]?.params.length === LIST_OP_ARITY[lk]) regList(mod.entry, lk)
      const nk = opts.natHandles?.byHandle.get(opts.entryHandle)
      if (nk && mod.fns[mod.entry]?.params.length === NAT_OP_ARITY[nk]) regNat(mod.entry, nk)
    }
  }
  for (let i = 0; i < mod.fns.length; i++) {
    if (!opts.listHandles && !fnIdxToListOp.has(i)) {
      const lk = LIST_OP_BY_NAME[mod.fns[i].name]
      if (lk && mod.fns[i].params.length === LIST_OP_ARITY[lk]) regList(i, lk)
    }
    if (!opts.natHandles && !fnIdxToNatOp.has(i)) {
      const nk = NAT_OP_BY_NAME[mod.fns[i].name]
      if (nk && mod.fns[i].params.length === NAT_OP_ARITY[nk]) regNat(i, nk)
    }
  }

  const fns: FoFunc[] = mod.fns.map(f => ({ ...f }))
  const rewrites: FoEgraphRewriteRecord[] = []
  let helperCounter = 0

  // Helper: ensure an O(n) tail-recursive `rev_append(xs, acc)` peer exists (replaces O(n^2) `reverse`!)
  let revAccIdx = -1
  const ensureRevAccPeer = (): number => {
    if (revAccIdx >= 0) return revAccIdx
    revAccIdx = fns.length
    fns.push({
      name: "__egraph_rev_acc",
      params: ["__xs", "__acc"],
      body: {
        tag: "if",
        cond: { tag: "isTag", target: 0, x: { tag: "var", name: "__xs" } },
        then: { tag: "var", name: "__acc" },
        els: {
          tag: "call",
          fnIdx: revAccIdx,
          args: [
            { tag: "snd", x: { tag: "var", name: "__xs" } },
            { tag: "fork", l: { tag: "fst", x: { tag: "var", name: "__xs" } }, r: { tag: "var", name: "__acc" } },
          ],
        },
      },
    })
    return revAccIdx
  }

  // Helper: create a zero-closure fused `map(xs, g . f)` peer!
  const makeFusedMapPeer = (fnCount: number): number => {
    const idx = fns.length
    const fParams = Array.from({ length: fnCount }, (_, i) => `__f${i}`)
    let elemExpr: FoExpr = { tag: "fst", x: { tag: "var", name: "__xs" } }
    // `fParams` ordered innermost-first: apply f0, then f1, ...
    for (const fp of fParams) elemExpr = { tag: "apply", f: { tag: "var", name: fp }, x: elemExpr }
    fns.push({
      name: `__egraph_map_fuse_${helperCounter++}`,
      params: ["__xs", ...fParams],
      body: {
        tag: "if",
        cond: { tag: "isTag", target: 0, x: { tag: "var", name: "__xs" } },
        then: { tag: "leaf" },
        els: {
          tag: "fork",
          l: elemExpr,
          r: {
            tag: "call",
            fnIdx: idx,
            args: [
              { tag: "snd", x: { tag: "var", name: "__xs" } },
              ...fParams.map(p => ({ tag: "var" as const, name: p })),
            ],
          },
        },
      },
    })
    return idx
  }

  // Helper: create a zero-closure fused `filter(xs, p && q)` peer!
  const makeFusedFilterPeer = (predCount: number): number => {
    const idx = fns.length
    const pParams = Array.from({ length: predCount }, (_, i) => `__p${i}`)
    const recCall: FoExpr = {
      tag: "call",
      fnIdx: idx,
      args: [
        { tag: "snd", x: { tag: "var", name: "__xs" } },
        ...pParams.map(p => ({ tag: "var" as const, name: p })),
      ],
    }
    let body: FoExpr = { tag: "fork", l: { tag: "var", name: "__h" }, r: recCall }
    for (let i = pParams.length - 1; i >= 0; i--) {
      body = {
        tag: "if",
        cond: { tag: "apply", f: { tag: "var", name: pParams[i] }, x: { tag: "var", name: "__h" } },
        then: body,
        els: recCall,
      }
    }
    fns.push({
      name: `__egraph_filter_fuse_${helperCounter++}`,
      params: ["__xs", ...pParams],
      body: {
        tag: "if",
        cond: { tag: "isTag", target: 0, x: { tag: "var", name: "__xs" } },
        then: { tag: "leaf" },
        els: {
          tag: "let",
          name: "__h",
          val: { tag: "fst", x: { tag: "var", name: "__xs" } },
          body,
        },
      },
    })
    return idx
  }

  // Helper: ensure `Nat.dbl(x)` peer exists if e-graph turns `add(x, x) -> dbl(x)`
  const ensureNatDblPeer = (): number => {
    const existing = natOpToFnIdx.get("dbl")
    if (existing !== undefined) return existing
    const idx = fns.length
    fns.push({
      name: "Nat.dbl",
      params: ["__n"],
      body: {
        tag: "if",
        cond: { tag: "isTag", target: 0, x: { tag: "var", name: "__n" } },
        then: { tag: "leaf" },
        els: {
          tag: "fork",
          l: { tag: "leaf" },
          r: {
            tag: "fork",
            l: { tag: "leaf" },
            r: { tag: "call", fnIdx: idx, args: [{ tag: "snd", x: { tag: "var", name: "__n" } }] },
          },
        },
      },
    })
    regNat(idx, "dbl")
    return idx
  }

  // Special case: top-level `reverse` itself -> O(n) tail-recursive `DiffList` accumulator!
  const useDiffListRev = opts.rewriteReverseToDiffList !== false
  if (useDiffListRev && fnIdxToListOp.get(mod.entry) === "reverse") {
    const entryFn = fns[mod.entry]
    const accIdx = ensureRevAccPeer()
    fns[mod.entry] = {
      ...entryFn,
      body: { tag: "call", fnIdx: accIdx, args: [{ tag: "var", name: entryFn.params[0] }, { tag: "leaf" }] },
    }
    rewrites.push({
      fnName: entryFn.name,
      costBefore: 100,
      costAfter: 12,
      rulesUsed: ["diff_list_reverse_acc"],
      lemmasUsed: ["DiffList.rev_append_equiv"],
      proofSteps: [{ ruleName: "diff_list_reverse_acc", lemma: "DiffList.rev_append_equiv", forward: true, fromClass: 0, toClass: 1 }],
    })
    let remapOut: ReadonlyMap<number, number> = new Map()
    const compacted = compactReachableFoModule({ fns, entry: mod.entry, memWords: mod.memWords }, r => { remapOut = r })
    const remappedNat = new Map<number, NatOpKind>()
    for (const [oldIdx, kind] of fnIdxToNatOp) {
      const ni = remapOut.get(oldIdx)
      if (ni !== undefined) remappedNat.set(ni, kind)
    }
    return {
      module: compacted,
      improved: true,
      rulesUsed: ["diff_list_reverse_acc"],
      lemmasUsed: ["DiffList.rev_append_equiv"],
      rewrites,
      natOpsByFnIdx: remappedNat,
    }
  }

  const isAlgebraicCall = (e: FoExpr): boolean => {
    if (e.tag !== "call") return false
    return fnIdxToListOp.has(e.fnIdx) || fnIdxToNatOp.has(e.fnIdx)
  }

  /// Optimize a maximal algebraic `FO_IR` subexpression via `DispEGraph`, preserving opaque subterms.
  const optimizeRegion = (root: FoExpr, fnName: string): FoExpr => {
    const opaqueByKey = new Map<string, FoExpr>()
    const opaqueByStr = new Map<string, string>()
    let opqCounter = 0

    const makeOpaque = (sub: FoExpr): DispTerm => {
      if (sub.tag === "var") return T.v(sub.name)
      const sig = JSON.stringify(sub)
      let key = opaqueByStr.get(sig)
      if (!key) {
        key = `__opq_${opqCounter++}`
        opaqueByStr.set(sig, key)
        opaqueByKey.set(key, sub)
      }
      return T.c(key)
    }

    const lift = (e: FoExpr): DispTerm => {
      if (e.tag === "leaf") return T.nil()
      if (e.tag === "var") return T.v(e.name)
      if (e.tag === "fork" && e.l.tag === "leaf") {
        // Could be `succ(n)` or `cons(nil, tl)` — lift as `succ` only inside Nat context; keep generic via `cons` otherwise
        return T.cons(lift(e.l), lift(e.r))
      }
      if (e.tag === "call") {
        const lk = fnIdxToListOp.get(e.fnIdx)
        if (lk === "append" && e.args.length === 2) return T.append(lift(e.args[0]), lift(e.args[1]))
        if (lk === "reverse" && e.args.length === 1) return T.rev(lift(e.args[0]))
        if (lk === "length" && e.args.length === 1) return T.len(lift(e.args[0]))
        if (lk === "map" && e.args.length === 2) return T.map(lift(e.args[0]), makeOpaque(e.args[1]))
        if (lk === "filter" && e.args.length === 2) return T.filter(lift(e.args[0]), makeOpaque(e.args[1]))
        const nk = fnIdxToNatOp.get(e.fnIdx)
        const liftNat = (a: FoExpr): DispTerm => {
          const k = tryDecodeConstNat(a)
          if (k === 0n) return T.zero()
          if (k === 1n) return T.succ(T.zero())
          return lift(a)
        }
        if (nk === "add" && e.args.length === 2) return T.add(liftNat(e.args[0]), liftNat(e.args[1]))
        if (nk === "mul" && e.args.length === 2) return T.mul(liftNat(e.args[0]), liftNat(e.args[1]))
        if (nk === "dbl" && e.args.length === 1) return T.dbl(liftNat(e.args[0]))
        if (nk === "sub" && e.args.length === 2) return T.sub(liftNat(e.args[0]), liftNat(e.args[1]))
      }
      return makeOpaque(e)
    }

    const lifted = lift(root)
    const allRules = opts.extraRules && opts.extraRules.length > 0
      ? [...FO_EGRAPH_RULES, ...opts.extraRules]
      : FO_EGRAPH_RULES
    // Prevent circular definitional collapse (e.g. rewriting `Nat.dbl(n) := Nat.add(n, n)` into `Nat.dbl(n)`).
    const ownNatOp = fnIdxToNatOp.get(currentFnIdx)
    const ownListOp = fnIdxToListOp.get(currentFnIdx)
    const forbiddenOps = new Set<string>()
    if (ownNatOp) forbiddenOps.add(ownNatOp)
    if (ownListOp) {
      forbiddenOps.add(ownListOp === "reverse" ? "rev" : ownListOp === "length" ? "len" : ownListOp)
    }
    const patUsesForbidden = (p: DispRewriteRule["rhs"]): boolean => {
      if (p.kind === "pvar") return false
      if (forbiddenOps.has(p.op)) return true
      return p.args.some(patUsesForbidden)
    }
    const rules = forbiddenOps.size > 0
      ? allRules.filter(r => !patUsesForbidden(r.rhs) && !(r.bidirectional && patUsesForbidden(r.lhs)))
      : allRules
    const opt = optimizeDispTerm(lifted, { rules, costFn: opts.costFn ?? defaultDispCost })

    // Optional MaxSAT DAG-aware extraction: when the saturated e-graph has shared non-trivial subterms
    // (`dag.sharedClasses > 0 && dag.dagCost < dag.unrolledTreeCost`), bind shared e-classes via `Let`
    // so each shared subexpression evaluates ONCE instead of being duplicated!
    let dagPlan: {
      selected: Map<number, { op: string; children: number[] }>
      rootClass: number
      sharedIds: Set<number>
      dagCost: number
      term: DispTerm
    } | null = null
    if (opts.dagExtract !== false && opt.snapshot.classes.size > 1 && opt.snapshot.classes.size <= 48) {
      try {
        const dag = extractOptimalDagWithSat(opt.snapshot)
        if (dag.sharedClasses > 0 && dag.dagCost < dag.unrolledTreeCost) {
          const refCounts = new Map<number, number>()
          const countRefs = (cid: number) => {
            refCounts.set(cid, (refCounts.get(cid) ?? 0) + 1)
            if (refCounts.get(cid)! > 1) return
            const n = dag.selectedNodes.get(cid)
            if (n) for (const ch of n.children) countRefs(ch)
          }
          countRefs(opt.snapshot.rootClass)
          const nonTrivial = (op: string) =>
            !op.startsWith("var:") && !op.startsWith("const:") &&
            op !== "nil" && op !== "zero" && !op.startsWith("to:") && !op.startsWith("from:") &&
            op !== "dl_nil" && op !== "comp" && op !== "and_pred"
          const sharedIds = new Set<number>()
          for (const [cid, cnt] of refCounts) {
            const n = dag.selectedNodes.get(cid)
            if (cnt > 1 && n && nonTrivial(n.op)) sharedIds.add(cid)
          }
          if (sharedIds.size > 0) {
            dagPlan = {
              selected: dag.selectedNodes,
              rootClass: opt.snapshot.rootClass,
              sharedIds,
              dagCost: dag.dagCost,
              term: dag.term,
            }
          }
        }
      } catch {
        // Fall back cleanly to greedy tree extraction
      }
    }
    if (!opt.improved && !dagPlan) return root

    // Lower extracted `DispTerm` back into zero-closure native `FO_IR`!
    const flattenComp = (t: DispTerm): FoExpr[] | null => {
      if (t.op === "comp" && t.args.length === 2) {
        // `comp(g, f)` applies `f` FIRST, then `g`
        const inner = flattenComp(t.args[1])
        const outer = flattenComp(t.args[0])
        return inner && outer ? [...inner, ...outer] : null
      }
      const lowered = lowerTerm(t)
      return lowered ? [lowered] : null
    }

    const flattenAndPred = (t: DispTerm): FoExpr[] | null => {
      if (t.op === "and_pred" && t.args.length === 2) {
        const l = flattenAndPred(t.args[0])
        const r = flattenAndPred(t.args[1])
        return l && r ? [...l, ...r] : null
      }
      const lowered = lowerTerm(t)
      return lowered ? [lowered] : null
    }

    // Flatten right-associated `DiffList` chain (`dl_append(a, dl_append(b, c))`) directly to `append`
    const lowerDiffList = (t: DispTerm, tail: FoExpr): FoExpr | null => {
      if (t.op === "dl_nil") return tail
      if (t.op === "to:DiffList" && t.args.length === 1) {
        const xs = lowerTerm(t.args[0])
        if (!xs) return null
        if (tail.tag === "leaf") return xs
        const appIdx = listOpToFnIdx.get("append")
        if (appIdx === undefined) return null
        return { tag: "call", fnIdx: appIdx, args: [xs, tail] }
      }
      if (t.op === "dl_append" && t.args.length === 2) {
        const right = lowerDiffList(t.args[1], tail)
        if (!right) return null
        return lowerDiffList(t.args[0], right)
      }
      return null
    }

    const lowerTerm = (t: DispTerm): FoExpr | null => {
      if (t.op.startsWith("var:")) return { tag: "var", name: t.op.slice(4) }
      if (t.op.startsWith("const:")) return opaqueByKey.get(t.op.slice(6)) ?? null
      switch (t.op) {
        case "nil":
        case "zero":
          return { tag: "leaf" }
        case "succ": {
          const n = lowerTerm(t.args[0])
          return n ? { tag: "fork", l: { tag: "leaf" }, r: n } : null
        }
        case "cons": {
          const h = lowerTerm(t.args[0])
          const tl = lowerTerm(t.args[1])
          return h && tl ? { tag: "fork", l: h, r: tl } : null
        }
        case "from:DiffList":
          return lowerDiffList(t.args[0], { tag: "leaf" })
        case "from:SnocList": {
          const inner = t.args[0]
          if (inner.op === "snoc_rev" && inner.args[0]?.op === "to:SnocList") {
            const xs = lowerTerm(inner.args[0].args[0])
            if (!xs) return null
            if (useDiffListRev) {
              return { tag: "call", fnIdx: ensureRevAccPeer(), args: [xs, { tag: "leaf" }] }
            }
            const rIdx = listOpToFnIdx.get("reverse")
            return rIdx !== undefined ? { tag: "call", fnIdx: rIdx, args: [xs] } : null
          }
          return null
        }
        case "append": {
          const appIdx = listOpToFnIdx.get("append")
          if (appIdx === undefined) return null
          const a = lowerTerm(t.args[0])
          const b = lowerTerm(t.args[1])
          return a && b ? { tag: "call", fnIdx: appIdx, args: [a, b] } : null
        }
        case "rev": {
          const xs = lowerTerm(t.args[0])
          if (!xs) return null
          if (useDiffListRev) return { tag: "call", fnIdx: ensureRevAccPeer(), args: [xs, { tag: "leaf" }] }
          const rIdx = listOpToFnIdx.get("reverse")
          return rIdx !== undefined ? { tag: "call", fnIdx: rIdx, args: [xs] } : null
        }
        case "len": {
          const lIdx = listOpToFnIdx.get("length")
          const xs = lowerTerm(t.args[0])
          return lIdx !== undefined && xs ? { tag: "call", fnIdx: lIdx, args: [xs] } : null
        }
        case "map": {
          const xs = lowerTerm(t.args[0])
          if (!xs) return null
          if (t.args[1].op === "comp") {
            const chain = flattenComp(t.args[1])
            if (!chain || chain.length < 2) return null
            const fusedIdx = makeFusedMapPeer(chain.length)
            return { tag: "call", fnIdx: fusedIdx, args: [xs, ...chain] }
          }
          const mIdx = listOpToFnIdx.get("map")
          const f = lowerTerm(t.args[1])
          return mIdx !== undefined && f ? { tag: "call", fnIdx: mIdx, args: [xs, f] } : null
        }
        case "filter": {
          const xs = lowerTerm(t.args[0])
          if (!xs) return null
          if (t.args[1].op === "and_pred") {
            const preds = flattenAndPred(t.args[1])
            if (!preds || preds.length < 2) return null
            const fusedIdx = makeFusedFilterPeer(preds.length)
            return { tag: "call", fnIdx: fusedIdx, args: [xs, ...preds] }
          }
          const fIdx = listOpToFnIdx.get("filter")
          const p = lowerTerm(t.args[1])
          return fIdx !== undefined && p ? { tag: "call", fnIdx: fIdx, args: [xs, p] } : null
        }
        case "add": {
          const aIdx = natOpToFnIdx.get("add")
          const a = lowerTerm(t.args[0])
          const b = lowerTerm(t.args[1])
          return aIdx !== undefined && a && b ? { tag: "call", fnIdx: aIdx, args: [a, b] } : null
        }
        case "mul": {
          const mIdx = natOpToFnIdx.get("mul")
          const a = lowerTerm(t.args[0])
          const b = lowerTerm(t.args[1])
          return mIdx !== undefined && a && b ? { tag: "call", fnIdx: mIdx, args: [a, b] } : null
        }
        case "dbl": {
          const a = lowerTerm(t.args[0])
          return a ? { tag: "call", fnIdx: ensureNatDblPeer(), args: [a] } : null
        }
        case "sub": {
          const sIdx = natOpToFnIdx.get("sub")
          const a = lowerTerm(t.args[0])
          const b = lowerTerm(t.args[1])
          return sIdx !== undefined && a && b ? { tag: "call", fnIdx: sIdx, args: [a, b] } : null
        }
        default:
          return null
      }
    }

    let lowered: FoExpr | null = null
    let dagSharedBindings = 0
    if (dagPlan) {
      // Lower shared e-classes in topological post-order into `Let` bindings (`__dag_0`, ...).
      const dagVarName = new Map<number, string>()
      const bindings: { name: string; val: FoExpr }[] = []
      let dagCounter = 0
      const buildTermWithLets = (cid: number, skipRootBind = false): DispTerm => {
        if (!skipRootBind && dagVarName.has(cid)) return T.v(dagVarName.get(cid)!)
        const n = dagPlan!.selected.get(cid)!
        return { op: n.op, args: n.children.map(ch => buildTermWithLets(ch, false)) }
      }
      const visitedDag = new Set<number>()
      let dagOk = true
      const emitBindings = (cid: number): void => {
        if (visitedDag.has(cid) || !dagOk) return
        visitedDag.add(cid)
        const n = dagPlan!.selected.get(cid)
        if (!n) { dagOk = false; return }
        for (const ch of n.children) emitBindings(ch)
        if (dagPlan!.sharedIds.has(cid) && cid !== dagPlan!.rootClass) {
          const valTerm = buildTermWithLets(cid, true)
          const valFo = lowerTerm(valTerm)
          if (!valFo) { dagOk = false; return }
          const vname = `__dag_${dagCounter++}`
          dagVarName.set(cid, vname)
          bindings.push({ name: vname, val: valFo })
        }
      }
      emitBindings(dagPlan.rootClass)
      if (dagOk && bindings.length > 0) {
        const rootFo = lowerTerm(buildTermWithLets(dagPlan.rootClass, true))
        if (rootFo) {
          let cur: FoExpr = rootFo
          for (let i = bindings.length - 1; i >= 0; i--) {
            cur = { tag: "let", name: bindings[i].name, val: bindings[i].val, body: cur }
          }
          lowered = cur
          dagSharedBindings = bindings.length
        }
      }
    }
    if (!lowered) lowered = lowerTerm(opt.optimized)
    if (!lowered) return root
    rewrites.push({
      fnName,
      costBefore: opt.costBefore,
      costAfter: dagSharedBindings > 0 && dagPlan ? dagPlan.dagCost : opt.costAfter,
      rulesUsed: dagSharedBindings > 0 ? [...new Set([...opt.rulesUsed, "maxsat_dag_share"])] : opt.rulesUsed,
      lemmasUsed: opt.lemmasUsed,
      proofSteps: opt.proof,
      beforeTerm: lifted,
      afterTerm: dagSharedBindings > 0 && dagPlan ? dagPlan.term : opt.optimized,
      ...(dagSharedBindings > 0 ? { dagSharedBindings } : {}),
    })
    return lowered
  }

  let currentFnIdx = mod.entry
  const walk = (e: FoExpr, fnName: string): FoExpr => {
    if (isAlgebraicCall(e)) {
      const optRoot = optimizeRegion(e, fnName)
      if (optRoot !== e) return optRoot
    }
    switch (e.tag) {
      case "var": case "leaf": case "const": case "trap": case "u64Nat": case "u64Word": case "u64Bool": return e
      case "stem": return { tag: "stem", a: walk(e.a, fnName) }
      case "fork": return { tag: "fork", l: walk(e.l, fnName), r: walk(e.r, fnName) }
      case "fst": return { tag: "fst", x: walk(e.x, fnName) }
      case "snd": return { tag: "snd", x: walk(e.x, fnName) }
      case "not": return { tag: "not", x: walk(e.x, fnName) }
      case "isTag": return { tag: "isTag", target: e.target, x: walk(e.x, fnName) }
      case "eq": return { tag: "eq", a: walk(e.a, fnName), b: walk(e.b, fnName) }
      case "apply": return { tag: "apply", f: walk(e.f, fnName), x: walk(e.x, fnName) }
      case "memLoad": return { tag: "memLoad", idx: walk(e.idx, fnName) }
      case "memStore": return { tag: "memStore", idx: walk(e.idx, fnName), val: walk(e.val, fnName), body: walk(e.body, fnName) }
      case "let": return { tag: "let", name: e.name, val: walk(e.val, fnName), body: walk(e.body, fnName) }
      case "if": return { tag: "if", cond: walk(e.cond, fnName), then: walk(e.then, fnName), els: walk(e.els, fnName) }
      case "triage":
        return {
          ...e,
          scrut: walk(e.scrut, fnName),
          onLeaf: walk(e.onLeaf, fnName),
          onStem: walk(e.onStem, fnName),
          onFork: walk(e.onFork, fnName),
        }
      case "call":
        return { tag: "call", fnIdx: e.fnIdx, args: e.args.map(a => walk(a, fnName)) }
    }
  }

  // Only rewrite non-library-peer user functions (plus `entry`) so we don't recursively rewrite `append`/`map` themselves
  const origLen = fns.length
  for (let i = 0; i < origLen; i++) {
    if (i !== mod.entry && (fnIdxToListOp.has(i) || fnIdxToNatOp.has(i))) continue
    currentFnIdx = i
    fns[i] = { ...fns[i], body: walk(fns[i].body, fns[i].name) }
  }

  if (rewrites.length === 0) {
    return { module: mod, improved: false, rulesUsed: [], lemmasUsed: [], rewrites: [], natOpsByFnIdx: fnIdxToNatOp }
  }
  let remapOut: ReadonlyMap<number, number> = new Map()
  const compacted = compactReachableFoModule({ fns, entry: mod.entry, memWords: mod.memWords }, r => { remapOut = r })
  const remappedNat = new Map<number, NatOpKind>()
  for (const [oldIdx, kind] of fnIdxToNatOp) {
    const ni = remapOut.get(oldIdx)
    if (ni !== undefined) remappedNat.set(ni, kind)
  }
  return {
    module: compacted,
    improved: true,
    rulesUsed: [...new Set(rewrites.flatMap(r => r.rulesUsed))],
    lemmasUsed: [...new Set(rewrites.flatMap(r => r.lemmasUsed))],
    rewrites,
    natOpsByFnIdx: remappedNat,
  }
}
