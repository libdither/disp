// Phase F0a: Deterministic First-Order Disp (`CoreExpr`) -> `FO_IR` -> `WTModule` Auto-Compiler.
//
// Captures each definition's lowered `CoreExpr` (`src/core/ir.ts`) before bracket abstraction,
// recognizes Disp's basic constructs (`if`/`cond`/`select`, `triage`, `==`, `pair`/`.fst`/`.snd`,
// `is_leaf`/`is_stem`/`is_fork`, `succ`/`nat_pred`, `not`/`and`/`or`, `let` beta-redexes,
// `fix`/`rec` self- and nested-recursion, closed constants -> `WInstr::TConst`, and callback
// arguments -> `WInstr::TApply`), lifts into `FoModule` (`FO_IR`), and lowers straight to
// `WTModule` (`WModule` with `isTree: true`).

import { resolve } from "node:path"
import { coreToTree, parseProgram, type CoreExpr, type Decl, type ParseCoreExprInfo } from "../../../src/compile.js"
import { elab } from "../../../src/elab/state.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import type { GraphStore } from "../../../src/graph/index.js"
import { W, buildWModule, dumpTreeDag, instrCount, loadTreeDag, treeBuilder, type TreeConstPayload, type TreeDagNode, type WFunc, type WInstr, type WModule } from "./ast.js"
import {
  lowerUnboxedNatRegions,
  optimizeFoWithEgraph,
  resolveListHandles,
  resolveNatHandles,
  type FoEgraphOptResult,
  type UnboxedNatLoweringResult,
} from "./fo-layer1.js"

// ---- 1. Clean First-Order Recursive IR (`FO_IR`) shared across F0a, F0b, and F1

export type FoU64Expr =
  | { tag: "u64Const"; value: bigint }
  | { tag: "u64Var"; name: string }
  | { tag: "u64Decode"; tree: FoExpr }
  | { tag: "u64Call"; fnIdx: number; args: FoU64Expr[] }
  | { tag: "u64Add"; a: FoU64Expr; b: FoU64Expr }
  | { tag: "u64Sub"; a: FoU64Expr; b: FoU64Expr }
  | { tag: "u64Mul"; a: FoU64Expr; b: FoU64Expr }
  | { tag: "u64Dbl"; a: FoU64Expr }
  | { tag: "u64Halve"; a: FoU64Expr }
  | { tag: "u64Dist"; a: FoU64Expr; b: FoU64Expr }
  | { tag: "u64Min"; a: FoU64Expr; b: FoU64Expr }
  | { tag: "u64Max"; a: FoU64Expr; b: FoU64Expr }
  | { tag: "u64Log2"; a: FoU64Expr }
  | { tag: "u64Succ"; a: FoU64Expr }
  | { tag: "u64Pred"; a: FoU64Expr }

export type FoU64BoolExpr =
  | { tag: "u64Le"; a: FoU64Expr; b: FoU64Expr }
  | { tag: "u64Lt"; a: FoU64Expr; b: FoU64Expr }
  | { tag: "u64Eq"; a: FoU64Expr; b: FoU64Expr }

export type FoExpr =
  | { tag: "var"; name: string }
  | { tag: "leaf" }
  | { tag: "const"; ternary?: string; dag?: TreeDagNode[] }
  | { tag: "stem"; a: FoExpr }
  | { tag: "fork"; l: FoExpr; r: FoExpr }
  | { tag: "let"; name: string; val: FoExpr; body: FoExpr }
  | { tag: "if"; cond: FoExpr; then: FoExpr; els: FoExpr }
  | {
      tag: "triage"
      scrut: FoExpr
      onLeaf: FoExpr
      stemVar: string
      onStem: FoExpr
      forkL: string
      forkR: string
      onFork: FoExpr
    }
  | { tag: "eq"; a: FoExpr; b: FoExpr }
  | { tag: "isTag"; target: 0 | 1 | 2; x: FoExpr }
  | { tag: "not"; x: FoExpr }
  | { tag: "fst"; x: FoExpr }
  | { tag: "snd"; x: FoExpr }
  | { tag: "call"; fnIdx: number; args: FoExpr[] }
  | { tag: "apply"; f: FoExpr; x: FoExpr }
  | { tag: "trap" }
  | { tag: "memLoad"; idx: FoExpr }
  | { tag: "memStore"; idx: FoExpr; val: FoExpr; body: FoExpr }
  /// Guarded unboxed `U64` arithmetic region encoding its final `u64` result back to a unary `Nat` tree once.
  | { tag: "u64Nat"; expr: FoU64Expr }
  /// Raw unboxed `u64` word result (used inside `isWordFn: true` internal worker functions — zero boxing!).
  | { tag: "u64Word"; expr: FoU64Expr }
  /// Guarded unboxed `U64` comparison returning a `Bool` (or raw word inside `If` cond with 0 boxing).
  | { tag: "u64Bool"; expr: FoU64BoolExpr }

export function visitU64Trees(u: FoU64Expr, fn: (t: FoExpr) => void): void {
  switch (u.tag) {
    case "u64Const": case "u64Var": return
    case "u64Decode": fn(u.tree); return
    case "u64Call": for (const a of u.args) visitU64Trees(a, fn); return
    case "u64Dbl": case "u64Halve": case "u64Log2": case "u64Succ": case "u64Pred":
      visitU64Trees(u.a, fn); return
    case "u64Add": case "u64Sub": case "u64Mul": case "u64Dist": case "u64Min": case "u64Max":
      visitU64Trees(u.a, fn); visitU64Trees(u.b, fn); return
  }
}

export function visitU64Callees(u: FoU64Expr, out: Set<number>): void {
  switch (u.tag) {
    case "u64Const": case "u64Var": case "u64Decode": return
    case "u64Call":
      out.add(u.fnIdx)
      for (const a of u.args) visitU64Callees(a, out)
      return
    case "u64Dbl": case "u64Halve": case "u64Log2": case "u64Succ": case "u64Pred":
      visitU64Callees(u.a, out); return
    case "u64Add": case "u64Sub": case "u64Mul": case "u64Dist": case "u64Min": case "u64Max":
      visitU64Callees(u.a, out); visitU64Callees(u.b, out); return
  }
}

export function mapU64Trees(
  u: FoU64Expr,
  fn: (t: FoExpr) => FoExpr,
  remapCall?: (fnIdx: number) => number,
): FoU64Expr {
  switch (u.tag) {
    case "u64Const": case "u64Var": return u
    case "u64Decode": return { tag: "u64Decode", tree: fn(u.tree) }
    case "u64Call":
      return {
        tag: "u64Call",
        fnIdx: remapCall ? remapCall(u.fnIdx) : u.fnIdx,
        args: u.args.map(a => mapU64Trees(a, fn, remapCall)),
      }
    case "u64Dbl": return { tag: "u64Dbl", a: mapU64Trees(u.a, fn, remapCall) }
    case "u64Halve": return { tag: "u64Halve", a: mapU64Trees(u.a, fn, remapCall) }
    case "u64Log2": return { tag: "u64Log2", a: mapU64Trees(u.a, fn, remapCall) }
    case "u64Succ": return { tag: "u64Succ", a: mapU64Trees(u.a, fn, remapCall) }
    case "u64Pred": return { tag: "u64Pred", a: mapU64Trees(u.a, fn, remapCall) }
    case "u64Add": return { tag: "u64Add", a: mapU64Trees(u.a, fn, remapCall), b: mapU64Trees(u.b, fn, remapCall) }
    case "u64Sub": return { tag: "u64Sub", a: mapU64Trees(u.a, fn, remapCall), b: mapU64Trees(u.b, fn, remapCall) }
    case "u64Mul": return { tag: "u64Mul", a: mapU64Trees(u.a, fn, remapCall), b: mapU64Trees(u.b, fn, remapCall) }
    case "u64Dist": return { tag: "u64Dist", a: mapU64Trees(u.a, fn, remapCall), b: mapU64Trees(u.b, fn, remapCall) }
    case "u64Min": return { tag: "u64Min", a: mapU64Trees(u.a, fn, remapCall), b: mapU64Trees(u.b, fn, remapCall) }
    case "u64Max": return { tag: "u64Max", a: mapU64Trees(u.a, fn, remapCall), b: mapU64Trees(u.b, fn, remapCall) }
  }
}

function u64Size(u: FoU64Expr): number {
  switch (u.tag) {
    case "u64Const": case "u64Var": return 1
    case "u64Decode": return 1 + foExprSize(u.tree)
    case "u64Call": return 1 + u.args.reduce((s, a) => s + u64Size(a), 0)
    case "u64Dbl": case "u64Halve": case "u64Log2": case "u64Succ": case "u64Pred":
      return 1 + u64Size(u.a)
    case "u64Add": case "u64Sub": case "u64Mul": case "u64Dist": case "u64Min": case "u64Max":
      return 1 + u64Size(u.a) + u64Size(u.b)
  }
}

export interface FoFunc {
  name: string
  params: string[]
  body: FoExpr
  /// When true, lowers as a pure unboxed `WFunc` (`isTree: false`: raw `u64` args, locals, and return).
  isWordFn?: boolean
}

export interface FoModule {
  fns: FoFunc[]
  entry: number
  /// Optional Wasm-1 linear memory size in 64-bit tree-handle words (default 0 = pure Wasm-0).
  memWords?: number
}

// ---- 2. Prelude combinator handle registry

export interface PreludeHandles {
  leaf: number
  triage?: number
  cond?: number
  select?: number
  selectLazy?: number
  pair?: number
  pairFst?: number
  pairSnd?: number
  stemChild?: number
  fix?: number
  treeEq?: number
  isLeaf?: number
  isStem?: number
  isFork?: number
  succ?: number
  natPred?: number
  not?: number
  and?: number
  or?: number
  asApply?: number
  cons?: number
  head?: number
  tail?: number
  isNil?: number
}

/// Load `lib/prelude.disp` + `lib/list.disp` handles inside `session` so `CoreExpr` literal
/// references to basic prelude combinators are recognized by exact hash-cons handle identity.
export function resolvePreludeHandles(session: WasmEvalSession): PreludeHandles {
  const decls = parseProgram(
    [
      `open use raw "lib/prelude.disp"`,
      `open use raw "lib/list.disp"`,
      `_triage := triage`,
      `_cond := cond`,
      `_select := select`,
      `_select_lazy := select_lazy`,
      `_pair := pair`,
      `_pair_fst := pair_fst`,
      `_pair_snd := pair_snd`,
      `_stem_child := stem_child`,
      `_fix := fix`,
      `_tree_eq := tree_eq`,
      `_is_leaf := is_leaf`,
      `_is_stem := is_stem`,
      `_is_fork := is_fork`,
      `_succ := succ`,
      `_nat_pred := nat_pred`,
      `_not := not`,
      `_and := and`,
      `_or := or`,
      `_cons := cons`,
      `_head := head`,
      `_tail := tail`,
      `_is_nil := is_nil`,
    ].join("\n") + "\n",
    resolve("_auto_compile_prelude.disp"),
    { session: session as unknown as Session<Tree> },
  )
  const by = new Map(
    decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
  )
  return {
    leaf: session.leaf(),
    triage: by.get("_triage"),
    cond: by.get("_cond"),
    select: by.get("_select"),
    selectLazy: by.get("_select_lazy"),
    pair: by.get("_pair"),
    pairFst: by.get("_pair_fst"),
    pairSnd: by.get("_pair_snd"),
    stemChild: by.get("_stem_child"),
    fix: by.get("_fix"),
    treeEq: by.get("_tree_eq"),
    isLeaf: by.get("_is_leaf"),
    isStem: by.get("_is_stem"),
    isFork: by.get("_is_fork"),
    succ: by.get("_succ"),
    natPred: by.get("_nat_pred"),
    not: by.get("_not"),
    and: by.get("_and"),
    or: by.get("_or"),
    cons: by.get("_cons"),
    head: by.get("_head"),
    tail: by.get("_tail"),
    isNil: by.get("_is_nil"),
  }
}

// ---- 3. `CoreExpr` -> `FoModule` extraction (with inner `fix` lambda-lifting)

function uncurryApp(e: CoreExpr): { head: CoreExpr; args: CoreExpr[] } {
  const args: CoreExpr[] = []
  let cur = e
  while (cur.tag === "app") {
    args.push(cur.x)
    cur = cur.f
  }
  args.reverse()
  return { head: cur, args }
}

function peelLams(e: CoreExpr, max = Infinity): { params: string[]; body: CoreExpr } {
  const params: string[] = []
  let cur = e
  while (cur.tag === "lam" && params.length < max) {
    params.push(cur.x)
    cur = cur.body
  }
  return { params, body: cur }
}

function freeVarsCir(e: CoreExpr, bound: Set<string>, out: Set<string>): void {
  if (e.tag === "lit") return
  if (e.tag === "var") {
    if (!bound.has(e.name)) out.add(e.name)
    return
  }
  if (e.tag === "app") {
    freeVarsCir(e.f, bound, out)
    freeVarsCir(e.x, bound, out)
    return
  }
  const next = new Set(bound)
  next.add(e.x)
  freeVarsCir(e.body, next, out)
}

let alphaFreshId = 0

function substVar(e: CoreExpr, from: string, to: CoreExpr, toFree?: Set<string>): CoreExpr {
  if (e.tag === "lit") return e
  if (e.tag === "var") return e.name === from ? to : e
  if (e.tag === "app") return { tag: "app", f: substVar(e.f, from, to, toFree), x: substVar(e.x, from, to, toFree) }
  if (e.x === from) return e
  let fv = toFree
  if (!fv) {
    fv = new Set<string>()
    freeVarsCir(to, new Set(), fv)
  }
  if (fv.has(e.x)) {
    const freshName = `__a${alphaFreshId++}_${e.x}`
    const renamed = substVar(e.body, e.x, { tag: "var", name: freshName }, new Set([freshName]))
    return { tag: "lam", x: freshName, body: substVar(renamed, from, to, fv) }
  }
  return { tag: "lam", x: e.x, body: substVar(e.body, from, to, fv) }
}

function coreExprSize(e: CoreExpr, limit: number): number {
  if (limit <= 0) return 1
  if (e.tag === "lit" || e.tag === "var") return 1
  if (e.tag === "lam") return 1 + coreExprSize(e.body, limit - 1)
  const l = coreExprSize(e.f, limit - 1)
  return 1 + l + coreExprSize(e.x, limit - 1 - l)
}

function coreContainsLit(e: CoreExpr, handle: number | undefined): boolean {
  if (handle === undefined) return false
  if (e.tag === "lit") return (e.t as unknown as number) === handle
  if (e.tag === "var") return false
  if (e.tag === "lam") return coreContainsLit(e.body, handle)
  return coreContainsLit(e.f, handle) || coreContainsLit(e.x, handle)
}

function isNonRecHOCombinator(e: CoreExpr, fixHandle: number | undefined): { arity: number } | null {
  if (e.tag !== "lam") return null
  if (coreContainsLit(e, fixHandle)) return null
  if (coreExprSize(e, 256) > 256) return null
  const params = new Set<string>()
  let cur: CoreExpr = e
  while (cur.tag === "lam") {
    params.add(cur.x)
    cur = cur.body
  }
  if (params.size === 0) return null
  let callsParam = false
  const scan = (n: CoreExpr, shadowed: Set<string>): void => {
    if (callsParam) return
    if (n.tag === "app") {
      let hd: CoreExpr = n.f
      while (hd.tag === "app") hd = hd.f
      if (hd.tag === "var" && params.has(hd.name) && !shadowed.has(hd.name)) {
        callsParam = true
        return
      }
      scan(n.f, shadowed)
      scan(n.x, shadowed)
    } else if (n.tag === "lam") {
      const next = new Set(shadowed)
      next.add(n.x)
      scan(n.body, next)
    }
  }
  scan(cur, new Set())
  return callsParam ? { arity: params.size } : null
}

function betaReduceLams(lamExpr: CoreExpr, args: CoreExpr[]): CoreExpr {
  let cur = lamExpr
  let i = 0
  while (cur.tag === "lam" && i < args.length) {
    cur = substVar(cur.body, cur.x, args[i])
    i++
  }
  while (i < args.length) {
    cur = { tag: "app", f: cur, x: args[i] }
    i++
  }
  return cur
}

export type FoFnSpec =
  | { kind: "top"; handle?: number; cir: CoreExpr; expectedArity?: number }
  | { kind: "spec"; peerHandle: number; paramIdx: number; targetFnIdx: number; capCount: number; remArity: number }
  | { kind: "innerFix" }

export interface FoExtractProvenance {
  rawFoModule: FoModule
  remap: [number, number][]
  peerTable: { handle: number; fnIdx: number; arity: number }[]
  specTable: { fnIdx: number; peerHandle: number; paramIdx: number; targetFnIdx: number; capCount: number; remArity: number; origArity: number }[]
  fnSpecs: FoFnSpec[]
  usedHandles: number[]
  asApplyHandle?: number
}

export interface ExtractOpts {
  name?: string
  /// Expected top-level arity (if known from signature; otherwise inferred from leading lambdas).
  arity?: number
  /// Map of known definition handles -> their lowered `CoreExpr` (from `onCoreExpr`), enabling
  /// alias resolution, first-order peer `Call` lifting, and higher-order combinator specialization.
  coreByHandle?: ReadonlyMap<number, { name: string; cir: CoreExpr }>
  /// Optional `as_apply` handle so inline `as(T, e)` cuts lower transparently to `e`.
  asApplyHandle?: number
  /// Optional shared handle -> DAG/ternary constant cache across definitions.
  constCache?: Map<number, TreeConstPayload>
  /// Optional handle of the top-level definition being compiled (for mutual/named self-calls).
  selfHandle?: number
  /// Maximum total `FoFunc`s (entry + lifted peers) in one compiled `WTModule` (default 160).
  maxFns?: number
  /// Optional callback invoked with full pre-inlining lowering provenance for CompCert-style certification.
  onProvenance?: (prov: FoExtractProvenance) => void
}

/// Exact arity of direct prelude primitives when referenced as eta-contracted aliases.
function preludePrimitiveArity(h: number, prelude: PreludeHandles): number | null {
  if (h === prelude.leaf) return null
  if (
    h === prelude.isLeaf ||
    h === prelude.isStem ||
    h === prelude.isFork ||
    h === prelude.isNil ||
    h === prelude.pairFst ||
    h === prelude.pairSnd ||
    h === prelude.head ||
    h === prelude.tail ||
    h === prelude.succ ||
    h === prelude.natPred ||
    h === prelude.not
  ) {
    return 1
  }
  if (
    h === prelude.pair ||
    h === prelude.cons ||
    h === prelude.treeEq ||
    h === prelude.and ||
    h === prelude.or
  ) {
    return 2
  }
  return null
}

/// Extract a clean `FoModule` (`FO_IR`) from a resolved `CoreExpr`, or `null` if the expression
/// uses unsupported higher-order closure construction (e.g. returning a capturing lambda).
export function extractFoModule(
  session: WasmEvalSession,
  cir: CoreExpr,
  prelude: PreludeHandles,
  opts: ExtractOpts = {},
): FoModule | null {
  const fns: FoFunc[] = []
  const fnSpecs: FoFnSpec[] = []
  const usedHandles = new Set<number>()
  const specMeta = new Map<number, { peerHandle: number; paramIdx: number; targetFnIdx: number; capCount: number; remArity: number; origArity: number }>()
  let freshId = 0
  const fresh = (p: string) => `__${p}_${freshId++}`
  const isLit = (e: CoreExpr, h: number | undefined): boolean =>
    h !== undefined && e.tag === "lit" && (e.t as unknown as number) === h

  // Unwrap top-level `as(T, e)` cuts and follow handle aliases (e.g. `Nat.checked_sub := nat_chk_sub_spec`).
  const unwrapRoot = (expr: CoreExpr): CoreExpr => {
    let cur = expr
    const seenAliases = new Set<number>()
    for (let steps = 0; steps < 8; steps++) {
      if (opts.asApplyHandle !== undefined && cur.tag === "app") {
        const u = uncurryApp(cur)
        if (isLit(u.head, opts.asApplyHandle) && u.args.length === 2) {
          cur = u.args[1]
          continue
        }
      }
      if (cur.tag === "lit" && opts.coreByHandle) {
        const h = cur.t as unknown as number
        if (h !== prelude.leaf && preludePrimitiveArity(h, prelude) === null && !seenAliases.has(h)) {
          const target = opts.coreByHandle.get(h)
          if (target) {
            usedHandles.add(h)
            seenAliases.add(h)
            cur = target.cir
            continue
          }
        }
      }
      break
    }
    return cur
  }

  // Peel top-level function signature, handling:
  //   - `fix({self, p0, ...} => body)`
  //   - `{p0, ...} => fix({go, q0, ...} => body)` (curried recursion like `reduce`)
  //   - `{p0, ...} => body`
  //   - eta-contracted prelude primitive aliases (`Nat.is_zero := is_zero`, `head := pair_fst`)
  const peelTopLevel = (
    expr: CoreExpr,
    expectedArity?: number,
  ): { selfName: string | null; capturedForSelf: string[]; params: string[]; body: CoreExpr } => {
    const r = unwrapRoot(expr)
    if (r.tag === "app") {
      const u = uncurryApp(r)
      if (isLit(u.head, prelude.fix) && u.args.length === 1 && u.args[0].tag === "lam") {
        const selfName = u.args[0].x
        const peeled = peelLams(u.args[0].body, expectedArity ?? Infinity)
        return { selfName, capturedForSelf: [], params: peeled.params, body: peeled.body }
      }
    }
    const peeled = peelLams(r, expectedArity ?? Infinity)
    let params = peeled.params
    let body = peeled.body
    let selfName: string | null = null
    let capturedForSelf: string[] = []
    // Handle `{p0, ...} => fix({go, q0, ...} => body)` (e.g. `reduce`)
    if (body.tag === "app") {
      const u = uncurryApp(body)
      if (isLit(u.head, prelude.fix) && u.args.length === 1 && u.args[0].tag === "lam") {
        const innerSelf = u.args[0].x
        const innerPeeled = peelLams(u.args[0].body)
        if (innerPeeled.params.length > 0 && (expectedArity === undefined || params.length + innerPeeled.params.length <= expectedArity)) {
          selfName = innerSelf
          capturedForSelf = [...params]
          params = [...params, ...innerPeeled.params]
          body = innerPeeled.body
        }
      }
    }
    // Eta-expand if expectedArity is given, OR if `r` is a bare prelude primitive handle,
    // OR if `r` is a point-free partial application of a known helper (e.g. `length := reduce(..., zero)`).
    let targetArity = expectedArity
    if (targetArity === undefined && params.length === 0 && body.tag === "lit") {
      const primArity = preludePrimitiveArity(body.t as unknown as number, prelude)
      if (primArity !== null) targetArity = primArity
    }
    if (targetArity === undefined && params.length === 0 && body.tag === "app" && opts.coreByHandle) {
      const u = uncurryApp(body)
      if (u.head.tag === "lit") {
        const h = u.head.t as unknown as number
        const known = opts.coreByHandle.get(h)
        if (known) {
          usedHandles.add(h)
          const headTop = peelTopLevel(known.cir)
          if (headTop.params.length > u.args.length) {
            targetArity = headTop.params.length - u.args.length
          }
        }
      }
    }
    if (targetArity !== undefined && params.length < targetArity) {
      const missing = targetArity - params.length
      for (let i = 0; i < missing; i++) {
        const p = fresh(`arg${params.length}`)
        params.push(p)
        body = { tag: "app", f: body, x: { tag: "var", name: p } }
      }
    }
    return { selfName, capturedForSelf, params, body }
  }

  // Track active lifted recursive functions: varName -> { fnIdx, arity, captured, dropParam? }
  // `dropParam` is set on self-recursive rec-specialized peers (e.g. `t05_split_ctors` passing `go`
  // unchanged to itself): the self-call drops `args[idx]` when it equals `expectedVar` and forwards `captured`.
  type RecTarget = {
    fnIdx: number
    arity: number
    captured: string[]
    dropParam?: { idx: number; expectedVar: string }
  }
  // Memoized peer `FoFunc`s lifted from `opts.coreByHandle` (handle -> { fnIdx, arity } | null if unliftable)
  const peerByHandle = new Map<number, { fnIdx: number; arity: number } | null>()
  // Active stack of handles currently being lifted: prevents eta-equivalent wrappers whose
  // `cir` contains `lit(ownHandle)` (e.g. `v_call := {f, x} => Val.VCall(f, x)`) from lowering
  // into a bogus infinite self-call instead of `TApply(const(handle), ...)`.
  const liftingHandles = new Set<number>(opts.selfHandle !== undefined ? [opts.selfHandle] : [])
  // Memoized rec-callback-specialized peers: key -> { fnIdx, arity } | null
  const specPeerByKey = new Map<string, { fnIdx: number; arity: number } | null>()
  const maxFns = opts.maxFns ?? 160
  const constCache = opts.constCache ?? new Map<number, TreeConstPayload>()

  const getConstPayload = (h: number): TreeConstPayload => {
    let c = constCache.get(h)
    if (!c) {
      c = dumpTreeDag(session, h)
      constCache.set(h, c)
    }
    return c
  }

  /// Roll back `fns` / `fnSpecs` AND evict any cached peer/spec indices pointing at or past `fromIdx`.
  /// Without evicting cached indices, a later caller hitting `peerByHandle`/`specPeerByKey` could emit
  /// a dangling `call` to a truncated `fnIdx` and crash `inlineSmallNonRecPeers`.
  const rollbackFns = (fromIdx: number) => {
    fns.length = fromIdx
    fnSpecs.length = fromIdx
    for (const [k, v] of peerByHandle) {
      if (v && v.fnIdx >= fromIdx) peerByHandle.delete(k)
    }
    for (const [k, v] of specPeerByKey) {
      if (v && v.fnIdx >= fromIdx) specPeerByKey.delete(k)
    }
    for (const k of [...specMeta.keys()]) {
      if (k >= fromIdx) specMeta.delete(k)
    }
  }

  const tryLiftPeer = (handle: number, inlineDepth: number): { fnIdx: number; arity: number } | null => {
    if (handle === prelude.leaf) return null
    if (liftingHandles.has(handle)) return null
    if (peerByHandle.has(handle)) return peerByHandle.get(handle)!
    if (!opts.coreByHandle || fns.length >= maxFns) return null
    const info = opts.coreByHandle.get(handle)
    if (!info) return null
    usedHandles.add(handle)
    const top = peelTopLevel(info.cir)
    if (top.params.length === 0 || top.params.length > 12) {
      peerByHandle.set(handle, null)
      return null
    }
    const fnIdx = fns.length
    const entry = { fnIdx, arity: top.params.length }
    fns.push({ name: info.name, params: top.params, body: { tag: "leaf" } })
    fnSpecs.push({ kind: "top", handle, cir: info.cir })
    const recs = new Map<string, RecTarget>()
    if (top.selfName !== null) {
      const selfArity = top.params.length - top.capturedForSelf.length
      recs.set(top.selfName, { fnIdx, arity: selfArity, captured: top.capturedForSelf })
    }
    liftingHandles.add(handle)
    let lowered: FoExpr | null
    try {
      lowered = lowerExpr(top.body, new Set(top.params), recs, inlineDepth)
    } finally {
      liftingHandles.delete(handle)
    }
    if (!lowered) {
      // Roll back this peer and any child peers lifted during its failed lowering
      rollbackFns(fnIdx)
      peerByHandle.set(handle, null)
      return null
    }
    fns[fnIdx].body = lowered
    peerByHandle.set(handle, entry)
    return entry
  }

  /// Match a bare rec variable `go` or partial rec application `self(e0, ...)` (e.g. `seed_engine(nat_pred(fuel))`).
  const matchPartialRecArg = (
    arg: CoreExpr,
    recs: ReadonlyMap<string, RecTarget>,
  ): { targetFnIdx: number; remArity: number; capExprs: CoreExpr[] } | null => {
    if (arg.tag === "var" && recs.has(arg.name)) {
      const rt = recs.get(arg.name)!
      return {
        targetFnIdx: rt.fnIdx,
        remArity: rt.arity,
        capExprs: rt.captured.map(v => ({ tag: "var" as const, name: v })),
      }
    }
    if (arg.tag === "app") {
      const u = uncurryApp(arg)
      if (u.head.tag === "var" && recs.has(u.head.name)) {
        const rt = recs.get(u.head.name)!
        if (u.args.length > 0 && u.args.length < rt.arity) {
          return {
            targetFnIdx: rt.fnIdx,
            remArity: rt.arity - u.args.length,
            capExprs: [...rt.captured.map(v => ({ tag: "var" as const, name: v })), ...u.args],
          }
        }
      }
    }
    return null
  }

  /// Lift a known peer specialized on a rec-callback argument at `paramIdx` (replacing that callback
  /// parameter with its `capCount` captured `Tree` values so every `go(...)` lowers to a direct `WInstr::Call`).
  const tryLiftRecSpecializedPeer = (
    handle: number,
    paramIdx: number,
    targetFnIdx: number,
    capCount: number,
    remArity: number,
    inlineDepth: number,
  ): { fnIdx: number; arity: number } | null => {
    const key = `${handle}:${paramIdx}:${targetFnIdx}:${capCount}:${remArity}`
    if (liftingHandles.has(handle)) return null
    if (specPeerByKey.has(key)) return specPeerByKey.get(key)!
    if (!opts.coreByHandle || fns.length >= maxFns) return null
    const info = opts.coreByHandle.get(handle)
    if (!info) return null
    usedHandles.add(handle)
    const top = peelTopLevel(info.cir)
    if (paramIdx >= top.params.length || top.params.length === 0 || top.params.length + capCount > 14) {
      specPeerByKey.set(key, null)
      return null
    }
    const cbParam = top.params[paramIdx]
    const capParams: string[] = []
    for (let i = 0; i < capCount; i++) capParams.push(fresh(`cap${i}`))
    const otherParams = top.params.filter((_, idx) => idx !== paramIdx)
    const specParams = [...capParams, ...otherParams]

    const fnIdx = fns.length
    const entry = { fnIdx, arity: top.params.length }
    fns.push({ name: `${info.name}__spec_${fnIdx}`, params: specParams, body: { tag: "leaf" } })
    fnSpecs.push({ kind: "spec", peerHandle: handle, paramIdx, targetFnIdx, capCount, remArity })
    specMeta.set(fnIdx, { peerHandle: handle, paramIdx, targetFnIdx, capCount, remArity, origArity: top.params.length })
    const childRecs = new Map<string, RecTarget>()
    childRecs.set(cbParam, { fnIdx: targetFnIdx, arity: remArity, captured: capParams })
    if (top.selfName !== null && top.capturedForSelf.length === 0) {
      // Allow self-recursive specialized peers (e.g. `t05_split_ctors`) that forward `cbParam` unchanged!
      childRecs.set(top.selfName, {
        fnIdx,
        arity: top.params.length,
        captured: capParams,
        dropParam: { idx: paramIdx, expectedVar: cbParam },
      })
    }
    liftingHandles.add(handle)
    let lowered: FoExpr | null
    try {
      lowered = lowerExpr(top.body, new Set(specParams), childRecs, inlineDepth)
    } finally {
      liftingHandles.delete(handle)
    }
    if (!lowered) {
      rollbackFns(fnIdx)
      specPeerByKey.set(key, null)
      return null
    }
    fns[fnIdx].body = lowered
    specPeerByKey.set(key, entry)
    return entry
  }

  const lowerExpr = (
    e: CoreExpr,
    scope: Set<string>,
    recs: Map<string, RecTarget>,
    inlineDepth: number,
  ): FoExpr | null => {
    if (e.tag === "var") {
      if (scope.has(e.name)) return { tag: "var", name: e.name }
      return null
    }
    if (e.tag === "lit") {
      const h = e.t as unknown as number
      if (h === prelude.leaf) return { tag: "leaf" }
      const c = getConstPayload(h)
      if (c.ternary === "10") return { tag: "stem", a: { tag: "leaf" } }
      return { tag: "const", ...c }
    }
    if (e.tag === "lam") {
      // Returning an unapplied lambda requires closure allocation; reject from FO_IR.
      return null
    }

    // Application spine: `head(arg0, arg1, ...)`
    const { head, args } = uncurryApp(e)

    // 1. Beta-redex `({v} => body)(rhs)` -> `let v := rhs; body`
    if (head.tag === "lam") {
      // If `rhs` is itself a lambda (e.g. a local helper binding `let f := {x} => ...`), beta-substitute
      // directly instead of trying to lower a lambda value to a Tree local!
      if (args[0].tag === "lam" && inlineDepth < 6) {
        let restBody = substVar(head.body, head.x, args[0])
        for (let i = 1; i < args.length; i++) restBody = { tag: "app", f: restBody, x: args[i] }
        return lowerExpr(restBody, scope, recs, inlineDepth + 1)
      }
      const val = lowerExpr(args[0], scope, recs, inlineDepth)
      if (!val) return null
      const name = head.x === "_" || scope.has(head.x) ? fresh(head.x === "_" ? "ign" : head.x) : head.x
      const nextScope = new Set(scope)
      nextScope.add(name)
      let restBody: CoreExpr = head.x === name ? head.body : substVar(head.body, head.x, { tag: "var", name })
      for (let i = 1; i < args.length; i++) restBody = { tag: "app", f: restBody, x: args[i] }
      const body = lowerExpr(restBody, nextScope, recs, inlineDepth)
      if (!body) return null
      return { tag: "let", name, val, body }
    }

    // 2. Inline `as(T, x)` cut
    if (opts.asApplyHandle !== undefined && isLit(head, opts.asApplyHandle) && args.length >= 2) {
      let inner: CoreExpr = args[1]
      for (let i = 2; i < args.length; i++) inner = { tag: "app", f: inner, x: args[i] }
      return lowerExpr(inner, scope, recs, inlineDepth)
    }

    // 3. Nested `fix({go, p0, ...} => body)(a0, ...)` -> lambda-lifted internal `WTModule` function!
    if (isLit(head, prelude.fix) && args.length >= 2 && args[0].tag === "lam") {
      const selfName = args[0].x
      const { params: innerParams, body: innerBody } = peelLams(args[0].body)
      const callArgs = args.slice(1)
      if (innerParams.length > 0 && callArgs.length >= innerParams.length) {
        const fvsSet = new Set<string>()
        const bound = new Set<string>([selfName, ...innerParams])
        freeVarsCir(innerBody, bound, fvsSet)
        // Free references to enclosing `recs` (e.g. `mutual` dispatchers) resolve via `childRecs`,
        // so only their captured variables need to be threaded into this lifted function.
        for (const v of [...fvsSet]) {
          const rt = recs.get(v)
          if (rt) {
            fvsSet.delete(v)
            for (const cv of rt.captured) fvsSet.add(cv)
          }
        }
        const captured = [...fvsSet].filter(v => scope.has(v))
        if (captured.length !== fvsSet.size) return null

        const fnIdx = fns.length
        fns.push({ name: `${opts.name ?? "fn"}__${selfName}_${fnIdx}`, params: [...captured, ...innerParams], body: { tag: "leaf" } })
        fnSpecs.push({ kind: "innerFix" })
        const childRecs = new Map(recs)
        childRecs.set(selfName, { fnIdx, arity: innerParams.length, captured })
        const childScope = new Set<string>([...captured, ...innerParams])
        const loweredInner = lowerExpr(innerBody, childScope, childRecs, inlineDepth)
        if (!loweredInner) {
          rollbackFns(fnIdx)
          return null
        }
        fns[fnIdx].body = loweredInner

        const loweredCallArgs: FoExpr[] = captured.map(v => ({ tag: "var", name: v }))
        for (let i = 0; i < innerParams.length; i++) {
          const a = lowerExpr(callArgs[i], scope, recs, inlineDepth)
          if (!a) return null
          loweredCallArgs.push(a)
        }
        let res: FoExpr = { tag: "call", fnIdx, args: loweredCallArgs }
        for (let i = innerParams.length; i < callArgs.length; i++) {
          const extra = lowerExpr(callArgs[i], scope, recs, inlineDepth)
          if (!extra) return null
          res = { tag: "apply", f: res, x: extra }
        }
        return res
      }
    }

    // 4. Direct recursive call `self(a0, ...)`
    if (head.tag === "var" && recs.has(head.name)) {
      const rt = recs.get(head.name)!
      if (args.length >= rt.arity) {
        if (rt.dropParam) {
          const cbArg = args[rt.dropParam.idx]
          if (cbArg.tag !== "var" || cbArg.name !== rt.dropParam.expectedVar) return null
        }
        const callArgs: FoExpr[] = rt.captured.map(v => ({ tag: "var", name: v }))
        for (let i = 0; i < rt.arity; i++) {
          if (rt.dropParam && i === rt.dropParam.idx) continue
          const a = lowerExpr(args[i], scope, recs, inlineDepth)
          if (!a) return null
          callArgs.push(a)
        }
        let res: FoExpr = { tag: "call", fnIdx: rt.fnIdx, args: callArgs }
        for (let i = rt.arity; i < args.length; i++) {
          const extra = lowerExpr(args[i], scope, recs, inlineDepth)
          if (!extra) return null
          res = { tag: "apply", f: res, x: extra }
        }
        return res
      }
    }

    // 5. Conditional: `cond c thenLam elseLam trailingArgs...` (desugar target of Disp `if`)
    if (isLit(head, prelude.cond) && args.length >= 3) {
      const cond = lowerExpr(args[0], scope, recs, inlineDepth)
      if (!cond) return null
      const trailing = args.slice(3)
      const thenExpr = lowerExpr(betaReduceLams(args[1], trailing), scope, recs, inlineDepth)
      const elseExpr = lowerExpr(betaReduceLams(args[2], trailing), scope, recs, inlineDepth)
      if (!thenExpr || !elseExpr) return null
      return { tag: "if", cond, then: thenExpr, els: elseExpr }
    }

    // 6. `select thenVal elseVal c trailing...` / `select_lazy thenThunk elseThunk c`
    if (isLit(head, prelude.select) && args.length >= 3) {
      const cond = lowerExpr(args[2], scope, recs, inlineDepth)
      if (!cond) return null
      const trailing = args.slice(3)
      const thenExpr = lowerExpr(betaReduceLams(args[0], trailing), scope, recs, inlineDepth)
      const elseExpr = lowerExpr(betaReduceLams(args[1], trailing), scope, recs, inlineDepth)
      if (!thenExpr || !elseExpr) return null
      return { tag: "if", cond, then: thenExpr, els: elseExpr }
    }
    if (isLit(head, prelude.selectLazy) && args.length === 3) {
      const cond = lowerExpr(args[2], scope, recs, inlineDepth)
      if (!cond) return null
      const unitArg: CoreExpr = { tag: "lit", t: prelude.leaf as unknown as Tree }
      const thenExpr = lowerExpr(betaReduceLams(args[0], [unitArg]), scope, recs, inlineDepth)
      const elseExpr = lowerExpr(betaReduceLams(args[1], [unitArg]), scope, recs, inlineDepth)
      if (!thenExpr || !elseExpr) return null
      return { tag: "if", cond, then: thenExpr, els: elseExpr }
    }

    // 7. `triage(onLeaf, onStem, onFork, scrut, ...trailing)`
    if (isLit(head, prelude.triage) && args.length >= 4) {
      const scrut = lowerExpr(args[3], scope, recs, inlineDepth)
      if (!scrut) return null
      const trailing = args.slice(4)
      const onLeaf = lowerExpr(betaReduceLams(args[0], trailing), scope, recs, inlineDepth)
      const stemVar = fresh("st")
      const stemScope = new Set(scope)
      stemScope.add(stemVar)
      const onStem = lowerExpr(betaReduceLams(args[1], [{ tag: "var", name: stemVar }, ...trailing]), stemScope, recs, inlineDepth)
      const forkL = fresh("fl")
      const forkR = fresh("fr")
      const forkScope = new Set(scope)
      forkScope.add(forkL)
      forkScope.add(forkR)
      const onFork = lowerExpr(
        betaReduceLams(args[2], [{ tag: "var", name: forkL }, { tag: "var", name: forkR }, ...trailing]),
        forkScope,
        recs,
        inlineDepth,
      )
      if (!onLeaf || !onStem || !onFork) return null
      return { tag: "triage", scrut, onLeaf, stemVar, onStem, forkL, forkR, onFork }
    }

    // 8. Raw tree constructors: `t(a)` -> stem, `t(a, b)` -> fork
    if (isLit(head, prelude.leaf) && args.length === 1) {
      const a = lowerExpr(args[0], scope, recs, inlineDepth)
      return a ? { tag: "stem", a } : null
    }
    if (isLit(head, prelude.leaf) && args.length === 2) {
      const l = lowerExpr(args[0], scope, recs, inlineDepth)
      const r = lowerExpr(args[1], scope, recs, inlineDepth)
      return l && r ? { tag: "fork", l, r } : null
    }

    // 9. Basic prelude primitives (exact on ALL trees!)
    if ((isLit(head, prelude.pair) || isLit(head, prelude.cons)) && args.length === 2) {
      const l = lowerExpr(args[0], scope, recs, inlineDepth)
      const r = lowerExpr(args[1], scope, recs, inlineDepth)
      return l && r ? { tag: "fork", l, r } : null
    }
    if (isLit(head, prelude.succ) && args.length === 1) {
      const n = lowerExpr(args[0], scope, recs, inlineDepth)
      return n ? { tag: "fork", l: { tag: "leaf" }, r: n } : null
    }
    if ((isLit(head, prelude.pairFst) || isLit(head, prelude.head) || isLit(head, prelude.stemChild)) && args.length === 1) {
      const x = lowerExpr(args[0], scope, recs, inlineDepth)
      return x ? { tag: "fst", x } : null
    }
    if ((isLit(head, prelude.pairSnd) || isLit(head, prelude.natPred) || isLit(head, prelude.tail)) && args.length === 1) {
      const x = lowerExpr(args[0], scope, recs, inlineDepth)
      return x ? { tag: "snd", x } : null
    }
    if ((isLit(head, prelude.isLeaf) || isLit(head, prelude.isNil)) && args.length === 1) {
      const x = lowerExpr(args[0], scope, recs, inlineDepth)
      return x ? { tag: "isTag", target: 0, x } : null
    }
    if (isLit(head, prelude.isStem) && args.length === 1) {
      const x = lowerExpr(args[0], scope, recs, inlineDepth)
      return x ? { tag: "isTag", target: 1, x } : null
    }
    if (isLit(head, prelude.isFork) && args.length === 1) {
      const x = lowerExpr(args[0], scope, recs, inlineDepth)
      return x ? { tag: "isTag", target: 2, x } : null
    }
    if (isLit(head, prelude.treeEq) && args.length === 2) {
      const a = lowerExpr(args[0], scope, recs, inlineDepth)
      const b = lowerExpr(args[1], scope, recs, inlineDepth)
      return a && b ? { tag: "eq", a, b } : null
    }
    if (isLit(head, prelude.not) && args.length === 1) {
      const x = lowerExpr(args[0], scope, recs, inlineDepth)
      return x ? { tag: "not", x } : null
    }
    if (isLit(head, prelude.and) && args.length === 2) {
      const a = lowerExpr(args[0], scope, recs, inlineDepth)
      const b = lowerExpr(args[1], scope, recs, inlineDepth)
      return a && b ? { tag: "if", cond: a, then: b, els: { tag: "stem", a: { tag: "leaf" } } } : null
    }
    if (isLit(head, prelude.or) && args.length === 2) {
      const a = lowerExpr(args[0], scope, recs, inlineDepth)
      const b = lowerExpr(args[1], scope, recs, inlineDepth)
      return a && b ? { tag: "if", cond: a, then: { tag: "leaf" }, els: b } : null
    }

    // 9b. Known definition from `coreByHandle`:
    //   - If any argument is an inline `lam` (e.g. `reduce({x, acc} => ..., base, xs)` or
    //     `list_rfold(xs, init, {x, acc} => ...)`), beta-specialize it in place so the callback
    //     eliminates cleanly into a tight zero-closure `WTModule` loop!
    //   - Otherwise, lift first-order helpers (e.g. `Nat.add`, `nat_le`, `list_append`, `cross_row`)
    //     as peer `FoFunc`s so calls compile to direct native `WInstr::Call` (0 host bounces!).
    if (head.tag === "lit" && opts.coreByHandle) {
      const h = head.t as unknown as number
      const known = liftingHandles.has(h) ? undefined : opts.coreByHandle.get(h)
      if (known) {
        const hasLamArg = args.some(a => a.tag === "lam")
        const unwrapped = unwrapRoot(known.cir)
        const nonRecSmall = unwrapped.tag === "lam" && !coreContainsLit(unwrapped, prelude.fix) && coreExprSize(unwrapped, 256) <= 256
        const maxInline = nonRecSmall ? 64 : 16
        if (hasLamArg && unwrapped.tag === "lam" && inlineDepth < maxInline) {
          usedHandles.add(h)
          const specialized = betaReduceLams(unwrapped, args)
          const res = lowerExpr(specialized, scope, recs, inlineDepth + 1)
          if (res) return res
        }
        // Specialize peers receiving a bare or partially-applied recursive callback (e.g.
        // `seed_step(seed_engine(nat_pred(fuel)), ...)`, `run_dispatch(Eval.run, ...)`, or
        // hoisted `mutual` branch helpers `__mut_<i>_b<j>(__mut_<i>, __marg)`) into
        // zero-closure direct-`Call` peer functions before considering beta-inlining!
        if (!hasLamArg && recs.size > 0) {
          for (let k = 0; k < args.length; k++) {
            const pr = matchPartialRecArg(args[k], recs)
            if (!pr) continue
            const spec = tryLiftRecSpecializedPeer(h, k, pr.targetFnIdx, pr.capExprs.length, pr.remArity, inlineDepth)
            if (spec && args.length >= spec.arity) {
              const callArgs: FoExpr[] = []
              let ok = true
              for (const ce of pr.capExprs) {
                const lc = lowerExpr(ce, scope, recs, inlineDepth)
                if (!lc) { ok = false; break }
                callArgs.push(lc)
              }
              for (let i = 0; ok && i < spec.arity; i++) {
                if (i === k) continue
                const la = lowerExpr(args[i], scope, recs, inlineDepth)
                if (!la) { ok = false; break }
                callArgs.push(la)
              }
              if (ok) {
                let res: FoExpr = { tag: "call", fnIdx: spec.fnIdx, args: callArgs }
                for (let i = spec.arity; i < args.length; i++) {
                  const extra = lowerExpr(args[i], scope, recs, inlineDepth)
                  if (!extra) { ok = false; break }
                  res = { tag: "apply", f: res, x: extra }
                }
                if (ok) return res
              }
            }
            break
          }
        }
        // Also beta-inline small non-recursive higher-order combinators (e.g. `p_alt`, `p_bind`,
        // `p_map`) even when passed named parser functions instead of inline lambdas.
        if (!hasLamArg && inlineDepth < 48) {
          const ho = isNonRecHOCombinator(unwrapped, prelude.fix)
          if (ho && args.length >= ho.arity) {
            usedHandles.add(h)
            const specialized = betaReduceLams(unwrapped, args)
            const res = lowerExpr(specialized, scope, recs, inlineDepth + 1)
            if (res) return res
          }
        }
        if (!hasLamArg) {
          const peer = tryLiftPeer(h, inlineDepth)
          if (peer && args.length >= peer.arity) {
            const callArgs: FoExpr[] = []
            let ok = true
            for (let i = 0; i < peer.arity; i++) {
              const a = lowerExpr(args[i], scope, recs, inlineDepth)
              if (!a) { ok = false; break }
              callArgs.push(a)
            }
            if (ok) {
              let res: FoExpr = { tag: "call", fnIdx: peer.fnIdx, args: callArgs }
              for (let i = peer.arity; i < args.length; i++) {
                const extra = lowerExpr(args[i], scope, recs, inlineDepth)
                if (!extra) { ok = false; break }
                res = { tag: "apply", f: res, x: extra }
              }
              if (ok) return res
            }
          }
        }
      }
    }

    // 10. General application fallback: callback param `f(x)` or known constant function via `TApply`
    let acc = lowerExpr(head, scope, recs, inlineDepth)
    if (!acc) return null
    for (const arg of args) {
      const la = lowerExpr(arg, scope, recs, inlineDepth)
      if (!la) return null
      acc = { tag: "apply", f: acc, x: la }
    }
    return acc
  }

  const top = peelTopLevel(cir, opts.arity)
  if (top.params.length === 0) return null

  const entryIdx = fns.length
  fns.push({ name: opts.name ?? "entry", params: top.params, body: { tag: "leaf" } })
  fnSpecs.push({ kind: "top", handle: opts.selfHandle, cir, expectedArity: opts.arity })
  const recs = new Map<string, RecTarget>()
  if (top.selfName !== null) {
    const selfArity = top.params.length - top.capturedForSelf.length
    recs.set(top.selfName, { fnIdx: entryIdx, arity: selfArity, captured: top.capturedForSelf })
  }
  const scope = new Set<string>(top.params)
  const lowered = lowerExpr(top.body, scope, recs, 0)
  if (!lowered) return null
  fns[entryIdx].body = lowered
  const rawFoModule: FoModule = { fns: fns.map(f => ({ ...f })), entry: entryIdx }
  let remapPairs: [number, number][] = fns.map((_, i) => [i, i])
  const optMod = inlineSmallNonRecPeers(rawFoModule, 24, pairs => { remapPairs = pairs })
  if (opts.onProvenance) {
    const peerTable: { handle: number; fnIdx: number; arity: number }[] = []
    for (const [h, p] of peerByHandle) {
      if (p) peerTable.push({ handle: h, fnIdx: p.fnIdx, arity: p.arity })
    }
    const specTable: FoExtractProvenance["specTable"] = []
    for (const [fnIdx, sm] of specMeta) {
      specTable.push({ fnIdx, ...sm })
    }
    opts.onProvenance({
      rawFoModule,
      remap: remapPairs,
      peerTable,
      specTable,
      fnSpecs,
      usedHandles: [...usedHandles],
      asApplyHandle: opts.asApplyHandle,
    })
  }
  return optMod
}

// ---- 3b. Small non-recursive peer inliner (collapses tiny `Val.*`/`Machine.*` wrappers cleanly)

function foExprSize(e: FoExpr): number {
  switch (e.tag) {
    case "var": case "leaf": case "const": case "trap": return 1
    case "stem": return 1 + foExprSize(e.a)
    case "not": case "fst": case "snd": case "isTag": return 1 + foExprSize(e.x)
    case "memLoad": return 1 + foExprSize(e.idx)
    case "memStore": return 1 + foExprSize(e.idx) + foExprSize(e.val) + foExprSize(e.body)
    case "u64Nat": case "u64Word": return 1 + u64Size(e.expr)
    case "u64Bool": return 1 + u64Size(e.expr.a) + u64Size(e.expr.b)
    case "fork": return 1 + foExprSize(e.l) + foExprSize(e.r)
    case "eq": return 1 + foExprSize(e.a) + foExprSize(e.b)
    case "apply": return 1 + foExprSize(e.f) + foExprSize(e.x)
    case "let": return 1 + foExprSize(e.val) + foExprSize(e.body)
    case "if": return 1 + foExprSize(e.cond) + foExprSize(e.then) + foExprSize(e.els)
    case "triage": return 1 + foExprSize(e.scrut) + foExprSize(e.onLeaf) + foExprSize(e.onStem) + foExprSize(e.onFork)
    case "call": return 1 + e.args.reduce((n, a) => n + foExprSize(a), 0)
  }
}

function foCallees(e: FoExpr, out: Set<number>): void {
  switch (e.tag) {
    case "var": case "leaf": case "const": case "trap": return
    case "stem": foCallees(e.a, out); return
    case "memLoad": foCallees(e.idx, out); return
    case "memStore": foCallees(e.idx, out); foCallees(e.val, out); foCallees(e.body, out); return
    case "u64Nat": case "u64Word": visitU64Trees(e.expr, t => foCallees(t, out)); visitU64Callees(e.expr, out); return
    case "u64Bool": visitU64Trees(e.expr.a, t => foCallees(t, out)); visitU64Trees(e.expr.b, t => foCallees(t, out)); return
    case "not": case "fst": case "snd": case "isTag": foCallees(e.x, out); return
    case "fork": foCallees(e.l, out); foCallees(e.r, out); return
    case "eq": foCallees(e.a, out); foCallees(e.b, out); return
    case "apply": foCallees(e.f, out); foCallees(e.x, out); return
    case "let": foCallees(e.val, out); foCallees(e.body, out); return
    case "if": foCallees(e.cond, out); foCallees(e.then, out); foCallees(e.els, out); return
    case "triage":
      foCallees(e.scrut, out); foCallees(e.onLeaf, out); foCallees(e.onStem, out); foCallees(e.onFork, out); return
    case "call":
      out.add(e.fnIdx)
      for (const a of e.args) foCallees(a, out)
      return
  }
}

function alphaRenameFo(e: FoExpr, rename: ReadonlyMap<string, string>, fresh: (p: string) => string): FoExpr {
  switch (e.tag) {
    case "var": return { tag: "var", name: rename.get(e.name) ?? e.name }
    case "leaf": case "const": case "trap": return e
    case "stem": return { tag: "stem", a: alphaRenameFo(e.a, rename, fresh) }
    case "memLoad": return { tag: "memLoad", idx: alphaRenameFo(e.idx, rename, fresh) }
    case "memStore":
      return {
        tag: "memStore",
        idx: alphaRenameFo(e.idx, rename, fresh),
        val: alphaRenameFo(e.val, rename, fresh),
        body: alphaRenameFo(e.body, rename, fresh),
      }
    case "u64Nat": return { tag: "u64Nat", expr: mapU64Trees(e.expr, t => alphaRenameFo(t, rename, fresh)) }
    case "u64Word": return { tag: "u64Word", expr: mapU64Trees(e.expr, t => alphaRenameFo(t, rename, fresh)) }
    case "u64Bool":
      return {
        tag: "u64Bool",
        expr: {
          tag: e.expr.tag,
          a: mapU64Trees(e.expr.a, t => alphaRenameFo(t, rename, fresh)),
          b: mapU64Trees(e.expr.b, t => alphaRenameFo(t, rename, fresh)),
        },
      }
    case "fork": return { tag: "fork", l: alphaRenameFo(e.l, rename, fresh), r: alphaRenameFo(e.r, rename, fresh) }
    case "eq": return { tag: "eq", a: alphaRenameFo(e.a, rename, fresh), b: alphaRenameFo(e.b, rename, fresh) }
    case "isTag": return { tag: "isTag", target: e.target, x: alphaRenameFo(e.x, rename, fresh) }
    case "not": return { tag: "not", x: alphaRenameFo(e.x, rename, fresh) }
    case "fst": return { tag: "fst", x: alphaRenameFo(e.x, rename, fresh) }
    case "snd": return { tag: "snd", x: alphaRenameFo(e.x, rename, fresh) }
    case "apply": return { tag: "apply", f: alphaRenameFo(e.f, rename, fresh), x: alphaRenameFo(e.x, rename, fresh) }
    case "call": return { tag: "call", fnIdx: e.fnIdx, args: e.args.map(a => alphaRenameFo(a, rename, fresh)) }
    case "if":
      return {
        tag: "if",
        cond: alphaRenameFo(e.cond, rename, fresh),
        then: alphaRenameFo(e.then, rename, fresh),
        els: alphaRenameFo(e.els, rename, fresh),
      }
    case "let": {
      const nv = fresh(e.name)
      const next = new Map(rename); next.set(e.name, nv)
      return { tag: "let", name: nv, val: alphaRenameFo(e.val, rename, fresh), body: alphaRenameFo(e.body, next, fresh) }
    }
    case "triage": {
      const sv = fresh(e.stemVar), fl = fresh(e.forkL), fr = fresh(e.forkR)
      const sMap = new Map(rename); sMap.set(e.stemVar, sv)
      const fMap = new Map(rename); fMap.set(e.forkL, fl); fMap.set(e.forkR, fr)
      return {
        tag: "triage",
        scrut: alphaRenameFo(e.scrut, rename, fresh),
        onLeaf: alphaRenameFo(e.onLeaf, rename, fresh),
        stemVar: sv,
        onStem: alphaRenameFo(e.onStem, sMap, fresh),
        forkL: fl,
        forkR: fr,
        onFork: alphaRenameFo(e.onFork, fMap, fresh),
      }
    }
  }
}

function foCallCounts(e: FoExpr, counts: number[]): void {
  switch (e.tag) {
    case "var": case "leaf": case "const": case "trap": return
    case "stem": foCallCounts(e.a, counts); return
    case "memLoad": foCallCounts(e.idx, counts); return
    case "memStore": foCallCounts(e.idx, counts); foCallCounts(e.val, counts); foCallCounts(e.body, counts); return
    case "u64Nat": case "u64Word": visitU64Trees(e.expr, t => foCallCounts(t, counts)); return
    case "u64Bool": visitU64Trees(e.expr.a, t => foCallCounts(t, counts)); visitU64Trees(e.expr.b, t => foCallCounts(t, counts)); return
    case "not": case "fst": case "snd": case "isTag": foCallCounts(e.x, counts); return
    case "fork": foCallCounts(e.l, counts); foCallCounts(e.r, counts); return
    case "eq": foCallCounts(e.a, counts); foCallCounts(e.b, counts); return
    case "apply": foCallCounts(e.f, counts); foCallCounts(e.x, counts); return
    case "let": foCallCounts(e.val, counts); foCallCounts(e.body, counts); return
    case "if": foCallCounts(e.cond, counts); foCallCounts(e.then, counts); foCallCounts(e.els, counts); return
    case "triage":
      foCallCounts(e.scrut, counts); foCallCounts(e.onLeaf, counts); foCallCounts(e.onStem, counts); foCallCounts(e.onFork, counts); return
    case "call":
      if (e.fnIdx < counts.length) counts[e.fnIdx]++
      for (const a of e.args) foCallCounts(a, counts)
      return
  }
}

/// Inline small non-recursive peer functions AND single-use non-self-recursive dispatch peers
/// (using `Let` bindings so args are evaluated once), then drop unreachable peers.
/// Collapses `advance_ev` from 27 peers to <= 8 cores and collapses mutual tail-dispatch chains
/// (e.g. `seed_engine -> seed_step -> run_step -> run_app -> seed_engine`) into direct self-tail-calls!
export function inlineSmallNonRecPeers(
  mod: FoModule,
  maxBodyNodes = 24,
  onRemap?: (pairs: [number, number][]) => void,
): FoModule {
  if (mod.fns.length <= 1) {
    onRemap?.(mod.fns.map((_, i) => [i, i]))
    return mod
  }
  let fns = mod.fns.map(f => ({ ...f }))
  let inlCounter = 0
  const fresh = (p: string) => `__in_${p}_${inlCounter++}`

  for (let pass = 0; pass < 24; pass++) {
    const edges = fns.map(f => { const s = new Set<number>(); foCallees(f.body, s); return s })
    // Only count callers among currently-reachable functions from `mod.entry` (ignore already-inlined dead peers!)
    const live = new Set<number>([mod.entry])
    const lq = [mod.entry]
    while (lq.length > 0) {
      const cur = lq.pop()!
      for (const nxt of edges[cur]) {
        if (!live.has(nxt)) { live.add(nxt); lq.push(nxt) }
      }
    }
    const callCounts = new Array<number>(fns.length).fill(0)
    for (const i of live) foCallCounts(fns[i].body, callCounts)

    const isCyclic = (start: number): boolean => {
      const seen = new Set<number>()
      const stack = [...edges[start]]
      while (stack.length > 0) {
        const cur = stack.pop()!
        if (cur === start) return true
        if (seen.has(cur)) continue
        seen.add(cur)
        for (const nxt of edges[cur]) stack.push(nxt)
      }
      return false
    }
    const inlineable = new Set<number>()
    for (const i of live) {
      if (i === mod.entry) continue
      const isSmallLeaf = edges[i].size === 0 && foExprSize(fns[i].body) <= maxBodyNodes && !isCyclic(i)
      // Inline non-self-recursive `__spec_` dispatch peers: single-use peers inline with ZERO
      // code-size blowup (moving the body into its sole caller), and <= 3-use peers <= 600 nodes
      // collapse mutual tail-dispatch chains (e.g. `seed_engine -> run_fork -> seed_engine`)
      // into direct self-tail-calls compiled to a zero-stack `W.loop`!
      const isDispatchSpec =
        fns[i].name.includes("__spec_") &&
        !fns[i].name.startsWith("__mut_") &&
        !edges[i].has(i) &&
        callCounts[i] >= 1 &&
        (callCounts[i] === 1 || (callCounts[i] <= 3 && foExprSize(fns[i].body) <= 600))
      if (isSmallLeaf) {
        inlineable.add(i)
      } else if (isDispatchSpec) {
        let conflicts = false
        for (const c of edges[i]) {
          if (inlineable.has(c)) { conflicts = true; break }
        }
        for (const prev of inlineable) {
          if (edges[prev].has(i)) { conflicts = true; break }
        }
        if (!conflicts) inlineable.add(i)
      }
    }
    if (inlineable.size === 0) break

    let changed = false
    const rewrite = (e: FoExpr): FoExpr => {
      switch (e.tag) {
        case "var": case "leaf": case "const": case "trap": return e
        case "stem": return { tag: "stem", a: rewrite(e.a) }
        case "memLoad": return { tag: "memLoad", idx: rewrite(e.idx) }
        case "memStore": return { tag: "memStore", idx: rewrite(e.idx), val: rewrite(e.val), body: rewrite(e.body) }
        case "u64Nat": return { tag: "u64Nat", expr: mapU64Trees(e.expr, rewrite) }
        case "u64Word": return { tag: "u64Word", expr: mapU64Trees(e.expr, rewrite) }
        case "u64Bool":
          return { tag: "u64Bool", expr: { tag: e.expr.tag, a: mapU64Trees(e.expr.a, rewrite), b: mapU64Trees(e.expr.b, rewrite) } }
        case "fork": return { tag: "fork", l: rewrite(e.l), r: rewrite(e.r) }
        case "eq": return { tag: "eq", a: rewrite(e.a), b: rewrite(e.b) }
        case "isTag": return { tag: "isTag", target: e.target, x: rewrite(e.x) }
        case "not": return { tag: "not", x: rewrite(e.x) }
        case "fst": return { tag: "fst", x: rewrite(e.x) }
        case "snd": return { tag: "snd", x: rewrite(e.x) }
        case "apply": return { tag: "apply", f: rewrite(e.f), x: rewrite(e.x) }
        case "let": return { tag: "let", name: e.name, val: rewrite(e.val), body: rewrite(e.body) }
        case "if": return { tag: "if", cond: rewrite(e.cond), then: rewrite(e.then), els: rewrite(e.els) }
        case "triage":
          return {
            ...e,
            scrut: rewrite(e.scrut),
            onLeaf: rewrite(e.onLeaf),
            onStem: rewrite(e.onStem),
            onFork: rewrite(e.onFork),
          }
        case "call": {
          const args = e.args.map(rewrite)
          if (!inlineable.has(e.fnIdx)) return { tag: "call", fnIdx: e.fnIdx, args }
          const callee = fns[e.fnIdx]
          if (args.length !== callee.params.length) return { tag: "call", fnIdx: e.fnIdx, args }
          changed = true
          const rename = new Map<string, string>()
          const binds: { name: string; val: FoExpr }[] = []
          for (let k = 0; k < callee.params.length; k++) {
            const a = args[k]
            if (a.tag === "var") {
              rename.set(callee.params[k], a.name)
            } else {
              const nv = fresh(callee.params[k])
              rename.set(callee.params[k], nv)
              binds.push({ name: nv, val: a })
            }
          }
          let body = alphaRenameFo(callee.body, rename, fresh)
          for (let k = binds.length - 1; k >= 0; k--) {
            body = { tag: "let", name: binds[k].name, val: binds[k].val, body }
          }
          return body
        }
      }
    }
    fns = fns.map((f, idx) => (inlineable.has(idx) ? f : { ...f, body: rewrite(f.body) }))
    if (!changed) break
  }

  // Compact to reachable functions from `mod.entry`
  const reachable = new Set<number>([mod.entry])
  const queue = [mod.entry]
  while (queue.length > 0) {
    const cur = queue.pop()!
    const cs = new Set<number>()
    foCallees(fns[cur].body, cs)
    for (const c of cs) {
      if (!reachable.has(c)) { reachable.add(c); queue.push(c) }
    }
  }
  const kept = [...reachable].sort((a, b) => a - b)
  const remap = new Map<number, number>(kept.map((oldIdx, newIdx) => [oldIdx, newIdx]))
  onRemap?.([...remap.entries()])
  const remapCalls = (e: FoExpr): FoExpr => {
    switch (e.tag) {
      case "var": case "leaf": case "const": case "trap": return e
      case "stem": return { tag: "stem", a: remapCalls(e.a) }
      case "memLoad": return { tag: "memLoad", idx: remapCalls(e.idx) }
      case "memStore": return { tag: "memStore", idx: remapCalls(e.idx), val: remapCalls(e.val), body: remapCalls(e.body) }
      case "u64Nat": return { tag: "u64Nat", expr: mapU64Trees(e.expr, remapCalls, idx => remap.get(idx) ?? idx) }
      case "u64Word": return { tag: "u64Word", expr: mapU64Trees(e.expr, remapCalls, idx => remap.get(idx) ?? idx) }
      case "u64Bool":
        return { tag: "u64Bool", expr: { tag: e.expr.tag, a: mapU64Trees(e.expr.a, remapCalls), b: mapU64Trees(e.expr.b, remapCalls) } }
      case "fork": return { tag: "fork", l: remapCalls(e.l), r: remapCalls(e.r) }
      case "eq": return { tag: "eq", a: remapCalls(e.a), b: remapCalls(e.b) }
      case "isTag": return { tag: "isTag", target: e.target, x: remapCalls(e.x) }
      case "not": return { tag: "not", x: remapCalls(e.x) }
      case "fst": return { tag: "fst", x: remapCalls(e.x) }
      case "snd": return { tag: "snd", x: remapCalls(e.x) }
      case "apply": return { tag: "apply", f: remapCalls(e.f), x: remapCalls(e.x) }
      case "let": return { tag: "let", name: e.name, val: remapCalls(e.val), body: remapCalls(e.body) }
      case "if": return { tag: "if", cond: remapCalls(e.cond), then: remapCalls(e.then), els: remapCalls(e.els) }
      case "triage":
        return {
          ...e,
          scrut: remapCalls(e.scrut),
          onLeaf: remapCalls(e.onLeaf),
          onStem: remapCalls(e.onStem),
          onFork: remapCalls(e.onFork),
        }
      case "call": return { tag: "call", fnIdx: remap.get(e.fnIdx)!, args: e.args.map(remapCalls) }
    }
  }
  return {
    fns: kept.map(i => ({ ...fns[i], body: simplifyFoExpr(remapCalls(fns[i].body)) })),
    entry: remap.get(mod.entry)!,
    memWords: mod.memWords,
  }
}

function foFreeVars(e: FoExpr, out: Set<string>): void {
  switch (e.tag) {
    case "var": out.add(e.name); return
    case "leaf": case "const": case "trap": return
    case "stem": foFreeVars(e.a, out); return
    case "memLoad": foFreeVars(e.idx, out); return
    case "memStore": foFreeVars(e.idx, out); foFreeVars(e.val, out); foFreeVars(e.body, out); return
    case "u64Nat": case "u64Word": visitU64Trees(e.expr, t => foFreeVars(t, out)); return
    case "u64Bool": visitU64Trees(e.expr.a, t => foFreeVars(t, out)); visitU64Trees(e.expr.b, t => foFreeVars(t, out)); return
    case "not": case "fst": case "snd": case "isTag": foFreeVars(e.x, out); return
    case "fork": foFreeVars(e.l, out); foFreeVars(e.r, out); return
    case "eq": foFreeVars(e.a, out); foFreeVars(e.b, out); return
    case "apply": foFreeVars(e.f, out); foFreeVars(e.x, out); return
    case "call": for (const a of e.args) foFreeVars(a, out); return
    case "if": foFreeVars(e.cond, out); foFreeVars(e.then, out); foFreeVars(e.els, out); return
    case "let": {
      foFreeVars(e.val, out)
      const sub = new Set<string>(); foFreeVars(e.body, sub); sub.delete(e.name)
      for (const v of sub) out.add(v)
      return
    }
    case "triage": {
      foFreeVars(e.scrut, out); foFreeVars(e.onLeaf, out)
      const s1 = new Set<string>(); foFreeVars(e.onStem, s1); s1.delete(e.stemVar)
      for (const v of s1) out.add(v)
      const s2 = new Set<string>(); foFreeVars(e.onFork, s2); s2.delete(e.forkL); s2.delete(e.forkR)
      for (const v of s2) out.add(v)
      return
    }
  }
}

function foHasEffect(e: FoExpr): boolean {
  switch (e.tag) {
    case "var": case "leaf": case "const": return false
    case "call": case "apply": case "trap": case "memLoad": case "memStore": case "u64Nat": case "u64Word": case "u64Bool": return true
    case "stem": return foHasEffect(e.a)
    case "not": case "fst": case "snd": case "isTag": return foHasEffect(e.x)
    case "fork": return foHasEffect(e.l) || foHasEffect(e.r)
    case "eq": return foHasEffect(e.a) || foHasEffect(e.b)
    case "let": return foHasEffect(e.val) || foHasEffect(e.body)
    case "if": return foHasEffect(e.cond) || foHasEffect(e.then) || foHasEffect(e.els)
    case "triage":
      return foHasEffect(e.scrut) || foHasEffect(e.onLeaf) || foHasEffect(e.onStem) || foHasEffect(e.onFork)
  }
}

/// Eliminate dead pure `Let` bindings (`let _ := x; body`) and propagate trivial variable copies
/// (`let y := x; body` -> `body[y := x]`) so locals stay minimal for both JIT and F0b certification.
export function simplifyFoExpr(e: FoExpr, env: ReadonlyMap<string, string> = new Map()): FoExpr {
  switch (e.tag) {
    case "var": return { tag: "var", name: env.get(e.name) ?? e.name }
    case "leaf": case "const": case "trap": return e
    case "stem": return { tag: "stem", a: simplifyFoExpr(e.a, env) }
    case "memLoad": return { tag: "memLoad", idx: simplifyFoExpr(e.idx, env) }
    case "memStore":
      return {
        tag: "memStore",
        idx: simplifyFoExpr(e.idx, env),
        val: simplifyFoExpr(e.val, env),
        body: simplifyFoExpr(e.body, env),
      }
    case "u64Nat": return { tag: "u64Nat", expr: mapU64Trees(e.expr, t => simplifyFoExpr(t, env)) }
    case "u64Word": return { tag: "u64Word", expr: mapU64Trees(e.expr, t => simplifyFoExpr(t, env)) }
    case "u64Bool":
      return {
        tag: "u64Bool",
        expr: {
          tag: e.expr.tag,
          a: mapU64Trees(e.expr.a, t => simplifyFoExpr(t, env)),
          b: mapU64Trees(e.expr.b, t => simplifyFoExpr(t, env)),
        },
      }
    case "fork": return { tag: "fork", l: simplifyFoExpr(e.l, env), r: simplifyFoExpr(e.r, env) }
    case "eq": return { tag: "eq", a: simplifyFoExpr(e.a, env), b: simplifyFoExpr(e.b, env) }
    case "isTag": return { tag: "isTag", target: e.target, x: simplifyFoExpr(e.x, env) }
    case "not": return { tag: "not", x: simplifyFoExpr(e.x, env) }
    case "fst": return { tag: "fst", x: simplifyFoExpr(e.x, env) }
    case "snd": return { tag: "snd", x: simplifyFoExpr(e.x, env) }
    case "apply": return { tag: "apply", f: simplifyFoExpr(e.f, env), x: simplifyFoExpr(e.x, env) }
    case "call": return { tag: "call", fnIdx: e.fnIdx, args: e.args.map(a => simplifyFoExpr(a, env)) }
    case "if":
      return {
        tag: "if",
        cond: simplifyFoExpr(e.cond, env),
        then: simplifyFoExpr(e.then, env),
        els: simplifyFoExpr(e.els, env),
      }
    case "triage": {
      const sEnv = new Map(env); sEnv.delete(e.stemVar)
      const fEnv = new Map(env); fEnv.delete(e.forkL); fEnv.delete(e.forkR)
      return {
        ...e,
        scrut: simplifyFoExpr(e.scrut, env),
        onLeaf: simplifyFoExpr(e.onLeaf, env),
        onStem: simplifyFoExpr(e.onStem, sEnv),
        onFork: simplifyFoExpr(e.onFork, fEnv),
      }
    }
    case "let": {
      const val = simplifyFoExpr(e.val, env)
      if (val.tag === "var") {
        const nextEnv = new Map(env)
        nextEnv.set(e.name, val.name)
        return simplifyFoExpr(e.body, nextEnv)
      }
      const bodyEnv = new Map(env); bodyEnv.delete(e.name)
      const body = simplifyFoExpr(e.body, bodyEnv)
      const fvs = new Set<string>()
      foFreeVars(body, fvs)
      // Drop pure dead bindings (not containing `call`/`apply`/`trap`/`mem*`)
      if (!fvs.has(e.name) && !foHasEffect(val)) return body
      return { tag: "let", name: e.name, val, body }
    }
  }
}

// ---- 3c. Phase F2 Representation-Refinement Pass: Assoc-List Maps -> O(1) Wasm-1 Linear Memory

function isVar(e: FoExpr, name: string): boolean {
  return e.tag === "var" && e.name === name
}

function isFstOf(e: FoExpr, pred: (inner: FoExpr) => boolean): boolean {
  return e.tag === "fst" && pred(e.x)
}

function isSndOf(e: FoExpr, pred: (inner: FoExpr) => boolean): boolean {
  return e.tag === "snd" && pred(e.x)
}

interface AssocLookupMatch {
  fnIdx: number
  arity: number
  tableParam: string
  keyParam: string
  defaultExpr: FoExpr
  hitExprWithSlot: FoExpr
}

/// Detect canonical 2-or-3-arg assoc-list lookup peer:
///   `if (isTag(0, table)) { D } else if (fst(fst(table)) == key) { H(snd(fst(table))) } else { self(snd(table), key, ...) }`
/// Covers both 2-arg `get(table, key)` (like `uf_get`/`lm_get`) and 3-arg `get_or(table, key, dflt)` (like `lm_get_or`).
function matchAssocLookupPeer(fn: FoFunc, fnIdx: number): AssocLookupMatch | null {
  if (fn.params.length < 2 || fn.params.length > 3) return null
  const [tableParam, keyParam] = fn.params
  const b = fn.body
  if (b.tag !== "if" || b.cond.tag !== "isTag" || b.cond.target !== 0 || !isVar(b.cond.x, tableParam)) {
    return null
  }
  const defaultExpr = b.then
  const dFvs = new Set<string>()
  foFreeVars(defaultExpr, dFvs)
  if (dFvs.has(tableParam)) return null

  const els = b.els
  if (els.tag !== "if" || els.cond.tag !== "eq") return null
  const isEntryKey = (e: FoExpr) => isFstOf(e, inner => isFstOf(inner, x => isVar(x, tableParam)))
  const keyMatches =
    (isEntryKey(els.cond.a) && isVar(els.cond.b, keyParam)) ||
    (isEntryKey(els.cond.b) && isVar(els.cond.a, keyParam))
  if (!keyMatches) return null

  // Recursive fallback must be `call(fnIdx, [snd(table), key, ...extraParams])`
  const rec = els.els
  if (
    rec.tag !== "call" ||
    rec.fnIdx !== fnIdx ||
    rec.args.length !== fn.params.length ||
    !isSndOf(rec.args[0], x => isVar(x, tableParam)) ||
    !isVar(rec.args[1], keyParam)
  ) {
    return null
  }
  for (let k = 2; k < fn.params.length; k++) {
    if (!isVar(rec.args[k], fn.params[k])) return null
  }

  // Replace `snd(fst(table))` in `els.then` with `fst(var("__mem_slot"))` (since mem stores `stem(val)`).
  // Reject if `tableParam` appears anywhere else in `els.then`.
  let validHit = true
  const rewriteHit = (e: FoExpr): FoExpr => {
    if (isSndOf(e, inner => isFstOf(inner, x => isVar(x, tableParam)))) {
      return { tag: "fst", x: { tag: "var", name: "__mem_slot" } }
    }
    switch (e.tag) {
      case "var":
        if (e.name === tableParam) validHit = false
        return e
      case "leaf": case "const": case "trap": return e
      case "stem": return { tag: "stem", a: rewriteHit(e.a) }
      case "fork": return { tag: "fork", l: rewriteHit(e.l), r: rewriteHit(e.r) }
      case "eq": return { tag: "eq", a: rewriteHit(e.a), b: rewriteHit(e.b) }
      case "isTag": return { tag: "isTag", target: e.target, x: rewriteHit(e.x) }
      case "not": return { tag: "not", x: rewriteHit(e.x) }
      case "fst": return { tag: "fst", x: rewriteHit(e.x) }
      case "snd": return { tag: "snd", x: rewriteHit(e.x) }
      case "apply": return { tag: "apply", f: rewriteHit(e.f), x: rewriteHit(e.x) }
      case "call": return { tag: "call", fnIdx: e.fnIdx, args: e.args.map(rewriteHit) }
      case "if": return { tag: "if", cond: rewriteHit(e.cond), then: rewriteHit(e.then), els: rewriteHit(e.els) }
      case "let":
        return { tag: "let", name: e.name, val: rewriteHit(e.val), body: e.name === tableParam ? e.body : rewriteHit(e.body) }
      case "triage":
        return {
          ...e,
          scrut: rewriteHit(e.scrut),
          onLeaf: rewriteHit(e.onLeaf),
          onStem: e.stemVar === tableParam ? e.onStem : rewriteHit(e.onStem),
          onFork: (e.forkL === tableParam || e.forkR === tableParam) ? e.onFork : rewriteHit(e.onFork),
        }
      case "memLoad": return { tag: "memLoad", idx: rewriteHit(e.idx) }
      case "memStore": return { tag: "memStore", idx: rewriteHit(e.idx), val: rewriteHit(e.val), body: rewriteHit(e.body) }
      case "u64Nat": return { tag: "u64Nat", expr: mapU64Trees(e.expr, rewriteHit) }
      case "u64Word": return { tag: "u64Word", expr: mapU64Trees(e.expr, rewriteHit) }
      case "u64Bool":
        return { tag: "u64Bool", expr: { tag: e.expr.tag, a: mapU64Trees(e.expr.a, rewriteHit), b: mapU64Trees(e.expr.b, rewriteHit) } }
    }
  }
  const hitExprWithSlot = rewriteHit(els.then)
  if (!validHit) return null
  return { fnIdx, arity: fn.params.length, tableParam, keyParam, defaultExpr, hitExprWithSlot }
}

/// Automatically lower pure-Disp assoc-list lookup/prepend loops (like `uf_find` in
/// `lib/search/egraph.disp` and `sat_unit_prop` in `lib/search/sat.disp`) inside `FoModule`
/// to O(1) Wasm-1 linear-memory `MemLoad`/`MemStore` (`memWords = 256`, `Trap` fallback on
/// non-Nat or >= `memWords` keys). Returns `null` if the module does not have a single linear
/// assoc-list map (e.g. backtracking callers like `sat_solve_go` stay untouched and sound).
export function lowerAssocListToLinearMem(mod: FoModule, memWords = 256): FoModule | null {
  if (mod.memWords && mod.memWords > 0) return null

  // 1. Find assoc-list lookup peer
  let match: AssocLookupMatch | null = null
  for (let i = 0; i < mod.fns.length; i++) {
    if (i === mod.entry) continue
    const m = matchAssocLookupPeer(mod.fns[i], i)
    if (m) { match = m; break }
  }
  if (!match) return null

  const entryFn = mod.fns[mod.entry]
  // 2. Try each parameter of `entry` as the linear map parameter
  for (let entryParamIdx = 0; entryParamIdx < entryFn.params.length; entryParamIdx++) {
    // Map: fnIdx -> tracked param index
    const trackedParam = new Map<number, number>([[mod.entry, entryParamIdx], [match.fnIdx, 0]])
    let sound = true
    let sawLookupCall = false

    // Fixed-point flow check: every call to `lookup` must pass the tracked map var;
    // every `cons(pair(k, v), trackedVar)` update must be in tail position (single-threaded linearity).
    const queue = [mod.entry]
    const visited = new Set<number>()
    while (queue.length > 0 && sound) {
      const fnIdx = queue.pop()!
      if (visited.has(fnIdx) || fnIdx === match.fnIdx) continue
      visited.add(fnIdx)
      const fn = mod.fns[fnIdx]
      const mapVar = fn.params[trackedParam.get(fnIdx)!]

      const checkExpr = (e: FoExpr, inTail: boolean): void => {
        if (!sound) return
        switch (e.tag) {
          case "var": case "leaf": case "const": case "trap": return
          case "stem": checkExpr(e.a, false); return
          case "not": case "fst": case "snd": case "isTag": checkExpr(e.x, false); return
          case "fork": checkExpr(e.l, false); checkExpr(e.r, false); return
          case "eq": checkExpr(e.a, false); checkExpr(e.b, false); return
          case "apply": checkExpr(e.f, false); checkExpr(e.x, false); return
          case "memLoad": checkExpr(e.idx, false); return
          case "memStore": checkExpr(e.idx, false); checkExpr(e.val, false); checkExpr(e.body, inTail); return
          case "u64Nat": case "u64Word": visitU64Trees(e.expr, t => checkExpr(t, false)); return
          case "u64Bool": visitU64Trees(e.expr.a, t => checkExpr(t, false)); visitU64Trees(e.expr.b, t => checkExpr(t, false)); return
          case "let":
            checkExpr(e.val, false)
            if (e.name !== mapVar) checkExpr(e.body, inTail)
            return
          case "if":
            checkExpr(e.cond, false)
            checkExpr(e.then, inTail)
            checkExpr(e.els, inTail)
            return
          case "triage":
            checkExpr(e.scrut, false)
            checkExpr(e.onLeaf, inTail)
            if (e.stemVar !== mapVar) checkExpr(e.onStem, inTail)
            if (e.forkL !== mapVar && e.forkR !== mapVar) checkExpr(e.onFork, inTail)
            return
          case "call": {
            for (const a of e.args) checkExpr(a, false)
            if (e.fnIdx === match!.fnIdx) {
              sawLookupCall = true
              if (e.args.length !== match!.arity || !isVar(e.args[0], mapVar)) sound = false
              return
            }
            // Check if any arg passes `mapVar` directly or as a tail prepend `fork(fork(k, v), mapVar)`
            let calleeMapPos = -1
            for (let j = 0; j < e.args.length; j++) {
              const a = e.args[j]
              if (isVar(a, mapVar)) {
                calleeMapPos = j
              } else if (a.tag === "fork" && a.l.tag === "fork" && isVar(a.r, mapVar)) {
                if (!inTail) { sound = false; return }
                calleeMapPos = j
              } else {
                // If `mapVar` is referenced inside a non-prepend expression passed to a peer that uses lookup, reject
                const fvs = new Set<string>()
                foFreeVars(a, fvs)
                if (fvs.has(mapVar)) { sound = false; return }
              }
            }
            if (calleeMapPos >= 0) {
              const prev = trackedParam.get(e.fnIdx)
              if (prev !== undefined && prev !== calleeMapPos) { sound = false; return }
              if (prev === undefined) {
                trackedParam.set(e.fnIdx, calleeMapPos)
                queue.push(e.fnIdx)
              }
            } else {
              // Ensure untracked callee cannot transitively reach `match.fnIdx`
              const callees = new Set<number>()
              const stk = [e.fnIdx]
              while (stk.length > 0) {
                const c = stk.pop()!
                if (callees.has(c)) continue
                callees.add(c)
                if (c === match!.fnIdx) { sound = false; return }
                const sub = new Set<number>()
                foCallees(mod.fns[c].body, sub)
                for (const s of sub) stk.push(s)
              }
            }
            return
          }
        }
      }
      checkExpr(fn.body, true)
    }

    if (!sound || !sawLookupCall) continue

    // 3. Rewrite the module cleanly!
    const newFns: FoFunc[] = mod.fns.map((f, idx) => {
      if (idx === match!.fnIdx) {
        // O(1) linear-memory lookup replacing the O(N) assoc-list scan!
        return {
          ...f,
          body: {
            tag: "let",
            name: "__mem_slot",
            val: { tag: "memLoad", idx: { tag: "var", name: match!.keyParam } },
            body: {
              tag: "if",
              cond: { tag: "isTag", target: 0, x: { tag: "var", name: "__mem_slot" } },
              then: match!.defaultExpr,
              els: match!.hitExprWithSlot,
            },
          },
        }
      }
      const pIdx = trackedParam.get(idx)
      if (pIdx === undefined) return { ...f }
      const mapVar = f.params[pIdx]
      let tmpCounter = 0
      const rewriteTailPrepends = (e: FoExpr, inTail: boolean): FoExpr => {
        switch (e.tag) {
          case "var": case "leaf": case "const": case "trap": return e
          case "stem": return { tag: "stem", a: rewriteTailPrepends(e.a, false) }
          case "fork": return { tag: "fork", l: rewriteTailPrepends(e.l, false), r: rewriteTailPrepends(e.r, false) }
          case "eq": return { tag: "eq", a: rewriteTailPrepends(e.a, false), b: rewriteTailPrepends(e.b, false) }
          case "isTag": return { tag: "isTag", target: e.target, x: rewriteTailPrepends(e.x, false) }
          case "not": return { tag: "not", x: rewriteTailPrepends(e.x, false) }
          case "fst": return { tag: "fst", x: rewriteTailPrepends(e.x, false) }
          case "snd": return { tag: "snd", x: rewriteTailPrepends(e.x, false) }
          case "apply": return { tag: "apply", f: rewriteTailPrepends(e.f, false), x: rewriteTailPrepends(e.x, false) }
          case "memLoad": return { tag: "memLoad", idx: rewriteTailPrepends(e.idx, false) }
          case "memStore":
            return {
              tag: "memStore",
              idx: rewriteTailPrepends(e.idx, false),
              val: rewriteTailPrepends(e.val, false),
              body: rewriteTailPrepends(e.body, inTail),
            }
          case "u64Nat": return { tag: "u64Nat", expr: mapU64Trees(e.expr, t => rewriteTailPrepends(t, false)) }
          case "u64Word": return { tag: "u64Word", expr: mapU64Trees(e.expr, t => rewriteTailPrepends(t, false)) }
          case "u64Bool":
            return {
              tag: "u64Bool",
              expr: {
                tag: e.expr.tag,
                a: mapU64Trees(e.expr.a, t => rewriteTailPrepends(t, false)),
                b: mapU64Trees(e.expr.b, t => rewriteTailPrepends(t, false)),
              },
            }
          case "let":
            return {
              tag: "let",
              name: e.name,
              val: rewriteTailPrepends(e.val, false),
              body: e.name === mapVar ? e.body : rewriteTailPrepends(e.body, inTail),
            }
          case "if":
            return {
              tag: "if",
              cond: rewriteTailPrepends(e.cond, false),
              then: rewriteTailPrepends(e.then, inTail),
              els: rewriteTailPrepends(e.els, inTail),
            }
          case "triage":
            return {
              ...e,
              scrut: rewriteTailPrepends(e.scrut, false),
              onLeaf: rewriteTailPrepends(e.onLeaf, inTail),
              onStem: e.stemVar === mapVar ? e.onStem : rewriteTailPrepends(e.onStem, inTail),
              onFork: (e.forkL === mapVar || e.forkR === mapVar) ? e.onFork : rewriteTailPrepends(e.onFork, inTail),
            }
          case "call": {
            const cPos = trackedParam.get(e.fnIdx)
            if (inTail && cPos !== undefined && cPos < e.args.length) {
              const a = e.args[cPos]
              if (a.tag === "fork" && a.l.tag === "fork" && isVar(a.r, mapVar)) {
                const kv = `__mk_${tmpCounter++}`
                const vv = `__mv_${tmpCounter++}`
                const newArgs = e.args.map((arg, j) =>
                  j === cPos
                    ? ({ tag: "fork", l: { tag: "fork", l: { tag: "var", name: kv }, r: { tag: "var", name: vv } }, r: { tag: "var", name: mapVar } } as FoExpr)
                    : rewriteTailPrepends(arg, false),
                )
                return {
                  tag: "let",
                  name: kv,
                  val: rewriteTailPrepends(a.l.l, false),
                  body: {
                    tag: "let",
                    name: vv,
                    val: rewriteTailPrepends(a.l.r, false),
                    body: {
                      tag: "memStore",
                      idx: { tag: "var", name: kv },
                      val: { tag: "stem", a: { tag: "var", name: vv } },
                      body: { tag: "call", fnIdx: e.fnIdx, args: newArgs },
                    },
                  },
                }
              }
            }
            return { tag: "call", fnIdx: e.fnIdx, args: e.args.map(arg => rewriteTailPrepends(arg, false)) }
          }
        }
      }
      return { ...f, body: rewriteTailPrepends(f.body, true) }
    })

    // 4. Append `__mem_init(xs)` peer: loads assoc-list into `mem[k] = stem(v)` (first binding wins; traps on malformed/OOB)
    const initIdx = newFns.length
    newFns.push({
      name: "__mem_init",
      params: ["__xs"],
      body: {
        tag: "if",
        cond: { tag: "isTag", target: 0, x: { tag: "var", name: "__xs" } },
        then: { tag: "leaf" },
        els: {
          tag: "if",
          cond: { tag: "isTag", target: 2, x: { tag: "var", name: "__xs" } },
          then: {
            tag: "let",
            name: "__e",
            val: { tag: "fst", x: { tag: "var", name: "__xs" } },
            body: {
              tag: "if",
              cond: { tag: "isTag", target: 2, x: { tag: "var", name: "__e" } },
              then: {
                tag: "let",
                name: "__k",
                val: { tag: "fst", x: { tag: "var", name: "__e" } },
                body: {
                  tag: "let",
                  name: "__v",
                  val: { tag: "snd", x: { tag: "var", name: "__e" } },
                  body: {
                    tag: "if",
                    cond: { tag: "isTag", target: 0, x: { tag: "memLoad", idx: { tag: "var", name: "__k" } } },
                    then: {
                      tag: "memStore",
                      idx: { tag: "var", name: "__k" },
                      val: { tag: "stem", a: { tag: "var", name: "__v" } },
                      body: { tag: "call", fnIdx: initIdx, args: [{ tag: "snd", x: { tag: "var", name: "__xs" } }] },
                    },
                    els: { tag: "call", fnIdx: initIdx, args: [{ tag: "snd", x: { tag: "var", name: "__xs" } }] },
                  },
                },
              },
              els: { tag: "trap" },
            },
          },
          els: { tag: "trap" },
        },
      },
    })

    // 5. Wrap entry so `__mem_init` runs ONCE on top-level call (never on recursive self-calls!)
    const entryCalled = newFns.some(f => {
      const cs = new Set<number>()
      foCallees(f.body, cs)
      return cs.has(mod.entry)
    })
    let finalEntry = mod.entry
    if (entryCalled) {
      finalEntry = newFns.length
      newFns.push({
        name: `${entryFn.name}__mem_entry`,
        params: [...entryFn.params],
        body: {
          tag: "let",
          name: "__mem_ready",
          val: { tag: "call", fnIdx: initIdx, args: [{ tag: "var", name: entryFn.params[entryParamIdx] }] },
          body: {
            tag: "call",
            fnIdx: mod.entry,
            args: entryFn.params.map(p => ({ tag: "var", name: p } as FoExpr)),
          },
        },
      })
    } else {
      newFns[mod.entry] = {
        ...newFns[mod.entry],
        body: {
          tag: "let",
          name: "__mem_ready",
          val: { tag: "call", fnIdx: initIdx, args: [{ tag: "var", name: entryFn.params[entryParamIdx] }] },
          body: newFns[mod.entry].body,
        },
      }
    }

    return { fns: newFns, entry: finalEntry, memWords }
  }

  return null
}

// ---- 4. `FoModule` -> `WTModule` deterministic codegen

/// Decode a unary Disp `Nat` tree in local `tLocal` into a U64 word in `wLocal` (0..memCap-1),
/// trapping cleanly (fallback to Tier-0 Disp) if the tree is not a valid Nat < `memCap`.
function emitDecodeNatBounded(tLocal: number, wLocal: number, curLocal: number, memCap: number): WInstr[] {
  return [
    W.lget(tLocal),
    W.lset(curLocal),
    W.const(0),
    W.lset(wLocal),
    W.block([
      W.loop([
        W.lget(curLocal),
        W.ttag,
        W.const(0),
        W.bin("Eq"),
        W.brIf(1), // leaf = 0 -> done
        // Must be fork(leaf, pred)
        W.lget(curLocal),
        W.ttag,
        W.const(2),
        W.bin("Eq"),
        W.if([], [W.trap]),
        W.lget(curLocal),
        W.tchild0,
        W.ttag,
        W.const(0),
        W.bin("Eq"),
        W.if([], [W.trap]),
        W.lget(wLocal),
        W.const(1),
        W.bin("Add"),
        W.ltee(wLocal),
        W.const(BigInt(memCap)),
        W.bin("LtU"),
        W.if([], [W.trap]),
        W.lget(curLocal),
        W.tchild1,
        W.lset(curLocal),
        W.br(0),
      ]),
    ]),
  ]
}

function foUsesMem(e: FoExpr): boolean {
  switch (e.tag) {
    case "var": case "leaf": case "const": case "trap": return false
    case "memLoad": case "memStore": return true
    case "u64Nat": case "u64Word": { let u = false; visitU64Trees(e.expr, t => { if (foUsesMem(t)) u = true }); return u }
    case "u64Bool": {
      let u = false
      visitU64Trees(e.expr.a, t => { if (foUsesMem(t)) u = true })
      visitU64Trees(e.expr.b, t => { if (foUsesMem(t)) u = true })
      return u
    }
    case "stem": return foUsesMem(e.a)
    case "not": case "fst": case "snd": case "isTag": return foUsesMem(e.x)
    case "fork": return foUsesMem(e.l) || foUsesMem(e.r)
    case "eq": return foUsesMem(e.a) || foUsesMem(e.b)
    case "apply": return foUsesMem(e.f) || foUsesMem(e.x)
    case "call": return e.args.some(foUsesMem)
    case "let": return foUsesMem(e.val) || foUsesMem(e.body)
    case "if": return foUsesMem(e.cond) || foUsesMem(e.then) || foUsesMem(e.els)
    case "triage":
      return foUsesMem(e.scrut) || foUsesMem(e.onLeaf) || foUsesMem(e.onStem) || foUsesMem(e.onFork)
  }
}

function foUsesU64(e: FoExpr): boolean {
  switch (e.tag) {
    case "var": case "leaf": case "const": case "trap": return false
    case "u64Nat": case "u64Word": case "u64Bool": return true
    case "stem": return foUsesU64(e.a)
    case "memLoad": return foUsesU64(e.idx)
    case "memStore": return foUsesU64(e.idx) || foUsesU64(e.val) || foUsesU64(e.body)
    case "not": case "fst": case "snd": case "isTag": return foUsesU64(e.x)
    case "fork": return foUsesU64(e.l) || foUsesU64(e.r)
    case "eq": return foUsesU64(e.a) || foUsesU64(e.b)
    case "apply": return foUsesU64(e.f) || foUsesU64(e.x)
    case "call": return e.args.some(foUsesU64)
    case "let": return foUsesU64(e.val) || foUsesU64(e.body)
    case "if": return foUsesU64(e.cond) || foUsesU64(e.then) || foUsesU64(e.els)
    case "triage":
      return foUsesU64(e.scrut) || foUsesU64(e.onLeaf) || foUsesU64(e.onStem) || foUsesU64(e.onFork)
  }
}

/// Decode unary Disp `Nat` tree in `curLocal` into `u64` word in `wLocal` (trapping on non-Nat or >= 2^64).
function emitDecodeNatU64FromCur(curLocal: number, wLocal: number): WInstr[] {
  return [
    W.const(0),
    W.lset(wLocal),
    W.block([
      W.loop([
        W.lget(curLocal), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
        W.lget(curLocal), W.ttag, W.const(2), W.bin("Eq"), W.if([], [W.trap]),
        W.lget(curLocal), W.tchild0, W.ttag, W.const(0), W.bin("Eq"), W.if([], [W.trap]),
        W.lget(wLocal), W.const(1), W.bin("Add"), W.ltee(wLocal),
        W.const(0), W.bin("Eq"), W.if([W.trap], []),
        W.lget(curLocal), W.tchild1, W.lset(curLocal),
        W.br(0),
      ]),
    ]),
  ]
}

/// Encode `u64` word in `wLocal` back to a unary Disp `Nat` tree using `curLocal`, leaving the tree on stack.
function emitEncodeU64ToNat(wLocal: number, curLocal: number): WInstr[] {
  return [
    W.tleaf,
    W.lset(curLocal),
    W.block([
      W.loop([
        W.lget(wLocal), W.const(0), W.bin("Eq"), W.brIf(1),
        W.tleaf, W.lget(curLocal), W.tmkfork, W.lset(curLocal),
        W.lget(wLocal), W.const(1), W.bin("Sub"), W.lset(wLocal),
        W.br(0),
      ]),
    ]),
    W.lget(curLocal),
  ]
}

function hasTailSelfCall(e: FoExpr, selfIdx: number): boolean {
  switch (e.tag) {
    case "call": return e.fnIdx === selfIdx
    case "u64Word": return e.expr.tag === "u64Call" && e.expr.fnIdx === selfIdx
    case "let": return hasTailSelfCall(e.body, selfIdx)
    case "memStore": return hasTailSelfCall(e.body, selfIdx)
    case "if": return hasTailSelfCall(e.then, selfIdx) || hasTailSelfCall(e.els, selfIdx)
    case "triage":
      return hasTailSelfCall(e.onLeaf, selfIdx) || hasTailSelfCall(e.onStem, selfIdx) || hasTailSelfCall(e.onFork, selfIdx)
    default: return false
  }
}

/// Count `Let` (1 slot) and `Triage` (2 slots) local bindings in `e`, matching `encodeFoModuleToDisp` / `Fo.compile_fn_tce`.
function countFoLocalSlots(e: FoExpr): number {
  switch (e.tag) {
    case "var": case "leaf": case "const": case "trap": return 0
    case "stem": return countFoLocalSlots(e.a)
    case "not": case "fst": case "snd": case "isTag": return countFoLocalSlots(e.x)
    case "memLoad": return countFoLocalSlots(e.idx)
    case "memStore": return countFoLocalSlots(e.idx) + countFoLocalSlots(e.val) + countFoLocalSlots(e.body)
    case "u64Nat": case "u64Word": { let n = 0; visitU64Trees(e.expr, t => { n += countFoLocalSlots(t) }); return n }
    case "u64Bool": {
      let n = 0
      visitU64Trees(e.expr.a, t => { n += countFoLocalSlots(t) })
      visitU64Trees(e.expr.b, t => { n += countFoLocalSlots(t) })
      return n
    }
    case "fork": return countFoLocalSlots(e.l) + countFoLocalSlots(e.r)
    case "eq": return countFoLocalSlots(e.a) + countFoLocalSlots(e.b)
    case "apply": return countFoLocalSlots(e.f) + countFoLocalSlots(e.x)
    case "call": return e.args.reduce((n, a) => n + countFoLocalSlots(a), 0)
    case "if": return countFoLocalSlots(e.cond) + countFoLocalSlots(e.then) + countFoLocalSlots(e.els)
    case "let": return 1 + countFoLocalSlots(e.val) + countFoLocalSlots(e.body)
    case "triage":
      return 2 + countFoLocalSlots(e.scrut) + countFoLocalSlots(e.onLeaf) + countFoLocalSlots(e.onStem) + countFoLocalSlots(e.onFork)
  }
}

/// Lower a single `FoFunc` to a `WTFunc` (all locals & stack slots statically typed as `Tree`,
/// except the dedicated bounded-Nat word local when `memLoad`/`memStore` are used).
/// When `usesMem` is false, matches pure-Disp `Fo.compile_fn_tce` (`lib/wasm/fo_compiler.disp`)
/// instruction-for-instruction and local-for-local (`buildWModule === Fo.compile_mod_tce`).
/// Eliminates tail self-calls into a zero-stack `W.block([W.loop(...)])` so deep loops
/// (`advance_go`, `seed_engine`, `sat_unit_prop`, `uf_find_go`) run in O(1) stack!
function lowerFoFunc(fn: FoFunc, fnIdx: number, memWords = 0): WFunc {
  const locals = new Map<string, number>()
  for (let i = 0; i < fn.params.length; i++) locals.set(fn.params[i], i)
  const nl = countFoLocalSlots(fn.body)
  let nextBindSlot = fn.params.length
  const allocBindSlot = (count = 1): number => {
    const idx = nextBindSlot
    nextBindSlot += count
    return idx
  }

  const usesMem = foUsesMem(fn.body)
  const usesU64 = foUsesU64(fn.body)
  const memCap = memWords > 0 ? memWords : 256
  let nextExtra = fn.params.length + nl
  const allocExtra = (): number => nextExtra++
  const wordLocals: number[] = []
  const allocWordLocal = (): number => {
    const idx = nextExtra++
    wordLocals.push(idx)
    return idx
  }
  const scratchLocal = allocExtra()
  const useTce = hasTailSelfCall(fn.body, fnIdx)
  const resLocal = useTce ? allocExtra() : -1
  const tailTmps = useTce ? fn.params.map(() => allocExtra()) : []
  const natArgTmp = usesMem ? allocExtra() : -1
  const natCurTmp = usesMem ? allocExtra() : -1
  const wordIdxLocal = usesMem ? allocWordLocal() : -1
  const u64CurTree = usesU64 ? allocExtra() : -1

  /// Emit a `FoU64Expr` leaving a single unboxed `u64` word on the stack (with overflow/non-Nat `Trap`).
  const emitU64Word = (u: FoU64Expr, env: Map<string, number>, decodedVars: Map<string, number>): WInstr[] => {
    switch (u.tag) {
      case "u64Const":
        return [W.const(u.value)]
      case "u64Var":
        return [W.lget(env.get(u.name)!)]
      case "u64Call": {
        const out: WInstr[] = []
        for (const a of u.args) out.push(...emitU64Word(a, env, decodedVars))
        out.push(W.call(u.fnIdx))
        return out
      }
      case "u64Decode": {
        if (u.tree.tag === "var" && decodedVars.has(u.tree.name)) {
          return [W.lget(decodedVars.get(u.tree.name)!)]
        }
        const w = allocWordLocal()
        return [...emitTree(u.tree, env), W.lset(u64CurTree), ...emitDecodeNatU64FromCur(u64CurTree, w), W.lget(w)]
      }
      case "u64Add": {
        const la = allocWordLocal()
        const lr = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.lset(la),
          W.lget(la), ...emitU64Word(u.b, env, decodedVars), W.bin("Add"), W.ltee(lr),
          W.lget(la), W.bin("LtU"), W.if([W.trap], []),
          W.lget(lr),
        ]
      }
      case "u64Succ": {
        const la = allocWordLocal()
        const lr = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.ltee(la),
          W.const(1), W.bin("Add"), W.ltee(lr),
          W.lget(la), W.bin("LtU"), W.if([W.trap], []),
          W.lget(lr),
        ]
      }
      case "u64Dbl": {
        const la = allocWordLocal()
        const lr = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.ltee(la),
          W.lget(la), W.bin("Add"), W.ltee(lr),
          W.lget(la), W.bin("LtU"), W.if([W.trap], []),
          W.lget(lr),
        ]
      }
      case "u64Mul": {
        const la = allocWordLocal()
        const lb = allocWordLocal()
        const lr = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.lset(la),
          ...emitU64Word(u.b, env, decodedVars), W.lset(lb),
          W.lget(la), W.lget(lb), W.bin("Mul"), W.lset(lr),
          W.lget(la), W.const(0), W.bin("Eq"),
          W.if([], [
            W.lget(lr), W.lget(la), W.bin("DivU"), W.lget(lb), W.bin("Eq"),
            W.if([], [W.trap]),
          ]),
          W.lget(lr),
        ]
      }
      case "u64Sub": {
        const la = allocWordLocal()
        const lb = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.lset(la),
          ...emitU64Word(u.b, env, decodedVars), W.lset(lb),
          W.lget(la), W.lget(lb), W.bin("LtU"),
          W.if([W.const(0)], [W.lget(la), W.lget(lb), W.bin("Sub")]),
        ]
      }
      case "u64Pred": {
        const la = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.ltee(la),
          W.const(0), W.bin("Eq"),
          W.if([W.const(0)], [W.lget(la), W.const(1), W.bin("Sub")]),
        ]
      }
      case "u64Halve":
        return [...emitU64Word(u.a, env, decodedVars), W.const(1), W.bin("ShrU")]
      case "u64Dist": {
        const la = allocWordLocal()
        const lb = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.lset(la),
          ...emitU64Word(u.b, env, decodedVars), W.lset(lb),
          W.lget(la), W.lget(lb), W.bin("LtU"),
          W.if([W.lget(lb), W.lget(la), W.bin("Sub")], [W.lget(la), W.lget(lb), W.bin("Sub")]),
        ]
      }
      case "u64Min": {
        const la = allocWordLocal()
        const lb = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.lset(la),
          ...emitU64Word(u.b, env, decodedVars), W.lset(lb),
          W.lget(la), W.lget(lb), W.bin("LeU"),
          W.if([W.lget(la)], [W.lget(lb)]),
        ]
      }
      case "u64Max": {
        const la = allocWordLocal()
        const lb = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.lset(la),
          ...emitU64Word(u.b, env, decodedVars), W.lset(lb),
          W.lget(la), W.lget(lb), W.bin("LeU"),
          W.if([W.lget(lb)], [W.lget(la)]),
        ]
      }
      case "u64Log2": {
        const la = allocWordLocal()
        const lr = allocWordLocal()
        return [
          ...emitU64Word(u.a, env, decodedVars), W.lset(la),
          W.const(0), W.lset(lr),
          W.block([W.loop([
            W.lget(la), W.const(2), W.bin("LtU"), W.brIf(1),
            W.lget(la), W.const(1), W.bin("ShrU"), W.lset(la),
            W.lget(lr), W.const(1), W.bin("Add"), W.lset(lr),
            W.br(0),
          ])]),
          W.lget(lr),
        ]
      }
    }
  }

  /// CSE/hoist repeated `u64Decode(var)` occurrences inside a single `U64` region so each `Nat` param decodes ONCE.
  const emitRegionDecodePreamble = (
    roots: readonly FoU64Expr[],
    env: Map<string, number>,
  ): { pre: WInstr[]; decodedVars: Map<string, number> } => {
    const counts = new Map<string, number>()
    for (const r of roots) {
      visitU64Trees(r, t => {
        if (t.tag === "var") counts.set(t.name, (counts.get(t.name) ?? 0) + 1)
      })
    }
    const decodedVars = new Map<string, number>()
    const pre: WInstr[] = []
    for (const [name, cnt] of counts) {
      if (cnt < 2) continue
      const w = allocWordLocal()
      decodedVars.set(name, w)
      pre.push(W.lget(env.get(name)!), W.lset(u64CurTree), ...emitDecodeNatU64FromCur(u64CurTree, w))
    }
    return { pre, decodedVars }
  }

  const emitU64BoolWord = (b: FoU64BoolExpr, env: Map<string, number>): WInstr[] => {
    const { pre, decodedVars } = emitRegionDecodePreamble([b.a, b.b], env)
    const op = b.tag === "u64Le" ? "LeU" : b.tag === "u64Lt" ? "LtU" : "Eq"
    return [...pre, ...emitU64Word(b.a, env, decodedVars), ...emitU64Word(b.b, env, decodedVars), W.bin(op)]
  }

  /// Emit a word condition (`0` = false, nonzero = true) for `c` to feed directly into `WInstr::If`.
  const emitCondWord = (c: FoExpr, env: Map<string, number>): WInstr[] => {
    switch (c.tag) {
      case "eq":
        return [...emitTree(c.a, env), ...emitTree(c.b, env), W.teq]
      case "isTag":
        return [...emitTree(c.x, env), W.ttag, W.const(c.target), W.bin("Eq")]
      case "not":
        // `not(x)` is truthy iff `x` is NOT leaf (`TTag(x) != 0`)
        return [...emitTree(c.x, env), W.ttag]
      case "u64Bool":
        return emitU64BoolWord(c.expr, env)
      default:
        // Disp Bool: `true = leaf` (tag 0), `false = stem(leaf)` (tag 1)
        return [...emitTree(c, env), W.ttag, W.const(0), W.bin("Eq")]
    }
  }

  const emitTree = (e: FoExpr, env: Map<string, number>): WInstr[] => {
    switch (e.tag) {
      case "var":
        return [W.lget(env.get(e.name)!)]
      case "leaf":
        return [W.tleaf]
      case "const":
        return [W.tconst(e.dag ? { dag: e.dag } : { ternary: e.ternary ?? "0" })]
      case "trap":
        return [W.trap, W.tleaf]
      case "memLoad":
        return [
          ...emitTree(e.idx, env),
          W.lset(natArgTmp),
          ...emitDecodeNatBounded(natArgTmp, wordIdxLocal, natCurTmp, memCap),
          W.lget(wordIdxLocal),
          W.load(0),
        ]
      case "memStore": {
        // Evaluate `val` into a fresh local first so `val` may safely contain nested `memLoad`s
        const valTmp = allocExtra()
        return [
          ...emitTree(e.val, env),
          W.lset(valTmp),
          ...emitTree(e.idx, env),
          W.lset(natArgTmp),
          ...emitDecodeNatBounded(natArgTmp, wordIdxLocal, natCurTmp, memCap),
          W.lget(wordIdxLocal),
          W.lget(valTmp),
          W.store(0),
          ...emitTree(e.body, env),
        ]
      }
      case "stem":
        return [...emitTree(e.a, env), W.tmkstem]
      case "fork":
        return [...emitTree(e.l, env), ...emitTree(e.r, env), W.tmkfork]
      case "let": {
        const idx = allocBindSlot(1)
        const valCode = emitTree(e.val, env)
        const nextEnv = new Map(env)
        nextEnv.set(e.name, idx)
        return [...valCode, W.lset(idx), ...emitTree(e.body, nextEnv)]
      }
      case "if":
        return [...emitCondWord(e.cond, env), W.if(emitTree(e.then, env), emitTree(e.els, env))]
      case "triage": {
        const slot = allocBindSlot(2)
        const scrutCode = emitTree(e.scrut, env)
        const stemEnv = new Map(env)
        stemEnv.set(e.stemVar, slot)
        const forkEnv = new Map(env)
        forkEnv.set(e.forkL, slot)
        forkEnv.set(e.forkR, slot + 1)
        return [
          ...scrutCode,
          W.ltee(scratchLocal),
          W.ttag,
          W.const(0),
          W.bin("Eq"),
          W.if(emitTree(e.onLeaf, env), [
            W.lget(scratchLocal),
            W.ttag,
            W.const(1),
            W.bin("Eq"),
            W.if(
              [W.lget(scratchLocal), W.tchild0, W.lset(slot), ...emitTree(e.onStem, stemEnv)],
              [
                W.lget(scratchLocal),
                W.tchild0,
                W.lset(slot),
                W.lget(scratchLocal),
                W.tchild1,
                W.lset(slot + 1),
                ...emitTree(e.onFork, forkEnv),
              ],
            ),
          ]),
        ]
      }
      case "eq":
        return [...emitTree(e.a, env), ...emitTree(e.b, env), W.teq, W.if([W.tleaf], [W.tleaf, W.tmkstem])]
      case "isTag":
        return [...emitTree(e.x, env), W.ttag, W.const(e.target), W.bin("Eq"), W.if([W.tleaf], [W.tleaf, W.tmkstem])]
      case "not":
        return [...emitTree(e.x, env), W.ttag, W.if([W.tleaf], [W.tleaf, W.tmkstem])]
      case "fst":
        // `pair_fst` is exact `TChild0` on all trees (leaf->leaf, stem(c)->c, fork(l,r)->l)
        return [...emitTree(e.x, env), W.tchild0]
      case "snd":
        // `pair_snd`: fork(l,r)->r, stem(c)->c (= TChild0), leaf->leaf (= TChild0)
        return [
          ...emitTree(e.x, env),
          W.ltee(scratchLocal),
          W.ttag,
          W.const(2),
          W.bin("Eq"),
          W.if([W.lget(scratchLocal), W.tchild1], [W.lget(scratchLocal), W.tchild0]),
        ]
      case "call": {
        const out: WInstr[] = []
        for (const a of e.args) out.push(...emitTree(a, env))
        out.push(W.call(e.fnIdx))
        return out
      }
      case "apply":
        return [...emitTree(e.f, env), ...emitTree(e.x, env), W.tapply]
      case "u64Nat": {
        const { pre, decodedVars } = emitRegionDecodePreamble([e.expr], env)
        const resW = allocWordLocal()
        return [...pre, ...emitU64Word(e.expr, env, decodedVars), W.lset(resW), ...emitEncodeU64ToNat(resW, u64CurTree)]
      }
      case "u64Word": {
        const { pre, decodedVars } = emitRegionDecodePreamble([e.expr], env)
        return [...pre, ...emitU64Word(e.expr, env, decodedVars)]
      }
      case "u64Bool":
        return [...emitU64BoolWord(e.expr, env), W.if([W.tleaf], [W.tleaf, W.tmkstem])]
    }
  }

  /// Emit tail-position instructions inside `W.block([W.loop([...])])`:
  /// `loopDepth` jumps back to the loop header (tail self-call); `loopDepth + 1` exits the block with `resLocal`.
  const emitTail = (e: FoExpr, env: Map<string, number>, loopDepth: number): WInstr[] => {
    switch (e.tag) {
      case "call":
        if (e.fnIdx === fnIdx && e.args.length === fn.params.length) {
          const out: WInstr[] = []
          for (let i = 0; i < e.args.length; i++) {
            out.push(...emitTree(e.args[i], env), W.lset(tailTmps[i]))
          }
          for (let i = 0; i < e.args.length; i++) {
            out.push(W.lget(tailTmps[i]), W.lset(i))
          }
          out.push(W.br(loopDepth))
          return out
        }
        return [...emitTree(e, env), W.lset(resLocal), W.br(loopDepth + 1)]
      case "u64Word":
        if (fn.isWordFn && e.expr.tag === "u64Call" && e.expr.fnIdx === fnIdx && e.expr.args.length === fn.params.length) {
          const out: WInstr[] = []
          const empty = new Map<string, number>()
          for (let i = 0; i < e.expr.args.length; i++) {
            out.push(...emitU64Word(e.expr.args[i], env, empty), W.lset(tailTmps[i]))
          }
          for (let i = 0; i < e.expr.args.length; i++) {
            out.push(W.lget(tailTmps[i]), W.lset(i))
          }
          out.push(W.br(loopDepth))
          return out
        }
        return [...emitTree(e, env), W.lset(resLocal), W.br(loopDepth + 1)]
      case "let": {
        const idx = allocBindSlot(1)
        const valCode = emitTree(e.val, env)
        const nextEnv = new Map(env)
        nextEnv.set(e.name, idx)
        return [...valCode, W.lset(idx), ...emitTail(e.body, nextEnv, loopDepth)]
      }
      case "memStore": {
        const valTmp = allocExtra()
        return [
          ...emitTree(e.val, env),
          W.lset(valTmp),
          ...emitTree(e.idx, env),
          W.lset(natArgTmp),
          ...emitDecodeNatBounded(natArgTmp, wordIdxLocal, natCurTmp, memCap),
          W.lget(wordIdxLocal),
          W.lget(valTmp),
          W.store(0),
          ...emitTail(e.body, env, loopDepth),
        ]
      }
      case "if":
        return [
          ...emitCondWord(e.cond, env),
          W.if(emitTail(e.then, env, loopDepth + 1), emitTail(e.els, env, loopDepth + 1)),
        ]
      case "triage": {
        const slot = allocBindSlot(2)
        const scrutCode = emitTree(e.scrut, env)
        const stemEnv = new Map(env); stemEnv.set(e.stemVar, slot)
        const forkEnv = new Map(env); forkEnv.set(e.forkL, slot); forkEnv.set(e.forkR, slot + 1)
        return [
          ...scrutCode,
          W.ltee(scratchLocal),
          W.ttag, W.const(0), W.bin("Eq"),
          W.if(emitTail(e.onLeaf, env, loopDepth + 1), [
            W.lget(scratchLocal), W.ttag, W.const(1), W.bin("Eq"),
            W.if(
              [W.lget(scratchLocal), W.tchild0, W.lset(slot), ...emitTail(e.onStem, stemEnv, loopDepth + 2)],
              [
                W.lget(scratchLocal), W.tchild0, W.lset(slot),
                W.lget(scratchLocal), W.tchild1, W.lset(slot + 1),
                ...emitTail(e.onFork, forkEnv, loopDepth + 2),
              ],
            ),
          ]),
        ]
      }
      default:
        return [...emitTree(e, env), W.lset(resLocal), W.br(loopDepth + 1)]
    }
  }

  const emittedBody = useTce
    ? [W.block([W.loop(emitTail(fn.body, locals, 0))]), W.lget(resLocal)]
    : emitTree(fn.body, locals)
  const preamble: WInstr[] = []
  if (fn.isWordFn) {
    // Pure unboxed word worker (`WFunc`): every local starts at word `0` automatically!
    const numLocals = nextExtra - fn.params.length
    return W.func(fn.params.length, numLocals, memWords, emittedBody)
  }
  for (const wl of wordLocals) preamble.push(W.const(0), W.lset(wl))
  if (useTce) {
    preamble.push(W.tleaf, W.lset(resLocal))
    for (const tmp of tailTmps) preamble.push(W.tleaf, W.lset(tmp))
  }
  const body: WInstr[] = [...preamble, ...emittedBody]
  const numLocals = nextExtra - fn.params.length
  return W.tfunc(fn.params.length, numLocals, memWords, body)
}

/// Lower an entire `FoModule` to a `WTModule` (100% deterministic, 0 LLM tokens).
export function lowerFoModuleToWasm(mod: FoModule): WModule {
  const mw = mod.memWords ?? 0
  const fns = mod.fns.map((f, i) => lowerFoFunc(f, i, mw))
  return W.tmodule(fns, mod.entry)
}

// ---- 5. Module-level auto-compilation & inspection helper

export interface AutoCompiledDef {
  name: string
  sourcePath: string
  handle: number
  arity: number
  foModule: FoModule
  /// Pre-Layer-1 `FO_IR` module directly extracted from `CoreExpr` (for zero-trust structural certification).
  baseFoModule?: FoModule
  wasmModule: WModule
  progHandle: number
  ops: number
  linearMemApplied?: boolean
  unboxedNatReport?: UnboxedNatLoweringResult
  egraphReport?: FoEgraphOptResult
  provenance?: FoExtractProvenance
}

/// Parse `moduleFiles` with `onCoreExpr`, extract `FoModule`s for every eligible definition,
/// optionally apply Layer 1 pre-lowering passes (`egraphOpt`, `unboxedNat`, `linearMemMaps`),
/// and compile them deterministically to `WTModule`s.
export function autoCompileDispFiles(
  session: WasmEvalSession,
  moduleFiles: readonly string[],
  opts: {
    filterNames?: ReadonlySet<string>
    arities?: ReadonlyMap<string, number>
    raw?: boolean
    linearMemMaps?: boolean
    /// Run Layer 1 proof-producing Disp e-graph (`DiffList`/deforestation/algebraic laws) before lowering.
    egraphOpt?: boolean
    /// Run Layer 1 automatic guarded unboxed `U64` lowering on `Nat` arithmetic & comparison regions.
    unboxedNat?: boolean
    /// Optional `GraphStore` for fast snapshot hits on checked transitive imports during `parseProgram`.
    graphStore?: GraphStore
  } = {},
): { compiled: AutoCompiledDef[]; skipped: string[]; prelude: PreludeHandles; coreByHandle: Map<number, { name: string; cir: CoreExpr }> } {
  const captured: ParseCoreExprInfo[] = []
  const coreByHandle = new Map<number, { name: string; cir: CoreExpr }>()
  const targetPaths = new Set(moduleFiles.map(f => resolve(f)))
  const rawKw = opts.raw ? "raw " : ""
  const driverSrc = moduleFiles.map(f => `open use ${rawKw}"${resolve(f)}"`).join("\n") + "\n"
  parseProgram(driverSrc, resolve("_auto_compile_driver.disp"), {
    session: session as unknown as Session<Tree>,
    ...(opts.graphStore ? { graphStore: opts.graphStore } : {}),
    onCoreExpr: info => {
      const h = info.tree as unknown as number
      if (!coreByHandle.has(h)) coreByHandle.set(h, { name: info.name, cir: info.cir })
      if (info.sourcePath && targetPaths.has(resolve(info.sourcePath))) {
        captured.push(info)
      }
    },
  })
  const prelude = resolvePreludeHandles(session)
  const natHandles = opts.unboxedNat || opts.egraphOpt ? resolveNatHandles(session) : undefined
  const listHandles = opts.egraphOpt ? resolveListHandles(session) : undefined

  const compiled: AutoCompiledDef[] = []
  const skipped: string[] = []
  const seen = new Set<string>()
  const constCache = new Map<number, TreeConstPayload>()
  for (const info of captured) {
    if (seen.has(info.name)) continue
    if (opts.filterNames && !opts.filterNames.has(info.name)) continue
    seen.add(info.name)
    const arity = opts.arities?.get(info.name)
    let provenance: FoExtractProvenance | undefined
    const selfHandle = info.tree as unknown as number
    const baseFo = extractFoModule(session, info.cir, prelude, {
      name: info.name,
      arity,
      coreByHandle,
      constCache,
      selfHandle,
      onProvenance: p => { provenance = p },
    })
    if (!baseFo) {
      skipped.push(info.name)
      continue
    }
    // Layer 1 canonical pass order: Disp e-graph -> guarded unboxed U64 -> linear-memory maps
    let curFo = baseFo
    let transformed = false
    let egraphReport: FoEgraphOptResult | undefined
    if (opts.egraphOpt) {
      egraphReport = optimizeFoWithEgraph(curFo, {
        listHandles,
        natHandles,
        entryHandle: selfHandle,
        provenance,
      })
      if (egraphReport.improved) {
        curFo = egraphReport.module
        transformed = true
      }
    }
    let unboxedNatReport: UnboxedNatLoweringResult | undefined
    if (opts.unboxedNat) {
      unboxedNatReport = lowerUnboxedNatRegions(curFo, {
        natHandles: transformed ? undefined : natHandles,
        entryHandle: selfHandle,
        provenance: transformed ? undefined : provenance,
        natOpsByFnIdx: egraphReport?.natOpsByFnIdx,
      })
      if (unboxedNatReport.applied) {
        curFo = unboxedNatReport.module
        transformed = true
      }
    }
    const memFo = opts.linearMemMaps ? lowerAssocListToLinearMem(curFo) : null
    if (memFo) {
      curFo = memFo
      transformed = true
    }
    const foModule = curFo
    const wasmModule = lowerFoModuleToWasm(foModule)
    const progHandle = buildWModule(session, wasmModule)
    const ops = wasmModule.fns.reduce((n, f) => n + instrCount(f), 0)
    compiled.push({
      name: info.name,
      sourcePath: info.sourcePath ?? "",
      handle: selfHandle,
      arity: foModule.fns[foModule.entry].params.length,
      foModule,
      baseFoModule: baseFo,
      wasmModule,
      progHandle,
      ops,
      linearMemApplied: memFo !== null,
      unboxedNatReport,
      egraphReport,
      provenance,
    })
  }
  return { compiled, skipped, prelude, coreByHandle }
}

// ---- 6. Phase F0b Bridge: Encode TS `FoModule` -> Disp `Fo.mod` tree & Kernel Certification

/// Encode a `FoModule` directly into `lib/wasm/fo_compiler.disp`'s `Fo.mod` tree representation
/// so `Fo.compile_mod`, `Fo.eval_mod`, and `Fo.certify_fn_*` / `Fo.certify_rec_*` operate on it.
export function encodeFoModuleToDisp(session: WasmEvalSession, mod: FoModule): { modHandle: number; fnHandles: number[] } {
  const tb = treeBuilder(session)
  const encodeFn = (fn: FoFunc): number => {
    const slots = new Map<string, number>()
    for (let i = 0; i < fn.params.length; i++) slots.set(fn.params[i], i)
    let nextSlot = fn.params.length

    const enc = (e: FoExpr, env: Map<string, number>): number => {
      switch (e.tag) {
        case "var": return tb.pair(tb.str("Var"), tb.nat(env.get(e.name)!))
        case "leaf": return tb.pair(tb.str("Leaf"), session.leaf())
        case "const": return tb.pair(tb.str("Const"), loadTreeDag(session, e, session.leaf()))
        case "stem": return tb.pair(tb.str("Stem"), enc(e.a, env))
        case "fork": return tb.pair(tb.str("Fork"), tb.pair(enc(e.l, env), enc(e.r, env)))
        case "fst": return tb.pair(tb.str("Fst"), enc(e.x, env))
        case "snd": return tb.pair(tb.str("Snd"), enc(e.x, env))
        case "eq": return tb.pair(tb.str("Eq"), tb.pair(enc(e.a, env), enc(e.b, env)))
        case "isTag": return tb.pair(tb.str("IsTag"), tb.pair(tb.nat(e.target), enc(e.x, env)))
        case "not": return tb.pair(tb.str("Not"), enc(e.x, env))
        case "if": return tb.pair(tb.str("If"), tb.pair(enc(e.cond, env), tb.pair(enc(e.then, env), enc(e.els, env))))
        case "let": {
          const slot = nextSlot++
          const nextEnv = new Map(env)
          nextEnv.set(e.name, slot)
          return tb.pair(tb.str("Let"), tb.pair(tb.nat(slot), tb.pair(enc(e.val, env), enc(e.body, nextEnv))))
        }
        case "triage": {
          const slot = nextSlot
          nextSlot += 2
          const sEnv = new Map(env); sEnv.set(e.stemVar, slot)
          const fEnv = new Map(env); fEnv.set(e.forkL, slot); fEnv.set(e.forkR, slot + 1)
          return tb.pair(
            tb.str("Triage"),
            tb.pair(
              enc(e.scrut, env),
              tb.pair(tb.nat(slot), tb.pair(enc(e.onLeaf, env), tb.pair(enc(e.onStem, sEnv), enc(e.onFork, fEnv)))),
            ),
          )
        }
        case "call": return tb.pair(tb.str("Call"), tb.pair(tb.nat(e.fnIdx), tb.list(e.args.map(a => enc(a, env)))))
        case "apply": return tb.pair(tb.str("Apply"), tb.pair(enc(e.f, env), enc(e.x, env)))
        case "memLoad": return tb.pair(tb.str("MemLoad"), enc(e.idx, env))
        case "memStore": return tb.pair(tb.str("MemStore"), tb.pair(enc(e.idx, env), tb.pair(enc(e.val, env), enc(e.body, env))))
        case "trap":
          return tb.pair(tb.str("Trap"), session.leaf())
        case "u64Nat":
        case "u64Word": {
          const encU64 = (u: FoU64Expr): number => {
            switch (u.tag) {
              case "u64Const": return tb.pair(tb.str("U64Const"), tb.u64(u.value))
              case "u64Var": return tb.pair(tb.str("U64Var"), tb.nat(env.get(u.name)!))
              case "u64Decode": return tb.pair(tb.str("U64Decode"), enc(u.tree, env))
              case "u64Call": return tb.pair(tb.str("U64Call"), tb.pair(tb.nat(u.fnIdx), tb.list(u.args.map(encU64))))
              case "u64Add": return tb.pair(tb.str("U64Add"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Sub": return tb.pair(tb.str("U64Sub"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Mul": return tb.pair(tb.str("U64Mul"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Dbl": return tb.pair(tb.str("U64Dbl"), encU64(u.a))
              case "u64Halve": return tb.pair(tb.str("U64Halve"), encU64(u.a))
              case "u64Dist": return tb.pair(tb.str("U64Dist"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Min": return tb.pair(tb.str("U64Min"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Max": return tb.pair(tb.str("U64Max"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Log2": return tb.pair(tb.str("U64Log2"), encU64(u.a))
              case "u64Succ": return tb.pair(tb.str("U64Succ"), encU64(u.a))
              case "u64Pred": return tb.pair(tb.str("U64Pred"), encU64(u.a))
            }
          }
          return tb.pair(tb.str(e.tag === "u64Word" ? "U64Word" : "U64Nat"), encU64(e.expr))
        }
        case "u64Bool": {
          const encU64 = (u: FoU64Expr): number => {
            switch (u.tag) {
              case "u64Const": return tb.pair(tb.str("U64Const"), tb.u64(u.value))
              case "u64Var": return tb.pair(tb.str("U64Var"), tb.nat(env.get(u.name)!))
              case "u64Decode": return tb.pair(tb.str("U64Decode"), enc(u.tree, env))
              case "u64Call": return tb.pair(tb.str("U64Call"), tb.pair(tb.nat(u.fnIdx), tb.list(u.args.map(encU64))))
              case "u64Add": return tb.pair(tb.str("U64Add"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Sub": return tb.pair(tb.str("U64Sub"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Mul": return tb.pair(tb.str("U64Mul"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Dbl": return tb.pair(tb.str("U64Dbl"), encU64(u.a))
              case "u64Halve": return tb.pair(tb.str("U64Halve"), encU64(u.a))
              case "u64Dist": return tb.pair(tb.str("U64Dist"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Min": return tb.pair(tb.str("U64Min"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Max": return tb.pair(tb.str("U64Max"), tb.pair(encU64(u.a), encU64(u.b)))
              case "u64Log2": return tb.pair(tb.str("U64Log2"), encU64(u.a))
              case "u64Succ": return tb.pair(tb.str("U64Succ"), encU64(u.a))
              case "u64Pred": return tb.pair(tb.str("U64Pred"), encU64(u.a))
            }
          }
          const bop = e.expr.tag === "u64Le" ? "U64Le" : e.expr.tag === "u64Lt" ? "U64Lt" : "U64Eq"
          return tb.pair(tb.str("U64Bool"), tb.pair(tb.str(bop), tb.pair(encU64(e.expr.a), encU64(e.expr.b))))
        }
      }
    }

    const bodyH = enc(fn.body, slots)
    const numLocals = nextSlot - fn.params.length
    return tb.pair(tb.str("FoFn"), tb.pair(tb.pair(tb.nat(fn.params.length), tb.nat(numLocals)), bodyH))
  }

  const fnHandles = mod.fns.map(encodeFn)
  const modHandle = tb.pair(tb.str("FoMod"), tb.pair(tb.list(fnHandles), tb.nat(mod.entry)))
  return { modHandle, fnHandles }
}

export interface FoKernelCertHarness {
  session: WasmEvalSession
  yesHandle: number
  compileModFn: number
  compileModTceFn: number
  evalModFn: number
  certifyCompilerFn: number
  certifyCoreLoweringFn: number
  certifyPassesFn: number
  certifyAllFn: number
  verifyCoreModFn: number
  verifyOptModFn: number
  certifyFn1: number
  certifyFn2: number
  certifyFn3: number
  certifyRec1: number
  certifyRec2: number
  certifyRecBool2: number
  certifyRecHo2: number
  certifyRec3: number
  certifyRecHo3: number
  certifyMod2: number
  certifyMod3: number
  certifyMod4: number
  certifyMod4P3: number
}

/// Load `lib/wasm/fo_compiler.disp` into a `strictKernel: true` session for Phase F0b certification.
export function loadFoKernelCertHarness(session: WasmEvalSession): FoKernelCertHarness {
  const decls = parseProgram(
    [
      `open use "lib/surface.disp"`,
      `open use "lib/wasm/fo_compiler.disp"`,
      `_yes := YES`,
      `_compile_mod := Fo.compile_mod`,
      `_compile_mod_tce := Fo.compile_mod_tce`,
      `_eval_mod := Fo.eval_mod`,
      `_cert_compiler := Fo.certify_compiler`,
      `_cert_core_lowering := Fo.certify_core_lowering`,
      `_cert_passes := Fo.certify_passes`,
      `_cert_all := Fo.certify_all`,
      `_verify_core_mod := Fo.verify_core_mod`,
      `_verify_opt_mod := Fo.verify_opt_mod`,
      `_cert_fn1 := Fo.certify_fn_1`,
      `_cert_fn2 := Fo.certify_fn_2`,
      `_cert_fn3 := Fo.certify_fn_3`,
      `_cert_rec1 := Fo.certify_rec_1`,
      `_cert_rec2 := Fo.certify_rec_2`,
      `_cert_rec_bool2 := Fo.certify_rec_bool_2`,
      `_cert_rec_ho2 := Fo.certify_rec_ho2`,
      `_cert_rec3 := Fo.certify_rec_3`,
      `_cert_rec_ho3 := Fo.certify_rec_ho3`,
      `_cert_mod2 := Fo.certify_mod_2`,
      `_cert_mod3 := Fo.certify_mod_3`,
      `_cert_mod4 := Fo.certify_mod_4`,
      `_cert_mod4_p3 := Fo.certify_mod_4_p3`,
    ].join("\n") + "\n",
    resolve("_fo_cert_harness.disp"),
    { session: session as unknown as Session<Tree> },
  )
  const by = new Map(
    decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
  )
  return {
    session,
    yesHandle: by.get("_yes")!,
    compileModFn: by.get("_compile_mod")!,
    compileModTceFn: by.get("_compile_mod_tce")!,
    evalModFn: by.get("_eval_mod")!,
    certifyCompilerFn: by.get("_cert_compiler")!,
    certifyCoreLoweringFn: by.get("_cert_core_lowering")!,
    certifyPassesFn: by.get("_cert_passes")!,
    certifyAllFn: by.get("_cert_all")!,
    verifyCoreModFn: by.get("_verify_core_mod")!,
    verifyOptModFn: by.get("_verify_opt_mod")!,
    certifyFn1: by.get("_cert_fn1")!,
    certifyFn2: by.get("_cert_fn2")!,
    certifyFn3: by.get("_cert_fn3")!,
    certifyRec1: by.get("_cert_rec1")!,
    certifyRec2: by.get("_cert_rec2")!,
    certifyRecBool2: by.get("_cert_rec_bool2")!,
    certifyRecHo2: by.get("_cert_rec_ho2")!,
    certifyRec3: by.get("_cert_rec3")!,
    certifyRecHo3: by.get("_cert_rec_ho3")!,
    certifyMod2: by.get("_cert_mod2")!,
    certifyMod3: by.get("_cert_mod3")!,
    certifyMod4: by.get("_cert_mod4")!,
    certifyMod4P3: by.get("_cert_mod4_p3")!,
  }
}

/// Encode a `CoreExpr` into `lib/wasm/fo_compiler.disp`'s `Core.*` tree representation inside `targetSess`,
/// transferring literal handles from `srcSess` via hash-consed ternary transfer (memoized in `xferMemo`).
export function encodeCoreExprToDisp(
  srcSess: WasmEvalSession,
  targetSess: WasmEvalSession,
  cir: CoreExpr,
  xferMemo: Map<number, number>,
): number {
  const tb = treeBuilder(targetSess)
  const xfer = (h: number): number => {
    let dst = xferMemo.get(h)
    if (dst === undefined) {
      dst = targetSess.loadTernary!(srcSess.dumpTernary!(h))
      xferMemo.set(h, dst)
    }
    return dst
  }
  const enc = (e: CoreExpr): number => {
    switch (e.tag) {
      case "var": return tb.pair(tb.str("CVar"), tb.str(e.name))
      case "lit": return tb.pair(tb.str("CLit"), xfer(e.t as unknown as number))
      case "app": return tb.pair(tb.str("CApp"), tb.pair(enc(e.f), enc(e.x)))
      case "lam": return tb.pair(tb.str("CLam"), tb.pair(tb.str(e.x), enc(e.body)))
    }
  }
  return enc(cir)
}

export interface StructuralCertResult {
  ok: boolean
  stage:
    | "ok"
    | "no-provenance"
    | "coreToTree-mismatch"
    | "verify-core-mod"
    | "verify-opt-mod"
    | "compile-mod-tce-mismatch"
  ms: number
}

/// Zero-trust structural verification of the base `Core -> rawFoModule -> baseFoModule` pipeline:
///   1. Re-verifies `coreToTree(cir) === handle` inside `compileSession` for entry + every peer.
///   2. Runs pure-Disp `Fo.verify_core_mod` confirming `rawFoModule` was derived by the 19 proved rules.
///   3. Runs pure-Disp `Fo.verify_opt_mod` confirming `baseFoModule` was derived by the 6 proved pass rules.
export function verifyBaseFoProvenance(
  compileSession: WasmEvalSession,
  certSession: WasmEvalSession,
  harness: FoKernelCertHarness,
  def: AutoCompiledDef,
  baseFo: FoModule,
  coreByHandle: ReadonlyMap<number, { name: string; cir: CoreExpr }>,
  xferMemo: Map<number, number> = new Map(),
  verifiedHandleCache: Set<number> = new Set(),
): { ok: boolean; stage: StructuralCertResult["stage"]; baseFoModH?: number; ms: number } {
  const t0 = performance.now()
  const prov = def.provenance
  if (!prov || (baseFo.memWords ?? 0) > 0) {
    return { ok: false, stage: "no-provenance", ms: performance.now() - t0 }
  }

  const entrySpec = prov.fnSpecs[prov.rawFoModule.entry]
  if (!entrySpec || entrySpec.kind !== "top") {
    return { ok: false, stage: "no-provenance", ms: performance.now() - t0 }
  }
  const verifyHandleCir = (h: number, cir: CoreExpr): boolean => {
    if (verifiedHandleCache.has(h)) return true
    const prevCs = elab.cs
    elab.cs = compileSession as unknown as Session<Tree>
    try {
      const rebuilt = coreToTree(cir) as unknown as number
      if (rebuilt !== h) return false
      verifiedHandleCache.add(h)
      return true
    } finally {
      elab.cs = prevCs
    }
  }
  if (!verifyHandleCir(def.handle, entrySpec.cir)) {
    return { ok: false, stage: "coreToTree-mismatch", ms: performance.now() - t0 }
  }
  for (const h of prov.usedHandles) {
    const info = coreByHandle.get(h)
    if (!info || !verifyHandleCir(h, info.cir)) {
      return { ok: false, stage: "coreToTree-mismatch", ms: performance.now() - t0 }
    }
  }

  const tb = treeBuilder(certSession)
  const leaf = certSession.leaf()
  const noneH = tb.pair(tb.str("None"), leaf)
  const someH = (v: number) => tb.pair(tb.str("Some"), v)
  const xfer = (h: number): number => {
    let dst = xferMemo.get(h)
    if (dst === undefined) {
      dst = certSession.loadTernary!(compileSession.dumpTernary!(h))
      xferMemo.set(h, dst)
    }
    return dst
  }

  const knownEntries: number[] = []
  for (const h of prov.usedHandles) {
    const info = coreByHandle.get(h)!
    knownEntries.push(tb.pair(xfer(h), encodeCoreExprToDisp(compileSession, certSession, info.cir, xferMemo)))
  }
  const knownMapH = tb.list(knownEntries)

  const peerTableH = tb.list(
    prov.peerTable.map(p => tb.pair(xfer(p.handle), tb.pair(tb.nat(p.fnIdx), tb.nat(p.arity)))),
  )
  const specTableH = tb.list(
    prov.specTable.map(sp =>
      tb.pair(
        tb.nat(sp.fnIdx),
        tb.pair(
          xfer(sp.peerHandle),
          tb.pair(
            tb.nat(sp.paramIdx),
            tb.pair(
              tb.nat(sp.targetFnIdx),
              tb.pair(tb.nat(sp.capCount), tb.pair(tb.nat(sp.remArity), tb.nat(sp.origArity))),
            ),
          ),
        ),
      ),
    ),
  )
  const asOptH = prov.asApplyHandle !== undefined ? someH(xfer(prov.asApplyHandle)) : noneH
  const fnSpecsH = tb.list(
    prov.fnSpecs.map(sp => {
      if (sp.kind === "top") {
        const cirH = encodeCoreExprToDisp(compileSession, certSession, sp.cir, xferMemo)
        const arOpt = sp.expectedArity !== undefined ? someH(tb.nat(sp.expectedArity)) : noneH
        return tb.pair(tb.str("Top"), tb.pair(cirH, arOpt))
      }
      if (sp.kind === "spec") {
        return tb.pair(
          tb.str("Spec"),
          tb.pair(
            xfer(sp.peerHandle),
            tb.pair(
              tb.nat(sp.paramIdx),
              tb.pair(tb.nat(sp.targetFnIdx), tb.pair(tb.nat(sp.capCount), tb.nat(sp.remArity))),
            ),
          ),
        )
      }
      return tb.pair(tb.str("InnerFix"), leaf)
    }),
  )

  const { modHandle: rawModH } = encodeFoModuleToDisp(certSession, prov.rawFoModule)
  const { modHandle: optModH } = encodeFoModuleToDisp(certSession, baseFo)
  const remapH = tb.list(prov.remap.map(([r, o]) => tb.pair(tb.nat(r), tb.nat(o))))

  let vc = certSession.apply(harness.verifyCoreModFn, knownMapH)
  vc = certSession.apply(vc, peerTableH)
  vc = certSession.apply(vc, specTableH)
  vc = certSession.apply(vc, asOptH)
  vc = certSession.apply(vc, fnSpecsH)
  vc = certSession.apply(vc, rawModH)
  if (vc !== leaf) {
    return { ok: false, stage: "verify-core-mod", ms: performance.now() - t0 }
  }

  let vo = certSession.apply(harness.verifyOptModFn, rawModH)
  vo = certSession.apply(vo, optModH)
  vo = certSession.apply(vo, remapH)
  if (vo !== leaf) {
    return { ok: false, stage: "verify-opt-mod", ms: performance.now() - t0 }
  }

  return { ok: true, stage: "ok", baseFoModH: optModH, ms: performance.now() - t0 }
}

/// End-to-end CompCert-style structural certification of ANY un-transformed `AutoCompiledDef`
/// (including large multi-function modules like `advance_ev` and `seed_engine`) in O(|AST|):
///   1. Zero-trust `verifyBaseFoProvenance` (`coreToTree === handle` + `Fo.verify_core_mod` + `Fo.verify_opt_mod`).
///   2. Pure-Disp `Fo.compile_mod_tce(optFoModule) === buildWModule(wasmModule)` confirming exact `WTModule` identity.
export function verifyAutoCompiledDefStructural(
  compileSession: WasmEvalSession,
  certSession: WasmEvalSession,
  harness: FoKernelCertHarness,
  def: AutoCompiledDef,
  coreByHandle: ReadonlyMap<number, { name: string; cir: CoreExpr }>,
  xferMemo: Map<number, number> = new Map(),
  verifiedHandleCache: Set<number> = new Set(),
): StructuralCertResult {
  const t0 = performance.now()
  if (def.linearMemApplied || def.egraphReport?.improved || def.unboxedNatReport?.applied || (def.foModule.memWords ?? 0) > 0) {
    return { ok: false, stage: "no-provenance", ms: performance.now() - t0 }
  }
  const base = verifyBaseFoProvenance(compileSession, certSession, harness, def, def.foModule, coreByHandle, xferMemo, verifiedHandleCache)
  if (!base.ok) return { ok: false, stage: base.stage, ms: performance.now() - t0 }

  // Exact hash-consed `WTModule` equality `Fo.compile_mod_tce(optModH) === buildWModule(def.wasmModule)`!
  const dispProgH = certSession.apply(harness.compileModTceFn, base.baseFoModH!)
  const tsProgH = buildWModule(certSession, def.wasmModule)
  if (dispProgH !== tsProgH) {
    return { ok: false, stage: "compile-mod-tce-mismatch", ms: performance.now() - t0 }
  }

  return { ok: true, stage: "ok", ms: performance.now() - t0 }
}
