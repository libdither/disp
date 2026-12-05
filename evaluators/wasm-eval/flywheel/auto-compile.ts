// Phase F0a: Deterministic First-Order Disp (`CoreExpr`) -> `FO_IR` -> `WTModule` Auto-Compiler.
//
// Captures each definition's lowered `CoreExpr` (`src/core/ir.ts`) before bracket abstraction,
// recognizes Disp's basic constructs (`if`/`cond`/`select`, `triage`, `==`, `pair`/`.fst`/`.snd`,
// `is_leaf`/`is_stem`/`is_fork`, `succ`/`nat_pred`, `not`/`and`/`or`, `let` beta-redexes,
// `fix`/`rec` self- and nested-recursion, closed constants -> `WInstr::TConst`, and callback
// arguments -> `WInstr::TApply`), lifts into `FoModule` (`FO_IR`), and lowers straight to
// `WTModule` (`WModule` with `isTree: true`).

import { resolve } from "node:path"
import { parseProgram, type CoreExpr, type Decl, type ParseCoreExprInfo } from "../../../src/compile.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { W, buildWModule, dumpTreeDag, instrCount, loadTreeDag, treeBuilder, type TreeConstPayload, type TreeDagNode, type WFunc, type WInstr, type WModule } from "./ast.js"

// ---- 1. Clean First-Order Recursive IR (`FO_IR`) shared across F0a, F0b, and F1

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

export interface FoFunc {
  name: string
  params: string[]
  body: FoExpr
}

export interface FoModule {
  fns: FoFunc[]
  entry: number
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

function substVar(e: CoreExpr, from: string, to: CoreExpr): CoreExpr {
  if (e.tag === "lit") return e
  if (e.tag === "var") return e.name === from ? to : e
  if (e.tag === "app") return { tag: "app", f: substVar(e.f, from, to), x: substVar(e.x, from, to) }
  if (e.x === from) return e
  return { tag: "lam", x: e.x, body: substVar(e.body, from, to) }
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

  // Track active lifted recursive functions: varName -> { fnIdx, arity, captured }
  type RecTarget = { fnIdx: number; arity: number; captured: string[] }
  // Memoized peer `FoFunc`s lifted from `opts.coreByHandle` (handle -> { fnIdx, arity } | null if unliftable)
  const peerByHandle = new Map<number, { fnIdx: number; arity: number } | null>()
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

  const tryLiftPeer = (handle: number, inlineDepth: number): { fnIdx: number; arity: number } | null => {
    if (handle === prelude.leaf) return null
    if (peerByHandle.has(handle)) return peerByHandle.get(handle)!
    if (!opts.coreByHandle || fns.length >= maxFns) return null
    const info = opts.coreByHandle.get(handle)
    if (!info) return null
    const top = peelTopLevel(info.cir)
    if (top.params.length === 0 || top.params.length > 12) {
      peerByHandle.set(handle, null)
      return null
    }
    const fnIdx = fns.length
    const entry = { fnIdx, arity: top.params.length }
    // Register BEFORE lowering body to support direct/mutual recursion!
    peerByHandle.set(handle, entry)
    fns.push({ name: info.name, params: top.params, body: { tag: "leaf" } })
    const recs = new Map<string, RecTarget>()
    if (top.selfName !== null) {
      const selfArity = top.params.length - top.capturedForSelf.length
      recs.set(top.selfName, { fnIdx, arity: selfArity, captured: top.capturedForSelf })
    }
    const lowered = lowerExpr(top.body, new Set(top.params), recs, inlineDepth)
    if (!lowered) {
      // Roll back this peer entry if lowering failed
      fns.length = fnIdx
      peerByHandle.set(handle, null)
      return null
    }
    fns[fnIdx].body = lowered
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
    if (specPeerByKey.has(key)) return specPeerByKey.get(key)!
    if (!opts.coreByHandle || fns.length >= maxFns) return null
    const info = opts.coreByHandle.get(handle)
    if (!info) return null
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
    specPeerByKey.set(key, entry)
    fns.push({ name: `${info.name}__spec_${fnIdx}`, params: specParams, body: { tag: "leaf" } })
    const childRecs = new Map<string, RecTarget>()
    childRecs.set(cbParam, { fnIdx: targetFnIdx, arity: remArity, captured: capParams })
    if (top.selfName !== null) {
      // Recursive self-call inside a specialized peer is rare; disallow unless captured matches.
      childRecs.delete(top.selfName)
    }
    const lowered = lowerExpr(top.body, new Set(specParams), childRecs, inlineDepth)
    if (!lowered) {
      fns.length = fnIdx
      specPeerByKey.set(key, null)
      return null
    }
    fns[fnIdx].body = lowered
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
      const name = head.x === "_" ? fresh("ign") : head.x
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
        const captured = [...fvsSet].filter(v => scope.has(v))
        if (captured.length !== fvsSet.size) return null

        const fnIdx = fns.length
        fns.push({ name: `${opts.name ?? "fn"}__${selfName}_${fnIdx}`, params: [...captured, ...innerParams], body: { tag: "leaf" } })
        const childRecs = new Map(recs)
        childRecs.set(selfName, { fnIdx, arity: innerParams.length, captured })
        const childScope = new Set<string>([...captured, ...innerParams])
        const loweredInner = lowerExpr(innerBody, childScope, childRecs, inlineDepth)
        if (!loweredInner) return null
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
        const callArgs: FoExpr[] = rt.captured.map(v => ({ tag: "var", name: v }))
        for (let i = 0; i < rt.arity; i++) {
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
      const known = opts.coreByHandle.get(h)
      if (known) {
        const hasLamArg = args.some(a => a.tag === "lam")
        const unwrapped = unwrapRoot(known.cir)
        if (hasLamArg && unwrapped.tag === "lam" && inlineDepth < 6) {
          const specialized = betaReduceLams(unwrapped, args)
          const res = lowerExpr(specialized, scope, recs, inlineDepth + 1)
          if (res) return res
        }
        // Specialize peers receiving a bare or partially-applied recursive callback (e.g.
        // `seed_step(seed_engine(nat_pred(fuel)), ...)` or `run_dispatch(Eval.run, ...)`)
        // into zero-closure direct-`Call` peer functions!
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
  const recs = new Map<string, RecTarget>()
  if (top.selfName !== null) {
    const selfArity = top.params.length - top.capturedForSelf.length
    recs.set(top.selfName, { fnIdx: entryIdx, arity: selfArity, captured: top.capturedForSelf })
  }
  const scope = new Set<string>(top.params)
  const lowered = lowerExpr(top.body, scope, recs, 0)
  if (!lowered) return null
  fns[entryIdx].body = lowered
  return { fns, entry: entryIdx }
}

// ---- 4. `FoModule` -> `WTModule` deterministic codegen

/// Lower a single `FoFunc` to a `WTFunc` (all locals & stack slots statically typed as `Tree`,
/// with word-valued conditions kept inline inside `If` so zero stray Bool allocations occur).
function lowerFoFunc(fn: FoFunc): WFunc {
  const locals = new Map<string, number>()
  for (let i = 0; i < fn.params.length; i++) locals.set(fn.params[i], i)
  let nextLocal = fn.params.length
  const allocLocal = (name?: string): number => {
    const idx = nextLocal++
    if (name !== undefined) locals.set(name, idx)
    return idx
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
      case "stem":
        return [...emitTree(e.a, env), W.tmkstem]
      case "fork":
        return [...emitTree(e.l, env), ...emitTree(e.r, env), W.tmkfork]
      case "let": {
        const valCode = emitTree(e.val, env)
        const idx = allocLocal()
        const nextEnv = new Map(env)
        nextEnv.set(e.name, idx)
        return [...valCode, W.lset(idx), ...emitTree(e.body, nextEnv)]
      }
      case "if":
        return [...emitCondWord(e.cond, env), W.if(emitTree(e.then, env), emitTree(e.els, env))]
      case "triage": {
        const tmp = allocLocal()
        const stemIdx = allocLocal()
        const flIdx = allocLocal()
        const frIdx = allocLocal()
        const stemEnv = new Map(env)
        stemEnv.set(e.stemVar, stemIdx)
        const forkEnv = new Map(env)
        forkEnv.set(e.forkL, flIdx)
        forkEnv.set(e.forkR, frIdx)
        return [
          ...emitTree(e.scrut, env),
          W.lset(tmp),
          W.lget(tmp),
          W.ttag,
          W.const(0),
          W.bin("Eq"),
          W.if(emitTree(e.onLeaf, env), [
            W.lget(tmp),
            W.ttag,
            W.const(1),
            W.bin("Eq"),
            W.if(
              [W.lget(tmp), W.tchild0, W.lset(stemIdx), ...emitTree(e.onStem, stemEnv)],
              [
                W.lget(tmp),
                W.tchild0,
                W.lset(flIdx),
                W.lget(tmp),
                W.tchild1,
                W.lset(frIdx),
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
      case "snd": {
        // `pair_snd`: fork(l,r)->r, stem(c)->c (= TChild0), leaf->leaf (= TChild0)
        const tmp = allocLocal()
        return [
          ...emitTree(e.x, env),
          W.ltee(tmp),
          W.ttag,
          W.const(2),
          W.bin("Eq"),
          W.if([W.lget(tmp), W.tchild1], [W.lget(tmp), W.tchild0]),
        ]
      }
      case "call": {
        const out: WInstr[] = []
        for (const a of e.args) out.push(...emitTree(a, env))
        out.push(W.call(e.fnIdx))
        return out
      }
      case "apply":
        return [...emitTree(e.f, env), ...emitTree(e.x, env), W.tapply]
    }
  }

  const body = emitTree(fn.body, locals)
  const numLocals = nextLocal - fn.params.length
  return W.tfunc(fn.params.length, numLocals, 0, body)
}

/// Lower an entire `FoModule` to a `WTModule` (100% deterministic, 0 LLM tokens).
export function lowerFoModuleToWasm(mod: FoModule): WModule {
  const fns = mod.fns.map(lowerFoFunc)
  return W.tmodule(fns, mod.entry)
}

// ---- 5. Module-level auto-compilation & inspection helper

export interface AutoCompiledDef {
  name: string
  sourcePath: string
  handle: number
  arity: number
  foModule: FoModule
  wasmModule: WModule
  progHandle: number
  ops: number
}

/// Parse `moduleFiles` with `onCoreExpr`, extract `FoModule`s for every eligible definition,
/// and compile them deterministically to `WTModule`s.
export function autoCompileDispFiles(
  session: WasmEvalSession,
  moduleFiles: readonly string[],
  opts: { filterNames?: ReadonlySet<string>; arities?: ReadonlyMap<string, number>; raw?: boolean } = {},
): { compiled: AutoCompiledDef[]; skipped: string[]; prelude: PreludeHandles; coreByHandle: Map<number, { name: string; cir: CoreExpr }> } {
  const captured: ParseCoreExprInfo[] = []
  const coreByHandle = new Map<number, { name: string; cir: CoreExpr }>()
  const targetPaths = new Set(moduleFiles.map(f => resolve(f)))
  const rawKw = opts.raw ? "raw " : ""
  const driverSrc = moduleFiles.map(f => `open use ${rawKw}"${resolve(f)}"`).join("\n") + "\n"
  parseProgram(driverSrc, resolve("_auto_compile_driver.disp"), {
    session: session as unknown as Session<Tree>,
    onCoreExpr: info => {
      const h = info.tree as unknown as number
      if (!coreByHandle.has(h)) coreByHandle.set(h, { name: info.name, cir: info.cir })
      if (info.sourcePath && targetPaths.has(resolve(info.sourcePath))) {
        captured.push(info)
      }
    },
  })
  const prelude = resolvePreludeHandles(session)

  const compiled: AutoCompiledDef[] = []
  const skipped: string[] = []
  const seen = new Set<string>()
  const constCache = new Map<number, TreeConstPayload>()
  for (const info of captured) {
    if (seen.has(info.name)) continue
    if (opts.filterNames && !opts.filterNames.has(info.name)) continue
    seen.add(info.name)
    const arity = opts.arities?.get(info.name)
    const foModule = extractFoModule(session, info.cir, prelude, {
      name: info.name,
      arity,
      coreByHandle,
      constCache,
      selfHandle: info.tree as unknown as number,
    })
    if (!foModule) {
      skipped.push(info.name)
      continue
    }
    const wasmModule = lowerFoModuleToWasm(foModule)
    const progHandle = buildWModule(session, wasmModule)
    const ops = wasmModule.fns.reduce((n, f) => n + instrCount(f), 0)
    compiled.push({
      name: info.name,
      sourcePath: info.sourcePath ?? "",
      handle: info.tree as unknown as number,
      arity: foModule.fns[foModule.entry].params.length,
      foModule,
      wasmModule,
      progHandle,
      ops,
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
  evalModFn: number
  certifyCompilerFn: number
  certifyFn1: number
  certifyFn2: number
  certifyFn3: number
  certifyRec1: number
  certifyRec2: number
  certifyRecBool2: number
  certifyRecHo2: number
  certifyRec3: number
}

/// Load `lib/wasm/fo_compiler.disp` into a `strictKernel: true` session for Phase F0b certification.
export function loadFoKernelCertHarness(session: WasmEvalSession): FoKernelCertHarness {
  const decls = parseProgram(
    [
      `open use "lib/kernel/prelude.disp"`,
      `open use "lib/wasm/fo_compiler.disp"`,
      `_yes := YES`,
      `_compile_mod := Fo.compile_mod`,
      `_eval_mod := Fo.eval_mod`,
      `_cert_compiler := Fo.certify_compiler`,
      `_cert_fn1 := Fo.certify_fn_1`,
      `_cert_fn2 := Fo.certify_fn_2`,
      `_cert_fn3 := Fo.certify_fn_3`,
      `_cert_rec1 := Fo.certify_rec_1`,
      `_cert_rec2 := Fo.certify_rec_2`,
      `_cert_rec_bool2 := Fo.certify_rec_bool_2`,
      `_cert_rec_ho2 := Fo.certify_rec_ho2`,
      `_cert_rec3 := Fo.certify_rec_3`,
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
    evalModFn: by.get("_eval_mod")!,
    certifyCompilerFn: by.get("_cert_compiler")!,
    certifyFn1: by.get("_cert_fn1")!,
    certifyFn2: by.get("_cert_fn2")!,
    certifyFn3: by.get("_cert_fn3")!,
    certifyRec1: by.get("_cert_rec1")!,
    certifyRec2: by.get("_cert_rec2")!,
    certifyRecBool2: by.get("_cert_rec_bool2")!,
    certifyRecHo2: by.get("_cert_rec_ho2")!,
    certifyRec3: by.get("_cert_rec3")!,
  }
}
