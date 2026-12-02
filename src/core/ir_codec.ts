// Codec between Disp-encoded Core IR trees (emitted by Disp-written frontends
// using `lib/syntax/core_ir.disp`) and the TypeScript CoreExpr/CoreItem types
// consumed by the core driver (`src/elab/driver.ts`).

import type { Tree } from "../eval/eager.js"
import type { Session } from "../eval/types.js"
import { type CoreExpr, type Span, attachSpan, spanOf, copySpan, formatSpan, coreLit, coreVar, coreApp, coreLam } from "./ir.js"
import type { CoreItem, CoreGiven, FrontendModule, FrontendEnv, ResolvedRecord } from "./frontend.js"
import { elab, type ScopeEntry } from "../elab/state.js"
import { treeToNat, treeToString } from "../elab/literals.js"
import { coreToTree } from "../elab/cir.js"
import { sugarTree, type SugarName } from "../elab/vocab.js"

/// Decoded expression AST produced by a Disp-hosted frontend.
export type CoreTreeExpr =
  | { tag: "leaf" }
  | { tag: "lit"; tree: Tree }
  | { tag: "var"; name: string }
  | { tag: "sugar"; name: string }
  | { tag: "app"; f: CoreTreeExpr; x: CoreTreeExpr }
  | { tag: "lam"; x: string; body: CoreTreeExpr }
  | { tag: "use"; path: string; raw: boolean; fills: [string, CoreTreeExpr][] | null }

function decodeList(s: Session<Tree>, t: Tree): Tree[] {
  const out: Tree[] = []
  let cur = s.classify!(t)
  while (cur.tag === "fork") {
    out.push(cur.left)
    cur = s.classify!(cur.right)
  }
  if (cur.tag !== "leaf") throw new Error("ir_codec: expected list (nil-terminated fork chain)")
  return out
}

function decodePair(s: Session<Tree>, t: Tree, ctx: string): [Tree, Tree] {
  const c = s.classify!(t)
  if (c.tag !== "fork") throw new Error(`ir_codec: expected pair in ${ctx}`)
  return [c.left, c.right]
}

function decodeOpt(s: Session<Tree>, t: Tree): Tree | null {
  const c = s.classify!(t)
  if (c.tag === "leaf") return null
  if (c.tag === "stem") return c.child
  throw new Error("ir_codec: expected option (leaf = none, stem = some)")
}

function decodeBool(s: Session<Tree>, t: Tree): boolean {
  const c = s.classify!(t)
  return c.tag === "leaf" // Disp Bool: true = leaf, false = stem(leaf)
}

function decodeExpr(s: Session<Tree>, t: Tree, sourcePath?: string): CoreTreeExpr {
  const [tagTree, payload] = decodePair(s, t, "CoreExpr")
  const tag = treeToString(tagTree)
  switch (tag) {
    case "Span": {
      const [locTree, innerTree] = decodePair(s, payload, "Span")
      const [lineT, colT] = decodePair(s, locTree, "Span.loc")
      const line = treeToNat(lineT)
      const col = treeToNat(colT)
      const inner = decodeExpr(s, innerTree, sourcePath)
      const span: Span = sourcePath
        ? { line, col, endLine: line, endCol: col, source: sourcePath }
        : { line, col, endLine: line, endCol: col }
      return attachSpan(inner, span)
    }
    case "Leaf":
      return { tag: "leaf" }
    case "Lit":
      return { tag: "lit", tree: payload }
    case "Var":
      return { tag: "var", name: treeToString(payload) }
    case "Sugar":
      return { tag: "sugar", name: treeToString(payload) }
    case "App": {
      const [f, x] = decodePair(s, payload, "App")
      return { tag: "app", f: decodeExpr(s, f, sourcePath), x: decodeExpr(s, x, sourcePath) }
    }
    case "Lam": {
      const [nameT, bodyT] = decodePair(s, payload, "Lam")
      return { tag: "lam", x: treeToString(nameT), body: decodeExpr(s, bodyT, sourcePath) }
    }
    case "Use": {
      const [pathT, rest] = decodePair(s, payload, "Use")
      const [rawT, optFillsT] = decodePair(s, rest, "Use.rest")
      const fillsTree = decodeOpt(s, optFillsT)
      let fills: [string, CoreTreeExpr][] | null = null
      if (fillsTree != null) {
        fills = decodeList(s, fillsTree).map(entry => {
          const [kT, vT] = decodePair(s, entry, "Use.fill")
          return [treeToString(kT), decodeExpr(s, vT, sourcePath)] as [string, CoreTreeExpr]
        })
      }
      return { tag: "use", path: treeToString(pathT), raw: decodeBool(s, rawT), fills }
    }
    default:
      throw new Error(`ir_codec: unknown CoreExpr tag '${tag}'`)
  }
}

function decodeItem(s: Session<Tree>, t: Tree, sourcePath?: string): CoreItem<CoreTreeExpr> {
  const [tagTree, payload] = decodePair(s, t, "CoreItem")
  const tag = treeToString(tagTree)
  switch (tag) {
    case "ItemSpan": {
      const [locTree, innerTree] = decodePair(s, payload, "ItemSpan")
      const [lineT, endLineT] = decodePair(s, locTree, "ItemSpan.loc")
      const inner = decodeItem(s, innerTree, sourcePath)
      if (inner.tag === "declare" || inner.tag === "test") {
        inner.line = treeToNat(lineT)
        inner.endLine = treeToNat(endLineT)
      }
      return inner
    }
    case "Def": {
      const [nameT, rest] = decodePair(s, payload, "Def")
      const [optTy, valT] = decodePair(s, rest, "Def.rest")
      const tyT = decodeOpt(s, optTy)
      return {
        tag: "declare",
        name: treeToString(nameT),
        type: tyT != null ? decodeExpr(s, tyT, sourcePath) : null,
        value: decodeExpr(s, valT, sourcePath),
      }
    }
    case "Let": {
      const [nameT, rest] = decodePair(s, payload, "Let")
      const [optTy, valT] = decodePair(s, rest, "Let.rest")
      const tyT = decodeOpt(s, optTy)
      return {
        tag: "declare",
        name: treeToString(nameT),
        head: { tag: "var", name: "let" },
        headName: "let",
        type: tyT != null ? decodeExpr(s, tyT, sourcePath) : null,
        value: decodeExpr(s, valT, sourcePath),
      }
    }
    case "Decl": {
      const [headT, rest1] = decodePair(s, payload, "Decl")
      const [nameT, rest2] = decodePair(s, rest1, "Decl.name")
      const [optTy, optVal] = decodePair(s, rest2, "Decl.body")
      const head = decodeExpr(s, headT, sourcePath)
      const tyT = decodeOpt(s, optTy)
      const valT = decodeOpt(s, optVal)
      return {
        tag: "declare",
        name: treeToString(nameT),
        head,
        headName: head.tag === "var" ? head.name : undefined,
        type: tyT != null ? decodeExpr(s, tyT, sourcePath) : null,
        value: valT != null ? decodeExpr(s, valT, sourcePath) : null,
      }
    }
    case "Given": {
      const [nameT, rest] = decodePair(s, payload, "Given")
      const [optTy, optDflt] = decodePair(s, rest, "Given.rest")
      const tyT = decodeOpt(s, optTy)
      const dfltT = decodeOpt(s, optDflt)
      return {
        tag: "declare",
        name: treeToString(nameT),
        head: { tag: "var", name: "given" },
        headName: "given",
        type: tyT != null ? decodeExpr(s, tyT, sourcePath) : null,
        value: dfltT != null ? decodeExpr(s, dfltT, sourcePath) : null,
      }
    }
    case "Open":
      return { tag: "open", expr: decodeExpr(s, payload, sourcePath) }
    case "Test": {
      const [lhsT, rhsT] = decodePair(s, payload, "Test")
      return { tag: "test", lhs: decodeExpr(s, lhsT, sourcePath), rhs: decodeExpr(s, rhsT, sourcePath) }
    }
    default:
      throw new Error(`ir_codec: unknown CoreItem tag '${tag}'`)
  }
}

/// Decode `pair("Ok", items)` or `pair("Err", msg)` returned by a Disp-written `parse` function.
export function decodeCoreModule(
  s: Session<Tree>,
  resultTree: Tree,
  frontendName: string,
  sourcePath?: string,
): FrontendModule<CoreTreeExpr> {
  const [tagTree, payload] = decodePair(s, resultTree, `${frontendName} parse result`)
  const tag = treeToString(tagTree)
  if (tag === "Err") {
    throw new Error(`${frontendName}: ${treeToString(payload)}`)
  }
  if (tag !== "Ok") {
    throw new Error(`${frontendName}: parse must return pair("Ok", items) or pair("Err", msg), got '${tag}'`)
  }
  const items = decodeList(s, payload).map(it => decodeItem(s, it, sourcePath))
  const givens: CoreGiven<CoreTreeExpr>[] = []
  let hasExports = false
  for (const it of items) {
    if (it.tag === "declare") {
      if (it.headName === "given") givens.push({ name: it.name, type: it.type, dflt: it.value })
      else if (it.headName !== "let") hasExports = true
    }
  }
  return { items, givens, hasExports }
}

function resolveUseNode(e: Extract<CoreTreeExpr, { tag: "use" }>, env: FrontendEnv): ScopeEntry {
  let fills: Map<string, Tree> | undefined
  if (e.fills !== null) {
    fills = new Map()
    for (const [k, v] of e.fills) {
      fills.set(k, coreToTree(lowerCoreTreeExpr(v, env)))
    }
  }
  return env.resolveUse(e.path, e.raw, fills)
}

/// Lower a decoded `CoreTreeExpr` to a canonical `CoreExpr`, preserving spans.
export function lowerCoreTreeExpr(e: CoreTreeExpr, env: FrontendEnv, bound: Set<string> = new Set()): CoreExpr {
  const res = lowerCoreTreeInner(e, env, bound)
  return copySpan(e, res)
}

function lowerCoreTreeInner(e: CoreTreeExpr, env: FrontendEnv, bound: Set<string>): CoreExpr {
  switch (e.tag) {
    case "leaf":
      return coreLit(elab.cs.leaf())
    case "lit":
      return coreLit(e.tree)
    case "var": {
      if (!bound.has(e.name)) {
        const entry = env.lookup(e.name)
        if (entry?.tree != null) return coreLit(entry.tree)
      }
      return coreVar(e.name)
    }
    case "sugar": {
      const target = sugarTree(env.lookup, e.name as SugarName)
      if (target != null) return coreLit(target)
      const sp = spanOf(e)
      throw new Error(`frontend sugar '${e.name}' is not in scope${sp ? ` (at ${formatSpan(sp)})` : ""}`)
    }
    case "app":
      return coreApp(lowerCoreTreeExpr(e.f, env, bound), lowerCoreTreeExpr(e.x, env, bound))
    case "lam": {
      const inner = new Set(bound)
      inner.add(e.x)
      return coreLam(e.x, lowerCoreTreeExpr(e.body, env, inner))
    }
    case "use": {
      const entry = resolveUseNode(e, env)
      return coreLit(entry.tree!)
    }
  }
}

/// Resolve static module/record metadata for `open` / projection on a `CoreTreeExpr`.
export function resolveCoreTreeRecord(e: CoreTreeExpr, env: FrontendEnv): ResolvedRecord | undefined {
  if (e.tag === "var") {
    const entry = env.lookup(e.name)
    return entry?.fields
      ? { fields: entry.fields, fieldTrees: entry.fieldTrees, fieldTypes: entry.fieldTypes, fieldGuards: entry.fieldGuards, fieldCerts: entry.fieldCerts, fieldParams: entry.fieldParams }
      : undefined
  }
  if (e.tag === "use") {
    const entry = resolveUseNode(e, env)
    return entry.fields
      ? { fields: entry.fields, fieldTrees: entry.fieldTrees, fieldTypes: entry.fieldTypes, fieldGuards: entry.fieldGuards, fieldCerts: entry.fieldCerts, fieldParams: entry.fieldParams }
      : undefined
  }
  return undefined
}
