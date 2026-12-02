import { spanOf, type Span } from "../core/ir.js"
import type { Expr, RecMember, Tok } from "../parse.js"

export const OPEN_PUNCT = new Set(["(", "call(", "idx[", "<->[", "[", "{"])
export const CLOSE_PUNCT = new Set([")", "]", "}"])

export const isPunct = (t: Tok | undefined, v: string): boolean => t?.t === "punct" && t.v === v
export const isId = (t: Tok | undefined, v?: string): boolean => t?.t === "id" && (v === undefined || t.v === v)
export const isKw = (t: Tok | undefined, v?: string): boolean => t?.t === "kw" && (v === undefined || t.v === v)

export const spanBefore = (a: Span, b: Span): boolean =>
  a.line < b.line || (a.line === b.line && a.col < b.col)

export const spanWithin = (s: Span, outer: Span): boolean =>
  !spanBefore(s, outer) && (s.line < outer.endLine || (s.line === outer.endLine && s.col < outer.endCol))

/// Match the closing token index for an opening delimiter at `openIdx`, or -1.
export function matchClose(toks: Tok[], openIdx: number): number {
  let depth = 0
  for (let i = openIdx; i < toks.length; i++) {
    const t = toks[i]
    if (t.t === "punct" && OPEN_PUNCT.has(t.v)) depth++
    else if (t.t === "punct" && CLOSE_PUNCT.has(t.v)) {
      depth--
      if (depth === 0) return i
    }
  }
  return -1
}

/// Count top-level comma-separated arguments inside `call( ... )` starting at `openIdx`.
export function callArgCount(toks: Tok[], openIdx: number, closeIdx: number): number {
  let hasContent = false
  let commas = 0
  let depth = 0
  for (let i = openIdx + 1; i < closeIdx; i++) {
    const t = toks[i]
    if (t.t === "nl") continue
    hasContent = true
    if (t.t === "punct" && OPEN_PUNCT.has(t.v)) depth++
    else if (t.t === "punct" && CLOSE_PUNCT.has(t.v)) depth--
    else if (depth === 0 && isPunct(t, ",")) commas++
  }
  return hasContent ? commas + 1 : 0
}

/// Depth-first walk over any AST node or array of nodes.
export function walkAst(node: unknown, visit: (n: Expr | RecMember) => void): void {
  if (!node || typeof node !== "object") return
  if (Array.isArray(node)) {
    for (const item of node) walkAst(item, visit)
    return
  }
  const obj = node as Record<string, unknown>
  if (typeof obj.tag === "string") visit(obj as Expr | RecMember)
  for (const val of Object.values(obj)) {
    if (val && typeof val === "object") walkAst(val, visit)
  }
}

/// Collect all referenced `var` and qualified `Type.field` names in an AST subtree.
export function collectVars(node: unknown, out = new Set<string>()): Set<string> {
  walkAst(node, n => {
    if (n.tag === "var") out.add(n.name)
    else if (n.tag === "proj" && n.target.tag === "var") out.add(`${n.target.name}.${n.field}`)
  })
  return out
}

/// First token index whose span starts at or after `span`.
export function firstTokInSpan(toks: Tok[], span: Span): number {
  for (let i = 0; i < toks.length; i++) {
    const s = spanOf(toks[i])
    if (s && !spanBefore(s, span)) return i
  }
  return -1
}

/// True when `item` is a top-level `let` declaration (`head = var("let")`).
export function isTopLet(item: RecMember): boolean {
  return item.tag === "field" && item.head?.tag === "var" && item.head.name === "let"
}

/// True when `item` has a `guard(...)` decorator head.
export function hasGuardHead(item: RecMember): boolean {
  if (item.tag !== "field" || !item.head) return false
  let cur: Expr | undefined = item.head
  while (cur) {
    if (cur.tag === "var" && cur.name === "guard") return true
    if (cur.tag === "app") cur = cur.f
    else break
  }
  return false
}
