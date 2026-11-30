import { spanOf } from "../../core/ir.js"
import type { Expr, Tok } from "../../parse.js"
import type { LintRule } from "../types.js"
import { callArgCount, firstTokInSpan, isId, isKw, isPunct, matchClose, OPEN_PUNCT, CLOSE_PUNCT, spanWithin, walkAst } from "../util.js"

const UNSAFE_UNWRAP_PUNCT = new Set(["->", "=>", "→", ":=", ":=>", "=", ";", ",", "|", "<-"])
const POSTFIX_AFTER_PAREN = new Set([".", "call(", "idx["])

/// Find matching `(` for `)` at `closeIdx`, or -1.
function matchOpen(toks: Tok[], closeIdx: number): number {
  let depth = 0
  for (let i = closeIdx; i >= 0; i--) {
    const t = toks[i]
    if (t.t === "punct" && CLOSE_PUNCT.has(t.v)) depth++
    else if (t.t === "punct" && OPEN_PUNCT.has(t.v)) {
      depth--
      if (depth === 0) return i
    }
  }
  return -1
}

/// True when `( toks[open+1 .. close-1] )` can be unwrapped safely as an operand of `op` (`&&` or `||`).
function canUnwrapBoolOperand(toks: Tok[], openIdx: number, closeIdx: number, op: "&&" | "||"): boolean {
  if (!isPunct(toks[openIdx], "(") || !isPunct(toks[closeIdx], ")")) return false
  if (closeIdx <= openIdx + 1) return false
  const openSpan = spanOf(toks[openIdx])
  const closeSpan = spanOf(toks[closeIdx])
  if (!openSpan || !closeSpan || openSpan.line !== closeSpan.line) return false
  // Never unwrap `if (...)`, `match (...)`, or postfix-chained `(...).f` / `(...)(x)`.
  const prev = toks[openIdx - 1]
  if (isKw(prev, "if") || isKw(prev, "match")) return false
  const next = toks[closeIdx + 1]
  if (next?.t === "punct" && POSTFIX_AFTER_PAREN.has(next.v)) return false
  // Never unwrap if directly followed by `->` (type arrow).
  if (isPunct(next, "->") || isPunct(next, "→")) return false

  let depth = 0
  for (let i = openIdx + 1; i < closeIdx; i++) {
    const t = toks[i]
    if (t.t === "punct" && OPEN_PUNCT.has(t.v)) { depth++; continue }
    if (t.t === "punct" && CLOSE_PUNCT.has(t.v)) { depth--; continue }
    if (depth !== 0) continue
    if (t.t === "kw" && (t.v === "if" || t.v === "match")) return false
    if (t.t === "punct" && UNSAFE_UNWRAP_PUNCT.has(t.v)) return false
    if (op === "&&" && isPunct(t, "||")) return false
  }
  return true
}

export const syntaxRules: LintRule[] = [
  {
    id: "prefer-neq",
    category: "syntax",
    severity: "error",
    fixable: true,
    description: "Use infix `a != b` instead of `not(a == b)`.",
    check(ctx) {
      const { toks } = ctx
      for (let i = 0; i + 2 < toks.length; i++) {
        if (!isId(toks[i], "not") || !isPunct(toks[i + 1], "call(")) continue
        const close = matchClose(toks, i + 1)
        if (close < 0) continue
        // Look for a single depth-0 `==` and no depth-0 `&&`, `||`, `,`, `;`, `->`, `=>`.
        let eqIdx = -1
        let safe = true
        let depth = 0
        for (let j = i + 2; j < close; j++) {
          const t = toks[j]
          if (t.t === "punct" && OPEN_PUNCT.has(t.v)) { depth++; continue }
          if (t.t === "punct" && CLOSE_PUNCT.has(t.v)) { depth--; continue }
          if (depth !== 0) continue
          if (isPunct(t, "==")) {
            if (eqIdx >= 0) { safe = false; break }
            eqIdx = j
          } else if (t.t === "punct" && (t.v === "&&" || t.v === "||" || UNSAFE_UNWRAP_PUNCT.has(t.v))) {
            safe = false; break
          } else if (t.t === "kw" && (t.v === "if" || t.v === "match")) {
            safe = false; break
          }
        }
        if (!safe || eqIdx < 0) continue
        const sStart = spanOf(toks[i])!
        const sEnd = spanOf(toks[close])!
        const sEq = spanOf(toks[eqIdx])!
        const startOff = ctx.offsetOf(sStart.line, sStart.col)
        const endOff = ctx.offsetOf(sEnd.endLine, sEnd.endCol)
        const lhsStart = ctx.offsetOf(spanOf(toks[i + 2])!.line, spanOf(toks[i + 2])!.col)
        const eqStart = ctx.offsetOf(sEq.line, sEq.col)
        const eqEnd = ctx.offsetOf(sEq.endLine, sEq.endCol)
        const rhsEnd = ctx.offsetOf(spanOf(toks[close - 1])!.endLine, spanOf(toks[close - 1])!.endCol)
        const lhs = ctx.src.slice(lhsStart, eqStart).trim()
        const rhs = ctx.src.slice(eqEnd, rhsEnd).trim()
        // If directly preceded by `&&`/`||` or inside parens/args, `lhs != rhs` is safe;
        // wrap in parens only if directly followed by postfix `.` / `call(`.
        const replacement = `${lhs} != ${rhs}`
        ctx.report({
          line: sStart.line,
          col: sStart.col,
          message: "use infix '!=' instead of 'not(... == ...)'",
          hint: replacement,
          fix: { start: startOff, end: endOff, replacement },
        })
      }
    },
  },

  {
    id: "prefer-eq-op",
    category: "syntax",
    severity: "error",
    description: "Use infix `a == b` instead of calling `tree_eq(a, b)`.",
    check(ctx) {
      const { toks } = ctx
      for (let i = 0; i + 2 < toks.length; i++) {
        if (!isId(toks[i], "tree_eq") || !isPunct(toks[i + 1], "call(")) continue
        const close = matchClose(toks, i + 1)
        if (close < 0) continue
        if (callArgCount(toks, i + 1, close) !== 2) continue
        const s = spanOf(toks[i])!
        ctx.report({
          line: s.line,
          col: s.col,
          message: "use infix 'a == b' instead of 'tree_eq(a, b)'",
        })
      }
    },
  },

  {
    id: "no-redundant-bool-parens",
    category: "syntax",
    severity: "error",
    fixable: true,
    description: "Avoid redundant parentheses around operands of `&&` and `||`.",
    check(ctx) {
      const { toks } = ctx
      const reported = new Set<number>()
      const checkPair = (openIdx: number, closeIdx: number, op: "&&" | "||") => {
        if (reported.has(openIdx)) return
        if (!canUnwrapBoolOperand(toks, openIdx, closeIdx, op)) return
        reported.add(openIdx)
        const sOpen = spanOf(toks[openIdx])!
        const sClose = spanOf(toks[closeIdx])!
        const start = ctx.offsetOf(sOpen.line, sOpen.col)
        const end = ctx.offsetOf(sClose.endLine, sClose.endCol)
        const inner = ctx.src.slice(start + 1, end - 1)
        ctx.report({
          line: sOpen.line,
          col: sOpen.col,
          message: `redundant parentheses around '${op}' operand`,
          fix: { start, end, replacement: inner },
        })
      }

      for (let i = 0; i < toks.length; i++) {
        const t = toks[i]
        if (t.t !== "punct" || (t.v !== "&&" && t.v !== "||")) continue
        const op = t.v as "&&" | "||"
        // Left operand: `(...) &&`
        if (i > 0 && isPunct(toks[i - 1], ")")) {
          const openIdx = matchOpen(toks, i - 1)
          if (openIdx >= 0) checkPair(openIdx, i - 1, op)
        }
        // Right operand: `&& (...)`
        if (i + 1 < toks.length && isPunct(toks[i + 1], "(")) {
          const closeIdx = matchClose(toks, i + 1)
          if (closeIdx >= 0) checkPair(i + 1, closeIdx, op)
        }
      }
    },
  },

  {
    id: "prefer-short-circuit-bool",
    category: "syntax",
    severity: "error",
    description: "Use short-circuiting `&&` / `||` instead of strict `and(a, b)` / `or(a, b)`.",
    check(ctx) {
      const { toks } = ctx
      for (let i = 0; i + 2 < toks.length; i++) {
        const t = toks[i]
        if (t.t !== "id" || (t.v !== "and" && t.v !== "or")) continue
        if (!isPunct(toks[i + 1], "call(")) continue
        const close = matchClose(toks, i + 1)
        if (close < 0) continue
        if (callArgCount(toks, i + 1, close) !== 2) continue
        const s = spanOf(t)!
        const op = t.v === "and" ? "&&" : "||"
        ctx.report({
          line: s.line,
          col: s.col,
          message: `use short-circuiting '${op}' instead of '${t.v}(a, b)'`,
        })
      }
    },
  },

  {
    id: "prefer-rec",
    category: "syntax",
    severity: "error",
    description: "Use `rec` / `let rec` instead of raw `fix({self, ...} => ...)` on top-level declarations.",
    check(ctx) {
      const { toks, items } = ctx
      for (const it of items) {
        if (it.tag !== "field" || !it.value || it.name.includes(".")) continue
        if (it.value.tag !== "app" || it.value.f.tag !== "var" || it.value.f.name !== "fix") continue
        if (it.value.x.tag !== "binder" || !it.value.x.fat) continue
        const sp = spanOf(it.value) ?? spanOf(it)
        if (!sp) continue
        // Confirm the source actually wrote `fix(` (not `rec`).
        const startIdx = firstTokInSpan(toks, sp)
        if (startIdx < 0) continue
        let foundFix = false
        for (let k = startIdx; k < toks.length; k++) {
          const ts = spanOf(toks[k])
          if (!ts || !spanWithin(ts, sp)) break
          if (isId(toks[k], "fix") && isPunct(toks[k + 1], "call(")) {
            foundFix = true
            ctx.report({
              line: ts.line,
              col: ts.col,
              message: `use 'rec ${it.name}' instead of raw 'fix(...)'`,
            })
            break
          }
          // Only inspect the head of the RHS before the first `{` or `=>`.
          if (isPunct(toks[k], "{") || isPunct(toks[k], "=>")) break
        }
        void foundFix
      }
    },
  },

  {
    id: "prefer-bind-assign",
    category: "syntax",
    severity: "error",
    description: "Use `:=>` instead of repeating parameter names in `: {x : A} -> B := {x} => ...`.",
    check(ctx) {
      const { toks, items } = ctx
      for (const it of items) {
        if (it.tag !== "field" || !it.value || it.recordField) continue
        const sig = it.type ?? it.docType
        if (!sig || sig.tag !== "binder" || sig.fat) continue
        const firstTypeParam = sig.params[0]?.name
        if (!firstTypeParam || firstTypeParam === "_") continue
        // Skip `rec` declarations where the body was wrapped in `fix({name} => ...)`.
        let val: Expr = it.value
        if (val.tag === "app" && val.f.tag === "var" && val.f.name === "fix" && val.x.tag === "binder" && val.x.fat) {
          val = val.x.body
        }
        if (val.tag !== "binder" || !val.fat) continue
        const firstValParam = val.params[0]?.name
        if (!firstValParam || firstValParam !== firstTypeParam) continue
        // Check source tokens of this item: skip `data` declarations and items already using `:=>`.
        const sp = spanOf(it)
        if (!sp) continue
        const idx = firstTokInSpan(toks, sp)
        if (idx < 0) continue
        if (isId(toks[idx], "data") || isId(toks[idx], "enum")) continue
        let usedBindAssign = false
        let assignTok: Tok | undefined
        let depth = 0
        for (let k = idx; k < toks.length; k++) {
          const ts = spanOf(toks[k])
          if (!ts || !spanWithin(ts, sp)) break
          const tk = toks[k]
          if (tk.t === "punct" && OPEN_PUNCT.has(tk.v)) depth++
          else if (tk.t === "punct" && CLOSE_PUNCT.has(tk.v)) depth--
          else if (depth === 0 && isPunct(tk, ":=>")) { usedBindAssign = true; break }
          else if (depth === 0 && isPunct(tk, ":=")) { assignTok = tk; break }
        }
        if (usedBindAssign || !assignTok) continue
        const asp = spanOf(assignTok)!
        ctx.report({
          line: asp.line,
          col: asp.col,
          message: `use ':=>' on '${it.name}' instead of repeating parameter '${firstTypeParam}'`,
        })
      }
    },
  },

  {
    id: "prefer-pair-proj",
    category: "syntax",
    severity: "error",
    description: "Use `.fst` / `.snd` instead of calling `pair_fst(x)` / `pair_snd(x)`.",
    check(ctx) {
      const { toks } = ctx
      for (let i = 0; i + 2 < toks.length; i++) {
        const t = toks[i]
        if (t.t !== "id" || (t.v !== "pair_fst" && t.v !== "pair_snd")) continue
        if (!isPunct(toks[i + 1], "call(")) continue
        const close = matchClose(toks, i + 1)
        if (close < 0) continue
        if (callArgCount(toks, i + 1, close) !== 1) continue
        const s = spanOf(t)!
        const field = t.v === "pair_fst" ? ".fst" : ".snd"
        ctx.report({
          line: s.line,
          col: s.col,
          message: `use 'x${field}' instead of '${t.v}(x)'`,
        })
      }
    },
  },

  {
    id: "consistent-if-braces",
    category: "syntax",
    severity: "error",
    description: "Use braced `if (c) { a } else { b }` instead of `if c then a else b`.",
    check(ctx) {
      for (const t of ctx.toks) {
        if (!isKw(t, "then")) continue
        const s = spanOf(t)!
        ctx.report({
          line: s.line,
          col: s.col,
          message: "use braced 'if (c) { a } else { b }' instead of 'then ... else'",
        })
      }
    },
  },

  {
    id: "no-redundant-if-bool",
    category: "syntax",
    severity: "error",
    fixable: true,
    description: "Avoid `if (c) { true } else { false }` and `if (c) { false } else { true }`.",
    check(ctx) {
      const { toks, items } = ctx
      for (const it of items) {
        walkAst(it, n => {
          if (n.tag !== "if") return
          const tb = n.thenBody
          const eb = n.elseBody
          const isIdentity = tb.tag === "var" && tb.name === "true" && eb.tag === "var" && eb.name === "false"
          const isNegate = tb.tag === "var" && tb.name === "false" && eb.tag === "var" && eb.name === "true"
          if (!isIdentity && !isNegate) return
          const sp = spanOf(n)
          if (!sp) return
          // Exclude desugared `a != b` / `a && b` / `a || b`: source must start with keyword `if`.
          const k = firstTokInSpan(toks, sp)
          if (k < 0 || !isKw(toks[k], "if")) return
          const csp = spanOf(n.cond)
          let fix
          if (csp) {
            const condText = ctx.src.slice(ctx.offsetOf(csp.line, csp.col), ctx.offsetOf(csp.endLine, csp.endCol))
            const start = ctx.offsetOf(sp.line, sp.col)
            const end = ctx.offsetOf(sp.endLine, sp.endCol)
            const replacement = isIdentity ? condText : `not(${condText})`
            fix = { start, end, replacement }
          }
          ctx.report({
            line: sp.line,
            col: sp.col,
            message: isIdentity
              ? "redundant 'if (c) { true } else { false }' — write 'c'"
              : "redundant 'if (c) { false } else { true }' — write 'not(c)' or '!='",
            fix,
          })
        })
      }
    },
  },
]
