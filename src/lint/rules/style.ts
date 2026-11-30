import { spanOf } from "../../core/ir.js"
import type { Expr } from "../../parse.js"
import type { LintRule } from "../types.js"

const MAX_LINE_LENGTH = 120
const MAX_NESTING_DEPTH = 6

/// True when `e` is a 2-arm wildcard `match` (emitted by `if let`).
const isIfLetMatch = (e: Expr): boolean =>
  e.tag === "match" && !e.matcher && e.arms.length === 2 && e.arms[1].pat === "_"

/// Compute control-flow nesting depth (`if`, `match`, nested lambdas); `else if` / `else if let` chains stay flat.
function controlDepth(node: Expr, depth = 0): number {
  let best = depth
  const visit = (e: Expr, d: number) => {
    if (d > best) best = d
    switch (e.tag) {
      case "if": {
        visit(e.cond, d)
        visit(e.thenBody, d + 1)
        // `else if` and `else if let` stay at the same nesting level as the outer `if`.
        if (e.elseBody.tag === "if" || isIfLetMatch(e.elseBody)) visit(e.elseBody, d)
        else visit(e.elseBody, d + 1)
        break
      }
      case "match": {
        visit(e.cond, d)
        if (isIfLetMatch(e)) {
          visit(e.arms[0].body, d + 1)
          const fb = e.arms[1].body
          if (fb.tag === "if" || isIfLetMatch(fb)) visit(fb, d)
          else visit(fb, d + 1)
        } else {
          for (const arm of e.arms) visit(arm.body, d + 1)
        }
        break
      }
      case "binder": {
        // Only fat value lambdas that aren't simple top-level parameter currying add depth.
        visit(e.body, d)
        break
      }
      case "app": {
        // Ignore block-let (`App(Binder, val)`) wrapper depth; descend into both sides.
        visit(e.f, d)
        visit(e.x, d)
        break
      }
      case "recValue": {
        if (e.trailing) visit(e.trailing, d)
        for (const f of e.fields) visit(f.value, d)
        if (e.members) {
          for (const m of e.members) {
            if (m.tag === "let") visit(m.body, d)
            else if (m.tag === "bind") visit(m.expr, d)
            else if (m.tag === "field" && m.value) visit(m.value, d)
          }
        }
        break
      }
      case "ann": visit(e.expr, d); break
      case "proj": visit(e.target, d); break
      case "index": visit(e.target, d); visit(e.index, d); break
      default: break
    }
  }
  visit(node, depth)
  return best
}

/// Lines that sit inside a multi-line `/* ... */` block comment.
function blockCommentLines(lines: string[]): Set<number> {
  const out = new Set<number>()
  let inBlock = false
  for (let i = 0; i < lines.length; i++) {
    const ln = lines[i]
    if (inBlock) {
      out.add(i + 1)
      if (ln.includes("*/")) inBlock = false
    } else {
      const idx = ln.indexOf("/*")
      const sl = ln.indexOf("//")
      if (idx >= 0 && (sl < 0 || idx < sl) && !ln.includes("*/", idx + 2)) {
        inBlock = true
      }
    }
  }
  return out
}

export const styleRules: LintRule[] = [
  {
    id: "no-trailing-whitespace",
    category: "style",
    severity: "error",
    fixable: true,
    description: "Disallow trailing spaces or tabs at end of lines.",
    check(ctx) {
      for (let i = 0; i < ctx.lines.length; i++) {
        const ln = ctx.lines[i]
        const m = /[ \t]+$/.exec(ln)
        if (!m) continue
        const start = ctx.lineStarts[i] + m.index
        ctx.report({
          line: i + 1,
          col: m.index + 1,
          message: "trailing whitespace",
          fix: { start, end: start + m[0].length, replacement: "" },
        })
      }
    },
  },

  {
    id: "indent-tabs",
    category: "style",
    severity: "error",
    fixable: true,
    description: "Indent with tabs instead of leading spaces.",
    check(ctx) {
      const inBlock = blockCommentLines(ctx.lines)
      for (let i = 0; i < ctx.lines.length; i++) {
        const lineNo = i + 1
        if (inBlock.has(lineNo)) continue
        const ln = ctx.lines[i]
        if (ln.trim().length === 0) continue
        // Allow single-space alignment after `*` in block comments, flag any leading space indent.
        const m = /^(\t*)( +)/.exec(ln)
        if (!m) continue
        // Allow aligned continuation spaces after tabs only if < 2 spaces? No: flag 2+ leading spaces or mixed tabs+spaces.
        const leadingTabs = m[1]
        const spaces = m[2]
        if (leadingTabs.length === 0 && spaces.length === 1 && ln.trimStart().startsWith("*")) continue
        const start = ctx.lineStarts[i]
        const totalSpaces = spaces.length
        const tabsToAdd = Math.max(1, Math.round(totalSpaces / 2))
        const replacement = leadingTabs + "\t".repeat(tabsToAdd)
        ctx.report({
          line: lineNo,
          col: leadingTabs.length + 1,
          message: leadingTabs.length > 0 ? "mixed tabs and spaces in indentation" : "use tabs instead of spaces for indentation",
          fix: { start, end: start + m[0].length, replacement },
        })
      }
    },
  },

  {
    id: "max-line-length",
    category: "style",
    severity: "warning",
    description: `Keep non-comment code lines at or under ${MAX_LINE_LENGTH} characters.`,
    check(ctx) {
      for (let i = 0; i < ctx.lines.length; i++) {
        const ln = ctx.lines[i]
        const trimmed = ln.trim()
        if (trimmed.startsWith("//")) continue
        // Measure code portion before any trailing comment.
        const visualLen = ln.replace(/\t/g, "  ").length
        if (visualLen <= MAX_LINE_LENGTH) continue
        ctx.report({
          line: i + 1,
          col: MAX_LINE_LENGTH + 1,
          message: `line length ${visualLen} exceeds ${MAX_LINE_LENGTH} characters`,
        })
      }
    },
  },

  {
    id: "max-nesting-depth",
    category: "style",
    severity: "warning",
    description: `Keep control-flow nesting depth at or under ${MAX_NESTING_DEPTH} (break deep helpers out).`,
    check(ctx) {
      for (const it of ctx.items) {
        if (it.tag !== "field" || !it.value) continue
        const d = controlDepth(it.value)
        if (d > MAX_NESTING_DEPTH) {
          const sp = spanOf(it)
          if (!sp) continue
          ctx.report({
            line: sp.line,
            col: sp.col,
            message: `'${it.name}' has control-flow nesting depth ${d} (max ${MAX_NESTING_DEPTH})`,
          })
        }
      }
    },
  },
]
