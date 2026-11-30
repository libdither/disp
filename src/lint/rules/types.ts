import { spanOf, type Span } from "../../core/ir.js"
import type { Expr, Tok } from "../../parse.js"
import type { LintRule } from "../types.js"
import { CLOSE_PUNCT, firstTokInSpan, hasGuardHead, isId, isPunct, isTopLet, OPEN_PUNCT, spanBefore, spanWithin } from "../util.js"

/// True when `e` is a guard-checked optimization rebind record `{ new := ...; proof := ... }`.
function isProofRebindRecord(e: Expr | null): boolean {
  if (!e || e.tag !== "recValue") return false
  const names = new Set(e.fields.map(f => f.name))
  return names.has("new") && names.has("proof")
}

/// Name written immediately before `::`.
function nameBefore(toks: Tok[], k: number): string {
  const t = toks[k - 1]
  if (t?.t !== "id") return "(key)"
  const owner = toks[k - 3]
  return isPunct(toks[k - 2], ".") && owner?.t === "id" ? `${owner.v}.${t.v}` : t.v
}

export const typeRules: LintRule[] = [
  {
    id: "no-doc-annotation-in-checked",
    category: "types",
    severity: "error",
    description: "Checked modules must use verified `:` annotations instead of unchecked `::` doc annotations.",
    check(ctx) {
      if (ctx.load !== "checked") return
      const { toks, items } = ctx
      const groups = new Map<Span, string>()
      for (const it of items) {
        const s = spanOf(it)
        if (s && !groups.has(s) && "name" in it) groups.set(s, it.name)
      }
      const spans = [...groups.keys()]
      const reportedRecord = new Set<Span>()

      for (let k = 0; k < toks.length; k++) {
        if (!isPunct(toks[k], "::")) continue
        const at = spanOf(toks[k])!
        const itemSpan = spans.find(s => spanWithin(at, s))
        let start = 0
        if (itemSpan) while (start < k && spanBefore(spanOf(toks[start])!, itemSpan)) start++
        while (start < k && toks[start].t === "nl") start++
        if (itemSpan && (isId(toks[start], "record") || isId(toks[start], "enum"))) {
          if (!reportedRecord.has(itemSpan)) {
            reportedRecord.add(itemSpan)
            const kind = isId(toks[start], "enum") ? "enum" : "record"
            ctx.report({
              line: at.line,
              col: at.col,
              message: `doc annotation '::' on ${kind} '${groups.get(itemSpan)}' in checked module — use ':'`,
            })
          }
          continue
        }
        let depth = 0
        for (let j = start; j < k; j++) {
          const t = toks[j]
          if (t.t === "punct" && OPEN_PUNCT.has(t.v)) depth++
          else if (t.t === "punct" && CLOSE_PUNCT.has(t.v)) depth--
        }
        const name = nameBefore(toks, k)
        ctx.report({
          line: at.line,
          col: at.col,
          message: depth > 0
            ? `doc annotation '::' on nested field '${name}' in checked module`
            : `doc annotation '::' on '${name}' in checked module — use ':'`,
        })
      }
    },
  },

  {
    id: "require-export-annotation",
    category: "types",
    severity: "error",
    description: "Every exported definition in a checked module should carry a type annotation.",
    check(ctx) {
      if (ctx.load !== "checked") return
      if (ctx.file.endsWith(".test.disp")) return
      for (const it of ctx.items) {
        if (it.tag !== "field" || isTopLet(it) || it.recordField) continue
        if (it.name === "elab_settings") continue
        if (it.type || it.docType) continue
        // Guarded `.opt.disp` proof-carrying rebinds inherit the base declaration's checked type.
        if (hasGuardHead(it) || isProofRebindRecord(it.value)) continue
        const sp = spanOf(it)
        if (!sp) continue
        // `data` and `enum` declarations generate type values (`ADT(...)`) with no explicit `:` slot.
        const tokIdx = firstTokInSpan(ctx.toks, sp)
        if (tokIdx >= 0 && (isId(ctx.toks[tokIdx], "data") || isId(ctx.toks[tokIdx], "enum"))) continue
        ctx.report({
          line: sp.line,
          col: sp.col,
          message: `exported definition '${it.name}' in checked module lacks a ':' type annotation`,
        })
      }
    },
  },

  {
    id: "opt-file-discipline",
    category: "types",
    severity: "error",
    description: "Every exported override in `*.opt.disp` must be a proof-carrying `{ new; proof }` rebind or `guard(...)`-headed.",
    check(ctx) {
      if (!ctx.file.endsWith(".opt.disp")) return
      for (const it of ctx.items) {
        if (it.tag !== "field" || isTopLet(it) || it.recordField) continue
        if (hasGuardHead(it) || isProofRebindRecord(it.value)) continue
        const sp = spanOf(it)
        if (!sp) continue
        ctx.report({
          line: sp.line,
          col: sp.col,
          message: `exported override '${it.name}' in '*.opt.disp' must supply '{ new := ...; proof := ... }' or 'guard(...)'`,
        })
      }
    },
  },
]
