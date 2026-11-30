import { spanOf } from "../../core/ir.js"
import type { Expr } from "../../parse.js"
import type { LintRule } from "../types.js"
import { collectVars, isTopLet, walkAst } from "../util.js"

const SUGAR_BUILTINS = new Set(["cond", "pair", "true", "false", "tree_eq"])
const SPECIAL_TOP_LETS = new Set(["eff_bind", "elab_settings"])

/// Unwrap nested curried applications `f(a1)(a2)...(an)` into `{ head, args }`.
function unwrapApp(e: Expr): { head: Expr; args: Expr[] } {
  const args: Expr[] = []
  let cur = e
  while (cur.tag === "app") {
    args.push(cur.x)
    cur = cur.f
  }
  args.reverse()
  return { head: cur, args }
}

/// Unwrap consecutive fat lambdas into `{ params, body }`.
function unwrapFatBinder(e: Expr): { params: string[]; body: Expr } {
  const params: string[] = []
  let cur = e
  while (cur.tag === "binder" && cur.fat) {
    for (const p of cur.params) params.push(p.name ?? "_")
    cur = cur.body
  }
  return { params, body: cur }
}

export const safetyRules: LintRule[] = [
  {
    id: "no-unused-binding",
    category: "safety",
    severity: "error",
    description: "Remove unused top-level `let`s, block `let`s, `rec` self-binders, or prefix unused params with `_`.",
    check(ctx) {
      const { items } = ctx

      // 1. Unused top-level `let` declarations
      for (let i = 0; i < items.length; i++) {
        const it = items[i]
        if (!isTopLet(it) || it.tag !== "field") continue
        if (!it.name || it.name.startsWith("_") || SPECIAL_TOP_LETS.has(it.name)) continue
        const usedLater = new Set<string>()
        for (let j = i + 1; j < items.length; j++) collectVars(items[j], usedLater)
        if (!usedLater.has(it.name)) {
          const sp = spanOf(it)
          if (sp) {
            ctx.report({
              line: sp.line,
              col: sp.col,
              message: `unused top-level 'let ${it.name}'`,
            })
          }
        }
      }

      // 2. Unused `rec` self-binder, unused block `let`, and unused non-type lambda params
      for (const it of items) {
        if (it.tag === "field" && it.recordField?.generated) continue
        // Names mentioned in the item's type signature are type parameters (legitimately unused in the body).
        const typeVars = new Set<string>()
        if (it.tag === "field") {
          if (it.type) collectVars(it.type, typeVars)
          if (it.docType) collectVars(it.docType, typeVars)
          // Also collect thin-binder param names from the item's type signature.
          const collectBinderNames = (e: Expr | null | undefined) => {
            if (!e) return
            walkAst(e, n => {
              if (n.tag === "binder" && !n.fat) {
                for (const p of n.params) if (p.name) typeVars.add(p.name)
              }
            })
          }
          collectBinderNames(it.type)
          collectBinderNames(it.docType)
        }

        // Track block-`let` binders (`App(Binder(fat, [x], rest), val)`) so we give clearer messages.
        const letBinders = new Set<Expr>()
        const fixBinders = new Set<Expr>()
        walkAst(it, n => {
          if (n.tag === "app" && n.f.tag === "binder" && n.f.fat && n.f.params.length === 1) {
            letBinders.add(n.f)
          }
          if (n.tag === "app" && n.f.tag === "var" && n.f.name === "fix" && n.x.tag === "binder" && n.x.fat) {
            fixBinders.add(n.x)
          }
        })

        walkAst(it, n => {
          if (n.tag !== "binder" || !n.fat) return
          const bodyVars = collectVars(n.body)
          for (let pi = 0; pi < n.params.length; pi++) {
            const p = n.params[pi]
            const name = p.name
            if (!name || name.startsWith("_")) continue
            if (name === "eff_bind" || name === "elab_settings") continue
            if (bodyVars.has(name)) continue
            const isFixSelf = fixBinders.has(n) && pi === 0
            // Skip dependent/polymorphic type params (referenced in type or uppercase type-var like `A`, `X`, `R`).
            if (!letBinders.has(n) && !isFixSelf && (typeVars.has(name) || /^[A-Z]/.test(name))) continue
            const sp = spanOf(n) ?? spanOf(it)
            if (!sp) continue
            if (isFixSelf) {
              ctx.report({
                line: sp.line,
                col: sp.col,
                message: `recursive binding '${name}' never references itself — remove 'rec' / 'fix'`,
              })
            } else if (letBinders.has(n)) {
              ctx.report({
                line: sp.line,
                col: sp.col,
                message: `unused local binding '${name}' (prefix with '_' if intentional)`,
              })
            } else {
              ctx.report({
                line: sp.line,
                col: sp.col,
                message: `unused parameter '${name}' (prefix with '_' to silence)`,
              })
            }
          }
        })
      }
    },
  },

  {
    id: "no-shadow-sugar-builtin",
    category: "safety",
    severity: "error",
    description: "Never shadow sugar-desugaring builtins (`cond`, `pair`, `true`, `false`, `tree_eq`) as parameters or locals.",
    check(ctx) {
      for (const it of ctx.items) {
        if (it.tag === "field" && it.recordField?.generated) continue
        walkAst(it, n => {
          if (n.tag !== "binder" || !n.fat) return
          for (const p of n.params) {
            if (!p.name || !SUGAR_BUILTINS.has(p.name)) continue
            const sp = spanOf(n) ?? spanOf(it)
            if (!sp) continue
            ctx.report({
              line: sp.line,
              col: sp.col,
              message: `parameter/local '${p.name}' shadows sugar builtin '${p.name}'`,
            })
          }
        })
      }
    },
  },

  {
    id: "no-rec-eta-hoist",
    category: "safety",
    severity: "error",
    description: "Avoid `{x} => f(a, b, x)` inside a multi-arg `rec f` (eta-contraction can loop eagerly); use partial-fixpoint grouping.",
    check(ctx) {
      for (const it of ctx.items) {
        if (it.tag !== "field" || !it.value) continue
        if (it.value.tag !== "app" || it.value.f.tag !== "var" || it.value.f.name !== "fix") continue
        if (it.value.x.tag !== "binder" || !it.value.x.fat) continue
        const selfName = it.value.x.params[0]?.name
        if (!selfName) continue
        const { params, body } = unwrapFatBinder(it.value.x.body)
        if (params.length < 2) continue

        // Look for `{y} => selfName(p0, ..., y)` where `y` is the final argument and doesn't appear in earlier args.
        walkAst(body, n => {
          if (n.tag !== "binder" || !n.fat || n.params.length !== 1) return
          const y = n.params[0]?.name
          if (!y || y === "_") return
          const { head, args } = unwrapApp(n.body)
          if (head.tag !== "var" || head.name !== selfName) return
          if (args.length < 2) return
          // Only a hazard when the first argument is the SAME invariant parameter `params[0]` (causes self-reentry).
          if (args[0].tag !== "var" || args[0].name !== params[0]) return
          const last = args[args.length - 1]
          if (last.tag !== "var" || last.name !== y) return
          const earlierVars = new Set<string>()
          for (let i = 0; i < args.length - 1; i++) collectVars(args[i], earlierVars)
          if (earlierVars.has(y)) return
          const sp = spanOf(n) ?? spanOf(it)
          if (!sp) return
          ctx.report({
            line: sp.line,
            col: sp.col,
            message: `'{${y}} => ${selfName}(..., ${y})' inside multi-arg 'rec ${selfName}' eta-contracts to an eager partial call and may loop — use partial-fixpoint grouping`,
          })
        })
      }
    },
  },
]
