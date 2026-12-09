import { spanOf } from "../../core/ir.js"
import type { Expr, RecMember, Tok } from "../../parse.js"
import type { LintRule } from "../types.js"
import { firstTokInSpan, isId, isKw, isTopLet, walkAst } from "../util.js"

const PAIR_FIELDS = new Set(["fst", "snd"])
const V_PAIR_OPS = new Set(["v_fst", "v_snd", "v_child"])
const VAL_PAIR_METHODS = new Set(["left", "right", "child"])
const MAX_PARAMS = 5

/// True when `it` was expanded from a declaration starting with `keyword` (`record`, `data`, `enum`).
function isGeneratedBy(it: RecMember, toks: Tok[], keyword: string): boolean {
  const sp = spanOf(it)
  if (!sp) return false
  const idx = firstTokInSpan(toks, sp)
  return idx >= 0 && isId(toks[idx], keyword)
}

/// Count consecutive `.fst`/`.snd` projections at the root of `e`.
function pairChainDepth(e: Expr): { depth: number; root: Expr } {
  let cur: Expr = e
  let depth = 0
  while (cur.tag === "proj" && PAIR_FIELDS.has(cur.field)) {
    depth++
    cur = cur.target
  }
  return { depth, root: cur }
}

/// True when `f` is a `Val` pair/child projector (`v_fst`/`v_snd`/`v_child` or `Val.left`/`Val.right`/`Val.child`).
function isValPairOp(f: Expr): boolean {
  if (f.tag === "var" && V_PAIR_OPS.has(f.name)) return true
  if (f.tag === "proj" && f.target.tag === "var" && f.target.name === "Val" && VAL_PAIR_METHODS.has(f.field)) return true
  return false
}

/// Count consecutive `v_fst`/`v_snd`/`v_child` or `Val.left`/`Val.right`/`Val.child` calls at the root of `e`.
function vPairChainDepth(e: Expr): number {
  let cur: Expr = e
  let depth = 0
  while (cur.tag === "app" && isValPairOp(cur.f)) {
    depth++
    cur = cur.x
  }
  return depth
}

/// True when an AST `if` node came from an actual source `if` keyword (not desugared `&&`/`||`/`!=`).
function isSourceIf(node: Extract<Expr, { tag: "if" }>, toks: Tok[]): boolean {
  const sp = spanOf(node)
  if (!sp) return false
  const k = firstTokInSpan(toks, sp)
  return k >= 0 && isKw(toks[k], "if")
}

/// Match `x.fst == "Tag"` or `is_fork(x) && x.fst == "Tag"`.
function extractTagCheck(cond: Expr): { name: string; tag: string } | null {
  if (
    cond.tag === "app" && cond.f.tag === "app"
    && cond.f.f.tag === "var" && cond.f.f.name === "@sugar:tree_eq"
    && cond.f.x.tag === "proj" && cond.f.x.field === "fst"
    && cond.f.x.target.tag === "var"
    && cond.x.tag === "str"
  ) {
    return { name: cond.f.x.target.name, tag: cond.x.value }
  }
  if (
    cond.tag === "if"
    && cond.elseBody.tag === "var" && cond.elseBody.name === "false"
    && cond.cond.tag === "app" && cond.cond.f.tag === "var" && cond.cond.f.name === "is_fork"
    && cond.cond.x.tag === "var"
  ) {
    const inner = extractTagCheck(cond.thenBody)
    if (inner && inner.name === cond.cond.x.name) return inner
  }
  return null
}

/// Count leading positional value parameters on a definition (peeling `fix({self, ...} => ...)`).
function countValueParams(value: Expr): number {
  let cur: Expr = value
  let n = 0
  let skippedFixSelf = false
  if (cur.tag === "app" && cur.f.tag === "var" && cur.f.name === "fix" && cur.x.tag === "binder" && cur.x.fat) {
    cur = cur.x
    skippedFixSelf = true
  }
  let first = true
  while (cur.tag === "binder" && cur.fat) {
    const start = first && skippedFixSelf ? 1 : 0
    for (let i = start; i < cur.params.length; i++) {
      const nm = cur.params[i].name
      if (nm && /^[A-Z]/.test(nm)) continue
      n++
    }
    first = false
    cur = cur.body
  }
  return n
}

/// Depth of nested continuation lambdas (`{E1, fl1, nx1, a} => ...`) inside a single chain.
function maxCpsDepth(e: Expr): number {
  let best = 0
  const go = (node: Expr, depth: number) => {
    if (node.tag === "binder" && node.fat && node.params.length === 4) {
      const next = depth + 1
      if (next > best) best = next
      go(node.body, next)
      return
    }
    if (node.tag === "app") { go(node.f, depth); go(node.x, depth) }
    else if (node.tag === "if") { go(node.cond, depth); go(node.thenBody, depth); go(node.elseBody, depth) }
    else if (node.tag === "match") { go(node.cond, depth); for (const a of node.arms) go(a.body, depth) }
    else if (node.tag === "binder") { go(node.body, depth) }
    else if (node.tag === "recValue") {
      if (node.trailing) go(node.trailing, depth)
      for (const f of node.fields) go(f.value, depth)
    }
  }
  go(e, 0)
  return best
}

const TYPE_PREFIX_TARGETS: Readonly<Record<string, string>> = {
  wt: "WTFunc / WTModule",
  w: "WInstr / WFunc / WModule",
  ws: "WState",
  wasm: "Wasm",
  u64: "U64",
  bits: "Bits",
  score: "Score",
  loss: "Loss",
  chk: "Chk",
  hook: "Hook",
  pat: "Pat",
  cc: "CoverCert",
  finite: "FiniteDesc",
  derive: "Derive",
  opt: "Option",
  nat: "Nat",
  list: "List",
  v: "Val",
  m: "Machine",
  ev: "Eval",
  equiv: "Equiv",
  path: "Path",
}

/// Skip generic/builtin type names for dynamic same-file prefix matching (e.g. `eq_t`, `pi_t`, `step_*`).
const SKIP_DYNAMIC_TYPE_PREFIXES = new Set([
  "type", "tree", "bool", "pair", "pi", "sigma", "eq", "the", "data",
  "refine", "fn", "quot", "forall", "univ", "abs", "unit", "step", "poll",
  "emit", "round", "kit", "meta", "elem", "item", "items",
])

/// True when a field's type annotation is a proof/law (`Eq(...)`, `Path(...)`, `a <-> b`, `Valid*`, `Sound*`, `Below`).
function isTheoremBinding(it: Extract<RecMember, { tag: "field" }>): boolean {
  let t: Expr | null | undefined = it.type
  while (t) {
    if (t.tag === "binder" && !t.fat) { t = t.body; continue }
    if (
      t.tag === "app"
      && t.f.tag === "var"
      && (t.f.name === "Implicit" || t.f.name === "@sugar:Implicit" || t.f.name === "Forall")
      && t.x.tag === "binder" && t.x.fat
    ) {
      t = t.x.body
      continue
    }
    break
  }
  if (!t) return false
  if (t.tag === "path") return true
  let head: Expr = t
  while (head.tag === "app") head = head.f
  if (head.tag !== "var") return false
  return head.name === "Eq"
    || head.name === "Path"
    || head.name === "Below"
    || head.name.startsWith("Valid")
    || head.name.startsWith("Sound")
}

/// Collect PascalCase type / `impl` names declared in the file, keyed by lowercase prefix.
function collectDeclaredTypes(items: RecMember[]): Map<string, string> {
  const out = new Map<string, string>()
  const add = (name: string) => {
    if (!/^[A-Z][A-Za-z0-9]*$/.test(name) || name.length < 3) return
    const key = name.toLowerCase()
    if (!SKIP_DYNAMIC_TYPE_PREFIXES.has(key)) out.set(key, name)
  }
  for (const it of items) {
    if (it.tag !== "field") continue
    if (it.recordField?.type) add(it.recordField.type)
    if (it.name.includes(".")) add(it.name.split(".")[0])
    else if (it.type?.tag === "var" && it.type.name === "Type") add(it.name)
  }
  return out
}

const SPECIAL_SINGLE_USE_NAMES = new Set(["eff_bind", "elab_settings"])

/// Count free occurrences of `name` inside `node`, stopping where a nested binder shadows `name`.
function countFreeVar(node: unknown, name: string): number {
  let count = 0
  const go = (cur: unknown) => {
    if (!cur || typeof cur !== "object") return
    if (Array.isArray(cur)) {
      for (const item of cur) go(item)
      return
    }
    const obj = cur as Record<string, unknown>
    const tag = obj.tag
    if (tag === "var") {
      if (obj.name === name) count++
      return
    }
    if (tag === "binder") {
      const b = obj as unknown as Extract<Expr, { tag: "binder" }>
      let shadowed = false
      for (const p of b.params) {
        if (p.type) go(p.type)
        if (p.name === name) shadowed = true
      }
      if (!shadowed) go(b.body)
      return
    }
    for (const val of Object.values(obj)) {
      if (val && typeof val === "object") go(val)
    }
  }
  go(node)
  return count
}

/// True when `e` is a non-recursive fat lambda (`{...} => ...`).
const isFatLambda = (e: Expr | null | undefined): boolean =>
  e !== null && e !== undefined && e.tag === "binder" && Boolean(e.fat)

export const clarityRules: LintRule[] = [
  {
    id: "no-deep-pair-chain",
    category: "clarity",
    severity: "error",
    description: "Avoid chained `.fst`/`.snd` (e.g. `.snd.fst`, `.snd.snd`) or nested `v_fst`/`v_snd`/`v_child` — use `let (a, b) := ...`, `match`, `unpack_v*`, or `record`.",
    check(ctx) {
      for (const it of ctx.items) {
        if (isGeneratedBy(it, ctx.toks, "record") || isGeneratedBy(it, ctx.toks, "data") || isGeneratedBy(it, ctx.toks, "enum")) continue
        // `unpack_v*` definitions themselves implement tuple unpacking.
        if (it.tag === "field" && /^unpack_v\d+$/.test(it.name)) continue
        const seen = new Set<Expr>()
        walkAst(it, n => {
          if (seen.has(n as Expr)) return
          if (n.tag === "proj" && PAIR_FIELDS.has(n.field)) {
            const { depth, root } = pairChainDepth(n)
            if (depth >= 2) {
              let cur: Expr = n
              while (cur.tag === "proj" && PAIR_FIELDS.has(cur.field)) { seen.add(cur); cur = cur.target }
              const sp = spanOf(n)
              if (!sp) return
              // Ignore parser-synthesized tuple destructuring (`__tup_N.snd.fst`).
              if (root.tag === "var" && root.name.startsWith("__tup_")) return
              ctx.report({
                line: sp.line,
                col: sp.col,
                message: `deep '.fst'/'.snd' projection chain (depth ${depth}) — use 'let (a, b) := ...', 'match', or a 'record'`,
              })
            }
          } else if (n.tag === "app" && isValPairOp(n.f)) {
            const depth = vPairChainDepth(n)
            if (depth >= 2) {
              let cur: Expr = n
              while (cur.tag === "app" && isValPairOp(cur.f)) { seen.add(cur); cur = cur.x }
              const sp = spanOf(n)
              if (!sp) return
              ctx.report({
                line: sp.line,
                col: sp.col,
                message: `deep 'Val.left'/'Val.right'/'Val.child' chain (depth ${depth}) — use 'let (...) := unpack_vN(...)'`,
              })
            }
          }
        })
      }
    },
  },

  {
    id: "prefer-bind-block",
    category: "clarity",
    severity: "warning",
    description: "In modules with `eff_bind`, flatten 3+ nested 4-arg continuation lambdas into `<-` blocks.",
    check(ctx) {
      const hasEffBind = ctx.items.some(
        it => it.tag === "field" && it.name === "eff_bind",
      )
      if (!hasEffBind) return
      for (const it of ctx.items) {
        if (it.tag !== "field" || !it.value) continue
        if (/^chk_/.test(it.name)) continue
        const depth = maxCpsDepth(it.value)
        if (depth >= 3) {
          const sp = spanOf(it)
          if (!sp) continue
          ctx.report({
            line: sp.line,
            col: sp.col,
            message: `'${it.name}' nests ${depth} continuation lambdas — prefer '<-' ('eff_bind') block syntax`,
          })
        }
      }
    },
  },

  {
    id: "prefer-if-let",
    category: "clarity",
    severity: "warning",
    description: "Consider `if let Tag(x) = v` instead of `if (v.fst == \"Tag\")` or `if (is_fork(v) && v.fst == \"Tag\")`.",
    check(ctx) {
      for (const it of ctx.items) {
        if (isGeneratedBy(it, ctx.toks, "data") || isGeneratedBy(it, ctx.toks, "enum")) continue
        const seen = new Set<Expr>()
        walkAst(it, n => {
          if (n.tag !== "if" || seen.has(n) || !isSourceIf(n, ctx.toks)) return
          // Walk an entire `if / else if` chain once so multi-arm chains belong to `prefer-match`.
          const chain: { node: Extract<Expr, { tag: "if" }>; check: { name: string; tag: string } | null }[] = []
          let cur: Expr = n
          while (cur.tag === "if" && isSourceIf(cur, ctx.toks)) {
            seen.add(cur)
            chain.push({ node: cur, check: extractTagCheck(cur.cond) })
            cur = cur.elseBody
          }
          const counts = new Map<string, number>()
          for (const entry of chain) {
            if (entry.check) counts.set(entry.check.name, (counts.get(entry.check.name) ?? 0) + 1)
          }
          for (const entry of chain) {
            if (!entry.check || (counts.get(entry.check.name) ?? 0) !== 1) continue
            const sp = spanOf(entry.node)
            if (!sp) continue
            ctx.report({
              line: sp.line,
              col: sp.col,
              message: `manual tag test on '${entry.check.name}' for "${entry.check.tag}" — consider 'if let ${entry.check.tag}(...) = ${entry.check.name}'`,
            })
          }
        })
      }
    },
  },

  {
    id: "prefer-match",
    category: "clarity",
    severity: "warning",
    description: "Use `match x { A(...) => ...; B(...) => ... }` instead of chained `if (x.fst == \"A\") ... else if (x.fst == \"B\")`.",
    check(ctx) {
      for (const it of ctx.items) {
        if (isGeneratedBy(it, ctx.toks, "data") || isGeneratedBy(it, ctx.toks, "enum")) continue
        const seen = new Set<Expr>()
        walkAst(it, n => {
          if (n.tag !== "if" || seen.has(n) || !isSourceIf(n, ctx.toks)) return
          const chain: { node: Extract<Expr, { tag: "if" }>; check: { name: string; tag: string } | null }[] = []
          let cur: Expr = n
          while (cur.tag === "if" && isSourceIf(cur, ctx.toks)) {
            seen.add(cur)
            chain.push({ node: cur, check: extractTagCheck(cur.cond) })
            cur = cur.elseBody
          }
          const byName = new Map<string, { node: Extract<Expr, { tag: "if" }>; tags: string[] }>()
          for (const entry of chain) {
            if (!entry.check) continue
            const rec = byName.get(entry.check.name)
            if (rec) rec.tags.push(entry.check.tag)
            else byName.set(entry.check.name, { node: entry.node, tags: [entry.check.tag] })
          }
          for (const [name, info] of byName) {
            if (info.tags.length < 2) continue
            const sp = spanOf(info.node)
            if (!sp) continue
            ctx.report({
              line: sp.line,
              col: sp.col,
              message: `chained tag dispatch on '${name}' (${info.tags.map(t => `"${t}"`).join(", ")}) — use 'match ${name} { ... }'`,
            })
          }
        })
      }
    },
  },

  {
    id: "no-raw-tag-pair",
    category: "clarity",
    severity: "warning",
    description: "Declare an `enum` or `data` variant instead of hand-assembling `pair(\"Tag\", ...)`.",
    check(ctx) {
      if (ctx.file.endsWith(".test.disp") || ctx.file.endsWith("/enum.disp")) return
      for (const it of ctx.items) {
        if (isGeneratedBy(it, ctx.toks, "data")) continue
        walkAst(it, n => {
          if (
            n.tag === "app" && n.f.tag === "app"
            && n.f.f.tag === "var" && n.f.f.name === "pair"
            && n.f.x.tag === "str" && /^[A-Z][A-Za-z0-9_]*$/.test(n.f.x.value)
          ) {
            const sp = spanOf(n)
            if (!sp) return
            ctx.report({
              line: sp.line,
              col: sp.col,
              message: `raw tagged pair 'pair("${n.f.x.value}", ...)' — consider declaring an 'enum' or 'data' variant`,
            })
          }
        })
      }
    },
  },

  {
    id: "max-params",
    category: "clarity",
    severity: "warning",
    description: `Keep functions to at most ${MAX_PARAMS} positional parameters — group related arguments into a \`record\`.`,
    check(ctx) {
      if (ctx.file.endsWith(".test.disp")) return
      for (const it of ctx.items) {
        if (it.tag !== "field" || !it.value) continue
        if (isGeneratedBy(it, ctx.toks, "record") || isGeneratedBy(it, ctx.toks, "data") || isGeneratedBy(it, ctx.toks, "enum")) continue
        const n = countValueParams(it.value)
        if (n > MAX_PARAMS) {
          const sp = spanOf(it)
          if (!sp) continue
          ctx.report({
            line: sp.line,
            col: sp.col,
            message: `'${it.name}' takes ${n} positional parameters (max ${MAX_PARAMS}) — consider grouping into a 'record'`,
          })
        }
      }
    },
  },

  {
    id: "prefer-match-found",
    category: "clarity",
    severity: "warning",
    description: "Use `if let Found(v) = r` (or an Option combinator) instead of `if (is_found(r)) { ... } else { nothing }`.",
    check(ctx) {
      for (const it of ctx.items) {
        walkAst(it, n => {
          if (n.tag !== "if") return
          if (n.cond.tag !== "app" || n.cond.f.tag !== "var" || n.cond.x.tag !== "var") return
          const pred = n.cond.f.name
          const target = n.cond.x.name
          const isFoundNothing = pred === "is_found" && n.elseBody.tag === "var" && n.elseBody.name === "nothing"
          const isSomeNone = pred === "is_some" && n.elseBody.tag === "var" && n.elseBody.name === "None"
          if (!isFoundNothing && !isSomeNone) return
          const sp = spanOf(n)
          if (!sp) return
          const ctor = isFoundNothing ? "Found" : "Some"
          ctx.report({
            line: sp.line,
            col: sp.col,
            message: `manual '${pred}(${target})' check with empty fallback — consider 'if let ${ctor}(v) = ${target}'`,
          })
        })
      }
    },
  },

  {
    id: "prefer-impl-namespace",
    category: "clarity",
    severity: "error",
    description: "Group type-prefixed top-level functions (e.g. `wt_*`, `w_*`, `u64_*`, `chk_*`, `score_*`) into `impl Type { ... }`.",
    check(ctx) {
      if (
        ctx.file.endsWith(".test.disp")
        || ctx.file.startsWith("bench/")
        || ctx.file.startsWith("examples/")
        || ctx.file.startsWith("lib/tests/")
        || ctx.file.endsWith("/std_prelude.disp")
      ) return
      const localTypes = collectDeclaredTypes(ctx.items)
      for (const it of ctx.items) {
        if (it.tag !== "field" || isTopLet(it)) continue
        if (it.recordField || it.name.includes(".")) continue
        if (it.name === "list_const" || it.name === "equiv_guard" || it.name === "path_guard" || it.name.endsWith("_t") || it.name.endsWith("_chk_id")) continue
        if (isGeneratedBy(it, ctx.toks, "record") || isGeneratedBy(it, ctx.toks, "data") || isGeneratedBy(it, ctx.toks, "enum")) continue
        if (isTheoremBinding(it)) continue
        const m = /^([a-z][a-z0-9]*)_([a-z0-9_]+)$/.exec(it.name)
        if (!m) continue
        const [, prefix, rest] = m
        const target = TYPE_PREFIX_TARGETS[prefix] ?? localTypes.get(prefix)
        if (!target) continue
        const sp = spanOf(it)
        if (!sp) continue
        ctx.report({
          line: sp.line,
          col: sp.col,
          message: `type-prefixed top-level '${it.name}' — move into 'impl ${target} { ${rest} ... }'`,
        })
      }
    },
  },

  {
    id: "inline-single-use-lambda",
    category: "clarity",
    severity: "warning",
    description: "Suggest inlining private/local non-recursive functions that are only referenced once as a local lambda.",
    check(ctx) {
      const { items } = ctx
      // 1. Top-level private `let f := {...} => ...` referenced once in later items
      for (let i = 0; i < items.length; i++) {
        const it = items[i]
        if (!isTopLet(it) || it.tag !== "field" || !isFatLambda(it.value)) continue
        if (it.isMutual) continue
        if (!it.name || it.name.startsWith("_") || SPECIAL_SINGLE_USE_NAMES.has(it.name)) continue
        if (isTheoremBinding(it)) continue
        let uses = 0
        for (let j = i + 1; j < items.length; j++) uses += countFreeVar(items[j], it.name)
        if (uses !== 1) continue
        const sp = spanOf(it)
        if (!sp) continue
        ctx.report({
          line: sp.line,
          col: sp.col,
          message: `private function 'let ${it.name}' is only used once — consider inlining it as a local lambda`,
        })
      }

      // 2. Block-local `let f := {...} => ...` referenced once in its body
      for (const it of items) {
        if (it.tag === "field" && it.recordField?.generated) continue
        walkAst(it, n => {
          if (n.tag !== "app" || n.f.tag !== "binder" || !n.f.fat || n.f.params.length !== 1) return
          const name = n.f.params[0].name
          if (!name || name.startsWith("_") || SPECIAL_SINGLE_USE_NAMES.has(name)) return
          if (!isFatLambda(n.x)) return
          if (countFreeVar(n.f.body, name) !== 1) return
          const sp = spanOf(n.f) ?? spanOf(n) ?? spanOf(it)
          if (!sp) return
          ctx.report({
            line: sp.line,
            col: sp.col,
            message: `local function '${name}' is only used once — consider inlining it as a lambda`,
          })
        })
      }
    },
  },

  {
    id: "no-trivial-alias",
    category: "clarity",
    severity: "error",
    description: "Avoid unannotated single-identifier rebindings (`Foo := bar`) — define under the canonical name directly.",
    check(ctx) {
      if (ctx.file.endsWith(".test.disp") || ctx.file.endsWith(".opt.disp") || ctx.file.startsWith("bench/") || ctx.file.startsWith("examples/")) return
      for (const it of ctx.items) {
        if (it.tag !== "field" || !it.value) continue
        if (it.type != null || it.docType != null) continue
        if (it.recordField?.generated || isGeneratedBy(it, ctx.toks, "record") || isGeneratedBy(it, ctx.toks, "data") || isGeneratedBy(it, ctx.toks, "enum")) continue
        if (SPECIAL_SINGLE_USE_NAMES.has(it.name)) continue
        if (it.value.tag !== "var") continue
        if (it.value.name === "true" || it.value.name === "false" || it.value.name === "t") continue
        const sp = spanOf(it)
        if (!sp) continue
        ctx.report({
          line: sp.line,
          col: sp.col,
          message: `trivial alias '${it.name} := ${it.value.name}' — define '${it.value.name}' directly as '${it.name}' instead of rebinding`,
        })
      }
    },
  },

  {
    id: "no-raw-stem-option",
    category: "clarity",
    severity: "error",
    description: "Disallow raw stem-encoded option ops (`t(x)`, `if let Stem(...)`, `is_stem`, `stem_child`) in checked modules — use `Option` (`Some`/`None`).",
    check(ctx) {
      if (ctx.load !== "checked") return
      for (const it of ctx.items) {
        if (it.isRaw) continue
        if (isGeneratedBy(it, ctx.toks, "record") || isGeneratedBy(it, ctx.toks, "data") || isGeneratedBy(it, ctx.toks, "enum")) continue
        const appliedFns = new Set<Expr>()
        walkAst(it, n => {
          if (n.tag === "app") appliedFns.add(n.f)
        })
        walkAst(it, n => {
          if (n.tag === "app" && n.f.tag === "leaf" && !appliedFns.has(n)) {
            const fsp = spanOf(n.f)
            const k = fsp ? firstTokInSpan(ctx.toks, fsp) : -1
            if (k >= 0 && ctx.toks[k].t === "leaf") {
              const sp = spanOf(n) ?? fsp
              if (sp) {
                ctx.report({
                  line: sp.line,
                  col: sp.col,
                  message: "raw stem 't(x)' in checked module — use 'Some(x)' (or opt in via '// lint-allow(no-raw-stem-option)')",
                })
              }
            }
          } else if (
            n.tag === "match"
            && n.arms.some(a => a.pat === "Stem")
            && !n.arms.some(a => a.pat === "Fork")
          ) {
            const sp = spanOf(n)
            if (sp) {
              ctx.report({
                line: sp.line,
                col: sp.col,
                message: "raw 'Stem(...)' match in checked module — use 'Option' ('Some'/'None') instead",
              })
            }
          } else if (
            n.tag === "app" && n.f.tag === "var"
            && (n.f.name === "is_stem" || n.f.name === "stem_child")
          ) {
            const sp = spanOf(n)
            if (sp) {
              ctx.report({
                line: sp.line,
                col: sp.col,
                message: `raw '${n.f.name}(...)' in checked module — use 'Option' ('Some'/'None') instead`,
              })
            }
          }
        })
      }
    },
  },

  {
    id: "no-bare-leaf",
    category: "clarity",
    severity: "warning",
    description: "Avoid bare leaf `t` in checked modules — use `unit`, `qed`, `None`, `true`, `0`, or `[]` so intent is explicit.",
    check(ctx) {
      if (ctx.load !== "checked") return
      for (const it of ctx.items) {
        if (it.isRaw) continue
        if (isGeneratedBy(it, ctx.toks, "record") || isGeneratedBy(it, ctx.toks, "data") || isGeneratedBy(it, ctx.toks, "enum")) continue
        const appliedLeaves = new Set<Expr>()
        walkAst(it, n => {
          if (n.tag === "app" && n.f.tag === "leaf") appliedLeaves.add(n.f)
        })
        walkAst(it, n => {
          if (n.tag !== "leaf" || appliedLeaves.has(n)) return
          const sp = spanOf(n)
          if (!sp) return
          const k = firstTokInSpan(ctx.toks, sp)
          if (k >= 0 && ctx.toks[k].t === "leaf") {
            ctx.report({
              line: sp.line,
              col: sp.col,
              message: "bare leaf 't' in checked module — use 'unit', 'qed', 'None', 'true', '0', or '[]' to make intent explicit",
            })
          }
        })
      }
    },
  },
]
