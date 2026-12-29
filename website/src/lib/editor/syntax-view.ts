// External Syntax View projector — 100% separate from Disp's inline parser and evaluator.
//
// Canonical source stays Disp (so execution, typechecking, inline values, error spans,
// and the Tree Inspector never break or get clobbered). This module projects any Disp
// buffer into Haskell, Rust, Python, Scheme, Elixir, APL, Shell, Forth, or Math
// presentation syntax with exact 1-to-1 line mapping (`viewToCanon` / `canonToView`)
// and lightweight semantic highlighting.

import { parseItems, isListLiteral, type Expr, type Param, type RecMember } from './parse.ts'

import { SYNTAX_VIEWS, type SyntaxViewId } from './syntax-options'
export * from './syntax-options'

export type EscapeLineKind = 'single' | 'begin' | 'body' | 'end'

const ESCAPE_SIGIL = '(?:\\/\\/|--|#|;|⍝|%|\\\\(?=\\s))'
const RE_ESC_BEGIN = new RegExp(`^${ESCAPE_SIGIL}\\s*@disp-begin\\b`)
const RE_ESC_END = new RegExp(`^${ESCAPE_SIGIL}\\s*@disp-end\\b`)
const RE_ESC_SINGLE = new RegExp(`^${ESCAPE_SIGIL}\\s*@disp\\b`)
const RE_TOK_SINGLE = new RegExp(`^(\\s*${ESCAPE_SIGIL}\\s*@disp\\b\\s*)(.*)$`)
const RE_TOK_BODY = new RegExp(`^(\\s*${ESCAPE_SIGIL} ?)(.*)$`)

/// Classify 1-based line numbers belonging to verbatim `@disp` escape islands (`@disp` or `@disp-begin`..`@disp-end`).
export function classifyEscapeLines(docLines: string[]): Map<number, EscapeLineKind> {
  const out = new Map<number, EscapeLineKind>()
  let inBlock = false
  for (let i = 0; i < docLines.length; i++) {
    const t = docLines[i].trimStart()
    const ln = i + 1
    if (RE_ESC_BEGIN.test(t)) {
      inBlock = true
      out.set(ln, 'begin')
    } else if (RE_ESC_END.test(t)) {
      out.set(ln, 'end')
      inBlock = false
    } else if (inBlock) {
      out.set(ln, 'body')
    } else if (RE_ESC_SINGLE.test(t)) {
      out.set(ln, 'single')
    }
  }
  return out
}

export type ViewTokenRole = 'kw' | 'punct' | 'num' | 'str' | 'var' | 'op' | 'cmt' | 'type' | 'def'

export interface ViewToken {
  role: ViewTokenRole
  text: string
}

export interface ProjectedLine {
  /** 1-based line number in the projected view */
  viewLine: number
  /** 1-based line number in the canonical Disp buffer */
  canonLine: number
  text: string
  tokens: ViewToken[]
}

export interface ProjectedView {
  id: SyntaxViewId
  text: string
  lines: ProjectedLine[]
  /** 1-based canonical line -> 1-based view line */
  canonToView: Map<number, number>
  /** True when the canonical Disp buffer failed to parse and we fell back to line-level rendering */
  fallback: boolean
}

const VIEW_META = new Map(SYNTAX_VIEWS.map((v) => [v.id, v]))

// ---- AST helpers ------------------------------------------------------------

function flattenApp(e: Expr): { head: Expr; args: Expr[] } {
  const args: Expr[] = []
  let cur = e
  while (cur.tag === 'app') {
    args.push(cur.x)
    cur = cur.f
  }
  args.reverse()
  return { head: cur, args }
}

function listElements(e: Expr): Expr[] | null {
  if (!isListLiteral(e)) return null
  const out: Expr[] = []
  let cur = e
  while (cur.tag === 'app' && cur.f.tag === 'app' && cur.f.f.tag === 'leaf') {
    out.push(cur.f.x)
    cur = cur.x
  }
  if (cur.tag === 'leaf') return out
  return null
}

function peelFnSignature(typeExpr: Expr | null | undefined, arity: number): { paramTypes: (Expr | null)[]; retType: Expr | null } {
  const paramTypes: (Expr | null)[] = []
  let cur: Expr | null | undefined = typeExpr
  while (cur && cur.tag === 'binder' && !cur.fat && paramTypes.length < arity) {
    for (const p of cur.params) {
      if (paramTypes.length < arity) paramTypes.push(p.type ?? null)
    }
    cur = cur.body
  }
  if (paramTypes.length === arity) return { paramTypes, retType: cur ?? null }
  return { paramTypes: [], retType: typeExpr ?? null }
}

function collectBinders(e: Expr, wantFat: boolean): { params: Param[]; body: Expr } {
  const params: Param[] = []
  let cur = e
  while (cur.tag === 'binder' && Boolean(cur.fat) === wantFat) {
    params.push(...cur.params)
    cur = cur.body
  }
  return { params, body: cur }
}

function isAtomExpr(e: Expr): boolean {
  return e.tag === 'leaf' || e.tag === 'num' || e.tag === 'str' || e.tag === 'var' || e.tag === 'hole' || isListLiteral(e)
}

function formatStr(s: string): string {
  return JSON.stringify(s)
}

// ---- Per-language expression formatters -------------------------------------

function fmtParam(p: Param, lang: SyntaxViewId, bound?: ReadonlySet<string>): string {
  const nm = p.name ?? '_'
  if (!p.type) return nm
  const ty = fmtExpr(p.type, lang, 0, bound)
  switch (lang) {
    case 'haskell':
      return `(${nm} :: ${ty})`
    case 'rust':
    case 'python':
      return `${nm}: ${ty}`
    case 'scheme':
      return `(${nm} : ${ty})`
    case 'elixir':
      return `${nm}`
    case 'forth':
      return `${nm}:${ty}`
    default:
      return `${nm} : ${ty}`
  }
}

function fmtPi(params: Param[], body: Expr, lang: SyntaxViewId, bound?: ReadonlySet<string>): string {
  const ret = fmtExpr(body, lang, 0, bound)
  switch (lang) {
    case 'haskell': {
      const parts = params.map((p) => (p.name && p.type ? `(${p.name} :: ${fmtExpr(p.type, lang, 0, bound)})` : p.type ? fmtExpr(p.type, lang, 1, bound) : (p.name ?? '_')))
      return `${parts.join(' -> ')} -> ${ret}`
    }
    case 'rust': {
      const parts = params.map((p) => (p.name && p.type ? `${p.name}: ${fmtExpr(p.type, lang, 0, bound)}` : p.type ? fmtExpr(p.type, lang, 0, bound) : (p.name ?? '_')))
      return `fn(${parts.join(', ')}) -> ${ret}`
    }
    case 'python': {
      const parts = params.map((p) => (p.type ? fmtExpr(p.type, lang, 0, bound) : (p.name ?? 'Any')))
      return `Callable[[${parts.join(', ')}], ${ret}]`
    }
    case 'scheme': {
      const parts = params.map((p) => (p.name && p.type ? `(${p.name} : ${fmtExpr(p.type, lang, 0, bound)})` : p.type ? fmtExpr(p.type, lang, 0, bound) : (p.name ?? '_')))
      return `(-> ${parts.join(' ')} ${ret})`
    }
    case 'elixir': {
      const parts = params.map((p) => (p.type ? fmtExpr(p.type, lang, 0, bound) : (p.name ?? '_')))
      return `(${parts.join(', ')} -> ${ret})`
    }
    case 'apl': {
      const parts = params.map((p) => (p.name && p.type ? `(${p.name} : ${fmtExpr(p.type, lang, 0, bound)})` : p.type ? fmtExpr(p.type, lang, 1, bound) : (p.name ?? '_')))
      return `${parts.join(' → ')} → ${ret}`
    }
    case 'shell': {
      const parts = params.map((p) => (p.name && p.type ? `(${p.name} : ${fmtExpr(p.type, lang, 0, bound)})` : p.type ? fmtExpr(p.type, lang, 1, bound) : (p.name ?? '_')))
      return `${parts.join(' -> ')} -> ${ret}`
    }
    case 'forth': {
      const parts = params.map((p) => (p.name && p.type ? `${p.name}:${fmtExpr(p.type, lang, 0, bound)}` : p.type ? fmtExpr(p.type, lang, 1, bound) : (p.name ?? '_')))
      return `( ${parts.join(' ')} -- ${ret} )`
    }
    case 'math': {
      if (params.some((p) => p.name && p.type)) {
        const binders = params.map((p) => fmtParam(p, lang, bound)).join(', ')
        return `∀(${binders}), ${ret}`
      }
      const parts = params.map((p) => (p.type ? fmtExpr(p.type, lang, 1, bound) : (p.name ?? '_')))
      return `${parts.join(' → ')} → ${ret}`
    }
    default:
      return `{${params.map((p) => fmtParam(p, lang, bound)).join(', ')}} -> ${ret}`
  }
}

function fmtShellReturn(body: Expr, bound: ReadonlySet<string>): string {
  if (body.tag === 'if') {
    const c = fmtExpr(body.cond, 'shell', 0, bound)
    const a = fmtShellReturn(body.thenBody, bound)
    const b = fmtShellReturn(body.elseBody, bound)
    return `if ${c}; then ${a}; else ${b}; fi`
  }
  if (body.tag === 'app') {
    return fmtExpr(body, 'shell', 0, bound)
  }
  return `echo ${fmtExpr(body, 'shell', 0, bound)}`
}

function fmtLambda(params: Param[], body: Expr, lang: SyntaxViewId, bound?: ReadonlySet<string>): string {
  const names = params.map((p) => p.name ?? '_')
  const nextBound = new Set(bound)
  for (const nm of names) if (nm !== '_') nextBound.add(nm)
  const b = fmtExpr(body, lang, 0, nextBound)
  switch (lang) {
    case 'haskell':
      return `\\${names.join(' ')} -> ${b}`
    case 'rust':
      return `|${params.map((p) => fmtParam(p, lang, bound)).join(', ')}| ${b}`
    case 'python':
      return `lambda ${names.join(', ')}: ${b}`
    case 'scheme':
      return `(lambda (${names.join(' ')}) ${b})`
    case 'elixir':
      return `fn ${names.join(', ')} -> ${b} end`
    case 'apl':
      return `{${names.join(' ')} ⊢ ${b}}`
    case 'shell': {
      const locals = names.map((nm, i) => `${nm}=$${i + 1}`).join(' ')
      return `{ local ${locals}; ${fmtShellReturn(body, nextBound)}; }`
    }
    case 'forth':
      return `[: ${names.join(' ')} | ${b} ;]`
    case 'math':
      return names.length === 1 ? `${names[0]} ↦ ${b}` : `(${names.join(', ')}) ↦ ${b}`
    default:
      return `{${names.join(', ')}} => ${b}`
  }
}

const SUGAR_BINOP_MAP: Record<string, string> = {
  '@sugar:Either': '+',
  '@sugar:Pair': '*',
  '@sugar:op_sub': '-',
  '@sugar:op_append': '++',
  '@sugar:tree_eq': '==',
  '@sugar:op_lt': '<',
  '@sugar:op_le': '<=',
  add: '+',
  sub: '-',
  mul: '*',
  eq: '==',
  '+': '+',
  '-': '-',
  '*': '*',
  '++': '++',
  '==': '==',
  '!=': '!=',
  '<': '<',
  '<=': '<=',
  '>': '>',
  '>=': '>=',
  '&&': '&&',
  '||': '||',
}

const APL_BINOP: Record<string, string> = {
  '*': '×',
  '==': '≡',
  '!=': '≠',
  '<=': '≤',
  '>=': '≥',
  '&&': '∧',
  '||': '∨',
  '++': ','
}

const MATH_BINOP: Record<string, string> = {
  '*': '×',
  '==': '=',
  '!=': '≠',
  '<=': '≤',
  '>=': '≥',
  '&&': '∧',
  '||': '∨'
}

function fmtBinOp(op: string, l: Expr, r: Expr, lang: SyntaxViewId, prec: number, bound?: ReadonlySet<string>): string {
  if (lang === 'scheme') return `(${op} ${fmtExpr(l, lang, 0, bound)} ${fmtExpr(r, lang, 0, bound)})`
  if (lang === 'forth') {
    const fOp = op === '==' ? '=' : op === '!=' ? '<>' : op
    return `${fmtExpr(l, lang, 1, bound)} ${fmtExpr(r, lang, 1, bound)} ${fOp}`
  }
  const shownOp = lang === 'apl' ? (APL_BINOP[op] ?? op) : lang === 'math' ? (MATH_BINOP[op] ?? op) : op
  const a = fmtExpr(l, lang, 1, bound)
  const b = fmtExpr(r, lang, 1, bound)
  const s = lang === 'shell' ? `$((${a} ${shownOp} ${b}))` : `${a} ${shownOp} ${b}`
  return prec > 0 && lang !== 'shell' ? `(${s})` : s
}

function fmtExpr(e: Expr, lang: SyntaxViewId, prec = 0, bound?: ReadonlySet<string>): string {
  const list = listElements(e)
  if (list) {
    const inner = list.map((x) => fmtExpr(x, lang, 0, bound))
    if (lang === 'scheme') return list.length ? `(list ${inner.join(' ')})` : `'()`
    if (lang === 'shell') return `(${inner.join(' ')})`
    if (lang === 'forth') return `[ ${inner.join(' ')} ]`
    return `[${inner.join(', ')}]`
  }

  switch (e.tag) {
    case 'leaf':
      return 't'
    case 'num':
      return String(e.value)
    case 'str':
      return formatStr(e.value)
    case 'var':
      if (lang === 'shell' && bound?.has(e.name)) return `$${e.name}`
      return e.name
    case 'hole':
      return '_'
    case 'use':
      if (lang === 'scheme') return `(use${e.raw ? '_raw' : ''} ${formatStr(e.path)})`
      return `${e.raw ? 'use raw' : 'use'} ${formatStr(e.path)}`
    case 'proj':
      if (lang === 'scheme') return `(get ${fmtExpr(e.target, lang, 2, bound)} '${e.field})`
      return `${fmtExpr(e.target, lang, 2, bound)}.${e.field}`
    case 'try':
      if (lang === 'scheme') return `(try ${fmtExpr(e.expr, lang, 0, bound)})`
      return `${fmtExpr(e.expr, lang, 2, bound)}?`
    case 'index':
      if (lang === 'haskell') return `${fmtExpr(e.target, lang, 2, bound)} !! ${fmtExpr(e.index, lang, 2, bound)}`
      if (lang === 'scheme') return `(list-ref ${fmtExpr(e.target, lang, 0, bound)} ${fmtExpr(e.index, lang, 0, bound)})`
      return `${fmtExpr(e.target, lang, 2, bound)}[${fmtExpr(e.index, lang, 0, bound)}]`
    case 'ann': {
      const ex = fmtExpr(e.expr, lang, 0, bound)
      const ty = fmtExpr(e.type, lang, 0, bound)
      if (lang === 'haskell') return `(${ex} :: ${ty})`
      if (lang === 'scheme') return `(: ${ex} ${ty})`
      return `(${ex} : ${ty})`
    }
    case 'path': {
      const l = fmtExpr(e.lhs, lang, 1, bound)
      const r = fmtExpr(e.rhs, lang, 1, bound)
      if (lang === 'scheme') return `(= ${l} ${r})`
      if (lang === 'apl') return `${l} ≡ ${r}`
      if (lang === 'forth') return `${l} ${r} =`
      if (lang === 'math') return `${l} = ${r}`
      return `${l} == ${r}`
    }
    case 'app': {
      const { head, args } = flattenApp(e)
      if (head.tag === 'var' && args.length === 1 && head.name === '@sugar:not') {
        const inner = fmtExpr(args[0], lang, 2, bound)
        if (lang === 'scheme') return `(not ${fmtExpr(args[0], lang, 0, bound)})`
        if (lang === 'apl') return `~${inner}`
        if (lang === 'forth') return `${inner} invert`
        if (lang === 'math') return `¬${inner}`
        if (lang === 'rust' || lang === 'disp' || lang === 'shell') return `!${inner}`
        return `not ${inner}`
      }
      if (lang === 'math' && head.tag === 'var' && head.name === 'Refine' && args.length === 2) {
        const dom = fmtExpr(args[0], lang, 0, bound)
        const pred = fmtExpr(args[1], lang, 2, bound)
        return `{x ∈ ${dom} | ${pred}(x)}`
      }
      if (head.tag === 'var' && args.length === 2) {
        const mappedOp = SUGAR_BINOP_MAP[head.name]
        if (mappedOp && !(head.name === 'add' || head.name === 'sub' || head.name === 'mul' || head.name === 'eq')) {
          return fmtBinOp(mappedOp, args[0], args[1], lang, prec, bound)
        }
        if (mappedOp && (lang === 'scheme' || lang === 'forth')) {
          return fmtBinOp(mappedOp, args[0], args[1], lang, prec, bound)
        }
      }
      if (lang === 'haskell' || lang === 'apl') {
        const h = isAtomExpr(head) || head.tag === 'proj' ? fmtExpr(head, lang, 2, bound) : `(${fmtExpr(head, lang, 0, bound)})`
        const as = args.map((a) => (isAtomExpr(a) || a.tag === 'proj' ? fmtExpr(a, lang, 2, bound) : `(${fmtExpr(a, lang, 0, bound)})`))
        const s = `${h} ${as.join(' ')}`
        return prec > 1 ? `(${s})` : s
      }
      if (lang === 'shell') {
        const h = isAtomExpr(head) || head.tag === 'proj' ? fmtExpr(head, lang, 2, bound) : `(${fmtExpr(head, lang, 0, bound)})`
        const as = args.map((a) => {
          if (a.tag === 'app') return `"$(${fmtExpr(a, lang, 0, bound)})"`
          if (a.tag === 'binder' && a.fat) return fmtExpr(a, lang, 0, bound)
          return isAtomExpr(a) || a.tag === 'proj' ? fmtExpr(a, lang, 2, bound) : `(${fmtExpr(a, lang, 0, bound)})`
        })
        const s = `${h} ${as.join(' ')}`
        return prec > 1 ? `"$(${s})"` : s
      }
      if (lang === 'forth') {
        const h = isAtomExpr(head) || head.tag === 'proj' ? fmtExpr(head, lang, 2, bound) : `{ ${fmtExpr(head, lang, 0, bound)} }`
        const as = args.map((a) => (a.tag === 'app' ? `{ ${fmtExpr(a, lang, 0, bound)} }` : fmtExpr(a, lang, 1, bound)))
        return `${as.join(' ')} ${h}`
      }
      if (lang === 'scheme') {
        return `(${[fmtExpr(head, lang, 0, bound), ...args.map((a) => fmtExpr(a, lang, 0, bound))].join(' ')})`
      }
      const h = isAtomExpr(head) || head.tag === 'proj' ? fmtExpr(head, lang, 2, bound) : `(${fmtExpr(head, lang, 0, bound)})`
      return `${h}(${args.map((a) => fmtExpr(a, lang, 0, bound)).join(', ')})`
    }
    case 'binder': {
      const { params, body } = collectBinders(e, Boolean(e.fat))
      const out = e.fat ? fmtLambda(params, body, lang, bound) : fmtPi(params, body, lang, bound)
      return prec > 0 && lang !== 'scheme' && lang !== 'forth' ? `(${out})` : out
    }
    case 'if': {
      const c = fmtExpr(e.cond, lang, 0, bound)
      const a = fmtExpr(e.thenBody, lang, 0, bound)
      const b = fmtExpr(e.elseBody, lang, 0, bound)
      switch (lang) {
        case 'haskell':
          return `if ${c} then ${a} else ${b}`
        case 'rust':
          return `if ${c} { ${a} } else { ${b} }`
        case 'python':
          return `${a} if ${c} else ${b}`
        case 'scheme':
          return `(if ${c} ${a} ${b})`
        case 'elixir':
          return `if ${c}, do: ${a}, else: ${b}`
        case 'apl':
          return prec > 0 ? `(${c}: ${a} ⋄ ${b})` : `${c}: ${a} ⋄ ${b}`
        case 'shell':
          return `if ${c}; then ${a}; else ${b}; fi`
        case 'forth':
          return `${c} if ${a} else ${b} then`
        case 'math':
          return `(${a} if ${c}, ${b} otherwise)`
        default:
          return `if ${c} then ${a} else ${b}`
      }
    }
    case 'match': {
      const cond = fmtExpr(e.cond, lang, 0, bound)
      const arms = e.arms.map((arm) => {
        const pat = arm.binders.length
          ? lang === 'haskell' || lang === 'apl'
            ? `${arm.pat} ${arm.binders.join(' ')}`
            : lang === 'scheme'
              ? `(${arm.pat} ${arm.binders.join(' ')})`
              : `${arm.pat}(${arm.binders.join(', ')})`
          : arm.pat
        const body = fmtExpr(arm.body, lang, 0, bound)
        switch (lang) {
          case 'haskell':
          case 'elixir':
            return `${pat} -> ${body}`
          case 'apl':
            return `${pat}: ${body}`
          case 'math':
            return `${pat} ↦ ${body}`
          case 'rust':
            return `${pat} => ${body}`
          case 'python':
            return `case ${pat}: ${body}`
          case 'scheme':
            return `[${pat} ${body}]`
          case 'shell':
            return `${pat}) ${body} ;;`
          case 'forth':
            return `${pat} of ${body} endof`
          default:
            return `${pat} => ${body}`
        }
      })
      switch (lang) {
        case 'haskell':
          return `case ${cond} of { ${arms.join('; ')} }`
        case 'rust':
          return `match ${cond} { ${arms.join(', ')} }`
        case 'python':
          return `match ${cond}: ${arms.join(' | ')}`
        case 'scheme':
          return `(match ${cond} ${arms.join(' ')})`
        case 'elixir':
          return `case ${cond} do ${arms.join('; ')} end`
        case 'apl':
          return `{${cond} ⊢ ${arms.join(' ⋄ ')}}`
        case 'shell':
          return `case ${cond} in ${arms.join(' ')} esac`
        case 'forth':
          return `${cond} case ${arms.join(' ')} endcase`
        case 'math':
          return `match ${cond} { ${arms.join('; ')} }`
        default:
          return `match ${cond} { ${arms.join('; ')} }`
      }
    }
    case 'recType': {
      const fs = e.fields.map((f) => `${f.name}${f.type ? (lang === 'haskell' ? ` :: ${fmtExpr(f.type, lang, 0)}` : `: ${fmtExpr(f.type, lang, 0)}`) : ''}`)
      if (lang === 'scheme') return `(record ${fs.map((f) => `(${f})`).join(' ')})`
      if (lang === 'python') return `Record[{ ${fs.join(', ')} }]`
      return `{ ${fs.join(', ')} }`
    }
    case 'sumType': {
      const vs = e.variants.map((v) => {
        if (v.types?.length) return `${v.name}(${v.types.map((t) => fmtExpr(t, lang, 0)).join(', ')})`
        if (v.type) return lang === 'haskell' ? `${v.name} ${fmtExpr(v.type, lang, 2)}` : `${v.name}(${fmtExpr(v.type, lang, 0)})`
        return v.name
      })
      if (lang === 'scheme') return `(enum ${vs.join(' ')})`
      return vs.join(' | ')
    }
    case 'recValue': {
      const fs = e.fields.map((f) => {
        const val = fmtExpr(f.value, lang, 0)
        if (lang === 'python') return `"${f.name}": ${val}`
        if (lang === 'scheme') return `(${f.name} ${val})`
        if (lang === 'elixir') return `${f.name}: ${val}`
        if (lang === 'rust') return `${f.name}: ${val}`
        return `${f.name} = ${val}`
      })
      if (lang === 'scheme') return `(dict ${fs.join(' ')})`
      if (lang === 'elixir') return `%{${fs.join(', ')}}`
      return `{ ${fs.join(', ')} }`
    }
  }
}

// ---- Top-level item formatter -----------------------------------------------

function fmtMember(m: RecMember, lang: SyntaxViewId): string {
  switch (m.tag) {
    case 'open': {
      const target = m.expr.tag === 'app' && m.expr.f.tag === 'use' ? m.expr.f : m.expr
      if (target.tag === 'use') {
        const path = formatStr(target.path)
        switch (lang) {
          case 'haskell':
            return `import ${target.raw ? 'raw ' : ''}${path}`
          case 'rust':
            return `use ${target.raw ? 'raw ' : ''}${path};`
          case 'python':
            return `from ${path} import *${target.raw ? '  # raw' : ''}`
          case 'scheme':
            return `(open (use${target.raw ? '_raw' : ''} ${path}))`
          case 'elixir':
            return `import ${path}${target.raw ? ' # raw' : ''}`
          case 'apl':
            return `⎕CY ${path}${target.raw ? '  ⍝ raw' : ''}`
          case 'shell':
            return `source ${path}${target.raw ? '  # raw' : ''}`
          case 'forth':
            return `include ${path}${target.raw ? '  \\ raw' : ''}`
          case 'math':
            return `open ${target.raw ? 'raw ' : ''}${path}`
        }
      }
      return lang === 'scheme' ? `(open ${fmtExpr(m.expr, lang, 0)})` : `open ${fmtExpr(m.expr, lang, 0)}`
    }
    case 'test': {
      // Disp's parser stores `test lhs = rhs` with the `test` marker applied to `lhs`; peel it for clean output.
      const rawLhs = m.lhs.tag === 'app' && m.lhs.f.tag === 'var' && m.lhs.f.name === 'test' ? m.lhs.x : m.lhs
      const l = fmtExpr(rawLhs, lang, 0)
      const r = fmtExpr(m.rhs, lang, 0)
      switch (lang) {
        case 'haskell':
          return `test ${l} == ${r}`
        case 'rust':
          return `assert_eq!(${l}, ${r});`
        case 'python':
          return `assert ${l} == ${r}`
        case 'scheme':
          return `(test ${l} ${r})`
        case 'elixir':
          return `assert ${l} == ${r}`
        case 'apl':
          return `⊢ ${l} ≡ ${r}`
        case 'shell': {
          const lhsShell = rawLhs.tag === 'app' ? `"$(${l})"` : l
          const rhsShell = m.rhs.tag === 'app' ? `"$(${r})"` : r
          return `test ${lhsShell} = ${rhsShell}`
        }
        case 'forth':
          return `T{ ${l} -> ${r} }T`
        case 'math':
          return `⊢ ${l} = ${r}`
        default:
          return `test ${l} = ${r}`
      }
    }
    case 'export': {
      const ex = fmtExpr(m.expr, lang, 0)
      return lang === 'scheme' ? `(export ${ex})` : `export ${ex}`
    }
    case 'let': {
      const val = fmtExpr(m.body, lang, 0)
      const ty = m.type ? fmtExpr(m.type, lang, 0) : null
      switch (lang) {
        case 'haskell':
          return `${m.name}${ty ? ` :: ${ty}` : ''} = ${val}`
        case 'rust':
          return `let ${m.name}${ty ? `: ${ty}` : ''} = ${val};`
        case 'python':
          return `${m.name}${ty ? `: ${ty}` : ''} = ${val}`
        case 'scheme':
          return `(let ((${m.name} ${val})))`
        case 'elixir':
          return `${m.name} = ${val}`
        case 'apl':
          return `${m.name}${ty ? ` : ${ty}` : ''} ← ${val}`
        case 'shell':
          return `local ${m.name}=${m.body.tag === 'app' ? `$(${val})` : val}`
        case 'forth':
          return `${val} value ${m.name}`
        case 'math':
          return `let ${m.name}${ty ? ` : ${ty}` : ''} ≜ ${val}`
        default:
          return `let ${m.name} := ${val}`
      }
    }
    case 'bind': {
      const val = fmtExpr(m.expr, lang, 0)
      return lang === 'scheme' ? `(bind ${m.name} ${val})` : `${m.name} <- ${val}`
    }
    case 'field': {
      const isPrivate = m.head?.tag === 'var' && m.head.name === 'let'
      const headPrefix = m.head && !isPrivate ? `${fmtExpr(m.head, lang, 0)} ` : ''
      const ty = m.type ? fmtExpr(m.type, lang, 0) : null
      if (!m.value) {
        if (lang === 'haskell') return `${headPrefix}${m.name} :: ${ty ?? '_'}`
        if (lang === 'scheme') return `(decl ${m.name} ${ty ?? '_'})`
        return `${headPrefix}${m.name}: ${ty ?? '_'}`
      }
      // Pretty-print top-level function definitions idiomatically when the RHS is a fat lambda
      if (m.value.tag === 'binder' && m.value.fat) {
        const { params, body } = collectBinders(m.value, true)
        const names = params.map((p) => p.name ?? '_')
        const { paramTypes, retType } = peelFnSignature(m.type, params.length)
        const typedParams: Param[] = params.map((p, i) => ({
          ...p,
          type: p.type ?? paramTypes[i] ?? null
        }))
        const retStr = retType ? fmtExpr(retType, lang, 0) : null
        const bound = new Set(names.filter((nm) => nm !== '_'))
        const b = fmtExpr(body, lang, 0, bound)
        switch (lang) {
          case 'haskell':
            return ty
              ? `${headPrefix}${m.name} :: ${ty}\n${headPrefix}${m.name} ${names.join(' ')} = ${b}`
              : `${headPrefix}${m.name} ${names.join(' ')} = ${b}`
          case 'rust':
            return `${isPrivate ? '' : 'pub '}${headPrefix}fn ${m.name}(${typedParams.map((p) => fmtParam(p, lang)).join(', ')})${retStr ? ` -> ${retStr}` : ''} { ${b} }`
          case 'python':
            return `${headPrefix}def ${m.name}(${typedParams.map((p) => fmtParam(p, lang)).join(', ')})${retStr ? ` -> ${retStr}` : ''}: return ${b}`
          case 'scheme':
            return `(define (${m.name} ${names.join(' ')}) ${b})`
          case 'elixir':
            return `${isPrivate ? 'defp' : 'def'} ${m.name}(${names.join(', ')}), do: ${b}`
          case 'apl':
            return `${headPrefix}${m.name}${ty ? ` : ${ty}` : ''} ← {${names.join(' ')} ⊢ ${b}}`
          case 'shell': {
            const locals = names.map((nm, i) => `${nm}=$${i + 1}`).join(' ')
            return `${m.name}() { local ${locals}; ${fmtShellReturn(body, bound)}; }`
          }
          case 'forth': {
            const inSig = typedParams.map((p) => fmtParam(p, lang)).join(' ')
            const outSig = retStr ? ` ${retStr}` : ''
            return `: ${m.name} ( ${inSig} --${outSig} )  ${b} ;`
          }
          case 'math': {
            const lam = names.length === 1 ? `${names[0]} ↦ ${b}` : `(${names.join(', ')}) ↦ ${b}`
            return `${isPrivate ? 'let ' : ''}${headPrefix}${m.name}${ty ? ` : ${ty}` : ''} ≜ ${lam}`
          }
        }
      }
      const val = fmtExpr(m.value, lang, 0)
      switch (lang) {
        case 'haskell':
          return `${headPrefix}${m.name}${ty ? ` :: ${ty}` : ''} = ${val}`
        case 'rust':
          return `${isPrivate ? 'let' : 'const'} ${headPrefix}${m.name}${ty ? `: ${ty}` : ''} = ${val};`
        case 'python':
          return `${headPrefix}${m.name}${ty ? `: ${ty}` : ''} = ${val}`
        case 'scheme':
          return ty ? `(define ${m.name} (: ${val} ${ty}))` : `(define ${m.name} ${val})`
        case 'elixir':
          return `${headPrefix}${m.name} = ${val}`
        case 'apl':
          return `${headPrefix}${m.name}${ty ? ` : ${ty}` : ''} ← ${val}`
        case 'shell':
          return `${isPrivate ? 'local ' : ''}${m.name}=${m.value.tag === 'app' ? `$(${val})` : val}`
        case 'forth':
          return `${val} constant ${m.name}`
        case 'math':
          return `${isPrivate ? 'let ' : ''}${headPrefix}${m.name}${ty ? ` : ${ty}` : ''} ≜ ${val}`
        default:
          return `${m.name} := ${val}`
      }
    }
  }
}

// ---- Lightweight per-language tokenizer for crisp view highlighting ---------

const LANG_KEYWORDS: Record<SyntaxViewId, Set<string>> = {
  disp: new Set([
    'open', 'use', 'raw', 'let', 'rec', 'test', 'if', 'then', 'else', 'match',
    'given', 'export', 'guard', 'record', 'enum', 'impl', 'mutual', 'true', 'false'
  ]),
  haskell: new Set(['import', 'raw', 'test', 'if', 'then', 'else', 'case', 'of', 'let', 'in', 'where', 'export', 'open']),
  rust: new Set(['use', 'raw', 'pub', 'fn', 'let', 'const', 'if', 'else', 'match', 'assert_eq', 'export', 'open']),
  python: new Set(['from', 'import', 'def', 'return', 'lambda', 'if', 'else', 'assert', 'match', 'case', 'export', 'open']),
  scheme: new Set(['open', 'use', 'use_raw', 'define', 'lambda', 'if', 'match', 'test', 'let', 'list', 'dict', 'record', 'enum', 'export', 'decl', 'get']),
  elixir: new Set(['import', 'def', 'defp', 'fn', 'end', 'do', 'if', 'else', 'case', 'assert', 'export', 'open']),
  apl: new Set(['⎕CY', 'raw', 'export', 'open']),
  shell: new Set(['source', 'local', 'if', 'then', 'else', 'fi', 'echo', 'test', 'case', 'in', 'esac', 'export', 'open']),
  forth: new Set(['include', 'if', 'else', 'then', 'assert', 'constant', 'value', 'invert', 'case', 'of', 'endof', 'endcase', 'export', 'open']),
  math: new Set(['open', 'raw', 'let', 'if', 'otherwise', 'match', 'export'])
}

function isCommentStart(line: string, i: number, cmt: string): boolean {
  if (!line.startsWith(cmt, i)) return false
  if (cmt === '\\') {
    const prevOk = i === 0 || line[i - 1] === ' ' || line[i - 1] === '\t'
    const nextOk = i + 1 >= line.length || line[i + 1] === ' ' || line[i + 1] === '\t'
    return prevOk && nextOk
  }
  return true
}

export function tokenizeViewLine(line: string, lang: SyntaxViewId): ViewToken[] {
  const meta = VIEW_META.get(lang)!
  const kws = LANG_KEYWORDS[lang]
  const out: ViewToken[] = []
  let i = 0
  const n = line.length

  while (i < n) {
    // Line comment
    if (isCommentStart(line, i, meta.comment)) {
      out.push({ role: 'cmt', text: line.slice(i) })
      break
    }
    // Whitespace
    if (line[i] === ' ' || line[i] === '\t') {
      let j = i + 1
      while (j < n && (line[j] === ' ' || line[j] === '\t')) j++
      out.push({ role: 'var', text: line.slice(i, j) })
      i = j
      continue
    }
    // String literal (including Shell `"$(...)"` command substitutions tokenized cleanly inside)
    if (line[i] === '"') {
      if (lang === 'shell' && line.startsWith('"$(', i)) {
        out.push({ role: 'punct', text: '"$(' })
        i += 3
        continue
      }
      let j = i + 1
      while (j < n && line[j] !== '"') {
        if (line[j] === '\\' && j + 1 < n) j++
        j++
      }
      if (j < n) j++
      out.push({ role: 'str', text: line.slice(i, j) })
      i = j
      continue
    }
    if (lang === 'shell' && line.startsWith(')"', i)) {
      out.push({ role: 'punct', text: ')"' })
      i += 2
      continue
    }
    // APL system quad command (`⎕CY`)
    if (lang === 'apl' && line[i] === '⎕') {
      let j = i + 1
      while (j < n && /[A-Za-z0-9_]/.test(line[j])) j++
      out.push({ role: 'kw', text: line.slice(i, j) })
      i = j
      continue
    }
    // Number
    if (/[0-9]/.test(line[i])) {
      let j = i + 1
      while (j < n && /[0-9_]/.test(line[j])) j++
      out.push({ role: 'num', text: line.slice(i, j) })
      i = j
      continue
    }
    // Forth ANS test delimiters `T{` and `}T`
    if (lang === 'forth' && (line.startsWith('T{', i) || line.startsWith('}T', i))) {
      out.push({ role: 'kw', text: line.slice(i, i + 2) })
      i += 2
      continue
    }
    // Identifier / keyword / type
    if (/[A-Za-z_]/.test(line[i])) {
      let j = i + 1
      while (j < n && /[A-Za-z0-9_'!?-]/.test(line[j]) && !(lang !== 'scheme' && line[j] === '-')) j++
      const word = line.slice(i, j)
      // Check if this identifier is a definition head
      const prevNonWs = [...out].reverse().find((t) => t.text.trim().length > 0)
      const restTrimmed = line.slice(j).trimStart()
      const isHeadDef =
        ((lang === 'disp' || lang === 'apl' || lang === 'math') &&
          (!prevNonWs || (prevNonWs.role === 'kw' && prevNonWs.text === 'let')) &&
          (restTrimmed.startsWith(':=') || restTrimmed.startsWith(':') || restTrimmed.startsWith('←') || restTrimmed.startsWith('≜'))) ||
        (lang === 'shell' && !prevNonWs && (restTrimmed.startsWith('()') || restTrimmed.startsWith('='))) ||
        (lang === 'forth' && prevNonWs?.text === ':' && out.filter((t) => t.text.trim().length > 0).length === 1) ||
        (lang === 'forth' && prevNonWs?.role === 'kw' && (prevNonWs.text === 'constant' || prevNonWs.text === 'value'))
      const role: ViewTokenRole = kws.has(word)
        ? 'kw'
        : /^[A-Z]/.test(word)
          ? 'type'
          : isHeadDef ||
              (out.length >= 2 && out[out.length - 2].role === 'kw' && ['fn', 'def', 'defp', 'define', 'const'].includes(out[out.length - 2].text))
            ? 'def'
            : 'var'
      out.push({ role, text: word })
      i = j
      continue
    }
    // Multi-char operators
    const two = line.slice(i, i + 2)
    if (['->', '=>', '::', ':=', '==', '!=', '<=', '>=', '++', '|>', '<-', '!!', '--', '[:', ';]', '<>'].includes(two)) {
      out.push({ role: two === '[:' || two === ';]' ? 'punct' : 'op', text: two })
      i += 2
      continue
    }
    // Punctuation vs operator (including Unicode APL/Math symbols)
    const ch = line[i]
    if (ch === '⊢' || ch === '∀') {
      out.push({ role: 'kw', text: ch })
    } else {
      const role: ViewTokenRole = /[()[\]{},;.]/.test(ch) ? 'punct' : 'op'
      out.push({ role, text: ch })
    }
    i++
  }
  return out
}

/// Tokenize a verbatim `@disp` passthrough line: keeps the leading comment prefix / `@disp` marker
/// muted as `cmt`, while syntax-highlighting the embedded Disp code with Disp's own highlighter.
export function tokenizeEscapeLine(line: string, kind: EscapeLineKind): ViewToken[] {
  if (kind === 'begin' || kind === 'end') {
    return [{ role: 'cmt', text: line }]
  }
  if (kind === 'single') {
    const m = line.match(RE_TOK_SINGLE)
    if (!m) return [{ role: 'cmt', text: line }]
    const out: ViewToken[] = [{ role: 'cmt', text: m[1] }]
    if (m[2].length > 0) out.push(...tokenizeViewLine(m[2], 'disp'))
    return out
  }
  // 'body' line inside `@disp-begin` .. `@disp-end`: strip leading comment sigil + single space
  const m = line.match(RE_TOK_BODY)
  if (!m) return tokenizeViewLine(line, 'disp')
  const out: ViewToken[] = [{ role: 'cmt', text: m[1] }]
  if (m[2].length > 0) out.push(...tokenizeViewLine(m[2], 'disp'))
  return out
}

// ---- Main projector ---------------------------------------------------------

/// Split an unquoted trailing comment starting with `cmt` (`//`, `--`, `#`, `;`, `⍝`, `\`, `%`) from `line`.
export function splitTrailingComment(line: string, cmt: string): { code: string; comment: string | null } {
  let inStr = false
  for (let i = 0; i < line.length; i++) {
    const ch = line[i]
    if (ch === '"' && line[i - 1] !== '\\') {
      inStr = !inStr
      continue
    }
    if (!inStr && isCommentStart(line, i, cmt)) {
      return { code: line.slice(0, i).trimEnd(), comment: line.slice(i) }
    }
  }
  return { code: line, comment: null }
}

function translateComment(rawLine: string, lang: SyntaxViewId): string {
  const meta = VIEW_META.get(lang)!
  const m = rawLine.match(/^(\s*)(\/\/\/?)(.*)$/)
  if (!m) return rawLine
  // Preserve `///` doc-comment slashes in `//`-comment dialects/skins
  const sigil = meta.comment === '//' ? m[2] : meta.comment
  return `${m[1]}${sigil}${m[3]}`
}

/// Project a canonical Disp buffer into an external syntax view with exact line mapping.
export function projectDispToView(dispSource: string, viewId: SyntaxViewId): ProjectedView {
  const rawLines = dispSource.split('\n')
  if (viewId === 'disp') {
    const canonToView = new Map<number, number>()
    const lines: ProjectedLine[] = rawLines.map((text, i) => {
      canonToView.set(i + 1, i + 1)
      return { viewLine: i + 1, canonLine: i + 1, text, tokens: tokenizeViewLine(text, 'disp') }
    })
    return { id: 'disp', text: dispSource, lines, canonToView, fallback: false }
  }

  let items: RecMember[] = []
  let fallback = false
  try {
    items = parseItems(dispSource)
  } catch {
    fallback = true
  }

  // Index top-level items by their 1-based start line.
  const byStart = new Map<number, { member: RecMember; endLine: number }>()
  if (!fallback) {
    for (const m of items) {
      const start = 'line' in m && m.line ? m.line : undefined
      if (!start) continue
      const end = 'endLine' in m && m.endLine ? m.endLine : start
      if (!byStart.has(start)) byStart.set(start, { member: m, endLine: end })
    }
  }

  // Also capture `open` items whose AST node doesn't store `line` by matching source lines
  const openQueue = items.filter((m) => m.tag === 'open')
  let openIdx = 0

  const outLines: ProjectedLine[] = []
  const canonToView = new Map<number, number>()

  let ln = 1
  while (ln <= rawLines.length) {
    const raw = rawLines[ln - 1]
    const trimmed = raw.trim()

    // Blank line
    if (!trimmed) {
      const viewLine = outLines.length + 1
      canonToView.set(ln, viewLine)
      outLines.push({ viewLine, canonLine: ln, text: '', tokens: [] })
      ln++
      continue
    }

    // Comment line
    if (trimmed.startsWith('//')) {
      const text = translateComment(raw, viewId)
      const viewLine = outLines.length + 1
      canonToView.set(ln, viewLine)
      outLines.push({ viewLine, canonLine: ln, text, tokens: tokenizeViewLine(text, viewId) })
      ln++
      continue
    }

    // Parsed item starting on this line
    const hit = byStart.get(ln)
    if (hit) {
      const endLine = Math.min(hit.endLine, rawLines.length)
      const renderedLines = fmtMember(hit.member, viewId).split('\n')
      // Preserve interior whole-line comments inside multi-line items above the projected item
      const interiorComments: string[] = []
      if (endLine > ln) {
        for (let k = ln; k < endLine; k++) {
          if (rawLines[k].trim().startsWith('//')) {
            interiorComments.push(translateComment(rawLines[k].trimStart(), viewId))
          }
        }
      }
      // Preserve trailing inline comment on the item's final source line
      const lastRaw = rawLines[endLine - 1]
      const trailing = lastRaw.trim().startsWith('//') ? null : splitTrailingComment(lastRaw, '//').comment
      if (trailing && renderedLines.length > 0) {
        const translated = translateComment(trailing, viewId)
        renderedLines[renderedLines.length - 1] = `${renderedLines[renderedLines.length - 1]}  ${translated}`
      }
      const firstViewLine = outLines.length + 1
      for (const ic of interiorComments) {
        const viewLine = outLines.length + 1
        outLines.push({ viewLine, canonLine: ln, text: ic, tokens: tokenizeViewLine(ic, viewId) })
      }
      for (const rl of renderedLines) {
        const viewLine = outLines.length + 1
        outLines.push({ viewLine, canonLine: ln, text: rl, tokens: tokenizeViewLine(rl, viewId) })
      }
      // Map every canonical line covered by this item to its first projected line
      for (let c = ln; c <= endLine; c++) {
        canonToView.set(c, firstViewLine)
      }
      ln = Math.max(ln + 1, hit.endLine + 1)
      continue
    }

    // Open statement (parseItems omits `line` on `open`)
    if (!fallback && /^open\b/.test(trimmed) && openIdx < openQueue.length) {
      let rendered = fmtMember(openQueue[openIdx++], viewId)
      const trailing = splitTrailingComment(raw, '//').comment
      if (trailing) {
        const body = trailing.replace(/^\/\/\/?\s*/, '')
        const meta = VIEW_META.get(viewId)!
        if ((viewId === 'python' || viewId === 'elixir') && /\s#\s*raw$/.test(rendered)) {
          rendered = body ? `${rendered} | ${body}` : rendered
        } else {
          rendered = `${rendered}  ${meta.comment}${body ? ` ${body}` : ''}`
        }
      }
      const viewLine = outLines.length + 1
      canonToView.set(ln, viewLine)
      outLines.push({ viewLine, canonLine: ln, text: rendered, tokens: tokenizeViewLine(rendered, viewId) })
      ln++
      continue
    }

    // Fallback: preserve line with comment prefix translated so edits with transient syntax errors stay readable
    const text = raw.replace(/\/\/(.*)$/, (_, rest) => `${VIEW_META.get(viewId)!.comment}${rest}`)
    const viewLine = outLines.length + 1
    canonToView.set(ln, viewLine)
    outLines.push({ viewLine, canonLine: ln, text, tokens: tokenizeViewLine(text, viewId) })
    ln++
  }

  return {
    id: viewId,
    text: outLines.map((l) => l.text).join('\n'),
    lines: outLines,
    canonToView,
    fallback,
  }
}
