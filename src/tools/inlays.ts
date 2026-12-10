// Synchronous bidirectional type-inlay analyzer for Disp.
// Powers BOTH live CodeMirror inline type hints in the playground AND the
// multi-style screenshot exporter from one shared source of truth.
//
// Runs directly on `tokenize` + `parseItems` (zero WASM worker round-trip, <1ms).

import { tokenize, parseItems, isListLiteral, type Expr, type Param, type RecMember, type Tok } from '../parse.js'
import { spanOf, type Span } from '../core/ir.js'
import { SUGAR_PREFIX } from '../elab/sugar-names.js'

export interface TypeInlay {
  /** Exact 0-based UTF-16 character offset in `source` where the hint attaches. */
  pos: number
  /** 1-based line number. */
  line: number
  /** 1-based column number (right after the annotated token). */
  col: number
  /** Formatted hint text, e.g. `: A -> C`. */
  text: string
  /** Hint category (reserved for future kinds). */
  kind: 'type'
}

interface TypeAlias {
  params: string[]
  body: Expr
}

interface VariantDef {
  enumName: string
  typeParams: string[]
  tag: string
  fieldTypes: (Expr | null)[]
}

const bare = (name: string): string =>
  name.startsWith(SUGAR_PREFIX) ? name.slice(SUGAR_PREFIX.length) : name

const MAX_HINT_LEN = 44

const v = (name: string): Expr => ({ tag: 'var', name })
const ap = (f: Expr, x: Expr): Expr => ({ tag: 'app', f, x })

// Built-in stdlib aliases & variant constructors so buffers using `open use "../std.disp"`
// get full inference without waiting for the WASM worker.
const STD_ALIASES: Record<string, TypeAlias> = {
  Not: { params: ['A'], body: { tag: 'binder', params: [{ name: null, type: v('A') }], body: v('Empty') } }
}

const STD_VARIANTS: VariantDef[] = [
  { enumName: 'Either', typeParams: ['L', 'R'], tag: 'Left', fieldTypes: [v('L')] },
  { enumName: 'Either', typeParams: ['L', 'R'], tag: 'Right', fieldTypes: [v('R')] },
  { enumName: 'Option', typeParams: ['A'], tag: 'None', fieldTypes: [] },
  { enumName: 'Option', typeParams: ['A'], tag: 'Some', fieldTypes: [v('A')] },
  { enumName: 'Result', typeParams: ['T', 'E'], tag: 'Ok', fieldTypes: [v('T')] },
  { enumName: 'Result', typeParams: ['T', 'E'], tag: 'Err', fieldTypes: [v('E')] }
]

const STD_VALUE_TYPES: Record<string, Expr> = {
  true: v('Bool'),
  false: v('Bool'),
  t: v('Unit'),
  Nat: v('Type'),
  Bool: v('Type'),
  Unit: v('Type'),
  Empty: v('Type')
}

// ──────────────────────────── source offsets ──────────────────────────────

function buildLineStarts(src: string): number[] {
  const starts = [0]
  for (let i = 0; i < src.length; i++) {
    if (src.charCodeAt(i) === 10) starts.push(i + 1)
  }
  return starts
}

function spanOffsets(lineStarts: number[], sp: Span): { from: number; to: number } {
  const from = (lineStarts[sp.line - 1] ?? 0) + (sp.col - 1)
  const to = (lineStarts[sp.endLine - 1] ?? 0) + (sp.endCol - 1)
  return { from, to }
}

interface TokSpan {
  tok: Tok
  from: number
  to: number
  line: number
  endCol: number
}

function indexTokens(src: string, lineStarts: number[]): TokSpan[] {
  const toks = tokenize(src)
  const out: TokSpan[] = []
  for (const tok of toks) {
    if (tok.t === 'nl' || tok.t === 'eof') continue
    const sp = spanOf(tok)
    if (!sp) continue
    const { from, to } = spanOffsets(lineStarts, sp)
    out.push({ tok, from, to, line: sp.endLine, endCol: sp.endCol })
  }
  return out
}

function findTokIndexAt(toks: TokSpan[], offset: number): number {
  let lo = 0
  let hi = toks.length - 1
  while (lo <= hi) {
    const mid = (lo + hi) >> 1
    if (toks[mid].from < offset) lo = mid + 1
    else if (toks[mid].from > offset) hi = mid - 1
    else return mid
  }
  return lo < toks.length ? lo : -1
}

const isPunct = (t: TokSpan | undefined, p: string): boolean =>
  t != null && t.tok.t === 'punct' && t.tok.v === p

const isId = (t: TokSpan | undefined, name?: string): boolean =>
  t != null && t.tok.t === 'id' && (name === undefined || t.tok.v === name)

// ──────────────────────────── AST helpers ─────────────────────────────────

function peelApp(e: Expr): { head: Expr; args: Expr[] } {
  const args: Expr[] = []
  let cur = e
  while (cur.tag === 'app') {
    args.unshift(cur.x)
    cur = cur.f
  }
  return { head: cur, args }
}

function substExpr(e: Expr, env: Map<string, Expr>): Expr {
  if (env.size === 0) return e
  switch (e.tag) {
    case 'var': {
      const name = bare(e.name)
      return env.get(name) ?? e
    }
    case 'app':
      return { tag: 'app', f: substExpr(e.f, env), x: substExpr(e.x, env) }
    case 'binder': {
      const next = new Map(env)
      for (const p of e.params) if (p.name) next.delete(p.name)
      return {
        ...e,
        params: e.params.map((p) => ({
          ...p,
          type: p.type ? substExpr(p.type, env) : null,
          doc: p.doc ? substExpr(p.doc, env) : p.doc
        })),
        body: substExpr(e.body, next)
      }
    }
    case 'ann':
      return { ...e, expr: substExpr(e.expr, env), type: substExpr(e.type, env) }
    case 'proj':
      return { tag: 'proj', target: substExpr(e.target, env), field: e.field }
    case 'path':
      return {
        tag: 'path',
        lhs: substExpr(e.lhs, env),
        rhs: substExpr(e.rhs, env),
        ...(e.type ? { type: substExpr(e.type, env) } : {})
      }
    case 'recValue':
      return {
        ...e,
        fields: e.fields.map((f) => ({ ...f, value: substExpr(f.value, env) }))
      }
    default:
      return e
  }
}

function isImplicitWrap(e: Expr): e is Extract<Expr, { tag: 'app' }> & { x: Extract<Expr, { tag: 'binder' }> } {
  return (
    e.tag === 'app' &&
    e.f.tag === 'var' &&
    bare(e.f.name) === 'Implicit' &&
    e.x.tag === 'binder' &&
    !!e.x.fat
  )
}

function isTypeSort(e: Expr | null | undefined): boolean {
  if (!e) return false
  if (e.tag === 'var') {
    const n = bare(e.name)
    return n === 'Type' || n === 'Type_0' || n === 'Type_1' || n === 'Type_2' || n === 'TypeVal'
  }
  return false
}

function returnsType(ty: Expr | null | undefined): boolean {
  let cur = ty ?? null
  while (cur) {
    if (isImplicitWrap(cur)) {
      cur = cur.x.body
      continue
    }
    if (cur.tag === 'binder' && !cur.fat) {
      cur = cur.body
      continue
    }
    return isTypeSort(cur)
  }
  return false
}

// ──────────────────────────── type formatter ──────────────────────────────

// Precedence: 0 = arrow/path (loosest), 1 = sum (+), 2 = prod (*), 3 = app/atom (tightest)
function formatTypeInner(ty: Expr, prec: number): string {
  if (isImplicitWrap(ty)) {
    const names: string[] = []
    let cur: Expr = ty
    while (isImplicitWrap(cur)) {
      for (const p of cur.x.params) if (p.name) names.push(p.name)
      cur = cur.x.body
    }
    const s = `[${names.join(', ')}] -> ${formatTypeInner(cur, 0)}`
    return prec > 0 ? `(${s})` : s
  }
  switch (ty.tag) {
    case 'var':
      return bare(ty.name)
    case 'leaf':
      return 't'
    case 'num':
      return String(ty.value)
    case 'str':
      return JSON.stringify(ty.value)
    case 'proj':
      return `${formatTypeInner(ty.target, 3)}.${ty.field}`
    case 'ann':
      return formatTypeInner(ty.type, prec)
    case 'path': {
      const s = `${formatTypeInner(ty.lhs, 1)} <-> ${formatTypeInner(ty.rhs, 1)}`
      return prec > 0 ? `(${s})` : s
    }
    case 'binder': {
      if (ty.fat) return '...'
      let s = ''
      const params = ty.params
      const allUnnamed = params.every((p) => p.name == null)
      if (allUnnamed && params.length === 1 && params[0].type) {
        s = `${formatTypeInner(params[0].type, 1)} -> ${formatTypeInner(ty.body, 0)}`
      } else {
        const parts = params.map((p) => {
          const t = p.type ? formatTypeInner(p.type, 0) : '_'
          return p.name ? `${p.name} : ${t}` : t
        })
        s = `{${parts.join(', ')}} -> ${formatTypeInner(ty.body, 0)}`
      }
      return prec > 0 ? `(${s})` : s
    }
    case 'app': {
      const { head, args } = peelApp(ty)
      if (head.tag === 'var') {
        const hd = bare(head.name)
        if (hd === 'Pair' && args.length === 2) {
          const s = `${formatTypeInner(args[0], 3)} * ${formatTypeInner(args[1], 2)}`
          return prec > 2 ? `(${s})` : s
        }
        if (hd === 'Either' && args.length === 2) {
          const s = `${formatTypeInner(args[0], 2)} + ${formatTypeInner(args[1], 1)}`
          return prec > 1 ? `(${s})` : s
        }
        if (hd === 'Fn' && args.length === 2) {
          const s = `${formatTypeInner(args[0], 1)} -> ${formatTypeInner(args[1], 0)}`
          return prec > 0 ? `(${s})` : s
        }
        if ((hd === 'EffectFn' || hd === 'EffectPi') && args.length === 1 && args[0].tag === 'recValue') {
          const tagF = args[0].fields.find((f) => f.name === 'tag')?.value
          const retF = args[0].fields.find((f) => f.name === 'ret')?.value
          if (tagF?.tag === 'str' && retF) return `${tagF.value}(${formatTypeInner(retF, 0)})`
        }
        return `${hd}(${args.map((a) => formatTypeInner(a, 0)).join(', ')})`
      }
      return `${formatTypeInner(head, 3)}(${args.map((a) => formatTypeInner(a, 0)).join(', ')})`
    }
    default:
      return ''
  }
}

export function formatType(ty: Expr): string | null {
  const s = formatTypeInner(ty, 0).trim()
  if (!s || s.length > MAX_HINT_LEN) return null
  if (s.includes('@sugar:') || s.includes('__') || s.includes('...')) return null
  return s
}

// ──────────────────────────── analyzer ────────────────────────────────────

interface AnalyzerCtx {
  toks: TokSpan[]
  lineStarts: number[]
  aliases: Map<string, TypeAlias>
  topTypes: Map<string, Expr>
  variants: VariantDef[]
  hints: Map<number, TypeInlay>
}

function addHint(ctx: AnalyzerCtx, tok: TokSpan, ty: Expr | null | undefined) {
  if (!ty) return
  if (ctx.hints.has(tok.to)) return
  const formatted = formatType(ty)
  if (!formatted) return
  ctx.hints.set(tok.to, {
    pos: tok.to,
    line: tok.line,
    col: tok.endCol,
    text: `: ${formatted}`,
    kind: 'type'
  })
}

/// Unfold user/stdlib type aliases (bounded to avoid cycles).
function unfoldType(ctx: AnalyzerCtx, ty: Expr, depth = 0): Expr {
  if (depth > 8) return ty
  if (ty.tag === 'var') {
    const al = ctx.aliases.get(bare(ty.name))
    if (al && al.params.length === 0) return unfoldType(ctx, al.body, depth + 1)
    return ty
  }
  if (ty.tag === 'app') {
    const { head, args } = peelApp(ty)
    if (head.tag === 'var') {
      const al = ctx.aliases.get(bare(head.name))
      if (al && al.params.length === args.length) {
        const sub = new Map<string, Expr>()
        for (let i = 0; i < al.params.length; i++) sub.set(al.params[i], args[i])
        return unfoldType(ctx, substExpr(al.body, sub), depth + 1)
      }
    }
  }
  return ty
}

/// Extract `{ in, out, ret }` from `EffectFn{ ... }` / `EffectPi{ ... }` (or positional form).
function asEffectType(ctx: AnalyzerCtx, ty: Expr): { dom: Expr; cod: Expr; ret: Expr | null } | null {
  const u = unfoldType(ctx, ty)
  if (u.tag !== 'app') return null
  const { head, args } = peelApp(u)
  if (head.tag !== 'var') return null
  const name = bare(head.name)
  if (name !== 'EffectFn' && name !== 'EffectPi') return null
  if (args.length === 1 && args[0].tag === 'recValue') {
    const fields = new Map(args[0].fields.map((f) => [f.name, f.value]))
    const inp = fields.get('in') ?? fields.get('A')
    const out = fields.get('out') ?? fields.get('B')
    const ret = fields.get('ret') ?? fields.get('R') ?? null
    if (inp && out) return { dom: inp, cod: out, ret }
  }
  if (args.length >= 3) {
    return { dom: args[1], cod: args[2], ret: args[6] ?? null }
  }
  return null
}

/// Extract `Pair(A, B)` / `A * B`.
function asPairType(ctx: AnalyzerCtx, ty: Expr): [Expr, Expr] | null {
  const u = unfoldType(ctx, ty)
  if (u.tag !== 'app') return null
  const { head, args } = peelApp(u)
  if (head.tag === 'var' && bare(head.name) === 'Pair' && args.length === 2) {
    return [args[0], args[1]]
  }
  return null
}

/// Extract `Path(T, a, b)` or `a <-> b` carrier type `T`.
function asPathCarrier(ctx: AnalyzerCtx, ty: Expr, env: Map<string, Expr>): Expr | null {
  const u = unfoldType(ctx, ty)
  if (u.tag === 'path') {
    if (u.type) return u.type
    return inferLocalPathCarrier(ctx, u.lhs, u.rhs, env)
  }
  if (u.tag === 'app') {
    const { head, args } = peelApp(u)
    if (head.tag === 'var' && bare(head.name) === 'Path' && args.length >= 1) return args[0]
  }
  return null
}

function inferLocalPathCarrier(ctx: AnalyzerCtx, lhs: Expr, rhs: Expr, env: Map<string, Expr>): Expr | null {
  if (lhs.tag === 'var' && env.has(bare(lhs.name))) return env.get(bare(lhs.name))!
  if (rhs.tag === 'var' && env.has(bare(rhs.name))) return env.get(bare(rhs.name))!
  return synthType(ctx, lhs, env) ?? synthType(ctx, rhs, env)
}

/// Unwrap one function parameter from a type expression (unfolding aliases & skipping Implicit).
function peelOneParam(
  ctx: AnalyzerCtx,
  ty: Expr,
  argExpr?: Expr,
  argTy?: Expr | null
): { paramName: string | null; dom: Expr; cod: Expr } | null {
  let cur = unfoldType(ctx, ty)
  const qvars = new Set<string>()
  while (isImplicitWrap(cur)) {
    for (const p of cur.x.params) if (p.name) qvars.add(p.name)
    cur = unfoldType(ctx, cur.x.body)
  }
  if (cur.tag === 'binder' && !cur.fat && cur.params.length > 0) {
    const p0 = cur.params[0]
    if (!p0.type) return null
    const rest: Expr = cur.params.length > 1 ? { ...cur, params: cur.params.slice(1) } : cur.body
    const sub = new Map<string, Expr>()
    if (argTy && qvars.size > 0) matchTypePattern(p0.type, argTy, qvars, sub)
    if (p0.name && argExpr) sub.set(p0.name, argExpr)
    return {
      paramName: p0.name,
      dom: substExpr(p0.type, sub),
      cod: substExpr(rest, sub)
    }
  }
  if (cur.tag === 'app') {
    const { head, args } = peelApp(cur)
    if (head.tag === 'var' && (bare(head.name) === 'Fn' || bare(head.name) === 'PartialFn') && args.length === 2) {
      const sub = new Map<string, Expr>()
      if (argTy && qvars.size > 0) matchTypePattern(args[0], argTy, qvars, sub)
      return { paramName: null, dom: substExpr(args[0], sub), cod: substExpr(args[1], sub) }
    }
  }
  return null
}

function matchTypePattern(pat: Expr, actual: Expr, qvars: Set<string>, out: Map<string, Expr>) {
  if (pat.tag === 'var') {
    const n = bare(pat.name)
    if (qvars.has(n) && !out.has(n)) out.set(n, actual)
    return
  }
  if (pat.tag === 'app' && actual.tag === 'app') {
    matchTypePattern(pat.f, actual.f, qvars, out)
    matchTypePattern(pat.x, actual.x, qvars, out)
    return
  }
  if (pat.tag === 'binder' && actual.tag === 'binder' && pat.params.length === actual.params.length) {
    for (let i = 0; i < pat.params.length; i++) {
      if (pat.params[i].type && actual.params[i].type) {
        matchTypePattern(pat.params[i].type!, actual.params[i].type!, qvars, out)
      }
    }
    matchTypePattern(pat.body, actual.body, qvars, out)
  }
}

/// Best-effort type synthesis for expressions (for `match` scrutinees, `let` bindings, `<->`).
function synthType(ctx: AnalyzerCtx, e: Expr, env: Map<string, Expr>): Expr | null {
  if (isListLiteral(e)) return v('List')
  switch (e.tag) {
    case 'var': {
      const name = bare(e.name)
      if (env.has(name)) return env.get(name)!
      if (ctx.topTypes.has(name)) return ctx.topTypes.get(name)!
      return STD_VALUE_TYPES[name] ?? null
    }
    case 'num':
      return v('Nat')
    case 'ann':
      return e.type
    case 'binder':
      return e.fat ? null : v('Type')
    case 'path':
      return v('Type')
    case 'proj': {
      if (e.field === 'fst' || e.field === 'snd') {
        const t = synthType(ctx, e.target, env)
        if (t) {
          const pr = asPairType(ctx, t)
          if (pr) return e.field === 'fst' ? pr[0] : pr[1]
        }
      }
      if (e.target.tag === 'var') {
        const qual = `${bare(e.target.name)}.${e.field}`
        if (ctx.topTypes.has(qual)) return ctx.topTypes.get(qual)!
      }
      return null
    }
    case 'app': {
      const { head, args } = peelApp(e)
      if (head.tag === 'var') {
        const hd = bare(head.name)
        if (hd === 'pair' && args.length === 2) {
          const t1 = synthType(ctx, args[0], env)
          const t2 = synthType(ctx, args[1], env)
          if (t1 && t2) return ap(ap(v('Pair'), t1), t2)
        }
        if (hd === 'tree_eq') return v('Bool')
      }
      let curTy = synthType(ctx, head, env)
      for (const arg of args) {
        if (!curTy) return null
        const argTy = synthType(ctx, arg, env)
        const step = peelOneParam(ctx, curTy, arg, argTy)
        if (!step) return null
        curTy = step.cod
      }
      return curTy
    }
    case 'if':
      return synthType(ctx, e.thenBody, env) ?? synthType(ctx, e.elseBody, env)
    default:
      return null
  }
}

/// Find variant binder types for `pat` given a scrutinee type `scrutTy`.
function variantFieldTypesFor(
  ctx: AnalyzerCtx,
  scrutTy: Expr | null,
  enumHint: string | undefined,
  tag: string
): (Expr | null)[] | null {
  if (!scrutTy) return null
  const u = unfoldType(ctx, scrutTy)
  const { head, args } = peelApp(u)
  const enumName = enumHint ?? (head.tag === 'var' ? bare(head.name) : null)
  const match = ctx.variants.find((vd) => vd.tag === tag && (!enumName || vd.enumName === enumName))
  if (!match) return null
  const sub = new Map<string, Expr>()
  for (let i = 0; i < match.typeParams.length && i < args.length; i++) {
    sub.set(match.typeParams[i], args[i])
  }
  return match.fieldTypes.map((ft) => (ft ? substExpr(ft, sub) : null))
}

/// Push expected type into a variant constructor application like `Left(a)` / `Right(b)`.
function variantExpectedArgTypes(ctx: AnalyzerCtx, head: Expr, expected: Expr | null): (Expr | null)[] | null {
  if (!expected) return null
  let enumHint: string | undefined
  let tag: string | null = null
  if (head.tag === 'var') tag = bare(head.name)
  else if (head.tag === 'proj' && head.target.tag === 'var') {
    enumHint = bare(head.target.name)
    tag = head.field
  }
  if (!tag) return null
  return variantFieldTypesFor(ctx, expected, enumHint, tag)
}

// ──────────────────────────── token locators ──────────────────────────────

/// Emit `: Type` after the last name inside an unannotated `[A, B, C] -> ...` bracket binder.
function annotateImplicitBrackets(ctx: AnalyzerCtx, ty: Expr) {
  let cur: Expr | null = ty
  while (cur) {
    if (isImplicitWrap(cur)) {
      const sp = spanOf(cur)
      if (sp) {
        const { from } = spanOffsets(ctx.lineStarts, sp)
        const idx = findTokIndexAt(ctx.toks, from)
        if (idx >= 0 && isPunct(ctx.toks[idx], '[')) {
          let k = idx + 1
          let hasColon = false
          let lastId: TokSpan | null = null
          while (k < ctx.toks.length && !isPunct(ctx.toks[k], ']')) {
            if (isPunct(ctx.toks[k], ':')) hasColon = true
            else if (ctx.toks[k].tok.t === 'id' && !hasColon) lastId = ctx.toks[k]
            k++
          }
          if (!hasColon && lastId) addHint(ctx, lastId, v('Type'))
        }
      }
      // Advance past all nested wrappers emitted by this single `[A, B, C] -> ...` bracket
      let inner: Expr = cur
      while (isImplicitWrap(inner)) inner = inner.x.body
      cur = inner
      continue
    }
    if (cur.tag === 'binder' && !cur.fat) {
      for (const p of cur.params) if (p.type) annotateImplicitBrackets(ctx, p.type)
      cur = cur.body
      continue
    }
    break
  }
}

/// Locate the `{` ... `}` parameter tokens of a user-written fat lambda.
function findFatBinderParamTokens(
  ctx: AnalyzerCtx,
  lam: Extract<Expr, { tag: 'binder' }>
): (TokSpan | null)[] | null {
  const sp = spanOf(lam)
  if (!sp) return null // synthetic `:=>` wrapper has no source `{ ... } =>`
  const { from } = spanOffsets(ctx.lineStarts, sp)
  const openIdx = findTokIndexAt(ctx.toks, from)
  if (openIdx < 0 || !isPunct(ctx.toks[openIdx], '{')) return null
  const out: (TokSpan | null)[] = []
  let k = openIdx + 1
  let depth = 0
  let pIdx = 0
  while (k < ctx.toks.length && pIdx < lam.params.length) {
    const tk = ctx.toks[k]
    if (isPunct(tk, '}') && depth === 0) break
    if (isPunct(tk, '(') || isPunct(tk, 'call(') || isPunct(tk, '{') || isPunct(tk, '[') || isPunct(tk, 'idx[')) {
      depth++
      k++
      continue
    }
    if (isPunct(tk, ')') || isPunct(tk, '}') || isPunct(tk, ']')) {
      depth--
      k++
      continue
    }
    if (depth === 0) {
      const p = lam.params[pIdx]
      const expectedName = p.name ?? '_'
      if (isId(tk, expectedName)) {
        const alreadyTyped = p.type != null || isPunct(ctx.toks[k + 1], ':')
        out.push(alreadyTyped || p.name == null || p.name.startsWith('_') ? null : tk)
        pIdx++
        // skip to next top-level `,` or `}`
        k++
        while (k < ctx.toks.length) {
          const t2 = ctx.toks[k]
          if (depth === 0 && (isPunct(t2, ',') || isPunct(t2, '}'))) break
          if (isPunct(t2, '(') || isPunct(t2, 'call(') || isPunct(t2, '{') || isPunct(t2, '[') || isPunct(t2, 'idx[')) depth++
          else if (isPunct(t2, ')') || isPunct(t2, '}') || isPunct(t2, ']')) depth--
          k++
        }
        if (isPunct(ctx.toks[k], ',')) k++
        continue
      }
    }
    k++
  }
  return out
}

/// Locate the pattern binder tokens for each arm of a `match` expression.
function findMatchArmBinderTokens(
  ctx: AnalyzerCtx,
  matchNode: Extract<Expr, { tag: 'match' }>
): (TokSpan | null)[][] | null {
  const sp = spanOf(matchNode)
  if (!sp) return null
  const { from, to } = spanOffsets(ctx.lineStarts, sp)
  let k = findTokIndexAt(ctx.toks, from)
  if (k < 0) return null
  // Advance to the `{` opening the arm block (ignoring `{` nested inside scrutinee)
  let depth = 0
  while (k < ctx.toks.length && ctx.toks[k].from < to) {
    const tk = ctx.toks[k]
    if (depth === 0 && isPunct(tk, '{')) break
    if (isPunct(tk, '(') || isPunct(tk, 'call(') || isPunct(tk, '[') || isPunct(tk, 'idx[')) depth++
    else if (isPunct(tk, ')') || isPunct(tk, ']')) depth--
    k++
  }
  if (k >= ctx.toks.length || !isPunct(ctx.toks[k], '{')) return null
  k++ // inside `{`

  const result: (TokSpan | null)[][] = []
  for (const arm of matchNode.arms) {
    const armToks: (TokSpan | null)[] = []
    // Skip separators `,` / `;`
    while (k < ctx.toks.length && (isPunct(ctx.toks[k], ',') || isPunct(ctx.toks[k], ';'))) k++
    // Match optional `Enum.` + `Pat`
    if (arm.enumType && isId(ctx.toks[k], arm.enumType) && isPunct(ctx.toks[k + 1], '.')) k += 2
    if (isId(ctx.toks[k], arm.pat)) k++
    if (isPunct(ctx.toks[k], 'call(')) {
      k++
      for (const b of arm.binders) {
        if (isId(ctx.toks[k], b)) {
          armToks.push(b.startsWith('_') ? null : ctx.toks[k])
          k++
        } else {
          armToks.push(null)
        }
        if (isPunct(ctx.toks[k], ',')) k++
      }
      if (isPunct(ctx.toks[k], ')')) k++
    } else {
      for (const b of arm.binders) {
        if (isId(ctx.toks[k], b)) {
          armToks.push(b.startsWith('_') ? null : ctx.toks[k])
          k++
        } else {
          armToks.push(null)
        }
      }
    }
    result.push(armToks)
    // Skip `=>` and arm body up to next arm at brace-depth 0
    if (isPunct(ctx.toks[k], '=>')) k++
    let bd = 0
    while (k < ctx.toks.length && ctx.toks[k].from < to) {
      const tk = ctx.toks[k]
      if (bd === 0 && (isPunct(tk, '}') || isPunct(tk, ',') || isPunct(tk, ';'))) {
        if (isPunct(tk, '}')) break
        k++
        break
      }
      if (isPunct(tk, '(') || isPunct(tk, 'call(') || isPunct(tk, '{') || isPunct(tk, '[') || isPunct(tk, 'idx[')) bd++
      else if (isPunct(tk, ')') || isPunct(tk, '}') || isPunct(tk, ']')) bd--
      // Also stop at next arm pattern `Pat ... =>` at depth 0
      if (bd === 0 && tk.tok.t === 'id') {
        let j = k + 1
        if (isPunct(ctx.toks[j], '.') && ctx.toks[j + 1]?.tok.t === 'id') j += 2
        if (isPunct(ctx.toks[j], 'call(')) {
          j++
          while (j < ctx.toks.length && !isPunct(ctx.toks[j], ')')) j++
          if (isPunct(ctx.toks[j], ')')) j++
        } else {
          while (j < ctx.toks.length && ctx.toks[j].tok.t === 'id') j++
        }
        if (isPunct(ctx.toks[j], '=>')) break
      }
      k++
    }
  }
  return result
}

/// Locate `name` right before `:= rhs` for an unannotated `let name := rhs` binding.
function findLetNameToken(ctx: AnalyzerCtx, rhs: Expr, name: string): TokSpan | null {
  const sp = spanOf(rhs)
  if (!sp) return null
  const { from } = spanOffsets(ctx.lineStarts, sp)
  const rhsIdx = findTokIndexAt(ctx.toks, from)
  if (rhsIdx >= 2 && isPunct(ctx.toks[rhsIdx - 1], ':=') && isId(ctx.toks[rhsIdx - 2], name)) {
    return ctx.toks[rhsIdx - 2]
  }
  return null
}

// ──────────────────────────── bidirectional walker ────────────────────────

function walkExpr(ctx: AnalyzerCtx, e: Expr, expected: Expr | null, env: Map<string, Expr>) {
  switch (e.tag) {
    case 'binder': {
      if (!e.fat) return
      const paramToks = findFatBinderParamTokens(ctx, e)
      const nextEnv = new Map(env)
      let curExp = expected

      for (let i = 0; i < e.params.length; i++) {
        const p = e.params[i]
        const pTok = paramToks ? paramToks[i] : null

        // Synthetic `:=>` param already carries its declared `doc` type from the signature
        if (p.doc && !paramToks) {
          if (p.name) nextEnv.set(p.name, p.doc)
          if (curExp) {
            const step = peelOneParam(ctx, curExp, p.name ? v(p.name) : undefined)
            if (step) curExp = step.cod
          }
          continue
        }

        if (p.type) {
          if (p.name) nextEnv.set(p.name, p.type)
          if (curExp) {
            const step = peelOneParam(ctx, curExp, p.name ? v(p.name) : undefined)
            if (step) curExp = step.cod
          }
          continue
        }

        let inferred: Expr | null = null
        if (curExp) {
          // 1. EffectFn / EffectPi capability parameter: `{decide}` gets `in -> out`
          const eff = asEffectType(ctx, curExp)
          if (eff) {
            inferred = { tag: 'binder', params: [{ name: null, type: eff.dom }], body: eff.cod }
            curExp = eff.ret
          } else {
            // 2. Path at a function type (funext): `{e} => ...` at `(A + B) -> C` gets `A + B`
            const carrier = asPathCarrier(ctx, curExp, nextEnv)
            if (carrier) {
              const step = peelOneParam(ctx, carrier, p.name ? v(p.name) : undefined)
              if (step) {
                inferred = step.dom
                curExp = ap(v('Path'), step.cod)
              }
            } else {
              // 3. Ordinary Pi / Fn / alias-to-Fn
              const step = peelOneParam(ctx, curExp, p.name ? v(p.name) : undefined)
              if (step) {
                inferred = step.dom
                curExp = step.cod
              }
            }
          }
        }

        if (inferred) {
          if (p.name) nextEnv.set(p.name, inferred)
          if (pTok) addHint(ctx, pTok, inferred)
        }
      }
      walkExpr(ctx, e.body, curExp, nextEnv)
      return
    }

    case 'app': {
      // Block `let x := rhs; body` is compiled as `({x} => body)(rhs)` when no explicit recValue
      if (e.f.tag === 'binder' && e.f.fat && e.f.params.length === 1 && !spanOf(e.f)) {
        const p = e.f.params[0]
        const rhsTy = p.type ?? synthType(ctx, e.x, env)
        walkExpr(ctx, e.x, p.type ?? null, env)
        if (!p.type && p.name && !p.name.startsWith('_') && rhsTy) {
          const nameTok = findLetNameToken(ctx, e.x, p.name)
          if (nameTok) addHint(ctx, nameTok, rhsTy)
        }
        const nextEnv = new Map(env)
        if (p.name && rhsTy) nextEnv.set(p.name, rhsTy)
        walkExpr(ctx, e.f.body, expected, nextEnv)
        return
      }

      const { head, args } = peelApp(e)

      // Pair construction `(e1, e2)` / `pair(e1, e2)`
      if (head.tag === 'var' && bare(head.name) === 'pair' && args.length === 2) {
        const pr = expected ? asPairType(ctx, expected) : null
        walkExpr(ctx, args[0], pr ? pr[0] : null, env)
        walkExpr(ctx, args[1], pr ? pr[1] : null, env)
        return
      }

      // `fix({self, x, ...} => body)`
      if (head.tag === 'var' && bare(head.name) === 'fix' && args.length === 1 && args[0].tag === 'binder' && args[0].fat) {
        const fixLam = args[0]
        const selfParam = fixLam.params[0]
        const nextEnv = new Map(env)
        if (selfParam?.name && expected) nextEnv.set(selfParam.name, expected)
        const restLam: Extract<Expr, { tag: 'binder' }> = { ...fixLam, params: fixLam.params.slice(1) }
        walkExpr(ctx, restLam, expected, nextEnv)
        return
      }

      // Variant constructor call (`Left(a)`, `Right(b)`, `Some(x)`, `Either.Left(a)`, ...)
      const vArgs = variantExpectedArgTypes(ctx, head, expected)
      if (vArgs && vArgs.length === args.length) {
        for (let i = 0; i < args.length; i++) walkExpr(ctx, args[i], vArgs[i], env)
        return
      }

      // General function call: push parameter types from `head`'s signature into arguments
      walkExpr(ctx, head, null, env)
      let fTy = synthType(ctx, head, env)
      for (const arg of args) {
        let argExp: Expr | null = null
        if (fTy) {
          const argSynth = synthType(ctx, arg, env)
          const step = peelOneParam(ctx, fTy, arg, argSynth)
          if (step) {
            argExp = step.dom
            fTy = step.cod
          } else {
            fTy = null
          }
        }
        walkExpr(ctx, arg, argExp, env)
      }
      return
    }

    case 'match': {
      walkExpr(ctx, e.cond, null, env)
      const scrutTy = synthType(ctx, e.cond, env)
      const armToks = findMatchArmBinderTokens(ctx, e)
      for (let i = 0; i < e.arms.length; i++) {
        const arm = e.arms[i]
        const fieldTys = variantFieldTypesFor(ctx, scrutTy, arm.enumType, arm.pat)
        const nextEnv = new Map(env)
        for (let j = 0; j < arm.binders.length; j++) {
          const bName = arm.binders[j]
          const bTy = fieldTys?.[j] ?? null
          if (bTy) {
            nextEnv.set(bName, bTy)
            const tok = armToks?.[i]?.[j]
            if (tok) addHint(ctx, tok, bTy)
          }
        }
        walkExpr(ctx, arm.body, expected, nextEnv)
      }
      return
    }

    case 'if': {
      walkExpr(ctx, e.cond, v('Bool'), env)
      walkExpr(ctx, e.thenBody, expected, env)
      walkExpr(ctx, e.elseBody, expected, env)
      return
    }

    case 'ann': {
      walkExpr(ctx, e.expr, e.type, env)
      return
    }

    case 'proj': {
      walkExpr(ctx, e.target, null, env)
      return
    }

    case 'recValue': {
      const nextEnv = new Map(env)
      if (e.members) {
        for (const m of e.members) {
          if (m.tag === 'let') {
            walkExpr(ctx, m.body, m.type, nextEnv)
            const ty = m.type ?? synthType(ctx, m.body, nextEnv)
            if (!m.type && ty && m.name && !m.name.startsWith('_')) {
              const nameTok = findLetNameToken(ctx, m.body, m.name)
              if (nameTok) addHint(ctx, nameTok, ty)
            }
            if (ty && m.name && !m.name.startsWith('__')) nextEnv.set(m.name, ty)
          } else if (m.tag === 'field' && m.value) {
            walkExpr(ctx, m.value, m.type, nextEnv)
            const ty = m.type ?? synthType(ctx, m.value, nextEnv)
            if (ty && m.name) nextEnv.set(m.name, ty)
          }
        }
      } else {
        for (const f of e.fields) walkExpr(ctx, f.value, f.type, nextEnv)
      }
      if (e.trailing) walkExpr(ctx, e.trailing, expected, nextEnv)
      return
    }

    default:
      return
  }
}

// ──────────────────────────── entry point ─────────────────────────────────

function collectTopLevel(items: RecMember[], ctx: AnalyzerCtx) {
  for (const it of items) {
    if (it.tag === 'field') {
      const sig = it.type ?? it.docType ?? null
      if (sig && it.name) ctx.topTypes.set(it.name, sig)

      // Collect `data` / `enum` variant metadata emitted by the parser
      if (it.enumVariant) {
        const typeParams: string[] = []
        let cur = sig
        while (cur && isImplicitWrap(cur)) {
          for (const p of cur.x.params) if (p.name) typeParams.push(p.name)
          cur = cur.x.body
        }
        ctx.variants.push({
          enumName: it.enumVariant.enumType,
          typeParams,
          tag: it.enumVariant.tag,
          fieldTypes: it.enumVariant.fieldTypes
        })
      }

      // Collect type aliases (`Not : {A : Type} -> Type :=> A -> Empty`, `Puzzle2 : Type_1 := ...`, `Classical : ...`)
      if (it.value && it.name && returnsType(sig)) {
        const params: string[] = []
        let body: Expr = it.value
        while (body.tag === 'binder' && body.fat) {
          for (const p of body.params) if (p.name) params.push(p.name)
          body = body.body
        }
        ctx.aliases.set(it.name, { params, body })
      }
    } else if (it.tag === 'export' && it.expr.tag === 'app') {
      // Collect `export Enum.new/idx/with_tags/poly/poly_rec("Name", {A, B} => [Enum.fix({Self} =>)] < Tag : [A], ... >)`
      const { head, args } = peelApp(it.expr)
      if (head.tag === 'proj' && head.target.tag === 'var' && head.target.name === 'Enum') {
        const isWithTags = head.field === 'with_tags'
        const nameArg = isWithTags ? args[1] : args[0]
        const specArg = isWithTags ? args[2] : args[1]
        if (nameArg?.tag === 'str' && specArg) {
          const typeParams: string[] = []
          let sum = specArg
          if (sum.tag === 'binder' && sum.fat) {
            for (const p of sum.params) if (p.name) typeParams.push(p.name)
            sum = sum.body
          }
          if (sum.tag === 'app') {
            const inner = peelApp(sum)
            if (inner.head.tag === 'proj' && inner.head.target.tag === 'var' && inner.head.target.name === 'Enum' && inner.head.field === 'fix' && inner.args[0]) {
              sum = inner.args[0]
              if (sum.tag === 'binder' && sum.fat) sum = sum.body
            }
          }
          if (sum.tag === 'sumType') {
            for (const vr of sum.variants) {
              ctx.variants.push({
                enumName: nameArg.value,
                typeParams,
                tag: vr.name,
                fieldTypes: vr.types ?? (vr.type ? [vr.type] : [])
              })
            }
          }
        }
      }
    }
  }
}

/// Compute all inferred inline type hints for a Disp source buffer.
/// Returns `null` if the buffer currently has a syntax error (so live editors can keep previous hints).
export function computeTypeInlays(source: string): TypeInlay[] | null {
  let items: RecMember[]
  let lineStarts: number[]
  let toks: TokSpan[]
  try {
    items = parseItems(source)
    lineStarts = buildLineStarts(source)
    toks = indexTokens(source, lineStarts)
  } catch {
    return null
  }

  const ctx: AnalyzerCtx = {
    toks,
    lineStarts,
    aliases: new Map(Object.entries(STD_ALIASES)),
    topTypes: new Map(),
    variants: [...STD_VARIANTS],
    hints: new Map()
  }

  collectTopLevel(items, ctx)

  for (const it of items) {
    if (it.tag === 'test') {
      walkExpr(ctx, it.lhs, null, new Map())
      walkExpr(ctx, it.rhs, null, new Map())
      continue
    }
    if (it.tag !== 'field' || !it.value) continue
    if (it.recordField?.generated || it.enumVariant) continue
    const sig = it.type ?? it.docType ?? null
    if (sig) annotateImplicitBrackets(ctx, sig)
    walkExpr(ctx, it.value, sig, new Map())
    // Infer type for unannotated top-level value bindings (`x := expr` / `let x := expr`)
    if (!sig && it.name && !it.name.startsWith('_') && it.line != null) {
      const inferred = synthType(ctx, it.value, new Map())
      if (inferred) {
        ctx.topTypes.set(it.name, inferred)
        const lineStart = ctx.lineStarts[it.line - 1] ?? 0
        const startIdx = findTokIndexAt(ctx.toks, lineStart)
        if (startIdx >= 0) {
          for (let k = startIdx; k < ctx.toks.length && ctx.toks[k].line === it.line; k++) {
            if (isId(ctx.toks[k], it.name) && isPunct(ctx.toks[k + 1], ':=')) {
              addHint(ctx, ctx.toks[k], inferred)
              break
            }
          }
        }
      }
    }
  }

  return [...ctx.hints.values()].sort((a, b) => a.pos - b.pos)
}
