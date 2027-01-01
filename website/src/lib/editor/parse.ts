// Surface grammar for Disp. Documented in SYNTAX.typ; this file
// implements it with a tiny parser-combinator library.
//
// Sections:
//   1. Tokens + tokenizer
//   2. AST types
//   3. Parser combinators
//   4. Grammar productions

import { type Span, attachSpan, spanOf } from "./spans.ts"
import { sugarVarName } from "./sugar-names.ts"

// ───────────────────────────── 1. Tokens ─────────────────────────────────

// Every token carries the 1-based source line it starts on (`line`), stamped by
// tokenize — the runner uses it to report which test equation failed. Full
// `{ line, col, endLine, endCol, source? }` spans are attached out-of-band via
// `attachSpan` so `Tok` structural equality stays unchanged.
export type Tok = (
  | { t: "id"; v: string }
  | { t: "num"; v: number }
  | { t: "punct"; v: string }
  | { t: "kw"; v: string }
  | { t: "leaf" }
  | { t: "str"; v: string }
  | { t: "nl" }
  | { t: "eof" }
) & { line?: number }

// `let` and `test` are NOT keywords: `let` is a library request decorator (surface.disp)
// consumed through the decorated-declaration grammar, and `test` is the prelude
// identity prefixing the equation item `lhs = rhs`. The parser knows them only as
// identifiers (plus the braced `let` member, the lexical binding form).
const KEYWORDS = new Set(["use", "open", "match", "if", "then", "else"])
// Order matters: longer punctuation first so ":=" isn't chopped into ":" "=".
// `<`/`>` are the sum-type-literal delimiters (`< Tag : T, … >`). They are single
// chars with no multi-char punctuation built on them, and `->`/`=>`/`→` are
// matched first, so a bare `>` never steals an arrow's tail.
const PUNCT = ["#", "@", ":=>", ":=", "::", "<->[", "<->", "...", "==", "!=", "<=", ">=", "&&", "||", "|>", "++", "--", "|", "=>", "->", "<-", "→", "*", "+", "-", "!", "?", ".", ",", ";", "(", ")", "=", ":", "{", "}", "[", "]", "<", ">"] as const
const IDENT_HEAD = /[A-Za-z_]/
const IDENT_TAIL = /[A-Za-z0-9_']/

export function tokenize(src: string, sourcePath?: string): Tok[] {
  const toks: Tok[] = []
  let i = 0
  let line = 1
  let lineStart = 0
  const push = (tok: Tok, startLine: number, startCol: number, endLine: number, endCol: number) => {
    tok.line = startLine
    attachSpan(tok, sourcePath
      ? { line: startLine, col: startCol, endLine, endCol, source: sourcePath }
      : { line: startLine, col: startCol, endLine, endCol })
    toks.push(tok)
  }
  while (i < src.length) {
    const c = src[i]
    const col = i - lineStart + 1
    // Newlines are significant (SEMI/COMMA separator). The nl token belongs to
    // the line it terminates.
    if (c === "\n") { push({ t: "nl" }, line, col, line, col + 1); line++; i++; lineStart = i; continue }
    if (/[ \t\r]/.test(c)) { i++; continue }
    // Line comment: //
    if (c === "/" && i + 1 < src.length && src[i + 1] === "/") {
      while (i < src.length && src[i] !== "\n") i++
      continue
    }
    // Block comment: /* */ (count the newlines it spans)
    if (c === "/" && i + 1 < src.length && src[i + 1] === "*") {
      i += 2
      while (i + 1 < src.length && !(src[i] === "*" && src[i + 1] === "/")) {
        if (src[i] === "\n") { line++; lineStart = i + 1 }
        i++
      }
      if (i + 1 >= src.length) throw new Error(`tokenize: unterminated block comment`)
      i += 2; continue
    }
    if (c === '"') {
      const startLine = line
      const j = src.indexOf('"', i + 1)
      if (j < 0) throw new Error(`tokenize: unterminated string at offset ${i}`)
      for (let k = i + 1; k < j; k++) if (src[k] === "\n") { line++; lineStart = k + 1 }
      push({ t: "str", v: src.slice(i + 1, j) }, startLine, col, line, (j + 1) - lineStart + 1)
      i = j + 1; continue
    }
    // Character literal: 'a', '\n', '\t', '\r', '\\', '\'', '"', '\0' → Nat codepoint.
    // Safe alongside primed identifiers (`x'`) because IDENT_HEAD does not include `'`.
    if (c === "'") {
      let cp: number
      let endIdx: number
      if (i + 2 < src.length && src[i + 1] === "\\" && i + 3 < src.length && src[i + 3] === "'") {
        const esc = src[i + 2]
        cp = esc === "n" ? 10 : esc === "t" ? 9 : esc === "r" ? 13
          : esc === "\\" ? 92 : esc === "'" ? 39 : esc === '"' ? 34
          : esc === "0" ? 0 : esc.codePointAt(0)!
        endIdx = i + 4
      } else if (i + 2 < src.length && src[i + 1] !== "'" && src[i + 1] !== "\n" && src[i + 2] === "'") {
        cp = src.codePointAt(i + 1)!
        endIdx = i + 3
      } else {
        throw new Error(`tokenize: invalid character literal at line ${line}, col ${col}`)
      }
      push({ t: "num", v: cp }, line, col, line, endIdx - lineStart + 1)
      i = endIdx; continue
    }
    if (c === "△") { push({ t: "leaf" }, line, col, line, col + 1); i++; continue }
    // Bare `t` (not followed by an ident char) is the leaf; otherwise an ident.
    if (c === "t" && !(i + 1 < src.length && IDENT_TAIL.test(src[i + 1]))) {
      push({ t: "leaf" }, line, col, line, col + 1); i++; continue
    }
    if (/[0-9]/.test(c)) {
      let j = i + 1
      while (j < src.length && /[0-9]/.test(src[j])) j++
      push({ t: "num", v: Number(src.slice(i, j)) }, line, col, line, j - lineStart + 1)
      i = j; continue
    }
    // A '[' glued to an identifier/close-delimiter is postfix INDEXING, not an
    // array literal ('xs[2]' vs 'f [1, 2]' — whitespace decides).
    if (c === "[" && i > 0 && /[A-Za-z0-9_')\]"]/.test(src[i - 1])) { push({ t: "punct", v: "idx[" }, line, col, line, col + 1); i++; continue }
    // A '(' glued to an expression is a CALL argument list ('f(a, b)', 'x.f(a)').
    // Application has no other spelling: 'f (a)' with a space is a parse error.
    if (c === "(" && i > 0 && /[A-Za-z0-9_')\]}"△]/.test(src[i - 1])) { push({ t: "punct", v: "call(" }, line, col, line, col + 1); i++; continue }
    const p = PUNCT.find(p => src.startsWith(p, i))
    if (p) { push({ t: "punct", v: p }, line, col, line, col + p.length); i += p.length; continue }
    if (IDENT_HEAD.test(c)) {
      let j = i + 1
      while (j < src.length && IDENT_TAIL.test(src[j])) j++
      const word = src.slice(i, j)
      push(KEYWORDS.has(word) ? { t: "kw", v: word } : { t: "id", v: word }, line, col, line, j - lineStart + 1)
      i = j; continue
    }
    throw new Error(`tokenize: unexpected ${JSON.stringify(c)} at offset ${i}`)
  }
  const eofCol = i - lineStart + 1
  push({ t: "eof" }, line, eofCol, line, eofCol)
  return toks
}

/// Compute the merged source span covering consumed tokens `[start, end)`.
function spanBetween(ts: Tok[], start: Pos, end: Pos): Span | undefined {
  let a = start
  while (a < end && ts[a]?.t === "nl") a++
  if (a >= end) a = start
  let b = Math.min(end, ts.length) - 1
  while (b > a && (ts[b]?.t === "nl" || ts[b]?.t === "eof")) b--
  const s = spanOf(ts[a]), e = spanOf(ts[b])
  if (!s) return undefined
  if (!e) return s
  return s.source
    ? { line: s.line, col: s.col, endLine: e.endLine, endCol: e.endCol, source: s.source }
    : { line: s.line, col: s.col, endLine: e.endLine, endCol: e.endCol }
}

/// Extend an existing node's start span through the last token before `end`.
function extendSpan(startNode: object, ts: Tok[], end: Pos): Span | undefined {
  const s = spanOf(startNode)
  if (!s) return undefined
  let b = Math.min(end, ts.length) - 1
  while (b >= 0 && (ts[b]?.t === "nl" || ts[b]?.t === "eof")) b--
  const e = b >= 0 ? spanOf(ts[b]) : undefined
  if (!e) return s
  return s.source
    ? { line: s.line, col: s.col, endLine: e.endLine, endCol: e.endCol, source: s.source }
    : { line: s.line, col: s.col, endLine: e.endLine, endCol: e.endCol }
}

// First non-newline token's line at/after `i` — the line an item starts on.
export function tokLine(ts: Tok[], i: number): number | undefined {
  for (let k = i; k < ts.length; k++) if (ts[k].t !== "nl") return ts[k].line
  return ts[ts.length - 1]?.line
}

// Last consumed token's line BEFORE `pos` (skipping newlines) — the line an
// item ends on. `pos` is a parser's resume position, i.e. first unconsumed.
export function endTokLine(ts: Tok[], pos: number): number | undefined {
  for (let k = Math.min(pos, ts.length) - 1; k >= 0; k--)
    if (ts[k].t !== "nl" && ts[k].t !== "eof") return ts[k].line
  return undefined
}

// ──────────────────────────── 2. AST types ───────────────────────────────

export type Expr =
  | { tag: "leaf" }
  | { tag: "num"; value: number }
  | { tag: "str"; value: string }
  | { tag: "var"; name: string }
  | { tag: "hole" }
  | { tag: "app"; f: Expr; x: Expr }
  | { tag: "binder"; params: Param[]; body: Expr; fat?: boolean } // fat: {x} => body (value lambda); thin -> is the Pi/type form
  | { tag: "index"; target: Expr; index: Expr } // xs[k] — list indexing (fst∘snd^k; computed k runs idx)
  | { tag: "ann"; expr: Expr; type: Expr; letName?: string; isRec?: boolean }
  | { tag: "proj"; target: Expr; field: string }
  | { tag: "recType"; fields: TypedField[] }
  // `< Tag1 : T1, Tag2, … >` — the coproduct (sum) type literal; the DUAL of
  // recType. Desugars (compile.ts) to `Coproduct [pair "Tag1" [T1], pair "Tag2" []]`.
  | { tag: "sumType"; variants: SumVariant[] }
  | { tag: "recValue"; fields: NamedField[]; members?: RecMember[]; trailing?: Expr }
  | { tag: "use"; path: string; raw?: boolean }
  // `if c then a else b` — the boolean conditional. Desugars to `cond` (a
  // select-then-apply over the Scott Bool, closure-wrapped per arm). The old
  // boolean-match surface (`match c { true => a; false => b }`, or the pre-rename
  // TT/FF spelling) was removed in favour of this; coproduct `match` (the §2.6
  // cut) desugars in compile.ts, where arm bodies are closed over their free
  // vars the way `if` branches are.
  | { tag: "if"; cond: Expr; thenBody: Expr; elseBody: Expr }
  | { tag: "match"; cond: Expr; arms: Arm[]; matcher?: Expr; ifLet?: boolean }
  | { tag: "path"; lhs: Expr; rhs: Expr; type?: Expr }
  | { tag: "try"; expr: Expr } // `e?` — Rust-style short-circuiting unwrap via `.and_then`

// A binder parameter. `default` (a `:= expr` suffix) is the named-argument
// fallback: when a function declared `{x : A, y : B := d} -> …` is *named-called*
// `f { x := a }`, the omitted `y` falls back to `d`. The default is metadata for
// callers only — a plain (positional) compilation of the binder ignores it
// (the lambda is `{x} -> {y} -> …`); see compile.ts § named-argument resolution.
// `doc`: the parameter's type from a `::` annotation bound through `:=>`. It never
// compiles; field resolution reads it to pick between same-named record fields.
export type Param = { name: string | null; type: Expr | null; default?: Expr | null; doc?: Expr | null }
export type TypedField = { name: string; type: Expr | null; value?: Expr | null }
// A coproduct variant: `Tag : T` (single-arg, `type` set) or `Tag` (nullary, null).
// `Tag : T` is one payload slot; `Tag : [A, B]` is a POSITIONAL slot list (types
// carries them, type stays null); `Tag` is nullary. Multi-slot variants are what
// recursive/parameterized declarations need (`cons : [A, Rec]`).
export type SumVariant = { name: string; type: Expr | null; types?: Expr[] }
export type NamedField = { name: string; type: Expr | null; value: Expr; faced?: boolean; keyExpr?: Expr }

export type EnumVariantMeta = { enumType: string; tag: string; fieldTypes: (Expr | null)[] }

// Unified record body member — shared by file bodies and inline { ... } recValues.
// "field" (name := expr) is exported; "let" is private; "test"/"open" are side-effects.
export type RecMember =
  | { tag: "field"; name: string; type: Expr | null; docType?: Expr; value: Expr | null; proof?: Expr; pun?: boolean; head?: Expr; line?: number; endLine?: number; isRaw?: boolean; isRec?: boolean; isMutual?: boolean; recordField?: { type: string; field: string; fieldType: Expr | null; generated?: boolean }; enumVariant?: EnumVariantMeta }
  | { tag: "let"; name: string; type: Expr | null; body: Expr; isRaw?: boolean; isRec?: boolean }
  | { tag: "bind"; name: string; expr: Expr; isRaw?: boolean }
  | { tag: "test"; lhs: Expr; rhs: Expr; line?: number; endLine?: number; isRaw?: boolean }
  | { tag: "open"; expr: Expr; isRaw?: boolean }
  | { tag: "export"; expr: Expr; line?: number; endLine?: number; isRaw?: boolean }
// A "field" is a DECLARATION: `head? NAME (: T)? (:= v)?` (the declaration
// protocol; SYNTAX.typ § record members). `head` is the optional request-decorator expression
// (e.g. `guard g`, or `let` — the private-write decorator, an ordinary library
// value); `value` is null only for interface entries (`guard g X : T`), which the
// parser only produces when a head is present.
// A top-level `let x := e` is therefore a plain decorated declaration (head = the
// identifier `let`). Inside braces `let` is instead the LEXICAL binding form (tag
// "let", desugared to a lambda redex) — a value cannot introduce a lexical binder,
// so the braced member parser recognizes the identifier structurally.
// "test" is produced by the EQUATION item `lhs = rhs` (no keyword; the conventional
// `test` prefix is the prelude identity, so `test lhs` ≡ `lhs`).

// (Item alias removed; callers now use RecMember directly.)

// ───────────────────────── 3. Parser combinators ─────────────────────────

type Pos = number
type Ok<T>  = { ok: true;  v: T; pos: Pos }
type Err    = { ok: false; msg: string; pos: Pos }
type Res<T> = Ok<T> | Err
type P<T>   = (toks: Tok[], pos: Pos) => Res<T>

const ok  = <T>(v: T, pos: Pos): Res<T> => ({ ok: true, v, pos })
const err = (msg: string, pos: Pos): Res<never> => ({ ok: false, msg, pos })

const map = <A, B>(p: P<A>, f: (a: A) => B): P<B> =>
  (ts, i) => { const r = p(ts, i); return r.ok ? ok(f(r.v), r.pos) : r }

const seq = <Ps extends P<unknown>[]>(...ps: Ps): P<{ [K in keyof Ps]: Ps[K] extends P<infer U> ? U : never }> =>
  (ts, i) => {
    const out: unknown[] = []
    let pos = i
    for (const p of ps) {
      const r = p(ts, pos)
      if (!r.ok) return r
      out.push(r.v); pos = r.pos
    }
    return ok(out as never, pos)
  }

const alt = <T>(...ps: P<T>[]): P<T> =>
  (ts, i) => {
    let deepest: Err = { ok: false, msg: "no alternative matched", pos: i }
    for (const p of ps) {
      const r = p(ts, i)
      if (r.ok) return r
      if (r.pos >= deepest.pos) deepest = r
    }
    return deepest
  }

const many = <T>(p: P<T>): P<T[]> =>
  (ts, i) => {
    const out: T[] = []
    let pos = i
    for (;;) {
      const r = p(ts, pos)
      if (!r.ok) return ok(out, pos)
      out.push(r.v); pos = r.pos
    }
  }

const many1 = <T>(p: P<T>): P<T[]> =>
  (ts, i) => {
    const r = p(ts, i)
    if (!r.ok) return r
    const rest = many(p)(ts, r.pos)
    return rest.ok ? ok([r.v, ...rest.v], rest.pos) : rest
  }

const optional = <T>(p: P<T>): P<T | null> =>
  (ts, i) => { const r = p(ts, i); return r.ok ? r : ok(null, i) }

const lazy = <T>(f: () => P<T>): P<T> => (ts, i) => f()(ts, i)

/// Attach the consumed token span to a parser's returned AST node (out-of-band).
const spanned = <T extends object>(p: P<T>): P<T> => (ts, i) => {
  const r = p(ts, i)
  if (r.ok && !spanOf(r.v)) attachSpan(r.v, spanBetween(ts, i, r.pos))
  return r
}

const tokP = (pred: (t: Tok) => boolean, label: string): P<Tok> =>
  (ts, i) => pred(ts[i]) ? ok(ts[i], i + 1) : err(`expected ${label}, got ${describe(ts[i])}`, i)

const describe = (t: Tok): string => {
  switch (t.t) {
    case "id": return `identifier '${t.v}'`
    case "num": return `number '${t.v}'`
    case "kw": return `keyword '${t.v}'`
    case "punct": return `'${t.v}'`
    case "str": return `string "${t.v}"`
    case "leaf": return "leaf"
    case "nl": return "newline"
    case "eof": return "end of input"
  }
}

const punctP = (v: string): P<Tok> => tokP(t => t.t === "punct" && t.v === v, `'${v}'`)
const kwP    = (v: string): P<Tok> => tokP(t => t.t === "kw" && t.v === v, `'${v}'`)
const idP:     P<string>  = map(tokP(t => t.t === "id", "identifier"), t => (t as Tok & {v: string}).v)
// Value/param identifier: also accepts contextual `open` (which is only a keyword at item start).
const varNameP: P<string> = map(tokP(t => t.t === "id" || (t.t === "kw" && t.v === "open"), "identifier"), t => (t as Tok & {v: string}).v)
// Match one SPECIFIC identifier (e.g. the braced `let` member's marker — an ordinary
// identifier the member grammar recognizes structurally, not a keyword).
const idVarP = (v: string): P<string> => map(tokP(t => t.t === "id" && (t as any).v === v, `'${v}'`), t => (t as Tok & {v: string}).v)
const numP:    P<number>  = map(tokP(t => t.t === "num", "number"), t => (t as Tok & {v: number}).v)
const leafP:   P<Tok>     = tokP(t => t.t === "leaf", "leaf")
const strP:    P<string>  = map(tokP(t => t.t === "str", "string literal"), t => (t as Tok & {v: string}).v)
const arrowP:  P<Tok>     = alt(punctP("->"), punctP("→"))
// `raw` modifier on `use` — not a reserved keyword, so it tokenizes as an id.
const rawKwP:  P<Tok>     = tokP(t => t.t === "id" && t.v === "raw", "'raw'")

function duplicateName(fields: { name: string }[]): string | null {
  const seen = new Set<string>()
  for (const f of fields) {
    if (seen.has(f.name)) return f.name
    seen.add(f.name)
  }
  return null
}

// Skip newlines (used where newlines are insignificant, e.g. inside parens/braces).
const skipNl: P<null> = (ts, i) => {
  while (ts[i].t === "nl") i++
  return ok(null, i)
}

// Wrap a parser to skip leading newlines.
const nl = <T>(p: P<T>): P<T> => (ts, i) => {
  while (ts[i].t === "nl") i++
  return p(ts, i)
}

// ───────────────────────── 4. Grammar productions ────────────────────────

// --- Separator parsers ---

// sepBy1(p, sep): one or more `p` separated by `sep`, optional trailing sep.
function sepBy1<T>(p: P<T>, sep: P<unknown>): P<T[]> {
  return (ts, i) => {
    const first = p(ts, i)
    if (!first.ok) return first
    const out: T[] = [first.v]
    let pos = first.pos
    for (;;) {
      const s = sep(ts, pos)
      if (!s.ok) return ok(out, pos)
      const next = p(ts, s.pos)
      if (!next.ok) return ok(out, pos) // trailing separator
      out.push(next.v); pos = next.pos
    }
  }
}

// SEMI = ";" | NEWLINE (consumes one or more)
const semiP: P<null> = (ts, i) => {
  if (ts[i].t === "nl" || (ts[i].t === "punct" && (ts[i] as any).v === ";")) {
    let pos = i + 1
    while (ts[pos].t === "nl" || (ts[pos].t === "punct" && (ts[pos] as any).v === ";")) pos++
    return ok(null, pos)
  }
  return err(`expected ';' or newline, got ${describe(ts[i])}`, i)
}

// COMMA = "," (optionally surrounded by newlines) | bare NEWLINE
const commaP: P<null> = (ts, i) => {
  let pos = i
  while (ts[pos].t === "nl") pos++
  if (ts[pos].t === "punct" && (ts[pos] as any).v === ",") {
    pos++
    while (ts[pos].t === "nl") pos++
    return ok(null, pos)
  }
  if (pos > i) return ok(null, pos) // bare newline(s)
  return err(`expected ',' or newline, got ${describe(ts[i])}`, i)
}

// --- Expressions ---

// `_` as a bare token (single underscore, not `_foo`)
const holeP: P<Expr> = (ts, i) => {
  if (ts[i].t === "id" && (ts[i] as any).v === "_") return ok({ tag: "hole" }, i + 1)
  return err(`expected '_', got ${describe(ts[i])}`, i)
}

// Postfix projections: base ("." IDENT)*  — no newline skip, binds tightly.
const withProj = (base: P<Expr>): P<Expr> => (ts, i) => {
  const r = base(ts, i)
  if (!r.ok) return r
  return postfix(ts, r.v, r.pos)
}
// The postfix chain after an atom: `.field`, a glued call `(…)`, a glued index `[…]`,
// all equally tight and applied left to right (makeApp adds brace calls to it).
const postfix = (ts: Tok[], start: Expr, from: Pos): Res<Expr> => {
  let result = start, pos = from
  for (;;) {
    let nextPos = pos
    if (ts[nextPos].t === "nl") {
      let q = nextPos
      while (ts[q].t === "nl") q++
      if (ts[q].t === "punct" && (ts[q] as any).v === ".") nextPos = q
    }
    if (!(ts[nextPos].t === "punct" && ((ts[nextPos] as any).v === "." || (ts[nextPos] as any).v === "idx[" || (ts[nextPos] as any).v === "call(" || (ts[nextPos] as any).v === "?"))) break
    pos = nextPos
    if ((ts[pos] as any).v === "?") {
      pos++
      result = attachSpan({ tag: "try", expr: result }, extendSpan(result, ts, pos))
      continue
    }
    if ((ts[pos] as any).v === "call(") {
      // x.f(a, b): comma-separated args applied to the chain so far; x.f() adds none.
      let q = pos + 1
      while (ts[q].t === "nl") q++
      if (ts[q].t === "punct" && (ts[q] as any).v === ")") { pos = q + 1; continue }
      for (;;) {
        const argE = lazy(() => expr)(ts, q)
        if (!argE.ok) return argE
        result = attachSpan({ tag: "app", f: result, x: argE.v }, extendSpan(result, ts, argE.pos))
        q = argE.pos
        while (ts[q].t === "nl") q++
        if (ts[q].t === "punct" && (ts[q] as any).v === ",") { q++; while (ts[q].t === "nl") q++; continue }
        if (ts[q].t === "punct" && (ts[q] as any).v === ")") { q++; break }
        return err("',' or ')' in call arguments", q)
      }
      pos = q
      attachSpan(result, extendSpan(start, ts, pos))
      continue
    }
    if ((ts[pos] as any).v === "idx[") {
      const idxE = lazy(() => expr)(ts, pos + 1)
      if (!idxE.ok) return idxE
      let q = idxE.pos
      while (ts[q].t === "nl") q++
      if (!(ts[q].t === "punct" && (ts[q] as any).v === "]")) return err("']' to close index", q)
      pos = q + 1
      result = attachSpan({ tag: "index", target: result, index: idxE.v }, extendSpan(result, ts, pos))
      continue
    }
    pos++
    const field = idP(ts, pos)
    if (!field.ok) return field
    pos = field.pos
    result = attachSpan({ tag: "proj", target: result, field: field.v }, extendSpan(result, ts, pos))
  }
  return ok(result, pos)
}

// Parenthesized: ( expr ), ( expr : type ), or right-nested pair tuple ( e1, e2, ... ).
const parenP: P<Expr> = (ts, i) => {
  const open = punctP("(")(ts, i)
  if (!open.ok) return open
  let pos = open.pos
  while (ts[pos].t === "nl") pos++
  const first = lazy(() => expr)(ts, pos)
  if (!first.ok) return first
  pos = first.pos
  while (ts[pos].t === "nl") pos++
  if (ts[pos].t === "punct" && (ts[pos] as any).v === ":") {
    const tyR = seq(skipNl, lazy(() => expr), nl(punctP(")")))(ts, pos + 1)
    if (!tyR.ok) return tyR
    return ok({ tag: "ann" as const, expr: first.v, type: tyR.v[1] }, tyR.pos)
  }
  if (ts[pos].t === "punct" && (ts[pos] as any).v === ",") {
    const elems: Expr[] = [first.v]
    while (ts[pos].t === "punct" && (ts[pos] as any).v === ",") {
      pos++
      while (ts[pos].t === "nl") pos++
      if (ts[pos].t === "punct" && (ts[pos] as any).v === ")") {
        if (elems.length < 2) return err("tuple needs at least two elements", pos)
        break
      }
      const next = lazy(() => expr)(ts, pos)
      if (!next.ok) return next
      elems.push(next.v)
      pos = next.pos
      while (ts[pos].t === "nl") pos++
    }
    const close = punctP(")")(ts, pos)
    if (!close.ok) return close
    let acc = elems[elems.length - 1]
    for (let k = elems.length - 2; k >= 0; k--) {
      acc = { tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("pair") }, x: elems[k] }, x: acc }
    }
    return ok(acc, close.pos)
  }
  const close = punctP(")")(ts, pos)
  if (!close.ok) return close
  return ok(first.v, close.pos)
}

// Implicit erased-type binder: `[A, B, C] -> body` or `[A, B, C : Type] -> body`.
// Desugars to nested `@sugar:Implicit({A} => ...)` with `doc: Type` on each binder so
// compile-time type inference (`<->`, `.field`) knows `A : Type`.
const implicitParamP: P<{ name: string; type: Expr | null }> = nl(map(
  seq(idP, optional(seq(nl(punctP(":")), skipNl, lazy(() => expr)))),
  ([name, ann]) => ({ name, type: ann ? ann[2] : null }),
))
const makeImplicitBinder = (bodyParser: () => P<Expr>): P<Expr> => (ts, i) => {
  const open = punctP("[")(ts, i)
  if (!open.ok) return open
  const head = seq(sepBy1(implicitParamP, commaP), nl(punctP("]")), nl(arrowP))(ts, open.pos)
  if (!head.ok) return err("not an implicit binder", i)
  const [params] = head.v
  for (const p of params) {
    if (p.name === "_") return err("implicit binder parameter cannot be '_'", i)
  }
  let pos = head.pos
  while (ts[pos].t === "nl") pos++
  const bodyR = bodyParser()(ts, pos)
  if (!bodyR.ok) return bodyR
  if (params.some(p => p.type !== null)) {
    const typed: Expr = {
      tag: "binder",
      fat: false,
      params: params.map(p => ({ name: p.name, type: p.type })),
      body: bodyR.v,
    }
    return ok(attachSpan(typed, spanBetween(ts, i, bodyR.pos)), bodyR.pos)
  }
  const typeVar: Expr = { tag: "var", name: "Type" }
  const wrapped = params.reduceRight<Expr>(
    (acc, p) => ({
      tag: "app",
      f: { tag: "var", name: sugarVarName("Implicit") },
      x: { tag: "binder", fat: true, params: [{ name: p.name, type: null, doc: typeVar }], body: acc },
    }),
    bodyR.v,
  )
  return ok(attachSpan(wrapped, spanBetween(ts, i, bodyR.pos)), bodyR.pos)
}
const implicitBinderP: P<Expr> = makeImplicitBinder(() => expr)
const lineImplicitBinderP: P<Expr> = makeImplicitBinder(() => lineExpr)

// simple/lineSimple differ only in which braced, implicit-binder, and `if` parsers
// they use (multi-line vs newline-terminated bodies — see ifP / lineIfP).
const makeSimple = (bracedP: () => P<Expr>, ifAtom: () => P<Expr>, impBinderP: () => P<Expr>): P<Expr> => spanned(lazy(() => alt<Expr>(
  parenP,
  lazy(() => matchP),
  lazy(ifAtom),
  lazy(impBinderP),
  lazy(() => arrayP),
  lazy(() => sumTypeP),
  lazy(bracedP),
  map(seq(kwP("use"), optional(rawKwP), strP), ([, raw, path]): Expr => raw !== null ? { tag: "use", path, raw: true } : { tag: "use", path }),
  map(strP, (value): Expr => ({ tag: "str", value })),
  map(leafP, (): Expr => ({ tag: "leaf" })),
  map(numP, (value): Expr => ({ tag: "num", value })),
  holeP,
  map(seq(punctP("@"), varNameP), ([, name]): Expr => ({ tag: "var", name })),
  map(varNameP, (name): Expr => ({ tag: "var", name })),
)))
const simple: P<Expr> = makeSimple(() => braced, () => ifP, () => implicitBinderP)

// Check if position starts a field definition (IDENT ":=" or IDENT ":" ... ":=").
// Used to prevent atoms from consuming field starts after a newline.
function isFieldStart(ts: Tok[], i: number): boolean {
  if (ts[i].t !== "id") return false
  const next = ts[i + 1]
  if (next?.t === "punct" && (next as any).v === ":=") return true
  if (!(next?.t === "punct" && (next as any).v === ":")) return false
  let depth = 0, q = i + 2
  while (q < ts.length && ts[q].t !== "eof") {
    if (ts[q].t === "punct") {
      const v = (ts[q] as any).v
      if (v === "(" || v === "call(" || v === "{" || v === "[" || v === "idx[" || v === "<->[") depth++
      else if (v === ")" || v === "}" || v === "]") { if (depth === 0) break; depth-- }
      else if (depth === 0 && v === ":=") return true
      else if (depth === 0 && (v === ";" || v === "=")) break
    }
    if (ts[q].t === "nl" && depth === 0) break
    q++
  }
  return false
}

// Generalization of isFieldStart to DECORATED declarations (`guard g X : T := v`),
// which have no leading `IDENT :=` signature: after a newline, a line whose top-level
// (bracket-depth-0) tokens reach `:` or `:=` before the line ends is a declaration,
// not an application continuation. Bare top-level `:`/`:=` never occur mid-expression
// (ascriptions are parenthesized, binder/record colons live inside braces), so this
// cannot cut a legitimate expression.
function isDeclStart(ts: Tok[], i: number): boolean {
  if (ts[i].t !== "id" && !(ts[i].t === "punct" && (ts[i] as any).v === "(")) return false
  let depth = 0, q = i
  while (q < ts.length) {
    const t = ts[q]
    if (t.t === "eof" || (t.t === "nl" && depth === 0)) return false
    if (t.t === "kw" && depth === 0) return false
    if (t.t === "punct") {
      const v = (t as any).v
      if (v === "(" || v === "call(" || v === "{" || v === "[" || v === "idx[" || v === "<->[") depth++
      else if (v === ")" || v === "}" || v === "]") { if (depth === 0) return false; depth-- }
      else if (depth === 0 && (v === ":=" || v === ":" || v === "::")) return true
      else if (depth === 0 && (v === "=" || v === ";" || v === "=>" || v === "->")) return false
    }
    q++
  }
  return false
}

// The equation-item cousin of isDeclStart: after a newline, a line whose top-level
// (bracket-depth-0) tokens reach a bare `=` before the line ends is an equation item
// (`lhs = rhs`, the test form), not an application continuation. Bare `=` never
// occurs mid-expression (`:=`/`=>`/`->` are single tokens and there is no infix `=`),
// so this cannot cut a legitimate expression. Keyword-bearing lines are conservatively
// exempt (a `then`/`else` continuation of a multi-line `if` must not be cut); an
// equation lhs that needs a depth-0 keyword must parenthesize it.
function isEquationStart(ts: Tok[], i: number): boolean {
  if (ts[i].t !== "id" && ts[i].t !== "leaf" && !(ts[i].t === "punct" && (ts[i] as any).v === "(")) return false
  let depth = 0, q = i
  while (q < ts.length) {
    const t = ts[q]
    if (t.t === "eof" || (t.t === "nl" && depth === 0)) return false
    if (t.t === "kw" && depth === 0) return false
    if (t.t === "punct") {
      const v = (t as any).v
      if (v === "(" || v === "call(" || v === "{" || v === "[" || v === "idx[" || v === "<->[") depth++
      else if (v === ")" || v === "}" || v === "]") { if (depth === 0) return false; depth-- }
      else if (depth === 0 && v === "=") return true
      else if (depth === 0 && (v === ":=" || v === ":" || v === "::" || v === ";" || v === "=>" || v === "->")) return false
    }
    q++
  }
  return false
}

// Check if position starts a match arm pattern:
//   - constructor (`Ctor`, `Enum.Ctor`, `Ctor(a, b)`, `Ctor a b`)
//   - literal (`0`, `'a'`, `"Add"`)
//   - list (`[]`, `[h, ...t]`)
// followed by `=>`. Used to stop multi-line arm bodies before the next arm.
function isArmStart(ts: Tok[], i: number): boolean {
  const t0 = ts[i]
  if (!t0) return false
  if (t0.t === "num" || t0.t === "str") {
    let j = i + 1
    while (ts[j]?.t === "nl") j++
    return ts[j]?.t === "punct" && (ts[j] as any).v === "=>"
  }
  if (t0.t === "punct" && (t0 as any).v === "[") {
    let j = i + 1
    let depth = 1
    while (j < ts.length && depth > 0) {
      if (ts[j].t === "eof") return false
      if (ts[j].t === "punct") {
        const v = (ts[j] as any).v
        if (v === "[" || v === "idx[") depth++
        else if (v === "]") depth--
      }
      j++
    }
    while (ts[j]?.t === "nl") j++
    return ts[j]?.t === "punct" && (ts[j] as any).v === "=>"
  }
  if (t0.t !== "id") return false
  let j = i + 1
  if (ts[j]?.t === "punct" && (ts[j] as any).v === "." && ts[j + 1]?.t === "id") j += 2
  if (ts[j]?.t === "punct" && (ts[j] as any).v === "call(") {
    let depth = 1
    j++
    while (j < ts.length && depth > 0) {
      if (ts[j].t === "eof") return false
      if (ts[j].t === "punct") {
        const v = (ts[j] as any).v
        if (v === "(" || v === "call(") depth++
        else if (v === ")") depth--
      }
      j++
    }
    while (ts[j]?.t === "nl") j++
    return ts[j]?.t === "punct" && (ts[j] as any).v === "=>"
  } else {
    while (ts[j]?.t === "id") j++
  }
  return ts[j]?.t === "punct" && (ts[j] as any).v === "=>"
}

// atom = simple ("." IDENT)*
// Newlines before atoms are insignificant — expressions can span lines.
// Item separation works via lookahead: after a newline, a line that starts a
// declaration (reaches `:`/`:=` at depth 0) or an equation (reaches `=`) is a new
// item, so expressions don't accidentally consume the start of the next item.
const atom: P<Expr> = withProj((ts, i) => {
  const hadNewline = ts[i].t === "nl"
  while (ts[i].t === "nl") i++
  if (hadNewline && (isFieldStart(ts, i) || isDeclStart(ts, i) || isEquationStart(ts, i)))
    return err(`field definition, not an atom`, i)
  return simple(ts, i)
})

// Application is written `f(a, b)` (a postfix on the atom, see withProj) or, for
// named arguments, `f { a := 1 }`. A second atom after the first is a mistake.
const startsAtom = (t: Tok): boolean =>
  t.t === "id" || t.t === "num" || t.t === "str" || t.t === "leaf" ||
  (t.t === "punct" && (t.v === "(" || t.v === "[" || t.v === "!" || t.v === "@"))

// app = atom (bracedCall postfix)*   bracedCall = a record literal on the same line.
// A brace call is one more link in the postfix chain, as tight as `.` and `(…)`:
// `f{a := 1}.x` is `(f{a := 1}).x`, and `f{a := 1}(b)` applies b to the call.
const makeApp = (atomP: P<Expr>, allowBrace = true): P<Expr> => (ts, i) => {
  const head = atomP(ts, i)
  if (!head.ok) return head
  let result = head.v
  let pos = head.pos
  while (allowBrace && ts[pos].t === "punct" && ((ts[pos] as { v?: string }).v === "{" || (ts[pos] as { v?: string }).v === "<")) {
    const ch = (ts[pos] as { v?: string }).v
    const arg = ch === "<" ? sumTypeP(ts, pos) : lazy(() => braced)(ts, pos)
    let isBraceArg = arg.ok && (
      arg.v.tag === "recValue"
      || arg.v.tag === "sumType"
      || (arg.v.tag === "recType" && arg.v.fields.some(f => f.type != null || f.value != null))
    )
    // Disambiguate `f < Red, Blue >` from comparison `f(a < b, c > d)`: a braced
    // sum-type argument cannot be immediately followed by another atom (like `d`),
    // and non-empty single-line bare-lowercase `< b, c >` without `:` is a comparison.
    if (isBraceArg && arg.ok && arg.v.tag === "sumType") {
      const nextTok = ts[arg.pos]
      const hasUpperOrType = arg.v.variants.length === 0 || arg.v.variants.some(v => /^[A-Z]/.test(v.name) || v.type != null || v.types != null)
      if (!hasUpperOrType || (nextTok && startsAtom(nextTok))) isBraceArg = false
    }
    if (!arg.ok || !isBraceArg) break
    const appNode = attachSpan({ tag: "app" as const, f: result, x: arg.v }, extendSpan(result, ts, arg.pos))
    const more = postfix(ts, appNode, arg.pos)
    if (!more.ok) return more
    result = more.v
    pos = more.pos
  }
  const nextTokAfterApp = ts[pos]
  if (startsAtom(nextTokAfterApp) && !(nextTokAfterApp.t === "id" && nextTokAfterApp.v === "by")) return err(`line ${tokLine(ts, pos)}: application is written f(x), not f x`, pos)
  return ok(result, pos)
}
const app: P<Expr> = makeApp(atom)

// --- Line-mode parsers (for block-let bodies) ---
// In line mode, newlines terminate expressions. Braces still group freely.
// This prevents `let x = a\nb` from parsing `a b` as one expression.

const lineSimple: P<Expr> = makeSimple(() => lineBraced, () => lineIfP, () => lineImplicitBinderP)

const lineAtom: P<Expr> = withProj((ts, i) => {
  if (ts[i].t === "nl") return err(`unexpected newline`, i)
  return lineSimple(ts, i)
})

// lineApp: the atom may skip leading newlines.
const lineApp: P<Expr> = (ts, i) => {
  while (ts[i].t === "nl") i++
  return makeApp(withProj(lineSimple))(ts, i)
}

// ── Infix & prefix tier: closed set with standard precedence:
//   unary (`!`):             prefix logical negation (`!e` → `not(e)`)
//   product (`*`):           right-associative (`A * B` → `Pair(A, B)` or value `.mul`)
//   additive (`+`, `-`, `++`): pure `+` right-assoc (`Either`/`.add`); with `-`/`++` left-assoc
//   comparison (`==`, `!=`, `<`, `<=`, `>`, `>=`): non-associative, binds tighter than `&&`/`||`
//   conjunction (`&&`):      right-associative, short-circuiting (`if a { b } else { false }`)
//   disjunction (`||`):      right-associative, short-circuiting (`if a { true } else { b }`)
//   pipe (`|>`):             left-associative (`a |> f` → `f(a)`)
//   path (`<->`, `<->[T]`):  non-associative, `a <-> b` → `Path(T, a, b)` (T inferred unless explicit)
const INFIX_DESUGAR: Record<string, (a: Expr, b: Expr) => Expr> = {
  "*": (a, b) => ({ tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("Pair") }, x: a }, x: b }),
  "+": (a, b) => ({ tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("Either") }, x: a }, x: b }),
  "-": (a, b) => ({ tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("op_sub") }, x: a }, x: b }),
  "++": (a, b) => ({ tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("op_append") }, x: a }, x: b }),
  "==": (a, b) => ({ tag: "app", f: { tag: "app", f: { tag: "var", name: "@sugar:tree_eq" }, x: a }, x: b }),
  "!=": (a, b) => ({
    tag: "if",
    cond: { tag: "app", f: { tag: "app", f: { tag: "var", name: "@sugar:tree_eq" }, x: a }, x: b },
    thenBody: { tag: "var", name: "false" },
    elseBody: { tag: "var", name: "true" },
  }),
  "<": (a, b) => ({ tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("op_lt") }, x: a }, x: b }),
  "<=": (a, b) => ({ tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("op_le") }, x: a }, x: b }),
  ">": (a, b) => ({ tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("op_lt") }, x: b }, x: a }),
  ">=": (a, b) => ({ tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("op_le") }, x: b }, x: a }),
  "&&": (a, b) => ({ tag: "if", cond: a, thenBody: b, elseBody: { tag: "var", name: "false" } }),
  "||": (a, b) => ({ tag: "if", cond: a, thenBody: { tag: "var", name: "true" }, elseBody: b }),
  "|>": (a, b) => ({ tag: "app", f: b, x: a }),
}
const addOpP: P<string> = alt<string>(
  map(nl(punctP("++")), () => "++"),
  map(nl(punctP("+")), () => "+"),
  map(nl(punctP("-")), () => "-"),
)
const cmpOpFullP: P<string> = alt<string>(
  map(nl(punctP("==")), () => "=="),
  map(nl(punctP("!=")), () => "!="),
  map(nl(punctP("<=")), () => "<="),
  map(nl(punctP(">=")), () => ">="),
  map(nl(punctP("<")), () => "<"),
  map(nl(punctP(">")), () => ">"),
)
const cmpOpNoGtP: P<string> = alt<string>(
  map(nl(punctP("==")), () => "=="),
  map(nl(punctP("!=")), () => "!="),
)
const pathOpP: P<Expr | null> = alt<Expr | null>(
  map(seq(nl(punctP("<->[")), skipNl, lazy(() => expr), nl(punctP("]"))), ([, , ty]) => ty),
  map(nl(punctP("<->")), () => null),
)

// makeExpr: unary `!` > `*` > `+`/`-`/`++` > comparisons > `&&` > `||` > `|>` > `<->`/`=` > `->`.
const makeExpr = (appP: P<Expr>, allowAngleCmp = true, allowEq = true): P<Expr> => {
  const cmpOpP = allowAngleCmp ? cmpOpFullP : cmpOpNoGtP
  const unaryExpr: P<Expr> = (ts, i) => {
    let p = i
    while (ts[p]?.t === "nl") p++
    if (ts[p]?.t === "punct" && (ts[p] as any).v === "!") {
      const inner = unaryExpr(ts, p + 1)
      if (!inner.ok) return inner
      return ok(
        attachSpan({ tag: "app", f: { tag: "var", name: sugarVarName("not") }, x: inner.v }, spanBetween(ts, p, inner.pos)),
        inner.pos,
      )
    }
    return appP(ts, i)
  }
  const prodExpr: P<Expr> = (ts, i) => {
    const lhs = unaryExpr(ts, i)
    if (!lhs.ok) return lhs
    const op = nl(punctP("*"))(ts, lhs.pos)
    if (!op.ok) return lhs
    const rhs = seq(skipNl, prodExpr)(ts, op.pos)
    if (!rhs.ok) return rhs
    return ok(attachSpan(INFIX_DESUGAR["*"](lhs.v, rhs.v[1]), spanBetween(ts, i, rhs.pos)), rhs.pos)
  }
  const sumExpr: P<Expr> = (ts, i) => {
    const first = prodExpr(ts, i)
    if (!first.ok) return first
    const terms: Expr[] = [first.v]
    const ops: string[] = []
    let pos = first.pos
    for (;;) {
      const op = addOpP(ts, pos)
      if (!op.ok) break
      const rhs = seq(skipNl, prodExpr)(ts, op.pos)
      if (!rhs.ok) return rhs
      ops.push(op.v)
      terms.push(rhs.v[1])
      pos = rhs.pos
    }
    if (ops.length === 0) return first
    // Pure `+` chains stay right-associative (`A + B + C` = `Either(A, Either(B, C))`);
    // chains containing `-` or `++` associate left-to-right (`10 - 3 - 2` = `5`).
    if (ops.every(o => o === "+")) {
      let acc = terms[terms.length - 1]
      for (let k = ops.length - 1; k >= 0; k--) {
        acc = attachSpan(INFIX_DESUGAR["+"](terms[k], acc), spanBetween(ts, i, pos))
      }
      return ok(acc, pos)
    }
    let acc = terms[0]
    for (let k = 0; k < ops.length; k++) {
      acc = attachSpan(INFIX_DESUGAR[ops[k]](acc, terms[k + 1]), spanBetween(ts, i, pos))
    }
    return ok(acc, pos)
  }
  const cmpExpr: P<Expr> = (ts, i) => {
    const lhs = sumExpr(ts, i)
    if (!lhs.ok) return lhs
    const op = cmpOpP(ts, lhs.pos)
    if (!op.ok) return lhs
    const rhs = seq(skipNl, sumExpr)(ts, op.pos)
    if (!rhs.ok) return op.v === ">" ? lhs : rhs
    const more = cmpOpP(ts, rhs.pos)
    if (more.ok) throw new Error(`parse: comparison operators (==, !=, <, <=, >, >=) are non-associative — parenthesize`)
    return ok(attachSpan(INFIX_DESUGAR[op.v](lhs.v, rhs.v[1]), spanBetween(ts, i, rhs.pos)), rhs.pos)
  }
  const andExpr: P<Expr> = (ts, i) => {
    const lhs = cmpExpr(ts, i)
    if (!lhs.ok) return lhs
    const op = nl(punctP("&&"))(ts, lhs.pos)
    if (!op.ok) return lhs
    const rhs = seq(skipNl, andExpr)(ts, op.pos)
    if (!rhs.ok) return rhs
    return ok(attachSpan(INFIX_DESUGAR["&&"](lhs.v, rhs.v[1]), spanBetween(ts, i, rhs.pos)), rhs.pos)
  }
  const orExpr: P<Expr> = (ts, i) => {
    const lhs = andExpr(ts, i)
    if (!lhs.ok) return lhs
    const op = nl(punctP("||"))(ts, lhs.pos)
    if (!op.ok) return lhs
    const rhs = seq(skipNl, orExpr)(ts, op.pos)
    if (!rhs.ok) return rhs
    return ok(attachSpan(INFIX_DESUGAR["||"](lhs.v, rhs.v[1]), spanBetween(ts, i, rhs.pos)), rhs.pos)
  }
  const pipeExpr: P<Expr> = (ts, i) => {
    const first = orExpr(ts, i)
    if (!first.ok) return first
    let acc = first.v
    let pos = first.pos
    for (;;) {
      const op = nl(punctP("|>"))(ts, pos)
      if (!op.ok) break
      const rhs = seq(skipNl, orExpr)(ts, op.pos)
      if (!rhs.ok) return rhs
      acc = attachSpan(INFIX_DESUGAR["|>"](acc, rhs.v[1]), spanBetween(ts, i, rhs.pos))
      pos = rhs.pos
    }
    return ok(acc, pos)
  }
  const pathExpr: P<Expr> = (ts, i) => {
    const lhs = pipeExpr(ts, i)
    if (!lhs.ok) return lhs
    const op = pathOpP(ts, lhs.pos)
    if (op.ok) {
      const rhs = seq(skipNl, pipeExpr)(ts, op.pos)
      if (!rhs.ok) return rhs
      const more = pathOpP(ts, rhs.pos)
      if (more.ok) throw new Error(`parse: path operator (<->) is non-associative — parenthesize`)
      const node: Expr = op.v != null
        ? { tag: "path", lhs: lhs.v, rhs: rhs.v[1], type: op.v }
        : { tag: "path", lhs: lhs.v, rhs: rhs.v[1] }
      return ok(attachSpan(node, spanBetween(ts, i, rhs.pos)), rhs.pos)
    }
    if (allowEq) {
      const eqOp = nl(punctP("="))(ts, lhs.pos)
      if (eqOp.ok) {
        const rhs = seq(skipNl, pipeExpr)(ts, eqOp.pos)
        if (!rhs.ok) return rhs
        const node: Expr = { tag: "app", f: { tag: "app", f: { tag: "var", name: sugarVarName("Eq") }, x: lhs.v }, x: rhs.v[1] }
        return ok(attachSpan(node, spanBetween(ts, i, rhs.pos)), rhs.pos)
      }
    }
    return lhs
  }
  const p: P<Expr> = (ts, i) => {
    const lhs = pathExpr(ts, i)
    if (!lhs.ok) return lhs
    const arr = arrowP(ts, lhs.pos)
    if (!arr.ok) return lhs
    let pos = arr.pos
    while (ts[pos].t === "nl") pos++
    const rhs = p(ts, pos)
    if (!rhs.ok) return rhs
    return ok(
      attachSpan({ tag: "binder" as const, params: [{ name: null, type: lhs.v }], body: rhs.v }, spanBetween(ts, i, rhs.pos)),
      rhs.pos,
    )
  }
  return p
}

const lineExpr: P<Expr> = makeExpr(lineApp)
const lineExprNoEq: P<Expr> = makeExpr(lineApp, true, false)
const exprNoEq: P<Expr> = makeExpr(app, true, false)

// matchAtom: like atom but also stops before the next `Ctor … =>` arm pattern
// after a newline. Used in match arm bodies so multi-line arms don't consume
// the next arm's pattern.
const matchAtom: P<Expr> = withProj((ts, i) => {
  const hadNewline = ts[i].t === "nl"
  while (ts[i].t === "nl") i++
  // Same next-item lookahead as `atom` (a declaration or equation on the next line
  // ends this body — `let x := e` after an if/match body used to stop on the `let`
  // keyword; now the decl/equation scans do that job), plus the arm boundary.
  if (hadNewline && (isFieldStart(ts, i) || isArmStart(ts, i) || isDeclStart(ts, i) || isEquationStart(ts, i)))
    return err(`arm boundary, not an atom`, i)
  return simple(ts, i)
})

// matchApp / matchExpr: full multi-line expression parser for match arm bodies.
// Spans newlines freely but stops before the next arm pattern (`Ctor … =>`).
const matchApp: P<Expr> = makeApp(matchAtom)
const matchExpr: P<Expr> = makeExpr(matchApp)

// binderParam = (IDENT | "_") (":" expr)? (":=" expr)?
// The trailing `:= expr` is a named-argument default (see Param). `expr` stops
// before `:=` (it isn't an operator in expr), so the type parses cleanly first.
const binderParam: P<Param> = nl(map(
  seq(varNameP,
    optional(seq(nl(punctP(":")), skipNl, lazy(() => expr))),
    optional(seq(nl(punctP(":=")), skipNl, lazy(() => expr)))),
  // Omit `default` when absent so the AST shape is unchanged for plain params
  // (mirrors TypedField omitting `value`); extractSignature reads `?? null`.
  ([v, ann, def]) => def
    ? { name: v === "_" ? null : v, type: ann ? ann[2] : null, default: def[2] }
    : { name: v === "_" ? null : v, type: ann ? ann[2] : null },
))

// Parse binder: params "}" ARROW body. Parameterized by bodyParser.
// In thin `->` binders, grouped params `{A, B, C : Type}` share the trailing `: Type`
// backward across immediately preceding untyped params in the same group.
const makeBinderInner = (bodyParser: P<Expr>): P<Expr> => map(
  seq(sepBy1(binderParam, commaP), nl(punctP("}")), nl(alt(arrowP, punctP("=>"))), skipNl, lazy(() => bodyParser)),
  ([rawParams, , arr, , body]) => {
    const fat = (arr as any).v === "=>"
    const params = rawParams.slice()
    if (!fat) {
      let currentType: Expr | null = null
      for (let k = params.length - 1; k >= 0; k--) {
        if (params[k].type != null) currentType = params[k].type
        else if (currentType != null) params[k] = { ...params[k], type: currentType }
      }
    }
    return { tag: "binder" as const, params, body, ...(fat ? { fat: true } : {}) }
  },
)
const binderInner: P<Expr> = makeBinderInner(lazy(() => expr))
const lineBinderInner: P<Expr> = makeBinderInner(lazy(() => lineExpr))

// typedField = IDENT (":" expr)? (":=" expr)? — at least one part present.
// `name : T` is an opaque telescope entry; `name := e` / `name : T := e` is a
// DERIVED entry (the field is pinned to recipe e over the prior fields).
const typedFieldP: P<TypedField> = nl((ts, i) => {
  // Reject "_" as a recType field name
  if (ts[i].t === "id" && (ts[i] as any).v === "_") return err(`recType field cannot be '_'`, i)
  const r = idP(ts, i)
  if (!r.ok) return r
  const name = r.v
  let pos = r.pos
  let type: Expr | null = null
  let value: Expr | null = null
  const withType = seq(nl(punctP(":")), skipNl, lazy(() => expr))(ts, pos)
  if (withType.ok) { type = withType.v[2] as Expr; pos = withType.pos }
  const withVal = seq(nl(punctP(":=")), skipNl, lazy(() => expr))(ts, pos)
  if (withVal.ok) { value = withVal.v[2] as Expr; pos = withVal.pos }
  if (type === null && value === null) return err(`expected ':' or ':=' after field name '${name}'`, pos)
  // Omit `value` for plain fields so the AST shape is unchanged for them.
  return ok(value === null ? { name, type } : { name, type, value }, pos)
})

// Parse recType contents after "{". Expects typed fields, optional trailing comma, "}".
const recTypeInner: P<Expr> = (ts, i) => {
  const r = seq(sepBy1(typedFieldP, commaP), optional(commaP), nl(punctP("}")))(ts, i)
  if (!r.ok) return r
  const [fields] = r.v
  const dup = duplicateName(fields)
  if (dup) return err(`duplicate record field '${dup}'`, i)
  return ok({ tag: "recType" as const, fields }, r.pos)
}

// Nested right-paired tuple pattern shared by `let (a, (b, c)) := …`, `(a, b) <- …`,
// and `match` / `if let` constructor binders like `Stem((a, b))`.
type TuplePat = string | TuplePat[]

const tuplePatElemP: P<TuplePat> = (ts, i) => {
  const tup = tuplePatP(ts, i)
  return tup.ok ? tup : idP(ts, i)
}

const tuplePatP: P<TuplePat[]> = (ts, i) => {
  const r = seq(nl(punctP("(")), skipNl, sepBy1(nl(tuplePatElemP), commaP), nl(punctP(")")))(ts, i)
  if (!r.ok || r.v[2].length < 2) return err("expected tuple pattern '(a, b, ...)'", i)
  return ok(r.v[2], r.pos)
}

const emitPairBindings = (pat: TuplePat, src: Expr, out: { name: string; body: Expr }[], prefix: string): void => {
  if (typeof pat === "string") {
    if (pat !== "_") out.push({ name: pat, body: src })
    return
  }
  for (let k = 0; k < pat.length; k++) {
    const sub = pat[k]
    if (sub === "_") continue
    let cur: Expr = src
    for (let j = 0; j < k; j++) cur = { tag: "proj", target: cur, field: "snd" }
    if (k < pat.length - 1) cur = { tag: "proj", target: cur, field: "fst" }
    if (typeof sub === "string") {
      out.push({ name: sub, body: cur })
    } else {
      const tmp = `${prefix}_${k}`
      out.push({ name: tmp, body: cur })
      emitPairBindings(sub, { tag: "var", name: tmp }, out, tmp)
    }
  }
}

const wrapPatDestructs = (destructs: { tmp: string; pat: TuplePat[] }[], body: Expr): Expr => {
  if (destructs.length === 0) return body
  const lets: { name: string; body: Expr }[] = []
  for (const d of destructs) emitPairBindings(d.pat, { tag: "var", name: d.tmp }, lets, d.tmp)
  let result = body
  for (let i = lets.length - 1; i >= 0; i--) {
    result = {
      tag: "app",
      f: { tag: "binder", fat: true, params: [{ name: lets[i].name, type: null }], body: result },
      x: lets[i].body,
    }
  }
  return result
}

// Pattern shared by `match` arms and `if let`:
//   - `[Enum.]Ctor` | `[Enum.]Ctor b0 b1` | `[Enum.]Ctor(b0, (a, b))` | `_`
//   - literal: `0`, `'a'`, `"Add"` (`kind: "lit"`)
//   - list: `[]` (`kind: "listNil"`), `[h, ...t]` / `[a, b, ...t]` (`kind: "listCons"`)
//   - Nat successor: `succ(k)` (`kind: "natSucc"`)
// Each binder may be `_` or a nested tuple `(a, (b, c))`. `pat` is the constructor tag string (`_` = wildcard).
export type Arm = {
  pat: string
  enumType?: string
  kind?: "lit" | "natSucc" | "listNil" | "listCons" | "listExact"
  litVal?: Expr
  binders: string[]
  body: Expr
}
type ParsedPat = {
  pat: string
  enumType?: string
  kind?: "lit" | "natSucc" | "listNil" | "listCons" | "listExact"
  litVal?: Expr
  binders: string[]
  destructs: { tmp: string; pat: TuplePat[] }[]
}
const patP: P<ParsedPat> = (ts, i) => {
  // Literal patterns: numeric / char (`0`, `'a'`) or string (`"Add"`)
  if (ts[i]?.t === "num") {
    const v = (ts[i] as { v: number }).v
    return ok({ pat: String(v), kind: "lit", litVal: { tag: "num", value: v }, binders: [], destructs: [] }, i + 1)
  }
  if (ts[i]?.t === "str") {
    const v = (ts[i] as { v: string }).v
    return ok({ pat: JSON.stringify(v), kind: "lit", litVal: { tag: "str", value: v }, binders: [], destructs: [] }, i + 1)
  }
  // List patterns: `[]` or `[h, ...t]` (or `[a, b, ...t]`)
  if (ts[i]?.t === "punct" && (ts[i] as any).v === "[") {
    let pos = i + 1
    while (ts[pos]?.t === "nl") pos++
    if (ts[pos]?.t === "punct" && (ts[pos] as any).v === "]") {
      return ok({ pat: "[]", kind: "listNil", binders: [], destructs: [] }, pos + 1)
    }
    const heads: TuplePat[] = []
    let tailSlot: TuplePat | null = null
    for (;;) {
      while (ts[pos]?.t === "nl") pos++
      if (ts[pos]?.t === "punct" && (ts[pos] as any).v === "...") {
        pos++
        while (ts[pos]?.t === "nl") pos++
        const tr = tuplePatElemP(ts, pos)
        if (!tr.ok) return tr
        tailSlot = tr.v
        pos = tr.pos
        while (ts[pos]?.t === "nl") pos++
        const close = punctP("]")(ts, pos)
        if (!close.ok) return close
        pos = close.pos
        break
      }
      if (ts[pos]?.t === "punct" && (ts[pos] as any).v === "]") { pos++; break }
      const el = tuplePatElemP(ts, pos)
      if (!el.ok) return el
      heads.push(el.v)
      pos = el.pos
      while (ts[pos]?.t === "nl") pos++
      if (ts[pos]?.t === "punct" && (ts[pos] as any).v === ",") { pos++; continue }
      if (ts[pos]?.t === "punct" && (ts[pos] as any).v === "]") { pos++; break }
      return err("list pattern expects ',', ']', or '...rest]'", pos)
    }
    if (heads.length === 0) return err("list pattern needs at least one element or '[]'", i)
    const slots: TuplePat[] = tailSlot !== null ? [...heads, tailSlot] : heads
    const binders: string[] = []
    const destructs: { tmp: string; pat: TuplePat[] }[] = []
    for (let k = 0; k < slots.length; k++) {
      const s = slots[k]
      if (typeof s === "string") binders.push(s)
      else {
        const tmp = `__pb_${i}_${k}`
        binders.push(tmp)
        destructs.push({ tmp, pat: s })
      }
    }
    return ok({ pat: tailSlot !== null ? "[...]" : "[]", kind: tailSlot !== null ? "listCons" : "listExact", binders, destructs }, pos)
  }
  const first = idP(ts, i)
  if (!first.ok) return first
  let pos = first.pos
  let enumType: string | undefined
  let pat = first.v
  if (ts[pos]?.t === "punct" && (ts[pos] as any).v === "." && ts[pos + 1]?.t === "id") {
    enumType = first.v
    pat = (ts[pos + 1] as any).v
    pos += 2
  }
  const slots: TuplePat[] = []
  if (ts[pos]?.t === "punct" && (ts[pos] as any).v === "call(") {
    pos++
    while (ts[pos]?.t === "nl") pos++
    if (ts[pos]?.t === "punct" && (ts[pos] as any).v === ")") {
      pos++
    } else {
      const bs = sepBy1(nl(tuplePatElemP), commaP)(ts, pos)
      if (!bs.ok) return bs
      slots.push(...bs.v)
      pos = bs.pos
      while (ts[pos]?.t === "nl") pos++
      const close = punctP(")")(ts, pos)
      if (!close.ok) return close
      pos = close.pos
    }
  } else {
    while (true) {
      if (ts[pos]?.t === "id") { slots.push((ts[pos] as any).v as string); pos++; continue }
      if (ts[pos]?.t === "punct" && (ts[pos] as any).v === "(") {
        const tup = tuplePatP(ts, pos)
        if (tup.ok) { slots.push(tup.v); pos = tup.pos; continue }
      }
      break
    }
  }
  const binders: string[] = []
  const destructs: { tmp: string; pat: TuplePat[] }[] = []
  for (let k = 0; k < slots.length; k++) {
    const s = slots[k]
    if (typeof s === "string") {
      binders.push(s)
    } else {
      const tmp = `__pb_${i}_${k}`
      binders.push(tmp)
      destructs.push({ tmp, pat: s })
    }
  }
  if (!enumType && pat === "succ" && binders.length === 1) {
    return ok({ pat, kind: "natSucc", binders, destructs }, pos)
  }
  return ok(enumType ? { pat, enumType, binders, destructs } : { pat, binders, destructs }, pos)
}

const matchArmP: P<Arm> = nl((ts, i) => {
  const p = patP(ts, i)
  if (!p.ok) return p
  const r = seq(nl(punctP("=>")), skipNl, lazy(() => matchExpr))(ts, p.pos)
  if (!r.ok) return r
  const body = wrapPatDestructs(p.v.destructs, r.v[2])
  const arm: Arm = { pat: p.v.pat, binders: p.v.binders, body }
  if (p.v.enumType) arm.enumType = p.v.enumType
  if (p.v.kind) arm.kind = p.v.kind
  if (p.v.litVal) arm.litVal = p.v.litVal
  return ok(arm, r.pos)
})

// Coproduct match: `match c { V1 x => b1; V2 y => b2 }` parses to a `match`
// node; the desugar to the §2.6 cut lives in compile.ts, where arm bodies are
// closed over their free vars (so it can consult the compiled bodies). Tags are
// the constructor *names as strings*; `_` is the wildcard/default arm.
// Match arm separator: `,`, `;`, or newline (allows terse single-line comma-separated arms).
const matchArmSepP: P<null> = (ts, i) => {
  if (ts[i].t === "nl" || (ts[i].t === "punct" && ((ts[i] as any).v === ";" || (ts[i] as any).v === ","))) {
    let pos = i + 1
    while (ts[pos].t === "nl" || (ts[pos].t === "punct" && ((ts[pos] as any).v === ";" || (ts[pos] as any).v === ","))) pos++
    return ok(null, pos)
  }
  return err(`expected ',', ';', or newline, got ${describe(ts[i])}`, i)
}

const matchP: P<Expr> = (ts, i) => {
  const r = seq(
    kwP("match"), skipNl, lazy(() => app),
    optional(seq(nl(punctP(":")), skipNl, lazy(() => simple))),
    nl(punctP("{")),
    sepBy1(matchArmP, matchArmSepP),
    optional(matchArmSepP),
    nl(punctP("}")),
  )(ts, i)
  if (!r.ok) return r
  const [, , cond, ann, , arms] = r.v
  const boolArms = (a: string, b: string) =>
    arms.some(x => x.pat === a) && arms.some(x => x.pat === b)
  const isBool = arms.length === 2 && !arms.some(a => a.binders.length > 0)
    && (boolArms("true", "false") || boolArms("TT", "FF"))
  if (isBool) {
    // Boolean match was removed in favour of `if c then a else b` (which desugars
    // to the prelude `cond`): Scott bools are not inj-tagged, so the §2.6 cut has
    // nothing to dispatch on (matching one would run the arm table as junk).
    // TT/FF is the pre-2026-07-07 spelling, caught for the same reason.
    // Report at r.pos (past the arms) so this beats the generic idP error in `alt`.
    return err(`boolean 'match c { ${arms[0].pat} => …; ${arms[1].pat} => … }' was removed — use 'if c then … else …'`, r.pos)
  }
  const node: Expr = { tag: "match", cond, arms }
  if (ann) node.matcher = ann[2]
  return ok(node, r.pos)
}

// `if c then a else b` — the boolean conditional (desugars to `cond` in
// compile.ts). The cond is an app chain bounded by the `then` keyword; `then`
// and `else` (keywords, never atoms) bound the first two parts. The else body's
// trailing boundary is mode-sensitive, so `if` comes in two flavours like
// simple/lineSimple:
//   ifP     (multi-line): bodies use matchExpr — span newlines but stop at the
//           enclosing boundary (closing punct, next field, or next match arm).
//           Reached via `simple`, including inside match arms, so a nested
//           `Ok v => if … else …` stops at the next arm. `else if` chains and
//           nested `if`s fall out for free (the else body re-enters ifP).
//   lineIfP (line mode): bodies use lineApp/lineExpr — newline-terminated, so
//           `let r = if x then a else b` ends at the line, leaving the block's
//           trailing expression untouched. Reached via `lineSimple`.
// Braced branches (Rust style): `if c { A } else { B }`, with `else if` chains.
// Coexists with `then`/`else`. A branch is the ordinary brace primary — a block —
// so `{ let x := …; e }` needs no extra parens. The else branch may chain
// directly into another `if`/`if let` (selfP re-enters the mode's if parser).
const braceAhead = (ts: Tok[], i: Pos): boolean => {
  let p = i
  while (ts[p] && ts[p].t === "nl") p++
  return !!ts[p] && ts[p].t === "punct" && (ts[p] as { v?: string }).v === "{"
}
const ifAhead = (ts: Tok[], i: Pos): boolean => {
  let p = i
  while (ts[p] && ts[p].t === "nl") p++
  return !!ts[p] && ts[p].t === "kw" && (ts[p] as { v?: string }).v === "if"
}
// A braced branch is a block, not an ambiguous primary: consume `{` and hand the
// interior to the block parser (which supports `let` steps and a trailing expr,
// and consumes the `}`). Routing past the primary classifier is essential — a
// bare `{ x }` there reads as a one-field record TYPE, not the expression `x`.
// Two interiors: a plain expression (`{ triage … }`), or a `let`-block handled by
// unifiedBracedInner. Consuming `{` here (rather than deferring to bodyP as a
// primary) is what avoids the `{ x }`-as-record-TYPE reading.
const braceBlockP = (bodyP: () => P<Expr>): P<Expr> => (ts, i) => {
  let p = i
  while (ts[p] && ts[p].t === "nl") p++
  if (!(ts[p] && ts[p].t === "punct" && (ts[p] as { v?: string }).v === "{"))
    return err("if: branch must be '{ … }'", i)
  const exprForm = seq(skipNl, lazy(bodyP), skipNl, punctP("}"))(ts, p + 1)
  if (exprForm.ok) return ok(exprForm.v[1], exprForm.pos)
  return unifiedBracedInner(ts, p + 1)
}
const bracedBranches = (bodyP: () => P<Expr>, selfP: () => P<Expr>) =>
  (ts: Tok[], i: Pos): Res<{ thenBody: Expr; elseBody: Expr }> => {
    const thenR = braceBlockP(bodyP)(ts, i)
    if (!thenR.ok) return thenR
    const elseKw = nl(kwP("else"))(ts, thenR.pos)
    if (!elseKw.ok) return elseKw
    const elseR = ifAhead(ts, elseKw.pos)
      ? nl(lazy(selfP))(ts, elseKw.pos)
      : braceAhead(ts, elseKw.pos)
        ? braceBlockP(bodyP)(ts, elseKw.pos)
        : err("if: else branch must be '{ … }' or a chained 'if'", elseKw.pos)
    if (!elseR.ok) return elseR
    return ok({ thenBody: thenR.v, elseBody: elseR.v }, elseR.pos)
  }
// If-cond application variants that refuse a brace-started atom, so in
// `if f x { … }` the brace is the branch, not a block/record argument to the
// cond (the Rust rule; parenthesize a named-arg call in cond position). The
// braced attempt backtracks wholesale, so `then`-form conds keep full syntax.
const stopBraceAtom = (p: P<Expr>): P<Expr> => (ts, i) => {
  let q = i
  while (ts[q] && ts[q].t === "nl") q++
  if (ts[q] && ts[q].t === "punct" && (ts[q] as { v?: string }).v === "{")
    return err("brace ends if-cond", i)
  return p(ts, i)
}
const condApp: P<Expr> = makeApp(stopBraceAtom(atom), false)
const lineCondApp: P<Expr> = (ts, i) => {
  while (ts[i].t === "nl") i++
  return makeApp(stopBraceAtom(withProj(lineSimple)), false)(ts, i)
}
const makeIf = (condP: () => P<Expr>, condStopP: () => P<Expr>, bodyP: () => P<Expr>, selfP: () => P<Expr>): P<Expr> => (ts, i) => {
  const headB = seq(kwP("if"), skipNl, lazy(condStopP))(ts, i)
  if (headB.ok && braceAhead(ts, headB.pos)) {
    const br = bracedBranches(bodyP, selfP)(ts, headB.pos)
    if (!br.ok) return br
    return ok(attachSpan({ tag: "if" as const, cond: headB.v[2], thenBody: br.v.thenBody, elseBody: br.v.elseBody }, spanBetween(ts, i, br.pos)), br.pos)
  }
  const head = seq(kwP("if"), skipNl, lazy(condP))(ts, i)
  if (!head.ok) return head
  const [, , cond] = head.v
  const r = seq(
    nl(kwP("then")), skipNl, lazy(bodyP),
    nl(kwP("else")), skipNl, lazy(bodyP),
  )(ts, head.pos)
  if (!r.ok) return r
  const [, , thenBody, , , elseBody] = r.v
  return ok(attachSpan({ tag: "if" as const, cond, thenBody, elseBody }, spanBetween(ts, i, r.pos)), r.pos)
}
// `if let [Enum.]Tag[(b1, …)| b1 …] = scrut { A } else { B }` (or `then A else B`) —
// variant test-and-bind (Rust style). Lowers to a 2-arm `match` node so it shares
// `match`'s lazy `if`-chain compilation, `is_fork` safety guard, and enum binder typing.
const makeIfLet = (condP: () => P<Expr>, condStopP: () => P<Expr>, bodyP: () => P<Expr>, selfP: () => P<Expr>): P<Expr> => (ts, i) => {
  const headOf = (scrutP: () => P<Expr>) => seq(
    kwP("if"), idVarP("let"), patP,
    nl(punctP("=")), skipNl, lazy(scrutP),
  )(ts, i)
  let head = headOf(condStopP)
  const braced = head.ok && braceAhead(ts, head.pos)
  if (!braced) head = headOf(condP)
  if (!head.ok) return head
  const [, , pat, , , scrut] = head.v
  let thenBody: Expr, elseBody: Expr, endPos: Pos
  if (braced) {
    const br = bracedBranches(bodyP, selfP)(ts, head.pos)
    if (!br.ok) return br
    thenBody = br.v.thenBody; elseBody = br.v.elseBody; endPos = br.pos
  } else {
    const r = seq(
      nl(kwP("then")), skipNl, lazy(bodyP),
      nl(kwP("else")), skipNl, lazy(bodyP),
    )(ts, head.pos)
    if (!r.ok) return r
    thenBody = r.v[2]; elseBody = r.v[5]; endPos = r.pos
  }
  const wrappedThen = wrapPatDestructs(pat.destructs, thenBody)
  const arm: Arm = { pat: pat.pat, binders: pat.binders, body: wrappedThen }
  if (pat.enumType) arm.enumType = pat.enumType
  if (pat.kind) arm.kind = pat.kind
  if (pat.litVal) arm.litVal = pat.litVal
  return ok(attachSpan({ tag: "match" as const, cond: scrut, arms: [arm, { pat: "_", binders: [], body: elseBody }], ifLet: true }, spanBetween(ts, i, endPos)), endPos)
}
const ifP: P<Expr> = alt(makeIfLet(() => app, () => condApp, () => matchExpr, () => ifP), makeIf(() => app, () => condApp, () => matchExpr, () => ifP))
const lineIfP: P<Expr> = alt(makeIfLet(() => lineApp, () => lineCondApp, () => lineExpr, () => lineIfP), makeIf(() => lineApp, () => lineCondApp, () => lineExpr, () => lineIfP))

// Build the leaf-based cons-chain `t e1 (t e2 (... tail))` — cons = `t a b` (fork),
// nil = leaf — matching the library's cons/nil (§2.6 arrays).
function mkConsChain(elems: Expr[], tail: Expr = { tag: "leaf" }): Expr {
  let acc: Expr = tail
  for (let k = elems.length - 1; k >= 0; k--)
    acc = { tag: "app", f: { tag: "app", f: { tag: "leaf" }, x: elems[k] }, x: acc }
  return acc
}

// Out-of-band marker for `[ ... ]` list literals (like `spanOf`, keeps AST structural equality unchanged).
const listLiterals = new WeakSet<Expr>()
export const isListLiteral = (e: Expr): boolean => listLiterals.has(e)
const markListLiteral = (e: Expr): Expr => { listLiterals.add(e); return e }

// Array literal: `[ e1, e2, ... ]` or cons spread `[ h, ...t ]`. Empty `[]` is nil.
const arrayP: P<Expr> = (ts, i) => {
  const open = punctP("[")(ts, i)
  if (!open.ok) return open
  let pos = open.pos
  while (ts[pos].t === "nl") pos++
  if (ts[pos].t === "punct" && (ts[pos] as any).v === "]")
    return ok(markListLiteral({ tag: "leaf" }), pos + 1)
  const elems: Expr[] = []
  let spreadTail: Expr = { tag: "leaf" }
  for (;;) {
    while (ts[pos].t === "nl") pos++
    if (ts[pos].t === "punct" && (ts[pos] as any).v === "...") {
      const tailR = lazy(() => expr)(ts, pos + 1)
      if (!tailR.ok) return tailR
      spreadTail = tailR.v
      pos = tailR.pos
      while (ts[pos].t === "nl") pos++
      break
    }
    const elR = lazy(() => expr)(ts, pos)
    if (!elR.ok) return elR
    elems.push(elR.v)
    pos = elR.pos
    const sep = commaP(ts, pos)
    if (sep.ok) {
      pos = sep.pos
      while (ts[pos].t === "nl") pos++
      if (ts[pos].t === "punct" && (ts[pos] as any).v === "]") break
      continue
    }
    break
  }
  while (ts[pos].t === "nl") pos++
  const close = punctP("]")(ts, pos)
  if (!close.ok) return close
  return ok(markListLiteral(mkConsChain(elems, spreadTail)), close.pos)
}

// Expression parser inside `< Tag : T, ... >` where bare `>` closes the sum type rather than infix `>`.
const sumTypeExpr: P<Expr> = makeExpr(app, false)

// sumVariant = IDENT (":" sumTypeExpr)? — `Tag : T` is a single-arg variant, `Tag` is
// nullary. The payload type is a full `sumTypeExpr` (newlines are insignificant inside
// `<…>`, like array elements), compiled in TYPE position by the desugar.
const sumVariantP: P<SumVariant> = nl((ts, i) => {
  if (ts[i].t === "id" && (ts[i] as any).v === "_") return err(`sum variant cannot be '_'`, i)
  const r = idP(ts, i)
  if (!r.ok) return r
  const name = r.v
  let pos = r.pos
  let type: Expr | null = null
  const colon = nl(punctP(":"))(ts, pos)
  if (colon.ok) {
    let p2 = colon.pos
    while (ts[p2].t === "nl") p2++
    // `[A, B]` after the colon is a positional slot LIST, not one payload of list type.
    const slots = slotListP(ts, p2)
    if (slots.ok) return ok({ name, type: null, types: slots.v }, slots.pos)
    const one = seq(skipNl, lazy(() => sumTypeExpr))(ts, colon.pos)
    if (one.ok) { type = one.v[1] as Expr; pos = one.pos }
  }
  return ok({ name, type }, pos)
})

// slotListP: `[ T1, T2, … ]` as a LIST of type expressions (the array literal parser
// folds to a cons-chain immediately, which loses the element boundaries).
const slotListP: P<Expr[]> = (ts, i) => {
  const open = punctP("[")(ts, i)
  if (!open.ok) return open
  let pos = open.pos
  while (ts[pos].t === "nl") pos++
  if (ts[pos].t === "punct" && (ts[pos] as any).v === "]") return ok([] as Expr[], pos + 1)
  const elemsR = sepBy1(nl(lazy(() => expr)), commaP)(ts, pos)
  if (!elemsR.ok) return elemsR
  pos = elemsR.pos
  while (ts[pos].t === "nl") pos++
  const close = punctP("]")(ts, pos)
  if (!close.ok) return close
  return ok(elemsR.v as Expr[], close.pos)
}

// Sum-type literal: `< variant (COMMA variant)* COMMA? >` (COMMA = "," or NEWLINE,
// like record fields). Empty `<>` is the empty sum (⊥). Desugars in compile.ts to
// `Coproduct [pair "Tag" [T]…]` — the DUAL of recType → Telescope. `>` is a token
// distinct from `->`/`=>`, so a variant's `expr` type (incl. `A -> B`) stops cleanly
// at the closing `>`.
const sumTypeP: P<Expr> = (ts, i) => {
  const open = punctP("<")(ts, i)
  if (!open.ok) return open
  let pos = open.pos
  while (ts[pos].t === "nl") pos++
  if (ts[pos].t === "punct" && (ts[pos] as any).v === ">") // empty <>
    return ok({ tag: "sumType", variants: [] }, pos + 1)
  const varsR = sepBy1(sumVariantP, commaP)(ts, pos)
  if (!varsR.ok) return varsR
  pos = varsR.pos
  const trail = commaP(ts, pos) // optional trailing COMMA (sepBy1 leaves it unconsumed)
  if (trail.ok) pos = trail.pos
  while (ts[pos].t === "nl") pos++
  const close = punctP(">")(ts, pos)
  if (!close.ok) return close
  const dup = duplicateName(varsR.v)
  if (dup) return err(`duplicate sum variant '${dup}'`, i)
  return ok({ tag: "sumType" as const, variants: varsR.v }, close.pos)
}

// field = IDENT (":" expr)? ":=" valParser
// Fields carry their 1-based source extent (line of the name token, line of
// the last value token), so downstream tooling can attribute a declaration
// to its source lines — like the equation items' `line`.
// `: T` is the checked annotation; `:: T` is a DOC annotation — parsed for
// structure, never resolved or verified, so it may use vocabulary not in scope.
const annP: P<{ doc: boolean; ty: Expr }> = alt<{ doc: boolean; ty: Expr }>(
  map(seq(nl(punctP("::")), skipNl, lazy(() => expr)), ([, , ty]) => ({ doc: true, ty })),
  map(seq(nl(punctP(":")), skipNl, lazy(() => expr)), ([, , ty]) => ({ doc: false, ty })),
)
// `:=>` assigns THROUGH the annotation's binders: the leading thin-binder chain
// of the (checked or doc) annotation names the parameters, and the body is the
// result under them — the parser wraps it in the same fat lambdas the writer
// would have spelled, so the value tree is identical to the hand-written form.
const asnP: P<{ bind: boolean }> = alt<{ bind: boolean }>(
  map(nl(punctP(":=>")), () => ({ bind: true })),
  map(nl(punctP(":=")), () => ({ bind: false })),
)
const bindWrap = (ann: { ty: Expr } | null | undefined, value: Expr, recName: string | null = null): Expr => {
  if (!ann) throw new Error(`parse: ':=>' requires a ':' or '::' annotation to bind parameters from`)
  // Bind the leading run of NAMED parameters only; the first unnamed arrow
  // (`A -> …`) ends the run, leaving a point-free remainder. Wrapping an
  // unnamed arrow would eta-expand and change the value tree. Binder GROUPS
  // are preserved: under `rec`, the LAST named group loops inside the fix
  // and earlier groups become plain outer lambdas (the partial-fixpoint
  // shape, `{step, base} => fix ({name, xs} => …)`) — the annotation's group
  // spelling is meaning-free for the checked type, so grouping carries the
  // split. One group = the full-arity fixpoint.
  const groups: Param[][] = []
  let ty = ann.ty
  outer: while (true) {
    // Skip erased `Implicit` binders (`[A, B] -> ...` or `Implicit({A} => ...)`)
    // since Implicit type parameters do not take runtime lambda arguments.
    if (
      ty.tag === "app"
      && ty.f.tag === "var"
      && (ty.f.name === "Implicit" || ty.f.name === sugarVarName("Implicit"))
      && ty.x.tag === "binder" && ty.x.fat
    ) {
      ty = ty.x.body
      continue
    }
    if (ty.tag === "binder" && !ty.fat) {
      const g: Param[] = []
      for (const p of ty.params) {
        if (p.name === null) { if (g.length > 0) groups.push(g); break outer }
        g.push({ name: p.name, type: null, doc: p.type })
      }
      groups.push(g)
      ty = ty.body
      continue
    }
    break
  }
  if (groups.length === 0) throw new Error(`parse: ':=>' needs leading named binder parameters ({x : A} -> …) to bind from`)
  if (recName === null)
    return { tag: "binder", fat: true, params: groups.flat(), body: value }
  const loop: Expr = { tag: "app", f: { tag: "var", name: "fix" },
    x: { tag: "binder", fat: true, params: [{ name: recName, type: null }, ...groups[groups.length - 1]], body: value } }
  const outerParams = groups.slice(0, -1).flat()
  return outerParams.length === 0 ? loop : { tag: "binder", fat: true, params: outerParams, body: loop }
}
const makeFieldP = (valParser: P<Expr>, allowQualified = false, ownerType?: string): P<{ tag: "field"; name: string; type: Expr | null; docType?: Expr; value: Expr; proof?: Expr; faced?: boolean; keyExpr?: Expr; recordField?: { type: string; field: string; fieldType: Expr | null }; line?: number; endLine?: number }> =>
  nl((ts, i) => {
    // `#name := v` marks the record's FACE field (compiled through the
    // scope-bound `faced` former; see the recValue case in expr.ts).
    // `(K) := v` keys the field by the expression's VALUE (a tree, typically a
    // type) instead of a name; such fields bind no name.
    // Top-level `Type.method := v` binds a qualified type method (same dispatch
    // table as `record` accessors, src/elab/fields.ts).
    const keyP: P<{ name: string; keyExpr?: Expr; recordField?: { type: string; field: string; fieldType: Expr | null } }> = (ts2, j) => {
      const id = idP(ts2, j)
      if (id.ok) {
        if (allowQualified && ts2[id.pos]?.t === "punct" && (ts2[id.pos] as any).v === ".") {
          const fld = idP(ts2, id.pos + 1)
          if (fld.ok)
            return ok({ name: `${id.v}.${fld.v}`, recordField: { type: id.v, field: fld.v, fieldType: null } }, fld.pos)
        }
        if (ownerType)
          return ok({ name: `${ownerType}.${id.v}`, recordField: { type: ownerType, field: id.v, fieldType: null } }, id.pos)
        return ok({ name: id.v }, id.pos)
      }
      if (ts2[j].t === "punct" && (ts2[j] as any).v === "(") {
        const e = lazy(() => expr)(ts2, j + 1)
        if (!e.ok) return e
        const close = nl(punctP(")"))(ts2, e.pos)
        if (!close.ok) return close
        return ok({ name: "", keyExpr: e.v }, close.pos)
      }
      return err("expected field name or (key)", j)
    }
    const r = seq(optional(punctP("#")), keyP,
      optional(annP),
      asnP, skipNl, lazy(() => valParser))(ts, i)
    if (!r.ok) return r
    const [hash, key, ann, asn, , value] = r.v
    let pos = r.pos
    let proof: Expr | undefined
    const checkedType = ann && !ann.doc ? ann.ty : null
    let byPos = pos
    while (ts[byPos]?.t === "nl") byPos++
    const byTok = ts[byPos]
    const afterByTok = ts[byPos + 1]
    const isByDecl = afterByTok?.t === "punct" && ((afterByTok as any).v === ":" || (afterByTok as any).v === "::" || (afterByTok as any).v === ":=" || (afterByTok as any).v === ":=>" || (afterByTok as any).v === "=")
    if (checkedType !== null && byTok?.t === "id" && byTok.v === "by" && !isByDecl) {
      const afterBy = skipNl(ts, byPos + 1).pos
      const pfR = valParser(ts, afterBy)
      if (!pfR.ok) return err(`line ${tokLine(ts, byPos)}: expected proof expression after 'by'`, byPos)
      proof = pfR.v
      pos = pfR.pos
    }
    return ok({
      tag: "field" as const, name: key.name, keyExpr: key.keyExpr,
      type: checkedType, docType: ann && ann.doc ? ann.ty : undefined,
      value: asn.bind ? bindWrap(ann, value) : value,
      ...(proof ? { proof } : {}),
      faced: hash != null ? true : undefined,
      recordField: key.recordField,
      line: tokLine(ts, i), endLine: endTokLine(ts, pos),
    }, pos)
  })
const bracedFieldP = makeFieldP(lineExpr, false)
const topFieldP = makeFieldP(lazy(() => expr), true)

// --- Braced member combinators (let/test/open/field inside { ... }) ---
// Each parses one member + trailing SEMI, returning a RecMember.

// Expand (possibly nested) right-paired tuple destructuring `(a, (b, c))` over temporary binding `tmp`.
const expandPairDestruct = (pat: TuplePat[], tmp: string, first: RecMember): RecMember[] => {
  const out: RecMember[] = [first]
  const lets: { name: string; body: Expr }[] = []
  emitPairBindings(pat, { tag: "var", name: tmp }, lets, tmp)
  for (const l of lets) out.push({ tag: "let", name: l.name, type: null, body: l.body })
  return out
}

const tupleNamesP: P<TuplePat[]> = tuplePatP

// Braced `let` is the LEXICAL binding form (desugars to a lambda redex / a scoped
// member); supports `let x [: T] := e`, `let rec f [: T] := e` (and `:=>`),
// and right-nested pair destructuring `let (a, b, ...) := e`.
const bracedLetP: P<RecMember | RecMember[]> = (ts, i) => {
  const kw = idVarP("let")(ts, i)
  if (!kw.ok) return kw
  const recKw = idVarP("rec")(ts, kw.pos)
  const isRec = recKw.ok
  const afterKw = isRec ? recKw.pos : kw.pos
  if (!isRec) {
    const tup = seq(tupleNamesP, nl(punctP(":=")), skipNl, lazy(() => lineExpr), semiP)(ts, afterKw)
    if (tup.ok) {
      const tmp = `__tup_${i}`
      return ok(expandPairDestruct(tup.v[0], tmp, { tag: "let", name: tmp, type: null, body: tup.v[3] }), tup.pos)
    }
    // Named record destructuring: `let { a, b := bb } := e` or `let Type { a, b := bb } := e`
    let rp = afterKw
    while (ts[rp]?.t === "nl") rp++
    if (ts[rp]?.t === "id" && ts[rp + 1]?.t === "punct" && (ts[rp + 1] as any).v === "{") rp++
    if (ts[rp]?.t === "punct" && (ts[rp] as any).v === "{") {
      const recFieldPatP = nl(map(
        seq(idP, optional(seq(nl(punctP(":=")), skipNl, idP))),
        ([field, rename]) => ({ field, bind: rename ? rename[2] : field }),
      ))
      const recPat = seq(punctP("{"), skipNl, sepBy1(recFieldPatP, commaP), optional(commaP), nl(punctP("}")), nl(punctP(":=")), skipNl, lazy(() => lineExpr), semiP)(ts, rp)
      if (recPat.ok) {
        const tmp = `__rec_${i}`
        const members: RecMember[] = [{ tag: "let", name: tmp, type: null, body: recPat.v[7] }]
        for (const f of recPat.v[2]) {
          if (f.bind !== "_") {
            members.push({ tag: "let", name: f.bind, type: null, body: { tag: "proj", target: { tag: "var", name: tmp }, field: f.field } })
          }
        }
        return ok(members, recPat.pos)
      }
    }
  }
  const plain = seq(nl(idP),
    optional(seq(nl(punctP(":")), skipNl, lazy(() => expr))),
    asnP, skipNl, lazy(() => lineExpr), semiP)(ts, afterKw)
  if (!plain.ok) return plain
  const [name, ann, asn, , rawBody] = plain.v
  const annTy = ann ? ann[2] : null
  let body: Expr = asn.bind
    ? bindWrap(annTy ? { ty: annTy } : null, rawBody, isRec ? name : null)
    : rawBody
  if (isRec && !asn.bind) {
    body = {
      tag: "app",
      f: { tag: "var", name: "fix" },
      x: { tag: "binder", fat: true, params: [{ name, type: null, ...(annTy ? { doc: annTy } : {}) }], body },
    }
  }
  return ok({ tag: "let" as const, name, type: annTy, body, ...(isRec ? { isRec: true } : {}) }, plain.pos)
}

// Shared post-parse checks for an equation's lhs. A bare-atom lhs is almost always
// a typo for a `:=` declaration, and a `let`-headed equation is the retired legacy
// binding spelling — reject both with targeted messages. Returns null when fine.
function equationLhsError(lhs: Expr): string | null {
  let hd: Expr = lhs
  while (hd.tag === "app") hd = hd.f
  if (hd.tag === "var" && hd.name === "let")
    return "'let NAME = value' is no longer a binding — write 'let NAME := value'"
  if (lhs.tag === "var" || lhs.tag === "num" || lhs.tag === "str" || lhs.tag === "leaf" || lhs.tag === "hole")
    return "'lhs = rhs' is the equation (test) item and needs a compound lhs (write 'test lhs = rhs'); for a binding, use ':='"
  return null
}

// The braced equation member: `lhs = rhs` (conventionally `test lhs = rhs`; the
// `test` prefix is the prelude identity, an ordinary value in the lhs).
const bracedEquationP: P<RecMember> = (ts, i) => {
  const lhsR = testMarked(lineExprNoEq)(ts, i)
  if (!lhsR.ok) return lhsR
  const eqR = nl(punctP("="))(ts, lhsR.pos)
  if (!eqR.ok) return eqR
  const bad = equationLhsError(lhsR.v)
  if (bad) return err(bad, lhsR.pos)
  const restR = seq(skipNl, lazy(() => lineExpr), semiP)(ts, eqR.pos)
  if (!restR.ok) return restR
  return ok({ tag: "test" as const, lhs: lhsR.v, rhs: restR.v[1], line: tokLine(ts, i) }, restR.pos)
}

const bracedOpenP: P<RecMember> = map(
  seq(kwP("open"), skipNl, lazy(() => lineExpr), semiP),
  ([, , e]) => ({ tag: "open" as const, expr: e }),
)

// The arrow member `x <- e` or `(a, b, ...) <- e`: monadic bind inside a BLOCK.
// Desugars to `eff_bind e ({x} -> rest-of-block)`.
const bracedBindP: P<RecMember | RecMember[]> = (ts, i) => {
  const tup = seq(tupleNamesP, nl(punctP("<-")), skipNl, lazy(() => lineExpr), semiP)(ts, i)
  if (tup.ok) {
    const tmp = `__tup_${i}`
    return ok(expandPairDestruct(tup.v[0], tmp, { tag: "bind", name: tmp, expr: tup.v[3] }), tup.pos)
  }
  const plain = seq(idP, nl(punctP("<-")), skipNl, lazy(() => lineExpr), semiP)(ts, i)
  if (!plain.ok) return plain
  return ok({ tag: "bind" as const, name: plain.v[0], expr: plain.v[3] }, plain.pos)
}

// recValue field separator: ";" | "," | NEWLINE. recValues historically used
// SEMI/newline; "," is also accepted so named-argument calls read naturally
// (`f { host := "h", port := 8000 }`, the design-doc spelling).
const fieldSepP: P<null> = (ts, i) => {
  const c = commaP(ts, i)
  return c.ok ? c : semiP(ts, i)
}

// bracedFieldP already defined above; wrap it as a RecMember with optional separator.
const bracedFieldMemberP: P<RecMember> = (ts, i) => {
  const r = bracedFieldP(ts, i)
  if (!r.ok) return r
  let pos = r.pos
  const s = fieldSepP(ts, pos)
  if (s.ok) pos = s.pos
  return ok(r.v as RecMember, pos)
}

// Field pun (Rust-style shorthand): a bare IDENT member is `name := name`,
// the name resolving in the OUTER scope (a field's value compiles before its
// name binds). Only meaningful alongside at least one real `:=` field —
// unifiedBracedInner reinterprets or rejects puns in field-less bodies.
const bracedPunP: P<RecMember> = (ts, i) => {
  const r = idP(ts, i)
  if (!r.ok) return r
  const name = r.v
  if (name === "_") return err("'_' cannot be a field pun", i)
  const punMember = { tag: "field" as const, name, type: null, value: { tag: "var" as const, name }, pun: true }
  const s = fieldSepP(ts, r.pos)
  if (s.ok) return ok(punMember as RecMember, s.pos)
  if (ts[r.pos].t === "punct" && (ts[r.pos] as any).v === "}")
    return ok(punMember as RecMember, r.pos)
  return err("bare identifier is not a member (pun needs ';', ',', newline, or '}')", i)
}

// Standalone `i++` / `i--` block statements: lexical rebinding sugar for
// `let i := i + 1` / `let i := i - 1` (pure shadow rebind, zero mutation).
const bracedIncDecP: P<RecMember> = (ts, i) => {
  const idR = idP(ts, i)
  if (!idR.ok || idR.v === "_") return err("expected identifier before ++/--", i)
  const tok = ts[idR.pos]
  if (!(tok?.t === "punct" && ((tok as any).v === "++" || (tok as any).v === "--")))
    return err("expected ++ or --", idR.pos)
  const op = (tok as any).v as "++" | "--"
  const sepR = semiP(ts, idR.pos + 1)
  if (!sepR.ok) return sepR
  const body = op === "++"
    ? INFIX_DESUGAR["+"]({ tag: "var", name: idR.v }, { tag: "num", value: 1 })
    : INFIX_DESUGAR["-"]({ tag: "var", name: idR.v }, { tag: "num", value: 1 })
  return ok({ tag: "let" as const, name: idR.v, type: null, body: attachSpan(body, spanBetween(ts, i, idR.pos + 1)) }, sepR.pos)
}

// Bare discard statement inside a monadic `<-` block: `expr;` (when not the final
// expression before `}`) desugars to `_ <- expr;`.
const bracedDiscardBindP: P<RecMember> = (ts, i) => {
  const eR = lazy(() => lineExpr)(ts, i)
  if (!eR.ok) return eR
  const sepR = semiP(ts, eR.pos)
  if (!sepR.ok) return sepR
  let next = sepR.pos
  while (ts[next]?.t === "nl") next++
  if (!ts[next] || (ts[next].t === "punct" && (ts[next] as any).v === "}"))
    return err("final expression of block is not a discard bind", i)
  return ok({ tag: "bind" as const, name: "_", expr: eR.v }, sepR.pos)
}

const bracedMemberP: P<RecMember | RecMember[]> = nl(alt<RecMember | RecMember[]>(bracedLetP, bracedOpenP, bracedBindP, bracedIncDecP, bracedFieldMemberP, bracedEquationP, bracedPunP))
const bracedBindBlockMemberP: P<RecMember | RecMember[]> = nl(alt<RecMember | RecMember[]>(bracedLetP, bracedOpenP, bracedBindP, bracedIncDecP, bracedDiscardBindP))

// A lexical `let V := < Tag : T, … >` (possibly parameterized) also binds each
// variant's constructor, as extra lets right after it: nullary `Tag := inj "Tag" t`,
// payload `Tag := inj "Tag"`. Mirrors the item-level auto-declaration
// (elab/driver.ts) except for scoping: a block let SHADOWS an outer name — the
// item-level skip-if-in-scope rule exists to type pre-existing exported
// constructors, which has no block-local analogue.
// sumCtorExpr: a variant's constructor. Nullary `Tag := inj "Tag" t`; one slot the
// η-form `inj "Tag"`; n slots a binder building the right-nested payload the
// positional reader expects (`{a0,a1} -> inj "Tag" (pair a0 a1)`).
export const sumCtorExpr = (v: SumVariant): Expr => {
  const injTag: Expr = { tag: "app", f: { tag: "var", name: "inj" }, x: { tag: "str", value: v.name } }
  const n = v.types ? v.types.length : (v.type != null ? 1 : 0)
  if (n === 0) return { tag: "app", f: injTag, x: { tag: "leaf" } }
  if (n === 1) return injTag
  const names = Array.from({ length: n }, (_, k) => `a${k}`)
  let payload: Expr = { tag: "var", name: names[n - 1] }
  for (let k = n - 2; k >= 0; k--)
    payload = { tag: "app", f: { tag: "app", f: { tag: "var", name: "pair" }, x: { tag: "var", name: names[k] } }, x: payload }
  return { tag: "binder", fat: true, params: names.map(nm => ({ name: nm, type: null })), body: { tag: "app", f: injTag, x: payload } }
}

const expandSumLetCtors = (members: RecMember[]): RecMember[] => {
  if (!members.some(m => m.tag === "let")) return members
  const out: RecMember[] = []
  for (const m of members) {
    out.push(m)
    if (m.tag !== "let") continue
    let body: Expr = m.body
    while (body.tag === "binder") body = body.body
    if (body.tag !== "sumType" || body.variants.length === 0) continue
    for (const sv of body.variants)
      out.push({ tag: "let", name: sv.name, type: null, body: sumCtorExpr(sv) })
  }
  return out
}

// Tracks nesting inside monadic `<-` blocks so nested `if`/`match` branches
// (e.g. `if (k == "num") { eat; pure(...) }`) also allow bare discard statements.
let bindBlockDepth = 0

// True if a brace body contains a top-level record field (`name := ...` not preceded by `let`).
function scanForRecordFieldInBlock(ts: Tok[], q: number): boolean {
  let depth = 0
  let prevId = ""
  while (q < ts.length && ts[q].t !== "eof") {
    const tk = ts[q]
    if (tk.t === "punct") {
      const v = (tk as any).v
      if (v === "(" || v === "call(" || v === "{" || v === "[" || v === "idx[" || v === "<->[") depth++
      else if (v === ")" || v === "}" || v === "]") { if (depth === 0) return false; depth-- }
      else if (depth === 0 && v === ":=" && prevId !== "let") return true
      if (depth === 0 && (v === ";" || v === ",")) prevId = ""
    } else if (depth === 0 && tk.t === "id") {
      if (prevId === "") prevId = (tk as any).v
    } else if (depth === 0 && tk.t === "nl") {
      prevId = ""
    }
    q++
  }
  return false
}

// Unified braced body parser: handles blocks, recValues, and mixed members.
// Parses members (let/test/open/field). Then:
//   - If any `:=` field found → recValue (fields are exports, lets are private stmts)
//   - If no `:=` field and trailing expr → block (desugar as App(Binder, ...))
//   - If no `:=` field and no trailing expr → empty recValue
const unifiedBracedInner: P<Expr> = (ts, startPos) => {
  const isBindBlock = scanForBindInBlock(ts, startPos)
    || (bindBlockDepth > 0 && !scanForRecordFieldInBlock(ts, startPos))
  if (isBindBlock) bindBlockDepth++
  try {
  const membersR = many(isBindBlock ? bracedBindBlockMemberP : bracedMemberP)(ts, startPos)
  if (!membersR.ok) return membersR
  const flatMembers: RecMember[] = []
  for (const m of membersR.v) {
    if (Array.isArray(m)) flatMembers.push(...m)
    else flatMembers.push(m)
  }
  const members = expandSumLetCtors(flatMembers)
  let pos = membersR.pos

  // Field puns only make sense alongside a real `:=` field. In a field-less
  // body, a single FINAL pun is really the block's trailing expression
  // (e.g. `{ let a = t; a }`); anything else is an error.
  let preTrailing: Expr | null = null
  const isPun = (m: RecMember) => m.tag === "field" && (m as any).pun === true
  const realFieldCount = members.filter(m => m.tag === "field" && !isPun(m)).length
  const punCount = members.filter(isPun).length
  if (realFieldCount === 0 && punCount > 0) {
    const last = members[members.length - 1]
    if (punCount === 1 && isPun(last)) {
      members.pop()
      preTrailing = { tag: "var", name: (last as any).name }
    } else {
      return err("bare identifier member (field pun) needs a sibling ':=' field", startPos)
    }
  }

  const exportedFields: NamedField[] = []
  // Block steps in member ORDER: lexical lets and monadic binds interleave.
  type BlockStep = { k: "let"; name: string; type: Expr | null; body: Expr; isRec?: boolean } | { k: "bind"; name: string; expr: Expr }
  const steps: BlockStep[] = []
  for (const m of members) {
    if (m.tag === "field") {
      // Computed-key fields all share the empty name; their identity is the
      // key expression, so the name-duplicate check skips them.
      if (!(m as any).keyExpr && exportedFields.some(f => f.name === m.name && !f.keyExpr))
        return err(`duplicate exported field '${m.name}'`, startPos)
      exportedFields.push({ name: m.name, type: m.type, value: m.value!, faced: (m as any).faced, keyExpr: (m as any).keyExpr }) // braced fields always carry a value
    }
    if (m.tag === "let") steps.push({ k: "let", name: m.name, type: m.type, body: m.body, isRec: m.isRec })
    if (m.tag === "bind") steps.push({ k: "bind", name: m.name, expr: m.expr })
  }
  const hasBinds = steps.some(s => s.k === "bind")
  if (hasBinds && exportedFields.length > 0)
    return err("'<-' is a block member (monadic bind), not valid in a record literal", startPos)

  while (ts[pos].t === "nl") pos++

  const hasNonFieldMembers = members.some(m => m.tag !== "field")
  const membersOrUndef = hasNonFieldMembers ? members : undefined

  // If we have exported fields → recValue
  if (exportedFields.length > 0) {
    if (!(ts[pos].t === "punct" && (ts[pos] as any).v === "}"))
      return err(`expected '}', got ${describe(ts[pos])}`, pos)
    pos++
    const rv: Expr = { tag: "recValue", fields: exportedFields }
    if (membersOrUndef) (rv as any).members = membersOrUndef
    return ok(rv, pos)
  }

  // No exported fields: "}" → empty recValue, or trailing expr → block
  if (preTrailing === null && ts[pos].t === "punct" && (ts[pos] as any).v === "}") {
    if (hasBinds)
      return err("a block with '<-' needs a final expression (the computation's result)", pos)
    pos++
    const rv: Expr = { tag: "recValue", fields: [] }
    if (membersOrUndef) (rv as any).members = membersOrUndef
    return ok(rv, pos)
  }

  if (preTrailing === null && steps.length === 0 && members.length === 0)
    return err(`expected '}' or expression, got ${describe(ts[pos])}`, pos)

  // Block with trailing expression (a converted final pun arrives pre-parsed).
  let trailing: Expr
  if (preTrailing !== null) {
    trailing = preTrailing
  } else {
    const trailR = expr(ts, pos)
    if (!trailR.ok) return trailR
    trailing = trailR.v
    pos = trailR.pos
    const s = semiP(ts, pos)
    if (s.ok) pos = s.pos
  }
  while (ts[pos].t === "nl") pos++
  if (!(ts[pos].t === "punct" && (ts[pos] as any).v === "}"))
    return err(`expected '}', got ${describe(ts[pos])}`, pos)
  pos++

  // If the block contains test/open members, the simple App(Binder, val)
  // desugaring would drop them — they have no Expr-level placeholder.
  // Preserve them by emitting a recValue with a `trailing` body; compile.ts
  // processes members (let/test/open) in order then evaluates `trailing`
  // in the resulting scope, returning its value. This makes Q2 (inline
  // tests in blocks) work without changing the desugaring for plain
  // let-blocks (which still produce App(Binder, val) for back-compat).
  const hasTestOrOpen = members.some(m => m.tag === "test" || m.tag === "open")
  if (hasTestOrOpen) {
    if (hasBinds)
      return err("'<-' cannot mix with test/open members in one block (yet)", startPos)
    const rv: Expr = { tag: "recValue", fields: [], members, trailing }
    return ok(rv, pos)
  }

  // Desugar block: right-to-left wrap trailing expr in nested App(Binder, body).
  // A `let` step is the lexical redex; a `<-` step is the monadic graft
  // `eff_bind e ({x} -> rest)` (steps interleave in member order).
  let result: Expr = trailing
  for (let i = steps.length - 1; i >= 0; i--) {
    const s = steps[i]
    if (s.k === "let") {
      const val: Expr = s.type
        ? { tag: "ann", expr: s.body, type: s.type, letName: s.name, ...(s.isRec ? { isRec: true } : {}) }
        : s.body
      result = {
        tag: "app",
        f: { tag: "binder", fat: true, params: [{ name: s.name, type: null }], body: result },
        x: val,
      }
    } else {
      result = {
        tag: "app",
        f: { tag: "app", f: { tag: "var", name: "@sugar:eff_bind" }, x: s.expr },
        x: { tag: "binder", fat: true, params: [{ name: s.name === "_" ? null : s.name, type: null }], body: result },
      }
    }
  }
  return ok(result, pos)
  } finally {
    if (isBindBlock) bindBlockDepth--
  }
}


// Parse bare recType: {a, b, c} or {a, b, c : T} (spread type).
const bareRecTypeInner: P<Expr> = (ts, i) => {
  const r = seq(
    sepBy1(nl(idP), nl(punctP(","))),
    optional(seq(nl(punctP(":")), skipNl, lazy(() => expr))),
    nl(punctP("}")),
  )(ts, i)
  if (!r.ok) return r
  const [names, ann] = r.v
  const fields = names.map(name => ({ name, type: ann ? ann[2] : null }))
  const dup = duplicateName(fields)
  if (dup) return err(`duplicate record field '${dup}'`, i)
  return ok({ tag: "recType" as const, fields }, r.pos)
}

// Disambiguate braced content after seeing "{".
// Peek at the first member to determine: recValue/block, binder, or recType.
// Parameterized by binderParser so braced (normal) and lineBraced share one function.
function parseBraced(binderParser: P<Expr>): P<Expr> {
  return (ts, i) => {
    if (!(ts[i].t === "punct" && (ts[i] as any).v === "{"))
      return err(`expected '{', got ${describe(ts[i])}`, i)
    let pos = i + 1
    while (ts[pos].t === "nl") pos++

    // Empty braces → empty recValue
    if (ts[pos].t === "punct" && (ts[pos] as any).v === "}") {
      return ok({ tag: "recValue" as const, fields: [] }, pos + 1)
    }

    // Spread record/settings update: `{ ...base, k := v, ... }`
    if (ts[pos].t === "punct" && (ts[pos] as any).v === "...") {
      const baseR = seq(skipNl, lazy(() => expr))(ts, pos + 1)
      if (!baseR.ok) return baseR
      let p2 = baseR.pos
      const fields: NamedField[] = [{ name: "...", type: null, value: baseR.v[1] }]
      while (true) {
        const sep = commaP(ts, p2)
        if (sep.ok) p2 = sep.pos
        while (ts[p2]?.t === "nl") p2++
        if (ts[p2]?.t === "punct" && (ts[p2] as any).v === "}") {
          return ok(attachSpan({ tag: "recValue" as const, fields }, spanBetween(ts, i, p2 + 1)), p2 + 1)
        }
        const fm = bracedFieldP(ts, p2)
        if (!fm.ok) return fm
        fields.push(fm.v)
        p2 = fm.pos
      }
    }

    // A keyword-first brace is a body: a keyword can name neither a binder
    // param nor a record-type field. `open` heads a member; `if`/`match`/`use`
    // head a trailing expression the member parser cannot see, so try the bare
    // `{ expr }` form first (as braceBlockP does), then the unified body.
    // `let`/`test` members are plain identifiers, classified structurally by
    // classifyBracedContent below.
    if (ts[pos].t === "kw") {
      const exprForm = seq(lazy(() => expr), skipNl, punctP("}"))(ts, pos)
      if (exprForm.ok) return ok(exprForm.v[0], exprForm.pos)
      const r = unifiedBracedInner(ts, pos)
      if (r.ok) return r
      const rt = recTypeInner(ts, pos)
      if (rt.ok) return rt
      return r
    }

    const shape = classifyBracedContent(ts, pos)
    if (shape === "recValue") {
      // A `:=`-bearing brace followed by `->` is a binder whose params have
      // defaults (`{ y : B := d } -> body`), not a record value. Try the binder
      // parser first in that case; it only succeeds with a trailing ARROW, so a
      // plain recValue (no arrow) still falls through to unifiedBracedInner.
      if (bracedFollowedByArrow(ts, pos)) {
        const b = binderParser(ts, pos)
        if (b.ok) return b
      }
      const r = unifiedBracedInner(ts, pos)
      if (r.ok) return r
      const rt = recTypeInner(ts, pos)
      if (rt.ok) return rt
      return r
    }
    if (shape === "binder") {
      const binderAttempt = binderParser(ts, pos)
      if (binderAttempt.ok) return binderAttempt
      const bare = bareRecTypeInner(ts, pos)
      if (bare.ok) return bare
      const exprForm = seq(lazy(() => expr), skipNl, punctP("}"))(ts, pos)
      if (exprForm.ok) return ok(exprForm.v[0], exprForm.pos)
      return bare
    }
    // recTypeOrBinder: try binder first (needs "}" then ARROW), fall back to recType.
    const binderAttempt = binderParser(ts, pos)
    if (binderAttempt.ok) return binderAttempt
    return recTypeInner(ts, pos)
  }
}
const braced: P<Expr> = parseBraced(binderInner)
const lineBraced: P<Expr> = parseBraced(lineBinderInner)

// Scan forward for a ":=" at depth 0, stopping at the enclosing "}" — used to
// spot a recValue whose first member doesn't show one directly (a typed field
// `a : T := e`, or a field pun `respond; a := 1`).
function scanForFieldAssign(ts: Tok[], q: number, stopAtCommaSemi: boolean): boolean {
  let depth = 0
  while (q < ts.length && ts[q].t !== "eof") {
    if (ts[q].t === "punct") {
      const v = (ts[q] as any).v
      if (v === "(" || v === "call(" || v === "{") depth++
      else if (v === ")" || v === "}") { if (depth === 0) return false; depth-- }
      else if (depth === 0 && v === ":=") return true
      else if (depth === 0 && stopAtCommaSemi && (v === "," || v === ";")) return false
    }
    q++
  }
  return false
}

// From the position just after a "{", find the matching "}" and report whether
// the next significant token is an ARROW. Such a brace group is a *binder* (its
// params may carry `:= default` suffixes, which otherwise look like recValue
// fields) — `{ x : A, y : B := d } -> body`. Depth-tracks nested braces/parens.
function bracedFollowedByArrow(ts: Tok[], pos: number): boolean {
  let depth = 0, q = pos
  while (q < ts.length && ts[q].t !== "eof") {
    if (ts[q].t === "punct") {
      const v = (ts[q] as any).v
      if (v === "{" || v === "(" || v === "call(" || (v === "[" || v === "idx[")) depth++
      else if (v === "}" || v === ")" || v === "]") {
        if (depth === 0) { // this is our matching "}"
          let r = q + 1
          while (ts[r]?.t === "nl") r++
          return ts[r]?.t === "punct" && ((ts[r] as any).v === "->" || (ts[r] as any).v === "→" || (ts[r] as any).v === "=>")
        }
        depth--
      }
    }
    q++
  }
  return false
}

// Scan forward for a bare `=` at depth 0, stopping at the enclosing "}" — an
// equation member (`test lhs = rhs`) anywhere in the brace body marks it a
// recValue/block. Bare `=` cannot occur in binder or recType content (defaults are
// `:=`, arms are `=>`), so this cannot misroute those shapes; crossing newlines is
// fine because a hit merely routes to unifiedBracedInner, which parses members
// properly.
function scanForBareEq(ts: Tok[], q: number): boolean {
  let depth = 0
  let afterColon = false
  while (q < ts.length && ts[q].t !== "eof") {
    if (ts[q].t === "nl" && depth === 0) {
      afterColon = false
    } else if (ts[q].t === "punct") {
      const v = (ts[q] as any).v
      if (v === "(" || v === "call(" || v === "{" || v === "[" || v === "idx[" || v === "<->[") depth++
      else if (v === ")" || v === "}" || v === "]") { if (depth === 0) return false; depth-- }
      else if (depth === 0 && (v === ";" || v === ",")) afterColon = false
      else if (depth === 0 && (v === ":" || v === "::" || v === ":=" || v === ":=>")) afterColon = true
      else if (depth === 0 && v === "=" && !afterColon) return true
    }
    q++
  }
  return false
}

function scanForBind(ts: Tok[], q: number): boolean {
  let depth = 0
  while (q < ts.length && ts[q].t !== "eof") {
    if (ts[q].t === "punct") {
      const v = (ts[q] as any).v
      if (v === "(" || v === "call(" || v === "{") depth++
      else if (v === ")" || v === "}") { if (depth === 0) return false; depth-- }
      else if (depth === 0 && v === "<-") return true
      else if (depth === 0 && v === ";") return false
    }
    q++
  }
  return false
}

// Scan an entire brace body at depth 0 for a `<-` bind (allows bare discard
// statements like `sym("{"); x <- p_expr; sym("}"); pure(x)` before the first `<-`).
function scanForBindInBlock(ts: Tok[], q: number): boolean {
  let depth = 0
  while (q < ts.length && ts[q].t !== "eof") {
    if (ts[q].t === "punct") {
      const v = (ts[q] as any).v
      if (v === "(" || v === "call(" || v === "{" || v === "[" || v === "idx[" || v === "<->[") depth++
      else if (v === ")" || v === "}" || v === "]") { if (depth === 0) return false; depth-- }
      else if (depth === 0 && v === "<-") return true
    }
    q++
  }
  return false
}

// Peek at tokens after "{" to classify the braced content. Decision order:
//   bare `lhs = rhs` member anywhere       → recValue (block carrying an equation/test)
//   depth-0 `<-` anywhere in block         → recValue (monadic block)
//   `_ :`                                  → recTypeOrBinder; any other `_ …` → binder
//   `x }` / `x ,`                          → binder (parameter list)
//   `let x` / `x :=` / `x <-` / `x++` / `x--` → recValue (member vocabulary opens a body)
//   `x : T` with a `:=` later in the member → recValue (typed field), else recTypeOrBinder
//   `x ;` / `x NL id` with a later `:=`    → recValue (leading field pun)
//   anything else                          → binder
// "recTypeOrBinder" is settled by the caller: a following `->` reparses as binder.
function classifyBracedContent(ts: Tok[], pos: number): "recValue" | "binder" | "recTypeOrBinder" {
  if (scanForBareEq(ts, pos)) return "recValue" // an equation member → block/recValue body
  if (scanForBindInBlock(ts, pos)) return "recValue" // monadic `<-` block (even if preceded by discard stmt)
  let p = pos
  while (ts[p].t === "nl") p++
  // `#name := v` — a face-marked field can only head a record value.
  if (ts[p].t === "punct" && (ts[p] as any).v === "#") return "recValue"
  // `(K) := v` or `(a, b) <- e` — computed-key field or destructuring bind.
  if (ts[p].t === "punct" && (ts[p] as any).v === "(" && (scanForFieldAssign(ts, p, false) || scanForBind(ts, p))) return "recValue"
  if (ts[p].t === "id") {
    const name = (ts[p] as any).v as string
    p++
    let crossedNl = false
    while (ts[p].t === "nl") { crossedNl = true; p++ }
    if (name === "_") {
      if (ts[p].t === "punct" && (ts[p] as any).v === "<-") return "recValue" // `_ <- e` discard bind
      if (ts[p].t === "punct" && (ts[p] as any).v === ":") return "recTypeOrBinder"
      return "binder"
    }
    if (ts[p].t === "punct" && ((ts[p] as any).v === "}" || (ts[p] as any).v === ",")) return "binder"
    // `let x …` or `let (a, b) := …` — a braced `let` member ({ let, x } binder commas and a lone
    // `{let}` param are caught by the puncts above).
    if (name === "let" && (ts[p].t === "id" || (ts[p].t === "punct" && ((ts[p] as any).v === "(" || (ts[p] as any).v === "{")))) return "recValue"
    if (ts[p].t === "punct" && ((ts[p] as any).v === ":=" || (ts[p] as any).v === "++" || (ts[p] as any).v === "--")) return "recValue"
    // `name <- e` — the arrow (bind) member opens a block body.
    if (ts[p].t === "punct" && (ts[p] as any).v === "<-") return "recValue"
    if (ts[p].t === "punct" && (ts[p] as any).v === ":") {
      // `name : T …` — a later ":=" in this member means a typed field.
      return scanForFieldAssign(ts, p + 1, true) ? "recValue" : "recTypeOrBinder"
    }
    // `name ;` or `name NEWLINE id …` — possibly a field pun leading a
    // recValue; a ":=" anywhere before the closing "}" decides it.
    if ((ts[p].t === "punct" && (ts[p] as any).v === ";") || (crossedNl && ts[p].t === "id")) {
      if (scanForFieldAssign(ts, p, false)) return "recValue"
    }
  }
  return "binder"
}

// expr = binder | app (ARROW expr)?
// A standalone binder `{...} -> body` is parsed by `braced` inside `simple`.
// The ARROW suffix handles `A -> B` sugar.
const expr: P<Expr> = makeExpr(app)

// --- Items ---

// `test lhs`: the one place an atom follows a name with a space. The marker is the
// prelude identity, kept in the lhs for peelTestMarker.
const testMarked = (lhsP: P<Expr>): P<Expr> => (ts, i) => {
  let s = i
  while (ts[s].t === "nl") s++
  const hd = ts[s]
  if (!(hd.t === "id" && hd.v === "test" && startsAtom(ts[s + 1]))) return lhsP(ts, i)
  const r = lhsP(ts, s + 1)
  if (!r.ok) return r
  return ok({ tag: "app", f: { tag: "var", name: "test" }, x: r.v }, r.pos)
}

// The equation item: `lhs = rhs` asserts both sides evaluate to equal trees (the
// test form). Conventionally written `test lhs = rhs` — `test` is the prelude
// identity, so the marker is an ordinary library value in the lhs, not syntax.
// The `=` may sit on the lhs's line or the next; the rhs may continue onto
// following lines (it stops before the next item via the atom lookahead).
const equationItem: P<RecMember> = (ts, i) => {
  const lhsR = testMarked(exprNoEq)(ts, i)
  if (!lhsR.ok) return lhsR
  const eqR = nl(punctP("="))(ts, lhsR.pos)
  if (!eqR.ok) return eqR
  const bad = equationLhsError(lhsR.v)
  if (bad) return err(bad, lhsR.pos)
  const rhsR = seq(skipNl, lazy(() => expr))(ts, eqR.pos)
  if (!rhsR.ok) return rhsR
  return ok({ tag: "test" as const, lhs: lhsR.v, rhs: rhsR.v[1], line: tokLine(ts, i), endLine: endTokLine(ts, rhsR.pos) }, rhsR.pos)
}

const openItem: P<RecMember> = map(
  seq(kwP("open"), lazy(() => expr)),
  ([, expr]) => ({ tag: "open" as const, expr }),
)

// `open given { a : A, b : B := d }` or `open given K : T := d` — the module-dependency
// header block (MODULES.md § Surface). Pure sugar:
//   - braced form desugars each entry to `given a : A (:= d)`;
//   - single-record form `open given K : T (:= d)` desugars to `given K : T (:= d)` + `open K`.
// `given` is a library value matched structurally, so `open given` without a following '{'
// or `NAME :` falls through to the plain open item.
const openGivenItem: P<RecMember[]> = (ts, i) => {
  const kwHead = seq(kwP("open"), idVarP("given"))(ts, i)
  if (!kwHead.ok) return kwHead
  const brace = nl(punctP("{"))(ts, kwHead.pos)
  const head: Expr = { tag: "var", name: "given" }
  if (!brace.ok) {
    // Single-record form: `open given NAME : T (:= d)` → `[given NAME : T (:= d), open NAME]`
    const n = idP(ts, kwHead.pos)
    if (!n.ok) return brace
    const c = punctP(":")(ts, n.pos)
    if (!c.ok) return brace
    const ty = seq(skipNl, lazy(() => lineExpr))(ts, c.pos)
    if (!ty.ok) throw new Error(`open given: dependency '${n.v}': ${ty.msg}`)
    let pos = ty.pos
    let value: Expr | null = null
    const asn = punctP(":=")(ts, pos)
    if (asn.ok) {
      const dflt = seq(skipNl, lazy(() => lineExpr))(ts, asn.pos)
      if (!dflt.ok) throw new Error(`open given: default for '${n.v}': ${dflt.msg}`)
      value = dflt.v[1]
      pos = dflt.pos
    }
    const line = tokLine(ts, n.pos - 1)
    const givenField: RecMember = { tag: "field", name: n.v, type: ty.v[1], value, head, line }
    const openVar: Expr = { tag: "var", name: n.v }
    attachSpan(openVar, spanBetween(ts, kwHead.pos, n.pos))
    const openDecl: RecMember = { tag: "open", expr: openVar }
    return ok([givenField, openDecl], pos)
  }
  const out: RecMember[] = []
  let pos = brace.pos
  for (;;) {
    while (ts[pos].t === "nl" || (ts[pos].t === "punct" && (((ts[pos] as any).v === ",") || ((ts[pos] as any).v === ";")))) pos++
    if (ts[pos].t === "punct" && (ts[pos] as any).v === "}") { pos++; break }
    const entryLine = tokLine(ts, pos)
    const n = idP(ts, pos)
    if (!n.ok) throw new Error(`open given: expected a dependency name or '}', got ${describe(ts[pos])}`)
    const c = punctP(":")(ts, n.pos)
    if (!c.ok) throw new Error(`open given: dependency '${n.v}' needs a type annotation ('${n.v} : T')`)
    const ty = seq(skipNl, lazy(() => lineExpr))(ts, c.pos)
    if (!ty.ok) throw new Error(`open given: dependency '${n.v}': ${ty.msg}`)
    pos = ty.pos
    let value: Expr | null = null
    const asn = punctP(":=")(ts, pos)
    if (asn.ok) {
      const dflt = seq(skipNl, lazy(() => lineExpr))(ts, asn.pos)
      if (!dflt.ok) throw new Error(`open given: default for '${n.v}': ${dflt.msg}`)
      value = dflt.v[1]
      pos = dflt.pos
    }
    out.push({ tag: "field", name: n.v, type: ty.v[1], value, head, line: entryLine })
  }
  if (out.length === 0) throw new Error(`open given: empty dependency block`)
  return ok(out, pos)
}

// A decorated declaration: `head… NAME (: T)? (:= v)?` — one or more head atoms
// before the name (the declaration protocol; SYNTAX.typ § record members). The name is the last
// atom of the pre-`:`/`:=` spine; the head is everything before it (a request
// decorator, applied to the built request by the driver). Head atoms are line-local
// so the spine cannot swallow the next item. A head with only an annotation is an
// interface entry (value = null); a bare spine with neither `:` nor `:=` is not an
// item. Tried after topFieldP, so plain `NAME := v` fields are unaffected.
const makeHeadFieldP = (ownerType?: string): P<RecMember | RecMember[]> => (ts, i) => {
  const atoms: Expr[] = []
  let pos = i
  for (;;) {
    const r = lineAtom(ts, pos)
    if (!r.ok) break
    atoms.push(r.v)
    pos = r.pos
  }
  // Allow a decorator on its own line (`guard(...)\nNAME : T := v`)
  if (atoms.length === 1 && ts[pos].t === "nl") {
    let q = pos
    while (ts[q].t === "nl") q++
    if (isDeclStart(ts, q)) {
      pos = q
      for (;;) {
        const r = lineAtom(ts, pos)
        if (!r.ok) break
        atoms.push(r.v)
        pos = r.pos
      }
    }
  }
  if (atoms.length < 2) return err(`decorated declaration`, i)
  if (atoms[0].tag === "var" && atoms[0].name === "test") return err(`line ${tokLine(ts, i)}: application is written f(x), not f x`, pos)
  // A `rec` head atom immediately before the declared name is RECURSION sugar,
  // consumed here (never a request
  // decorator): the value becomes `fix ({NAME} => body)`, so the body may refer
  // to the definition by its own name. Right-associative binder desugaring makes
  // the tree identical to a hand-written `fix ({self, args…} => …)`. Without
  // `rec`, the name in the body keeps its usual meaning (the previous binding,
  // per the guard/rebind protocol) — recursion is declared, never inferred.
  const recAt = atoms.length - 2
  const isRec = recAt >= 0 && atoms[recAt].tag === "var" && (atoms[recAt] as { name: string }).name === "rec"
  if (isRec) atoms.splice(recAt, 1)
  const last = atoms[atoms.length - 1]
  if (atoms.length > 2) return err(`a declaration takes one decorator: write guard(g) NAME`, pos)
  const isRecord = atoms.length === 2 && atoms[0].tag === "var" && atoms[0].name === "record"
  const head = atoms.length === 2 && !isRecord ? atoms[0] : undefined
  const isLet = head?.tag === "var" && head.name === "let"
  let declName: string
  let recordField: { type: string; field: string; fieldType: Expr | null } | undefined
  if (last.tag === "var") {
    if (ownerType && !isRecord && !isLet) {
      declName = `${ownerType}.${last.name}`
      recordField = { type: ownerType, field: last.name, fieldType: null }
    } else {
      declName = last.name
    }
  } else if (last.tag === "proj" && last.target.tag === "var") {
    declName = `${last.target.name}.${last.field}`
    recordField = { type: last.target.name, field: last.field, fieldType: null }
  } else {
    return err(`line ${tokLine(ts, i)}: application is written f(x), not f x (a declared name must be a plain or Type.method identifier)`, pos)
  }
  let type: Expr | null = null
  let docType: Expr | undefined
  const ann = optional(annP)(ts, pos)
  if (ann.ok && ann.v) { if (ann.v.doc) docType = ann.v.ty; else type = ann.v.ty; pos = ann.pos }
  if (isRecord) {
    if (recordField) throw new Error(`parse: line ${tokLine(ts, i)}: record constructor '${declName}' must be a plain identifier`)
    if (isRec) throw new Error(`parse: line ${tokLine(ts, i)}: 'record' and 'rec' don't combine`)
    if (asnP(ts, pos).ok) throw new Error(`parse: line ${tokLine(ts, i)}: record '${declName}' builds its own value, so it takes no ':='`)
    return ok(recordItems(declName, type ?? docType, type === null, tokLine(ts, i), endTokLine(ts, pos)), pos)
  }
  let value: Expr | null = null
  let proof: Expr | undefined
  let bound = false
  const asn = optional(seq(asnP, skipNl, lazy(() => expr)))(ts, pos)
  if (asn.ok && asn.v) {
    const src = type != null ? { ty: type } : docType != null ? { ty: docType } : null
    bound = asn.v[0].bind
    value = bound ? bindWrap(src, asn.v[2], isRec ? declName : null) : asn.v[2]
    pos = asn.pos
    // Optional explicit kernel proof script on a typed declaration: `x : T := v [NL] by <proof>`
    let byPos = pos
    while (ts[byPos]?.t === "nl") byPos++
    const byTok = ts[byPos]
    const afterByTok = ts[byPos + 1]
    const isByDecl = afterByTok?.t === "punct" && ((afterByTok as any).v === ":" || (afterByTok as any).v === "::" || (afterByTok as any).v === ":=" || (afterByTok as any).v === ":=>" || (afterByTok as any).v === "=")
    if (type !== null && byTok?.t === "id" && byTok.v === "by" && !isByDecl) {
      const afterBy = skipNl(ts, byPos + 1).pos
      const pfR = expr(ts, afterBy)
      if (!pfR.ok) return err(`line ${tokLine(ts, byPos)}: expected proof expression after 'by'`, byPos)
      proof = pfR.v
      pos = pfR.pos
    }
  }
  if (type === null && value === null && atoms[0].tag === "var" && atoms[0].name === "let")
    return err("'let NAME = value' is no longer a binding — write 'let NAME := value'", pos)
  if (type === null && value === null) return err(`line ${tokLine(ts, i)}: application is written f(x), not f x (or a declaration is missing ':' or ':=')`, pos)
  if (isRec && !bound) {
    // plain `rec NAME := body`: the fixpoint of the whole value (full arity).
    // The partial shape needs the annotation's binder groups, i.e. ':=>'.
    if (value === null) throw new Error(`parse: 'rec' requires a value to take the fixpoint of`)
    value = { tag: "app", f: { tag: "var", name: "fix" }, x: { tag: "binder", fat: true, params: [{ name: declName, type: null }], body: value } }
  }
  return ok({ tag: "field" as const, name: declName, type, docType, value, ...(proof ? { proof } : {}), head, recordField, isRec: isRec || undefined, line: tokLine(ts, i), endLine: endTokLine(ts, pos) }, pos)
}
const headFieldP = makeHeadFieldP()

// `record NAME : {f1 : T1, …, fn : Tn} -> R` (or `::`) — a positional record: the
// constructor NAME := {f1, …, fn} => pair(f1, pair(f2, … fn)) plus one accessor
// per field, bound under its qualified name `R.fk := {r} => r.snd….fst`. `x.fk`
// and a bare `fk` find it by x's type or as the only `fk` in scope
// (src/elab/fields.ts), so records may share field names. The names live only in
// scope, never in the tree: the trees are exactly the hand-written ones. One field
// is the value itself. The constructor keeps the declaration's annotation, and each
// accessor gets `R -> Tk` in the same flavor (checked under `:`, doc under `::`).
const recordItems = (name: string, ann: Expr | null | undefined, doc: boolean, line: number | undefined, endLine: number | undefined): RecMember[] => {
  const where = `parse: line ${line}: record '${name}'`
  if (!ann || ann.tag !== "binder" || ann.fat)
    throw new Error(`${where} needs an annotation listing its fields ({f : T, …} -> R)`)
  const fields = ann.params
  if (fields.some(p => p.name === null)) throw new Error(`${where}: every field needs a name`)
  const names = fields.map(p => p.name as string)
  if (ann.body.tag !== "var") throw new Error(`${where}: the record's type must be a plain name (-> R)`)
  const typeName = ann.body.name
  const v = (n: string): Expr => ({ tag: "var", name: n })
  const app2 = (f: string, a: Expr, b: Expr): Expr => ({ tag: "app", f: { tag: "app", f: v(f), x: a }, x: b })
  const body = names.slice(0, -1).reduceRight((rest, n) => app2("pair", v(n), rest), v(names[names.length - 1]))
  const ctor: RecMember = {
    tag: "field", name, type: doc ? null : ann, docType: doc ? ann : undefined,
    value: { tag: "binder", fat: true, params: names.map(n => ({ name: n, type: null })), body }, line, endLine,
  }
  const accessor = (k: number): RecMember => {
    let read: Expr = v("r")
    for (let j = 0; j < k; j++) read = { tag: "proj", target: read, field: "snd" }
    if (k < names.length - 1) read = { tag: "proj", target: read, field: "fst" }
    const sig: Expr = { tag: "binder", fat: false, params: [{ name: null, type: ann.body }], body: fields[k].type ?? v("Tree") }
    return { tag: "field", name: `${typeName}.${names[k]}`, type: doc ? null : sig, docType: doc ? sig : undefined, line, endLine,
      value: { tag: "binder", fat: true, params: [{ name: "r", type: null }], body: read },
      recordField: { type: typeName, field: names[k], fieldType: fields[k].type, generated: true } }
  }
  return [ctor, ...names.map((_, k) => accessor(k))]
}

// `data NAME[(P1 [: T1], ...)] := [|] C1[(f1 : T1, ...)] | C2(...)` — algebraic
// data declaration. Desugars through the scope vocabulary (`ADT`, `Implicit`,
// `pair`, `tree_eq`, `pair_fst`, `pair_snd`) into:
//   - `NAME`: an `ADT` type (or type constructor `{P1, ...} => ADT(...)`) carrying
//     pre-proved covering cases with zero `derive_cases` overhead;
//   - `Ck`: each constructor building `pair("Ck", payload)` (exact `match`/`if let`
//     layout), annotated with its checked type;
//   - `NAME_elim`: a checked eliminator dispatching on constructor tags.
type DataField = { name: string; type: Expr }
type DataVariant = { ctor: string; fields: DataField[] }

const rewriteSelfType = (e: Expr, typeName: string, paramNames: string[], selfName: string): Expr => {
  const args: Expr[] = []
  let head: Expr = e
  while (head.tag === "app") { args.unshift(head.x); head = head.f }
  if (
    head.tag === "var" && head.name === typeName &&
    args.length === paramNames.length &&
    args.every((a, k) => a.tag === "var" && a.name === paramNames[k])
  ) {
    return { tag: "var", name: selfName }
  }
  switch (e.tag) {
    case "app":
      return { tag: "app", f: rewriteSelfType(e.f, typeName, paramNames, selfName), x: rewriteSelfType(e.x, typeName, paramNames, selfName) }
    case "binder":
      return {
        ...e,
        params: e.params.map(p => ({ ...p, type: p.type ? rewriteSelfType(p.type, typeName, paramNames, selfName) : null })),
        body: rewriteSelfType(e.body, typeName, paramNames, selfName),
      }
    case "ann":
      return { ...e, expr: rewriteSelfType(e.expr, typeName, paramNames, selfName), type: rewriteSelfType(e.type, typeName, paramNames, selfName) }
    case "proj":
      return { tag: "proj", target: rewriteSelfType(e.target, typeName, paramNames, selfName), field: e.field }
    case "path":
      return {
        tag: "path",
        lhs: rewriteSelfType(e.lhs, typeName, paramNames, selfName),
        rhs: rewriteSelfType(e.rhs, typeName, paramNames, selfName),
        ...(e.type ? { type: rewriteSelfType(e.type, typeName, paramNames, selfName) } : {}),
      }
    case "try":
      return { tag: "try", expr: rewriteSelfType(e.expr, typeName, paramNames, selfName) }
    default:
      return e
  }
}

const dataItems = (
  name: string,
  paramNames: string[],
  variants: DataVariant[],
  line: number | undefined,
  endLine: number | undefined,
): RecMember[] => {
  const v = (n: string): Expr => ({ tag: "var", name: n })
  const sv = (n: Parameters<typeof sugarVarName>[0]): Expr => ({ tag: "var", name: sugarVarName(n) })
  const app1 = (f: Expr, x: Expr): Expr => ({ tag: "app", f, x })
  const app2 = (f: Expr, a: Expr, b: Expr): Expr => app1(app1(f, a), b)
  const pairE = (a: Expr, b: Expr): Expr => app2(sv("pair"), a, b)
  const leafE: Expr = { tag: "leaf" }
  const listE = (xs: Expr[]): Expr => xs.reduceRight<Expr>((acc, h) => pairE(h, acc), leafE)
  const strE = (s: string): Expr => ({ tag: "str", value: s })
  const wrapImplicit = (names: string[], body: Expr): Expr =>
    names.reduceRight<Expr>((acc, p) =>
      app1(sv("Implicit"), { tag: "binder", fat: true, params: [{ name: p, type: null }], body: acc }), body)

  const selfName = paramNames.length === 0 ? name : `__self_${name}`
  const retTy: Expr = paramNames.reduce<Expr>((acc, p) => app1(acc, v(p)), v(name))

  const ctorList: Expr = listE(
    variants.map(vr =>
      pairE(strE(vr.ctor), listE(vr.fields.map(f => rewriteSelfType(f.type, name, paramNames, selfName))))),
  )
  const adtExpr = app1(sv("ADT"), { tag: "binder", fat: true, params: [{ name: selfName, type: null }], body: ctorList })
  const typeVal: Expr = paramNames.length === 0
    ? adtExpr
    : { tag: "binder", fat: true, params: paramNames.map(p => ({ name: p, type: null })), body: adtExpr }

  const items: RecMember[] = [{ tag: "field", name, type: null, value: typeVal, line, endLine }]

  for (const vr of variants) {
    let payload: Expr
    if (vr.fields.length === 0) payload = leafE
    else if (vr.fields.length === 1) payload = v(vr.fields[0].name)
    else payload = vr.fields.slice(0, -1).reduceRight<Expr>((rest, f) => pairE(v(f.name), rest), v(vr.fields[vr.fields.length - 1].name))
    const tagged = pairE(strE(vr.ctor), payload)
    const ctorVal: Expr = vr.fields.length === 0
      ? tagged
      : { tag: "binder", fat: true, params: vr.fields.map(f => ({ name: f.name, type: null })), body: tagged }
    const innerTy: Expr = vr.fields.length === 0
      ? retTy
      : { tag: "binder", fat: false, params: vr.fields.map(f => ({ name: f.name, type: f.type })), body: retTy }
    const ctorTy = wrapImplicit(paramNames, innerTy)
    items.push({
      tag: "field", name: vr.ctor, type: ctorTy, value: ctorVal, line, endLine,
      enumVariant: { enumType: name, tag: vr.ctor, fieldTypes: vr.fields.map(f => f.type) },
    })
  }

  // Eliminator `NAME_elim(x, on_C1, ..., on_Cm)`
  const rVar = `__R_${name}`
  const xVar = "__x"
  const handlerNames = variants.map(vr => `on_${vr.ctor}`)
  const callHandler = (vr: DataVariant, hName: string): Expr => {
    const snd = app1(sv("pair_snd"), v(xVar))
    if (vr.fields.length === 0) return v(hName)
    if (vr.fields.length === 1) return app1(v(hName), snd)
    let cur: Expr = snd
    let call: Expr = v(hName)
    for (let k = 0; k < vr.fields.length; k++) {
      const arg = k < vr.fields.length - 1 ? app1(sv("pair_fst"), cur) : cur
      call = app1(call, arg)
      if (k < vr.fields.length - 1) cur = app1(sv("pair_snd"), cur)
    }
    return call
  }
  let elimBody = callHandler(variants[variants.length - 1], handlerNames[variants.length - 1])
  for (let k = variants.length - 2; k >= 0; k--) {
    const cond = app2(sv("tree_eq"), app1(sv("pair_fst"), v(xVar)), strE(variants[k].ctor))
    elimBody = { tag: "if", cond, thenBody: callHandler(variants[k], handlerNames[k]), elseBody: elimBody }
  }
  const elimVal: Expr = {
    tag: "binder",
    fat: true,
    params: [{ name: xVar, type: null }, ...handlerNames.map(n => ({ name: n, type: null }))],
    body: elimBody,
  }
  const handlerTypes: { name: string; type: Expr }[] = variants.map((vr, k) => ({
    name: handlerNames[k],
    type: vr.fields.length === 0
      ? v(rVar)
      : { tag: "binder", fat: false, params: vr.fields.map(f => ({ name: f.name, type: f.type })), body: v(rVar) },
  }))
  const elimInnerTy: Expr = {
    tag: "binder",
    fat: false,
    params: [{ name: xVar, type: retTy }, ...handlerTypes],
    body: v(rVar),
  }
  const elimTy = wrapImplicit([...paramNames, rVar], elimInnerTy)
  items.push({ tag: "field", name: `${name}_elim`, type: elimTy, value: elimVal, line, endLine })
  return items
}

const dataParamP: P<string> = (ts, i) => {
  const id = nl(idP)(ts, i)
  if (!id.ok) return id
  const ann = optional(seq(nl(punctP(":")), skipNl, lazy(() => expr)))(ts, id.pos)
  return ok(id.v, ann.ok && ann.v ? ann.pos : id.pos)
}

const dataFieldP = (idx: number): P<DataField> => (ts, i) => {
  const named = seq(nl(idP), nl(punctP(":")), skipNl, lazy(() => expr))(ts, i)
  if (named.ok) return ok({ name: named.v[0], type: named.v[3] }, named.pos)
  const posOnly = nl(lazy(() => expr))(ts, i)
  if (!posOnly.ok) return posOnly
  return ok({ name: `_${idx}`, type: posOnly.v }, posOnly.pos)
}

const dataVariantP: P<DataVariant> = (ts, i) => {
  const ctor = nl(idP)(ts, i)
  if (!ctor.ok) return ctor
  let pos = ctor.pos
  const fields: DataField[] = []
  const open = punctP("call(")(ts, pos)
  if (open.ok) {
    pos = skipNl(ts, open.pos).pos
    const close0 = punctP(")")(ts, pos)
    if (close0.ok) {
      pos = close0.pos
    } else {
      let idx = 0
      while (true) {
        const f = dataFieldP(idx++)(ts, pos)
        if (!f.ok) return f
        fields.push(f.v)
        pos = f.pos
        const sep = commaP(ts, pos)
        if (!sep.ok) break
        pos = sep.pos
      }
      const close = nl(punctP(")"))(ts, pos)
      if (!close.ok) return close
      pos = close.pos
    }
  }
  return ok({ ctor: ctor.v, fields }, pos)
}

const dataItemP: P<RecMember[]> = (ts, i) => {
  if (!(ts[i].t === "id" && (ts[i] as { v: string }).v === "data")) return err("expected 'data'", i)
  const nameR = idP(ts, i + 1)
  if (!nameR.ok) return err("expected data type name", i)
  let pos = nameR.pos
  let paramNames: string[] = []
  const openP = punctP("call(")(ts, pos)
  if (openP.ok) {
    const ps = seq(skipNl, sepBy1(dataParamP, commaP), nl(punctP(")")))(ts, openP.pos)
    if (!ps.ok) return ps
    paramNames = ps.v[1]
    pos = ps.pos
  }
  const eq = seq(nl(punctP(":=")), skipNl)(ts, pos)
  if (!eq.ok) return err("expected ':=' in data declaration", i)
  pos = eq.pos
  const leadBar = optional(seq(punctP("|"), skipNl))(ts, pos)
  if (leadBar.ok && leadBar.v) pos = leadBar.pos
  const vars = sepBy1(dataVariantP, seq(skipNl, punctP("|"), skipNl))(ts, pos)
  if (!vars.ok) return vars
  const ctors = vars.v.map(v => v.ctor)
  const dup = ctors.find((c, k) => ctors.indexOf(c) !== k)
  if (dup) throw new Error(`parse: line ${tokLine(ts, i)}: duplicate constructor '${dup}' in data '${nameR.v}'`)
  return ok(dataItems(nameR.v, paramNames, vars.v, tokLine(ts, i), endTokLine(ts, vars.pos)), vars.pos)
}

// `export expr` — evaluate a computed declaration bundle (e.g. `export enum_variants(...)`,
// `export enum_for(...)`, `export enum_adt(...)`) and both bind and export its entries.
// Contextual: `export := 1` / `export : T := 1` still parses as an ordinary field.
const exportItemP: P<RecMember> = (ts, i) => {
  if (!(ts[i].t === "id" && (ts[i] as { v: string }).v === "export")) return err("expected 'export'", i)
  let p = i + 1
  if (ts[p]?.t === "nl") return err("expected expression after 'export'", p)
  if (ts[p]?.t === "punct" && [":=", ":=>", ":", "::", "=", "."].includes((ts[p] as { v: string }).v))
    return err("not an export item", i)
  const r = lazy(() => expr)(ts, p)
  if (!r.ok) return r
  return ok({ tag: "export" as const, expr: r.v, line: tokLine(ts, i), endLine: endTokLine(ts, r.pos) }, r.pos)
}

// `impl TypeName { decl1; decl2; ... }` — pure syntax sugar that prefixes every
// non-`let` method declaration inside `{ ... }` with `TypeName.` and registers it
// in dot-method dispatch (`recordField`). Supports `raw` prefix on individual members
// or `raw { ... }` blocks inside `impl`.
const implItemP: P<RecMember[]> = (ts, i) => {
  if (!(ts[i].t === "id" && (ts[i] as { v: string }).v === "impl")) return err("expected 'impl'", i)
  const nameR = idP(ts, i + 1)
  if (!nameR.ok) return err("expected type name after 'impl'", i)
  const open = nl(punctP("{"))(ts, nameR.pos)
  if (!open.ok) return err("expected '{' in impl block", i)
  const typeName = nameR.v
  const baseMemberP: P<RecMember | RecMember[]> = nl(alt<RecMember | RecMember[]>(
    makeFieldP(lazy(() => expr), true, typeName),
    makeHeadFieldP(typeName),
  ))
  const markRaw = (m: RecMember | RecMember[]): RecMember[] => {
    const arr = Array.isArray(m) ? m : [m]
    for (const it of arr) it.isRaw = true
    return arr
  }
  const memberP: P<RecMember | RecMember[]> = (ts2, j) => {
    if (ts2[j].t === "id" && (ts2[j] as { v: string }).v === "raw") {
      const openRaw = nl(punctP("{"))(ts2, j + 1)
      if (openRaw.ok) {
        const inner: RecMember[] = []
        let p2 = openRaw.pos
        for (;;) {
          while (ts2[p2].t === "nl" || (ts2[p2].t === "punct" && (ts2[p2] as any).v === ";")) p2++
          if (ts2[p2].t === "punct" && (ts2[p2] as any).v === "}") { p2++; break }
          if (ts2[p2].t === "eof") throw new Error(`parse: line ${tokLine(ts2, j)}: unterminated 'raw {' block in impl ${typeName}`)
          const ms = p2
          const mr = memberP(ts2, p2)
          if (!mr.ok) throw new Error(`parse: impl ${typeName} raw: ${mr.msg}`)
          const mSp = spanBetween(ts2, ms, mr.pos)
          for (const it of markRaw(mr.v)) { attachSpan(it, mSp); inner.push(it) }
          p2 = mr.pos
        }
        return ok(inner, p2)
      }
      const next = ts2[j + 1]
      const isDeclHead = !(next.t === "eof" || next.t === "nl"
        || (next.t === "punct" && (next.v === ":" || next.v === "::" || next.v === ":=" || next.v === ":=>" || next.v === "=" || next.v === "(" || next.v === "." || next.v === "," || next.v === ";" || next.v === "}")))
      if (isDeclHead) {
        const inner = memberP(ts2, j + 1)
        if (inner.ok) return ok(markRaw(inner.v), inner.pos)
      }
    }
    return baseMemberP(ts2, j)
  }
  const out: RecMember[] = []
  let pos = open.pos
  for (;;) {
    while (ts[pos].t === "nl" || (ts[pos].t === "punct" && (ts[pos] as any).v === ";")) pos++
    if (ts[pos].t === "punct" && (ts[pos] as any).v === "}") { pos++; break }
    if (ts[pos].t === "eof") throw new Error(`parse: line ${tokLine(ts, i)}: unterminated 'impl ${typeName} {' block`)
    const mStart = pos
    const m = memberP(ts, pos)
    if (!m.ok) throw new Error(`parse: impl ${typeName}: ${m.msg}`)
    const mSpan = spanBetween(ts, mStart, m.pos)
    if (Array.isArray(m.v)) {
      for (const it of m.v) { attachSpan(it, mSpan); out.push(it) }
    } else {
      attachSpan(m.v, mSpan)
      out.push(m.v)
    }
    pos = m.pos
  }
  return ok(out, pos)
}

// `raw { item1; item2; ... }` or `raw <item>`: marks the contained item(s) as part
// of the module's bootstrap surface (`isRaw: true`). `use raw` loads ONLY `raw`-marked
// items; normal `use` loads everything (both `raw` and non-`raw`). Contextual: `raw := 1`
// still parses as a plain identifier.
const rawItemP: P<RecMember[]> = (ts, i) => {
  if (!(ts[i].t === "id" && (ts[i] as { v: string }).v === "raw")) return err("expected 'raw'", i)
  const markRaw = (m: RecMember | RecMember[]): RecMember[] => {
    const arr = Array.isArray(m) ? m : [m]
    for (const it of arr) it.isRaw = true
    return arr
  }
  const open = nl(punctP("{"))(ts, i + 1)
  if (open.ok) {
    const out: RecMember[] = []
    let pos = open.pos
    for (;;) {
      while (ts[pos].t === "nl" || (ts[pos].t === "punct" && (ts[pos] as any).v === ";")) pos++
      if (ts[pos].t === "punct" && (ts[pos] as any).v === "}") { pos++; break }
      if (ts[pos].t === "eof") throw new Error(`parse: line ${tokLine(ts, i)}: unterminated 'raw {' block`)
      const mStart = pos
      const m = itemP(ts, pos)
      if (!m.ok) throw new Error(`parse: line ${tokLine(ts, pos)}: in raw block: ${m.msg}`)
      const mSpan = spanBetween(ts, mStart, m.pos)
      for (const it of markRaw(m.v)) { attachSpan(it, mSpan); out.push(it) }
      pos = m.pos
    }
    return ok(out, pos)
  }
  const next = ts[i + 1]
  if (next.t === "eof" || next.t === "nl"
      || (next.t === "punct" && (next.v === ":" || next.v === "::" || next.v === ":=" || next.v === ":=>" || next.v === "=" || next.v === "(" || next.v === "." || next.v === "," || next.v === ";" || next.v === "}")))
    return err("not a raw item", i)
  const inner = itemP(ts, i + 1)
  if (!inner.ok) return err("not a raw item", i)
  const innerSpan = spanBetween(ts, i + 1, inner.pos)
  const marked = markRaw(inner.v)
  for (const it of marked) if (!spanOf(it)) attachSpan(it, innerSpan)
  return ok(marked, inner.pos)
}

// `mutual { decl1; decl2; ... }` — pure syntax sugar for mutually recursive functions.
// Desugars all members into one balanced binary-tagged 1-arg `fix` dispatcher (`__mut_<pos>`)
// plus one wrapper declaration per member (preserving `let`/export visibility and type annotations).
// Because `__mut_<pos>` takes a single `pair(tag, args)` value, unsaturated references to
// mutual functions (`{__a0} => __mut(pair(tag, __a0))`) never eta-contract or loop eagerly,
// and point-free 1-arg functions (such as monadic parsers) work without explicit `{toks} =>`.
type MutualTarget = { name: string; arity: number; tagExpr: Expr }

const mutualPackArgs = (args: Expr[]): Expr => {
  const pairV: Expr = { tag: "var", name: sugarVarName("pair") }
  return args.slice(0, -1).reduceRight(
    (rest, a) => ({ tag: "app", f: { tag: "app", f: pairV, x: a }, x: rest }),
    args[args.length - 1],
  )
}

const mutualUnpackParams = (params: Param[], argVar: string, body: Expr): Expr => {
  if (params.length === 1) {
    const pName = params[0].name ?? "_"
    if (pName === argVar) return body
    return {
      tag: "app",
      f: { tag: "binder", fat: true, params: [{ name: pName === "_" ? null : pName, type: null }], body },
      x: { tag: "var", name: argVar },
    }
  }
  const fstV: Expr = { tag: "var", name: sugarVarName("pair_fst") }
  const sndV: Expr = { tag: "var", name: sugarVarName("pair_snd") }
  let cur: Expr = { tag: "var", name: argVar }
  const binds: { name: string | null; expr: Expr }[] = []
  for (let k = 0; k < params.length; k++) {
    const pName = params[k].name
    const read = k < params.length - 1 ? { tag: "app" as const, f: fstV, x: cur } : cur
    binds.push({ name: pName && pName !== "_" ? pName : null, expr: read })
    if (k < params.length - 1) cur = { tag: "app", f: sndV, x: cur }
  }
  let out = body
  for (let k = binds.length - 1; k >= 0; k--) {
    out = {
      tag: "app",
      f: { tag: "binder", fat: true, params: [{ name: binds[k].name, type: null }], body: out },
      x: binds[k].expr,
    }
  }
  return out
}

const mutualMakeCall = (mutName: string, tagExpr: Expr, args: Expr[]): Expr => {
  const pairV: Expr = { tag: "var", name: sugarVarName("pair") }
  const packed = mutualPackArgs(args)
  return {
    tag: "app",
    f: { tag: "var", name: mutName },
    x: { tag: "app", f: { tag: "app", f: pairV, x: tagExpr }, x: packed },
  }
}

const mutualMakeWrapper = (mutName: string, tagExpr: Expr, arity: number): Expr => {
  const paramNames = Array.from({ length: arity }, (_, k) => `__ma${k}`)
  return {
    tag: "binder",
    fat: true,
    params: paramNames.map(name => ({ name, type: null })),
    body: mutualMakeCall(mutName, tagExpr, paramNames.map(name => ({ tag: "var", name }))),
  }
}

const assignMutualTags = (lo: number, hi: number): Expr[] => {
  const leafE: Expr = { tag: "leaf" }
  const falseE: Expr = { tag: "app", f: leafE, x: leafE }
  const pairV: Expr = { tag: "var", name: sugarVarName("pair") }
  const mkPair = (a: Expr, b: Expr): Expr => ({ tag: "app", f: { tag: "app", f: pairV, x: a }, x: b })
  const n = hi - lo
  if (n === 1) return [leafE]
  if (n === 2) return [leafE, falseE]
  const mid = lo + Math.floor(n / 2)
  const left = assignMutualTags(lo, mid).map(sub => mkPair(leafE, sub))
  const right = assignMutualTags(mid, hi).map(sub => mkPair(falseE, sub))
  return [...left, ...right]
}

const buildMutualDispatch = (lo: number, hi: number, tagExpr: Expr, branches: Expr[]): Expr => {
  const n = hi - lo
  if (n === 1) return branches[lo]
  if (n === 2) return { tag: "if", cond: tagExpr, thenBody: branches[lo], elseBody: branches[lo + 1] }
  const mid = lo + Math.floor(n / 2)
  const fstV: Expr = { tag: "var", name: sugarVarName("pair_fst") }
  const sndV: Expr = { tag: "var", name: sugarVarName("pair_snd") }
  const cond: Expr = { tag: "app", f: fstV, x: tagExpr }
  const restTag: Expr = { tag: "app", f: sndV, x: tagExpr }
  return {
    tag: "if",
    cond,
    thenBody: buildMutualDispatch(lo, mid, restTag, branches),
    elseBody: buildMutualDispatch(mid, hi, restTag, branches),
  }
}

const substMutualExpr = (
  e: Expr,
  mutName: string,
  targets: ReadonlyMap<string, MutualTarget>,
  shadowed: ReadonlySet<string>,
): Expr => {
  const go = (x: Expr, sh: ReadonlySet<string> = shadowed): Expr => substMutualExpr(x, mutName, targets, sh)
  const copySpan = (out: Expr): Expr => {
    const sp = spanOf(e)
    return sp ? attachSpan(out, sp) : out
  }
  switch (e.tag) {
    case "leaf":
    case "num":
    case "str":
    case "hole":
    case "use":
      return e
    case "var": {
      if (!shadowed.has(e.name)) {
        const tgt = targets.get(e.name)
        if (tgt) return copySpan(mutualMakeWrapper(mutName, tgt.tagExpr, tgt.arity))
      }
      return e
    }
    case "app": {
      // Flatten curried applications to detect saturated mutual calls `f(a0, ..., a_{n-1})`
      const args: Expr[] = []
      let head: Expr = e
      while (head.tag === "app") {
        args.push(head.x)
        head = head.f
      }
      args.reverse()
      if (head.tag === "var" && !shadowed.has(head.name)) {
        const tgt = targets.get(head.name)
        if (tgt) {
          const rwArgs = args.map(a => go(a))
          if (rwArgs.length >= tgt.arity) {
            let out: Expr = mutualMakeCall(mutName, tgt.tagExpr, rwArgs.slice(0, tgt.arity))
            for (let k = tgt.arity; k < rwArgs.length; k++) out = { tag: "app", f: out, x: rwArgs[k] }
            return copySpan(out)
          }
          const rem = tgt.arity - rwArgs.length
          const extraNames = Array.from({ length: rem }, (_, k) => `__mp${k}`)
          const allArgs = [...rwArgs, ...extraNames.map(name => ({ tag: "var" as const, name }))]
          return copySpan({
            tag: "binder",
            fat: true,
            params: extraNames.map(name => ({ name, type: null })),
            body: mutualMakeCall(mutName, tgt.tagExpr, allArgs),
          })
        }
      }
      return copySpan({ tag: "app", f: go(e.f), x: go(e.x) })
    }
    case "binder": {
      const next = new Set(shadowed)
      const params = e.params.map(p => {
        const np: Param = {
          ...p,
          type: p.type ? go(p.type, shadowed) : null,
          default: p.default ? go(p.default, shadowed) : p.default,
        }
        if (p.name && p.name !== "_") next.add(p.name)
        return np
      })
      return copySpan({ ...e, params, body: go(e.body, next) })
    }
    case "if":
      return copySpan({ tag: "if", cond: go(e.cond), thenBody: go(e.thenBody), elseBody: go(e.elseBody) })
    case "match":
      return copySpan({
        ...e,
        cond: go(e.cond),
        matcher: e.matcher ? go(e.matcher) : undefined,
        arms: e.arms.map(arm => {
          const next = new Set(shadowed)
          for (const b of arm.binders) if (b && b !== "_") next.add(b)
          return { ...arm, body: go(arm.body, next) }
        }),
      })
    case "proj":
      return copySpan({ ...e, target: go(e.target) })
    case "index":
      return copySpan({ ...e, target: go(e.target), index: go(e.index) })
    case "ann":
      return copySpan({ ...e, expr: go(e.expr), type: go(e.type) })
    case "path":
      return copySpan({ ...e, lhs: go(e.lhs), rhs: go(e.rhs), type: e.type ? go(e.type) : undefined })
    case "try":
      return copySpan({ tag: "try", expr: go(e.expr) })
    case "recValue":
      return copySpan({
        ...e,
        fields: e.fields.map(f => ({
          ...f,
          type: f.type ? go(f.type) : null,
          value: go(f.value),
          keyExpr: f.keyExpr ? go(f.keyExpr) : undefined,
        })),
        trailing: e.trailing ? go(e.trailing) : undefined,
      })
    case "recType":
      return copySpan({
        ...e,
        fields: e.fields.map(f => ({
          ...f,
          type: f.type ? go(f.type) : null,
          value: f.value ? go(f.value) : f.value,
        })),
      })
    case "sumType":
      return copySpan({
        ...e,
        variants: e.variants.map(v => ({
          ...v,
          type: v.type ? go(v.type) : null,
          types: v.types ? v.types.map(t => go(t)) : undefined,
        })),
      })
  }
}

const mutualItemP: P<RecMember[]> = (ts, i) => {
  if (!(ts[i].t === "id" && (ts[i] as { v: string }).v === "mutual")) return err("expected 'mutual'", i)
  const open = nl(punctP("{"))(ts, i + 1)
  if (!open.ok) return err("expected '{' after 'mutual'", i)
  const memberP: P<RecMember | RecMember[]> = nl(alt<RecMember | RecMember[]>(topFieldP, headFieldP))
  const fields: Extract<RecMember, { tag: "field" }>[] = []
  let pos = open.pos
  for (;;) {
    while (ts[pos].t === "nl" || (ts[pos].t === "punct" && (ts[pos] as any).v === ";")) pos++
    if (ts[pos].t === "punct" && (ts[pos] as any).v === "}") { pos++; break }
    if (ts[pos].t === "eof") throw new Error(`parse: line ${tokLine(ts, i)}: unterminated 'mutual {' block`)
    const mStart = pos
    const mr = memberP(ts, pos)
    if (!mr.ok) throw new Error(`parse: line ${tokLine(ts, pos)}: in mutual block: ${mr.msg}`)
    const arr = Array.isArray(mr.v) ? mr.v : [mr.v]
    const mSp = spanBetween(ts, mStart, mr.pos)
    for (const it of arr) {
      if (it.tag !== "field" || !it.value) {
        throw new Error(`parse: line ${tokLine(ts, mStart)}: mutual block entries must be value declarations`)
      }
      if (!spanOf(it)) attachSpan(it, mSp)
      fields.push(it)
    }
    pos = mr.pos
  }
  if (fields.length === 0) throw new Error(`parse: line ${tokLine(ts, i)}: empty 'mutual {' block`)

  // Single-member `mutual { f := ... }` reduces directly to ordinary `rec f`.
  if (fields.length === 1) {
    const f = fields[0]
    if (!f.isRec) {
      f.value = {
        tag: "app",
        f: { tag: "var", name: "fix" },
        x: { tag: "binder", fat: true, params: [{ name: f.name, type: null }], body: f.value! },
      }
      f.isRec = true
    }
    return ok([f], pos)
  }

  const seenNames = new Set<string>()
  for (const f of fields) {
    if (seenNames.has(f.name)) throw new Error(`parse: line ${f.line ?? tokLine(ts, i)}: duplicate declaration '${f.name}' in mutual block`)
    seenNames.add(f.name)
  }

  const mutName = `__mut_${i}`
  const tags = assignMutualTags(0, fields.length)
  const targets = new Map<string, MutualTarget>()

  const parsedEntries = fields.map((f, idx) => {
    let val = f.value!
    // Unwrap redundant `rec` inside `mutual` (`fix({name} => inner)` -> `inner`).
    if (
      f.isRec
      && val.tag === "app"
      && val.f.tag === "var" && val.f.name === "fix"
      && val.x.tag === "binder" && val.x.fat
      && val.x.params.length === 1 && val.x.params[0].name === f.name
    ) {
      val = val.x.body
    }
    if (val.tag === "binder" && val.fat && val.params.length >= 1) {
      targets.set(f.name, { name: f.name, arity: val.params.length, tagExpr: tags[idx] })
      return { field: f, arity: val.params.length, params: val.params, body: val.body, pointFree: false }
    }
    // Point-free 1-arg value (e.g. monadic parser block `Toks -> Res`): delayed as `(val)(__arg)`.
    targets.set(f.name, { name: f.name, arity: 1, tagExpr: tags[idx] })
    return { field: f, arity: 1, params: null as Param[] | null, body: val, pointFree: true }
  })

  const argVar = "__marg"
  const branches: Expr[] = parsedEntries.map(entry => {
    if (!entry.pointFree && entry.params) {
      const initShadow = new Set<string>()
      for (const p of entry.params) if (p.name && p.name !== "_") initShadow.add(p.name)
      const rwBody = substMutualExpr(entry.body, mutName, targets, initShadow)
      return mutualUnpackParams(entry.params, argVar, rwBody)
    }
    const rwVal = substMutualExpr(entry.body, mutName, targets, new Set())
    return { tag: "app", f: rwVal, x: { tag: "var", name: argVar } }
  })

  const callVar = "__mcall"
  const fstV: Expr = { tag: "var", name: sugarVarName("pair_fst") }
  const sndV: Expr = { tag: "var", name: sugarVarName("pair_snd") }
  const line = tokLine(ts, i)
  const endLine = endTokLine(ts, pos)

  // Hoist each mutual branch into its own closed top-level helper `__mut_<i>_b<j> := {__mut, __marg} => ...`
  // so bracket abstraction processes each branch independently in O(branch) instead of O(sum(branches)^2),
  // and `auto-compile` specializes each branch into its own Wasm `FoFunc` via `tryLiftRecSpecializedPeer`.
  const branchDecls: RecMember[] = branches.map((br, idx) => ({
    tag: "field",
    name: `${mutName}_b${idx}`,
    type: null,
    value: {
      tag: "binder",
      fat: true,
      params: [{ name: mutName, type: null }, { name: argVar, type: null }],
      body: br,
    },
    head: { tag: "var", name: "let" },
    isMutual: true,
    line: parsedEntries[idx].field.line ?? line,
    endLine: parsedEntries[idx].field.endLine ?? endLine,
  }))
  const branchCalls: Expr[] = branches.map((_, idx) => ({
    tag: "app",
    f: { tag: "app", f: { tag: "var", name: `${mutName}_b${idx}` }, x: { tag: "var", name: mutName } },
    x: { tag: "var", name: argVar },
  }))

  const dispatch = buildMutualDispatch(0, fields.length, { tag: "app", f: fstV, x: { tag: "var", name: callVar } }, branchCalls)
  const mutBody: Expr = {
    tag: "app",
    f: { tag: "binder", fat: true, params: [{ name: argVar, type: null }], body: dispatch },
    x: { tag: "app", f: sndV, x: { tag: "var", name: callVar } },
  }
  const mutFix: Expr = {
    tag: "app",
    f: { tag: "var", name: "fix" },
    x: {
      tag: "binder",
      fat: true,
      params: [{ name: mutName, type: null }],
      body: { tag: "binder", fat: true, params: [{ name: callVar, type: null }], body: mutBody },
    },
  }
  const mutDecl: RecMember = {
    tag: "field",
    name: mutName,
    type: null,
    value: mutFix,
    head: { tag: "var", name: "let" },
    isRec: true,
    isMutual: true,
    line,
    endLine,
  }
  const wrappers: RecMember[] = parsedEntries.map((entry, idx) => ({
    ...entry.field,
    value: mutualMakeWrapper(mutName, tags[idx], entry.arity),
    isRec: undefined,
    isMutual: true,
  }))
  return ok([...branchDecls, mutDecl, ...wrappers], pos)
}

const itemP: P<RecMember | RecMember[]> = nl(alt<RecMember | RecMember[]>(rawItemP, mutualItemP, openGivenItem, openItem, exportItemP, dataItemP, implItemP, topFieldP, headFieldP, equationItem))

// Parse source into items.
export function parseItems(src: string, sourcePath?: string): RecMember[] {
  const toks = tokenize(src, sourcePath)
  const items: RecMember[] = []
  let pos = 0
  while (toks[pos].t === "nl") pos++
  if (toks[pos]?.t === "punct" && (toks[pos] as any).v === "#" && toks[pos + 1]?.t === "id" && (toks[pos + 1] as any).v === "raw") {
    pos += 2
    while (toks[pos]?.t === "nl") pos++
  }
  while (toks[pos].t !== "eof") {
    const r = itemP(toks, pos)
    if (!r.ok) throw new Error(`parse: ${r.msg}`)
    const itemSpan = spanBetween(toks, pos, r.pos)
    // Top-level field redefinition is now guard-mediated (a rebind request), so it is
    // legal syntax; the driver rejects UNGUARDED duplicates (the old accident check
    // moved there, where guard knowledge lives). Braced records still reject
    // duplicates at parse time. An `open given { … }` block yields one member per
    // dependency (the desugar to the line form), spliced here.
    if (Array.isArray(r.v)) {
      for (const it of r.v) { if (!spanOf(it)) attachSpan(it, itemSpan); items.push(it) }
    } else {
      if (!spanOf(r.v)) attachSpan(r.v, itemSpan)
      items.push(r.v)
    }
    pos = r.pos
    while (toks[pos].t === "nl" || (toks[pos].t === "punct" && (toks[pos] as any).v === ";")) pos++
  }
  return items
}

// Parse a single expression.
export function parseExpr(src: string, sourcePath?: string): Expr {
  const toks = tokenize(src, sourcePath)
  let pos = 0
  while (toks[pos].t === "nl") pos++
  const r = expr(toks, pos)
  if (!r.ok) throw new Error(`parse: ${r.msg}`)
  pos = r.pos
  while (toks[pos].t === "nl") pos++
  if (toks[pos].t !== "eof")
    throw new Error(`parse: unexpected trailing ${describe(toks[pos])}`)
  return r.v
}
