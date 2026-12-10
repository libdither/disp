// Pure TypeScript mirror of the 10-constructor `Syn` data tree (`lib/syntax/syn.disp`)
// and multi-mode analyzer (`lib/syntax/alg.disp`).
//
// Zero per-language logic lives here: any carved `List(Pair(Str, Syn))` grammar
// exported by Disp (`lib/syntax/presets.disp`, `lib/syntax/module_syn.disp`, or
// user `#syntax` files) is decoded ONCE via `decodeSynGrammar` into plain JSON
// `SynGrammar`, then analyzed on the main thread in <1ms per keystroke.

import type { Tree } from "../eval/eager.js"
import type { Session } from "../eval/types.js"

// ---- 1. JSON-serializable `Syn` AST & Grammar ------------------------------

export type SynNode =
  | { tag: "Lit"; text: string }
  | { tag: "Tok"; kind: string }
  | { tag: "Seq"; a: SynNode; b: SynNode }
  | { tag: "Alt"; a: SynNode; b: SynNode }
  | { tag: "Map"; x: SynNode }
  | { tag: "Ref"; slot: string }
  | { tag: "Chain"; base: SynNode; tail: SynNode }
  | { tag: "Rpn"; qo: string; qc: string; appW: string }
  | { tag: "Local"; x: SynNode }
  | { tag: "Delim"; l: string; x: SynNode; r: string }
  | { tag: "Sync"; slot: string; x: SynNode }
  | { tag: "Build"; ctor: string; x: SynNode }
  | { tag: "Perm"; kind: string; x: SynNode }
  | { tag: "NoNewline"; x: SynNode }
  | { tag: "PeekBalanced"; open: string; close: string; follow: string; x: SynNode }
  | { tag: "OptLit"; text: string; printDefault: boolean }
  | { tag: "Fail" }

export type SynGrammar = Record<string, SynNode>

export interface SpanTok {
  kind: "num" | "id" | "sym" | "str"
  val: string
  numVal?: number
  start: number
  end: number
}

export interface SynDiag {
  /** 0-based token index (matches `alg.disp` `parse_diag`) */
  tokPos: number
  /** 0-based char offset in the analyzed text */
  start: number
  end: number
  expected: string[]
  found: string
}

export type HighlightRole = "kw" | "punct" | "num" | "str" | "var" | "op"

export interface HighlightSpan {
  role: HighlightRole
  start: number
  end: number
}

export interface RecoverResult {
  holes: { tokPos: number; expected: string[] }[]
  diags: SynDiag[]
  consumedTokens: number
  totalTokens: number
}

// ---- 2. Decode Disp `List(Pair(Str, Syn))` Tree -> `SynGrammar` JSON -------

function decodeNat(s: Session<Tree>, t: Tree): number {
  let n = 0
  let cur = t
  for (;;) {
    const c = s.classify!(cur)
    if (c.tag === "leaf") return n
    if (c.tag !== "fork") throw new Error("syn_mirror: expected Nat")
    n++
    cur = c.right
  }
}

function decodeStr(s: Session<Tree>, t: Tree): string {
  const codes: number[] = []
  let cur = t
  for (;;) {
    const c = s.classify!(cur)
    if (c.tag === "leaf") return String.fromCodePoint(...codes)
    if (c.tag !== "fork") throw new Error("syn_mirror: expected Str")
    codes.push(decodeNat(s, c.left))
    cur = c.right
  }
}

function decodePair(s: Session<Tree>, t: Tree): [Tree, Tree] {
  const c = s.classify!(t)
  if (c.tag !== "fork") throw new Error("syn_mirror: expected Pair")
  return [c.left, c.right]
}

function decodeSynNode(s: Session<Tree>, t: Tree): SynNode {
  const [tagT, pay] = decodePair(s, t)
  const tag = decodeStr(s, tagT)
  switch (tag) {
    case "Lit":
      return { tag: "Lit", text: decodeStr(s, pay) }
    case "Tok":
      return { tag: "Tok", kind: decodeStr(s, pay) }
    case "Seq": {
      const [a, b] = decodePair(s, pay)
      return { tag: "Seq", a: decodeSynNode(s, a), b: decodeSynNode(s, b) }
    }
    case "Alt": {
      const [a, b] = decodePair(s, pay)
      return { tag: "Alt", a: decodeSynNode(s, a), b: decodeSynNode(s, b) }
    }
    case "Map": {
      const [, x] = decodePair(s, pay)
      return { tag: "Map", x: decodeSynNode(s, x) }
    }
    case "Ref":
      return { tag: "Ref", slot: decodeStr(s, pay) }
    case "Chain": {
      const [base, rest] = decodePair(s, pay)
      const [, tail] = decodePair(s, rest)
      return { tag: "Chain", base: decodeSynNode(s, base), tail: decodeSynNode(s, tail) }
    }
    case "Rpn": {
      const [qo, rest] = decodePair(s, pay)
      const [qc, appW] = decodePair(s, rest)
      return { tag: "Rpn", qo: decodeStr(s, qo), qc: decodeStr(s, qc), appW: decodeStr(s, appW) }
    }
    case "Local": {
      const [, x] = decodePair(s, pay)
      return { tag: "Local", x: decodeSynNode(s, x) }
    }
    case "Delim": {
      const [l, rest] = decodePair(s, pay)
      const [x, r] = decodePair(s, rest)
      return { tag: "Delim", l: decodeStr(s, l), x: decodeSynNode(s, x), r: decodeStr(s, r) }
    }
    case "Sync": {
      const [slot, x] = decodePair(s, pay)
      return { tag: "Sync", slot: decodeStr(s, slot), x: decodeSynNode(s, x) }
    }
    case "Build": {
      const [ctor, x] = decodePair(s, pay)
      return { tag: "Build", ctor: decodeStr(s, ctor), x: decodeSynNode(s, x) }
    }
    case "Perm": {
      const [kind, x] = decodePair(s, pay)
      return { tag: "Perm", kind: decodeStr(s, kind), x: decodeSynNode(s, x) }
    }
    case "NoNewline":
      return { tag: "NoNewline", x: decodeSynNode(s, pay) }
    case "PeekBalanced": {
      const [open, r1] = decodePair(s, pay)
      const [close, r2] = decodePair(s, r1)
      const [follow, x] = decodePair(s, r2)
      return {
        tag: "PeekBalanced",
        open: decodeStr(s, open),
        close: decodeStr(s, close),
        follow: decodeStr(s, follow),
        x: decodeSynNode(s, x)
      }
    }
    case "OptLit": {
      const [txt, pd] = decodePair(s, pay)
      return { tag: "OptLit", text: decodeStr(s, txt), printDefault: s.classify!(pd).tag === "leaf" }
    }
    default:
      return { tag: "Fail" }
  }
}

/// Decode a Disp `List(Pair(Str, Syn))` grammar value into a plain JSON `SynGrammar`.
export function decodeSynGrammar(s: Session<Tree>, grammarTree: Tree): SynGrammar {
  const out: SynGrammar = {}
  let cur = grammarTree
  for (;;) {
    const c = s.classify!(cur)
    if (c.tag === "leaf") break
    if (c.tag !== "fork") throw new Error("syn_mirror: expected grammar List")
    const [nameT, synT] = decodePair(s, c.left)
    out[decodeStr(s, nameT)] = decodeSynNode(s, synT)
    cur = c.right
  }
  return out
}

// ---- 3. Spanned Tokenizer (bit-for-bit match with `alg.disp` `lex_spanned`)

const isWs = (c: number) => c === 32 || c === 10 || c === 9 || c === 13
const isDigit = (c: number) => c >= 48 && c <= 57
const isAlpha = (c: number) => c === 95 || (c >= 97 && c <= 122) || (c >= 65 && c <= 90)
const isIdCont = (c: number) => isAlpha(c) || isDigit(c) || c === 46
const isTwoSym = (a: number, b: number) =>
  (a === 58 && b === 61) || // :=
  (a === 58 && b === 58) || // ::
  (a === 61 && b === 62) || // =>
  (a === 45 && b === 62) || // ->
  (a === 61 && b === 61) || // ==
  (a === 124 && b === 62)   // |>
const isThreeSym = (a: number, b: number, c: number) => a === 58 && b === 61 && c === 62 // :=>
const isBinSym = (s: string) => s === "+" || s === "-" || s === "*" || s === "=="

export function lexSpanned(code: string): SpanTok[] {
  const out: SpanTok[] = []
  const n = code.length
  let i = 0
  while (i < n) {
    const c = code.charCodeAt(i)
    if (isWs(c)) {
      i++
      continue
    }
    if (c === 47 && i + 1 < n && code.charCodeAt(i + 1) === 47) {
      i += 2
      while (i < n && code.charCodeAt(i) !== 10) i++
      if (i < n) i++
      continue
    }
    if (c === 34) {
      const start = i
      i++
      const s0 = i
      while (i < n && code.charCodeAt(i) !== 34) i++
      const val = code.slice(s0, i)
      if (i < n) i++
      out.push({ kind: "str", val, start, end: i })
      continue
    }
    if (isDigit(c)) {
      const start = i
      let numVal = c - 48
      i++
      while (i < n && isDigit(code.charCodeAt(i))) {
        numVal = numVal * 10 + (code.charCodeAt(i) - 48)
        i++
      }
      out.push({ kind: "num", val: String(numVal), numVal, start, end: i })
      continue
    }
    if (isAlpha(c)) {
      const start = i
      i++
      while (i < n && isIdCont(code.charCodeAt(i))) i++
      out.push({ kind: "id", val: code.slice(start, i), start, end: i })
      continue
    }
    if (i + 2 < n && isThreeSym(c, code.charCodeAt(i + 1), code.charCodeAt(i + 2))) {
      out.push({ kind: "sym", val: code.slice(i, i + 3), start: i, end: i + 3 })
      i += 3
      continue
    }
    if (i + 1 < n && isTwoSym(c, code.charCodeAt(i + 1))) {
      out.push({ kind: "sym", val: code.slice(i, i + 2), start: i, end: i + 2 })
      i += 2
      continue
    }
    out.push({ kind: "sym", val: code[i], start: i, end: i + 1 })
    i++
  }
  return out
}

// ---- 4. Static Grammar Inspection (`collectLits`, `firstSet`) --------------

function dedup(xs: string[]): string[] {
  const seen = new Set<string>()
  const out: string[] = []
  for (const x of xs) {
    if (!seen.has(x)) {
      seen.add(x)
      out.push(x)
    }
  }
  return out
}

export function collectLits(g: SynGrammar): Set<string> {
  const lits = new Set<string>()
  const visit = (s: SynNode) => {
    switch (s.tag) {
      case "Lit":
        lits.add(s.text)
        break
      case "Seq":
      case "Alt":
        visit(s.a)
        visit(s.b)
        break
      case "Map":
      case "Local":
      case "Sync":
      case "Build":
      case "Perm":
      case "NoNewline":
        visit(s.x)
        break
      case "PeekBalanced":
        lits.add(s.open)
        lits.add(s.close)
        lits.add(s.follow)
        visit(s.x)
        break
      case "OptLit":
        lits.add(s.text)
        break
      case "Delim":
        lits.add(s.l)
        visit(s.x)
        lits.add(s.r)
        break
      case "Chain":
        visit(s.base)
        visit(s.tail)
        break
      case "Rpn":
        lits.add(s.qo)
        lits.add(s.qc)
        lits.add(s.appW)
        lits.add("if")
        lits.add("->")
        break
    }
  }
  for (const s of Object.values(g)) visit(s)
  return lits
}

function expectedForKind(k: string): string[] {
  switch (k) {
    case "num": return ["<number>"]
    case "str": return ["<string>"]
    case "ident": return ["<ident>"]
    case "op_add": return ["+", "-"]
    case "op_mul": return ["*"]
    case "op_eq": return ["=="]
    case "op_any": return ["+", "-", "*", "=="]
    default: return [k]
  }
}

export function firstSet(g: SynGrammar, s: SynNode, seen = new Set<string>()): string[] {
  switch (s.tag) {
    case "Lit": return [s.text]
    case "Tok": return expectedForKind(s.kind)
    case "Seq": return firstSet(g, s.a, seen)
    case "Alt": return dedup([...firstSet(g, s.a, seen), ...firstSet(g, s.b, seen)])
    case "Map":
    case "Local":
    case "Sync":
    case "Build":
    case "Perm":
    case "NoNewline": return firstSet(g, s.x, seen)
    case "PeekBalanced": return [s.open]
    case "OptLit": return [s.text]
    case "Delim": return [s.l]
    case "Ref": {
      if (seen.has(s.slot)) return []
      const target = g[s.slot]
      if (!target) return []
      const next = new Set(seen)
      next.add(s.slot)
      return firstSet(g, target, next)
    }
    case "Chain": return firstSet(g, s.base, seen)
    case "Rpn": return [s.qo, "<number>", "<ident>"]
    case "Fail": return []
  }
}

// ---- 5. Token Matching & Helpers -------------------------------------------

function tokLabel(tk: SpanTok | undefined): string {
  if (!tk) return "<eof>"
  if (tk.kind === "str") return `"${tk.val}"`
  return tk.val
}

function matchLit(txt: string, tk: SpanTok | undefined): boolean {
  return tk != null && (tk.kind === "id" || tk.kind === "sym") && tk.val === txt
}

function peekBalancedSpan(open: string, close: string, follow: string, toks: SpanTok[], pos: number): boolean {
  if (!matchLit(open, toks[pos])) return false
  let depth = 1
  for (let i = pos + 1; i < toks.length; i++) {
    if (open !== close && matchLit(open, toks[i])) {
      depth++
    } else if (matchLit(close, toks[i])) {
      depth--
      if (depth === 0) return matchLit(follow, toks[i + 1])
    }
  }
  return false
}

function matchKind(kws: Set<string>, k: string, tk: SpanTok | undefined): boolean {
  if (!tk) return false
  switch (k) {
    case "num": return tk.kind === "num"
    case "str": return tk.kind === "str"
    case "ident": return tk.kind === "id" && !kws.has(tk.val)
    case "op_add": return tk.kind === "sym" && (tk.val === "+" || tk.val === "-")
    case "op_mul": return tk.kind === "sym" && tk.val === "*"
    case "op_eq": return tk.kind === "sym" && tk.val === "=="
    case "op_any": return tk.kind === "sym" && isBinSym(tk.val)
    default: return false
  }
}

function rpnValidate(qo: string, qc: string, appW: string, toks: SpanTok[], start: number, stopQc: boolean): number | null {
  let i = start
  let depth = 0
  while (i < toks.length) {
    const tk = toks[i]
    if (stopQc && tk.kind === "sym" && tk.val === qc) {
      return depth === 1 ? i + 1 : null
    }
    if (tk.kind === "num") {
      depth++
      i++
    } else if (tk.kind === "sym" && tk.val === qo) {
      if (
        i + 3 < toks.length &&
        toks[i + 1].kind === "sym" && toks[i + 1].val === "\\" &&
        toks[i + 2].kind === "id" &&
        toks[i + 3].kind === "sym" && toks[i + 3].val === "->"
      ) {
        const end = rpnValidate(qo, qc, appW, toks, i + 4, true)
        if (end == null) return null
        depth++
        i = end
      } else {
        const end = rpnValidate(qo, qc, appW, toks, i + 1, true)
        if (end == null) return null
        depth++
        i = end
      }
    } else if (tk.kind === "sym" && tk.val === "->") {
      if (depth < 1 || i + 1 >= toks.length || toks[i + 1].kind !== "id") return null
      return rpnValidate(qo, qc, appW, toks, i + 2, stopQc)
    } else if (tk.kind === "id" && tk.val === "if") {
      if (depth < 3) return null
      depth -= 2
      i++
    } else if ((tk.kind === "sym" || tk.kind === "id") && tk.val === appW) {
      if (depth < 2) return null
      depth -= 1
      i++
    } else if (tk.kind === "sym" && isBinSym(tk.val)) {
      if (depth < 2) return null
      depth -= 1
      i++
    } else if (tk.kind === "id") {
      depth++
      i++
    } else {
      return null
    }
  }
  return !stopQc && depth === 1 ? i : null
}

// ---- 6. Mode 1: Strict Validator (`validate`) ------------------------------

export function validateSyn(g: SynGrammar, slot: string, code: string): boolean {
  const kws = collectLits(g)
  const toks = lexSpanned(code)
  const go = (s: SynNode, pos: number): number | null => {
    switch (s.tag) {
      case "Lit": return matchLit(s.text, toks[pos]) ? pos + 1 : null
      case "Tok": return matchKind(kws, s.kind, toks[pos]) ? pos + 1 : null
      case "Seq": {
        const p1 = go(s.a, pos)
        return p1 == null ? null : go(s.b, p1)
      }
      case "Alt": {
        const p1 = go(s.a, pos)
        return p1 != null ? p1 : go(s.b, pos)
      }
      case "Map":
      case "Local":
      case "Sync":
      case "Build":
      case "Perm":
      case "NoNewline": return go(s.x, pos)
      case "PeekBalanced": return peekBalancedSpan(s.open, s.close, s.follow, toks, pos) ? go(s.x, pos) : null
      case "OptLit": return matchLit(s.text, toks[pos]) ? pos + 1 : pos
      case "Delim": {
        if (!matchLit(s.l, toks[pos])) return null
        const p1 = go(s.x, pos + 1)
        if (p1 == null || !matchLit(s.r, toks[p1])) return null
        return p1 + 1
      }
      case "Ref": {
        const target = g[s.slot]
        return target ? go(target, pos) : null
      }
      case "Chain": {
        let cur = go(s.base, pos)
        if (cur == null) return null
        for (;;) {
          const next = go(s.tail, cur)
          if (next == null || next === cur) return cur
          cur = next
        }
      }
      case "Rpn": return rpnValidate(s.qo, s.qc, s.appW, toks, pos, false)
      case "Fail": return null
    }
  }
  const end = go({ tag: "Ref", slot }, 0)
  return end === toks.length
}

// ---- 7. Mode 2: Furthest-Failure Diagnostics + Cursor Autocomplete ---------

interface FurthestErr {
  pos: number
  expected: string[]
  found: string
}

function mergeErr(a: FurthestErr | null, b: FurthestErr | null): FurthestErr | null {
  if (!a) return b
  if (!b) return a
  if (a.pos > b.pos) return a
  if (b.pos > a.pos) return b
  return { pos: a.pos, expected: dedup([...a.expected, ...b.expected]), found: a.found }
}

function diagFromErr(err: FurthestErr, toks: SpanTok[], codeLen: number): SynDiag {
  const tk = toks[err.pos]
  const start = tk ? tk.start : codeLen
  const end = tk ? tk.end : codeLen
  return { tokPos: err.pos, start, end, expected: err.expected, found: err.found }
}

export function parseDiagSyn(
  g: SynGrammar,
  slot: string,
  code: string
): { ok: true } | { ok: false; diag: SynDiag } {
  const kws = collectLits(g)
  const toks = lexSpanned(code)
  const mkErr = (pos: number, expected: string[]): FurthestErr => ({
    pos,
    expected,
    found: tokLabel(toks[pos])
  })

  const go = (s: SynNode, pos: number): [number | null, FurthestErr | null] => {
    switch (s.tag) {
      case "Lit":
        return matchLit(s.text, toks[pos]) ? [pos + 1, null] : [null, mkErr(pos, [s.text])]
      case "Tok":
        return matchKind(kws, s.kind, toks[pos]) ? [pos + 1, null] : [null, mkErr(pos, expectedForKind(s.kind))]
      case "Seq": {
        const [p1, e1] = go(s.a, pos)
        if (p1 == null) return [null, e1]
        const [p2, e2] = go(s.b, p1)
        return [p2, mergeErr(e1, e2)]
      }
      case "Alt": {
        const [p1, e1] = go(s.a, pos)
        if (p1 != null) return [p1, e1]
        const [p2, e2] = go(s.b, pos)
        return [p2, mergeErr(e1, e2)]
      }
      case "Map":
      case "Local":
      case "Sync":
      case "Build":
      case "Perm":
      case "NoNewline":
        return go(s.x, pos)
      case "PeekBalanced":
        return peekBalancedSpan(s.open, s.close, s.follow, toks, pos)
          ? go(s.x, pos)
          : [null, mkErr(pos, [s.open])]
      case "OptLit":
        return matchLit(s.text, toks[pos]) ? [pos + 1, null] : [pos, null]
      case "Delim": {
        if (!matchLit(s.l, toks[pos])) return [null, mkErr(pos, [s.l])]
        const [p1, e1] = go(s.x, pos + 1)
        if (p1 == null) return [null, e1]
        if (!matchLit(s.r, toks[p1])) return [null, mergeErr(e1, mkErr(p1, [s.r]))]
        return [p1 + 1, e1]
      }
      case "Ref": {
        const target = g[s.slot]
        return target ? go(target, pos) : [null, mkErr(pos, [s.slot])]
      }
      case "Chain": {
        const [p0, e0] = go(s.base, pos)
        if (p0 == null) return [null, e0]
        let cur = p0
        let err = e0
        for (;;) {
          const [pt, et] = go(s.tail, cur)
          err = mergeErr(err, et)
          if (pt == null || pt === cur) return [cur, err]
          cur = pt
        }
      }
      case "Rpn": {
        const end = rpnValidate(s.qo, s.qc, s.appW, toks, pos, false)
        return end != null
          ? [end, null]
          : [null, mkErr(pos, [s.qo, "<number>", "<ident>", s.appW, "if"])]
      }
      case "Fail":
        return [null, mkErr(pos, ["<handled-op>"])]
    }
  }

  const [end, err] = go({ tag: "Ref", slot }, 0)
  if (end != null) {
    if (end === toks.length) return { ok: true }
    const trailing = mkErr(end, ["<eof>"])
    const best = mergeErr(err, trailing)!
    return { ok: false, diag: diagFromErr(best, toks, code.length) }
  }
  const best = err ?? { pos: 0, expected: [], found: "<eof>" }
  return { ok: false, diag: diagFromErr(best, toks, code.length) }
}

export function completeAtSyn(g: SynGrammar, slot: string, prefix: string): string[] {
  const res = parseDiagSyn(g, slot, prefix)
  return res.ok ? [] : res.diag.expected
}

// ---- 8. Mode 3: Commit-on-Consumption Error Recovery (`parseRecover`) ------

export function parseRecoverSyn(g: SynGrammar, slot: string, code: string): RecoverResult {
  const kws = collectLits(g)
  const toks = lexSpanned(code)

  interface RecOut {
    pos: number | null
    holes: { tokPos: number; expected: string[] }[]
    diags: SynDiag[]
  }

  const go = (s: SynNode, pos: number): RecOut => {
    switch (s.tag) {
      case "Lit":
        return matchLit(s.text, toks[pos])
          ? { pos: pos + 1, holes: [], diags: [] }
          : { pos: null, holes: [], diags: [] }
      case "Tok":
        return matchKind(kws, s.kind, toks[pos])
          ? { pos: pos + 1, holes: [], diags: [] }
          : { pos: null, holes: [], diags: [] }
      case "Seq": {
        const r1 = go(s.a, pos)
        if (r1.pos == null) return { pos: null, holes: [], diags: [] }
        const r2 = go(s.b, r1.pos)
        if (r2.pos != null) {
          return {
            pos: r2.pos,
            holes: [...r1.holes, ...r2.holes],
            diags: [...r1.diags, ...r2.diags]
          }
        }
        if (r1.pos > pos) {
          const exp = firstSet(g, s.b)
          const tk = toks[r1.pos]
          const diag: SynDiag = {
            tokPos: r1.pos,
            start: tk ? tk.start : code.length,
            end: tk ? tk.end : code.length,
            expected: exp,
            found: tokLabel(tk)
          }
          return {
            pos: r1.pos,
            holes: [...r1.holes, { tokPos: r1.pos, expected: exp }],
            diags: [...r1.diags, diag, ...r2.diags]
          }
        }
        return { pos: null, holes: [], diags: [] }
      }
      case "Alt": {
        const r1 = go(s.a, pos)
        if (r1.pos != null) {
          if (r1.diags.length === 0) return r1
          const r2 = go(s.b, pos)
          if (r2.pos != null && (r2.diags.length === 0 || r2.pos > r1.pos)) return r2
          return r1
        }
        return go(s.b, pos)
      }
      case "Map":
      case "Local":
      case "Sync":
      case "Build":
      case "Perm":
      case "NoNewline":
        return go(s.x, pos)
      case "PeekBalanced":
        return peekBalancedSpan(s.open, s.close, s.follow, toks, pos)
          ? go(s.x, pos)
          : { pos: null, holes: [], diags: [] }
      case "OptLit":
        return matchLit(s.text, toks[pos])
          ? { pos: pos + 1, holes: [], diags: [] }
          : { pos, holes: [], diags: [] }
      case "Delim": {
        if (!matchLit(s.l, toks[pos])) return { pos: null, holes: [], diags: [] }
        const r1 = go(s.x, pos + 1)
        if (r1.pos != null) {
          if (matchLit(s.r, toks[r1.pos])) return { pos: r1.pos + 1, holes: r1.holes, diags: r1.diags }
          const tk = toks[r1.pos]
          const diag: SynDiag = {
            tokPos: r1.pos,
            start: tk ? tk.start : code.length,
            end: tk ? tk.end : code.length,
            expected: [s.r],
            found: tokLabel(tk)
          }
          return { pos: r1.pos, holes: r1.holes, diags: [...r1.diags, diag] }
        }
        const exp = firstSet(g, s.x)
        const tk = toks[pos + 1]
        const diag: SynDiag = {
          tokPos: pos + 1,
          start: tk ? tk.start : code.length,
          end: tk ? tk.end : code.length,
          expected: exp,
          found: tokLabel(tk)
        }
        const closePos = matchLit(s.r, toks[pos + 1]) ? pos + 2 : pos + 1
        return { pos: closePos, holes: [{ tokPos: pos + 1, expected: exp }], diags: [diag, ...r1.diags] }
      }
      case "Ref": {
        const target = g[s.slot]
        return target ? go(target, pos) : { pos: null, holes: [], diags: [] }
      }
      case "Chain": {
        const r0 = go(s.base, pos)
        if (r0.pos == null) return { pos: null, holes: [], diags: [] }
        let cur = r0.pos
        const holes = [...r0.holes]
        const diags = [...r0.diags]
        for (;;) {
          const rt = go(s.tail, cur)
          if (rt.pos == null || rt.pos === cur) {
            return { pos: cur, holes, diags }
          }
          cur = rt.pos
          holes.push(...rt.holes)
          diags.push(...rt.diags)
        }
      }
      case "Rpn": {
        const end = rpnValidate(s.qo, s.qc, s.appW, toks, pos, false)
        if (end != null) return { pos: end, holes: [], diags: [] }
        const exp = [s.qo, "<number>", "<ident>", s.appW, "if"]
        const tk = toks[pos]
        const diag: SynDiag = {
          tokPos: pos,
          start: tk ? tk.start : code.length,
          end: tk ? tk.end : code.length,
          expected: exp,
          found: tokLabel(tk)
        }
        return { pos, holes: [{ tokPos: pos, expected: exp }], diags: [diag] }
      }
      case "Fail":
        return { pos: null, holes: [], diags: [] }
    }
  }

  const root: SynNode = { tag: "Ref", slot }
  const r = go(root, 0)
  if (r.pos != null) {
    return { holes: r.holes, diags: r.diags, consumedTokens: r.pos, totalTokens: toks.length }
  }
  const exp = firstSet(g, root)
  const tk = toks[0]
  return {
    holes: [{ tokPos: 0, expected: exp }],
    diags: [{ tokPos: 0, start: tk ? tk.start : 0, end: tk ? tk.end : 0, expected: exp, found: tokLabel(tk) }],
    consumedTokens: 0,
    totalTokens: toks.length
  }
}

// ---- 9. Mode 4: Zero-Config Semantic Highlighter (`highlight`) -------------

function litRole(txt: string): HighlightRole {
  return txt.length > 0 && isAlpha(txt.charCodeAt(0)) ? "kw" : "punct"
}

function tokRole(k: string): HighlightRole {
  if (k === "num") return "num"
  if (k === "str") return "str"
  if (k === "ident") return "var"
  return "op"
}

function rpnHighlight(qo: string, qc: string, appW: string, toks: SpanTok[], start: number): HighlightSpan[] {
  const spans: HighlightSpan[] = []
  for (let i = start; i < toks.length; i++) {
    const tk = toks[i]
    let role: HighlightRole = "var"
    if (tk.kind === "num") role = "num"
    else if (tk.kind === "str") role = "str"
    else if (tk.kind === "id" && tk.val === "if") role = "kw"
    else if ((tk.kind === "sym" || tk.kind === "id") && (tk.val === appW || isBinSym(tk.val))) role = "op"
    else if (tk.kind === "sym" && (tk.val === qo || tk.val === qc || tk.val === "->" || tk.val === "\\")) role = "punct"
    spans.push({ role, start: tk.start, end: tk.end })
  }
  return spans
}

/// Strict grammar-driven semantic highlighting (matches `alg.disp` `highlight_slot`).
export function highlightSyn(g: SynGrammar, slot: string, code: string): HighlightSpan[] | null {
  const kws = collectLits(g)
  const toks = lexSpanned(code)

  const go = (s: SynNode, pos: number): [HighlightSpan[], number] | null => {
    switch (s.tag) {
      case "Lit": {
        const tk = toks[pos]
        return matchLit(s.text, tk) ? [[{ role: litRole(s.text), start: tk.start, end: tk.end }], pos + 1] : null
      }
      case "Tok": {
        const tk = toks[pos]
        return matchKind(kws, s.kind, tk) ? [[{ role: tokRole(s.kind), start: tk.start, end: tk.end }], pos + 1] : null
      }
      case "Seq": {
        const r1 = go(s.a, pos)
        if (!r1) return null
        const r2 = go(s.b, r1[1])
        if (!r2) return null
        return [[...r1[0], ...r2[0]], r2[1]]
      }
      case "Alt": {
        const r1 = go(s.a, pos)
        return r1 ?? go(s.b, pos)
      }
      case "Map":
      case "Local":
      case "Sync":
      case "Build":
      case "Perm":
      case "NoNewline":
        return go(s.x, pos)
      case "PeekBalanced":
        return peekBalancedSpan(s.open, s.close, s.follow, toks, pos) ? go(s.x, pos) : null
      case "OptLit": {
        const tk = toks[pos]
        return matchLit(s.text, tk) ? [[{ role: litRole(s.text), start: tk.start, end: tk.end }], pos + 1] : [[], pos]
      }
      case "Delim": {
        const tkL = toks[pos]
        if (!matchLit(s.l, tkL)) return null
        const r1 = go(s.x, pos + 1)
        if (!r1) return null
        const tkR = toks[r1[1]]
        if (!matchLit(s.r, tkR)) return null
        return [
          [
            { role: litRole(s.l), start: tkL.start, end: tkL.end },
            ...r1[0],
            { role: litRole(s.r), start: tkR.start, end: tkR.end }
          ],
          r1[1] + 1
        ]
      }
      case "Ref": {
        const target = g[s.slot]
        return target ? go(target, pos) : null
      }
      case "Chain": {
        const r0 = go(s.base, pos)
        if (!r0) return null
        const acc = [...r0[0]]
        let cur = r0[1]
        for (;;) {
          const rt = go(s.tail, cur)
          if (!rt || rt[1] === cur) return [acc, cur]
          acc.push(...rt[0])
          cur = rt[1]
        }
      }
      case "Rpn":
        return [rpnHighlight(s.qo, s.qc, s.appW, toks, pos), toks.length]
      case "Fail":
        return null
    }
  }

  const res = go({ tag: "Ref", slot }, 0)
  if (!res || res[1] !== toks.length) return null
  return res[0]
}

/// Resilient IDE highlighter: uses exact `highlightSyn` when the buffer parses,
/// and falls back to grammar-keyword-aware lexical coloring mid-edit so typing
/// never causes the buffer to lose colors!
export function highlightSynResilient(g: SynGrammar, slot: string, code: string): HighlightSpan[] {
  const exact = highlightSyn(g, slot, code)
  if (exact) return exact
  const kws = collectLits(g)
  const toks = lexSpanned(code)
  return toks.map((tk) => {
    let role: HighlightRole
    if (tk.kind === "num") role = "num"
    else if (tk.kind === "str") role = "str"
    else if (tk.kind === "id") role = kws.has(tk.val) ? "kw" : "var"
    else role = isBinSym(tk.val) ? "op" : "punct"
    return { role, start: tk.start, end: tk.end }
  })
}
