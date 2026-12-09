// Reversible Compact & LLM-Dense `.disp` Dialect Compressor + Corpus Benchmark.
//
// Compares four representations across every real `.disp` module in `lib/` + `core/`:
//   1. Raw `.disp` (original bytes & cl100k-style estimated BPE tokens + gzip)
//   2. Human-compact `.disp` (`#raw` header, elided `: Tree`, `\x -> b`, `if c ? t : e`,
//      compact spacing & blocks) — verified 100% lossless via `parseItems` AST equality!
//   3. LLM-dense `.disp` (trivia-stripped + short-form sigil tokens + fresh 1-char
//      repeated-ident alias header + optional `@id` item-ID retention) — verified 100% lossless!
//   4. Per-file & corpus gzip-9 comparison.
//
// Run directly: `npx tsx scripts/bench-syntax-compression.ts`

import { readdirSync, readFileSync, statSync } from "node:fs"
import { join, relative, resolve } from "node:path"
import { pathToFileURL } from "node:url"
import { gzipSync } from "node:zlib"
import { parseItems, tokenize, type Tok } from "../src/parse.js"

// ---- 1. Estimated cl100k-style BPE Tokenizer --------------------------------

const CL100K_RE =
  /'(?:s|t|re|ve|m|ll|d)| ?[A-Za-z_]+| ?[0-9]{1,3}| ?[^\sA-Za-z0-9_]+|\s*[\r\n]+|\s+(?!\S)|\s+/g

/// Estimate cl100k_base-style BPE token count (pre-tokenizes words/punct/newlines and
/// splits long snake_case / compound identifiers at `_` or every 6 chars).
export function estimateBpeTokens(text: string): number {
  const matches = text.match(CL100K_RE)
  if (!matches) return 0
  let count = 0
  for (const m of matches) {
    const trimmed = m.startsWith(" ") ? m.slice(1) : m
    if (/^[A-Za-z_]+$/.test(trimmed)) {
      if (trimmed.includes("_")) {
        const parts = trimmed.split("_").filter(Boolean)
        for (const p of parts) count += Math.max(1, Math.ceil(p.length / 7))
      } else {
        count += Math.max(1, Math.ceil(trimmed.length / 7))
      }
    } else if (trimmed.length > 3 && /^[^\sA-Za-z0-9_]+$/.test(trimmed)) {
      count += Math.ceil(trimmed.length / 2)
    } else {
      count += 1
    }
  }
  return count
}

// ---- 2. Canonical AST Comparison (`parseItems` sans spans/lines) ------------

const SPAN_KEYS = new Set(["line", "endLine", "startLine", "col", "endCol", "span"])
const GENSYM_RE = /^__[a-z]+_\d+(?:_[a-z0-9]+)*$/

export function canonicalAstJson(src: string, sourcePath = "<mem>"): string {
  const items = parseItems(src, sourcePath)
  const gensymMap = new Map<string, string>()
  return JSON.stringify(items, (key, val) => {
    if (SPAN_KEYS.has(key)) return undefined
    if (typeof val === "string" && GENSYM_RE.test(val)) {
      let canon = gensymMap.get(val)
      if (canon === undefined) {
        canon = `__g${gensymMap.size}`
        gensymMap.set(val, canon)
      }
      return canon
    }
    return val
  })
}

// ---- 3. Exact Disp Token Serializer (respects `call(`, `idx[`, multi-punct) -

const MULTI_PUNCT = new Set([
  ":=>", ":=", "::", "<->[", "<->", "...", "==", "!=", "<=", ">=", "&&", "||", "|>", "++", "--", "=>", "->", "<-",
])

const CALL_PREV_RE = /[A-Za-z0-9_')\]}"△]$/
const IDX_PREV_RE = /[A-Za-z0-9_')\]"]$/
const WORD_END_RE = /[A-Za-z0-9_']$/
const WORD_START_RE = /^[A-Za-z0-9_]/

function tokText(tk: Tok): string {
  switch (tk.t) {
    case "id":
    case "kw":
      return tk.v
    case "num":
      return String(tk.v)
    case "str":
      return `"${tk.v}"`
    case "leaf":
      return "t"
    case "punct":
      if (tk.v === "call(") return "("
      if (tk.v === "idx[") return "["
      return tk.v
    case "nl":
      return "\n"
    case "eof":
      return ""
  }
}

function wouldMergePunct(prevTxt: string, nextTxt: string): boolean {
  const pair = prevTxt + nextTxt
  if (pair.startsWith("//") || pair.startsWith("/*")) return true
  for (const mp of MULTI_PUNCT) {
    if (pair.startsWith(mp) && mp.length > prevTxt.length) return true
  }
  return false
}

function needsSpaceBetween(prev: Tok, prevTxt: string, cur: Tok, curTxt: string, readable: boolean): boolean {
  if (prev.t === "nl" || cur.t === "nl") return false
  if (cur.t === "punct" && (cur.v === "call(" || cur.v === "idx[")) return false
  // Plain `(` after call-eligible prev MUST have a space so it doesn't lex as `call(`!
  if (cur.t === "punct" && cur.v === "(" && CALL_PREV_RE.test(prevTxt)) return true
  // Plain `[` after idx-eligible prev MUST have a space so it doesn't lex as `idx[`!
  if (cur.t === "punct" && cur.v === "[" && IDX_PREV_RE.test(prevTxt)) return true
  // Adjacent words / numbers / leaf `t` MUST have a space
  if (WORD_END_RE.test(prevTxt) && WORD_START_RE.test(curTxt)) return true
  // Prevent `'` after ident from gluing onto primed ident
  if (WORD_END_RE.test(prevTxt) && curTxt.startsWith("'")) return true
  // Prevent two puncts from merging into a longer multi-char Disp operator or comment
  if (prev.t === "punct" && cur.t === "punct" && wouldMergePunct(prevTxt, curTxt)) return true
  // Prevent `/` + `/` or `/` + `*` if any future punct starts with `/`
  if ((prevTxt.endsWith("/") && (curTxt.startsWith("/") || curTxt.startsWith("*")))) return true

  if (!readable) return false

  // Human-readable compact spacing: single space around `:=`, `:=>`, `=>`, `->`, `::`, `=`, binary ops
  const spacedOps = new Set([":=", ":=>", "=>", "->", "::", "=", "==", "!=", "<=", ">=", "&&", "||", "|>", "++", "+", "-", "*"])
  if (cur.t === "punct" && spacedOps.has(cur.v)) return true
  if (prev.t === "punct" && spacedOps.has(prev.v)) return true
  if (prev.t === "punct" && prev.v === ",") return true
  return false
}

export function serializeDispTokens(toks: Tok[], readable = false): string {
  let out = ""
  let prev: Tok | null = null
  let prevTxt = ""
  for (const tk of toks) {
    if (tk.t === "eof") break
    if (tk.t === "nl") {
      if (out.length > 0 && !out.endsWith("\n")) out += "\n"
      prev = tk
      prevTxt = "\n"
      continue
    }
    const curTxt = tokText(tk)
    if (prev !== null && prev.t !== "nl") {
      if (needsSpaceBetween(prev, prevTxt, tk, curTxt, readable)) out += " "
    }
    out += curTxt
    prev = tk
    prevTxt = curTxt
  }
  return out.trimEnd()
}

// ---- 4. Top-Level Item Splitter & Safe Newline Pruning ----------------------

function splitTopLevelItems(toks: Tok[]): Tok[][] {
  const items: Tok[][] = []
  let cur: Tok[] = []
  let depth = 0
  for (const tk of toks) {
    if (tk.t === "eof") break
    if (tk.t === "nl" && depth === 0) {
      if (cur.length > 0) {
        items.push(cur)
        cur = []
      }
      continue
    }
    if (tk.t === "punct") {
      if (tk.v === "(" || tk.v === "call(" || tk.v === "[" || tk.v === "idx[" || tk.v === "{") depth++
      else if (tk.v === ")" || tk.v === "]" || tk.v === "}") depth = Math.max(0, depth - 1)
    }
    cur.push(tk)
  }
  if (cur.length > 0) items.push(cur)
  return items
}

/// Remove newlines that are purely formatting inside balanced expressions where Disp ignores them.
const SAFE_NL_AFTER = new Set([",", "=>", ":=>", ":=", "->", "||", "&&", "++", "+", "-", "*", "==", "!=", "<=", ">=", "|>", "(", "call(", "[", "idx["])

function pruneRedundantNewlines(toks: Tok[]): Tok[] {
  const out: Tok[] = []
  let depth = 0
  for (let i = 0; i < toks.length; i++) {
    const tk = toks[i]
    if (tk.t === "eof") continue
    if (tk.t === "punct") {
      if (tk.v === "(" || tk.v === "call(" || tk.v === "[" || tk.v === "idx[" || tk.v === "{") depth++
      else if (tk.v === ")" || tk.v === "]" || tk.v === "}") depth = Math.max(0, depth - 1)
    }
    if (tk.t === "nl") {
      const prev = out[out.length - 1]
      const next = toks[i + 1]
      if (!prev || prev.t === "nl") continue
      if (depth > 0 && prev.t === "punct" && SAFE_NL_AFTER.has(prev.v)) continue
      if (depth > 0 && next && next.t === "punct" && (next.v === ")" || next.v === "]" || next.v === "}")) continue
      out.push(tk)
    } else {
      out.push(tk)
    }
  }
  while (out.length > 0 && out[out.length - 1].t === "nl") out.pop()
  return out
}

// ---- 5. Reversible Structural Sugar Helpers (Compact & Dense) ---------------

function findMatchingClose(toks: Tok[], openIdx: number, openV: string, closeV: string): number {
  let depth = 0
  for (let i = openIdx; i < toks.length; i++) {
    const tk = toks[i]
    if (tk.t === "punct") {
      if (tk.v === openV || (openV === "(" && tk.v === "call(") || (openV === "[" && tk.v === "idx[")) depth++
      else if (tk.v === closeV) {
        depth--
        if (depth === 0) return i
      }
    }
  }
  return -1
}

/// Rewrite `{x} =>` and `{x, y} =>` into `\x->` / `\x, y->` (100% collision-free because `\` is unused in Disp).
function compactSimpleLambdas(toks: Tok[]): Tok[] {
  const out: Tok[] = []
  let i = 0
  while (i < toks.length) {
    const tk = toks[i]
    if (tk.t === "punct" && tk.v === "{") {
      const close = findMatchingClose(toks, i, "{", "}")
      const afterClose = close > i + 1 ? toks[close + 1] : undefined
      if (afterClose && afterClose.t === "punct" && afterClose.v === "=>") {
        // Check that inside `{ ... }` is ONLY `id (, id)*` (no `:`, no `nl`, no nested `{}`)
        let simple = true
        const params: Tok[] = []
        let expectId = true
        for (let j = i + 1; j < close; j++) {
          const inner = toks[j]
          if (expectId && inner.t === "id") {
            params.push(inner)
            expectId = false
          } else if (!expectId && inner.t === "punct" && inner.v === ",") {
            params.push(inner)
            expectId = true
          } else {
            simple = false
            break
          }
        }
        if (simple && !expectId && params.length > 0) {
          out.push({ t: "punct", v: "\\" })
          for (const p of params) out.push(p)
          out.push({ t: "punct", v: "->" })
          i = close + 2
          continue
        }
      }
    }
    out.push(tk)
    i++
  }
  return out
}

function expandSimpleLambdas(toks: Tok[]): Tok[] {
  const out: Tok[] = []
  let i = 0
  while (i < toks.length) {
    const tk = toks[i]
    if (tk.t === "punct" && tk.v === "\\") {
      let j = i + 1
      while (j < toks.length) {
        const cur = toks[j]
        if (cur.t === "punct" && cur.v === "->") break
        j++
      }
      if (j < toks.length) {
        out.push({ t: "punct", v: "{" })
        for (let k = i + 1; k < j; k++) out.push(toks[k])
        out.push({ t: "punct", v: "}" })
        out.push({ t: "punct", v: "=>" })
        i = j + 1
        continue
      }
    }
    out.push(tk)
    i++
  }
  return out
}

const TREE_ELIDE_FOLLOW = new Set([",", "}", ")", ":=", ":=>", "->"])

/// Elide default `: Tree` / `:: Tree` before `,`, `}`, `)`, `:=`, `:=>`, `->` and `-> Tree` before `:=` / `:=>`.
function elideDefaultTree(toks: Tok[]): Tok[] {
  const out: Tok[] = []
  for (let i = 0; i < toks.length; i++) {
    const tk = toks[i]
    const next = toks[i + 1]
    const after = toks[i + 2]
    if (
      tk.t === "punct" &&
      (tk.v === ":" || tk.v === "::") &&
      next?.t === "id" &&
      next.v === "Tree" &&
      after?.t === "punct" &&
      TREE_ELIDE_FOLLOW.has(after.v)
    ) {
      out.push(tk)
      i++ // skip `Tree`
      continue
    }
    if (
      tk.t === "punct" &&
      tk.v === "->" &&
      next?.t === "id" &&
      next.v === "Tree" &&
      after?.t === "punct" &&
      (after.v === ":=" || after.v === ":=>")
    ) {
      out.push(tk)
      i++ // skip `Tree`
      continue
    }
    out.push(tk)
  }
  return out
}

function restoreDefaultTree(toks: Tok[]): Tok[] {
  const out: Tok[] = []
  for (let i = 0; i < toks.length; i++) {
    const tk = toks[i]
    const next = toks[i + 1]
    out.push(tk)
    if (
      tk.t === "punct" &&
      (tk.v === ":" || tk.v === "::") &&
      next?.t === "punct" &&
      TREE_ELIDE_FOLLOW.has(next.v)
    ) {
      out.push({ t: "id", v: "Tree" })
    } else if (
      tk.t === "punct" &&
      tk.v === "->" &&
      next?.t === "punct" &&
      (next.v === ":=" || next.v === ":=>")
    ) {
      out.push({ t: "id", v: "Tree" })
    }
  }
  return out
}

const SAFE_IF_END = new Set([")", "]", "}", ",", ";"])

/// Compact single-line `if (c) { t } else { e }` -> `if c ? t : e` (when `t` & `e` are clean single-expr blocks
/// and the following token safely terminates `e` so decompression is 100% unambiguous).
function compactSimpleIfs(toks: Tok[]): Tok[] {
  const out: Tok[] = []
  let i = 0
  while (i < toks.length) {
    const tk = toks[i]
    const nextTk = toks[i + 1]
    if (tk.t === "kw" && tk.v === "if" && nextTk && nextTk.t === "punct" && nextTk.v === "(") {
      const cEnd = findMatchingClose(toks, i + 1, "(", ")")
      const tOpen = cEnd > i + 2 ? toks[cEnd + 1] : undefined
      if (tOpen && tOpen.t === "punct" && tOpen.v === "{") {
        const tEnd = findMatchingClose(toks, cEnd + 1, "{", "}")
        const elseTk = tEnd > cEnd + 2 ? toks[tEnd + 1] : undefined
        const eOpen = tEnd > cEnd + 2 ? toks[tEnd + 2] : undefined
        if (
          elseTk &&
          elseTk.t === "kw" &&
          elseTk.v === "else" &&
          eOpen &&
          eOpen.t === "punct" &&
          eOpen.v === "{"
        ) {
          const eEnd = findMatchingClose(toks, tEnd + 2, "{", "}")
          const after = eEnd > 0 ? toks[eEnd + 1] : undefined
          const afterOk = !after || after.t === "nl" || after.t === "eof" || (after.t === "punct" && SAFE_IF_END.has(after.v))
          if (eEnd > tEnd + 3 && afterOk) {
            const cSlice = toks.slice(i + 2, cEnd)
            const tSlice = toks.slice(cEnd + 2, tEnd)
            const eSlice = toks.slice(tEnd + 3, eEnd)
            const isClean = (xs: Tok[], forbidColon: boolean, forbidTopSafeEnd = false) => {
              let depth = 0
              for (const x of xs) {
                if (x.t === "nl") return false
                if (x.t === "kw" && (x.v === "if" || x.v === "else" || x.v === "match")) return false
                if (x.t === "id" && x.v === "let") return false
                if (x.t === "punct") {
                  if (x.v === "{" || x.v === "}" || x.v === ";" || x.v === "?" || (forbidColon && x.v === ":")) return false
                  if (forbidTopSafeEnd && depth === 0 && SAFE_IF_END.has(x.v)) return false
                  if (x.v === "(" || x.v === "call(" || x.v === "[" || x.v === "idx[") depth++
                  else if (x.v === ")" || x.v === "]") depth--
                }
              }
              return true
            }
            if (isClean(cSlice, false) && isClean(tSlice, true) && isClean(eSlice, true, true)) {
              out.push({ t: "kw", v: "if" })
              for (const x of cSlice) out.push(x)
              out.push({ t: "punct", v: "?" })
              for (const x of tSlice) out.push(x)
              out.push({ t: "punct", v: ":" })
              for (const x of eSlice) out.push(x)
              i = eEnd + 1
              continue
            }
          }
        }
      }
    }
    out.push(tk)
    i++
  }
  return out
}

function expandSimpleIfs(toks: Tok[]): Tok[] {
  const out: Tok[] = []
  let i = 0
  while (i < toks.length) {
    const tk = toks[i]
    if (tk.t === "kw" && tk.v === "if") {
      // Look ahead at depth 0 for `?` before `{` or `nl` or `then`
      let qIdx = -1
      let depth = 0
      for (let j = i + 1; j < toks.length; j++) {
        const cur = toks[j]
        if (cur.t === "nl" && depth === 0) break
        if (cur.t === "punct") {
          if (cur.v === "(" || cur.v === "call(" || cur.v === "[" || cur.v === "idx[" || cur.v === "{") {
            if (cur.v === "{" && depth === 0) break
            depth++
          } else if (cur.v === ")" || cur.v === "]" || cur.v === "}") {
            if (depth === 0) break
            depth--
          } else if (cur.v === "?" && depth === 0) {
            qIdx = j
            break
          }
        } else if (cur.t === "kw" && cur.v === "then" && depth === 0) {
          break
        }
      }
      if (qIdx > i + 1) {
        let colIdx = -1
        depth = 0
        for (let j = qIdx + 1; j < toks.length; j++) {
          const cur = toks[j]
          if (cur.t === "punct") {
            if (cur.v === "(" || cur.v === "call(" || cur.v === "[" || cur.v === "idx[" || cur.v === "{") depth++
            else if (cur.v === ")" || cur.v === "]" || cur.v === "}") {
              if (depth === 0) break
              depth--
            } else if (cur.v === ":" && depth === 0) {
              colIdx = j
              break
            }
          }
        }
        if (colIdx > qIdx + 1) {
          let eEnd = colIdx + 1
          depth = 0
          while (eEnd < toks.length) {
            const cur = toks[eEnd]
            if (depth === 0 && (cur.t === "nl" || cur.t === "eof" || (cur.t === "punct" && SAFE_IF_END.has(cur.v)))) {
              break
            }
            if (cur.t === "punct") {
              if (cur.v === "(" || cur.v === "call(" || cur.v === "[" || cur.v === "idx[" || cur.v === "{") depth++
              else if (cur.v === ")" || cur.v === "]" || cur.v === "}") depth--
            }
            eEnd++
          }
          out.push({ t: "kw", v: "if" })
          out.push({ t: "punct", v: "(" })
          for (let k = i + 1; k < qIdx; k++) out.push(toks[k])
          out.push({ t: "punct", v: ")" })
          out.push({ t: "punct", v: "{" })
          for (let k = qIdx + 1; k < colIdx; k++) out.push(toks[k])
          out.push({ t: "punct", v: "}" })
          out.push({ t: "kw", v: "else" })
          out.push({ t: "punct", v: "{" })
          for (let k = colIdx + 1; k < eEnd; k++) out.push(toks[k])
          out.push({ t: "punct", v: "}" })
          i = eEnd
          continue
        }
      }
    }
    out.push(tk)
    i++
  }
  return out
}

// ---- 6. Extended Dialect Tokenizer (parses Compact & Dense sigil tokens) ----

const EXT_PUNCT = [
  "#raw", "#chk",
  ":=>", ":=", "::", "<->[", "<->", "...", "==", "!=", "<=", ">=", "&&", "||", "|>", "++", "--", "=>", "->", "<-", "→",
  "&r", "&u", "&e", "&t", "&i", "&d", "&n", "&c", "`>",
  "\\", "?", "~", "$", "%", "^", "`", "@", "#",
  "*", "+", "-", "!", ".", ",", ";", "(", ")", "=", ":", "{", "}", "[", "]", "<", ">",
] as const

const KEYWORDS = new Set(["use", "open", "match", "if", "then", "else"])
const IDENT_HEAD = /[A-Za-z_]/
const IDENT_TAIL = /[A-Za-z0-9_']/

function tokenizeExtended(src: string): Tok[] {
  const toks: Tok[] = []
  let i = 0
  const n = src.length
  while (i < n) {
    const c = src[i]
    if (c === " " || c === "\t" || c === "\r") { i++; continue }
    if (c === "\n") {
      if (toks.length > 0 && toks[toks.length - 1].t !== "nl") toks.push({ t: "nl" })
      i++; continue
    }
    if (c === '"') {
      const j = src.indexOf('"', i + 1)
      if (j < 0) throw new Error(`tokenizeExtended: unterminated string at ${i}`)
      toks.push({ t: "str", v: src.slice(i + 1, j) })
      i = j + 1; continue
    }
    if (c === "△") { toks.push({ t: "leaf" }); i++; continue }
    if (c === "t" && !(i + 1 < n && IDENT_TAIL.test(src[i + 1]))) {
      toks.push({ t: "leaf" }); i++; continue
    }
    if (/[0-9]/.test(c)) {
      let j = i + 1
      while (j < n && /[0-9]/.test(src[j])) j++
      toks.push({ t: "num", v: Number(src.slice(i, j)) })
      i = j; continue
    }
    if (c === "[" && i > 0 && /[A-Za-z0-9_')\]"]/.test(src[i - 1])) {
      toks.push({ t: "punct", v: "idx[" }); i++; continue
    }
    if (c === "(" && i > 0 && /[A-Za-z0-9_')\]}"△]/.test(src[i - 1])) {
      toks.push({ t: "punct", v: "call(" }); i++; continue
    }
    const p = EXT_PUNCT.find(p => src.startsWith(p, i))
    if (p) {
      toks.push({ t: "punct", v: p })
      i += p.length; continue
    }
    if (IDENT_HEAD.test(c)) {
      let j = i + 1
      while (j < n && IDENT_TAIL.test(src[j])) j++
      const word = src.slice(i, j)
      toks.push(KEYWORDS.has(word) ? { t: "kw", v: word } : { t: "id", v: word })
      i = j; continue
    }
    throw new Error(`tokenizeExtended: unexpected ${JSON.stringify(c)} at offset ${i}`)
  }
  return toks
}

const EXT_MULTI_PUNCT = new Set(EXT_PUNCT.filter(p => p.length > 1))

function wouldMergeExtPunct(prevTxt: string, nextTxt: string): boolean {
  const pair = prevTxt + nextTxt
  if (pair.startsWith("//") || pair.startsWith("/*")) return true
  for (const mp of EXT_MULTI_PUNCT) {
    if (pair.startsWith(mp) && mp.length > prevTxt.length) return true
  }
  return false
}

function serializeExtendedTokens(toks: Tok[], readable: boolean): string {
  let out = ""
  let prev: Tok | null = null
  let prevTxt = ""
  for (const tk of toks) {
    if (tk.t === "eof") break
    if (tk.t === "nl") {
      if (out.length > 0 && !out.endsWith("\n")) out += "\n"
      prev = tk
      prevTxt = "\n"
      continue
    }
    const curTxt = tokText(tk)
    if (prev !== null && prev.t !== "nl") {
      let sp = false
      if (curTxt === "(" && tk.t === "punct" && tk.v === "call(") sp = false
      else if (curTxt === "[" && tk.t === "punct" && tk.v === "idx[") sp = false
      else if (tk.t === "punct" && tk.v === "(" && CALL_PREV_RE.test(prevTxt)) sp = true
      else if (tk.t === "punct" && tk.v === "[" && IDX_PREV_RE.test(prevTxt)) sp = true
      else if (WORD_END_RE.test(prevTxt) && WORD_START_RE.test(curTxt)) sp = true
      else if (WORD_END_RE.test(prevTxt) && curTxt.startsWith("'")) sp = true
      else if (prev.t === "punct" && wouldMergeExtPunct(prevTxt, curTxt)) sp = true
      else if (prevTxt.endsWith("/") && (curTxt.startsWith("/") || curTxt.startsWith("*"))) sp = true
      // Keep `#raw` / `#chk` / `&r`..`&c` separated from trailing word chars so they don't glue to identifiers
      else if (prev.t === "punct" && prevTxt.length > 1 && /[A-Za-z]$/.test(prevTxt) && WORD_START_RE.test(curTxt)) sp = true
      else if (readable) {
        const spacedOps = new Set([":=", ":=>", "=>", "->", "::", "=", "==", "!=", "<=", ">=", "&&", "||", "|>", "++", "+", "-", "*", "?", ":"])
        if (tk.t === "punct" && spacedOps.has(tk.v)) sp = true
        else if (prev.t === "punct" && (spacedOps.has(prev.v) || prev.v === ",")) sp = true
      }
      if (sp) out += " "
    }
    out += curTxt
    prev = tk
    prevTxt = curTxt
  }
  return out.trimEnd()
}

// ---- 7. Projection 1: Human-Compact `.disp` (Reversible) --------------------

export function compressCompact(src: string): string {
  const toks = tokenize(src)
  const rawItems = splitTopLevelItems(toks)
  const rawPrefixCount = rawItems.filter(
    it => it.length >= 2 && it[0].t === "id" && it[0].v === "raw" && !(it[1].t === "punct" && it[1].v === "{"),
  ).length
  const hoistRaw = rawPrefixCount >= 2 && rawPrefixCount * 2 >= rawItems.length

  const outItems: Tok[][] = []
  for (const it of rawItems) {
    let body = it
    if (hoistRaw) {
      if (it.length >= 2 && it[0].t === "id" && it[0].v === "raw" && !(it[1].t === "punct" && it[1].v === "{")) {
        body = it.slice(1)
      } else {
        body = [{ t: "punct", v: "#chk" }, ...it]
      }
    }
    body = pruneRedundantNewlines(body)
    body = elideDefaultTree(body)
    body = compactSimpleLambdas(body)
    body = compactSimpleIfs(body)
    outItems.push(body)
  }

  const lines: string[] = []
  if (hoistRaw) lines.push("#raw")
  for (const it of outItems) lines.push(serializeExtendedTokens(it, true))
  return lines.join("\n")
}

export function decompressCompact(compact: string): string {
  let body = compact
  let hoistRaw = false
  if (body.startsWith("#raw\n")) {
    hoistRaw = true
    body = body.slice(5)
  } else if (body === "#raw") {
    return ""
  }
  const toks = tokenizeExtended(body)
  const items = splitTopLevelItems(toks)
  const outItems: Tok[][] = []
  for (const it of items) {
    let cur = it
    if (hoistRaw) {
      if (cur.length > 0 && cur[0].t === "punct" && cur[0].v === "#chk") {
        cur = cur.slice(1)
      } else {
        cur = [{ t: "id", v: "raw" }, ...cur]
      }
    }
    cur = expandSimpleIfs(cur)
    cur = expandSimpleLambdas(cur)
    cur = restoreDefaultTree(cur)
    outItems.push(cur)
  }
  return outItems.map(it => serializeDispTokens(it, true)).join("\n")
}

// ---- 8. Projection 2: LLM-Dense `.disp` (Reversible + Alias Header + @id) ---

export interface DenseOptions {
  /** Emit `@0`, `@1`, ... stable item-ID markers on every top-level item. */
  retainItemIds?: boolean
  /** Emit `@a <short>=<ident> ...` repeated-identifier alias header. */
  useAliases?: boolean
}

export interface DenseDecompressResult {
  source: string
  itemIds: number[]
  aliasCount: number
}

function generateFreshAliases(used: Set<string>, needed: number): string[] {
  const out: string[] = []
  // 1-char fresh identifiers (1 byte, 1 BPE token! Skip `t` which is Disp's leaf token)
  const chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnoqrsuvwxyzp"
  for (const ch of chars) {
    if (out.length >= needed) return out
    if (!used.has(ch) && !KEYWORDS.has(ch)) out.push(ch)
  }
  // 2-char fresh identifiers (`a0..z9`, `A0..Z9`)
  for (const ch of chars) {
    for (let d = 0; d <= 9; d++) {
      if (out.length >= needed) return out
      const cand = `${ch}${d}`
      if (!used.has(cand)) out.push(cand)
    }
  }
  return out
}

function applyDenseSigils(toks: Tok[]): Tok[] {
  const out: Tok[] = []
  for (let i = 0; i < toks.length; i++) {
    const tk = toks[i]
    // Multi-word sequences first
    const tk1 = toks[i + 1]
    const tk2 = toks[i + 2]
    if (
      tk.t === "kw" && tk.v === "open" &&
      tk1 && tk1.t === "kw" && tk1.v === "use" &&
      tk2 && tk2.t === "id" && tk2.v === "raw"
    ) {
      out.push({ t: "punct", v: "&r" }); i += 2; continue
    }
    if (tk.t === "kw" && tk.v === "open" && tk1 && tk1.t === "kw" && tk1.v === "use") {
      out.push({ t: "punct", v: "&u" }); i += 1; continue
    }
    if (tk.t === "id") {
      if (tk.v === "raw") { out.push({ t: "punct", v: "#" }); continue }
      if (tk.v === "let") { out.push({ t: "punct", v: "$" }); continue }
      if (tk.v === "rec") { out.push({ t: "punct", v: "^" }); continue }
      if (tk.v === "export") { out.push({ t: "punct", v: "&e" }); continue }
      if (tk.v === "test") { out.push({ t: "punct", v: "&t" }); continue }
      if (tk.v === "impl") { out.push({ t: "punct", v: "&i" }); continue }
      if (tk.v === "data") { out.push({ t: "punct", v: "&d" }); continue }
      if (tk.v === "enum") { out.push({ t: "punct", v: "&n" }); continue }
      if (tk.v === "record") { out.push({ t: "punct", v: "&c" }); continue }
    }
    if (tk.t === "kw") {
      if (tk.v === "if") { out.push({ t: "punct", v: "?" }); continue }
      if (tk.v === "else") { out.push({ t: "punct", v: "~" }); continue }
      if (tk.v === "match") { out.push({ t: "punct", v: "%" }); continue }
    }
    if (tk.t === "punct") {
      if (tk.v === ":=>") { out.push({ t: "punct", v: "`>" }); continue }
      if (tk.v === ":=") { out.push({ t: "punct", v: "`" }); continue }
    }
    out.push(tk)
  }
  return out
}

function unapplyDenseSigils(toks: Tok[]): Tok[] {
  const out: Tok[] = []
  for (const tk of toks) {
    if (tk.t === "punct") {
      switch (tk.v) {
        case "&r":
          out.push({ t: "kw", v: "open" }, { t: "kw", v: "use" }, { t: "id", v: "raw" })
          continue
        case "&u":
          out.push({ t: "kw", v: "open" }, { t: "kw", v: "use" })
          continue
        case "#":
          out.push({ t: "id", v: "raw" }); continue
        case "$":
          out.push({ t: "id", v: "let" }); continue
        case "^":
          out.push({ t: "id", v: "rec" }); continue
        case "&e":
          out.push({ t: "id", v: "export" }); continue
        case "&t":
          out.push({ t: "id", v: "test" }); continue
        case "&i":
          out.push({ t: "id", v: "impl" }); continue
        case "&d":
          out.push({ t: "id", v: "data" }); continue
        case "&n":
          out.push({ t: "id", v: "enum" }); continue
        case "&c":
          out.push({ t: "id", v: "record" }); continue
        case "?":
          out.push({ t: "kw", v: "if" }); continue
        case "~":
          out.push({ t: "kw", v: "else" }); continue
        case "%":
          out.push({ t: "kw", v: "match" }); continue
        case "`>":
          out.push({ t: "punct", v: ":=>" }); continue
        case "`":
          out.push({ t: "punct", v: ":=" }); continue
      }
    }
    out.push(tk)
  }
  return out
}

export function compressDense(src: string, opts: DenseOptions = {}): string {
  const retainItemIds = opts.retainItemIds ?? false
  const useAliases = opts.useAliases ?? true

  const toks = tokenize(src)
  const rawItems = splitTopLevelItems(toks)
  const rawPrefixCount = rawItems.filter(
    it => it.length >= 2 && it[0].t === "id" && it[0].v === "raw" && !(it[1].t === "punct" && it[1].v === "{"),
  ).length
  const hoistRaw = rawPrefixCount >= 2 && rawPrefixCount * 2 >= rawItems.length

  const procItems: Tok[][] = []
  for (const it of rawItems) {
    let body = it
    if (hoistRaw) {
      if (it.length >= 2 && it[0].t === "id" && it[0].v === "raw" && !(it[1].t === "punct" && it[1].v === "{")) {
        body = it.slice(1)
      } else {
        body = [{ t: "punct", v: "#chk" }, ...it]
      }
    }
    body = pruneRedundantNewlines(body)
    body = elideDefaultTree(body)
    body = compactSimpleLambdas(body)
    body = applyDenseSigils(body)
    procItems.push(body)
  }

  // Build repeated-identifier alias table from remaining `id` tokens
  const aliasHeaderPairs: [string, string][] = []
  const aliasMap = new Map<string, string>()
  if (useAliases) {
    const freq = new Map<string, number>()
    const used = new Set<string>()
    for (const it of procItems) {
      for (const tk of it) {
        if (tk.t === "id") {
          used.add(tk.v)
          if (tk.v.length >= 4) freq.set(tk.v, (freq.get(tk.v) ?? 0) + 1)
        }
      }
    }
    const candidates = [...freq.entries()]
      .filter(([, count]) => count >= 2)
      .sort((a, b) => b[1] * (b[0].length - 1) - a[1] * (a[0].length - 1))
    const fresh = generateFreshAliases(used, candidates.length)
    let fi = 0
    for (const [ident, count] of candidates) {
      if (fi >= fresh.length) break
      const short = fresh[fi]
      const saving = count * (ident.length - short.length) - (short.length + 1 + ident.length + 1)
      if (saving > 0) {
        aliasMap.set(ident, short)
        aliasHeaderPairs.push([short, ident])
        fi++
      }
    }
  }

  const lines: string[] = []
  if (hoistRaw) lines.push("#raw")
  if (aliasHeaderPairs.length > 0) {
    lines.push("@a " + aliasHeaderPairs.map(([s, orig]) => `${s}=${orig}`).join(" "))
  }

  for (let idx = 0; idx < procItems.length; idx++) {
    const it = procItems[idx].map(tk =>
      tk.t === "id" && aliasMap.has(tk.v) ? ({ t: "id", v: aliasMap.get(tk.v)! } as Tok) : tk,
    )
    const rendered = serializeExtendedTokens(it, false)
    lines.push(retainItemIds ? `@${idx} ${rendered}` : rendered)
  }
  return lines.join("\n")
}

export function decompressDenseWithMeta(dense: string): DenseDecompressResult {
  const lines = dense.split("\n")
  let pos = 0
  let hoistRaw = false
  if (lines[pos] === "#raw") {
    hoistRaw = true
    pos++
  }
  const revAlias = new Map<string, string>()
  if (lines[pos]?.startsWith("@a ")) {
    for (const entry of lines[pos].slice(3).split(" ")) {
      const eq = entry.indexOf("=")
      if (eq > 0) revAlias.set(entry.slice(0, eq), entry.slice(eq + 1))
    }
    pos++
  }

  const bodyStr = lines.slice(pos).join("\n")
  const toks = tokenizeExtended(bodyStr)
  const items = splitTopLevelItems(toks)
  const itemIds: number[] = []
  const outItems: Tok[][] = []

  for (const it of items) {
    let cur = it
    if (cur.length >= 2 && cur[0].t === "punct" && cur[0].v === "@" && cur[1].t === "num") {
      itemIds.push(cur[1].v)
      cur = cur.slice(2)
    }
    if (revAlias.size > 0) {
      cur = cur.map(tk => (tk.t === "id" && revAlias.has(tk.v) ? ({ t: "id", v: revAlias.get(tk.v)! } as Tok) : tk))
    }
    cur = unapplyDenseSigils(cur)
    if (hoistRaw) {
      if (cur.length > 0 && cur[0].t === "punct" && cur[0].v === "#chk") {
        cur = cur.slice(1)
      } else {
        cur = [{ t: "id", v: "raw" }, ...cur]
      }
    }
    cur = expandSimpleLambdas(cur)
    cur = restoreDefaultTree(cur)
    outItems.push(cur)
  }

  return {
    source: outItems.map(it => serializeDispTokens(it, true)).join("\n"),
    itemIds,
    aliasCount: revAlias.size,
  }
}

export function decompressDense(dense: string): string {
  return decompressDenseWithMeta(dense).source
}

// ---- 9. Corpus Discovery & Benchmark Runner ---------------------------------

export interface FileBenchRow {
  file: string
  rawBytes: number
  rawTokens: number
  rawGzip: number
  compactBytes: number
  compactTokens: number
  compactGzip: number
  compactRoundTripOk: boolean
  denseBytes: number
  denseTokens: number
  denseGzip: number
  denseRoundTripOk: boolean
  denseIdBytes: number
  denseIdTokens: number
  denseIdRoundTripOk: boolean
}

export interface CorpusBenchSummary {
  fileCount: number
  rows: FileBenchRow[]
  totals: {
    rawBytes: number
    rawTokens: number
    rawGzipPerFile: number
    rawGzipCorpus: number
    compactBytes: number
    compactTokens: number
    compactGzipPerFile: number
    compactGzipCorpus: number
    denseBytes: number
    denseTokens: number
    denseGzipPerFile: number
    denseGzipCorpus: number
    denseIdBytes: number
    denseIdTokens: number
    compactPassCount: number
    densePassCount: number
    denseIdPassCount: number
  }
}

export function collectCorpusFiles(repoRoot: string): string[] {
  const walk = (dir: string): string[] => {
    const out: string[] = []
    for (const e of readdirSync(dir)) {
      const p = join(dir, e)
      if (statSync(p).isDirectory()) out.push(...walk(p))
      else if (p.endsWith(".disp") && !p.endsWith(".test.disp")) out.push(p)
    }
    return out
  }
  return [...walk(join(repoRoot, "core")), ...walk(join(repoRoot, "lib"))].sort()
}

export function runCorpusBenchmark(repoRoot: string): CorpusBenchSummary {
  const files = collectCorpusFiles(repoRoot)
  const rows: FileBenchRow[] = []
  const rawAll: string[] = []
  const compactAll: string[] = []
  const denseAll: string[] = []

  const totals = {
    rawBytes: 0,
    rawTokens: 0,
    rawGzipPerFile: 0,
    rawGzipCorpus: 0,
    compactBytes: 0,
    compactTokens: 0,
    compactGzipPerFile: 0,
    compactGzipCorpus: 0,
    denseBytes: 0,
    denseTokens: 0,
    denseGzipPerFile: 0,
    denseGzipCorpus: 0,
    denseIdBytes: 0,
    denseIdTokens: 0,
    compactPassCount: 0,
    densePassCount: 0,
    denseIdPassCount: 0,
  }

  for (const abs of files) {
    const src = readFileSync(abs, "utf8")
    if (src.trimStart().startsWith("#syntax")) continue
    const rel = relative(repoRoot, abs)
    const refAst = canonicalAstJson(src, rel)

    const cmp = compressCompact(src)
    const cmpBack = decompressCompact(cmp)
    let cmpOk = false
    try {
      cmpOk = canonicalAstJson(cmpBack, `${rel}.compact`) === refAst
    } catch {
      cmpOk = false
    }

    const dns = compressDense(src, { retainItemIds: false, useAliases: true })
    const dnsBack = decompressDense(dns)
    let dnsOk = false
    try {
      dnsOk = canonicalAstJson(dnsBack, `${rel}.dense`) === refAst
    } catch {
      dnsOk = false
    }

    const dnsId = compressDense(src, { retainItemIds: true, useAliases: true })
    const dnsIdRes = decompressDenseWithMeta(dnsId)
    let dnsIdOk = false
    try {
      const expectedItems = splitTopLevelItems(tokenize(src)).length
      const idsMatch =
        dnsIdRes.itemIds.length === expectedItems && dnsIdRes.itemIds.every((id, idx) => id === idx)
      dnsIdOk = idsMatch && canonicalAstJson(dnsIdRes.source, `${rel}.dense-id`) === refAst
    } catch {
      dnsIdOk = false
    }

    const rawBytes = Buffer.byteLength(src, "utf8")
    const rawTokens = estimateBpeTokens(src)
    const rawGzip = gzipSync(src, { level: 9 }).length

    const compactBytes = Buffer.byteLength(cmp, "utf8")
    const compactTokens = estimateBpeTokens(cmp)
    const compactGzip = gzipSync(cmp, { level: 9 }).length

    const denseBytes = Buffer.byteLength(dns, "utf8")
    const denseTokens = estimateBpeTokens(dns)
    const denseGzip = gzipSync(dns, { level: 9 }).length

    const denseIdBytes = Buffer.byteLength(dnsId, "utf8")
    const denseIdTokens = estimateBpeTokens(dnsId)

    rows.push({
      file: rel,
      rawBytes,
      rawTokens,
      rawGzip,
      compactBytes,
      compactTokens,
      compactGzip,
      compactRoundTripOk: cmpOk,
      denseBytes,
      denseTokens,
      denseGzip,
      denseRoundTripOk: dnsOk,
      denseIdBytes,
      denseIdTokens,
      denseIdRoundTripOk: dnsIdOk,
    })

    rawAll.push(src)
    compactAll.push(cmp)
    denseAll.push(dns)

    totals.rawBytes += rawBytes
    totals.rawTokens += rawTokens
    totals.rawGzipPerFile += rawGzip
    totals.compactBytes += compactBytes
    totals.compactTokens += compactTokens
    totals.compactGzipPerFile += compactGzip
    totals.denseBytes += denseBytes
    totals.denseTokens += denseTokens
    totals.denseGzipPerFile += denseGzip
    totals.denseIdBytes += denseIdBytes
    totals.denseIdTokens += denseIdTokens
    if (cmpOk) totals.compactPassCount++
    if (dnsOk) totals.densePassCount++
    if (dnsIdOk) totals.denseIdPassCount++
  }

  totals.rawGzipCorpus = gzipSync(rawAll.join("\n"), { level: 9 }).length
  totals.compactGzipCorpus = gzipSync(compactAll.join("\n"), { level: 9 }).length
  totals.denseGzipCorpus = gzipSync(denseAll.join("\n"), { level: 9 }).length

  return { fileCount: rows.length, rows, totals }
}

const pct = (part: number, whole: number): string =>
  whole === 0 ? "0.0%" : `${(((whole - part) / whole) * 100).toFixed(1)}%`

const pad = (s: string, w: number, right = false): string =>
  right ? s.padStart(w) : s.padEnd(w)

function printReport(summary: CorpusBenchSummary): void {
  const { totals, rows, fileCount } = summary
  console.log(`\nDisp Reversible Syntax Compression Benchmark (${fileCount} real .disp files in core/ + lib/)\n`)

  const hdr = [
    pad("Projection", 26),
    pad("Bytes", 10, true),
    pad("Save", 8, true),
    pad("Est. BPE", 10, true),
    pad("Save", 8, true),
    pad("Gzip(sum)", 10, true),
    pad("Gzip(all)", 10, true),
    pad("Round-trip", 12, true),
  ].join(" | ")
  console.log(hdr)
  console.log("-".repeat(hdr.length))

  const line = (
    name: string,
    bytes: number,
    tokens: number,
    gzSum: number | null,
    gzAll: number | null,
    pass: number,
  ) =>
    [
      pad(name, 26),
      pad(bytes.toLocaleString(), 10, true),
      pad(pct(bytes, totals.rawBytes), 8, true),
      pad(tokens.toLocaleString(), 10, true),
      pad(pct(tokens, totals.rawTokens), 8, true),
      pad(gzSum != null ? gzSum.toLocaleString() : "-", 10, true),
      pad(gzAll != null ? gzAll.toLocaleString() : "-", 10, true),
      pad(`${pass}/${fileCount}`, 12, true),
    ].join(" | ")

  console.log(line("Raw .disp", totals.rawBytes, totals.rawTokens, totals.rawGzipPerFile, totals.rawGzipCorpus, fileCount))
  console.log(
    line(
      "Human-Compact .disp",
      totals.compactBytes,
      totals.compactTokens,
      totals.compactGzipPerFile,
      totals.compactGzipCorpus,
      totals.compactPassCount,
    ),
  )
  console.log(
    line(
      "LLM-Dense (aliased)",
      totals.denseBytes,
      totals.denseTokens,
      totals.denseGzipPerFile,
      totals.denseGzipCorpus,
      totals.densePassCount,
    ),
  )
  console.log(
    line(
      "LLM-Dense + @id markers",
      totals.denseIdBytes,
      totals.denseIdTokens,
      null,
      null,
      totals.denseIdPassCount,
    ),
  )

  const top10 = [...rows].sort((a, b) => b.rawBytes - a.rawBytes).slice(0, 10)
  console.log("\nTop 10 largest corpus files:")
  const fhdr = [
    pad("File", 34),
    pad("Raw B", 8, true),
    pad("Cmp B", 8, true),
    pad("Dns B", 8, true),
    pad("Raw Tok", 8, true),
    pad("Dns Tok", 8, true),
    pad("TokSave", 8, true),
    pad("RT", 5, true),
  ].join(" | ")
  console.log(fhdr)
  console.log("-".repeat(fhdr.length))
  for (const r of top10) {
    const ok = r.compactRoundTripOk && r.denseRoundTripOk && r.denseIdRoundTripOk ? "OK" : "FAIL"
    console.log(
      [
        pad(r.file, 34),
        pad(String(r.rawBytes), 8, true),
        pad(String(r.compactBytes), 8, true),
        pad(String(r.denseBytes), 8, true),
        pad(String(r.rawTokens), 8, true),
        pad(String(r.denseTokens), 8, true),
        pad(pct(r.denseTokens, r.rawTokens), 8, true),
        pad(ok, 5, true),
      ].join(" | "),
    )
  }

  const failed = rows.filter(r => !r.compactRoundTripOk || !r.denseRoundTripOk || !r.denseIdRoundTripOk)
  if (failed.length > 0) {
    console.error("\nROUND-TRIP FAILURES:")
    for (const r of failed) {
      console.error(`  ${r.file}: compact=${r.compactRoundTripOk} dense=${r.denseRoundTripOk} denseId=${r.denseIdRoundTripOk}`)
    }
    process.exitCode = 1
  }
}

if (process.argv[1] && import.meta.url === pathToFileURL(resolve(process.argv[1])).href) {
  const repoRoot = resolve(".")
  const summary = runCorpusBenchmark(repoRoot)
  printReport(summary)
}
