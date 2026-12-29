// Continuous scrubbable + animated FLIP syntax & text morphing between reversible views,
// Continuous syntax+text morph overlay with sticky-detent continuum scrubbing, plus cross-pane
// linked provenance highlighting for `/playground` and `/playground/projection`.

import { RangeSetBuilder, type Text } from '@codemirror/state'
import { Decoration, type DecorationSet, type EditorView } from '@codemirror/view'
import {
  classifyEscapeLines,
  tokenizeEscapeLine,
  tokenizeViewLine,
  type SyntaxViewId,
  type ViewToken,
  type ViewTokenRole
} from './syntax-view.ts'
import { renderMathLineHtml } from './math-katex.ts'
import type { ProjectedItemSpan } from './bidirectional-lens.ts'

export { SYNTAX_VIEW_ORDER } from './syntax-options'

export interface MorphTokenRect {
  key: string | null
  /** True when `key` represents a syntax-translation slot (e.g. `if` <-> `?`, `test` <-> `assert_eq!`). */
  isSyntaxSlot: boolean
  /** Canonical logical-line identifier used to detect soft line-wrap reflows vs cross-line moves. */
  lineKey: string
  /** 0-based visual sub-row within its logical line (0 unless the line soft-wrapped). */
  wrapRow: number
  text: string
  /** Optional pre-rendered HTML (used for KaTeX lines in the `math` view). */
  html?: string
  role: ViewTokenRole
  /** Coordinates relative to the editor content origin (gutter-aligned). */
  left: number
  top: number
  width: number
  height: number
}

export interface ViewMorphSnapshot {
  lang: SyntaxViewId
  tokens: MorphTokenRect[]
  font: string
  lineHeight: string
  fgColor: string
  /** Document-relative offset of the reference content box when captured (immune to scroll). */
  originLeft: number
  originTop: number
  /** Reference content element when captured, used to skip cross-host shifts on the same element. */
  originEl?: HTMLElement
  contentHeight: number
}

export interface LinkedProvenance {
  canonId: number
  tokenText: string | null
}

function canonLineInfo(
  spans: ProjectedItemSpan[] | undefined,
  lineNo: number
): { itemKey: string; localLine: number } {
  if (spans) {
    for (const sp of spans) {
      if (lineNo >= sp.viewStartLine && lineNo <= sp.viewEndLine) {
        return { itemKey: `c${sp.canonStartLine}`, localLine: lineNo - sp.viewStartLine }
      }
    }
  }
  return { itemKey: `c${lineNo}`, localLine: 0 }
}

const BOOL_LITERALS = new Set(['true', 'false', 'True', 'False'])

function isSemanticToken(role: ViewTokenRole, text: string): boolean {
  return (
    role === 'def' ||
    role === 'var' ||
    role === 'num' ||
    role === 'str' ||
    role === 'type' ||
    BOOL_LITERALS.has(text)
  )
}

function normLinkedToken(text: string): string {
  return BOOL_LITERALS.has(text) ? text.toLowerCase() : text
}

function stripCommentSigil(text: string): string {
  return text.replace(/^(?:\/\/\/?|--|#|;|⍝|%|\\(?=\s|$))\s*/, '').trim()
}

export interface CommentAtom {
  text: string
  kind: 'ws' | 'sigil' | 'word'
  body: string
}

/// Split a whole-line comment into its sigil (`//`, `--`, `#`, `;`, `⍝`, `\`, `%`), whitespace, and per-word atoms
/// whose concatenation equals `text` byte-for-byte so comments glide word-by-word instead of
/// cross-dissolving as multi-line boxes.
export function splitCommentToken(text: string): CommentAtom[] {
  const body = stripCommentSigil(text.trim())
  const m = text.match(/^(\s*)(\/\/\/?|--|#|;|⍝|%|\\(?=\s|$))(.*)$/)
  const out: CommentAtom[] = []
  let rest = text
  if (m) {
    if (m[1]) out.push({ text: m[1], kind: 'ws', body })
    out.push({ text: m[2], kind: 'sigil', body })
    rest = m[3]
  }
  const pieces = rest.match(/\S+|\s+/g)
  if (pieces) {
    for (const p of pieces) {
      out.push({ text: p, kind: /^\s+$/.test(p) ? 'ws' : 'word', body })
    }
  }
  return out
}

export interface TaggedMorphToken {
  tok: ViewToken
  key: string | null
  isSyntaxSlot: boolean
  lineKey: string
}

/**
 * Assign semantic & syntax-translation match keys to every atomic token on a line so BOTH
 * shared identifiers/literals AND equivalent syntax keywords/operators (e.g. `if` <-> `?`,
 * `:=` <-> `def`/`=`, `=>` <-> `->`/`:`, `test` <-> `!`/`assert_eq!`, `open` <-> `from`/`use`/`>raw`,
 * comment sigils `//` <-> `--` <-> `#` <-> `;` + per-word comment bodies) glide smoothly!
 */
export function tagLineTokens(
  lineToks: ViewToken[],
  lang: SyntaxViewId,
  itemKey: string,
  occCount: Map<string, number>,
  localLine = 0
): TaggedMorphToken[] {
  const nonWs = lineToks.filter((t) => t.text.trim().length > 0)
  const firstTxt = nonWs[0]?.text.trim() ?? ''
  const secondTxt = nonWs[1]?.text.trim() ?? ''
  const codeLineKey = `${itemKey}:${localLine}`
  const isImportLine =
    firstTxt === 'open' ||
    firstTxt === 'import' ||
    firstTxt === 'from' ||
    firstTxt === 'use' ||
    firstTxt === '⎕CY' ||
    firstTxt === 'source' ||
    firstTxt === 'include' ||
    (lang === 'scheme' && secondTxt === 'open')
  const isTestLine =
    firstTxt === 'test' ||
    firstTxt === 'assert' ||
    firstTxt === 'assert_eq' ||
    firstTxt === '⊢' ||
    firstTxt === 'T{' ||
    (lang === 'scheme' && (secondTxt === 'test' || secondTxt === 'check-equal?'))
  const hasFatArrow = nonWs.some((t) => t.text.trim() === '=>')
  let sawDefOp = false
  let sawTestEq = false
  let sawIf = false
  let sawLambda = false

  const nextKey = (base: string): string => {
    const occ = occCount.get(base) ?? 0
    occCount.set(base, occ + 1)
    return `${base}|${occ}`
  }

  const out: TaggedMorphToken[] = []

  for (let idx = 0; idx < lineToks.length; idx++) {
    const tok = lineToks[idx]
    const trimmed = tok.text.trim()
    if (trimmed.length === 0) {
      out.push({ tok, key: null, isSyntaxSlot: false, lineKey: codeLineKey })
      continue
    }

    // 1. Comments — split into syntax-slot sigil (`//`/`--`/`#`/`;`) + atomic per-word tokens
    if (tok.role === 'cmt') {
      const atoms = splitCommentToken(tok.text)
      for (const a of atoms) {
        const cmtLineKey = a.body.length > 0 ? `cmt|${a.body}` : codeLineKey
        if (a.kind === 'ws') {
          out.push({ tok: { role: 'cmt', text: a.text }, key: null, isSyntaxSlot: false, lineKey: cmtLineKey })
        } else if (a.kind === 'sigil') {
          out.push({
            tok: { role: 'cmt', text: a.text },
            key: a.body.length > 0 ? nextKey(`cmt|${a.body}|sigil`) : nextKey(`${itemKey}|syn:cmt_sigil`),
            isSyntaxSlot: true,
            lineKey: cmtLineKey
          })
        } else {
          out.push({
            tok: { role: 'cmt', text: a.text },
            key: a.body.length > 0 ? nextKey(`cmt|${a.body}|w|${a.text}`) : null,
            isSyntaxSlot: false,
            lineKey: cmtLineKey
          })
        }
      }
      continue
    }

    // 2. Semantic tokens (def, var, num, str, type, booleans) — exact identity glide
    if (isSemanticToken(tok.role, trimmed)) {
      const normRole = tok.role === 'def' || tok.role === 'var' || BOOL_LITERALS.has(trimmed) ? 'id' : tok.role
      out.push({
        tok,
        key: nextKey(`${itemKey}|${normRole}|${normLinkedToken(trimmed)}`),
        isSyntaxSlot: false,
        lineKey: codeLineKey
      })
      continue
    }

    // 3. Syntax-translation slots (text + position morph across dialects & skins!)
    if (isImportLine) {
      if (
        trimmed === 'open' ||
        trimmed === 'import' ||
        trimmed === 'from' ||
        trimmed === 'use' ||
        trimmed === '⎕CY' ||
        trimmed === 'source' ||
        trimmed === 'include'
      ) {
        out.push({ tok, key: nextKey(`${itemKey}|syn:open`), isSyntaxSlot: true, lineKey: codeLineKey })
        continue
      }
      if (trimmed === 'raw' || trimmed === 'use_raw') {
        out.push({ tok, key: nextKey(`${itemKey}|syn:open_raw`), isSyntaxSlot: true, lineKey: codeLineKey })
        continue
      }
    }

    if (isTestLine) {
      if (
        trimmed === 'test' ||
        trimmed === 'assert' ||
        trimmed === 'assert_eq' ||
        trimmed === 'check-equal?' ||
        trimmed === '⊢' ||
        trimmed === 'T{'
      ) {
        out.push({ tok, key: nextKey(`${itemKey}|syn:test`), isSyntaxSlot: true, lineKey: codeLineKey })
        continue
      }
      if (!sawTestEq && (trimmed === '=' || trimmed === '==' || trimmed === '≡' || (lang === 'forth' && trimmed === '->') || (lang === 'rust' && trimmed === ','))) {
        sawTestEq = true
        out.push({ tok, key: nextKey(`${itemKey}|syn:test_eq`), isSyntaxSlot: true, lineKey: codeLineKey })
        continue
      }
    }

    // Definition introducer / binding operator
    if (!isImportLine && !isTestLine && !sawDefOp) {
      if (
        trimmed === ':=' ||
        trimmed === ':=>' ||
        trimmed === '←' ||
        trimmed === '≜' ||
        (trimmed === ':' && lang === 'forth' && idx === 0) ||
        (trimmed === '=' && (lang === 'haskell' || lang === 'rust' || lang === 'python' || lang === 'elixir' || lang === 'shell')) ||
        (trimmed === 'fn' && lang === 'rust' && idx < 4) ||
        ((trimmed === 'def' || trimmed === 'defp' || trimmed === 'define' || trimmed === 'constant') && idx < 4)
      ) {
        sawDefOp = true
        out.push({ tok, key: nextKey(`${itemKey}|syn:def`), isSyntaxSlot: true, lineKey: codeLineKey })
        continue
      }
      if (trimmed === '::' || (trimmed === ':' && (lang === 'disp' || lang === 'apl' || lang === 'math'))) {
        out.push({ tok, key: nextKey(`${itemKey}|syn:type_op`), isSyntaxSlot: true, lineKey: codeLineKey })
        continue
      }
    }

    // ADT introducer (`data` <-> `enum` <-> `type`) & pattern-match introducer (`match` <-> `case`)
    if (trimmed === 'data' || trimmed === 'enum') {
      out.push({ tok, key: nextKey(`${itemKey}|syn:data`), isSyntaxSlot: true, lineKey: codeLineKey })
      continue
    }
    if (trimmed === 'match' || (trimmed === 'case' && (lang === 'haskell' || lang === 'shell' || lang === 'forth'))) {
      out.push({ tok, key: nextKey(`${itemKey}|syn:match`), isSyntaxSlot: true, lineKey: codeLineKey })
      continue
    }

    // Lambda introducer & arrow separator
    if (
      trimmed === '\\' ||
      trimmed === 'lambda' ||
      trimmed === '[:' ||
      (trimmed === 'fn' && lang === 'elixir' && sawDefOp) ||
      (trimmed === '|' && lang === 'rust' && !sawLambda) ||
      (trimmed === '{' && (lang === 'disp' || lang === 'apl') && (hasFatArrow || lang === 'apl') && !sawLambda)
    ) {
      sawLambda = true
      out.push({ tok, key: nextKey(`${itemKey}|syn:lam_open`), isSyntaxSlot: true, lineKey: codeLineKey })
      continue
    }
    if (
      trimmed === '=>' ||
      trimmed === '↦' ||
      (trimmed === '⊢' && lang === 'apl' && sawLambda) ||
      (trimmed === '->' && sawLambda) ||
      (trimmed === ':' && lang === 'python' && sawLambda) ||
      (trimmed === '|' && (lang === 'rust' || lang === 'forth') && sawLambda)
    ) {
      sawLambda = false
      out.push({ tok, key: nextKey(`${itemKey}|syn:lam_sep`), isSyntaxSlot: true, lineKey: codeLineKey })
      continue
    }

    // Type arrow `->` / `→` / `--`
    if (trimmed === '->' || trimmed === '→' || (lang === 'forth' && trimmed === '--')) {
      out.push({ tok, key: nextKey(`${itemKey}|syn:arrow`), isSyntaxSlot: true, lineKey: codeLineKey })
      continue
    }

    // Branch (`if` / `then` / `else` / `⋄`)
    if (trimmed === 'if') {
      sawIf = true
      out.push({ tok, key: nextKey(`${itemKey}|syn:if`), isSyntaxSlot: true, lineKey: codeLineKey })
      continue
    }
    if (sawIf && (trimmed === 'then' || (lang === 'elixir' && trimmed === 'do'))) {
      out.push({ tok, key: nextKey(`${itemKey}|syn:then`), isSyntaxSlot: true, lineKey: codeLineKey })
      continue
    }
    if (trimmed === 'else' || trimmed === '⋄' || (lang === 'math' && trimmed === 'otherwise')) {
      out.push({ tok, key: nextKey(`${itemKey}|syn:else`), isSyntaxSlot: true, lineKey: codeLineKey })
      continue
    }

    // Shared binary / arithmetic operators
    if (['+', '-', '*', '×', '==', '≡', '!=', '≠', '<', '<=', '≤', '>', '>=', '≥', '++'].includes(trimmed)) {
      const normOp =
        trimmed === '×' ? '*' :
        trimmed === '≡' ? '==' :
        trimmed === '≠' ? '!=' :
        trimmed === '≤' ? '<=' :
        trimmed === '≥' ? '>=' : trimmed
      out.push({ tok, key: nextKey(`${itemKey}|syn:op:${normOp}`), isSyntaxSlot: true, lineKey: codeLineKey })
      continue
    }

    out.push({ tok, key: null, isSyntaxSlot: false, lineKey: codeLineKey })
  }

  return out
}

const ROLE_CSS_VAR: Record<ViewTokenRole, string> = {
  kw: '--hl-kw',
  punct: '--hl-punct',
  num: '--hl-number',
  str: '--hl-string',
  var: '--fg',
  op: '--hl-op',
  cmt: '--hl-comment',
  type: '--hl-type',
  def: '--hl-fn'
}

interface RoleStyle {
  color: string
  fontWeight: string
  fontStyle: string
}

function resolveRoleStyles(hostEl: HTMLElement, fallback: string): Map<ViewTokenRole, RoleStyle> {
  const map = new Map<ViewTokenRole, RoleStyle>()
  const hostStyle = getComputedStyle(hostEl)
  for (const role of Object.keys(ROLE_CSS_VAR) as ViewTokenRole[]) {
    const probe = hostEl.querySelector(`.svp-tok-${role}, .wb-tok-${role}`)
    if (probe) {
      const ps = getComputedStyle(probe)
      map.set(role, { color: ps.color, fontWeight: ps.fontWeight, fontStyle: ps.fontStyle })
    } else {
      const v = hostStyle.getPropertyValue(ROLE_CSS_VAR[role]).trim()
      map.set(role, {
        color: v || fallback,
        fontWeight: role === 'def' || role === 'kw' ? '600' : '',
        fontStyle: role === 'cmt' ? 'italic' : ''
      })
    }
  }
  return map
}

/// Detect when a matched token crossed a soft line-wrap boundary on the same logical line.
export function isWrapReflow(
  prev: Pick<MorphTokenRect, 'lineKey' | 'wrapRow' | 'left' | 'top'>,
  next: Pick<MorphTokenRect, 'lineKey' | 'wrapRow' | 'left' | 'top'>
): boolean {
  return prev.lineKey === next.lineKey && prev.wrapRow !== next.wrapRow
}

/// Capture exact coordinates of every visible atomic token from a live CodeMirror `EditorView`.
export function captureViewMorphSnapshot(
  cmView: EditorView,
  lang: SyntaxViewId,
  spans?: ProjectedItemSpan[]
): ViewMorphSnapshot {
  const contentEl = cmView.contentDOM
  const contentRect = contentEl.getBoundingClientRect()
  const cs = getComputedStyle(contentEl)
  const font = `${cs.fontWeight} ${cs.fontSize} ${cs.fontFamily}`
  const lineHeight = cs.lineHeight
  const parsedLh = parseFloat(lineHeight) || 18
  const fgColor = cs.color

  const tokens: MorphTokenRect[] = []
  const seenLines = new Set<number>()
  const occCount = new Map<string, number>()

  const allDocLines: string[] = []
  for (let i = 1; i <= cmView.state.doc.lines; i++) allDocLines.push(cmView.state.doc.line(i).text)
  const escMap = lang === 'disp' ? new Map() : classifyEscapeLines(allDocLines)

  for (const { from, to } of cmView.visibleRanges) {
    const startLn = cmView.state.doc.lineAt(from).number
    const endLn = cmView.state.doc.lineAt(to).number
    for (let lnNo = startLn; lnNo <= endLn; lnNo++) {
      if (seenLines.has(lnNo) || seenLines.size > 90) continue
      seenLines.add(lnNo)
      const ln = cmView.state.doc.line(lnNo)
      const { itemKey, localLine } = canonLineInfo(spans, lnNo)
      const escKind = escMap.get(lnNo)
      const rawToks = escKind ? tokenizeEscapeLine(ln.text, escKind) : tokenizeViewLine(ln.text, lang)
      const tagged = tagLineTokens(rawToks, lang, itemKey, occCount, localLine)
      const lineStartCoords = cmView.coordsAtPos(ln.from)
      let off = ln.from
      for (const { tok: tk, key, isSyntaxSlot, lineKey } of tagged) {
        const end = off + tk.text.length
        const trimmed = tk.text.trim()
        if (trimmed.length > 0) {
          const leadWs = tk.text.length - tk.text.trimStart().length
          const tokFrom = off + leadWs
          const tokTo = tokFrom + trimmed.length
          const c1 = cmView.coordsAtPos(tokFrom)
          const c2 = cmView.coordsAtPos(tokTo)
          if (c1 && c2) {
            const lh = Math.max(12, c1.bottom - c1.top || parsedLh)
            const sameLine = Math.abs(c1.top - c2.top) <= 4 && c2.left >= c1.left
            if (sameLine) {
              const wrapRow = lineStartCoords ? Math.max(0, Math.round((c1.top - lineStartCoords.top) / lh)) : 0
              tokens.push({
                key,
                isSyntaxSlot,
                lineKey,
                wrapRow,
                text: trimmed,
                role: tk.role,
                left: c1.left - contentRect.left,
                top: c1.top - contentRect.top,
                width: Math.max(4, c2.left - c1.left),
                height: lh
              })
            }
          }
        }
        off = end
      }
    }
  }

  return {
    lang,
    tokens,
    font,
    lineHeight,
    fgColor,
    originLeft: contentRect.left + window.scrollX,
    originTop: contentRect.top + window.scrollY,
    originEl: contentEl,
    contentHeight: contentRect.height
  }
}

function measureSpanLineRects(
  sp: HTMLSpanElement,
  pr: DOMRect,
  rowTop: number,
  lh: number
): { text: string; left: number; top: number; width: number; height: number; wrapRow: number }[] {
  const rects = sp.getClientRects()
  if (rects.length === 0) return []
  const fullText = sp.textContent ?? ''
  if (rects.length === 1) {
    const r = rects[0]
    if (r.width <= 0 || r.height <= 0) return []
    return [{
      text: fullText,
      left: r.left - pr.left,
      top: r.top - pr.top,
      width: r.width,
      height: r.height,
      wrapRow: Math.max(0, Math.round((r.top - rowTop) / lh))
    }]
  }
  const tn = sp.firstChild
  if (!tn || tn.nodeType !== Node.TEXT_NODE || fullText.length === 0) {
    const r = rects[0]
    return r.width > 0 && r.height > 0
      ? [{
          text: fullText,
          left: r.left - pr.left,
          top: r.top - pr.top,
          width: r.width,
          height: r.height,
          wrapRow: Math.max(0, Math.round((r.top - rowTop) / lh))
        }]
      : []
  }
  const range = document.createRange()
  const out: { text: string; left: number; top: number; width: number; height: number; wrapRow: number }[] = []
  let segStart = 0
  let curTop = rects[0].top
  for (let i = 1; i <= fullText.length; i++) {
    let broke = i === fullText.length
    let nextTop = curTop
    if (!broke) {
      range.setStart(tn, i)
      range.setEnd(tn, i + 1)
      const cr = range.getBoundingClientRect()
      if (cr.height > 0 && Math.abs(cr.top - curTop) > 4) {
        broke = true
        nextTop = cr.top
      }
    }
    if (broke) {
      range.setStart(tn, segStart)
      range.setEnd(tn, i)
      const sr = range.getBoundingClientRect()
      const piece = fullText.slice(segStart, i)
      if (piece.length > 0 && sr.width > 0 && sr.height > 0) {
        out.push({
          text: piece,
          left: sr.left - pr.left,
          top: sr.top - pr.top,
          width: sr.width,
          height: sr.height,
          wrapRow: Math.max(0, Math.round((sr.top - rowTop) / lh))
        })
      }
      segStart = i
      curTop = nextTop
    }
  }
  return out
}

/// Measure any projected view text off-screen using the live editor's (or plain DOM element's)
/// exact typography, wrapping rules, and token styles so measured coordinates match live layout.
export function measureProjectedViewOffscreen(
  refView: EditorView | HTMLElement,
  lang: SyntaxViewId,
  text: string,
  spans?: ProjectedItemSpan[],
  maxLines = 70
): ViewMorphSnapshot {
  const contentEl = refView instanceof HTMLElement ? refView : refView.contentDOM
  const contentRect = contentEl.getBoundingClientRect()
  const cs = getComputedStyle(contentEl)
  const sampleLine = contentEl.querySelector('.cm-line, .cline') as HTMLElement | null
  const lineCs = sampleLine ? getComputedStyle(sampleLine) : cs
  const font = `${cs.fontWeight} ${cs.fontSize} ${cs.fontFamily}`
  const lineHeight = lineCs.lineHeight
  const parsedLh = parseFloat(lineHeight) || 18
  const fgColor = cs.color
  const roleStyles = resolveRoleStyles(contentEl.parentElement ?? contentEl, fgColor)
  const wraps = cs.whiteSpace !== 'pre' && cs.whiteSpace !== 'nowrap'

  const probe = document.createElement('div')
  Object.assign(probe.style, {
    position: 'fixed',
    left: `${contentRect.left}px`,
    top: `${contentRect.top}px`,
    width: wraps ? `${Math.max(120, contentRect.width)}px` : 'max-content',
    minWidth: wraps ? '' : `${contentRect.width}px`,
    paddingTop: cs.paddingTop,
    paddingBottom: cs.paddingBottom,
    paddingLeft: cs.paddingLeft,
    paddingRight: cs.paddingRight,
    font,
    lineHeight,
    letterSpacing: cs.letterSpacing,
    wordSpacing: cs.wordSpacing,
    fontFeatureSettings: cs.fontFeatureSettings,
    fontVariantLigatures: cs.fontVariantLigatures,
    tabSize: cs.tabSize,
    whiteSpace: cs.whiteSpace,
    overflowWrap: cs.overflowWrap,
    wordBreak: cs.wordBreak,
    boxSizing: 'border-box',
    visibility: 'hidden',
    pointerEvents: 'none',
    contain: 'layout'
  })

  const rawLines = text.split('\n').slice(0, maxLines)
  const escMap = lang === 'disp' ? new Map() : classifyEscapeLines(rawLines)
  const occCount = new Map<string, number>()

  interface PendingSpan {
    el: HTMLSpanElement
    row: HTMLDivElement
    key: string | null
    isSyntaxSlot: boolean
    lineKey: string
    role: ViewTokenRole
    html?: string
  }
  const pending: PendingSpan[] = []

  for (let i = 0; i < rawLines.length; i++) {
    const lnNo = i + 1
    const lineText = rawLines[i]
    const row = document.createElement('div')
    row.style.paddingLeft = lineCs.paddingLeft
    row.style.paddingRight = lineCs.paddingRight
    row.style.minHeight = lineHeight
    row.style.lineHeight = lineHeight
    const { itemKey, localLine } = canonLineInfo(spans, lnNo)
    const escKind = escMap.get(lnNo)
    const katexHtml = lang === 'math' ? renderMathLineHtml(lineText, Boolean(escKind)) : null
    if (katexHtml) {
      row.style.height = 'auto'
      const sp = document.createElement('span')
      sp.className = 'math-katex-line'
      sp.innerHTML = katexHtml
      row.appendChild(sp)
      pending.push({ el: sp, row, key: null, isSyntaxSlot: false, lineKey: `${itemKey}:${localLine}`, role: 'var', html: katexHtml })
      probe.appendChild(row)
      continue
    }
    const rawToks = escKind ? tokenizeEscapeLine(lineText, escKind) : tokenizeViewLine(lineText, lang)
    const tagged = tagLineTokens(rawToks, lang, itemKey, occCount, localLine)
    if (lineText.length === 0) {
      row.appendChild(document.createTextNode('\u200b'))
    } else {
      for (const { tok: tk, key, isSyntaxSlot, lineKey } of tagged) {
        const trimmed = tk.text.trim()
        if (trimmed.length === 0) {
          row.appendChild(document.createTextNode(tk.text))
        } else {
          const lead = tk.text.slice(0, tk.text.length - tk.text.trimStart().length)
          const trail = tk.text.slice(tk.text.trimEnd().length)
          if (lead) row.appendChild(document.createTextNode(lead))
          const sp = document.createElement('span')
          sp.textContent = trimmed
          const rs = roleStyles.get(tk.role)
          if (rs?.fontWeight) sp.style.fontWeight = rs.fontWeight
          if (rs?.fontStyle) sp.style.fontStyle = rs.fontStyle
          row.appendChild(sp)
          pending.push({ el: sp, row, key, isSyntaxSlot, lineKey, role: tk.role })
          if (trail) row.appendChild(document.createTextNode(trail))
        }
      }
    }
    probe.appendChild(row)
  }

  document.body.appendChild(probe)
  const tokens: MorphTokenRect[] = []
  let contentHeight = contentRect.height
  try {
    const pr = probe.getBoundingClientRect()
    contentHeight = pr.height
    const rowTopCache = new WeakMap<HTMLDivElement, number>()
    for (const p of pending) {
      let rowTop = rowTopCache.get(p.row)
      if (rowTop === undefined) {
        rowTop = p.row.getBoundingClientRect().top
        rowTopCache.set(p.row, rowTop)
      }
      if (p.html) {
        const r = p.el.getBoundingClientRect()
        if (r.width > 0 || r.height > 0) {
          tokens.push({
            key: p.key,
            isSyntaxSlot: false,
            lineKey: p.lineKey,
            wrapRow: 0,
            text: p.el.textContent ?? '',
            html: p.html,
            role: p.role,
            left: r.left - pr.left,
            top: r.top - pr.top,
            width: r.width,
            height: r.height
          })
        }
        continue
      }
      const segs = measureSpanLineRects(p.el, pr, rowTop, parsedLh)
      for (let s = 0; s < segs.length; s++) {
        const seg = segs[s]
        tokens.push({
          key: segs.length > 1 && p.key ? `${p.key}#${s}` : p.key,
          isSyntaxSlot: p.isSyntaxSlot,
          lineKey: p.lineKey,
          wrapRow: seg.wrapRow,
          text: seg.text,
          role: p.role,
          left: seg.left,
          top: seg.top,
          width: seg.width,
          height: seg.height
        })
      }
    }
  } finally {
    probe.remove()
  }

  return {
    lang,
    tokens,
    font,
    lineHeight,
    fgColor,
    originLeft: contentRect.left + window.scrollX,
    originTop: contentRect.top + window.scrollY,
    originEl: contentEl,
    contentHeight
  }
}

// ---- Continuous Parametric Morph Overlay (scrubbable at any t in [0, 1]!) ----

const lerp = (a: number, b: number, t: number) => a + (b - a) * t
const clamp01 = (x: number) => Math.max(0, Math.min(1, x))
const smoothstep = (x: number) => {
  const c = clamp01(x)
  return c * c * (3 - 2 * c)
}

interface CompiledPairNode {
  kind: 'same' | 'morph' | 'wrap' | 'out' | 'in'
  el: HTMLSpanElement
  oldEl?: HTMLSpanElement
  newEl?: HTMLSpanElement
  ax: number
  ay: number
  bx: number
  by: number
  arcY: number
  /** Horizontal drift for `wrap` portal nodes (signed: + wraps down, - unwraps up). */
  wrapDrift: number
  /** Vertical line-shift accompanying a wrap reflow (0 when the logical line didn't move). */
  wrapLineShiftY: number
  dist: number
  highlight: boolean
  aColor: string
  bColor: string
}

export interface MorphOverlayOptions {
  /** Smoothly interpolate `contentEl`'s height between `from.contentHeight` and `to.contentHeight`. */
  animateHeight?: boolean
}

export interface ContinuousMorphOverlay {
  /** Render the exact interpolated state between `from` and `to` at `t` in `[0, 1]` (plus optional rubber-band `over`). */
  renderPair(from: ViewMorphSnapshot, to: ViewMorphSnapshot, t: number, over?: number): void
  /** Cleanly remove the overlay and restore the underlying editor text. */
  destroy(): void
}

/// Strictly one morph overlay / animation may own a given editor host at a time.
/// Starting a new overlay or `playViewMorph` cancels any prior one first so rapid
/// clicks or overlapping scrub/click transitions can never stack overlays or leak opacity.
const activeHostCleanups = new WeakMap<HTMLElement, () => void>()

function clearHostOverlays(hostEl: HTMLElement) {
  const prev = activeHostCleanups.get(hostEl)
  if (prev) {
    activeHostCleanups.delete(hostEl)
    prev()
  }
  for (const stray of hostEl.querySelectorAll('.disp-morph-overlay')) {
    stray.remove()
  }
}

/// Create a persistent zero-flicker morph overlay over `hostEl` that can be driven continuously
/// by a scrubbable switcher chip (60fps `setProgress`) OR by a smooth timed ease (`playDomViewMorph`).
export function createContinuousMorphOverlay(
  targetView: EditorView | HTMLElement,
  hostEl: HTMLElement,
  opts?: MorphOverlayOptions
): ContinuousMorphOverlay {
  clearHostOverlays(hostEl)
  const contentEl = targetView instanceof HTMLElement ? targetView : targetView.contentDOM
  const contentRect = contentEl.getBoundingClientRect()
  const hostRect = hostEl.getBoundingClientRect()
  const cs = getComputedStyle(contentEl)
  const sampleLine = contentEl.querySelector('.cm-line, .cline') as HTMLElement | null
  const lineCs = sampleLine ? getComputedStyle(sampleLine) : cs
  const lineHeight = lineCs.lineHeight
  const parsedLh = parseFloat(lineHeight) || 18
  const fgColor = cs.color
  const roleStyles = resolveRoleStyles(hostEl, fgColor)
  const accentColor = getComputedStyle(hostEl).getPropertyValue('--accent').trim() || '#2b8a52'
  const prevPos = getComputedStyle(hostEl).position
  if (prevPos === 'static') hostEl.style.position = 'relative'
  const animateHeight = Boolean(opts?.animateHeight)
  const prevHeight = animateHeight ? contentEl.style.height : ''

  const overlay = document.createElement('div')
  overlay.className = 'disp-morph-overlay'
  overlay.setAttribute('aria-hidden', 'true')
  const topOffset = contentRect.top - hostRect.top
  Object.assign(overlay.style, {
    position: 'absolute',
    left: `${contentRect.left - hostRect.left}px`,
    top: `${topOffset}px`,
    width: `${contentRect.width}px`,
    height: `${Math.max(contentRect.height, hostRect.height - Math.max(0, topOffset))}px`,
    overflow: 'visible',
    pointerEvents: 'none',
    zIndex: '25',
    font: `${cs.fontWeight} ${cs.fontSize} ${cs.fontFamily}`,
    lineHeight,
    letterSpacing: cs.letterSpacing,
    wordSpacing: cs.wordSpacing,
    fontFeatureSettings: cs.fontFeatureSettings,
    fontVariantLigatures: cs.fontVariantLigatures,
    transformOrigin: 'top left'
  })

  contentEl.style.opacity = '0'
  hostEl.appendChild(overlay)

  let destroyed = false
  const destroy = () => {
    if (destroyed) return
    destroyed = true
    overlay.remove()
    if (!activeHostCleanups.has(hostEl) || activeHostCleanups.get(hostEl) === destroy) {
      activeHostCleanups.delete(hostEl)
      contentEl.style.opacity = ''
      if (animateHeight) contentEl.style.height = prevHeight
    }
  }
  activeHostCleanups.set(hostEl, destroy)

  let pairKey = ''
  let lastFrom: ViewMorphSnapshot | null = null
  let lastTo: ViewMorphSnapshot | null = null
  let nodes: CompiledPairNode[] = []

  const styleOf = (role: ViewTokenRole): RoleStyle =>
    roleStyles.get(role) ?? { color: fgColor, fontWeight: '', fontStyle: '' }

  const buildPair = (from: ViewMorphSnapshot, to: ViewMorphSnapshot) => {
    overlay.innerHTML = ''
    nodes = []

    // Adjust `from` coordinates only if captured from a different editor host (e.g. DispEditor -> SyntaxViewPane)
    const sameHost = from.originEl != null && from.originEl === contentEl
    const curOrigin = contentEl.getBoundingClientRect()
    const curDocLeft = curOrigin.left + window.scrollX
    const curDocTop = curOrigin.top + window.scrollY
    const shiftX = sameHost ? 0 : from.originLeft - curDocLeft
    const shiftY = sameHost ? 0 : from.originTop - curDocTop

    const fromByKey = new Map<string, MorphTokenRect>()
    for (const tk of from.tokens) {
      if (tk.key) fromByKey.set(tk.key, tk)
    }
    const matchedFrom = new Set<string>()

    const makeBaseSpan = (role: ViewTokenRole): HTMLSpanElement => {
      const rs = styleOf(role)
      const el = document.createElement('span')
      Object.assign(el.style, {
        position: 'absolute',
        left: '0px',
        top: '0px',
        whiteSpace: 'pre',
        borderRadius: '3px',
        fontWeight: rs.fontWeight,
        fontStyle: rs.fontStyle,
        willChange: 'transform, opacity'
      })
      return el
    }

    // 1. Matched tokens (glide, wrap-portal reflow, or syntax-text morph) + incoming tokens
    let inCount = 0
    for (const tk of to.tokens) {
      const prev = tk.key ? fromByKey.get(tk.key) : undefined
      if (prev && tk.key) {
        matchedFrom.add(tk.key)
        const ax = prev.left + shiftX
        const ay = prev.top + shiftY
        const bx = tk.left
        const by = tk.top
        const dx = bx - ax
        const dy = by - ay
        const dist = Math.hypot(dx, dy)
        const aStyle = styleOf(prev.role)
        const bStyle = styleOf(tk.role)

        if (isWrapReflow(prev, tk)) {
          // Soft line-wrap reflow: flow smoothly across the wrap margin instead of slingshotting diagonally!
          const wrapDir = tk.wrapRow > prev.wrapRow ? 1 : -1
          const rowDeltaPx = (tk.wrapRow - prev.wrapRow) * parsedLh
          const wrapLineShiftY = dy - rowDeltaPx
          const drift = Math.min(20, Math.max(10, tk.width * 0.3)) * wrapDir

          const oldEl = makeBaseSpan(prev.role)
          oldEl.dataset.morphKind = 'wrap-out'
          oldEl.textContent = prev.text
          oldEl.style.color = aStyle.color

          const newEl = makeBaseSpan(tk.role)
          newEl.dataset.morphKind = 'wrap-in'
          newEl.textContent = tk.text
          newEl.style.color = bStyle.color

          overlay.appendChild(oldEl)
          overlay.appendChild(newEl)
          nodes.push({
            kind: 'wrap',
            el: newEl,
            oldEl,
            newEl,
            ax,
            ay,
            bx,
            by,
            arcY: 0,
            wrapDrift: drift,
            wrapLineShiftY,
            dist,
            highlight: false,
            aColor: aStyle.color,
            bColor: bStyle.color
          })
          continue
        }

        // Subtle vertical arc when code tokens swap horizontally on the same line (e.g. `if (b) 1` <-> `1 if b`)
        const arcY = tk.role !== 'cmt' && Math.abs(dy) < 4 && Math.abs(dx) > 18 ? (dx > 0 ? -9 : 9) : 0

        if (prev.text === tk.text) {
          const el = makeBaseSpan(tk.role)
          el.dataset.morphKind = 'same'
          el.textContent = tk.text
          overlay.appendChild(el)
          nodes.push({
            kind: 'same',
            el,
            ax,
            ay,
            bx,
            by,
            arcY,
            wrapDrift: 0,
            wrapLineShiftY: 0,
            dist,
            highlight: dist > 10 && tk.role !== 'cmt',
            aColor: aStyle.color,
            bColor: bStyle.color
          })
        } else {
          // Syntax / text translation morph! One gliding container cross-dissolving old text -> new text
          const wrap = makeBaseSpan(tk.role)
          wrap.dataset.morphKind = 'morph'
          wrap.style.display = 'inline-block'
          const oldEl = document.createElement('span')
          oldEl.textContent = prev.text
          Object.assign(oldEl.style, {
            position: 'absolute',
            left: '0',
            top: '0',
            whiteSpace: 'pre',
            color: aStyle.color,
            fontWeight: aStyle.fontWeight,
            fontStyle: aStyle.fontStyle
          })
          const newEl = document.createElement('span')
          newEl.textContent = tk.text
          Object.assign(newEl.style, {
            position: 'relative',
            display: 'inline',
            whiteSpace: 'pre',
            color: bStyle.color,
            fontWeight: bStyle.fontWeight,
            fontStyle: bStyle.fontStyle
          })
          wrap.appendChild(oldEl)
          wrap.appendChild(newEl)
          overlay.appendChild(wrap)
          nodes.push({
            kind: 'morph',
            el: wrap,
            oldEl,
            newEl,
            ax,
            ay,
            bx,
            by,
            arcY,
            wrapDrift: 0,
            wrapLineShiftY: 0,
            dist,
            highlight: tk.role !== 'cmt',
            aColor: aStyle.color,
            bColor: bStyle.color
          })
        }
      } else if (inCount < 360) {
        inCount++
        const bStyle = styleOf(tk.role)
        const el = makeBaseSpan(tk.role)
        el.dataset.morphKind = 'in'
        if (tk.html) {
          el.className = 'math-katex-line'
          el.style.whiteSpace = 'nowrap'
          el.innerHTML = tk.html
        } else {
          el.textContent = tk.text
        }
        el.style.color = bStyle.color
        overlay.appendChild(el)
        nodes.push({
          kind: 'in',
          el,
          ax: tk.left,
          ay: tk.top + 5,
          bx: tk.left,
          by: tk.top,
          arcY: 0,
          wrapDrift: 0,
          wrapLineShiftY: 0,
          dist: 0,
          highlight: false,
          aColor: bStyle.color,
          bColor: bStyle.color
        })
      }
    }

    // 2. Unmatched outgoing punctuation/keywords
    let outCount = 0
    for (const tk of from.tokens) {
      if (tk.key && matchedFrom.has(tk.key)) continue
      if (outCount >= 320) break
      outCount++
      const aStyle = styleOf(tk.role)
      const el = makeBaseSpan(tk.role)
      el.dataset.morphKind = 'out'
      if (tk.html) {
        el.className = 'math-katex-line'
        el.style.whiteSpace = 'nowrap'
        el.innerHTML = tk.html
      } else {
        el.textContent = tk.text
      }
      el.style.color = aStyle.color
      overlay.appendChild(el)
      nodes.push({
        kind: 'out',
        el,
        ax: tk.left + shiftX,
        ay: tk.top + shiftY,
        bx: tk.left + shiftX,
        by: tk.top + shiftY - 4,
        arcY: 0,
        wrapDrift: 0,
        wrapLineShiftY: 0,
        dist: 0,
        highlight: false,
        aColor: aStyle.color,
        bColor: aStyle.color
      })
    }
  }

  return {
    renderPair(from, to, rawT, over = 0) {
      let t = clamp01(rawT)
      // When a scrub lands exactly on an endpoint (`from === to`) we already built, reuse the
      // compiled pair at `t = 0` or `t = 1` instead of rebuilding the whole overlay right before destroy.
      if (from === to && lastFrom && lastTo && (from === lastTo || from === lastFrom)) {
        t = from === lastTo ? 1 : 0
        from = lastFrom
        to = lastTo
      } else {
        const key = `${from.lang}->${to.lang}:${from.tokens.length}:${to.tokens.length}`
        if (key !== pairKey || from !== lastFrom || to !== lastTo) {
          pairKey = key
          lastFrom = from
          lastTo = to
          buildPair(from, to)
        }
      }
      if (animateHeight) {
        contentEl.style.height = `${lerp(from.contentHeight, to.contentHeight, t)}px`
      }
      const pulse = Math.sin(Math.PI * t)
      overlay.style.transform = over ? `scale(${1 + over * 0.04})` : ''

      for (const n of nodes) {
        if (n.kind === 'same') {
          const x = lerp(n.ax, n.bx, t)
          const y = lerp(n.ay, n.by, t) + n.arcY * pulse
          n.el.style.transform = `translate3d(${x}px, ${y}px, 0)`
          n.el.style.color = t < 0.5 ? n.aColor : n.bColor
          n.el.style.backgroundColor =
            n.highlight && pulse > 0.05
              ? `color-mix(in oklab, ${accentColor} ${Math.round(pulse * 18)}%, transparent)`
              : ''
        } else if (n.kind === 'wrap') {
          const outP = smoothstep(t / 0.58)
          const inP = smoothstep((t - 0.34) / 0.62)
          if (n.oldEl) {
            const ox = n.ax + n.wrapDrift * outP
            const oy = n.ay + n.wrapLineShiftY * t
            n.oldEl.style.opacity = String(1 - outP)
            n.oldEl.style.transform = `translate3d(${ox}px, ${oy}px, 0)`
          }
          if (n.newEl) {
            const ix = n.bx - n.wrapDrift * (1 - inP)
            const iy = n.by - n.wrapLineShiftY * (1 - t)
            n.newEl.style.opacity = String(inP)
            n.newEl.style.transform = `translate3d(${ix}px, ${iy}px, 0)`
          }
        } else if (n.kind === 'morph') {
          const x = lerp(n.ax, n.bx, t)
          const y = lerp(n.ay, n.by, t) + n.arcY * pulse
          n.el.style.transform = `translate3d(${x}px, ${y}px, 0)`
          const outOp = 1 - smoothstep(t * 1.35)
          const inOp = smoothstep((t - 0.2) * 1.35)
          if (n.oldEl) {
            n.oldEl.style.opacity = String(outOp)
            n.oldEl.style.filter = t > 0.04 ? `blur(${(t * 1.5).toFixed(2)}px)` : ''
          }
          if (n.newEl) {
            n.newEl.style.opacity = String(inOp)
            n.newEl.style.filter = t < 0.96 ? `blur(${((1 - t) * 1.5).toFixed(2)}px)` : ''
          }
          n.el.style.backgroundColor =
            n.highlight && pulse > 0.05
              ? `color-mix(in oklab, ${accentColor} ${Math.round(pulse * 22)}%, transparent)`
              : ''
        } else if (n.kind === 'out') {
          const op = 1 - smoothstep(t * 1.85)
          const sc = lerp(1, 0.86, clamp01(t * 1.6))
          const y = lerp(n.ay, n.by, clamp01(t * 1.5))
          n.el.style.opacity = String(op)
          n.el.style.transform = `translate3d(${n.ax}px, ${y}px, 0) scale(${sc})`
        } else {
          const op = smoothstep((t - 0.3) * 1.55)
          const sc = lerp(0.92, 1, clamp01((t - 0.25) * 1.4))
          const y = lerp(n.ay, n.by, clamp01((t - 0.25) * 1.4))
          n.el.style.opacity = String(op)
          n.el.style.transform = `translate3d(${n.bx}px, ${y}px, 0) scale(${sc})`
        }
      }
    },
    destroy
  }
}

/// Play a smooth, deliberate (560ms) syntax + text FLIP morph transition inside `hostEl`
/// from `before` to the newly rendered `cmView`. Returns a cancel function for rapid switching.
export function playViewMorph(
  cmView: EditorView,
  hostEl: HTMLElement,
  before: ViewMorphSnapshot,
  afterLang: SyntaxViewId,
  afterSpans?: ProjectedItemSpan[],
  durationMs = 560
): () => void {
  clearHostOverlays(hostEl)
  if (
    typeof window === 'undefined' ||
    before.tokens.length === 0 ||
    window.matchMedia?.('(prefers-reduced-motion: reduce)').matches
  ) {
    cmView.contentDOM.style.opacity = ''
    return () => {}
  }

  let cancelled = false
  let rafId = 0
  let ctrl: ContinuousMorphOverlay | null = null

  const cleanup = () => {
    if (cancelled) return
    cancelled = true
    if (rafId) {
      cancelAnimationFrame(rafId)
      rafId = 0
    }
    const ownCtrl = ctrl
    ctrl = null
    if (activeHostCleanups.get(hostEl) === cleanup) {
      activeHostCleanups.delete(hostEl)
      ownCtrl?.destroy()
      cmView.contentDOM.style.opacity = ''
    } else {
      ownCtrl?.destroy()
    }
  }

  activeHostCleanups.set(hostEl, cleanup)
  cmView.contentDOM.style.opacity = '0'

  rafId = requestAnimationFrame(() => {
    if (cancelled) return
    const after = captureViewMorphSnapshot(cmView, afterLang, afterSpans)
    if (after.tokens.length === 0) {
      cleanup()
      return
    }
    // Temporarily unregister `cleanup` so `createContinuousMorphOverlay` doesn't cancel us,
    // then re-bind `cleanup` as the host owner so cancelling `playViewMorph` tears down both rAF & overlay.
    if (activeHostCleanups.get(hostEl) === cleanup) activeHostCleanups.delete(hostEl)
    ctrl = createContinuousMorphOverlay(cmView, hostEl)
    activeHostCleanups.set(hostEl, cleanup)
    const t0 = performance.now()
    const step = (now: number) => {
      if (cancelled || !ctrl) return
      const k = Math.min(1, (now - t0) / durationMs)
      // Smooth cubic ease-out settle curve
      const eased = 1 - Math.pow(1 - k, 3)
      ctrl.renderPair(before, after, eased)
      if (k < 1) {
        rafId = requestAnimationFrame(step)
      } else {
        cleanup()
      }
    }
    ctrl.renderPair(before, after, 0)
    rafId = requestAnimationFrame(step)
  })

  return cleanup
}

/// Play a smooth FLIP syntax + text morph transition on any plain DOM code container
/// using two pre-measured snapshots (`before` -> `after`).
export function playDomViewMorph(
  contentEl: HTMLElement,
  hostEl: HTMLElement,
  before: ViewMorphSnapshot,
  after: ViewMorphSnapshot,
  durationMs = 460,
  opts?: MorphOverlayOptions
): () => void {
  clearHostOverlays(hostEl)
  if (
    typeof window === 'undefined' ||
    before.tokens.length === 0 ||
    after.tokens.length === 0 ||
    window.matchMedia?.('(prefers-reduced-motion: reduce)').matches
  ) {
    contentEl.style.opacity = ''
    return () => {}
  }

  let cancelled = false
  let rafId = 0
  let ctrl: ContinuousMorphOverlay | null = null

  const cleanup = () => {
    if (cancelled) return
    cancelled = true
    if (rafId) {
      cancelAnimationFrame(rafId)
      rafId = 0
    }
    const ownCtrl = ctrl
    ctrl = null
    if (activeHostCleanups.get(hostEl) === cleanup) {
      activeHostCleanups.delete(hostEl)
      ownCtrl?.destroy()
      contentEl.style.opacity = ''
    } else {
      ownCtrl?.destroy()
    }
  }

  ctrl = createContinuousMorphOverlay(contentEl, hostEl, opts)
  activeHostCleanups.set(hostEl, cleanup)

  const t0 = performance.now()
  const step = (now: number) => {
    if (cancelled || !ctrl) return
    const k = Math.min(1, (now - t0) / durationMs)
    const eased = 1 - Math.pow(1 - k, 3)
    ctrl.renderPair(before, after, eased)
    if (k < 1) {
      rafId = requestAnimationFrame(step)
    } else {
      cleanup()
    }
  }
  ctrl.renderPair(before, after, 0)
  rafId = requestAnimationFrame(step)

  return cleanup
}

/// Extract the semantic token text (identifier/number/string/boolean) at a document position, if any.
export function tokenTextAtPos(doc: Text, pos: number, lang: SyntaxViewId): string | null {
  if (pos < 0 || pos > doc.length) return null
  const ln = doc.lineAt(pos)
  const rel = pos - ln.from
  const toks = tokenizeViewLine(ln.text, lang)
  let off = 0
  for (const tk of toks) {
    const end = off + tk.text.length
    if (rel >= off && rel <= end) {
      const trimmed = tk.text.trim()
      if (trimmed.length > 0 && isSemanticToken(tk.role, trimmed)) {
        return normLinkedToken(trimmed)
      }
      return null
    }
    off = end
  }
  return null
}

/// Build cross-pane linked item + token highlight decorations for either the canonical or view pane.
export function buildLinkedProvenanceDecos(
  doc: Text,
  lang: SyntaxViewId,
  spans: ProjectedItemSpan[] | undefined,
  linked: LinkedProvenance | null,
  side: 'canon' | 'view',
  lineClass = 'wb-linked-line',
  tokClass = 'wb-linked-tok'
): DecorationSet {
  if (!linked || !spans) return Decoration.none
  const sp = spans.find((s) => s.canonId === linked.canonId)
  if (!sp) return Decoration.none

  const startLine = side === 'canon' ? sp.canonStartLine : sp.viewStartLine
  const endLine = side === 'canon' ? sp.canonEndLine : sp.viewEndLine
  const b = new RangeSetBuilder<Decoration>()

  for (let lnNo = Math.max(1, startLine); lnNo <= Math.min(doc.lines, endLine); lnNo++) {
    const ln = doc.line(lnNo)
    b.add(ln.from, ln.from, Decoration.line({ class: lineClass }))
    if (linked.tokenText) {
      const toks = tokenizeViewLine(ln.text, lang)
      let off = ln.from
      for (const tk of toks) {
        const end = off + tk.text.length
        const trimmed = tk.text.trim()
        if (isSemanticToken(tk.role, trimmed) && normLinkedToken(trimmed) === linked.tokenText) {
          const leadWs = tk.text.length - tk.text.trimStart().length
          const tFrom = off + leadWs
          const tTo = tFrom + trimmed.length
          if (tTo > tFrom) b.add(tFrom, tTo, Decoration.mark({ class: tokClass }))
        }
        off = end
      }
    }
  }
  return b.finish()
}
