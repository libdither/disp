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
import type { ProjectedItemSpan } from './bidirectional-lens.ts'

// ---- Continuum order & sticky-detent math ----

/** Views ordered along a density/idiom continuum: ultra-dense -> compact -> Disp -> skins. */
export const SYNTAX_VIEW_ORDER: readonly SyntaxViewId[] = [
  'dense',
  'compact',
  'disp',
  'haskell',
  'rust',
  'python',
  'scheme',
  'elixir'
]

/** How far past either end a drag/wheel scrub can pull before stopping (rubber-band give). */
export const SLIDE_GIVE = 0.35

/**
 * Sticky-detent transfer function from raw finger/wheel position `raw` in `[0, last]`:
 * barely moves near each integer view (so small slips stay put), lets go smoothly past halfway,
 * and gives slightly past either end before springing back.
 */
export function slidePosition(raw: number, last: number): number {
  const r = Math.max(-SLIDE_GIVE, Math.min(last + SLIDE_GIVE, raw))
  if (r < 0 || r > last) return r
  const n = Math.floor(r)
  const x = r - n
  return n + x - (0.85 * Math.sin(2 * Math.PI * x)) / (2 * Math.PI)
}

/** Nearest view index when a scrub is released at `g`. */
export function settleIndex(g: number, last: number): number {
  return Math.max(0, Math.min(last, Math.round(g)))
}

export interface MorphTokenRect {
  key: string | null
  /** True when `key` represents a syntax-translation slot (e.g. `if` <-> `?`, `test` <-> `assert_eq!`). */
  isSyntaxSlot: boolean
  text: string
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
  /** Viewport offset of the reference content box when captured (used for cross-host alignment). */
  originLeft: number
  originTop: number
  contentHeight: number
}

export interface LinkedProvenance {
  canonId: number
  tokenText: string | null
}

function canonKeyForLine(spans: ProjectedItemSpan[] | undefined, lineNo: number): string {
  if (spans) {
    for (const sp of spans) {
      if (lineNo >= sp.viewStartLine && lineNo <= sp.viewEndLine) {
        return `c${sp.canonStartLine}`
      }
    }
  }
  return `c${lineNo}`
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
  return text.replace(/^(?:\/\/\/?|--|#|;)\s*/, '').trim()
}

/**
 * Assign semantic & syntax-translation match keys to every token on a line so BOTH
 * shared identifiers/literals AND equivalent syntax keywords/operators (e.g. `if` <-> `?`,
 * `:=` <-> `def`/`=`, `=>` <-> `->`/`:`, `test` <-> `!`/`assert_eq!`, `open` <-> `from`/`use`/`>raw`)
 * translate smoothly from their old position to their new position while morphing text!
 */
function tagLineTokens(
  lineToks: ViewToken[],
  lang: SyntaxViewId,
  itemKey: string,
  occCount: Map<string, number>
): { tok: ViewToken; key: string | null; isSyntaxSlot: boolean }[] {
  const nonWs = lineToks.filter((t) => t.text.trim().length > 0)
  const firstTxt = nonWs[0]?.text.trim() ?? ''
  const secondTxt = nonWs[1]?.text.trim() ?? ''
  const isImportLine =
    firstTxt === 'open' ||
    firstTxt === 'import' ||
    firstTxt === 'from' ||
    firstTxt === 'use' ||
    firstTxt === '>raw' ||
    (firstTxt === '>' && secondTxt === 'raw') ||
    (lang === 'scheme' && secondTxt === 'open')
  const isTestLine =
    firstTxt === 'test' ||
    firstTxt === 'assert' ||
    firstTxt === 'assert_eq' ||
    (lang === 'dense' && firstTxt === '!') ||
    (lang === 'scheme' && (secondTxt === 'test' || secondTxt === 'check-equal?'))
  const hasFatArrow = nonWs.some((t) => t.text.trim() === '=>')
  const hasCompactQuestion = lang === 'compact' && nonWs.some((t) => t.text.trim() === '?')
  let sawDefOp = false
  let sawTestEq = false
  let sawIf = false
  let sawLambda = false

  const nextKey = (base: string): string => {
    const occ = occCount.get(base) ?? 0
    occCount.set(base, occ + 1)
    return `${base}|${occ}`
  }

  return lineToks.map((tok, idx) => {
    const trimmed = tok.text.trim()
    if (trimmed.length === 0) return { tok, key: null, isSyntaxSlot: false }

    // 1. Semantic tokens (def, var, num, str, type, booleans) — exact identity glide
    if (isSemanticToken(tok.role, trimmed)) {
      const normRole = tok.role === 'def' || tok.role === 'var' || BOOL_LITERALS.has(trimmed) ? 'id' : tok.role
      return {
        tok,
        key: nextKey(`${itemKey}|${normRole}|${normLinkedToken(trimmed)}`),
        isSyntaxSlot: false
      }
    }

    // 2. Comments — match by comment text regardless of `//` / `--` / `#` / `;` sigil
    if (tok.role === 'cmt') {
      const body = stripCommentSigil(trimmed)
      if (body.length > 0) {
        return { tok, key: nextKey(`cmt|${body}`), isSyntaxSlot: false }
      }
      return { tok, key: null, isSyntaxSlot: false }
    }

    // 3. Syntax-translation slots (text + position morph across dialects & skins!)
    if (isImportLine) {
      if (
        trimmed === 'open' ||
        trimmed === 'import' ||
        trimmed === 'from' ||
        trimmed === 'use' ||
        trimmed === '>raw' ||
        (lang === 'dense' && trimmed === '>')
      ) {
        return { tok, key: nextKey(`${itemKey}|syn:open`), isSyntaxSlot: true }
      }
      if (trimmed === 'raw' || trimmed === 'use_raw') {
        return { tok, key: nextKey(`${itemKey}|syn:open_raw`), isSyntaxSlot: true }
      }
    }

    if (isTestLine) {
      if (
        trimmed === 'test' ||
        trimmed === 'assert' ||
        trimmed === 'assert_eq' ||
        trimmed === 'check-equal?' ||
        (lang === 'dense' && trimmed === '!')
      ) {
        return { tok, key: nextKey(`${itemKey}|syn:test`), isSyntaxSlot: true }
      }
      if (!sawTestEq && (trimmed === '=' || trimmed === '==' || (lang === 'rust' && trimmed === ','))) {
        sawTestEq = true
        return { tok, key: nextKey(`${itemKey}|syn:test_eq`), isSyntaxSlot: true }
      }
    }

    // Definition introducer / binding operator
    if (!isImportLine && !isTestLine && !sawDefOp) {
      if (
        trimmed === ':=' ||
        trimmed === ':=>' ||
        (trimmed === '=' && (lang === 'haskell' || lang === 'dense' || lang === 'rust' || lang === 'python' || lang === 'elixir')) ||
        (trimmed === 'fn' && lang === 'rust' && idx < 4) ||
        ((trimmed === 'def' || trimmed === 'defp' || trimmed === 'define') && idx < 4)
      ) {
        sawDefOp = true
        return { tok, key: nextKey(`${itemKey}|syn:def`), isSyntaxSlot: true }
      }
      if (trimmed === '::' || (trimmed === ':' && (lang === 'disp' || lang === 'compact' || lang === 'dense'))) {
        return { tok, key: nextKey(`${itemKey}|syn:type_op`), isSyntaxSlot: true }
      }
    }

    // ADT introducer (`data` <-> `enum` <-> `type`) & pattern-match introducer (`match` <-> `case`)
    if (trimmed === 'data' || trimmed === 'enum') {
      return { tok, key: nextKey(`${itemKey}|syn:data`), isSyntaxSlot: true }
    }
    if (trimmed === 'match' || (trimmed === 'case' && lang === 'haskell')) {
      return { tok, key: nextKey(`${itemKey}|syn:match`), isSyntaxSlot: true }
    }

    // Lambda introducer & arrow separator
    if (
      trimmed === '\\' ||
      trimmed === 'lambda' ||
      (trimmed === 'fn' && lang === 'elixir' && sawDefOp) ||
      (trimmed === '|' && lang === 'rust' && !sawLambda) ||
      (trimmed === '{' && lang === 'disp' && hasFatArrow && !sawLambda)
    ) {
      sawLambda = true
      return { tok, key: nextKey(`${itemKey}|syn:lam_open`), isSyntaxSlot: true }
    }
    if (
      trimmed === '=>' ||
      (trimmed === '->' && sawLambda) ||
      (trimmed === ':' && lang === 'python' && sawLambda) ||
      (trimmed === '|' && lang === 'rust' && sawLambda)
    ) {
      sawLambda = false
      return { tok, key: nextKey(`${itemKey}|syn:lam_sep`), isSyntaxSlot: true }
    }

    // Type arrow `->`
    if (trimmed === '->') {
      return { tok, key: nextKey(`${itemKey}|syn:arrow`), isSyntaxSlot: true }
    }

    // Branch (`if` / `?`, `then` / `?` / `do:`, `else` / `:`)
    if (trimmed === 'if' || (lang === 'dense' && trimmed === '?')) {
      sawIf = true
      return { tok, key: nextKey(`${itemKey}|syn:if`), isSyntaxSlot: true }
    }
    if (sawIf && (trimmed === 'then' || (lang === 'compact' && trimmed === '?') || (lang === 'elixir' && trimmed === 'do'))) {
      return { tok, key: nextKey(`${itemKey}|syn:then`), isSyntaxSlot: true }
    }
    if (trimmed === 'else' || (hasCompactQuestion && trimmed === ':')) {
      return { tok, key: nextKey(`${itemKey}|syn:else`), isSyntaxSlot: true }
    }

    // Shared binary / arithmetic operators
    if (['+', '-', '*', '==', '!=', '<', '<=', '>', '>=', '++'].includes(trimmed)) {
      return { tok, key: nextKey(`${itemKey}|syn:op:${trimmed}`), isSyntaxSlot: true }
    }

    return { tok, key: null, isSyntaxSlot: false }
  })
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

function resolveRoleColors(hostEl: HTMLElement, fallback: string): Map<ViewTokenRole, string> {
  const map = new Map<ViewTokenRole, string>()
  const hostStyle = getComputedStyle(hostEl)
  for (const role of Object.keys(ROLE_CSS_VAR) as ViewTokenRole[]) {
    const probe = hostEl.querySelector(`.svp-tok-${role}, .wb-tok-${role}`)
    if (probe) {
      map.set(role, getComputedStyle(probe).color)
    } else {
      const v = hostStyle.getPropertyValue(ROLE_CSS_VAR[role]).trim()
      map.set(role, v || fallback)
    }
  }
  return map
}

/// Capture exact coordinates of every visible token from a live CodeMirror `EditorView`.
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
      const itemKey = canonKeyForLine(spans, lnNo)
      const escKind = escMap.get(lnNo)
      const rawToks = escKind ? tokenizeEscapeLine(ln.text, escKind) : tokenizeViewLine(ln.text, lang)
      const tagged = tagLineTokens(rawToks, lang, itemKey, occCount)
      let off = ln.from
      for (const { tok: tk, key, isSyntaxSlot } of tagged) {
        const end = off + tk.text.length
        const trimmed = tk.text.trim()
        if (trimmed.length > 0) {
          const leadWs = tk.text.length - tk.text.trimStart().length
          const tokFrom = off + leadWs
          const tokTo = tokFrom + trimmed.length
          const c1 = cmView.coordsAtPos(tokFrom)
          const c2 = cmView.coordsAtPos(tokTo)
          if (c1 && c2) {
            const sameLine = Math.abs(c1.top - c2.top) <= 4 && c2.left >= c1.left
            if (sameLine || tk.role === 'cmt') {
              tokens.push({
                key,
                isSyntaxSlot,
                text: trimmed,
                role: tk.role,
                left: c1.left - contentRect.left,
                top: c1.top - contentRect.top,
                width: sameLine ? Math.max(4, c2.left - c1.left) : Math.max(40, contentRect.width - (c1.left - contentRect.left)),
                height: Math.max(12, c1.bottom - c1.top)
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
    originLeft: contentRect.left,
    originTop: contentRect.top,
    contentHeight: contentRect.height
  }
}

/// Measure any projected view text off-screen in ~0.4ms using the live editor's (or plain DOM element's)
/// exact typography and padding, enabling real-time 60fps continuum scrubbing!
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
  const sampleLine = contentEl.querySelector('.cm-line') as HTMLElement | null
  const lineCs = sampleLine ? getComputedStyle(sampleLine) : cs
  const font = `${cs.fontWeight} ${cs.fontSize} ${cs.fontFamily}`
  const lineHeight = lineCs.lineHeight
  const fgColor = cs.color

  const probe = document.createElement('div')
  Object.assign(probe.style, {
    position: 'fixed',
    left: `${contentRect.left}px`,
    top: `${contentRect.top}px`,
    width: `${Math.max(120, contentRect.width)}px`,
    paddingTop: cs.paddingTop,
    paddingBottom: cs.paddingBottom,
    paddingLeft: cs.paddingLeft,
    paddingRight: cs.paddingRight,
    font,
    lineHeight,
    letterSpacing: cs.letterSpacing,
    tabSize: cs.tabSize,
    whiteSpace: 'pre-wrap',
    wordBreak: 'break-word',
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
    key: string | null
    isSyntaxSlot: boolean
    text: string
    role: ViewTokenRole
  }
  const pending: PendingSpan[] = []

  for (let i = 0; i < rawLines.length; i++) {
    const lnNo = i + 1
    const lineText = rawLines[i]
    const row = document.createElement('div')
    row.style.paddingLeft = lineCs.paddingLeft
    row.style.paddingRight = lineCs.paddingRight
    row.style.minHeight = lineHeight
    const itemKey = canonKeyForLine(spans, lnNo)
    const escKind = escMap.get(lnNo)
    const rawToks = escKind ? tokenizeEscapeLine(lineText, escKind) : tokenizeViewLine(lineText, lang)
    const tagged = tagLineTokens(rawToks, lang, itemKey, occCount)
    if (lineText.length === 0) {
      row.appendChild(document.createTextNode('\u200b'))
    } else {
      for (const { tok: tk, key, isSyntaxSlot } of tagged) {
        const trimmed = tk.text.trim()
        if (trimmed.length === 0) {
          row.appendChild(document.createTextNode(tk.text))
        } else {
          const lead = tk.text.slice(0, tk.text.length - tk.text.trimStart().length)
          const trail = tk.text.slice(tk.text.trimEnd().length)
          if (lead) row.appendChild(document.createTextNode(lead))
          const sp = document.createElement('span')
          sp.textContent = trimmed
          if (tk.role === 'def' || tk.role === 'kw') sp.style.fontWeight = '600'
          row.appendChild(sp)
          pending.push({ el: sp, key, isSyntaxSlot, text: trimmed, role: tk.role })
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
    for (const p of pending) {
      const r = p.el.getBoundingClientRect()
      if (r.width <= 0 || r.height <= 0) continue
      tokens.push({
        key: p.key,
        isSyntaxSlot: p.isSyntaxSlot,
        text: p.text,
        role: p.role,
        left: r.left - pr.left,
        top: r.top - pr.top,
        width: r.width,
        height: r.height
      })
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
    originLeft: contentRect.left,
    originTop: contentRect.top,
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
  kind: 'same' | 'morph' | 'out' | 'in'
  el: HTMLSpanElement
  oldEl?: HTMLSpanElement
  newEl?: HTMLSpanElement
  ax: number
  ay: number
  bx: number
  by: number
  arcY: number
  dist: number
  highlight: boolean
  aColor: string
  bColor: string
}

export interface ContinuousMorphOverlay {
  /** Render the exact interpolated state between `from` and `to` at `t` in `[0, 1]` (plus optional rubber-band `over`). */
  renderPair(from: ViewMorphSnapshot, to: ViewMorphSnapshot, t: number, over?: number): void
  /** Cleanly remove the overlay and restore the underlying CodeMirror editor text. */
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
  hostEl: HTMLElement
): ContinuousMorphOverlay {
  clearHostOverlays(hostEl)
  const contentEl = targetView instanceof HTMLElement ? targetView : targetView.contentDOM
  const contentRect = contentEl.getBoundingClientRect()
  const hostRect = hostEl.getBoundingClientRect()
  const cs = getComputedStyle(contentEl)
  const fgColor = cs.color
  const roleColors = resolveRoleColors(hostEl, fgColor)
  const accentColor = getComputedStyle(hostEl).getPropertyValue('--accent').trim() || '#2b8a52'
  const prevPos = getComputedStyle(hostEl).position
  if (prevPos === 'static') hostEl.style.position = 'relative'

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
    lineHeight: cs.lineHeight,
    transformOrigin: 'top left'
  })

  contentEl.style.opacity = '0'
  hostEl.appendChild(overlay)

  let destroyed = false
  const destroy = () => {
    if (destroyed) return
    destroyed = true
    overlay.remove()
    if (activeHostCleanups.get(hostEl) === destroy) {
      activeHostCleanups.delete(hostEl)
      contentEl.style.opacity = ''
    }
  }
  activeHostCleanups.set(hostEl, destroy)

  let pairKey = ''
  let nodes: CompiledPairNode[] = []

  const colorOf = (role: ViewTokenRole) => roleColors.get(role) ?? fgColor

  const buildPair = (from: ViewMorphSnapshot, to: ViewMorphSnapshot) => {
    overlay.innerHTML = ''
    nodes = []

    // Adjust `from` coordinates if `from` was captured from a different editor host (e.g. DispEditor -> SyntaxViewPane)
    const curOrigin = contentEl.getBoundingClientRect()
    const shiftX = from.originLeft - curOrigin.left
    const shiftY = from.originTop - curOrigin.top

    const fromByKey = new Map<string, MorphTokenRect>()
    for (const tk of from.tokens) {
      if (tk.key) fromByKey.set(tk.key, tk)
    }
    const matchedFrom = new Set<string>()

    const makeBaseSpan = (role: ViewTokenRole, leftPx = 0): HTMLSpanElement => {
      const el = document.createElement('span')
      Object.assign(el.style, {
        position: 'absolute',
        left: '0px',
        top: '0px',
        whiteSpace: role === 'cmt' ? 'pre-wrap' : 'pre',
        maxWidth: role === 'cmt' ? `${Math.max(80, curOrigin.width - leftPx - 8)}px` : '',
        borderRadius: '3px',
        fontWeight: role === 'def' || role === 'kw' ? '600' : '',
        fontStyle: role === 'cmt' ? 'italic' : '',
        willChange: 'transform, opacity'
      })
      return el
    }

    // 1. Matched tokens (identical glide OR syntax-text morph) + incoming tokens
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
        // Subtle vertical arc when tokens swap horizontally on the same line (e.g. `if (b) false` <-> `false if b`)
        const arcY = Math.abs(dy) < 4 && Math.abs(dx) > 18 ? (dx > 0 ? -9 : 9) : 0
        const aColor = colorOf(prev.role)
        const bColor = colorOf(tk.role)

        if (prev.text === tk.text) {
          const el = makeBaseSpan(tk.role, bx)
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
            dist,
            highlight: dist > 10 && tk.role !== 'cmt',
            aColor,
            bColor
          })
        } else {
          // Syntax / text translation morph! One gliding container cross-dissolving old text -> new text
          const wrap = makeBaseSpan(tk.role, bx)
          wrap.dataset.morphKind = 'morph'
          wrap.style.display = 'inline-block'
          const oldEl = document.createElement('span')
          oldEl.textContent = prev.text
          Object.assign(oldEl.style, {
            position: 'absolute',
            left: '0',
            top: '0',
            width: prev.role === 'cmt' ? '100%' : '',
            whiteSpace: prev.role === 'cmt' ? 'pre-wrap' : 'pre',
            color: aColor,
            fontWeight: prev.role === 'def' || prev.role === 'kw' ? '600' : '',
            fontStyle: prev.role === 'cmt' ? 'italic' : ''
          })
          const newEl = document.createElement('span')
          newEl.textContent = tk.text
          Object.assign(newEl.style, {
            position: 'relative',
            display: tk.role === 'cmt' ? 'block' : 'inline',
            whiteSpace: tk.role === 'cmt' ? 'pre-wrap' : 'pre',
            color: bColor,
            fontWeight: tk.role === 'def' || tk.role === 'kw' ? '600' : '',
            fontStyle: tk.role === 'cmt' ? 'italic' : ''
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
            dist,
            highlight: tk.role !== 'cmt',
            aColor,
            bColor
          })
        }
      } else if (inCount < 360) {
        inCount++
        const el = makeBaseSpan(tk.role, tk.left)
        el.dataset.morphKind = 'in'
        el.textContent = tk.text
        el.style.color = colorOf(tk.role)
        overlay.appendChild(el)
        nodes.push({
          kind: 'in',
          el,
          ax: tk.left,
          ay: tk.top + 5,
          bx: tk.left,
          by: tk.top,
          arcY: 0,
          dist: 0,
          highlight: false,
          aColor: colorOf(tk.role),
          bColor: colorOf(tk.role)
        })
      }
    }

    // 2. Unmatched outgoing punctuation/keywords
    let outCount = 0
    for (const tk of from.tokens) {
      if (tk.key && matchedFrom.has(tk.key)) continue
      if (outCount >= 320) break
      outCount++
      const el = makeBaseSpan(tk.role, tk.left + shiftX)
      el.dataset.morphKind = 'out'
      el.textContent = tk.text
      el.style.color = colorOf(tk.role)
      overlay.appendChild(el)
      nodes.push({
        kind: 'out',
        el,
        ax: tk.left + shiftX,
        ay: tk.top + shiftY,
        bx: tk.left + shiftX,
        by: tk.top + shiftY - 4,
        arcY: 0,
        dist: 0,
        highlight: false,
        aColor: colorOf(tk.role),
        bColor: colorOf(tk.role)
      })
    }
  }

  return {
    renderPair(from, to, rawT, over = 0) {
      const key = `${from.lang}->${to.lang}:${from.tokens.length}:${to.tokens.length}`
      if (key !== pairKey) {
        pairKey = key
        buildPair(from, to)
      }
      const t = clamp01(rawT)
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
  durationMs = 460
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

  ctrl = createContinuousMorphOverlay(contentEl, hostEl)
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
