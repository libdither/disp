// Animated FLIP token-morphing transitions between reversible syntax views
// plus cross-pane linked provenance highlighting for `/playground` and `/playground/projection`.

import { RangeSetBuilder, type Text } from '@codemirror/state'
import { Decoration, type DecorationSet, type EditorView } from '@codemirror/view'
import {
  classifyEscapeLines,
  tokenizeEscapeLine,
  tokenizeViewLine,
  type SyntaxViewId,
  type ViewTokenRole
} from './syntax-view.ts'
import type { ProjectedItemSpan } from './bidirectional-lens.ts'

export interface MorphTokenRect {
  key: string | null
  text: string
  role: ViewTokenRole
  /** Viewport coordinates (so morphs work seamlessly across different editor hosts & legend toggles). */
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
}

export interface LinkedProvenance {
  canonId: number
  tokenText: string | null
}

/// Key every projected line by its canonical Disp start line (`c<line>`) so DispEditor (no spans)
/// and SyntaxViewPane (projected spans) share the exact same token match keys!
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

/// Capture viewport coordinates of every visible token before or after a view switch.
export function captureViewMorphSnapshot(
  cmView: EditorView,
  lang: SyntaxViewId,
  spans?: ProjectedItemSpan[]
): ViewMorphSnapshot {
  const contentEl = cmView.contentDOM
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
      const lineToks = escKind ? tokenizeEscapeLine(ln.text, escKind) : tokenizeViewLine(ln.text, lang)
      let off = ln.from
      for (const tk of lineToks) {
        const end = off + tk.text.length
        const trimmed = tk.text.trim()
        if (trimmed.length > 0) {
          const leadWs = tk.text.length - tk.text.trimStart().length
          const tokFrom = off + leadWs
          const tokTo = tokFrom + trimmed.length
          const c1 = cmView.coordsAtPos(tokFrom)
          const c2 = cmView.coordsAtPos(tokTo)
          if (c1 && c2 && Math.abs(c1.top - c2.top) <= 4 && c2.left >= c1.left) {
            let key: string | null = null
            if (isSemanticToken(tk.role, trimmed)) {
              const normRole = tk.role === 'def' || tk.role === 'var' || BOOL_LITERALS.has(trimmed) ? 'id' : tk.role
              const normText = normLinkedToken(trimmed)
              const base = `${itemKey}|${normRole}|${normText}`
              const occ = occCount.get(base) ?? 0
              occCount.set(base, occ + 1)
              key = `${base}|${occ}`
            } else if (tk.role === 'cmt') {
              const body = stripCommentSigil(trimmed)
              if (body.length > 0) {
                const base = `cmt|${body}`
                const occ = occCount.get(base) ?? 0
                occCount.set(base, occ + 1)
                key = `${base}|${occ}`
              }
            }
            tokens.push({
              key,
              text: trimmed,
              role: tk.role,
              left: c1.left,
              top: c1.top,
              width: Math.max(4, c2.left - c1.left),
              height: Math.max(12, c1.bottom - c1.top)
            })
          }
        }
        off = end
      }
    }
  }

  return { lang, tokens, font, lineHeight, fgColor }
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

function tokenRoleColor(hostEl: HTMLElement, role: ViewTokenRole, fallback: string): string {
  const probe = hostEl.querySelector(`.svp-tok-${role}, .wb-tok-${role}`)
  if (probe) return getComputedStyle(probe).color
  const v = getComputedStyle(hostEl).getPropertyValue(ROLE_CSS_VAR[role]).trim()
  return v || fallback
}

/// Play a smooth Web Animations API FLIP morph transition inside `hostEl` from `before`
/// to the newly rendered `cmView`. Returns a cancel function for rapid switching.
export function playViewMorph(
  cmView: EditorView,
  hostEl: HTMLElement,
  before: ViewMorphSnapshot,
  afterLang: SyntaxViewId,
  afterSpans?: ProjectedItemSpan[],
  durationMs = 380
): () => void {
  if (
    typeof window === 'undefined' ||
    before.tokens.length === 0 ||
    window.matchMedia?.('(prefers-reduced-motion: reduce)').matches
  ) {
    return () => {}
  }

  let cancelled = false
  let overlay: HTMLDivElement | null = null
  let timer: ReturnType<typeof setTimeout> | undefined
  let raf1 = 0
  const runningAnims: Animation[] = []

  const cleanup = () => {
    cancelled = true
    if (raf1) cancelAnimationFrame(raf1)
    if (timer) clearTimeout(timer)
    for (const a of runningAnims) {
      try {
        a.cancel()
      } catch {}
    }
    runningAnims.length = 0
    cmView.contentDOM.style.opacity = ''
    if (overlay && overlay.parentNode) overlay.parentNode.removeChild(overlay)
    overlay = null
  }

  // Hide real text while the overlay morphs so there is never double-vision ghosting
  cmView.contentDOM.style.opacity = '0'

  raf1 = requestAnimationFrame(() => {
    if (cancelled) return
    const after = captureViewMorphSnapshot(cmView, afterLang, afterSpans)
    if (after.tokens.length === 0) {
      cleanup()
      return
    }

    const hostRect = hostEl.getBoundingClientRect()
    const beforeByKey = new Map<string, MorphTokenRect>()
    for (const tk of before.tokens) {
      if (tk.key) beforeByKey.set(tk.key, tk)
    }
    const matchedBeforeKeys = new Set<string>()

    const roleColors = new Map<ViewTokenRole, string>()
    const colorOf = (role: ViewTokenRole): string => {
      let c = roleColors.get(role)
      if (!c) {
        c = tokenRoleColor(hostEl, role, after.fgColor)
        roleColors.set(role, c)
      }
      return c
    }
    const accentBg = getComputedStyle(hostEl).getPropertyValue('--accent').trim() || '#2b8a52'

    const prevPos = getComputedStyle(hostEl).position
    if (prevPos === 'static') hostEl.style.position = 'relative'

    overlay = document.createElement('div')
    overlay.className = 'disp-morph-overlay'
    overlay.setAttribute('aria-hidden', 'true')
    Object.assign(overlay.style, {
      position: 'absolute',
      inset: '0',
      overflow: 'visible',
      pointerEvents: 'none',
      zIndex: '25',
      font: after.font,
      lineHeight: after.lineHeight
    })

    const makeGhost = (tk: MorphTokenRect, color: string): HTMLSpanElement => {
      const el = document.createElement('span')
      el.textContent = tk.text
      Object.assign(el.style, {
        position: 'absolute',
        left: `${tk.left - hostRect.left}px`,
        top: `${tk.top - hostRect.top}px`,
        whiteSpace: 'pre',
        color,
        borderRadius: '3px',
        fontWeight: tk.role === 'def' || tk.role === 'kw' ? '600' : '',
        fontStyle: tk.role === 'cmt' ? 'italic' : '',
        willChange: 'transform, opacity'
      })
      return el
    }

    const easing = 'cubic-bezier(0.22, 1, 0.36, 1)'

    // 1. Matched semantic tokens: smooth FLIP glide via Web Animations API
    let incomingCount = 0
    for (const tk of after.tokens) {
      const prev = tk.key ? beforeByKey.get(tk.key) : undefined
      if (prev && tk.key) {
        matchedBeforeKeys.add(tk.key)
        const el = makeGhost(tk, colorOf(tk.role))
        const dx = prev.left - tk.left
        const dy = prev.top - tk.top
        const dist = Math.hypot(dx, dy)
        overlay.appendChild(el)
        if (dist > 1) {
          const highlightFrames =
            dist > 8 && tk.role !== 'cmt'
              ? [
                  { transform: `translate3d(${dx}px, ${dy}px, 0)`, backgroundColor: 'transparent' },
                  {
                    transform: `translate3d(${dx * 0.45}px, ${dy * 0.45}px, 0)`,
                    backgroundColor: `color-mix(in oklab, ${accentBg} 18%, transparent)`,
                    offset: 0.35
                  },
                  { transform: 'translate3d(0, 0, 0)', backgroundColor: 'transparent' }
                ]
              : [
                  { transform: `translate3d(${dx}px, ${dy}px, 0)` },
                  { transform: 'translate3d(0, 0, 0)' }
                ]
          runningAnims.push(el.animate(highlightFrames, { duration: durationMs, easing, fill: 'forwards' }))
        }
      } else if (incomingCount < 90) {
        incomingCount++
        const el = makeGhost(tk, colorOf(tk.role))
        overlay.appendChild(el)
        runningAnims.push(
          el.animate(
            [
              { opacity: 0, transform: 'translate3d(0, 4px, 0) scale(0.95)' },
              { opacity: 1, transform: 'translate3d(0, 0, 0) scale(1)' }
            ],
            {
              duration: Math.round(durationMs * 0.65),
              delay: Math.round(durationMs * 0.25),
              easing: 'ease-out',
              fill: 'both'
            }
          )
        )
      }
    }

    // 2. Outgoing unmatched syntax punctuation/keywords: quick fade out + subtle shrink
    let outgoingCount = 0
    for (const tk of before.tokens) {
      if (tk.key && matchedBeforeKeys.has(tk.key)) continue
      if (outgoingCount >= 64) break
      outgoingCount++
      const el = makeGhost(tk, colorOf(tk.role))
      overlay.appendChild(el)
      runningAnims.push(
        el.animate(
          [
            { opacity: 0.75, transform: 'scale(1)' },
            { opacity: 0, transform: 'scale(0.86)' }
          ],
          {
            duration: Math.round(durationMs * 0.45),
            easing: 'ease-out',
            fill: 'forwards'
          }
        )
      )
    }

    hostEl.appendChild(overlay)
    timer = setTimeout(cleanup, durationMs + 40)
  })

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
