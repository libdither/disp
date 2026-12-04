// Multi-style Canvas 2D screenshot renderer for the Disp playground.
// Powered by the same `computeTypeInlays` analyzer that drives live CodeMirror hints.

import { computeTypeInlays } from '$lib/editor/inlays'

export type ScreenshotStyleId =
  | 'grove-dusk'
  | 'grove-morning'
  | 'midnight-ink'
  | 'warm-paper'
  | 'obsidian'

export type TokenClass =
  | 'plain'
  | 'comment'
  | 'string'
  | 'number'
  | 'kw'
  | 'op'
  | 'path-op'
  | 'punct'
  | 'atom'
  | 'type'
  | 'fn'
  | 'prop'
  | 'var'

interface RadialGlow {
  x: number // 0..1 fraction of stage width
  y: number // 0..1 fraction of stage height
  r: number // fraction of max(w, h)
  color: string
}

export interface ScreenshotStyle {
  id: ScreenshotStyleId
  label: string
  tagline: string
  isDark: boolean
  swatch: [string, string, string] // [stage, card, accent] for UI swatch preview
  stageStops: [string, string, string]
  glows: RadialGlow[]
  dotColor: string | null
  cardBg: string
  cardBorder: string
  cardInnerRing: string
  cardShadow: string
  canopyStops: [string, string, string, string] | null
  headerBg: string
  headerBorder: string
  headerFg: string
  lineNumColor: string
  footerColor: string
  inlay: {
    fg: string
    bg: string
    border: string
  }
  syntax: Record<TokenClass, string>
}

export const SCREENSHOT_STYLES: ScreenshotStyle[] = [
  {
    id: 'grove-dusk',
    label: 'Grove at Dusk',
    tagline: 'Botanical dark glow + canopy bar',
    isDark: true,
    swatch: ['#0b110b', '#141b13', '#6ecf7e'],
    stageStops: ['#0e170f', '#0a100b', '#0f160e'],
    glows: [
      { x: 0.12, y: 0.1, r: 0.62, color: 'rgba(110, 207, 126, 0.24)' },
      { x: 0.9, y: 0.14, r: 0.56, color: 'rgba(69, 179, 165, 0.22)' },
      { x: 0.84, y: 0.92, r: 0.58, color: 'rgba(237, 194, 100, 0.18)' },
      { x: 0.18, y: 0.9, r: 0.52, color: 'rgba(67, 192, 138, 0.15)' }
    ],
    dotColor: 'rgba(195, 228, 198, 0.048)',
    cardBg: '#141b13',
    cardBorder: 'rgba(163, 201, 170, 0.22)',
    cardInnerRing: 'rgba(110, 207, 126, 0.07)',
    cardShadow: 'rgba(0, 0, 0, 0.68)',
    canopyStops: ['#6ecf7e', '#43c08a', '#45b3a5', '#edc264'],
    headerBg: 'rgba(163, 201, 170, 0.04)',
    headerBorder: 'rgba(163, 201, 170, 0.12)',
    headerFg: '#8ca38f',
    lineNumColor: 'rgba(146, 165, 150, 0.42)',
    footerColor: 'rgba(163, 183, 166, 0.44)',
    inlay: {
      fg: '#82a69c',
      bg: 'rgba(110, 207, 126, 0.085)',
      border: 'rgba(163, 201, 170, 0.18)'
    },
    syntax: {
      plain: '#d6e2d4',
      comment: '#7b9076',
      string: '#7fd39a',
      number: '#5fc8d8',
      kw: '#b79df0',
      op: '#92a596',
      'path-op': '#6ecf7e',
      punct: '#768a7b',
      atom: '#f0a0c4',
      type: '#4fd0c0',
      fn: '#e8c06a',
      prop: '#e8c06a',
      var: '#d6e2d4'
    }
  },
  {
    id: 'grove-morning',
    label: 'Grove at Midmorning',
    tagline: 'Sage paper + leaf greens',
    isDark: false,
    swatch: ['#edf3e5', '#fbfcf8', '#2f9e6e'],
    stageStops: ['#eef4e6', '#e7efe0', '#f1f5ea'],
    glows: [
      { x: 0.14, y: 0.12, r: 0.6, color: 'rgba(88, 179, 104, 0.22)' },
      { x: 0.88, y: 0.15, r: 0.54, color: 'rgba(46, 143, 131, 0.16)' },
      { x: 0.82, y: 0.9, r: 0.56, color: 'rgba(226, 176, 74, 0.2)' },
      { x: 0.16, y: 0.88, r: 0.5, color: 'rgba(232, 167, 182, 0.16)' }
    ],
    dotColor: 'rgba(47, 94, 63, 0.06)',
    cardBg: '#fbfcf8',
    cardBorder: 'rgba(74, 104, 82, 0.22)',
    cardInnerRing: 'rgba(255, 255, 255, 0.7)',
    cardShadow: 'rgba(37, 56, 41, 0.16)',
    canopyStops: ['#58b368', '#2f9e6e', '#2e8f83', '#e2b04a'],
    headerBg: 'rgba(47, 94, 63, 0.035)',
    headerBorder: 'rgba(74, 104, 82, 0.13)',
    headerFg: '#55695b',
    lineNumColor: 'rgba(127, 146, 127, 0.55)',
    footerColor: 'rgba(85, 105, 91, 0.52)',
    inlay: {
      fg: '#2a6f67',
      bg: 'rgba(47, 158, 110, 0.085)',
      border: 'rgba(47, 158, 110, 0.24)'
    },
    syntax: {
      plain: '#2e4034',
      comment: '#7c8b74',
      string: '#2b8a52',
      number: '#1d7f8a',
      kw: '#7c5cbf',
      op: '#66766b',
      'path-op': '#2f9e6e',
      punct: '#85937f',
      atom: '#bf5a92',
      type: '#0f766e',
      fn: '#a8770f',
      prop: '#a8770f',
      var: '#2e4034'
    }
  },
  {
    id: 'midnight-ink',
    label: 'Midnight Ink',
    tagline: 'Deep indigo + cyan-violet aura',
    isDark: true,
    swatch: ['#090d1a', '#111728', '#5cc8ff'],
    stageStops: ['#0b1021', '#080c18', '#0e1226'],
    glows: [
      { x: 0.14, y: 0.12, r: 0.62, color: 'rgba(92, 200, 255, 0.22)' },
      { x: 0.88, y: 0.16, r: 0.58, color: 'rgba(167, 139, 250, 0.24)' },
      { x: 0.8, y: 0.9, r: 0.55, color: 'rgba(244, 114, 182, 0.15)' },
      { x: 0.18, y: 0.88, r: 0.5, color: 'rgba(56, 189, 248, 0.14)' }
    ],
    dotColor: 'rgba(186, 210, 255, 0.045)',
    cardBg: '#101626',
    cardBorder: 'rgba(148, 179, 232, 0.22)',
    cardInnerRing: 'rgba(92, 200, 255, 0.06)',
    cardShadow: 'rgba(2, 6, 20, 0.72)',
    canopyStops: ['#38bdf8', '#6366f1', '#a78bfa', '#f472b6'],
    headerBg: 'rgba(148, 179, 232, 0.04)',
    headerBorder: 'rgba(148, 179, 232, 0.13)',
    headerFg: '#8fa3c7',
    lineNumColor: 'rgba(130, 152, 192, 0.42)',
    footerColor: 'rgba(148, 170, 210, 0.45)',
    inlay: {
      fg: '#89b6d6',
      bg: 'rgba(56, 189, 248, 0.09)',
      border: 'rgba(125, 211, 252, 0.2)'
    },
    syntax: {
      plain: '#dce6f7',
      comment: '#6c7fa3',
      string: '#6ee7b7',
      number: '#7dd3fc',
      kw: '#c4b5fd',
      op: '#8fa3c7',
      'path-op': '#38bdf8',
      punct: '#6d80a6',
      atom: '#f9a8d4',
      type: '#5eead4',
      fn: '#fcd34d',
      prop: '#fcd34d',
      var: '#dce6f7'
    }
  },
  {
    id: 'warm-paper',
    label: 'Warm Paper',
    tagline: 'Editorial parchment + ink',
    isDark: false,
    swatch: ['#efe9dc', '#fdfaf3', '#b45309'],
    stageStops: ['#f2ece0', '#ebe3d3', '#f4eee2'],
    glows: [
      { x: 0.16, y: 0.14, r: 0.56, color: 'rgba(217, 119, 6, 0.13)' },
      { x: 0.86, y: 0.86, r: 0.58, color: 'rgba(180, 83, 9, 0.12)' }
    ],
    dotColor: null,
    cardBg: '#fdfaf3',
    cardBorder: 'rgba(120, 96, 68, 0.22)',
    cardInnerRing: 'rgba(255, 255, 255, 0.75)',
    cardShadow: 'rgba(66, 48, 28, 0.14)',
    canopyStops: ['#b45309', '#d97706', '#0f766e', '#6d28d9'],
    headerBg: 'rgba(120, 96, 68, 0.04)',
    headerBorder: 'rgba(120, 96, 68, 0.13)',
    headerFg: '#746350',
    lineNumColor: 'rgba(140, 122, 102, 0.55)',
    footerColor: 'rgba(116, 99, 80, 0.52)',
    inlay: {
      fg: '#6b5c49',
      bg: 'rgba(180, 83, 9, 0.07)',
      border: 'rgba(146, 112, 74, 0.22)'
    },
    syntax: {
      plain: '#29231d',
      comment: '#8b7d6b',
      string: '#2a7b4f',
      number: '#0e7490',
      kw: '#6d28d9',
      op: '#786958',
      'path-op': '#b45309',
      punct: '#8c7e6d',
      atom: '#be185d',
      type: '#0f766e',
      fn: '#9a520c',
      prop: '#9a520c',
      var: '#29231d'
    }
  },
  {
    id: 'obsidian',
    label: 'Obsidian Minimal',
    tagline: 'Flat studio dark, zero noise',
    isDark: true,
    swatch: ['#111214', '#17191c', '#a3b8a8'],
    stageStops: ['#111214', '#111214', '#111214'],
    glows: [],
    dotColor: null,
    cardBg: '#17191c',
    cardBorder: 'rgba(255, 255, 255, 0.11)',
    cardInnerRing: 'rgba(255, 255, 255, 0.03)',
    cardShadow: 'rgba(0, 0, 0, 0.55)',
    canopyStops: null,
    headerBg: 'rgba(255, 255, 255, 0.025)',
    headerBorder: 'rgba(255, 255, 255, 0.08)',
    headerFg: '#8d949e',
    lineNumColor: 'rgba(141, 148, 158, 0.38)',
    footerColor: 'rgba(141, 148, 158, 0.42)',
    inlay: {
      fg: '#8ea3ad',
      bg: 'rgba(255, 255, 255, 0.05)',
      border: 'rgba(255, 255, 255, 0.12)'
    },
    syntax: {
      plain: '#e2e5ea',
      comment: '#757d88',
      string: '#86d99c',
      number: '#73c6d9',
      kw: '#c0a6f2',
      op: '#959da8',
      'path-op': '#6ecf7e',
      punct: '#78808a',
      atom: '#f0a0c4',
      type: '#64d2c4',
      fn: '#eac475',
      prop: '#eac475',
      var: '#e2e5ea'
    }
  }
]

export function styleById(id: ScreenshotStyleId): ScreenshotStyle {
  return SCREENSHOT_STYLES.find((s) => s.id === id) ?? SCREENSHOT_STYLES[0]
}

// ──────────────────────────── syntax tokenizer ────────────────────────────

const KEYWORDS = new Set(['use', 'open', 'data', 'match', 'if', 'then', 'else', 'raw', 'given', 'export', 'impl'])
const DECORATORS = new Set(['let', 'test', 'guard', 'freeze', 'sig', 'base', 'rec', 'record'])
const CONSTANTS = new Set(['true', 'false', 't', '_'])

export type RenderSegment =
  | { kind: 'code'; cls: TokenClass; text: string }
  | { kind: 'inlay'; text: string }

function tokenizeDispLine(line: string, inlaysAt?: Map<number, string>): RenderSegment[] {
  const out: RenderSegment[] = []
  const pending = inlaysAt ? new Map(inlaysAt) : null
  const n = line.length
  let i = 0
  let exprStart = true
  let afterDot = false

  const pushCode = (cls: TokenClass, text: string) => {
    // Expand tabs to 2 spaces for consistent canvas alignment
    const clean = text.includes('\t') ? text.replace(/\t/g, '  ') : text
    out.push({ kind: 'code', cls, text: clean })
  }

  const flushInlay = () => {
    if (!pending) return
    const h = pending.get(i)
    if (h != null) {
      out.push({ kind: 'inlay', text: h })
      pending.delete(i)
    }
  }

  flushInlay()

  while (i < n) {
    const rest = line.slice(i)

    const ws = /^[ \t]+/.exec(rest)
    if (ws) {
      pushCode('plain', ws[0])
      i += ws[0].length
      flushInlay()
      continue
    }

    if (rest.startsWith('//')) {
      pushCode('comment', rest)
      i = n
      break
    }

    const str = /^"(?:[^"\\]|\\.)*"/.exec(rest)
    if (str) {
      pushCode('string', str[0])
      i += str[0].length
      exprStart = false
      afterDot = false
      flushInlay()
      continue
    }

    const num = /^[0-9]+/.exec(rest)
    if (num) {
      pushCode('number', num[0])
      i += num[0].length
      exprStart = false
      afterDot = false
      flushInlay()
      continue
    }

    const mop = /^(:=>|<->|:=|=>|->|→|==|!=|<=|>=|&&|\|\|)/.exec(rest)
    if (mop) {
      const tok = mop[0]
      pushCode(tok === '<->' ? 'path-op' : 'op', tok)
      i += tok.length
      exprStart = true
      afterDot = false
      flushInlay()
      continue
    }

    if ('=:|*+-/'.includes(rest[0])) {
      pushCode('op', rest[0])
      i += 1
      exprStart = true
      afterDot = false
      flushInlay()
      continue
    }

    if (rest[0] === '.') {
      pushCode('op', '.')
      i += 1
      exprStart = false
      afterDot = true
      flushInlay()
      continue
    }

    if ('({[,;<'.includes(rest[0])) {
      pushCode('punct', rest[0])
      i += 1
      exprStart = true
      afterDot = false
      flushInlay()
      continue
    }

    if (')}]>'.includes(rest[0])) {
      pushCode('punct', rest[0])
      i += 1
      exprStart = false
      afterDot = false
      flushInlay()
      continue
    }

    const idm = /^[A-Za-z_][A-Za-z0-9_']*/.exec(rest)
    if (idm) {
      const w = idm[0]
      const after = line.slice(i + w.length)
      i += w.length

      if (afterDot) {
        afterDot = false
        exprStart = false
        if (w[0] >= 'A' && w[0] <= 'Z') pushCode('type', w)
        else if (after.startsWith('(')) pushCode('fn', w)
        else pushCode('prop', w)
        flushInlay()
        continue
      }

      if (KEYWORDS.has(w)) {
        pushCode('kw', w)
        exprStart = true
        flushInlay()
        continue
      }

      if (DECORATORS.has(w) && exprStart) {
        pushCode('kw', w)
        exprStart = true
        flushInlay()
        continue
      }

      if (CONSTANTS.has(w)) {
        pushCode('atom', w)
        exprStart = false
        flushInlay()
        continue
      }

      if (w[0] >= 'A' && w[0] <= 'Z') {
        pushCode('type', w)
        exprStart = false
        flushInlay()
        continue
      }

      const isDecl = exprStart && /^[ \t]*(:=|:(?!=))/.test(after)
      const isCall = after.startsWith('(')
      pushCode(isDecl || isCall ? 'fn' : 'var', w)
      exprStart = false
      flushInlay()
      continue
    }

    pushCode('plain', rest[0])
    i += 1
    exprStart = false
    afterDot = false
    flushInlay()
  }

  return out
}

// ──────────────────────────── Canvas 2D renderer ──────────────────────────

export interface ScreenshotOptions {
  styleId: ScreenshotStyleId
  showInlays: boolean
  showLineNumbers: boolean
  showHeader: boolean
  showFooter: boolean
  scale: 2 | 3
  title?: string
}

const MONO_STACK = "'JetBrains Mono Variable', 'JetBrains Mono', 'Fira Code', ui-monospace, monospace"
const UI_STACK = "'Inter Variable', 'Inter', system-ui, -apple-system, sans-serif"

function roundRectPath(ctx: CanvasRenderingContext2D, x: number, y: number, w: number, h: number, r: number) {
  const rad = Math.min(r, w / 2, h / 2)
  ctx.beginPath()
  ctx.moveTo(x + rad, y)
  ctx.arcTo(x + w, y, x + w, y + h, rad)
  ctx.arcTo(x + w, y + h, x, y + h, rad)
  ctx.arcTo(x, y + h, x, y, rad)
  ctx.arcTo(x, y, x + w, y, rad)
  ctx.closePath()
}

function tokenFont(cls: TokenClass, fontSize: number): string {
  if (cls === 'comment' || cls === 'prop') return `italic 400 ${fontSize}px ${MONO_STACK}`
  if (cls === 'path-op') return `600 ${fontSize}px ${MONO_STACK}`
  if (cls === 'atom') return `500 ${fontSize}px ${MONO_STACK}`
  return `400 ${fontSize}px ${MONO_STACK}`
}

export async function renderScreenshotCanvas(
  rawCode: string,
  opts: ScreenshotOptions
): Promise<{ canvas: HTMLCanvasElement; width: number; height: number; inlayCount: number }> {
  if (typeof document !== 'undefined' && document.fonts?.ready) {
    try {
      await document.fonts.ready
    } catch {}
  }

  const style = styleById(opts.styleId)
  // Trim trailing empty lines so exports stay tight while keeping original line offsets intact
  const trimmed = rawCode.replace(/\r\n/g, '\n').replace(/[ \t\n]+$/, '')
  const source = trimmed.length > 0 ? trimmed : '// empty buffer'
  const lines = source.split('\n')

  // Compute inlays from the shared analyzer
  const inlaysByLine = new Map<number, Map<number, string>>()
  let inlayCount = 0
  if (opts.showInlays) {
    const inlays = computeTypeInlays(source) ?? []
    inlayCount = inlays.length
    for (const h of inlays) {
      const lineIdx = h.line - 1
      const colIdx = h.col - 1
      let map = inlaysByLine.get(lineIdx)
      if (!map) {
        map = new Map()
        inlaysByLine.set(lineIdx, map)
      }
      map.set(colIdx, h.text)
    }
  }

  const tokenizedLines = lines.map((line, idx) => tokenizeDispLine(line, inlaysByLine.get(idx)))

  // Layout metrics (CSS pixels, multiplied by `opts.scale` on the canvas backing store)
  const fontSize = 15.8
  const lineHeight = Math.round(fontSize * 1.52)
  const inlayFontSize = Math.round(fontSize * 0.81 * 10) / 10
  const inlayPadX = 5
  const inlayMarginLeft = 5
  const inlayMarginRight = 3
  const inlayHeight = Math.round(inlayFontSize * 1.48)

  const stagePadX = 40
  const stagePadY = 36
  const cardPadX = 32
  const cardPadTop = opts.showHeader ? 20 : 26
  const cardPadBottom = opts.showFooter ? 22 : 28
  const canopyH = style.canopyStops ? 3 : 0
  const headerH = opts.showHeader ? 36 : 0
  const footerH = opts.showFooter ? 22 : 0
  const cardRadius = 16

  // Measure lines with an offscreen scratch context
  const canvas = document.createElement('canvas')
  const ctx = canvas.getContext('2d')!

  const gutterDigits = String(lines.length).length
  ctx.font = `400 ${fontSize}px ${MONO_STACK}`
  const digitW = ctx.measureText('0').width
  const gutterW = opts.showLineNumbers ? Math.ceil(gutterDigits * digitW) + 22 : 0

  let maxLineW = 420
  for (const segs of tokenizedLines) {
    let w = 0
    for (const seg of segs) {
      if (seg.kind === 'code') {
        ctx.font = tokenFont(seg.cls, fontSize)
        w += ctx.measureText(seg.text).width
      } else {
        ctx.font = `400 ${inlayFontSize}px ${MONO_STACK}`
        w += inlayMarginLeft + inlayPadX * 2 + ctx.measureText(seg.text).width + inlayMarginRight
      }
    }
    if (w > maxLineW) maxLineW = w
  }

  const cardW = Math.max(540, Math.ceil(cardPadX * 2 + gutterW + maxLineW + 8))
  const codeBlockH = lines.length * lineHeight
  const cardH = canopyH + headerH + cardPadTop + codeBlockH + cardPadBottom + footerH
  const width = cardW + stagePadX * 2
  const height = cardH + stagePadY * 2

  const dpr = opts.scale
  canvas.width = Math.round(width * dpr)
  canvas.height = Math.round(height * dpr)
  canvas.style.width = `${width}px`
  canvas.style.height = `${height}px`

  ctx.save()
  ctx.scale(dpr, dpr)

  // 1. Stage base gradient
  const bgGrad = ctx.createLinearGradient(0, 0, width * 0.45, height)
  bgGrad.addColorStop(0, style.stageStops[0])
  bgGrad.addColorStop(0.52, style.stageStops[1])
  bgGrad.addColorStop(1, style.stageStops[2])
  ctx.fillStyle = bgGrad
  ctx.fillRect(0, 0, width, height)

  // 2. Ambient radial glows
  const maxDim = Math.max(width, height)
  for (const g of style.glows) {
    const gx = g.x * width
    const gy = g.y * height
    const gr = g.r * maxDim
    const rg = ctx.createRadialGradient(gx, gy, 0, gx, gy, gr)
    rg.addColorStop(0, g.color)
    rg.addColorStop(1, 'rgba(0, 0, 0, 0)')
    ctx.fillStyle = rg
    ctx.fillRect(0, 0, width, height)
  }

  // 3. Subtle botanical dot grid
  if (style.dotColor) {
    ctx.fillStyle = style.dotColor
    const step = 22
    for (let y = 11; y < height; y += step) {
      for (let x = 11; x < width; x += step) {
        ctx.beginPath()
        ctx.arc(x, y, 0.9, 0, Math.PI * 2)
        ctx.fill()
      }
    }
  }

  // 4. Card drop shadow + surface
  const cardX = stagePadX
  const cardY = stagePadY
  ctx.save()
  ctx.shadowColor = style.cardShadow
  ctx.shadowBlur = style.isDark ? 48 : 34
  ctx.shadowOffsetX = 0
  ctx.shadowOffsetY = style.isDark ? 20 : 14
  roundRectPath(ctx, cardX, cardY, cardW, cardH, cardRadius)
  ctx.fillStyle = style.cardBg
  ctx.fill()
  ctx.restore()

  // Clip interior of card for canopy bar & header
  ctx.save()
  roundRectPath(ctx, cardX, cardY, cardW, cardH, cardRadius)
  ctx.clip()

  // 5. Canopy top accent bar
  if (style.canopyStops) {
    const cg = ctx.createLinearGradient(cardX, cardY, cardX + cardW, cardY)
    cg.addColorStop(0, style.canopyStops[0])
    cg.addColorStop(0.38, style.canopyStops[1])
    cg.addColorStop(0.7, style.canopyStops[2])
    cg.addColorStop(1, style.canopyStops[3])
    ctx.fillStyle = cg
    ctx.fillRect(cardX, cardY, cardW, canopyH)
  }

  // 6. Optional header bar (window dots + filename)
  if (opts.showHeader) {
    const hy = cardY + canopyH
    ctx.fillStyle = style.headerBg
    ctx.fillRect(cardX, hy, cardW, headerH)
    ctx.strokeStyle = style.headerBorder
    ctx.lineWidth = 1
    ctx.beginPath()
    ctx.moveTo(cardX, hy + headerH - 0.5)
    ctx.lineTo(cardX + cardW, hy + headerH - 0.5)
    ctx.stroke()

    // Subtle monochrome/botanical dots
    const dotY = hy + headerH / 2
    const dotColors = style.canopyStops
      ? [style.canopyStops[0], style.canopyStops[2], style.canopyStops[3]]
      : [style.headerFg, style.headerFg, style.headerFg]
    for (let d = 0; d < 3; d++) {
      ctx.save()
      ctx.globalAlpha = style.canopyStops ? 0.58 : 0.32
      ctx.fillStyle = dotColors[d]
      ctx.beginPath()
      ctx.arc(cardX + 20 + d * 15, dotY, 4.2, 0, Math.PI * 2)
      ctx.fill()
      ctx.restore()
    }

    const label = opts.title || 'playground.disp'
    ctx.font = `500 12px ${MONO_STACK}`
    ctx.fillStyle = style.headerFg
    ctx.textBaseline = 'middle'
    ctx.textAlign = 'center'
    ctx.fillText(label, cardX + cardW / 2, dotY + 0.5)
    ctx.textAlign = 'left'
  }

  // 7. Code lines + inlay pills
  const codeStartX = cardX + cardPadX + gutterW
  const codeStartY = cardY + canopyH + headerH + cardPadTop

  ctx.textBaseline = 'middle'
  ctx.textAlign = 'left'

  for (let row = 0; row < tokenizedLines.length; row++) {
    const centerY = codeStartY + row * lineHeight + lineHeight / 2

    if (opts.showLineNumbers) {
      ctx.font = `400 ${fontSize * 0.86}px ${MONO_STACK}`
      ctx.fillStyle = style.lineNumColor
      ctx.textAlign = 'right'
      ctx.fillText(String(row + 1), codeStartX - 18, centerY)
      ctx.textAlign = 'left'
    }

    let x = codeStartX
    for (const seg of tokenizedLines[row]) {
      if (seg.kind === 'code') {
        ctx.font = tokenFont(seg.cls, fontSize)
        ctx.fillStyle = style.syntax[seg.cls]
        ctx.fillText(seg.text, x, centerY)
        x += ctx.measureText(seg.text).width
      } else {
        ctx.font = `400 ${inlayFontSize}px ${MONO_STACK}`
        const tw = ctx.measureText(seg.text).width
        const pillX = x + inlayMarginLeft
        const pillW = tw + inlayPadX * 2
        const pillY = centerY - inlayHeight / 2

        roundRectPath(ctx, pillX, pillY, pillW, inlayHeight, 5)
        ctx.fillStyle = style.inlay.bg
        ctx.fill()
        ctx.strokeStyle = style.inlay.border
        ctx.lineWidth = 1
        ctx.stroke()

        ctx.fillStyle = style.inlay.fg
        ctx.fillText(seg.text, pillX + inlayPadX, centerY + 0.5)

        x = pillX + pillW + inlayMarginRight
      }
    }
  }

  // 8. Optional subtle footer watermark
  if (opts.showFooter) {
    const fy = cardY + cardH - 16
    ctx.font = `500 11px ${UI_STACK}`
    ctx.fillStyle = style.footerColor
    ctx.textBaseline = 'middle'
    ctx.textAlign = 'right'
    ctx.fillText('disp-lang.net', cardX + cardW - 22, fy)
    ctx.textAlign = 'left'
  }

  ctx.restore() // end card clip

  // 9. Crisp card outer border + faint inner ring
  roundRectPath(ctx, cardX + 0.5, cardY + 0.5, cardW - 1, cardH - 1, cardRadius)
  ctx.strokeStyle = style.cardBorder
  ctx.lineWidth = 1
  ctx.stroke()

  roundRectPath(ctx, cardX + 1.5, cardY + 1.5, cardW - 3, cardH - 3, cardRadius - 1)
  ctx.strokeStyle = style.cardInnerRing
  ctx.lineWidth = 1
  ctx.stroke()

  ctx.restore()

  return { canvas, width, height, inlayCount }
}

export function canvasToPngBlob(canvas: HTMLCanvasElement): Promise<Blob> {
  return new Promise((resolve, reject) => {
    canvas.toBlob((blob) => {
      if (blob) resolve(blob)
      else reject(new Error('Failed to encode PNG'))
    }, 'image/png')
  })
}
