import { asNat, BitsN, treeToGraph, formatTree, treeSize } from '../core/tree.js'
import { arity, checkLinearity, hashGraph } from '../core/graph.js'
import { decodeRam } from '../presets/hardware.js'

export const $ = (id) => document.getElementById(id)
export const esc = (value) =>
  String(value).replace(
    /[&<>"']/g,
    (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[c],
  )
export const short = (s, n = 12) => (String(s).length > n ? String(s).slice(0, n - 1) + '…' : String(s))
export const colors = {
  Leaf: 'green',
  Unleaf: 'green',
  Pair: 'blue',
  Unpair: 'blue',
  Switch: 'violet',
  Loop: 'orange',
  Box: 'teal',
  Forget: 'red',
}
const paths = {
  Leaf: 'M12 5a7 7 0 1 0 .1 0M12 9v6M9 12h6',
  Unleaf: 'M12 5a7 7 0 1 0 .1 0M9 12h6',
  Pair: 'M3 5h4l6 7h8M3 19h4l6-7',
  Unpair: 'M21 5h-4l-6 7H3M21 19h-4l-6-7',
  Switch: 'm12 2 10 10-10 10L2 12zM8 12h3l4-4m-4 4 4 4',
  Loop: 'M19 8a8 8 0 1 0 0 8M19 3v6h-6',
  Box: 'm12 2 9 5v10l-9 5-9-5V7zM3 7l9 5 9-5m-9 5v10',
  Forget: 'M4 6h16M6 6l1 15h10l1-15M9 3h6m-5 7v7m4-7v7',
  Signal: 'M2 12h5l3-8 4 16 3-8h5',
  Heat: 'M12 22c-9 0-10-9-5-14 0 3 2 4 2 4 4-4 3-10 3-10 12 11 8 20 0 20Z',
  Hardware: 'M6 6h12v12H6zM9 2v4m6-4v4M9 18v4m6-4v4M2 9h4m-4 6h4M18 9h4m-4 6h4',
  Reflection: 'M10 4 2 12l8 8m4-16 8 8-8 8M12 3v18',
  collapse: 'M3 4h18v16H3zM9 4v16',
  select: 'M9 4H4v5m11-5h5v5M4 15v5h5m6 0h5v-5',
  extract: 'M3 3h18v18H3zM8 12h8m-4-4v8',
  inline: 'M3 3h18v18H3zM8 12h8',
  undo: 'M4 10h10a5 5 0 0 1 0 10h-4M9 5l-5 5 5 5',
  redo: 'M20 10H10a5 5 0 0 0 0 10h4m1-15 5 5-5 5',
  home: 'M5 5v14M19 5 9 12l10 7z',
  end: 'M19 5v14M5 5l10 7-10 7z',
  reverse: 'M12 5 3 12l9 7zm9 0-9 7 9 7z',
  back: 'M18 5 7 12l11 7z',
  play: 'M6 4v16l13-8z',
  pause: 'M7 5h3v14H7zm7 0h3v14h-3z',
  next: 'M3 5v14l9-7zm9 0v14l9-7z',
  light: 'M12 7a5 5 0 1 0 .1 0M12 1v2m0 18v2M1 12h2m18 0h2M4 4l2 2m12 12 2 2M4 20l2-2M18 6l2-2',
  dark: 'M21 14A9 9 0 0 1 10 3a9 9 0 1 0 11 11Z',
}
export const icon = (name, size = 16) =>
  `<svg width="${size}" height="${size}" viewBox="0 0 24 24" aria-hidden="true"><path d="${paths[name]}"/></svg>`
const decoded = new WeakMap(),
  hashes = new WeakMap()
export function hash(g) {
  if (!hashes.has(g)) hashes.set(g, hashGraph(g))
  return hashes.get(g)
}
export function graphValue(t) {
  if (!t || t.tag === 'Leaf') return
  if (!decoded.has(t)) {
    let graph
    try {
      const g = treeToGraph(t)
      if ((g.edges.length || g.nodes.length) && checkLinearity(g).ok) graph = g
    } catch {}
    decoded.set(t, graph)
  }
  return decoded.get(t)
}
export function word(shape) {
  const width = shape === 'U64' ? 64 : Number(/^Bits(\d+)$/.exec(shape)?.[1])
  if (width > 0 && width <= 256) return BitsN(width)
}
export function compactShape(shape = 'Tree') {
  if (!/^(Static)?Pair\(/.test(shape)) return shape
  const parts = shape.match(/[^(),\s]+/g).filter((s) => s !== 'StaticPair' && s !== 'Pair')
  if (parts.length && parts.every((s) => s === parts[0])) {
    const label = parts.length + '×' + parts[0]
    if (label.length <= 8) return label
  }
  const product = parts.join('×')
  return product.length <= 8 ? product : parts.length + ' fields'
}

function notation(t) {
  return t.tag === 'Leaf' ? '•' : '(' + notation(t.l) + ',' + notation(t.r) + ')'
}

function treeValue(t) {
  const size = treeSize(t)
  return size <= 21 ? notation(t) : 'T·' + size
}

export function packetValue(t, shape) {
  const text = value(t, shape)
  if (text.length <= 8) return text
  if (text.startsWith('Graph(')) return 'G·' + graphValue(t).nodes.length
  return shape === 'Tree' ? 'T·' + treeSize(t) : short(text, 8)
}

export function value(t, shape) {
  if (!t) return '—'
  try {
    if (shape?.startsWith('StaticPair(StaticPair(Bits4')) return decodeRam(t).join(' ')
    const codec = word(shape)
    if (codec) return String(codec.decode(t))
    const graph = graphValue(t)
    if (graph) return 'Graph(' + graph.nodes.length + ')'
    if (shape === 'Tree') return treeValue(t)
    return String(asNat(t))
  } catch {
    return treeValue(t)
  }
}
export function describe(t, shape) {
  if (!t) return 'No live packet'
  const g = graphValue(t)
  return (
    (g
      ? 'Graph ' + arity(g).join(' → ') + ' · ' + hash(g).slice(0, 8)
      : (shape || 'Tree') + ' · ' + value(t, shape)) +
    '\n' +
    formatTree(t, 4)
  )
}

export function treeDiagram(t, padX) {
  const pad = padX != null
  const size = treeSize(t)
  if (size > (pad ? 15 : 31) || graphValue(t)) return ''
  const links = [],
    nodes = []
  let leaves = 0,
    depth = 0
  function draw(tree, y) {
    depth = Math.max(depth, y)
    const leaf = tree.tag === 'Leaf'
    let x
    if (leaf) x = 9 + 30 * leaves++
    else {
      const l = draw(tree.l, y + 22),
        r = draw(tree.r, y + 22)
      x = (l + r) / 2
      links.push(`M${l} ${y + 22} L${x} ${y} ${r} ${y + 22}`)
    }
    nodes.push(`<circle cx="${x}" cy="${y}" r="4" class="${leaf ? 'tip' : 'fork'}"/>`)
    return x
  }
  draw(t, 9)
  const bounds = pad ? `x="${padX - 35}" y="-8" width="70" height="38"` : `height="${depth + 9}"`
  const view = size === 1 && pad ? '-12 -12 42 42' : `0 0 ${leaves * 30 - 12} ${depth + 9}`
  return `<svg ${bounds} class="treeDiagram" role="img" aria-label="${esc(formatTree(t))}" viewBox="${view}"><path d="${links.join(' ')}"/>${nodes.join('')}</svg>`
}
