import { children, arity } from './graph.js'
import { kinds } from './tree.js'

export function printDisp(g, { metadata = true } = {}) {
  function lists({ nodes, edges, ...info }, indent) {
    const pad = indent + '  '
    const array = (xs) => (xs.length ? '[\n' + pad + xs.join(',\n' + pad) + '\n' + indent + ']' : '[]')
    const code = nodes.map((n, i) => {
      if (metadata && n.kind === 'Box') {
        const { kind, graph, ...extra } = n
        ;(info.boxes ??= {})[i] = extra
      }
      const parts = children(n).map((k) => lists(n[k], pad))
      const label = !metadata && n.kind === 'Box' && n.name ? ' // Box ' + n.name.replace(/[\r\n]/g, ' ') : ''
      return (
        'Node.' +
        n.kind +
        (parts.length ? '(' + label + '\n' + pad + parts.join(',\n' + pad) + '\n' + indent + ')' : '')
      )
    })
    const wires = edges.map(({ sn, sp, dn, dp }) => `WireEdge.new(${sn}, ${sp}, ${dn}, ${dp})`)
    const notes =
      metadata && Object.keys(info).length ? '// @region ' + JSON.stringify(info) + '\n' + indent : ''
    return notes + array(code) + ',\n' + indent + array(wires)
  }
  return 'Graph.new(\n  ' + lists(g, '  ') + '\n)'
}

export function parseDisp(src) {
  let pos = 0,
    notes
  const token = /[A-Za-z_]\w*|\d+|[^\s]/y
  function peek() {
    while (pos < src.length) {
      if (/\s/.test(src[pos])) {
        pos++
        continue
      }
      if (!src.startsWith('//', pos)) break
      const end = src.indexOf('\n', pos)
      const comment = src.slice(pos, end < 0 ? src.length : end)
      if (comment.startsWith('// @region ')) notes = JSON.parse(comment.slice(11))
      pos += comment.length
    }
    token.lastIndex = pos
    return token.exec(src)?.[0]
  }
  function take(expected) {
    const x = peek()
    if (!x || (expected && expected !== x)) throw Error('Expected ' + (expected ?? 'token'))
    pos += x.length
    return x
  }
  function array(item) {
    take('[')
    const xs = []
    while (peek() !== ']') {
      xs.push(item())
      if (peek() !== ',') break
      take(',')
    }
    take(']')
    return xs
  }
  function number() {
    const s = peek()
    if (!/^\d+$/.test(s) || !Number.isSafeInteger(+s)) throw Error('Expected natural number')
    return Number(take())
  }
  function edge() {
    take('WireEdge')
    take('.')
    take('new')
    take('(')
    const sn = number()
    take(',')
    const sp = number()
    take(',')
    const dn = number()
    take(',')
    const dp = number()
    take(')')
    return { sn, sp, dn, dp }
  }
  function region() {
    peek()
    const { boxes, ...info } = notes ?? {}
    notes = undefined
    const nodes = array(node)
    nodes.forEach((n, i) => {
      if (n.kind === 'Box') {
        n.name = boxes?.[i]?.name ?? n.name ?? ''
        if (boxes?.[i]?.meta) n.meta = boxes[i].meta
      }
    })
    take(',')
    return { ...info, nodes, edges: array(edge) }
  }
  function node() {
    take('Node')
    take('.')
    if (!kinds.includes(peek())) throw Error('Expected node constructor')
    const n = { kind: take() },
      parts = children(n)
    if (parts.length) {
      take('(')
      if (n.kind === 'Box') n.name = /^[ \t]*\/\/ Box ([^\n\r]*)/.exec(src.slice(pos))?.[1]
      parts.forEach((k, i) => {
        if (i) take(',')
        n[k] = region()
      })
      take(')')
    }
    return n
  }
  try {
    take('Graph')
    take('.')
    take('new')
    take('(')
    const graph = region()
    take(')')
    if (peek()) throw Error('Unexpected trailing text')
    return { ok: true, graph, error: null }
  } catch (e) {
    const lines = src.slice(0, pos).split('\n')
    return {
      ok: false,
      graph: null,
      error: { message: e.message, line: lines.length, col: lines.at(-1).length + 1 },
    }
  }
}

export { printSurface, parseSurface, surfaceContext } from './surface.js'
