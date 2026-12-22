import { arity, nodeArity, hashGraph, checkLinearity } from './graph.js'
import { build } from './builder.js'

function ident(s) {
  return (s || 'graph').replace(/[^a-zA-Z0-9_]/g, '_').replace(/^(?=\d)/, '_')
}
const reserved = new Set([
  'let',
  'if',
  'else',
  'true',
  'false',
  'pair',
  't',
  'test',
  'guard',
  'open',
  'use',
  'rec',
  'raw',
])
const safe = (s) => (reserved.has(ident(s)) || /^(w\d+_|_sink\d+|_unit)/.test(s) ? 'v_' + ident(s) : ident(s))
const tuple = (xs) => (xs.length === 1 ? xs[0] : '(' + xs.join(', ') + ')')
const indices = (n) => Array.from({ length: n }, (_, i) => i)

// Scoped operations are function parameters. Their definitions stay in the current region.
export function surfaceContext(g, library = []) {
  const used = new Set()
  function unique(base) {
    let key = base
    for (let i = 2; used.has(key); i++) key = base + '_' + i
    used.add(key)
    return key
  }
  const args = indices(arity(g)[0]).map((i) => unique(safe(g.inLabels?.[i] || 'x' + i)))
  const name = unique(safe(g.name || 'circuit'))
  const ops = new Map(),
    params = new Map()
  const names = g.nodes.map((n, i) => {
    if (n.kind === 'Leaf' || n.kind === 'Pair') return
    const base = safe(
      n.kind === 'Box'
        ? n.name || 'box' + (i + 1)
        : n.kind === 'Loop' || n.kind === 'Switch'
          ? n.kind.toLowerCase() + (i + 1)
          : n.kind.toLowerCase(),
    )
    const key = base + '@' + (n.kind === 'Box' ? hashGraph(n.graph) : n.kind)
    if (!params.has(key)) {
      const keyName = unique(base)
      params.set(key, keyName)
      ops.set(keyName, n)
    }
    return params.get(key)
  })
  const dependencies = Array.from(ops.keys())
  const bindings = new Map()
  for (const [op, n] of ops) {
    if (n.kind === 'Box') bindings.set(op, hashGraph(n.graph))
    if (n.kind === 'Loop' || n.kind === 'Switch') bindings.set(op, hashGraph({ nodes: [n], edges: [] }))
  }
  for (const kind of ['Forget', 'Unleaf', 'Unpair']) {
    if (!ops.has(kind.toLowerCase())) ops.set(kind.toLowerCase(), { kind })
  }
  for (const entry of library) {
    const { graph, name } = entry
    const alias = safe(name)
    if (!ops.has(alias)) ops.set(alias, { kind: 'Box', graph, name })
  }
  ops.set('pair', { kind: 'Pair' })
  return { args, name, ops, dependencies, names, bindings }
}

export function printSurface(g, ctx = surfaceContext(g)) {
  if (!checkLinearity(g).ok) return '// Finish connecting the region or edit Graph.new.'
  const { args, name, dependencies, names } = ctx
  const params = dependencies.length ? '{' + dependencies.join(', ') + '} => ' : ''
  const lines = Array.from(ctx.bindings, ([op, key]) => '// @bind ' + op + ' ' + key)
  lines.push('let ' + name + ' := ' + params + '{' + (args.join(', ') || '_unit') + '} => {')
  const sources = Array.from({ length: g.nodes.length + 1 }, () => [])
  for (const e of g.edges) sources[e.dn][e.dp] = e
  const result = (e) => (e.sn ? 'w' + e.sn + '_' + e.sp : args[e.sp])
  const pending = new Set(indices(g.nodes.length).map((i) => i + 1))
  while (pending.size) {
    const size = pending.size
    for (const id of pending) {
      if (sources[id].some((e) => pending.has(e.sn))) continue
      const n = g.nodes[id - 1]
      const outputs = indices(nodeArity(n)[1]).map((p) => 'w' + id + '_' + p)
      const dest = outputs.length ? tuple(outputs) : '_sink' + id
      const inputs = sources[id].map(result)
      const expr =
        n.kind === 'Leaf' ? '0' : (names[id - 1] || 'pair') + '(' + (inputs.join(', ') || '0') + ')'
      lines.push('  let ' + dest + ' := ' + expr)
      pending.delete(id)
    }
    if (pending.size === size) return '// Feedback across boxes. Inline a box or edit Graph.new.'
  }
  return [...lines, '  ' + (sources[0].length ? tuple(sources[0].map(result)) : 't'), '}'].join('\n')
}

// A small linear subset of Disp. A tuple in result position names separate ports.
// pair(a,b) builds a tree on a single port. No source is evaluated as JavaScript.
export function parseSurface(source, original, ctx = surfaceContext(original)) {
  const expectedBindings = new Map(
    Array.from(source.matchAll(/^\s*\/\/ @bind (\w+) ([a-f0-9]{16})\s*$/gm), (m) => [m[1], m[2]]),
  )
  const tokens = [...source.matchAll(/\/\/[^\n]*|:=|=>|[a-zA-Z_]\w*|\d+|[^\s]/g)].filter(
    (m) => !m[0].startsWith('//'),
  )
  let pos = 0
  const peek = () => tokens[pos]?.[0]
  const take = (expected) => {
    const v = peek()
    if (!v || (expected && expected !== v)) throw Error('Expected ' + (expected || 'an expression'))
    pos++
    return v
  }
  function id() {
    if (!/^[a-zA-Z_]\w*$/.test(peek() || '')) throw Error('Expected a name')
    return take()
  }
  function list(open, close, element) {
    take(open)
    const values = []
    while (peek() !== close) {
      values.push(element())
      if (peek() !== ',') break
      take(',')
    }
    take(close)
    return values
  }
  try {
    take('let')
    const name = id()
    take(':=')
    let args = list('{', '}', id)
    take('=>')
    if (peek() === '{') {
      const end = tokens.findIndex((t, i) => i > pos && t[0] === '}')
      if (tokens[end + 1]?.[0] === '=>') {
        for (const op of args) if (!ctx.ops.has(op)) throw Error('Unknown operation ' + op)
        args = list('{', '}', id)
        take('=>')
      }
    }
    if (args.length === 1 && args[0] === '_unit') args = []
    const env = new Map(),
      consumed = new Set(),
      order = []
    function bind(k, v) {
      if (env.has(k)) throw Error('Duplicate name ' + k)
      env.set(k, v)
    }
    function read(k) {
      if (!env.has(k)) throw Error('Unknown wire ' + k)
      if (consumed.has(k)) throw Error(k + ' is used twice. Split it with copy_bit or copy_tree first.')
      consumed.add(k)
      return env.get(k)
    }
    const graph = build(args.length, (b, ...ports) => {
      args.forEach((k, i) => bind(k, ports[i]))
      function one() {
        const xs = expr()
        if (xs.length !== 1) throw Error('Expected one wire, got ' + xs.length)
        return xs[0]
      }
      function expr() {
        if (peek() === '(') return list('(', ')', one)
        if (peek() === '0') {
          take()
          return [b.leaf()]
        }
        if (peek() === '1') {
          take()
          return [b.one()]
        }
        const k = id()
        if (k === 'if') {
          take('(')
          const condition = one()
          take(')')
          const arm = () => {
            take('{')
            const v = read(id())
            take('}')
            return v
          }
          const yes = arm()
          take('else')
          const no = arm()
          const gate = ctx.ops.get('if_select')
          if (!gate) throw Error('if_select must be in scope')
          return b.emit(gate, [condition, no, yes])
        }
        if (peek() !== '(') return [read(k)]
        const op = ctx.ops.get(k)
        if (!op) throw Error('Unknown operation ' + k + ' · use a shelf name or an existing parameter')
        const expected = expectedBindings.get(k)
        if (expected && expected !== (op.kind === 'Box' ? hashGraph(op.graph) : ctx.bindings.get(k))) {
          throw Error(
            k +
              ' needs binding ' +
              expected.slice(0, 8) +
              ' · paste the full Graph.new or remove @bind to rebind',
          )
        }
        if (!nodeArity(op)[0]) {
          take('(')
          take('0')
          take(')')
          return b.emit(op, [])
        }
        return b.emit(op, list('(', ')', one))
      }
      const block = peek() === '{'
      if (block) take('{')
      while (block && peek() === 'let') {
        take()
        const names = peek() === '(' ? list('(', ')', id) : [id()]
        take(':=')
        const xs = expr()
        if (!xs.length && names.length === 1 && /^_sink\d+$|^_$/.test(names[0])) {
          order.push(Number(names[0].slice(5)))
        } else {
          if (names.length !== xs.length)
            throw Error('Expected ' + xs.length + ' binding names, got ' + names.length)
          names.forEach((k, i) => bind(k, xs[i]))
          order.push(Number(/^w(\d+)_/.exec(names[0])?.[1]))
        }
        if (peek() === ';') take()
      }
      let result
      if (peek() === 't' && !env.has('t')) {
        take()
        result = []
      } else result = expr()
      if (block) take('}')
      if (peek()) throw Error('Unexpected ' + peek())
      for (const k of env.keys())
        if (!consumed.has(k)) throw Error('Unused wire ' + k + ' · connect it or use forget')
      return result
    })
    // Keep node identity stable when text must be printed in dependency order.
    if (
      order.length === graph.nodes.length &&
      new Set(order).size === order.length &&
      order.every((i) => i >= 1 && i <= order.length)
    ) {
      const old = graph.nodes.slice()
      order.forEach((id, i) => (graph.nodes[id - 1] = old[i]))
      for (const e of graph.edges) {
        if (e.sn) e.sn = order[e.sn - 1]
        if (e.dn) e.dn = order[e.dn - 1]
      }
    }
    const [a, z] = arity(graph)
    const [wasA, wasZ] = arity(original)
    const next = { ...original, ...graph }
    if (name !== ctx.name) next.name = name
    if (a !== wasA || args.some((x, i) => x !== ctx.args[i])) next.inLabels = args
    if (a !== wasA) next.inShapes = args.map(() => 'Tree')
    if (z !== wasZ) {
      next.outLabels = indices(z).map((i) => 'out' + i)
      next.outShapes = indices(z).map(() => 'Tree')
    }
    return { ok: true, graph: next, error: null }
  } catch (e) {
    const lines = source.slice(0, tokens[pos]?.index ?? source.length).split('\n')
    return {
      ok: false,
      graph: null,
      error: { message: e.message, line: lines.length, col: lines.at(-1).length + 1 },
    }
  }
}
