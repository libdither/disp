export { graphToTree, treeToGraph } from './tree.js'

export function arity(g) {
  let a = g.inLabels?.length ?? 0,
    b = g.outLabels?.length ?? 0
  for (const e of g.edges) {
    if (!e.sn) a = Math.max(a, e.sp + 1)
    if (!e.dn) b = Math.max(b, e.dp + 1)
  }
  return [a, b]
}

export function nodeArity(n) {
  switch (n.kind) {
    case 'Leaf':
      return [0, 1]
    case 'Unleaf':
    case 'Forget':
      return [1, 0]
    case 'Pair':
      return [2, 1]
    case 'Unpair':
      return [1, 2]
    case 'Box':
      return arity(n.graph)
    case 'Switch': {
      const [a, b] = arity(n.leaf)
      return [a + 1, b]
    }
    case 'Loop':
      return arity(n.body).map((x) => x - 1)
    default:
      throw Error(`Unknown node ${n.kind}`)
  }
}

export function children(n) {
  return n.kind === 'Switch'
    ? ['leaf', 'fork']
    : n.kind === 'Loop'
      ? ['body']
      : n.kind === 'Box'
        ? ['graph']
        : []
}

export function portName(g, side, id, p) {
  const node = g.nodes[id - 1]
  const input = id ? side === 'd' : side === 's'
  const owner = id ? (node?.name || node?.kind || 'node') + ' #' + id : 'Region'
  const label = (id ? node?.graph : g)?.[input ? 'inLabels' : 'outLabels']?.[p]
  return owner + ' · ' + (input ? 'input ' : 'output ') + (p + 1) + (label ? ' (' + label + ')' : '')
}

export function checkLinearity(g) {
  const errors = [],
    badPorts = []
  const checked = new Set(),
    visiting = new Set()
  const visit = (region, path) => {
    if (checked.has(region)) return
    if (visiting.has(region)) throw Error('Cyclic region nesting at ' + path)
    const { nodes, edges } = region
    const before = errors.length
    const fail = (msg) => errors.push(`${path} ${msg}`)
    if (edges.some((e) => [e.sn, e.sp, e.dn, e.dp].some((x) => !Number.isSafeInteger(x) || x < 0))) {
      fail('Invalid endpoint')
      return
    }
    visiting.add(region)
    const [a, b] = arity(region)
    for (const [key, size] of [
      ['inLabels', a],
      ['outLabels', b],
      ['inShapes', a],
      ['outShapes', b],
    ]) {
      if (region[key] && region[key].length !== size) fail(`Wrong ${key} length`)
    }
    const ports = [[b, a]]
    nodes.forEach((n, i) => {
      for (const key of children(n)) visit(n[key], `${path}/${i + 1}.${key}`)
      const [x, y] = nodeArity(n)
      ports.push([x, y])
      if (n.kind === 'Switch') {
        const [u, v] = arity(n.fork)
        if (u !== x + 1 || v !== y) fail(`Switch ${i + 1} arm arities disagree`)
      }
      if (n.kind === 'Loop' && (x < 0 || x !== y)) fail(`Loop ${i + 1} needs tag and equal state arities`)
    })
    for (const [side, index] of [
      ['s', 1],
      ['d', 0],
    ]) {
      const seen = new Set()
      function bad(nodeId, port, reason) {
        badPorts.push({ path, side, nodeId, port, reason })
        const place = path === 'root' ? '' : path + ' · '
        errors.push(place + reason + ' wire · ' + portName(region, side, nodeId, port))
      }
      for (const e of edges) {
        const id = e[side + 'n'],
          p = e[side + 'p'],
          key = id + ':' + p
        if (!ports[id] || p >= ports[id][index]) bad(id, p, 'Unknown')
        else if (seen.has(key)) bad(id, p, 'Duplicate')
        seen.add(key)
      }
      ports.forEach((port, id) => {
        const n = port[index]
        if (n > edges.length + 1) fail(`Insufficient edges for ${id}`)
        for (let p = 0; p < Math.min(n, edges.length + 1); p++)
          if (!seen.has(id + ':' + p)) bad(id, p, 'Missing')
      })
    }
    visiting.delete(region)
    if (before === errors.length) checked.add(region)
  }
  try {
    visit(g, 'root')
  } catch (e) {
    errors.push(e.message)
  }
  return { ok: !errors.length, badPorts, errors }
}

export function hashGraph(g) {
  const cache = new Map()
  function hash(region) {
    if (cache.has(region)) return cache.get(region)
    const nodes = region.nodes.map((n) => [n.kind, ...children(n).map((k) => hash(n[k]))])
    const edges = region.edges.map(({ sn, sp, dn, dp }) => [sn, sp, dn, dp]).sort()
    let h = 0xcbf29ce484222325n
    for (const c of JSON.stringify([nodes, edges]))
      h = BigInt.asUintN(64, (h ^ BigInt(c.charCodeAt(0))) * 0x100000001b3n)
    const result = h.toString(16).padStart(16, '0')
    cache.set(region, result)
    return result
  }
  return hash(g)
}

export const countForgets = (g) =>
  g.nodes.reduce(
    (sum, n) => sum + Number(n.kind === 'Forget') + children(n).reduce((s, k) => s + countForgets(n[k]), 0),
    0,
  )

function terminal(g) {
  const id = g.edges.find((e) => !e.dn && !e.dp)?.sn
  const kind = g.nodes[id - 1]?.kind
  if (kind === 'Leaf' || kind === 'Pair') return { id, kind }
}

export function isReversible(g) {
  function reversible(region) {
    return region.nodes.every((n) => {
      if (n.kind === 'Forget') return false
      if (n.kind === 'Switch') {
        const a = terminal(n.leaf),
          b = terminal(n.fork)
        if (!a || !b || a.kind === b.kind) return false
      }
      return children(n).every((k) => reversible(n[k]))
    })
  }
  return checkLinearity(g).ok && reversible(g)
}

// In an arm the old tag emitter's input ports become boundary inputs.
// Reuse its slot to rebuild the old switch argument from the reversed wires.
function invert(g, entry) {
  const tag = entry && terminal(g)
  const nodes = g.nodes.map((n, i) => {
    if (i + 1 === tag?.id) return { kind: entry }
    switch (n.kind) {
      case 'Switch': {
        const left = invert(n.leaf, 'Leaf'),
          right = invert(n.fork, 'Pair')
        return terminal(n.leaf).kind === 'Leaf'
          ? { kind: 'Switch', leaf: left, fork: right }
          : { kind: 'Switch', leaf: right, fork: left }
      }
      case 'Box':
        return { ...n, graph: invert(n.graph) }
      case 'Loop':
        return { ...n, body: invert(n.body) }
      default:
        return { kind: { Leaf: 'Unleaf', Unleaf: 'Leaf', Pair: 'Unpair', Unpair: 'Pair' }[n.kind] }
    }
  })
  const edges = g.edges.map(({ sn, sp, dn, dp }) => {
    if (tag) {
      if (sn === tag.id) return { sn, sp, dn, dp }
      if (dn === tag.id) dn = 0
      else if (!dn) dp += tag.kind === 'Pair' ? 1 : -1
      if (!sn) {
        if (entry === 'Pair' && sp < 2) sn = tag.id
        else sp += entry === 'Pair' ? -1 : 1
      }
    }
    return { sn: dn, sp: dp, dn: sn, dp: sp }
  })
  const result = { nodes, edges }
  if (!tag) {
    for (const suffix of ['Labels', 'Shapes']) {
      if (g['out' + suffix]) result['in' + suffix] = g['out' + suffix]
      if (g['in' + suffix]) result['out' + suffix] = g['in' + suffix]
    }
  }
  return result
}

export function dagger(g) {
  if (!isReversible(g)) throw Error('Expected reversible graph with disjoint Switch constructors')
  return invert(g)
}

export function boxSelection(g, nodeIdSet, name = 'selection') {
  const selected = new Set(nodeIdSet)
  const graph = { nodes: [], edges: [] },
    nodes = [],
    edges = [],
    remap = [0]
  g.nodes.forEach((n, i) => remap.push((selected.has(i + 1) ? graph.nodes : nodes).push(n)))
  if (!selected.size || selected.size !== graph.nodes.length) throw Error('Invalid selection')
  const box = nodes.push({ kind: 'Box', name, graph })
  let input = 0,
    output = 0
  for (const e of g.edges) {
    const from = selected.has(e.sn),
      to = selected.has(e.dn)
    const edge = { ...e, sn: remap[e.sn], dn: remap[e.dn] }
    if (from === to) (from ? graph.edges : edges).push(edge)
    else if (from) {
      graph.edges.push({ ...edge, dn: 0, dp: output })
      edges.push({ ...edge, sn: box, sp: output++ })
    } else {
      graph.edges.push({ ...edge, sn: 0, sp: input })
      edges.push({ ...edge, dn: box, dp: input++ })
    }
  }
  return { ...g, nodes, edges }
}

export function inlineBox(g, id) {
  const box = g.nodes[id - 1]
  if (box?.kind !== 'Box') throw Error('Expected Box')
  const nodes = g.nodes.filter((_, i) => i + 1 !== id)
  const base = nodes.length
  nodes.push(...box.graph.nodes)
  const remap = (i) => (i > id ? i - 1 : i)
  const edges = [],
    links = new Map()
  // Join both halves on signed temporary IDs, including passthroughs.
  for (const [region, boundary, map, sign] of [
    [g, id, remap, 1],
    [box.graph, 0, (i) => base + i, -1],
  ]) {
    for (const { sn, sp, dn, dp } of region.edges) {
      const e = { sn: map(sn), sp, dn: map(dn), dp }
      if (dn === boundary) e.next = sign * (dp + 1)
      if (sn === boundary) links.set(-sign * (sp + 1), e)
      else edges.push(e)
    }
  }
  for (const e of edges) {
    let end = e
    while (end.next) {
      const key = end.next
      end = links.get(key)
      links.delete(key)
      if (!end) throw Error('Broken box link')
    }
    delete e.next
    e.dn = end.dn
    e.dp = end.dp
  }
  if (links.size) throw Error('Cyclic passthrough')
  return { ...g, nodes, edges }
}

function splitShape(s) {
  if (s === 'Bit') return ['Bit', 'Bit']
  if (s === 'Nat') return ['Bit', 'Nat']
  const width = s === 'U64' ? 64 : Number(/^Bits(\d+)$/.exec(s)?.[1])
  if (width >= 2)
    return [Math.floor(width / 2), Math.ceil(width / 2)].map((n) => (n === 1 ? 'Bit' : 'Bits' + n))
  if (s?.startsWith('StaticPair(')) {
    let depth = 0
    for (let i = 11; i < s.length; i++) {
      if (s[i] === '(') depth++
      if (s[i] === ')') depth--
      if (s[i] === ',' && !depth) return [s.slice(11, i), s.slice(i + 1, -1).trim()]
    }
  }
  return ['Tree', 'Tree']
}

export function isStatic(s) {
  if (s?.startsWith('StaticPair(')) return splitShape(s).every(isStatic)
  return /^(Bit(s\d+)?|U64)$/.test(s)
}
export function analyzeShapes(g, inShapes = g.inShapes ?? []) {
  const [a, b] = arity(g)
  const values = [Array.from({ length: a }, (_, i) => inShapes[i] ?? 'Tree')]
  const sources = Array.from({ length: g.nodes.length + 1 }, () => [])
  g.edges.forEach((e) => (sources[e.dn][e.dp] = e))
  const read = (e) => values[e.sn]?.[e.sp]
  const pending = new Set(g.nodes.map((_, i) => i + 1))
  let changed = true
  while (changed) {
    changed = false
    for (const id of pending) {
      const xs = sources[id].map(read)
      if (xs.includes(undefined)) continue
      const n = g.nodes[id - 1]
      let ys = []
      if (n.kind === 'Leaf') ys = ['Bit']
      if (n.kind === 'Pair') ys = [xs.every(isStatic) ? `StaticPair(${xs})` : 'Tree']
      if (n.kind === 'Unpair') ys = splitShape(xs[0])
      if (n.kind === 'Box') ys = analyzeShapes(n.graph, xs).outShapes
      if (n.kind === 'Switch') {
        const l = analyzeShapes(n.leaf, xs.slice(1)).outShapes
        const r = analyzeShapes(n.fork, [...splitShape(xs[0]), ...xs.slice(1)]).outShapes
        ys = l.map((s, i) => (s === r[i] ? s : 'Tree'))
      }
      if (n.kind === 'Loop') {
        // Widen any state whose shape changes on feedback to a dynamic tree.
        ys = xs
        for (;;) {
          const next = analyzeShapes(n.body, ['Tree', ...ys]).outShapes.slice(1)
          const merged = ys.map((s, i) => (next[i] === s ? s : 'Tree'))
          if (merged.every((s, i) => s === ys[i])) break
          ys = merged
        }
      }
      values[id] = ys
      pending.delete(id)
      changed = true
    }
  }
  const outShapes = Array.from({ length: b }, (_, i) => g.outShapes?.[i] ?? read(sources[0][i]) ?? 'Tree')
  const edgeShapes = g.edges.map((e) => (!e.dn ? outShapes[e.dp] : (read(e) ?? 'Tree')))
  return { inShapes: values[0], outShapes, edgeShapes, staticEdges: edgeShapes.map(isStatic) }
}
