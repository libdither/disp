import { arity, nodeArity, children, checkLinearity, analyzeShapes, isReversible } from '../core/graph.js'
import { evaluate, stepCoroutine } from '../core/eval.js'
import { build } from '../core/builder.js'
import { LEAF, unpair } from '../core/tree.js'
import { byId } from '../presets/index.js'
import { hash, graphValue } from './shared.js'

export const blank = (n) => Array.from({ length: n }, () => LEAF)
export const range = (n) => Array.from({ length: n }, (_, i) => i)
const cache = new WeakMap()
const unknown = (n) => range(n).map(() => 'Tree')

export function starter(name, inputs, outputs) {
  return build(
    inputs,
    (b, ...ports) => {
      if (inputs > outputs) ports.push(b.tuple(...ports.splice(outputs - 1)))
      while (ports.length < outputs) ports.push(b.leaf())
      return ports
    },
    {
      name,
      inLabels: range(inputs).map((i) => 'in' + i),
      outLabels: range(outputs).map((i) => 'out' + i),
      inShapes: unknown(inputs),
      outShapes: unknown(outputs),
    },
  )
}

export function firingStep(events, id) {
  return events.findIndex((step) => step.nodeId === id) + 1
}

export const invertAndRun = build(
  2,
  (b, program, input) => {
    const [inverse] = b.box('meta_dagger', byId.meta_dagger.graph, program)
    return b.box('self_interp', byId.meta_self_interp.graph.nodes[0].graph, inverse, input)
  },
  {
    name: 'invert_and_run',
    inLabels: ['program', 'args'],
    inShapes: ['Graph', 'Tree'],
    outLabels: ['result'],
    outShapes: ['Tree'],
  },
)

const tools = new Map(
  [byId.meta_dagger.graph, byId.meta_heat_audit.graph, byId.meta_self_interp.graph, invertAndRun].map((g) => [
    hash(g),
    g.name,
  ]),
)
// A diagram can display the last value of each wire, including consumed ones.
// The evaluator's snapshots still track only the packets present at each step.
export function signals(model) {
  if (model.signals) return model.signals
  const values = model.initial.slice()
  const arms = new Map()
  for (const step of model.events) {
    if (step.activeArm) arms.set(step.nodeId, step.activeArm)
    step.edgeValues.forEach((value, i) => {
      if (value) values[i] = value
    })
  }
  return (model.signals = { values, arms })
}

export function run(g, inputs, io, overrides = new Map()) {
  if (!overrides.size && cache.get(g)?.inputs === inputs) return cache.get(g)
  const check = checkLinearity(g)
  const [a, b] = arity(g)
  const shapes = {
    inShapes: g.inShapes || unknown(a),
    outShapes: g.outShapes || unknown(b),
    edgeShapes: g.edges.map((e) => (!e.sn ? g.inShapes?.[e.sp] : !e.dn ? g.outShapes?.[e.dp] : 'Tree')),
    staticEdges: [],
  }
  const enabled = new Map()
  const nodes = g.nodes.map((n, i) => {
    if (n.kind !== 'Box' || !overrides.size) return n
    const alt = overrides.get(hash(n.graph))
    if (!alt) return n
    enabled.set(i + 1, alt)
    return alt.alternate ? { ...n, graph: alt.alternate } : n
  })
  const tool = check.ok && tools.get(hash(g))
  const maxSteps = tool ? 1_000_000 : 150000
  const opts = { stepIntoBoxes: false, maxSteps, overrides, useOverrides: !!enabled.size }
  const graph = { ...g, nodes }
  const result = !check.ok
    ? {
        ok: false,
        error: check.errors[0].includes('Insufficient edges')
          ? 'Connect the red pins to finish wiring'
          : check.errors[0],
        steps: [],
        heatLog: [],
        outputs: [],
      }
    : io
      ? stepCoroutine(graph, inputs[0], opts)
      : evaluate(graph, inputs, opts)
  if (!result.ok && (tool === 'meta_dagger' || tool === 'invert_and_run')) {
    const input = graphValue(inputs[0])
    if (input && !isReversible(input)) result.error = 'This graph has no inverse. Choose a reversible target.'
  }
  const steps = result.steps.filter((s) => !s.path.length)
  // Fold each child region's erasures into its parent's visible step.
  let bits = 0
  const events = steps.map((s) => {
    const delta = s.totalHeatBits - bits
    bits = s.totalHeatBits
    return Object.assign(s, { delta })
  })
  const model = {
    g,
    inputs,
    check,
    tool,
    shapes,
    enabled,
    result,
    events,
    reversible: check.ok && isReversible(g),
    initial: g.edges.map((e) => (e.sn ? null : inputs[e.sp])),
    hardware() {
      if (check.ok && !shapes.analyzed) Object.assign(shapes, analyzeShapes(g), { analyzed: true })
    },
  }
  if (!overrides.size && byId[g.name]?.graph === g && byId[g.name].defaultInputs === inputs)
    cache.set(g, model)
  return model
}

export function inputsFor(model, id, key, time) {
  const n = model.g.nodes[id - 1]
  const matches = (s) => s.nodeId === id && (!s.activeArm || s.activeArm === key)
  const step = model.events.slice(0, time).findLast(matches) || model.events.find(matches)
  if (!step) return { inputs: blank(arity(n[key])[0]), synthetic: true }
  const xs = step.inputs
  if (key === 'body') return { inputs: step.loopIter === 1 ? [LEAF, ...xs] : xs, turn: step.loopIter }
  if (key === 'leaf') return { inputs: xs.slice(1) }
  if (key === 'fork') return { inputs: [...unpair(xs[0]), ...xs.slice(1)] }
  return { inputs: xs }
}

export function primitive(kind) {
  if (kind === 'Box') return { kind, name: 'identity', graph: { nodes: [], edges: [wire(0, 0, 0, 0)] } }
  if (kind === 'Switch') return structuredClone(byId.not.graph.nodes[0])
  if (kind === 'Loop') return { kind, body: { nodes: [], edges: [wire(0, 0, 0, 0), wire(0, 1, 0, 1)] } }
  return { kind }
}
export const wire = (sn, sp, dn, dp) => ({ sn, sp, dn, dp })
export const matchesPin = (e, p) => e[p.side + 'n'] === p.id && e[p.side + 'p'] === p.p
export function connect(g, a, b) {
  if (a.side === b.side) throw Error('Choose a source and a destination')
  const [s, d] = a.side === 's' ? [a, b] : [b, a]
  return {
    ...g,
    edges: [...g.edges.filter((e) => !matchesPin(e, s) && !matchesPin(e, d)), wire(s.id, s.p, d.id, d.p)],
  }
}
export function insertNode(g, n, index) {
  const nodes = [...g.nodes, n]
  const e = g.edges[index]
  if (!e || nodeArity(n).includes(0)) return { ...g, nodes }
  const edges = g.edges.slice()
  edges.splice(index, 1, wire(e.sn, e.sp, nodes.length, 0), wire(nodes.length, 0, e.dn, e.dp))
  return { ...g, nodes, edges }
}

// Deleting a wire must not erase a boundary pin inferred from that wire.
export function keepBoundary(before, next) {
  const [inputs, outputs] = arity(before)
  const [a, b] = arity(next)
  if (a >= inputs && b >= outputs) return next
  const graph = { ...next }
  if (a < inputs) graph.inLabels = range(inputs).map((i) => before.inLabels?.[i] ?? 'in' + i)
  if (b < outputs) graph.outLabels = range(outputs).map((i) => before.outLabels?.[i] ?? 'out' + i)
  return graph
}

export function removeNodes(g, ids) {
  const remap = [0],
    nodes = []
  g.nodes.forEach((n, i) => {
    if (!ids.has(i + 1)) remap[i + 1] = nodes.push(n)
  })
  const edges = g.edges
    .filter((e) => !ids.has(e.sn) && !ids.has(e.dn))
    .map((e) => ({ ...e, sn: remap[e.sn], dn: remap[e.dn] }))
  return { ...g, nodes, edges }
}
export function repair(g, p, action) {
  const next = { ...g, nodes: g.nodes.slice(), edges: g.edges.filter((e) => !matchesPin(e, p)) }
  const old = g.edges.filter((e) => matchesPin(e, p))
  const src = p.side === 's'
  function boundary(input) {
    const prefix = input ? 'in' : 'out',
      count = arity(g)[input ? 0 : 1]
    const labels = prefix + 'Labels',
      shapes = prefix + 'Shapes'
    next[labels] = [...(next[labels] ?? range(count).map((i) => prefix + i)), prefix + count]
    next[shapes] = [...(next[shapes] ?? unknown(count)), 'Tree']
    return [0, count]
  }
  if (action === 'Boundary') {
    if (src) next.edges.push(wire(p.id, p.p, ...boundary(false)))
    else next.edges.push(wire(...boundary(true), p.id, p.p))
  } else {
    const id = next.nodes.push(
      action === 'CopyBit'
        ? { kind: 'Box', name: 'copy_bit', graph: byId.copy_bit.graph }
        : primitive(action),
    )
    if (src) next.edges.push(wire(p.id, p.p, id, 0))
    else next.edges.push(wire(id, 0, p.id, p.p))
    if (action === 'CopyBit' || action === 'Unpair')
      old.slice(0, 2).forEach((e, i) => next.edges.push({ ...e, sn: id, sp: i }))
    if (action === 'Pair') old.slice(0, 2).forEach((e, i) => next.edges.push({ ...e, dn: id, dp: i }))
  }
  return next
}

export function collectBoxes(g, add, visited = new Set()) {
  if (visited.has(g)) return
  visited.add(g)
  for (const n of g.nodes) {
    if (n.kind === 'Box') add(n)
    for (const key of children(n)) collectBoxes(n[key], add, visited)
  }
}
