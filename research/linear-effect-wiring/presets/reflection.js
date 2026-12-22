import { build } from '../core/builder.js'
import { arity, countForgets, dagger } from '../core/graph.js'
import { compile } from '../core/eval.js'
import { LEAF, Fork, unpair, bit, nat, list, graphToTree, treeToGraph } from '../core/tree.js'
import { preset, reverse, discard } from './common.js'
import { fold } from './linear_lists.js'
import { cnot, not, swap, toffoli } from './reversible.js'
import { copy } from './ancilla.js'
import { add, and } from './arithmetic.js'
import { copyTree } from './trees.js'
import { metaDagger, audit } from './meta.js'
import { interpreter } from './interpreter.js'

// Closure calling convention: (environment, element) -> (environment, result).
const map = build(2, (b, closure, xs) => {
  const [code, env] = b.unpair(closure)
  const [unused, last, rev] = fold(b, xs, [code, env, b.leaf()], (b, x, code, env, rev) => {
    const [program, next] = b.box('copy_program', copyTree, code)
    const [pair] = b.box('self_interp', interpreter, program, b.pair(env, x))
    const [state, value] = b.unpair(pair)
    return [next, state, b.pair(value, rev)]
  })
  discard(b, unused, last)
  return [reverse(b, rev)]
})

const run = build(2, (b, g, x) => b.box('self_interp', interpreter, g, x))
const programs = new WeakMap()
function jit([code, input]) {
  if (!programs.has(code)) {
    const g = treeToGraph(code)
    programs.set(code, { n: arity(g)[0], run: compile(g) })
  }
  const { n, run } = programs.get(code),
    xs = []
  for (let i = 1; i < n; i++) {
    const [head, tail] = unpair(input)
    xs.push(head)
    input = tail
  }
  if (n) xs.push(input)
  else if (input.tag !== 'Leaf') throw Error('Expected unit input')
  const r = run(xs, { recordSnapshots: false })
  if (!r.ok) throw Error(r.error)
  return [r.outputs.length ? r.outputs.reduceRight((r, l) => Fork(l, r)) : LEAF]
}
const erase = build(1, (b, x) => b.forget(x))
const pair = build(2, (b, x, y) => [b.pair(x, y)])
const unpairGraph = dagger(pair)
const nested = build(2, (b, x, y) => b.box('nat_add', add, x, y))
const samples = [
  [not, bit(1), bit(0)],
  [not, bit(0), bit(1)],
  [swap, Fork(nat(2), bit(0)), Fork(bit(0), nat(2))],
  [cnot, Fork(bit(1), bit(0)), Fork(bit(1), bit(1))],
  [and, Fork(bit(0), bit(1)), bit(0)],
  [erase, nat(4), LEAF],
  [pair, Fork(nat(2), nat(1)), Fork(nat(2), nat(1))],
  [unpairGraph, Fork(nat(1), nat(2)), Fork(nat(1), nat(2))],
  [build(0, (b) => [b.leaf()]), LEAF, LEAF],
  [add, Fork(nat(1), nat(2)), nat(3)],
].map(([g, x, y]) => [[graphToTree(g), x], [y]])
function bare({ nodes, edges }) {
  return {
    edges,
    nodes: nodes.map((n) => {
      if (n.kind === 'Box') return { kind: 'Box', name: '', graph: bare(n.graph) }
      if (n.kind === 'Switch') return { kind: 'Switch', leaf: bare(n.leaf), fork: bare(n.fork) }
      if (n.kind === 'Loop') return { kind: 'Loop', body: bare(n.body) }
      return n
    }),
  }
}
const invertible = [copy, cnot, not, swap, toffoli, pair, unpairGraph]
const graphs = [['graph', 'Graph']]
const closure = graphToTree(bare(cnot))
const lists = [
  [1, [0, 1, 1]],
  [0, [1, 0]],
  [1, []],
  [1, [1]],
]
export const reflection = [
  preset(
    6,
    'meta_dagger',
    'Reverse nested code, retargeting each switch at its output constructor.',
    metaDagger,
    graphs,
    graphs,
    invertible.map((g) => [[graphToTree(g)], [graphToTree(bare(dagger(g)))]]),
  ),
  preset(
    6,
    'meta_heat_audit',
    'Count static erasures in every region, including untaken arms.',
    audit,
    graphs,
    [['count', 'Nat']],
    [nested, and, cnot, add, erase, interpreter].map((g) => [[graphToTree(g)], [nat(countForgets(g))]]),
  ),
  preset(
    6,
    'meta_self_interp',
    'Route and execute a serialized program. Multiple ports use right-associated tuples.',
    run,
    [...graphs, ['input', 'Tree']],
    [['result', 'Tree']],
    samples,
    {
      override: {
        name: 'self_interp',
        label: 'JIT',
        costLabel: 'Direct graph evaluation',
        graph: interpreter,
        fn: jit,
        testInputs: samples.map(([xs]) => xs),
      },
    },
  ),
  preset(
    6,
    'higher_order_map',
    'Run a captured control bit and its program on each list element.',
    map,
    [
      ['closure', 'Tree'],
      ['bits', 'Tree'],
    ],
    [['mapped', 'Tree']],
    lists.map(([env, xs]) => [
      [Fork(closure, bit(env)), list(xs.map(bit))],
      [list(xs.map((x) => bit(x ^ env)))],
    ]),
  ),
]
