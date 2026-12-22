import assert from 'node:assert/strict'
import { build } from './core/builder.js'
import {
  LEAF,
  Fork,
  bit,
  nat,
  list,
  asNat,
  asList,
  treeEq,
  treeDepth,
  treeSize,
  BitsN,
  Bits4,
  U64,
  treeToBits,
  bitsToTree,
  graphToTree,
  treeToGraph,
} from './core/tree.js'
import {
  checkLinearity,
  hashGraph,
  dagger,
  countForgets,
  isReversible,
  analyzeShapes,
  boxSelection,
  inlineBox,
} from './core/graph.js'
import { printDisp, parseDisp, printSurface, parseSurface, surfaceContext } from './core/disp_codec.js'
import { evaluate, trace, verifyOverride, stepCoroutine, circuitDepth, compile } from './core/eval.js'
import { presets, byId, overrideTable } from './presets/index.js'
import { counterStart, echoStart, lineReply } from './presets/coroutines.js'
import { cnot } from './presets/reversible.js'

const totals = new Map()
const timings = []
function test(group, description, check) {
  const start = performance.now()
  try {
    check()
  } catch (error) {
    throw new Error(group + ' / ' + description, { cause: error })
  }
  timings.push({ group, description, ms: performance.now() - start })
  totals.set(group, (totals.get(group) ?? 0) + 1)
}
function linear(g) {
  const { ok, errors } = checkLinearity(g)
  assert.ok(ok, errors.join(', '))
}
function same(xs, ys) {
  assert.equal(xs.length, ys.length)
  xs.forEach((x, i) => assert.ok(treeEq(x, ys[i]), 'wire ' + i + ' differs'))
}
const cold = { useOverrides: false, recordSnapshots: false, overrides: overrideTable }
function run(g, xs, opts = cold) {
  const r = evaluate(g, xs, opts)
  assert.ok(r.ok, r.error)
  assert.equal(r.codeCopies, 0)
  assert.equal(
    r.totalHeatBits,
    r.heatLog.reduce((sum, e) => {
      assert.equal(e.bits, treeSize(e.tree))
      return sum + e.bits
    }, 0),
  )
  if (!opts.useOverrides) assert.equal(r.overrideHits, 0)
  return r
}
const defaultHeat = {
  and_gate: 2,
  if_select: 2,
  nat_add: 3,
  fib_loop: 267,
  u64_add: 479,
  ripple_vs_parallel_adder: 57,
  linear_ram_sort: 131,
  tree_size: 0,
  tree_eq: 0,
  meta_dagger: 3128,
  meta_heat_audit: 1801,
  meta_self_interp: 815,
  higher_order_map: 2382,
  console_counter: 0,
  echo_repl: 0,
}
function heat(id, xs, r) {
  if (id === 'and_gate' || id === 'if_select') {
    const [cond, a, b] = xs
    const unused = id === 'and_gate' ? (asNat(cond) ? null : a) : asNat(cond) ? a : b
    assert.equal(r.totalHeatBits, treeSize(cond) + (unused ? treeSize(unused) : 0))
  }
  if (id === 'nat_add') {
    assert.equal(r.heatLog.length, asNat(xs[0]))
    assert.equal(r.totalHeatBits, asNat(xs[0]))
  }
  if (id === 'fib_loop') {
    let a = 0,
      b = 1
    for (let i = 0; i < asNat(xs[0]); i++) [a, b] = [b, a + b]
    assert.equal(r.totalHeatBits, 3 * b)
  }
}

assert.equal(presets.length, 25)
assert.equal(Object.keys(byId).length, presets.length)
assert.equal(overrideTable.size, 4)
for (const p of presets) {
  const { id, graph: g, vectors } = p,
    start = performance.now()
  const reversible = p.category <= 2 || id === 'tree_mirror'
  test('structure', id, () => {
    linear(g)
    assert.equal(isReversible(g), reversible)
    assert.equal(analyzeShapes(g).edgeShapes.length, g.edges.length)
    assert.ok(vectors.length >= 2)
    assert.equal(p.inputs.length, p.defaultInputs.length)
    if (reversible) assert.equal(countForgets(g), 0)
    if (id === 'and_gate') assert.equal(countForgets(g), 2)
    if (id === 'swap_wires') assert.equal(g.nodes.length, 0)
  })
  test('tree codec', id, () => {
    const code = graphToTree(g)
    const decoded = treeToGraph(bitsToTree(treeToBits(code)))
    assert.deepEqual(decoded, g)
    assert.equal(hashGraph(decoded), hashGraph(g))
  })
  test('Disp codec', id, () => {
    const src = printDisp(g),
      parsed = parseDisp(src)
    assert.ok(parsed.ok, JSON.stringify(parsed.error))
    assert.deepEqual(parsed.graph, g)
    assert.equal(hashGraph(parsed.graph), hashGraph(g))
    assert.equal(printDisp(parsed.graph), src)
    const func = parseSurface(printSurface(g), g)
    assert.ok(func.ok, JSON.stringify(func.error))
    linear(func.graph)
    assert.equal(hashGraph(func.graph), hashGraph(g))
  })
  test('clean Disp', id, () => {
    const clean = printDisp(g, { metadata: false })
    assert.ok(!clean.includes('@region'))
    const parsed = parseDisp(clean)
    assert.ok(parsed.ok)
    assert.equal(hashGraph(parsed.graph), hashGraph(g))
    assert.equal(printDisp(parsed.graph, { metadata: false }), clean)
  })
  const inverse = reversible && dagger(g)
  if (inverse) {
    linear(inverse)
    assert.equal(hashGraph(dagger(inverse)), hashGraph(g))
  }
  let first
  for (const [i, [xs, ys]] of vectors.entries()) {
    const label = id + ' ' + i
    let actual
    test('spec vectors', label, () => {
      actual = run(g, xs)
      first ??= actual
      same(actual.outputs, ys)
      if (reversible) assert.equal(actual.totalHeatBits, 0)
      if (!i) assert.equal(actual.totalHeatBits, defaultHeat[id] ?? 0)
      heat(id, xs, actual)
    })
    if (reversible)
      test('inverse vectors', label, () => {
        const back = run(inverse, actual.outputs)
        same(back.outputs, xs)
        assert.equal(back.totalHeatBits, 0)
        if (id === 'tree_mirror') same(run(g, actual.outputs).outputs, xs)
      })
    if (p.category === 6 && id === 'meta_dagger') {
      const value = treeToGraph(actual.outputs[0])
      linear(value)
      assert.equal(hashGraph(value), hashGraph(dagger(treeToGraph(xs[0]))))
    }
  }
  if (g.nodes.length)
    test('box edits', id, () => {
      const selected = new Set(g.nodes.map((_, i) => i + 1).filter((i) => i % 2))
      const boxed = boxSelection(g, selected, 'selection')
      const flat = inlineBox(boxed, boxed.nodes.length)
      for (const edit of [boxed, flat]) {
        linear(edit)
        const r = run(edit, p.defaultInputs)
        same(r.outputs, first.outputs)
        assert.equal(r.totalHeatBits, first.totalHeatBits)
      }
    })
  if (p.override)
    test('override suites', id, () => {
      const { graph, fn, testInputs, alternate } = p.override
      const report = verifyOverride(graph, fn, testInputs)
      assert.ok(report.verified, JSON.stringify(report.mismatches[0]?.error))
      assert.equal(report.passed, vectors.length)
      assert.ok(report.specSteps > report.overrideSteps)
      for (const [i, [xs, ys]] of vectors.entries())
        test('override vectors', id + ' ' + i, () => {
          const r = run(g, xs, { ...cold, useOverrides: true })
          assert.equal(r.overrideHits, 1)
          same(r.outputs, ys)
        })
      if (alternate) {
        linear(alternate)
        assert.ok(circuitDepth(alternate) < circuitDepth(graph))
        console.log('  ripple/lookahead stages', circuitDepth(graph), circuitDepth(alternate))
      }
    })
  console.log(
    id,
    vectors.length,
    'vectors, default',
    first.stepCount,
    'steps,',
    first.totalHeatBits,
    'heat bits,',
    Math.round(performance.now() - start),
    'ms suite',
  )
}

test('coroutines', 'counter', () => {
  let input = counterStart(6)
  for (let i = 0; i <= 6; i++) {
    const r = stepCoroutine(byId.console_counter.graph, input)
    assert.equal(r.kind, i === 6 ? 'Done' : 'Yield')
    if (i === 6) assert.equal(asNat(r.answer), 6)
    else {
      same([r.request], [Fork(LEAF, nat(i))])
      input = r.resume(LEAF)
    }
  }
})
test('coroutines', 'echo', () => {
  let input = echoStart
  const lines = [list([bit(1), bit(0)]), LEAF, nat(4)]
  const step = (x) => stepCoroutine(byId.echo_repl.graph, x)
  for (const line of lines) {
    const read = step(input)
    assert.equal(read.kind, 'Yield')
    same([read.request], [LEAF])
    const print = step(read.resume(lineReply(line)))
    assert.equal(print.kind, 'Yield')
    same([print.request], [Fork(LEAF, line)])
    input = print.resume(LEAF)
  }
  const end = step(step(input).resume(LEAF))
  assert.equal(end.kind, 'Done')
  same(asList(end.answer), lines)
})

test('diagnostics', 'invalid ports and shapes', () => {
  const bad = structuredClone(cnot)
  bad.nodes[0].fork.edges.pop()
  assert.ok(!checkLinearity(bad).ok)
  const wrong = structuredClone(cnot)
  wrong.edges[0].sp = 1
  assert.ok(checkLinearity(wrong).badPorts.length >= 2)
  assert.ok(!checkLinearity({ nodes: [{ kind: 'Bogus' }], edges: [] }).ok)
  assert.throws(() => build(1, (b, x) => [x, x]))
  assert.throws(() => build(1, () => []))
  assert.throws(() =>
    build(1, (b, x) =>
      b.match(
        x,
        [],
        (b) => [b.leaf()],
        (b, l, r) => [l, r],
      ),
    ),
  )
  assert.throws(() => build(1, (b, x) => b.loop([x], (b, t, x) => [b.pair(t, x)])))
  const loop = { nodes: [], edges: [] }
  loop.nodes.push({ kind: 'Box', name: 'cycle', graph: loop })
  assert.ok(!checkLinearity(loop).ok)
  assert.throws(() => dagger(byId.nat_add.graph))
  const ambiguous = build(1, (b, x) =>
    b.match(
      x,
      [],
      (b) => [b.leaf()],
      (b, l, r) => {
        b.unleaf(r)
        return [l]
      },
    ),
  )
  assert.ok(!isReversible(ambiguous))
  assert.throws(() => dagger(ambiguous))
  assert.ok(!evaluate(byId.un_copy_bit.graph, [bit(0), bit(1)]).ok)
  assert.ok(!evaluate(byId.not.graph, [nat(2)]).ok)
  assert.equal(verifyOverride(cnot, () => [], [[bit(1), bit(0)]]).verified, false)
})
test('diagnostics', 'parse locations', () => {
  for (const src of [
    'Graph.new(\n  [Node.X],[])',
    'Graph.new([], [WireEdge.new(0,-1,0,0)])',
    'Graph.new([],[]) x',
  ]) {
    const { ok, error } = parseDisp(src)
    assert.ok(!ok && error.line && error.col && error.message)
    if (src.includes('Node.X')) assert.deepEqual([error.line, error.col], [2, 9])
  }
})
test('diagnostics', 'limits and cycles', () => {
  const spin = build(0, (b) =>
    b.loop([], (b, t) => {
      b.forget(t)
      return [b.one()]
    }),
  )
  assert.match(evaluate(spin, [], { maxSteps: 100 }).error, /Step limit/)
  const cycle = {
    nodes: [{ kind: 'Pair' }, { kind: 'Unpair' }],
    edges: [
      { sn: 1, sp: 0, dn: 2, dp: 0 },
      { sn: 2, sp: 0, dn: 1, dp: 0 },
      { sn: 2, sp: 1, dn: 1, dp: 1 },
    ],
  }
  linear(cycle)
  assert.match(evaluate(cycle, []).error, /Deadlock/)
})
test('diagnostics', 'prefix codec', () => {
  for (const bits of ['', '00', '10', '1010', '2']) assert.throws(() => bitsToTree(bits))
  for (const n of [0, 1, 10, 20000]) assert.equal(asNat(bitsToTree(treeToBits(nat(n)))), n)
  assert.equal(treeDepth(nat(123)), 123)
  assert.equal(treeSize(nat(9)), 19)
  for (const width of [1, 3, 4, 5, 11]) {
    const codec = BitsN(width)
    assert.equal(codec.decode(codec.encode(2 ** width - 1)), 2 ** width - 1)
  }
  assert.equal(U64.decode(U64.encode(2n ** 64n - 1n)), 2n ** 64n - 1n)
  assert.throws(() => Bits4.encode(16))
})
test('diagnostics', 'hash ignores display metadata and edge order', () => {
  const g = structuredClone(byId.copy_bit.graph)
  g.name = 'renamed'
  g.inLabels[0] = 'input'
  g.nodes[1].name = 'alias'
  g.nodes[1].meta = { color: '黄' }
  g.edges.reverse()
  assert.equal(hashGraph(g), hashGraph(byId.copy_bit.graph))
  assert.deepEqual(treeToGraph(graphToTree(g)), g)
  assert.deepEqual(parseDisp(printDisp(g)).graph, g)
})
test('diagnostics', 'inlining passthroughs and nonconvex cuts', () => {
  const swap = byId.swap_wires.graph
  const passthrough = build(2, (b, x, y) => b.box('swap', swap, x, y))
  assert.equal(hashGraph(inlineBox(passthrough, 1)), hashGraph(swap))
  const chain = build(1, (b, x) => [b.pair(...b.unpair(b.pair(x, b.leaf())))])
  const cut = boxSelection(chain, new Set([2, 4]), 'scattered')
  linear(cut)
  same(run(cut, [nat(3)]).outputs, run(chain, [nat(3)]).outputs)
})
test('diagnostics', 'trace replay and collapsed boxes', () => {
  const p = byId.compute_copy_uncompute
  const events = [...trace(p.graph, p.defaultInputs)]
  assert.ok(events.some((e) => e.ancillas > 0))
  assert.equal(events.at(-1).ancillas, 0)
  events.forEach((e, i) => assert.equal(e.idx, i))
  const flat = evaluate(p.graph, p.defaultInputs, { stepIntoBoxes: false })
  assert.ok(flat.steps.length < events.length)
  assert.equal(flat.stepCount, events.length)
  assert.equal(flat.overrideHits, 0)
  const r = run(byId.nat_add.graph, [nat(4), nat(5)], {})
  assert.equal(r.steps.filter((e) => e.loopBack).length, 4)
  for (const [i, e] of r.heatLog.entries()) {
    assert.equal(r.steps[e.idx].kind, 'Forget')
    assert.equal(r.steps[e.idx].heatLog.length, i + 1)
  }
})
test('diagnostics', 'static shapes', () => {
  const g = build(2, (b, x, y) => [b.pair(x, y)])
  assert.deepEqual(analyzeShapes(g, ['Bit', 'Bits4']).outShapes, ['StaticPair(Bit,Bits4)'])
  assert.deepEqual(analyzeShapes(dagger(g), ['StaticPair(Bit,Bits4)']).outShapes, ['Bit', 'Bits4'])
  assert.deepEqual(analyzeShapes(dagger(g), ['U64']).outShapes, ['Bits32', 'Bits32'])
  assert.deepEqual(analyzeShapes(g, ['Tree', 'Graph']).staticEdges, [false, false, false])
  const pass = build(1, (b, x) => b.loop([x], (b, tag, x) => [tag, x]))
  assert.deepEqual(analyzeShapes(pass, ['U64']).outShapes, ['U64'])
})

test('reflection', 'unsorted node and port routing', () => {
  const g = build(2, (b, x, y) => b.box('controlled', cnot, x, y))
  const flat = inlineBox(g, 1)
  flat.edges.reverse()
  const nested = build(2, (b, x, y) => b.unpair(b.pair(...b.box('controlled', flat, x, y))))
  const swapId = (n) => (n ? 4 - n : n)
  nested.nodes.reverse()
  nested.edges = nested.edges.reverse().map((e) => ({ ...e, sn: swapId(e.sn), dn: swapId(e.dn) }))
  linear(nested)
  const input = [graphToTree(nested), Fork(bit(1), bit(0))]
  same(run(byId.meta_self_interp.graph, input).outputs, [Fork(bit(1), bit(1))])
})
test('reflection', 'recursive dagger on loop and adder', () => {
  for (const { graph: g } of [byId.tree_mirror, byId.reversible_adder_4bit]) {
    const r = run(byId.meta_dagger.graph, [graphToTree(g)])
    assert.equal(hashGraph(treeToGraph(r.outputs[0])), hashGraph(dagger(g)))
  }
})
test('reflection', 'change closure code', () => {
  const id = build(2, (b, x, y) => [x, y])
  const xs = list([bit(1), bit(0)])
  const input = [Fork(graphToTree(id), bit(1)), xs]
  same(run(byId.higher_order_map.graph, input).outputs, [xs])
  const fast = run(byId.higher_order_map.graph, input, { ...cold, useOverrides: true })
  same(fast.outputs, [xs])
  assert.equal(fast.overrideHits, 2)
})

test('Disp functions', 'edit a function and run its generated inverse', () => {
  const g = byId.copy_bit.graph
  const parsed = parseSurface(
    'let dual := {copy_bit, not} => {x} => { let (a,b) := copy_bit(x) (a,not(b)) }',
    g,
    surfaceContext(g, presets),
  )
  assert.ok(parsed.ok, JSON.stringify(parsed.error))
  const inverse = run(byId.meta_dagger.graph, [graphToTree(parsed.graph)]).outputs[0]
  assert.equal(hashGraph(treeToGraph(inverse)), hashGraph(dagger(parsed.graph)))
  for (const x of [0, 1]) {
    const ys = run(parsed.graph, [bit(x)]).outputs
    same(ys, [bit(x), bit(1 - x)])
    same(run(byId.meta_self_interp.graph, [inverse, Fork(...ys)]).outputs, [bit(x)])
    assert.equal(evaluate(byId.meta_self_interp.graph, [inverse, Fork(bit(x), bit(x))], cold).ok, false)
  }
})
test('Disp functions', 'do not silently rebind locally edited dependencies', () => {
  const original = byId.copy_bit.graph
  const edited = {
    ...original,
    nodes: original.nodes.map((n) => (n.kind === 'Box' ? { ...n, graph: byId.swap_wires.graph } : n)),
  }
  const text = printSurface(edited)
  assert.match(parseSurface(text, original).error.message, /needs binding/)
  assert.equal(hashGraph(parseSurface(text, edited).graph), hashGraph(edited))
  assert.equal(hashGraph(parseDisp(printDisp(edited)).graph), hashGraph(edited))
})

test('Disp functions', 'conditionals select the correct arm', () => {
  const g = byId.if_select.graph
  const parsed = parseSurface(
    'let choose := {c, x, y} => if (c) { x } else { y }',
    g,
    surfaceContext(g, presets),
  )
  assert.ok(parsed.ok)
  for (const x of [0, 1]) same(run(parsed.graph, [bit(x), bit(1), bit(0)]).outputs, [bit(x)])
})
test('Disp functions', 'zero ports, unsorted definitions and wire use errors', () => {
  const graph = build(0, (b) => {
    b.unleaf(b.leaf())
    return []
  })
  const parsed = parseSurface(printSurface(graph), graph)
  assert.ok(parsed.ok)
  assert.equal(hashGraph(parsed.graph), hashGraph(graph))
  const g = byId.copy_bit.graph
  for (const expr of ['(x,x)', '0', 'misspelled(x)', 'pair(x)', 'missing', 'x + 0'])
    assert.ok(!parseSurface('let bad := {x} => ' + expr, g).ok, expr)
})
const mirror = compile(byId.tree_mirror.graph),
  undo = compile(dagger(byId.tree_mirror.graph))
const forests = [[LEAF]]
for (let n = 1; n <= 5; n++) {
  const trees = []
  for (let i = 0; i < n; i++)
    for (const l of forests[i]) for (const r of forests[n - i - 1]) trees.push(Fork(l, r))
  forests.push(trees)
}
for (const t of forests.flat())
  test('zipper trees', treeToBits(t), () => {
    const result = mirror([t], cold)
    assert.equal(result.totalHeatBits, 0)
    same(undo(result.outputs, cold).outputs, [t])
    same(mirror(result.outputs, cold).outputs, [t])
  })
console.log(Object.fromEntries(totals))
for (const { group, description, ms } of timings.sort((a, b) => b.ms - a.ms).slice(0, 3))
  console.log('Slowest', group, String(description).slice(0, 75), Math.round(ms) + 'ms')
console.log(
  'PASS',
  Array.from(totals.values()).reduce((x, y) => x + y, 0),
  'tests across',
  presets.length,
  'presets',
)
