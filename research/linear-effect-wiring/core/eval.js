import { LEAF, Fork, unpair, treeEq, treeSize } from './tree.js'
import { arity, checkLinearity, hashGraph, inlineBox, nodeArity, children } from './graph.js'

// Compile a deterministic ready order once per region per execution.
function schedule(g) {
  const source = [arity(g)[0], ...g.nodes.map((n) => nodeArity(n)[1])].map(() => [])
  const dest = source.map(() => [])
  g.edges.forEach(({ sn, sp, dn, dp }, i) => {
    source[sn][sp] = i
    dest[dn][dp] = i
  })
  const waiting = dest.map((xs) => xs.length)
  const queue = []
  for (let i = 1; i < waiting.length; i++) if (!waiting[i]) queue.push(i)
  function send(id) {
    for (const i of source[id]) {
      const { dn } = g.edges[i]
      if (dn && !--waiting[dn]) queue.push(dn)
    }
  }
  send(0)
  for (const id of queue) send(id)
  if (queue.length !== g.nodes.length) {
    // Extracting a non-convex set may create feedback through an otherwise
    // acyclic Box. Its individual ports can still fire after inlining.
    const i = g.nodes.findIndex((n, i) => waiting[i + 1] && n.kind === 'Box')
    if (i >= 0) return schedule(inlineBox(g, i + 1))
    throw Error('Deadlock in region')
  }
  return { g, source, dest, queue }
}

// Reuse compiled schedules only when the caller owns an immutable graph.
export function compile(graph) {
  const check = checkLinearity(graph)
  if (!check.ok) throw Error(check.errors.join(', '))
  const plans = new Map()
  function visit(g) {
    if (plans.has(g)) return
    const plan = schedule(g)
    plans.set(g, plan)
    for (const n of plan.g.nodes) for (const key of children(n)) visit(n[key])
  }
  visit(graph)
  return (xs, opts = {}) => collect(execute(graph, xs, opts, plans))
}

export const trace = (graph, inputs, opts = {}) => execute(graph, inputs, opts, new Map())

function* execute(graph, inputs, opts, plans) {
  let stepCount = 0,
    totalHeatBits = 0,
    balance = 0,
    peakAncillas = 0,
    maxDepth = 0,
    overrideHits = 0
  const heatLog = [],
    hashes = new Map()
  let snapshot = 0,
    completed = 0
  // Count live leaf cells above the input baseline. Pair/Unpair conserve them.
  function allocate(n) {
    balance += n
    peakAncillas = Math.max(peakAncillas, balance)
  }
  const { maxSteps = 1_000_000, recordSnapshots = true, stepIntoBoxes = true } = opts

  function* run(region, args, path, visible) {
    if (!plans.has(region)) plans.set(region, schedule(region))
    const { g, source, dest, queue } = plans.get(region)
    maxDepth = Math.max(maxDepth, path.length)
    const wires = Array(g.edges.length).fill(null)
    function write(id, ys) {
      if (!Array.isArray(ys) || ys.length !== source[id].length) throw Error('Incorrect wire count')
      ys.forEach((y, p) => {
        const edge = source[id][p]
        wires[edge] = y
        // Values delivered to the outer boundary leave the working set.
        if (!path.length && !g.edges[edge].dn) allocate(-(treeSize(y) + 1) / 2)
      })
    }
    write(0, args)
    for (const id of queue) {
      const n = g.nodes[id - 1],
        { kind } = n
      let xs = dest[id].map((i) => wires[i]),
        iter = 0,
        back
      do {
        if (stepCount >= maxSteps) throw Error(`Step limit ${maxSteps} exceeded`)
        stepCount++
        let ys,
          activeArm,
          nestedGraph,
          overrideHit,
          desc = kind
        back = false
        switch (kind) {
          case 'Leaf':
            ys = [LEAF]
            allocate(1)
            break
          case 'Unleaf':
            if (xs[0]?.tag !== 'Leaf') throw Error('Unleaf expected Leaf')
            allocate(-1)
            ys = []
            break
          case 'Pair':
            ys = [Fork(...xs)]
            break
          case 'Unpair':
            ys = unpair(xs[0])
            break
          case 'Forget': {
            const bits = treeSize(xs[0])
            allocate(-(bits + 1) / 2)
            totalHeatBits += bits
            heatLog.push({ path, nodeId: id, bits, tree: xs[0], idx: recordSnapshots ? snapshot : completed })
            desc = `Erase ${bits} bits`
            ys = []
            break
          }
          case 'Switch': {
            const [tag, ...ctx] = xs
            activeArm = tag.tag === 'Leaf' ? 'leaf' : 'fork'
            if (activeArm === 'leaf') allocate(-1)
            nestedGraph = n[activeArm]
            desc = 'Take ' + activeArm
            ys = yield* run(
              nestedGraph,
              activeArm === 'leaf' ? ctx : [...unpair(tag), ...ctx],
              [...path, `${id}.${activeArm}`],
              visible,
            )
            break
          }
          case 'Loop': {
            if (!iter) allocate(1)
            nestedGraph = n.body
            const result = yield* run(n.body, iter ? xs : [LEAF, ...xs], [...path, id + '.body'], visible)
            back = result[0].tag === 'Fork'
            if (!back) allocate(-1)
            ys = back ? result : result.slice(1)
            desc = back ? 'Feed back' : 'Exit'
            iter++
            break
          }
          case 'Box': {
            nestedGraph = n.graph
            if (opts.useOverrides && opts.overrides) {
              if (!hashes.has(n.graph)) hashes.set(n.graph, hashGraph(n.graph))
              overrideHit = opts.overrides.get(hashes.get(n.graph))
            }
            if (overrideHit) {
              overrideHits++
              ys = overrideHit.fn(xs)
              for (const x of xs) allocate(-(treeSize(x) + 1) / 2)
              for (const y of ys) allocate((treeSize(y) + 1) / 2)
              desc = overrideHit.label
            } else {
              ys = yield* run(n.graph, xs, [...path, id + '.graph'], visible && stepIntoBoxes)
              desc = n.name
            }
            break
          }
        }
        for (const i of dest[id]) wires[i] = null
        if (!back) write(id, ys)
        completed++
        if (visible && recordSnapshots) {
          const heatCount = heatLog.length
          const ancillas = Math.max(balance, 0)
          yield {
            idx: snapshot++,
            path,
            kind,
            nodeId: id,
            opLabel: n.name ?? kind,
            desc,
            activeArm,
            loopIter: iter,
            loopBack: back,
            edgeValues: wires.slice(),
            inputs: xs,
            outputs: ys,
            get heatLog() {
              return heatLog.slice(0, heatCount)
            },
            totalHeatBits,
            ancillas,
            overrideHit: overrideHit?.name ?? false,
            nestedGraph,
          }
        }
        xs = ys
      } while (back)
    }
    return dest[0].map((i) => wires[i])
  }

  let outputs = [],
    error = null
  try {
    if (!plans.has(graph)) {
      const check = checkLinearity(graph)
      if (!check.ok) throw Error(check.errors.join(', '))
    }
    for (const x of inputs) treeSize(x)
    outputs = yield* run(graph, inputs, [], true)
  } catch (e) {
    error = e.message
  }
  return {
    ok: error === null,
    error,
    outputs,
    stepCount,
    totalHeatBits,
    heatLog,
    peakAncillas,
    maxDepth,
    codeCopies: 0,
    overrideHits,
  }
}

export function evaluate(graph, inputs, opts) {
  return collect(trace(graph, inputs, opts))
}

function collect(events) {
  const steps = []
  for (;;) {
    const { done, value } = events.next()
    if (done) return { ...value, steps }
    steps.push(value)
  }
}

export function verifyOverride(graph, fn, testInputs) {
  const mismatches = []
  let specSteps = 0,
    specHeat = 0,
    overrideSteps = 0
  for (const inputs of testInputs) {
    const spec = evaluate(graph, inputs, { recordSnapshots: false })
    specSteps += spec.stepCount
    specHeat += spec.totalHeatBits
    try {
      const actual = fn(inputs)
      overrideSteps++
      if (
        !spec.ok ||
        !Array.isArray(actual) ||
        spec.outputs.length !== actual.length ||
        !spec.outputs.every((x, i) => treeEq(x, actual[i]))
      )
        mismatches.push({ inputs, expected: spec.outputs, actual, error: spec.error })
    } catch (e) {
      mismatches.push({ inputs, error: e.message })
    }
  }
  const total = testInputs.length
  return {
    verified: total > 0 && !mismatches.length,
    passed: total - mismatches.length,
    total,
    specSteps,
    overrideSteps,
    specHeat,
    mismatches,
  }
}

export function stepCoroutine(graph, input, opts) {
  const result = evaluate(graph, [input], opts)
  if (!result.ok) return result
  try {
    const [tag, state] = unpair(result.outputs[0])
    if (tag.tag === 'Leaf') return { ...result, kind: 'Done', answer: state }
    const [blank, request] = unpair(tag)
    if (blank.tag !== 'Leaf') throw Error('Invalid Yield')
    return { ...result, kind: 'Yield', request, state, resume: (reply) => Fork(reply, state) }
  } catch (e) {
    return { ...result, ok: false, error: e.message }
  }
}

// Critical path in primitive stages, with boxes expanded and both arms
// considered. A feedback loop has no finite input-independent depth here.
export function circuitDepth(graph) {
  function measure(region) {
    const { g, source, dest, queue } = schedule(region)
    const levels = Array(g.edges.length).fill(0)
    let peak = 0
    for (const id of queue) {
      const n = g.nodes[id - 1]
      let cost = 1
      if (n.kind === 'Loop') return Infinity
      if (n.kind === 'Switch') cost += Math.max(measure(n.leaf), measure(n.fork))
      if (n.kind === 'Box') cost = measure(n.graph)
      const end = cost + Math.max(0, ...dest[id].map((i) => levels[i]))
      peak = Math.max(peak, end)
      for (const i of source[id]) levels[i] = end
    }
    return peak
  }
  return measure(graph)
}
