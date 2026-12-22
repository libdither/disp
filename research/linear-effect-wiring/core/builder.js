import { arity, nodeArity } from './graph.js'

export function build(count, fn, annotations = {}) {
  const nodes = [],
    edges = [],
    live = new Set()
  function ports(sn, length) {
    return Array.from({ length }, (_, sp) => {
      const port = { sn, sp }
      live.add(port)
      return port
    })
  }
  function connect(dn, inputs) {
    inputs.forEach((port, dp) => {
      if (!live.delete(port)) throw Error(`Consumed or foreign wire into ${dn}:${dp}`)
      edges.push({ ...port, dn, dp })
    })
  }
  function emit(node, inputs) {
    const [a, b] = nodeArity(node)
    if (node.kind === 'Switch' && arity(node.fork)[1] !== b) throw Error('Switch result arities differ')
    if (node.kind === 'Loop' && a !== b) throw Error('Loop must return tag and state')
    if (inputs.length !== a) throw Error(`${node.name ?? node.kind} expects ${a} wires, got ${inputs.length}`)
    const id = nodes.push(node)
    connect(id, inputs)
    return ports(id, b)
  }
  const b = {
    emit,
    leaf: () => emit({ kind: 'Leaf' }, [])[0],
    unleaf: (x) => emit({ kind: 'Unleaf' }, [x]),
    pair: (x, y) => emit({ kind: 'Pair' }, [x, y])[0],
    unpair: (x) => emit({ kind: 'Unpair' }, [x]),
    forget: (x) => emit({ kind: 'Forget' }, [x]),
    box: (name, graph, ...inputs) => emit({ kind: 'Box', name, graph }, inputs),
    match: (x, ctx, left, right) =>
      emit({ kind: 'Switch', leaf: build(ctx.length, left), fork: build(ctx.length + 2, right) }, [x, ...ctx]),
    loop: (xs, body) => emit({ kind: 'Loop', body: build(xs.length + 1, body) }, xs),
    one: () => b.pair(b.leaf(), b.leaf()),
    tuple: (...xs) => xs.reduceRight((r, l) => b.pair(l, r)),
    untuple(x, n) {
      const xs = []
      while (--n > 0) {
        const [l, r] = b.unpair(x)
        xs.push(l)
        x = r
      }
      return [...xs, x]
    },
    constant(t) {
      return t.tag === 'Leaf' ? b.leaf() : b.pair(b.constant(t.l), b.constant(t.r))
    },
  }
  if (!Number.isSafeInteger(count) || count < 0) throw Error('Invalid input count')
  connect(0, fn(b, ...ports(0, count)))
  if (live.size) throw Error(`${live.size} unused wire(s)`)
  return { nodes, edges, ...annotations }
}
