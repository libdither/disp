import { build } from '../core/builder.js'
import { blanks, reverse } from './common.js'
import { endFlag } from './arithmetic.js'
import { copyTree } from './trees.js'
import { cases, dupNat, fold, byNode, ordered, sameNat } from './linear_lists.js'

// Frames contain (producer id, todo, deferred, unrouted edges, arrived packets).
// A packet is (destination endpoint, value). Only the active region has a
// ready queue. Its parent is suspended until all child outputs arrive.
const frame = build(1, (b, g) => {
  const [nodes, edges, notes] = b.untuple(g, 3)
  b.forget(notes)
  const [next, todo] = fold(b, nodes, [b.one(), b.leaf()], (b, node, id, q) => {
    const [i, j] = dupNat(b, id)
    return [b.pair(b.leaf(), i), b.pair(b.pair(j, node), q)]
  })
  b.forget(next)
  return [b.tuple(b.leaf(), reverse(b, todo), b.leaf(), edges, b.leaf())]
})

function ports(b, entries, id) {
  const [rest, matches] = b.box('by_node', byNode, entries, id)
  return [rest, ...b.box('order_ports', ordered, matches)]
}

// External convention: zero ports use Leaf, one uses a bare tree,
// and multiple ports use a right-associated tuple.
const unpackInputs = build(2, (b, dests, input) => {
  const [nil, ds, x, rev] = b.loop([dests, b.leaf(), input, b.leaf()], (b, tag, ds, seen, x, rev) => {
    endFlag(b, tag)
    return b.match(
      ds,
      [seen, x, rev],
      (b, s, x, r) => [b.leaf(), b.leaf(), s, x, r],
      (b, h, t, s, x, r) =>
        b.match(
          t,
          [h, s, x, r],
          (b, h, s, x, r) => [b.leaf(), b.leaf(), b.pair(h, s), b.leaf(), b.pair(x, r)],
          (b, a, c, h, s, x, r) => {
            const [head, tail] = b.unpair(x)
            return [b.one(), b.pair(a, c), b.pair(h, s), tail, b.pair(head, r)]
          },
        ),
    )
  })
  blanks(b, nil, x)
  return [reverse(b, ds), reverse(b, rev)]
})

const packOutputs = build(1, (b, values) =>
  b.match(
    reverse(b, values),
    [],
    (b) => [b.leaf()],
    (b, h, t) => fold(b, t, [h], (b, x, r) => [b.pair(x, r)]),
  ),
)

const route = build(3, (b, state, outputs, raw) => {
  const [id, todo, later, edges, arrivals] = b.untuple(state, 5)
  const [rest, dests] = ports(b, edges, id)
  const [ds, values] = cases(
    b,
    raw,
    [dests, outputs],
    [(b, d, x) => [d, x], (b, d, x) => b.box('external_inputs', unpackInputs, d, x)],
  )
  const [nil, packets] = fold(b, ds, [values, arrivals], (b, d, xs, acc) => {
    const [v, t] = b.unpair(xs)
    return [t, b.pair(b.pair(d, v), acc)]
  })
  b.unleaf(nil)
  return [todo, later, rest, packets]
})

// A node is ready precisely when no unconsumed edge targets its id.
const waiting = build(2, (b, edges, id) => {
  const [rev, key, flag] = fold(b, edges, [b.leaf(), id, b.leaf()], (b, e, rev, key, flag) => {
    const [s, d, p] = b.untuple(e, 3)
    const [a, c] = dupNat(b, d),
      [i, j] = dupNat(b, key)
    const [hit] = b.box('nat_eq', sameNat, a, i)
    const [pending] = cases(
      b,
      hit,
      [flag],
      [
        (b, f) => [f],
        (b, f) => {
          b.forget(f)
          return [b.one()]
        },
      ],
    )
    return [b.pair(b.tuple(s, c, p), rev), j, pending]
  })
  b.forget(key)
  return [rev, flag]
})

const ready = build(3, (b, todo, later, edges) => {
  const [q, skip, rest, job] = b.loop([todo, later, edges, b.leaf()], (b, tag, q, s, e, blank) => {
    endFlag(b, tag)
    b.unleaf(blank)
    return b.match(
      q,
      [s, e],
      (b, s, e) =>
        b.match(
          s,
          [e],
          (b, e) => [b.leaf(), b.leaf(), b.leaf(), e, b.leaf()],
          (b, h, t, e) => [b.one(), b.pair(h, t), b.leaf(), e, b.leaf()],
        ),
      (b, h, t, s, e) => {
        const [id, node] = b.unpair(h),
          [i, j] = dupNat(b, id)
        const [rest, flag] = b.box('waiting', waiting, e, i)
        return cases(
          b,
          flag,
          [t, s, rest, b.pair(j, node)],
          [
            (b, t, s, e, job) => [b.leaf(), t, s, e, job],
            (b, t, s, e, job) => [b.one(), t, b.pair(job, s), e, b.leaf()],
          ],
        )
      },
    )
  })
  return [q, skip, rest, job]
})

function send(b, outputs, parent, stack) {
  return [b.one(), parent, outputs, stack, b.leaf()]
}
function enter(b, graph, inputs, parent, stack, loop = b.leaf()) {
  const [child] = b.box('enter_region', frame, graph)
  return send(b, inputs, child, b.pair(b.pair(loop, parent), stack))
}
function iterate(b, body, inputs, parent, stack) {
  const [code, again] = b.box('copy_body', copyTree, body)
  return enter(b, code, inputs, parent, stack, b.pair(again, b.leaf()))
}
function primitive(arity, fn) {
  return (b, payload, inputs, parent, stack) => {
    b.unleaf(payload)
    const xs = []
    for (let i = 0; i < arity; i++) {
      const [h, t] = b.unpair(inputs)
      xs.push(h)
      inputs = t
    }
    b.unleaf(inputs)
    return send(
      b,
      fn(b, ...xs).reduceRight((tail, x) => b.pair(x, tail), b.leaf()),
      parent,
      stack,
    )
  }
}

const dispatch = build(4, (b, node, inputs, parent, stack) => {
  const [tag, payload] = b.unpair(node)
  return cases(
    b,
    tag,
    [payload, inputs, parent, stack],
    [
      primitive(0, (b) => [b.leaf()]),
      primitive(1, (b, x) => b.unleaf(x)),
      primitive(2, (b, l, r) => [b.pair(l, r)]),
      primitive(1, (b, x) => b.unpair(x)),
      (b, p, xs, parent, stack) => {
        const [left, right] = b.unpair(p),
          [x, ctx] = b.unpair(xs)
        const [child, args] = b.match(
          x,
          [left, right, ctx],
          (b, l, r, c) => {
            b.forget(r)
            return [l, c]
          },
          (b, a, d, l, r, c) => {
            b.forget(l)
            return [r, b.pair(a, b.pair(d, c))]
          },
        )
        return enter(b, child, args, parent, stack)
      },
      (b, p, xs, parent, stack) => iterate(b, p, b.pair(b.leaf(), xs), parent, stack),
      enter,
      primitive(1, (b, x) => b.forget(x)),
    ],
  )
})

const finish = build(3, (b, edges, arrived, stack) => {
  b.unleaf(edges)
  const [nil, results] = ports(b, arrived, b.leaf())
  b.unleaf(nil)
  return b.match(
    stack,
    [results],
    (b, ys) => [b.leaf(), b.leaf(), ys, b.leaf(), b.leaf()],
    (b, frame, stack, ys) => {
      const [loop, parent] = b.unpair(frame)
      return b.match(loop, [ys, parent, stack], send, (b, body, nil, ys, parent, stack) => {
        b.unleaf(nil)
        const [tag, xs] = b.unpair(ys)
        return b.match(
          tag,
          [body, xs, parent, stack],
          (b, body, xs, p, s) => {
            b.forget(body)
            return send(b, xs, p, s)
          },
          (b, l, r, body, xs, p, s) => iterate(b, body, b.pair(b.pair(l, r), xs), p, s),
        )
      })
    },
  )
})

export const interpreter = build(2, (b, graph, input) => {
  const [start] = b.box('enter_region', frame, graph)
  const [nil, outputs, stack, raw] = b.loop([start, input, b.leaf(), b.one()], (b, tag, state, ys, stack, raw) => {
    endFlag(b, tag)
    const [q, s, e, values] = b.box('route', route, state, ys, raw)
    const [todo, later, edges, job] = b.box('ready', ready, q, s, e)
    return b.match(
      job,
      [todo, later, edges, values, stack],
      (b, q, s, e, vs, stack) => {
        blanks(b, q, s)
        return b.box('return', finish, e, vs, stack)
      },
      (b, id, node, q, s, e, vs, stack) => {
        const [i, j] = dupNat(b, id)
        const [rest, args] = ports(b, vs, i)
        const parent = b.tuple(j, q, s, e, rest)
        return b.box('execute', dispatch, node, args, parent, stack)
      },
    )
  })
  blanks(b, nil, stack, raw)
  return b.box('external_outputs', packOutputs, outputs)
})
