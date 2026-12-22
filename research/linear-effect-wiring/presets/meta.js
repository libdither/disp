import { build } from '../core/builder.js'
import { blanks, discard, reverse } from './common.js'
import { endFlag } from './arithmetic.js'
import { cases, dupNat, editAt, fold, mapList, num, sameNat } from './linear_lists.js'

// Scan destinations for boundary output zero, retaining the edge list.
const terminal = build(1, (b, edges) => {
  const [rev, id] = fold(b, edges, [b.leaf(), b.leaf()], (b, e, rev, id) => {
    const [src, dn, dp] = b.untuple(e, 3)
    const [source, dest, found] = b.match(
      dn,
      [dp, src, id],
      (b, dp, src, id) =>
        b.match(
          dp,
          [src, id],
          (b, src, id) => {
            b.unleaf(id)
            const [sn, sp] = b.unpair(src),
              [a, c] = dupNat(b, sn)
            return [b.pair(a, sp), b.one(), c]
          },
          (b, h, t, src, id) => [src, b.pair(b.leaf(), b.pair(h, t)), id],
        ),
      (b, h, t, p, s, i) => [s, b.pair(b.pair(h, t), p), i],
    )
    return [b.pair(b.pair(source, dest), rev), found]
  })
  return [reverse(b, rev), id]
})

function predecessor(b, x) {
  const [h, t] = b.unpair(x)
  b.unleaf(h)
  return t
}

// Prepare each switch arm before ordinary edge reversal. The terminal
// constructor is replaced in its own slot, so node addresses stay stable.
function prepareArm(forkEntry) {
  return build(1, (b, graph) => {
    const [nodes, wires, notes] = b.untuple(graph, 3)
    b.forget(notes)
    const [edges, id] = b.box('terminal', terminal, wires)
    const [index, emitter] = dupNat(b, id)
    const [code, kind] = editAt(b, nodes, predecessor(b, index), (b, node) => {
      const [kind, payload] = b.unpair(node)
      return [b.pair(num(b, forkEntry ? 3 : 1), payload), kind]
    })
    const [flag] = b.match(
      kind,
      [],
      (b) => [b.leaf()],
      (b, h, t) => {
        b.unleaf(h)
        return [t]
      },
    )
    const [orientation, mode] = dupNat(b, flag)
    const [rev, unusedId, unusedMode] = fold(b, edges, [b.leaf(), emitter, mode], (b, e, rev, id, mode) => {
      const [src, dn, dp] = b.untuple(e, 3),
        [sn, sp] = b.unpair(src)
      const [s, sTest] = dupNat(b, sn),
        [d, dTest] = dupNat(b, dn)
      const [i, j] = dupNat(b, id),
        [k, l] = dupNat(b, j)
      const [oldTag] = b.box('from_emitter', sameNat, sTest, i)
      const [toTag] = b.box('to_emitter', sameNat, dTest, k)
      const [m, nextMode] = dupNat(b, mode),
        [slot, nextId] = dupNat(b, l)
      const [edge] = cases(
        b,
        oldTag,
        [s, sp, d, dp, toTag, slot, m],
        [
          (b, s, p, d, q, hit, slot, m) => {
            const [from] = b.match(
              s,
              [p, slot],
              (b, p, id) => {
                if (!forkEntry) {
                  b.forget(id)
                  return [b.pair(b.leaf(), b.pair(b.leaf(), p))]
                }
                return b.match(
                  p,
                  [id],
                  (b, i) => [b.pair(i, b.leaf())],
                  (b, h, t, i) =>
                    b.match(
                      t,
                      [h, i],
                      (b, h, i) => [b.pair(i, b.pair(h, b.leaf()))],
                      (b, u, v, h, i) => {
                        discard(b, h, i)
                        return [b.pair(b.leaf(), b.pair(u, v))]
                      },
                    ),
                )
              },
              (b, h, t, p, id) => {
                b.forget(id)
                return [b.pair(b.pair(h, t), p)]
              },
            )
            const [to] = cases(
              b,
              hit,
              [d, q, m],
              [
                (b, d, q, m) =>
                  b.match(
                    d,
                    [q, m],
                    (b, q, m) =>
                      cases(
                        b,
                        m,
                        [q],
                        [
                          (b, q) => [b.pair(b.leaf(), predecessor(b, q))],
                          (b, q) => [b.pair(b.leaf(), b.pair(b.leaf(), q))],
                        ],
                      ),
                    (b, h, t, q, m) => {
                      b.forget(m)
                      return [b.pair(b.pair(h, t), q)]
                    },
                  ),
                (b, d, q, m) => {
                  discard(b, d, m)
                  return [b.pair(b.leaf(), q)]
                },
              ],
            )
            return [b.pair(from, to)]
          },
          (b, s, p, d, q, hit, slot, m) => {
            discard(b, hit, slot, m)
            // Pre-reverse this one edge so the common reversal preserves it.
            return [b.pair(b.pair(d, q), b.pair(s, p))]
          },
        ],
      )
      return [b.pair(edge, rev), nextId, nextMode]
    })
    discard(b, unusedId, unusedMode)
    return [b.tuple(code, reverse(b, rev), b.leaf()), orientation]
  })
}
const leftArm = prepareArm(false),
  rightArm = prepareArm(true)

const arms = build(1, (b, p) => {
  const [l, r] = b.unpair(p)
  const [a, swap] = b.box('leaf_arm', leftArm, l)
  const [c, other] = b.box('fork_arm', rightArm, r)
  b.forget(other)
  return cases(b, swap, [a, c], [(b, a, c) => [a, c], (b, a, c) => [c, a]])
})

const visit = (b, g, q) => b.pair(b.pair(b.leaf(), g), q)
const walk = (b, nodes, q) => b.pair(b.pair(b.one(), nodes), q)
const finish = (b, edges, q) => b.pair(b.pair(num(b, 2), edges), q)
const join = (b, kind, q) => b.pair(b.pair(num(b, 3), num(b, kind)), q)

function emit(b, q, values, kind, payload) {
  const [rev, s] = b.unpair(values)
  return [q, b.pair(b.pair(b.pair(num(b, kind), payload), rev), s)]
}

const step = build(3, (b, task, q, values) => {
  const [op, x] = b.unpair(task)
  return cases(
    b,
    op,
    [x, q, values],
    [
      (b, g, q, v) => {
        const [code, edges, notes] = b.untuple(g, 3)
        b.forget(notes)
        const flipped = mapList(b, edges, (b, e) => {
          const [from, to] = b.unpair(e)
          return b.pair(to, from)
        })
        return [walk(b, code, finish(b, flipped, q)), b.pair(b.leaf(), v)]
      },
      (b, nodes, q, v) =>
        b.match(
          nodes,
          [q, v],
          (b, q, v) => [q, v],
          (b, node, tail, q, v) => {
            const [tag, p] = b.unpair(node)
            const rest = walk(b, tail, q)
            return cases(
              b,
              tag,
              [p, rest, v],
              [
                ...[1, 0, 3, 2].map((kind) => (b, p, q, v) => emit(b, q, v, kind, p)),
                (b, p, q, v) => {
                  const [l, r] = b.box('invert_arms', arms, p)
                  return [visit(b, l, visit(b, r, join(b, 4, q))), v]
                },
                ...[5, 6].map((kind) => (b, p, q, v) => [visit(b, p, join(b, kind, q)), v]),
              ],
            )
          },
        ),
      (b, edges, q, v) => {
        const [rev, stack] = b.unpair(v)
        return [q, b.pair(b.tuple(reverse(b, rev), edges, b.leaf()), stack)]
      },
      (b, kind, q, v) => {
        for (let i = 0; i < 4; i++) kind = predecessor(b, kind)
        return cases(
          b,
          kind,
          [q, v],
          [
            (b, q, v) => {
              const [r, l, s] = b.untuple(v, 3)
              return emit(b, q, s, 4, b.pair(l, r))
            },
            ...[5, 6].map((kind) => (b, q, v) => {
              const [p, s] = b.unpair(v)
              return emit(b, q, s, kind, p)
            }),
          ],
        )
      },
    ],
  )
})

export const metaDagger = build(1, (b, g) => {
  const [nil, results] = b.loop([visit(b, g, b.leaf()), b.leaf()], (b, tag, q, v) => {
    endFlag(b, tag)
    return b.match(
      q,
      [v],
      (b, v) => [b.leaf(), b.leaf(), v],
      (b, task, q, v) => [b.one(), ...b.box('invert_task', step, task, q, v)],
    )
  })
  const [graph, end] = b.unpair(results)
  blanks(b, nil, end)
  return [graph]
})

export const audit = build(1, (b, g) => {
  const [nil, count] = b.loop([b.pair(g, b.leaf()), b.leaf()], (b, tag, stack, n) => {
    endFlag(b, tag)
    return b.match(
      stack,
      [n],
      (b, n) => [b.leaf(), b.leaf(), n],
      (b, g, s, n) => {
        const [nodes, rest] = b.unpair(g)
        b.forget(rest)
        const result = fold(b, nodes, [s, n], (b, node, s, n) => {
          const [tag, p] = b.unpair(node)
          const child = (b, g, s, n) => [b.pair(g, s), n]
          return cases(
            b,
            tag,
            [p, s, n],
            [
              ...Array(4).fill((b, p, s, n) => {
                b.unleaf(p)
                return [s, n]
              }),
              (b, p, s, n) => {
                const [l, r] = b.unpair(p)
                return [b.pair(l, b.pair(r, s)), n]
              },
              child,
              child,
              (b, p, s, n) => [s, b.pair(p, n)],
            ],
          )
        })
        return [b.one(), ...result]
      },
    )
  })
  b.unleaf(nil)
  return [count]
})
