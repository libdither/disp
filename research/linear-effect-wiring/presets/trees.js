import { build } from '../core/builder.js'
import { dagger } from '../core/graph.js'
import { bit, nat, LEAF, Fork, treeEq, treeSize } from '../core/tree.js'
import { blanks, discard, preset } from './common.js'
import { not, cnot } from './reversible.js'
import { endFlag } from './arithmetic.js'

// A continuation carries (direction, nonempty stack). The empty stack
// corresponds to the external boundary, entering down and returning up.
const enter = build(2, (b, tag, x) =>
  b.match(
    tag,
    [x],
    (b, x) => [b.leaf(), b.leaf(), x],
    (b, dir, stack, x) => [b.pair(...b.unpair(stack)), dir, x],
  ),
)

// Down: distinguish a leaf from a fork. Up: pop a frame and inspect
// which child just returned. In either case expose two control bits.
const expose = build(3, (b, stack, dir, x) =>
  b.match(
    dir,
    [stack, x],
    (b, s, x) => {
      const [flag, payload] = b.match(
        x,
        [],
        (b) => [b.leaf(), b.leaf()],
        (b, l, r) => [b.one(), b.pair(l, r)],
      )
      return [b.leaf(), flag, payload, s]
    },
    (b, l, r, s, x) => {
      const [frame, tail] = b.unpair(s)
      const [side, sibling] = b.unpair(frame)
      const [flag, payload] = b.match(
        side,
        [x, sibling],
        (b, x, y) => [b.leaf(), b.pair(y, x)],
        (b, l, r, x, y) => [b.pair(l, r), b.pair(x, y)],
      )
      return [b.pair(l, r), flag, payload, tail]
    },
  ),
)

// Boundary states are interchanged by reversing the traversal. A frame
// pushed while descending always stores the other child on the right.
const push = build(4, (b, dir, side, payload, s) =>
  b.match(
    dir,
    [side, payload, s],
    (b, side, payload, s) => {
      const [x] = b.match(
        side,
        [payload],
        (b, blank) => {
          b.unleaf(blank)
          return [b.leaf()]
        },
        (b, l, r, p) => {
          blanks(b, l, r)
          return [b.pair(...b.unpair(p))]
        },
      )
      return [b.one(), x, s]
    },
    (b, l, r, side, payload, s) => {
      blanks(b, l, r)
      const [x, y] = b.unpair(payload)
      return [b.leaf(), x, b.pair(b.pair(side, y), s)]
    },
  ),
)

export const mirror = build(1, (b, t) =>
  b.loop([t], (b, tag, t) => {
    const state = b.box('enter', enter, tag, t)
    const [dir, side, payload, rest] = b.box('expose', expose, ...state)
    // 00 -> 00, 01 -> 10, 10 -> 11, 11 -> 01.
    const [flag, action] = b.box('cnot', cnot, dir, side)
    const [next, x, s] = b.box('push', push, action, flag, payload, rest)
    // Exit expects a zero direction at the boundary only.
    const [stack, exitDir] = b.match(
      s,
      [next],
      (b, d) => [b.leaf(), ...b.box('not', not, d)],
      (b, h, t, d) => [b.pair(h, t), d],
    )
    return b.box('exit', dagger(enter), stack, exitDir, x)
  }),
)

const size = build(1, (b, t) => {
  const [empty, n] = b.loop([b.pair(t, b.leaf()), b.leaf()], (b, tag, todo, n) => {
    endFlag(b, tag)
    return b.match(
      todo,
      [n],
      (b, n) => [b.leaf(), b.leaf(), n],
      (b, x, rest, n) => {
        const [stack] = b.match(
          x,
          [rest],
          (b, s) => [s],
          (b, l, r, s) => [b.pair(l, b.pair(r, s))],
        )
        return [b.one(), stack, b.pair(b.leaf(), n)]
      },
    )
  })
  b.unleaf(empty)
  return [n]
})

// First emit reversed prefix bits, then reduce them on two linear stacks.
export const copyTree = build(1, (b, t) => {
  const [empty, code] = b.loop([b.pair(t, b.leaf()), b.leaf()], (b, tag, todo, acc) => {
    endFlag(b, tag)
    return b.match(
      todo,
      [acc],
      (b, a) => [b.leaf(), b.leaf(), a],
      (b, x, s, a) =>
        b.match(
          x,
          [s, a],
          (b, s, a) => [b.one(), s, b.pair(b.leaf(), a)],
          (b, l, r, s, a) => [b.one(), b.pair(l, b.pair(r, s)), b.pair(b.one(), a)],
        ),
    )
  })
  function join(b, s) {
    const [l, r, rest] = b.untuple(s, 3)
    return b.pair(b.pair(l, r), rest)
  }
  const [zero, x, y] = b.loop([code, empty, b.leaf()], (b, tag, code, x, y) => {
    endFlag(b, tag)
    return b.match(
      code,
      [x, y],
      (b, x, y) => [b.leaf(), b.leaf(), x, y],
      (b, h, t, x, y) =>
        b.match(
          h,
          [t, x, y],
          (b, t, x, y) => [b.one(), t, b.pair(b.leaf(), x), b.pair(b.leaf(), y)],
          (b, l, r, t, x, y) => {
            blanks(b, l, r)
            return [b.one(), t, join(b, x), join(b, y)]
          },
        ),
    )
  })
  const [a, s] = b.unpair(x),
    [c, u] = b.unpair(y)
  blanks(b, zero, s, u)
  return [a, c]
})

export const equal = build(2, (b, x, y) => {
  function mismatch(b, ...xs) {
    discard(b, ...xs)
    return [b.leaf(), b.leaf(), b.leaf()]
  }
  const [empty, eq] = b.loop([b.pair(b.pair(x, y), b.leaf()), b.leaf()], (b, tag, stack, blank) => {
    endFlag(b, tag)
    b.unleaf(blank)
    return b.match(
      stack,
      [],
      (b) => [b.leaf(), b.leaf(), b.one()],
      (b, h, s) => {
        const [x, y] = b.unpair(h)
        return b.match(
          x,
          [y, s],
          (b, y, s) => b.match(y, [s], (b, s) => [b.one(), s, b.leaf()], mismatch),
          (b, l, r, y, s) =>
            b.match(y, [l, r, s], mismatch, (b, a, c, l, r, s) => [
              b.one(),
              b.pair(b.pair(a, l), b.pair(b.pair(c, r), s)),
              b.leaf(),
            ]),
        )
      },
    )
  })
  b.unleaf(empty)
  return [eq]
})
const keepEqual = build(2, (b, x, y) => {
  const [a, l] = b.box('copy_tree', copyTree, x),
    [c, r] = b.box('copy_tree', copyTree, y)
  return [a, c, ...b.box('equal', equal, l, r)]
})

const asymmetric = Fork(Fork(LEAF, LEAF), Fork(LEAF, Fork(LEAF, LEAF)))
const samples = [asymmetric, nat(3), LEAF, bit(1), Fork(nat(2), bit(1)), Fork(Fork(nat(3), nat(2)), nat(4))]
const reflect = (t) => (t === LEAF ? LEAF : Fork(reflect(t.r), reflect(t.l)))
const tree = [['t', 'Tree']],
  pair = [
    ['a', 'Tree'],
    ['b', 'Tree'],
  ]
export const trees = [
  preset(
    5,
    'tree_mirror',
    'Walk a reversible zipper, visiting the right child second and rebuilding it on the left.',
    mirror,
    tree,
    tree,
    samples.map((t) => [[t], [reflect(t)]]),
  ),
  preset(
    5,
    'tree_size',
    'Count nodes with an explicit stack.',
    size,
    tree,
    [['size', 'Nat']],
    samples.map((t) => [[t], [nat(treeSize(t))]]),
  ),
  preset(
    5,
    'tree_eq',
    'Compare two traversals while retaining the original trees.',
    keepEqual,
    pair,
    [...pair, ['equal', 'Bit']],
    samples.flatMap((x) =>
      samples.map((y) => [
        [x, y],
        [x, y, bit(treeEq(x, y))],
      ]),
    ),
  ),
]
