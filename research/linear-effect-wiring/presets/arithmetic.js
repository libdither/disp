import { build } from '../core/builder.js'
import { nat } from '../core/tree.js'
import { bits, bitVectors, blanks, preset, range } from './common.js'
import { fredkin } from './reversible.js'

export const and = build(
  2,
  (b, x, y) => {
    const [cond, result] = b.match(
      x,
      [y],
      (b, y) => {
        b.forget(y)
        return [b.leaf(), b.leaf()]
      },
      (b, l, r, y) => [b.pair(l, r), y],
    )
    b.forget(cond)
    return [result]
  },
  { outShapes: ['Bit'] },
)

const select = build(3, (b, c, x, y) => {
  const [tag, value, unused] = b.box('fredkin', fredkin, c, x, y)
  b.forget(tag)
  b.forget(unused)
  return [value]
})

export function endFlag(b, tag) {
  b.match(
    tag,
    [],
    () => [],
    (b, l, r) => {
      blanks(b, l, r)
      return []
    },
  )
}

export const add = build(
  2,
  (b, a, y) => {
    const [zero, sum] = b.loop([a, y], (b, tag, x, y) => {
      endFlag(b, tag)
      return b.match(
        x,
        [y],
        (b, y) => [b.leaf(), b.leaf(), y],
        (b, h, t, y) => {
          b.forget(h)
          return [b.one(), t, b.pair(b.leaf(), y)]
        },
      )
    })
    b.unleaf(zero)
    return [sum]
  },
  { outShapes: ['Nat'] },
)

export const copyNat = build(1, (b, x) => {
  const [zero, a, c] = b.loop([x, b.leaf(), b.leaf()], (b, tag, x, a, c) => {
    endFlag(b, tag)
    return b.match(
      x,
      [a, c],
      (b, a, c) => [b.leaf(), b.leaf(), a, c],
      (b, h, t, a, c) => [b.one(), t, b.pair(h, a), b.pair(b.leaf(), c)],
    )
  })
  b.unleaf(zero)
  return [a, c]
})

const fib = build(1, (b, n) => {
  const [zero, result, unused] = b.loop([n, b.leaf(), b.one()], (b, tag, n, a, c) => {
    endFlag(b, tag)
    return b.match(
      n,
      [a, c],
      (b, a, c) => [b.leaf(), b.leaf(), a, c],
      (b, h, t, a, c) => {
        b.unleaf(h)
        const [next, copy] = b.box('copy_nat', copyNat, c)
        return [b.one(), t, next, ...b.box('nat_add', add, a, copy)]
      },
    )
  })
  b.unleaf(zero)
  b.forget(unused)
  return [result]
})

export const arithmetic = [
  preset(
    3,
    'and_gate',
    'Keep the second bit only if the first is set.',
    and,
    bits('a', 'b'),
    bits('and'),
    bitVectors(2, (x, y) => [x & y]),
  ),
  preset(
    3,
    'if_select',
    'Erase the control and the unused branch.',
    select,
    bits('cond', 'a', 'b'),
    bits('selected'),
    bitVectors(3, (x, a, c) => [x ? c : a]),
  ),
  preset(
    3,
    'nat_add',
    'Transfer each successor to the second number, erasing one blank.',
    add,
    [
      ['a', 'Nat'],
      ['b', 'Nat'],
    ],
    [['sum', 'Nat']],
    [
      [3, 5],
      [0, 0],
      [0, 6],
      [7, 0],
      [12, 13],
    ].map(([a, b]) => [[nat(a), nat(b)], [nat(a + b)]]),
  ),
  preset(
    3,
    'fib_loop',
    'Advance a pair of consecutive Fibonacci numbers.',
    fib,
    [['n', 'Nat']],
    [['fib', 'Nat']],
    range(11)
      .map((i) => [[nat(i)], [nat([0, 1, 1, 2, 3, 5, 8, 13, 21, 34, 55][i])]])
      .reverse(),
  ),
]
