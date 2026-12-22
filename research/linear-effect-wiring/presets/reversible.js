import { build } from '../core/builder.js'
import { Bits4 } from '../core/tree.js'
import { bits, bitVectors, blanks, preset, range } from './common.js'

const typed = (n, fn) => build(n, fn, { outShapes: Array(n).fill('Bit') })
export const not = typed(1, (b, x) =>
  b.match(
    x,
    [],
    (b) => [b.one()],
    (b, l, r) => {
      blanks(b, l, r)
      return [b.leaf()]
    },
  ),
)
export const swap = build(2, (b, x, y) => [y, x])
function controlled(name, g, n) {
  return typed(n, (b, c, ...xs) =>
    b.match(
      c,
      xs,
      (b, ...ys) => [b.leaf(), ...ys],
      (b, l, r, ...ys) => [b.pair(l, r), ...b.box(name, g, ...ys)],
    ),
  )
}
export const cnot = controlled('not', not, 2)
export const toffoli = controlled('cnot', cnot, 3)
export const fredkin = controlled('swap', swap, 3)

export function unpack(b, x, n) {
  if (n === 1) return [x]
  const [hi, lo] = b.unpair(x)
  return [...unpack(b, lo, n / 2), ...unpack(b, hi, n / 2)]
}
export function pack(b, xs) {
  if (xs.length === 1) return xs[0]
  const m = xs.length / 2
  return b.pair(pack(b, xs.slice(m)), pack(b, xs.slice(0, m)))
}

// Ripple the majority into the first register, then restore it while summing.
const majority = typed(3, (b, a, y, c) => {
  ;[a, y] = b.box('cnot', cnot, a, y)
  ;[a, c] = b.box('cnot', cnot, a, c)
  ;[y, c, a] = b.box('toffoli', toffoli, y, c, a)
  return [a, y, c]
})
const unmajoritySum = typed(3, (b, a, y, c) => {
  ;[y, c, a] = b.box('toffoli', toffoli, y, c, a)
  ;[a, c] = b.box('cnot', cnot, a, c)
  ;[c, y] = b.box('cnot', cnot, c, y)
  return [a, y, c]
})
export const adder = build(
  2,
  (b, x, y) => {
    const a = [b.leaf(), ...unpack(b, x, 4)],
      s = unpack(b, y, 4)
    for (let i = 0; i < 4; i++) {
      ;[a[i + 1], s[i], a[i]] = b.box('full_adder_carry', majority, a[i + 1], s[i], a[i])
    }
    for (let i = 3; i >= 0; i--) {
      ;[a[i + 1], s[i], a[i]] = b.box('full_adder_sum', unmajoritySum, a[i + 1], s[i], a[i])
    }
    b.unleaf(a.shift())
    return [pack(b, a), pack(b, s)]
  },
  { outShapes: ['Bits4', 'Bits4'] },
)

const gates = [
  ['not', 'Flip a bit.', not, ['x'], (x) => [1 - x]],
  ['swap_wires', 'Cross two wires without gates.', swap, ['a', 'b'], (a, b) => [b, a]],
  ['cnot', 'Flip the target when the control is set.', cnot, ['ctrl', 'target'], (c, x) => [c, x ^ c]],
  [
    'toffoli',
    'Flip the target when both controls are set.',
    toffoli,
    ['a', 'b', 'target'],
    (a, b, x) => [a, b, x ^ (a & b)],
  ],
  [
    'fredkin',
    'Conditionally cross the last two wires.',
    fredkin,
    ['ctrl', 'a', 'b'],
    (c, a, b) => (c ? [c, b, a] : [c, a, b]),
  ],
]
export const wordPairs = range(16).flatMap((a) => range(16).map((b) => [a, b]))
const words = [
  ['a', 'Bits4'],
  ['b', 'Bits4'],
]
export const reversible = [
  ...gates.map(([id, desc, g, names, f]) =>
    preset(1, id, desc, g, bits(...names), bits(...names), bitVectors(names.length, f).reverse()),
  ),
  preset(
    1,
    'reversible_adder_4bit',
    'Ripple a carry forward, then uncompute it while writing the sum.',
    adder,
    words,
    [words[0], ['sum', 'Bits4']],
    wordPairs.map(([a, b]) => [[a, b].map(Bits4.encode), [a, (a + b) % 16].map(Bits4.encode)]).reverse(),
  ),
]
