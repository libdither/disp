import { build } from '../core/builder.js'
import { evaluate } from '../core/eval.js'
import { Bits4, U64, Fork, unpair } from '../core/tree.js'
import { and } from './arithmetic.js'
import { cnot, fredkin, pack, unpack, wordPairs } from './reversible.js'
import { copy } from './ancilla.js'
import { preset, range } from './common.js'

const dup = (b, x) => b.box('copy_bit', copy, x)
const both = (b, x, y) => b.box('and', and, x, y)[0]
const xor = build(
  2,
  (b, x, y) => {
    const [old, sum] = b.box('cnot', cnot, x, y)
    b.forget(old)
    return [sum]
  },
  { outShapes: ['Bit'] },
)
const plus = (b, x, y) => b.box('xor', xor, x, y)[0]

const half = build(
  2,
  (b, x, y) => {
    const [a, c] = dup(b, x),
      [d, e] = dup(b, y)
    return [plus(b, a, d), both(b, c, e)]
  },
  { outShapes: ['Bit', 'Bit'] },
)
const full = build(
  3,
  (b, x, y, cin) => {
    const [p, g] = b.box('half_adder', half, x, y)
    const [s, h] = b.box('half_adder', half, p, cin)
    return [s, plus(b, g, h)]
  },
  { outShapes: ['Bit', 'Bit'] },
)

function ripple(width, shape) {
  return build(
    2,
    (b, x, y) => {
      const a = unpack(b, x, width),
        c = unpack(b, y, width)
      let carry = b.leaf()
      const sum = a.map((u, i) => {
        const [s, next] = b.box('full_adder', full, u, c[i], carry)
        carry = next
        return s
      })
      b.forget(carry)
      return [pack(b, sum)]
    },
    { outShapes: [shape] },
  )
}

// Carry lookahead. Generate and propagated-generate are mutually exclusive.
export const parallel = build(
  2,
  (b, x, y) => {
    const a = unpack(b, x, 4),
      c = unpack(b, y, 4)
    const p = [],
      g = []
    for (let i = 0; i < 4; i++) {
      const [u, v] = b.box('generate_propagate', half, a[i], c[i])
      p.push(u)
      g.push(v)
    }
    function take(xs, i) {
      const [v, rest] = dup(b, xs[i])
      xs[i] = rest
      return v
    }
    function reduce(xs, op) {
      if (xs.length === 1) return xs[0]
      const mid = xs.length >> 1
      return op(b, reduce(xs.slice(0, mid), op), reduce(xs.slice(mid), op))
    }
    const sum = range(4).map((i) => {
      if (!i) return take(p, i)
      const terms = range(i).map((j) =>
        reduce([take(g, j), ...range(i - j - 1).map((k) => take(p, j + k + 1))], both),
      )
      return plus(b, take(p, i), reduce(terms, plus))
    })
    ;[...p, ...g].forEach(b.forget)
    return [pack(b, sum)]
  },
  { outShapes: ['Bits4'] },
)

// Compare from the low end. A differing higher bit replaces the decision.
const compare = build(2, (b, x, y) => {
  const a = unpack(b, x, 4),
    c = unpack(b, y, 4)
  let greater = b.leaf()
  for (let i = 0; i < 4; i++) {
    const [u, v] = dup(b, a[i]),
      [m, n] = dup(b, c[i])
    a[i] = u
    c[i] = m
    const [value, test] = dup(b, v)
    const different = plus(b, test, n)
    const [flag, result, old] = b.box('select', fredkin, different, greater, value)
    b.forget(flag)
    b.forget(old)
    greater = result
  }
  return [pack(b, a), pack(b, c), greater]
})
const wordSwap = { ...fredkin, outShapes: ['Bit', 'Bits4', 'Bits4'] }
const swapIfGt = build(2, (b, x, y) => {
  const [a, c, gt] = b.box('greater', compare, x, y)
  const [flag, l, r] = b.box('swap_if', wordSwap, gt, a, c)
  b.forget(flag)
  return [l, r]
})
const load = build(1, (b, ram) => b.unpair(ram).flatMap(b.unpair))
const store = build(4, (b, a, c, d, e) => [b.pair(b.pair(a, c), b.pair(d, e))])
const sort = build(1, (b, ram) => {
  const slots = b.box('mem_load', load, ram)
  for (const [i, j] of [
    [0, 1],
    [2, 3],
    [0, 2],
    [1, 3],
    [1, 2],
  ]) {
    ;[slots[i], slots[j]] = b.box('mem_swap_if_gt', swapIfGt, slots[i], slots[j])
  }
  return b.box('mem_store', store, ...slots)
})
export function encodeRam(xs) {
  const [a, c, d, e] = Array.from(xs).map(Bits4.encode)
  return Fork(Fork(a, c), Fork(d, e))
}
export const decodeRam = (t) => unpair(t).flatMap(unpair).map(Bits4.decode)
const ramShape = 'StaticPair(StaticPair(Bits4,Bits4),StaticPair(Bits4,Bits4))'

function device(id, description, spec, inputs, outputs, vectors, override) {
  const g = build(inputs.length, (b, ...xs) => b.box(id, spec, ...xs))
  return preset(4, id, description, g, inputs, outputs, vectors, {
    override: { name: id, graph: spec, testInputs: vectors.map(([xs]) => xs), ...override },
  })
}

const words = [
  [42n, 99n],
  [0n, 0n],
  [2n ** 64n - 1n, 1n],
  [2n ** 63n, 2n ** 63n],
  [0xabcdeffedcba1234n, 0x123456789abcdef0n],
  ...range(64).map((i) => [(1n << BigInt(i)) - 1n, 1n]),
]
const layouts = [
  [9, 2, 14, 4],
  [0, 0, 0, 0],
  [1, 2, 3, 4],
  [15, 12, 12, 0],
  ...range(16).map((n) => range(4).map((i) => (n >> i) & 1)),
]
export const hardware = [
  device(
    'u64_add',
    'Add two 64-bit registers with a ripple of 64 full adders.',
    ripple(64, 'U64'),
    [
      ['a', 'U64'],
      ['b', 'U64'],
    ],
    [['sum', 'U64']],
    words.map(([a, c]) => [[a, c].map(U64.encode), [U64.encode((a + c) % (1n << 64n))]]),
    {
      label: 'Native add',
      costLabel: '1 word add',
      fn: ([x, y]) => [U64.encode(BigInt.asUintN(64, U64.decode(x) + U64.decode(y)))],
    },
  ),
  device(
    'ripple_vs_parallel_adder',
    'Compare ripple carry with parallel carry lookahead.',
    ripple(4, 'Bits4'),
    [
      ['a', 'Bits4'],
      ['b', 'Bits4'],
    ],
    [['sum', 'Bits4']],
    wordPairs.map(([a, c]) => [[a, c].map(Bits4.encode), [Bits4.encode((a + c) % 16)]]).reverse(),
    {
      label: 'Carry lookahead',
      costLabel: 'Parallel carry terms',
      alternate: parallel,
      fn: (xs) => {
        const result = evaluate(parallel, xs, { recordSnapshots: false })
        if (!result.ok) throw Error(result.error)
        return result.outputs
      },
    },
  ),
  device(
    'linear_ram_sort',
    'Sort four 4-bit cells with five compare-exchanges.',
    sort,
    [['ram', ramShape]],
    [['sorted', ramShape]],
    layouts.map((xs) => [[encodeRam(xs)], [encodeRam([...xs].sort((a, c) => a - c))]]),
    {
      label: 'Flat RAM',
      costLabel: 'Typed array sort',
      fn: ([ram]) => [encodeRam(Uint8Array.from(decodeRam(ram)).sort())],
    },
  ),
]
