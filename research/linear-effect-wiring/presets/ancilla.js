import { build } from '../core/builder.js'
import { dagger } from '../core/graph.js'
import { bit } from '../core/tree.js'
import { bits, bitVectors, preset } from './common.js'
import { cnot, toffoli } from './reversible.js'

export const copy = build(1, (b, x) => b.box('cnot', cnot, x, b.leaf()))
const compute = build(2, (b, x, y) => b.box('toffoli', toffoli, x, y, b.leaf()))
const bennett = build(2, (b, x, y) => {
  const [a, c, tmp] = b.box('compute', compute, x, y)
  const [scratch, out] = b.box('copy_bit', copy, tmp)
  return [...b.box('uncompute', dagger(compute), a, c, scratch), out]
})
export const ancilla = [
  preset(
    2,
    'copy_bit',
    'Copy a bit onto a blank.',
    copy,
    bits('x'),
    bits('x', 'copy'),
    bitVectors(1, (x) => [x, x]).reverse(),
  ),
  preset(
    2,
    'un_copy_bit',
    'Reclaim a matching copy.',
    dagger(copy),
    bits('x', 'copy'),
    bits('x'),
    [1, 0].map((x) => [[bit(x), bit(x)], [bit(x)]]),
  ),
  preset(
    2,
    'compute_copy_uncompute',
    'Keep the conjunction and reclaim the scratch bit.',
    bennett,
    bits('a', 'b'),
    bits('a', 'b', 'and'),
    bitVectors(2, (x, y) => [x, y, x & y]).reverse(),
  ),
]
