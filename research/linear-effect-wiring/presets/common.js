import { build } from '../core/builder.js'
import { bit } from '../core/tree.js'

export const range = (n) => Array.from({ length: n }, (_, i) => i)
export const bitCases = (n) => range(1 << n).map((x) => range(n).map((i) => (x >> i) & 1))
export const bitVectors = (n, fn) => bitCases(n).map((xs) => [xs.map(bit), fn(...xs).map(bit)])

export function preset(category, id, description, graph, inputs, outputs, vectors, extra = {}) {
  const label = (pair) => pair[0],
    shape = (pair) => pair[1]
  return {
    category,
    id,
    name: id,
    description,
    inputs: inputs.map(([label, shape]) => ({ label, shape })),
    graph: {
      ...graph,
      name: id,
      inLabels: inputs.map(label),
      inShapes: inputs.map(shape),
      outLabels: outputs.map(label),
      outShapes: outputs.map(shape),
    },
    defaultInputs: vectors[0][0],
    vectors,
    ...extra,
  }
}

export const bits = (...names) => names.map((name) => [name, 'Bit'])
export const discard = (b, ...xs) => xs.forEach(b.forget)
export const blanks = (b, ...xs) => xs.forEach(b.unleaf)
export const reverseList = build(1, (b, x) => {
  const [empty, result] = b.loop([x, b.leaf()], (b, tag, x, acc) => {
    b.forget(tag)
    return b.match(
      x,
      [acc],
      (b, a) => [b.leaf(), b.leaf(), a],
      (b, h, t, a) => [b.one(), t, b.pair(h, a)],
    )
  })
  b.unleaf(empty)
  return [result]
})
export const reverse = (b, x) => b.box('reverse', reverseList, x)[0]
