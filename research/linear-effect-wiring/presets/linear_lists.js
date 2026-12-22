// Construction helpers. Each callback builds a finite region once.
import { build } from '../core/builder.js'
import { nat } from '../core/tree.js'
import { reverse } from './common.js'
import { endFlag, copyNat } from './arithmetic.js'

export const num = (b, n) => b.constant(nat(n))
export const dupNat = (b, x) => b.box('copy_nat', copyNat, x)
export function cases(b, tag, xs, branches) {
  if (branches.length === 1) {
    b.unleaf(tag)
    return branches[0](b, ...xs)
  }
  return b.match(tag, xs, branches[0], (b, h, t, ...ys) => {
    b.unleaf(h)
    return cases(b, t, ys, branches.slice(1))
  })
}
export function fold(b, list, state, step) {
  const [nil, ...result] = b.loop([list, ...state], (b, tag, list, ...xs) => {
    endFlag(b, tag)
    return b.match(
      list,
      xs,
      (b, ...ys) => [b.leaf(), b.leaf(), ...ys],
      (b, h, t, ...ys) => [b.one(), t, ...step(b, h, ...ys)],
    )
  })
  b.unleaf(nil)
  return result
}
export function mapList(b, xs, fn) {
  const [rev] = fold(b, xs, [b.leaf()], (b, x, acc) => [b.pair(fn(b, x), acc)])
  return reverse(b, rev)
}
export const prepend = (b, rev, tail) => fold(b, rev, [tail], (b, x, xs) => [b.pair(x, xs)])[0]

const split = build(2, (b, xs, index) => {
  const [zero, prefix, tail] = b.loop([index, b.leaf(), xs], (b, tag, i, rev, rest) => {
    endFlag(b, tag)
    return b.match(
      i,
      [rev, rest],
      (b, r, t) => [b.leaf(), b.leaf(), r, t],
      (b, h, i, r, t) => {
        b.unleaf(h)
        const [x, xs] = b.unpair(t)
        return [b.one(), i, b.pair(x, r), xs]
      },
    )
  })
  b.unleaf(zero)
  return [prefix, tail]
})
export function editAt(b, xs, index, fn) {
  const [rev, rest] = b.box('split_at', split, xs, index)
  const [x, tail] = b.unpair(rest)
  const [y, ...more] = fn(b, x)
  return [prepend(b, rev, b.pair(y, tail)), ...more]
}

export const sameNat = build(2, (b, x, y) => {
  const [zero, result] = b.loop([x, y], (b, tag, x, y) => {
    endFlag(b, tag)
    return b.match(
      x,
      [y],
      (b, y) =>
        b.match(
          y,
          [],
          (b) => [b.leaf(), b.leaf(), b.one()],
          (b, h, t) => {
            b.unleaf(h)
            b.forget(t)
            return [b.leaf(), b.leaf(), b.leaf()]
          },
        ),
      (b, h, x, y) => {
        b.unleaf(h)
        return b.match(
          y,
          [x],
          (b, x) => {
            b.forget(x)
            return [b.leaf(), b.leaf(), b.leaf()]
          },
          (b, h, y, x) => {
            b.unleaf(h)
            return [b.one(), x, y]
          },
        )
      },
    )
  })
  b.unleaf(zero)
  return [result]
})

// Select entries by the first Nat of an endpoint, preserving the others.
// For a matching ((node,port),payload), return just (port,payload).
function partition(byPort) {
  return build(2, (b, xs, id) => {
    const [rest, found, key] = fold(b, xs, [b.leaf(), b.leaf(), id], (b, entry, rest, found, key) => {
      const [address, value] = b.unpair(entry)
      const [n, payload] = byPort ? [address, value] : splitAddress(b, address, value)
      const [a, c] = dupNat(b, n),
        [i, j] = dupNat(b, key)
      const [hit] = b.box('nat_eq', sameNat, a, i)
      return [
        ...cases(
          b,
          hit,
          [c, payload, rest, found],
          [
            (b, n, x, r, f) => {
              const item = byPort ? b.pair(n, x) : joinAddress(b, n, x)
              return [b.pair(item, r), f]
            },
            (b, n, x, r, f) => {
              b.forget(n)
              return [r, b.pair(x, f)]
            },
          ],
        ),
        j,
      ]
    })
    b.forget(key)
    return [rest, found]
  })
}
function splitAddress(b, address, value) {
  const [n, p] = b.unpair(address)
  return [n, b.pair(p, value)]
}
function joinAddress(b, n, x) {
  const [p, v] = b.unpair(x)
  return b.pair(b.pair(n, p), v)
}
export const byNode = partition(false)
const byIndex = partition(true)

export const ordered = build(1, (b, entries) => {
  const [nil, count, rev] = b.loop([entries, b.leaf(), b.leaf()], (b, tag, entries, i, rev) => {
    endFlag(b, tag)
    return b.match(
      entries,
      [i, rev],
      (b, i, r) => [b.leaf(), b.leaf(), i, r],
      (b, h, t, i, r) => {
        const [j, k] = dupNat(b, i)
        const [rest, found] = b.box('by_port', byIndex, b.pair(h, t), j)
        const [x, nil] = b.unpair(found)
        b.unleaf(nil)
        return [b.one(), rest, b.pair(b.leaf(), k), b.pair(x, r)]
      },
    )
  })
  b.unleaf(nil)
  b.forget(count)
  return [reverse(b, rev)]
})
