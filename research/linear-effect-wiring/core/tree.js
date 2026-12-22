export const LEAF = Object.freeze({ tag: 'Leaf' })
export const Fork = (l, r) => ({ tag: 'Fork', l, r })
export const pair = Fork
export function unpair(t) {
  if (t?.tag !== 'Fork') throw Error('Expected Fork')
  return [t.l, t.r]
}

export function treeEq(a, b) {
  const stack = [a, b]
  while (stack.length) {
    const y = stack.pop(),
      x = stack.pop()
    if (x === y) continue
    if (!x || x.tag !== y?.tag) return false
    if (x.tag === 'Fork') stack.push(x.l, y.l, x.r, y.r)
  }
  return true
}

function* preorder(t) {
  const stack = [t]
  while (stack.length) {
    const x = stack.pop()
    if (x?.tag === 'Fork') stack.push(x.r, x.l)
    else if (x?.tag !== 'Leaf') throw Error('Expected tree')
    yield x
  }
}

export function treeSize(t) {
  let n = 0
  for (const _ of preorder(t)) n++
  return n
}

export function treeDepth(t) {
  let depth = 0
  const stack = [[t, 0]]
  while (stack.length) {
    const [x, d] = stack.pop()
    depth = Math.max(d, depth)
    if (x.tag === 'Fork') stack.push([x.l, d + 1], [x.r, d + 1])
  }
  return depth
}

export function formatTree(t, limit = 8) {
  if (t.tag === 'Leaf') return 'Leaf'
  return limit ? `Fork(${formatTree(t.l, limit - 1)}, ${formatTree(t.r, limit - 1)})` : '…'
}

export function treeToBits(t) {
  let bits = ''
  for (const x of preorder(t)) bits += x.tag === 'Leaf' ? '0' : '1'
  return bits
}

export function bitsToTree(bits) {
  const stack = []
  for (let i = bits.length - 1; i >= 0; i--) {
    if (bits[i] === '0') stack.push(LEAF)
    else if (bits[i] === '1' && stack.length >= 2) stack.push(Fork(stack.pop(), stack.pop()))
    else throw Error('Invalid tree encoding')
  }
  if (stack.length !== 1) throw Error('Expected exactly one tree')
  return stack[0]
}

export function nat(n) {
  if (!Number.isSafeInteger(n) || n < 0) throw Error('Expected natural number')
  let t = LEAF
  while (n--) t = Fork(LEAF, t)
  return t
}

export function asNat(t) {
  let n = 0
  while (t?.tag === 'Fork' && t.l?.tag === 'Leaf') {
    t = t.r
    n++
  }
  if (t?.tag !== 'Leaf') throw Error('Expected Nat')
  return n
}

export function bit(n) {
  if (![0, 1, true, false].includes(n)) throw Error('Expected bit')
  return nat(Number(n))
}

export function asBit(t) {
  const n = asNat(t)
  if (n > 1) throw Error('Expected Bit')
  return n
}

// Most significant bit first. Odd widths put the extra bit on the right.
export function BitsN(width) {
  if (!Number.isSafeInteger(width) || width < 1) throw Error('Expected positive width')
  const split = Math.ceil(width / 2)
  const hi = width > 1 && BitsN(width - split),
    lo = width > 1 && BitsN(split)
  const shift = BigInt(split)
  return {
    encode(value) {
      const n = BigInt(value)
      if (n < 0n || n >= 1n << BigInt(width)) throw Error('Word out of range')
      return width === 1 ? bit(Number(n)) : Fork(hi.encode(n >> shift), lo.encode(BigInt.asUintN(split, n)))
    },
    decode(t) {
      if (width === 1) return asBit(t)
      const [a, b] = unpair(t)
      const n = (BigInt(hi.decode(a)) << shift) | BigInt(lo.decode(b))
      return width > 53 ? n : Number(n)
    },
  }
}
export const Bits4 = BitsN(4),
  U64 = BitsN(64)
export const list = (xs) => xs.reduceRight((tail, x) => Fork(x, tail), LEAF)
export function asList(t) {
  const xs = []
  while (t?.tag === 'Fork') {
    xs.push(t.l)
    t = t.r
  }
  if (t?.tag !== 'Leaf') throw Error('Expected List')
  return xs
}
export const Bit = { encode: bit, decode: asBit }
export const Nat = { encode: nat, decode: asNat }
export const List = { encode: list, decode: asList }
export const Pair = { encode: ([l, r]) => Fork(l, r), decode: unpair }

export const kinds = ['Leaf', 'Unleaf', 'Pair', 'Unpair', 'Switch', 'Loop', 'Box', 'Forget']

// Graph = ([(tag,payload)], ([((sn,sp),(dn,dp))], annotations)).
// Annotations are optional UTF-8 JSON, isolated from all execution and hashing.
const byte = BitsN(8)
export function graphToTree(g) {
  const { nodes, edges, ...info } = g
  const code = nodes.map(({ kind, leaf, fork, body, graph, ...extra }, i) => {
    if (kind === 'Box' && extra.name === '') delete extra.name
    if (Object.keys(extra).length) (info.nodeInfo ??= {})[i] = extra
    const payload =
      kind === 'Switch'
        ? Fork(graphToTree(leaf), graphToTree(fork))
        : kind === 'Loop'
          ? graphToTree(body)
          : kind === 'Box'
            ? graphToTree(graph)
            : LEAF
    return Fork(nat(kinds.indexOf(kind)), payload)
  })
  const wires = edges.map(({ sn, sp, dn, dp }) => Fork(Fork(nat(sn), nat(sp)), Fork(nat(dn), nat(dp))))
  const notes = Object.keys(info).length
    ? list(Array.from(new TextEncoder().encode(JSON.stringify(info)), byte.encode))
    : LEAF
  return Fork(list(code), Fork(list(wires), notes))
}

export function treeToGraph(t) {
  const [code, rest] = unpair(t),
    [wires, notes] = unpair(rest)
  const bytes = Uint8Array.from(asList(notes), byte.decode)
  const { nodeInfo, ...info } = bytes.length ? JSON.parse(new TextDecoder().decode(bytes)) : {}
  const nodes = asList(code).map((n, i) => {
    const [tag, p] = unpair(n),
      kind = kinds[asNat(tag)]
    if (!kind) throw Error('Unknown node tag')
    if (kind === 'Switch') return { kind, leaf: treeToGraph(p.l), fork: treeToGraph(p.r) }
    if (kind === 'Loop') return { kind, body: treeToGraph(p) }
    if (kind === 'Box') {
      const { name = '', meta } = nodeInfo?.[i] ?? {}
      return { kind, name, graph: treeToGraph(p), ...(meta === undefined ? {} : { meta }) }
    }
    if (p.tag !== 'Leaf') throw Error('Unexpected payload')
    return { kind }
  })
  const edges = asList(wires).map((e) => {
    const [s, d] = unpair(e)
    return { sn: asNat(s.l), sp: asNat(s.r), dn: asNat(d.l), dp: asNat(d.r) }
  })
  return { nodes, edges, ...info }
}
