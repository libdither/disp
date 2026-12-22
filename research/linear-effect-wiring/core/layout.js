import { arity, nodeArity } from './graph.js'

export const portKey = (side, id, p) => [side, id, p].join(':')
export const positionKey = (path, id) => path + '/' + id

export function curve(a, b, dir = 1) {
  const dx = dir * Math.max(40, Math.abs(b.x - a.x) * 0.48)
  return `M${a.x} ${a.y} C${a.x + dx} ${a.y} ${b.x - dx} ${b.y} ${b.x} ${b.y}`
}

function layers(g) {
  const next = Array.from({ length: g.nodes.length + 1 }, () => [])
  const waiting = next.map(() => 0)
  const level = next.map(() => 0)
  for (const { sn, dn } of g.edges) {
    if (sn && dn && next[sn] && next[dn]) {
      next[sn].push(dn)
      waiting[dn]++
    }
  }
  const queue = waiting.flatMap((n, id) => (id && !n ? [id] : []))
  for (const id of queue) {
    for (const dest of next[id]) {
      level[dest] = Math.max(level[dest], level[id] + 1)
      if (!--waiting[dest]) queue.push(dest)
    }
  }
  return level
}

function dimensions(n, ins, outs) {
  const pins = 36 * Math.max(ins, outs) + 16
  if (n.kind === 'Switch') return [230, Math.max(190, pins)]
  if (n.kind === 'Loop') return [190, Math.max(130, pins)]
  if (n.kind === 'Box')
    return [
      Math.max(n.graph.nodes.length > 16 ? 192 : 156, Math.min(306, (n.name?.length || 0) * 10 + 66)),
      Math.max(112, pins),
    ]
  return [126, Math.max(76, pins)]
}

export function layout(
  g,
  posOverrides = new Map(),
  path = 'root',
  reversed = false,
  previous = null,
  gap = 116,
) {
  const [inputs, outputs] = arity(g)
  const level = layers(g)
  const columns = []
  const nodes = g.nodes.map((n, i) => {
    const id = i + 1
    const [ins, outs] = nodeArity(n)
    const [w, h] = dimensions(n, ins, outs)
    const box = { id, ins, outs, w, h, top: n.kind === 'Loop' ? 58 : 0 }
    ;(columns[level[id]] ??= []).push(box)
    return box
  })
  const pins = new Map()
  let x = 94 + gap
  for (const col of columns) {
    const width = Math.max(...col.map((b) => b.w))
    let y = -(col.reduce((sum, b) => sum + b.h + b.top + 42, 0) - 42) / 2
    for (const b of col) {
      y += b.top
      b.x = x + (width - b.w) / 2
      b.y = y
      y += b.h + 42
    }
    x += width + gap
  }
  const right = previous?.right ?? (columns.length ? x : 478)
  const mirror = (v) => (reversed ? right + 94 - v : v)
  function pin(side, id, p, x, y) {
    const key = portKey(side, id, p)
    pins.set(key, { key, side, id, p, x, y })
  }
  for (const b of nodes) {
    b.x = mirror(b.x + (reversed ? b.w : 0))
    const old = previous?.nodes[b.id - 1]
    Object.assign(b, old ? { x: old.x, y: old.y } : posOverrides.get(positionKey(path, b.id)))
    for (const [side, count] of [
      ['s', b.outs],
      ['d', b.ins],
    ]) {
      for (let i = 0; i < count; i++)
        pin(
          side,
          b.id,
          i,
          b.x + ((side === 's') !== reversed ? b.w : 0),
          b.y + (b.h + (2 * i + 1 - count) * 36) / 2,
        )
    }
    if (b.top) {
      const a = reversed ? b.x + 26 : b.x + b.w - 26
      const z = 2 * b.x + b.w - a
      b.arc = `M${a} ${b.y} C${a} ${b.y - 66} ${z} ${b.y - 66} ${z} ${b.y}`
    }
  }
  for (const [side, count] of [
    ['s', inputs],
    ['d', outputs],
  ]) {
    for (let i = 0; i < count; i++)
      pin(side, 0, i, mirror(side === 's' ? 94 : right), (i - (count - 1) / 2) * 78)
  }
  const minY = Math.min(-Math.max(inputs, outputs) * 39, ...nodes.map((b) => b.y - b.top))
  const maxY = Math.max(Math.max(inputs, outputs) * 39, ...nodes.map((b) => b.y + b.h))
  let top = minY,
    bottom = maxY
  const edges = g.edges.map(({ sn, sp, dn, dp }, i) => {
    const a = pins.get(portKey('s', sn, sp)),
      b = pins.get(portKey('d', dn, dp))
    if (!a || !b) return null
    const from = sn ? level[sn] : -1,
      to = dn ? level[dn] : columns.length
    const dir = reversed ? -1 : 1
    let d = curve(a, b, dir)
    if (to - from > 1 && (b.x - a.x) * dir > 160) {
      const lane = a.y + b.y < 0 ? (top -= 38) : (bottom += 38)
      const u = a.x + dir * 46,
        v = b.x - dir * 46
      d = `M${a.x} ${a.y} C${u} ${a.y} ${u} ${lane} ${u + dir * 28} ${lane} H${v - dir * 28} C${v} ${lane} ${v} ${b.y} ${b.x} ${b.y}`
    }
    return { a, b, d, i }
  })
  const left = Math.min(0, ...nodes.map((b) => b.x - 20))
  const end = Math.max(right + 94, ...nodes.map((b) => b.x + b.w + 20))
  return { nodes, edges, pins, left, right, top: top - 26, width: end - left, height: bottom - top + 52 }
}

// Snap to the nearest clear row at the drop position, including room for loop arcs.
export function freePosition(layout, b, pos) {
  const x = Math.max(136, Math.min(layout.right - 42 - b.w, pos.x - b.w / 2))
  const y = pos.y - b.h / 2,
    gap = 36
  const other = layout.nodes.filter((n) => n.id !== b.id && x < n.x + n.w + gap && x + b.w + gap > n.x)
  const rows = [y, ...other.flatMap((n) => [n.y - n.top - gap - b.h, n.y + n.h + gap + b.top])]
  const best = rows
    .sort((a, b) => Math.abs(a - y) - Math.abs(b - y))
    .find((row) => other.every((n) => row + b.h + gap <= n.y - n.top || row - b.top - gap >= n.y + n.h))
  return { x, y: best }
}
