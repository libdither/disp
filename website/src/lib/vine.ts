// The vine that carries the nav's sprout from one tab to the next: a stem that sways to either
// side of the straight line between two points, with a leaf at each crest.

export type Leaf = {
  x: number
  y: number
  /// degrees clockwise from pointing right
  turn: number
  /// how far along the stem it sits, 0 to 1
  at: number
  /// its size beside the others: no two neighbours match
  size: number
}
export type Vine = { d: string; leaves: Leaf[]; length: number }

/// px from one crest to the next, and how far a crest leaves the straight line
const CREST = 24
const SWAY = 2.4
/// degrees a leaf leans forward of straight out
const LEAN = 52

const round = (n: number) => Math.round(n * 10) / 10

export function vine(x0: number, y0: number, x1: number, y1: number): Vine {
  const dx = x1 - x0
  const dy = y1 - y0
  const length = Math.hypot(dx, dy)
  const crests = Math.max(2, Math.round(length / CREST))
  // across the line, toward the top of the screen
  let ax = -dy / length
  let ay = dx / length
  if (ay > 0) [ax, ay] = [-ax, -ay]
  const along = (Math.atan2(dy, dx) * 180) / Math.PI
  // +1 when turning from along to across is clockwise
  const hand = dx * ay - dy * ax > 0 ? 1 : -1
  let d = `M${round(x0)} ${round(y0)}`
  const leaves: Leaf[] = []
  for (let i = 0; i < crests; i++) {
    const side = i % 2 ? -1 : 1 // the first crest goes up
    const mid = (i + 0.5) / crests
    const end = (i + 1) / crests
    const mx = x0 + dx * mid
    const my = y0 + dy * mid
    // a control point twice as far out puts the curve's crest SWAY from the line
    d += ` Q${round(mx + ax * side * SWAY * 2)} ${round(my + ay * side * SWAY * 2)} ${round(x0 + dx * end)} ${round(y0 + dy * end)}`
    // the golden ratio's multiples never settle into a pattern the eye can pick out
    const size = round(0.8 + 0.45 * ((i * 0.618) % 1))
    leaves.push({ x: round(mx + ax * side * SWAY), y: round(my + ay * side * SWAY), turn: round(along + hand * side * LEAN), at: mid, size })
  }
  return { d, leaves, length }
}

/// ms the stem takes to reach the far end: a neighbouring tab is quick, the far one not much slower
export const growMs = (length: number) => Math.round(Math.min(520, Math.max(260, 170 + 0.64 * length)))
