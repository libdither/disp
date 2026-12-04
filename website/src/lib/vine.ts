// The vine that carries the nav's sprout from one tab to the next: a stem that sways to either
// side of a level line, with a leaf at each crest. Its ends need not be level (the logo's stem
// ends above the tabs' sprouts): the line is at the lower end's height, and the stem turns down
// to it from an end that stands higher, or up from it to one.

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

/// px from one crest to the next, and how far a crest leaves the line
const CREST = 20
const SWAY = 2
/// degrees a leaf stands off the stem, toward its crest's side
const LEAN = 52
/// the length of a quarter turn one px wide and one tall, drawn as a single Q curve
const TURN = 1.6232

const round = (n: number) => Math.round(n * 10) / 10

export function vine(x0: number, y0: number, x1: number, y1: number): Vine {
  const ground = Math.max(y0, y1)
  const way = x1 < x0 ? -1 : 1
  // a turn is as wide as it is tall; two of them share what room there is
  const room = Math.abs(x1 - x0) / 2
  const down = Math.min(ground - y0, room)
  const up = Math.min(ground - y1, room)
  const from = x0 + way * down
  const run = Math.abs(x1 - x0) - down - up
  const length = TURN * (down + up) + run
  const crests = Math.max(2, Math.round(run / CREST))

  let d = `M${round(x0)} ${round(y0)}`
  if (down > 0) d += ` Q${round(x0)} ${round(ground)} ${round(from)} ${round(ground)}`
  const leaves: Leaf[] = []
  for (let i = 0; i < crests; i++) {
    const side = i % 2 ? 1 : -1 // the first crest goes up
    const mid = (i + 0.5) / crests
    const x = from + way * run * mid
    // a control point twice as far out puts the curve's crest SWAY from the line
    d += ` Q${round(x)} ${round(ground + side * SWAY * 2)} ${round(from + (way * run * (i + 1)) / crests)} ${round(ground)}`
    // the golden ratio's multiples never settle into a pattern the eye can pick out
    const size = round(0.65 + 0.37 * ((i * 0.618) % 1))
    const turn = way > 0 ? side * LEAN : 180 - side * LEAN
    leaves.push({ x: round(x), y: round(ground + side * SWAY), turn, at: (TURN * down + run * mid) / length, size })
  }
  if (up > 0) d += ` Q${round(x1)} ${round(ground)} ${round(x1)} ${round(y1)}`
  return { d, leaves, length }
}

/// ms the stem takes to reach the far end: a neighbouring tab is quick, the far one not much slower
export const growMs = (length: number) => Math.round(Math.min(520, Math.max(260, 170 + 0.64 * length)))
