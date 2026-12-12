/** How far past either end a drag/wheel scrub can pull before stopping (rubber-band give). */
export const SLIDE_GIVE = 0.35

/**
 * Sticky-detent transfer function from raw finger/wheel position `raw` in `[0, last]`:
 * barely moves near each integer view (so small slips stay put), lets go smoothly past halfway,
 * and gives slightly past either end before springing back.
 */
export function slidePosition(raw: number, last: number): number {
  const r = Math.max(-SLIDE_GIVE, Math.min(last + SLIDE_GIVE, raw))
  if (r < 0 || r > last) return r
  const n = Math.floor(r)
  const x = r - n
  return n + x - (0.85 * Math.sin(2 * Math.PI * x)) / (2 * Math.PI)
}

/** Nearest view index when a scrub is released at `g`. */
export function settleIndex(g: number, last: number): number {
  return Math.max(0, Math.min(last, Math.round(g)))
}
