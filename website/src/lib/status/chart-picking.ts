import type { HvLangRow } from './benchmarks'

interface Point { x: number; y: number }
interface Trace { lang: HvLangRow; segments: Point[][] }

function distanceToSegment(p: Point, a: Point, b: Point) {
  const dx = b.x - a.x
  const dy = b.y - a.y
  const lengthSq = dx * dx + dy * dy
  const t = lengthSq ? Math.max(0, Math.min(1, ((p.x - a.x) * dx + (p.y - a.y) * dy) / lengthSq)) : 0
  return Math.hypot(p.x - a.x - t * dx, p.y - a.y - t * dy)
}

/// Keep the tap radius in screen pixels across view boxes and zoom levels.
export function nearbyLanguages(svg: SVGSVGElement, event: MouseEvent, traces: Trace[]) {
  const matrix = svg.getScreenCTM()
  if (!matrix) return []
  const tap = new DOMPoint(event.clientX, event.clientY).matrixTransform(matrix.inverse())
  const radius = 20 / Math.hypot(matrix.a, matrix.b)
  const hits: { lang: HvLangRow; distance: number }[] = []
  for (const { lang, segments } of traces) {
    let distance = Infinity
    for (const segment of segments) {
      for (const [i, point] of segment.entries()) {
        distance = Math.min(distance, distanceToSegment(tap, segment[i - 1] ?? point, point))
      }
    }
    if (distance <= radius) hits.push({ lang, distance })
  }
  return hits.sort((a, b) => a.distance - b.distance || a.lang.label.localeCompare(b.lang.label)).map(hit => hit.lang)
}
