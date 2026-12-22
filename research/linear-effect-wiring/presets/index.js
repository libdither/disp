import { hashGraph } from '../core/graph.js'
import { reversible } from './reversible.js'
import { ancilla } from './ancilla.js'
import { arithmetic } from './arithmetic.js'
import { hardware } from './hardware.js'
import { trees } from './trees.js'
import { reflection } from './reflection.js'
import { coroutines } from './coroutines.js'

export const presets = [
  ...reversible,
  ...ancilla,
  ...arithmetic,
  ...hardware,
  ...trees,
  ...reflection,
  ...coroutines,
]
export const byId = Object.fromEntries(presets.map((p) => [p.id, p]))
export const overrideTable = new Map(
  presets.filter((p) => p.override).map(({ override }) => [hashGraph(override.graph), override]),
)
