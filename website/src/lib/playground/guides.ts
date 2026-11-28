// Where each kind of step sends things, so the drawing can show the move
// instead of jumping: the binder copied down both sides of an S, a binder
// knocking its variable off the tree, the argument K drops.

import { LEAF, STEM, FORK, R_K, R_F, type Store } from './store.ts'
import type { Trace } from './trace.ts'
import type { Guide } from './layout.ts'

/// The guide for going from `frame` to the next one.
export function stepGuide(store: Store, trace: Trace, frame: number): Guide | undefined {
  const root = trace.frames[frame]
  if (root === undefined || frame >= trace.last) return undefined
  const next = trace.mode === 'parallel' ? trace.readyPaths(root) : [trace.nextPath(root)]
  const guide: Guide = { origin: new Map(), sinks: [] }
  const move = (to: string, from: string) => {
    ;(guide.moves ??= new Map()).set(to, from)
  }
  for (const path of next) {
    if (!path) continue
    const key = 'r0' + path.join('')
    const site = trace.subterm(root, path)
    switch (store.bindKind(site)) {
      case 'split':
        // the binder goes down both sides: both copies are it, starting as one and coming apart
        move(key + '00', key)
        move(key + '1', key)
        guide.sinks.push([key, 'stay'])
        ;(guide.stage ??= []).push(key)
        break
      case 'const':
        // the binder shrinks into the leaf of the K that takes its place
        guide.sinks.push([key, key + '0'])
        ;(guide.stage ??= []).push(key)
        break
      case 'id':
        // the binder knocks its variable off the tree, and I grows where the binder was
        guide.origin.set(key, [key])
        guide.sinks.push([key + '0', 'stay'], [key, 'stay'])
        ;(guide.knock ??= []).push([key, key + '0'])
        ;(guide.stage ??= []).push(key)
        break
      case 'eta':
        // the binder knocks the variable it was handed off the tree, the application holding them fades,
        // and the function moves into the binder's place, staying itself on the way
        move(key, key + '00')
        guide.sinks.push([key + '01', 'stay'], [key + '0', 'fade'], [key, 'stay'])
        ;(guide.knock ??= []).push([key, key + '01'])
        ;(guide.stage ??= []).push(key)
        break
      case null:
        if (store.rule[site] === R_K) {
          move(key, key + '01')
          guide.sinks.push([key + '1', 'drop'], [key, key])
        } else if (store.rule[site] === R_F) {
          const x = store.b[site]
          const xt = store.tt(x)
          if (xt === LEAF) {
            // leaf: on_leaf glides into place, stem & fork branches detach and fall, leaf x glides into the match
            move(key, key + '000')
            guide.sinks.push([key + '001', 'drop'], [key + '01', 'drop'], [key + '1', key], [key, 'fade'])
          } else if (xt === STEM) {
            // stem t(u): on_stem + unwrapped u glide into on_stem(u); leaf & fork branches fall away
            move(key + '0', key + '001')
            move(key + '1', key + '10')
            guide.sinks.push([key + '000', 'drop'], [key + '01', 'drop'], [key + '1', key], [key, 'fade'])
          } else if (xt === FORK) {
            // fork t(u, v): on_fork + u + v glide into on_fork(u)(v); leaf & stem branches fall away
            move(key + '00', key + '01')
            move(key + '01', key + '10')
            move(key + '1', key + '11')
            guide.sinks.push([key + '000', 'drop'], [key + '001', 'drop'], [key + '1', key], [key, 'fade'])
          } else {
            // I on a symbol or stuck application: x glides straight into place
            move(key, key + '1')
            guide.sinks.push([key + '0', 'fade'], [key, 'fade'])
          }
        } else {
          guide.sinks.push([key, key])
        }
        break
      default:
        guide.sinks.push([key, key])
    }
  }
  return guide.sinks.length ? guide : undefined
}
