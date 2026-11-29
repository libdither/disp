// Where each kind of step sends things, so the drawing can show the move
// instead of jumping: the binder copied down both sides of an S, a binder
// knocking its variable off the tree, the argument K drops.

import { LEAF, STEM, FORK, R_LEAF, R_STEM, R_K, R_S, R_F, R_BIND, type Store } from './store.ts'
import type { Trace } from './trace.ts'
import type { Guide } from './layout.ts'

export const isBuildRule = (r: number) => r === R_LEAF || r === R_STEM

/// The frame inside `[min(from,to), max(from,to))` where the real (non-build) reduction fired.
export function firingFrame(trace: Trace, from: number, to: number): number {
  const lo = Math.min(from, to)
  const hi = Math.max(from, to)
  for (let k = lo; k < hi; k++) {
    if (!isBuildRule(trace.rules[k + 1])) return k
  }
  return lo
}

/// The path(s) in `trace.frames[frame]` that fired to reach `frame + 1`.
export function firedPaths(trace: Trace, frame: number): number[][] {
  const root = trace.frames[frame]
  if (root === undefined) return []
  const recorded = trace.stepPaths[frame + 1]
  if (recorded && recorded.length) return recorded
  if (trace.mode === 'parallel') return trace.readyPaths(root)
  const p = trace.nextPath(root)
  return p ? [p] : []
}

/// Canonical animation duration for a step between `from` and `to` (forward or backward).
export function stepDuration(store: Store, trace: Trace, from: number, to: number, playing: boolean, baseMs = 210): number {
  if (baseMs <= 0 || from === to) return 0
  const k = firingFrame(trace, from, to)
  const r = trace.rules[k + 1]
  let knocks = false
  if (r === R_BIND) {
    const root = trace.frames[k]
    for (const p of firedPaths(trace, k)) {
      const bk = store.bindKind(trace.subterm(root, p))
      if (bk === 'id' || bk === 'eta') {
        knocks = true
        break
      }
    }
  }
  if (!playing && knocks) return Math.max(baseMs, 580)
  if (!playing && r === R_F) return Math.max(baseMs, 560)
  if (knocks || (!playing && r === R_K)) return Math.max(baseMs, 520)
  if (r === R_BIND) return Math.max(baseMs, 360)
  if (!playing && r === R_S) return Math.max(baseMs, 380)
  return baseMs
}

/// The guide for going from `frame` to the next one.
export function stepGuide(store: Store, trace: Trace, frame: number): Guide | undefined {
  const root = trace.frames[frame]
  if (root === undefined || frame >= trace.last) return undefined
  const next = firedPaths(trace, frame)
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
      case 'eta-after':
        // S(K(p), I) -> p: p stays intact while K's leaf falls left and I falls right
        move(key, key + '001')
        guide.sinks.push([key + '000', 'drop'], [key + '1', 'drop'], [key, 'fade'])
        break
      case 'k-comp':
        // S(K(p), K(q)) -> K(p(q)): p and q stay put, extra K leaf falls off right
        move(key + '0', key + '000')
        move(key + '10', key + '001')
        move(key + '11', key + '11')
        guide.origin.set(key + '1', [key + '001', key + '11'])
        guide.sinks.push([key + '10', 'drop'], [key, 'fade'])
        break
      case null:
        if (store.rule[site] === R_K) {
          // K(a)(b) -> a: K's leaf falls left, discarded b falls right, kept a settles smoothly into place
          move(key, key + '01')
          guide.sinks.push([key + '00', 'drop'], [key + '1', 'drop'], [key, 'fade'])
        } else if (store.rule[site] === R_S) {
          // S(f, g)(x) -> f(x)(g(x)): f & g barely move, x copies to both arms, S scaffolding dissolves
          move(key + '00', key + '000')
          move(key + '10', key + '01')
          move(key + '01', key + '1')
          move(key + '11', key + '1')
          guide.origin.set(key + '0', [key + '00'])
          guide.origin.set(key + '1', [key + '01', key + '1'])
          guide.sinks.push([key, 'fade'])
        } else if (store.rule[site] === R_F) {
          const x = store.b[site]
          const xt = store.tt(x)
          if (xt === LEAF) {
            // leaf: on_leaf settles in; stem, fork, and consumed leaf detach and fall off right
            move(key, key + '000')
            guide.sinks.push([key + '001', 'drop'], [key + '01', 'drop'], [key + '1', 'drop'], [key, 'fade'])
          } else if (xt === STEM) {
            // stem t(u): on_stem + unwrapped u glide into on_stem(u); leaf falls left, fork falls right
            move(key + '0', key + '001')
            move(key + '1', key + '10')
            guide.sinks.push([key + '000', 'drop'], [key + '01', 'drop'], [key, 'fade'])
          } else if (xt === FORK) {
            // fork t(u, v): on_fork + u + v glide into on_fork(u)(v); entire left (leaf, stem) fork falls off left as one piece
            move(key + '00', key + '01')
            move(key + '01', key + '10')
            move(key + '1', key + '11')
            guide.origin.set(key + '0', [key + '01', key + '10'])
            guide.sinks.push([key + '00', 'drop'], [key, 'fade'])
          } else {
            // I on a symbol or stuck application: I falls off left, x settles straight into place
            move(key, key + '1')
            guide.sinks.push([key + '0', 'drop'], [key, 'fade'])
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
