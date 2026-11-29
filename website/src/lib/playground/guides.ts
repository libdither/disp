// Where each kind of step sends things, so the drawing can show the move
// instead of jumping: the binder copied down both sides of an S, a binder
// knocking its variable off the tree, the argument K drops.

import { LEAF, STEM, FORK, HELD_K, R_LEAF, R_STEM, R_K, R_S, R_F, R_BIND, type Store } from './store.ts'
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
export function stepDuration(store: Store, trace: Trace, from: number, to: number, playing: boolean, baseMs = 200): number {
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
  if (!playing && knocks) return Math.max(baseMs, 400)
  if (!playing && r === R_F) return Math.max(baseMs, 360)
  if (knocks || (!playing && r === R_K)) return Math.max(baseMs, 320)
  if (r === R_BIND) return Math.max(baseMs, 280)
  if (!playing && r === R_S) return Math.max(baseMs, 280)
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
  const morph = (child: string, spec: { fromParent?: string; slideVia?: string; via?: string | string[] }) => {
    ;(guide.morphs ??= new Map()).set(child, spec)
  }
  const climb = (child: string, side: 'left' | 'right') => {
    ;(guide.climb ??= new Map()).set(child, side)
  }
  for (const path of next) {
    if (!path) continue
    const key = 'r0' + path.join('')
    const nested = key.length > 2
    const replaceWith = (from: string, via: string | string[] = key) => {
      move(key, from)
      morph(key, { via })
    }
    const site = trace.subterm(root, path)
    switch (store.bindKind(site)) {
      case 'split':
        // the binder climbs straight up the trunk toward @, splits cleanly into two right at the fork,
        // and slides up both arms while the branches unbend solidly from λ->@->(A,B) into S(λ.A, λ.B)
        move(key + '00', key)
        move(key + '1', key)
        climb(key + '0', 'left')
        climb(key + '00', 'left')
        climb(key + '1', 'right')
        morph(key + '0', { via: key })
        morph(key + '00', { via: key })
        morph(key + '000', { via: [key + '0'] })
        morph(key + '1', { via: key })
        morph(key + '10', { via: [key + '0'] })
        if (nested) morph(key, { via: key })
        guide.sinks.push([key + '0', 'absorb'], [key, 'stay'])
        ;(guide.stage ??= []).push(key)
        break
      case 'const':
        // the binder morphs into K's leaf while the body stays solid on its branch
        move(key + '0', key)
        move(key + '1', key + '0')
        guide.origin.set(key, [key])
        morph(key + '0', { via: key })
        morph(key + '1', { via: key })
        if (nested) morph(key, { via: key })
        ;(guide.stage ??= []).push(key)
        break
      case 'id':
        // the binder knocks its variable off the tree, and I grows where the binder was
        guide.origin.set(key, [key])
        if (nested) morph(key, { via: key })
        guide.sinks.push([key + '0', 'stay'], [key, 'stay'])
        ;(guide.knock ??= []).push([key, key + '0'])
        ;(guide.stage ??= []).push(key)
        break
      case 'eta': {
        // the binder knocks the variable it was handed off the tree, and the kept branch
        // unbends smoothly from the ridged path through the old binder/wrapper into a single branch
        const bodyTag = store.tag[store.b[site]]
        if (bodyTag === STEM) {
          // λx. t(t(x)) -> S: knock x at key+'000', dissolve both stems, grow S at key
          guide.origin.set(key, [key])
          if (nested) morph(key, { via: key })
          guide.sinks.push([key + '000', 'stay'], [key + '00', 'absorb'], [key + '0', 'absorb'], [key, 'stay'])
          ;(guide.knock ??= []).push([key, key + '000'])
        } else if (bodyTag === HELD_K || bodyTag === FORK) {
          // λx. K(x) -> K or λx. fork(stem(u), x) -> stem(stem(u)): wrapper morphs into stem, left arm stays solid
          replaceWith(key + '0', [key])
          move(key + '0', key + '00')
          guide.sinks.push([key + '01', 'stay'], [key, 'stay'])
          ;(guide.knock ??= []).push([key, key + '01'])
        } else {
          replaceWith(key + '00', [key, key + '0'])
          guide.sinks.push([key + '01', 'stay'], [key + '0', 'absorb'], [key, 'stay'])
          ;(guide.knock ??= []).push([key, key + '01'])
        }
        ;(guide.stage ??= []).push(key)
        break
      }
      case 'eta-after':
        // S(K(p), I) -> p: trunk/branch unbends continuously through S->stem->K into p while K's leaf falls left and I falls right
        replaceWith(key + '001', [key, key + '0', key + '00'])
        guide.sinks.push([key + '000', 'drop'], [key + '1', 'drop'], [key, 'absorb'])
        break
      case 'k-comp':
        // S(K(p), K(q)) -> K(p(q)): morph existing branches solidly, extra K leaf falls off right
        move(key, key)
        move(key + '0', key + '000')
        move(key + '10', key + '001')
        move(key + '11', key + '11')
        guide.origin.set(key + '1', [key + '1'])
        morph(key + '0', { via: [key + '0', key + '00'] })
        morph(key + '1', { fromParent: key })
        morph(key + '10', { fromParent: key + '00', slideVia: key })
        morph(key + '11', { fromParent: key + '1' })
        guide.sinks.push([key + '10', 'drop'], [key, 'absorb'])
        break
      case null:
        if (store.rule[site] === R_LEAF) {
          // t(x) -> stem(x): @ morphs into stem knot, x glides cleanly to center, leaf t merges into the stem
          move(key, key)
          move(key + '0', key + '1')
          guide.sinks.push([key + '0', key])
        } else if (store.rule[site] === R_STEM) {
          // t(a)(b) -> fork(a, b): @ morphs into fork knot, r0->b stays solid, r0->stem->a unbends smoothly into r0->a
          move(key, key)
          move(key + '0', key + '00')
          move(key + '1', key + '1')
          morph(key + '0', { via: [key + '0'] })
          guide.sinks.push([key + '0', 'absorb'])
        } else if (store.rule[site] === R_K) {
          // K(a)(b) -> a: branches through @->K morph into one solid branch into a while K's leaf falls left and b falls right
          replaceWith(key + '01', [key, key + '0'])
          guide.sinks.push([key + '00', 'drop'], [key + '1', 'drop'], [key, 'absorb'])
        } else if (store.rule[site] === R_S) {
          // S(f, g)(x) -> f(x)(g(x)): morph existing solid branches continuously instead of cross-fading:
          // S fork becomes @(f,x); S->stem->f unbends into @(f,x)->f; S->g swings to @(g,x)->g;
          // r0->x buds @(g,x) while the second x branch slides up from r0 to @(f,x).
          move(key, key)
          move(key + '0', key + '0')
          move(key + '00', key + '000')
          move(key + '10', key + '01')
          move(key + '01', key + '1')
          move(key + '11', key + '1')
          guide.origin.set(key + '1', [key + '1'])
          morph(key + '00', { via: [key + '00'] })
          morph(key + '1', { fromParent: key })
          morph(key + '10', { fromParent: key + '0', slideVia: key })
          morph(key + '01', { fromParent: key })
          morph(key + '11', { fromParent: key + '1' })
          guide.sinks.push([key + '00', 'absorb'], [key, 'absorb'])
        } else if (store.rule[site] === R_F) {
          const x = store.b[site]
          const xt = store.tt(x)
          if (xt === LEAF) {
            // leaf: trunk/branch unbends continuously through @->F->fork into on_leaf; unused arms & leaf drop right
            replaceWith(key + '000', [key, key + '0', key + '00'])
            guide.sinks.push([key + '001', 'drop'], [key + '01', 'drop'], [key + '1', 'drop'], [key, 'absorb'])
          } else if (xt === STEM) {
            // stem t(u): left spine unbends through F->fork into r0->d, right spine unbends through stem into r0->u
            move(key, key)
            move(key + '0', key + '001')
            move(key + '1', key + '10')
            morph(key + '0', { via: [key + '0', key + '00'] })
            morph(key + '1', { via: [key + '1'] })
            guide.sinks.push([key + '000', 'drop'], [key + '01', 'drop'], [key, 'absorb'])
          } else if (xt === FORK) {
            // fork t(u, v): F fork morphs into @(b,u); u's branch swings from fork(u,v) to @(b,u);
            // r0->fork(u,v)->v unbends into r0->v; entire left (on_leaf, on_stem) fork drops left as one intact piece
            move(key, key)
            move(key + '0', key + '0')
            move(key + '00', key + '01')
            move(key + '01', key + '10')
            move(key + '1', key + '11')
            guide.origin.set(key + '01', [key + '1'])
            guide.origin.set(key + '1', [key + '1'])
            morph(key + '01', { fromParent: key + '1', slideVia: key })
            morph(key + '1', { via: [key + '1'] })
            guide.sinks.push([key + '00', 'drop'], [key + '1', 'absorb'], [key, 'absorb'])
          } else {
            // I on a symbol or stuck application: I falls off left, trunk/branch unbends through @ into x
            replaceWith(key + '1', [key])
            guide.sinks.push([key + '0', 'drop'], [key, 'absorb'])
          }
        } else {
          guide.sinks.push([key, key])
        }
        break
      default:
        guide.sinks.push([key, key])
    }
  }
  return guide.sinks.length || guide.moves?.size || guide.morphs?.size ? guide : undefined
}
