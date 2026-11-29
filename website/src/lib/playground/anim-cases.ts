// Curated animation & hover showcase cases built directly in Store + Trace
// (zero WASM/worker wait) for the interactive /playground/animations dev page.

import { Store, type Id } from './store.ts'
import { Trace, type Mode } from './trace.ts'

export type CaseGroup = 'Tree rules' | 'Triage (F)' | 'Binders' | 'Multi-step & modes'

export interface AnimCase {
  id: string
  group: CaseGroup
  title: string
  badge: string
  note: string
  mode?: Mode
  defaultHideBuild?: boolean
  defaultLabels?: boolean
  build: (s: Store) => { root: Id; names?: [Id, string][] }
}

const nat = (s: Store, n: number): Id => {
  let cur = s.leaf
  for (let i = 0; i < n; i++) cur = s.fork(s.leaf, cur)
  return cur
}

export const ANIM_CASES: AnimCase[] = [
  // ---- Tree rules -----------------------------------------------------------
  {
    id: 'leaf-build',
    group: 'Tree rules',
    title: 'Leaf builds stem',
    badge: '△',
    note: 't(x) builds a stem t(x). Turn off Hide build to see it step by step.',
    defaultHideBuild: false,
    build: (s) => ({ root: s.app(s.leaf, s.variable('x')) }),
  },
  {
    id: 'stem-build',
    group: 'Tree rules',
    title: 'Stem builds fork',
    badge: 'f',
    note: 't(a)(b) builds a fork t(a, b).',
    defaultHideBuild: false,
    build: (s) => ({ root: s.app(s.stem(s.variable('a')), s.variable('b')) }),
  },
  {
    id: 'k-drop',
    group: 'Tree rules',
    title: 'K drops right arm',
    badge: 'K',
    note: 'Hover K to see the dropped arg dimmed in dashed red and the kept payload ringed green; click K or Next to drop.',
    build: (s) => {
      const one = nat(s, 1)
      const three = nat(s, 3)
      const k1 = s.fork(s.leaf, one)
      return { root: s.app(k1, three) }
    },
  },
  {
    id: 'k-open',
    group: 'Tree rules',
    title: 'K drops whole subtree',
    badge: 'K',
    note: 'With expanded trees on both sides, the entire discarded subtree detaches and falls rigidly together.',
    defaultLabels: false,
    build: (s) => {
      const kept = s.fork(s.stem(s.leaf), s.leaf)
      const dropped = s.fork(s.stem(s.fork(s.leaf, s.leaf)), s.stem(s.leaf))
      return { root: s.app(s.fork(s.leaf, kept), dropped) }
    },
  },
  {
    id: 's-copy',
    group: 'Tree rules',
    title: 'S distributes argument',
    badge: 'S',
    note: 'Hover S to see x routed to both f and g; step to watch x duplicate and apply to both.',
    build: (s) => {
      const f = s.variable('f')
      const g = s.variable('g')
      const x = s.variable('x')
      return { root: s.app(s.fork(s.stem(f), g), x) }
    },
  },
  {
    id: 'i-sym',
    group: 'Tree rules',
    title: 'Identity I(x) on symbol',
    badge: 'I',
    note: 'I returns a symbol directly without inspecting its shape.',
    build: (s) => ({ root: s.app(s.i, s.variable('x')) }),
  },
  {
    id: 'i-concrete',
    group: 'Tree rules',
    title: 'Identity I(stem)',
    badge: 'I',
    note: 'I is F(t, t, t) under the hood — open the I pod to watch it triage a concrete stem.',
    defaultHideBuild: false,
    build: (s) => ({ root: s.app(s.i, s.stem(s.leaf)) }),
  },

  // ---- Triage (F) -----------------------------------------------------------
  {
    id: 'f-unapplied',
    group: 'Triage (F)',
    title: 'Unapplied F (is_stem)',
    badge: 'F',
    note: 'Hover F to see leaf / stem / fork branch labels. Notice on_stem ({_} => true = K(t)) reads as K, not numeral 1.',
    build: (s) => {
      const tru = s.stem(s.leaf) // K
      const fls = s.fork(s.leaf, s.i) // K(I)
      const isStem = s.fork(s.fork(fls, s.fork(s.leaf, tru)), s.fork(s.leaf, s.fork(s.leaf, fls)))
      return { root: isStem, names: [[isStem, 'is_stem']] }
    },
  },
  {
    id: 'f-leaf',
    group: 'Triage (F)',
    title: 'Triage on Leaf',
    badge: 'F·△',
    note: 'Hover F(t): leaf ✓ lights up green while stem ✕ and fork ✕ dim red. Step to watch leaf glide in and the other two drop.',
    build: (s) => {
      const onLeaf = s.variable('on_leaf')
      const onStem = s.fork(s.leaf, s.leaf) // K(t) -> reads as K
      const onFork = s.fork(s.leaf, s.fork(s.leaf, s.variable('b')))
      const F = s.fork(s.fork(onLeaf, onStem), onFork)
      return { root: s.app(F, s.leaf) }
    },
  },
  {
    id: 'f-stem',
    group: 'Triage (F)',
    title: 'Triage on Stem',
    badge: 'F·│',
    note: 'Hover F(t(u)): stem ✓ lights up, u is ringed with a green arrow to on_stem. Step to watch on_stem and u glide into on_stem(u).',
    build: (s) => {
      const tru = s.stem(s.leaf)
      const fls = s.fork(s.leaf, s.i)
      const isStem = s.fork(s.fork(fls, s.fork(s.leaf, tru)), s.fork(s.leaf, s.fork(s.leaf, fls)))
      return { root: s.app(isStem, s.stem(s.leaf)) }
    },
  },
  {
    id: 'f-fork',
    group: 'Triage (F)',
    title: 'Triage on Fork',
    badge: 'F·Y',
    note: 'Hover F(t(u, v)): fork ✓ lights up, both u and v get green arcs to on_fork. Step to watch on_fork(u)(v) assemble while leaf & stem drop.',
    build: (s) => {
      const onLeaf = s.variable('c')
      const onStem = s.variable('d')
      const onFork = s.variable('b')
      const F = s.fork(s.fork(onLeaf, onStem), onFork)
      const arg = s.fork(s.variable('u'), s.variable('v'))
      return { root: s.app(F, arg) }
    },
  },
  {
    id: 'f-pod-nat',
    group: 'Triage (F)',
    title: 'Triage on folded pod (1)',
    badge: 'F·1',
    note: 'Even when the argument is folded into a 1 pill, triage hover knows its underlying shape is a fork and previews fork ✓.',
    build: (s) => {
      const onLeaf = s.variable('zero')
      const onStem = s.variable('stem')
      const onFork = s.fork(s.leaf, s.variable('pred'))
      const F = s.fork(s.fork(onLeaf, onStem), onFork)
      return { root: s.app(F, nat(s, 1)) }
    },
  },

  // ---- Binders --------------------------------------------------------------
  {
    id: 'bind-const',
    group: 'Binders',
    title: 'Binder const (λx. t → K(t))',
    badge: 'λ·K',
    note: 'x is unused in the body, so the binder shrinks into K’s leaf.',
    build: (s) => ({ root: s.lam('x', s.leaf) }),
  },
  {
    id: 'bind-id',
    group: 'Binders',
    title: 'Binder id (λx. x → I)',
    badge: 'λ·I',
    note: 'The binder flies into x and knocks it off the tree. Scrub t across 0.3 to inspect the bounce (and reverse un-bounce)!',
    build: (s) => ({ root: s.lam('x', s.variable('x')) }),
  },
  {
    id: 'bind-eta',
    group: 'Binders',
    title: 'Binder eta (λx. f(x) → f)',
    badge: 'λ·η',
    note: 'The binder knocks the trailing x off while f glides cleanly into the binder’s place.',
    build: (s) => ({ root: s.lam('x', s.app(s.variable('f'), s.variable('x'))) }),
  },
  {
    id: 'bind-split',
    group: 'Binders',
    title: 'Binder split (λx. f(x)(g(x)))',
    badge: 'λ·S',
    note: 'The binder splits down both arms of S, then knocks off each x via eta.',
    build: (s) => ({
      root: s.lam('x', s.app(s.app(s.variable('f'), s.variable('x')), s.app(s.variable('g'), s.variable('x')))),
    }),
  },
  {
    id: 'bind-eta-after',
    group: 'Binders',
    title: 'Shorten S(K(p), I) → p',
    badge: 'η·S',
    note: 'S(K(p), I) shortens to p: K’s leaf falls left, I falls right, and p settles cleanly into place.',
    build: (s) => ({
      root: s.split(s.heldK(s.variable('p')), s.atom('I')),
    }),
  },
  {
    id: 'bind-swap',
    group: 'Binders',
    title: 'Multi-binder swap ({f,x,y} => f(y, x))',
    badge: 'λ³',
    note: 'Full bracket abstraction with split, const, id, eta, eta-after, and k-comp shortenings.',
    build: (s) => ({
      root: s.lam('f', s.lam('x', s.lam('y', s.app(s.app(s.variable('f'), s.variable('y')), s.variable('x'))))),
    }),
  },

  // ---- Multi-step & modes ---------------------------------------------------
  {
    id: 'multi-k12',
    group: 'Multi-step & modes',
    title: 'K(1, 2) with Hide build',
    badge: 'K·2',
    note: 'Toggle Hide build to compare raw stem/fork build steps vs absorbed K firing; click the K node or Next to confirm identical motion.',
    build: (s) => {
      const K = s.stem(s.leaf)
      return { root: s.app(s.app(K, nat(s, 1)), nat(s, 2)) }
    },
  },
  {
    id: 'out-of-order',
    group: 'Multi-step & modes',
    title: 'Out-of-order click (two K redexes)',
    badge: 'click',
    note: 'Two K redexes side-by-side: click the RIGHT redex directly (not the leftmost Next) to verify its exact guide & reverse animation.',
    build: (s) => {
      const left = s.app(s.fork(s.leaf, s.variable('a')), s.variable('b'))
      const right = s.app(s.fork(s.leaf, s.variable('c')), s.variable('d'))
      return { root: s.app(left, right) }
    },
  },
  {
    id: 'parallel-k',
    group: 'Multi-step & modes',
    title: 'Parallel mode (fire both K at once)',
    badge: '∥',
    note: 'Both K redexes fire in one frame: both dropped arms fall simultaneously and reverse back up together.',
    mode: 'parallel',
    build: (s) => {
      const left = s.app(s.fork(s.leaf, s.variable('a')), s.variable('b'))
      const right = s.app(s.fork(s.leaf, s.variable('c')), s.variable('d'))
      return { root: s.app(left, right) }
    },
  },
]

export function buildCaseTrace(c: AnimCase): { store: Store; trace: Trace } {
  const store = new Store()
  const { root, names } = c.build(store)
  if (names) for (const [id, name] of names) store.names.set(id, name)
  const trace = new Trace(store, root, c.mode ?? 'eager')
  // Compute full trace synchronously (all showcase cases are tiny)
  for (let i = 0; i < 64 && trace.step(); i++) {}
  return { store, trace }
}
