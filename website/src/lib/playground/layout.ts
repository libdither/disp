// Turns a term into a drawable scene: decide what's folded (a breadth-first
// budget keeps a huge tree cheap), then a tidy layout, root on top.

import { Store, LEAF, STEM, FORK, APP, VAR, CUT, LAM, HELD_K, SPLIT, ATOM, type Id, type LabelKind } from './store.ts'

export const K_LEAF = 0
export const K_STEM = 1
export const K_FORK = 2
export const K_APP = 3
export const K_VAR = 4
export const K_POD = 5
/// a binder not abstracted yet; text = its name
export const K_LAM = 7

export const X_UNIT = 30
export const Y_UNIT = 54

export interface VNode {
  key: string // the path from the root; a node's identity across frames
  id: Id
  x: number
  y: number
  parent: number
  side: number // which child of its parent
  kind: number
  text: string | null
  podKind: LabelKind | 'comb' | 'anon' | 'same' | null
  rule: number
  next: boolean
  diff: boolean
  /// on the top node of a subtree that reads as a combinator: S, K, I or F
  comb: string | null
  /// the top node of the combinator this node is part of; its operands start their own
  group: number
  /// an application inside a binder still in place: it can't run until the binder is gone
  held?: boolean
  /// a subtree with a reading drawn open: its label, on a tag that folds it back when clicked
  tag?: string
  /// the kind of reading on `tag`, so the canvas can colour nat / str / comb / name tags cleanly
  tagKind?: LabelKind | 'comb' | 'anon'
  /// inside a fold someone opened: drawn with a soft halo, so it shows what they uncovered
  opened?: boolean
  /// underlying tree shape for a folded pod so triage hover can still tell leaf / stem / fork apart
  shape?: 'leaf' | 'stem' | 'fork'
}

/// Where a step sends things, so the drawing can show it instead of jumping.
export interface Guide {
  /// a new node starts where these old nodes were (between them)
  origin: Map<string, string[]>
  /// old nodes under a key that are gone: they glide to a new key as they fade, stay put, drop away,
  /// fade quickly where they are, or are absorbed silently along an unbending morphed branch
  sinks: [string, string | 'stay' | 'drop' | 'fade' | 'absorb'][]
  /// a new node that is an old one moved, by key (several may be the same one, copied): it keeps being drawn rather than fading in
  moves?: Map<string, string>
  /// a solid branch in `next` (keyed by child key; `'r0'` morphs the root trunk) whose base slides from `fromParent` (optionally via `slideVia`) and/or unbends from an ordered ridged path of old joints `via`
  morphs?: Map<string, { fromParent?: string; slideVia?: string; via?: string | string[] }>
  /// nodes in a binder split that rise up the trunk first and peel cleanly left or right at the fork
  climb?: Map<string, 'left' | 'right'>
  /// keys of the parts a binder step changes: they move first, and the rest of the tree settles after
  stage?: string[]
  /// a binder and the variable it cancels with: the binder flies into it and knocks it off the tree
  knock?: [string, string][]
}

export interface Scene {
  nodes: VNode[]
  guide?: Guide
  minX: number
  maxX: number
  maxY: number
  titles: { x: number; text: string; bad?: boolean }[]
  /// visible apart from what the budget had to cut
  cut: number
  /// big data left open because the next step is right at it
  nearOpen: Set<Id>
  /// how far every frame of the run reaches from its root, left, right and up: the view sized for the biggest holds still the whole run
  reach?: { left: number; right: number; depth: number }
}

export interface FoldState {
  open: Set<Id>
  closed: Set<Id>
}

export interface LayoutOptions {
  maxVisible?: number
  nextPath?: number[] | null
  /// in parallel mode, every other site that fires along with it
  alsoNext?: number[][]
  same?: Set<Id>
  diff?: Set<string>
  titles?: (string | undefined)[]
  badTitles?: boolean[]
  /// false draws named subtrees open instead of as labelled pods
  labels?: boolean
  /// pods that hold a mismatch deeper down
  diffInside?: Set<string>
  /// finished data bigger than this folds, except right at the next redex
  foldData?: number
  /// big data the previous frame left open, kept open one more step so it doesn't fold and unfold in turn
  keepOpen?: Set<Id>
  /// mark the subtrees that read as S, K, I and F
  sk?: boolean
  /// draw numerals as the trees they are
  plainNats?: boolean
  /// what the next few steps look at: never folded
  reads?: Set<Id>
  /// a subtree of this many nodes or more drawn open more than once stays open only where it is nearest the next step;
  /// its other copies fold to an `=` pill
  repeats?: number
  /// the copies of repeats that fold, by key (worked out by layoutScene itself)
  foldKeys?: Set<string>
  /// subtrees drawn open in the previous frame: they stay open rather than fold back while you look
  stay?: Set<Id>
  /// subtrees drawn collapsed as pills in the previous frame: keep them collapsed across steps (continuity, even at the root)
  wasPod?: Set<Id>
  /// allow a finished data value (nat / str) at the root of a multi-step run to render as its collapsed pill
  foldRootData?: boolean
}

/// how many X_UNITs a name's pill needs
/// in a fold opened by hand, finished data folds again only past this many nodes
const OPENED_DATA = 200
const pillWidth = (text: string) => Math.max(1, Math.min(text.length, 16) * 0.3 + 0.75)
const fmtCount = (n: number) => (n >= 1e6 ? (n / 1e6).toFixed(1) + 'M' : n >= 1e4 ? Math.round(n / 1e3) + 'k' : String(n))

export function layoutScene(store: Store, roots: Id[], folds: FoldState, opts: LayoutOptions = {}): Scene {
  const plain = layoutOnce(store, roots, folds, { ...opts, foldKeys: undefined })
  if (!opts.repeats) return plain
  const foldKeys = repeatsIn(store, plain, opts.repeats, opts.nextPath, opts.reads)
  return foldKeys.size ? layoutOnce(store, roots, folds, { ...opts, foldKeys }) : plain
}

/// Which drawn copies of big repeated subtrees fold: of the copies drawn open, the one sharing the most of its path with
/// the next step stays open. Bigger subtrees go first, and a copy inside one that folds is gone, so it neither stays
/// open nor counts; every `=` pill this makes has its open twin on screen.
function repeatsIn(store: Store, scene: Scene, size: number, nextPath: number[] | null | undefined, reads: Set<Id> | undefined): Set<string> {
  const nextKey = nextPath ? 'r0' + nextPath.join('') : ''
  const near = (key: string) => {
    let i = 0
    while (i < key.length && key[i] === nextKey[i]) i++
    return i
  }
  const copies = new Map<Id, string[]>()
  scene.nodes.forEach((n, i) => {
    // a node inside a combinator's band is drawn as part of it, so it can't fold on its own
    const banded = n.group >= 0 && n.group !== i
    if (n.parent < 0 || n.kind === K_POD || banded || store.size[n.id] < size || reads?.has(n.id)) return
    copies.set(n.id, [...(copies.get(n.id) ?? []), n.key])
  })
  const fold = new Set<string>()
  const gone = (key: string) => [...fold].some((f) => key.startsWith(f) && key !== f)
  for (const [, keys] of [...copies].sort((a, b) => store.size[b[0]] - store.size[a[0]])) {
    const live = keys.filter((k) => !gone(k) && !fold.has(k))
    if (live.length < 2) continue
    const keep = live.reduce((best, k) => (near(k) > near(best) ? k : best))
    for (const k of live) if (k !== keep) fold.add(k)
  }
  return fold
}

function layoutOnce(store: Store, roots: Id[], folds: FoldState, opts: LayoutOptions): Scene {
  const maxVisible = opts.maxVisible ?? 1800
  const nodes: VNode[] = []
  const kidsOf: number[][] = []
  const width: number[] = []
  let cut = 0
  const nearOpen = new Set<Id>()
  const titles: Scene['titles'] = []
  const nextKey = opts.nextPath ? 'r0' + opts.nextPath.join('') : null
  const alsoKeys = new Set(opts.alsoNext?.map((p) => 'r0' + p.join('')))
  const res = (id: Id) => {
    let cur = id
    for (let r = store.resolved.get(cur); r !== undefined; r = store.resolved.get(cur)) cur = r
    return store.tag[cur] === ATOM ? store.a[cur] : cur
  }

  // something being called is code, even when its shape spells a number (including F's stem/fork handlers)
  const fnSlots = new Set<string>()
  const isHead = (n: VNode) => !!opts.sk && (fnSlots.has(n.key) || (n.side === 0 && n.parent >= 0 && nodes[n.parent].kind === K_APP))
  const operands = new Map<number, string[]>()
  /// inside a binder that hasn't come off: no application there can fire yet
  const held: boolean[] = []
  /// inside a subtree someone opened by hand: big data opens to a larger budget there, so one click shows enough
  const opened: boolean[] = []
  const whole = roots.reduce((n, r) => n + store.size[res(r)], 0)
  const rootStart: number[] = []
  roots.forEach((raw, ri) => {
    rootStart.push(nodes.length)
    const push = (id: Id, parent: number, key: string, side: number) => {
      const g = parent >= 0 ? nodes[parent].group : -1
      const group = g >= 0 && !operands.get(g)!.includes(key) ? g : -1
      nodes.push({ key, id, x: 0, y: 0, parent, side, kind: K_LEAF, text: null, podKind: null, rule: 0, next: false, diff: false, comb: null, group })
      held.push(parent >= 0 && (held[parent] || store.tag[nodes[parent].id] === LAM || store.tag[nodes[parent].id] === SPLIT))
      opened.push(parent >= 0 && (opened[parent] || (folds.open.has(nodes[parent].id) && nodes[parent].parent >= 0)))
      if (opened[opened.length - 1]) nodes[nodes.length - 1].opened = true
      kidsOf.push([])
      width.push(1)
    }
    push(res(raw), -1, 'r' + ri, 0)
    for (let i = rootStart[ri]; i < nodes.length; i++) {
      const n = nodes[i]
      const id = n.id
      const t = store.tag[id]
      n.diff = (opts.diff?.has(n.key) || opts.diffInside?.has(n.key)) ?? false
      if (t === LEAF) {
        n.kind = K_LEAF
        continue
      }
      if (t === VAR) {
        n.kind = K_VAR
        n.text = store.strs[store.a[id]]
        width[i] = pillWidth(n.text)
        continue
      }
      if (n.key === nextKey || alsoKeys.has(n.key)) n.next = true
      const isRoot = n.parent < 0
      const inside = n.group >= 0
      const comb0 = !inside && (opts.sk || t === HELD_K) ? store.readComb(id) : null
      const rawLabel = inside ? null : store.label(id)
      // something being called is code, even when its shape spells a number
      const label = rawLabel && !(rawLabel.kind === 'nat' && (opts.plainNats || isHead(n))) ? rawLabel : null
      // One uniform semantic reading per subtree: data/name first, or (with SK on) a 0-arg combinator (K, S, I)
      const reading: { kind: LabelKind | 'comb'; text: string } | null =
        label ?? (opts.sk && comb0 && comb0.kids.length === 0 ? { kind: 'comb', text: comb0.op } : null)
      let pod = false
      if (t === CUT) pod = true
      else if (inside) pod = false
      else if (opts.same?.has(id) && !(opts.diff?.has(n.key) ?? false)) pod = true
      else if (folds.closed.has(id)) pod = true
      else if (folds.open.has(id) || opts.reads?.has(id) || opts.stay?.has(id)) pod = false
      else if (isRoot) {
        const isData = reading != null && (reading.kind === 'nat' || reading.kind === 'str')
        pod =
          opts.labels !== false &&
          t !== APP &&
          reading != null &&
          (!!opts.wasPod?.has(id) || (!!opts.foldRootData && isData))
      } else if (reading && t !== APP && opts.labels !== false && reading.kind !== 'comb') pod = true
      // the whole picture never folds anonymously, and a fold opened by hand opens far enough to answer what it is
      // and a picture small enough to take in whole folds no data at all
      const dataLimit = whole <= OPENED_DATA ? 0 : opened[i] ? Math.max(opts.foldData ?? 0, OPENED_DATA) : opts.foldData
      if (!pod && !inside && !isRoot && dataLimit && t !== APP && !store.hasApp(id) && store.size[id] > dataLimit && !opts.reads?.has(id)) {
        const nearNext = nextKey !== null && n.key.startsWith(nextKey) && n.key.length <= nextKey.length + 2
        if (nearNext) nearOpen.add(id)
        else if (!folds.open.has(id) && !opts.keepOpen?.has(id) && !opts.stay?.has(id)) pod = true
      }
      // a copy of a big subtree that is drawn open nearer the next step
      const again = !pod && !!opts.foldKeys?.has(n.key)
      if (again) pod = true
      if (!pod && nodes.length >= maxVisible) {
        pod = true
        cut++
      }
      if (pod) {
        n.kind = K_POD
        const tt = store.tt(id)
        if (tt === LEAF) n.shape = 'leaf'
        else if (tt === STEM) n.shape = 'stem'
        else if (tt === FORK) n.shape = 'fork'
        const part = store.partOf(id)
        if (again) {
          n.podKind = 'same'
          n.text = '= ' + (reading?.text ?? (part ? part + '…' : '…' + fmtCount(store.size[id])))
        } else if (opts.same?.has(id) && !(opts.diff?.has(n.key) ?? false)) {
          n.podKind = 'same'
          n.text = reading?.text ?? `= ${fmtCount(store.size[id])}`
        } else if (reading) {
          n.podKind = reading.kind
          n.text = reading.text
          if (reading.kind === 'comb') n.comb = reading.text
        } else if (t === CUT) {
          n.podKind = 'anon'
          n.text = store.names.get(id) ?? '…'
        } else {
          n.podKind = 'anon'
          n.text = part ? part + '…' : '…' + fmtCount(store.size[id])
        }
        width[i] = Math.max(1, Math.min(n.text.length, 28) * 0.28 + 0.5)
        continue
      }
      // Uniform affordance: any expanded non-leaf subtree with a reading (nat, str, name, or 0-arg comb),
      // or manually opened by the user, wears its clickable collapse tag — including at the root.
      if (!inside && t !== APP && t !== LAM && ((reading && opts.labels !== false) || folds.open.has(id))) {
        n.tag = reading?.text ?? (store.partOf(id) ? store.partOf(id) + '…' : '…' + fmtCount(store.size[id]))
        n.tagKind = reading?.kind ?? 'anon'
      }
      if (opened[i] || (!isRoot && folds.open.has(id))) n.opened = true
      // Data shapes (numerals/strings) start with a left leaf too — don't misread them as K combinators
      const comb = reading?.kind === 'nat' || reading?.kind === 'str' ? null : comb0
      if (comb) {
        n.comb = comb.op
        n.group = i
        operands.set(i, comb.kids.map(([, suffix]) => n.key + suffix))
        if (comb.op === 'F') {
          fnSlots.add(n.key + '01')
          fnSlots.add(n.key + '1')
        }
      }
      if (t === HELD_K) {
        n.kind = K_FORK
        kidsOf[i].push(nodes.length)
        push(store.leaf, i, n.key + '0', 0)
        kidsOf[i].push(nodes.length)
        push(res(store.a[id]), i, n.key + '1', 1)
        continue
      }
      if (t === LAM) {
        n.kind = K_LAM
        n.rule = store.rule[id]
        n.text = store.strs[store.a[id]]
        kidsOf[i].push(nodes.length)
        push(res(store.b[id]), i, n.key + '0', 0)
        continue
      }
      if (t === STEM) n.kind = K_STEM
      else if (t === FORK || t === SPLIT) {
        n.kind = K_FORK
        n.rule = t === SPLIT ? store.rule[id] : 0
      } else {
        n.kind = K_APP
        n.rule = held[i] ? 0 : store.rule[id]
        n.held = held[i]
      }
      const childIds = t === STEM ? [store.a[id]] : t === SPLIT ? [store.stem(store.a[id]), store.b[id]] : [store.a[id], store.b[id]]
      childIds.forEach((c, side) => {
        kidsOf[i].push(nodes.length)
        push(res(c), i, n.key + side, side)
      })
    }
  })

  // bottom-up widths (breadth-first order reversed visits children first)
  for (let i = nodes.length - 1; i >= 0; i--) {
    const k = kidsOf[i]
    if (k.length > 0) {
      let w = nodes[i].kind === K_LAM ? pillWidth(nodes[i].text ?? '') : 0
      if (nodes[i].kind === K_LAM) w = Math.max(w, width[k[0]])
      else for (const c of k) w += width[c]
      width[i] = w
    }
  }
  // top-down placement, then parents centre over their children
  const left = new Float64Array(nodes.length)
  let offset = 0
  roots.forEach((_, ri) => {
    const r = rootStart[ri]
    left[r] = offset
    offset += width[r] + 3
  })
  for (let i = 0; i < nodes.length; i++) {
    let cum = left[i]
    for (const c of kidsOf[i]) {
      left[c] = cum
      cum += width[c]
    }
    nodes[i].y = nodes[i].parent < 0 ? 0 : nodes[nodes[i].parent].y + Y_UNIT
  }
  let minX = Infinity
  let maxX = -Infinity
  let maxY = 0
  for (let i = nodes.length - 1; i >= 0; i--) {
    const k = kidsOf[i]
    const u = k.length === 0 ? left[i] + width[i] / 2 : (nodes[k[0]].x / X_UNIT + nodes[k[k.length - 1]].x / X_UNIT) / 2
    const x = u * X_UNIT
    nodes[i].x = x
    if (x < minX) minX = x
    if (x > maxX) maxX = x
    if (nodes[i].y > maxY) maxY = nodes[i].y
  }
  roots.forEach((_, ri) => {
    const t = opts.titles?.[ri]
    if (t) titles.push({ x: nodes[rootStart[ri]].x, text: t, bad: opts.badTitles?.[ri] })
  })
  // Anchor single-root trees at x = 0 so prev and next share one canonical trunk coordinate frame (zero camera drift!)
  if (roots.length === 1 && rootStart.length === 1 && nodes.length > 0) {
    const shift = nodes[rootStart[0]].x
    if (shift !== 0) {
      for (const n of nodes) n.x -= shift
      minX -= shift
      maxX -= shift
      for (const t of titles) t.x -= shift
    }
  }
  return { nodes, minX, maxX, maxY, titles, cut, nearOpen }
}

/// Where two trees differ: everything they share folds away, and the keys of the mismatched positions light up.
export function diffTrees(store: Store, a: Id, b: Id, limit = 4000): { same: Set<Id>; diff: Set<string>; inside: Set<string>; firstDiff: string | null } {
  const same = new Set<Id>()
  const diff = new Set<string>()
  const inside = new Set<string>()
  let firstDiff: string | null = null
  const stack: [Id, Id, string][] = [[a, b, '']]
  let budget = limit
  while (stack.length > 0 && budget-- > 0) {
    const [x, y, path] = stack.pop()!
    if (x === y) {
      same.add(x)
      continue
    }
    const tx = store.tag[x]
    const ty = store.tag[y]
    if (tx === ty && (tx === STEM || tx === FORK)) {
      if (tx === FORK) stack.push([store.b[x], store.b[y], path + '1'])
      stack.push([store.a[x], store.a[y], path + '0'])
      continue
    }
    diff.add('r0' + path)
    diff.add('r1' + path)
    for (let i = 0; i < path.length; i++) {
      inside.add('r0' + path.slice(0, i))
      inside.add('r1' + path.slice(0, i))
    }
    firstDiff ??= path
  }
  return { same, diff, inside, firstDiff }
}

/// Parse a scene key back to a child-index path.
export const keyPath = (key: string): number[] => [...key.slice(2)].map(Number)
