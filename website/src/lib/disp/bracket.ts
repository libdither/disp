// The animation requests each rewrite from the same Disp frontend that ran the program.
import type { Cir, NativeFrontend } from './native.ts'
import type { BracketRule } from './protocol.ts'

export interface BracketFrame {
  term: Cir
  rule: BracketRule
  name: string
  at: number[]
  before?: Cir
  after?: Cir
}

const S: Cir = { tag: 'S' }
const cap = (f: Cir, x: Cir): Cir => ({ tag: 'app', f, x })
const containsFree = (e: Cir, x: string): boolean =>
  e.tag === 'var' ? e.name === x :
  e.tag === 'lam' ? e.x !== x && containsFree(e.body, x) :
  e.tag === 'app' && (containsFree(e.f, x) || containsFree(e.x, x))

const MAX_REWRITES = 1200

const lam = (x: string, body: Cir): Cir => ({ tag: 'lam', x, body })
const sApp = (f: Cir, g: Cir): Cir => cap(cap(S, f), g)

/// Where the rest of the term sits around the spot being rewritten.
interface Hole {
  wrap: (c: Cir) => Cir
  at: number[]
}

function same(a: Cir, b: Cir): boolean {
  if (a === b) return true
  if (a.tag !== b.tag) return false
  switch (a.tag) {
    case 'lit':
      return a.t === (b as typeof a).t
    case 'var':
      return a.name === (b as typeof a).name
    case 'app':
      return same(a.f, (b as typeof a).f) && same(a.x, (b as typeof a).x)
    case 'lam':
      return a.x === (b as typeof a).x && same(a.body, (b as typeof a).body)
    default:
      return true
  }
}

export function bracketReplay(cir: Cir, compiler: NativeFrontend): { frames: BracketFrame[]; skipped: number; mismatch: boolean } {
  const frames: BracketFrame[] = [{ term: cir, rule: 'start', name: '', at: [] }]
  let skipped = 0

  const note = (rule: BracketRule, name: string, hole: Hole, before: Cir, after: Cir, term: Cir) => {
    if (frames.length > MAX_REWRITES) skipped++
    else frames.push({ term: hole.wrap(term), rule, name, at: hole.at, before: lam(name, before), after })
  }

  function abstract(name: string, body: Cir, hole: Hole): Cir {
    const splits = body.tag === 'app' && containsFree(body, name) && !(body.x.tag === 'var' && body.x.name === name && !containsFree(body.f, name))
    if (!splits) {
      const out = compiler.abstract(name, body)
      const rule = !containsFree(body, name) ? 'const' : body.tag === 'var' ? 'id' : body.tag === 'lam' ? 'lam' : 'eta'
      note(rule, name, hole, body, out, out)
      return out
    }
    const f = body.f
    const x = body.x
    const parts = sApp(lam(name, f), lam(name, x))
    note('split', name, hole, body, parts, parts)
    const left = abstract(name, f, { wrap: (c) => hole.wrap(sApp(c, lam(name, x))), at: [...hole.at, 0, 0] })
    abstract(name, x, { wrap: (c) => hole.wrap(sApp(left, c)), at: [...hole.at, 1] })
    const out = compiler.abstract(name, body)
    // anything but S(f, g) means a shortcut fired on the way back up
    if (!(out.tag === 'app' && out.f.tag === 'app' && out.f.f.tag === 'S')) {
      const rule = out.tag === 'app' && out.f.tag === 'K' ? 'k-comp' : 'eta-after'
      note(rule, name, hole, body, out, out)
    }
    return out
  }

  function walk(e: Cir, hole: Hole): Cir {
    if (e.tag === 'lam') {
      // a long binder chain compiles whole, as an argument collector
      let arity = 0
      for (let b: Cir = e; b.tag === 'lam'; b = b.body) arity++
      if (arity >= 7) {
        const out = compiler.eliminate(e)
        note('collect', e.x, hole, e.body, out, out)
        return out
      }
      const body = walk(e.body, { wrap: (c) => hole.wrap(lam(e.x, c)), at: [...hole.at, 0] })
      return abstract(e.x, body, hole)
    }
    if (e.tag === 'app') {
      const f = walk(e.f, { wrap: (c) => hole.wrap(cap(c, e.x)), at: [...hole.at, 0] })
      const x = walk(e.x, { wrap: (c) => hole.wrap(cap(f, c)), at: [...hole.at, 1] })
      return f === e.f && x === e.x ? e : cap(f, x)
    }
    return e
  }

  const final = walk(cir, { wrap: (c) => c, at: [] })
  if (skipped > 0) frames.push({ term: final, rule: 'skip', name: '', at: [] })
  return { frames, skipped, mismatch: !same(final, compiler.eliminate(cir)) }
}

