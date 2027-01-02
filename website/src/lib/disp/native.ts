// Browser host for scripts/web-compiler.disp. The loader sees a read-only filesystem rooted at /.
import type { DispBootBrowserSession as Session } from './disp-boot-browser.ts'
import { restoreTrees, type CompilerImage } from './snapshot.ts'

export type Cir =
  | { tag: 'lit'; t: number }
  | { tag: 'var'; name: string }
  | { tag: 'app'; f: Cir; x: Cir }
  | { tag: 'lam'; x: string; body: Cir }
  | { tag: 'S' | 'K' | 'I' }

export interface NativeItem {
  kind: string
  name: string
  value?: number
  lhs: number
  rhs: number
}

export class NativeFrontend {
  #roots: number[]
  #zero: number
  #false: number
  #numbers: number[]
  #strings = new Map<number, string>()
  #warm = false
  #cache: number
  #env: number
  #cir = new Map<number, Cir>()
  #encoded = new WeakMap<Cir, number>()
  #s: Session
  #files: Map<string, string>

  constructor(s: Session, files: Map<string, string>, image: CompilerImage, warm: boolean) {
    this.#s = s
    this.#files = files
    this.#roots = restoreTrees(s, image)
    s.recognizeNative('tree_eq', this.#roots[0])
    this.#zero = s.leaf()
    this.#false = s.stem(this.#zero)
    this.#numbers = [this.#zero]
    this.#env = this.#roots[5]
    this.#warm = warm
    this.#cache = warm ? this.#roots[6] : this.#zero
  }

  get modules(): number { return this.#list(this.#cache).length }
  clearImports(changed: string): void {
    // Discard all transient artifacts, including dependents. Editing any warm
    // input also invalidates the whole verified snapshot for this session.
    const s = this.#s
    const key = changed.slice(1) // The loader stores paths relative to its working directory.
    if (this.#warm && this.#list(this.#roots[6]).some(kv => this.#name(s.left(s.left(kv))) === key))
      this.#warm = false
    this.#cache = this.#warm ? this.#roots[6] : this.#zero
  }

  #text(str: string): number {
    const s = this.#s
    let list = this.#zero
    for (const c of Array.from(str).reverse()) {
      const n = c.codePointAt(0)!
      while (this.#numbers.length <= n)
        this.#numbers.push(s.fork(this.#zero, this.#numbers[this.#numbers.length - 1]))
      list = s.fork(this.#numbers[n], list)
    }
    return list
  }

  #name(h: number): string {
    const cached = this.#strings.get(h)
    if (cached !== undefined) return cached
    const s = this.#s
    const codes: number[] = []
    let maxCode = 0
    for (let p = h; p !== this.#zero; p = s.right(p)) {
      let n = 0
      for (let ch = s.left(p); ch !== this.#zero; ch = s.right(ch)) n++
      codes.push(n)
      if (n > maxCode) maxCode = n
    }
    let value: string
    if (maxCode >= 128 && maxCode <= 255) {
      try {
        value = new TextDecoder('utf-8', { fatal: true }).decode(new Uint8Array(codes))
      } catch {
        value = codes.map((n) => String.fromCodePoint(n)).join('')
      }
    } else {
      value = codes.map((n) => String.fromCodePoint(n)).join('')
    }
    this.#strings.set(h, value)
    return value
  }

  #list(h: number): number[] {
    const out = []
    for (; h !== this.#zero; h = this.#s.right(h)) out.push(this.#s.left(h))
    return out
  }

  #call(index: number, ...args: number[]): number {
    return args.reduce((f, a) => this.#s.apply(f, a), this.#roots[index])
  }

  #unwrap(result: number): number {
    const s = this.#s
    const tag = this.#name(s.left(result))
    if (tag !== 'Ok') throw new Error(this.#name(s.right(result)) || 'invalid compiler response')
    return s.right(result)
  }

  #effect(tag: number, arg: number, onItem: (item: NativeItem) => void): number {
    const s = this.#s
    const effect = this.#name(s.left(tag)) + '/' + this.#name(s.right(tag))
    switch (effect) {
      case 'Runtime/gc_tick': return this.#zero
      case 'Env/cwd': return this.#text('/')
      case 'Env/get': {
        const key = this.#name(arg)
        if (key === 'DISP_ROOT') return s.fork(this.#text('Some'), this.#text('/'))
        if (key === 'DISP_MOD_CACHE') return s.fork(this.#text('Some'), this.#text('0'))
        return s.fork(this.#text('None'), this.#zero)
      }
      case 'FS/exists': return this.#files.has(this.#name(arg)) ? this.#zero : this.#false
      case 'FS/read_file': {
        const path = this.#name(arg)
        const text = this.#files.get(path)
        return text === undefined
          ? s.fork(this.#text('Err'), this.#text('missing virtual file ' + path))
          : s.fork(this.#text('Ok'), this.#text(text))
      }
      case 'Editor/item': {
        const next = s.right(arg)
        const rest = s.right(next)
        const opt = s.classify(s.left(rest))
        const exprs = s.right(rest)
        onItem({ kind: this.#name(s.left(arg)), name: this.#name(s.left(next)),
          value: opt.tag === 'stem' ? opt.child : undefined, lhs: s.left(exprs), rhs: s.right(exprs) })
        return this.#zero
      }
      default: throw new Error('unknown compiler request ' + effect)
    }
  }

  compile(path: string, text: string, verify: boolean, onItem: (item: NativeItem) => void, focus = true) {
    const s = this.#s
    let io = this.#call(1, this.#text(path), this.#text(text), verify ? this.#zero : this.#false, this.#cache)
    while (this.#name(s.left(io)) === 'Op') {
      const payload = s.right(io)
      const rest = s.right(payload)
      io = s.apply(s.right(rest), this.#effect(s.left(payload), s.left(rest), onItem))
    }
    if (this.#name(s.left(io)) !== 'Pure') throw new Error('malformed compiler result')
    const data = this.#unwrap(s.right(io))
    this.#cache = s.left(data)
    const result = s.right(data)
    if (focus) this.#env = s.right(s.right(result))
    const tests = this.#list(s.left(result)).map((x) => [s.left(x), s.right(x)] as const)
    const bindings = new Map<string, number>()
    for (const kv of this.#list(s.left(s.right(result)))) {
      const name = this.#name(s.left(kv))
      if (!bindings.has(name)) bindings.set(name, s.right(kv))
    }
    return { tests, bindings }
  }

  inspect(expr: string | number) {
    const pair = this.#unwrap(typeof expr === 'string'
      ? this.#call(3, this.#env, this.#text(expr))
      : this.#call(2, this.#env, expr))
    const flat = this.#s.right(pair)
    return { term: this.#decode(this.#s.left(pair)), flat: this.#decode(flat), value: () => this.#call(4, flat) }
  }

  // The bracket animation asks Disp for each rewrite and the final term.
  abstract(name: string, body: Cir): Cir { return this.#decode(this.#call(7, this.#text(name), this.#encode(body))) }
  eliminate(term: Cir): Cir { return this.#decode(this.#call(8, this.#encode(term))) }

  #decode(h: number): Cir {
    const prev = this.#cir.get(h)
    if (prev) return prev
    const s = this.#s
    const tag = this.#name(s.left(h))
    const x = s.right(h)
    let term: Cir
    switch (tag) {
      case 'CVar': term = { tag: 'var', name: this.#name(x) }; break
      case 'CLit': term = { tag: 'lit', t: x }; break
      case 'CApp': term = { tag: 'app', f: this.#decode(s.left(x)), x: this.#decode(s.right(x)) }; break
      case 'CLam': term = { tag: 'lam', x: this.#name(s.left(x)), body: this.#decode(s.right(x)) }; break
      case 'CS': term = { tag: 'S' }; break
      case 'CI': term = { tag: 'I' }; break
      case 'CK': term = { tag: 'K' }; break
      default: throw new Error('unknown combinator ' + tag)
    }
    this.#cir.set(h, term)
    this.#encoded.set(term, h)
    return term
  }

  #encode(term: Cir): number {
    const prev = this.#encoded.get(term)
    if (prev !== undefined) return prev
    const s = this.#s
    const pair = (tag: string, child: number) => s.fork(this.#text(tag), child)
    let value: number
    switch (term.tag) {
      case 'var': value = pair('CVar', this.#text(term.name)); break
      case 'lit': value = pair('CLit', term.t); break
      case 'app': value = pair('CApp', s.fork(this.#encode(term.f), this.#encode(term.x))); break
      case 'lam': value = pair('CLam', s.fork(this.#text(term.x), this.#encode(term.body))); break
      default: value = pair('C' + term.tag, this.#zero)
    }
    this.#encoded.set(term, value)
    return value
  }
}
