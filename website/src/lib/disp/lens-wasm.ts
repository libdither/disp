// Browser + Node runtime for Disp's Flywheel-compiled bidirectional syntax lens
// (`lib/syntax/lens.disp` -> `FO_IR` -> `WTModule` -> `website/static/lens_kernel.wasm`).
//
// Runs natively via `WebAssembly.Module` over a compact hash-consed tree arena so
// live keystrokes execute Disp's proven `infer_style`, `ast_normalize`, `ast_apply_style`,
// `retentive_put_items`, and `verify_get_put` in <1ms synchronously on the main thread.

import { instantiateTreeWasm, type TreeConstEntry, type TreeWasmRuntime } from '../../../../src/eval/wasm-emit.ts'
import type { Session, Classification, EvalStats } from '../../../../src/eval/types.ts'
import manifest from './lens-wasm-manifest.json'

export interface StyleProfile {
  indent: number
  curried: boolean
  typedSigs: boolean
  pipeStyle: boolean
  useLet: boolean
}

export interface CanonItemMeta {
  id: number
  name: string
  kind: 'def' | 'let' | 'test' | 'open' | 'raw'
  /** Normalized semantic AST fingerprint (encoded as a Disp tree for exact `tree_eq`!) */
  ast: SharedAst
  curried: boolean
  hasType: boolean
  isLet: boolean
  hasPipe: boolean
}

export interface ViewItemMeta {
  hintId: number | null
  name: string
  kind: 'def' | 'let' | 'test' | 'open' | 'raw' | 'hole'
  parsedOk: boolean
  ast: SharedAst
  isEscape: boolean
  hasType: boolean
  curried: boolean
}

export type SharedAst =
  | { tag: 'Leaf' }
  | { tag: 'Num'; n: number }
  | { tag: 'Str'; s: string }
  | { tag: 'Var'; name: string }
  | { tag: 'App'; f: SharedAst; x: SharedAst }
  | { tag: 'Pipe'; x: SharedAst; f: SharedAst }
  | { tag: 'Lam'; params: string[]; body: SharedAst }
  | { tag: 'If'; cond: SharedAst; then: SharedAst; els: SharedAst }
  | { tag: 'Bin'; op: string; l: SharedAst; r: SharedAst }
  | { tag: 'List'; elems: SharedAst[] }
  | { tag: 'Arm'; pat: string; body: SharedAst }
  | { tag: 'Match'; scrut: SharedAst; arms: SharedAst[] }
  | { tag: 'Stmt'; key: string; val: SharedAst }
  | { tag: 'Block'; stmts: SharedAst[] }
  | { tag: 'Raw'; key: string }

export type NodePatch =
  | { kind: 'KeepNode'; oldNode: SharedAst }
  | { kind: 'PatchChildren'; tag: string; meta: string[]; children: NodePatch[] }
  | { kind: 'ReplaceNode'; oldNode: SharedAst; newNode: SharedAst }
  | { kind: 'InsertNode'; newNode: SharedAst }

export interface NodePatchSummary {
  keptNodes: number
  replacedNodes: number
  insertedNodes: number
  patchedContainers: number
}

export function summarizeNodePatch(patch: NodePatch): NodePatchSummary {
  switch (patch.kind) {
    case 'KeepNode':
      return { keptNodes: 1, replacedNodes: 0, insertedNodes: 0, patchedContainers: 0 }
    case 'ReplaceNode':
      return { keptNodes: 0, replacedNodes: 1, insertedNodes: 0, patchedContainers: 0 }
    case 'InsertNode':
      return { keptNodes: 0, replacedNodes: 0, insertedNodes: 1, patchedContainers: 0 }
    case 'PatchChildren': {
      let keptNodes = 0
      let replacedNodes = 0
      let insertedNodes = 0
      let patchedContainers = 1
      for (const ch of patch.children) {
        const sub = summarizeNodePatch(ch)
        keptNodes += sub.keptNodes
        replacedNodes += sub.replacedNodes
        insertedNodes += sub.insertedNodes
        patchedContainers += sub.patchedContainers
      }
      return { keptNodes, replacedNodes, insertedNodes, patchedContainers }
    }
  }
}

export type PatchAction =
  | { kind: 'Keep'; oldId: number; noteCode: number }
  | { kind: 'Update'; oldId: number; keepLet: boolean; keepCurried: boolean; keepOldType: boolean; noteCode: number }
  | { kind: 'Insert'; useLet: boolean; useCurried: boolean; noteCode: number }
  | { kind: 'EscapeKeep'; oldId: number; noteCode: number }
  | { kind: 'EscapeRaw'; noteCode: number }
  | { kind: 'PendingHole'; oldId: number | null; noteCode: number }

export const NOTE_LABELS: Record<number, string> = {
  0: 'Kept verbatim (GetPut)',
  1: 'Patched · preserved item style',
  2: 'Patched · kept existing Disp type signature',
  3: 'Patched · reconstructed type signature from view',
  4: 'Inserted · matched file StyleProfile',
  5: 'Verbatim @disp escape island',
  6: 'Mid-keystroke edit buffered (syncs when valid)'
}

// ---- Minimal hash-consed arena `Session<number>` for `lens_kernel.wasm` -----
// Only needs structural tree ops (`leaf`, `stem`, `fork`, `classify`, `equal`,
// `loadTernary`) since all 6 compiled lens functions are pure first-order FO_IR!

class CompactTreeArena implements Session<number> {
  readonly canonicalHandles = true
  // Node 0 = leaf. Stems: tag=1, a=child. Forks: tag=2, a=left, b=right.
  private tags: number[] = [0]
  private a: number[] = [0]
  private b: number[] = [0]
  private stemMap = new Map<number, number>()
  private forkMap = new Map<number, number>()
  private appMemo = new Map<number, number>()

  leaf(): number {
    return 0
  }

  stem(child: number): number {
    let h = this.stemMap.get(child)
    if (h === undefined) {
      h = this.tags.length
      this.tags.push(1)
      this.a.push(child)
      this.b.push(0)
      this.stemMap.set(child, h)
    }
    return h
  }

  fork(left: number, right: number): number {
    const key = left * 0x1000000 + right
    let h = this.forkMap.get(key)
    if (h === undefined) {
      h = this.tags.length
      this.tags.push(2)
      this.a.push(left)
      this.b.push(right)
      this.forkMap.set(key, h)
    }
    return h
  }

  classify(h: number): Classification<number> {
    const t = this.tags[h]
    if (t === 0) return { tag: 'leaf' }
    if (t === 1) return { tag: 'stem', child: this.a[h] }
    return { tag: 'fork', left: this.a[h], right: this.b[h] }
  }

  equal(x: number, y: number): boolean {
    return x === y
  }

  apply(f: number, x: number): number {
    const tf = this.tags[f]
    if (tf === 0) return this.stem(x)
    if (tf === 1) return this.fork(this.a[f], x)
    const p = this.a[f]
    const q = this.b[f]
    const tp = this.tags[p]
    if (tp === 0) return q // K rule
    const key = f * 0x1000000 + x
    const cached = this.appMemo.get(key)
    if (cached !== undefined) return cached
    let res: number
    if (tp === 1) {
      res = this.apply(this.apply(this.a[p], x), this.apply(q, x)) // S rule
    } else {
      // Triage rule: fork(fork(w, y), q) x
      const w = this.a[p]
      const y = this.b[p]
      const tx = this.tags[x]
      if (tx === 0) res = w
      else if (tx === 1) res = this.apply(y, this.a[x])
      else res = this.apply(this.apply(q, this.a[x]), this.b[x])
    }
    this.appMemo.set(key, res)
    return res
  }

  loadTernary(s: string): number {
    const stack: number[] = []
    for (let i = s.length - 1; i >= 0; i--) {
      const ch = s[i]
      if (ch === '0') stack.push(0)
      else if (ch === '1') stack.push(this.stem(stack.pop()!))
      else if (ch === '2') {
        const l = stack.pop()!
        const r = stack.pop()!
        stack.push(this.fork(l, r))
      }
    }
    if (stack.length !== 1) throw new Error(`CompactTreeArena: malformed ternary (${s.length})`)
    return stack[0]
  }

  dumpTernary(h: number): string {
    const out: string[] = []
    const go = (x: number) => {
      const t = this.tags[x]
      if (t === 0) out.push('0')
      else if (t === 1) {
        out.push('1')
        go(this.a[x])
      } else {
        out.push('2')
        go(this.a[x])
        go(this.b[x])
      }
    }
    go(h)
    return out.join('')
  }

  stats(): EvalStats {
    return { steps: 0, uniqueNodes: this.tags.length }
  }

  dispose(): void {
    this.tags = [0]
    this.a = [0]
    this.b = [0]
    this.stemMap.clear()
    this.forkMap.clear()
  }
}

// ---- Tree codecs matching `lib/syntax/lens.disp` ----------------------------

class LensCodec {
  private natCache: number[] = [0]
  private strCache = new Map<string, number>()

  constructor(private arena: CompactTreeArena) {}

  nat(n: number): number {
    const k = Math.max(0, Math.min(n | 0, 100000))
    while (this.natCache.length <= k) {
      this.natCache.push(this.arena.fork(0, this.natCache[this.natCache.length - 1]))
    }
    return this.natCache[k]
  }

  decodeNat(h: number): number {
    let n = 0
    let cur = h
    while (true) {
      const c = this.arena.classify(cur)
      if (c.tag === 'leaf') return n
      if (c.tag !== 'fork') return n
      n++
      cur = c.right
    }
  }

  bool(b: boolean): number {
    return b ? 0 : this.arena.stem(0)
  }

  decodeBool(h: number): boolean {
    return this.arena.classify(h).tag === 'leaf'
  }

  list(xs: number[]): number {
    let h = 0
    for (let i = xs.length - 1; i >= 0; i--) h = this.arena.fork(xs[i], h)
    return h
  }

  decodeList(h: number): number[] {
    const out: number[] = []
    let cur = h
    while (true) {
      const c = this.arena.classify(cur)
      if (c.tag === 'leaf') return out
      if (c.tag !== 'fork') return out
      out.push(c.left)
      cur = c.right
    }
  }

  str(s: string): number {
    let h = this.strCache.get(s)
    if (h === undefined) {
      const codes: number[] = []
      for (const ch of s) codes.push(this.nat(ch.codePointAt(0)!))
      h = this.list(codes)
      this.strCache.set(s, h)
    }
    return h
  }

  decodeStr(h: number): string {
    const items = this.decodeList(h)
    return String.fromCodePoint(...items.map((x) => this.decodeNat(x)))
  }

  pair(a: number, b: number): number {
    return this.arena.fork(a, b)
  }

  option(v: number | null): number {
    return v == null ? this.pair(this.str('None'), 0) : this.pair(this.str('Some'), v)
  }

  decodeOption(h: number): number | null {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') return null
    const tag = this.decodeStr(c.left)
    return tag === 'Some' ? c.right : null
  }

  encodeStyle(st: StyleProfile): number {
    return this.pair(
      this.str('Style'),
      this.list([
        this.nat(st.indent),
        this.bool(st.curried),
        this.bool(st.typedSigs),
        this.bool(st.pipeStyle),
        this.bool(st.useLet)
      ])
    )
  }

  decodeStyle(h: number): StyleProfile {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') return { indent: 2, curried: false, typedSigs: false, pipeStyle: false, useLet: false }
    const fs = this.decodeList(c.right)
    return {
      indent: fs[0] !== undefined ? this.decodeNat(fs[0]) : 2,
      curried: fs[1] !== undefined ? this.decodeBool(fs[1]) : false,
      typedSigs: fs[2] !== undefined ? this.decodeBool(fs[2]) : false,
      pipeStyle: fs[3] !== undefined ? this.decodeBool(fs[3]) : false,
      useLet: fs[4] !== undefined ? this.decodeBool(fs[4]) : false
    }
  }

  encodeAst(e: SharedAst): number {
    switch (e.tag) {
      case 'Leaf':
        return this.pair(this.str('Leaf'), 0)
      case 'Num':
        return this.pair(this.str('Num'), this.nat(e.n))
      case 'Str':
        return this.pair(this.str('Str'), this.str(e.s))
      case 'Var':
        return this.pair(this.str('Var'), this.str(e.name))
      case 'App':
        return this.pair(this.str('App'), this.list([this.encodeAst(e.f), this.encodeAst(e.x)]))
      case 'Pipe':
        return this.pair(this.str('Pipe'), this.list([this.encodeAst(e.x), this.encodeAst(e.f)]))
      case 'Lam':
        return this.pair(this.str('Lam'), this.list([this.list(e.params.map((p) => this.str(p))), this.encodeAst(e.body)]))
      case 'If':
        return this.pair(this.str('If'), this.list([this.encodeAst(e.cond), this.encodeAst(e.then), this.encodeAst(e.els)]))
      case 'Bin':
        return this.pair(this.str('Bin'), this.list([this.str(e.op), this.encodeAst(e.l), this.encodeAst(e.r)]))
      case 'List':
        return this.pair(this.str('List'), this.list(e.elems.map((el) => this.encodeAst(el))))
      case 'Arm':
        return this.pair(this.str('Arm'), this.list([this.str(e.pat), this.encodeAst(e.body)]))
      case 'Match':
        return this.pair(
          this.str('Match'),
          this.list([this.encodeAst(e.scrut), this.list(e.arms.map((a) => this.encodeAst(a)))])
        )
      case 'Stmt':
        return this.pair(this.str('Stmt'), this.list([this.str(e.key), this.encodeAst(e.val)]))
      case 'Block':
        return this.pair(this.str('Block'), this.list(e.stmts.map((s) => this.encodeAst(s))))
      case 'Raw':
        return this.pair(this.str('Raw'), this.str(e.key))
    }
  }

  decodeAst(h: number): SharedAst {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') return { tag: 'Leaf' }
    const tag = this.decodeStr(c.left)
    const pay = c.right
    switch (tag) {
      case 'Leaf':
        return { tag: 'Leaf' }
      case 'Num':
        return { tag: 'Num', n: this.decodeNat(pay) }
      case 'Str':
        return { tag: 'Str', s: this.decodeStr(pay) }
      case 'Var':
        return { tag: 'Var', name: this.decodeStr(pay) }
      case 'App': {
        const fs = this.decodeList(pay)
        return { tag: 'App', f: this.decodeAst(fs[0]), x: this.decodeAst(fs[1]) }
      }
      case 'Pipe': {
        const fs = this.decodeList(pay)
        return { tag: 'Pipe', x: this.decodeAst(fs[0]), f: this.decodeAst(fs[1]) }
      }
      case 'Lam': {
        const fs = this.decodeList(pay)
        return {
          tag: 'Lam',
          params: this.decodeList(fs[0]).map((p) => this.decodeStr(p)),
          body: this.decodeAst(fs[1])
        }
      }
      case 'If': {
        const fs = this.decodeList(pay)
        return { tag: 'If', cond: this.decodeAst(fs[0]), then: this.decodeAst(fs[1]), els: this.decodeAst(fs[2]) }
      }
      case 'Bin': {
        const fs = this.decodeList(pay)
        return { tag: 'Bin', op: this.decodeStr(fs[0]), l: this.decodeAst(fs[1]), r: this.decodeAst(fs[2]) }
      }
      case 'List':
        return { tag: 'List', elems: this.decodeList(pay).map((el) => this.decodeAst(el)) }
      case 'Arm': {
        const fs = this.decodeList(pay)
        return { tag: 'Arm', pat: this.decodeStr(fs[0]), body: this.decodeAst(fs[1]) }
      }
      case 'Match': {
        const fs = this.decodeList(pay)
        return { tag: 'Match', scrut: this.decodeAst(fs[0]), arms: this.decodeList(fs[1]).map((a) => this.decodeAst(a)) }
      }
      case 'Stmt': {
        const fs = this.decodeList(pay)
        return { tag: 'Stmt', key: this.decodeStr(fs[0]), val: this.decodeAst(fs[1]) }
      }
      case 'Block':
        return { tag: 'Block', stmts: this.decodeList(pay).map((s) => this.decodeAst(s)) }
      default:
        return { tag: 'Raw', key: this.decodeStr(pay) }
    }
  }

  decodeNodePatch(h: number): NodePatch {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') return { kind: 'KeepNode', oldNode: { tag: 'Leaf' } }
    const kind = this.decodeStr(c.left)
    const pay = c.right
    switch (kind) {
      case 'KeepNode':
        return { kind: 'KeepNode', oldNode: this.decodeAst(pay) }
      case 'PatchChildren': {
        const fs = this.decodeList(pay)
        const tag = this.decodeStr(fs[0])
        const rawMeta = this.decodeList(fs[1])
        const meta =
          tag === 'Lam'
            ? rawMeta[0] !== undefined
              ? this.decodeList(rawMeta[0]).map((p) => this.decodeStr(p))
              : []
            : rawMeta.map((m) => this.decodeStr(m))
        const children = this.decodeList(fs[2]).map((ch) => this.decodeNodePatch(ch))
        return { kind: 'PatchChildren', tag, meta, children }
      }
      case 'ReplaceNode': {
        const fs = this.decodeList(pay)
        return { kind: 'ReplaceNode', oldNode: this.decodeAst(fs[0]), newNode: this.decodeAst(fs[1]) }
      }
      case 'InsertNode':
        return { kind: 'InsertNode', newNode: this.decodeAst(pay) }
      default:
        return { kind: 'KeepNode', oldNode: this.decodeAst(pay) }
    }
  }

  encodeCanonItem(it: CanonItemMeta, normalize: (h: number) => number): number {
    const hash = normalize(this.encodeAst(it.ast))
    return this.pair(
      this.str('CItem'),
      this.list([
        this.nat(it.id),
        this.str(it.name),
        this.str(it.kind),
        hash,
        this.bool(it.curried),
        this.bool(it.hasType),
        this.bool(it.isLet),
        this.bool(it.hasPipe)
      ])
    )
  }

  encodeViewItem(it: ViewItemMeta, normalize: (h: number) => number): number {
    const hash = it.parsedOk ? normalize(this.encodeAst(it.ast)) : 0
    return this.pair(
      this.str('VItem'),
      this.list([
        this.option(it.hintId == null ? null : this.nat(it.hintId)),
        this.str(it.name),
        this.str(it.kind),
        this.bool(it.parsedOk),
        hash,
        this.bool(it.isEscape),
        this.bool(it.hasType),
        this.bool(it.curried)
      ])
    )
  }

  decodePatchAction(h: number): PatchAction {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') return { kind: 'PendingHole', oldId: null, noteCode: 6 }
    const tag = this.decodeStr(c.left)
    const fs = this.decodeList(c.right)
    switch (tag) {
      case 'Keep':
        return { kind: 'Keep', oldId: this.decodeNat(fs[0]), noteCode: this.decodeNat(fs[1]) }
      case 'Update':
        return {
          kind: 'Update',
          oldId: this.decodeNat(fs[0]),
          keepLet: this.decodeBool(fs[1]),
          keepCurried: this.decodeBool(fs[2]),
          keepOldType: this.decodeBool(fs[3]),
          noteCode: this.decodeNat(fs[4])
        }
      case 'Insert':
        return {
          kind: 'Insert',
          useLet: this.decodeBool(fs[0]),
          useCurried: this.decodeBool(fs[1]),
          noteCode: this.decodeNat(fs[2])
        }
      case 'EscapeKeep':
        return { kind: 'EscapeKeep', oldId: this.decodeNat(fs[0]), noteCode: this.decodeNat(fs[1]) }
      case 'EscapeRaw':
        return { kind: 'EscapeRaw', noteCode: this.decodeNat(fs[0]) }
      default: {
        const opt = this.decodeOption(fs[0])
        return {
          kind: 'PendingHole',
          oldId: opt == null ? null : this.decodeNat(opt),
          noteCode: this.decodeNat(fs[1])
        }
      }
    }
  }
}

export interface LensWasmEngine {
  readonly manifest: typeof manifest
  inferStyle(indent: number, canonItems: readonly CanonItemMeta[]): { style: StyleProfile; elapsedMs: number }
  retentivePut(
    style: StyleProfile,
    canonItems: readonly CanonItemMeta[],
    viewItems: readonly ViewItemMeta[]
  ): { plan: PatchAction[]; elapsedMs: number }
  verifyGetPut(canonItems: readonly CanonItemMeta[]): { ok: boolean; elapsedMs: number }
  retentivePutNode(
    style: StyleProfile,
    oldNode: SharedAst,
    newNode: SharedAst
  ): { patch: NodePatch; elapsedMs: number }
  verifyNodeGetPut(node: SharedAst): { ok: boolean; elapsedMs: number }
  normalizeAst(expr: SharedAst): SharedAst
  applyStyleAst(style: StyleProfile, expr: SharedAst): SharedAst
}

export function createLensWasmFromBytes(bytes: Uint8Array | ArrayBuffer): LensWasmEngine {
  const arena = new CompactTreeArena()
  const rt: TreeWasmRuntime = instantiateTreeWasm(bytes, manifest.tconsts as readonly TreeConstEntry[], arena)
  const codec = new LensCodec(arena)
  const norm = (h: number) => rt.call('ast_normalize', h)

  return {
    manifest,
    inferStyle(indent, canonItems) {
      const t0 = performance.now()
      const enc = codec.list(canonItems.map((c) => codec.encodeCanonItem(c, norm)))
      const resH = rt.call('infer_style', codec.nat(indent), enc)
      return { style: codec.decodeStyle(resH), elapsedMs: performance.now() - t0 }
    },
    retentivePut(style, canonItems, viewItems) {
      const t0 = performance.now()
      const stH = codec.encodeStyle(style)
      const oldH = codec.list(canonItems.map((c) => codec.encodeCanonItem(c, norm)))
      const viewH = codec.list(viewItems.map((v) => codec.encodeViewItem(v, norm)))
      const planH = rt.call('retentive_put_items', stH, oldH, viewH)
      const plan = codec.decodeList(planH).map((a) => codec.decodePatchAction(a))
      return { plan, elapsedMs: performance.now() - t0 }
    },
    verifyGetPut(canonItems) {
      const t0 = performance.now()
      const enc = codec.list(canonItems.map((c) => codec.encodeCanonItem(c, norm)))
      const okH = rt.call('verify_get_put', enc)
      return { ok: codec.decodeBool(okH), elapsedMs: performance.now() - t0 }
    },
    retentivePutNode(style, oldNode, newNode) {
      const t0 = performance.now()
      const stH = codec.encodeStyle(style)
      const oldH = codec.encodeAst(oldNode)
      const newH = codec.encodeAst(newNode)
      const patchH = rt.call('retentive_put_node', stH, oldH, newH)
      return { patch: codec.decodeNodePatch(patchH), elapsedMs: performance.now() - t0 }
    },
    verifyNodeGetPut(node) {
      const t0 = performance.now()
      const okH = rt.call('verify_node_get_put', codec.encodeAst(node))
      return { ok: codec.decodeBool(okH), elapsedMs: performance.now() - t0 }
    },
    normalizeAst(expr) {
      return codec.decodeAst(norm(codec.encodeAst(expr)))
    },
    applyStyleAst(style, expr) {
      const stH = codec.encodeStyle(style)
      const resH = rt.call('ast_apply_style', stH, codec.encodeAst(expr))
      return codec.decodeAst(resH)
    }
  }
}

let cachedEnginePromise: Promise<LensWasmEngine> | null = null

/// Fetch and instantiate `lens_kernel.wasm` once (memoized across playground views).
export function loadLensWasm(wasmUrl: string): Promise<LensWasmEngine> {
  if (!cachedEnginePromise) {
    cachedEnginePromise = fetch(wasmUrl)
      .then((r) => {
        if (!r.ok) throw new Error(`Failed to load ${wasmUrl}: ${r.status}`)
        return r.arrayBuffer()
      })
      .then((buf) => createLensWasmFromBytes(buf))
  }
  return cachedEnginePromise
}
