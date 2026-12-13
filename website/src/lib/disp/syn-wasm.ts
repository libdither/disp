// Browser + Node runtime for Disp's Flywheel-compiled progressive multi-lingual
// lossless CST engine (`lib/syntax/vm.disp` -> `FO_IR` -> `WTModule` -> `website/static/syn_engine.wasm`).
//
// Runs natively via `WebAssembly.Module` over a hash-consed `RustEagerBrowserSession` with
// pre-compiled Tier-3 `GrammarTable` DAGs (`disp`, `haskell`, `rust`, `python`,
// `scheme`, `elixir`) so live keystrokes execute lossless lexing, paired-delimiter
// recovery (`Syn.Delim` -> `GMissing`), sync-boundary recovery (`Syn.Sync` -> `GError`),
// and `@disp` escape cokernel islands directly inside Disp-compiled WebAssembly.

import { fetchBytes, instantiateTreeWasm, type TreeConstEntry, type TreeWasmRuntime } from './tree-wasm.ts'
import { loadTreeDag, type TreeConstPayload } from './tree-wasm.ts'
import { RustEagerBrowserSession } from './rust-eager-browser.ts'
import manifest from './syn-wasm-manifest.json'

export type SynDialectId = 'disp' | 'haskell' | 'rust' | 'python' | 'scheme' | 'elixir' | 'compact' | 'dense'

export type BiSynDialectId = 'disp' | 'compact' | 'dense' | 'haskell' | 'rust' | 'python' | 'scheme' | 'elixir'

export type BiSynExprAst =
  | { tag: 'Num'; n: number }
  | { tag: 'Str'; s: string }
  | { tag: 'Var'; name: string }
  | { tag: 'Bin'; op: string; l: BiSynExprAst; r: BiSynExprAst }
  | { tag: 'App'; f: BiSynExprAst; x: BiSynExprAst }
  | { tag: 'Lam'; param: string; body: BiSynExprAst }
  | { tag: 'Let'; name: string; val: BiSynExprAst; body: BiSynExprAst }
  | { tag: 'If'; cond: BiSynExprAst; then: BiSynExprAst; els: BiSynExprAst }

export type BiSynParseResult =
  | { ok: true; astHandle: number; remainingTokens: number; elapsedMs: number }
  | { ok: false; diag: SynDiag; elapsedMs: number }

export type BiSynPrettyResult =
  | { ok: true; text: string; elapsedMs: number }
  | { ok: false; error: string; elapsedMs: number }

export interface BiSynDialectInfo {
  id: string
  label: string
  lineCmt: string
  blockOpen: string
  blockClose: string
}

export interface TriviaPiece {
  kind: 'Ws' | 'LineCmt' | 'BlockCmt'
  text: string
}

export interface GreenTok {
  leading: TriviaPiece[]
  kind: 'id' | 'num' | 'str' | 'sym' | 'escape' | 'eof'
  text: string
  trailing: TriviaPiece[]
  start: number
  end: number
}

export type GreenNode =
  | { tag: 'GLeaf'; tok: GreenTok }
  | { tag: 'GNode'; kind: string; children: GreenNode[] }
  | { tag: 'GMissing'; expected: string; offset: number }
  | { tag: 'GError'; toks: GreenTok[]; reason: string; offset: number }
  | { tag: 'GEscape'; toks: GreenTok[]; commentPrefix: string }

export interface SynDiag {
  offset: number
  expected: string[]
  found: string
  message: string
}

export interface SynParseResult {
  dialect: string
  cst: GreenNode
  diags: SynDiag[]
  missing: { expected: string; offset: number }[]
  errorCount: number
  escapeCount: number
  elapsedMs: number
}

export interface SynDialectInfo {
  id: string
  label: string
  lineCmt: string
  blockOpen: string
  blockClose: string
  escapedOps: string[]
}

export interface SynExtInfo {
  name: string
  tier: number
}

// ---- Tree codecs matching `lib/syntax/vm.disp` & `lib/syntax/cst.disp` ------

class SynCodec {
  private natCache: number[]
  private strCache = new Map<string, number>()

  constructor(private arena: RustEagerBrowserSession) { this.natCache = [arena.leaf()] }

  nat(n: number): number {
    const k = Math.max(0, Math.min(n | 0, 100000))
    while (this.natCache.length <= k) {
      this.natCache.push(this.arena.fork(this.arena.leaf(), this.natCache[this.natCache.length - 1]))
    }
    return this.natCache[k]
  }

  decodeNat(h: number): number {
    let n = 0
    let cur = h
    while (true) {
      const c = this.arena.classify(cur)
      if (c.tag !== 'fork') return n
      n++
      cur = c.right
    }
  }

  list(xs: number[]): number {
    let h = this.arena.leaf()
    for (let i = xs.length - 1; i >= 0; i--) h = this.arena.fork(xs[i], h)
    return h
  }

  decodeList(h: number): number[] {
    const out: number[] = []
    let cur = h
    while (true) {
      const c = this.arena.classify(cur)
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
      if (s.length <= 64) this.strCache.set(s, h)
    }
    return h
  }

  decodeStr(h: number): string {
    const items = this.decodeList(h)
    return String.fromCodePoint(...items.map((x) => this.decodeNat(x)))
  }

  decodeTrivia(h: number): TriviaPiece {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') return { kind: 'Ws', text: '' }
    const kind = this.decodeStr(c.left) as TriviaPiece['kind']
    return { kind, text: this.decodeStr(c.right) }
  }

  decodeGreenTok(h: number): GreenTok {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') {
      return { leading: [], kind: 'eof', text: '', trailing: [], start: 0, end: 0 }
    }
    const fs = this.decodeList(c.right)
    return {
      leading: this.decodeList(fs[0]).map((t) => this.decodeTrivia(t)),
      kind: this.decodeStr(fs[1]) as GreenTok['kind'],
      text: this.decodeStr(fs[2]),
      trailing: this.decodeList(fs[3]).map((t) => this.decodeTrivia(t)),
      start: this.decodeNat(fs[4]),
      end: this.decodeNat(fs[5])
    }
  }

  decodeGreen(h: number): GreenNode {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') return { tag: 'GNode', kind: 'empty', children: [] }
    const tag = this.decodeStr(c.left)
    const pay = c.right
    switch (tag) {
      case 'GLeaf':
        return { tag: 'GLeaf', tok: this.decodeGreenTok(pay) }
      case 'GNode': {
        const p = this.arena.classify(pay)
        if (p.tag !== 'fork') return { tag: 'GNode', kind: 'unknown', children: [] }
        return {
          tag: 'GNode',
          kind: this.decodeStr(p.left),
          children: this.decodeList(p.right).map((ch) => this.decodeGreen(ch))
        }
      }
      case 'GMissing': {
        const p = this.arena.classify(pay)
        if (p.tag !== 'fork') return { tag: 'GMissing', expected: '', offset: 0 }
        return {
          tag: 'GMissing',
          expected: this.decodeStr(p.left),
          offset: this.decodeNat(p.right)
        }
      }
      case 'GError': {
        const fs = this.decodeList(pay)
        return {
          tag: 'GError',
          toks: this.decodeList(fs[0]).map((tk) => this.decodeGreenTok(tk)),
          reason: this.decodeStr(fs[1]),
          offset: this.decodeNat(fs[2])
        }
      }
      case 'GEscape': {
        const p = this.arena.classify(pay)
        if (p.tag !== 'fork') return { tag: 'GEscape', toks: [], commentPrefix: '' }
        return {
          tag: 'GEscape',
          toks: this.decodeList(p.left).map((tk) => this.decodeGreenTok(tk)),
          commentPrefix: this.decodeStr(p.right)
        }
      }
      default:
        return { tag: 'GNode', kind: tag, children: [] }
    }
  }

  decodeDiag(h: number): SynDiag {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') return { offset: 0, expected: [], found: '', message: '' }
    const fs = this.decodeList(c.right)
    return {
      offset: this.decodeNat(fs[0]),
      expected: this.decodeList(fs[1]).map((e) => this.decodeStr(e)),
      found: this.decodeStr(fs[2]),
      message: this.decodeStr(fs[3])
    }
  }

  decodeBiSynExpr(h: number): BiSynExprAst | null {
    const c = this.arena.classify(h)
    if (c.tag !== 'fork') return null
    const tag = this.decodeStr(c.left)
    const pay = c.right
    switch (tag) {
      case 'Num':
        return { tag: 'Num', n: this.decodeNat(pay) }
      case 'Str':
        return { tag: 'Str', s: this.decodeStr(pay) }
      case 'Var':
        return { tag: 'Var', name: this.decodeStr(pay) }
      case 'App': {
        const p = this.arena.classify(pay)
        if (p.tag !== 'fork') return null
        const f = this.decodeBiSynExpr(p.left)
        const x = this.decodeBiSynExpr(p.right)
        return f && x ? { tag: 'App', f, x } : null
      }
      case 'Lam': {
        const p = this.arena.classify(pay)
        if (p.tag !== 'fork') return null
        const body = this.decodeBiSynExpr(p.right)
        return body ? { tag: 'Lam', param: this.decodeStr(p.left), body } : null
      }
      case 'Bin': {
        const p1 = this.arena.classify(pay)
        if (p1.tag !== 'fork') return null
        const p2 = this.arena.classify(p1.right)
        if (p2.tag !== 'fork') return null
        const l = this.decodeBiSynExpr(p2.left)
        const r = this.decodeBiSynExpr(p2.right)
        return l && r ? { tag: 'Bin', op: this.decodeStr(p1.left), l, r } : null
      }
      case 'Let': {
        const p1 = this.arena.classify(pay)
        if (p1.tag !== 'fork') return null
        const p2 = this.arena.classify(p1.right)
        if (p2.tag !== 'fork') return null
        const val = this.decodeBiSynExpr(p2.left)
        const body = this.decodeBiSynExpr(p2.right)
        return val && body ? { tag: 'Let', name: this.decodeStr(p1.left), val, body } : null
      }
      case 'If': {
        const p1 = this.arena.classify(pay)
        if (p1.tag !== 'fork') return null
        const p2 = this.arena.classify(p1.right)
        if (p2.tag !== 'fork') return null
        const cond = this.decodeBiSynExpr(p1.left)
        const thenE = this.decodeBiSynExpr(p2.left)
        const els = this.decodeBiSynExpr(p2.right)
        return cond && thenE && els ? { tag: 'If', cond, then: thenE, els } : null
      }
      default:
        return null
    }
  }

  encodeBiSynExpr(e: BiSynExprAst): number {
    switch (e.tag) {
      case 'Num':
        return this.arena.fork(this.str('Num'), this.nat(e.n))
      case 'Str':
        return this.arena.fork(this.str('Str'), this.str(e.s))
      case 'Var':
        return this.arena.fork(this.str('Var'), this.str(e.name))
      case 'App':
        return this.arena.fork(this.str('App'), this.arena.fork(this.encodeBiSynExpr(e.f), this.encodeBiSynExpr(e.x)))
      case 'Lam':
        return this.arena.fork(this.str('Lam'), this.arena.fork(this.str(e.param), this.encodeBiSynExpr(e.body)))
      case 'Bin':
        return this.arena.fork(
          this.str('Bin'),
          this.arena.fork(this.str(e.op), this.arena.fork(this.encodeBiSynExpr(e.l), this.encodeBiSynExpr(e.r)))
        )
      case 'Let':
        return this.arena.fork(
          this.str('Let'),
          this.arena.fork(this.str(e.name), this.arena.fork(this.encodeBiSynExpr(e.val), this.encodeBiSynExpr(e.body)))
        )
      case 'If':
        return this.arena.fork(
          this.str('If'),
          this.arena.fork(
            this.encodeBiSynExpr(e.cond),
            this.arena.fork(this.encodeBiSynExpr(e.then), this.encodeBiSynExpr(e.els))
          )
        )
    }
  }
}

// ---- Pure CST inspection helpers (mirror `lib/syntax/cst.disp`) -------------

export function flattenGreenTok(tok: GreenTok): string {
  let out = ''
  for (const tr of tok.leading) out += tr.text
  out += tok.text
  for (const tr of tok.trailing) out += tr.text
  return out
}

export function flattenGreen(node: GreenNode): string {
  switch (node.tag) {
    case 'GLeaf':
      return flattenGreenTok(node.tok)
    case 'GNode':
      return node.children.map(flattenGreen).join('')
    case 'GMissing':
      return ''
    case 'GError':
    case 'GEscape':
      return node.toks.map(flattenGreenTok).join('')
  }
}

export function collectMissing(node: GreenNode): { expected: string; offset: number }[] {
  const out: { expected: string; offset: number }[] = []
  const go = (n: GreenNode) => {
    if (n.tag === 'GMissing') out.push({ expected: n.expected, offset: n.offset })
    else if (n.tag === 'GNode') for (const c of n.children) go(c)
  }
  go(node)
  return out
}

export function countErrors(node: GreenNode): number {
  if (node.tag === 'GError') return 1
  if (node.tag === 'GNode') return node.children.reduce((acc, c) => acc + countErrors(c), 0)
  return 0
}

export function countEscapes(node: GreenNode): number {
  if (node.tag === 'GEscape') return 1
  if (node.tag === 'GNode') return node.children.reduce((acc, c) => acc + countEscapes(c), 0)
  return 0
}

export function collectEscapes(node: GreenNode): string[] {
  const out: string[] = []
  const go = (n: GreenNode) => {
    if (n.tag === 'GEscape') out.push(n.toks.map((t) => t.text).join(''))
    else if (n.tag === 'GNode') for (const c of n.children) go(c)
  }
  go(node)
  return out
}

// ---- Public WASM engine interface -------------------------------------------

export interface SynWasmEngine {
  readonly manifest: typeof manifest
  readonly extensions: readonly SynExtInfo[]
  dialects(): SynDialectInfo[]
  hasDialect(id: string): boolean
  lex(dialect: SynDialectId | string, src: string): { tokens: GreenTok[]; elapsedMs: number }
  parseSlot(dialect: SynDialectId | string, slot: string, src: string): SynParseResult
  parseItems(dialect: SynDialectId | string, itemSlot: string, src: string): SynParseResult
  verifyLossless(
    dialect: SynDialectId | string,
    slot: string,
    src: string,
    mode?: 'slot' | 'items'
  ): { ok: boolean; flat: string; elapsedMs: number }
  bisynDialects(): BiSynDialectInfo[]
  hasBiSynDialect(id: string): boolean
  parseAst(dialect: BiSynDialectId | string, slot: string, src: string): BiSynParseResult
  prettyAst(dialect: BiSynDialectId | string, slot: string, astHandle: number): BiSynPrettyResult
  decodeExprAst(astHandle: number): BiSynExprAst | null
  encodeExprAst(ast: BiSynExprAst): number
  prettyExprAst(dialect: BiSynDialectId | string, ast: BiSynExprAst): BiSynPrettyResult
  transpile(
    srcDialect: BiSynDialectId | string,
    dstDialect: BiSynDialectId | string,
    slot: string,
    src: string
  ): BiSynPrettyResult
  completeAt(
    dialect: BiSynDialectId | string,
    slot: string,
    prefixSrc: string,
    useBiSyn?: boolean
  ): { expected: string[]; elapsedMs: number }
}

type ManifestDialect = {
  label: string
  lineCmt: string
  blockOpen: string
  blockClose: string
  escapedOps: string[]
  table: TreeConstPayload
}

type ManifestBiSynDialect = {
  label: string
  lineCmt: string
  blockOpen: string
  blockClose: string
  table: TreeConstPayload
}

export function createSynWasmFromBytes(bytes: Uint8Array | ArrayBuffer, reducer: Uint8Array | ArrayBuffer): SynWasmEngine {
  const arena = new RustEagerBrowserSession(reducer)
  const rt: TreeWasmRuntime = instantiateTreeWasm(bytes, manifest.tconsts as readonly TreeConstEntry[], arena)
  const codec = new SynCodec(arena)
  const dialectMap = manifest.dialects as unknown as Record<string, ManifestDialect>
  const bisynMap = (manifest as unknown as { bisyn?: Record<string, ManifestBiSynDialect> }).bisyn ?? {}
  const tableHandles = new Map<string, number>()
  const bisynHandles = new Map<string, number>()

  const getTable = (dialect: string): number => {
    let h = tableHandles.get(dialect)
    if (h === undefined) {
      const entry = dialectMap[dialect]
      if (!entry) {
        throw new Error(`syn_engine.wasm: unknown dialect '${dialect}' (available: ${Object.keys(dialectMap).join(', ')})`)
      }
      h = loadTreeDag(arena, entry.table)
      tableHandles.set(dialect, h)
    }
    return h
  }

  const getBiSynTable = (dialect: string): number => {
    let h = bisynHandles.get(dialect)
    if (h === undefined) {
      const entry = bisynMap[dialect]
      if (!entry) {
        throw new Error(`syn_engine.wasm: unknown bisyn dialect '${dialect}' (available: ${Object.keys(bisynMap).join(', ')})`)
      }
      h = loadTreeDag(arena, entry.table)
      bisynHandles.set(dialect, h)
    }
    return h
  }

  const runParse = (
    fnName: 'vm_parse_slot' | 'vm_parse_items',
    dialect: string,
    slot: string,
    src: string
  ): SynParseResult => {
    const t0 = performance.now()
    const gt = getTable(dialect)
    const toksH = rt.call('vm_lex', gt, codec.str(src))
    const resH = rt.call(fnName, gt, codec.str(slot), toksH)
    const c = arena.classify(resH)
    if (c.tag !== 'fork') {
      throw new Error(`syn_engine.wasm: unexpected ${fnName} return shape`)
    }
    const cst = codec.decodeGreen(c.left)
    const diags = codec.decodeList(c.right).map((d) => codec.decodeDiag(d))
    return {
      dialect,
      cst,
      diags,
      missing: collectMissing(cst),
      errorCount: countErrors(cst),
      escapeCount: countEscapes(cst),
      elapsedMs: performance.now() - t0
    }
  }

  return {
    manifest,
    extensions: manifest.extensions,
    dialects() {
      return Object.entries(dialectMap).map(([id, d]) => ({
        id,
        label: d.label,
        lineCmt: d.lineCmt,
        blockOpen: d.blockOpen,
        blockClose: d.blockClose,
        escapedOps: d.escapedOps
      }))
    },
    hasDialect(id) {
      return Object.prototype.hasOwnProperty.call(dialectMap, id)
    },
    lex(dialect, src) {
      const t0 = performance.now()
      const gt = getTable(dialect)
      const toksH = rt.call('vm_lex', gt, codec.str(src))
      const tokens = codec.decodeList(toksH).map((t) => codec.decodeGreenTok(t))
      return { tokens, elapsedMs: performance.now() - t0 }
    },
    parseSlot(dialect, slot, src) {
      return runParse('vm_parse_slot', dialect, slot, src)
    },
    parseItems(dialect, itemSlot, src) {
      return runParse('vm_parse_items', dialect, itemSlot, src)
    },
    verifyLossless(dialect, slot, src, mode = 'items') {
      const t0 = performance.now()
      const gt = getTable(dialect)
      const toksH = rt.call('vm_lex', gt, codec.str(src))
      const fnName = mode === 'slot' ? 'vm_parse_slot' : 'vm_parse_items'
      const resH = rt.call(fnName, gt, codec.str(slot), toksH)
      const c = arena.classify(resH)
      if (c.tag !== 'fork') throw new Error(`syn_engine.wasm: unexpected ${fnName} return shape`)
      const flatH = rt.call('vm_flatten_green', c.left)
      const flat = codec.decodeStr(flatH)
      return { ok: flat === src, flat, elapsedMs: performance.now() - t0 }
    },
    bisynDialects() {
      return Object.entries(bisynMap).map(([id, d]) => ({
        id,
        label: d.label,
        lineCmt: d.lineCmt,
        blockOpen: d.blockOpen,
        blockClose: d.blockClose
      }))
    },
    hasBiSynDialect(id) {
      return Object.prototype.hasOwnProperty.call(bisynMap, id)
    },
    decodeExprAst(astHandle) {
      return codec.decodeBiSynExpr(astHandle)
    },
    encodeExprAst(ast) {
      return codec.encodeBiSynExpr(ast)
    },
    prettyExprAst(dialect, ast) {
      const t0 = performance.now()
      const gt = getBiSynTable(dialect)
      const h = codec.encodeBiSynExpr(ast)
      const resH = rt.call('vm_pretty', gt, codec.str('expr'), h)
      const c = arena.classify(resH)
      if (c.tag !== 'fork') throw new Error('syn_engine.wasm: unexpected vm_pretty return shape')
      const tag = codec.decodeStr(c.left)
      const txt = codec.decodeStr(c.right)
      if (tag === 'Ok') return { ok: true, text: txt, elapsedMs: performance.now() - t0 }
      return { ok: false, error: txt, elapsedMs: performance.now() - t0 }
    },
    parseAst(dialect, slot, src) {
      const t0 = performance.now()
      const gt = getBiSynTable(dialect)
      const toksH = rt.call('vm_lex', gt, codec.str(src))
      const resH = rt.call('vm_parse_ast', gt, codec.str(slot), toksH)
      const c = arena.classify(resH)
      if (c.tag !== 'fork') throw new Error('syn_engine.wasm: unexpected vm_parse_ast return shape')
      const tag = codec.decodeStr(c.left)
      if (tag === 'Ok') {
        const pay = arena.classify(c.right)
        if (pay.tag !== 'fork') throw new Error('syn_engine.wasm: unexpected vm_parse_ast Ok payload')
        const rem = codec.decodeList(pay.right).length
        return { ok: true, astHandle: pay.left, remainingTokens: rem, elapsedMs: performance.now() - t0 }
      }
      return { ok: false, diag: codec.decodeDiag(c.right), elapsedMs: performance.now() - t0 }
    },
    prettyAst(dialect, slot, astHandle) {
      const t0 = performance.now()
      const gt = getBiSynTable(dialect)
      const resH = rt.call('vm_pretty', gt, codec.str(slot), astHandle)
      const c = arena.classify(resH)
      if (c.tag !== 'fork') throw new Error('syn_engine.wasm: unexpected vm_pretty return shape')
      const tag = codec.decodeStr(c.left)
      const txt = codec.decodeStr(c.right)
      if (tag === 'Ok') return { ok: true, text: txt, elapsedMs: performance.now() - t0 }
      return { ok: false, error: txt, elapsedMs: performance.now() - t0 }
    },
    transpile(srcDialect, dstDialect, slot, src) {
      const t0 = performance.now()
      const gtSrc = getBiSynTable(srcDialect)
      const gtDst = getBiSynTable(dstDialect)
      const toksH = rt.call('vm_lex', gtSrc, codec.str(src))
      const parsedH = rt.call('vm_parse_ast', gtSrc, codec.str(slot), toksH)
      const pc = arena.classify(parsedH)
      if (pc.tag !== 'fork' || codec.decodeStr(pc.left) !== 'Ok') {
        const diag = pc.tag === 'fork' ? codec.decodeDiag(pc.right) : null
        return {
          ok: false,
          error: diag ? `${diag.message} at ${diag.offset} (found ${diag.found})` : 'parse error',
          elapsedMs: performance.now() - t0
        }
      }
      const pay = arena.classify(pc.right)
      if (pay.tag !== 'fork') return { ok: false, error: 'bad parse payload', elapsedMs: performance.now() - t0 }
      const rem = codec.decodeList(pay.right)
      if (rem.length > 0) {
        return { ok: false, error: `trailing tokens (${rem.length})`, elapsedMs: performance.now() - t0 }
      }
      const prettyH = rt.call('vm_pretty', gtDst, codec.str(slot), pay.left)
      const prc = arena.classify(prettyH)
      if (prc.tag !== 'fork' || codec.decodeStr(prc.left) !== 'Ok') {
        return { ok: false, error: 'pretty error', elapsedMs: performance.now() - t0 }
      }
      return { ok: true, text: codec.decodeStr(prc.right), elapsedMs: performance.now() - t0 }
    },
    completeAt(dialect, slot, prefixSrc, useBiSyn = true) {
      const t0 = performance.now()
      const gt = useBiSyn && Object.prototype.hasOwnProperty.call(bisynMap, dialect)
        ? getBiSynTable(dialect)
        : getTable(dialect)
      const toksH = rt.call('vm_lex', gt, codec.str(prefixSrc))
      const resH = rt.call('vm_complete_at', gt, codec.str(slot), toksH)
      const expected = codec.decodeList(resH).map((x) => codec.decodeStr(x))
      return { expected, elapsedMs: performance.now() - t0 }
    }
  }
}

let cachedSynPromise: Promise<SynWasmEngine> | null = null

/// Fetch and instantiate `syn_engine.wasm` once (memoized across playground views).
export function loadSynWasm(wasmUrl: string): Promise<SynWasmEngine> {
  if (!cachedSynPromise) {
    cachedSynPromise = Promise.all([fetchBytes(wasmUrl), fetchBytes(new URL('rust_eager.wasm', new URL(wasmUrl, location.href)))])
      .then(([buf, reducer]) => createSynWasmFromBytes(buf, reducer))
  }
  return cachedSynPromise
}
