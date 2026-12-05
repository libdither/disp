// Bidirectional Retentive Syntax Projection Orchestrator.
//
// Connects Disp's Flywheel-compiled WebAssembly lens engine (`lens_kernel.wasm`,
// compiled from `lib/syntax/lens.disp`) with:
//   1. Item-level Canonical Disp CST (stable IDs, exact byte preservation, comment trivia)
//   2. Verbatim `@disp` escape islands for constructs outside a target syntax
//   3. Per-view recursive-descent reverse parsers (Rust, Haskell, Python, Scheme, Elixir)
//      with per-item mid-keystroke error tolerance (`PendingHole`)
//   4. Style-preserving `put` driven by Disp's WASM `infer_style`, `ast_normalize`,
//      `ast_apply_style`, and `retentive_put_items`.

import { parseItems, isListLiteral, type Expr, type Param, type RecMember } from '../../../../src/parse.ts'
import {
  SYNTAX_VIEWS,
  projectDispToView,
  type SyntaxViewId
} from './syntax-view.ts'
import {
  NOTE_LABELS,
  type CanonItemMeta,
  type LensWasmEngine,
  type PatchAction,
  type SharedAst,
  type StyleProfile,
  type ViewItemMeta
} from '../disp/lens-wasm.ts'
import type { SynDiag, SynWasmEngine } from '../disp/syn-wasm.ts'

// ---- 1. Canonical Disp Item CST (exact source preservation + trivia) --------

export interface CanonCstItem {
  id: number
  kind: 'open' | 'def' | 'let' | 'test' | 'raw'
  name: string
  startLine: number
  endLine: number
  triviaBefore: string[]
  rawText: string
  /** Synthesized valid Disp text when `syn_engine.wasm` recovered missing closing delimiters (`Syn.Delim`). */
  repairedText?: string
  /** Missing delimiters synthesized by `syn_engine.wasm` (`GMissing` nodes) for intra-expression recovery. */
  recoveredMissing?: { expected: string; offset: number }[]
  /** Diagnostics emitted by `syn_engine.wasm` on this item (if any). */
  synDiags?: SynDiag[]
  typeText: string | null
  needsEscape: boolean
  meta: CanonItemMeta
}

export interface CanonCst {
  items: CanonCstItem[]
  trailingTrivia: string[]
  indent: number
  parseFallback: boolean
  synRecoveryCount: number
  synWasmMs: number
}

function listElemsOf(e: Expr): Expr[] | null {
  if (!isListLiteral(e)) return null
  const out: Expr[] = []
  let cur = e
  while (cur.tag === 'app' && cur.f.tag === 'app' && cur.f.f.tag === 'leaf') {
    out.push(cur.f.x)
    cur = cur.x
  }
  return cur.tag === 'leaf' ? out : null
}

function exprHasPipe(raw: string): boolean {
  return /\|>/.test(raw.replace(/\/\/.*$/gm, '').replace(/"[^"]*"/g, ''))
}

function exprIsCurried(e: Expr | null | undefined): boolean {
  if (!e || e.tag !== 'binder' || !e.fat) return false
  return e.params.length === 1 && e.body.tag === 'binder' && Boolean(e.body.fat)
}

function detectFileIndent(source: string): number {
  for (const line of source.split('\n')) {
    if (/^\t+[^\s]/.test(line)) return 0
    const m = line.match(/^( +)[^\s]/)
    if (m && m[1].length >= 2) return m[1].length >= 4 ? 4 : 2
  }
  return 2
}

/// Convert Disp's `Expr` AST into the shared `SharedAst` tree understood by `lib/syntax/lens.disp` in WASM.
export function dispExprToSharedAst(e: Expr): SharedAst {
  const ls = listElemsOf(e)
  if (ls) return { tag: 'List', elems: ls.map(dispExprToSharedAst) }
  switch (e.tag) {
    case 'leaf':
      return { tag: 'Leaf' }
    case 'num':
      return { tag: 'Num', n: e.value }
    case 'str':
      return { tag: 'Str', s: e.value }
    case 'var':
      return { tag: 'Var', name: e.name }
    case 'proj': {
      const base = dispExprToSharedAst(e.target)
      if (base.tag === 'Var') return { tag: 'Var', name: `${base.name}.${e.field}` }
      return { tag: 'App', f: { tag: 'Var', name: `.${e.field}` }, x: base }
    }
    case 'app': {
      // Detect binary operator form `((op a) b)` or `op(a, b)` for common infix ops
      if (e.f.tag === 'app' && e.f.f.tag === 'var') {
        const op = e.f.f.name
        if (['==', '!=', '&&', '||', '+', '-', '*', 'tree_eq'].includes(op)) {
          const normOp = op === 'tree_eq' ? '==' : op
          return { tag: 'Bin', op: normOp, l: dispExprToSharedAst(e.f.x), r: dispExprToSharedAst(e.x) }
        }
      }
      return { tag: 'App', f: dispExprToSharedAst(e.f), x: dispExprToSharedAst(e.x) }
    }
    case 'binder':
      if (e.fat) {
        return {
          tag: 'Lam',
          params: e.params.map((p) => p.name ?? '_'),
          body: dispExprToSharedAst(e.body)
        }
      }
      return { tag: 'Raw', key: `pi:${fmtDispExprCompact(e)}` }
    case 'if':
      return {
        tag: 'If',
        cond: dispExprToSharedAst(e.cond),
        then: dispExprToSharedAst(e.thenBody),
        els: dispExprToSharedAst(e.elseBody)
      }
    default:
      return { tag: 'Raw', key: fmtDispExprCompact(e) }
  }
}

function fmtDispExprCompact(e: Expr): string {
  const ls = listElemsOf(e)
  if (ls) return `[${ls.map(fmtDispExprCompact).join(', ')}]`
  switch (e.tag) {
    case 'leaf':
      return 't'
    case 'num':
      return String(e.value)
    case 'str':
      return JSON.stringify(e.value)
    case 'var':
      return e.name
    case 'hole':
      return '_'
    case 'proj':
      return `${fmtDispExprCompact(e.target)}.${e.field}`
    case 'use':
      return `use ${e.raw ? 'raw ' : ''}${JSON.stringify(e.path)}`
    case 'app': {
      const args: Expr[] = []
      let cur: Expr = e
      while (cur.tag === 'app') {
        args.push(cur.x)
        cur = cur.f
      }
      args.reverse()
      if (cur.tag === 'var' && ['==', '!=', '&&', '||', '+', '-', '*'].includes(cur.name) && args.length === 2) {
        return `(${fmtDispExprCompact(args[0])} ${cur.name} ${fmtDispExprCompact(args[1])})`
      }
      return `${fmtDispExprCompact(cur)}(${args.map(fmtDispExprCompact).join(', ')})`
    }
    case 'binder': {
      const ps = e.params.map((p) => (p.type ? `${p.name ?? '_'} : ${fmtDispExprCompact(p.type)}` : (p.name ?? '_'))).join(', ')
      if (e.fat) return `{${ps}} => ${fmtDispExprCompact(e.body)}`
      if (e.params.length === 1 && !e.params[0].name && e.params[0].type) {
        const lhs = e.params[0].type.tag === 'binder' ? `(${fmtDispExprCompact(e.params[0].type)})` : fmtDispExprCompact(e.params[0].type)
        return `${lhs} -> ${fmtDispExprCompact(e.body)}`
      }
      return `{${ps}} -> ${fmtDispExprCompact(e.body)}`
    }
    case 'if':
      return `if (${fmtDispExprCompact(e.cond)}) { ${fmtDispExprCompact(e.thenBody)} } else { ${fmtDispExprCompact(e.elseBody)} }`
    default:
      return JSON.stringify(e)
  }
}

function memberNeedsEscape(m: RecMember, rawText: string): boolean {
  const trimmed = rawText.trim()
  if (/^(raw|record|enum|impl|guard)\b/.test(trimmed)) return true
  if (m.tag === 'export' || m.tag === 'bind') return true
  if (m.tag === 'field') {
    if (m.head && !(m.head.tag === 'var' && m.head.name === 'let')) return true
    if (!m.value) return true
    const hasUnsupportedExpr = (e: Expr | null | undefined): boolean => {
      if (!e) return false
      switch (e.tag) {
        case 'match':
        case 'recType':
        case 'sumType':
        case 'recValue':
        case 'path':
        case 'index':
          return true
        case 'app':
          return hasUnsupportedExpr(e.f) || hasUnsupportedExpr(e.x)
        case 'binder':
          return hasUnsupportedExpr(e.body)
        case 'if':
          return hasUnsupportedExpr(e.cond) || hasUnsupportedExpr(e.thenBody) || hasUnsupportedExpr(e.elseBody)
        case 'proj':
          return hasUnsupportedExpr(e.target)
        default:
          return false
      }
    }
    if (hasUnsupportedExpr(m.value)) return true
  }
  return false
}

function extractDispTypeText(rawText: string, m: RecMember): string | null {
  if ((m.tag === 'field' || m.tag === 'let') && m.type) {
    return fmtDispExprCompact(m.type)
  }
  const match = rawText.match(/^\s*(?:let\s+)?[A-Za-z_][\w']*\s*:\s*(.+?)\s*:=>?/)
  return match ? match[1].trim() : null
}

function memberToSharedAst(m: RecMember, rawText: string): SharedAst {
  switch (m.tag) {
    case 'open': {
      const target = m.expr.tag === 'app' && m.expr.f.tag === 'use' ? m.expr.f : m.expr
      if (target.tag === 'use') {
        return { tag: 'Bin', op: target.raw ? 'open_raw' : 'open', l: { tag: 'Str', s: target.path }, r: { tag: 'Leaf' } }
      }
      return { tag: 'Raw', key: rawText.trim() }
    }
    case 'test': {
      const rawLhs = m.lhs.tag === 'app' && m.lhs.f.tag === 'var' && m.lhs.f.name === 'test' ? m.lhs.x : m.lhs
      return { tag: 'Bin', op: 'test_eq', l: dispExprToSharedAst(rawLhs), r: dispExprToSharedAst(m.rhs) }
    }
    case 'let':
      return dispExprToSharedAst(m.body)
    case 'field': {
      if (!m.value) return { tag: 'Raw', key: rawText.trim() }
      const valAst = dispExprToSharedAst(m.value)
      if (m.type) {
        return { tag: 'Bin', op: 'typed', l: { tag: 'Str', s: fmtDispExprCompact(m.type) }, r: valAst }
      }
      return valAst
    }
    default:
      return { tag: 'Raw', key: rawText.trim() }
  }
}

/// True when `rawLine` starts a new column-0 top-level Disp item (used for error-recovery chunking).
function startsDispTopLevelItem(rawLine: string): boolean {
  if (/^[ \t]/.test(rawLine)) return false
  const trimmed = rawLine.trim()
  if (!trimmed || trimmed.startsWith('//')) return false
  if (/^(?:open\b|use\b|test\b|check\b|raw\s*\{|data\b|enum\b|record\b|guard\b|given\b|let\b|rec\b)/.test(trimmed)) {
    return true
  }
  return /^[a-zA-Z_][a-zA-Z0-9_]*\s*(?::[^=]*)?:=/.test(trimmed)
}

function dispDelimiterDelta(line: string): number {
  let delta = 0
  let inStr = false
  for (let i = 0; i < line.length; i++) {
    const ch = line[i]
    if (!inStr && ch === '/' && line[i + 1] === '/') break
    if (ch === '"' && line[i - 1] !== '\\') {
      inStr = !inStr
      continue
    }
    if (inStr) continue
    if (ch === '(' || ch === '{' || ch === '[') delta++
    else if (ch === ')' || ch === '}' || ch === ']') delta--
  }
  return delta
}

/// Convert a parsed Disp `RecMember` into a `CanonCstItem`.
function memberToCanonItem(
  id: number,
  m: RecMember,
  startLine: number,
  endLine: number,
  triviaBefore: string[],
  rawText: string
): CanonCstItem {
  if (m.tag === 'open') {
    return {
      id,
      kind: 'open',
      name: '',
      startLine,
      endLine,
      triviaBefore,
      rawText,
      typeText: null,
      needsEscape: false,
      meta: {
        id,
        name: '',
        kind: 'open',
        ast: memberToSharedAst(m, rawText),
        curried: false,
        hasType: false,
        isLet: false,
        hasPipe: false
      }
    }
  }
  const needsEscape = memberNeedsEscape(m, rawText)
  const isLet = m.tag === 'let' || (m.tag === 'field' && m.head?.tag === 'var' && m.head.name === 'let')
  const kind: CanonCstItem['kind'] = needsEscape
    ? 'raw'
    : m.tag === 'test'
      ? 'test'
      : isLet
        ? 'let'
        : m.tag === 'field'
          ? 'def'
          : 'raw'
  const name = m.tag === 'field' || m.tag === 'let' ? m.name : ''
  const typeText = extractDispTypeText(rawText, m)
  const curried = m.tag === 'field' ? exprIsCurried(m.value) : m.tag === 'let' ? exprIsCurried(m.body) : false
  return {
    id,
    kind,
    name,
    startLine,
    endLine,
    triviaBefore,
    rawText,
    typeText,
    needsEscape,
    meta: {
      id,
      name,
      kind,
      ast: needsEscape ? { tag: 'Raw', key: rawText.trim() } : memberToSharedAst(m, rawText),
      curried,
      hasType: typeText != null,
      isLet,
      hasPipe: exprHasPipe(rawText)
    }
  }
}

/// Parse canonical Disp source into a lossless item-level CST preserving comments & exact bytes.
/// When whole-file `parseItems` fails (e.g. a missing `)` mid-keystroke):
///   1. Valid sibling items parse independently so they keep projecting normally.
///   2. Broken items run through Disp's Flywheel-compiled `syn_engine.wasm` (`Syn.Delim` / `Syn.Sync`).
///      When `syn_engine.wasm` isolates missing closing delimiters (`GMissing`), we synthesize them
///      for forward projection while keeping `rawText` byte-exact so `GetPut` stays 100% lossless!
///   3. Truly unrecoverable chunks fall back to a local `@disp` escape island with WASM diagnostics.
export function parseCanonicalCst(dispSource: string, synEngine?: SynWasmEngine | null): CanonCst {
  const lines = dispSource.split('\n')
  const indent = detectFileIndent(dispSource)
  let members: RecMember[] = []
  let parseFallback = false
  let synRecoveryCount = 0
  let synWasmMs = 0
  try {
    members = parseItems(dispSource)
  } catch {
    parseFallback = true
  }

  const byStart = new Map<number, { member: RecMember; endLine: number }>()
  if (!parseFallback) {
    for (const m of members) {
      const start = 'line' in m && m.line ? m.line : undefined
      if (!start) continue
      const end = 'endLine' in m && m.endLine ? m.endLine : start
      if (!byStart.has(start)) byStart.set(start, { member: m, endLine: end })
    }
  }
  const openQueue = members.filter((m) => m.tag === 'open')
  let openIdx = 0

  const items: CanonCstItem[] = []
  let pendingTrivia: string[] = []
  let ln = 1

  while (ln <= lines.length) {
    const raw = lines[ln - 1]
    const trimmed = raw.trim()
    if (!trimmed || trimmed.startsWith('//')) {
      pendingTrivia.push(raw)
      ln++
      continue
    }

    // Handle multi-line `raw { ... }` blocks cleanly as a single verbatim escape island
    if (/^raw\s*\{/.test(trimmed)) {
      let depth = 0
      let end = ln
      for (let k = ln; k <= lines.length; k++) {
        depth += dispDelimiterDelta(lines[k - 1])
        end = k
        if (depth <= 0) break
      }
      const rawText = lines.slice(ln - 1, end).join('\n')
      const id = items.length
      items.push({
        id,
        kind: 'raw',
        name: '',
        startLine: ln,
        endLine: end,
        triviaBefore: pendingTrivia,
        rawText,
        typeText: null,
        needsEscape: true,
        meta: {
          id,
          name: '',
          kind: 'raw',
          ast: { tag: 'Raw', key: rawText.trim() },
          curried: false,
          hasType: false,
          isLet: false,
          hasPipe: false
        }
      })
      pendingTrivia = []
      ln = end + 1
      continue
    }

    const hit = byStart.get(ln)
    if (hit) {
      const endLine = Math.min(hit.endLine, lines.length)
      const rawText = lines.slice(ln - 1, endLine).join('\n')
      items.push(memberToCanonItem(items.length, hit.member, ln, endLine, pendingTrivia, rawText))
      pendingTrivia = []
      ln = Math.max(ln + 1, endLine + 1)
      continue
    }

    if (!parseFallback && /^open\b/.test(trimmed) && openIdx < openQueue.length) {
      const m = openQueue[openIdx++]
      items.push(memberToCanonItem(items.length, m, ln, ln, pendingTrivia, raw))
      pendingTrivia = []
      ln++
      continue
    }

    // Per-item error recovery: when whole-file parse failed, isolate this item chunk
    // and parse it independently so valid siblings stay cleanly projected.
    if (parseFallback) {
      let end = ln
      let depth = dispDelimiterDelta(raw)
      while (end < lines.length) {
        const nextRaw = lines[end]
        const nextTrim = nextRaw.trim()
        if (!nextTrim) break
        if (startsDispTopLevelItem(nextRaw)) break
        if (depth > 0 || (/^[ \t]/.test(nextRaw) && !nextTrim.startsWith('//'))) {
          end++
          depth += dispDelimiterDelta(nextRaw)
        } else {
          break
        }
      }
      const chunkText = lines.slice(ln - 1, end).join('\n')
      let recovered: RecMember[] | null = null
      try {
        const parsedChunk = parseItems(chunkText)
        if (parsedChunk.length === 1) recovered = parsedChunk
      } catch {
        recovered = null
      }
      if (recovered) {
        items.push(memberToCanonItem(items.length, recovered[0], ln, end, pendingTrivia, chunkText))
        pendingTrivia = []
        ln = end + 1
        continue
      }

      // Intra-expression recovery via Disp's Flywheel-compiled `syn_engine.wasm`:
      // when `Syn.Delim` isolates missing closing delimiters (`)` / `}` / `]`) with 0 sync errors,
      // synthesize them for AST projection while keeping `rawText` verbatim for byte-exact GetPut!
      let synDiags: SynDiag[] | undefined
      if (synEngine && synEngine.hasDialect('disp')) {
        const synRes = synEngine.parseItems('disp', 'item', chunkText)
        synWasmMs += synRes.elapsedMs
        synDiags = synRes.diags
        const closers = synRes.missing.filter((m) => m.expected === ')' || m.expected === '}' || m.expected === ']')
        if (synRes.errorCount === 0 && closers.length > 0 && closers.length === synRes.missing.length) {
          const repaired = chunkText + closers.map((m) => m.expected).join('')
          try {
            const parsedRepaired = parseItems(repaired)
            if (parsedRepaired.length === 1) {
              const recoveredItem = memberToCanonItem(
                items.length,
                parsedRepaired[0],
                ln,
                end,
                pendingTrivia,
                chunkText
              )
              recoveredItem.repairedText = repaired
              recoveredItem.recoveredMissing = closers
              recoveredItem.synDiags = synRes.diags
              items.push(recoveredItem)
              synRecoveryCount++
              pendingTrivia = []
              ln = end + 1
              continue
            }
          } catch {
            // Fall through to local `@disp` escape island with WASM diagnostics attached
          }
        }
      }

      // Only this individual broken chunk falls back to a local `@disp` escape island
      const id = items.length
      items.push({
        id,
        kind: 'raw',
        name: '',
        startLine: ln,
        endLine: end,
        triviaBefore: pendingTrivia,
        rawText: chunkText,
        synDiags,
        typeText: null,
        needsEscape: true,
        meta: {
          id,
          name: '',
          kind: 'raw',
          ast: { tag: 'Raw', key: chunkText.trim() },
          curried: false,
          hasType: false,
          isLet: false,
          hasPipe: false
        }
      })
      pendingTrivia = []
      ln = end + 1
      continue
    }

    // Fallback raw item
    const id = items.length
    items.push({
      id,
      kind: 'raw',
      name: '',
      startLine: ln,
      endLine: ln,
      triviaBefore: pendingTrivia,
      rawText: raw,
      typeText: null,
      needsEscape: true,
      meta: {
        id,
        name: '',
        kind: 'raw',
        ast: { tag: 'Raw', key: raw.trim() },
        curried: false,
        hasType: false,
        isLet: false,
        hasPipe: false
      }
    })
    pendingTrivia = []
    ln++
  }

  return { items, trailingTrivia: pendingTrivia, indent, parseFallback, synRecoveryCount, synWasmMs }
}

// ---- 2. Escape island formatting & parsing ----------------------------------

function commentPrefix(lang: SyntaxViewId): string {
  return SYNTAX_VIEWS.find((v) => v.id === lang)?.comment ?? '//'
}

function translateTriviaToView(lines: string[], lang: SyntaxViewId): string[] {
  const cmt = commentPrefix(lang)
  return lines.map((raw) => {
    const m = raw.match(/^(\s*)\/\/\/?(.*)$/)
    return m ? `${m[1]}${cmt}${m[2]}` : raw
  })
}

function translateTriviaToDisp(lines: string[], lang: SyntaxViewId): string[] {
  const cmt = commentPrefix(lang)
  const esc = cmt.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
  const re = new RegExp(`^(\\s*)${esc}(.*)$`)
  return lines.map((raw) => {
    const m = raw.match(re)
    return m ? `${m[1]}//${m[2]}` : raw
  })
}

function formatEscapeIsland(rawDisp: string, lang: SyntaxViewId): string {
  const multi = rawDisp.includes('\n')
  if (lang === 'rust') {
    return multi ? `/* @disp\n${rawDisp}\n*/` : `/* @disp ${rawDisp.trim()} */`
  }
  if (lang === 'haskell') {
    return multi ? `{- @disp\n${rawDisp}\n-}` : `{- @disp ${rawDisp.trim()} -}`
  }
  const cmt = commentPrefix(lang)
  if (!multi) return `${cmt} @disp ${rawDisp.trim()}`
  const body = rawDisp
    .split('\n')
    .map((l) => `${cmt} ${l}`)
    .join('\n')
  return `${cmt} @disp-begin\n${body}\n${cmt} @disp-end`
}

// ---- 3. Forward Projection (`get` via WASM lens + CST trivia) ---------------

export interface ProjectedItemSpan {
  canonId: number
  canonStartLine: number
  canonEndLine: number
  viewStartLine: number
  viewEndLine: number
  isEscape: boolean
  recoveredMissing?: { expected: string; offset: number }[]
  synDiags?: SynDiag[]
}

export interface LensProjection {
  viewId: SyntaxViewId
  text: string
  cst: CanonCst
  style: StyleProfile
  spans: ProjectedItemSpan[]
  canonToView: Map<number, number>
  viewToCanon: Map<number, number>
  getPutOk: boolean
  wasmMs: number
  synRecoveryCount: number
  synWasmMs: number
}

export function projectDispWithLens(
  dispSource: string,
  viewId: SyntaxViewId,
  engine: LensWasmEngine,
  synEngine?: SynWasmEngine | null
): LensProjection {
  const cst = parseCanonicalCst(dispSource, synEngine)
  const metas = cst.items.map((it) => it.meta)
  const { style, elapsedMs: t1 } = engine.inferStyle(cst.indent, metas)
  const { ok: getPutOk, elapsedMs: t2 } = engine.verifyGetPut(metas)

  if (viewId === 'disp') {
    const lines = dispSource.split('\n')
    const canonToView = new Map<number, number>()
    const viewToCanon = new Map<number, number>()
    for (let i = 1; i <= lines.length; i++) {
      canonToView.set(i, i)
      viewToCanon.set(i, i)
    }
    return {
      viewId,
      text: dispSource,
      cst,
      style,
      spans: cst.items.map((it) => ({
        canonId: it.id,
        canonStartLine: it.startLine,
        canonEndLine: it.endLine,
        viewStartLine: it.startLine,
        viewEndLine: it.endLine,
        isEscape: it.needsEscape,
        recoveredMissing: it.recoveredMissing,
        synDiags: it.synDiags
      })),
      canonToView,
      viewToCanon,
      getPutOk,
      wasmMs: t1 + t2,
      synRecoveryCount: cst.synRecoveryCount,
      synWasmMs: cst.synWasmMs
    }
  }

  const outLines: string[] = []
  const spans: ProjectedItemSpan[] = []
  const canonToView = new Map<number, number>()
  const viewToCanon = new Map<number, number>()

  let canonLineCursor = 1
  for (const it of cst.items) {
    const triviaOut = translateTriviaToView(it.triviaBefore, viewId)
    for (const tl of triviaOut) {
      const vl = outLines.length + 1
      outLines.push(tl)
      canonToView.set(canonLineCursor, vl)
      viewToCanon.set(vl, canonLineCursor)
      canonLineCursor++
    }

    const viewStartLine = outLines.length + 1
    let rendered: string
    if (it.needsEscape) {
      rendered = formatEscapeIsland(it.rawText, viewId)
    } else {
      rendered = projectDispToView(it.repairedText ?? it.rawText, viewId).text
    }
    const rLines = rendered.split('\n')
    for (const rl of rLines) {
      const vl = outLines.length + 1
      outLines.push(rl)
      viewToCanon.set(vl, it.startLine)
    }
    const viewEndLine = outLines.length
    for (let c = it.startLine; c <= it.endLine; c++) {
      canonToView.set(c, viewStartLine)
    }
    canonLineCursor = it.endLine + 1
    spans.push({
      canonId: it.id,
      canonStartLine: it.startLine,
      canonEndLine: it.endLine,
      viewStartLine,
      viewEndLine,
      isEscape: it.needsEscape,
      recoveredMissing: it.recoveredMissing,
      synDiags: it.synDiags
    })
  }

  const trailingOut = translateTriviaToView(cst.trailingTrivia, viewId)
  for (const tl of trailingOut) {
    const vl = outLines.length + 1
    outLines.push(tl)
    canonToView.set(canonLineCursor, vl)
    viewToCanon.set(vl, canonLineCursor)
    canonLineCursor++
  }

  return {
    viewId,
    text: outLines.join('\n'),
    cst,
    style,
    spans,
    canonToView,
    viewToCanon,
    getPutOk,
    wasmMs: t1 + t2,
    synRecoveryCount: cst.synRecoveryCount,
    synWasmMs: cst.synWasmMs
  }
}

// ---- 4. Bidirectional Surface Expression & Item Parsers (all 5 views) -------

interface Tok {
  kind: 'id' | 'num' | 'str' | 'sym' | 'eof'
  val: string
}

function tokenizeViewExpr(src: string, lang: SyntaxViewId): Tok[] {
  const out: Tok[] = []
  let i = 0
  const n = src.length
  const cmt = commentPrefix(lang)
  while (i < n) {
    const ch = src[i]
    if (ch === ' ' || ch === '\t' || ch === '\r' || ch === '\n') {
      i++
      continue
    }
    if (src.startsWith(cmt, i)) {
      while (i < n && src[i] !== '\n') i++
      continue
    }
    if (ch === '"') {
      let j = i + 1
      let s = ''
      while (j < n && src[j] !== '"') {
        if (src[j] === '\\' && j + 1 < n) {
          j++
          const esc = src[j]
          s += esc === 'n' ? '\n' : esc === 't' ? '\t' : esc
        } else {
          s += src[j]
        }
        j++
      }
      if (j >= n) throw new Error('unterminated string')
      out.push({ kind: 'str', val: s })
      i = j + 1
      continue
    }
    if (/[0-9]/.test(ch)) {
      let j = i + 1
      while (j < n && /[0-9]/.test(src[j])) j++
      out.push({ kind: 'num', val: src.slice(i, j) })
      i = j
      continue
    }
    if (/[A-Za-z_]/.test(ch)) {
      let j = i + 1
      while (j < n && /[A-Za-z0-9_'.]/.test(src[j])) {
        if (src[j] === '.' && (j + 1 >= n || !/[A-Za-z_]/.test(src[j + 1]))) break
        j++
      }
      out.push({ kind: 'id', val: src.slice(i, j) })
      i = j
      continue
    }
    const two = src.slice(i, i + 2)
    if (['->', '=>', '::', '==', '!=', '&&', '||', '|>', ':=', '<-'].includes(two)) {
      out.push({ kind: 'sym', val: two })
      i += 2
      continue
    }
    out.push({ kind: 'sym', val: ch })
    i++
  }
  out.push({ kind: 'eof', val: '' })
  return out
}

class ExprParser {
  private i = 0
  constructor(
    private toks: Tok[],
    private lang: SyntaxViewId
  ) {}

  peek(off = 0): Tok {
    return this.toks[Math.min(this.i + off, this.toks.length - 1)]
  }
  next(): Tok {
    const t = this.peek()
    if (t.kind !== 'eof') this.i++
    return t
  }
  eatSym(s: string): boolean {
    if (this.peek().kind === 'sym' && this.peek().val === s) {
      this.i++
      return true
    }
    return false
  }
  eatId(s: string): boolean {
    if (this.peek().kind === 'id' && this.peek().val === s) {
      this.i++
      return true
    }
    return false
  }
  expectSym(s: string): void {
    if (!this.eatSym(s)) throw new Error(`expected '${s}', got '${this.peek().val}'`)
  }
  expectId(s: string): void {
    if (!this.eatId(s)) throw new Error(`expected '${s}', got '${this.peek().val}'`)
  }
  expectEof(): void {
    if (this.peek().kind !== 'eof') throw new Error(`unexpected token '${this.peek().val}'`)
  }

  parseExpr(): SharedAst {
    if (this.lang === 'scheme') return this.parseSchemeExpr()
    return this.parseTop()
  }

  private parseSchemeExpr(): SharedAst {
    const t = this.peek()
    if (t.kind === 'num') {
      this.next()
      return { tag: 'Num', n: Number(t.val) }
    }
    if (t.kind === 'str') {
      this.next()
      return { tag: 'Str', s: t.val }
    }
    if (t.kind === 'id') {
      this.next()
      return t.val === 't' ? { tag: 'Leaf' } : { tag: 'Var', name: t.val }
    }
    if (this.eatSym('(')) {
      const head = this.peek()
      if (head.kind === 'id' && head.val === 'lambda') {
        this.next()
        this.expectSym('(')
        const params: string[] = []
        while (!this.eatSym(')')) {
          const p = this.next()
          if (p.kind !== 'id') throw new Error('expected param name in lambda')
          params.push(p.val)
        }
        const body = this.parseSchemeExpr()
        this.expectSym(')')
        return { tag: 'Lam', params, body }
      }
      if (head.kind === 'id' && head.val === 'if') {
        this.next()
        const cond = this.parseSchemeExpr()
        const th = this.parseSchemeExpr()
        const el = this.parseSchemeExpr()
        this.expectSym(')')
        return { tag: 'If', cond, then: th, els: el }
      }
      if (head.kind === 'id' && head.val === 'list') {
        this.next()
        const elems: SharedAst[] = []
        while (!this.eatSym(')')) elems.push(this.parseSchemeExpr())
        return { tag: 'List', elems }
      }
      if (head.kind === 'sym' && ['==', '!=', '+', '-', '*', '&&', '||'].includes(head.val)) {
        const op = this.next().val
        const l = this.parseSchemeExpr()
        const r = this.parseSchemeExpr()
        this.expectSym(')')
        return { tag: 'Bin', op, l, r }
      }
      let fn = this.parseSchemeExpr()
      while (!this.eatSym(')')) {
        if (this.peek().kind === 'eof') throw new Error('unclosed (')
        fn = { tag: 'App', f: fn, x: this.parseSchemeExpr() }
      }
      return fn
    }
    throw new Error(`unexpected token '${t.val}'`)
  }

  private parseTop(): SharedAst {
    // Rust closure: |x, y| body
    if (this.lang === 'rust' && this.eatSym('|')) {
      const params: string[] = []
      if (!this.eatSym('|')) {
        do {
          const p = this.next()
          if (p.kind !== 'id') throw new Error('expected closure param')
          if (this.eatSym(':')) this.skipType()
          params.push(p.val)
        } while (this.eatSym(','))
        this.expectSym('|')
      }
      const body = this.eatSym('{') ? this.parseBracedBody() : this.parseTop()
      return { tag: 'Lam', params, body }
    }

    // Haskell lambda: \x y -> body
    if (this.lang === 'haskell' && this.eatSym('\\')) {
      const params: string[] = []
      while (this.peek().kind === 'id') params.push(this.next().val)
      if (params.length === 0) throw new Error('expected lambda param')
      this.expectSym('->')
      return { tag: 'Lam', params, body: this.parseTop() }
    }

    // Python lambda: lambda x, y: body
    if (this.lang === 'python' && this.eatId('lambda')) {
      const params: string[] = []
      if (!this.eatSym(':')) {
        do {
          const p = this.next()
          if (p.kind !== 'id') throw new Error('expected lambda param')
          params.push(p.val)
        } while (this.eatSym(','))
        this.expectSym(':')
      }
      return { tag: 'Lam', params, body: this.parseTop() }
    }

    // Elixir lambda: fn x, y -> body end
    if (this.lang === 'elixir' && this.eatId('fn')) {
      const params: string[] = []
      if (!this.eatSym('->')) {
        do {
          const p = this.next()
          if (p.kind !== 'id') throw new Error('expected fn param')
          params.push(p.val)
        } while (this.eatSym(','))
        this.expectSym('->')
      }
      const body = this.parseTop()
      this.expectId('end')
      return { tag: 'Lam', params, body }
    }

    // If expressions (Rust / Haskell / Elixir)
    if (this.peek().kind === 'id' && this.peek().val === 'if') {
      this.next()
      if (this.lang === 'rust') {
        const cond = this.parsePipe()
        this.expectSym('{')
        const th = this.parseBracedBody()
        this.expectId('else')
        this.expectSym('{')
        const el = this.parseBracedBody()
        return { tag: 'If', cond, then: th, els: el }
      }
      if (this.lang === 'haskell') {
        const cond = this.parsePipe()
        this.expectId('then')
        const th = this.parseTop()
        this.expectId('else')
        const el = this.parseTop()
        return { tag: 'If', cond, then: th, els: el }
      }
      if (this.lang === 'elixir') {
        const cond = this.parsePipe()
        if (this.eatSym(',')) {
          this.expectId('do')
          this.expectSym(':')
          const th = this.parseTop()
          this.expectSym(',')
          this.expectId('else')
          this.expectSym(':')
          const el = this.parseTop()
          return { tag: 'If', cond, then: th, els: el }
        }
        this.expectId('do')
        const th = this.parseTop()
        this.expectId('else')
        const el = this.parseTop()
        this.expectId('end')
        return { tag: 'If', cond, then: th, els: el }
      }
    }

    const base = this.parsePipe()

    // Python ternary: `then_expr if cond else else_expr`
    if (this.lang === 'python' && this.eatId('if')) {
      const cond = this.parsePipe()
      this.expectId('else')
      const els = this.parseTop()
      return { tag: 'If', cond, then: base, els }
    }

    return base
  }

  private parseBracedBody(): SharedAst {
    const e = this.parseTop()
    this.eatSym(';')
    this.expectSym('}')
    return e
  }

  private skipType(): void {
    let depth = 0
    while (this.peek().kind !== 'eof') {
      const t = this.peek()
      if (depth === 0 && t.kind === 'sym' && [',', '|', ')', '{', '='].includes(t.val)) break
      if (t.kind === 'sym' && ['(', '[', '{'].includes(t.val)) depth++
      else if (t.kind === 'sym' && [')', ']', '}'].includes(t.val)) depth--
      this.next()
    }
  }

  private parsePipe(): SharedAst {
    let left = this.parseOr()
    while (this.eatSym('|>')) {
      const fn = this.parseOr()
      left = { tag: 'Pipe', x: left, f: fn }
    }
    return left
  }

  private parseOr(): SharedAst {
    let left = this.parseAnd()
    while (this.eatSym('||') || (this.lang === 'python' && this.eatId('or'))) {
      left = { tag: 'Bin', op: '||', l: left, r: this.parseAnd() }
    }
    return left
  }

  private parseAnd(): SharedAst {
    let left = this.parseEq()
    while (this.eatSym('&&') || (this.lang === 'python' && this.eatId('and'))) {
      left = { tag: 'Bin', op: '&&', l: left, r: this.parseEq() }
    }
    return left
  }

  private parseEq(): SharedAst {
    let left = this.parseAdd()
    while (this.peek().kind === 'sym' && (this.peek().val === '==' || this.peek().val === '!=')) {
      const op = this.next().val
      left = { tag: 'Bin', op, l: left, r: this.parseAdd() }
    }
    return left
  }

  private parseAdd(): SharedAst {
    let left = this.parseMul()
    while (this.peek().kind === 'sym' && (this.peek().val === '+' || this.peek().val === '-')) {
      const op = this.next().val
      left = { tag: 'Bin', op, l: left, r: this.parseMul() }
    }
    return left
  }

  private parseMul(): SharedAst {
    let left = this.parseApp()
    while (this.peek().kind === 'sym' && this.peek().val === '*') {
      const op = this.next().val
      left = { tag: 'Bin', op, l: left, r: this.parseApp() }
    }
    return left
  }

  private parseApp(): SharedAst {
    let cur = this.parseAtom()
    if (this.lang === 'haskell') {
      // Juxtaposition application in Haskell
      while (this.canStartAtom()) {
        cur = { tag: 'App', f: cur, x: this.parseAtom() }
      }
      return cur
    }
    // Call-style `f(a, b)` in Rust / Python / Elixir
    while (this.eatSym('(')) {
      if (this.eatSym(')')) {
        cur = { tag: 'App', f: cur, x: { tag: 'Leaf' } }
      } else {
        do {
          cur = { tag: 'App', f: cur, x: this.parseTop() }
        } while (this.eatSym(','))
        this.expectSym(')')
      }
    }
    return cur
  }

  private canStartAtom(): boolean {
    const t = this.peek()
    if (t.kind === 'num' || t.kind === 'str') return true
    if (t.kind === 'sym' && (t.val === '(' || t.val === '[')) return true
    if (t.kind === 'id' && !['then', 'else', 'in', 'end', 'do', 'if', 'and', 'or'].includes(t.val)) return true
    return false
  }

  private parseAtom(): SharedAst {
    const t = this.peek()
    if (t.kind === 'num') {
      this.next()
      return { tag: 'Num', n: Number(t.val) }
    }
    if (t.kind === 'str') {
      this.next()
      return { tag: 'Str', s: t.val }
    }
    if (t.kind === 'id') {
      this.next()
      if (t.val === 't') return { tag: 'Leaf' }
      if (t.val === 'True' && this.lang === 'python') return { tag: 'Var', name: 'true' }
      if (t.val === 'False' && this.lang === 'python') return { tag: 'Var', name: 'false' }
      return { tag: 'Var', name: t.val }
    }
    if (this.eatSym('(')) {
      const inner = this.parseTop()
      this.expectSym(')')
      return inner
    }
    if (this.eatSym('[')) {
      const elems: SharedAst[] = []
      if (!this.eatSym(']')) {
        do {
          elems.push(this.parseTop())
        } while (this.eatSym(','))
        this.expectSym(']')
      }
      return { tag: 'List', elems }
    }
    throw new Error(`expected expression, got '${t.val || 'end of input'}'`)
  }
}

export function parseViewExpr(src: string, lang: SyntaxViewId): SharedAst {
  const toks = tokenizeViewExpr(src, lang)
  const p = new ExprParser(toks, lang)
  const ast = p.parseExpr()
  p.expectEof()
  return ast
}

/// Convert a Rust/Python/Haskell type string back into canonical Disp type syntax.
function normalizeViewTypeToDisp(ty: string, lang: SyntaxViewId): string {
  let s = ty.trim()
  if (lang === 'rust') {
    // `fn(A, B) -> C` -> `(A -> B -> C)`
    s = s.replace(/fn\s*\(([^()]*)\)\s*->\s*([^,)]+)/g, (_m, args: string, ret: string) => {
      const parts = args
        .split(',')
        .map((x) => x.trim())
        .filter(Boolean)
      return parts.length > 0 ? `(${parts.join(' -> ')} -> ${ret.trim()})` : ret.trim()
    })
  } else if (lang === 'python') {
    // `Callable[[A, B], C]` -> `(A -> B -> C)`
    s = s.replace(/Callable\s*\[\s*\[([^\]]*)\]\s*,\s*([^\]]+)\]/g, (_m, args: string, ret: string) => {
      const parts = args
        .split(',')
        .map((x) => x.trim())
        .filter(Boolean)
      return parts.length > 0 ? `(${parts.join(' -> ')} -> ${ret.trim()})` : ret.trim()
    })
  }
  // Strip redundant outer parens if balanced
  if (s.startsWith('(') && s.endsWith(')')) {
    let d = 0
    let outer = true
    for (let i = 0; i < s.length - 1; i++) {
      if (s[i] === '(') d++
      else if (s[i] === ')') d--
      if (d === 0) {
        outer = false
        break
      }
    }
    if (outer) s = s.slice(1, -1).trim()
  }
  return s
}

function extractBalancedParen(s: string, openIdx: number): { inside: string; afterIdx: number } | null {
  if (s[openIdx] !== '(') return null
  let depth = 0
  let inStr = false
  for (let i = openIdx; i < s.length; i++) {
    const ch = s[i]
    if (ch === '"' && s[i - 1] !== '\\') inStr = !inStr
    if (!inStr) {
      if (ch === '(') depth++
      else if (ch === ')') {
        depth--
        if (depth === 0) return { inside: s.slice(openIdx + 1, i), afterIdx: i + 1 }
      }
    }
  }
  return null
}

function joinDispFnType(paramTypes: string[], retType: string): string {
  const wrapped = paramTypes.map((pt) => (pt.includes('->') && !pt.startsWith('(') ? `(${pt})` : pt))
  return `${wrapped.join(' -> ')} -> ${retType}`
}

function splitTopLevelCommas(s: string): string[] {
  const out: string[] = []
  let cur = ''
  let depth = 0
  let inStr = false
  for (let i = 0; i < s.length; i++) {
    const ch = s[i]
    if (ch === '"' && s[i - 1] !== '\\') inStr = !inStr
    if (!inStr) {
      if (ch === '(' || ch === '[' || ch === '{') depth++
      else if (ch === ')' || ch === ']' || ch === '}') depth--
      else if (ch === ',' && depth === 0) {
        out.push(cur.trim())
        cur = ''
        continue
      }
    }
    cur += ch
  }
  if (cur.trim()) out.push(cur.trim())
  return out
}

function splitTopLevelOp(s: string, op: string): [string, string] | null {
  let depth = 0
  let inStr = false
  for (let i = 0; i <= s.length - op.length; i++) {
    const ch = s[i]
    if (ch === '"' && s[i - 1] !== '\\') inStr = !inStr
    if (!inStr) {
      if (ch === '(' || ch === '[' || ch === '{') depth++
      else if (ch === ')' || ch === ']' || ch === '}') depth--
      else if (depth === 0 && s.startsWith(op, i)) {
        // Avoid matching `==` when looking for `=` or `!=`
        if (op === '=' && (s[i + 1] === '=' || s[i - 1] === '=' || s[i - 1] === '!' || s[i - 1] === ':')) continue
        return [s.slice(0, i).trim(), s.slice(i + op.length).trim()]
      }
    }
  }
  return null
}

// ---- 5. View Buffer Itemizer & Reverse Parser -------------------------------

export interface ParsedViewItem {
  viewStartLine: number
  viewEndLine: number
  triviaBefore: string[]
  rawViewText: string
  meta: ViewItemMeta
  /** Parsed data needed to emit canonical Disp on Update/Insert */
  payload?:
    | { kind: 'open'; path: string; raw: boolean }
    | { kind: 'test'; lhs: SharedAst; rhs: SharedAst }
    | { kind: 'def'; name: string; isLet: boolean; typeText: string | null; body: SharedAst }
    | { kind: 'escape'; rawDisp: string }
  parseError?: string
}

function parseSingleViewItem(
  rawText: string,
  lang: SyntaxViewId,
  viewStartLine: number,
  viewEndLine: number,
  triviaBefore: string[],
  hintId: number | null
): ParsedViewItem {
  const trimmed = rawText.trim()
  const fail = (err: string): ParsedViewItem => ({
    viewStartLine,
    viewEndLine,
    triviaBefore,
    rawViewText: rawText,
    parseError: err,
    meta: {
      hintId,
      name: '',
      kind: 'hole',
      parsedOk: false,
      ast: { tag: 'Leaf' },
      isEscape: false,
      hasType: false,
      curried: false
    }
  })

  try {
    // 1. Escape islands (`/* @disp ... */`, `{- @disp ... -}`, `# @disp ...`, `; @disp ...`)
    const escRust = trimmed.match(/^\/\*\s*@disp\s+([\s\S]*?)\s*\*\/$/)
    if (escRust) {
      const rawDisp = escRust[1].trim()
      return {
        viewStartLine,
        viewEndLine,
        triviaBefore,
        rawViewText: rawText,
        payload: { kind: 'escape', rawDisp },
        meta: { hintId, name: '', kind: 'raw', parsedOk: true, ast: { tag: 'Raw', key: rawDisp }, isEscape: true, hasType: false, curried: false }
      }
    }
    const escHs = trimmed.match(/^\{-\s*@disp\s+([\s\S]*?)\s*-\}$/)
    if (escHs) {
      const rawDisp = escHs[1].trim()
      return {
        viewStartLine,
        viewEndLine,
        triviaBefore,
        rawViewText: rawText,
        payload: { kind: 'escape', rawDisp },
        meta: { hintId, name: '', kind: 'raw', parsedOk: true, ast: { tag: 'Raw', key: rawDisp }, isEscape: true, hasType: false, curried: false }
      }
    }
    const escLine = trimmed.match(/^(?:#|;)\s*@disp\s+(.+)$/)
    if (escLine) {
      const rawDisp = escLine[1].trim()
      return {
        viewStartLine,
        viewEndLine,
        triviaBefore,
        rawViewText: rawText,
        payload: { kind: 'escape', rawDisp },
        meta: { hintId, name: '', kind: 'raw', parsedOk: true, ast: { tag: 'Raw', key: rawDisp }, isEscape: true, hasType: false, curried: false }
      }
    }
    const escBlock = trimmed.match(/^(?:#|;)\s*@disp-begin\n([\s\S]*?)\n(?:#|;)\s*@disp-end$/)
    if (escBlock) {
      const cmt = commentPrefix(lang)
      const re = new RegExp(`^${cmt.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')}\\s?`)
      const rawDisp = escBlock[1]
        .split('\n')
        .map((l) => l.replace(re, ''))
        .join('\n')
        .trim()
      return {
        viewStartLine,
        viewEndLine,
        triviaBefore,
        rawViewText: rawText,
        payload: { kind: 'escape', rawDisp },
        meta: { hintId, name: '', kind: 'raw', parsedOk: true, ast: { tag: 'Raw', key: rawDisp }, isEscape: true, hasType: false, curried: false }
      }
    }

    // 2. Per-language top-level items
    if (lang === 'rust') {
      const useM = trimmed.match(/^use\s+(raw\s+)?"([^"]+)";?$/)
      if (useM) {
        const raw = Boolean(useM[1])
        const path = useM[2]
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'open', path, raw },
          meta: {
            hintId,
            name: '',
            kind: 'open',
            parsedOk: true,
            ast: { tag: 'Bin', op: raw ? 'open_raw' : 'open', l: { tag: 'Str', s: path }, r: { tag: 'Leaf' } },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const assertM = trimmed.match(/^assert_eq!\s*\(([\s\S]+)\);?$/)
      if (assertM) {
        const parts = splitTopLevelCommas(assertM[1])
        if (parts.length !== 2) return fail('assert_eq! requires 2 arguments')
        const lhs = parseViewExpr(parts[0], 'rust')
        const rhs = parseViewExpr(parts[1], 'rust')
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'test', lhs, rhs },
          meta: {
            hintId,
            name: '',
            kind: 'test',
            parsedOk: true,
            ast: { tag: 'Bin', op: 'test_eq', l: lhs, r: rhs },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const fnHead = trimmed.match(/^(?:(pub)\s+)?fn\s+([A-Za-z_][\w']*)\s*\(/)
      if (fnHead) {
        const paren = extractBalancedParen(trimmed, fnHead[0].length - 1)
        if (paren) {
          const rest = trimmed.slice(paren.afterIdx).trim()
          const tailM = rest.match(/^(?:->\s*([^{]+?)\s*)?\{\s*([\s\S]*?)\s*\}$/)
          if (tailM) {
            const isLet = !fnHead[1]
            const name = fnHead[2]
            const rawParams = splitTopLevelCommas(paren.inside)
            const paramNames: string[] = []
            const paramTypes: string[] = []
            let allTyped = rawParams.length > 0
            for (const rp of rawParams) {
              const ci = rp.indexOf(':')
              if (ci >= 0) {
                paramNames.push(rp.slice(0, ci).trim())
                paramTypes.push(normalizeViewTypeToDisp(rp.slice(ci + 1), 'rust'))
              } else {
                paramNames.push(rp.trim())
                allTyped = false
              }
            }
            const retType = tailM[1] ? normalizeViewTypeToDisp(tailM[1], 'rust') : null
            const typeText = allTyped && retType ? joinDispFnType(paramTypes, retType) : retType
            const bodyExpr = parseViewExpr(tailM[2].replace(/;\s*$/, ''), 'rust')
            const fnAst: SharedAst = paramNames.length > 0 ? { tag: 'Lam', params: paramNames, body: bodyExpr } : bodyExpr
            const fullAst: SharedAst = typeText ? { tag: 'Bin', op: 'typed', l: { tag: 'Str', s: typeText }, r: fnAst } : fnAst
            return {
              viewStartLine,
              viewEndLine,
              triviaBefore,
              rawViewText: rawText,
              payload: { kind: 'def', name, isLet, typeText, body: fnAst },
              meta: {
                hintId,
                name,
                kind: isLet ? 'let' : 'def',
                parsedOk: true,
                ast: fullAst,
                isEscape: false,
                hasType: typeText != null,
                curried: false
              }
            }
          }
        }
      }
      const valM = trimmed.match(/^(const|let)\s+([A-Za-z_][\w']*)(?:\s*:\s*([^=]+?))?\s*=\s*([\s\S]+?);?$/)
      if (valM) {
        const isLet = valM[1] === 'let'
        const name = valM[2]
        const typeText = valM[3] ? normalizeViewTypeToDisp(valM[3], 'rust') : null
        const body = parseViewExpr(valM[4], 'rust')
        const fullAst: SharedAst = typeText ? { tag: 'Bin', op: 'typed', l: { tag: 'Str', s: typeText }, r: body } : body
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'def', name, isLet, typeText, body },
          meta: {
            hintId,
            name,
            kind: isLet ? 'let' : 'def',
            parsedOk: true,
            ast: fullAst,
            isEscape: false,
            hasType: typeText != null,
            curried: false
          }
        }
      }
      return fail('incomplete Rust item')
    }

    if (lang === 'haskell') {
      const impM = trimmed.match(/^import\s+(raw\s+)?"([^"]+)"$/)
      if (impM) {
        const raw = Boolean(impM[1])
        const path = impM[2]
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'open', path, raw },
          meta: {
            hintId,
            name: '',
            kind: 'open',
            parsedOk: true,
            ast: { tag: 'Bin', op: raw ? 'open_raw' : 'open', l: { tag: 'Str', s: path }, r: { tag: 'Leaf' } },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const testM = trimmed.match(/^test\s+([\s\S]+)$/)
      if (testM) {
        const pair = splitTopLevelOp(testM[1], '==') ?? splitTopLevelOp(testM[1], '=')
        if (!pair) return fail('expected == in Haskell test')
        const lhs = parseViewExpr(pair[0], 'haskell')
        const rhs = parseViewExpr(pair[1], 'haskell')
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'test', lhs, rhs },
          meta: {
            hintId,
            name: '',
            kind: 'test',
            parsedOk: true,
            ast: { tag: 'Bin', op: 'test_eq', l: lhs, r: rhs },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      // Optional paired type signature line: `name :: Type\nname a b = body`
      const itemLines = trimmed.split('\n')
      let typeText: string | null = null
      let defLine = trimmed
      if (itemLines.length >= 2) {
        const sigM = itemLines[0].trim().match(/^([A-Za-z_][\w']*)\s*::\s*(.+)$/)
        if (sigM) {
          typeText = normalizeViewTypeToDisp(sigM[2], 'haskell')
          defLine = itemLines.slice(1).join('\n').trim()
        }
      }
      const eqSplit = splitTopLevelOp(defLine, '=')
      if (eqSplit) {
        let lhsHead = eqSplit[0]
        const rhsStr = eqSplit[1]
        if (!rhsStr) return fail('expected body after =')
        const inlineSig = lhsHead.match(/^([A-Za-z_][\w']*)\s*::\s*(.+)$/)
        let name: string
        let params: string[] = []
        if (inlineSig) {
          name = inlineSig[1]
          typeText = normalizeViewTypeToDisp(inlineSig[2], 'haskell')
        } else {
          const words = lhsHead.split(/\s+/).filter(Boolean)
          if (words.length === 0 || !/^[A-Za-z_][\w']*$/.test(words[0])) return fail('invalid Haskell definition head')
          name = words[0]
          params = words.slice(1)
        }
        const rhsAst = parseViewExpr(rhsStr, 'haskell')
        const fnAst: SharedAst = params.length > 0 ? { tag: 'Lam', params, body: rhsAst } : rhsAst
        const fullAst: SharedAst = typeText ? { tag: 'Bin', op: 'typed', l: { tag: 'Str', s: typeText }, r: fnAst } : fnAst
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'def', name, isLet: false, typeText, body: fnAst },
          meta: {
            hintId,
            name,
            kind: 'def',
            parsedOk: true,
            ast: fullAst,
            isEscape: false,
            hasType: typeText != null,
            curried: params.length > 1
          }
        }
      }
      return fail('incomplete Haskell item')
    }

    if (lang === 'python') {
      const fromM = trimmed.match(/^from\s+"([^"]+)"\s+import\s+\*(?:\s*#\s*(raw))?$/)
      if (fromM) {
        const path = fromM[1]
        const raw = Boolean(fromM[2])
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'open', path, raw },
          meta: {
            hintId,
            name: '',
            kind: 'open',
            parsedOk: true,
            ast: { tag: 'Bin', op: raw ? 'open_raw' : 'open', l: { tag: 'Str', s: path }, r: { tag: 'Leaf' } },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const assertM = trimmed.match(/^assert\s+([\s\S]+)$/)
      if (assertM) {
        const pair = splitTopLevelOp(assertM[1], '==')
        if (!pair) return fail('expected == in Python assert')
        const lhs = parseViewExpr(pair[0], 'python')
        const rhs = parseViewExpr(pair[1], 'python')
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'test', lhs, rhs },
          meta: {
            hintId,
            name: '',
            kind: 'test',
            parsedOk: true,
            ast: { tag: 'Bin', op: 'test_eq', l: lhs, r: rhs },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const defHead = trimmed.match(/^def\s+([A-Za-z_][\w']*)\s*\(/)
      if (defHead) {
        const paren = extractBalancedParen(trimmed, defHead[0].length - 1)
        if (paren) {
          const rest = trimmed.slice(paren.afterIdx).trim()
          const tailM = rest.match(/^(?:->\s*([^:]+?)\s*)?:\s*(?:return\s+)?([\s\S]+)$/)
          if (tailM) {
            const name = defHead[1]
            const rawParams = splitTopLevelCommas(paren.inside)
            const paramNames: string[] = []
            const paramTypes: string[] = []
            let allTyped = rawParams.length > 0
            for (const rp of rawParams) {
              const ci = rp.indexOf(':')
              if (ci >= 0) {
                paramNames.push(rp.slice(0, ci).trim())
                paramTypes.push(normalizeViewTypeToDisp(rp.slice(ci + 1), 'python'))
              } else {
                paramNames.push(rp.trim())
                allTyped = false
              }
            }
            const retType = tailM[1] ? normalizeViewTypeToDisp(tailM[1], 'python') : null
            const typeText = allTyped && retType ? joinDispFnType(paramTypes, retType) : retType
            const bodyExpr = parseViewExpr(tailM[2], 'python')
            const fnAst: SharedAst = paramNames.length > 0 ? { tag: 'Lam', params: paramNames, body: bodyExpr } : bodyExpr
            const fullAst: SharedAst = typeText ? { tag: 'Bin', op: 'typed', l: { tag: 'Str', s: typeText }, r: fnAst } : fnAst
            return {
              viewStartLine,
              viewEndLine,
              triviaBefore,
              rawViewText: rawText,
              payload: { kind: 'def', name, isLet: false, typeText, body: fnAst },
              meta: {
                hintId,
                name,
                kind: 'def',
                parsedOk: true,
                ast: fullAst,
                isEscape: false,
                hasType: typeText != null,
                curried: false
              }
            }
          }
        }
      }
      const assignM = trimmed.match(/^([A-Za-z_][\w']*)(?:\s*:\s*([^=]+?))?\s*=\s*([\s\S]+)$/)
      if (assignM) {
        const name = assignM[1]
        const typeText = assignM[2] ? normalizeViewTypeToDisp(assignM[2], 'python') : null
        const body = parseViewExpr(assignM[3], 'python')
        const fullAst: SharedAst = typeText ? { tag: 'Bin', op: 'typed', l: { tag: 'Str', s: typeText }, r: body } : body
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'def', name, isLet: false, typeText, body },
          meta: {
            hintId,
            name,
            kind: 'def',
            parsedOk: true,
            ast: fullAst,
            isEscape: false,
            hasType: typeText != null,
            curried: false
          }
        }
      }
      return fail('incomplete Python item')
    }

    if (lang === 'elixir') {
      const impM = trimmed.match(/^import\s+"([^"]+)"(?:\s*#\s*(raw))?$/)
      if (impM) {
        const path = impM[1]
        const raw = Boolean(impM[2])
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'open', path, raw },
          meta: {
            hintId,
            name: '',
            kind: 'open',
            parsedOk: true,
            ast: { tag: 'Bin', op: raw ? 'open_raw' : 'open', l: { tag: 'Str', s: path }, r: { tag: 'Leaf' } },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const assertM = trimmed.match(/^assert\s+([\s\S]+)$/)
      if (assertM) {
        const pair = splitTopLevelOp(assertM[1], '==')
        if (!pair) return fail('expected == in Elixir assert')
        const lhs = parseViewExpr(pair[0], 'elixir')
        const rhs = parseViewExpr(pair[1], 'elixir')
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'test', lhs, rhs },
          meta: {
            hintId,
            name: '',
            kind: 'test',
            parsedOk: true,
            ast: { tag: 'Bin', op: 'test_eq', l: lhs, r: rhs },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const defM = trimmed.match(/^(def|defp)\s+([A-Za-z_][\w']*)\s*\(([^)]*)\)\s*,\s*do:\s*([\s\S]+)$/)
      if (defM) {
        const isLet = defM[1] === 'defp'
        const name = defM[2]
        const params = splitTopLevelCommas(defM[3]).filter(Boolean)
        const bodyExpr = parseViewExpr(defM[4], 'elixir')
        const fnAst: SharedAst = params.length > 0 ? { tag: 'Lam', params, body: bodyExpr } : bodyExpr
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'def', name, isLet, typeText: null, body: fnAst },
          meta: {
            hintId,
            name,
            kind: isLet ? 'let' : 'def',
            parsedOk: true,
            ast: fnAst,
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const assignM = trimmed.match(/^([A-Za-z_][\w']*)\s*=\s*([\s\S]+)$/)
      if (assignM) {
        const name = assignM[1]
        const body = parseViewExpr(assignM[2], 'elixir')
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'def', name, isLet: false, typeText: null, body },
          meta: {
            hintId,
            name,
            kind: 'def',
            parsedOk: true,
            ast: body,
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      return fail('incomplete Elixir item')
    }

    if (lang === 'scheme') {
      const openM = trimmed.match(/^\(\s*open\s+\(\s*(use_raw|use)\s+"([^"]+)"\s*\)\s*\)$/)
      if (openM) {
        const raw = openM[1] === 'use_raw'
        const path = openM[2]
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'open', path, raw },
          meta: {
            hintId,
            name: '',
            kind: 'open',
            parsedOk: true,
            ast: { tag: 'Bin', op: raw ? 'open_raw' : 'open', l: { tag: 'Str', s: path }, r: { tag: 'Leaf' } },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const testM = trimmed.match(/^\(\s*test\s+([\s\S]+)\)$/)
      if (testM) {
        const toks = tokenizeViewExpr(testM[1], 'scheme')
        const p = new ExprParser(toks, 'scheme')
        const lhs = p.parseExpr()
        const rhs = p.parseExpr()
        p.expectEof()
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'test', lhs, rhs },
          meta: {
            hintId,
            name: '',
            kind: 'test',
            parsedOk: true,
            ast: { tag: 'Bin', op: 'test_eq', l: lhs, r: rhs },
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const defFnM = trimmed.match(/^\(\s*define\s+\(\s*([A-Za-z_][\w']*)([^)]*)\)\s+([\s\S]+)\)$/)
      if (defFnM) {
        const name = defFnM[1]
        const params = defFnM[2].trim().split(/\s+/).filter(Boolean)
        const bodyExpr = parseViewExpr(defFnM[3], 'scheme')
        const fnAst: SharedAst = params.length > 0 ? { tag: 'Lam', params, body: bodyExpr } : bodyExpr
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'def', name, isLet: false, typeText: null, body: fnAst },
          meta: {
            hintId,
            name,
            kind: 'def',
            parsedOk: true,
            ast: fnAst,
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      const defValM = trimmed.match(/^\(\s*define\s+([A-Za-z_][\w']*)\s+([\s\S]+)\)$/)
      if (defValM) {
        const name = defValM[1]
        const body = parseViewExpr(defValM[2], 'scheme')
        return {
          viewStartLine,
          viewEndLine,
          triviaBefore,
          rawViewText: rawText,
          payload: { kind: 'def', name, isLet: false, typeText: null, body },
          meta: {
            hintId,
            name,
            kind: 'def',
            parsedOk: true,
            ast: body,
            isEscape: false,
            hasType: false,
            curried: false
          }
        }
      }
      return fail('incomplete Scheme item')
    }

    return fail('unsupported view')
  } catch (e) {
    return fail(e instanceof Error ? e.message : String(e))
  }
}

/// Split an edited view buffer into logical items (preserving comments/blanks, multi-line
/// `@disp` escape islands, Haskell `sig + def` pairs, and balanced brace/paren blocks).
export function parseViewBuffer(
  viewText: string,
  lang: SyntaxViewId,
  prevSpans?: readonly ProjectedItemSpan[],
  oldItems?: readonly CanonCstItem[]
): { items: ParsedViewItem[]; trailingTrivia: string[] } {
  const lines = viewText.split('\n')
  const cmt = commentPrefix(lang)
  const items: ParsedViewItem[] = []
  let pendingTrivia: string[] = []
  let i = 0
  let lineDelta = 0

  const spanByCanonId = new Map((prevSpans ?? []).map((s) => [s.canonId, s]))
  const oldIdByName = new Map((oldItems ?? []).filter((o) => o.name).map((o) => [o.name, o.id]))

  const hintForLine = (lineNum: number): number | null => {
    if (!prevSpans) return null
    const adj = lineNum - lineDelta
    const hit = prevSpans.find((s) => adj >= s.viewStartLine && adj <= s.viewEndLine)
    return hit ? hit.canonId : null
  }

  const pushItem = (vi: ParsedViewItem) => {
    items.push(vi)
    // Track line shift dynamically as known items pass so insertions/deletions above
    // never misalign anonymous tests or mid-keystroke PendingHoles below!
    if (vi.meta.name && oldIdByName.has(vi.meta.name)) {
      const sp = spanByCanonId.get(oldIdByName.get(vi.meta.name)!)
      if (sp) lineDelta = vi.viewEndLine - sp.viewEndLine
    } else if (vi.meta.isEscape && vi.meta.hintId != null) {
      const sp = spanByCanonId.get(vi.meta.hintId)
      if (sp) lineDelta = vi.viewEndLine - sp.viewEndLine
    }
  }

  while (i < lines.length) {
    const raw = lines[i]
    const trimmed = raw.trim()

    // Blank line
    if (!trimmed) {
      pendingTrivia.push(raw)
      i++
      continue
    }

    // Multi-line escape islands
    if (lang === 'rust' && trimmed.startsWith('/* @disp')) {
      const start = i + 1
      let end = i
      while (end < lines.length && !lines[end].includes('*/')) end++
      const text = lines.slice(i, Math.min(end + 1, lines.length)).join('\n')
      pushItem(parseSingleViewItem(text, lang, start, end + 1, pendingTrivia, hintForLine(start)))
      pendingTrivia = []
      i = end + 1
      continue
    }
    if (lang === 'haskell' && trimmed.startsWith('{- @disp')) {
      const start = i + 1
      let end = i
      while (end < lines.length && !lines[end].includes('-}')) end++
      const text = lines.slice(i, Math.min(end + 1, lines.length)).join('\n')
      pushItem(parseSingleViewItem(text, lang, start, end + 1, pendingTrivia, hintForLine(start)))
      pendingTrivia = []
      i = end + 1
      continue
    }
    if ((lang === 'python' || lang === 'elixir' || lang === 'scheme') && /^(?:#|;)\s*@disp-begin\s*$/.test(trimmed)) {
      const start = i + 1
      let end = i + 1
      while (end < lines.length && !/^(?:#|;)\s*@disp-end\s*$/.test(lines[end].trim())) end++
      const text = lines.slice(i, Math.min(end + 1, lines.length)).join('\n')
      pushItem(parseSingleViewItem(text, lang, start, end + 1, pendingTrivia, hintForLine(start)))
      pendingTrivia = []
      i = end + 1
      continue
    }
    if ((lang === 'python' || lang === 'elixir' || lang === 'scheme') && /^(?:#|;)\s*@disp\s+/.test(trimmed)) {
      const start = i + 1
      pushItem(parseSingleViewItem(raw, lang, start, start, pendingTrivia, hintForLine(start)))
      pendingTrivia = []
      i++
      continue
    }

    // Ordinary comment line (not an escape island)
    if (trimmed.startsWith(cmt)) {
      pendingTrivia.push(raw)
      i++
      continue
    }

    // Haskell paired signature + def lines (`foo :: A -> B\nfoo x = ...`)
    if (lang === 'haskell') {
      const sigM = trimmed.match(/^([A-Za-z_][\w']*)\s*::\s*.+$/)
      if (sigM && i + 1 < lines.length) {
        const nextLine = lines[i + 1].trim()
        if (nextLine.startsWith(sigM[1]) && nextLine.includes('=')) {
          const start = i + 1
          const text = `${raw}\n${lines[i + 1]}`
          pushItem(parseSingleViewItem(text, lang, start, start + 1, pendingTrivia, hintForLine(start)))
          pendingTrivia = []
          i += 2
          continue
        }
      }
    }

    // Accumulate balanced parens/braces/brackets for multi-line items
    const start = i + 1
    let end = i
    let depth = 0
    const countDelim = (s: string) => {
      let inStr = false
      for (let k = 0; k < s.length; k++) {
        if (s[k] === '"' && s[k - 1] !== '\\') inStr = !inStr
        if (!inStr) {
          if (s[k] === '(' || s[k] === '{' || s[k] === '[') depth++
          else if (s[k] === ')' || s[k] === '}' || s[k] === ']') depth--
        }
      }
    }
    const startsTopLevelItem = (s: string): boolean =>
      /^(?:pub\s+fn|fn|const|let|use|assert_eq!|assert|def|defp|from|import|test|\(define|\(test|\(open|\/\*|{-|#|;)/.test(
        s.trim()
      )
    countDelim(raw)
    while (depth > 0 && end + 1 < lines.length) {
      const nxt = lines[end + 1].trim()
      if (!nxt || startsTopLevelItem(nxt)) break
      end++
      countDelim(lines[end])
    }
    const text = lines.slice(i, end + 1).join('\n')
    pushItem(parseSingleViewItem(text, lang, start, end + 1, pendingTrivia, hintForLine(start)))
    pendingTrivia = []
    i = end + 1
  }

  return { items, trailingTrivia: pendingTrivia }
}

// ---- 6. Canonical Disp Printer for Patched / Inserted Items -----------------

export function printSharedAstToDisp(e: SharedAst, parens = false): string {
  switch (e.tag) {
    case 'Leaf':
      return 't'
    case 'Num':
      return String(e.n)
    case 'Str':
      return JSON.stringify(e.s)
    case 'Var':
      return e.name
    case 'List':
      return `[${e.elems.map((el) => printSharedAstToDisp(el, false)).join(', ')}]`
    case 'Pipe': {
      const s = `${printSharedAstToDisp(e.x, false)} |> ${printSharedAstToDisp(e.f, false)}`
      return parens ? `(${s})` : s
    }
    case 'Bin': {
      const s = `${printSharedAstToDisp(e.l, true)} ${e.op} ${printSharedAstToDisp(e.r, true)}`
      return parens ? `(${s})` : s
    }
    case 'If': {
      const s = `if (${printSharedAstToDisp(e.cond, false)}) { ${printSharedAstToDisp(e.then, false)} } else { ${printSharedAstToDisp(e.els, false)} }`
      return parens ? `(${s})` : s
    }
    case 'Lam': {
      const s = `{${e.params.join(', ')}} => ${printSharedAstToDisp(e.body, false)}`
      return parens ? `(${s})` : s
    }
    case 'App': {
      // Collect call-style args `f(a, b)`
      const args: SharedAst[] = []
      let cur: SharedAst = e
      while (cur.tag === 'App') {
        args.push(cur.x)
        cur = cur.f
      }
      args.reverse()
      const head = printSharedAstToDisp(cur, cur.tag === 'Lam' || cur.tag === 'If' || cur.tag === 'Bin')
      return `${head}(${args.map((a) => printSharedAstToDisp(a, false)).join(', ')})`
    }
    case 'Raw':
      return e.key
  }
}

function emitCanonicalItem(
  vi: ParsedViewItem,
  opts: { isLet: boolean; curried: boolean; typeText: string | null; style: StyleProfile },
  engine: LensWasmEngine
): string {
  const p = vi.payload
  if (!p) return vi.rawViewText
  if (p.kind === 'escape') return p.rawDisp
  if (p.kind === 'open') {
    return `open use ${p.raw ? 'raw ' : ''}${JSON.stringify(p.path)}`
  }
  if (p.kind === 'test') {
    const itemStyle: StyleProfile = { ...opts.style, curried: opts.curried }
    const l = engine.applyStyleAst(itemStyle, engine.normalizeAst(p.lhs))
    const r = engine.applyStyleAst(itemStyle, engine.normalizeAst(p.rhs))
    return `test ${printSharedAstToDisp(l)} = ${printSharedAstToDisp(r)}`
  }
  const itemStyle: StyleProfile = { ...opts.style, curried: opts.curried }
  const styledBody = engine.applyStyleAst(itemStyle, engine.normalizeAst(p.body))
  const prefix = opts.isLet ? 'let ' : ''
  const ty = opts.typeText ? ` : ${opts.typeText}` : ''
  return `${prefix}${p.name}${ty} := ${printSharedAstToDisp(styledBody)}`
}

// ---- 7. Retentive `put` (`View Edit -> Canonical Disp`) via WASM Lens -------

export interface PatchItemReport {
  viewStartLine: number
  viewEndLine: number
  name: string
  action: PatchAction
  label: string
  parseError?: string
}

export interface ProjectionPutResult {
  nextDispSource: string
  style: StyleProfile
  reports: PatchItemReport[]
  keptCount: number
  updatedCount: number
  insertedCount: number
  pendingHoleCount: number
  escapeCount: number
  wasmMs: number
}

/// Apply an edit made in an external syntax view back into the canonical Disp buffer
/// using Disp's Flywheel-compiled WASM retentive lens (`lens_kernel.wasm`).
export function putViewToCanonical(
  oldDispSource: string,
  editedViewText: string,
  viewId: SyntaxViewId,
  engine: LensWasmEngine,
  prevSpans?: readonly ProjectedItemSpan[],
  synEngine?: SynWasmEngine | null
): ProjectionPutResult {
  const oldCst = parseCanonicalCst(oldDispSource, synEngine)
  const canonMetas = oldCst.items.map((it) => it.meta)
  const { style, elapsedMs: tStyle } = engine.inferStyle(oldCst.indent, canonMetas)

  const parsed = parseViewBuffer(editedViewText, viewId, prevSpans, oldCst.items)
  // Enrich mid-keystroke view holes with exact `syn_engine.wasm` missing-delimiter hints
  let synDiagMs = 0
  if (synEngine && synEngine.hasDialect(viewId)) {
    for (const vi of parsed.items) {
      if (!vi.meta.parsedOk && vi.rawViewText.trim()) {
        const synRes = synEngine.parseItems(viewId, 'item', vi.rawViewText)
        synDiagMs += synRes.elapsedMs
        if (synRes.missing.length > 0) {
          const uniq = [...new Set(synRes.missing.map((m) => m.expected))]
          vi.parseError = `missing ${uniq.map((e) => `'${e}'`).join(', ')} (syn_engine.wasm)`
        }
      }
    }
  }
  const viewMetas = parsed.items.map((it) => it.meta)
  const { plan, elapsedMs: tPut } = engine.retentivePut(style, canonMetas, viewMetas)

  const oldById = new Map(oldCst.items.map((it) => [it.id, it]))
  const outChunks: string[] = []
  const reports: PatchItemReport[] = []

  let keptCount = 0
  let updatedCount = 0
  let insertedCount = 0
  let pendingHoleCount = 0
  let escapeCount = 0

  for (let i = 0; i < parsed.items.length; i++) {
    const vi = parsed.items[i]
    const act = plan[i] ?? { kind: 'PendingHole', oldId: null, noteCode: 6 }
    reports.push({
      viewStartLine: vi.viewStartLine,
      viewEndLine: vi.viewEndLine,
      name: vi.meta.name || vi.meta.kind,
      action: act,
      label: NOTE_LABELS[act.noteCode] ?? act.kind,
      parseError: vi.parseError
    })

    switch (act.kind) {
      case 'Keep': {
        keptCount++
        const old = oldById.get(act.oldId)
        if (old) {
          if (old.triviaBefore.length) outChunks.push(...old.triviaBefore)
          outChunks.push(old.rawText)
        }
        break
      }
      case 'EscapeKeep': {
        keptCount++
        escapeCount++
        const old = oldById.get(act.oldId)
        if (old) {
          if (old.triviaBefore.length) outChunks.push(...old.triviaBefore)
          outChunks.push(old.rawText)
        }
        break
      }
      case 'EscapeRaw': {
        updatedCount++
        escapeCount++
        const triv = translateTriviaToDisp(vi.triviaBefore, viewId)
        if (triv.length) outChunks.push(...triv)
        if (vi.payload?.kind === 'escape') outChunks.push(vi.payload.rawDisp)
        break
      }
      case 'Update': {
        updatedCount++
        const old = oldById.get(act.oldId)
        const triv = old ? old.triviaBefore : translateTriviaToDisp(vi.triviaBefore, viewId)
        if (triv.length) outChunks.push(...triv)
        const payloadType = vi.payload?.kind === 'def' ? vi.payload.typeText : null
        const finalType = act.keepOldType && old?.typeText ? old.typeText : payloadType
        outChunks.push(
          emitCanonicalItem(
            vi,
            { isLet: act.keepLet, curried: act.keepCurried, typeText: finalType, style },
            engine
          )
        )
        break
      }
      case 'Insert': {
        insertedCount++
        const triv = translateTriviaToDisp(vi.triviaBefore, viewId)
        if (triv.length) outChunks.push(...triv)
        const payloadType = vi.payload?.kind === 'def' ? vi.payload.typeText : null
        outChunks.push(
          emitCanonicalItem(
            vi,
            { isLet: act.useLet, curried: act.useCurried, typeText: payloadType, style },
            engine
          )
        )
        break
      }
      case 'PendingHole': {
        pendingHoleCount++
        // Keep the previous valid canonical item intact while the user finishes typing!
        const old = act.oldId != null ? oldById.get(act.oldId) : undefined
        if (old) {
          if (old.triviaBefore.length) outChunks.push(...old.triviaBefore)
          outChunks.push(old.rawText)
        }
        break
      }
    }
  }

  // Preserve trailing trivia (comments / trailing newline)
  const trailing =
    oldCst.trailingTrivia.length > 0 && pendingHoleCount === 0 && insertedCount === 0
      ? oldCst.trailingTrivia
      : translateTriviaToDisp(parsed.trailingTrivia, viewId)
  if (trailing.length) outChunks.push(...trailing)

  return {
    nextDispSource: outChunks.join('\n'),
    style,
    reports,
    keptCount,
    updatedCount,
    insertedCount,
    pendingHoleCount,
    escapeCount,
    wasmMs: tStyle + tPut + oldCst.synWasmMs + synDiagMs
  }
}
