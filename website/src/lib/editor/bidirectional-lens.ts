// Bidirectional Retentive Syntax Projection Orchestrator.
//
// Connects Disp's Flywheel-compiled WebAssembly engines (`lens_kernel.wasm` from
// `lib/syntax/lens.disp` + `syn_engine.wasm` from `lib/syntax/vm.disp`) with:
//   1. Item-level Canonical Disp CST (stable IDs, exact byte preservation, comment trivia)
//   2. Verbatim `@disp` escape islands for constructs outside a target syntax
//   3. `syn_engine.wasm` reversible `BiSyn` AST parsing/printing (`disp`, `haskell`,
//      `scheme`) with TS fallback for Rust/Python/Elixir/APL/Shell/Forth/Math & non-BiSyn forms
//   4. Style-preserving item + sub-item retentive `put` driven by Disp's WASM `infer_style`,
//      `ast_normalize`, `ast_apply_style`, `retentive_put_items`, and `retentive_put_node`.

import { parseItems, isListLiteral, type Expr, type RecMember } from './parse.ts'
import { spanOf } from './spans.ts'
import {
  SYNTAX_VIEWS,
  projectDispToView,
  splitTrailingComment,
  type SyntaxViewId
} from './syntax-view.ts'
import {
  NOTE_LABELS,
  summarizeNodePatch,
  type CanonItemMeta,
  type LensWasmEngine,
  type NodePatch,
  type NodePatchSummary,
  type PatchAction,
  type SharedAst,
  type StyleProfile,
  type ViewItemMeta
} from '../disp/lens-wasm.ts'
import type {
  BiSynDialectId,
  BiSynExprAst,
  BiSynPrettyResult,
  SynDiag,
  SynWasmEngine
} from '../disp/syn-wasm.ts'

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
  /** Original parsed Disp body `Expr` (carrying source spans) for sub-item `KeepNode` splicing. */
  bodyExpr?: Expr
  /** Source text against which `bodyExpr` spans were computed (when parsed from an isolated chunk). */
  bodyExprSource?: string
  /** Untyped body `SharedAst` aligned against edited view bodies via `retentive_put_node`. */
  rawBodyAst?: SharedAst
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

const DISP_SUGAR_BINOP: Record<string, string> = {
  '@sugar:Either': '+',
  '@sugar:Pair': '*',
  '@sugar:op_sub': '-',
  '@sugar:op_append': '++',
  '@sugar:tree_eq': '==',
  '@sugar:op_lt': '<',
  '@sugar:op_le': '<=',
  tree_eq: '==',
  '==': '==',
  '!=': '!=',
  '<': '<',
  '<=': '<=',
  '>': '>',
  '>=': '>=',
  '&&': '&&',
  '||': '||',
  '+': '+',
  '-': '-',
  '*': '*',
  '++': '++',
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
      if (e.f.tag === 'var' && e.f.name === '@sugar:not') {
        return { tag: 'App', f: { tag: 'Var', name: 'not' }, x: dispExprToSharedAst(e.x) }
      }
      // Detect binary operator form `((op a) b)` or `op(a, b)` for common infix ops
      if (e.f.tag === 'app' && e.f.f.tag === 'var') {
        const normOp = DISP_SUGAR_BINOP[e.f.f.name]
        if (normOp) {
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
    case 'match':
      return {
        tag: 'Match',
        scrut: dispExprToSharedAst(e.cond),
        arms: e.arms.map((a) => ({
          tag: 'Arm' as const,
          pat: a.binders.length > 0 ? `${a.pat}(${a.binders.join(', ')})` : a.pat,
          body: dispExprToSharedAst(a.body)
        }))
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
      if (cur.tag === 'var' && cur.name === '@sugar:not' && args.length === 1) {
        return `!${fmtDispExprCompact(args[0])}`
      }
      if (cur.tag === 'var' && DISP_SUGAR_BINOP[cur.name] && args.length === 2) {
        return `(${fmtDispExprCompact(args[0])} ${DISP_SUGAR_BINOP[cur.name]} ${fmtDispExprCompact(args[1])})`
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
  if (/^(raw|data|record|enum|impl|guard)\b/.test(trimmed)) return true
  if (m.tag === 'export' || m.tag === 'bind') return true
  if (m.tag === 'field') {
    if (m.head && !(m.head.tag === 'var' && m.head.name === 'let')) return true
    if (!m.value) return true
    const hasUnsupportedExpr = (e: Expr | null | undefined): boolean => {
      if (!e) return false
      switch (e.tag) {
        case 'var':
          return e.name === '@sugar:eff_bind'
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
  const bodyExpr = m.tag === 'field' ? (m.value ?? undefined) : m.tag === 'let' ? m.body : undefined
  const curried = exprIsCurried(bodyExpr)
  const rawBodyAst = !needsEscape && bodyExpr ? dispExprToSharedAst(bodyExpr) : undefined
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
    bodyExpr,
    rawBodyAst,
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

function mkRawCanonItem(
  id: number,
  startLine: number,
  endLine: number,
  triviaBefore: string[],
  rawText: string,
  synDiags?: SynDiag[]
): CanonCstItem {
  return {
    id,
    kind: 'raw',
    name: '',
    startLine,
    endLine,
    triviaBefore,
    rawText,
    synDiags,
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
      items.push(mkRawCanonItem(items.length, ln, end, pendingTrivia, rawText))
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
        const recItem = memberToCanonItem(items.length, recovered[0], ln, end, pendingTrivia, chunkText)
        recItem.bodyExprSource = chunkText
        items.push(recItem)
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
              recoveredItem.bodyExprSource = repaired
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
      items.push(mkRawCanonItem(items.length, ln, end, pendingTrivia, chunkText, synDiags))
      pendingTrivia = []
      ln = end + 1
      continue
    }

    // Fallback raw item
    items.push(mkRawCanonItem(items.length, ln, ln, pendingTrivia, raw))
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
    const m = raw.match(/^(\s*)(\/\/\/?)(.*)$/)
    if (!m) return raw
    // Preserve `///` doc-comment slashes in `//`-comment dialects/skins
    const sigil = cmt === '//' ? m[2] : cmt
    return `${m[1]}${sigil}${m[3]}`
  })
}

function translateTriviaToDisp(lines: string[], lang: SyntaxViewId): string[] {
  const cmt = commentPrefix(lang)
  if (cmt === '//') return [...lines]
  const esc = cmt.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
  const re = new RegExp(`^(\\s*)${esc}(.*)$`)
  return lines.map((raw) => {
    const m = raw.match(re)
    return m ? `${m[1]}//${m[2]}` : raw
  })
}

function triviaMatchesOld(viewTrivia: string[], oldTrivia: string[], lang: SyntaxViewId): boolean {
  const projected = translateTriviaToView(oldTrivia, lang)
  if (projected.length !== viewTrivia.length) return false
  for (let i = 0; i < projected.length; i++) {
    if (projected[i] !== viewTrivia[i]) return false
  }
  return true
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
      if (cmt !== '\\' || ((i === 0 || /\s/.test(src[i - 1])) && (i + 1 >= n || /\s/.test(src[i + 1])))) {
        while (i < n && src[i] !== '\n') i++
        continue
      }
    }
    if (lang === 'shell' && src.startsWith('"$(', i)) {
      out.push({ kind: 'sym', val: '$(' })
      i += 3
      continue
    }
    if (lang === 'shell' && src.startsWith(')"', i)) {
      out.push({ kind: 'sym', val: ')' })
      i += 2
      continue
    }
    if (lang === 'shell' && src.startsWith('$((', i)) {
      out.push({ kind: 'sym', val: '$((' })
      i += 3
      continue
    }
    if (lang === 'shell' && src.startsWith('$(', i)) {
      out.push({ kind: 'sym', val: '$(' })
      i += 2
      continue
    }
    if (lang === 'shell' && ch === '$' && i + 1 < n && /[A-Za-z_]/.test(src[i + 1])) {
      i++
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
    if (['->', '=>', '::', '==', '!=', '<=', '>=', '++', '&&', '||', '|>', ':=', '<-', '--', '[:', ';]', '<>', '))'].includes(two)) {
      if (two === '))' && lang !== 'shell') {
        out.push({ kind: 'sym', val: ')' })
        i++
        continue
      }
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
    if (this.lang === 'forth') return this.parseForthSegment(new Set(['eof']))
    return this.parseTop()
  }

  private parseForthSegment(stopIds: Set<string>): SharedAst {
    const stack: SharedAst[] = []
    const binOps = new Set(['+', '-', '*', '=', '<>', '<', '<=', '>', '>=', '++', '&&', '||'])
    while (this.peek().kind !== 'eof') {
      const t = this.peek()
      if (t.kind === 'id' && stopIds.has(t.val)) break
      if (t.kind === 'sym' && stopIds.has(t.val)) break
      if (t.kind === 'num') {
        this.next()
        stack.push({ tag: 'Num', n: Number(t.val) })
        continue
      }
      if (t.kind === 'str') {
        this.next()
        stack.push({ tag: 'Str', s: t.val })
        continue
      }
      if (this.eatSym('[:')) {
        const params: string[] = []
        while (this.peek().kind === 'id') params.push(this.next().val)
        this.expectSym('|')
        const body = this.parseForthSegment(new Set([';]']))
        this.expectSym(';]')
        stack.push({ tag: 'Lam', params, body })
        continue
      }
      if (this.eatSym('[')) {
        const elems: SharedAst[] = []
        while (!this.eatSym(']')) {
          if (this.peek().kind === 'eof') throw new Error('unclosed [ in Forth view')
          const el = this.next()
          if (el.kind === 'num') elems.push({ tag: 'Num', n: Number(el.val) })
          else if (el.kind === 'str') elems.push({ tag: 'Str', s: el.val })
          else if (el.kind === 'id') elems.push({ tag: 'Var', name: el.val })
          else throw new Error(`unexpected '${el.val}' in Forth list`)
        }
        stack.push({ tag: 'List', elems })
        continue
      }
      if (this.eatSym('{')) {
        const inner = this.parseForthSegment(new Set(['}']))
        this.expectSym('}')
        stack.push(inner)
        continue
      }
      if (this.eatSym('(')) {
        // Stack-effect type expression `( A -- B )`
        const parts: string[] = []
        while (this.peek().kind !== 'eof' && !(this.peek().kind === 'sym' && this.peek().val === ')')) {
          parts.push(this.next().val)
        }
        this.expectSym(')')
        stack.push({ tag: 'Raw', key: `pi:${parts.join(' ').replace(/\s*--\s*/, ' -> ')}` })
        continue
      }
      if (t.kind === 'id' && t.val === 'if') {
        this.next()
        const cond = stack.pop()
        if (!cond) throw new Error('missing condition before Forth if')
        const th = this.parseForthSegment(new Set(['else', 'then']))
        this.expectId('else')
        const el = this.parseForthSegment(new Set(['then']))
        this.expectId('then')
        stack.push({ tag: 'If', cond, then: th, els: el })
        continue
      }
      if (t.kind === 'id' && t.val === 'invert') {
        this.next()
        const x = stack.pop()
        if (!x) throw new Error('missing operand before Forth invert')
        stack.push({ tag: 'App', f: { tag: 'Var', name: 'not' }, x })
        continue
      }
      if (t.kind === 'sym' && binOps.has(t.val)) {
        this.next()
        const r = stack.pop()
        const l = stack.pop()
        if (!l || !r) throw new Error(`missing operands before Forth '${t.val}'`)
        const normOp = t.val === '=' ? '==' : t.val === '<>' ? '!=' : t.val
        stack.push({ tag: 'Bin', op: normOp, l, r })
        continue
      }
      if (t.kind === 'id') {
        this.next()
        stack.push(t.val === 't' ? { tag: 'Leaf' } : { tag: 'Var', name: t.val })
        continue
      }
      throw new Error(`unexpected token '${t.val}' in Forth view`)
    }
    if (stack.length === 0) throw new Error('empty Forth expression')
    if (stack.length === 1) return stack[0]
    const head = stack.pop()!
    return stack.reduce<SharedAst>((acc, arg) => ({ tag: 'App', f: acc, x: arg }), head)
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
      if (head.kind === 'sym' && ['==', '!=', '<', '<=', '>', '>=', '+', '-', '*', '++', '&&', '||'].includes(head.val)) {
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

    // APL dfn: `{x y ⊢ body}`
    if (this.lang === 'apl' && this.eatSym('{')) {
      const params: string[] = []
      while (this.peek().kind === 'id') params.push(this.next().val)
      if (params.length === 0) throw new Error('expected APL dfn param')
      this.expectSym('⊢')
      const body = this.parseTop()
      this.expectSym('}')
      return { tag: 'Lam', params, body }
    }

    // Shell block lambda: `{ local x=$1; body; }`
    if (this.lang === 'shell' && this.eatSym('{')) {
      this.expectId('local')
      const params: string[] = []
      while (this.peek().kind === 'id') {
        params.push(this.next().val)
        if (this.eatSym('=')) {
          this.eatSym('$')
          if (this.peek().kind === 'num') this.next()
        }
      }
      this.expectSym(';')
      const body = this.parseTop()
      this.eatSym(';')
      this.expectSym('}')
      return { tag: 'Lam', params, body }
    }

    // Shell `echo <expr>` unwrap
    if (this.lang === 'shell' && this.eatId('echo')) {
      return this.parseTop()
    }

    // Math lambda: `x ↦ body` or `(x, y) ↦ body`
    if (this.lang === 'math') {
      if (this.peek().kind === 'id' && this.peek(1).kind === 'sym' && this.peek(1).val === '↦') {
        const p = this.next().val
        this.next()
        return { tag: 'Lam', params: [p], body: this.parseTop() }
      }
      if (this.peek().kind === 'sym' && this.peek().val === '(') {
        let look = 1
        const params: string[] = []
        let ok = true
        while (this.peek(look).kind !== 'eof' && !(this.peek(look).kind === 'sym' && this.peek(look).val === ')')) {
          const tk = this.peek(look)
          if (tk.kind === 'id') params.push(tk.val)
          else if (!(tk.kind === 'sym' && tk.val === ',')) { ok = false; break }
          look++
        }
        if (ok && params.length > 0 && this.peek(look).val === ')' && this.peek(look + 1).val === '↦') {
          this.i += look + 2
          return { tag: 'Lam', params, body: this.parseTop() }
        }
      }
      // Math set-builder refinement: `{x ∈ T | P(x)}`
      if (this.eatSym('{')) {
        const v = this.next()
        if (v.kind !== 'id') throw new Error('expected variable in set-builder')
        this.expectSym('∈')
        const dom = this.parsePipe()
        this.expectSym('|')
        const predCall = this.parseTop()
        this.expectSym('}')
        const pred = predCall.tag === 'App' && predCall.x.tag === 'Var' && predCall.x.name === v.val ? predCall.f : predCall
        return { tag: 'App', f: { tag: 'App', f: { tag: 'Var', name: 'Refine' }, x: dom }, x: pred }
      }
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
      if (this.lang === 'shell') {
        const cond = this.parsePipe()
        this.expectSym(';')
        this.expectId('then')
        const th = this.parseTop()
        this.expectSym(';')
        this.expectId('else')
        const el = this.parseTop()
        this.expectSym(';')
        this.expectId('fi')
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

    // APL guard: `cond: then_expr ⋄ else_expr`
    if (this.lang === 'apl' && this.eatSym(':')) {
      const th = this.parseTop()
      this.expectSym('⋄')
      const el = this.parseTop()
      return { tag: 'If', cond: base, then: th, els: el }
    }

    // Math piecewise: `then_expr if cond, else_expr otherwise`
    if (this.lang === 'math' && this.eatId('if')) {
      const cond = this.parsePipe()
      this.expectSym(',')
      const els = this.parseTop()
      this.expectId('otherwise')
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
    while (this.eatSym('||') || this.eatSym('∨') || (this.lang === 'python' && this.eatId('or'))) {
      left = { tag: 'Bin', op: '||', l: left, r: this.parseAnd() }
    }
    return left
  }

  private parseAnd(): SharedAst {
    let left = this.parseEq()
    while (this.eatSym('&&') || this.eatSym('∧') || (this.lang === 'python' && this.eatId('and'))) {
      left = { tag: 'Bin', op: '&&', l: left, r: this.parseEq() }
    }
    return left
  }

  private parseEq(): SharedAst {
    let left = this.parseAdd()
    const eqMap: Record<string, string> = {
      '==': '==', '!=': '!=', '<': '<', '<=': '<=', '>': '>', '>=': '>=',
      '≡': '==', '≠': '!=', '≤': '<=', '≥': '>='
    }
    while (this.peek().kind === 'sym' && (eqMap[this.peek().val] || (this.lang === 'math' && this.peek().val === '='))) {
      const rawOp = this.next().val
      const op = rawOp === '=' ? '==' : eqMap[rawOp]
      left = { tag: 'Bin', op, l: left, r: this.parseAdd() }
    }
    return left
  }

  private parseAdd(): SharedAst {
    let left = this.parseMul()
    while (this.peek().kind === 'sym' && (this.peek().val === '+' || this.peek().val === '-' || this.peek().val === '++' || (this.lang === 'apl' && this.peek().val === ','))) {
      const rawOp = this.next().val
      const op = rawOp === ',' ? '++' : rawOp
      left = { tag: 'Bin', op, l: left, r: this.parseMul() }
    }
    return left
  }

  private parseMul(): SharedAst {
    let left = this.parseApp()
    while (this.peek().kind === 'sym' && (this.peek().val === '*' || this.peek().val === '×')) {
      this.next()
      left = { tag: 'Bin', op: '*', l: left, r: this.parseApp() }
    }
    return left
  }

  private parseApp(): SharedAst {
    let cur = this.parseAtom()
    if (this.lang === 'haskell' || this.lang === 'apl' || this.lang === 'shell') {
      // Juxtaposition application in Haskell / APL / Shell
      while (this.canStartAtom()) {
        cur = { tag: 'App', f: cur, x: this.parseAtom() }
      }
      return cur
    }
    // Call-style `f(a, b)` in Rust / Python / Elixir / Math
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
    if (t.kind === 'sym' && (t.val === '(' || t.val === '[' || t.val === '$(' || t.val === '$((' || (this.lang === 'shell' && t.val === '{'))) return true
    if (t.kind === 'id' && !['then', 'else', 'fi', 'in', 'end', 'do', 'if', 'let', 'and', 'or', 'otherwise'].includes(t.val)) return true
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
    if (this.eatSym('!') || this.eatSym('~') || this.eatSym('¬')) {
      return { tag: 'App', f: { tag: 'Var', name: 'not' }, x: this.parseAtom() }
    }
    if (this.lang === 'shell' && this.eatSym('$((')) {
      const inner = this.parseTop()
      this.expectSym('))')
      return inner
    }
    if (this.lang === 'shell' && this.eatSym('$(')) {
      const inner = this.parseTop()
      this.expectSym(')')
      return inner
    }
    if (this.lang === 'shell' && this.peek().kind === 'sym' && this.peek().val === '{') {
      return this.parseTop()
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

// ---- 4b. Reversible `syn_engine.wasm` BiSyn AST Bridge ----------------------

const BISYN_OPS = new Set(['+', '-', '*', '=='])
const BISYN_KEYWORDS = new Set(['if', 'then', 'else', 'let', 'in', 'raw', 'test', 'def', 'lambda', 'pi', 'arrow'])

export function biSynExprToSharedAst(e: BiSynExprAst): SharedAst {
  switch (e.tag) {
    case 'Num':
      return { tag: 'Num', n: e.n }
    case 'Str':
      return { tag: 'Str', s: e.s }
    case 'Var':
      return e.name === 't' ? { tag: 'Leaf' } : { tag: 'Var', name: e.name }
    case 'Bin':
      return { tag: 'Bin', op: e.op, l: biSynExprToSharedAst(e.l), r: biSynExprToSharedAst(e.r) }
    case 'App':
      return { tag: 'App', f: biSynExprToSharedAst(e.f), x: biSynExprToSharedAst(e.x) }
    case 'Lam':
      return { tag: 'Lam', params: [e.param], body: biSynExprToSharedAst(e.body) }
    case 'If':
      return {
        tag: 'If',
        cond: biSynExprToSharedAst(e.cond),
        then: biSynExprToSharedAst(e.then),
        els: biSynExprToSharedAst(e.els)
      }
    case 'Let':
      return {
        tag: 'Block',
        stmts: [
          { tag: 'Stmt', key: e.name, val: biSynExprToSharedAst(e.val) },
          biSynExprToSharedAst(e.body)
        ]
      }
  }
}

export function sharedAstToBiSynExpr(
  e: SharedAst,
  opts?: { allowCurriedApp?: boolean }
): BiSynExprAst | null {
  const allowCurriedApp = opts?.allowCurriedApp ?? true
  switch (e.tag) {
    case 'Leaf':
      return { tag: 'Var', name: 't' }
    case 'Num':
      return { tag: 'Num', n: e.n }
    case 'Str':
      return { tag: 'Str', s: e.s }
    case 'Var':
      if (!/^[A-Za-z_][A-Za-z0-9_']*$/.test(e.name) || BISYN_KEYWORDS.has(e.name)) return null
      return { tag: 'Var', name: e.name }
    case 'Bin': {
      if (!BISYN_OPS.has(e.op)) return null
      const l = sharedAstToBiSynExpr(e.l, opts)
      const r = sharedAstToBiSynExpr(e.r, opts)
      return l && r ? { tag: 'Bin', op: e.op, l, r } : null
    }
    case 'App': {
      // Disp canonical syntax prints multi-arg calls `f(a, b)`, whereas `bisyn_disp` uses `f(a)(b)`.
      if (!allowCurriedApp && e.f.tag === 'App') return null
      const f = sharedAstToBiSynExpr(e.f, opts)
      const x = sharedAstToBiSynExpr(e.x, opts)
      return f && x ? { tag: 'App', f, x } : null
    }
    case 'Lam': {
      if (e.params.length !== 1) return null
      const param = e.params[0]
      if (!/^[A-Za-z_][A-Za-z0-9_']*$/.test(param) || BISYN_KEYWORDS.has(param)) return null
      const body = sharedAstToBiSynExpr(e.body, opts)
      return body ? { tag: 'Lam', param, body } : null
    }
    case 'If': {
      const cond = sharedAstToBiSynExpr(e.cond, opts)
      const th = sharedAstToBiSynExpr(e.then, opts)
      const el = sharedAstToBiSynExpr(e.els, opts)
      return cond && th && el ? { tag: 'If', cond, then: th, els: el } : null
    }
    case 'Block': {
      if (e.stmts.length === 2 && e.stmts[0].tag === 'Stmt') {
        const st = e.stmts[0]
        if (!/^[A-Za-z_][A-Za-z0-9_']*$/.test(st.key) || BISYN_KEYWORDS.has(st.key)) return null
        const val = sharedAstToBiSynExpr(st.val, opts)
        const body = sharedAstToBiSynExpr(e.stmts[1], opts)
        return val && body ? { tag: 'Let', name: st.key, val, body } : null
      }
      return null
    }
    default:
      return null
  }
}

/// Normalize `syn_engine.wasm` `vm_pretty('disp', ...)` token spacing to match Disp's surface parser
/// (Disp requires call parens glued to callee `f(x)`, while keeping `if (c)` spaced).
function normalizeBiSynDispSpacing(txt: string): string {
  return txt
    .replace(/\{\s+([A-Za-z_][A-Za-z0-9_']*)\s+\}\s*=>/g, '{$1} =>')
    .replace(/\b(?!if\b)([A-Za-z_][A-Za-z0-9_']*)\s+\(/g, '$1(')
    .replace(/\)\s+\(/g, ')(')
}

/// Pretty-print a `SharedAst` expression in any `BiSyn` dialect (`disp`, `haskell`, `scheme`,
/// `compact`, `dense`) via `syn_engine.wasm`'s `vm_pretty`. Returns `null` when the AST uses
/// constructs outside `BiSyn` so callers fall back cleanly.
export function prettySharedAstWithSyn(
  expr: SharedAst,
  dialect: BiSynDialectId,
  synEngine?: SynWasmEngine | null
): string | null {
  if (!synEngine || !synEngine.hasBiSynDialect(dialect)) return null
  const allowCurriedApp = dialect === 'haskell' || dialect === 'compact' || dialect === 'dense' || dialect === 'scheme'
  const biAst = sharedAstToBiSynExpr(expr, { allowCurriedApp })
  if (!biAst) return null
  const res = synEngine.prettyExprAst(dialect, biAst)
  if (!res.ok) return null
  return dialect === 'disp' ? normalizeBiSynDispSpacing(res.text) : res.text
}

/// Transpile an expression directly between any two `BiSyn` dialects (`disp`, `haskell`, `scheme`,
/// `compact`, `dense`) using `syn_engine.wasm`'s reversible `vm_parse_ast` + `vm_pretty`.
export function transpileExprWithSyn(
  src: string,
  srcDialect: BiSynDialectId,
  dstDialect: BiSynDialectId,
  synEngine: SynWasmEngine
): BiSynPrettyResult {
  const res = synEngine.transpile(srcDialect, dstDialect, 'expr', src)
  if (res.ok && dstDialect === 'disp') {
    return { ...res, text: normalizeBiSynDispSpacing(res.text) }
  }
  return res
}

export function parseViewExpr(
  src: string,
  lang: SyntaxViewId | BiSynDialectId,
  synEngine?: SynWasmEngine | null,
  stats?: { biSynHits: number; biSynMs: number }
): SharedAst {
  if (synEngine && (lang === 'disp' || lang === 'haskell' || lang === 'scheme' || lang === 'compact' || lang === 'dense') && synEngine.hasBiSynDialect(lang)) {
    const bi = synEngine.parseAst(lang, 'expr', src)
    if (stats) stats.biSynMs += bi.elapsedMs
    if (bi.ok && bi.remainingTokens === 0) {
      const decoded = synEngine.decodeExprAst(bi.astHandle)
      if (decoded) {
        if (stats) stats.biSynHits++
        return biSynExprToSharedAst(decoded)
      }
    }
  }
  const toks = tokenizeViewExpr(src, lang as SyntaxViewId)
  const p = new ExprParser(toks, lang as SyntaxViewId)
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
  if (lang === 'apl' || lang === 'math') {
    s = s.replace(/→/g, '->').replace(/^∀\s*\(([^)]+)\)\s*,\s*/, '{$1} -> ')
  } else if (lang === 'forth') {
    s = s.replace(/\s*--\s*/g, ' -> ')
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

function parseTypedParams(
  inside: string,
  lang: 'rust' | 'python'
): { paramNames: string[]; paramTypes: string[]; allTyped: boolean } {
  const rawParams = splitTopLevelCommas(inside)
  const paramNames: string[] = []
  const paramTypes: string[] = []
  let allTyped = rawParams.length > 0
  for (const rp of rawParams) {
    const ci = rp.indexOf(':')
    if (ci >= 0) {
      paramNames.push(rp.slice(0, ci).trim())
      paramTypes.push(normalizeViewTypeToDisp(rp.slice(ci + 1), lang))
    } else {
      paramNames.push(rp.trim())
      allTyped = false
    }
  }
  return { paramNames, paramTypes, allTyped }
}

function parseSingleViewItem(
  rawText: string,
  lang: SyntaxViewId,
  viewStartLine: number,
  viewEndLine: number,
  triviaBefore: string[],
  hintId: number | null,
  synEngine?: SynWasmEngine | null,
  biSynStats?: { biSynHits: number; biSynMs: number }
): ParsedViewItem {
  const trimmed = rawText.trim()
  const base = { viewStartLine, viewEndLine, triviaBefore, rawViewText: rawText }
  const fail = (err: string): ParsedViewItem => ({
    ...base,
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
  const mkEscape = (rawDisp: string): ParsedViewItem => ({
    ...base,
    payload: { kind: 'escape', rawDisp },
    meta: {
      hintId,
      name: '',
      kind: 'raw',
      parsedOk: true,
      ast: { tag: 'Raw', key: rawDisp },
      isEscape: true,
      hasType: false,
      curried: false
    }
  })
  const mkOpen = (path: string, raw: boolean): ParsedViewItem => ({
    ...base,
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
  })
  const mkTest = (lhs: SharedAst, rhs: SharedAst): ParsedViewItem => ({
    ...base,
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
  })
  const mkDef = (
    name: string,
    body: SharedAst,
    opts?: { isLet?: boolean; typeText?: string | null; curried?: boolean }
  ): ParsedViewItem => {
    const isLet = opts?.isLet ?? false
    const typeText = opts?.typeText ?? null
    const fullAst: SharedAst = typeText ? { tag: 'Bin', op: 'typed', l: { tag: 'Str', s: typeText }, r: body } : body
    return {
      ...base,
      payload: { kind: 'def', name, isLet, typeText, body },
      meta: {
        hintId,
        name,
        kind: isLet ? 'let' : 'def',
        parsedOk: true,
        ast: fullAst,
        isEscape: false,
        hasType: typeText != null,
        curried: opts?.curried ?? false
      }
    }
  }
  const parseExpr = (s: string) => parseViewExpr(s, lang, synEngine, biSynStats)

  try {
    // 1. Escape islands (`/* @disp ... */`, `{- @disp ... -}`, `# / ; / ⍝ / \ / % @disp ...`)
    const escRust = trimmed.match(/^\/\*\s*@disp\s+([\s\S]*?)\s*\*\/$/)
    if (escRust) return mkEscape(escRust[1].trim())
    const escHs = trimmed.match(/^\{-\s*@disp\s+([\s\S]*?)\s*-\}$/)
    if (escHs) return mkEscape(escHs[1].trim())
    const escLine = trimmed.match(/^(?:#|;|⍝|%|\\)\s+@disp\s+(.+)$/) ?? trimmed.match(/^(?:#|;|⍝|%)\s*@disp\s+(.+)$/)
    if (escLine) return mkEscape(escLine[1].trim())
    const escBlock = trimmed.match(/^(?:#|;|⍝|%|\\)\s*@disp-begin\n([\s\S]*?)\n(?:#|;|⍝|%|\\)\s*@disp-end$/)
    if (escBlock) {
      const cmt = commentPrefix(lang)
      const re = new RegExp(`^${cmt.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')}\\s?`)
      const rawDisp = escBlock[1]
        .split('\n')
        .map((l) => l.replace(re, ''))
        .join('\n')
        .trim()
      return mkEscape(rawDisp)
    }

    // 2. Per-language top-level items (strip unquoted trailing line comments except raw import markers)
    const cmtSigil = commentPrefix(lang)
    const codeText = trimmed
      .split('\n')
      .map((ln) => {
        if ((lang === 'python' || lang === 'elixir' || lang === 'apl' || lang === 'shell' || lang === 'forth') && /^\s*(?:from|import|⎕CY|source|include)\s+"/.test(ln)) return ln
        return splitTrailingComment(ln, cmtSigil).code
      })
      .join('\n')
      .trim()

    if (lang === 'rust') {
      const useM = codeText.match(/^use\s+(raw\s+)?"([^"]+)";?$/)
      if (useM) return mkOpen(useM[2], Boolean(useM[1]))
      const assertM = codeText.match(/^assert_eq!\s*\(([\s\S]+)\);?$/)
      if (assertM) {
        const parts = splitTopLevelCommas(assertM[1])
        if (parts.length !== 2) return fail('assert_eq! requires 2 arguments')
        return mkTest(parseExpr(parts[0]), parseExpr(parts[1]))
      }
      const fnHead = codeText.match(/^(?:(pub)\s+)?fn\s+([A-Za-z_][\w']*)\s*\(/)
      if (fnHead) {
        const paren = extractBalancedParen(codeText, fnHead[0].length - 1)
        if (paren) {
          const rest = codeText.slice(paren.afterIdx).trim()
          const tailM = rest.match(/^(?:->\s*([^{]+?)\s*)?\{\s*([\s\S]*?)\s*\}$/)
          if (tailM) {
            const { paramNames, paramTypes, allTyped } = parseTypedParams(paren.inside, 'rust')
            const retType = tailM[1] ? normalizeViewTypeToDisp(tailM[1], 'rust') : null
            const typeText = allTyped && retType ? joinDispFnType(paramTypes, retType) : retType
            const bodyExpr = parseExpr(tailM[2].replace(/;\s*$/, ''))
            const fnAst: SharedAst = paramNames.length > 0 ? { tag: 'Lam', params: paramNames, body: bodyExpr } : bodyExpr
            return mkDef(fnHead[2], fnAst, { isLet: !fnHead[1], typeText })
          }
        }
      }
      const valM = codeText.match(/^(const|let)\s+([A-Za-z_][\w']*)(?:\s*:\s*([^=]+?))?\s*=\s*([\s\S]+?);?$/)
      if (valM) {
        const typeText = valM[3] ? normalizeViewTypeToDisp(valM[3], 'rust') : null
        return mkDef(valM[2], parseExpr(valM[4]), { isLet: valM[1] === 'let', typeText })
      }
      return fail('incomplete Rust item')
    }

    if (lang === 'haskell') {
      const impM = codeText.match(/^import\s+(raw\s+)?"([^"]+)"$/)
      if (impM) return mkOpen(impM[2], Boolean(impM[1]))
      const testM = codeText.match(/^test\s+([\s\S]+)$/)
      if (testM) {
        const pair = splitTopLevelOp(testM[1], '==') ?? splitTopLevelOp(testM[1], '=')
        if (!pair) return fail('expected == in Haskell test')
        return mkTest(parseExpr(pair[0]), parseExpr(pair[1]))
      }
      // Optional paired type signature line: `name :: Type\nname a b = body`
      const itemLines = codeText.split('\n')
      let typeText: string | null = null
      let defLine = codeText
      if (itemLines.length >= 2) {
        const sigM = itemLines[0].trim().match(/^([A-Za-z_][\w']*)\s*::\s*(.+)$/)
        if (sigM) {
          typeText = normalizeViewTypeToDisp(sigM[2], 'haskell')
          defLine = itemLines.slice(1).join('\n').trim()
        }
      }
      const eqSplit = splitTopLevelOp(defLine, '=')
      if (eqSplit) {
        const lhsHead = eqSplit[0]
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
        const rhsAst = parseExpr(rhsStr)
        const fnAst: SharedAst = params.length > 0 ? { tag: 'Lam', params, body: rhsAst } : rhsAst
        return mkDef(name, fnAst, { typeText, curried: params.length > 1 })
      }
      return fail('incomplete Haskell item')
    }

    if (lang === 'python') {
      const fromM = codeText.match(/^from\s+"([^"]+)"\s+import\s+\*(?:\s*#\s*(?:(raw)(?:\s*\|.*)?|.*))?$/)
      if (fromM) return mkOpen(fromM[1], Boolean(fromM[2]))
      const assertM = codeText.match(/^assert\s+([\s\S]+)$/)
      if (assertM) {
        const pair = splitTopLevelOp(assertM[1], '==')
        if (!pair) return fail('expected == in Python assert')
        return mkTest(parseExpr(pair[0]), parseExpr(pair[1]))
      }
      const defHead = codeText.match(/^def\s+([A-Za-z_][\w']*)\s*\(/)
      if (defHead) {
        const paren = extractBalancedParen(codeText, defHead[0].length - 1)
        if (paren) {
          const rest = codeText.slice(paren.afterIdx).trim()
          const tailM = rest.match(/^(?:->\s*([^:]+?)\s*)?:\s*(?:return\s+)?([\s\S]+)$/)
          if (tailM) {
            const { paramNames, paramTypes, allTyped } = parseTypedParams(paren.inside, 'python')
            const retType = tailM[1] ? normalizeViewTypeToDisp(tailM[1], 'python') : null
            const typeText = allTyped && retType ? joinDispFnType(paramTypes, retType) : retType
            const bodyExpr = parseExpr(tailM[2])
            const fnAst: SharedAst = paramNames.length > 0 ? { tag: 'Lam', params: paramNames, body: bodyExpr } : bodyExpr
            return mkDef(defHead[1], fnAst, { typeText })
          }
        }
      }
      const assignM = codeText.match(/^([A-Za-z_][\w']*)(?:\s*:\s*([^=]+?))?\s*=\s*([\s\S]+)$/)
      if (assignM) {
        const typeText = assignM[2] ? normalizeViewTypeToDisp(assignM[2], 'python') : null
        return mkDef(assignM[1], parseExpr(assignM[3]), { typeText })
      }
      return fail('incomplete Python item')
    }

    if (lang === 'elixir') {
      const impM = codeText.match(/^import\s+"([^"]+)"(?:\s*#\s*(?:(raw)(?:\s*\|.*)?|.*))?$/)
      if (impM) return mkOpen(impM[1], Boolean(impM[2]))
      const assertM = codeText.match(/^assert\s+([\s\S]+)$/)
      if (assertM) {
        const pair = splitTopLevelOp(assertM[1], '==')
        if (!pair) return fail('expected == in Elixir assert')
        return mkTest(parseExpr(pair[0]), parseExpr(pair[1]))
      }
      const defM = codeText.match(/^(def|defp)\s+([A-Za-z_][\w']*)\s*\(([^)]*)\)\s*,\s*do:\s*([\s\S]+)$/)
      if (defM) {
        const params = splitTopLevelCommas(defM[3]).filter(Boolean)
        const bodyExpr = parseExpr(defM[4])
        const fnAst: SharedAst = params.length > 0 ? { tag: 'Lam', params, body: bodyExpr } : bodyExpr
        return mkDef(defM[2], fnAst, { isLet: defM[1] === 'defp' })
      }
      const assignM = codeText.match(/^([A-Za-z_][\w']*)\s*=\s*([\s\S]+)$/)
      if (assignM) return mkDef(assignM[1], parseExpr(assignM[2]))
      return fail('incomplete Elixir item')
    }

    if (lang === 'apl') {
      const openM = codeText.match(/^⎕CY\s+"([^"]+)"(?:\s*⍝\s*(raw))?$/)
      if (openM) return mkOpen(openM[1], Boolean(openM[2]))
      const testM = codeText.match(/^⊢\s*([\s\S]+)$/)
      if (testM) {
        const pair = splitTopLevelOp(testM[1], '≡')
        if (!pair) return fail('expected ≡ in APL assert')
        return mkTest(parseExpr(pair[0]), parseExpr(pair[1]))
      }
      const defSplit = splitTopLevelOp(codeText, '←')
      if (defSplit) {
        const lhs = defSplit[0].trim()
        const rhsStr = defSplit[1].trim()
        if (!rhsStr) return fail('expected body after ←')
        const sigM = lhs.match(/^([A-Za-z_][\w']*)\s*:\s*([\s\S]+)$/)
        const name = sigM ? sigM[1] : lhs
        if (!/^[A-Za-z_][\w']*$/.test(name)) return fail('invalid APL definition name')
        const typeText = sigM ? normalizeViewTypeToDisp(sigM[2], 'apl') : null
        return mkDef(name, parseExpr(rhsStr), { typeText })
      }
      return fail('incomplete APL item')
    }

    if (lang === 'shell') {
      const openM = codeText.match(/^source\s+"([^"]+)"(?:\s*#\s*(raw))?$/)
      if (openM) return mkOpen(openM[1], Boolean(openM[2]))
      const testM = codeText.match(/^test\s+([\s\S]+)$/)
      if (testM) {
        const pair = splitTopLevelOp(testM[1], '=')
        if (!pair) return fail('expected = in Shell test')
        return mkTest(parseExpr(pair[0]), parseExpr(pair[1]))
      }
      const fnM = codeText.match(/^([A-Za-z_][\w']*)\(\)\s*(\{[\s\S]+\})$/)
      if (fnM) {
        return mkDef(fnM[1], parseExpr(fnM[2]))
      }
      const assignM = codeText.match(/^(local\s+)?([A-Za-z_][\w']*)=([\s\S]+)$/)
      if (assignM) {
        return mkDef(assignM[2], parseExpr(assignM[3]), { isLet: Boolean(assignM[1]) })
      }
      return fail('incomplete Shell item')
    }

    if (lang === 'forth') {
      const openM = codeText.match(/^include\s+"([^"]+)"(?:\s*\\\s*(raw))?$/)
      if (openM) return mkOpen(openM[1], Boolean(openM[2]))
      const testM = codeText.match(/^T\{\s*([\s\S]+?)\s*\}T$/)
      if (testM) {
        const pair = splitTopLevelOp(testM[1], '->')
        if (!pair) return fail('expected -> in Forth T{ ... -> ... }T test')
        return mkTest(parseExpr(pair[0]), parseExpr(pair[1]))
      }
      const wordM = codeText.match(/^:\s+([A-Za-z_][\w']*)\s+\(\s*([^)]*)\s*\)\s*([\s\S]+?)\s*;$/)
      if (wordM) {
        const [, name, sigRaw, bodyRaw] = wordM
        const [inPart, outPart] = sigRaw.split('--').map((s) => s.trim())
        const params: string[] = []
        const paramTypes: string[] = []
        let allTyped = true
        for (const piece of (inPart || '').split(/\s+/).filter(Boolean)) {
          const colon = piece.indexOf(':')
          if (colon > 0) {
            params.push(piece.slice(0, colon))
            paramTypes.push(piece.slice(colon + 1))
          } else {
            params.push(piece)
            allTyped = false
          }
        }
        const typeText = allTyped && paramTypes.length > 0 && outPart ? `${paramTypes.join(' -> ')} -> ${outPart}` : null
        const bodyExpr = parseExpr(bodyRaw)
        const fnAst: SharedAst = params.length > 0 ? { tag: 'Lam', params, body: bodyExpr } : bodyExpr
        return mkDef(name, fnAst, { typeText })
      }
      const constM = codeText.match(/^([\s\S]+?)\s+(constant|value)\s+([A-Za-z_][\w']*)$/)
      if (constM) {
        return mkDef(constM[3], parseExpr(constM[1]), { isLet: constM[2] === 'value' })
      }
      return fail('incomplete Forth item')
    }

    if (lang === 'math') {
      const openM = codeText.match(/^open\s+(raw\s+)?"([^"]+)"$/)
      if (openM) return mkOpen(openM[2], Boolean(openM[1]))
      const testM = codeText.match(/^⊢\s*([\s\S]+)$/)
      if (testM) {
        const pair = splitTopLevelOp(testM[1], '=')
        if (!pair) return fail('expected = in Math theorem')
        return mkTest(parseExpr(pair[0]), parseExpr(pair[1]))
      }
      const defSplit = splitTopLevelOp(codeText, '≜')
      if (defSplit) {
        let lhs = defSplit[0].trim()
        const rhsStr = defSplit[1].trim()
        if (!rhsStr) return fail('expected body after ≜')
        let isLet = false
        if (lhs.startsWith('let ')) {
          isLet = true
          lhs = lhs.slice(4).trim()
        }
        const sigM = lhs.match(/^([A-Za-z_][\w']*)\s*:\s*([\s\S]+)$/)
        const name = sigM ? sigM[1] : lhs
        if (!/^[A-Za-z_][\w']*$/.test(name)) return fail('invalid Math definition name')
        const typeText = sigM ? normalizeViewTypeToDisp(sigM[2], 'math') : null
        return mkDef(name, parseExpr(rhsStr), { isLet, typeText })
      }
      return fail('incomplete Math item')
    }

    if (lang === 'scheme') {
      const openM = codeText.match(/^\(\s*open\s+\(\s*(use_raw|use)\s+"([^"]+)"\s*\)\s*\)$/)
      if (openM) return mkOpen(openM[2], openM[1] === 'use_raw')
      const testM = codeText.match(/^\(\s*test\s+([\s\S]+)\)$/)
      if (testM) {
        // Try `syn_engine.wasm` BiSyn `item` slot (`(test lhs rhs)`) first, else split two S-exprs
        const toks = tokenizeViewExpr(testM[1], 'scheme')
        const p = new ExprParser(toks, 'scheme')
        const lhs = p.parseExpr()
        const rhs = p.parseExpr()
        p.expectEof()
        return mkTest(lhs, rhs)
      }
      const defFnM = codeText.match(/^\(\s*define\s+\(\s*([A-Za-z_][\w']*)([^)]*)\)\s+([\s\S]+)\)$/)
      if (defFnM) {
        const params = defFnM[2].trim().split(/\s+/).filter(Boolean)
        const bodyExpr = parseExpr(defFnM[3])
        const fnAst: SharedAst = params.length > 0 ? { tag: 'Lam', params, body: bodyExpr } : bodyExpr
        return mkDef(defFnM[1], fnAst)
      }
      const defValM = codeText.match(/^\(\s*define\s+([A-Za-z_][\w']*)\s+([\s\S]+)\)$/)
      if (defValM) return mkDef(defValM[1], parseExpr(defValM[2]))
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
  oldItems?: readonly CanonCstItem[],
  synEngine?: SynWasmEngine | null
): { items: ParsedViewItem[]; trailingTrivia: string[]; biSynHits: number; biSynMs: number } {
  const lines = viewText.split('\n')
  const cmt = commentPrefix(lang)
  const items: ParsedViewItem[] = []
  let pendingTrivia: string[] = []
  let i = 0
  let lineDelta = 0
  const biSynStats = { biSynHits: 0, biSynMs: 0 }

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

  const parseOne = (text: string, start: number, end: number) =>
    parseSingleViewItem(text, lang, start, end, pendingTrivia, hintForLine(start), synEngine, biSynStats)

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
      pushItem(parseOne(text, start, end + 1))
      pendingTrivia = []
      i = end + 1
      continue
    }
    if (lang === 'haskell' && trimmed.startsWith('{- @disp')) {
      const start = i + 1
      let end = i
      while (end < lines.length && !lines[end].includes('-}')) end++
      const text = lines.slice(i, Math.min(end + 1, lines.length)).join('\n')
      pushItem(parseOne(text, start, end + 1))
      pendingTrivia = []
      i = end + 1
      continue
    }
    if ((lang === 'python' || lang === 'elixir' || lang === 'scheme' || lang === 'apl' || lang === 'shell' || lang === 'forth' || lang === 'math') && /^(?:#|;|⍝|%|\\)\s*@disp-begin\s*$/.test(trimmed)) {
      const start = i + 1
      let end = i + 1
      while (end < lines.length && !/^(?:#|;|⍝|%|\\)\s*@disp-end\s*$/.test(lines[end].trim())) end++
      const text = lines.slice(i, Math.min(end + 1, lines.length)).join('\n')
      pushItem(parseOne(text, start, end + 1))
      pendingTrivia = []
      i = end + 1
      continue
    }
    if ((lang === 'python' || lang === 'elixir' || lang === 'scheme' || lang === 'apl' || lang === 'shell' || lang === 'forth' || lang === 'math') && /^(?:#|;|⍝|%|\\)\s*@disp\s+/.test(trimmed)) {
      const start = i + 1
      pushItem(parseOne(raw, start, start))
      pendingTrivia = []
      i++
      continue
    }

    // Ordinary comment line (not an escape island)
    if (trimmed.startsWith(cmt) && (cmt !== '\\' || trimmed.length === 1 || /\s/.test(trimmed[1]))) {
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
          pushItem(parseOne(text, start, start + 1))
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
    pushItem(parseOne(text, start, end + 1))
    pendingTrivia = []
    i = end + 1
  }

  return { items, trailingTrivia: pendingTrivia, biSynHits: biSynStats.biSynHits, biSynMs: biSynStats.biSynMs }
}

// ---- 6. Canonical Disp Printer & Sub-Item Retentive Patch Renderer ----------

export function printSharedAstToDisp(
  e: SharedAst,
  parens = false,
  synEngine?: SynWasmEngine | null
): string {
  if (synEngine && !parens) {
    const biPrinted = prettySharedAstWithSyn(e, 'disp', synEngine)
    if (biPrinted != null) return biPrinted
  }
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
      return `[${e.elems.map((el) => printSharedAstToDisp(el, false, synEngine)).join(', ')}]`
    case 'Pipe': {
      const s = `${printSharedAstToDisp(e.x, false, synEngine)} |> ${printSharedAstToDisp(e.f, false, synEngine)}`
      return parens ? `(${s})` : s
    }
    case 'Bin': {
      const s = `${printSharedAstToDisp(e.l, true, synEngine)} ${e.op} ${printSharedAstToDisp(e.r, true, synEngine)}`
      return parens ? `(${s})` : s
    }
    case 'If': {
      const s = `if (${printSharedAstToDisp(e.cond, false, synEngine)}) { ${printSharedAstToDisp(e.then, false, synEngine)} } else { ${printSharedAstToDisp(e.els, false, synEngine)} }`
      return parens ? `(${s})` : s
    }
    case 'Lam': {
      const s = `{${e.params.join(', ')}} => ${printSharedAstToDisp(e.body, false, synEngine)}`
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
      const head = printSharedAstToDisp(cur, cur.tag === 'Lam' || cur.tag === 'If' || cur.tag === 'Bin', synEngine)
      return `${head}(${args.map((a) => printSharedAstToDisp(a, false, synEngine)).join(', ')})`
    }
    case 'Arm':
      return `${e.pat} => ${printSharedAstToDisp(e.body, false, synEngine)}`
    case 'Match':
      return `match ${printSharedAstToDisp(e.scrut, false, synEngine)} { ${e.arms.map((a) => printSharedAstToDisp(a, false, synEngine)).join(' ')} }`
    case 'Stmt':
      return `let ${e.key} := ${printSharedAstToDisp(e.val, false, synEngine)}`
    case 'Block':
      return `{ ${e.stmts.map((s) => printSharedAstToDisp(s, false, synEngine)).join('; ')} }`
    case 'Raw':
      return e.key
  }
}

function hasBalancedDelims(s: string): boolean {
  let d = 0
  let inStr = false
  for (let i = 0; i < s.length; i++) {
    const ch = s[i]
    if (ch === '"' && s[i - 1] !== '\\') inStr = !inStr
    if (inStr) continue
    if (ch === '(' || ch === '{' || ch === '[') d++
    else if (ch === ')' || ch === '}' || ch === ']') {
      d--
      if (d < 0) return false
    }
  }
  return !inStr && d === 0
}

function sliceExprSpan(expr: Expr | undefined, sourceLines: readonly string[]): string | null {
  if (!expr) return null
  const sp = spanOf(expr)
  if (!sp || sp.line < 1 || sp.endLine < sp.line || sp.endLine > sourceLines.length) return null
  let raw: string
  if (sp.line === sp.endLine) {
    raw = sourceLines[sp.line - 1].slice(sp.col - 1, sp.endCol - 1).trim()
  } else {
    const parts: string[] = [sourceLines[sp.line - 1].slice(sp.col - 1)]
    for (let ln = sp.line + 1; ln < sp.endLine; ln++) parts.push(sourceLines[ln - 1])
    parts.push(sourceLines[sp.endLine - 1].slice(0, sp.endCol - 1))
    raw = parts.join('\n').trim()
  }
  if (!raw || !hasBalancedDelims(raw)) return null
  return raw
}

function needsOuterParens(node: SharedAst): boolean {
  return node.tag === 'Bin' || node.tag === 'Lam' || node.tag === 'If' || node.tag === 'Pipe'
}

/// Render a `NodePatch` from `lens_kernel.wasm`'s `retentive_put_node` back into canonical Disp,
/// splicing exact original Disp slices for `KeepNode` sub-expressions (preserving pipes, formatting,
/// and untouched branches verbatim) while printing only modified `ReplaceNode`/`InsertNode` branches.
export function renderNodePatchToDisp(
  patch: NodePatch,
  oldExpr: Expr | undefined,
  sourceLines: readonly string[],
  synEngine?: SynWasmEngine | null,
  parens = false
): string {
  switch (patch.kind) {
    case 'KeepNode': {
      const sliced = sliceExprSpan(oldExpr, sourceLines)
      if (sliced) {
        const wrap = parens && (needsOuterParens(patch.oldNode) || /\|>|=>|\s[+\-*=!]/.test(sliced)) && !(sliced.startsWith('(') && sliced.endsWith(')'))
        return wrap ? `(${sliced})` : sliced
      }
      return printSharedAstToDisp(patch.oldNode, parens, synEngine)
    }
    case 'ReplaceNode':
    case 'InsertNode':
      return printSharedAstToDisp(patch.newNode, parens, synEngine)
    case 'PatchChildren': {
      switch (patch.tag) {
        case 'If': {
          const oldC = oldExpr?.tag === 'if' ? oldExpr.cond : undefined
          const oldT = oldExpr?.tag === 'if' ? oldExpr.thenBody : undefined
          const oldE = oldExpr?.tag === 'if' ? oldExpr.elseBody : undefined
          const c = renderNodePatchToDisp(patch.children[0], oldC, sourceLines, synEngine, false)
          const th = renderNodePatchToDisp(patch.children[1], oldT, sourceLines, synEngine, false)
          const el = renderNodePatchToDisp(patch.children[2], oldE, sourceLines, synEngine, false)
          const s = `if (${c}) { ${th} } else { ${el} }`
          return parens ? `(${s})` : s
        }
        case 'Lam': {
          const oldBody = oldExpr?.tag === 'binder' && oldExpr.fat ? oldExpr.body : undefined
          const body = renderNodePatchToDisp(patch.children[0], oldBody, sourceLines, synEngine, false)
          const s = `{${patch.meta.join(', ')}} => ${body}`
          return parens ? `(${s})` : s
        }
        case 'Bin': {
          const op = patch.meta[0] ?? '+'
          const oldL = oldExpr?.tag === 'app' && oldExpr.f.tag === 'app' ? oldExpr.f.x : undefined
          const oldR = oldExpr?.tag === 'app' && oldExpr.f.tag === 'app' ? oldExpr.x : undefined
          const l = renderNodePatchToDisp(patch.children[0], oldL, sourceLines, synEngine, true)
          const r = renderNodePatchToDisp(patch.children[1], oldR, sourceLines, synEngine, true)
          const s = `${l} ${op} ${r}`
          return parens ? `(${s})` : s
        }
        case 'Pipe': {
          const x = renderNodePatchToDisp(patch.children[0], undefined, sourceLines, synEngine, false)
          const f = renderNodePatchToDisp(patch.children[1], undefined, sourceLines, synEngine, false)
          const s = `${x} |> ${f}`
          return parens ? `(${s})` : s
        }
        case 'App': {
          // Unwrap nested `App` spine (both `PatchChildren("App")` and `KeepNode(App)`)
          // so Disp call syntax `f(a, b)` is preserved cleanly while untouched args stay verbatim.
          const args: { patch: NodePatch; expr?: Expr }[] = []
          let curPatch: NodePatch = patch
          let curOld: Expr | undefined = oldExpr
          while (true) {
            if (curPatch.kind === 'PatchChildren' && curPatch.tag === 'App') {
              args.push({ patch: curPatch.children[1], expr: curOld?.tag === 'app' ? curOld.x : undefined })
              curPatch = curPatch.children[0]
              curOld = curOld?.tag === 'app' ? curOld.f : undefined
            } else if (curPatch.kind === 'KeepNode' && curPatch.oldNode.tag === 'App') {
              args.push({
                patch: { kind: 'KeepNode', oldNode: curPatch.oldNode.x },
                expr: curOld?.tag === 'app' ? curOld.x : undefined
              })
              curPatch = { kind: 'KeepNode', oldNode: curPatch.oldNode.f }
              curOld = curOld?.tag === 'app' ? curOld.f : undefined
            } else {
              break
            }
          }
          args.reverse()
          const headNeedsParens =
            curPatch.kind === 'KeepNode'
              ? needsOuterParens(curPatch.oldNode)
              : curPatch.kind === 'ReplaceNode' || curPatch.kind === 'InsertNode'
                ? needsOuterParens(curPatch.newNode)
                : curPatch.tag === 'Lam' || curPatch.tag === 'If' || curPatch.tag === 'Bin'
          const head = renderNodePatchToDisp(curPatch, curOld, sourceLines, synEngine, headNeedsParens)
          return `${head}(${args.map((a) => renderNodePatchToDisp(a.patch, a.expr, sourceLines, synEngine, false)).join(', ')})`
        }
        case 'List': {
          const oldElems = oldExpr ? listElemsOf(oldExpr) : null
          const rendered = patch.children.map((ch, idx) => {
            const matchOld = oldElems && idx < oldElems.length && ch.kind === 'KeepNode' ? oldElems[idx] : undefined
            return renderNodePatchToDisp(ch, matchOld, sourceLines, synEngine, false)
          })
          return `[${rendered.join(', ')}]`
        }
        case 'Arm': {
          const pat = patch.meta[0] ?? '_'
          const body = renderNodePatchToDisp(patch.children[0], undefined, sourceLines, synEngine, false)
          return `${pat} => ${body}`
        }
        case 'Match': {
          const oldScrut = oldExpr?.tag === 'match' ? oldExpr.cond : undefined
          const scrut = renderNodePatchToDisp(patch.children[0], oldScrut, sourceLines, synEngine, false)
          const arms = patch.children.slice(1).map((a) => renderNodePatchToDisp(a, undefined, sourceLines, synEngine, false))
          return `match ${scrut} { ${arms.join(' ')} }`
        }
        case 'Stmt': {
          const key = patch.meta[0] ?? '_'
          const val = renderNodePatchToDisp(patch.children[0], undefined, sourceLines, synEngine, false)
          return `let ${key} := ${val}`
        }
        case 'Block': {
          const stmts = patch.children.map((s) => renderNodePatchToDisp(s, undefined, sourceLines, synEngine, false))
          return `{ ${stmts.join('; ')} }`
        }
        default:
          return patch.children.map((c) => renderNodePatchToDisp(c, undefined, sourceLines, synEngine, false)).join(' ')
      }
    }
  }
}

function emitCanonicalItem(
  vi: ParsedViewItem,
  opts: {
    isLet: boolean
    curried: boolean
    typeText: string | null
    style: StyleProfile
    nodePatch?: NodePatch
    oldBodyExpr?: Expr
    oldSourceLines?: readonly string[]
  },
  engine: LensWasmEngine,
  synEngine?: SynWasmEngine | null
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
    return `test ${printSharedAstToDisp(l, false, synEngine)} = ${printSharedAstToDisp(r, false, synEngine)}`
  }
  const prefix = opts.isLet ? 'let ' : ''
  const ty = opts.typeText ? ` : ${opts.typeText}` : ''
  if (opts.nodePatch && opts.oldSourceLines) {
    const rendered = renderNodePatchToDisp(opts.nodePatch, opts.oldBodyExpr, opts.oldSourceLines, synEngine, false)
    return `${prefix}${p.name}${ty} := ${rendered}`
  }
  const itemStyle: StyleProfile = { ...opts.style, curried: opts.curried }
  const styledBody = engine.applyStyleAst(itemStyle, engine.normalizeAst(p.body))
  return `${prefix}${p.name}${ty} := ${printSharedAstToDisp(styledBody, false, synEngine)}`
}

// ---- 7. Retentive `put` (`View Edit -> Canonical Disp`) via WASM Lens -------

export interface PatchItemReport {
  viewStartLine: number
  viewEndLine: number
  name: string
  action: PatchAction
  label: string
  parseError?: string
  /** Sub-item AST/CST patch produced by `lens_kernel.wasm`'s `retentive_put_node` on `Update`. */
  nodePatch?: NodePatch
  /** Sub-item retentiveness counters (untouched `KeepNode` vs `ReplaceNode`/`InsertNode`). */
  nodeSummary?: NodePatchSummary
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
  subItemKeptNodes: number
  subItemReplacedNodes: number
  synBiSynParseCount: number
  wasmMs: number
}

/// Apply an edit made in an external syntax view back into the canonical Disp buffer
/// using Disp's Flywheel-compiled WASM retentive lens (`lens_kernel.wasm` + `syn_engine.wasm`).
export function putViewToCanonical(
  oldDispSource: string,
  editedViewText: string,
  viewId: SyntaxViewId,
  engine: LensWasmEngine,
  prevSpans?: readonly ProjectedItemSpan[],
  synEngine?: SynWasmEngine | null
): ProjectionPutResult {
  const oldSourceLines = oldDispSource.split('\n')
  const oldCst = parseCanonicalCst(oldDispSource, synEngine)
  const canonMetas = oldCst.items.map((it) => it.meta)
  const { style, elapsedMs: tStyle } = engine.inferStyle(oldCst.indent, canonMetas)

  const parsed = parseViewBuffer(editedViewText, viewId, prevSpans, oldCst.items, synEngine)
  // Enrich mid-keystroke view holes with exact `syn_engine.wasm` missing-delimiter hints
  let synDiagMs = parsed.biSynMs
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
  let subItemKeptNodes = 0
  let subItemReplacedNodes = 0
  let nodePatchMs = 0

  for (let i = 0; i < parsed.items.length; i++) {
    const vi = parsed.items[i]
    const act = plan[i] ?? { kind: 'PendingHole', oldId: null, noteCode: 6 }
    const report: PatchItemReport = {
      viewStartLine: vi.viewStartLine,
      viewEndLine: vi.viewEndLine,
      name: vi.meta.name || vi.meta.kind,
      action: act,
      label: NOTE_LABELS[act.noteCode] ?? act.kind,
      parseError: vi.parseError
    }
    reports.push(report)

    switch (act.kind) {
      case 'Keep': {
        keptCount++
        const old = oldById.get(act.oldId)
        if (old) {
          const triv = triviaMatchesOld(vi.triviaBefore, old.triviaBefore, viewId)
            ? old.triviaBefore
            : translateTriviaToDisp(vi.triviaBefore, viewId)
          if (triv.length) outChunks.push(...triv)
          outChunks.push(old.rawText)
        }
        break
      }
      case 'EscapeKeep': {
        keptCount++
        escapeCount++
        const old = oldById.get(act.oldId)
        if (old) {
          const triv = triviaMatchesOld(vi.triviaBefore, old.triviaBefore, viewId)
            ? old.triviaBefore
            : translateTriviaToDisp(vi.triviaBefore, viewId)
          if (triv.length) outChunks.push(...triv)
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
        const triv =
          old && triviaMatchesOld(vi.triviaBefore, old.triviaBefore, viewId)
            ? old.triviaBefore
            : translateTriviaToDisp(vi.triviaBefore, viewId)
        if (triv.length) outChunks.push(...triv)
        const payloadType = vi.payload?.kind === 'def' ? vi.payload.typeText : null
        const finalType = act.keepOldType && old?.typeText ? old.typeText : payloadType
        const itemStyle: StyleProfile = { ...style, curried: act.keepCurried }

        // Sub-item retentive AST alignment via `lens_kernel.wasm`'s `retentive_put_node`
        let nodePatch: NodePatch | undefined
        if (old?.rawBodyAst && vi.payload?.kind === 'def') {
          const np = engine.retentivePutNode(itemStyle, old.rawBodyAst, vi.payload.body)
          nodePatch = np.patch
          nodePatchMs += np.elapsedMs
          const summary = summarizeNodePatch(nodePatch)
          report.nodePatch = nodePatch
          report.nodeSummary = summary
          subItemKeptNodes += summary.keptNodes
          subItemReplacedNodes += summary.replacedNodes + summary.insertedNodes
        } else if (old && vi.payload?.kind === 'test') {
          const np = engine.retentivePutNode(itemStyle, old.meta.ast, vi.meta.ast)
          nodePatchMs += np.elapsedMs
          const summary = summarizeNodePatch(np.patch)
          report.nodePatch = np.patch
          report.nodeSummary = summary
          subItemKeptNodes += summary.keptNodes
          subItemReplacedNodes += summary.replacedNodes + summary.insertedNodes
        }

        outChunks.push(
          emitCanonicalItem(
            vi,
            {
              isLet: act.keepLet,
              curried: act.keepCurried,
              typeText: finalType,
              style,
              nodePatch,
              oldBodyExpr: old?.bodyExpr,
              oldSourceLines: old?.bodyExprSource ? old.bodyExprSource.split('\n') : oldSourceLines
            },
            engine,
            synEngine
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
            engine,
            synEngine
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
    subItemKeptNodes,
    subItemReplacedNodes,
    synBiSynParseCount: parsed.biSynHits,
    wasmMs: tStyle + tPut + nodePatchMs + oldCst.synWasmMs + synDiagMs
  }
}
