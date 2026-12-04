// Continuous <1ms cross-syntax playground analyzer powered by Disp's own carved
// `Syn` data trees (`lib/syntax/module_syn.disp` decoded via `src/syntax/syn_mirror.ts`).
//
// Zero per-language logic: switching `#syntax "../syntax/frontends/<name>.disp"`
// swaps the active `SynGrammar` JSON and automatically drives:
//   - Live semantic highlighting (keywords, punct, numbers, strings, vars, ops)
//   - Instant character-span red wavy squiggles + hover tooltips (`parseDiagSyn` / `parseRecoverSyn`)
//   - Context-sensitive cursor autocomplete (`completeAtSyn`)

import { StateEffect, StateField, RangeSetBuilder, type Extension } from '@codemirror/state'
import { Decoration, EditorView, hoverTooltip, type DecorationSet, type Tooltip } from '@codemirror/view'
import type { Completion, CompletionContext, CompletionResult } from '@codemirror/autocomplete'
import {
  completeAtSyn,
  highlightSynResilient,
  parseDiagSyn,
  parseRecoverSyn,
  type SynDiag,
  type SynGrammar
} from '../../../../src/syntax/syn_mirror.ts'

export interface ActiveSyntax {
  name: string
  grammar: SynGrammar
}

export interface SynAnalysisState {
  active: ActiveSyntax | null
  diags: SynDiag[]
  elapsedMs: number
}

export interface SyntaxPresetMeta {
  id: string
  label: string
  frontendPath: string | null
  starter: string
}

export const SYNTAX_PRESETS: SyntaxPresetMeta[] = [
  {
    id: 'disp',
    label: 'Disp',
    frontendPath: null,
    starter: ''
  },
  {
    id: 'haskell',
    label: 'Haskell',
    frontendPath: '../syntax/frontends/haskell.disp',
    starter: `#syntax "../syntax/frontends/haskell.disp"
// Carved Haskell module syntax — live analyzed from Disp's Syn tree
import raw "../prelude.disp"

def id :: Nat -> Nat = \\x -> x
def inc2 = \\n -> succ (succ n)
def four = inc2 2
test four = 4
`
  },
  {
    id: 'rust',
    label: 'Rust',
    frontendPath: '../syntax/frontends/rust.disp',
    starter: `#syntax "../syntax/frontends/rust.disp"
// Carved Rust module syntax — live analyzed from Disp's Syn tree
use raw "../prelude.disp";

fn id : Nat -> Nat = |x| x;
fn inc2 = |n| succ(succ(n));
fn four = inc2(2);
assert four = 4;
`
  },
  {
    id: 'python',
    label: 'Python',
    frontendPath: '../syntax/frontends/python.disp',
    starter: `#syntax "../syntax/frontends/python.disp"
// Carved Python module syntax — live analyzed from Disp's Syn tree
import raw "../prelude.disp"

def id : Nat -> Nat = lambda x : x
def inc2 = lambda n : succ(succ(n))
def four = inc2(2)
assert four = 4
`
  },
  {
    id: 'scheme',
    label: 'Scheme',
    frontendPath: '../syntax/frontends/scheme.disp',
    starter: `#syntax "../syntax/frontends/scheme.disp"
// Carved Scheme module syntax — live analyzed from Disp's Syn tree
(open (use_raw "../prelude.disp"))

(def id : (arrow Nat Nat) (lambda (x) x))
(def inc2 (lambda (n) (succ (succ n))))
(def four (inc2 2))
(test four 4)
`
  },
  {
    id: 'elixir',
    label: 'Elixir',
    frontendPath: '../syntax/frontends/elixir.disp',
    starter: `#syntax "../syntax/frontends/elixir.disp"
// Carved Elixir module syntax — live analyzed from Disp's Syn tree
import raw "../prelude.disp"

def id : Nat -> Nat = fn x -> x end
def inc2 = fn n -> succ(succ(n)) end
def four = inc2(2)
test four = 4
`
  }
]

const HEADER_RE = /^[ \t]*#syntax[ \t]+"([^"\r\n]+)"[ \t]*(?:\/\/.*|;.*)?$/

/// Detect if the buffer begins with `#syntax ".../frontends/<name>.disp"`.
export function detectSyntaxPresetId(doc: string): string | null {
  const lines = doc.split('\n')
  for (const rawLine of lines) {
    const line = rawLine.endsWith('\r') ? rawLine.slice(0, -1) : rawLine
    if (/^[ \t]*$/.test(line)) continue
    const m = line.match(HEADER_RE)
    if (!m) return null
    const fm = m[1].match(/frontends\/([a-z0-9_]+)\.disp$/)
    return fm ? fm[1] : null
  }
  return null
}

/// Split off a leading `#syntax "..."` line while keeping exact character offsets.
function splitSyntaxHeader(doc: string): { headerFrom: number; headerTo: number; bodyStart: number; body: string } {
  let offset = 0
  const lines = doc.split('\n')
  for (let i = 0; i < lines.length; i++) {
    const rawLine = lines[i]
    const clean = rawLine.endsWith('\r') ? rawLine.slice(0, -1) : rawLine
    const lineEnd = offset + rawLine.length
    if (/^[ \t]*$/.test(clean)) {
      offset = lineEnd + 1
      continue
    }
    if (HEADER_RE.test(clean)) {
      const bodyStart = Math.min(doc.length, lineEnd + 1)
      return { headerFrom: offset, headerTo: lineEnd, bodyStart, body: doc.slice(bodyStart) }
    }
    break
  }
  return { headerFrom: -1, headerTo: -1, bodyStart: 0, body: doc }
}

export const setActiveSynGrammar = StateEffect.define<ActiveSyntax | null>()

interface InternalSynState {
  active: ActiveSyntax | null
  diags: SynDiag[]
  elapsedMs: number
  deco: DecorationSet
}

function buildAnalysis(docText: string, active: ActiveSyntax | null, showUnderline = true): InternalSynState {
  if (!active) {
    return { active: null, diags: [], elapsedMs: 0, deco: Decoration.none }
  }

  const t0 = performance.now()
  const { headerFrom, headerTo, bodyStart, body } = splitSyntaxHeader(docText)
  const items: { from: number; to: number; deco: Decoration }[] = []

  // 1. Highlight the `#syntax "..."` directive line
  if (headerFrom >= 0 && headerTo > headerFrom) {
    items.push({ from: headerFrom, to: headerTo, deco: Decoration.mark({ class: 'syn-hl-directive' }) })
  }

  // 2. Highlight `//` line comments inside body
  let pos = 0
  let inStr = false
  while (pos < body.length) {
    const ch = body[pos]
    if (ch === '"') {
      inStr = !inStr
      pos++
    } else if (!inStr && ch === '/' && body[pos + 1] === '/') {
      const start = pos
      while (pos < body.length && body[pos] !== '\n') pos++
      items.push({
        from: bodyStart + start,
        to: bodyStart + pos,
        deco: Decoration.mark({ class: 'syn-hl-comment' })
      })
    } else {
      if (ch === '\n') inStr = false
      pos++
    }
  }

  // 3. Semantic token highlighting from the carved `Syn` grammar
  const hlSpans = highlightSynResilient(active.grammar, 'module', body)
  for (const sp of hlSpans) {
    const from = bodyStart + sp.start
    const to = bodyStart + sp.end
    if (to > from && to <= docText.length) {
      items.push({ from, to, deco: Decoration.mark({ class: `syn-hl-${sp.role}` }) })
    }
  }

  // 4. Instant parse diagnostics (furthest failure + post-commit recovery)
  const diags: SynDiag[] = []
  if (body.trim().length > 0) {
    const diagRes = parseDiagSyn(active.grammar, 'module', body)
    if (!diagRes.ok) {
      const rec = parseRecoverSyn(active.grammar, 'module', body)
      const byPos = new Map<number, SynDiag>()
      for (const d of rec.diags) {
        if (d.tokPos >= diagRes.diag.tokPos) byPos.set(d.tokPos, d)
      }
      if (!byPos.has(diagRes.diag.tokPos)) byPos.set(diagRes.diag.tokPos, diagRes.diag)
      for (const d of byPos.values()) {
        let from = Math.max(0, Math.min(bodyStart + d.start, docText.length))
        let to = Math.max(from, Math.min(bodyStart + d.end, docText.length))
        if (from === to && docText.length > 0) {
          // At EOF or zero-width span: underline the preceding non-whitespace token so the squiggle + hover are visible
          let back = from
          while (back > bodyStart && /\s/.test(docText[back - 1])) back--
          if (back > bodyStart) {
            from = back - 1
            to = back
          }
        }
        diags.push({ ...d, start: from, end: to })
      }
    }
  }

  if (showUnderline) {
    for (const d of diags) {
      if (d.end > d.start) {
        items.push({ from: d.start, to: d.end, deco: Decoration.mark({ class: 'syn-diag-underline' }) })
      }
    }
  }

  items.sort((a, b) => a.from - b.from || a.to - b.to)
  const builder = new RangeSetBuilder<Decoration>()
  for (const it of items) builder.add(it.from, it.to, it.deco)

  return {
    active,
    diags,
    elapsedMs: performance.now() - t0,
    deco: builder.finish()
  }
}

let synShowUnderline = true

export const synAnalyzerField = StateField.define<InternalSynState>({
  create: () => ({ active: null, diags: [], elapsedMs: 0, deco: Decoration.none }),
  update(state, tr) {
    let active = state.active
    let grammarChanged = false
    for (const e of tr.effects) {
      if (e.is(setActiveSynGrammar)) {
        active = e.value
        grammarChanged = true
      }
    }
    if (!grammarChanged && !tr.docChanged) return state
    return buildAnalysis(tr.state.doc.toString(), active, synShowUnderline)
  },
  provide: (f) => EditorView.decorations.from(f, (s) => s.deco)
})

function formatExpected(exp: string[]): string {
  const shown = exp.slice(0, 8).join(', ')
  return exp.length > 8 ? `${shown}, …` : shown
}

const synDiagHover = hoverTooltip((view, pos): Tooltip | null => {
  const st = view.state.field(synAnalyzerField)
  if (!st.active || st.diags.length === 0) return null
  const hit = st.diags.find((d) => {
    const lo = Math.max(0, d.start - 1)
    const hi = Math.max(d.end, d.start + 1)
    return pos >= lo && pos <= hi
  })
  if (!hit) return null
  return {
    pos: hit.start,
    end: Math.max(hit.end, hit.start),
    above: true,
    create() {
      const dom = document.createElement('div')
      dom.className = 'syn-diag-tip'
      const exp = formatExpected(hit.expected)
      dom.textContent = `Expected ${exp || 'valid syntax'} · found ${hit.found}`
      return { dom }
    }
  }
})

/// Context-sensitive cross-syntax autocomplete derived directly from `Syn` (`completeAtSyn`).
export function synCompletionSource(ctx: CompletionContext): CompletionResult | null {
  const st = ctx.state.field(synAnalyzerField, false)
  if (!st?.active) return null
  const docText = ctx.state.doc.toString()
  const { bodyStart, body } = splitSyntaxHeader(docText)
  if (ctx.pos < bodyStart) return null

  const word = ctx.matchBefore(/[A-Za-z_][\w']*/)
  if (!word && !ctx.explicit) return null
  const from = word?.from ?? ctx.pos
  const prefix = body.slice(0, Math.max(0, from - bodyStart))
  const expected = completeAtSyn(st.active.grammar, 'module', prefix)
  if (expected.length === 0) return null

  const options: Completion[] = []
  for (const tok of expected) {
    if (tok === '<ident>' || tok === '<number>' || tok === '<string>' || tok === '<eof>' || tok === '<handled-op>') continue
    const isWord = /^[A-Za-z_]/.test(tok)
    options.push({
      label: tok,
      type: isWord ? 'keyword' : 'operator',
      detail: `${st.active.name} syntax`,
      boost: isWord ? 10 : 4
    })
  }
  if (options.length === 0) return null
  return { from, validFor: /^[A-Za-z_][\w']*$/, options }
}

export function synAnalyzerExtensions(opts?: { hover?: boolean; underline?: boolean }): Extension[] {
  synShowUnderline = opts?.underline !== false
  return opts?.hover === false ? [synAnalyzerField] : [synAnalyzerField, synDiagHover]
}
