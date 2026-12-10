// CodeMirror 6 grammar-derived autocomplete powered natively by Disp's `syn_engine.wasm`
// (`vm_complete_at` from `lib/syntax/vm.disp`). Works identically across all 8 views
// (`disp`, `compact`, `dense`, `haskell`, `rust`, `python`, `scheme`, `elixir`) with zero
// per-language completion logic.

import { autocompletion, type Completion, type CompletionContext, type CompletionResult } from '@codemirror/autocomplete'
import type { Extension } from '@codemirror/state'
import type { SynWasmEngine } from '../disp/syn-wasm.ts'
import type { SyntaxViewId } from './syntax-view.ts'

const TOKEN_PLACEHOLDERS = new Set(['<ident>', '<number>', '<string>', '<op>'])

/// Extract the right-hand expression prefix on the current line when editing inside a binding
/// (e.g. `not := {b} => if b ` -> `if b `, `= not ? b ` -> `? b `), falling back to the item slot.
function extractCompletionSlice(lineBeforeCursor: string, viewId: SyntaxViewId): { slot: 'expr' | 'item'; prefix: string } {
  const trimmed = lineBeforeCursor.trimStart()
  if (trimmed.length === 0) return { slot: 'item', prefix: '' }

  // Dense item headers (`= name <expr>`, `: name T <expr>`, `! <expr> <expr>`)
  if (viewId === 'dense') {
    const mDef = trimmed.match(/^=\s+[A-Za-z_][A-Za-z0-9_]*\s+(.*)$/)
    if (mDef) return { slot: 'expr', prefix: mDef[1] }
    const mTest = trimmed.match(/^!\s+(.*)$/)
    if (mTest) return { slot: 'expr', prefix: mTest[1] }
    return { slot: 'item', prefix: trimmed }
  }

  // Common RHS separators across Disp / Compact / Haskell / Rust / Python / Elixir
  const rhsPatterns = [
    /^[^]*?:=\s*(.*)$/,
    /^[^]*?,\s*do:\s*(.*)$/,
    /^[^]*?:\s*return\s+(.*)$/,
    /^\s*(?:pub\s+)?fn\s+[A-Za-z_][A-Za-z0-9_]*\s*\([^)]*\)\s*(?:->\s*[^{]+)?\{\s*(.*)$/,
    /^\s*(?:let\s+|const\s+)?[A-Za-z_][A-Za-z0-9_]*(?:\s+[A-Za-z_][A-Za-z0-9_]*)*\s*=\s*(.*)$/
  ]
  for (const re of rhsPatterns) {
    const m = trimmed.match(re)
    if (m) return { slot: 'expr', prefix: m[1] }
  }
  return { slot: 'expr', prefix: trimmed }
}

/// Build a CodeMirror autocomplete extension querying `syn_engine.wasm`'s `vm_complete_at`.
export function synWasmAutocompleteExtension(
  getSynEngine: () => SynWasmEngine | null,
  getViewId: () => SyntaxViewId,
  getScopeNames: () => string[]
): Extension {
  const source = (ctx: CompletionContext): CompletionResult | null => {
    const engine = getSynEngine()
    const viewId = getViewId()
    if (!engine || !engine.hasBiSynDialect(viewId)) return null

    const line = ctx.state.doc.lineAt(ctx.pos)
    const beforeLine = line.text.slice(0, ctx.pos - line.from)

    // Determine partial word being typed so we query `vm_complete_at` on the prefix BEFORE that word
    const wordMatch = beforeLine.match(/[A-Za-z_][A-Za-z0-9_]*$/)
    const partial = wordMatch ? wordMatch[0] : ''
    const from = ctx.pos - partial.length
    if (!ctx.explicit && partial.length === 0 && !/[\s({[\]=:?]$/.test(beforeLine)) {
      return null
    }

    const prefixBeforeWord = beforeLine.slice(0, beforeLine.length - partial.length)
    const { slot, prefix } = extractCompletionSlice(prefixBeforeWord, viewId)

    let expected: string[]
    try {
      expected = engine.completeAt(viewId, slot, prefix, true).expected
    } catch {
      return null
    }
    if (expected.length === 0) return null

    const options: Completion[] = []
    const seen = new Set<string>()
    let wantsIdent = false

    for (const tok of expected) {
      if (tok === '<ident>') {
        wantsIdent = true
        continue
      }
      if (TOKEN_PLACEHOLDERS.has(tok) || seen.has(tok)) continue
      seen.add(tok)
      const isKw = /^[A-Za-z_]+$/.test(tok)
      options.push({
        label: tok,
        type: isKw ? 'keyword' : 'operator',
        detail: `${viewId} grammar`,
        boost: isKw ? 2 : 1
      })
    }

    if (wantsIdent) {
      for (const name of getScopeNames()) {
        if (seen.has(name)) continue
        seen.add(name)
        options.push({
          label: name,
          type: 'variable',
          detail: 'in scope',
          boost: 0
        })
      }
    }

    if (options.length === 0) return null
    return {
      from,
      options,
      validFor: /^[A-Za-z0-9_]*$/
    }
  }

  return autocompletion({
    override: [source],
    activateOnTyping: true,
    maxRenderedOptions: 14
  })
}
