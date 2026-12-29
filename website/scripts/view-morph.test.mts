import { describe, it } from 'node:test'
import assert from 'node:assert/strict'
import { tokenizeViewLine } from '../src/lib/editor/syntax-view.ts'
import { mathLineToLatex, renderMathLineHtml } from '../src/lib/editor/math-katex.ts'
import { isWrapReflow, splitCommentToken, tagLineTokens } from '../src/lib/editor/view-morph.ts'

describe('view-morph atomic tokenization and wrap-reflow classification', () => {
  it('splits comments byte-for-byte into sigil, whitespace, and words', () => {
    for (const line of [
      "// `:` is verified by disp's self-hosted kernel for EVERY input, not just tests.",
      "# `:` is verified by disp's self-hosted kernel for EVERY input, not just tests.",
      '-- Does adding one to any natural number always give a natural number?',
      '; Is 3 a natural number?',
      '⍝ APL comment line',
      '\\ Forth comment line',
      '% Math comment line',
      '  /// doc comment'
    ]) {
      const atoms = splitCommentToken(line)
      assert.equal(atoms.map((a) => a.text).join(''), line)
      const sigil = atoms.find((a) => a.kind === 'sigil')
      assert.ok(sigil, `expected sigil in ${line}`)
      assert.ok(atoms.some((a) => a.kind === 'word'))
    }
  })

  it('renders Math view code lines to KaTeX HTML while leaving comments and escapes untouched', () => {
    assert.equal(mathLineToLatex('% A comment'), null)
    assert.equal(mathLineToLatex('% @disp raw_thing', true), null)
    const defTex = mathLineToLatex('bool_to_nat : Bool → Nat ≜ b ↦ (1 if b, 0 otherwise)')
    assert.ok(defTex && defTex.includes('\\begin{cases}') && defTex.includes('\\mathbb{B}') && defTex.includes('\\mathbb{N}'))
    const html = renderMathLineHtml('bool_to_nat : Bool → Nat ≜ b ↦ (1 if b, 0 otherwise)')
    assert.ok(html && html.includes('class="katex"'))
  })

  it('pairs comment sigils as syntax slots and every comment word as identical atoms across dialects', () => {
    const dispLine = "// `:` is verified by disp's self-hosted kernel for EVERY input, not just tests."
    const elixirLine = "# `:` is verified by disp's self-hosted kernel for EVERY input, not just tests."

    const dispTagged = tagLineTokens(tokenizeViewLine(dispLine, 'disp'), 'disp', 'c4', new Map())
    const elixirTagged = tagLineTokens(tokenizeViewLine(elixirLine, 'elixir'), 'elixir', 'c4', new Map())

    const dispNonWs = dispTagged.filter((t) => t.tok.text.trim().length > 0)
    const elixirNonWs = elixirTagged.filter((t) => t.tok.text.trim().length > 0)

    assert.equal(dispNonWs.length, elixirNonWs.length)
    assert.equal(dispNonWs[0].tok.text, '//')
    assert.equal(elixirNonWs[0].tok.text, '#')
    assert.equal(dispNonWs[0].key, elixirNonWs[0].key)
    assert.equal(dispNonWs[0].isSyntaxSlot, true)
    assert.equal(elixirNonWs[0].isSyntaxSlot, true)

    // Every word after the sigil matches identically with the same key and lineKey.
    for (let i = 1; i < dispNonWs.length; i++) {
      assert.equal(dispNonWs[i].tok.text, elixirNonWs[i].tok.text)
      assert.equal(dispNonWs[i].key, elixirNonWs[i].key)
      assert.equal(dispNonWs[i].lineKey, elixirNonWs[i].lineKey)
      assert.equal(dispNonWs[i].isSyntaxSlot, false)
    }
  })

  it('distinguishes soft line-wrap reflow from whole-line vertical shift or multi-line item split', () => {
    // Word `not` wraps up from sub-row 1 to sub-row 0 on the same comment line -> wrap reflow!
    assert.equal(
      isWrapReflow(
        { lineKey: 'cmt|body', wrapRow: 1, left: 0, top: 60 },
        { lineKey: 'cmt|body', wrapRow: 0, left: 420, top: 40 }
      ),
      true
    )

    // Whole unwrapped line moves down by +1 line because Haskell inserted a signature above -> NOT a wrap reflow!
    assert.equal(
      isWrapReflow(
        { lineKey: 'c12:0', wrapRow: 0, left: 320, top: 200 },
        { lineKey: 'c12:0', wrapRow: 0, left: 230, top: 220 }
      ),
      false
    )

    // Token moves from single-line Disp `c5:0` to Haskell body line `c5:1` -> NOT a soft wrap reflow!
    assert.equal(
      isWrapReflow(
        { lineKey: 'c5:0', wrapRow: 0, left: 240, top: 80 },
        { lineKey: 'c5:1', wrapRow: 0, left: 90, top: 100 }
      ),
      false
    )
  })
})
