import { readFileSync } from 'node:fs'
import { HOMEPAGE_PRESETS, type HomepagePreset } from '$lib/disp/homepage-presets'
import { createLensWasmFromBytes } from '$lib/disp/lens-wasm'
import { createSynWasmFromBytes } from '$lib/disp/syn-wasm'
import { encodeShared } from '$lib/disp/share'
import { projectDispWithLens, type ProjectedItemSpan } from '$lib/editor/bidirectional-lens'
import { SYNTAX_VIEW_ORDER, type SyntaxViewId } from '$lib/editor/syntax-options'
import { samples } from '$lib/learn/code-samples'

// Project once at prerender time. Playground opens the same source with the same engines.
export async function load() {
  const reducer = readFileSync('static/disp_boot.wasm')
  const lens = createLensWasmFromBytes(readFileSync('static/lens_kernel.wasm'), reducer)
  const syntax = createSynWasmFromBytes(readFileSync('static/syn_engine.wasm'), reducer)
  async function project({ source, ...preset }: HomepagePreset) {
    const views = {} as Record<SyntaxViewId, string>
    const lineNumbers = {} as Record<SyntaxViewId, Record<number, number>>
    const spans = {} as Record<SyntaxViewId, ProjectedItemSpan[]>
    for (const id of SYNTAX_VIEW_ORDER) {
      const view = projectDispWithLens(source, id, lens, syntax)
      views[id] = view.text
      lineNumbers[id] = Object.fromEntries(view.canonToView)
      spans[id] = view.spans.map(({ canonId, canonStartLine, canonEndLine, viewStartLine, viewEndLine, isEscape }) => ({
        canonId,
        canonStartLine,
        canonEndLine,
        viewStartLine,
        viewEndLine,
        isEscape
      }))
    }
    return { ...preset, views, lineNumbers, spans, hash: await encodeShared(source) }
  }

  const { context, code, breakIt } = samples.taste
  const first: HomepagePreset = {
    id: 'first-program',
    label: 'First program',
    summary: 'A function checked on every input',
    source: context + '\n' + code + '\n',
    perf: { naive: {}, opt: {} }
  }
  const broken = { ...first, source: context + '\n' + breakIt!.code + '\n' }
  return {
    presets: await Promise.all([first, ...HOMEPAGE_PRESETS].map(project)),
    broken: await project(broken)
  }
}
