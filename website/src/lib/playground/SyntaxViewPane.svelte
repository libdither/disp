<script lang="ts">
  // Live Bidirectional Syntax Lens Editor over a canonical Disp buffer.
  //
  // Powered by Disp's Flywheel-compiled WebAssembly lens (`lens_kernel.wasm` from
  // `lib/syntax/lens.disp`):
  //   - Projects canonical Disp into editable Haskell, Rust, Python, Scheme, or Elixir
  //     with item-level CST preservation, comment trivia, and verbatim `@disp` islands.
  //   - Edits made directly in the target language run `retentive_put_items` in WASM:
  //     unchanged items stay byte-for-byte untouched in Disp (`GetPut ✓`), modified or
  //     inserted items adopt the file's inferred `StyleProfile`, and mid-keystroke
  //     syntax errors stay safely buffered as `PendingHole` without clobbering Disp.
  import { onDestroy, onMount, untrack } from 'svelte'
  import { base } from '$app/paths'
  import { EditorState, RangeSetBuilder, StateEffect, StateField } from '@codemirror/state'
  import {
    Decoration,
    EditorView,
    WidgetType,
    highlightActiveLine,
    highlightActiveLineGutter,
    keymap,
    lineNumbers,
    type DecorationSet
  } from '@codemirror/view'
  import { defaultKeymap, history, historyKeymap, indentWithTab } from '@codemirror/commands'
  import {
    SYNTAX_VIEWS,
    classifyEscapeLines,
    tokenizeEscapeLine,
    tokenizeViewLine,
    type SyntaxViewId
  } from '$lib/editor/syntax-view'
  import { renderMathLineHtml } from '$lib/editor/math-katex'
  import {
    projectDispWithLens,
    putViewToCanonical,
    type LensProjection,
    type ProjectedItemSpan,
    type ProjectionPutResult
  } from '$lib/editor/bidirectional-lens'
  import { loadLensWasm, type LensWasmEngine } from '$lib/disp/lens-wasm'
  import { loadSynWasm, type SynWasmEngine } from '$lib/disp/syn-wasm'
  import {
    captureViewMorphSnapshot,
    playViewMorph,
    type ViewMorphSnapshot
  } from '$lib/editor/view-morph'
  import { synWasmAutocompleteExtension } from '$lib/editor/syn-wasm-cm'
  import { dispEditorTheme, eolSlotExtension, wrapEolSlot } from '$lib/editor/disp-language'
  import type { RunOutcome } from '$lib/disp/protocol'
  import type { InspectorError } from '$lib/playground/Inspector.svelte'

  interface Props {
    source: string
    viewId: SyntaxViewId
    outcome?: RunOutcome | null
    errors?: InspectorError[]
    activeErrorId?: string | null
    isFunctionName?: (name: string) => boolean
    onRunFile?: () => void
    initialEngine?: LensWasmEngine | null
    initialSynEngine?: SynWasmEngine | null
    initialMorph?: ViewMorphSnapshot | null
    onMorphConsumed?: () => void
    onRegisterMorphSnap?: (fn: (() => ViewMorphSnapshot | null) | null) => void
    onRegisterMorphTarget?: (
      target: {
        view: EditorView
        host: HTMLElement
        getSpans: () => ProjectedItemSpan[] | undefined
        skipNextMorph: () => void
        cancelMorph: () => void
      } | null
    ) => void
    onCanonicalPatch: (nextDispSource: string) => void
    onSelectLine?: (canonLine: number) => void
    onSelectError?: (err: InspectorError) => void
  }

  let {
    source,
    viewId,
    outcome = null,
    errors = [],
    activeErrorId = null,
    isFunctionName = () => false,
    onRunFile,
    initialEngine = null,
    initialSynEngine = null,
    initialMorph = null,
    onMorphConsumed,
    onRegisterMorphSnap,
    onRegisterMorphTarget,
    onCanonicalPatch,
    onSelectLine,
    onSelectError
  }: Props = $props()

  let engine = $state.raw<LensWasmEngine | null>(untrack(() => initialEngine))
  let synEngine = $state.raw<SynWasmEngine | null>(untrack(() => initialSynEngine))
  let loadError = $state<string | null>(null)
  let projection = $state.raw<LensProjection | null>(null)
  let lastPut = $state.raw<ProjectionPutResult | null>(null)

  let editorHost: HTMLDivElement | undefined
  let cmView = $state.raw<EditorView | undefined>(undefined)
  let cancelMorph: (() => void) | null = null
  let skipNextMorphOnce = false
  let suppressDocChange = false
  let lastSyncedDisp = ''
  let lastSyncedViewId: SyntaxViewId | '' = ''
  let lastSyncedSpans: ProjectedItemSpan[] | undefined = undefined

  const meta = $derived(SYNTAX_VIEWS.find((v) => v.id === viewId) ?? SYNTAX_VIEWS[0])

  function scopeNamesForCompletion(): string[] {
    const names = new Set<string>()
    if (projection) {
      for (const it of projection.cst.items) {
        if (it.name) names.add(it.name)
      }
    }
    if (outcome) {
      for (const d of outcome.defs) {
        if (d.name) names.add(d.name)
      }
    }
    return [...names]
  }

  // ---- CodeMirror semantic highlighter + inline badges ----------------------

  const setViewLangEffect = StateEffect.define<SyntaxViewId>()
  const viewLangField = StateField.define<SyntaxViewId>({
    create: () => 'rust',
    update(val, tr) {
      for (const e of tr.effects) if (e.is(setViewLangEffect)) val = e.value
      return val
    }
  })

  function buildTokenDecos(state: EditorState, lang: SyntaxViewId): DecorationSet {
    const b = new RangeSetBuilder<Decoration>()
    const allLines: string[] = []
    for (let ln = 1; ln <= state.doc.lines; ln++) allLines.push(state.doc.line(ln).text)
    const escMap = classifyEscapeLines(allLines)
    for (let ln = 1; ln <= state.doc.lines; ln++) {
      const line = state.doc.line(ln)
      const escKind = escMap.get(ln)
      const toks = escKind ? tokenizeEscapeLine(line.text, escKind) : tokenizeViewLine(line.text, lang)
      let off = line.from
      for (const tok of toks) {
        const end = off + tok.text.length
        if (tok.role !== 'var' && tok.text.trim()) {
          b.add(off, end, Decoration.mark({ class: `svp-tok-${tok.role}` }))
        }
        off = end
      }
    }
    return b.finish()
  }

  class MathKatexWidget extends WidgetType {
    html: string
    constructor(html: string) {
      super()
      this.html = html
    }
    override eq(other: MathKatexWidget): boolean {
      return this.html === other.html
    }
    override toDOM(): HTMLElement {
      const el = document.createElement('span')
      el.className = 'math-katex-line'
      el.innerHTML = this.html
      return el
    }
    override ignoreEvent(): boolean {
      return false
    }
  }

  function buildMathKatexDecos(state: EditorState, lang: SyntaxViewId, editingLine: number | null): DecorationSet {
    if (lang !== 'math') return Decoration.none
    const b = new RangeSetBuilder<Decoration>()
    const allLines: string[] = []
    for (let ln = 1; ln <= state.doc.lines; ln++) allLines.push(state.doc.line(ln).text)
    const escMap = classifyEscapeLines(allLines)
    for (let ln = 1; ln <= state.doc.lines; ln++) {
      if (ln === editingLine) continue
      const line = state.doc.line(ln)
      const html = renderMathLineHtml(line.text, escMap.has(ln))
      if (html && line.from < line.to) {
        b.add(line.from, line.to, Decoration.replace({ widget: new MathKatexWidget(html) }))
      }
    }
    return b.finish()
  }

  const mathKatexField = StateField.define<DecorationSet>({
    create: () => Decoration.none,
    update(deco, tr) {
      if (tr.docChanged || tr.selection || tr.effects.some((e) => e.is(setViewLangEffect))) {
        const lang = tr.state.field(viewLangField)
        const editingLine =
          lang === 'math' && cmView?.hasFocus ? tr.state.doc.lineAt(tr.state.selection.main.head).number : null
        return buildMathKatexDecos(tr.state, lang, editingLine)
      }
      return deco
    },
    provide: (f) => EditorView.decorations.from(f)
  })

  const tokenHighlightField = StateField.define<DecorationSet>({
    create: () => Decoration.none,
    update(deco, tr) {
      if (tr.docChanged || tr.effects.some((e) => e.is(setViewLangEffect))) {
        const lang = tr.state.field(viewLangField)
        return buildTokenDecos(tr.state, lang)
      }
      return deco
    },
    provide: (f) => EditorView.decorations.from(f)
  })

  interface ViewBadgeSpec {
    line: number
    kind: 'value' | 'error' | 'hole' | 'pass' | 'escape'
    text: string
    detail?: string
    title?: string
    err?: InspectorError
  }

  class InlineBadgeWidget extends WidgetType {
    spec: ViewBadgeSpec
    onErr?: (err: InspectorError) => void
    constructor(spec: ViewBadgeSpec, onErr?: (err: InspectorError) => void) {
      super()
      this.spec = spec
      this.onErr = onErr
    }
    override eq(other: InlineBadgeWidget): boolean {
      return (
        this.spec.kind === other.spec.kind &&
        this.spec.text === other.spec.text &&
        this.spec.detail === other.spec.detail &&
        this.spec.title === other.spec.title
      )
    }
    override toDOM(): HTMLElement {
      const el = document.createElement(this.spec.err ? 'button' : 'span')
      el.className = `svp-cm-badge svp-cm-${this.spec.kind}`
      el.textContent = this.spec.detail ? `${this.spec.text}  ${this.spec.detail}` : this.spec.text
      if (this.spec.title) el.title = this.spec.title
      if (this.spec.err && this.onErr) {
        el.setAttribute('type', 'button')
        const err = this.spec.err
        el.onclick = (ev) => {
          ev.stopPropagation()
          this.onErr!(err)
        }
      }
      return wrapEolSlot(el)
    }
    override ignoreEvent(e: Event): boolean {
      return (e.target as HTMLElement).closest('button') != null
    }
  }

  const setBadgesEffect = StateEffect.define<ViewBadgeSpec[]>()
  const badgesField = StateField.define<DecorationSet>({
    create: () => Decoration.none,
    update(deco, tr) {
      let next = tr.docChanged ? deco.map(tr.changes) : deco
      for (const e of tr.effects) {
        if (e.is(setBadgesEffect)) {
          const b = new RangeSetBuilder<Decoration>()
          const sorted = [...e.value].sort((a, c) => a.line - c.line)
          for (const sp of sorted) {
            if (sp.line < 1 || sp.line > tr.state.doc.lines) continue
            const ln = tr.state.doc.line(sp.line)
            if (sp.kind === 'hole') b.add(ln.from, ln.from, Decoration.line({ class: 'svp-cm-line-hole' }))
            else if (sp.kind === 'error') b.add(ln.from, ln.from, Decoration.line({ class: 'svp-cm-line-err' }))
            else if (sp.kind === 'pass') b.add(ln.from, ln.from, Decoration.line({ class: 'svp-cm-line-pass' }))
            else if (sp.kind === 'escape') b.add(ln.from, ln.from, Decoration.line({ class: 'svp-cm-line-escape' }))
            if (sp.text) {
              b.add(
                ln.to,
                ln.to,
                Decoration.widget({
                  widget: new InlineBadgeWidget(sp, (err) => onSelectError?.(err)),
                  side: 1
                })
              )
            }
          }
          next = b.finish()
        }
      }
      return next
    },
    provide: (f) => EditorView.decorations.from(f)
  })

  function handleViewEdit(editedText: string) {
    if (!engine) return
    const res = putViewToCanonical(source, editedText, viewId, engine, projection?.spans, synEngine)
    lastPut = res
    if (res.nextDispSource !== source) {
      lastSyncedDisp = res.nextDispSource
      onCanonicalPatch(res.nextDispSource)
    }
  }

  // Re-project whenever `engine`, `synEngine`, `viewId`, or external `source` changes
  $effect(() => {
    const eng = engine
    const sEng = synEngine
    const vid = viewId
    const src = source
    if (!eng) return
    const prevSpans = lastSyncedSpans
    const proj = projectDispWithLens(src, vid, eng, sEng)
    projection = proj

    // Only push projected text into CodeMirror when viewId changed, Disp changed externally,
    // or `syn_engine.wasm` finished loading and upgraded a broken item's recovery text!
    const currentText = cmView?.state.doc.toString() ?? ''
    const viewSwitched = Boolean(lastSyncedViewId && vid !== lastSyncedViewId && src === lastSyncedDisp)
    const needsSync =
      vid !== lastSyncedViewId ||
      src !== lastSyncedDisp ||
      (proj.synRecoveryCount > 0 && currentText !== proj.text)
    if (needsSync && cmView) {
      const prevLang = lastSyncedViewId
      const suppressMorph = skipNextMorphOnce
      skipNextMorphOnce = false
      const entryMorph = !lastSyncedViewId ? untrack(() => initialMorph) : null
      const beforeSnap = suppressMorph
        ? null
        : entryMorph
          ? entryMorph
          : viewSwitched && prevLang
            ? captureViewMorphSnapshot(cmView, prevLang, prevSpans)
            : null
      if (entryMorph) onMorphConsumed?.()
      if (cancelMorph) {
        cancelMorph()
        cancelMorph = null
      }
      lastSyncedDisp = src
      lastSyncedViewId = vid
      lastSyncedSpans = proj.spans
      lastPut = null
      suppressDocChange = true
      cmView.dispatch({
        changes: { from: 0, to: cmView.state.doc.length, insert: proj.text },
        effects: setViewLangEffect.of(vid)
      })
      suppressDocChange = false
      if (beforeSnap && editorHost) {
        cancelMorph = playViewMorph(cmView, editorHost, beforeSnap, vid, proj.spans)
      }
    } else if (cmView) {
      lastSyncedSpans = proj.spans
      cmView.dispatch({ effects: setViewLangEffect.of(vid) })
    }
  })

  // Keep inline evaluation & pending-hole badges synced in CodeMirror
  $effect(() => {
    const v = cmView
    const proj = projection
    const out = outcome
    const errs = errors
    const put = lastPut
    void activeErrorId
    if (!v || !proj) return

    const specs: ViewBadgeSpec[] = []
    const usedLine = new Set<number>()

    if (put) {
      for (const r of put.reports) {
        if (r.action.kind === 'PendingHole') {
          specs.push({
            line: r.viewStartLine,
            kind: 'hole',
            text: '✎ buffering',
            detail: r.parseError
          })
          usedLine.add(r.viewStartLine)
        }
      }
    }

    for (const sp of proj.spans) {
      if (sp.recoveredMissing && sp.recoveredMissing.length > 0 && !usedLine.has(sp.viewEndLine)) {
        const exp = sp.recoveredMissing.map((m) => `'${m.expected}'`).join(', ')
        specs.push({
          line: sp.viewEndLine,
          kind: 'hole',
          text: `⚠ missing ${exp}`,
          detail: 'recovered by syn_engine.wasm'
        })
        usedLine.add(sp.viewEndLine)
      }
    }

    const viewLineForCanon = (cLine: number): number | null => {
      const span = proj.spans.find((s) => cLine >= s.canonStartLine && cLine <= s.canonEndLine)
      if (span) return span.viewEndLine
      return proj.canonToView.get(cLine) ?? null
    }

    for (const err of errs) {
      if (!err.line) continue
      const vl = viewLineForCanon(err.line)
      if (vl != null && !usedLine.has(vl)) {
        const label = err.kind === 'test' && err.detail ? `⊘ ${err.detail}` : `⚠ ${err.title}`
        specs.push({ line: vl, kind: 'error', text: label, err })
        usedLine.add(vl)
      }
    }

    if (out) {
      for (const t of out.tests) {
        const cLine = t.endLine ?? t.line
        if (!cLine || !t.pass) continue
        const vl = viewLineForCanon(cLine)
        if (vl == null || usedLine.has(vl)) continue
        specs.push({ line: vl, kind: 'pass', text: '✓ pass' })
        usedLine.add(vl)
      }
      for (const d of out.defs) {
        const cLine = d.endLine ?? d.line
        if (!cLine || !d.pretty || isFunctionName(d.name)) continue
        const trimmed = d.pretty.trim()
        if (!trimmed || trimmed.length > 72) continue
        const vl = viewLineForCanon(cLine)
        if (vl == null || usedLine.has(vl)) continue
        specs.push({ line: vl, kind: 'value', text: `→ ${trimmed}` })
        usedLine.add(vl)
      }
    }

    // Decorate verbatim `@disp` escape islands (whole block tinted, single pill on opening line)
    const docLines: string[] = []
    for (let lnNo = 1; lnNo <= v.state.doc.lines; lnNo++) docLines.push(v.state.doc.line(lnNo).text)
    for (const [lnNo, kind] of classifyEscapeLines(docLines)) {
      if (usedLine.has(lnNo)) continue
      specs.push({
        line: lnNo,
        kind: 'escape',
        text: kind === 'begin' || kind === 'single' ? 'disp passthrough' : '',
        title: 'Disp-only construct — preserved verbatim across views'
      })
      usedLine.add(lnNo)
    }

    v.dispatch({ effects: setBadgesEffect.of(specs) })
  })

  onMount(() => {
    const startState = EditorState.create({
      doc: '',
      extensions: [
        lineNumbers(),
        EditorView.lineWrapping,
        dispEditorTheme,
        highlightActiveLine(),
        highlightActiveLineGutter(),
        history(),
        keymap.of([
          { key: 'Mod-Enter', run: () => {
            if (!onRunFile) return false
            onRunFile()
            return true
          } },
          ...defaultKeymap, ...historyKeymap, indentWithTab
        ]),
        viewLangField,
        tokenHighlightField,
        mathKatexField,
        badgesField,
        synWasmAutocompleteExtension(
          () => synEngine,
          () => viewId,
          () => scopeNamesForCompletion()
        ),
        ...eolSlotExtension,
        EditorView.updateListener.of((upd) => {
          if (upd.selectionSet && projection) {
            const head = upd.state.selection.main.head
            const vLine = upd.state.doc.lineAt(head).number
            const span = projection.spans.find((s) => vLine >= s.viewStartLine && vLine <= s.viewEndLine)
            const cLine = span?.canonStartLine ?? projection.viewToCanon.get(vLine) ?? 1
            onSelectLine?.(cLine)
          }
          if (upd.docChanged && !suppressDocChange) {
            handleViewEdit(upd.state.doc.toString())
          }
        })
      ]
    })
    cmView = new EditorView({ state: startState, parent: editorHost })
    onRegisterMorphSnap?.(() => (cmView ? captureViewMorphSnapshot(cmView, viewId, projection?.spans) : null))
    if (editorHost) {
      const host = editorHost
      const view = cmView
      onRegisterMorphTarget?.({
        view,
        host,
        getSpans: () => projection?.spans,
        skipNextMorph: () => {
          skipNextMorphOnce = true
        },
        cancelMorph: () => {
          if (cancelMorph) {
            cancelMorph()
            cancelMorph = null
          }
        }
      })
    }

    if (!engine) {
      void loadLensWasm(`${base}/lens_kernel.wasm`)
        .then((eng) => {
          engine = eng
        })
        .catch((e) => {
          loadError = e instanceof Error ? e.message : String(e)
        })
    }

    if (!synEngine) {
      void loadSynWasm(`${base}/syn_engine.wasm`)
        .then((sEng) => {
          synEngine = sEng
        })
        .catch(() => {
          // Optional progressive recovery engine; lens_kernel.wasm still operates if unavailable
        })
    }
  })

  onDestroy(() => {
    onRegisterMorphSnap?.(null)
    onRegisterMorphTarget?.(null)
    cancelMorph?.()
    cmView?.destroy()
  })
</script>

<div class="svp" role="region" aria-label="{meta.label} syntax view">
  {#if loadError}
    <div class="svp-notice warn">{loadError}</div>
  {:else if lastPut && lastPut.pendingHoleCount > 0}
    <div class="svp-notice">
      Buffering {lastPut.pendingHoleCount} mid-keystroke {lastPut.pendingHoleCount === 1 ? 'edit' : 'edits'} — untouched Disp lines stay verbatim
    </div>
  {:else if projection && projection.synRecoveryCount > 0}
    <div class="svp-notice">
      Recovered {projection.synRecoveryCount} incomplete {projection.synRecoveryCount === 1 ? 'item' : 'items'} while keeping canonical Disp intact
    </div>
  {/if}

  <div class="svp-cm-wrap" bind:this={editorHost}></div>
</div>

<style>
  .svp {
    position: absolute;
    inset: 0;
    display: flex;
    flex-direction: column;
    min-height: 0;
    background: var(--bg-code);
    color: var(--fg);
    z-index: 2;
  }
  .svp-notice {
    flex: none;
    padding: 0.22rem 0.7rem;
    font-size: 0.71rem;
    color: var(--warn);
    background: color-mix(in oklab, var(--warn) 10%, var(--bg-elev));
    border-bottom: 1px solid color-mix(in oklab, var(--warn) 32%, var(--border));
  }
  .svp-notice.warn {
    color: var(--err);
    background: color-mix(in oklab, var(--err) 10%, var(--bg-elev));
    border-bottom-color: color-mix(in oklab, var(--err) 32%, var(--border));
  }
  .svp-cm-wrap {
    position: relative;
    flex: 1;
    min-width: 0;
    min-height: 0;
    overflow: hidden;
    display: flex;
    flex-direction: column;
  }
  .svp-cm-wrap :global(.cm-editor) {
    height: 100%;
    background: var(--bg-code);
  }
  .svp-cm-wrap :global(.cm-scroller) {
    overflow: auto;
  }
  .svp-cm-wrap :global(.svp-tok-kw) {
    color: var(--hl-kw);
    font-weight: 500;
  }
  .svp-cm-wrap :global(.svp-tok-punct) {
    color: var(--hl-punct);
  }
  .svp-cm-wrap :global(.svp-tok-num) {
    color: var(--hl-number);
  }
  .svp-cm-wrap :global(.svp-tok-str) {
    color: var(--hl-string);
  }
  .svp-cm-wrap :global(.svp-tok-op) {
    color: var(--hl-op);
  }
  .svp-cm-wrap :global(.svp-tok-cmt) {
    color: var(--hl-comment);
    font-style: italic;
  }
  .svp-cm-wrap :global(.svp-tok-type) {
    color: var(--hl-type);
  }
  .svp-cm-wrap :global(.svp-tok-def) {
    color: var(--hl-fn);
    font-weight: 500;
  }
  .svp-cm-wrap :global(.svp-cm-line-pass) {
    background: var(--ed-pass-line);
  }
  .svp-cm-wrap :global(.svp-cm-line-fail),
  .svp-cm-wrap :global(.svp-cm-line-err) {
    background: var(--ed-fail-line);
  }
  .svp-cm-wrap :global(.svp-cm-line-hole) {
    background: color-mix(in oklab, var(--warn) 12%, transparent);
  }
  .svp-cm-wrap :global(.svp-cm-line-escape) {
    background: color-mix(in oklab, var(--hl-type) 4%, transparent);
    box-shadow: inset 2px 0 0 color-mix(in oklab, var(--hl-type) 55%, transparent);
  }
  .svp-cm-wrap :global(.svp-cm-badge) {
    position: absolute;
    left: 0.75rem;
    bottom: -0.2em;
    display: inline-block;
    max-width: max(0px, calc(var(--eol-avail, 44ch) - 1.1rem));
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
    font-family: var(--font-mono);
    font-size: 0.74rem;
    line-height: 1.35;
  }
  .svp-cm-wrap :global(.svp-cm-pass) {
    color: var(--ok);
    font-weight: 600;
  }
  .svp-cm-wrap :global(.svp-cm-fail) {
    color: var(--err);
    font-weight: 600;
  }
  .svp-cm-wrap :global(.svp-cm-value) {
    padding: 0.02rem 0.4rem;
    border-radius: 4px;
    background: var(--ed-out-bg);
    color: var(--ed-out-fg);
  }
  .svp-cm-wrap :global(.svp-cm-hole) {
    padding: 0.02rem 0.42rem;
    border-radius: 4px;
    background: color-mix(in oklab, var(--warn) 18%, transparent);
    color: var(--warn);
    font-size: 0.7rem;
  }
  .svp-cm-wrap :global(.svp-cm-escape) {
    padding: 0.02rem 0.42rem;
    border-radius: 999px;
    background: color-mix(in oklab, var(--hl-type) 13%, transparent);
    border: 1px solid color-mix(in oklab, var(--hl-type) 34%, transparent);
    color: var(--hl-type);
    font-size: 0.66rem;
    letter-spacing: 0.01em;
  }
  .svp-cm-wrap :global(.svp-cm-error) {
    padding: 0.02rem 0.42rem;
    border-radius: 4px;
    border: 1px solid color-mix(in oklab, var(--err) 40%, transparent);
    background: var(--ed-out-fail-bg);
    color: var(--ed-out-fail-fg);
    cursor: pointer;
  }
</style>
