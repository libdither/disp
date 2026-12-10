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
  import { eolSlotExtension, wrapEolSlot } from '$lib/editor/disp-language'
  import type { RunOutcome } from '$lib/disp/protocol'
  import type { InspectorError } from '$lib/playground/Inspector.svelte'

  interface Props {
    source: string
    viewId: SyntaxViewId
    filename: string
    activeLine: number
    outcome: RunOutcome | null
    errors: InspectorError[]
    activeErrorId: string | null
    hasNativePreset: boolean
    isFunctionName: (name: string) => boolean
    initialMorph?: ViewMorphSnapshot | null
    onMorphConsumed?: () => void
    onRegisterMorphSnap?: (fn: (() => ViewMorphSnapshot | null) | null) => void
    onRegisterMorphTarget?: (
      target: {
        view: EditorView
        host: HTMLElement
        getSpans: () => ProjectedItemSpan[] | undefined
        skipNextMorph: () => void
      } | null
    ) => void
    onCanonicalPatch: (nextDispSource: string) => void
    onSelectLine: (canonLine: number) => void
    onEditInDisp: (canonLine: number) => void
    onOpenNativeSyntax: (viewId: SyntaxViewId) => void
    onSelectError: (err: InspectorError) => void
  }

  let {
    source,
    viewId,
    filename,
    activeLine,
    outcome,
    errors,
    activeErrorId,
    hasNativePreset,
    isFunctionName,
    initialMorph = null,
    onMorphConsumed,
    onRegisterMorphSnap,
    onRegisterMorphTarget,
    onCanonicalPatch,
    onSelectLine,
    onEditInDisp,
    onOpenNativeSyntax,
    onSelectError
  }: Props = $props()

  let engine = $state.raw<LensWasmEngine | null>(null)
  let synEngine = $state.raw<SynWasmEngine | null>(null)
  let loadError = $state<string | null>(null)
  let projection = $state.raw<LensProjection | null>(null)
  let lastPut = $state.raw<ProjectionPutResult | null>(null)
  let showSplitDisp = $state(false)
  let legendOverride = $state<boolean | null>(null)
  let copied = $state(false)
  let copyTimer: ReturnType<typeof setTimeout> | undefined

  let editorHost: HTMLDivElement | undefined
  let cmView: EditorView | undefined
  let cancelMorph: (() => void) | null = null
  let skipNextMorphOnce = false
  let suppressDocChange = false
  let lastSyncedDisp = ''
  let lastSyncedViewId: SyntaxViewId | '' = ''
  let lastSyncedSpans: ProjectedItemSpan[] | undefined = undefined

  const meta = $derived(SYNTAX_VIEWS.find((v) => v.id === viewId) ?? SYNTAX_VIEWS[0])
  const showLegend = $derived(legendOverride ?? (viewId === 'compact' || viewId === 'dense'))
  const hasBiSyn = $derived(Boolean(synEngine && synEngine.hasBiSynDialect(viewId)))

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
                  widget: new InlineBadgeWidget(sp, (err) => onSelectError(err)),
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
        highlightActiveLine(),
        highlightActiveLineGutter(),
        history(),
        keymap.of([...defaultKeymap, ...historyKeymap, indentWithTab]),
        viewLangField,
        tokenHighlightField,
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
            onSelectLine(cLine)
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
        }
      })
    }

    void loadLensWasm(`${base}/lens_kernel.wasm`)
      .then((eng) => {
        engine = eng
      })
      .catch((e) => {
        loadError = e instanceof Error ? e.message : String(e)
      })

    void loadSynWasm(`${base}/syn_engine.wasm`)
      .then((sEng) => {
        synEngine = sEng
      })
      .catch(() => {
        // Optional progressive recovery engine; lens_kernel.wasm still operates if unavailable
      })
  })

  onDestroy(() => {
    clearTimeout(copyTimer)
    onRegisterMorphSnap?.(null)
    onRegisterMorphTarget?.(null)
    cancelMorph?.()
    cmView?.destroy()
  })

  async function copyProjected() {
    try {
      const text = cmView?.state.doc.toString() ?? projection?.text ?? ''
      await navigator.clipboard.writeText(text)
      copied = true
      clearTimeout(copyTimer)
      copyTimer = setTimeout(() => (copied = false), 1600)
    } catch {}
  }

  const styleSummary = $derived.by(() => {
    const st = lastPut?.style ?? projection?.style
    if (!st) return ''
    const parts = [
      st.indent === 0 ? 'tab' : `${st.indent}sp`,
      st.curried ? 'curried' : 'multi-arg',
      st.typedSigs ? 'typed' : 'untyped'
    ]
    if (st.useLet) parts.push('let')
    if (st.pipeStyle) parts.push('pipe')
    return parts.join(' · ')
  })
</script>

<div class="svp" role="region" aria-label="{meta.label} bidirectional syntax lens">
  <div class="svp-bar">
    <div class="svp-info">
      <span class="svp-badge" title={meta.summary}>
        {meta.label} · {meta.group === 'dialect' ? 'dialect' : 'skin'}
      </span>
      {#if engine && projection}
        <span
          class="svp-wasm"
          class:ok={projection.getPutOk}
          title="Executed natively via Flywheel-compiled WebAssembly ({engine.manifest.source}, {engine.manifest.bytes}B, sha {engine.manifest.wasmSha})"
        >
          WASM · {projection.getPutOk ? 'GetPut ✓' : 'GetPut !'}
        </span>
      {:else if loadError}
        <span class="svp-warn" title={loadError}>WASM load error</span>
      {:else}
        <span class="svp-sub">Loading WASM lens…</span>
      {/if}
      {#if hasBiSyn}
        <span
          class="svp-engine"
          title="Expressions, completions, and recovery powered natively by syn_engine.wasm BiSyn"
        >
          BiSyn WASM
        </span>
      {/if}
      {#if lastPut && lastPut.pendingHoleCount > 0}
        <span class="svp-warn">
          Editing · {lastPut.pendingHoleCount} {lastPut.pendingHoleCount === 1 ? 'item' : 'items'} buffered
        </span>
      {:else if projection && projection.synRecoveryCount > 0}
        <span
          class="svp-warn"
          title="Disp's Flywheel-compiled syn_engine.wasm recovered missing delimiters intra-expression while keeping canonical bytes intact"
        >
          syn_engine.wasm · recovered {projection.synRecoveryCount} {projection.synRecoveryCount === 1 ? 'item' : 'items'}
        </span>
      {:else if styleSummary}
        <span class="svp-style" title="StyleProfile inferred by Disp's WASM lens from {filename}">
          Style: {styleSummary}
        </span>
      {/if}
    </div>
    <div class="svp-actions">
      <button
        class="svp-btn"
        class:on={showLegend}
        onclick={() => (legendOverride = !showLegend)}
        title="Toggle quick syntax cheat sheet for {meta.label}"
      >
        Legend
      </button>
      <button
        class="svp-btn"
        class:on={showSplitDisp}
        onclick={() => (showSplitDisp = !showSplitDisp)}
        title="Show canonical Disp side-by-side while editing in {meta.label}"
      >
        {showSplitDisp ? 'Hide Disp' : 'Split Disp'}
      </button>
      <button class="svp-btn" onclick={copyProjected} title="Copy {meta.label} code">
        {copied ? 'Copied' : 'Copy'}
      </button>
      {#if hasNativePreset}
        <button
          class="svp-btn"
          onclick={() => onOpenNativeSyntax(viewId)}
          title="Open a new editable tab using Disp's carved #syntax frontend for {meta.label}"
        >
          New #syntax tab
        </button>
      {/if}
      <button
        class="svp-btn primary"
        onclick={() => onEditInDisp(activeLine)}
        title="Switch back to full Disp editor at line {activeLine}"
      >
        Disp view
      </button>
    </div>
  </div>

  {#if showLegend}
    <div class="svp-legend" aria-label="{meta.label} syntax legend">
      <span class="svp-legend-note">{meta.summary}:</span>
      {#each meta.cheatSheet as item (item.syntax)}
        <span class="svp-legend-chip"><code>{item.syntax}</code> <span>{item.meaning}</span></span>
      {/each}
    </div>
  {/if}

  <div class="svp-body" class:split={showSplitDisp}>
    <div class="svp-cm-wrap" bind:this={editorHost}></div>
    {#if showSplitDisp}
      <div class="svp-canon">
        <div class="svp-canon-hd">
          <span>Canonical Disp · <code>{filename}</code></span>
          {#if lastPut}
            <span class="svp-canon-stat">
              {lastPut.keptCount} kept · {lastPut.updatedCount} patched{#if lastPut.insertedCount > 0} · +{lastPut.insertedCount} new{/if}
            </span>
          {/if}
        </div>
        <pre class="svp-canon-code">{source}</pre>
      </div>
    {/if}
  </div>

  <div class="svp-foot">
    <span>
      {#if lastPut}
        Live retentive put ({lastPut.wasmMs.toFixed(2)}ms WASM): {lastPut.keptCount} kept verbatim · {lastPut.updatedCount} patched{#if lastPut.insertedCount > 0} · {lastPut.insertedCount} inserted{/if}{#if lastPut.escapeCount > 0} · {lastPut.escapeCount} @disp island{/if}
      {:else if projection}
        Edit directly in {meta.label} · untouched Disp lines stay verbatim ({projection.wasmMs.toFixed(2)}ms WASM)
      {:else}
        Initializing Flywheel WASM lens…
      {/if}
    </span>
    <a class="svp-link" href="{base}/playground/projection">Open Projection Workbench →</a>
  </div>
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
  .svp-bar {
    flex: none;
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem;
    padding: 0.3rem 0.6rem;
    background: var(--bg-elev);
    border-bottom: 1px solid var(--border);
    font-size: 0.72rem;
    flex-wrap: wrap;
  }
  .svp-info {
    display: flex;
    align-items: center;
    gap: 0.35rem;
    min-width: 0;
    flex-wrap: wrap;
  }
  .svp-badge {
    font-family: var(--font-mono);
    font-size: 0.7rem;
    font-weight: 600;
    padding: 0.1rem 0.42rem;
    border-radius: 999px;
    background: color-mix(in oklab, var(--accent) 16%, transparent);
    color: var(--accent);
    border: 1px solid color-mix(in oklab, var(--accent) 34%, transparent);
    white-space: nowrap;
  }
  .svp-wasm {
    font-family: var(--font-mono);
    font-size: 0.68rem;
    padding: 0.08rem 0.4rem;
    border-radius: 999px;
    background: var(--bg-panel);
    color: var(--fg-muted);
    border: 1px solid var(--border);
    white-space: nowrap;
  }
  .svp-wasm.ok {
    background: color-mix(in oklab, var(--ok) 14%, transparent);
    color: var(--ok);
    border-color: color-mix(in oklab, var(--ok) 35%, transparent);
  }
  .svp-engine {
    font-family: var(--font-mono);
    font-size: 0.67rem;
    padding: 0.08rem 0.38rem;
    border-radius: 999px;
    background: color-mix(in oklab, var(--hl-type) 13%, transparent);
    color: var(--hl-type);
    border: 1px solid color-mix(in oklab, var(--hl-type) 32%, transparent);
    white-space: nowrap;
  }
  .svp-legend {
    flex: none;
    display: flex;
    align-items: center;
    gap: 0.35rem 0.55rem;
    flex-wrap: wrap;
    padding: 0.24rem 0.65rem;
    background: color-mix(in oklab, var(--bg-panel) 72%, var(--bg-code));
    border-bottom: 1px solid var(--border);
    font-size: 0.69rem;
    color: var(--fg-muted);
  }
  .svp-legend-note {
    color: var(--fg-faint);
  }
  .svp-legend-chip {
    display: inline-flex;
    align-items: center;
    gap: 0.24rem;
    padding: 0.04rem 0.34rem;
    border-radius: 4px;
    background: var(--bg-elev);
    border: 1px solid var(--border);
    white-space: nowrap;
  }
  .svp-legend-chip code {
    font-family: var(--font-mono);
    color: var(--fg);
    font-size: 0.69rem;
  }
  .svp-style {
    font-family: var(--font-mono);
    font-size: 0.69rem;
    color: var(--fg-faint);
    white-space: nowrap;
  }
  .svp-sub {
    color: var(--fg-muted);
  }
  .svp-warn {
    font-size: 0.68rem;
    padding: 0.08rem 0.4rem;
    border-radius: 999px;
    background: color-mix(in oklab, var(--warn) 18%, transparent);
    color: var(--warn);
    border: 1px solid color-mix(in oklab, var(--warn) 40%, transparent);
    white-space: nowrap;
  }
  .svp-actions {
    display: flex;
    align-items: center;
    gap: 0.32rem;
    flex: none;
  }
  .svp-btn {
    background: var(--bg-panel);
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 0.15rem 0.5rem;
    font-size: 0.72rem;
    color: var(--fg-muted);
    cursor: pointer;
    white-space: nowrap;
  }
  .svp-btn:hover {
    color: var(--fg);
    border-color: var(--border-strong);
    background: var(--bg-panel-hover);
  }
  .svp-btn.on {
    color: var(--accent);
    border-color: color-mix(in oklab, var(--accent) 45%, transparent);
    background: color-mix(in oklab, var(--accent) 12%, transparent);
  }
  .svp-btn.primary {
    background: var(--accent);
    border-color: var(--accent);
    color: var(--bg);
    font-weight: 600;
  }
  .svp-body {
    flex: 1;
    min-height: 0;
    display: flex;
  }
  .svp-cm-wrap {
    flex: 1;
    min-width: 0;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  .svp-cm-wrap :global(.cm-editor) {
    height: 100%;
    background: var(--bg-code);
    color: var(--fg);
    font-family: var(--font-mono);
    font-size: 0.87rem;
    line-height: 1.55;
  }
  .svp-cm-wrap :global(.cm-scroller) {
    overflow: auto;
    font-family: var(--font-mono);
    padding: 0.45rem 0;
  }
  .svp-cm-wrap :global(.cm-gutters) {
    background: var(--bg-code);
    border-right: none;
    color: var(--ed-gutter);
    padding-left: 0.35rem;
  }
  .svp-cm-wrap :global(.cm-activeLine) {
    background: var(--ed-line);
  }
  .svp-cm-wrap :global(.cm-activeLineGutter) {
    background: var(--ed-line-gutter);
    color: var(--accent);
  }
  .svp-cm-wrap :global(.cm-cursor) {
    border-left-color: var(--accent);
  }
  .svp-cm-wrap :global(.cm-focused) {
    outline: none;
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
  .svp-canon {
    flex: 0 0 42%;
    min-width: 0;
    display: flex;
    flex-direction: column;
    border-left: 1px solid var(--border);
    background: var(--bg-elev);
  }
  .svp-canon-hd {
    flex: none;
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem;
    padding: 0.28rem 0.6rem;
    border-bottom: 1px solid var(--border);
    font-size: 0.71rem;
    color: var(--fg-muted);
  }
  .svp-canon-hd code {
    font-family: var(--font-mono);
    color: var(--fg);
  }
  .svp-canon-stat {
    font-family: var(--font-mono);
    color: var(--accent);
    font-size: 0.68rem;
  }
  .svp-canon-code {
    flex: 1;
    margin: 0;
    padding: 0.55rem 0.7rem;
    overflow: auto;
    font-family: var(--font-mono);
    font-size: 0.8rem;
    line-height: 1.5;
    color: var(--fg);
    white-space: pre;
  }
  .svp-foot {
    flex: none;
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.6rem;
    padding: 0.25rem 0.65rem;
    background: var(--bg-elev);
    border-top: 1px solid var(--border);
    font-size: 0.7rem;
    color: var(--fg-faint);
  }
  .svp-link {
    color: var(--accent);
    text-decoration: none;
    font-weight: 500;
    white-space: nowrap;
  }
  .svp-link:hover {
    text-decoration: underline;
  }
</style>
