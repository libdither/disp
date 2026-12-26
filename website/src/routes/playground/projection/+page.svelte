<script lang="ts">
  // Interactive Bidirectional Syntax Projection Workbench (`/playground/projection`).
  //
  // Edit EITHER canonical Disp on the left OR Rust / Haskell / Python / Scheme / Elixir
  // on the right. Every edit runs Disp's Flywheel-compiled `lens_kernel.wasm` (built from
  // `lib/syntax/lens.disp` with kernel-certified lens laws) to infer `StyleProfile`, compute
  // minimal retentive patches, preserve untouched lines byte-for-byte, buffer mid-keystroke
  // holes, and re-run Disp's real WebAssembly evaluator live.
  import { onDestroy, onMount } from 'svelte'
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
  import { disp } from '$lib/disp/client.svelte'
  import type { RunOutcome } from '$lib/disp/protocol'
  import DispEditor, { type EditorApi } from '$lib/components/DispEditor.svelte'
  import { eolSlotExtension, wrapEolSlot } from '$lib/editor/disp-language'
  import { editorDiagExtensions, setEditorDiags, type EditorDiag } from '$lib/playground/editor-ext'
  import {
    DISP_DIALECT_VIEWS,
    FAMILIAR_SKIN_VIEWS,
    SYNTAX_VIEWS,
    classifyEscapeLines,
    projectDispToView,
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
    SYNTAX_VIEW_ORDER,
    buildLinkedProvenanceDecos,
    captureViewMorphSnapshot,
    createContinuousMorphOverlay,
    measureProjectedViewOffscreen,
    playViewMorph,
    tokenTextAtPos,
    type ContinuousMorphOverlay,
    type LinkedProvenance,
    type ViewMorphSnapshot
  } from '$lib/editor/view-morph'
  import { synWasmAutocompleteExtension } from '$lib/editor/syn-wasm-cm'
  import SyntaxWheelChip from '$lib/playground/SyntaxWheelChip.svelte'

  interface Showcase {
    id: string
    label: string
    blurb: string
    defaultView: SyntaxViewId
    source: string
  }

  const SHOWCASES: Showcase[] = [
    {
      id: 'starter',
      label: 'Starter (Raw)',
      blurb: 'Edit a function or test on either side — comments and untouched lines stay verbatim.',
      defaultView: 'rust',
      source: `// Header comment — preserved byte-for-byte on untouched edits
open use raw "../prelude.disp"

not := {b} => if (b) { false } else { true }
swap := {f, a, b} => f(b, a)
nums := [1, 2, 3]

test not(true) = false
test not(false) = true
test swap({x, y} => x, 1, 2) = 2
`
    },
    {
      id: 'typed',
      label: 'Typed & Curried',
      blurb: 'Try editing in untyped Elixir/Python — Disp keeps the existing `: Type` signatures!',
      defaultView: 'haskell',
      source: `// Typed & curried file — StyleProfile infers curried + typed conventions
open use raw "../prelude.disp"

apply_twice : (Nat -> Nat) -> Nat -> Nat := {f} => {x} => f(f(x))
const_fn : Nat -> Nat -> Nat := {a} => {b} => a

test apply_twice(succ, 3) = 5
test const_fn(7, 9) = 7
`
    },
    {
      id: 'escape',
      label: '@disp Escape Islands',
      blurb: 'Constructs outside a target syntax (like raw { ... }) project as lossless @disp islands.',
      defaultView: 'python',
      source: `// Mix regular functions with verbatim @disp escape islands
open use raw "../prelude.disp"

raw {
  internal_pair := {a, b} => t(a, b)
}

double_apply := {f, x} => f(f(x))
test double_apply(succ, 0) = 2
`
    },
    {
      id: 'letstyle',
      label: 'Local let Style',
      blurb: 'Add a brand-new function in the view — WASM infers local let style from the file.',
      defaultView: 'elixir',
      source: `// File using local \`let\` definitions — newly inserted items inherit \`let\`
open use raw "../prelude.disp"

let flip := {b} => if (b) { false } else { true }
let twice := {f, x} => f(f(x))

test flip(true) = false
test twice(flip, true) = true
`
    },
    {
      id: 'recovery',
      label: 'Error Recovery',
      blurb: 'Missing `)` on line 5 is recovered intra-expression by syn_engine.wasm — Haskell still projects swap cleanly and keeps Disp bytes intact!',
      defaultView: 'haskell',
      source: `// Header comment — preserved byte-for-byte on untouched edits
open use raw "../prelude.disp"

not := {b} => if (b) { false } else { true }
swap := {f, a, b} => f(a, b
nums := [1, 2, 3]

test not(true) = false
test not(false) = true
test swap({x, y} => x, 1, 2) = 2
`
    },
    {
      id: 'compact-dense',
      label: 'Compact & Dense BiSyn',
      blurb: 'Switch between Compact (\\x -> ..., if c ? a : b) and LLM-Dense prefix (? c a b, @ f x, ! lhs rhs) — both powered by syn_engine.wasm BiSyn!',
      defaultView: 'compact',
      source: `// Reversible BiSyn compression views (Compact & LLM-Dense)
open use raw "../prelude.disp"

inc := {x} => x + 1
apply_twice : (Nat -> Nat) -> Nat -> Nat := {f, x} => f(f(x))
not := {b} => if (b) { false } else { true }
swap := {f, a, b} => f(b, a)

test inc(2) = 3
test not(true) = false
test apply_twice(succ, 3) = 5
`
    }
  ]

  const DIALECT_OPTIONS = DISP_DIALECT_VIEWS.filter((v) => v.id !== 'disp')
  const SKIN_OPTIONS = FAMILIAR_SKIN_VIEWS
  const PROJECTION_VIEW_ORDER: readonly SyntaxViewId[] = SYNTAX_VIEW_ORDER.filter((v) => v !== 'disp')

  let engine = $state.raw<LensWasmEngine | null>(null)
  let synEngine = $state.raw<SynWasmEngine | null>(null)
  let wasmErr = $state<string | null>(null)
  let showcaseId = $state(SHOWCASES[0].id)
  let viewId = $state<SyntaxViewId>(SHOWCASES[0].defaultView)
  let legendOverride = $state<boolean | null>(null)
  let dispSource = $state(SHOWCASES[0].source)
  let projection = $state.raw<LensProjection | null>(null)
  let lastPut = $state.raw<ProjectionPutResult | null>(null)
  let outcome = $state.raw<RunOutcome | null>(null)
  let linked = $state.raw<LinkedProvenance | null>(null)
  let lawCheck = $state<{
    getPut: boolean
    putGet: boolean
    putPut: boolean
    exactBytes: boolean
    elapsedMs: number
  } | null>(null)

  // svelte-ignore non_reactive_update
  let dispApi: EditorApi | undefined
  let viewHost: HTMLDivElement | undefined
  let viewCm: EditorView | undefined
  let cancelMorph: (() => void) | null = null
  let skipNextMorphOnce = false
  let scrubOverlay: ContinuousMorphOverlay | null = null
  let scrubSnaps: ViewMorphSnapshot[] = []
  let suppressViewEvent = false
  let lastSyncedDisp = ''
  let lastSyncedView: SyntaxViewId | '' = ''
  let lastSyncedSpans: ProjectedItemSpan[] | undefined = undefined
  let runTimer: ReturnType<typeof setTimeout> | undefined

  const activeShowcase = $derived(SHOWCASES.find((s) => s.id === showcaseId) ?? SHOWCASES[0])
  const viewMeta = $derived(SYNTAX_VIEWS.find((v) => v.id === viewId) ?? SYNTAX_VIEWS[1])
  const showLegend = $derived(legendOverride ?? (viewId === 'compact' || viewId === 'dense'))
  const passCount = $derived(outcome?.tests.filter((t) => t.pass).length ?? 0)
  const failCount = $derived(outcome?.tests.filter((t) => !t.pass).length ?? 0)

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

  const setLangEff = StateEffect.define<SyntaxViewId>()
  const langField = StateField.define<SyntaxViewId>({
    create: () => 'rust',
    update(v, tr) {
      for (const e of tr.effects) if (e.is(setLangEff)) v = e.value
      return v
    }
  })
  const tokenField = StateField.define<DecorationSet>({
    create: () => Decoration.none,
    update(deco, tr) {
      if (tr.docChanged || tr.effects.some((e) => e.is(setLangEff))) {
        const lang = tr.state.field(langField)
        const b = new RangeSetBuilder<Decoration>()
        const allLines: string[] = []
        for (let ln = 1; ln <= tr.state.doc.lines; ln++) allLines.push(tr.state.doc.line(ln).text)
        const escMap = classifyEscapeLines(allLines)
        for (let ln = 1; ln <= tr.state.doc.lines; ln++) {
          const line = tr.state.doc.line(ln)
          const escKind = escMap.get(ln)
          const toks = escKind ? tokenizeEscapeLine(line.text, escKind) : tokenizeViewLine(line.text, lang)
          let off = line.from
          for (const tok of toks) {
            const end = off + tok.text.length
            if (tok.role !== 'var' && tok.text.trim()) {
              b.add(off, end, Decoration.mark({ class: `wb-tok-${tok.role}` }))
            }
            off = end
          }
        }
        return b.finish()
      }
      return deco
    },
    provide: (f) => EditorView.decorations.from(f)
  })

  interface WbInlineBadge {
    line: number
    kind: 'hint' | 'escape'
    text: string
    detail?: string
    title?: string
  }

  class WbHintWidget extends WidgetType {
    badge: WbInlineBadge
    constructor(badge: WbInlineBadge) {
      super()
      this.badge = badge
    }
    override eq(other: WbHintWidget): boolean {
      return (
        this.badge.kind === other.badge.kind &&
        this.badge.text === other.badge.text &&
        this.badge.detail === other.badge.detail &&
        this.badge.title === other.badge.title
      )
    }
    override toDOM(): HTMLElement {
      const el = document.createElement('span')
      el.className = this.badge.kind === 'escape' ? 'wb-cm-escape' : 'wb-cm-hint'
      el.textContent = this.badge.detail ? `${this.badge.text} · ${this.badge.detail}` : this.badge.text
      if (this.badge.title) el.title = this.badge.title
      return wrapEolSlot(el)
    }
  }

  const setHintsEff = StateEffect.define<WbInlineBadge[]>()
  const hintsField = StateField.define<DecorationSet>({
    create: () => Decoration.none,
    update(deco, tr) {
      let next = tr.docChanged ? deco.map(tr.changes) : deco
      for (const e of tr.effects) {
        if (e.is(setHintsEff)) {
          const b = new RangeSetBuilder<Decoration>()
          const sorted = [...e.value].sort((a, c) => a.line - c.line)
          for (const sp of sorted) {
            if (sp.line < 1 || sp.line > tr.state.doc.lines) continue
            const ln = tr.state.doc.line(sp.line)
            b.add(
              ln.from,
              ln.from,
              Decoration.line({ class: sp.kind === 'escape' ? 'wb-cm-line-escape' : 'wb-cm-line-hint' })
            )
            if (sp.text) {
              b.add(ln.to, ln.to, Decoration.widget({ widget: new WbHintWidget(sp), side: 1 }))
            }
          }
          next = b.finish()
        }
      }
      return next
    },
    provide: (f) => EditorView.decorations.from(f)
  })

  // Cross-pane linked provenance decorations (highlights matching item + semantic token in both panes)
  const setLinkedEff = StateEffect.define<DecorationSet>()
  const linkedField = StateField.define<DecorationSet>({
    create: () => Decoration.none,
    update(deco, tr) {
      let next = tr.docChanged ? deco.map(tr.changes) : deco
      for (const e of tr.effects) {
        if (e.is(setLinkedEff)) next = e.value
      }
      return next
    },
    provide: (f) => EditorView.decorations.from(f)
  })

  function updateLinkedFromEditor(ed: EditorView, pos: number, side: 'canon' | 'view') {
    if (!projection || pos < 0 || pos > ed.state.doc.length) {
      if (linked !== null) linked = null
      return
    }
    const lnNo = ed.state.doc.lineAt(pos).number
    const sp = projection.spans.find((s) =>
      side === 'canon'
        ? lnNo >= s.canonStartLine && lnNo <= s.canonEndLine
        : lnNo >= s.viewStartLine && lnNo <= s.viewEndLine
    )
    if (!sp) {
      if (linked !== null) linked = null
      return
    }
    const tok = tokenTextAtPos(ed.state.doc, pos, side === 'canon' ? 'disp' : viewId)
    if (linked && linked.canonId === sp.canonId && linked.tokenText === tok) return
    linked = { canonId: sp.canonId, tokenText: tok }
  }

  function makeLinkedDomHandlers(side: 'canon' | 'view') {
    return EditorView.domEventHandlers({
      mousemove(ev, view) {
        const pos = view.posAtCoords({ x: ev.clientX, y: ev.clientY })
        if (pos != null) updateLinkedFromEditor(view, pos, side)
      },
      mouseleave() {
        linked = null
      }
    })
  }

  const dispExtensions = [
    ...editorDiagExtensions(),
    linkedField,
    makeLinkedDomHandlers('canon'),
    EditorView.updateListener.of((upd) => {
      if (upd.selectionSet) updateLinkedFromEditor(upd.view, upd.state.selection.main.head, 'canon')
    })
  ]

  function diagsFromOutcome(out: RunOutcome): EditorDiag[] {
    const diags: EditorDiag[] = []
    if (out.typeErrors && out.typeErrors.length > 0) {
      for (let i = 0; i < out.typeErrors.length; i++) {
        const te = out.typeErrors[i]
        if (!te.line) continue
        diags.push({
          id: `type-${te.name}-${i}`,
          kind: 'type',
          title: `Type check rejected \`${te.name}\``,
          detail: te.reason ?? 'Value does not satisfy its declared type.',
          line: te.line,
          col: te.col,
          endCol: te.endCol
        })
      }
    } else if (out.error && out.errorLine) {
      diags.push({
        id: 'runtime-error',
        kind: 'runtime',
        title: out.error,
        line: out.errorLine,
        col: out.errorCol,
        endCol: out.errorEndCol
      })
    }
    for (let i = 0; i < out.tests.length; i++) {
      const t = out.tests[i]
      if (t.pass) continue
      const line = t.line ?? t.endLine
      if (!line) continue
      diags.push({
        id: `test-${i}-${line}`,
        kind: 'test',
        title: 'Test failed',
        detail: `got ${t.lhs ?? '?'} · want ${t.rhs ?? '?'}`,
        line
      })
    }
    return diags
  }

  function scheduleEval(src: string) {
    clearTimeout(runTimer)
    runTimer = setTimeout(() => {
      if (disp.status !== 'ready') return
      void disp.run(src, { wantDefPretty: true, path: '/lib/tests/projection_wb.disp' }).then((out) => {
        outcome = out
        const v = dispApi?.view()
        if (v) v.dispatch({ effects: setEditorDiags.of(diagsFromOutcome(out)) })
      })
    }, 120)
  }

  function applyDispEdit(nextDisp: string) {
    dispSource = nextDisp
    scheduleEval(nextDisp)
  }

  function applyViewEdit(editedView: string) {
    if (!engine) return
    const res = putViewToCanonical(dispSource, editedView, viewId, engine, projection?.spans, synEngine)
    lastPut = res
    if (res.nextDispSource !== dispSource) {
      lastSyncedDisp = res.nextDispSource
      dispSource = res.nextDispSource
      const v = dispApi?.view()
      if (v && v.state.doc.toString() !== res.nextDispSource) {
        v.dispatch({ changes: { from: 0, to: v.state.doc.length, insert: res.nextDispSource } })
      }
      scheduleEval(res.nextDispSource)
    }
  }

  function startWbScrub(): boolean {
    if (!viewCm || !viewHost) return false
    scrubOverlay?.destroy()
    scrubOverlay = null
    cancelMorph?.()
    cancelMorph = null
    const cm = viewCm
    const src = dispSource
    scrubSnaps = PROJECTION_VIEW_ORDER.map((id) => {
      if (id === viewId) {
        return captureViewMorphSnapshot(cm, id, projection?.spans)
      }
      if (engine) {
        const proj = projectDispWithLens(src, id, engine, synEngine)
        return measureProjectedViewOffscreen(cm, id, proj.text, proj.spans)
      }
      const proj = projectDispToView(src, id)
      return measureProjectedViewOffscreen(cm, id, proj.text)
    })
    scrubOverlay = createContinuousMorphOverlay(cm, viewHost)
    return true
  }

  function stepWbScrub(g: number) {
    if (!scrubOverlay || scrubSnaps.length === 0) return
    const last = scrubSnaps.length - 1
    const gc = Math.max(0, Math.min(last, g))
    const ai = Math.floor(gc)
    const bi = Math.min(last, ai + 1)
    const t = gc - ai
    const over = g < 0 ? g : g > last ? g - last : 0
    scrubOverlay.renderPair(scrubSnaps[ai], scrubSnaps[bi], t, over)
  }

  function endWbScrub(targetId: SyntaxViewId) {
    scrubOverlay?.destroy()
    scrubOverlay = null
    scrubSnaps = []
    if (targetId !== viewId) {
      skipNextMorphOnce = true
      viewId = targetId
    }
  }

  function selectShowcase(sc: Showcase) {
    showcaseId = sc.id
    viewId = sc.defaultView
    dispSource = sc.source
    lastPut = null
    lawCheck = null
    dispApi?.setDoc(sc.source)
    const v = dispApi?.view()
    if (v) v.dispatch({ effects: setEditorDiags.of([]) })
    scheduleEval(sc.source)
  }

  function runLawChecks() {
    if (!engine) return
    const t0 = performance.now()
    const p1 = projectDispWithLens(dispSource, viewId, engine, synEngine)
    const put1 = putViewToCanonical(dispSource, p1.text, viewId, engine, p1.spans, synEngine)
    const exactBytes = put1.nextDispSource === dispSource
    const p2 = projectDispWithLens(put1.nextDispSource, viewId, engine, synEngine)
    const putGet = p2.text === p1.text
    const put2 = putViewToCanonical(put1.nextDispSource, p2.text, viewId, engine, p2.spans, synEngine)
    const putPut = put2.nextDispSource === put1.nextDispSource
    lawCheck = {
      getPut: p1.getPutOk && exactBytes,
      putGet,
      putPut,
      exactBytes,
      elapsedMs: performance.now() - t0
    }
  }

  // Re-project Disp -> View whenever Disp changes externally, viewId switches, or synEngine loads
  $effect(() => {
    const eng = engine
    const sEng = synEngine
    const vid = viewId
    const src = dispSource
    if (!eng) return
    const prevSpans = lastSyncedSpans
    const proj = projectDispWithLens(src, vid, eng, sEng)
    projection = proj
    const curText = viewCm?.state.doc.toString() ?? ''
    const viewSwitched = Boolean(lastSyncedView && vid !== lastSyncedView && src === lastSyncedDisp)
    const needsSync =
      vid !== lastSyncedView ||
      src !== lastSyncedDisp ||
      (proj.synRecoveryCount > 0 && curText !== proj.text)
    if (needsSync && viewCm) {
      const prevLang = lastSyncedView
      const suppressMorph = skipNextMorphOnce
      skipNextMorphOnce = false
      const beforeSnap =
        !suppressMorph && viewSwitched && prevLang
          ? captureViewMorphSnapshot(viewCm, prevLang, prevSpans)
          : null
      if (cancelMorph) {
        cancelMorph()
        cancelMorph = null
      }
      lastSyncedDisp = src
      lastSyncedView = vid
      lastSyncedSpans = proj.spans
      lastPut = null
      suppressViewEvent = true
      viewCm.dispatch({
        changes: { from: 0, to: viewCm.state.doc.length, insert: proj.text },
        effects: setLangEff.of(vid)
      })
      suppressViewEvent = false
      if (beforeSnap && viewHost) {
        cancelMorph = playViewMorph(viewCm, viewHost, beforeSnap, vid, proj.spans)
      }
    } else if (viewCm) {
      lastSyncedSpans = proj.spans
      viewCm.dispatch({ effects: setLangEff.of(vid) })
    }
    // Keep live law verification badges current for the active source & target view
    const t0 = performance.now()
    const put1 = putViewToCanonical(src, proj.text, vid, eng, proj.spans, sEng)
    const exactBytes = put1.nextDispSource === src
    const p2 = projectDispWithLens(put1.nextDispSource, vid, eng, sEng)
    const putGet = p2.text === proj.text
    const put2 = putViewToCanonical(put1.nextDispSource, p2.text, vid, eng, p2.spans, sEng)
    const putPut = put2.nextDispSource === put1.nextDispSource
    lawCheck = {
      getPut: proj.getPutOk && exactBytes,
      putGet,
      putPut,
      exactBytes,
      elapsedMs: performance.now() - t0
    }
  })

  // Render inline CodeMirror hints for `syn_engine.wasm` delimiter recoveries, pending holes, & @disp islands
  $effect(() => {
    const cm = viewCm
    const proj = projection
    const put = lastPut
    if (!cm || !proj) return
    const badges: WbInlineBadge[] = []
    const used = new Set<number>()
    if (put) {
      for (const r of put.reports) {
        if (r.action.kind === 'PendingHole' && !used.has(r.viewStartLine)) {
          badges.push({
            line: r.viewStartLine,
            kind: 'hint',
            text: '✎ buffering',
            detail: r.parseError
          })
          used.add(r.viewStartLine)
        }
      }
    }
    for (const sp of proj.spans) {
      if (sp.recoveredMissing && sp.recoveredMissing.length > 0 && !used.has(sp.viewEndLine)) {
        const exp = sp.recoveredMissing.map((m) => `'${m.expected}'`).join(', ')
        badges.push({
          line: sp.viewEndLine,
          kind: 'hint',
          text: `⚠ missing ${exp}`,
          detail: 'recovered by syn_engine.wasm'
        })
        used.add(sp.viewEndLine)
      }
    }
    const docLines: string[] = []
    for (let lnNo = 1; lnNo <= cm.state.doc.lines; lnNo++) docLines.push(cm.state.doc.line(lnNo).text)
    for (const [lnNo, kind] of classifyEscapeLines(docLines)) {
      if (used.has(lnNo)) continue
      badges.push({
        line: lnNo,
        kind: 'escape',
        text: kind === 'begin' || kind === 'single' ? 'disp passthrough' : '',
        title: 'Disp-only construct — preserved verbatim across views'
      })
      used.add(lnNo)
    }
    cm.dispatch({ effects: setHintsEff.of(badges) })
  })

  // Keep cross-pane linked item + token highlights synced across Canonical Disp and Target View
  $effect(() => {
    const proj = projection
    const lk = linked
    const vid = viewId
    const dispView = dispApi?.view()
    if (dispView) {
      const decos = buildLinkedProvenanceDecos(dispView.state.doc, 'disp', proj?.spans, lk, 'canon')
      dispView.dispatch({ effects: setLinkedEff.of(decos) })
    }
    if (viewCm) {
      const decos = buildLinkedProvenanceDecos(viewCm.state.doc, vid, proj?.spans, lk, 'view')
      viewCm.dispatch({ effects: setLinkedEff.of(decos) })
    }
  })

  onMount(() => {
    viewCm = new EditorView({
      state: EditorState.create({
        doc: '',
        extensions: [
          lineNumbers(),
          EditorView.lineWrapping,
          highlightActiveLine(),
          highlightActiveLineGutter(),
          history(),
          keymap.of([...defaultKeymap, ...historyKeymap, indentWithTab]),
          langField,
          tokenField,
          hintsField,
          linkedField,
          makeLinkedDomHandlers('view'),
          synWasmAutocompleteExtension(
            () => synEngine,
            () => viewId,
            () => scopeNamesForCompletion()
          ),
          ...eolSlotExtension,
          EditorView.updateListener.of((upd) => {
            if (upd.selectionSet) updateLinkedFromEditor(upd.view, upd.state.selection.main.head, 'view')
            if (upd.docChanged && !suppressViewEvent) {
              applyViewEdit(upd.state.doc.toString())
            }
          })
        ]
      }),
      parent: viewHost
    })

    void loadLensWasm(`${base}/lens_kernel.wasm`)
      .then((eng) => {
        engine = eng
        runLawChecks()
      })
      .catch((e) => {
        wasmErr = e instanceof Error ? e.message : String(e)
      })

    void loadSynWasm(`${base}/syn_engine.wasm`)
      .then((sEng) => {
        synEngine = sEng
      })
      .catch(() => {
        // Optional progressive CST recovery engine
      })

    void disp.init().then(() => {
      scheduleEval(dispSource)
    })
  })

  onDestroy(() => {
    clearTimeout(runTimer)
    scrubOverlay?.destroy()
    scrubOverlay = null
    cancelMorph?.()
    viewCm?.destroy()
  })

  const currentStyle = $derived(lastPut?.style ?? projection?.style ?? null)
</script>

<svelte:head>
  <title>Bidirectional Projection Workbench · disp</title>
</svelte:head>

<div class="wb">
  <header class="wb-top">
    <div class="wb-title">
      <a class="wb-back" href="{base}/playground/">← Playground</a>
      <h1>Bidirectional Syntax Lenses</h1>
      {#if engine}
        <span
          class="wb-pill ok"
          title="Compiled from {engine.manifest.source} ({engine.manifest.sourceSha}) via Disp Flywheel -> WebAssembly 1.0 ({engine.manifest.bytes} bytes, {Object.keys(engine.manifest.exports).length} FO_IR exports)"
        >
          lens_kernel.wasm · {(engine.manifest.bytes / 1024).toFixed(1)} KB<span class="wb-pill-extra"> · {Object.keys(engine.manifest.exports).length} exports</span>
        </span>
      {:else if wasmErr}
        <span class="wb-pill err">{wasmErr}</span>
      {:else}
        <span class="wb-pill">Loading WASM…</span>
      {/if}
      {#if synEngine}
        <span
          class="wb-pill ok"
          title="Compiled from {synEngine.manifest.source} ({synEngine.manifest.sourceSha}) via Disp Flywheel -> WebAssembly 1.0 ({synEngine.manifest.bytes} bytes, {synEngine.extensions.length} progressive SynExts, {synEngine.bisynDialects().length} BiSyn dialects, {Object.keys(synEngine.manifest.exports).length} exports)"
        >
          syn_engine.wasm · {(synEngine.manifest.bytes / 1024).toFixed(1)} KB<span class="wb-pill-extra"> · {synEngine.bisynDialects().length} BiSyn</span>
        </span>
      {/if}
    </div>
    <div class="wb-controls">
      <div class="wb-group" role="group" aria-label="Showcases">
        {#each SHOWCASES as sc (sc.id)}
          <button class="wb-chip" class:on={sc.id === showcaseId} onclick={() => selectShowcase(sc)}>
            {sc.label}
          </button>
        {/each}
      </div>
      <div class="wb-view-groups" role="tablist" aria-label="Target representation">
        <div class="wb-group">
          <span class="wb-group-lbl" title="Same Disp semantics in compact or token-dense form">Dialects</span>
          {#each DIALECT_OPTIONS as v (v.id)}
            <button
              role="tab"
              class="wb-chip lang"
              class:on={v.id === viewId}
              aria-selected={v.id === viewId}
              title={v.summary}
              onclick={() => (viewId = v.id)}
            >
              {v.label}
            </button>
          {/each}
        </div>
        <div class="wb-group">
          <span class="wb-group-lbl" title="Pure Disp expressions in familiar language syntax">Skins</span>
          {#each SKIN_OPTIONS as v (v.id)}
            <button
              role="tab"
              class="wb-chip lang"
              class:on={v.id === viewId}
              aria-selected={v.id === viewId}
              title={v.summary}
              onclick={() => (viewId = v.id)}
            >
              {v.label}
            </button>
          {/each}
        </div>
      </div>
    </div>
    <p class="wb-blurb">
      {activeShowcase.blurb}
      {#if outcome}
        <span class="wb-eval" class:bad={!!outcome.error || failCount > 0}>
          {#if outcome.error}
            Error: {outcome.error}
          {:else}
            Disp eval: ✓ {passCount}{#if failCount > 0} · ✗ {failCount}{/if} ({outcome.elapsedMs.toFixed(0)}ms)
          {/if}
        </span>
      {/if}
    </p>
  </header>

  <main class="wb-split">
    <section class="wb-pane" aria-label="Canonical Disp editor">
      <div class="wb-pane-hd">
        <span class="wb-pane-title">Canonical Disp <span class="wb-tag">source of truth</span></span>
        <span class="wb-pane-sub">Edit here → re-projects {viewMeta.label}</span>
      </div>
      <div class="wb-pane-ed">
        <DispEditor
          doc={dispSource}
          extensions={dispExtensions}
          onDocChange={applyDispEdit}
          api={(a) => (dispApi = a)}
        />
      </div>
    </section>

    <section class="wb-pane" aria-label="{viewMeta.label} editable projection">
      <div class="wb-pane-hd">
        <span class="wb-pane-title">
          <SyntaxWheelChip
            value={viewId}
            views={PROJECTION_VIEW_ORDER}
            onScrubStart={startWbScrub}
            onScrub={stepWbScrub}
            onScrubEnd={endWbScrub}
            onSelect={(id) => (viewId = id)}
          />
          <span class="wb-tag accent">live editable lens</span>
          <button
            class="wb-legend-btn"
            class:on={showLegend}
            onclick={() => (legendOverride = !showLegend)}
            title="Toggle quick syntax cheat sheet for {viewMeta.label}"
          >
            Legend
          </button>
        </span>
        <span class="wb-pane-sub">
          {#if lastPut && lastPut.pendingHoleCount > 0}
            <span class="wb-warn-txt">Buffering {lastPut.pendingHoleCount} mid-keystroke item…</span>
          {:else if projection && projection.synRecoveryCount > 0}
            <span class="wb-warn-txt">
              Recovered {projection.synRecoveryCount} missing delimiter in {projection.synWasmMs.toFixed(1)}ms WASM · Disp bytes intact
            </span>
          {:else if lastPut}
            Patched Disp in {lastPut.wasmMs.toFixed(2)}ms WASM
          {:else if projection}
            Projected in {projection.wasmMs.toFixed(2)}ms WASM · hover tokens to link!
          {/if}
        </span>
      </div>
      {#if showLegend}
        <div class="wb-legend" aria-label="{viewMeta.label} syntax legend">
          <span class="wb-legend-note">{viewMeta.summary}:</span>
          {#each viewMeta.cheatSheet as item (item.syntax)}
            <span class="wb-legend-chip"><code>{item.syntax}</code> <span>{item.meaning}</span></span>
          {/each}
        </div>
      {/if}
      <div class="wb-pane-ed wb-cm-host" bind:this={viewHost}></div>
    </section>
  </main>

  <footer class="wb-inspect">
    <div class="wb-inspect-col">
      <div class="wb-inspect-hd">
        <span>Inferred StyleProfile (WASM)</span>
        <button class="wb-verify" onclick={runLawChecks} disabled={!engine}>Verify Lens Laws</button>
      </div>
      {#if currentStyle}
        <div class="wb-style-grid">
          <span>indent: <b>{currentStyle.indent === 0 ? 'tab' : `${currentStyle.indent} spaces`}</b></span>
          <span>lambdas: <b>{currentStyle.curried ? 'curried' : 'multi-arg'}</b></span>
          <span>types: <b>{currentStyle.typedSigs ? 'annotated' : 'inferred'}</b></span>
          <span>bindings: <b>{currentStyle.useLet ? 'let' : 'field'}</b></span>
          <span>calls: <b>{currentStyle.pipeStyle ? 'pipe |>' : 'call()'}</b></span>
        </div>
      {/if}
      {#if lawCheck}
        <div class="wb-laws">
          <span class="wb-law" class:ok={lawCheck.getPut}>GetPut {lawCheck.getPut ? '✓' : '✗'}</span>
          <span class="wb-law" class:ok={lawCheck.putGet}>PutGet {lawCheck.putGet ? '✓' : '✗'}</span>
          <span class="wb-law" class:ok={lawCheck.putPut}>PutPut {lawCheck.putPut ? '✓' : '✗'}</span>
          <span class="wb-law" class:ok={lawCheck.exactBytes}>Byte-exact {lawCheck.exactBytes ? '✓' : '✗'}</span>
          <span class="wb-law-ms">{lawCheck.elapsedMs.toFixed(2)}ms</span>
        </div>
      {/if}
    </div>

    <div class="wb-inspect-col grow">
      <div class="wb-inspect-hd">
        <span>Retentive Patch Plan · <code>retentive_put_items</code> (Disp → WASM)</span>
        {#if lastPut}
          <span class="wb-counts">
            {lastPut.keptCount} kept · {lastPut.updatedCount} updated · {lastPut.insertedCount} inserted{#if lastPut.pendingHoleCount > 0} · {lastPut.pendingHoleCount} buffered{/if}
          </span>
        {/if}
      </div>
      <div class="wb-chips">
        {#if lastPut}
          {#each lastPut.reports as r, idx (`${idx}-${r.viewStartLine}`)}
            <span class="wb-act act-{r.action.kind.toLowerCase()}" title={r.parseError ?? r.label}>
              <b>{r.action.kind}</b>
              <code>{r.name}</code>
              <span class="wb-act-note">{r.label}</span>
            </span>
          {/each}
        {:else if projection}
          {#each projection.cst.items as it (it.id)}
            <span
              class="wb-act {it.recoveredMissing?.length ? 'act-pendinghole' : it.needsEscape ? 'act-escapekeep' : 'act-keep'}"
            >
              <b>{it.recoveredMissing?.length ? 'SynRecover' : it.needsEscape ? 'EscapeKeep' : 'Keep'}</b>
              <code>{it.name || it.kind}</code>
              <span class="wb-act-note">
                {#if it.recoveredMissing?.length}
                  Recovered missing {it.recoveredMissing.map((m) => `'${m.expected}'`).join(', ')} (GetPut ✓)
                {:else if it.needsEscape}
                  Verbatim @disp island
                {:else}
                  Synced verbatim (GetPut ✓)
                {/if}
              </span>
            </span>
          {/each}
        {/if}
      </div>
    </div>
  </footer>
</div>

<style>
  .wb {
    display: flex;
    flex-direction: column;
    flex: 1;
    min-height: 0;
    background: var(--bg);
    color: var(--fg);
  }
  .wb-top {
    flex: none;
    padding: 0.5rem 0.9rem 0.45rem;
    background: var(--bg-elev);
    border-bottom: 1px solid var(--border);
    display: flex;
    flex-direction: column;
    gap: 0.35rem;
  }
  .wb-title {
    display: flex;
    align-items: center;
    gap: 0.55rem;
    flex-wrap: wrap;
  }
  .wb-back {
    font-size: 0.78rem;
    color: var(--accent);
    text-decoration: none;
    font-weight: 500;
  }
  .wb-back:hover {
    text-decoration: underline;
  }
  .wb-title h1 {
    margin: 0;
    font-family: var(--font-display);
    font-size: 1.15rem;
    font-weight: 600;
  }
  .wb-pill {
    font-family: var(--font-mono);
    font-size: 0.7rem;
    padding: 0.12rem 0.5rem;
    border-radius: 999px;
    background: var(--bg-panel);
    border: 1px solid var(--border);
    color: var(--fg-muted);
  }
  .wb-pill.ok {
    background: color-mix(in oklab, var(--ok) 14%, transparent);
    border-color: color-mix(in oklab, var(--ok) 35%, transparent);
    color: var(--ok);
  }
  .wb-pill.err {
    background: color-mix(in oklab, var(--err) 14%, transparent);
    border-color: color-mix(in oklab, var(--err) 40%, transparent);
    color: var(--err);
  }
  .wb-controls {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.6rem;
    flex-wrap: wrap;
  }
  .wb-group {
    display: flex;
    align-items: center;
    gap: 0.3rem;
    flex-wrap: wrap;
  }
  .wb-view-groups {
    display: flex;
    align-items: center;
    gap: 0.6rem;
    flex-wrap: wrap;
  }
  .wb-group-lbl {
    font-size: 0.66rem;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.05em;
    color: var(--fg-faint);
    padding-right: 0.1rem;
  }
  .wb-legend-btn {
    background: var(--bg-panel);
    border: 1px solid var(--border);
    border-radius: 5px;
    padding: 0.08rem 0.42rem;
    font-size: 0.67rem;
    font-weight: 500;
    color: var(--fg-muted);
    cursor: pointer;
  }
  .wb-legend-btn:hover {
    color: var(--fg);
    border-color: var(--border-strong);
  }
  .wb-legend-btn.on {
    color: var(--accent);
    border-color: color-mix(in oklab, var(--accent) 42%, transparent);
    background: color-mix(in oklab, var(--accent) 12%, transparent);
  }
  .wb-legend {
    flex: none;
    display: flex;
    align-items: center;
    gap: 0.32rem 0.5rem;
    flex-wrap: wrap;
    padding: 0.25rem 0.7rem;
    background: color-mix(in oklab, var(--bg-panel) 72%, var(--bg-code));
    border-bottom: 1px solid var(--border);
    font-size: 0.69rem;
    color: var(--fg-muted);
  }
  .wb-legend-note {
    color: var(--fg-faint);
  }
  .wb-legend-chip {
    display: inline-flex;
    align-items: center;
    gap: 0.24rem;
    padding: 0.04rem 0.34rem;
    border-radius: 4px;
    background: var(--bg-elev);
    border: 1px solid var(--border);
    white-space: nowrap;
  }
  .wb-legend-chip code {
    font-family: var(--font-mono);
    color: var(--fg);
    font-size: 0.69rem;
  }
  .wb-chip {
    background: var(--bg-panel);
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 0.2rem 0.58rem;
    font-size: 0.75rem;
    color: var(--fg-muted);
    cursor: pointer;
  }
  .wb-chip:hover {
    color: var(--fg);
    border-color: var(--border-strong);
  }
  .wb-chip.on {
    background: color-mix(in oklab, var(--accent) 16%, transparent);
    border-color: color-mix(in oklab, var(--accent) 48%, transparent);
    color: var(--accent);
    font-weight: 600;
  }
  .wb-chip.lang {
    font-family: var(--font-mono);
    font-size: 0.73rem;
  }
  .wb-blurb {
    margin: 0;
    font-size: 0.78rem;
    color: var(--fg-muted);
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.75rem;
    flex-wrap: wrap;
  }
  .wb-eval {
    font-family: var(--font-mono);
    font-size: 0.73rem;
    color: var(--ok);
    font-weight: 600;
  }
  .wb-eval.bad {
    color: var(--err);
  }
  .wb-split {
    flex: 1;
    min-height: 0;
    display: grid;
    grid-template-columns: 1fr 1fr;
    gap: 1px;
    background: var(--border);
  }
  @media (max-width: 900px) {
    .wb-split {
      grid-template-columns: 1fr;
      grid-template-rows: 1fr 1fr;
    }
  }
  @media (max-width: 768px) {
    .wb-top {
      padding: 0.4rem 0.65rem 0.38rem;
      gap: 0.3rem;
    }
    .wb-title {
      gap: 0.4rem;
    }
    .wb-title h1 {
      font-size: 1rem;
    }
    .wb-pill {
      display: none;
    }
    .wb-controls {
      flex-direction: column;
      align-items: stretch;
      gap: 0.28rem;
    }
    .wb-controls > .wb-group,
    .wb-view-groups {
      flex-wrap: nowrap;
      overflow-x: auto;
      max-width: 100%;
      scrollbar-width: none;
      gap: 0.28rem;
      padding-bottom: 1px;
    }
    .wb-controls > .wb-group::-webkit-scrollbar,
    .wb-view-groups::-webkit-scrollbar {
      display: none;
    }
    .wb-view-groups .wb-group {
      flex-wrap: nowrap;
      flex: none;
    }
    .wb-chip {
      flex: none;
      white-space: nowrap;
      padding: 0.16rem 0.48rem;
      font-size: 0.72rem;
    }
    .wb-blurb {
      font-size: 0.72rem;
      gap: 0.3rem;
    }
    .wb-pane-hd {
      padding: 0.26rem 0.55rem;
    }
    .wb-pane-sub {
      display: none;
    }
  }
  .wb-pane {
    min-width: 0;
    min-height: 0;
    display: flex;
    flex-direction: column;
    background: var(--bg-code);
  }
  .wb-pane-hd {
    flex: none;
    position: relative;
    z-index: 45;
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.5rem;
    padding: 0.34rem 0.7rem;
    background: var(--bg-elev);
    border-bottom: 1px solid var(--border);
    font-size: 0.75rem;
  }
  @media (max-width: 580px) {
    .wb-pane-hd, .wb-pane-title { flex-wrap: wrap; }
  }
  .wb-pane-title {
    font-weight: 600;
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
  }
  .wb-tag {
    font-family: var(--font-mono);
    font-size: 0.66rem;
    font-weight: 500;
    padding: 0.06rem 0.38rem;
    border-radius: 999px;
    background: var(--bg-panel);
    color: var(--fg-faint);
    border: 1px solid var(--border);
  }
  .wb-tag.accent {
    background: color-mix(in oklab, var(--accent) 14%, transparent);
    color: var(--accent);
    border-color: color-mix(in oklab, var(--accent) 34%, transparent);
  }
  .wb-pane-sub {
    font-family: var(--font-mono);
    font-size: 0.7rem;
    color: var(--fg-faint);
  }
  .wb-warn-txt {
    color: var(--warn);
    font-weight: 600;
  }
  .wb-pane-ed {
    flex: 1;
    min-height: 0;
    position: relative;
    overflow: hidden;
  }
  .wb-cm-host {
    display: flex;
    flex-direction: column;
  }
  .wb-cm-host :global(.cm-editor) {
    height: 100%;
    background: var(--bg-code);
    color: var(--fg);
    font-family: var(--font-mono);
    font-size: 0.87rem;
    line-height: 1.55;
  }
  .wb-cm-host :global(.cm-scroller) {
    overflow: auto;
    font-family: var(--font-mono);
    padding: 0.45rem 0;
  }
  .wb-cm-host :global(.cm-gutters) {
    background: var(--bg-code);
    border-right: none;
    color: var(--ed-gutter);
    padding-left: 0.35rem;
  }
  .wb-cm-host :global(.cm-activeLine) {
    background: var(--ed-line);
  }
  .wb-cm-host :global(.cm-activeLineGutter) {
    background: var(--ed-line-gutter);
    color: var(--accent);
  }
  .wb-cm-host :global(.cm-focused) {
    outline: none;
  }
  .wb-cm-host :global(.wb-tok-kw) {
    color: var(--hl-kw);
    font-weight: 500;
  }
  .wb-cm-host :global(.wb-tok-punct) {
    color: var(--hl-punct);
  }
  .wb-cm-host :global(.wb-tok-num) {
    color: var(--hl-number);
  }
  .wb-cm-host :global(.wb-tok-str) {
    color: var(--hl-string);
  }
  .wb-cm-host :global(.wb-tok-op) {
    color: var(--hl-op);
  }
  .wb-cm-host :global(.wb-tok-cmt) {
    color: var(--hl-comment);
    font-style: italic;
  }
  .wb-cm-host :global(.wb-tok-type) {
    color: var(--hl-type);
  }
  .wb-cm-host :global(.wb-tok-def) {
    color: var(--hl-fn);
    font-weight: 500;
  }
  .wb-inspect {
    flex: none;
    display: flex;
    gap: 1rem;
    padding: 0.55rem 0.9rem 0.65rem;
    background: var(--bg-elev);
    border-top: 1px solid var(--border);
    flex-wrap: wrap;
  }
  .wb-inspect-col {
    display: flex;
    flex-direction: column;
    gap: 0.35rem;
    min-width: min(100%, 17rem);
  }
  .wb-inspect-col.grow {
    flex: 1;
    min-width: min(100%, 20rem);
  }
  .wb-inspect-hd {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.5rem;
    font-size: 0.71rem;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
  }
  .wb-verify {
    background: var(--bg-panel);
    border: 1px solid var(--border);
    border-radius: 5px;
    padding: 0.1rem 0.45rem;
    font-size: 0.68rem;
    font-weight: 600;
    text-transform: none;
    letter-spacing: 0;
    color: var(--accent);
    cursor: pointer;
  }
  .wb-verify:hover {
    border-color: var(--accent);
  }
  .wb-style-grid {
    display: flex;
    flex-wrap: wrap;
    gap: 0.35rem 0.75rem;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg-muted);
  }
  .wb-style-grid b {
    color: var(--fg);
  }
  .wb-laws {
    display: flex;
    align-items: center;
    gap: 0.35rem;
    flex-wrap: wrap;
  }
  .wb-law {
    font-family: var(--font-mono);
    font-size: 0.68rem;
    padding: 0.06rem 0.38rem;
    border-radius: 4px;
    background: color-mix(in oklab, var(--err) 14%, transparent);
    color: var(--err);
  }
  .wb-law.ok {
    background: color-mix(in oklab, var(--ok) 14%, transparent);
    color: var(--ok);
  }
  .wb-law-ms {
    font-family: var(--font-mono);
    font-size: 0.67rem;
    color: var(--fg-faint);
  }
  .wb-counts {
    font-family: var(--font-mono);
    text-transform: none;
    letter-spacing: 0;
    font-weight: 500;
    color: var(--fg-muted);
  }
  .wb-chips {
    display: flex;
    flex-wrap: wrap;
    gap: 0.32rem;
    max-height: 7.5rem;
    overflow: auto;
  }
  .wb-act {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    padding: 0.14rem 0.45rem;
    border-radius: 6px;
    font-size: 0.71rem;
    border: 1px solid var(--border);
    background: var(--bg-panel);
  }
  .wb-act code {
    font-family: var(--font-mono);
    color: var(--fg);
  }
  .wb-act-note {
    color: var(--fg-faint);
    font-size: 0.67rem;
  }
  .act-keep {
    border-color: color-mix(in oklab, var(--ok) 35%, transparent);
  }
  .act-keep b {
    color: var(--ok);
  }
  .act-update {
    border-color: color-mix(in oklab, var(--accent) 45%, transparent);
    background: color-mix(in oklab, var(--accent) 10%, transparent);
  }
  .act-update b {
    color: var(--accent);
  }
  .act-insert {
    border-color: color-mix(in oklab, var(--hl-kw) 45%, transparent);
    background: color-mix(in oklab, var(--hl-kw) 10%, transparent);
  }
  .act-insert b {
    color: var(--hl-kw);
  }
  .act-escapekeep,
  .act-escaperaw {
    border-color: color-mix(in oklab, var(--hl-type) 45%, transparent);
  }
  .act-escapekeep b,
  .act-escaperaw b {
    color: var(--hl-type);
  }
  .act-pendinghole {
    border-color: color-mix(in oklab, var(--warn) 50%, transparent);
    background: color-mix(in oklab, var(--warn) 12%, transparent);
  }
  .act-pendinghole b {
    color: var(--warn);
  }
  :global(.wb-cm-line-hint) {
    background: color-mix(in oklab, var(--warn) 10%, transparent);
  }
  :global(.wb-cm-line-escape) {
    background: color-mix(in oklab, var(--hl-type) 4%, transparent);
    box-shadow: inset 2px 0 0 color-mix(in oklab, var(--hl-type) 55%, transparent);
  }
  :global(.wb-cm-escape) {
    position: absolute;
    left: 0.75rem;
    bottom: -0.2em;
    display: inline-block;
    max-width: max(0px, calc(var(--eol-avail, 44ch) - 1.1rem));
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
    padding: 0.03rem 0.44rem;
    border-radius: 999px;
    font-family: var(--font-mono);
    font-size: 0.66rem;
    line-height: 1.35;
    color: var(--hl-type);
    background: color-mix(in oklab, var(--hl-type) 13%, transparent);
    border: 1px solid color-mix(in oklab, var(--hl-type) 34%, transparent);
  }
  :global(.wb-linked-line) {
    background: color-mix(in oklab, var(--accent) 8%, transparent);
  }
  :global(.wb-linked-tok) {
    background: color-mix(in oklab, var(--accent) 24%, transparent);
    border-radius: 3px;
    box-shadow: 0 0 0 1px color-mix(in oklab, var(--accent) 45%, transparent);
  }
  :global(.wb-cm-hint) {
    position: absolute;
    left: 0.75rem;
    bottom: -0.2em;
    display: inline-block;
    max-width: max(0px, calc(var(--eol-avail, 44ch) - 1.1rem));
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
    padding: 0.04rem 0.45rem;
    border-radius: 999px;
    font-family: var(--font-mono);
    font-size: 0.68rem;
    line-height: 1.35;
    color: var(--warn);
    background: color-mix(in oklab, var(--warn) 14%, transparent);
    border: 1px solid color-mix(in oklab, var(--warn) 45%, transparent);
  }
</style>
