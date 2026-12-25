<script lang="ts">
  // The playground: the real toolchain in a tab. Code on the left with results
  // inline; an inspector on the right that follows the cursor and shows the
  // tree under it, or runs it step by step. A palette (ctrl-K) reaches the rest.
  import { onMount, untrack } from 'svelte'
  import { MediaQuery } from 'svelte/reactivity'
  import { base } from '$app/paths'
  import type { EditorState } from '@codemirror/state'
  import type { EditorView } from '@codemirror/view'
  import { disp } from '$lib/disp/client.svelte'
  import { explainFailure } from '$lib/disp/failure'
  import MobileToolbar from '$lib/playground/MobileToolbar.svelte'
  import type { RunOutcome, ItemEvent, ScopeItem } from '$lib/disp/protocol'
  import { examples, EXAMPLE_STORAGE_KEY } from '$lib/disp/examples'
  import { decodeShared, encodeShared, isSharedHash } from '$lib/disp/share'
  import { decodeWorkspace, encodeWorkspace, resolvePath, sharedFiles } from '$lib/playground/workspace-share'
  import Elapsed from '$lib/components/Elapsed.svelte'
  import DispEditor, { type EditorApi, type LineMark } from '$lib/components/DispEditor.svelte'
  import Inspector, { type InspectorError, type InspectorPanel } from '$lib/playground/Inspector.svelte'
  import Sidebar, { type OutlineRow, type SidebarTab, type WorkspaceFileRow } from '$lib/playground/Sidebar.svelte'
  import Guide from '$lib/playground/Guide.svelte'
  import Palette, { type PaletteItem } from '$lib/playground/Palette.svelte'
  import ScreenshotModal from '$lib/playground/ScreenshotModal.svelte'
  import { afterViewTransition, isInViewTransition } from '$lib/afterTransition'
  import { lessons, lessonById, type LessonWatch } from '$lib/playground/curriculum'
  import {
    builtinPresets,
    DEFAULT_PRESET_ID,
    loadCustomPresets,
    loadDefaultPresetId,
    RAW_STARTER_SOURCE,
    saveCustomPresets,
    saveDefaultPresetId,
    type PlaygroundPreset
  } from '$lib/playground/presets'
  import type { Subject } from '$lib/playground/subject'
  import {
    indexBuffer,
    playgroundExtensions,
    renameChanges,
    relPath,
    setCosts,
    setGlowName,
    setSubjectLines,
    setEditorDiags,
    setActiveDiag,
    setTypeInlaysEnabled,
    type BufferIndex,
    type EditorDiag,
    type PlaygroundLink
  } from '$lib/playground/editor-ext'
  import {
    SYNTAX_PRESETS,
    detectSyntaxPresetId,
    setActiveSynGrammar,
    synAnalyzerField
  } from '$lib/editor/syn-analyzer'
  import {
    SYNTAX_VIEWS,
    projectDispToView,
    type SyntaxViewId
  } from '$lib/editor/syntax-view'
  import type {
    ProjectedItemSpan,
    projectDispWithLens as ProjectDispWithLensFn
  } from '$lib/editor/bidirectional-lens'
  import type { LensWasmEngine } from '$lib/disp/lens-wasm'
  import type { SynWasmEngine } from '$lib/disp/syn-wasm'
  import type SyntaxViewPaneComponent from '$lib/playground/SyntaxViewPane.svelte'
  import {
    SYNTAX_VIEW_ORDER,
    captureViewMorphSnapshot,
    createContinuousMorphOverlay,
    measureProjectedViewOffscreen,
    playViewMorph,
    type ContinuousMorphOverlay,
    type ViewMorphSnapshot
  } from '$lib/editor/view-morph'
  import SyntaxWheelChip from '$lib/playground/SyntaxWheelChip.svelte'
  import { playgroundChrome } from '$lib/playground/chrome.svelte'

  const DEFAULT_WS_PATH = '/lib/tests/playground.disp'
  const LS_DOC = 'disp-playground-doc'
  const LS_LIVE = 'disp-playground-live'
  const LS_WELCOME = 'disp-playground-welcomed'
  const LS_TABS = 'disp-playground-tabs'
  const LS_WS_TABS = 'disp-playground-ws-tabs-v1'
  const LS_ACTIVE_TAB = 'disp-playground-active-tab-v1'
  const LS_LESSON_DOCS = 'disp-playground-lesson-docs-v1'
  const LS_USER = 'disp-playground-userfiles'
  const LS_LAYOUT = 'disp-playground-layout'
  const LS_LESSON = 'disp-playground-lesson'
  const LS_DONE = 'disp-playground-completed'
  const LS_VERIFY = 'disp-playground-verify'
  const LS_INLAYS = 'disp-playground-inlays'
  const LS_SYNTAX_VIEW = 'disp-playground-syntax-view-v1'
  const LS_FULLSCREEN = 'disp-playground-fullscreen'

  // svelte-ignore non_reactive_update
  let editorApi: EditorApi | undefined
  let surfacesReady = $state(!isInViewTransition())
  let currentDoc = $state('')
  let exampleId = $state('')
  let activePresetId = $state(DEFAULT_PRESET_ID)
  let defaultPresetId = $state(DEFAULT_PRESET_ID)
  let customPresets = $state<PlaygroundPreset[]>([])
  const allPresets = $derived<PlaygroundPreset[]>([...customPresets, ...builtinPresets()])
  let activeLessonId = $state(lessons[0].id)
  const activeLesson = $derived(lessonById(activeLessonId) ?? lessons[0])
  let lessonDocs = $state<Record<string, string>>({})
  let completedLessons = $state<Set<string>>(new Set())
  let breakMode = $state(false)
  let checkTypes = $state(false)
  let showInlays = $state(true)
  let welcomed = $state(true)
  let shotOpen = $state(false)
  let shotCode = $state('')
  let activeSyntaxId = $state('disp')
  let syntaxView = $state<SyntaxViewId>('disp')
  const isExternalView = $derived(activeSyntaxId === 'disp' && syntaxView !== 'disp')
  let editorHostEl: HTMLDivElement | undefined
  let pendingViewMorph = $state.raw<ViewMorphSnapshot | null>(null)
  let captureSyntaxPaneMorph: (() => ViewMorphSnapshot | null) | null = null
  let syntaxPaneTarget: {
    view: EditorView
    host: HTMLElement
    getSpans: () => ProjectedItemSpan[] | undefined
    skipNextMorph: () => void
    cancelMorph: () => void
  } | null = null
  let cancelDispMorph: (() => void) | null = null
  let scrubLensEngine = $state.raw<LensWasmEngine | null>(null)
  let scrubSynEngine = $state.raw<SynWasmEngine | null>(null)
  let syntaxPaneComp = $state.raw<typeof SyntaxViewPaneComponent | null>(null)
  let scrubProjectFn: typeof ProjectDispWithLensFn | null = null
  let scrubPreloadStarted = false
  let scrubOverlay: ContinuousMorphOverlay | null = null
  let scrubSnaps: ViewMorphSnapshot[] = []
  let liveSynDiags = $state(0)
  let liveSynMs = $state(0)
  let liveSynDiagItems = $state<InspectorError[]>([])
  let selectedErrorId = $state<string | null>(null)
  let hoveredErrorId = $state<string | null>(null)
  let errorPulse = $state(0)
  let editorMountSeq = $state(0)
  let inspPanel = $state<InspectorPanel>('build')
  let inspTreeTab = $state<'build' | 'try'>('build')
  let inspHasParams = $state(false)
  let autoErrorMode = false
  let prevErrCount = 0
  let synSyncSeq = 0
  let initialDoc = RAW_STARTER_SOURCE

  function readLiveSynStatus() {
    const v = editorApi?.view()
    const st = v?.state.field(synAnalyzerField, false)
    liveSynDiags = st?.active ? st.diags.length : 0
    liveSynMs = st?.active ? st.elapsedMs : 0
    if (v && st?.active && st.diags.length > 0) {
      const doc = v.state.doc
      liveSynDiagItems = st.diags.map((d, idx) => {
        const pos = Math.max(0, Math.min(d.start, doc.length))
        const endPos = Math.max(pos, Math.min(d.end, doc.length))
        const ln = doc.lineAt(pos)
        const endCol = endPos <= ln.to ? endPos - ln.from + 1 : ln.length + 1
        return {
          id: `syn-${d.tokPos}-${idx}`,
          kind: 'syntax',
          title: `Unexpected ${d.found}`,
          line: ln.number,
          col: pos - ln.from + 1,
          endCol,
          from: pos,
          to: endPos,
          expected: d.expected,
          found: d.found
        }
      })
    } else {
      liveSynDiagItems = []
    }
  }

  function selectError(err: InspectorError, opts?: { openPanel?: boolean }) {
    selectedErrorId = err.id
    errorPulse++
    if (opts?.openPanel) {
      autoErrorMode = false
      inspPanel = 'error'
      if (!narrow && !inspOpen) {
        inspOpen = true
        persistLayout()
      }
    }
    if (narrow && !opts?.openPanel) pane = 'code'
    if (err.line) editorApi?.gotoPos(err.line, err.col)
  }

  function selectErrorById(id: string) {
    const err = inspectorErrors.find((e) => e.id === id)
    if (err) selectError(err, { openPanel: true })
  }

  function focusErrors(line?: number) {
    autoErrorMode = false
    inspPanel = 'error'
    if (narrow) pane = 'tree'
    else if (!inspOpen) {
      inspOpen = true
      persistLayout()
    }
    const match = (line ? inspectorErrors.find((e) => e.line === line) : undefined) ?? inspectorErrors[0]
    if (match) {
      selectedErrorId = match.id
      errorPulse++
      if (match.line) editorApi?.gotoPos(match.line, match.col)
    } else if (line) {
      goto(line)
    }
  }

  function selectInspSlide(p: InspectorPanel) {
    autoErrorMode = false
    if (inspShowing && inspPanel === p) {
      toggleInsp()
      return
    }
    inspPanel = p
    if (p === 'build' || p === 'try') inspTreeTab = p
    if (!inspShowing) {
      if (narrow) pane = 'tree'
      else {
        inspOpen = true
        persistLayout()
      }
    }
  }

  function onInspectorPanelChange(p: InspectorPanel) {
    autoErrorMode = false
    inspPanel = p
    if (p === 'build' || p === 'try') inspTreeTab = p
  }

  async function syncSyntax(doc: string) {
    const detected = detectSyntaxPresetId(doc) ?? 'disp'
    activeSyntaxId = detected
    const v = editorApi?.view()
    if (!v) return
    const cur = v.state.field(synAnalyzerField, false)?.active
    if (detected === 'disp') {
      if (cur) v.dispatch({ effects: setActiveSynGrammar.of(null) })
      readLiveSynStatus()
      return
    }
    if (cur?.name === detected) {
      readLiveSynStatus()
      return
    }
    const seq = ++synSyncSeq
    const grammar = await disp.synGrammar(detected)
    if (seq !== synSyncSeq) return
    const viewNow = editorApi?.view()
    if (!viewNow || (detectSyntaxPresetId(viewNow.state.doc.toString()) ?? 'disp') !== detected) return
    viewNow.dispatch({ effects: setActiveSynGrammar.of(grammar ? { name: detected, grammar } : null) })
    readLiveSynStatus()
  }

  function preloadScrubEngines() {
    if (scrubPreloadStarted) return
    scrubPreloadStarted = true
    void import('$lib/playground/SyntaxViewPane.svelte')
      .then((m) => {
        syntaxPaneComp = m.default
      })
      .catch(() => {})
    void import('$lib/editor/bidirectional-lens')
      .then((m) => {
        scrubProjectFn = m.projectDispWithLens
      })
      .catch(() => {})
    void import('$lib/disp/lens-wasm')
      .then((m) => m.loadLensWasm(`${base}/lens_kernel.wasm`))
      .then((eng) => {
        scrubLensEngine = eng
      })
      .catch(() => {})
    void import('$lib/disp/syn-wasm')
      .then((m) => m.loadSynWasm(`${base}/syn_engine.wasm`))
      .then((eng) => {
        scrubSynEngine = eng
      })
      .catch(() => {})
  }

  function startPlaygroundScrub(): boolean {
    preloadScrubEngines()
    const target =
      isExternalView && syntaxPaneTarget
        ? {
            view: syntaxPaneTarget.view,
            host: syntaxPaneTarget.host,
            spans: syntaxPaneTarget.getSpans()
          }
        : !isExternalView && editorHostEl && editorApi?.view()
          ? { view: editorApi.view(), host: editorHostEl, spans: undefined }
          : null
    if (!target) return false
    const docText = editorApi?.getDoc() ?? currentDoc
    scrubOverlay?.destroy()
    scrubOverlay = null
    cancelDispMorph?.()
    cancelDispMorph = null
    syntaxPaneTarget?.cancelMorph()
    scrubSnaps = SYNTAX_VIEW_ORDER.map((id) => {
      if (id === syntaxView) {
        return captureViewMorphSnapshot(target.view, id, target.spans)
      }
      if (id === 'disp') {
        return measureProjectedViewOffscreen(target.view, 'disp', docText)
      }
      if (scrubLensEngine && scrubProjectFn) {
        const proj = scrubProjectFn(docText, id, scrubLensEngine, scrubSynEngine)
        return measureProjectedViewOffscreen(target.view, id, proj.text, proj.spans)
      }
      const proj = projectDispToView(docText, id)
      return measureProjectedViewOffscreen(target.view, id, proj.text)
    })
    scrubOverlay = createContinuousMorphOverlay(target.view, target.host)
    return true
  }

  function stepPlaygroundScrub(g: number) {
    if (!scrubOverlay || scrubSnaps.length === 0) return
    const last = scrubSnaps.length - 1
    const gc = Math.max(0, Math.min(last, g))
    const ai = Math.floor(gc)
    const bi = Math.min(last, ai + 1)
    const t = gc - ai
    const over = g < 0 ? g : g > last ? g - last : 0
    scrubOverlay.renderPair(scrubSnaps[ai], scrubSnaps[bi], t, over)
  }

  function endPlaygroundScrub(targetId: SyntaxViewId) {
    scrubOverlay?.destroy()
    scrubOverlay = null
    scrubSnaps = []
    if (targetId !== syntaxView) {
      if (isExternalView && targetId !== 'disp') {
        syntaxPaneTarget?.skipNextMorph()
      }
      setSyntaxView(targetId, true, { skipMorph: true })
    }
  }

  function setSyntaxView(id: SyntaxViewId, save = true, opts?: { skipMorph?: boolean }) {
    if (id !== 'disp') preloadScrubEngines()
    const prev = syntaxView
    if (prev !== id) {
      scrubOverlay?.destroy()
      scrubOverlay = null
      scrubSnaps = []
      cancelDispMorph?.()
      cancelDispMorph = null
      syntaxPaneTarget?.cancelMorph()
      if (prev === 'disp' && id !== 'disp') {
        const cm = editorApi?.view()
        pendingViewMorph = opts?.skipMorph ? null : cm ? captureViewMorphSnapshot(cm, 'disp') : null
      } else if (prev !== 'disp' && id === 'disp') {
        const beforeSnap = opts?.skipMorph ? null : captureSyntaxPaneMorph?.() ?? null
        pendingViewMorph = null
        syntaxView = id
        if (beforeSnap && editorHostEl) {
          const cm = editorApi?.view()
          if (cm) {
            cancelDispMorph = playViewMorph(cm, editorHostEl, beforeSnap, 'disp')
          }
        }
        if (save)
          try {
            localStorage.setItem(LS_SYNTAX_VIEW, id)
          } catch {}
        return
      }
    }
    syntaxView = id
    if (save)
      try {
        localStorage.setItem(LS_SYNTAX_VIEW, id)
      } catch {}
  }

  // ---- tabs -----------------------------------------------------------------
  // Real, non-clobbering tabs: workspace files (editable, persisted), lesson
  // tabs (isolated per Guide lesson), and library files (read-only preview).
  // Dirty tabs (doc !== baseline) are NEVER silently overwritten.
  type TabKind = 'workspace' | 'lesson' | 'lib'
  type Tab = {
    id: string
    title: string
    path: string
    doc: string
    baseline: string
    kind: TabKind
    lessonId?: string
    preview?: boolean
  }
  const isDirty = (t: Tab) => t.doc !== t.baseline
  let tabs = $state<Tab[]>([
    {
      id: DEFAULT_WS_PATH,
      title: 'playground.disp',
      path: DEFAULT_WS_PATH,
      doc: RAW_STARTER_SOURCE,
      baseline: RAW_STARTER_SOURCE,
      kind: 'workspace'
    }
  ])
  let activeTabId = $state(DEFAULT_WS_PATH)
  let lastWorkspaceTabId = DEFAULT_WS_PATH
  let lastClosedTab: { tab: Tab; index: number } | null = null
  const activeTab = () => tabs.find((t) => t.id === activeTabId) ?? tabs[0]
  const tabStates = new Map<string, { state: EditorState; scroll: ReturnType<EditorView['scrollSnapshot']> }>()

  function uniqueWorkspaceTarget(preferredName?: string): { path: string; title: string } {
    const usedPaths = new Set([...tabs.map((t) => t.path), ...Object.keys(userFiles)])
    let base = (preferredName?.trim() || 'playground.disp').replace(/^.*\//, '')
    if (!base.endsWith('.disp')) base += '.disp'
    const stem = base.slice(0, -5)
    let candidate = `/lib/tests/${base}`
    if (!usedPaths.has(candidate)) return { path: candidate, title: base }
    for (let i = 2; i < 1000; i++) {
      const name = `${stem === 'playground' ? 'scratch' : stem}-${i}.disp`
      candidate = `/lib/tests/${name}`
      if (!usedPaths.has(candidate)) return { path: candidate, title: name }
    }
    const fallback = `scratch-${Date.now()}.disp`
    return { path: `/lib/tests/${fallback}`, title: fallback }
  }

  function defaultStarterDoc(): { name: string; content: string; checkTypes?: boolean } {
    const p = allPresets.find((x) => x.id === defaultPresetId) ?? allPresets.find((x) => x.id === DEFAULT_PRESET_ID)
    if (p && p.files.length > 0) {
      const main = p.files[p.files.length - 1]
      return { name: main.name, content: main.content, checkTypes: p.settings?.checkTypes }
    }
    return { name: 'playground.disp', content: RAW_STARTER_SOURCE, checkTypes: false }
  }

  function activate(id: string) {
    const prev = activeTab()
    const view = editorApi?.view()
    const scroll = view?.scrollSnapshot()
    if (prev && view) prev.doc = view.state.doc.toString()
    activeTabId = id
    const next = activeTab()
    if (next.kind === 'workspace') lastWorkspaceTabId = next.id
    const saved = tabStates.get(id)
    const old = editorApi?.swapState(saved?.state ?? null, next.doc)
    editorMountSeq++
    if (prev && old && scroll) tabStates.set(prev.id, { state: old, scroll })
    if (saved) view?.dispatch({ effects: [saved.scroll, setTypeInlaysEnabled.of(showInlays)] })
    else view?.dispatch({ effects: setTypeInlaysEnabled.of(showInlays) })
    if (view) {
      const head = view.state.selection.main.head
      const ln = view.state.doc.lineAt(head)
      cursorLine = ln.number
      cursorCol = head - ln.from + 1
    } else {
      cursorLine = 1
      cursorCol = 1
    }
    currentDoc = next.doc
    index = bufferIndex()
    outcome = null
    subject = null
    persistTabs()
    void syncSyntax(next.doc)
    void refreshScope()
    if (live && canAutoRun(next.doc)) void execute(next.doc, 'checking')
  }

  async function newWorkspaceTab(opts?: { name?: string; doc?: string; baseline?: string; activate?: boolean; checkTypes?: boolean }) {
    const starter = defaultStarterDoc()
    const target = uniqueWorkspaceTarget(opts?.name ?? starter.name)
    const doc = opts?.doc ?? starter.content
    const baseline = opts?.baseline ?? doc
    const tab: Tab = {
      id: target.path,
      title: target.title,
      path: target.path,
      doc,
      baseline,
      kind: 'workspace'
    }
    tabs.push(tab)
    userFiles[tab.path] = doc
    persistUserFiles()
    if (disp.status === 'ready') {
      await disp.write(tab.path, doc)
      void refreshFiles()
    }
    if (opts?.checkTypes != null) {
      checkTypes = opts.checkTypes
      persistVerify()
    } else if (opts?.doc == null && starter.checkTypes != null) {
      checkTypes = starter.checkTypes
      persistVerify()
    }
    if (opts?.activate !== false) activate(tab.id)
    else persistTabs()
    return tab
  }

  function undoCloseTab() {
    if (!lastClosedTab) return
    const { tab, index: at } = lastClosedTab
    lastClosedTab = null
    const idx = Math.min(at, tabs.length)
    tabs.splice(idx, 0, tab)
    if (tab.kind === 'workspace') {
      userFiles[tab.path] = tab.doc
      persistUserFiles()
      if (disp.status === 'ready') void disp.write(tab.path, tab.doc)
    }
    activate(tab.id)
  }

  function closeTab(id: string) {
    const idx = tabs.findIndex((t) => t.id === id)
    if (idx < 0) return
    const closing = tabs[idx]
    const wasDirty = isDirty(closing)
    const snapshot: Tab = { ...closing }
    if (tabs.length === 1) {
      // Closing the last tab opens a clean fresh workspace tab.
      const starter = defaultStarterDoc()
      const fresh: Tab = {
        id: DEFAULT_WS_PATH,
        title: 'playground.disp',
        path: DEFAULT_WS_PATH,
        doc: starter.content,
        baseline: starter.content,
        kind: 'workspace'
      }
      tabStates.delete(id)
      tabs = [fresh]
      activeTabId = fresh.id
      lastWorkspaceTabId = fresh.id
      editorApi?.swapState(null, fresh.doc)
      editorMountSeq++
      editorApi?.view()?.dispatch({ effects: setTypeInlaysEnabled.of(showInlays) })
      currentDoc = fresh.doc
      outcome = null
      subject = null
      userFiles[fresh.path] = fresh.doc
      persistUserFiles()
      if (disp.status === 'ready') void disp.write(fresh.path, fresh.doc)
      persistTabs()
      void syncSyntax(fresh.doc)
      if (live && canAutoRun(fresh.doc)) void execute(fresh.doc, 'checking')
    } else {
      if (id === activeTabId) {
        const nextIdx = idx > 0 ? idx - 1 : 1
        activate(tabs[nextIdx].id)
      }
      tabs.splice(tabs.findIndex((t) => t.id === id), 1)
      tabStates.delete(id)
      persistTabs()
    }
    if (wasDirty) {
      lastClosedTab = { tab: snapshot, index: idx }
      toast(`Closed ${snapshot.title}`, 'info', { label: 'Undo', run: undoCloseTab })
    }
  }

  async function openFile(path: string, opts?: { permanent?: boolean; line?: number }) {
    const existing = tabs.find((t) => t.path === path)
    if (existing) {
      if (opts?.permanent) existing.preview = false
      if (existing.id !== activeTabId) activate(existing.id)
    } else {
      const text = path in userFiles ? userFiles[path] : await disp.read(path)
      if (text == null) {
        toast(`No such file in the library: ${path}`, 'warn')
        return
      }
      const isUserWs = path in userFiles
      const title = path.split('/').pop() ?? path
      const kind: TabKind = isUserWs ? 'workspace' : 'lib'
      // Only reuse a CLEAN preview library tab — never overwrite a dirty tab.
      const pv = !isUserWs ? tabs.find((t) => t.kind === 'lib' && t.preview && !isDirty(t)) : undefined
      if (!opts?.permanent && pv && pv.id !== activeTabId) {
        tabStates.delete(pv.id)
        pv.id = path
        pv.path = path
        pv.title = title
        pv.doc = text
        pv.baseline = text
        activate(path)
      } else if (!opts?.permanent && pv) {
        tabStates.delete(pv.id)
        const fresh: Tab = { id: path, title, path, doc: text, baseline: text, kind: 'lib', preview: true }
        const at = tabs.indexOf(pv)
        tabs.splice(at + 1, 0, fresh)
        activate(path)
        tabs.splice(tabs.indexOf(pv), 1)
      } else {
        tabs.push({ id: path, title, path, doc: text, baseline: text, kind, preview: !isUserWs && !opts?.permanent })
        activate(path)
      }
    }
    if (opts?.line) editorApi?.gotoLine(opts.line)
  }

  // ---- navigation -----------------------------------------------------------
  const navStack: { tab: string; line: number }[] = []
  function pushNav() {
    const v = editorApi?.view()
    if (v) navStack.push({ tab: activeTabId, line: v.state.doc.lineAt(v.state.selection.main.head).number })
    if (navStack.length > 50) navStack.shift()
  }
  function navBack() {
    const to = navStack.pop()
    if (!to) return
    if (to.tab !== activeTabId && tabs.some((t) => t.id === to.tab)) activate(to.tab)
    editorApi?.gotoLine(to.line)
  }
  async function jumpDef(name: string) {
    pushNav()
    const site = await disp.def(name, activeTab().path, editorApi?.getDoc() ?? currentDoc)
    if (!site) {
      navStack.pop()
      toast(`No definition found for ${name}`, 'warn')
      return
    }
    await openFile(site.path, { line: site.line })
    if (site.path === activeTab().path) editorApi?.gotoLine(site.line)
  }
  const goto = (line: number) => editorApi?.gotoLine(line)

  // ---- the library & workspace files ----------------------------------------
  let filePaths = $state<string[] | null>(null)
  let userFiles = $state<Record<string, string>>({})
  async function refreshFiles() {
    filePaths = await disp.ls()
  }
  function persistUserFiles() {
    try {
      localStorage.setItem(LS_USER, JSON.stringify(userFiles))
    } catch {}
  }
  async function restoreUserFiles() {
    for (const [p, text] of Object.entries(userFiles)) await disp.write(p, text)
    for (const t of tabs) {
      if (t.kind === 'workspace') await disp.write(t.path, t.doc)
    }
  }
  async function createFile(name: string) {
    let n = name.trim()
    if (!n) return
    if (!n.endsWith('.disp')) n += '.disp'
    const path = n.startsWith('/') ? n : `/lib/tests/${n}`
    if (path in userFiles || tabs.some((t) => t.path === path)) {
      void openFile(path, { permanent: true })
      return
    }
    const base = path.split('/').pop() ?? n
    const text = `// ${base}: import from sibling workspace files with \`open use raw "./${base}"\`\nraw {\n  open use raw "../prelude.disp"\n}\n`
    userFiles[path] = text
    persistUserFiles()
    if (disp.status === 'ready') {
      await disp.write(path, text)
      await refreshFiles()
    }
    tabs.push({ id: path, title: base, path, doc: text, baseline: text, kind: 'workspace' })
    activate(path)
  }
  async function deleteFile(path: string) {
    const open = tabs.find((t) => t.path === path)
    if (open) closeTab(open.id)
    if (path in userFiles) {
      delete userFiles[path]
      persistUserFiles()
    }
    if (disp.status === 'ready') {
      await disp.rm(path)
      await refreshFiles()
    }
    toast(`Deleted ${path.split('/').pop()}`)
  }

  const workspaceFiles = $derived.by<WorkspaceFileRow[]>(() => {
    const rows: WorkspaceFileRow[] = []
    const seen = new Set<string>()
    const wsTabCount = tabs.filter((t) => t.kind === 'workspace').length
    for (const t of tabs) {
      if (t.kind !== 'workspace') continue
      seen.add(t.path)
      rows.push({
        id: t.id,
        title: t.title,
        path: t.path,
        dirty: isDirty(t),
        active: t.id === activeTabId,
        open: true,
        canDelete: wsTabCount > 1 || Object.keys(userFiles).length > 1
      })
    }
    for (const p of Object.keys(userFiles).sort()) {
      if (seen.has(p)) continue
      rows.push({
        id: p,
        title: p.split('/').pop() ?? p,
        path: p,
        dirty: false,
        active: false,
        open: false,
        canDelete: true
      })
    }
    return rows
  })

  // ---- what the editor knows, kept instant --------------------------------------
  let cachedIndexDoc: unknown = null
  let cachedIndex: BufferIndex = { defs: [], tests: [] }
  function bufferIndex(): BufferIndex {
    const v = editorApi?.view()
    if (!v) return cachedIndex
    if (v.state.doc !== cachedIndexDoc) {
      cachedIndexDoc = v.state.doc
      cachedIndex = indexBuffer(v.state.doc)
    }
    return cachedIndex
  }
  let index = $state.raw<BufferIndex>({ defs: [], tests: [] })
  let scopeItems: ScopeItem[] = []
  let scopeKey = ''
  async function refreshScope() {
    const doc = editorApi?.getDoc() ?? currentDoc
    const path = activeTab().path
    const key = path + '\0' + (doc.match(/\bopen\s+use\s+(?:raw\s+)?"[^"]+"/g) ?? []).join('\0')
    if (key === scopeKey) return
    scopeKey = key
    scopeItems = await disp.scope(path, doc)
  }

  const shortPath = (p: string) => p.replace(/^\/lib\//, '')
  const link: PlaygroundLink = {
    index: bufferIndex,
    scope: () => scopeItems,
    paths: () => filePaths ?? [],
    currentPath: () => activeTab().path,
    moduleItems: (rel) => disp.scope(activeTab().path, `open use raw "${rel}"`),
    shortPath,
    jumpDef: (name) => void jumpDef(name),
    back: navBack,
    rename: startRename,
    nextProblem,
    selectError: selectErrorById
  }
  const extensions = playgroundExtensions(link)

  // ---- rename, problems -----------------------------------------------------
  let paletteOpen = $state(false)
  let paletteQuery = $state('')
  let palettePrompt = $state<{ title: string; submit: (t: string) => void } | null>(null)
  function startRename() {
    const v = editorApi?.view()
    if (!v) return
    const w = v.state.wordAt(v.state.selection.main.head)
    if (!w) return
    const from = v.state.sliceDoc(w.from, w.to)
    if (!/^[A-Za-z_][\w']*$/.test(from) || from === 't') return
    paletteQuery = from
    palettePrompt = {
      title: `Rename ${from} in this file to`,
      submit: (to) => {
        const name = to.trim()
        if (!name || name === from) return
        if (!/^[A-Za-z_][\w']*$/.test(name)) {
          toast(`${name} isn't a valid name`, 'warn')
          return
        }
        const changes = renameChanges(v.state.doc, from, name)
        v.dispatch({ changes })
        v.focus()
        toast(`Renamed ${changes.length} use${changes.length === 1 ? '' : 's'}`)
      }
    }
    paletteOpen = true
  }
  function closePalette() {
    paletteOpen = false
    palettePrompt = null
    editorApi?.view().focus()
  }
  let paletteFilesFirst = false
  function openPalette(q: string, filesFirst = false) {
    palettePrompt = null
    paletteFilesFirst = filesFirst
    paletteQuery = q
    paletteOpen = true
  }

  const problems = $derived.by(() => {
    const out: { line: number; col?: number; kind: 'error'; err: InspectorError }[] = []
    for (const e of inspectorErrors) if (e.line) out.push({ line: e.line, col: e.col, kind: 'error', err: e })
    return out.sort((a, b) => a.line - b.line || (a.col ?? 0) - (b.col ?? 0))
  })
  function nextProblem() {
    if (problems.length === 0) return
    const v = editorApi?.view()
    const cur = v ? v.state.doc.lineAt(v.state.selection.main.head).number : 0
    const next = problems.find((p) => p.line > cur) ?? problems[0]
    selectError(next.err, { openPanel: true })
  }

  // ---- toasts ---------------------------------------------------------------
  type ToastItem = { id: number; text: string; kind: 'info' | 'warn'; action?: { label: string; run: () => void } }
  let toasts = $state<ToastItem[]>([])
  let toastId = 0
  function toast(text: string, kind: 'info' | 'warn' = 'info', action?: { label: string; run: () => void }) {
    const id = ++toastId
    toasts.push({ id, text, kind, action })
    setTimeout(() => (toasts = toasts.filter((t) => t.id !== id)), action ? 7000 : 5000)
  }

  // ---- running --------------------------------------------------------------
  let busy = $state(false)
  let workspaceReady = $state(false)
  let live = $state(true)
  let outcome = $state.raw<RunOutcome | null>(null)
  let runVersion = $state(0)
  let progress = $state<{ label: string; count: number; current: string } | null>(null)
  let lastRunMs = 0

  function onItem(e: ItemEvent) {
    if (!progress) return
    progress.count++
    progress.current = e.name || (e.testIndex ? `test ${e.testIndex}` : shortPath(e.sourcePath ?? ''))
  }

  const expandValue = (handle: number, rawRoot: boolean) => disp.render(handle, 80, rawRoot)

  function marksFromOutcome(out: RunOutcome): LineMark[] {
    const marks: LineMark[] = []
    for (const d of out.defs) {
      const line = d.endLine ?? d.line
      if (!line) continue
      // a function's raw tree says nothing on its line; the tree view plays it instead
      if (paramsOf(d.name)?.length || paramsOf(d.name.slice(d.name.lastIndexOf('.') + 1))?.length) continue
      if (d.value) marks.push({ line, focusFrom: d.line, kind: 'value', values: [{ node: d.value }] })
      else if (d.pretty) marks.push({ line, focusFrom: d.line, kind: 'value', block: d.pretty })
    }
    return marks
  }

  /// the line last typed on: where an error with no position most likely is
  let editLine = 0
  function applyOutcome(out: RunOutcome, coldLoad: boolean) {
    if (out.error && !out.errorLine && editLine)
      out = { ...out, errorLine: editLine, error: `${out.error} (no position given; line ${editLine} is where you last typed)` }
    outcome = out
    lastRunMs = out.elapsedMs
    runVersion++
    editorApi?.setMarks(marksFromOutcome(out))
    const v = editorApi?.view()
    if (v) {
      let max = 1
      for (const c of out.costs ?? []) if (c.steps > max) max = c.steps
      const m = new Map<number, { frac: number; steps: number }>()
      for (const c of out.costs ?? [])
        if (c.steps > 0) m.set(c.line, { frac: Math.log1p(c.steps) / Math.log1p(max), steps: c.steps })
      v.dispatch({ effects: setCosts.of(m) })
    }
    refreshSubject(out)
    updateSubject()
    if (!subject && !pinned && v) {
      const text = v.state.doc.toString()
      const firstDef = out.defs.find((d) => d.h != null)
      const firstTest = out.tests[0]
      if (firstDef && firstDef.h != null) {
        setSubject({
          key: `def:${firstDef.name}:${firstDef.line}:${firstDef.h}`,
          kind: 'def',
          title: firstDef.name,
          line: firstDef.line,
          endLine: firstDef.endLine,
          h: firstDef.h,
          term: { path: activeTab().path, text, line: firstDef.line, value: firstDef.h }
        })
      } else if (firstTest && firstTest.line != null) {
        const lineText = v.state.doc.line(Math.min(firstTest.line, v.state.doc.lines)).text.replace(/\s*\/\/.*$/, '')
        setSubject({
          key: `test:${firstTest.line}:${firstTest.lhsH}:${firstTest.rhsH}`,
          kind: 'test',
          title: lineText,
          line: firstTest.line,
          endLine: firstTest.endLine,
          lhsH: firstTest.lhsH,
          rhsH: firstTest.rhsH,
          pass: firstTest.pass,
          term: { path: activeTab().path, text, line: firstTest.line, side: 'lhs', value: firstTest.lhsH }
        })
      }
    }
    if (live && !coldLoad && out.elapsedMs > 2500) {
      setLive(false, false)
      toast(`Live checking paused: the last run took ${fmtMs(out.elapsedMs)}. Ctrl+Enter still runs.`)
    }
  }

  let queuedRun: { source: string; label: string; tab: string } | null = null
  let runSeq = 0
  async function execute(source: string, label: string) {
    if (!workspaceReady) return
    clearTimeout(editTimer)
    if (busy) {
      queuedRun = { source, label, tab: activeTabId }
      return
    }
    busy = true
    outcome = null
    const seq = ++runSeq
    const forTab = activeTabId
    const doc = currentDoc
    const kind = activeTab().kind
    const verify = checkTypes && (kind === 'workspace' || kind === 'lesson')
    const coldLoad = !disp.kernelLoaded
    progress = { label: disp.kernelLoaded ? label : `${label}: the first run checks the kernel too`, count: 0, current: '' }
    try {
      const out = await disp.run(source, { wantDefPretty: true, path: activeTab().path, verifyTypes: verify })
      if (forTab === activeTabId && doc === currentDoc && seq === runSeq && !queuedRun) applyOutcome(out, coldLoad)
    } catch (e) {
      const msg = e instanceof Error ? e.message : String(e)
      if (msg !== 'interrupted') toast(msg, 'warn')
    } finally {
      if (seq === runSeq) {
        progress = null
        busy = false
        const next = queuedRun
        queuedRun = null
        if (next?.tab === activeTabId) void execute(next.source, next.label)
      }
    }
  }

  const runFile = () => void execute(editorApi?.getDoc() ?? currentDoc, 'running')
  const runToCursor = () => {
    const prefix = editorApi?.getDocToCursor()
    if (prefix?.trim()) void execute(prefix, 'running to the cursor')
  }

  // a cold session never starts the kernel load uninvited; raw buffers are instant
  // a typed `use` needs the kernel; the word in a comment doesn't count
  const code = (doc: string) => doc.replace(/\/\/.*$/gm, '')
  /// a module that declares `given` dependencies only runs through a file that opens it
  const isDependent = (doc: string) => /^\s*(?:open\s+)?given\b/m.test(code(doc))
  const canAutoRun = (doc: string) => !isDependent(doc) && (disp.kernelLoaded || !/\buse\s+(?!raw\b)/.test(code(doc)))
  let editTimer: ReturnType<typeof setTimeout> | undefined
  let indexTimer: ReturnType<typeof setTimeout> | undefined
  function onEdit(doc: string) {
    outcome = null
    queuedRun = null
    currentDoc = doc
    const v = editorApi?.view()
    if (v) editLine = v.state.doc.lineAt(v.state.selection.main.head).number
    readLiveSynStatus()
    void syncSyntax(doc)
    const tab = activeTab()
    if (doc !== tab.doc) {
      tab.doc = doc
      tab.preview = false
      if (tab.kind === 'workspace') {
        userFiles[tab.path] = doc
        persistUserFiles()
        if (disp.status === 'ready') void disp.write(tab.path, doc)
        persistTabs()
      } else if (tab.kind === 'lesson' && tab.lessonId) {
        lessonDocs[tab.lessonId] = doc
        persistLessonDocs()
      } else if (tab.kind === 'lib') {
        if (disp.status === 'ready') void disp.write(tab.path, doc)
        persistTabs()
      }
    }
    clearTimeout(indexTimer)
    indexTimer = setTimeout(() => {
      index = bufferIndex()
      void refreshScope()
    }, 90)
    if (!live) return
    clearTimeout(editTimer)
    // Skip firing the worker while the instant cross-syntax analyzer sees syntax errors
    if (liveSynDiags > 0) return
    // re-check as soon as typing pauses, later when runs are slow
    editTimer = setTimeout(
      () => {
        if (!live || disp.status === 'dead' || !canAutoRun(currentDoc)) return
        void execute(currentDoc, 'checking')
      },
      Math.min(450, Math.max(90, lastRunMs * 1.5))
    )
  }

  function setLive(v: boolean, save = true) {
    live = v
    if (save)
      try {
        localStorage.setItem(LS_LIVE, v ? '1' : '0')
      } catch {}
    if (!v) clearTimeout(editTimer)
    else {
      const doc = editorApi?.getDoc() ?? currentDoc
      if (canAutoRun(doc) && !busy) void execute(doc, 'checking')
    }
  }

  async function preloadKernel() {
    if (busy || disp.kernelLoaded) return
    const seq = ++runSeq
    busy = true
    progress = { label: 'elaborating and self-verifying the kernel', count: 0, current: '' }
    try {
      const out = await disp.loadKernel()
      toast(out.ok ? `Kernel checked in ${(out.elapsedMs / 1000).toFixed(1)}s. Later runs reuse it.` : `Kernel load failed: ${out.error}`, out.ok ? 'info' : 'warn')
    } catch (e) {
      const msg = e instanceof Error ? e.message : String(e)
      if (msg !== 'interrupted') toast(msg, 'warn')
    } finally {
      if (seq === runSeq) {
        progress = null
        busy = false
        queuedRun = null
      }
    }
    if (seq === runSeq && live && disp.kernelLoaded) void execute(editorApi?.getDoc() ?? currentDoc, 'checking')
  }

  /// Drop the precompiled kernel and watch the type system really re-check itself.
  async function verifyKernel() {
    if (busy) return
    busy = true
    try {
      await disp.reset({ fromSource: true })
      editorApi?.setMarks([])
      outcome = null
      subject = null
      toast('Precompiled kernel dropped. Re-checking from source.')
    } finally {
      busy = false
    }
    await preloadKernel()
  }

  async function stop() {
    clearTimeout(editTimer)
    queuedRun = null
    runSeq++
    workspaceReady = false
    disp.interrupt()
    progress = null
    busy = false
    editorApi?.setMarks([])
    outcome = null
    subject = null
    toast('Stopped. Restarting the engine.')
    try {
      await disp.init()
      await restoreUserFiles()
      workspaceReady = true
    } catch (e) {
      toast(`Could not restart the engine. ${e}`, 'warn')
    }
  }

  async function resetSession() {
    if (busy) return
    await disp.reset()
    outcome = null
    subject = null
    editorApi?.setMarks([])
    toast(disp.kernelLoaded ? 'Fresh session, with the precompiled kernel.' : 'Fresh session. The kernel cache is empty.')
  }

  // ---- presets --------------------------------------------------------------
  async function applyPreset(preset: PlaygroundPreset, opts?: { forceNewTab?: boolean }) {
    activePresetId = preset.id
    breakMode = false
    if (preset.group === 'example') {
      exampleId = preset.id.replace(/^ex-/, '')
      try {
        localStorage.setItem(EXAMPLE_STORAGE_KEY, exampleId)
      } catch {}
    } else {
      exampleId = ''
    }
    if (preset.settings?.checkTypes != null) {
      checkTypes = preset.settings.checkTypes
      persistVerify()
    } else if (preset.group === 'example' || preset.group === 'syntax') {
      checkTypes = false
      persistVerify()
    }
    if (preset.settings?.live != null && preset.settings.live !== live) {
      live = preset.settings.live
    }
    if (preset.settings?.syntaxView != null) {
      setSyntaxView(preset.settings.syntaxView)
    }

    const files = preset.files
    if (files.length === 1) {
      const f = files[0]
      const cur = activeTab()
      // Reuse active tab ONLY when it's clean (not dirty) and not a lesson tab (unless forceNewTab is set)
      const canReuse = !opts?.forceNewTab && cur && cur.kind === 'workspace' && !isDirty(cur)
      if (canReuse) {
        const oldPath = cur.path
        const target =
          tabs.some((t) => t.id !== cur.id && t.path === `/lib/tests/${f.name}`)
            ? uniqueWorkspaceTarget(f.name)
            : { path: `/lib/tests/${f.name}`, title: f.name }
        tabStates.delete(cur.id)
        if (oldPath in userFiles && oldPath !== target.path) delete userFiles[oldPath]
        cur.id = target.path
        cur.path = target.path
        cur.title = target.title
        cur.doc = f.content
        cur.baseline = f.content
        activeTabId = cur.id
        lastWorkspaceTabId = cur.id
        userFiles[cur.path] = f.content
        persistUserFiles()
        if (disp.status === 'ready') {
          await disp.write(cur.path, f.content)
          void refreshFiles()
        }
        editorApi?.swapState(null, f.content)
        editorMountSeq++
        editorApi?.view()?.dispatch({ effects: setTypeInlaysEnabled.of(showInlays) })
        currentDoc = f.content
        outcome = null
        subject = null
        index = bufferIndex()
        persistTabs()
        void syncSyntax(f.content)
        void refreshScope()
        if (live && canAutoRun(f.content)) void execute(f.content, `checking ${preset.name}`)
      } else {
        await newWorkspaceTab({ name: f.name, doc: f.content, baseline: f.content, checkTypes: preset.settings?.checkTypes })
      }
      return
    }

    // Multi-file preset: write all files to workspace + VFS, never clobbering dirty tabs.
    let lastTab: Tab | undefined
    for (let i = 0; i < files.length; i++) {
      const f = files[i]
      const exactPath = `/lib/tests/${f.name}`
      const existing = tabs.find((t) => t.path === exactPath)
      if (existing && !isDirty(existing) && existing.kind === 'workspace') {
        existing.doc = f.content
        existing.baseline = f.content
        userFiles[existing.path] = f.content
        if (disp.status === 'ready') await disp.write(existing.path, f.content)
        lastTab = existing
      } else {
        lastTab = await newWorkspaceTab({
          name: f.name,
          doc: f.content,
          baseline: f.content,
          activate: false,
          checkTypes: preset.settings?.checkTypes
        })
      }
    }
    persistUserFiles()
    if (disp.status === 'ready') void refreshFiles()
    if (lastTab) activate(lastTab.id)
  }

  function saveCurrentAsPreset(name: string) {
    const wsTabs = tabs.filter((t) => t.kind === 'workspace')
    const sourceTabs = wsTabs.length > 0 ? wsTabs : [activeTab()]
    const preset: PlaygroundPreset = {
      id: `custom-${Date.now()}`,
      name,
      detail: `${sourceTabs.length} ${sourceTabs.length === 1 ? 'file' : 'files'}${checkTypes ? ' · typed' : ''}`,
      group: 'custom',
      files: sourceTabs.map((t) => ({ name: t.title, content: t.id === activeTabId ? (editorApi?.getDoc() ?? t.doc) : t.doc })),
      settings: { checkTypes, live, syntaxView }
    }
    customPresets = [preset, ...customPresets]
    saveCustomPresets(customPresets)
    activePresetId = preset.id
    toast(`Saved preset “${name}”`)
  }

  function deleteCustomPreset(id: string) {
    customPresets = customPresets.filter((p) => p.id !== id)
    saveCustomPresets(customPresets)
    if (defaultPresetId === id) {
      defaultPresetId = DEFAULT_PRESET_ID
      saveDefaultPresetId(defaultPresetId)
    }
    toast('Deleted preset')
  }

  function setDefaultPreset(id: string) {
    defaultPresetId = id
    saveDefaultPresetId(id)
    const p = allPresets.find((x) => x.id === id)
    if (p) toast(`“${p.name}” set as default for new tabs`)
  }

  // ---- guided curriculum ----------------------------------------------------
  function persistCompleted() {
    try {
      localStorage.setItem(LS_DONE, JSON.stringify([...completedLessons]))
    } catch {}
  }
  function persistLessonDocs() {
    try {
      localStorage.setItem(LS_LESSON_DOCS, JSON.stringify(lessonDocs))
    } catch {}
  }
  function persistVerify() {
    try {
      localStorage.setItem(LS_VERIFY, checkTypes ? '1' : '0')
    } catch {}
  }
  function setCheckTypes(v: boolean) {
    checkTypes = v
    persistVerify()
    outcome = null
    const doc = editorApi?.getDoc() ?? currentDoc
    if (canAutoRun(doc)) void execute(doc, v ? 'typechecking' : 'running')
  }

  function setShowInlays(v: boolean, save = true) {
    showInlays = v
    if (save)
      try {
        localStorage.setItem(LS_INLAYS, v ? '1' : '0')
      } catch {}
    editorApi?.view()?.dispatch({ effects: setTypeInlaysEnabled.of(v) })
  }

  function openScreenshot() {
    shotCode = editorApi?.getDoc() ?? currentDoc
    shotOpen = true
  }

  function findLineMatching(text: string, needle: string): number | null {
    const lines = text.split('\n')
    for (let i = 0; i < lines.length; i++) {
      if (lines[i].includes(needle)) return i + 1
    }
    return null
  }

  function watchTarget(w: LessonWatch) {
    if ('expr' in w.target) {
      inspectExpr(w.target.expr)
      if (narrow) pane = 'tree'
      return
    }
    const doc = editorApi?.getDoc() ?? currentDoc
    const line = findLineMatching(doc, w.target.lineMatch)
    if (line != null) {
      pinned = false
      goto(line)
      setTimeout(updateSubject, 80)
      if (narrow) pane = 'tree'
    }
  }

  let pendingFocusMatch: string | null = null
  function loadLesson(id: string, opts?: { source?: string; breakIt?: boolean; reset?: boolean }) {
    const l = lessonById(id)
    if (!l) return
    activeLessonId = l.id
    breakMode = opts?.breakIt ?? false
    checkTypes = l.verifyTypes
    persistVerify()
    const explicitSrc = opts?.source ?? (breakMode && l.breakIt ? l.breakIt.snippet : opts?.reset ? l.starter : undefined)
    const src = explicitSrc ?? lessonDocs[l.id] ?? l.starter
    const tabId = `lesson:${l.id}`
    const title = `lesson-${l.number}.disp`
    const path = `/lib/tests/lesson-${l.number}.disp`
    let tab = tabs.find((t) => t.id === tabId)
    if (!tab) {
      tab = {
        id: tabId,
        title,
        path,
        doc: src,
        baseline: l.starter,
        kind: 'lesson',
        lessonId: l.id
      }
      tabs.push(tab)
    } else if (explicitSrc != null) {
      tab.doc = src
      if (opts?.reset) {
        delete lessonDocs[l.id]
        persistLessonDocs()
      }
      tabStates.delete(tabId)
    }
    if (activeTabId !== tabId) {
      activate(tabId)
    } else if (explicitSrc != null) {
      editorApi?.swapState(null, src)
      editorMountSeq++
      editorApi?.view()?.dispatch({ effects: setTypeInlaysEnabled.of(showInlays) })
      currentDoc = src
      outcome = null
      subject = null
      index = bufferIndex()
      void syncSyntax(src)
      void refreshScope()
      if (live && canAutoRun(src)) void execute(src, l.verifyTypes ? 'checking lesson' : 'running lesson')
    }
    pinned = false
    try {
      localStorage.setItem(LS_LESSON, l.id)
    } catch {}
    const firstWatch = !breakMode ? l.watches[0] : undefined
    pendingFocusMatch = firstWatch && 'lineMatch' in firstWatch.target ? firstWatch.target.lineMatch : null
  }

  const activeLessonIdx = $derived(lessons.findIndex((l) => l.id === activeLesson.id))
  const hasPrevLesson = $derived(activeLessonIdx > 0)
  const hasNextLesson = $derived(activeLessonIdx >= 0 && activeLessonIdx < lessons.length - 1)
  const nextLessonLabel = $derived.by(() => {
    const nxt = lessons[activeLessonIdx + 1]
    if (!nxt) return 'Done'
    if (nxt.track !== activeLesson.track) return 'Start Track 2: Type Theory'
    return `Next: ${nxt.number}. ${nxt.title}`
  })
  function prevLesson() {
    if (hasPrevLesson) loadLesson(lessons[activeLessonIdx - 1].id)
  }
  function nextLesson() {
    if (hasNextLesson) loadLesson(lessons[activeLessonIdx + 1].id)
  }

  const isOnActiveLessonTab = $derived(activeTab().kind === 'lesson' && activeTab().lessonId === activeLesson.id)

  const goalMet = $derived.by(() => {
    if (breakMode || !isOnActiveLessonTab || !outcome || outcome.error || !outcome.ok) return false
    if (activeLesson.verifyTypes && outcome.typeChecked !== true) return false
    const g = activeLesson.goal
    if (g.minTests && passCount < g.minTests) return false
    if (g.requireDefs && !g.requireDefs.every((name) => outcome!.defs.some((d) => d.name === name))) return false
    return true
  })

  const breakTriggered = $derived.by(() => {
    if (!breakMode || !isOnActiveLessonTab || !activeLesson.breakIt || !outcome) return false
    const k = activeLesson.breakIt.expectKind
    if (k === 'type-error') return !!outcome.error && (outcome.typeChecked === false || (outcome.typeErrors?.length ?? 0) > 0)
    if (k === 'error') return !!outcome.error
    return failCount > 0
  })

  $effect(() => {
    if (goalMet && !completedLessons.has(activeLesson.id)) {
      const next = new Set(completedLessons)
      next.add(activeLesson.id)
      completedLessons = next
      persistCompleted()
    }
  })

  $effect(() => {
    if (outcome && pendingFocusMatch) {
      const needle = pendingFocusMatch
      pendingFocusMatch = null
      const line = findLineMatching(editorApi?.getDoc() ?? currentDoc, needle)
      if (line != null) {
        goto(line)
        setTimeout(updateSubject, 60)
      }
    }
  })

  async function share(currentOnly = false) {
    const doc = editorApi?.getDoc() ?? currentDoc
    const url = new URL(location.pathname, location.origin)
    url.searchParams.set('syntax', syntaxView)
    url.searchParams.set('verify', checkTypes ? '1' : '0')
    try {
      url.hash = currentOnly
        ? await encodeShared(doc)
        : await encodeWorkspace(sharedFiles(activeTab().path, doc, userFiles))
      history.replaceState(history.state, '', url)
    } catch (e) {
      toast(`Could not share this code. ${e instanceof Error ? e.message : e}`, 'warn',
        currentOnly ? undefined : { label: 'Share current file only', run: () => void share(true) })
      return
    }
    try {
      await navigator.clipboard.writeText(location.href)
      toast('Link copied. The code travels in the URL.')
    } catch {
      toast('Link ready in the address bar.')
    }
  }

  // ---- the inspector's subject ----------------------------------------------
  let subject = $state.raw<Subject | null>(null)
  let pinned = $state(false)
  let glow = $state<string | null>(null)
  let cursorLine = $state(1)
  let cursorCol = $state(1)
  let cursorTimer: ReturnType<typeof setTimeout> | undefined

  function onCursor(v: EditorView) {
    const head = v.state.selection.main.head
    const line = v.state.doc.lineAt(head)
    cursorLine = line.number
    cursorCol = head - line.from + 1
    if (selectedErrorId) {
      const sel = inspectorErrors.find((e) => e.id === selectedErrorId)
      if (!sel || sel.line !== line.number) selectedErrorId = null
    }
    clearTimeout(cursorTimer)
    cursorTimer = setTimeout(updateSubject, 70)
  }

  function balanced(text: string): boolean {
    const stack: string[] = []
    const closes: Record<string, string> = { ')': '(', '}': '{', ']': '[' }
    for (const c of text.replace(/"[^"]*"/g, '')) {
      if (c === '(' || c === '{' || c === '[') stack.push(c)
      else if (closes[c] && stack.pop() !== closes[c]) return false
    }
    return stack.length === 0
  }

  function exprSubject(expr: string): Subject {
    return { key: `expr:${expr}`, kind: 'expr', title: expr, term: { expr } }
  }

  function updateSubject() {
    const v = editorApi?.view()
    if (!v) return
    const sel = v.state.selection.main
    const w = v.state.wordAt(sel.head)
    glow = w && sel.empty ? v.state.sliceDoc(w.from, w.to) : null
    if (pinned) return
    if (!sel.empty) {
      const text = v.state.sliceDoc(sel.from, sel.to).trim()
      // an expression, not a run of items or prose in a comment
      if (text && text.length < 500 && balanced(text) && !/^\/\//.test(text) && !/(^|\n)\s*[\w']+\s*:=/.test(text) && !/^\s*test\b/.test(text)) {
        const s = exprSubject(text)
        if (s.key !== subject?.key) setSubject(s)
      }
      return
    }
    const out = outcome
    if (!out) return
    const n = cursorLine
    const inRange = (a?: number, b?: number) => a != null && n >= a && n <= (b ?? a)
    const test = out.tests.find((t) => inRange(t.line, t.endLine))
    if (test) {
      const src = v.state.doc.line(Math.min(test.line!, v.state.doc.lines)).text.replace(/\s*\/\/.*$/, '')
      setSubject({
        key: `test:${test.line}:${test.lhsH}:${test.rhsH}`,
        kind: 'test',
        title: src,
        line: test.line,
        endLine: test.endLine,
        lhsH: test.lhsH,
        rhsH: test.rhsH,
        pass: test.pass,
        term: { path: activeTab().path, text: v.state.doc.toString(), line: test.line, side: 'lhs', value: test.lhsH }
      })
      return
    }
    const def = out.defs.find((d) => inRange(d.line, d.endLine))
    if (def && def.h != null) {
      setSubject({
        key: `def:${def.name}:${def.line}:${def.h}`,
        kind: 'def',
        title: def.name,
        line: def.line,
        endLine: def.endLine,
        h: def.h,
        term: { path: activeTab().path, text: v.state.doc.toString(), line: def.line, value: def.h }
      })
    }
  }

  /// A run may have renamed, changed or removed what's being inspected.
  function refreshSubject(out: RunOutcome) {
    const s = subject
    if (!s || pinned || s.kind === 'expr') return
    const v = editorApi?.view()
    if (!v) return
    if (s.kind === 'def') {
      const d = out.defs.find((x) => x.name === s.title)
      if (d?.h == null) {
        subject = null
        v.dispatch({ effects: setSubjectLines.of(null) })
      } else
        setSubject({ ...s, key: `def:${d.name}:${d.line}:${d.h}`, line: d.line, endLine: d.endLine, h: d.h, term: { ...s.term, text: v.state.doc.toString(), line: d.line, value: d.h } })
    } else if (!out.tests.some((t) => t.line === s.line)) {
      subject = null
      v.dispatch({ effects: setSubjectLines.of(null) })
    }
  }

  function setSubject(s: Subject) {
    if (s.key === subject?.key) return
    subject = s
    editorApi?.view().dispatch({ effects: setSubjectLines.of(s.line ? { from: s.line, to: s.endLine ?? s.line } : null) })
  }

  const paramsOf = (name: string): string[] | undefined =>
    bufferIndex().defs.findLast((d) => d.name === name)?.params ?? scopeItems.find((s) => s.name === name)?.params

  /// The first test that calls this definition shows it working.
  function suggestRun(s: Subject): string | null {
    if (s.kind !== 'def') return null
    const re = new RegExp(`^test\\s+(${s.title.replace(/'/g, "\\'")}\\([^=]*?)\\s*=(?!>)`)
    for (const t of bufferIndex().tests) {
      const m = re.exec(t.text)
      if (m) return m[1]
    }
    return null
  }

  function togglePin() {
    pinned = !pinned
    if (!pinned) updateSubject()
  }
  function inspectExpr(expr: string) {
    pinned = true
    setSubject(exprSubject(expr))
  }
  function onTreeGlow(name: string | null) {
    editorApi?.view().dispatch({ effects: setGlowName.of(name) })
  }

  // ---- the outline ----------------------------------------------------------
  const outline = $derived.by<OutlineRow[]>(() => {
    const rows: OutlineRow[] = []
    const costs = new Map((outcome?.costs ?? []).map((c) => [c.line, c.steps]))
    let max = 1
    for (const c of costs.values()) if (c > max) max = c
    const frac = (c: number) => (c > 0 ? Math.log1p(c) / Math.log1p(max) : 0)
    const byLine = new Map((outcome?.defs ?? []).map((d) => [d.line, d]))
    for (const d of index.defs) {
      if (d.of) continue
      const run = byLine.get(d.line)
      const c = costs.get(d.line) ?? 0
      const pretty = run?.pretty
      rows.push({
        line: d.line,
        endLine: d.endLine,
        kind: d.decor === 'let' ? 'let' : 'def',
        name: d.name,
        value: pretty && pretty.length < 40 && !d.params?.length ? pretty : undefined,
        cost: c,
        costFrac: frac(c),
        params: d.params
      })
    }
    const testByLine = new Map((outcome?.tests ?? []).map((t) => [t.line, t]))
    for (const t of index.tests) {
      const run = testByLine.get(t.line)
      const c = costs.get(t.line) ?? 0
      rows.push({
        line: t.line,
        endLine: t.endLine,
        kind: 'test',
        name: t.text.replace(/^test\s+/, ''),
        pass: run?.pass,
        cost: c,
        costFrac: frac(c)
      })
    }
    return rows.sort((a, b) => a.line - b.line)
  })
  const openTabPaths = $derived(new Set(tabs.map((t) => t.path)))

  // ---- layout ---------------------------------------------------------------
  let sideOpen = $state(true)
  let guideOpen = $state(false)
  let sideTab = $state<SidebarTab>('files')
  let inspOpen = $state(true)
  let sideW = $state(288)
  let inspW = $state(0.4)
  // narrow screens show one pane at a time
  let pane = $state<'code' | 'tree' | 'side'>('code')
  const singlePane = new MediaQuery('(width < 820px)')
  let toolsOpen = $state(false)
  let toolbox: HTMLDivElement
  function closeToolsOutside(e: Event) {
    if (toolsOpen && e.target instanceof Node && !toolbox.contains(e.target)) toolsOpen = false
  }

  function persistLayout() {
    try {
      localStorage.setItem(LS_LAYOUT, JSON.stringify({ sideOpen, guideOpen, sideW, inspOpen, inspW, sideTab }))
    } catch {}
  }
  function openGuideMode(lessonId?: string) {
    guideOpen = true
    welcomed = true
    try {
      localStorage.setItem(LS_WELCOME, '1')
    } catch {}
    if (narrow) pane = 'side'
    else sideOpen = true
    persistLayout()
    loadLesson(lessonId ?? activeLessonId)
  }
  function closeGuideMode() {
    guideOpen = false
    persistLayout()
    // If we're on a lesson tab and a workspace tab exists, return focus to workspace without losing the lesson tab
    if (activeTab().kind === 'lesson') {
      const ws = tabs.find((t) => t.id === lastWorkspaceTabId) ?? tabs.find((t) => t.kind === 'workspace')
      if (ws) activate(ws.id)
    }
  }
  function toggleGuide() {
    if (guideOpen) closeGuideMode()
    else openGuideMode()
  }
  function dismissWelcome() {
    welcomed = true
    try {
      localStorage.setItem(LS_WELCOME, '1')
    } catch {}
  }

  let shell = $state<HTMLDivElement>()
  function drag(which: 'side' | 'insp', e: PointerEvent) {
    e.preventDefault()
    const el = e.currentTarget as HTMLElement
    el.setPointerCapture(e.pointerId)
    const move = (ev: PointerEvent) => {
      const r = shell!.getBoundingClientRect()
      if (which === 'side') sideW = Math.max(150, Math.min(460, ev.clientX - r.left))
      else inspW = Math.max(0.2, Math.min(0.75, (r.right - ev.clientX) / r.width))
    }
    const up = () => {
      el.removeEventListener('pointermove', move)
      el.removeEventListener('pointerup', up)
      persistLayout()
    }
    el.addEventListener('pointermove', move)
    el.addEventListener('pointerup', up)
  }

  // ---- the palette's contents -----------------------------------------------
  const mod = typeof navigator !== 'undefined' && /Mac|iPhone|iPad/.test(navigator.platform) ? '⌘' : 'Ctrl+'
  function commands(): PaletteItem[] {
    return [
      { id: 'run', title: 'Run file', hint: `${mod}Enter`, run: runFile },
      { id: 'cursor', title: 'Run to cursor', hint: 'Shift+Enter', run: runToCursor },
      { id: 'newtab', title: 'New workspace tab', detail: 'opens from your default preset without overwriting current tabs', run: () => void newWorkspaceTab() },
      { id: 'guide', title: guideOpen ? 'Close interactive Guide' : 'Open interactive Guide', detail: 'lessons run in isolated tabs', run: toggleGuide },
      { id: 'live', title: live ? 'Turn off live checking' : 'Turn on live checking', run: () => setLive(!live) },
      { id: 'inlays', title: showInlays ? 'Hide inline type hints' : 'Show inline type hints', detail: 'inferred parameter and match-binder types', run: () => setShowInlays(!showInlays) },
      { id: 'types', title: checkTypes ? 'Turn off module typechecking' : 'Turn on module typechecking', detail: 'verify `:` annotations via the kernel', run: () => setCheckTypes(!checkTypes) },
      ...SYNTAX_VIEWS.map((v) => ({
        id: `view-${v.id}`,
        title: `View: ${v.label}`,
        detail: `${v.group === 'dialect' ? 'Disp dialect' : 'Familiar skin'} · ${v.summary}`,
        run: () => setSyntaxView(v.id)
      })),
      { id: 'shot', title: 'Export screenshot…', detail: 'render this file as a styled PNG card', run: openScreenshot },
      { id: 'share', title: 'Copy a share link', detail: 'the code travels in the URL', run: () => void share() },
      { id: 'side', title: sideOpen ? 'Hide the sidebar' : 'Show the sidebar', hint: `${mod}B`, run: () => toggleSide() },
      { id: 'insp', title: inspOpen ? 'Hide the tree view' : 'Show the tree view', hint: `${mod}J`, run: () => toggleInsp() },
      { id: 'fullscreen', title: playgroundChrome.fullscreen ? 'Exit fullscreen (show site header)' : 'Fullscreen (hide site header)', hint: `${mod}Shift+F`, run: () => toggleFullscreen() },
      { id: 'pin', title: pinned ? 'Tree view: follow the cursor' : 'Tree view: stay on this one', run: togglePin },
      { id: 'rename', title: 'Rename the name under the cursor', hint: 'F2', run: startRename },
      { id: 'def', title: 'Go to definition', hint: 'F12', run: () => {
        const v = editorApi?.view()
        const w = v?.state.wordAt(v.state.selection.main.head)
        if (v && w) void jumpDef(v.state.sliceDoc(w.from, w.to))
      } },
      { id: 'back', title: 'Go back', hint: 'Alt+←', run: navBack },
      { id: 'problem', title: 'Next problem', hint: 'F8', run: nextProblem },
      { id: 'reset', title: 'Reset the session', detail: 'a fresh arena', run: () => void resetSession() },
      { id: 'kernel', title: 'Verify the kernel from source', detail: 'about a minute of the type system checking itself', run: () => void verifyKernel() },
      { id: 'about', title: 'About this playground', run: () => (aboutOpen = true) }
    ]
  }
  function fuzzy(q: string, s: string): number {
    if (!q) return 1
    const t = s.toLowerCase()
    const i = t.indexOf(q)
    if (i >= 0) return 1000 - i - t.length * 0.01
    let at = 0
    let score = 0
    for (const ch of q) {
      const f = t.indexOf(ch, at)
      if (f < 0) return 0
      score += f === at ? 3 : 1
      at = f + 1
    }
    return score
  }
  function rank(q: string, items: PaletteItem[]): PaletteItem[] {
    return items
      .map((it) => ({ it, s: fuzzy(q, it.title) + 0.3 * fuzzy(q, it.detail ?? '') }))
      .filter((x) => x.s > 0)
      .sort((a, b) => b.s - a.s)
      .map((x) => x.it)
  }
  function paletteSearch(raw: string): PaletteItem[] {
    if (raw.startsWith('@')) {
      const q = raw.slice(1).trim().toLowerCase()
      const own = bufferIndex().defs.map((d) => ({ id: `d${d.line}`, title: d.name, detail: `line ${d.line}`, run: () => goto(d.line) }))
      const ext = scopeItems.map((s) => ({ id: `s${s.path}:${s.name}`, title: s.name, detail: shortPath(s.path), run: () => void openFile(s.path, { line: s.line }) }))
      return rank(q, [...own, ...ext])
    }
    const q = raw.trim().toLowerCase()
    const files = (filePaths ?? []).map((p) => ({ id: p, title: p.split('/').pop() ?? p, detail: shortPath(p), run: () => void openFile(p) }))
    const guideItems = lessons.map((l) => ({
      id: `lesson:${l.id}`,
      title: `${l.track === 'trees' ? 'Track 1' : 'Track 2'} · ${l.number}. ${l.title}`,
      detail: 'guide lesson',
      run: () => openGuideMode(l.id)
    }))
    const presetItems = allPresets.map((p) => ({
      id: `preset:${p.id}`,
      title: p.name,
      detail: p.detail ?? p.group,
      run: () => void applyPreset(p)
    }))
    return rank(q, paletteFilesFirst ? [...files, ...presetItems, ...guideItems, ...commands()] : [...commands(), ...presetItems, ...guideItems, ...files])
  }
  // on a narrow screen these switch the one pane shown instead
  function toggleSide() {
    if (narrow) return void (pane = pane === 'side' ? 'code' : 'side')
    sideOpen = !sideOpen
    persistLayout()
  }
  function toggleInsp() {
    if (narrow) return void (pane = pane === 'tree' ? 'code' : 'tree')
    inspOpen = !inspOpen
    persistLayout()
  }
  function setFullscreen(v: boolean) {
    playgroundChrome.set(v)
    try {
      localStorage.setItem(LS_FULLSCREEN, v ? '1' : '0')
    } catch {}
  }
  function toggleFullscreen() {
    setFullscreen(!playgroundChrome.fullscreen)
  }

  function onWindowKey(e: KeyboardEvent) {
    if (e.key === 'Escape' && toolsOpen) {
      toolsOpen = false
      toolbox.querySelector<HTMLButtonElement>('.more')?.focus()
      return
    }
    const m = e.ctrlKey || e.metaKey
    if (m && !e.altKey) {
      const k = e.key.toLowerCase()
      if (k === 'k' || (k === 'p' && e.shiftKey)) {
        e.preventDefault()
        openPalette('')
      } else if (k === 'p') {
        e.preventDefault()
        openPalette('', true)
      } else if (k === 'o' && e.shiftKey) {
        e.preventDefault()
        openPalette('@')
      } else if (k === 'f' && e.shiftKey) {
        e.preventDefault()
        toggleFullscreen()
      } else if (k === 'b') {
        e.preventDefault()
        toggleSide()
      } else if (k === 'j') {
        e.preventDefault()
        toggleInsp()
      }
    }
    if ((e.key === 'w' || e.key === 'W') && !e.shiftKey && (e.ctrlKey || e.metaKey || e.altKey)) {
      e.preventDefault()
      closeTab(activeTab().id)
    }
  }

  // ---- persistence and boot -------------------------------------------------
  function persistTabs() {
    try {
      const wsTabs = tabs
        .filter((t) => t.kind === 'workspace')
        .map((t) => ({ id: t.id, title: t.title, path: t.path, doc: t.doc, baseline: t.baseline }))
      localStorage.setItem(LS_WS_TABS, JSON.stringify(wsTabs))
      localStorage.setItem(LS_ACTIVE_TAB, activeTabId)
      localStorage.setItem(LS_TABS, JSON.stringify(tabs.filter((t) => t.kind === 'lib').map((t) => t.path)))
    } catch {}
  }
  let aboutOpen = $state(false)
  function dismissAbout() {
    aboutOpen = false
    dismissWelcome()
  }

  onMount(() => {
    disp.onItem = onItem
    let cancelVtWait: (() => void) | undefined
    void (async () => {
      try {
        live = localStorage.getItem(LS_LIVE) !== '0'
        aboutOpen = false
        welcomed = localStorage.getItem(LS_WELCOME) === '1'
        customPresets = loadCustomPresets()
        defaultPresetId = loadDefaultPresetId()
        userFiles = JSON.parse(localStorage.getItem(LS_USER) ?? '{}') as Record<string, string>
        const savedLessonDocs = JSON.parse(localStorage.getItem(LS_LESSON_DOCS) ?? '{}') as Record<string, string>
        if (savedLessonDocs && typeof savedLessonDocs === 'object') lessonDocs = savedLessonDocs
        const done = JSON.parse(localStorage.getItem(LS_DONE) ?? '[]') as string[]
        if (Array.isArray(done)) completedLessons = new Set(done)
        const savedLesson = localStorage.getItem(LS_LESSON)
        if (savedLesson && lessonById(savedLesson)) activeLessonId = savedLesson
        const savedVerify = localStorage.getItem(LS_VERIFY)
        if (savedVerify != null) checkTypes = savedVerify === '1'
        const savedInlays = localStorage.getItem(LS_INLAYS)
        if (savedInlays != null) setShowInlays(savedInlays !== '0', false)
        const savedView = localStorage.getItem(LS_SYNTAX_VIEW) as SyntaxViewId | null
        if (savedView && SYNTAX_VIEWS.some((v) => v.id === savedView)) syntaxView = savedView
        const savedFs = localStorage.getItem(LS_FULLSCREEN)
        if (savedFs === '1') playgroundChrome.set(true)
        const l = JSON.parse(localStorage.getItem(LS_LAYOUT) ?? '{}')
        sideOpen = l.sideOpen ?? true
        guideOpen = l.guideOpen ?? false
        sideW = l.sideW ?? 288
        inspOpen = l.inspOpen ?? true
        inspW = l.inspW ?? 0.4
        const rawTab = l.sideTab as string | undefined
        sideTab = rawTab === 'files' || rawTab === 'outline' || rawTab === 'presets' ? rawTab : 'files'
      } catch {}

      // Restore persisted workspace tabs first (or seed a clean default workspace tab)
      let restoredWorkspace = false
      try {
        const rawWs = localStorage.getItem(LS_WS_TABS)
        if (rawWs) {
          const parsed = JSON.parse(rawWs) as Array<{ id: string; title: string; path: string; doc: string; baseline?: string }>
          if (Array.isArray(parsed) && parsed.length > 0) {
            tabs = parsed.map((t) => ({
              id: t.id,
              title: t.title,
              path: t.path,
              doc: t.doc,
              baseline: t.baseline ?? t.doc,
              kind: 'workspace' as const
            }))
            const savedActive = localStorage.getItem(LS_ACTIVE_TAB)
            const match = savedActive ? tabs.find((t) => t.id === savedActive) : undefined
            activeTabId = match ? match.id : tabs[0].id
            lastWorkspaceTabId = activeTabId
            currentDoc = activeTab().doc
            editorApi?.swapState(null, currentDoc)
            editorMountSeq++
            restoredWorkspace = true
          }
        }
      } catch {}

      if (!restoredWorkspace) {
        // Backward-compat: migrate any custom edits from legacy LS_DOC unless it was an unmodified old starter
        let migratedDoc: string | null = null
        try {
          const legacy = localStorage.getItem(LS_DOC)
          const isOldStarter = legacy != null && (lessons.some((l) => l.starter === legacy) || examples.some((e) => e.source === legacy))
          if (legacy && !isOldStarter) migratedDoc = legacy
        } catch {}
        const starter = defaultStarterDoc()
        const doc = migratedDoc ?? starter.content
        const base = migratedDoc != null ? '' : starter.content
        tabs = [
          {
            id: DEFAULT_WS_PATH,
            title: starter.name,
            path: DEFAULT_WS_PATH,
            doc,
            baseline: base,
            kind: 'workspace'
          }
        ]
        activeTabId = DEFAULT_WS_PATH
        lastWorkspaceTabId = DEFAULT_WS_PATH
        if (migratedDoc == null && starter.checkTypes != null) checkTypes = starter.checkTypes
        currentDoc = doc
        editorApi?.swapState(null, doc)
        editorMountSeq++
        userFiles[DEFAULT_WS_PATH] = doc
      }

      // Handle explicit URL deep links (share hash, ?lesson=, ?example=) without clobbering dirty workspace tabs!
      const hash = location.hash.slice(1)
      let deepLinked = false
      if (hash.startsWith('wc') || hash.startsWith('wr')) {
        const group = await decodeWorkspace(hash, userFiles)
        if (group) {
          for (const [path, doc] of group) {
            userFiles[path] = doc
            if (!tabs.some(t => t.path === path)) {
              tabs.push({ id: path, title: path.split('/').pop()!, path, doc, baseline: doc, kind: 'workspace' })
            }
          }
          activeTabId = lastWorkspaceTabId = group[0][0]
          currentDoc = group[0][1]
          editorApi?.swapState(null, currentDoc)
          editorMountSeq++
          persistUserFiles()
          persistTabs()
          deepLinked = true
        } else toast('Invalid shared workspace link.', 'warn')
      } else if (isSharedHash(hash)) {
        const doc = await decodeShared(hash)
        if (doc != null) {
          const cur = activeTab()
          if (cur?.path === DEFAULT_WS_PATH && !isDirty(cur)) {
            cur.doc = doc
            cur.baseline = doc
            userFiles[cur.path] = doc
            persistUserFiles()
            persistTabs()
            currentDoc = doc
            editorApi?.swapState(null, doc)
            editorMountSeq++
          } else {
            await newWorkspaceTab({ name: 'shared.disp', doc, baseline: doc })
          }
          deepLinked = true
        }
      }
      const params = new URLSearchParams(location.search)
      if (deepLinked) guideOpen = false
      const requestedView = SYNTAX_VIEWS.find(v => v.id === params.get('syntax'))
      if (requestedView) syntaxView = requestedView.id
      const wantedLesson = params.get('lesson')
      if (!deepLinked && wantedLesson && lessonById(wantedLesson)) {
        openGuideMode(wantedLesson)
        deepLinked = true
      }
      const wanted = params.get('example')
      const preset = wanted && allPresets.find(p => p.group === 'example' && p.id === `ex-${wanted}`)
      if (!deepLinked && preset) {
        guideOpen = false
        sideTab = 'outline'
        persistLayout()
        await applyPreset(preset)
        deepLinked = true
      }
      const verify = params.get('verify')
      if (verify === '1' || verify === '0') checkTypes = verify === '1'
      if (!deepLinked && guideOpen) {
        // User left Guide open on last visit — restore their lesson tab alongside workspace tabs
        loadLesson(activeLessonId)
      }

      index = bufferIndex()
      const startSurfaces = async () => {
        surfacesReady = true
        try {
          await disp.init()
        } catch {
          return
        }
        await restoreUserFiles()
        workspaceReady = true
        void refreshFiles()
        void refreshScope()
        try {
          const saved = JSON.parse(localStorage.getItem(LS_TABS) ?? '[]') as string[]
          for (const p of saved) {
            if (tabs.some((t) => t.path === p)) continue
            const text = await disp.read(p)
            if (text != null) tabs.push({ id: p, title: p.split('/').pop() ?? p, path: p, doc: text, baseline: text, kind: 'lib' })
          }
        } catch {}
        const doc = editorApi?.getDoc() ?? currentDoc
        await syncSyntax(doc)
        if (syntaxView !== 'disp') {
          preloadScrubEngines()
        } else {
          // Defer lens/skin bundles until after first check settles (hover/focus also warms them).
          const scheduleIdle =
            typeof window !== 'undefined' && 'requestIdleCallback' in window
              ? (window as Window & { requestIdleCallback: (cb: () => void, opts?: { timeout: number }) => number }).requestIdleCallback
              : (cb: () => void) => window.setTimeout(cb, 2000)
          scheduleIdle(() => preloadScrubEngines(), { timeout: 2500 })
        }
        if (live && canAutoRun(doc) && !busy && liveSynDiags === 0) void execute(doc, 'checking')
      }
      if (isInViewTransition()) {
        cancelVtWait = afterViewTransition(() => void startSurfaces())
      } else {
        void startSurfaces()
      }
    })()
    return () => {
      if (disp.onItem === onItem) disp.onItem = null
      workspaceReady = false
      runSeq++
      cancelVtWait?.()
      clearTimeout(editTimer)
      clearTimeout(indexTimer)
      clearTimeout(cursorTimer)
      scrubOverlay?.destroy()
      scrubOverlay = null
      cancelDispMorph?.()
      cancelDispMorph = null
      playgroundChrome.set(false)
    }
  })

  // ---- formatting -----------------------------------------------------------
  const fmtMs = (ms: number) => (ms >= 1000 ? (ms / 1000).toFixed(1) + 's' : ms.toFixed(0) + 'ms')
  const fmtSteps = (n: number) => (n >= 1e9 ? (n / 1e9).toFixed(1) + 'B' : n >= 1e6 ? (n / 1e6).toFixed(1) + 'M' : n >= 1e3 ? (n / 1e3).toFixed(1) + 'k' : String(n))
  const passCount = $derived(outcome?.tests.filter((t) => t.pass).length ?? 0)
  const failCount = $derived(outcome?.tests.filter((t) => !t.pass).length ?? 0)
  const inspectorErrors = $derived.by((): InspectorError[] => {
    if (liveSynDiagItems.length > 0) return liveSynDiagItems
    const out: InspectorError[] = []
    if (outcome?.typeErrors && outcome.typeErrors.length > 0) {
      for (let i = 0; i < outcome.typeErrors.length; i++) {
        const te = outcome.typeErrors[i]
        out.push({
          id: `type-${te.name}-${i}`,
          kind: 'type',
          title: `Type check rejected \`${te.name}\``,
          detail: te.reason ?? 'Value does not satisfy its declared type.',
          line: te.line,
          col: te.col,
          endCol: te.endCol
        })
      }
    } else if (outcome?.error) {
      out.push({
        id: 'runtime-error',
        kind: 'runtime',
        title: outcome.error,
        line: outcome.errorLine,
        col: outcome.errorCol,
        endCol: outcome.errorEndCol
      })
    }
    if (outcome?.tests && outcome.tests.length > 0) {
      for (let i = 0; i < outcome.tests.length; i++) {
        const t = outcome.tests[i]
        if (t.pass) continue
        out.push({
          id: `test-${i}-${t.line ?? 0}`,
          kind: 'test',
          ...explainFailure(t),
          test: t,
          line: t.line ?? t.endLine
        })
      }
    }
    return out
  })
  const cursorErrorId = $derived(inspectorErrors.find((e) => e.line === cursorLine)?.id ?? null)
  const activeErrorId = $derived.by(() => {
    if (hoveredErrorId && inspectorErrors.some((e) => e.id === hoveredErrorId)) return hoveredErrorId
    if (selectedErrorId && inspectorErrors.some((e) => e.id === selectedErrorId)) return selectedErrorId
    return cursorErrorId
  })
  const memPct = $derived(Math.min(100, (disp.memBytes / (4096 * 1024 * 1024)) * 100))
  const narrow = $derived(singlePane.current)
  const inspShowing = $derived(narrow ? pane === 'tree' : inspOpen)
  const inspSlideIdx = $derived(inspPanel === 'error' ? 0 : inspPanel === 'build' ? 1 : 2)

  // Keep CodeMirror's unified diagnostics (exact squiggles, inline Error-Lens hints, hover tooltips, active spotlight) synced.
  $effect(() => {
    void editorMountSeq
    const diags: EditorDiag[] = inspectorErrors
      .filter((e): e is InspectorError & { line: number } => e.line != null)
      .map((e) => ({
        id: e.id,
        kind: e.kind,
        title: e.title,
        detail: e.detail,
        line: e.line,
        col: e.col,
        endCol: e.endCol,
        from: e.from,
        to: e.to,
        expected: e.expected,
        found: e.found
      }))
    untrack(() => {
      const v = editorApi?.view()
      if (!v) return
      v.dispatch({ effects: setEditorDiags.of(diags) })
      if (selectedErrorId && !diags.some((d) => d.id === selectedErrorId)) selectedErrorId = null
      if (hoveredErrorId && !diags.some((d) => d.id === hoveredErrorId)) hoveredErrorId = null
    })
  })

  $effect(() => {
    void editorMountSeq
    const id = activeErrorId
    const pulse = errorPulse
    untrack(() => {
      const v = editorApi?.view()
      if (!v) return
      v.dispatch({ effects: setActiveDiag.of({ id, pulse }) })
    })
  })

  // Temporarily slide to Errors while errors exist, then slide right back to the user's tree tab once fixed.
  $effect(() => {
    const n = inspectorErrors.length
    untrack(() => {
      if (n > 0 && prevErrCount === 0) {
        if (inspPanel !== 'error') {
          autoErrorMode = true
          inspPanel = 'error'
        }
      } else if (n === 0 && prevErrCount > 0) {
        if (inspPanel === 'error' && autoErrorMode) {
          inspPanel = inspTreeTab
        }
        autoErrorMode = false
      }
      prevErrCount = n
    })
  })
</script>

<svelte:head>
  <title>Playground · disp</title>
</svelte:head>

<svelte:window
  onkeydown={onWindowKey}
  onfocusin={closeToolsOutside}
  onclick={(e) => {
    if (toolsOpen && e.target instanceof Element && e.target.closest('.bar :is(.ibtn, .triseg, .tab, .tab-add), .mobile-bar :is(.errors, .run, .stop)')) toolsOpen = false
  }}
  onpointerdown={(e) => {
    closeToolsOutside(e)
    if (aboutOpen && !(e.target as HTMLElement).closest('.about')) dismissAbout()
  }}
/>

<div class="pg" bind:this={shell} class:narrow data-pane={pane}>
  <h1 class="sr-only">Disp Playground</h1>
  <div class="toolbox" class:expanded={toolsOpen} bind:this={toolbox}>
    {#if narrow}
      <MobileToolbar file={activeTab().title} {busy} activity={progress?.current || progress?.label}
        {outcome} errors={inspectorErrors.length} run={runFile} {stop} reset={resetSession}
        showErrors={() => focusErrors()} bind:open={toolsOpen} />
    {/if}
  <div class="bar" id="play-tools">
    <button class="ibtn" class:on={narrow ? pane === 'side' : sideOpen} onclick={toggleSide} title="Sidebar ({mod}B)" aria-label="toggle sidebar" aria-pressed={sideOpen}>
      <svg viewBox="0 0 16 16" aria-hidden="true"><rect x="1.5" y="2.5" width="13" height="11" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.3" /><path d="M6 3v10" stroke="currentColor" stroke-width="1.3" /></svg>
    </button>
    <button class="ibtn guide-btn" class:on={guideOpen} onclick={toggleGuide} title={guideOpen ? 'Back to Workspace sidebar' : 'Open interactive Guide (lessons stay in isolated tabs)'} aria-pressed={guideOpen}>
      <svg viewBox="0 0 16 16" aria-hidden="true">
        <path d="M2.5 3.2c1.8-.6 3.7-.3 5.5.8 1.8-1.1 3.7-1.4 5.5-.8v9.4c-1.8-.6-3.7-.3-5.5.8-1.8-1.1-3.7-1.4-5.5-.8V3.2Z" fill="none" stroke="currentColor" stroke-width="1.3" stroke-linejoin="round" />
        <path d="M8 4v9.4" stroke="currentColor" stroke-width="1.2" />
      </svg>
      <span>Guide</span>
    </button>
    {#if narrow}
      <button class="ibtn word" onclick={() => openPalette('')}>Commands</button>
    {/if}
    <div class="tabs-wrap">
      <div class="tabs" role="tablist" aria-label="Open files">
        {#each tabs as tb (tb.id)}
          <div
            class="tab"
            class:active={tb.id === activeTabId}
            class:preview={tb.preview}
            class:lesson={tb.kind === 'lesson'}
            role="tab"
            aria-selected={tb.id === activeTabId}
            tabindex="0"
            title={tb.kind === 'lesson' ? `Interactive Guide lesson (${tb.title})` : tb.path}
            onclick={() => tb.id !== activeTabId && activate(tb.id)}
            ondblclick={() => (tb.preview = false)}
            onkeydown={(e) => e.key === 'Enter' && tb.id !== activeTabId && activate(tb.id)}
          >
            {#if tb.kind === 'lesson'}<span class="tab-badge" aria-hidden="true">G</span>{/if}
            <span>{tb.title}</span>
            {#if isDirty(tb)}<span class="dirty" title="Edited — will never be overwritten">●</span>{/if}
            <button class="x" onclick={(e) => { e.stopPropagation(); closeTab(tb.id) }} aria-label="close {tb.title}">×</button>
          </div>
        {/each}
      </div>
      <button class="tab-add" onclick={() => void newWorkspaceTab()} title="New workspace tab (uses your default preset)" aria-label="new tab">+</button>
    </div>
    <div class="status">
      <span class="state" class:busy class:dead={disp.status === 'dead'} class:bad={liveSynDiags > 0 || !!outcome?.error || failCount > 0}><i></i></span>
      {#if busy && progress}
        <Elapsed />
        <span class="prog" title={progress.label}>{progress.label}…{#if progress.count} · {progress.count} done · {progress.current}{/if}</span>
      {:else if busy}
        <span class="dim">{progress?.label ?? 'running'}…</span>
      {:else if disp.status === 'dead'}
        <span class="bad">Engine crashed.</span>
        <button class="stlink" onclick={() => void resetSession()}>Reset</button>
      {:else if disp.status === 'cold' || disp.status === 'booting' || disp.status === 'restoring-kernel'}
        <span class="dim">Starting…</span>
      {:else if liveSynDiags > 0}
        <button class="stlink bad" onclick={() => focusErrors(liveSynDiagItems[0]?.line)} title="Instant cross-syntax analyzer diagnostics ({liveSynMs.toFixed(1)}ms)">{liveSynDiags} syntax {liveSynDiags === 1 ? 'error' : 'errors'}</button>
      {:else if outcome?.error}
        <button class="stlink bad" onclick={() => focusErrors(outcome?.errorLine)} title={outcome.error}>{outcome.errorLine ? `Error L${outcome.errorLine}` : 'Error'}</button>
      {:else if outcome}
        <span class="dim">{fmtMs(outcome.elapsedMs)}</span>
      {:else}
        <span class="dim">Ready</span>
      {/if}
      {#if outcome}
        <span class="sep stat-extra">·</span><span class="dim stat-extra">{outcome.defs.length} defs</span>
        {#if outcome.tests.length > 0}
          <span class="sep">·</span>
          <button class="stlink" class:quiet={failCount === 0} onclick={nextProblem} title="Next problem (F8)">
            <span class="good">✓ {passCount}</span>{#if failCount > 0}&nbsp;<span class="bad">✗ {failCount}</span>{/if}
          </button>
        {/if}
        {#if !outcome.error}
          <span class="sep">·</span>
          {#if outcome.typeChecked}
            <span class="good" title="All top-level type annotations passed the kernel">✓ types verified</span>
          {:else}
            <span title="Top-level annotations were not checked">types unchecked</span>
          {/if}
        {/if}
        {#if outcome.steps > 0}<span class="sep stat-extra">·</span><span class="dim stat-extra" title="Evaluator steps this run">{fmtSteps(outcome.steps)} {outcome.steps === 1 ? 'step' : 'steps'}</span>{/if}
      {/if}
      {#if activeSyntaxId !== 'disp' && liveSynDiags === 0}
        <span class="sep">·</span>
        <span class="good" title="Instant cross-syntax Syn analyzer ({liveSynMs.toFixed(1)}ms)">Syn ok ({liveSynMs < 1 ? '<1ms' : `${liveSynMs.toFixed(1)}ms`})</span>
      {/if}
    </div>
    <span class="grow"></span>
    <div class="actions">
      {#if activeSyntaxId === 'disp'}
        <div class="stsyn-slot" role="presentation" onpointerenter={preloadScrubEngines} onfocusin={preloadScrubEngines}>
          <SyntaxWheelChip
            value={syntaxView}
            views={SYNTAX_VIEW_ORDER}
            onScrubStart={startPlaygroundScrub}
            onScrub={stepPlaygroundScrub}
            onScrubEnd={endPlaygroundScrub}
            onSelect={(id) => setSyntaxView(id)}
          />
        </div>
      {:else}
        <span class="native-syn" title="This file uses a carved #syntax frontend (open from Presets). External View projection applies to Disp files.">
          #syntax "{activeSyntaxId}"
        </span>
      {/if}
      {#if checkTypes || /\buse\s+(?!raw\b)/.test(code(currentDoc))}
        <button class="stlink stact" class:quiet={!checkTypes} onclick={() => setCheckTypes(!checkTypes)} title="Verify top-level `:` annotations with the kernel" aria-pressed={checkTypes}>
          <i class="livedot" class:on={checkTypes}></i>Types
        </button>
      {/if}
      {#if activeSyntaxId === 'disp'}
        <button
          class="stlink stact"
          class:quiet={!showInlays || isExternalView}
          disabled={isExternalView}
          onclick={() => setShowInlays(!showInlays)}
          title={isExternalView ? 'Inline type hints (available in Disp view)' : 'Show inferred inline type hints in the editor'}
          aria-pressed={!isExternalView && showInlays}
        >
          <i class="livedot" class:on={!isExternalView && showInlays}></i>Hints
        </button>
      {/if}
      <button class="stlink stact" class:quiet={live} onclick={() => setLive(!live)} title="Re-check as you type" aria-pressed={live}>
        <i class="livedot" class:on={live}></i>Live
      </button>
      {#if disp.memBytes > 0}
        <span class="memw" title="WASM memory: {(disp.memBytes / 1e9).toFixed(2)}GB of 4GB"><span class="memf" class:hot={memPct > 85} style="width:{memPct}%"></span></span>
      {/if}
      <span class="dim pos">Ln {cursorLine}, Col {cursorCol}</span>
      {#if busy && progress}
        <button class="btn-run stop" onclick={stop} title="Stop and restart the engine">■ Stop{#if narrow} · <Elapsed />{/if}</button>
      {:else}
        <button class="btn-run" onclick={runFile} disabled={busy || !workspaceReady} title="Run ({mod}Enter)">▶ Run</button>
      {/if}
      <button class="ibtn word" onclick={openScreenshot} title="Render this file as a styled PNG screenshot">Shot</button>
      <button class="ibtn word" onclick={() => void share()} title="Copy a link with this file and its imported workspace files">Share</button>
      <button class="ibtn word kbdish" onclick={() => openPalette('')} title="Everything else">{mod}K</button>
      <button class="ibtn word" onclick={() => (aboutOpen = !aboutOpen)} title="About this playground" aria-label="about this playground">?</button>
      <div
        class="trislide"
        class:collapsed={!inspShowing}
        class:has-err={inspectorErrors.length > 0}
        style="--idx:{inspSlideIdx}"
        role="tablist"
        aria-label="right panel mode"
      >
        <span class="trithumb" class:err={inspPanel === 'error' && inspectorErrors.length > 0} aria-hidden="true"></span>
        <button
          role="tab"
          class="triseg"
          class:on={inspShowing && inspPanel === 'error'}
          class:err={inspectorErrors.length > 0}
          aria-selected={inspShowing && inspPanel === 'error'}
          aria-label="Errors"
          title={inspShowing && inspPanel === 'error' ? `Errors (${inspectorErrors.length}) — click to hide panel (${mod}J)` : inspectorErrors.length > 0 ? `Errors (${inspectorErrors.length})` : 'Errors (none)'}
          onclick={() => selectInspSlide('error')}
        >
          <svg viewBox="0 0 16 16" aria-hidden="true">
            <path d="M8 2.2 14 13H2Z" fill="none" stroke="currentColor" stroke-width="1.35" stroke-linejoin="round" />
            <path d="M8 6.2v3.3" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" />
            <circle cx="8" cy="11.3" r="0.75" fill="currentColor" />
          </svg>
          {#if inspectorErrors.length > 0}<span class="errbadge">{inspectorErrors.length}</span>{/if}
        </button>
        <button
          role="tab"
          class="triseg"
          class:on={inspShowing && inspPanel === 'build'}
          aria-selected={inspShowing && inspPanel === 'build'}
          aria-label="Build"
          title={inspShowing && inspPanel === 'build' ? `Tree (build) — click to hide panel (${mod}J)` : "Tree (build): definition's binders and finished tree"}
          onclick={() => selectInspSlide('build')}
        >
          <svg viewBox="0 0 16 16" aria-hidden="true">
            <circle cx="7.5" cy="3.3" r="1.55" fill="currentColor" />
            <circle cx="3.8" cy="11.8" r="1.55" fill="currentColor" />
            <circle cx="11.2" cy="11.8" r="1.55" fill="currentColor" />
            <path d="M7.5 4.4 3.8 11.2M7.5 4.4l3.7 6.8" stroke="currentColor" stroke-width="1.3" stroke-linecap="round" />
            <path d="M11.7 3.2h2.8M13.1 1.8v2.8" stroke="currentColor" stroke-width="1.25" stroke-linecap="round" />
          </svg>
        </button>
        <button
          role="tab"
          class="triseg"
          class:on={inspShowing && inspPanel === 'try'}
          class:dimmed={!inspHasParams && !!subject}
          aria-selected={inspShowing && inspPanel === 'try'}
          aria-label="Try it"
          title={inspShowing && inspPanel === 'try' ? `Tree (try) — click to hide panel (${mod}J)` : inspHasParams ? 'Tree (try): run this function on stand-in inputs' : 'Tree (try): select a function with parameters to run on stand-in inputs'}
          onclick={() => selectInspSlide('try')}
        >
          <svg viewBox="0 0 16 16" aria-hidden="true">
            <circle cx="6.2" cy="3.5" r="1.5" fill="currentColor" />
            <circle cx="3.2" cy="11.8" r="1.5" fill="currentColor" />
            <circle cx="9.2" cy="11.8" r="1.5" fill="currentColor" />
            <path d="M6.2 4.6 3.2 11.2M6.2 4.6l3 6.6" stroke="currentColor" stroke-width="1.3" stroke-linecap="round" />
            <path d="M11.2 4.8 14.6 7l-3.4 2.2Z" fill="currentColor" />
          </svg>
        </button>
      </div>
      <button
        class="ibtn"
        class:on={playgroundChrome.fullscreen}
        onclick={toggleFullscreen}
        title={playgroundChrome.fullscreen ? `Exit fullscreen (${mod}Shift+F)` : `Fullscreen: hide site header (${mod}Shift+F)`}
        aria-label={playgroundChrome.fullscreen ? 'exit fullscreen' : 'enter fullscreen'}
        aria-pressed={playgroundChrome.fullscreen}
      >
        {#if playgroundChrome.fullscreen}
          <svg viewBox="0 0 16 16" aria-hidden="true"><path d="M6 2.5V6H2.5M10 2.5V6h3.5M6 13.5V10H2.5M10 13.5V10h3.5" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" /></svg>
        {:else}
          <svg viewBox="0 0 16 16" aria-hidden="true"><path d="M2.5 6V2.5H6M13.5 6V2.5H10M2.5 10v3.5H6M13.5 10v3.5H10" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" /></svg>
        {/if}
      </button>
    </div>
  </div>

  </div>
  <div class="main">
    {#if sideOpen || (narrow && pane === 'side')}
      <div class="sidepane" style="width:{narrow ? '100%' : sideW + 'px'}">
        {#if guideOpen}
          <div class="guide-drawer">
            <div class="guide-hd">
              <span class="guide-title">Interactive Guide</span>
              <button class="guide-close" onclick={closeGuideMode} title="Return to Workspace sidebar (your lesson tab stays open)">Back to Workspace</button>
            </div>
            <div class="guide-body">
              <Guide
                lesson={activeLesson}
                completed={completedLessons}
                {breakMode}
                {breakTriggered}
                {goalMet}
                {busy}
                onSelectLesson={(id) => {
                  pane = 'code'
                  loadLesson(id)
                }}
                onReset={() => loadLesson(activeLesson.id, { reset: true })}
                onSolve={() => loadLesson(activeLesson.id, { source: activeLesson.solution })}
                onBreakIt={() => loadLesson(activeLesson.id, { breakIt: true })}
                onExitBreak={() => loadLesson(activeLesson.id)}
                onWatch={watchTarget}
                onNext={nextLesson}
                onPrev={prevLesson}
                hasPrev={hasPrevLesson}
                hasNext={hasNextLesson}
                nextLabel={nextLessonLabel}
              />
            </div>
          </div>
        {:else}
          <Sidebar
            tab={sideTab}
            rows={outline}
            activeLine={cursorLine}
            {workspaceFiles}
            {filePaths}
            openPaths={openTabPaths}
            activePath={activeTab().path}
            presets={allPresets}
            {activePresetId}
            {defaultPresetId}
            onTab={(t) => {
              sideTab = t
              persistLayout()
              if (t === 'files' && filePaths == null) void refreshFiles()
            }}
            onGoto={(l) => {
              pane = 'code'
              goto(l)
            }}
            onSelectWorkspaceFile={(wf) => {
              pane = 'code'
              const existing = tabs.find((t) => t.path === wf.path)
              if (existing) {
                if (existing.id !== activeTabId) activate(existing.id)
              } else {
                void openFile(wf.path, { permanent: true })
              }
            }}
            onOpenFile={(p, permanent) => {
              pane = 'code'
              void openFile(p, { permanent })
            }}
            onNewFile={(n) => void createFile(n)}
            onDeleteFile={(p) => void deleteFile(p)}
            onApplyPreset={(p) => {
              pane = 'code'
              void applyPreset(p)
            }}
            onSavePreset={saveCurrentAsPreset}
            onDeletePreset={deleteCustomPreset}
            onSetDefaultPreset={setDefaultPreset}
          />
        {/if}
      </div>
      <!-- svelte-ignore a11y_no_static_element_interactions -->
      <div class="grip" onpointerdown={(e) => drag('side', e)}></div>
    {/if}
    <div class="codepane">
      {#if !guideOpen && !welcomed}
        <div class="welcome-strip" role="note">
          <span>New to disp? Try the interactive Guide — lessons open in separate tabs so your workspace stays untouched.</span>
          <div class="welcome-acts">
            <button class="welcome-go" onclick={() => openGuideMode()}>Open Guide →</button>
            <button class="welcome-x" onclick={dismissWelcome} aria-label="dismiss guide banner">×</button>
          </div>
        </div>
      {/if}
      <div class="editor-stage">
        <!-- svelte-ignore a11y_no_static_element_interactions -->
        <div class="editor-host" bind:this={editorHostEl} class:hidden={isExternalView} onpointerdown={() => (surfacesReady = true)}>
          {#if surfacesReady}
            <DispEditor
              doc={currentDoc || initialDoc}
              onDocChange={onEdit}
              onRunFile={runFile}
              onRunToCursor={runToCursor}
              {expandValue}
              onOpenPath={(rel) => void openFile(resolvePath(rel, activeTab().path))}
              onJumpDef={(n) => void jumpDef(n)}
              onResolveIdent={(n) => disp.def(n, activeTab().path, editorApi?.getDoc() ?? currentDoc).then((s) => s !== null)}
              {extensions}
              ownHover
              {onCursor}
              api={(a) => {
                editorApi = a
                editorMountSeq++
              }}
            />
          {:else}
            <pre class="editor-fallback"><code>{currentDoc || initialDoc}</code></pre>
          {/if}
        </div>
        {#if isExternalView && syntaxPaneComp}
          {@const SyntaxViewPane = syntaxPaneComp}
          <SyntaxViewPane
            source={currentDoc}
            viewId={syntaxView}
            {outcome}
            errors={inspectorErrors}
            {activeErrorId}
            isFunctionName={(name) => Boolean(paramsOf(name)?.length || paramsOf(name.slice(name.lastIndexOf('.') + 1))?.length)}
            initialEngine={scrubLensEngine}
            initialSynEngine={scrubSynEngine}
            initialMorph={pendingViewMorph}
            onMorphConsumed={() => (pendingViewMorph = null)}
            onRegisterMorphSnap={(fn) => (captureSyntaxPaneMorph = fn)}
            onRegisterMorphTarget={(t) => (syntaxPaneTarget = t)}
            onCanonicalPatch={(nextDisp) => {
              const v = editorApi?.view()
              if (v && v.state.doc.toString() !== nextDisp) {
                v.dispatch({ changes: { from: 0, to: v.state.doc.length, insert: nextDisp } })
              } else {
                onEdit(nextDisp)
              }
            }}
            onSelectLine={(canonLine) => {
              cursorLine = canonLine
              const v = editorApi?.view()
              if (v && canonLine >= 1 && canonLine <= v.state.doc.lines) {
                const ln = v.state.doc.line(canonLine)
                v.dispatch({ selection: { anchor: ln.from } })
              }
              setTimeout(updateSubject, 30)
            }}
            onSelectError={(err) => selectError(err, { openPanel: true })}
          />
        {/if}
        {#if problems.length > 0 && editorApi && !isExternalView}
          <div class="ruler" aria-hidden="true">
            {#each problems as p, idx (`${p.kind}-${p.line}-${idx}`)}
              <button class="tick {p.kind}" tabindex="-1" style="top:{((p.line - 1) / Math.max(1, editorApi.view().state.doc.lines)) * 100}%" onclick={() => (p.err ? selectError(p.err, { openPanel: true }) : goto(p.line))} title="line {p.line}" aria-label="go to line {p.line}"></button>
            {/each}
          </div>
        {/if}
      </div>
      <div class="toasts">
        {#each toasts as t (t.id)}
          <div class="toast" class:warn={t.kind === 'warn'}>
            <span>{t.text}</span>
            {#if t.action}
              <button
                class="toast-act"
                onclick={() => {
                  t.action?.run()
                  toasts = toasts.filter((x) => x.id !== t.id)
                }}
              >
                {t.action.label}
              </button>
            {/if}
          </div>
        {/each}
      </div>
    </div>
    {#if inspOpen || (narrow && pane === 'tree')}
      {#if !narrow}
        <!-- svelte-ignore a11y_no_static_element_interactions -->
        <div class="grip" onpointerdown={(e) => drag('insp', e)}></div>
      {/if}
      <div class="insppane" style="width:{narrow ? '100%' : inspW * 100 + '%'}">
        {#if surfacesReady}
          <Inspector
            {subject}
            {runVersion}
            {pinned}
            {glow}
            suggest={suggestRun}
            paramsOf={paramsOf}
            notRun={!outcome && !busy && disp.status === 'ready'}
            notRunWhy={isDependent(currentDoc) ? "This file declares what it's given, so it only runs through a file that opens it, like playground.disp." : undefined}
            fileError={outcome?.error ? { line: outcome.errorLine } : null}
            errors={inspectorErrors}
            {activeErrorId}
            onSelectError={(err) => selectError(err)}
            onHoverError={(err) => (hoveredErrorId = err?.id ?? null)}
            panel={inspPanel}
            onPanelChange={onInspectorPanelChange}
            onHasParams={(v) => (inspHasParams = v)}
            onPinToggle={togglePin}
            onExpr={inspectExpr}
            onGlow={onTreeGlow}
            onGoto={goto}
          />
        {/if}
      </div>
    {/if}
  </div>

  {#if narrow}
    <nav class="panes" aria-label="panes">
      <button class:on={pane === 'side'} onclick={() => (pane = 'side')}>{guideOpen ? 'Guide' : 'Files'}</button>
      <button class:on={pane === 'code'} onclick={() => (pane = 'code')}>Code</button>
      <button class:on={pane === 'tree'} onclick={() => (pane = 'tree')}>Tree</button>
    </nav>
  {/if}

  <Palette open={paletteOpen} bind:query={paletteQuery} prompt={palettePrompt} search={paletteSearch} onClose={closePalette} />

  <ScreenshotModal
    open={shotOpen}
    code={shotCode}
    title={activeTab().title}
    defaultShowInlays={showInlays}
    onClose={() => (shotOpen = false)}
    onCopyLink={share}
    onToast={toast}
  />

  {#if aboutOpen}
    <div class="about" role="dialog" aria-label="about this playground">
      <button class="aboutx" onclick={dismissAbout} aria-label="dismiss">×</button>
      <h2>The real toolchain, in your tab</h2>
      <p>This runs disp's actual elaborator and evaluator, compiled to WebAssembly. Nothing goes to a server.</p>
      <p>Each definition shows its value on its line and each test its verdict, and everything re-checks as you type. The panel on the right plays whatever is under your cursor as trees (the Tree tab on a phone), one step at a time: each binder turning into S, K and I (themselves small trees), and the tree reducing by its rules. Select any expression to see just that part.</p>
      <p>The kernel arrives precompiled so typed code starts fast. Don't trust it? <button class="stlink" onclick={() => { dismissAbout(); void verifyKernel() }}>Verify it from source</button>: about a minute of the type system checking itself.</p>
      <p class="keys"><kbd>{mod}K</kbd> commands <kbd>{mod}P</kbd> files <kbd>{mod}Enter</kbd> run <kbd>F12</kbd> definition <kbd>F2</kbd> rename <kbd>F8</kbd> next problem <kbd>←</kbd><kbd>→</kbd> step through the tree</p>
    </div>
  {/if}
</div>

<style>
  .pg {
    display: flex;
    flex-direction: column;
    flex: 1;
    min-width: 0;
    max-width: 100%;
    min-height: 0;
    background: var(--bg-code);
  }
  .bar {
    flex: none;
    display: flex;
    align-items: stretch;
    gap: 0.35rem;
    min-width: 0;
    max-width: 100%;
    overflow-x: auto;
    scrollbar-width: none;
    padding: 0.22rem 0.45rem 0;
    background: var(--bg-elev);
    border-bottom: 1px solid var(--border);
  }
  .bar::-webkit-scrollbar {
    display: none;
  }
  .ibtn {
    flex: none;
    display: grid;
    place-items: center;
    align-self: center;
    min-width: 1.7rem;
    height: 1.7rem;
    padding: 0;
    margin-bottom: 0.2rem;
    background: none;
    border: none;
    border-radius: 6px;
    color: var(--fg-faint);
    cursor: pointer;
  }
  .ibtn svg {
    width: 1rem;
    height: 1rem;
  }
  .ibtn:hover {
    color: var(--fg);
    background: var(--bg-panel-hover);
  }
  .ibtn.on {
    color: var(--accent);
  }
  .ibtn.word {
    padding: 0 0.5rem;
    font-size: 0.76rem;
    color: var(--fg-muted);
  }
  .trislide {
    position: relative;
    flex: none;
    align-self: center;
    margin-bottom: 0.2rem;
    display: grid;
    grid-template-columns: repeat(3, 1.7rem);
    height: 1.7rem;
    padding: 2px;
    border: 1px solid var(--border);
    border-radius: 7px;
    background: var(--bg-panel);
  }
  .trithumb {
    position: absolute;
    top: 2px;
    bottom: 2px;
    left: 2px;
    width: calc((100% - 4px) / 3);
    border-radius: 5px;
    background: var(--bg-elev);
    box-shadow: 0 0 0 1px var(--border-strong);
    transform: translateX(calc(var(--idx) * 100%));
    transition: transform 0.2s cubic-bezier(0.34, 1.45, 0.64, 1), opacity 0.15s ease, background 0.15s ease, box-shadow 0.15s ease;
    pointer-events: none;
  }
  .trislide.collapsed .trithumb {
    opacity: 0;
  }
  .trithumb.err {
    background: color-mix(in oklab, var(--err) 18%, var(--bg-elev));
    box-shadow: 0 0 0 1px color-mix(in oklab, var(--err) 55%, transparent);
  }
  .triseg {
    position: relative;
    z-index: 1;
    display: inline-flex;
    align-items: center;
    justify-content: center;
    width: 100%;
    height: 100%;
    padding: 0;
    border: none;
    border-radius: 5px;
    background: none;
    color: var(--fg-faint);
    cursor: pointer;
    transition: color 0.15s ease, opacity 0.15s ease;
  }
  .triseg svg {
    width: 0.92rem;
    height: 0.92rem;
    flex: none;
  }
  .triseg:hover {
    color: var(--fg);
  }
  .triseg.on {
    color: var(--accent);
  }
  .triseg.err {
    color: var(--err);
  }
  .triseg.dimmed:not(.on) {
    opacity: 0.5;
  }
  .errbadge {
    position: absolute;
    top: -4px;
    right: -3px;
    min-width: 0.85rem;
    height: 0.85rem;
    padding: 0 0.2rem;
    border-radius: 999px;
    background: var(--err);
    color: var(--bg);
    font-family: var(--font-mono);
    font-size: 0.58rem;
    font-weight: 700;
    line-height: 0.85rem;
    text-align: center;
    pointer-events: none;
  }
  .kbdish {
    font-family: var(--font-mono);
    border: 1px solid var(--border) !important;
    height: 1.45rem !important;
    font-size: 0.68rem !important;
  }
  .tabs-wrap {
    flex: 0 1 auto;
    min-width: 0;
    display: flex;
    align-items: flex-end;
    gap: 2px;
  }
  .tabs {
    flex: 0 1 auto;
    min-width: 0;
    display: flex;
    align-items: flex-end;
    gap: 2px;
    overflow-x: auto;
    scrollbar-width: none;
  }
  .guide-btn {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    padding: 0 0.5rem;
    font-size: 0.75rem;
    color: var(--fg-muted);
    border: 1px solid transparent;
  }
  .guide-btn.on {
    color: var(--accent);
    background: color-mix(in oklab, var(--accent) 12%, transparent);
    border-color: color-mix(in oklab, var(--accent) 32%, transparent);
  }
  .tab {
    flex: none;
    display: inline-flex;
    align-items: center;
    gap: 0.3em;
    padding: 0.26rem 0.55rem;
    font-family: var(--font-mono);
    font-size: 0.74rem;
    color: var(--fg-muted);
    border: 1px solid transparent;
    border-bottom: none;
    border-radius: 7px 7px 0 0;
    cursor: pointer;
    white-space: nowrap;
    user-select: none;
  }
  .tab:hover {
    background: var(--bg-panel-hover);
  }
  .tab.active {
    background: var(--bg-code);
    border-color: var(--border);
    color: var(--fg);
    margin-bottom: -1px;
    padding-bottom: calc(0.28rem + 1px);
  }
  .tab.preview > span:first-child {
    font-style: italic;
  }
  .tab-badge {
    display: inline-grid;
    place-items: center;
    width: 1rem;
    height: 1rem;
    border-radius: 4px;
    background: color-mix(in oklab, var(--accent) 18%, transparent);
    color: var(--accent);
    font-size: 0.63rem;
    font-weight: 700;
  }
  .tab-add {
    flex: none;
    align-self: center;
    margin: 0 0.1rem 0.18rem;
    width: 1.45rem;
    height: 1.45rem;
    display: grid;
    place-items: center;
    background: none;
    border: 1px solid transparent;
    border-radius: 5px;
    color: var(--fg-faint);
    font-size: 0.95rem;
    line-height: 1;
    cursor: pointer;
  }
  .tab-add:hover {
    color: var(--fg);
    background: var(--bg-panel-hover);
    border-color: var(--border);
  }
  .dirty {
    color: var(--warn);
    font-size: 0.55rem;
  }
  .x {
    background: none;
    border: none;
    padding: 0 0.1em;
    color: var(--fg-faint);
    font-size: 0.92rem;
    line-height: 1;
    cursor: pointer;
    border-radius: 4px;
  }
  .x:hover {
    color: var(--err);
  }
  .actions {
    flex: none;
    display: flex;
    align-items: center;
    gap: 0.45rem;
    font-size: 0.72rem;
    color: var(--fg-muted);
    white-space: nowrap;
  }
  .stact {
    align-self: center;
    margin-bottom: 0.2rem;
    padding: 0.12rem 0.35rem;
    border-radius: 5px;
  }
  .stact:hover {
    background: var(--bg-panel-hover);
  }
  .stact:disabled {
    opacity: 0.36;
    cursor: default;
    pointer-events: none;
  }
  .pos {
    align-self: center;
    margin-bottom: 0.2rem;
    font-size: 0.72rem;
  }
  .btn-run {
    align-self: center;
    margin-bottom: 0.2rem;
    padding: 0.18rem 0.65rem;
    background: var(--accent);
    color: var(--bg);
    border: none;
    border-radius: 6px;
    font-size: 0.78rem;
    font-weight: 600;
    cursor: pointer;
  }
  .btn-run.stop {
    background: var(--err);
    white-space: nowrap;
  }
  .btn-run:disabled {
    opacity: 0.55;
    cursor: default;
  }
  .main {
    flex: 1;
    min-height: 0;
    display: flex;
    position: relative;
  }
  .sidepane {
    flex: none;
    min-height: 0;
  }
  .guide-drawer {
    height: 100%;
    display: flex;
    flex-direction: column;
    min-height: 0;
    background: var(--bg-elev);
  }
  .guide-hd {
    flex: none;
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem;
    padding: 0.38rem 0.55rem;
    border-bottom: 1px solid var(--border);
  }
  .guide-title {
    font-size: 0.75rem;
    font-weight: 600;
    color: var(--fg);
  }
  .guide-close {
    background: var(--bg-panel);
    border: 1px solid var(--border);
    border-radius: 5px;
    padding: 0.12rem 0.45rem;
    font-size: 0.7rem;
    color: var(--fg-muted);
    cursor: pointer;
  }
  .guide-close:hover {
    color: var(--fg);
    border-color: var(--border-strong);
  }
  .guide-body {
    flex: 1;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  .codepane {
    flex: 1;
    min-width: 0;
    min-height: 0;
    display: flex;
    flex-direction: column;
    position: relative;
  }
  .welcome-strip {
    flex: none;
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.6rem;
    padding: 0.32rem 0.75rem;
    background: color-mix(in oklab, var(--accent) 8%, var(--bg-elev));
    border-bottom: 1px solid var(--border);
    font-size: 0.75rem;
    color: var(--fg-muted);
  }
  .welcome-acts {
    flex: none;
    display: flex;
    align-items: center;
    gap: 0.35rem;
  }
  .welcome-go {
    background: var(--accent);
    color: var(--bg);
    border: none;
    border-radius: 5px;
    padding: 0.14rem 0.52rem;
    font-size: 0.72rem;
    font-weight: 600;
    cursor: pointer;
  }
  .welcome-x {
    background: none;
    border: none;
    color: var(--fg-faint);
    font-size: 0.95rem;
    line-height: 1;
    cursor: pointer;
    padding: 0 0.2rem;
  }
  .welcome-x:hover {
    color: var(--fg);
  }
  .editor-stage {
    flex: 1;
    min-height: 0;
    position: relative;
  }
  .editor-host {
    position: absolute;
    inset: 0;
    overflow: hidden;
  }
  .editor-host.hidden {
    display: none;
  }
  .editor-fallback {
    margin: 0;
    padding: 0.65rem 1rem 0.65rem 3.1rem;
    font-family: var(--font-mono);
    font-size: 13.5px;
    line-height: 1.65;
    color: var(--fg);
    background: var(--bg-code);
    height: 100%;
    overflow: hidden;
    white-space: pre;
  }
  .insppane {
    flex: none;
    min-width: 0;
    min-height: 0;
  }
  .grip {
    flex: none;
    width: 5px;
    margin: 0 -2px;
    z-index: 4;
    cursor: col-resize;
    position: relative;
    touch-action: none;
  }
  .grip::after {
    content: '';
    position: absolute;
    inset: 0 2px;
    background: var(--border);
    transition: background 0.1s;
  }
  .grip:hover::after {
    background: var(--accent);
  }
  .ruler {
    position: absolute;
    top: 0;
    right: 0;
    bottom: 0;
    width: 7px;
    z-index: 3;
    pointer-events: none;
  }
  .tick {
    position: absolute;
    right: 0;
    width: 7px;
    height: 4px;
    padding: 0;
    border: none;
    border-radius: 1px;
    pointer-events: auto;
    cursor: pointer;
  }
  .tick.fail,
  .tick.error {
    background: var(--err);
  }
  .toasts {
    position: absolute;
    top: 0.5rem;
    right: 0.9rem;
    z-index: 8;
    display: flex;
    flex-direction: column;
    align-items: flex-end;
    gap: 0.35rem;
    pointer-events: none;
    max-width: min(26rem, calc(100% - 2rem));
  }
  .toast {
    display: inline-flex;
    align-items: center;
    gap: 0.55rem;
    pointer-events: auto;
    padding: 0.4rem 0.7rem;
    border: 1px solid var(--border-strong);
    border-radius: 8px;
    background: var(--bg-elev);
    box-shadow: var(--shadow-soft);
    font-size: 0.78rem;
    color: var(--fg-muted);
  }
  .toast-act {
    background: none;
    border: 1px solid color-mix(in oklab, var(--accent) 45%, transparent);
    border-radius: 5px;
    padding: 0.08rem 0.45rem;
    font-size: 0.73rem;
    font-weight: 600;
    color: var(--accent);
    cursor: pointer;
  }
  .toast-act:hover {
    background: color-mix(in oklab, var(--accent) 14%, transparent);
  }
  .toast.warn {
    border-color: color-mix(in oklab, var(--err) 40%, transparent);
    color: var(--err);
  }
  .status {
    flex: 0 1 auto;
    min-width: 0;
    align-self: center;
    display: flex;
    align-items: center;
    gap: 0.35rem;
    margin-bottom: 0.2rem;
    padding-left: 0.5rem;
    border-left: 1px solid var(--border);
    font-size: 0.72rem;
    color: var(--fg-muted);
    white-space: nowrap;
    overflow: hidden;
  }
  .state i {
    display: block;
    width: 7px;
    height: 7px;
    border-radius: 50%;
    background: var(--ok);
  }
  .state.bad i,
  .state.dead i {
    background: var(--err);
  }
  .state.busy i {
    background: var(--accent);
    animation: pulse 1s ease-in-out infinite;
  }
  @keyframes pulse {
    50% {
      opacity: 0.3;
    }
  }
  .dim {
    color: var(--fg-faint);
  }
  .sep {
    color: var(--fg-faint);
  }
  .good {
    color: var(--ok);
  }
  .bad {
    color: var(--err);
  }
  .grow {
    flex: 1;
  }
  .prog {
    font-family: var(--font-mono);
    overflow: hidden;
    text-overflow: ellipsis;
    max-width: 40vw;
  }
  .stlink {
    background: none;
    border: none;
    padding: 0;
    font: inherit;
    color: var(--accent);
    cursor: pointer;
  }
  .stlink.quiet {
    color: var(--fg-muted);
  }
  .stlink.bad {
    color: var(--err);
  }
  .livedot {
    display: inline-block;
    width: 6px;
    height: 6px;
    margin-right: 0.3em;
    border-radius: 50%;
    background: var(--fg-faint);
    vertical-align: 0.05em;
  }
  .livedot.on {
    background: var(--ok);
  }
  .memw {
    align-self: center;
    margin-bottom: 0.2rem;
    display: inline-block;
    width: 44px;
    height: 4px;
    border-radius: 2px;
    background: var(--bg-panel-hover);
    overflow: hidden;
  }
  .memf {
    display: block;
    height: 100%;
    background: var(--accent);
  }
  .memf.hot {
    background: var(--err);
  }
  .about {
    position: absolute;
    top: 2.55rem;
    right: 0.85rem;
    z-index: 40;
    width: min(30rem, calc(100vw - 2rem));
    padding: 0.9rem 1.1rem;
    background: var(--bg-elev);
    border: 1px solid var(--border-strong);
    border-radius: 12px;
    box-shadow: var(--shadow-lift);
    font-size: 0.86rem;
    color: var(--fg-muted);
  }
  .about h2 {
    margin: 0 0 0.4rem;
    font-family: var(--font-display);
    font-size: 1.15rem;
    color: var(--fg);
  }
  .stsyn-slot {
    align-self: center;
    margin-bottom: 0.2rem;
    display: inline-flex;
    align-items: center;
  }
  .native-syn {
    align-self: center;
    margin-bottom: 0.2rem;
    padding: 0.16rem 0.5rem;
    border-radius: 6px;
    border: 1px solid color-mix(in oklab, var(--ok) 40%, transparent);
    background: color-mix(in oklab, var(--ok) 12%, transparent);
    color: var(--ok);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    cursor: default;
  }
  @media (max-width: 1460px) {
    .stat-extra,
    .memw {
      display: none;
    }
  }
  @media (max-width: 1220px) {
    .pos {
      display: none;
    }
  }
  .about p {
    margin: 0 0 0.5rem;
  }
  .about p:last-child {
    margin-bottom: 0;
  }
  .aboutx {
    position: absolute;
    top: 0.35rem;
    right: 0.55rem;
    background: none;
    border: none;
    color: var(--fg-faint);
    font-size: 1.1rem;
    cursor: pointer;
  }
  .keys {
    font-size: 0.75rem;
  }
  kbd {
    background: var(--bg-panel-hover);
    border: 1px solid var(--border);
    border-radius: 4px;
    padding: 0 0.35em;
    font-size: 0.72rem;
    margin: 0 0.1em 0 0.5em;
  }
  .panes {
    display: none;
  }

  /* one pane at a time on small screens, with a switcher along the bottom */
  .pg.narrow .sidepane,
  .pg.narrow .insppane,
  .pg.narrow .codepane {
    display: none;
    width: 100%;
  }
  .pg.narrow .grip {
    display: none;
  }
  .pg.narrow[data-pane='side'] .sidepane,
  .pg.narrow[data-pane='tree'] .insppane {
    display: block;
  }
  .pg.narrow[data-pane='code'] .codepane {
    display: flex;
  }
  .pg.narrow .panes {
    flex: none;
    display: flex;
    position: sticky;
    bottom: 0;
    z-index: 20;
    background: var(--bg-elev);
    border-top: 1px solid var(--border);
    padding-bottom: env(safe-area-inset-bottom, 0);
  }
  .panes button {
    flex: 1;
    background: none;
    border: none;
    padding: 0.55rem 0;
    font-size: 0.85rem;
    color: var(--fg-muted);
  }
  .panes button.on {
    color: var(--accent);
    font-weight: 600;
  }
  /* the editor's floating Edit button sits above the pane switcher */
  .pg.narrow :global(.mode-btn) {
    bottom: calc(3.4rem + env(safe-area-inset-bottom, 0px));
  }
  @media (pointer: coarse) {
    .btn-run {
      min-height: 2.2rem;
    }
    .stlink.quiet {
      min-width: 2rem;
      min-height: 2rem;
    }
  }
  .toolbox { display: contents; }
  .pg.narrow .toolbox {
    display: block;
    position: sticky;
    top: 0;
    z-index: 30;
  }
  .pg.narrow .bar {
    position: absolute;
    inset: 100% 0 auto;
    flex-wrap: wrap;
    align-items: center;
    max-height: calc(100dvh - 10rem);
    padding: 0.5rem;
    gap: 0.4rem;
    overflow-y: auto;
    overscroll-behavior: contain;
    box-shadow: var(--shadow-lift);
  }
  .pg.narrow .toolbox:not(.expanded) .bar,
  .pg.narrow .bar .btn-run,
  .pg.narrow .kbdish,
  .pg.narrow .bar .grow,
  .pg.narrow .pos,
  .pg.narrow .memw,
  .pg.narrow .status {
    display: none;
  }
  .pg.narrow .actions {
    flex: 1 0 100%;
    flex-wrap: wrap;
    gap: 0.35rem;
    white-space: normal;
  }
  .pg.narrow .tabs-wrap { flex: 1 1 100%; flex-wrap: wrap; }
  .pg.narrow .tabs { flex: 0 1 auto; flex-wrap: wrap; }
  .pg.narrow .tab { max-width: 100%; overflow-wrap: anywhere; }
  .pg.narrow .ibtn, .pg.narrow .stact, .pg.narrow .tab, .pg.narrow .tab-add {
    min-height: 38px;
    min-width: 38px;
    margin-bottom: 0;
    font-size: 0.82rem;
  }
  .pg.narrow .trislide { height: 38px; grid-template-columns: repeat(3, 38px); margin-bottom: 0; }
  .pg.narrow .triseg svg { width: 1.15rem; height: 1.15rem; }
  @media (max-width: 720px) {
    .pg {
      flex: none;
      min-height: calc(100dvh - var(--nav-h));
    }
    .main {
      flex: 1 0 auto;
    }
    .pg.narrow[data-pane='side'] .sidepane,
    .pg.narrow[data-pane='tree'] .insppane {
      height: calc(100dvh - 7rem);
    }
  }
</style>
