<script lang="ts" module>
  // Stagger CodeMirror editor mounts (1 per animation frame, never while a page
  // view transition is running) so /learn/ renders its static highlighted code
  // immediately without a 1s+ main-thread stall on low-end devices.
  const mountQueue: (() => void)[] = []
  let draining = false

  function drainMountQueue() {
    if (!mountQueue.length) {
      draining = false
      return
    }
    if (document.documentElement.classList.contains('vt-nav')) {
      setTimeout(drainMountQueue, 60)
      return
    }
    const next = mountQueue.shift()
    next?.()
    if (mountQueue.length) requestAnimationFrame(drainMountQueue)
    else draining = false
  }

  function enqueueEditorMount(fn: () => void) {
    mountQueue.push(fn)
    if (!draining) {
      draining = true
      requestAnimationFrame(drainMountQueue)
    }
  }
</script>

<script lang="ts">
  // An inline-editable disp code block wired to the shared in-browser compiler
  // worker (the same session the Playground uses). Supports kernel typechecking
  // (`verifyTypes`), one-click "Break it" counterexamples, and deep-linking the
  // current edited buffer straight into the Playground.
  import { onMount } from 'svelte'
  import { base } from '$app/paths'
  import { goto } from '$app/navigation'
  import { explainFailure } from '$lib/disp/failure'
  import TestValues from '$lib/components/TestValues.svelte'
  import ReadOnlySyntaxPicker from '$lib/components/ReadOnlySyntaxPicker.svelte'
  import SyntaxWheelChip from '$lib/playground/SyntaxWheelChip.svelte'
  import type { SyntaxViewId } from '$lib/editor/syntax-options'
  import { highlightDisp } from '$lib/editor/highlight'
  import { disp } from '$lib/disp/client.svelte'
  import { encodeShared } from '$lib/disp/share'
  import type { RunOutcome } from '$lib/disp/protocol'
  import Elapsed from '$lib/components/Elapsed.svelte'
  import DispEditor, { type EditorApi, type LineMark } from '$lib/components/DispEditor.svelte'
  import type { BreakItSample } from './code-samples'

  interface Props {
    code: string
    /** Show the interactive run/edit toolbar (false = static highlighted snippet) */
    runnable?: boolean
    /** Hidden imports/prelude prepended when executing or opening in Playground */
    context?: string
    /** Verify `:` annotations through the self-hosted kernel via a virtual module */
    verifyTypes?: boolean
    /** Optional counterexample snippet that demonstrates the kernel/guard catching a bug */
    breakIt?: BreakItSample
  }

  let {
    code,
    runnable = false,
    context = '',
    verifyTypes = false,
    breakIt
  }: Props = $props()

  const coarse = typeof matchMedia !== 'undefined' && matchMedia('(pointer: coarse)').matches

  let hostEl: HTMLDivElement | undefined = $state()
  let mounted = $state(false)
  let interactive = $state(false)
  let editor: EditorApi | undefined
  let broken = $state(false)
  let workingDraft = $state<string>()
  let brokenDraft = $state<string>()
  let revision = 0
  let running = $state(false)
  let outcome = $state<RunOutcome | null>(null)
  let error = $state<string | null>(null)
  let showFullError = $state(false)
  const workerBusy = $derived(['running', 'loading-kernel', 'booting', 'restoring-kernel'].includes(disp.status))
  let syntax = $state<SyntaxViewId>('disp')
  let staticView = $state<string | null>(null)
  let playgroundHash = $state('')

  const baseline = $derived(broken && breakIt ? breakIt.code : code)
  const currentDoc = $derived((broken ? brokenDraft : workingDraft) ?? baseline)
  const edited = $derived(currentDoc !== baseline)
  const activeContext = $derived(broken && breakIt?.context != null ? breakIt.context : context)
  const activeVerify = $derived(broken && breakIt?.verifyTypes != null ? breakIt.verifyTypes : verifyTypes)
  const playgroundUrl = $derived(`${base}/playground/?syntax=${syntax}${activeVerify ? '&verify=1' : ''}`)

  // Is the reader currently looking at an unedited "Break it" snippet whose run
  // behaved as expected (rejected by kernel/guard, or silently accepted for a loophole demo)?
  const expectAccepted = $derived(broken && breakIt?.expectKind === 'accepted')
  const expectedBreak = $derived(
    broken &&
      !edited &&
      outcome !== null &&
      (expectAccepted ? outcome.ok : !outcome.ok)
  )
  const fixedBroken = $derived(
    broken && edited && !expectAccepted && outcome !== null && outcome.ok
  )
  const caughtLoophole = $derived(
    broken && edited && expectAccepted && outcome !== null && (outcome.typeErrors?.length ?? 0) > 0
  )
  const resolved = $derived(fixedBroken || caughtLoophole)

  function activateEditor(): void {
    if (!runnable || mounted) return
    mounted = true
  }

  onMount(() => {
    interactive = true
    if (!runnable || mounted) return
    let cancelled = false
    const schedule = () => {
      enqueueEditorMount(() => {
        if (!cancelled) mounted = true
      })
    }
    if (typeof IntersectionObserver === 'undefined' || !hostEl) {
      schedule()
      return () => {
        cancelled = true
      }
    }
    const obs = new IntersectionObserver(
      (entries) => {
        if (entries.some((e) => e.isIntersecting)) {
          obs.disconnect()
          schedule()
        }
      },
      { rootMargin: '240px 0px' }
    )
    obs.observe(hostEl)
    return () => {
      cancelled = true
      obs.disconnect()
    }
  })

  function fullSource(body: string, ctx: string): { src: string; offset: number } {
    const trimmed = ctx.trimEnd()
    if (!trimmed) return { src: body + '\n', offset: 0 }
    return {
      src: trimmed + '\n' + body + '\n',
      offset: trimmed.split('\n').length
    }
  }

  // Compute the share-hash href lazily on hover/focus instead of gzip-compressing
  // all the examples synchronously when /learn/ mounts.
  let hrefKey = ''
  function invalidate(): void {
    revision++
    outcome = null
    error = null
    showFullError = false
    hrefKey = ''
    playgroundHash = ''
  }

  function edit(doc: string): void {
    if (broken) brokenDraft = doc
    else workingDraft = doc
    invalidate()
  }

  function warmPlaygroundHref(): void {
    if (!runnable) return
    const doc = editor ? editor.getDoc() : currentDoc
    const key = `${activeVerify ? '1' : '0'}:${activeContext}\0${doc}`
    if (key === hrefKey && playgroundHash) return
    hrefKey = key
    const { src } = fullSource(doc, activeContext)
    void encodeShared(src.trimEnd() + '\n').then((hash) => {
      if (hrefKey !== key) return
      playgroundHash = hash
    })
  }

  function applyMarks(out: RunOutcome, offset: number): void {
    if (!editor) return
    const marks: LineMark[] = []
    for (const t of out.tests) {
      const rawLine = t.endLine ?? t.line
      if (!rawLine) continue
      const line = rawLine - offset
      if (line < 1) continue
      marks.push(
        t.pass
          ? { line, kind: 'pass', note: '✓' }
          : { line, kind: 'fail', note: '✗', block: explainFailure(t).detail }
      )
    }
    if (out.typeErrors && out.typeErrors.length > 0) {
      for (const te of out.typeErrors) {
        if (!te.line) continue
        const line = te.line - offset
        if (line < 1) continue
        const reason = te.reason || 'value does not satisfy its declared type'
        marks.push({ line, kind: 'error', note: '✗', block: `${te.name}: ${reason}` })
      }
    } else if (out.error && out.errorLine) {
      const line = out.errorLine - offset
      if (line >= 1) marks.push({ line, kind: 'error', block: out.error })
    }
    editor.setMarks(marks)
  }

  async function run(): Promise<void> {
    if (running || workerBusy) return
    activateEditor()
    const startedAt = revision
    running = true
    error = null
    outcome = null
    try {
      const doc = editor ? editor.getDoc() : currentDoc
      const { src, offset } = fullSource(doc, activeContext)
      const out = await disp.run(src, { verifyTypes: activeVerify })
      if (startedAt !== revision) return
      outcome = out
      applyMarks(out, offset)
    } catch (e) {
      if (startedAt === revision) error = e instanceof Error ? e.message : String(e)
    } finally {
      running = false
    }
  }

  function toggleBreakIt(): void {
    if (!breakIt) return
    activateEditor()
    broken = !broken
    invalidate()
    editor?.swapState(null, currentDoc)
    if (broken) void run()
  }

  function reset(): void {
    edit(baseline)
    editor?.swapState(null, baseline)
  }

  async function openInPlayground(e: MouseEvent): Promise<void> {
    if (e.button !== 0 || e.metaKey || e.ctrlKey || e.shiftKey || e.altKey) return
    e.preventDefault()
    const doc = editor ? editor.getDoc() : currentDoc
    const { src } = fullSource(doc, activeContext)
    const hash = await encodeShared(src.trimEnd() + '\n')
    await goto(`${playgroundUrl}#${hash}`)
  }

  const formatInlineCode = (text: string): string =>
    text
      .replaceAll('&', '&amp;')
      .replaceAll('<', '&lt;')
      .replaceAll('>', '&gt;')
      .replace(/`([^`]+)`/g, '<code>$1</code>')

  const passCount = $derived(outcome ? outcome.tests.filter((t) => t.pass).length : 0)
  const elapsedLabel = $derived(
    outcome
      ? outcome.elapsedMs > 1000
        ? (outcome.elapsedMs / 1000).toFixed(1) + 's'
        : Math.max(1, Math.round(outcome.elapsedMs)) + 'ms'
      : ''
  )
  const summaryParts = $derived.by(() => {
    if (!outcome) return ''
    const parts: string[] = []
    if (outcome.tests.length > 0) parts.push(`${passCount}/${outcome.tests.length} tests`)
    if (outcome.typeChecked) parts.push('types ✓')
    if (elapsedLabel) parts.push(elapsedLabel)
    return parts.join(' · ')
  })
  const errorDetail = $derived(error ?? (outcome?.error && !expectedBreak && !caughtLoophole ? outcome.error : null))
</script>

<div class="codeblock" class:editable={runnable} class:broken={broken && !resolved} class:fixed={resolved} bind:this={hostEl}>
  {#if !runnable}
    <ReadOnlySyntaxPicker source={code} onChange={text => staticView = text} />
    <pre class="code-static">{#if staticView === null}{@html highlightDisp(code)}{:else}{staticView}{/if}</pre>
  {:else if syntax !== 'disp'}
    <div class="edwrap">
      {#await import('$lib/playground/SyntaxViewPane.svelte')}
        <pre class="code-static">{currentDoc}</pre>
      {:then pane}
        <pane.default source={currentDoc} viewId={syntax}
          onRunFile={run}
          onCanonicalPatch={next => {
            if (editor) editor.setDoc(next)
            else edit(next)
          }} />
      {/await}
    </div>
  {/if}
  {#if runnable && mounted}
    <div class="edwrap" hidden={syntax !== 'disp'}>
      <DispEditor
        doc={currentDoc}
        inline
        onDocChange={edit}
        onRunFile={() => void run()}
        api={(a) => (editor = a)}
      />
    </div>
  {:else if runnable && syntax === 'disp'}
    <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
    <pre class="code-static" onpointerdown={activateEditor}>{@html highlightDisp(currentDoc)}</pre>
  {/if}

  {#if runnable}
    <div class="runbar">
      <div class="bar-left">
        {#if running}
          <button class="runbtn stop" onclick={() => { invalidate(); disp.interrupt() }}>■ Stop</button>
        {:else}
          <button class="runbtn" onclick={() => void run()} disabled={!interactive || workerBusy} title="Run (Ctrl/⌘-Enter)">
            ▶ {activeVerify ? 'Run & check' : 'Run'}
          </button>
        {/if}

        {#if running}
          <span class="spin"></span>
          <span>{disp.status === 'running' ? activeVerify ? 'Checking' : 'Running' : 'Starting compiler'} · <Elapsed /></span>
        {:else if expectedBreak}
          <span class="res warn">
            {expectAccepted ? '⚠ accepted silently' : '✓ rejected as expected'}{elapsedLabel ? ` · ${elapsedLabel}` : ''}
          </span>
        {:else if caughtLoophole}
          <span class="res ok">✓ loophole caught{elapsedLabel ? ` · ${elapsedLabel}` : ''}</span>
        {:else if outcome?.error || error}
          <span class="res bad">✗ {activeVerify ? 'check failed' : 'error'}{elapsedLabel ? ` · ${elapsedLabel}` : ''}</span>
        {:else if outcome}
          <span class="res" class:ok={outcome.ok} class:bad={!outcome.ok}>
            {summaryParts}
          </span>
        {:else if edited}
          <span class="hint">Edited · run again</span>
        {:else}
          <span class="hint">
            {activeVerify ? (coarse ? 'checks types' : 'checks types · Ctrl/⌘-Enter') : (coarse ? 'editable' : 'editable · Ctrl/⌘-Enter')}
          </span>
        {/if}
      </div>

      <div class="bar-right">
        <SyntaxWheelChip value={syntax} onSelect={id => syntax = id} />
        {#if edited}
          <button class="toolbtn" onclick={reset} title="Reset edits">Reset</button>
        {/if}
        {#if breakIt}
          <button
            class="toolbtn breakbtn"
            class:active={broken}
            onclick={toggleBreakIt}
            disabled={!interactive || running || workerBusy}
            title={broken ? 'Switch back to the working example' : breakIt.label}
          >
            {broken ? '↩ Working version' : (breakIt.buttonLabel ?? '⚡ Break it')}
          </button>
        {/if}
        <a
          class="toolbtn pglink"
          href={playgroundHash ? `${playgroundUrl}#${playgroundHash}` : playgroundUrl}
          onpointerenter={warmPlaygroundHref}
          onfocus={warmPlaygroundHref}
          onclick={openInPlayground}
          title="Open this code in the Playground"
        >
          Playground ↗
        </a>
      </div>
    </div>

    {#each outcome?.tests.filter(t => !t.pass) ?? [] as test (test.index)}
      {@const failure = explainFailure(test)}
      <div class="errstrip test-failure">
        <code>{failure.title}</code>
        <div>{failure.detail}</div>
        <TestValues {test} />
      </div>
    {/each}
    {#if errorDetail}
      <div class="errstrip" role="alert">
        {@html formatInlineCode(showFullError || errorDetail.length <= 220 ? errorDetail : errorDetail.slice(0, 220) + '…')}
        {#if errorDetail.length > 220}
          <button type="button" class="err-toggle" onclick={() => (showFullError = !showFullError)}>
            {showFullError ? 'Hide full error' : 'Show full error'}
          </button>
        {/if}
      </div>
    {/if}

    {#if broken && breakIt}
      <div class="breaknote" class:fixed={resolved} role="status">
        {#if caughtLoophole}
          <strong>Loophole closed:</strong> The kernel now catches the bug.
        {:else if fixedBroken}
          <strong>Fixed:</strong> {activeVerify ? 'Your edit passes the kernel.' : 'Your edit passes its tests.'}
        {:else}
          <strong>{@html formatInlineCode(breakIt.label)}:</strong> {@html formatInlineCode(breakIt.why)}
          <span class="tryfix">
            {#if expectAccepted}
              Try changing <code>::</code> to <code>:</code> or <code>wide</code>'s return type from <code>Tree</code> to <code>Nat</code> above and clicking <strong>Run &amp; check</strong> to close a loophole.
            {:else}
              Try fixing the code above and clicking <strong>Run &amp; check</strong> to confirm.
            {/if}
          </span>
        {/if}
      </div>
    {/if}
  {/if}
</div>

<style>
  .codeblock {
    margin: 1.25rem 0;
  }
  .codeblock.editable {
    border: 1px solid var(--border);
    border-radius: var(--radius);
    overflow: hidden;
    background: var(--bg-panel);
  }
  .codeblock.broken {
    border-color: color-mix(in oklab, var(--warn) 65%, var(--border));
  }
  .codeblock.fixed {
    border-color: color-mix(in oklab, var(--ok) 65%, var(--border));
  }
  .code-static {
    margin: 0;
    font-size: 0.82rem;
    line-height: 1.55;
    padding: 0.55rem 1rem;
  }
  .codeblock.editable .code-static {
    border: none;
    border-radius: 0;
  }
  .edwrap {
    max-height: 36rem;
    overflow: auto;
    background: var(--bg-panel);
  }
  .edwrap :global(.svp) {
    position: relative;
    inset: auto;
    z-index: auto;
  }
  .edwrap :global(.editor-host) {
    height: auto;
    overflow: visible;
  }
  .edwrap :global(.cm-editor) {
    height: auto;
    background: transparent;
    font-size: 0.82rem;
  }
  .edwrap :global(.cm-scroller) {
    font-family: var(--font-mono);
    line-height: 1.55;
    padding: 0.55rem 0;
  }
  .edwrap :global(.cm-gutters) {
    background: transparent;
    border-right: 1px solid color-mix(in oklab, var(--border) 60%, transparent);
    color: var(--fg-faint);
    font-size: 0.74rem;
  }
  .edwrap :global(.cm-activeLine) {
    background: color-mix(in oklab, var(--g2) 5%, transparent);
  }
  .edwrap :global(.cm-editor:not(.cm-focused) .cm-activeLine) {
    background: transparent;
  }
  .edwrap :global(.cm-activeLineGutter) {
    background: transparent;
    color: var(--fg-muted);
  }
  .edwrap :global(.cm-editor:not(.cm-focused) .cm-activeLineGutter) {
    color: var(--fg-faint);
  }
  @media (max-width: 640px) {
    .edwrap :global(.cm-line) {
      padding-left: calc(1.5ch + 6px);
      text-indent: -1.5ch;
    }
  }

  .runbar {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.6rem;
    flex-wrap: wrap;
    border-top: 1px solid var(--border);
    padding: 0.42rem 0.75rem;
    background: var(--bg-elev);
    font-size: 0.78rem;
  }
  .bar-left,
  .bar-right {
    display: flex;
    align-items: center;
    gap: 0.55rem;
    flex-wrap: wrap;
    min-width: 0;
  }
  .runbtn {
    display: inline-flex;
    align-items: center;
    gap: 0.42em;
    background: var(--accent);
    border: 1px solid var(--accent);
    border-radius: 6px;
    color: var(--bg);
    font: inherit;
    font-size: 0.76rem;
    font-weight: 620;
    cursor: pointer;
    padding: 0.24em 0.72em;
    transition: filter 0.12s ease, opacity 0.12s ease;
  }
  .runbtn.stop {
    background: var(--err);
    border-color: var(--err);
  }
  .runbtn:hover:not(:disabled) {
    filter: brightness(1.07);
  }
  .runbtn:disabled,
  .breakbtn:disabled {
    opacity: 0.72;
    cursor: wait;
  }
  .toolbtn {
    background: none;
    border: 1px solid var(--border);
    border-radius: 6px;
    color: var(--fg-muted);
    font: inherit;
    font-size: 0.74rem;
    font-weight: 550;
    padding: 0.22em 0.6em;
    cursor: pointer;
    text-decoration: none !important;
    transition: color 0.12s ease, border-color 0.12s ease, background 0.12s ease;
  }
  .toolbtn:hover:not(:disabled) {
    color: var(--fg);
    border-color: var(--border-strong);
    background: var(--bg-panel-hover);
  }
  .breakbtn {
    color: var(--warn);
    border-color: color-mix(in oklab, var(--warn) 40%, var(--border));
  }
  .breakbtn:hover:not(:disabled),
  .breakbtn.active {
    color: var(--fg);
    background: color-mix(in oklab, var(--warn) 14%, transparent);
    border-color: var(--warn);
  }
  .hint {
    color: var(--fg-faint);
    font-size: 0.74rem;
  }
  .spin {
    width: 10px;
    height: 10px;
    border-radius: 50%;
    border: 2px solid currentColor;
    border-top-color: transparent;
    animation: rot 0.8s linear infinite;
  }
  @keyframes rot {
    to {
      transform: rotate(360deg);
    }
  }
  .res {
    font-family: var(--font-mono);
    font-size: 0.76rem;
  }
  .res.ok {
    color: var(--ok);
  }
  .res.bad {
    color: var(--err);
  }
  .res.warn {
    color: color-mix(in oklab, var(--warn) 75%, var(--fg));
  }
  .errstrip {
    border-top: 1px solid color-mix(in oklab, var(--err) 30%, var(--border));
    background: color-mix(in oklab, var(--err) 7%, var(--bg-elev));
    padding: 0.45rem 0.85rem;
    font-size: 0.8rem;
    line-height: 1.45;
    color: var(--err);
  }
  .test-failure {
    color: var(--fg);
    overflow-wrap: anywhere;
  }
  .test-failure code {
    white-space: pre-wrap;
    display: inline-block;
    margin-bottom: 0.4rem;
  }
  .breaknote {
    border-top: 1px solid color-mix(in oklab, var(--warn) 35%, var(--border));
    background: color-mix(in oklab, var(--warn) 7%, var(--bg-elev));
    padding: 0.55rem 0.85rem;
    font-size: 0.84rem;
    line-height: 1.5;
    color: var(--fg);
  }
  .breaknote.fixed {
    border-top-color: color-mix(in oklab, var(--ok) 35%, var(--border));
    background: color-mix(in oklab, var(--ok) 8%, var(--bg-elev));
  }
  .tryfix {
    display: block;
    margin-top: 0.3rem;
    font-size: 0.78rem;
    color: var(--fg-muted);
  }
  .err-toggle {
    margin-left: 0.5rem;
    background: none;
    border: none;
    padding: 0;
    font: inherit;
    font-size: 0.76rem;
    font-weight: 600;
    color: var(--fg);
    text-decoration: underline;
    cursor: pointer;
  }
</style>
