<script lang="ts">
  // An inline-editable disp code block wired to the shared in-browser compiler
  // worker (the same session the Playground uses). Supports kernel typechecking
  // (`verifyTypes`), one-click "Break it" counterexamples, and deep-linking the
  // current edited buffer straight into the Playground.
  import { onMount } from 'svelte'
  import { base } from '$app/paths'
  import { goto } from '$app/navigation'
  import { highlightDisp } from '$lib/editor/highlight'
  import { disp } from '$lib/disp/client.svelte'
  import { encodeShared } from '$lib/disp/share'
  import type { RunOutcome } from '$lib/disp/protocol'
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
    /** Optional Playground Guide lesson id for a follow-up exercise link */
    lesson?: string
  }

  let {
    code,
    runnable = false,
    context = '',
    verifyTypes = false,
    breakIt,
    lesson
  }: Props = $props()

  let mounted = $state(false)
  let editor: EditorApi | undefined
  let broken = $state(false)
  let editedDoc = $state<string | null>(null)
  let running = $state(false)
  let outcome = $state<RunOutcome | null>(null)
  let error = $state<string | null>(null)
  let kernelNote = $state(false)

  const baseline = $derived(broken && breakIt ? breakIt.code : code)
  const currentDoc = $derived(editedDoc ?? baseline)
  const edited = $derived(editedDoc !== null && editedDoc !== baseline)
  const activeContext = $derived(broken && breakIt?.context != null ? breakIt.context : context)
  const activeVerify = $derived(broken && breakIt?.verifyTypes != null ? breakIt.verifyTypes : verifyTypes)

  onMount(() => {
    mounted = true
  })

  function fullSource(body: string, ctx: string): { src: string; offset: number } {
    const trimmed = ctx.trimEnd()
    if (!trimmed) return { src: body + '\n', offset: 0 }
    return {
      src: trimmed + '\n' + body + '\n',
      offset: trimmed.split('\n').length
    }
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
          : { line, kind: 'fail', note: '✗', block: `got  ${t.lhs ?? '?'}\nwant ${t.rhs ?? '?'}` }
      )
    }
    if (out.typeErrors && out.typeErrors.length > 0) {
      for (const te of out.typeErrors) {
        if (!te.line) continue
        const line = te.line - offset
        if (line < 1) continue
        const detail = te.reason ? `${te.name}: ${te.reason}` : `${te.name} failed type check`
        marks.push({ line, kind: 'error', note: '✗', block: detail })
      }
    } else if (out.error && out.errorLine) {
      const line = out.errorLine - offset
      if (line >= 1) marks.push({ line, kind: 'error', block: out.error })
    }
    editor.setMarks(marks)
  }

  async function run(): Promise<void> {
    if (running) return
    running = true
    error = null
    outcome = null
    kernelNote = !disp.kernelLoaded
    try {
      const doc = editor ? editor.getDoc() : currentDoc
      const { src, offset } = fullSource(doc, activeContext)
      const out = await disp.run(src, { verifyTypes: activeVerify })
      outcome = out
      applyMarks(out, offset)
    } catch (e) {
      error = e instanceof Error ? e.message : String(e)
    } finally {
      running = false
      kernelNote = false
    }
  }

  function toggleBreakIt(): void {
    if (!breakIt) return
    broken = !broken
    const next = broken ? breakIt.code : code
    editedDoc = null
    outcome = null
    error = null
    editor?.setDoc(next)
    if (broken) void run()
  }

  function reset(): void {
    editedDoc = null
    outcome = null
    error = null
    editor?.setDoc(baseline)
  }

  async function openInPlayground(e: MouseEvent): Promise<void> {
    if (e.button !== 0 || e.metaKey || e.ctrlKey || e.shiftKey || e.altKey) return
    e.preventDefault()
    const doc = editor ? editor.getDoc() : currentDoc
    const { src } = fullSource(doc, activeContext)
    const hash = await encodeShared(src.trimEnd() + '\n')
    const q = activeVerify ? '?verify=1' : ''
    await goto(`${base}/playground/${q}#${hash}`)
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
</script>

<div class="codeblock" class:editable={runnable} class:broken>
  {#if runnable && mounted}
    <div class="edwrap">
      <DispEditor
        doc={currentDoc}
        onDocChange={(d) => (editedDoc = d)}
        onRunFile={() => void run()}
        api={(a) => (editor = a)}
      />
    </div>
  {:else}
    <pre class="code-static">{@html highlightDisp(currentDoc)}</pre>
  {/if}

  {#if runnable}
    <div class="runbar">
      <div class="bar-left">
        <button class="runbtn" onclick={() => void run()} disabled={running} title="Run (Ctrl/⌘-Enter)">
          {#if running}
            <span class="spin"></span>
            {kernelNote ? 'waking kernel (once per session)…' : activeVerify ? 'checking…' : 'running…'}
          {:else}
            ▶ {activeVerify ? 'Run & check' : 'Run'}
          {/if}
        </button>

        {#if outcome}
          {#if outcome.error}
            <span class="res bad" title={outcome.error}>
              ✗ {outcome.error.slice(0, 140)}
            </span>
          {:else}
            <span class="res" class:ok={outcome.ok} class:bad={!outcome.ok}>
              {#if outcome.tests.length > 0}{passCount}/{outcome.tests.length} tests{/if}{#if outcome.typeChecked}{outcome.tests.length > 0 ? ' · ' : ''}types ✓{/if}
              · {elapsedLabel}
            </span>
          {/if}
        {:else if error}
          <span class="res bad" title={error}>✗ {error.slice(0, 140)}</span>
        {:else}
          <span class="hint">
            {activeVerify ? 'kernel checked · editable' : 'editable · Ctrl/⌘-Enter'}
          </span>
        {/if}
      </div>

      <div class="bar-right">
        {#if edited}
          <button class="toolbtn" onclick={reset} title="Reset edits">Reset</button>
        {/if}
        {#if breakIt}
          <button
            class="toolbtn breakbtn"
            class:active={broken}
            onclick={toggleBreakIt}
            disabled={running}
            title={broken ? 'Switch back to the working example' : breakIt.label}
          >
            {broken ? '↩ Working version' : '⚡ Break it'}
          </button>
        {/if}
        <a
          class="toolbtn pglink"
          href="{base}/playground/{lesson ? `?lesson=${lesson}` : ''}"
          onclick={openInPlayground}
          title="Open this code in the Playground"
        >
          Playground ↗
        </a>
      </div>
    </div>

    {#if broken && breakIt}
      <div class="breaknote" role="status">
        <strong>{breakIt.label}:</strong> {@html formatInlineCode(breakIt.why)}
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
  .code-static {
    margin: 0;
    font-size: 0.82rem;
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
  .edwrap :global(.cm-activeLineGutter) {
    background: transparent;
    color: var(--fg-muted);
  }

  .runbar {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.6rem;
    flex-wrap: wrap;
    border-top: 1px solid var(--border);
    padding: 0.38rem 0.75rem;
    background: var(--bg-elev);
    font-size: 0.78rem;
  }
  .bar-left,
  .bar-right {
    display: flex;
    align-items: center;
    gap: 0.65rem;
    flex-wrap: wrap;
  }
  .runbtn {
    display: inline-flex;
    align-items: center;
    gap: 0.45em;
    background: none;
    border: none;
    color: var(--accent);
    font: inherit;
    font-size: 0.78rem;
    font-weight: 650;
    cursor: pointer;
    padding: 0.2em 0;
  }
  .runbtn:hover:not(:disabled) {
    text-decoration: underline;
    text-underline-offset: 3px;
  }
  .runbtn:disabled {
    color: var(--fg-muted);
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
    padding: 0.18em 0.58em;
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
    border: 2px solid var(--accent);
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
  .breaknote {
    border-top: 1px solid color-mix(in oklab, var(--warn) 35%, var(--border));
    background: color-mix(in oklab, var(--warn) 7%, var(--bg-elev));
    padding: 0.55rem 0.85rem;
    font-size: 0.84rem;
    line-height: 1.5;
    color: var(--fg);
  }
</style>
