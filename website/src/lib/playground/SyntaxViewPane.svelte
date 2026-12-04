<script lang="ts">
  // External read-only syntax view lens over a canonical Disp buffer.
  //
  // Completely decoupled from Disp's inline parser and worker: canonical source stays
  // Disp so execution, typechecking, error spans, undo history, and the Tree Inspector
  // keep working without ever clobbering the user's code.
  import {
    SYNTAX_VIEWS,
    projectDispToView,
    type SyntaxViewId
  } from '$lib/editor/syntax-view'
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
    onSelectLine,
    onEditInDisp,
    onOpenNativeSyntax,
    onSelectError
  }: Props = $props()

  let copied = $state(false)
  let copyTimer: ReturnType<typeof setTimeout> | undefined

  const meta = $derived(SYNTAX_VIEWS.find((v) => v.id === viewId) ?? SYNTAX_VIEWS[0])
  const projected = $derived(projectDispToView(source, viewId))

  // Map canonical line -> last projected viewLine that came from that canonical line,
  // so inline badges (→ value, ✓, ✗, error lens) attach once at the end of the item.
  const lastViewLineForCanon = $derived.by(() => {
    const m = new Map<number, number>()
    for (const pl of projected.lines) {
      m.set(pl.canonLine, pl.viewLine)
    }
    return m
  })

  type LineBadge =
    | { kind: 'pass'; note: string }
    | { kind: 'fail'; note: string; detail?: string }
    | { kind: 'value'; text: string }

  const badgesByViewLine = $derived.by(() => {
    const map = new Map<number, LineBadge>()
    if (!outcome) return map
    for (const d of outcome.defs) {
      const cLine = d.endLine ?? d.line
      if (!cLine || !d.pretty) continue
      // Skip function raw trees just like DispEditor (the Tree Inspector plays functions instead)
      if (isFunctionName(d.name)) continue
      const trimmed = d.pretty.trim()
      if (!trimmed || trimmed.length > 72) continue
      const vLine = lastViewLineForCanon.get(cLine) ?? projected.canonToView.get(cLine)
      if (vLine != null && !map.has(vLine)) {
        map.set(vLine, { kind: 'value', text: trimmed })
      }
    }
    for (const t of outcome.tests) {
      const cLine = t.endLine ?? t.line
      if (!cLine) continue
      const vLine = lastViewLineForCanon.get(cLine) ?? projected.canonToView.get(cLine)
      if (vLine == null) continue
      if (t.pass) {
        map.set(vLine, { kind: 'pass', note: '✓' })
      } else {
        const detail = t.lhs || t.rhs ? `got ${t.lhs ?? '?'} · want ${t.rhs ?? '?'}` : undefined
        map.set(vLine, { kind: 'fail', note: '✗', detail })
      }
    }
    return map
  })

  const errorsByViewLine = $derived.by(() => {
    const map = new Map<number, InspectorError[]>()
    for (const err of errors) {
      if (!err.line) continue
      const vLine = projected.canonToView.get(err.line) ?? lastViewLineForCanon.get(err.line)
      if (vLine == null) continue
      const list = map.get(vLine)
      if (list) list.push(err)
      else map.set(vLine, [err])
    }
    return map
  })

  async function copyProjected() {
    try {
      await navigator.clipboard.writeText(projected.text)
      copied = true
      clearTimeout(copyTimer)
      copyTimer = setTimeout(() => (copied = false), 1600)
    } catch {}
  }
</script>

<div class="svp" role="region" aria-label="{meta.label} external syntax view">
  <div class="svp-bar">
    <div class="svp-info">
      <span class="svp-badge">{meta.label} view</span>
      <span class="svp-sub">Read-only projection of <code>{filename}</code></span>
      {#if projected.fallback}
        <span class="svp-warn" title="Canonical Disp buffer has a syntax error; showing raw lines until it parses cleanly">Partial parse</span>
      {/if}
    </div>
    <div class="svp-actions">
      <button class="svp-btn" onclick={copyProjected} title="Copy projected {meta.label} code">
        {copied ? 'Copied' : 'Copy'}
      </button>
      {#if hasNativePreset}
        <button
          class="svp-btn"
          onclick={() => onOpenNativeSyntax(viewId)}
          title="Open a new editable tab using Disp's carved #syntax frontend for {meta.label} (keeps your current tab untouched)"
        >
          New #syntax tab
        </button>
      {/if}
      <button
        class="svp-btn primary"
        onclick={() => onEditInDisp(activeLine)}
        title="Return to the editable canonical Disp buffer at line {activeLine}"
      >
        Edit in Disp
      </button>
    </div>
  </div>

  <div class="svp-code" role="list" aria-label="Projected {meta.label} source">
    {#each projected.lines as pl (pl.viewLine)}
      {@const badge = badgesByViewLine.get(pl.viewLine)}
      {@const lineErrs = errorsByViewLine.get(pl.viewLine)}
      {@const isActive = activeLine === pl.canonLine}
      {@const hasActiveErr = !!lineErrs?.some((e) => e.id === activeErrorId)}
      <!-- svelte-ignore a11y_click_events_have_key_events -->
      <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
      <div
        class="svp-line"
        class:active={isActive}
        class:pass={badge?.kind === 'pass'}
        class:fail={badge?.kind === 'fail'}
        class:err={!!lineErrs?.length}
        class:err-active={hasActiveErr}
        role="listitem"
        data-view-line={pl.viewLine}
        data-canon-line={pl.canonLine}
        onclick={() => onSelectLine(pl.canonLine)}
        ondblclick={() => onEditInDisp(pl.canonLine)}
      >
        <span
          class="svp-gutter"
          title={pl.canonLine !== pl.viewLine ? `View L${pl.viewLine} · Disp L${pl.canonLine}` : `Line ${pl.canonLine}`}
        >
          {pl.viewLine}
        </span>
        <span class="svp-text">
          {#if pl.tokens.length === 0}
            &nbsp;
          {:else}
            {#each pl.tokens as tok}
              <span class="tok-{tok.role}">{tok.text}</span>
            {/each}
          {/if}
          {#if badge}
            {#if badge.kind === 'pass'}
              <span class="svp-note svp-pass" title="Test passed">{badge.note}</span>
            {:else if badge.kind === 'fail'}
              <span class="svp-note svp-fail" title={badge.detail ?? 'Test failed'}>
                {badge.note}{#if badge.detail}&nbsp;<span class="svp-fail-detail">{badge.detail}</span>{/if}
              </span>
            {:else if badge.kind === 'value'}
              <span class="svp-val">→ {badge.text}</span>
            {/if}
          {/if}
          {#if lineErrs?.length}
            <button
              class="svp-errpill"
              onclick={(e) => {
                e.stopPropagation()
                onSelectError(lineErrs[0])
              }}
              title={lineErrs[0].detail ?? lineErrs[0].title}
            >
              ⚠ {lineErrs[0].title}
            </button>
          {/if}
        </span>
      </div>
    {/each}
  </div>

  <div class="svp-foot">
    <span>Click any line to inspect its tree · Double-click to edit in Disp</span>
    <span>Canonical source: Disp ({source.split('\n').length} lines)</span>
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
    gap: 0.6rem;
    padding: 0.36rem 0.7rem;
    background: var(--bg-elev);
    border-bottom: 1px solid var(--border);
    font-size: 0.75rem;
    flex-wrap: wrap;
  }
  .svp-info {
    display: flex;
    align-items: center;
    gap: 0.5rem;
    min-width: 0;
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
  .svp-sub {
    color: var(--fg-muted);
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .svp-sub code {
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg);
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
    gap: 0.35rem;
    flex: none;
  }
  .svp-btn {
    background: var(--bg-panel);
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 0.16rem 0.52rem;
    font-size: 0.73rem;
    color: var(--fg-muted);
    cursor: pointer;
    white-space: nowrap;
  }
  .svp-btn:hover {
    color: var(--fg);
    border-color: var(--border-strong);
    background: var(--bg-panel-hover);
  }
  .svp-btn.primary {
    background: var(--accent);
    border-color: var(--accent);
    color: var(--bg);
    font-weight: 600;
  }
  .svp-btn.primary:hover {
    filter: brightness(1.06);
  }
  .svp-code {
    flex: 1;
    min-height: 0;
    overflow: auto;
    padding: 0.65rem 0 1.5rem;
    font-family: var(--font-mono);
    font-size: 0.87rem;
    line-height: 1.55;
    scrollbar-width: thin;
  }
  .svp-line {
    display: flex;
    align-items: baseline;
    min-height: 1.55em;
    padding-right: 1rem;
    cursor: pointer;
    transition: background 0.08s ease;
  }
  .svp-line:hover {
    background: var(--ed-line);
  }
  .svp-line.active {
    background: color-mix(in oklab, var(--accent) 10%, var(--ed-line));
  }
  .svp-line.pass {
    background: var(--ed-pass-line);
  }
  .svp-line.fail {
    background: var(--ed-fail-line);
  }
  .svp-line.err {
    background: color-mix(in oklab, var(--err) 11%, transparent);
  }
  .svp-line.err-active {
    background: color-mix(in oklab, var(--err) 20%, transparent);
  }
  .svp-gutter {
    flex: none;
    width: 3.1rem;
    padding-right: 0.85rem;
    text-align: right;
    color: var(--ed-gutter);
    font-size: 0.78rem;
    user-select: none;
  }
  .svp-line.active .svp-gutter {
    color: var(--accent);
    font-weight: 600;
  }
  .svp-text {
    flex: 1;
    min-width: 0;
    white-space: pre-wrap;
    word-break: break-word;
  }
  .tok-kw {
    color: var(--hl-kw);
    font-weight: 500;
  }
  .tok-punct {
    color: var(--hl-punct);
  }
  .tok-num {
    color: var(--hl-number);
  }
  .tok-str {
    color: var(--hl-string);
  }
  .tok-var {
    color: var(--hl-var);
  }
  .tok-op {
    color: var(--hl-op);
  }
  .tok-cmt {
    color: var(--hl-comment);
    font-style: italic;
  }
  .tok-type {
    color: var(--hl-type);
  }
  .tok-def {
    color: var(--hl-fn);
    font-weight: 500;
  }
  .svp-note {
    display: inline-flex;
    align-items: center;
    margin-left: 0.85rem;
    font-size: 0.76rem;
    font-weight: 600;
  }
  .svp-pass {
    color: var(--ok);
  }
  .svp-fail {
    color: var(--err);
  }
  .svp-fail-detail {
    font-weight: 400;
    color: var(--ed-out-fail-fg);
    background: var(--ed-out-fail-bg);
    padding: 0.02rem 0.35rem;
    border-radius: 4px;
    font-size: 0.72rem;
  }
  .svp-val {
    display: inline-block;
    margin-left: 0.85rem;
    padding: 0.02rem 0.42rem;
    border-radius: 4px;
    background: var(--ed-out-bg);
    color: var(--ed-out-fg);
    font-size: 0.76rem;
  }
  .svp-errpill {
    display: inline-flex;
    align-items: center;
    margin-left: 0.75rem;
    padding: 0.02rem 0.45rem;
    border: 1px solid color-mix(in oklab, var(--err) 40%, transparent);
    border-radius: 4px;
    background: var(--ed-out-fail-bg);
    color: var(--ed-out-fail-fg);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    cursor: pointer;
  }
  .svp-errpill:hover {
    border-color: var(--err);
  }
  .svp-foot {
    flex: none;
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.6rem;
    padding: 0.25rem 0.7rem;
    background: var(--bg-elev);
    border-top: 1px solid var(--border);
    font-size: 0.7rem;
    color: var(--fg-faint);
  }
</style>
