<script lang="ts">
  import { disp } from '$lib/disp/client.svelte'
  import type { RunOutcome } from '$lib/disp/protocol'
  import Elapsed from '$lib/components/Elapsed.svelte'

  let {
    file, busy, activity, outcome, errors, run, stop, reset, showErrors, open = $bindable(false)
  }: {
    file: string
    busy: boolean
    activity?: string
    outcome: RunOutcome | null
    errors: number
    run: () => void
    stop: () => void
    reset: () => void
    showErrors: () => void
    open: boolean
  } = $props()

  const passed = $derived(outcome?.tests.filter(t => t.pass).length ?? 0)
</script>

<div class="mobile-bar">
  {#if busy}
    <button class="stop" onclick={stop}>■ Stop</button>
  {:else}
    <button class="run" disabled={disp.status !== 'ready'} onclick={run}>▶ Run</button>
  {/if}
  <div class="summary" role="status">
    <span class="file">{file}</span>
    {#if busy}
      <span class="activity"><Elapsed /> · {activity ?? 'Checking'}</span>
    {:else if disp.status === 'dead'}
      <button class="bad" onclick={reset}>Reset engine</button>
    {:else if disp.status !== 'ready'}
      Starting compiler…
    {:else if outcome}
      <span class="verdict">
        {#if outcome.tests.length}✓ {passed}/{outcome.tests.length} · {/if}
        {outcome.typeChecked ? 'Types verified' : outcome.typeErrors?.length ? 'Type error' : 'Types unchecked'}
      </span>
    {:else}
      Ready
    {/if}
  </div>
  <button class="errors" class:bad={errors > 0} onclick={showErrors}>
    {errors} {errors === 1 ? 'error' : 'errors'}
  </button>
  <button class="more" aria-expanded={open} aria-controls="play-tools" onclick={() => open = !open}>
    {open ? 'Close' : 'More'} <span aria-hidden="true">{open ? '▴' : '▾'}</span>
  </button>
</div>

<style>
  .mobile-bar {
    display: flex;
    align-items: center;
    gap: 0.35rem;
    padding: 0.32rem 0.5rem;
    background: var(--bg-elev);
    border-bottom: 1px solid var(--border);
  }
  button {
    min-height: 40px;
    padding: 0.4rem 0.55rem;
    border-radius: 7px;
    font: 550 0.79rem var(--font-body);
    white-space: nowrap;
    color: var(--fg);
    background: transparent;
    border: 0;
    cursor: pointer;
  }
  .run, .stop { background: var(--fg); color: var(--bg); }
  .run:disabled { opacity: 0.55; }
  .stop { background: var(--err); }
  .more { border: 1px solid var(--border-strong); }
  .more[aria-expanded='true'] { background: var(--bg-panel); }
  .bad { color: var(--err); background: color-mix(in oklab, var(--err) 9%, transparent); }
  .summary {
    flex: 1;
    min-width: 0;
    display: grid;
    gap: 1px;
    padding-inline: 0.25rem;
    font-size: 0.72rem;
    line-height: 1.3;
    color: var(--fg-muted);
  }
  .file, .activity { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .file { font: 0.78rem var(--font-mono); color: var(--fg); }
  .verdict { font-variant-numeric: tabular-nums; }
  @media (max-width: 360px) {
    button { padding-inline: 0.35rem; }
    .mobile-bar { padding-inline: 0.3rem; gap: 0.18rem; }
  }
</style>
