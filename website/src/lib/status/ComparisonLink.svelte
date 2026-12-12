<script lang="ts">
  import { onDestroy, tick } from 'svelte'

  let { getLink }: { getLink: () => string } = $props()
  let copied = $state(false)
  let fallback = $state<HTMLInputElement>()
  let manualLink = $state('')
  let timer: ReturnType<typeof setTimeout>
  onDestroy(() => clearTimeout(timer))

  async function copy() {
    const link = getLink()
    try {
      await navigator.clipboard.writeText(link)
      copied = true
      clearTimeout(timer)
      timer = setTimeout(() => (copied = false), 2000)
    } catch {
      manualLink = link
      await tick()
      fallback?.select()
    }
  }
</script>

<button type="button" title="Copy comparison link" aria-label="Copy comparison link" onclick={copy} class:copied>
  <svg viewBox="0 0 24 24" width="17" height="17" aria-hidden="true">
    {#if copied}
      <path d="m4 12 5 5L20 6" />
    {:else}
      <path d="m9 15 6-6M10 6l2-2a5.66 5.66 0 0 1 8 8l-3 3M14 18l-2 2a5.66 5.66 0 0 1-8-8l3-3" />
    {/if}
  </svg>
  <span aria-live="polite">{copied ? 'Copied' : 'Copy link'}</span>
</button>
{#if manualLink}
  <input bind:this={fallback} aria-label="Comparison link" readonly value={manualLink}
    onblur={() => (manualLink = '')} onkeydown={ev => { if (ev.key === 'Escape') fallback?.blur() }} />
{/if}

<style>
  button {
    background: none;
    border: none;
    padding: 0;
    font: inherit;
    cursor: pointer;
    display: flex;
    align-items: center;
    justify-content: end;
    gap: 0.3rem;
    min-height: 38px;
    margin-block: -7px;
    color: var(--fg-muted);
    font-size: 0.76rem;
    white-space: nowrap;
  }
  svg { fill: none; stroke: currentColor; stroke-width: 2; stroke-linecap: round; stroke-linejoin: round; }
  button:hover, button.copied { color: var(--ok); }
  input { grid-column: 1 / -1; color: var(--fg); background: var(--bg); padding: 0.45rem; min-width: 0; }
  @media (max-width: 620px) {
    button { justify-content: center; width: 40px; margin-right: -8px; }
    span { position: absolute; clip-path: inset(50%); }
  }
</style>
