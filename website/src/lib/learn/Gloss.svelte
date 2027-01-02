<script lang="ts">
  import type { Snippet } from 'svelte'
  interface Props {
    tip: string
    children: Snippet
  }
  let { tip, children }: Props = $props()
  let open = $state(false)
  let hostEl: HTMLElement | undefined = $state()

  function toggle(e: MouseEvent) {
    e.stopPropagation()
    open = !open
  }
  function onKey(e: KeyboardEvent) {
    if (e.key === 'Escape') {
      open = false
      hostEl?.blur()
    } else if (e.key === 'Enter' || e.key === ' ') {
      e.preventDefault()
      open = !open
    }
  }
  function closeOutside(e: Event) {
    if (open && e.target instanceof Node && !hostEl?.contains(e.target)) open = false
  }
</script>

<svelte:window onpointerdown={closeOutside} />

<!-- svelte-ignore a11y_no_noninteractive_element_to_interactive_role -->
<dfn
  class="gloss"
  class:open
  bind:this={hostEl}
  tabindex="0"
  role="button"
  aria-expanded={open}
  onclick={toggle}
  onkeydown={onKey}
>
  {@render children()}<span class="tipbox" role="tooltip">{tip}</span>
</dfn>

<style>
  .gloss {
    font-style: inherit;
    position: relative;
    text-decoration: underline dotted var(--accent-2);
    text-decoration-thickness: 1px;
    text-underline-offset: 3px;
    cursor: help;
  }
  .tipbox {
    position: absolute;
    left: 50%;
    bottom: calc(100% + 8px);
    transform: translateX(-50%);
    width: max-content;
    max-width: min(24em, calc(100vw - 2rem));
    background: var(--bg-hi);
    color: var(--fg);
    border: 1px solid var(--border-strong);
    border-left: 3px solid var(--g2);
    border-radius: 8px;
    padding: 0.5em 0.8em;
    font-size: 0.78rem;
    font-family: var(--font-body);
    line-height: 1.45;
    z-index: 50;
    /* display, not opacity: an invisible-but-laid-out tip is still scrollable
       overflow, which gave phones a phantom horizontal scrollbar */
    display: none;
    pointer-events: none;
    box-shadow: var(--shadow-lift);
  }
  .gloss:hover .tipbox,
  .gloss:focus .tipbox,
  .gloss.open .tipbox {
    display: block;
  }
  .gloss:focus-visible {
    outline: 1.5px solid var(--accent);
    outline-offset: 2px;
    border-radius: 3px;
  }
</style>
