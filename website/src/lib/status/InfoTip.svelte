<script lang="ts">
  import type { Snippet } from 'svelte'

  interface Props {
    label?: string
    title?: string
    text: string
    align?: 'center' | 'left' | 'right'
    children?: Snippet
  }

  let { label = 'More info', title, text, align = 'center', children }: Props = $props()
</script>

<span class="itip" class:align-left={align === 'left'} class:align-right={align === 'right'}>
  <button
    type="button"
    class="itip-btn"
    aria-label={label}
    onclick={ev => ev.stopPropagation()}
  >
    {#if children}
      {@render children()}
    {:else}
      <span class="itip-glyph" aria-hidden="true">i</span>
    {/if}
  </button>
  <span class="itip-box" role="tooltip">
    {#if title}<strong class="itip-title">{title}</strong>{/if}
    <span>{text}</span>
  </span>
</span>

<style>
  .itip {
    position: relative;
    display: inline-flex;
    align-items: center;
    vertical-align: middle;
  }
  .itip-btn {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    background: none;
    border: none;
    padding: 0;
    margin: 0 0 0 0.25rem;
    cursor: help;
    color: var(--fg-faint);
    font: inherit;
    line-height: 1;
  }
  .itip-btn:hover,
  .itip-btn:focus-visible {
    color: var(--accent);
    outline: none;
  }
  .itip-glyph {
    width: 14px;
    height: 14px;
    border-radius: 50%;
    border: 1px solid currentColor;
    display: inline-flex;
    align-items: center;
    justify-content: center;
    font-family: var(--font-mono);
    font-size: 9px;
    font-weight: 600;
    font-style: normal;
    line-height: 1;
    opacity: 0.85;
  }
  .itip-box {
    position: absolute;
    left: 50%;
    bottom: calc(100% + 8px);
    transform: translateX(-50%);
    width: max-content;
    max-width: 280px;
    padding: 0.5rem 0.7rem;
    background: var(--bg-hi);
    color: var(--fg);
    border: 1px solid var(--border-strong);
    border-left: 3px solid var(--accent);
    border-radius: 6px;
    box-shadow: var(--shadow-lift);
    font-family: var(--font-body);
    font-size: 0.74rem;
    font-weight: 400;
    line-height: 1.45;
    letter-spacing: normal;
    text-transform: none;
    text-align: left;
    white-space: normal;
    z-index: 80;
    display: none;
    pointer-events: none;
  }
  .itip.align-left .itip-box {
    left: 0;
    transform: none;
  }
  .itip.align-right .itip-box {
    left: auto;
    right: 0;
    transform: none;
  }
  .itip-title {
    display: block;
    font-size: 0.73rem;
    font-weight: 650;
    color: var(--fg);
    margin-bottom: 0.18rem;
  }
  .itip:hover .itip-box,
  .itip:focus-within .itip-box {
    display: block;
  }
</style>
