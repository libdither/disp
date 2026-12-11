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

  let btnEl = $state<HTMLButtonElement | null>(null)
  let open = $state(false)
  let posStyle = $state('')

  function computePos() {
    if (!btnEl || typeof window === 'undefined') return
    const r = btnEl.getBoundingClientRect()
    const tipW = Math.min(280, window.innerWidth - 24)
    const pad = 12
    let left =
      align === 'left'
        ? r.left
        : align === 'right'
          ? r.right - tipW
          : r.left + r.width / 2 - tipW / 2
    left = Math.max(pad, Math.min(window.innerWidth - tipW - pad, left))

    // Open above when there's comfortable room, otherwise flip below so it never clips at the top
    const openAbove = r.top > 150
    if (openAbove) {
      const bottom = Math.max(pad, window.innerHeight - r.top + 8)
      posStyle = `left:${Math.round(left)}px;bottom:${Math.round(bottom)}px;width:${Math.round(tipW)}px;`
    } else {
      const top = Math.min(window.innerHeight - 60, r.bottom + 8)
      posStyle = `left:${Math.round(left)}px;top:${Math.round(top)}px;width:${Math.round(tipW)}px;`
    }
  }

  function portal(node: HTMLElement) {
    if (typeof document !== 'undefined') document.body.appendChild(node)
    return {
      destroy() {
        node.remove()
      },
    }
  }

  function show() {
    computePos()
    open = true
  }

  function hide() {
    open = false
  }

  function toggle(ev: MouseEvent) {
    ev.stopPropagation()
    if (open) {
      open = false
    } else {
      show()
    }
  }
</script>

<span
  class="itip"
  role="presentation"
  onmouseenter={show}
  onmouseleave={hide}
  onfocusin={show}
  onfocusout={hide}
>
  <button
    bind:this={btnEl}
    type="button"
    class="itip-btn"
    aria-label={label}
    onclick={toggle}
  >
    {#if children}
      {@render children()}
    {:else}
      <span class="itip-glyph" aria-hidden="true">i</span>
    {/if}
  </button>
  {#if open}
    <span use:portal class="itip-box" role="tooltip" style={posStyle}>
      {#if title}<strong class="itip-title">{title}</strong>{/if}
      <span>{text}</span>
    </span>
  {/if}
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
    position: fixed;
    padding: 0.5rem 0.7rem;
    background: var(--bg-hi, var(--bg-elev));
    color: var(--fg);
    border: 1px solid var(--border-strong);
    border-left: 3px solid var(--accent);
    border-radius: 6px;
    box-shadow: var(--shadow-lift, 0 8px 24px rgba(0, 0, 0, 0.14));
    font-family: var(--font-body);
    font-size: 0.74rem;
    font-weight: 400;
    line-height: 1.45;
    letter-spacing: normal;
    text-transform: none;
    text-align: left;
    white-space: normal;
    z-index: 9999;
    pointer-events: none;
  }
  .itip-title {
    display: block;
    font-size: 0.73rem;
    font-weight: 650;
    color: var(--fg);
    margin-bottom: 0.18rem;
  }
</style>
