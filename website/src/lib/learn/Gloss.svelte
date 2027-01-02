<script lang="ts">
  import { tick, type Snippet } from 'svelte'
  interface Props {
    tip: string
    children: Snippet
  }
  let { tip, children }: Props = $props()
  let hovered = $state(false)
  let pinned = $state(false)
  let shiftX = $state(0)
  let below = $state(false)
  let pointerDown = false
  let hostEl: HTMLElement | undefined = $state()
  let tipEl: HTMLElement | undefined = $state()

  const visible = $derived(hovered || pinned)

  function reposition() {
    if (!hostEl || !tipEl) return
    const pad = 12
    const vw = document.documentElement.clientWidth
    const host = hostEl.getBoundingClientRect()
    const w = tipEl.offsetWidth
    const h = tipEl.offsetHeight
    const idealLeft = host.left + host.width / 2 - w / 2
    const clampedLeft = Math.max(pad, Math.min(vw - pad - w, idealLeft))
    shiftX = Math.round(clampedLeft - idealLeft)
    below = host.top - h - 8 < 56
  }

  $effect(() => {
    if (!visible) return
    void tick().then(reposition)
    const onResize = () => reposition()
    window.addEventListener('resize', onResize, { passive: true })
    return () => window.removeEventListener('resize', onResize)
  })

  function onPointerEnter(e: PointerEvent) {
    if (e.pointerType === 'touch') return
    hovered = true
  }
  function onPointerLeave(e: PointerEvent) {
    pointerDown = false
    if (e.pointerType === 'touch') return
    hovered = false
  }
  function onPointerDown() {
    pointerDown = true
  }
  function onFocus() {
    if (pointerDown) {
      pointerDown = false
      return
    }
    pinned = true
  }
  function onBlur() {
    pointerDown = false
    pinned = false
    hovered = false
  }
  function onClick(e: MouseEvent) {
    e.stopPropagation()
    pointerDown = false
    pinned = !pinned
    if (!pinned) hovered = false
  }
  function onKey(e: KeyboardEvent) {
    if (e.key === 'Escape') {
      pinned = false
      hovered = false
      hostEl?.blur()
    } else if (e.key === 'Enter' || e.key === ' ') {
      e.preventDefault()
      pinned = !pinned
      if (!pinned) hovered = false
    }
  }
  function closeOutside(e: Event) {
    if (visible && e.target instanceof Node && !hostEl?.contains(e.target)) {
      pinned = false
      hovered = false
    }
  }
</script>

<svelte:window onpointerdown={closeOutside} />

<!-- svelte-ignore a11y_no_noninteractive_element_to_interactive_role -->
<dfn
  class="gloss"
  class:open={visible}
  bind:this={hostEl}
  tabindex="0"
  role="button"
  aria-expanded={visible}
  onpointerenter={onPointerEnter}
  onpointerleave={onPointerLeave}
  onpointerdown={onPointerDown}
  onfocus={onFocus}
  onblur={onBlur}
  onclick={onClick}
  onkeydown={onKey}
>
  {@render children()}<span
    class="tipbox"
    class:below
    bind:this={tipEl}
    role="tooltip"
    style:transform={`translateX(calc(-50% + ${shiftX}px))`}
  >{tip}</span>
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
    width: max-content;
    max-width: min(24em, calc(100vw - 24px));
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
  .tipbox.below {
    bottom: auto;
    top: calc(100% + 8px);
  }
  .gloss.open .tipbox {
    display: block;
  }
  .gloss:focus-visible {
    outline: 1.5px solid var(--accent);
    outline-offset: 2px;
    border-radius: 3px;
  }
</style>
