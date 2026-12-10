<script lang="ts">
  // Scrubbable rolling-wheel syntax switcher:
  // drag up/down or scroll the mouse wheel on the chip to scrub continuously through
  // syntax views with sticky detents (modulating the code morph in real time), or click
  // to open the grouped Dialect / Skin menu.
  import { onDestroy } from 'svelte'
  import { SYNTAX_VIEWS, type SyntaxViewId } from '$lib/editor/syntax-view'
  import {
    SLIDE_GIVE,
    SYNTAX_VIEW_ORDER,
    settleIndex,
    slidePosition
  } from '$lib/editor/view-morph'

  interface Props {
    value: SyntaxViewId
    views?: readonly SyntaxViewId[]
    onScrubStart?: () => boolean | void
    onScrub?: (g: number) => void
    onScrubEnd?: (target: SyntaxViewId) => void
    onSelect: (target: SyntaxViewId) => void
  }

  let {
    value,
    views = SYNTAX_VIEW_ORDER,
    onScrubStart,
    onScrub,
    onScrubEnd,
    onSelect
  }: Props = $props()

  const metaMap = new Map(SYNTAX_VIEWS.map((v) => [v.id, v]))
  const last = $derived(views.length - 1)
  const currentIdx = $derived(Math.max(0, views.indexOf(value)))

  let chipBtn: HTMLButtonElement | undefined
  let menuOpen = $state(false)
  let menuPos = $state<{ top: number; left: number }>({ top: 0, left: 0 })
  let scrubbing = $state(false)
  let popRect = $state<{ left: number; top: number; width: number; height: number } | null>(null)
  let scrubG = $state(0)
  let rawPos = 0
  let drag: { y: number; raw: number; moved: boolean } | null = null
  let justSlid = false
  let wheelTimer: ReturnType<typeof setTimeout> | undefined
  let settleRaf = 0
  let scrubActive = false

  const displayG = $derived(scrubbing ? scrubG : currentIdx)
  const clamp01 = (x: number) => Math.max(0, Math.min(1, x))
  const uExpand = $derived(scrubbing ? clamp01(displayG) : 0)
  const dExpand = $derived(scrubbing ? clamp01(last - displayG) : 0)
  const isNonDefault = $derived(value !== 'disp')

  const dialectItems = $derived(views.filter((id) => metaMap.get(id)?.group === 'dialect'))
  const skinItems = $derived(views.filter((id) => metaMap.get(id)?.group === 'skin'))

  function stopSettle() {
    if (settleRaf) {
      cancelAnimationFrame(settleRaf)
      settleRaf = 0
    }
  }

  function beginScrub(): boolean {
    if (scrubActive) return true
    stopSettle()
    menuOpen = false
    const ok = onScrubStart?.()
    if (ok === false) return false
    scrubActive = true
    scrubbing = true
    if (chipBtn) {
      const r = chipBtn.getBoundingClientRect()
      popRect = { left: r.left, top: r.top, width: r.width, height: r.height }
    }
    rawPos = currentIdx
    scrubG = currentIdx
    return true
  }

  function applySlide(nextRaw: number) {
    if (!beginScrub()) return
    stopSettle()
    const clamped = Math.max(-SLIDE_GIVE, Math.min(last + SLIDE_GIVE, nextRaw))
    rawPos = clamped
    const g = slidePosition(clamped, last)
    scrubG = g
    onScrub?.(g)
  }

  function releaseScrub() {
    if (!scrubActive) return
    stopSettle()
    const fromG = scrubG
    const targetIdx = settleIndex(fromG, last)
    const targetId = views[targetIdx]
    const t0 = performance.now()
    const settleMs = 300
    const step = (now: number) => {
      const k = Math.min(1, (now - t0) / settleMs)
      const e = 1 - Math.pow(1 - k, 3)
      const g = fromG + (targetIdx - fromG) * e
      scrubG = g
      rawPos = g
      onScrub?.(g)
      if (k < 1) {
        settleRaf = requestAnimationFrame(step)
      } else {
        settleRaf = 0
        scrubActive = false
        scrubbing = false
        popRect = null
        onScrubEnd?.(targetId)
      }
    }
    settleRaf = requestAnimationFrame(step)
  }

  function handlePointerDown(e: PointerEvent) {
    if (e.button !== 0) return
    drag = { y: e.clientY, raw: scrubActive ? rawPos : currentIdx, moved: false }
    chipBtn?.setPointerCapture(e.pointerId)
  }

  function handlePointerMove(e: PointerEvent) {
    if (!drag) return
    const dy = e.clientY - drag.y
    if (!drag.moved && Math.abs(dy) < 5) return
    drag.moved = true
    applySlide(drag.raw - dy / 34)
  }

  function handlePointerUp() {
    const d = drag
    drag = null
    justSlid = Boolean(d?.moved)
    if (d?.moved) releaseScrub()
  }

  function handlePointerCancel() {
    if (drag?.moved) releaseScrub()
    drag = null
  }

  function handleWheel(e: WheelEvent) {
    e.preventDefault()
    const cur = scrubActive ? rawPos : currentIdx
    applySlide(cur + e.deltaY / 110)
    clearTimeout(wheelTimer)
    wheelTimer = setTimeout(() => releaseScrub(), 210)
  }

  function handleClick(e: MouseEvent) {
    e.stopPropagation()
    if (justSlid) {
      justSlid = false
      return
    }
    if (!menuOpen && chipBtn) {
      const r = chipBtn.getBoundingClientRect()
      const menuW = 340
      const left = Math.max(8, Math.min(window.innerWidth - menuW - 8, r.right - menuW))
      menuPos = { top: r.bottom + 6, left }
    }
    menuOpen = !menuOpen
  }

  function handleKeyDown(e: KeyboardEvent) {
    if (e.key === 'Escape' && menuOpen) {
      e.stopPropagation()
      menuOpen = false
    }
  }

  function pickFromMenu(id: SyntaxViewId) {
    menuOpen = false
    if (id !== value) onSelect(id)
  }

  onDestroy(() => {
    clearTimeout(wheelTimer)
    stopSettle()
  })
</script>

<svelte:window onkeydown={handleKeyDown} />

<span class="schip-wrap">
  <button
    bind:this={chipBtn}
    type="button"
    class="schip"
    class:busy={scrubbing}
    class:on={menuOpen}
    class:accented={isNonDefault}
    aria-label="Syntax view: {metaMap.get(value)?.label ?? value}. Drag up or down, scroll, or click to switch"
    aria-haspopup="menu"
    aria-expanded={menuOpen}
    title="Drag up/down or scroll wheel to morph continuously · click to pick a view"
    style="--g: {displayG}; --u: {uExpand}; --d: {dExpand};"
    onpointerdown={handlePointerDown}
    onpointermove={handlePointerMove}
    onpointerup={handlePointerUp}
    onpointercancel={handlePointerCancel}
    onwheel={handleWheel}
    onclick={handleClick}
  >
    <!-- Invisible sizer so chip width stays stable as the drum rolls -->
    <span class="schip-size" aria-hidden="true">
      {#each views as id (id)}
        <span class="schip-row">
          <span class="schip-grip">↕</span>
          <span>View: {metaMap.get(id)?.label ?? id}</span>
        </span>
      {/each}
    </span>
    <span
      class="schip-win"
      style={scrubbing && popRect
        ? `position: fixed; left: ${popRect.left}px; width: ${popRect.width}px; top: max(46px, calc(${popRect.top}px - var(--u, 0) * 22px)); bottom: auto; height: calc(${popRect.height}px + (var(--u, 0) + var(--d, 0)) * 22px); z-index: 120;`
        : ''}
    >
      <span class="schip-reel">
        {#each views as id, i (id)}
          <span
            class="schip-row"
            class:cur={Math.round(displayG) === i}
            style="opacity: {Math.max(0, 1 - Math.abs(i - displayG) * 0.62)};"
          >
            <span class="schip-grip" aria-hidden="true">↕</span>
            <span>{metaMap.get(id)?.group === 'skin' ? 'Skin' : 'View'}: {metaMap.get(id)?.label ?? id}</span>
          </span>
        {/each}
      </span>
    </span>
  </button>

  {#if menuOpen}
    <div
      class="schip-shade"
      role="presentation"
      onpointerdown={(e) => {
        e.stopPropagation()
        menuOpen = false
      }}
      onclick={(e) => e.stopPropagation()}
    ></div>
    <div
      class="schip-menu"
      role="menu"
      aria-label="Syntax views"
      style="top: {menuPos.top}px; left: {menuPos.left}px;"
    >
      {#if dialectItems.length > 0}
        <div class="schip-sec">Disp Dialects</div>
        {#each dialectItems as id (id)}
          {@const m = metaMap.get(id)}
          <button
            type="button"
            role="menuitemradio"
            class="schip-opt"
            aria-checked={id === value}
            class:sel={id === value}
            onclick={() => pickFromMenu(id)}
          >
            <span class="schip-opt-name">{m?.label ?? id}</span>
            <span class="schip-opt-sub">{m?.summary ?? ''}</span>
          </button>
        {/each}
      {/if}
      {#if skinItems.length > 0}
        <div class="schip-sec">Familiar Skins (Disp subset)</div>
        {#each skinItems as id (id)}
          {@const m = metaMap.get(id)}
          <button
            type="button"
            role="menuitemradio"
            class="schip-opt"
            aria-checked={id === value}
            class:sel={id === value}
            onclick={() => pickFromMenu(id)}
          >
            <span class="schip-opt-name">{m?.label ?? id}</span>
            <span class="schip-opt-sub">{m?.summary ?? ''}</span>
          </button>
        {/each}
      {/if}
      <div class="schip-hint">Tip: drag up/down or scroll wheel on the chip to scrub live</div>
    </div>
  {/if}
</span>

<style>
  .schip-wrap {
    position: relative;
    display: inline-flex;
    align-items: center;
    z-index: 30;
  }
  .schip {
    position: relative;
    display: block;
    height: 24px;
    padding: 0;
    border: 0;
    background: none;
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    line-height: 22px;
    cursor: ns-resize;
    touch-action: none;
    user-select: none;
    -webkit-user-select: none;
  }
  .schip-size {
    display: grid;
    visibility: hidden;
    height: 24px;
  }
  .schip-size > .schip-row {
    grid-area: 1 / 1;
  }
  .schip-row {
    display: flex;
    align-items: center;
    gap: 0.3rem;
    width: max-content;
    height: 22px;
    padding: 0 0.55rem 0 0.42rem;
    white-space: nowrap;
  }
  .schip-grip {
    font-size: 0.68rem;
    opacity: 0.6;
  }
  .schip-win {
    position: absolute;
    left: 0;
    right: 0;
    top: calc(var(--u, 0) * -22px);
    bottom: calc(var(--d, 0) * -22px);
    overflow: hidden;
    border-radius: 6px;
    border: 1px solid var(--border);
    background: var(--bg-panel);
    transition:
      top 0.16s cubic-bezier(0.2, 0.8, 0.2, 1),
      bottom 0.16s cubic-bezier(0.2, 0.8, 0.2, 1),
      background-color 0.16s,
      border-color 0.16s,
      box-shadow 0.16s;
  }
  .schip:hover .schip-win,
  .schip.on .schip-win {
    border-color: var(--border-strong);
    color: var(--fg);
  }
  .schip.accented .schip-win {
    background: color-mix(in oklab, var(--accent) 14%, var(--bg-panel));
    border-color: color-mix(in oklab, var(--accent) 44%, transparent);
    color: var(--accent);
  }
  .schip.busy .schip-win {
    background: var(--bg-elev);
    border-color: var(--accent);
    box-shadow:
      0 0 0 1px color-mix(in oklab, var(--accent) 35%, transparent),
      0 8px 22px rgb(0 0 0 / 0.22);
    color: var(--fg);
    z-index: 40;
  }
  .schip-reel {
    position: absolute;
    left: 0;
    right: 0;
    top: calc(11px + var(--u, 0) * 22px);
    transform: translateY(calc(-11px - var(--g, 2) * 22px));
    transition: top 0.16s cubic-bezier(0.2, 0.8, 0.2, 1);
  }
  .schip-row.cur {
    font-weight: 600;
  }
  .schip-shade {
    position: fixed;
    inset: 0;
    z-index: 105;
  }
  .schip-menu {
    position: fixed;
    z-index: 110;
    width: 340px;
    max-width: calc(100vw - 16px);
    max-height: calc(100vh - 64px);
    overflow-y: auto;
    white-space: normal;
    padding: 0.35rem;
    border-radius: 8px;
    border: 1px solid var(--border-strong);
    background: var(--bg-elev);
    box-shadow: 0 12px 28px rgb(0 0 0 / 0.24);
    display: flex;
    flex-direction: column;
    gap: 0.12rem;
  }
  .schip-sec {
    font-size: 0.63rem;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.05em;
    color: var(--fg-faint);
    padding: 0.3rem 0.45rem 0.15rem;
  }
  .schip-opt {
    display: flex;
    flex-direction: column;
    align-items: flex-start;
    gap: 0.05rem;
    width: 100%;
    text-align: left;
    padding: 0.3rem 0.48rem;
    border: 1px solid transparent;
    border-radius: 5px;
    background: transparent;
    color: var(--fg);
    cursor: pointer;
  }
  .schip-opt:hover {
    background: var(--bg-panel);
  }
  .schip-opt.sel {
    background: color-mix(in oklab, var(--accent) 14%, transparent);
    border-color: color-mix(in oklab, var(--accent) 38%, transparent);
  }
  .schip-opt-name {
    font-family: var(--font-mono);
    font-size: 0.74rem;
    font-weight: 600;
    color: var(--fg);
  }
  .schip-opt.sel .schip-opt-name {
    color: var(--accent);
  }
  .schip-opt-sub {
    font-size: 0.67rem;
    color: var(--fg-faint);
    line-height: 1.25;
  }
  .schip-hint {
    margin-top: 0.2rem;
    padding: 0.28rem 0.45rem 0.12rem;
    border-top: 1px solid var(--border);
    font-size: 0.65rem;
    color: var(--fg-faint);
  }
</style>
