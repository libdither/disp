<script lang="ts">
  // Borderless horizontal carousel version of Playground's `SyntaxWheelChip`:
  // shares the exact sticky-detent transfer function (`slidePosition`), rubber-band
  // overscroll (`SLIDE_GIVE`), 240ms cubic-out settle RAF (`finishScrub`), and
  // continuous `onScrubStart` / `onScrub(g)` / `onScrubEnd(target)` / `onSelect(target)`
  // protocol so dragging, wheeling, or clicking drives `view-morph.ts` at 60fps.
  import { onDestroy, onMount } from 'svelte'
  import { SYNTAX_VIEWS, SYNTAX_VIEW_ORDER, type SyntaxViewId } from '$lib/editor/syntax-options'
  import SyntaxWheelChip from '$lib/playground/SyntaxWheelChip.svelte'
  import { SLIDE_GIVE, settleIndex, slidePosition } from './wheel-motion'

  interface Props {
    value: SyntaxViewId
    views?: readonly SyntaxViewId[]
    autoplay?: boolean
    showPlay?: boolean
    autoplayIntervalMs?: number
    openHref?: string
    openTitle?: string
    onScrubStart?: () => boolean | void
    onScrub?: (g: number) => void
    onScrubEnd?: (target: SyntaxViewId) => void
    onSelect: (target: SyntaxViewId) => void
  }

  let {
    value,
    views = SYNTAX_VIEW_ORDER,
    autoplay = false,
    showPlay = false,
    autoplayIntervalMs = 3400,
    openHref,
    openTitle = 'Open in Playground',
    onScrubStart,
    onScrub,
    onScrubEnd,
    onSelect
  }: Props = $props()

  const ITEM_W = 84
  const OVERSCROLL_SCALE = 0.28
  const DRAG_THRESHOLD_PX = 5

  const metaMap = new Map(SYNTAX_VIEWS.map((v) => [v.id, v]))
  const last = $derived(Math.max(0, views.length - 1))
  const currentIdx = $derived(Math.max(0, views.indexOf(value)))

  function clamp(x: number, lo: number, hi: number): number {
    return Math.max(lo, Math.min(hi, x))
  }
  function lerp(a: number, b: number, t: number): number {
    return a + (b - a) * t
  }
  function prefersReducedMotion(): boolean {
    return (
      typeof window !== 'undefined' &&
      window.matchMedia?.('(prefers-reduced-motion: reduce)').matches
    )
  }

  let trackEl: HTMLDivElement | undefined
  let scrubbing = $state(false)
  let scrubG = $state(0)
  let rawPos = 0
  let scrubNotified = false
  let drag: {
    pointerId: number
    startX: number
    startRaw: number
    moved: boolean
    captured: boolean
    clickedId: SyntaxViewId | null
  } | null = null
  let settleRaf = 0
  let wheelTimer: ReturnType<typeof setTimeout> | undefined
  let playing = $state(false)
  let autoDir: 1 | -1 = 1
  let autoTimer: ReturnType<typeof setTimeout> | undefined

  function stopAutoTimer() {
    if (autoTimer) {
      clearTimeout(autoTimer)
      autoTimer = undefined
    }
  }

  function stepAutoplay() {
    if (!playing || last <= 0) return
    if (typeof document !== 'undefined' && document.hidden) {
      scheduleAutoplay(autoplayIntervalMs)
      return
    }
    if (scrubbing || settleRaf || drag) {
      scheduleAutoplay(autoplayIntervalMs)
      return
    }
    let next = currentIdx + autoDir
    if (next > last || next < 0) {
      autoDir = autoDir === 1 ? -1 : 1
      next = clamp(currentIdx + autoDir, 0, last)
    }
    if (next !== currentIdx) {
      animateToIndex(next, 520)
    }
    scheduleAutoplay(autoplayIntervalMs)
  }

  function scheduleAutoplay(delayMs: number) {
    stopAutoTimer()
    if (!playing) return
    autoTimer = setTimeout(stepAutoplay, delayMs)
  }

  function pauseAutoplay() {
    if (!playing) return
    playing = false
    stopAutoTimer()
  }

  function takeControl() {
    pauseAutoplay()
    clearTimeout(wheelTimer)
    if (scrubbing) animateToIndex(settleIndex(scrubG, last), 0)
  }

  function togglePlay() {
    if (playing) {
      pauseAutoplay()
    } else {
      playing = true
      scheduleAutoplay(360)
    }
  }

  onMount(() => {
    if (autoplay && !prefersReducedMotion()) {
      playing = true
      scheduleAutoplay(autoplayIntervalMs)
    }
  })

  const displayG = $derived(scrubbing ? scrubG : currentIdx)
  const isContinuous = $derived(scrubbing && Math.abs(displayG - Math.round(displayG)) > 0.06)
  const visG = $derived(
    displayG < 0
      ? displayG * OVERSCROLL_SCALE
      : displayG > last
        ? last + (displayG - last) * OVERSCROLL_SCALE
        : displayG
  )
  const reelOffsetPx = $derived(-(visG * ITEM_W + ITEM_W / 2))

  function stopSettleRaf() {
    if (settleRaf) {
      cancelAnimationFrame(settleRaf)
      settleRaf = 0
    }
  }

  function ensureScrubStarted() {
    stopSettleRaf()
    if (!scrubbing) {
      scrubbing = true
      rawPos = currentIdx
      scrubG = currentIdx
      const ok = onScrubStart?.()
      scrubNotified = ok !== false
    }
  }

  function applySlide(nextRaw: number) {
    ensureScrubStarted()
    const clamped = clamp(nextRaw, -SLIDE_GIVE, last + SLIDE_GIVE)
    rawPos = clamped
    const g = slidePosition(clamped, last)
    scrubG = g
    if (scrubNotified) onScrub?.(g)
  }

  function animateToIndex(targetIdx: number, durMs: number) {
    stopSettleRaf()
    const targetId = views[targetIdx]
    if (!targetId) return

    ensureScrubStarted()
    const fromG = scrubG
    const dur = prefersReducedMotion() ? 0 : durMs

    const commit = () => {
      settleRaf = 0
      const wasNotified = scrubNotified
      scrubNotified = false
      scrubbing = false
      if (wasNotified) onScrubEnd?.(targetId)
      else if (targetId !== value) onSelect(targetId)
    }

    if (dur <= 0 || Math.abs(targetIdx - fromG) < 0.001) {
      scrubG = targetIdx
      rawPos = targetIdx
      if (scrubNotified) onScrub?.(targetIdx)
      commit()
      return
    }

    const t0 = performance.now()
    const step = (now: number) => {
      const k = Math.min(1, (now - t0) / dur)
      const e = 1 - Math.pow(1 - k, 3)
      const g = lerp(fromG, targetIdx, e)
      scrubG = g
      rawPos = g
      if (scrubNotified) onScrub?.(g)
      if (k < 1) {
        settleRaf = requestAnimationFrame(step)
      } else {
        commit()
      }
    }
    settleRaf = requestAnimationFrame(step)
  }

  function finishScrub() {
    if (!scrubbing) return
    const targetIdx = settleIndex(scrubG, last)
    animateToIndex(targetIdx, 240)
  }

  function onPointerDown(e: PointerEvent) {
    if (e.button !== 0) return
    pauseAutoplay()
    clearTimeout(wheelTimer)
    stopSettleRaf()
    const btn = (e.target as HTMLElement | null)?.closest<HTMLElement>('[data-syn]')
    const clickedId = (btn?.dataset.syn as SyntaxViewId | undefined) ?? null
    drag = {
      pointerId: e.pointerId,
      startX: e.clientX,
      startRaw: scrubbing ? rawPos : currentIdx,
      moved: false,
      captured: false,
      clickedId
    }
  }

  function onPointerMove(e: PointerEvent) {
    if (!drag || e.pointerId !== drag.pointerId) return
    const dx = e.clientX - drag.startX
    if (!drag.moved && Math.abs(dx) < DRAG_THRESHOLD_PX) return
    if (!drag.moved) {
      drag.moved = true
      try {
        trackEl?.setPointerCapture(drag.pointerId)
        drag.captured = true
      } catch {
        // ignore synthetic events
      }
    }
    applySlide(drag.startRaw - dx / ITEM_W)
  }

  function endDrag(allowClick: boolean) {
    if (!drag) return
    const d = drag
    drag = null
    if (d.captured) {
      try {
        trackEl?.releasePointerCapture(d.pointerId)
      } catch {
        // ignore
      }
    }
    if (d.moved) {
      finishScrub()
    } else if (allowClick && d.clickedId) {
      const targetIdx = views.indexOf(d.clickedId)
      if (targetIdx >= 0 && d.clickedId !== value) {
        animateToIndex(targetIdx, 360)
      } else if (scrubbing) {
        finishScrub()
      }
    } else if (scrubbing) {
      finishScrub()
    }
  }

  function onWheel(e: WheelEvent) {
    e.preventDefault()
    pauseAutoplay()
    stopSettleRaf()
    const cur = scrubbing ? rawPos : currentIdx
    const delta = Math.abs(e.deltaX) > Math.abs(e.deltaY) ? e.deltaX : e.deltaY
    applySlide(cur + delta / 110)
    clearTimeout(wheelTimer)
    wheelTimer = setTimeout(() => finishScrub(), 200)
  }

  function onKeyDown(e: KeyboardEvent) {
    if (e.key === 'ArrowRight') {
      e.preventDefault()
      pauseAutoplay()
      const next = Math.min(last, currentIdx + 1)
      if (next !== currentIdx) animateToIndex(next, 320)
    } else if (e.key === 'ArrowLeft') {
      e.preventDefault()
      pauseAutoplay()
      const prev = Math.max(0, currentIdx - 1)
      if (prev !== currentIdx) animateToIndex(prev, 320)
    }
  }

  onDestroy(() => {
    stopAutoTimer()
    clearTimeout(wheelTimer)
    stopSettleRaf()
  })
</script>

<svelte:window onpointerup={() => endDrag(false)} onblur={() => endDrag(false)} />

<div class="hwheel-bar">
  {#if autoplay || showPlay}
    <button
      type="button"
      class="hwheel-play"
      class:playing
      aria-pressed={playing}
      aria-label={playing ? 'Pause syntax carousel' : 'Play syntax carousel'}
      title={playing ? 'Pause syntax auto-morph' : 'Play syntax auto-morph'}
      onclick={togglePlay}
    >
      {#if playing}
        <svg viewBox="0 0 12 12" width="11" height="11" aria-hidden="true">
          <rect x="2.2" y="2" width="2.5" height="8" rx="0.7" fill="currentColor" />
          <rect x="7.3" y="2" width="2.5" height="8" rx="0.7" fill="currentColor" />
        </svg>
      {:else}
        <svg viewBox="0 0 12 12" width="11" height="11" aria-hidden="true">
          <path d="M3 2.1 L10.2 6 L3 9.9 Z" fill="currentColor" />
        </svg>
      {/if}
    </button>
  {/if}
  <div
    bind:this={trackEl}
    class="hwheel"
    class:scrubbing
    role="listbox"
    aria-orientation="horizontal"
    aria-label="Syntax view carousel"
    tabindex="0"
    title="Click, drag, or scroll horizontally to morph syntax"
    onpointerdown={onPointerDown}
    onpointermove={onPointerMove}
    onpointerup={() => endDrag(true)}
    onpointercancel={() => endDrag(false)}
    onlostpointercapture={() => endDrag(false)}
    onwheel={onWheel}
    onkeydown={onKeyDown}
  >
    <div class="hwheel-slot" class:cont={isContinuous} aria-hidden="true"></div>
    <div
      class="hwheel-reel"
      class:scrub={scrubbing}
      style="transform: translate3d({reelOffsetPx}px, 0, 0);"
    >
      {#each views as id, i (id)}
        {@const m = metaMap.get(id)}
        {@const isCur = Math.round(clamp(displayG, 0, last)) === i}
        {@const itemOpacity = Math.max(0.24, 1 - Math.abs(i - displayG) * 0.24)}
        <button
          type="button"
          role="option"
          aria-selected={id === value}
          tabindex="-1"
          class="hwheel-item"
          class:cur={isCur}
          data-syn={id}
          title={m?.summary ?? id}
          style="width: {ITEM_W}px; opacity: {itemOpacity};"
        >
          {m?.label ?? id}
        </button>
      {/each}
    </div>
  </div>
  <div class="syntax-menu" onfocusin={takeControl}>
    <SyntaxWheelChip {value} {views} onScrubStart={() => {
      takeControl()
      return onScrubStart?.()
    }} {onScrub} {onScrubEnd} {onSelect} />
  </div>
  {#if openHref}
    <a
      class="hwheel-icon-btn hwheel-open"
      href={openHref}
      aria-label={openTitle}
      title={openTitle}
    >
      <svg viewBox="0 0 12 12" width="11" height="11" aria-hidden="true">
        <path
          d="M3.2 8.8 L8.8 3.2 M4.2 3.2 H8.8 V7.8"
          fill="none"
          stroke="currentColor"
          stroke-width="1.45"
          stroke-linecap="round"
          stroke-linejoin="round"
        />
      </svg>
    </a>
  {/if}
</div>

<style>
  .hwheel-bar {
    display: flex;
    align-items: center;
    gap: 4px;
    width: 100%;
  }
  .syntax-menu { display: flex; width: 26px; }
  .syntax-menu :global(.schip-live) { justify-content: center; }
  .syntax-menu :global(.schip-live > span:first-child) { display: none; }
  .syntax-menu :global(.schip-grip) { font-size: 0.88rem; opacity: 1; }
  .hwheel-play,
  .hwheel-icon-btn {
    flex: 0 0 auto;
    display: inline-flex;
    align-items: center;
    justify-content: center;
    width: 24px;
    height: 24px;
    padding: 0;
    border-radius: 6px;
    border: 1px solid transparent;
    background: transparent;
    color: var(--fg-muted);
    text-decoration: none;
    cursor: pointer;
    transition:
      background-color 0.14s ease,
      border-color 0.14s ease,
      color 0.14s ease;
  }
  .hwheel-play:hover,
  .hwheel-icon-btn:hover {
    background: var(--bg-panel);
    border-color: var(--border);
    color: var(--fg);
    text-decoration: none;
  }
  .hwheel-play:focus-visible,
  .hwheel-icon-btn:focus-visible {
    outline: 1.5px solid var(--accent);
    outline-offset: 2px;
  }
  .hwheel {
    position: relative;
    flex: 1 1 auto;
    min-width: 0;
    height: 30px;
    overflow: hidden;
    cursor: ew-resize;
    user-select: none;
    -webkit-user-select: none;
    touch-action: pan-y;
    -webkit-mask-image: linear-gradient(
      90deg,
      transparent 0%,
      #000 18%,
      #000 82%,
      transparent 100%
    );
    mask-image: linear-gradient(
      90deg,
      transparent 0%,
      #000 18%,
      #000 82%,
      transparent 100%
    );
  }
  .hwheel:focus-visible {
    outline: 1.5px solid var(--accent);
    outline-offset: 2px;
    border-radius: 6px;
  }
  .hwheel-slot {
    position: absolute;
    top: 3px;
    left: 50%;
    width: 78px;
    height: 24px;
    transform: translateX(-50%);
    border-radius: 6px;
    background: color-mix(in oklab, var(--accent) 13%, transparent);
    border: 1px solid color-mix(in oklab, var(--accent) 44%, transparent);
    pointer-events: none;
    transition:
      border-radius 0.14s ease,
      background-color 0.14s ease;
  }
  .hwheel-slot.cont {
    border-radius: 8px;
    background: color-mix(in oklab, var(--accent) 22%, transparent);
  }
  .hwheel-reel {
    position: absolute;
    top: 0;
    left: 50%;
    height: 30px;
    display: flex;
    align-items: center;
    will-change: transform;
    transition: transform 0.24s cubic-bezier(0.22, 1, 0.36, 1);
  }
  .hwheel-reel.scrub {
    transition: none;
  }
  .hwheel-item {
    flex: 0 0 auto;
    height: 30px;
    display: inline-flex;
    align-items: center;
    justify-content: center;
    border: 0;
    background: transparent;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    font-weight: 500;
    color: var(--fg-muted);
    cursor: pointer;
    padding: 0;
    white-space: nowrap;
    transition: color 0.14s ease;
  }
  .hwheel-item:hover {
    color: var(--fg);
  }
  .hwheel-item.cur {
    color: var(--accent);
    font-weight: 600;
  }
</style>
