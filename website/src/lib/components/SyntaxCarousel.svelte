<script lang="ts">
  // Borderless horizontal carousel version of Playground's `SyntaxWheelChip`:
  // shares the exact sticky-detent transfer function (`slidePosition`), rubber-band
  // overscroll (`SLIDE_GIVE`), 240ms cubic-out settle RAF (`finishScrub`), and
  // continuous `onScrubStart` / `onScrub(g)` / `onScrubEnd(target)` / `onSelect(target)`
  // protocol so dragging, wheeling, or clicking drives `view-morph.ts` at 60fps.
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
      const next = Math.min(last, currentIdx + 1)
      if (next !== currentIdx) animateToIndex(next, 320)
    } else if (e.key === 'ArrowLeft') {
      e.preventDefault()
      const prev = Math.max(0, currentIdx - 1)
      if (prev !== currentIdx) animateToIndex(prev, 320)
    }
  }

  onDestroy(() => {
    clearTimeout(wheelTimer)
    stopSettleRaf()
  })
</script>

<svelte:window onpointerup={() => endDrag(false)} onblur={() => endDrag(false)} />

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

<style>
  .hwheel {
    position: relative;
    height: 30px;
    width: 100%;
    overflow: hidden;
    cursor: ew-resize;
    user-select: none;
    -webkit-user-select: none;
    touch-action: pan-y;
    -webkit-mask-image: linear-gradient(
      90deg,
      transparent 0%,
      #000 14%,
      #000 86%,
      transparent 100%
    );
    mask-image: linear-gradient(
      90deg,
      transparent 0%,
      #000 14%,
      #000 86%,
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
