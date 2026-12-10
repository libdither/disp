<script lang="ts">
  // Compact syntax-view dropdown with an animated sliding selector thumb:
  // click any row in the dropdown to slide the selector and morph the code smoothly,
  // or drag the selector vertically (or scroll) to scrub the syntax morph live.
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

  const ROW_H = 28
  const ROW_GAP = 2
  const ROW_STEP = ROW_H + ROW_GAP
  const DIV_H = 13

  const metaMap = new Map(SYNTAX_VIEWS.map((v) => [v.id, v]))
  const last = $derived(views.length - 1)
  const currentIdx = $derived(Math.max(0, views.indexOf(value)))
  const dialectCount = $derived(views.filter((id) => metaMap.get(id)?.group === 'dialect').length)
  const hasSplit = $derived(dialectCount > 0 && dialectCount < views.length)

  function chipLabel(id: SyntaxViewId): string {
    const m = metaMap.get(id)
    return `${m?.group === 'skin' ? 'Skin' : 'View'}: ${m?.label ?? id}`
  }

  function rowTop(idx: number): number {
    if (!hasSplit || idx < dialectCount) return idx * ROW_STEP
    return idx * ROW_STEP + DIV_H
  }

  function thumbTopForG(g: number): number {
    const clamped = Math.max(-SLIDE_GIVE, Math.min(last + SLIDE_GIVE, g))
    if (clamped <= 0) return clamped * ROW_STEP
    if (clamped >= last) return rowTop(last) + (clamped - last) * ROW_STEP
    const lo = Math.floor(clamped)
    const hi = Math.min(last, lo + 1)
    const frac = clamped - lo
    return rowTop(lo) + (rowTop(hi) - rowTop(lo)) * frac
  }

  function rawGForLocalY(y: number): number {
    const center = y - ROW_H / 2
    if (center <= 0) return Math.max(-SLIDE_GIVE, center / ROW_STEP)
    const lastTop = rowTop(last)
    if (center >= lastTop) return Math.min(last + SLIDE_GIVE, last + (center - lastTop) / ROW_STEP)
    for (let i = 0; i < last; i++) {
      const a = rowTop(i)
      const b = rowTop(i + 1)
      if (center >= a && center <= b) {
        return i + (center - a) / Math.max(1, b - a)
      }
    }
    return currentIdx
  }

  function idxForLocalY(y: number): number {
    let best = 0
    let bestDist = Infinity
    for (let i = 0; i <= last; i++) {
      const d = Math.abs(y - (rowTop(i) + ROW_H / 2))
      if (d < bestDist) {
        bestDist = d
        best = i
      }
    }
    return best
  }

  /// Move dropdown onto `document.body` so it floats cleanly above headers and `overflow-x: auto` bars.
  function portal(node: HTMLElement) {
    document.body.appendChild(node)
    return {
      destroy() {
        node.remove()
      }
    }
  }

  let chipBtn: HTMLButtonElement | undefined
  let tapeEl = $state<HTMLDivElement | undefined>(undefined)
  let menuOpen = $state(false)
  let menuPos = $state<{ top: number; left: number }>({ top: 0, left: 0 })
  let scrubbing = $state(false)
  let scrubG = $state(0)
  let hotIdx = $state<number | null>(null)
  let rawPos = 0
  let tapeDrag: { startY: number; startIdx: number; moved: boolean } | null = null
  let wheelTimer: ReturnType<typeof setTimeout> | undefined
  let settleRaf = 0
  let scrubActive = false

  const displayG = $derived(scrubbing ? scrubG : currentIdx)
  const thumbTop = $derived(thumbTopForG(displayG))
  const totalTapeH = $derived(rowTop(last) + ROW_H)
  const isNonDefault = $derived(value !== 'disp')
  const isContinuous = $derived(scrubbing && Math.abs(displayG - Math.round(displayG)) > 0.06)

  function stopSettle() {
    if (settleRaf) {
      cancelAnimationFrame(settleRaf)
      settleRaf = 0
    }
  }

  function beginScrub(): boolean {
    if (scrubActive) {
      stopSettle()
      return true
    }
    stopSettle()
    const ok = onScrubStart?.()
    if (ok === false) return false
    scrubActive = true
    scrubbing = true
    rawPos = currentIdx
    scrubG = currentIdx
    return true
  }

  function applySlide(nextRaw: number) {
    if (!beginScrub()) return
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
    const settleMs = 260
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
        onScrubEnd?.(targetId)
      }
    }
    settleRaf = requestAnimationFrame(step)
  }

  function toggleMenu(e: MouseEvent) {
    e.stopPropagation()
    if (!menuOpen && chipBtn) {
      const r = chipBtn.getBoundingClientRect()
      const menuW = 166
      const left = Math.max(8, Math.min(window.innerWidth - menuW - 8, r.right - menuW))
      menuPos = { top: r.bottom + 5, left }
    }
    menuOpen = !menuOpen
  }

  function handleWheel(e: WheelEvent) {
    e.preventDefault()
    const cur = scrubActive ? rawPos : currentIdx
    applySlide(cur + e.deltaY / 110)
    clearTimeout(wheelTimer)
    wheelTimer = setTimeout(() => releaseScrub(), 200)
  }

  function tapePointerDown(e: PointerEvent) {
    if (e.button !== 0 || !tapeEl) return
    e.stopPropagation()
    const y = e.clientY - tapeEl.getBoundingClientRect().top
    tapeDrag = { startY: e.clientY, startIdx: idxForLocalY(y), moved: false }
    tapeEl.setPointerCapture(e.pointerId)
  }

  function tapePointerMove(e: PointerEvent) {
    if (!tapeEl) return
    const y = e.clientY - tapeEl.getBoundingClientRect().top
    hotIdx = idxForLocalY(y)
    if (!tapeDrag) return
    if (!tapeDrag.moved && Math.abs(e.clientY - tapeDrag.startY) < 5) return
    tapeDrag.moved = true
    applySlide(rawGForLocalY(y))
  }

  function tapePointerUp(e: PointerEvent) {
    const d = tapeDrag
    tapeDrag = null
    if (!d) return
    if (d.moved) {
      releaseScrub()
      return
    }
    const y = tapeEl ? e.clientY - tapeEl.getBoundingClientRect().top : 0
    const idx = tapeEl ? idxForLocalY(y) : d.startIdx
    const targetId = views[idx]
    if (targetId && targetId !== value) {
      onSelect(targetId)
    }
  }

  function tapePointerCancel() {
    if (tapeDrag?.moved) releaseScrub()
    tapeDrag = null
  }

  function handleKeyDown(e: KeyboardEvent) {
    if (!menuOpen) return
    if (e.key === 'Escape') {
      e.stopPropagation()
      menuOpen = false
    } else if (e.key === 'ArrowDown') {
      e.preventDefault()
      const next = Math.min(last, currentIdx + 1)
      if (next !== currentIdx) onSelect(views[next])
    } else if (e.key === 'ArrowUp') {
      e.preventDefault()
      const prev = Math.max(0, currentIdx - 1)
      if (prev !== currentIdx) onSelect(views[prev])
    }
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
    class:on={menuOpen}
    class:accented={isNonDefault}
    aria-label="Syntax view: {metaMap.get(value)?.label ?? value}"
    aria-haspopup="listbox"
    aria-expanded={menuOpen}
    title="Switch syntax view (click to open selector · scroll to morph)"
    onwheel={handleWheel}
    onclick={toggleMenu}
  >
    <!-- Invisible sizer locks chip width across all labels -->
    <span class="schip-size" aria-hidden="true">
      {#each views as id (id)}
        <span class="schip-face">
          <span>{chipLabel(id)}</span>
          <span class="schip-caret">▾</span>
        </span>
      {/each}
    </span>
    <span class="schip-face schip-live">
      <span>{chipLabel(value)}</span>
      <span class="schip-caret" class:open={menuOpen} aria-hidden="true">▾</span>
    </span>
  </button>

  {#if menuOpen}
    <div
      use:portal
      class="schip-shade"
      role="presentation"
      onpointerdown={(e) => {
        e.stopPropagation()
        menuOpen = false
      }}
      onclick={(e) => e.stopPropagation()}
    ></div>
    <div
      use:portal
      class="schip-menu"
      role="listbox"
      aria-label="Syntax views"
      style="top: {menuPos.top}px; left: {menuPos.left}px;"
      onwheel={handleWheel}
    >
      <!-- svelte-ignore a11y_no_static_element_interactions -->
      <div
        bind:this={tapeEl}
        class="schip-tape"
        title={hotIdx != null ? (metaMap.get(views[hotIdx])?.summary ?? '') : ''}
        style="height: {totalTapeH}px;"
        onpointerdown={tapePointerDown}
        onpointermove={tapePointerMove}
        onpointerup={tapePointerUp}
        onpointercancel={tapePointerCancel}
        onpointerleave={() => (hotIdx = null)}
      >
        <div
          class="schip-thumb"
          class:scrub={scrubbing}
          class:cont={isContinuous}
          style="transform: translateY({thumbTop}px);"
          aria-hidden="true"
        ></div>

        {#if hasSplit}
          <div
            class="schip-div"
            style="top: {dialectCount * ROW_STEP + Math.floor(DIV_H / 2) - 1}px;"
            aria-hidden="true"
          ></div>
        {/if}

        {#each views as id, i (id)}
          {@const m = metaMap.get(id)}
          <div
            role="option"
            aria-selected={id === value}
            class="schip-opt"
            class:sel={Math.round(displayG) === i}
            class:hot={hotIdx === i && Math.round(displayG) !== i}
            title={m?.summary ?? id}
            style="top: {rowTop(i)}px; height: {ROW_H}px;"
          >
            <span class="schip-opt-name">{m?.label ?? id}</span>
            <span class="schip-opt-tag">{m?.group === 'dialect' ? 'dialect' : 'skin'}</span>
          </div>
        {/each}
      </div>
    </div>
  {/if}
</span>

<style>
  .schip-wrap {
    position: relative;
    display: inline-flex;
    align-items: center;
  }
  .schip {
    position: relative;
    display: block;
    height: 24px;
    padding: 0;
    border: 1px solid var(--border);
    border-radius: 6px;
    background: var(--bg-panel);
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    line-height: 22px;
    cursor: pointer;
    user-select: none;
    -webkit-user-select: none;
    transition: background-color 0.15s, border-color 0.15s, color 0.15s;
  }
  .schip:hover,
  .schip.on {
    border-color: var(--border-strong);
    color: var(--fg);
  }
  .schip.accented {
    background: color-mix(in oklab, var(--accent) 14%, var(--bg-panel));
    border-color: color-mix(in oklab, var(--accent) 44%, transparent);
    color: var(--accent);
  }
  .schip-size {
    display: grid;
    visibility: hidden;
    height: 22px;
  }
  .schip-size > .schip-face {
    grid-area: 1 / 1;
  }
  .schip-face {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.35rem;
    height: 22px;
    padding: 0 0.45rem 0 0.52rem;
    white-space: nowrap;
    font-weight: 600;
  }
  .schip-live {
    position: absolute;
    inset: 0;
  }
  .schip-caret {
    font-size: 0.68rem;
    opacity: 0.65;
    transition: transform 0.18s cubic-bezier(0.2, 0.8, 0.2, 1);
  }
  .schip-caret.open {
    transform: rotate(180deg);
  }
  .schip-shade {
    position: fixed;
    inset: 0;
    z-index: 210;
  }
  .schip-menu {
    position: fixed;
    z-index: 220;
    width: 166px;
    padding: 5px;
    border-radius: 9px;
    border: 1px solid var(--border-strong);
    background: var(--bg-elev);
    box-shadow: 0 10px 26px rgb(0 0 0 / 0.22);
    user-select: none;
    -webkit-user-select: none;
  }
  .schip-tape {
    position: relative;
    width: 100%;
    cursor: pointer;
    touch-action: none;
  }
  .schip-thumb {
    position: absolute;
    left: 0;
    right: 0;
    top: 0;
    height: 28px;
    border-radius: 6px;
    background: color-mix(in oklab, var(--accent) 16%, transparent);
    border: 1px solid color-mix(in oklab, var(--accent) 48%, transparent);
    box-shadow: 0 1px 6px -2px color-mix(in oklab, var(--accent) 55%, transparent);
    pointer-events: none;
    transition:
      transform 0.26s cubic-bezier(0.26, 1.35, 0.45, 1),
      border-radius 0.2s ease,
      background-color 0.15s ease;
  }
  .schip-thumb.scrub {
    transition: border-radius 0.15s ease, background-color 0.15s ease;
  }
  .schip-thumb.cont {
    border-radius: 9px;
    background: color-mix(in oklab, var(--accent) 22%, transparent);
  }
  .schip-div {
    position: absolute;
    left: 6px;
    right: 6px;
    height: 1px;
    background: var(--border);
    pointer-events: none;
  }
  .schip-opt {
    position: absolute;
    left: 0;
    right: 0;
    display: flex;
    align-items: center;
    justify-content: space-between;
    padding: 0 0.55rem;
    border-radius: 6px;
    pointer-events: none;
    transition: background-color 0.12s ease;
  }
  .schip-opt.hot {
    background: color-mix(in oklab, var(--bg-panel-hover) 70%, transparent);
  }
  .schip-opt-name {
    font-family: var(--font-mono);
    font-size: 0.75rem;
    font-weight: 500;
    color: var(--fg);
    transition: color 0.14s ease;
  }
  .schip-opt.sel .schip-opt-name {
    color: var(--accent);
    font-weight: 600;
  }
  .schip-opt-tag {
    font-size: 0.62rem;
    color: var(--fg-faint);
    opacity: 0.75;
  }
  .schip-opt.sel .schip-opt-tag {
    color: var(--accent);
    opacity: 0.85;
  }
</style>
