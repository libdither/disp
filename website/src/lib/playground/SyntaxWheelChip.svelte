<script lang="ts" module>
  export interface WheelChipItem<K extends string = string> {
    id: K
    label: string
    summary?: string
  }
</script>

<script lang="ts" generics="T extends string = SyntaxViewId">
  // Unified same-width wheel-chip dropdown (used for Playground syntax views and
  // homepage presets):
  // - Click closed chip: expands above & below around the selected item (clamped to viewport,
  //   scrollable if tight) and stays stationary while you click or scrub inside it.
  // - Drag or scroll closed chip: opens a bounded rolling drum (up to 3 rows, no blank rows)
  //   that scrubs live and collapses cleanly on release.
  import { onDestroy, tick } from 'svelte'
  import { SYNTAX_VIEWS, type SyntaxViewId } from '$lib/editor/syntax-view'
  import {
    SLIDE_GIVE,
    SYNTAX_VIEW_ORDER,
    settleIndex,
    slidePosition
  } from '$lib/editor/view-morph'

  interface Props {
    value: T
    /** Syntax-view ids (Playground default). Ignored when `items` is supplied. */
    views?: readonly T[]
    /** Optional generic item list so any selector can reuse this exact wheel chip. */
    items?: readonly WheelChipItem<T>[]
    /** Optional index after which to draw a subtle horizontal divider inside the menu. */
    splitAfter?: number | null
    /** Optional default id (when `accentWhenNonDefault` is true, other values get accent tint). */
    defaultId?: T
    accentWhenNonDefault?: boolean
    ariaLabel?: string
    chipTitle?: string
    onScrubStart?: () => boolean | void
    onScrub?: (g: number) => void
    onScrubEnd?: (target: T) => void
    onSelect: (target: T) => void
  }

  let {
    value,
    views = SYNTAX_VIEW_ORDER as unknown as readonly T[],
    items,
    splitAfter,
    defaultId = 'disp' as T,
    accentWhenNonDefault = true,
    ariaLabel,
    chipTitle = 'Switch syntax view (click to expand · drag or scroll to morph)',
    onScrubStart,
    onScrub,
    onScrubEnd,
    onSelect
  }: Props = $props()

  const ROW_H = 22
  const PAD_EDGE = 6
  const DRUM_OVERSCROLL_SCALE = 0.28
  const MENU_DRAG_PX = 8

  type Mode = 'idle' | 'drum' | 'menu'
  interface AnchorRect {
    left: number
    top: number
    width: number
    height: number
    bottom: number
  }
  interface FrozenGeo {
    mode: 'drum' | 'menu'
    a: AnchorRect
    rowsUp: number
    rowsDown: number
    fullH: number
    targetTop: number
    targetH: number
    scrollable: boolean
    openIdx: number
    closeIdx: number
    initScroll: number
    closeScroll: number
    closing: boolean
  }

  const metaMap = new Map(SYNTAX_VIEWS.map((v) => [v.id, v]))
  const resolvedItems = $derived<readonly WheelChipItem<T>[]>(
    items ??
      views.map((id) => {
        const m = metaMap.get(id as unknown as SyntaxViewId)
        return {
          id,
          label: `${m?.group === 'skin' ? 'Skin' : 'View'}: ${m?.label ?? id}`,
          summary: m?.summary
        }
      })
  )
  const itemIds = $derived(resolvedItems.map((it) => it.id))
  const itemById = $derived(new Map(resolvedItems.map((it) => [it.id, it])))
  const last = $derived(Math.max(0, resolvedItems.length - 1))
  const currentIdx = $derived(Math.max(0, itemIds.indexOf(value)))
  const resolvedSplitAfter = $derived.by<number | null>(() => {
    if (splitAfter !== undefined) return splitAfter
    if (items) return null
    const dc = views.filter((id) => metaMap.get(id as unknown as SyntaxViewId)?.group === 'dialect').length
    return dc > 0 && dc < views.length ? dc - 1 : null
  })
  const isNonDefault = $derived(accentWhenNonDefault && value !== defaultId)

  function clamp(x: number, lo: number, hi: number): number {
    return Math.max(lo, Math.min(hi, x))
  }
  function lerp(a: number, b: number, t: number): number {
    return a + (b - a) * t
  }
  function chipLabel(id: T): string {
    return itemById.get(id)?.label ?? String(id)
  }
  function prefersReducedMotion(): boolean {
    return (
      typeof window !== 'undefined' &&
      window.matchMedia?.('(prefers-reduced-motion: reduce)').matches
    )
  }

  /// Move floating container onto `document.body` so it clears headers and `overflow-x: auto` bars.
  function portal(node: HTMLElement) {
    document.body.appendChild(node)
    return {
      destroy() {
        node.remove()
      }
    }
  }

  let chipBtn: HTMLButtonElement | undefined
  let popEl = $state<HTMLDivElement | undefined>(undefined)
  let reelEl = $state<HTMLDivElement | undefined>(undefined)

  let mode = $state<Mode>('idle')
  let geo = $state<FrozenGeo | null>(null)
  let openK = $state(0)
  let scrollReady = $state(false)
  let scrubbing = $state(false)
  let scrubG = $state(0)
  let hotIdx = $state<number | null>(null)

  let rawPos = 0
  let scrubNotified = false
  let chipDrag: { startY: number; startRaw: number; moved: boolean } | null = null
  let menuDrag: { startY: number; moved: boolean } | null = null
  let openRaf = 0
  let settleRaf = 0
  let wheelTimer: ReturnType<typeof setTimeout> | undefined

  const displayG = $derived(scrubbing ? scrubG : currentIdx)
  const isContinuous = $derived(scrubbing && Math.abs(displayG - Math.round(displayG)) > 0.06)

  const layout = $derived.by(() => {
    if (!geo) return null
    const { a } = geo
    if (geo.mode === 'drum') {
      const upRows = clamp(displayG, 0, geo.rowsUp)
      const downRows = clamp(last - displayG, 0, geo.rowsDown)
      const uPx = openK * upRows * ROW_H
      const dPx = openK * downRows * ROW_H
      const gVis =
        displayG < 0
          ? displayG * DRUM_OVERSCROLL_SCALE
          : displayG > last
            ? last + (displayG - last) * DRUM_OVERSCROLL_SCALE
            : displayG
      return {
        left: a.left,
        width: a.width,
        top: a.top - uPx,
        height: a.height + uPx + dPx,
        reelTop: uPx - gVis * ROW_H,
        drumSlotTop: uPx + 1,
        drumSlotOpacity: openK,
        thumbOpacity: 0
      }
    }
    const curTop = lerp(a.top, geo.targetTop, openK)
    const curH = lerp(a.height, geo.targetH, openK)
    const refIdx = geo.closing ? geo.closeIdx : geo.openIdx
    const refScroll = geo.closing ? geo.closeScroll : geo.initScroll
    const reelTop = scrollReady ? 0 : lerp(-refIdx * ROW_H, -refScroll, openK)
    return {
      left: a.left,
      width: a.width,
      top: curTop,
      height: curH,
      reelTop,
      drumSlotTop: 1,
      drumSlotOpacity: 0,
      thumbOpacity: openK
    }
  })

  function stopOpenRaf() {
    if (openRaf) {
      cancelAnimationFrame(openRaf)
      openRaf = 0
    }
  }
  function stopSettleRaf() {
    if (settleRaf) {
      cancelAnimationFrame(settleRaf)
      settleRaf = 0
    }
  }
  function stopAllAnims() {
    stopOpenRaf()
    stopSettleRaf()
  }

  function computeFrozenGeo(nextMode: 'drum' | 'menu'): FrozenGeo | null {
    if (!chipBtn) return null
    const r = chipBtn.getBoundingClientRect()
    const a: AnchorRect = {
      left: r.left,
      top: r.top,
      width: r.width,
      height: r.height,
      bottom: r.bottom
    }
    const vh = window.innerHeight
    const availUp = Math.max(0, Math.floor(a.top - PAD_EDGE))
    const availDown = Math.max(0, Math.floor(vh - PAD_EDGE - a.bottom))
    const fullH = itemIds.length * ROW_H + 2

    if (nextMode === 'drum') {
      const capUp = Math.floor(availUp / ROW_H)
      const capDown = Math.floor(availDown / ROW_H)
      let rowsUp = Math.min(1, capUp)
      let rowsDown = Math.min(1, capDown)
      if (rowsUp === 0) rowsDown = Math.min(2, capDown)
      else if (rowsDown === 0) rowsUp = Math.min(2, capUp)
      return {
        mode: 'drum',
        a,
        rowsUp,
        rowsDown,
        fullH,
        targetTop: a.top - rowsUp * ROW_H,
        targetH: a.height + (rowsUp + rowsDown) * ROW_H,
        scrollable: false,
        openIdx: currentIdx,
        closeIdx: currentIdx,
        initScroll: 0,
        closeScroll: 0,
        closing: false
      }
    }

    const maxAvailH = Math.max(a.height, vh - PAD_EDGE * 2)
    const targetH = Math.min(fullH, maxAvailH)
    const scrollable = targetH < fullH - 1
    const openIdx = currentIdx
    const idealTop = a.top - openIdx * ROW_H
    const targetTop = clamp(idealTop, PAD_EDGE, Math.max(PAD_EDGE, vh - PAD_EDGE - targetH))
    const initScroll = scrollable
      ? clamp(targetTop + openIdx * ROW_H - a.top, 0, fullH - targetH)
      : 0

    return {
      mode: 'menu',
      a,
      rowsUp: 0,
      rowsDown: 0,
      fullH,
      targetTop,
      targetH,
      scrollable,
      openIdx,
      closeIdx: openIdx,
      initScroll,
      closeScroll: initScroll,
      closing: false
    }
  }

  function unmountPop() {
    stopOpenRaf()
    scrollReady = false
    hotIdx = null
    menuDrag = null
    geo = null
    openK = 0
    mode = 'idle'
  }

  function animateOpenToOne(durMs: number) {
    stopOpenRaf()
    const startK = openK
    const dur = prefersReducedMotion() ? 0 : durMs
    if (dur <= 0 || startK >= 0.999) {
      openK = 1
      if (geo?.scrollable) {
        scrollReady = true
        tick().then(() => {
          if (popEl && geo) popEl.scrollTop = geo.initScroll
        })
      }
      return
    }
    const t0 = performance.now()
    const step = (now: number) => {
      const k = Math.min(1, (now - t0) / dur)
      openK = lerp(startK, 1, 1 - Math.pow(1 - k, 3))
      if (k < 1) {
        openRaf = requestAnimationFrame(step)
      } else {
        openRaf = 0
        if (geo?.scrollable) {
          scrollReady = true
          tick().then(() => {
            if (popEl && geo) popEl.scrollTop = geo.initScroll
          })
        }
      }
    }
    openRaf = requestAnimationFrame(step)
  }

  function openPop(nextMode: 'drum' | 'menu') {
    const nextGeo = computeFrozenGeo(nextMode)
    if (!nextGeo) return
    geo = nextGeo
    mode = nextMode
    scrollReady = false
    openK = 0
    animateOpenToOne(nextMode === 'menu' ? 175 : 135)
  }

  function abortActiveScrub(commitTarget?: T) {
    clearTimeout(wheelTimer)
    stopSettleRaf()
    if (!scrubbing) return
    const wasNotified = scrubNotified
    const fallbackId = commitTarget ?? itemIds[settleIndex(scrubG, last)]
    scrubNotified = false
    scrubbing = false
    if (wasNotified && fallbackId) onScrubEnd?.(fallbackId)
  }

  function closeMenuAnimated() {
    if (mode !== 'menu' || !geo) return
    if (geo.closing) {
      // Already closing: let an active close RAF finish; if none is running, clean up now.
      if (!openRaf) unmountPop()
      return
    }
    abortActiveScrub(value)
    stopOpenRaf()
    geo = {
      ...geo,
      closing: true,
      closeIdx: currentIdx,
      closeScroll: popEl ? popEl.scrollTop : 0
    }
    scrollReady = false
    const startK = openK
    const dur = prefersReducedMotion() ? 0 : 145
    if (dur <= 0 || startK <= 0.001) {
      unmountPop()
      return
    }
    const t0 = performance.now()
    const step = (now: number) => {
      const k = Math.min(1, (now - t0) / dur)
      openK = startK * (1 - (1 - Math.pow(1 - k, 3)))
      if (k < 1) {
        openRaf = requestAnimationFrame(step)
      } else {
        openRaf = 0
        unmountPop()
      }
    }
    openRaf = requestAnimationFrame(step)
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

  function finishScrub(collapsePop: boolean) {
    if (!scrubbing) {
      if (collapsePop && mode === 'drum') unmountPop()
      return
    }
    stopSettleRaf()
    // Only drum collapse animates `openK` — never kill an open/close menu animation!
    if (collapsePop) stopOpenRaf()
    const fromG = scrubG
    const fromOpen = openK
    const targetIdx = settleIndex(fromG, last)
    const targetId = itemIds[targetIdx]
    const dur = prefersReducedMotion() ? 0 : 240

    const commit = () => {
      settleRaf = 0
      const wasNotified = scrubNotified
      scrubNotified = false
      scrubbing = false
      if (targetId) {
        if (wasNotified) onScrubEnd?.(targetId)
        else if (targetId !== value) onSelect(targetId)
      }
      if (collapsePop) unmountPop()
    }

    if (dur <= 0) {
      scrubG = targetIdx
      rawPos = targetIdx
      if (collapsePop) openK = 0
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
      if (collapsePop) openK = fromOpen * (1 - e)
      if (scrubNotified) onScrub?.(g)
      if (k < 1) {
        settleRaf = requestAnimationFrame(step)
      } else {
        commit()
      }
    }
    settleRaf = requestAnimationFrame(step)
  }

  // ---- Closed chip interactions: drag -> bounded drum, click -> stationary expanded menu ----
  function endChipDrag(allowClick: boolean) {
    if (!chipDrag) return
    const d = chipDrag
    chipDrag = null
    if (d.moved) {
      finishScrub(true)
    } else if (allowClick) {
      if (mode === 'drum') {
        clearTimeout(wheelTimer)
        stopAllAnims()
        const targetId = itemIds[settleIndex(scrubG, last)]
        const wasNotified = scrubNotified
        scrubNotified = false
        scrubbing = false
        if (wasNotified && targetId) onScrubEnd?.(targetId)
        unmountPop()
      }
      openPop('menu')
    } else if (mode === 'drum') {
      finishScrub(true)
    }
  }

  function chipPointerDown(e: PointerEvent) {
    if (e.button !== 0 || mode === 'menu') return
    clearTimeout(wheelTimer)
    chipDrag = { startY: e.clientY, startRaw: scrubbing ? rawPos : currentIdx, moved: false }
    try {
      chipBtn?.setPointerCapture(e.pointerId)
    } catch {
      // ignore synthetic events without active pointer id
    }
  }

  function chipPointerMove(e: PointerEvent) {
    if (!chipDrag) return
    const dy = e.clientY - chipDrag.startY
    if (!chipDrag.moved && Math.abs(dy) < 5) return
    const firstMove = !chipDrag.moved
    chipDrag.moved = true
    if (firstMove) {
      clearTimeout(wheelTimer)
      stopSettleRaf()
      if (mode === 'idle') openPop('drum')
      else if (mode === 'drum' && openK < 0.999) animateOpenToOne(135)
    }
    applySlide(chipDrag.startRaw - dy / 32)
  }

  function chipClick(e: MouseEvent) {
    // Handle keyboard activation (Enter / Space) where pointerdown does not fire
    if (e.detail !== 0) return
    e.stopPropagation()
    if (mode === 'menu') closeMenuAnimated()
    else if (mode === 'idle') openPop('menu')
  }

  // ---- Open menu interactions: click row (container locked!), drag scrub, re-click to close ----
  function menuGAtClientY(clientY: number): number {
    if (!reelEl) return currentIdx
    const y = clientY - reelEl.getBoundingClientRect().top
    return clamp((y - ROW_H / 2) / ROW_H, -SLIDE_GIVE, last + SLIDE_GIVE)
  }
  function menuIdxAtClientY(clientY: number): number {
    if (!reelEl) return currentIdx
    const y = clientY - reelEl.getBoundingClientRect().top
    return clamp(Math.floor(y / ROW_H), 0, last)
  }

  function popPointerDown(e: PointerEvent) {
    if (mode !== 'menu' || geo?.closing || e.button !== 0 || !popEl) return
    if (geo?.scrollable && e.offsetX > popEl.clientWidth - 2) return
    e.stopPropagation()
    menuDrag = { startY: e.clientY, moved: false }
    try {
      popEl.setPointerCapture(e.pointerId)
    } catch {
      // ignore synthetic events
    }
  }

  function popPointerMove(e: PointerEvent) {
    if (mode !== 'menu' || geo?.closing) return
    hotIdx = menuIdxAtClientY(e.clientY)
    if (!menuDrag) return
    if (!menuDrag.moved && Math.abs(e.clientY - menuDrag.startY) < MENU_DRAG_PX) return
    menuDrag.moved = true
    applySlide(menuGAtClientY(e.clientY))
  }

  function endMenuDrag(e: PointerEvent | null, cancelled: boolean) {
    if (!menuDrag) return
    const d = menuDrag
    menuDrag = null
    if (d.moved) {
      finishScrub(false)
      return
    }
    if (cancelled || !e || geo?.closing) return
    const idx = menuIdxAtClientY(e.clientY)
    const targetId = itemIds[idx]
    if (!targetId) return
    if (targetId === value) {
      closeMenuAnimated()
    } else {
      abortActiveScrub(targetId)
      onSelect(targetId)
      if (scrollReady && popEl) {
        const opt = popEl.querySelectorAll<HTMLElement>('[role="option"]')[idx]
        opt?.scrollIntoView({ block: 'nearest' })
      }
    }
  }

  function handleWheel(e: WheelEvent) {
    if (mode === 'menu' && (geo?.scrollable || geo?.closing)) return
    e.preventDefault()
    stopSettleRaf()
    if (mode === 'idle') openPop('drum')
    else if (mode === 'drum' && openK < 0.999) animateOpenToOne(135)
    const cur = scrubbing ? rawPos : currentIdx
    applySlide(cur + e.deltaY / 110)
    clearTimeout(wheelTimer)
    wheelTimer = setTimeout(() => finishScrub(mode === 'drum'), 200)
  }

  function handleKeyDown(e: KeyboardEvent) {
    if (mode !== 'menu') return
    if (e.key === 'Escape') {
      e.stopPropagation()
      closeMenuAnimated()
    } else if (e.key === 'ArrowDown') {
      e.preventDefault()
      if (geo?.closing) return
      const next = Math.min(last, currentIdx + 1)
      if (next !== currentIdx) {
        abortActiveScrub(itemIds[next])
        onSelect(itemIds[next])
        if (scrollReady && popEl) {
          popEl.querySelectorAll<HTMLElement>('[role="option"]')[next]?.scrollIntoView({
            block: 'nearest'
          })
        }
      }
    } else if (e.key === 'ArrowUp') {
      e.preventDefault()
      if (geo?.closing) return
      const prev = Math.max(0, currentIdx - 1)
      if (prev !== currentIdx) {
        abortActiveScrub(itemIds[prev])
        onSelect(itemIds[prev])
        if (scrollReady && popEl) {
          popEl.querySelectorAll<HTMLElement>('[role="option"]')[prev]?.scrollIntoView({
            block: 'nearest'
          })
        }
      }
    }
  }

  function handleWindowPointerUp() {
    if (chipDrag) endChipDrag(false)
    if (menuDrag) endMenuDrag(null, true)
  }
  function handleWindowBlur() {
    if (chipDrag) endChipDrag(false)
    if (menuDrag) endMenuDrag(null, true)
  }
  function handleWindowResize() {
    if (mode === 'menu') unmountPop()
  }

  onDestroy(() => {
    clearTimeout(wheelTimer)
    stopAllAnims()
  })
</script>

<svelte:window
  onkeydown={handleKeyDown}
  onpointerup={handleWindowPointerUp}
  onblur={handleWindowBlur}
  onresize={handleWindowResize}
/>

<span class="schip-wrap">
  <button
    bind:this={chipBtn}
    type="button"
    class="schip"
    class:accented={isNonDefault}
    class:hidden-drum={mode === 'drum'}
    class:hidden-menu={mode === 'menu'}
    aria-label={ariaLabel ?? chipLabel(value)}
    aria-haspopup="listbox"
    aria-expanded={mode === 'menu'}
    title={chipTitle}
    onpointerdown={chipPointerDown}
    onpointermove={chipPointerMove}
    onpointerup={() => endChipDrag(true)}
    onpointercancel={() => endChipDrag(false)}
    onlostpointercapture={() => endChipDrag(false)}
    onclick={chipClick}
    onwheel={handleWheel}
  >
    <!-- Invisible sizer locks chip width across all labels -->
    <span class="schip-size" aria-hidden="true">
      {#each resolvedItems as item (item.id)}
        <span class="schip-face">
          <span>{item.label}</span>
          <span class="schip-grip">↕</span>
        </span>
      {/each}
    </span>
    <span class="schip-face schip-live">
      <span>{chipLabel(value)}</span>
      <span class="schip-grip" aria-hidden="true">↕</span>
    </span>
  </button>

  {#if mode === 'menu'}
    <div
      use:portal
      class="schip-shade"
      role="presentation"
      onpointerdown={(e) => {
        e.stopPropagation()
        closeMenuAnimated()
      }}
      onclick={(e) => e.stopPropagation()}
    ></div>
  {/if}

  {#if mode !== 'idle' && layout && geo}
    <div
      use:portal
      bind:this={popEl}
      class="schip-pop"
      class:drum-mode={mode === 'drum'}
      class:menu-mode={mode === 'menu'}
      class:closing={geo.closing}
      class:scrollable={scrollReady}
      role="listbox"
      tabindex={mode === 'menu' ? -1 : undefined}
      aria-label={ariaLabel ?? 'Options'}
      title={mode === 'menu' && hotIdx != null ? (resolvedItems[hotIdx]?.summary ?? '') : ''}
      style="left: {layout.left}px; top: {layout.top}px; width: {layout.width}px; height: {layout.height}px;"
      onpointerdown={popPointerDown}
      onpointermove={popPointerMove}
      onpointerup={(e) => endMenuDrag(e, false)}
      onpointercancel={() => endMenuDrag(null, true)}
      onlostpointercapture={() => endMenuDrag(null, true)}
      onpointerleave={() => (hotIdx = null)}
      onwheel={handleWheel}
    >
      <div
        class="schip-drum-slot"
        style="top: {layout.drumSlotTop}px; opacity: {layout.drumSlotOpacity};"
        aria-hidden="true"
      ></div>

      <div
        class="schip-inner"
        style={geo.scrollable ? `height: ${geo.fullH - 2}px;` : undefined}
      >
        <div
          bind:this={reelEl}
          class="schip-reel"
          style="top: {layout.reelTop}px;"
        >
          <div
            class="schip-thumb"
            class:scrub={scrubbing}
            class:cont={isContinuous}
            style="opacity: {layout.thumbOpacity}; transform: translateY({displayG * ROW_H + 1}px);"
            aria-hidden="true"
          ></div>

          {#each resolvedItems as item, i (item.id)}
            {@const isCur = Math.round(clamp(displayG, 0, last)) === i}
            {@const rowOpacity =
              mode === 'drum' ? Math.max(0.18, 1 - Math.abs(i - displayG) * 0.42) : 1}
            <div
              role="option"
              aria-selected={item.id === value}
              class="schip-row"
              class:cur={isCur}
              class:hot={mode === 'menu' && hotIdx === i && !isCur}
              class:sep={resolvedSplitAfter !== null && i === resolvedSplitAfter}
              title={item.summary ?? item.label}
              style="height: {ROW_H}px; opacity: {rowOpacity};"
            >
              <span>{item.label}</span>
            </div>
          {/each}
        </div>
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
    cursor: ns-resize;
    touch-action: none;
    user-select: none;
    -webkit-user-select: none;
    transition: background-color 0.15s, border-color 0.15s, color 0.15s;
  }
  .schip:hover {
    border-color: var(--border-strong);
    color: var(--fg);
  }
  .schip.accented {
    background: color-mix(in oklab, var(--accent) 14%, var(--bg-panel));
    border-color: color-mix(in oklab, var(--accent) 44%, transparent);
    color: var(--accent);
  }
  .schip.hidden-drum {
    opacity: 0;
  }
  .schip.hidden-menu {
    opacity: 0;
    pointer-events: none;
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
  .schip-grip {
    font-size: 0.66rem;
    opacity: 0.58;
  }

  .schip-shade {
    position: fixed;
    inset: 0;
    z-index: 210;
  }
  .schip-pop {
    position: fixed;
    z-index: 220;
    box-sizing: border-box;
    overflow: hidden;
    border-radius: 6px;
    border: 1px solid var(--accent);
    background: var(--bg-elev);
    box-shadow:
      0 0 0 1px color-mix(in oklab, var(--accent) 22%, transparent),
      0 10px 26px rgb(0 0 0 / 0.24);
    color: var(--fg);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    user-select: none;
    -webkit-user-select: none;
    touch-action: none;
  }
  .schip-pop.drum-mode,
  .schip-pop.closing {
    pointer-events: none;
  }
  .schip-pop.menu-mode {
    cursor: pointer;
  }
  .schip-pop.scrollable {
    overflow-y: auto;
    overscroll-behavior: contain;
    scrollbar-width: thin;
  }
  .schip-inner {
    position: relative;
    width: 100%;
  }
  .schip-reel {
    position: absolute;
    left: 0;
    right: 0;
  }
  .schip-drum-slot {
    position: absolute;
    left: 2px;
    right: 2px;
    height: 20px;
    border-radius: 4px;
    background: color-mix(in oklab, var(--accent) 15%, transparent);
    border: 1px solid color-mix(in oklab, var(--accent) 44%, transparent);
    pointer-events: none;
  }
  .schip-thumb {
    position: absolute;
    left: 2px;
    right: 2px;
    top: 0;
    height: 20px;
    border-radius: 4px;
    background: color-mix(in oklab, var(--accent) 16%, transparent);
    border: 1px solid color-mix(in oklab, var(--accent) 48%, transparent);
    box-shadow: 0 1px 6px -2px color-mix(in oklab, var(--accent) 55%, transparent);
    pointer-events: none;
    transition:
      transform 0.24s cubic-bezier(0.26, 1.35, 0.45, 1),
      border-radius 0.16s ease,
      background-color 0.14s ease;
  }
  .schip-thumb.scrub {
    transition: border-radius 0.14s ease, background-color 0.14s ease;
  }
  .schip-thumb.cont {
    border-radius: 7px;
    background: color-mix(in oklab, var(--accent) 24%, transparent);
  }
  .schip-row {
    position: relative;
    display: flex;
    align-items: center;
    padding: 0 0.45rem 0 0.52rem;
    white-space: nowrap;
    font-weight: 500;
    color: var(--fg);
    pointer-events: none;
    transition: background-color 0.12s ease, color 0.12s ease;
  }
  .schip-row.cur {
    font-weight: 600;
    color: var(--accent);
  }
  .schip-row.hot {
    background: color-mix(in oklab, var(--bg-panel-hover) 72%, transparent);
  }
  .schip-row.sep::after {
    content: '';
    position: absolute;
    left: 6px;
    right: 6px;
    bottom: 0;
    height: 1px;
    background: var(--border);
  }
</style>
