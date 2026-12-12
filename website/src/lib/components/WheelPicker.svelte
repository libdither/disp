<script lang="ts" module>
  export interface WheelChipItem<K extends string | number = string> {
    id: K
    label: string
    summary?: string
    group?: string
    hint?: string
  }
</script>

<script lang="ts" generics="T extends string | number">
  import { onDestroy, tick, type Snippet } from 'svelte'
  import { SLIDE_GIVE, settleIndex, slidePosition } from './wheel-motion'

  interface Props {
    items: readonly WheelChipItem<T>[]
    value?: T
    placeholder?: string
    ariaLabel: string
    chipTitle?: string
    testId?: string
    icon?: Snippet<[T]>
    compact?: boolean
    accented?: boolean
    stayOpen?: boolean
    onScrubStart?: () => boolean | void
    onScrub?: (g: number) => void
    onScrubEnd?: (target: T) => void
    onSelect: (target: T) => void
  }

  let {
    items, value, placeholder, ariaLabel, chipTitle, testId, icon, compact = false, accented = false,
    stayOpen = false, onScrubStart, onScrub, onScrubEnd, onSelect
  }: Props = $props()

  const id = $props.id()
  let rowHeight = $state(22)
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

  const itemIds = $derived(items.map(item => item.id))
  const last = $derived(Math.max(0, items.length - 1))
  const selected = $derived(value === undefined ? -1 : itemIds.indexOf(value))
  const currentIdx = $derived(Math.max(0, selected))
  const label = $derived(items[selected]?.label ?? placeholder ?? String(value ?? ''))
  // Compact text chips are monospace. Size them from one label, including on pages with many examples.
  const sizingItems = $derived(compact && !icon && items.length
    ? [items.reduce((a, b) => b.label.length > a.label.length ? b : a)]
    : items)
  let cursor = $state<number | null>(null)
  let search = ''
  let lastKeyTime = 0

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
  let sizer: HTMLSpanElement | undefined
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

  const displayG = $derived(scrubbing ? scrubG : (cursor ?? currentIdx))
  const isContinuous = $derived(scrubbing && Math.abs(displayG - Math.round(displayG)) > 0.06)

  const layout = $derived.by(() => {
    if (!geo) return null
    const { a } = geo
    if (geo.mode === 'drum') {
      const upRows = clamp(displayG, 0, geo.rowsUp)
      const downRows = clamp(last - displayG, 0, geo.rowsDown)
      const uPx = openK * upRows * rowHeight
      const dPx = openK * downRows * rowHeight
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
        reelTop: uPx - gVis * rowHeight,
        drumSlotTop: uPx + 1,
        drumSlotOpacity: openK,
        thumbOpacity: 0
      }
    }
    const curTop = lerp(a.top, geo.targetTop, openK)
    const curH = lerp(a.height, geo.targetH, openK)
    const refIdx = geo.closing ? geo.closeIdx : geo.openIdx
    const refScroll = geo.closing ? geo.closeScroll : geo.initScroll
    const reelTop = scrollReady ? 0 : lerp(-refIdx * rowHeight, -refScroll, openK)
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
    if (!chipBtn || !items.length) return null
    const r = chipBtn.getBoundingClientRect()
    rowHeight = Math.max(22, r.height - 2)
    if (nextMode === 'menu' && matchMedia('(pointer: coarse)').matches) rowHeight = Math.max(40, rowHeight)
    const width = Math.min(window.innerWidth - 2 * PAD_EDGE, Math.max(r.width, (sizer?.scrollWidth ?? 0) + 4))
    const a: AnchorRect = {
      left: clamp(r.left, PAD_EDGE, window.innerWidth - width - PAD_EDGE),
      top: r.top,
      width,
      height: r.height,
      bottom: r.bottom
    }
    const vh = window.innerHeight
    const availUp = Math.max(0, Math.floor(a.top - PAD_EDGE))
    const availDown = Math.max(0, Math.floor(vh - PAD_EDGE - a.bottom))
    const fullH = itemIds.length * rowHeight + 2

    if (nextMode === 'drum') {
      const capUp = Math.floor(availUp / rowHeight)
      const capDown = Math.floor(availDown / rowHeight)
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
        targetTop: a.top - rowsUp * rowHeight,
        targetH: a.height + (rowsUp + rowsDown) * rowHeight,
        scrollable: false,
        openIdx: currentIdx,
        closeIdx: currentIdx,
        initScroll: 0,
        closeScroll: 0,
        closing: false
      }
    }

    const maxAvailH = Math.max(a.height, vh - PAD_EDGE * 2)
    const targetH = Math.min(fullH, maxAvailH, rowHeight * 12 + 2)
    const scrollable = targetH < fullH - 1
    const openIdx = currentIdx
    const idealTop = a.top - openIdx * rowHeight
    const targetTop = clamp(idealTop, PAD_EDGE, Math.max(PAD_EDGE, vh - PAD_EDGE - targetH))
    const initScroll = scrollable
      ? clamp(targetTop + openIdx * rowHeight - a.top, 0, fullH - targetH)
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
    cursor = null
    search = ''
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
    if (wasNotified && fallbackId !== undefined) onScrubEnd?.(fallbackId)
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
      scrubNotified = !!onScrubEnd && ok !== false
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
      if (targetId !== undefined) {
        if (wasNotified) onScrubEnd?.(targetId)
        else if (targetId !== value) onSelect(targetId)
        if (!collapsePop && !stayOpen) unmountPop()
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
        if (wasNotified && targetId !== undefined) onScrubEnd?.(targetId)
        unmountPop()
      }
      openPop('menu')
    } else if (mode === 'drum') {
      finishScrub(true)
    }
  }

  function chipPointerDown(e: PointerEvent) {
    if (e.button !== 0 || mode === 'menu' || !items.length) return
    chipBtn?.focus({ preventScroll: true })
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
    return clamp((y - rowHeight / 2) / rowHeight, -SLIDE_GIVE, last + SLIDE_GIVE)
  }
  function menuIdxAtClientY(clientY: number): number {
    if (!reelEl) return currentIdx
    const y = clientY - reelEl.getBoundingClientRect().top
    return clamp(Math.floor(y / rowHeight), 0, last)
  }

  function popPointerDown(e: PointerEvent) {
    if (mode !== 'menu' || geo?.closing || e.button !== 0 || !popEl) return
    if (geo?.scrollable && e.clientX > popEl.getBoundingClientRect().left + popEl.clientWidth) return
    if (geo?.scrollable && e.pointerType === 'touch') {
      menuDrag = { startY: e.clientY, moved: false }
      return
    }
    e.preventDefault()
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
    if (geo?.scrollable && e.pointerType === 'touch') return
    hotIdx = menuIdxAtClientY(e.clientY)
    if (!menuDrag) return
    if (!menuDrag.moved && Math.abs(e.clientY - menuDrag.startY) < MENU_DRAG_PX) return
    menuDrag.moved = true
    cursor = null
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
    choose(menuIdxAtClientY(e.clientY))
  }

  function choose(idx: number) {
    const targetId = itemIds[idx]
    if (targetId === undefined) return
    cursor = null
    if (!stayOpen) {
      abortActiveScrub()
      unmountPop()
      if (targetId !== value) onSelect(targetId)
    } else if (targetId === value) {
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
    if (!items.length || !e.deltaY || e.ctrlKey || (mode === 'menu' && (geo?.scrollable || geo?.closing))) return
    e.preventDefault()
    cursor = null
    stopSettleRaf()
    if (mode === 'idle') openPop('drum')
    else if (mode === 'drum' && openK < 0.999) animateOpenToOne(135)
    const cur = scrubbing ? rawPos : currentIdx
    applySlide(cur + e.deltaY / 110)
    clearTimeout(wheelTimer)
    wheelTimer = setTimeout(() => finishScrub(mode === 'drum'), 200)
  }

  async function highlight(index: number) {
    cursor = index
    hotIdx = null
    await tick()
    if (!popEl || !geo?.scrollable) return
    geo.initScroll = clamp((index + 0.5) * rowHeight - geo.targetH / 2, 0, geo.fullH - geo.targetH)
    if (scrollReady) popEl.scrollTop = geo.initScroll
  }

  function handleKeyDown(e: KeyboardEvent) {
    if (e.ctrlKey || e.metaKey || e.altKey || !items.length) return
    if (e.key === 'Tab') {
      if (mode === 'menu') closeMenuAnimated()
      return
    }
    if (e.key === 'Escape' && mode === 'idle') return
    // Keep editor and evaluator shortcuts out of picker navigation.
    e.stopPropagation()
    if (mode === 'drum' || geo?.closing) return
    const open = mode === 'menu'
    const at = cursor ?? selected
    if (e.key === 'Escape') {
      e.preventDefault()
      closeMenuAnimated()
      return
    }
    if (e.key === 'Enter' || e.key === ' ') {
      e.preventDefault()
      if (!open) openPop('menu')
      else choose(cursor ?? currentIdx)
      return
    }

    let next: number
    if (e.key === 'ArrowDown') next = Math.min(last, at + 1)
    else if (e.key === 'ArrowUp') next = at < 0 ? last : Math.max(0, at - 1)
    else if (e.key === 'Home') next = 0
    else if (e.key === 'End') next = last
    else if (e.key.length === 1) {
      search = (e.timeStamp - lastKeyTime < 650 ? search : '') + e.key.toLowerCase()
      lastKeyTime = e.timeStamp
      next = items.findIndex(item => item.label.toLowerCase().replace(/^(skin|view): /, '').startsWith(search))
      if (next < 0) return
    } else return
    e.preventDefault()
    if (!open) openPop('menu')
    void highlight(next)
  }

  function cancelDrag() {
    if (chipDrag) endChipDrag(false)
    if (menuDrag) endMenuDrag(null, true)
  }
  function handleWindowResize() {
    if (mode !== 'idle') {
      abortActiveScrub(value)
      chipDrag = null
      unmountPop()
    }
  }

  onDestroy(() => {
    clearTimeout(wheelTimer)
    stopAllAnims()
  })
</script>

<svelte:window
  onpointerup={cancelDrag}
  onblur={cancelDrag}
  onresize={handleWindowResize}
/>

<span class="schip-wrap" class:compact>
  <button
    bind:this={chipBtn}
    type="button"
    class="schip"
    class:accented
    disabled={!items.length}
    data-testid={testId}
    data-value={value}
    class:hidden-drum={mode === 'drum'}
    class:hidden-menu={mode === 'menu'}
    role="combobox"
    aria-label={ariaLabel}
    aria-controls={mode === 'menu' ? id : undefined}
    aria-activedescendant={mode === 'menu' ? `${id}-${settleIndex(displayG, last)}` : undefined}
    onkeydown={handleKeyDown}
    aria-haspopup="listbox"
    aria-expanded={mode === 'menu'}
    title={chipTitle ?? `${label} (click to expand · drag or scroll)`}
    onpointerdown={chipPointerDown}
    onpointermove={chipPointerMove}
    onpointerup={() => endChipDrag(true)}
    onpointercancel={() => endChipDrag(false)}
    onlostpointercapture={() => endChipDrag(false)}
    onclick={chipClick}
    onwheel={handleWheel}
  >
    <!-- Invisible sizer locks chip width across all labels -->
    <span class="schip-size" bind:this={sizer} aria-hidden="true">
      {#if placeholder}<span class="schip-face">{placeholder} ↕</span>{/if}
      {#each sizingItems as item (item.id)}
        <span class="schip-face">
          {@render icon?.(item.id)}
          <span>{item.label}</span>
          {#if item.hint}<small>{item.hint}</small>{/if}
          <span class="schip-grip">↕</span>
        </span>
      {/each}
    </span>
    <span class="schip-face schip-live">
      {#if selected >= 0}{@render icon?.(itemIds[selected])}{/if}
      <span>{label}</span>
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
      {id}
      role="listbox"
      class:compact
      style:--row-height={`${rowHeight}px`}
      tabindex={mode === 'menu' ? -1 : undefined}
      aria-label={ariaLabel}
      onfocus={() => chipBtn?.focus({ preventScroll: true })}
      title={mode === 'menu' && hotIdx != null ? (items[hotIdx]?.summary ?? '') : ''}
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
            style="opacity: {layout.thumbOpacity}; transform: translateY({displayG * rowHeight + 1}px);"
            aria-hidden="true"
          ></div>

          {#each items as item, i (item.id)}
            {@const isCur = Math.round(clamp(displayG, 0, last)) === i}
            {@const rowOpacity =
              mode === 'drum' ? Math.max(0.18, 1 - Math.abs(i - displayG) * 0.42) : 1}
            <div
              id={`${id}-${i}`}
              role="option"
              aria-label={item.label}
              aria-selected={item.id === value}
              class="schip-row"
              class:cur={isCur}
              class:hot={mode === 'menu' && hotIdx === i && !isCur}
              class:sep={i < last && item.group !== items[i+1]?.group}
              title={item.summary ?? item.label}
              style="height: {rowHeight}px; opacity: {rowOpacity};"
            >
              {@render icon?.(item.id)}
              <span>{item.label}</span>
              {#if item.hint}<small>{item.hint}</small>{/if}
            </div>
          {/each}
        </div>
      </div>
    </div>
  {/if}
</span>

<style>
  .schip-wrap {
    min-width: 0;
    max-width: 100%;
    position: relative;
    display: inline-flex;
    align-items: center;
  }
  .schip {
    position: relative;
    display: block;
    height: var(--picker-height, 32px);
    overflow: hidden;
    width: 100%;
    min-width: 0;
    padding: 0;
    border: 1px solid var(--border);
    border-radius: 6px;
    background: var(--bg-panel);
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    line-height: 1.2;
    cursor: ns-resize;
    -webkit-tap-highlight-color: transparent;
    touch-action: none;
    user-select: none;
    -webkit-user-select: none;
    transition: background-color 0.15s, border-color 0.15s, color 0.15s;
  }
  .compact .schip { height: 24px; }
  .schip-wrap:not(.compact) .schip, .schip-pop:not(.compact) {
    color: var(--fg);
    background: var(--bg-elev);
    font-family: inherit;
    font-size: 0.78rem;
  }
  .schip-wrap:not(.compact) .schip-face { font-weight: 500; }
  .schip:focus-visible { outline: 2px solid var(--accent); outline-offset: 2px; }
  .schip:disabled { opacity: 0.55; cursor: default; }
  .schip:enabled:hover {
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
    width: max-content;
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
    height: 100%;
  }
  .schip-live > span:first-of-type, .schip-row > span {
    overflow: hidden;
    text-overflow: ellipsis;
  }
  small { color: var(--fg-muted); font-size: 0.67rem; }
  @media (max-width: 960px) {
    .schip-wrap:not(.compact) .schip { height: 40px; }
    .schip-face { padding-inline: 0.38rem; }
  }
  @media (max-width: 385px) {
    .schip-face { gap: 0.2rem; font-size: 0.71rem; padding-inline: 0.27rem; }
  }
  .schip-grip {
    font-size: 0.66rem;
    opacity: 0.58;
  }

  .schip-shade {
    position: fixed;
    inset: 0;
    z-index: 9100;
  }
  .schip-pop {
    position: fixed;
    z-index: 9101;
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
    -webkit-tap-highlight-color: transparent;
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
    touch-action: pan-y;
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
    height: calc(var(--row-height) - 2px);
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
    height: calc(var(--row-height) - 2px);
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
    justify-content: space-between;
    gap: 0.5rem;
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
