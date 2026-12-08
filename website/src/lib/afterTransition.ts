/** True while an in-app View Transition (`+layout.svelte`) is in flight. */
export function isInViewTransition(): boolean {
  return typeof document !== 'undefined' && document.documentElement.classList.contains('vt-nav')
}

/** Run `fn` on the first animation frame after any active `.vt-nav` View Transition
 *  finishes (or on the next animation frame immediately when none is active). */
export function afterViewTransition(fn: () => void): () => void {
  if (typeof document === 'undefined') return () => {}
  let cancelled = false
  let raf = 0
  let obs: MutationObserver | null = null
  const schedule = () => {
    if (cancelled || document.documentElement.classList.contains('vt-nav')) return
    obs?.disconnect()
    obs = null
    raf = requestAnimationFrame(() => {
      if (!cancelled) fn()
    })
  }
  if (document.documentElement.classList.contains('vt-nav')) {
    obs = new MutationObserver(schedule)
    obs.observe(document.documentElement, { attributes: true, attributeFilter: ['class'] })
  } else {
    schedule()
  }
  return () => {
    cancelled = true
    cancelAnimationFrame(raf)
    obs?.disconnect()
  }
}
