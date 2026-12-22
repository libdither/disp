// The first contact can edit. Once a second joins, the whole gesture is navigation.
export function bindPointers(svg, { start, move, finish, cancel, navigate, open }) {
  const contacts = new Map()
  let view, tap

  // All canvas taps go through pointerup. Suppress native flings that swallow the next button tap.
  svg.addEventListener(
    'touchstart',
    (e) => {
      if (e.cancelable) e.preventDefault()
    },
    { passive: false },
  )

  function center() {
    const [a, b = a] = contacts.values()
    return {
      x: (a.clientX + b.clientX) / 2,
      y: (a.clientY + b.clientY) / 2,
      span: Math.max(12, Math.hypot(a.clientX - b.clientX, a.clientY - b.clientY)),
    }
  }

  svg.onpointerdown = (e) => {
    if (e.button !== 0) return
    contacts.set(e.pointerId, e)
    svg.setPointerCapture(e.pointerId)
    if (contacts.size === 1) {
      start(e)
      return
    }
    if (contacts.size > 2) return
    if (!view) {
      cancel()
      tap = null
    }
    const origin = center()
    view = { origin }
  }

  svg.onpointermove = (e) => {
    if (!contacts.has(e.pointerId)) return
    contacts.set(e.pointerId, e)
    if (!view) return move(e)
    const next = center()
    navigate(view.origin, next, document.elementFromPoint(view.origin.x, view.origin.y))
    view.origin = next
  }

  function release(e) {
    if (!contacts.delete(e.pointerId)) return
    if (view) {
      if (contacts.size) view.origin = center()
      else view = null
      return
    }
    if (e.type !== 'pointerup') {
      tap = null
      cancel()
      return
    }
    const node = finish(e)
    if (e.pointerType !== 'touch' || !node) {
      tap = null
      return
    }
    if (
      tap?.node === node &&
      e.timeStamp - tap.time < 350 &&
      Math.hypot(e.clientX - tap.x, e.clientY - tap.y) < 24
    ) {
      tap = null
      open(document.elementFromPoint(e.clientX, e.clientY), e.clientX, e.clientY)
    } else tap = { node, time: e.timeStamp, x: e.clientX, y: e.clientY }
  }
  svg.onpointerup = svg.onpointercancel = svg.onlostpointercapture = release
  svg.ondblclick = (e) => open(document.elementFromPoint(e.clientX, e.clientY), e.clientX, e.clientY)
}
