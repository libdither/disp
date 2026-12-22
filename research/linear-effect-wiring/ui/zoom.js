// Cameras map graph coordinates to viewport pixels, including the view inside a box.
export const compose = (a, b) => ({ x: a.x + a.zoom * b.x, y: a.y + a.zoom * b.y, zoom: a.zoom * b.zoom })
const inverse = (v) => ({ x: -v.x / v.zoom, y: -v.y / v.zoom, zoom: 1 / v.zoom })

function paint(el, { x, y, zoom }) {
  el.setAttribute('transform', `translate(${x} ${y}) scale(${zoom})`)
  const fade = (low, high) => Math.min(1, Math.max(0, (zoom - low) / (high - low)))
  el.style.setProperty('--outline', 0.55 / zoom + 'px')
  el.style.setProperty('--text-detail', fade(0.13, 0.29))
  el.style.setProperty('--symbol-detail', fade(0.05, 0.18))
  el.style.setProperty('--density', (1 - fade(0.035, 0.28)) * 85 + '%')
  el.style.setProperty('--small', 1 - fade(0.46, 0.92))
  const line = 0.32 + 0.88 * fade(0.02, 0.22)
  el.style.setProperty('--hairline', Math.max(2.1, line / zoom) + 'px')
}

const layers = ['wires', 'nodes', 'ports', 'packets', 'gesture']

function editable(scene, active) {
  const { el } = scene
  if (active) el.id = 'world'
  else el.removeAttribute('id')
  layers.forEach((id, i) => {
    if (active) el.children[i].id = id
    else el.children[i].removeAttribute('id')
  })
  for (const item of el.querySelectorAll('[tabindex]')) item.tabIndex = active ? 0 : -1
  if (!active) {
    el.querySelectorAll('.selected').forEach((node) => node.classList.remove('selected'))
    el.querySelectorAll('.outside,.partial').forEach((node) => node.classList.remove('outside', 'partial'))
  }
}

// Each occurrence owns its own drawing. Project siblings into the same SVG coordinate
// system so changing the editing scope only transfers control of the five layers.
export class Zoom {
  constructor(svg, build) {
    this.svg = svg
    this.build = build
    this.scenes = new Map()
  }
  focus(model, previous) {
    const { stack, positions, reverse } = model
    const root = stack[0].g
    if (this.root?.g !== root || this.positions !== positions || this.reverse !== reverse) {
      this.svg.replaceChildren()
      this.scenes.clear()
      this.active = null
      this.root = null
    }
    this.positions = positions
    this.reverse = reverse
    this.model = model
    this.previous = previous
    this.root ??= this.create(root, 'root')
    let scene = this.root
    for (const frame of stack.slice(1)) scene = this.child(scene, scene.slots.get(frame.key))
    if (this.active !== scene) {
      if (this.active) editable(this.active, false)
      this.active = scene
      editable(scene, true)
    }
    return scene
  }
  create(g, path, parent) {
    const focused = path === this.model.path
    const scene = this.build(
      focused ? this.model.g : g,
      path,
      this.positions,
      this.reverse,
      focused ? this.previous : null,
      focused ? this.model.check : null,
    )
    scene.parent = parent
    scene.el.dataset.path = path
    this.svg.append(scene.el)
    this.scenes.set(path, scene)
    return scene
  }
  child(parent, slot) {
    if (slot.scene) return slot.scene
    const scene = this.create(slot.g, parent.path + '/' + slot.key, parent)
    const { left, top, width, height } = scene.layout
    const zoom = Math.min(slot.w / width, slot.h / height)
    scene.placement = {
      x: slot.x + (slot.w - width * zoom) / 2 - left * zoom,
      y: slot.y + (slot.h - height * zoom) / 2 - top * zoom,
      zoom,
    }
    return (slot.scene = scene)
  }
  show(view) {
    const visible = new Set()
    const project = (scene, camera) => {
      visible.add(scene)
      scene.camera = camera
      const { el, parent } = scene
      el.style.removeProperty('display')
      const sibling = parent && this.active.parent === parent
      el.toggleAttribute('inert', scene !== this.active && !(sibling && parent.camera.zoom >= 2.1))
      paint(el, camera)
      for (const slot of scene.slots.values()) {
        const x = camera.x + slot.x * camera.zoom
        const y = camera.y + slot.y * camera.zoom
        const w = slot.w * camera.zoom
        const h = slot.h * camera.zoom
        if (
          !ancestors.has(slot.scene) &&
          (w < 10 || h < 3 || x + w < -24 || y + h < -24 || x > view.width + 24 || y > view.height + 24)
        )
          continue
        const child = this.child(scene, slot)
        project(child, ancestors.get(child) || compose(camera, child.placement))
      }
    }
    // Work outward from the focused drawing to avoid accumulating round-off at depth.
    const ancestors = new Map([[this.active, view]])
    for (let s = this.active; s.parent; s = s.parent)
      ancestors.set(s.parent, compose(ancestors.get(s), inverse(s.placement)))
    project(this.root, ancestors.get(this.root))
    for (const scene of this.scenes.values()) if (!visible.has(scene)) scene.el.style.display = 'none'
  }
}
