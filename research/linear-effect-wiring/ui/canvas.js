import { Zoom, compose } from './zoom.js'
import { layout, portKey, curve } from '../core/layout.js'
import { children, countForgets, portName, checkLinearity } from '../core/graph.js'
import {
  $,
  colors,
  esc,
  icon,
  short,
  packetValue,
  compactShape,
  describe,
  treeDiagram,
  graphValue,
} from './shared.js'

const label = (x, y, s, cls = '') => `<text x="${x}" y="${y}" class="${cls}">${esc(s)}</text>`
const rect = (x, y, w, h, cls, r = 8) =>
  `<rect x="${x}" y="${y}" width="${w}" height="${h}" rx="${r}" class="${cls}"/>`
const point = (p) => `translate(${p.x} ${p.y})`
const color = (kind) => 'var(--' + colors[kind] + ')'
const title = (text) => '<title>' + esc(text) + '</title>'

function spacing(g) {
  const small =
    Math.min(innerWidth, innerHeight) <= 600 &&
    g.nodes.length <= 2 &&
    (g.inShapes || []).every((s) => s === 'Bit' || s === 'Tree') &&
    !g.nodes.some((n) => n.kind === 'Loop')
  return small ? 68 : 116
}

// Read-only thumbnail for the reflection panel.
function schematic(g, x, y, w, h, audit) {
  const l = layout(g)
  const z = Math.min(w / l.width, h / l.height)
  const left = x + (w - l.width * z) / 2 - l.left * z
  const top = y + (h - l.height * z) / 2 - l.top * z
  const dense = g.nodes.length > 32
  const wires = l.edges.map((e) => e?.d || '').join(' ')
  const ports = [...l.pins.values()]
    .filter((p) => !p.id)
    .map((p) => {
      const left = p.side === 's'
      return rect(p.x + (left ? -86 : 6), p.y - 26, 80, 52, 'miniPad')
    })
    .join('')
  const nodes = l.nodes
    .map(({ id, x, y, w, h, arc }) => {
      const n = g.nodes[id - 1]
      const hot = audit && (n.kind === 'Forget' || children(n).some((k) => countForgets(n[k])))
      const ink = hot ? 'var(--red)' : color(n.kind)
      const name = n.name || n.kind
      const size = Math.min((w - 12) / (name.length * 0.65), h * 0.55, 8 / z)
      const detail =
        dense || size * z < 2
          ? ''
          : '<text class="miniLabel" x="' +
            (x + w / 2) +
            '" y="' +
            (y + h / 2) +
            '" style="font-size:' +
            size +
            'px">' +
            esc(name) +
            '</text>'
      return (
        (arc ? '<path d="' + arc + '"/>' : '') +
        '<rect x="' +
        x +
        '" y="' +
        y +
        '" width="' +
        w +
        '" height="' +
        h +
        '" rx="10" fill="' +
        ink +
        '"/>' +
        detail
      )
    })
    .join('')
  return `<g class="mini${dense ? ' dense' : ''}" transform="translate(${left} ${top}) scale(${z})"><path d="${wires}"/>${ports}${nodes}</g>`
}

function nodeContent(n, b, audit = false, slots) {
  const { w, h } = b,
    name = n.name || n.kind
  const parts = children(n)
  const head = parts.length ? 23 : h / 2
  const text = short(name, Math.floor((w - 62) / 10))
  const glyph = `<g transform="translate(${(w - text.length * 10) / 2 - 14} ${head - 10})">${icon(n.kind, 20)}</g>`
  return (
    title(name + ' · ' + b.ins + ' → ' + b.outs) +
    rect(-5, -5, w + 10, h + 10, 'ring', 13) +
    rect(0, 0, w, h, 'shell', 10) +
    glyph +
    label(w / 2 + 14, head + 1, text, 'nodeName') +
    parts
      .map((key, i) => {
        const arm = n.kind === 'Switch'
        const y = 44 + (i * (h - 54)) / parts.length,
          ht = (h - 54) / parts.length - 4
        const start = arm ? 70 : 18
        const child = n[key]
        const id = b.id + '.' + key
        const width = w - start - 18
        slots?.set(id, { key: id, g: child, x: b.x + start, y: b.y + y + 8, w: width, h: ht - 16 })
        return `<g data-child="${key}" tabindex="-1" role="button" aria-label="Open ${esc(name)} ${key}">
      ${title('Open ' + key + ' · ' + child.nodes.length + ' nodes')}${rect(10, y, w - 20, ht, 'inset', 5)}
      ${arm ? label(39, y + ht / 2, key, 'armName') : ''}
      ${slots ? '' : schematic(child, start, y + 8, width, ht - 16, audit)}
      </g>`
      })
      .join('') +
    `<g class="metric" transform="translate(${w / 2} ${h + 14})"></g>`
  )
}

export function reflectionGraph(g, audit, focus) {
  const l = layout(g)
  const wires = l.edges.map((e) => (e ? `<path class="wire" d="${e.d}"/>` : '')).join('')
  const nodes = l.nodes
    .map((b) => {
      const n = g.nodes[b.id - 1],
        hot = audit && (n.kind === 'Forget' || children(n).some((k) => countForgets(n[k])))
      const tint = hot ? 'var(--red)' : color(n.kind)
      return `<g class="node ${hot || focus === b.id ? 'active' : ''}" style="--ink:${tint}" transform="${point(b)}">${nodeContent(n, b, audit)}</g>`
    })
    .join('')
  return `<svg class="refGraph" inert viewBox="${l.left} ${l.top} ${l.width} ${l.height}">${wires}${nodes}</svg>`
}

function buildScene(g, path, positions, reverse, previous, check) {
  const el = document.createElementNS('http://www.w3.org/2000/svg', 'g')
  el.setAttribute('class', 'scene')
  el.innerHTML = '<g></g><g></g><g></g><g></g><g></g>'
  const [wires, nodes, ports] = el.children
  const slots = new Map()
  const l = layout(g, positions, path, reverse, previous, spacing(g))
  wires.innerHTML = l.edges
    .map((e) =>
      e
        ? `<g data-wire="${e.i}" tabindex="-1" role="button" aria-label="Wire ${e.i + 1}"><path class="wire" d="${e.d}"/><path class="hit" d="${e.d}"/></g>`
        : '',
    )
    .join('')
  nodes.innerHTML = l.nodes
    .map(
      (b) =>
        `<g data-node="${b.id}" class="node" style="--ink:${color(g.nodes[b.id - 1].kind)}" transform="${point(b)}">${nodeContent(g.nodes[b.id - 1], b, false, slots)}</g>`,
    )
    .join('')
  const bad = new Map(
    (check || checkLinearity(g)).badPorts
      .filter((p) => p.path === 'root')
      .map((p) => [portKey(p.side, p.nodeId, p.port), p.reason]),
  )
  const connected = new Set(l.edges.flatMap((e) => (e ? [e.a.key, e.b.key] : [])))
  ports.innerHTML = Array.from(l.pins.values(), (p) => {
    const input = p.side === 's'
    if (!connected.has(p.key)) bad.set(p.key, 'Missing')
    const broken = bad.get(p.key)
    const x = (input !== reverse ? -1 : 1) * 46
    const name = (input ? g.inLabels : g.outLabels)?.[p.p] ?? (input ? 'in' : 'out') + p.p
    const direction = reverse ? label(x, -24, input ? '◂ IN' : 'OUT ◂', 'direction') : ''
    const pad = p.id
      ? ''
      : `<g data-pad="${p.p}" data-side="${p.side}" class="pad ${input ? 'input' : ''}" tabindex="-1" role="button" aria-label="${input ? 'Edit' : 'Inspect'} ${esc(name)}">${rect(x - 40, reverse ? -34 : -26, 80, reverse ? 62 : 52, 'padBG')}${direction}${label(x, -8, short(name, 7), 'padName')}${label(x, 10, '', 'padValue')}</g>`
    const description = portName(g, p.side, p.id, p.p)
    return `<g transform="${point(p)}">${pad}<g class="pin ${broken ? 'bad' : ''}" data-pin="${p.key}" tabindex="-1" role="button" aria-label="${esc(description)}${broken ? ' · ' + broken + ' wire' : ''}">${title(description + (broken ? ' · click to repair' : ' · reconnecting replaces the current wire'))}<circle r="12" class="hit"/><circle r="5.5"/></g></g>`
  }).join('')
  const paths = []
  for (const wire of wires.children) paths[+wire.dataset.wire] = wire.querySelector('.wire')
  const nodeEls = [...nodes.children]
  return { g, path, el, slots, layout: l, paths, nodeEls, bad }
}

// Drop obsolete execution marks without replacing the circuit or its hit targets.
function clearTrace(scene) {
  scene.trace = null
  for (const node of scene.nodeEls) {
    node.classList.remove('active', 'hot', 'clean', 'spec', 'native')
    node.querySelector('.metric').replaceChildren()
    for (const arm of node.querySelectorAll('[data-child]')) arm.classList.remove('taken', 'dim')
  }
  for (const wire of scene.paths) {
    if (!wire) continue
    wire.style.removeProperty('stroke')
    wire.classList.remove('live')
    wire.parentElement.querySelector('title')?.remove()
  }
  for (const pad of scene.el.querySelectorAll('.pad')) {
    pad.classList.remove('program', 'treePad', 'preview')
    pad.removeAttribute('data-program-input')
    pad.querySelector('.padValue').textContent = ''
    pad.querySelectorAll('title, .treeDiagram').forEach((el) => el.remove())
  }
  scene.el.querySelectorAll('.packet, .puff').forEach((el) => el.remove())
}

export class Canvas {
  constructor() {
    this.svg = $('canvas')
    this.view = new Zoom(this.svg, buildScene)
    this.motion = matchMedia('(prefers-reduced-motion: reduce)')
    const map = $('minimap')
    const pan = (e) => {
      const p = new DOMPoint(e.clientX, e.clientY).matrixTransform(map.getScreenCTM().inverse())
      this.focusId = 0
      this.x = this.svg.clientWidth / 2 - p.x * this.zoom
      this.y = this.svg.clientHeight / 2 - p.y * this.zoom
      this.transform()
    }
    map.onpointerdown = (e) => {
      map.setPointerCapture(e.pointerId)
      pan(e)
    }
    map.onpointermove = (e) => {
      if (map.hasPointerCapture(e.pointerId)) pan(e)
    }
    map.onkeydown = (e) => {
      if (!e.key.startsWith('Arrow')) return
      e.preventDefault()
      e.stopPropagation()
      this.x += ((Number(e.key === 'ArrowLeft') - Number(e.key === 'ArrowRight')) * this.svg.clientWidth) / 4
      this.y += ((Number(e.key === 'ArrowUp') - Number(e.key === 'ArrowDown')) * this.svg.clientHeight) / 4
      this.transform()
    }
    this.zoom = 1
    this.x = this.y = 0
    new ResizeObserver(() => {
      const { clientWidth: w, clientHeight: h } = this.svg
      if (!w || !h || !this.model || (this.width === w && this.height === h)) return
      const active = this.nodeEls.findIndex((el) => el.classList.contains('active')) + 1
      this.fit($('navigate').hidden ? active || this.initialFocus() : this.focusId)
    }).observe(this.svg)
  }
  modelChanged(model, fit, wiring = false, view) {
    this.cancel()
    const previous = wiring ? this.layout : null
    this.model = model
    const { g } = model
    const scene = this.view.focus(model, previous)
    const l = (this.layout = scene.layout)
    this.bad = scene.bad
    this.paths = scene.paths
    this.nodeEls = scene.nodeEls
    const map = $('minimap')
    map.setAttribute('viewBox', [l.left, l.top, l.width, l.height].join(' '))
    map.innerHTML =
      l.nodes.map((b) => rect(b.x, b.y, b.w, b.h, 'mapNode')).join('') + rect(0, 0, 0, 0, 'camera', 0)
    if (view?.parent) view = compose(view.parent, scene.placement)
    if (!fit && !view) this.transform()
    if (fit || view) {
      $('jump').innerHTML = g.nodes
        .map(
          (n, i) =>
            '<option value="' + (i + 1) + '">' + (i + 1) + ' · ' + esc(n.name || n.kind) + '</option>',
        )
        .join('')
      this.fit(this.initialFocus(), view)
    }
  }
  initialFocus() {
    const first = this.layout.nodes.filter((b) =>
      this.model.reverse ? b.x + b.w > this.layout.width - 260 : b.x < 260,
    )
    return first.sort((a, b) => Math.abs(a.y + a.h / 2) - Math.abs(b.y + b.h / 2))[0]?.id || 1
  }
  fit(focusId = 0, view) {
    const { left, top, width, height } = this.layout
    const w = this.svg.clientWidth
    const available =
      this.svg.clientHeight +
      ($('viewbar').contains($('navigate')) ? 0 : $('navigate').offsetHeight) +
      $('minimap').getBoundingClientRect().height
    if (!w || !available) {
      this.width = 0
      this.focusId = focusId
      return
    }
    const fitScale = (h) => Math.min((w - 22) / width, (h - (h < 180 ? 6 : 22)) / height)
    const large =
      this.layout.nodes.length > 0 && fitScale(available) < (this.layout.nodes.length <= 2 ? 0.52 : 0.57)
    $('navigate').hidden = !large
    $('minimap').toggleAttribute('hidden', !large || this.layout.nodes.length < 2)
    const h = this.svg.clientHeight
    this.overviewZoom = Math.max(0.015, Math.min(1.32, fitScale(h)))
    this.zoom = this.overviewZoom
    this.focusId = 0
    if (view) {
      const rect = this.svg.getBoundingClientRect()
      return this.restore({ x: view.x - rect.left, y: view.y - rect.top, zoom: view.zoom, focusId: 0 })
    }
    if (large && focusId) return this.focus(focusId)
    this.x = w / 2 - (left + width / 2) * this.zoom
    this.y = h / 2 - (top + height / 2) * this.zoom
    this.transform()
  }
  focus(id) {
    const b = this.layout.nodes[id - 1]
    if (!b) return
    this.focusId = id
    $('jump').value = id
    const w = this.svg.clientWidth,
      h = this.svg.clientHeight
    if (!w || !h) return
    const col = this.layout.nodes.filter((n) => n.x + n.w / 2 === b.x + b.w / 2)
    const extent = Math.max(...col.map((n) => n.y + n.h + 28))
    const first = b.x < 250
    const last = b.x + b.w > this.layout.width - 250
    const margin = first === last ? 0 : first ? b.x : this.layout.width - b.x - b.w
    this.zoom = Math.min(0.96, (w - 32) / (b.w + margin), h / (b.h + b.top + (h < 180 ? 16 : 45)))
    if ((first || last) && col.length < 5) this.zoom = Math.min(this.zoom, Math.max(0.72, h / (2 * extent)))
    if (first || last) {
      const side = first !== this.model.reverse ? 's' : 'd'
      const second = this.layout.pins.get(portKey(side, 0, 1))
      if (second && !this.layout.pins.has(portKey(side, 0, 2)))
        this.zoom = Math.min(this.zoom, (h - 4) / (2 * (second.y + 34)))
    }
    this.x = w / 2 - (b.x + b.w / 2) * this.zoom
    this.y = h / 2 - (b.y + (b.h - b.top) / 2) * this.zoom
    if (first && !last) this.x = 16
    if (last && !first) this.x = w - 16 - this.layout.width * this.zoom
    if (
      extent * this.zoom <= h / 2 ||
      (id === this.initialFocus() && Math.abs(b.y + b.h / 2) < h / (2 * this.zoom) - b.h / 2)
    )
      this.y = h / 2
    this.transform()
  }
  transform() {
    this.width = this.svg.clientWidth
    this.height = this.svg.clientHeight
    this.bounds = {
      left: -this.x / this.zoom,
      top: -this.y / this.zoom,
      right: (this.svg.clientWidth - this.x) / this.zoom,
      bottom: (this.svg.clientHeight - this.y) / this.zoom,
    }
    for (const b of this.layout.nodes) {
      const partial = this.clipped(b.x + b.w / 2, b.y + b.h / 2, b.w / 2, b.h / 2)
      const el = this.nodeEls[b.id - 1]
      el.classList.toggle('partial', partial)
      el.classList.toggle(
        'outside',
        b.x + b.w < this.bounds.left ||
          b.x > this.bounds.right ||
          b.y + b.h < this.bounds.top ||
          b.y - b.top > this.bounds.bottom,
      )
    }
    for (const pad of $('ports').querySelectorAll('.pad')) {
      const pin = this.layout.pins.get(portKey(pad.dataset.side, 0, +pad.dataset.pad))
      const x = pin.x + +pad.querySelector('.padValue').getAttribute('x')
      pad.classList.toggle('partial', this.clipped(x, pin.y, 40, 34))
    }
    for (const el of $('packets').querySelectorAll('.packet')) {
      const transform = el.transform.baseVal[0]?.matrix
      if (transform) this.clipPacket(el, transform.e, transform.f)
    }
    const frame = $('minimap').lastElementChild
    const { left, top, width, height } = this.layout
    const x = Math.max(left, this.bounds.left)
    const y = Math.max(top, this.bounds.top)
    frame.setAttribute('x', x)
    frame.setAttribute('y', y)
    frame.setAttribute('width', Math.max(0, Math.min(left + width, this.bounds.right) - x))
    frame.setAttribute('height', Math.max(0, Math.min(top + height, this.bounds.bottom) - y))
    this.svg.classList.toggle('focused', !!this.focusId)
    $('overview').textContent = this.focusId ? 'Overview' : 'Focus'
    this.view.show(this.camera())
    const scale = this.view.root.camera.zoom
    $('scale').textContent =
      scale < 10
        ? Math.round(scale * 100) + '%'
        : scale < 1000
          ? Math.round(scale) + '×'
          : (scale / 1000).toFixed(scale < 10000 ? 1 : 0) + 'k×'
  }
  clipped(x, y, halfWidth, halfHeight) {
    const b = this.bounds
    return (
      b &&
      (x - halfWidth < b.left ||
        y - halfHeight < b.top ||
        x + halfWidth > b.right ||
        y + halfHeight > b.bottom)
    )
  }
  clipPacket(el, x, y) {
    const half = el.querySelector('.bubble').width.baseVal.value / 2
    el.classList.toggle('partial', this.clipped(x, y, half, 14))
    const nearNode = this.layout.nodes.some(
      (b) => x + half > b.x - 6 && x - half < b.x + b.w + 6 && y + 14 > b.y - 6 && y - 14 < b.y + b.h + 6,
    )
    el.classList.toggle('dot', nearNode)
  }
  local(clientX, clientY) {
    const r = this.svg.getBoundingClientRect()
    return { x: (clientX - r.left - this.x) / this.zoom, y: (clientY - r.top - this.y) / this.zoom }
  }
  camera() {
    return {
      x: this.x,
      y: this.y,
      zoom: this.zoom,
      focusId: this.focusId,
      width: this.width,
      height: this.height,
      graphWidth: this.layout.width,
      graphHeight: this.layout.height,
    }
  }
  restore(view) {
    // Undoing a wire repair can relayout a row that was held still during the drag.
    if (
      view.width &&
      (this.svg.clientWidth !== view.width ||
        this.svg.clientHeight !== view.height ||
        view.graphWidth !== this.layout.width ||
        view.graphHeight !== this.layout.height)
    )
      return
    const { x, y, zoom, focusId } = view
    Object.assign(this, { x, y, zoom, focusId })
    this.transform()
  }
  magnify(factor, cx, cy, entering) {
    this.focusId = 0
    const r = this.svg.getBoundingClientRect()
    const p = this.local(cx ?? r.left + r.width / 2, cy ?? r.top + r.height / 2)
    const floor = Math.min(0.015, this.view.active.placement?.zoom || 1)
    const z = Math.max(floor, Math.min(entering ? Infinity : Math.max(4, this.zoom), this.zoom * factor))
    this.x += p.x * (this.zoom - z)
    this.y += p.y * (this.zoom - z)
    this.zoom = z
    this.transform()
  }
  cancel() {
    cancelAnimationFrame(this.frame)
    this.heat?.effect.target.remove()
    this.heat?.cancel()
    this.heat = null
    this.finish?.()
    this.finish = null
  }
  gesture(p, start, end) {
    $('gesture').innerHTML = p
      ? `<path class="link" d="${p.side === 's' ? curve(p, end) : curve(end, p)}"/>`
      : rect(
          Math.min(start.x, end.x),
          Math.min(start.y, end.y),
          Math.abs(end.x - start.x),
          Math.abs(end.y - start.y),
          'marquee',
          2,
        )
  }
  render(state, travel) {
    this.cancel()
    const { g, lens, selected, edge, values, inputs, shapes, event, heat, enabled } = state
    const active = this.view.active
    const prior = active.trace
    const changed =
      !prior ||
      prior.inputs !== inputs ||
      prior.time !== state.time ||
      prior.enabled.size !== enabled.size ||
      [...enabled].some(([id, op]) => prior.enabled.get(id) !== op)
    for (const scene of this.view.scenes.values()) {
      if (scene === active || !scene.trace) continue
      const below = scene.path.startsWith(active.path + '/')
      if (scene.trace.lens !== lens || (below && (changed || scene.trace.temporary))) clearTrace(scene)
    }
    active.trace = {
      inputs,
      time: state.time,
      lens,
      enabled,
      temporary: this.model.stack.some((f) => f.temporary),
    }
    const hardware = lens === 2,
      thermal = lens === 1
    const inks = this.layout.edges.map((e, i) => {
      if (!e) return
      let ink = values[i] ? 'var(--blue)' : 'var(--wire)'
      if (hardware) ink = shapes.staticEdges[i] ? 'var(--gold)' : 'var(--blue)'
      if (thermal)
        ink = heat[e.b.id] || g.nodes[e.b.id - 1]?.kind === 'Forget' ? 'var(--red)' : 'var(--quiet)'
      if (lens === 3 && (shapes.edgeShapes[i] === 'Graph' || graphValue(values[i]))) ink = 'var(--violet)'
      const path = this.paths[i]
      path.style.stroke = i === edge ? 'var(--fg)' : ink
      path.classList.toggle('live', !!values[i] || i === edge)
      path.parentElement.querySelector('title')?.remove()
      path.parentElement.insertAdjacentHTML(
        'afterbegin',
        title(
          (hardware ? (shapes.staticEdges[i] ? 'Register · 0 heap' : 'Arena') + ' · ' : '') +
            describe(values[i], shapes.edgeShapes[i]),
        ),
      )
      return ink
    })
    this.nodeEls.forEach((el, i) => {
      const n = g.nodes[i],
        id = i + 1,
        active = !state.live && event?.nodeId === id
      el.classList.toggle('active', active)
      $('minimap').children[i].classList.toggle('current', active || (!event && selected.has(id)))
      el.classList.toggle('selected', selected.has(id))
      el.classList.toggle('hot', thermal && n.kind === 'Forget')
      el.classList.toggle('clean', thermal && ['Leaf', 'Unleaf'].includes(n.kind))
      el.classList.toggle('spec', hardware && n.kind === 'Box' && !enabled.has(id))
      el.classList.toggle('native', hardware && enabled.has(id))
      const taken = state.arms?.get(id) ?? (active && event.activeArm)
      for (const arm of el.querySelectorAll('[data-child]')) {
        arm.classList.toggle('dim', !!taken && arm.dataset.child !== taken)
        arm.classList.toggle('taken', taken === arm.dataset.child)
      }
      let metric = ''
      if (thermal)
        metric = n.kind === 'Leaf' ? '+1 cell' : n.kind === 'Unleaf' ? '−1 cell' : (heat[id] || 0) + ' b'
      if (hardware && n.kind === 'Box') metric = enabled.has(id) ? 'override' : 'spec'
      if (active && n.kind === 'Loop' && !metric) metric = 'turn ' + event.loopIter
      el.querySelector('.metric').innerHTML = metric
        ? rect(-39, -11, 78, 22, 'badge', 10) + label(0, 1, metric)
        : ''
    })
    for (const pad of $('ports').querySelectorAll('.pad')) {
      const { side, pad: index } = pad.dataset,
        p = +index,
        input = side === 's'
      const e = this.layout.edges.find((e) => e && (input ? e.a : e.b).key === portKey(side, 0, p))
      const live = input ? inputs[p] : values[e?.i]
      const shape = (input ? shapes.inShapes : shapes.outShapes)[p]
      pad.toggleAttribute(
        'data-program-input',
        input && (shape === 'Graph' || shape === 'Tree' || !!graphValue(live)),
      )
      pad.classList.toggle('program', !!graphValue(live) || shape === 'Graph')
      const field = pad.querySelector('.padValue')
      const t = live || (!input && state.result.ok && state.result.outputs[p])
      const diagram = !hardware && t && shape === 'Tree' && treeDiagram(t, +field.getAttribute('x'))
      const preview = diagram && !live
      pad.classList.toggle('preview', !!preview)
      pad.classList.toggle('treePad', !!diagram)
      pad.querySelector('.treeDiagram')?.remove()
      if (diagram) pad.insertAdjacentHTML('beforeend', diagram)
      field.textContent = hardware ? compactShape(shape) : diagram ? '' : packetValue(live, shape)
      pad.querySelector('title')?.remove()
      pad.insertAdjacentHTML(
        'afterbegin',
        title(preview ? 'Preview · ' + describe(t, shape) : describe(live, shape)),
      )
    }
    const arcs = this.layout.nodes
      .filter((b) => b.arc)
      .map((b) => `<path data-loop="${b.id}" d="${b.arc}" class="arc"/>`)
      .join('')
    const move = travel && !this.motion.matches && travel.duration > 0
    const packet = (i, t, shape, ink, extra = '') => {
      const v = packetValue(t, shape),
        w = Math.max(29, v.length * 9 + 14)
      return `<g class="packet ${extra}" data-packet="${i}" style="--packet:${ink}">${title(describe(t, shape))}${rect(-w / 2, -14, w, 28, 'bubble', 14)}${label(0, 1, v)}<circle r="5"/></g>`
    }
    let html = arcs
    const motions = []
    this.layout.edges.forEach((e, i) => {
      if (!e) return
      const t = values[i],
        old = move && travel.old[i]
      if (!t && !old) return
      const text = packetValue(t || old, shapes.edgeShapes[i])
      const margin = Math.max(29, text.length * 9 + 14) / 2 + 13
      const inset = Math.min(0.5, margin / Math.abs(e.b.x - e.a.x))
      const rest = Math.max(inset, Math.min(1 - inset, text.length > 4 ? 0.5 : e.b.id ? 0.44 : 0.72))
      const from = old ? rest : travel?.back ? 1 : 0,
        to = t ? rest : travel.back ? 0 : 1
      html += packet(
        i,
        t || old,
        shapes.edgeShapes[i],
        hardware ? inks[i] : thermal ? 'var(--fg)' : graphValue(t || old) ? 'var(--violet)' : 'var(--blue)',
        !t ? 'transient' : '',
      )
      motions.push({ i, path: this.paths[i], from: move ? from : to, to })
    })
    const step = travel?.step
    const loop = move && step?.loopBack
    if (loop) html += packet('loop', step.outputs[0], 'Tree', 'var(--orange)', 'transient')
    if (move && travel.bits) {
      const b = this.layout.nodes[step.nodeId - 1]
      if (b)
        html += `<g class="transient puff" transform="translate(${b.x + b.w * 0.75} ${b.y})"><g>${label(0, -14, (travel.back ? '↶ ' : '+') + travel.bits + ' b')}${[0, 1, 2, 3].map((i) => `<circle cx="${i * 11 - 18}" cy="${(i % 2) * 9}" r="${2 + (i % 3)}"/>`).join('')}</g></g>`
    }
    const layer = $('packets')
    layer.innerHTML = html
    if (loop)
      motions.push({
        i: 'loop',
        path: layer.querySelector('[data-loop="' + step.nodeId + '"]'),
        from: travel.back ? 1 : 0,
        to: travel.back ? 0 : 1,
      })
    for (const m of motions) {
      m.el = layer.querySelector('[data-packet="' + m.i + '"]')
      m.len = m.path?.getTotalLength()
    }
    const puff = layer.querySelector('.puff g')
    if (puff) {
      const tray = $('entropy')
      if (tray?.getClientRects().length) {
        const start = puff.getBoundingClientRect(),
          end = tray.getBoundingClientRect()
        const x = end.left - start.left,
          y = end.top - start.top
        const fleck = document.createElement('div')
        fleck.className = 'heatFleck'
        fleck.style.left = start.left + 'px'
        fleck.style.top = start.top + 'px'
        document.body.append(fleck)
        const frames = [
          { transform: 'translate(0,0) scale(.5)', opacity: 0 },
          { transform: 'translate(44px,-32px)', opacity: 1, offset: 0.32 },
          { transform: 'translate(' + x + 'px,' + y + 'px) scale(.4)', opacity: 0 },
        ]
        this.heat = fleck.animate(frames, {
          duration: travel.duration,
          direction: travel.back ? 'reverse' : 'normal',
        })
        this.heat.onfinish = this.heat.oncancel = () => fleck.remove()
      }
    }
    const draw = (t) => {
      const q = t < 0.5 ? 4 * t ** 3 : 1 - (-2 * t + 2) ** 3 / 2
      for (const m of motions) {
        if (!m.path) continue
        const pos = m.path.getPointAtLength((m.from + (m.to - m.from) * q) * m.len)
        m.el.setAttribute('transform', point(pos))
        this.clipPacket(m.el, pos.x, pos.y)
      }
      if (puff) {
        const f = travel.back ? 1 - t : t
        puff.setAttribute('transform', `translate(${f * 64} ${-f * 48}) scale(${1 + f * 0.7})`)
        puff.style.opacity = 1 - f
      }
    }
    if (!move) return draw(1)
    this.finish = () => {
      draw(1)
      layer.querySelectorAll('.transient').forEach((el) => el.remove())
    }
    const start = performance.now()
    const tick = (now) => {
      const t = Math.min(1, Math.max(0, (now - start) / travel.duration))
      if (t === 1) this.cancel()
      else {
        draw(t)
        this.frame = requestAnimationFrame(tick)
      }
    }
    tick(start)
  }
}
