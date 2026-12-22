import {
  arity,
  nodeArity,
  checkLinearity,
  dagger,
  boxSelection,
  inlineBox,
  countForgets,
  children,
} from '../core/graph.js'
import {
  LEAF,
  Fork,
  graphToTree,
  asBit,
  bit,
  asNat,
  nat,
  treeToBits,
  bitsToTree,
  list,
  BitsN,
  asList,
} from '../core/tree.js'
import { printDisp, parseDisp, printSurface, parseSurface, surfaceContext } from '../core/disp_codec.js'
import { evaluate } from '../core/eval.js'
import { positionKey, freePosition } from '../core/layout.js'
import { presets, byId, overrideTable } from '../presets/index.js'
import { lineReply } from '../presets/coroutines.js'
import {
  labelInverse,
  defaults,
  pack,
  browsePrograms,
  programCatalog,
  checkProgram,
  programDialog,
  argumentsDialog,
} from './programs.js'
import { $, icon, esc, hash, colors, value, word, graphValue } from './shared.js'
import {
  run,
  signals,
  keepBoundary,
  range,
  blank,
  starter,
  firingStep,
  inputsFor,
  invertAndRun,
  primitive,
  insertNode,
  connect,
  repair,
  removeNodes,
  collectBoxes,
} from './model.js'
import { Canvas } from './canvas.js'
import { bindPointers } from './gestures.js'
import { inspect, reflect, resetVerification } from './panels.js'

const canvas = new Canvas()
const mobile = matchMedia('(max-width: 1024px)')
const categories = [
  'Saved',
  'Reversible logic',
  'Ancillas',
  'Arithmetic & control',
  'Hardware',
  'Recursive trees',
  'Reflection',
  'Coroutine I/O',
]
const lenses = ['Signal', 'Heat', 'Hardware', 'Reflection']
const legends = [
  'Wire value|Idle wire',
  'Erased tree bits|Ancilla',
  'Register · 0 heap|Arena',
  'Graph packet|Tree',
]
const storeKey = 'wire-tree.'
function read(key, fallback) {
  try {
    return JSON.parse(localStorage.getItem(storeKey + key)) ?? fallback
  } catch {
    return fallback
  }
}
function save(key, data) {
  try {
    localStorage.setItem(storeKey + key, JSON.stringify(data))
    return true
  } catch {
    notice('Browser storage full or unavailable')
    return false
  }
}
let noticeTimer
function notice(msg) {
  clearTimeout(noticeTimer)
  $('notice').textContent = msg
  $('notice').hidden = false
  noticeTimer = setTimeout(() => ($('notice').hidden = true), 3800)
}
function attempt(fn) {
  try {
    return fn()
  } catch (e) {
    notice(e.message)
  }
}
let custom = read('presets', []),
  savedBoxes = read('boxes', [])
const shelf = new Map()
let filter = 'all'
function library(page) {
  for (const b of $('libraryTabs').children) {
    const id = b.getAttribute('aria-controls')
    b.setAttribute('aria-pressed', id === page)
    $(id).hidden = id !== page
  }
}
$('libraryTabs').onclick = (e) => {
  const button = e.target.closest('button')
  if (button) {
    library(button.getAttribute('aria-controls'))
  }
}
$('filters').onclick = (e) => {
  if (!e.target.dataset.filter) return
  filter = e.target.dataset.filter
  showShelf()
}
$('boxSearch').oninput = showShelf
function addBox(n) {
  const key = hash(n.graph)
  if (!shelf.has(key)) {
    shelf.set(key, n)
    catalogCache = null
  }
}
let catalogCache
const catalog = () => (catalogCache ??= programCatalog(custom, shelf))
function rebuildShelf() {
  catalogCache = null
  shelf.clear()
  savedBoxes.forEach(addBox)
  for (const p of names()) collectBoxes(p.graph, addBox)
  showShelf()
}
function remember(n) {
  const key = hash(n.graph)
  savedBoxes = [n, ...savedBoxes.filter((b) => hash(b.graph) !== key)]
  const persisted = save('boxes', savedBoxes)
  $('boxSearch').value = ''
  if (filter !== 'custom') filter = 'all'
  rebuildShelf()
  $('shelf').scrollTop = 0
  return persisted
}
function showShelf() {
  const q = $('boxSearch').value.trim().toLowerCase()
  const pinned = new Set(savedBoxes.map((b) => hash(b.graph)))
  for (const b of $('filters').children) b.setAttribute('aria-pressed', b.dataset.filter === filter)
  $('boxCount').textContent = shelf.size
  const rows = []
  for (const [key, n] of shelf) {
    const name = n.name || 'Box'
    if (!name.toLowerCase().includes(q) && !key.includes(q)) continue
    const heat = countForgets(n.graph),
      custom = pinned.has(key)
    if (
      (filter === 'clean' && heat) ||
      (filter === 'overrides' && !overrideTable.has(key)) ||
      (filter === 'custom' && !custom)
    )
      continue
    rows.push(
      `<button draggable="true" data-box="${key}" class="${custom ? 'pinned' : ''}" title="${esc(name)} · ${key} · ${heat} static Forget sites"><span>${esc(name)}</span><b>${arity(n.graph).join(' → ')}</b><small>${custom ? '★ ' : ''}${key.slice(0, 10)}</small><small class="${heat ? 'warn' : 'ok'}">${heat} Forget</small></button>`,
    )
  }
  $('matches').textContent = rows.length + ' / ' + shelf.size
  $('shelf').innerHTML = rows.join('') || '<p>No matching boxes</p>'
}
let context = null,
  preset,
  model,
  stack = [],
  positions = new Map(),
  reverse = false,
  selected = new Set(),
  edge = null
let lens = 0,
  time = 0,
  playing = 0,
  live = false,
  repeat = false,
  timer,
  tab = 'inspect',
  pending = null,
  drag = null,
  into = false
let undo = [],
  redo = [],
  overrides = new Map(),
  restored = 0,
  log = [],
  format = 'Text'
let source = '',
  sugar = false,
  functionContext,
  draft = null
const drafts = new WeakMap()
const suspended = new Map()
// A call site keeps its draft when an earlier node is removed. The same definition
// may also occur twice in one array, so neither the graph nor the node is an ID.
const callSites = new WeakMap()
let nextSite = 0
function sites(nodes) {
  if (!callSites.has(nodes))
    callSites.set(
      nodes,
      nodes.map(() => ++nextSite),
    )
  return callSites.get(nodes)
}
function draftKey() {
  return stack.map((f, i) => (i ? sites(stack[i - 1].g.nodes)[f.id - 1] + '.' + f.part : 'root')).join('/')
}
const current = () => stack.at(-1)
const path = () => stack.map((f) => f.key).join('/')
const coroutine = () => stack.length === 1 && preset.category === 7
const speed = () => 2 ** Number($('speed').value)
const event = () => model.events[time - 1]
const wires = () => (live ? signals(model).values : (event()?.edgeValues ?? model.initial))
const end = () => model.events.length
const names = () => [...presets, ...custom]
function snapshot() {
  return {
    stack: stack.map((f) => ({ ...f })),
    positions: new Map(positions),
    camera: canvas.camera(),
    reverse,
    time,
    log: log.slice(),
    format,
    overrides: new Map(overrides),
    savedBoxes,
  }
}
function checkpoint() {
  undo.push(snapshot())
  if (undo.length > 60) undo.shift()
  redo = []
}
function history(from, to) {
  if (!from.length) return
  to.push(snapshot())
  const previous = savedBoxes
  const next = from.pop()
  ;({ stack, positions, reverse, time, log, format, overrides, savedBoxes } = next)
  if (previous !== savedBoxes) {
    save('boxes', savedBoxes)
    rebuildShelf()
  }
  refresh(time)
  canvas.restore(next.camera)
}
function clearSelection() {
  selected.clear()
  edge = null
  clearPending()
  $('gesture')?.replaceChildren()
}
function wirePins(a, b) {
  const g = connect(model.g, a, b)
  commit(g, model.inputs, { wiring: !checkLinearity(g).ok })
}
function commit(g, inputs = current().inputs, { relayout, wiring, removed } = {}) {
  checkpoint()
  if (relayout || removed) {
    const prefix = path() + '/'
    for (const key of positions.keys()) if (key.startsWith(prefix)) positions.delete(key)
  }
  const frame = current()
  const graphEdit = g !== frame.g
  if (graphEdit && !relayout) g = keepBoundary(frame.g, g)
  if (g.nodes !== frame.g.nodes && callSites.has(frame.g.nodes)) {
    const prior = sites(frame.g.nodes).filter((_, i) => !removed?.has(i + 1))
    callSites.set(
      g.nodes,
      g.nodes.map((_, i) => prior[i] ?? ++nextSite),
    )
  }
  const view = graphEdit && stack.length > 1 && { parent: screenView(canvas.view.active.parent) }
  if (graphEdit && g.name && g.name !== frame.g.name) frame.label = g.name
  frame.g = g
  frame.inputs = range(arity(g)[0]).map((i) => inputs[i] ?? LEAF)
  if (!graphEdit && stack.length > 1) {
    frame.temporary = inputs !== frame.originalInputs
    refresh(0, { keepView: true })
    return
  }
  overrides.clear()
  log = []
  for (let i = stack.length - 1; i > 0; i--) {
    const child = stack[i],
      parent = stack[i - 1],
      nodes = parent.g.nodes.slice()
    const old = nodes[child.id - 1]
    const updated = { ...old, [child.part]: child.g }
    if (child.part === 'graph') updated.name = child.label
    nodes[child.id - 1] = updated
    if (callSites.has(parent.g.nodes)) callSites.set(nodes, sites(parent.g.nodes))
    parent.g = { ...parent.g, nodes }
    parent.time = 0
  }
  refresh(0, { wiring, view, keepView: !graphEdit })
}
function workspace() {
  return { ...snapshot(), preset, undo, redo, context, lens, tab }
}
function suspendDrafts() {
  if (!drafts.get(preset)?.size) return
  rememberCursor()
  suspended.set(preset, workspace())
  draft = null
}
function resumeWorkspace(saved) {
  ;({ stack, positions, reverse, time, log, format, overrides, preset, undo, redo, context, lens, tab } =
    saved)
  suspended.delete(preset)
  model = null
  showPage(mobile.matches ? 'canvas' : tab)
  showPresets()
  setLens(lens)
  refresh(time)
  if (!saved.camera.focusId) canvas.restore(saved.camera)
}
function choose(p, parent = null) {
  suspendDrafts()
  if (suspended.has(p)) return resumeWorkspace(suspended.get(p))
  context = parent
  preset = p
  stack = [{ g: p.graph, inputs: p.defaultInputs, key: 'root', label: p.name }]
  positions = new Map()
  reverse = false
  log = []
  format = 'Text'
  overrides.clear()
  undo = []
  redo = []
  tab = p.category === 7 ? 'io' : 'inspect'
  model = null
  showPage(mobile.matches ? 'canvas' : tab)
  showPresets()
  refresh()
}
function enter(id, part, automatic = false, view) {
  const n = model.g.nodes[id - 1]
  if (!n?.[part]) return
  const args = inputsFor(model, id, part, time)
  current().time = time
  current().camera = canvas.camera()
  model.hardware()
  const shape = (i) =>
    model.shapes.edgeShapes[model.g.edges.findIndex((e) => e.dn === id && e.dp === i)] || 'Tree'
  const ins = range(nodeArity(n)[0]).map(shape)
  if (part === 'body') ins.unshift('Tree')
  if (part === 'leaf') ins.shift()
  if (part === 'fork') ins.splice(0, 1, 'Tree', ins[0] === 'Nat' ? 'Nat' : 'Tree')
  const child = n[part]
  const graph = { ...child, inShapes: child.inShapes || range(arity(child)[0]).map((i) => ins[i] || 'Tree') }

  const label = (n.name || n.kind) + (part === 'graph' ? '' : ' · ' + part)
  stack.push({
    key: id + '.' + part,
    id,
    part,
    label,
    g: graph,
    ...args,
    originalInputs: args.inputs,
    automatic,
  })
  if (mobile.matches && document.body.dataset.page !== 'canvas') showPage('canvas')
  refresh(0, { view })
  if (!view && args.synthetic) notice('Untaken arm · using blank inputs')
}
function up(i = stack.length - 2, advance = false, view) {
  if (i < 0) return
  stack = stack.slice(0, i + 1)
  refresh(current().time || 0, { view })
  if (!view && current().camera) canvas.restore(current().camera)
  if (advance) seek(time + 1, true)
}
function showPage(page) {
  if (tab === 'code') rememberCursor()
  if (page !== 'code') {
    document.body.classList.remove('writing')
    $('expandCode').textContent = 'Expand editor'
  }
  if (['inspect', 'code', 'io'].includes(page)) tab = page
  document.body.dataset.page = page
  for (const id of ['inspect', 'code', 'io']) $(id).hidden = id !== tab
  document.querySelectorAll('button[data-page]').forEach((b) => {
    b.classList.toggle('on', b.dataset.page === (b.closest('#mobile') ? page : tab))
  })
  if (model && tab === 'code') editor()
  if (model && tab === 'inspect') showInspector()
  if (model && tab === 'io') terminal()
}
function arrangeWorkspace() {
  if (mobile.matches) {
    $('viewbar').prepend($('navigate'))
    if (!document.activeElement.closest('#right, #library')) showPage('canvas')
  } else {
    $('canvas').before($('navigate'))
  }
}
mobile.addEventListener('change', arrangeWorkspace)
const landscape = matchMedia('(min-width:540px) and (max-width:1024px) and (max-height:540px)')
function arrangeContext() {
  if (landscape.matches) $('up').before($('context'))
  else $('viewport').prepend($('context'))
}
landscape.addEventListener('change', arrangeContext)
arrangeContext()
function unfinishedCopies() {
  const q = $('search').value.toLowerCase().trim()
  return [...suspended.keys()].filter((p) => !p.id && p.name.toLowerCase().includes(q))
}
function showPresets() {
  const q = $('search').value.toLowerCase().trim()
  const copies = unfinishedCopies()
  const pending = copies.length
    ? '<details open><summary>Unfinished copies</summary>' +
      copies.map((p, i) => '<button data-copy="' + i + '">' + esc(p.name) + ' · Draft</button>').join('') +
      '</details>'
    : ''
  $('presets').innerHTML =
    pending +
      categories
        .map((category, i) => {
          const items = names().filter(
            (p) => p.category === i && [p.id, category, p.description].join(' ').toLowerCase().includes(q),
          )
          if (!items.length) return ''
          return `<details ${q || i === preset.category ? 'open' : ''}><summary><span>${i ? String(i).padStart(2, '0') : '★'}</span>${category}<small>${items.length}</small></summary>${items.map((p) => `<button draggable="true" data-id="${esc(p.id)}" title="${esc(p.description)}" class="${p === preset ? 'on' : ''}">${esc(p.name)}${suspended.has(p) ? ' · Draft' : ''}</button>`).join('')}</details>`
        })
        .join('') || '<p>No matching presets</p>'
}
function refresh(at = 0, { retainReport, wiring, view, keepView } = {}) {
  stop()
  if (keepView) clearPending()
  else clearSelection()
  drag = null
  restored = 0
  const { g, inputs } = current()
  restoreDraft(g)
  if (!retainReport) resetVerification()
  model = run(g, inputs, coroutine(), overrides)
  if (coroutine()) live = repeat = false
  time = live ? end() : Math.min(at, end())
  $('crumbs').innerHTML = stack
    .map(
      (f, i) =>
        `<button data-level="${i}">${i ? '#' + f.id + ' ' : ''}${esc(f.label)}${f.turn ? ' · turn ' + f.turn : ''}</button>`,
    )
    .join('<span>›</span>')
  $('up').hidden = stack.length < 2
  $('crumbs').scrollLeft = $('crumbs').scrollWidth
  const scope =
    stack.length === 1
      ? ''
      : current().temporary
        ? '<button id="restoreInputs" title="Use the values from the parent trace">Temporary inputs · Reset</button>'
        : '<b class="scope">Input changes stay here</b>'
  const description =
    stack.length === 1 && g === preset.graph
      ? preset.description
      : g.nodes.length + ' nodes · ' + g.edges.length + ' wires'
  $('caption').innerHTML =
    `<div class="captionTitle"><strong>${esc(current().label)}</strong>${scope}${reverse ? '<b class="reversed">◀ Reversed flow (dagger)</b>' : ''}</div><span>${esc(current().synthetic && !current().temporary ? 'Blank inputs · untaken arm' : description)}</span>`
  if ($('restoreInputs')) $('restoreInputs').onclick = () => commit(g, current().originalInputs)
  $('apply').textContent = stack.length > 1 ? 'Update in parent' : 'Apply to canvas'
  $('dagger').disabled = !model.reversible || !model.result.ok || stack.length > 1
  $('dagger').classList.toggle('on', reverse)
  $('context').hidden = !context
  $('returnTo').textContent = '← ' + (context?.stack.at(-1).label || 'Back')
  $('replaceInput').hidden = context?.port == null
  $('replaceInput').disabled = stack.length !== 1 || !model.check.ok
  $('useGraph').disabled = !model.check.ok
  $('undo').disabled = !undo.length
  $('redo').disabled = !redo.length
  $('timeline').max = end()
  $('timeline').disabled = !end()
  $('segments').innerHTML = model.events
    .map((s) => `<i style="--tone:var(--${s.delta ? 'red' : colors[s.kind]})" title="${esc(s.desc)}"></i>`)
    .join('')
  drawLayout(!wiring && !keepView, wiring, view)
  if (tab === 'code') editor()
  render()
}
function drawLayout(fit = false, wiring = false, view) {
  canvas.modelChanged({ ...model, stack, path: path(), positions, reverse }, fit, wiring, view)
}
function state() {
  const heat = {}
  let untracked = false
  for (let i = 0; i < time; i++) {
    const s = model.events[i]
    if (s.overrideHit) untracked = true
    heat[s.nodeId] = (heat[s.nodeId] || 0) + s.delta
  }
  return {
    ...model,
    event: event(),
    values: wires(),
    live,
    arms: live ? signals(model).arms : null,
    lens,
    selected,
    edge,
    heat,
    time,
    restored,
    reverse,
    untracked,
  }
}
function showInspector() {
  inspect(state(), shelf, {
    select(id) {
      selected = new Set([id])
      edge = null
      render()
    },
    wire(i) {
      edge = i
      selected.clear()
      render()
    },
    enter,
    seek,
    jumpToStep,
    notice,
    program(id) {
      const n = model.g.nodes[id - 1]
      const item = itemFor(n.graph)
      openProgram({
        ...item,
        name: n.name || item.name,
        defaultInputs: inputsFor(model, id, 'graph', time).inputs,
      })
    },
    pause: stop,
    rename(id, name) {
      const nodes = model.g.nodes.slice()
      if (!name || nodes[id - 1].name === name) return
      const n = { ...nodes[id - 1], name }
      nodes[id - 1] = n
      commit({ ...model.g, nodes })
      remember(n)
      selected.add(id)
      render()
    },
    enable,
  })
}
function enable(key, override, id) {
  checkpoint()
  if (override) overrides.set(key, override)
  else overrides.delete(key)
  refresh(time, { retainReport: true })
  selected = new Set([id])
  render()
}
function render(travel) {
  const s = event(),
    { check, result, reversible } = model
  if (lens === 2) model.hardware()
  const view = state()
  canvas.render(view, travel)
  $('remove').disabled = !selected.size && edge == null
  $('insert').hidden = edge == null
  $('extract').disabled = !selected.size || !check.ok
  $('inline').disabled =
    selected.size !== 1 || model.g.nodes[[...selected][0] - 1]?.kind !== 'Box' || !check.ok
  $('stats').innerHTML =
    `<span class="${check.ok ? 'ok' : 'warn'}">Linear ${check.ok ? '✓' : '×'}</span><span class="${reversible ? 'ok' : ''}">Reversible ${reversible ? '✓' : '–'}</span><span title="Encoded bits discarded by traced Forget nodes. Native overrides are untracked." class="${s?.totalHeatBits ? 'warn' : ''}">Erased: ${s?.totalHeatBits || 0}b${view.untracked ? ' + ?' : ''}</span><span><i>Peak </i>Ancillas: ${result.peakAncillas || 0}</span>`
  const io = coroutine()
  $('live').disabled = io
  $('live').title = io ? 'Waiting for I/O between turns' : 'Continuously update outputs and wire values (L)'
  $('repeat').disabled = io || (!repeat && (!end() || !result.ok))
  $('repeat').title = io ? 'Waiting for I/O between turns' : 'Repeat playback'
  $('live').setAttribute('aria-pressed', live)
  $('repeat').setAttribute('aria-pressed', repeat)
  const status = !result.ok
    ? result.error
    : live
      ? 'Latest wire values'
      : s
        ? (s.opLabel || s.kind) +
          (s.desc && s.opLabel !== s.desc ? ' · ' + s.desc : '') +
          (s.loopIter ? ' #' + s.loopIter : '')
        : end()
          ? 'Ready to run'
          : 'Direct wires'
  $('event').title = status
  $('event').innerHTML =
    `<b>${time} / ${end()}</b><span class="${result.ok ? '' : 'warn'}">${esc(status)}</span><small>${playStatus()}</small>`
  $('timeline').value = time
  $('rail').style.setProperty('--progress', (time / (end() || 1)) * 100 + '%')
  $('home').disabled = $('back').disabled = $('reverse').disabled = !time && !playing
  $('end').disabled = $('next').disabled = time === end() && !current().automatic
  $('play').disabled = !end() && !current().automatic
  document.querySelectorAll('[data-page="io"]').forEach((b) => b.classList.toggle('ready', coroutine()))
  reflect(view, preset, {
    pause: stop,
    enable,
    notice,
    catalog,
    itemFor,
    open: openProgram,
    pin: pinProgram,
    choose: (item) => attempt(() => putProgram(0, item)),
    args: editArgs,
    drag: dragProgram,
  })
  if (tab === 'inspect') showInspector()
  if (tab === 'io') terminal()
}
function playStatus() {
  if (playing) return repeat ? 'Repeating' : 'Playing'
  if (!model.result.ok) return model.check.ok ? 'Error' : 'Check wiring'
  return time === end() ? 'Complete' : time ? 'Paused' : 'Start'
}
function stop() {
  clearTimeout(timer)
  playing = 0
  $('play').innerHTML = icon('play', 19)
  $('play').setAttribute('aria-label', 'Play')
  $('reverse').classList.remove('on')
  const status = $('event').querySelector('small')
  if (status && model) status.textContent = playStatus()
}
function seek(to, animate = false) {
  live = false
  const old = wires(),
    before = time
  time = Math.max(0, Math.min(end(), to))
  if (canvas.focusId) canvas.focus(event()?.nodeId || canvas.initialFocus())
  const back = time < before,
    step = model.events[Math.max(before, time) - 1]
  restored = back ? (model.events[before - 1]?.totalHeatBits || 0) - (event()?.totalHeatBits || 0) : 0
  render(
    animate && Math.abs(time - before) === 1
      ? { old, step, back, duration: 320 / speed(), bits: step.delta }
      : null,
  )
}
function jumpToStep(k) {
  stop()
  seek(k)
  if (mobile.matches) showPage('canvas')
}
function step(dir) {
  live = false
  if (dir > 0 && time === end() && current().automatic) return up(stack.length - 2, true)
  const next = model.events[time]
  if (dir > 0 && into && next?.kind === 'Box' && !model.enabled.has(next.nodeId))
    return enter(next.nodeId, 'graph', true)
  seek(time + dir, true)
}
function play(dir = 1) {
  if (playing) {
    stop()
    render()
    return
  }
  live = false
  if (dir > 0 && time === end() && !current().automatic) seek(0)
  function tick() {
    const done = dir < 0 ? !time : time === end() && !current().automatic
    if (done && (!repeat || !end() || !model.result.ok)) {
      stop()
      render()
      return
    }
    playing = dir
    if (done) seek(dir > 0 ? 0 : end())
    else step(dir)
    playing = dir
    $('play').innerHTML = icon('pause', 19)
    $('play').setAttribute('aria-label', 'Pause')
    $('reverse').classList.toggle('on', dir < 0)
    timer = setTimeout(tick, 540 / speed())
  }
  tick()
}
function invert() {
  if ($('dagger').disabled) return notice('Select a reversible root graph first')
  checkpoint()
  reverse = !reverse
  positions.clear()
  overrides.clear()
  current().g = dagger(model.g)
  current().inputs = model.result.outputs
  refresh()
}
function setLens(i) {
  lens = i
  document.body.dataset.lens = lenses[i]
  ;[...$('lenses').children].forEach((b, j) => b.setAttribute('aria-pressed', j === i))
  $('legend').innerHTML = legends[i]
    .split('|')
    .map((x) => '<span>' + x + '</span>')
    .join('')
  if (model) render()
}
function setTheme(theme) {
  document.documentElement.dataset.theme = theme
  $('theme').innerHTML = icon(theme === 'dark' ? 'light' : 'dark')
  $('theme').title = theme === 'dark' ? 'Use light theme' : 'Use dark theme'
}
function extract() {
  if ($('extract').disabled) return notice('Select nodes in a linear region')
  let index = shelf.size + 1
  while (savedBoxes.some((n) => n.name === 'box_' + index)) index++
  const g = boxSelection(model.g, selected, 'box_' + index)
  const n = g.nodes.at(-1)
  commit(g, model.inputs, { removed: selected })
  remember(n)
  library('build')
  selected.add(g.nodes.length)
  showPage(mobile.matches ? 'canvas' : 'inspect')
  render()
  const description = $('caption').querySelector('span')
  const message = document.createElement('span')
  message.className = 'ok'
  message.setAttribute('role', 'status')
  message.textContent = n.name + ' pinned to Build · Rename in Inspect'
  description.replaceWith(message)
  setTimeout(() => message.replaceWith(description), 3800)
}
function inline() {
  if ($('inline').disabled) return notice('Select one Box to inline')
  commit(inlineBox(model.g, [...selected][0]), model.inputs, { removed: selected })
}
function remove() {
  if (edge != null) commit({ ...model.g, edges: model.g.edges.filter((_, i) => i !== edge) })
  else if (selected.size) commit(removeNodes(model.g, selected), model.inputs, { removed: selected })
}
function boxNode({ name, graph }) {
  return { kind: 'Box', name, graph }
}
function dropItem(n, pos, wire) {
  if (mobile.matches) showPage('canvas')
  const g = insertNode(model.g, n, wire)
  const id = g.nodes.length
  commit(g)
  if (pos || positions.size) {
    const b = canvas.layout.nodes.at(-1)
    const target = pos && wire == null ? pos : { x: b.x + b.w / 2, y: b.y + b.h / 2 }
    positions = new Map(positions).set(positionKey(path(), id), freePosition(canvas.layout, b, target))
    drawLayout(true)
  }
  selected.add(id)
  const b = canvas.layout.nodes[id - 1]
  if (canvas.zoom < 0.35 || canvas.clipped(b.x + b.w / 2, b.y + b.h / 2, b.w / 2, b.h / 2)) canvas.focus(id)
  render()
}
function pop(x, y, html, pin) {
  const p = $('popover')
  p.innerHTML = html
  p.hidden = false
  const r = $('viewport').getBoundingClientRect()
  p.style.maxWidth = r.width - 20 + 'px'
  p.style.maxHeight = r.height - 20 + 'px'
  const above = y - r.top - 20
  const below = r.bottom - y - 20
  const flip = p.offsetHeight > below && above > 0
  if (flip && above >= 100 && !mobile.matches) p.style.maxHeight = above + 'px'
  const w = p.offsetWidth,
    h = p.offsetHeight
  const top = flip ? y - h - 10 : y + 10
  p.style.left = Math.max(r.left + 10, Math.min(r.right - w - 10, x + 10)) + 'px'
  p.style.top = Math.max(r.top + 10, Math.min(r.bottom - h - 10, top)) + 'px'
  if (pin) {
    const ends = [...$('ports').querySelectorAll('[data-pin]')]
      .filter((el) => el.dataset.pin[0] !== pin.side)
      .map((el) => el.getBoundingClientRect())
    const coords = []
    for (const left of [x + 14, x - w - 14, r.left + 10, r.right - w - 10])
      for (const up of [y + 14, y - h - 14, r.top + 10, r.bottom - h - 10]) {
        const a = Math.max(r.left + 10, Math.min(r.right - w - 10, left))
        const b = Math.max(r.top + 10, Math.min(r.bottom - h - 10, up))
        const overlaps = ends.filter(
          (t) => t.left < a + w && t.right > a && t.top < b + h && t.bottom > b,
        ).length
        const dx = Math.max(a - x, x - a - w, 0),
          dy = Math.max(b - y, y - b - h, 0)
        coords.push({ a, b, score: overlaps * 10000 + (!dx && !dy ? 10000 : 0) + Math.hypot(dx, dy) })
      }
    const best = coords.sort((a, b) => a.score - b.score)[0]
    p.style.left = best.a + 'px'
    p.style.top = best.b + 'px'
  }
  return p
}
function port(p, x, y) {
  if (pending && pending.side !== p.side) return wirePins(pending, p)
  clearSelection()
  render()
  pending = p
  canvas.svg.querySelector('#ports [data-pin="' + p.key + '"]').classList.add('pending')
  if (!canvas.bad.has(p.key)) return
  if (mobile.matches) {
    $('fixWire').hidden = false
    return
  }
  repairMenu(p, x, y)
}
$('fixWire').onclick = () => {
  const rect = $('fixWire').getBoundingClientRect()
  if (pending) repairMenu(pending, rect.left, rect.top)
}
function repairMenu(p, x, y) {
  const options = p.side === 's' ? ['Forget', 'Unleaf', 'CopyBit', 'Unpair'] : ['Leaf', 'Pair']
  const menu = pop(
    x,
    y,
    '<h2>' +
      canvas.bad.get(p.key) +
      ' wire</h2>' +
      [...options, 'Boundary']
        .map(
          (k) =>
            '<button data-fix="' +
            k +
            '">' +
            (k === 'Boundary'
              ? 'Add Boundary Port'
              : k === 'CopyBit'
                ? 'Insert CopyBit Box'
                : 'Insert ' + k) +
            '</button>',
        )
        .join('') +
      '<small>Or connect to the opposite pin</small>',
    p,
  )
  menu.onclick = (e) => {
    const a = e.target.dataset.fix
    if (a) commit(repair(model.g, p, a))
  }
}
const examples = new WeakMap()
const interpreting = () => model.tool === 'meta_self_interp'
const transforming = () => model.tool === 'meta_dagger'
const chained = () => model.tool === 'invert_and_run'
function itemFor(g, inverseOf, where) {
  const original = model.inputs.findIndex((t) => graphValue(t) === g)
  const known = catalog().find((p) => hash(p.graph) === hash(g))
  const item = { graph: g, name: g.name || known?.name || 'graph_' + hash(g).slice(0, 6) }
  if (original >= 0) {
    item.port = original
    item.defaultInputs = examples.get(model.inputs[original]) || known?.defaultInputs
  }
  if (inverseOf) {
    const before = itemFor(inverseOf)
    item.name = known?.name || 'undo_' + before.name
    item.graph = { ...labelInverse(g, inverseOf), name: item.name }
    item.inverseOf = before
  }
  if (where?.startsWith('Current region')) return regionItem()
  return item
}
function regionItem() {
  return { name: current().label, graph: model.g, defaultInputs: model.inputs }
}
function withExample(item) {
  if (!item.inverseOf) return item
  const src = item.inverseOf
  const result = evaluate(src.graph, defaults(src), { maxSteps: 150000, recordSnapshots: false })
  return result.ok ? { ...item, defaultInputs: result.outputs } : item
}
function pinProgram(item) {
  attempt(() => {
    const { name, graph, defaultInputs } = withExample(checkProgram(item))
    checkpoint()
    const persisted = remember({ kind: 'Box', name, graph, defaultInputs })
    $('undo').disabled = false
    $('redo').disabled = true
    library('build')
    notice(
      'Pinned ' +
        name +
        (persisted ? ' to the Box shelf' : ' for this session only · browser storage unavailable'),
    )
    render()
  })
}
function encodeProgram(item) {
  checkProgram(item)
  const tree = graphToTree({ ...item.graph, name: item.name })
  if (item.defaultInputs) examples.set(tree, item.defaultInputs)
  return tree
}
function interpreterInputs(item) {
  return item.id === 'tree_mirror' ? LEAF : pack(defaults(item))
}
function putProgram(p, item) {
  const program = withExample(item)
  const inputs = model.inputs.slice()
  inputs[p] = encodeProgram(program)
  if (!p && interpreting()) inputs[1] = interpreterInputs(program)
  if (!p && chained()) {
    const result = evaluate(program.graph, defaults(program), { maxSteps: 150000, recordSnapshots: false })
    inputs[1] = pack(result.ok ? result.outputs : blank(arity(program.graph)[1]))
  }
  commit(model.g, inputs)
  notice('Loaded ' + item.name + ' as a program')
}
function browse(p) {
  clearPending()
  browsePrograms(catalog(), (item) => attempt(() => putProgram(p, item)))
}
function chooseProgram(p, x, y) {
  const g = graphValue(model.inputs[p])
  const options = preset.vectors && p === 0 && preset.category === 6 ? preset.vectors : []
  const menu = pop(
    x,
    y,
    '<h2>Program input</h2><button class="primary" data-browse>Choose program…</button>' +
      (g ? '<button data-view>Open ' + esc(itemFor(g).name) + ' ↗</button>' : '') +
      '<small>Or drag a Box here from Build.</small>' +
      options
        .map(([[tree, arg]], i) => {
          const graph = graphValue(tree)
          if (!graph) return ''
          const label = itemFor(graph).name
          return (
            '<button data-vector="' +
            i +
            '">' +
            esc(label.startsWith('graph_') ? 'Example ' + (i + 1) : label) +
            (arg ? ' · ' + esc(value(arg, 'Tree')) : '') +
            '</button>'
          )
        })
        .join(''),
  )
  menu.onclick = (e) =>
    attempt(() => {
      const d = e.target.dataset
      if (d.browse != null) browse(p)
      if (d.view != null) {
        clearPending()
        openProgram(itemFor(g))
      }
      if (d.vector != null) commit(model.g, options[+d.vector][0])
    })
}
function editArgs() {
  stop()
  const g = graphValue(model.inputs[0])
  if (!g) return notice('Choose a program first')
  const code = chained() ? graphValue(model.events[0]?.outputs[0]) : g
  if (!code) return notice('Choose a reversible program first')
  argumentsDialog(itemFor(code, chained() && g), model.inputs[1], (t) =>
    commit(model.g, [model.inputs[0], t]),
  )
}
function visitProgram(item, destination) {
  const program = withExample(checkProgram(item))
  const parent = { ...workspace(), port: destination ? null : item.port }
  if (destination === 'invert_and_run') {
    choose(
      {
        name: invertAndRun.name,
        graph: invertAndRun,
        category: 0,
        description: 'Step once to run the inverse on the middle wire. Click Inputs to try another value.',
        defaultInputs: [encodeProgram(program.inverseOf), pack(defaults(program))],
      },
      parent,
    )
    setLens(3)
    seek(1)
  } else if (destination) {
    const args = [encodeProgram(program)]
    if (destination === 'meta_self_interp') args.push(interpreterInputs(program))
    choose({ ...byId[destination], defaultInputs: args }, parent)
    setLens(3)
  } else {
    choose(
      {
        name: program.name,
        category: 0,
        description: 'Working copy · Pin to keep this version',
        graph: program.graph,
        defaultInputs: defaults(program),
      },
      parent,
    )
    setLens(0)
  }
}
function openProgram(item) {
  stop()
  programDialog(item, {
    pin: pinProgram,
    edit: (p) => attempt(() => visitProgram(p)),
    run: (p) => attempt(() => visitProgram(p, 'meta_self_interp')),
    invert: (p) => attempt(() => visitProgram(p, 'meta_dagger')),
    audit: (p) => attempt(() => visitProgram(p, 'meta_heat_audit')),
    chain: item.inverseOf && !chained() ? (p) => attempt(() => visitProgram(p, 'invert_and_run')) : null,
  })
}
function returnToParent(replace) {
  const item = regionItem(),
    parent = context
  const { port } = parent
  if (replace) checkProgram(item)
  suspendDrafts()
  resumeWorkspace(parent)
  if (replace) putProgram(port, item)
}
$('returnTo').onclick = () => returnToParent(false)
$('replaceInput').onclick = () => attempt(() => returnToParent(true))
$('useGraph').onclick = () => openProgram(regionItem())

const dragType = 'application/wire-tree'
let draggingProgram, draggingNode
function dragProgram(e, item) {
  stop()
  e.target.addEventListener('dragend', clearDrag, { once: true })
  draggingProgram = item
  draggingNode = boxNode(item)
  e.dataTransfer.setData(dragType, JSON.stringify({ program: true }))
  document.body.classList.add('dragProgram')
}
function dropPad(e) {
  return e.target.closest('.pad.input[data-program-input]')
}
$('presets').ondragstart = (e) => {
  const p = names().find((p) => p.id === e.target.closest('[data-id]')?.dataset.id)
  if (p) dragProgram(e, p)
}
$('shelf').ondragstart = (e) => {
  const item = shelf.get(e.target.closest('[data-box]')?.dataset.box)
  if (item) dragProgram(e, item)
}
function clearPreview() {
  svg.querySelector('.dropTarget')?.classList.remove('dropTarget')
  $('dropHint').hidden = true
}
function clearDrag() {
  draggingProgram = null
  draggingNode = null
  document.body.classList.remove('dragProgram', 'overShelf')
  clearPreview()
}
$('library').ondragover = (e) => {
  if (!draggingProgram) return
  e.preventDefault()
  document.body.classList.add('overShelf')
}
$('library').ondragleave = (e) => {
  if (!$('library').contains(e.relatedTarget)) document.body.classList.remove('overShelf')
}
$('library').ondrop = (e) => {
  if (!draggingProgram) return
  e.preventDefault()
  pinProgram(draggingProgram)
}

function editInput(p, x, y) {
  const resume = repeat && playing
  stop()
  const t = model.inputs[p],
    shape = model.shapes.inShapes[p]
  const apply = (newValue) => {
    commit(
      model.g,
      model.inputs.map((v, i) => (p === i ? newValue : v)),
    )
    if (resume && repeat && model.result.ok && end()) {
      if (resume < 0) seek(end())
      play(resume)
    }
  }
  if (shape === 'Bit') return apply(bit(1 - asBit(t)))
  if (shape === 'Graph' || graphValue(t)) {
    chooseProgram(p, x, y)
    return
  }
  if (p === 1 && (interpreting() || chained())) return editArgs()
  const codec = word(shape),
    number = shape === 'Nat' || codec
  const menu = pop(
    x,
    y,
    `<h2>${number ? esc(shape) : 'Tree · preorder bits'}</h2><form><input aria-label="Input value" value="${number ? value(t, shape) : treeToBits(t)}"><div class="row"><button type="button">${number ? '+1' : 'Cycle'}</button><button class="primary">Apply</button></div></form><small>${number ? 'Enter a non-negative integer' : 'A fork needs two children. Try a bit.'}</small>${number ? '' : '<div class="row bitChoices"><button data-tree="0">0 · Leaf</button><button data-tree="100">1 · Fork (100)</button></div>'}${number ? '' : '<button data-browse>Choose program…</button>'}`,
  )
  const field = menu.querySelector('input')
  field.select()
  const samples = ['0', '100', '11000', '10100', '1100100']
  menu.onclick = (e) => {
    if (e.target.closest('[data-browse]')) browse(p)
    if (e.target.dataset.tree) apply(bitsToTree(e.target.dataset.tree))
  }
  menu.querySelector('button').onclick = () =>
    attempt(
      () =>
        (field.value = number
          ? String(BigInt(field.value) + 1n)
          : samples[(samples.indexOf(field.value) + 1) % samples.length]),
    )
  menu.querySelector('form').onsubmit = (e) => {
    e.preventDefault()
    attempt(() =>
      apply(codec ? codec.encode(field.value) : number ? smallNat(field.value) : bitsToTree(field.value)),
    )
  }
}
function smallNat(s) {
  if (!/^\d+$/.test(s) || +s > 10000) throw Error('Enter a Nat from 0 to 10000')
  return nat(+s)
}

function activate(target, x, y, shift = false, alt = false) {
  const pin = target.closest('[data-pin]'),
    pad = target.closest('[data-pad]')
  const node = target.closest('[data-node]'),
    wire = target.closest('[data-wire]')
  if (pin) return port(canvas.layout.pins.get(pin.dataset.pin), x, y)
  clearPending()
  if (pad && pad.dataset.side === 's') return editInput(+pad.dataset.pad, x, y)
  if (pad) {
    const g = graphValue(model.result.outputs[+pad.dataset.pad])
    if (g) return openProgram(itemFor(g, transforming() && graphValue(model.inputs[0])))
  }
  if (!shift) selected.clear()
  edge = null
  if (pad) edge = model.g.edges.findIndex((e) => !e.dn && e.dp === +pad.dataset.pad)
  else if (wire) {
    edge = +wire.dataset.wire
    const g = graphValue(wires()[edge])
    if (g) {
      const inverse = transforming()
        ? model.result.outputs[0]
        : chained()
          ? model.events[0]?.outputs[0]
          : null
      return openProgram(itemFor(g, wires()[edge] === inverse && graphValue(model.inputs[0])))
    }
  } else if (node) {
    const id = +node.dataset.node
    if (alt) {
      selected = new Set([id])
      const k = firingStep(model.events, id)
      if (k && event()?.nodeId !== id) return jumpToStep(k)
    } else if (shift && selected.has(id)) selected.delete(id)
    else selected.add(id)
  }
  if (edge < 0) edge = null
  render()
}
function clearPending() {
  pending = null
  $('fixWire').hidden = true
  $('popover').hidden = true
  canvas.svg.querySelector('.pin.pending')?.classList.remove('pending')
}
function openNode(target) {
  const id = Number(target.closest('[data-node]')?.dataset.node)
  if (!id) return
  const parts = children(model.g.nodes[id - 1])
  const part =
    target.closest('[data-child]')?.dataset.child || (event()?.nodeId === id && event().activeArm) || parts[0]
  if (part) enter(id, part)
}
const svg = canvas.svg
function touchPin(e, opposite) {
  const pt = canvas.local(e.clientX, e.clientY)
  let closest,
    radius = opposite ? 22 : 16
  for (const p of canvas.layout.pins.values()) {
    if (p.side === opposite) continue
    const distance = Math.hypot(pt.x - p.x, pt.y - p.y) * canvas.zoom
    if (distance >= radius) continue
    if (!opposite && !p.id && e.target.closest('.pad') && distance > 26 * canvas.zoom) continue
    closest = p
    radius = distance
  }
  return closest
}
function wireTarget(e, pin) {
  if (e.pointerType === 'touch') return touchPin(e, pin.side)
  const hit = document.elementFromPoint(e.clientX, e.clientY)?.closest('#ports [data-pin]')
  return hit && canvas.layout.pins.get(hit.dataset.pin)
}
function clearGesture() {
  $('gesture').replaceChildren()
  svg.querySelector('.pin.snap')?.classList.remove('snap')
}
function cancelGesture() {
  const restore = drag?.type === 'node' && drag.moved
  if (restore) positions = drag.positions
  drag = null
  clearGesture()
  if (restore) {
    drawLayout()
    canvas.render(state())
  }
}
bindPointers(svg, {
  start(e) {
    focusSibling(e.target)
    const pt = canvas.local(e.clientX, e.clientY)
    const target = e.target,
      node = target.closest('[data-node]'),
      exact = target.closest('[data-pin]')
    const touch = e.pointerType === 'touch'
    const pin = touch ? touchPin(e) : exact && canvas.layout.pins.get(exact.dataset.pin)
    const b = canvas.layout.nodes[Number(node?.dataset.node) - 1]
    const type = pin
      ? 'pin'
      : target.closest('[data-pad]')
        ? 'pad'
        : b
          ? 'node'
          : e.shiftKey || $('select').classList.contains('on')
            ? 'lasso'
            : 'pan'
    drag = {
      type,
      target,
      b,
      pin,
      pt,
      x: e.clientX,
      y: e.clientY,
      ox: canvas.x,
      oy: canvas.y,
      positions: new Map(positions),
      touch,
    }
  },
  move(e) {
    if (!drag) return
    const { pt, type, pin, b, x, y, ox, oy } = drag
    if (!drag.moved && Math.hypot(e.clientX - x, e.clientY - y) < (drag.touch ? 8 : 4)) return
    if (!drag.moved && type !== 'pan') stop()
    drag.moved = true
    const p = canvas.local(e.clientX, e.clientY)
    if (type === 'node') {
      positions = new Map(positions).set(positionKey(path(), b.id), {
        x: b.x + p.x - pt.x,
        y: b.y + p.y - pt.y,
      })
      drawLayout()
      canvas.render(state())
    }
    if (type === 'pan') {
      canvas.focusId = 0
      canvas.x = ox + e.clientX - x
      canvas.y = oy + e.clientY - y
      canvas.transform()
    }
    if (type === 'pin') {
      const hit = wireTarget(e, pin)
      svg.querySelector('.pin.snap')?.classList.remove('snap')
      if (hit) svg.querySelector('#ports [data-pin="' + hit.key + '"]')?.classList.add('snap')
      canvas.gesture(pin, pt, hit || p)
    }
    if (type === 'lasso') canvas.gesture(null, pt, p)
  },
  finish(e) {
    if (!drag) return
    const { type, pin, moved, target, pt, positions: saved, touch } = drag
    drag = null
    clearGesture()
    if (!moved) {
      if (pin || !target.closest('.pad.input')) stop()
      if (pin) return attempt(() => port(pin, e.clientX, e.clientY))
      const multiple = e.shiftKey || (touch && $('select').classList.contains('on') && type === 'node')
      attempt(() => activate(target, e.clientX, e.clientY, multiple, e.altKey))
      if (type === 'node' && !multiple) return target.closest('[data-node]')
    } else if (type === 'node') {
      const after = positions
      positions = saved
      checkpoint()
      positions = after
      $('undo').disabled = false
      $('redo').disabled = true
    } else if (type === 'pin') {
      const hit = wireTarget(e, pin)
      if (hit) attempt(() => wirePins(pin, hit))
    } else if (type === 'lasso') {
      const p = canvas.local(e.clientX, e.clientY)
      clearSelection()
      for (const b of canvas.layout.nodes) {
        if (
          b.x + b.w >= Math.min(p.x, pt.x) &&
          b.x <= Math.max(p.x, pt.x) &&
          b.y + b.h >= Math.min(p.y, pt.y) &&
          b.y <= Math.max(p.y, pt.y)
        )
          selected.add(b.id)
      }
      render()
    }
  },
  cancel: cancelGesture,
  navigate(from, to, target) {
    canvas.x += to.x - from.x
    canvas.y += to.y - from.y
    zoom(to.span / from.span, to.x, to.y, target)
  },
  open(target, x, y) {
    if (target === svg) pickNode(canvas.local(x, y))
    else if (target?.closest('#wires [data-wire]')) pickNode()
    else if (target) attempt(() => openNode(target))
  },
})
function screenView(scene) {
  if (!scene?.camera || !svg.clientWidth) return
  const { x, y, zoom } = scene.camera
  const r = svg.getBoundingClientRect()
  return { x: x + r.left, y: y + r.top, zoom }
}
function focusSibling(target) {
  const scene = canvas.view.scenes.get(target?.closest('.scene')?.dataset.path)
  if (!scene?.parent || scene === canvas.view.active || scene.parent !== canvas.view.active.parent) return
  const view = screenView(scene)
  const parent = stack.at(-2)
  const savedCamera = parent.camera
  const [id, part] = scene.path.split('/').at(-1).split('.')
  up(stack.length - 2, false, screenView(scene.parent))
  enter(+id, part, false, view)
  parent.camera = savedCamera
}
function zoom(factor, x, y, target) {
  if (factor > 1 && !playing) focusSibling(target)
  const node =
    target?.closest('#nodes [data-node]') ||
    (!target && selected.size === 1 ? canvas.nodeEls[[...selected][0] - 1] : null)
  const parts = node?.querySelectorAll('[data-child]')
  const part =
    target?.closest('#nodes [data-child]') ||
    (parts?.length === 1 ? parts[0] : node?.querySelector('[data-child].taken'))
  if (part && !target) {
    const rect = part.getBoundingClientRect()
    x = rect.left + rect.width / 2
    y = rect.top + rect.height / 2
  }
  const before = canvas.camera()
  const entering = !playing && !current().automatic && factor > 1 && part && canvas.zoom * factor >= 2.55
  canvas.magnify(factor, x, y, entering)
  if (playing || current().automatic) return
  if (entering) {
    const id = +node.dataset.node
    const key = part.dataset.child
    const scene = canvas.view.active.slots.get(id + '.' + key)?.scene
    if (!scene?.camera || scene.el.style.display === 'none') return
    const parent = current()
    enter(id, key, false, screenView(scene))
    parent.camera = before
  } else if (factor < 1) {
    while (canvas.view.active.parent && canvas.view.active.parent.camera.zoom < 2.1 && !current().automatic)
      up(stack.length - 2, false, screenView(canvas.view.active.parent))
  }
}
svg.onwheel = (e) => {
  e.preventDefault()
  if (drag || !e.deltaY) return
  const unit = e.deltaMode === 1 ? 16 : e.deltaMode === 2 ? svg.clientHeight : 1
  const delta = e.deltaY * unit * (e.ctrlKey ? 0.008 : 0.0015)
  zoom(Math.exp(-Math.max(-2, Math.min(2, delta))), e.clientX, e.clientY, e.target)
}
function spliceTarget(e) {
  return draggingNode && !nodeArity(draggingNode).includes(0) ? e.target.closest('[data-wire]') : null
}
svg.ondragover = (e) => {
  if (!draggingNode) return
  e.preventDefault()
  clearPreview()
  if (draggingProgram) dropPad(e)?.classList.add('dropTarget')
  const wire = spliceTarget(e)
  if (wire) {
    wire.classList.add('dropTarget')
    const [a, b] = nodeArity(draggingNode)
    const extra = a + b - 2
    $('dropHint').textContent =
      'Insert ' +
      (draggingNode.name || draggingNode.kind) +
      ' on wire ' +
      (+wire.dataset.wire + 1) +
      (extra ? ' · first ports connect, ' + extra + ' left to wire' : '')
    $('dropHint').hidden = false
  }
}
svg.ondragleave = (e) => {
  if (!svg.contains(e.relatedTarget)) clearPreview()
}
svg.ondrop = (e) => {
  if (!draggingNode) return
  e.preventDefault()
  clearPreview()
  focusSibling(e.target)
  attempt(() => {
    const pad = dropPad(e)
    if (draggingProgram && pad) return putProgram(+pad.dataset.pad, draggingProgram)
    if (draggingProgram && e.target.closest('.pad')) return notice('Drop onto a Tree or Graph input')
    if (draggingProgram) checkProgram(draggingProgram)
    const wire = spliceTarget(e)
    dropItem(draggingNode, canvas.local(e.clientX, e.clientY), wire ? +wire.dataset.wire : undefined)
  })
}
function rememberCursor() {
  const field = $('editor')
  if (!draft || field.value !== draft.source || !field.getClientRects().length) return
  draft.cursor = [field.selectionStart, field.selectionEnd, field.selectionDirection]
  draft.scroll = [field.scrollLeft, field.scrollTop]
}
function restoreDraft(g) {
  rememberCursor()
  draft = drafts.get(preset)?.get(draftKey())
  if (draft) {
    ;({ sugar, source, functionContext } = draft)
    $('metadata').checked = draft.metadata
  }
  document.body.classList.toggle('hasDraft', !!draft)
  $('draftConflict').hidden = !draft || draft.base === printDisp(g)
  $('replaceDraft').checked = false
}
function discardDraft() {
  drafts.get(preset)?.delete(draftKey())
  draft = null
  document.body.classList.remove('hasDraft')
  $('draftConflict').hidden = true
}
function editor() {
  if (!draft) {
    functionContext = sugar ? surfaceContext(model.g, catalog()) : null
    source = sugar
      ? printSurface(model.g, functionContext)
      : printDisp(model.g, { metadata: $('metadata').checked })
  }
  $('metadata').parentElement.hidden = sugar
  $('metadata').disabled = !!draft
  $('source').classList.toggle('on', !sugar)
  $('sugar').classList.toggle('on', sugar)
  $('sourceHelp').hidden = !sugar
  if (sugar) {
    const bindings = Array.from(functionContext.bindings, ([op, key]) => {
      const n = functionContext.ops.get(op)
      const local = n.kind === 'Box' && !catalog().some((p) => p.name === n.name && hash(p.graph) === key)
      return (
        '<span class="' +
        (local ? 'warn' : '') +
        '" title="' +
        key +
        '">' +
        esc(op) +
        ' · ' +
        key.slice(0, 6) +
        (local ? ' · local' : '') +
        '</span>'
      )
    })
    $('sourceHelp').innerHTML =
      'Linear Disp subset · let, tuples, pair, if and shelf calls. ' +
      (bindings.length
        ? 'Copy full graph to include these bindings.<div id="bindings">' + bindings.join('') + '</div>'
        : 'Use each wire once.')
  }
  const field = $('editor')
  if (field.value !== source) field.value = source
  if (draft?.cursor) {
    field.setSelectionRange(...draft.cursor)
    field.scrollTo(...draft.scroll)
  }
  diagnose()
}
function validAnnotations(g) {
  const fields = ['inShapes', 'outShapes', 'inLabels', 'outLabels']
  return (
    fields.every((k) => g[k] == null || (Array.isArray(g[k]) && g[k].every((x) => typeof x === 'string'))) &&
    g.nodes.every(
      (n) =>
        (n.name == null || typeof n.name === 'string') && children(n).every((k) => validAnnotations(n[k])),
    )
  )
}
function diagnose() {
  const parsed = sugar ? parseSurface(source, model.g, functionContext) : parseDisp(source)
  const err = parsed.error
  let message = err ? 'Line ' + err.line + ', col ' + err.col + ' · ' + err.message : ''
  if (parsed.ok) {
    const check = checkLinearity(parsed.graph)
    message = check.ok ? 'Valid · ' + parsed.graph.nodes.length + ' nodes' : check.errors[0]
    if (
      !check.ok &&
      check.errors.some((m) => /Unknown|Invalid|Wrong|Insufficient|needs tag|arities disagree/.test(m))
    )
      parsed.ok = false
    if (!validAnnotations(parsed.graph)) {
      parsed.ok = false
      message = 'Region labels and shapes must be lists of strings'
    }
  }
  $('diagnostics').textContent = message
  $('diagnostics').classList.toggle('warn', !parsed.ok)
  const blocked = !$('draftConflict').hidden && !$('replaceDraft').checked
  $('apply').disabled = !parsed.ok || blocked
  $('copyGraph').disabled = !!draft
  $('copyGraph').title = draft
    ? 'Apply or discard your edits first'
    : 'Copy Graph.new with all definitions and labels'
  $('source').disabled = !!draft && sugar
  $('sugar').disabled = !!draft && !sugar
  $('resetCode').hidden = !draft
  return blocked ? { ok: false } : parsed
}
$('replaceDraft').onchange = diagnose
$('resetCode').onclick = () => {
  discardDraft()
  editor()
}
$('expandCode').onclick = () => {
  const wide = document.body.classList.toggle('writing')
  $('expandCode').textContent = wide ? 'Restore width' : 'Expand editor'
}
$('metadata').onchange = editor
$('editor').oninput = () => {
  $('metadata').disabled = true
  if (!draft) {
    draft = { sugar, functionContext, metadata: $('metadata').checked, base: printDisp(model.g) }
    if (!drafts.has(preset)) drafts.set(preset, new Map())
    drafts.get(preset).set(draftKey(), draft)
    document.body.classList.add('hasDraft')
  }
  draft.source = source = $('editor').value
  rememberCursor()
  diagnose()
}
$('source').onclick = () => {
  sugar = false
  editor()
}
$('sugar').onclick = () => {
  sugar = true
  editor()
}
async function copySource(full) {
  try {
    await navigator.clipboard.writeText(full ? printDisp(model.g) : $('editor').value)
    notice(
      full
        ? 'Copied Graph.new with all definitions'
        : sugar
          ? 'Copied function · bindings stay on this canvas'
          : 'Copied text',
    )
  } catch {
    if (full) {
      $('metadata').checked = true
      $('source').click()
    }
    $('editor').select()
    notice('Press Ctrl+C to copy')
  }
}
$('copy').onclick = () => copySource(false)
$('copyGraph').onclick = () => copySource(true)
$('apply').onclick = () =>
  attempt(() => {
    const parsed = diagnose()
    if (parsed.ok) {
      if (!draft) return notice('Canvas is up to date')
      const g = parsed.graph
      if (!sugar && !source.includes('// @region ')) {
        const before = arity(model.g)
        arity(g).forEach((n, i) => {
          if (n === before[i])
            for (const field of ['Labels', 'Shapes']) {
              const k = (i ? 'out' : 'in') + field
              if (model.g[k]) g[k] = model.g[k]
            }
        })
        if (model.g.name) g.name = model.g.name
      }
      discardDraft()
      commit(g, model.inputs, { relayout: true })
      collectBoxes(model.g, addBox)
      showShelf()
      notice('Canvas updated')
    }
  })
const byte = BitsN(8)
function outputText(t) {
  if (preset.id === 'console_counter' || format === 'Nat') return String(asNat(t))
  return new TextDecoder().decode(Uint8Array.from(asList(t), byte.decode))
}
function requestText() {
  const r = model.result
  if (!coroutine()) return 'Open console_counter or echo_repl to start.'
  if (!r.ok) return r.error
  if (r.kind === 'Done')
    return (
      'Done · ' + (preset.id === 'console_counter' ? value(r.answer) : asList(r.answer).length + ' lines')
    )
  if (r.request.tag === 'Leaf') return 'Yield(ReadLine)'
  return 'Yield(Print)  ' + outputText(r.request.r)
}
function terminal() {
  const active = coroutine() && model.result.ok
  const ready = active && time === end()
  const read = ready && model.result.request?.tag === 'Leaf'
  const text = attempt(requestText) ?? 'Invalid reply format'
  $('terminal').textContent = [...log, ready ? text : ''].join('\n')
  $('terminal').scrollTop = $('terminal').scrollHeight
  $('request').textContent = active && !ready ? 'Running to the next request…' : text
  $('ack').disabled = !ready || read || model.result.kind !== 'Yield'
  $('eof').disabled = !read
  $('reply')
    .querySelectorAll('input,button,select')
    .forEach((b) => (b.disabled = !read))
  $('resetIO').disabled = !coroutine()
}
function resume(input, display) {
  overrides.clear()
  const reply = model.result.resume(input)
  log.push(requestText(), '> ' + display)
  current().inputs = [reply]
  refresh()
  play()
}
$('reply').onsubmit = (e) => {
  e.preventDefault()
  attempt(() => {
    const line = $('line').value
    const encoding = $('encoding').value
    const t =
      encoding === 'Nat' ? smallNat(line) : list(Array.from(new TextEncoder().encode(line), byte.encode))
    format = encoding
    resume(lineReply(t), line)
    $('line').value = ''
  })
}
$('ack').onclick = () => resume(LEAF, 'Ack')
$('eof').onclick = () => resume(LEAF, 'EOF')
$('resetIO').onclick = () => {
  choose(preset)
  play()
}

function loadPreset(p) {
  choose(p)
  if (coroutine()) play()
}
$('search').oninput = showPresets
$('presets').onclick = (e) => {
  const id = e.target.closest('[data-id]')?.dataset.id
  if (id) loadPreset(names().find((p) => p.id === id))
  const index = e.target.closest('[data-copy]')?.dataset.copy
  if (index != null) choose(unfinishedCopies()[index])
}
const newForm = $('newGraph').querySelector('form')
function describeStarter() {
  const delta = +$('outputCount').value - +$('inputCount').value
  $('starter').textContent =
    delta === 0
      ? 'Straight wires connect each input to its output.'
      : delta > 0
        ? 'Leaf nodes supply the extra outputs.'
        : 'Pair nodes bundle extra inputs into the last output.'
}
$('new').onclick = () => {
  stop()
  newForm.reset()
  describeStarter()
  $('newGraph').showModal()
}
newForm.onchange = describeStarter
$('cancelNew').onclick = () => $('newGraph').close()
newForm.onsubmit = (e) => {
  e.preventDefault()
  const name = $('graphName').value.trim() || 'untitled'
  const inputs = +$('inputCount').value
  const graph = starter(name, inputs, +$('outputCount').value)
  $('newGraph').close()
  $('search').value = $('boxSearch').value = ''
  filter = 'all'
  showShelf()
  library('build')
  choose({
    category: 0,
    name,
    graph,
    defaultInputs: blank(inputs),
    description: 'Add a primitive or Box, then connect its pins. Save from Presets.',
  })
}
$('save').onclick = () => {
  const draft = !preset.id && stack.length === 1
  const name = prompt('Save this region as', current().label + (draft ? '' : '_custom'))?.trim()
  if (!name) return
  if (names().some((p) => p.id === name)) return notice('That name is already taken')
  const item = {
    category: 0,
    id: name,
    name,
    description: 'Saved in this browser',
    graph: model.g,
    defaultInputs: model.inputs,
  }
  if (save('presets', [...custom, item])) {
    custom.push(item)
    rebuildShelf()
    $('search').value = ''
    choose(item, context)
  }
}
$('palette').innerHTML = Object.keys(colors)
  .map(
    (kind) =>
      `<button draggable="true" data-kind="${kind}" style="--ink:var(--${colors[kind]})">${icon(kind)}${kind}</button>`,
  )
  .join('')
function pickNode(pos) {
  const dialog = $('nodePicker')
  if (document.querySelector('dialog[open]')) return
  stop()
  clearPending()
  const search = $('findNode')
  const splice = $('splice')
  const choices = $('nodeChoices')
  const wire = pos ? null : edge
  $('spliceOption').hidden = wire == null
  splice.checked = wire != null
  if (wire != null) $('spliceOption').querySelector('span').textContent = 'Insert on wire ' + (wire + 1)
  const kinds = Object.keys(colors)
  const nodes = [...kinds.map(primitive), ...catalog().map(boxNode)]
  function list() {
    const query = search.value.trim().toLowerCase()
    const basic = [],
      boxes = []
    nodes.forEach((n, i) => {
      const simple = i < kinds.length
      const name = simple ? n.kind : n.name
      if (!name.toLowerCase().includes(query)) return
      const [a, b] = nodeArity(n)
      const disabled = splice.checked && (!a || !b)
      const row =
        '<button data-choice="' +
        i +
        '" ' +
        (disabled ? 'disabled' : '') +
        ' style="--ink:var(--' +
        colors[n.kind] +
        ')">' +
        icon(n.kind) +
        '<span>' +
        esc(name) +
        '</span><small>' +
        a +
        ' → ' +
        b +
        '</small></button>'
      ;(simple ? basic : boxes).push(row)
    })
    choices.innerHTML =
      (basic.length ? '<h2>Primitives</h2><div>' + basic.join('') + '</div>' : '') +
        (boxes.length ? '<h2>Boxes</h2>' + boxes.join('') : '') || '<p>No matching nodes</p>'
    choices.scrollTop = 0
    $('pickerHelp').textContent = splice.checked
      ? 'The first input and output connect automatically. Wire any remaining red pins.'
      : 'Choose a node, then drag between pins or tap two pins to connect them.'
  }
  search.value = ''
  search.oninput = splice.onchange = list
  search.onkeydown = (e) => {
    if (e.key === 'Enter' && !e.isComposing) {
      e.preventDefault()
      choices.querySelector('button:enabled')?.click()
    }
  }
  choices.onclick = (e) => {
    const button = e.target.closest('[data-choice]')
    if (!button || button.disabled) return
    dialog.close()
    attempt(() => dropItem(nodes[+button.dataset.choice], pos, splice.checked ? wire : undefined))
  }
  list()
  dialog.showModal()
  if (!mobile.matches) search.focus()
}
$('add').onclick = $('insert').onclick = () => pickNode()
$('closePicker').onclick = () => $('nodePicker').close()
for (const id of ['palette', 'shelf']) {
  $(id).onclick = (e) => {
    const b = e.target.closest('button')
    if (!b) return
    attempt(() => {
      const n = b.dataset.kind ? primitive(b.dataset.kind) : boxNode(shelf.get(b.dataset.box))
      dropItem(n)
    })
  }
  if (id === 'palette')
    $(id).ondragstart = (e) => {
      stop()
      const kind = e.target.closest('button').dataset.kind
      draggingNode = primitive(kind)
      e.target.addEventListener('dragend', clearDrag, { once: true })
      e.dataTransfer.setData(dragType, kind)
    }
}
$('crumbs').onclick = (e) => {
  if (e.target.dataset.level != null) up(+e.target.dataset.level)
}
$('lenses').innerHTML = lenses
  .map((s, i) => `<button aria-label="${s}" title="${s} (${i + 1})">${icon(s)}${s}</button>`)
  .join('')
;[...$('lenses').children].forEach((b, i) => (b.onclick = () => setLens(i)))
document.querySelectorAll('button[data-page]').forEach((b) => (b.onclick = () => showPage(b.dataset.page)))
$('welcome').hidden = read('dismissed', false)
$('welcome').querySelector('button').onclick = () => {
  save('dismissed', true)
  $('welcome').hidden = true
}
$('live').onclick = () => {
  stop()
  repeat = false
  live = !live
  if (live) {
    time = end()
    restored = 0
  }
  render()
}
$('repeat').onclick = () => {
  repeat = !repeat
  if (repeat && !playing) play()
  else render()
}
$('timeline').oninput = () => {
  stop()
  seek(+$('timeline').value)
}
$('speed').oninput = () => {
  $('options').textContent = $('rate').querySelector('output').textContent = speed() + '×'
}
$('options').onclick = () =>
  $('options').setAttribute('aria-expanded', $('options').getAttribute('aria-expanded') !== 'true')
$('jump').onchange = () => {
  stop()
  canvas.focus(+$('jump').value)
  selected = new Set([+$('jump').value])
  edge = null
  render()
}
$('overview').onclick = () => (canvas.focusId ? canvas.fit() : canvas.focus(+$('jump').value))
$('mode').onchange = () => (into = $('mode').value === 'into')
for (const id of [
  'collapse',
  'select',
  'extract',
  'inline',
  'undo',
  'redo',
  'home',
  'reverse',
  'back',
  'play',
  'next',
  'end',
]) {
  const labels = {
    select: 'Select',
    extract: 'Box <kbd>B</kbd>',
    inline: 'Inline <kbd>U</kbd>',
    undo: 'Undo',
    redo: 'Redo',
  }
  $(id).innerHTML = icon(id) + (labels[id] || '')
  if ($(id).title) $(id).setAttribute('aria-label', $(id).title)
}
const controls = {
  collapse: () => document.body.classList.toggle('collapsed'),
  theme: () => {
    const theme = document.documentElement.dataset.theme === 'dark' ? 'light' : 'dark'
    setTheme(theme)
    save('theme', theme)
  },
  help: () => $('shortcuts').showModal(),
  undo: () => history(undo, redo),
  redo: () => history(redo, undo),
  dagger: invert,
  select: () => $('select').setAttribute('aria-pressed', $('select').classList.toggle('on')),
  remove,
  up: () => up(),
  extract,
  inline,
  plus: () => zoom(1.3),
  minus: () => zoom(1 / 1.3),
  scale: () => canvas.fit(),
  fit: () => canvas.fit(),
  home: () => {
    stop()
    seek(0)
  },
  end: () => {
    stop()
    seek(end())
  },
  next: () => {
    stop()
    step(1)
  },
  back: () => {
    stop()
    step(-1)
  },
  reverse: () => play(-1),
  play: () => play(),
}
for (const [id, fn] of Object.entries(controls)) $(id).onclick = () => attempt(fn)
document.addEventListener('pointerdown', (e) => {
  if (!e.target.closest('#popover')) $('popover').hidden = true
  if (!e.target.closest('#playOptions,#options')) $('options').setAttribute('aria-expanded', 'false')
})
document.addEventListener('keydown', (e) => {
  if (document.querySelector('dialog[open]')) return
  if (e.key === 'Escape') {
    stop()
    if (document.body.classList.contains('writing')) {
      $('expandCode').click()
      return
    }
    if (
      !$('popover').hidden ||
      selected.size ||
      edge != null ||
      pending ||
      $('select').classList.contains('on')
    ) {
      clearSelection()
      $('select').classList.remove('on')
      $('select').setAttribute('aria-pressed', 'false')
      render()
    } else up()
    return
  }
  if (e.target.closest('input,textarea,select,[contenteditable]')) return
  const key = e.key.toLowerCase()
  let fn
  if (e.ctrlKey || e.metaKey)
    fn = key === 'z' ? (e.shiftKey ? controls.redo : controls.undo) : key === 'y' ? controls.redo : null
  else if (key === 'enter' && svg.contains(e.target)) {
    const rect = e.target.getBoundingClientRect()
    fn = () =>
      e.target.closest('[data-child]') ? openNode(e.target) : activate(e.target, rect.x, rect.y, e.shiftKey)
  } else if (/^[1-4]$/.test(key)) fn = () => setLens(+key - 1)
  else
    fn = {
      ' ': e.shiftKey ? controls.reverse : controls.play,
      l: () => $('live').click(),
      n: () => $('add').click(),
      arrowright: controls.next,
      arrowleft: controls.back,
      home: controls.home,
      end: controls.end,
      0: controls.fit,
      '+': controls.plus,
      '=': controls.plus,
      '-': controls.minus,
      d: invert,
      b: extract,
      u: inline,
      delete: remove,
      backspace: remove,
      '?': controls.help,
    }[key]
  if (fn) {
    e.preventDefault()
    attempt(fn)
  }
})
arrangeWorkspace()
setTheme(read('theme', 'dark'))
setLens(0)
rebuildShelf()
choose(byId.cnot)
// Warm the costly default traces without delaying first paint.
const warm = presets.filter((p) => p.category === 6 || p.category === 4)
function prepare() {
  const p = warm.shift()
  const result = run(p.graph, p.defaultInputs, false)
  result.hardware()
  if (warm.length) requestIdleCallback(prepare)
}
if ('requestIdleCallback' in window) requestIdleCallback(prepare)
