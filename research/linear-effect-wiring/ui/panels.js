import { choices as graphChoices } from './programs.js'
import { arity, children, countForgets, nodeArity } from '../core/graph.js'
import { evaluate, verifyOverride, circuitDepth } from '../core/eval.js'
import { bit, treeToBits, formatTree, treeEq, treeSize } from '../core/tree.js'
import { overrideTable, byId } from '../presets/index.js'
import { $, esc, value, graphValue, hash, icon, colors, compactShape, treeDiagram } from './shared.js'
import { reflectionGraph } from './canvas.js'
import { firingStep } from './model.js'

let reports = new Map(),
  choices = new Map()
export function resetVerification() {
  reports.clear()
  choices.clear()
}

function comparison(a, b) {
  return (
    '<div class="comparison"><strong>Cost</strong><strong>Spec</strong><strong>Override</strong>' +
    ['Steps', 'Depth', 'Erased · b']
      .map((metric, i) => {
        const max = Math.max(a[i], b[i], 1)
        return (
          '<span>' +
          metric +
          '</span>' +
          [a[i], b[i]]
            .map((n, j) =>
              n == null
                ? '<b style="--width:0%">untracked</b>'
                : `<b style="--width:${!isFinite(n) ? 100 : (100 * n) / max}%;--tone:var(--${j ? 'green' : 'blue'})">${isFinite(n) ? n : '∞'}</b>`,
            )
            .join('')
        )
      })
      .join('') +
    '</div>'
  )
}
function verify(s, n, impl) {
  const key = hash(n.graph)
  const cases = s.events
    .filter((e) => s.g.nodes[e.nodeId - 1]?.kind === 'Box' && hash(s.g.nodes[e.nodeId - 1].graph) === key)
    .map((e) => e.inputs)
  for (const xs of overrideTable.get(key)?.testInputs || [])
    if (!cases.some((ys) => xs.every((t, i) => treeEq(t, ys[i])))) cases.push(xs)
  if (
    !overrideTable.has(key) &&
    cases.length &&
    cases[0].length <= 6 &&
    cases.every((xs) => xs.every((x) => treeEq(x, bit(0)) || treeEq(x, bit(1))))
  ) {
    const bits = cases[0].length
    for (let i = 0; i < 2 ** bits; i++) {
      const xs = Array.from({ length: bits }, (_, j) => bit((i >> j) & 1))
      if (
        !cases.some((ys) => xs.every((x, j) => treeEq(x, ys[j]))) &&
        evaluate(n.graph, xs, { recordSnapshots: false, maxSteps: 150000 }).ok
      )
        cases.push(xs)
    }
  }
  const report = verifyOverride(n.graph, impl.fn, cases)
  if (!report.verified) return report
  const measure = (g) => {
    const result = evaluate(g, cases[0], { recordSnapshots: false })
    return [result.stepCount, circuitDepth(g), result.totalHeatBits]
  }
  const spec = measure(n.graph)
  report.liveSteps = s.result.stepCount
  report.bars = comparison(spec, impl.alternate ? measure(impl.alternate) : [1, 1, null])
  return report
}
function workbench(s, id, shelf, api) {
  const n = s.g.nodes[id - 1]
  if (n?.kind !== 'Box' || !s.check.ok) return ''
  const key = hash(n.graph),
    builtIn = overrideTable.get(key)
  const signature = arity(n.graph).join('/')
  const alternatives = Array.from(shelf).filter(
    ([k, b]) => k !== key && arity(b.graph).join('/') === signature,
  )
  const selected = choices.get(key) || ''
  const alternate = shelf.get(selected)
  const impl = !alternate
    ? builtIn
    : {
        name: alternate.name,
        label: alternate.name,
        alternate: alternate.graph,
        fn: (inputs) => {
          const r = evaluate(alternate.graph, inputs, { recordSnapshots: false, maxSteps: 150000 })
          if (!r.ok) throw Error(r.error)
          return r.outputs
        },
      }
  const enabled = s.enabled.get(id)
  const report = enabled?.report || reports.get(key)
  api.chooseOverride = (k) => {
    choices.set(key, k)
    reports.delete(key)
    api.select(id)
  }
  api.verify = () => {
    try {
      reports.set(key, verify(s, n, impl))
      api.select(id)
    } catch (e) {
      api.notice(e.message)
    }
  }
  api.toggle = (on) => {
    if (on === !!enabled) return
    api.enable(key, on && report?.verified ? { ...impl, report } : null, id)
  }
  return `<section><h2>.opt.disp <small>${key.slice(0, 8)}</small></h2>
    <div class="row"><button data-mode="spec" class="${enabled ? '' : 'on'}">Spec</button><button data-mode="override" ${enabled ? 'class="on"' : report?.verified ? '' : 'disabled'}>Override</button></div>
    ${
      enabled
        ? '<p class="ok">Tested override active · ' +
          esc(enabled.label || s.events.find((e) => e.nodeId === id)?.desc) +
          '</p>' +
          (report?.bars || '')
        : `
    <select id="alternate" aria-label="Attach alternate Box"><option value="">${esc(builtIn?.label || 'Attach Box from shelf…')}</option>${alternatives.map(([k, b]) => `<option value="${k}" ${k === selected ? 'selected' : ''}>${esc(b.name || 'Box')} · ${k.slice(0, 6)}</option>`).join('')}</select>
    <button id="verify" ${impl && (builtIn || s.events.some((e) => e.nodeId === id)) ? '' : 'disabled'}>Test override</button>
    ${report ? `<p class="${report.verified ? 'ok' : 'warn'}">${report.verified ? 'Matched' : 'Mismatch'} · ${report.passed} / ${report.total} cases</p>${report.verified ? '<p>Sample check only. Other inputs may differ.</p>' : '<p>Try inputs ' + esc(report.mismatches[0].inputs.map((x) => value(x)).join(', ')) + '</p>'}${report.bars || ''}` : ''}`
    }
    </section>`
}

function treeComparison({ inputs, result, shapes, events, time }) {
  if (
    !result.ok ||
    !inputs.length ||
    inputs.length > 4 ||
    result.outputs.length > 4 ||
    !shapes.inShapes.every((shape) => shape === 'Tree') ||
    !result.outputs.length
  )
    return ''
  const trees = inputs.map((t) => treeSize(t) <= 15 && treeDiagram(t))
  if (!trees.every(Boolean)) return ''
  const outputs = result.outputs.map((t, i) => {
    const shape = shapes.outShapes[i]
    if (shape === 'Tree' && treeSize(t) <= 15) return treeDiagram(t)
    return `<b>${esc(shape)} · ${esc(value(t, shape))}</b>`
  })
  return `<section id="treeComparison">
    <h2>Input → Output <small>${time < events.length ? 'Preview' : 'Complete'}</small></h2>
    <div><div>${trees.join('')}</div><span>→</span><div>${outputs.join('')}</div></div>
  </section>`
}

function packet(t, shape) {
  if (!t) return ''
  const diagram = shape === 'Tree' ? treeDiagram(t) : ''
  return `<details class="raw"><summary><span title="${esc(shape || 'Tree')}">${esc(compactShape(shape))}</span><b>${esc(value(t, shape))}</b>${diagram}</summary><code>${esc(formatTree(t, 5))}</code><code>${treeToBits(t)}</code></details>`
}
const endpoint = (g, id, p, src) =>
  id
    ? (g.nodes[id - 1]?.name || g.nodes[id - 1]?.kind || '?') + '.' + p
    : ((src ? g.inLabels : g.outLabels)?.[p] ?? (src ? 'in' : 'out') + p)
export function inspect(s, shelf, api) {
  const { g, event, selected, edge, values, shapes, check } = s
  const active = !s.live && event
  const id = [...selected][0] ?? (active ? active.nodeId : g.nodes.length === 1 ? 1 : 0)
  const n = g.nodes[id - 1],
    e = g.edges[edge]
  const info = $('inspect')
  const focus = info.querySelector(':focus')?.id
  const open = [...info.querySelectorAll('details[open]')].map((d) => d.dataset.index)
  const step = s.events.slice(0, s.time).findLast((e) => e.nodeId === id)
  const jump = selected.size === 1 && event?.nodeId !== id && firingStep(s.events, id)
  const heading = e
    ? 'Wire ' + (edge + 1)
    : selected.size > 1
      ? selected.size + ' nodes'
      : n
        ? n.name || n.kind
        : 'Region'
  const details = e
    ? esc(endpoint(g, e.sn, e.sp, true) + ' → ' + endpoint(g, e.dn, e.dp, false)) +
      packet(values[edge], shapes.edgeShapes[edge])
    : n
      ? `<div class="row"><span>${esc(n.kind)} · #${id}</span><b>${nodeArity(n).join(' → ')}</b></div>
      ${n.kind === 'Box' && selected.size === 1 ? `<label class="row">Rename<input id="rename" aria-label="Rename Box" value="${esc(n.name || '')}" /></label>` : ''}
      ${jump ? `<button id="jumpStep" title="Alt + click a node">Jump to firing step (#${jump})</button>` : ''}
      ${step ? `<p>${esc(step.desc)} · ${step.totalHeatBits}b so far</p>` : ''}
      <div class="row">${children(n)
        .map((k) => `<button data-open="${k}">Enter ${k === 'graph' ? 'Box' : k} ↗</button>`)
        .join('')}${n.kind === 'Box' ? '<button id="boxProgram">Use graph ↗</button>' : ''}</div>`
      : `<p>${g.nodes.length} node${g.nodes.length === 1 ? '' : 's'} · ${g.edges.length} wires</p>`
  const live = values
    .map((t, i) => {
      if (!t || !g.edges[i]) return ''
      const e = g.edges[i]
      const name = endpoint(g, e.sn, e.sp, true) + ' → ' + endpoint(g, e.dn, e.dp, false)
      return `<div class="liveRow"><button data-wireid="${i}" title="${esc(name)}">${esc(name)}</button>${packet(t, shapes.edgeShapes[i])}</div>`
    })
    .join('')
  const log = event?.heatLog || []
  function batch(start) {
    const next = start + 32
    return (
      log
        .slice(start, next)
        .map(
          (h, i) =>
            `<button data-heat="${h.idx}" title="${esc(formatTree(h.tree, 4))}"><span>${i + start + 1} · ${esc([...h.path, h.nodeId].join('/'))}</span><b>${h.bits} b</b></button>`,
        )
        .join('') +
      (next < log.length
        ? `<button data-more="${next}">Show more · ${log.length - next} remaining</button>`
        : '')
    )
  }
  info.innerHTML = `
    ${!s.result.ok ? `<section class="warn"><h2>Needs attention</h2>${esc(s.result.error)}${check.ok ? '' : '<p>Click a red port to repair it, or join two pins. A connected pin replaces its old wire.</p>'}</section>` : ''}
    <section><h2>${selected.size || e ? 'Selection' : active ? 'Active node' : 'Overview'}<small>${g.nodes.length} node${g.nodes.length === 1 ? '' : 's'} · ${g.edges.length} wires</small></h2>
      <h3 style="--ink:var(--${colors[n?.kind] || 'blue'})">${icon(n?.kind || 'Signal', 19)}${esc(heading)}</h3>${details}</section>
    ${treeComparison(s)}
    ${step?.loopBack ? '<section><h2>Feedback · turn ' + step.loopIter + '</h2>' + step.outputs.map((t, i) => packet(t, i ? 'Tree' : 'Tag')).join('') + '</section>' : ''}
    ${e ? '' : workbench(s, id, shelf, api)}
    <section><h2>${s.live ? 'Last wire values' : 'Live wires'} <small>${values.filter(Boolean).length} / ${values.length}</small></h2>${live || '<p>No packets on this boundary.</p>'}</section>
    <section id="entropy"><h2 title="Length of discarded trees in preorder bits">Discarded trees <small class="${log.length ? 'warn' : 'ok'}">${event?.totalHeatBits || 0} bits</small></h2>
      ${s.untracked ? '<p>Count excludes native overrides. Their internal erasures are untracked.</p>' : ''}
      <div class="row"><span>Ancillas</span><b>${event?.ancillas || 0} live · ${s.result.peakAncillas || 0} peak</b></div>
      ${s.restored ? `<p class="ok">↶ Restored ${s.restored} bit${s.restored === 1 ? '' : 's'} from residue</p>` : ''}
      ${log.length ? `<p>${log.length} Forget events · click to rewind</p><div id="residues">${batch(0)}</div>` : '<p>No Forget events in this trace.</p>'}</section>
    <section><h2>Execution</h2><div class="row"><span>Engine steps</span><b id="engineSteps">${s.result.stepCount ?? '—'}</b></div><div class="row"><span>Region depth</span><b>${s.result.maxDepth ?? '—'}</b></div></section>`
  info.querySelectorAll('details').forEach((d, i) => {
    d.dataset.index = i
    d.open = open.includes(String(i))
  })
  if (focus) $(focus)?.focus({ preventScroll: true })
  const rename = $('rename')
  if (rename) {
    rename.onfocus = api.pause
    rename.onkeydown = (e) => {
      if (e.key === 'Enter') rename.blur()
      if (e.key === 'Escape') {
        e.stopPropagation()
        rename.value = n.name || ''
        rename.blur()
      }
    }
    rename.onchange = () => {
      if (rename.value.trim()) api.rename(id, rename.value.trim())
      else rename.value = n.name || ''
    }
  }
  info.onchange = (e) => {
    if (e.target.id === 'alternate') api.chooseOverride(e.target.value)
  }
  info.onclick = (e) => {
    const b = e.target.closest('button')
    if (!b) return
    const d = b.dataset
    if (b.id === 'boxProgram') api.program(id)
    if (b.id === 'jumpStep') api.jumpToStep(jump)
    if (d.open) api.enter(id, d.open)
    if (d.wireid != null) api.wire(+d.wireid)
    if (d.more) b.outerHTML = batch(+d.more)
    if (d.heat != null)
      api.seek(
        s.events.findIndex((ev) => ev.idx >= +d.heat),
        true,
      )
    if (b.id === 'verify') api.verify()
    if (d.mode) api.toggle(d.mode === 'override')
  }
}

function tuple(t, shapes) {
  if (!t) return '—'
  if (!shapes?.length) return value(t)
  const xs = []
  for (const shape of shapes.slice(0, -1)) {
    if (!t.l) return value(t, 'Tree')
    xs.push(value(t.l, shape))
    t = t.r
  }
  xs.push(value(t, shapes.at(-1)))
  return xs.length === 1 ? xs[0] : '(' + xs.join(', ') + ')'
}

export function reflect(
  s,
  preset,
  { pause, enable, notice, catalog, itemFor, open, pin, choose, args, drag },
) {
  const panel = $('reflection')
  const graphs = new Map()
  function add(tree, where) {
    const g = graphValue(tree)
    if (!g) return
    const key = hash(g)
    if (!graphs.has(key) || where.startsWith('Wire')) graphs.set(key, { g, where })
  }
  s.inputs.forEach((t) => add(t, 'Input'))
  if (preset.id === 'higher_order_map') add(s.inputs[0]?.l, 'Closure')
  s.values.forEach((t, i) => {
    if (t) add(t, 'Wire ' + (i + 1))
  })
  const inverse = s.tool === 'meta_dagger'
  const audit = s.tool === 'meta_heat_audit'
  const interpret = s.tool === 'meta_self_interp'
  const chain = s.tool === 'invert_and_run'
  const picker = inverse || audit || interpret || chain
  const input = graphValue(s.inputs[0])
  const items = picker ? catalog() : []
  const match =
    input &&
    (items.find((p) => p.name === input.name && hash(p.graph) === hash(input)) ||
      items.find((p) => hash(p.graph) === hash(input)))
  const target = input?.name || match?.name
  const done = s.time === s.events.length
  if ((inverse || chain) && input) {
    const g = graphValue(chain ? s.events[0]?.outputs[0] : s.result.outputs[0])
    graphs.clear()
    add(s.inputs[0], 'Before' + (target ? ' · ' + target : ''))
    if (g) {
      graphs.set('after', {
        g,
        inverseOf: input,
        where: chain ? (s.time === 1 ? 'On wire' : 'Inverse') : 'After',
      })
    }
  }
  panel.hidden = !picker && !graphs.size && s.lens !== 3
  if (panel.hidden) return
  const list = Array.from(graphs.values())
  if (!list.length) list.push({ g: s.g, where: 'Current region · no Graph packet' })
  const options = graphChoices(items, match?.id)
  const select = picker
    ? `<select id="targetGraph" aria-label="Target graph">${match ? '' : '<option disabled selected>' + esc(target || 'From input') + '</option>'}${options}</select>`
    : ''
  let detail = audit ? 'Static Forget sites' : inverse ? 'Input → inverse' : 'Decoded graph'
  if (inverse && input && countForgets(input)) detail = 'No inverse · contains Forget'
  let toggleJit
  if (interpret || chain) {
    const g = input?.inShapes ? input : match?.graph || input
    const decoded =
      tuple(s.inputs[1], chain ? g?.outShapes : g?.inShapes) +
      ' → ' +
      tuple(s.result.outputs[0], chain ? g?.inShapes : g?.outShapes)
    detail = `<button id="changeArgs" title="Edit each program input">Inputs…</button><b class="decoded">${done ? '' : 'Preview · '}${esc(decoded)}</b>`
  }
  if (interpret) {
    const n = s.g.nodes[0],
      key = hash(n.graph)
    const jit = s.events[0]?.overrideHit === 'self_interp'
    const cost = jit ? `on (${s.enabled.get(1).report.liveSteps} → ${s.result.stepCount})` : 'off'
    detail += `<button class="jit ${jit ? 'ok' : ''}" aria-pressed="${jit}" ${s.result.ok ? '' : 'disabled'}
        title="${jit ? 'Use the specification' : 'Test examples, then use direct graph evaluation'}">JIT Override · ${cost}</button>`
    toggleJit = () => {
      pause()
      if (jit) return enable(key, null, 1)
      const impl = overrideTable.get(key)
      try {
        const cached = !choices.get(key) && reports.get(key)
        const report = cached?.verified ? cached : verify(s, n, impl)
        if (!report.verified)
          return notice('JIT verification failed · ' + report.passed + ' / ' + report.total + ' cases')
        choices.delete(key)
        reports.set(key, report)
        enable(key, { ...impl, report }, 1)
      } catch (error) {
        notice(error.message)
      }
    }
  }
  const programs = list.map(({ g, inverseOf, where }) => itemFor(g, inverseOf, where))
  const focused = panel.contains(document.activeElement) && document.activeElement
  panel.innerHTML =
    `<h2>Reflection ${select}<small>${detail}</small></h2><div class="refViews">` +
    list
      .map(({ where, inverseOf }, i) => {
        const { graph: g, name } = programs[i]
        if (inverseOf) where += ' · ' + name + ((chain ? s.time > 0 : done) ? '' : ' · preview')
        const focus =
          g === s.g ? s.event?.nodeId : s.time && interpret && g.nodes.length === 1 ? 1 : undefined
        const caption =
          where + ' · ' + hash(g).slice(0, 6) + (audit ? ' · ' + countForgets(g) + ' Forget' : '')
        const link = inverse && g.nodes.length === 2 && g.edges.find((e) => e.sn && e.dn)
        const flow = link
          ? [link.sn, link.dn].map((id) => g.nodes[id - 1].name || g.nodes[id - 1].kind).join(' → ')
          : ''
        return `<figure draggable="true" data-figure="${i}" title="Open, edit or drag this program onto an input or the shelf"><figcaption><button data-program="${i}">${esc(caption)} ↗</button><button data-pin-program="${i}" aria-label="Pin ${esc(programs[i].name)} to shelf">+ Pin</button></figcaption>${reflectionGraph(g, audit, focus)}${flow ? '<div class="flow">' + esc(flow) + '</div>' : ''}</figure>`
      })
      .join('') +
    '</div>'
  if (picker) {
    const field = $('targetGraph')
    field.onpointerdown = pause
    field.onchange = () => choose(items.find((p) => p.id === field.value))
    if ($('changeArgs')) $('changeArgs').onclick = args
    if (focused?.id === 'targetGraph') field.focus({ preventScroll: true })
  }
  if (toggleJit) {
    const button = panel.querySelector('.jit')
    button.onclick = toggleJit
    if (focused && focused.matches('.jit')) button.focus({ preventScroll: true })
  }
  panel.ondragstart = (e) => {
    const figure = e.target.closest('figure')
    if (figure) drag(e, programs[+figure.dataset.figure])
  }
  panel.onclick = (e) => {
    const figure = e.target.closest('figure')
    if (!figure) return
    pause()
    const item = programs[+figure.dataset.figure]
    if (e.target.closest('[data-pin-program]')) pin(item)
    else open(item)
  }
}
