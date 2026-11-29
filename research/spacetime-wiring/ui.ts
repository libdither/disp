/// Interactive multi-scale browser simulator & evaluator UI for the Spacetime Wiring Calculus.
/// Bundled into app.js by bundle.mts and loaded by index.html.

import { analyzeReversibility, boxBoundary, boxToTree, treeNodeCount } from './calculus.js'
import type { ChipId } from './chips.js'
import { CHIP_PROFILES } from './chips.js'
import { SpacetimeSimulator } from './engine.js'
import { buildShowcaseLibrary, type ShowcaseProgram } from './library.js'
import { cellFaultProb, DEFAULT_PHYSICS, thickErrorRate } from './physics.js'
import type { GridNode } from './spatial.js'
import {
  DISP_TREE_EXAMPLES,
  formatDecodedTree,
  SpacetimeTreeMachine,
  type TreeStepEvent
} from './tree-bridge.js'

const $ = <T extends HTMLElement>(id: string): T => document.getElementById(id) as T

const SHOWCASES = buildShowcaseLibrary()
let mode: 'circuit' | 'l0' | 'tree' = 'circuit'
let curShowcase: ShowcaseProgram = SHOWCASES[0]
let sim: SpacetimeSimulator = createSim(curShowcase)
let playing = true
let speedMs = 115
let hoverNode: GridNode | null = null

// L0 interactive live waves
interface L0Wave { progress: number; ideal: 0 | 1; lanes: { val: 0 | 1; flipped: boolean }[]; restored: 0 | 1; logErr: boolean; disagreed: boolean }
let l0Waves: L0Wave[] = []
let l0Tick = 0
let l0Total = 0
let l0Err = 0
let l0Caught = 0

// Disp Tree-Calculus live trace state
let curTreeEx = DISP_TREE_EXAMPLES[0]
let treeTrace: TreeStepEvent[] = []
let treeCursor = 0
let treeResultTernary = ''
let treeMetricsSummary = { steps: 0, copies: 0, drops: 0, wireHops: 0, peakNodes: 0, maxDepth: 0, logicFJ: 0, wireFJ: 0, heatFJ: 0 }
let treeErrorMsg = ''

function createSim(sc: ShowcaseProgram): SpacetimeSimulator {
  const s = new SpacetimeSimulator(sc.rootBox, sc.inputGen, sc.candidates, { ...DEFAULT_PHYSICS })
  s.setChip(sc.defaultChip)
  if (sc.id === 'add4') {
    // Seed one visible non-fatal fault detour so self-routing shows right away
    s.toggleFault(Math.min(s.graph.cols - 3, 6), Math.min(s.graph.rows - 2, 4))
  }
  for (let i = 0; i < 6; i++) s.step()
  return s
}

function runDispTreeExample(terms: string[]): void {
  treeErrorMsg = ''
  try {
    const vm = new SpacetimeTreeMachine(sim.phys, true)
    let acc = vm.loadTernary(terms[0].trim())
    for (let i = 1; i < terms.length; i++) {
      const arg = vm.loadTernary(terms[i].trim())
      acc = vm.apply(acc, arg, { remaining: 200_000, limit: 200_000 })
    }
    treeResultTernary = vm.dumpTernary(acc)
    treeTrace = vm.trace
    treeMetricsSummary = { ...vm.metrics }
    treeCursor = Math.min(treeTrace.length, 1)
  } catch (e) {
    treeErrorMsg = e instanceof Error ? e.message : String(e)
    treeTrace = []
    treeCursor = 0
  }
}

// ── DOM Wiring ──

const canvas = $<HTMLCanvasElement>('cv')
const ctx = canvas.getContext('2d')!
const tip = $<HTMLDivElement>('tip')

function populateSelectors(): void {
  const selProg = $<HTMLSelectElement>('sel-prog')
  selProg.innerHTML = SHOWCASES.map(s => `<option value="${s.id}">${s.name}</option>`).join('')
    + `<option value="__disp_tree__">Disp Tree Calculus (Live Evaluator)</option>`

  const selChip = $<HTMLSelectElement>('sel-chip')
  selChip.innerHTML = (Object.keys(CHIP_PROFILES) as ChipId[])
    .map(id => `<option value="${id}">${CHIP_PROFILES[id].name}</option>`)
    .join('')
  selChip.value = sim.chipId

  const selTree = $<HTMLSelectElement>('sel-tree-ex')
  selTree.innerHTML = DISP_TREE_EXAMPLES.map(e => `<option value="${e.id}">${e.name}</option>`).join('')

  selProg.onchange = () => {
    if (selProg.value === '__disp_tree__') {
      mode = 'tree'
      syncModeButtons()
      loadTreeExample(curTreeEx.id)
      syncAllUI()
      return
    }
    const found = SHOWCASES.find(s => s.id === selProg.value)
    if (!found) return
    curShowcase = found
    mode = 'circuit'
    sim = createSim(curShowcase)
    selChip.value = sim.chipId
    syncModeButtons()
    syncKnobsFromSim()
    syncAllUI()
  }

  selChip.onchange = () => {
    sim.setChip(selChip.value as ChipId)
    syncKnobsFromSim()
    syncAllUI()
  }

  selTree.onchange = () => loadTreeExample(selTree.value)

  $<HTMLButtonElement>('btn-tree-run').onclick = () => {
    const raw = $<HTMLInputElement>('inp-tree-terms').value.trim().split(/\s+/).filter(Boolean)
    if (raw.length === 0) return
    runDispTreeExample(raw)
    syncAllUI()
  }
}

function loadTreeExample(id: string): void {
  const ex = DISP_TREE_EXAMPLES.find(e => e.id === id) ?? DISP_TREE_EXAMPLES[0]
  curTreeEx = ex
  $<HTMLInputElement>('inp-tree-terms').value = ex.terms.join(' ')
  runDispTreeExample(ex.terms)
}

function syncModeButtons(): void {
  $<HTMLButtonElement>('btn-mode-circuit').classList.toggle('active', mode === 'circuit')
  $<HTMLButtonElement>('btn-mode-l0').classList.toggle('active', mode === 'l0')
  $<HTMLButtonElement>('btn-mode-tree').classList.toggle('active', mode === 'tree')
  $<HTMLDivElement>('tree-bar').style.display = mode === 'tree' ? 'flex' : 'none'
  $<HTMLDivElement>('circuit-bar').style.display = mode === 'circuit' ? 'flex' : 'none'
  $<HTMLDivElement>('l0-bar').style.display = mode === 'l0' ? 'flex' : 'none'
}

function syncKnobsFromSim(): void {
  $<HTMLInputElement>('rng-vdd').value = String(sim.phys.vdd)
  $<HTMLSpanElement>('val-vdd').textContent = `${sim.phys.vdd.toFixed(2)} V`
  $<HTMLInputElement>('rng-noise').value = String(Math.round(sim.phys.physNoise * 100))
  $<HTMLSpanElement>('val-noise').textContent = `${Math.round(sim.phys.physNoise * 100)}%`
  $<HTMLInputElement>('rng-ramp').value = String(sim.phys.rampNs)
  $<HTMLSpanElement>('val-ramp').textContent = `${sim.phys.rampNs.toFixed(1)} ns`
  $<HTMLButtonElement>('btn-adia').classList.toggle('on', sim.phys.adiabatic)
  $<HTMLButtonElement>('btn-mismatch').classList.toggle('on', sim.autoMismatchFaults)
  $<HTMLButtonElement>('btn-autoopt').classList.toggle('on', sim.optimizer.enabled)
  document.querySelectorAll<HTMLButtonElement>('[data-thick]').forEach(b => {
    b.classList.toggle('on', Number(b.dataset.thick) === sim.phys.thickness)
  })
}

function bindControls(): void {
  $<HTMLButtonElement>('btn-mode-circuit').onclick = () => { mode = 'circuit'; syncModeButtons(); syncAllUI() }
  $<HTMLButtonElement>('btn-mode-l0').onclick = () => { mode = 'l0'; syncModeButtons(); syncAllUI() }
  $<HTMLButtonElement>('btn-mode-tree').onclick = () => {
    mode = 'tree'
    syncModeButtons()
    if (treeTrace.length === 0) loadTreeExample(curTreeEx.id)
    syncAllUI()
  }

  $<HTMLButtonElement>('btn-play').onclick = () => {
    playing = !playing
    $<HTMLButtonElement>('btn-play').textContent = playing ? '⏸ Pause' : '▶ Play'
  }
  $<HTMLButtonElement>('btn-step').onclick = () => {
    playing = false
    $<HTMLButtonElement>('btn-play').textContent = '▶ Play'
    tickAll()
    render()
  }
  $<HTMLButtonElement>('btn-flip').onclick = () => {
    const res = sim.toggleDirection()
    const b = $<HTMLButtonElement>('btn-flip')
    b.classList.toggle('on', sim.direction === -1)
    b.textContent = sim.direction === -1 ? '⇄ Forward' : '⇄ Flip (†)'
    const msg = $<HTMLDivElement>('story')
    if (sim.direction === -1) {
      msg.textContent = res.physicalInverse
        ? 'Physical time-reversal (†): signals travel backward through M† — verifying inverse-and-compare!'
        : `Irreversible (${res.reason}): stepping back via recorded history snapshots instead of physical †.`
    } else {
      msg.textContent = 'Forward spacetime execution resumed.'
    }
    syncAllUI()
  }
  $<HTMLButtonElement>('btn-reset').onclick = () => {
    if (mode === 'tree') { treeCursor = 0; syncAllUI(); return }
    sim = createSim(curShowcase)
    l0Waves = []; l0Total = 0; l0Err = 0; l0Caught = 0
    $<HTMLButtonElement>('btn-flip').classList.remove('on')
    $<HTMLButtonElement>('btn-flip').textContent = '⇄ Flip (†)'
    $<HTMLSelectElement>('sel-chip').value = sim.chipId
    syncKnobsFromSim()
    syncAllUI()
  }

  $<HTMLButtonElement>('btn-expand').onclick = () => {
    sim.setExpandSeals(!sim.currentExpand())
    syncAllUI()
  }
  $<HTMLButtonElement>('btn-fault-add').onclick = () => {
    for (let t = 0; t < 40; t++) {
      const c = 2 + Math.floor(Math.random() * Math.max(1, sim.graph.cols - 4))
      const r = (sim.graph.hasConfigRail ? 1 : 0) + Math.floor(Math.random() * Math.max(1, sim.graph.rows - 2))
      if (sim.toggleFault(c, r)) break
    }
    syncAllUI()
  }
  $<HTMLButtonElement>('btn-fault-heal').onclick = () => {
    sim.autoMismatchFaults = false
    sim.faults.clear()
    sim.reroute()
    syncKnobsFromSim()
    syncAllUI()
  }
  $<HTMLButtonElement>('btn-freeze').onclick = () => {
    const n = sim.freezeStatic()
    $<HTMLDivElement>('story').textContent = n > 0
      ? `Staging law applied: froze ${n} run socket(s) from cls → sta (0 runtime reconfiguration overhead).`
      : 'No static-quoted run sockets to specialize at current zoom level.'
    syncAllUI()
  }

  $<HTMLInputElement>('rng-vdd').oninput = (e) => {
    const v = Number((e.target as HTMLInputElement).value)
    sim.setPhysics({ vdd: v })
    $<HTMLSpanElement>('val-vdd').textContent = `${v.toFixed(2)} V`
    syncAllUI()
  }
  $<HTMLInputElement>('rng-noise').oninput = (e) => {
    const p = Number((e.target as HTMLInputElement).value) / 100
    sim.setPhysics({ physNoise: p })
    $<HTMLSpanElement>('val-noise').textContent = `${Math.round(p * 100)}%`
    l0Total = 0; l0Err = 0; l0Caught = 0
    syncAllUI()
  }
  $<HTMLInputElement>('rng-ramp').oninput = (e) => {
    const r = Number((e.target as HTMLInputElement).value)
    sim.setPhysics({ rampNs: r })
    $<HTMLSpanElement>('val-ramp').textContent = `${r.toFixed(1)} ns`
    syncAllUI()
  }
  $<HTMLInputElement>('rng-speed').oninput = (e) => {
    speedMs = Number((e.target as HTMLInputElement).value)
  }
  $<HTMLButtonElement>('btn-adia').onclick = () => {
    sim.setPhysics({ adiabatic: !sim.phys.adiabatic })
    syncKnobsFromSim(); syncAllUI()
  }
  $<HTMLButtonElement>('btn-mismatch').onclick = () => {
    sim.autoMismatchFaults = !sim.autoMismatchFaults
    sim.rebuildGraph()
    syncKnobsFromSim(); syncAllUI()
  }
  $<HTMLButtonElement>('btn-autoopt').onclick = () => {
    sim.optimizer.enabled = !sim.optimizer.enabled
    syncKnobsFromSim(); syncAllUI()
  }
  $<HTMLSelectElement>('sel-workload').onchange = (e) => {
    sim.workloadHint = (e.target as HTMLSelectElement).value as SpacetimeSimulator['workloadHint']
  }

  document.querySelectorAll<HTMLButtonElement>('[data-thick]').forEach(b => {
    b.onclick = () => {
      sim.setPhysics({ thickness: Number(b.dataset.thick) })
      l0Total = 0; l0Err = 0; l0Caught = 0
      syncKnobsFromSim(); syncAllUI()
    }
  })

  // Keyboard shortcuts
  window.addEventListener('keydown', (e) => {
    if (e.target instanceof HTMLInputElement || e.target instanceof HTMLSelectElement) return
    if (e.code === 'Space') { e.preventDefault(); $<HTMLButtonElement>('btn-play').click() }
    else if (e.key === 'ArrowRight') { $<HTMLButtonElement>('btn-step').click() }
    else if (e.key === 'f' || e.key === 'F') { $<HTMLButtonElement>('btn-flip').click() }
  })
}

// ── Canvas Interaction (click seals to zoom in, click empty grid cells to toggle faults!) ──

function gridGeometry(w: number, h: number) {
  const padX = 28, padY = 26
  const cw = (w - padX * 2) / sim.graph.cols
  const ch = (h - padY * 2) / sim.graph.rows
  return { padX, padY, cw, ch }
}

function findNodeAt(x: number, y: number): GridNode | null {
  const rect = canvas.getBoundingClientRect()
  const { padX, padY, cw, ch } = gridGeometry(rect.width, rect.height)
  for (const n of sim.graph.nodes) {
    const nx = padX + (n.col + 0.5) * cw
    const ny = padY + (n.row + 0.5) * ch
    if (Math.abs(x - nx) <= Math.max(18, cw * 0.48) && Math.abs(y - ny) <= Math.max(14, ch * 0.45)) return n
  }
  return null
}

canvas.addEventListener('click', (e) => {
  if (mode !== 'circuit') return
  const rect = canvas.getBoundingClientRect()
  const x = e.clientX - rect.left, y = e.clientY - rect.top
  const hit = findNodeAt(x, y)
  if (hit && hit.kind === 'seal' && hit.box?.tag === 'seal') {
    sim.zoomIntoSeal(hit.box)
    $<HTMLDivElement>('story').textContent = `Zoomed inside seal(${hit.box.label}) — click breadcrumbs to zoom back out.`
    syncAllUI()
    return
  }
  if (hit) return
  const { padX, padY, cw, ch } = gridGeometry(rect.width, rect.height)
  const c = Math.floor((x - padX) / cw)
  const r = Math.floor((y - padY) / ch)
  if (c >= 0 && c < sim.graph.cols && r >= 0 && r < sim.graph.rows) {
    if (sim.toggleFault(c, r)) {
      $<HTMLDivElement>('story').textContent = sim.brokenWires > 0
        ? `Fault at (${c},${r}) severed ${sim.brokenWires} wire(s)! Click again to heal.`
        : `Fault toggled at (${c},${r}) — local BFS rerouted wires (${sim.totalHops} hops, base ${sim.graph.baseHops}).`
      syncAllUI()
    }
  }
})

canvas.addEventListener('mousemove', (e) => {
  if (mode !== 'circuit') { tip.style.display = 'none'; return }
  const rect = canvas.getBoundingClientRect()
  const hit = findNodeAt(e.clientX - rect.left, e.clientY - rect.top)
  hoverNode = hit
  if (!hit) { tip.style.display = 'none'; return }
  const bInfo = hit.box ? boxBoundary(hit.box) : null
  const sig = bInfo ? `${bInfo.ins.map(w => `${w.name}:${w.kind}`).join(' ⊗ ') || 'I'} → ${bInfo.outs.map(w => `${w.name}:${w.kind}`).join(' ⊗ ') || 'I'}` : ''
  const extra = hit.kind === 'seal' ? '\n[click to zoom inside seal]' : ''
  const revTxt = hit.reversible ? 'reversible († ok)' : 'irreversible (drop / heat)'
  tip.textContent = `${hit.label}  (${hit.sublabel ?? hit.kind})\n${sig}\n${revTxt}${hit.lastVal ? `\nval: ${hit.lastVal}` : ''}${extra}`
  tip.style.display = 'block'
  tip.style.left = `${Math.min(window.innerWidth - 260, e.clientX + 14)}px`
  tip.style.top = `${Math.min(window.innerHeight - 100, e.clientY + 14)}px`
})
canvas.addEventListener('mouseleave', () => { hoverNode = null; tip.style.display = 'none' })

// ── UI State Sync ──

function syncAllUI(): void {
  // Breadcrumbs
  const crumbs = $<HTMLDivElement>('breadcrumbs')
  crumbs.innerHTML = sim.zoomStack.map((z, i) =>
    `<button class="crumb ${i === sim.zoomStack.length - 1 ? 'cur' : ''}" data-zi="${i}">${z.label}</button>`
  ).join('<span class="sep">▸</span>')
  crumbs.querySelectorAll<HTMLButtonElement>('[data-zi]').forEach(b => {
    b.onclick = () => { sim.zoomToDepth(Number(b.dataset.zi)); syncAllUI() }
  })

  $<HTMLButtonElement>('btn-expand').textContent = sim.currentExpand() ? 'Collapse Seals' : 'Expand Seals'

  // Candidate blueprint buttons
  const candWrap = $<HTMLDivElement>('cand-btns')
  if (sim.candidates.length > 0) {
    candWrap.innerHTML = sim.candidates.map((c, i) =>
      `<button class="cand ${i === sim.activeCandidateIdx ? 'on' : ''}" data-ci="${i}" title="${c.description}">${c.name}</button>`
    ).join('')
    candWrap.querySelectorAll<HTMLButtonElement>('[data-ci]').forEach(b => {
      b.onclick = () => { sim.requestReconfig(Number(b.dataset.ci)); syncAllUI() }
    })
  } else {
    candWrap.innerHTML = `<span class="dim">fixed single-blueprint program</span>`
  }

  // Metrics ledger
  if (mode === 'tree') {
    const m = treeMetricsSummary
    $<HTMLSpanElement>('m-tick').textContent = `${treeCursor}/${treeTrace.length}`
    $<HTMLSpanElement>('m-lat').textContent = `depth ${m.maxDepth}`
    $<HTMLSpanElement>('m-area').textContent = `${m.peakNodes} nodes`
    $<HTMLSpanElement>('m-hops').textContent = `${m.wireHops}`
    $<HTMLSpanElement>('m-lw').textContent = `${(m.logicFJ + m.wireFJ).toFixed(1)} fJ`
    $<HTMLSpanElement>('m-heat').textContent = `${m.heatFJ.toFixed(1)} fJ`
    $<HTMLSpanElement>('m-reconf').textContent = `${m.copies} dup / ${m.drops} drop`
    $<HTMLSpanElement>('m-err').textContent = treeErrorMsg ? 'ERR' : '0 (exact)'
    $<HTMLDivElement>('io-readout').textContent = treeErrorMsg
      ? `Error: ${treeErrorMsg}`
      : `NF: ${formatDecodedTree(treeResultTernary, curTreeEx.decodeAs)}`
  } else {
    const c = sim.cumCost
    const lr = sim.lastRunCost
    $<HTMLSpanElement>('m-tick').textContent = String(sim.tick)
    $<HTMLSpanElement>('m-lat').textContent = `${lr.latencyNs.toFixed(2)} ns`
    $<HTMLSpanElement>('m-area').textContent = `${lr.areaCells} cells`
    $<HTMLSpanElement>('m-hops').textContent = `${sim.totalHops} (base ${sim.graph.baseHops})`
    $<HTMLSpanElement>('m-lw').textContent = `${(c.logicFJ + c.wireFJ).toFixed(1)} fJ`
    $<HTMLSpanElement>('m-heat').textContent = `${c.heatFJ.toFixed(1)} fJ`
    $<HTMLSpanElement>('m-reconf').textContent = `${c.reconfigFJ.toFixed(1)} fJ`
    const errN = mode === 'l0' ? l0Err : sim.logicalErrors
    const totN = mode === 'l0' ? l0Total : sim.totalRuns
    $<HTMLSpanElement>('m-err').textContent = `${errN}/${totN} (caught ${mode === 'l0' ? l0Caught : sim.errorsCaught})`
    $<HTMLDivElement>('io-readout').textContent = curShowcase.formatIO(sim.lastInputs, sim.lastOutputs)
  }

  // Seal Calibration & Refutation Verdict
  const sealEl = $<HTMLDivElement>('seal-verdict')
  const sealMaxHops = Math.round(sim.graph.baseHops * 1.25 + 6)
  const errRate = sim.totalRuns > 2 ? sim.logicalErrors / sim.totalRuns : 0
  if (sim.brokenWires > 0) {
    sealEl.className = 'box bad'
    sealEl.innerHTML = `<b>✗ Seal Refuted (L1)</b>: ${sim.brokenWires} severed wire(s) — unroutable around faults.`
  } else if (sim.totalHops > sealMaxHops) {
    sealEl.className = 'box bad'
    sealEl.innerHTML = `<b>⚠ Cost Outside Seal</b>: fault detours pushed hops to <code>${sim.totalHops}</code> (&gt; ${sealMaxHops}). Coarse model needs re-calibration.`
  } else if (sim.lastFlipMismatch) {
    sealEl.className = 'box bad'
    sealEl.innerHTML = `<b>⚡ Flip-and-Compare Caught Error</b>: M†(out) ≠ input!`
  } else if (errRate > 0.08) {
    sealEl.className = 'box bad'
    sealEl.innerHTML = `<b>⚠ Error Bound ε Exceeded</b>: logical err ${(errRate * 100).toFixed(1)}% &gt; 8%. Increase thickness N or lower noise.`
  } else {
    const badSeal = sim.lastSealChecks.find(sc => !sc.behaviorOk || !sc.calibration.ok)
    if (badSeal) {
      sealEl.className = 'box bad'
      sealEl.innerHTML = `<b>⚠ Seal '${badSeal.label}' Violation</b>: ${!badSeal.behaviorOk ? 'behavior mismatch' : badSeal.calibration.reasons[0]}`
    } else {
      const treeSz = treeNodeCount(boxToTree(sim.currentBox()))
      sealEl.className = 'box ok'
      sealEl.innerHTML = `<b>✓ Seal Verified</b>: fine ↔ summary agrees · hops ${sim.totalHops} ≤ ${sealMaxHops} · ⌈code⌉ = ${treeSz} △-nodes.`
    }
  }

  // Chip Restriction Check
  const chipRes = sim.chipStatus()
  const chipEl = $<HTMLDivElement>('chip-verdict')
  if (chipRes.ok) {
    chipEl.className = 'box ok'
    chipEl.innerHTML = `<b>✓ ${chipRes.chip.short} Type Check Passed</b><div class="sub">${chipRes.chip.summary}</div>`
  } else {
    chipEl.className = 'box bad'
    chipEl.innerHTML = `<b>✗ ${chipRes.chip.short}: ${chipRes.violations.length} Restriction Violation(s)</b>`
      + chipRes.violations.slice(0, 3).map(v => `<div class="viol">• <code>${v.rule}</code>: ${v.detail}</div>`).join('')
  }

  // Reversibility status
  const rev = analyzeReversibility(sim.currentBox())
  const revEl = $<HTMLDivElement>('rev-status')
  revEl.innerHTML = rev.reversible
    ? `<span class="ok-txt">✓ Drop-free bijection — exact physical † inverse supported</span>`
    : `<span class="dim">${rev.irreversibleNodes.length} irreversible point(s) (first: ${rev.irreversibleNodes[0].label})</span>`

  // Autonomous Optimizer Log
  const logEl = $<HTMLDivElement>('opt-log')
  if (sim.optimizer.decisions.length === 0) {
    const pFault = (cellFaultProb(sim.phys.vdd) * 100).toFixed(1)
    const pLog = (thickErrorRate(sim.phys.physNoise, sim.phys.thickness) * 100).toFixed(2)
    logEl.innerHTML = `<div class="dim">Watching config rail (horizon=${sim.optimizer.horizon}). Change workload hint or noise to watch auto-reconfiguration.<br>Mismatch fault prob @ ${sim.phys.vdd.toFixed(2)}V: <code>${pFault}%</code> · L0 ε(N=${sim.phys.thickness}): <code>${pLog}%</code></div>`
  } else {
    logEl.innerHTML = sim.optimizer.decisions.slice(0, 5).map(d =>
      `<div class="dec"><span class="tag ${d.action}">${d.action}</span> <b>t=${d.tick}</b> ${d.fromName} → ${d.toName}<div class="sub">${d.reason}</div></div>`
    ).join('')
  }
}

// ── Simulation Step ──

function tickL0(): void {
  l0Tick++
  if (l0Tick % 12 === 1) {
    const n = sim.phys.thickness
    const p = sim.phys.physNoise
    const ideal = ((l0Tick >> 3) & 1) as 0 | 1
    let ones = 0, flips = 0
    const lanes: L0Wave['lanes'] = []
    for (let k = 0; k < n; k++) {
      const flipped = Math.random() < p
      if (flipped) flips++
      const val = (flipped ? 1 - ideal : ideal) as 0 | 1
      ones += val
      lanes.push({ val, flipped })
    }
    const restored = (ones > n / 2 ? 1 : 0) as 0 | 1
    const logErr = restored !== ideal
    const disagreed = flips > 0 && flips < n
    l0Total++
    if (logErr) l0Err++
    if (disagreed && !logErr) l0Caught++
    l0Waves.push({ progress: 0, ideal, lanes, restored, logErr, disagreed })
    if (l0Waves.length > 5) l0Waves.shift()
  }
  for (const w of l0Waves) w.progress = Math.min(1, w.progress + 0.065)
  l0Waves = l0Waves.filter(w => w.progress < 1)
}

function tickAll(): void {
  if (mode === 'circuit') sim.step()
  else if (mode === 'l0') tickL0()
  else if (mode === 'tree' && treeCursor < treeTrace.length) treeCursor++
  syncAllUI()
}

// ── Rendering (HiDPI Canvas) ──

const C = {
  bg: '#0b0e14',
  elev: '#121a26',
  card: '#162030',
  border: '#243248',
  fg: '#d7e1ef',
  muted: '#8899b4',
  faint: '#4d5d76',
  lin: '#56c8ff',
  cls: '#3fdc8f',
  sta: '#7c8ca6',
  hot: '#ffd866',
  loop: '#b39cff',
  drop: '#ff6b6b',
  heat: '#ff9e64'
}

function resize(): { w: number; h: number } {
  const dpr = Math.min(window.devicePixelRatio || 1, 2)
  const r = canvas.getBoundingClientRect()
  const w = Math.max(320, Math.round(r.width))
  const h = Math.max(240, Math.round(r.height))
  if (canvas.width !== w * dpr || canvas.height !== h * dpr) {
    canvas.width = w * dpr; canvas.height = h * dpr
  }
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0)
  return { w, h }
}

function drawGround(x: number, y: number, color: string): void {
  ctx.strokeStyle = color; ctx.lineWidth = 1.8
  ctx.beginPath()
  ctx.moveTo(x, y); ctx.lineTo(x, y + 9)
  ctx.moveTo(x - 9, y + 9); ctx.lineTo(x + 9, y + 9)
  ctx.moveTo(x - 6, y + 13); ctx.lineTo(x + 6, y + 13)
  ctx.moveTo(x - 3, y + 17); ctx.lineTo(x + 3, y + 17)
  ctx.stroke()
}

function renderCircuit(w: number, h: number): void {
  const g = sim.graph
  const { padX, padY, cw, ch } = gridGeometry(w, h)

  // Background cell grid
  for (let c = 0; c < g.cols; c++) {
    for (let r = 0; r < g.rows; r++) {
      const x = padX + c * cw + 2, y = padY + r * ch + 2
      const bw = cw - 4, bh = ch - 4
      const k = `${c},${r}`
      if (sim.faults.has(k)) {
        ctx.beginPath(); ctx.roundRect(x, y, bw, bh, 4)
        ctx.fillStyle = '#36141d'; ctx.fill()
        ctx.strokeStyle = C.drop; ctx.lineWidth = 1.6; ctx.stroke()
        ctx.fillStyle = C.drop; ctx.font = 'bold 13px ui-monospace, monospace'
        ctx.textAlign = 'center'; ctx.textBaseline = 'middle'
        ctx.fillText('×', x + bw / 2, y + bh / 2)
      } else {
        ctx.beginPath(); ctx.roundRect(x, y, bw, bh, 3)
        ctx.strokeStyle = C.border; ctx.globalAlpha = 0.32; ctx.lineWidth = 0.8; ctx.stroke()
        ctx.globalAlpha = 1
      }
    }
  }

  // Top cls config rail if present
  if (g.hasConfigRail || sim.candidates.length > 1) {
    const ry = padY + ch * 0.5
    ctx.strokeStyle = C.cls; ctx.lineWidth = 1.4
    ctx.beginPath()
    ctx.moveTo(padX + cw * 0.5, ry - 2.2); ctx.lineTo(w - padX - cw * 0.5, ry - 2.2)
    ctx.moveTo(padX + cw * 0.5, ry + 2.2); ctx.lineTo(w - padX - cw * 0.5, ry + 2.2)
    ctx.stroke()

    const cx = sim.reconfigWaveCol >= 0 ? padX + (sim.reconfigWaveCol + 0.5) * cw : w * 0.5
    const lbl = sim.reconfigWaveCol >= 0 && sim.pendingCandidate
      ? `reconfig → ${sim.pendingCandidate.name}`
      : (sim.candidates[sim.activeCandidateIdx]?.name ?? g.configLabel)
    ctx.beginPath(); ctx.roundRect(cx - 76, ry - 11, 152, 22, 5)
    ctx.fillStyle = C.elev; ctx.fill()
    ctx.strokeStyle = sim.reconfigWaveCol >= 0 ? C.hot : C.cls; ctx.lineWidth = 1.6; ctx.stroke()
    ctx.fillStyle = sim.reconfigWaveCol >= 0 ? C.hot : C.cls
    ctx.font = '600 10.5px ui-monospace, monospace'; ctx.textAlign = 'center'; ctx.textBaseline = 'middle'
    ctx.fillText(lbl, cx, ry)
  }

  // Reconfig column sweep glow
  if (sim.reconfigWaveCol >= 0) {
    const sx = padX + sim.reconfigWaveCol * cw
    ctx.fillStyle = C.cls; ctx.globalAlpha = 0.14
    ctx.fillRect(sx - cw * 0.6, padY, cw * 1.2, h - padY * 2)
    ctx.globalAlpha = 1
  }

  // Routed wires
  for (const wire of g.wires) {
    if (wire.path.length < 2) continue
    ctx.beginPath()
    wire.path.forEach(([c, r], idx) => {
      const px = padX + (c + 0.5) * cw, py = padY + (r + 0.5) * ch
      if (idx === 0) ctx.moveTo(px, py); else ctx.lineTo(px, py)
    })
    const col = wire.broken ? C.drop
      : wire.isFeedback ? C.loop
      : wire.isConfig || wire.wire.kind === 'cls' ? C.cls
      : wire.wire.kind === 'sta' ? C.sta
      : C.lin
    ctx.strokeStyle = col
    ctx.lineWidth = wire.broken ? 2.2 : wire.wire.kind === 'cls' ? 2.4 : 2.0
    ctx.setLineDash(wire.broken ? [4, 4] : wire.isFeedback ? [6, 3] : wire.wire.kind === 'sta' ? [3, 3] : [])
    ctx.globalAlpha = wire.broken ? 0.95 : 0.78
    ctx.stroke()
    ctx.setLineDash([])
    ctx.globalAlpha = 1
  }

  // Live signal pulses walking cell by cell
  for (const p of sim.pulses) {
    if (p.delay > 0) continue
    const wire = g.wires[p.wireIdx]
    if (!wire || wire.path.length === 0) continue
    const pt = wire.path[Math.max(0, Math.min(wire.path.length - 1, p.step))]
    const px = padX + (pt[0] + 0.5) * cw, py = padY + (pt[1] + 0.5) * ch
    ctx.beginPath()
    ctx.arc(px, py, p.glitched ? 6 : p.bitVal ? 5.2 : 3.8, 0, Math.PI * 2)
    ctx.fillStyle = p.glitched ? C.drop : p.dir === -1 ? C.loop : (p.bitVal ? C.hot : C.lin)
    ctx.fill()
    if (p.bitVal || p.glitched) { ctx.strokeStyle = '#fff'; ctx.lineWidth = 1.1; ctx.stroke() }
  }

  // Nodes (gates, seals, sockets, codecs, drops, I/O)
  for (const n of g.nodes) {
    const cx = padX + (n.col + 0.5) * cw
    const cy = padY + (n.row + 0.5) * ch
    const bw = n.kind === 'seal' ? Math.max(66, Math.min(92, cw * 1.4)) : Math.max(38, Math.min(86, cw * 1.15))
    const bh = Math.max(24, Math.min(40, ch * 0.86))
    const x = cx - bw / 2, y = cy - bh / 2

    if (n.kind === 'drop') {
      drawGround(cx, cy - 8, C.drop)
      ctx.fillStyle = C.drop; ctx.font = '600 9.5px ui-monospace, monospace'
      ctx.textAlign = 'center'; ctx.textBaseline = 'top'
      ctx.fillText('drop', cx, cy + 12)
      continue
    }

    const stroke = n === hoverNode ? '#ffffff'
      : n.errorFlag ? C.drop
      : n.reconfigFlash > 0.2 ? C.hot
      : n.kind === 'seal' ? C.lin
      : n.kind === 'run' ? C.cls
      : n.kind === 'loop-head' ? C.loop
      : n.kind === 'codec' ? C.cls
      : n.kind === 'in' || n.kind === 'out' ? C.cls
      : n.reversible ? C.lin : C.hot

    ctx.beginPath(); ctx.roundRect(x, y, bw, bh, n.kind === 'seal' ? 8 : 5)
    ctx.fillStyle = n.heatFlash > 0.2 ? 'rgba(255,158,100,0.28)' : C.card
    ctx.fill()
    ctx.strokeStyle = stroke
    ctx.lineWidth = n === hoverNode || n.kind === 'seal' ? 2.1 : 1.5
    if (n.kind === 'run' || n.kind === 'seal') ctx.setLineDash([5, 3])
    ctx.stroke()
    ctx.setLineDash([])

    ctx.fillStyle = C.fg; ctx.font = '600 10.5px ui-monospace, monospace'
    ctx.textAlign = 'center'; ctx.textBaseline = 'middle'
    const text = n.label.length > 12 ? n.label.slice(0, 11) + '…' : n.label
    ctx.fillText(text, cx, n.lastVal || n.kind === 'seal' ? cy - 5 : cy)

    if (n.kind === 'seal') {
      ctx.fillStyle = C.lin; ctx.font = '500 8.5px ui-monospace, monospace'
      ctx.fillText('⊕ click zoom', cx, cy + 8)
    } else if (n.lastVal) {
      ctx.fillStyle = n.errorFlag ? C.drop : C.hot; ctx.font = '600 9.5px ui-monospace, monospace'
      ctx.fillText(n.lastVal, cx, cy + 8)
    }
  }

  // Heat puffs rising/venting from drops
  for (const hp of sim.heatPuffs) {
    const px = padX + (hp.col + 0.5) * cw
    const py = padY + (hp.row + 0.5) * ch + hp.age * 26
    ctx.beginPath()
    ctx.arc(px, py, 6 + hp.age * 10, 0, Math.PI * 2)
    ctx.fillStyle = `rgba(255,158,100,${(1 - hp.age) * 0.45})`
    ctx.fill()
  }

  // Direction watermark
  ctx.fillStyle = sim.direction === -1 ? C.loop : C.faint
  ctx.font = '600 10.5px ui-monospace, monospace'; ctx.textAlign = 'left'; ctx.textBaseline = 'bottom'
  ctx.fillText(sim.direction === -1 ? '◀ REVERSE TIME († ADJOINT)' : 'TIME →  (click any seal ⊕ to zoom in · click empty cells to inject faults ×)', 14, h - 8)
}

function renderL0(w: number, h: number): void {
  const n = sim.phys.thickness
  const p = sim.phys.physNoise
  const eX = w * 0.12, gX = w * 0.28, cX = w * 0.55, dX = w * 0.84
  const midY = h * 0.48
  const span = n === 1 ? 0 : Math.min(h * 0.56, 36 * (n - 1))

  // Input wire & E
  ctx.strokeStyle = C.lin; ctx.lineWidth = 2.4
  ctx.beginPath(); ctx.moveTo(20, midY); ctx.lineTo(eX, midY); ctx.stroke()
  ctx.beginPath(); ctx.roundRect(eX, midY - span / 2 - 26, 28, span + 52, 6)
  ctx.fillStyle = C.card; ctx.fill(); ctx.strokeStyle = C.lin; ctx.lineWidth = 1.8; ctx.stroke()
  ctx.fillStyle = C.lin; ctx.font = '700 13px ui-monospace, monospace'; ctx.textAlign = 'center'; ctx.textBaseline = 'middle'
  ctx.fillText('E', eX + 14, midY)

  const laneYs: number[] = []
  for (let k = 0; k < n; k++) {
    const y = n === 1 ? midY : midY - span / 2 + (span * k) / (n - 1)
    laneYs.push(y)
    ctx.strokeStyle = C.lin; ctx.lineWidth = 1.8
    ctx.beginPath(); ctx.moveTo(eX + 28, y); ctx.lineTo(gX, y); ctx.stroke()
    ctx.strokeStyle = C.hot; ctx.lineWidth = 1.8
    ctx.beginPath(); ctx.moveTo(gX + 108, y); ctx.lineTo(cX, y); ctx.stroke()

    ctx.beginPath(); ctx.roundRect(gX, y - 13, 108, 26, 5)
    ctx.fillStyle = C.card; ctx.fill(); ctx.strokeStyle = C.hot; ctx.lineWidth = 1.4; ctx.stroke()
    ctx.fillStyle = C.fg; ctx.font = '500 10.5px ui-monospace, monospace'
    ctx.fillText(`min gate ${k + 1} (p=${Math.round(p * 100)}%)`, gX + 54, y)
  }

  // Coupler / Restorer box
  const cW = 136, cH = span + 60
  ctx.beginPath(); ctx.roundRect(cX, midY - cH / 2, cW, cH, 10)
  ctx.fillStyle = C.card; ctx.fill(); ctx.strokeStyle = C.cls; ctx.lineWidth = 2; ctx.stroke()
  ctx.fillStyle = C.fg; ctx.font = '600 13px system-ui, sans-serif'
  ctx.fillText('Couple & Restore', cX + cW / 2, midY - 10)
  ctx.fillStyle = C.muted; ctx.font = '500 10.5px ui-monospace, monospace'
  ctx.fillText(`N=${n} · ε=${(thickErrorRate(p, n) * 100).toFixed(2)}%`, cX + cW / 2, midY + 12)

  // Cold init |0>
  const topY = midY - cH / 2
  ctx.strokeStyle = C.lin; ctx.lineWidth = 2
  ctx.beginPath(); ctx.moveTo(cX + cW / 2, Math.max(24, topY - 34)); ctx.lineTo(cX + cW / 2, topY); ctx.stroke()
  ctx.fillStyle = C.lin; ctx.font = '600 10.5px ui-monospace, monospace'
  ctx.fillText('cold init |0⟩', cX + cW / 2, Math.max(14, topY - 44))

  // Heat drop vent out bottom
  const botY = midY + cH / 2
  ctx.strokeStyle = C.drop; ctx.lineWidth = 2
  ctx.beginPath(); ctx.moveTo(cX + cW / 2, botY); ctx.lineTo(cX + cW / 2, botY + 24); ctx.stroke()
  drawGround(cX + cW / 2, botY + 24, C.drop)
  ctx.fillStyle = C.drop; ctx.font = '600 10.5px ui-monospace, monospace'; ctx.textAlign = 'left'
  ctx.fillText(`drop heat (caught: ${l0Caught})`, cX + cW / 2 + 16, botY + 33)

  // Output through D
  ctx.strokeStyle = C.cls; ctx.lineWidth = 2.4
  ctx.beginPath(); ctx.moveTo(cX + cW, midY); ctx.lineTo(dX, midY); ctx.stroke()
  ctx.beginPath(); ctx.roundRect(dX, midY - span / 2 - 26, 28, span + 52, 6)
  ctx.fillStyle = C.card; ctx.fill(); ctx.strokeStyle = C.cls; ctx.lineWidth = 1.8; ctx.stroke()
  ctx.fillStyle = C.cls; ctx.font = '700 13px ui-monospace, monospace'; ctx.textAlign = 'center'; ctx.fillText('D', dX + 14, midY)
  ctx.beginPath(); ctx.moveTo(dX + 28, midY); ctx.lineTo(w - 20, midY); ctx.stroke()

  // Live pulses
  for (const ev of l0Waves) {
    const t = ev.progress
    if (t < 0.56) {
      const u = t / 0.56
      const px = eX + 28 + u * (cX - (eX + 28))
      const past = px > gX + 54
      for (let k = 0; k < Math.min(n, ev.lanes.length); k++) {
        const gl = past && ev.lanes[k].flipped
        ctx.beginPath(); ctx.arc(px, laneYs[k], gl ? 6.5 : 4.8, 0, Math.PI * 2)
        ctx.fillStyle = gl ? C.drop : C.lin; ctx.fill()
        if (gl) { ctx.strokeStyle = '#fff'; ctx.lineWidth = 1.2; ctx.stroke() }
      }
    } else {
      const u = (t - 0.56) / 0.44
      const px = cX + cW + u * (w - 24 - (cX + cW))
      ctx.beginPath(); ctx.arc(px, midY, ev.logErr ? 7.5 : 5.5, 0, Math.PI * 2)
      ctx.fillStyle = ev.logErr ? C.drop : C.cls; ctx.fill()
      if (ev.logErr) { ctx.fillStyle = C.drop; ctx.font = '700 11px ui-monospace, monospace'; ctx.fillText('LOGICAL ERR!', px, midY - 16) }
      if (ev.disagreed) {
        const hy = botY + u * 34
        ctx.beginPath(); ctx.arc(cX + cW / 2, hy, 5.5 * (1 - u * 0.35), 0, Math.PI * 2)
        ctx.fillStyle = C.heat; ctx.fill()
      }
    }
  }
}

function renderTree(w: number, h: number): void {
  // Visualizes the real SpacetimeTreeMachine trace as a live spacetime event ribbon + work/copy/drop bars!
  ctx.fillStyle = C.muted; ctx.font = '600 11.5px ui-monospace, monospace'
  ctx.textAlign = 'left'; ctx.textBaseline = 'top'
  ctx.fillText(`DISP TREE-CALCULUS ON SPACETIME SUBSTRATE (NO MEMO) — ${curTreeEx.name}`, 18, 16)

  if (treeErrorMsg) {
    ctx.fillStyle = C.drop; ctx.font = '600 13px ui-monospace, monospace'
    ctx.fillText(`Error: ${treeErrorMsg}`, 18, 52)
    return
  }

  const shown = treeTrace.slice(0, Math.max(1, treeCursor))
  const padX = 24, topY = 52, plotH = h - 120, plotW = w - padX * 2
  const maxLive = Math.max(8, ...treeTrace.map(e => e.liveNodes))
  const totalSteps = Math.max(1, treeTrace.length)

  // Draw axis & gridlines
  ctx.strokeStyle = C.border; ctx.lineWidth = 1
  ctx.strokeRect(padX, topY, plotW, plotH)

  const ruleColor: Record<TreeStepEvent['rule'], string> = {
    'L-stem': C.lin,
    'S-fork': C.lin,
    'K-drop': C.drop,
    'S-split': C.hot,
    'T-leaf': C.cls,
    'T-stem': C.cls,
    'T-fork': C.loop
  }

  // Plot per-step rule bars, live spatial area curve, and explicit copy/drop markers
  const barW = Math.max(3, Math.min(22, plotW / totalSteps - 1))
  shown.forEach((ev, idx) => {
    const x = padX + ((idx + 0.5) / totalSteps) * plotW
    const col = ruleColor[ev.rule]
    ctx.fillStyle = col
    ctx.globalAlpha = 0.78
    const bh = Math.max(6, (ev.hops / Math.max(1, Math.sqrt(maxLive))) * 24)
    ctx.fillRect(x - barW / 2, topY + plotH - bh, barW, bh)
    ctx.globalAlpha = 1
  })

  // Continuous cyan live-node spatial area curve
  ctx.beginPath()
  shown.forEach((ev, idx) => {
    const x = padX + ((idx + 0.5) / totalSteps) * plotW
    const y = topY + plotH - (ev.liveNodes / maxLive) * (plotH - 18)
    if (idx === 0) ctx.moveTo(x, y); else ctx.lineTo(x, y)
  })
  ctx.strokeStyle = C.lin; ctx.lineWidth = 2.2; ctx.stroke()

  // Explicit DUP copy dots (gold) and DROP heat vent dots (red)
  shown.forEach((ev, idx) => {
    const x = padX + ((idx + 0.5) / totalSteps) * plotW
    const y = topY + plotH - (ev.liveNodes / maxLive) * (plotH - 18)
    if (ev.drops > 0) {
      ctx.beginPath(); ctx.arc(x, topY + plotH + 10, Math.min(7, 2.5 + Math.sqrt(ev.drops)), 0, Math.PI * 2)
      ctx.fillStyle = C.drop; ctx.fill()
    }
    if (ev.copies > 0) {
      ctx.beginPath(); ctx.arc(x, y - 9, Math.min(7, 2.5 + Math.sqrt(ev.copies)), 0, Math.PI * 2)
      ctx.fillStyle = C.hot; ctx.fill()
    }
  })

  // Current step callout
  const cur = shown[shown.length - 1]
  if (cur) {
    ctx.fillStyle = C.fg; ctx.font = '600 11px ui-monospace, monospace'
    ctx.fillText(
      `step ${cur.step}/${treeTrace.length}: rule=${cur.rule}  depth=${cur.depth}  live=${cur.liveNodes}  hops=${cur.hops}  copies=${cur.copies}  drops=${cur.drops}`,
      padX, h - 42
    )
  }
  ctx.fillStyle = C.muted; ctx.font = '500 10.5px ui-monospace, monospace'
  ctx.fillText('cyan line = spatial live nodes · gold dots = explicit DUP copies · red dots below = explicit DROP heat vents', padX, h - 22)
}

function render(): void {
  const { w, h } = resize()
  ctx.fillStyle = C.bg
  ctx.fillRect(0, 0, w, h)
  if (mode === 'circuit') renderCircuit(w, h)
  else if (mode === 'l0') renderL0(w, h)
  else renderTree(w, h)
}

// ── Boot ──

populateSelectors()
bindControls()
syncModeButtons()
syncKnobsFromSim()
syncAllUI()
render()

let lastT = performance.now()
function frame(now: number): void {
  if (playing && now - lastT >= speedMs) {
    lastT = now
    tickAll()
  }
  render()
  requestAnimationFrame(frame)
}
requestAnimationFrame(frame)
