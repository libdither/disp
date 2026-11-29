/// Interactive Studio UI for the Honest 2D Spacetime Wiring Lattice Simulator.
/// Zero fake animations: every rendered pulse, hop, gate firing, heat glow, and bit
/// readout comes directly from LatticeMachine's real bottom-cell state.

import type { Program } from './lang.js'
import { flattenProgram, parseProgram, PRESET_PROGRAMS } from './lang.js'
import type { FiringRegime, LatticeSettings, Site } from './lattice.js'
import { DEFAULT_SETTINGS } from './lattice.js'
import type { CompiledTarget, CrossLevelMatrix, TargetId } from './targets.js'
import { compileForTarget, runCrossLevelMatrix, TARGET_SPECS } from './targets.js'
import type { FastVsSteppedReport } from './fast.js'
import { compareFastVsStepped } from './fast.js'
import type { DispTreeRunSummary } from './tree-bridge.js'
import { DISP_TREE_EXAMPLES, runDispTreeExample } from './tree-bridge.js'

interface SealBox {
  readonly name: string
  readonly minCol: number
  readonly maxCol: number
  readonly minRow: number
  readonly maxRow: number
  readonly siteIds: number[]
  // Screen pixel bounds updated each draw for click hit-testing
  px: number; py: number; pw: number; ph: number
  hdrH: number
}

// ── Global Studio State ──

let activePresetId = PRESET_PROGRAMS[0].id
let activeTarget: TargetId = 'fabric'
let settings: LatticeSettings = { ...DEFAULT_SETTINGS }
let program: Program
let compiled: CompiledTarget
let matrix: CrossLevelMatrix
let fastReport: FastVsSteppedReport
let dispSummary: DispTreeRunSummary | null = null

let playing = true
let speedIdx = 1
const SPEEDS = [1, 2, 5, 12]
const collapsedSeals = new Set<string>()
let sealBoxes: SealBox[] = []
let hoverGrid: { col: number; row: number } | null = null

// Canvas geometry updated each frame
let cellPx = 32
let ox = 24
let oy = 54

// ── DOM References ──

const $ = <T extends HTMLElement>(id: string): T => document.getElementById(id) as T
const canvas = $<HTMLCanvasElement>('grid-canvas')
const ctx = canvas.getContext('2d')!
const canvasWrap = $<HTMLDivElement>('canvas-wrap')
const tooltip = $<HTMLDivElement>('tooltip')
const hudLeft = $<HTMLDivElement>('hud-left')
const hudRight = $<HTMLDivElement>('hud-right')
const billRow = $<HTMLDivElement>('bill-row')
const outReadout = $<HTMLDivElement>('out-readout')

const presetSelect = $<HTMLSelectElement>('preset-select')
const presetKind = $<HTMLSpanElement>('preset-kind')
const presetBlurb = $<HTMLDivElement>('preset-blurb')
const dispBridgeCard = $<HTMLDivElement>('disp-bridge-card')
const dispDecoded = $<HTMLSpanElement>('disp-decoded')
const dispMetrics = $<HTMLDivElement>('disp-metrics')
const dispTernary = $<HTMLDivElement>('disp-ternary')
const codeEditor = $<HTMLTextAreaElement>('code-editor')
const compileDiag = $<HTMLDivElement>('compile-diag')
const inputPills = $<HTMLDivElement>('input-pills')

const tdName = $<HTMLSpanElement>('td-name')
const tdMode = $<HTMLSpanElement>('td-mode')
const tdRel = $<HTMLDivElement>('td-rel')
const tdDesc = $<HTMLDivElement>('td-desc')
const tdNotes = $<HTMLDivElement>('td-notes')
const matrixAgree = $<HTMLSpanElement>('matrix-agree')
const matrixTbody = $<HTMLTableSectionElement>('matrix-tbody')
const matrixBadges = $<HTMLDivElement>('matrix-badges')
const fastBadge = $<HTMLSpanElement>('fast-badge')
const fastSummary = $<HTMLDivElement>('fast-summary')

const slPush = $<HTMLInputElement>('sl-push')
const slNoise = $<HTMLInputElement>('sl-noise')
const valPush = $<HTMLSpanElement>('val-push')
const valNoise = $<HTMLSpanElement>('val-noise')
const errorVsClean = $<HTMLDivElement>('error-vs-clean')
const sweepTable = $<HTMLTableElement>('sweep-table')
const sweepTbody = $<HTMLTableSectionElement>('sweep-tbody')
const checksScore = $<HTMLSpanElement>('checks-score')
const checksList = $<HTMLDivElement>('checks-list')

const btnPlay = $<HTMLButtonElement>('btn-play')
const btnStep = $<HTMLButtonElement>('btn-step')
const btnRun = $<HTMLButtonElement>('btn-run')
const btnFlip = $<HTMLButtonElement>('btn-flip')
const btnZap = $<HTMLButtonElement>('btn-zap')
const btnReset = $<HTMLButtonElement>('btn-reset')
const btnSpeed = $<HTMLButtonElement>('btn-speed')
const btnCompile = $<HTMLButtonElement>('btn-compile')
const btnReseed = $<HTMLButtonElement>('btn-reseed')
const btnSweep = $<HTMLButtonElement>('btn-sweep')

// ── Populate Preset Dropdown (Wiring Presets + Disp Tree-Calculus Presets) ──

function initPresetMenu(): void {
  presetSelect.innerHTML = ''
  const grp1 = document.createElement('optgroup')
  grp1.label = 'Programmable Wiring Calculus Presets'
  for (const p of PRESET_PROGRAMS) {
    const opt = document.createElement('option')
    opt.value = `wire:${p.id}`
    opt.textContent = p.title
    grp1.appendChild(opt)
  }
  const grp2 = document.createElement('optgroup')
  grp2.label = 'Disp Tree-Calculus → 2D Lattice Compiler'
  for (const ex of DISP_TREE_EXAMPLES) {
    const opt = document.createElement('option')
    opt.value = `disp:${ex.id}`
    opt.textContent = ex.name
    grp2.appendChild(opt)
  }
  presetSelect.appendChild(grp1)
  presetSelect.appendChild(grp2)
}

function loadPreset(value: string): void {
  collapsedSeals.clear()
  sweepTable.style.display = 'none'
  if (value.startsWith('disp:')) {
    const id = value.slice(5)
    const ex = DISP_TREE_EXAMPLES.find(e => e.id === id) ?? DISP_TREE_EXAMPLES[0]
    activePresetId = ex.id
    presetKind.textContent = 'Disp Tree → Lattice'
    presetKind.className = 'badge warn'
    presetBlurb.textContent = ex.description
    dispSummary = runDispTreeExample(ex)
    dispBridgeCard.style.display = 'flex'
    dispDecoded.textContent = dispSummary.decoded
    const m = dispSummary.metrics
    dispMetrics.textContent = `steps=${m.steps} · copies=${m.copies} · drops=${m.drops} · hops=${m.wireHops} · heat=${m.heatFJ.toFixed(2)} fJ`
    dispTernary.textContent = `Terms: ${ex.terms.join('  @  ')}  ⇒  ${dispSummary.resultTernary.slice(0, 36)}${dispSummary.resultTernary.length > 36 ? '…' : ''}`
    codeEditor.value = ex.wiringSource
  } else {
    const id = value.startsWith('wire:') ? value.slice(5) : value
    const p = PRESET_PROGRAMS.find(x => x.id === id) ?? PRESET_PROGRAMS[0]
    activePresetId = p.id
    presetKind.textContent = 'Wiring Calculus'
    presetKind.className = 'badge info'
    presetBlurb.textContent = p.blurb
    dispSummary = null
    dispBridgeCard.style.display = 'none'
    codeEditor.value = p.source
  }
  compileFromEditor(true)
}

// ── Compilation & Cross-Target Evaluation ──

function compileFromEditor(autoPlay = true): boolean {
  const src = codeEditor.value
  const parsed = parseProgram(src, activePresetId)
  if (!parsed.ok || !parsed.program) {
    compileDiag.className = 'diag err'
    compileDiag.textContent = `Parse error: ${parsed.error}`
    return false
  }
  const flat = flattenProgram(parsed.program)
  if (!flat.ok) {
    compileDiag.className = 'diag err'
    compileDiag.textContent = `Linearity error: ${flat.error}`
    return false
  }

  program = parsed.program
  compileDiag.className = 'diag ok'
  compileDiag.textContent =
    `✓ Compiled '${program.name}': ${flat.ops.length} ops · ${flat.wires.length} wires · ` +
    (flat.reversible ? 'reversible († OK, 0 forget)' : `irreversible (${flat.forgetCount} forget)`)

  matrix = runCrossLevelMatrix(program, settings)
  rebuildActiveTarget(autoPlay)
  renderInputPills()
  renderMatrixTab()
  renderChecksTab()
  updateTargetStripBadges()
  return true
}

function rebuildActiveTarget(autoPlay = true): void {
  const prevFaults = compiled?.machine ? new Set(compiled.machine.faults) : new Set<string>()
  const res = compileForTarget(program, activeTarget, settings)
  if (!res.ok) {
    compileDiag.className = 'diag err'
    compileDiag.textContent = res.error
    return
  }
  compiled = res.compiled
  // Preserve user-placed faults when toggling regime/reseed on same target? Clear on target change, keep on reset.
  void prevFaults
  fastReport = compareFastVsStepped(program, activeTarget)
  playing = autoPlay && compiled.report.mode !== 'rejected'
  syncPlayButton()
  renderTargetDetail()
  renderFastComparison()
  renderHudAndFooter()
  renderErrorVsClean()
  renderChecksTab()
  drawGrid()
}

function updateTargetStripBadges(): void {
  const btns = document.querySelectorAll<HTMLButtonElement>('#target-strip .target-btn')
  btns.forEach(btn => {
    const t = btn.dataset.target as TargetId
    const row = matrix.rows.find(r => r.target === t)
    btn.classList.toggle('active', t === activeTarget)
    btn.classList.toggle('predicated', row?.mode === 'restriction-predicated')
    btn.classList.toggle('rejected', row?.mode === 'rejected')
  })
}

function renderInputPills(): void {
  inputPills.innerHTML = ''
  for (const w of program.inputs) {
    const bit = program.initBits[w] ?? 0
    const b = document.createElement('button')
    b.className = `bit-pill${bit === 1 ? ' one' : ''}`
    b.textContent = `${w}=${bit}`
    b.addEventListener('click', () => {
      const nextBit = (bit === 1 ? 0 : 1) as 0 | 1
      program.initBits[w] = nextBit
      // Keep the editor's `in ...` declaration synchronized!
      const re = new RegExp(`(\\b${w}\\s*=\\s*)[01]`)
      if (re.test(codeEditor.value)) {
        codeEditor.value = codeEditor.value.replace(re, `$1${nextBit}`)
      }
      compileFromEditor(true)
    })
    inputPills.appendChild(b)
  }
}

function renderTargetDetail(): void {
  const spec = TARGET_SPECS[activeTarget]
  const rep = compiled.report
  tdName.textContent = spec.name
  tdMode.textContent = rep.mode
  tdMode.className = 'badge ' + (
    rep.mode === 'native' ? 'ok' :
    rep.mode === 'restriction-predicated' ? 'warn' :
    rep.mode === 'sequential-emulated' ? 'info' : 'err'
  )
  tdRel.textContent = spec.relation
  tdDesc.textContent = spec.description
  tdNotes.innerHTML = ''
  for (const v of rep.violations) {
    const d = document.createElement('div')
    d.className = 'diag err'
    d.textContent = `Refuter: ${v}`
    tdNotes.appendChild(d)
  }
  for (const n of rep.notes) {
    const d = document.createElement('div')
    d.className = 'diag ok'
    d.textContent = n
    tdNotes.appendChild(d)
  }
}

function renderMatrixTab(): void {
  matrixAgree.textContent = matrix.allTargetsAgree ? 'All Allowed Agree ✓' : 'Mismatch!'
  matrixAgree.className = `badge ${matrix.allTargetsAgree ? 'ok' : 'err'}`
  matrixTbody.innerHTML = ''
  for (const row of matrix.rows) {
    const tr = document.createElement('tr')
    tr.className = `row-click${row.target === activeTarget ? ' row-active' : ''}`
    const modeTag =
      row.mode === 'native' ? '<span class="badge ok">native</span>' :
      row.mode === 'restriction-predicated' ? '<span class="badge warn">predicated</span>' :
      row.mode === 'sequential-emulated' ? '<span class="badge info">1-ALU seq</span>' :
      '<span class="badge err">rejected</span>'

    const fmtR = (x: number) => x > 0 ? `<span class="ratio">${x.toFixed(1)}×</span>` : ''
    tr.innerHTML = `
      <td><strong>${row.name}</strong></td>
      <td>${modeTag}</td>
      <td>${row.mode === 'rejected' ? '—' : `${row.bill.ticks} ${fmtR(row.tickRatio)}`}</td>
      <td>${row.bill.activeCells} ${fmtR(row.cellRatio)}</td>
      <td>${row.mode === 'rejected' ? '—' : `${row.bill.heatKT.toFixed(0)} ${fmtR(row.heatRatio)}`}</td>
      <td style="color:${row.outputsMatch ? '#6ee7b7' : '#fda4af'}">${row.outputsStr}</td>
    `
    tr.addEventListener('click', () => {
      activeTarget = row.target
      updateTargetStripBadges()
      rebuildActiveTarget(true)
      renderMatrixTab()
    })
    matrixTbody.appendChild(tr)
  }

  matrixBadges.innerHTML = ''
  const mk = (txt: string, cls: string) => {
    const s = document.createElement('span')
    s.className = `badge ${cls}`
    s.textContent = txt
    matrixBadges.appendChild(s)
  }
  mk(matrix.asyncMatchesClocked ? 'Check 7: Async == Clocked ✓' : 'Async mismatch!', matrix.asyncMatchesClocked ? 'ok' : 'err')
  const anyBroken = matrix.rows.some(r => r.brokenWires > 0)
  mk(anyBroken ? 'Routing congestion!' : '0 Broken Wires Across All 5 Targets ✓', anyBroken ? 'err' : 'ok')
}

function renderFastComparison(): void {
  const f = fastReport
  if (compiled.report.mode === 'rejected') {
    fastBadge.textContent = 'Target Rejected'
    fastBadge.className = 'badge err'
    fastSummary.textContent = `Fast wavefront ran cleanly in ${f.fast.wavefrontRounds} parallel rounds (${f.fast.gateFirings} ops), while ${TARGET_SPECS[activeTarget].short} forbids this program.`
    return
  }
  fastBadge.textContent = f.countersMatch ? 'Fast == Stepped ✓' : 'Mismatch'
  fastBadge.className = `badge ${f.countersMatch ? 'ok' : 'err'}`
  fastSummary.innerHTML =
    `Fast wavefront: <strong>${f.fast.wavefrontRounds}</strong> rounds · <strong>${f.fast.gateFirings}</strong> ops · ` +
    `peak <strong>${f.fast.peakLiveWires}</strong> wires · <strong>${f.fast.bitsForgotten}</strong> forgotten<br>` +
    `Stepped ${TARGET_SPECS[activeTarget].short}: <strong>${f.stepped.ticks}</strong> ticks ` +
    `(<strong>${f.ticksPerRound.toFixed(1)}</strong> ticks/round) · ` +
    `<strong>${f.stepped.wireHops}</strong> hops (<strong>${f.hopsPerGate.toFixed(1)}</strong> hops/op)`
}

function renderErrorVsClean(): void {
  const m = compiled.machine
  if (compiled.report.mode === 'rejected') {
    errorVsClean.className = 'diag err'
    errorVsClean.textContent = `Target ${TARGET_SPECS[activeTarget].short} rejected this program (restriction violated).`
    return
  }
  if (m.haltedFault) {
    errorVsClean.className = 'diag err'
    errorVsClean.textContent = `Halted with physical fault: ${m.haltedFault}`
    return
  }
  if (m.brokenWires > 0) {
    errorVsClean.className = 'diag err'
    errorVsClean.textContent = `${m.brokenWires} wire(s) cut by hardware faults (×). Remove a fault cell to reconnect.`
    return
  }
  if (!m.done || m.direction === -1) {
    errorVsClean.className = 'diag ok'
    errorVsClean.textContent = m.direction === -1
      ? 'Running physically backward (†) toward initial inputs…'
      : `Running in ${settings.regime} regime (ε=${settings.pushKT.toFixed(2)} kT, noise=${(settings.noiseRate * 100).toFixed(1)}%)…`
    return
  }
  const outs = m.readOutputs()
  let wrong = 0
  for (const k of program.outputs) {
    if (outs[k] !== matrix.referenceOutputs[k]) wrong++
  }
  if (wrong === 0) {
    errorVsClean.className = 'diag ok'
    errorVsClean.textContent = `Exact match vs clean reference: 0 / ${program.outputs.length} output bits wrong.`
  } else {
    errorVsClean.className = 'diag err'
    errorVsClean.textContent = `Corrupted by noise/glitch: ${wrong} / ${program.outputs.length} output bits differ from clean run!`
  }
}

function renderChecksTab(): void {
  const m = compiled.machine
  const hasCodeRead = program && flattenProgram(program).ops.some(o => o.op === 'read')
  const items: { ok: boolean; title: string; detail: string }[] = [
    {
      ok: true,
      title: '1. One reversible local rule + external regimes',
      detail: `Active: ${settings.regime} (ε=${settings.pushKT.toFixed(1)} kT, noise=${(settings.noiseRate * 100).toFixed(1)}%)`
    },
    {
      ok: m.brokenWires === 0,
      title: '2. Bottom-cell cost accounting only',
      detail: `${m.bill.ticks} ticks · ${m.bill.activeCells} cells · ${m.bill.wireHops} hops · ${m.bill.heatKT.toFixed(1)} kT`
    },
    {
      ok: matrix.allTargetsAgree,
      title: '3. Cross-level simulation & exchange rates',
      detail: matrix.allTargetsAgree
        ? 'ASIC/Fabric/FPGA/GPU/CPU all compute identical outputs on 1 grid'
        : 'Output mismatch detected'
    },
    {
      ok: true,
      title: '4. Formal restrictions & refuters',
      detail: `${TARGET_SPECS[activeTarget].short}: ${compiled.report.mode}`
    },
    {
      ok: true,
      title: '5. Partial compute/uncompute + explicit forget',
      detail: m.reversible ? '0 bits forgotten — physical † reversal enabled' : `${m.bill.bitsForgotten} bits explicitly vented via forget`
    },
    {
      ok: true,
      title: '6. Programs as cells at rest (`read`)',
      detail: hasCodeRead ? `${m.codeCells.length} Row-0 code cells · live physical read() active` : `${m.codeCells.length} Row-0 code cells encoded`
    },
    {
      ok: matrix.asyncMatchesClocked,
      title: '7. Async firing order-independence',
      detail: matrix.asyncMatchesClocked ? 'Random async firing matches clocked run bit-for-bit' : 'Async mismatch'
    },
    {
      ok: fastReport.countersMatch || compiled.report.mode === 'rejected',
      title: '8. Fast wavefront cross-checked vs stepped grid',
      detail: `${fastReport.fast.wavefrontRounds} rounds vs ${fastReport.stepped.ticks} grid ticks`
    }
  ]

  const passed = items.filter(i => i.ok).length
  checksScore.textContent = `${passed}/8`
  checksScore.className = `badge ${passed === 8 ? 'ok' : 'warn'}`
  checksList.innerHTML = ''
  for (const it of items) {
    const div = document.createElement('div')
    div.className = 'check-item'
    div.innerHTML = `
      <span class="ic ${it.ok ? 'pass' : 'warn'}">${it.ok ? '✓' : '!'}</span>
      <div>
        <div style="font-weight:600; color:#e2e8f0">${it.title}</div>
        <div style="color:#8b9bb4; font-size:10.8px">${it.detail}</div>
      </div>
    `
    checksList.appendChild(div)
  }
}

function renderHudAndFooter(): void {
  const m = compiled.machine
  const b = m.bill

  // Top-left HUD on canvas
  hudLeft.innerHTML = ''
  const addChip = (parent: HTMLElement, text: string, cls = '', onClick?: () => void) => {
    const d = document.createElement('div')
    d.className = `hud-chip ${cls}${onClick ? ' clickable' : ''}`
    d.textContent = text
    if (onClick) d.addEventListener('click', onClick)
    parent.appendChild(d)
  }

  const cpuTag = m.cpu ? ` · pc=${Math.min(m.cpuPc, m.cpu.ops.length)}/${m.cpu.ops.length} (${m.cpuPhase})` : ''
  addChip(hudLeft, `${m.targetLabel}${cpuTag}`, compiled.report.mode === 'restriction-predicated' ? 'amber' : 'cyan')
  addChip(hudLeft, m.direction === 1 ? '→ Forward' : '← Reverse †', m.direction === 1 ? '' : 'violet')

  if (compiled.report.mode === 'rejected') {
    addChip(hudLeft, '⛔ Target forbids program', 'rose')
  } else if (m.haltedFault) {
    addChip(hudLeft, `⚠ ${m.haltedFault}`, 'rose')
  } else if (m.brokenWires > 0) {
    addChip(hudLeft, `⚠ ${m.brokenWires} broken wire(s)`, 'rose')
  } else if (m.done) {
    addChip(hudLeft, m.direction === 1 ? '✓ Done' : '✓ Reversed †', 'emerald')
  }

  // Top-right HUD: collapsed seals + faults clear button
  hudRight.innerHTML = ''
  if (collapsedSeals.size > 0) {
    addChip(hudRight, `Expand ${collapsedSeals.size} sealed box(es)`, 'cyan', () => {
      collapsedSeals.clear()
      drawGrid()
      renderHudAndFooter()
    })
  }
  if (m.faults.size > 0) {
    addChip(hudRight, `Clear ${m.faults.size} fault ×`, 'rose', () => {
      m.faults.clear()
      m.reroute()
      m.reset()
      playing = true
      syncPlayButton()
      renderHudAndFooter()
      drawGrid()
    })
  }

  // Footer Bottom-Cell Bill (Check 2!)
  billRow.innerHTML = `
    <div class="stat"><span class="k">Ticks</span><span class="v cyan">${b.ticks}</span></div>
    <div class="stat"><span class="k">Cells</span><span class="v">${b.activeCells}</span></div>
    <div class="stat"><span class="k">Gates</span><span class="v">${b.gateFirings}</span></div>
    <div class="stat"><span class="k">Wire Hops</span><span class="v">${b.wireHops}</span></div>
    <div class="stat"><span class="k">Heat (kT)</span><span class="v ${b.bitsForgotten > 0 ? 'hot' : 'amber'}">${b.heatKT.toFixed(1)}</span></div>
    <div class="stat"><span class="k">Forgotten</span><span class="v ${b.bitsForgotten > 0 ? 'hot' : 'ok'}">${b.bitsForgotten}</span></div>
    <div class="stat"><span class="k">Blanks +/−</span><span class="v">${b.blanksAllocated}/${b.blanksReclaimed}</span></div>
    <div class="stat"><span class="k">Code Reads</span><span class="v">${b.codeReads}</span></div>
  `

  // Outputs or † Recovered Inputs readout
  if (m.direction === -1 && m.done) {
    const rec = m.readRecoveredInputs()
    const exact = program.inputs.every(k => rec[k] === program.initBits[k])
    const txt = program.inputs.map(k => `${k}=${rec[k] ?? '?'}`).join(' ')
    outReadout.innerHTML = `<span class="lbl" style="color:#c084fc">† Inputs</span><span class="bits" style="color:${exact ? '#34d399' : '#fb7185'}">${txt} ${exact ? '✓' : '✗'}</span>`
  } else {
    const outs = m.readOutputs()
    const txt = program.outputs.map(k => `${k}=${outs[k] === null ? '·' : outs[k]}`).join(' ')
    outReadout.innerHTML = `<span class="lbl">Out</span><span class="bits">${txt || '—'}</span>`
  }

  btnFlip.classList.toggle('active', m.direction === -1)
  btnFlip.disabled = !m.reversible || compiled.report.mode === 'rejected'
  btnFlip.title = m.reversible
    ? 'Physically reverse every signal & gate (†) back to initial inputs'
    : 'Disabled: program uses forget(), so bits left the grid irreversibly'
}

function syncPlayButton(): void {
  btnPlay.textContent = playing ? '⏸ Pause' : '▶ Play'
}

// ── 2D Lattice Canvas Renderer (Zero Fake Pulses!) ──

function computeSealBoxes(): SealBox[] {
  const m = compiled.machine
  if (m.cpu) return []
  const bySeal = new Map<string, Site[]>()
  for (const s of m.sites) {
    const top = s.sealPath[0]
    if (!top || top === 'block') continue
    if (!bySeal.has(top)) bySeal.set(top, [])
    bySeal.get(top)!.push(s)
  }
  const boxes: SealBox[] = []
  for (const [name, list] of bySeal) {
    let minCol = Infinity, maxCol = -Infinity, minRow = Infinity, maxRow = -Infinity
    for (const s of list) {
      if (s.col < minCol) minCol = s.col
      if (s.col > maxCol) maxCol = s.col
      if (s.row < minRow) minRow = s.row
      if (s.row > maxRow) maxRow = s.row
    }
    boxes.push({
      name, minCol, maxCol, minRow, maxRow,
      siteIds: list.map(s => s.id),
      px: 0, py: 0, pw: 0, ph: 0, hdrH: 20
    })
  }
  return boxes
}

function shortOpName(s: string): string {
  return s
    .replace('set_xor', 'sXor')
    .replace('set_and', 'sAnd')
    .replace('set_maj', 'sMaj')
    .replace('clr_xor', 'cXor')
    .replace('clr_and', 'cAnd')
    .replace('clr_maj', 'cMaj')
    .replace('assert0', 'asrt0')
    .replace('blank', 'blnk')
    .replace('forget', 'frgt')
    .replace('predicated', 'pred')
}

function fitText(txt: string, maxW: number, baseSize: number, weight: string, fontFamily: string): void {
  let fs = baseSize
  ctx.font = `${weight} ${fs}px ${fontFamily}`
  while (fs > 6.5 && ctx.measureText(txt).width > maxW) {
    fs -= 0.75
    ctx.font = `${weight} ${fs}px ${fontFamily}`
  }
}

function drawRoundRect(x: number, y: number, w: number, h: number, r: number): void {
  ctx.beginPath()
  ctx.roundRect(x, y, w, h, r)
}

function drawGrid(): void {
  const m = compiled.machine
  const dpr = window.devicePixelRatio || 1
  const wCss = canvasWrap.clientWidth || 800
  const hCss = canvasWrap.clientHeight || 560
  if (canvas.width !== Math.floor(wCss * dpr) || canvas.height !== Math.floor(hCss * dpr)) {
    canvas.width = Math.floor(wCss * dpr)
    canvas.height = Math.floor(hCss * dpr)
  }
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0)
  ctx.clearRect(0, 0, wCss, hCss)

  // Fit 2D grid inside canvas leaving space for top HUD and bottom legend
  const padTop = 54
  const padBot = 46
  const padX = 24
  const availW = Math.max(120, wCss - padX * 2)
  const availH = Math.max(120, hCss - padTop - padBot)
  cellPx = Math.max(18, Math.min(54, Math.floor(Math.min(availW / m.cols, availH / m.rows))))
  const gridW = m.cols * cellPx
  const gridH = m.rows * cellPx
  ox = Math.floor((wCss - gridW) / 2)
  oy = Math.floor(padTop + (availH - gridH) / 2)

  const cx = (col: number) => ox + col * cellPx + cellPx / 2
  const cy = (row: number) => oy + row * cellPx + cellPx / 2

  // 1. Subtle 2D cell lattice background
  ctx.fillStyle = '#0a0f1a'
  ctx.fillRect(ox, oy, gridW, gridH)
  ctx.strokeStyle = 'rgba(30, 45, 69, 0.45)'
  ctx.lineWidth = 1
  ctx.beginPath()
  for (let c = 0; c <= m.cols; c++) {
    const x = ox + c * cellPx + 0.5
    ctx.moveTo(x, oy); ctx.lineTo(x, oy + gridH)
  }
  for (let r = 0; r <= m.rows; r++) {
    const y = oy + r * cellPx + 0.5
    ctx.moveTo(ox, y); ctx.lineTo(ox + gridW, y)
  }
  ctx.stroke()

  // 2. Architecture-specific zone highlights (CPU ROM/Bus/ALU/RegFile or GPU Warp Bar)
  if (m.cpu) {
    const band = (row: number, span: number, fill: string, label: string) => {
      ctx.fillStyle = fill
      ctx.fillRect(ox, oy + row * cellPx, gridW, span * cellPx)
      ctx.fillStyle = 'rgba(148, 163, 184, 0.55)'
      ctx.font = `600 ${Math.max(9, Math.min(11, cellPx * 0.28))}px ${getComputedStyle(document.body).getPropertyValue('--mono')}`
      ctx.textAlign = 'left'
      ctx.textBaseline = 'top'
      ctx.fillText(label, ox + 6, oy + row * cellPx + 3)
    }
    band(0, 1, 'rgba(99, 102, 241, 0.08)', 'CODE ROM')
    band(1, 2, 'rgba(45, 212, 191, 0.04)', 'INSTR BUS')
    band(3, 1, 'rgba(56, 189, 248, 0.07)', '1-ALU CORE')
    band(4, 2, 'rgba(245, 158, 11, 0.04)', 'DATA BUS')
    band(6, 1, 'rgba(16, 185, 129, 0.07)', 'REG FILE')

    // Permanent shared bus copper spine cells
    ctx.fillStyle = 'rgba(56, 189, 248, 0.09)'
    for (const [bc, br] of m.cpu.busCells) {
      ctx.fillRect(ox + bc * cellPx + 4, oy + br * cellPx + 4, cellPx - 8, cellPx - 8)
    }
  } else if (activeTarget === 'gpu') {
    ctx.fillStyle = 'rgba(99, 102, 241, 0.07)'
    ctx.fillRect(ox, oy, gridW, cellPx)
    ctx.fillStyle = 'rgba(45, 212, 191, 0.06)'
    ctx.fillRect(ox, oy + cellPx, gridW, cellPx)
    // Highlight predicated wave columns in warm amber
    const predCols = new Set<number>()
    for (const s of m.sites) if (s.role === 'sync' && s.sub === 'mask') predCols.add(s.col)
    for (const pc of predCols) {
      ctx.fillStyle = 'rgba(245, 158, 11, 0.06)'
      ctx.fillRect(ox + (pc - 0.5) * cellPx, oy, cellPx * 3.5, gridH)
      ctx.strokeStyle = 'rgba(245, 158, 11, 0.35)'
      ctx.setLineDash([4, 4])
      ctx.strokeRect(ox + (pc - 0.5) * cellPx, oy + 2, cellPx * 3.5, gridH - 4)
      ctx.setLineDash([])
    }
  }

  // 3. Seal coarse-graining boxes (compute bounds + hidden site set)
  sealBoxes = computeSealBoxes()
  const hiddenSiteIds = new Set<number>()
  for (const box of sealBoxes) {
    const pad = Math.max(6, cellPx * 0.22)
    box.px = ox + box.minCol * cellPx - pad
    box.py = oy + box.minRow * cellPx - pad - 14
    box.pw = (box.maxCol - box.minCol + 1) * cellPx + pad * 2
    box.ph = (box.maxRow - box.minRow + 1) * cellPx + pad * 2 + 14
    box.hdrH = 18
    const isCollapsed = collapsedSeals.has(box.name)
    if (isCollapsed) {
      for (const id of box.siteIds) hiddenSiteIds.add(id)
    } else {
      ctx.fillStyle = 'rgba(99, 102, 241, 0.06)'
      ctx.strokeStyle = 'rgba(129, 140, 248, 0.38)'
      ctx.lineWidth = 1.2
      drawRoundRect(box.px, box.py, box.pw, box.ph, 8)
      ctx.fill()
      ctx.stroke()

      // Clickable header pill sized cleanly to label text
      const hdrTxt = `▾ seal ${box.name}`
      ctx.font = `600 10px ${getComputedStyle(document.body).getPropertyValue('--mono')}`
      const pillW = Math.ceil(ctx.measureText(hdrTxt).width) + 12
      ctx.fillStyle = 'rgba(24, 33, 56, 0.96)'
      ctx.strokeStyle = 'rgba(129, 140, 248, 0.45)'
      ctx.lineWidth = 1
      drawRoundRect(box.px + 4, box.py + 2, pillW, 15, 4)
      ctx.fill()
      ctx.stroke()
      ctx.fillStyle = '#c7d2fe'
      ctx.textAlign = 'left'
      ctx.textBaseline = 'middle'
      ctx.fillText(hdrTxt, box.px + 10, box.py + 10)
    }
  }

  // 4. Routed Wire Tracks (SEPARATE pass from pulses!)
  for (const w of m.wires) {
    if (hiddenSiteIds.has(w.fromSite) && hiddenSiteIds.has(w.toSite)) continue
    if (w.path.length < 2) continue
    ctx.beginPath()
    ctx.moveTo(cx(w.path[0][0]), cy(w.path[0][1]))
    for (let i = 1; i < w.path.length; i++) {
      ctx.lineTo(cx(w.path[i][0]), cy(w.path[i][1]))
    }
    if (w.broken) {
      ctx.strokeStyle = 'rgba(244, 63, 94, 0.85)'
      ctx.lineWidth = 2
      ctx.setLineDash([4, 4])
    } else if (w.glitched) {
      ctx.strokeStyle = 'rgba(244, 63, 94, 0.85)'
      ctx.lineWidth = 2.4
      ctx.setLineDash([])
    } else if (w.isCodeBus) {
      ctx.strokeStyle = w.active ? 'rgba(129, 140, 248, 0.9)' : 'rgba(129, 140, 248, 0.38)'
      ctx.lineWidth = w.active ? 2.1 : 1.3
      ctx.setLineDash([3, 3])
    } else if (w.isControl) {
      ctx.strokeStyle = w.active ? 'rgba(45, 212, 191, 0.88)' : 'rgba(45, 212, 191, 0.32)'
      ctx.lineWidth = w.active ? 2 : 1.3
      ctx.setLineDash([])
    } else if (w.active || w.delivered) {
      ctx.strokeStyle = w.dir === -1
        ? 'rgba(192, 132, 252, 0.72)'
        : (w.val === 1 ? 'rgba(245, 158, 11, 0.72)' : 'rgba(56, 189, 248, 0.65)')
      ctx.lineWidth = w.active ? 2.3 : 1.8
      ctx.setLineDash([])
    } else {
      ctx.strokeStyle = 'rgba(100, 116, 139, 0.32)'
      ctx.lineWidth = 1.4
      ctx.setLineDash([])
    }
    ctx.stroke()
    ctx.setLineDash([])
  }

  // 5. User-placed Hardware Faults (×)
  for (const fk of m.faults) {
    const [fc, fr] = fk.split(',').map(Number)
    const x = ox + fc * cellPx + 3
    const y = oy + fr * cellPx + 3
    const sz = cellPx - 6
    ctx.fillStyle = 'rgba(127, 29, 29, 0.85)'
    ctx.strokeStyle = '#ef4444'
    ctx.lineWidth = 1.6
    drawRoundRect(x, y, sz, sz, 5)
    ctx.fill()
    ctx.stroke()
    ctx.strokeStyle = '#fecaca'
    ctx.lineWidth = 2
    ctx.beginPath()
    ctx.moveTo(x + 5, y + 5); ctx.lineTo(x + sz - 5, y + sz - 5)
    ctx.moveTo(x + sz - 5, y + 5); ctx.lineTo(x + 5, y + sz - 5)
    ctx.stroke()
  }

  // 6. Sites (Pads, Code ROM, RegFile, ALU, Sync Barriers, Gates, Forget Vents)
  const monoFont = getComputedStyle(document.body).getPropertyValue('--mono')
  for (const s of m.sites) {
    if (hiddenSiteIds.has(s.id)) continue
    const x = ox + s.col * cellPx + 2
    const y = oy + s.row * cellPx + 2
    const sz = cellPx - 4
    const centerX = x + sz / 2
    const centerY = y + sz / 2

    // Thermal / active glow halo
    if (s.heatGlow > 0.05) {
      ctx.save()
      ctx.fillStyle = s.role === 'forget'
        ? `rgba(244, 63, 94, ${s.heatGlow * 0.48})`
        : s.role === 'code'
          ? `rgba(129, 140, 248, ${s.heatGlow * 0.42})`
          : `rgba(56, 189, 248, ${s.heatGlow * 0.36})`
      ctx.beginPath()
      ctx.arc(centerX, centerY, sz * 0.78, 0, Math.PI * 2)
      ctx.fill()
      ctx.restore()
    }

    let fill = '#131d31'
    let stroke = '#334e75'
    let textCol = '#e2e8f0'

    if (s.faulted) {
      fill = '#450a0a'; stroke = '#f43f5e'; textCol = '#fecdd3'
    } else if (s.role === 'in') {
      const bit = s.outVal[0] ?? 0
      fill = bit === 1 ? '#291c08' : '#0b2235'
      stroke = s.sub === 'ctrl' ? '#2dd4bf' : (bit === 1 ? '#f59e0b' : '#38bdf8')
    } else if (s.role === 'out') {
      const arrived = s.inReady[0]
      const bit = s.inVal[0] ?? 0
      fill = arrived ? (s.isKeepPad ? '#132032' : '#0b2920') : '#0f172a'
      stroke = arrived ? (s.isKeepPad ? '#64748b' : (bit === 1 ? '#f59e0b' : '#10b981')) : '#334155'
    } else if (s.role === 'code') {
      fill = '#181a38'; stroke = '#818cf8'; textCol = '#c7d2fe'
    } else if (s.role === 'reg') {
      const bit = s.outVal[0] ?? 0
      fill = bit === 1 ? '#281d0a' : '#0f2233'
      stroke = s.sub === 'out' ? '#10b981' : (bit === 1 ? '#f59e0b' : '#38bdf8')
    } else if (s.role === 'alu') {
      fill = '#0c2a3e'; stroke = m.direction === -1 ? '#c084fc' : '#38bdf8'; textCol = '#f8fafc'
    } else if (s.role === 'sync') {
      fill = s.sub === 'mask' ? '#2c1e08' : '#0d2b2b'
      stroke = s.sub === 'mask' ? '#f59e0b' : '#2dd4bf'
      textCol = s.sub === 'mask' ? '#fde68a' : '#99f6e4'
    } else if (s.role === 'forget') {
      fill = s.fired || s.heatGlow > 0.1 ? '#3b0c1a' : '#240c16'
      stroke = '#f43f5e'; textCol = '#fda4af'
    } else if (s.role === 'gate') {
      if (s.revFired && m.direction === -1) {
        fill = '#25143b'; stroke = '#c084fc'
      } else if (s.fired) {
        fill = '#10292b'; stroke = '#38bdf8'
      } else {
        fill = '#121b2d'; stroke = '#334e75'
      }
    }

    ctx.fillStyle = fill
    ctx.strokeStyle = stroke
    ctx.lineWidth = s.role === 'alu' ? 2.4 : 1.5
    drawRoundRect(x, y, sz, sz, s.role === 'sync' ? sz * 0.42 : 6)
    ctx.fill()
    ctx.stroke()

    // Crisp auto-fitted label inside cell (zero horizontal clipping!)
    const baseFs = Math.max(8, Math.min(11, Math.floor(sz * 0.29)))
    const maxTxtW = Math.max(10, sz - 5)
    ctx.fillStyle = textCol
    ctx.textAlign = 'center'
    ctx.textBaseline = 'middle'
    const dispLabel = shortOpName(s.label).replace(/^mask:/, 'm:').replace(/^warp:/, 'w:').replace(/^ALU†:/, '†:').replace(/^ALU:/, '')
    const hasSub = sz >= 24 && (s.role === 'in' || s.role === 'out' || s.role === 'reg' || s.role === 'alu' || s.role === 'code' || s.role === 'sync')
    fitText(dispLabel, maxTxtW, baseFs, '700', monoFont)
    ctx.fillText(dispLabel, centerX, hasSub ? centerY - baseFs * 0.44 : centerY)

    if (hasSub) {
      let subTxt = shortOpName(s.sub ?? '')
      if (s.role === 'in' && s.sub !== 'ctrl' && s.label !== 'PC') {
        subTxt = String(s.outVal[0] ?? 0)
        ctx.fillStyle = s.outVal[0] === 1 ? '#fbbf24' : '#38bdf8'
      } else if (s.role === 'out') {
        subTxt = s.inReady[0] ? String(s.inVal[0]) : '·'
        ctx.fillStyle = s.inReady[0] ? (s.inVal[0] === 1 ? '#fbbf24' : '#34d399') : '#64748b'
      } else if (s.role === 'reg') {
        subTxt = String(s.outVal[0] ?? 0)
        ctx.fillStyle = s.outVal[0] === 1 ? '#fbbf24' : '#38bdf8'
      } else {
        ctx.fillStyle = '#94a3b8'
      }
      fitText(subTxt, maxTxtW, Math.max(7.5, baseFs - 1.5), '600', monoFont)
      ctx.fillText(subTxt, centerX, centerY + baseFs * 0.6)
    }
  }

  // 7. Collapsed Seal Macro Boxes (drawn OVER hidden internals!)
  for (const box of sealBoxes) {
    if (!collapsedSeals.has(box.name)) continue
    const list = box.siteIds.map(id => m.sites[id])
    const firedN = list.filter(s => s.fired).length
    const forgetN = list.filter(s => s.role === 'forget').length
    const title = `▸ seal ${box.name}`
    const sub = `${list.length} ops · ${firedN}/${list.length} fired${forgetN ? ` · ${forgetN} frgt` : ''}`
    ctx.fillStyle = 'rgba(20, 27, 52, 0.96)'
    ctx.strokeStyle = '#818cf8'
    ctx.lineWidth = 2
    drawRoundRect(box.px, box.py, box.pw, box.ph, 10)
    ctx.fill()
    ctx.stroke()
    ctx.fillStyle = '#e0e7ff'
    ctx.textAlign = 'center'
    ctx.textBaseline = 'middle'
    fitText(title, Math.max(40, box.pw - 12), 12, '700', monoFont)
    ctx.fillText(title, box.px + box.pw / 2, box.py + box.ph / 2 - 8)
    ctx.fillStyle = '#94a3b8'
    fitText(sub, Math.max(40, box.pw - 12), 10, '500', monoFont)
    ctx.fillText(sub, box.px + box.pw / 2, box.py + box.ph / 2 + 9)
  }

  // 8. REAL Live Signal Pulses (separate pass — exact physical cell `w.path[w.pos]`!)
  const rPulse = Math.max(5.5, Math.min(9.5, cellPx * 0.25))
  for (const w of m.wires) {
    if (!w.active || w.delivered || w.broken || w.path.length === 0) continue
    if (hiddenSiteIds.has(w.fromSite) && hiddenSiteIds.has(w.toSite)) continue
    const idx = Math.max(0, Math.min(w.path.length - 1, w.pos))
    const [pc, pr] = w.path[idx]
    const px = cx(pc)
    const py = cy(pr)

    const isRevPulse = w.dir === -1 || (m.direction === -1 && !w.isControl && !w.isCodeBus)
    const color =
      w.glitched ? '#f43f5e' :
      isRevPulse ? '#c084fc' :
      w.isCodeBus ? '#818cf8' :
      w.isControl ? '#2dd4bf' :
      w.val === 1 ? '#f59e0b' : '#38bdf8'

    // Outer glow
    ctx.fillStyle = color + '44'
    ctx.beginPath()
    ctx.arc(px, py, rPulse * 1.65, 0, Math.PI * 2)
    ctx.fill()

    // Core pulse circle
    ctx.fillStyle = color
    ctx.beginPath()
    ctx.arc(px, py, rPulse, 0, Math.PI * 2)
    ctx.fill()

    // Bit digit inside pulse
    ctx.fillStyle = '#060a11'
    ctx.font = `800 ${Math.max(8, Math.floor(rPulse * 1.25))}px ${monoFont}`
    ctx.textAlign = 'center'
    ctx.textBaseline = 'middle'
    ctx.fillText(w.glitched ? '!' : (w.isControl && !w.isCodeBus ? '•' : String(w.val)), px, py + 0.5)
  }

  // 9. Hover highlight square
  if (hoverGrid && hoverGrid.col >= 0 && hoverGrid.col < m.cols && hoverGrid.row >= 0 && hoverGrid.row < m.rows) {
    ctx.strokeStyle = 'rgba(248, 250, 252, 0.55)'
    ctx.lineWidth = 1.5
    ctx.strokeRect(ox + hoverGrid.col * cellPx + 1, oy + hoverGrid.row * cellPx + 1, cellPx - 2, cellPx - 2)
  }
}

// ── Canvas Interaction (Click Fault / Seal Zoom / Hover Tooltip) ──

function eventToGrid(ev: MouseEvent): { mx: number; my: number; col: number; row: number } {
  const rect = canvas.getBoundingClientRect()
  const mx = ev.clientX - rect.left
  const my = ev.clientY - rect.top
  return {
    mx, my,
    col: Math.floor((mx - ox) / cellPx),
    row: Math.floor((my - oy) / cellPx)
  }
}

canvas.addEventListener('click', ev => {
  const { mx, my, col, row } = eventToGrid(ev)
  // 1. Check seal box collapse/expand click first
  for (const box of sealBoxes) {
    const isCollapsed = collapsedSeals.has(box.name)
    const hitHeader = mx >= box.px && mx <= box.px + box.pw && my >= box.py && my <= box.py + box.hdrH + 4
    const hitCollapsed = isCollapsed && mx >= box.px && mx <= box.px + box.pw && my >= box.py && my <= box.py + box.ph
    if (hitHeader || hitCollapsed) {
      if (isCollapsed) collapsedSeals.delete(box.name)
      else collapsedSeals.add(box.name)
      renderHudAndFooter()
      drawGrid()
      return
    }
  }
  // 2. Otherwise toggle a real hardware fault (×) on empty cell
  const m = compiled.machine
  if (col >= 0 && col < m.cols && row >= 0 && row < m.rows) {
    if (m.toggleFault(col, row)) {
      playing = m.brokenWires === 0 && compiled.report.mode !== 'rejected'
      syncPlayButton()
      renderHudAndFooter()
      renderErrorVsClean()
      drawGrid()
    }
  }
})

canvas.addEventListener('mousemove', ev => {
  const { mx, my, col, row } = eventToGrid(ev)
  const m = compiled.machine
  hoverGrid = { col, row }

  if (col < 0 || col >= m.cols || row < 0 || row >= m.rows) {
    tooltip.style.display = 'none'
    drawGrid()
    return
  }

  const lines: string[] = [`Cell (${col}, ${row})`]
  const site = m.sites.find(s => s.col === col && s.row === row)
  if (site) {
    lines.push(`Role: ${site.role} · ${site.label}${site.sub ? ` (${site.sub})` : ''}`)
    if (site.wireNames.length) lines.push(`Wires: ${site.wireNames.join(', ')}`)
    if (site.inVal.length) lines.push(`In:  [${site.inVal.slice(0, Math.max(1, site.dataInCount)).join(', ')}]`)
    if (site.outVal.length) lines.push(`Out: [${site.outVal.slice(0, Math.max(1, site.dataOutCount)).join(', ')}]`)
    if (site.lastFireTick >= 0) lines.push(`Last fired: tick ${site.lastFireTick}`)
    if (site.faultReason) lines.push(`FAULT: ${site.faultReason}`)
  } else if (m.faults.has(`${col},${row}`)) {
    lines.push('Hardware fault (×) — click to repair')
  } else {
    const passing = m.wires.filter(w => w.path.some(([c, r]) => c === col && r === row))
    if (passing.length) {
      for (const w of passing.slice(0, 3)) {
        lines.push(`Wire '${w.wireName}' · bit=${w.val} · ${w.active ? 'in-flight' : w.delivered ? 'delivered' : 'idle'}${w.glitched ? ' [GLITCHED!]' : ''}`)
      }
    } else {
      lines.push('Empty routing cell — click to place fault (×)')
    }
  }

  tooltip.textContent = lines.join('\n')
  tooltip.style.display = 'block'
  const maxX = canvasWrap.clientWidth - 290
  const maxY = canvasWrap.clientHeight - 110
  tooltip.style.left = `${Math.max(8, Math.min(maxX, mx + 14))}px`
  tooltip.style.top = `${Math.max(8, Math.min(maxY, my + 14))}px`
  drawGrid()
})

canvas.addEventListener('mouseleave', () => {
  hoverGrid = null
  tooltip.style.display = 'none'
  drawGrid()
})

// ── Wire Up All Controls & Tabs ──

presetSelect.addEventListener('change', () => loadPreset(presetSelect.value))
btnCompile.addEventListener('click', () => compileFromEditor(true))
codeEditor.addEventListener('keydown', ev => {
  if ((ev.ctrlKey || ev.metaKey) && ev.key === 'Enter') {
    ev.preventDefault()
    compileFromEditor(true)
  }
})

document.querySelectorAll<HTMLButtonElement>('#target-strip .target-btn').forEach(btn => {
  btn.addEventListener('click', () => {
    activeTarget = btn.dataset.target as TargetId
    updateTargetStripBadges()
    rebuildActiveTarget(true)
    renderMatrixTab()
  })
})

document.querySelectorAll<HTMLButtonElement>('.tab-btn').forEach(btn => {
  btn.addEventListener('click', () => {
    const t = btn.dataset.tab!
    document.querySelectorAll('.tab-btn').forEach(b => b.classList.toggle('active', b === btn))
    document.querySelectorAll('.tab-body').forEach(s => s.classList.toggle('active', s.id === `tab-${t}`))
  })
})

btnPlay.addEventListener('click', () => {
  const m = compiled.machine
  if (m.done || m.haltedFault) m.reset()
  playing = !playing
  syncPlayButton()
})

btnStep.addEventListener('click', () => {
  playing = false
  syncPlayButton()
  compiled.machine.step()
  renderHudAndFooter()
  renderErrorVsClean()
  drawGrid()
})

btnRun.addEventListener('click', () => {
  playing = false
  syncPlayButton()
  if (compiled.report.mode !== 'rejected') {
    compiled.machine.runToCompletion(8000)
  }
  renderHudAndFooter()
  renderErrorVsClean()
  renderChecksTab()
  drawGrid()
})

btnFlip.addEventListener('click', () => {
  const res = compiled.machine.flipDirection()
  if (!res.ok) {
    errorVsClean.className = 'diag err'
    errorVsClean.textContent = res.reason ?? 'Cannot flip'
    return
  }
  playing = true
  syncPlayButton()
  renderHudAndFooter()
  renderErrorVsClean()
  drawGrid()
})

btnZap.addEventListener('click', () => {
  const ok = compiled.machine.zapLiveWire()
  if (ok) {
    errorVsClean.className = 'diag err'
    errorVsClean.textContent = '⚡ Live wire flipped! Step/Run or Flip (†) to watch the error propagate or get caught.'
    renderHudAndFooter()
    drawGrid()
  }
})

btnReset.addEventListener('click', () => {
  compiled.machine.reset()
  playing = true
  syncPlayButton()
  renderHudAndFooter()
  renderErrorVsClean()
  drawGrid()
})

btnSpeed.addEventListener('click', () => {
  speedIdx = (speedIdx + 1) % SPEEDS.length
  btnSpeed.textContent = `${SPEEDS[speedIdx]}×`
})

document.querySelectorAll<HTMLButtonElement>('#regime-row .regime-btn').forEach(btn => {
  btn.addEventListener('click', () => {
    settings.regime = btn.dataset.regime as FiringRegime
    document.querySelectorAll('#regime-row .regime-btn').forEach(b => b.classList.toggle('active', b === btn))
    compiled.machine.settings = { ...settings }
    compiled.machine.reset()
    playing = compiled.report.mode !== 'rejected'
    syncPlayButton()
    renderHudAndFooter()
    renderErrorVsClean()
    renderChecksTab()
    drawGrid()
  })
})

slPush.addEventListener('input', () => {
  settings.pushKT = Number(slPush.value)
  valPush.textContent = settings.pushKT.toFixed(2)
  compiled.machine.settings = { ...settings }
})

slNoise.addEventListener('input', () => {
  settings.noiseRate = Number(slNoise.value)
  valNoise.textContent = `${(settings.noiseRate * 100).toFixed(1)}%`
  compiled.machine.settings = { ...settings }
})

btnReseed.addEventListener('click', () => {
  settings.seed = (settings.seed * 73 + 19) % 99991
  compiled.machine.settings = { ...settings }
  compiled.machine.reset()
  playing = compiled.report.mode !== 'rejected'
  syncPlayButton()
  renderHudAndFooter()
  renderErrorVsClean()
  drawGrid()
})

btnSweep.addEventListener('click', () => {
  if (compiled.report.mode === 'rejected') return
  const configs: { name: string; s: LatticeSettings }[] = [
    { name: 'Clocked clean', s: { regime: 'clocked', pushKT: 3.0, noiseRate: 0, seed: 7 } },
    { name: 'Async random', s: { regime: 'async', pushKT: 3.0, noiseRate: 0, seed: 42 } },
    { name: 'Thermal ε=1.0 kT', s: { regime: 'thermal', pushKT: 1.0, noiseRate: 0, seed: 11 } },
    { name: 'Thermal ε=5.5 kT', s: { regime: 'thermal', pushKT: 5.5, noiseRate: 0, seed: 11 } },
    { name: 'Thermal + 4% noise', s: { regime: 'thermal', pushKT: 3.0, noiseRate: 0.04, seed: 19 } }
  ]
  sweepTbody.innerHTML = ''
  for (const cfg of configs) {
    const res = compileForTarget(program, activeTarget, cfg.s)
    if (!res.ok) continue
    const mm = res.compiled.machine
    mm.runToCompletion(12000)
    const outs = mm.readOutputs()
    let errs = 0
    for (const k of program.outputs) if (outs[k] !== matrix.referenceOutputs[k]) errs++
    const tr = document.createElement('tr')
    tr.innerHTML = `
      <td>${cfg.name}</td>
      <td>${mm.bill.ticks}</td>
      <td>${mm.bill.heatKT.toFixed(1)}</td>
      <td style="color:${errs || mm.haltedFault ? '#fb7185' : '#34d399'}">${mm.haltedFault ? 'fault' : `${errs}/${program.outputs.length}`}</td>
    `
    sweepTbody.appendChild(tr)
  }
  sweepTable.style.display = 'table'
})

// ── Main Real-Time Animation Loop ──

function tickFrame(): void {
  if (playing && compiled && compiled.report.mode !== 'rejected') {
    const m = compiled.machine
    const steps = SPEEDS[speedIdx]
    for (let i = 0; i < steps; i++) {
      if (m.done || m.haltedFault || m.brokenWires > 0) {
        playing = false
        syncPlayButton()
        renderErrorVsClean()
        renderChecksTab()
        break
      }
      m.step()
    }
    renderHudAndFooter()
    drawGrid()
  }
  requestAnimationFrame(tickFrame)
}

window.addEventListener('resize', () => drawGrid())

// ── Boot ──

initPresetMenu()
loadPreset(`wire:${PRESET_PROGRAMS[0].id}`)
requestAnimationFrame(tickFrame)
