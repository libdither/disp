<script lang="ts">
  /// Cross-compiler benchmark suite viewer for `/status` (lazy-loaded with `bench-suite.json`).
  import Evidence from './Evidence.svelte'

  export interface SuiteBackendMeta {
    id: string
    lang: string
    backend: string
    label: string
    langLabel: string
    safetyTier: number | null
    runtimeKind: string
  }

  export interface SuiteParetoPoint {
    id: string
    lang: string
    backend: string
    label: string
    mode: 'opt' | 'dev'
    safetyTier: number | null
    nTasks: number
    verifiedTasks: number
    geomeanRatio: number
    medianCompileMs: number | null
    medianRssMb: number | null
    isParetoOptimal: boolean
  }

  export interface SuiteMatrixCell {
    ms: number
    ratio: number | null
    ratioCi95: [number, number] | null
    pairedBaselineMs: number | null
    compileMs: number | null
    rssMb: number | null
    jitSteadyMs: number | null
    jitClass: string | null
  }

  export interface SuiteMatrixRow {
    task: string
    name: string
    category: string
    gccMs: number | null
    cells: Record<string, SuiteMatrixCell>
  }

  export interface SuitePmuRow {
    task: string
    gccMs: number
    dispMs: number
    timeRatio: number
    insRatio: number | null
    gccCycM: number | null
    dispCycM: number | null
    gccIpc: number | null
    dispIpc: number | null
    gccLlcMpki: number | null
    dispLlcMpki: number | null
    dispBrMissPct: number | null
    dispRssMb: number | null
    dispPmuCoverage: number | null
    gccPmuCoverage: number | null
    pmuCoverage: number | null
    pmuReliable: boolean
    dominantSource: string | null
  }

  export interface SuiteMachineCard {
    machine: string
    arch: string
    cpuModel: string
    envClass: string
    aaHalfWidthPct: number | null
    noiseVerdict: string
    intraCvPct: number | null
    pmuHwOk: boolean | null
    pmuMultiplexed: boolean
    pmuReason: string | null
    ghzCvPct: number | null
    topFlags: { flag: string; count: number }[]
    campaigns: number
    trials: number
  }

  export interface SuiteRankCorr {
    a: string
    b: string
    nShared: number | null
    spearmanRho: number | null
    kendallTau: number | null
  }

  export interface SuiteScaleEntry {
    coldMs: number | null
    incrUnchangedMs: number | null
    incrLeafMs: number | null
    incrSharedMs: number | null
    n?: number | null
  }

  export interface SuiteScaleRow {
    label: string
    lang: string
    backend: string
    profile: string
    sizes: Record<string, SuiteScaleEntry>
  }

  export interface SuiteScaleBlock {
    sizes: number[]
    minTrials?: number | null
    metric?: 'cpu_ms' | 'wall_ms'
    rows: SuiteScaleRow[]
  }

  export interface BenchSuiteStatusPayload {
    schema: 'bench-suite-status-v1'
    workload: string
    generatedAt: string
    latestRecordedAt?: string
    gitRev: string
    totalTrials: number
    nMachines: number
    nCampaigns: number
    primaryMachine: string
    coverage: {
      tasks: { id: string; name: string; category: string; kind: string }[]
      backends: SuiteBackendMeta[]
      tracks: string[]
      profiles: string[]
      scaleSizes: number[]
      propertiesMeasured: string[]
    }
    machineScorecard: SuiteMachineCard[]
    rankCorrelations: SuiteRankCorr[]
    pareto: SuiteParetoPoint[]
    runtimeMatrix: SuiteMatrixRow[]
    pmuDispVsGcc: SuitePmuRow[]
    crossArch: {
      machines: string[]
      rows: { task: string; ratios: Record<string, number> }[]
    }
    scaleFuncs: SuiteScaleBlock
    scaleGenerics?: SuiteScaleBlock
    scaleTypes?: SuiteScaleBlock
  }

  interface Props {
    suite: BenchSuiteStatusPayload
  }

  let { suite }: Props = $props()

  type SubTab = 'pareto' | 'pmu' | 'arch' | 'scale' | 'coverage'
  type ScaleSuiteId = 'scaleFuncs' | 'scaleGenerics' | 'scaleTypes'
  let subTab = $state<SubTab>('pareto')
  let scaleSuiteId = $state<ScaleSuiteId>('scaleFuncs')
  let hoveredPareto = $state<SuiteParetoPoint | null>(null)
  let hoveredMatrix = $state<{ task: string; backend: string; cell: SuiteMatrixCell } | null>(null)

  const REPO = 'https://github.com/libdither/disp/blob/main'
  const revRepo = $derived(suite.gitRev ? `https://github.com/libdither/disp/blob/${suite.gitRev}` : REPO)

  const BACKEND_COLOR: Record<string, string> = {
    disp: 'var(--ok)',
    gcc: 'var(--accent)',
    clang: 'var(--accent-2, #38bdf8)',
    tcc: '#2dd4bf',
    rustc: '#f97316',
    zig: 'var(--warn)',
    ldc2: '#a78bfa',
    dmd: '#c084fc',
    go: '#06b6d4',
    ocamlopt: '#ec4899',
    ocamlc: '#f472b6',
    lean: '#e11d48',
    node: 'var(--fg-muted)',
  }

  function fmtMs(ms: number | null | undefined): string {
    if (ms == null) return '—'
    if (ms >= 1000) return `${(ms / 1000).toFixed(2)} s`
    if (ms >= 10) return `${ms.toFixed(1)} ms`
    return `${ms.toFixed(2)} ms`
  }

  function ratioTone(r: number | null): string {
    if (r == null) return ''
    if (r < 0.95) return 'tone-fast'
    if (r <= 1.35) return 'tone-par'
    if (r <= 3.5) return 'tone-mid'
    return 'tone-slow'
  }

  // Log-log Pareto chart geometry
  const PW = 720
  const PH = 250
  const PAD = { l: 54, r: 26, t: 18, b: 36 }
  const paretoPts = $derived(
    suite.pareto
      .filter(p => p.medianCompileMs != null && p.medianCompileMs > 0)
      .slice()
      .sort((a, b) => (a.mode === b.mode ? 0 : a.mode === 'dev' ? -1 : 1)),
  )
  const paretoBounds = $derived.by(() => {
    const xs = paretoPts.map(p => p.medianCompileMs!)
    const ys = paretoPts.map(p => p.geomeanRatio)
    const xMin = Math.log10(Math.max(4, Math.min(...xs, 8) * 0.65))
    const xMax = Math.log10(Math.max(...xs, 15000) * 1.65)
    const yMin = Math.log10(Math.min(...ys, 0.8) * 0.85)
    const yMax = Math.log10(Math.max(...ys, 4.0) * 1.28)
    return { xMin, xMax, yMin, yMax }
  })

  function px(v: number): number {
    const { xMin, xMax } = paretoBounds
    return PAD.l + ((Math.log10(Math.max(1, v)) - xMin) / Math.max(0.1, xMax - xMin)) * (PW - PAD.l - PAD.r)
  }
  function py(v: number): number {
    const { yMin, yMax } = paretoBounds
    return PAD.t + (1 - (Math.log10(Math.max(0.1, v)) - yMin) / Math.max(0.1, yMax - yMin)) * (PH - PAD.t - PAD.b)
  }

  const frontierPath = $derived.by(() => {
    const f = paretoPts.filter(p => p.isParetoOptimal).sort((a, b) => a.medianCompileMs! - b.medianCompileMs!)
    return f.map((p, i) => `${i === 0 ? 'M' : 'L'}${px(p.medianCompileMs!).toFixed(1)},${py(p.geomeanRatio).toFixed(1)}`).join(' ')
  })

  const devOptPairs = $derived.by(() => {
    const byId = new Map(paretoPts.map(p => [p.id, p]))
    const pairs: { bk: string; dev: SuiteParetoPoint; opt: SuiteParetoPoint }[] = []
    for (const bm of suite.coverage.backends) {
      const d = byId.get(`${bm.id}:dev`)
      const o = byId.get(`${bm.id}:opt`)
      if (d && o) pairs.push({ bk: bm.id, dev: d, opt: o })
    }
    return pairs
  })

  const LABEL_OFFSETS: Record<string, [number, number, 'start' | 'middle' | 'end']> = {
    'tcc:opt': [0, -11, 'middle'],
    'gcc:opt': [-9, 13, 'end'],
    'gcc:dev': [-8, -7, 'end'],
    'clang:opt': [9, 13, 'start'],
    'rustc:opt': [8, 4, 'start'],
    'rustc:dev': [-8, -8, 'end'],
    'dmd:opt': [-8, 13, 'end'],
    'ldc2:opt': [8, 4, 'start'],
    'zig:opt': [-8, -9, 'end'],
    'zig:dev': [0, -10, 'middle'],
    'go:opt': [9, -3, 'start'],
    'ocamlopt:opt': [-9, -8, 'end'],
    'ocamlc:opt': [8, 4, 'start'],
    'lean:opt': [8, -7, 'start'],
    'disp:opt': [-9, 13, 'end'],
  }

  const MATRIX_SHORT_LABEL: Record<string, string> = {
    ocamlopt: 'OCaml',
    ocamlc: 'OCaml-bc',
    disp: 'Disp',
    node: 'Node',
    lean: 'Lean 4',
    rustc: 'Rust',
  }

  interface ScaleSuiteView {
    id: ScaleSuiteId
    taskId: string
    label: string
    desc: string
    data: SuiteScaleBlock
  }

  function handleScaleTabKeydown(ev: KeyboardEvent, idx: number) {
    if (!['ArrowLeft', 'ArrowRight', 'Home', 'End'].includes(ev.key)) return
    ev.preventDefault()
    const n = scaleSuites.length
    const nextIdx =
      ev.key === 'Home' ? 0 :
      ev.key === 'End' ? n - 1 :
      ev.key === 'ArrowRight' ? (idx + 1) % n :
      (idx - 1 + n) % n
    const nextSuite = scaleSuites[nextIdx]
    scaleSuiteId = nextSuite.id
    const btn = document.getElementById(`scale-tab-${nextSuite.id}`)
    btn?.focus()
  }

  const scaleSuites = $derived.by((): ScaleSuiteView[] => {
    const out: ScaleSuiteView[] = [
      {
        id: 'scaleFuncs',
        taskId: 'scale_funcs',
        label: 'Functions',
        desc: 'chained functions across 4 modules defeating DCE',
        data: suite.scaleFuncs,
      },
    ]
    if (suite.scaleGenerics && suite.scaleGenerics.rows.length > 0) {
      out.push({
        id: 'scaleGenerics',
        taskId: 'scale_generics',
        label: 'Generics',
        desc: 'parametric monomorphization / functors / typeclass specialization',
        data: suite.scaleGenerics,
      })
    }
    if (suite.scaleTypes && suite.scaleTypes.rows.length > 0) {
      out.push({
        id: 'scaleTypes',
        taskId: 'scale_types',
        label: 'Nominal Types + T4 Proofs',
        desc: 'chained nominal wrapper types plus kernel-checked proof leaves on T4 Disp & Lean 4',
        data: suite.scaleTypes,
      })
    }
    return out
  })

  const activeScale = $derived(scaleSuites.find(s => s.id === scaleSuiteId) ?? scaleSuites[0])

  const scaleMaxMs = $derived.by(() => {
    let mx = 100
    for (const r of activeScale.data.rows) {
      for (const e of Object.values(r.sizes)) {
        for (const v of [e.coldMs, e.incrLeafMs, e.incrUnchangedMs, e.incrSharedMs]) {
          if (v != null && v > mx) mx = v
        }
      }
    }
    return mx
  })

  const hasMultiplexedPmu = $derived(suite.pmuDispVsGcc.some(r => r.pmuCoverage != null && !r.pmuReliable))
  const hasUnavailablePmu = $derived(suite.pmuDispVsGcc.some(r => r.pmuCoverage == null))
  const hasJitBackends = $derived(suite.coverage.backends.some(b => b.runtimeKind === 'jit'))
  const dispOptPoint = $derived(suite.pareto.find(p => p.id === 'disp:opt') ?? null)
  const primaryCard = $derived(suite.machineScorecard.find(m => m.machine === suite.primaryMachine) ?? null)

  function fmtJitNote(cell: SuiteMatrixCell): string | null {
    if (cell.jitSteadyMs == null && !cell.jitClass) return null
    if (cell.jitClass === 'steady-state' && cell.jitSteadyMs != null) return `JIT steady ${fmtMs(cell.jitSteadyMs)}`
    if (cell.jitClass) {
      return `V8 JIT (${cell.jitClass}${cell.jitSteadyMs != null ? `: ${fmtMs(cell.jitSteadyMs)}` : ''})`
    }
    return null
  }

  function barPct(ms: number | null): number {
    if (ms == null || ms <= 0) return 0
    const lo = Math.log10(4)
    const hi = Math.log10(Math.max(100, scaleMaxMs * 1.2))
    return Math.max(3, Math.min(100, ((Math.log10(Math.max(4, ms)) - lo) / (hi - lo)) * 100))
  }
</script>

<div class="suite-root">
  <div class="sub-head">
    <span class="run-heading">
      <Evidence kind="Direct" />
      <strong>Cross-Compiler Suite</strong>
      <span class="mono muted">
        · {suite.workload} · {suite.totalTrials.toLocaleString()} trials · {suite.coverage.tasks.length} tasks · {suite.coverage.backends.length} backends · {suite.nMachines} hosts · {suite.generatedAt.slice(0, 10)}
      </span>
    </span>
    <span class="run-links">
      <a class="ext-link" href={`${revRepo}/bench/suite/README.md`} target="_blank" rel="noreferrer">Suite docs ↗</a>
      <a class="ext-link" href={`${revRepo}/bench/suite/SCHEMA.md`} target="_blank" rel="noreferrer">Schema ↗</a>
    </span>
  </div>

  <div class="sub-tabs mono" role="tablist" aria-label="Cross-compiler suite sections">
    <button type="button" id="stab-pareto" role="tab" aria-controls="panel-pareto" aria-selected={subTab === 'pareto'} class="stab" class:active={subTab === 'pareto'} onclick={() => (subTab = 'pareto')}>
      Pareto &amp; Matrix ({suite.runtimeMatrix.length})
    </button>
    <button type="button" id="stab-pmu" role="tab" aria-controls="panel-pmu" aria-selected={subTab === 'pmu'} class="stab" class:active={subTab === 'pmu'} onclick={() => (subTab = 'pmu')}>
      Hardware PMU ({suite.pmuDispVsGcc.length})
    </button>
    <button type="button" id="stab-arch" role="tab" aria-controls="panel-arch" aria-selected={subTab === 'arch'} class="stab" class:active={subTab === 'arch'} onclick={() => (subTab = 'arch')}>
      Cross-Arch &amp; Noise ({suite.nMachines})
    </button>
    <button type="button" id="stab-scale" role="tab" aria-controls="panel-scale" aria-selected={subTab === 'scale'} class="stab" class:active={subTab === 'scale'} onclick={() => (subTab = 'scale')}>
      Compile Scaling ({scaleSuites.length > 1 ? `${scaleSuites.length} suites` : suite.scaleFuncs.rows.length})
    </button>
    <button type="button" id="stab-coverage" role="tab" aria-controls="panel-coverage" aria-selected={subTab === 'coverage'} class="stab" class:active={subTab === 'coverage'} onclick={() => (subTab = 'coverage')}>
      Coverage &amp; Metrics
    </button>
  </div>

  {#if subTab === 'pareto'}
    <div id="panel-pareto" role="tabpanel" aria-labelledby="stab-pareto" class="tab-panel">
    <div class="chart-box">
      <div class="chart-head">
        <div>
          <div class="chart-title">Cold Compile Time vs. {suite.runtimeMatrix.length}-Task Geomean Runtime ({suite.primaryMachine}, {suite.workload})</div>
          <div class="chart-sub">
            Same-campaign paired runtime &amp; compile comparisons vs. single-threaded GCC -O2 (1.00×{#if dispOptPoint && dispOptPoint.verifiedTasks > 0}; Disp covers {dispOptPoint.nTasks - dispOptPoint.verifiedTasks} strict-algo + {dispOptPoint.verifiedTasks} verified{/if}). Dashed green curve = full-suite Pareto frontier; hollow rings = dev profiles.{hasJitBackends ? ' Node.js (V8) is JIT-only (no AOT compile time; shown in matrix below).' : ''}
          </div>
        </div>
        {#if hoveredPareto}
          <div class="hover-pill mono">
            <strong>{hoveredPareto.label}</strong>: {hoveredPareto.geomeanRatio.toFixed(2)}× GCC ({hoveredPareto.nTasks} tasks) · compile {fmtMs(hoveredPareto.medianCompileMs)} · RSS {hoveredPareto.medianRssMb ?? '—'} MB
          </div>
        {/if}
      </div>
      {#if paretoPts.length > 0}
        <svg viewBox={`0 0 ${PW} ${PH}`} class="pareto-svg" role="figure" aria-label="Compile time versus runtime Pareto scatter plot">
          {#each [10, 100, 1000, 10000] as xv}
            {@const x = px(xv)}
            {#if x >= PAD.l && x <= PW - PAD.r}
              <line x1={x} y1={PAD.t} x2={x} y2={PH - PAD.b} class="grid-ln" />
              <text x={x} y={PH - PAD.b + 14} text-anchor="middle" class="axis-lbl">{xv >= 1000 ? `${xv / 1000}s` : `${xv}ms`}</text>
            {/if}
          {/each}
          {#each [0.8, 1, 1.5, 2, 3, 5, 10, 20, 30] as yv}
            {@const y = py(yv)}
            {#if y >= PAD.t && y <= PH - PAD.b}
              <line x1={PAD.l} y1={y} x2={PW - PAD.r} y2={y} class="grid-ln" />
              <text x={PAD.l - 7} y={y + 3.5} text-anchor="end" class="axis-lbl">{yv.toFixed(1)}×</text>
            {/if}
          {/each}
          <line x1={PAD.l} y1={py(1)} x2={PW - PAD.r} y2={py(1)} class="ref-ln" />
          <line x1={PAD.l} y1={PAD.t} x2={PAD.l} y2={PH - PAD.b} class="axis-ln" />
          <line x1={PAD.l} y1={PH - PAD.b} x2={PW - PAD.r} y2={PH - PAD.b} class="axis-ln" />
          <text x={(PAD.l + PW - PAD.r) / 2} y={PH - 4} text-anchor="middle" class="axis-lbl">Paired cold compile time (log) — faster iteration ←</text>
          <text transform="rotate(-90)" x={-(PAD.t + PH - PAD.b) / 2} y={13} text-anchor="middle" class="axis-lbl">Geomean runtime / GCC</text>

          {#each devOptPairs as pair (pair.bk)}
            <line
              x1={px(pair.dev.medianCompileMs!)}
              y1={py(pair.dev.geomeanRatio)}
              x2={px(pair.opt.medianCompileMs!)}
              y2={py(pair.opt.geomeanRatio)}
              stroke={BACKEND_COLOR[pair.bk] ?? 'var(--fg-muted)'}
              stroke-opacity="0.35"
              stroke-width="1.4"
              stroke-dasharray="3 2"
            />
          {/each}
          {#if frontierPath}
            <path d={frontierPath} fill="none" stroke="var(--ok)" stroke-width="1.8" stroke-dasharray="5 3" stroke-opacity="0.85" />
          {/if}
          {#each paretoPts as p (p.id)}
            {@const cx = px(p.medianCompileMs!)}
            {@const cy = py(p.geomeanRatio)}
            {@const col = BACKEND_COLOR[p.backend] ?? 'var(--fg-muted)'}
            {@const isOpt = p.mode === 'opt'}
            {@const off = LABEL_OFFSETS[p.id] ?? [8, -6, 'start']}
            <circle
              {cx}
              {cy}
              r={p.backend === 'disp' ? 6.5 : isOpt ? 5 : 4}
              fill={isOpt ? col : 'var(--bg)'}
              stroke={col}
              stroke-width={isOpt ? 1.5 : 2}
              class="pt-dot"
              role="button"
              tabindex="0"
              aria-label={`${p.label}: ${p.geomeanRatio}x GCC (${p.nTasks} tasks), compile ${fmtMs(p.medianCompileMs)}, RSS ${p.medianRssMb ?? '—'} MB`}
              onmouseenter={() => (hoveredPareto = p)}
              onmouseleave={() => (hoveredPareto = null)}
              onfocus={() => (hoveredPareto = p)}
              onblur={() => (hoveredPareto = null)}
              onclick={() => (hoveredPareto = hoveredPareto?.id === p.id ? null : p)}
              onkeydown={e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); hoveredPareto = hoveredPareto?.id === p.id ? null : p } }}
            />
            {#if isOpt || ['gcc', 'zig', 'rustc'].includes(p.backend)}
              <text
                x={cx + off[0]}
                y={cy + off[1]}
                text-anchor={off[2]}
                class="pt-lbl"
                opacity={isOpt ? 1 : 0.72}
              >{p.label}</text>
            {/if}
          {/each}
        </svg>
      {/if}
    </div>

    <div class="matrix-head">
      <span class="chart-title">Per-Task Same-Campaign Paired Ratio Matrix vs. GCC -O2 (opt profiles; hover or focus cell for compile/RSS)</span>
      {#if hoveredMatrix}
        {@const jitNote = fmtJitNote(hoveredMatrix.cell)}
        <span class="hover-pill mono">
          <strong>{hoveredMatrix.task} · {hoveredMatrix.backend}</strong>: {fmtMs(hoveredMatrix.cell.ms)}
          ({hoveredMatrix.cell.ratio?.toFixed(2) ?? '—'}×{#if hoveredMatrix.cell.ratioCi95} [{hoveredMatrix.cell.ratioCi95[0]}–{hoveredMatrix.cell.ratioCi95[1]}×]{/if}{#if hoveredMatrix.cell.pairedBaselineMs != null} vs {fmtMs(hoveredMatrix.cell.pairedBaselineMs)} GCC{/if})
          · compile {fmtMs(hoveredMatrix.cell.compileMs)} · RSS {hoveredMatrix.cell.rssMb ?? '—'} MB{#if jitNote} · {jitNote}{/if}
        </span>
      {/if}
    </div>
    <div class="tbl-wrap">
      <table class="data-tbl suite-tbl">
        <thead>
          <tr>
            <th>Task</th>
            <th>Cat</th>
            <th class="r">GCC ms</th>
            {#each suite.coverage.backends as bk (bk.id)}
              <th class="r" title={`${bk.langLabel} / ${bk.label}`}>{MATRIX_SHORT_LABEL[bk.id] ?? bk.label}</th>
            {/each}
          </tr>
        </thead>
        <tbody>
          {#each suite.runtimeMatrix as row (row.task)}
            <tr>
              <td class="mono bold">{row.task}</td>
              <td class="mono muted cat-col">{row.category}</td>
              <td class="r mono muted">{row.gccMs != null ? row.gccMs.toFixed(1) : '—'}</td>
              {#each suite.coverage.backends as bk (bk.id)}
                {@const cell = row.cells[bk.id]}
                <td class="r mono">
                  {#if cell && cell.ratio != null}
                    <button
                      type="button"
                      class={`ratio-chip ratio-btn ${ratioTone(cell.ratio)}`}
                      onmouseenter={() => (hoveredMatrix = { task: row.task, backend: bk.label, cell })}
                      onmouseleave={() => (hoveredMatrix = null)}
                      onfocus={() => (hoveredMatrix = { task: row.task, backend: bk.label, cell })}
                      onblur={() => (hoveredMatrix = null)}
                    >
                      {cell.ratio < 10 ? cell.ratio.toFixed(2) : cell.ratio.toFixed(1)}×
                    </button>
                  {:else}
                    <span class="muted">—</span>
                  {/if}
                </td>
              {/each}
            </tr>
          {/each}
        </tbody>
      </table>
    </div>
    </div>

  {:else if subTab === 'pmu'}
    <div id="panel-pmu" role="tabpanel" aria-labelledby="stab-pmu" class="tab-panel">
    <p class="run-note">
      Linux <code>perf_event_open</code> userspace counters on <code>{suite.primaryMachine}</code> paired with Disp's same-campaign GCC -O2 anchor.
    </p>
    {#if hasMultiplexedPmu}
      <div class="pmu-warn mono">
        Warning: PMU coverage is below 90% on flagged rows (hardware counter multiplexing active). Multiplexed counts, IPC, and MPKI are dimmed and approximate (~); runtime ms and RSS are unaffected.
      </div>
    {:else if hasUnavailablePmu}
      <div class="pmu-info mono muted">
        Hardware PMU counters were unavailable on {suite.primaryMachine}{primaryCard?.pmuReason ? ` (${primaryCard.pmuReason})` : ''}; runtime ms and RSS remain measured directly.
      </div>
    {/if}
    <div class="tbl-wrap">
      <table class="data-tbl suite-tbl">
        <thead>
          <tr>
            <th>Task</th>
            <th class="r">Disp ms</th>
            <th class="r">GCC ms</th>
            <th class="r">Time ×</th>
            <th class="r">PMU Cov</th>
            <th class="r">Insns ×</th>
            <th class="r">Cycles (D/C M)</th>
            <th class="r">Disp IPC</th>
            <th class="r">GCC IPC</th>
            <th class="r">Disp LLC</th>
            <th class="r">GCC LLC</th>
            <th class="r">BrMiss</th>
            <th class="r">Disp RSS</th>
            <th>Dominant Noise</th>
          </tr>
        </thead>
        <tbody>
          {#each suite.pmuDispVsGcc as r (r.task)}
            {@const approx = r.pmuCoverage != null && !r.pmuReliable}
            <tr class:pmu-dim={approx}>
              <td class="mono bold">{r.task}</td>
              <td class="r mono">{r.dispMs.toFixed(2)}</td>
              <td class="r mono muted">{r.gccMs.toFixed(2)}</td>
              <td class="r mono bold"><span class={`ratio-chip ${ratioTone(r.timeRatio)}`}>{r.timeRatio.toFixed(2)}×</span></td>
              <td class="r mono" class:warn-txt={approx} class:muted={r.pmuCoverage == null}>{r.pmuCoverage != null ? `${Math.round(r.pmuCoverage * 100)}%` : 'n/a'}</td>
              <td class="r mono" class:muted={approx}>{r.insRatio != null ? `${approx ? '~' : ''}${r.insRatio.toFixed(2)}×` : '—'}</td>
              <td class="r mono" class:muted={approx}>{r.dispCycM != null && r.gccCycM != null ? `${approx ? '~' : ''}${r.dispCycM.toFixed(1)}/${r.gccCycM.toFixed(1)}` : '—'}</td>
              <td class="r mono" class:ok={!approx && (r.dispIpc ?? 0) >= (r.gccIpc ?? 0)} class:muted={approx}>{r.dispIpc != null ? `${approx ? '~' : ''}${r.dispIpc.toFixed(2)}` : '—'}</td>
              <td class="r mono muted">{r.gccIpc != null ? `${approx ? '~' : ''}${r.gccIpc.toFixed(2)}` : '—'}</td>
              <td class="r mono" class:muted={approx}>{r.dispLlcMpki != null ? `${approx ? '~' : ''}${r.dispLlcMpki.toFixed(2)}` : '—'}</td>
              <td class="r mono muted">{r.gccLlcMpki != null ? `${approx ? '~' : ''}${r.gccLlcMpki.toFixed(2)}` : '—'}</td>
              <td class="r mono" class:muted={approx}>{r.dispBrMissPct != null ? `${approx ? '~' : ''}${r.dispBrMissPct.toFixed(2)}%` : '—'}</td>
              <td class="r mono">{r.dispRssMb != null ? `${r.dispRssMb.toFixed(1)} MB` : '—'}</td>
              <td class="mono muted">{r.dominantSource ?? '—'}</td>
            </tr>
          {/each}
        </tbody>
      </table>
    </div>
    </div>

  {:else if subTab === 'arch'}
    <div id="panel-arch" role="tabpanel" aria-labelledby="stab-arch" class="tab-panel">
    <div class="sc-grid">
      {#each suite.machineScorecard as mc (mc.machine)}
        <div class="sc-card">
          <div class="sc-head">
            <span class="mono bold">{mc.machine}</span>
            <span class={`verdict-tag mono ${mc.noiseVerdict === 'CLEAN' ? 'v-clean' : mc.noiseVerdict === 'MODERATE' ? 'v-mod' : 'v-noisy'}`}>
              {mc.noiseVerdict}
            </span>
          </div>
          <div class="sc-cpu muted">{mc.arch} · {mc.cpuModel}</div>
          <div class="sc-kv mono"><span>A/A Noise Floor</span><span>{mc.aaHalfWidthPct != null ? `±${mc.aaHalfWidthPct}%` : '—'}</span></div>
          <div class="sc-kv mono"><span>Intra-Block CV</span><span>{mc.intraCvPct != null ? `${mc.intraCvPct}%` : '—'}</span></div>
          <div class="sc-kv mono"><span>HW PMU</span><span>{mc.pmuHwOk ? (mc.pmuMultiplexed ? 'active (multiplexed)' : 'active') : (mc.pmuReason ?? 'unavailable')}</span></div>
          <div class="sc-kv mono"><span>Eff. GHz CV</span><span>{mc.ghzCvPct != null ? `${mc.ghzCvPct}%` : 'n/a'}</span></div>
          <div class="sc-kv mono"><span>Trials</span><span>{mc.trials.toLocaleString()} ({mc.campaigns} shards)</span></div>
          {#if mc.topFlags.length > 0}
            <div class="sc-flags mono muted">
              Flags: {mc.topFlags.map(f => `${f.flag}(${f.count})`).join(', ')}
            </div>
          {/if}
        </div>
      {/each}
    </div>

    {#if suite.rankCorrelations.length > 0}
      <div class="tbl-wrap" style="margin-top:0.75rem">
        <table class="data-tbl">
          <thead>
            <tr>
              <th>Machine Pair</th>
              <th class="r">Shared Cells</th>
              <th class="r">Spearman ρ</th>
              <th class="r">Kendall τ</th>
            </tr>
          </thead>
          <tbody>
            {#each suite.rankCorrelations as rc (`${rc.a}-${rc.b}`)}
              <tr>
                <td class="mono">{rc.a} vs {rc.b}</td>
                <td class="r mono muted">{rc.nShared ?? '—'}</td>
                <td class="r mono bold ok">{rc.spearmanRho?.toFixed(4) ?? '—'}</td>
                <td class="r mono">{rc.kendallTau?.toFixed(4) ?? '—'}</td>
              </tr>
            {/each}
          </tbody>
        </table>
      </div>
    {/if}

    {#if suite.crossArch.rows.length > 0}
      <div class="matrix-head" style="margin-top:0.75rem">
        <span class="chart-title">Cross-Architecture Ratio Check: Rust -O / GCC -O2 across hosts</span>
      </div>
      <div class="tbl-wrap">
        <table class="data-tbl">
          <thead>
            <tr>
              <th>Task</th>
              {#each suite.crossArch.machines as m (m)}
                <th class="r">{m}</th>
              {/each}
            </tr>
          </thead>
          <tbody>
            {#each suite.crossArch.rows as r (r.task)}
              <tr>
                <td class="mono bold">{r.task}</td>
                {#each suite.crossArch.machines as m (m)}
                  {@const v = r.ratios[m]}
                  <td class="r mono">
                    {#if v != null}
                      <span class={`ratio-chip ${ratioTone(v)}`}>{v.toFixed(2)}×</span>
                    {:else}
                      <span class="muted">—</span>
                    {/if}
                  </td>
                {/each}
              </tr>
            {/each}
          </tbody>
        </table>
      </div>
    {/if}
    </div>

  {:else if subTab === 'scale'}
    {@const curScale = activeScale.data}
    {@const maxSz = curScale.sizes.length > 0 ? curScale.sizes[curScale.sizes.length - 1] : null}
    {@const maxKey = maxSz != null ? String(maxSz) : ''}
    <div id="panel-scale" role="tabpanel" aria-labelledby="stab-scale" class="tab-panel">
    {#if scaleSuites.length > 1}
      <div class="sub-tabs mono" role="tablist" aria-label="Compile-stress suites">
        {#each scaleSuites as ss, idx (ss.id)}
          <button
            type="button"
            id={`scale-tab-${ss.id}`}
            role="tab"
            aria-controls="panel-scale-suite"
            aria-selected={activeScale.id === ss.id}
            tabindex={activeScale.id === ss.id ? 0 : -1}
            class="stab"
            class:active={activeScale.id === ss.id}
            onclick={() => (scaleSuiteId = ss.id)}
            onkeydown={e => handleScaleTabKeydown(e, idx)}
          >
            {ss.label} ({ss.data.rows.length})
          </button>
        {/each}
      </div>
    {/if}
    <div id="panel-scale-suite" role={scaleSuites.length > 1 ? 'tabpanel' : undefined} aria-labelledby={scaleSuites.length > 1 ? `scale-tab-${activeScale.id}` : undefined}>
    <p class="run-note">
      Parametric multi-module compile-stress benchmark (<code>{activeScale.taskId}</code>, N={curScale.sizes.join(', ')}, {activeScale.desc}{#if curScale.minTrials != null}; {curScale.minTrials === 1 ? '1 trial/cell (indicative)' : `median of ≥${curScale.minTrials} trials/cell`}{/if}). Stacked bars compare log-scale {curScale.metric === 'cpu_ms' ? 'compile CPU time (user + sys, invariant to shared-host preemption)' : 'compile wall latency'}: cold build (top) vs. single-file incremental leaf edits (bottom). Incremental drivers using wrapper scripts (e.g. TCC) include driver startup overhead.{#if curScale.metric !== 'cpu_ms' && primaryCard && primaryCard.noiseVerdict !== 'CLEAN'}{' '}Note: <code>{suite.primaryMachine}</code> was rated <strong>{primaryCard.noiseVerdict}</strong> on runtime A/A checks (compile-stress runs without A/A control), so close N={curScale.sizes.join(' vs N=')} points can still reflect concurrent host load.{/if}
    </p>
    <div class="scale-leg mono muted">
      <span><i class="leg-dot" style="background:var(--accent)"></i> Cold build {curScale.metric === 'cpu_ms' ? 'CPU' : ''} (backend color)</span>
      <span><i class="leg-dot" style="background:var(--fg-muted)"></i> Incr-Leaf edit {curScale.metric === 'cpu_ms' ? 'CPU' : ''}</span>
    </div>
    <div class="tbl-wrap">
      <table class="data-tbl">
        <thead>
          <tr>
            <th>Compiler (profile)</th>
            {#each curScale.sizes as sz (sz)}
              <th class="r">Cold N={sz}</th>
            {/each}
            {#if maxSz != null}
              <th class="r">Incr-Leaf N={maxSz}</th>
              <th class="r">Incr-Shared N={maxSz}</th>
              <th class="r">Incr-Unchanged N={maxSz}</th>
              <th style="width:24%">Cold vs Incr-Leaf N={maxSz} (log)</th>
            {/if}
          </tr>
        </thead>
        <tbody>
          {#each curScale.rows as row (`${activeScale.id}:${row.backend}:${row.profile}`)}
            {@const maxEntry = maxKey ? row.sizes[maxKey] : undefined}
            <tr>
              <td class="mono bold">{row.label}</td>
              {#each curScale.sizes as sz (sz)}
                <td class="r mono">{fmtMs(row.sizes[String(sz)]?.coldMs)}</td>
              {/each}
              {#if maxKey}
                <td class="r mono">{fmtMs(maxEntry?.incrLeafMs)}</td>
                <td class="r mono muted">{fmtMs(maxEntry?.incrSharedMs)}</td>
                <td class="r mono muted">{fmtMs(maxEntry?.incrUnchangedMs)}</td>
                <td>
                  <div class="bar-pair">
                    <div class="bar-track" title={`Cold: ${fmtMs(maxEntry?.coldMs)}`}>
                      <div
                        class="bar-fill"
                        style={`width:${barPct(maxEntry?.coldMs ?? null)}%;background:${BACKEND_COLOR[row.backend] ?? 'var(--accent)'}`}
                      ></div>
                    </div>
                    {#if maxEntry?.incrLeafMs != null}
                      <div class="bar-track bar-sub" title={`Incr-Leaf: ${fmtMs(maxEntry?.incrLeafMs)}`}>
                        <div
                          class="bar-fill bar-leaf"
                          style={`width:${barPct(maxEntry?.incrLeafMs ?? null)}%`}
                        ></div>
                      </div>
                    {/if}
                  </div>
                </td>
              {/if}
            </tr>
          {/each}
        </tbody>
      </table>
    </div>
    </div>
    </div>

  {:else}
    <div id="panel-coverage" role="tabpanel" aria-labelledby="stab-coverage" class="tab-panel">
    <div class="cov-grid">
      <div class="sc-card">
        <div class="sc-head"><span class="mono bold">Benchmarks ({suite.coverage.tasks.length})</span></div>
        <div class="cov-list mono">
          {#each suite.coverage.tasks as t (t.id)}
            <span class="cov-item">{t.id} <span class="muted">({t.category})</span></span>
          {/each}
        </div>
      </div>
      <div class="sc-card">
        <div class="sc-head"><span class="mono bold">Languages &amp; Backends ({suite.coverage.backends.length})</span></div>
        <div class="cov-list mono">
          {#each suite.coverage.backends as b (b.id)}
            <span class="cov-item">{b.langLabel} / {b.label} <span class="muted">(T{b.safetyTier ?? '?'})</span></span>
          {/each}
        </div>
      </div>
    </div>
    <div class="sc-card" style="margin-top:0.65rem">
      <div class="sc-head"><span class="mono bold">Properties &amp; Ambiguity Signals Measured</span></div>
      <ul class="prop-list">
        {#each suite.coverage.propertiesMeasured as prop}
          <li>{prop}</li>
        {/each}
      </ul>
    </div>
    </div>
  {/if}
</div>

<style>
  .suite-root { display: flex; flex-direction: column; gap: 0.55rem; }
  .sub-head { display: flex; flex-wrap: wrap; justify-content: space-between; align-items: center; gap: 0.45rem; font-size: 0.72rem; }
  .run-heading, .run-links { display: inline-flex; align-items: center; gap: 0.5rem; flex-wrap: wrap; }
  .run-note { color: var(--fg-muted); font-size: 0.78rem; line-height: 1.5; margin: 0 0 0.25rem; }
  .ext-link { color: var(--accent); text-decoration: none; font-size: 0.71rem; }
  .ext-link:hover { text-decoration: underline; }
  .sub-tabs { display: flex; flex-wrap: wrap; gap: 0.28rem; }
  .stab {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg-muted);
    padding: 0.22rem 0.52rem;
    font-size: 0.69rem;
    cursor: pointer;
    font-family: var(--font-mono);
  }
  .stab:hover { border-color: var(--border-strong); color: var(--fg); }
  .stab.active { border-color: var(--accent); color: var(--accent); font-weight: 600; background: var(--bg); }

  .chart-box { border: 1px solid var(--border); background: var(--bg-elev); padding: 0.7rem 0.8rem; }
  .chart-head { display: flex; flex-wrap: wrap; justify-content: space-between; align-items: flex-start; gap: 0.5rem; margin-bottom: 0.45rem; }
  .chart-title { font-size: 0.77rem; font-weight: 600; color: var(--fg); }
  .chart-sub { font-size: 0.72rem; color: var(--fg-muted); margin-top: 0.1rem; }
  .hover-pill { font-size: 0.69rem; padding: 0.18rem 0.45rem; border: 1px solid var(--border-strong); background: var(--bg); color: var(--fg); }

  .pareto-svg { width: 100%; height: auto; display: block; overflow: visible; }
  .grid-ln { stroke: var(--border); stroke-dasharray: 2 3; stroke-width: 1; }
  .axis-ln { stroke: var(--border-strong); stroke-width: 1; }
  .ref-ln { stroke: var(--accent); stroke-opacity: 0.4; stroke-width: 1.1; }
  .axis-lbl { font-size: 10px; fill: var(--fg-faint); font-family: var(--font-mono); }
  .pt-lbl { font-size: 10px; font-weight: 600; fill: var(--fg); font-family: var(--font-sans, sans-serif); pointer-events: none; }
  .pt-dot { cursor: pointer; }

  .matrix-head { display: flex; flex-wrap: wrap; justify-content: space-between; align-items: center; gap: 0.5rem; margin-top: 0.2rem; }
  .tbl-wrap { border: 1px solid var(--border); background: var(--bg-elev); overflow-x: auto; }
  table.data-tbl { width: 100%; border-collapse: collapse; font-size: 0.74rem; font-variant-numeric: tabular-nums; }
  table.data-tbl th {
    text-align: left;
    padding: 0.4rem 0.48rem;
    font-family: var(--font-mono);
    font-size: 0.64rem;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
    border-bottom: 1px solid var(--border-strong);
    white-space: nowrap;
  }
  table.data-tbl th.r, table.data-tbl td.r { text-align: right; }
  table.data-tbl td { padding: 0.36rem 0.48rem; border-bottom: 1px solid var(--border); white-space: nowrap; }
  table.data-tbl tbody tr:last-child td { border-bottom: none; }
  .cat-col { font-size: 0.67rem; }

  .ratio-chip { display: inline-block; padding: 0.08rem 0.34rem; font-weight: 600; min-width: 3.1rem; text-align: center; }
  .ratio-btn { border: none; font: inherit; cursor: pointer; }
  .ratio-btn:focus-visible, .pt-dot:focus-visible { outline: 2px solid var(--accent); outline-offset: 1px; }
  .tab-panel { display: flex; flex-direction: column; gap: 0.45rem; }
  .tone-fast { background: color-mix(in oklab, var(--ok) 20%, transparent); color: color-mix(in oklab, var(--ok) 72%, var(--fg)); }
  .tone-par { background: color-mix(in oklab, var(--accent) 14%, transparent); color: var(--fg); }
  .tone-mid { background: color-mix(in oklab, var(--warn) 16%, transparent); color: color-mix(in oklab, var(--warn) 55%, var(--fg)); }
  .tone-slow { background: color-mix(in oklab, var(--err, #ef4444) 18%, transparent); color: color-mix(in oklab, var(--err, #ef4444) 72%, var(--fg)); }
  .pmu-warn {
    font-size: 0.7rem;
    padding: 0.45rem 0.65rem;
    border: 1px solid color-mix(in oklab, var(--warn) 55%, var(--border));
    background: color-mix(in oklab, var(--warn) 12%, var(--bg-elev));
    color: color-mix(in oklab, var(--warn) 50%, var(--fg));
  }
  .pmu-info {
    font-size: 0.7rem;
    padding: 0.45rem 0.65rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
  }
  .warn-txt { color: color-mix(in oklab, var(--warn) 52%, var(--fg)); font-weight: 600; }
  .pmu-dim { background: color-mix(in oklab, var(--bg) 35%, transparent); }
  .scale-leg { display: flex; gap: 1rem; font-size: 0.68rem; align-items: center; }
  .leg-dot { display: inline-block; width: 9px; height: 6px; vertical-align: middle; margin-right: 0.28rem; }
  .bar-pair { display: flex; flex-direction: column; gap: 2px; }
  .bar-sub { height: 5px; }
  .bar-leaf { background: var(--fg-muted); opacity: 0.75; }

  .sc-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); gap: 0.55rem; }
  .cov-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap: 0.55rem; }
  .sc-card { border: 1px solid var(--border); background: var(--bg-elev); padding: 0.6rem 0.75rem; }
  .sc-head { display: flex; justify-content: space-between; align-items: center; gap: 0.4rem; margin-bottom: 0.3rem; font-size: 0.76rem; }
  .sc-cpu { font-size: 0.69rem; margin-bottom: 0.35rem; }
  .sc-kv { display: flex; justify-content: space-between; font-size: 0.7rem; padding: 0.12rem 0; color: var(--fg-muted); }
  .sc-kv span:last-child { color: var(--fg); font-weight: 600; }
  .sc-flags { font-size: 0.65rem; margin-top: 0.35rem; line-height: 1.4; }

  .verdict-tag { font-size: 0.64rem; font-weight: 700; padding: 0.08rem 0.36rem; border: 1px solid var(--border); }
  .v-clean { color: color-mix(in oklab, var(--ok) 72%, var(--fg)); border-color: color-mix(in oklab, var(--ok) 45%, transparent); }
  .v-mod { color: color-mix(in oklab, var(--warn) 55%, var(--fg)); border-color: color-mix(in oklab, var(--warn) 45%, transparent); }
  .v-noisy { color: color-mix(in oklab, var(--err, #ef4444) 72%, var(--fg)); border-color: color-mix(in oklab, var(--err, #ef4444) 45%, transparent); }

  .bar-track { width: 100%; height: 9px; background: var(--bg); border: 1px solid var(--border); }
  .bar-fill { height: 100%; opacity: 0.85; }

  .cov-list { display: flex; flex-wrap: wrap; gap: 0.32rem 0.65rem; font-size: 0.7rem; }
  .prop-list { margin: 0.2rem 0 0 1.1rem; padding: 0; font-size: 0.75rem; color: var(--fg-muted); line-height: 1.55; }

  .mono { font-family: var(--font-mono); }
  .bold { font-weight: 600; }
  .ok { color: var(--ok); }
  .muted { color: var(--fg-muted); }
</style>
