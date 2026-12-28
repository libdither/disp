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
    geomeanRatio: number
    medianCompileMs: number | null
    medianRssMb: number | null
    isParetoOptimal: boolean
  }

  export interface SuiteMatrixCell {
    ms: number
    ratio: number | null
    ci95Ms: [number, number] | null
    compileMs: number | null
    rssMb: number | null
    gzBytes: number | null
    jitSteadyMs: number | null
    jitClass: string | null
  }

  export interface SuiteMatrixRow {
    task: string
    name: string
    category: string
    isClbg: boolean
    gccMs: number | null
    cells: Record<string, SuiteMatrixCell>
  }

  export interface SuitePmuRow {
    task: string
    gccMs: number
    dispMs: number
    timeRatio: number
    gccInsM: number | null
    dispInsM: number | null
    insRatio: number | null
    gccCycM: number | null
    dispCycM: number | null
    gccIpc: number | null
    dispIpc: number | null
    gccLlcMpki: number | null
    dispLlcMpki: number | null
    gccBrMissPct: number | null
    dispBrMissPct: number | null
    gccRssMb: number | null
    dispRssMb: number | null
    pmuCoverage: number | null
    dominantSource: string | null
  }

  export interface SuiteMachineCard {
    machine: string
    arch: string
    cpuModel: string
    envClass: string
    governor: string | null
    aaHalfWidthPct: number | null
    noiseVerdict: string
    intraCvPct: number | null
    pmuHwOk: boolean | null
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
  }

  export interface SuiteScaleRow {
    label: string
    lang: string
    backend: string
    profile: string
    sizes: Record<string, SuiteScaleEntry>
  }

  export interface BenchSuiteStatusPayload {
    schema: 'bench-suite-status-v1'
    generatedAt: string
    gitRev: string
    totalTrials: number
    nMachines: number
    nCampaigns: number
    primaryMachine: string
    coverage: {
      tasks: { id: string; name: string; category: string; kind: string; isClbg: boolean }[]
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
    scaleFuncs: {
      sizes: number[]
      rows: SuiteScaleRow[]
    }
  }

  interface Props {
    suite: BenchSuiteStatusPayload
  }

  let { suite }: Props = $props()

  type SubTab = 'pareto' | 'pmu' | 'arch' | 'scale' | 'coverage'
  let subTab = $state<SubTab>('pareto')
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
    'gcc:opt': [-8, 14, 'end'],
    'gcc:dev': [-8, -7, 'end'],
    'clang:opt': [8, 12, 'start'],
    'rustc:opt': [8, 4, 'start'],
    'rustc:dev': [-8, -8, 'end'],
    'dmd:opt': [-8, 12, 'end'],
    'ldc2:opt': [8, 4, 'start'],
    'zig:opt': [-8, -9, 'end'],
    'zig:dev': [0, -10, 'middle'],
    'disp:opt': [-9, 13, 'end'],
  }

  const scaleMaxMs = $derived.by(() => {
    let mx = 100
    for (const r of suite.scaleFuncs.rows) {
      for (const e of Object.values(r.sizes)) {
        for (const v of [e.coldMs, e.incrLeafMs, e.incrUnchangedMs, e.incrSharedMs]) {
          if (v != null && v > mx) mx = v
        }
      }
    }
    return mx
  })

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
        · {suite.totalTrials.toLocaleString()} trials · {suite.coverage.tasks.length} tasks · {suite.coverage.backends.length} backends · {suite.nMachines} hosts · {suite.generatedAt.slice(0, 10)}
      </span>
    </span>
    <span class="run-links">
      <a class="ext-link" href={`${revRepo}/bench/suite/README.md`} target="_blank" rel="noreferrer">Suite docs ↗</a>
      <a class="ext-link" href={`${revRepo}/bench/suite/SCHEMA.md`} target="_blank" rel="noreferrer">Schema ↗</a>
    </span>
  </div>

  <div class="sub-tabs mono" role="tablist" aria-label="Cross-compiler suite sections">
    <button type="button" role="tab" aria-selected={subTab === 'pareto'} class="stab" class:active={subTab === 'pareto'} onclick={() => (subTab = 'pareto')}>
      Pareto &amp; Matrix ({suite.runtimeMatrix.length})
    </button>
    <button type="button" role="tab" aria-selected={subTab === 'pmu'} class="stab" class:active={subTab === 'pmu'} onclick={() => (subTab = 'pmu')}>
      Hardware PMU ({suite.pmuDispVsGcc.length})
    </button>
    <button type="button" role="tab" aria-selected={subTab === 'arch'} class="stab" class:active={subTab === 'arch'} onclick={() => (subTab = 'arch')}>
      Cross-Arch &amp; Noise ({suite.nMachines})
    </button>
    <button type="button" role="tab" aria-selected={subTab === 'scale'} class="stab" class:active={subTab === 'scale'} onclick={() => (subTab = 'scale')}>
      Compile Scaling ({suite.scaleFuncs.rows.length})
    </button>
    <button type="button" role="tab" aria-selected={subTab === 'coverage'} class="stab" class:active={subTab === 'coverage'} onclick={() => (subTab = 'coverage')}>
      Coverage &amp; Metrics
    </button>
  </div>

  {#if subTab === 'pareto'}
    <div class="chart-box">
      <div class="chart-head">
        <div>
          <div class="chart-title">Cold Compile Time vs. {suite.runtimeMatrix.length}-Task Geomean Runtime ({suite.primaryMachine})</div>
          <div class="chart-sub">Log-log trade-off vs. single-threaded GCC -O2 (1.00×). Dashed green curve marks the Pareto frontier; hollow rings show unoptimized dev profiles.</div>
        </div>
        {#if hoveredPareto}
          <div class="hover-pill mono">
            <strong>{hoveredPareto.label}</strong>: {hoveredPareto.geomeanRatio.toFixed(2)}× GCC · compile {fmtMs(hoveredPareto.medianCompileMs)} · RSS {hoveredPareto.medianRssMb ?? '—'} MB
          </div>
        {/if}
      </div>
      {#if paretoPts.length > 0}
        <svg viewBox={`0 0 ${PW} ${PH}`} class="pareto-svg" role="img" aria-label="Compile time versus runtime Pareto scatter plot">
          {#each [10, 100, 1000, 10000] as xv}
            {@const x = px(xv)}
            {#if x >= PAD.l && x <= PW - PAD.r}
              <line x1={x} y1={PAD.t} x2={x} y2={PH - PAD.b} class="grid-ln" />
              <text x={x} y={PH - PAD.b + 14} text-anchor="middle" class="axis-lbl">{xv >= 1000 ? `${xv / 1000}s` : `${xv}ms`}</text>
            {/if}
          {/each}
          {#each [0.8, 1, 1.5, 2, 3, 5] as yv}
            {@const y = py(yv)}
            {#if y >= PAD.t && y <= PH - PAD.b}
              <line x1={PAD.l} y1={y} x2={PW - PAD.r} y2={y} class="grid-ln" />
              <text x={PAD.l - 7} y={y + 3.5} text-anchor="end" class="axis-lbl">{yv.toFixed(1)}×</text>
            {/if}
          {/each}
          <line x1={PAD.l} y1={py(1)} x2={PW - PAD.r} y2={py(1)} class="ref-ln" />
          <line x1={PAD.l} y1={PAD.t} x2={PAD.l} y2={PH - PAD.b} class="axis-ln" />
          <line x1={PAD.l} y1={PH - PAD.b} x2={PW - PAD.r} y2={PH - PAD.b} class="axis-ln" />
          <text x={(PAD.l + PW - PAD.r) / 2} y={PH - 4} text-anchor="middle" class="axis-lbl">Median cold compile time (log) — faster iteration ←</text>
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
              role="graphics-symbol"
              aria-label={`${p.label}: ${p.geomeanRatio}x GCC, compile ${fmtMs(p.medianCompileMs)}`}
              onmouseenter={() => (hoveredPareto = p)}
              onmouseleave={() => (hoveredPareto = null)}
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
      <span class="chart-title">Per-Task Runtime Ratio Matrix vs. GCC -O2 (strict-algo / verified, opt profiles)</span>
      {#if hoveredMatrix}
        <span class="hover-pill mono">
          <strong>{hoveredMatrix.task} · {hoveredMatrix.backend}</strong>: {fmtMs(hoveredMatrix.cell.ms)} ({hoveredMatrix.cell.ratio?.toFixed(2) ?? '—'}×)
          · compile {fmtMs(hoveredMatrix.cell.compileMs)} · RSS {hoveredMatrix.cell.rssMb ?? '—'} MB
          {#if hoveredMatrix.cell.jitSteadyMs != null} · JIT steady {fmtMs(hoveredMatrix.cell.jitSteadyMs)}{/if}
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
              <th class="r">{bk.label}</th>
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
                <td
                  class="r mono"
                  onmouseenter={() => (hoveredMatrix = cell ? { task: row.task, backend: bk.label, cell } : null)}
                  onmouseleave={() => (hoveredMatrix = null)}
                >
                  {#if cell && cell.ratio != null}
                    <span class={`ratio-chip ${ratioTone(cell.ratio)}`}>
                      {cell.ratio < 10 ? cell.ratio.toFixed(2) : cell.ratio.toFixed(1)}×
                    </span>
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

  {:else if subTab === 'pmu'}
    <p class="run-note">
      Linux <code>perf_event_open</code> userspace counters on <code>{suite.primaryMachine}</code>. High IPC with low LLC MPKI isolates runtime gaps to retired instruction count; elevated LLC MPKI and RSS flag allocation or buffering bottlenecks.
    </p>
    <div class="tbl-wrap">
      <table class="data-tbl suite-tbl">
        <thead>
          <tr>
            <th>Task</th>
            <th class="r">Disp ms</th>
            <th class="r">GCC ms</th>
            <th class="r">Time ×</th>
            <th class="r">Insns ×</th>
            <th class="r">Disp IPC</th>
            <th class="r">GCC IPC</th>
            <th class="r">Disp LLC MPKI</th>
            <th class="r">GCC LLC MPKI</th>
            <th class="r">Disp BrMiss</th>
            <th class="r">Disp RSS</th>
            <th>Dominant Noise</th>
          </tr>
        </thead>
        <tbody>
          {#each suite.pmuDispVsGcc as r (r.task)}
            <tr>
              <td class="mono bold">{r.task}</td>
              <td class="r mono">{r.dispMs.toFixed(2)}</td>
              <td class="r mono muted">{r.gccMs.toFixed(2)}</td>
              <td class="r mono bold"><span class={`ratio-chip ${ratioTone(r.timeRatio)}`}>{r.timeRatio.toFixed(2)}×</span></td>
              <td class="r mono">{r.insRatio != null ? `${r.insRatio.toFixed(2)}×` : '—'}</td>
              <td class="r mono" class:ok={(r.dispIpc ?? 0) >= (r.gccIpc ?? 0)}>{r.dispIpc?.toFixed(2) ?? '—'}</td>
              <td class="r mono muted">{r.gccIpc?.toFixed(2) ?? '—'}</td>
              <td class="r mono">{r.dispLlcMpki?.toFixed(2) ?? '—'}</td>
              <td class="r mono muted">{r.gccLlcMpki?.toFixed(2) ?? '—'}</td>
              <td class="r mono">{r.dispBrMissPct != null ? `${r.dispBrMissPct.toFixed(2)}%` : '—'}</td>
              <td class="r mono">{r.dispRssMb != null ? `${r.dispRssMb.toFixed(1)} MB` : '—'}</td>
              <td class="mono muted">{r.dominantSource ?? '—'}</td>
            </tr>
          {/each}
        </tbody>
      </table>
    </div>

  {:else if subTab === 'arch'}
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
          <div class="sc-kv mono"><span>HW PMU</span><span>{mc.pmuHwOk ? 'active' : (mc.pmuReason ?? 'unavailable')}</span></div>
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
              <th class="r">Spearman ρ</th>
              <th class="r">Kendall τ</th>
            </tr>
          </thead>
          <tbody>
            {#each suite.rankCorrelations as rc (`${rc.a}-${rc.b}`)}
              <tr>
                <td class="mono">{rc.a} vs {rc.b}</td>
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

  {:else if subTab === 'scale'}
    <p class="run-note">
      Parametric multi-module compile-stress benchmark (<code>scale_funcs</code>, N={suite.scaleFuncs.sizes.join(', ')} chained functions defeating DCE). Bars show log-scale compile latency for cold builds vs. single-file incremental leaf edits.
    </p>
    <div class="tbl-wrap">
      <table class="data-tbl">
        <thead>
          <tr>
            <th>Compiler (profile)</th>
            {#each suite.scaleFuncs.sizes as sz (sz)}
              <th class="r">Cold N={sz}</th>
            {/each}
            {#if suite.scaleFuncs.sizes.length > 0}
              {@const maxSz = suite.scaleFuncs.sizes[suite.scaleFuncs.sizes.length - 1]}
              <th class="r">Incr-Leaf N={maxSz}</th>
              <th class="r">Incr-Unchanged N={maxSz}</th>
              <th style="width:28%">Cold N={maxSz} (log)</th>
            {/if}
          </tr>
        </thead>
        <tbody>
          {#each suite.scaleFuncs.rows as row (`${row.backend}:${row.profile}`)}
            {@const maxKey = String(suite.scaleFuncs.sizes[suite.scaleFuncs.sizes.length - 1] ?? '')}
            {@const maxEntry = row.sizes[maxKey]}
            <tr>
              <td class="mono bold">{row.label}</td>
              {#each suite.scaleFuncs.sizes as sz (sz)}
                <td class="r mono">{fmtMs(row.sizes[String(sz)]?.coldMs)}</td>
              {/each}
              {#if maxKey}
                <td class="r mono">{fmtMs(maxEntry?.incrLeafMs)}</td>
                <td class="r mono muted">{fmtMs(maxEntry?.incrUnchangedMs)}</td>
                <td>
                  <div class="bar-track">
                    <div
                      class="bar-fill"
                      style={`width:${barPct(maxEntry?.coldMs ?? null)}%;background:${BACKEND_COLOR[row.backend] ?? 'var(--accent)'}`}
                    ></div>
                  </div>
                </td>
              {/if}
            </tr>
          {/each}
        </tbody>
      </table>
    </div>

  {:else}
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
  .tone-fast { background: color-mix(in oklab, var(--ok) 20%, transparent); color: var(--ok); }
  .tone-par { background: color-mix(in oklab, var(--accent) 14%, transparent); color: var(--fg); }
  .tone-mid { background: color-mix(in oklab, var(--warn) 18%, transparent); color: var(--warn); }
  .tone-slow { background: color-mix(in oklab, var(--err, #ef4444) 20%, transparent); color: var(--err, #ef4444); }

  .sc-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); gap: 0.55rem; }
  .cov-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap: 0.55rem; }
  .sc-card { border: 1px solid var(--border); background: var(--bg-elev); padding: 0.6rem 0.75rem; }
  .sc-head { display: flex; justify-content: space-between; align-items: center; gap: 0.4rem; margin-bottom: 0.3rem; font-size: 0.76rem; }
  .sc-cpu { font-size: 0.69rem; margin-bottom: 0.35rem; }
  .sc-kv { display: flex; justify-content: space-between; font-size: 0.7rem; padding: 0.12rem 0; color: var(--fg-muted); }
  .sc-kv span:last-child { color: var(--fg); font-weight: 600; }
  .sc-flags { font-size: 0.65rem; margin-top: 0.35rem; line-height: 1.4; }

  .verdict-tag { font-size: 0.64rem; font-weight: 700; padding: 0.08rem 0.36rem; border: 1px solid var(--border); }
  .v-clean { color: var(--ok); border-color: color-mix(in oklab, var(--ok) 45%, transparent); }
  .v-mod { color: var(--warn); border-color: color-mix(in oklab, var(--warn) 45%, transparent); }
  .v-noisy { color: var(--err, #ef4444); border-color: color-mix(in oklab, var(--err, #ef4444) 45%, transparent); }

  .bar-track { width: 100%; height: 9px; background: var(--bg); border: 1px solid var(--border); }
  .bar-fill { height: 100%; opacity: 0.85; }

  .cov-list { display: flex; flex-wrap: wrap; gap: 0.32rem 0.65rem; font-size: 0.7rem; }
  .prop-list { margin: 0.2rem 0 0 1.1rem; padding: 0; font-size: 0.75rem; color: var(--fg-muted); line-height: 1.55; }

  .mono { font-family: var(--font-mono); }
  .bold { font-weight: 600; }
  .ok { color: var(--ok); }
  .muted { color: var(--fg-muted); }
</style>
