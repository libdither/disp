<script lang="ts">
  /// Interactive use-case amortization & log-log break-even crossover chart for `/status`.
  import LangLogo from '$lib/status/LangLogo.svelte'
  import { autoFitDomain, niceLogTicks } from '$lib/status/axis-composer'
  import {
    AMORTIZATION_PRESETS,
    computeCrossoverCurves,
    fmtDurationSec,
    fmtSweepTick,
    type AmortizationParams,
    type AmortizationPreset,
    type AmortizationPresetId,
    type AmortizationProfile,
    type CrossoverIntersection,
    type CrossoverSweepAxis,
    type RankedAmortizedLang,
  } from '$lib/status/amortization'

  interface Props {
    ranked: RankedAmortizedLang[]
    allEligibleProfiles: AmortizationProfile[]
    params: AmortizationParams
    activePresetId: AmortizationPresetId | null
    sweepAxis: CrossoverSweepAxis
    assuranceFloorOn: boolean
    pinnedLangId: string | null
    hoveredLangId: string | null
    familyColor: (fam: string) => string
    compactPhone: boolean
    onSelectPreset: (preset: AmortizationPreset) => void
    onChangeParams: (next: AmortizationParams) => void
    onChangeSweep: (axis: CrossoverSweepAxis) => void
    onToggleAssuranceFloor: (enabled: boolean) => void
    onHoverLang: (id: string | null) => void
    onPinLang: (id: string) => void
  }

  let {
    ranked,
    allEligibleProfiles,
    params,
    activePresetId,
    sweepAxis,
    assuranceFloorOn,
    pinnedLangId,
    hoveredLangId,
    familyColor,
    compactPhone,
    onSelectPreset,
    onChangeParams,
    onChangeSweep,
    onToggleAssuranceFloor,
    onHoverLang,
    onPinLang,
  }: Props = $props()

  let hoveredCross = $state<CrossoverIntersection | null>(null)
  let showAllRows = $state(false)

  const CURVE_COLORS: Record<string, string> = {
    'disp-today': '#10b981',
    'disp-ideal': '#10b981',
    c: '#3b82f6',
    rust: '#ea580c',
    go: '#06b6d4',
    zig: '#d97706',
    python: '#ec4899',
    javascript: '#ca8a04',
    typescript: '#2563eb',
    lean4: '#14b8a6',
    dafny: '#0d9488',
    ocaml: '#8b5cf6',
    haskell: '#7c3aed',
    java: '#f97316',
    lua: '#6366f1',
    cpp: '#60a5fa',
    swift: '#ef4444',
    verus: '#0f766e',
    blood: '#dc2626',
    cakeml: '#a855f7',
    omega: '#4f46e5',
    rattle: '#c2410c',
    bend2: '#0891b2',
  }

  const curveColor = (p: AmortizationProfile) => CURVE_COLORS[p.id] ?? familyColor(p.family)

  const CURATED_ORDER = [
    'disp-today',
    'c',
    'rust',
    'go',
    'python',
    'javascript',
    'zig',
    'lean4',
    'ocaml',
    'dafny',
  ]

  const plottedProfiles = $derived.by<AmortizationProfile[]>(() => {
    const byId = new Map(allEligibleProfiles.map(p => [p.id, p]))
    const picked: AmortizationProfile[] = []
    const seen = new Set<string>()
    const add = (id: string | null | undefined) => {
      if (!id || seen.has(id)) return
      const p = byId.get(id)
      if (!p) return
      seen.add(id)
      picked.push(p)
    }

    // Always include Disp, C, pinned/hovered, and Disp goal (when enabled)
    add('disp-today')
    add('c')
    add(pinnedLangId)
    add(hoveredLangId)
    if (byId.has('disp-ideal')) add('disp-ideal')

    const maxCurves = compactPhone ? 6 : 8
    // Include fastest overall first so the lower envelope is always visible
    for (const r of ranked.slice(0, 3)) {
      if (picked.length >= maxCurves) break
      add(r.profile.id)
    }
    for (const id of CURATED_ORDER) {
      if (picked.length >= maxCurves) break
      add(id)
    }
    for (const r of ranked) {
      if (picked.length >= maxCurves) break
      add(r.profile.id)
    }
    return picked
  })

  const chartData = $derived(
    computeCrossoverCurves(plottedProfiles, params, {
      sweepAxis,
      minX: sweepAxis === 'workSec' ? 0.001 : 1,
      maxX: sweepAxis === 'workSec' ? 100 : 10_000,
      steps: 64,
    }),
  )

  const W = $derived(compactPhone ? 370 : 660)
  const H = $derived(compactPhone ? 296 : 336)
  const PAD = $derived(
    compactPhone ? { l: 64, r: 72, t: 32, b: 42 } : { l: 74, r: 96, t: 34, b: 40 },
  )

  const yDomain = $derived.by<[number, number]>(() => {
    const ys: number[] = []
    for (const c of chartData.curves) {
      for (const pt of c.points) {
        if (pt.y > 0 && Number.isFinite(pt.y)) ys.push(pt.y)
      }
    }
    return autoFitDomain(ys, 'log', 0.001, 1000, [1e-4, 1e8], 0.09)
  })

  const xTicks = $derived(
    sweepAxis === 'workSec' ? [0.001, 0.01, 0.1, 1, 10, 100] : [1, 10, 100, 1000, 10_000],
  )
  const yTicks = $derived(niceLogTicks(yDomain[0], yDomain[1], 5))

  function pxX(x: number): number {
    const l0 = Math.log10(chartData.minX)
    const l1 = Math.log10(chartData.maxX)
    const v = Math.max(chartData.minX, Math.min(chartData.maxX, x))
    const t = (Math.log10(v) - l0) / Math.max(1e-9, l1 - l0)
    return PAD.l + t * (W - PAD.l - PAD.r)
  }

  function pxY(y: number): number {
    const [yMin, yMax] = yDomain
    const l0 = Math.log10(Math.max(1e-6, yMin))
    const l1 = Math.log10(Math.max(yMin * 1.05, yMax))
    const v = Math.max(1e-6, y)
    const t = (Math.log10(v) - l0) / Math.max(1e-9, l1 - l0)
    // Lower TotalTime is at bottom (standard break-even curve, slopes up-right; lowest curve = fastest)
    return H - PAD.b - Math.max(0, Math.min(1, t)) * (H - PAD.t - PAD.b)
  }

  const currentXVal = $derived(sweepAxis === 'workSec' ? params.workSec : params.runs)
  const currentXInRange = $derived(currentXVal >= chartData.minX && currentXVal <= chartData.maxX)
  const currentXPx = $derived(pxX(currentXVal))

  const shortName = (label: string) => label.split(' (')[0]!

  // De-collided right-hand curve end labels
  const rightLabels = $derived.by(() => {
    const items = chartData.curves
      .map(c => {
        const last = c.points[c.points.length - 1]
        const rawY = last ? pxY(last.y) : PAD.t
        return {
          profile: c.profile,
          rawY,
          y: rawY,
          color: curveColor(c.profile),
        }
      })
      .sort((a, b) => a.rawY - b.rawY)

    const minGap = compactPhone ? 13 : 12.5
    const yLo = PAD.t + 6
    const yHi = H - PAD.b - 4
    for (let i = 1; i < items.length; i++) {
      if (items[i]!.y < items[i - 1]!.y + minGap) {
        items[i]!.y = items[i - 1]!.y + minGap
      }
    }
    if (items.length > 0 && items[items.length - 1]!.y > yHi) {
      items[items.length - 1]!.y = yHi
      for (let i = items.length - 2; i >= 0; i--) {
        if (items[i]!.y > items[i + 1]!.y - minGap) {
          items[i]!.y = items[i + 1]!.y - minGap
        }
      }
    }
    for (const it of items) {
      it.y = Math.max(yLo, Math.min(yHi, it.y))
    }
    return items
  })

  // Key de-collided crossover markers
  const visibleIntersections = $derived.by(() => {
    const topIds = new Set(ranked.slice(0, 3).map(r => r.profile.id))
    const prio = (x: CrossoverIntersection) => {
      let s = 0
      if (x.langA === hoveredLangId || x.langB === hoveredLangId) s += 8
      if (x.langA === pinnedLangId || x.langB === pinnedLangId) s += 6
      if (x.langA === 'disp-today' || x.langB === 'disp-today') s += 4
      if (x.langA === 'c' || x.langB === 'c') s += 3
      if (topIds.has(x.langA) || topIds.has(x.langB)) s += 2
      return s
    }
    const sorted = [...chartData.intersections].sort((a, b) => prio(b) - prio(a) || a.x - b.x)
    const kept: { hit: CrossoverIntersection; x: number; y: number }[] = []
    for (const hit of sorted) {
      if (kept.length >= 6) break
      const sx = pxX(hit.x)
      const sy = pxY(hit.y)
      if (kept.some(k => Math.hypot(k.x - sx, k.y - sy) < 22)) continue
      kept.push({ hit, x: sx, y: sy })
    }
    return kept
  })

  const focusCurve = $derived.by(() => {
    const targetId = hoveredLangId ?? pinnedLangId
    if (targetId) {
      const hit = chartData.curves.find(c => c.profile.id === targetId)
      if (hit) return hit
    }
    return chartData.curves[0] ?? null
  })

  // Log-slider transforms for N (1..10000) and W (0.001..100)
  const logN = $derived(Math.log10(Math.max(1, params.runs)))
  const logW = $derived(Math.log10(Math.max(0.001, params.workSec)))

  function onEditsInput(ev: Event) {
    const val = Math.round(Number((ev.currentTarget as HTMLInputElement).value))
    onChangeParams({ ...params, edits: Math.max(0, val) })
  }

  function onRunsInput(ev: Event) {
    const exp = Number((ev.currentTarget as HTMLInputElement).value)
    const raw = Math.pow(10, exp)
    const snapped = raw < 10 ? Math.round(raw) : raw < 100 ? Math.round(raw / 5) * 5 : raw < 1000 ? Math.round(raw / 25) * 25 : Math.round(raw / 100) * 100
    onChangeParams({ ...params, runs: Math.max(1, snapped) })
  }

  function onWorkInput(ev: Event) {
    const exp = Number((ev.currentTarget as HTMLInputElement).value)
    const val = +Math.pow(10, exp).toPrecision(2)
    onChangeParams({ ...params, workSec: Math.max(0.001, val) })
  }

  const displayedRows = $derived(showAllRows ? ranked : ranked.slice(0, 10))
</script>

<div class="crossover-wrap">
  <!-- Preset Pills + Sweep Axis + Assurance Floor -->
  <div class="cx-controls">
    <div class="cx-presets" role="group" aria-label="Use-case presets">
      {#each AMORTIZATION_PRESETS as preset (preset.id)}
        <button
          type="button"
          class="cx-pill"
          class:active={activePresetId === preset.id}
          title={preset.description}
          onclick={() => onSelectPreset(preset)}
        >{compactPhone ? preset.short : preset.label}</button>
      {/each}
    </div>

    <div class="cx-toggles">
      <div class="cx-seg mono" role="group" aria-label="Sweep X axis">
        <button
          type="button"
          class="mini-btn"
          class:active={sweepAxis === 'workSec'}
          onclick={() => onChangeSweep('workSec')}
        >Sweep W</button>
        <button
          type="button"
          class="mini-btn"
          class:active={sweepAxis === 'runs'}
          onclick={() => onChangeSweep('runs')}
        >Sweep N</button>
      </div>
      <label class="cx-check mono" title="Filter to high-assurance languages (Assurance ≥ 65)">
        <input
          type="checkbox"
          checked={assuranceFloorOn}
          onchange={ev => onToggleAssuranceFloor((ev.currentTarget as HTMLInputElement).checked)}
        />
        Assur ≥ 65
      </label>
    </div>
  </div>

  <!-- Sliders for E, N, W -->
  <div class="cx-sliders">
    <label class="cx-slider">
      <span class="cx-sl-head">
        <span>Edits (<code>E</code>)</span>
        <strong class="mono">{params.edits}</strong>
      </span>
      <input
        type="range"
        min="0"
        max="200"
        step="1"
        value={Math.min(200, params.edits)}
        oninput={onEditsInput}
        aria-label="Edits (E)"
      />
    </label>
    <label class="cx-slider">
      <span class="cx-sl-head">
        <span>Runs (<code>N</code>)</span>
        <strong class="mono">{params.runs.toLocaleString()}</strong>
      </span>
      <input
        type="range"
        min="0"
        max="4"
        step="0.02"
        value={Math.max(0, Math.min(4, logN))}
        oninput={onRunsInput}
        aria-label="Runs (N)"
      />
    </label>
    <label class="cx-slider">
      <span class="cx-sl-head">
        <span>Work/run (<code>W</code>)</span>
        <strong class="mono">{fmtDurationSec(params.workSec)}</strong>
      </span>
      <input
        type="range"
        min="-3"
        max="2"
        step="0.02"
        value={Math.max(-3, Math.min(2, logW))}
        oninput={onWorkInput}
        aria-label="Work per run (W)"
      />
    </label>
  </div>

  <!-- Responsive Log-Log Crossover SVG -->
  <svg
    class="cx-svg"
    viewBox={`0 0 ${W} ${H}`}
    role="img"
    aria-label={`Amortized total time crossover chart sweeping ${sweepAxis === 'workSec' ? 'compute work per run W' : 'invocations N'}`}
    onmouseleave={() => { hoveredCross = null }}
  >
    {#each yTicks as yt}
      {@const y = pxY(yt)}
      <line x1={PAD.l} y1={y} x2={W - PAD.r} y2={y} class="gridline" />
      <text x={PAD.l - 7} y={y + 3.5} text-anchor="end" class="ax-tick">{fmtDurationSec(yt)}</text>
    {/each}
    {#each xTicks as xt}
      {@const x = pxX(xt)}
      <line x1={x} y1={PAD.t} x2={x} y2={H - PAD.b} class="gridline" />
      <text x={x} y={H - PAD.b + 15} text-anchor="middle" class="ax-tick">{fmtSweepTick(xt, sweepAxis)}</text>
    {/each}

    <text x={(PAD.l + W - PAD.r) / 2} y={H - 6} text-anchor="middle" class="ax-title">
      {sweepAxis === 'workSec'
        ? 'WORK PER RUN W (C-EQUIV SECONDS, LOG) →'
        : 'NUMBER OF INVOCATIONS N (LOG) →'}
    </text>
    <text x={12} y={H / 2} transform={`rotate(-90 12 ${H / 2})`} text-anchor="middle" class="ax-title">
      TOTAL TIME (LOG · LOWER IS FASTER)
    </text>
    <text x={PAD.l + 4} y={12} text-anchor="start" class="ax-ideal">↓ LOWER CURVE = FASTER AMORTIZED TOTAL TIME</text>

    <!-- Current Operating Point Reference Line -->
    {#if currentXInRange}
      <line x1={currentXPx} y1={PAD.t} x2={currentXPx} y2={H - PAD.b} class="cx-ref-line" />
      <text
        x={Math.min(W - PAD.r - 4, Math.max(PAD.l + 4, currentXPx))}
        y={PAD.t - 6}
        text-anchor="middle"
        class="cx-ref-lbl"
      >{sweepAxis === 'workSec' ? `W=${fmtSweepTick(params.workSec, 'workSec')}` : `N=${params.runs}`}</text>
    {/if}

    {#if chartData.curves.length === 0}
      <text x={(PAD.l + W - PAD.r) / 2} y={H / 2} text-anchor="middle" class="pt-lbl bold">
        No languages match the current filters
      </text>
    {/if}

    <!-- Amortization Curves -->
    {#each chartData.curves as c (c.profile.id)}
      {@const col = curveColor(c.profile)}
      {@const isPin = pinnedLangId === c.profile.id}
      {@const isHov = hoveredLangId === c.profile.id}
      {@const active = isPin || isHov}
      {@const dimmed = (hoveredLangId != null && !isHov) || (hoveredCross != null && hoveredCross.langA !== c.profile.id && hoveredCross.langB !== c.profile.id)}
      {@const dPath = c.points.map((pt, i) => `${i === 0 ? 'M' : 'L'}${pxX(pt.x).toFixed(1)},${pxY(pt.y).toFixed(1)}`).join(' ')}
      <g
        class="pt-g"
        role="button"
        tabindex="0"
        aria-label={`Inspect ${c.profile.label} (${fmtDurationSec(c.atCurrent.totalSec)})`}
        opacity={active ? 1 : dimmed ? 0.24 : c.profile.isDisp ? 0.96 : 0.82}
        onmouseenter={() => onHoverLang(c.profile.id)}
        onmouseleave={() => { if (hoveredLangId === c.profile.id) onHoverLang(null) }}
        onclick={() => onPinLang(c.profile.id)}
        onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); onPinLang(c.profile.id) } }}
      >
        <!-- Wide invisible hit target for effortless hovering -->
        <path d={dPath} fill="none" stroke="transparent" stroke-width="11" />
        <path
          d={dPath}
          fill="none"
          stroke={col}
          stroke-width={active ? 2.8 : c.profile.isDisp ? 2.3 : 1.65}
          stroke-dasharray={c.profile.isIdeal ? '5 3' : !c.profile.isCompiled ? '6 2.5' : undefined}
          stroke-linecap="round"
          stroke-linejoin="round"
        />
        {#if currentXInRange}
          {@const cy = pxY(c.atCurrent.totalSec)}
          {#if c.profile.isDisp}
            <rect
              x={currentXPx - (active ? 4.5 : 3.5)}
              y={cy - (active ? 4.5 : 3.5)}
              width={active ? 9 : 7}
              height={active ? 9 : 7}
              fill={c.profile.isIdeal ? 'var(--bg-elev)' : col}
              stroke={isPin ? 'var(--fg)' : col}
              stroke-width={isPin ? 1.8 : 1.3}
            />
          {:else}
            <circle
              cx={currentXPx}
              cy={cy}
              r={active ? 4.3 : 3}
              fill={col}
              stroke={isPin ? 'var(--fg)' : 'var(--bg-elev)'}
              stroke-width={isPin ? 1.6 : 1}
            />
          {/if}
        {/if}
      </g>
    {/each}

    <!-- Exact Break-Even Crossover Diamonds -->
    {#each visibleIntersections as mk (`${mk.hit.langA}:${mk.hit.langB}`)}
      {@const isCrossHov = hoveredCross?.langA === mk.hit.langA && hoveredCross?.langB === mk.hit.langB}
      <g
        class="cx-cross"
        role="button"
        tabindex="0"
        aria-label={`Break-even ${shortName(mk.hit.labelA)} vs ${shortName(mk.hit.labelB)} at ${fmtSweepTick(mk.hit.x, mk.hit.sweepAxis)}`}
        onmouseenter={() => (hoveredCross = mk.hit)}
        onmouseleave={() => { if (hoveredCross === mk.hit) hoveredCross = null }}
        onclick={() => onPinLang(mk.hit.fasterAfter)}
        onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); onPinLang(mk.hit.fasterAfter) } }}
      >
        <polygon
          points={`${mk.x},${mk.y - (isCrossHov ? 6 : 4.6)} ${mk.x + (isCrossHov ? 6 : 4.6)},${mk.y} ${mk.x},${mk.y + (isCrossHov ? 6 : 4.6)} ${mk.x - (isCrossHov ? 6 : 4.6)},${mk.y}`}
          fill="var(--bg-elev)"
          stroke={isCrossHov ? 'var(--accent)' : 'var(--fg)'}
          stroke-width={isCrossHov ? 2 : 1.35}
        />
      </g>
    {/each}

    <!-- Right-Gutter De-Collided Curve Labels -->
    {#each rightLabels as lb (lb.profile.id)}
      {@const active = pinnedLangId === lb.profile.id || hoveredLangId === lb.profile.id}
      <g
        class="pt-g"
        role="button"
        tabindex="0"
        aria-label={`Select ${lb.profile.label}`}
        onmouseenter={() => onHoverLang(lb.profile.id)}
        onmouseleave={() => { if (hoveredLangId === lb.profile.id) onHoverLang(null) }}
        onclick={() => onPinLang(lb.profile.id)}
        onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); onPinLang(lb.profile.id) } }}
      >
        <text
          x={W - PAD.r + 6}
          y={lb.y + 3.2}
          text-anchor="start"
          class="cx-end-lbl"
          class:bold={active || lb.profile.isDisp}
          fill={active || lb.profile.isDisp ? lb.color : 'var(--fg-muted)'}
          opacity={hoveredLangId && hoveredLangId !== lb.profile.id ? 0.35 : 1}
        >{shortName(lb.profile.label)}</text>
      </g>
    {/each}
  </svg>

  <!-- Live Breakdown / Crossover Callout Strip -->
  {#if hoveredCross}
    <div class="cx-callout mono">
      <span class="kicker">BREAK-EVEN</span>
      <strong>{shortName(hoveredCross.labelA)} ↔ {shortName(hoveredCross.labelB)}</strong>
      <span>at {hoveredCross.sweepAxis === 'workSec' ? `W = ${fmtDurationSec(hoveredCross.x)}` : `N = ${Math.round(hoveredCross.x).toLocaleString()} runs`} ({fmtDurationSec(hoveredCross.y)} total)</span>
      <span class="muted">
        {shortName(hoveredCross.fasterBefore === hoveredCross.langA ? hoveredCross.labelA : hoveredCross.labelB)} faster left ·
        {shortName(hoveredCross.fasterAfter === hoveredCross.langA ? hoveredCross.labelA : hoveredCross.labelB)} faster right
      </span>
    </div>
  {:else if focusCurve}
    {@const b = focusCurve.atCurrent}
    <div class="cx-callout mono">
      <span class="cx-call-head">
        <LangLogo id={focusCurve.profile.id} size={14} />
        <strong class:ok={focusCurve.profile.isDisp}>{focusCurve.profile.label}</strong>
        <strong class="cx-tot">{fmtDurationSec(b.totalSec)}</strong>
        <span class="muted cx-parts">
          <span class="dot c-cold"></span>Cold {fmtDurationSec(b.coldSec)}
          + <span class="dot c-edits"></span>Edits {fmtDurationSec(b.editsSec)}
          + <span class="dot c-start"></span>Startup {fmtDurationSec(b.startupSec)}
          + <span class="dot c-comp"></span>Compute {fmtDurationSec(b.computeSec)}
        </span>
      </span>
      <div class="cx-stack-bar" aria-hidden="true">
        {#if b.shares.cold > 0.002}<span class="seg c-cold" style={`width:${(b.shares.cold * 100).toFixed(1)}%`}></span>{/if}
        {#if b.shares.edits > 0.002}<span class="seg c-edits" style={`width:${(b.shares.edits * 100).toFixed(1)}%`}></span>{/if}
        {#if b.shares.startup > 0.002}<span class="seg c-start" style={`width:${(b.shares.startup * 100).toFixed(1)}%`}></span>{/if}
        {#if b.shares.compute > 0.002}<span class="seg c-comp" style={`width:${(b.shares.compute * 100).toFixed(1)}%`}></span>{/if}
      </div>
    </div>
  {/if}

  <!-- Legend + Formula Hint -->
  <div class="cx-legend mono muted">
    <span>Total = T<sub>cold</sub> + E·T<sub>incr</sub> + N·(T<sub>startup</sub> + W·T<sub>steady</sub>)</span>
    <span class="cx-leg-keys">
      <span><span class="dot c-cold"></span>Cold</span>
      <span><span class="dot c-edits"></span>Edits</span>
      <span><span class="dot c-start"></span>Startup</span>
      <span><span class="dot c-comp"></span>Compute</span>
      <span>◇ Break-even · dashed = zero-build runtime</span>
    </span>
  </div>

  <!-- Compact Ranked Breakdown Table -->
  {#if ranked.length > 0}
    <div class="cx-tbl-wrap">
      <table class="cx-tbl">
        <thead>
          <tr>
            <th>#</th>
            <th>Language</th>
            <th class="r">Total</th>
            <th class="r">Cold</th>
            <th class="r">Edits</th>
            <th class="r">Startup</th>
            <th class="r">Compute</th>
            <th class="cx-bar-col">Split</th>
          </tr>
        </thead>
        <tbody>
          {#each displayedRows as row, idx (row.profile.id)}
            {@const b = row.breakdown}
            <tr
              class:disp-row={row.profile.isDisp}
              class:sel-row={pinnedLangId === row.profile.id}
              onmouseenter={() => onHoverLang(row.profile.id)}
              onmouseleave={() => { if (hoveredLangId === row.profile.id) onHoverLang(null) }}
              onclick={() => onPinLang(row.profile.id)}
            >
              <td class="mono muted">{idx + 1}</td>
              <td>
                <span class="cx-lang">
                  <LangLogo id={row.profile.id} size={14} />
                  <span class="mono" class:disp-bold={row.profile.isDisp}>{shortName(row.profile.label)}</span>
                  <span class="cx-assur mono">{Math.round(row.profile.assurance)}</span>
                </span>
              </td>
              <td class="r mono bold" class:ok={idx === 0 || row.profile.isDisp}>{fmtDurationSec(b.totalSec)}</td>
              <td class="r mono muted">{b.coldSec > 0 ? fmtDurationSec(b.coldSec) : '0'}</td>
              <td class="r mono muted">{b.editsSec > 0 ? fmtDurationSec(b.editsSec) : '0'}</td>
              <td class="r mono muted">{fmtDurationSec(b.startupSec)}</td>
              <td class="r mono muted">{fmtDurationSec(b.computeSec)}</td>
              <td class="cx-bar-col">
                <div class="cx-mini-bar" title={`Cold ${Math.round(b.shares.cold * 100)}% · Edits ${Math.round(b.shares.edits * 100)}% · Startup ${Math.round(b.shares.startup * 100)}% · Compute ${Math.round(b.shares.compute * 100)}%`}>
                  {#if b.shares.cold > 0.005}<span class="seg c-cold" style={`width:${(b.shares.cold * 100).toFixed(1)}%`}></span>{/if}
                  {#if b.shares.edits > 0.005}<span class="seg c-edits" style={`width:${(b.shares.edits * 100).toFixed(1)}%`}></span>{/if}
                  {#if b.shares.startup > 0.005}<span class="seg c-start" style={`width:${(b.shares.startup * 100).toFixed(1)}%`}></span>{/if}
                  {#if b.shares.compute > 0.005}<span class="seg c-comp" style={`width:${(b.shares.compute * 100).toFixed(1)}%`}></span>{/if}
                </div>
              </td>
            </tr>
          {/each}
        </tbody>
      </table>
      {#if ranked.length > 10}
        <div class="cx-tbl-foot">
          <button type="button" class="mini-btn" onclick={() => (showAllRows = !showAllRows)}>
            {showAllRows ? 'Show top 10' : `Show all ${ranked.length} languages`}
          </button>
        </div>
      {/if}
    </div>
  {/if}
</div>

<style>
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .muted { color: var(--fg-muted); }
  .bold { font-weight: 600; }
  .r { text-align: right; }
  .ok { color: var(--ok); }
  .disp-bold { font-weight: 600; color: var(--ok); }
  .kicker {
    font-family: var(--font-mono);
    font-size: 0.64rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
  }

  .crossover-wrap { display: flex; flex-direction: column; gap: 0.45rem; }

  .cx-controls {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.4rem 0.6rem;
    padding-bottom: 0.35rem;
    border-bottom: 1px solid var(--border);
  }
  .cx-presets { display: flex; flex-wrap: wrap; gap: 0.28rem; }
  .cx-pill {
    padding: 0.24rem 0.56rem;
    font-size: 0.74rem;
    border: 1px solid var(--border-strong);
    border-radius: 5px;
    background: var(--bg);
    color: var(--fg-muted);
    cursor: pointer;
    font-family: inherit;
    white-space: nowrap;
  }
  .cx-pill:hover { color: var(--fg); background: var(--bg-panel); }
  .cx-pill.active {
    background: color-mix(in oklab, var(--accent) 13%, var(--bg-elev));
    border-color: var(--accent);
    color: var(--fg);
    font-weight: 600;
  }

  .cx-toggles { display: inline-flex; align-items: center; gap: 0.5rem; flex-wrap: wrap; }
  .cx-seg { display: inline-flex; }
  .cx-seg .mini-btn + .mini-btn { margin-left: -1px; }
  .mini-btn {
    padding: 0.16rem 0.44rem;
    font-family: var(--font-mono);
    font-size: 0.68rem;
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg-muted);
    cursor: pointer;
  }
  .mini-btn:hover { color: var(--fg); border-color: var(--border-strong); }
  .mini-btn.active { color: var(--fg); border-color: var(--accent); font-weight: 600; }

  .cx-check {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    font-size: 0.7rem;
    color: var(--fg-muted);
    cursor: pointer;
    white-space: nowrap;
  }
  .cx-check input { accent-color: var(--accent); width: 14px; height: 14px; margin: 0; }

  .cx-sliders {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.55rem;
    padding: 0.2rem 0 0.15rem;
  }
  @media (max-width: 620px) { .cx-sliders { grid-template-columns: 1fr; gap: 0.35rem; } }
  .cx-slider { display: flex; flex-direction: column; gap: 0.18rem; font-size: 0.73rem; color: var(--fg-muted); }
  .cx-sl-head { display: flex; justify-content: space-between; align-items: baseline; }
  .cx-sl-head strong { color: var(--fg); font-size: 0.75rem; }
  .cx-slider input[type='range'] { width: 100%; accent-color: var(--accent); margin: 0; cursor: pointer; }

  .cx-svg { display: block; width: 100%; height: auto; }
  .gridline { stroke: var(--border); stroke-dasharray: 3 4; }
  .ax-tick { fill: var(--fg-faint); font-family: var(--font-mono); font-size: 9.2px; }
  .ax-title { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9px; letter-spacing: 0.04em; }
  .ax-ideal { fill: var(--ok); font-family: var(--font-mono); font-size: 8.6px; font-weight: 600; letter-spacing: 0.04em; }
  .pt-g { cursor: pointer; }
  .pt-lbl { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; }
  .cx-ref-line { stroke: var(--accent); stroke-width: 1.1; stroke-dasharray: 4 3; opacity: 0.7; }
  .cx-ref-lbl { fill: var(--accent); font-family: var(--font-mono); font-size: 8.8px; font-weight: 600; }
  .cx-cross { cursor: pointer; }
  .cx-end-lbl { font-family: var(--font-mono); font-size: 9.2px; cursor: pointer; }
  .cx-end-lbl.bold { font-weight: 700; }

  .cx-callout {
    display: flex;
    flex-direction: column;
    gap: 0.28rem;
    padding: 0.38rem 0.52rem;
    border: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.71rem;
  }
  .cx-call-head { display: flex; flex-wrap: wrap; align-items: center; gap: 0.35rem 0.45rem; }
  .cx-tot { color: var(--fg); }
  .cx-parts { display: inline-flex; flex-wrap: wrap; align-items: center; gap: 0.25rem; font-size: 0.68rem; }

  .cx-stack-bar, .cx-mini-bar {
    display: flex;
    height: 5px;
    width: 100%;
    border-radius: 2px;
    overflow: hidden;
    background: var(--bg-panel);
  }
  .cx-mini-bar { height: 6px; min-width: 48px; }
  .seg { display: block; height: 100%; }
  .dot { display: inline-block; width: 7px; height: 7px; border-radius: 2px; vertical-align: middle; margin-right: 2px; }
  .c-cold { background: #6366f1; }
  .c-edits { background: #f59e0b; }
  .c-start { background: #06b6d4; }
  .c-comp { background: #10b981; }

  .cx-legend {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    gap: 0.25rem 0.6rem;
    font-size: 0.66rem;
  }
  .cx-leg-keys { display: inline-flex; flex-wrap: wrap; gap: 0.45rem; align-items: center; }

  .cx-tbl-wrap { overflow-x: auto; border: 1px solid var(--border); margin-top: 0.1rem; }
  .cx-tbl { width: 100%; border-collapse: collapse; font-size: 0.74rem; }
  .cx-tbl th {
    text-align: left;
    padding: 0.34rem 0.45rem;
    font-family: var(--font-mono);
    font-size: 0.64rem;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
    border-bottom: 1px solid var(--border-strong);
    white-space: nowrap;
  }
  .cx-tbl th.r { text-align: right; }
  .cx-tbl td { padding: 0.32rem 0.45rem; border-bottom: 1px solid var(--border); white-space: nowrap; }
  .cx-tbl tbody tr { cursor: pointer; }
  .cx-tbl tbody tr:last-child td { border-bottom: none; }
  .cx-tbl tbody tr:hover td { background: var(--bg-panel); }
  .cx-tbl tbody tr.disp-row td { background: color-mix(in oklab, var(--ok) 6%, transparent); }
  .cx-tbl tbody tr.sel-row td { box-shadow: inset 2px 0 0 var(--accent); }
  .cx-lang { display: inline-flex; align-items: center; gap: 0.3rem; }
  .cx-assur { font-size: 0.6rem; color: var(--fg-faint); padding: 0 3px; border: 1px solid var(--border); border-radius: 3px; }
  .cx-bar-col { width: 64px; }
  .cx-tbl-foot {
    padding: 0.32rem 0.45rem;
    border-top: 1px solid var(--border);
    display: flex;
    justify-content: center;
  }
</style>
