<script lang="ts">
  // Compact, frameless disp-over-time scrubber seated directly under Radar.
  // Blends into the page canvas in the same thin SVG style as Radar.svelte;
  // scrubbing (hover preview, click/drag/slider/arrows to pin) updates Radar live.
  import AxisIcon, { AXIS_COLOR } from './AxisIcon.svelte'
  import { AXIS_IDS, type AxisId, type HistoryPoint, type Score } from './types'

  interface Props {
    dispTheory: Record<AxisId, Score>
    points: HistoryPoint[]
    activeIdx: number
    onchange: (idx: number) => void
  }
  let { dispTheory, points, activeIdx, onchange }: Props = $props()

  type ScaleMode = 'milestone' | '2026' | 'all'
  type SeriesId = 'avg' | AxisId

  const SERIES: { id: SeriesId; label: string; color: string; avg?: boolean }[] = [
    { id: 'avg', label: 'Avg', color: 'var(--cmp-0)', avg: true },
    { id: 'G1', label: 'G1', color: AXIS_COLOR.G1 },
    { id: 'G2', label: 'G2', color: AXIS_COLOR.G2 },
    { id: 'G3', label: 'G3', color: AXIS_COLOR.G3 },
    { id: 'G4', label: 'G4', color: AXIS_COLOR.G4 },
    { id: 'G5', label: 'G5', color: AXIS_COLOR.G5 }
  ]

  let mode = $state<ScaleMode>('milestone')
  let pinnedIdx = $state(-1)
  let hoverIdx = $state<number | null>(null)
  let dragging = $state(false)
  let hidden = $state<Record<string, boolean>>({})

  const avgOf = (scores: Record<AxisId, Score>) =>
    Math.round(AXIS_IDS.reduce((s, id) => s + (scores[id]?.pct ?? 0), 0) / AXIS_IDS.length)

  const theoryAvg = $derived(avgOf(dispTheory))

  const visible = $derived(
    mode === '2026' ? points.filter((p) => p.date >= '2026-01-01') : points
  )

  const effectivePinned = $derived(
    pinnedIdx >= 0 && pinnedIdx < points.length && visible.includes(points[pinnedIdx])
      ? pinnedIdx
      : points.indexOf(visible[visible.length - 1] ?? points[points.length - 1])
  )

  const displayIdx = $derived(
    hoverIdx != null && hoverIdx >= 0 && hoverIdx < points.length && visible.includes(points[hoverIdx])
      ? hoverIdx
      : effectivePinned
  )

  $effect(() => {
    if (displayIdx >= 0 && displayIdx !== activeIdx) onchange(displayIdx)
  })

  const active = $derived(points[displayIdx] ?? points[points.length - 1])
  const visPos = $derived(Math.max(0, visible.indexOf(active)))

  const MONTHS = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec']
  function shortDate(iso: string): string {
    const [y, m, d] = iso.split('-').map(Number)
    if (mode === '2026') return `${MONTHS[m - 1]} ${d}`
    return y === 2026 && m >= 11 ? `${MONTHS[m - 1]} ${d}` : `${MONTHS[m - 1]} '${String(y).slice(2)}`
  }

  function valOf(p: HistoryPoint, id: SeriesId): number {
    return id === 'avg' ? avgOf(p.scores) : (p.scores[id]?.pct ?? 0)
  }

  function toggleSeries(id: SeriesId): void {
    hidden = { ...hidden, [id]: !hidden[id] }
  }

  function pinVisible(pos: number): void {
    const clamped = Math.max(0, Math.min(visible.length - 1, pos))
    const p = visible[clamped]
    if (!p) return
    hoverIdx = null
    pinnedIdx = points.indexOf(p)
  }

  // ---- Thin SVG timeline matching Radar.svelte ----
  const W = 330
  const H = 114
  const PAD = { l: 26, r: 8, t: 8, b: 20 }
  const PW = W - PAD.l - PAD.r
  const PH = H - PAD.t - PAD.b

  const toMs = (iso: string) => Date.parse(`${iso}T00:00:00Z`)

  function xAt(p: HistoryPoint, i: number, arr: HistoryPoint[]): number {
    if (mode === 'milestone') {
      return PAD.l + (arr.length <= 1 ? PW / 2 : (i / (arr.length - 1)) * PW)
    }
    const minT = mode === '2026' ? toMs('2026-03-01') : toMs(arr[0].date)
    const maxT = toMs(arr[arr.length - 1].date)
    return PAD.l + ((toMs(p.date) - minT) / Math.max(1, maxT - minT)) * PW
  }

  const yAt = (v: number) => PAD.t + PH - (v / 100) * PH

  function pathFor(id: SeriesId, arr: HistoryPoint[]): string {
    return arr.map((p, i) => `${i === 0 ? 'M' : 'L'}${xAt(p, i, arr).toFixed(1)},${yAt(valOf(p, id)).toFixed(1)}`).join(' ')
  }

  function areaForAvg(arr: HistoryPoint[]): string {
    if (!arr.length) return ''
    const base = yAt(0).toFixed(1)
    const firstX = xAt(arr[0], 0, arr).toFixed(1)
    const lastX = xAt(arr[arr.length - 1], arr.length - 1, arr).toFixed(1)
    return `${pathFor('avg', arr)} L${lastX},${base} L${firstX},${base} Z`
  }

  function nearestGlobalIdx(ev: PointerEvent, svg: SVGSVGElement): number {
    const rect = svg.getBoundingClientRect()
    const svgX = ((ev.clientX - rect.left) / Math.max(1, rect.width)) * W
    let best = 0
    let bestDist = Infinity
    visible.forEach((p, i) => {
      const d = Math.abs(xAt(p, i, visible) - svgX)
      if (d < bestDist) {
        bestDist = d
        best = i
      }
    })
    return points.indexOf(visible[best] ?? points[points.length - 1])
  }

  function onSvgPointerDown(ev: PointerEvent): void {
    const svg = ev.currentTarget as SVGSVGElement
    svg.setPointerCapture(ev.pointerId)
    dragging = true
    const idx = nearestGlobalIdx(ev, svg)
    hoverIdx = null
    pinnedIdx = idx
  }

  function onSvgPointerMove(ev: PointerEvent): void {
    const svg = ev.currentTarget as SVGSVGElement
    const idx = nearestGlobalIdx(ev, svg)
    if (dragging) {
      hoverIdx = null
      pinnedIdx = idx
    } else {
      hoverIdx = idx
    }
  }

  function onSvgPointerUp(ev: PointerEvent): void {
    if (!dragging) return
    dragging = false
    const svg = ev.currentTarget as SVGSVGElement
    if (svg.hasPointerCapture(ev.pointerId)) svg.releasePointerCapture(ev.pointerId)
  }

  function onSvgPointerLeave(): void {
    if (!dragging) hoverIdx = null
  }

  function showXLabel(i: number, arr: HistoryPoint[]): boolean {
    if (i === 0 || i === arr.length - 1) return true
    if (mode === 'milestone') return i === Math.floor(arr.length / 2)
    const x = xAt(arr[i], i, arr)
    const firstX = xAt(arr[0], 0, arr)
    const lastX = xAt(arr[arr.length - 1], arr.length - 1, arr)
    return i === Math.floor(arr.length / 2) && x - firstX > 52 && lastX - x > 52
  }

  const drawOrder = [...SERIES.filter((s) => !s.avg), ...SERIES.filter((s) => s.avg)]
</script>

{#if points.length}
  <figure class="hist" aria-label="disp progress across git milestones">
    <div class="bar">
      <div class="legend" role="group" aria-label="Toggle series">
        {#each SERIES as s (s.id)}
          <button class="leg" class:off={!!hidden[s.id]} aria-pressed={!hidden[s.id]} onclick={() => toggleSeries(s.id)}>
            {#if s.id === 'avg'}
              <i class="sw" style:background={s.color} aria-hidden="true"></i>
            {:else}
              <AxisIcon id={s.id} size={10.5} color={s.color} />
            {/if}
            {s.label}
          </button>
        {/each}
      </div>
      <div class="scale" role="tablist" aria-label="Timeline spacing">
        <button role="tab" aria-selected={mode === 'milestone'} class:on={mode === 'milestone'} onclick={() => (mode = 'milestone')}>Steps</button>
        <button role="tab" aria-selected={mode === '2026'} class:on={mode === '2026'} onclick={() => (mode = '2026')}>2026</button>
        <button role="tab" aria-selected={mode === 'all'} class:on={mode === 'all'} onclick={() => (mode = 'all')}>All</button>
      </div>
    </div>

    <svg
      class="spark"
      class:dragging
      viewBox="0 0 {W} {H}"
      role="img"
      aria-label="disp progress across G1 to G5 over git history; scrub to update radar above"
      onpointerdown={onSvgPointerDown}
      onpointermove={onSvgPointerMove}
      onpointerup={onSvgPointerUp}
      onpointercancel={onSvgPointerUp}
      onpointerleave={onSvgPointerLeave}
    >
      {#each [0, 50, 100] as v (v)}
        {@const y = yAt(v)}
        <line class="grid" class:outer={v === 100} x1={PAD.l} y1={y} x2={W - PAD.r} y2={y} />
        <text class="y-lbl" x={PAD.l - 5} y={y + 3} text-anchor="end">{v}%</text>
      {/each}

      <line class="theory-line" x1={PAD.l} y1={yAt(theoryAvg)} x2={W - PAD.r} y2={yAt(theoryAvg)} />

      {#if !hidden.avg}
        <path class="avg-area" d={areaForAvg(visible)} />
      {/if}

      {#each visible as p, i (p.commit)}
        {#if p === active}
          <line class="cursor" x1={xAt(p, i, visible)} y1={PAD.t} x2={xAt(p, i, visible)} y2={PAD.t + PH} />
        {/if}
      {/each}

      {#each drawOrder as s (s.id)}
        {#if !hidden[s.id]}
          <path class="line" class:avg={s.avg} stroke={s.color} d={pathFor(s.id, visible)} />
        {/if}
      {/each}

      {#each visible as p, i (p.commit)}
        {@const x = xAt(p, i, visible)}
        {@const isSel = p === active}
        {#each drawOrder as s (s.id)}
          {#if !hidden[s.id]}
            <circle
              class="pt"
              cx={x}
              cy={yAt(valOf(p, s.id))}
              r={s.avg ? (isSel ? 3.8 : 2.3) : (isSel ? 2.5 : 1.5)}
              fill={s.color}
            />
          {/if}
        {/each}
        {#if showXLabel(i, visible)}
          <text
            class="x-lbl"
            class:sel={isSel}
            x={x}
            y={H - 4}
            text-anchor={i === 0 ? 'start' : i === visible.length - 1 ? 'end' : 'middle'}
          >
            {shortDate(p.date)}
          </text>
        {/if}
      {/each}
    </svg>

    <div class="scrub">
      <button class="step" onclick={() => pinVisible(visPos - 1)} disabled={visPos <= 0} aria-label="Previous milestone">‹</button>
      <input
        type="range"
        min="0"
        max={Math.max(0, visible.length - 1)}
        step="1"
        value={visPos}
        aria-label="Scrub disp history timeline"
        oninput={(e) => pinVisible(Number((e.currentTarget as HTMLInputElement).value))}
      />
      <button class="step" onclick={() => pinVisible(visPos + 1)} disabled={visPos >= visible.length - 1} aria-label="Next milestone">›</button>
    </div>

    {#if active}
      <figcaption class="cap" aria-live="polite">
        <div class="cap-row">
          <span class="cap-title">{active.milestone}</span>
          <span class="cap-avg">{avgOf(active.scores)}%</span>
        </div>
        <div class="cap-meta">
          <span>{active.date}</span>
          <span>·</span>
          <a href={active.commitUrl} target="_blank" rel="noopener">{active.commit.slice(0, 12)}</a>
        </div>
        <p class="cap-note">{@html active.noteHtml}</p>
      </figcaption>
    {/if}
  </figure>
{/if}

<style>
  .hist {
    margin: 0.85rem 0 0;
    padding: 0;
  }

  .bar {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem;
    margin-bottom: 0.2rem;
  }
  .legend {
    display: flex;
    flex-wrap: wrap;
    gap: 0.12rem 0.36rem;
    font-size: 0.67rem;
    color: var(--fg-muted);
  }
  .leg {
    display: inline-flex;
    align-items: center;
    gap: 0.24em;
    background: none;
    border: 0;
    padding: 0.05rem 0.1rem;
    border-radius: 4px;
    font: inherit;
    color: inherit;
    cursor: pointer;
  }
  .leg:hover {
    color: var(--fg);
  }
  .leg.off {
    opacity: 0.3;
    text-decoration: line-through;
  }
  .sw {
    display: inline-block;
    width: 8px;
    height: 2.5px;
    border-radius: 2px;
  }

  .scale {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    flex: none;
  }
  .scale button {
    border: 0;
    border-bottom: 1.5px solid transparent;
    background: none;
    color: var(--fg-faint);
    font: 500 0.66rem var(--font-body);
    padding: 0.05rem 0.05rem;
    cursor: pointer;
  }
  .scale button:hover {
    color: var(--fg-muted);
  }
  .scale button.on {
    color: var(--accent);
    border-bottom-color: var(--accent);
    font-weight: 600;
  }

  .spark {
    display: block;
    width: 100%;
    height: auto;
    cursor: ew-resize;
    touch-action: none;
    user-select: none;
  }
  .spark.dragging {
    cursor: grabbing;
  }
  .grid {
    stroke: var(--border);
    stroke-width: 1;
  }
  .grid.outer {
    stroke: var(--border-strong);
  }
  .y-lbl {
    font: 8.5px var(--font-mono);
    fill: var(--fg-faint);
  }
  .x-lbl {
    font: 8.5px var(--font-body);
    fill: var(--fg-faint);
  }
  .x-lbl.sel {
    fill: var(--fg);
    font-weight: 600;
  }
  .theory-line {
    stroke: var(--cmp-0);
    stroke-width: 1;
    stroke-dasharray: 4 3;
    opacity: 0.45;
  }
  .avg-area {
    fill: var(--cmp-0);
    fill-opacity: 0.08;
  }
  .cursor {
    stroke: var(--border-strong);
    stroke-width: 1;
    stroke-dasharray: 2 2;
  }
  .line {
    fill: none;
    stroke-width: 1.25;
    stroke-linejoin: round;
    stroke-linecap: round;
    opacity: 0.72;
  }
  .line.avg {
    stroke-width: 2;
    opacity: 1;
  }
  .pt {
    stroke: var(--bg);
    stroke-width: 1.2;
  }

  .scrub {
    display: grid;
    grid-template-columns: auto 1fr auto;
    align-items: center;
    gap: 0.3rem;
    margin: 0.25rem 0 0.45rem;
  }
  .scrub input[type='range'] {
    -webkit-appearance: none;
    appearance: none;
    width: 100%;
    height: 14px;
    margin: 0;
    background: transparent;
    cursor: pointer;
    outline: none;
  }
  .scrub input[type='range']::-webkit-slider-runnable-track {
    height: 2px;
    border-radius: 999px;
    background: var(--border-strong);
  }
  .scrub input[type='range']::-webkit-slider-thumb {
    -webkit-appearance: none;
    appearance: none;
    width: 10px;
    height: 10px;
    margin-top: -4px;
    border-radius: 50%;
    background: var(--cmp-0);
    border: 1.5px solid var(--bg);
    cursor: pointer;
  }
  .scrub input[type='range']::-moz-range-track {
    height: 2px;
    border-radius: 999px;
    background: var(--border-strong);
  }
  .scrub input[type='range']::-moz-range-thumb {
    width: 10px;
    height: 10px;
    border-radius: 50%;
    background: var(--cmp-0);
    border: 1.5px solid var(--bg);
    cursor: pointer;
  }
  .scrub input[type='range']:focus-visible {
    outline: 1.5px solid var(--accent);
    outline-offset: 2px;
    border-radius: 4px;
  }
  .step {
    width: 1.15rem;
    height: 1.15rem;
    display: inline-flex;
    align-items: center;
    justify-content: center;
    background: none;
    border: 0;
    border-radius: 4px;
    color: var(--fg-muted);
    font: 500 0.9rem/1 var(--font-body);
    padding: 0;
    cursor: pointer;
  }
  .step:hover:not(:disabled) {
    color: var(--accent);
  }
  .step:disabled {
    opacity: 0.3;
    cursor: default;
  }

  .cap {
    margin: 0;
  }
  .cap-row {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
    gap: 0.45rem;
  }
  .cap-title {
    font-size: 0.78rem;
    font-weight: 600;
    line-height: 1.25;
    color: var(--fg);
  }
  .cap-avg {
    flex: none;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    font-weight: 600;
    color: var(--cmp-0);
  }
  .cap-meta {
    display: flex;
    align-items: center;
    gap: 0.3rem;
    margin-top: 0.1rem;
    font-family: var(--font-mono);
    font-size: 0.67rem;
    color: var(--fg-faint);
  }
  .cap-note {
    margin: 0.25rem 0 0;
    font-size: 0.74rem;
    line-height: 1.42;
    color: var(--fg-faint);
  }
  .cap-note :global(code) {
    font-size: 0.9em;
    color: var(--fg-muted);
  }
</style>
