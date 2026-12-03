<script lang="ts">
  // disp over time: interactive progress chart across git milestones on the
  // five Compare axes (G1–G5), paired with a milestone inspector showing
  // clause dots and a mini-radar snapshot against `disp in theory`.
  import ClauseDots from './ClauseDots.svelte'
  import { AXIS_IDS, type Axis, type AxisId, type HistoryPoint, type Score } from './types'

  interface Props {
    axes: Axis[]
    dispTheory: Record<AxisId, Score>
    points: HistoryPoint[]
  }
  let { axes, dispTheory, points }: Props = $props()

  type ScaleMode = 'milestone' | '2026' | 'all'
  type SeriesId = 'avg' | AxisId

  const SERIES: { id: SeriesId; label: string; color: string; avg?: boolean }[] = [
    { id: 'avg', label: 'Average', color: 'var(--cmp-0)', avg: true },
    { id: 'G1', label: 'G1 Substrate', color: 'var(--hl-number)' },
    { id: 'G2', label: 'G2 Spec', color: 'var(--hl-string)' },
    { id: 'G3', label: 'G3 Trust', color: 'var(--hl-fn)' },
    { id: 'G4', label: 'G4 Execution', color: 'var(--hl-atom)' },
    { id: 'G5', label: 'G5 Search', color: 'var(--hl-kw)' }
  ]

  let mode = $state<ScaleMode>('milestone')
  let selectedIdx = $state(-1)
  let hidden = $state<Record<string, boolean>>({})

  const avgOf = (scores: Record<AxisId, Score>) =>
    Math.round(AXIS_IDS.reduce((s, id) => s + (scores[id]?.pct ?? 0), 0) / AXIS_IDS.length)

  const theoryAvg = $derived(avgOf(dispTheory))

  const visible = $derived(
    mode === '2026' ? points.filter((p) => p.date >= '2026-01-01') : points
  )

  const activeIdx = $derived(
    selectedIdx >= 0 && selectedIdx < points.length && visible.includes(points[selectedIdx])
      ? selectedIdx
      : points.indexOf(visible[visible.length - 1] ?? points[points.length - 1])
  )

  const active = $derived(points[activeIdx] ?? points[points.length - 1])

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

  function stepSelection(delta: number): void {
    const visPos = visible.indexOf(active)
    if (visPos < 0) return
    const next = visible[Math.max(0, Math.min(visible.length - 1, visPos + delta))]
    if (next) selectedIdx = points.indexOf(next)
  }

  // ---- Timeline SVG geometry ----
  const W = 640
  const H = 264
  const PAD = { l: 38, r: 18, t: 18, b: 34 }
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

  function showXLabel(i: number, arr: HistoryPoint[]): boolean {
    if (mode === 'milestone' || i === arr.length - 1) return true
    const x = xAt(arr[i], i, arr)
    const prevX = i > 0 ? xAt(arr[i - 1], i - 1, arr) : -999
    const nextX = i < arr.length - 1 ? xAt(arr[i + 1], i + 1, arr) : 9999
    if (i === arr.length - 2 && nextX - x < 34) return false
    return x - prevX > 44
  }

  function hitBounds(i: number, arr: HistoryPoint[]): { x: number; w: number } {
    const cx = xAt(arr[i], i, arr)
    const left = i === 0 ? PAD.l - 8 : (xAt(arr[i - 1], i - 1, arr) + cx) / 2
    const right = i === arr.length - 1 ? W - PAD.r + 8 : (cx + xAt(arr[i + 1], i + 1, arr)) / 2
    return { x: left, w: Math.max(10, right - left) }
  }

  // ---- Mini-radar geometry (shows selected milestone vs disp in theory) ----
  const MR = 44
  const MR0 = 8
  const MCX = 66
  const MCY = 62
  const mAngle = (i: number) => -Math.PI / 2 + (i * 2 * Math.PI) / AXIS_IDS.length
  const mRad = (v: number) => MR0 + ((MR - MR0) * v) / 100
  const mPt = (i: number, r: number) => [MCX + r * Math.cos(mAngle(i)), MCY + r * Math.sin(mAngle(i))] as const
  const mPoly = (scores: Record<AxisId, Score>) =>
    AXIS_IDS.map((id, i) => mPt(i, mRad(scores[id]?.pct ?? 0)).join(',')).join(' ')
  const mRing = (v: number) => AXIS_IDS.map((_, i) => mPt(i, mRad(v)).join(',')).join(' ')

  const drawOrder = [...SERIES.filter((s) => !s.avg), ...SERIES.filter((s) => s.avg)]
</script>

{#if points.length}
  <section class="history" aria-labelledby="history-heading">
    <header class="hist-head">
      <div class="hist-title">
        <h2 id="history-heading">disp over time</h2>
        <span class="hist-sub">Git milestones scored on the same G1–G5 clauses · hover or click a point</span>
      </div>
      <div class="seg" role="tablist" aria-label="Timeline spacing">
        <button role="tab" aria-selected={mode === 'milestone'} class:on={mode === 'milestone'} onclick={() => (mode = 'milestone')}>
          By milestone
        </button>
        <button role="tab" aria-selected={mode === '2026'} class:on={mode === '2026'} onclick={() => (mode = '2026')}>
          2026
        </button>
        <button role="tab" aria-selected={mode === 'all'} class:on={mode === 'all'} onclick={() => (mode = 'all')}>
          2021–2026
        </button>
      </div>
    </header>

    <div class="legend" role="group" aria-label="Toggle axes">
      {#each SERIES as s (s.id)}
        <button class="leg" class:off={!!hidden[s.id]} aria-pressed={!hidden[s.id]} onclick={() => toggleSeries(s.id)}>
          <i class="sw" class:thick={s.avg} style:background={s.color} aria-hidden="true"></i>{s.label}
        </button>
      {/each}
      <span class="leg static"><i class="sw dashed" aria-hidden="true"></i>disp in theory ({theoryAvg}%)</span>
    </div>

    <div class="hist-grid">
      <div class="chart-col">
        <svg class="timeline" viewBox="0 0 {W} {H}" role="img" aria-label="disp progress across G1 to G5 over git history">
          {#each [0, 25, 50, 75, 100] as v (v)}
            {@const y = yAt(v)}
            <line class="grid" x1={PAD.l} y1={y} x2={W - PAD.r} y2={y} />
            <text class="y-lbl" x={PAD.l - 7} y={y + 3} text-anchor="end">{v}%</text>
          {/each}

          <line class="theory-line" x1={PAD.l} y1={yAt(theoryAvg)} x2={W - PAD.r} y2={yAt(theoryAvg)} />
          <text class="theory-lbl" x={PAD.l + 6} y={yAt(theoryAvg) + 12}>disp in theory avg ({theoryAvg}%)</text>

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
                  r={s.avg ? (isSel ? 5 : 3.4) : (isSel ? 3.5 : 2.3)}
                  fill={s.color}
                />
              {/if}
            {/each}
            {#if showXLabel(i, visible)}
              <text class="x-lbl" class:sel={isSel} x={x} y={H - 10} text-anchor="middle">{shortDate(p.date)}</text>
            {/if}
          {/each}

          {#each visible as p, i (p.commit)}
            {@const b = hitBounds(i, visible)}
            {@const globalIdx = points.indexOf(p)}
            <rect
              class="hit"
              x={b.x}
              y={PAD.t}
              width={b.w}
              height={PH + 24}
              role="button"
              tabindex="0"
              aria-label="{p.milestone} ({p.date}, average {avgOf(p.scores)}%)"
              onmouseenter={() => (selectedIdx = globalIdx)}
              onclick={() => (selectedIdx = globalIdx)}
              onfocus={() => (selectedIdx = globalIdx)}
              onkeydown={(e) => {
                if (e.key === 'ArrowLeft') { e.preventDefault(); stepSelection(-1) }
                if (e.key === 'ArrowRight') { e.preventDefault(); stepSelection(1) }
              }}
            />
          {/each}
        </svg>
      </div>

      {#if active}
        {@const visPos = visible.indexOf(active)}
        <aside class="inspector" aria-live="polite">
          <div class="ins-top">
            <div>
              <h3>{active.milestone}</h3>
              <div class="ins-meta">
                <span>{active.date}</span>
                <span>·</span>
                <a href={active.commitUrl} target="_blank" rel="noopener">{active.commit.slice(0, 12)}</a>
              </div>
            </div>
            <span class="ins-avg" title="Average of G1–G5">{avgOf(active.scores)}%</span>
          </div>

          <p class="ins-note">{@html active.noteHtml}</p>

          <div class="ins-body">
            <ul class="ax-list">
              {#each axes as ax (ax.id)}
                {@const s = active.scores[ax.id]}
                <li>
                  <span class="ax-k">{ax.id} <small>{ax.short}</small></span>
                  <span class="ax-v">
                    {#if s.clauses}<ClauseDots clauses={s.clauses} labels={ax.clauses} size={8} />{/if}
                    <b>{s.pct ?? 0}%</b>
                  </span>
                </li>
              {/each}
            </ul>

            <svg class="mini-radar" viewBox="0 0 132 124" aria-hidden="true">
              {#each [0, 50, 100] as r (r)}
                <polygon class="mr-ring" class:outer={r === 100} points={mRing(r)} />
              {/each}
              {#each AXIS_IDS as id, i (id)}
                {@const [x, y] = mPt(i, MR)}
                {@const [lx, ly] = mPt(i, MR + 11)}
                <line class="mr-spoke" x1={MCX} y1={MCY} x2={x} y2={y} />
                <text class="mr-lbl" x={lx} y={ly} text-anchor="middle" dominant-baseline="middle">{id}</text>
              {/each}
              <polygon class="mr-theory" points={mPoly(dispTheory)} />
              <polygon class="mr-now" points={mPoly(active.scores)} />
            </svg>
          </div>

          <div class="ins-nav">
            <button onclick={() => stepSelection(-1)} disabled={visPos <= 0} aria-label="Previous milestone">← Prev</button>
            <span class="ins-count">{visPos + 1} / {visible.length}</span>
            <button onclick={() => stepSelection(1)} disabled={visPos >= visible.length - 1} aria-label="Next milestone">Next →</button>
          </div>
        </aside>
      {/if}
    </div>
  </section>
{/if}

<style>
  .history {
    margin-top: 1.5rem;
    padding: 1.05rem 1.2rem;
    background: var(--bg-elev);
    border: 1px solid var(--border);
    border-radius: var(--radius);
  }
  .hist-head {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.5rem 1rem;
  }
  .hist-title {
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.25rem 0.75rem;
  }
  .hist-head h2 {
    margin: 0;
    font-size: 1.18rem;
  }
  .hist-sub {
    font-size: 0.79rem;
    color: var(--fg-faint);
  }
  .seg {
    display: inline-flex;
    border: 1px solid var(--border-strong);
    border-radius: 8px;
    overflow: hidden;
    background: var(--bg-panel);
  }
  .seg button {
    border: 0;
    background: transparent;
    color: var(--fg-muted);
    font: inherit;
    font-size: 0.76rem;
    font-weight: 500;
    padding: 0.26rem 0.62rem;
    cursor: pointer;
  }
  .seg button:hover {
    color: var(--fg);
  }
  .seg button.on {
    background: var(--accent);
    color: var(--bg-elev);
    font-weight: 600;
  }

  .legend {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.35rem 0.8rem;
    margin: 0.6rem 0 0.5rem;
    font-size: 0.76rem;
    color: var(--fg-muted);
  }
  .leg {
    display: inline-flex;
    align-items: center;
    gap: 0.35em;
    background: none;
    border: 0;
    padding: 0.1rem 0.2rem;
    border-radius: 5px;
    font: inherit;
    color: inherit;
    cursor: pointer;
  }
  .leg:hover:not(.static) {
    color: var(--fg);
    background: var(--bg-panel-hover);
  }
  .leg.off {
    opacity: 0.35;
    text-decoration: line-through;
  }
  .leg.static {
    cursor: default;
    color: var(--fg-faint);
    margin-left: auto;
  }
  .sw {
    display: inline-block;
    width: 11px;
    height: 3px;
    border-radius: 2px;
  }
  .sw.thick {
    height: 4px;
  }
  .sw.dashed {
    height: 2px;
    background: repeating-linear-gradient(90deg, var(--fg-faint) 0 4px, transparent 4px 7px);
  }

  .hist-grid {
    display: grid;
    grid-template-columns: minmax(0, 1.55fr) minmax(19rem, 1fr);
    gap: 1.1rem;
    align-items: stretch;
  }
  .chart-col {
    display: flex;
    align-items: center;
    min-width: 0;
  }
  .timeline {
    display: block;
    width: 100%;
    height: auto;
    overflow: visible;
  }
  .grid {
    stroke: var(--border);
    stroke-width: 1;
  }
  .y-lbl {
    font: 10px var(--font-mono);
    fill: var(--fg-faint);
  }
  .x-lbl {
    font: 10px var(--font-body);
    fill: var(--fg-faint);
  }
  .x-lbl.sel {
    fill: var(--fg);
    font-weight: 700;
  }
  .theory-line {
    stroke: var(--fg-faint);
    stroke-width: 1.1;
    stroke-dasharray: 4 4;
    opacity: 0.7;
  }
  .theory-lbl {
    font: 9.5px var(--font-body);
    fill: var(--fg-faint);
  }
  .avg-area {
    fill: var(--cmp-0);
    fill-opacity: 0.08;
  }
  .cursor {
    stroke: var(--fg-muted);
    stroke-width: 1;
    stroke-dasharray: 2 3;
    opacity: 0.55;
  }
  .line {
    fill: none;
    stroke-width: 1.7;
    stroke-linejoin: round;
    stroke-linecap: round;
    opacity: 0.8;
  }
  .line.avg {
    stroke-width: 2.8;
    opacity: 1;
  }
  .pt {
    stroke: var(--bg-elev);
    stroke-width: 1.5;
  }
  .hit {
    fill: transparent;
    cursor: pointer;
    outline: none;
  }
  .hit:focus-visible {
    stroke: var(--accent);
    stroke-width: 1;
    stroke-dasharray: 2 2;
  }

  .inspector {
    display: flex;
    flex-direction: column;
    gap: 0.55rem;
    padding: 0.85rem 0.95rem;
    background: var(--bg-panel);
    border: 1px solid var(--border);
    border-radius: 10px;
    min-width: 0;
  }
  .ins-top {
    display: flex;
    align-items: flex-start;
    justify-content: space-between;
    gap: 0.6rem;
  }
  .ins-top h3 {
    margin: 0;
    font-size: 0.98rem;
    line-height: 1.25;
  }
  .ins-meta {
    display: flex;
    align-items: center;
    gap: 0.35rem;
    margin-top: 0.15rem;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg-faint);
  }
  .ins-avg {
    flex: none;
    font-family: var(--font-mono);
    font-size: 0.88rem;
    font-weight: 700;
    color: var(--cmp-0);
    background: color-mix(in oklab, var(--cmp-0) 14%, transparent);
    border: 1px solid color-mix(in oklab, var(--cmp-0) 35%, transparent);
    border-radius: 8px;
    padding: 0.15rem 0.48rem;
  }
  .ins-note {
    margin: 0;
    font-size: 0.8rem;
    line-height: 1.45;
    color: var(--fg-muted);
  }
  .ins-note :global(code) {
    font-size: 0.9em;
  }

  .ins-body {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 128px;
    gap: 0.5rem;
    align-items: center;
  }
  .ax-list {
    list-style: none;
    margin: 0;
    padding: 0;
    display: grid;
    gap: 0.28rem;
    font-size: 0.76rem;
  }
  .ax-list li {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem;
  }
  .ax-k {
    font-weight: 600;
    color: var(--fg);
    white-space: nowrap;
  }
  .ax-k small {
    font-weight: 400;
    color: var(--fg-faint);
  }
  .ax-v {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    font-family: var(--font-mono);
    font-size: 0.73rem;
    font-variant-numeric: tabular-nums;
  }
  .ax-v b {
    min-width: 2.3rem;
    text-align: right;
  }

  .mini-radar {
    display: block;
    width: 128px;
    height: auto;
    justify-self: center;
  }
  .mr-ring {
    fill: none;
    stroke: var(--border);
    stroke-width: 0.9;
  }
  .mr-ring.outer {
    stroke: var(--border-strong);
  }
  .mr-spoke {
    stroke: var(--border);
    stroke-width: 0.8;
  }
  .mr-lbl {
    font: 600 8.5px var(--font-mono);
    fill: var(--fg-faint);
  }
  .mr-theory {
    fill: none;
    stroke: var(--cmp-0);
    stroke-width: 1.2;
    stroke-dasharray: 3 2.5;
    opacity: 0.65;
  }
  .mr-now {
    fill: var(--cmp-0);
    fill-opacity: 0.22;
    stroke: var(--cmp-0);
    stroke-width: 1.8;
    stroke-linejoin: round;
  }

  .ins-nav {
    display: flex;
    align-items: center;
    justify-content: space-between;
    margin-top: auto;
    padding-top: 0.35rem;
    border-top: 1px solid var(--border);
    font-size: 0.74rem;
  }
  .ins-nav button {
    background: var(--bg-elev);
    border: 1px solid var(--border-strong);
    border-radius: 6px;
    padding: 0.16rem 0.5rem;
    font: inherit;
    color: var(--fg);
    cursor: pointer;
  }
  .ins-nav button:hover:not(:disabled) {
    border-color: var(--accent);
    color: var(--accent);
  }
  .ins-nav button:disabled {
    opacity: 0.38;
    cursor: default;
  }
  .ins-count {
    font-family: var(--font-mono);
    color: var(--fg-faint);
  }

  @media (max-width: 880px) {
    .hist-grid {
      grid-template-columns: 1fr;
    }
    .leg.static {
      margin-left: 0;
    }
  }
</style>
