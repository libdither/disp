<script lang="ts">
  import { Tween, prefersReducedMotion } from 'svelte/motion'
  import { linear } from 'svelte/easing'
  import {
    evaluateTrustMorph,
    layoutTrustSpine,
    morphChannel,
    type TrustEdgeIn,
    type TrustEdgeKind,
    type TrustLayoutResult,
  } from './cat-layout'
  import {
    BOUNDS_AS_OF,
    credenceQuantile,
    densityCells,
    fmtCompact,
    getCredenceColumns,
    tierCdf,
    type BoundBasis,
    type CredenceColumnSpec,
  } from './credence'
  import { HALTING_PROBES, POWER_STRATA } from './power-bounds'

  interface CheckerNodeLike {
    id: string
    shortId: string
    label: string
    sound: boolean
    logicalAnchors: string[]
    implTag?: string
    strength?: string
    powerTier?: string
    modelInterface?: string
    citation?: string
    summary?: string
  }

  interface RawEdgeLike {
    id: string
    kind: string
    src: string
    dst: string
    statusTag: 'proved_by' | 'refuted' | 'open' | 'anchor'
    note?: string
    relationKind?: 'encoded' | 'encoded-relative' | 'implication'
    citation?: string
  }

  let {
    poset,
    edgesIn,
    rawEdges,
    checkerNodes,
    nodeById,
    selectedCheckerId = $bindable<string | null>(null),
    kernelHash = '',
    acyclic = true,
  }: {
    poset: TrustLayoutResult
    edgesIn: TrustEdgeIn[]
    rawEdges: RawEdgeLike[]
    checkerNodes: CheckerNodeLike[]
    nodeById: Map<string, CheckerNodeLike>
    selectedCheckerId: string | null
    kernelHash?: string
    acyclic?: boolean
  } = $props()

  // ── Morph animation state (starts at t = 1: Main Line + Verified Credence Gradients) ──
  const morph = new Tween(1, { duration: 0, easing: linear })
  let morphTarget = $state<0 | 1>(1)

  function toggleMorph() {
    const next: 0 | 1 = morph.current >= 0.5 ? 0 : 1
    morphTarget = next
    const dur = prefersReducedMotion.current ? 0 : Math.round(950 * Math.abs(next - morph.current))
    morph.set(next, { duration: dur })
  }

  function scrubMorph(v: number) {
    const clamped = Math.max(0, Math.min(1, v))
    morphTarget = clamped >= 0.5 ? 1 : 0
    morph.set(clamped, { duration: 0 })
  }

  // ── Credence & Probe controls ────────────────────────────────────────────────
  let basis = $state<BoundBasis>('exact')
  let earlyPriorW = $state<number>(0.5)
  let failedGolfK = $state<number>(0)
  let activeProbeId = $state<string>('none')

  // ── Relation-kind filters & transitive toggle ────────────────────────────────
  let showTransitive = $state(false)
  let showEdgeKinds = $state<Record<'encoded' | 'encoded-relative' | 'implication' | 'refuted', boolean>>({
    encoded: true,
    'encoded-relative': true,
    implication: true,
    refuted: true,
  })
  function toggleEdgeKind(k: 'encoded' | 'encoded-relative' | 'implication' | 'refuted') {
    showEdgeKinds[k] = !showEdgeKinds[k]
  }
  function onToggleTransitive() {
    showTransitive = !showTransitive
    // Transitive edges live in the Full Poset view — auto-morph open if currently folded
    if (showTransitive && morph.current > 0.35) {
      morphTarget = 0
      const dur = prefersReducedMotion.current ? 0 : Math.round(750 * morph.current)
      morph.set(0, { duration: dur })
    }
  }

  // ── Pan & zoom state for SVG canvas ──────────────────────────────────────────
  let tx = $state(0)
  let ty = $state(0)
  let sc = $state(1)
  let dragging = $state(false)
  let dragStart = { x: 0, y: 0 }

  function onDown(ev: PointerEvent) {
    if ((ev.target as Element).closest('[data-hit]')) return
    dragging = true
    dragStart = { x: ev.clientX - tx, y: ev.clientY - ty }
    ;(ev.currentTarget as Element).setPointerCapture(ev.pointerId)
  }
  function onMove(ev: PointerEvent) {
    if (!dragging) return
    tx = ev.clientX - dragStart.x
    ty = ev.clientY - dragStart.y
  }
  function onUp() {
    dragging = false
  }
  function onWheel(ev: WheelEvent) {
    ev.preventDefault()
    const svg = ev.currentTarget as SVGSVGElement
    const rect = svg.getBoundingClientRect()
    const mx = ((ev.clientX - rect.left) / rect.width) * morphSpec.width
    const my = ((ev.clientY - rect.top) / rect.height) * morphSpec.height
    const factor = ev.deltaY < 0 ? 1.12 : 0.89
    const next = Math.max(0.55, Math.min(2.6, sc * factor))
    tx = mx - (mx - tx) * (next / sc)
    ty = my - (my - ty) * (next / sc)
    sc = next
  }
  function zoom(factor: number) {
    const next = Math.max(0.55, Math.min(2.6, sc * factor))
    const cx = morphSpec.width / 2
    const cy = morphSpec.height / 2
    tx = cx - (cx - tx) * (next / sc)
    ty = cy - (cy - ty) * (next / sc)
    sc = next
  }
  function resetView() {
    tx = 0
    ty = 0
    sc = 1
  }

  // ── Pure morph spec & live frame evaluation ──────────────────────────────────
  const morphSpec = $derived(layoutTrustSpine(poset, edgesIn))
  const frame = $derived(evaluateTrustMorph(morphSpec, morph.current))
  const posById = $derived(new Map(poset.nodes.map(n => [n.id, n])))

  const directEdgeCounts = $derived.by(() => {
    const counts = { encoded: 0, 'encoded-relative': 0, implication: 0, refuted: 0 }
    for (const e of edgesIn) {
      if (e.kind === 'encoded' || e.kind === 'mutual') counts.encoded++
      else if (e.kind === 'encoded-relative') counts['encoded-relative']++
      else if (e.kind === 'implication') counts.implication++
      else if (e.kind === 'refuted') counts.refuted++
    }
    return counts
  })

  const visibleEdges = $derived(
    frame.edges.filter(e => {
      if (e.kind === 'mutual') return showEdgeKinds.encoded
      if (e.kind === 'encoded') return showEdgeKinds.encoded
      if (e.kind === 'encoded-relative') return showEdgeKinds['encoded-relative']
      if (e.kind === 'implication') return showEdgeKinds.implication
      if (e.kind === 'refuted') return showEdgeKinds.refuted
      return true
    }),
  )

  const visibleTransitiveEdges = $derived(showTransitive ? poset.transitiveEdges : [])

  function transitivePath(e: TrustEdgeIn): string {
    const a = posById.get(e.source)
    const b = posById.get(e.target)
    if (!a || !b) return ''
    const dx = b.x - a.x
    const dy = b.y - a.y
    const dist = Math.hypot(dx, dy) || 1
    const ux = dx / dist
    const uy = dy / dist
    const startX = a.x + ux * (Math.min(a.w, a.h) / 2 + 2)
    const startY = a.y + uy * (a.h / 2 + 2)
    const endX = b.x - ux * (Math.min(b.w, b.h) / 2 + 4)
    const endY = b.y - uy * (b.h / 2 + 4)
    const bend = dx >= 0 ? -52 : 52
    const mx = (startX + endX) / 2 - uy * bend
    const my = (startY + endY) / 2 + ux * bend
    return `M ${startX.toFixed(1)} ${startY.toFixed(1)} Q ${mx.toFixed(1)} ${my.toFixed(1)} ${endX.toFixed(1)} ${endY.toFixed(1)}`
  }

  function edgeColor(kind: TrustEdgeKind): string {
    if (kind === 'encoded' || kind === 'mutual') return 'var(--ok)'
    if (kind === 'encoded-relative') return '#0ea5e9'
    if (kind === 'implication') return 'var(--warn)'
    if (kind === 'transitive') return 'var(--fg-faint)'
    return 'var(--err)'
  }

  function nodeColor(kind: string): string {
    if (kind === 'anchor') return 'var(--accent-2)'
    if (kind === 'axiom-anchor') return '#8b5cf6'
    if (kind === 'sound-relative') return '#0ea5e9'
    if (kind === 'refuted') return 'var(--err)'
    return 'var(--ok)'
  }

  // ── 3 Aligned Busy Horizon Credence Gradient Columns ─────────────────────────
  const COL_X = [514, 730, 946] as const
  const BARW = 192
  const CELLS = 28

  interface ComputedBarRow {
    r: number
    y: number
    hasBar: boolean
    noHorizonNote?: string
    Ustar: number
    xStart: number
    xEnd: number
    directX?: number
    directVal?: number
    refX?: number
    refVal?: number
    stops: { offset: string; opacity: string }[]
    caption: string
    tooltip: string
    spineId?: string
  }

  interface ComputedColumn {
    col: CredenceColumnSpec
    x: number
    rows: ComputedBarRow[]
  }

  const spineNodeByRank = $derived.by(() => {
    const m = new Map<number, string>()
    for (const nt of morphSpec.nodes) {
      if (nt.role === 'spine') m.set(nt.node.rank, nt.node.id)
      else if (nt.role === 'prover' && !m.has(nt.node.rank)) m.set(nt.node.rank, nt.node.id)
    }
    return m
  })

  const credenceColumns = $derived.by<ComputedColumn[]>(() => {
    const cols = getCredenceColumns(basis)
    const maxR = Math.max(0, morphSpec.rankLines.length - 1)
    return cols.map((col, idx) => {
      const colX = COL_X[idx] ?? 514 + idx * 216
      const ax = (v: number) =>
        colX + (BARW * Math.log(Math.max(v, col.L) / col.L)) / Math.log(col.max / col.L)

      const rawRows: {
        r: number
        y: number
        sp: ReturnType<CredenceColumnSpec['spec']>
        d?: number[]
        Ustar?: number
        earlyMed?: number
        golfMed?: number
        earlyLo?: number
        earlyHi?: number
        golfLo?: number
        golfHi?: number
      }[] = []

      for (let r = 0; r <= maxR; r++) {
        const y = morphSpec.rankLines[r]?.y ?? 920
        const sp = col.spec(r)
        if (!sp) {
          rawRows.push({ r, y, sp: null })
          continue
        }
        const c = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp.records, w: earlyPriorW, k: failedGolfK })
        const eOnly = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp.records, w: 1, k: failedGolfK })
        const gOnly = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp.records, w: 0, k: failedGolfK })
        const d = densityCells(c, col.L, col.max, CELLS)
        rawRows.push({
          r,
          y,
          sp,
          d,
          Ustar: c.Ustar,
          earlyMed: credenceQuantile(eOnly, 0.5),
          golfMed: credenceQuantile(gOnly, 0.5),
          earlyLo: credenceQuantile(eOnly, 0.05),
          earlyHi: credenceQuantile(eOnly, 0.95),
          golfLo: credenceQuantile(gOnly, 0.05),
          golfHi: credenceQuantile(gOnly, 0.95),
        })
      }

      const cap = Math.max(1e-9, ...rawRows.flatMap(rw => rw.d ?? []))

      const rows: ComputedBarRow[] = rawRows.map(rw => {
        const spineId = spineNodeByRank.get(rw.r)
        if (!rw.sp || !rw.d || rw.Ustar == null) {
          const note =
            rw.r < 2 && col.key === 'tm'
              ? 'cannot state "runs forever": no horizon'
              : rw.r === 8 && !col.projected && col.key !== 'tm'
                ? 'external prover (no disp C_X)'
                : undefined
          return {
            r: rw.r,
            y: rw.y,
            hasBar: false,
            noHorizonNote: note,
            Ustar: col.L,
            xStart: colX,
            xEnd: colX,
            stops: [],
            caption: '',
            tooltip: note ?? '',
            spineId,
          }
        }

        const stops: { offset: string; opacity: string }[] = []
        rw.d.forEach((val, i) => {
          const op = (0.06 + 0.9 * Math.sqrt(val / cap)).toFixed(3)
          stops.push({ offset: (i / CELLS).toFixed(4), opacity: op })
          stops.push({ offset: ((i + 1) / CELLS).toFixed(4), opacity: op })
        })

        const xStart = ax(col.L)
        const xEnd = Math.max(xStart + 2, ax(rw.Ustar))
        const caption = `${col.L}…${fmtCompact(rw.Ustar)} · early ≈${fmtCompact(rw.earlyMed!)} | golf ≈${fmtCompact(rw.golfMed!)}`
        const tooltip = [
          `${col.title} · Rank ${rw.r}`,
          `Verified bracket: [${col.L}, ${rw.Ustar.toLocaleString()}]${col.projected ? ' (projected)' : ''}`,
          `Early hump (w=${earlyPriorW}): median ${rw.earlyMed!.toLocaleString()} (90%: ${rw.earlyLo!.toLocaleString()}–${rw.earlyHi!.toLocaleString()})`,
          `Golf hump (1−w, k=${failedGolfK}): median ${rw.golfMed!.toLocaleString()} (90%: ${rw.golfLo!.toLocaleString()}–${rw.golfHi!.toLocaleString()})`,
          rw.sp.direct ? `Direct tier TM bound: ${rw.sp.direct.toLocaleString()} states` : null,
          rw.sp.refTick ? `Published 1-Con(ZFC) BLC reference: ${rw.sp.refTick.toLocaleString()} bits` : null,
        ]
          .filter(Boolean)
          .join('\n')

        return {
          r: rw.r,
          y: rw.y,
          hasBar: true,
          Ustar: rw.Ustar,
          xStart,
          xEnd,
          directX: rw.sp.direct ? ax(rw.sp.direct) : undefined,
          directVal: rw.sp.direct,
          refX: rw.sp.refTick ? ax(rw.sp.refTick) : undefined,
          refVal: rw.sp.refTick,
          stops,
          caption,
          tooltip,
          spineId,
        }
      })

      return { col, x: colX, rows }
    })
  })

  // ── Probe horizontal cut line ────────────────────────────────────────────────
  const activeProbe = $derived(
    activeProbeId === 'none' ? null : HALTING_PROBES.find(p => p.id === activeProbeId) ?? null,
  )
  const probeY = $derived.by<number | null>(() => {
    if (!activeProbe) return null
    const sr = activeProbe.spineRank
    const lo = morphSpec.rankLines[sr - 1]?.y
    const hi = morphSpec.rankLines[sr]?.y
    if (lo == null || hi == null) return null
    return (lo + hi) / 2
  })

  // ── Live Selected Checker Inspector ──────────────────────────────────────────
  const selectedChecker = $derived(selectedCheckerId ? nodeById.get(selectedCheckerId) ?? null : null)
  const selectedStratum = $derived.by(() => {
    if (!selectedChecker) return null
    return POWER_STRATA.find(s => s.id === selectedChecker.label) ?? null
  })
  const selectedDirectRawEdges = $derived(
    selectedChecker
      ? rawEdges.filter(e => e.src === selectedChecker.id || e.dst === selectedChecker.id)
      : [],
  )
  const selectedTransitiveEdges = $derived(
    selectedChecker && showTransitive
      ? poset.transitiveEdges.filter(te => te.source === selectedChecker.id || te.target === selectedChecker.id)
      : [],
  )

  function edgeKindBadge(e: RawEdgeLike): { text: string; color: string } {
    if (e.statusTag === 'refuted') return { text: 'REFUTED', color: 'var(--err)' }
    if (e.kind === 'implies' || e.relationKind === 'implication') return { text: 'IMPLICATION', color: 'var(--warn)' }
    if (e.relationKind === 'encoded-relative') return { text: 'RELATIVE', color: '#0ea5e9' }
    if (e.kind === 'reduces') return { text: 'ENCODED', color: 'var(--ok)' }
    return { text: e.kind.toUpperCase(), color: 'var(--fg-muted)' }
  }

  const soundCount = $derived(
    checkerNodes.filter(n => n.sound && !(n.implTag === 'external' && !n.label.startsWith('disp-kernel:'))).length,
  )
  const rejectedCount = $derived(checkerNodes.filter(n => !n.sound).length)
</script>

<!-- 4-column hairline scorecard matching /status View 01 -->
<section class="tpm-kpis" aria-label="Busy Horizon summary">
  <div class="tpm-kpi">
    <div class="tpm-kicker">Verified Power Ladder</div>
    <div class="tpm-kpi-v">14 tiers</div>
    <div class="tpm-kpi-sub">4 core · 4 comp. · 6 relative · {soundCount} kernels</div>
  </div>
  <div class="tpm-kpi">
    <div class="tpm-kicker">TM Horizon ({BOUNDS_AS_OF})</div>
    <div class="tpm-kpi-v ok">NF ≤ 159 · ZF ≤ 171</div>
    <div class="tpm-kpi-sub">NF+CS ≤ 181 · ZFC+I3 ≤ 276 (3 flat bands)</div>
  </div>
  <div class="tpm-kpi">
    <div class="tpm-kicker">Disp Core Hunter (M2_FULL)</div>
    <div class="tpm-kpi-v">145.9k BT</div>
    <div class="tpm-kpi-sub">745.4k BLC bits · 550× golfed · 14,584 DAG</div>
  </div>
  <div class="tpm-kpi">
    <div class="tpm-kicker">Graph Audit</div>
    <div class="tpm-kpi-v" class:ok={acyclic} class:err={!acyclic}>{acyclic ? 'ACYCLIC' : 'CYCLE'}</div>
    <div class="tpm-kpi-sub">
      {checkerNodes.length} checkers ({rejectedCount} refuted)
      {#if kernelHash}· <span class="mono">{kernelHash.slice(0, 8)}</span>{/if}
    </div>
  </div>
</section>

<!-- Dual-View Morph + Credence Stage -->
<div class="tpm-stage">
  <div class="tpm-toolbar">
    <div class="tpm-bar-row">
      <button
        type="button"
        class="tpm-primary-btn"
        data-testid="morph-toggle"
        aria-pressed={morph.current >= 0.5}
        onclick={toggleMorph}
      >
        {morph.current >= 0.5 ? '⇄ Morph: Full Poset' : '⇄ Morph: Main Line'}
      </button>

      <label class="tpm-range-lbl" title="Scrub continuously between 0.00 (full 35-node Hasse poset) and 1.00 (main-line spine + credence bars)">
        <span class="mono muted">t</span>
        <input
          type="range"
          min="0"
          max="1"
          step={prefersReducedMotion.current ? 1 : 0.001}
          value={morph.current}
          data-testid="morph-slider"
          aria-label="Morph between full poset and main line"
          oninput={ev => scrubMorph(Number((ev.currentTarget as HTMLInputElement).value))}
        />
        <span class="mono tpm-val">{morph.current.toFixed(2)}</span>
      </label>

      <span class="tpm-sep"></span>

      <span class="tpm-lbl">BT/BLC basis:</span>
      <div class="tpm-seg" role="group" aria-label="BT and BLC upper bound basis">
        <button
          type="button"
          class="tpm-seg-btn"
          class:active={basis === 'exact'}
          data-testid="basis-exact"
          onclick={() => (basis = 'exact')}
          title="Verified exact-disp golfed bug-hunters M2_X (unshared tree nodes & BLC bits)"
        >
          Exact M2_X (verified)
        </button>
        <button
          type="button"
          class="tpm-seg-btn"
          class:active={basis === 'equiv'}
          data-testid="basis-equiv"
          onclick={() => (basis = 'equiv')}
          title="Projected equiconsistent floors (hatched = unverified headroom)"
        >
          Equiconsistent (proj.)
        </button>
      </div>

      <span class="tpm-sep"></span>

      <label class="tpm-select-lbl">
        <span class="tpm-lbl">probe</span>
        <select
          class="tpm-select"
          data-testid="morph-probe"
          bind:value={activeProbeId}
          aria-label="Halting threshold probe"
        >
          <option value="none">— none —</option>
          {#each HALTING_PROBES as p (p.id)}
            <option value={p.id}>{p.label}</option>
          {/each}
        </select>
      </label>
    </div>

    <div class="tpm-bar-row">
      <div class="tpm-inline-grp">
        <span class="tpm-lbl">early prior w:</span>
        <div class="tpm-seg" role="group" aria-label="Early cryptid prior weight">
          {#each [0.2, 0.5, 0.8] as wVal}
            <button
              type="button"
              class="tpm-seg-btn mono"
              class:active={earlyPriorW === wVal}
              data-testid={`prior-w-${wVal}`}
              onclick={() => (earlyPriorW = wVal)}
            >
              {wVal}
            </button>
          {/each}
        </div>
      </div>

      <label class="tpm-range-lbl" title="Number of failed serious code-golf attempts since last upper-bound record (tightens golf hump upward)">
        <span class="tpm-lbl">failed golf tries k</span>
        <input
          type="range"
          min="0"
          max="8"
          step="1"
          bind:value={failedGolfK}
          data-testid="golf-k-slider"
          style="width:76px"
        />
        <span class="mono tpm-val">{failedGolfK}</span>
      </label>

      <span class="tpm-sep"></span>

      <div class="tpm-inline-grp">
        <button
          type="button"
          class="tpm-pill"
          class:on={showEdgeKinds.encoded}
          onclick={() => toggleEdgeKind('encoded')}
          title="Toggle machine-checked unconditional soundness and monotonicity proofs"
        >
          <i class="sw-line solid-ok"></i>Encoded ({directEdgeCounts.encoded})
        </button>
        <button
          type="button"
          class="tpm-pill"
          class:on={showEdgeKinds['encoded-relative']}
          onclick={() => toggleEdgeKind('encoded-relative')}
          title="Toggle machine-checked relative soundness proofs parameterized by explicit model interfaces"
        >
          <i class="sw-line dash-rel"></i>Relative ({directEdgeCounts['encoded-relative']})
        </button>
        <button
          type="button"
          class="tpm-pill"
          class:on={showEdgeKinds.implication}
          onclick={() => toggleEdgeKind('implication')}
          title="Toggle literature implications not yet formally encoded as proofs in disp"
        >
          <i class="sw-line dot-imp"></i>Implication ({directEdgeCounts.implication})
        </button>
        <button
          type="button"
          class="tpm-pill"
          class:on={showTransitive}
          data-testid="toggle-transitive"
          onclick={onToggleTransitive}
          title="Show or hide derived ≥2-hop transitive implications (opens Full Poset)"
        >
          <i class="sw-line dot-trans"></i>{showTransitive ? 'Hide' : 'Show'} transitive ({poset.transitiveEdges.length})
        </button>
      </div>

      <div class="tpm-zoom-grp">
        <button type="button" class="tpm-zbtn" onclick={() => zoom(1.2)} aria-label="Zoom in">+</button>
        <button type="button" class="tpm-zbtn" onclick={() => zoom(0.83)} aria-label="Zoom out">−</button>
        <button type="button" class="tpm-zbtn" onclick={resetView}>Reset</button>
      </div>
    </div>
  </div>

  <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
  <svg
    class="tpm-svg"
    class:grabbing={dragging}
    viewBox={`0 0 ${morphSpec.width} ${morphSpec.height}`}
    role="application"
    aria-label="Animated dual-view Trust Poset morphing between full 35-node Hasse graph and main-line Busy Horizon credence gradients"
    onpointerdown={onDown}
    onpointermove={onMove}
    onpointerup={onUp}
    onpointercancel={onUp}
    onwheel={onWheel}
  >
    <defs>
      {#each [['encoded', 'var(--ok)'], ['encoded-relative', '#0ea5e9'], ['mutual', 'var(--ok)'], ['refuted', 'var(--err)']] as [tag, col]}
        <marker id={`tpm-arr-${tag}`} viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
          <path d="M 1 1 L 7 4 L 1 7 z" fill={col} />
        </marker>
      {/each}
      <marker id="tpm-arr-implication" viewBox="0 0 9 9" refX="7.5" refY="4.5" markerWidth="7" markerHeight="7" orient="auto-start-reverse">
        <path d="M 1.5 1.5 L 7.5 4.5 L 1.5 7.5" fill="none" stroke="var(--warn)" stroke-width="1.5" stroke-linecap="round" stroke-linejoin="round" />
      </marker>
      <marker id="tpm-arr-transitive" viewBox="0 0 9 9" refX="7.5" refY="4.5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 1.5 1.8 L 7.2 4.5 L 1.5 7.2" fill="none" stroke="var(--fg-faint)" stroke-width="1.3" stroke-linecap="round" stroke-linejoin="round" />
      </marker>
      <pattern id="tpm-hatch" width="5" height="5" patternUnits="userSpaceOnUse" patternTransform="rotate(45)">
        <line x1="0" y1="0" x2="0" y2="5" stroke="var(--bg-elev)" stroke-width="2.1" opacity="0.72" />
      </pattern>

      {#each credenceColumns as colData (colData.col.key)}
        {#each colData.rows as rw (rw.r)}
          {#if rw.hasBar}
            <linearGradient
              id={`tpm-g-${colData.col.key}-${rw.r}`}
              gradientUnits="userSpaceOnUse"
              x1={colData.x}
              x2={colData.x + BARW}
              y1="0"
              y2="0"
            >
              {#each rw.stops as st}
                <stop offset={st.offset} stop-color="var(--accent)" stop-opacity={st.opacity} />
              {/each}
            </linearGradient>
          {/if}
        {/each}
      {/each}
    </defs>

    <g transform={`translate(${tx.toFixed(1)}, ${ty.toFixed(1)}) scale(${sc.toFixed(3)})`}>
      <!-- Rank guides & Gödel Ceiling -->
      {#each morphSpec.rankLines as rl}
        <line x1="20" y1={rl.y} x2={morphSpec.width - 18} y2={rl.y} class="rank-line" class:ceiling-rank={rl.isCeiling} />
        <text x="24" y={rl.y - 5} class="rank-lbl">{rl.label}</text>
      {/each}

      {#if morphSpec.ceilingY !== null}
        <line
          x1="20"
          y1={morphSpec.ceilingY}
          x2={morphSpec.width - 18}
          y2={morphSpec.ceilingY}
          class="godel-ceiling-line"
        />
      {/if}

      <!-- 3 Aligned Busy Horizon Credence Gradient Columns (unfold as t -> 1) -->
      {#if frame.unfold > 0.002}
        <g class="credence-layer" style={`pointer-events:${frame.unfold > 0.5 ? 'auto' : 'none'}`}>
          {#each credenceColumns as colData (colData.col.key)}
            <g opacity={frame.unfold.toFixed(3)}>
              <text x={colData.x} y="28" class="col-h">{colData.col.title}</text>
              <text x={colData.x} y="40" class="col-s">{colData.col.sub}</text>
            </g>
            {#each colData.rows as rw (rw.r)}
              {@const u = morphChannel(frame.t, 0.6 + 0.012 * rw.r, 0.86 + 0.01 * rw.r)}
              {#if u > 0.002}
                {@const sx = 0.55 + 0.45 * u}
                <!-- svelte-ignore a11y_no_noninteractive_tabindex -->
                <g
                  opacity={u.toFixed(3)}
                  transform={`translate(${colData.x} 0) scale(${sx.toFixed(3)} 1) translate(${-colData.x} 0)`}
                  data-hit={rw.spineId ? '1' : undefined}
                  class:bar-clickable={!!rw.spineId}
                  role={rw.spineId ? 'button' : undefined}
                  tabindex={rw.spineId ? 0 : undefined}
                  onclick={() => { if (rw.spineId) selectedCheckerId = rw.spineId }}
                  onkeydown={ev => { if (rw.spineId && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); selectedCheckerId = rw.spineId } }}
                >
                  {#if !rw.hasBar}
                    {#if rw.noHorizonNote}
                      <text x={colData.x} y={rw.y + 3} class="bar-q muted-q">{rw.noHorizonNote}</text>
                    {/if}
                  {:else}
                    <title>{rw.tooltip}</title>
                    <rect x={colData.x} y={rw.y - 5} width={BARW} height="10" rx="2" class="bar-track" />
                    <rect
                      x={rw.xStart}
                      y={rw.y - 5}
                      width={rw.xEnd - rw.xStart}
                      height="10"
                      rx="2"
                      fill={`url(#tpm-g-${colData.col.key}-${rw.r})`}
                    />
                    {#if colData.col.projected}
                      <rect
                        x={rw.xStart}
                        y={rw.y - 5}
                        width={rw.xEnd - rw.xStart}
                        height="10"
                        rx="2"
                        fill="url(#tpm-hatch)"
                      />
                    {/if}
                    <line
                      x1={rw.xEnd}
                      x2={rw.xEnd}
                      y1={rw.y - 7}
                      y2={rw.y + 7}
                      class="bar-tick"
                      stroke-dasharray={colData.col.projected ? '2 2' : undefined}
                    />
                    {#if rw.directX != null}
                      <line
                        x1={rw.directX}
                        x2={rw.directX}
                        y1={rw.y - 4.5}
                        y2={rw.y + 4.5}
                        class="bar-tick"
                        opacity="0.45"
                      />
                    {/if}
                    {#if rw.refX != null}
                      <line
                        x1={rw.refX}
                        x2={rw.refX}
                        y1={rw.y - 5.5}
                        y2={rw.y + 5.5}
                        stroke="var(--warn)"
                        stroke-width="1.3"
                        opacity="0.85"
                      />
                    {/if}
                    <text x={colData.x} y={rw.y + 14.5} class="bar-q">{rw.caption}</text>
                  {/if}
                </g>
              {/if}
            {/each}
          {/each}
        </g>
      {/if}

      <!-- Dashed equivalence-class capsules folding into corner badges (≃ 2, + 3) -->
      {#each frame.hulls as hl (hl.id)}
        <rect
          x={hl.x.toFixed(2)}
          y={hl.y.toFixed(2)}
          width={hl.w.toFixed(2)}
          height={hl.h.toFixed(2)}
          rx={(hl.h / 2).toFixed(2)}
          class="eq-hull"
          stroke-dasharray={hl.dasharray}
        />
        <text
          x={(hl.x + hl.w / 2).toFixed(1)}
          y={(hl.y - 6).toFixed(1)}
          text-anchor="middle"
          class="hull-lbl"
          opacity={hl.labelOpacity.toFixed(3)}
        >
          {hl.label}
        </text>
        <text
          x={(hl.x + hl.w / 2).toFixed(1)}
          y={(hl.y + hl.h / 2 + 3).toFixed(1)}
          text-anchor="middle"
          class="badge-lbl"
          opacity={hl.badgeOpacity.toFixed(3)}
        >
          {hl.badge}
        </text>
      {/each}

      <!-- Derived transitive implication arcs (visible when toggled on in Full Poset) -->
      {#if showTransitive && frame.declutter < 0.98}
        {#each visibleTransitiveEdges as te (te.id)}
          {@const isHi = !selectedCheckerId || te.source === selectedCheckerId || te.target === selectedCheckerId}
          {@const baseOp = selectedCheckerId ? (isHi ? 0.85 : 0.07) : 0.34}
          <path
            d={transitivePath(te)}
            fill="none"
            class="trust-edge-transitive"
            data-edge-kind="transitive"
            stroke="var(--fg-faint)"
            stroke-width={selectedCheckerId && isHi ? 1.55 : 0.95}
            stroke-dasharray="1.5 4.2"
            opacity={(baseOp * (1 - frame.declutter)).toFixed(3)}
            marker-end="url(#tpm-arr-transitive)"
          >
            <title>{te.label}</title>
          </path>
        {/each}
      {/if}

      <!-- Direct morphed 3-cubic edges -->
      {#each visibleEdges as e (e.id)}
        {#if e.opacity > 0.005}
          {@const isHi = !selectedCheckerId || e.source === selectedCheckerId || e.target === selectedCheckerId}
          {@const effOp = e.opacity * (isHi ? 1 : 0.44)}
          <path
            d={e.d}
            fill="none"
            data-edge-kind={e.kind}
            stroke={edgeColor(e.kind)}
            stroke-width={isHi ? (e.kind === 'encoded' ? 2.1 : 1.85) : 1.25}
            stroke-dasharray={
              e.kind === 'encoded-relative'
                ? '6 3.2'
                : e.kind === 'implication'
                  ? '2.2 3.5'
                  : e.kind === 'refuted'
                    ? '5 3'
                    : undefined
            }
            stroke-linecap={e.kind === 'implication' ? 'round' : undefined}
            opacity={effOp.toFixed(3)}
            marker-end={`url(#tpm-arr-${e.kind})`}
            marker-start={e.kind === 'mutual' ? 'url(#tpm-arr-mutual)' : undefined}
          >
            <title>{`${e.kind.toUpperCase()}: ${e.label}${e.citation ? ` [${e.citation}]` : ''}`}</title>
          </path>
        {/if}
      {/each}

      <!-- Gödel Ceiling pills rendered above edges so curves never cross the label -->
      {#if morphSpec.ceilingY !== null}
        <g opacity={(1 - frame.declutter).toFixed(3)} style="pointer-events:none">
          <rect
            x={morphSpec.width / 2 - 275}
            y={morphSpec.ceilingY - 10}
            width="550"
            height="20"
            rx="10"
            class="godel-ceiling-pill"
          />
          <text
            x={morphSpec.width / 2}
            y={morphSpec.ceilingY + 3.3}
            text-anchor="middle"
            class="godel-ceiling-lbl"
          >
            GÖDEL CEILING · BELOW: UNCONDITIONAL (0 AXIOMS) · ABOVE: RELATIVE MODULO MODEL
          </text>
        </g>
        <g opacity={frame.declutter.toFixed(3)} style="pointer-events:none">
          <rect x="20" y={morphSpec.ceilingY - 9} width="198" height="18" rx="9" class="godel-ceiling-pill" />
          <text x="119" y={morphSpec.ceilingY + 3} text-anchor="middle" class="godel-ceiling-lbl">
            GÖDEL CEILING · 0 AX ↓ / REL ↑
          </text>
        </g>
      {/if}

      <!-- Interactive morphing checker & prover-anchor nodes -->
      {#each frame.nodes as n (n.id)}
        {#if n.opacity > 0.005}
          {@const isSel = selectedCheckerId === n.id}
          {@const isRel =
            !selectedCheckerId ||
            isSel ||
            visibleEdges.some(e => e.opacity > 0.05 && ((e.source === selectedCheckerId && e.target === n.id) || (e.target === selectedCheckerId && e.source === n.id)))}
          {@const col = nodeColor(n.kind)}
          <g
            class="round-node"
            data-hit="1"
            data-node-label={n.label}
            role="button"
            tabindex="0"
            aria-label={`Inspect checker ${n.label}`}
            transform={`translate(${n.x.toFixed(2)} ${n.y.toFixed(2)}) scale(${n.scale.toFixed(3)})`}
            opacity={(n.opacity * (isRel ? 1 : 0.62)).toFixed(3)}
            onclick={() => (selectedCheckerId = isSel ? null : n.id)}
            onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectedCheckerId = isSel ? null : n.id } }}
          >
            <title>{n.label}</title>
            {#if isSel}
              <rect
                x={(-n.w / 2 - 4).toFixed(2)}
                y={(-n.h / 2 - 4).toFixed(2)}
                width={(n.w + 8).toFixed(2)}
                height={(n.h + 8).toFixed(2)}
                rx={((n.h + 8) / 2).toFixed(2)}
                fill="none"
                stroke={col}
                stroke-width="1.5"
                stroke-dasharray="3 2"
              />
            {/if}
            <rect
              x={(-n.w / 2).toFixed(2)}
              y={(-n.h / 2).toFixed(2)}
              width={n.w.toFixed(2)}
              height={n.h.toFixed(2)}
              rx={(n.h / 2).toFixed(2)}
              class="node-disc"
              class:node-anchor={n.kind === 'anchor'}
              class:node-axiom={n.kind === 'axiom-anchor'}
              class:node-relative={n.kind === 'sound-relative'}
              stroke={col}
              stroke-width={isSel ? 2.4 : 1.75}
              stroke-dasharray={n.kind === 'axiom-anchor' ? '4 2.2' : n.kind === 'refuted' ? '3 2.5' : undefined}
            />
            <text
              x="0"
              y="3.5"
              text-anchor="middle"
              class="node-lbl"
              class:bold={isSel}
              opacity={n.labelOpacity.toFixed(3)}
            >
              {n.label}
            </text>
            {#if n.shortChip}
              <text
                x="0"
                y="3.5"
                text-anchor="middle"
                class="node-lbl"
                class:bold={isSel}
                opacity={n.chipOpacity.toFixed(3)}
              >
                {n.shortChip}
              </text>
            {/if}
          </g>
        {/if}
      {/each}

      <!-- Halting probe horizontal threshold line -->
      {#if activeProbe && probeY !== null}
        <g class="probe-overlay" style="pointer-events:none">
          <line x1="150" x2={morphSpec.width - 22} y1={probeY} y2={probeY} class="probe-line" />
          <rect x="514" y={probeY + 3} width="465" height="14" rx="3" class="probe-lbl-bg" />
          <text x="518" y={probeY + 13} class="probe-lbl">
            ▲ tiers above prove "{activeProbe.label}" · tiers below cannot
          </text>
        </g>
      {/if}
    </g>
  </svg>

  <div class="tpm-foot">
    <div class="tpm-legend">
      <span><i class="sw-line solid-ok"></i>Encoded proof</span>
      <span><i class="sw-line dash-rel"></i>Relative (mod model)</span>
      <span><i class="sw-line dot-imp"></i>Literature implication</span>
      <span><i class="dot-k" style="background:var(--accent-2)"></i>Bare Prover</span>
      <span><i class="dot-k" style="background:#8b5cf6"></i>Prover + Axiom</span>
      <span><i class="dot-k" style="background:var(--ok)"></i>Unconditional Kernel</span>
      <span><i class="dot-k" style="background:#0ea5e9"></i>Relative Kernel</span>
      <span><i class="dot-k" style="background:var(--err)"></i>Refuted</span>
    </div>
    <span class="mono muted">drag to pan · scroll to zoom · {Math.round(sc * 100)}%</span>
  </div>

  <div class="tpm-honesty">
    <strong>Credence (model v0)</strong> — a subjective bet about an unknown integer threshold <code>N_T</code>, not a frequency.
    Left dark band = early "cryptid" prior (weight <code>w</code>); right dark band = Gamma(2) golf-limit credence toward floor <code>F</code> tightened by <code>k</code> failed golf attempts.
    <strong>Solid bars</strong> = verified upper bounds (TM: Dec 2026 bbchallenge records <code>NF≤159</code>, <code>ZF≤171</code>, <code>NF+CS≤181</code>, <code>ZFC+I3≤276</code>; BT &amp; BB_λ: verified exact-disp golfed bug-hunters <code>M2_X</code>).
    <strong>Hatched bars</strong> = projected equiconsistent floors (unverified).
  </div>
</div>

<!-- Compact Selected Checker Inspector Strip (live graph-data.json + verified bounds) -->
{#if selectedChecker}
  {@const selKind =
    selectedChecker.powerTier === 'axiom-anchor'
      ? 'AXIOM ANCHOR'
      : selectedChecker.powerTier === 'anchor'
        ? 'EXTERNAL PROVER ANCHOR'
        : selectedChecker.powerTier === 'relative'
          ? 'SOUND (RELATIVE)'
          : selectedChecker.sound
            ? 'SOUND (UNCONDITIONAL)'
            : 'REJECTED / REFUTED'}
  {@const selCol =
    selectedChecker.powerTier === 'axiom-anchor'
      ? '#8b5cf6'
      : selectedChecker.powerTier === 'anchor'
        ? 'var(--accent-2)'
        : selectedChecker.powerTier === 'relative'
          ? '#0ea5e9'
          : selectedChecker.sound
            ? 'var(--ok)'
            : 'var(--err)'}
  <div class="tpm-insp">
    <div class="tpm-insp-left">
      <div class="tpm-insp-head">
        <span class="mono bold">{selectedChecker.label}</span>
        <span class="mono" style={`color:${selCol}`}>{selKind}</span>
        <span class="mono muted">· {selectedChecker.implTag ?? 'term'} · {selectedChecker.shortId}…</span>
      </div>
      {#if selectedChecker.strength}
        <div class="tpm-insp-meta mono">
          Strength: <strong>{selectedChecker.strength}</strong>
          {#if selectedChecker.modelInterface}
            <span> · model hypothesis: <strong>{selectedChecker.modelInterface}</strong></span>
          {/if}
        </div>
      {/if}
      {#if selectedChecker.summary}
        <div class="tpm-insp-summary muted">{selectedChecker.summary}</div>
      {/if}
      {#if selectedStratum}
        <div class="tpm-insp-bounds">
          <div class="tpm-ib">
            <span class="tpm-kicker">BB(n) TM</span>
            <span class="mono">{selectedStratum.bb.val}</span>
          </div>
          <div class="tpm-ib">
            <span class="tpm-kicker">BT(n) Exact M2</span>
            <span class="mono">{selectedStratum.bt.val}</span>
          </div>
          <div class="tpm-ib">
            <span class="tpm-kicker">BB_λ Exact M2</span>
            <span class="mono">{selectedStratum.bblam.val}</span>
          </div>
        </div>
        <div class="tpm-insp-unlocks">
          <span><strong class="ok">Unlocks:</strong> {selectedStratum.unlockShort}</span>
          <span>·</span>
          <span><strong class="warn">Blind to:</strong> {selectedStratum.blindShort}</span>
        </div>
      {/if}
      {#if selectedChecker.citation}
        <div class="tpm-insp-cite muted">Ref: {selectedChecker.citation}</div>
      {/if}
      <div class="muted" style="font-size:0.76rem;margin-top:0.35rem">
        Minimal logical anchor cut:
        <span class="mono">
          {selectedChecker.logicalAnchors.length > 0
            ? selectedChecker.logicalAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ')
            : 'None (external root or refuted)'}
        </span>
      </div>
    </div>

    <div class="tpm-insp-right">
      <div class="tpm-edges-grid">
        {#each selectedDirectRawEdges as e (e.id)}
          {@const isOut = e.src === selectedChecker.id}
          {@const other = nodeById.get(isOut ? e.dst : e.src)}
          {@const badge = edgeKindBadge(e)}
          <button
            type="button"
            class="edge-chip"
            title={e.note ?? e.citation ?? e.kind}
            onclick={() => { if (other) selectedCheckerId = other.id }}
          >
            <i class="fam-sq" style={`background:${badge.color}`}></i>
            <span class="mono">{isOut ? '→' : '←'}</span>
            <span>{other?.label ?? e.dst.slice(0, 8)}</span>
            <span class="mono" style={`color:${badge.color};font-size:0.66rem`}>{badge.text}</span>
          </button>
        {/each}
      </div>
      {#if showTransitive && selectedTransitiveEdges.length > 0}
        <div class="tpm-trans-box">
          <div class="mono muted" style="font-size:0.68rem;margin-bottom:0.25rem">
            TRANSITIVE IMPLICATIONS ({selectedTransitiveEdges.length})
          </div>
          <div class="tpm-edges-grid">
            {#each selectedTransitiveEdges.slice(0, 12) as te (te.id)}
              {@const isOut = te.source === selectedChecker.id}
              {@const other = nodeById.get(isOut ? te.target : te.source)}
              <button
                type="button"
                class="edge-chip edge-chip-trans"
                onclick={() => { if (other) selectedCheckerId = other.id }}
              >
                <span class="mono muted">{isOut ? '⤏' : '⤎'}</span>
                <span>{other?.label ?? ''}</span>
                <span class="mono muted" style="font-size:0.65rem">via {te.via}</span>
              </button>
            {/each}
            {#if selectedTransitiveEdges.length > 12}
              <span class="mono muted" style="font-size:0.7rem;align-self:center">
                +{selectedTransitiveEdges.length - 12} more
              </span>
            {/if}
          </div>
        </div>
      {/if}
    </div>
  </div>
{/if}

<style>
  .mono { font-family: var(--font-mono); }
  .bold { font-weight: 700; }
  .muted { color: var(--fg-muted); }
  .ok { color: var(--ok); }
  .warn { color: var(--warn); }
  .err { color: var(--err); }

  .tpm-kpis {
    display: grid;
    grid-template-columns: repeat(4, minmax(0, 1fr));
    border: 1px solid var(--border);
    border-radius: 6px;
    background: var(--bg-elev);
    margin-bottom: 0.75rem;
    overflow: hidden;
  }
  .tpm-kpi {
    padding: 0.7rem 0.9rem;
    border-right: 1px solid var(--border);
  }
  .tpm-kpi:last-child { border-right: none; }
  .tpm-kicker {
    font-family: var(--font-mono);
    font-size: 0.64rem;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--fg-faint);
  }
  .tpm-kpi-v {
    font-family: var(--font-mono);
    font-size: 1.05rem;
    font-weight: 600;
    color: var(--fg);
    margin-top: 0.15rem;
  }
  .tpm-kpi-sub {
    font-size: 0.71rem;
    color: var(--fg-muted);
    margin-top: 0.1rem;
  }

  .tpm-stage {
    border: 1px solid var(--border);
    border-radius: 6px;
    background: var(--bg-elev);
    overflow: hidden;
    margin-bottom: 0.85rem;
  }

  .tpm-toolbar {
    display: flex;
    flex-direction: column;
    gap: 0.45rem;
    padding: 0.55rem 0.85rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg-panel);
  }
  .tpm-bar-row {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.38rem 0.48rem;
  }
  .tpm-primary-btn {
    background: var(--accent);
    color: var(--bg-elev);
    border: 1px solid var(--accent);
    border-radius: 5px;
    padding: 0.28rem 0.72rem;
    font-family: var(--font-mono);
    font-size: 0.74rem;
    font-weight: 600;
    cursor: pointer;
    white-space: nowrap;
  }
  .tpm-primary-btn:hover { opacity: 0.92; }

  .tpm-range-lbl {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    font-size: 0.73rem;
    color: var(--fg-muted);
  }
  .tpm-range-lbl input[type='range'] {
    width: 120px;
    accent-color: var(--accent);
    cursor: pointer;
  }
  .tpm-val {
    font-size: 0.72rem;
    min-width: 2.2rem;
    color: var(--fg);
  }
  .tpm-lbl {
    font-family: var(--font-mono);
    font-size: 0.68rem;
    color: var(--fg-muted);
  }
  .tpm-sep {
    width: 1px;
    height: 16px;
    background: var(--border-strong);
  }
  .tpm-inline-grp {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.35rem;
  }

  .tpm-seg {
    display: inline-flex;
    border: 1px solid var(--border-strong);
    border-radius: 5px;
    overflow: hidden;
    background: var(--bg-elev);
  }
  .tpm-seg-btn {
    border: none;
    border-right: 1px solid var(--border);
    background: transparent;
    color: var(--fg-muted);
    padding: 0.22rem 0.55rem;
    font-size: 0.7rem;
    cursor: pointer;
  }
  .tpm-seg-btn:last-child { border-right: none; }
  .tpm-seg-btn:hover { background: var(--bg-panel); color: var(--fg); }
  .tpm-seg-btn.active {
    background: var(--accent);
    color: var(--bg-elev);
    font-weight: 600;
  }

  .tpm-select-lbl {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
  }
  .tpm-select {
    font-family: var(--font-mono);
    font-size: 0.7rem;
    padding: 0.22rem 0.45rem;
    border: 1px solid var(--border-strong);
    border-radius: 5px;
    background: var(--bg-elev);
    color: var(--fg);
    max-width: 250px;
  }

  .tpm-pill {
    display: inline-flex;
    align-items: center;
    gap: 0.28rem;
    padding: 0.16rem 0.4rem;
    border-radius: 5px;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg-muted);
    font-family: var(--font-mono);
    font-size: 0.65rem;
    cursor: pointer;
    opacity: 0.62;
  }
  .tpm-pill.on {
    opacity: 1;
    border-color: var(--border-strong);
    color: var(--fg);
  }
  .tpm-pill:hover { border-color: var(--accent); }

  .tpm-zoom-grp {
    margin-left: auto;
    display: inline-flex;
    gap: 0.25rem;
  }
  .tpm-zbtn {
    padding: 0.18rem 0.48rem;
    border: 1px solid var(--border);
    border-radius: 4px;
    background: var(--bg-elev);
    color: var(--fg);
    font-family: var(--font-mono);
    font-size: 0.7rem;
    cursor: pointer;
  }
  .tpm-zbtn:hover { border-color: var(--accent); }

  .sw-line {
    display: inline-block;
    width: 14px;
    height: 0;
    border-top: 2px solid var(--fg-muted);
  }
  .solid-ok { border-top-color: var(--ok); }
  .dash-rel { border-top: 2px dashed #0ea5e9; }
  .dot-imp { border-top: 2px dotted var(--warn); }
  .dot-trans { border-top: 1.5px dotted var(--fg-faint); }
  .dot-k {
    display: inline-block;
    width: 7px;
    height: 7px;
    border-radius: 50%;
    margin-right: 0.25rem;
    vertical-align: middle;
  }

  .tpm-svg {
    display: block;
    width: 100%;
    height: auto;
    cursor: grab;
    user-select: none;
    background: var(--bg-elev);
  }
  .tpm-svg.grabbing { cursor: grabbing; }

  .rank-line {
    stroke: var(--border);
    stroke-width: 0.75;
    stroke-dasharray: 2 5;
  }
  .rank-line.ceiling-rank {
    stroke: var(--border-strong);
  }
  .rank-lbl {
    font-family: var(--font-mono);
    font-size: 8.6px;
    fill: var(--fg-faint);
    letter-spacing: 0.04em;
  }
  .godel-ceiling-line {
    stroke: var(--warn);
    stroke-width: 1.25;
    stroke-dasharray: 6 4;
    opacity: 0.78;
  }
  .godel-ceiling-pill {
    fill: var(--bg-elev);
    stroke: var(--warn);
    stroke-width: 1;
  }
  .godel-ceiling-lbl {
    font-family: var(--font-mono);
    font-size: 8.4px;
    font-weight: 600;
    fill: var(--warn);
    letter-spacing: 0.05em;
  }

  .eq-hull {
    fill: var(--bg-panel);
    stroke: var(--ok);
    stroke-width: 1.2;
  }
  .hull-lbl {
    font-family: var(--font-mono);
    font-size: 8.5px;
    fill: var(--ok);
    font-weight: 600;
  }
  .badge-lbl {
    font-family: var(--font-mono);
    font-size: 8.5px;
    fill: var(--ok);
    font-weight: 700;
  }

  .round-node { cursor: pointer; }
  .node-disc { fill: var(--bg-elev); }
  .node-disc.node-anchor { fill: var(--bg-code); }
  .node-disc.node-axiom { fill: var(--bg-elev); }
  .node-disc.node-relative { fill: var(--bg-elev); }
  .node-lbl {
    font-family: var(--font-mono);
    font-size: 10.5px;
    fill: var(--fg);
    font-weight: 500;
    pointer-events: none;
  }
  .node-lbl.bold { font-weight: 700; }

  .col-h {
    font-family: var(--font-mono);
    font-size: 10.5px;
    font-weight: 700;
    fill: var(--fg);
  }
  .col-s {
    font-family: var(--font-mono);
    font-size: 8.5px;
    fill: var(--fg-muted);
  }
  .bar-track {
    fill: var(--bg-code);
    stroke: var(--border);
    stroke-width: 0.7;
  }
  .bar-tick {
    stroke: var(--fg);
    stroke-width: 1.3;
  }
  .bar-q {
    font-family: var(--font-mono);
    font-size: 8.4px;
    fill: var(--fg-muted);
  }
  .bar-q.muted-q {
    font-style: italic;
    fill: var(--fg-faint);
  }
  .bar-clickable { cursor: pointer; }

  .probe-line {
    stroke: var(--warn);
    stroke-width: 1.6;
    stroke-dasharray: 6 4;
  }
  .probe-lbl-bg {
    fill: var(--bg-elev);
    opacity: 0.92;
  }
  .probe-lbl {
    font-family: var(--font-mono);
    font-size: 9px;
    font-weight: 600;
    fill: var(--warn);
  }

  .tpm-foot {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.5rem;
    padding: 0.45rem 0.85rem;
    border-top: 1px solid var(--border);
    background: var(--bg-panel);
    font-size: 0.7rem;
    color: var(--fg-muted);
  }
  .tpm-legend {
    display: flex;
    flex-wrap: wrap;
    gap: 0.35rem 0.8rem;
    align-items: center;
  }
  .tpm-legend span {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
  }

  .tpm-honesty {
    padding: 0.55rem 0.85rem;
    border-top: 1px solid var(--border);
    font-size: 0.74rem;
    line-height: 1.5;
    color: var(--fg-muted);
    background: var(--bg-elev);
  }
  .tpm-honesty code {
    font-family: var(--font-mono);
    font-size: 0.7rem;
    background: var(--bg-code);
    padding: 0.05rem 0.3rem;
    border-radius: 3px;
    color: var(--fg);
  }

  .tpm-insp {
    display: grid;
    grid-template-columns: minmax(0, 1.35fr) minmax(0, 1fr);
    gap: 1rem;
    padding: 0.85rem 1rem;
    border: 1px solid var(--border);
    border-radius: 6px;
    background: var(--bg-elev);
    margin-bottom: 0.85rem;
  }
  .tpm-insp-head {
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.45rem;
    font-size: 0.84rem;
  }
  .tpm-insp-meta {
    font-size: 0.74rem;
    color: var(--fg);
    margin-top: 0.25rem;
  }
  .tpm-insp-summary {
    font-size: 0.78rem;
    line-height: 1.45;
    margin-top: 0.3rem;
  }
  .tpm-insp-bounds {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 0.45rem;
    margin-top: 0.55rem;
  }
  .tpm-ib {
    padding: 0.35rem 0.5rem;
    border: 1px solid var(--border);
    border-radius: 4px;
    background: var(--bg-panel);
    display: flex;
    flex-direction: column;
    gap: 0.1rem;
    font-size: 0.71rem;
  }
  .tpm-insp-unlocks {
    display: flex;
    flex-wrap: wrap;
    gap: 0.4rem;
    margin-top: 0.4rem;
    font-size: 0.74rem;
    color: var(--fg-muted);
  }
  .tpm-insp-cite {
    font-size: 0.72rem;
    margin-top: 0.3rem;
  }
  .tpm-edges-grid {
    display: flex;
    flex-wrap: wrap;
    gap: 0.35rem;
  }
  .edge-chip {
    display: inline-flex;
    align-items: center;
    gap: 0.32rem;
    padding: 0.22rem 0.48rem;
    border: 1px solid var(--border);
    border-radius: 4px;
    background: var(--bg-panel);
    color: var(--fg);
    font-size: 0.72rem;
    cursor: pointer;
  }
  .edge-chip:hover { border-color: var(--accent); }
  .edge-chip-trans { background: var(--bg-elev); opacity: 0.88; }
  .fam-sq {
    display: inline-block;
    width: 7px;
    height: 7px;
    border-radius: 2px;
  }
  .tpm-trans-box {
    margin-top: 0.55rem;
    padding-top: 0.45rem;
    border-top: 1px dashed var(--border);
  }

  @media (max-width: 960px) {
    .tpm-kpis { grid-template-columns: repeat(2, minmax(0, 1fr)); }
    .tpm-insp { grid-template-columns: 1fr; }
    .tpm-insp-bounds { grid-template-columns: 1fr; }
  }
</style>
