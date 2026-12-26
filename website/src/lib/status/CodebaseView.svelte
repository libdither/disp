<script lang="ts">
  import categoryData from '$lib/status/category-data.json'
  import { layoutTwoCategory } from '$lib/status/cat-layout'

  interface CatObject {
    id: string
    kind: string
    stratum: number
    file: string
    equivClass: string | null
    degree: number
    inCore: boolean
  }
  interface CatHomBundle {
    id: string
    dom: string
    cod: string
    kind: 'equiv' | 'opt' | 'functor' | 'fn'
    count: number
    label: string
    morphisms: { name: string; file: string; typeSig: string }[]
    twoCellIds: string[]
  }
  interface CatTwoCell {
    id: string
    name: string
    category: string
    dom: string
    cod: string
    trust: 'PROVED' | 'TESTED'
    speedup: string
    witness: string
    file: string
    square: { tl: string; tr: string; bl: string; br: string; top: string; bot: string; left: string; right: string }
    specCode: string
    optCode: string
  }

  const cData = categoryData as unknown as {
    stats: {
      filesParsed: number
      totalObjects: number
      coreObjects: number
      totalMorphisms: number
      homBundles: number
      optRewrites: number
      optProofs: number
      eqProofs: number
      twoCells: number
    }
    objects: CatObject[]
    homBundles: CatHomBundle[]
    twoCells: CatTwoCell[]
  }
  const twoCellById = new Map(cData.twoCells.map(t => [t.id, t]))

  let catSubView = $state<'graph' | 'matrix'>('graph')
  let catFilters = $state<Record<'equiv' | 'opt' | 'functor' | 'fn', boolean>>({
    equiv: true,
    opt: true,
    functor: true,
    fn: false,
  })
  let catCoreOnly = $state(true)
  let catHideTree = $state(true)
  let selectedBundleId = $state<string | null>('hom:Nat:U64:equiv')
  let selectedTwoCellId = $state<string>('tc:nat-u64')
  let selectedObjId = $state<string | null>(null)

  function toggleCatFilter(k: 'equiv' | 'opt' | 'functor' | 'fn') {
    catFilters = { ...catFilters, [k]: !catFilters[k] }
  }

  // Pan & zoom state for 2-Category canvas
  let catTx = $state(0)
  let catTy = $state(0)
  let catSc = $state(1)
  let catDragging = $state(false)
  let catDragStart = { x: 0, y: 0 }

  function onCatDown(ev: PointerEvent) {
    if ((ev.target as Element).closest('[data-hit]')) return
    catDragging = true
    catDragStart = { x: ev.clientX - catTx, y: ev.clientY - catTy }
    ;(ev.currentTarget as Element).setPointerCapture(ev.pointerId)
  }
  function onCatMove(ev: PointerEvent) {
    if (!catDragging) return
    catTx = ev.clientX - catDragStart.x
    catTy = ev.clientY - catDragStart.y
  }
  function onCatUp() {
    catDragging = false
  }
  function onCatWheel(ev: WheelEvent) {
    ev.preventDefault()
    const svg = ev.currentTarget as SVGSVGElement
    const rect = svg.getBoundingClientRect()
    const mx = ((ev.clientX - rect.left) / rect.width) * catLayout.width
    const my = ((ev.clientY - rect.top) / rect.height) * catLayout.height
    const factor = ev.deltaY < 0 ? 1.12 : 0.89
    const next = Math.max(0.55, Math.min(2.6, catSc * factor))
    catTx = mx - (mx - catTx) * (next / catSc)
    catTy = my - (my - catTy) * (next / catSc)
    catSc = next
  }
  function zoomCat(factor: number) {
    const next = Math.max(0.55, Math.min(2.6, catSc * factor))
    const cx = catLayout.width / 2
    const cy = catLayout.height / 2
    catTx = cx - (cx - catTx) * (next / catSc)
    catTy = cy - (cy - catTy) * (next / catSc)
    catSc = next
  }
  function resetCatView() {
    catTx = 0
    catTy = 0
    catSc = 1
  }

  const visibleCatBundles = $derived.by(() => {
    const allowedObjs = new Set(
      cData.objects
        .filter(o => (!catCoreOnly || o.inCore) && !(catHideTree && o.id === 'Tree'))
        .map(o => o.id),
    )
    return cData.homBundles.filter(
      b => catFilters[b.kind] && allowedObjs.has(b.dom) && allowedObjs.has(b.cod),
    )
  })

  const visibleCatObjects = $derived.by(() => {
    const touched = new Set<string>()
    for (const b of visibleCatBundles) {
      touched.add(b.dom)
      touched.add(b.cod)
    }
    return cData.objects.filter(
      o => (!catCoreOnly || o.inCore) && !(catHideTree && o.id === 'Tree') && (touched.has(o.id) || (catCoreOnly && o.degree >= 20)),
    )
  })

  const catLayout = $derived(layoutTwoCategory(visibleCatObjects, visibleCatBundles))

  function catKindColor(k: 'equiv' | 'opt' | 'functor' | 'fn'): string {
    if (k === 'equiv') return 'var(--accent-2)'
    if (k === 'opt') return 'var(--ok)'
    if (k === 'functor') return 'var(--warn)'
    return 'var(--fg-muted)'
  }

  function catObjColor(kind: string): string {
    if (kind === 'repr') return 'var(--accent-2)'
    if (kind === 'functor') return 'var(--warn)'
    if (kind === 'effect' || kind === 'machine') return 'var(--ok)'
    return 'var(--fg)'
  }

  function selectBundle(b: CatHomBundle) {
    selectedBundleId = b.id
    selectedObjId = null
    if (b.twoCellIds.length > 0) selectedTwoCellId = b.twoCellIds[0]!
  }

  function selectTwoCell(tc: CatTwoCell) {
    selectedTwoCellId = tc.id
    const match = cData.homBundles.find(b => b.twoCellIds.includes(tc.id))
    if (match) selectedBundleId = match.id
  }

  const activeBundle = $derived(
    (selectedBundleId ? cData.homBundles.find(b => b.id === selectedBundleId) : null) ??
      visibleCatBundles[0] ??
      cData.homBundles[0] ??
      null,
  )
  const activeTwoCell = $derived(
    twoCellById.get(selectedTwoCellId) ??
      (activeBundle?.twoCellIds[0] ? twoCellById.get(activeBundle.twoCellIds[0]) : null) ??
      cData.twoCells[0]!,
  )

  const matrixObjects = $derived.by(() => {
    const pool = cData.objects.filter(o => o.inCore && !(catHideTree && o.id === 'Tree'))
    return pool.slice(0, 12)
  })
  const matrixCellMap = $derived.by(() => {
    const map = new Map<string, { count: number; bundles: CatHomBundle[]; hasEquiv: boolean; hasOpt: boolean }>()
    for (const b of cData.homBundles) {
      const k = `${b.dom}->${b.cod}`
      let cur = map.get(k)
      if (!cur) {
        cur = { count: 0, bundles: [], hasEquiv: false, hasOpt: false }
        map.set(k, cur)
      }
      cur.count += b.count
      cur.bundles.push(b)
      if (b.kind === 'equiv') cur.hasEquiv = true
      if (b.kind === 'opt' || b.twoCellIds.length > 0) cur.hasOpt = true
    }
    return map
  })
  let selectedMatrixKey = $state<string>('List->List')
  const selectedMatrixCell = $derived(matrixCellMap.get(selectedMatrixKey) ?? null)

  // Interactive Flywheel break-even slider
  let callsExp = $state(2.0)
  const callsN = $derived(Math.round(Math.pow(10, callsExp)))
  const breakEvenTiers = $derived.by(() => {
    const raw = [
      { name: 'Pure Cold Disp (0s opt)', setupMs: 0, runMs: 52.0, col: 'var(--fg-faint)' },
      { name: 'Verified Module Cache (.disp-cache)', setupMs: 34, runMs: 0.5, col: 'var(--accent-2)' },
      { name: 'Native Flywheel (bin/disp + x86-64)', setupMs: 3100, runMs: 0.08, col: 'var(--warn)' },
      { name: 'Kernel-Certified (strict)', setupMs: 12000, runMs: 0.006, col: 'var(--ok)' },
      { name: 'Offline Vectorized (SIMD frontier)', setupMs: 30000, runMs: 0.003, col: '#8b5cf6' },
    ]
    const scored = raw.map(t => ({ ...t, amort: t.setupMs / callsN + t.runMs }))
    const minA = Math.min(...scored.map(s => s.amort))
    const maxLog = Math.log10(Math.max(...scored.map(s => s.amort)) * 1000 + 1)
    return scored.map(s => ({
      ...s,
      isBest: s.amort === minA,
      pct: Math.max(4, (Math.log10(s.amort * 1000 + 1) / maxLog) * 100),
      fmt:
        s.amort >= 1000
          ? `${(s.amort / 1000).toFixed(2)} s`
          : s.amort >= 1
            ? `${s.amort.toFixed(1)} ms`
            : `${(s.amort * 1000).toFixed(1)} µs`,
    }))
  })
</script>

<section class="view-body">
  <!-- Filter & View Toolbar -->
  <div class="plot-toolbar">
    <div class="sw-group">
      <span class="kicker">VIEW:</span>
      <button type="button" class="sw-btn" class:active={catSubView === 'graph'} onclick={() => (catSubView = 'graph')}>2-Cat Graph</button>
      <button type="button" class="sw-btn" class:active={catSubView === 'matrix'} onclick={() => (catSubView = 'matrix')}>Hom-Set Matrix</button>
    </div>

    {#if catSubView === 'graph'}
      <div class="sw-group">
        <span class="kicker">MORPHISMS:</span>
        <button type="button" class="sq-toggle" class:on={catFilters.equiv} onclick={() => toggleCatFilter('equiv')}>
          <span class="sq" style={catFilters.equiv ? 'background:var(--accent-2);border-color:var(--accent-2);color:#fff' : ''}>{catFilters.equiv ? '✓' : ''}</span>
          Equiv / Codec (≃)
        </button>
        <button type="button" class="sq-toggle" class:on={catFilters.opt} onclick={() => toggleCatFilter('opt')}>
          <span class="sq" style={catFilters.opt ? 'background:var(--ok);border-color:var(--ok);color:#fff' : ''}>{catFilters.opt ? '✓' : ''}</span>
          Opt 2-Cells (.opt / x86)
        </button>
        <button type="button" class="sq-toggle" class:on={catFilters.functor} onclick={() => toggleCatFilter('functor')}>
          <span class="sq" style={catFilters.functor ? 'background:var(--warn);border-color:var(--warn);color:#fff' : ''}>{catFilters.functor ? '✓' : ''}</span>
          Functors / Effects
        </button>
        <button type="button" class="sq-toggle" class:on={catFilters.fn} onclick={() => toggleCatFilter('fn')}>
          <span class="sq" style={catFilters.fn ? 'background:var(--fg-muted);border-color:var(--fg-muted);color:#fff' : ''}>{catFilters.fn ? '✓' : ''}</span>
          Pure Functions
        </button>
      </div>
      <div class="sw-group">
        <button type="button" class="sq-toggle" class:on={!catCoreOnly} onclick={() => (catCoreOnly = !catCoreOnly)}>
          <span class="sq" style={!catCoreOnly ? 'background:var(--fg);border-color:var(--fg);color:var(--bg)' : ''}>{!catCoreOnly ? '✓' : ''}</span>
          All {cData.stats.totalObjects} objects
        </button>
        <button type="button" class="sq-toggle" class:on={catHideTree} onclick={() => (catHideTree = !catHideTree)}>
          <span class="sq" style={catHideTree ? 'background:var(--fg);border-color:var(--fg);color:var(--bg)' : ''}>{catHideTree ? '✓' : ''}</span>
          Hide Tree hub
        </button>
      </div>
    {:else}
      <div class="sw-group">
        <button type="button" class="sq-toggle" class:on={catHideTree} onclick={() => (catHideTree = !catHideTree)}>
          <span class="sq" style={catHideTree ? 'background:var(--fg);border-color:var(--fg);color:var(--bg)' : ''}>{catHideTree ? '✓' : ''}</span>
          Hide Tree hub
        </button>
        <span class="mono muted" style="font-size:0.74rem">
          {cData.stats.filesParsed} .disp files · {cData.stats.totalObjects} objects · {cData.stats.totalMorphisms} morphisms · {cData.stats.optRewrites} .opt rewrites
        </span>
      </div>
    {/if}
  </div>

  {#if catSubView === 'graph'}
    <!-- Intelligent 2-Category Pannable Canvas (non-overlapping header bar + collision-free SVG) -->
    <div class="poset-stage">
      <div class="stage-head">
        <div class="hud-title mono">
          <span>2-CATEGORY OF DISP ({catLayout.nodes.length} OBJECTS · {visibleCatBundles.length} HOM-BUNDLES)</span>
          <span class="hud-hint">· CLICK ANY ARROW OR OBJECT FOR 2-CELLS</span>
        </div>
        <div class="hud-actions">
          <button type="button" class="hud-btn" onclick={() => zoomCat(1.2)} aria-label="Zoom in">+</button>
          <button type="button" class="hud-btn" onclick={() => zoomCat(0.83)} aria-label="Zoom out">−</button>
          <button type="button" class="hud-btn" onclick={resetCatView}>Reset</button>
        </div>
      </div>

      <div class="pan-svg-wrap">
        <!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
        <svg
          class="pan-svg"
          class:grabbing={catDragging}
          viewBox={`0 0 ${catLayout.width} ${catLayout.height}`}
          role="application"
          aria-label="Interactive 2-Category graph of Disp types, morphisms, and optimizations"
          onpointerdown={onCatDown}
          onpointermove={onCatMove}
          onpointerup={onCatUp}
          onpointercancel={onCatUp}
          onwheel={onCatWheel}
        >
          <defs>
            {#each [['equiv', 'var(--accent-2)'], ['opt', 'var(--ok)'], ['functor', 'var(--warn)'], ['fn', 'var(--fg-muted)']] as [tag, col]}
              <marker id={`cat-arr-${tag}`} viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
                <path d="M 1 1 L 7 4 L 1 7 z" fill={col} />
              </marker>
            {/each}
          </defs>

          <g transform={`translate(${catTx.toFixed(1)}, ${catTy.toFixed(1)}) scale(${catSc.toFixed(3)})`}>
            <!-- Compressed semantic strata dividers -->
            {#each catLayout.strataBands as sb, idx}
              {#if idx > 0}
                <line x1={sb.x} y1="16" x2={sb.x} y2={catLayout.height - 20} class="rank-line" />
              {/if}
              <text x={sb.x + sb.w / 2} y="28" text-anchor="middle" class="rank-lbl">{sb.label}</text>
            {/each}

            <!-- Equivalence-orbit dashed hulls -->
            {#each catLayout.hulls as h (h.id)}
              <rect x={h.x} y={h.y} width={h.w} height={h.h} rx="18" class="orbit-hull" />
              <text x={h.x + h.w / 2} y={h.y - 6} text-anchor="middle" class="orbit-lbl">{h.label}</text>
            {/each}

            <!-- Bundled Hom(A, B) arrows -->
            {#each visibleCatBundles as b (b.id)}
              {@const g = catLayout.edgeGeoms.get(b.id)}
              {#if g}
                {@const isSel = activeBundle?.id === b.id}
                {@const touchesObj = !selectedObjId || b.dom === selectedObjId || b.cod === selectedObjId}
                {@const col = catKindColor(b.kind)}
                <g
                  class="cat-edge"
                  data-hit="1"
                  role="button"
                  tabindex="0"
                  aria-label={`Inspect ${b.dom} to ${b.cod}: ${b.label}`}
                  opacity={isSel ? 1 : touchesObj ? (b.kind === 'fn' ? 0.55 : 0.88) : 0.16}
                  onclick={() => selectBundle(b)}
                  onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectBundle(b) } }}
                >
                  <path
                    d={g.d}
                    fill="none"
                    stroke={col}
                    stroke-width={isSel ? 2.6 : b.kind === 'equiv' || b.kind === 'opt' ? 1.7 : 1.15}
                    stroke-dasharray={b.kind === 'opt' ? '5 3' : undefined}
                    marker-end={`url(#cat-arr-${b.kind})`}
                    marker-start={b.kind === 'equiv' ? `url(#cat-arr-${b.kind})` : undefined}
                  />
                  {#if isSel || g.showLabel}
                    {#if g.leader}
                      <line
                        x1={g.mx.toFixed(1)}
                        y1={g.my.toFixed(1)}
                        x2={g.lx.toFixed(1)}
                        y2={g.ly.toFixed(1)}
                        stroke={col}
                        stroke-width="0.7"
                        stroke-dasharray="2 2"
                        opacity="0.45"
                      />
                    {/if}
                    <text x={g.lx.toFixed(1)} y={g.ly.toFixed(1)} text-anchor="middle" class="edge-lbl" class:bold={isSel} fill={col}>
                      {b.label}
                    </text>
                  {/if}
                </g>
              {/if}
            {/each}

            <!-- Round object nodes -->
            {#each catLayout.nodes as o (o.id)}
              {@const isObjSel = selectedObjId === o.id || activeBundle?.dom === o.id || activeBundle?.cod === o.id}
              {@const col = catObjColor(o.kind)}
              <g
                class="round-node"
                data-hit="1"
                role="button"
                tabindex="0"
                aria-label={`Filter object ${o.id}`}
                opacity={!selectedObjId || isObjSel ? 1 : 0.35}
                onclick={() => (selectedObjId = selectedObjId === o.id ? null : o.id)}
                onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectedObjId = selectedObjId === o.id ? null : o.id } }}
              >
                {#if selectedObjId === o.id}
                  <circle cx={o.x} cy={o.y} r={o.r + 5} fill="none" stroke={col} stroke-width="1.4" stroke-dasharray="3 2" />
                {/if}
                <circle
                  cx={o.x}
                  cy={o.y}
                  r={o.r}
                  class="node-disc"
                  stroke={col}
                  stroke-width={isObjSel ? 2.1 : 1.45}
                  stroke-dasharray={o.kind === 'repr' ? '3 2' : undefined}
                />
                <text
                  x={o.x}
                  y={o.y + 3.2}
                  text-anchor="middle"
                  class="node-lbl"
                  class:compact={o.id.length >= 8}
                  class:bold={isObjSel}
                >
                  {o.id}
                </text>
              </g>
            {/each}
          </g>
        </svg>
      </div>

      <div class="hud-bl">
        <div class="legend-inline">
          <span><i class="dot-k" style="background:var(--accent-2)"></i>≃ Isomorphism / Codec</span>
          <span><i class="dot-k" style="background:var(--ok)"></i>.opt / x86 2-Cell</span>
          <span><i class="dot-k" style="background:var(--warn)"></i>Functor / Effect</span>
          <span class="mono">dashed circle = alt representation</span>
        </div>
        <span class="mono muted">{Math.round(catSc * 100)}%</span>
      </div>
    </div>
  {:else}
    <!-- View C: Dense Zero-Crossing Hom-Set Matrix Atlas -->
    <div class="matrix-grid">
      <div class="tbl-wrap">
        <table class="mat-tbl">
          <thead>
            <tr>
              <th class="corner">dom \ cod</th>
              {#each matrixObjects as col (col.id)}
                <th>{col.id}</th>
              {/each}
            </tr>
          </thead>
          <tbody>
            {#each matrixObjects as row (row.id)}
              <tr>
                <th class="row-h">{row.id}</th>
                {#each matrixObjects as col (col.id)}
                  {@const k = `${row.id}->${col.id}`}
                  {@const cell = matrixCellMap.get(k)}
                  {#if cell}
                    <td
                      class="mat-cell"
                      class:sel={selectedMatrixKey === k}
                      class:has-opt={cell.hasOpt}
                      class:has-eq={cell.hasEquiv && !cell.hasOpt}
                      onclick={() => {
                        selectedMatrixKey = k
                        if (cell.bundles[0]) selectBundle(cell.bundles[0])
                      }}
                    >
                      <span class="mono">{cell.count}</span>
                      {#if cell.hasEquiv}<span class="info">≃</span>{/if}
                      {#if cell.hasOpt}<span class="ok">★</span>{/if}
                    </td>
                  {:else}
                    <td class="mat-empty">·</td>
                  {/if}
                {/each}
              </tr>
            {/each}
          </tbody>
        </table>
      </div>

      <aside class="mat-drawer">
        <div class="kicker">HOM-SET INSPECTOR</div>
        <div class="mono bold" style="margin:0.25rem 0 0.5rem">Hom({selectedMatrixKey.replace('->', ', ')})</div>
        {#if selectedMatrixCell}
          {#each selectedMatrixCell.bundles as b (b.id)}
            <div class="mat-bundle">
              <div class="mat-bhead">
                <span class="mono" style={`color:${catKindColor(b.kind)}`}>{b.kind.toUpperCase()} · {b.count}</span>
                {#if b.twoCellIds.length > 0}
                  <button type="button" class="sw-btn active" onclick={() => selectBundle(b)}>Inspect 2-cell ↓</button>
                {/if}
              </div>
              {#each b.morphisms.slice(0, 8) as m}
                <div class="mat-mrow">
                  <span class="mono">{m.name}</span>
                  <span class="mono muted" style="font-size:0.7rem">{m.file}</span>
                </div>
              {/each}
            </div>
          {/each}
        {:else}
          <p class="muted">Click any non-empty cell to inspect its morphisms and 2-cells.</p>
        {/if}
      </aside>
    </div>
  {/if}

  <!-- View B: Commutative-Square Transformation Workbench -->
  <div class="sec-block">
    <div class="sec-head">
      <span>2-CELL TRANSFORMATION &amp; COMMUTATIVE SQUARE WORKBENCH ({cData.twoCells.length})</span>
      <span class="mono muted">verified .opt.disp rewrites · Equiv transport · x86-64 &amp; cache refinements</span>
    </div>

    <div class="wb-grid">
      <div class="wb-list">
        {#each cData.twoCells as tc (tc.id)}
          <button
            type="button"
            class="wb-item"
            class:active={activeTwoCell.id === tc.id}
            onclick={() => selectTwoCell(tc)}
          >
            <div class="wb-name mono">{tc.name}</div>
            <div class="wb-sub">
              <span class={tc.trust === 'PROVED' ? 'ok' : 'warn'}>{tc.trust}</span>
              <span>·</span>
              <span>{tc.speedup}</span>
            </div>
          </button>
        {/each}
      </div>

      <div class="wb-stage">
        <div class="wb-head">
          <div>
            <div class="mono bold">{activeTwoCell.name}</div>
            <div class="mono muted" style="font-size:0.74rem">{activeTwoCell.file} · witness: {activeTwoCell.witness}</div>
          </div>
          <div class="mono" class:ok={activeTwoCell.trust === 'PROVED'} class:warn={activeTwoCell.trust !== 'PROVED'}>
            {activeTwoCell.trust} · {activeTwoCell.speedup}
          </div>
        </div>

        <svg class="sq-svg" viewBox="0 0 540 196" role="img" aria-label={`Commutative square for ${activeTwoCell.name}`}>
          <defs>
            <marker id="sq-fg" viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
              <path d="M 1 1 L 7 4 L 1 7 z" fill="var(--fg)" />
            </marker>
            <marker id="sq-ok" viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
              <path d="M 1 1 L 7 4 L 1 7 z" fill="var(--ok)" />
            </marker>
            <marker id="sq-info" viewBox="0 0 8 8" refX="7" refY="4" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
              <path d="M 1 1 L 7 4 L 1 7 z" fill="var(--accent-2)" />
            </marker>
          </defs>

          <line x1="168" y1="44" x2="368" y2="44" stroke="var(--fg)" stroke-width="1.6" marker-end="url(#sq-fg)" />
          <text x="270" y="30" text-anchor="middle" class="sq-lbl">{activeTwoCell.square.top}</text>

          <line x1="168" y1="152" x2="368" y2="152" stroke="var(--ok)" stroke-width="2.1" marker-end="url(#sq-ok)" />
          <text x="270" y="175" text-anchor="middle" class="sq-lbl ok">{activeTwoCell.square.bot}</text>

          <line x1="98" y1="62" x2="98" y2="132" stroke="var(--accent-2)" stroke-width="1.5" marker-start="url(#sq-info)" marker-end="url(#sq-info)" />
          <text x="88" y="101" text-anchor="end" class="sq-side">{activeTwoCell.square.left}</text>

          <line x1="442" y1="62" x2="442" y2="132" stroke="var(--accent-2)" stroke-width="1.5" marker-start="url(#sq-info)" marker-end="url(#sq-info)" />
          <text x="452" y="101" text-anchor="start" class="sq-side">{activeTwoCell.square.right}</text>

          <text x="270" y="96" text-anchor="middle" class="sq-2cell">⇓</text>
          <text x="270" y="114" text-anchor="middle" class="sq-wit">{activeTwoCell.witness}</text>

          {#each [
            [98, 44, activeTwoCell.square.tl],
            [442, 44, activeTwoCell.square.tr],
            [98, 152, activeTwoCell.square.bl],
            [442, 152, activeTwoCell.square.br],
          ] as [cx, cy, label]}
            <rect x={Number(cx) - 66} y={Number(cy) - 16} width="132" height="32" class="sq-box" />
            <text x={cx} y={Number(cy) + 4} text-anchor="middle" class="sq-obj">{label}</text>
          {/each}
        </svg>

        <div class="sq-codes mono">
          <div><span class="muted">SPEC:</span> {activeTwoCell.specCode}</div>
          <div><span class="ok">OPT: </span> {activeTwoCell.optCode}</div>
        </div>

        {#if activeBundle}
          <div class="bundle-list">
            <div class="kicker" style="margin-bottom:0.35rem">
              ACTIVE HOM-BUNDLE: {activeBundle.dom} → {activeBundle.cod} ({activeBundle.count} morphisms)
            </div>
            <div class="bundle-chips">
              {#each activeBundle.morphisms.slice(0, 12) as m}
                <span class="m-item mono" title={`${m.typeSig} (${m.file})`}>{m.name}</span>
              {/each}
            </div>
          </div>
        {/if}
      </div>
    </div>
  </div>

  <!-- Interactive Flywheel Compute Allocation & Break-Even Explorer -->
  <div class="sec-block">
    <div class="sec-head">
      <span>FLYWHEEL COMPUTE ALLOCATION &amp; BREAK-EVEN EXPLORER</span>
      <span class="mono">amortized = (T_search + T_verify) / N + T_run</span>
    </div>
    <div class="breakeven-box">
      <div class="be-head">
        <span class="muted">Slide expected call volume <code>N</code> to see which optimization tier wins on amortized latency:</span>
        <label class="be-slider">
          <span class="mono">Calls N = <strong>{callsN.toLocaleString()}</strong></span>
          <input type="range" min="0" max="5" step="0.05" bind:value={callsExp} />
        </label>
      </div>
      <div class="be-rows">
        {#each breakEvenTiers as t}
          <div class="be-row">
            <span class="be-name">
              {t.name}
              {#if t.isBest}<strong class="mono ok"> · BEST</strong>{/if}
            </span>
            <div class="be-track"><div class="be-fill" style={`width:${t.pct.toFixed(0)}%;background:${t.col}`}></div></div>
            <span class="mono r" class:ok={t.isBest}>{t.fmt}</span>
          </div>
        {/each}
      </div>
    </div>
  </div>
</section>

<style>
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .muted { color: var(--fg-muted); }
  .bold { font-weight: 600; }
  .r { text-align: right; }
  .ok { color: var(--ok); }
  .warn { color: var(--warn); }
  .info { color: var(--accent-2); }
  button {
    font: inherit;
    color: inherit;
    background: none;
    border: none;
    padding: 0;
    cursor: pointer;
  }
  .kicker {
    font-family: var(--font-mono);
    font-size: 0.68rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
  }
  .be-slider input[type="range"] {
    width: 100%;
    accent-color: var(--accent);
  }
  .plot-toolbar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.8rem 1.4rem;
    padding: 0.45rem 0 0.7rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 0.9rem;
    font-size: 0.8rem;
  }
  .sw-group { display: flex; flex-wrap: wrap; align-items: center; gap: 0.8rem; }
  .sw-btn {
    color: var(--fg-muted);
    border-bottom: 1.5px solid transparent;
    padding: 0.15rem 0;
    font-size: 0.8rem;
  }
  .sw-btn:hover { color: var(--fg); }
  .sw-btn.active { color: var(--fg); border-bottom-color: var(--accent); font-weight: 600; }
  .sq-toggle {
    display: inline-flex;
    align-items: flex-start;
    gap: 0.4rem;
    font-size: 0.76rem;
    color: var(--fg-muted);
    text-align: left;
  }
  .sq-toggle:hover, .sq-toggle.on { color: var(--fg); }
  .sq {
    width: 12px;
    height: 12px;
    margin-top: 2px;
    flex-shrink: 0;
    border: 1px solid var(--border-strong);
    display: inline-flex;
    align-items: center;
    justify-content: center;
    font-size: 9px;
    line-height: 1;
  }
  .sq-toggle.on .sq { background: var(--accent); border-color: var(--accent); color: #fff; }
  .sec-block { margin-top: 1.5rem; content-visibility: auto; contain-intrinsic-size: 640px; }
  .sec-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.5rem;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    letter-spacing: 0.05em;
    color: var(--fg-muted);
    border-bottom: 1px solid var(--border-strong);
    padding-bottom: 0.45rem;
    margin-bottom: 0.5rem;
  }
  .tbl-wrap { overflow-x: auto; border: 1px solid var(--border); }

  /* Pannable 2-Category Stage — HUD lives in its own bar above SVG, never over strata labels */
  .poset-stage {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    overflow: hidden;
  }
  .stage-head {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.45rem 0.8rem;
    padding: 0.5rem 0.85rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg-panel);
  }
  .hud-title {
    display: flex;
    flex-wrap: wrap;
    gap: 0.35rem;
    font-size: 0.68rem;
    color: var(--fg-muted);
    letter-spacing: 0.04em;
    min-width: 0;
  }
  .hud-hint { color: var(--fg-faint); }
  .hud-actions {
    display: flex;
    gap: 0.3rem;
    flex-shrink: 0;
  }
  .hud-btn {
    padding: 0.2rem 0.55rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg);
  }
  .hud-btn:hover { border-color: var(--accent); color: var(--accent); }

  .pan-svg-wrap {
    overflow-x: auto;
    -webkit-overflow-scrolling: touch;
  }
  .pan-svg {
    display: block;
    width: 100%;
    min-width: 760px;
    height: auto;
    cursor: grab;
    user-select: none;
    touch-action: pan-x pan-y;
  }
  .pan-svg.grabbing { cursor: grabbing; }

  .rank-line {
    stroke: var(--border);
    stroke-width: 1;
    stroke-dasharray: 3 4;
  }
  .rank-lbl {
    fill: var(--fg-faint);
    font-family: var(--font-mono);
    font-size: 9.5px;
    font-weight: 600;
    letter-spacing: 0.05em;
  }
  .hud-bl {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.5rem 1rem;
    padding: 0.45rem 0.85rem;
    border-top: 1px solid var(--border);
    font-size: 0.72rem;
    color: var(--fg-muted);
  }
  .legend-inline { display: flex; flex-wrap: wrap; gap: 0.65rem 0.9rem; align-items: center; }
  .dot-k { display: inline-block; width: 8px; height: 8px; border-radius: 50%; margin-right: 0.35rem; vertical-align: middle; }

  .orbit-hull {
    fill: color-mix(in oklab, var(--accent-2) 6%, transparent);
    stroke: var(--accent-2);
    stroke-width: 1.15;
    stroke-dasharray: 4 3;
  }
  .orbit-lbl { fill: var(--accent-2); font-family: var(--font-mono); font-size: 8.8px; font-weight: 600; letter-spacing: 0.04em; }
  .round-node { cursor: pointer; transition: opacity 0.14s; }
  .node-disc { fill: var(--bg); }
  .node-lbl { fill: var(--fg); font-family: var(--font-mono); font-size: 9.6px; pointer-events: none; }
  .node-lbl.compact { font-size: 8.9px; }
  .cat-edge { cursor: pointer; transition: opacity 0.14s; }
  .edge-lbl { font-family: var(--font-mono); font-size: 8.8px; paint-order: stroke; stroke: var(--bg-elev); stroke-width: 3.5px; stroke-linejoin: round; }

  @media (max-width: 640px) {
    .hud-hint { display: none; }
    .stage-head { padding: 0.45rem 0.65rem; }
  }

  /* View 03C: Hom-Set Matrix Atlas */
  .matrix-grid {
    display: grid;
    grid-template-columns: minmax(0, 1.6fr) 310px;
    gap: 1rem;
    align-items: start;
  }
  @media (max-width: 960px) { .matrix-grid { grid-template-columns: minmax(0, 1fr); } }
  table.mat-tbl {
    width: 100%;
    border-collapse: collapse;
    font-family: var(--font-mono);
    font-size: 0.74rem;
  }
  table.mat-tbl th, table.mat-tbl td {
    border: 1px solid var(--border);
    padding: 0.36rem 0.4rem;
    text-align: center;
  }
  table.mat-tbl th {
    background: var(--bg-panel);
    color: var(--fg-muted);
    font-weight: 600;
    font-size: 0.68rem;
  }
  table.mat-tbl th.row-h { text-align: right; padding-right: 0.55rem; }
  table.mat-tbl th.corner { font-size: 0.64rem; color: var(--fg-faint); }
  table.mat-tbl td.mat-empty { color: var(--fg-faint); opacity: 0.45; }
  table.mat-tbl td.mat-cell { cursor: pointer; background: var(--bg-elev); white-space: nowrap; }
  table.mat-tbl td.mat-cell.has-opt { background: color-mix(in oklab, var(--ok) 11%, transparent); }
  table.mat-tbl td.mat-cell.has-eq { background: color-mix(in oklab, var(--accent-2) 11%, transparent); }
  table.mat-tbl td.mat-cell:hover { outline: 1.5px solid var(--accent); outline-offset: -1px; }
  table.mat-tbl td.mat-cell.sel { outline: 2px solid var(--fg); outline-offset: -2px; font-weight: 700; }
  .mat-drawer {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.85rem 0.95rem;
    font-size: 0.78rem;
  }
  .mat-bundle { border-top: 1px solid var(--border); padding-top: 0.55rem; margin-top: 0.55rem; }
  .mat-bhead { display: flex; justify-content: space-between; align-items: center; margin-bottom: 0.35rem; font-size: 0.72rem; }
  .mat-mrow { display: flex; justify-content: space-between; gap: 0.5rem; padding: 0.2rem 0; border-bottom: 1px dotted var(--border); font-size: 0.74rem; }

  /* View 03B: Commutative-Square Workbench */
  .wb-grid {
    display: grid;
    grid-template-columns: 280px minmax(0, 1fr);
    gap: 1rem;
    align-items: start;
  }
  @media (max-width: 860px) { .wb-grid { grid-template-columns: minmax(0, 1fr); } }
  .wb-list {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    max-height: 410px;
    overflow-y: auto;
  }
  .wb-item {
    display: block;
    width: 100%;
    text-align: left;
    padding: 0.6rem 0.75rem;
    border-bottom: 1px solid var(--border);
  }
  .wb-item:last-child { border-bottom: none; }
  .wb-item:hover { background: var(--bg-panel); }
  .wb-item.active {
    background: color-mix(in oklab, var(--ok) 8%, transparent);
    border-left: 2.5px solid var(--ok);
    padding-left: calc(0.75rem - 2.5px);
  }
  .wb-name { font-size: 0.78rem; font-weight: 600; }
  .wb-sub { display: flex; gap: 0.35rem; font-size: 0.7rem; color: var(--fg-muted); margin-top: 0.15rem; font-family: var(--font-mono); }
  .wb-stage {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.9rem 1rem;
  }
  .wb-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.5rem;
    padding-bottom: 0.65rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 0.65rem;
  }
  .sq-svg { display: block; width: 100%; max-width: 560px; margin: 0 auto; height: auto; }
  .sq-box { fill: var(--bg); stroke: var(--border-strong); stroke-width: 1.2; }
  .sq-obj { fill: var(--fg); font-family: var(--font-mono); font-size: 11px; font-weight: 600; }
  .sq-lbl { fill: var(--fg); font-family: var(--font-mono); font-size: 10.5px; font-weight: 600; }
  .sq-lbl.ok { fill: var(--ok); }
  .sq-side { fill: var(--accent-2); font-family: var(--font-mono); font-size: 10px; }
  .sq-2cell { fill: var(--ok); font-size: 18px; }
  .sq-wit { fill: var(--fg-muted); font-family: var(--font-mono); font-size: 9.5px; }
  .sq-codes {
    margin-top: 0.65rem;
    padding: 0.6rem 0.75rem;
    border: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.74rem;
    line-height: 1.65;
    overflow-x: auto;
  }
  .bundle-list { margin-top: 0.75rem; padding-top: 0.65rem; border-top: 1px solid var(--border); }
  .bundle-chips { display: flex; flex-wrap: wrap; gap: 0.35rem; }
  .m-item {
    padding: 0.18rem 0.45rem;
    border: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.72rem;
    color: var(--fg-muted);
  }

  /* Break-even box */
  .breakeven-box {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.95rem 1rem;
  }
  .be-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.75rem;
    margin-bottom: 0.85rem;
    font-size: 0.8rem;
  }
  .be-slider { display: flex; align-items: center; gap: 0.75rem; min-width: 0; flex: 1 1 220px; }
  .be-rows { display: flex; flex-direction: column; gap: 0.55rem; }
  .be-row {
    display: grid;
    grid-template-columns: 260px 1fr 82px;
    align-items: center;
    gap: 0.75rem;
    font-size: 0.8rem;
  }
  @media (max-width: 640px) { .be-row { grid-template-columns: minmax(0, 1fr) 70px; } .be-track { display: none; } }
  .be-track { height: 10px; background: var(--border); }
  .be-fill { height: 100%; }
</style>
