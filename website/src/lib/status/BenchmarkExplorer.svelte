<script lang="ts">
  import Evidence from './Evidence.svelte'
  import { tick } from 'svelte'
  import { slide } from 'svelte/transition'
  import LangLogo from '$lib/status/LangLogo.svelte'
  import InfoTip from '$lib/status/InfoTip.svelte'
  import type { CodeModalTarget } from '$lib/status/CodeModal.svelte'
  import type {
    BenchmarkTaskMeta,
    BenchmarkVariantRow,
    DomainId,
    DomainMeta,
    HvLangRow,
  } from '$lib/status/benchmarks'

  interface Props {
    benchmarks: BenchmarkTaskMeta[]
    domains: DomainMeta[]
    activeBenchmark: BenchmarkTaskMeta | null
    variants: BenchmarkVariantRow[] | null
    variantsLoading: boolean
    dispTodayRow: HvLangRow | null
    strictSafe: boolean
    warmJit?: boolean
    onSelectBenchmark: (id: string) => void
    onClearBenchmark: () => void
    onHoverLang: (id: string | null) => void
    onPinLang: (id: string) => void
    onOpenCode: (target: CodeModalTarget) => void
    onScrollToPlot: () => void
  }

  let {
    benchmarks,
    domains,
    activeBenchmark,
    variants,
    variantsLoading,
    dispTodayRow,
    strictSafe,
    warmJit = false,
    onSelectBenchmark,
    onClearBenchmark,
    onHoverLang,
    onPinLang,
    onOpenCode,
    onScrollToPlot,
  }: Props = $props()

  const domainById = $derived(new Map(domains.map(d => [d.id, d])))

  let suiteFilter = $state<'all' | DomainId>('all')
  let showAllVariants = $state(true)
  let localSafeOnly = $state(false)
  let trackFilter = $state<string>('all')
  let query = $state('')

  type SortCol =
    | 'lang'
    | 'variant'
    | 'elapsedSec'
    | 'timeMs'
    | 'speedRatio'
    | 'memMb'
    | 'gzBytes'
    | 'compileMs'
    | 'coldMs'
    | 'incrLeafMs'
    | 'rps'
    | 'latAvgMs'
    | 'latMaxMs'
    | 'passPct'
    | 'tcbLoc'
    | 'hv'

  let sortCol = $state<SortCol>('elapsedSec')
  let sortDir = $state<1 | -1>(1)

  // Reset default sort when switching benchmarks, and make sure the selected benchmark is visible in the suite filter
  $effect(() => {
    const bm = activeBenchmark
    if (!bm) return
    query = ''
    trackFilter = 'all'
    localSafeOnly = strictSafe
    if (suiteFilter !== 'all' && suiteFilter !== bm.domain) {
      suiteFilter = bm.domain
    }
    if (bm.domain === 'd1') {
      sortCol = 'elapsedSec'
      sortDir = 1
    } else if (bm.domain === 'd2') {
      sortCol = 'rps'
      sortDir = -1
    } else if (bm.domain === 'd3' || bm.domain === 'd4') {
      sortCol = 'timeMs'
      sortDir = 1
    } else if (bm.domain === 'd6') {
      sortCol = 'incrLeafMs'
      sortDir = 1
    } else {
      sortCol = 'passPct'
      sortDir = -1
    }
  })

  let anchorRaf = 0

  async function toggleBenchmarkRow(id: string, rowEl?: HTMLElement | null) {
    if (anchorRaf) {
      cancelAnimationFrame(anchorRaf)
      anchorRaf = 0
    }
    const startTop = rowEl ? rowEl.getBoundingClientRect().top : null

    if (activeBenchmark?.id === id) {
      onClearBenchmark()
    } else {
      onSelectBenchmark(id)
    }

    // Keep the clicked row glued under the cursor across any header/drawer height change (open, close, or switch)
    if (startTop !== null && rowEl && typeof window !== 'undefined') {
      await tick()
      if (rowEl.isConnected) {
        const immediate = rowEl.getBoundingClientRect().top - startTop
        if (Math.abs(immediate) > 0.25) window.scrollBy(0, immediate)
      }
      const startTime = performance.now()
      const step = () => {
        if (!rowEl.isConnected) return
        const drift = rowEl.getBoundingClientRect().top - startTop
        if (Math.abs(drift) > 0.5) window.scrollBy(0, drift)
        if (performance.now() - startTime < 260) {
          anchorRaf = requestAnimationFrame(step)
        } else {
          anchorRaf = 0
        }
      }
      anchorRaf = requestAnimationFrame(step)
    }
  }

  function setSort(col: SortCol, defaultDir: 1 | -1 = 1) {
    if (sortCol === col) {
      sortDir = sortDir === 1 ? -1 : 1
    } else {
      sortCol = col
      sortDir = defaultDir
    }
  }

  const sortArrow = (col: SortCol) => (sortCol === col ? (sortDir === 1 ? ' ▴' : ' ▾') : '')

  const shortLangName = (label: string) => label.replace(/\s*\(.*?\)\s*/g, '').trim()

  const filteredBenchmarks = $derived(
    suiteFilter === 'all' ? benchmarks : benchmarks.filter(b => b.domain === suiteFilter),
  )

  const suiteCounts = $derived.by(() => {
    const counts: Record<string, number> = { all: benchmarks.length }
    for (const b of benchmarks) counts[b.domain] = (counts[b.domain] ?? 0) + 1
    return counts
  })

  const hasUnsafeVariants = $derived(Boolean(variants?.some(v => v.safe === false)))
  const availableTracks = $derived(Array.from(new Set((variants ?? []).map(v => v.track).filter((x): x is string => Boolean(x)))).sort())

  const filteredAndSortedVariants = $derived.by(() => {
    const src = variants ?? []
    const q = query.trim().toLowerCase()
    const effSafe = strictSafe || localSafeOnly
    let list = src.filter(r => {
      if (effSafe && r.safe === false) return false
      if (trackFilter !== 'all' && r.track !== trackFilter) return false
      if (!showAllVariants && !r.isBestForLang) return false
      if (q && !r.langLabel.toLowerCase().includes(q) && !r.variant.toLowerCase().includes(q)) return false
      return true
    })

    if (!showAllVariants && (effSafe || trackFilter !== 'all')) {
      const seen = new Set(list.map(r => r.langId))
      for (const r of src) {
        if ((effSafe && r.safe === false) || (trackFilter !== 'all' && r.track !== trackFilter) || seen.has(r.langId)) continue
        if (q && !r.langLabel.toLowerCase().includes(q) && !r.variant.toLowerCase().includes(q)) continue
        list.push(r)
        seen.add(r.langId)
      }
    }

    const effElapsedSec = (r: BenchmarkVariantRow): number | null =>
      warmJit && r.warmElapsedSec != null ? r.warmElapsedSec : (r.elapsedSec ?? null)
    const effTimeMs = (r: BenchmarkVariantRow): number | null =>
      warmJit && r.warmTimeMs != null ? r.warmTimeMs : (r.timeMs ?? null)
    const effSpeedRatio = (r: BenchmarkVariantRow): number | null =>
      warmJit && r.warmSpeedRatio != null ? r.warmSpeedRatio : (r.speedRatio ?? null)

    const numVal = (r: BenchmarkVariantRow, col: SortCol): number | null => {
      switch (col) {
        case 'elapsedSec': return effElapsedSec(r)
        case 'timeMs': return effTimeMs(r)
        case 'speedRatio': return effSpeedRatio(r)
        case 'memMb': return r.memMb ?? null
        case 'gzBytes': return r.gzBytes ?? null
        case 'compileMs': return r.compileMs ?? null
        case 'coldMs': return r.coldMs ?? null
        case 'incrLeafMs': return r.incrLeafMs ?? null
        case 'rps': return r.rps ?? null
        case 'latAvgMs': return r.latAvgMs ?? null
        case 'latMaxMs': return r.latMaxMs ?? null
        case 'passPct': return r.passPct ?? null
        case 'tcbLoc': return r.tcbLoc ?? null
        case 'hv': return r.hv ?? null
        default: return null
      }
    }

    return [...list].sort((a, b) => {
      if (sortCol === 'lang') return a.langLabel.localeCompare(b.langLabel) * sortDir
      if (sortCol === 'variant') return a.variant.localeCompare(b.variant) * sortDir
      const va = numVal(a, sortCol)
      const vb = numVal(b, sortCol)
      if (va == null && vb == null) return a.langLabel.localeCompare(b.langLabel)
      if (va == null) return 1
      if (vb == null) return -1
      if (va !== vb) return (va - vb) * sortDir
      return a.langLabel.localeCompare(b.langLabel)
    })
  })

  const uniqueLangCount = $derived(new Set((variants ?? []).map(v => v.langId)).size)

  function fmtSec(s: number): string {
    if (s < 0.1) return `${(s * 1000).toFixed(1)} ms`
    if (s < 1) return `${Math.round(s * 1000)} ms`
    return s < 10 ? `${s.toFixed(2)} s` : `${s.toFixed(1)} s`
  }

  function fmtMs(ms: number): string {
    if (ms < 10) return `${ms.toFixed(2)} ms`
    if (ms < 1000) return `${Math.round(ms)} ms`
    return `${(ms / 1000).toFixed(2)} s`
  }

  function fmtMb(mb: number): string {
    return mb < 10 ? `${mb.toFixed(1)} MB` : `${Math.round(mb)} MB`
  }

  function fmtRps(rps: number): string {
    if (rps >= 1_000_000) return `${(rps / 1_000_000).toFixed(2)}M/s`
    if (rps >= 10_000) return `${Math.round(rps / 1000)}k/s`
    return `${(rps / 1000).toFixed(1)}k/s`
  }

  function fmtLoc(loc: number): string {
    if (loc >= 1_000_000) return `${(loc / 1_000_000).toFixed(1)}M`
    if (loc >= 1_000) return `${Math.round(loc / 1000)}k`
    return `${loc}`
  }

  function heatLevel(v: number | null): string {
    if (v == null) return 'none'
    if (v >= 82) return 'hi'
    if (v >= 65) return 'mid'
    if (v >= 45) return 'lo'
    return 'vlo'
  }

  function formatVariantMetrics(bm: BenchmarkTaskMeta, r: BenchmarkVariantRow): string {
    const parts: string[] = []
    if (bm.domain === 'd1') {
      const sec = warmJit && r.warmElapsedSec != null ? r.warmElapsedSec : r.elapsedSec
      if (sec != null) parts.push(`${fmtSec(sec)}${warmJit && r.warmElapsedSec != null ? ' (JIT steady)' : ''}`)
      if (r.memMb != null) parts.push(fmtMb(r.memMb))
      if (r.gzBytes != null) parts.push(`${r.gzBytes.toLocaleString()} B`)
    } else if (bm.domain === 'd2') {
      if (r.rps != null) parts.push(fmtRps(r.rps))
      if (r.latAvgMs != null) parts.push(`${r.latAvgMs.toFixed(2)} ms avg`)
      if (r.latMaxMs != null) parts.push(`${r.latMaxMs.toFixed(1)} ms max tail`)
    } else if (bm.domain === 'd3' || bm.domain === 'd4') {
      const ms = warmJit && r.warmTimeMs != null ? r.warmTimeMs : r.timeMs
      if (ms != null) parts.push(`${fmtMs(ms)}${warmJit && r.warmTimeMs != null ? ' (JIT steady)' : ''}`)
      if (r.memMb != null) parts.push(fmtMb(r.memMb))
    } else if (bm.domain === 'd6') {
      if (r.incrLeafMs != null) parts.push(`${fmtMs(r.incrLeafMs)} leaf`)
      if (r.coldMs != null) parts.push(`${fmtMs(r.coldMs)} cold`)
    } else {
      if (r.passPct != null) parts.push(`${r.passPct.toFixed(1)}%`)
      if (r.tcbLoc != null) parts.push(`${fmtLoc(r.tcbLoc)} LOC`)
    }
    return parts.join(' · ')
  }

  function openVariantCode(bm: BenchmarkTaskMeta, r: BenchmarkVariantRow) {
    onPinLang(r.langId)
    const codeUrl =
      r.codeUrl ??
      (r.sourceFile
        ? `https://github.com/libdither/disp/blob/main/${r.sourceFile}`
        : r.provenance.kind === 'external'
          ? r.provenance.url
          : undefined)
    onOpenCode({
      title: bm.name,
      langId: r.langId,
      langLabel: r.langLabel,
      assurance: r.assurance,
      assuranceClass: r.assuranceClass,
      variant: r.variant,
      metrics: formatVariantMetrics(bm, r) + (r.calibrated ? ' · Calibrated time and RAM · Direct code size' : ''),
      sourceFile: r.sourceFile,
      codeUrl,
    })
  }
</script>

<div class="sec-block explorer-block">
  <div class="sec-head">
    <div class="head-left">
      <span class="bold" style="color:var(--fg)">BENCHMARKS &amp; CATEGORY WINNERS</span>
      <span class="muted">Click any benchmark to expand its sortable variants &amp; sync the graph</span>
    </div>
    <div class="suite-tabs mono" role="tablist" aria-label="Filter benchmarks by suite">
      <button type="button" role="tab" aria-selected={suiteFilter === 'all'} class="mini-btn" class:active={suiteFilter === 'all'} onclick={() => (suiteFilter = 'all')}>
        All ({suiteCounts.all ?? 0})
      </button>
      {#each (['d1', 'd2', 'd3', 'd4', 'd5', 'd6'] as DomainId[]) as did}
        <button type="button" role="tab" aria-selected={suiteFilter === did} class="mini-btn" class:active={suiteFilter === did} onclick={() => (suiteFilter = did)}>
          {domainById.get(did)?.short ?? did} ({suiteCounts[did] ?? 0})
        </button>
      {/each}
    </div>
  </div>

  <!-- Accordion List: Benchmark rows stay in place; clicking expands inline smoothly -->
  <div class="bm-list">
    <div class="bm-list-head mono">
      <span>Benchmark</span>
      <span>Category Winners</span>
      <span class="r">Disp (today)</span>
      <span class="r">Variants</span>
    </div>

    {#each filteredBenchmarks as bm (bm.id)}
      {@const isOpen = activeBenchmark?.id === bm.id}
      {@const dispEntry = dispTodayRow?.tasks[bm.id] ?? null}
      <div class="bm-item" class:open={isOpen}>
        <button
          type="button"
          class="bm-row"
          aria-expanded={isOpen}
          onclick={ev => toggleBenchmarkRow(bm.id, ev.currentTarget)}
        >
          <span class="bm-name-cell">
            <span class="bm-name-line">
              <span class="chev mono" class:rot={isOpen} aria-hidden="true">▸</span>
              <span class="mono bold bm-link-title">{bm.name}</span>
              <span class="suite-tag mono muted">{domainById.get(bm.domain)?.short ?? bm.domain}</span>
            </span>
            <span class="bm-sub muted">{bm.measuredDims.join(' · ')}</span>
          </span>

          <span class="winner-chips">
            {#each (bm.winners ?? []) as w (w.category)}
              <span class="win-chip" title={`${w.category}: ${w.langLabel} (${w.variant ?? ''}) — ${w.valueDisplay}`}>
                <span class="win-cat">{w.category}</span>
                <LangLogo id={w.langId} size={15} />
                <span class="win-lang">{shortLangName(w.langLabel)}</span>
                <span class="win-val mono">{w.valueDisplay}</span>
              </span>
            {/each}
          </span>

          <span class="r mono disp-col">
            {#if dispEntry}
              <span class="disp-pill">
                <span class="phone-label">Disp</span>
                <Evidence kind={dispEntry.calibrated ? 'Calibrated' : 'Direct'} />
                <span class="ok">{dispEntry.primaryDisplay}</span>
                {#if dispEntry.gzBytes}
                  <span class="muted">· {dispEntry.gzBytes} B</span>
                {/if}
              </span>
            {:else}
              <span class="muted">—</span>
            {/if}
          </span>

          <span class="r mono muted var-cta">
            {bm.variantCount ?? 0}<span class="phone-label">&nbsp;variants</span>
          </span>
        </button>

        {#if isOpen}
          <div class="bm-drawer" transition:slide={{ duration: 210 }}>
            <div class="drawer-bar">
              <p class="drawer-summary muted">{bm.summary}</p>
              <div class="drawer-bar-links mono">
                <button type="button" class="mini-btn" onclick={onScrollToPlot}>↑ Graph</button>
                <a class="ext-link" href={bm.externalUrl} target="_blank" rel="noreferrer">Official source</a>
                <button type="button" class="mini-btn" onclick={onClearBenchmark}>Close ✕</button>
              </div>
            </div>

            <div class="drill-controls">
              <div class="mode-switch" role="group" aria-label="Variant display">
                <button
                  type="button"
                  class="mini-btn"
                  class:active={!showAllVariants}
                  onclick={() => (showAllVariants = false)}
                >Best per language ({uniqueLangCount})</button>
                <button
                  type="button"
                  class="mini-btn"
                  class:active={showAllVariants}
                  onclick={() => (showAllVariants = true)}
                >All variants ({variants?.length ?? bm.variantCount ?? 0})</button>
              </div>

              <input
                type="search"
                class="filter-input mono"
                placeholder="Filter language or variant…"
                bind:value={query}
              />

              {#if availableTracks.length > 1}
                <div class="mode-switch" role="group" aria-label="Track filter">
                  <button type="button" class="mini-btn" class:active={trackFilter === 'all'} onclick={() => (trackFilter = 'all')}>All tracks</button>
                  {#each availableTracks as tr}
                    <button type="button" class="mini-btn" class:active={trackFilter === tr} onclick={() => (trackFilter = tr)}>{tr}</button>
                  {/each}
                </div>
              {/if}

              {#if hasUnsafeVariants}
                <label class="safe-chk mono">
                  <input type="checkbox" bind:checked={localSafeOnly} disabled={strictSafe} />
                  Safe only
                </label>
              {/if}

              <span class="mono muted count-note">
                Showing {filteredAndSortedVariants.length} · click any row to view code
              </span>
            </div>

            {#if variantsLoading && !variants}
              <div class="loading-box mono muted">Loading all variants for {bm.name}…</div>
            {:else}
              <div class="tbl-wrap drill-tbl-wrap">
                <table class="data-tbl">
                  <thead>
                    <tr>
                      <th class="r">#</th>
                      <th class="sortable"><button type="button" class="sort-btn" onclick={() => setSort('lang', 1)}>Language{sortArrow('lang')}</button></th>
                      <th class="sortable"><button type="button" class="sort-btn" onclick={() => setSort('variant', 1)}>Variant{sortArrow('variant')}</button></th>

                      {#if bm.domain === 'd1'}
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('elapsedSec', 1)}>Time{sortArrow('elapsedSec')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('speedRatio', 1)}>Slowdown{sortArrow('speedRatio')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('memMb', 1)}>Memory{sortArrow('memMb')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('gzBytes', 1)}>Code Size{sortArrow('gzBytes')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('compileMs', 1)}>Compile{sortArrow('compileMs')}</button></th>
                      {:else if bm.domain === 'd2'}
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('rps', -1)}>Throughput{sortArrow('rps')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('latAvgMs', 1)}>Avg Lat{sortArrow('latAvgMs')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('latMaxMs', 1)}>Max Tail{sortArrow('latMaxMs')}</button></th>
                      {:else if bm.domain === 'd3' || bm.domain === 'd4'}
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('timeMs', 1)}>Time{sortArrow('timeMs')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('speedRatio', 1)}>Slowdown{sortArrow('speedRatio')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('memMb', 1)}>Memory{sortArrow('memMb')}</button></th>
                      {:else if bm.domain === 'd6'}
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('incrLeafMs', 1)}>Leaf Edit CPU{sortArrow('incrLeafMs')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('coldMs', 1)}>Cold Build CPU{sortArrow('coldMs')}</button></th>
                      {:else}
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('passPct', -1)}>Pass Rate{sortArrow('passPct')}</button></th>
                        <th class="r sortable"><button type="button" class="sort-btn" onclick={() => setSort('tcbLoc', 1)}>Kernel LOC{sortArrow('tcbLoc')}</button></th>
                      {/if}

                      <th class="r sortable">
                        <button type="button" class="sort-btn" onclick={() => setSort('hv', -1)}>Balance{sortArrow('hv')}</button>
                        <InfoTip align="right" title="Per-Variant Balance Score" text="0–100 single-point hypervolume across all dimensions measured by this benchmark (higher = closer to ideal on every axis)." />
                      </th>
                    </tr>
                  </thead>
                  <tbody>
                    {#each filteredAndSortedVariants as r, idx (`${r.id}:${idx}`)}
                      <tr
                        class="var-click-row"
                        class:disp-row={r.isDisp}
                        role="button"
                        tabindex="0"
                        title={`Click to view ${r.langLabel} (${r.variant}) implementation code`}
                        onmouseenter={() => onHoverLang(r.langId)}
                        onclick={() => openVariantCode(bm, r)}
                        onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); openVariantCode(bm, r) } }}
                      >
                        <td class="r mono muted">{idx + 1}</td>
                        <td>
                          <span class="lang-cell">
                            <LangLogo id={r.langId} size={16} />
                            <span class="mono" class:disp-bold={r.isDisp}>{r.langLabel}</span>
                            <span class="amark" class:hi={r.assurance >= 85} class:mid={r.assurance >= 60 && r.assurance < 85} title={`Assurance ${r.assurance.toFixed(1)}${r.assuranceLo != null && r.assuranceHi != null ? ` [${r.assuranceLo.toFixed(1)}–${r.assuranceHi.toFixed(1)}]` : ''}${r.assuranceClass ? ` · ${r.assuranceClass}` : ''}`}>{Math.round(r.assurance)}</span>
                          </span>
                          {#if r.isDisp}
                            <div><Evidence kind={r.calibrated ? 'Calibrated' : 'Direct'} /></div>
                          {/if}
                        </td>
                        <td class="mono muted var-name">
                          <span class="var-text">{r.variant}</span>
                          {#if r.safe === false}
                            <span class="tag unsafe" title="Uses unsafe code or C FFI">unsafe/FFI</span>
                          {/if}
                          {#if warmJit && r.jitSteadyMs != null}
                            <span class="tag" title={`Warm JIT steady-state median (${r.jitClass ?? 'steady-state'})`}>JIT steady</span>
                          {/if}
                          <span class="code-cue" aria-hidden="true">&lt;/&gt;</span>
                        </td>

                        {#if bm.domain === 'd1'}
                          {@const sec = warmJit && r.warmElapsedSec != null ? r.warmElapsedSec : r.elapsedSec}
                          {@const ratio = warmJit && r.warmSpeedRatio != null ? r.warmSpeedRatio : r.speedRatio}
                          <td class="r mono bold">{sec != null ? fmtSec(sec) : '—'}</td>
                          <td class="r mono muted">{ratio != null ? `${ratio < 10 ? ratio.toFixed(2) : ratio.toFixed(1)}×` : '—'}</td>
                          <td class="r mono">{r.memMb != null ? fmtMb(r.memMb) : '—'}</td>
                          <td class="r mono">{r.gzBytes != null ? `${r.gzBytes.toLocaleString()} B` : '—'}</td>
                          <td class="r mono muted">{r.compileMs != null ? fmtMs(r.compileMs) : '—'}</td>
                        {:else if bm.domain === 'd2'}
                          <td class="r mono bold">{r.rps != null ? fmtRps(r.rps) : '—'}</td>
                          <td class="r mono">{r.latAvgMs != null ? `${r.latAvgMs.toFixed(2)} ms` : '—'}</td>
                          <td class="r mono">{r.latMaxMs != null ? `${r.latMaxMs.toFixed(1)} ms` : '—'}</td>
                        {:else if bm.domain === 'd3' || bm.domain === 'd4'}
                          {@const ms = warmJit && r.warmTimeMs != null ? r.warmTimeMs : r.timeMs}
                          {@const ratio = warmJit && r.warmSpeedRatio != null ? r.warmSpeedRatio : r.speedRatio}
                          <td class="r mono bold">{ms != null ? fmtMs(ms) : '—'}</td>
                          <td class="r mono muted">{ratio != null ? `${ratio < 10 ? ratio.toFixed(2) : ratio.toFixed(1)}×` : '—'}</td>
                          <td class="r mono">{r.memMb != null ? fmtMb(r.memMb) : '—'}</td>
                        {:else if bm.domain === 'd6'}
                          <td class="r mono bold">{r.incrLeafMs != null ? fmtMs(r.incrLeafMs) : '—'}</td>
                          <td class="r mono">{r.coldMs != null ? fmtMs(r.coldMs) : '—'}</td>
                        {:else}
                          <td class="r mono bold">{r.passPct != null ? `${r.passPct.toFixed(1)}%` : '12/12 pilot'}</td>
                          <td class="r mono">{r.tcbLoc != null ? `${fmtLoc(r.tcbLoc)} LOC` : '—'}</td>
                        {/if}

                        <td class="r mono" data-heat={heatLevel(r.hv)}>{r.hv != null ? r.hv.toFixed(1) : '—'}</td>
                      </tr>
                    {/each}
                  </tbody>
                </table>
              </div>
            {/if}
          </div>
        {/if}
      </div>
    {/each}
  </div>
</div>

<style>
  .explorer-block {
    margin-bottom: 1.25rem;
  }
  .sec-head {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.5rem 0.75rem;
    font-size: 0.72rem;
    letter-spacing: 0.04em;
    margin-bottom: 0.5rem;
  }
  .head-left {
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.5rem;
  }
  .suite-tabs,
  .mode-switch {
    display: inline-flex;
    flex-wrap: wrap;
    gap: 0.25rem;
  }
  .mini-btn {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg-muted);
    padding: 0.2rem 0.5rem;
    font-family: var(--font-mono);
    font-size: 0.7rem;
    cursor: pointer;
    transition: border-color 0.12s, color 0.12s, background 0.12s;
  }
  .mini-btn:hover {
    border-color: var(--fg-muted);
    color: var(--fg);
  }
  .mini-btn.active {
    border-color: var(--accent);
    background: var(--accent-soft, rgba(16, 185, 129, 0.1));
    color: var(--accent);
    font-weight: 600;
  }

  /* Accordion List */
  .bm-list {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    overflow-x: auto;
  }
  .bm-list-head {
    display: grid;
    grid-template-columns: minmax(175px, 1.1fr) minmax(300px, 2.5fr) minmax(175px, 1fr) 64px;
    gap: 0.6rem;
    padding: 0.42rem 0.65rem;
    background: var(--bg-soft, var(--bg));
    border-bottom: 1px solid var(--border);
    font-size: 0.67rem;
    font-weight: 600;
    letter-spacing: 0.04em;
    color: var(--fg-muted);
    text-transform: uppercase;
  }
  .bm-item {
    border-bottom: 1px solid var(--border);
  }
  .bm-item:last-child {
    border-bottom: none;
  }
  .bm-item.open {
    background: color-mix(in oklab, var(--accent) 3%, var(--bg-elev));
  }
  .bm-row {
    display: grid;
    grid-template-columns: minmax(175px, 1.1fr) minmax(300px, 2.5fr) minmax(175px, 1fr) 64px;
    align-items: center;
    gap: 0.6rem;
    width: 100%;
    padding: 0.46rem 0.65rem;
    background: transparent;
    border: none;
    text-align: left;
    color: var(--fg);
    cursor: pointer;
    transition: background 0.12s;
  }
  .bm-row:hover {
    background: var(--bg-soft, rgba(128, 128, 128, 0.05));
  }
  .bm-row:hover .bm-link-title,
  .bm-item.open .bm-link-title {
    color: var(--accent);
  }
  .phone-label { display: none; }
  @media (max-width: 820px) {
    .phone-label { display: inline; }
    .bm-list-head {
      display: none;
    }
    .bm-row {
      grid-template-columns: minmax(0, 1fr) auto;
      gap: 0.4rem;
    }
    .bm-name-cell, .winner-chips { grid-column: 1 / -1; }
    .disp-col .disp-pill { justify-content: flex-start; font-size: 0.71rem; }
    .bm-row .disp-col { text-align: left; }
    .bm-row .var-cta { font-size: 0.68rem; }
  }
  @media (max-width: 360px) {
    .bm-row .disp-col { grid-column: 1 / -1; }
    .bm-row .var-cta { justify-self: start; }
  }

  .chev {
    display: inline-block;
    font-size: 0.78rem;
    color: var(--fg-faint);
    transition: transform 0.18s ease, color 0.12s;
    width: 0.7rem;
  }
  .chev.rot {
    transform: rotate(90deg);
    color: var(--accent);
  }
  .bm-name-cell {
    display: flex;
    flex-direction: column;
    min-width: 0;
  }
  .bm-name-line {
    display: flex;
    align-items: center;
    gap: 0.35rem;
  }
  .bm-sub {
    font-size: 0.68rem;
    margin-top: 0.08rem;
    padding-left: 1.05rem;
  }
  .suite-tag {
    font-size: 0.63rem;
    padding: 0.04rem 0.32rem;
    border: 1px solid var(--border);
    background: var(--bg);
  }

  .winner-chips {
    display: flex;
    flex-wrap: wrap;
    gap: 0.32rem;
  }
  .win-chip {
    display: inline-flex;
    align-items: center;
    gap: 0.28rem;
    padding: 0.14rem 0.42rem;
    border: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.71rem;
    white-space: nowrap;
  }
  .win-cat {
    font-family: var(--font-mono);
    font-size: 0.61rem;
    color: var(--fg-faint);
    text-transform: uppercase;
    letter-spacing: 0.03em;
  }
  .win-lang {
    font-weight: 600;
    color: var(--fg);
  }
  .win-val {
    color: var(--fg-muted);
    font-size: 0.7rem;
  }

  .disp-pill {
    display: inline-flex;
    flex-wrap: wrap;
    justify-content: flex-end;
    align-items: center;
    gap: 0.3rem;
    white-space: nowrap;
    font-size: 0.75rem;
  }
  .var-cta {
    font-size: 0.74rem;
    white-space: nowrap;
  }

  /* Inline expanded drawer */
  .bm-drawer {
    border-top: 1px dashed var(--border-strong);
    background: var(--bg);
    padding: 0.6rem 0.75rem 0.75rem;
  }
  .drawer-bar {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.4rem 0.75rem;
    margin-bottom: 0.5rem;
  }
  .drawer-summary {
    margin: 0;
    font-size: 0.76rem;
    flex: 1 1 280px;
  }
  .drawer-bar-links {
    display: inline-flex;
    align-items: center;
    gap: 0.45rem;
    font-size: 0.7rem;
  }
  .drill-controls {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.45rem 0.65rem;
    margin-bottom: 0.55rem;
  }
  .filter-input {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg);
    padding: 0.22rem 0.5rem;
    font-size: 0.72rem;
    min-width: 215px;
  }
  .safe-chk {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    font-size: 0.7rem;
    color: var(--fg-muted);
    cursor: pointer;
  }
  .count-note {
    margin-left: auto;
    font-size: 0.69rem;
  }
  .loading-box {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 1rem;
    text-align: center;
    font-size: 0.76rem;
  }

  .tbl-wrap {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    overflow-x: auto;
  }
  .drill-tbl-wrap {
    max-height: 430px;
    overflow-y: auto;
  }

  table.data-tbl {
    width: 100%;
    border-collapse: collapse;
    font-size: 0.77rem;
  }
  table.data-tbl thead th {
    position: sticky;
    top: 0;
    z-index: 2;
    background: var(--bg-soft, var(--bg));
    border-bottom: 1px solid var(--border);
    padding: 0.42rem 0.55rem;
    text-align: left;
    font-family: var(--font-mono);
    font-size: 0.67rem;
    font-weight: 600;
    letter-spacing: 0.04em;
    color: var(--fg-muted);
    white-space: nowrap;
  }
  table.data-tbl th.r {
    text-align: right;
  }
  table.data-tbl th.sortable {
    user-select: none;
  }
  table.data-tbl th.sortable .sort-btn {
    all: unset;
    cursor: pointer;
    font: inherit;
    letter-spacing: inherit;
    text-transform: inherit;
    color: inherit;
  }
  table.data-tbl th.sortable .sort-btn:hover,
  table.data-tbl th.sortable .sort-btn:focus-visible {
    color: var(--fg);
  }
  table.data-tbl th.sortable .sort-btn:focus-visible {
    outline: 2px solid var(--accent);
    outline-offset: 2px;
    border-radius: 3px;
  }
  table.data-tbl td {
    padding: 0.4rem 0.55rem;
    border-bottom: 1px solid var(--border);
    vertical-align: middle;
  }
  table.data-tbl tbody tr:last-child td {
    border-bottom: none;
  }
  table.data-tbl tr.var-click-row {
    cursor: pointer;
  }
  table.data-tbl tr.var-click-row:hover {
    background: var(--bg-soft, rgba(128, 128, 128, 0.06));
  }
  table.data-tbl tr.var-click-row:hover .var-text {
    color: var(--accent);
    text-decoration: underline;
    text-decoration-style: dotted;
  }
  table.data-tbl tr.var-click-row:hover .code-cue {
    opacity: 0.9;
  }
  table.data-tbl tr.disp-row {
    background: rgba(16, 185, 129, 0.06);
  }

  .lang-cell {
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
    white-space: nowrap;
  }
  .var-name {
    max-width: 280px;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .code-cue {
    margin-left: 0.4rem;
    font-size: 0.64rem;
    color: var(--accent);
    opacity: 0;
    transition: opacity 0.12s;
  }
  .tag {
    display: inline-block;
    font-size: 0.61rem;
    padding: 0.02rem 0.28rem;
    margin-left: 0.25rem;
    border: 1px solid var(--border);
    vertical-align: middle;
  }
  .tag.unsafe {
    border-color: #d97706;
    color: #d97706;
  }
  .amark {
    display: inline-block;
    font-family: var(--font-mono);
    font-size: 0.62rem;
    padding: 0.02rem 0.26rem;
    border: 1px solid var(--border);
    border-radius: 3px;
    color: var(--fg-faint);
  }
  .amark.mid {
    color: var(--fg-muted);
    border-color: var(--border-strong);
  }
  .amark.hi {
    border-color: color-mix(in oklab, var(--ok) 45%, var(--border));
    color: var(--ok);
    font-weight: 600;
  }
  .ext-link {
    font-size: 0.7rem;
    color: var(--accent);
    text-decoration: none;
  }
  .ext-link:hover {
    text-decoration: underline;
  }

  .mono { font-family: var(--font-mono); }
  .bold { font-weight: 600; }
  .disp-bold { font-weight: 700; color: var(--ok); }
  .ok { color: var(--ok); }
  .muted { color: var(--fg-muted); }
  .r { text-align: right; }

  td[data-heat='hi'] { color: var(--ok); font-weight: 600; }
  td[data-heat='mid'] { color: var(--fg); }
  td[data-heat='lo'] { color: var(--fg-muted); }
  td[data-heat='vlo'] { color: var(--fg-faint); }
</style>
