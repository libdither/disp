<script lang="ts">
  import { base } from '$app/paths'
  import LangLogo from '$lib/status/LangLogo.svelte'
  import InfoTip from '$lib/status/InfoTip.svelte'
  import {
    numbersCellHref,
    type BenchmarkTaskMeta,
    type BenchmarkVariantRow,
    type DomainId,
    type DomainMeta,
    type EvidenceRef,
    type HvLangRow,
  } from '$lib/status/benchmarks'

  interface Props {
    benchmarks: BenchmarkTaskMeta[]
    domains: DomainMeta[]
    activeBenchmark: BenchmarkTaskMeta | null
    variants: BenchmarkVariantRow[] | null
    variantsLoading: boolean
    dispTodayRow: HvLangRow | null
    strictSafe: boolean
    onSelectBenchmark: (id: string) => void
    onClearBenchmark: () => void
    onHoverLang: (id: string | null) => void
    onPinLang: (id: string) => void
  }

  let {
    benchmarks,
    domains,
    activeBenchmark,
    variants,
    variantsLoading,
    dispTodayRow,
    strictSafe,
    onSelectBenchmark,
    onClearBenchmark,
    onHoverLang,
    onPinLang,
  }: Props = $props()

  const domainById = $derived(new Map(domains.map(d => [d.id, d])))

  let suiteFilter = $state<'all' | DomainId>('all')
  let showAllVariants = $state(true)
  let localSafeOnly = $state(false)
  let query = $state('')
  let expandedCodeId = $state<string | null>(null)
  let dispSources = $state<Record<string, string> | null>(null)
  let dispSourcesLoading = $state(false)

  async function toggleInlineCode(rowId: string) {
    if (expandedCodeId === rowId) {
      expandedCodeId = null
      return
    }
    expandedCodeId = rowId
    if (!dispSources && !dispSourcesLoading) {
      dispSourcesLoading = true
      try {
        const mod = await import('$lib/status/disp-bench-sources')
        dispSources = mod.DISP_BENCH_SOURCES
      } finally {
        dispSourcesLoading = false
      }
    }
  }

  type SortCol =
    | 'lang'
    | 'variant'
    | 'elapsedSec'
    | 'timeMs'
    | 'speedRatio'
    | 'memMb'
    | 'gzBytes'
    | 'rps'
    | 'latAvgMs'
    | 'latMaxMs'
    | 'passPct'
    | 'tcbLoc'
    | 'hv'

  let sortCol = $state<SortCol>('elapsedSec')
  let sortDir = $state<1 | -1>(1)

  // Reset default sort when switching benchmarks
  $effect(() => {
    const bm = activeBenchmark
    if (!bm) return
    query = ''
    expandedCodeId = null
    localSafeOnly = strictSafe
    if (bm.domain === 'd1') {
      sortCol = 'elapsedSec'
      sortDir = 1
    } else if (bm.domain === 'd2') {
      sortCol = 'rps'
      sortDir = -1
    } else if (bm.domain === 'd3' || bm.domain === 'd4') {
      sortCol = 'timeMs'
      sortDir = 1
    } else {
      sortCol = 'passPct'
      sortDir = -1
    }
  })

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

  const filteredAndSortedVariants = $derived.by(() => {
    const src = variants ?? []
    const q = query.trim().toLowerCase()
    const effSafe = strictSafe || localSafeOnly
    let list = src.filter(r => {
      if (effSafe && r.safe === false) return false
      if (!showAllVariants && !r.isBestForLang) return false
      if (q && !r.langLabel.toLowerCase().includes(q) && !r.variant.toLowerCase().includes(q)) return false
      return true
    })

    // When `Best per language` is active and safe-filtering dropped a language's fastest entry, fall back to its fastest remaining row.
    if (!showAllVariants && effSafe) {
      const seen = new Set(list.map(r => r.langId))
      for (const r of src) {
        if (r.safe === false || seen.has(r.langId)) continue
        if (q && !r.langLabel.toLowerCase().includes(q) && !r.variant.toLowerCase().includes(q)) continue
        list.push(r)
        seen.add(r.langId)
      }
    }

    const numVal = (r: BenchmarkVariantRow, col: SortCol): number | null => {
      switch (col) {
        case 'elapsedSec': return r.elapsedSec ?? null
        case 'timeMs': return r.timeMs ?? null
        case 'speedRatio': return r.speedRatio ?? null
        case 'memMb': return r.memMb ?? null
        case 'gzBytes': return r.gzBytes ?? null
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

  function evidenceHref(ref: EvidenceRef): string {
    return ref.kind === 'external' ? ref.url : numbersCellHref(base, ref.cellId)
  }

  function fmtSec(s: number): string {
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
</script>

<div class="sec-block explorer-block">
  {#if !activeBenchmark}
    <!-- ══ OVERVIEW: ALL BENCHMARKS & CATEGORY WINNERS UP FRONT ══ -->
    <div class="sec-head">
      <div class="head-left">
        <span class="bold" style="color:var(--fg)">BENCHMARKS &amp; CATEGORY WINNERS</span>
        <span class="muted">Click any benchmark to update the graph, inspect every variant, and sort by speed / memory / size</span>
      </div>
      <div class="suite-tabs mono" role="tablist" aria-label="Filter benchmarks by suite">
        <button type="button" class="mini-btn" class:active={suiteFilter === 'all'} onclick={() => (suiteFilter = 'all')}>
          All ({suiteCounts.all ?? 0})
        </button>
        {#each (['d1', 'd2', 'd3', 'd4', 'd5'] as DomainId[]) as did}
          <button type="button" class="mini-btn" class:active={suiteFilter === did} onclick={() => (suiteFilter = did)}>
            {domainById.get(did)?.short ?? did} ({suiteCounts[did] ?? 0})
          </button>
        {/each}
      </div>
    </div>

    <div class="tbl-wrap">
      <table class="data-tbl bm-overview-tbl">
        <thead>
          <tr>
            <th>Benchmark</th>
            <th>Category Winners</th>
            <th class="r">Disp (today)</th>
            <th class="r">Variants</th>
          </tr>
        </thead>
        <tbody>
          {#each filteredBenchmarks as bm (bm.id)}
            {@const dispEntry = dispTodayRow?.tasks[bm.id] ?? null}
            <tr
              class="bm-click-row"
              role="button"
              tabindex="0"
              onclick={() => onSelectBenchmark(bm.id)}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); onSelectBenchmark(bm.id) } }}
            >
              <td class="bm-name-cell">
                <div class="bm-name-line">
                  <span class="mono bold bm-link-title">{bm.name}</span>
                  <span class="suite-tag mono muted">{domainById.get(bm.domain)?.short ?? bm.domain}</span>
                </div>
                <div class="bm-sub muted">{bm.measuredDims.join(' · ')}</div>
              </td>
              <td class="winners-cell">
                <div class="winner-chips">
                  {#each (bm.winners ?? []) as w (w.category)}
                    <span class="win-chip" title={`${w.category}: ${w.langLabel} (${w.variant ?? ''}) — ${w.valueDisplay}`}>
                      <span class="win-cat">{w.category}</span>
                      <LangLogo id={w.langId} size={15} />
                      <span class="win-lang">{shortLangName(w.langLabel)}</span>
                      <span class="win-val mono">{w.valueDisplay}</span>
                    </span>
                  {/each}
                </div>
              </td>
              <td class="r mono disp-col">
                {#if dispEntry}
                  <span class="disp-pill">
                    <LangLogo id="disp-today" size={14} />
                    <span class="ok">{dispEntry.primaryDisplay}</span>
                    {#if dispEntry.gzBytes}
                      <span class="muted">· {dispEntry.gzBytes} B</span>
                    {/if}
                  </span>
                {:else}
                  <span class="muted">—</span>
                {/if}
              </td>
              <td class="r mono muted var-cta">
                <span>{bm.variantCount ?? 0}</span>
                <span class="arrow">→</span>
              </td>
            </tr>
          {/each}
        </tbody>
      </table>
    </div>
  {:else}
    <!-- ══ DRILL-DOWN: FULL SORTABLE RANKING + ALL VARIANTS FOR SELECTED BENCHMARK ══ -->
    <div class="drill-head">
      <div class="drill-top">
        <div class="drill-title-row">
          <button type="button" class="back-btn mono" onclick={onClearBenchmark}>← All benchmarks</button>
          <span class="mono bold drill-title">{activeBenchmark.name}</span>
          <span class="suite-tag mono muted">{domainById.get(activeBenchmark.domain)?.label ?? activeBenchmark.domain}</span>
          <a class="ext-link mono" href={activeBenchmark.externalUrl} target="_blank" rel="noreferrer">Official source</a>
        </div>
        <p class="drill-summary muted">{activeBenchmark.summary}</p>
      </div>

      {#if (activeBenchmark.winners ?? []).length > 0}
        <div class="drill-winners">
          {#each (activeBenchmark.winners ?? []) as w (w.category)}
            <div class="win-card">
              <span class="kicker">{w.category}</span>
              <div class="win-card-body">
                <LangLogo id={w.langId} size={18} />
                <strong class="mono">{shortLangName(w.langLabel)}</strong>
                <span class="mono ok win-card-val">{w.valueDisplay}</span>
              </div>
              {#if w.variant}
                <span class="mono muted win-card-sub">{w.variant}</span>
              {/if}
            </div>
          {/each}
        </div>
      {/if}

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
          >All variants ({variants?.length ?? activeBenchmark.variantCount ?? 0})</button>
        </div>

        <input
          type="search"
          class="filter-input mono"
          placeholder="Filter language or variant…"
          bind:value={query}
        />

        {#if hasUnsafeVariants}
          <label class="safe-chk mono">
            <input type="checkbox" bind:checked={localSafeOnly} disabled={strictSafe} />
            Safe only (exclude unsafe/FFI)
          </label>
        {/if}

        <span class="mono muted count-note">
          Showing {filteredAndSortedVariants.length} · click any column header to sort
        </span>
      </div>
    </div>

    {#if variantsLoading && !variants}
      <div class="loading-box mono muted">Loading all variants for {activeBenchmark.name}…</div>
    {:else}
      <div class="tbl-wrap drill-tbl-wrap">
        <table class="data-tbl">
          <thead>
            <tr>
              <th class="r">#</th>
              <th class="sortable" onclick={() => setSort('lang', 1)}>Language{sortArrow('lang')}</th>
              <th class="sortable" onclick={() => setSort('variant', 1)}>Variant{sortArrow('variant')}</th>

              {#if activeBenchmark.domain === 'd1'}
                <th class="r sortable" onclick={() => setSort('elapsedSec', 1)}>Time{sortArrow('elapsedSec')}</th>
                <th class="r sortable" onclick={() => setSort('speedRatio', 1)}>Slowdown{sortArrow('speedRatio')}</th>
                <th class="r sortable" onclick={() => setSort('memMb', 1)}>Memory{sortArrow('memMb')}</th>
                <th class="r sortable" onclick={() => setSort('gzBytes', 1)}>Code Size{sortArrow('gzBytes')}</th>
              {:else if activeBenchmark.domain === 'd2'}
                <th class="r sortable" onclick={() => setSort('rps', -1)}>Throughput{sortArrow('rps')}</th>
                <th class="r sortable" onclick={() => setSort('latAvgMs', 1)}>Avg Lat{sortArrow('latAvgMs')}</th>
                <th class="r sortable" onclick={() => setSort('latMaxMs', 1)}>Max Tail{sortArrow('latMaxMs')}</th>
              {:else if activeBenchmark.domain === 'd3' || activeBenchmark.domain === 'd4'}
                <th class="r sortable" onclick={() => setSort('timeMs', 1)}>Time{sortArrow('timeMs')}</th>
                <th class="r sortable" onclick={() => setSort('speedRatio', 1)}>Slowdown{sortArrow('speedRatio')}</th>
                <th class="r sortable" onclick={() => setSort('memMb', 1)}>Memory{sortArrow('memMb')}</th>
              {:else}
                <th class="r sortable" onclick={() => setSort('passPct', -1)}>Pass Rate{sortArrow('passPct')}</th>
                <th class="r sortable" onclick={() => setSort('tcbLoc', 1)}>Kernel LOC{sortArrow('tcbLoc')}</th>
              {/if}

              <th class="r sortable" onclick={() => setSort('hv', -1)}>
                Balance{sortArrow('hv')}
                <InfoTip align="right" title="Per-Variant Balance Score" text="0–100 single-point hypervolume across all dimensions measured by this benchmark (higher = closer to ideal on every axis)." />
              </th>
              <th class="r">Implementation Code</th>
            </tr>
          </thead>
          <tbody>
            {#each filteredAndSortedVariants as r, idx (r.id)}
              {@const codeHref = r.codeUrl ?? (r.provenance.kind === 'external' ? r.provenance.url : null)}
              {@const colSpan = activeBenchmark.domain === 'd1' ? 9 : activeBenchmark.domain === 'd5' ? 7 : 8}
              <tr
                class:disp-row={r.isDisp}
                onmouseenter={() => onHoverLang(r.langId)}
                onclick={() => onPinLang(r.langId)}
              >
                <td class="r mono muted">{idx + 1}</td>
                <td>
                  <span class="lang-cell">
                    <LangLogo id={r.langId} size={16} />
                    <span class="mono" class:disp-bold={r.isDisp}>{r.langLabel}</span>
                    <span class="tmark" class:t4={r.tier === 4}>T{r.tier}</span>
                  </span>
                </td>
                <td class="mono muted var-name">
                  {r.variant}
                  {#if r.calibrated}
                    <span class="tag cal" title="Calibrated from standalone zero-libc ELF64 via matched-algorithm / matched-thread gcc -O3 -fopenmp C ratio">cal</span>
                  {/if}
                  {#if r.safe === false}
                    <span class="tag unsafe" title="Uses unsafe code or C FFI">unsafe/FFI</span>
                  {/if}
                </td>

                {#if activeBenchmark.domain === 'd1'}
                  <td class="r mono bold">{r.elapsedSec != null ? fmtSec(r.elapsedSec) : '—'}</td>
                  <td class="r mono muted">{r.speedRatio != null ? `${r.speedRatio < 10 ? r.speedRatio.toFixed(2) : r.speedRatio.toFixed(1)}×` : '—'}</td>
                  <td class="r mono">{r.memMb != null ? fmtMb(r.memMb) : '—'}</td>
                  <td class="r mono">{r.gzBytes != null ? `${r.gzBytes.toLocaleString()} B` : '—'}</td>
                {:else if activeBenchmark.domain === 'd2'}
                  <td class="r mono bold">{r.rps != null ? fmtRps(r.rps) : '—'}</td>
                  <td class="r mono">{r.latAvgMs != null ? `${r.latAvgMs.toFixed(2)} ms` : '—'}</td>
                  <td class="r mono">{r.latMaxMs != null ? `${r.latMaxMs.toFixed(1)} ms` : '—'}</td>
                {:else if activeBenchmark.domain === 'd3' || activeBenchmark.domain === 'd4'}
                  <td class="r mono bold">{r.timeMs != null ? fmtMs(r.timeMs) : '—'}</td>
                  <td class="r mono muted">{r.speedRatio != null ? `${r.speedRatio < 10 ? r.speedRatio.toFixed(2) : r.speedRatio.toFixed(1)}×` : '—'}</td>
                  <td class="r mono">{r.memMb != null ? fmtMb(r.memMb) : '—'}</td>
                {:else}
                  <td class="r mono bold">{r.passPct != null ? `${r.passPct.toFixed(1)}%` : '12/12 pilot'}</td>
                  <td class="r mono">{r.tcbLoc != null ? `${fmtLoc(r.tcbLoc)} LOC` : '—'}</td>
                {/if}

                <td class="r mono" data-heat={heatLevel(r.hv)}>{r.hv != null ? r.hv.toFixed(1) : '—'}</td>
                <td class="r mono code-col">
                  {#if r.sourceFile}
                    <button
                      type="button"
                      class="code-btn inline-code-btn"
                      class:open={expandedCodeId === r.id}
                      onclick={ev => { ev.stopPropagation(); void toggleInlineCode(r.id) }}
                    >
                      {expandedCodeId === r.id ? 'Hide .disp ▴' : 'View .disp ▾'}
                    </button>
                    {#if codeHref}
                      <a
                        class="code-btn"
                        href={codeHref}
                        target="_blank"
                        rel="noreferrer"
                        onclick={ev => ev.stopPropagation()}
                      >GitHub</a>
                    {/if}
                    <a
                      class="ev-link local num-link"
                      href={evidenceHref(r.provenance)}
                      title="Inspect raw measurement on /status/numbers"
                      onclick={ev => ev.stopPropagation()}
                    >⊞</a>
                  {:else if codeHref}
                    <a
                      class="code-btn"
                      href={codeHref}
                      target="_blank"
                      rel="noreferrer"
                      title={`Open ${r.langLabel} (${r.variant}) source code`}
                      onclick={ev => ev.stopPropagation()}
                    >
                      View code
                    </a>
                  {:else}
                    <a
                      class="ev-link"
                      class:local={r.provenance.kind === 'local'}
                      href={evidenceHref(r.provenance)}
                      target={r.provenance.kind === 'external' ? '_blank' : undefined}
                      rel={r.provenance.kind === 'external' ? 'noreferrer' : undefined}
                      onclick={ev => ev.stopPropagation()}
                    >
                      {r.provenance.label}{r.provenance.kind === 'local' ? ' ⊞' : ''}
                    </a>
                  {/if}
                </td>
              </tr>
              {#if r.sourceFile && expandedCodeId === r.id}
                <tr class="code-expand-row">
                  <td colspan={colSpan}>
                    <div class="code-box">
                      <div class="code-box-head mono">
                        <span>{r.sourceFile}</span>
                        {#if codeHref}
                          <a href={codeHref} target="_blank" rel="noreferrer">Open on GitHub</a>
                        {/if}
                      </div>
                      {#if dispSourcesLoading && !dispSources}
                        <div class="code-loading mono muted">Loading source…</div>
                      {:else}
                        <pre class="code-pre"><code>{dispSources?.[r.sourceFile] ?? '// Source unavailable'}</code></pre>
                      {/if}
                    </div>
                  </td>
                </tr>
              {/if}
            {/each}
          </tbody>
        </table>
      </div>
    {/if}
  {/if}
</div>

<style>
  .explorer-block {
    margin-bottom: 1.15rem;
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

  .tbl-wrap {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    overflow-x: auto;
  }
  .drill-tbl-wrap {
    max-height: 480px;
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
    cursor: pointer;
    user-select: none;
  }
  table.data-tbl th.sortable:hover {
    color: var(--fg);
  }
  table.data-tbl td {
    padding: 0.42rem 0.55rem;
    border-bottom: 1px solid var(--border);
    vertical-align: middle;
  }
  table.data-tbl tbody tr:last-child td {
    border-bottom: none;
  }
  table.data-tbl tbody tr:hover {
    background: var(--bg-soft, rgba(128, 128, 128, 0.05));
  }
  table.data-tbl tr.disp-row {
    background: rgba(16, 185, 129, 0.06);
  }

  /* Benchmark overview rows */
  .bm-click-row {
    cursor: pointer;
  }
  .bm-click-row:hover .bm-link-title {
    color: var(--accent);
  }
  .bm-click-row:hover .arrow {
    color: var(--accent);
    transform: translateX(2px);
  }
  .bm-name-cell {
    min-width: 170px;
  }
  .bm-name-line {
    display: flex;
    align-items: center;
    gap: 0.4rem;
  }
  .bm-sub {
    font-size: 0.68rem;
    margin-top: 0.1rem;
  }
  .suite-tag {
    font-size: 0.64rem;
    padding: 0.05rem 0.35rem;
    border: 1px solid var(--border);
    background: var(--bg);
  }

  .winner-chips {
    display: flex;
    flex-wrap: wrap;
    gap: 0.35rem;
  }
  .win-chip {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    padding: 0.16rem 0.45rem;
    border: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.72rem;
    white-space: nowrap;
  }
  .win-cat {
    font-family: var(--font-mono);
    font-size: 0.63rem;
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
    font-size: 0.71rem;
  }

  .disp-pill {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    white-space: nowrap;
  }
  .var-cta {
    white-space: nowrap;
  }
  .var-cta .arrow {
    display: inline-block;
    margin-left: 0.2rem;
    transition: transform 0.12s, color 0.12s;
  }

  /* Drill-down header */
  .drill-head {
    border: 1px solid var(--border);
    border-bottom: none;
    background: var(--bg-elev);
    padding: 0.75rem 0.85rem;
  }
  .drill-title-row {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.5rem;
  }
  .back-btn {
    border: 1px solid var(--accent);
    background: transparent;
    color: var(--accent);
    padding: 0.2rem 0.55rem;
    font-size: 0.72rem;
    font-weight: 600;
    cursor: pointer;
  }
  .back-btn:hover {
    background: rgba(16, 185, 129, 0.1);
  }
  .drill-title {
    font-size: 0.95rem;
    color: var(--fg);
  }
  .drill-summary {
    margin: 0.35rem 0 0;
    font-size: 0.78rem;
  }

  .drill-winners {
    display: grid;
    grid-template-columns: repeat(auto-fit, minmax(175px, 1fr));
    gap: 0.5rem;
    margin-top: 0.65rem;
  }
  .win-card {
    border: 1px solid var(--border);
    background: var(--bg);
    padding: 0.45rem 0.6rem;
    display: flex;
    flex-direction: column;
    gap: 0.18rem;
  }
  .win-card-body {
    display: flex;
    align-items: center;
    gap: 0.4rem;
    font-size: 0.82rem;
  }
  .win-card-val {
    margin-left: auto;
    font-weight: 700;
  }
  .win-card-sub {
    font-size: 0.68rem;
  }

  .drill-controls {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.5rem 0.75rem;
    margin-top: 0.65rem;
    padding-top: 0.6rem;
    border-top: 1px solid var(--border);
  }
  .filter-input {
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg);
    padding: 0.22rem 0.5rem;
    font-size: 0.72rem;
    min-width: 225px;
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
    padding: 1.2rem;
    text-align: center;
    font-size: 0.78rem;
  }

  .lang-cell {
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
    white-space: nowrap;
  }
  .var-name {
    max-width: 240px;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .tag {
    display: inline-block;
    font-size: 0.62rem;
    padding: 0.02rem 0.28rem;
    margin-left: 0.25rem;
    border: 1px solid var(--border);
    vertical-align: middle;
  }
  .tag.cal {
    border-color: var(--ok);
    color: var(--ok);
  }
  .tag.unsafe {
    border-color: #d97706;
    color: #d97706;
  }

  .tmark {
    display: inline-block;
    font-family: var(--font-mono);
    font-size: 0.62rem;
    padding: 0.02rem 0.26rem;
    border: 1px solid var(--border);
    color: var(--fg-muted);
  }
  .tmark.t4 {
    border-color: var(--ok);
    color: var(--ok);
    font-weight: 600;
  }
  .ev-link {
    color: var(--fg-muted);
    text-decoration: none;
    white-space: nowrap;
    font-size: 0.72rem;
  }
  .ev-link:hover {
    color: var(--accent);
    text-decoration: underline;
  }
  .ev-link.local {
    color: var(--ok);
  }
  .code-col {
    white-space: nowrap;
  }
  .code-btn {
    display: inline-block;
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg);
    padding: 0.12rem 0.42rem;
    font-family: var(--font-mono);
    font-size: 0.68rem;
    text-decoration: none;
    cursor: pointer;
    margin-left: 0.25rem;
  }
  .code-btn:hover {
    border-color: var(--accent);
    color: var(--accent);
  }
  .inline-code-btn.open {
    border-color: var(--ok);
    color: var(--ok);
    background: rgba(16, 185, 129, 0.08);
  }
  .num-link {
    margin-left: 0.3rem;
  }
  .code-expand-row td {
    padding: 0 !important;
    background: var(--bg);
  }
  .code-box {
    border-top: 1px dashed var(--border);
    padding: 0.55rem 0.75rem;
  }
  .code-box-head {
    display: flex;
    justify-content: space-between;
    align-items: center;
    font-size: 0.7rem;
    color: var(--fg-muted);
    margin-bottom: 0.4rem;
  }
  .code-box-head a {
    color: var(--accent);
    text-decoration: none;
  }
  .code-pre {
    margin: 0;
    padding: 0.55rem 0.7rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    font-family: var(--font-mono);
    font-size: 0.71rem;
    line-height: 1.45;
    max-height: 300px;
    overflow: auto;
    white-space: pre;
  }
  .code-loading {
    font-size: 0.72rem;
    padding: 0.5rem 0;
  }
  .ext-link {
    font-size: 0.71rem;
    color: var(--accent);
    text-decoration: none;
  }
  .ext-link:hover {
    text-decoration: underline;
  }

  .kicker {
    font-family: var(--font-mono);
    font-size: 0.62rem;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
    text-transform: uppercase;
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
