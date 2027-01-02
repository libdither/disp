<script lang="ts">
  import type { Component } from 'svelte'
  import { onMount } from 'svelte'
  import { afterNavigate, pushState } from '$app/navigation'
  import { afterViewTransition, isInViewTransition } from '$lib/afterTransition'
  import CapabilitiesView from '$lib/status/CapabilitiesView.svelte'
  import statusCounts from '$lib/status/status-counts.json'

  // ── Top-level view state ───────────────────────────────────────────────────
  let activeView = $state<'capabilities' | 'checkers' | 'codebase'>('capabilities')
  let viewUrlReady = $state(false)

  // Tabs 02 & 03 are code-split so initial /status load ships only CapabilitiesView
  let TrustViewComp = $state<Component | null>(null)
  let CodebaseViewComp = $state<Component | null>(null)

  async function ensureView(v: 'capabilities' | 'checkers' | 'codebase') {
    if (v === 'checkers' && !TrustViewComp) {
      TrustViewComp = (await import('$lib/status/TrustView.svelte')).default
    } else if (v === 'codebase' && !CodebaseViewComp) {
      CodebaseViewComp = (await import('$lib/status/CodebaseView.svelte')).default
    }
  }

  function readViewFromSearch(search: string): 'capabilities' | 'checkers' | 'codebase' {
    const v = new URLSearchParams(search).get('view')
    return v === 'checkers' || v === 'codebase' ? v : 'capabilities'
  }

  function pickView(v: 'capabilities' | 'checkers' | 'codebase') {
    activeView = v
    void ensureView(v)
    if (!viewUrlReady || typeof window === 'undefined') return
    const url = new URL(window.location.href)
    if (v === 'capabilities') url.searchParams.delete('view')
    else url.searchParams.set('view', v)
    const next = `${url.pathname}${url.search}${url.hash}`
    const cur = `${window.location.pathname}${window.location.search}${window.location.hash}`
    if (next !== cur) pushState(next, {})
  }

  // Kick off lazy tab chunk fetch immediately on client boot so ?view=checkers / ?view=codebase
  // download in parallel with initial hydration instead of waiting for CapabilitiesView to mount.
  if (typeof window !== 'undefined') {
    const initial = readViewFromSearch(window.location.search)
    if (initial !== 'capabilities') void ensureView(initial)
  }

  afterNavigate(({ to }) => {
    if (!to) return
    const next = readViewFromSearch(to.url.search)
    if (next !== activeView) {
      activeView = next
      void ensureView(next)
    }
  })

  // Defer below-the-fold matrix & breakdown during in-app View Transitions (SSR/direct loads render immediately).
  let belowFoldReady = $state(!isInViewTransition())
  onMount(() => {
    const initial = readViewFromSearch(window.location.search)
    activeView = initial
    void ensureView(initial)
    viewUrlReady = true
    const onPop = () => {
      const next = readViewFromSearch(window.location.search)
      activeView = next
      void ensureView(next)
    }
    window.addEventListener('popstate', onPop)
    const cancelVt = !belowFoldReady
      ? afterViewTransition(() => {
          belowFoldReady = true
        })
      : undefined
    return () => {
      window.removeEventListener('popstate', onPop)
      cancelVt?.()
    }
  })
</script>

<svelte:head>
  <title>Status &amp; Capabilities · disp</title>
  <meta
    name="description"
    content="Multi-Domain Fixed-Box Dominated Hypervolume (HV_d^(1/d)) scorecard and 2D/3D per-language Pareto frontiers across numeric, web, dynamic/parsing, startup, and formal verification domains."
  />
</svelte:head>

<div class="status-shell" class:wide={activeView === 'capabilities'}>
  <h1 class="sr-only">Disp Status &amp; Capabilities</h1>
  <!-- Quiet inline view switcher (no heavy header bar, strictly zero pills) -->
  <nav class="view-tabs" aria-label="Status sections">
    <button type="button" class="vtab" class:active={activeView === 'capabilities'} onclick={() => pickView('capabilities')}>
      <span class="vnum">01</span><span>Capabilities<span class="detail">&nbsp;&amp; Pareto</span></span>
    </button>
    <button
      type="button"
      class="vtab"
      class:active={activeView === 'checkers'}
      onpointerenter={() => void ensureView('checkers')}
      onclick={() => pickView('checkers')}
    >
      <span class="vnum">02</span><span>Trust<span class="detail">&nbsp;&amp; Horizon</span></span>
      <span class="vcnt">{statusCounts.checkerCount}</span>
    </button>
    <button
      type="button"
      class="vtab"
      class:active={activeView === 'codebase'}
      onpointerenter={() => void ensureView('codebase')}
      onclick={() => pickView('codebase')}
    >
      <span class="vnum">03</span><span><span class="detail">Category &amp;&nbsp;</span>Optimizations</span>
      <span class="vcnt">{statusCounts.categoryObjects}</span>
    </button>
  </nav>

  {#if activeView === 'capabilities'}
    <CapabilitiesView {belowFoldReady} />
  {:else if activeView === 'checkers'}
    {#if TrustViewComp}
      <TrustViewComp />
    {:else}
      <div class="tab-loading mono muted">Loading Trust &amp; Horizon…</div>
    {/if}
  {:else if CodebaseViewComp}
    <CodebaseViewComp />
  {:else}
    <div class="tab-loading mono muted">Loading Category &amp; Optimizations…</div>
  {/if}
</div>

<style>
  .status-shell {
    width: 100%;
    min-width: 0;
    max-width: 1180px;
    margin: 0 auto;
    padding: 1.1rem 1.25rem 3.5rem;
    font-size: 0.86rem;
    color: var(--fg);
  }
  .status-shell.wide {
    max-width: min(1720px, 100%);
    padding: 0.35rem clamp(12px, 2.2vw, 34px) 3rem;
  }
  .status-shell.wide .view-tabs {
    margin-bottom: 0.5rem;
  }
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .muted { color: var(--fg-muted); }

  button {
    font: inherit;
    color: inherit;
    background: none;
    border: none;
    padding: 0;
    cursor: pointer;
  }

  /* Quiet inline underline tabs — ZERO pills, no heavy top bar */
  .view-tabs {
    display: flex;
    flex-wrap: wrap;
    gap: 1.5rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 1rem;
  }
  .vtab {
    padding: 0.45rem 0 0.55rem;
    font-size: 0.88rem;
    font-weight: 500;
    color: var(--fg-muted);
    border-bottom: 2px solid transparent;
    margin-bottom: -1px;
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
    transition: color 0.12s, border-color 0.12s;
  }
  .vtab:hover { color: var(--fg); }
  .vtab.active {
    color: var(--fg);
    border-bottom-color: var(--accent);
    font-weight: 600;
  }
  .vnum { font-family: var(--font-mono); font-size: 0.72rem; color: var(--fg-faint); }
  .vcnt { font-family: var(--font-mono); font-size: 0.72rem; color: var(--fg-faint); }

  .tab-loading {
    padding: 2.5rem 1rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    font-size: 0.78rem;
    text-align: center;
  }

  @media (max-width: 760px) {
    .status-shell { padding: 0.3rem 0.75rem 2rem; }
    .view-tabs { justify-content: space-between; gap: 0; margin-bottom: 0.65rem; }
    .vtab { font-size: 0.82rem; min-height: 44px; }
    .vnum, .vcnt, .detail { display: none; }
  }
</style>
