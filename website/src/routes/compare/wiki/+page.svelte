<script lang="ts">
  import WheelPicker from '$lib/components/WheelPicker.svelte'
  import { base } from '$app/paths'
  import AxisIcon from '$lib/langs/AxisIcon.svelte'
  import ClauseDots from '$lib/langs/ClauseDots.svelte'
  import { AXIS_IDS, type AxisId } from '$lib/langs/types'
  import type { PageData } from './$types'

  let { data }: { data: PageData } = $props()

  type FilterKey = 'all' | 'frontier' | AxisId | 'meta'
  type SortKey = 'average' | 'name' | 'refs' | AxisId

  let query = $state('')
  let filter = $state<FilterKey>('all')
  let sortBy = $state<SortKey>('average')

  const filtered = $derived.by(() => {
    const q = query.trim().toLowerCase()
    let list = data.entries.filter((e) => !q || e.searchText.includes(q))
    if (filter === 'frontier') list = list.filter((e) => e.frontier)
    else if (filter === 'meta') list = list.filter((e) => e.kind !== 'lang')
    else if (AXIS_IDS.includes(filter as AxisId)) {
      const ax = filter as AxisId
      list = list.filter((e) => (e.scores?.[ax]?.pct ?? 0) >= 80)
    }

    return [...list].sort((a, b) => {
      // Keep rubric pinned first only when showing all with no search
      if (!q && filter === 'all' && sortBy === 'average') {
        if (a.kind === 'rubric') return -1
        if (b.kind === 'rubric') return 1
      }
      if (sortBy === 'name') return a.name.localeCompare(b.name)
      if (sortBy === 'refs') return b.refCount - a.refCount || (b.average ?? -1) - (a.average ?? -1)
      if (AXIS_IDS.includes(sortBy as AxisId)) {
        const ax = sortBy as AxisId
        return (b.scores?.[ax]?.pct ?? -1) - (a.scores?.[ax]?.pct ?? -1) || (b.average ?? -1) - (a.average ?? -1)
      }
      return (b.average ?? -1) - (a.average ?? -1) || a.name.localeCompare(b.name)
    })
  })

  const totalRefs = $derived(data.entries.reduce((s, e) => s + e.refCount, 0))
</script>

<svelte:head>
  <title>Compare Wiki · disp</title>
  <meta
    name="description"
    content="Wikipedia-style reference index of every language and system surveyed against disp's G1–G5 goals, with primary-source citations."
  />
</svelte:head>

<div class="container wiki-idx">
  <nav class="crumbs-row" aria-label="Breadcrumb">
    <a href="{base}/compare/">← Back to Compare matrix</a>
    <a href="{base}/compare/rubric/">Grading rubric (G1–G5)</a>
  </nav>

  <header class="idx-head">
    <h1>Language <span class="grad-text">Wiki</span></h1>
    <p class="lede">
      Full primary-source write-ups for all <strong>{data.entries.length}</strong> entries in the disp survey
      (as of {data.surveyed}; {totalRefs} cited references{#if data.checkedAt}, drift checked {data.checkedAt}{/if}).
      Every scorecard claim links directly to its source code, paper, or documentation.
    </p>
  </header>

  <div class="controls">
    <input
      type="search"
      placeholder="Search across all articles, mechanisms, verdicts…"
      aria-label="Search compare wiki"
      bind:value={query}
    />
    <div class="chips" role="group" aria-label="Filter articles">
      <button class:on={filter === 'all'} onclick={() => (filter = 'all')}>All ({data.entries.length})</button>
      <button class:on={filter === 'frontier'} onclick={() => (filter = 'frontier')}>Pareto frontier</button>
      {#each data.axes as ax (ax.id)}
        <button class:on={filter === ax.id} onclick={() => (filter = ax.id)}>
          <AxisIcon id={ax.id} size={11} /> {ax.id} ≥80%
        </button>
      {/each}
      <button class:on={filter === 'meta'} onclick={() => (filter = 'meta')}>Rubric &amp; Graveyard</button>
    </div>
    <label class="sort-lbl">
      Sort
      <WheelPicker ariaLabel="Sort" value={sortBy}
        items={[
          { id: 'average', label: 'Overall avg' },
          { id: 'name', label: 'Name (A–Z)' },
          { id: 'refs', label: 'Most cited' },
          ...data.axes.map(ax => ({ id: ax.id, label: `${ax.id} ${ax.short}` })),
        ] as const}
        onSelect={id => sortBy = id} />
    </label>
  </div>

  <p class="count-line">Showing {filtered.length} of {data.entries.length} articles</p>

  <div class="grid">
    {#each filtered as item (item.slug)}
      <a class="wcard" class:special={item.kind !== 'lang'} href="{base}/compare/{item.slug}/">
        <div class="wcard-top">
          <div>
            <h2>{item.name}</h2>
            {#if item.author}<div class="wcard-auth">{item.author}</div>{/if}
          </div>
          <div class="wcard-badges">
            {#if item.frontier}<span class="fr">frontier</span>{/if}
            {#if item.average != null}
              <span class="avg">{item.average}%</span>
            {:else}
              <span class="kind">{item.kind}</span>
            {/if}
          </div>
        </div>

        {#if item.scores}
          <div class="wcard-axes">
            {#each data.axes as ax (ax.id)}
              {@const s = item.scores[ax.id]}
              <span class="wax" title="{ax.id} {ax.short}: {s.pct ?? 0}%">
                <AxisIcon id={ax.id} size={10} />
                {#if s.clauses}<ClauseDots clauses={s.clauses} size={7} titles={false} />{/if}
              </span>
            {/each}
          </div>
        {/if}

        <p class="wcard-snip">{item.snippet}</p>

        {#if item.verifiedDate || item.refCount > 0 || (item.driftCommits && item.driftCommits >= 50)}
          <div class="wcard-foot">
            {#if item.verifiedDate}<span>verified {item.verifiedDate}</span>{/if}
            {#if item.refCount > 0}<span>{item.refCount} refs</span>{/if}
            {#if item.driftCommits && item.driftCommits >= 50}
              <span class="drift-pill" title="Upstream commits since survey date">+{item.driftCommits.toLocaleString()} commits</span>
            {/if}
          </div>
        {/if}
      </a>
    {/each}
    {#if !filtered.length}
      <p class="empty">No wiki articles match "{query}".</p>
    {/if}
  </div>
</div>

<style>
  .wiki-idx {
    --ax-g4: #c86d44;
    padding-block: 1.4rem 3.5rem;
  }
  :global(:root[data-theme='dark']) .wiki-idx {
    --ax-g4: #e38c64;
  }
  .crumbs-row {
    display: flex;
    justify-content: space-between;
    align-items: center;
    gap: 1rem;
    font-size: 0.82rem;
    margin-bottom: 0.8rem;
  }
  .crumbs-row a {
    color: var(--fg-muted);
    text-decoration: none;
  }
  .crumbs-row a:hover {
    color: var(--accent);
  }
  .idx-head h1 {
    margin: 0 0 0.4rem;
    font-size: clamp(1.9rem, 4vw, 2.55rem);
  }
  .lede {
    margin: 0 0 1.2rem;
    max-width: 60rem;
    font-size: 0.92rem;
    line-height: 1.5;
    color: var(--fg-muted);
  }
  .lede strong {
    color: var(--fg);
  }

  .controls {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.55rem 0.8rem;
    margin-bottom: 0.65rem;
  }
  .controls input[type='search'] {
    flex: 1 1 16rem;
    font: inherit;
    font-size: 0.84rem;
    padding: 0.38rem 0.72rem;
    border: 1px solid var(--border-strong);
    border-radius: 9px;
    background: var(--bg-elev);
    color: var(--fg);
  }
  .chips {
    display: flex;
    flex-wrap: wrap;
    gap: 0.35rem;
  }
  .chips button {
    display: inline-flex;
    align-items: center;
    gap: 0.28rem;
    font: inherit;
    font-size: 0.75rem;
    font-weight: 500;
    padding: 0.26rem 0.58rem;
    border: 1px solid var(--border-strong);
    border-radius: 999px;
    background: var(--bg-elev);
    color: var(--fg-muted);
    cursor: pointer;
  }
  .chips button:hover {
    color: var(--fg);
    border-color: var(--accent);
  }
  .chips button.on {
    background: var(--accent);
    border-color: var(--accent);
    color: var(--bg-elev);
    font-weight: 600;
  }
  .sort-lbl {
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
    font-size: 0.78rem;
    color: var(--fg-faint);
  }
  .count-line {
    margin: 0 0 0.75rem;
    font-size: 0.78rem;
    color: var(--fg-faint);
  }

  .grid {
    display: grid;
    grid-template-columns: repeat(auto-fill, minmax(min(100%, 19.5rem), 1fr));
    gap: 0.85rem;
  }
  .wcard {
    display: flex;
    flex-direction: column;
    gap: 0.5rem;
    padding: 0.9rem 1rem;
    background: var(--bg-elev);
    border: 1px solid var(--border);
    border-radius: var(--radius);
    text-decoration: none;
    color: inherit;
    transition: border-color 0.12s, transform 0.12s;
  }
  .wcard:hover {
    border-color: var(--accent);
    transform: translateY(-1px);
  }
  .wcard.special {
    background: color-mix(in oklab, var(--accent) 5%, var(--bg-elev));
    border-color: color-mix(in oklab, var(--accent) 30%, var(--border));
  }
  .wcard-top {
    display: flex;
    align-items: flex-start;
    justify-content: space-between;
    gap: 0.55rem;
  }
  .wcard h2 {
    margin: 0;
    font-size: 1.03rem;
    line-height: 1.22;
    color: var(--fg);
  }
  .wcard-auth {
    margin-top: 0.14rem;
    font-size: 0.74rem;
    color: var(--fg-faint);
  }
  .wcard-badges {
    display: flex;
    align-items: center;
    gap: 0.35rem;
    flex: none;
  }
  .fr {
    font-size: 0.65rem;
    font-weight: 600;
    color: var(--accent);
    border: 1px solid color-mix(in oklab, var(--accent) 45%, transparent);
    border-radius: 999px;
    padding: 0.04rem 0.42rem;
  }
  .avg {
    font-family: var(--font-mono);
    font-size: 0.78rem;
    font-weight: 700;
    color: var(--fg);
    background: var(--bg-panel);
    border-radius: 6px;
    padding: 0.08rem 0.4rem;
  }
  .kind {
    font-size: 0.68rem;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--accent);
    font-weight: 600;
  }

  .wcard-axes {
    display: flex;
    flex-wrap: wrap;
    gap: 0.32rem 0.55rem;
  }
  .wax {
    display: inline-flex;
    align-items: center;
    gap: 0.22rem;
  }

  .wcard-snip {
    margin: 0;
    font-size: 0.8rem;
    line-height: 1.48;
    color: var(--fg-muted);
  }
  .wcard-foot {
    margin-top: auto;
    padding-top: 0.35rem;
    border-top: 1px solid var(--border);
    display: flex;
    flex-wrap: wrap;
    gap: 0.35rem 0.7rem;
    font-family: var(--font-mono);
    font-size: 0.69rem;
    color: var(--fg-faint);
  }
  .drift-pill {
    margin-left: auto;
    color: var(--warn);
  }
  .empty {
    grid-column: 1 / -1;
    text-align: center;
    color: var(--fg-faint);
    padding: 2rem 0;
  }
</style>
