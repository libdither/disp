<script lang="ts">
  import { mount, unmount } from 'svelte'
  import ReadOnlySyntaxPicker from '$lib/components/ReadOnlySyntaxPicker.svelte'
  import { goto } from '$app/navigation'
  import { base } from '$app/paths'
  import AxisIcon from '$lib/langs/AxisIcon.svelte'
  import ClauseDots from '$lib/langs/ClauseDots.svelte'
  import Radar, { type RadarSeries } from '$lib/langs/Radar.svelte'
  import { AXIS_IDS, type Score } from '$lib/langs/types'
  import type { PageData } from './$types'

  let { data }: { data: PageData } = $props()

  function enhanceDisp(node: HTMLElement) {
    const pickers = Array.from(node.querySelectorAll('code.lang-disp'), code => {
      const badge = code.closest('.code-wrap')?.querySelector('.code-lang')
      if (!badge) return
      const source = code.textContent ?? ''
      badge.textContent = ''
      return mount(ReadOnlySyntaxPicker, {
        target: badge,
        props: { source, onChange: (text: string | null) => code.textContent = text ?? source }
      })
    })
    return { destroy: () => pickers.forEach(picker => { if (picker) void unmount(picker) }) }
  }

  const article = $derived(data.article)
  const lang = $derived(article.lang)

  const val = (s: Score) => s.pct ?? (s.level == null ? null : s.level * 50)
  const pctText = (s: Score) => (s.pct == null ? s.raw : `${s.pct}%${s.provisional ? '?' : ''}`)
  const lv = (level: number | null) => (level == null ? 'lvn' : `lv${level}`)

  const radarSeries = $derived<RadarSeries[]>(
    lang && lang.scored
      ? [
          {
            key: 'disp',
            name: 'disp in theory',
            color: 'var(--cmp-0)',
            values: AXIS_IDS.map((id) => val(data.disp[id])),
            ahead: AXIS_IDS.map(() => false),
            dashed: true
          },
          {
            key: 'disp-today',
            name: 'disp today',
            color: 'var(--cmp-0)',
            values: AXIS_IDS.map((id) => val(data.dispToday[id])),
            ahead: AXIS_IDS.map(() => false)
          },
          {
            key: lang.slug,
            name: lang.name,
            color: 'var(--cmp-1)',
            values: AXIS_IDS.map((id) => val(lang.scores[id])),
            ahead: AXIS_IDS.map((id) => lang.scores[id].ahead)
          }
        ]
      : []
  )

  // Drift notice: flag if any tracked repo moved meaningfully since survey date
  const driftHighlights = $derived(
    (article.drift ?? []).filter((r) => (r.commitsSince ?? 0) >= 50 || (r.driftDays ?? 0) >= 60)
  )
  const maxDriftCommits = $derived(
    driftHighlights.reduce((m, r) => Math.max(m, r.commitsSince ?? 0), 0)
  )

  // Quick-jump filter
  let jumpQuery = $state('')
  let jumpOpen = $state(false)
  const jumpMatches = $derived.by(() => {
    const q = jumpQuery.trim().toLowerCase()
    if (!q) return data.jumpList.slice(0, 10)
    return data.jumpList.filter((e) => e.name.toLowerCase().includes(q) || e.slug.includes(q)).slice(0, 10)
  })
  function goSlug(slug: string): void {
    jumpQuery = ''
    jumpOpen = false
    goto(`${base}/compare/${slug}/`)
  }

  // Highlight active TOC heading as reader scrolls
  let activeTocId = $state('')
  $effect(() => {
    const items = article.toc
    if (!items.length || typeof IntersectionObserver === 'undefined') return
    const els = items.map((t) => document.getElementById(t.id)).filter(Boolean) as HTMLElement[]
    if (!els.length) return
    activeTocId = items[0].id
    const obs = new IntersectionObserver(
      (entries) => {
        for (const e of entries) {
          if (e.isIntersecting) activeTocId = e.target.id
        }
      },
      { rootMargin: '-80px 0px -70% 0px', threshold: 0 }
    )
    for (const el of els) obs.observe(el)
    return () => obs.disconnect()
  })

  const backLetter = (i: number) => (i < 26 ? String.fromCharCode(97 + i) : String(i + 1))
</script>

<svelte:head>
  <title>{article.title} · Compare Wiki · disp</title>
  <meta
    name="description"
    content="{article.title}{article.subtitle ? ` (${article.subtitle})` : ''} — primary-source comparison against disp's G1–G5 goals."
  />
</svelte:head>

<div class="container wiki-page">
  <nav class="topbar" aria-label="Wiki navigation">
    <ol class="crumbs">
      <li><a href="{base}/compare/">Compare</a></li>
      <li aria-hidden="true">/</li>
      <li><a href="{base}/compare/wiki/">Wiki</a></li>
      <li aria-hidden="true">/</li>
      <li aria-current="page">{article.title}</li>
    </ol>

    <div class="top-actions">
      <div class="jump-wrap">
        <input
          type="search"
          placeholder="Jump to article…"
          aria-label="Jump to another wiki article"
          bind:value={jumpQuery}
          onfocus={() => (jumpOpen = true)}
          onblur={() => setTimeout(() => (jumpOpen = false), 140)}
          onkeydown={(e) => {
            if (e.key === 'Enter' && jumpMatches[0]) {
              e.preventDefault()
              goSlug(jumpMatches[0].slug)
            }
          }}
        />
        {#if jumpOpen && jumpMatches.length}
          <ul class="jump-menu" role="listbox">
            {#each jumpMatches as item (item.slug)}
              <li>
                <button type="button" onmousedown={() => goSlug(item.slug)} class:current={item.slug === article.slug}>
                  {item.name}
                </button>
              </li>
            {/each}
          </ul>
        {/if}
      </div>
      {#if lang?.scored}
        <a class="act-btn primary" href="{base}/compare/?lang={lang.slug}">Compare on matrix</a>
      {/if}
      <a class="act-btn" href={article.sourceUrl} target="_blank" rel="noopener">Markdown source</a>
    </div>
  </nav>

  {#if driftHighlights.length}
    <aside class="drift-banner" role="note">
      <strong>Freshness notice:</strong>
      {#if lang?.verifiedDate}
        Surveyed {lang.verifiedDate}
      {:else}
        Upstream activity detected
      {/if}
      —
      {#if maxDriftCommits > 0}
        up to <b>{maxDriftCommits.toLocaleString()}</b> upstream commits since
      {:else}
        pushed upstream since verification
      {/if}
      ({#each driftHighlights.slice(0, 3) as r, i (r.repo)}{i ? ', ' : ''}<code>{r.repo}</code>{#if r.commitsSince} +{r.commitsSince.toLocaleString()}{/if}{#if r.latestRelease} · {r.latestRelease}{/if}{/each}{#if driftHighlights.length > 3} and {driftHighlights.length - 3} more{/if}{#if article.driftCheckedAt}; checked {article.driftCheckedAt}{/if}).
    </aside>
  {/if}

  <div class="wiki-layout" class:has-infobox={!!(lang && lang.scored)}>
    {#if article.toc.length > 1}
      <aside class="toc-col" aria-label="Table of contents">
        <div class="toc-sticky">
          <div class="toc-title">Contents</div>
          <ol class="toc-list">
            {#each article.toc as item (item.id)}
              <li class:sub={item.level === 3} class:active={activeTocId === item.id}>
                <a href="#{item.id}">{item.text}</a>
              </li>
            {/each}
          </ol>
        </div>
      </aside>
    {/if}

    <article class="wiki-main">
      <header class="art-head">
        <div class="art-kicker">
          {#if article.kind === 'rubric'}
            Methodology &amp; Rubric
          {:else if article.kind === 'graveyard'}
            Historical Case Studies
          {:else}
            Language Survey Article
          {/if}
          {#if article.frontierLayer === 0}
            <span class="badge-fr" title="On the 5-axis Pareto frontier">Pareto frontier</span>
          {/if}
        </div>
        <h1>{article.title}</h1>
        {#if article.subtitle}
          <p class="subtitle">{article.subtitle}</p>
        {/if}
      </header>

      {#if !lang?.scored && article.metaLines.length}
        <dl class="meta-strip">
          {#each article.metaLines as m (m.key)}
            <div><dt>{m.key}</dt><dd>{@html m.html}</dd></div>
          {/each}
        </dl>
      {/if}

      {#key article.leadHtml}
        <div class="prose" use:enhanceDisp>
          {@html article.leadHtml}
        </div>
      {/key}

      {#if article.scorecard && lang}
        <section class="sc-section" aria-labelledby="scorecard">
          <h2 id="scorecard">Scorecard<a class="h-anchor" href="#scorecard" aria-label="Link to Scorecard">#</a></h2>
          <div class="sc-grid">
            {#each data.axes as ax (ax.id)}
              {@const s = article.scorecard[ax.id]}
              <div class="sc-row {lv(s.level)}" class:ahead={s.ahead}>
                <div class="sc-left">
                  <div class="sc-ax">
                    <AxisIcon id={ax.id} size={13} />
                    <strong>{ax.id}</strong>
                    <span>{ax.short}</span>
                  </div>
                  <div class="sc-score">
                    {#if s.clauses}
                      <ClauseDots clauses={s.clauses} labels={ax.clauses} size={9} />
                    {/if}
                    <span class="sc-pct">{pctText(s)}</span>
                    {#if s.tag}<span class="sc-tag">{s.tag}</span>{/if}
                    {#if s.ahead}<span class="sc-ahead">ahead of disp today</span>{/if}
                  </div>
                </div>
                <div class="sc-right">
                  {#if s.noteHtml}
                    <p class="sc-note">{@html s.noteHtml}</p>
                  {/if}
                  {#if s.clauses}
                    <p class="sc-why"><code>{s.clauses}</code> {#if s.whyHtml}— {@html s.whyHtml}{/if}</p>
                  {/if}
                </div>
              </div>
            {/each}
          </div>
          <p class="sc-foot">
            Graded on the shared <a href="{base}/compare/rubric/">G1–G5 rubric</a>. Hover any dot for its grading clause.
          </p>
        </section>
      {/if}

      {#if article.afterHtml}
        {#key article.afterHtml}
          <div class="prose" use:enhanceDisp>
            {@html article.afterHtml}
          </div>
        {/key}
      {/if}

      {#if article.references.length}
        <section class="refs-section" aria-labelledby="references">
          <h2 id="references">
            References <span class="count-pill">{article.references.length}</span>
            <a class="h-anchor" href="#references" aria-label="Link to References">#</a>
          </h2>
          <ol class="refs-list">
            {#each article.references as ref (ref.num)}
              <li id="ref-{ref.num}">
                <span class="ref-backs">
                  {#if ref.backIds.length === 1}
                    <a href="#{ref.backIds[0]}" title="Jump back to text">↑</a>
                  {:else}
                    <span aria-hidden="true">↑</span>
                    {#each ref.backIds as bid, i (bid)}
                      <a href="#{bid}" title="Jump back to citation {backLetter(i)}">{backLetter(i)}</a>
                    {/each}
                  {/if}
                </span>
                <span class="ref-body">
                  <a href={ref.url} target="_blank" rel="noopener">{ref.label}</a>
                  <span class="ref-meta">
                    {#if ref.host}<span class="ref-host">{ref.host}</span>{/if}
                    {#if ref.commit}<code class="ref-sha">{ref.commit}</code>{/if}
                  </span>
                </span>
              </li>
            {/each}
          </ol>
        </section>
      {/if}

      {#if article.related.length}
        <section class="related-section" aria-labelledby="related">
          <h2 id="related">Related languages<a class="h-anchor" href="#related" aria-label="Link to Related languages">#</a></h2>
          <div class="related-grid">
            {#each article.related as peer (peer.slug)}
              <a class="peer-card" href="{base}/compare/{peer.slug}/">
                <div class="peer-top">
                  <strong>{peer.name}</strong>
                  <span class="peer-avg">{peer.average}%</span>
                </div>
                <div class="peer-sub">
                  <span>Closest on {peer.closestOn}</span>
                  {#if peer.frontier}<span class="peer-fr">frontier</span>{/if}
                </div>
              </a>
            {/each}
          </div>
        </section>
      {/if}

      <nav class="pager" aria-label="Adjacent wiki articles">
        {#if data.prev}
          <a class="pager-link" href="{base}/compare/{data.prev.slug}/">← {data.prev.name}</a>
        {:else}
          <span></span>
        {/if}
        <a class="pager-center" href="{base}/compare/wiki/">All articles</a>
        {#if data.next}
          <a class="pager-link right" href="{base}/compare/{data.next.slug}/">{data.next.name} →</a>
        {:else}
          <span></span>
        {/if}
      </nav>
    </article>

    {#if lang && lang.scored}
      <aside class="infobox-col" aria-label="Project summary infobox">
        <div class="infobox">
          <div class="ib-head">
            <div>
              <div class="ib-name">{lang.name}</div>
              {#if lang.author}<div class="ib-author">{lang.author}</div>{/if}
            </div>
            {#if article.average != null}
              <span class="ib-avg" title="Average across G1–G5">{article.average}%</span>
            {/if}
          </div>

          <div class="ib-radar">
            <Radar axes={data.axes} series={radarSeries} />
          </div>

          <ul class="ib-axes">
            {#each data.axes as ax (ax.id)}
              {@const s = lang.scores[ax.id]}
              <li>
                <span class="ib-ax-k"><AxisIcon id={ax.id} size={11} /> {ax.id} <small>{ax.short}</small></span>
                <span class="ib-ax-v">
                  {#if s.clauses}<ClauseDots clauses={s.clauses} labels={ax.clauses} size={8} />{/if}
                  <b class:ahead={s.ahead}>{pctText(s)}</b>
                </span>
              </li>
            {/each}
          </ul>

          <dl class="ib-meta">
            {#if lang.repoUrl}
              <div>
                <dt>Repo</dt>
                <dd><a href={lang.repoUrl} target="_blank" rel="noopener">{lang.repoUrl.replace(/^https?:\/\//, '')}</a></dd>
              </div>
            {/if}
            {#if lang.verifiedHtml}
              <div>
                <dt>Verified</dt>
                <dd>{@html lang.verifiedHtml}</dd>
              </div>
            {/if}
            <div>
              <dt>Citations</dt>
              <dd><a href="#references">{article.references.length} primary sources</a></dd>
            </div>
            {#if article.frontierLayer != null}
              <div>
                <dt>Pareto</dt>
                <dd>{article.frontierLayer === 0 ? 'Frontier (Layer 0)' : `Layer ${article.frontierLayer}`}</dd>
              </div>
            {/if}
            {#each article.metaLines.filter((m) => !/^Repos?$|^Verified$/i.test(m.key)).slice(0, 3) as m (m.key)}
              <div>
                <dt>{m.key.replace(/^Verified activity$/i, 'Activity')}</dt>
                <dd>{@html m.html}</dd>
              </div>
            {/each}
          </dl>

          <a class="ib-cta" href="{base}/compare/?lang={lang.slug}">Compare on matrix →</a>
        </div>
      </aside>
    {/if}
  </div>
</div>

<style>
  .wiki-page {
    --cmp-0: #2f9e6e;
    --cmp-1: #7c5cbf;
    --cmp-2: #c95f6d;
    --ax-g4: #c86d44;
    padding-block: 1.25rem 3.5rem;
  }
  :global(:root[data-theme='dark']) .wiki-page {
    --cmp-0: #3d9e70;
    --cmp-1: #9a80d8;
    --cmp-2: #d56f7c;
    --ax-g4: #e38c64;
  }

  /* ---- top breadcrumb & jump bar ---- */
  .topbar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.6rem 1rem;
    padding-bottom: 0.85rem;
    margin-bottom: 1.15rem;
    border-bottom: 1px solid var(--border);
  }
  .crumbs {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.4rem;
    list-style: none;
    margin: 0;
    padding: 0;
    font-size: 0.82rem;
    color: var(--fg-faint);
  }
  .crumbs a {
    color: var(--fg-muted);
    text-decoration: none;
  }
  .crumbs a:hover {
    color: var(--accent);
    text-decoration: underline;
  }
  .crumbs [aria-current='page'] {
    color: var(--fg);
    font-weight: 600;
  }
  .top-actions {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.5rem;
  }
  .jump-wrap {
    position: relative;
  }
  .jump-wrap input {
    font: inherit;
    font-size: 0.8rem;
    padding: 0.28rem 0.6rem;
    width: 11rem;
    border: 1px solid var(--border-strong);
    border-radius: 8px;
    background: var(--bg-elev);
    color: var(--fg);
  }
  .jump-menu {
    position: absolute;
    right: 0;
    top: calc(100% + 4px);
    z-index: 30;
    width: 15.5rem;
    max-height: 18rem;
    overflow: auto;
    list-style: none;
    margin: 0;
    padding: 0.25rem;
    background: var(--bg-elev);
    border: 1px solid var(--border-strong);
    border-radius: 9px;
    box-shadow: var(--shadow-lift);
  }
  .jump-menu button {
    display: block;
    width: 100%;
    text-align: left;
    background: none;
    border: 0;
    border-radius: 6px;
    padding: 0.34rem 0.55rem;
    font: inherit;
    font-size: 0.8rem;
    color: var(--fg);
    cursor: pointer;
  }
  .jump-menu button:hover,
  .jump-menu button.current {
    background: var(--bg-panel-hover);
    color: var(--accent);
  }
  .act-btn {
    font-size: 0.78rem;
    font-weight: 500;
    padding: 0.28rem 0.65rem;
    border: 1px solid var(--border-strong);
    border-radius: 8px;
    background: var(--bg-elev);
    color: var(--fg-muted);
    text-decoration: none;
    white-space: nowrap;
  }
  .act-btn:hover {
    color: var(--fg);
    border-color: var(--accent);
  }
  .act-btn.primary {
    background: color-mix(in oklab, var(--accent) 12%, var(--bg-elev));
    border-color: color-mix(in oklab, var(--accent) 45%, var(--border));
    color: var(--accent);
    font-weight: 600;
  }

  /* ---- Wikipedia-style freshness notice ---- */
  .drift-banner {
    margin-bottom: 1.15rem;
    padding: 0.6rem 0.85rem;
    border-radius: 9px;
    border: 1px solid color-mix(in oklab, var(--warn) 42%, var(--border));
    border-left: 3px solid var(--warn);
    background: color-mix(in oklab, var(--warn) 7%, var(--bg-elev));
    font-size: 0.81rem;
    line-height: 1.45;
    color: var(--fg-muted);
  }
  .drift-banner strong,
  .drift-banner b {
    color: var(--fg);
  }
  .drift-banner code {
    font-size: 0.86em;
  }

  /* ---- 3-column Wikipedia layout ---- */
  .wiki-layout {
    display: grid;
    grid-template-columns: 170px minmax(0, 1fr);
    gap: 1.8rem;
    align-items: start;
  }
  .wiki-layout.has-infobox {
    grid-template-columns: 162px minmax(0, 1fr) 292px;
    gap: 1.55rem;
  }

  /* ---- Left TOC ---- */
  .toc-sticky {
    position: sticky;
    top: calc(var(--nav-h) + 1.1rem);
  }
  .toc-title {
    font-size: 0.7rem;
    font-weight: 700;
    letter-spacing: 0.06em;
    text-transform: uppercase;
    color: var(--fg-faint);
    margin-bottom: 0.45rem;
  }
  .toc-list {
    list-style: none;
    margin: 0;
    padding: 0;
    border-left: 1px solid var(--border);
    display: grid;
    gap: 0.15rem;
  }
  .toc-list li a {
    display: block;
    padding: 0.2rem 0 0.2rem 0.65rem;
    margin-left: -1px;
    border-left: 2px solid transparent;
    font-size: 0.77rem;
    line-height: 1.3;
    color: var(--fg-muted);
    text-decoration: none;
  }
  .toc-list li.sub a {
    padding-left: 1.25rem;
    font-size: 0.73rem;
    color: var(--fg-faint);
  }
  .toc-list li a:hover {
    color: var(--fg);
  }
  .toc-list li.active a {
    color: var(--accent);
    border-left-color: var(--accent);
    font-weight: 600;
  }

  /* ---- Main prose ---- */
  .wiki-main {
    min-width: 0;
  }
  .art-head {
    margin-bottom: 1.1rem;
    padding-bottom: 0.75rem;
    border-bottom: 1px solid var(--border);
  }
  .art-kicker {
    display: flex;
    align-items: center;
    gap: 0.5rem;
    font-size: 0.72rem;
    font-weight: 600;
    letter-spacing: 0.04em;
    text-transform: uppercase;
    color: var(--fg-faint);
    margin-bottom: 0.25rem;
  }
  .badge-fr {
    text-transform: none;
    letter-spacing: 0;
    font-size: 0.69rem;
    color: var(--accent);
    border: 1px solid color-mix(in oklab, var(--accent) 45%, transparent);
    background: color-mix(in oklab, var(--accent) 10%, transparent);
    border-radius: 999px;
    padding: 0.04rem 0.5rem;
  }
  .art-head h1 {
    margin: 0;
    font-size: clamp(1.75rem, 3.2vw, 2.35rem);
    line-height: 1.14;
  }
  .subtitle {
    margin: 0.35rem 0 0;
    font-size: 0.94rem;
    color: var(--fg-muted);
  }

  .meta-strip {
    display: grid;
    gap: 0.3rem;
    margin: 0 0 1.2rem;
    padding: 0.75rem 0.95rem;
    background: var(--bg-elev);
    border: 1px solid var(--border);
    border-radius: 10px;
    font-size: 0.82rem;
  }
  .meta-strip div {
    display: grid;
    grid-template-columns: 7.5rem minmax(0, 1fr);
    gap: 0.6rem;
  }
  .meta-strip dt {
    font-weight: 600;
    color: var(--fg-faint);
  }
  .meta-strip dd {
    margin: 0;
    color: var(--fg-muted);
  }

  .prose {
    font-size: 0.93rem;
    line-height: 1.66;
    color: var(--fg-muted);
  }
  .prose :global(h2),
  .sc-section h2,
  .refs-section h2,
  .related-section h2 {
    margin: 1.85rem 0 0.65rem;
    padding-bottom: 0.3rem;
    border-bottom: 1px solid var(--border);
    font-size: 1.26rem;
    color: var(--fg);
    scroll-margin-top: calc(var(--nav-h) + 1rem);
  }
  .prose :global(h2:first-child) {
    margin-top: 0.2rem;
  }
  .prose :global(h3) {
    margin: 1.3rem 0 0.45rem;
    font-size: 1.03rem;
    color: var(--fg);
    scroll-margin-top: calc(var(--nav-h) + 1rem);
  }
  .prose :global(.h-anchor),
  .h-anchor {
    margin-left: 0.38rem;
    font-family: var(--font-mono);
    font-size: 0.8em;
    font-weight: 400;
    color: var(--fg-faint);
    opacity: 0;
    text-decoration: none;
  }
  .prose :global(h2:hover .h-anchor),
  .prose :global(h3:hover .h-anchor),
  h2:hover .h-anchor {
    opacity: 0.85;
  }
  .prose :global(p) {
    margin: 0 0 0.85rem;
  }
  .prose :global(ul),
  .prose :global(ol) {
    margin: 0 0 0.9rem;
    padding-left: 1.35em;
  }
  .prose :global(li) {
    margin-bottom: 0.32rem;
  }
  .prose :global(strong) {
    color: var(--fg);
  }
  .prose :global(blockquote) {
    margin: 0.85rem 0;
    padding: 0.5rem 0.95rem;
    border-left: 3px solid var(--accent);
    background: var(--bg-panel);
    border-radius: 0 8px 8px 0;
    color: var(--fg);
  }
  .prose :global(blockquote p:last-child) {
    margin-bottom: 0;
  }
  .prose :global(a) {
    text-decoration: underline;
    text-decoration-color: color-mix(in oklab, var(--accent) 45%, transparent);
    text-underline-offset: 2px;
  }
  .prose :global(a.wiki-link) {
    color: var(--accent);
    font-weight: 500;
  }
  .prose :global(table) {
    width: 100%;
    border-collapse: collapse;
    margin: 0.9rem 0 1.1rem;
    font-size: 0.83rem;
    display: block;
    overflow-x: auto;
  }
  .prose :global(th),
  .prose :global(td) {
    padding: 0.42rem 0.55rem;
    border: 1px solid var(--border);
    text-align: left;
    vertical-align: top;
  }
  .prose :global(th) {
    background: var(--bg-panel);
    color: var(--fg);
    font-weight: 600;
  }
  .prose :global(.code-wrap) {
    position: relative;
    margin: 0.85rem 0 1rem;
  }
  .prose :global(.code-lang) {
    position: absolute;
    right: 0.65rem;
    top: 0.45rem;
    font-family: var(--font-mono);
    font-size: 0.66rem;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
  }
  .prose :global(.code-wrap:has(.lang-disp) pre) { padding-top: 2.5rem; }
  .prose :global(pre) {
    margin: 0;
    padding: 0.85rem 1rem;
    background: var(--bg-code);
    border: 1px solid var(--border);
    border-radius: 9px;
    overflow-x: auto;
    font-size: 0.81rem;
    line-height: 1.5;
    color: var(--fg);
  }
  .prose :global(code) {
    font-size: 0.88em;
  }
  .prose :global(pre code) {
    background: none;
    padding: 0;
    font-size: inherit;
  }

  /* ---- Wikipedia superscript `[1]` citations ---- */
  :global(sup.cite) {
    font-family: var(--font-mono);
    font-size: 0.68em;
    line-height: 0;
    margin-left: 0.14em;
    scroll-margin-top: calc(var(--nav-h) + 2rem);
  }
  :global(sup.cite a) {
    color: var(--accent);
    text-decoration: none !important;
    font-weight: 600;
  }
  :global(sup.cite a:hover) {
    text-decoration: underline !important;
  }
  :global(sup.cite:target) {
    background: color-mix(in oklab, var(--warn) 35%, transparent);
    border-radius: 3px;
    padding: 0 2px;
  }

  /* ---- Interactive Scorecard section ---- */
  .sc-grid {
    display: grid;
    gap: 0.55rem;
  }
  .sc-row {
    display: grid;
    grid-template-columns: 11.5rem minmax(0, 1fr);
    gap: 0.75rem;
    padding: 0.68rem 0.85rem;
    background: var(--bg-elev);
    border: 1px solid var(--border);
    border-radius: 10px;
  }
  .sc-row.ahead {
    border-color: color-mix(in oklab, var(--accent) 55%, var(--border));
  }
  .sc-left {
    display: flex;
    flex-direction: column;
    gap: 0.28rem;
  }
  .sc-ax {
    display: inline-flex;
    align-items: center;
    gap: 0.32rem;
    font-size: 0.82rem;
    color: var(--fg);
  }
  .sc-ax span {
    color: var(--fg-muted);
    font-weight: 500;
  }
  .sc-score {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.32rem;
    font-family: var(--font-mono);
    font-size: 0.78rem;
  }
  .sc-pct {
    font-weight: 700;
    color: var(--fg);
  }
  .sc-tag {
    font-family: var(--font-body);
    font-size: 0.69rem;
    color: var(--fg-faint);
    background: var(--bg-panel);
    border-radius: 4px;
    padding: 0.04rem 0.35rem;
  }
  .sc-ahead {
    font-family: var(--font-body);
    font-size: 0.66rem;
    font-weight: 600;
    color: var(--accent);
    border: 1px solid var(--accent);
    border-radius: 999px;
    padding: 0 0.42rem;
  }
  .sc-note {
    margin: 0;
    font-size: 0.84rem;
    line-height: 1.5;
    color: var(--fg-muted);
  }
  .sc-why {
    margin: 0.32rem 0 0;
    font-size: 0.77rem;
    line-height: 1.45;
    color: var(--fg-faint);
  }
  .sc-why code {
    color: var(--fg-muted);
  }
  .sc-note :global(a),
  .sc-why :global(a) {
    text-decoration: underline;
    text-decoration-color: color-mix(in oklab, var(--accent) 45%, transparent);
    text-underline-offset: 2px;
  }
  .sc-foot {
    margin: 0.5rem 0 0;
    font-size: 0.77rem;
    color: var(--fg-faint);
  }

  /* ---- Numbered References section ---- */
  .count-pill {
    font-family: var(--font-mono);
    font-size: 0.72rem;
    font-weight: 600;
    color: var(--fg-muted);
    background: var(--bg-panel);
    border: 1px solid var(--border);
    border-radius: 999px;
    padding: 0.05rem 0.45rem;
    vertical-align: middle;
  }
  .refs-list {
    margin: 0.65rem 0 0;
    padding-left: 1.55rem;
    columns: 2 18rem;
    column-gap: 1.8rem;
    font-size: 0.79rem;
    line-height: 1.48;
    color: var(--fg-muted);
  }
  .refs-list li {
    break-inside: avoid;
    margin-bottom: 0.48rem;
    padding: 0.14rem 0.25rem;
    border-radius: 5px;
    scroll-margin-top: calc(var(--nav-h) + 3.5rem);
  }
  .refs-list li:target {
    background: color-mix(in oklab, var(--accent) 14%, transparent);
  }
  .ref-backs {
    display: inline-flex;
    gap: 0.22rem;
    margin-right: 0.32rem;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg-faint);
  }
  .ref-backs a {
    color: var(--accent);
    text-decoration: none;
    font-weight: 600;
  }
  .ref-backs a:hover {
    text-decoration: underline;
  }
  .ref-body a {
    color: var(--fg);
    text-decoration: underline;
    text-decoration-color: color-mix(in oklab, var(--accent) 45%, transparent);
    text-underline-offset: 2px;
    word-break: break-word;
  }
  .ref-meta {
    display: inline-flex;
    flex-wrap: wrap;
    gap: 0.3rem;
    margin-left: 0.35rem;
    vertical-align: baseline;
  }
  .ref-host {
    font-family: var(--font-mono);
    font-size: 0.7rem;
    color: var(--fg-faint);
  }
  .ref-sha {
    font-size: 0.68rem;
    padding: 0.02rem 0.3rem;
    border-radius: 4px;
    background: var(--bg-panel);
    color: var(--fg-muted);
  }

  /* ---- Related languages ---- */
  .related-grid {
    display: grid;
    grid-template-columns: repeat(auto-fit, minmax(12rem, 1fr));
    gap: 0.65rem;
  }
  .peer-card {
    display: block;
    padding: 0.68rem 0.82rem;
    background: var(--bg-elev);
    border: 1px solid var(--border);
    border-radius: 10px;
    text-decoration: none;
    color: inherit;
    transition: border-color 0.12s;
  }
  .peer-card:hover {
    border-color: var(--accent);
  }
  .peer-top {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
    gap: 0.5rem;
    font-size: 0.86rem;
    color: var(--fg);
  }
  .peer-avg {
    font-family: var(--font-mono);
    font-size: 0.76rem;
    font-weight: 600;
    color: var(--accent);
  }
  .peer-sub {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem;
    margin-top: 0.22rem;
    font-size: 0.73rem;
    color: var(--fg-faint);
  }
  .peer-fr {
    color: var(--accent);
    border: 1px solid color-mix(in oklab, var(--accent) 45%, transparent);
    border-radius: 999px;
    padding: 0 0.38rem;
    font-size: 0.65rem;
    font-weight: 600;
  }

  /* ---- Bottom pager ---- */
  .pager {
    display: grid;
    grid-template-columns: 1fr auto 1fr;
    align-items: center;
    gap: 0.75rem;
    margin-top: 2rem;
    padding-top: 1rem;
    border-top: 1px solid var(--border);
    font-size: 0.82rem;
  }
  .pager a {
    color: var(--fg-muted);
    text-decoration: none;
  }
  .pager a:hover {
    color: var(--accent);
  }
  .pager-link.right {
    text-align: right;
  }
  .pager-center {
    font-size: 0.76rem;
    color: var(--fg-faint);
  }

  /* ---- Right Wikipedia Infobox ---- */
  .infobox {
    position: sticky;
    top: calc(var(--nav-h) + 1.1rem);
    padding: 0.9rem 0.95rem;
    background: var(--bg-elev);
    border: 1px solid var(--border);
    border-radius: var(--radius);
    font-size: 0.8rem;
  }
  .ib-head {
    display: flex;
    align-items: flex-start;
    justify-content: space-between;
    gap: 0.5rem;
    padding-bottom: 0.55rem;
    border-bottom: 1px solid var(--border);
  }
  .ib-name {
    font-family: var(--font-display);
    font-size: 1.08rem;
    font-weight: 700;
    line-height: 1.2;
    color: var(--fg);
  }
  .ib-author {
    margin-top: 0.14rem;
    font-size: 0.74rem;
    color: var(--fg-muted);
  }
  .ib-avg {
    flex: none;
    font-family: var(--font-mono);
    font-size: 0.85rem;
    font-weight: 700;
    color: var(--cmp-1);
    background: color-mix(in oklab, var(--cmp-1) 13%, transparent);
    border: 1px solid color-mix(in oklab, var(--cmp-1) 36%, transparent);
    border-radius: 7px;
    padding: 0.1rem 0.44rem;
  }
  .ib-radar {
    margin: 0.35rem -0.25rem 0.25rem;
  }
  .ib-axes {
    list-style: none;
    margin: 0.45rem 0 0;
    padding: 0.5rem 0 0;
    border-top: 1px solid var(--border);
    display: grid;
    gap: 0.26rem;
    font-size: 0.75rem;
  }
  .ib-axes li {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.35rem;
  }
  .ib-ax-k {
    display: inline-flex;
    align-items: center;
    gap: 0.26rem;
    font-weight: 600;
    color: var(--fg);
  }
  .ib-ax-k small {
    font-weight: 400;
    color: var(--fg-faint);
  }
  .ib-ax-v {
    display: inline-flex;
    align-items: center;
    gap: 0.32rem;
    font-family: var(--font-mono);
    font-size: 0.72rem;
  }
  .ib-ax-v b {
    min-width: 2.3rem;
    text-align: right;
  }
  .ib-ax-v b.ahead {
    color: var(--accent);
  }

  .ib-meta {
    margin: 0.6rem 0 0;
    padding: 0.55rem 0 0;
    border-top: 1px solid var(--border);
    display: grid;
    gap: 0.38rem;
    font-size: 0.74rem;
  }
  .ib-meta div {
    display: grid;
    grid-template-columns: 4.3rem minmax(0, 1fr);
    gap: 0.4rem;
    align-items: baseline;
  }
  .ib-meta dt {
    font-weight: 600;
    color: var(--fg-faint);
  }
  .ib-meta dd {
    margin: 0;
    color: var(--fg-muted);
    word-break: break-word;
  }
  .ib-meta dd :global(code) {
    font-size: 0.88em;
  }
  .ib-cta {
    display: block;
    margin-top: 0.75rem;
    padding: 0.46rem 0.7rem;
    text-align: center;
    border-radius: 8px;
    background: color-mix(in oklab, var(--accent) 14%, transparent);
    border: 1px solid color-mix(in oklab, var(--accent) 45%, transparent);
    color: var(--accent);
    font-weight: 600;
    font-size: 0.79rem;
    text-decoration: none;
  }
  .ib-cta:hover {
    background: color-mix(in oklab, var(--accent) 22%, transparent);
  }

  @media (max-width: 1100px) {
    .wiki-layout,
    .wiki-layout.has-infobox {
      grid-template-columns: minmax(0, 1fr) 280px;
    }
    .toc-col {
      display: none;
    }
  }
  @media (max-width: 820px) {
    .wiki-layout,
    .wiki-layout.has-infobox {
      grid-template-columns: 1fr;
    }
    .infobox-col {
      order: -1;
    }
    .infobox {
      position: static;
    }
    .sc-row {
      grid-template-columns: 1fr;
      gap: 0.35rem;
    }
    .refs-list {
      columns: 1;
    }
  }
</style>
