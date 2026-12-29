<script lang="ts">
  import { onMount, tick } from 'svelte'
  import { base } from '$app/paths'
  import { afterViewTransition, isInViewTransition } from '$lib/afterTransition'
  import { toc } from '$lib/learn/toc'
  import Ch1Taste from '$lib/learn/chapters/Ch1Taste.svelte'
  import Ch2Everyday from '$lib/learn/chapters/Ch2Everyday.svelte'
  import Ch3Trees from '$lib/learn/chapters/Ch3Trees.svelte'
  import Ch4Types from '$lib/learn/chapters/Ch4Types.svelte'
  import Ch5ProofsOpt from '$lib/learn/chapters/Ch5ProofsOpt.svelte'
  import Ch6Practice from '$lib/learn/chapters/Ch6Practice.svelte'
  import Ch7Map from '$lib/learn/chapters/Ch7Map.svelte'

  let activeId = $state('')
  let progress = $state(0)
  let navOpen = $state(false)
  let sidebar: HTMLElement
  let article: HTMLElement
  let query = $state('')
  let searchIndex = $state.raw<{ id: string; title: string; text: string; details: HTMLDetailsElement[] }[]>([])
  const terms = $derived(query.trim().toLowerCase().split(/\s+/).filter(Boolean))
  const matches = $derived(searchIndex.filter(({ text }) => terms.every(term => text.includes(term))))
  const shortcuts = [
    { id: 'cheatsheet', title: 'Quick reference' },
    { id: 'syntax-basics', title: 'Syntax basics' },
    { id: 'troubleshooting', title: 'Troubleshooting' }
  ]

  async function indexGuide() {
    if (searchIndex.length) return
    mountAllChapters()
    await tick()
    // Read each section once, including example code and collapsed explanations.
    const sections = toc.flatMap(entry => [entry, ...(entry.children ?? [])])
    const details = Array.from(article.querySelectorAll<HTMLDetailsElement>('details.deep'))
    searchIndex = sections.map(({ id, title }, i) => {
      const range = document.createRange()
      range.selectNodeContents(article)
      range.setStartBefore(document.getElementById(id)!)
      const next = sections[i + 1]
      if (next) range.setEndBefore(document.getElementById(next.id)!)
      return {
        id, title,
        text: (title + ' ' + range.toString()).toLowerCase(),
        details: details.filter(section => range.intersectsNode(section))
      }
    })
  }

  function visit() {
    mountAllChapters()
    navOpen = false
  }

  function visitResult(details: HTMLDetailsElement[]) {
    for (const section of details) {
      const text = section.textContent?.toLowerCase()
      if (terms.every(term => text?.includes(term))) section.open = true
    }
    visit()
  }

  function closeOutside(e: Event) {
    if (navOpen && e.target instanceof Node && !sidebar.contains(e.target)) navOpen = false
  }

  $effect(() => {
    if (mountedChapters < 7) return
    for (const table of article.querySelectorAll<HTMLTableElement>('table:not(.two-col)')) {
      const headings = table.tHead?.rows[0]?.cells
      if (!headings) continue
      for (const cell of table.querySelectorAll<HTMLTableCellElement>('td')) {
        cell.dataset.label = headings[cell.cellIndex]?.textContent ?? ''
      }
      table.classList.add('labelled')
    }
  })
  // During an in-app page transition (with no #hash target), Ch1Taste already fills
  // more than the initial viewport; mount Ch2–Ch7 one per rAF once the transition
  // clears so the swap doesn't lay out ~2,500 off-screen nodes. SSR/direct/hash loads
  // render all 7 chapters immediately.
  const deferChapters = isInViewTransition() && typeof location !== 'undefined' && !location.hash
  let mountedChapters = $state(deferChapters ? 1 : 7)
  let deferLayout = $state(deferChapters)
  function mountAllChapters(): void {
    deferLayout = false
    mountedChapters = 7
  }

  onMount(() => {
    const readHeadings = () => Array.from(article.querySelectorAll<HTMLElement>('h2[id], h3[id]'))
    let headings = readHeadings()
    const onScroll = () => {
      if (deferLayout && window.scrollY > 0) {
        mountAllChapters()
        void tick().then(onScroll)
        return
      }
      if (window.scrollY <= 0) {
        activeId = headings[0]?.id ?? ''
        progress = 0
        return
      }
      if (headings.length < 10) {
        headings = readHeadings()
      }
      const y = window.scrollY + 120
      let current = ''
      for (const h of headings) if (h.offsetTop <= y) current = h.id
      activeId = current
      const doc = document.documentElement
      const total = doc.scrollHeight - window.innerHeight
      progress = total > 0 ? Math.min(100, (window.scrollY / total) * 100) : 0
    }
    window.addEventListener('scroll', onScroll, { passive: true })
    onScroll()
    let cancelled = false
    let raf = 0
    let cancelWait: (() => void) | undefined
    if (mountedChapters < 7) {
      const pump = () => {
        if (cancelled || mountedChapters >= 7) return
        if (isInViewTransition()) return
        mountedChapters += 1
        if (mountedChapters < 7) {
          raf = requestAnimationFrame(pump)
        } else {
          raf = requestAnimationFrame(() => {
            if (!cancelled) headings = readHeadings()
          })
        }
      }
      cancelWait = afterViewTransition(pump)
    }
    return () => {
      cancelled = true
      cancelWait?.()
      cancelAnimationFrame(raf)
      window.removeEventListener('scroll', onScroll)
    }
  })

  const isActiveSection = (id: string, children?: { id: string }[]) =>
    activeId === id || (children?.some((c) => c.id === activeId) ?? false)
</script>

<svelte:head>
  <title>Learn · disp</title>
  <meta
    name="description"
    content="Learn disp from first principles: everyday syntax, binary trees and five rewrite rules, the Lean/Rocq-verified algebraic-effect type system, verified rewrites, and working with agents."
  />
</svelte:head>

<!-- the leaf turns as you read: spring green → summer → gold → russet -->
{#if progress >= 0.5}
  <div class="progressbar" style="width:{progress}%" aria-hidden="true">
    <svg class="tipleaf" viewBox="0 0 16 16" style="transform: rotate({progress * 2.2 - 20}deg)">
      <path
        d="M8,1 C12.5,4 12.5,10 8,15 C3.5,10 3.5,4 8,1 Z"
        fill={progress < 40 ? '#58b368' : progress < 65 ? '#2f9e6e' : progress < 85 ? '#e2b04a' : '#d97b4f'}
      />
      <path d="M8,4 L8,12" stroke="rgba(255,255,255,0.6)" stroke-width="1" />
    </svg>
  </div>
{/if}

<svelte:window onpointerdown={closeOutside} onfocusin={closeOutside} onkeydown={(e) => {
  if (navOpen && e.key === 'Escape' && !query) {
    navOpen = false
    sidebar.querySelector('button')?.focus()
  }
}} />

<div class="learn container">
  <nav class="sidebar" bind:this={sidebar} class:open={navOpen} aria-label="table of contents">
    <button class="nav-toggle" onclick={() => (navOpen = !navOpen)} aria-expanded={navOpen} aria-controls="guide-nav">
      {navOpen ? '✕ Close contents' : '☰ Contents & search'}
    </button>
    <div class="side-inner" id="guide-nav">
      <input type="search" aria-label="Search Learn" placeholder="Search Learn" bind:value={query}
        onfocus={indexGuide} oninput={indexGuide} />
      {#if terms.length}
        <span class="side-title" role="status">{matches.length} matching {matches.length === 1 ? 'section' : 'sections'}</span>
        <ol>
          {#each matches as match}
            <li><a href="#{match.id}" class:active={activeId === match.id} onclick={() => visitResult(match.details)}>{match.title}</a></li>
          {/each}
        </ol>
      {:else}
      <div class="shortcuts">
        {#each shortcuts as link}
          <a href="#{link.id}" class:active={activeId === link.id} onpointerdown={mountAllChapters} onclick={visit}>{link.title}</a>
        {/each}
        <a href="{base}/docs/SYNTAX.pdf" data-sveltekit-reload target="_blank" rel="noopener">Syntax reference (PDF)</a>
        <a href="{base}/docs/TYPE_SYSTEM.pdf" data-sveltekit-reload target="_blank" rel="noopener">Type system spec (PDF)</a>
      </div>
      <span class="side-title">Contents</span>
      <ol>
        {#each toc as entry, i}
          <li class:active-branch={isActiveSection(entry.id, entry.children)}>
            <a
              href="#{entry.id}"
              class:active={activeId === entry.id}
              onpointerdown={mountAllChapters}
              onclick={visit}
            >
              <span class="num">{i + 1}</span>
              {entry.title}
            </a>
            {#if entry.children && isActiveSection(entry.id, entry.children)}
              <ol class="sub">
                {#each entry.children as c}
                  <li>
                    <a href="#{c.id}" class:active={activeId === c.id} onpointerdown={mountAllChapters} onclick={visit}>
                      {c.title}
                    </a>
                  </li>
                {/each}
              </ol>
            {/if}
          </li>
        {/each}
      </ol>
      {/if}
      <div class="side-foot">
        <span class="pct">{progress.toFixed(0)}%</span> read
      </div>
    </div>
  </nav>

  <article class="article" bind:this={article} class:deferLayout>
    <header class="art-head">
      <h1>disp, <span class="grad-text">from first principles</span></h1>
      <p class="subtitle">
        A practical guide to writing disp and supervising agents that write it: everyday syntax,
        binary trees and five rewrite rules, the self-hosted type checker, and proof-guarded
        optimizations. Every disp example is editable, checked by the real compiler in your tab, and
        ready to open in the Playground.
      </p>
      <p class="roadmap">
        <strong>Writing disp?</strong> Read §1–§6 or jump into the
        <a href="{base}/playground/?lesson=t1-leaf">Playground Guide</a>.
        <strong>Reviewing agent PRs?</strong> Read §1, §2, §4.1, §5.2, and
        <a href="#practice" onpointerdown={mountAllChapters} onclick={mountAllChapters}>§6 (trust boundaries &amp; red flags)</a>.
      </p>
    </header>

    <Ch1Taste />
    {#if mountedChapters >= 2}<Ch2Everyday />{/if}
    {#if mountedChapters >= 3}<Ch3Trees />{/if}
    {#if mountedChapters >= 4}<Ch4Types />{/if}
    {#if mountedChapters >= 5}<Ch5ProofsOpt />{/if}
    {#if mountedChapters >= 6}<Ch6Practice />{/if}
    {#if mountedChapters >= 7}<Ch7Map />{/if}
  </article>
</div>

<style>
  .progressbar {
    position: fixed;
    top: 0;
    left: 0;
    height: 3px;
    background: var(--grad-seasons);
    background-size: 100vw 100%;
    z-index: 200;
    transition: width 0.1s linear;
  }
  .tipleaf {
    position: absolute;
    right: -7px;
    top: 0.5px;
    width: 15px;
    height: 15px;
    transition: transform 0.2s ease;
  }

  .learn {
    display: grid;
    grid-template-columns: 250px minmax(0, 1fr);
    gap: clamp(1.5rem, 4vw, 3.5rem);
    align-items: start;
    padding-top: 2rem;
  }

  /* ---- sidebar (LessWrong-style) ---- */
  .sidebar {
    position: sticky;
    top: calc(var(--nav-h) + 1rem);
    max-height: calc(100dvh - var(--nav-h) - 2rem);
    overflow-y: auto;
    font-size: 0.84rem;
  }
  .sidebar input {
    display: block;
    width: 100%;
    background: var(--bg-elev);
    color: var(--fg);
    border: 1px solid var(--border-strong);
    border-radius: 7px;
    padding: 0.55rem 0.7rem;
    font: inherit;
    margin: 0 0 0.75rem;
  }
  .shortcuts {
    border-bottom: 1px solid var(--border);
    margin-bottom: 1rem;
    padding-bottom: 0.8rem;
    font-weight: 550;
  }
  .side-title {
    display: block;
    font-size: 0.7rem;
    text-transform: uppercase;
    letter-spacing: 0.12em;
    color: var(--fg-faint);
    margin-bottom: 0.7rem;
  }
  .sidebar ol {
    list-style: none;
    margin: 0;
    padding: 0;
  }
  .sidebar li { margin: 0.1rem 0; }
  .sidebar a {
    display: flex;
    gap: 0.5em;
    color: var(--fg-muted);
    text-decoration: none !important;
    padding: 0.24rem 0.5rem;
    border-radius: 6px;
    border-left: 2px solid transparent;
    line-height: 1.35;
    transition: color 0.12s ease, background 0.12s ease;
  }
  .sidebar a:hover { color: var(--fg); background: var(--bg-panel-hover); }
  .sidebar a.active {
    color: var(--fg);
    background: var(--bg-panel);
    border-left-color: var(--accent);
  }
  .active-branch > a { color: var(--fg); }
  .num { color: var(--fg-faint); font-family: var(--font-mono); font-size: 0.76em; padding-top: 0.15em; }
  .sub { padding-left: 1.5rem !important; margin: 0.1rem 0 0.35rem !important; }
  .sub a { font-size: 0.8rem; padding: 0.18rem 0.5rem; }
  .side-foot {
    margin-top: 1.2rem;
    padding-top: 0.8rem;
    border-top: 1px solid var(--border);
    color: var(--fg-faint);
    font-size: 0.75rem;
  }
  .pct { color: var(--g2); font-family: var(--font-mono); }
  .nav-toggle { display: none; }

  /* ---- article ---- */
  .article {
    max-width: 760px;
    padding-bottom: 4rem;
    font-size: 1.02rem;
  }
  .art-head { margin-bottom: 2.5rem; }
  .art-head h1 {
    font-size: clamp(2rem, 5vw, 3rem);
    margin: 0 0 0.6rem;
    line-height: 1.1;
  }
  .subtitle { color: var(--fg-muted); font-size: 1.08rem; margin: 0 0 0.65rem; }
  .roadmap {
    color: var(--fg-muted);
    font-size: 0.88rem;
    margin: 0;
    padding: 0.55rem 0.85rem;
    border-left: 2px solid var(--accent);
    background: var(--bg-panel);
    border-radius: 0 8px 8px 0;
  }

  /* Disable programming ligatures across /learn (inherits into code, pre,
     CodeMirror, TraceWidget, and embedded SkiTour/TreeVis viewers) so `==`
     never collapses to `=` and `=>` never renders as invalid-in-disp `⇒`. */
  .learn,
  .learn :global(input) {
    font-variant-ligatures: none;
    font-feature-settings: 'liga' 0, 'calt' 0;
  }

  .article :global(section) { margin-bottom: 3.2rem; }
  /* Only defer while still at the top. Anchor jumps need the real chapter heights. */
  .article.deferLayout > :global(section ~ section) {
    content-visibility: auto;
    contain-intrinsic-block-size: auto 2400px;
  }
  .article :global(h2) {
    font-size: 1.75rem;
    margin: 2.8rem 0 0.8rem;
    padding-bottom: 0.35rem;
    border-bottom: 1px solid var(--border);
    scroll-margin-top: calc(var(--nav-h) + 1rem);
  }
  .article :global(h2 .secnum) {
    color: var(--fg-faint);
    font-size: 0.95rem;
    font-family: var(--font-mono);
    display: block;
    letter-spacing: 0.06em;
    margin-bottom: 0.2rem;
  }
  .article :global(h3) {
    font-size: 1.22rem;
    margin: 2rem 0 0.5rem;
    color: var(--g2);
    scroll-margin-top: calc(var(--nav-h) + 1rem);
  }
  .article :global(p) { color: var(--fg); }
  .article :global(p), .article :global(li) { line-height: 1.72; }
  .article :global(table) {
    border-collapse: collapse;
    width: 100%;
    margin: 1.2rem 0;
    font-size: 0.9rem;
  }
  .article :global(th) {
    text-align: left;
    color: var(--fg-muted);
    font-weight: 600;
    font-size: 0.8rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
  }
  .article :global(th), .article :global(td) {
    border-bottom: 1px solid var(--border);
    padding: 0.5rem 0.7rem;
    vertical-align: top;
  }
  .article :global(td:first-child), .article :global(th:first-child) { padding-left: 0; }
  .article :global(table.two-col td:first-child),
  .article :global(table.two-col th:first-child) {
    width: 28%;
    min-width: 11.5rem;
  }
  .article :global(.math) {
    font-family: 'STIX Two Math', 'Cambria Math', 'Times New Roman', serif;
    font-style: italic;
  }
  .article :global(.math-block) {
    text-align: center;
    font-family: 'STIX Two Math', 'Cambria Math', serif;
    font-size: 1.15em;
    margin: 1.4rem 0;
    color: var(--fg);
  }
  .article :global(blockquote) {
    border-left: 3px solid var(--g3);
    margin: 1.2rem 0;
    padding: 0.2rem 0 0.2rem 1.1rem;
    color: var(--fg-muted);
    font-style: italic;
  }
  .article :global(blockquote .cite) {
    display: block;
    font-style: normal;
    font-size: 0.82rem;
    color: var(--fg-faint);
    margin-top: 0.4rem;
  }

  @media (max-width: 980px) {
    .learn { grid-template-columns: minmax(0, 1fr); }
    /* a plain 1fr lets the article min-content (tables, code) widen the page */
    .article :global(table) { display: block; overflow-x: auto; }
    .learn { padding-top: 0; gap: 1rem; }
    .sidebar {
      position: sticky;
      top: 0;
      overflow: visible;
      z-index: 80;
      background: var(--bg);
      border-bottom: 1px solid var(--border);
    }
    :global(.shell:has(header.nav:not(.bare):not(.away))) .sidebar {
      top: var(--nav-h);
    }
    .nav-toggle {
      display: block;
      padding: 0.7rem 0;
      width: 100%;
      text-align: left;
      color: var(--fg);
      font: inherit;
      font-weight: 550;
      background: transparent;
      border: none;
      cursor: pointer;
    }
    .side-inner {
      display: none;
      position: absolute;
      inset: 100% 0 auto;
      max-height: calc(100dvh - var(--nav-h) - 4rem);
      overflow-y: auto;
      overscroll-behavior: contain;
      background: var(--bg-elev);
      border: 1px solid var(--border-strong);
      border-radius: 0 0 12px 12px;
      padding: 1rem;
      box-shadow: var(--shadow-lift);
    }
    .sidebar.open .side-inner { display: block; }
    .sidebar input { font-size: 1rem; }
    .sidebar a { padding-block: 0.6rem; }
    .article :global(h2[id]), .article :global(h3[id]) {
      scroll-margin-top: calc(var(--nav-h) + 3.5rem);
    }
  }
  @media (max-width: 600px) {
    .article :global(:is(table.two-col, table.labelled) thead) {
      position: absolute;
      width: 1px;
      height: 1px;
      overflow: hidden;
      clip-path: inset(50%);
    }
    .article :global(:is(table.two-col, table.labelled) :is(tbody, tr, td)) {
      display: block;
      min-width: 0;
      width: 100%;
    }
    .article :global(:is(table.two-col, table.labelled) tr) {
      padding: 0.7rem 0;
      border-top: 1px solid var(--border);
    }
    .article :global(:is(table.two-col, table.labelled) td) {
      padding: 0.25rem 0;
      border: none;
      overflow-wrap: anywhere;
    }
    .article :global(table.two-col td:first-child) {
      width: 100%;
      min-width: 0;
      font-weight: 600;
    }
    .article :global(table.labelled td:not(:empty)::before) {
      content: attr(data-label);
      display: block;
      font-size: 0.78rem;
      color: var(--fg-muted);
      font-weight: 600;
    }
    .article :global(table.labelled td:empty) { display: none; }
    .article :global(table.labelled tr:has(> td:first-child:empty)) {
      padding-top: 0;
      border-top: 0;
    }
  }
</style>
