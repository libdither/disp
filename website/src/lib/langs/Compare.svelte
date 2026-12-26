<script lang="ts">
  // Progress & Comparisons: the survey's master table as a sortable score
  // matrix, a radar of disp against up to two picked languages, and each
  // pick's scorecard notes plus write-up excerpts. All of it comes from
  // research/awesome-langs through the virtual:awesome-langs module.
  import { onMount, tick } from 'svelte'
  import { afterNavigate, replaceState } from '$app/navigation'
  import { base } from '$app/paths'
  import Radar, { type RadarSeries } from './Radar.svelte'
  import ClauseDots, { parseClauses, splitClause } from './ClauseDots.svelte'
  import AxisIcon from './AxisIcon.svelte'
  import History from './History.svelte'
  import { afterViewTransition, isInViewTransition } from '$lib/afterTransition'
  import { AXIS_IDS, LEVEL_WORD, type Axis, type AxisId, type Lang, type LangsData, type Score } from './types'

  interface Props {
    data: LangsData
  }
  let { data }: Props = $props()

  // colour follows the entity: a pick keeps its slot until it is dropped
  const SLOT_COLORS = ['var(--cmp-1)', 'var(--cmp-2)']
  let picks = $state<{ slug: string; slot: number }[]>([])
  // an axis, or 'frontier': Pareto layers, the average breaking ties inside one
  type SortKey = AxisId | 'frontier'
  let sortAxis = $state<SortKey | null>(null)
  let sortDesc = $state(true)
  let onlyAhead = $state(false)
  let baseline = $state<'today' | 'theory'>('today')
  const reference = $derived(baseline === 'today' ? 'disp today' : 'disp in theory')
  function ahead(score: Score, id: AxisId): boolean {
    if (baseline === 'today') return score.ahead
    const target = data.disp[id].pct
    return target != null && score.pct != null && score.pct > target
  }
  let query = $state('')
  let historyIdx = $state(-1)
  // During an in-app page transition, .matrix-wrap clips at ~6–7 visible rows; defer
  // off-screen rows past 7 until the view transition settles (SSR/no-JS renders all).
  let renderLimit = $state(isInViewTransition() ? 7 : Infinity)
  function flushAllRows(): void {
    renderLimit = Infinity
  }

  const MONTHS = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec']
  function shortHistDate(iso: string): string {
    const [y, m, d] = iso.split('-').map(Number)
    return y === 2026 && m >= 11 ? `${MONTHS[m - 1]} ${d}` : `${MONTHS[m - 1]} '${String(y).slice(2)}`
  }
  const activeHistoryIdx = $derived(
    historyIdx >= 0 && historyIdx < data.history.length ? historyIdx : data.history.length - 1
  )
  const isHistorical = $derived(data.history.length > 0 && activeHistoryIdx < data.history.length - 1)
  const activeHistory = $derived(data.history[activeHistoryIdx])
  const dispRadarScores = $derived(isHistorical && activeHistory ? activeHistory.scores : data.dispToday)
  const dispRadarName = $derived(
    isHistorical && activeHistory ? `disp · ${shortHistDate(activeHistory.date)}` : 'disp today'
  )

  const scored = $derived(data.langs.filter((l) => l.scored))
  const unscored = $derived(data.langs.filter((l) => !l.scored))
  const value = (s: Score) => s.pct ?? (s.level == null ? null : s.level * 50)
  const average = (scores: Record<AxisId, Score>) =>
    Math.round(AXIS_IDS.reduce((sum, id) => sum + (value(scores[id]) ?? 0), 0) / AXIS_IDS.length)
  const dispAverage = $derived(average(data.disp))
  const dispTodayAverage = $derived(average(data.dispToday))

  // ---- Pareto dominance among the surveyed languages (disp is a reference, not a member).
  // Layer 0 is the frontier: nobody matches-or-beats it on every axis at once. Peeling
  // the frontier off repeatedly layers the rest — the sort an average can't give,
  // because a single exceptional axis keeps a project on an early layer.
  const vec = (l: Lang) => AXIS_IDS.map((id) => value(l.scores[id]) ?? 0)
  const dominates = (a: number[], b: number[]) => a.every((v, i) => v >= b[i]) && a.some((v, i) => v > b[i])
  const layerOf = $derived.by(() => {
    const out = new Map<string, number>()
    let pool = scored.map((l) => ({ slug: l.slug, v: vec(l) }))
    for (let layer = 0; pool.length; layer++) {
      const front = pool.filter((p) => !pool.some((q) => q !== p && dominates(q.v, p.v)))
      for (const p of front) out.set(p.slug, layer)
      pool = pool.filter((p) => !out.has(p.slug))
    }
    return out
  })

  const rank = (l: Lang, key: SortKey) =>
    key === 'frontier' ? -(layerOf.get(l.slug) ?? 99) * 1000 + average(l.scores) : (value(l.scores[key]) ?? -1)
  const pickIndex = $derived(new Map(picks.map((p, i) => [p.slug, i])))
  const rows = $derived.by(() => {
    const q = query.trim().toLowerCase()
    let out = scored.filter((l) => !q || l.name.toLowerCase().includes(q))
    if (onlyAhead) {
      const axes = sortAxis && sortAxis !== 'frontier' ? [sortAxis] : AXIS_IDS
      out = out.filter((l) => axes.some((id) => ahead(l.scores[id], id)))
    }
    if (sortAxis) {
      const key = sortAxis
      out = [...out].sort((a, b) => (sortDesc ? rank(b, key) - rank(a, key) : rank(a, key) - rank(b, key)))
    }
    if (picks.length) {
      const pinned = out
        .filter((l) => pickIndex.has(l.slug))
        .sort((a, b) => pickIndex.get(a.slug)! - pickIndex.get(b.slug)!)
      if (pinned.length) {
        const rest = out.filter((l) => !pickIndex.has(l.slug))
        out = [...pinned, ...rest]
      }
    }
    return out
  })
  const visibleRows = $derived(
    renderLimit < rows.length && !query && !onlyAhead && !sortAxis ? rows.slice(0, renderLimit) : rows
  )

  // click a column: highest first, then reversed, then back to survey order
  function sortBy(id: SortKey): void {
    if (sortAxis !== id) {
      sortAxis = id
      sortDesc = true
    } else if (sortDesc) sortDesc = false
    else sortAxis = null
  }

  let matrixWrap: HTMLDivElement | undefined = $state()
  const pickOf = (slug: string) => picks.find((p) => p.slug === slug)
  const langOf = (slug: string) => {
    const needle = slug.trim().toLowerCase()
    return data.langs.find((l) => l.slug.toLowerCase() === needle)
  }
  async function jumpTo(id: string) {
    flushAllRows()
    await tick()
    const target = document.getElementById(id) ?? document.getElementById('comparison-table')
    target?.focus({ preventScroll: true })
    target?.scrollIntoView({ block: 'start', inline: 'nearest' })
  }

  function toggle(slug: string, sync = true): void {
    const i = picks.findIndex((p) => p.slug === slug)
    if (i >= 0) picks.splice(i, 1)
    else {
      if (picks.length >= SLOT_COLORS.length) picks.shift()
      const used = new Set(picks.map((p) => p.slot))
      picks.push({ slug, slot: SLOT_COLORS.findIndex((_, s) => !used.has(s)) })
      if (matrixWrap) matrixWrap.scrollTop = 0
      if (sync && matchMedia('(max-width: 960px), (pointer: coarse)').matches) void jumpTo('detail-' + slug)
    }
    if (sync) syncUrl()
  }
  // ?lang=a,b deep-links a comparison
  function syncUrl(): void {
    try {
      const url = new URL(location.href)
      if (baseline === 'theory') url.searchParams.set('baseline', baseline)
      else url.searchParams.delete('baseline')
      if (picks.length) url.searchParams.set('lang', picks.map((p) => p.slug).join(','))
      else url.searchParams.delete('lang')
      replaceState(url, {})
    } catch {
      /* before router init / no history: the picks still show */
    }
  }
  function applyUrlParams(params: URLSearchParams): void {
    baseline = params.get('baseline') === 'theory' ? 'theory' : 'today'
    const want = (params.get('lang') ?? '')
      .split(',')
      .map((s) => s.trim())
      .filter(Boolean)
    const next: { slug: string; slot: number }[] = []
    for (const raw of want) {
      if (next.length >= SLOT_COLORS.length) break
      const lang = langOf(raw)
      if (lang?.scored && !next.some((p) => p.slug === lang.slug)) {
        next.push({ slug: lang.slug, slot: next.length })
      }
    }
    const same = next.length === picks.length && next.every((p, i) => picks[i].slug === p.slug)
    if (!same) picks = next
    if (next.length && matrixWrap) matrixWrap.scrollTop = 0
  }
  afterNavigate(({ from, to }) => {
    if (from && to) applyUrlParams(to.url.searchParams)
  })
  onMount(() => {
    applyUrlParams(new URLSearchParams(location.search))
    if (renderLimit >= rows.length) return
    let cancelled = false
    let raf = 0
    const pump = () => {
      if (cancelled || renderLimit >= rows.length) return
      if (isInViewTransition()) return
      renderLimit = Math.min(rows.length, renderLimit + 5)
      if (renderLimit < rows.length) raf = requestAnimationFrame(pump)
      else renderLimit = Infinity
    }
    const cancelWait = afterViewTransition(pump)
    return () => {
      cancelled = true
      cancelWait()
      cancelAnimationFrame(raf)
    }
  })

  const series = $derived<RadarSeries[]>([
    {
      key: 'disp',
      name: 'disp in theory',
      color: 'var(--cmp-0)',
      values: AXIS_IDS.map((id) => value(data.disp[id])),
      ahead: AXIS_IDS.map(() => false),
      dashed: true
    },
    {
      key: 'disp-today',
      name: dispRadarName,
      color: 'var(--cmp-0)',
      values: AXIS_IDS.map((id) => value(dispRadarScores[id])),
      ahead: AXIS_IDS.map(() => false)
    },
    ...picks.flatMap((p) => {
      const l = langOf(p.slug)
      if (!l) return []
      return [
        {
          key: l.slug,
          name: l.name,
          color: SLOT_COLORS[p.slot],
          values: AXIS_IDS.map((id) => value(l.scores[id])),
          ahead: AXIS_IDS.map((id) => ahead(l.scores[id], id))
        }
      ]
    })
  ])

  // one tooltip for matrix cells, axis headers and radar vertices alike
  let tip = $state<{ x: number; y: number; flip: boolean; title: string; html: string } | null>(null)
  const esc = (t: string) => t.replace(/&/g, '&amp;').replace(/</g, '&lt;')
  const dotCls = (v: string) => (v === '1' ? 'met' : v === '½' ? 'half' : v === '?' ? 'open' : v === '—' ? 'na' : 'no')
  // the itemized tips are tall, so open upward from the lower half of the screen
  const place = (ev: MouseEvent) => {
    const flip = ev.clientY > window.innerHeight * 0.5
    return { x: Math.min(ev.clientX + 14, window.innerWidth - 350), y: ev.clientY + (flip ? -14 : 14), flip }
  }
  function showTip(ev: MouseEvent, name: string, id: AxisId, s: Score): void {
    const axis = data.axes.find((a) => a.id === id)
    const word = s.level == null ? 'not scored' : LEVEL_WORD[s.level]
    const head = `<b>${s.raw}${s.pct != null ? ` ${s.pct}%${s.provisional ? '?' : ''}` : ''}</b> ${word}${s.tag ? ` · ${s.tag}` : ''}${ahead(s, id) ? ` · <b>ahead of ${reference}</b>` : ''}`
    // each grading clause's short label with this project's verdict; a ½ names
    // its route. Full criteria live on the axis header's tooltip; the scorecard
    // note below carries the narrative, so the one-line why is omitted here
    const parts = s.clauses ? parseClauses(s.clauses) : []
    const clauses = parts.length
      ? `<div class="tip-clauses">${parts
          .map((c, i) => {
            const cl = axis ? splitClause(axis.clauses[i] ?? `clause ${i + 1}`) : { label: `clause ${i + 1}` }
            return `<span class="tip-clause"><i class="cd ${dotCls(c.v)}"></i><span>${esc(cl.label)} — <b>${esc(c.word)}</b></span></span>`
          })
          .join('')}</div>${!s.noteHtml && s.whyHtml ? `<div class="tip-why">${s.whyHtml}</div>` : ''}`
      : ''
    tip = {
      ...place(ev),
      title: `${name} · ${id} ${axis?.short ?? ''}`,
      html: `${head}${clauses}${s.noteHtml ? `<br>${s.noteHtml}` : ''}`
    }
  }
  function showAxisTip(ev: MouseEvent, ax: Axis): void {
    const list = ax.clauses
      .map((c) => {
        const cl = splitClause(c)
        return `<span class="tip-clause"><i class="cd head"></i><span>${cl.key} <b>${esc(cl.label)}</b>${cl.detail ? ` — ${esc(cl.detail)}` : ''}</span></span>`
      })
      .join('')
    tip = {
      ...place(ev),
      title: `${ax.id} ${ax.name} — the clauses`,
      html: `<div class="tip-clauses">${list}</div><div class="tip-why">each clause scores 0, ½ or 1; the percentage is their weighted mean · click to sort</div>`
    }
  }
  const hideTip = () => (tip = null)
  let scoreDialog: HTMLDialogElement
  let scoreDetails = $state<{ title: string; html: string } | null>(null)

  function openScore(e: MouseEvent, name: string, axis: AxisId, score: Score) {
    showTip(e, name, axis, score)
    scoreDetails = tip
    hideTip()
    scoreDialog.showModal()
  }

  function radarHover(hit: { series: RadarSeries; axis: number } | null, ev: MouseEvent): void {
    if (!hit) {
      hideTip()
      return
    }
    const id = AXIS_IDS[hit.axis]
    const s = hit.series.key === 'disp' ? data.disp[id] : hit.series.key === 'disp-today' ? dispRadarScores[id] : langOf(hit.series.key)?.scores[id]
    if (s) showTip(ev, hit.series.name, id, s)
  }

  const lv = (level: number | null) => (level == null ? 'lvn' : `lv${level}`)
  const pctText = (s: Score) => (s.pct == null ? '' : `${s.pct}%${s.provisional ? '?' : ''}`)

</script>

<svelte:window onscroll={hideTip} />

{#snippet scoreButton(name: string, axis: Axis, score: Score)}
  <button class="score-button" aria-label="{name} · {axis.short} {pctText(score)} · Score details"
    aria-haspopup="dialog" onclick={(e) => openScore(e, name, axis.id, score)}></button>
{/snippet}

<div class="compare">
  <div class="top">
    <div class="left">
      <div class="toolbar">
        <input type="search" placeholder="filter by name" bind:value={query} aria-label="filter languages" />
        <label class="chk">
          <input type="checkbox" bind:checked={onlyAhead} />
          Only ahead {sortAxis && sortAxis !== 'frontier' ? `on ${sortAxis}` : '(any axis)'}
        </label>
        <label class="chk">
          Compare with
          <select value={baseline} onchange={(e) => {
            baseline = e.currentTarget.value === 'theory' ? 'theory' : 'today'
            hideTip()
            syncUrl()
          }}>
            <option value="today">disp today</option>
            <option value="theory">disp in theory</option>
          </select>
        </label>
        <span class="wiki-links">
          <a href="{base}/compare/wiki/">Browse wiki</a>
          <span aria-hidden="true">·</span>
          <a href="{base}/compare/rubric/">Rubric</a>
          <span aria-hidden="true">·</span>
          <a href="{base}/status/">Live status</a>
        </span>
        <span class="hint"><strong>Tap a score for details</strong> · Sort by heading · Pick two projects to compare</span>
        {#if picks.length}
          <button class="jump" onclick={() => jumpTo('detail-' + picks[0].slug)}>View selection ↓</button>
        {/if}
      </div>
      <div class="matrix-wrap" id="comparison-table" tabindex="-1" bind:this={matrixWrap} onscroll={() => { hideTip(); flushAllRows() }}>
        <table class="matrix">
          <thead>
            <tr>
              <th class="name">
                <button class="sortbtn name-sort" class:on={sortAxis === 'frontier'} onclick={() => sortBy('frontier')} title="Pareto sort: first the frontier (no surveyed project matches or beats them on every axis at once), then each successive peel; the average breaks ties inside a layer">
                  Project
                  <small>Pareto sort</small>
                  {#if sortAxis === 'frontier'}<span class="arrow" aria-hidden="true">{sortDesc ? '↓' : '↑'}</span>{/if}
                </button>
              </th>
              {#each data.axes as ax (ax.id)}
                <th class="axh">
                  <button class="sortbtn" class:on={sortAxis === ax.id} onclick={() => sortBy(ax.id)} onmouseenter={(e) => showAxisTip(e, ax)} onmouseleave={hideTip}>
                    <span class="axh-id"><AxisIcon id={ax.id} size={11} />{ax.id}</span>
                    <small>{ax.short}</small>
                    {#if sortAxis === ax.id}<span class="arrow" aria-hidden="true">{sortDesc ? '↓' : '↑'}</span>{/if}
                  </button>
                </th>
              {/each}
            </tr>
          </thead>
          <tbody>
            {#each [{ name: 'disp today', note: `as of ${data.dispCommit}`, scores: data.dispToday, avg: dispTodayAverage, theory: false }, { name: 'disp in theory', note: 'design target', scores: data.disp, avg: dispAverage, theory: true }] as row (row.name)}
              <tr class="disp-row" class:theory={row.theory} class:reference={row.name === reference}>
                <th scope="row">
                  <span class="namecell">
                    <span class="rowname"><i class="sw" aria-hidden="true"></i>{row.name} <small class="self">{row.note}</small></span>
                    <span class="avg" title="average of the five">{row.avg}%</span>
                  </span>
                </th>
                {#each data.axes as ax (ax.id)}
                  {@const s = row.scores[ax.id]}
                  <td class="cell {lv(s.level)}" style:--fill={value(s) ?? 0} onmouseenter={(e) => showTip(e, row.name, ax.id, s)} onmouseleave={hideTip}>
                    <span class="score">{#if s.clauses}<ClauseDots clauses={s.clauses} size={8} titles={false} />{:else}{s.raw}{/if}<span class="pct">{pctText(s)}</span></span>
                    {#if s.tag}<small class="how">{s.tag}</small>{/if}
                    {@render scoreButton(row.name, ax, s)}
                  </td>
                {/each}
              </tr>
            {/each}
            {#each visibleRows as lang, i (lang.slug)}
              {@const pick = pickOf(lang.slug)}
              {@const pinnedEnd = !!pick && i + 1 < visibleRows.length && !pickOf(visibleRows[i + 1].slug)}
              <tr class:picked={!!pick} class:pinned-end={pinnedEnd} style:--row-color={pick ? SLOT_COLORS[pick.slot] : null}>
                <th scope="row">
                  <span class="namecell">
                    <button id="project-{lang.slug}" class="rowbtn" aria-pressed={!!pick} onclick={() => toggle(lang.slug)}>
                      <i class="sw" aria-hidden="true"></i>{lang.name}
                    </button>
                    <span class="avg" title="average of the five">{average(lang.scores)}%</span>
                    {#if layerOf.get(lang.slug) === 0}<small class="fr" title="on the five-axis Pareto frontier: no surveyed project matches or beats it on every axis at once">frontier</small>{/if}
                  </span>
                </th>
                {#each data.axes as ax (ax.id)}
                  {@const s = lang.scores[ax.id]}
                  <td class="cell {lv(s.level)}" class:ahead={ahead(s, ax.id)} style:--fill={value(s) ?? 0} onmouseenter={(e) => showTip(e, lang.name, ax.id, s)} onmouseleave={hideTip}>
                    <span class="score">{#if s.clauses}<ClauseDots clauses={s.clauses} size={8} titles={false} />{:else}{s.raw}{/if}<span class="pct">{pctText(s)}</span></span>
                    {#if s.tag}<small class="how">{s.tag}</small>{/if}
                    {@render scoreButton(lang.name, ax, s)}
                  </td>
                {/each}
              </tr>
            {/each}
            {#if !rows.length}
              <tr><td class="empty" colspan={data.axes.length + 1}>nothing matches</td></tr>
            {/if}
          </tbody>
        </table>
      </div>
      <p class="key">
        <span>percent of what disp needs on the axis; one dot per clause (hover an axis for them)</span>
        <span><ClauseDots clauses="1" titles={false} size={9} /> met</span>
        <span><ClauseDots clauses="½" titles={false} size={9} /> halfway</span>
        <span><ClauseDots clauses="0" titles={false} size={9} /> not met</span>
        <span><ClauseDots clauses="?" titles={false} size={9} /> open</span>
        <span><i class="ring-key" aria-hidden="true"></i> ahead of {reference}</span>
        <span>small text: how</span>
        <span>? a clause the write-up leaves open</span>
        <span><ClauseDots clauses="—" titles={false} size={9} /> does not apply (left out of the mean)</span>
        {#each Object.entries(data.footnotes) as [k, v] (k)}<span><sup>{k}</sup> {v}</span>{/each}
      </p>
      {#if unscored.length}
        <p class="also">
          Also surveyed, unscored:
          {#each unscored as l, i (l.slug)}{i ? ', ' : ''}<a href="{base}/compare/{l.slug}/">{l.name}</a>{/each}.
        </p>
      {/if}
    </div>
    <aside class="right">
      <Radar axes={data.axes} {series} onhover={radarHover} />
      <History
        dispTheory={data.disp}
        points={data.history}
        activeIdx={activeHistoryIdx}
        onchange={(i) => (historyIdx = i)}
      />
    </aside>
  </div>

  <div class="details">
    {#if !picks.length}
      <p class="hint-card">Pick a language in the table to see its scorecard notes, where disp differs, and the survey's verdict.</p>
    {/if}
    {#each picks as p (p.slug)}
      {@const lang = langOf(p.slug)}
      {#if lang}
        <article id="detail-{lang.slug}" class="card detail" tabindex="-1" style:--row-color={SLOT_COLORS[p.slot]}>
          <button class="jump" onclick={() => jumpTo('project-' + lang.slug)}>↑ Back to table</button>
          <header>
            <h3><i class="sw" aria-hidden="true"></i><a class="detail-title-link" href="{base}/compare/{lang.slug}/">{lang.name}</a></h3>
            {#if lang.author}<span class="author">{lang.author}</span>{/if}
            <span class="links">
              <a class="wiki-art-link" href="{base}/compare/{lang.slug}/">full article</a>
              {#if lang.repoUrl}<a href={lang.repoUrl} target="_blank" rel="noopener">repo</a>{/if}
              <a href={lang.sourceUrl} target="_blank" rel="noopener">source</a>
            </span>
            <button class="close" onclick={() => { toggle(lang.slug); void jumpTo('project-' + lang.slug) }} aria-label="remove {lang.name} from the comparison">✕</button>
          </header>
          {#if lang.verifiedHtml}
            <p class="verified-line"><b>Verified:</b> {@html lang.verifiedHtml}</p>
          {/if}
          {#if lang.closestHtml}
            <p class="closest-line"><b>Closest to disp on:</b> {@html lang.closestHtml}</p>
          {/if}
          <dl class="scorecard">
            {#each data.axes as ax (ax.id)}
              {@const s = lang.scores[ax.id]}
              <div class="sc">
                <dt>
                  <span class="sym {lv(s.level)}">{#if s.clauses}<ClauseDots clauses={s.clauses} labels={ax.clauses} size={9} /> {pctText(s)}{:else}{s.raw} {pctText(s)}{/if}</span>
                  <span class="sc-ax">{ax.id} {ax.short}</span>
                  {#if s.tag}<span class="sc-how">{s.tag}</span>{/if}
                  {#if ahead(s, ax.id)}<span class="tag">ahead of {reference}</span>{/if}
                </dt>
                <dd>
                  {@html s.noteHtml ?? ''}
                  {#if s.clauses}
                    <div class="clauses"><code>{s.clauses}</code> {@html s.whyHtml ?? ''}</div>
                  {/if}
                </dd>
              </div>
            {/each}
          </dl>
          {#if lang.differsHtml}
            <h4>Where disp differs</h4>
            <div class="prose">{@html lang.differsHtml}</div>
          {/if}
          {#if lang.verdictHtml}
            <h4>Verdict</h4>
            <div class="prose">{@html lang.verdictHtml}</div>
          {/if}
          {#if lang.references.length}
            <details class="refs">
              <summary>Primary sources &amp; references ({lang.references.length})</summary>
              <ol>
                {#each lang.references as ref (ref.url)}
                  <li>
                    <a href={ref.url} target="_blank" rel="noopener">{ref.label}</a>
                    {#if ref.host}<span class="ref-host">{ref.host}</span>{/if}
                  </li>
                {/each}
              </ol>
            </details>
          {/if}
        </article>
      {/if}
    {/each}
  </div>

  <dialog class="score-dialog" bind:this={scoreDialog} aria-labelledby="score-title">
    <form method="dialog"><button aria-label="Close score details">✕</button></form>
    <div class="tip-title" id="score-title">{scoreDetails?.title}</div>
    <div class="tip-body">{@html scoreDetails?.html ?? ''}</div>
  </dialog>
  {#if tip}
    <div class="tip" style:left="{tip.x}px" style:top="{tip.y}px" style:transform={tip.flip ? 'translateY(-100%)' : undefined} role="tooltip">
      <div class="tip-title">{tip.title}</div>
      <div class="tip-body">{@html tip.html}</div>
    </div>
  {/if}
</div>

<style>
  /* three series at most: disp, then the two pick slots (validated for
     colour-vision separation on both surfaces) */
  .compare {
    --cmp-0: #2f9e6e;
    --cmp-1: #7c5cbf;
    --cmp-2: #c95f6d;
    --ax-g4: #c86d44;
  }
  :global(:root[data-theme='dark']) .compare {
    --cmp-0: #3d9e70;
    --cmp-1: #9a80d8;
    --cmp-2: #d56f7c;
    --ax-g4: #e38c64;
  }
  .top {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 338px;
    gap: 1.5rem;
    align-items: start;
  }
  .right {
    position: sticky;
    top: calc(var(--nav-h) + 1rem);
  }

  /* ---- toolbar ---- */
  .toolbar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.4rem 0.85rem;
    margin-bottom: 0.55rem;
    font-size: 0.82rem;
    color: var(--fg-muted);
  }
  .toolbar select,
  .toolbar input[type='search'] {
    font: inherit;
    padding: 0.28em 0.65em;
    border: 1px solid var(--border-strong);
    border-radius: 8px;
    background: var(--bg-elev);
    color: var(--fg);
  }
  .toolbar input[type='search'] {
    width: 9.5rem;
  }
  .chk {
    display: inline-flex;
    align-items: center;
    gap: 0.4em;
    cursor: pointer;
  }
  .wiki-links {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    margin-left: auto;
    font-size: 0.8rem;
  }
  .wiki-links a {
    color: var(--accent);
    font-weight: 500;
    text-decoration: none;
  }
  .wiki-links a:hover {
    text-decoration: underline;
  }
  .hint {
    color: var(--fg-faint);
    font-size: 0.79rem;
  }
  .hint strong {
    color: var(--fg);
    font-weight: 600;
  }

  /* ---- the matrix ---- */
  .matrix-wrap {
    overflow: auto;
    max-height: clamp(22rem, 52vh, 34rem);
    border: 1px solid var(--border);
    border-radius: var(--radius);
    background: var(--bg-elev);
    contain: layout paint;
    scroll-padding: 4rem 0 0 13rem;
    scroll-margin-top: calc(var(--nav-h) + 1rem);
  }
  table {
    border-collapse: separate;
    border-spacing: 0;
    width: 100%;
    min-width: 42rem;
    table-layout: fixed;
    font-size: 0.84rem;
  }
  th.name {
    width: 13rem;
  }
  .matrix th:first-child {
    position: sticky;
    left: 0;
    background: var(--bg-elev);
    border-right: 1px solid var(--border);
  }
  .matrix .disp-row th:first-child { opacity: 1; }
  .matrix thead th:first-child { z-index: 3; }
  .matrix tbody th:first-child { z-index: 1; }
  .matrix thead th { z-index: 2; }
  .rowbtn, .detail { scroll-margin-top: calc(var(--nav-h) + 1rem); }
  .jump {
    font: 550 0.82rem var(--font-body);
    color: var(--accent);
    background: none;
    border: 0;
    padding: 0.5rem 0;
    cursor: pointer;
  }
  .jump:hover { text-decoration: underline; }
  th,
  td {
    padding: 0.36rem 0.45rem;
    border-bottom: 1px solid var(--border);
    text-align: left;
    vertical-align: middle;
  }
  thead th {
    position: sticky;
    top: 0;
    z-index: 1;
    background: var(--bg-elev);
    font-size: 0.76rem;
    font-weight: 600;
    color: var(--fg-muted);
    white-space: nowrap;
  }
  th.axh {
    text-align: center;
    padding-inline: 0.2rem;
  }
  .axh-id {
    display: inline-flex;
    align-items: center;
    gap: 0.28em;
  }
  .sortbtn {
    display: inline-flex;
    flex-direction: column;
    align-items: center;
    gap: 0.05em;
    background: none;
    border: 1px solid transparent;
    border-radius: 6px;
    padding: 0.2em 0.45em;
    font: inherit;
    color: inherit;
    cursor: pointer;
  }
  .sortbtn small {
    font-weight: 400;
    font-size: 0.68rem;
    color: var(--fg-faint);
  }
  .sortbtn:hover {
    border-color: var(--border-strong);
    color: var(--fg);
  }
  .sortbtn.on {
    color: var(--accent);
    border-color: var(--accent);
  }
  .name-sort {
    flex-direction: row;
    align-items: baseline;
    gap: 0.4em;
    padding-left: 0.3em;
  }
  .namecell {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
    gap: 0.6rem;
  }
  .avg {
    flex: none;
    font-family: var(--font-body);
    font-size: 0.72rem;
    font-weight: 500;
    color: var(--fg-faint);
    font-variant-numeric: tabular-nums;
  }
  .arrow {
    font-size: 0.75rem;
    line-height: 1;
  }
  tbody th {
    font-weight: 500;
    max-width: 11rem;
  }
  .rowbtn,
  .rowname {
    display: inline-flex;
    align-items: center;
    gap: 0.45em;
    background: none;
    border: none;
    padding: 0.1em 0.2em;
    margin: -0.1em -0.2em;
    border-radius: 6px;
    font: inherit;
    color: var(--fg);
    text-align: left;
    cursor: pointer;
  }
  .rowbtn:hover {
    color: var(--accent);
    background: var(--bg-panel-hover);
  }
  /* the swatch: an empty checkbox until the row is picked */
  .sw {
    position: relative;
    flex: none;
    width: 12px;
    height: 12px;
    border-radius: 3px;
    border: 1.5px solid var(--border-strong);
    background: var(--row-color, transparent);
  }
  tr.picked .sw,
  .detail .sw {
    border-color: var(--row-color);
  }
  tr.picked .sw::after {
    content: '';
    position: absolute;
    left: 2.5px;
    top: 0.5px;
    width: 3.2px;
    height: 6.2px;
    border: solid var(--bg-elev);
    border-width: 0 1.7px 1.7px 0;
    transform: rotate(45deg);
  }
  tr.picked th {
    box-shadow: inset 3px 0 0 var(--row-color);
  }
  tr.picked.pinned-end th,
  tr.picked.pinned-end td {
    border-bottom: 2px solid var(--border-strong);
  }
  .disp-row {
    --row-color: var(--cmp-0);
  }
  .disp-row.theory th,
  .disp-row.theory td {
    border-bottom: 2px solid var(--border-strong);
  }
  .disp-row th,
  .disp-row td {
    font-weight: 600;
  }
  .disp-row:not(.reference) th,
  .disp-row:not(.reference) td {
    font-weight: 400;
  }
  .disp-row.reference th {
    box-shadow: inset 3px 0 0 var(--row-color);
  }
  td.cell {
    position: relative;
    text-align: center;
    font-family: var(--font-mono);
    width: 5rem;
    min-width: 5rem;
    padding-inline: 0.25rem;
    line-height: 1.2;
    /* the 2px surface gap between adjacent fills */
    border-left: 2px solid var(--bg-elev);
    cursor: help;
  }
  .score-button {
    position: absolute;
    inset: 0;
    width: 100%;
    height: 100%;
    background: none;
    padding: 0;
    border: 0;
    cursor: pointer;
  }
  .score-button:focus-visible { outline: 2px solid var(--fg); outline-offset: -3px; }
  .score-dialog {
    width: min(24rem, calc(100vw - 2rem));
    max-height: 80dvh;
    padding: 1.2rem;
    overflow: auto;
    overscroll-behavior: contain;
    font-size: 0.95rem;
    line-height: 1.5;
    color: var(--fg);
    border-radius: var(--radius);
    border: 1px solid var(--border);
    background: var(--bg-elev);
    box-shadow: var(--shadow-lift);
  }
  .score-dialog::backdrop { background: rgb(0 0 0 / 0.32); }
  .score-dialog form { float: right; margin: -0.6rem -0.6rem 0 0; }
  .score-dialog button {
    background: none;
    border: none;
    color: var(--fg);
    width: 42px;
    height: 42px;
    cursor: pointer;
  }
  /* the how-tag: body face, small, wraps inside the cell */
  td.cell .how {
    display: block;
    margin-top: 0.15rem;
    font-family: var(--font-body);
    font-size: 0.62rem;
    font-weight: 400;
    line-height: 1.15;
    color: var(--fg-muted);
    white-space: normal;
  }
  .self {
    font-weight: 400;
    font-size: 0.7rem;
    color: var(--fg-faint);
  }
  /* a sequential fill: the percentage sets the tint */
  td.cell {
    background: color-mix(in oklab, var(--accent) calc(var(--fill, 0) * 0.45%), transparent);
  }
  td.lvn {
    color: var(--fg-faint);
    background: none;
  }
  .score {
    display: inline-flex;
    align-items: center;
    gap: 0.3em;
    white-space: nowrap;
  }
  .pct {
    font-family: var(--font-body);
    font-size: 0.72rem;
    font-weight: 600;
    color: var(--fg);
  }
  td.ahead {
    box-shadow: inset 0 0 0 2px var(--accent);
    font-weight: 700;
  }
  td.empty {
    text-align: center;
    color: var(--fg-faint);
    padding-block: 1rem;
  }
  .key,
  .also {
    display: flex;
    flex-wrap: wrap;
    gap: 0.3rem 1rem;
    margin: 0.6rem 0 0;
    font-size: 0.76rem;
    color: var(--fg-faint);
  }
  .also {
    display: block;
  }
  .ring-key {
    display: inline-block;
    width: 0.9em;
    height: 0.9em;
    border: 2px solid var(--accent);
    border-radius: 3px;
    vertical-align: -0.15em;
  }

  /* ---- the picks ---- */
  .details {
    display: grid;
    grid-template-columns: repeat(auto-fit, minmax(min(100%, 30rem), 1fr));
    gap: 1.1rem;
    margin-top: 1.6rem;
  }
  .hint-card {
    color: var(--fg-faint);
    font-size: 0.9rem;
    margin: 0;
  }
  .detail {
    border-top: 3px solid var(--row-color);
    min-width: 0;
  }
  .detail header {
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.3rem 0.8rem;
  }
  .detail h3 {
    display: inline-flex;
    align-items: center;
    gap: 0.45em;
    margin: 0;
    font-size: 1.2rem;
  }
  .detail-title-link {
    color: inherit;
    text-decoration: none;
  }
  .detail-title-link:hover {
    color: var(--accent);
    text-decoration: underline;
  }
  .wiki-art-link {
    font-weight: 600;
  }
  .author {
    color: var(--fg-muted);
    font-size: 0.85rem;
  }
  .links {
    display: inline-flex;
    gap: 0.8em;
    font-size: 0.82rem;
    margin-left: auto;
  }
  .close {
    background: none;
    border: 1px solid var(--border);
    border-radius: 6px;
    color: var(--fg-faint);
    font: inherit;
    font-size: 0.8rem;
    padding: 0.1em 0.45em;
    cursor: pointer;
  }
  .close:hover {
    color: var(--fg);
    border-color: var(--border-strong);
  }
  .verified-line {
    font-size: 0.78rem;
    color: var(--fg-faint);
    margin: 0.45rem 0 0;
  }
  .verified-line :global(code) {
    font-size: 0.9em;
    color: var(--fg-muted);
  }
  .closest-line {
    font-size: 0.88rem;
    color: var(--fg-muted);
    margin: 0.55rem 0 0;
  }
  .scorecard {
    margin: 0.9rem 0 0;
    display: grid;
    gap: 0.35rem;
  }
  .sc {
    display: grid;
    grid-template-columns: 9.5rem minmax(0, 1fr);
    gap: 0.6rem;
    align-items: baseline;
    font-size: 0.83rem;
  }
  .sc dt {
    display: flex;
    align-items: center;
    gap: 0.4em;
    flex-wrap: wrap;
    font-weight: 600;
  }
  .sc dd {
    margin: 0;
    color: var(--fg-muted);
  }
  .sc dd :global(a),
  .prose :global(a) {
    color: var(--accent);
    text-decoration: underline;
    text-decoration-color: color-mix(in oklab, var(--accent) 45%, transparent);
    text-underline-offset: 2px;
  }
  .sc dd :global(a:hover),
  .prose :global(a:hover) {
    text-decoration-color: var(--accent);
  }
  .sc dd :global(a code),
  .prose :global(a code) {
    color: inherit;
  }
  .clauses {
    margin-top: 0.2rem;
    font-size: 0.78rem;
    color: var(--fg-faint);
  }
  .clauses code {
    font-size: 0.85em;
    color: var(--fg-muted);
  }
  .refs {
    margin-top: 1rem;
    padding-top: 0.75rem;
    border-top: 1px solid var(--border);
    font-size: 0.8rem;
    color: var(--fg-muted);
  }
  .refs summary {
    cursor: pointer;
    font-weight: 600;
    color: var(--fg);
    user-select: none;
  }
  .refs summary:hover {
    color: var(--accent);
  }
  .refs ol {
    margin: 0.55rem 0 0;
    padding-left: 1.4em;
    display: grid;
    gap: 0.22rem;
    line-height: 1.45;
  }
  .refs li {
    overflow-wrap: anywhere;
  }
  .ref-host {
    margin-left: 0.4em;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg-faint);
  }
  .sym {
    font-family: var(--font-mono);
    padding: 0.05em 0.35em;
    border-radius: 5px;
  }
  .sym.lv1 {
    background: color-mix(in oklab, var(--accent) 18%, transparent);
  }
  .sym.lv2 {
    background: color-mix(in oklab, var(--accent) 42%, transparent);
  }
  .sc-how {
    font-weight: 400;
    color: var(--fg-muted);
  }
  .tag {
    font-size: 0.68rem;
    font-weight: 600;
    color: var(--accent);
    border: 1px solid var(--accent);
    border-radius: 999px;
    padding: 0 0.5em;
  }
  .detail h4 {
    margin: 1.1rem 0 0.3rem;
    font-size: 0.95rem;
  }
  .prose {
    font-size: 0.88rem;
    color: var(--fg-muted);
    line-height: 1.6;
  }
  .prose :global(p) {
    margin: 0 0 0.6rem;
  }
  .prose :global(ul),
  .prose :global(ol) {
    margin: 0 0 0.6rem;
    padding-left: 1.2em;
  }
  .prose :global(strong) {
    color: var(--fg);
  }
  .prose :global(code) {
    font-size: 0.9em;
  }

  /* ---- tooltip ---- */
  .tip {
    position: fixed;
    z-index: 50;
    max-width: 22rem;
    padding: 0.5rem 0.7rem;
    border: 1px solid var(--border-strong);
    border-radius: 10px;
    background: var(--bg-elev);
    box-shadow: var(--shadow-lift);
    font-size: 0.78rem;
    line-height: 1.45;
    color: var(--fg-muted);
    pointer-events: none;
  }
  .tip-title {
    font-weight: 600;
    color: var(--fg);
    margin-bottom: 0.2rem;
  }
  .tip-body :global(b) {
    color: var(--fg);
  }
  .tip-body :global(.tip-clauses) {
    display: flex;
    flex-direction: column;
    gap: 0.15rem;
    margin-top: 0.25rem;
  }
  .tip-body :global(.tip-clause) {
    display: flex;
    gap: 0.45em;
    align-items: baseline;
  }
  .tip-body :global(i.cd) {
    flex: none;
    width: 0.6em;
    height: 0.6em;
    border-radius: 50%;
    border: 1.5px solid var(--fg-faint);
    transform: translateY(0.05em);
  }
  .tip-body :global(i.cd.met) {
    background: var(--accent);
    border-color: var(--accent);
  }
  .tip-body :global(i.cd.half) {
    border-color: var(--accent);
    background: linear-gradient(90deg, var(--accent) 50%, transparent 50%);
  }
  .tip-body :global(i.cd.open) {
    border-style: dashed;
  }
  .tip-body :global(i.cd.na) {
    border-style: dotted;
  }
  .tip-body :global(i.cd.head) {
    border-color: var(--fg-muted);
    width: 0.45em;
    height: 0.45em;
  }
  .tip-body :global(.tip-why) {
    margin-top: 0.3rem;
    color: var(--fg-faint);
    font-style: italic;
  }

  /* ---- pareto sort ---- */
  .fr {
    font-size: 0.62rem;
    color: var(--accent);
    border: 1px solid color-mix(in oklab, var(--accent) 45%, transparent);
    border-radius: 999px;
    padding: 0 0.45em;
    white-space: nowrap;
  }

  @media (hover: none) {
    .tip { display: none; }
  }
  @media (max-width: 680px) {
    .toolbar { gap: 0.35rem 0.6rem; margin-bottom: 0.45rem; font-size: 0.78rem; }
    .toolbar input[type='search'] { width: 7.5rem; }
    .wiki-links { margin-left: 0; font-size: 0.76rem; }
    .hint { font-size: 0.74rem; }
    .matrix-wrap { scroll-padding-left: 8rem; max-height: clamp(19rem, 54vh, 30rem); }
    .matrix { min-width: 38rem; }
    th.name { width: 8rem; }
    .namecell { flex-wrap: wrap; gap: 0.2rem; }
    .rowname { flex-wrap: wrap; }
    .rowbtn { min-height: 40px; overflow-wrap: anywhere; }
    .self { font-size: 0.64rem; overflow-wrap: anywhere; }
    .jump { min-height: 40px; }
    .sc { grid-template-columns: 1fr; gap: 0.35rem; padding-block: 0.6rem; }
    .sc:not(:first-child) { border-top: 1px solid var(--border); }
  }
  @media (max-width: 960px) {
    .top {
      grid-template-columns: minmax(0, 1fr);
    }
    .right {
      position: static;
      max-width: 26rem;
      margin: 0 auto;
    }
  }
  /* the simple reading style keeps the table (it is the chart's table view)
     and drops the radar */
  :global(:root[data-style='simple']) .right {
    display: none;
  }
  :global(:root[data-style='simple']) .top {
    grid-template-columns: minmax(0, 1fr);
  }
</style>
