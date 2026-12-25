// Build-time / server-side compiler for hosted Wikipedia-style articles under
// `/compare/[slug]` and the `/compare/wiki` index. Kept out of `virtual:awesome-langs`
// so the main comparison matrix stays lean while each article route only ships its own HTML.
import { existsSync, readFileSync } from 'node:fs'
import { join } from 'node:path'
import { Marked } from 'marked'
import { findSurveyDir, loadLangs, resolveSurveyHref } from './loader.server.ts'
import {
  AXIS_IDS,
  type Axis,
  type AxisId,
  type DriftRepo,
  type Lang,
  type Score,
  type WikiArticle,
  type WikiFootnote,
  type WikiIndexEntry,
  type WikiPeer,
  type WikiTocItem
} from './types.ts'

const DIR = findSurveyDir()
const GH = 'https://github.com/libdither/disp/blob/main/research/awesome-langs/'
const GH_ROOT = 'https://github.com/libdither/disp/blob/main/'
const BASE_PATH = process.env.BASE_PATH ?? ''

const escHtml = (s: string) =>
  s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;')

function slugifyHeading(text: string, seen: Map<string, number>): string {
  const base =
    text
      .replace(/<[^>]+>/g, '')
      .replace(/&[a-z#0-9]+;/gi, '')
      .toLowerCase()
      .replace(/[^a-z0-9]+/g, '-')
      .replace(/^-+|-+$/g, '') || 'section'
  const n = seen.get(base) ?? 0
  seen.set(base, n + 1)
  return n === 0 ? base : `${base}-${n + 1}`
}

function citationHost(url: string): string {
  try {
    const u = new URL(url)
    const host = u.hostname.replace(/^www\./, '')
    if (host === 'github.com') {
      const parts = u.pathname.split('/').filter(Boolean)
      if (parts.length >= 2) return `${parts[0]}/${parts[1]}`
    }
    return host
  } catch {
    return ''
  }
}

function citationCommit(url: string): string | undefined {
  const m = url.match(/github\.com\/[^/\s]+\/[^/\s]+\/(?:blob|tree|commit)\/([0-9a-f]{7,40})\b/)
  return m?.[1].slice(0, 12)
}

function stripTags(html: string): string {
  return html
    .replace(/<[^>]+>/g, '')
    .replace(/&amp;/g, '&')
    .replace(/&lt;/g, '<')
    .replace(/&gt;/g, '>')
    .replace(/&quot;/g, '"')
    .replace(/&#39;/g, "'")
    .replace(/\s+/g, ' ')
    .trim()
}

/// Convert bare backticked write-up names like `` `velvet-loom-wybecoder.md` ``
/// and standalone `GOALS.md` / `FOUNDATIONS.md` references into clickable links
/// (skipping fenced code blocks and existing markdown link targets).
function enrichWikiLinks(markdown: string, knownSlugs: Set<string>, slugNames: Map<string, string>): string {
  const parts = markdown.split(/(```[\s\S]*?```)/g)
  return parts
    .map((part, idx) => {
      if (idx % 2 === 1) return part // inside fenced code block
      return part
        .replace(/(?<!\[)`([a-z0-9-]+)\.md`(?!\])/g, (full, slug: string) => {
          if (!knownSlugs.has(slug)) return full
          const name = slugNames.get(slug) ?? `${slug}.md`
          return `[${name}](${slug}.md)`
        })
        .replace(/(?<!\[)`(GOALS|FOUNDATIONS)\.md`(?!\])/g, (_full, doc: string) => {
          return `[\`${doc}.md\`](${GH_ROOT}${doc}.md)`
        })
    })
    .join('')
}

/// Render markdown with numbered Wikipedia-style `[1]` footnote superscripts,
/// heading anchor IDs for the TOC, internal `/compare/<slug>` link rewriting,
/// and styled fenced code blocks.
function createWikiRenderer(
  refs: WikiFootnote[],
  refByUrl: Map<string, WikiFootnote>,
  toc: WikiTocItem[],
  headingSeen: Map<string, number>
) {
  function registerCite(url: string, label: string): { num: number; backId: string } {
    let entry = refByUrl.get(url)
    if (!entry) {
      entry = {
        num: refs.length + 1,
        label: label || url,
        url,
        host: citationHost(url),
        commit: citationCommit(url),
        backIds: []
      }
      refs.push(entry)
      refByUrl.set(url, entry)
    }
    const letterIdx = entry.backIds.length
    const suffix = letterIdx < 26 ? String.fromCharCode(97 + letterIdx) : String(letterIdx + 1)
    const backId = `cite-ref-${entry.num}-${suffix}`
    entry.backIds.push(backId)
    return { num: entry.num, backId }
  }

  return new Marked({
    renderer: {
      heading({ tokens, depth }) {
        const inner = this.parser.parseInline(tokens)
        const plain = stripTags(inner)
        const id = slugifyHeading(plain, headingSeen)
        if (depth === 2 || depth === 3) {
          toc.push({ id, text: plain, level: depth })
        }
        return `<h${depth} id="${id}">${inner}<a class="h-anchor" href="#${id}" aria-label="Link to ${escHtml(plain)}">#</a></h${depth}>\n`
      },
      link({ href, title, tokens }) {
        const text = this.parser.parseInline(tokens)
        const { url, external } = resolveSurveyHref(href)
        const t = title ? ` title="${escHtml(title)}"` : ''
        if (!external) {
          return `<a class="wiki-link" href="${url}"${t}>${text}</a>`
        }
        // Skip appending footnote badges to disp's own repo doc links (GOALS/FOUNDATIONS)
        const isSelfDoc = url.startsWith(GH_ROOT) || url.startsWith(GH)
        const base = `<a href="${url}"${t} target="_blank" rel="noopener">${text}</a>`
        if (isSelfDoc) return base
        const { num, backId } = registerCite(url, stripTags(text))
        return `${base}<sup class="cite" id="${backId}"><a href="#ref-${num}" title="Jump to reference [${num}]">[${num}]</a></sup>`
      },
      code({ text, lang }) {
        const cleanLang = (lang ?? '').trim().split(/\s+/)[0]
        const badge = cleanLang ? `<span class="code-lang">${escHtml(cleanLang)}</span>` : ''
        return `<div class="code-wrap">${badge}<pre><code${cleanLang ? ` class="lang-${escHtml(cleanLang)}"` : ''}>${escHtml(text)}</code></pre></div>\n`
      }
    }
  })
}

function loadDriftMap(): { checkedAt?: string; bySlug: Map<string, DriftRepo[]> } {
  const path = join(DIR, '_DRIFT.json')
  const bySlug = new Map<string, DriftRepo[]>()
  if (!existsSync(path)) return { bySlug }
  try {
    const raw = JSON.parse(readFileSync(path, 'utf-8')) as {
      checked_at?: string
      repos?: Array<{
        slug: string
        repo: string
        verified_date?: string
        pushed_at?: string
        commits_since_verified?: number | null
        drift_days?: number | null
        latest_release?: string | null
        latest_release_date?: string | null
        stars?: number | null
        archived?: boolean
        error?: string | null
      }>
    }
    for (const r of raw.repos ?? []) {
      if (r.error) continue
      const list = bySlug.get(r.slug) ?? []
      list.push({
        repo: r.repo,
        verifiedDate: r.verified_date,
        pushedAt: r.pushed_at,
        commitsSince: r.commits_since_verified ?? null,
        driftDays: r.drift_days ?? null,
        latestRelease: r.latest_release,
        latestReleaseDate: r.latest_release_date,
        stars: r.stars,
        archived: r.archived
      })
      bySlug.set(r.slug, list)
    }
    return { checkedAt: raw.checked_at, bySlug }
  } catch {
    return { bySlug }
  }
}

const scoreVal = (s: Score) => s.pct ?? (s.level == null ? 0 : s.level * 50)
const avgScore = (scores: Record<AxisId, Score>) =>
  Math.round(AXIS_IDS.reduce((sum, id) => sum + scoreVal(scores[id]), 0) / AXIS_IDS.length)

function computeFrontierLayers(langs: Lang[]): Map<string, number> {
  const scored = langs.filter((l) => l.scored)
  const vec = (l: Lang) => AXIS_IDS.map((id) => scoreVal(l.scores[id]))
  const dominates = (a: number[], b: number[]) => a.every((v, i) => v >= b[i]) && a.some((v, i) => v > b[i])
  const out = new Map<string, number>()
  let pool = scored.map((l) => ({ slug: l.slug, v: vec(l) }))
  for (let layer = 0; pool.length; layer++) {
    const front = pool.filter((p) => !pool.some((q) => q !== p && dominates(q.v, p.v)))
    for (const p of front) out.set(p.slug, layer)
    pool = pool.filter((p) => !out.has(p.slug))
  }
  return out
}

function findRelatedPeers(lang: Lang, all: Lang[], layers: Map<string, number>, axes: Axis[]): WikiPeer[] {
  if (!lang.scored) return []
  const myVec = AXIS_IDS.map((id) => scoreVal(lang.scores[id]))
  return all
    .filter((o) => o.scored && o.slug !== lang.slug)
    .map((o) => {
      const ov = AXIS_IDS.map((id) => scoreVal(o.scores[id]))
      const dist = myVec.reduce((sum, v, i) => sum + Math.abs(v - ov[i]), 0)
      // strongest shared axis where both are non-zero
      let bestAx = axes[0]
      let bestMin = -1
      AXIS_IDS.forEach((id, i) => {
        const m = Math.min(myVec[i], ov[i])
        if (m > bestMin) {
          bestMin = m
          bestAx = axes[i]
        }
      })
      return {
        dist,
        peer: {
          slug: o.slug,
          name: o.name,
          average: avgScore(o.scores),
          frontier: layers.get(o.slug) === 0,
          closestOn: bestMin > 0 ? `${bestAx.id} ${bestAx.short}` : 'distinct profile'
        }
      }
    })
    .sort((a, b) => a.dist - b.dist || b.peer.average - a.peer.average)
    .slice(0, 4)
    .map((x) => x.peer)
}

function splitHeaderAndBody(raw: string): {
  title: string
  subtitle?: string
  metaLines: { key: string; rawVal: string }[]
  body: string
} {
  const lines = raw.split('\n')
  let idx = 0
  let heading = ''
  while (idx < lines.length && !lines[idx].startsWith('# ')) idx++
  if (idx < lines.length) {
    heading = lines[idx].slice(2).trim()
    idx++
  }
  const [rawTitle, ...subParts] = heading.split(' — ')
  const title = rawTitle.trim().replace(/\\([*_`])/g, '$1')
  const subtitle = subParts.length ? subParts.join(' — ').trim() : undefined

  const metaLines: { key: string; rawVal: string }[] = []
  while (idx < lines.length) {
    const line = lines[idx]
    if (line.startsWith('## ')) break
    if (!line.trim()) {
      idx++
      continue
    }
    const mm = line.match(/^\*\*([^*]+?):\*\*\s*(.*)$/)
    if (mm) {
      let val = mm[2].trim()
      idx++
      // absorb wrapped continuation lines belonging to the same metadata bullet
      while (idx < lines.length && lines[idx].trim() && !lines[idx].startsWith('**') && !lines[idx].startsWith('## ') && !lines[idx].startsWith('---')) {
        val += ' ' + lines[idx].trim()
        idx++
      }
      metaLines.push({ key: mm[1].trim(), rawVal: val })
    } else {
      break
    }
  }
  const body = lines.slice(idx).join('\n').trim()
  return { title, subtitle, metaLines, body }
}

function splitAroundScorecard(body: string): { before: string; scorecardRaw: string | null; after: string } {
  const m = body.match(/^## Scorecard(?: \(cluster-level\))?\s*$/m)
  if (!m || m.index == null) return { before: body, scorecardRaw: null, after: '' }
  const start = m.index
  const afterHead = start + m[0].length
  const rest = body.slice(afterHead)
  const next = rest.match(/^## /m)
  if (!next || next.index == null) {
    return { before: body.slice(0, start).trim(), scorecardRaw: rest.trim(), after: '' }
  }
  return {
    before: body.slice(0, start).trim(),
    scorecardRaw: rest.slice(0, next.index).trim(),
    after: rest.slice(next.index).trim()
  }
}

export function listWikiSlugs(): string[] {
  const data = loadLangs()
  const slugs = new Set<string>(data.langs.map((l) => l.slug))
  slugs.add('graveyard')
  slugs.add('rubric')
  return [...slugs]
}

export function loadWikiArticle(slug: string): WikiArticle | null {
  const data = loadLangs()
  const layers = computeFrontierLayers(data.langs)
  const knownSlugs = new Set(listWikiSlugs())
  const slugNames = new Map<string, string>(data.langs.map((l) => [l.slug, l.name]))
  slugNames.set('graveyard', 'Graveyard')
  slugNames.set('rubric', 'Comparison Rubric')

  const file = slug === 'rubric' ? '_AXES.md' : `${slug}.md`
  const fullPath = join(DIR, file)
  if (!existsSync(fullPath)) return null

  const raw = readFileSync(fullPath, 'utf-8')
  const { title, subtitle, metaLines, body } = splitHeaderAndBody(raw)
  const lang = data.langs.find((l) => l.slug === slug)
  const kind: WikiArticle['kind'] = slug === 'rubric' ? 'rubric' : slug === 'graveyard' ? 'graveyard' : 'lang'

  const refs: WikiFootnote[] = []
  const refByUrl = new Map<string, WikiFootnote>()
  const toc: WikiTocItem[] = []
  const headingSeen = new Map<string, number>()
  const wikiMd = createWikiRenderer(refs, refByUrl, toc, headingSeen)

  // Render header metadata (without cluttering with footnote superscripts, using plain linkifier)
  const metaMd = new Marked({
    renderer: {
      link({ href, title: t, tokens }) {
        const text = this.parser.parseInline(tokens)
        const { url, external } = resolveSurveyHref(href)
        const ta = t ? ` title="${escHtml(t)}"` : ''
        return `<a href="${url}"${ta}${external ? ' target="_blank" rel="noopener"' : ''}>${text}</a>`
      }
    }
  })
  const renderedMeta = metaLines.map((m) => ({
    key: m.key,
    html: metaMd.parseInline(m.rawVal, { async: false })
  }))

  let leadHtml = ''
  let afterHtml = ''
  let scorecard: Record<AxisId, Score> | undefined

  if (kind === 'lang' && lang) {
    const { before, scorecardRaw, after } = splitAroundScorecard(body)
    leadHtml = wikiMd.parse(enrichWikiLinks(before, knownSlugs, slugNames), { async: false })

    // Insert Scorecard into TOC at its real position and re-render its notes/whys through wikiMd
    // so scorecard citations get numbered `[1]` footnotes right in reading order!
    if (scorecardRaw) {
      toc.push({ id: 'scorecard', text: 'Scorecard', level: 2 })
      headingSeen.set('scorecard', 1)
      const sc = {} as Record<AxisId, Score>
      const scLines = scorecardRaw.split('\n')
      const rawByAxis = new Map<AxisId, { note: string; why: string }>()
      for (const line of scLines) {
        const m = line.match(/^\| (G[1-5]) /)
        if (!m) continue
        const rowCells = line.split('|').slice(1, -1).map((c) => c.trim())
        const [, , note = '', clauses = ''] = rowCells
        const cm = clauses.match(/^(.*?) — (?![—·])(.*)$/s)
        rawByAxis.set(m[1] as AxisId, { note, why: cm ? cm[2] : '' })
      }
      for (const id of AXIS_IDS) {
        const orig = lang.scores[id]
        const rawCell = rawByAxis.get(id)
        sc[id] = {
          ...orig,
          noteHtml: rawCell?.note
            ? wikiMd.parseInline(enrichWikiLinks(rawCell.note, knownSlugs, slugNames), { async: false })
            : orig.noteHtml,
          whyHtml: rawCell?.why
            ? wikiMd.parseInline(enrichWikiLinks(rawCell.why, knownSlugs, slugNames), { async: false })
            : orig.whyHtml
        }
      }
      scorecard = sc
    }

    afterHtml = after
      ? wikiMd.parse(enrichWikiLinks(after, knownSlugs, slugNames), { async: false })
      : ''
  } else {
    leadHtml = wikiMd.parse(enrichWikiLinks(body, knownSlugs, slugNames), { async: false })
  }

  const { checkedAt, bySlug } = loadDriftMap()
  const drift = bySlug.get(slug)
  const related = lang ? findRelatedPeers(lang, data.langs, layers, data.axes) : []

  if (refs.length) toc.push({ id: 'references', text: `References (${refs.length})`, level: 2 })
  if (related.length) toc.push({ id: 'related', text: 'Related languages', level: 2 })

  return {
    slug,
    kind,
    title: slug === 'rubric' ? 'Comparison Rubric (G1–G5)' : lang?.name ?? title,
    subtitle: lang?.author ?? subtitle,
    sourceUrl: GH + file,
    metaLines: renderedMeta,
    lang,
    average: lang?.scored ? avgScore(lang.scores) : undefined,
    frontierLayer: lang?.scored ? layers.get(lang.slug) : undefined,
    toc,
    leadHtml,
    scorecard,
    afterHtml,
    references: refs,
    related,
    driftCheckedAt: checkedAt,
    drift
  }
}

export function loadWikiIndex(): {
  surveyed: string
  checkedAt?: string
  axes: Axis[]
  entries: WikiIndexEntry[]
} {
  const data = loadLangs()
  const layers = computeFrontierLayers(data.langs)
  const { checkedAt, bySlug } = loadDriftMap()

  const entries: WikiIndexEntry[] = []

  // Rubric first as a special reference entry
  const rubricPath = join(DIR, '_AXES.md')
  if (existsSync(rubricPath)) {
    const raw = readFileSync(rubricPath, 'utf-8')
    const rubricArt = loadWikiArticle('rubric')
    entries.push({
      slug: 'rubric',
      kind: 'rubric',
      name: 'Comparison Rubric (G1–G5)',
      author: 'disp survey methodology',
      average: null,
      frontier: false,
      refCount: rubricArt?.references.length ?? 0,
      snippet: 'How every project is graded across Substrate, Specification, Trust, Execution, and Search — plus disp in theory and disp today.',
      searchText: `comparison rubric axes g1 g2 g3 g4 g5 grading clauses weights ${raw.slice(0, 2000).toLowerCase()}`
    })
  }

  for (const l of data.langs) {
    const p = join(DIR, `${l.slug}.md`)
    const raw = existsSync(p) ? readFileSync(p, 'utf-8') : ''
    const art = loadWikiArticle(l.slug)
    // Pull first prose paragraph under ## What it is (or closestHtml) as snippet
    const whatMatch = raw.match(/## What (?:it is|they are)\s*\n+([^\n#][^\n]*(?:\n[^\n#][^\n]*)*)/)
    const rawSnippet = whatMatch?.[1] ?? stripTags(l.closestHtml)
    const cleanSnippet = rawSnippet
      .replace(/\[([^\]]+)\]\([^)]+\)/g, '$1')
      .replace(/[*_`]/g, '')
      .replace(/\s+/g, ' ')
      .trim()
    const snippet =
      cleanSnippet.length > 190
        ? cleanSnippet.slice(0, 190).replace(/\s+\S*$/, '').replace(/[,;:\s]+$/, '') + '…'
        : cleanSnippet
    const driftRepos = bySlug.get(l.slug) ?? []
    const maxDrift = driftRepos.reduce<number | null>(
      (m, r) => (r.commitsSince != null ? Math.max(m ?? 0, r.commitsSince) : m),
      null
    )
    entries.push({
      slug: l.slug,
      kind: l.slug === 'graveyard' ? 'graveyard' : 'lang',
      name: l.name,
      author: l.author,
      average: l.scored ? avgScore(l.scores) : null,
      frontier: layers.get(l.slug) === 0,
      scores: l.scored ? l.scores : undefined,
      verifiedDate: l.verifiedDate,
      refCount: art?.references.length ?? l.references.length,
      snippet,
      searchText: `${l.name} ${l.author ?? ''} ${stripTags(l.closestHtml)} ${raw.replace(/https?:\/\/\S+/g, '').slice(0, 4000)}`.toLowerCase(),
      driftCommits: maxDrift
    })
  }

  return {
    surveyed: data.surveyed,
    checkedAt,
    axes: data.axes,
    entries
  }
}

export const wikiHref = (slug: string) => `${BASE_PATH}/compare/${slug}/`
