import { error } from '@sveltejs/kit'
import { loadLangs } from '$lib/langs/loader.server'
import { listWikiSlugs, loadWikiArticle } from '$lib/langs/wiki.server'
import type { EntryGenerator, PageServerLoad } from './$types'

export const prerender = true

export const entries: EntryGenerator = () => listWikiSlugs().map((slug) => ({ slug }))

export const load: PageServerLoad = ({ params }) => {
  const article = loadWikiArticle(params.slug)
  if (!article) throw error(404, `Unknown survey entry: ${params.slug}`)

  const data = loadLangs()
  const jumpList = [
    { slug: 'rubric', name: 'Comparison Rubric (G1–G5)', kind: 'rubric' as const },
    ...data.langs.map((l) => ({
      slug: l.slug,
      name: l.name,
      kind: (l.slug === 'graveyard' ? 'graveyard' : 'lang') as 'lang' | 'graveyard'
    }))
  ]
  const idx = jumpList.findIndex((e) => e.slug === params.slug)
  const prev = idx > 0 ? jumpList[idx - 1] : null
  const next = idx >= 0 && idx < jumpList.length - 1 ? jumpList[idx + 1] : null

  return {
    article,
    axes: data.axes,
    disp: data.disp,
    dispToday: data.dispToday,
    dispCommit: data.dispCommit,
    jumpList,
    prev,
    next
  }
}
