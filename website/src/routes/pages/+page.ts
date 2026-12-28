import { base } from '$app/paths'

// static/repo/pages.json (from scripts/link-pages.mts) and static/docs/docs.json (from scripts/build-pdfs.mts)
export async function load({ fetch }) {
  const [pagesRes, docsRes] = await Promise.all([
    fetch(`${base}/repo/pages.json`),
    fetch(`${base}/docs/docs.json`)
  ])
  const pages: { path: string; title: string }[] = await pagesRes.json()
  const docs: { path: string; source: string; title: string }[] = docsRes.ok ? await docsRes.json() : []
  return { pages, docs }
}
