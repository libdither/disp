import { loadWikiIndex } from '$lib/langs/wiki.server'
import type { PageServerLoad } from './$types'

export const prerender = true

export const load: PageServerLoad = () => loadWikiIndex()
