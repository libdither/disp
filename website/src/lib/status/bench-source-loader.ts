/// Client-side lazy loader for benchmark implementation source code (local suite JSON bundles + GitHub/CLBG fallbacks).
import { base } from '$app/paths'

export interface RepoFile {
  name: string
  path: string
  downloadUrl: string
}

export interface LoadedSource {
  filename: string
  code: string
  files?: RepoFile[]
  error?: string
  retryable?: boolean
}

const CODE_EXT_RE = /\.(rs|c|cc|cpp|cxx|h|hpp|go|zig|nim|py|js|mjs|ts|java|kt|cs|fs|hs|ml|rb|ex|exs|erl|cr|dart|swift|jl|php|pl|lua|d|adb|ads|chpl|lisp|rkt|disp|omg|rt|gleam|odin|scm|f90|lean|dfy|sml|bl)$/i
const ENTRY_NAME_RE = /(main|server|app|index|program|handler|benchmark|http|web)/i

const langBundleCache = new Map<string, Promise<Record<string, string> | null>>()
const langBundleDataCache = new Map<string, Record<string, string>>()
const attemptedPrefetchLangs = new Set<string>()
const resolvedCache = new Map<string, LoadedSource>()
const rawFileCache = new Map<string, string>()

function sourceCacheKey(opts: {
  langId: string
  variant: string
  sourceFile?: string
  codeUrl?: string
}): string {
  return `${opts.langId}|${opts.sourceFile ?? ''}|${opts.codeUrl ?? ''}|${opts.variant}`
}

export async function fetchRawText(url: string): Promise<string> {
  const cached = rawFileCache.get(url)
  if (cached != null) return cached
  const res = await fetch(url)
  if (!res.ok) throw new Error(`HTTP ${res.status}`)
  const txt = await res.text()
  rawFileCache.set(url, txt)
  return txt
}

async function loadLangBundle(langId: string): Promise<Record<string, string> | null> {
  const key = langId.trim()
  if (!key) return null
  const existing = langBundleCache.get(key)
  if (existing) return existing
  const promise = (async () => {
    try {
      const res = await fetch(`${base}/bench-sources/${encodeURIComponent(key)}.json`)
      if (!res.ok) {
        langBundleCache.delete(key)
        return null
      }
      const data = (await res.json()) as Record<string, string>
      langBundleDataCache.set(key, data)
      return data
    } catch {
      langBundleCache.delete(key)
      return null
    }
  })()
  langBundleCache.set(key, promise)
  return promise
}

/// Silently warm a language's local source bundle on hover/pointerdown so clicking a dot renders code immediately.
/// Attempts at most once per language on silent prefetch so offline hover never loops; explicit clicks still retry via `loadBenchmarkSource`.
export function prefetchLangBundle(langId: string): void {
  const key = langId.trim()
  if (!key || key === 'disp-ideal') return
  if (attemptedPrefetchLangs.has(key) || langBundleDataCache.has(key) || langBundleCache.has(key)) return
  attemptedPrefetchLangs.add(key)
  void loadLangBundle(key)
}

/// Synchronous cache read so DotInspectorModal renders already-prefetched code on frame 0 without a loading flash.
export function peekBenchmarkSource(opts: {
  langId: string
  variant: string
  sourceFile?: string
  codeUrl?: string
}): LoadedSource | null {
  const key = sourceCacheKey(opts)
  const hit = resolvedCache.get(key)
  if (hit) return hit
  if (opts.sourceFile) {
    const bundle = langBundleDataCache.get(opts.langId.trim())
    const localCode = bundle?.[opts.sourceFile]
    if (localCode != null) {
      const res: LoadedSource = { filename: opts.sourceFile, code: localCode }
      resolvedCache.set(key, res)
      return res
    }
  }
  return null
}

async function listGitHubFiles(apiUrl: string, depth = 0): Promise<RepoFile[]> {
  const res = await fetch(apiUrl, { headers: { Accept: 'application/vnd.github.v3+json' } })
  if (!res.ok) throw new Error(`GitHub API ${res.status}`)
  const items = (await res.json()) as { type: string; name: string; path: string; url: string; download_url?: string }[]
  if (!Array.isArray(items)) return []

  const files: RepoFile[] = []
  const subdirs: { name: string; url: string }[] = []
  for (const it of items) {
    if (it.type === 'file' && it.download_url && CODE_EXT_RE.test(it.name)) {
      files.push({ name: it.name, path: it.path, downloadUrl: it.download_url })
    } else if (it.type === 'dir' && depth < 1 && /^(src|app|lib|cmd|source|handlers|Controllers|Sources)$/i.test(it.name)) {
      subdirs.push({ name: it.name, url: it.url })
    }
  }
  if (files.length < 3 && subdirs.length > 0) {
    for (const sd of subdirs.slice(0, 2)) {
      try {
        const nested = await listGitHubFiles(sd.url, depth + 1)
        files.push(...nested)
      } catch {
        /* ignore nested lookup failure */
      }
    }
  }
  return files.sort((a, b) => {
    const ae = ENTRY_NAME_RE.test(a.name) ? 0 : 1
    const be = ENTRY_NAME_RE.test(b.name) ? 0 : 1
    return ae - be || a.name.localeCompare(b.name)
  })
}

export async function loadBenchmarkSource(opts: {
  langId: string
  variant: string
  sourceFile?: string
  codeUrl?: string
}): Promise<LoadedSource> {
  const key = sourceCacheKey(opts)
  const hit = peekBenchmarkSource(opts)
  if (hit) return hit

  try {
    // 1. Per-language static/dev local benchmark bundle (`bench/suite/impls/...` + `lib/bench/...`)
    if (opts.sourceFile) {
      const bundle = await loadLangBundle(opts.langId)
      const localCode = bundle?.[opts.sourceFile]
      if (localCode != null) {
        const res: LoadedSource = { filename: opts.sourceFile, code: localCode }
        resolvedCache.set(key, res)
        return res
      }
      // Fallback to inline Vite raw Disp imports
      const mod = await import('$lib/status/disp-bench-sources')
      const dispCode = mod.DISP_BENCH_SOURCES[opts.sourceFile]
      if (dispCode != null) {
        const res: LoadedSource = { filename: opts.sourceFile, code: dispCode }
        resolvedCache.set(key, res)
        return res
      }
    }

    const url = opts.codeUrl ?? ''
    if (!url) {
      return { filename: opts.variant, code: '', error: 'No public source URL available for this entry.', retryable: false }
    }

    // 2. Debian Benchmarks Game HTML page
    if (url.includes('benchmarksgame-team.pages.debian.net')) {
      const html = await fetchRawText(url)
      const doc = new DOMParser().parseFromString(html, 'text/html')
      const pre = doc.querySelector('pre')
      const code = (pre?.textContent ?? '').replace(/^\uFEFF?\s*\n/, '')
      if (!code.trim()) throw new Error('Could not find source block in CLBG page')
      const res: LoadedSource = { filename: url.split('/').pop() ?? opts.variant, code }
      resolvedCache.set(key, res)
      return res
    }

    // 3. Direct GitHub blob -> raw.githubusercontent.com
    const blobMatch = url.match(/^https:\/\/github\.com\/([^/]+)\/([^/]+)\/blob\/([^/]+)\/(.+)$/)
    if (blobMatch) {
      const rawUrl = `https://raw.githubusercontent.com/${blobMatch[1]}/${blobMatch[2]}/${blobMatch[3]}/${blobMatch[4]}`
      const code = await fetchRawText(rawUrl)
      const res: LoadedSource = { filename: blobMatch[4]!, code }
      resolvedCache.set(key, res)
      return res
    }

    // 4. GitHub directory tree (TechEmpower FrameworkBenchmarks)
    const treeMatch = url.match(/^https:\/\/github\.com\/([^/]+)\/([^/]+)\/tree\/([^/]+)\/(.+)$/)
    if (treeMatch) {
      const apiUrl = `https://api.github.com/repos/${treeMatch[1]}/${treeMatch[2]}/contents/${treeMatch[4]}?ref=${treeMatch[3]}`
      const files = await listGitHubFiles(apiUrl)
      if (files.length === 0) {
        return { filename: opts.variant, code: '', error: 'Framework directory contains nested sources — open on GitHub to browse.', retryable: false }
      }
      const first = files[0]!
      const code = await fetchRawText(first.downloadUrl)
      const res: LoadedSource = { filename: first.name, code, files }
      resolvedCache.set(key, res)
      return res
    }

    return { filename: opts.variant, code: '', error: 'External reference (PDF / non-source URL) — open directly below.', retryable: false }
  } catch (err) {
    const msg = err instanceof Error ? err.message : String(err)
    return {
      filename: opts.variant,
      code: '',
      error: `Couldn’t fetch source inline (${msg}). Open the original source page instead.`,
      retryable: true,
    }
  }
}
