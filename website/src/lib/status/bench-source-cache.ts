/// Pure cache and single-attempt prefetch controller for per-language benchmark source bundles.
export interface SourceCacheRequest {
  langId: string
  variant: string
  sourceFile?: string
  codeUrl?: string
}

export interface CachedSourceResult<TFile = unknown> {
  filename: string
  code: string
  files?: TFile[]
  error?: string
  retryable?: boolean
}

export function sourceCacheKey(opts: SourceCacheRequest): string {
  return `${opts.langId}|${opts.sourceFile ?? ''}|${opts.codeUrl ?? ''}|${opts.variant}`
}

export function createSourceBundleCache<TFile = unknown>(
  fetchBundle: (langId: string) => Promise<Record<string, string> | null>,
) {
  const bundlePromises = new Map<string, Promise<Record<string, string> | null>>()
  const bundleData = new Map<string, Record<string, string>>()
  const attemptedPrefetch = new Set<string>()
  const resolved = new Map<string, CachedSourceResult<TFile>>()

  async function loadBundle(langId: string): Promise<Record<string, string> | null> {
    const key = langId.trim()
    if (!key) return null
    const existing = bundlePromises.get(key)
    if (existing) return existing
    const promise = (async () => {
      try {
        const data = await fetchBundle(key)
        if (!data) {
          bundlePromises.delete(key)
          return null
        }
        bundleData.set(key, data)
        return data
      } catch {
        bundlePromises.delete(key)
        return null
      }
    })()
    bundlePromises.set(key, promise)
    return promise
  }

  /// Attempt at most one silent prefetch per language so offline hover never loops;
  /// explicit `loadBundle` calls still retry after a failed fetch.
  function prefetchBundle(langId: string): void {
    const key = langId.trim()
    if (!key || key === 'disp-ideal') return
    if (attemptedPrefetch.has(key) || bundleData.has(key) || bundlePromises.has(key)) return
    attemptedPrefetch.add(key)
    void loadBundle(key)
  }

  /// Synchronous cache read so modals can render already-prefetched code on frame 0 without a loading flash.
  function peekSource(opts: SourceCacheRequest): CachedSourceResult<TFile> | null {
    const key = sourceCacheKey(opts)
    const hit = resolved.get(key)
    if (hit) return hit
    if (opts.sourceFile) {
      const bundle = bundleData.get(opts.langId.trim())
      const localCode = bundle?.[opts.sourceFile]
      if (localCode != null) {
        const res: CachedSourceResult<TFile> = { filename: opts.sourceFile, code: localCode }
        resolved.set(key, res)
        return res
      }
    }
    return null
  }

  function setResolved(opts: SourceCacheRequest, res: CachedSourceResult<TFile>): void {
    resolved.set(sourceCacheKey(opts), res)
  }

  return { loadBundle, prefetchBundle, peekSource, setResolved }
}
