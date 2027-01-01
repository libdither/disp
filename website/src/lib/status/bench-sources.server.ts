/// Vite plugin serving per-language local benchmark implementation sources at
/// `/bench-sources/<langId>.json` in dev and emitting static JSON chunks at build time.
import { existsSync, readFileSync, readdirSync, realpathSync } from 'node:fs'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import type { Plugin } from 'vite'

const BASE_PATH = (process.env.BASE_PATH ?? '').replace(/\/$/, '')
const PREFIX = `${BASE_PATH}/bench-sources/`

const APPROVED_SOURCE_ROOTS = ['bench/suite/impls', 'bench/clbg', 'lib/bench'] as const

const LEGACY_PATH_MAP: Record<string, string> = {
  'bench/helloworld.disp': 'lib/bench/helloworld.disp',
}

function findRepoRoot(): string {
  const starts = [dirname(fileURLToPath(import.meta.url)), process.cwd()]
  for (const start of starts) {
    let cur = resolve(start)
    for (let i = 0; i < 8; i++) {
      if (existsSync(join(cur, 'bench', 'suite', 'impls')) && existsSync(join(cur, 'website'))) return cur
      const parent = dirname(cur)
      if (parent === cur) break
      cur = parent
    }
  }
  return resolve(dirname(fileURLToPath(import.meta.url)), '..', '..', '..', '..')
}

function collectSourcesByLang(repoRoot: string): Map<string, Set<string>> {
  const byLang = new Map<string, Set<string>>()
  const statusDir = join(repoRoot, 'website', 'src', 'lib', 'status')
  const add = (langId: string, sourceFile: unknown) => {
    if (typeof sourceFile !== 'string' || !sourceFile) return
    const set = byLang.get(langId) ?? new Set<string>()
    set.add(sourceFile)
    byLang.set(langId, set)
  }

  const variantsDir = join(statusDir, 'variants')
  if (existsSync(variantsDir)) {
    for (const file of readdirSync(variantsDir)) {
      if (!file.endsWith('.json')) continue
      try {
        const parsed = JSON.parse(readFileSync(join(variantsDir, file), 'utf8')) as {
          byBenchmark?: Record<string, { langId?: string; sourceFile?: string }[]>
        }
        for (const rows of Object.values(parsed.byBenchmark ?? {})) {
          for (const row of rows) {
            if (row.langId && row.sourceFile) add(row.langId, row.sourceFile)
          }
        }
      } catch {
        /* ignore malformed optional file */
      }
    }
  }

  const frontierPath = join(statusDir, 'frontier-details.json')
  if (existsSync(frontierPath)) {
    try {
      const parsed = JSON.parse(readFileSync(frontierPath, 'utf8')) as {
        byLang?: Record<string, { picks?: { sourceFile?: string }[] }>
      }
      for (const [langId, entry] of Object.entries(parsed.byLang ?? {})) {
        for (const p of entry.picks ?? []) {
          if (p.sourceFile) add(langId, p.sourceFile)
        }
      }
    } catch {
      /* ignore */
    }
  }

  return byLang
}

export function resolveSafeRepoFile(repoRoot: string, relPath: string): string | null {
  if (!relPath || relPath.startsWith('/') || relPath.includes('\0')) return null
  const mapped = LEGACY_PATH_MAP[relPath] ?? relPath
  let realRoot: string
  try {
    realRoot = realpathSync(repoRoot)
  } catch {
    return null
  }
  const abs = resolve(realRoot, mapped)
  if (!existsSync(abs)) return null
  let realFile: string
  try {
    realFile = realpathSync(abs)
  } catch {
    return null
  }
  for (const sub of APPROVED_SOURCE_ROOTS) {
    const allowedAbs = join(realRoot, sub)
    if (!existsSync(allowedAbs)) continue
    let realAllowed: string
    try {
      realAllowed = realpathSync(allowedAbs)
    } catch {
      continue
    }
    if (realFile === realAllowed || realFile.startsWith(realAllowed + '/')) {
      return realFile
    }
  }
  return null
}

function buildLangBundle(repoRoot: string, files: Set<string>): Record<string, string> {
  const out: Record<string, string> = {}
  for (const rel of [...files].sort()) {
    const abs = resolveSafeRepoFile(repoRoot, rel)
    if (!abs) continue
    try {
      out[rel] = readFileSync(abs, 'utf8')
    } catch {
      /* skip unreadable */
    }
  }
  return out
}

export function benchSources(): Plugin {
  const repoRoot = findRepoRoot()
  let indexCache: Map<string, Set<string>> | null = null
  const getIndex = () => (indexCache ??= collectSourcesByLang(repoRoot))

  return {
    name: 'bench-sources',
    configureServer(server) {
      server.middlewares.use((req, res, next) => {
        const rawUrl = (req.url ?? '').split('?')[0] ?? ''
        let matchPrefix = ''
        if (rawUrl.startsWith(PREFIX)) matchPrefix = PREFIX
        else if (rawUrl.startsWith('/bench-sources/')) matchPrefix = '/bench-sources/'
        if (!matchPrefix || !rawUrl.endsWith('.json')) return next()

        const langId = decodeURIComponent(rawUrl.slice(matchPrefix.length, -'.json'.length))
        if (!/^[a-z0-9-]+$/i.test(langId)) return next()

        const files = getIndex().get(langId)
        if (!files) {
          res.statusCode = 404
          res.end('Not found')
          return
        }
        const payload = JSON.stringify(buildLangBundle(repoRoot, files))
        res.setHeader('Content-Type', 'application/json; charset=utf-8')
        res.setHeader('Cache-Control', 'no-cache')
        res.end(payload)
      })
    },
    generateBundle() {
      const idx = collectSourcesByLang(repoRoot)
      for (const [langId, files] of idx.entries()) {
        if (!/^[a-z0-9-]+$/i.test(langId)) continue
        const bundle = buildLangBundle(repoRoot, files)
        if (Object.keys(bundle).length === 0) continue
        this.emitFile({
          type: 'asset',
          fileName: `bench-sources/${langId}.json`,
          source: JSON.stringify(bundle),
        })
      }
    },
  }
}
