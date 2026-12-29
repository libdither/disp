// Compile tracked Typst documents (*.typ outside archive/ and website/) into
// website/static/docs/<rel>.pdf so the site serves up-to-date rendered PDFs
// instead of linking visitors to raw .typ source files on GitHub.
//
// In CI (or with STRICT_PDFS=1), missing `typst` or any compile error fails
// the build. Locally without `typst`, falls back to any committed sibling .pdf
// with a warning so `npm run dev` stays usable.
import { execFileSync, spawnSync } from 'node:child_process'
import { copyFileSync, existsSync, mkdirSync, readdirSync, readFileSync, rmSync, statSync, writeFileSync } from 'node:fs'
import { dirname, join } from 'node:path'
import { fileURLToPath } from 'node:url'

const root = fileURLToPath(new URL('../..', import.meta.url))
const outDir = fileURLToPath(new URL('../static/docs', import.meta.url))
const force = process.argv.includes('--force')
const strict = process.env.STRICT_PDFS === '1' || process.env.CI === 'true'

const tracked = execFileSync('git', ['ls-files'], { cwd: root, encoding: 'utf8' })
  .split('\n')
  .filter(Boolean)

const sources = tracked
  .filter((f) => f.endsWith('.typ') && !f.startsWith('archive/') && !f.startsWith('website/'))
  .sort()

const typstCheck = spawnSync('typst', ['--version'], { encoding: 'utf8' })
const hasTypst = typstCheck.status === 0

if (!hasTypst && strict) {
  console.error('build-pdfs: `typst` is required in CI / STRICT_PDFS mode but was not found in PATH')
  process.exit(1)
}

const expected = new Set<string>()
const manifest: { path: string; source: string; title: string }[] = []
let compiled = 0
let cached = 0
let copied = 0
let missing = 0

function extractTitle(typPath: string, rel: string): string {
  const srcText = readFileSync(typPath, 'utf8')
  const docTitle = srcText.match(/#set\s+document\([^)]*title\s*:\s*"([^"]+)"/)?.[1]?.trim()
  if (docTitle) return docTitle
  const alignTitle = srcText.match(/#align\(center[^)]*\)\[([^\]]+)\]/)?.[1]?.trim()
  if (alignTitle) return alignTitle
  return rel.split('/').pop()!.replace(/\.typ$/, '')
}

for (const rel of sources) {
  const src = join(root, rel)
  const pdfRel = rel.replace(/\.typ$/, '.pdf')
  const dst = join(outDir, pdfRel)
  expected.add(dst)
  mkdirSync(dirname(dst), { recursive: true })
  manifest.push({ path: pdfRel, source: rel, title: extractTitle(src, rel) })

  const srcMtime = statSync(src).mtimeMs
  if (!force && existsSync(dst) && statSync(dst).mtimeMs >= srcMtime) {
    cached++
    continue
  }

  if (hasTypst) {
    const res = spawnSync('typst', ['compile', '--root', root, src, dst], { encoding: 'utf8' })
    if (res.status !== 0) {
      console.error(`build-pdfs: failed to compile ${rel}:\n${res.stderr || res.stdout}`)
      process.exit(1)
    }
    compiled++
  } else {
    const siblingPdf = join(root, pdfRel)
    if (existsSync(siblingPdf)) {
      copyFileSync(siblingPdf, dst)
      copied++
    } else {
      missing++
    }
  }
}

const manifestDst = join(outDir, 'docs.json')
expected.add(manifestDst)
mkdirSync(outDir, { recursive: true })
writeFileSync(manifestDst, JSON.stringify(manifest, null, 1))

// Remove stale PDFs whose .typ source no longer exists
function prune(dir: string): void {
  if (!existsSync(dir)) return
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const p = join(dir, entry.name)
    if (entry.isDirectory()) {
      prune(p)
      if (readdirSync(p).length === 0) rmSync(p, { recursive: true, force: true })
    } else if (!expected.has(p)) {
      rmSync(p, { force: true })
    }
  }
}
prune(outDir)

if (hasTypst) {
  console.log(`pdfs: ${compiled} compiled, ${cached} up-to-date -> static/docs (${sources.length} total)`)
} else {
  console.warn(
    `pdfs: typst not found in PATH — copied ${copied} prebuilt PDF(s), ${cached} cached, ${missing} skipped (install typst to compile all ${sources.length} .typ docs)`
  )
}
