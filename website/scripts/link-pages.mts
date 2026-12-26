// Curated HTML pages tracked in the repo outside website/, with the local assets they load,
// linked into static/repo/ at their repo paths (a symlink each: live in dev, copied as files
// by the build), and static/repo/pages.json listing them for the /pages/ route.
//
// Explicit allowlist: internal reports, editor previews, test harnesses, and source templates
// are never accidentally published just for being `.html` files in the tree.
import { execFileSync } from 'node:child_process'
import { mkdirSync, readFileSync, rmSync, symlinkSync, writeFileSync } from 'node:fs'
import { dirname, join, normalize, relative } from 'node:path'
import { fileURLToPath } from 'node:url'

const PAGES = [
  'archive/evaluators/rust-ic-strands/player/index.html',
  'archive/evaluators/rust-ic-strands/player/rev.html',
  'archive/research/coarse-graining/inverter-chain.html',
  'archive/research/interaction-combinator/reversible-ca.html',
  'archive/research/linear-ic-net/player/index.html',
  'archive/research/linear-ic-net/table-player/index.html',
  'archive/research/spacetime-wiring/index.html',
  'archive/research/stream-types-atlas.html',
  'archive/research/substrate-dynamics/margolus/index.html',
  'archive/research/substrate-dynamics/thermal/index.html',
  'archive/research/substrate-dynamics/wires/index.html',
  'research/linear-effect-wiring/index.html',
  // signal-fabric/block.html and frame.html are local Bend dev-watcher harnesses
  // that poll untracked out/stamp and out/view.mjs files, so only the self-contained
  // static views are published here.
  'research/signal-fabric/explorer.html',
  'research/signal-fabric/fabric.html',
  'research/signal-fabric/summary.html',
  'research/signal-fabric/tree.html',
]

const root = fileURLToPath(new URL('../..', import.meta.url))
const out = fileURLToPath(new URL('../static/repo', import.meta.url))
const tracked = new Set(execFileSync('git', ['ls-files'], { cwd: root, encoding: 'utf8' }).split('\n').filter(Boolean))

const missing = PAGES.filter((p) => !tracked.has(p))
if (missing.length) {
  console.error('link-pages: allowlisted page(s) missing from git:', missing.join(', '))
  process.exit(1)
}

rmSync(out, { recursive: true, force: true })
const linked = new Set<string>()
const link = (file: string) => {
  if (linked.has(file)) return
  linked.add(file)
  const to = join(out, file)
  mkdirSync(dirname(to), { recursive: true })
  symlinkSync(relative(dirname(to), join(root, file)), to)
  // Follow relative ES module imports in linked JS/MJS assets so modular pages load cleanly.
  if (file.endsWith('.js') || file.endsWith('.mjs')) {
    const js = readFileSync(join(root, file), 'utf8')
    for (const [, a, b] of js.matchAll(/\b(?:import|export)\b[^'"]*?\bfrom\s*['"](\.\.?\/[^'"]+)['"]|\bimport\s*\(\s*['"](\.\.?\/[^'"]+)['"]\s*\)/g)) {
      const target = a ?? b
      if (!target) continue
      const dep = normalize(join(dirname(file), target))
      if (tracked.has(dep)) link(dep)
    }
  }
}

const list = PAGES.map((page) => {
  const html = readFileSync(join(root, page), 'utf8')
  link(page)
  // src="…" and href="…" naming a tracked file beside the page (no scheme, query or fragment)
  for (const [, ref] of html.matchAll(/(?:src|href)="([^"#?:]+)[^"]*"/g)) {
    const file = normalize(join(dirname(page), ref))
    if (tracked.has(file)) link(file)
  }
  const title = html.match(/<title>([^<]*)<\/title>/)?.[1].trim()
  return { path: page, title: title || page.split('/').pop() }
})
writeFileSync(join(out, 'pages.json'), JSON.stringify(list, null, 1))
console.log(`linked ${list.length} pages (${linked.size} files) into static/repo`)
