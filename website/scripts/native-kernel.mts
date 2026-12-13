import { execFileSync } from 'node:child_process'
import { mkdtempSync, readFileSync, rmSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join, relative } from 'node:path'
import { fileURLToPath } from 'node:url'
import { RustEagerBrowserSession } from '../src/lib/disp/rust-eager-browser.ts'
import { restoreTrees } from '../src/lib/disp/snapshot.ts'
import { dumpTreeDag } from '../src/lib/disp/tree-wasm.ts'

const root = fileURLToPath(new URL('../..', import.meta.url))

// Disp emits the linked module and the unoptimized reference functions together.
// Keep the same tree handles on both sides of each comparison.
export function buildKernel(source: string, arities: Map<string, number>) {
  const dir = mkdtempSync(join(tmpdir(), 'disp-kernel-'))
  const path = join(dir, 'module')
  try {
    execFileSync(process.env.DISP_NATIVE ?? join(root, 'bin/disp'), [
      'run', '--raw', '--allow-all-io', 'scripts/web-kernels.disp', '--',
      relative(root, source), path, ...arities.keys()
    ], { cwd: root, stdio: 'inherit' })
    const session = new RustEagerBrowserSession(readFileSync(join(root, 'website/static/rust_eager.wasm')),
      { defaultBudget: 500_000_000 })
    const data = readFileSync(path + '.dag')
    const roots = readFileSync(path + '.ids', 'utf8').trim().split(/\s+/).map(Number)
    if (roots.length !== 4) throw new Error('invalid reference bundle')
    const [eq, constants, references, support] = restoreTrees(session, {
      vfs: '', roots, words: new DataView(data.buffer, data.byteOffset, data.byteLength)
    })
    session.recognizeNative('tree_eq', eq)
    function list(h: number) {
      const items: number[] = []
      while (h !== session.leaf()) {
        const entry = session.classify(h)
        if (entry.tag !== 'fork') throw new Error('invalid list in reference bundle')
        items.push(entry.left)
        h = entry.right
      }
      return items
    }
    const decode = (name: number) => String.fromCodePoint(...list(name).map(n => list(n).length))
    const bindings = (entries: number) => new Map(
      list(entries).map(h => [decode(session.left(h)), session.right(h)] as const))
    const values = bindings(references)
    const compiled = [...arities].map(([name, arity]) => {
      const handle = values.get(name)
      if (handle === undefined) throw new Error('missing reference for ' + name)
      return { name, arity, handle }
    })
    const bytes = readFileSync(path + '.wasm')
    const tconsts = list(constants).map(h => dumpTreeDag(session, h))
    return { session, compiled, defs: bindings(support), emitted: { bytes, tconsts } }
  } finally {
    rmSync(dir, { recursive: true, force: true })
  }
}
