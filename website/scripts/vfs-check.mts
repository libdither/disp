// Headless check of the browser shims: load the virtual-fs module through
// Vite (so import.meta.glob resolves exactly as in the real bundle) and
// verify the path shim + vfs agree on every module path the driver will
// compute (dirname of the playground path + relative use specifiers).
import { createServer } from 'vite'

const server = await createServer({
  configFile: new URL('../vite.config.ts', import.meta.url).pathname,
  root: new URL('..', import.meta.url).pathname,
  logLevel: 'error'
})

try {
  const fs = (await server.ssrLoadModule('/src/lib/disp/shims/fs.ts')) as {
    vfs: Map<string, string>
    readFileSync: (p: string) => string
  }
  const path = (await server.ssrLoadModule('/src/lib/disp/shims/path.ts')) as {
    resolve: (...p: string[]) => string
    dirname: (p: string) => string
  }
  const { fileURLToPath } = await server.ssrLoadModule('/src/lib/disp/shims/url.ts')

  console.log(`vfs entries: ${fs.vfs.size}`)
  const expected = [
    '/lib/prelude.disp',
    '/lib/surface.disp',
    '/core/kernel.disp',
    '/archive/live-kernel/kernel/engine.disp',
    '/archive/live-kernel/std/nat.disp'
  ]
  let bad = 0
  const worker = fileURLToPath('https://example.com/site/_app/immutable/workers/chunks/compiler.js')
  const lock = path.resolve(path.dirname(worker), '..', '..', 'core/kernel.lock.json')
  if (lock !== '/core/kernel.lock.json' || !fs.vfs.has(lock)) {
    console.error(`Missing kernel pins at ${lock} from the bundled compiler`)
    bad++
  }
  for (const p of expected) {
    if (!fs.vfs.has(p)) {
      console.error(`MISSING: ${p}`)
      bad++
    }
  }

  // simulate the driver: playground buffer at /lib/tests/playground.disp,
  // opens resolve relative to its dirname
  const dir = path.dirname(path.resolve('/lib/tests/playground.disp'))
  const cases: [string, string][] = [
    ['../surface.disp', '/lib/surface.disp'],
    ['../../core/kernel.disp', '/core/kernel.disp'],
    ['../../archive/live-kernel/kernel/prelude.disp', '/archive/live-kernel/kernel/prelude.disp'],
    ['../../archive/live-kernel/std/nat.disp', '/archive/live-kernel/std/nat.disp'],
    ['../prelude.disp', '/lib/prelude.disp']
  ]
  for (const [rel, want] of cases) {
    const got = path.resolve(dir, rel)
    const ok = got === want && fs.vfs.has(got)
    console.log(`${ok ? 'OK  ' : 'FAIL'} ${rel} -> ${got}`)
    if (!ok) bad++
  }

  // surface_core opens core/kernel.disp via ../core/kernel.disp; the archived
  // fragments reach /lib/prelude.disp via the rewritten ../../../lib escape
  const sdir = path.dirname('/lib/surface_core.disp')
  const g1 = path.resolve(sdir, '../core/kernel.disp')
  console.log(`${g1 === '/core/kernel.disp' && fs.vfs.has(g1) ? 'OK  ' : 'FAIL'} surface_core -> kernel -> ${g1}`)
  if (g1 !== '/core/kernel.disp' || !fs.vfs.has(g1)) bad++
  const adir = path.dirname('/archive/live-kernel/kernel/cells.disp')
  const g2 = path.resolve(adir, '../../../lib/prelude.disp')
  console.log(`${g2 === '/lib/prelude.disp' && fs.vfs.has(g2) ? 'OK  ' : 'FAIL'} archived-kernel escape -> ${g2}`)
  if (g2 !== '/lib/prelude.disp' || !fs.vfs.has(g2)) bad++

  process.exit(bad ? 1 : 0)
} finally {
  await server.close()
}
