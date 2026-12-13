// Check the actual virtual sources bundled by Vite and the editor's path resolver.
import { createServer } from 'vite'

const server = await createServer({
  configFile: new URL('../vite.config.ts', import.meta.url).pathname,
  root: new URL('..', import.meta.url).pathname,
  logLevel: 'error',
  server: { middlewareMode: true, hmr: false, ws: false }
})

try {
  const fs = (await server.ssrLoadModule('/src/lib/disp/shims/fs.ts')) as {
    vfs: Map<string, string>
  }
  const { resolveRel } = await server.ssrLoadModule('/src/lib/disp/runner.ts')

  console.log(`vfs entries: ${fs.vfs.size}`)
  const expected = [
    '/lib/prelude.disp',
    '/lib/surface.disp',
    '/core/kernel.disp',
    '/archive/live-kernel/kernel/engine.disp',
    '/archive/live-kernel/std/nat.disp'
  ]
  let bad = 0
  const lock = '/core/kernel.lock.json'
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
  const file = '/lib/tests/playground.disp'
  const cases: [string, string][] = [
    ['../surface.disp', '/lib/surface.disp'],
    ['../../core/kernel.disp', '/core/kernel.disp'],
    ['../../archive/live-kernel/kernel/prelude.disp', '/archive/live-kernel/kernel/prelude.disp'],
    ['../../archive/live-kernel/std/nat.disp', '/archive/live-kernel/std/nat.disp'],
    ['../prelude.disp', '/lib/prelude.disp']
  ]
  for (const [rel, want] of cases) {
    const got = resolveRel(rel, file)
    const ok = got === want && fs.vfs.has(got)
    console.log(`${ok ? 'OK  ' : 'FAIL'} ${rel} -> ${got}`)
    if (!ok) bad++
  }

  // surface_core opens core/kernel.disp via ../core/kernel.disp; the archived
  // fragments reach /lib/prelude.disp via the rewritten ../../../lib escape
  const sdir = '/lib/surface_core.disp'
  const g1 = resolveRel('../core/kernel.disp', sdir)
  console.log(`${g1 === '/core/kernel.disp' && fs.vfs.has(g1) ? 'OK  ' : 'FAIL'} surface_core -> kernel -> ${g1}`)
  if (g1 !== '/core/kernel.disp' || !fs.vfs.has(g1)) bad++
  const adir = '/archive/live-kernel/kernel/cells.disp'
  const g2 = resolveRel('../../../lib/prelude.disp', adir)
  console.log(`${g2 === '/lib/prelude.disp' && fs.vfs.has(g2) ? 'OK  ' : 'FAIL'} archived-kernel escape -> ${g2}`)
  if (g2 !== '/lib/prelude.disp' || !fs.vfs.has(g2)) bad++

  process.exitCode = bad ? 1 : 0
} finally {
  await server.close()
}
