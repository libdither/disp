import { readFileSync, readdirSync } from 'node:fs'
import { fileURLToPath } from 'node:url'
import { join } from 'node:path'
import { DispRunner } from '../src/lib/disp/runner.ts'
import { bracketReplay as replay } from '../src/lib/disp/bracket.ts'
import type { Cir } from '../src/lib/disp/native.ts'

const repo = fileURLToPath(new URL('../..', import.meta.url)).replace(/\/$/, '')
function sources() {
  const files = new Map<string, string>()
  function walk(dir: string) {
    for (const entry of readdirSync(dir, { withFileTypes: true })) {
      const path = join(dir, entry.name)
      if (entry.isDirectory()) walk(path)
      else if (!entry.name.startsWith('__site_example_') &&
        (entry.name.endsWith('.disp') || (dir === repo + '/core' && entry.name.endsWith('.lock.json'))))
        files.set(path.slice(repo.length), readFileSync(path, 'utf8'))
    }
  }
  for (const dir of ['core', 'lib', 'archive/live-kernel']) walk(join(repo, dir))
  files.set('/IDEAS.disp', readFileSync(join(repo, 'IDEAS.disp'), 'utf8'))
  return files
}

const wasm = readFileSync(new URL('../static/disp_boot.wasm', import.meta.url))
export const runner = new DispRunner(new Uint8Array(wasm).buffer, sources())
const snapUrl = new URL('../static/kernel.snap', import.meta.url)
let snapBytes: Buffer
try {
  snapBytes = readFileSync(snapUrl)
} catch (err) {
  if ((err as NodeJS.ErrnoException)?.code === 'ENOENT') {
    throw new Error('Missing website/static/kernel.snap. Run `npm run snapshot:ensure` (or `python scripts/web-compiler.py --ensure`) first.')
  }
  throw err
}
await runner.restoreSnapshot(snapBytes)
export const bracketReplay = (term: Cir) => replay(term, runner.compiler)

export function runSnippet(name: string, src: string, verifyTypes: boolean) {
  const result = runner.run(src, `/lib/tests/__site_example_${name}.disp`, false, () => {}, verifyTypes)
  return {
    ok: result.ok,
    testsPass: result.tests.every(t => t.pass),
    typeErr: Boolean(result.typeErrors?.length),
    tests: result.tests.length,
    error: result.error,
    ms: result.elapsedMs,
    mem: result.memBytes
  }
}
