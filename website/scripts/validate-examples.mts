// Validate every playground example against the real compiler. The Learn
// page's samples are regions of lib/tests/by_example.test.disp, which the test
// suite already runs.
import { readFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'
import { runSnippet } from './native-runner.mts'
import { manifest } from '../src/lib/disp/examples.ts'

const repo = fileURLToPath(new URL('../..', import.meta.url))
let failed = 0

const only = process.argv[2] // optional substring filter

// Example sources come from the real files (under tsx the Vite glob in
// examples.ts is inert) — the manifest is the single list of what ships.
const cases: { id: string; source: string }[] = [
  ...manifest.map((m) => ({ id: m.id, source: readFileSync(`${repo}/examples/${m.file}`, 'utf-8') }))
].filter((c) => !only || c.id.includes(only))

for (const ex of cases) {
  const { ok, tests, ms, error } = runSnippet(ex.id, ex.source, false)
  const out = error ?? `${tests} tests in ${ms.toFixed(0)}ms`
  if (!ok) failed++
  console.log(`${ok ? 'PASS' : 'FAIL'}  ${ex.id.padEnd(10)} ${out.slice(0, 300)}`)
}

process.exit(failed ? 1 : 0)
