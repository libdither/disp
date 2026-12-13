// Validate every Learn page code sample and every `breakIt` counterexample
// against the real disp compiler + self-hosted kernel:
//   - every sample MUST pass all tests (and module typecheck if verifyTypes = true)
//   - every `breakIt` MUST fail in the expected way (type-error / error / test-fail)
import { readFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'
import { runSnippet } from './native-runner.mts'
import { parseRegions } from '../src/lib/learn/code-samples.ts'

const repo = fileURLToPath(new URL('../..', import.meta.url))
const only = process.argv[2]

const text = readFileSync(`${repo}/lib/tests/by_example.test.disp`, 'utf-8')
const all = Object.values(parseRegions(text))
const list = all.filter((s) => !only || s.id.includes(only))

let failed = 0
for (const s of list) {
  const mainSrc = s.context + s.code + '\n'
  const res = runSnippet(s.id, mainSrc, s.verifyTypes)
  let ok = true
  const notes: string[] = []
  if (!res.ok) {
    ok = false
    notes.push(`SAMPLE FAILED: ${res.error ?? 'test mismatch'}`)
  }
  if (s.breakIt) {
    const bCtx = s.breakIt.context ?? s.context
    const bVerify = s.breakIt.verifyTypes ?? s.verifyTypes
    const br = runSnippet(`${s.id}_break`, bCtx + s.breakIt.code + '\n', bVerify)
    if (s.breakIt.expectKind === 'accepted') {
      if (!br.ok) {
        ok = false
        notes.push(`BREAK-IT expected silent acceptance, got: ${br.error ?? 'test fail'}`)
      }
    } else if (br.ok) {
      ok = false
      notes.push('BREAK-IT UNEXPECTEDLY PASSED')
    } else if (s.breakIt.expectKind === 'type-error' && !br.typeErr) {
      ok = false
      notes.push(`BREAK-IT expected type-error, got: ${br.error ?? 'test fail'}`)
    }
  }
  if (!ok) failed++
  console.log(
    `${ok ? 'PASS' : 'FAIL'}  ${s.id.padEnd(18)} ${res.ms.toFixed(0).padStart(5)}ms  verify=${s.verifyTypes}${s.breakIt ? '  break=ok' : ''}  ${notes.join(' | ')}`
  )
}

process.exit(failed ? 1 : 0)
