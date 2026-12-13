// Validate every guided playground lesson against the real compiler:
//   - solution MUST pass all tests (and module typecheck if verifyTypes = true)
//   - starter MUST NOT already satisfy the solution (so the exercise is genuine)
//   - breakIt (when present) MUST fail in the expected way
import { runSnippet } from './native-runner.mts'
import { lessons } from '../src/lib/playground/curriculum.ts'

const only = process.argv[2]
const list = lessons.filter((l) => !only || l.id.includes(only) || l.track === only)

let failed = 0
for (const l of list) {
  const sol = runSnippet(`${l.id}_sol`, l.solution, l.verifyTypes)
  const st = runSnippet(`${l.id}_starter`, l.starter, l.verifyTypes)
  let ok = true
  const notes: string[] = []
  if (!sol.ok) {
    ok = false
    notes.push(`SOLUTION FAILED: ${sol.error ?? 'test mismatch'}`)
  }
  if (st.ok) {
    ok = false
    notes.push('STARTER ALREADY PASSES (exercise is a no-op!)')
  }
  if (l.breakIt) {
    const br = runSnippet(`${l.id}_break`, l.breakIt.snippet, l.verifyTypes)
    if (br.ok) {
      ok = false
      notes.push('BREAK-IT UNEXPECTEDLY PASSED')
    } else if (l.breakIt.expectKind === 'type-error' && !br.typeErr) {
      ok = false
      notes.push(`BREAK-IT expected type-error, got: ${br.error ?? 'test fail'}`)
    }
  }
  if (!ok) failed++
  console.log(`${ok ? 'PASS' : 'FAIL'}  ${l.id.padEnd(18)} sol=${sol.ms.toFixed(0)}ms  starter=${st.ok ? 'pass' : 'fail'}${l.breakIt ? '  break=ok' : ''}  ${notes.join(' | ')}`)
}

process.exit(failed ? 1 : 0)
