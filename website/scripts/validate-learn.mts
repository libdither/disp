// Validate every Learn page code sample and every `breakIt` counterexample
// against the real disp compiler + self-hosted kernel:
//   - every sample MUST pass all tests (and module typecheck if verifyTypes = true)
//   - every `breakIt` MUST fail in the expected way (type-error / error / test-fail)
import { readFileSync, writeFileSync, rmSync } from 'node:fs'
import { fileURLToPath } from 'node:url'
import { parseProgram } from '../../src/compile.ts'
import { getBackend, defaultBackendName } from '../../src/eval/registry.ts'
import { loadMemoCache } from '../../src/eval/memo-cache.ts'
import type { Session } from '../../src/eval/types.ts'
import type { Tree } from '../../src/eval/eager.ts'
import { parseRegions } from '../src/lib/learn/code-samples.ts'

const repo = fileURLToPath(new URL('../..', import.meta.url))
const only = process.argv[2]

const text = readFileSync(`${repo}/lib/tests/by_example.test.disp`, 'utf-8')
const all = Object.values(parseRegions(text))
const list = all.filter((s) => !only || s.id.includes(only))

const session = getBackend(defaultBackendName).createSession() as unknown as Session<Tree>
loadMemoCache(session, { preferredName: 'memo-1of1.bin' })

function runSnippet(
  name: string,
  src: string,
  verifyTypes: boolean
): { ok: boolean; testsPass: boolean; typeErr: boolean; error?: string; ms: number } {
  const t0 = performance.now()
  const modFile = `${repo}/lib/tests/__site_example_learn_${name}.disp`
  writeFileSync(modFile, src)
  try {
    const decls = parseProgram(src, modFile, { session })
    let testsPass = true
    for (const d of decls) {
      if (d.kind === 'Test' && !session.equal!(d.lhs, d.rhs)) testsPass = false
    }
    if (verifyTypes) {
      try {
        parseProgram(`open use "./__site_example_learn_${name}.disp"\n`, `${repo}/lib/tests/playground.disp`, { session })
      } catch (e) {
        const msg = e instanceof Error ? e.message : String(e)
        return { ok: false, testsPass, typeErr: msg.includes('type check failed'), error: msg, ms: performance.now() - t0 }
      }
    }
    return { ok: testsPass, testsPass, typeErr: false, ms: performance.now() - t0 }
  } catch (e) {
    const msg = e instanceof Error ? e.message : String(e)
    return { ok: false, testsPass: false, typeErr: msg.includes('type check failed'), error: msg, ms: performance.now() - t0 }
  } finally {
    rmSync(modFile, { force: true })
  }
}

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

session.dispose?.()
process.exit(failed ? 1 : 0)
