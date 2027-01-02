import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
import { test } from 'node:test'
import { bracketReplay, runner } from './native-runner.mts'
import { explainFailure } from '../src/lib/disp/failure.ts'
import { readImage, SnapshotStaleError } from '../src/lib/disp/snapshot.ts'

const image = readFileSync(new URL('../static/kernel.snap', import.meta.url))
const run = (text: string) => runner.run(text, '/lib/tests/entry.disp', false, () => {}, true)

test('relative, absolute and library imports reuse the same snapshot entry', () => {
  const warm = runner.compiler.modules
  assert.ok(warm > 0)
  for (const path of ['../surface.disp', '/lib/surface.disp', 'lib/surface.disp']) {
    const out = run(`open use "${path}"\ntest succ(0) = 1`)
    assert.equal(out.ok, true, out.error)
    assert.equal(runner.compiler.modules, warm, path)
  }
})

test('a warm import still detects a cycle through the current buffer', () => {
  const out = runner.run('open use "nat.disp"', '/lib/surface.disp', false, () => {}, true)
  assert.match(out.error ?? '', /import cycle: \/lib\/surface\.disp/)
})

test('standard library methods and variant tags survive a re-export', () => {
  const barrel = '/lib/tests/barrel.disp'
  runner.writeFile(barrel, 'open use "../std.disp"')
  try {
    for (const path of ['../std.disp', 'barrel.disp']) {
      const out = run([`open use "${path}"`,
        'test [1, 2].map(succ) = [2, 3]',
        'test Nat.checked_sub(5, 2).map(succ).unwrap_or(0) = 4',
        'let n := match Some(3) { Some(x) => x, None => 0 }',
        'test n = 3'].join('\n'))
      assert.equal(out.ok, true, out.error)
      assert.equal(out.tests.length, 3)
    }
  } finally {
    runner.removeFile(barrel)
  }
})

test('the playground checks annotations and guards with the same imported surface as the CLI', () => {
  const imports = 'open use "../surface.disp"\n'
  assert.equal(run(imports + 'n : Nat := 4\ntest n = 4').ok, true)
  const failure = run(imports + 'bad : Nat := false')
  assert.equal(failure.ok, false)
  assert.equal(failure.typeErrors?.[0]?.name, 'bad')
  assert.equal(failure.typeErrors?.[0]?.line, 2)
  assert.match(failure.typeErrors?.[0]?.reason ?? '', /Expected Nat\./)
  const sneaky = run('open use "../std.disp"\nsneaky : Bool -> Nat := {b} => b\ntest sneaky(true) = 0')
  assert.equal(sneaky.ok, false)
  assert.equal(sneaky.typeErrors?.[0]?.name, 'sneaky')
  assert.equal(sneaky.typeErrors?.[0]?.line, 2)
  assert.equal(sneaky.typeErrors?.[0]?.col, 1)
  assert.equal(sneaky.typeErrors?.[0]?.endCol, 7)
  assert.equal(sneaky.error, 'Type check rejected `sneaky`: value does not satisfy its declared type')
  assert.match(sneaky.typeErrors?.[0]?.reason ?? '', /Expected Bool -> Nat\./)
  assert.doesNotMatch(sneaky.typeErrors?.[0]?.reason ?? '', /_names|Early\.ret|â/)
  const multi = run(imports + 'bad_eq : Eq(0, 1) := qed\nbad_nat : Nat := false')
  assert.equal(multi.ok, false)
  assert.deepEqual(multi.typeErrors?.map((e) => [e.name, e.line]), [['bad_eq', 2], ['bad_nat', 3]])
  assert.match(multi.typeErrors?.[0]?.reason ?? '', /\(Eq mismatch:/)
  const latin1Path = '/lib/tests/cafÃ©.disp'
  const utf8Path = '/lib/tests/café.disp'
  runner.writeFile(latin1Path, 'raw val := t')
  runner.writeFile(utf8Path, 'raw val := t(t)')
  try {
    const a = run('open use raw "cafÃ©.disp"\ntest val = t')
    assert.equal(a.ok, true, a.error)
    const b = run('open use raw "café.disp"\ntest val = t(t)')
    assert.equal(b.ok, true, b.error)
  } finally {
    runner.removeFile(latin1Path)
    runner.removeFile(utf8Path)
  }
  const frozen = run(imports + 'open use raw "../guards.disp"\nguard(freeze) V : Nat := 3\nV : Nat := 4')
  assert.equal(frozen.ok, false)
  assert.match(frozen.error ?? '', /rejected by its guard/)
})

test('accepts checks function types and keeps old shared programs working', () => {
  const out = run(['open use "../surface.disp"', 'test accepts(Nat -> Nat, succ) = true',
    'test accepts_at = why_at', 'test accepts = why', 'test accepts(Nat, false) = true'].join('\n'))
  assert.equal(out.error, undefined)
  assert.deepEqual(out.tests.map(t => t.pass), [true, true, true, false])
  assert.match(explainFailure(out.tests[3]).detail, /Check the type and the value/)
})

test('failures keep the original equation and format a leaf in the expected notation', () => {
  const out = run(['open use raw "../prelude.disp"', 'test not(\n  false\n) = false // wrong branch',
    'test 0 = 2', 'test "a=b" = "c"', 'test 2 = 0'].join('\n'))
  assert.equal(out.error, undefined)
  const [boolean, zero, text, two] = out.tests.map(explainFailure)
  assert.equal(boolean.title, 'test not(\n  false\n) = false')
  assert.match(boolean.detail, /Expected false, got true/)
  assert.match(zero.detail, /Expected 2, got 0/)
  assert.match(text.detail, /Expected "c", got "a=b"/)
  assert.match(two.detail, /Expected 0, got 2/)
  assert.equal(out.tests[0].lhs, 't')
  assert.equal(out.tests[0].rhs, 't(t)')
})

test('a changed or removed virtual module invalidates every importing module', () => {
  const root = 'open use raw "importer.disp"\ntest value = "λ"'
  const dep = '/lib/tests/dep.disp'
  const mid = '/lib/tests/importer.disp'
  runner.writeFile(dep, 'raw word := "λ"')
  runner.writeFile(mid, 'raw open use raw "dep.disp"\nraw value := word')
  const first = run(root)
  assert.equal(first.ok, true, first.error)
  assert.equal(first.tests.length, 1)
  runner.writeFile(dep, 'raw word := "changed"')
  assert.equal(run(root).tests[0]?.pass, false)
  assert.equal(run(root.replace('λ', 'changed')).ok, true)
  runner.removeFile(dep)
  assert.match(run(root).error ?? '', /dep.disp/)
  runner.removeFile(mid)
})

test('bracket steps replay to the exact term eliminated by Disp', () => {
  for (const expression of ['{x} => x', '{x, y} => x', '{f, x} => f(x, x)', '{a, b, c, d, e, f, g} => g(a)']) {
    const { term, flat } = runner.compiler.inspect(expression)
    const { frames, mismatch, skipped } = bracketReplay(term)
    assert.equal(skipped, 0)
    assert.equal(mismatch, false, expression)
    assert.ok(frames.length > 0)
    assert.deepEqual(frames.at(-1)?.term, flat)
  }
})

test('reject malformed roots and altered payloads even if the virtual files match', async () => {
  const newline = image.indexOf(10)
  const header = JSON.parse(image.subarray(0, newline).toString())
  const altered = (patch: object) => Buffer.concat([
    Buffer.from(JSON.stringify({ ...header, ...patch })), image.subarray(newline)
  ])
  await assert.rejects(readImage(altered({ roots: [1] })), /unknown compiler image/)
  await assert.rejects(readImage(altered({ roots: [0, ...header.roots.slice(1)] })), /corrupt compiler image/)
  await assert.rejects(readImage(altered({ sha256: '0'.repeat(64) })), /corrupt compiler image/)
})

test('replacing a warm source drops cached verification, including on restore', async () => {
  const path = '/lib/nat.disp'
  assert.ok(runner.compiler.modules > 0)
  const saved = runner.readFile(path)!
  runner.writeFile(path, 'raw edited := t(t)')
  assert.equal(runner.compiler.modules, 0)
  await assert.rejects(runner.restoreSnapshot(image), SnapshotStaleError)
  assert.equal(runner.compiler.modules, 0)
  const updated = run('open use raw "../nat.disp"\ntest edited = t(t)')
  assert.equal(updated.ok, true, updated.error)
  assert.equal(runner.compiler.modules, 1)
  const again = run('open use raw "/lib/nat.disp"\ntest edited = t(t)')
  assert.equal(again.ok, true, again.error)
  assert.equal(runner.compiler.modules, 1)
  runner.writeFile(path, saved)
  assert.ok((await runner.restoreSnapshot(image)).entries > 0)
})
