import type { TestResult } from './protocol.ts'

/// A leaf is both true and zero. Use the notation of the expected value.
export function explainFailure(test: TestResult) {
  const title = test.equation?.statement || `Test ${test.index} failed`
  const expected = test.equation?.expected
  const boolean = expected === 'true' || expected === 'false'
  let actual: string | undefined
  if (test.lhs === 't' && boolean) actual = 'true'
  else if (test.lhs === 't(t)' && boolean) actual = 'false'
  else if (test.lhs === 't' && expected && /^\d+$/.test(expected)) actual = '0'
  else if (test.lhsNode?.k === 'nat') actual = String(test.lhsNode.n)
  else if (test.lhsNode?.k === 'str') actual = JSON.stringify(test.lhsNode.s)
  const mismatch = expected
    ? `Expected ${expected}${actual ? `, got ${actual}` : ', but the left side reduced to a different value'}.`
    : 'The two sides reduced to different values.'
  const hint = /\b(?:accepts|why)(?:_at)?\s*\(/.test(title)
    ? 'Check the type and the value. Proof search can also run out of steps.'
    : boolean
      ? 'Check the condition and which branch it selects.'
      : 'Check the arguments on the left and the expected value on the right.'
  return { title, detail: `${mismatch} ${hint}` }
}
