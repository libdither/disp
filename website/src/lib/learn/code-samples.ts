// Every runnable code block on the Learn page is a region of
// lib/tests/by_example.test.disp, the file the test suite runs and README.md
// copies from (`python scripts/sync-examples.py`).
//
// Unlike earlier versions that prepended the entire file above each region
// (which leaked mystery names and made blocks slow to check), each region here
// is self-contained over `std.disp` (plus the stream/claim layer for `search`).
// Each entry can also carry a validated `breakIt` counterexample that proves
// the kernel or guard actually catches a real bug.

export interface BreakItSample {
  label: string
  code: string
  /** Expected failure kind validated by website/scripts/validate-learn.mts */
  expectKind: 'type-error' | 'error' | 'test-fail'
  /** One-sentence explanation shown when the reader clicks "Break it" */
  why: string
  /** Optional override for hidden context or verifyTypes */
  context?: string
  verifyTypes?: boolean
}

export interface Sample {
  id: string
  context: string
  code: string
  verifyTypes: boolean
  breakIt?: BreakItSample
  lesson?: string
}

const STD_CTX = 'open use "../std.disp"\n'
const SEARCH_CTX = [
  'open use "../std.disp"',
  'open use raw "../verdict.disp"',
  'open use raw "../stream.disp"',
  'open use raw "../trees.disp"',
  'open use raw "../claim.disp"'
].join('\n') + '\n'

interface SampleMeta {
  context?: string
  verifyTypes?: boolean
  lesson?: string
  breakIt?: BreakItSample
}

const META: Record<string, SampleMeta> = {
  taste: {
    verifyTypes: true,
    lesson: 'y2-functions',
    breakIt: {
      label: 'A bug unit tests miss',
      code: [
        '// `true` and `0` are both the leaf `t`, so this test passes —',
        '// but on `false`, `sneaky` returns a stem, which is not a `Nat`!',
        'sneaky : Bool -> Nat := {b} => b',
        'test sneaky(true) = 0'
      ].join('\n'),
      expectKind: 'type-error',
      why: 'The kernel split the symbolic `Bool` into both `true` and `false`, and caught `false` failing `Nat` — even though the unit test passed.'
    }
  },
  everyday: {
    verifyTypes: true,
    lesson: 'y3-sums-products'
  },
  'data-types': {
    verifyTypes: true,
    lesson: 'y3-sums-products',
    breakIt: {
      label: 'Wrong branch type in Option',
      code: [
        '// Returning `false` in the `None` case violates `Nat`:',
        'bad_unwrap : Option(Nat) -> Nat := {opt} =>',
        '\tif (opt.is_some) { opt.snd } else { false }'
      ].join('\n'),
      expectKind: 'type-error',
      why: 'The kernel checks both `Some` and `None` branches of `Option(Nat)` and rejects `false` as a `Nat`.'
    }
  },
  trees: {
    verifyTypes: false,
    lesson: 't3-triage'
  },
  'types-dependent': {
    verifyTypes: true,
    lesson: 'y5-dependent',
    breakIt: {
      label: 'Violate a refinement predicate',
      code: [
        'PosNat : Type := Refine(Nat, is_succ)',
        '// `0` is a valid `Nat`, but `is_succ(0)` is `false` — rejected!',
        'bad_pos : PosNat := 0'
      ].join('\n'),
      expectKind: 'type-error',
      why: '`Refine(Nat, is_succ)` runs the predicate `is_succ` on the value; `0` is a leaf, so `is_succ(0)` is `false`.'
    }
  },
  'types-totality': {
    verifyTypes: true,
    lesson: 'y4-totality',
    breakIt: {
      label: 'Non-terminating recursion',
      code: [
        '// Calls `loop(n)` on the same `n` forever — not structurally decreasing!',
        'rec loop : Nat -> Nat := {n} =>',
        '\tif (is_zero(n)) { 0 } else { loop(n) }'
      ].join('\n'),
      expectKind: 'type-error',
      why: 'Total `->` functions must recurse on a strictly smaller sub-tree (`nat_pred(n)`). An infinite loop could claim any return type, so the kernel refuses it.'
    }
  },
  'types-poly': {
    verifyTypes: true,
    lesson: 'y6-polymorphism',
    breakIt: {
      label: 'Peek inside an abstract type',
      code: [
        '// Trying to inspect `x` with `is_fork` breaks parametricity:',
        'peek : {A : Type} -> A -> Bool := {_A, x} => is_fork(x)'
      ].join('\n'),
      expectKind: 'type-error',
      why: 'An unknown `A : Type` installs an opacity barrier: polymorphic code may move `x` around, never triage its tree shape.'
    }
  },
  proofs: {
    verifyTypes: true,
    lesson: 'y7-proofs',
    breakIt: {
      label: 'Claim a false theorem',
      code: [
        '// No natural number equals its own successor:',
        'bogus : {n : Nat} -> Eq(n, succ(n)) := {_n} => t'
      ].join('\n'),
      expectKind: 'type-error',
      why: 'The evaluator reduces `n` and `succ(n)` to distinct shapes, so `Eq(n, succ(n))` rejects the reflexivity witness `t`.'
    }
  },
  'verified-opt': {
    verifyTypes: true,
    lesson: 'y8-verified-opt',
    breakIt: {
      label: 'Sneak in a buggy "optimization"',
      code: [
        'let rec len_spec := {xs} =>',
        '\tif (xs.is_nil) { 0 } else { succ(len_spec(xs.tail)) }',
        'guard(fn_equiv_guard(List(Nat))) my_len : List(Nat) -> Nat := len_spec',
        '',
        '// Buggy shortcut: returns 0 for every list!',
        'let len_buggy : List(Nat) -> Nat := {_xs} => 0',
        'let rec pf_len := {xs} => if (xs.is_nil) { t } else { pf_len(xs.tail) }',
        'my_len := { new := len_buggy; proof := pf_len }'
      ].join('\n'),
      expectKind: 'error',
      why: '`fn_equiv_guard` checked `{xs : List(Nat)} -> Eq(len_buggy(xs), len_spec(xs))`, caught the mismatch, and refused the rebind.'
    }
  },
  search: {
    context: SEARCH_CTX,
    verifyTypes: false
  }
}

export function parseRegions(text: string): Record<string, Sample> {
  const out: Record<string, Sample> = {}
  const lines = text.split('\n')
  let start = -1
  let name = ''
  const close = (end: number) => {
    if (!name || name === 'imports') return
    const meta = META[name] ?? {}
    out[name] = {
      id: name,
      context: meta.context ?? STD_CTX,
      code: lines.slice(start + 1, end).join('\n').trim(),
      verifyTypes: meta.verifyTypes ?? true,
      breakIt: meta.breakIt,
      lesson: meta.lesson
    }
  }
  lines.forEach((line, i) => {
    const m = line.match(/^\/\/@ (\S+)\s*$/)
    if (!m) return
    close(i)
    start = i
    name = m[1]
  })
  close(lines.length)
  return out
}

// `import.meta.glob` is a Vite transform; under plain node/tsx it throws and
// `validate-learn.mts` calls `parseRegions(readFileSync(...))` directly.
let text = ''
try {
  text = Object.values(
    import.meta.glob('../../../../lib/tests/by_example.test.disp', { query: '?raw', import: 'default', eager: true })
  )[0] as string
} catch {
  /* not under Vite */
}

export const samples: Record<string, Sample> = text ? parseRegions(text) : {}
export const sampleList = Object.values(samples)
