// Tutorial code blocks on the Learn page are regions of
// lib/tests/by_example.test.disp, the file `bin/disp test` runs and README.md
// copies from (`python scripts/sync-examples.py`); standalone demos (such as
// §6.2's loophole check) live in `extraSamples` below. Every sample and
// `breakIt` entry is validated by `npm --prefix website run validate:learn`.
//
// Unlike earlier versions that prepended the entire file above each region
// (which leaked mystery names and made blocks slow to check), each region here
// is self-contained over `std.disp` (plus the stream/claim layer for `search`).
// Each entry can also carry a validated `breakIt` counterexample that proves
// the kernel or guard actually catches a real bug.

export interface BreakItSample {
  label: string
  /** Optional custom button label (default: "⚡ Break it") */
  buttonLabel?: string
  code: string
  /** Expected outcome validated by website/scripts/validate-learn.mts */
  expectKind: 'type-error' | 'error' | 'test-fail' | 'accepted'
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
}

const STD_CTX = 'open use "../std.disp"\n'
const SEARCH_CTX = [
  'open use "../std.disp"',
  'open use raw "../meta/verdict.disp"',
  'open use raw "../data/stream.disp"',
  'open use raw "../data/trees.disp"',
  'open use raw "../meta/claim.disp"'
].join('\n') + '\n'

interface SampleMeta {
  context?: string
  verifyTypes?: boolean
  breakIt?: BreakItSample
}

const META: Record<string, SampleMeta> = {
  taste: {
    verifyTypes: true,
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
    verifyTypes: true
  },
  'data-types': {
    verifyTypes: true,
    breakIt: {
      label: 'Wrong arm type in match',
      code: [
        'data Shape := Circle(r : Nat) | Rect(w : Nat, h : Nat)',
        '// Returning `false` in the `Rect` arm violates `Nat`:',
        'bad_size : Shape -> Nat := {s} =>',
        '\tmatch s {',
        '\t\tCircle(r) => r',
        '\t\tRect(_w, _h) => false',
        '\t}'
      ].join('\n'),
      expectKind: 'type-error',
      why: 'The kernel checks both `Circle` and `Rect` arms of `Shape` and rejects `false` as a `Nat`.'
    }
  },
  trees: {
    verifyTypes: false
  },
  'types-dependent': {
    verifyTypes: true,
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
    breakIt: {
      label: 'Claim a false theorem',
      code: [
        '// No natural number equals its own successor:',
        'bogus : {n : Nat} -> Eq(n, succ(n)) := {_n} => qed'
      ].join('\n'),
      expectKind: 'type-error',
      why: 'The core symbolic machine reduces `n` and `succ(n)` to distinct shapes, so `Eq(n, succ(n))` rejects `qed`.'
    }
  },
  'verified-opt': {
    verifyTypes: true,
    breakIt: {
      label: 'Sneak in a buggy "optimization"',
      code: [
        'let rec len_spec := {xs} =>',
        '\tif (xs.is_nil) { 0 } else { succ(len_spec(xs.tail)) }',
        'guard(fn_equiv_guard(List(Nat))) my_len : List(Nat) -> Nat := len_spec',
        '',
        '// Buggy shortcut: returns 0 for every list!',
        'let len_buggy : List(Nat) -> Nat := {_xs} => 0',
        'let rec pf_len := {xs} => if (xs.is_nil) { qed } else { pf_len(xs.tail) }',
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

export const extraSamples: Record<string, Sample> = {
  'records-try': {
    id: 'records-try',
    context: STD_CTX,
    verifyTypes: true,
    code: [
      '// Anonymous `Record { ... }` schemas desugar to nested pairs with zero-overhead `.field` access:',
      'let Box := Record { origin : Record { x : Nat, y : Nat }, size : Nat }',
      'box_right : Box -> Nat := {b} => Nat.add(b.origin.x, b.size)',
      'test box_right(((3, 4), 10)) = 13',
      '',
      '// Postfix `?` short-circuits `Option` / `Result` (and works in `raw` mode on `("Ok", v)` pairs):',
      'inc_opt : Option(Nat) -> Option(Nat) := {opt} => {',
      '\tlet n := opt?',
      '\tSome(succ(n))',
      '}',
      'test inc_opt(Some(5)) = Some(6)',
      'test inc_opt(None) = None'
    ].join('\n'),
    breakIt: {
      label: 'Return a Bool from a checked Box -> Nat function',
      code: [
        'let Box := Record { origin : Record { x : Nat, y : Nat }, size : Nat }',
        '// Returning `false` on the zero branch violates `Box -> Nat`:',
        'bad_box : Box -> Nat := {b} => if (is_zero(b.origin.x)) { false } else { b.size }'
      ].join('\n'),
      expectKind: 'type-error',
      why: 'The kernel projects through the anonymous nested `Record`, splits `b.origin.x`, and rejects `false` as a `Nat`.'
    }
  },
  'erased-poly': {
    id: 'erased-poly',
    context: STD_CTX,
    verifyTypes: true,
    code: [
      '// Curry-style erased polymorphism (`ErasedForall`): callers pass only values (zero runtime',
      '// type argument), while the kernel still enforces opacity barriers on `A` and `B`:',
      'id_erased : ErasedForall({A} => A -> A) := {x} => x',
      'const_erased : ErasedForall({A} => ErasedForall({B} => A -> B -> A)) := {x, _y} => x',
      '',
      'test id_erased(42) = 42',
      'test id_erased(true) = true',
      'test const_erased(7, false) = 7'
    ].join('\n'),
    breakIt: {
      label: 'Peek inside an erased polymorphic value',
      code: [
        '// Even with `A` erased at runtime, `ErasedForall` installs an opacity barrier:',
        'peek_erased : ErasedForall({A} => A -> Bool) := {x} => is_fork(x)'
      ].join('\n'),
      expectKind: 'type-error',
      why: '`ErasedForall` checks the body under an abstract `A : Type` barrier (`LPi`), so `is_fork(x)` is refused even though no type argument is passed at runtime.'
    }
  },
  effects: {
    id: 'effects',
    context: STD_CTX,
    verifyTypes: true,
    code: [
      '// `Early` is an algebraic effect in `lib/early.disp` (re-exported by `std.disp`):',
      '// `x <- ...` binds an effect step, unifying `let?`, `unless`, and scoped `return`.',
      'sub_twice : Nat -> Nat -> Nat -> Option(Nat) := {a, b, c} =>',
      '\tEarly.run({',
      '\t\tx <- Early.unwrap(Nat.checked_sub(a, b), None)',
      '\t\ty <- Early.unwrap(Nat.checked_sub(x, c), None)',
      '\t\tEff.pure(Some(y))',
      '\t})',
      'test sub_twice(10, 3, 2) = Some(5)',
      'test sub_twice(4, 7, 1) = None'
    ].join('\n')
  },
  'trust-redflag': {
    id: 'trust-redflag',
    context: STD_CTX,
    verifyTypes: true,
    code: [
      '// Checked with single `:` and concrete types — the kernel enforces both:',
      'safe_to_nat : Bool -> Nat := {b} => if (b) { 1 } else { 0 }',
      'test safe_to_nat(false) = 0'
    ].join('\n'),
    breakIt: {
      label: 'Silent loopholes (`::` and `Tree`)',
      buttonLabel: '⚡ See loopholes pass',
      code: [
        '// Both definitions load with ZERO kernel errors despite being broken:',
        '// 1. `::` is doc-only — the kernel never checks `sneaky` at all:',
        'sneaky :: Bool -> Nat := {b} => b',
        '// 2. Widening `Nat -> Nat` to `Tree -> Tree` lets any return value through:',
        'wide : Tree -> Tree := {_x} => false',
        'test sneaky(true) = 0'
      ].join('\n'),
      expectKind: 'accepted',
      why: 'The module passed `Run & check` cleanly because `::` skips checking and `Tree -> Tree` accepts every value. That is why PR review and `bin/disp lint` audit both.'
    }
  }
}

export function parseRegions(text: string): Record<string, Sample> {
  const out: Record<string, Sample> = { ...extraSamples }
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
      breakIt: meta.breakIt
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
