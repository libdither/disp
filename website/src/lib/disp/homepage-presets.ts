import { examples } from '$lib/disp/examples'

export type HomepagePresetId = 'first-program' | 'types-effects' | 'expr-proofs' | 'dependent-opacity'
export type PerfAnnotMode = 'off' | 'naive' | 'opt'

export interface LinePerfAnnot {
  bigo: string
  range: string
}

export interface HomepagePreset {
  id: HomepagePresetId
  label: string
  summary: string
  exampleId?: string
  source: string
  perf: {
    naive: Record<number, LinePerfAnnot>
    opt: Record<number, LinePerfAnnot>
  }
}

const showcaseDisp = examples.find((e) => e.id === 'showcase')!.source

/// Historical annotations. The current measurement script reports browser interactions.
/// - `naive`: archived `wasm-eval` tree-reduction steps (`session.stats().steps`, ~200 ns/step).
/// - `opt`: real `lib/x86/sim.disp:x86_sim_fo_mod_x4` OOO cycles on `X86CpuModel.zen3_prior` (4 GHz = 0.25 ns/cyc).
export const HOMEPAGE_PRESETS: readonly HomepagePreset[] = [
  {
    id: 'types-effects',
    label: 'Types & Effects',
    summary: 'Refinement types, ADTs & match, and Early algebraic effects',
    exampleId: 'showcase',
    perf: {
      naive: {
        3: { bigo: 'O(1)', range: '· 10 st (~2 µs)' },
        4: { bigo: '32 st', range: '· ~6.4 µs' },
        5: { bigo: '6 st', range: '· ~1.2 µs' },
        9: { bigo: 'O(w·h)', range: '· ~4.5 µs' },
        13: { bigo: '164 st', range: '· ~33 µs' },
        16: { bigo: 'O(b+c)', range: '· ~4.6 µs' },
        22: { bigo: '394 st', range: '· ~79 µs' }
      },
      opt: {
        3: { bigo: 'O(1)', range: '· 4 cyc (~1 ns)' },
        4: { bigo: '4 cyc', range: '· ~1 ns' },
        5: { bigo: '4 cyc', range: '· ~1 ns' },
        9: { bigo: 'O(w·h)', range: '· 56.5 cyc' },
        13: { bigo: '56.5 cyc', range: '· ~14 ns' },
        16: { bigo: 'O(b+c)', range: '· 85 cyc' },
        22: { bigo: '85 cyc', range: '· ~21 ns' }
      }
    },
    source: showcaseDisp
  },
  {
    id: 'expr-proofs',
    label: 'Expr & Proofs',
    summary: 'Symbolic refinement check, recursive Expr evaluator, and inductive proof',
    perf: {
      naive: {
        3: { bigo: 'O(1)', range: '· 10 st (~2 µs)' },
        4: { bigo: '74.4k st', range: '· 26.8 ms' },
        8: { bigo: 'O(|e|·n)', range: '· ~4.6 µs' },
        12: { bigo: '80 st', range: '· ~16 µs' },
        15: { bigo: 'kernel', range: '· verified' }
      },
      opt: {
        3: { bigo: 'O(1)', range: '· 4 cyc (~1 ns)' },
        4: { bigo: '0 cyc', range: '· erased' },
        8: { bigo: 'O(|e|·n)', range: '· 57 cyc' },
        12: { bigo: '57 cyc', range: '· ~14 ns' },
        15: { bigo: '0 cyc', range: '· erased' }
      }
    },
    source: [
      'open use "../std.disp"',
      '',
      '// Types are predicates — refine Nat and check symbolically',
      'PosNat : Type := Refine(Nat, is_succ)',
      'test accepts(Nat -> PosNat, {n} => succ(n)) = true',
      '',
      '// Recursive algebraic data types and pattern matching',
      'data Expr := Lit(n : Nat) | Add(l : Expr, r : Expr)',
      'rec eval : {e : Expr} -> Nat :=> match e {',
      '  Lit(n)    => n',
      '  Add(l, r) => Nat.add(eval(l), eval(r))',
      '}',
      'test eval(Add(Lit(4), Lit(8))) = 12',
      '',
      '// Proofs are programs — induction checked by the kernel',
      'rec add_zero_r : {n : Nat} -> Eq(Nat.add(n, 0), n) :=>',
      '  if (is_zero(n)) { qed } else { add_zero_r(nat_pred(n)) }'
    ].join('\n')
  },
  {
    id: 'dependent-opacity',
    label: 'Dependent & Opacity',
    summary: 'Dependent return types, parametricity opacity barrier, and Early effects',
    perf: {
      naive: {
        4: { bigo: 'O(1)', range: '· 3 st (~0.6 µs)' },
        5: { bigo: '3 st', range: '· ~0.6 µs' },
        6: { bigo: '4 st', range: '· ~0.8 µs' },
        9: { bigo: '25.8k st', range: '· 7.4 ms' },
        10: { bigo: '14.3k st', range: '' },
        13: { bigo: 'O(b+c)', range: '· ~4.6 µs' },
        19: { bigo: '394 st', range: '· ~79 µs' }
      },
      opt: {
        4: { bigo: 'O(1)', range: '· 4 cyc (~1 ns)' },
        5: { bigo: '4 cyc', range: '· ~1 ns' },
        6: { bigo: '4 cyc', range: '· ~1 ns' },
        9: { bigo: '0 cyc', range: '· erased' },
        10: { bigo: '0 cyc', range: '' },
        13: { bigo: 'O(b+c)', range: '· 85 cyc' },
        19: { bigo: '85 cyc', range: '· ~21 ns' }
      }
    },
    source: [
      'open use "../std.disp"',
      '',
      '// Dependent return types — computed from the argument',
      'zero_or_nat : {n : Nat} -> if (is_zero(n)) { Unit } else { Nat } :=>',
      '  if (is_zero(n)) { unit } else { n }',
      'test zero_or_nat(0) = unit',
      'test zero_or_nat(7) = 7',
      '',
      '// Opacity barriers — polymorphic code cannot inspect shape',
      'test accepts({A : Type} -> A -> A, {_A, x} => x) = true',
      'test accepts({A : Type} -> A -> Bool, {_A, x} => is_fork(x)) = false',
      '',
      '// Algebraic effects for composable early exit',
      'sub_twice : {a : Nat, b : Nat, c : Nat} -> Option(Nat) :=>',
      '  Early.run({',
      '    x <- Early.unwrap(Nat.checked_sub(a, b), None)',
      '    y <- Early.unwrap(Nat.checked_sub(x, c), None)',
      '    Eff.pure(Some(y))',
      '  })',
      'test sub_twice(10, 3, 2) = Some(5)'
    ].join('\n')
  }
]
