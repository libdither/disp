// Report the same compiler and reducer as the playground, then the native simulator.
import { execFileSync } from 'node:child_process'
import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { fileURLToPath } from 'node:url'
import { runner } from './native-runner.mts'

const REPO = fileURLToPath(new URL('../..', import.meta.url))

const CHECKED_PRESETS: Record<string, string> = {
  'types-effects': readFileSync(join(REPO, 'examples/showcase.disp'), 'utf-8'),
  'expr-proofs': [
    'open use "../std.disp"',
    '',
    'PosNat : Type := Refine(Nat, is_succ)',
    'test accepts(Nat -> PosNat, {n} => succ(n)) = true',
    '',
    'data Expr := Lit(n : Nat) | Add(l : Expr, r : Expr)',
    'rec eval : {e : Expr} -> Nat :=> match e {',
    '  Lit(n)    => n',
    '  Add(l, r) => Nat.add(eval(l), eval(r))',
    '}',
    'test eval(Add(Lit(4), Lit(8))) = 12',
    '',
    'rec add_zero_r : {n : Nat} -> Eq(Nat.add(n, 0), n) :=>',
    '  if (is_zero(n)) { qed } else { add_zero_r(nat_pred(n)) }'
  ].join('\n'),
  'dependent-opacity': [
    'open use "../std.disp"',
    '',
    'zero_or_nat : {n : Nat} -> if (is_zero(n)) { Unit } else { Nat } :=>',
    '  if (is_zero(n)) { unit } else { n }',
    'test zero_or_nat(0) = unit',
    'test zero_or_nat(7) = 7',
    '',
    'test accepts({A : Type} -> A -> A, {_A, x} => x) = true',
    'test accepts({A : Type} -> A -> Bool, {_A, x} => is_fork(x)) = false',
    '',
    'sub_twice : {a : Nat, b : Nat, c : Nat} -> Option(Nat) :=>',
    '  Early.run({',
    '    x <- Early.unwrap(Nat.checked_sub(a, b), None)',
    '    y <- Early.unwrap(Nat.checked_sub(x, c), None)',
    '    Eff.pure(Some(y))',
    '  })',
    'test sub_twice(10, 3, 2) = Some(5)'
  ].join('\n')
}

for (const [id, src] of Object.entries(CHECKED_PRESETS)) {
  const run = runner.run(src, `/lib/tests/${id}.disp`, false, () => {}, true)
  if (!run.ok) throw new Error(`${id}: ${run.error ?? 'test failed'}`)
  console.log(id, run.tests.length, 'tests', run.steps, 'interactions', run.elapsedMs.toFixed(1), 'ms')
  for (const row of run.costs ?? []) console.log('  L' + row.line, row.steps)
}

execFileSync(process.env.DISP_NATIVE ?? join(REPO, 'bin/disp'), [
  'run', '--raw', '--allow-all-io', 'website/scripts/measure-homepage.disp'
], { cwd: REPO, stdio: 'inherit' })
