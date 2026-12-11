/// Measure real naive `wasm-eval` reduction steps and real `lib/x86/sim.disp` OOO
/// simulated cycles (`X86CpuModel.zen3_prior`) for the three homepage showcase presets.
///
/// Run from repo root (memory-capped):
///   timeout 180 systemd-run --user --scope -p MemoryMax=6G -p MemorySwapMax=1G \
///     npx tsx website/scripts/measure-homepage-perf.mts
import { writeFileSync, rmSync, readFileSync } from 'node:fs'
import { join } from 'node:path'
import { fileURLToPath } from 'node:url'
import { parseProgram, type ParseItemStats } from '../../src/compile.js'
import { getBackend, defaultBackendName } from '../../src/eval/registry.js'
import type { WasmEvalSession } from '../../src/eval/wasm-eval.js'
import { createX86Compiler } from '../../src/x86/backend.js'
import { loadNativeFrontend, runNativeFile, decodeNat } from '../../src/frontend/native_driver.js'

const REPO = fileURLToPath(new URL('../..', import.meta.url))

const CHECKED_PRESETS: Record<string, string> = {
  'types-effects': readFileSync(join(REPO, 'examples/showcase.disp'), 'utf-8'),
  'expr-proofs': [
    'open use "../std.disp"',
    '',
    'PosNat : Type := Refine(Nat, is_succ)',
    'test why(Nat -> PosNat, {n} => succ(n)) = true',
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
    'test why({A : Type} -> A -> A, {_A, x} => x) = true',
    'test why({A : Type} -> A -> Bool, {_A, x} => is_fork(x)) = false',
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

const session = getBackend(defaultBackendName).createSession() as unknown as WasmEvalSession

// Pre-warm std.disp so std elaboration is not billed to the first preset.
const warmPath = join(REPO, 'lib/tests/__hp_warm_std.disp')
writeFileSync(warmPath, 'open use "../std.disp"\n')
parseProgram(readFileSync(warmPath, 'utf-8'), warmPath, { session: session as never })
rmSync(warmPath, { force: true })

console.log(`=== Naive evaluator (${defaultBackendName}) ===`)
for (const [id, src] of Object.entries(CHECKED_PRESETS)) {
  const tmp = join(REPO, `lib/tests/__hp_naive_${id}.disp`)
  writeFileSync(tmp, src)
  let prevSteps = session.stats().steps
  let prevMs = performance.now()
  const items: Array<{ kind: string; name?: string; line?: number; steps: number; wallMs: number }> = []
  try {
    parseProgram(src, tmp, {
      session: session as never,
      onItem: (it: ParseItemStats) => {
        if (it.depth !== 0) return
        const s = session.stats().steps
        const t = performance.now()
        items.push({
          kind: it.kind,
          name: it.name,
          line: it.line,
          steps: s - prevSteps,
          wallMs: Number((t - prevMs).toFixed(3))
        })
        prevSteps = s
        prevMs = t
      }
    })
  } finally {
    rmSync(tmp, { force: true })
  }
  console.log(`\n${id}:`)
  for (const it of items) {
    if (it.kind === 'test' || it.kind === 'field') {
      console.log(`  L${it.line ?? '?'} ${it.kind} ${it.name ?? ''}: ${it.steps} st (${it.wallMs} ms)`)
    }
  }
}

// Simulate x86-64 OOO cycles via lib/x86/sim.disp (X86CpuModel.zen3_prior).
console.log('\n=== x86-64 OOO simulator (lib/x86/sim.disp, zen3_prior) ===')
const simDecls = parseProgram(
  [
    `open use raw "${join(REPO, 'lib/x86/sim.disp')}"`,
    `_sim_fo_mod_x4 := x86_sim_fo_mod_x4`,
    `_cpu_zen3 := X86CpuModel.zen3_prior`
  ].join('\n'),
  join(REPO, 'lib/x86/__hp_sim.disp'),
  { session: session as never }
) as Array<{ kind: string; name?: string; tree?: number }>
const simMap = new Map<string, number>()
for (const d of simDecls) if (d.kind === 'Def' && d.name && d.tree !== undefined) simMap.set(d.name, d.tree)
const simFn = simMap.get('_sim_fo_mod_x4')!
const zen3H = simMap.get('_cpu_zen3')!
const compiler = createX86Compiler({ bootstrap: false, repoRoot: REPO })
const fe = loadNativeFrontend(session as never, { accelerateWasm: false, accelerateX86: false })
const leaf = session.leaf()

const RAW_HEADER = [
  'raw open use raw "../prelude.disp"',
  'raw open use raw "../enum.disp"',
  'raw open use raw "../option.disp"',
  'raw open use raw "../nat.disp"',
  'raw unit := t'
].join('\n')

const X86_TARGETS: Array<{ name: string; src: string }> = [
  {
    name: 'posnat_pred',
    src: `${RAW_HEADER}\nraw posnat_pred := {n} => is_succ(n)\n`
  },
  {
    name: 'area',
    src: [
      RAW_HEADER,
      'raw export Enum.new("Shape", < Circle : [Nat]  Rect : [Nat, Nat] >)',
      'raw area := {s} => match s { Shape.Circle(r) => Nat.mul(r, r)  Shape.Rect(w, h) => Nat.mul(w, h) }'
    ].join('\n')
  },
  {
    name: 'eval',
    src: [
      RAW_HEADER,
      'raw export Enum.new("Expr", < Lit : [Nat]  Add : [Tree, Tree] >)',
      'raw rec eval := {e} => match e { Expr.Lit(n) => n  Expr.Add(l, r) => Nat.add(eval(l), eval(r)) }'
    ].join('\n')
  },
  {
    name: 'zero_or_nat',
    src: `${RAW_HEADER}\nraw zero_or_nat := {n} => if (is_zero(n)) { unit } else { n }\n`
  },
  {
    name: 'sub_twice_fo',
    src: [
      RAW_HEADER,
      'raw sub_twice_fo := {a, b, c} => match Nat.checked_sub(a, b) {',
      '  Option.Some(x) => match Nat.checked_sub(x, c) { Option.Some(y) => Option.Some(y)  Option.None => Option.None }',
      '  Option.None => Option.None',
      '}'
    ].join('\n')
  }
]

for (const t of X86_TARGETS) {
  const tmp = join(REPO, `lib/tests/__hp_x86_${t.name}.disp`)
  writeFileSync(tmp, t.src)
  try {
    const modRes = runNativeFile(fe, tmp, { raw: true })
    const ext = compiler.extractFromModArt(session, modRes.art as unknown as number, t.name)
    if (!ext.ok) {
      console.log(`  ${t.name}: extract failed (${ext.error})`)
      continue
    }
    const art = compiler.compileFoModHandle(session, ext.optFoModH, { optimize: true })
    const x4 = decodeNat(
      session as never,
      session.apply(session.apply(session.apply(simFn, zen3H), ext.optFoModH), leaf) as never
    )
    const cyc = Math.round((x4 / 4) * 100) / 100
    console.log(`  ${t.name}: ${art.bytes.length} B x86-64, ${cyc} cyc (~${(cyc * 0.25).toFixed(1)} ns @ 4 GHz)`)
  } finally {
    rmSync(tmp, { force: true })
  }
}
