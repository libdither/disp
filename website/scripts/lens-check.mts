// Verifies bidirectional retentive projection (`lens-wasm.ts` + `bidirectional-lens.ts`)
// across all 5 external views (Haskell, Rust, Python, Scheme, Elixir) against `lens_kernel.wasm`.

import { readFileSync } from 'node:fs'
import { dirname, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import { createLensWasmFromBytes } from '../src/lib/disp/lens-wasm.ts'
import { createSynWasmFromBytes } from '../src/lib/disp/syn-wasm.ts'
import { projectDispWithLens, putViewToCanonical } from '../src/lib/editor/bidirectional-lens.ts'
import { SYNTAX_VIEWS } from '../src/lib/editor/syntax-view.ts'

const HERE = dirname(fileURLToPath(import.meta.url))
const WASM_PATH = resolve(HERE, '../static/lens_kernel.wasm')
const SYN_WASM_PATH = resolve(HERE, '../static/syn_engine.wasm')

const SAMPLE = `// Header comment — must survive untouched!
open use raw "../prelude.disp"

// Typed function:
apply_twice : (Nat -> Nat) -> Nat -> Nat := {f, x} => f(f(x))
swap := {f, a, b} => f(b, a)
not := {b} => if (b) { false } else { true }

raw {
  secret_helper := {z} => z
}

test not(true) = false
test swap({x, y} => x, 1, 2) = 2
`

function assert(cond: boolean, msg: string) {
  if (!cond) throw new Error('FAIL: ' + msg)
  console.log('OK  ', msg)
}

const engine = createLensWasmFromBytes(readFileSync(WASM_PATH))

for (const v of SYNTAX_VIEWS) {
  if (v.id === 'disp') continue
  const p1 = projectDispWithLens(SAMPLE, v.id, engine)
  assert(p1.getPutOk, `${v.label}: WASM verify_get_put = true`)
  const put1 = putViewToCanonical(SAMPLE, p1.text, v.id, engine, p1.spans)
  assert(put1.nextDispSource === SAMPLE, `${v.label}: exact byte-for-byte GetPut (${put1.wasmMs.toFixed(2)}ms WASM)`)
  const p2 = projectDispWithLens(put1.nextDispSource, v.id, engine)
  assert(p2.text === p1.text, `${v.label}: PutGet holds`)
  const put2 = putViewToCanonical(put1.nextDispSource, p2.text, v.id, engine, p2.spans)
  assert(put2.nextDispSource === put1.nextDispSource, `${v.label}: PutPut holds`)
}

// Selective Rust edit + new typed def + mid-keystroke PendingHole
const rustProj = projectDispWithLens(SAMPLE, 'rust', engine)
const rustEdited = rustProj.text
  .replace('pub fn swap(f, a, b) { f(b, a) }', 'pub fn swap(f, a, b) { f(a, b) }\npub fn id_val(x: Nat) -> Nat { x }')
  .replace('assert_eq!(not(true), false);', 'assert_eq!(not(true), ')
const rustPut = putViewToCanonical(SAMPLE, rustEdited, 'rust', engine, rustProj.spans)
assert(rustPut.nextDispSource.includes('// Header comment — must survive untouched!'), 'Rust edit preserves header comment')
assert(rustPut.nextDispSource.includes('apply_twice : (Nat -> Nat) -> Nat -> Nat := {f, x} => f(f(x))'), 'Rust edit keeps untouched typed def verbatim')
assert(rustPut.nextDispSource.includes('swap := {f, a, b} => f(a, b)'), 'Rust edit patches swap')
assert(rustPut.nextDispSource.includes('id_val : Nat -> Nat := {x} => x'), 'Rust insert reconstructs Disp type')
assert(rustPut.nextDispSource.includes('raw {\n  secret_helper := {z} => z\n}'), 'Rust edit keeps @disp escape island verbatim')
assert(rustPut.nextDispSource.includes('test not(true) = false'), 'Rust mid-keystroke hole preserves previous test')
assert(rustPut.nextDispSource.includes('test swap({x, y} => x, 1, 2) = 2'), 'Rust mid-keystroke hole keeps following test intact')
assert(rustPut.pendingHoleCount === 1, 'Rust reports exactly 1 PendingHole')

// Untyped Elixir edit on typed Disp function retains Disp type annotation!
const exProj = projectDispWithLens(SAMPLE, 'elixir', engine)
const exEdited = exProj.text.replace('def apply_twice(f, x), do: f(f(x))', 'def apply_twice(f, x), do: f(x)')
const exPut = putViewToCanonical(SAMPLE, exEdited, 'elixir', engine, exProj.spans)
assert(
  exPut.nextDispSource.includes('apply_twice : (Nat -> Nat) -> Nat -> Nat := {f, x} => f(x)'),
  'Elixir untyped edit retains existing Disp type annotation'
)

// Per-item Disp parse error recovery: a missing `)` on one line must NOT break sibling items
const BROKEN_DISP = `// Header comment — preserved byte-for-byte on untouched edits
open use raw "../prelude.disp"

not := {b} => if (b) { false } else { true }
swap := {f, a, b} => f(a,b
nums := [1, 2, 3]

test not(true) = false
test not(false) = true
test swap({x, y} => x, 1, 2) = 2
`
const hsBroken = projectDispWithLens(BROKEN_DISP, 'haskell', engine)
assert(hsBroken.text.includes('not b = if b then false else true'), 'Haskell recovery keeps valid `not` projected')
assert(hsBroken.text.includes('nums = [1, 2, 3]'), 'Haskell recovery keeps valid `nums` projected')
assert(hsBroken.text.includes('{- @disp swap := {f, a, b} => f(a,b -}'), 'Haskell recovery isolates broken `swap` as local @disp island')
const escapeCount = (hsBroken.text.match(/\{- @disp /g) ?? []).length
assert(escapeCount === 1, `Haskell recovery emits exactly 1 local escape island (got ${escapeCount})`)
const hsBrokenPut = putViewToCanonical(BROKEN_DISP, hsBroken.text, 'haskell', engine, hsBroken.spans)
assert(hsBrokenPut.nextDispSource === BROKEN_DISP, 'Haskell recovery preserves exact byte-for-byte GetPut')
const hsBrokenEdited = hsBroken.text.replace('nums = [1, 2, 3]', 'nums = [1, 2, 3, 4]')
const hsBrokenEditPut = putViewToCanonical(BROKEN_DISP, hsBrokenEdited, 'haskell', engine, hsBroken.spans)
assert(
  hsBrokenEditPut.nextDispSource.includes('nums := [1, 2, 3, 4]') &&
    hsBrokenEditPut.nextDispSource.includes('swap := {f, a, b} => f(a,b'),
  'Haskell edit on valid sibling preserves broken Disp line verbatim'
)

// Native `syn_engine.wasm` intra-expression recovery (PR 4/4):
// Deleting `)` in `swap := {f, a, b} => f(a,b` STILL projects `swap f a b = f a b` cleanly
// with inline `missing ')'` metadata and 0 `@disp` escape islands, while keeping GetPut byte-exact!
const synEngine = createSynWasmFromBytes(readFileSync(SYN_WASM_PATH))
const hsSyn = projectDispWithLens(BROKEN_DISP, 'haskell', engine, synEngine)
assert(hsSyn.synRecoveryCount === 1, `syn_engine.wasm recovers 1 missing-delimiter item (got ${hsSyn.synRecoveryCount})`)
assert(hsSyn.text.includes('swap f a b = f a b'), 'syn_engine.wasm projects recovered `swap f a b = f a b` cleanly in Haskell')
assert(!hsSyn.text.includes('@disp'), 'syn_engine.wasm emits 0 @disp escape islands on missing `)`')
const swapSpan = hsSyn.spans.find((s) => s.recoveredMissing && s.recoveredMissing.length > 0)
assert(swapSpan?.recoveredMissing?.[0]?.expected === ')', 'syn_engine.wasm reports exact missing `)` delimiter')
const hsSynPut = putViewToCanonical(BROKEN_DISP, hsSyn.text, 'haskell', engine, hsSyn.spans, synEngine)
assert(hsSynPut.nextDispSource === BROKEN_DISP, 'syn_engine.wasm recovery preserves exact byte-for-byte GetPut')
const hsSynSiblingEdit = hsSyn.text.replace('nums = [1, 2, 3]', 'nums = [1, 2, 3, 4]')
const hsSynSiblingPut = putViewToCanonical(BROKEN_DISP, hsSynSiblingEdit, 'haskell', engine, hsSyn.spans, synEngine)
assert(
  hsSynSiblingPut.nextDispSource.includes('nums := [1, 2, 3, 4]') &&
    hsSynSiblingPut.nextDispSource.includes('swap := {f, a, b} => f(a,b'),
  'syn_engine.wasm sibling edit keeps untouched broken Disp line verbatim'
)
const hsSynHealEdit = hsSyn.text.replace('swap f a b = f a b', 'swap f a b = f b a')
const hsSynHealPut = putViewToCanonical(BROKEN_DISP, hsSynHealEdit, 'haskell', engine, hsSyn.spans, synEngine)
assert(
  hsSynHealPut.nextDispSource.includes('swap := {f, a, b} => f(b, a)'),
  'syn_engine.wasm view edit heals missing `)` back into valid Disp'
)

// Multi-dialect lossless CST round-trip in `syn_engine.wasm`
const pyLossless = synEngine.verifyLossless(
  'python',
  'item',
  'def nums = [1, 2, 3]\n# @disp guard(g) safe := {x} => x\nassert nums = [1, 2, 3]'
)
assert(pyLossless.ok, `syn_engine.wasm Python Tier-3 lossless round-trip (${pyLossless.elapsedMs.toFixed(2)}ms WASM)`)

console.log('\nAll bidirectional lens + syn_engine.wasm checks passed!')
