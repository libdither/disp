// Verifies bidirectional retentive projection (`lens-wasm.ts` + `bidirectional-lens.ts`)
// across all 5 external views (Haskell, Rust, Python, Scheme, Elixir) against `lens_kernel.wasm`.

import { readFileSync } from 'node:fs'
import { dirname, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import { createLensWasmFromBytes, summarizeNodePatch, type SharedAst } from '../src/lib/disp/lens-wasm.ts'
import { createSynWasmFromBytes } from '../src/lib/disp/syn-wasm.ts'
import {
  parseViewExpr,
  prettySharedAstWithSyn,
  projectDispWithLens,
  putViewToCanonical,
  transpileExprWithSyn
} from '../src/lib/editor/bidirectional-lens.ts'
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

const reducer = readFileSync(resolve(HERE, '../static/disp_boot.wasm'))
const engine = createLensWasmFromBytes(readFileSync(WASM_PATH), reducer)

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
const synEngine = createSynWasmFromBytes(readFileSync(SYN_WASM_PATH), reducer)
const showcase = readFileSync(resolve(HERE, '../../examples/showcase.disp'), 'utf8')
for (const { id, label } of SYNTAX_VIEWS) {
  const view = projectDispWithLens(showcase, id, engine, synEngine)
  assert(!view.text.includes('@sugar:'), `${label}: no internal compiler names in the homepage example`)
  assert(putViewToCanonical(showcase, view.text, id, engine, view.spans).nextDispSource === showcase,
    `${label}: opening the showcase preserves the whole program`)
}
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

// ---- Sub-item retentive AST/CST node alignment (`lens_kernel.wasm` 8-export API) ----
const plainStyle = { indent: 2, curried: false, typedSigs: false, pipeStyle: false, useLet: false }
const ifOldAst: SharedAst = {
  tag: 'If',
  cond: { tag: 'Bin', op: '==', l: { tag: 'Var', name: 'x' }, r: { tag: 'Num', n: 0 } },
  then: { tag: 'Pipe', x: { tag: 'Var', name: 'x' }, f: { tag: 'Var', name: 'inc' } },
  els: { tag: 'Bin', op: '+', l: { tag: 'Var', name: 'y' }, r: { tag: 'Num', n: 1 } }
}
const ifNewAst: SharedAst = {
  tag: 'If',
  cond: { tag: 'Bin', op: '==', l: { tag: 'Var', name: 'x' }, r: { tag: 'Num', n: 0 } },
  then: { tag: 'App', f: { tag: 'Var', name: 'inc' }, x: { tag: 'Var', name: 'x' } },
  els: { tag: 'Bin', op: '+', l: { tag: 'Var', name: 'y' }, r: { tag: 'Num', n: 2 } }
}

const nodeGp = engine.verifyNodeGetPut(ifOldAst)
assert(nodeGp.ok, `lens_kernel.wasm verify_node_get_put(If) = true (${nodeGp.elapsedMs.toFixed(2)}ms WASM)`)

const keepSelf = engine.retentivePutNode(plainStyle, ifOldAst, ifOldAst)
assert(keepSelf.patch.kind === 'KeepNode', 'lens_kernel.wasm retentivePutNode(n, n) returns KeepNode')

const branchEdit = engine.retentivePutNode(plainStyle, ifOldAst, ifNewAst)
assert(branchEdit.patch.kind === 'PatchChildren' && branchEdit.patch.tag === 'If', 'retentivePutNode emits PatchChildren("If") on single-branch edit')
if (branchEdit.patch.kind === 'PatchChildren') {
  assert(branchEdit.patch.children[0].kind === 'KeepNode', 'If cond stays KeepNode')
  assert(
    branchEdit.patch.children[1].kind === 'KeepNode' && branchEdit.patch.children[1].oldNode.tag === 'Pipe',
    'If then branch stays KeepNode preserving original Pipe idiom'
  )
  assert(
    branchEdit.patch.children[2].kind === 'PatchChildren' && branchEdit.patch.children[2].tag === 'Bin',
    'If else branch recurses into PatchChildren("Bin")'
  )
}
const branchSummary = summarizeNodePatch(branchEdit.patch)
assert(
  branchSummary.keptNodes === 3 && branchSummary.replacedNodes === 1,
  `If single-branch edit keeps 3 sub-nodes and replaces 1 (got kept=${branchSummary.keptNodes}, replaced=${branchSummary.replacedNodes})`
)

// Match arm alignment: untouched arm stays KeepNode, edited arm patches body, new arm inserts cleanly
const matchOldAst: SharedAst = {
  tag: 'Match',
  scrut: { tag: 'Var', name: 'flag' },
  arms: [
    { tag: 'Arm', pat: 'On', body: { tag: 'Num', n: 1 } },
    { tag: 'Arm', pat: 'Off', body: { tag: 'Num', n: 0 } }
  ]
}
const matchNewAst: SharedAst = {
  tag: 'Match',
  scrut: { tag: 'Var', name: 'flag' },
  arms: [
    { tag: 'Arm', pat: 'Mid', body: { tag: 'Num', n: 5 } },
    { tag: 'Arm', pat: 'On', body: { tag: 'Num', n: 1 } },
    { tag: 'Arm', pat: 'Off', body: { tag: 'Num', n: 9 } }
  ]
}
assert(engine.verifyNodeGetPut(matchOldAst).ok, 'lens_kernel.wasm verify_node_get_put(Match) = true')
const matchPatch = engine.retentivePutNode(plainStyle, matchOldAst, matchNewAst)
assert(
  matchPatch.patch.kind === 'PatchChildren' &&
    matchPatch.patch.tag === 'Match' &&
    matchPatch.patch.children[0].kind === 'KeepNode' &&
    matchPatch.patch.children[1].kind === 'InsertNode' &&
    matchPatch.patch.children[2].kind === 'KeepNode' &&
    matchPatch.patch.children[3].kind === 'PatchChildren',
  'retentivePutNode aligns Match arms by key (KeepNode on On, InsertNode on Mid, PatchChildren on Off)'
)

// End-to-end sub-item retentive edit through `putViewToCanonical`:
// Editing ONLY the `else` branch in Haskell preserves the untouched `then` branch (`x |> inc`) verbatim in Disp!
const PIPE_BRANCH_DISP = `choose := {b, x, y} => if (b) { x |> inc } else { f(y) }\n`
const pipeProj = projectDispWithLens(PIPE_BRANCH_DISP, 'haskell', engine, synEngine)
const pipeEdited = pipeProj.text.replace('f y', 'g y')
const pipePut = putViewToCanonical(PIPE_BRANCH_DISP, pipeEdited, 'haskell', engine, pipeProj.spans, synEngine)
assert(
  pipePut.nextDispSource.includes('if (b) { x |> inc } else { g(y) }'),
  `putViewToCanonical preserves untouched \`x |> inc\` branch byte-for-byte when only \`else\` branch changes (got '${pipePut.nextDispSource.trim()}')`
)
assert(
  pipePut.subItemKeptNodes >= 3 && pipePut.subItemReplacedNodes === 1,
  `putViewToCanonical reports sub-item KeepNode metadata (kept=${pipePut.subItemKeptNodes}, replaced=${pipePut.subItemReplacedNodes})`
)
assert(
  pipePut.reports[0]?.nodePatch?.kind === 'PatchChildren',
  'PatchItemReport surfaces sub-item nodePatch from lens_kernel.wasm'
)
assert(
  pipePut.synBiSynParseCount >= 1,
  `putViewToCanonical parsed Haskell expression via syn_engine.wasm BiSyn (hits=${pipePut.synBiSynParseCount})`
)

// ---- `syn_engine.wasm` BiSyn `parseAst` + `pretty` / `transpile` round-trip via `bidirectional-lens.ts` ----
const hsExprSrc = 'if x == 0 then inc x else y + 2'
const parsedFromHs = parseViewExpr(hsExprSrc, 'haskell', synEngine)
const dispFromSyn = prettySharedAstWithSyn(parsedFromHs, 'disp', synEngine)
assert(
  dispFromSyn === 'if (x == 0) { inc(x) } else { y + 2 }',
  `prettySharedAstWithSyn -> disp matches canonical Disp (got '${dispFromSyn}')`
)
const scmFromSyn = prettySharedAstWithSyn(parsedFromHs, 'scheme', synEngine)
assert(
  scmFromSyn === '(if (== x 0) (inc x) (+ y 2))',
  `prettySharedAstWithSyn -> scheme matches S-expr (got '${scmFromSyn}')`
)
const compactFromSyn = prettySharedAstWithSyn(parsedFromHs, 'compact', synEngine)
const denseFromSyn = prettySharedAstWithSyn(parsedFromHs, 'dense', synEngine)
assert(
  compactFromSyn === 'if x == 0 ? inc x : y + 2' && denseFromSyn === '? == x 0 @ inc x + y 2',
  `prettySharedAstWithSyn -> compact/dense (${compactFromSyn} | ${denseFromSyn})`
)

const roundTripRing = transpileExprWithSyn(hsExprSrc, 'haskell', 'dense', synEngine)
assert(roundTripRing.ok, 'transpileExprWithSyn haskell -> dense succeeds')
const backToHs = roundTripRing.ok
  ? transpileExprWithSyn(roundTripRing.text, 'dense', 'haskell', synEngine)
  : roundTripRing
assert(backToHs.ok && backToHs.text === hsExprSrc, 'transpileExprWithSyn haskell -> dense -> haskell round-trips identically')
const backToDisp = roundTripRing.ok
  ? transpileExprWithSyn(roundTripRing.text, 'dense', 'disp', synEngine)
  : roundTripRing
assert(
  backToDisp.ok && backToDisp.text === 'if (x == 0) { inc(x) } else { y + 2 }',
  `transpileExprWithSyn dense -> disp produces valid Disp (got '${backToDisp.ok ? backToDisp.text : backToDisp.error}')`
)

// APL, Shell, Forth, and Math views project cleanly and round-trip edits while preserving untouched items & `@disp` islands
const aplProj = projectDispWithLens(SAMPLE, 'apl', engine, synEngine)
assert(
  aplProj.text.includes('not ← {b ⊢ b: false ⋄ true}'),
  `APL view projects \`not\` cleanly (got '${aplProj.text.split('\n').find((l) => l.includes('not'))}')`
)
const aplEdited = aplProj.text.replace('swap ← {f a b ⊢ f b a}', 'swap ← {f a b ⊢ f a b}')
const aplPut = putViewToCanonical(SAMPLE, aplEdited, 'apl', engine, aplProj.spans, synEngine)
assert(
  aplPut.nextDispSource.includes('// Header comment — must survive untouched!') &&
    aplPut.nextDispSource.includes('apply_twice : (Nat -> Nat) -> Nat -> Nat := {f, x} => f(f(x))') &&
    aplPut.nextDispSource.includes('swap := {f, a, b} => f(a, b)') &&
    aplPut.nextDispSource.includes('raw {\n  secret_helper := {z} => z\n}'),
  'APL view edit patches swap while preserving untouched lines and @disp island'
)

const shProj = projectDispWithLens(SAMPLE, 'shell', engine, synEngine)
assert(
  shProj.text.includes('not() { local b=$1; if $b; then echo false; else echo true; fi; }'),
  `Shell view projects \`not\` cleanly (got '${shProj.text.split('\n').find((l) => l.includes('not'))}')`
)
const shEdited = shProj.text.replace('swap() { local f=$1 a=$2 b=$3; $f $b $a; }', 'swap() { local f=$1 a=$2 b=$3; $f $a $b; }')
const shPut = putViewToCanonical(SAMPLE, shEdited, 'shell', engine, shProj.spans, synEngine)
assert(
  shPut.nextDispSource.includes('// Header comment — must survive untouched!') &&
    shPut.nextDispSource.includes('apply_twice : (Nat -> Nat) -> Nat -> Nat := {f, x} => f(f(x))') &&
    shPut.nextDispSource.includes('swap := {f, a, b} => f(a, b)') &&
    shPut.nextDispSource.includes('raw {\n  secret_helper := {z} => z\n}'),
  'Shell view edit patches swap while preserving untouched lines and @disp island'
)

const forthProj = projectDispWithLens(SAMPLE, 'forth', engine, synEngine)
assert(
  forthProj.text.includes(': not ( b -- )  b if false else true then ;'),
  `Forth view projects \`not\` cleanly (got '${forthProj.text.split('\n').find((l) => l.includes('not'))}')`
)
const forthEdited = forthProj.text.replace(': swap ( f a b -- )  b a f ;', ': swap ( f a b -- )  a b f ;')
const forthPut = putViewToCanonical(SAMPLE, forthEdited, 'forth', engine, forthProj.spans, synEngine)
assert(
  forthPut.nextDispSource.includes('// Header comment — must survive untouched!') &&
    forthPut.nextDispSource.includes('apply_twice : (Nat -> Nat) -> Nat -> Nat := {f, x} => f(f(x))') &&
    forthPut.nextDispSource.includes('swap := {f, a, b} => f(a, b)') &&
    forthPut.nextDispSource.includes('raw {\n  secret_helper := {z} => z\n}'),
  'Forth view edit patches swap while preserving untouched lines and @disp island'
)

const mathProj = projectDispWithLens(SAMPLE, 'math', engine, synEngine)
assert(
  mathProj.text.includes('not ≜ b ↦ (false if b, true otherwise)'),
  `Math view projects \`not\` cleanly (got '${mathProj.text.split('\n').find((l) => l.includes('not'))}')`
)
const mathEdited = mathProj.text.replace('swap ≜ (f, a, b) ↦ f(b, a)', 'swap ≜ (f, a, b) ↦ f(a, b)')
const mathPut = putViewToCanonical(SAMPLE, mathEdited, 'math', engine, mathProj.spans, synEngine)
assert(
  mathPut.nextDispSource.includes('// Header comment — must survive untouched!') &&
    mathPut.nextDispSource.includes('apply_twice : (Nat -> Nat) -> Nat -> Nat := {f, x} => f(f(x))') &&
    mathPut.nextDispSource.includes('swap := {f, a, b} => f(a, b)') &&
    mathPut.nextDispSource.includes('raw {\n  secret_helper := {z} => z\n}'),
  'Math view edit patches swap while preserving untouched lines, types, and @disp island'
)

// Binary operator projection & round-trip across ALL external views (no `@sugar:*` leaks!)
const BINOP_DISP = `// Arithmetic & equality ops
inc := {x} => x + 1
zero_or_inc := {x} => if (x == 0) { 1 } else { x |> inc }
`
for (const v of SYNTAX_VIEWS) {
  if (v.id === 'disp') continue
  const bp = projectDispWithLens(BINOP_DISP, v.id, engine, synEngine)
  assert(!bp.text.includes('@sugar:'), `${v.label}: no raw @sugar: leakage in binary ops`)
  const bput = putViewToCanonical(BINOP_DISP, bp.text, v.id, engine, bp.spans, synEngine)
  assert(
    bput.nextDispSource === BINOP_DISP && bput.pendingHoleCount === 0,
    `${v.label}: binary-op GetPut exact with 0 pending holes`
  )
}

// 13. All 8 BiSyn dialects + grammar-derived `vm_complete_at` cursor autocomplete in `syn_engine.wasm`
for (const d of ['disp', 'compact', 'dense', 'haskell', 'rust', 'python', 'scheme', 'elixir'] as const) {
  assert(synEngine.hasBiSynDialect(d), `syn_engine.wasm exposes BiSyn dialect '${d}'`)
}
for (const [dialect, prefix, expectedTok] of [
  ['compact', 'if b ', '?'],
  ['haskell', 'if b ', 'then'],
  ['rust', 'if b { 1 } ', 'else'],
  ['elixir', 'fn x ', '->'],
  ['dense', '', '?']
] as const) {
  const comp = synEngine.completeAt(dialect, 'expr', prefix, true)
  assert(
    comp.expected.includes(expectedTok),
    `syn_engine.wasm completeAt(${dialect}, '${prefix}') includes '${expectedTok}' (got [${comp.expected.join(', ')}])`
  )
}

console.log('\nAll bidirectional lens + sub-item retentive + syn_engine.wasm checks passed!')
