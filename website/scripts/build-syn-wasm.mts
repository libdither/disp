// Flywheel build script: compiles `lib/syntax/vm.disp` (`CoreExpr -> FO_IR -> WTModule`)
// into a real WebAssembly 1.0 binary (`website/static/syn_engine.wasm`) + JSON manifest
// (`website/src/lib/disp/syn-wasm-manifest.json`) with pre-compiled progressive Tier-3
// `GrammarTable` DAG payloads for Disp, Haskell, Rust, Python, Scheme, and Elixir.
//
// Verifies exact `tree_eq` agreement between native WebAssembly execution and Disp's
// tree-calculus evaluator across all 5 exports before writing the artifacts.

import { createHash } from 'node:crypto'
import { readFileSync, writeFileSync } from 'node:fs'
import { dirname, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import { autoCompileDispFiles } from '../../evaluators/wasm-eval/flywheel/auto-compile.ts'
import { emitMultiExportWasm, instantiateTreeWasm } from '../../src/eval/wasm-emit.ts'
import { dumpTreeDag, type TreeConstPayload } from '../../src/eval/wasm-ast.ts'
import { rustEagerNativeAvailable, rustEagerNativeBackend } from '../../src/eval/rust-eager-native.ts'
import { eagerBackend } from '../../src/eval/eager.ts'
import { parseProgram } from '../../src/compile.ts'
import type { WasmEvalSession } from '../../src/eval/wasm-eval.ts'
import type { Session } from '../../src/eval/types.ts'
import type { Tree } from '../../src/eval/eager.ts'

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO_ROOT = resolve(HERE, '..', '..')
process.chdir(REPO_ROOT)

const VM_FILE = resolve(REPO_ROOT, 'lib/syntax/vm.disp')
const EXT_FILE = resolve(REPO_ROOT, 'lib/syntax/ext.disp')
const MOD_FILE = resolve(REPO_ROOT, 'lib/syntax/module_syn.disp')
const OUT_WASM = resolve(REPO_ROOT, 'website/static/syn_engine.wasm')
const OUT_MANIFEST = resolve(REPO_ROOT, 'website/src/lib/disp/syn-wasm-manifest.json')

const TARGET_FNS = new Set([
  'vm_compile_grammar',
  'vm_lex',
  'vm_parse_slot',
  'vm_parse_items',
  'vm_flatten_green'
])

const ARITIES = new Map<string, number>([
  ['vm_compile_grammar', 5],
  ['vm_lex', 2],
  ['vm_parse_slot', 3],
  ['vm_parse_items', 3],
  ['vm_flatten_green', 1]
])

const session = (
  rustEagerNativeAvailable()
    ? rustEagerNativeBackend.createSession({ defaultBudget: 500_000_000 })
    : eagerBackend.createSession({ defaultBudget: 500_000_000 })
) as unknown as Session<number>

const { compiled, skipped } = autoCompileDispFiles(
  session as unknown as WasmEvalSession,
  [VM_FILE],
  { filterNames: TARGET_FNS, arities: ARITIES, raw: true }
)

console.log(
  `[syn-wasm] compiled ${compiled.length}/${TARGET_FNS.size} functions:`,
  compiled.map((c) => `${c.name}/${c.arity} (${c.ops} ops)`).join(', ')
)
if (skipped.length > 0) {
  console.error('[syn-wasm] SKIPPED functions:', skipped)
  process.exit(1)
}

const emitted = emitMultiExportWasm(
  compiled.map((c) => ({ name: c.name, module: c.wasmModule }))
)

if (!WebAssembly.validate(emitted.bytes)) {
  throw new Error('[syn-wasm] WebAssembly.validate failed!')
}

const rt = instantiateTreeWasm(emitted.bytes, emitted.tconsts, session)
const leaf = session.leaf()
const nat = (n: number): number => {
  let h = leaf
  for (let i = 0; i < n; i++) h = session.fork(leaf, h)
  return h
}
const list = (xs: number[]): number => {
  let h = leaf
  for (let i = xs.length - 1; i >= 0; i--) h = session.fork(xs[i], h)
  return h
}
const str = (s: string): number => list([...s].map((c) => nat(c.codePointAt(0)!)))
const decodeNat = (h: number): number => {
  let n = 0
  let cur = h
  while (true) {
    const c = session.classify!(cur)
    if (c.tag !== 'fork') return n
    n++
    cur = c.right
  }
}
const decodeList = (h: number): number[] => {
  const out: number[] = []
  let cur = h
  while (true) {
    const c = session.classify!(cur)
    if (c.tag !== 'fork') return out
    out.push(c.left)
    cur = c.right
  }
}
const decodeStr = (h: number): string =>
  String.fromCodePoint(...decodeList(h).map((x) => decodeNat(x)))

const byName = new Map(compiled.map((c) => [c.name, c.handle]))
const applyN = (fnH: number, args: number[]): number =>
  args.reduce((acc, a) => session.apply(acc, a), fnH)

const checkEq = (label: string, fnName: string, args: number[]): number => {
  const t0 = performance.now()
  const wasmRes = rt.call(fnName, ...args)
  const wasmMs = performance.now() - t0
  const t1 = performance.now()
  const dispRes = applyN(byName.get(fnName)!, args)
  const dispMs = performance.now() - t1
  if (!session.equal!(wasmRes, dispRes)) {
    throw new Error(`[syn-wasm] MISMATCH on ${label} (${fnName})!`)
  }
  console.log(`  OK ${label}: WASM=${wasmMs.toFixed(3)}ms vs Disp=${dispMs.toFixed(3)}ms (exact tree_eq)`)
  return wasmRes
}

// Load progressive Tier-3 `ext.disp` + `module_syn.disp` in the same session to pre-compile dialects
const extDecls = parseProgram(readFileSync(EXT_FILE, 'utf8'), EXT_FILE, {
  session: session as unknown as Session<Tree>
})
const modDecls = parseProgram(readFileSync(MOD_FILE, 'utf8'), MOD_FILE, {
  session: session as unknown as Session<Tree>
})
const defs = new Map<string, number>()
for (const d of [...extDecls, ...modDecls]) {
  if (d.kind === 'Def') defs.set(d.name, d.tree as unknown as number)
}

const getDef = (name: string): number => {
  const h = defs.get(name)
  if (h === undefined) throw new Error(`[syn-wasm] missing def '${name}'`)
  return h
}

const tier3Exts = getDef('tier3_exts')
const carveProg = getDef('carve_progressive')
const collectExtTokens = getDef('collect_ext_tokens')
const extNameFn = getDef('ext_name')
const extTierFn = getDef('ext_tier')
const extraExtSyms = applyN(collectExtTokens, [tier3Exts])

const extManifest = decodeList(tier3Exts).map((e) => ({
  name: decodeStr(applyN(extNameFn, [e])),
  tier: decodeNat(applyN(extTierFn, [e]))
}))

interface DialectSpec {
  id: string
  label: string
  handlerDef?: string
  rawGrammarDef?: string
  lineCmt: string
  blockOpen: string
  blockClose: string
}

const DIALECT_SPECS: DialectSpec[] = [
  { id: 'disp', label: 'Disp (Tier 3)', handlerDef: 'disp_ext_handlers', lineCmt: '//', blockOpen: '/*', blockClose: '*/' },
  { id: 'haskell', label: 'Haskell (Tier 3)', handlerDef: 'haskell_ext_handlers', lineCmt: '--', blockOpen: '{-', blockClose: '-}' },
  { id: 'rust', label: 'Rust (Tier 3)', handlerDef: 'rust_ext_handlers', lineCmt: '//', blockOpen: '/*', blockClose: '*/' },
  { id: 'python', label: 'Python (Tier 3)', handlerDef: 'python_ext_handlers', lineCmt: '#', blockOpen: '', blockClose: '' },
  { id: 'scheme', label: 'Scheme (Tier 3)', handlerDef: 'scheme_ext_handlers', lineCmt: ';', blockOpen: '', blockClose: '' },
  { id: 'elixir', label: 'Elixir', rawGrammarDef: 'elixir_mod_syn', lineCmt: '#', blockOpen: '', blockClose: '' }
]

const dialectsOut: Record<
  string,
  {
    label: string
    lineCmt: string
    blockOpen: string
    blockClose: string
    escapedOps: string[]
    table: TreeConstPayload
  }
> = {}
const compiledTables = new Map<string, number>()

for (const spec of DIALECT_SPECS) {
  let grammarH: number
  let escapedOps: string[] = []
  let extraSymsH = extraExtSyms
  if (spec.handlerDef) {
    const carved = applyN(carveProg, [tier3Exts, getDef(spec.handlerDef), str(spec.lineCmt)])
    const c = session.classify!(carved)
    if (c.tag !== 'fork') throw new Error(`[syn-wasm] bad carve_progressive result for ${spec.id}`)
    grammarH = c.left
    escapedOps = decodeList(c.right).map((x) => decodeStr(x))
  } else {
    grammarH = getDef(spec.rawGrammarDef!)
    extraSymsH = list([])
  }
  const gtable = checkEq(`vm_compile_grammar(${spec.id})`, 'vm_compile_grammar', [
    grammarH,
    extraSymsH,
    str(spec.lineCmt),
    str(spec.blockOpen),
    str(spec.blockClose)
  ])
  compiledTables.set(spec.id, gtable)
  dialectsOut[spec.id] = {
    label: spec.label,
    lineCmt: spec.lineCmt,
    blockOpen: spec.blockOpen,
    blockClose: spec.blockClose,
    escapedOps,
    table: dumpTreeDag(session, gtable)
  }
}

// End-to-end exact WASM == Disp tree_eq equivalence suite on real inputs!
const gtDisp = compiledTables.get('disp')!
const gtScm = compiledTables.get('scheme')!
const gtPy = compiledTables.get('python')!

const sDisp = '  // header\n  {x} => if (x) { 1 } else { 2 }  '
const toksDisp = checkEq('vm_lex(disp)', 'vm_lex', [gtDisp, str(sDisp)])
const parseDisp = checkEq('vm_parse_slot(disp valid)', 'vm_parse_slot', [gtDisp, str('expr'), toksDisp])
const cstDisp = (session.classify!(parseDisp) as { tag: 'fork'; left: number; right: number }).left
const flatDisp = checkEq('vm_flatten_green(disp)', 'vm_flatten_green', [cstDisp])
if (decodeStr(flatDisp) !== sDisp) {
  throw new Error('[syn-wasm] lossless flatten mismatch on disp!')
}

// Intra-expression paired-delimiter recovery (`f(x + 1` -> missing `)`)
const sMiss = 'f(x + 1'
const toksMiss = checkEq('vm_lex(disp missing-paren)', 'vm_lex', [gtDisp, str(sMiss)])
const parseMiss = checkEq('vm_parse_slot(disp missing-paren)', 'vm_parse_slot', [gtDisp, str('expr'), toksMiss])
const cstMiss = (session.classify!(parseMiss) as { tag: 'fork'; left: number; right: number }).left
const flatMiss = checkEq('vm_flatten_green(disp missing-paren)', 'vm_flatten_green', [cstMiss])
if (decodeStr(flatMiss) !== sMiss) {
  throw new Error('[syn-wasm] lossless flatten mismatch on disp missing-paren!')
}

// Scheme paired-delimiter recovery (`(+ 1 2` -> missing `)`)
const sScm = '; scheme\n(+ 1 2'
const toksScm = checkEq('vm_lex(scheme missing-paren)', 'vm_lex', [gtScm, str(sScm)])
const parseScm = checkEq('vm_parse_slot(scheme missing-paren)', 'vm_parse_slot', [gtScm, str('expr'), toksScm])
const cstScm = (session.classify!(parseScm) as { tag: 'fork'; left: number; right: number }).left
const flatScm = checkEq('vm_flatten_green(scheme missing-paren)', 'vm_flatten_green', [cstScm])
if (decodeStr(flatScm) !== sScm) {
  throw new Error('[syn-wasm] lossless flatten mismatch on scheme missing-paren!')
}

// Multi-item Tier-3 Disp module with sync error recovery
const sMod = [
  'data Flag := On | Off',
  'nums := [1, 2, 3]',
  '@@oops',
  'pick := {k} => match k { On => 1 Off => 0 }',
  'test pick(On) = 1'
].join('\n')
const toksMod = checkEq('vm_lex(disp tier3 module)', 'vm_lex', [gtDisp, str(sMod)])
const parseMod = checkEq('vm_parse_items(disp tier3 sync)', 'vm_parse_items', [gtDisp, str('item'), toksMod])
const cstMod = (session.classify!(parseMod) as { tag: 'fork'; left: number; right: number }).left
const flatMod = checkEq('vm_flatten_green(disp tier3 module)', 'vm_flatten_green', [cstMod])
if (decodeStr(flatMod) !== sMod) {
  throw new Error('[syn-wasm] lossless flatten mismatch on disp tier3 module!')
}

// Python Tier-3 with automatic `@disp` escape cokernel island
const sPy = [
  'def nums = [1, 2, 3]',
  '# @disp guard(g) safe := {x} => x',
  'assert nums = [1, 2, 3]'
].join('\n')
const toksPy = checkEq('vm_lex(python tier3 escape)', 'vm_lex', [gtPy, str(sPy)])
const parsePy = checkEq('vm_parse_items(python tier3 escape)', 'vm_parse_items', [gtPy, str('item'), toksPy])
const cstPy = (session.classify!(parsePy) as { tag: 'fork'; left: number; right: number }).left
const flatPy = checkEq('vm_flatten_green(python tier3 escape)', 'vm_flatten_green', [cstPy])
if (decodeStr(flatPy) !== sPy) {
  throw new Error('[syn-wasm] lossless flatten mismatch on python tier3 escape!')
}

const vmSha = createHash('sha256').update(readFileSync(VM_FILE)).digest('hex').slice(0, 16)
const wasmSha = createHash('sha256').update(emitted.bytes).digest('hex').slice(0, 16)

const manifestObj = {
  source: 'lib/syntax/vm.disp',
  sourceSha: vmSha,
  wasmSha,
  bytes: emitted.bytes.length,
  exports: Object.fromEntries(compiled.map((c) => [c.name, { arity: c.arity, ops: c.ops }])),
  extensions: extManifest,
  tconsts: emitted.tconsts,
  dialects: dialectsOut
}
// Keep top-level fields readable while keeping dense DAG arrays single-line (~139 KB vs 807 KB)
const manifestJson =
  '{\n' +
  Object.entries(manifestObj)
    .map(([k, v]) => `  ${JSON.stringify(k)}: ${JSON.stringify(v)}`)
    .join(',\n') +
  '\n}\n'

writeFileSync(OUT_WASM, emitted.bytes)
writeFileSync(OUT_MANIFEST, manifestJson)

console.log(
  `[syn-wasm] wrote ${OUT_WASM} (${emitted.bytes.length} bytes, ${emitted.tconsts.length} tconsts, ${Object.keys(dialectsOut).length} precompiled dialects, sha=${wasmSha})`
)
session.dispose()
