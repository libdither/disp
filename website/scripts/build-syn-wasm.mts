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
import { emitMultiExportWasm, FallbackTreeArena, instantiateTreeWasm } from '../../src/eval/wasm-emit.ts'
import { dumpTreeDag, type TreeConstPayload } from '../../src/eval/wasm-ast.ts'
import { wasmEvalAvailable, wasmEvalBackend } from '../../src/eval/wasm-eval.ts'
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
const COMPACT_FILE = resolve(REPO_ROOT, 'lib/syntax/compact.disp')
const OUT_WASM = resolve(REPO_ROOT, 'website/static/syn_engine.wasm')
const OUT_MANIFEST = resolve(REPO_ROOT, 'website/src/lib/disp/syn-wasm-manifest.json')

const TARGET_FNS = new Set([
  'vm_compile_grammar',
  'vm_lex',
  'vm_parse_slot',
  'vm_parse_items',
  'vm_flatten_green',
  'vm_parse_ast',
  'vm_pretty',
  'vm_complete_at'
])

const ARITIES = new Map<string, number>([
  ['vm_compile_grammar', 5],
  ['vm_lex', 2],
  ['vm_parse_slot', 3],
  ['vm_parse_items', 3],
  ['vm_flatten_green', 1],
  ['vm_parse_ast', 3],
  ['vm_pretty', 3],
  ['vm_complete_at', 3]
])

const session = (
  wasmEvalAvailable()
    ? wasmEvalBackend.createSession({ defaultBudget: 500_000_000 })
    : new FallbackTreeArena()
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

// Load progressive Tier-3 `ext.disp` + `module_syn.disp` + `compact.disp` in the same session to pre-compile dialects
const extDecls = parseProgram(readFileSync(EXT_FILE, 'utf8'), EXT_FILE, {
  session: session as unknown as Session<Tree>
})
const modDecls = parseProgram(readFileSync(MOD_FILE, 'utf8'), MOD_FILE, {
  session: session as unknown as Session<Tree>
})
const compactDecls = parseProgram(readFileSync(COMPACT_FILE, 'utf8'), COMPACT_FILE, {
  session: session as unknown as Session<Tree>
})
const defs = new Map<string, number>()
for (const d of [...extDecls, ...modDecls, ...compactDecls]) {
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
  { id: 'elixir', label: 'Elixir', rawGrammarDef: 'elixir_mod_syn', lineCmt: '#', blockOpen: '', blockClose: '' },
  { id: 'compact', label: 'Compact Disp', rawGrammarDef: 'compact_disp_syn', lineCmt: '//', blockOpen: '/*', blockClose: '*/' },
  { id: 'dense', label: 'LLM-Dense Disp', rawGrammarDef: 'dense_disp_syn', lineCmt: '//', blockOpen: '/*', blockClose: '*/' }
]

const BISYN_SPECS: { id: string; label: string; defName: string; lineCmt: string; blockOpen: string; blockClose: string }[] = [
  { id: 'disp', label: 'Disp BiSyn', defName: 'bisyn_disp_syn', lineCmt: '//', blockOpen: '/*', blockClose: '*/' },
  { id: 'compact', label: 'Compact Disp', defName: 'compact_disp_syn', lineCmt: '//', blockOpen: '/*', blockClose: '*/' },
  { id: 'dense', label: 'LLM-Dense Disp', defName: 'dense_disp_syn', lineCmt: '//', blockOpen: '/*', blockClose: '*/' },
  { id: 'haskell', label: 'Haskell BiSyn', defName: 'bisyn_haskell_syn', lineCmt: '--', blockOpen: '{-', blockClose: '-}' },
  { id: 'rust', label: 'Rust BiSyn', defName: 'bisyn_rust_syn', lineCmt: '//', blockOpen: '/*', blockClose: '*/' },
  { id: 'python', label: 'Python BiSyn', defName: 'bisyn_python_syn', lineCmt: '#', blockOpen: '', blockClose: '' },
  { id: 'scheme', label: 'Scheme BiSyn', defName: 'bisyn_scheme_syn', lineCmt: ';', blockOpen: '', blockClose: '' },
  { id: 'elixir', label: 'Elixir BiSyn', defName: 'bisyn_elixir_syn', lineCmt: '#', blockOpen: '', blockClose: '' }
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

const bisynOut: Record<
  string,
  {
    label: string
    lineCmt: string
    blockOpen: string
    blockClose: string
    table: TreeConstPayload
  }
> = {}
const bisynTables = new Map<string, number>()

for (const spec of BISYN_SPECS) {
  const gtable = checkEq(`vm_compile_grammar(bisyn:${spec.id})`, 'vm_compile_grammar', [
    getDef(spec.defName),
    list([]),
    str(spec.lineCmt),
    str(spec.blockOpen),
    str(spec.blockClose)
  ])
  bisynTables.set(spec.id, gtable)
  bisynOut[spec.id] = {
    label: spec.label,
    lineCmt: spec.lineCmt,
    blockOpen: spec.blockOpen,
    blockClose: spec.blockClose,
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

// First-order reversible `BiSyn` AST parsing, pretty-printing, and cross-dialect transpilation!
const gtBiDisp = bisynTables.get('disp')!
const gtBiHs = bisynTables.get('haskell')!
const gtBiRs = bisynTables.get('rust')!
const gtBiPy = bisynTables.get('python')!
const gtBiScm = bisynTables.get('scheme')!
const gtBiEx = bisynTables.get('elixir')!
const gtBiCmp = bisynTables.get('compact')!
const gtBiDns = bisynTables.get('dense')!

const biExpr = '{ x } => { let y := x + 1; if (y == 0) { 1 } else { inc (y * 2) } }'
const tBiExpr = checkEq('vm_lex(bisyn:disp expr)', 'vm_lex', [gtBiDisp, str(biExpr)])
const pBiExpr = checkEq('vm_parse_ast(bisyn:disp expr)', 'vm_parse_ast', [gtBiDisp, str('expr'), tBiExpr])
const pBiPair = session.classify!(pBiExpr) as { tag: 'fork'; left: number; right: number }
if (decodeStr(pBiPair.left) !== 'Ok') throw new Error('[syn-wasm] vm_parse_ast failed on bisyn:disp expr!')
const astBiExpr = (session.classify!(pBiPair.right) as { tag: 'fork'; left: number; right: number }).left

for (const [name, gt] of [
  ['haskell', gtBiHs],
  ['rust', gtBiRs],
  ['python', gtBiPy],
  ['scheme', gtBiScm],
  ['elixir', gtBiEx],
  ['compact', gtBiCmp],
  ['dense', gtBiDns],
  ['disp', gtBiDisp]
] as const) {
  const prH = checkEq(`vm_pretty(bisyn:${name})`, 'vm_pretty', [gt, str('expr'), astBiExpr])
  const prC = session.classify!(prH) as { tag: 'fork'; left: number; right: number }
  if (decodeStr(prC.left) !== 'Ok') throw new Error(`[syn-wasm] vm_pretty failed on ${name}!`)
  const rendered = decodeStr(prC.right)
  const reLex = checkEq(`vm_lex(bisyn:${name} roundtrip)`, 'vm_lex', [gt, str(rendered)])
  const reParse = checkEq(`vm_parse_ast(bisyn:${name} roundtrip)`, 'vm_parse_ast', [gt, str('expr'), reLex])
  const reC = session.classify!(reParse) as { tag: 'fork'; left: number; right: number }
  if (decodeStr(reC.left) !== 'Ok') throw new Error(`[syn-wasm] roundtrip vm_parse_ast failed on ${name}: ${rendered}`)
  const reAst = (session.classify!(reC.right) as { tag: 'fork'; left: number; right: number }).left
  if (!session.equal!(reAst, astBiExpr)) {
    throw new Error(`[syn-wasm] AST roundtrip mismatch on ${name}: ${rendered}`)
  }
}

// Grammar-derived cursor autocomplete (`vm_complete_at`) exact WASM == Disp tree_eq checks
for (const [label, gt, prefix, mustInclude] of [
  ['compact:if', gtBiCmp, 'if b ', '?'],
  ['haskell:if', gtBiHs, 'if b ', 'then'],
  ['rust:if-else', gtBiRs, 'if b { 1 } ', 'else'],
  ['elixir:fn', gtBiEx, 'fn x ', '->'],
  ['dense:expr', gtBiDns, '', '?']
] as const) {
  const toksH = checkEq(`vm_lex(complete:${label})`, 'vm_lex', [gt, str(prefix)])
  const compH = checkEq(`vm_complete_at(${label})`, 'vm_complete_at', [gt, str('expr'), toksH])
  const expected = decodeList(compH).map((x) => decodeStr(x))
  if (!expected.includes(mustInclude)) {
    throw new Error(`[syn-wasm] vm_complete_at(${label}) missing '${mustInclude}': got [${expected.join(', ')}]`)
  }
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
  dialects: dialectsOut,
  bisyn: bisynOut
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
