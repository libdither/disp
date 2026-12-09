// Flywheel build script: compiles `lib/syntax/lens.disp` (`CoreExpr -> FO_IR -> WTModule`)
// into a real WebAssembly 1.0 binary (`website/static/lens_kernel.wasm`) + JSON manifest,
// and verifies exact behavioral equivalence between native WebAssembly execution and Disp's
// tree-calculus evaluator before writing the artifact.

import { createHash } from 'node:crypto'
import { readFileSync, writeFileSync } from 'node:fs'
import { dirname, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import { autoCompileDispFiles } from '../../evaluators/wasm-eval/flywheel/auto-compile.ts'
import { emitMultiExportWasm, instantiateTreeWasm } from '../../src/eval/wasm-emit.ts'
import { wasmEvalAvailable, wasmEvalBackend } from '../../src/eval/wasm-eval.ts'
import type { WasmEvalSession } from '../../src/eval/wasm-eval.ts'
import type { Classification, EvalStats, Session } from '../../src/eval/types.ts'

class FallbackTreeArena implements Session<number> {
  readonly canonicalHandles = true
  private tags: number[] = [-1, 0]
  private a: number[] = [0, 0]
  private b: number[] = [0, 0]
  private stemMap = new Map<number, number>()
  private forkMap = new Map<number, number>()
  private appMemo = new Map<number, number>()
  leaf(): number { return 1 }
  stem(child: number): number {
    let h = this.stemMap.get(child)
    if (h === undefined) {
      h = this.tags.length
      this.tags.push(1); this.a.push(child); this.b.push(0)
      this.stemMap.set(child, h)
    }
    return h
  }
  fork(left: number, right: number): number {
    const key = left * 0x4000000 + right
    let h = this.forkMap.get(key)
    if (h === undefined) {
      h = this.tags.length
      this.tags.push(2); this.a.push(left); this.b.push(right)
      this.forkMap.set(key, h)
    }
    return h
  }
  classify(h: number): Classification<number> {
    const t = this.tags[h]
    if (t === 0) return { tag: 'leaf' }
    if (t === 1) return { tag: 'stem', child: this.a[h] }
    return { tag: 'fork', left: this.a[h], right: this.b[h] }
  }
  equal(x: number, y: number): boolean { return x === y }
  apply(f: number, x: number): number {
    const tf = this.tags[f]
    if (tf === 0) return this.stem(x)
    if (tf === 1) return this.fork(this.a[f], x)
    const p = this.a[f], q = this.b[f]
    const tp = this.tags[p]
    if (tp === 0) return q
    const key = f * 0x4000000 + x
    const cached = this.appMemo.get(key)
    if (cached !== undefined) return cached
    let res: number
    if (tp === 1) {
      res = this.apply(this.apply(this.a[p], x), this.apply(q, x))
    } else {
      const w = this.a[p], y = this.b[p], tx = this.tags[x]
      if (tx === 0) res = w
      else if (tx === 1) res = this.apply(y, this.a[x])
      else res = this.apply(this.apply(q, this.a[x]), this.b[x])
    }
    this.appMemo.set(key, res)
    return res
  }
  loadTernary(s: string): number {
    const stack: number[] = []
    for (let i = s.length - 1; i >= 0; i--) {
      const ch = s[i]
      if (ch === '0') stack.push(1)
      else if (ch === '1') stack.push(this.stem(stack.pop()!))
      else if (ch === '2') { const l = stack.pop()!; const r = stack.pop()!; stack.push(this.fork(l, r)) }
    }
    return stack[0]
  }
  dumpTernary(h: number): string {
    const out: string[] = []
    const go = (x: number) => {
      const t = this.tags[x]
      if (t === 0) out.push('0')
      else if (t === 1) { out.push('1'); go(this.a[x]) }
      else { out.push('2'); go(this.a[x]); go(this.b[x]) }
    }
    go(h)
    return out.join('')
  }
  stats(): EvalStats { return { steps: 0, uniqueNodes: this.tags.length } }
  dispose(): void { this.tags = [-1, 0]; this.a = [0, 0]; this.b = [0, 0]; this.stemMap.clear(); this.forkMap.clear(); this.appMemo.clear() }
}

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO_ROOT = resolve(HERE, '..', '..')
process.chdir(REPO_ROOT)
const LENS_FILE = resolve(REPO_ROOT, 'lib/syntax/lens.disp')
const OUT_WASM = resolve(REPO_ROOT, 'website/static/lens_kernel.wasm')
const OUT_MANIFEST = resolve(REPO_ROOT, 'website/src/lib/disp/lens-wasm-manifest.json')

const TARGET_FNS = new Set([
  'infer_style',
  'ast_normalize',
  'ast_apply_style',
  'retentive_put_items',
  'project_canon_to_view',
  'verify_get_put',
  'retentive_put_node',
  'verify_node_get_put'
])

const ARITIES = new Map<string, number>([
  ['infer_style', 2],
  ['ast_normalize', 1],
  ['ast_apply_style', 2],
  ['retentive_put_items', 3],
  ['project_canon_to_view', 1],
  ['verify_get_put', 1],
  ['retentive_put_node', 3],
  ['verify_node_get_put', 1]
])

// Use native wasm-eval when built, else pure JS hash-consed numeric tree arena
const session = (
  wasmEvalAvailable()
    ? wasmEvalBackend.createSession({ defaultBudget: 500_000_000 })
    : new FallbackTreeArena()
) as unknown as Session<number>

const { compiled, skipped } = autoCompileDispFiles(
  session as unknown as WasmEvalSession,
  [LENS_FILE],
  { filterNames: TARGET_FNS, arities: ARITIES, raw: true }
)

console.log(
  `[lens-wasm] compiled ${compiled.length}/${TARGET_FNS.size} functions:`,
  compiled.map((c) => `${c.name}/${c.arity} (${c.ops} ops)`).join(', ')
)
if (skipped.length > 0) {
  console.error('[lens-wasm] SKIPPED functions:', skipped)
  process.exit(1)
}

const emitted = emitMultiExportWasm(
  compiled.map((c) => ({ name: c.name, module: c.wasmModule }))
)

if (!WebAssembly.validate(emitted.bytes)) {
  throw new Error('[lens-wasm] WebAssembly.validate failed!')
}

// Verify exact native WASM == Disp tree-calculus evaluator agreement on real test inputs!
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
const pair = (a: number, b: number): number => session.fork(a, b)
const bool = (b: boolean): number => (b ? leaf : session.stem(leaf))
const some = (x: number): number => pair(str('Some'), x)
const none = pair(str('None'), leaf)

const citem = (
  id: number,
  name: string,
  kind: string,
  hash: number,
  curried: boolean,
  hasType: boolean,
  isLet: boolean,
  hasPipe: boolean
) =>
  pair(
    str('CItem'),
    list([nat(id), str(name), str(kind), hash, bool(curried), bool(hasType), bool(isLet), bool(hasPipe)])
  )

const vitem = (
  hintId: number | null,
  name: string,
  kind: string,
  ok: boolean,
  hash: number,
  esc: boolean,
  hasType: boolean,
  curried: boolean
) =>
  pair(
    str('VItem'),
    list([
      hintId == null ? none : some(nat(hintId)),
      str(name),
      str(kind),
      bool(ok),
      hash,
      bool(esc),
      bool(hasType),
      bool(curried)
    ])
  )

const byName = new Map(compiled.map((c) => [c.name, c.handle]))
const applyN = (fnH: number, args: number[]): number =>
  args.reduce((acc, a) => session.apply(acc, a), fnH)

// Build realistic module fixture
const items = list([
  citem(0, '', 'open', pair(str('Open'), str('../prelude.disp')), false, false, false, false),
  citem(1, 'not', 'def', pair(str('Def'), nat(101)), false, true, false, false),
  citem(2, 'swap', 'def', pair(str('Def'), nat(102)), true, true, false, false),
  citem(3, '', 'test', pair(str('Test'), nat(103)), false, false, false, false),
  citem(4, '', 'raw', pair(str('Raw'), nat(104)), false, false, false, false)
])

const checkEq = (label: string, fnName: string, args: number[]) => {
  const t0 = performance.now()
  const wasmRes = rt.call(fnName, ...args)
  const wasmMs = performance.now() - t0
  const t1 = performance.now()
  const dispRes = applyN(byName.get(fnName)!, args)
  const dispMs = performance.now() - t1
  if (!session.equal(wasmRes, dispRes)) {
    throw new Error(`[lens-wasm] MISMATCH on ${label} (${fnName})!`)
  }
  console.log(`  OK ${label}: WASM=${wasmMs.toFixed(3)}ms vs Disp=${dispMs.toFixed(3)}ms (exact tree_eq)`)
  return wasmRes
}

const inferredStyle = checkEq('infer_style', 'infer_style', [nat(2), items])
checkEq('verify_get_put', 'verify_get_put', [items])

const editedViews = list([
  vitem(0, '', 'open', true, pair(str('Open'), str('../prelude.disp')), false, false, false),
  vitem(1, 'not', 'def', true, pair(str('Def'), nat(101)), false, true, false),
  vitem(2, 'swap', 'def', true, pair(str('Def'), nat(999)), false, false, false),
  vitem(null, 'double', 'def', true, pair(str('Def'), nat(555)), false, false, false),
  vitem(3, '', 'test', false, leaf, false, false, false),
  vitem(4, '', 'raw', true, pair(str('Raw'), nat(104)), true, false, false)
])
checkEq('retentive_put_items', 'retentive_put_items', [inferredStyle, items, editedViews])

const pipedExpr = pair(
  str('Pipe'),
  list([pair(str('Pipe'), list([pair(str('Var'), str('x')), pair(str('Var'), str('f'))])), pair(str('Var'), str('g'))])
)
const normExpr = checkEq('ast_normalize(pipe)', 'ast_normalize', [pipedExpr])
const pipeStyle = pair(str('Style'), list([nat(2), bool(false), bool(false), bool(true), bool(false)]))
checkEq('ast_apply_style(pipe)', 'ast_apply_style', [pipeStyle, normExpr])

// Sub-item retentive AST/CST node alignment & GetPut parity checks
const plainStyle = pair(str('Style'), list([nat(2), bool(false), bool(false), bool(false), bool(false)]))
const ifOld = pair(
  str('If'),
  list([
    pair(str('Bin'), list([str('=='), pair(str('Var'), str('x')), pair(str('Num'), nat(0))])),
    pair(str('Pipe'), list([pair(str('Var'), str('x')), pair(str('Var'), str('f'))])),
    pair(str('Bin'), list([str('+'), pair(str('Var'), str('y')), pair(str('Num'), nat(1))]))
  ])
)
const ifNew = pair(
  str('If'),
  list([
    pair(str('Bin'), list([str('=='), pair(str('Var'), str('x')), pair(str('Num'), nat(0))])),
    pair(str('App'), list([pair(str('Var'), str('f')), pair(str('Var'), str('x'))])),
    pair(str('Bin'), list([str('+'), pair(str('Var'), str('y')), pair(str('Num'), nat(2))]))
  ])
)
checkEq('verify_node_get_put(if)', 'verify_node_get_put', [ifOld])
checkEq('retentive_put_node(if_same)', 'retentive_put_node', [plainStyle, ifOld, ifOld])
checkEq('retentive_put_node(if_branch_edit)', 'retentive_put_node', [plainStyle, ifOld, ifNew])

const matchOld = pair(
  str('Match'),
  list([
    pair(str('Var'), str('k')),
    list([
      pair(str('Arm'), list([str('On'), pair(str('Num'), nat(1))])),
      pair(str('Arm'), list([str('Off'), pair(str('Num'), nat(0))]))
    ])
  ])
)
const matchNew = pair(
  str('Match'),
  list([
    pair(str('Var'), str('k')),
    list([
      pair(str('Arm'), list([str('Mid'), pair(str('Num'), nat(5))])),
      pair(str('Arm'), list([str('On'), pair(str('Num'), nat(1))])),
      pair(str('Arm'), list([str('Off'), pair(str('Num'), nat(9))]))
    ])
  ])
)
checkEq('verify_node_get_put(match)', 'verify_node_get_put', [matchOld])
checkEq('retentive_put_node(match_arms)', 'retentive_put_node', [plainStyle, matchOld, matchNew])

const lensSha = createHash('sha256').update(readFileSync(LENS_FILE)).digest('hex').slice(0, 16)
const wasmSha = createHash('sha256').update(emitted.bytes).digest('hex').slice(0, 16)

writeFileSync(OUT_WASM, emitted.bytes)
writeFileSync(
  OUT_MANIFEST,
  JSON.stringify(
    {
      source: 'lib/syntax/lens.disp',
      sourceSha: lensSha,
      wasmSha,
      bytes: emitted.bytes.length,
      tconsts: emitted.tconsts,
      exports: Object.fromEntries(
        compiled.map((c) => [c.name, { arity: c.arity, ops: c.ops }])
      )
    },
    null,
    2
  ) + '\n'
)

console.log(
  `[lens-wasm] wrote ${OUT_WASM} (${emitted.bytes.length} bytes, ${emitted.tconsts.length} tconsts, sha=${wasmSha})`
)
