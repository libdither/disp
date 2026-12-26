// Benchmark the live `boot/disp-boot` tree reducer (both native Rust and browser
// WebAssembly `disp_boot.wasm`) on the standard `Nat.add(200, 200)`, `Nat.mul(25, 25)`,
// and `List.reverse(list 40)` workloads and optionally update
// `website/src/lib/status/graph-data.json`'s `benchmarks.liveEvaluators` block.
//
// Usage:
//   npm run bench:evaluators
//   npm run bench:evaluators -- --write [--samples=15] [--boot-bin=/path/to/disp-boot]

import { execFileSync } from 'node:child_process'
import { createHash } from 'node:crypto'
import { existsSync, readFileSync, writeFileSync } from 'node:fs'
import { dirname, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import { performance } from 'node:perf_hooks'
import { DispBootBrowserSession } from '../src/lib/disp/disp-boot-browser.ts'
import type { RawTree } from '../src/lib/disp/protocol.ts'
import { runner } from './native-runner.mts'

const __dirname = dirname(fileURLToPath(import.meta.url))
const REPO_ROOT = resolve(__dirname, '../..')
const GRAPH_FILE = resolve(__dirname, '../src/lib/status/graph-data.json')
const WASM_FILE = resolve(__dirname, '../static/disp_boot.wasm')

interface EvalResult {
  backend: string
  samples: number
  add200Ms: number
  mul25Ms: number
  rev40Ms: number
  totalSteps: number
  addHash: string
  mulHash: string
  revHash: string
}

function sha256(text: string): string {
  return createHash('sha256').update(text).digest('hex')
}

function rawTreeToTernary(tree: RawTree): string {
  const chunks: string[] = []
  const stack: RawTree[] = [tree]
  while (stack.length > 0) {
    const cur = stack.pop()!
    if (cur === 0) {
      chunks.push('0')
    } else if (cur.length === 1) {
      chunks.push('1')
      stack.push(cur[0])
    } else {
      chunks.push('2')
      stack.push(cur[1], cur[0])
    }
  }
  return chunks.join('')
}

function median(values: number[]): number {
  const sorted = [...values].sort((a, b) => a - b)
  const mid = Math.floor(sorted.length / 2)
  const val = sorted.length % 2 === 1 ? sorted[mid]! : (sorted[mid - 1]! + sorted[mid]!) / 2
  return +val.toFixed(3)
}

function runNative(samples: number, explicitBin?: string): EvalResult {
  const targetDir = process.env.CARGO_TARGET_DIR
    ? resolve(REPO_ROOT, process.env.CARGO_TARGET_DIR)
    : resolve(REPO_ROOT, 'boot/disp-boot/target')
  const bin = explicitBin ?? resolve(targetDir, 'release/disp-boot')
  if (!existsSync(bin)) {
    console.log('Building boot/disp-boot release binary…')
    execFileSync(
      'cargo',
      ['build', '--locked', '--release', '--manifest-path', resolve(REPO_ROOT, 'boot/disp-boot/Cargo.toml'), '--bin', 'disp-boot'],
      { cwd: REPO_ROOT, stdio: 'inherit' },
    )
  }
  const stdout = execFileSync(bin, ['bench-eval', `--root=${REPO_ROOT}`, `--samples=${samples}`], {
    cwd: REPO_ROOT,
    encoding: 'utf8',
  }).trim()
  return JSON.parse(stdout) as EvalResult
}

function extractStdTerms(): { addTern: string; mulTern: string; revTern: string } {
  const src = [
    'open use raw "../nat.disp"',
    'open use raw "../list.disp"',
    '_add := Nat.add',
    '_mul := Nat.mul',
    '_rev := reverse',
    '',
  ].join('\n')
  const outcome = runner.run(src, '/lib/tests/__bench_evaluators.disp', false, () => {}, false)
  if (!outcome.ok) {
    throw new Error(`failed to compile stdlib benchmark bindings: ${outcome.error ?? 'unknown error'}`)
  }
  const byName = new Map(outcome.defs.map(d => [d.name, d.h]))
  const extract = (name: string): string => {
    const h = byName.get(name)
    if (h == null) throw new Error(`missing binding ${name}`)
    const raw = runner.rawTree({ handle: h }, 50_000)
    if (raw == null) throw new Error(`term ${name} exceeded node dump budget`)
    return rawTreeToTernary(raw)
  }
  return {
    addTern: extract('_add'),
    mulTern: extract('_mul'),
    revTern: extract('_rev'),
  }
}

function decodeNat(sess: DispBootBrowserSession, h: number): number {
  let n = 0
  let cur = h
  for (;;) {
    const c = sess.classify(cur)
    if (c.tag === 'leaf') return n
    if (c.tag !== 'fork' || sess.classify(c.left).tag !== 'leaf') {
      throw new Error(`expected Nat tree, got ${c.tag}`)
    }
    n++
    cur = c.right
  }
}

function runWasm(samples: number, terms: { addTern: string; mulTern: string; revTern: string }): EvalResult {
  const wasmBytes = new Uint8Array(readFileSync(WASM_FILE)).buffer
  const runOnce = () => {
    const sess = new DispBootBrowserSession(wasmBytes)
    const leaf = sess.leaf()
    const mkNat = (n: number) => {
      let c = leaf
      for (let i = 0; i < n; i++) c = sess.fork(leaf, c)
      return c
    }
    const mkList = (n: number) => {
      let c = leaf
      for (let i = 0; i < n; i++) c = sess.fork(mkNat(i % 5), c)
      return c
    }
    const fAdd = sess.loadTernary(terms.addTern)
    const fMul = sess.loadTernary(terms.mulTern)
    const fRev = sess.loadTernary(terms.revTern)

    const t0 = performance.now()
    const rAdd = sess.apply(sess.apply(fAdd, mkNat(200)), mkNat(200))
    const addMs = performance.now() - t0

    const t1 = performance.now()
    const rMul = sess.apply(sess.apply(fMul, mkNat(25)), mkNat(25))
    const mulMs = performance.now() - t1

    const t2 = performance.now()
    const rRev = sess.apply(fRev, mkList(40))
    const revMs = performance.now() - t2

    const totalSteps = sess.stats().steps

    const gotAdd = decodeNat(sess, rAdd)
    if (gotAdd !== 400) throw new Error(`disp-boot-wasm Nat.add(200,200) expected 400, got ${gotAdd}`)
    const gotMul = decodeNat(sess, rMul)
    if (gotMul !== 625) throw new Error(`disp-boot-wasm Nat.mul(25,25) expected 625, got ${gotMul}`)
    let cur = rRev
    for (let idx = 0; idx < 40; idx++) {
      const c = sess.classify(cur)
      if (c.tag !== 'fork') throw new Error(`disp-boot-wasm reverse(40) ended early at ${idx}`)
      const got = decodeNat(sess, c.left)
      if (got !== idx % 5) throw new Error(`disp-boot-wasm reverse(40)[${idx}] expected ${idx % 5}, got ${got}`)
      cur = c.right
    }
    if (sess.classify(cur).tag !== 'leaf') throw new Error('disp-boot-wasm reverse(40) did not end in nil')
    sess.dispose()
    return { addMs, mulMs, revMs, totalSteps }
  }

  const warm = runOnce()
  const addRuns: number[] = []
  const mulRuns: number[] = []
  const revRuns: number[] = []
  for (let i = 0; i < samples; i++) {
    const r = runOnce()
    if (r.totalSteps !== warm.totalSteps) {
      throw new Error(`disp-boot-wasm non-deterministic steps: ${r.totalSteps} != ${warm.totalSteps}`)
    }
    addRuns.push(r.addMs)
    mulRuns.push(r.mulMs)
    revRuns.push(r.revMs)
  }

  return {
    backend: 'disp-boot-wasm',
    samples,
    add200Ms: median(addRuns),
    mul25Ms: median(mulRuns),
    rev40Ms: median(revRuns),
    totalSteps: warm.totalSteps,
    addHash: sha256(terms.addTern),
    mulHash: sha256(terms.mulTern),
    revHash: sha256(terms.revTern),
  }
}

function main() {
  const args = process.argv.slice(2)
  const write = args.includes('--write')
  const samplesArg = args.find(a => a.startsWith('--samples='))
  const bootBinArg = args.find(a => a.startsWith('--boot-bin='))
  const samples = samplesArg ? Math.max(1, Number.parseInt(samplesArg.slice('--samples='.length), 10)) : 15
  const explicitBin = bootBinArg ? bootBinArg.slice('--boot-bin='.length) : undefined

  const nativeRes = runNative(samples, explicitBin)
  const terms = extractStdTerms()
  const wasmRes = runWasm(samples, terms)

  const termParity =
    nativeRes.addHash === wasmRes.addHash &&
    nativeRes.mulHash === wasmRes.mulHash &&
    nativeRes.revHash === wasmRes.revHash
  const stepParity = nativeRes.totalSteps === wasmRes.totalSteps

  console.log(JSON.stringify({ native: nativeRes, wasm: wasmRes, termParity, stepParity }, null, 2))

  if (write) {
    const revision = execFileSync('git', ['rev-parse', '--short=12', 'HEAD'], {
      cwd: REPO_ROOT,
      encoding: 'utf8',
    }).trim()
    const graph = JSON.parse(readFileSync(GRAPH_FILE, 'utf8'))
    graph.benchmarks.liveEvaluators = {
      recordedAt: new Date().toISOString(),
      revision,
      samples,
      workload:
        'Median of cold-arena runs on live lib/nat.disp (Nat.add 200 200, Nat.mul 25 25) and lib/list.disp (reverse 40), outputs verified.',
      termParity,
      stepParity,
      runs: [
        {
          backend: 'disp-boot-native',
          implTag: 'native-rust',
          note: 'Live native Rust hash-consed reducer (boot/disp-boot, x86-64 release)',
          add200Ms: nativeRes.add200Ms,
          mul25Ms: nativeRes.mul25Ms,
          rev40Ms: nativeRes.rev40Ms,
          totalSteps: nativeRes.totalSteps,
        },
        {
          backend: 'disp-boot-wasm',
          implTag: 'wasm32',
          note: 'Live browser WebAssembly reducer (website/static/disp_boot.wasm, Node V8)',
          add200Ms: wasmRes.add200Ms,
          mul25Ms: wasmRes.mul25Ms,
          rev40Ms: wasmRes.rev40Ms,
          totalSteps: wasmRes.totalSteps,
        },
      ],
    }
    writeFileSync(GRAPH_FILE, JSON.stringify(graph, null, 2) + '\n')
    console.log(`Updated ${GRAPH_FILE} (benchmarks.liveEvaluators)`)
  }
}

main()
