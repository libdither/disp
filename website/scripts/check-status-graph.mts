import { readFileSync } from 'node:fs'
import assert from 'node:assert/strict'
import { describe, it } from 'node:test'
import {
  CANOPY_TIERS,
  GRAPH_LABEL_TO_CANOPY_ID,
  buildCanopyCatalog,
  buildCanopyEdges,
  computeSoundnessAssumptions,
  deriveGraphEdges,
  getNodeConnections,
  type RawGraphSnapshot,
} from '../src/lib/status/canopy.ts'
import type { CredenceModelKey } from '../src/lib/status/credence.ts'

const MODELS: CredenceModelKey[] = ['tm', 'bt', 'blc']
// This snapshot records a dated run of the retired hosts. Check the claims and
// display model against that original evidence. Live graph tests run in Disp.
const RAW_GRAPH = JSON.parse(
  readFileSync(new URL('../src/lib/status/graph-data.json', import.meta.url), 'utf8'),
)
const GRAPH_SNAPSHOT: RawGraphSnapshot = RAW_GRAPH

describe('Canopy data <-> graph-data.json sync and soundness DAG invariants', () => {
  it('derives all audited soundness proofs, spine steps, incomparables, programs, and refutations from graph-data.json', () => {
    const derived = deriveGraphEdges(GRAPH_SNAPSHOT)
    const has = (kind: string, from: string, to: string) =>
      derived.some(e => e.kind === kind && e.from === from && e.to === to && e.source === 'graph')

    // All 13 consecutive monotone stack inclusions H_PURE -> ... -> H_VOPENKA
    for (let i = 0; i + 1 < CANOPY_TIERS.length; i++) {
      assert.equal(has('stronger', CANOPY_TIERS[i]!.id, CANOPY_TIERS[i + 1]!.id), true)
    }

    // Bare Lean 4 & Rocq 9 unconditionally prove H_FULL & H_IMPRED sound (0 extra axioms)
    assert.equal(has('proves_sound', 'Lean4', 'H_FULL'), true)
    assert.equal(has('proves_sound', 'Rocq9', 'H_FULL'), true)
    assert.equal(has('proves_sound', 'Lean4', 'H_IMPRED'), true)
    assert.equal(has('proves_sound', 'Rocq9', 'H_IMPRED'), true)

    // W-tree Kernel proves audit micro-checkers sound, and never proves itself sound (Gödel 2)
    assert.equal(has('proves_sound', 'H_FULL', 'C_leaf'), true)
    assert.equal(has('proves_sound', 'H_FULL', 'C_stem'), true)
    assert.equal(has('proves_sound', 'H_FULL', 'H_FULL'), false)

    // Literature strict dominance edges recorded in graph-data.json
    assert.equal(has('stronger', 'Lean4', 'H_TG'), true)
    assert.equal(has('stronger', 'Rocq9', 'H_TG'), true)

    // Mutual red-team refutation between C_leaf and C_stem
    assert.equal(has('incomp', 'C_leaf', 'C_stem'), true)

    // Live stdlib programs & caught bugs audited in graph-data.json
    assert.equal(has('certifies', 'H_FULL', 'D_NAT'), true)
    assert.equal(has('certifies', 'H_BASE', 'D_CODEC'), true)
    assert.equal(has('certifies', 'H_IND', 'D_FAST'), true)
    assert.equal(has('refutes', 'H_PURE', 'D_BUGGY'), true)
    assert.equal(has('refutes', 'H_PURE', 'D_SABO'), true)
  })

  it('distinguishes model soundness from comparisons of consistency strength', () => {
    const mahlo = CANOPY_TIERS.find(t => t.id === 'H_MAHLO')!
    const pi3 = CANOPY_TIERS.find(t => t.id === 'H_PI3')!
    const classical = CANOPY_TIERS.find(t => t.id === 'H_CLASSICAL')!
    assert.match(mahlo.desc, /unconditionally/)
    assert.doesNotMatch(mahlo.desc + pi3.desc, /proving .* consistent|proves .* consistent/i)
    assert.match(classical.desc, /relative soundness under OmegaInaccModel/)
    assert.doesNotMatch(classical.desc, /matching full Lean/i)
  })

  it('shows separation and model-relative comparisons in both sidebar directions', () => {
    for (const model of MODELS) {
      const catalog = buildCanopyCatalog(model)
      const edges = buildCanopyEdges(model, GRAPH_SNAPSHOT)
      const connection = (from: string, to: string) => {
        const matches = getNodeConnections(from, model, catalog, edges).filter(c => c.otherId === to)
        assert.equal(matches.length, 1, `${model} ${from} → ${to}`)
        return matches[0]!
      }
      const mahlo = connection('H_MAHLO', 'H_SUPER')
      assert.equal(mahlo.edgeKind, 'stronger')
      assert.match(mahlo.badge, /strictly extends/)
      assert.match(mahlo.note ?? '', /strict separation/)
      assert.match(connection('H_SUPER', 'H_MAHLO').badge, /strictly extended by/)
      for (const c of [connection('Lean4', 'H_CLASSICAL'), connection('H_CLASSICAL', 'Lean4')]) {
        assert.match(c.badge, /reference strength/)
        assert.match(c.note ?? '', /relative to OmegaInaccModel/)
      }
    }
  })

  it('limits the IProp claim to small codes and keeps comparisons out of certification edges', () => {
    const impred = CANOPY_TIERS.find(t => t.id === 'H_IMPRED')!
    assert.match(impred.desc, /SmallType/)
    for (const model of MODELS) {
      const edges = buildCanopyEdges(model, GRAPH_SNAPSHOT)
      const claimed = edges.filter(e => e.kind === 'certifies' && e.from === impred.id)
      assert.equal(claimed.some(e => e.to === 'P_FOM' || e.to === 'P_SCG'), false)
    }
  })

  it('keeps every mapped graph-data.json label anchored to a real node in graph-data.json and the canopy catalog', () => {
    const graphLabels = new Set(GRAPH_SNAPSHOT.nodes.map(n => n.label))
    const catalog = buildCanopyCatalog('tm')
    for (const [label, canopyId] of Object.entries(GRAPH_LABEL_TO_CANOPY_ID)) {
      assert.equal(graphLabels.has(label), true, `Missing label in graph-data.json: ${label}`)
      assert.equal(catalog.has(canopyId), true, `Missing canopy node ID: ${canopyId}`)
    }
  })

  it('has valid endpoints, acyclic proves_sound DAG, and exact unproved assumption roots across all 3 models', () => {
    for (const mk of MODELS) {
      const catalog = buildCanopyCatalog(mk)
      const edges = buildCanopyEdges(mk, GRAPH_SNAPSHOT)

      // Every edge references live catalog landmarks and has no self-loops
      for (const e of edges) {
        assert.equal(catalog.has(e.from), true, `${mk}: missing from ${e.from}`)
        assert.equal(catalog.has(e.to), true, `${mk}: missing to ${e.to}`)
        assert.notEqual(e.from, e.to)
      }

      // proves_sound must be strictly acyclic (Gödel 2)
      const adj = new Map<string, string[]>()
      for (const e of edges) {
        if (e.kind !== 'proves_sound') continue
        const list = adj.get(e.from) ?? []
        list.push(e.to)
        adj.set(e.from, list)
      }
      const visiting = new Set<string>()
      const visited = new Set<string>()
      const checkDfs = (u: string) => {
        if (visited.has(u)) return
        assert.equal(visiting.has(u), false, `Cycle in proves_sound at ${u}`)
        visiting.add(u)
        for (const v of adj.get(u) ?? []) checkDfs(v)
        visiting.delete(u)
        visited.add(u)
      }
      for (const u of adj.keys()) checkDfs(u)

      // Exact ends of soundness chains (unproved trust assumptions)
      const assumptions = computeSoundnessAssumptions(edges)
      assert.deepEqual([...assumptions].sort(), ['Lean4', 'Rocq9'])
    }
  })

  it('includes live boot/disp-boot native and wasm evaluator runs with matching step counts', () => {
    const live = RAW_GRAPH.benchmarks?.liveEvaluators
    assert.ok(live, 'missing benchmarks.liveEvaluators in graph-data.json')
    assert.equal(live.termParity, true)
    assert.equal(live.stepParity, true)
    assert.equal(Array.isArray(live.runs), true)
    const native = live.runs.find((r: { backend: string }) => r.backend === 'disp-boot-native')
    const wasm = live.runs.find((r: { backend: string }) => r.backend === 'disp-boot-wasm')
    assert.ok(native, 'missing disp-boot-native run')
    assert.ok(wasm, 'missing disp-boot-wasm run')
    assert.equal(native.totalSteps, wasm.totalSteps)
    for (const r of [native, wasm]) {
      assert.ok(r.add200Ms > 0 && r.mul25Ms > 0 && r.rev40Ms > 0 && r.totalSteps > 0)
    }
  })
})
