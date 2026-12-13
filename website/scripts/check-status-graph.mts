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
  type RawGraphSnapshot,
} from '../src/lib/status/canopy.ts'
import type { CredenceModelKey } from '../src/lib/status/credence.ts'

const MODELS: CredenceModelKey[] = ['tm', 'bt', 'blc']
// This snapshot records a dated run of the retired hosts. Check the claims and
// display model against that original evidence. Live graph tests run in Disp.
const GRAPH_SNAPSHOT: RawGraphSnapshot = JSON.parse(
  readFileSync(new URL('../src/lib/status/graph-data.json', import.meta.url), 'utf8'),
)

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
      assert.deepEqual([...assumptions].sort(), ['H_VOPENKA', 'Lean4', 'Rocq9'])
    }
  })
})
