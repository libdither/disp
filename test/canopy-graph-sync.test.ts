import { readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { describe, expect, it } from 'vitest'
import {
  CANOPY_TIERS,
  GRAPH_LABEL_TO_CANOPY_ID,
  buildCanopyCatalog,
  buildCanopyEdges,
  computeSoundnessAssumptions,
  deriveGraphEdges,
  type RawGraphSnapshot,
} from '../src/graph/canopy'
import type { CredenceModelKey } from '../src/graph/credence'

const MODELS: CredenceModelKey[] = ['tm', 'bt', 'blc']
const GRAPH_SNAPSHOT: RawGraphSnapshot = JSON.parse(
  readFileSync(resolve(process.cwd(), 'website/src/lib/status/graph-data.json'), 'utf8'),
)

describe('Canopy data <-> graph-data.json sync and soundness DAG invariants', () => {
  it('derives all audited soundness proofs, spine steps, incomparables, programs, and refutations from graph-data.json', () => {
    const derived = deriveGraphEdges(GRAPH_SNAPSHOT)
    const has = (kind: string, from: string, to: string) =>
      derived.some(e => e.kind === kind && e.from === from && e.to === to && e.source === 'graph')

    // All 13 consecutive monotone stack inclusions H_PURE -> ... -> H_VOPENKA
    for (let i = 0; i + 1 < CANOPY_TIERS.length; i++) {
      expect(has('stronger', CANOPY_TIERS[i]!.id, CANOPY_TIERS[i + 1]!.id)).toBe(true)
    }

    // Bare Lean 4 & Rocq 9 unconditionally prove H_FULL & H_IMPRED sound (0 extra axioms)
    expect(has('proves_sound', 'Lean4', 'H_FULL')).toBe(true)
    expect(has('proves_sound', 'Rocq9', 'H_FULL')).toBe(true)
    expect(has('proves_sound', 'Lean4', 'H_IMPRED')).toBe(true)
    expect(has('proves_sound', 'Rocq9', 'H_IMPRED')).toBe(true)

    // W-tree Kernel proves audit micro-checkers sound, and never proves itself sound (Gödel 2)
    expect(has('proves_sound', 'H_FULL', 'C_leaf')).toBe(true)
    expect(has('proves_sound', 'H_FULL', 'C_stem')).toBe(true)
    expect(has('proves_sound', 'H_FULL', 'H_FULL')).toBe(false)

    // Literature strict dominance edges recorded in graph-data.json
    expect(has('stronger', 'Lean4', 'H_TG')).toBe(true)
    expect(has('stronger', 'Rocq9', 'H_TG')).toBe(true)

    // Mutual red-team refutation between C_leaf and C_stem
    expect(has('incomp', 'C_leaf', 'C_stem')).toBe(true)

    // Live stdlib programs & caught bugs audited in graph-data.json
    expect(has('certifies', 'H_FULL', 'D_NAT')).toBe(true)
    expect(has('certifies', 'H_BASE', 'D_CODEC')).toBe(true)
    expect(has('certifies', 'H_IND', 'D_FAST')).toBe(true)
    expect(has('refutes', 'H_PURE', 'D_BUGGY')).toBe(true)
    expect(has('refutes', 'H_PURE', 'D_SABO')).toBe(true)
  })

  it('keeps every mapped graph-data.json label anchored to a real node in graph-data.json and the canopy catalog', () => {
    const graphLabels = new Set(GRAPH_SNAPSHOT.nodes.map(n => n.label))
    const catalog = buildCanopyCatalog('tm')
    for (const [label, canopyId] of Object.entries(GRAPH_LABEL_TO_CANOPY_ID)) {
      expect(graphLabels.has(label), `Missing label in graph-data.json: ${label}`).toBe(true)
      expect(catalog.has(canopyId), `Missing canopy node ID: ${canopyId}`).toBe(true)
    }
  })

  it('has valid endpoints, acyclic proves_sound DAG, and exact unproved assumption roots across all 3 models', () => {
    for (const mk of MODELS) {
      const catalog = buildCanopyCatalog(mk)
      const edges = buildCanopyEdges(mk, GRAPH_SNAPSHOT)

      // Every edge references live catalog landmarks and has no self-loops
      for (const e of edges) {
        expect(catalog.has(e.from), `${mk}: missing from ${e.from}`).toBe(true)
        expect(catalog.has(e.to), `${mk}: missing to ${e.to}`).toBe(true)
        expect(e.from).not.toBe(e.to)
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
        expect(visiting.has(u), `Cycle in proves_sound at ${u}`).toBe(false)
        visiting.add(u)
        for (const v of adj.get(u) ?? []) checkDfs(v)
        visiting.delete(u)
        visited.add(u)
      }
      for (const u of adj.keys()) checkDfs(u)

      // Exact ends of soundness chains (unproved trust assumptions)
      const assumptions = computeSoundnessAssumptions(edges)
      expect([...assumptions].sort()).toEqual(['H_VOPENKA', 'Lean4', 'Rocq9'])
    }
  })
})
