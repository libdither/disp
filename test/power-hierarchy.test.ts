/// Tests for the 10-tier kernel proof-power hierarchy (`seedPowerHierarchy`),
/// minimal axiom-rank anchor cuts (`auditGraph`), and Trust Poset transitive closure (`layoutTrustPoset`).

import { describe, it, expect, afterEach } from "vitest"
import { mkdtempSync, rmSync } from "node:fs"
import { tmpdir } from "node:os"
import { join } from "node:path"
import {
  auditGraph,
  auditNode,
  GraphStore,
  seedPowerHierarchy,
  seedRepoGraph,
  type CheckerNode,
} from "../src/graph/index.js"
import {
  layoutTrustPoset,
  type TrustEdgeIn,
  type TrustEdgeKind,
  type TrustNodeIn,
} from "../website/src/lib/status/cat-layout.js"

const tmpDirs: string[] = []
function makeTempDir(): string {
  const d = mkdtempSync(join(tmpdir(), "disp-power-"))
  tmpDirs.push(d)
  return d
}

afterEach(() => {
  while (tmpDirs.length > 0) {
    rmSync(tmpDirs.pop()!, { recursive: true, force: true })
  }
})

describe("Kernel proof-power hierarchy & minimal anchor cuts", () => {
  it("seeds all 10 power tiers acyclically with exact minimal anchor cuts", () => {
    const store = new GraphStore(makeTempDir())
    const repo = seedRepoGraph(store)
    const power = seedPowerHierarchy(store, repo)

    const rep = auditGraph(store)
    expect(rep.acyclic).toBe(true)
    expect(rep.cycles).toEqual([])

    const anchorLabels = (id: string) =>
      [...auditNode(store, id).logicalAnchors]
        .map(aid => (store.getNode(aid) as CheckerNode | null)?.name ?? aid)
        .sort()

    // Core + 4 computational extension tiers must stay unconditionally anchored to bare [Lean 4, Rocq 9]
    // (neither polluted by higher-axiom branches nor by the unencoded `Lean 4 ⇢ H_TG` implies edge).
    for (const node of [
      repo.checkers.H_PURE,
      repo.checkers.H_BASE,
      repo.checkers.H_IND,
      repo.checkers.H_FULL,
      power.tiers.H_SUPER,
      power.tiers.H_MAHLO,
      power.tiers.H_PI3,
      power.tiers.H_IMPRED,
    ]) {
      expect(auditNode(store, node.id).sound).toBe(true)
      expect(anchorLabels(node.id)).toEqual(["Lean 4", "Rocq 9"])
    }

    // 6 above-ceiling tiers must each get their exact minimal relative-soundness anchor cut.
    const expectedRelative: [keyof typeof power.tiers, string][] = [
      ["H_CLASSICAL", "κ_ω"],
      ["H_TG", "TG"],
      ["H_LC_MAHLO", "Mahlo"],
      ["H_MEAS", "Meas"],
      ["H_WOODIN", "Woodin"],
      ["H_VOPENKA", "VP"],
    ]
    for (const [tierName, ax] of expectedRelative) {
      const node = power.tiers[tierName]
      expect(auditNode(store, node.id).sound).toBe(true)
      expect(anchorLabels(node.id)).toEqual([`Lean 4 + ${ax}`, `Rocq 9 + ${ax}`])
    }

    // Unencoded literature implications exist as `implies` edges (separate from `reduces`).
    const impliesEdges = store.allEdges({ kind: "implies" })
    const hasLeanToTG = impliesEdges.some(
      e => e.src === repo.checkers.lean4.id && e.dst === power.tiers.H_TG.id && e.meta?.relationKind === "implication",
    )
    const hasRocqToTG = impliesEdges.some(
      e => e.src === repo.checkers.rocq9.id && e.dst === power.tiers.H_TG.id && e.meta?.relationKind === "implication",
    )
    expect(hasLeanToTG).toBe(true)
    expect(hasRocqToTG).toBe(true)
  })

  it("computes strictly ascending Hasse layout, Gödel ceiling, and disjoint transitive implications", () => {
    const store = new GraphStore(makeTempDir())
    const repo = seedRepoGraph(store)
    seedPowerHierarchy(store, repo)

    const checkers = store.allNodes("checker") as CheckerNode[]
    const checkerSet = new Set(checkers.map(c => c.id))
    const nodesIn: TrustNodeIn[] = checkers.map(n => {
      const cut = auditNode(store, n.id)
      const meta = n.meta
      return {
        id: n.id,
        label: n.name.startsWith("disp-kernel:") ? "disp-kernel" : n.name === "check_module_eff" ? "check_mod" : n.name,
        kind:
          meta?.powerTier === "axiom-anchor"
            ? "axiom-anchor"
            : meta?.powerTier === "anchor"
              ? "anchor"
              : meta?.powerTier === "relative"
                ? "sound-relative"
                : cut.sound
                  ? "sound"
                  : "refuted",
        shortId: n.id.slice(0, 12),
        anchors: [...cut.logicalAnchors],
        strength: meta?.strength,
        rankLabel: meta?.rankLabel,
        proverBase: meta?.proverBase,
        axiom: meta?.axiom,
      }
    })

    const edgesIn: TrustEdgeIn[] = []
    for (const e of [...store.allEdges({ kind: "reduces" }), ...store.allEdges({ kind: "implies" })]) {
      if (!checkerSet.has(e.src) || !checkerSet.has(e.dst)) continue
      const rel = e.meta?.relationKind
      const kind: TrustEdgeKind =
        e.kind === "implies" || rel === "implication"
          ? "implication"
          : rel === "encoded-relative"
            ? "encoded-relative"
            : "encoded"
      edgesIn.push({ id: e.id, source: e.src, target: e.dst, kind, label: String(e.meta?.note ?? e.kind) })
    }

    const layout = layoutTrustPoset(nodesIn, edgesIn)
    expect(layout.ceilingY).not.toBeNull()

    const byLabel = new Map(layout.nodes.map(n => [n.label, n]))
    // Ascending proof power => strictly decreasing SVG y coordinates
    const spine = [
      "H_PURE",
      "H_BASE",
      "H_IND",
      "H_FULL",
      "H_SUPER",
      "H_MAHLO",
      "H_PI3",
      "H_IMPRED",
      "H_CLASSICAL",
      "H_TG",
      "H_LC_MAHLO",
      "H_MEAS",
      "H_WOODIN",
      "H_VOPENKA",
    ]
    for (let i = 0; i + 1 < spine.length; i++) {
      const lo = byLabel.get(spine[i]!)!
      const hi = byLabel.get(spine[i + 1]!)!
      expect(lo.y).toBeGreaterThan(hi.y)
    }

    // Gödel ceiling sits strictly between H_IMPRED (unconditional) and bare Lean 4 / Rocq 9
    expect(layout.ceilingY!).toBeLessThan(byLabel.get("H_IMPRED")!.y)
    expect(layout.ceilingY!).toBeGreaterThan(byLabel.get("Lean 4")!.y)
    expect(layout.ceilingY!).toBeGreaterThan(byLabel.get("H_CLASSICAL")!.y)

    // Transitive edges are non-empty and strictly disjoint from direct edges
    expect(layout.transitiveEdges.length).toBeGreaterThan(20)
    const directPairs = new Set(edgesIn.map(e => `${e.source}->${e.target}`))
    for (const te of layout.transitiveEdges) {
      expect(te.kind).toBe("transitive")
      expect(directPairs.has(`${te.source}->${te.target}`)).toBe(false)
    }
  })
})
