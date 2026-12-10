/// Tests for the 10-tier kernel proof-power hierarchy (`seedPowerHierarchy`),
/// minimal axiom-rank anchor cuts (`auditGraph`), and Trust Poset transitive closure (`layoutTrustPoset`).

import { describe, it, expect, afterEach } from "vitest"
import { mkdtempSync, rmSync } from "node:fs"
import { tmpdir } from "node:os"
import { join } from "node:path"
import {
  auditGraph,
  auditNode,
  BLC_EXACT_M2,
  BLC_NATIVE,
  BT_EXACT_M2,
  BT_EXACT_M3,
  BT_NATIVE,
  credencePeakStats,
  credenceQuantile,
  densityCells,
  evaluateTrustMorph,
  getCredenceColumns,
  GraphStore,
  layoutTrustPoset,
  layoutTrustSpine,
  seedPowerHierarchy,
  seedRepoGraph,
  tierCdf,
  type CheckerNode,
  type TrustEdgeIn,
  type TrustEdgeKind,
  type TrustNodeIn,
} from "../src/graph/index.js"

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
        equivGroup:
          n.name === "H_FULL" || n.name === "check_module_eff" || n.name.startsWith("disp-kernel:")
            ? "core-kernel"
            : undefined,
        strength: meta?.strength,
        rankLabel: meta?.rankLabel,
        proverBase: meta?.proverBase,
        axiom: meta?.axiom,
      }
    })

    const rawEdges = [...store.allEdges({ kind: "reduces" }), ...store.allEdges({ kind: "implies" })].filter(
      e => checkerSet.has(e.src) && checkerSet.has(e.dst),
    )
    const soundDir = new Set(rawEdges.filter(e => e.kind === "reduces").map(e => `${e.src}->${e.dst}`))
    const byId = new Map(checkers.map(c => [c.id, c]))
    const seenMutual = new Set<string>()
    const edgesIn: TrustEdgeIn[] = []
    for (const e of rawEdges) {
      const sN = byId.get(e.src)
      const dN = byId.get(e.dst)
      const sameCore =
        e.kind === "reduces" &&
        sN &&
        dN &&
        (sN.name === "H_FULL" || sN.name === "check_module_eff" || sN.name.startsWith("disp-kernel:")) &&
        (dN.name === "H_FULL" || dN.name === "check_module_eff" || dN.name.startsWith("disp-kernel:"))
      if (e.kind === "reduces" && (soundDir.has(`${e.dst}->${e.src}`) || sameCore)) {
        const pk = e.src < e.dst ? `${e.src}|${e.dst}` : `${e.dst}|${e.src}`
        if (seenMutual.has(pk)) continue
        seenMutual.add(pk)
        edgesIn.push({ id: e.id, source: e.src, target: e.dst, kind: "mutual", label: "mutual sim ⇔" })
        continue
      }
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

    // Dual-view morph keeps symmetric lane spacing, folds capsules cleanly, and emits valid 3-cubic paths
    const morphSpec = layoutTrustSpine(layout, edgesIn)
    for (const t of [0, 0.25, 0.5, 0.75, 1]) {
      const f = evaluateTrustMorph(morphSpec, t)
      const byLbl = new Map(f.nodes.map(n => [n.label, n]))
      const lTG = byLbl.get("Lean 4 + TG")!
      const hTG = byLbl.get("H_TG")!
      const rTG = byLbl.get("Rocq 9 + TG")!
      expect(Math.abs((hTG.x - lTG.x) - (rTG.x - hTG.x))).toBeLessThan(0.5)
      for (const e of f.edges) {
        expect(e.d.startsWith("M ")).toBe(true)
        expect((e.d.match(/ C /g) ?? []).length).toBe(3)
        expect(e.d.includes("NaN")).toBe(false)
      }
    }
    const f1 = evaluateTrustMorph(morphSpec, 1)
    const byLbl1 = new Map(f1.nodes.map(n => [n.label, n]))
    expect(byLbl1.get("Lean 4 + TG")!.w).toBe(24)
    expect(byLbl1.get("check_mod")!.opacity).toBe(0)
    expect(f1.hulls.some(h => h.badge === "≃ 2" && h.badgeOpacity === 1)).toBe(true)

    // Dynamic landscape seating places each rank's provers symmetrically around its density peak
    const dynamicX: Record<number, number> = { 0: 224, 1: 224, 2: 774, 3: 774, 7: 774, 8: 792, 9: 792, 10: 792, 14: 850 }
    const dynSpec = layoutTrustSpine(layout, edgesIn, dynamicX)
    const df1 = evaluateTrustMorph(dynSpec, 1)
    const dByLbl = new Map(df1.nodes.map(n => [n.label, n]))
    expect(dByLbl.get("H_TG")!.x).toBe(792)
    expect(dByLbl.get("Lean 4 + TG")!.x).toBe(792 - 82)
    expect(dByLbl.get("Rocq 9 + TG")!.x).toBe(792 + 82)
    expect(dByLbl.get("Lean 4")!.x).toBe(792 - 82)
    expect(dByLbl.get("Rocq 9")!.x).toBe(792 + 82)
  })

  it("produces monotone two-hump credence distributions and coherent verified native + M3_X bounds", () => {
    for (const basis of ["native", "exact"] as const) {
      const cols = getCredenceColumns(basis)
      expect(cols.length).toBe(3)
      for (const col of cols) {
        let prevU = 0
        for (const r of [2, 3, 4, 7, 9, 10, 11, 12, 13, 14]) {
          const sp = col.spec(r)
          expect(sp).not.toBeNull()
          const c0 = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp!.records, w: 0.5, k: 0 })
          const c4 = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp!.records, w: 0.5, k: 4 })
          expect(c0.Ustar).toBeGreaterThanOrEqual(prevU)
          prevU = c0.Ustar
          const q50 = credenceQuantile(c0, 0.5)
          expect(q50).toBeGreaterThanOrEqual(col.L)
          expect(q50).toBeLessThanOrEqual(c0.Ustar)
          // More failed golf attempts tighten the golf hump upward toward U*
          expect(credenceQuantile(c4, 0.75)).toBeGreaterThanOrEqual(credenceQuantile(c0, 0.75))
          const cells = densityCells(c0, col.L, col.max, 28)
          expect(cells.length).toBe(28)
          expect(cells.every(v => Number.isFinite(v) && v >= 0)).toBe(true)
        }
      }
    }
    // Verify exact M3_X BT bounds are strictly monotone AND strictly beat M2_X on every tier
    const ranks = [0, 1, 2, 3, 4, 5, 6, 7, 9, 10, 11, 12, 13, 14]
    for (let i = 0; i < ranks.length; i++) {
      const r = ranks[i]!
      expect(BT_EXACT_M3[r]!).toBeLessThan(BT_EXACT_M2[r]!)
      if (i + 1 < ranks.length) {
        expect(BT_EXACT_M3[ranks[i + 1]!]!).toBeGreaterThan(BT_EXACT_M3[r]!)
        expect(BLC_EXACT_M2[ranks[i + 1]!]!).toBeGreaterThan(BLC_EXACT_M2[r]!)
      }
    }
    // Verify standalone native PA..Measurable bounds beat exact-Disp M3/M2 by >10x and ZF BLC < 3,213 ref
    expect(BT_NATIVE.PA).toBe(3148)
    expect(BT_NATIVE.ZF).toBe(3312)
    expect(BT_NATIVE.Meas).toBe(4216)
    expect(BLC_NATIVE.PA).toBe(2945)
    expect(BLC_NATIVE.ZF).toBe(3162)
    expect(BLC_NATIVE.ZF).toBeLessThan(3213)
    expect(BLC_NATIVE.Meas).toBe(4757)

    // Verify bimodal peak statistics switch cleanly from golf ridge (w=0.2) to early cryptid (w=0.8)
    const pGolf = credencePeakStats({ model: "tm", L: 6, F: 25, records: [{ U: 159 }], w: 0.2, k: 0 })
    const pEarly = credencePeakStats({ model: "tm", L: 6, F: 25, records: [{ U: 159 }], w: 0.8, k: 0 })
    const pTight = credencePeakStats({ model: "tm", L: 6, F: 25, records: [{ U: 159 }], w: 0.2, k: 6 })
    expect(pGolf.earlyDominant).toBe(false)
    expect(pEarly.earlyDominant).toBe(true)
    expect(pGolf.peakVal).toBeGreaterThan(pEarly.peakVal)
    expect(pTight.golfMode).toBeGreaterThan(pGolf.golfMode)
  })
})
